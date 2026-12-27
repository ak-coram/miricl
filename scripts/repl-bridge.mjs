// Node socket services for the relay embedded in miricl-repl.wasm.
// WebSocket handshakes and framing run in the same Wasm core as the WASI host.
import net from 'node:net';
import fs from 'node:fs/promises';
import path from 'node:path';
import {Readable} from 'node:stream';
import {extractComponentCore} from './miricl-loader.mjs';
import {checkPorts} from './host-loopback.mjs';

// The REPL deliverable also carries a precompiled core without WASI imports or
// stack-switching instructions, so Node can use it without experimental flags.
export async function replCompilerImage(interpreterPath) {
  const component = path.join(path.dirname(interpreterPath), 'miricl-repl.wasm');
  let bytes;
  try { bytes = await fs.readFile(component); }
  catch (error) { if (error.code === 'ENOENT') return undefined; throw error; }
  return extractComponentCore(bytes, 'miricl.node-compiler', component);
}

export async function startReplBridge(component, {devServer = false, tcpBridge = false, directory = '.',
  tcpPort = 4005, websocketPort = 4006, httpPort = 8000, editorPorts = [], developmentFiles, privateDirectory} = {}) {
  const ports = [websocketPort, ...(tcpBridge ? [tcpPort] : []), ...(devServer ? [httpPort] : [])];
  checkPorts(editorPorts, ports);
  const authorized = new Set(editorPorts);
  const core = component instanceof Uint8Array ? component :
    extractComponentCore(await fs.readFile(component), 'miricl.repl-bridge', `${component} (miricl-repl.wasm)`);
  const memory = new WebAssembly.Memory({initial: 334});
  const handles = new Map();
  const events = new Map();
  const listeners = [];
  const sockets = new Set();
  let editorClients = 0;
  const cleanup = [];
  const root = devServer ? await fs.realpath(directory) : undefined;
  if (devServer && !(await fs.stat(root)).isDirectory()) throw new Error('The served path must be a directory.');
  let nextHandle = 1;
  let instance;
  let scheduled = false;
  let closed = false;
  const exited = new Error('REPL host exited.');
  const allocate = value => { const handle = nextHandle++; handles.set(handle, value); return handle; };
  const view = () => new DataView(memory.buffer);
  const store = (p, value) => view().setUint32(p, value, true);
  const result = (p, value = 0) => { store(p, 0); store(p + 4, value); };
  function schedule() {
    if (scheduled || closed) return;
    scheduled = true;
    setImmediate(() => {
      scheduled = false;
      if (closed) return;
      let budget = 256;
      while (events.size && budget--) {
        const [handle, {event, result}] = events.entries().next().value;
        events.delete(handle);
        try {
          // A Node bind is asynchronous. Deliver it before any completion
          // on the same accept stream, even if a peer is already queued.
          const stream = !event && handles.get(handle);
          if (stream) stream.binding = result !== 0;
          instance.exports.callback(event, handle, result);
          if (stream) readable(stream);
        }
        catch (error) { if (error === exited) return; throw error; }
      }
      if (events.size) schedule();
    });
  }
  function complete(stream, event, value) {
    if (closed || handles.get(stream.handle) !== stream) return;
    if (event) stream.pending = null;
    events.set(stream.handle, {event, result: value});
    schedule();
  }
  function readAvailable(stream, p, n) {
    if (stream.kind === 'file-status') {
      if (!stream.done) return -1;
      new Uint8Array(memory.buffer, p, 20).fill(0);
      if (stream.error) { store(p, 1); store(p + 4, 12); }
      return 0;
    }
    if (stream.kind === 'directory-read') {
      if (!stream.entries) return -1;
      if (stream.index === stream.entries.length) return 1;
      const entry = stream.entries[stream.index++];
      const name = new TextEncoder().encode(entry.name);
      new Uint8Array(memory.buffer, p, 24).fill(0);
      store(p, entry.isFile() ? 5 : entry.isDirectory() ? 2 : entry.isSymbolicLink() ? 4 : 7);
      store(p + 16, p + 64); store(p + 20, name.length);
      new Uint8Array(memory.buffer, p + 64, name.length).set(name);
      return 16;
    }
    if (stream.kind === 'accept') {
      if (stream.binding || !stream.queue.length) return -1;
      store(p, stream.queue.shift());
      return 16;
    }
    const socket = stream.socket;
    const available = Math.min(n, socket.readableLength);
    if (available) {
      const bytes = socket.read(available);
      new Uint8Array(memory.buffer, p, bytes.length).set(bytes);
      return bytes.length << 4;
    }
    socket.read(0); // Let Node deliver 'end' after its last buffered chunk.
    return socket.readableEnded || socket.destroyed ? 1 : -1;
  }
  function readable(stream) {
    if (!stream.pending) return;
    const {p, n} = stream.pending;
    const count = readAvailable(stream, p, n);
    if (count !== -1) complete(stream, stream.kind === 'file-status' ? 4 : 2, count);
  }
  function read(handle, p, n) {
    const stream = handles.get(handle);
    const count = readAvailable(stream, p, n);
    if (count === -1) stream.pending = {p, n};
    return count;
  }
  function cancel(handle) {
    const stream = handles.get(handle);
    stream.pending = null;
    const event = events.get(handle);
    events.delete(handle);
    return event?.result ?? 2;
  }
  function registerReader(socket, kind = 'read') {
    const stream = {kind, socket};
    stream.handle = allocate(stream);
    const ready = () => readable(stream);
    for (const event of ['readable', 'end', 'close']) socket.on(event, ready);
    if (kind === 'console-read') cleanup.push(() => {
      for (const event of ['readable', 'end', 'close']) socket.off(event, ready);
      socket.pause();
      socket.unref?.();
    });
    return stream;
  }
  function task(operation) {
    const handle = allocate({kind: 'task'});
    Promise.resolve().then(operation).then(() => {
      if (closed) return;
      events.set(handle, {event: 1, result: 2});
      schedule();
    });
    return handle << 4 | 1;
  }
  function fileStatus() {
    const status = {kind: 'file-status'};
    status.handle = allocate(status);
    return status;
  }
  function finishFileStatus(status, error = false) {
    if (status.done) return;
    status.done = true; status.error = error; readable(status);
  }
  const services = {
    memory,
    exit() { close(); throw exited; },
    create(_family, p) { result(p, allocate({kind: 'socket'})); },
    bind(...args) {
      const resource = handles.get(args[0]);
      const port = args[2];
      const out = args.at(-1);
      if (args[1] || args.slice(3, 7).join('.') !== '127.0.0.1' ||
          !(ports.includes(port) || authorized.has(port))) {
        store(out, 1); store(out + 4, 0);
      } else {resource.port = port; result(out);}
    },
    listen(handle, p) {
      const resource = handles.get(handle);
      if (!resource.port || resource.server) {store(p, 1); store(p + 4, 5); return;}
      const editor = authorized.has(resource.port);
      const stream = {kind: 'accept', queue: [], binding: editor};
      stream.handle = allocate(stream);
      // Small mux control records can otherwise hold the next RPC behind a delayed ACK.
      const settings = {
        allowHalfOpen: editor, noDelay: editor || resource.port === websocketPort, highWaterMark: 16384,
      };
      const accept = socket => {
        if (closed || !handles.has(stream.handle) || stream.queue.length >= (editor ? 16 : 8) ||
            (editor && editorClients >= 16)) {
          socket.destroy(); return;
        }
        if (editor) editorClients++;
        sockets.add(socket);
        const peer = {kind: 'socket', socket};
        socket.on('error', () => {});
        socket.on('close', () => {if (editor) editorClients--; sockets.delete(socket);});
        stream.queue.push(allocate(peer));
        readable(stream);
      };
      // localhost can resolve to either family. Bind only loopback addresses,
      // keeping both listeners on the same guest accept queue.
      const servers = [];
      resource.server = {close() { for (const server of servers) server.close(); }};
      const listen = host => new Promise((resolve, reject) => {
        const server = net.createServer(settings, accept);
        servers.push(server);
        server.once('error', error => {
          if (host === '::1' && ['EAFNOSUPPORT', 'EADDRNOTAVAIL', 'EPROTONOSUPPORT'].includes(error.code))
            resolve();
          else reject(error);
        });
        server.listen(resource.port, host, () => {
          if (closed || !handles.has(handle)) server.close();
          resolve(server.address());
        });
      });
      const ready = editor ? listen('127.0.0.1') :
        Promise.all([listen('127.0.0.1'), listen('::1')]).then(([address]) => address);
      if (editor) {
        ready.then(() => complete(stream, 0, 0), error =>
          complete(stream, 0, error.code === 'EACCES' || error.code === 'EPERM' ? -4 : -5));
      } else {
        // Install the rejection handler before starting the second listener.
        ready.catch(() => {});
        listeners.push(ready);
      }
      result(p, stream.handle);
    },
    receive(handle, p) {
      const {socket} = handles.get(handle);
      const stream = registerReader(socket);
      store(p, stream.handle);
      store(p + 4, allocate({kind: 'status'}));
    },
    'new-stream'() {
      const stream = {kind: 'write'};
      const reader = allocate({kind: 'write-reader', stream});
      stream.handle = allocate(stream);
      return BigInt(reader) | BigInt(stream.handle) << 32n;
    },
    send(handle, reader) {
      const {stream} = handles.get(reader);
      handles.delete(reader);
      stream.socket = handles.get(handle).socket;
      return allocate({kind: 'status'});
    },
    stdin(p) {
      const stream = registerReader(process.stdin, 'console-read');
      store(p, stream.handle); store(p + 4, allocate({kind: 'status'}));
    },
    stdout(reader) {
      const {stream} = handles.get(reader);
      handles.delete(reader);
      stream.socket = process.stdout;
      return allocate({kind: 'status'});
    },
    read, accept: read,
    write(handle, p, n) {
      const stream = handles.get(handle);
      if (stream.socket.destroyed) return 1;
      // Node owns its copy until the write callback runs.
      const bytes = Buffer.from(new Uint8Array(memory.buffer, p, n));
      const pending = {};
      stream.pending = pending;
      stream.socket.write(bytes, error => {
        if (!closed && stream.pending === pending) complete(stream, 3, error ? 1 : n << 4);
      });
      return -1;
    },
    'cancel-read': cancel, 'cancel-write': cancel, 'cancel-accept': cancel,
    'drop-accept'(handle) {
      const stream = handles.get(handle);
      stream.pending = null;
      for (const peer of stream.queue) services['drop-socket'](peer);
      handles.delete(handle); events.delete(handle);
    },
    'drop-reader'(handle) {
      if (handles.get(handle)?.kind === 'file-read') handles.get(handle).socket.destroy();
      handles.delete(handle); events.delete(handle);
    },
    'drop-writer'(handle) { handles.delete(handle); events.delete(handle); },
    'drop-status'(handle) { handles.delete(handle); },
    directories(p) {
      store(32768, allocate({kind: 'directory', path: root}));
      store(32772, 32784); store(32776, 1);
      new Uint8Array(memory.buffer)[32784] = 46;
      store(p, 32768); store(p + 4, 1);
    },
    'open-file'(args, out) {
      const handle = view().getUint32(args, true);
      const p = view().getUint32(args + 8, true);
      const n = view().getUint32(args + 12, true);
      const relative = new TextDecoder().decode(new Uint8Array(memory.buffer, p, n));
      const directory = handles.get(handle).path;
      return task(async () => {
        try {
          // A managed development host can supply its connection module
          // without writing generated files into the application directory.
          const extra = directory === root && developmentFiles?.(relative);
          if (extra instanceof Uint8Array) {
            const descriptor = {
              stat: () => ({isFile: () => true, size: extra.length}),
              createReadStream: ({start}) => Readable.from([extra.subarray(start)], {objectMode: false}),
              close: async () => {},
            };
            if (!closed) result(out, allocate({kind: 'file', descriptor}));
            return;
          }
          const file = await fs.realpath(path.resolve(directory, extra || relative));
          if (privateDirectory && (file === privateDirectory || file.startsWith(privateDirectory + path.sep)))
            throw Error('Private session files.');
          if (developmentFiles && file !== root && !file.startsWith(root + path.sep))
            throw Error('Path outside the served directory.');
          const descriptor = await fs.open(file, 'r');
          if (closed) { await descriptor.close(); return; }
          result(out, allocate({kind: 'file', descriptor, path: file}));
        } catch (error) {
          store(out, 1);
          store(out + 4, error.code === 'ENOENT' ? 19 : error.code === 'ENOTDIR' ? 23 : 0);
        }
      });
    },
    'file-type'(handle, out) {
      return task(async () => {
        try {
          const stat = await handles.get(handle).descriptor.stat();
          result(out, stat.isFile() ? 5 : stat.isDirectory() ? 2 : 7);
        } catch { store(out, 1); store(out + 4, 0); }
      });
    },
    'file-stat'(handle, out) {
      return task(async () => {
        try {
          const stat = await handles.get(handle).descriptor.stat();
          new Uint8Array(memory.buffer, out, 112).fill(0);
          store(out + 8, stat.isFile() ? 5 : stat.isDirectory() ? 2 : 7);
          view().setBigUint64(out + 24, BigInt(stat.nlink), true);
          view().setBigUint64(out + 32, BigInt(stat.size), true);
          if (Number.isFinite(stat.mtimeMs)) {
            store(out + 64, 1);
            view().setBigInt64(out + 72, BigInt(Math.floor(stat.mtimeMs / 1000)), true);
          }
        } catch { store(out, 1); store(out + 8, 0); }
      });
    },
    'file-directory'(handle, out) {
      const stream = {kind: 'directory-read', index: 0};
      const status = fileStatus();
      stream.handle = allocate(stream);
      store(out, stream.handle); store(out + 4, status.handle);
      fs.readdir(handles.get(handle).path, {withFileTypes: true}).then(entries => {
        stream.entries = entries; finishFileStatus(status); readable(stream);
      }, () => { stream.entries = []; finishFileStatus(status, true); readable(stream); });
    },
    'read-directory': read,
    'cancel-directory': cancel,
    'read-file-status': read,
    'cancel-file-status': cancel,
    'drop-directory'(handle) { handles.delete(handle); events.delete(handle); },
    realloc() { return 0; }, // Node's directory names use the request's fixed buffer.
    'file-read'(handle, offset, p) {
      const socket = handles.get(handle).descriptor.createReadStream({start: Number(offset), autoClose: false});
      const stream = {kind: 'file-read', socket};
      const status = fileStatus();
      stream.handle = allocate(stream);
      socket.on('readable', () => readable(stream));
      socket.on('end', () => { finishFileStatus(status); readable(stream); });
      socket.on('close', () => { finishFileStatus(status, true); readable(stream); });
      socket.on('error', () => { finishFileStatus(status, true); readable(stream); });
      store(p, stream.handle); store(p + 4, status.handle);
    },
    'drop-file'(handle) {
      handles.get(handle)?.descriptor.close().catch(() => {});
      handles.delete(handle);
    },
    'drop-file-status'(handle) { handles.delete(handle); },
    'drop-task'(handle) { handles.delete(handle); },
    'drop-socket'(handle) {
      const resource = handles.get(handle);
      resource?.socket?.destroy();
      resource?.server?.close();
      handles.delete(handle);
    },
    'new-set': () => allocate({kind: 'set'}),
    join() {},
  };
  const close = () => {
    if (closed) return;
    closed = true;
    events.clear();
    for (const remove of cleanup) remove();
    for (const socket of sockets) socket.destroy();
    for (const resource of handles.values()) {
      resource.server?.close();
      if (resource.kind === 'file-read') resource.socket.destroy();
      if (resource.kind === 'file') resource.descriptor.close().catch(() => {});
    }
    handles.clear();
  };
  try {
    ({instance} = await WebAssembly.instantiate(core, {'': services}));
    instance.exports.configure(0, Number(devServer) | Number(tcpBridge) << 1);
    if (tcpBridge) instance.exports.configure(1, tcpPort);
    instance.exports.configure(2, websocketPort);
    if (devServer) instance.exports.configure(3, httpPort);
    for (const port of authorized) instance.exports.configure(4, port);
    if (authorized.size) instance.exports.configure(5, 1);
    instance.exports.run();
    const addresses = await Promise.all(listeners);
    const tcp = tcpBridge && addresses.find(address => address.port === tcpPort);
    const websocket = addresses.find(address => address.port === websocketPort);
    const http = devServer && addresses.find(address => address.port === httpPort);
    return {tcp, websocket, http, close};
  } catch (error) { close(); throw error; }
}
