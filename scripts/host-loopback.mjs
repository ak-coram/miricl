// Local terminal transport. Only the external Node launcher imports node:net.
import net from 'node:net';
import {Loopback} from './loopback.mjs';

export function checkPorts(editorPorts, active = [], automatic = 0) {
  if (!Number.isInteger(automatic) || automatic < 0 || automatic > 8)
    throw new RangeError('The automatic listener count must be an integer from 0 to 8.');
  if (!Array.isArray(editorPorts) || editorPorts.length + automatic > 8)
    throw new RangeError('At most eight editor listeners are allowed.');
  const ports = [...active, ...editorPorts];
  for (const port of ports)
    if (!Number.isInteger(port) || port < 1 || port > 65535)
      throw new RangeError('Ports must be integers from 1 to 65535.');
  if (new Set(ports).size !== ports.length) throw new Error('Enabled listeners need distinct ports.');
}

// A local VM and a page VM use the same Node sockets and flow control.
export class LoopbackSockets {
  constructor(ports, automatic) {
    checkPorts(ports, [], automatic);
    this.ports = new Set(ports);
    this.automatic = automatic;
    this.resources = new Map();
  }
  listen(handle, port) {
    if (port === 0) {
      // Pending binds reserve slots too. Closing a listener releases its
      // slot even when accepted connections are still alive.
      let available = this.automatic;
      for (const resource of this.resources.values()) if (resource.automatic) available--;
      if (!available) return -6;
    } else if (!this.ports.has(port)) return -4;
    const server = net.createServer({allowHalfOpen: true, highWaterMark: 16384},
      socket => this.accept(handle, socket));
    server.on('error', error => this.service.error(handle,
      error.code === 'EACCES' || error.code === 'EPERM' ? -4 : -5));
    server.listen(port, '127.0.0.1', () => {
      // Guest cancellation may precede the asynchronous bind completion.
      if (this.resources.has(handle)) this.service.bound(handle, server.address().port);
      else server.close();
    });
    this.resources.set(handle, {server, automatic: port === 0});
  }
  accept(listener, socket) {
    const handle = this.service.accept(listener);
    if (handle < 0) {socket.destroy(); return;}
    this.attach(handle, socket, socket);
    socket.on('close', () => {
      if (!socket.readableEnded) this.service.error(handle);
    });
  }
  // Only the dedicated stdio launcher supplies this single-use import.
  claimStdio() {
    if (this.claimed) throw Error('Standard I/O is already in use.');
    this.claimed = true;
    const handle = this.service.add({bytes: new Uint8Array(16384), start: 0, end: 0});
    if (handle > 0) this.attach(handle, process.stdin, process.stdout);
    return handle;
  }
  attach(handle, input, output) {
    const error = () => this.service.error(handle);
    const eof = () => this.service.eof(handle);
    const readable = () => this.credit(handle, 0);
    this.resources.set(handle, {input, output, room: 16384, error, eof, readable});
    input.on('error', error).on('end', eof).on('readable', readable);
    if (input !== output) output.on('error', error);
  }
  credit(handle, count) {
    const resource = this.resources.get(handle);
    if (!resource) return;
    const {input} = resource;
    resource.room += count;
    if (!resource.room) return;
    // read(0) requests 'end' after the last buffered octet.
    const bytes = input.read(Math.min(resource.room, input.readableLength));
    if (bytes) {
      resource.room -= bytes.length;
      if (!this.service.data(handle, bytes)) this.service.error(handle);
    }
  }
  write(handle, bytes) {
    const {output} = this.resources.get(handle);
    if (output.destroyed) return -5;
    output.write(bytes, error => {
      if (error) this.service.error(handle);
      else this.service.drain(handle);
    });
  }
  close(handle) {
    const {input, output, server, readable, eof, error} = this.resources.get(handle);
    this.resources.delete(handle);
    if (server) server.close();
    // Normal guest close has already waited for the pending write.
    else if (input === output) input.destroy();
    else {
      input.off('readable', readable).off('end', eof).off('error', error);
      // On abort, stdout can emit EPIPE after the write callback. Keep
      // the listener for that event until the dedicated launcher exits.
      if (!output.writableLength && !output.errored) output.off('error', error);
      input.pause();
      input.unref?.();
    }
  }
}

export class HostLoopback extends LoopbackSockets {
  constructor(interpreter, ports, automatic = 0) {
    super(ports, automatic);
    this.service = new Loopback(interpreter, this);
    if (!this.service.entry) throw new Error('Editor ports require asynchronous loopback support.');
  }
  close(handle) {
    if (handle === undefined) this.service.close();
    else super.close(handle);
  }
  async wait() {
    // EOF can follow a script that starts a server. Keep driving it until
    // the guest releases all listeners and clients or explicitly quits.
    while (this.service.handles.size)
      await new Promise(resolve => {this.service.idle = resolve;});
  }
}
