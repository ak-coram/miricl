// Read-through development files. Fetching parks the Lisp thread, so the browser
// and other Lisp threads can keep running while ordinary file APIs wait for I/O.

// Service operations and reply statuses from runtime-file-host.lisp.
const CANCEL = -2, POLL = -1, STAT = 0, READ = 1, DIRECTORY = 2, HTTPS_GET = 4;
const RENAME = 9, INSPECT_MODULES = 10, LOAD_MODULES = 11, LOAD_RESIDENT = 12;
const DONE = 0, WAITING = 1, FAILED = 2;
const DIRECTORY_KIND = 2, FILE_KIND = 5;

function moduleOperation(op) {
  return op === INSPECT_MODULES || op === LOAD_MODULES || op === LOAD_RESIDENT;
}

// Keep a late reaction independent of the provider once its request leaves.
function observe(request, operation) {
  const finish = (result, failed) => {
    if (request.ready) return;
    request.result = result;
    request.failed = failed;
    request.ready = true;
    if (request.token) request.scheduler.wake(request.token);
  };
  operation.then(result => finish(result, false), () => finish(null, true));
}

function cancel(request) {
  const pending = !request.ready;
  request.ready = request.failed = true;
  request.scheduler = request.token = request.path = request.name = request.result = null;
  if (pending) request.controller.abort();
  request.controller = null;
}

// Re-export host.service as a typed Wasm function for the service table.
// (i32, externref, externref) -> (externref, i32)
const serviceName = [7, ...new TextEncoder().encode('service')];
const bridgeModule = new WebAssembly.Module(new Uint8Array([
  0,97,115,109,1,0,0,0,
  1,9,1,96,3,127,111,111,2,111,127,
  2,16,1,4,104,111,115,116,...serviceName,0,0,
  7,11,1,...serviceName,0,0,
]));

export class DevFilesystem {
  constructor(interpreter, base = true, slot = 0) {
    this.interpreter = interpreter;
    this.vm = interpreter.vm;
    this.js = interpreter.javascript;
    if (!this.vm['filesystem-services'] || !interpreter.threads)
      throw new Error('Development file access requires an interpreter with asynchronous filesystem support.');
    // Slot 1 handles HTTPS and JavaScript modules outside development sessions too.
    // In a blob worker, location.href cannot resolve a relative path.
    if (base !== null) {
      this.url = new URL(base === true ? '/' : base,
        (slot ? null : globalThis.location?.href) ?? 'http://127.0.0.1:8000/');
      if (!['http:', 'https:'].includes(this.url.protocol))
        throw new TypeError('The development filesystem URL must use http: or https:.');
      if (!this.url.pathname.endsWith('/')) this.url.pathname += '/';
    }
    this.requests = new Set();
    this.cache = new Map();
    this.decoder = new TextDecoder('utf-8', {fatal: true});
    const bridge = new WebAssembly.Instance(bridgeModule, {host: {service: (...args) => this.service(...args)}});
    this.serviceFunction = bridge.exports.service;
    this.slot = slot;
    this.previous = this.vm['filesystem-services'].get(slot);
    this.vm['filesystem-services'].set(slot, this.serviceFunction);
    interpreter.threads.providers.add(this);
  }

  refresh() { this.cache = new Map(); }

  async fetch(operation, name, signal) {
    const encoded = name.split('/').map(encodeURIComponent).join('/');
    const response = await globalThis.fetch(new URL(`__miricl__/fs/${operation}/${encoded}`, this.url),
      {cache: 'no-store', signal, credentials: 'same-origin'});
    if (response.status === 404) return null;
    if (!response.ok) throw new Error(`Development filesystem: HTTP ${response.status} for ${name}`);
    return new Uint8Array(await response.arrayBuffer());
  }

  async stat(name, signal, cache) {
    const key = `stat:${name}`;
    if (cache.has(key)) return cache.get(key);
    const bytes = await this.fetch('stat', name, signal);
    let result = null;
    if (bytes) {
      if (bytes.length !== 24) throw new Error('Invalid filesystem metadata.');
      const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
      result = {kind: view.getUint32(0, true),
        date: view.getUint32(4, true) ? Number(view.getBigInt64(8, true)) + 2208988800 : null};
      if (![DIRECTORY_KIND, FILE_KIND].includes(result.kind)) throw new Error('Invalid filesystem entry type.');
    }
    cache.set(key, result);
    return result;
  }

  async list(name, signal, cache) {
    const key = `list:${name}`;
    if (cache.has(key)) return cache.get(key);
    const bytes = await this.fetch('list', name, signal);
    if (!bytes) { cache.set(key, null); return null; }
    const entries = [];
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    let offset = 0, ended = false;
    while (offset + 8 <= bytes.length) {
      const kind = view.getUint32(offset, true), size = view.getUint32(offset + 4, true);
      offset += 8;
      if (kind === 0 && size === 0) { ended = true; break; }
      if (offset + size > bytes.length) break;
      const entry = this.decoder.decode(bytes.subarray(offset, offset + size));
      if (!entry || entry === '.' || entry === '..' || /[\\/\u0000-\u001f\u007f]/u.test(entry))
        throw new Error('Invalid filesystem directory entry.');
      if (kind === DIRECTORY_KIND || kind === FILE_KIND) entries.push([entry, kind === DIRECTORY_KIND]);
      offset += size;
    }
    if (!ended || offset !== bytes.length) throw new Error('Incomplete filesystem directory listing.');
    cache.set(key, entries);
    return entries;
  }

  async directory(pattern, signal, cache) {
    if (!pattern.includes('*')) {
      const name = pattern.replace(/\/$/u, '');
      const stat = await this.stat(name, signal, cache);
      return stat ? [[name, stat.kind === DIRECTORY_KIND]] : [];
    }
    const parts = pattern.split('/').slice(0, -1);
    const first = parts.findIndex(part => part.includes('*'));
    const base = (first < 0 ? parts : parts.slice(0, first)).join('/');
    const recursive = parts.includes('**');
    const depth = first < 0 ? 0 : parts.length - first - Number(pattern.endsWith('/'));
    const result = new Map();
    const visit = async (name, level) => {
      const entries = await this.list(name, signal, cache);
      if (!entries) return;
      result.set(name, true);
      for (const [entry, directory] of entries) {
        const child = name ? `${name}/${entry}` : entry;
        result.set(child, directory);
        if (directory && (recursive || level > 0)) await visit(child, level - 1);
      }
    };
    await visit(base, depth);
    return [...result];
  }

  async operation(op, name, signal, cache) {
    if (moduleOperation(op)) {
      try {
        const [entry, specifier] = this.vm['filesystem-pair'](name);
        const [start, length] = this.vm['filesystem-entry-data'](entry);
        const bytes = new Uint8Array(this.vm.memory.buffer, start, length).slice();
        return await this.interpreter.moduleBundle(bytes, {
          execute: op !== INSPECT_MODULES, resident: op === LOAD_RESIDENT,
          specifier: specifier === null ? undefined : this.js.text(specifier),
          signal,
        });
      } catch (error) {
        return String(error.message || error).slice(0, 1024);
      }
    }
    if (op === HTTPS_GET) {
      const url = new URL(name);
      if (url.protocol !== 'https:') throw new Error('Expected HTTPS.');
      const response = await globalThis.fetch(url, {signal, credentials: 'omit', redirect: 'error'});
      if (response.status !== 200) throw new Error('HTTPS download failed.');
      return {bytes: new Uint8Array(await response.arrayBuffer())};
    }
    if (op === STAT) return this.stat(name, signal, cache);
    if (op === DIRECTORY) return this.directory(name, signal, cache);
    if (op !== READ) throw new Error('Unknown filesystem operation.');
    const stat = await this.stat(name, signal, cache);
    if (!stat || stat.kind !== FILE_KIND) return null;
    const bytes = await this.fetch('read', name, signal);
    return bytes ? {bytes, date: stat.date} : null;
  }

  convert(op, path, result) {
    if (moduleOperation(op)) {
      if (typeof result === 'string') return this.js.makeText(result);
      return result.reduceRight((list, name) => this.js.link(2, this.js.makeText(name), list), null);
    }
    if (result === null) return null;
    if (op === STAT)
      return this.js.link(2, this.js.makeInteger(BigInt(result.kind)),
        result.date === null ? null : this.js.makeInteger(BigInt(result.date)));
    if (op === READ || op === HTTPS_GET) {
      const start = this.vm['javascript-buffer'](result.bytes.length);
      new Uint8Array(this.vm.memory.buffer, start, result.bytes.length).set(result.bytes);
      return this.vm['filesystem-file'](path, result.bytes.length, result.date ?? -1);
    }
    let list = null;
    for (let i = result.length - 1; i >= 0; i--) {
      const [name, directory] = result[i];
      list = this.js.link(2, this.js.link(2, this.js.makeText(name), this.js.bool(directory)), list);
    }
    return list;
  }

  argument(op, path) {
    // A module request carries a file entry and an optional specifier.
    if (moduleOperation(op)) return path;
    if (op === RENAME) return this.vm['filesystem-pair'](path).map(name => this.js.text(name));
    return this.js.text(path);
  }

  service(op, path, value) {
    if (op === CANCEL) {
      cancel(value);
      this.requests.delete(value);
      if (this.closed && this.requests.size === 0) this.detach();
      return [null, DONE];
    }
    if (op === POLL) {
      // POLL passes the current park identity in the path slot.
      if (!value.ready) {
        value.token = path;
        return [value, WAITING];
      }
      if (value.failed) return [null, FAILED];
      try {
        this.currentCache();
        if (value.op === STAT) this.cache.set(`stat:${value.name}`, value.result);
        if (value.op === READ && value.result)
          this.cache.set(`stat:${value.name}`, {kind: FILE_KIND, date: value.result.date});
        return [this.convert(value.op, value.path, value.result), DONE];
      }
      catch { return [null, FAILED]; }
    }
    if (this.closed) return [null, DONE];
    const request = {op, path, scheduler: this.interpreter.threads, controller: new AbortController()};
    this.requests.add(request);
    try {
      const name = this.argument(op, path);
      this.currentCache();
      if (op === STAT && this.cache.has(`stat:${name}`)) {
        this.requests.delete(request);
        return [this.convert(op, path, this.cache.get(`stat:${name}`)), DONE];
      }
      request.name = name;
      observe(request, this.operation(op, name, request.controller.signal, this.cache));
    } catch {
      this.requests.delete(request);
      return [null, FAILED];
    }
    return [request, WAITING];
  }

  currentCache() {
    // Reuse metadata only while Lisp runs uninterrupted. A yield or I/O wait
    // starts a new segment, allowing background file watchers to see host edits.
    const segment = this.interpreter.threads.segment;
    if (this.segment !== segment) { this.refresh(); this.segment = segment; }
    return this.cache;
  }

  detach() {
    this.interpreter.threads.providers.delete(this);
    if (this.vm['filesystem-services'].get(this.slot) === this.serviceFunction)
      this.vm['filesystem-services'].set(this.slot, this.previous);
  }

  close() {
    this.closed = true;
    for (const request of this.requests) {
      if (request.token) this.interpreter.threads.wake(request.token);
      cancel(request);
    }
    if (this.interpreter.closed) this.requests.clear();
    if (this.requests.size === 0) this.detach();
    this.cache.clear();
  }
}
