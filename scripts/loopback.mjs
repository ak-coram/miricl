// Re-export the JS function with the signature required by the funcref table.
const callback = new WebAssembly.Module(new Uint8Array([
  0,97,115,109,1,0,0,0,1,9,1,96,4,127,127,127,127,1,127,
  2,7,1,1,109,1,102,0,0,7,5,1,1,102,0,0
]));
const capacity = 16384;
let sequence = 0;

export class Loopback {
  constructor(interpreter, transport) {
    this.vm = interpreter.vm;
    this.threads = interpreter.threads;
    this.transport = transport;
    this.handles = new Map();
    this.listeners = 0;
    const table = this.vm?.['loopback-services'];
    if (!table || !this.threads) return;
    this.entry = new WebAssembly.Instance(callback, {m: {f: this.service.bind(this)}}).exports.f;
    this.previous = table.get(0);
    table.set(0, this.entry);
  }
  wake(handle, bits) {
    // Also defer closes issued from inside a guest call.
    queueMicrotask(() => {
      if (!this.threads.closed) {
        this.vm['loopback-ready'](handle, bits);
        this.threads.schedule();
      }
    });
  }
  add(record) {
    // Never wrap or recycle a stale ID, even across a development reconnect.
    if (sequence === 0x3fffffff) return -6;
    this.handles.set(++sequence, record);
    return sequence;
  }
  bind(handle, listener) {
    try { return this.transport.listen(handle, listener.port); }
    catch { return -5; }
  }
  bound(handle, port) {
    const listener = this.handles.get(handle);
    if (listener?.queue && !listener.error) {
      // The relay acknowledges a fixed port. Node reports the actual port.
      listener.bound = port ?? listener.port;
      this.wake(handle, 2);
    }
  }
  accept(handle) {
    const listener = this.handles.get(handle);
    if (!listener?.bound || listener.error) return -3;
    if (this.handles.size - this.listeners >= 16) return -6;
    const id = this.add({bytes: new Uint8Array(capacity), start: 0, end: 0, pending: true});
    if (id > 0) {
      listener.queue.push(id);
      this.wake(handle, 1);
    }
    return id;
  }
  data(handle, bytes) {
    const peer = this.handles.get(handle);
    if (!peer?.bytes || peer.error || peer.eof || !(bytes instanceof Uint8Array) ||
        !bytes.length || bytes.length > capacity - peer.end) return false;
    peer.bytes.set(bytes, peer.end);
    if (!peer.end) this.wake(handle, 1);
    peer.end += bytes.length;
    return true;
  }
  drain(handle) {
    const peer = this.handles.get(handle);
    if (peer?.blocked) {
      peer.blocked = false;
      this.wake(handle, 2);
    }
  }
  eof(handle) {
    const peer = this.handles.get(handle);
    if (peer?.bytes) {
      peer.eof = true;
      this.wake(handle, 5);
    }
  }
  error(handle, code = -5) {
    const record = this.handles.get(handle);
    if (record && !record.error) {
      record.error = Number.isInteger(code) && code >= -6 && code <= -2 ? code : -5;
      this.wake(handle, 7);
    }
  }
  retire(handle, record, notify = true) {
    this.handles.delete(handle);
    if (record.queue) {
      this.listeners--;
      for (const id of record.queue) this.retire(id, this.handles.get(id));
    }
    if (notify) this.transport.close(handle);
    this.wake(handle, 7);
    if (!this.handles.size) this.idle?.();
    return 1;
  }
  service(op, handle, pointer, count) {
    if (!op) return this.handles.size;
    if (op === 1) {
      if (handle < 0 || handle > 65535) return -3;
      if (handle) {
        for (const record of this.handles.values()) if (record.port === handle) return -5;
      } else if (!this.transport.automatic) return -4;
      if (this.listeners >= 8) return -6;
      const listener = {port: handle, bound: 0, queue: []};
      const id = this.add(listener);
      if (id < 0) return id;
      const result = this.bind(id, listener);
      if (result < 0) {
        this.handles.delete(id);
        return result;
      }
      this.listeners++;
      return id;
    }
    const record = this.handles.get(handle);
    if (!record || record.pending) return -3;
    if (op === 7) return this.retire(handle, record);
    if (record.error) return record.error;
    if (op === 6) {
      if (count < 0 || count > 7) return -3;
      return count & (record.queue ? (record.bound ? 2 : 0) | (record.queue.length ? 1 : 0) :
        (record.blocked ? 0 : 2) | (record.end ? 1 : record.eof ? 5 : 0));
    }
    if (record.queue) {
      if (op === 2) return record.bound;
      if (op === 3) {
        const peer = record.queue.shift();
        if (peer) this.handles.get(peer).pending = false;
        return peer ?? 0;
      }
      return -3;
    }
    const buffer = this.vm.memory.buffer;
    if ((op !== 4 && op !== 5) || count < 0 || count > capacity ||
        pointer < 0 || pointer + count > buffer.byteLength) return -3;
    if (!count) return 0;
    const bytes = new Uint8Array(buffer, pointer, count);
    if (op === 4) {
      if (!record.end) return record.eof ? -1 : 0;
      const n = Math.min(count, record.end - record.start);
      bytes.set(record.bytes.subarray(record.start, record.start + n));
      record.start += n;
      // Batch credit for byte-at-a-time readers. The peer can only append
      // up to capacity until we release the entire consumed prefix.
      if (record.start === record.end) {
        const credit = record.end;
        record.start = record.end = 0;
        if (record.eof) this.wake(handle, 5);
        else try { this.transport.credit(handle, credit); }
        catch { this.error(handle); }
      }
      return n;
    }
    if (record.blocked) return 0;
    record.blocked = true;
    try {
      const n = this.transport.write(handle, bytes.slice()) ?? count;
      if (n < 0) record.blocked = false;
      return n;
    } catch {
      this.error(handle);
      return -5;
    }
  }
  disconnect() {
    for (const [handle, record] of this.handles) {
      if (record.queue) {
        record.bound = 0;
        record.queue.length = 0;
      } else this.retire(handle, record, false);
    }
  }
  reconnect() {
    for (const [handle, record] of this.handles) {
      if (record.queue && !record.error) {
        const code = this.bind(handle, record);
        if (code < 0) this.error(handle, code);
      }
    }
  }
  close() {
    for (const [handle, record] of this.handles) this.retire(handle, record);
    const table = this.vm?.['loopback-services'];
    if (table && table.get(0) === this.entry) table.set(0, this.previous);
  }
}
