import {devStatusIndicator} from '../repl/dev-status.mjs';
import {Loopback} from './loopback.mjs';

// One binary WebSocket message per record. The header is an opcode and a
// little-endian uint32. Channel zero carries terminal bytes. The browser
// supplies listener IDs, the relay assigns connection IDs with the high bit
// set. Replacing the WebSocket retires both maps before another can use them.
class DevLoopback {
  constructor(interpreter) {
    this.incoming = new Map();
    this.outgoing = new Map();
    this.service = new Loopback(interpreter, this);
  }
  open(socket) {
    this.socket = socket;
    this.service.reconnect();
  }
  disconnect() {
    this.socket = null;
    this.incoming.clear();
    this.outgoing.clear();
    this.service.disconnect();
  }
  record(op, id, data) {
    const socket = this.socket;
    if (socket?.readyState !== WebSocket.OPEN) return -5;
    if (socket.bufferedAmount > 1048576) {
      socket.close(4001, 'Output queue full');
      return -6;
    }
    const bytes = new Uint8Array(5 + (data == null ? 0 : data.byteLength ?? 4));
    const view = new DataView(bytes.buffer);
    bytes[0] = op;
    view.setUint32(1, id, true);
    if (typeof data === 'number') view.setInt32(5, data, true);
    else if (data) bytes.set(data, 5);
    socket.send(bytes);
  }
  listen(id, port) {
    if (this.socket) return this.socket.protocol === 'miricl-mux' ? this.record(1, id, port) : -2;
  }
  write(id, bytes) { return this.record(4, this.outgoing.get(id), bytes); }
  credit(id, n) { this.record(5, this.outgoing.get(id), n); }
  close(id) {
    const channel = this.outgoing.get(id);
    if (channel) {
      this.outgoing.delete(id);
      this.incoming.delete(channel);
    }
    if (this.socket?.protocol === 'miricl-mux') this.record(8, channel ?? id);
  }
  receive(bytes, terminal) {
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    const op = bytes[0], channel = view.getUint32(1, true), size = bytes.length - 5;
    if (size > 16384) throw Error();
    if (!channel) {
      if (!op) return terminal(bytes.subarray(5));
      if (op === 9 && !size) return terminal(null);
      throw Error();
    }
    if (op === 4 ? !size : size !== (op === 6 ? 0 : 4)) throw Error();
    const value = size === 4 ? view.getInt32(5, true) : 0;
    const service = this.service;
    if ((op === 2 && value !== 0 || op === 7) && (value > -2 || value < -6)) throw Error();
    if (op === 2 && channel < 0x40000000 && service.handles.get(channel)?.port)
      return value ? service.error(channel, value) : service.bound(channel);
    if (op === 2 && !service.handles.has(channel)) return;
    if (channel < 0x80000000) throw Error();
    const id = this.incoming.get(channel);
    if (op === 3 && !id) {
      const connection = service.accept(value);
      if (connection <= 0) return this.record(8, channel);
      this.incoming.set(channel, connection);
      this.outgoing.set(connection, channel);
      return;
    }
    // Ignore bytes in flight after a guest close.
    if (!id) return;
    if (op === 4) {
      if (!service.data(id, bytes.subarray(5))) throw Error();
    } else if (op === 5 && value > 0 && value <= 16384) service.drain(id);
    else if (op === 6) service.eof(id);
    else if (op === 7) service.error(id, value);
    else throw Error();
  }
}

class DevRepl {
  constructor(interpreter, options = true) {
    if (options === true) options = {};
    if (!options || typeof options !== 'object') throw new TypeError('dev must be true or a configuration object.');
    this.url = new URL(options.url ?? 'ws://127.0.0.1:4006/repl');
    if (!['ws:', 'wss:'].includes(this.url.protocol)) throw new TypeError('The development REPL URL must use ws: or wss:.');
    this.delay = options.reconnectDelay ?? 500;
    if (!Number.isFinite(this.delay) || this.delay < 0) throw new TypeError('reconnectDelay must be a nonnegative number.');
    this.readLine = options.readLine;
    this.onStatus = options.onStatus;
    this.indicator = devStatusIndicator(options.indicator);
    this.interpreter = interpreter;
    this.encoder = new TextEncoder();
    this.closed = false;
    this.evaluate = interpreter.evaluateAsync;
    this.evaluations = Promise.resolve();
    this.queuedEvaluate = (...args) => this.schedule(null, args);
    this.output = interpreter.onOutput;
    this.threadError = interpreter.onThreadError;
    this.forwardOutput = text => { this.send(text); this.output?.(text); };
    this.forwardThreadError = error => { this.send(this.errorText(error)); this.threadError?.(error); };
    interpreter.evaluateAsync = this.queuedEvaluate;
    interpreter.onOutput = this.forwardOutput;
    interpreter.onThreadError = this.forwardThreadError;
    this.network = new DevLoopback(interpreter);
    this.connect();
  }
  schedule(input, args) {
    const next = this.evaluations.then(() => {
      // A decoded line can still be queued behind a running application
      // when the terminal is replaced or disconnected.
      if (input && (input !== this.input || this.closed ||
          this.socket?.readyState !== WebSocket.OPEN)) return;
      this.filesystem?.refresh();
      return this.evaluate.call(this.interpreter, ...args);
    });
    this.evaluations = next.catch(() => {});
    return next;
  }
  status(state) {
    this.state = state;
    this.indicator?.(state);
    this.onStatus?.(state);
  }
  connect() {
    if (this.closed) return;
    this.status('connecting');
    let socket;
    try { socket = new WebSocket(this.url, ['miricl-mux', 'miricl']); }
    catch { this.retry(); return; }
    this.socket = socket;
    socket.binaryType = 'arraybuffer';
    const fresh = () => ({decoder: new TextDecoder('utf-8', {fatal: true}), firstLine: true,
      lines: '', source: '', queuedBytes: 0, queue: Promise.resolve()});
    const terminal = bytes => {
      if (bytes === null) this.input = fresh();
      else this.enqueue(socket, this.input, bytes);
    };
    this.input = fresh();
    socket.onopen = () => {
      if (this.socket === socket && !this.closed) {
        this.network.open(socket);
        this.status('connected');
      }
    };
    socket.onmessage = ({data}) => {
      if (this.closed || socket !== this.socket) return;
      // An editor interrupt or reply must bypass the text evaluation queue.
      if (socket.protocol === 'miricl-mux') {
        try {
          if (typeof data === 'string') throw Error();
          this.network.receive(new Uint8Array(data), terminal);
        } catch { socket.close(4002, 'Invalid record'); }
      } else terminal(typeof data === 'string' ? this.encoder.encode(data) : new Uint8Array(data));
    };
    socket.onerror = () => {};
    socket.onclose = () => {
      if (this.socket === socket && !this.closed) {
        this.input = null;
        this.network.disconnect();
        this.retry();
      }
    };
  }
  enqueue(socket, input, bytes) {
    input.queuedBytes += bytes.byteLength;
    if (input.queuedBytes > 1048576) { socket.close(4002, 'Input queue full'); return; }
    input.queue = input.queue.then(async () => {
      if (this.closed || input !== this.input || socket.readyState !== WebSocket.OPEN) return;
      input.lines += input.decoder.decode(bytes, {stream: true});
      input.queuedBytes -= bytes.byteLength;
      let i;
      while ((i = input.lines.indexOf('\n')) !== -1) {
        const line = input.lines.slice(0, i + 1);
        input.lines = input.lines.slice(i + 1);
        if (line.length + input.source.length > 1048576) throw new Error('REPL input exceeds 1 MiB.');
        try {
          let result;
          if (this.readLine) {
            result = await this.readLine(line.replace(/\r?\n$/u, ''), input.firstLine,
              (...args) => this.schedule(input, args));
            input.firstLine = false;
          } else {
            if (!input.source && line.trim() === ',details') {
              this.send((input.trace || 'No previous error trace.') + '\nmiricl> ', socket);
              continue;
            }
            input.trace = '';
            if (!input.source) this.submission = (this.submission ?? 0) + 1;
            input.source += line;
            result = await this.schedule(input, [input.source,
              {source: '<dev-' + this.submission + '>', revision: this.submission}]);
          }
          if (input !== this.input || this.closed || socket.readyState !== WebSocket.OPEN) return;
          if (!result) continue;
          this.send(result.output, socket);
          if (result.quit) { this.close(4000); return; }
          if (!this.readLine) {
            if (!result.incomplete) input.source = '';
            this.send(result.incomplete ? '...> ' : 'miricl> ', socket);
          }
        } catch (error) {
          if (input !== this.input) return;
          input.source = '';
          input.trace = this.safe(error.backtrace);
          this.send(this.errorText(error), socket);
          if (this.readLine) { socket.close(4003, 'REPL evaluation failed'); return; }
          this.send('miricl> ', socket);
        }
        if (this.closed || input !== this.input || socket.readyState !== WebSocket.OPEN) return;
      }
      if (input.lines.length + input.source.length > 1048576) throw new Error('REPL input exceeds 1 MiB.');
    }).catch(error => {
      if (input !== this.input) return;
      this.send(this.errorText(error), socket);
      socket.close(4002, 'Invalid input');
    });
  }
  retry() {
    if (this.closed) return;
    this.status('disconnected');
    this.timer = setTimeout(() => this.connect(), this.delay);
  }
  send(text, socket = this.socket) {
    if (!text || this.closed || socket !== this.socket || socket?.readyState !== WebSocket.OPEN) return;
    const bytes = this.encoder.encode(text);
    for (let i = 0; i < bytes.length; i += 16384) {
      if (socket.bufferedAmount > 1048576) { socket.close(4001, 'Output queue full'); return; }
      const chunk = bytes.subarray(i, i + 16384);
      if (socket.protocol === 'miricl-mux') this.network.record(0, 0, chunk);
      else socket.send(chunk);
    }
  }
  safe(text) {
    return String(text ?? '').replace(/[\x00-\x09\x0b-\x1f\x7f-\x9f\u061c\u200e\u200f\u2028-\u202e\u2066-\u2069]/gu,
      c => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'));
  }
  errorText(e) {
    return (e.output ?? '') + this.safe(e.diagnostic?.text ? e.diagnostic.text + '\n' :
      'Error: ' + e.message + '\n' + (e.backtrace ?? ''));
  }
  close(code = 1000) {
    if (this.closed) return;
    this.closed = true;
    this.filesystem?.close();
    clearTimeout(this.timer);
    this.network.service.close();
    this.socket?.close(code);
    const vm = this.interpreter;
    if (vm.evaluateAsync === this.queuedEvaluate) vm.evaluateAsync = this.evaluate;
    if (vm.onOutput === this.forwardOutput) vm.onOutput = this.output;
    if (vm.onThreadError === this.forwardThreadError) vm.onThreadError = this.threadError;
    this.status('closed');
  }
}
export {DevRepl};
