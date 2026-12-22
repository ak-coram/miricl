// Independent reader for the six-hex-digit protocol used by both clients.
// Keep the body verbatim. JS string lengths do not count UTF-8 bytes.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import net from 'node:net';
import {waitFor} from './repl-bridge-fixture.mjs';

export function packet(text) {
  const data = Buffer.isBuffer(text) ? text : Buffer.from(text);
  return Buffer.concat([Buffer.from(data.length.toString(16).padStart(6, '0')), data]);
}

export async function connectEditor(port) {
  const socket = net.connect(port, '127.0.0.1');
  const decoder = new TextDecoder('utf-8', {fatal: true});
  let pending = Buffer.alloc(0), closed, problem;
  const messages = [];
  socket.on('close', () => { closed = true; });
  socket.on('error', error => { problem = error; });
  socket.on('data', data => {
    pending = Buffer.concat([pending, data]);
    while (pending.length >= 6) {
      const header = pending.subarray(0, 6).toString('latin1');
      assert.match(header, /^[a-fA-F0-9]{6}$/u, 'invalid response header');
      const length = Number.parseInt(header, 16);
      assert.ok(length > 0 && length <= 1048576);
      if (pending.length < length + 6) break;
      messages.push(decoder.decode(pending.subarray(6, length + 6)));
      pending = pending.subarray(length + 6);
    }
  });
  await once(socket, 'connect');
  return {
    socket, messages,
    send(text) { socket.write(packet(text)); },
    async read(pattern, timeout = 15000) {
      let i;
      try {
        await waitFor(() => {
          i = messages.findIndex(text => pattern.test(text));
          if (i >= 0) return true;
          if (problem) throw problem;
          if (closed) throw new Error(`Editor socket on port ${port} closed while waiting for ${pattern}`);
        }, String(pattern), timeout);
      } catch (error) {
        error.message += '\nMessages: ' + JSON.stringify(messages).slice(-1800);
        throw error;
      }
      return messages.splice(i, 1)[0];
    },
    async ended() { await waitFor(() => closed, 'editor socket closure'); },
    async close() {
      socket.end();
      await this.ended();
      assert.equal(pending.length, 0, 'truncated response');
    },
  };
}
