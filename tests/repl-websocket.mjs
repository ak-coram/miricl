// Drive the relay without an interpreter so framing, port permissions and
// flow control failures can be diagnosed independently of a guest library.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import net from 'node:net';
import {connectTerminal, startHost, testPorts, waitFor} from './repl-bridge-fixture.mjs';

const [binary = 'miricl-repl.wasm', runtime = 'node'] = process.argv.slice(2);
const address = '127.0.0.1', port = testPorts.websocket + 4;
const protocols = 'miricl-mux, miricl';
const sockets = new Set();

// A raw client can split a message across frames and interleave a ping.
function frame(opcode, payload, final = true) {
  const bytes = Buffer.from(payload), extended = bytes.length >= 126;
  const header = Buffer.alloc(extended ? 8 : 6);
  header[0] = (final ? 128 : 0) | opcode;
  header[1] = 128 | (extended ? 126 : bytes.length);
  if (extended) header.writeUInt16BE(bytes.length, 2);
  const mask = Buffer.from([19, 37, 53, 71]);
  mask.copy(header, header.length - 4);
  return Buffer.concat([header, bytes.map((byte, i) => byte ^ mask[i % 4])]);
}

function record(op, id, data = []) {
  const bytes = Buffer.alloc(5 + (typeof data === 'number' ? 4 : data.length));
  bytes[0] = op;
  bytes.writeUInt32LE(id, 1);
  if (typeof data === 'number') bytes.writeInt32LE(data, 5);
  else bytes.set(data, 5);
  return bytes;
}

function connect(port) {
  const socket = net.connect(port, address);
  sockets.add(socket);
  let buffer = Buffer.alloc(0), failure;
  socket.on('close', () => sockets.delete(socket));
  socket.on('error', error => {failure = error;});
  socket.on('data', bytes => {buffer = Buffer.concat([buffer, bytes]);});
  async function read(count) {
    await waitFor(() => {
      if (failure) throw failure;
      if (count === undefined && buffer.includes('\r\n\r\n')) count = buffer.indexOf('\r\n\r\n') + 4;
      if (buffer.length >= count) return true;
      assert(!socket.closed, 'Relay closed before sending the expected response');
    }, 'relay response on port ' + port);
    const bytes = buffer.subarray(0, count);
    buffer = buffer.subarray(count);
    return bytes;
  }
  return {socket, read};
}

async function browser(offered, expected, origin = 'http://localhost:8000') {
  const {socket, read} = connect(testPorts.websocket);
  const request = 'GET /repl HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n' +
    'Connection: keep-alive, Upgrade\r\nSec-WebSocket-Version: 13\r\n' +
    'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nOrigin: ' + origin + '\r\n' +
    (offered ? 'Sec-WebSocket-Protocol: ' + offered + '\r\n' : '') + '\r\n';
  socket.write(request.slice(0, -11));
  socket.write(request.slice(-11));
  const response = (await read()).toString();
  if (expected === false) {
    assert.match(response, /^HTTP\/1\.1 400/);
    socket.destroy();
    return;
  }
  assert.match(response, /^HTTP\/1\.1 101/);
  assert.match(response, /Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK\+xOo=/i);
  assert.equal(response.match(/Sec-WebSocket-Protocol: (.+)\r/i)?.[1], expected);
  async function receive(opcode = 2) {
    const header = await read(2);
    assert.equal(header[0], 128 | opcode);
    assert(header[1] <= 126, 'Expected a bounded unmasked server frame');
    return read(header[1] === 126 ? (await read(2)).readUInt16BE() : header[1]);
  }
  return {
    send(...frames) {socket.write(Buffer.concat(frames));},
    receive,
    async closed(code) {
      assert.equal((await receive(8)).readUInt16BE(), code);
      await waitFor(() => socket.closed, 'relay releases browser');
    }
  };
}

let host, terminal;
try {
  host = await startHost(runtime, binary, 'browser-repl');
  const fallback = await browser(protocols, 'miricl');
  fallback.send(frame(8, [3, 232]));
  await fallback.closed(1000);
  await host.close();

  host = await startHost(runtime, binary, 'repl-bridge', '.', {editor: [port]});
  await browser(protocols, false, 'https://example.com');
  const plain = await browser();
  terminal = await connectTerminal();
  await terminal.ready();
  terminal.socket.write('plain input\n');
  assert.equal((await plain.receive()).toString(), 'plain input\n');
  plain.send(frame(2, 'plain reply\n'));
  await waitFor(() => terminal.output.endsWith('plain reply\n'), 'raw terminal reply');
  plain.send(frame(8, [3, 232]));
  await plain.closed(1000);

  for (const [invalid, code] of [
    [Buffer.from([130, 0]), 1002], // Unmasked.
    [frame(1, 'text'), 1003],
    [frame(2, Buffer.alloc(4)), 1002],
    [frame(2, record(99, 0)), 1002],
    [frame(2, record(1, 0, port)), 1002],
    [frame(2, record(1, 0x40000000, port)), 1002],
    [frame(2, record(1, 1, [1, 2, 3])), 1002],
    [frame(2, record(4, 1, [255])), 1002],
    [Buffer.concat([frame(2, Buffer.alloc(16389), false), frame(0, [0])]), 1009],
  ]) {
    const bad = await browser(protocols, 'miricl-mux');
    bad.send(invalid);
    await bad.closed(code);
  }

  const mux = await browser(protocols, 'miricl-mux');
  const send = (...messages) => mux.send(...messages.map(bytes => frame(2, bytes)));
  await terminal.ready();
  terminal.socket.write('terminal query\n');
  assert.deepEqual(await mux.receive(), record(0, 0, Buffer.from('terminal query\n')));
  const busy = net.createServer();
  // Authorizing the port alone leaves it free. Report a failed bind before
  // returning success for a later listen on the same connection.
  try {
    busy.listen(port, address);
    await once(busy, 'listening');
    send(record(1, 1, port));
    assert.deepEqual(await mux.receive(), record(2, 1, -5));
  } finally {await new Promise(resolve => busy.close(resolve));}
  send(record(1, 2, testPorts.tcp));
  assert.deepEqual(await mux.receive(), record(2, 2, -4));
  const listen = record(1, 3, port);
  mux.send(frame(2, listen.subarray(0, 3), false), frame(9, 'ping'), frame(0, listen.subarray(3)));
  assert.equal((await mux.receive(10)).toString(), 'ping');
  assert.deepEqual(await mux.receive(), record(2, 3, 0));
  // Cancel a pending accept, immediately rebind and ignore a late close.
  send(record(8, 3), record(1, 4, port), record(8, 3));
  assert.deepEqual(await mux.receive(), record(2, 4, 0));
  const peer = connect(port);
  const accepted = await mux.receive();
  const id = accepted.readUInt32LE(1);
  assert(id >= 0x80000000);
  assert.deepEqual(accepted, record(3, id, 4));
  const reply = Buffer.from([255, 0, 10, 128, 13]);
  send(record(4, id, reply));
  assert.deepEqual(await peer.read(reply.length), reply);
  assert.deepEqual(await mux.receive(), record(5, id, reply.length));
  const data = Buffer.alloc(16385, 255);
  data.write(':quit\n(miricl:quit)\n(miricl:exit)\n(miriclj/quit)\n(miriclj/exit)\n,details\n');
  peer.socket.end(data);
  let offset = 0;
  while (offset < 16384) {
    const message = await mux.receive();
    assert(message.length > 5 && message.length - 5 <= 16384 - offset);
    const end = offset + message.length - 5;
    assert.deepEqual(message, record(4, id, data.subarray(offset, end)));
    offset = end;
  }
  // The last octet and EOF must wait for credit. Control traffic still flows.
  mux.send(frame(9, 'blocked'));
  assert.equal((await mux.receive(10)).toString(), 'blocked');
  send(record(5, id, offset));
  assert.deepEqual(await mux.receive(), record(4, id, data.subarray(offset)));
  assert.deepEqual(await mux.receive(), record(6, id));
  send(record(0, 0, Buffer.from('terminal reply\n')));
  await waitFor(() => [host, terminal].every(peer => peer.output.endsWith('terminal reply\n')), 'channel zero output');
  for (const peer of [host, terminal])
    assert.doesNotMatch(peer.output, /[\0-\x08\ufffd]|(?:miriclj\/|:)(?:quit|exit)|,details/u);
  send(record(5, id, 16385)); // Excess credit on a live channel.
  await mux.closed(1002);
  console.log(runtime + ' raw and multiplexed WebSocket relay passed.');
} finally {
  for (const socket of sockets) socket.destroy();
  terminal?.socket.destroy();
  await host?.close();
}
