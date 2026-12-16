// Independent nREPL bencode fixture. Use byte lengths and literal reference
// messages to catch differences even if both endpoints made the same mistake.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import net from 'node:net';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';

export async function readForms(file) {
  const sections = (await readFile(new URL(file, import.meta.url), 'utf8')).split(/^;; ([-a-z]+)\r?\n/mu);
  const code = {};
  for (let i = 1; i < sections.length; i += 2) code[sections[i]] = sections[i + 1].trimEnd();
  return code;
}

const utf8 = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true});
const bytes = value => Buffer.from(value);
const incomplete = Symbol('incomplete');
const terminator = bytes('e');

export function encode(value) {
  if (Number.isSafeInteger(value)) return bytes('i' + value + 'e');
  if (typeof value === 'string') value = bytes(value);
  if (Buffer.isBuffer(value)) return Buffer.concat([bytes(value.length + ':'), value]);
  if (Array.isArray(value)) return Buffer.concat([bytes('l'), ...value.map(encode), terminator]);
  assert.ok(value && typeof value === 'object');
  const keys = Object.keys(value).sort((a, b) => Buffer.compare(bytes(a), bytes(b)));
  return Buffer.concat([bytes('d'), ...keys.flatMap(k => [encode(k), encode(value[k])]), terminator]);
}

function decode(source) {
  let index = 0;
  function peek() {
    if (index >= source.length) throw incomplete;
    return String.fromCharCode(source[index]);
  }
  function decimal(stop) {
    const start = index;
    while (peek() !== stop) {
      assert.ok(index - start < 20);
      index++;
    }
    const number = source.toString('ascii', start, index++);
    assert.match(number, /^(?:0|-?[1-9]\d*)$/u);
    assert.ok(Number.isSafeInteger(+number));
    return +number;
  }
  function parse(depth = 0) {
    assert.ok(depth < 48);
    const kind = peek();
    if (kind === 'i') {index++; return decimal('e');}
    if (kind === 'l') {
      index++;
      const list = [];
      while (peek() !== 'e') list.push(parse(depth + 1));
      index++;
      return list;
    }
    if (kind === 'd') {
      index++;
      const map = {};
      let previous;
      while (peek() !== 'e') {
        const key = parse(depth + 1);
        assert.equal(typeof key, 'string');
        if (previous !== undefined) assert.ok(Buffer.compare(bytes(previous), bytes(key)) < 0,
          'nREPL dictionary keys out of order or duplicated: ' + previous + ', ' + key);
        previous = key;
        Object.defineProperty(map, key, {value: parse(depth + 1), enumerable: true});
      }
      index++;
      return map;
    }
    const length = decimal(':');
    assert.ok(length >= 0);
    if (index + length > source.length) throw incomplete;
    const value = utf8.decode(source.subarray(index, index + length));
    index += length;
    return value;
  }
  try {return [parse(), source.subarray(index)];}
  catch (error) {if (error === incomplete) return undefined; throw error;}
}

export function endpoint(socket) {
  const messages = [];
  let input = Buffer.alloc(0), closed = false, failure, sequence = 0;
  socket.on('close', () => {closed = true;});
  socket.on('error', error => {failure = error;});
  socket.on('data', chunk => {
    input = Buffer.concat([input, chunk]);
    for (;;) {
      const pair = decode(input);
      if (!pair) return;
      const [message, rest] = pair;
      messages.push(message);
      input = rest;
    }
  });
  async function waitFor(test, reason, timeout = 20000) {
    const deadline = Date.now() + timeout;
    while (!test()) {
      if (failure) throw failure;
      if (closed || Date.now() > deadline)
        throw new Error(reason + ' (' + (closed ? 'socket closed' : 'timed out') + '): ' +
          JSON.stringify(messages).slice(-1800));
      await delay(10);
    }
  }
  function send(message, id = 'msg-' + ++sequence) {
    socket.write(encode({id, ...message}));
    return id;
  }
  async function expect(id, predicate = () => true) {
    const matches = packet => packet.id === id && predicate(packet);
    await waitFor(() => messages.some(matches), 'Waiting for request ' + id);
    return messages.find(matches);
  }
  async function complete(id) {
    await expect(id, packet => packet.status?.includes('done'));
    const replies = messages.filter(message => message.id === id);
    assert.equal(replies.filter(message => message.status?.includes('done')).length, 1, id);
    return replies;
  }
  return {socket, messages, waitFor, send, expect, complete, get closed() {return closed;},
    request: (message, id) => complete(send(message, id)), close: () => socket.destroy()};
}

export async function connect(port) {
  const socket = net.createConnection({host: '127.0.0.1', port});
  const peer = endpoint(socket);
  await once(socket, 'connect');
  return peer;
}
