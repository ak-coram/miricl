// A sequential stdio client. Closing the transport leaves named REPLs alive.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {createInterface} from 'node:readline';

export function client(command = process.execPath, args = ['mcp/server.mjs'], options = {}) {
  const child = spawn(command, args, {stdio: ['pipe', 'pipe', 'inherit'], ...options});
  const closed = once(child, 'close');
  const lines = createInterface({input: child.stdout})[Symbol.asyncIterator]();
  let serial = 0;

  async function exchange(line, id, code) {
    child.stdin.write(line + '\n');
    const {value, done} = await lines.next();
    assert(!done, 'MCP server closed before replying to ' + line);
    const reply = JSON.parse(value);
    assert.equal(reply.jsonrpc, '2.0');
    assert.equal(reply.id, id);
    if (code !== undefined) {
      assert.equal(reply.error?.code, code, value);
      assert.match(reply.error.message, /\S/);
      assert(!('result' in reply));
    } else {
      assert(!('error' in reply) && 'result' in reply, value);
      return reply.result;
    }
  }
  function request(method, params, code) {
    const id = ++serial;
    return exchange(JSON.stringify({jsonrpc: '2.0', id, method, params}), id, code);
  }
  function notify(method) {
    child.stdin.write(JSON.stringify({jsonrpc: '2.0', method}) + '\n');
  }
  function initialize() {
    return request('initialize', {protocolVersion: '2025-11-25', capabilities: {},
      clientInfo: {name: 'miricl tests', version: '1'}});
  }
  async function call(name, args = {}) {
    const reply = await request('tools/call', {name, arguments: args});
    assert(reply.content.some(item => item.type === 'text' && typeof item.text === 'string'));
    const data = reply.structuredContent;
    assert.equal(reply.isError, Object.hasOwn(data, 'error'));
    if (reply.isError) assert.match(data.error, /\S/);
    return data;
  }
  async function close() {
    child.stdin.end();
    const [code, signal] = await closed;
    assert.equal(code, 0, signal ?? 'MCP server failed');
  }
  return {exchange, request, notify, initialize, call, close};
}

export async function connect(command, args, options) {
  const c = client(command, args, options);
  try {
    c.info = await c.initialize();
    c.notify('notifications/initialized');
    return c;
  } catch (error) {await c.close(); throw error;}
}

export async function complete(call, receipt) {
  const {name, id, instance} = receipt;
  while (receipt.pending) {
    receipt = await call('repl_result', {name, id, waitMs: 5000});
    assert.equal(receipt.id, id, receipt.error);
    assert.equal(receipt.instance, instance);
  }
  return receipt;
}
