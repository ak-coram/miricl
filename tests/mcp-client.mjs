// A sequential stdio client. Closing the transport leaves named REPLs alive.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {createInterface} from 'node:readline';

export function client(command = process.execPath, args = ['mcp/server.mjs'], {timeouts, ...options} = {}) {
  const child = spawn(command, args, {stdio: ['pipe', 'pipe', 'inherit'], ...options});
  const closed = once(child, 'close');
  const output = createInterface({input: child.stdout});
  const lines = output[Symbol.asyncIterator]();
  let serial = 0, pending, failure;
  if (timeouts) {
    // Give the server EOF to shut down its development session. A stalled
    // wrapper or its descendant may still hold stdout open after that.
    function expire() {
      const phase = pending ?? (child.stdin.writable ? 'launcher session' : 'exit after EOF');
      failure ??= new Error(command + ' MCP timed out waiting for ' + phase);
      child.stdin.end();
      output.close();
    }
    const ready = setTimeout(expire, timeouts.ready);
    output.once('line', () => clearTimeout(ready));
    const exit = setTimeout(() => {
      expire();
      child.stdout.destroy();
      child.kill('SIGKILL');
    }, timeouts.exit);
    child.once('close', () => {clearTimeout(ready); clearTimeout(exit);});
  }

  async function exchange(line, id, code) {
    if (failure) throw failure;
    pending = line;
    child.stdin.write(line + '\n');
    const {value, done} = await lines.next();
    if (failure) throw failure;
    assert(!done, 'MCP server closed before replying to ' + line);
    pending = undefined;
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
    if (failure) throw failure;
    assert.equal(code, 0, signal ?? 'MCP server failed');
  }
  return {exchange, request, notify, initialize, call, close,
    get closed() {return !child.stdin.writable;}};
}

export async function connect(command, args, options) {
  const c = client(command, args, options);
  try {
    c.info = await c.initialize();
    c.notify('notifications/initialized');
    return c;
  } catch (error) {
    await c.close().catch(exit => {if (exit !== error) error.cause = exit;});
    throw error;
  }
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
