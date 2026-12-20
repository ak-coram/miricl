// Exercise the same Lisp service and raw TCP clients on all four transports.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import net from 'node:net';
import {setTimeout as delay} from 'node:timers/promises';
import {HostLoopback, checkPorts} from '../scripts/host-loopback.mjs';
import {openBrowser} from './editor-browser.mjs';
import {connectTerminal, createWebapp, startHost, testPorts, waitFor} from './repl-bridge-fixture.mjs';

const [image = 'miricl.wasm', binary = 'miricl-repl.wasm', runtime = 'node', mode = 'local'] = process.argv.slice(2);
const web = mode === 'browser';
const port = testPorts.tcp + 6;
const directory = await createWebapp(image);
const clients = new Set();
const occupied = net.createServer();
const address = '127.0.0.1';
const startup = '(load "/editor-echo.lisp")';
const listen = '(echo-start ' + port + ')';
let host, browser, page, terminal;

async function submit(source, pattern) {
  const offset = host.output.length;
  host.child.stdin.write(source + '\n');
  await waitFor(() => {
    if (host.child.exitCode !== null) throw Error(runtime + ' exited during ' + source);
    return pattern.test(host.output.slice(offset));
  }, source, 30000);
}

async function connect(target = port) {
  const peer = net.connect(target, address);
  clients.add(peer);
  peer.on('close', () => clients.delete(peer));
  peer.on('error', () => {});
  await once(peer, 'connect');
  return peer;
}

// Make overlapping requests on one turn so neither bind can finish before
// the quota check. Use the same callback table as the Wasm guest.
async function automaticPorts() {
  const table = new WebAssembly.Table({initial: 1, element: 'anyfunc'});
  const guest = {vm: {'loopback-services': table, 'loopback-ready'() {}}, threads: {schedule() {}}};
  for (const count of [-1, 0.5, '1', 9])
    assert.throws(() => new HostLoopback(guest, [], count), RangeError);
  assert.throws(() => checkPorts([0]), RangeError);
  assert.throws(() => checkPorts([port], [], 8), RangeError);
  checkPorts([port], [], 7);
  const transport = new HostLoopback(guest, [port], 2);
  const call = table.get(0);
  try {
    const fixed = call(1, port);
    await waitFor(() => call(2, fixed) === port, 'fixed port bound');
    const first = call(1, 0), cancelled = call(1, 0);
    assert.ok(first > 0 && cancelled > 0);
    assert.equal(call(2, first), 0);
    assert.equal(call(1, 0), -6);
    assert.equal(call(7, cancelled), 1);
    const second = call(1, 0);
    assert.ok(second > 0);
    await waitFor(() => call(2, first) > 0 && call(2, second) > 0, 'automatic ports bound');
    const assigned = call(2, first);
    assert.notEqual(assigned, call(2, second));
    assert.equal(call(1, 0), -6);
    await connect(assigned);
    await waitFor(() => call(6, first, 0, 1) === 1, 'automatic listener ready');
    assert.ok(call(3, first) > 0);
    assert.equal(call(7, first), 1);
    assert.equal(call(1, assigned), -4);
    const replacement = call(1, 0);
    await waitFor(() => call(2, replacement) > 0, 'automatic slot reused with a live client');
  } finally {
    transport.close();
  }
}

async function echo(data, split = false) {
  const peer = await connect();
  const result = [], done = once(peer, 'end', {signal: AbortSignal.timeout(30000)});
  peer.on('data', bytes => result.push(bytes));
  if (split) {
    peer.write(data.subarray(0, 1));
    await delay(20);
    peer.cork();
    peer.write(data.subarray(1, 257));
    peer.write(data.subarray(257, 8000));
    peer.uncork();
    peer.end(data.subarray(8000));
  } else peer.end(data);
  await done;
  const got = Buffer.concat(result);
  assert.equal(got.length, data.length);
  assert.ok(got.equals(data), 'echo must preserve every octet');
}
async function unavailable() {
  await assert.rejects(connect(), error => error.code === 'ECONNREFUSED');
}

async function saturate() {
  const active = [];
  for (let i = 0; i < 16; ++i) {
    const peer = await connect();
    active.push(peer);
    const reply = once(peer, 'data', {signal: AbortSignal.timeout(10000)});
    peer.write(Buffer.of(i));
    assert.deepEqual((await reply)[0], Buffer.of(i));
  }
  const refused = await connect();
  refused.resume();
  await waitFor(() => refused.destroyed, 'excess peer refused');
  await submit('(+ 17 26)', /\b43\b/u);
  const ended = active.map(peer => once(peer, 'end', {signal: AbortSignal.timeout(10000)}));
  for (const peer of active) peer.end();
  await Promise.all(ended);
  await echo(Buffer.of(0, 255));
}

try {
  if (!web && runtime === 'node') await automaticPorts();
  await fs.copyFile('tests/fixtures/editor-echo.lisp', directory + '/editor-echo.lisp');
  occupied.listen(port + 1, address);
  await once(occupied, 'listening');
  host = await startHost(runtime, binary, web ? 'dev-server+repl-bridge' : 'local', directory,
    {editor: [port, port + 1]});
  if (web) {
    browser = await openBrowser();
    page = await browser.open('http://' + address + ':' + testPorts.http + '/?dev');
    await page.wait('globalThis.ready && app.dev.state === "connected"');
    assert.equal(await page.evaluate('app.dev.socket.protocol'), 'miricl-mux');
    terminal = await connectTerminal();
    await terminal.ready();
  }
  await unavailable();
  await submit(startup, /\bT\b/);
  await unavailable();
  await submit('(echo-denied 0)', /:BIND-FAILED/);
  await submit('(echo-denied ' + (port + 2) + ')', /:BIND-FAILED/);
  await submit('(echo-denied ' + (port + 1) + ')', /:BIND-FAILED/);
  await submit('(echo-cancel ' + port + ')', /:ECHO-CANCELLED/);
  await submit(listen, /:ECHO-READY/);
  await submit('(echo-denied ' + port + ')', /:BIND-FAILED/);
  await saturate();
  const bytes = Buffer.alloc(1048576 + 82);
  for (let i = 0; i < bytes.length; i++) bytes[i] = i & 255;
  const small = bytes.subarray(0, 8195);
  await Promise.all([echo(bytes, true), echo(small), echo(bytes.subarray(0, 32931), true)]);
  const lost = await connect();
  lost.write(small);
  lost.destroy();
  await echo(small);
  const stalled = await connect();
  stalled.pause();
  for (let i = 0; i < 6; i++) stalled.write(bytes);
  await echo(small);
  await submit('(+ 17 25)', /\b42\b/);
  stalled.destroy();
  const busy = submit('(progn (write-line "BUSY") (finish-output) (loop repeat 10000 do (miricl-threads:thread-yield)) :finished)', /:FINISHED/);
  await echo(small);
  await busy;
  if (web) {
    const client = await connect();
    client.write(small.subarray(0, 7));
    assert.deepEqual((await once(client, 'data'))[0], small.subarray(0, 7));
    // Keep an application evaluation in progress until another echo peer
    // arrives. A line decoded for the old terminal must never run later.
    await page.evaluate('globalThis.running = app.evaluateAsync(' +
      '"(let ((n *echo-count*)) (loop until (> *echo-count* n) do (sleep 0.01)) :released)"); true');
    terminal.socket.write('(setf *app-count* 99)\n');
    await page.wait('app.dev.input.source.includes("99")');
    terminal.socket.end('(+ 40');
    await waitFor(() => terminal.ended, 'plain terminal closed');
    terminal = await connectTerminal();
    await terminal.ready();
    await echo(small);
    assert.match(await page.evaluate('running.then(result => result.output)'), /:RELEASED/);
    assert.match(await terminal.send('*app-count*'), /\b41\b/);
    assert.match(await terminal.send('(+ 40 2)'), /\b42\b/);
    client.write(small.subarray(0, 7));
    assert.deepEqual((await once(client, 'data'))[0], small.subarray(0, 7));
    const closed = once(client, 'close');
    await page.evaluate('app.dev.socket.close(4001)');
    await closed;
    await page.wait('statuses.filter(x => x === "connected").length >= 2');
    await echo(small);
    assert.match(await terminal.send('(incf *app-count*)'), /\b42\b/);
    const old = await connect();
    old.resume();
    const ended = once(old, 'close');
    await page.reload();
    await ended;
    await page.wait('globalThis.ready && app.dev.state === "connected"');
    await terminal.ready();
    await unavailable();
    assert.match(await terminal.send('*app-count*'), /\b41\b/);
    // Let another page request a listener while the first page still
    // owns the WebSocket. Startup has to yield during the handshake.
    const waiting = await browser.open('http://' + address + ':' + testPorts.http + '/?dev');
    await waiting.wait('globalThis.ready && statuses.includes("disconnected")');
    await waiting.evaluate(`globalThis.starting = app.evaluateAsync(${JSON.stringify(startup + '\n' + listen)})
      .then(result => globalThis.started = result.output); true`);
    await waiting.wait('statuses.filter(x => x === "disconnected").length >= 2');
    assert.equal(await waiting.evaluate('!!globalThis.started'), false);
    await unavailable();
    await page.close();
    page = waiting;
    assert.match(await page.evaluate('starting'), /:ECHO-READY/);
    await terminal.ready();
    await echo(small);
    assert.deepEqual(browser.errors, []);
  }
  await submit('(echo-stop)', /:ECHO-STOPPED/);
  await unavailable();
  await submit(listen, /:ECHO-READY/);
  await echo(small, true);
  await submit('(echo-stop)', /:ECHO-STOPPED/);
  await submit('(+ 1 98)', /\b99\b/);
  if (web) host.child.stdin.write('(miricl:quit)\n');
  else {
    await submit('(echo-once ' + port + ')', /:ECHO-READY/);
    host.child.stdin.end();
    await delay(120);
    await echo(small);
  }
  await host.waitForExit();
  console.log(runtime, mode, 'loopback echo, cancellation, backpressure and reconnect passed.');
} catch (error) {
  console.error('Host output', host?.output.slice(-2200), 'diagnostics', host?.diagnostics.slice(-1600));
  throw error;
} finally {
  occupied.close();
  for (const peer of clients) peer.destroy();
  terminal?.socket.destroy();
  await browser?.close();
  await host?.close();
  await fs.rm(directory, {recursive: true, force: true});
}
