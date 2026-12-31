// node tests/mcp.mjs [kind ...] uses existing builds and runs one kind at a time.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {randomUUID} from 'node:crypto';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import path from 'node:path';
import {createInterface} from 'node:readline';
import {pathToFileURL} from 'node:url';
import {gzipSync} from 'node:zlib';
import {client, complete, connect} from './mcp-client.mjs';

const kinds = process.argv.slice(2);
if (!kinds.length) kinds.push('interpreter');
const name = 'mcp-test-' + randomUUID();
const queue = path.join('build', 'kernel-repl', name);
const original = path.join(process.env.MIRICL_BUILD_DIR ?? '.', 'miricl-interpreter.wasm');
const fixtures = 'tests/fixtures/mcp/';
const empty = Buffer.from([0, 97, 115, 109, 1, 0, 0, 0]);

async function protocol({exchange, request, notify, initialize, call}, directory) {
  await exchange('{', null, -32700);
  await exchange('[]', null, -32600);
  for (const id of [null, 1.5, Number.MAX_SAFE_INTEGER + 1])
    await exchange(JSON.stringify({jsonrpc: '2.0', method: 'ping', id}), null, -32600);
  await request('initialize', {}, -32602);
  await request('tools/list', {}, -32002);
  const info = await initialize();
  assert.equal(info.protocolVersion, '2025-11-25');
  assert(info.capabilities.tools);
  await request('tools/list', {}, -32002);
  notify('notifications/initialized');
  await request('initialize', {}, -32600);
  await request('unknown', {}, -32601);
  await request('tools/call', {name: 'unknown'}, -32602);
  await request('tools/call', {name: 'repl_sessions', arguments: []}, -32602);
  for (const id of ['λ\n🦎', Number.MAX_SAFE_INTEGER])
    await exchange(JSON.stringify({jsonrpc: '2.0', method: 'ping', id}) + '\r', id);

  const {tools} = await request('tools/list');
  const catalog = new Map(tools.map(tool => [tool.name, tool]));
  for (const tool of ['repl_sessions', 'repl_start', 'repl_eval', 'repl_compare', 'repl_inspect',
    'repl_result', 'repl_stop', 'image_size', 'dev_start', 'dev_reload'])
    assert(catalog.has(tool), tool);
  assert.deepEqual(catalog.get('dev_start').inputSchema.required, ['directory']);
  for (const args of [{directory: '..'}, {directory, page: '../outside.html'}, {directory, httpPort: 65536},
    {directory, websocketPort: 0}, {directory, httpPort: 4006}, {directory, page: null}])
    assert((await call('dev_start', args)).error, JSON.stringify(args));
  assert.match((await call('dev_reload', {name, instance: 'x'})).error, /browserId/);
  for (const kind of kinds) assert(catalog.get('repl_start').inputSchema.properties.kind.enum.includes(kind), kind);
  assert.match((await call('repl_start', {name, kind: 'unknown'})).error, /kind/i);
  assert.match((await call('repl_start', {name, kind: 'interpreter', waitMs: -1})).error, /waitMs/i);
  assert.match((await call('repl_eval', {name, file: '', code: ''})).error, /code.*file|file.*code/i);
  assert.match((await call('repl_eval', {name, code: '', limit: 1.5})).error, /limit/i);
  assert.match((await call('repl_sessions', {unrecognized: true})).error, /unknown/i);
  for (const names of [null, {}, ['single'], ['a', null], ['a', 'a']])
    assert((await call('repl_compare', {names, code: ''})).error);
  assert.match((await call('repl_result', {name, id: '../invalid'})).error, /id/i);
  assert.match((await call('repl_stop', {name})).error, /instance/i);
  const {server} = await call('repl_sessions');
  assert.equal(server.version, info.serverInfo.version);
  assert.equal(server.restartRequired, false);

  const file = path.join(directory, 'empty.wasm');
  await fs.writeFile(file, empty);
  for (const invalid of [path.resolve(file), pathToFileURL(file).href, '../outside.wasm', fixtures + 'define.lisp'])
    assert((await call('image_size', {file: invalid})).error, invalid);
  const {image} = await call('image_size', {file});
  assert.equal(image.rawBytes, empty.length);
  assert.equal(image.downloadBytes, empty.length);
  assert.equal(image.gzipBytes, undefined);
  assert.equal(image.sections.reduce((sum, section) => sum + section.bytes, 0), empty.length);

  // A small custom section distinguishes the replacement without changing its code.
  const replacement = path.join(directory, 'replacement.wasm');
  const extra = Buffer.from([0, 2, 1, 120]);
  const bytes = Buffer.concat([empty, extra]);
  await fs.writeFile(replacement, bytes);
  const {delta} = await call('image_size', {file: replacement, baseline: file});
  assert.equal(delta.rawBytes, extra.length);
  assert.equal(delta.downloadBytes, extra.length);
  assert.equal(delta.gzipBytes, undefined);
  assert.equal(delta.sections['custom:x'], extra.length);

  const originalGzip = gzipSync(empty, {level: 0}), replacementGzip = gzipSync(bytes);
  await fs.writeFile(file + '.gz', originalGzip);
  await fs.writeFile(replacement + '.gz', replacementGzip);
  const compressed = await call('image_size', {file: replacement + '.gz', baseline: file + '.gz'});
  assert.equal(compressed.image.rawBytes, bytes.length);
  assert.equal(compressed.image.downloadBytes, replacementGzip.length);
  assert.equal(compressed.image.gzipBytes, replacementGzip.length);
  assert.equal(compressed.baseline.gzipBytes, originalGzip.length);
  assert.equal(compressed.delta.gzipBytes, replacementGzip.length - originalGzip.length);
  assert.equal(compressed.delta.sections['custom:x'], extra.length);
  const mixed = await call('image_size', {file: replacement, baseline: file + '.gz'});
  assert.equal(mixed.image.gzipBytes, undefined);
  assert.equal(mixed.delta.gzipBytes, undefined);
  assert.equal(mixed.delta.downloadBytes, bytes.length - originalGzip.length);

  // Keep the controller live while replacing its input on disk.
  await fs.appendFile(path.join(directory, 'miricl-interpreter.wasm'), extra);
  const live = (await call('repl_sessions')).server;
  assert.equal(live.version, server.version);
  assert.equal(live.restartRequired, true);
}

async function paging(call, request, full) {
  const contains = 'row.λ';
  const lines = full.output.trimEnd().split(/\r?\n/);
  const matches = lines.flatMap((line, i) => line.includes(contains) ? [i + 1] : []);
  const result = args => call('repl_result', {name, id: full.id, ...args});
  const first = await call('repl_eval', {...request, contains, limit: 1});
  assert.equal(first.id, full.id);
  assert.equal(first.output.trimEnd(), 'row.λ one');
  assert.equal(first.window.field, 'output');
  assert.equal(first.window.totalLines, lines.length);
  assert.equal(first.window.matches, matches.length);
  assert.equal(first.window.nextOffset, 1);
  const second = await result({field: 'output', contains, offset: first.window.nextOffset, limit: 1});
  assert.equal(second.window.offset, 1);
  assert.deepEqual(second.window.lineNumbers, [matches[1]]);
  assert.equal(second.output.trimEnd(), 'row.λ two');
  const count = await result({limit: 0});
  assert.equal(count.output, '');
  assert.equal(count.window.matches, lines.length);
  assert.equal((await result({})).output, full.output);
}

async function inspect(call, target) {
  const compiled = await complete(call, await call('repl_eval', {...target, file: fixtures + 'inspect.lisp'}));
  assert.match(compiled.output, /\b42\b/, compiled.error);
  const lookup = async (view, symbol = 'mcp-adjust', pkg = 'CL-USER') => complete(call,
    await call('repl_inspect', {...target, package: pkg, symbol, view}));
  assert.match((await lookup('summary', 'mcp-unknown-function')).error, /mcp-unknown-function/i);
  const summary = await lookup('summary');
  assert.equal(summary.symbolName, 'MCP-ADJUST', summary.error);
  assert(summary.compiled && summary.moduleBytes > 0);
  const linked = await lookup('summary', 'join-thread', 'MIRICL-THREADS');
  assert.equal(linked.linked, true, linked.error);
  assert.notEqual(linked.moduleId, summary.moduleId);
  const plain = await complete(call, await call('repl_eval',
    {...target, file: fixtures + 'disassemble.lisp'}));
  assert(!plain.error, plain.error);
  for (const fn of [linked, summary]) {
    for (const view of ['entry', 'worker']) {
      const listing = await lookup(view, fn.symbolName, fn.actualPackage);
      assert(Number.isInteger(fn[view]), view);
      assert.equal(listing[view], fn[view], listing.error);
      assert.equal(listing.moduleId, fn.moduleId);
      assert.match(listing.output, /\(func\b/);
      assert.match(listing.output, new RegExp('function ' + fn[view] + '\\b'));
      assert.match(plain.output, new RegExp('function ' + fn[view] + '\\b'));
    }
  }
}

async function session(kind, image) {
  const clj = kind.startsWith('miriclj'), elisp = kind.startsWith('miriel');
  const fixture = stem => fixtures + stem + (clj ? '.clj' : elisp ? '.el' : '.lisp');
  let c = await connect();
  const target = {name};
  try {
    const receipt = await c.call('repl_start', {name, kind, image, waitMs: 0});
    assert(receipt.id && receipt.instance && typeof receipt.pending === 'boolean', receipt.error);
    const ready = await complete(c.call, receipt);
    // Failed startups release their own locks. Attempting to stop them
    // in FINALLY would mask the original diagnostic.
    assert.equal(ready.state, 'ready', ready.error);
    target.instance = receipt.instance;
    assert.equal(ready.kind, kind);
    assert.match(ready.implementation, /\S/);
    if (!ready.image) assert.match(ready.version, /\S/);
    const wrong = randomUUID().replaceAll('-', '');
    assert.match((await c.call('repl_stop', {name, instance: wrong})).error, /instance/i);
    assert((await c.call('repl_eval', {...target, file: pathToFileURL(fixture('define')).href})).error);

    // Disconnect before collecting the result. A fast worker may finish even
    // with waitMs=0, so always recover the answer using the original id.
    const request = {...target, file: fixture('define'), key: 'initialize-counter'};
    assert.match((await c.call('repl_eval', {...request, instance: undefined})).error, /instance/i);
    const submitted = await c.call('repl_eval', {...request, waitMs: 0});
    assert.equal(typeof submitted.pending, 'boolean', submitted.error);
    await c.close();
    c = await connect();
    const {call} = c;
    const first = await complete(call, await call('repl_result', {name, id: submitted.id}));
    assert.equal(first.instance, target.instance, first.error);
    assert.equal(first.id, submitted.id);
    assert.match(first.output, /αβγ λ/);
    const retried = await call('repl_eval', request);
    assert.equal(retried.id, submitted.id, retried.error);
    assert.equal(retried.output, first.output);
    assert.match((await call('repl_eval', {...request, file: fixture('recover')})).error, /key/i);
    if (kind === 'interpreter') await paging(call, request, first);
    if (elisp) {
      assert.equal(ready.language, 'elisp');
      assert.equal(ready.mode, kind === 'miriel-hir' ? 'hir' : 'native');
      assert.equal(first.value, '31');
    } else if (clj) {
      assert.equal(first.namespace, 'mcp.tests');
      const revision = ready.version === null ? 'nil' : JSON.stringify(ready.version);
      assert.equal(first.value, '[31 32 ' + revision + ' ' + JSON.stringify(ready.clojureVersion) + ']');
    } else {
      assert(first.output.includes('version=[' + (ready.version ?? '') + ']'), first.output);
      assert.match(first.output, /\b31[\s,]+32\b/);
    }

    const failure = await complete(call, await call('repl_eval', {...target, file: fixture('error')}));
    assert.match(failure.error, /mcp-unknown/i);
    const status = (await call('repl_sessions')).sessions.find(s => s.name === name);
    assert.equal(status.instance, target.instance);
    assert.equal(status.version, ready.version);
    if (image) {
      assert.equal(status.image, path.resolve(image));
      assert(!status.changed.includes('image'));
      await fs.writeFile(image, empty);
      assert.equal((await call('repl_sessions')).server.restartRequired, false);
    }
    const code = await fs.readFile(fixture('recover'), 'utf8');
    const recovery = await call('repl_eval', {...target, code});
    if (image) assert(recovery.changed.includes('image'));
    const recovered = await complete(call, recovery);
    assert(!recovered.error, recovered.error);
    if (clj || elisp) {
      if (clj) assert.equal(recovered.namespace, first.namespace);
      assert.equal(recovered.value, '42');
    } else assert.match(recovered.output, /\b42\b/);
    if (kind === 'native') await inspect(call, target);
    return target;
  } finally {
    try {
      if (target.instance) assert((await c.call('repl_stop', target)).stopped);
    } finally {await c.close();}
  }
}

async function compare(call, image) {
  const peer = name + '-peer', file = fixtures + 'compare.lisp';
  const peerQueue = path.join('build', 'kernel-repl', peer);
  await fs.mkdir(peerQueue);
  let started;
  try {
    started = await call('repl_start', {name: peer, kind: 'interpreter', image});
    started = await complete(call, started);
    assert.equal(started.state, 'ready', started.error);
    const run = names => call('repl_compare', {names, file});
    assert((await run([name, name])).error);
    assert((await run([name, name + '-missing'])).error);
    // Neither failed preflight may increment the first session's counter.
    const {results, notStarted, error} = await run([name, peer]);
    assert.deepEqual(notStarted, [], error);
    assert.deepEqual(results.map(r => r.name), [name, peer]);
    assert.match(results[0].output, /counter=32\b/);
    assert.match(results[1].output, /counter=101\b/);
  } finally {
    if (started?.instance && !started.error)
      assert((await call('repl_stop', {name: peer, instance: started.instance})).stopped);
    await fs.rm(peerQueue, {recursive: true, force: true});
  }
}

// Restart under the same name as a CLI owner. Stale requests must fail,
// and even the current instance cannot authorize stopping this REPL via MCP.
async function unmanaged(call, previous, image) {
  const child = spawn(process.execPath, ['mcp/server.mjs', 'start', name, 'interpreter', image],
    {stdio: ['ignore', 'pipe', 'inherit']});
  const closed = once(child, 'close');
  try {
    const lines = createInterface({input: child.stdout})[Symbol.asyncIterator]();
    const {instance} = JSON.parse((await lines.next()).value);
    assert.notEqual(instance, previous.instance);
    const file = fixtures + 'define.lisp';
    assert.match((await call('repl_eval', {...previous, file})).error, /instance/i);
    assert.match((await call('repl_stop', previous)).error, /instance/i);
    assert.match((await call('repl_stop', {name, instance})).error, /MCP/i);
    assert.match((await complete(call, await call('repl_eval', {name, instance, file}))).output, /αβγ λ/);
    await compare(call, image);
  } finally {child.kill(); await closed;}
}

await fs.mkdir('build/kernel-repl', {recursive: true});
await fs.mkdir(queue);
const directory = await fs.mkdtemp('build/mcp-test-');
try {
  await fs.copyFile(original, path.join(directory, 'miricl-interpreter.wasm'));
  const c = client(process.execPath, ['mcp/server.mjs'],
    {env: {...process.env, MIRICL_BUILD_DIR: directory}});
  try {await protocol(c, directory);} finally {await c.close();}
  const image = path.join(directory, 'copy.wasm');
  let previous;
  for (const kind of kinds) {
    console.log('Testing MCP REPL', kind);
    if (kind === 'interpreter') {
      await fs.copyFile(original, image);
      previous = await session(kind, image);
    } else await session(kind);
  }
  if (previous) {
    await fs.copyFile(original, image);
    const next = await connect();
    try {await unmanaged(next.call, previous, image);} finally {await next.close();}
  }
} finally {
  await fs.rm(directory, {recursive: true, force: true});
  await fs.rm(queue, {recursive: true, force: true});
}
