// node tests/mcp-launcher.mjs [build/launchers sh|pwsh | build/npm npm] [--language miricl|miriclj|miriel]
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {parseArgs} from 'node:util';
import {gunzipSync} from 'node:zlib';
import {launcherTimeouts} from './launcher-fixture.mjs';
import {complete, connect} from './mcp-client.mjs';
import {testPorts} from './repl-bridge-fixture.mjs';

const {positionals: [directory = 'build/launchers', mode = 'sh'], values: {language}} = parseArgs({
  allowPositionals: true, options: {language: {type: 'string'}},
});
const languages = ['miricl', 'miriclj'];
if (language !== undefined) assert.ok([...languages, 'miriel'].includes(language), 'Unknown launcher language');
assert(['sh', 'pwsh', 'npm'].includes(mode), 'Expected sh, pwsh or npm');

async function exercise(product, root) {
  // Isolate both the package and its working directory from checkout files.
  const launcher = path.join(root, mode === 'pwsh' ? product + '.ps1' : product);
  const cwd = path.join(root, 'sample application');
  await fs.cp(path.join(directory, product), launcher, {recursive: true});
  await fs.mkdir(cwd);
  const clj = product === 'miriclj', elisp = product === 'miriel';
  const extension = clj ? '.clj' : elisp ? '.el' : '.lisp';
  const records = mode === 'npm' ? null : (await fs.readFile(launcher, 'ascii')).split(/\r?\n/);
  for (const key of clj || elisp ? ['mcpProtocol'] : ['mcpProtocol', 'mcpInspect']) {
    const compressed = records
      ? Buffer.from(records.find(line => line.startsWith('#@' + key + ' ')).slice(key.length + 3), 'base64')
      : await fs.readFile(path.join(launcher, 'assets', key + '.gz'));
    const library = new WebAssembly.Module(gunzipSync(compressed));
    assert.ok(WebAssembly.Module.customSections(library, 'miricl.fasl').length, key);
  }
  for (const file of ['define' + extension, 'recover' + extension])
    await fs.copyFile(new URL('fixtures/mcp/' + file, import.meta.url), path.join(cwd, file));
  const page = '<!doctype html><title>' + product + ' development</title>';
  // Loading an embedded library must never delete a same-named project file.
  await fs.writeFile(path.join(cwd, 'launcher-library.wasm'), 'project file');
  await fs.mkdir(path.join(cwd, 'testdir'));
  await fs.writeFile(path.join(cwd, 'testdir', 'dev.html'), page);

  const env = {...process.env, NODE: process.execPath, PWD: cwd};
  delete env.MIRICL_BUILD_DIR;
  delete env.MIRICL_PROJECT_DIRECTORY;
  const command = mode === 'npm' ? process.execPath : mode;
  const prefix = mode === 'npm' ? [path.join(launcher, 'npm-bin.mjs')] :
    mode === 'pwsh' ? ['-NoProfile', '-File', launcher] : [launcher];
  const options = {cwd, env, timeouts: launcherTimeouts};
  const open = () => connect(command, [...prefix, '--mcp'], options);
  let c = await open();
  const call = (name, args) => c.call(name, args);
  async function session(tool, args, check) {
    const ready = await complete(call, await call(tool, args));
    assert.equal(ready.state, 'ready', ready.error);
    const {name, instance} = ready;
    try {
      assert.match(instance, /\S/);
      await check(ready, {name, instance});
    } finally {
      // Reconnect for cleanup, then surface any timeout during an HTTP check.
      const disconnected = c?.closed ? c : undefined;
      if (!c || disconnected) c = await open();
      const stopped = await call('repl_stop', {name, instance});
      assert(stopped.stopped, stopped.error);
      await disconnected?.close();
    }
  }
  try {
    const id = 'λ\n🦎';
    await c.exchange(JSON.stringify({jsonrpc: '2.0', method: 'ping', id}), id);
    const {tools} = await c.request('tools/list');
    for (const name of ['repl_start', 'repl_eval', 'repl_sessions', 'repl_result', 'repl_stop', 'dev_start'])
      assert(tools.some(tool => tool.name === name), name);
    await session('repl_start', {name: 'sample'}, async (ready, target) => {
      assert.equal(ready.name, 'sample');
      assert.equal(ready.kind, clj || elisp ? product : 'native');
      assert.equal(ready.implementation, 'miricl');
      assert.equal(await fs.readFile(path.join(cwd, 'launcher-library.wasm'), 'utf8'), 'project file');
      assert.match(ready.imageId, /\S/);
      assert(ready.version === null || typeof ready.version === 'string');
      const evaluate = async stem => complete(call, await call('repl_eval', {...target, file: stem + extension}));
      const first = await evaluate('define');
      assert.equal(first.instance, target.instance, first.error);
      assert.match(first.output, /αβγ λ/);
      if (elisp) {
        assert.equal(ready.language, 'elisp');
        assert.equal(first.value, '31');
      } else if (clj) {
        const revision = ready.version === null ? 'nil' : JSON.stringify(ready.version);
        assert.equal(first.value, '[31 32 ' + revision + ' ' + JSON.stringify(ready.clojureVersion) + ']');
      } else assert(first.output.includes('version=[' + (ready.version ?? '') + ']'), first.output);

      await c.close();
      c = undefined;
      c = await open();
      const {sessions} = await call('repl_sessions', {name: target.name});
      const current = sessions.find(s => s.name === target.name);
      assert.equal(current?.instance, target.instance);
      assert.equal(current.imageId, ready.imageId);
      assert.equal(current.version, ready.version);
      const second = await evaluate('recover');
      assert.equal(second.instance, target.instance, second.error);
      if (clj || elisp) assert.equal(second.value, '42', second.error);
      else assert.match(second.output, /\b42\b/, second.error);
    });
    if (elisp) {
      await session('repl_start', {name: 'portable', kind: 'miriel-hir'}, async (ready, target) => {
        assert.equal(ready.mode, 'hir');
        const answer = await complete(call, await call('repl_eval', {...target, code: '(+ 31 11)'}));
        assert.equal(answer.value, '42', answer.error);
      });
    }

    await session('dev_start', {directory: 'testdir', httpPort: testPorts.http,
      websocketPort: testPorts.websocket}, async ready => {
      assert.equal(ready.name, 'testdir');
      const url = new URL(ready.url);
      assert.equal(url.origin, 'http://127.0.0.1:' + testPorts.http);
      assert.equal(url.pathname, '/dev.html');
      assert.equal(Number(url.searchParams.get('ws') ?? 4006), testPorts.websocket);
      const response = await fetch(url, {redirect: 'error'});
      assert.equal(response.status, 200);
      assert.equal(await response.text(), page);
    });
  } finally {await c?.close();}
  // Combined mode binds the development server before the first tool call
  // and releases it on EOF. Diagnostics must never enter the stdio protocol.
  c = await connect(command, [...prefix, '--dev-server', '--mcp', '--directory', 'testdir',
    '--http-port', String(testPorts.http), '--websocket-port', String(testPorts.websocket)], options);
  let url;
  try {
    const data = await c.call('repl_sessions', {name: 'testdir'});
    const dev = data.sessions?.find(s => s.name === 'testdir');
    assert.equal(dev?.browser.state, 'waiting', data.error);
    url = dev.url;
    assert.equal(await (await fetch(url)).text(), page);
    const log = new URL('/build/kernel-repl/testdir/' + dev.instance + '/status.json', url);
    assert(!(await fetch(log)).ok, 'A managed development server must keep the queue private');
  } finally {await c.close();}
  await assert.rejects(fetch(url));
}

for (const product of language ? [language] : languages) {
  const root = await fs.mkdtemp(path.join(tmpdir(), product + ' MCP launcher '));
  try {
    await exercise(product, root);
    console.log(product, mode, 'MCP launcher session, reconnect and development server passed.');
  } finally {await fs.rm(root, {recursive: true, force: true, maxRetries: 3});}
}
