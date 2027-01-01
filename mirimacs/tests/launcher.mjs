// Exercise the built command and the offline npm installation away from the checkout.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {copyFile, mkdir, mkdtemp, readFile, realpath, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {launcherTimeouts} from '../../tests/launcher-fixture.mjs';
import {complete, connect} from '../../tests/mcp-client.mjs';
import {waitFor} from '../../tests/repl-bridge-fixture.mjs';

const launcher = path.resolve(process.argv[2] ?? 'build/mirimacs/node.mjs');
const command = launcher.endsWith('.mjs') ? process.execPath : launcher;
const prefix = launcher.endsWith('.mjs') ? [launcher] : [];
// Windows TEMP may use an 8.3 alias. The MCP queue uses canonical paths.
const cwd = await mkdtemp(path.join(await realpath(tmpdir()), 'mirimacs-launch-'));
const work = path.join(cwd, 'editor project');
const at = name => path.join(work, name);
const env = {...process.env, HOME: cwd, USERPROFILE: cwd, TMPDIR: work, TEMP: work, TMP: work, TERM: 'xterm-256color'};
if (process.platform === 'win32') {
  // An npm prefix can be on a different volume from the working directory.
  const key = Object.keys(env).find(name => name.toUpperCase() === 'PATH') ?? 'PATH';
  const drive = /^c:/iu.test(cwd) ? 'D:' : 'C:';
  env[key] = `${drive}\\npm bin;${env[key] ?? ''}`;
}
function run(args, status = 0, input) {
  const result = spawnSync(command, [...prefix, ...args], {cwd, env, input, encoding: 'utf8'});
  if (result.error) throw result.error;
  assert.equal(result.status, status, args.join(' ') + '\n' + result.stdout + result.stderr);
  return result;
}

// Resolve npm's bin symlink and use only the installed images and loader.
// Each runtime must restore its own adapter and precompiled servers together.
async function testRuntimes() {
  const site = path.dirname(await realpath(launcher));
  const {loadMiricl} = await import(pathToFileURL(path.join(site, 'miricl-loader.mjs')));
  const source = await readFile(new URL('runtimes.lisp', import.meta.url), 'utf8');
  for (const name of ['miriel', 'miriclj']) {
    const vm = await loadMiricl(path.join(site, name + '.wasm.gz'), {processDirectory: false});
    try {
      const clj = name === 'miriclj';
      assert.equal(typeof (clj ? vm.evaluateClojure : vm.evaluateElisp), 'function');
      await vm.evaluateAsync(source, {source: '/tests/runtimes.lisp', eof: true});
      const openLsp = clj ? vm.clojureFunction('mirimacs.internal/page-lsp')() :
        vm.elispFunction('mirimacs--page-lsp')();
      if (clj) assert.equal(typeof vm.clojureFunction('user/start-nrepl!'), 'function');
      else {
        const start = vm.elispFunction('mirimacs--page-server')();
        await assert.rejects(start('lsp', 0));
        await assert.rejects(openLsp('clojure', () => {}));
      }
      const languages = clj ? {clojure: 'miriclj'} : {'common-lisp': 'miricl', elisp: 'miriel'};
      for (const [id, server] of Object.entries(languages)) {
        let reply;
        const send = text => {
          const message = JSON.parse(text);
          if (message.id === id) reply = message;
        };
        const peer = await (clj ? openLsp(send) : openLsp(id, send));
        peer(JSON.stringify({jsonrpc: '2.0', id, method: 'initialize', params: {capabilities: {}}}));
        await waitFor(() => reply, id + ' LSP', launcherTimeouts.ready);
        assert.equal(reply.result?.serverInfo?.name, server, JSON.stringify(reply));
        assert.ok(reply.result.capabilities.hoverProvider);
        peer(JSON.stringify({jsonrpc: '2.0', method: 'exit'}));
      }
    } finally {vm.close();}
  }
}

async function testMcp() {
  const file = 'mcp.el';
  await copyFile(new URL(file, import.meta.url), at(file));
  const code = await readFile(at(file), 'utf8');
  const open = () => connect(command, [...prefix, '--mcp'], {cwd: work, env, timeouts: launcherTimeouts});
  let client = await open();
  try {
    for (const [kind, mode] of [[undefined, 'native'], ['miriel-hir', 'hir']]) {
      const {call} = client;
      const name = 'editor-' + mode;
      const ready = await complete(call, await call('repl_start', {name, kind}));
      assert.equal(ready.state, 'ready', ready.error);
      const target = {name, instance: ready.instance};
      try {
        assert.equal(ready.launcher, 'mirimacs');
        assert.equal(ready.kind, kind ?? 'miriel');
        assert.equal(ready.language, 'elisp');
        assert.equal(ready.mode, mode);
        assert.equal(ready.project, work);
        const evaluate = async input => complete(call, await call('repl_eval', {...target, ...input}));
        const edit = await evaluate({file});
        assert.equal(edit.value, 'radix-tree', edit.error);
        const result = await evaluate({code});
        assert.equal(result.output, 'a\nαbc!', result.error);
      } finally {
        if (client.closed) client = await open();
        const stopped = await client.call('repl_stop', target);
        assert.ok(stopped.stopped, stopped.error);
      }
    }
  } finally {await client.close();}
}

try {
  assert.match(run(['--help']).stdout, /--node-arg.*\n[\s\S]*--directory/u);
  assert.match(run(['--version']).stdout, /mirimacs.*31\.1.*miricl/u);
  for (const dir of ['lib one', 'lib two', 'last', 'conf'])
    await mkdir(at(dir), {recursive: true});
  await copyFile(new URL('launcher.el', import.meta.url), at('lib one/mirimacs-test-launch.el'));
  await copyFile(new URL('script.el', import.meta.url), at('script.el'));
  await writeFile(at('one.txt'), 'a\r\nαbc');
  await writeFile(at('--batch'), 'literal');
  const [printBuffer, diagnostic, requireRadixTree, visit, done] =
    (await readFile(new URL('launcher-eval.el', import.meta.url), 'utf8')).trimEnd().split(/\r?\n/u);
  const result = run(['--node-arg', '--no-warnings', '--node-arg=--trace-warnings',
    '-Q', '-nw', '--batch', '--chdir', work, '--init-directory=conf',
    '-L', 'lib one', '--directory=lib two', '-L', path.delimiter + 'last', '--load=mirimacs-test-launch',
    '-f', 'mirimacs-test-launch', '--insert', 'one.txt', '--execute', printBuffer,
    '--eval=' + diagnostic, '--eval', requireRadixTree]);
  assert.equal(result.stdout, 'loaded a\nαbc');
  assert.match(result.stderr, /diagnostic/u);
  assert.match(result.stderr, /stderr λ!\r?\n/u);
  const batch = run(['--batch', '--chdir', work, '-L', 'lib one', '-l', 'mirimacs-test-launch',
    '-f', 'mirimacs-test-batch-input'], 0, 'αβ\n\nxyz\nend');
  assert.equal(batch.stdout, 'first> second> masked> !!!\ntail> eof> ' +
    '("αβ" 42 3 "end" (end-of-file "Error reading from stdin") (unchanged))');
  assert.doesNotMatch(batch.stderr, /xyz/u);
  assert.equal(run(['-batch', '--chdir=' + work, '--file', '--batch', '+2:3', '--visit=one.txt',
    '--eval', visit]).stdout, '("one.txt" 5 t)');
  assert.equal(run(['--chdir', work, '--script', 'script.el', 'script argument']).stdout, 'script argument');
  assert.equal(run(['-x', at('script.el'), 'return status'], 17).stdout, 'return status');
  assert.equal(run(['--batch', at('one.txt'), '--eval', printBuffer]).stdout, 'a\nαbc');
  if (process.platform === 'win32') {
    const forward = at('one.txt').replaceAll('\\', '/');
    assert.equal(run(['--batch', '--visit=' + forward, '--eval', printBuffer]).stdout, 'a\nαbc');
    assert.equal(run(['--batch', 'editor project\\one.txt', '--eval', printBuffer]).stdout, 'a\nαbc');
  }
  assert.equal(run(['--kill', '--eval', done]).stdout, 'done');
  await copyFile(new URL('exit.el', import.meta.url), at('exit.el'));
  const exit = run(['--batch', '-l', at('exit.el')], 18);
  assert.equal(exit.stdout, 'hook');
  assert.match(exit.stderr, /Error in kill-emacs-hook .*Failed exit hook/u);
  run(['--batch', '--chdir', work, '--', '--batch']);
  assert.match(run(['--batch', '--eval'], 1).stderr, /Missing argument/u);
  const unknown = run(['--batch', '--not-an-option'], 1);
  assert.equal(unknown.stdout, '');
  assert.match(unknown.stderr, /Unknown option/u);
  assert.match(unknown.stderr, /^  command-line-1\(/mu);
  assert.match(run(['--node-arg', 'invalid'], 1).stderr, /Node flag/u);
  await testMcp();
  await testRuntimes();
  console.log('mirimacs launcher, Node flags, command-line actions, scripts, exit statuses, MCP and runtimes passed.');
} finally {await rm(cwd, {recursive: true, force: true, maxRetries: 3});}
