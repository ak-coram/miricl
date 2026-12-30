// Exercise the standalone launcher or the binary installed from its npm tarball.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {copyFile, mkdir, mkdtemp, readFile, realpath, rm, writeFile} from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {gunzipSync} from 'node:zlib';

const cwd = await mkdtemp(path.join(os.tmpdir(), 'miriel-launcher-'));
const at = name => path.join(cwd, name);
const launcher = path.resolve(process.argv[2] ?? 'build/launchers/miriel');
const npm = process.argv[3] === 'npm';
function run(args, input = '', status = 0) {
  const result = spawnSync(npm ? launcher : 'sh', npm ? args : ['./miriel', ...args],
    {cwd, input, encoding: 'utf8'});
  if (result.error) throw result.error;
  assert.equal(result.status, status, args.join(' ') + '\n' + result.stdout + result.stderr);
  return result;
}
function frame(method, params = {}, id) {
  const data = JSON.stringify({jsonrpc: '2.0', method, id, params});
  return 'Content-Length: ' + Buffer.byteLength(data) + '\r\n\r\n' + data;
}
async function checkModules() {
  const project = at('js application');
  const file = name => path.join(project, name);
  const command = (...args) => ['--directory', project, ...args];
  const fixture = new URL('../../tests/fixtures/launcher-js.mjs', import.meta.url);
  const manifest = file('package.json');
  const useEntry = JSON.stringify({private: true, miricl: {entries: ['./local.mjs']}});
  await mkdir(file('src'), {recursive: true});
  await copyFile(fixture, file('local.mjs'));
  await writeFile(manifest, useEntry);
  const get = '(js-invoke (js-module "./local.mjs") "answer")';
  assert.match(run(command('--prepare-deps')).stdout, /@entries-modules\.js\.gz/u);
  assert.equal(run(command('-e', get)).stdout.trim(), '42');
  assert.match(run(command('--prepare-deps', '--update-deps'), '', 1).stderr, /only one/u);
  assert.match(run(command('--js-entry', 'pkg'), '', 1).stderr, /--prepare-deps/u);
  run(command('--update-deps', '--js-entry', './local.mjs'));
  assert.equal(await readFile(manifest, 'utf8'), useEntry);
  await writeFile(manifest, JSON.stringify({miricl: {entries: 'bad'}}));
  assert.match(run(command('--prepare-deps'), '', 1).stderr, /package\.json miricl\.entries/u);
  // A failed preparation keeps the last working bundle.
  await rm(file('local.mjs'));
  assert.equal(run(command('--hir', '-e', get)).stdout.trim(), '42');
  await writeFile(manifest, JSON.stringify({dependencies: {semver: 'bad range'}}));
  assert.match(run(command('--prepare-deps', '--js-entry', 'semver/functions/valid'), '', 1).stderr,
    /package\.json dependencies.*invalid npm version range.*semver/u);
  await writeFile(manifest, '{}');
  await writeFile(file('src/broken.el'), '(js-module');
  assert.match(run(command('--prepare-deps'), '', 1).stderr, /broken\.el.*end-of-file/u);
  await rm(file('src/broken.el'));
  await writeFile(file('src/unloaded.el'), '(error "Preparation must not evaluate user files")');
  await writeFile(file('deps/ignored.el'), '(js-module "./ignored.mjs")');
  await copyFile(new URL('js-project.el', import.meta.url), file('src/project.el'));
  assert.match(run(command('--prepare-deps')).stdout, /No JavaScript modules selected/u);
  for (const suffix of ['modules.js.gz', 'sources.json'])
    await assert.rejects(readFile(file('deps/@entries-' + suffix)), {code: 'ENOENT'});
  const app = ['-l', 'src/project.el', '-e', '(project-answer)'];
  for (const [target, module] of [['node', './node.mjs'], ['browser', './web.mjs']]) {
    await copyFile(fixture, file(module));
    run(command('--target', target, '--prepare-deps'));
    const index = JSON.parse(await readFile(file('deps/@entries~' + target + '-sources.json'), 'utf8'));
    assert.deepEqual(index.modules.map(row => row[0]), [module]);
    await rm(file(module));
  }
  for (const target of ['node', 'browser'])
    assert.equal(run(command('--target', target, ...app)).stdout.trim(), '42');
}

try {
  if (!npm) await copyFile(launcher, at('miriel'));
  await copyFile(new URL('launcher.el', import.meta.url), at('launcher.el'));
  const directory = npm && path.dirname(await realpath(launcher));
  const records = !npm && (await readFile(at('miriel'), 'ascii')).split('\n');
  for (const key of ['main', 'mcp', 'mcpLanguage']) {
    const source = npm
      ? key === 'main' ? await readFile(path.join(directory, 'main.mjs'))
        : gunzipSync(await readFile(path.join(directory, 'assets', key + '.gz')))
      : gunzipSync(Buffer.from(records.find(line => line.startsWith('#@' + key + ' ')).split(' ')[1], 'base64'));
    assert(!/evaluateClojure|clojureFunction/u.test(source), key + ' includes the Clojure adapter');
  }
  await checkModules();
  const repl = run(['--hir'], "(* 6\n 7)\n(1+ *)\n(setq side t) 2\n(list * ** (boundp 'side))\n");
  assert.deepEqual(repl.stdout.trim().split(/\r?\n/u), ['42', '43', '(43 42 nil)']);
  assert.match(repl.stderr, /More than one/u);
  const saved = 'work.wasm.gz';
  const load = run(['--native', '-l', 'launcher.el', '-e', '(list miriel-origin load-in-progress)',
    '--eval', '(funcall miriel-add 40)', '--save-image', saved]);
  assert.equal(load.stdout.trim(), '(("launcher.el" t t) nil)\n42');
  assert(WebAssembly.validate(gunzipSync(await readFile(at(saved)))));
  assert.equal(run(['--image', saved, '--hir', '--eval', '(funcall miriel-add 41)']).stdout.trim(), '43');
  await copyFile(new URL('url.el', import.meta.url), at('url.el'));
  const targets = ['browser', 'node', 'wasi'];
  for (const target of targets) {
    // Neither unselected backend is available at build time. Remove the
    // selected one as well before restoring the application's snapshot.
    const lib = 'url-' + target + '.el', image = 'url-' + target + '.wasm';
    await copyFile(new URL(lib, import.meta.url), at(lib));
    run(['--target', target, '-l', 'url.el', '--save-image', image]);
    await rm(at(lib));
    const markers = targets.map(key => `(intern-soft "${key}-response")`).join(' ');
    assert.equal(run(['--image', image, '-e',
      `(list (miriel-build-target) (miriel-host-kind) (test-url "/") ${markers})`]).stdout.trim(),
    `(:${target} :node (${target}-response "/") ${targets.map(t => t === target ? t + '-response' : 'nil').join(' ')})`);
  }
  for (const name of ['bad', 'all,node', 'browser,browser', 'browser,', 'node,portable'])
    assert.match(run(['--target', name, '-e', '42'], '', 1).stderr, /--target/u);
  assert.match(run(['--target', 'browser', '--target', 'node'], '', 1).stderr, /--target/u);
  assert.equal(run(['-e', "(require 'launcher)", '-e', '(funcall miriel-add 40)']).stdout.trim(), 'launcher\n42');
  assert.equal(run(['--script', '-', '-e', 'loaded'], '(setq loaded (list lexical-binding 42))').stdout.trim(), '(nil 42)');
  run(['--eval', '(miriel-quit 7)'], '', 7);
  run(['--eval', '(car 1)'], '', 1);
  await writeFile(at('warn.el'), '(unknown-function)\n');
  await writeFile(at('arity.el'), '(car)\n');
  await writeFile(at('broken.el'), ')\n');
  await writeFile(at('clean.el'), '(car (list 42))\n');
  run(['--lint', 'clean.el']);
  assert.match(run(['--lint', 'warn.el'], '', 2).stdout, /unknown-function/u);
  assert.match(run(['--lint', 'arity.el'], '', 3).stdout, /invalid-arity/u);
  assert.match(run(['--lint', 'broken.el'], '', 3).stdout, /syntax/u);
  const init = frame('initialize', {processId: null, rootUri: null, capabilities: {}}, 1);
  const lsp = run(['--lsp', '--stdio'], init + frame('initialized') + frame('shutdown', null, 2) + frame('exit'));
  assert.match(lsp.stdout, /"completionProvider"/u);
  assert.doesNotMatch(lsp.stdout, /"error"\s*:/u);
  console.log('Isolated miriel launcher, terminal, scripts, images, dependencies, lint and stdio LSP passed.');
} finally {
  await rm(cwd, {force: true, recursive: true});
}
