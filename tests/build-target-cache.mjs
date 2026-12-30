// node tests/build-target-cache.mjs [build/launchers] [sh|pwsh]
import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {promisify} from 'node:util';

const [directory = 'build/launchers', shell = 'sh'] = process.argv.slice(2);
const cwd = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl build targets '));
const file = path.join(cwd, shell === 'pwsh' ? 'miricl.ps1' : 'miricl');
const command = shell === 'sh' ? [file] : ['-NoProfile', '-File', file];
const run = promisify(execFile);
const system = 'target-cache/app';
const expected = {
  node: '(:NODE :NODE NIL :NODE :NODE ("./node.mjs"))',
  browser: '(:BROWSER NIL :BROWSER :BROWSER :NODE ("./browser.mjs"))',
  'browser,node': '((:BROWSER :NODE) :NODE :BROWSER :NODE :NODE ("./pair.mjs"))',
  wasi: '(:WASI NIL NIL :WASI :NODE NIL)',
  all: '(:ALL :NODE :BROWSER :NODE :NODE NIL)',
  portable: '(:PORTABLE NIL NIL :PORTABLE :NODE NIL)',
};

async function launch(...args) {
  const child = run(shell, [...command, ...args],
    {cwd, env: {...process.env, NODE: process.execPath}, timeout: 90000});
  child.child.stdin.end();
  return (await child).stdout;
}

async function check(target, ...args) {
  const output = await launch('--non-interactive', ...args, '--eval', '(report-target)');
  assert.ok(output.includes('CACHE ' + expected[target]), target + '\n' + output);
}

try {
  await fs.cp(new URL('fixtures/build-target-cache/', import.meta.url), cwd, {recursive: true});
  await fs.copyFile(path.resolve(directory, 'miricl'), file);
  // Prepare the pair in reverse order. Both spellings must find the same graph.
  const graphs = [['node', 'node', 'node'], ['browser', 'browser', 'browser'],
    ['node,browser', 'browser+node', 'pair']];
  for (const [target, , entry] of graphs) {
    await fs.copyFile(new URL('fixtures/launcher-js.mjs', import.meta.url), path.join(cwd, entry + '.mjs'));
    await launch('--target', target, '--prepare-deps', system);
  }
  for (const [, suffix, entry] of graphs) {
    const key = 'target-cache@app~' + suffix;
    await fs.access(path.join(cwd, 'deps', key + '-modules.js.gz'));
    const index = JSON.parse(await fs.readFile(path.join(cwd, 'deps', key + '-sources.json'), 'utf8'));
    assert.equal(index.system, system);
    assert.deepEqual(index.modules.map(row => row[0]), ['./' + entry + '.mjs']);
  }

  // Keep the sources and timestamps fixed while alternating targets.
  const load = ['--eval', '(asdf:load-system :target-cache/app)'];
  for (const target of ['node', 'browser', 'wasi', 'all', 'browser,node', 'portable', 'node'])
    await check(target, '--target', target, ...load);
  await check('portable', ...load);

  // Seed the portable-unit cache through a writable terminal. The batch
  // commands mount this tree read-only and can otherwise reuse stale inputs.
  await launch('--directory', cwd, '--target', 'node', '--non-interactive',
    '--eval', '(miricl-bundle:dump-system :target-cache/app :save nil)');
  await launch('--target', 'browser', '--bundle', system, '--output', 'browser.wasm');
  await launch('--target', 'all', '--optimize', system, '--no-strip', '--output', 'all.wasm');
  await check('browser', '--load', 'browser.wasm');
  await check('all', '--load', 'all.wasm');
  console.log('ASDF application, dependency, prepared JavaScript and bundle target isolation passed.');
} finally {
  await fs.rm(cwd, {force: true, recursive: true});
}
