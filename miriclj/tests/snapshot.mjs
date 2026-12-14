// Load the native overlay on a fresh compiler image, then restore its live Vars.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {openNodeSession} from '../node.mjs';

const site = process.env.MIRICLJ_TEST_SITE ? pathToFileURL(path.resolve(process.env.MIRICLJ_TEST_SITE) + path.sep)
  : new URL('../../build/miriclj/site/', import.meta.url);
const {size} = await fs.stat(new URL('miriclj-image.wasm.gz', site));
assert.ok(size < 2 ** 21, `Packaged worksheet is ${size} gzip bytes and must fit below 2 MiB.`);
const terminal = execFileSync(process.execPath, [fileURLToPath(new URL('repl.mjs', site))], {
  input: '(def greeting "Hello")\n(missing-call)\n(str greeting\n " from Node!")\n',
  encoding: 'utf8',
});
assert.match(terminal, /Error:.*missing-call/u);
assert.match(terminal, /"Hello from Node!"/u);
const bundle = await fs.readFile(new URL('../miriclj.wasm', site));
const image = await fs.readFile(process.argv[2] ?? new URL('../miricl.wasm', import.meta.url));
const source = name => fs.readFile(new URL(name, import.meta.url), 'utf8');
const evaluate = async (vm, file, mode) => {
  const text = (await source(file)).replace(/["\\]/gu, '\\$&');
  return (await vm.evaluateAsync(`(miriclj:pr-value (miriclj:eval-source "${text}" :mode :${mode}))`)).output.trim();
};
const original = await loadMiricl(image);
let bytes;
try {
  original.mountFile('/miriclj.wasm', bundle);
  await original.evaluateAsync('(load "/miriclj.wasm")');
  await evaluate(original, 'snapshot.clj', 'native');
  assert.equal(await evaluate(original, 'snapshot-check.clj', 'hir'), '"[true true true true true :ok 13 13 true true 1]"');
  bytes = original.saveImage();
} finally {original.close();}
const restored = await loadMiricl(bytes);
try {
  assert.equal(await evaluate(restored, 'snapshot-check.clj', 'native'), '"[true true true true true :ok 13 13 true true 22]"');
  console.log('Standalone overlay and saved image restored with live Vars, functions, macros, exceptions, collections and a callable protocol implementation.');
} finally {restored.close();}

const first = await openNodeSession({site});
try {
  assert.equal(first.namespace, 'user');
  const result = await first.evaluate('(ns snapshot-isolation) (def session-only 17) session-only');
  assert.equal(result.namespace, 'snapshot-isolation');
  assert.equal(result.value, '17');
  await first.evaluate('(def session-only 42)', {mode: 'native'});
  bytes = first.vm.saveImage();
} finally {first.close();}
const edited = await loadMiricl(bytes);
try {
  for (const mode of ['hir', 'native']) {
    const result = await edited.evaluateAsync(`(miriclj:pr-value (miriclj:eval-source "snapshot-isolation/session-only" :mode :${mode}))`);
    assert.equal(result.output.trim(), '"42"');
  }
} finally {edited.close();}
const next = await openNodeSession({site});
try {
  assert.equal(next.namespace, 'user');
  await assert.rejects(() => next.evaluate('snapshot-isolation/session-only'), /session-only/u);
  assert.equal((await next.evaluate('(inc 17)')).value, '18');
  console.log('Fresh application sessions restore independent namespaces and Vars.');
} finally {next.close();}
