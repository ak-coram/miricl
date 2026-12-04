// Load the native overlay on a fresh compiler image, then restore its live Vars.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {openNodeSession} from '../node.mjs';

const site = new URL('../../build/miriclj/site/', import.meta.url);
const bundle = await fs.readFile(new URL('../miriclj.wasm', site));
const image = await fs.readFile(new URL('../miricl.wasm', import.meta.url));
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
} finally {first.close();}
const next = await openNodeSession({site});
try {
  assert.equal(next.namespace, 'user');
  await assert.rejects(() => next.evaluate('snapshot-isolation/session-only'), /session-only/u);
  assert.equal((await next.evaluate('(inc 17)')).value, '18');
  console.log('Fresh application sessions restore independent namespaces and Vars.');
} finally {next.close();}
