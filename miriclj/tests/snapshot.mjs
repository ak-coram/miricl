// Load the native overlay on a fresh compiler image, then restore its live Vars.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {openNodeSession} from '../node.mjs';
import {checkLocations, checkOmitted, checkRetainedText, definitions} from './locations.mjs';

const site = process.env.MIRICLJ_TEST_SITE ? pathToFileURL(path.resolve(process.env.MIRICLJ_TEST_SITE) + path.sep)
  : new URL('../../build/miriclj/site/', import.meta.url);
const {size} = await fs.stat(new URL('miriclj-image.wasm.gz', site));
assert.ok(size < 2 ** 21, `Packaged worksheet is ${size} gzip bytes and must fit below 2 MiB.`);
const terminal = execFileSync(process.execPath, [
  fileURLToPath(new URL('../../scripts/repl.mjs', import.meta.url)),
  fileURLToPath(new URL('miriclj-repl.wasm', site)),
], {
  input: '(def greeting "Hello")\n(missing-call)\n(str greeting\n " from Node!")\n',
  encoding: 'utf8',
});
assert.match(terminal, /error \[resolution\].*missing-call/iu);
assert.match(terminal, /<stdin>:2:2/u);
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
  // This low-level overlay test submits literal CL forms to the host.
  // Displace those forms before saving the application state.
  await original.evaluateAsync('0 0 0 0');
  bytes = original.saveImage();
} finally {original.close();}
const restored = await loadMiricl(bytes);
try {
  assert.equal(await evaluate(restored, 'snapshot-check.clj', 'native'), '"[true true true true true :ok 13 13 true true 22]"');
  console.log('Standalone overlay and saved image restored with live Vars, functions, macros, exceptions, collections and a callable protocol implementation.');
} finally {restored.close();}

const first = await loadMiricl(new URL('miriclj-image.wasm.gz', site));
try {
  assert.equal(first.clojureNamespace, 'user');
  const result = await first.evaluateClojure('(ns snapshot-isolation) (def session-only 17) session-only');
  assert.equal(result.namespace, 'snapshot-isolation');
  assert.equal(result.value, '17');
  await first.evaluateClojure('(def session-only 42)', {mode: 'native'});
  const name = 'snapshot-isolation/apply-change';
  assert.throws(() => first.clojureFunction('apply-change'), /qualified/);
  assert.throws(() => first.clojureFunction(name), ReferenceError);
  assert.throws(() => first.clojureFunction('snapshot-isolation/session-only'), TypeError);
  await first.evaluateClojure('(defn apply-change [x] (inc x))', {mode: 'hir'});
  const change = first.clojureFunction(name);
  assert.equal(change(4), 5);
  await first.evaluateClojure('(defn apply-change [x] (+ x 2))', {mode: 'native'});
  assert.equal(first.clojureFunction(name), change);
  assert.equal(change(4), 6);
  for (const mode of ['hir', 'native']) {
    const owner = 'saved.' + mode, file = mode + '.clj';
    const revision = mode === 'hir' ? 1 : 'rev-β';
    await first.evaluateClojure(definitions.replaceAll('saved.locations', owner), {mode, file, revision});
    await checkLocations(first.evaluateClojure, mode, owner, file, revision);
  }
  const quiet = await source('locations-quiet.clj');
  await first.evaluateAsync("(proclaim '(optimize (debug 0)))");
  for (const mode of ['hir', 'native']) {
    const owner = 'quiet.' + mode;
    await first.evaluateClojure(quiet.replace('saved.quiet', owner), {mode, file: 'quiet.clj'});
  }
  await first.evaluateAsync("(proclaim '(optimize (debug 1)))");
  await first.evaluateClojure('(ns snapshot-isolation) ; private-source-marker');
  await first.terminal.start();
  const failure = await first.terminal.readLine('(throw (ex-info "Terminal example" {})) ; failed-source-marker');
  assert.match(failure.output, /error \[ex-info\].*Terminal example/iu);
  assert.match((await first.terminal.readLine('(inc ; pending-source-marker')).output, /\.\.\. $/u);
  bytes = first.saveImage();
  assert.match((await first.terminal.readLine('41)')).output, /42\r?\n/u);
  assert.match((await first.terminal.readLine('(miriclj.repl/trace)')).output, /Last terminal failure/u);
} finally {first.close();}
const edited = await loadMiricl(bytes);
try {
  checkRetainedText(edited);
  const history = await edited.evaluateAsync('(list + ++ +++)');
  assert.doesNotMatch(history.output, /-source-marker/u);
  const clean = await edited.terminal.readLine('(miriclj.repl/trace) (inc 41)');
  assert.doesNotMatch(clean.output, /Last terminal failure|error \[/iu);
  assert.match(clean.output, /42\r?\n/u);
  assert.equal(edited.clojureFunction('snapshot-isolation/apply-change')(4), 6);
  for (const mode of ['hir', 'native']) {
    const result = await edited.evaluateClojure('session-only', {mode});
    assert.equal(result.value, '42');
    await checkLocations(edited.evaluateClojure, mode, 'saved.' + mode, mode + '.clj', mode === 'hir' ? 1 : 'rev-β');
    await checkOmitted(edited.evaluateClojure, mode, 'quiet.' + mode, 'quiet.clj');
  }
} finally {edited.close();}
const next = await openNodeSession({site});
try {
  assert.equal(next.namespace, 'user');
  await assert.rejects(() => next.evaluate('snapshot-isolation/session-only'), /session-only/u);
  assert.equal((await next.evaluate('(inc 17)')).value, '18');
  console.log('Fresh application sessions restore independent namespaces and Vars.');
} finally {next.close();}
