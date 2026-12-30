import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {testLowering} from './lowering.mjs';
import {testRuntime} from './runtime.mjs';
import {testEieio} from './eieio.mjs';
import {testStruct} from './struct.mjs';

const image = await readFile(process.argv[2] ?? 'build/miriel/site/miriel.wasm');
const fixture = file => readFile(new URL(file, import.meta.url), 'utf8');
const interop = await fixture('interop.el');
const scope = await fixture('scope.el');
const targets = await fixture('targets.el');
for (const [target, dispatch, loaded] of [
  ['browser', 'web', 'web'], ['node', 'server', 'server'], ['wasi', 'native', 'fallback'],
  ['node,browser', 'server', 'server'], ['browser,wasi', 'fallback', 'fallback'],
  ['all', 'server', 'server'],
]) {
  const guest = await loadMiricl(image, {target});
  try {
    for (const mode of ['hir', 'native']) {
      const run = async source => (await guest.evaluateElisp(source, {mode})).value;
      await run('(setq target-requests 0)');
      await run(targets);
      assert.equal(await run('(list target-requests (dispatch-request "/") target-requests (on-load))'),
        `(0 (${dispatch} "/") ${dispatch === 'fallback' ? 0 : 1} ${loaded})`);
      if (target === 'browser') {
        assert.equal(await run("(macroexpand '(miriel-target-case (:browser 42) (:node (car))))"), '(progn 42)');
        // A nonselected branch must not even be macroexpanded.
        await run('(defmacro must-not-expand () (error "Unselected code reached expansion"))');
        await run('(defun direct (x) (miriel-target-case (:browser (1+ x)) (:node (must-not-expand))))');
        assert.equal(await run('(direct 41)'), '42');
      }
    }
  } finally {guest.close();}
}
const modules = {test: {
  install(fn) {this.listener = fn;},
  test(fn) {return this.listener === fn;},
  invoke(fn) {return fn(40);},
  fail() {throw 'guest reason';},
}};
const vm = await loadMiricl(image, {modules});
let saved, add;
try {
  assert.equal(vm.evaluateClojure, undefined);
  assert.equal((await vm.evaluateAsync('(find-package "MIRICLJ")')).output, 'NIL\n');
  await testLowering(vm);
  await testRuntime(vm);
  await testEieio(vm);
  await testStruct(vm);
  for (const mode of ['hir', 'native']) {
    const run = async (source, options) => (await vm.evaluateElisp(source, {mode, ...options})).value;
    assert.equal(await run('(list (miriel-host-kind) (miriel-node-p) (miriel-browser-p) (miriel-wasi-p) (js-available-p))'),
      '(:node t nil nil t)');
    assert.equal(await run('(miriel-target-case (:portable 42) (t 0))'), '42');
    for (const source of ['(miriel-target-case (:node 1))', '(miriel-target-case (:unknown 1))',
      '(miriel-target-case (t 1) (:browser 2))', '(miriel-target-case (:node 1) (:node 2))',
      '(miriel-target-case (:node . bad))']) {
      await assert.rejects(() => run(source));
      assert.equal(await run('(miriel-target-case (t 42))'), '42');
    }
    const file = 'scope.el', cookie = ';;; -*- lexical-binding: t; -*-\n';
    assert.equal(await run(cookie + scope, {file}), '(11 11)');
    assert.equal(await run('#!/usr/bin/env miriel\n' + cookie + scope, {file}), '(11 11)');
    assert.equal(await run(';;; -*- lexical-binding: nil; -*-\n' + scope), '(21 10)');
    assert.equal(await run(';; comment\n' + cookie + scope, {file}), '(21 10)');
    assert.equal(await run(interop, {file: 'interop.el'}),
      '(3 "6-7" 7 nil t nil t "boolean" "undefined" "object" t 42 "https://example.org/demo" "guest reason" 42)');
    add = vm.elispFunction('js-test-offset');
    assert.equal(add, modules.test.listener);
    assert.equal(add(41), 42);
    const counter = vm.elispFunction('js-test-counter')(40);
    assert.equal(counter(), 41);
    await run('(defun js-test-offset (x) (1- x))');
    assert.equal(add, vm.elispFunction('js-test-offset'));
    assert.equal(add(41), 40);
    assert.equal(counter(), 42);
    const identity = vm.elispFunction('js-test-identity');
    for (const arg of [true, false, null, undefined, '🍓', 1.5, 0, -0, NaN, 9007199254740993n, {}])
      assert.equal(identity(arg), arg);
    assert.throws(() => vm.elispFunction('when'), /Unknown Elisp/);
    assert.throws(() => vm.elispFunction('missing'), /Unknown Elisp/);
    assert(vm.elispCompletions('js-test-').includes('js-test-counter'));
    assert.equal(await run('(condition-case nil (js-await (js-invoke (js-global "Promise") "reject" 1)) (js-error 42))'), '42');
  }
  await assert.rejects(() => vm.evaluateElisp('42', {mode: 'foreign'}), /mode/);
  const line = source => vm.terminal.readLine(source);
  assert.equal((await line('(list * ** ***)')).value, '(nil nil nil)');
  assert((await line('(* 6')).incomplete);
  assert.equal((await line('7)')).value, '42');
  assert.equal((await line('(1+ *)')).value, '43');
  await assert.rejects(() => line('(error "stop")'), /stop/);
  await assert.rejects(() => line('(setq rejected-effect 1) 2'), /More than one/);
  assert.equal((await line('; no form')).value, undefined);
  assert.equal((await line("(list * ** (boundp 'rejected-effect))")).value, '(43 42 nil)');
  saved = vm.saveImage();
} finally {vm.close();}
assert.throws(() => add(1), /closed|revoked|disposed/iu);
const next = await loadMiricl(saved);
try {
  assert.equal(next.elispFunction('js-test-offset')(43), 42);
  assert.equal((await next.terminal.readLine('(list * ** ***)')).value, '(nil nil nil)');
  assert.equal((await next.evaluateElisp("(cl-reduce #'+ '(20 22))")).value, '42');
} finally {next.close();}
console.log('miriel HIR, native execution, JS callbacks, terminal and saved image passed.');
