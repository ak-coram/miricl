import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';

export async function testRuntime(vm) {
  const cases = await readFile(new URL('runtime.el', import.meta.url), 'utf8');
  const arity = await readFile(new URL('arity.el', import.meta.url), 'utf8');
  const clLib = await readFile(new URL('cl-lib.el', import.meta.url), 'utf8');
  const clSeq = await readFile(new URL('cl-seq.el', import.meta.url), 'utf8');
  const clGeneric = await readFile(new URL('cl-generic.el', import.meta.url), 'utf8');
  const lists = await readFile(new URL('lists.el', import.meta.url), 'utf8');
  const collections = await readFile(new URL('collections.el', import.meta.url), 'utf8');
  const numbers = await readFile(new URL('numbers.el', import.meta.url), 'utf8');
  const weak = await readFile(new URL('weak-equal.el', import.meta.url), 'utf8');
  const threads = await readFile(new URL('threads.el', import.meta.url), 'utf8');
  const regexp = await readFile(new URL('regexp.el', import.meta.url), 'utf8');
  const completion = await readFile(new URL('completion.el', import.meta.url), 'utf8');
  const table = await readFile(new URL('char-table.el', import.meta.url), 'utf8');
  const time = await readFile(new URL('time.el', import.meta.url), 'utf8');
  const watchers = await readFile(new URL('watchers.el', import.meta.url), 'utf8');
  const errorMessage = await readFile(new URL('error-message.el', import.meta.url), 'utf8');
  const finalizers = await readFile(new URL('finalizers.el', import.meta.url), 'utf8');
  const hooks = await readFile(new URL('hooks.el', import.meta.url), 'utf8');
  const both = await readFile(new URL('weak-both.el', import.meta.url), 'utf8');
  const assocString = await readFile(new URL('assoc-string.el', import.meta.url), 'utf8');
  const boolVector = await readFile(new URL('bool-vector.el', import.meta.url), 'utf8');
  const wideString = await readFile(new URL('wide-string.el', import.meta.url), 'utf8');
  const readerChars = await readFile(new URL('reader-chars.el', import.meta.url), 'utf8');
  const positions = await readFile(new URL('positions.el', import.meta.url), 'utf8');
  const coding = await readFile(new URL('coding.el', import.meta.url), 'utf8');
  const autoload = await readFile(new URL('autoload.el', import.meta.url), 'utf8');
  const shorthands = await readFile(new URL('shorthands.el', import.meta.url), 'utf8');
  const recursive = await readFile(new URL('recursive.el', import.meta.url), 'utf8');
  vm.mountFile('/shorthands.el', new TextEncoder().encode(shorthands));
  vm.mountFile('/recursive-library.el', await readFile(new URL('recursive-library.el', import.meta.url)));
  vm.mountFile('/autoload-library.el', await readFile(new URL('autoload-library.el', import.meta.url)));
  vm.mountFile('/autoload-dependency.el', await readFile(new URL('autoload-dependency.el', import.meta.url)));
  // Print the same list as GNU Emacs 31.1 with lexical binding enabled.
  const expected = '((nil t t nil) (nil 42) (t nil t t nil nil t) (((foo . 2) . 11) 255 1 955 10 65) ' +
    '(nil nil t t t t) (6 -3 -1 1) (42 t) ((65 66) (11 22) "abc" "cde") ' +
    '((1 4 9 16) 9 2 yes (2 1)) (1 (43)) circular-list (miriel-test-error oops) ' +
    'wrong-type-argument wrong-type-argument)';
  for (const mode of ['hir', 'native']) {
    const run = async (form, options) => (await vm.evaluateElisp(form, {mode, ...options})).value;
    assert.equal(await run(cases, {file: 'runtime.el'}), expected);
    for (const lexical of [false, true])
      assert.equal(await run(threads, {file: 'threads.el', lexical}), 'threads-ok');
    for (const lexical of [false, true])
      assert.equal(await run(watchers, {file: 'watchers.el', lexical}), 'watchers-ok');
    for (const lexical of [false, true])
      assert.equal(await run(hooks, {file: 'hooks.el', lexical}), 'hooks-ok');
    for (const lexical of [false, true]) {
      assert.equal(await run(boolVector, {file: 'bool-vector.el', lexical}), '#&8"a"');
      assert.equal(await run(lists, {file: 'lists.el', lexical}), 'lists-ok');
      assert.equal(await run(arity, {file: 'arity.el', lexical}), 'arity-ok');
      assert.equal(await run(clLib, {file: 'cl-lib.el', lexical}), 't');
      assert.equal(await run(clSeq, {file: 'cl-seq.el', lexical}), 't');
      assert.equal(await run(clGeneric, {file: 'cl-generic.el', lexical}), 't');
      assert.equal(await run(regexp, {file: 'regexp.el', lexical}),
        '(0 (0 4 3 4) 0 (0 4 0 4) 4 (4 7 4 7) 1 (1 2 1 2) 0 (0 3 0 3) nil 2 (2 5) 0 (t (0 1 nil nil 0 1)) 1 (0 1 nil nil 0 1) nil (2 3 nil nil) 1 invalid-regexp args-out-of-range 0)');
      assert.equal(await run(completion, {file: 'completion.el', lexical}), 'completion-ok');
      assert.equal(await run(table, {file: 'char-table.el', lexical}), 'char-table-ok');
      assert.equal(await run(time, {file: 'time.el', lexical}), 'time-ok');
      assert.equal(await run(shorthands, {file: 'shorthands.el', load: true, lexical}), 'shorthands-ok');
      assert.equal(await run('(load "/shorthands")'), 't');
      assert.equal(await run("(list read-symbol-shorthands (fboundp 'miriel-s//answer))"), '(nil nil)');
      assert.equal(await run(recursive, {file: 'recursive.el', lexical}), 'recursive-ok');
      assert.equal(await run(errorMessage, {file: 'error-message.el', lexical}), 'error-message-ok');
      assert.equal(await run(finalizers, {file: 'finalizers.el', lexical}), 'finalizers-ok');
      assert.equal(await run(wideString, {file: 'wide-string.el', lexical}), 'wide-string-ok');
      assert.equal(await run(readerChars, {file: 'reader-chars.el', lexical}), 'reader-chars-ok');
      assert.equal(await run(positions, {file: 'positions.el', lexical}), 'positions-ok');
      assert.equal(await run(coding, {file: 'coding.el', lexical}), 'coding-ok');
    }
    assert.equal(await run(assocString, {file: 'assoc-string.el'}),
      '(t t alpha nil nil nil wrong-type-argument circular-list t)');
    for (const lexical of [false, true])
      assert.equal(await run(autoload, {file: 'autoload.el', lexical}), '(42 t t t)');
    assert.equal(await run(numbers, {file: 'numbers.el'}),
      '(((-0.5 . 4) (-0.0 . 0) 1.0e+INF 2000 -1.0e+INF -1.0 2.0) (t t t t t t) ' +
      '(-0.0 -0.5 0.0 3.0) (nil nil nil nil nil) wrong-type-argument arith-error overflow-error)');
    assert.equal(await run(collections, {file: 'collections.el'}),
      '((equal 42 42 nil 0) hit (key ok) (value t) 42 22 ((2 3 4) (1 3 5) 6 [1 2 3]) (12 17) 42 ((b a) 42) 2)');
    for (const lexical of [false, true])
      assert.equal(await run(both, {file: 'weak-both.el', lexical}),
        '(key-and-value key-and-value equal t nil 7 nil 7 1 nil 0)');
    assert.equal(await run(weak, {file: 'weak-equal.el'}),
      '((t nil nil missing kept 1 t) (equal key kept nil 0 1) (1 b equal value t) ' +
      '(12 13 1 13) (equal key 2 kept equal value 2 t))');
    assert.equal(await run("'[.foo #b11 #o17 #x-2 #36rZ (a . b)]"), '[.foo 3 15 -2 35 (a . b)]');
    assert.equal(await run('(list 1.0e+INF -0.0e+NaN -1.0e+INF 3.14e+NaN)'),
      '(1.0e+INF -0.0e+NaN -1.0e+INF 3.0e+NaN)');
    for (const invalid of [']', '.', '(. a)', '(a . b c)', "'(x]", '"unfinished', '#x', '#b2', '#37r1', '?ab',
      '#s()', '#s(hash-table data (key))', '#&8"é"', '#&3"xy"', '#&12', '#&8""', '#&-1"a"',
      '"trailing\\', '"\\x400000"', '"\\U00110000"', '#&8"\\x19008e"',
      '(substring (list 1 2) 1)', '(intern "foo" (make-hash-table))']) {
      await assert.rejects(() => run(invalid), undefined, mode + ' accepted ' + invalid);
      assert.equal(await run('(miriel-test-add 40 2)'), '42');
    }
  }
}
