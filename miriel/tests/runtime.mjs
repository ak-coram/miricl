import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';

export async function testRuntime(vm) {
  const cases = await readFile(new URL('runtime.el', import.meta.url), 'utf8');
  const collections = await readFile(new URL('collections.el', import.meta.url), 'utf8');
  const numbers = await readFile(new URL('numbers.el', import.meta.url), 'utf8');
  // Print the same list as GNU Emacs 31.1 with lexical binding enabled.
  const expected = '((nil t t nil) (nil 42) (t nil t) (((foo . 2) . 11) 255 1 955 10 65) ' +
    '(nil nil t t t t) (6 -3 -1 1) (42 t) ((65 66) (11 22) "abc" "cde") ' +
    '((1 4 9 16) 9 2 yes (2 1)) (1 (43)) circular-list (miriel-test-error oops) ' +
    'wrong-type-argument wrong-type-argument)';
  for (const mode of ['hir', 'native']) {
    const run = async (form, options) => (await vm.evaluateElisp(form, {mode, ...options})).value;
    assert.equal(await run(cases, {file: 'runtime.el'}), expected);
    assert.equal(await run(numbers, {file: 'numbers.el'}),
      '(((-0.5 . 4) (-0.0 . 0) 1.0e+INF 2000 -1.0e+INF -1.0 2.0) (t t t t t t) ' +
      '(-0.0 -0.5 0.0 3.0) (nil nil nil nil nil) wrong-type-argument arith-error overflow-error)');
    assert.equal(await run(collections, {file: 'collections.el'}),
      '((equal 42 42 nil 0) hit (key ok) (value t) 42 22 ((2 3 4) (1 3 5) 6 [1 2 3]) (12 17) 42 ((b a) 42) 2)');
    assert.equal(await run("'[.foo #b11 #o17 #x-2 #36rZ (a . b)]"), '[.foo 3 15 -2 35 (a . b)]');
    assert.equal(await run('(list 1.0e+INF -0.0e+NaN -1.0e+INF 3.14e+NaN)'),
      '(1.0e+INF -0.0e+NaN -1.0e+INF 3.0e+NaN)');
    for (const invalid of [']', '.', '(. a)', '(a . b c)', "'(x]", '"unfinished', '#x', '#b2', '#37r1', '?ab',
      '#s()', '#s(hash-table data (key))', '(substring (list 1 2) 1)', '(intern "foo" (make-hash-table))']) {
      await assert.rejects(() => run(invalid), undefined, mode + ' accepted ' + invalid);
      assert.equal(await run('(miriel-test-add 40 2)'), '42');
    }
  }
}
