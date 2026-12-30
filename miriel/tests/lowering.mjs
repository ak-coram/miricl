import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';

const fixture = file => readFile(new URL(file, import.meta.url), 'utf8');

export async function testLowering(vm) {
  const cases = await fixture('lowering.el'), scope = await fixture('scope.el');
  const late = await fixture('late-macro.el');
  const closures = await fixture('closures.el');
  const literals = await fixture('eval-literals.el');
  for (const mode of ['hir', 'native']) {
    const source = (form, options) => vm.evaluateElisp(form, {mode, ...options});
    assert.equal((await source(cases, {file: 'lowering.el'})).value,
      '(15 (20 10) (20 20) (1 nil nil) (1 2 (3 4)) wrong-number-of-arguments 11 7 12 37 (4 6) (9 10 10) yes clean 42 42 rejected (nil 3 0) 2 (4 2))');
    assert.equal((await source(scope, {file: 'scope.el'})).value, '(21 10)');
    assert.equal((await source(scope, {file: 'scope.el', lexical: true})).value, '(11 11)');
    assert.equal((await source(scope)).value, '(11 11)');
    assert.equal((await source(scope, {lexical: false})).value, '(21 10)');
    assert.equal((await source(closures, {file: 'closures.el'})).value,
      '(1 4 5 "Computed" t t nil 6 3 t t t nil "Add" "nValue: " 5 5 21 21 args-out-of-range wrong-type-argument 23)');
    for (const lexical of [false, true]) {
      assert.equal((await source(late, {file: 'late-macro.el', lexical})).value,
        `(void-function (41 42) (42 43) t 0 42 40 (${lexical ? '15 5' : '6 6'} 20 20))`);
      assert.equal((await source(literals, {file: 'eval-literals.el', lexical})).value,
        '((wrong-number-of-arguments wrong-number-of-arguments wrong-type-argument wrong-type-argument circular-list) recovered)');
    }
    // Miriel validates explicit eval environments even when a literal needs no bindings.
    assert.equal((await source("(condition-case err (eval 42 '(5)) (error (car err)))")).value,
      'wrong-type-argument');
    for (const invalid of ['(let ((x 1 2)) x)', '(lambda (&rest x y) y)', '(if t)', '(setq x)']) {
      await assert.rejects(() => source(invalid), undefined, mode + ' accepted ' + invalid);
      assert.equal((await source('(miriel-test-sum 3)')).value, '6');
    }
  }
}
