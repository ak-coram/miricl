import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';

export async function testStruct(vm) {
  const file = 'struct.el';
  const fixture = await readFile(new URL(file, import.meta.url), 'utf8');
  for (const mode of ['hir', 'native']) {
    const evaluate = source => vm.evaluateElisp(source, {mode, file, lexical: true});
    const {value} = await evaluate(fixture);
    assert.equal((await evaluate('(miriel-test-cycle)')).value, 'circular-list');
    assert.equal(value, '(t nil miriel-pos3 t t (7 12 30) 4 13 11 read-only (7 11 13) 30 #s(miriel-pos 8 2 nil) (nil miriel-entry 17 3) [a 8] t t t nil t yes)');
    for (const invalid of ['(cl-defstruct (bad (:include missing)) x)',
      '(cl-defstruct bad x x)', '(cl-defstruct (bad (:initial-offset -1)) x)',
      '(cl-defstruct (bad (:type integer)) x)', '(aref #s(short) 1)']) {
      await assert.rejects(() => evaluate(invalid), undefined, mode + ' accepted ' + invalid);
      assert.equal((await evaluate('(miriel-pos-y (miriel-point 1))')).value, '2');
    }
  }
}
