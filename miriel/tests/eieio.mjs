import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';

export async function testEieioAutoload(vm) {
  const file = 'eieio-autoload.el';
  vm.mountFile('/miriel-class.el', await readFile(new URL('miriel-class.el', import.meta.url)));
  const source = await readFile(new URL(file, import.meta.url), 'utf8');
  const {value} = await vm.evaluateElisp(source, {mode: 'native', file, lexical: true});
  assert.equal(value, 't');
}

export async function testEieio(vm) {
  await testEieioAutoload(vm);
  const file = 'eieio.el';
  const fixture = await readFile(new URL(file, import.meta.url), 'utf8');
  for (const mode of ['hir', 'native']) {
    const evaluate = source => vm.evaluateElisp(source, {mode, file, lexical: true});
    const {value} = await evaluate(fixture);
    assert.equal(value, '(1 3 ("ready" 16) 5 17 1 20 (8 0) invalid-slot-type invalid-slot-name cl-no-applicable-method t (value label) 20)');
    for (const invalid of ['(defclass bad (missing) ())', '(defclass bad () ((x :initarg)))',
      '(defclass bad () (x x))', '(cl-defmethod bad ((x invalid-class)) x)']) {
      await assert.rejects(() => evaluate(invalid), undefined, mode + ' accepted ' + invalid);
      assert.equal((await evaluate('(miriel-counter-value (miriel-counter :value 11))')).value, '11');
    }
  }
}
