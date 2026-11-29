import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const vm = await loadMiricl(await readFile(image));
try {
  const source = await readFile(new URL('../fixtures/hash-placement.lisp', import.meta.url), 'utf8');
  const options = {eof: true};
  vm.evaluate(source + '\n(values)', options);
  check(`(let ((miricl-compiler:*compile-evaluations* :interpreted))
            (funcall (coerce *hash-placement-source* 'function)))`);
  if (vm.evaluate(`(and (boundp 'miricl-compiler::*compiler-state*)
                        (eq miricl-compiler::*compiler-state* :ready))`, options).output.trim() === 'T')
    check('(funcall (miricl-compiler:compile-native *hash-placement-source*))');
} finally {
  vm.close();
}

function check(form) {
  assert.equal(vm.evaluate(form, {eof: true}).output.trim(), ':HASH-PLACEMENT-OK', form);
}
