import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {Miricl} from '../../scripts/miricl.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const fixture = await fs.readFile(new URL('package-locks.lisp', import.meta.url), 'utf8');
const check = (vm, form) => assert.equal(vm.evaluate(form, {eof: true}).output, 'T\n', form);
for (const file of [image, path.join(path.dirname(image), 'miricl-interpreter.wasm')]) {
  const vm = await Miricl.instantiate(await fs.readFile(file));
  try {
    vm.mountFile('/package-locks.lisp', fixture);
    check(vm, '(load "/package-locks.lisp")');
    check(vm, '(lock-tests::check-locks)');
    if (file === image) {
      check(vm, `(and (miricl:package-locked-p :miricl-compiler)
        (miricl:package-locked-p :miricl-debugger)
        (lock-tests::expect-locked '(intern "LOCK-TEST-NEW" :miricl-compiler) :miricl-compiler)
        (lock-tests::expect-locked '(fmakunbound 'miricl-debugger:frames) :miricl-debugger)
        (lock-tests::expect-locked '(fmakunbound 'miricl-compiler:compile-native) :miricl-compiler))`);
      vm.mountFile('/compiler-edit.lisp',
        '(in-package :miricl-compiler) (defun lock-test-function (n) (1+ n))');
      check(vm, '(load "/compiler-edit.lisp")');
      check(vm, `(and (= 42 (miricl-compiler::lock-test-function 41))
        (let ((*package* (find-package :miricl-compiler)))
          (lock-tests::expect-locked '(intern "LOCK-TEST-NEW" :cl)))
        (lock-tests::expect-locked '(fmakunbound 'miricl-compiler::lock-test-function) :miricl-compiler))`);
      check(vm, `(miricl:with-unlocked-packages (:miricl-compiler)
        (and (miricl:package-locked-p :cl)
             (not (fboundp (fmakunbound 'miricl-compiler::lock-test-function)))))`);
    }
    const restored = await Miricl.instantiate(vm.saveImage());
    try {
      check(restored, "(lock-tests::expect-locked '(fmakunbound 'listen))");
      if (file === image) check(restored, '(miricl:package-locked-p :miricl-compiler)');
    } finally { restored.close(); }
  } finally { vm.close(); }
}
