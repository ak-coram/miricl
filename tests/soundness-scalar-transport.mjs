import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {Miricl} from '../scripts/miricl.mjs';

function exerciseGenericTransport(runtime) {
  const evaluate = source => runtime.evaluate(source, {eof: true}).output;
  const warm = () => assert.equal(evaluate(`(and
    (equal (multiple-value-list (soundness-transport-generic 3 4)) '(7 :integer))
    (= (soundness-transport-generic-consumer 3.0f0 4.0f0) 24.0f0)
    (= (soundness-transport-generic-pipeline 3.0f0 4.0f0) 30.0f0)
    (= (soundness-transport-generic-consumer 3.0f0 4.0f0) 24.0f0))`), 'T\n');
  assert.equal(evaluate(`(let ((large (ash 1 80)))
    (and (= (soundness-transport-integer large) large)
         (minusp (float-sign (soundness-transport-single -0.0f0 2.0f0)))
         (eql (soundness-transport-single 2.0d0 0.5f0) 1.0d0)
         (eql (soundness-transport-mixed -3 1.5f0) -4.5f0)))`), 'T\n');
  warm();
  assert.equal(evaluate(`(unwind-protect
    (progn
      (eval '(defmethod soundness-transport-generic ((left single-float) (right (eql 5.0f0)))
               (declare (ignore left right))
               7.0f0))
      (eql (soundness-transport-generic-pipeline 3.0f0 4.0f0) 14.0f0))
    (remove-method #'soundness-transport-generic
      (find-method #'soundness-transport-generic nil
        (list (find-class 'single-float) (miricl-mop:intern-eql-specializer 5.0f0)))))`), 'T\n');
  try {
    assert.equal(evaluate(`(let ((method (find-method #'soundness-transport-generic
                   nil (list (find-class 'single-float) (find-class t)))))
      (defparameter *soundness-saved-scalar-method* method)
      (eval '(defmethod soundness-transport-generic ((left single-float) right)
               (declare (ignore left right))
               (values 5.0f0 :replacement)))
      (and (= (soundness-transport-generic-consumer 3.0f0 4.0f0) 10.0f0)
           (= (soundness-transport-generic-pipeline 3.0f0 4.0f0) 10.0f0)
           (equal (multiple-value-list (soundness-transport-generic 3.0f0 4.0f0))
                  '(5.0f0 :replacement))))`), 'T\n');
  } finally {
    evaluate(`(progn
      (add-method #'soundness-transport-generic *soundness-saved-scalar-method*)
      (makunbound '*soundness-saved-scalar-method*)
      (values))`);
  }
  warm();
  assert.equal(evaluate(`(let ((original #'soundness-transport-generic))
    (unwind-protect
      (progn
        (setf (fdefinition 'soundness-transport-generic)
              (lambda (left right) (declare (ignore left)) (values right :new-binding)))
        (and (= (soundness-transport-generic-pipeline 3.0f0 4.0f0) 10.0f0)
             (equal (multiple-value-list (soundness-transport-generic 3.0f0 4.0f0))
                    '(4.0f0 :new-binding))
             (= (funcall original 3.0f0 4.0f0) 12.0f0)))
      (setf (fdefinition 'soundness-transport-generic) original)))`), 'T\n');
}

export async function checkScalarTransport(image, {sourceCompiler = false} = {}) {
  let runtime = await Miricl.instantiate(image);
  try {
    runtime.mountFile('/scalar-transport.lisp',
      await readFile(new URL('./soundness-scalar-transport.lisp', import.meta.url)));
    if (sourceCompiler) {
      runtime.mountFile('/wasm-compiler.lisp', await readFile(new URL('../wasm-compiler.lisp', import.meta.url)));
      runtime.evaluate(`(setq miricl-compiler:*compile-evaluations* nil
        miricl-compiler::*compiler-state* :interpreted)
        (load "/wasm-compiler.lisp") (values)`, {eof: true});
    }
    runtime.evaluate(`
      (setq miricl-compiler:*compile-evaluations* nil)
      (let ((miricl-compiler:*compile-fasl-initializers* nil))
        (compile-file "/scalar-transport.lisp" :output-file "/scalar-portable.fasl" :verbose nil :print nil))
      (miricl-compiler:compile-native-bundle "/scalar-portable.fasl" "/scalar-native.fasl")
      (load "/scalar-native.fasl")
      (values)`, {eof: true});
    exerciseGenericTransport(runtime);
    runtime.mountFile('/scalar-consumers.lisp',
      await readFile(new URL('./soundness-scalar-consumers.lisp', import.meta.url)));
    runtime.evaluate('(load "/scalar-consumers.lisp") (values)', {eof: true});
    assert.equal(runtime.evaluate('(soundness-scalar-consumers)', {eof: true}).output, 'T\n');
    const saved = runtime.saveImage();
    runtime.close();
    runtime = await Miricl.instantiate(saved);
    assert.equal(runtime.evaluate('(soundness-scalar-consumers)', {eof: true}).output, 'T\n');
    exerciseGenericTransport(runtime);
  } finally {
    runtime.close();
  }
}
