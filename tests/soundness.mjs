// Implementation contracts absent from ANSI: untrusted compiler boundaries,
// conservative optimization proofs, redefinition guards, and the FASL codec.
// node tests/soundness.mjs [miricl.wasm]
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {Script, createContext} from 'node:vm';
import {Miricl, MiriclError} from '../scripts/miricl.mjs';
import {checkCountedResults} from './soundness-counted-results.mjs';
import {checkPollImports} from './soundness-poll-imports.mjs';
import {checkScalarTransport} from './soundness-scalar-transport.mjs';
import {checkFixedRankLayouts} from './soundness-array-layout.mjs';
import {genericMetadataFixture} from './generic-metadata-fixture.mjs';

function lispFunction(instance, expression) {
  const callback = instance.javascript.callback;
  let function_;
  instance.javascript.callback = function (value) {
    function_ = value;
    return callback.call(this, value);
  };
  try {instance.evaluate(`(js:callback ${expression}) (values)`, {eof: true});}
  finally {instance.javascript.callback = callback;}
  assert.ok(function_, 'The Lisp callback bridge supplied its function.');
  return function_;
}

const image = await fs.readFile(process.argv[2] ?? 'miricl.wasm');
const vm = await Miricl.instantiate(image);
const evaluate = source => vm.evaluate(source, {eof: true}).output;
const check = source => assert.equal(evaluate(source), 'T\n', source);
const recover = () => assert.equal(evaluate("(funcall (compile-native '(lambda (x) (+ x 1))) 41)"), '42\n');
try {
  await vm.mountFile('/soundness-constructor-callback.lisp',
    await fs.readFile(new URL('./soundness-constructor-callback.lisp', import.meta.url), 'utf8'));
  check('(load "/soundness-constructor-callback.lisp")');
  check('(soundness-constructor-callback::check-writer)');
  check('(soundness-constructor-callback::check-initfunction)');
  check('(soundness-constructor-callback::check-shared-resume)');
  check('(soundness-constructor-callback::check-default-redefinition)');
  check('(soundness-constructor-callback::check-shared-arguments)');
  for (const compiler of ['compile-native', 'compile-hir']) {
    for (const test of ['compiled-initfunction-writer', 'compiled-initfunction-redefinition',
      'nested-shared-initialize', 'compiled-sites', 'compiled-site-arities', 'indirect-constructor']) {
      check(`(soundness-constructor-callback::check-${test} #'miricl-compiler:${compiler})`);
    }
  }
  const coreFields = (object, runtime = vm) => {
    const type = runtime.vm['core-object-type'](object);
    const reader = Object.keys(runtime.vm).find(name => name.startsWith(`core-read:${type}:`));
    return {type, signature: reader.split(':')[2], values: runtime.vm[reader](object)};
  };
  const directSlotOf = fields => fields.signature.indexOf('e') + 2;
  const replaceDirect = (runtime, target, direct) => {
    const fields = coreFields(target, runtime), slot = directSlotOf(fields);
    runtime.vm[`core-set:${fields.type}`](target,
      ...fields.values.map((value, index) => index === slot ? direct : value)
        .filter((_, index) => fields.signature[index] !== fields.signature[index].toLowerCase()));
    return fields.values[slot];
  };
  {
    const warm = '(soundness-constructor-callback::warm-constant-slot)';
    const initfunction = lispFunction(vm, "#'soundness-constructor-callback::constant-slot-function");
    check(warm);
    const thunk = vm.vm['native-call0'](initfunction);
    const {type, signature, values} = coreFields(thunk);
    const privateArray = coreFields(vm.javascript.makeText('slot')).values[3];
    const setCapture = value => vm.vm[`core-set:${type}`](thunk,
      ...values.map((original, i) => i === 4 ? value : original)
        .filter((_, i) => signature[i] === signature[i].toUpperCase()));
    assert.equal(vm.javascript.integer(values[4]), 37n);
    for (const shared of ['t', 'nil']) {
      try {
        setCapture(privateArray);
        check(`(soundness-constructor-callback::rejects-private-constant ${shared})`);
      } finally {setCapture(values[4]);}
      check(warm);
    }
  }
  // This disposable VM defines fixtures alongside compiler internals throughout the suite.
  evaluate(`(in-package :miricl-compiler) (setq *compile-evaluations* nil)
    (push (find-package :miricl-compiler) miricl:*unlocked-packages*)
    (ensure-compiler) (values)`);
  check(await fs.readFile(new URL('./soundness-outlining.lisp', import.meta.url), 'utf8'));
  await checkPollImports(image);
  await checkScalarTransport(image);
  // Lazy builtin condition classes can invoke Lisp during a cache lookup.
  // Isolate the fixture so earlier tests cannot materialize every candidate.
  {
    const dispatch = await Miricl.instantiate(await fs.readFile(process.argv[2] ?? 'miricl.wasm'));
    try {
      await dispatch.mountFile('/soundness-discriminator-callback.lisp',
        await fs.readFile(new URL('./soundness-discriminator-callback.lisp', import.meta.url), 'utf8'));
      assert.equal(dispatch.evaluate(`(miricl:with-unlocked-packages (:miricl-compiler)
        (load "/soundness-discriminator-callback.lisp"))`, {eof: true}).output, 'T\n');
    } finally {dispatch.close();}
  }
  console.log('Soundness: lazy-class and effective-method callbacks select the live discriminator and retain all values.');
  // Shared generated functions retain checked descriptor boundaries and
  // captured state across an actual image restore.
  {
    let generated = await Miricl.instantiate(await fs.readFile(process.argv[2] ?? 'miricl.wasm'));
    try {
      generated.evaluate(`(setq miricl-compiler:*compile-evaluations* nil)
        (let ((counter 0))
          (defstruct (soundness-shared-boa (:constructor make-soundness-shared-boa (value)))
            value (serial (incf counter))))
        (defparameter *soundness-shared-constructor* #'make-soundness-shared-boa)
        (values)`, {eof: true});
      assert.equal(generated.evaluate(`(let* ((class (find-class 'soundness-shared-boa))
          (maker (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%STRUCTURE-FUNCTION")))
          (allocate (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%ALLOCATE")))
          (slots (funcall (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")) class :slots)))
        (labels ((recover () (= (soundness-shared-boa-value
                                (funcall *soundness-shared-constructor* 42)) 42))
                 (reject (owner plan)
                   (handler-case (progn (funcall (funcall maker (lambda () nil) owner plan 20) 1) nil)
                     (error () (recover)))))
          (and (reject class #())
            (reject class (vector (cons 1 #(nil nil)) slots #(0 nil)))
            (reject class (vector (cons 2 #(0)) slots #(0 1)))
            (let ((defaults (vector nil nil)) (called nil))
              (setf (svref defaults 0) (lambda ()
                (setq called t) (setf (svref defaults 1) :invalid) 0))
              (and (reject class (vector (cons 3 defaults) slots #(1 2))) called))
            (reject class (vector 1 slots #(-1 nil)))
            (reject class (vector 1 slots #(1 nil)))
            (let ((bindings (vector nil 0)) (called nil))
              (setf (svref bindings 0) (lambda ()
                (setq called t) (setf (svref bindings 1) :invalid) 0))
              (and (reject class (vector 1 slots bindings)) called))
            (reject class (vector 1 slots #(0)))
            (let* ((bad-slots (list 3))
                   (forged (funcall allocate (class-of class)
                     (list :slots bad-slots :struct-initargs '(:value)))))
              (reject forged (vector 1 bad-slots #(0))))
            (recover))))`, {eof: true}).output, 'T\n');
      generated.evaluate(`(defgeneric soundness-shared-keyword (value &key marker))
        (defmethod soundness-shared-keyword ((value t) &key marker) (values value marker))
        (defmethod soundness-shared-keyword ((value integer) &key marker)
          (declare (ignore marker)) (lambda () (call-next-method)))
        (defparameter *soundness-shared-next* (soundness-shared-keyword 42 :marker :retained))
        (defparameter *soundness-shared-serial*
          (soundness-shared-boa-serial (funcall *soundness-shared-constructor* 1)))
        (values)`, {eof: true});
      await generated.mountFile('/soundness-structure-writer.lisp',
        await fs.readFile(new URL('./soundness-structure-writer.lisp', import.meta.url), 'utf8'));
      assert.equal(generated.evaluate('(load "/soundness-structure-writer.lisp")', {eof: true}).output, 'T\n');
      const text = generated.javascript.makeText('slot');
      const textType = generated.vm['core-object-type'](text);
      const readText = Object.keys(generated.vm).find(name => name.startsWith(`core-read:${textType}:`));
      const privateArray = generated.vm[readText](text)[3];
      {
        // Change just the packed identity word after warming the writer.
        // Every plist cell and its CAR and CDR still compare equal.
        const fixture = lispFunction(generated, "#'cl-user::soundness-structure-metadata-fixture");
        const [reject, recover] = generated.javascript.list(generated.vm['native-call1'](fixture, text), x => x);
        const [hash] = generated.vm[readText](text);
        const setHash = generated.vm[`core-set:${textType}`];
        try {
          setHash(text, -1);
          assert.equal(generated.vm['native-call0'](reject), generated.javascript.true);
        } finally {setHash(text, hash);}
        assert.equal(generated.vm['native-call0'](recover), generated.javascript.true);
      }
      const invalidSlots = generated.vm['native-cons'](privateArray, null);
      const checkMarker = lispFunction(generated, "#'cl-user::soundness-check-structure-marker");
      assert.equal(generated.vm['native-call1'](checkMarker, invalidSlots), generated.javascript.true);
      const checkSlots = lispFunction(generated, "#'cl-user::soundness-check-structure-slots");
      assert.equal(generated.vm['native-call1'](checkSlots, invalidSlots), generated.javascript.true);
      const checkCopy = lispFunction(generated, "#'cl-user::soundness-check-structure-copy");
      const cons = generated.vm['native-cons'];
      assert.equal(generated.vm['native-call2'](checkCopy, cons(null, privateArray), cons(null, invalidSlots)),
        generated.javascript.true);
      await generated.mountFile('/soundness-reference-calls.lisp',
        await fs.readFile(new URL('./soundness-reference-calls.lisp', import.meta.url), 'utf8'));
      assert.equal(generated.evaluate('(load "/soundness-reference-calls.lisp")', {eof: true}).output, 'T\n');
      await generated.mountFile('/soundness-effective-calls.lisp',
        await fs.readFile(new URL('./soundness-effective-calls.lisp', import.meta.url)));
      assert.equal(generated.evaluate(`(let ((miricl-compiler:*compile-evaluations* t))
        (load "/soundness-effective-calls.lisp"))`, {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-effective-calls::prepare)', {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-effective-calls::check-transitions)', {eof: true}).output, 'T\n');
      await generated.mountFile('/soundness-dispatch-working-set.lisp',
        await fs.readFile(new URL('./soundness-dispatch-working-set.lisp', import.meta.url), 'utf8'));
      assert.equal(generated.evaluate(`(let ((miricl-compiler:*compile-evaluations* t))
        (load "/soundness-dispatch-working-set.lisp"))`, {eof: true}).output, 'T\n');
      {
        const fixture = lispFunction(generated, "#'soundness-dispatch-working-set::deferred-read-fixture");
        const values = list => generated.javascript.list(list, value => value);
        // Both positional widths must supply the context and original arguments.
        for (const wide of [null, generated.javascript.true]) {
          const [generic, methodFunction, base, ...args] = values(generated.vm['native-call1'](fixture, wide));
          const methodBody = fn => coreFields(fn, generated).values[8];
          const body = methodBody(methodFunction);
          const fixed = [generic, ...args, ...Array(4 - args.length).fill(null), args.length];
          const checkArgs = result => {
            assert.equal(result.length, args.length);
            args.forEach((value, i) => assert.equal(result[i], value));
          };
          const checkNext = () => {
            const [next, , , , count] = generated.vm['native-fixed-call-captured'](...fixed);
            assert.equal(count, 1);
            for (const fn of [next, generated.vm['native-call' + args.length](generic, ...args),
              generated.vm['native-tail-call' + args.length](generic, ...args)])
              checkArgs(values(generated.vm['native-call'](null, fn, null)));
          };
          checkNext();
          // Warm the same method and receiver pair with the base worker,
          // which ignores the context. Its permission must expire when
          // the escaping worker is attached again.
          const plain = coreFields(methodBody(base), generated);
          const original = replaceDirect(generated, body, plain.values[directSlotOf(plain)]);
          try {
            assert.equal(generated.vm['native-call' + args.length](generic, ...args), args[0]);
            checkArgs(values(generated.vm['native-fixed-call'](...fixed)));
            assert.equal(generated.vm['native-tail-call' + args.length](generic, ...args), args[0]);
          } finally {replaceDirect(generated, body, original);}
          checkNext();
          // Change just the packet-adapter hint on the lexical body.
          try {
            generated.vm['native-set-argument-usage'](body, 0);
            checkNext();
          } finally {generated.vm['native-set-argument-usage'](body, (1 << (args.length + 1)) - 1);}
          checkNext();
        }
      }
      await generated.mountFile('/soundness-dispatch-scan.lisp',
        await fs.readFile(new URL('./soundness-dispatch-scan.lisp', import.meta.url), 'utf8'));
      assert.equal(generated.evaluate(`(let ((miricl-compiler:*compile-evaluations* t))
        (load "/soundness-dispatch-scan.lisp"))`, {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-dispatch-scan::check-scans)',
        {eof: true}).output, 'T\n');
      const rejectsHistory = lispFunction(generated, "#'soundness-dispatch-working-set::rejects-history");
      for (const invalid of [cons(null, privateArray), cons(null, cons(privateArray, null))])
        assert.equal(generated.vm['native-call1'](rejectsHistory, invalid), generated.javascript.true);
      assert.equal(generated.evaluate(`(let ((cycle (list nil)))
        (setf (cdr cycle) cycle)
        (soundness-dispatch-working-set::rejects-history cycle))`, {eof: true}).output, 'T\n');
      await generated.mountFile('/soundness-instance-storage.lisp',
        await fs.readFile(new URL('./soundness-instance-storage.lisp', import.meta.url)));
      assert.equal(generated.evaluate('(load "/soundness-instance-storage.lisp")', {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-instance-storage::prepare)', {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-dispatch-working-set::evicted-warm)',
        {eof: true}).output, 'T\n');
      const saved = generated.saveImage(); generated.close(); generated = await Miricl.instantiate(saved);
      assert.equal(generated.evaluate('(soundness-dispatch-working-set::evicted-restored)',
        {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-effective-calls::check-held)', {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-instance-storage::check-restored)', {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate('(soundness-dispatch-scan::check-scans)',
        {eof: true}).output, 'T\n');
      assert.equal(generated.evaluate(`(and
        (ref-framed-match nil nil) (check-ref-live-observer) (check-ref-wide-captures)
        (= (soundness-shared-boa-serial (funcall *soundness-shared-constructor* 2))
           (1+ *soundness-shared-serial*))
        (check-soundness-optional-boa)
        (equal (multiple-value-list (funcall *soundness-shared-next*)) '(42 :retained)))`,
      {eof: true}).output, 'T\n');
    } finally { generated?.close(); }
  }
  // This target specialization exceeds the host's FIXNUM range. Keep its
  // numeric values and shared displaced backing through an actual image save.
  {
    const numeric = await Miricl.instantiate(await fs.readFile(process.argv[2] ?? 'miricl.wasm'));
    const numericCheck = source => assert.equal(numeric.evaluate(source, {eof: true}).output, 'T\n', source);
    try {
      numeric.evaluate('(setq miricl-compiler:*compile-evaluations* nil) (values)', {eof: true});
      numericCheck(`(flet ((upgrade= (type reference)
                        (equal (upgraded-array-element-type type)
                               (upgraded-array-element-type reference))))
        (and
          (every (lambda (type) (upgrade= type 'fixnum)) '(fixnum (signed-byte 64)))
          (every (lambda (type) (upgrade= type '(signed-byte 8)))
                 '((signed-byte 8) (or bit (signed-byte 8))))
          (upgrade= '(member 0 2) '(unsigned-byte 2))
          (upgrade= '(or bit (integer 2 5)) '(unsigned-byte 3))
          (upgrade= '(and fixnum (integer 2 5)) '(unsigned-byte 3))
          (eq (upgraded-array-element-type '(unsigned-byte 1)) 'bit)
          (equal (upgraded-array-element-type '(unsigned-byte 64)) '(unsigned-byte 64))
          (upgrade= '(and (member 0 :non-integer) integer) '(integer 0 0))
          (eq (upgraded-array-element-type '(and (member 0 3 :x) (integer 1 2))) nil)
          (upgrade= '(and (member 0 3 :x) (member 1 3 :y) integer) '(eql 3))
          (upgrade= '(and (or bit character) integer) 'bit)
          (upgrade= (cons 'or (make-list 9000 :initial-element 'fixnum)) 'fixnum)
          (upgrade= (cons 'or (make-list 9000 :initial-element '(signed-byte 8))) '(signed-byte 8))
          (every (lambda (type) (upgrade= (list 'or type type) type))
                 '((signed-byte 64) (unsigned-byte 63) (unsigned-byte 64)
                   (unsigned-byte 1) (integer 0 1) (integer (0) (3))))
          (upgrade= '(and (signed-byte 8) (integer 0 1)) 'bit)
          (upgrade= '(and (member 0 #\\a) integer) '(integer 0 0))
          (upgrade= '(and (signed-byte 1) bit) '(integer 0 0))
          (upgrade= '(and (signed-byte 127) (unsigned-byte 128)) '(unsigned-byte 126))
          (upgrade= '(or (signed-byte 127) (unsigned-byte 127)) '(signed-byte 128))
          (eq (upgraded-array-element-type '(or character (unsigned-byte 1))) t)
          (eq (upgraded-array-element-type '(double-float (0d0) 0d0)) nil)
          (eq (upgraded-array-element-type
                (list 'and (cons 'or (make-list 9000 :initial-element '(eql 2))) 'fixnum)) 'fixnum)
          (let ((array (make-array 1 :element-type '(signed-byte 8) :initial-element 127)))
            (and (equal (array-element-type array) '(signed-byte 8))
                 (= (setf (aref array 0) -128) -128)
                 (every (lambda (invalid)
                          (handler-case (progn (setf (aref array 0) invalid) nil)
                            (type-error () (= (aref array 0) -128))))
                        '(-129 128 1000))
                 (= (setf (aref array 0) 127) (aref array 0) 127)
                 (handler-case
                     (progn (make-array 1 :element-type '(signed-byte 8) :initial-element 128) nil)
                   (type-error () t))))))`);
      for (const safety of [0, 1, 3]) {
        numericCheck(`(let* ((values '(0 -1 -9223372036854775808 9223372036854775807 9007199254740993))
            (array (make-array (length values) :element-type 'fixnum :initial-contents values))
            (writer (miricl-compiler:compile-native '(lambda (array index value)
              (declare (type (simple-array fixnum (*)) array)
                (optimize (space 3) (speed 1) (debug 1) (safety ${safety})))
              (values (setf (aref array index) value) (aref array index))))))
          (and (typep array '(simple-array fixnum (*))) (not (simple-vector-p array))
            (loop for value in values for index from 0 always
              (equal (multiple-value-list (funcall writer array index value)) (list value value)))
            (handler-case (progn (funcall writer array 0 9223372036854775808) nil)
              (type-error () (= (aref array 0) 0)))
            (handler-case (progn (funcall writer array 0 1/2) nil)
              (type-error () (= (aref array 0) 0)))
            (equalp array (coerce values 'vector))))`);
      }
      numeric.evaluate(`(defparameter *soundness-fixnum-base*
        (make-array 3 :element-type 'fixnum :adjustable t
          :initial-contents '(0 -9223372036854775808 9223372036854775807)))
        (defparameter *soundness-fixnum-view*
          (make-array 2 :element-type '(signed-byte 64)
            :displaced-to *soundness-fixnum-base* :displaced-index-offset 1))
        (adjust-array *soundness-fixnum-base* 5 :initial-element 0) (values)`, {eof: true});
      numericCheck(`(let ((array (make-array 2 :element-type '(double-float -1d0 1d0)
                              :initial-contents '(-0d0 0.5d0))))
        (and (eq (upgraded-array-element-type 'short-float) 'single-float)
          (eq (upgraded-array-element-type 'long-float) 'double-float)
          (eq (array-element-type array) 'double-float)
          (typep array '(simple-array double-float (2)))
          (nth-value 0 (subtypep '(simple-array double-float (2)) 'vector))
          (not (stringp array))
          (handler-case (progn (setf (aref array 1) 1.0f0) nil)
            (type-error () (eql (aref array 1) 0.5d0)))))`);
      numeric.evaluate(`(defparameter *soundness-double-base*
        (make-array 3 :element-type 'double-float :adjustable t :initial-contents '(0d0 -0d0 2d0)))
        (defparameter *soundness-double-view*
          (make-array 2 :element-type 'double-float
            :displaced-to *soundness-double-base* :displaced-index-offset 1))
        (adjust-array *soundness-double-base* 4 :initial-element 3d0) (values)`, {eof: true});
      numeric.evaluate(`(defparameter *soundness-single-base*
        (make-array 3 :element-type '(short-float -3.0f0 3.0f0) :adjustable t
          :initial-contents '(0.0f0 -0.0f0 2.0f0)))
        (defparameter *soundness-single-view*
          (make-array 2 :element-type 'single-float
            :displaced-to *soundness-single-base* :displaced-index-offset 1))
        (adjust-array *soundness-single-base* 4 :initial-element 3.0f0) (values)`, {eof: true});
      numericCheck(`(and (typep *soundness-single-view* '(vector short-float 2))
        (nth-value 0 (subtypep '(simple-array single-float (2)) 'vector))
        (handler-case (progn (setf (aref *soundness-single-view* 1) 1d0) nil)
          (type-error () (eql (aref *soundness-single-view* 1) 2.0f0))))`);
      numericCheck(`(let* ((octets (coerce #(0 128 255) '(simple-array (unsigned-byte 8) (3))))
                          (singles (make-sequence '(vector short-float 2) 2 :initial-element -0.0f0))
                          (copy (concatenate '(vector single-float 3) singles '(2.0f0)))
                          (doubles (coerce #(1d0 -0d0) '(simple-array double-float (2)))))
        (and (equal (array-element-type octets) '(unsigned-byte 8))
          (equalp octets #(0 128 255))
          (eq (array-element-type singles) 'single-float)
          (eq (array-element-type copy) 'single-float)
          (minusp (float-sign (aref copy 0)))
          (eql (aref copy 2) 2.0f0)
          (eq (array-element-type doubles) 'double-float)
          (minusp (float-sign (aref doubles 1)))))`);
      numeric.evaluate(`(defparameter *soundness-byte-base*
        (make-array 4 :element-type '(unsigned-byte 8) :adjustable t :initial-contents '(0 127 128 255)))
        (defparameter *soundness-byte-view*
          (make-array 2 :element-type '(unsigned-byte 8)
            :displaced-to *soundness-byte-base* :displaced-index-offset 2))
        (adjust-array *soundness-byte-base* 5 :initial-element 3) (values)`, {eof: true});
      numericCheck(`(and
        (typep *soundness-byte-view* '(vector (unsigned-byte 8) 2))
        (nth-value 0 (subtypep '(simple-array (unsigned-byte 8) (2)) 'vector))
        (let ((shift (miricl-compiler:compile-native
                       '(lambda (array count store)
                          (let* ((byte (aref array 1)) (shifted (ash byte count)))
                            (if store (setf (aref array 1) shifted) shifted))))))
          (and (= (funcall shift *soundness-byte-view* 8 nil) 65280)
            (= (funcall shift *soundness-byte-view* -4 nil) 15)
            (= (funcall shift *soundness-byte-view* 80 nil) 308276084001730439550074880)
            (handler-case (progn (funcall shift *soundness-byte-view* 8 t) nil)
              (type-error () (= (aref *soundness-byte-view* 1) 255)))
            (handler-case (progn (funcall shift *soundness-byte-view* 80 t) nil)
              (type-error () (= (aref *soundness-byte-view* 1) 255))))))`);
      await numeric.mountFile('/packed-vectors.lisp',
        await fs.readFile(new URL('./fixtures/packed-vectors.lisp', import.meta.url), 'utf8'));
      numericCheck('(load "/packed-vectors.lisp")');
      const restored = await Miricl.instantiate(numeric.saveImage());
      try {
        assert.equal(restored.evaluate(`(and
          (cl-user::check-packed-round-trip)
          (eq (array-element-type *soundness-fixnum-base*) 'fixnum)
          (eq (array-displacement *soundness-fixnum-view*) *soundness-fixnum-base*)
          (= (aref *soundness-fixnum-view* 0) -9223372036854775808)
          (= (aref *soundness-fixnum-view* 1) 9223372036854775807)
          (progn (setf (aref *soundness-fixnum-base* 1) 9007199254740993)
            (= (aref *soundness-fixnum-view* 0) 9007199254740993))
          (progn (setf (aref *soundness-fixnum-view* 1) -9223372036854775808)
            (= (row-major-aref *soundness-fixnum-base* 2) -9223372036854775808))
          (eq (array-element-type *soundness-double-base*) 'double-float)
          (eq (array-displacement *soundness-double-view*) *soundness-double-base*)
          (minusp (float-sign (aref *soundness-double-view* 0)))
          (eql (aref *soundness-double-view* 1) 2d0)
          (progn (setf (aref *soundness-double-base* 2) -1.75d0)
            (eql (aref *soundness-double-view* 1) -1.75d0))
          (eq (array-element-type *soundness-single-base*) 'single-float)
          (eq (array-displacement *soundness-single-view*) *soundness-single-base*)
          (minusp (float-sign (aref *soundness-single-view* 0)))
          (eql (aref *soundness-single-view* 1) 2.0f0)
          (equal (array-element-type *soundness-byte-view*) '(unsigned-byte 8))
          (eq (array-displacement *soundness-byte-view*) *soundness-byte-base*)
          (= (aref *soundness-byte-view* 0) 128)
          (= (aref *soundness-byte-view* 1) 255)
          (progn (setf (aref *soundness-byte-view* 1) 200)
            (= (aref *soundness-byte-base* 3) 200)))`, {eof: true}).output, 'T\n');
      } finally { restored.close(); }
    } finally { numeric.close(); }
  }
  // These private method bodies are callable independently of their public
  // MOP generic functions. Keep their checked boundary and live callbacks.
  evaluate(`(defclass soundness-mop-meta (standard-class) ())
    (defmethod miricl-mop:validate-superclass
        ((class soundness-mop-meta) (super standard-class)) t)
    (defvar *soundness-mop-events* nil)
    (defmethod miricl-mop:class-finalized-p :around ((class soundness-mop-meta))
      (push :finalized *soundness-mop-events*)
      (values (call-next-method) :discarded))
    (defmethod miricl-mop:finalize-inheritance :around ((class soundness-mop-meta))
      (push :finalize *soundness-mop-events*)
      (values (call-next-method) :discarded))
    (defmethod class-name :around ((class soundness-mop-meta))
      (push :name *soundness-mop-events*) (call-next-method))
    (defclass soundness-mop-record () ((value :initarg :value))
      (:metaclass soundness-mop-meta) (:default-initargs :value 42)) (values)`);
  check(`(let* ((class (find-class 'soundness-mop-record))
      (slots (symbol-function (compiler-primitive 10 1 "%%STANDARD-CLASS-SLOTS")))
      (defaults (symbol-function (compiler-primitive 10 1 "%%STANDARD-CLASS-DEFAULT-INITARGS"))))
    (labels ((recover ()
               (and (consp (funcall slots class))
                 (= (slot-value (make-instance class) 'value) 42)))
             (reject (function arguments &optional arityp)
               (and (handler-case (progn (apply function arguments) nil)
                      (program-error (condition) (plusp (length (princ-to-string condition))))
                      (error (condition)
                        (and (not arityp) (plusp (length (princ-to-string condition))))))
                    (recover))))
      (and
        (every (lambda (function)
          (and (reject function nil t) (reject function (list class class) t)
            (every (lambda (object) (reject function (list object)))
                   (list nil 3 'not-a-class #()))))
          (list slots defaults))
        ;; MIRICL retains lazy CLASS-SLOTS finalization; defaults still reject
        ;; an unfinalized class and call the extensible CLASS-NAME diagnostic.
        (progn (make-instances-obsolete class)
          (let ((*soundness-mop-events* nil))
            (and (handler-case (progn (funcall defaults class) nil) (error () t))
              (member :name *soundness-mop-events*)
              (not (member :finalize *soundness-mop-events*))
              (let* ((slot-values (multiple-value-list (funcall slots class)))
                     (default-values (multiple-value-list (funcall defaults class))))
                (and (member :finalized *soundness-mop-events*)
                  (member :finalize *soundness-mop-events*)
                  (equal slot-values (list (funcall slots class)))
                  (equal default-values (list (funcall defaults class)))
                  (eq (car slot-values) (miricl-mop:class-slots class))
                  (eq (car default-values) (miricl-mop:class-default-initargs class))
                  (recover)))))))))`);
  console.log('Soundness: native MOP readers reject invalid calls with recovery and retain finalization callbacks, sharing and values.');
  // MIRICL retains direct slot documentation; effective slots initially have
  // no merged documentation but support explicit assignments through the GF.
  evaluate(`(defclass soundness-slot-documentation ()
    ((documented :documentation "Retained slot documentation") (undocumented))) (values)`);
  check(`(let* ((class (find-class 'soundness-slot-documentation))
      (direct (miricl-mop:class-direct-slots class))
      (documented (find 'documented direct :key #'miricl-mop:slot-definition-name))
      (undocumented (find 'undocumented direct :key #'miricl-mop:slot-definition-name))
      (effective (find 'documented (miricl-mop:class-slots class)
                      :key #'miricl-mop:slot-definition-name))
      (reader (compile-native '(lambda (slot) (documentation slot t)))))
    (and (equal (funcall reader documented) "Retained slot documentation")
      (null (funcall reader undocumented)) (null (funcall reader effective))
      (unwind-protect
        (progn (setf (documentation effective t) "Assigned effective documentation")
          (equal (funcall reader effective) "Assigned effective documentation"))
        (setf (documentation effective t) nil))))`);
  // Unary runtime callbacks preserve complete method values and cleanup. Keep
  // dispatch class-only: EQL profiles deliberately retain ordinary dispatch.
  evaluate(`(defgeneric soundness-unary-callback (object))
    (defvar *soundness-unary-scope* :outside)
    (funcall (compile-native '(lambda ()
      (defmethod soundness-unary-callback ((object t))
        (declare (optimize (debug 0))) (values t :parent))
      (defmethod soundness-unary-callback ((object symbol))
        (declare (optimize (debug 0)))
        (case object
          (:zero (values))
          (:many (values t :second :third :fourth :fifth))
          (:escape (let ((*soundness-unary-scope* :inside))
                     (throw 'soundness-unary-exit (values :escaped :extra))))
          (:failure (let ((*soundness-unary-scope* :inside)) (error "Callback failure")))
          (otherwise (multiple-value-bind (value extra) (call-next-method)
                       (values value :child extra)))))))) (values)`);
  check(`(let* ((metadata (symbol-function (compiler-primitive 10 1 "%%CLOS-METHOD-METADATA")))
      (original (fdefinition 'miricl-mop:class-finalized-p))
      (replacement (compile-native '(lambda (object) (values t :replacement object))))
      (class (find-class 'standard-object)) (result nil))
    (labels ((probe (object) (funcall metadata 0 object nil))
             (normal () (equal (multiple-value-list (probe :normal)) '(t :child :parent))))
      (unwind-protect
        (progn
          (setf (fdefinition 'miricl-mop:class-finalized-p) #'soundness-unary-callback)
          (dotimes (i 8) (normal))
          (setq result
            (and (normal)
              (null (multiple-value-list (probe :zero)))
              (equal (multiple-value-list (probe :many)) '(t :second :third :fourth :fifth))
              (equal (multiple-value-list (catch 'soundness-unary-exit (probe :escape)))
                     '(:escaped :extra))
              (eq *soundness-unary-scope* :outside)
              (handler-case (progn (probe :failure) nil) (error () t))
              (eq *soundness-unary-scope* :outside) (normal)
              (equal (multiple-value-list
                (probe (progn (setf (fdefinition 'miricl-mop:class-finalized-p) replacement)
                              :changed))) '(t :replacement :changed)))))
        (setf (fdefinition 'miricl-mop:class-finalized-p) original))
      (and result
        (equal (multiple-value-list (probe class))
               (multiple-value-list (miricl-mop:class-finalized-p class))))))`);
  console.log('Soundness: unary MOP callbacks retain next methods, full values, live bindings and nonlocal cleanup.');
  // A native dynamic call with five operands exercises the general argument
  // transport. A late scalar miss must leave each operand for ordinary dispatch.
  check(`(let ((invoke (compile-native '(lambda (function a b c d e)
                   (declare (optimize (safety 1) (debug 0)))
                   (funcall function a b c d e))))
               (wide (ash 1 80)))
    (and (equal (multiple-value-list (funcall invoke #'logeqv 1 2 4 8 wide))
                (list (+ wide 15)))
         (handler-case (progn (funcall invoke #'logand 0 2 4 8 :last) nil)
           (type-error (condition)
             (and (eq (type-error-datum condition) :last)
                  (eq (type-error-expected-type condition) 'integer))))
         (equal (multiple-value-list (funcall invoke #'logeqv 1 2 4 8 16)) '(31))))`);
  // The private fixed-call ABI must recognize saved function objects, including
  // after rebinding their names, and retain the ordinary checked boundary.
  check(`(let* ((tail-name (compiler-primitive 10 1 "%%NTHCDR"))
      (copy-name (compiler-primitive 10 1 "%%LIST-COPY"))
      (slot-name (compiler-primitive 10 1 "%%SLOT-OPERATION"))
      (tail (symbol-function tail-name)) (copy (symbol-function copy-name))
      (slot (symbol-function slot-name))
      (one (compile-native '(lambda (f a) (funcall f a))))
      (two (compile-native '(lambda (f a b) (funcall f a b))))
      (three (compile-native '(lambda (f a b c) (funcall f a b c))))
      (four (compile-native '(lambda (f a b c d) (funcall f a b c d))))
      (five (compile-native '(lambda (f a b c d e) (funcall f a b c d e))))
      (replacement (compile-native '(lambda (&rest arguments)
        (declare (ignore arguments)) (values :replacement :extra))))
      (items (list :first :second))
      (object (make-instance 'soundness-mop-record)))
    (labels ((recover ()
               (and (equal (multiple-value-list (funcall two tail 1 items))
                           (list (cdr items)))
                    (equal (multiple-value-list (funcall four slot 0 object 'value nil)) '(42))))
             (reject (thunk &optional arityp)
               (and (handler-case (progn (funcall thunk) nil)
                      (program-error (condition) (plusp (length (princ-to-string condition))))
                      (error (condition)
                        (and (not arityp) (plusp (length (princ-to-string condition))))))
                    (recover))))
      (and
        (every (lambda (function)
          (and (reject (lambda () (funcall one function nil)) t)
               (reject (lambda () (funcall three function nil nil nil)) t)))
          (list tail copy))
        (reject (lambda () (funcall three slot 0 object 'value)) t)
        (reject (lambda () (funcall five slot 0 object 'value nil nil)) t)
        (every (lambda (selector)
          (and (reject (lambda () (funcall two copy items selector)))
               (reject (lambda () (funcall four slot selector object 'value nil)))))
          (list -1 (expt 2 40) :bad-selector))
        (reject (lambda () (funcall two tail 1 :not-a-list)))
        (reject (lambda () (funcall two tail -1 items)))
        (reject (lambda () (funcall two copy :not-a-list 0)))
        (reject (lambda () (funcall two copy (list :not-a-pair) 1)))
        (reject (lambda () (funcall four slot 0 17 'value nil)))
        (every (lambda (entry)
          (let ((name (car entry)) (original (cdr entry)))
            (unwind-protect
              (progn (setf (symbol-function name) replacement)
                (and (if (eq name slot-name)
                       (equal (multiple-value-list (funcall four original 0 object 'value nil)) '(42))
                       (equal (multiple-value-list (funcall two original
                                  (if (eq name tail-name) 1 items)
                                  (if (eq name tail-name) items 0)))
                              (list (if (eq name tail-name) (cdr items) items))))
                     (equal (multiple-value-list
                       (if (eq name slot-name)
                         (funcall four (symbol-function name) 0 object 'value nil)
                         (funcall two (symbol-function name) nil nil))) '(:replacement :extra))))
              (setf (symbol-function name) original))))
          (list (cons tail-name tail) (cons copy-name copy) (cons slot-name slot)))
        (recover))))`);
  // A warmed symbol designator must select its live binding at each fixed
  // call, including changes that leave the native fast path entirely.
  check(`(let* ((name (gensym "SOUNDNESS-FIXED-DESIGNATOR-"))
      (native (compile-native '(lambda (x)
        (declare (optimize (debug 1) (safety 1)))
        (case x (0 (values)) (1 (values nil)) (otherwise (values x nil :native))))))
      (full (compile-native '(lambda (function x effect)
        (declare (optimize (debug 1) (safety 1)))
        (multiple-value-list
          (funcall (progn (funcall effect :function) function)
            (progn (funcall effect :argument) (values x :ignored)))))))
      (primary (compile-native '(lambda (function x)
        (declare (optimize (debug 1) (safety 1)))
        (list (funcall function x) :done))))
      (discard (compile-native '(lambda (function x)
        (declare (optimize (debug 1) (safety 1)))
        (funcall function x) :done)))
      (events nil))
    (labels ((observe (event) (push event events) (values :noise :extra))
             (recover ()
               (setf (symbol-function name) native)
               (equal (funcall full name 2 #'observe) '(2 nil :native))))
      (unwind-protect
        (and (recover)
          (progn (dotimes (i 8) (funcall full name 2 #'observe)) t)
          (progn (setq events nil)
            (and (null (funcall full name 0 #'observe))
              (equal (reverse events) '(:function :argument))))
          (equal (funcall full name 1 #'observe) '(nil))
          (equal (funcall primary name 0) '(nil :done))
          (equal (funcall primary name 2) '(2 :done))
          (eq (funcall discard name 2) :done)
          (progn (setf (symbol-function name) (lambda (x) (values x :interpreted)))
            (equal (funcall full name 2 #'observe) '(2 :interpreted)))
          (progn (setf (symbol-function name) #'identity)
            (equal (funcall full name 2 #'observe) '(2)))
          (progn (setf (symbol-function name) (compile-native '(lambda () :wrong-arity)))
            (and (handler-case (progn (funcall full name 2 #'observe) nil)
                   (program-error (condition) (plusp (length (princ-to-string condition)))))
              (recover)))
          (progn (fmakunbound name)
            (and (handler-case (progn (funcall full name 2 #'observe) nil)
                   (undefined-function (condition) (eq (cell-error-name condition) name)))
              (recover)))
          (equal (funcall full native 2 #'observe) '(2 nil :native)))
        (fmakunbound name))))`);
  console.log('Soundness: warmed symbol calls preserve live binding changes, value demand, effects and rejection recovery.');
  evaluate(`(defvar *soundness-slot-calls* 0)
    (defmethod miricl-mop:slot-value-using-class :around
        ((class soundness-mop-meta) (object soundness-mop-record) slot)
      (incf *soundness-slot-calls*) (values (call-next-method) :discarded)) (values)`);
  // An inherited generated accessor can use a slot proof even when another
  // primary follows it. Its private effective-method boundary still validates
  // the complete next-method spine before publishing that proof.
  evaluate(`(defclass soundness-inherited-slot-base ()
      ((value :initform 11 :reader soundness-inherited-slot)))
    (defclass soundness-inherited-slot-child (soundness-inherited-slot-base)
      ((value :initform 42 :reader soundness-inherited-slot)))
    (defparameter *soundness-inherited-object* (make-instance 'soundness-inherited-slot-child))
    (defparameter *soundness-inherited-reader*
      (compile-native '(lambda (object) (soundness-inherited-slot object)))) (values)`);
  check(`(let* ((gf (fdefinition 'soundness-inherited-slot))
       (methods (compute-applicable-methods gf (list *soundness-inherited-object*)))
       (primitive (symbol-function (compiler-primitive 10 1 "%%PROPERTY-EFFECTIVE"))))
    (labels ((recover () (= (funcall *soundness-inherited-reader* *soundness-inherited-object*) 42))
             (reject (next)
               (and (handler-case
                      (progn (funcall primitive nil (list 'call-method (car methods) next)
                               gf (list *soundness-inherited-object*)) nil)
                      (type-error (condition)
                        (let ((*print-circle* t)) (plusp (length (princ-to-string condition))))))
                    (recover))))
      (let ((cycle (list (cadr methods))))
        (setf (cdr cycle) cycle)
        (and (cdr methods) (recover) (reject (cons (car methods) :tail))
             (reject cycle) (recover)))))`);
  check(`(let ((function (symbol-function (compiler-primitive 10 1 "%%SLOT-OPERATION")))
      (object (make-instance 'soundness-mop-record))
      (driver (compile-native '(lambda (function object)
        (let ((events nil))
          (values (multiple-value-list (funcall function
            (progn (push :mode events) 0) (progn (push :object events) object)
            (progn (push :name events) 'value) (progn (push :value events) nil)))
            (reverse events)))))))
    (let ((*soundness-slot-calls* 0))
      (and (equal (multiple-value-list (funcall driver function object))
                  '((42) (:mode :object :name :value)))
           (= *soundness-slot-calls* 1))))`);
  console.log('Soundness: fixed primitive aliases retain identity, validation, recovery, operand order and custom MOP callbacks.');
  // Public function objects also escape through ordinary user aliases.
  // Rebinding an alias must preserve the saved object and its arity checks.
  check(`(let* ((items (list :first :second))
      (object (make-instance 'soundness-mop-record))
      (one (compile-native '(lambda (function a) (funcall function a))))
      (two (compile-native '(lambda (function a b) (funcall function a b))))
      (replacement (compile-native '(lambda (&rest arguments)
        (declare (ignore arguments)) (values :replacement :extra)))))
    (every (lambda (entry)
      (destructuring-bind (public-name arguments expected) entry
        (let ((name (gensym "SOUNDNESS-ALIAS-")) (saved (fdefinition public-name)))
          (setf (fdefinition name) saved)
          (labels ((invoke ()
                     (if (cdr arguments)
                       (funcall two saved (car arguments) (cadr arguments))
                       (funcall one saved (car arguments))))
                   (recover ()
                     (and (equal (multiple-value-list (invoke)) (list expected))
                       (if (eq public-name 'copy-list) (not (eq (invoke) items)) t))))
            (and
              (handler-case
                (progn (if (cdr arguments) (funcall one saved nil)
                           (funcall two saved nil nil)) nil)
                (program-error (condition) (plusp (length (princ-to-string condition)))))
              (recover)
              (unwind-protect
                (progn (setf (fdefinition name) replacement)
                  (and (recover)
                    (equal (multiple-value-list (apply (fdefinition name) arguments))
                           '(:replacement :extra))))
                (setf (fdefinition name) saved))
              (prog1 (recover) (fmakunbound name)))))))
      (list (list 'nth (list 1 items) :second)
            (list 'nthcdr (list 1 items) (cdr items))
            (list 'list-length (list items) 2)
            (list 'copy-list (list items) items)
            (list 'slot-value (list object 'value) 42))))`);
  evaluate(`(defun soundness-alias-car (items) (car items))
    (defun soundness-alias-nthcdr (count items) (nthcdr count items))
    (setf (fdefinition 'soundness-alias-nth) (compile-native
      '(lambda (count items) (values (soundness-alias-car (soundness-alias-nthcdr count items))))))
    (values)`);
  check(`(let* ((saved (fdefinition 'soundness-alias-nth))
      (original-car (fdefinition 'soundness-alias-car))
      (original-tail (fdefinition 'soundness-alias-nthcdr))
      (driver (compile-native '(lambda (function count items)
        (let ((events nil))
          (values (multiple-value-list
                    (funcall (progn (push :function events) function)
                      (progn (push :count events) count)
                      (progn (push :items events) items)))
                  (reverse events))))))
      (factory (compile-native '(lambda ()
        (let ((events nil))
          (values
            (lambda (tail)
              (push (list :car tail) events) (values :current-car :discarded))
            (lambda (count items)
              (push (list :nthcdr count items) events)
              (values '(:current-tail) :discarded))
            (lambda () (reverse events)))))))
      (runner (compile-native '(lambda (driver saved items car-callback tail-callback
                                       original-car original-tail)
        (unwind-protect
          (progn (setf (fdefinition 'soundness-alias-car) car-callback
                       (fdefinition 'soundness-alias-nthcdr) tail-callback)
            (multiple-value-list (funcall driver saved 1 items)))
          (setf (fdefinition 'soundness-alias-car) original-car
                (fdefinition 'soundness-alias-nthcdr) original-tail)))))
      (items (list :first :second)))
    (multiple-value-bind (car-callback tail-callback read-events) (funcall factory)
      (let ((result (funcall runner driver saved items car-callback tail-callback
                             original-car original-tail)))
        (and (equal result '((:current-car) (:function :count :items)))
             (equal (funcall read-events)
                    (list (list :nthcdr 1 items) '(:car (:current-tail))))
             (equal (multiple-value-list (funcall saved 1 items)) '(:second))))))`);
  console.log('Soundness: saved function objects retain identity and arity checks; user callbacks preserve operand order and one value.');
  // Initarg validation uses intrinsic method-selection caches. A warmed
  // constructor must observe method keyword changes without repeating hooks.
  check(`(progn
    (defclass soundness-initarg-cache () ())
    (defparameter *soundness-initarg-cache-calls* 0)
    (dotimes (i 3) (make-instance 'soundness-initarg-cache))
    (labels ((reject ()
               (handler-case
                   (progn (make-instance 'soundness-initarg-cache :added 42) nil)
                 (error () t))))
      (and (reject)
        (progn
          (defmethod initialize-instance :after
              ((object soundness-initarg-cache) &key added)
            (when (eql added 42) (incf *soundness-initarg-cache-calls*)))
          (let ((method (find-method #'initialize-instance '(:after)
                          (list (find-class 'soundness-initarg-cache)))))
            (unwind-protect
              (and (typep (make-instance 'soundness-initarg-cache :added 42) 'soundness-initarg-cache)
                   (= *soundness-initarg-cache-calls* 1)
                   (typep (make-instance 'soundness-initarg-cache :added 42) 'soundness-initarg-cache)
                   (= *soundness-initarg-cache-calls* 2))
              (remove-method #'initialize-instance method))))
        (reject) (= *soundness-initarg-cache-calls* 2)
        (typep (make-instance 'soundness-initarg-cache) 'soundness-initarg-cache))))`);
  console.log('Soundness: warmed initarg checks observe method keyword changes and invoke hooks once.');
  check(`(progn
    (defclass soundness-constructor-plan ()
      ((value :initarg :value) (alias :initarg :value)))
    (defparameter *soundness-constructor-hooks* 0)
    (let* ((class (find-class 'soundness-constructor-plan))
           (first (make-instance class :value 1))
           (second (make-instance 'soundness-constructor-plan :value 2)))
      (dotimes (i 12) (make-instance class :value i))
      (setf (slot-value first 'value) 7)
      (and (= (slot-value first 'alias) 1)
           (= (slot-value second 'value) 2)
           (= (slot-value second 'alias) 2)
           (progn
             (defmethod shared-initialize :after
                 ((object soundness-constructor-plan) slots &key value)
               (declare (ignore object slots value))
               (incf *soundness-constructor-hooks*))
             (let ((method (find-method #'shared-initialize '(:after)
                             (list class (find-class t)))))
               (unwind-protect
                   (and (= (slot-value (make-instance class :value 3) 'value) 3)
                        (= *soundness-constructor-hooks* 1))
                 (remove-method #'shared-initialize method))))
           (progn
             (dotimes (i 12) (make-instance class :value i))
             (defclass soundness-constructor-plan ()
               ((value :initarg :value) (added :initform 41)))
             (let ((object (make-instance class :value 9)))
               (and (= (slot-value object 'value) 9)
                    (= (slot-value object 'added) 41)))))))`);
  console.log('Soundness: warmed constructors preserve fresh slot storage, user initialization and class redefinition.');
  evaluate(`(defclass soundness-initarg-owned-union () ())
    (defmethod initialize-instance :after ((object soundness-initarg-owned-union) &key one two)
      (declare (ignore object one two))) (values)`);
  check(`(let* ((object (make-instance 'soundness-initarg-owned-union))
      (checker (symbol-function (compiler-primitive 10 1 "%%STANDARD-CHECK-INITARGS")))
      (name (compiler-primitive 10 1 "%CHECK-KEYS"))
      (original (symbol-function name)) (retained nil))
    (unwind-protect
        (progn
          (setf (symbol-function name)
            (lambda (arguments allowed allow)
              (funcall original arguments allowed allow)
              (push allowed retained)))
          (funcall checker object '(:one 1 :two 2) '(initialize-instance) t nil)
          ;; The ordinary final checker may retain its argument. Mutating it
          ;; after return must not alter method metadata or the next union.
          (when (car retained) (rplaca (car retained) :changed) (rplacd (car retained) nil))
          (funcall checker object '(:one 3 :two 4) '(initialize-instance) t nil)
          (let ((union (car retained))
                (keys (function-keywords (find-method #'initialize-instance '(:after)
                        (list (find-class 'soundness-initarg-owned-union))))))
            (and (member :one keys) (member :two keys)
              (member :one union) (member :two union) t)))
      (setf (symbol-function name) original)))`);
  // Custom MOP readers own these lists. Their mutable results are untrusted
  // boundary data, distinct from the standard readers' immutable metadata.
  evaluate(`(defclass soundness-initarg-reader () ())
    (defmethod initialize-instance :after ((object soundness-initarg-reader) &key original)
      (declare (ignore object original)))
    (defparameter *soundness-initarg-reader-target*
      (find-method #'initialize-instance '(:after) (list (find-class 'soundness-initarg-reader))))
    (defvar *soundness-initarg-reader-list* nil)
    (defvar *soundness-initarg-reader-calls* 0) (values)`);
  check(`(let* ((object (make-instance 'soundness-initarg-reader))
      (checker (symbol-function (compiler-primitive 10 1 "%%STANDARD-CHECK-INITARGS")))
      (pair (list :original 'value))
      (*soundness-initarg-reader-list* (list 'object '&key (list pair nil)))
      (*soundness-initarg-reader-calls* 0)
      (reader nil))
    (labels ((accept (arguments)
               (funcall checker object arguments '(initialize-instance) t nil) t)
             (reject (arguments)
               (handler-case (progn (accept arguments) nil)
                 (error (condition) (plusp (length (princ-to-string condition)))))))
      ;; Warm the standard metadata path before changing its reader protocol.
      (dotimes (i 8) (accept '(:original 1)))
      (unwind-protect
        (progn
          (setq reader (eval '(defmethod miricl-mop:method-lambda-list :around
              ((method (eql *soundness-initarg-reader-target*)))
            (incf *soundness-initarg-reader-calls*) *soundness-initarg-reader-list*)))
          (dotimes (i 8) (accept '(:original 1)))
          (and
            (let ((before *soundness-initarg-reader-calls*))
              (and (accept '(:original 2)) (> *soundness-initarg-reader-calls* before)))
            ;; Rename inside the same outer spine and nested key pair.
            (progn (setf (car pair) :renamed)
              (and (accept '(:renamed 3)) (reject '(:original 4))))
            (progn (setf (cdr (last *soundness-initarg-reader-list*))
                         (list '&allow-other-keys))
              (accept '(:unlisted 5)))
            (progn (setf (cdddr *soundness-initarg-reader-list*) nil)
              (reject '(:unlisted 5)))
            (every (lambda (bad)
              (let ((*soundness-initarg-reader-list* bad))
                (and (reject nil)
                  (let ((*soundness-initarg-reader-list* (list 'object '&key (list pair nil))))
                    (accept '(:renamed 6))))))
              (list #() "object"
                (cons 'object :tail)
                (let ((cycle (list 'object))) (setf (cdr cycle) cycle) cycle)
                (list 'object '&key (list (list :bad 'value 'extra) nil))
                (list 'object '&key (list (cons :bad :tail) nil))))))
        (when reader (remove-method #'miricl-mop:method-lambda-list reader)))
      (and (accept '(:original 7)) (reject '(:renamed 8))
        (let ((original (fdefinition 'miricl-mop:method-lambda-list)))
          (unwind-protect
            (progn
              (setf (fdefinition 'miricl-mop:method-lambda-list)
                (lambda (method)
                  (if (eq method *soundness-initarg-reader-target*)
                    *soundness-initarg-reader-list* (funcall original method))))
              (and (accept '(:renamed 9)) (reject '(:original 10))))
            (setf (fdefinition 'miricl-mop:method-lambda-list) original)))
        (accept '(:original 11)))))`);
  console.log('Soundness: warmed initarg checks observe mutable custom method metadata and recover after rejection.');
  evaluate(`(defclass soundness-initarg-slot-reader ()
      ((first :initarg :first) (second :initarg :second)))
    (defvar *soundness-initarg-slot-class* nil)
    (defvar *soundness-initarg-slot-target* nil)
    (defvar *soundness-initarg-slot-list* nil)
    (defvar *soundness-initarg-slot-keys* nil) (values)`);
  check(`(let* ((object (make-instance 'soundness-initarg-slot-reader))
      (checker (symbol-function (compiler-primitive 10 1 "%%STANDARD-CHECK-INITARGS")))
      (*soundness-initarg-slot-class* (class-of object))
      (slots (miricl-mop:class-slots *soundness-initarg-slot-class*))
      (*soundness-initarg-slot-target* (find 'first slots :key #'miricl-mop:slot-definition-name))
      (second (find 'second slots :key #'miricl-mop:slot-definition-name))
      (*soundness-initarg-slot-list* (list *soundness-initarg-slot-target*))
      (*soundness-initarg-slot-keys* (list :borrowed))
      (slot-reader nil) (key-reader nil))
    (labels ((accept (arguments) (funcall checker object arguments nil t nil) t)
             (reject (arguments)
               (handler-case (progn (accept arguments) nil)
                 (error (condition) (plusp (length (princ-to-string condition)))))))
      (dotimes (i 8) (accept '(:first 1)))
      (unwind-protect
        (progn
          (setq slot-reader (eval '(defmethod miricl-mop:class-slots :around
              ((class (eql *soundness-initarg-slot-class*))) *soundness-initarg-slot-list*)))
          (setq key-reader (eval '(defmethod miricl-mop:slot-definition-initargs :around
              ((slot (eql *soundness-initarg-slot-target*))) *soundness-initarg-slot-keys*)))
          (dotimes (i 8) (accept '(:borrowed 1)))
          (and (reject '(:first 1))
            (progn (setf (car *soundness-initarg-slot-keys*) :changed)
              (and (accept '(:changed 2)) (reject '(:borrowed 2))))
            (every (lambda (bad)
              (let ((*soundness-initarg-slot-keys* bad))
                (and (reject nil)
                  (let ((*soundness-initarg-slot-keys* (list :changed)))
                    (accept '(:changed 3))))))
              (list #() "keys" (list 17) (cons :bad :tail)
                (let ((cycle (list :bad))) (setf (cdr cycle) cycle) cycle)))
            (progn (setf (car *soundness-initarg-slot-list*) second)
              (and (accept '(:second 4)) (reject '(:changed 4))))))
        (when key-reader (remove-method #'miricl-mop:slot-definition-initargs key-reader))
        (when slot-reader (remove-method #'miricl-mop:class-slots slot-reader)))
      (and (accept '(:first 5 :second 6)) (reject '(:borrowed 7)))))`);
  console.log('Soundness: warmed initarg checks observe custom slot metadata changes and recover after rejection.');
  check(`(progn
    (defclass soundness-initarg-redefined () ((value :initarg :old)))
    (let ((driver (compile-native '(lambda (key value)
        (slot-value (make-instance 'soundness-initarg-redefined key value) 'value)))))
      (dotimes (i 8) (funcall driver :old i))
      (defclass soundness-initarg-redefined () ((value :initarg :new)))
      (and (= (funcall driver :new 42) 42)
        (handler-case (progn (funcall driver :old 43) nil)
          (error (condition) (plusp (length (princ-to-string condition)))))
        (= (funcall driver :new 44) 44))))`);
  console.log('Soundness: warmed constructors observe redefined class initargs and recover after rejection.');
  // An implicit method keyword has the same identity as its explicit form.
  // Its EQL specializer runs after file preparation has lowered the body.
  evaluate(`(defclass soundness-keyword-timing () ())
    (defparameter *soundness-keyword-timing-object* (make-instance 'soundness-keyword-timing))
    (defparameter *soundness-keyword-timing-old* (intern "SOUNDNESS-DEFINITION-KEY" "KEYWORD"))
    (defparameter *soundness-keyword-timing-new* nil)
    (defparameter *soundness-keyword-timing-events* nil) (values)`);
  vm.mountFile('/soundness-keyword-timing.lisp', `(in-package :miricl-compiler)
    (defmethod initialize-instance :after
        ((object (eql (progn
           (push :specializer *soundness-keyword-timing-events*)
           (unintern *soundness-keyword-timing-old* "KEYWORD")
           (setq *soundness-keyword-timing-new* (intern "SOUNDNESS-DEFINITION-KEY" "KEYWORD"))
           *soundness-keyword-timing-object*)))
         &key soundness-definition-key)
      (declare (ignore object))
      (push soundness-definition-key *soundness-keyword-timing-events*)
      soundness-definition-key)`);
  evaluate(`(let ((*compile-fasl-initializers* nil))
      (compile-file "/soundness-keyword-timing.lisp" :verbose nil :block-compile nil))
    (compile-native-bundle "/soundness-keyword-timing.wasm" "/soundness-keyword-timing-native.wasm")
    (load "/soundness-keyword-timing-native.wasm") (values)`);
  check(`(let* ((object *soundness-keyword-timing-object*)
      (old *soundness-keyword-timing-old*) (new *soundness-keyword-timing-new*)
      (checker (symbol-function (compiler-primitive 10 1 "%%STANDARD-CHECK-INITARGS")))
      (method (find-method #'initialize-instance '(:after)
                (list (miricl-mop:intern-eql-specializer object)))))
    (labels ((accept () (funcall checker object (list old 42) '(initialize-instance) t nil) t)
             (reject ()
               (handler-case
                   (progn (funcall checker object (list new 43) '(initialize-instance) t nil) nil)
                 (error (condition) (plusp (length (princ-to-string condition)))))))
      (unwind-protect
        (and (not (eq old new))
          (equal *soundness-keyword-timing-events* '(:specializer))
          (progn (dotimes (i 8) (accept)) t) (reject) (accept)
          (equal *soundness-keyword-timing-events* '(:specializer))
          (= (funcall (miricl-mop:method-function method) (list object old 42) nil) 42)
          (equal *soundness-keyword-timing-events* '(42 :specializer)))
        (remove-method #'initialize-instance method)
        (unintern new "KEYWORD"))))`);
  console.log('Soundness: file/native method metadata retains the body keyword identity across specializer effects.');
  check(`(let* ((allocate (symbol-function (compiler-primitive 10 1 "%%ALLOCATE-METHOD")))
      (class (find-class 'standard-method))
      (original '(object &key safe))
      (canonical '(object &key ((:safe safe)))))
    (labels ((create (source target)
               (funcall allocate class (list :lambda-list source) target)))
      (and
        (every (lambda (bad)
          (handler-case (progn (create bad canonical) nil)
            (error (condition) (plusp (length (princ-to-string condition))))))
          (list (cons 'object :tail)
            (let ((cycle (list 'object))) (setf (cdr cycle) cycle) cycle)
            '(object &key ((:other different)))))
        (let* ((method (create original canonical))
               (keys (function-keywords method)))
          (setf (car keys) :borrowed)
          (and (equal (function-keywords method) '(:safe))
            (not (nth-value 1 (function-keywords method)))))
        (equal (function-keywords (create original canonical)) '(:safe)))))`);
  console.log('Soundness: owned method profiles reject malformed construction, recover and return independent keyword lists.');
  // A fixed standard name still runs permitted methods. Compile the caller
  // before installing and replacing a hook, and discard the constructor result.
  check(`(progn
    (defclass soundness-standard-constructor () ())
    (defparameter *soundness-standard-constructor-calls* 0)
    (let ((driver (compile-native '(lambda ()
             (declare (optimize (safety 3) (debug 0)))
             (make-instance 'soundness-standard-constructor) :done))))
      (and (eq (funcall driver) :done)
        (zerop *soundness-standard-constructor-calls*)
        (progn
          (defmethod initialize-instance :after
              ((object soundness-standard-constructor) &key)
            (incf *soundness-standard-constructor-calls*))
          (and (eq (funcall driver) :done)
            (= *soundness-standard-constructor-calls* 1)))
        (progn
          (defmethod initialize-instance :after
              ((object soundness-standard-constructor) &key)
            (incf *soundness-standard-constructor-calls* 10))
          (and (eq (funcall driver) :done)
            (= *soundness-standard-constructor-calls* 11))))))`);
  // A warmed generic must observe new applicability hooks and discriminators.
  evaluate(`(defgeneric soundness-dispatch-protocol (x))
    (defvar *soundness-dispatch-protocol-calls* 0)
    (funcall (compile-native '(lambda ()
      (defmethod soundness-dispatch-protocol ((x integer))
        (declare (optimize (space 3) (speed 1) (debug 0) (safety 1))) x)))) (values)`);
  for (const body of [
    `(declare (optimize (space 3) (speed 1) (debug 0) (safety 1)))
      (soundness-dispatch-protocol x)`,
    `(declare (type integer x)
        (optimize (space 3) (speed 1) (debug 0) (safety 1)))
      (values (soundness-dispatch-protocol x) :extra)`,
  ]) check(`(let ((driver (compile-native '(lambda (x) ${body})))
    (replacement (compile-native '(lambda (arguments)
      (declare (ignore arguments)) :replacement))))
    (dotimes (i 8) (funcall driver i))
    (and
      (let ((method (eval '(defmethod compute-applicable-methods :around
          ((generic (eql #'soundness-dispatch-protocol)) arguments)
          (incf *soundness-dispatch-protocol-calls*) (call-next-method)))))
        (unwind-protect
          (let ((*soundness-dispatch-protocol-calls* 0))
            (and (= (funcall driver 41) 41)
                 (= *soundness-dispatch-protocol-calls* 1)
                 (= (funcall driver 42) 42)
                 (= *soundness-dispatch-protocol-calls* 2)))
          (remove-method #'compute-applicable-methods method)))
      (progn
        (dotimes (i 8) (funcall driver i))
        (let* ((generic #'soundness-dispatch-protocol)
          (put (symbol-function (compiler-primitive 10 1 "%%PUT")))
          (old (miricl-mop:compute-discriminating-function generic)))
          (and (unwind-protect
              (progn (miricl-mop:set-funcallable-instance-function generic replacement)
                (eq (funcall driver 31) :replacement))
              (funcall put generic :discriminating-function old))
            (= (funcall driver 32) 32))))))`);
  console.log('Soundness: warmed generic dispatch observes applicability hooks and replacement discriminators.');
  // Typed fixed calls select primary/discard transport independently of full
  // value demand. Warming must not freeze methods or an ordinary user binding.
  evaluate(`(defgeneric soundness-typed-transport (x))
    (funcall (compile-native '(lambda ()
      (defmethod soundness-typed-transport ((x integer))
        (when (minusp x) (error "Rejected transport input ~S" x))
        (case x (0 (values)) (1 (values nil))
          (otherwise (values x :secondary))))))) (values)`);
  check(`(let ((primary (compile-native '(lambda (x)
        (declare (type integer x) (optimize (safety 3) (debug 1)))
        (list (soundness-typed-transport x) :done))))
      (full (compile-native '(lambda (x)
        (declare (type integer x) (optimize (safety 3) (debug 1)))
        (multiple-value-list (soundness-typed-transport x)))))
      (discard (compile-native '(lambda (x)
        (declare (type integer x) (optimize (safety 3) (debug 1)))
        (soundness-typed-transport x) :done)))
      (generic #'soundness-typed-transport))
    (dotimes (i 8) (funcall primary i) (funcall full i) (funcall discard i))
    (and (equal (funcall primary 0) '(nil :done))
      (equal (funcall primary 1) '(nil :done))
      (equal (funcall primary 2) '(2 :done))
      (null (funcall full 0)) (equal (funcall full 1) '(nil))
      (equal (funcall full 2) '(2 :secondary))
      (equal (multiple-value-list (funcall discard 2)) '(:done))
      (handler-case (progn (funcall primary -1) nil)
        (error (condition) (plusp (length (princ-to-string condition)))))
      (equal (funcall primary 3) '(3 :done))
      (progn
        (funcall (compile-native '(lambda ()
          (defmethod soundness-typed-transport ((x integer))
            (declare (ignore x)) (values :new :secondary)))))
        (and (equal (funcall primary 2) '(:new :done))
          (equal (funcall full 2) '(:new :secondary))
          (eq (funcall discard 2) :done)))
      (unwind-protect
        (progn
          (setf (symbol-function 'soundness-typed-transport)
            (compile-native '(lambda (x) (values x :rebound))))
          (and (equal (funcall primary 4) '(4 :done))
            (equal (funcall full 4) '(4 :rebound))
            (eq (funcall discard 4) :done)))
        (setf (symbol-function 'soundness-typed-transport) generic))
      (equal (funcall primary 5) '(:new :done))))`);
  console.log('Soundness: typed generic transports preserve value demand, recovery and live method/function replacement.');
  // Replacing a canonical property root through the image codec drops its
  // derived proof. Live property updates retain their meaning after warmup.
  evaluate(`(defgeneric soundness-metadata-shape (x))
    (defmethod soundness-metadata-shape ((x t)) x) (values)`);
  evaluate(`(defun soundness-metadata-query ()
    (funcall (symbol-function (compiler-primitive 10 1 "%%GENERIC-DISPATCH-METADATA"))
      2 #'soundness-metadata-shape nil))
    (let ((put (symbol-function (compiler-primitive 10 1 "%%PUT"))))
      (funcall put #'soundness-metadata-shape :eql-dispatch-profile (list nil))
      (dotimes (i 8) (soundness-metadata-query))
      (funcall put #'soundness-metadata-shape :soundness-extra-property :extra)
      (funcall put #'soundness-metadata-shape :eql-dispatch-profile (list :updated)))
    (values)`);
  const metadataFixture = genericMetadataFixture(vm, "#'soundness-metadata-shape");
  check("(equal (soundness-metadata-query) '(:updated))");
  try {
    metadataFixture.setRoot(null);
    check(await fs.readFile(new URL('./soundness-metadata-insertion.lisp', import.meta.url), 'utf8'));
    metadataFixture.setRoot(metadataFixture.object(
      "(list :eql-dispatch-profile nil :eql-dispatch-profile :later)"));
    check('(null (soundness-metadata-query))');
  } finally { metadataFixture.restore(); }
  check("(equal (soundness-metadata-query) '(:updated))");
  for (const malformed of ["'(:dotted . :tail)", "'(:unpaired)",
    "(let ((root (list :cycle nil))) (setf (cddr root) root) root)"]) {
    const root = metadataFixture.object(malformed);
    try {
      metadataFixture.setRoot(root);
      assert.throws(() => evaluate('(soundness-metadata-query)'),
        error => error instanceof MiriclError && error.message.length > 0);
    } finally { metadataFixture.restore(); }
    check("(equal (soundness-metadata-query) '(:updated))");
  }
  recover();
  console.log('Soundness: owned metadata observes value updates and rejects malformed replacement spines with recovery.');
  // The private native ABI accepts raw mutable eqref arrays. These standalone
  // stable WasmGC types canonicalize to that packet type across modules; the
  // fixture constructs and mutates packets without runtime layout indices.
  const section = (id, bytes) => [id, bytes.length, ...bytes];
  const body = bytes => [bytes.length + 1, 0, ...bytes];
  const packets = new WebAssembly.Instance(new WebAssembly.Module(Uint8Array.from([
    0, 97, 115, 109, 1, 0, 0, 0,
    ...section(1, [5, 0x5e, 0x6d, 1,
      0x60, 2, 0x6f, 0x6f, 1, 0x6f, 0x60, 0, 1, 0x6f,
      0x60, 3, 0x6f, 0x7f, 0x6f, 0,
      0x60, 7, ...Array(7).fill(0x6f), 1, 0x6f]),
    ...section(3, [4, 1, 2, 3, 4]),
    ...section(7, [4, 4, 109, 97, 107, 101, 0, 0,
      5, 101, 109, 112, 116, 121, 0, 1,
      3, 115, 101, 116, 0, 2, 4, 119, 105, 100, 101, 0, 3]),
    ...section(10, [4,
      ...body([0x20, 0, 0xfb, 0x1a, 0xfb, 0x17, 0x6d,
        0x20, 1, 0xfb, 0x1a, 0xfb, 0x17, 0x6d,
        0xfb, 8, 0, 2, 0xfb, 0x1b, 0x0b]),
      ...body([0x41, 0, 0xfb, 7, 0, 0xfb, 0x1b, 0x0b]),
      ...body([0x20, 0, 0xfb, 0x1a, 0xfb, 0x16, 0,
        0x20, 1, 0x20, 2, 0xfb, 0x1a, 0xfb, 0x17, 0x6d,
        0xfb, 0x0e, 0, 0x0b]),
      ...body([...Array.from({length: 7}, (_, index) =>
        [0x20, index, 0xfb, 0x1a, 0xfb, 0x17, 0x6d]).flat(),
        0xfb, 8, 0, 7, 0xfb, 0x1b, 0x0b])]),
  ]))).exports;
  const elements = [vm.javascript.makeText('packet element'), null];
  const rejectPacketOperation = operation => {
    let failure;
    assert.throws(() => {
      try {operation();}
      catch (cause) {
        assert.ok(cause instanceof WebAssembly.Exception, 'Reject through a Lisp condition, without a Wasm trap.');
        failure = vm.failure(cause);
        throw failure;
      }
    }, error => error.code > 0 && error.message.length > 0);
    recover();
    return failure.code;
  };
  const nativeMod = vm.vm['native-mod-general-inline'];
  for (const malformed of [packets.empty(), {}]) {
    rejectPacketOperation(() => nativeMod(malformed, 5));
    rejectPacketOperation(() => nativeMod(-14, malformed));
  }
  assert.equal(nativeMod(-14, 5), 1);
  // Build public arrays independently of the runtime, including physical
  // shapes that a Lisp constructor cannot produce.
  const publicVectors = new WebAssembly.Instance(new WebAssembly.Module(Uint8Array.from([
    0, 97, 115, 109, 1, 0, 0, 0,
    ...section(1, [4, 0x50, 0, 0x5e, 0x6d, 1, 0x4f, 1, 0, 0x5e, 0x6d, 1,
      0x60, 2, 0x7f, 0x6f, 1, 0x6f, 0x60, 2, 0x6f, 0x6f, 0]),
    ...section(3, [2, 2, 3]), ...section(7, [2, 4, 109, 97, 107, 101, 0, 0, 3, 115, 101, 116, 0, 1]),
    ...section(10, [2, ...body([0x20, 1, 0xfb, 0x1a, 0xfb, 0x17, 0x6d,
      0x20, 0, 0xfb, 6, 1, 0xfb, 0x1b, 0x0b]),
    ...body([0x20, 0, 0xfb, 0x1a, 0xfb, 0x16, 1, 0x41, 0,
      0x20, 1, 0xfb, 0x1a, 0xfb, 0x17, 0x6d, 0xfb, 0x0e, 1, 0x0b])]),
  ]))).exports;
  const vectorType = vm.vm['core-vector-type'].value;
  const emptyVector = publicVectors.make(1, null);
  assert.equal(vm.vm['core-object-type'](emptyVector), vectorType);
  assert.equal(vm.vm['core-vector-word'](emptyVector), 0);
  const invalidVectors = [publicVectors.make(0, null), publicVectors.make(1, 0),
    publicVectors.make(1, packets.empty()), packets.empty()];
  for (const invalid of invalidVectors)
    rejectPacketOperation(() => vm.vm['native-vector-length-inline'](invalid));
  for (const [name, yes, no] of [
    ['native-eq-test', 1, 0],
    ['native-js-eq-test', 1, 0],
    ['native-eq-inline', vm.javascript.true, null],
    ['native-eql-test', 1, 0],
    ['native-eql-inline', vm.javascript.true, null],
  ]) {
    const compare = vm.vm[name];
    for (const invalid of [...invalidVectors, {}]) {
      rejectPacketOperation(() => compare(invalid, emptyVector));
      rejectPacketOperation(() => compare(emptyVector, invalid));
      rejectPacketOperation(() => compare(invalid, invalid));
    }
    for (const invalid of [packets.empty(), {}]) {
      rejectPacketOperation(() => compare(1, invalid));
      rejectPacketOperation(() => compare(invalid, 1));
    }
    assert.equal(compare(emptyVector, emptyVector), yes);
    assert.equal(compare(emptyVector, null), no);
  }
  // Only a pair of different wrappers reaches JavaScript strict equality.
  // A Lisp alias of a NaN wrapper is still identical to itself.
  {
    const same = vm.vm['native-js-eq-test'], wrap = vm.vm['javascript-wrap'];
    const nan = wrap(NaN), value = {};
    assert.equal(same(nan, nan), 1);
    assert.equal(same(nan, wrap(NaN)), 0);
    assert.equal(same(wrap(0), wrap(-0)), 1);
    assert.equal(same(wrap(value), wrap(value)), 1);
    assert.equal(same(wrap(value), wrap({})), 0);
    assert.equal(same(wrap(1), 1), 0);
    assert.equal(same(vm.javascript.null, wrap(null)), 0);
    assert.equal(same(wrap(undefined), vm.javascript.undefined), 0);
  }
  check(await fs.readFile(new URL('./soundness-js-equality.lisp', import.meta.url), 'utf8'));
  rejectPacketOperation(() => vm.vm[`core-read:${vectorType}`](emptyVector, 0));
  rejectPacketOperation(() => vm.vm[`core-set:${vectorType}`](emptyVector, 0, elements[0]));
  assert.equal(vm.vm['core-vector-word'](emptyVector), 0);
  // Exercise the native access boundary directly. A foreign array of the
  // canonical public type can still contain an invalid trailer or element.
  for (const [read, write, dynamicIndex, wideIndex] of [
    [vm.vm['native-vector-ref'], vm.vm['native-vector-set'], true],
    [vm.vm['native-vector-ref-constant'], vm.vm['native-vector-set-constant'], false],
    [vm.vm['native-svref'], (v, i, x) => vm.vm['native-set-svref'](x, v, i), true],
    [(v, i) => vm.vm['native-vector-ref64'](v, BigInt(i)),
      (v, i, x) => vm.vm['native-vector-set64'](v, BigInt(i), x), false, true],
    [(v, i) => vm.vm['native-svref64'](v, BigInt(i)),
      (v, i, x) => vm.vm['native-set-svref64'](x, v, BigInt(i)), false, true],
  ]) {
    const vector = publicVectors.make(2, null);
    const privateArray = packets.empty();
    for (const invalid of invalidVectors) {
      rejectPacketOperation(() => read(invalid, 0));
      rejectPacketOperation(() => write(invalid, 0, elements[0]));
    }
    // Both signs can have a valid low word. Check the original i64 extent.
    for (const outside of (wideIndex ? [-1, 1, -(1n << 63n), 1n << 32n, (1n << 63n) - 1n] : [-1, 1])) {
      rejectPacketOperation(() => read(vector, outside));
      rejectPacketOperation(() => write(vector, outside, elements[0]));
    }
    if (dynamicIndex) {
      const boxedZero = vm.vm['native-int64'](0n);
      assert.equal(read(vector, boxedZero), null);
      assert.equal(write(vector, boxedZero, null), null);
      for (const invalid of [privateArray, {}, vm.javascript.makeInteger(1n << 64n)]) {
        rejectPacketOperation(() => read(vector, invalid));
        rejectPacketOperation(() => write(vector, invalid, elements[0]));
      }
    }
    rejectPacketOperation(() => write(vector, 0, privateArray));
    assert.equal(read(vector, 0), null);
    publicVectors.set(vector, privateArray);
    rejectPacketOperation(() => read(vector, 0));
    assert.equal(write(vector, 0, elements[0]), elements[0]);
    assert.equal(read(vector, 0), elements[0]);
    assert.equal(vm.vm['core-vector-word'](vector), 0);
  }
  check(`(let ((read-slot (compile-native '(lambda (v i) (declare (type simple-vector v) (type fixnum i))
                                           (svref v i))))
               (write-slot (compile-native '(lambda (v i x) (declare (type simple-vector v) (type fixnum i))
                                            (setf (svref v i) x)))))
           (every (lambda (v)
                    (let ((n (length v)))
                      (and (handler-case (progn (funcall read-slot v n) nil) (error () t))
                           (handler-case (progn (funcall write-slot v n :bad) nil) (error () t))
                           (or (zerop n) (and (eq (funcall write-slot v 0 :ok) :ok)
                                             (eq (funcall read-slot v 0) :ok))))))
                  (list (vector) (vector nil))))`);
  const workLimit = vm.vm['native-work-limit'];
  const workComplete = vm.vm['native-work-complete'];
  const loopBoundary = vm.vm['native-loop-boundary'];
  for (const invalid of [0, -1, 0x7fffffff]) {
    rejectPacketOperation(() => workLimit(invalid));
    rejectPacketOperation(() => workComplete(invalid));
    rejectPacketOperation(() => loopBoundary(invalid));
  }
  assert.equal(workLimit(1), 1);
  workComplete(1);
  loopBoundary(1);
  console.log('Soundness: scheduler work imports reject invalid counts and recover.');
  const rejectArgument = (arguments_, index) =>
    rejectPacketOperation(() => vm.vm['native-argument'](arguments_, index));
  for (const [arguments_, expected] of [[packets.make(...elements), elements],
    [packets.empty(), []], [vm.vm['native-list2'](...elements), elements]]) {
    expected.forEach((value, index) => assert.equal(vm.vm['native-argument'](arguments_, index), value));
    for (const index of [expected.length, 0x7fffffff])
      assert.equal(vm.vm['native-argument'](arguments_, index), null, 'Absent arguments return NIL.');
    for (const index of [-1, -0x80000000]) rejectArgument(arguments_, index);
  }
  rejectArgument(vm.vm['native-cons'](elements[0], elements[0]), 1);
  const owned = vm.vm['native-arguments'](elements.length);
  rejectArgument(owned, 0); // Incomplete construction must not expose a private sentinel.
  for (const [index, element] of elements.entries())
    assert.equal(vm.vm['native-argument-set'](owned, index, element), owned);
  assert.ok(vm.vm['native-argument-present'](owned, 1), 'Present NIL differs from an absent argument.');
  assert.equal(vm.vm['native-argument-present'](owned, elements.length), null);
  assert.equal(vm.vm['native-argument'](owned, 1), null);
  const foreign = {invalidPacket: true};
  for (const operation of [
    () => vm.vm['native-arguments'](-1),
    () => vm.vm['native-argument-set'](owned, -1, null),
    () => vm.vm['native-argument-set'](owned, elements.length, null),
    () => vm.vm['native-argument-set'](owned, 1, elements[0]),
    () => vm.vm['native-argument-set'](vm.vm['native-arguments'](1), 0, foreign),
    () => vm.vm['native-argument-set'](foreign, 0, null),
    () => vm.vm['native-argument'](foreign, 0),
    () => vm.vm['native-argument-present'](owned, -1),
    () => vm.vm['native-argument-present'](foreign, 0),
    () => vm.vm['native-check-arguments'](owned, -1, -1),
    () => vm.vm['native-check-arguments'](owned, elements.length, 0),
  ]) {
    rejectPacketOperation(operation);
    assert.equal(vm.vm['native-argument'](owned, 0), elements[0]);
    vm.vm['native-check-arguments'](owned, elements.length, elements.length);
  }
  const fillArguments = vm.vm['native-argument-fill4'];
  const group = [elements[0], null, elements[0], null];
  const prefixArguments = vm.vm['native-args-prefix'];
  const prefix = [...group, elements[0]];
  const padding = [null, null, null];
  for (const invalid of [foreign, packets.empty()]) {
    rejectPacketOperation(() => prefixArguments(prefix.length, ...prefix.with(-1, invalid), ...padding));
  }
  rejectPacketOperation(() => prefixArguments(-1, ...prefix, ...padding));
  const widePacket = prefixArguments(prefix.length + group.length, ...prefix, ...padding);
  rejectArgument(widePacket, prefix.length);
  fillArguments(widePacket, prefix.length, ...group);
  [...prefix, ...group].forEach((value, i) => assert.equal(vm.vm['native-argument'](widePacket, i), value));
  const batch = vm.vm['native-arguments'](1 + group.length);
  vm.vm['native-argument-set'](batch, 0, null);
  rejectPacketOperation(() => fillArguments(batch, 2, ...group));
  assert.equal(fillArguments(batch, 1, ...group), batch);
  group.forEach((value, index) => assert.equal(vm.vm['native-argument'](batch, 1 + index), value));

  // An occupied final slot rejects the whole group, including earlier empty slots.
  const partial = vm.vm['native-arguments'](group.length);
  const last = group.length - 1;
  vm.vm['native-argument-set'](partial, last, elements[0]);
  rejectPacketOperation(() => fillArguments(partial, 0, ...group));
  group.slice(0, last).forEach((value, index) => {
    vm.vm['native-argument-set'](partial, index, value);
    assert.equal(vm.vm['native-argument'](partial, index), value);
  });
  assert.equal(vm.vm['native-argument'](partial, last), elements[0]);
  console.log('Soundness: raw native packets preserve elements and reject invalid reads with recovery.');
  await checkCountedResults(process.argv[2] ?? 'miricl.wasm');

  // Canonical calls and shared list paths are public native boundaries too.
  // Invalid identities, foreign objects and unchecked path codes must signal
  // useful Lisp conditions while leaving subsequent compilation usable.
  const canonicalCode = name => {
    const code = Number(evaluate(`(native-canonical-builtin-code '${name})`).trim());
    assert.ok(Number.isInteger(code) && code > 0, `${name} has a canonical standard identity.`);
    return code;
  };
  const identityCode = canonicalCode('identity');
  const pair = vm.vm['native-cons'](elements[0], null);
  assert.equal(vm.vm['native-list-path'](pair, 2), elements[0]);
  assert.equal(vm.vm['native-standard-call1'](identityCode, pair), pair);
  assert.equal(vm.vm['native-set-list-path'](null, pair, 2), null);
  assert.equal(vm.vm['native-list-path'](pair, 2), null);
  for (const operation of [
    () => vm.vm['native-standard-function-reference'](foreign),
    () => vm.vm['native-standard-call0'](0),
    () => vm.vm['native-standard-call1'](-0x80000000, null),
    () => vm.vm['native-standard-call1'](identityCode, foreign),
    () => vm.vm['native-standard-call2'](identityCode, null, foreign),
    () => vm.vm['native-standard-call3'](identityCode, null, null, foreign),
    () => vm.vm['native-standard-call4'](identityCode, null, null, null, foreign),
    () => vm.vm['native-list-path'](foreign, 2),
    () => vm.vm['native-list-path'](pair, 0),
    () => vm.vm['native-list-path'](pair, 1),
    () => vm.vm['native-list-path'](pair, -0x80000000),
    () => vm.vm['native-set-list-path'](foreign, pair, 2),
    () => vm.vm['native-set-list-path'](null, null, 2),
  ]) rejectPacketOperation(operation);
  {
    // A malformed intermediate or replacement must leave every alias intact.
    const read = vm.vm['native-list-path'], write = vm.vm['native-set-list-path'];
    const packet = packets.empty(), malformed = vm.vm['native-cons'](packet, null);
    rejectPacketOperation(() => read(malformed, 4));
    rejectPacketOperation(() => write(null, malformed, 4));
    rejectPacketOperation(() => write(null, malformed, 8));
    const tail = vm.vm['native-cons'](elements[0], null), root = vm.vm['native-cons'](null, tail);
    write(root, tail, 3);
    const path = 0x5fffffff; // 29 CDRs around the cycle, then CAR.
    rejectPacketOperation(() => write(packet, root, path));
    assert.equal(read(root, path), elements[0]);
    assert.equal(write(pair, root, path), pair);
    assert.equal(read(tail, 2), pair);
    assert.equal(read(root, 2), null);
  }
  const integerOne = vm.vm['native-int64'](1n);
  for (const name of ['1+', '1-', 'fboundp', 'boundp', 'special-operator-p']) {
    const code = canonicalCode(name);
    for (const invalid of [foreign, packets.empty()])
      rejectPacketOperation(() => vm.vm['native-standard-call1'](code, invalid));
  }
  for (const name of ['+', '-', '*', '/']) {
    const code = canonicalCode(name);
    for (const invalid of [foreign, packets.empty()]) {
      rejectPacketOperation(() => vm.vm['native-standard-call2'](code, invalid, integerOne));
      rejectPacketOperation(() => vm.vm['native-standard-call2'](code, integerOne, invalid));
    }
  }
  // A canonical cons can carry a private GC array in either bytespec slot.
  const callStandard2 = vm.vm['native-standard-call2'];
  const byteSize = vm.vm['native-int64'](3n), byteInput = vm.vm['native-int64'](14n);
  const byteSpec = callStandard2(canonicalCode('byte'), byteSize, integerOne);
  const ldbCode = canonicalCode('ldb'), dpbCode = canonicalCode('dpb');
  const callStandard3 = vm.vm['native-standard-call3'], privateArray = packets.empty();
  for (const [size, position] of [[privateArray, integerOne], [byteSize, privateArray]]) {
    const malformed = vm.vm['native-cons'](size, position);
    rejectPacketOperation(() => callStandard2(ldbCode, malformed, byteInput));
    assert.equal(vm.javascript.integer(callStandard2(ldbCode, byteSpec, byteInput)), 7n);
    rejectPacketOperation(() => callStandard3(dpbCode, integerOne, malformed, byteInput));
    assert.equal(vm.javascript.integer(callStandard3(dpbCode, integerOne, byteSpec, byteInput)), 2n);
  }
  const wordField = vm.vm['native-word-field'];
  const literalByte = vm.vm['native-byte-literals'];
  for (const invalid of [-1, 0x40000000]) {
    rejectPacketOperation(() => literalByte(invalid, 0));
    rejectPacketOperation(() => literalByte(0, invalid));
  }
  rejectPacketOperation(() => wordField(identityCode, byteSpec, byteInput));
  for (const invalid of [privateArray, foreign]) {
    rejectPacketOperation(() => wordField(ldbCode, invalid, byteInput));
    rejectPacketOperation(() => wordField(ldbCode, byteSpec, invalid));
  }
  assert.equal(vm.javascript.integer(wordField(ldbCode, literalByte(3, 1), byteInput)), 7n);
  const byteWidth64 = vm.javascript.makeInteger(64n), byteOrigin = vm.javascript.makeInteger(0n);
  const byteSpec64 = callStandard2(canonicalCode('byte'), byteWidth64, byteOrigin);
  const signedMax = (1n << 63n) - 1n, unsignedMax = (1n << 64n) - 1n;
  for (const [input, expected] of [[signedMax, signedMax], [-1n, unsignedMax],
    [(1n << 64n) + (1n << 63n), 1n << 63n]]) {
    const source = vm.javascript.makeInteger(input);
    assert.equal(vm.javascript.integer(callStandard2(ldbCode, byteSpec64, source)), expected);
  }
  for (const [size, position] of [[privateArray, byteOrigin], [byteWidth64, privateArray]]) {
    rejectPacketOperation(() => callStandard2(ldbCode, vm.vm['native-cons'](size, position), byteInput));
    assert.equal(vm.javascript.integer(callStandard2(ldbCode, byteSpec64, byteInput)), 14n);
  }
  console.log('Soundness: canonical standard calls and list paths reject malformed ingress with recovery.');

  // Capture a Lisp function through the adapter's ordinary callback bridge,
  // then exercise the checked native boundary directly with foreign storage.
  const packetFunction = expression => lispFunction(vm, expression);
  {
    const worker = packetFunction(await fs.readFile(new URL('./soundness-reference-vector.lisp', import.meta.url), 'utf8'));
    const run = (a, b) => vm.vm['native-call3'](worker, a, b, 4);
    const source = publicVectors.make(5, null), target = publicVectors.make(5, null);
    const set = vm.vm[`core-set:${vectorType}`];
    const slots = a => [0, 1, 2, 3].map(i => vm.vm['native-svref'](a, i));
    // A malformed later read must leave exactly the preceding stores visible.
    set(source, 0, emptyVector);
    set(source, 1, 9);
    set(source, 2, packets.empty());
    rejectPacketOperation(() => run(source, target));
    assert.deepEqual(slots(target), [null, null, 9, emptyVector]);
    // Aliased stores feed later reads, even when traversal directions differ.
    set(source, 2, 3);
    assert.equal(run(source, source), source);
    assert.deepEqual(slots(source), [emptyVector, 9, 9, emptyVector]);
  }
  // The arithmetic callback ingress sees externrefs even when invoked by
  // a sealed mapper. A valid list can still contain a private GC array.
  const step = packetFunction("#'1+");
  const add = packetFunction("#'+");
  const mapAdd = packetFunction("(lambda (a b) (mapcar #'+ a b))");
  const singleton = vm.vm['native-cons'](1, null);
  const malformedSingleton = vm.vm['native-cons'](privateArray, null);
  const call1 = vm.vm['native-call1'], call2 = vm.vm['native-call2'];
  for (const invalid of [foreign, privateArray]) {
    rejectPacketOperation(() => call1(invalid, 1));
    rejectPacketOperation(() => call1(step, invalid));
    rejectPacketOperation(() => call2(invalid, 1, 2));
    rejectPacketOperation(() => call2(add, invalid, 2));
    rejectPacketOperation(() => call2(add, 1, invalid));
    assert.equal(vm.javascript.integer(call1(step, 1)), 2n);
    assert.equal(vm.javascript.integer(call2(add, 1, 2)), 3n);
  }
  rejectPacketOperation(() => call2(mapAdd, malformedSingleton, singleton));
  rejectPacketOperation(() => call2(mapAdd, singleton, malformedSingleton));
  // Both source spines must be checked even when the other input is empty.
  const privateTail = vm.vm['native-cons'](integerOne, privateArray);
  rejectPacketOperation(() => call2(mapAdd, privateTail, null));
  rejectPacketOperation(() => call2(mapAdd, null, privateTail));
  const mappedSum = call2(mapAdd, singleton, singleton);
  assert.equal(vm.javascript.integer(call1(packetFunction("#'car"), mappedSum)), 2n);
  // Cursor state is private. Reject other GC values and recheck the selected
  // element even when it came through an ordinary Lisp cons.
  {
    const open = vm.vm['native-walk-open'], next = vm.vm['native-walk-next'];
    const item = vm.vm['native-walk-item'], push = vm.vm['native-walk-push'];
    for (const invalid of [foreign, privateArray]) {
      rejectPacketOperation(() => open(invalid, 2, null));
      rejectPacketOperation(() => open(singleton, 0, invalid));
      rejectPacketOperation(() => next(invalid));
    }
    rejectPacketOperation(() => open(privateTail, 0, open(null, 0, null)));
    rejectPacketOperation(() => {
      const bad = open(malformedSingleton, 0, null);
      next(bad);
      item(bad, 0);
    });
    const cursor = open(singleton, 0, null);
    assert.notEqual(next(cursor), null);
    rejectPacketOperation(() => item(cursor, 1));
    rejectPacketOperation(() => push(cursor, privateArray));
    const result = push(cursor, item(cursor, 0));
    assert.equal(vm.javascript.integer(vm.javascript.link(0, result)), 1n);
    assert.equal(next(cursor), null);
  }
  // Checked writers reject private values in either operand before they
  // can corrupt a caller-owned cons reached through an alias.
  for (const [name, field, other] of [['rplaca', 2, 3], ['rplacd', 3, 2]]) {
    const code = canonicalCode(name);
    const callable = packetFunction(`#'${name}`);
    const read = vm.vm['native-list-path'];
    const cell = vm.vm['native-cons'](elements[0], integerOne);
    const old = read(cell, field), unchanged = read(cell, other);
    for (const call of [
      (target, value) => callStandard2(code, target, value),
      (target, value) => vm.vm['native-call2'](callable, target, value),
    ]) {
      for (const invalid of [privateArray, foreign]) {
        rejectPacketOperation(() => call(invalid, cell));
        rejectPacketOperation(() => call(cell, invalid));
        assert.equal(read(cell, field), old);
        assert.equal(read(cell, other), unchanged);
      }
      assert.equal(call(cell, cell), cell);
      assert.equal(read(cell, field), cell);
      assert.equal(read(cell, other), unchanged);
      assert.equal(call(cell, old), cell);
    }
  }
  await vm.mountFile('/soundness-reference-calls.lisp',
    await fs.readFile(new URL('./soundness-reference-calls.lisp', import.meta.url), 'utf8'));
  check('(load "/soundness-reference-calls.lisp")');
  // Installing the same callee as REF-LIVE-PROVIDER can give it that debugger name.
  assert.throws(() => evaluate('(cl-user::ref-framed-match :bad nil)'), error =>
    /\b(?:LAMBDA|REF-FRAMED-CAR|REF-LIVE-PROVIDER)\b[^\n]*\n[\s\S]*\bREF-FRAMED-MATCH\b/.test(error.backtrace ?? ''));
  check('(cl-user::ref-framed-match nil nil)');
  assert.throws(() => evaluate('(error "reference frame cleanup")'), error =>
    typeof error.backtrace === 'string' && !/\bREF-FRAMED-MATCH\b/.test(error.backtrace));
  const forward = packetFunction("(cdr (assoc 'cl-user::ref-forward cl-user::*soundness-reference-entries*))");
  const forwardDirect = vm.vm['native-file-entry'](forward, 3);
  assert.equal(typeof forwardDirect, 'function', 'REF-FORWARD has an attached three-argument worker.');
  for (const invalid of [privateArray, foreign]) {
    // Exercise the attached ordinary worker directly, including both of
    // the positions omitted from the private callee's parameter list.
    for (let index = 0; index < 3; index++) {
      const args = [null, elements[0], null];
      args[index] = invalid;
      rejectPacketOperation(() => forwardDirect(forward, ...args, null));
      assert.equal(forwardDirect(forward, null, elements[0], null, null), elements[0]);
    }
  }
  // The fixed bitwise paths must reject malformed values in every raw slot.
  const logeqv = packetFunction("#'logeqv"), logeqvCode = canonicalCode('logeqv');
  const checkedAnd = vm.vm['native-logand-general-inline'];
  for (const invalid of [foreign, privateArray]) {
    rejectPacketOperation(() => checkedAnd(invalid, integerOne));
    rejectPacketOperation(() => checkedAnd(integerOne, invalid));
    assert.equal(vm.javascript.integer(checkedAnd(integerOne, vm.javascript.makeInteger(-3n))), 1n);
  }
  const scalarBitInputs = [vm.vm['native-int64'](-(1n << 63n)),
    vm.vm['native-int64']((1n << 63n) - 1n), integerOne];
  for (const [arity, expected] of [[2, 0n], [3, -2n]]) {
    const inputs = scalarBitInputs.slice(0, arity);
    for (const [entry, callee] of [[`native-call${arity}`, logeqv],
      [`native-standard-call${arity}`, logeqvCode]]) {
      const call = vm.vm[entry];
      for (let index = 0; index < inputs.length; index++) {
        for (const invalid of [foreign, privateArray]) {
          const malformed = inputs.map((value, slot) => slot === index ? invalid : value);
          rejectPacketOperation(() => call(callee, ...malformed));
        }
      }
      assert.equal(vm.javascript.integer(call(callee, ...inputs)), expected);
    }
  }
  // Fixed array adapters use live dimensions and retain checked storage access.
  const rank1Read = packetFunction("#'aref");
  const rank1ReadRaw = vm.vm['native-aref-int64'];
  const rank1ReadI32 = vm.vm['native-aref-i31-index'];
  const rank1Write = packetFunction("(fdefinition '(setf aref))");
  const rank1Svref = packetFunction("#'svref");
  const rank1Svset = packetFunction("(fdefinition '(setf svref))");
  const rank1Eql = packetFunction("#'eql");
  const rank1Value = source => vm.vm['native-call0'](packetFunction(`(lambda () ${source})`));
  const rank1Index = rank1Value('1');
  const rank1BoxedIndex = vm.vm['native-int64'](1n);
  const rank1Equal = (actual, expected) => assert.notEqual(vm.vm['native-call2'](rank1Eql, actual, expected), null);
  const scalarRead = vm.vm['native-aref-checked'];
  const scalarWrite = vm.vm['native-set-aref-checked'];
  const scalarArray = rank1Value("(vector nil :original)");
  const scalarOriginal = rank1Value(':original');
  const scalarAlternate = packetFunction("(lambda (x a i) (declare (ignore a i)) x)");
  assert.equal(scalarWrite(scalarAlternate, null, scalarArray, rank1Index), null);
  assert.equal(scalarRead(scalarArray, rank1Index), scalarOriginal);
  for (const invalid of [foreign, privateArray]) {
    for (const reject of [
      () => scalarRead(invalid, rank1Index),
      () => scalarRead(scalarArray, invalid),
      () => scalarWrite(rank1Write, invalid, scalarArray, rank1Index),
      () => scalarWrite(rank1Write, null, invalid, rank1Index),
      () => scalarWrite(rank1Write, null, scalarArray, invalid),
      () => scalarWrite(invalid, null, scalarArray, rank1Index),
    ]) {
      rejectPacketOperation(reject);
      assert.equal(scalarRead(scalarArray, rank1Index), scalarOriginal);
    }
  }
  const adjustableBitSource = "(make-array 3 :element-type 'bit :adjustable t :fill-pointer 0 :initial-contents '(0 1 0))";
  const rank1Fixtures = [
    ["(make-array 3 :element-type 'fixnum :adjustable t :fill-pointer 0 :initial-contents '(0 -9223372036854775808 2))", '-9223372036854775808', '9223372036854775807'],
    ["(make-array 3 :element-type 'double-float :adjustable t :fill-pointer 0 :initial-contents '(0d0 -0d0 2d0))", '-0d0', '1.25d0'],
    ["(make-array 3 :adjustable t :fill-pointer 0 :initial-contents '(a b c))", "'b", "'(new value)"],
    ["(make-array 3 :element-type 'character :adjustable t :fill-pointer 0 :initial-contents \"abc\")", '#\\b', '#\\z'],
    [adjustableBitSource, '1', '0'],
    ['(copy-seq "abc")', '#\\b', '#\\z'],
    ["(make-string 3 :initial-element (code-char 955))", '(code-char 955)', '(code-char 956)'],
    ['(copy-seq #*010)', '1', '0'],
  ];
  let rank1Numeric;
  for (const [source, expectedSource, replacementSource] of rank1Fixtures) {
    const array = rank1Value(source), expected = rank1Value(expectedSource), replacement = rank1Value(replacementSource);
    rank1Equal(vm.vm['native-call2'](rank1Read, array, rank1Index), expected);
    rank1Equal(vm.vm['native-call2'](rank1Read, array, rank1BoxedIndex), expected);
    rank1Equal(rank1ReadRaw(array, 1n), expected);
    rank1Equal(rank1ReadI32(array, 1), expected);
    assert.equal(vm.vm['native-call3'](rank1Write, replacement, array, rank1Index), replacement);
    rank1Equal(vm.vm['native-call2'](rank1Read, array, rank1BoxedIndex), replacement);
    if (!rank1Numeric) rank1Numeric = array;
  }
  evaluate(`(defparameter *soundness-rank1-base*
    (make-array 4 :element-type 'fixnum :adjustable t :initial-contents '(10 11 12 13)))
    (defparameter *soundness-rank1-view*
      (make-array 2 :element-type 'fixnum :displaced-to *soundness-rank1-base* :displaced-index-offset 1))
    (values)`);
  const rank1Base = rank1Value('*soundness-rank1-base*'), rank1View = rank1Value('*soundness-rank1-view*');
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1View, rank1Index), rank1Value('12'));
  rank1Equal(rank1ReadRaw(rank1View, 1n), rank1Value('12'));
  rank1Equal(rank1ReadI32(rank1View, 1), rank1Value('12'));
  evaluate("(adjust-array *soundness-rank1-base* 6 :initial-contents '(100 101 102 103 104 105)) (values)");
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1View, rank1Index), rank1Value('102'));
  rank1Equal(rank1ReadRaw(rank1View, 1n), rank1Value('102'));
  rank1Equal(rank1ReadI32(rank1View, 1), rank1Value('102'));
  const rank1MatrixView = rank1Value("(let ((base (make-array '(2 2) :element-type 'fixnum :initial-contents '((1 2) (3 4))))) (make-array 4 :element-type 'fixnum :displaced-to base))");
  rank1Equal(rank1ReadRaw(rank1MatrixView, 2n), rank1Value('3'));
  const rank1ObjectMatrixView = rank1Value("(let ((base (make-array '(2 2) :initial-contents '((a b) (c d))))) (make-array 2 :displaced-to base :displaced-index-offset 1))");
  rank1Equal(rank1ReadRaw(rank1ObjectMatrixView, 1n), rank1Value("'c"));
  rank1Equal(rank1ReadI32(rank1ObjectMatrixView, 1), rank1Value("'c"));
  const rank1New = rank1Value('9007199254740993');
  assert.equal(vm.vm['native-call3'](rank1Write, rank1New, rank1View, rank1Index), rank1New);
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1Base, rank1Value('2')), rank1New);
  const rank1Empty = rank1Value("(make-array 0 :element-type 'fixnum)");
  const rank1Matrix = rank1Value("(make-array '(1 1) :element-type 'fixnum :initial-element 7)");
  for (const [array, index] of [
    [rank1Numeric, rank1Value('-1')], [rank1Numeric, rank1Value('3')],
    [rank1Numeric, rank1Value('1208925819614629174706176')], [rank1Numeric, rank1Value('1d0')],
    [rank1Empty, rank1Value('0')], [rank1Matrix, rank1Value('0')],
  ]) {
    rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, array, index));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, rank1New, array, index));
  }
  for (const value of [rank1Value('9223372036854775808'), rank1Value('1/2')])
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, value, rank1Numeric, rank1Index));
  for (const index of [-1n, 3n, 4294967297n, -(1n << 63n), (1n << 63n) - 1n])
    rejectPacketOperation(() => rank1ReadRaw(rank1Numeric, index));
  rejectPacketOperation(() => rank1ReadRaw(rank1Empty, 0n));
  rejectPacketOperation(() => rank1ReadRaw(rank1Matrix, 0n));
  for (const index of [-0x80000000, -1, 3, 0x40000000, 0x7fffffff])
    rejectPacketOperation(() => rank1ReadI32(rank1Numeric, index));
  rejectPacketOperation(() => rank1ReadI32(rank1Empty, 0));
  rejectPacketOperation(() => rank1ReadI32(rank1Matrix, 0));
  // Construct malformed flat storage through this image's actual core layout.
  // Immutable fields go to CORE-NEW; mutable fields go to CORE-SET.
  const rank1Clone = (object, change) => {
    const type = vm.vm['core-object-type'](object);
    const reader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
    assert.ok(reader, 'The fixture has a physical struct reader.');
    const signature = reader.split(':')[2], fields = vm.vm[reader](object);
    change(fields);
    const mutable = index => signature[index] === signature[index].toUpperCase();
    const copy = vm.vm[`core-new:${type}`](...fields.filter((_, i) => !mutable(i)));
    vm.vm[`core-set:${type}`](copy, ...fields.filter((_, i) => mutable(i)));
    return copy;
  };
  const rank1FlatString = rank1Value('(copy-seq "abc")'), rank1FlatBits = rank1Value('(copy-seq #*010)');
  const packedType = vm.vm['core-object-type'](rank1FlatString);
  const packedReader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${packedType}:`));
  const packedBlocks = array => vm.vm[packedReader](array)[3];
  const emptyBlocks = packedBlocks(rank1Value('(make-string 0)'));
  const rank1BrokenString = rank1Clone(rank1FlatString, fields => {fields[3] = emptyBlocks;});
  const rank1ShortBits = rank1Clone(rank1FlatBits, fields => {fields[1] = 129;});
  const rank1BrokenBits = rank1Clone(rank1FlatBits, fields => {fields[3] = emptyBlocks;});
  for (const [array, index, value] of [
    [rank1BrokenString, rank1Index, rank1Value('#\\z')],
    [rank1BrokenString, rank1Value('-1'), rank1Value('#\\z')],
    [rank1ShortBits, rank1Value('128'), rank1Value('1')],
    [rank1BrokenBits, rank1Index, rank1Value('1')],
    [rank1Value('""'), rank1Value('0'), rank1Value('#\\a')],
    [rank1Value('#*'), rank1Value('0'), rank1Value('1')],
  ]) {
    rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, array, index));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, value, array, index));
  }
  for (const [array, invalidValue, expected] of [
    [rank1FlatString, rank1Value('1'), rank1Value('#\\b')],
    [rank1FlatBits, rank1Value('2'), rank1Value('1')],
  ]) {
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, invalidValue, array, rank1Index));
    rank1Equal(vm.vm['native-call2'](rank1Read, array, rank1Index), expected);
    rejectPacketOperation(() => vm.vm['native-call2'](rank1Svref, array, rank1Index));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Svset, invalidValue, array, rank1Index));
    for (const index of [rank1Value('-1'), rank1Value('3'), vm.vm['native-int64'](4294967297n), rank1Value('1d0')]) {
      rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, array, index));
      rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, expected, array, index));
    }
  }
  rejectPacketOperation(() => vm.vm['native-call2'](rank1Svref, rank1Numeric, rank1Index));
  rejectPacketOperation(() => vm.vm['native-call3'](rank1Svset, rank1New, rank1Numeric, rank1Index));
  const rank1Type = vm.vm['core-object-type'](rank1Numeric);
  const rank1Reader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${rank1Type}:`));
  const rank1Private = packedBlocks(rank1FlatBits);
  {
    const write = vm.vm['native-row-major-set-inline'];
    const read = vm.vm['native-row-major-ref-inline'];
    const sbit = vm.vm['native-sbit-ref-inline'];
    for (const access of [sbit, read, (array, index) => write(0, array, index)]) {
      for (const invalid of [foreign, rank1Private]) {
        rejectPacketOperation(() => access(invalid, rank1Index));
        rejectPacketOperation(() => access(rank1FlatBits, invalid));
      }
      rejectPacketOperation(() => access(rank1BrokenBits, rank1Index));
    }
    for (const invalid of [foreign, rank1Private]) {
      rejectPacketOperation(() => write(invalid, rank1FlatBits, rank1Index));
    }
    assert.equal(vm.javascript.integer(sbit(rank1FlatBits, rank1Index)), 1n);
    assert.equal(vm.javascript.integer(write(0, rank1FlatBits, rank1Index)), 0n);
    assert.equal(vm.javascript.integer(read(rank1FlatBits, rank1Index)), 0n);
    assert.equal(vm.javascript.integer(write(1, rank1FlatBits, rank1Index)), 1n);
    assert.equal(vm.javascript.integer(sbit(rank1FlatBits, rank1Index)), 1n);
  }
  {
    const map = vm.vm['native-packed-map4'];
    const type = rank1Value("'(vector (unsigned-byte 8))");
    const xor = packetFunction("#'logxor");
    const left = rank1Value("(make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(17 43))");
    const right = rank1Value("(make-array 1 :element-type '(unsigned-byte 8) :initial-element 7)");
    const args = [type, xor, left, right];
    for (const bad of [foreign, rank1Private]) {
      for (let i = 0; i < args.length; i++) {
        const malformed = [...args];
        malformed[i] = bad;
        rejectPacketOperation(() => map(...malformed));
      }
    }
    const truncated = rank1Clone(left, fields => {fields[3] = emptyBlocks;});
    rejectPacketOperation(() => map(type, xor, truncated, right));
    rejectPacketOperation(() => map(type, xor, left, truncated));
    rejectPacketOperation(() => map(rank1Value("'(vector (unsigned-byte 8) 2)"), xor, left, right));
    const result = map(...args);
    assert.notEqual(result, left);
    assert.notEqual(result, right);
    rank1Equal(rank1ReadRaw(result, 0n), rank1Value('22'));
    rank1Equal(vm.vm['native-call1'](packetFunction("#'length"), result), rank1Value('1'));
    const alternate = packetFunction('(lambda (x y) (values (+ x y) :extra))');
    rank1Equal(rank1ReadRaw(map(type, alternate, left, right), 0n), rank1Value('24'));
  }
  const rank1BackingSlot = vm.vm[rank1Reader](rank1View).indexOf(rank1Base);
  assert.notEqual(rank1BackingSlot, -1, 'The displaced view stores its immediate target.');
  checkFixedRankLayouts(vm, rank1Value, rank1Clone, rank1BackingSlot, rejectPacketOperation);
  const rawHashGet = vm.vm['native-gethash-inline'];
  const rawHashPrimary = vm.vm['native-gethash-primary-inline'];
  const rawHashSet = vm.vm['native-puthash-inline'];
  const weakHashBridge = vm.vm['weak-hash-bridge'];
  const hashTable = rank1Value('(make-hash-table)');
  const weakHashTable = rank1Value("(js:make-weak-hash-table :test 'eq :weakness :key)");
  const hashKey = rank1Value('10');
  const hashValue = rank1Value('20');
  rawHashSet(hashValue, hashKey, hashTable);
  // A physical table can pass value ingress with an ordinary non-table tag.
  const wrongTable = rank1Clone(hashTable, fields => {fields[0] = (fields[0] & ~63) | 6;});
  rejectPacketOperation(() => rawHashPrimary(hashKey, wrongTable));
  rank1Equal(rawHashPrimary(hashKey, hashTable), hashValue);
  for (const invalid of [foreign, privateArray, rank1Private]) {
    for (const reject of [
      () => rawHashPrimary(invalid, hashTable),
      () => rawHashPrimary(hashKey, invalid),
      () => rawHashGet(invalid, hashTable, null, 1),
      () => rawHashGet(hashKey, invalid, null, 1),
      () => rawHashGet(hashKey, hashTable, invalid, 1),
      () => rawHashSet(null, invalid, hashTable),
      () => rawHashSet(null, hashKey, invalid),
      () => rawHashSet(invalid, hashKey, hashTable),
      () => weakHashBridge(0, invalid, null, null),
      () => weakHashBridge(1, weakHashTable, invalid, null),
      () => weakHashBridge(2, weakHashTable, invalid, hashKey),
      () => weakHashBridge(2, weakHashTable, hashKey, invalid),
    ]) {
      rejectPacketOperation(reject);
      rank1Equal(rawHashPrimary(hashKey, hashTable), hashValue);
    }
  }
  rejectPacketOperation(() => weakHashBridge(5, hashTable, null, null));
  rank1Equal(rawHashPrimary(hashKey, hashTable), hashValue);
  assert.equal(weakHashBridge(0, weakHashTable, null, null), 1);
  // The entry cursor is a valid cons. Its private tail reaches the compiled
  // loop's next predicate after the live CDR read.
  const cursorWalk = packetFunction(`(compile-native '(lambda (cursor)
    (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
    (do () ((atom cursor) cursor) (setq cursor (cdr cursor)))))`);
  const endpWalk = packetFunction(`(compile-native '(lambda (cursor)
    (do () ((endp cursor) t) (setq cursor (cdr cursor)))))`);
  const search = vm.vm['native-search-list'];
  const memberIf = packetFunction("#'member-if"), assocIf = packetFunction("#'assoc-if");
  const isNull = packetFunction("#'null");
  const nilEntry = vm.vm['native-cons'](null, null);
  const associations = vm.vm['native-cons'](nilEntry, null);
  const cursorTerminal = vm.javascript.makeText('cursor terminal');
  const healthyCursor = vm.vm['native-cons'](elements[0], cursorTerminal);
  for (const tail of [privateArray, rank1Private]) {
    const malformedCursor = vm.vm['native-cons'](elements[0], tail);
    rejectPacketOperation(() => vm.vm['native-call1'](cursorWalk, malformedCursor));
    assert.equal(vm.vm['native-call1'](cursorWalk, healthyCursor), cursorTerminal);
    rejectPacketOperation(() => vm.vm['native-call1'](endpWalk, malformedCursor));
    assert.notEqual(vm.vm['native-call1'](endpWalk, null), null);
    rejectPacketOperation(() => search(cursorTerminal, malformedCursor, 0));
    assert.equal(search(elements[0], malformedCursor, 0), malformedCursor);
    // The callback search can encounter private storage in the next
    // cursor or in the association itself, after accepting a valid cons.
    rejectPacketOperation(() => call2(memberIf, isNull, malformedCursor));
    assert.equal(call2(memberIf, isNull, nilEntry), nilEntry);
    const badAssociations = vm.vm['native-cons'](tail, null);
    rejectPacketOperation(() => call2(assocIf, isNull, badAssociations));
    assert.equal(call2(assocIf, isNull, associations), nilEntry);
  }
  // The checked call entry sees a valid cons. The numeric predicate must
  // validate the value extracted from it before using its representation.
  for (const [name, result] of [
    ['minusp', ':no'], ['plusp', ':yes'], ['zerop', ':no'],
    ['evenp', ':no'], ['oddp', ':yes'],
  ]) {
    const predicate = packetFunction(`(compile-native '(lambda (cell)
      (if (${name} (car cell)) :yes :no)))`);
    const healthy = vm.vm['native-cons'](integerOne, null);
    const expected = rank1Value(result);
    for (const invalid of [privateArray, rank1Private]) {
      const malformed = vm.vm['native-cons'](invalid, null);
      rejectPacketOperation(() => vm.vm['native-call1'](predicate, malformed));
      rank1Equal(vm.vm['native-call1'](predicate, healthy), expected);
    }
  }
  for (const [kind, precision, marker] of [['double-float', 4, 'd'], ['single-float', 3, 'f']]) {
    const readFloat = (array, index) => vm.vm['native-aref-float-snapshot'](array, null, index, 1, precision);
    const floatFlow = (op, ...args) => vm.vm['native-float-flow'](op, precision, ...args);
    const boxFloat = ([bits, status, object]) =>
      vm.vm['native-scalar-box'](bits, status * precision, object, precision);
    const array = rank1Value(`(make-array 1 :element-type '${kind} :initial-element 8${marker}0)`);
    const packet = readFloat(array, 0n);
    const exact = rank1Value(`8${marker}0`);
    rank1Equal(boxFloat(packet), exact);
    const negate = (...left) => floatFlow(3, ...left, 0n, 0, null);
    rejectPacketOperation(() => negate(0n, 0, rank1Private));
    rejectPacketOperation(() => negate(0x7ff0000000000000n, 1, exact));
    rejectPacketOperation(() => floatFlow(7, ...packet, ...packet));
    assert.deepEqual(negate(0x7ff0000000000000n, 1, null),
      [BigInt.asIntN(64, 0xfff0000000000000n), 1, null]);
    rejectPacketOperation(() => floatFlow(3, ...packet, 0n, 0, exact));
    for (const [seed, result] of [['0.0', '-0.0'], ['-0.0', '0.0']]) {
      rank1Equal(boxFloat(negate(0n, 0, rank1Value(seed + marker + '0'))),
        rank1Value(result + marker + '0'));
    }
    rank1Equal(boxFloat(negate(...packet)), rank1Value('-8' + marker + '0'));
    rank1Equal(boxFloat(negate(0n, 0, rank1Value('3/2'))), rank1Value('-3/2'));
    rank1Equal(boxFloat(floatFlow(1, ...packet, 0n, 0, rank1Value('1.5f0'))),
      rank1Value(`6.5${marker}0`));
    rank1Equal(boxFloat(floatFlow(0, ...packet, 0n, 0, rank1Value('3/2'))),
      rank1Value(`9.5${marker}0`));
    rank1Equal(boxFloat(floatFlow(0, ...packet, 0n, 0, rank1Value('1.5d0'))), rank1Value('9.5d0'));
    rejectPacketOperation(() => floatFlow(0, ...packet, 0n, 0, rank1Private));
    rejectPacketOperation(() => floatFlow(0, packet[0], 1, exact, packet[0], 1, null));
    rejectPacketOperation(() => readFloat(rank1Private, 0n));
    rejectPacketOperation(() => readFloat(array, 1n));
    const maximum = rank1Value(`most-positive-${kind}`);
    rejectPacketOperation(() => floatFlow(0, 0n, 0, maximum, 0n, 0, maximum));
    rank1Equal(boxFloat(readFloat(array, 0n)), exact);
  }
  for (const kind of ['(unsigned-byte 8)', 'single-float']) {
    const array = rank1Value(`(make-array 1 :element-type '${kind})`);
    const privateBacking = packedBlocks(array);
    rejectPacketOperation(() => vm.vm['native-aref-snapshot64'](privateBacking, 0n));
    const malformed = rank1Clone(array, fields => {fields[3] = emptyBlocks;});
    rejectPacketOperation(() => rank1ReadRaw(malformed, 0n));
  }
  const rank1ShortBacking = rank1Value("(make-array 1 :element-type 'fixnum)");
  const rank1BrokenNumeric = rank1Clone(rank1Numeric, fields => {fields[rank1BackingSlot] = rank1ShortBacking;});
  const rank1WrongNumericBacking = rank1Clone(rank1Numeric, fields => {fields[rank1BackingSlot] = rank1Base;});
  const rank1FalseHeaders = [10, 34, 35, 36, 7].map(tag => rank1Clone(rank1Value('(make-pathname :name "fixture")'), fields => {
    fields[0] = (fields[0] & ~63) | tag;
  }));
  // A zero-offset view exposes index zero of malformed backing unless the
  // resolver checks the target's whole layout, even when this index fits.
  const rank1BadTargets = [rank1BrokenNumeric, rank1WrongNumericBacking].map(target =>
    rank1Clone(rank1MatrixView, fields => {fields[rank1BackingSlot] = target;}));
  // Each replacement has a valid first slot but cannot hold the declared extent.
  for (const kind of ['t', 'character', 'bit']) {
    const base = rank1Value(`(make-array 48 :element-type '${kind} :adjustable t)`);
    const short = rank1Value(`(make-array 1 :element-type '${kind})`);
    const malformed = rank1Clone(base, fields => {fields[rank1BackingSlot] = short;});
    const view = rank1Value(`(make-array 1 :element-type '${kind}
      :displaced-to (make-array 48 :element-type '${kind} :adjustable t))`);
    rank1BadTargets.push(malformed, rank1Clone(view, fields => {fields[rank1BackingSlot] = malformed;}));
  }
  const rank1Cycle = rank1Clone(rank1MatrixView, () => {});
  const rank1CycleFields = vm.vm[rank1Reader](rank1Cycle);
  rank1CycleFields[rank1BackingSlot] = rank1Cycle;
  const rank1Signature = rank1Reader.split(':')[2];
  vm.vm[`core-set:${rank1Type}`](rank1Cycle, ...rank1CycleFields.filter((_, i) =>
    rank1Signature[i] === rank1Signature[i].toUpperCase()));
  rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, rank1BrokenNumeric, rank1Index));
  rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, rank1New, rank1BrokenNumeric, rank1Index));
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1Numeric, rank1Index), rank1Value('9223372036854775807'));
  for (const invalid of [foreign, packets.empty(), rank1Private]) {
    rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, invalid, rank1Index));
    rejectPacketOperation(() => vm.vm['native-call2'](rank1Read, rank1Numeric, invalid));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, invalid, rank1Numeric, rank1Index));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, rank1New, invalid, rank1Index));
    rejectPacketOperation(() => vm.vm['native-call3'](rank1Write, rank1New, rank1Numeric, invalid));
  }
  const rank1Updated = rank1Value('9223372036854775807');
  const rank1BadKind = rank1Clone(rank1FlatBits, fields => {fields[2] = -1;});
  const rank1ChangedHash = rank1Clone(rank1FlatBits, () => {});
  const savedPackedHash = vm.vm[packedReader](rank1ChangedHash)[0];
  const setPackedHash = vm.vm[`core-set:${packedType}`];
  const firstPackedBit = rank1ReadRaw(rank1ChangedHash, 0n);
  setPackedHash(rank1ChangedHash, -1);
  for (const invalid of [foreign, packets.empty(), rank1Private, pair, rank1BadKind, rank1ChangedHash, ...rank1FalseHeaders,
    rank1BrokenString, rank1BrokenBits, rank1ShortBits, rank1BrokenNumeric, rank1WrongNumericBacking,
    ...rank1BadTargets, rank1Cycle]) {
    rejectPacketOperation(() => rank1ReadRaw(invalid, 0n));
    rank1Equal(rank1ReadRaw(rank1Numeric, 1n), rank1Updated);
    rejectPacketOperation(() => rank1ReadI32(invalid, 0));
    rank1Equal(rank1ReadI32(rank1Numeric, 1), rank1Updated);
  }
  setPackedHash(rank1ChangedHash, savedPackedHash);
  rank1Equal(rank1ReadRaw(rank1ChangedHash, 0n), firstPackedBit);
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1Numeric, rank1Index), rank1Value('9223372036854775807'));
  console.log('Soundness: fixed rank-one array access preserves live dimensions, backing, element checks and rejection recovery.');

  const bulkCopy = packetFunction("#'copy-seq"), bulkReplace = packetFunction("#'replace");
  const bulkReverse = packetFunction("#'reverse"), bulkNreverse = packetFunction("#'nreverse");
  const activePrefix = packetFunction(`(lambda (array end)
    (make-array (length array) :element-type (array-element-type array)
                :displaced-to array :fill-pointer end))`);
  const bulkFill = packetFunction("#'fill"), bulkSubseq = packetFunction("#'subseq");
  const bulkPosition = packetFunction("#'position"), bulkCount = packetFunction("#'count");
  const bulkMismatch = packetFunction("#'mismatch"), bulkBitNot = packetFunction("#'bit-not");
  const octets = rank1Value("(make-array 48 :element-type '(unsigned-byte 8) :initial-element 41)");
  // Both ends of the active view can share a block, including after several
  // complete blocks. Check every neighbor against its own original value.
  const phasedReverse = rank1Value(`(loop for size in '(3 17 31 33 65) always
    (let* ((total (+ size 11))
           (base (make-array total :element-type '(unsigned-byte 8)))
           (outer (make-array (- total 2) :element-type '(unsigned-byte 8)
                              :displaced-to base :displaced-index-offset 2))
           (view (make-array (+ size 2) :element-type '(unsigned-byte 8) :fill-pointer size
                             :displaced-to outer :displaced-index-offset 3)))
      (dotimes (i total) (setf (aref base i) i))
      (let ((copy (reverse view)))
        (and (loop for i below total always (= i (aref base i)))
             (let ((result (nreverse view)))
               (and (loop for i below size for expected downfrom (+ size 4)
                          always (= expected (aref result i) (aref copy i)))
                    (loop for i below total always
                      (or (<= 5 i (+ size 4)) (= i (aref base i))))))))))`);
  assert.notEqual(phasedReverse, null, 'Packed reversal respects displacement and inactive slots.');
  for (const invalid of [rank1Private, rank1FalseHeaders[2], rank1BrokenBits, rank1BadTargets[0], rank1Cycle]) {
    rejectPacketOperation(() => vm.vm['native-call1'](bulkCopy, invalid));
    rank1Equal(rank1ReadRaw(vm.vm['native-call1'](bulkCopy, octets), 47n), rank1Value('41'));
  }
  for (const reverse of [bulkReverse, bulkNreverse]) {
    for (const invalid of [rank1Private, rank1FalseHeaders[2], rank1BrokenBits, rank1Cycle]) {
      rejectPacketOperation(() => vm.vm['native-call1'](reverse, invalid));
    }
    rank1Equal(rank1ReadRaw(vm.vm['native-call1'](reverse, octets), 47n), rank1Value('41'));
  }
  rejectPacketOperation(() => vm.vm['native-call2'](bulkFill, rank1BrokenBits, rank1Index));
  assert.equal(vm.vm['native-call2'](bulkFill, octets, rank1Index), octets);
  rank1Equal(rank1ReadRaw(octets, 47n), rank1Index);
  // A well-formed reference vector can contain a private GC value. Validate
  // every observed source slot before publishing any part of the replacement.
  const refSource = rank1Value('(vector nil nil nil)'), refTarget = rank1Value('(vector nil nil nil)');
  const nestedRefView = rank1Value('(make-array 1 :displaced-to (make-array 3 :displaced-to (vector nil nil nil)))');
  const innerRefView = vm.vm[rank1Reader](nestedRefView)[rank1BackingSlot];
  const wrongKindLink = rank1Clone(innerRefView, fields => {fields[rank1BackingSlot] = rank1Base;});
  const shortRefBacking = rank1Clone(rank1Value('(make-array 3 :adjustable t)'),
    fields => {fields[rank1BackingSlot] = rank1Value('(vector nil)');});
  for (const invalidTarget of [wrongKindLink, shortRefBacking]) {
    const invalidView = rank1Clone(nestedRefView, fields => {fields[rank1BackingSlot] = invalidTarget;});
    rejectPacketOperation(() => vm.vm['native-call1'](bulkCopy, invalidView));
  }
  const across = rank1Value("(compile-native '(lambda (vector) (loop for value across vector count value)))");
  vm.vm[`core-set:${vectorType}`](refSource, 0, pair);
  vm.vm[`core-set:${vectorType}`](refSource, 1, pair);
  vm.vm[`core-set:${vectorType}`](refSource, 2, rank1Private);
  rejectPacketOperation(() => vm.vm['native-call1'](across, refSource));
  rejectPacketOperation(() => vm.vm['native-aref-float-snapshot'](refSource, null, 2n, 1, 3));
  assert.equal(vm.vm['native-aref-snapshot'](refSource, rank1Index)[2], pair);
  rejectPacketOperation(() => vm.vm['native-call1'](bulkCopy, refSource));
  rejectPacketOperation(() => vm.vm['native-call2'](bulkReplace, refTarget, refSource));
  assert.equal(rank1ReadRaw(refTarget, 0n), null);
  const [toVector, mixedVector, toList] = vm.javascript.list(
    rank1Value('(cl-user::ref-sequence-converters)'), value => value);
  rejectPacketOperation(() => call1(toList, refSource));
  const refPrefix = vm.vm['native-call3'](bulkSubseq, refSource, rank1Value('0'), rank1Value('2'));
  assert.equal(vm.vm['native-call2'](bulkReplace, refTarget, refPrefix), refTarget);
  assert.equal(rank1ReadRaw(refTarget, 0n), pair);
  assert.equal(rank1ReadRaw(refTarget, 1n), pair);
  rejectPacketOperation(() => vm.vm['native-call2'](bulkFill, refTarget, rank1Private));
  assert.equal(rank1ReadRaw(refTarget, 0n), pair);
  assert.equal(vm.vm['native-call2'](bulkFill, refSource, pair), refSource);
  rank1Equal(vm.vm['native-call1'](across, refSource), rank1Value('3'));
  const repairedCopy = vm.vm['native-call1'](bulkCopy, refSource);
  assert.notEqual(repairedCopy, refSource);
  assert.equal(rank1ReadRaw(repairedCopy, 2n), pair);
  assert.deepEqual(vm.javascript.list(call1(toList, refSource), value => value === pair), [true, true, true]);
  // Repair the interior CAR or dotted tail, then retry the same worker.
  // Mixed inputs also exercise copying the list at a nonzero offset.
  for (const [convert, expected] of [[toVector, [pair, null, elements[0]]],
    [mixedVector, [null, pair, null, elements[0], vm.javascript.true]]]) {
    const cons = vm.vm['native-cons'], last = cons(elements[0], null);
    for (const [cell, path, replacement] of [
      [cons(rank1Private, last), 2, null], [cons(null, rank1Private), 3, last],
    ]) {
      const source = cons(pair, cell);
      rejectPacketOperation(() => call1(convert, source));
      vm.vm['native-set-list-path'](replacement, cell, path);
      const copy = call1(convert, source);
      assert.equal(vm.vm['native-vector-length-inline'](copy), expected.length);
      expected.forEach((value, i) => assert.equal(rank1ReadRaw(copy, BigInt(i)), value));
    }
  }
  for (const invalid of [rank1Private, rank1BrokenBits, rank1Cycle]) {
    rejectPacketOperation(() => vm.vm['native-call1'](bulkBitNot, invalid));
    const result = vm.vm['native-call1'](bulkBitNot, rank1Value('(make-array 257 :element-type \'bit :initial-element 0)'));
    rank1Equal(rank1ReadRaw(result, 256n), rank1Index);
  }

  // Inject one interior lane through the actual image wire accessors.
  // A surrogate is malformed, while every IEEE word is a valid float.
  for (const [kind, value, sentinel, lane, wordsAreLanes, bits] of [
    ['character', '#\\A', '#\\z', 18, false, 0xd800n],
    ['single-float', '1.0f0', '2.0f0', 18, false, 0x7f800000n],
    ['double-float', '1.0d0', '2.0d0', 17, true, 0x7ff8000000000000n],
  ]) {
    const source = rank1Value(`(make-array 24 :element-type '${kind} :initial-element ${value})`);
    const target = rank1Value(`(make-array 24 :element-type '${kind} :initial-element ${sentinel})`);
    const blocks = packedBlocks(source), type = vm.vm['core-object-type'](blocks);
    const word = wordsAreLanes ? lane : lane / 2;
    const payload = wordsAreLanes ? bits
      : (vm.vm[`core-read:${type}`](blocks, word) & ~0xffffffffn) | bits;
    vm.vm[`core-set:${type}`](blocks, word, payload);
    const ordinaryElement = rank1Value(value), boxedLane = rank1Value(`${lane}`);
    const previousIndex = rank1Value(`${lane - 1}`);
    const validView = vm.vm['native-call2'](activePrefix, source, boxedLane);
    rank1Equal(vm.vm['native-call4'](bulkPosition,
      ordinaryElement, source, rank1Value(':start'), previousIndex), previousIndex);
    rank1Equal(vm.vm['native-call4'](bulkCount, ordinaryElement, source, rank1Value(':end'), boxedLane), boxedLane);
    if (kind !== 'character') {
      const readLane = (vector, index = lane) => rank1ReadRaw(vector, BigInt(index));
      const special = readLane(source);
      rank1Equal(vm.vm['native-call1'](packetFunction("#'miricl:float-bits"), special), rank1Value(String(bits)));
      rank1Equal(vm.vm['native-call2'](bulkCount, ordinaryElement, source), rank1Value('23'));
      rank1Equal(vm.vm['native-call2'](bulkPosition, special, source), boxedLane);
      assert.equal(vm.vm['native-call2'](bulkReplace, target, source), target);
      rank1Equal(readLane(target), special);
      assert.equal(vm.vm['native-call2'](bulkMismatch, target, source), null);
      for (const reverse of [bulkReverse, bulkNreverse]) {
        const copy = vm.vm['native-call1'](bulkCopy, source);
        rank1Equal(readLane(vm.vm['native-call1'](reverse, copy), 23 - lane), special);
      }
      for (const name of ['remove', 'delete', 'substitute', 'nsubstitute']) {
        const op = packetFunction("#'" + name);
        const copy = vm.vm['native-call1'](bulkCopy, source);
        if (name.endsWith('substitute')) {
          const edited = vm.vm['native-call3'](op, rank1Value(sentinel), ordinaryElement, copy);
          rank1Equal(readLane(edited), special);
          rank1Equal(readLane(edited, lane - 1), rank1Value(sentinel));
        } else {
          const kept = vm.vm['native-call2'](op, ordinaryElement, copy);
          rank1Equal(vm.vm['native-call1'](packetFunction("#'length"), kept), rank1Value('1'));
          rank1Equal(readLane(kept, 0), special);
        }
      }
      continue;
    }
    for (const name of ['remove', 'delete']) {
      const op = packetFunction("#'" + name);
      rejectPacketOperation(() => vm.vm['native-call2'](op, ordinaryElement, source));
      const editable = name === 'delete' ? vm.vm['native-call1'](bulkCopy, validView) : validView;
      const empty = vm.vm['native-call2'](op, ordinaryElement, editable);
      rank1Equal(vm.vm['native-call1'](packetFunction("#'length"), empty), rank1Value('0'));
      // Scanning a different-type EQL item still reads every selected lane.
      rejectPacketOperation(() => vm.vm['native-call2'](op, null, source));
      const kept = vm.vm['native-call2'](op, null, validView);
      rank1Equal(rank1ReadRaw(kept, BigInt(lane - 1)), ordinaryElement);
      // A nonpositive quota consumes no element, even on a malformed payload.
      for (const quota of ['0', '-1']) {
        const unchanged = vm.vm['native-call4'](op, ordinaryElement, source, rank1Value(':count'), rank1Value(quota));
        rank1Equal(rank1ReadRaw(unchanged, 0n), ordinaryElement);
        rank1Equal(vm.vm['native-call1'](packetFunction("#'length"), unchanged), rank1Value('24'));
      }
    }
    rank1Equal(vm.vm['native-call2'](bulkMismatch, target, source), rank1Value('0'));
    rejectPacketOperation(() => vm.vm['native-call2'](bulkCount, ordinaryElement, source));
    rejectPacketOperation(() => vm.vm['native-call1'](bulkCopy, source));
    for (const reverse of [bulkReverse, bulkNreverse]) {
      rejectPacketOperation(() => vm.vm['native-call1'](reverse, source));
      rank1Equal(rank1ReadRaw(vm.vm['native-call1'](reverse, validView), BigInt(lane - 1)), ordinaryElement);
    }
    rejectPacketOperation(() => vm.vm['native-call2'](bulkReplace, target, source));
    rank1Equal(rank1ReadRaw(target, 0n), rank1Value(sentinel));
    // A selected bad lane must fail before destructive writes. An inactive
    // sibling in the same block cannot invalidate a valid view.
    const overwrite = packetFunction("#'nsubstitute"), replaceCopy = packetFunction("#'substitute");
    const replacement = rank1Value(sentinel);
    for (const edit of [overwrite, replaceCopy]) {
      rejectPacketOperation(() => vm.vm['native-call3'](edit, replacement, ordinaryElement, source));
      rank1Equal(rank1ReadRaw(source, 0n), ordinaryElement);
    }
    const editedCopy = vm.vm['native-call3'](replaceCopy, replacement, ordinaryElement, validView);
    rank1Equal(rank1ReadRaw(editedCopy, BigInt(lane - 1)), replacement);
    rank1Equal(rank1ReadRaw(source, 0n), ordinaryElement);
    const editedView = vm.vm['native-call3'](overwrite, replacement, ordinaryElement, validView);
    rank1Equal(rank1ReadRaw(editedView, BigInt(lane - 1)), replacement);
    rank1Equal(rank1ReadRaw(source, 0n), replacement);
    vm.vm['native-call2'](bulkFill, validView, ordinaryElement);
    // A destructive edit may finish its quota before reaching the bad lane.
    // Copying a changed vector still observes the entire active source.
    for (const reverse of [false, true]) {
      const first = reverse ? 23 : 0;
      const direction = reverse ? 't' : 'nil';
      const countUntilBad = Math.abs(first - lane) + 1;
      const limited = (name, count) => packetFunction(`(lambda (new old vector)
        (${name} new old vector :count ${count} :from-end ${direction}))`);
      const callLimited = (name, count) => vm.vm['native-call3'](
        limited(name, count), replacement, ordinaryElement, source);
      rejectPacketOperation(() => callLimited('substitute', 1));
      rejectPacketOperation(() => callLimited('nsubstitute', countUntilBad));
      rank1Equal(rank1ReadRaw(source, BigInt(first)), ordinaryElement);
      callLimited('nsubstitute', 1);
      rank1Equal(rank1ReadRaw(source, BigInt(first)), replacement);
      rank1Equal(rank1ReadRaw(source, BigInt(first + (reverse ? -1 : 1))), ordinaryElement);
      vm.vm['native-call3'](rank1Write, ordinaryElement, source, rank1Value(String(first)));
    }
    const prefix = vm.vm['native-call3'](bulkSubseq, source, rank1Value('0'), boxedLane);
    assert.equal(vm.vm['native-call2'](bulkReplace, target, prefix), target);
    rank1Equal(rank1ReadRaw(target, BigInt(lane - 1)), rank1Value(value));
    rank1Equal(rank1ReadRaw(target, BigInt(lane)), rank1Value(sentinel));
    rejectPacketOperation(() => vm.vm['native-call2'](bulkMismatch, target, source));
    if (kind === 'character') {
      // Matching bits cannot certify a malformed character. The active
      // prefixes still compare equal when they end before that character.
      vm.vm['native-call2'](bulkFill, target, ordinaryElement);
      vm.vm[`core-set:${type}`](packedBlocks(target), word, payload);
      rejectPacketOperation(() => vm.vm['native-call2'](bulkMismatch, target, source));
      const targetPrefix = vm.vm['native-call2'](activePrefix, target, boxedLane);
      assert.equal(vm.vm['native-call2'](bulkMismatch, targetPrefix, validView), null);
      const output = rank1Value('(make-string-output-stream)');
      const write = packetFunction("#'write-sequence");
      const extract = packetFunction("#'get-output-stream-string");
      const append = (text, sink) => vm.vm['native-call2'](write, text, sink);
      assert.equal(append(validView, output), validView);
      // The selected invalid character must not publish the speculative tail.
      rejectPacketOperation(() => append(source, output));
      const expected = vm.vm['native-call1'](bulkCopy, validView);
      const extractEquals = () => vm.vm['native-call2'](packetFunction("#'string="),
        vm.vm['native-call1'](extract, output), expected);
      assert.notEqual(extractEquals(), null);
      const falseStream = rank1Clone(rank1Value('(make-pathname :name "stream")'), fields => {
        fields[0] = (fields[0] & ~63) | 22;
      });
      rejectPacketOperation(() => append(validView, falseStream));
      assert.equal(append(expected, output), expected);
      assert.notEqual(extractEquals(), null);
      // Move the decisive comparison just ahead of the invalid lane, within
      // the same SIMD block. Without it, traversal must reject that lane.
      for (const [name, predicate, seeksEqual, expected] of [
        ['every', 'char=', false, false], ['some', 'eql', true, true],
        ['notevery', 'char-equal', false, true], ['notany', 'char-equal', true, false],
      ]) {
        const peer = rank1Value(`(make-string 24 :initial-element ${seeksEqual ? sentinel : value})`);
        const op = packetFunction(`#'${name}`), test = packetFunction(`#'${predicate}`);
        const compare = () => vm.vm['native-call3'](op, test, source, peer);
        rejectPacketOperation(compare);
        vm.vm['native-call3'](rank1Write, seeksEqual ? ordinaryElement : replacement, peer, previousIndex);
        assert.equal(compare() !== null, expected);
      }
      const down = packetFunction("#'string-downcase"), overwrite = packetFunction("#'nstring-downcase");
      rejectPacketOperation(() => vm.vm['native-call1'](down, source));
      rank1Equal(rank1ReadRaw(source, 0n), ordinaryElement);
      const mapped = vm.vm['native-call1'](down, validView);
      rank1Equal(rank1ReadRaw(mapped, BigInt(lane - 1)), rank1Value('#\\a'));
      rank1Equal(rank1ReadRaw(source, 0n), ordinaryElement);
      rejectPacketOperation(() => vm.vm['native-call1'](overwrite, source));
      assert.equal(vm.vm['native-call1'](overwrite, validView), validView);
      rank1Equal(rank1ReadRaw(source, BigInt(lane - 1)), rank1Value('#\\a'));
      rejectPacketOperation(() => rank1ReadRaw(source, BigInt(lane)));
    }
  }
  // Async REPLACE must check even the last source strip before publishing
  // any writes. A successful early SEARCH need not inspect that suffix.
  const sourceSize = 8194;
  const malformedSource = rank1Value(`(progn
    (defparameter *strip-source* (make-string ${sourceSize} :initial-element #\\a))
    (defparameter *strip-target* (make-string ${sourceSize} :initial-element #\\x))
    *strip-source*)`);
  const storage = packedBlocks(malformedSource), storageType = vm.vm['core-object-type'](storage);
  const slot = Math.floor((sourceSize - 2) / 2);
  const savedWord = vm.vm[`core-read:${storageType}`](storage, slot);
  const writeWord = vm.vm[`core-set:${storageType}`];
  writeWord(storage, slot, (savedWord & ~0xffffffffn) | 0xd800n);
  try {
    assert.equal((await vm.evaluateAsync(`(and
      (handler-case (progn (replace *strip-target* *strip-source*) nil)
        (error (c) (plusp (length (princ-to-string c)))))
      (every (lambda (c) (char= c #\\x)) *strip-target*)
      (eql 0 (search "aaaa" *strip-source*)))`, {eof: true})).output, 'T\n');
  } finally {writeWord(storage, slot, savedWord);}
  assert.equal((await vm.evaluateAsync('(eq *strip-target* (replace *strip-target* *strip-source*))',
    {eof: true})).output, 'T\n');
  console.log('Soundness: packed bulk operations reject malformed layouts and lanes and recover on valid regions.');
  const rank1Snapshot = vm.vm['native-aref-snapshot'];
  const rank1WideSnapshot = vm.vm['native-aref-snapshot64'];
  const integerFlow = vm.vm['native-integer-flow'];
  const integerFlowBox = vm.vm['native-integer-flow-box'];
  for (const invalid of [foreign, rank1Private, packets.empty()]) {
    rejectPacketOperation(() => integerFlow(0, 0n, 0, invalid, 1n, 1, null));
    rejectPacketOperation(() => integerFlow(0, 0n, 1, invalid, 1n, 1, null));
    rejectPacketOperation(() => integerFlowBox(0n, 0, invalid));
  }
  rejectPacketOperation(() => integerFlow(2, 0n, 1, null, 0n, 1, null));
  rejectPacketOperation(() => integerFlow(0, 0n, 1, null, 0n, 3, null));
  rejectPacketOperation(() => integerFlowBox(0n, -1, null));
  rank1Equal(integerFlowBox(...integerFlow(0, 1073741823n, 1, null, 1n, 1, null)),
    rank1Value('1073741824'));
  rank1Equal(integerFlowBox(...integerFlow(1, 1n, 1, null, 0n, 0, rank1Value('1/2'))),
    rank1Value('1/2'));
  const rank1WideStore = vm.vm['native-set-aref-int64'];
  const boxedNil = rank1Value('(vector nil)');
  const immediateZero = rank1Value('0');
  assert.deepEqual(rank1WideSnapshot(boxedNil, 0n), [0n, 0, null]);
  // Only the original array must be rank one. Its target can be a matrix.
  const boxedMatrix = vm.vm[rank1Reader](rank1ObjectMatrixView)[rank1BackingSlot];
  rejectPacketOperation(() => rank1WideSnapshot(boxedMatrix, 0n));
  rejectPacketOperation(() => rank1WideSnapshot(rank1ObjectMatrixView, 4294967297n));
  rank1Equal(rank1Snapshot(rank1ObjectMatrixView, rank1BoxedIndex)[2], rank1Value("'c"));
  rank1WideStore(rank1Write, -(1n << 63n), rank1Numeric, rank1Index);
  for (const invalid of [foreign, rank1Private, ...rank1BadTargets, rank1Cycle]) {
    rejectPacketOperation(() => rank1WideSnapshot(invalid, 0n));
    rejectPacketOperation(() => rank1WideStore(rank1Write, 0n, invalid, immediateZero));
    assert.deepEqual(rank1Snapshot(rank1Numeric, rank1Index), [-(1n << 63n), 1, null]);
  }
  rejectPacketOperation(() => rank1Snapshot(rank1Numeric, rank1Private));
  rejectPacketOperation(() => rank1WideStore(rank1Write, 0n, rank1Numeric, rank1Private));
  rejectPacketOperation(() => rank1WideSnapshot(rank1Numeric, 4294967297n));
  const forgedBoxedIndex = rank1Clone(rank1BoxedIndex, fields => {fields[1] = 0;});
  const rawCharacterStore = vm.vm['native-character-set-code-inline'];
  rejectPacketOperation(() => rank1Snapshot(rank1FlatBits, forgedBoxedIndex));
  rejectPacketOperation(() => rank1WideStore(rank1Write, 0n, rank1FlatBits, forgedBoxedIndex));
  rejectPacketOperation(() => rank1Snapshot(rank1ShortBits, rank1BoxedIndex));
  rejectPacketOperation(() => rank1WideStore(rank1Write, 0n, rank1ShortBits, rank1BoxedIndex));
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1FlatBits, rank1Index), rank1Value('1'));
  rank1WideStore(rank1Write, 0n, rank1FlatBits, rank1BoxedIndex);
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1FlatBits, rank1Index), rank1Value('0'));
  rejectPacketOperation(() => rawCharacterStore(122, rank1FlatString, forgedBoxedIndex));
  rejectPacketOperation(() => rawCharacterStore(0xd800, rank1FlatString, rank1BoxedIndex));
  rejectPacketOperation(() => rawCharacterStore(122, rank1Private, rank1BoxedIndex));
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1FlatString, rank1Index), rank1Value('#\\b'));
  rawCharacterStore(122, rank1FlatString, rank1BoxedIndex);
  rank1Equal(vm.vm['native-call2'](rank1Read, rank1FlatString, rank1Index), rank1Value('#\\z'));
  evaluate('(defparameter *scalar-store-arguments* nil) (values)');
  const replacementSetter = packetFunction(`(lambda (value array index)
    (setq *scalar-store-arguments* (list value array index))
    (values :ignored :secondary))`);
  // A replacement can accept arguments that canonical AREF would reject.
  rank1WideStore(replacementSetter, 17n, rank1Value(':array'), rank1Value(':index'));
  check("(equal *scalar-store-arguments* '(17 :array :index))");
  assert.deepEqual(rank1WideSnapshot(rank1Numeric, 1n), [-(1n << 63n), 1, null]);
  console.log('Soundness: scalar snapshots distinguish NIL and i64 values and retain checked store dispatch.');
  const floatPair = vm.vm['native-float-pair'];
  const singleOne = rank1Value('1.0f0');
  const singleHalf = rank1Value('0.5f0');
  assert.deepEqual(floatPair(0, 3, 0, 0n, singleOne, singleHalf), [0x3ff8000000000000n, 1, null]);
  // A single-float header alone cannot establish that its payload already
  // fits binary32 or that the object is free of conflicting integer storage.
  const tooWide = rank1Clone(singleOne, fields => {fields[2] = 0x7fefffffffffffffn;});
  const falseFloat = rank1Clone(vm.vm['native-int64'](1n << 40n), fields => {
    fields[0] = coreFields(singleOne).values[0];
  });
  for (const invalid of [tooWide, falseFloat])
    rejectPacketOperation(() => floatPair(4, 3, 1, 0x3ff0000000000000n, null, invalid));
  rejectPacketOperation(() => vm.vm['native-float-flow'](3, 3, 0n, 0, falseFloat, 0n, 0, null));
  const floatTarget = rank1Value("(make-array 1 :element-type 'single-float :initial-element 1f0)");
  rejectPacketOperation(() => scalarWrite(rank1Write, falseFloat, floatTarget, immediateZero));
  rejectPacketOperation(() => vm.vm['native-row-major-set-inline'](falseFloat, floatTarget, immediateZero));
  rank1Equal(scalarRead(floatTarget, immediateZero), singleOne);
  scalarWrite(rank1Write, singleHalf, floatTarget, immediateZero);
  rank1Equal(scalarRead(floatTarget, immediateZero), singleHalf);
  rank1Equal(floatPair(4, 3, 1, 0x3fe0000000000000n, null, singleHalf)[2], singleOne);
  for (const invalid of [foreign, packets.empty(), rank1Private]) {
    rejectPacketOperation(() => floatPair(0, 3, 0, 0n, invalid, singleHalf));
    rejectPacketOperation(() => floatPair(1, 3, 1, 0x3ff8000000000000n, null, invalid));
  }
  rejectPacketOperation(() => floatPair(0, 4, 3, 0x7ff0000000000000n, null, singleOne));
  const infinity = floatPair(0, 4, 1, 0x7ff0000000000000n, null, singleOne)[2];
  rank1Equal(vm.vm['native-call1'](packetFunction("#'miricl:float-bits"), infinity),
    rank1Value('#x7ff0000000000000'));
  rejectPacketOperation(() => floatPair(0, 1, 0, 0n, singleOne, singleHalf));
  rank1Equal(floatPair(1, 3, 1, 0x3ff8000000000000n, null, singleHalf)[2], singleOne);
  check(`(let ((worker (compile-native '(lambda (x next)
                 (declare (optimize (debug 1) (space 2) (speed 1)))
                 (values (- (+ x 1.0f0) (funcall next))))))
               (calls 0))
           (and (equal (multiple-value-list
                         (funcall worker 16777216.0f0
                           (lambda () (incf calls) 16777216.0f0))) '(0.0f0))
                (equal (multiple-value-list
                         (funcall worker 6.0f0 (lambda () (incf calls) 2.0d0))) '(5.0d0))
                (handler-case (progn (funcall worker :bad (lambda () (incf calls))) nil)
                  (type-error (condition) (eq (type-error-datum condition) :bad)))
                (= calls 2)))`);
  const scalarReader = rank1Value(`(compile-native '(lambda (array index)
    (declare (optimize (debug 1) (space 2) (speed 1)))
    (logand (aref array index) 255)))`);
  const scalarInput = rank1Value('(make-array 2 :initial-contents (list 512 753))');
  const scalarCall = vm.vm['native-call2'];
  rank1Equal(scalarCall(scalarReader, scalarInput, rank1Index), rank1Value('241'));
  for (const [type, value, expected] of [
    ['unsigned-byte', '(+ (ash 1 126) (ash 1 63) 173)', 173n],
    ['signed-byte', '(- 83 (ash 1 125))', 83n],
  ]) {
    const wide = rank1Value(`(make-array 2 :element-type '(${type} 128) :initial-element ${value})`);
    rank1Equal(scalarCall(scalarReader, wide, rank1Index), rank1Value(String(expected)));
    rank1Equal(rank1ReadRaw(wide, 1n), rank1Value(value));
  }
  const copiedReader = rank1Clone(scalarReader, () => {});
  rank1Equal(scalarCall(copiedReader, scalarInput, rank1Index), rank1Value('241'));
  rejectPacketOperation(() => scalarCall(scalarReader, rank1Private, rank1Index));
  rank1Equal(scalarCall(scalarReader, scalarInput, rank1Index), rank1Value('241'));
  check(`(let ((caller (compile-native '(lambda (array index)
                   (declare (optimize (debug 1) (space 2) (speed 1)))
                   (logand (soundness-replaceable-scalar array index) 127))))
               (input #(753)))
           (unwind-protect
                (let ((original (compile-native '(lambda (array index)
                                   (declare (optimize (debug 1) (space 2) (speed 1)))
                                   (logand (aref array index) 255)))))
                  (setf (fdefinition 'soundness-replaceable-scalar) original)
                  (and (= (funcall caller input 0) 113)
                       (progn (setf (fdefinition 'soundness-replaceable-scalar)
                                    (lambda (array index)
                                      (declare (ignore array index)) (values 243 :secondary)))
                              (and (equal (multiple-value-list
                                            (soundness-replaceable-scalar input 0)) '(243 :secondary))
                                   (= (funcall caller input 0) 115)))
                       (= (funcall original input 0) 241)
                       (progn (fmakunbound 'soundness-replaceable-scalar)
                              (handler-case (progn (funcall caller input 0) nil)
                                (undefined-function () t)))))
             (fmakunbound 'soundness-replaceable-scalar)))`);
  console.log('Soundness: fixed calls preserve masked array reads, replacement and undefined-function recovery.');
  check(`(let* ((worker (compile-native '(lambda (array limit)
                  (declare (optimize (safety 1) (debug 1) (space 3) (speed 1)))
                  (do ((index 0 (1+ index)) (sum 0 (+ sum (aref array index))))
                      ((>= index limit) (values sum :done))))))
                (base (make-array 4 :element-type 'fixnum :initial-contents '(9 3 -5 11)))
                (view (make-array 3 :element-type 'fixnum :displaced-to base :displaced-index-offset 1)))
           (and (equal (multiple-value-list (funcall worker base 4)) '(18 :done))
                (equal (multiple-value-list (funcall worker view 3)) '(9 :done))
                (equal (multiple-value-list (funcall worker view 2.5d0)) '(9 :done))
                (equal (multiple-value-list (funcall worker view 0)) '(0 :done))
                (handler-case (progn (funcall worker view 4) nil)
                  (type-error (condition) (eql (type-error-datum condition) 3)))
                (equal (multiple-value-list (funcall worker view 1)) '(3 :done))))`);
  check(`(let* ((worker (compile-native '(lambda (array)
                  (declare (optimize (safety 1) (debug 0) (space 3) (speed 1)))
                  (let ((index 0) (seen nil))
                    (dolist (step '(a b c) (nreverse seen))
                      (incf index)
                      (push (multiple-value-list (aref array index)) seen))))))
                (array (make-array 4 :element-type 'fixnum :fill-pointer 0
                          :initial-contents '(5 7 9223372036854775807 13)))
                (expected '((7) (9223372036854775807) (13))))
           (and (equal (funcall worker array) expected)
                (handler-case (progn (funcall worker (make-array 2)) nil)
                  (type-error (condition)
                    (and (eql (type-error-datum condition) 2)
                         (typep 1 (type-error-expected-type condition))
                         (not (typep 2 (type-error-expected-type condition))))))
                (equal (funcall worker array) expected)))`);
  check(`(let* ((worker (compile-native '(lambda (vector)
                    (loop for value across vector collect value))))
                (cycle (list :cycle)))
      (setf (cdr cycle) cycle)
      (and (every (lambda (input)
                    (and (handler-case (progn (funcall worker input) nil)
                           (type-error (condition)
                             (and (eq (type-error-datum condition) input)
                                  (eq (type-error-expected-type condition) 'vector))))
                         (equal (funcall worker #(1 2 3)) '(1 2 3))))
                  (list nil '(1 2) cycle 42
                        (make-array nil :initial-element 0)
                        (make-array '(0 2)) (make-array '(2 2))))))`);
  for (const invalid of [foreign, packets.empty(), rank1Private]) {
    rejectPacketOperation(() => vm.vm['native-call1'](across, invalid));
  }
  console.log('Soundness: ACROSS rejects nonvectors and malformed raw values and recovers after rejection.');

  // Scalar native imports admit every supplied operand before builtin
  // constructors or workers can discard it, just like full-value transport.
  await vm.mountFile('/soundness-scalar-calls.lisp',
    await fs.readFile(new URL('./soundness-scalar-calls.lisp', import.meta.url), 'utf8'));
  evaluate('(load "/soundness-scalar-calls.lisp") (values)');
  const scalarWorkers = Array.from({length: 5}, (_, arity) =>
    packetFunction(`(svref *soundness-scalar-workers* ${arity})`));
  const packetEntry = function_ => {
    const {signature, values} = coreFields(function_);
    return values[signature.indexOf('e')];
  };
  const scalarList = packetFunction("#'list");
  const scalarEql = packetFunction("#'eql");
  const scalarExpected = vm.vm['native-int64'](42n);
  const checkScalarResult = value =>
    assert.notEqual(vm.vm['native-call2'](scalarEql, value, scalarExpected), null);
  for (const [arity, worker] of scalarWorkers.entries()) {
    const exact = vm.vm[`native-ieee${arity}`];
    const pack = vm.vm[`native-args${arity}`];
    const operands = [null, 7, pair, elements[0]].slice(0, arity);
    for (const index of operands.keys())
      for (const invalid of [foreign, packets.empty()])
        rejectPacketOperation(() => pack(...operands.with(index, invalid)));
    // Every exact call checks even ignored operands before dispatch.
    for (const flags of [-1, 3, 4])
      rejectPacketOperation(() => exact(worker, ...operands, flags));
    for (const index of operands.keys())
      rejectPacketOperation(() => exact(worker, ...operands.with(index, packets.empty()), 1));
    checkScalarResult(exact(worker, ...operands, 1));
    checkScalarResult(exact(worker, ...operands, 2));
    vm.vm['native-return-counted8'](1, 2, 3, 4, 5, null, null, null, 5);
    const group = vm.javascript.list(exact(worker, ...operands, 0), value => value);
    assert.equal(group.length, 1);
    checkScalarResult(group[0]);
    const packet = pack(...operands);
    vm.vm['native-check-arguments'](packet, arity, arity);
    assert.equal(vm.vm['native-argument-present'](packet, arity), null);
    for (const [index, value] of operands.entries()) {
      rejectPacketOperation(() => vm.vm['native-argument-set'](packet, index, 1));
      assert.ok(vm.vm['native-argument-present'](packet, index));
      assert.equal(vm.vm['native-argument'](packet, index), value);
    }
    // A caller can mutate even a complete packet through a separate module.
    // Public entry must recheck the ignored slot without affecting another call.
    const entry = packetEntry(worker);
    const other = pack(...operands);
    assert.notEqual(packet, other);
    if (arity) {
      packets.set(packet, arity - 1, packets.empty());
      rejectPacketOperation(() => vm.vm['native-primary-call'](null, worker, packet));
      rejectPacketOperation(() => entry(worker, packet));
    }
    const wrongSize = arity ? packets.empty() : packets.make(null, null);
    rejectPacketOperation(() => entry(worker, wrongSize));
    checkScalarResult(entry(worker, other));
    checkScalarResult(entry(worker, operands.reduceRight((tail, x) => vm.vm['native-cons'](x, tail), null)));
    checkScalarResult(vm.vm['native-primary-call'](null, worker, other));
    const call = (function_, args) => vm.vm[`native-call${arity}`](function_, ...args);
    const tail = (function_, args) => vm.vm[`native-tail-call${arity}`](function_, ...args);
    const valid = Array(arity).fill(null);
    checkScalarResult(call(worker, valid));
    const validTail = tail(scalarList, valid);
    vm.vm['native-check-arguments'](validTail, arity, arity);
    valid.forEach((value, index) => assert.equal(vm.vm['native-argument'](validTail, index), value));
    for (const invalid of [foreign, packets.empty()]) {
      rejectPacketOperation(() => call(invalid, valid));
      rejectPacketOperation(() => tail(invalid, valid));
      for (let index = 0; index < arity; index++) {
        const args = valid.with(index, invalid);
        rejectPacketOperation(() => call(worker, args));
        rejectPacketOperation(() => call(scalarList, args));
        rejectPacketOperation(() => tail(worker, args));
        rejectPacketOperation(() => tail(scalarList, args));
      }
    }
    checkScalarResult(call(worker, valid));
  }
  for (const name of ['native-tail-enter', 'native-tail-direct']) {
    for (const invalid of [foreign, packets.empty()])
      rejectPacketOperation(() => vm.vm[name](invalid));
  }
  console.log('Soundness: scalar and fixed tail calls reject malformed functions and ignored operands with recovery.');
  check('(check-wide-native-calls)');
  const wideWorker = packetFunction('(make-soundness-last-argument 16)');
  const wideCall = (args, flags) => vm.vm['native-wide-call'](wideWorker, ...args, flags);
  const wideArgs = [...Array(15).fill(null), elements[0]];
  for (const flags of [16 | 32, 16 | 64]) {
    assert.equal(wideCall(wideArgs, flags), elements[0]);
    for (const invalid of [foreign, packets.empty()]) {
      for (const index of [0, 14, 15])
        rejectPacketOperation(() => wideCall(wideArgs.with(index, invalid), flags));
    }
    assert.equal(wideCall(wideArgs, flags), elements[0]);
  }
  rejectPacketOperation(() => wideCall(wideArgs, 17));
  console.log('Soundness: wide direct and packet calls preserve tail calls, values, checked operands and arity recovery.');
  // Fixed transport keeps ordinary checking and complete values even when
  // its actual callee misses the native-worker path.
  const knownCall = (function_, args, primary = false) => vm.vm['native-fixed-call'](
    function_, ...Array.from({length: 4}, (_, index) => args[index] ?? null),
    args.length | (primary ? 8 : 0));
  const knownWorker = packetFunction(`(compile-native '(lambda (function value)
    (declare (optimize (debug 1) (safety 1))) (funcall function value)))`);
  const manyValues = packetFunction('(lambda (value) (values value nil :third 4 5 6 7 8 9))');
  const noValues = packetFunction('(lambda (value) (declare (ignore value)) (values))');
  const fallback = packetFunction('(lambda (left right) (values left right))');
  for (const [function_, args, expected] of [
    [knownWorker, [manyValues, elements[0]], [elements[0], null]],
    [knownWorker, [noValues, elements[0]], []],
    [fallback, elements, elements],
  ]) {
    const result = knownCall(function_, args);
    expected.forEach((value, index) => assert.equal(vm.vm['native-argument'](result, index), value));
    if (!expected.length) assert.equal(result, null);
    assert.equal(knownCall(function_, args, true), expected[0] ?? null);
  }
  const completeKnownValues = knownCall(knownWorker, [manyValues, elements[0]]);
  vm.vm['native-check-arguments'](completeKnownValues, 9, 9);
  for (const flags of [-1, 5, 7, 13, 0x7fffffff])
    rejectPacketOperation(() => vm.vm['native-fixed-call'](knownWorker, null, null, null, null, flags));
  for (const invalid of [foreign, packets.empty()]) {
    for (let index = 0; index < 5; index++) {
      const operands = [knownWorker, manyValues, elements[0], null, null];
      operands[index] = invalid;
      rejectPacketOperation(() => vm.vm['native-fixed-call'](...operands, 2));
    }
  }
  rejectPacketOperation(() => knownCall(knownWorker, [manyValues]));
  rejectPacketOperation(() => knownCall(null, []));
  assert.equal(knownCall(knownWorker, [manyValues, elements[0]], true), elements[0]);
  console.log('Soundness: fixed native transport checks ingress, retains complete values and recovers from fallback errors.');
  {
    const make = packetFunction("#'make-instance");
    const record = rank1Value("(find-class 'soundness-constructor-callback::site-record)");
    const key = rank1Value(':p');
    const payload = packetFunction("(lambda (object) (slot-value object 'soundness-constructor-callback::payload))");
    const hint = 128;
    for (const [width, arity, primary] of [[4, 3, 8], [16, 15, 32]]) {
      const call = vm.vm[width === 4 ? 'native-fixed-call' : 'native-wide-call'];
      const args = Array.from({length: width}, (_, i) =>
        i === 0 ? record : i >= arity ? null : i % 2 ? key : scalarExpected);
      const flags = hint | primary | arity;
      const construct = () => checkScalarResult(vm.vm['native-call1'](payload, call(make, ...args, flags)));
      for (let i = 0; i < 3; i++) construct();
      for (const invalid of [foreign, rank1Private]) {
        // A later duplicate value and an unused padding lane still cross the raw boundary.
        for (const index of [arity - 1, width - 1])
          rejectPacketOperation(() => call(make, ...args.with(index, invalid), flags));
      }
      // LIST accepts these argument counts, so it cannot hide a guard that accepted bad flags.
      for (const bad of [hint | arity, hint | primary | (arity - 1), flags | 256])
        rejectPacketOperation(() => call(scalarList, ...args, bad));
      if (width === 16)
        rejectPacketOperation(() => call(scalarList, ...args, hint | 64 | arity));
      construct();
    }
  }
  // A loader proof belongs to one actual code object. Image constructors
  // cannot restore authority from an integer supplied by a saved payload.
  evaluate(`(defgeneric soundness-fixed-dispatch (function value))
    (defvar *soundness-fixed-dispatch-events* nil)
    (funcall (compile-native '(lambda ()
      (defmethod soundness-wrapper-receiver ((object generic-function)) object)
      (defmethod soundness-fixed-dispatch ((function t) value)
        (declare (optimize (debug 1))) (funcall function value))
      (defmethod soundness-fixed-dispatch :before ((function function) value)
        (declare (ignore function value)) (push :before *soundness-fixed-dispatch-events*))
      (defmethod soundness-fixed-dispatch :after ((function function) value)
        (declare (ignore function value)) (push :after *soundness-fixed-dispatch-events*))))) (values)`);
  const knownGeneric = packetFunction("#'soundness-fixed-dispatch");
  for (const callback of [manyValues, noValues, manyValues]) {
    evaluate('(setq *soundness-fixed-dispatch-events* nil) (values)');
    const values = knownCall(knownGeneric, [callback, elements[0]]);
    if (callback === noValues) assert.equal(values, null);
    else {
      vm.vm['native-check-arguments'](values, 9, 9);
      assert.equal(vm.vm['native-argument'](values, 0), elements[0]);
    }
    check("(equal *soundness-fixed-dispatch-events* '(:after :before))");
  }
  // A warmed primary call must still check a non-dispatch argument before
  // any qualifier runs, even when the callback ignores that argument.
  {
    const operand = publicVectors.make(1, null);
    const invoke = () => call2(knownGeneric, noValues, operand);
    evaluate('(setq *soundness-fixed-dispatch-events* nil) (values)');
    assert.equal(invoke(), null);
    try {
      publicVectors.set(operand, privateArray);
      rejectPacketOperation(invoke);
    } finally {publicVectors.set(operand, null);}
    check("(equal *soundness-fixed-dispatch-events* '(:after :before))");
    assert.equal(invoke(), null);
    check("(equal *soundness-fixed-dispatch-events* '(:after :before :after :before))");
  }
  // Serialized metadata remains boundary data even when its function carries
  // a generic dispatch code. Restore the same object after each rejection.
  const genericFields = coreFields(knownGeneric);
  // The wrapper's A field backs ordinary slots. Its B field carries the
  // private state that the checked dispatcher must validate.
  const genericStorage = 4, genericMetadata = 5;
  assert.equal(genericFields.signature[genericStorage], 'R');
  assert.equal(genericFields.signature[genericMetadata], 'R');
  const setGenericField = (slot, replacement) => vm.vm[`core-set:${genericFields.type}`](knownGeneric,
    ...genericFields.values.map((value, index) => index === slot ? replacement : value)
      .filter((_, index) => genericFields.signature[index] !== genericFields.signature[index].toLowerCase()));
  // Dispatch on the wrapper itself. Its backing instance can change even
  // while the same method and argument class are warm.
  const receive = packetFunction("#'soundness-wrapper-receiver");
  for (let i = 0; i < 8; i++) assert.equal(call1(receive, knownGeneric), knownGeneric);
  for (const invalid of [null, integerOne, packets.empty()]) {
    try {
      setGenericField(genericStorage, invalid);
      rejectPacketOperation(() => call1(receive, knownGeneric));
    } finally {setGenericField(genericStorage, genericFields.values[genericStorage]);}
    assert.equal(call1(receive, knownGeneric), knownGeneric);
  }
  const setGenericMetadata = metadata => setGenericField(genericMetadata, metadata);
  try {
    for (const invalid of [null, elements[0], integerOne, packets.empty()]) {
      setGenericMetadata(invalid);
      rejectPacketOperation(() => knownCall(knownGeneric, [manyValues, elements[0]]));
      setGenericMetadata(genericFields.values[genericMetadata]);
      assert.equal(knownCall(knownGeneric, [manyValues, elements[0]], true), elements[0]);
    }
  } finally {setGenericMetadata(genericFields.values[genericMetadata]);}
  console.log('Soundness: fixed generic calls retain effective-method values, effects and checked metadata recovery.');
  const captureIEEE = (fn, ...args) =>
    vm.vm['native-ieee-captured'](fn, ...args, ...Array(4 - args.length).fill(null), args.length);
  let entryHook;
  vm.javascript.imports['soundness-entry'] = {service() { entryHook(); }};
  evaluate('(js:define-import soundness-entry-service ("soundness-entry" "service") () :void) (values)');
  const acrossEntryInterrupt = (service, call, ...more) => {
    const services = [service, ...more];
    let deliveries = 0;
    entryHook = () => { services[deliveries++](); };
    evaluate(`(let* ((primitive (symbol-function (compiler-primitive 10 1 "%%THREAD")))
                     (thread (funcall primitive 0 nil nil)))
      (funcall primitive 16 nil nil)
      (dotimes (i ${services.length}) (funcall primitive 12 thread #'soundness-entry-service))
      (funcall primitive 13 0 nil)
      (values))`);
    assert.equal(deliveries, 0);
    vm.vm['thread-enter'](0);
    vm.vm['thread-main-state'](0);
    vm.vm['thread-active'].value = 1;
    try {
      const result = call();
      assert.equal(deliveries, services.length, 'The call delivers its pending interrupts.');
      return result;
    } finally {
      vm.vm['thread-active'].value = 0;
      vm.vm['thread-save']();
      vm.vm['thread-main-state'](1);
      entryHook = undefined;
    }
  };
  {
    // Private slots still refer to shared objects. Invalidate an ignored
    // vector before dispatch or at the computed call's second checkpoint.
    const worker = packetFunction('(make-soundness-last-argument 17)');
    const vector = publicVectors.make(1, null);
    const slots = [...Array(15).fill(null), vector, elements[0], ...Array(15).fill(null)];
    const prepare = (count = 17) => vm.vm['native-prepare32'](count, ...slots);
    const invoke = (key = prepare()) => vm.vm['native-prepared-call'](worker, key, 5);
    assert.equal(invoke(), elements[0]);
    rejectPacketOperation(() => invoke(prepare(18)));
    assert.equal(invoke(), elements[0]);
    let changed;
    const invalidate = () => {
      publicVectors.set(vector, packets.empty());
      changed = true;
    };
    const delayed = () => {
      const key = prepare();
      invalidate();
      return invoke(key);
    };
    for (const attempt of [delayed, () => acrossEntryInterrupt(() => {}, invoke, invalidate)]) {
      changed = false;
      try {
        rejectPacketOperation(attempt);
        assert.ok(changed);
      } finally {publicVectors.set(vector, null);}
      assert.equal(invoke(), elements[0]);
    }
  }
  {
    const reader = packetFunction("#'soundness-cell-data");
    const writer = packetFunction("(fdefinition '(setf soundness-cell-data))");
    const cell = rank1Value('(soundness-cell)');
    const read = vm.vm['native-ieee1'], write = vm.vm['native-ieee2'];
    const tailRead = vm.vm['native-tail-call1'], tailWrite = vm.vm['native-tail-call2'];
    const checkResult = (value, flags, expected) => {
      if (flags) return assert.equal(value, expected);
      const group = vm.javascript.list(value, item => item);
      assert.equal(group.length, 1);
      assert.equal(group[0], expected);
    };
    const store = value => vm.vm['native-call2'](writer, value, cell);
    const [first, second, , , count] = vm.vm['native-call-captured1'](reader, cell);
    assert.equal(count, 2);
    assert.equal(first, null);
    assert.equal(second, cell);
    assert.deepEqual(captureIEEE(reader, cell), [null, cell, null, null, 2]);
    // Change the slot at the application checkpoint after call entry.
    // A speculative read would see NIL and an early write would be lost.
    for (const flags of [0, 1, 2, 'tail']) {
      const loadSlot = () => flags === 'tail' ? tailRead(reader, cell) : read(reader, cell, flags);
      const saveSlot = value => flags === 'tail' ? tailWrite(writer, value, cell) : write(writer, value, cell, flags);
      store(null);
      checkResult(acrossEntryInterrupt(() => {}, loadSlot,
        () => store(elements[0])), flags, elements[0]);
      checkResult(acrossEntryInterrupt(() => {}, () => saveSlot(null),
        () => store(pair)), flags, null);
      assert.equal(knownCall(reader, [cell], true), null);
      checkResult(saveSlot(elements[0]), flags, elements[0]);
      checkResult(loadSlot(), flags, elements[0]);
    }
    for (const invalid of [foreign, privateArray]) {
      rejectPacketOperation(() => tailRead(reader, invalid));
      rejectPacketOperation(() => tailWrite(writer, invalid, cell));
      rejectPacketOperation(() => tailWrite(writer, null, invalid));
      assert.equal(tailRead(reader, cell), elements[0]);
    }
    rejectPacketOperation(() => read(writer, cell, 1));
    rejectPacketOperation(() => write(reader, cell, null, 0));
    rejectPacketOperation(() => knownCall(writer, [rank1Private, cell]));
    assert.equal(read(reader, cell, 1), elements[0]);
    assert.equal(knownCall(writer, [null, cell], true), null);
    assert.deepEqual(vm.vm['native-call-values1'](reader, cell), [null, null, null, null, 1]);
  }
  const provedRoot = packetFunction(`(compile-native '(lambda (x)
    (declare (optimize (debug 1))) x) :name 'soundness-proof-replay)`);
  const checkedRoot = packetFunction(`(compile-native '(lambda (x)
    (declare (inline car) (optimize (debug 1) (safety 1))) (car x)))`);
  const provedFields = coreFields(provedRoot), checkedFields = coreFields(checkedRoot);
  const directSlot = directSlotOf(provedFields);
  const provedCode = provedFields.values[directSlot];
  const codeFields = coreFields(provedCode);
  const codeEntry = codeFields.signature.indexOf('e'), proofSlot = codeEntry + 1;
  const cloneFields = codeFields.values.slice();
  cloneFields[codeEntry] = coreFields(checkedFields.values[directSlot]).values[codeEntry];
  cloneFields[proofSlot] = 0x7fffffff;
  const clonedCode = vm.vm[`core-new:${codeFields.type}`](...cloneFields.filter((_, index) =>
    codeFields.signature[index] === codeFields.signature[index].toLowerCase()));
  assert.equal(coreFields(provedCode).values[proofSlot], 0, 'Saving strips the process-local proof hint.');
  assert.equal(coreFields(clonedCode).values[proofSlot], 0, 'Restoring ignores a supplied proof hint.');
  const setDirect = (direct, target = provedRoot) => replaceDirect(vm, target, direct);
  // A queued interrupt replaces an audited identity worker with CAR on
  // the same held function. Use the live attachment after service returns.
  const heldPair = vm.vm['native-cons'](elements[0], null);
  const callHeld = () => vm.vm['native-call1'](provedRoot, heldPair);
  assert.equal(callHeld(), heldPair);
  try {
    assert.equal(acrossEntryInterrupt(() => setDirect(clonedCode), callHeld), elements[0]);
    setDirect(provedCode);
    assert.equal(acrossEntryInterrupt(() => setDirect(clonedCode),
      () => vm.vm['native-ieee1'](provedRoot, heldPair, 1)), elements[0]);
  } finally {setDirect(provedCode);}
  assert.equal(callHeld(), heldPair);
  try {
    setDirect(clonedCode);
    for (const invoke of [() => vm.vm['native-call1'](provedRoot, elements[0]),
      () => vm.vm['native-ieee1'](provedRoot, elements[0], 1),
      () => knownCall(provedRoot, [elements[0]])]) {
      assert.throws(() => {
        try {invoke();}
        catch (cause) {
          assert.ok(cause instanceof WebAssembly.Exception);
          throw vm.failure(cause);
        }
      }, error => /SOUNDNESS-PROOF-REPLAY/.test(error.backtrace ?? ''));
    }
  } finally {setDirect(provedCode);}
  assert.equal(vm.vm['native-call1'](provedRoot, elements[0]), elements[0]);
  // An ordinary attached worker has no executable result proof. Reject
  // foreign references and private packets within its dynamic/frame owner.
  const rawResult = new WebAssembly.Global({value: 'externref', mutable: true}, null);
  const rawEntries = new WebAssembly.Instance(new WebAssembly.Module(Uint8Array.from([
    0, 97, 115, 109, 1, 0, 0, 0,
    ...section(1, [2, 0x60, 2, 0x6f, 0x6f, 1, 0x6f,
      0x60, 5, ...Array(5).fill(0x6f), 1, 0x6f]),
    ...section(2, [1, 1, 109, 5, 118, 97, 108, 117, 101, 3, 0x6f, 1]),
    ...section(3, [3, 0, 1, 1]),
    ...section(7, [3, 5, 101, 110, 116, 114, 121, 0, 0,
      6, 100, 105, 114, 101, 99, 116, 0, 1, 5, ...new TextEncoder().encode('first'), 0, 2]),
    ...section(10, [3, ...body([0xd0, 0x6f, 0x0b]), ...body([0x23, 0, 0x0b]),
      ...body([0x20, 1, 0x0b])]),
  ])), {m: {value: rawResult}}).exports;
  const uncheckedResult = vm.vm['native-attach-direct-root'](
    vm.vm['core-native-function'](rawEntries.entry, null, null, 0, null), rawEntries.direct, 1);
  // Changing the arity within the same padded worker signature must select
  // the new attachment. A usage change on one closure must spare its sibling.
  const copied = vm.vm['native-attach-direct-root'](uncheckedResult, rawEntries.first, 2);
  const sibling = vm.vm['native-attach-direct-root'](uncheckedResult, rawEntries.first, 2);
  const args = packets.make(...elements);
  const pending = rank1Clone(copied, fields => {fields[directSlot] = null;});
  for (const invalid of [-1, 4])
    rejectPacketOperation(() => vm.vm['native-attach-direct-usage'](pending, rawEntries.direct, invalid));
  assert.equal(vm.vm['native-attach-direct-usage'](pending, rawEntries.first, 1), pending);
  // The worker ignores its second operand, but the packet must still supply
  // a valid Lisp value there.
  const invokePending = packet => vm.vm['native-shared-entry'](pending, packet);
  packets.set(args, 1, packets.empty());
  rejectPacketOperation(() => invokePending(args));
  packets.set(args, 1, elements[1]);
  rejectPacketOperation(() => invokePending(packets.empty()));
  for (const malformed of [vm.vm['native-list2'](elements[0], packets.empty()),
    vm.vm['native-cons2'](...elements, integerOne)])
    rejectPacketOperation(() => invokePending(malformed));
  assert.equal(invokePending(vm.vm['native-list2'](...elements)), elements[0]);
  assert.equal(invokePending(args), elements[0]);
  // Keep the vector shared. A private array must fail in either slot,
  // including a skipped REST prefix and a masked-off worker argument.
  {
    const vector = publicVectors.make(3, null);
    const set = vm.vm[`core-set:${vectorType}`];
    set(vector, 0, elements[0]);
    for (const index of elements.keys()) {
      set(vector, index, packets.empty());
      for (const operation of [
        () => vm.vm['native-ingress-arguments'](vector),
        () => vm.vm['native-check-arguments'](vector, 2, 2),
        () => vm.vm['native-argument-present'](vector, 1),
        () => vm.vm['native-rest-argument'](vector, 2),
        () => invokePending(vector),
        () => vm.vm['native-call-captured'](null, pending, vector),
      ]) rejectPacketOperation(operation);
      set(vector, index, elements[index]);
      assert.equal(vm.vm['native-ingress-arguments'](vector), vector);
      assert.equal(invokePending(vector), elements[0]);
      assert.deepEqual(vm.vm['native-call-captured'](null, pending, vector), [elements[0], null, null, null, 1]);
    }
    assert.ok(vm.vm['native-argument-present'](vector, 1), 'Supplied NIL is present.');
    assert.equal(vm.vm['native-argument-present'](vector, 2), null);
    assert.equal(vm.vm['native-argument-present'](emptyVector, 0), null);
    set(vector, 0, null);
    set(vector, 1, packets.empty());
    rejectPacketOperation(() => vm.vm['native-check-keywords'](vector, 0, null, 1));
    set(vector, 1, null);
    vm.vm['native-check-keywords'](vector, 0, null, 1);
  }
  assert.equal(vm.vm['native-call2'](copied, ...elements), elements[0]);
  assert.equal(vm.vm['native-set-argument-usage'](copied, 0), copied);
  assert.equal(vm.vm['native-shared-entry'](copied, args), null);
  assert.equal(vm.vm['native-shared-entry'](sibling, args), elements[0]);
  assert.equal(vm.vm['native-call1'](uncheckedResult, elements[0]), null);

  const makeCode = vm.vm['core-make-arity-code'];
  for (const invalid of [foreign, packets.empty(), coreFields(elements[0]).values[3]]) {
    rejectPacketOperation(() => makeCode(rawEntries.first, invalid, 1, 0));
    rejectPacketOperation(() => vm.vm['native-set-argument-usage'](invalid, 0));
    rejectPacketOperation(() => vm.vm['native-attach-direct-root'](invalid, rawEntries.first, 1));
  }
  assert.ok(makeCode(rawEntries.first, null, 1, 0));
  for (const encoded of [NaN, Infinity, -1, 2.5, 19]) {
    const bits = new BigInt64Array(new Float64Array([encoded]).buffer)[0];
    const malformed = rank1Clone(copied, fields => {fields[2] = bits;});
    rejectPacketOperation(() => vm.vm['native-attach-direct'](malformed, rawEntries.first));
    rejectPacketOperation(() => vm.vm['native-set-argument-usage'](malformed, 0));
    rejectPacketOperation(() => vm.vm['native-shared-entry'](malformed, args));
    rejectPacketOperation(() => vm.vm['core-intern-restored-arity'](malformed));
  }
  assert.equal(vm.vm['native-call2'](sibling, ...elements), elements[0]);
  // A descriptor for the correct signature but a different arity cannot be
  // restored onto this function or entered through the ordinary fallback.
  const mismatched = rank1Clone(sibling, fields => {
    fields[directSlot] = coreFields(uncheckedResult).values[directSlot];
  });
  rejectPacketOperation(() => vm.vm['core-intern-restored-arity'](mismatched));
  rejectPacketOperation(() => vm.vm['native-call2'](mismatched, ...elements));
  rejectPacketOperation(() => vm.vm['native-attach-direct-root'](
    vm.vm['core-native-function'](rawEntries.entry, null, null, 0, null), rawEntries.direct, 16));
  for (const invalid of [foreign, packets.empty()]) {
    for (const invoke of [() => vm.vm['native-call1'](uncheckedResult, null),
      () => vm.vm['native-call-values1'](uncheckedResult, null),
      () => knownCall(uncheckedResult, [null]),
      () => knownCall(uncheckedResult, [null], true)]) {
      rawResult.value = invalid;
      rejectPacketOperation(invoke);
      rawResult.value = elements[0];
      assert.deepEqual(vm.vm['native-call-values1'](uncheckedResult, null),
        [elements[0], null, null, null, 1]);
    }
  }
  for (const primary of elements) for (const stale of [
    () => vm.vm['native-return'](null),
    () => vm.vm['native-return3'](...Array(3).fill(elements[0])),
  ]) {
    stale();
    assert.deepEqual(vm.vm['native-call-values1'](provedRoot, primary),
      [primary, null, null, null, 1], 'An audited leaf normalizes zero or stale extra values to exactly one.');
  }
  rejectPacketOperation(() => vm.vm['core-native-attach-certified-root'](provedRoot,
    codeFields.values[codeEntry], 1));
  console.log('Soundness: executable authority is transient, bound to its owned code object and cannot replace an existing attachment.');

  // The same proved leaf remains an ordinary mutable function binding and
  // explicit object. Stronger caller debugging preserves caller ownership.
  check(`(let* ((saved (compile-native '(lambda (x)
        (declare (optimize (debug 1))) x)))
      (caller (compile-native '(lambda (function x)
        (declare (optimize (debug 2))) (values (funcall function x)))))
      (named (compile-native '(lambda (x)
        (declare (notinline soundness-proof-global) (optimize (debug 1)))
        (soundness-proof-global x))))
      (object (list :identity)))
    (unwind-protect
      (progn (setf (symbol-function 'soundness-proof-global) saved)
        (and (eq (funcall named object) object)
          (equal (multiple-value-list (funcall caller saved nil)) '(nil))
          (progn (setf (symbol-function 'soundness-proof-global)
                   (compile-native '(lambda (x) (values x :replacement))))
            (and (equal (multiple-value-list (funcall named object))
                        (list object :replacement))
              (eq (funcall caller saved object) object)))))
      (fmakunbound 'soundness-proof-global)))`);
  // Native name lookup reads the live binding cell, including
  // unbinding and first installation after an absent lookup. Exercise the
  // public raw boundary directly so compiler activity cannot hide stale hits.
  const lookupName = vm.vm['native-call0'](packetFunction("(lambda () 'soundness-live-lookup)"));
  const lookupAbsent = vm.vm['native-call0'](packetFunction("(lambda () 'soundness-absent-lookup)"));
  const lookupSet = packetFunction('(lambda (name function) (setf (fdefinition name) function))');
  const lookupUnset = packetFunction('(lambda (name) (fmakunbound name))');
  const lookupFunctions = [packetFunction('(lambda (x) (values x :original))'),
    packetFunction('(lambda (x) (values x :replacement))')];
  const lookup = name => vm.vm['native-function-reference'](name);
  const installLookup = (name, function_) => vm.vm['native-call2'](lookupSet, name, function_);
  try {
    installLookup(lookupName, lookupFunctions[0]);
    assert.equal(lookup(lookupName), lookupFunctions[0]);
    assert.equal(lookup(lookupName), lookupFunctions[0]);
    installLookup(lookupName, lookupFunctions[1]);
    assert.equal(lookup(lookupName), lookupFunctions[1], 'A warmed name observes replacement.');
    const fboundpCode = canonicalCode('fboundp');
    const bound = () => vm.vm['native-standard-call1'](fboundpCode, lookupName);
    assert.notEqual(bound(), null);
    assert.equal(acrossEntryInterrupt(() => {}, bound, () => vm.vm['native-call1'](lookupUnset, lookupName)),
      null, 'FBOUNDP observes unbinding at the application checkpoint.');
    rejectPacketOperation(() => lookup(lookupName));
    installLookup(lookupName, lookupFunctions[0]);
    assert.equal(lookup(lookupName), lookupFunctions[0]);
    rejectPacketOperation(() => lookup(lookupAbsent));
    installLookup(lookupAbsent, lookupFunctions[1]);
    assert.equal(lookup(lookupAbsent), lookupFunctions[1], 'An absent lookup cannot freeze an undefined binding.');
    for (const invalid of [foreign, packets.empty(), packets.make(...elements)]) {
      rejectPacketOperation(() => lookup(invalid));
      assert.equal(lookup(lookupName), lookupFunctions[0]);
    }
  } finally {
    vm.vm['native-call1'](lookupUnset, lookupName);
    vm.vm['native-call1'](lookupUnset, lookupAbsent);
  }
  console.log('Soundness: native name lookup observes warmed cell mutation and rejects malformed names with recovery.');
  // Exercise the scalar imports themselves: a compiled unknown-call driver
  // can choose full-value transport instead and miss these primary entries.
  const primarySymbol = vm.vm['native-call0'](packetFunction("(lambda () 'soundness-primary-designator)"));
  const primaryRebound = vm.vm['native-call0'](packetFunction('(lambda () :rebound)'));
  const primaryIdentity = packetFunction("#'identity");
  try {
    for (const arity of [1, 2, 3, 4]) {
      const parameters = ['a', 'b', 'c', 'd'].slice(0, arity);
      const original = packetFunction(`(compile-native '(lambda (${parameters.join(' ')})
        (declare (optimize (debug 1) (safety 1)) ${arity > 1 ? `(ignore ${parameters.slice(1).join(' ')})` : ''})
        (values a nil :original)))`);
      const replacement = packetFunction(`(compile-native '(lambda (${parameters.join(' ')})
        (declare (ignore ${parameters.join(' ')}) (optimize (debug 1) (safety 1)))
        (values :rebound nil :replacement)))`);
      const arguments_ = Array(arity).fill(elements[0]);
      const invoke = () => vm.vm[`native-call${arity}`](primarySymbol, ...arguments_);
      installLookup(primarySymbol, original);
      assert.equal(invoke(), elements[0]);
      assert.equal(invoke(), elements[0]);
      installLookup(primarySymbol, replacement);
      assert.equal(invoke(), primaryRebound, 'A warmed scalar symbol call selects its current native binding.');
      assert.equal(vm.vm[`native-call${arity}`](original, ...arguments_), elements[0],
        'The saved callable retains its own identity after rebinding.');
      if (arity === 2) {
        // The snapshot owns its slots. The first interrupt can still
        // invalidate a shared object. The raw callee ignores the packet,
        // so its own checks cannot mask a missing ingress check.
        const sink = vm.vm['core-native-function'](rawEntries.entry, null, null, 0, null);
        const vector = publicVectors.make(1, null);
        const packet = packets.make(elements[0], vector);
        const expected = vm.javascript.list(vm.vm['native-call'](null, replacement, packet), value => value);
        // Recheck a shared referent after CALL and resolve the symbol only after APPLY.
        const collect = () => captureIEEE(primarySymbol, elements[0], vector);
        installLookup(primarySymbol, sink);
        let invalidated = false;
        try {
          rejectPacketOperation(() => acrossEntryInterrupt(() => {
            publicVectors.set(vector, packets.empty());
            invalidated = true;
          }, collect));
          assert.ok(invalidated);
        } finally {publicVectors.set(vector, null);}
        installLookup(primarySymbol, original);
        assert.equal(collect()[0], elements[0]);
        const group = acrossEntryInterrupt(() => {}, collect,
          () => installLookup(primarySymbol, replacement));
        assert.equal(group[4], 3);
        for (const [index, item] of expected.entries()) assert.equal(group[index], item);
        assert.equal(captureIEEE(original, elements[0], vector)[0], elements[0]);
        for (const computed of [
          flags => vm.vm['native-ieee2'](primarySymbol, elements[0], vector, flags),
          flags => vm.vm['native-ieee-call'](primarySymbol, packet, 0, flags),
        ]) {
          installLookup(primarySymbol, sink);
          assert.equal(computed(1), null);
          let changed = false;
          rejectPacketOperation(() => acrossEntryInterrupt(() => {
            publicVectors.set(vector, packets.empty());
            changed = true;
          }, () => computed(1)));
          assert.ok(changed);
          publicVectors.set(vector, null);
          assert.equal(computed(1), null);
          installLookup(primarySymbol, original);
          assert.equal(computed(1), elements[0]);
          const result = acrossEntryInterrupt(() => {}, () => computed(0),
            () => installLookup(primarySymbol, replacement));
          const group = vm.javascript.list(result, value => value);
          assert.equal(group.length, 3);
          assert.equal(group[0], primaryRebound);
          assert.equal(group[1], null);
          assert.equal(group[2], expected[2]);
        }
      }
    }
    for (const [expression, expected] of [
      ["(compile-native '(lambda (x) (declare (ignore x)) (values)))", null],
      ["(compile-native '(lambda (x) (declare (ignore x)) (values nil)))", null],
      ['(lambda (x) (values x :interpreted))', elements[0]],
    ]) {
      installLookup(primarySymbol, packetFunction(expression));
      assert.equal(vm.vm['native-call1'](primarySymbol, elements[0]), expected);
    }
    installLookup(primarySymbol, primaryIdentity);
    assert.equal(vm.vm['native-call1'](primarySymbol, elements[0]), elements[0]);
    installLookup(primarySymbol, packetFunction("(compile-native '(lambda () :wrong-arity))"));
    rejectPacketOperation(() => vm.vm['native-call1'](primarySymbol, elements[0]));
    installLookup(primarySymbol, primaryIdentity);
    assert.equal(vm.vm['native-call1'](primarySymbol, elements[0]), elements[0]);
    vm.vm['native-call1'](lookupUnset, primarySymbol);
    rejectPacketOperation(() => vm.vm['native-call1'](primarySymbol, elements[0]));
    installLookup(primarySymbol, primaryIdentity);
    assert.equal(vm.vm['native-call1'](primarySymbol, elements[0]), elements[0]);
  } finally {vm.vm['native-call1'](lookupUnset, primarySymbol);}
  console.log('Soundness: scalar symbol entries retain live native bindings, primary demand and fallback recovery.');
  // Canonical cons layouts do not authenticate their children. Function-name
  // admission checks the bounded (SETF symbol) grammar before reading tags.
  const setterName = vm.vm['native-call0'](packetFunction("(lambda () '(setf soundness-shaped-lookup))"));
  const setfSymbol = vm.vm['native-argument'](setterName, 0);
  const targetSymbol = vm.vm['native-argument'](setterName, 1);
  const digits = coreFields(elements[0]).values[3];
  assert.ok(digits);
  const literalPool = vm.vm['native-call0'](packetFunction(
    "(lambda () (vector '(setf soundness-shaped-lookup) 23))"));
  const literalOwner = pool => vm.vm['core-native-function'](rawEntries.entry, pool, null, 0, null);
  const lookupStandard = vm.vm['native-literal-standard-function'];
  {
    const read = vm.vm['native-literal'];
    // The hash trailer must be valid even for an in-range read, and is
    // never itself a literal.
    const pool = publicVectors.make(2, 1), owner = literalOwner(pool);
    publicVectors.set(pool, elements[0]);
    assert.equal(read(owner, 0), elements[0]);
    for (const index of [-1, 1]) rejectPacketOperation(() => read(owner, index));
    rejectPacketOperation(() => read(literalOwner(publicVectors.make(2, 0)), 0));
    publicVectors.set(pool, digits);
    rejectPacketOperation(() => read(owner, 0));
    publicVectors.set(pool, null);
    assert.equal(read(owner, 0), null);
  }
  {
    const read = vm.vm['native-literal-symbol-read'], write = vm.vm['native-literal-symbol-write'];
    const pool = vm.vm['native-call0'](packetFunction('(lambda () (vector (make-symbol "A") (make-symbol "B")))'));
    const owner = literalOwner(pool), setSlot = vm.vm[`core-set:${vectorType}`];
    const name = vm.vm['native-literal'](owner, 0);
    const other = vm.vm['native-literal'](owner, 1);
    assert.equal(write(owner, 0, elements[0]), elements[0]);
    assert.equal(write(owner, 1, null), null);
    for (const invalid of [foreign, digits, literalOwner(digits), ...invalidVectors.map(literalOwner)]) {
      rejectPacketOperation(() => read(invalid, 0));
      rejectPacketOperation(() => write(invalid, 0, null));
    }
    for (const index of [-1, 2]) {
      rejectPacketOperation(() => read(owner, index));
      rejectPacketOperation(() => write(owner, index, null));
    }
    for (const invalid of [foreign, digits, packets.empty()]) {
      rejectPacketOperation(() => write(owner, 0, invalid));
      assert.equal(read(owner, 0), elements[0]);
    }
    const literal = () => vm.vm['native-literal'](owner, 0);
    for (const invalid of [digits, ...invalidVectors, rank1FalseHeaders[0], rank1BrokenBits, 42]) {
      setSlot(pool, 0, invalid);
      const expected = rejectPacketOperation(() => vm.vm['native-global-read'](literal()));
      assert.equal(rejectPacketOperation(() => read(owner, 0)), expected);
      assert.equal(rejectPacketOperation(() => write(owner, 0, null)), expected);
      assert.equal(rejectPacketOperation(() => lookupStandard(owner, 0)),
        rejectPacketOperation(() => vm.vm['native-standard-function-reference'](literal())));
    }
    setSlot(pool, 0, other);
    assert.equal(read(owner, 0), null);
    assert.equal(write(owner, 0, 17), 17);
    assert.equal(read(owner, 1), 17);
    setSlot(pool, 0, name);
    assert.equal(read(owner, 0), elements[0]);
  }
  const lookupLiteral = vm.vm['native-literal-function'];
  const callLiteral = vm.vm['native-literal-call1-int64'];
  const named1 = vm.vm['native-named1'];
  const setterOwner = literalOwner(literalPool);
  const rejectLiteral = (owner, index) => {
    const expected = rejectPacketOperation(() => lookupLiteral(owner, index));
    rejectPacketOperation(() => lookupStandard(owner, index));
    rejectPacketOperation(() => callLiteral(owner, index, -23n));
    assert.equal(rejectPacketOperation(() => named1(owner, index, heldPair)), expected);
  };
  const checkLiteralRecovery = () => {
    assert.equal(lookupLiteral(setterOwner, 0), lookupFunctions[0]);
    assert.equal(lookupStandard(setterOwner, 0), lookupFunctions[0]);
    assert.equal(callLiteral(setterOwner, 0, -23n), -23);
    assert.equal(named1(setterOwner, 0, heldPair), heldPair);
  };
  try {
    installLookup(setterName, lookupFunctions[0]);
    const standardOwner = literalOwner(vm.vm['native-call0'](packetFunction(
      "(lambda () (vector 'car '(setf aref)))")));
    for (const index of [0, 1]) {
      const name = vm.vm['native-literal'](standardOwner, index);
      assert.equal(lookupStandard(standardOwner, index), vm.vm['native-standard-function-reference'](name));
    }
    for (const bits of [-(1n << 63n), -(1n << 30n) - 1n, -(1n << 30n),
      (1n << 30n) - 1n, 1n << 30n, (1n << 63n) - 1n]) {
      assert.equal(vm.javascript.integer(callLiteral(setterOwner, 0, bits)), bits);
    }
    for (const invalid of [packets.empty(), digits]) {
      for (const malformed of [
        vm.vm['native-cons'](invalid, vm.vm['native-cons'](targetSymbol, null)),
        vm.vm['native-cons'](setfSymbol, invalid),
        vm.vm['native-cons'](setfSymbol, vm.vm['native-cons'](invalid, null)),
        vm.vm['native-cons'](setfSymbol, vm.vm['native-cons'](targetSymbol, invalid)),
      ]) {
        rejectPacketOperation(() => lookup(malformed));
        assert.equal(lookup(setterName), lookupFunctions[0]);
      }
    }
    // A reserved kind on a real header must still signal malformed input
    // when the header is nested in either position of a SETF name.
    const malformedCode = rejectPacketOperation(() => lookup(privateArray));
    for (const badHeader of rank1FalseHeaders) {
      for (const name of [vm.vm['native-list2'](badHeader, targetSymbol),
                          vm.vm['native-list2'](setfSymbol, badHeader)]) {
        assert.equal(rejectPacketOperation(() => lookup(name)), malformedCode);
      }
      assert.equal(lookup(setterName), lookupFunctions[0]);
    }
    assert.equal(lookupLiteral(setterOwner, 0), lookupFunctions[0]);
    installLookup(setterName, lookupFunctions[1]);
    assert.equal(lookupLiteral(setterOwner, 0), lookupFunctions[1]);
    assert.equal(lookupStandard(setterOwner, 0), lookupFunctions[1]);
    vm.vm['native-call1'](lookupUnset, setterName);
    rejectLiteral(setterOwner, 0);
    assert.equal(rejectPacketOperation(() => named1(setterOwner, 0, foreign)),
      rejectPacketOperation(() => lookupLiteral(setterOwner, 0)), 'Lookup fails before argument admission.');
    installLookup(setterName, scalarWorkers[0]);
    rejectPacketOperation(() => named1(setterOwner, 0, heldPair));
    installLookup(setterName, lookupFunctions[0]);
    for (const invalid of [null, foreign, packets.empty(), digits, literalPool, literalOwner(digits)]) {
      rejectLiteral(invalid, 0);
      checkLiteralRecovery();
    }
    for (const index of [-1, 1, 2]) {
      rejectLiteral(setterOwner, index);
      checkLiteralRecovery();
    }
    const setLiteral = vm.vm[`core-set:${vm.vm['core-object-type'](literalPool)}`];
    setLiteral(literalPool, 0, vm.vm['native-cons'](setfSymbol, packets.empty()));
    rejectLiteral(setterOwner, 0);
    setLiteral(literalPool, 0, setterName);
    checkLiteralRecovery();
    for (const invalid of [packets.empty(), digits]) {
      setLiteral(literalPool, 0, invalid);
      rejectLiteral(setterOwner, 0);
      rejectPacketOperation(() => vm.vm['native-argument'](literalPool, 0));
      setLiteral(literalPool, 0, setterName);
      assert.equal(vm.vm['native-argument'](literalPool, 0), setterName);
      checkLiteralRecovery();
    }
    // Hold the selected callable through service, but read its live attachment.
    // The old entry, new entry and rebound name give three distinct results.
    const savedResult = rawResult.value;
    try {
      rawResult.value = elements[0];
      for (const [arity, worker] of scalarWorkers.entries()) {
        const named = vm.vm[`native-named${arity}`], operands = Array(arity).fill(heldPair);
        const invoke = () => named(setterOwner, 0, ...operands);
        const attach = entry => vm.vm['native-attach-direct-root'](literalOwner(null), entry, arity);
        const held = attach(rawEntries.first);
        const changed = coreFields(attach(rawEntries.direct)).values[directSlot];
        installLookup(setterName, held);
        assert.equal(invoke(), operands[0] ?? null);
        assert.equal(acrossEntryInterrupt(() => {
          setDirect(changed, held);
          installLookup(setterName, worker);
        }, invoke), elements[0]);
        checkScalarResult(invoke());
        for (const index of operands.keys())
          rejectPacketOperation(() => named(setterOwner, 0, ...operands.with(index, privateArray)));
        checkScalarResult(invoke());
      }
    } finally {rawResult.value = savedResult;}
  } finally {vm.vm['native-call1'](lookupUnset, setterName);}
  console.log('Soundness: checked literal calls retain live SETF bindings, attachments, signed i64 and malformed-input recovery.');
  const applyArguments = vm.vm['native-cons'](elements[0], null);
  for (const mode of [0, 1, 2, 3]) {
    const result = vm.vm['native-apply-list'](provedRoot, applyArguments, mode);
    if (mode & 1) assert.equal(result, elements[0]);
    else assert.deepEqual(vm.javascript.list(result, value => value), [elements[0]]);
    for (const invalid of [foreign, packets.empty()]) {
      rejectPacketOperation(() => vm.vm['native-apply-list'](invalid, applyArguments, mode));
      rejectPacketOperation(() => vm.vm['native-apply-list'](provedRoot, invalid, mode));
    }
    rejectPacketOperation(() => vm.vm['native-apply-list'](provedRoot,
      vm.vm['native-cons'](elements[0], elements[0]), mode));
    assert.equal(vm.vm['native-apply-list'](provedRoot, applyArguments, mode | 1), elements[0]);
  }
  for (const mode of [-1, 4])
    rejectPacketOperation(() => vm.vm['native-apply-list'](provedRoot, applyArguments, mode));
  for (const invalid of [packets.empty(), digits, ...rank1FalseHeaders]) {
    const badTail = vm.vm['native-cons'](elements[0], invalid);
    const badElement = vm.vm['native-cons'](invalid, null);
    rejectPacketOperation(() => vm.vm['native-check-apply-list'](badTail));
    rejectPacketOperation(() => vm.vm['native-check-apply-list'](badElement));
    for (const mode of [0, 1, 2, 3]) {
      rejectPacketOperation(() => vm.vm['native-apply-list'](provedRoot, badTail, mode));
      rejectPacketOperation(() => vm.vm['native-apply-list'](provedRoot, badElement, mode));
      assert.equal(vm.vm['native-apply-list'](provedRoot, applyArguments, mode | 1), elements[0]);
    }
    rejectPacketOperation(() => vm.vm['native-argument'](badTail, 0));
    rejectPacketOperation(() => vm.vm['native-argument'](badElement, 0));
    assert.equal(vm.vm['native-argument'](applyArguments, 0), elements[0]);
    rejectPacketOperation(() => vm.vm['native-check-arguments'](badTail, 1, 1));
  }
  console.log('Soundness: APPLY list transport validates raw ingress and recovers in full and primary modes.');
  const ignoredOptional = packetFunction(`(compile-native '(lambda (&optional unused)
    (declare (ignore unused) (optimize (debug 0))) 1))`);
  const optionalEntry = packetEntry(ignoredOptional);
  const malformedOptional = vm.vm['native-cons'](digits, null);
  for (const call of [
    args => vm.vm['native-primary-call'](null, ignoredOptional, args),
    args => optionalEntry(ignoredOptional, args),
  ]) {
    rejectPacketOperation(() => call(malformedOptional));
    assert.equal(vm.javascript.integer(call(applyArguments)), 1n);
  }
  for (const terminal of [integerOne, elements[0]]) {
    const dotted = vm.vm['native-cons'](elements[0], terminal);
    vm.vm['native-check-arguments'](dotted, 1, -1);
    assert.equal(vm.vm['native-rest-argument'](dotted, 1), terminal);
    rejectPacketOperation(() => vm.vm['native-check-arguments'](dotted, 1, 1));
    vm.vm['native-check-arguments'](dotted, 1, -1);
    assert.equal(vm.vm['native-rest-argument'](dotted, 1), terminal);
  }
  // A raw binder can observe a private array in an unselected CAR. REST
  // returns a shared tail, so validate its contents before exposing it.
  vm.vm['native-check-apply-list'](null);
  for (const [length, path] of [[25, 2], [64, 3], [65, 2], [129, 3]]) {
    const last = path === 2 ? vm.vm['native-cons'](digits, null) : vm.vm['native-cons'](null, digits);
    let args = last;
    for (let i = 1; i < length; i++) args = vm.vm['native-cons'](elements[0], args);
    rejectPacketOperation(() => vm.vm['native-check-apply-list'](args));
    rejectPacketOperation(() => vm.vm['native-argument'](args, 0));
    rejectPacketOperation(() => vm.vm['native-rest-argument'](args, 1));
    vm.vm['native-set-list-path'](null, last, path);
    // A dotted integer tail is valid for REST but invalid for APPLY.
    vm.vm['native-set-list-path'](integerOne, last, 3);
    rejectPacketOperation(() => vm.vm['native-check-apply-list'](args));
    assert.equal(vm.vm['native-rest-argument'](args, length), integerOne);
    vm.vm['native-set-list-path'](null, last, 3);
    vm.vm['native-check-apply-list'](args);
    assert.equal(vm.vm['native-argument'](args, 0), elements[0]);
    assert.equal(vm.vm['native-rest-argument'](args, 1), vm.javascript.link(1, args));
  }
  // Private binder packets admit finite dotted spines, but cycles must fail
  // even when the requested slot occurs before the cycle. Repair the same
  // object to check that rejection leaves its storage and the runtime usable.
  for (const [length, entry] of [[1, 0], [3, 1], [4, 0], [65, 0], [128, 64], [137, 70]]) {
    const fixture = vm.javascript.link(0, vm.vm['native-call'](null,
      packetFunction(`(lambda ()
        (let* ((items (make-list ${length})) (end (last items)))
          (setf (cdr end) (nthcdr ${entry} items))
          (cons items (lambda () (setf (cdr end) nil) items))))`), packets.empty()));
    const cyclic = vm.javascript.link(0, fixture), repair = vm.javascript.link(1, fixture);
    for (const operation of [
      () => vm.vm['native-check-apply-list'](cyclic),
      () => vm.vm['native-argument'](cyclic, 0),
      () => vm.vm['native-argument-present'](cyclic, 0),
      () => vm.vm['native-rest-argument'](cyclic, 0),
      () => vm.vm['native-check-arguments'](cyclic, 0, -1),
    ]) rejectPacketOperation(operation);
    assert.equal(vm.javascript.link(0, vm.vm['native-call'](null, repair, packets.empty())), cyclic);
    vm.vm['native-check-apply-list'](cyclic);
    vm.vm['native-check-arguments'](cyclic, length, length);
    assert.deepEqual(vm.javascript.list(vm.vm['native-rest-argument'](cyclic, 0), value => value),
      Array(length).fill(null), 'Repair preserves every original argument slot.');
  }
  console.log('Soundness: private binder helpers reject circular spines and recover after in-place repair.');
  evaluate(`(defgeneric soundness-owned-next (a &optional b c d e &key marker))
    (funcall (compile-native '(lambda ()
      (defmethod soundness-owned-next ((a t) &optional b c d e &key marker)
        (declare (optimize (debug 0))) (values a b c d e marker))
      (defmethod soundness-owned-next ((a integer) &optional b c d e &key marker)
        (declare (optimize (debug 0)) (ignore b c d e marker))
        (setq a 999) (lambda () (call-next-method)))))) (values)`);
  const nextGeneric = packetFunction("#'soundness-owned-next");
  // JavaScript numbers become Lisp floats; dispatch must select the INTEGER
  // method that returns the escaped next-method closure.
  const originalFirst = vm.javascript.fromJS(1n), changedFirst = vm.javascript.fromJS(99n);
  const marker = vm.javascript.link(0,
    vm.vm['native-call'](null, packetFunction("(lambda () :marker)"), packets.empty()));
  const originalOperands = [originalFirst, null, vm.javascript.fromJS(3),
    vm.javascript.fromJS(4), vm.javascript.fromJS(5), marker, null];
  const nativePacketCalls = [
    (function_, args) => vm.vm['native-primary-call'](null, function_, args),
    (function_, args) => vm.javascript.link(0, vm.vm['native-call'](null, function_, args)),
    (function_, args) => vm.vm['native-call-captured'](null, function_, args)[0],
  ];
  // Use the synchronous callback entry so the foreign packet goes directly
  // through native ingress and the caller receives the primary value.
  const callSyncCallback = (function_, args) => vm.javascript.link(3, function_, args);
  for (const call of [
    ...nativePacketCalls,
    (function_, args) => vm.vm['native-tail-call'](function_, args),
    callSyncCallback,
  ]) {
    // Repeat the same call so the escaped context also comes from a warm
    // mode19-eligible cache path (one required dispatch position, wide call).
    let escaped, arguments_;
    for (let warm = 0; warm < 3; warm++) {
      arguments_ = packets.wide(...originalOperands);
      escaped = call(nextGeneric, arguments_);
    }
    packets.set(arguments_, 0, changedFirst);
    packets.set(arguments_, 1, elements[0]);
    const values = vm.vm['native-call'](null, escaped, packets.empty());
    assert.deepEqual(vm.javascript.list(values, value => value),
      [originalFirst, null, ...originalOperands.slice(2, 5), null],
      'Escaped CALL-NEXT-METHOD retains original argument slots and all values after foreign array mutation.');
    // Completion through the fill-once builder also supplies no ownership
    // authority: the canonical foreign mutator can still alias that storage.
    for (const operands of [originalOperands.slice(0, 4), originalOperands]) {
      const built = vm.vm['native-arguments'](operands.length);
      operands.forEach((value, index) => vm.vm['native-argument-set'](built, index, value));
      const builtEscaped = call(nextGeneric, built);
      packets.set(built, 0, changedFirst);
      packets.set(built, 3, changedFirst);
      assert.deepEqual(vm.javascript.list(vm.vm['native-call'](null, builtEscaped, packets.empty()), value => value),
        [originalFirst, null, operands[2], operands[3], operands[4] ?? null, null]);
    }
    rejectPacketOperation(() => call(nextGeneric, vm.vm['native-arguments'](1)));
  }
  const sharedOperand = vm.vm['native-cons'](originalFirst, null);
  const captured = vm.vm['native-cell'](originalFirst);
  {
    const readCapture = vm.vm['native-capture-cell'];
    const parent = literalOwner(null);
    const close = cell => vm.vm['native-close'](rawEntries.entry, parent, vm.vm['native-cons'](cell, null));
    const location = vm.vm['native-cell'](originalFirst);
    const owner = close(location);
    const capture = vm.vm['native-capture'];
    rejectPacketOperation(() => capture(foreign, 0));
    rejectPacketOperation(() => capture(owner, -1));
    const fromPacket = vm.vm['native-close'](rawEntries.entry, parent, packets.make(location, null));
    const closures = [owner, fromPacket];
    // Direct capture imports accept individual Lisp values. Their caller
    // cannot supply its own bank or bypass admission of an unused slot.
    for (const [name, make] of Object.entries(vm.vm)) {
      const match = /^native-close(\d+)$/u.exec(name);
      if (!match) continue;
      const fields = Array(Number(match[1])).fill(sharedOperand);
      fields[0] = location;
      for (const i of fields.keys()) {
        for (const bad of [digits, packets.empty(), foreign])
          rejectPacketOperation(() => make(rawEntries.entry, parent, ...fields.with(i, bad), 0));
      }
      rejectPacketOperation(() => make(rawEntries.direct, parent, ...fields, 0));
      rejectPacketOperation(() => make(rawEntries.entry, digits, ...fields, 0));
      for (const arity of [-2, 17])
        rejectPacketOperation(() => make(rawEntries.entry, parent, ...fields, arity));
      const fn = make(rawEntries.entry, parent, ...fields, -1);
      for (const [i, field] of fields.entries()) assert.equal(capture(fn, i), field);
      closures.push(fn);
    }
    for (const closure of closures) {
      const slots = coreFields(closure).values[5];
      const set = vm.vm[`core-set:${vm.vm['core-object-type'](slots)}`];
      assert.equal(capture(closure, 0), location);
      set(slots, 0, digits);
      rejectPacketOperation(() => capture(closure, 0));
      rejectPacketOperation(() => readCapture(closure, 0));
      set(slots, 0, location);
      assert.equal(readCapture(closure, 0), originalFirst);
    }
    // A cached child still requires a proper capture list on every call.
    const tail = vm.vm['native-cons'](location, null);
    const list = vm.vm['native-cons'](null, tail);
    const cached = () => vm.vm['native-close-cached'](rawEntries.entry, parent, list, 0, 0);
    assert.equal(capture(cached(), 0), null);
    vm.vm['native-set-list-path'](list, tail, 3);
    rejectPacketOperation(cached);
    vm.vm['native-set-list-path'](null, tail, 3);
    assert.equal(capture(cached(), 1), location);
    for (const invalid of [null, foreign, digits, parent, close(sharedOperand), close(emptyVector)]) {
      rejectPacketOperation(() => readCapture(invalid, 0));
    }
    for (const index of [-1, 0x7fffffff]) rejectPacketOperation(() => readCapture(owner, index));
    vm.vm[`core-set:${vectorType}`](location, 1, digits);
    rejectPacketOperation(() => readCapture(owner, 0));
    vm.vm[`core-set:${vectorType}`](location, 1, originalFirst);
    assert.equal(readCapture(owner, 0), originalFirst);
    vm.vm['native-cell-write'](location, changedFirst);
    assert.equal(capture(owner, 0), location);
    for (const closure of closures) assert.equal(readCapture(closure, 0), changedFirst);
  }
  for (const invalid of [null, sharedOperand, digits, emptyVector, ...invalidVectors]) {
    rejectPacketOperation(() => vm.vm['native-cell-read'](invalid));
    rejectPacketOperation(() => vm.vm['native-cell-write'](invalid, changedFirst));
  }
  rejectPacketOperation(() => vm.vm['native-cell-write'](captured, digits));
  assert.equal(vm.vm['native-cell-read'](captured), originalFirst);
  vm.vm[`core-set:${vectorType}`](captured, 1, digits);
  rejectPacketOperation(() => vm.vm['native-cell-read'](captured));
  rejectPacketOperation(() => vm.vm['native-cell-write'](captured, changedFirst));
  assert.equal(vm.vm[`core-read:${vectorType}`](captured, 1), digits);
  vm.vm[`core-set:${vectorType}`](captured, 1, originalFirst);
  assert.equal(vm.vm['native-cell-write'](captured, changedFirst), changedFirst);
  assert.equal(vm.vm['native-cell-read'](captured), changedFirst);
  const sharedPacket = packets.wide(originalFirst, sharedOperand, ...originalOperands.slice(2));
  const sharedEscaped = vm.vm['native-primary-call'](null, nextGeneric, sharedPacket);
  vm.vm['native-set-list-path'](changedFirst, sharedOperand, 2);
  const sharedValues = vm.javascript.list(vm.vm['native-call'](null, sharedEscaped, packets.empty()), value => value);
  assert.equal(sharedValues[1], sharedOperand, 'Snapshotting slots preserves referenced Lisp object identity.');
  assert.equal(vm.vm['native-primary'](sharedValues[1]), changedFirst,
    'Changes to an argument object remain visible through the original argument.');
  const changedClass = vm.javascript.makeText('new argument class');
  const callAcrossPacketInterrupt = (call, function_, packet) => {
    const result = acrossEntryInterrupt(() => {
      packets.set(packet, 0, changedClass);
      packets.set(packet, 1, changedFirst);
    }, () => call(function_, packet));
    assert.equal(vm.vm['native-argument'](packet, 0), changedClass);
    return result;
  };
  const packetOf = operands => {
    const packet = vm.vm['native-arguments'](operands.length);
    operands.forEach((value, i) => packets.set(packet, i, value));
    return packet;
  };
  {
    const ieee = vm.vm['native-ieee-call'];
    // Named IEEE calls must snapshot even small integer packets before service.
    const plus = canonicalCode('+'), divide = canonicalCode('/');
    const terms = packetOf([1, 2, 3, 4, 5, 6, 7, 8]);
    const sum = () => ieee(null, terms, plus, 1);
    // Both an entry miss and a fixed standard call can discard the designator.
    // Neither may skip checking that the incoming reference is a Lisp value.
    for (const invalid of [packets.empty(), ...rank1FalseHeaders]) {
      rejectPacketOperation(() => vm.vm['native-file-entry'](invalid, 0));
      rejectPacketOperation(() => ieee(invalid, terms, plus, 1));
    }
    assert.equal(vm.vm['native-file-entry'](pair, 0), null);
    assert.equal(sum(), 36);
    vm.vm['native-return2'](originalFirst, changedFirst);
    assert.deepEqual(vm.javascript.list(ieee(null, terms, plus, 0), value => value), [36]);
    assert.equal(acrossEntryInterrupt(() => packets.set(terms, 7, 9), sum), 36);
    assert.equal(sum(), 37);
    packets.set(terms, 7, packets.empty());
    rejectPacketOperation(sum);
    packets.set(terms, 7, vm.vm['native-int64'](1n << 40n));
    assert.equal(vm.javascript.integer(sum()), (1n << 40n) + 28n);
    // Both named and held arithmetic must own the complete packet before
    // service. The next call observes the replacement and its precision.
    const heldPlus = packetFunction("#'+");
    for (const held of [false, true]) {
      const inputs = packetOf([singleHalf, singleOne, rank1Value('2d0')]);
      const add = flags => ieee(held ? heldPlus : null, inputs, held ? 0 : plus, flags);
      const replace = () => packets.set(inputs, 2, 4);
      const value = held ? acrossEntryInterrupt(() => {}, () => add(1), replace)
        : acrossEntryInterrupt(replace, () => add(1));
      rank1Equal(value, rank1Value('3.5d0'));
      vm.vm['native-return2'](originalFirst, changedFirst);
      const values = vm.javascript.list(add(0), x => x);
      assert.equal(values.length, 1);
      rank1Equal(values[0], rank1Value('5.5f0'));
      for (const bad of [falseFloat, packets.empty()]) {
        packets.set(inputs, 2, bad);
        rejectPacketOperation(() => add(1));
      }
    }
    const factors = packetOf([120, 2, 3, 4, 0]);
    const quotient = () => ieee(null, factors, divide, 1);
    rejectPacketOperation(quotient);
    // A final fraction uses the original divisor even when entry service
    // replaces it. The next call observes the replacement.
    packets.set(factors, 4, -6);
    const fraction = rank1Value('-5/6');
    const divideAll = () => ieee(null, factors, divide, 0);
    vm.vm['native-return2'](originalFirst, changedFirst);
    for (const result of [divideAll(), acrossEntryInterrupt(() => packets.set(factors, 4, 5), divideAll)]) {
      const values = vm.javascript.list(result, value => value);
      assert.equal(values.length, 1);
      rank1Equal(values[0], fraction);
    }
    assert.equal(quotient(), 1);
    assert.equal(ieee(null, packetOf([1, 2, 3, 4, 5, 6, 7, 8, 9]), plus, 1), 45);
    const five = packetFunction('*soundness-packet-values*');
    const many = () => packetOf([heldPair, null, null, null, elements[0]]);
    const none = packetOf(Array(5).fill(null));
    for (const full of [packet => ieee(five, packet, 0, 0),
      packet => vm.vm['native-call'](null, five, packet)]) {
      const values = vm.javascript.list(full(many()), value => value);
      assert.equal(values.length, 3);
      assert.equal(values[0], elements[0]);
      assert.equal(values[1], null);
      assert.equal(values[2], heldPair);
      assert.equal(full(none), null);
    }
    assert.equal(ieee(five, none, 0, 1), null);
    assert.equal(vm.vm['native-call-captured'](null, five, none)[4], 0);
    // Both branches return one value, even a NIL primary after a call
    // that left zero values or a group with an overflow list.
    const choice = packetFunction('*soundness-packet-choice*');
    for (const [first, expected] of [[heldPair, null], [null, heldPair]]) {
      const inputs = packetOf([first, heldPair, null, null, null]);
      for (const seed of [
        () => vm.vm['native-return'](null),
        () => vm.vm['native-return-counted8'](1, 2, 3, 4, 5, null, null, null, 5),
      ]) {
        seed();
        assert.deepEqual(vm.vm['native-call-captured'](null, choice, inputs), [expected, null, null, null, 1]);
      }
    }
    // Exact calls must distinguish zero values from a NIL primary with more values.
    const four = packetFunction('*soundness-scalar-values*');
    const exact4 = (a, d, flags) => vm.vm['native-ieee4'](four, a, null, null, d, flags);
    for (const last of [null, elements[0]]) {
      const group = vm.javascript.list(exact4(heldPair, last, 0), value => value);
      assert.equal(group.length, 3);
      assert.equal(group[0], last);
      assert.equal(group[1], null);
      assert.equal(group[2], heldPair);
      assert.equal(exact4(heldPair, last, 1), last);
      assert.equal(exact4(null, last, 0), null);
      assert.equal(exact4(null, last, 1), null);
    }
    // The tail wrapper returns NIL even though its attached worker returns A.
    assert.equal(ieee(sibling, args, 0, 2), null);
    const badResult = vm.vm['native-attach-direct-root'](uncheckedResult, rawEntries.direct, 2);
    const exact = vm.vm['native-ieee2'];
    // Checked fixed arithmetic observes entry. A held rounding call also
    // observes application, whether it returns the pair or just the quotient.
    const lessCode = canonicalCode('<'), timesCode = canonicalCode('*');
    assert.notEqual(acrossEntryInterrupt(() => {}, () => callStandard2(lessCode, -7, 2)), null);
    assert.equal(vm.javascript.integer(acrossEntryInterrupt(() => {},
      () => vm.vm['native-ieee-binary'](timesCode, -1073741824, -1))), 1073741824n);
    const heldFloor = packetFunction("#'floor");
    rejectPacketOperation(() => exact(heldFloor, -7, 2, 3));
    rejectPacketOperation(() => exact(heldFloor, singleOne, tooWide, 1));
    rejectPacketOperation(() => exact(heldFloor, falseFloat, singleOne, 0));
    assert.deepEqual(acrossEntryInterrupt(() => {}, () => captureIEEE(heldFloor, -7, 2), () => {}),
      [-4, 1, null, null, 2]);
    rejectPacketOperation(() => captureIEEE(heldFloor, singleOne, tooWide));
    rejectPacketOperation(() => captureIEEE(heldFloor, falseFloat, singleOne));
    rejectPacketOperation(() => captureIEEE(mismatched, ...elements));
    rejectPacketOperation(() => captureIEEE(scalarWorkers[1], ...elements));
    rawResult.value = packets.empty();
    rejectPacketOperation(() => captureIEEE(badResult, ...elements));
    rawResult.value = elements[0];
    assert.deepEqual(captureIEEE(badResult, ...elements), [elements[0], null, null, null, 1]);
    try {
      assert.deepEqual(acrossEntryInterrupt(() => vm.vm['native-set-argument-usage'](copied, 2),
        () => captureIEEE(copied, ...elements), () => vm.vm['native-set-argument-usage'](copied, 1)),
        [elements[0], null, null, null, 1]);
    } finally {vm.vm['native-set-argument-usage'](copied, 0);}
    const pairOfValues = acrossEntryInterrupt(() => {}, () => exact(heldFloor, -7, 2, 0), () => {});
    assert.deepEqual(vm.javascript.list(pairOfValues, x => x), [-4, 1]);
    assert.equal(acrossEntryInterrupt(() => {}, () => exact(heldFloor, -7, 2, 1), () => {}), -4);
    for (const flags of [0, 1, 2]) {
      for (const invalid of [foreign, packets.empty(), digits]) {
        rejectPacketOperation(() => exact(invalid, ...elements, flags));
        rejectPacketOperation(() => exact(copied, elements[0], invalid, flags));
      }
    }
    assert.equal(exact(sibling, ...elements, 2), null);
    for (const flags of [0, 1]) {
      rejectPacketOperation(() => exact(mismatched, ...elements, flags));
      rejectPacketOperation(() => exact(scalarWorkers[1], ...elements, flags));
      rawResult.value = packets.empty();
      rejectPacketOperation(() => exact(badResult, ...elements, flags));
      rawResult.value = elements[0];
      const result = fn => {
        const value = exact(fn, ...elements, flags);
        if (flags) return value;
        const group = vm.javascript.list(value, item => item);
        assert.equal(group.length, 1);
        return group[0];
      };
      assert.equal(result(badResult), elements[0]);
      assert.equal(result(sibling), elements[0]);
      assert.equal(result(copied), null);
      // The application checkpoint can change usage again after call entry.
      try {
        assert.equal(acrossEntryInterrupt(() => vm.vm['native-set-argument-usage'](copied, 2),
          () => result(copied), () => vm.vm['native-set-argument-usage'](copied, 1)), elements[0]);
      } finally {vm.vm['native-set-argument-usage'](copied, 0);}
    }
    // APPLY reads the live list after its entry interrupt. The callee's
    // interrupt can change its usage mask but cannot replace a captured slot.
    const apply = packetFunction("#'apply");
    const tail = vm.vm['native-list2'](elements[0], null);
    const directApply = vm.vm['native-ieee-apply'];
    // Both the explicit prefix and the final list can be edited by their
    // owners. A captured VALUES group retains the original references.
    const valuesFunction = packetFunction("#'values");
    const source = vm.vm['native-list2'](elements[0], null);
    const outer = packetOf([valuesFunction, 1, null, 3, 4, source]);
    const captureSpread = () => vm.vm['native-call-captured'](null, apply, outer);
    const originalGroup = captureSpread();
    packets.set(outer, 4, 17);
    vm.vm['native-set-list-path'](23, source, 2);
    const projected = ([a, b, c, extra, n]) => {
      assert.equal(n, 6);
      return [a, b, c, ...[3, 4, 5].map(i => vm.vm['native-captured-result-ref'](extra, i, n))];
    };
    assert.deepEqual(projected(originalGroup), [1, null, 3, 4, elements[0], null]);
    assert.deepEqual(projected(captureSpread()), [1, null, 3, 17, 23, null]);
    for (const invoke of [captureSpread, () => vm.vm['native-tail-call'](apply, outer)]) {
      packets.set(outer, 4, packets.empty());
      rejectPacketOperation(invoke);
      packets.set(outer, 4, 17);
      packets.set(outer, 5, vm.vm['native-cons'](packets.empty(), null));
      rejectPacketOperation(invoke);
      packets.set(outer, 5, source);
      assert.deepEqual(projected(captureSpread()), [1, null, 3, 17, 23, null]);
    }
    // Both result modes must reject a private packet returned by the
    // selected worker and restore the caller before the next application.
    for (const primary of [0, 1]) {
      const invoke = () => directApply(badResult, tail, null, null, (2 << 2) | primary);
      rawResult.value = packets.empty();
      rejectPacketOperation(invoke);
      rawResult.value = elements[0];
      if (primary) assert.equal(invoke(), elements[0]);
      else assert.deepEqual(vm.javascript.list(invoke(), item => item), [elements[0]]);
    }
    // The width occupies the bits above the two result flags.
    for (const flags of [1 << 2, 5 << 2, (2 << 2) | 3, -1])
      rejectPacketOperation(() => directApply(copied, tail, null, null, flags));
    for (const invalid of [foreign, packets.empty(), digits, heldPair])
      rejectPacketOperation(() => directApply(copied, tail, invalid, null, 2 << 2));
    const replace = value => vm.vm['native-set-list-path'](value, tail, 2);
    for (const [spread, prefix] of [
      [() => captureIEEE(apply, copied, tail)[0], last => captureIEEE(apply, copied, heldPair, last)[0]],
      [() => exact(apply, copied, tail, 1), last => vm.vm['native-ieee3'](apply, copied, heldPair, last, 1)],
      [() => directApply(copied, tail, null, null, (2 << 2) | 1),
       last => directApply(copied, heldPair, last, null, (3 << 2) | 1)],
    ]) {
      assert.equal(spread(), null);
      try {
        assert.equal(acrossEntryInterrupt(() => replace(null), spread, () => replace(heldPair), () => {
          replace(elements[0]);
          vm.vm['native-set-argument-usage'](copied, 1);
        }), heldPair);
        assert.equal(spread(), elements[0]);
        // The second argument is ignored even with this mask. Validate its CAR.
        const last = vm.vm['native-cons'](packets.empty(), null);
        rejectPacketOperation(() => prefix(last));
        vm.vm['native-set-list-path'](null, last, 2);
        assert.equal(prefix(last), heldPair);
      } finally {vm.vm['native-set-argument-usage'](copied, 0);}
    }
    for (const call of [...nativePacketCalls, (fn, packet) => ieee(fn, packet, 0, 1),
      (fn, packet) => vm.javascript.link(0, ieee(fn, packet, 0, 0))]) {
      checkScalarResult(call(scalarWorkers[0], packets.empty()));
      checkScalarResult(call(scalarWorkers[4], packetOf(Array(4).fill(null))));
      const fiveArgs = many();
      assert.equal(call(five, fiveArgs), elements[0]);
      assert.equal(acrossEntryInterrupt(() => packets.set(fiveArgs, 4, changedClass),
        () => call(five, fiveArgs)), elements[0]);
      assert.equal(call(five, fiveArgs), changedClass);
      const wide = packetOf(wideArgs);
      packets.set(wide, 14, packets.empty());
      rejectPacketOperation(() => call(wideWorker, wide));
      packets.set(wide, 14, null);
      assert.equal(call(wideWorker, wide), elements[0]);
      rejectPacketOperation(() => call(mismatched, args));
      rejectPacketOperation(() => call(sibling, packets.empty()));
      rejectPacketOperation(() => call(copied, packets.make(null, packets.empty())));
      for (const invalid of [foreign, packets.empty()]) {
        rawResult.value = invalid;
        rejectPacketOperation(() => call(badResult, args));
      }
      rawResult.value = elements[0];
      assert.equal(call(badResult, args), elements[0]);
      assert.equal(call(copied, args), null);
      const packet = packets.make(...elements);
      assert.equal(acrossEntryInterrupt(() => {
        packets.set(packet, 0, changedClass);
        vm.vm['native-set-argument-usage'](copied, 1);
      }, () => call(copied, packet)), elements[0]);
      assert.equal(call(copied, packet), changedClass);
      vm.vm['native-set-argument-usage'](copied, 0);
      assert.equal(call(sibling, args), elements[0]);
    }
  }
  for (const call of nativePacketCalls) {
    const escaped = callAcrossPacketInterrupt(call, nextGeneric, packets.wide(...originalOperands));
    const values = vm.vm['native-call'](null, escaped, packets.empty());
    assert.deepEqual(vm.javascript.list(values, value => value),
      [originalFirst, null, ...originalOperands.slice(2, 5), null],
      'Live dispatch and escaped CALL-NEXT-METHOD read the admitted snapshot across the entry interrupt.');
  }
  // Owning the argument packet does not freeze its elements. Invalidate
  // an ignored operand on entry, including the computed call's second poll.
  const checkOwnedArguments = (generic, operands, result = x => x) => {
    const vector = publicVectors.make(1, null);
    const args = operands.with(1, vector);
    const packet = packetOf(args);
    const flags = args.length | 32;
    const padded = size => [...args, ...Array(size - args.length).fill(null)];
    let successes = 0;
    for (const [invoke, second] of [
      [() => vm.vm['native-compact-call'](generic, ...padded(8), flags)],
      [() => vm.vm['native-wide-call'](generic, ...padded(16), flags)],
      [() => vm.vm['native-ieee-call'](generic, packet, 0, 1), true],
    ]) {
      assert.equal(result(invoke()), originalFirst);
      let changed = false;
      const invalidate = () => {
        publicVectors.set(vector, packets.empty());
        changed = true;
      };
      try {
        rejectPacketOperation(() => second ? acrossEntryInterrupt(() => {}, invoke, invalidate)
          : acrossEntryInterrupt(invalidate, invoke));
        assert.ok(changed);
      } finally {publicVectors.set(vector, null);}
      assert.equal(result(invoke()), originalFirst);
      successes += 2;
    }
    return successes;
  };
  checkOwnedArguments(nextGeneric, originalOperands, next => vm.vm['native-call0'](next));
  // Ranked setters may consume a small packet directly. An entry interrupt
  // can replace both value and array slots before the store commits.
  const rankSetter = packetFunction("#'(setf aref)");
  const rankReader = packetFunction("#'aref");
  const rankArray = rank1Value("(make-array '(2 3 4) :initial-element :unchanged)");
  for (const [index, call] of nativePacketCalls.entries()) {
    const stored = vm.vm['native-int64'](BigInt(17 + index));
    const operands = [stored, rankArray, 1, 2, 3];
    const packet = vm.vm['native-arguments'](operands.length);
    operands.forEach((value, i) => packets.set(packet, i, value));
    assert.equal(callAcrossPacketInterrupt(call, rankSetter, packet), stored);
    assert.equal(vm.vm['native-call4'](rankReader, rankArray, 1, 2, 3), stored);
  }
  console.log('Soundness: native ingress snapshots foreign raw slots before retaining escaped next-method calls.');

  let mutateInitializer;
  vm.javascript.imports['soundness-packet'] = {mutate() { mutateInitializer(); }};
  evaluate(`(js:define-import soundness-packet-mutate ("soundness-packet" "mutate") () :void)
    (values)`);
  const keywordList = vm.vm['native-primary-call'](null,
    packetFunction("(lambda () (list :later :third :allow-other-keys))"), packets.empty());
  const [later, third, allowOtherKeys] = vm.javascript.list(keywordList, value => value);
  const allowedKeyword = vm.vm['native-cons'](later, null);
  for (const invalid of [packets.empty(), digits]) {
    const invalidName = packets.make(invalid, null);
    const invalidValue = packets.make(later, invalid);
    rejectPacketOperation(() => vm.vm['native-keyword-present'](invalidName, 0, later));
    rejectPacketOperation(() => vm.vm['native-keyword-argument'](invalidValue, 0, later));
    rejectPacketOperation(() => vm.vm['native-check-keywords'](invalidName, 0, allowedKeyword, 1));
    rejectPacketOperation(() => vm.vm['native-check-keywords'](invalidValue, 0, allowedKeyword, 0));
  }
  const suppliedNil = packets.make(later, null);
  assert.ok(vm.vm['native-keyword-present'](suppliedNil, 0, later));
  assert.equal(vm.vm['native-keyword-argument'](suppliedNil, 0, later), null);
  assert.equal(vm.vm['native-keyword-present'](suppliedNil, 0x7fffffff, later), null);
  vm.vm['native-check-keywords'](suppliedNil, 0, allowedKeyword, 0);
  // Reject foreign cars in both regions of a wide descriptor and a cycle
  // from its tail into the prefix. The repaired descriptor remains usable.
  const suppliedThird = packets.make(third, null);
  for (const invalidAt of [0, 11]) {
    const cells = [];
    let names = null;
    for (let index = 11; index >= 0; index--) {
      const name = index === 11 ? third : later;
      names = vm.vm['native-cons'](index === invalidAt ? digits : name, names);
      cells[index] = names;
    }
    const checkNames = packet => vm.vm['native-check-keywords'](packet, 0, names, 0);
    rejectPacketOperation(() => checkNames(suppliedNil));
    const setPath = vm.vm['native-set-list-path'];
    setPath(invalidAt === 11 ? third : later, cells[invalidAt], 2);
    checkNames(suppliedNil);
    checkNames(suppliedThird);
    setPath(cells[1], cells[11], 3);
    rejectPacketOperation(() => checkNames(suppliedNil));
    setPath(null, cells[11], 3);
    checkNames(suppliedThird);
  }
  const checkWideKeywords = (packet, allow = 0) =>
    vm.vm['native-check-keywords'](packet, 1, allowedKeyword, allow);
  // The checked raw entry must validate values that argument lookup would
  // never read, including duplicates and ignored allowances in a wide packet.
  for (const invalid of [packets.empty(), digits]) {
    for (const [firstName, lastName] of [[later, later], [allowOtherKeys, allowOtherKeys], [later, third]]) {
      const packet = packets.wide(originalFirst, firstName, null, later, null, lastName, invalid);
      const allow = lastName === third ? 1 : 0;
      rejectPacketOperation(() => checkWideKeywords(packet, allow));
      packets.set(packet, 6, null);
      checkWideKeywords(packet, allow);
    }
  }
  const allowedAfterUnknown = packets.wide(originalFirst, third, null, allowOtherKeys,
    vm.javascript.true, allowOtherKeys, null);
  checkWideKeywords(allowedAfterUnknown);
  packets.set(allowedAfterUnknown, 4, null);
  packets.set(allowedAfterUnknown, 6, vm.javascript.true);
  rejectPacketOperation(() => checkWideKeywords(allowedAfterUnknown));
  checkWideKeywords(allowedAfterUnknown, 1);
  rejectPacketOperation(() => vm.vm['native-check-keywords'](allowedAfterUnknown, 2, allowedKeyword, 1));
  rejectPacketOperation(() => vm.vm['native-check-keywords'](allowedAfterUnknown, -1, allowedKeyword, 1));
  checkWideKeywords(allowedAfterUnknown, 1);
  const manyPairs = [originalFirst, ...Array.from({length: 12}, () => [later, null]).flat()];
  const longKeywordPacket = vm.vm['native-arguments'](manyPairs.length);
  manyPairs.forEach((value, index) => packets.set(longKeywordPacket, index, value));
  checkWideKeywords(longKeywordPacket);
  packets.set(longKeywordPacket, manyPairs.length - 1, digits);
  rejectPacketOperation(() => checkWideKeywords(longKeywordPacket));
  packets.set(longKeywordPacket, manyPairs.length - 1, null);
  checkWideKeywords(longKeywordPacket);
  const initialized = packetFunction(`(compile-native '(lambda (a &key
      (first (soundness-packet-mutate)) later third)
    (declare (optimize (debug 0)) (ignore first)) (list a later third)))`);
  {
    let replacement = third, calls = 0;
    vm.javascript.imports['soundness-live-key'] = {change() {
      calls++;
      vm.vm[`core-set:${poolType}`](pool, keyIndex, replacement);
    }};
    await vm.mountFile('/soundness-keyword-observations.lisp',
      await fs.readFile(new URL('./soundness-keyword-observations.lisp', import.meta.url), 'utf8'));
    check('(load "/soundness-keyword-observations.lisp")');
    check('(soundness-keyword-observations::check-final-descriptor)');
    const fixture = name => packetFunction("#'soundness-keyword-observations::" + name);
    const positional = checkOwnedArguments(fixture('positional-entry'), originalOperands.slice(0, 5));
    const keyed = checkOwnedArguments(fixture('keyword-entry'), [...originalOperands.slice(0, 3), marker, null]);
    check(`(= soundness-keyword-observations::*entries* ${positional + keyed})`);
    // A previous method can invalidate the representation of an argument
    // ignored by the next method. Reject it before that method runs.
    let expectedEntries = positional + keyed;
    for (const name of ['before-entry', 'after-entry']) {
      const fn = fixture(name), vector = publicVectors.make(1, null);
      const invoke = () => vm.vm['native-call2'](fn, originalFirst, vector);
      let changed = false;
      try {
        entryHook = () => {};
        assert.equal(invoke(), originalFirst);
        entryHook = () => {
          publicVectors.set(vector, packets.empty());
          changed = true;
        };
        try { rejectPacketOperation(invoke); }
        finally { publicVectors.set(vector, null); }
        assert.ok(changed);
        entryHook = () => {};
        assert.equal(invoke(), originalFirst);
        expectedEntries += 2;
        check(`(= soundness-keyword-observations::*entries* ${expectedEntries})`);
      } finally { entryHook = undefined; }
    }
    // Exercise the generated raw entry with its real owner. Unused scalar
    // padding must reject private GC objects before they can become bindings.
    const optional = vm.vm['native-call0'](fixture('optional-entry'));
    const [, owner, bytes] = coreFields(optional).values;
    const scalar = vm.nativeModules.get(bytes).instance.exports['scalar-entry'];
    const slots = Array(scalar.length - 2).fill(null);
    slots[0] = elements[0];
    for (let i = 0; i < slots.length; i++)
      rejectPacketOperation(() => scalar(owner, 1, ...slots.with(i, packets.empty())));
    rejectPacketOperation(() => scalar(owner, slots.length + 1, ...slots));
    assert.equal(scalar(owner, 1, ...slots), elements[0]);
    assert.equal(scalar(owner, 2, ...slots), null);
    // Give the ordinary packet entry and scalar worker distinguishable
    // results. After eviction, the worker requires independent confirmation.
    const source = vm.vm['core-native-function'](rawEntries.entry, null, null, 0, null);
    const attach = () => vm.vm['core-native-attach-scalar-root'](source, scalar);
    const displaced = attach();
    const spread = primary => vm.vm['native-ieee-apply'](
      displaced, elements[0], null, null, (3 << 2) | primary);
    assert.equal(spread(1), elements[0]);
    for (let i = 0; i < 128; i++) attach();
    const services = vm.vm['core-scalar-services'], authenticate = services.get(0);
    try {
      services.set(0, null);
      assert.equal(spread(1), null);
      assert.deepEqual(captureIEEE(displaced, elements[0]), [null, null, null, null, 1]);
      assert.deepEqual(vm.javascript.list(spread(0), v => v), [null]);
    } finally {services.set(0, authenticate);}
    assert.deepEqual(vm.javascript.list(spread(0), v => v), [elements[0]]);
    assert.equal(spread(1), elements[0]);
    // Both computed calls and runtime callbacks must observe an attachment
    // changed at application entry, even on a warm scalar worker.
    const computed = () => vm.vm['native-ieee1'](owner, elements[0], 1);
    const table = vm.vm['native-call2'](packetFunction("#'make-hash-table"), rank1Value(':hash-function'), owner);
    rawHashSet(hashValue, hashKey, table);
    const lookup = () => rawHashPrimary(hashKey, table);
    const capturedOwner = () => captureIEEE(owner, elements[0])[0];
    for (const [invoke, expected] of [[computed, elements[0]], [capturedOwner, elements[0]], [lookup, hashValue]]) {
      assert.equal(invoke(), expected);
      let replaced = false;
      try {
        rejectPacketOperation(() => acrossEntryInterrupt(() => {}, invoke, () => {
          setDirect(provedCode, owner);
          replaced = true;
        }));
        assert.ok(replaced);
      } finally {setDirect(null, owner);}
      assert.equal(invoke(), expected);
    }
    // Valid padding is neither an element nor evidence that a rest list is nonempty.
    const [, restOwner, restBytes] = coreFields(vm.vm['native-call0'](fixture('rest-entry'))).values;
    const restScalar = vm.nativeModules.get(restBytes).instance.exports['scalar-entry'];
    const padded = Array(restScalar.length - 2).fill(later);
    padded[0] = third;
    padded[1] = null;
    assert.equal(restScalar(restOwner, 1, ...padded), third);
    assert.equal(restScalar(restOwner, 2, ...padded), null);
    assert.equal(restScalar(restOwner, 4, ...padded), later);
    const scalarPair = name => {
      const result = vm.vm['native-call0'](fixture(name));
      const [, fn, code] = coreFields(result).values;
      const entries = vm.nativeModules.get(code).instance.exports;
      return {fn, packet:entries.entry, worker:entries['scalar-entry']};
    };
    const unused = scalarPair('discarded-entry'), captured = scalarPair('captured-entry');
    // Canonically typed packets can be mutated by another module. Own the
    // slots before returning a closure, while retaining the actual cells.
    for (const close of [
      (parent, args) => vm.vm['native-close'](rawEntries.entry, parent, args),
      (parent, args) => vm.vm['native-close-fixed'](rawEntries.entry, parent, args, 0),
      (parent, args) => vm.vm['native-close-cached'](rawEntries.entry, parent, args, 0, 0),
      ...[-1, 0].map(slot => (parent, args) =>
        vm.vm['native-close-scalar'](unused.packet, unused.worker, parent, args, slot)),
    ]) {
      const parent = literalOwner(null), cell = vm.vm['native-cell'](originalFirst);
      const args = packets.make(cell, digits);
      rejectPacketOperation(() => close(parent, args));
      packets.set(args, 1, sharedOperand);
      const owner = close(parent, args);
      packets.set(args, 0, null);
      packets.set(args, 1, packets.empty());
      rejectPacketOperation(() => close(parent, args));
      vm.vm['native-cell-write'](cell, changedFirst);
      assert.equal(vm.vm['native-capture-cell'](owner, 0), changedFirst);
      assert.equal(vm.vm['native-capture'](owner, 1), sharedOperand);
      packets.set(args, 0, cell);
      packets.set(args, 1, sharedOperand);
      assert.equal(vm.vm['native-capture'](close(parent, args), 0), cell);
    }
    {
      const close = vm.vm['native-close-cached'], parent = literalOwner(null);
      const args = vm.vm['native-arguments'](1);
      rejectPacketOperation(() => close(rawEntries.entry, parent, args, 0, 0));
      vm.vm['native-argument-set'](args, 0, sharedOperand);
      const owner = close(rawEntries.entry, parent, args, 0, 0);
      rejectPacketOperation(() => close(rawEntries.direct, parent, args, 0, 0));
      rejectPacketOperation(() => close(rawEntries.entry, foreign, args, 0, 0));
      close(rawEntries.entry, owner, packets.empty(), 0, 0);
      assert.equal(vm.vm['native-capture'](owner, 0), sharedOperand);
    }
    const counts = vm.vm['core-scalar-services'].get(1);
    assert.equal(counts(unused.packet, unused.worker), (1 << 3) | (1 << 5));
    assert.equal(counts(captured.packet, captured.worker), 0);
    assert.equal(counts(captured.packet, unused.worker), 0);
    assert.equal(counts(unused.packet, captured.worker), 0);
    rejectPacketOperation(() => unused.worker(unused.fn, 3, packets.empty(), 17, 19, null, null));
    assert.equal(unused.worker(unused.fn, 3, elements[0], 17, 19, null, null), 17);
    const callback = captured.worker(captured.fn, 3, elements[0], 17, 19, null, null);
    assert.equal(vm.vm['native-call0'](callback), elements[0]);
    const early = vm.vm['native-call0'](fixture('early-worker'));
    const entry = packetEntry(early);
    const emptyPool = vm.vm['native-make-vector-inline'](0, null);
    const invalidOwner = vm.vm['core-native-function'](entry, emptyPool, null, 0, null);
    assert.equal(vm.vm['native-call2'](fixture('catch-early-exit'), invalidOwner, 19), 37,
      'An earlier optional initializer exits before the keyword names are observed.');
    rejectPacketOperation(() => entry(invalidOwner, packets.make(19, 22)));
    assert.deepEqual(vm.javascript.list(entry(early, packets.make(19, 22)), v => v),
      [22, null, null, null, null]);

    const live = vm.vm['native-call0'](fixture('live-worker'));
    // Locate the live literal by identity, including in private storage
    // that cannot cross the Lisp argument boundary as a vector.
    const pool = coreFields(live).values[4];
    const poolType = vm.vm['core-object-type'](pool);
    const size = vm.vm[`core-array:${poolType}:r`](pool);
    let keyIndex = 0;
    while (keyIndex < size && vm.vm[`core-read:${poolType}`](pool, keyIndex) !== later) keyIndex++;
    assert.ok(keyIndex < size, 'The installed pool contains :LATER.');
    if (poolType !== vectorType)
      rejectPacketOperation(() => vm.vm['native-call2'](sibling, originalFirst, pool));
    try {
      const args = packets.wide(fixture('change-key-default'), third, 83, later, 17, third, null);
      const invoke = () => packetEntry(live)(live, args);
      assert.deepEqual(vm.javascript.list(invoke(), v => v), [11, 83, vm.javascript.true]);
      assert.equal(calls, 1);
      for (const invalid of [3, packets.empty()]) {
        const before = calls;
        replacement = invalid;
        rejectPacketOperation(invoke);
        assert.equal(calls, before + 1);
      }
      replacement = later;
      assert.deepEqual(vm.javascript.list(invoke(), v => v), [11, 17, vm.javascript.true]);
      assert.equal(calls, 4);
    } finally {delete vm.javascript.imports['soundness-live-key'];}
  }
  const initializedEntry = packetEntry(initialized);
  // An earlier default can change a later keyword value in a shared vector.
  const keywordVector = vm.vm['native-make-vector-inline'](3, null);
  [originalFirst, later, originalOperands[2]].forEach((value, i) =>
    vm.vm['native-vector-set-constant'](keywordVector, i, value));
  mutateInitializer = () => vm.vm['native-vector-set-constant'](keywordVector, 2, changedFirst);
  assert.deepEqual(vm.javascript.list(initializedEntry(initialized, keywordVector), value => value),
    [originalFirst, changedFirst, null]);
  assert.equal(vm.vm['native-argument'](keywordVector, 2), changedFirst);
  // Raw packet slots are private snapshots, even for one keyword pair.
  const shortPacket = vm.vm['native-args3'](originalFirst, later, originalOperands[2]);
  let initializerCalls = 0;
  mutateInitializer = () => {
    initializerCalls++;
    packets.set(shortPacket, 2, changedFirst);
  };
  for (const invalid of [digits, packets.empty()]) {
    packets.set(shortPacket, 2, invalid);
    rejectPacketOperation(() => initializedEntry(initialized, shortPacket));
    assert.equal(initializerCalls, 0);
  }
  packets.set(shortPacket, 2, originalOperands[2]);
  assert.deepEqual(vm.javascript.list(initializedEntry(initialized, shortPacket), value => value),
    [originalFirst, originalOperands[2], null]);
  assert.equal(initializerCalls, 1);
  assert.equal(vm.vm['native-argument'](shortPacket, 2), changedFirst);
  for (const call of [
    args => vm.javascript.link(0, vm.vm['native-call'](null, initialized, args)),
    args => vm.vm['native-primary-call'](null, initialized, args),
    args => vm.vm['native-tail-call'](initialized, args),
    args => callSyncCallback(initialized, args),
    args => initializedEntry(initialized, args),
  ]) {
    const initializerPacket = packets.wide(originalFirst, later, originalOperands[2],
      third, originalOperands[3], allowOtherKeys, vm.javascript.true);
    mutateInitializer = () => {
      packets.set(initializerPacket, 2, changedFirst);
      packets.set(initializerPacket, 4, elements[0]);
    };
    assert.deepEqual(vm.javascript.list(call(initializerPacket), value => value),
      [originalFirst, originalOperands[2], originalOperands[3]],
      'A callback in an earlier default cannot mutate later supplied argument slots.');
    assert.equal(vm.vm['native-argument'](initializerPacket, 2), changedFirst,
      'The initializer actually mutated the foreign source packet.');
  }
  delete vm.javascript.imports['soundness-packet'];

  // The first argument aliases the public transport. The callee observes
  // the second argument bound before the forwarder mutates that transport.
  const forwardArity = 18;
  const sharedForward = packetFunction(`(make-soundness-shared-forwarder ${forwardArity})`);
  const sharedEntry = packetEntry(sharedForward);
  const vectorArgs = vm.vm['native-make-vector-inline'](forwardArity, null);
  const listArgs = Array(forwardArity).fill(null).reduceRight((tail, x) => vm.vm['native-cons'](x, tail), null);
  vm.vm['native-vector-set-constant'](vectorArgs, 0, vectorArgs);
  vm.vm['native-vector-set-constant'](vectorArgs, 1, elements[0]);
  vm.vm['native-set-list-path'](listArgs, listArgs, 2);
  vm.vm['native-set-list-path'](elements[0], vm.vm['native-list-path'](listArgs, 3), 2);
  for (const args of [listArgs, vectorArgs]) {
    assert.equal(sharedEntry(sharedForward, args), elements[0]);
    assert.equal(vm.vm['native-argument'](args, 1), null);
  }

  // The image factory keeps its packet ABI while its children may use fixed
  // workers. Exercise that build policy without installing another compiler.
  check(`(let ((compiler (symbol-function 'compile-native))
      (policy *wasm-bootstrap-direct-workers*))
    (multiple-value-bind (entries bytes)
        (let ((*compiler-bootstrapping* t) (*wasm-bootstrap-direct-workers* t)
              (*hir-grouped-module-definitions*
               '((defun image-worker-check (x)
                (declare (inline (setf aref)) (optimize (debug 0))) (values (1+ x) :second))
              (defun image-worker-tail (x)
                (declare (optimize (debug 0))) (image-worker-check x))
              (defun image-worker-captures (initial)
                (declare (optimize (debug 0)))
                (let ((counter initial))
                  (values (lambda (delta) (incf counter delta))
                          (lambda () counter)
                          (lambda (effect)
                            (let ((before counter) (child (lambda () counter)))
                              (funcall effect)
                              (values before counter child))))))
              (defun image-worker-function-captures (initial)
                (declare (optimize (debug 0)))
                (let ((counter initial))
                  (labels ((entry (n) (funcall (target) n))
                           (target () #'walk)
                           (walk (n)
                             (if (zerop n) (values counter #'entry #'walk)
                               (progn (incf counter) (again (1- n)))))
                           (again (n) (walk n))
                           (observe () (lambda () (values counter #'walk))))
                    (declare (notinline entry target walk again observe))
                    (values #'entry #'observe (lambda (delta) (incf counter delta))))))
              (defun image-worker-wide (a b c d e)
                (declare (optimize (debug 0))) (values a b c d e)))))
          (compile-native-module *hir-grouped-module-definitions*))
      (let ((fixed (cdr (assoc 'image-worker-check entries)))
            (tail (cdr (assoc 'image-worker-tail entries)))
            (captures (cdr (assoc 'image-worker-captures entries)))
            (function-captures (cdr (assoc 'image-worker-function-captures entries)))
            (wide (cdr (assoc 'image-worker-wide entries))))
        (and (plusp (length bytes))
          (every (lambda (entry) (compiled-function-p (cdr entry))) entries)
          (equal (multiple-value-list (funcall fixed 41)) '(42 :second))
          (equal (multiple-value-list (funcall tail 41)) '(42 :second))
          (handler-case (progn (funcall fixed) nil) (program-error () t))
          (handler-case (progn (funcall fixed 1 2) nil) (program-error () t))
          (equal (multiple-value-list (funcall fixed 42)) '(43 :second))
          (multiple-value-bind (advance observe probe) (funcall captures 10)
            (multiple-value-bind (other-advance other-observe) (funcall captures 100)
              (and (= (funcall advance 2) 12) (= (funcall observe) 12)
                (= (funcall other-observe) 100) (= (funcall other-advance 3) 103)
                (= (funcall observe) 12)
                (multiple-value-bind (before after child)
                    (funcall probe (lambda () (funcall advance 5) (values :ignored :extra)))
                  (and (= before 12) (= after 17) (= (funcall child) after)
                    (= (funcall advance 1) 18) (= (funcall child) 18)
                    (= (funcall other-observe) 103))))))
          (multiple-value-bind (entry observe advance) (funcall function-captures 10)
            (multiple-value-bind (other-entry other-observe) (funcall function-captures 100)
              (let ((read (funcall observe)) (other-read (funcall other-observe)))
                (multiple-value-bind (answer same-entry walk) (funcall entry 3)
                  (multiple-value-bind (observed same-walk) (funcall read)
                    (and (= answer 13) (= observed answer) (eq entry same-entry)
                      (eq walk same-walk) (= (funcall advance 2) 15)
                      (= (funcall read) 15) (= (funcall other-read) 100)
                      (= (funcall other-entry 1) 101) (= (funcall read) 15)))))))
          (equal (multiple-value-list (funcall wide 1 nil 3 4 5)) '(1 nil 3 4 5))
          (eq compiler (symbol-function 'compile-native))
          (eq policy *wasm-bootstrap-direct-workers*)))))`);
  console.log('Soundness: image worker factories preserve arity, values, captures and compiler bindings.');

  const compilerEntries = vm.vm['core-compiler-functions'];
  const workerIndex = Array.from({length: compilerEntries.length}, (_, index) => index)
    .find(index => vm.vm['native-entry-valid'](compilerEntries.get(index), 1));
  for (const index of [compilerEntries.length, ...(workerIndex === undefined ? [] : [workerIndex])]) {
    check(`(handler-case (progn (compiler-primitive 20 ${index} nil nil) nil)
      (program-error () t))`);
    recover();
  }
  if (workerIndex !== undefined) {
    // Saved images reconstruct native objects through these checked readers
    // and constructors. An existing entry index must also have the right type.
    const native = vm.vm['core-native-function'](compilerEntries.get(0), null, null, 0, null);
    const type = vm.vm['core-object-type'](native);
    const reader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
    const signature = reader.split(':')[2], fields = vm.vm[reader](native);
    const args = fields.filter((_, index) => signature[index] === signature[index].toLowerCase());
    const entry = Array.from(signature.slice(0, signature.indexOf('e')))
      .filter(kind => kind === kind.toLowerCase()).length;
    const invalid = args.slice();
    invalid[entry] = compilerEntries.get(workerIndex);
    assert.throws(() => {
      try {vm.vm[`core-new:${type}`](...invalid);}
      catch (cause) {
        assert.ok(cause instanceof WebAssembly.Exception, 'Reject the wrong entry type through a Lisp condition.');
        throw vm.failure(cause);
      }
    }, error => error.code > 0);
    assert.ok(vm.vm[`core-new:${type}`](...args), 'A rejected entry must not poison subsequent restoration.');
    recover();
  }

  // Current-format numeric restoration can supply a boxed i64 whose value
  // fits i31. Executed range facts must not turn its extraction into a cast.
  const integerSampleValue = 1n << 40n;
  const integerSample = vm.vm['native-int64'](integerSampleValue);
  const integerType = vm.vm['core-object-type'](integerSample);
  const integerReader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${integerType}:`));
  const integerSignature = integerReader.split(':')[2];
  const integerFields = vm.vm[integerReader](integerSample);
  const immutableIntegerFields = Array.from(integerSignature, (kind, index) => index)
    .filter(index => integerSignature[index] === integerSignature[index].toLowerCase());
  const mutableIntegerFields = Array.from(integerSignature, (kind, index) => index)
    .filter(index => integerSignature[index] !== integerSignature[index].toLowerCase());
  const integerPayloadArgument = immutableIntegerFields.findIndex(index =>
    integerSignature[index] === 'l' && integerFields[index] === integerSampleValue);
  const integerSignArgument = mutableIntegerFields.findIndex(index =>
    integerSignature[index] === 'I' && integerFields[index] === 1);
  assert.ok(integerPayloadArgument >= 0 && integerSignArgument >= 0);
  const boxedInteger = number => {
    const arguments_ = immutableIntegerFields.map(index => integerFields[index]);
    const mutable = mutableIntegerFields.map(index => integerFields[index]);
    arguments_[integerPayloadArgument] = number;
    mutable[integerSignArgument] = number < 0n ? -1 : number > 0n ? 1 : 0;
    const value = vm.vm[`core-new:${integerType}`](...arguments_);
    vm.vm[`core-set:${integerType}`](value, ...mutable);
    assert.equal(typeof value, 'object', 'Exercise actual boxed storage.');
    assert.equal(vm.javascript.integer(value), number);
    return value;
  };
  const wideInteger = (value, expected) => {
    assert.equal(vm.javascript.integer(value), expected);
    assert.equal(typeof value, 'object', 'A wide result is stored in an immutable scalar box.');
    assert.equal(vm.vm['core-object-type'](value), integerType,
      'Computed scalar i64 results retain boxed storage, including zero.');
    return value;
  };
  const freshInteger = number => vm.vm['native-call0'](
    packetFunction(`(compile-native '(lambda () ${number}))`));
  const freshZero = freshInteger(0n), freshOne = freshInteger(1n);
  const immediateIdentity = rank1Value(`(compile-native '(lambda (value)
    (declare (type (signed-byte 31) value) (optimize (debug 1) (space 2) (speed 1)))
    value))`);
  const boxedOne = boxedInteger(1n);
  // A restored cell may already have an identity hash and a boxed header.
  const restoredCell = vm.vm['native-cell'](originalFirst);
  const boundHeader = vm.javascript.integer(vm.vm['native-svref'](restoredCell, freshZero));
  vm.vm['core-set-vector-word'](restoredCell, 17);
  vm.vm['native-set-svref'](boxedInteger(boundHeader), restoredCell, freshZero);
  assert.equal(vm.vm['native-cell-read'](restoredCell), originalFirst);
  assert.equal(vm.vm['native-cell-write'](restoredCell, null), null);
  for (const offset of [1n, 2n, 3n, 1n << 32n]) {
    vm.vm['native-set-svref'](boxedInteger(boundHeader + offset), restoredCell, freshZero);
    rejectPacketOperation(() => vm.vm['native-cell-read'](restoredCell));
    rejectPacketOperation(() => vm.vm['native-cell-write'](restoredCell, changedFirst));
    assert.equal(vm.vm['native-svref'](restoredCell, freshOne), null);
  }
  vm.vm['native-set-svref'](boxedInteger(boundHeader), restoredCell, freshZero);
  assert.equal(vm.vm['native-cell-write'](restoredCell, changedFirst), changedFirst);
  assert.equal(vm.vm['native-cell-read'](restoredCell), changedFirst);
  assert.equal(vm.vm['core-vector-word'](restoredCell), 17);
  const maskProbe = vm.vm['native-i31-bit-mask'];
  const checkedMask = packetFunction(`(compile-native '(lambda (cell)
    (rplaca cell (logxor 3 (car cell))) (car cell)))`);
  for (const invalid of [foreign, packets.empty()]) assert.equal(maskProbe(invalid, -1, 3)[1], 0);
  // A checked caller must reject a private value stored inside a real cons.
  const maskCell = vm.vm['native-cons'](packets.empty(), null);
  rejectPacketOperation(() => vm.vm['native-call1'](checkedMask, maskCell));
  const boxedMaskCell = vm.vm['native-cons'](boxedOne, null);
  assert.equal(vm.javascript.integer(vm.vm['native-call1'](checkedMask, boxedMaskCell)), 2n);
  const eqlCode = canonicalCode('eql');
  const structuralCodes = ['equal', 'equalp'].map(canonicalCode);
  for (const code of structuralCodes) {
    for (const invalid of [foreign, privateArray]) {
      rejectPacketOperation(() => callStandard2(code, invalid, invalid));
      rejectPacketOperation(() => callStandard2(code, invalid, pair));
      rejectPacketOperation(() => callStandard2(code, pair, invalid));
    }
    assert.notEqual(callStandard2(code, pair, pair), null);
  }
  const rawEql = vm.vm['native-eql-test'];
  const equal = packetFunction("#'equal");
  const equalp = packetFunction("#'equalp");
  const freshNegative = vm.vm['native-int64'](-(1n << 30n));
  const boxedNegative = boxedInteger(-(1n << 30n));
  // A small value restored into a scalar box still compares numerically.
  for (const [left, right, expected] of [
    [freshZero, freshNegative, false],
    [freshNegative, freshNegative, true],
    [freshOne, boxedOne, true],
    [boxedNegative, freshNegative, true],
    [boxedOne, boxedInteger(1n), true],
    [boxedNegative, freshOne, false],
  ]) {
    assert.equal(rawEql(left, right) !== 0, expected);
    assert.equal(callStandard2(eqlCode, left, right) !== null, expected);
    for (const code of structuralCodes)
      assert.equal(callStandard2(code, left, right) !== null, expected);
    assert.equal(call2(equal, left, right) !== null, expected);
    assert.equal(call2(equalp, left, right) !== null, expected);
  }
  const floatOne = rank1Value('1.0d0');
  assert.equal(rawEql(freshOne, floatOne), 0);
  assert.notEqual(call2(equalp, freshOne, floatOne), null);
  for (const name of ['member', 'assoc']) {
    const direct = packetFunction(`(compile-native '(lambda (item items) (${name} item items)))`);
    const ordinary = packetFunction(`#'${name}`);
    const cons = vm.vm['native-cons'];
    for (const [needle, key] of [[freshOne, boxedOne], [boxedOne, freshOne]]) {
      const entry = name === 'assoc' ? cons(key, freshZero) : key;
      const tail = cons(entry, null);
      const first = name === 'assoc' ? cons(freshZero, freshOne) : freshZero;
      const items = cons(first, tail);
      const expected = name === 'assoc' ? entry : tail;
      assert.equal(call2(direct, needle, items), expected);
      assert.equal(call2(ordinary, needle, items), expected);
    }
  }
  for (const value of [freshOne, boxedOne])
    rank1Equal(vm.vm['native-call1'](immediateIdentity, value), freshOne);
  for (const value of [freshZero, freshOne, boxedInteger(1n), boxedInteger(-(1n << 63n)),
    boxedInteger((1n << 63n) - 1n)]) {
    assert.equal(vm.vm['native-check-int64'](value), value,
      'Checked scalar ingress preserves both immediate and boxed integer identity.');
  }
  for (const invalid of [foreign, packets.empty(), null, freshInteger(1n << 80n)]) {
    rejectPacketOperation(() => vm.vm['native-check-int64'](invalid));
  }
  assert.equal(vm.vm['native-check-int64'](freshOne), freshOne);
  // Keep an actual scalar box while giving it a non-integer object header.
  const malformedIntegerFields = integerFields.slice();
  malformedIntegerFields[0] = coreFields(pair).values[0];
  const malformedInteger = vm.vm[`core-new:${integerType}`](
    ...immutableIntegerFields.map(index => malformedIntegerFields[index]));
  vm.vm[`core-set:${integerType}`](malformedInteger,
    ...mutableIntegerFields.map(index => malformedIntegerFields[index]));
  rejectPacketOperation(() => vm.vm['native-check-int64'](malformedInteger));
  assert.equal(vm.vm['native-check-int64'](boxedOne), boxedOne);
  const wrongSign = rank1Clone(boxedOne, fields => {fields[mutableIntegerFields[integerSignArgument]] = -1;});
  const rejectBitOperands = value => {
    for (const apply of [checkedAnd, (x, y) => callStandard2(logeqvCode, x, y)]) {
      rejectPacketOperation(() => apply(value, integerOne));
      rejectPacketOperation(() => apply(integerOne, value));
    }
    assert.equal(vm.javascript.integer(checkedAnd(boxedOne, integerOne)), 1n);
  };
  rejectBitOperands(wrongSign);
  rejectBitOperands(malformedInteger);
  {
    const bits = rank1Value(adjustableBitSource);
    const bitCode = canonicalCode('bit');
    const write = packetFunction("(fdefinition '(setf bit))");
    for (const invalid of [wrongSign, malformedInteger, rank1Private]) {
      rejectPacketOperation(() => callStandard2(bitCode, bits, invalid));
      rejectPacketOperation(() => vm.vm['native-call3'](write, freshZero, bits, invalid));
      rank1Equal(callStandard2(bitCode, bits, boxedOne), freshOne);
    }
  }
  const byteCode = canonicalCode('byte');
  const rejectByteCount = invalid => {
    for (const apply of [callStandard2, wordField]) {
      rejectPacketOperation(() => apply(byteCode, invalid, integerOne));
      rejectPacketOperation(() => apply(byteCode, byteSize, invalid));
      for (const spec of [vm.vm['native-cons'](invalid, integerOne),
        vm.vm['native-cons'](byteSize, invalid)]) {
        rejectPacketOperation(() => apply(ldbCode, spec, byteInput));
      }
      const spec = apply(byteCode, byteSize, boxedOne);
      assert.equal(vm.javascript.integer(apply(ldbCode, spec, byteInput)), 7n);
    }
  };
  for (const invalid of [wrongSign, malformedInteger, privateArray])
    rejectByteCount(invalid);
  const indexed = publicVectors.make(2, null);
  rejectPacketOperation(() => vm.vm['native-svref'](indexed, malformedInteger));
  rejectPacketOperation(() => vm.vm['native-set-svref'](boxedOne, indexed, malformedInteger));
  assert.equal(vm.vm['native-svref'](indexed, 0), null);
  for (const [name, expected] of [['add', 2n], ['sub', 0n], ['mul', 1n]]) {
    const operation = vm.vm[`native-${name}-integer`];
    assert.equal(operation(freshOne, freshOne), freshInteger(expected),
      'Scalar object entries preserve actual immediate operands without promotion.');
    wideInteger(operation(boxedInteger(1n), freshOne), expected);
    for (const invalid of [foreign, packets.empty(), null, freshInteger(1n << 80n)]) {
      rejectPacketOperation(() => operation(invalid, freshOne));
      rejectPacketOperation(() => operation(freshOne, invalid));
    }
    assert.equal(operation(freshOne, freshOne), freshInteger(expected));
  }
  for (const [name, left, right, expected] of [
    ['+', 5n, -4n, 1n], ['-', 5n, 4n, 1n], ['*', -1n, -1n, 1n],
    ['*', 5n, 0n, 0n], ['*', 0n, 5n, 0n],
  ]) {
    const code = canonicalCode(name), a = boxedInteger(left), b = boxedInteger(right);
    wideInteger(vm.vm['native-standard-call2'](code, a, b), expected);
    assert.equal(vm.javascript.integer(a), left, 'Arithmetic preserves shared input snapshots.');
    assert.equal(vm.javascript.integer(b), right);
  }
  for (const [left, right] of [
    [-(1n << 30n), -(1n << 30n)], [(1n << 30n) - 1n, (1n << 30n) - 1n],
    [-(1n << 30n), (1n << 30n) - 1n], [-(1n << 30n), -1n],
    [(1n << 30n) - 1n, 1n], [0n, -(1n << 30n)], [-5n, 7n],
  ]) {
    const a = freshInteger(left), b = freshInteger(right);
    assert.equal(vm.javascript.integer(vm.vm['native-standard-call2'](canonicalCode('*'), a, b)), left * right);
    assert.equal(vm.javascript.integer(a), left, 'Immediate products preserve shared input snapshots.');
    assert.equal(vm.javascript.integer(b), right);
  }
  for (const invalid of [foreign, packets.empty(), null]) {
    rejectPacketOperation(() => vm.vm['native-standard-call2'](canonicalCode('*'), freshZero, invalid));
    rejectPacketOperation(() => vm.vm['native-standard-call2'](canonicalCode('*'), invalid, freshZero));
  }
  // Exercise exact arithmetic and rejection at the native numeric boundary.
  // Change only an interior limb, leaving both the sign and top limb valid.
  const multiplyInteger = (a, b) => vm.vm['native-standard-call2'](canonicalCode('*'), a, b);
  const aNumber = (1n << 225n) - 1n, bNumber = (1n << 256n) - 19n;
  const aValue = vm.javascript.makeInteger(-aNumber), bValue = vm.javascript.makeInteger(bNumber);
  const bigintDigits = coreFields(aValue).values.find(field => field !== null && typeof field === 'object');
  const digitsType = vm.vm['core-object-type'](bigintDigits);
  const readDigit = vm.vm[`core-read:${digitsType}`], setDigit = vm.vm[`core-set:${digitsType}`];
  // A Lisp integer header alone does not establish a scalar payload or a
  // valid magnitude. Exercise both the compiled and ordinary fixed entries.
  const bigintFields = coreFields(bValue);
  const magnitude = bigintFields.values.findIndex(field => field !== null && typeof field === 'object');
  // An integer must have one consistent representation even when the
  // requested field uses none of the malformed digits.
  const mixedInteger = rank1Clone(integerSample, fields => {fields[magnitude] = bigintFields.values[magnitude];});
  rejectByteCount(mixedInteger);
  const literalField = packetFunction(`(compile-native '(lambda (x)
    (declare (optimize (safety 1) (debug 0))) (values (ldb (byte 8 4) x) :tail)))`);
  for (const invalid of [mixedInteger, wrongSign, privateArray])
    rejectPacketOperation(() => vm.vm['native-call1'](literalField, invalid));
  assert.equal(vm.javascript.integer(vm.vm['native-call1'](literalField, vm.javascript.makeInteger(-32n))), 254n);
  const fieldCode = canonicalCode('mask-field'), predicateCode = canonicalCode('ldb-test');
  const interiorIndex = 5, interiorOriginal = readDigit(bigintDigits, interiorIndex);
  try {
    setDigit(bigintDigits, interiorIndex, 32768);
    rejectByteCount(aValue);
    for (const code of [ldbCode, fieldCode, predicateCode]) {
      rejectPacketOperation(() => callStandard2(code, byteSpec64, aValue));
      rejectPacketOperation(() => callStandard2(code, byteSpec, mixedInteger));
      for (const spec of [vm.vm['native-cons'](mixedInteger, byteOrigin),
        vm.vm['native-cons'](byteSize, mixedInteger)]) {
        rejectPacketOperation(() => callStandard2(code, spec, byteInput));
      }
    }
  } finally {setDigit(bigintDigits, interiorIndex, interiorOriginal);}
  const highByte = callStandard2(canonicalCode('byte'), vm.javascript.makeInteger(8n),
    vm.javascript.makeInteger(60n));
  for (const number of [-(1n << 63n), unsignedMax, -aNumber, bNumber]) {
    const operand = vm.javascript.makeInteger(number), expected = (number >> 60n) & 255n;
    assert.equal(vm.javascript.integer(callStandard2(ldbCode, highByte, operand)), expected);
    assert.equal(callStandard2(predicateCode, highByte, operand) !== null, expected !== 0n);
    assert.equal(vm.javascript.integer(callStandard2(fieldCode, highByte, operand)), expected << 60n);
  }
  // A normalized magnitude can fit in a scalar without having scalar
  // storage. For negative values the low limb controls the borrow at bit 15.
  const withLimbs = (sample, ...limbs) => {
    const digits = vm.vm[`core-new:${digitsType}`](limbs.length);
    limbs.forEach((limb, i) => setDigit(digits, i, limb));
    return rank1Clone(sample, fields => {fields[magnitude] = digits;});
  };
  const shortOne = withLimbs(bValue, 1);
  const corruptMiddle = withLimbs(bValue, 1, 32768, 1);
  const negativeLimbs = [0, 1].map(low => [withLimbs(aValue, low, 1), -32768n - BigInt(low)]);
  const andc1Code = canonicalCode('logandc1'), booleCode = canonicalCode('boole');
  const booleXor = rank1Value('boole-xor');
  const limbXor = withLimbs(bValue, Number(vm.javascript.integer(booleXor)));
  for (const invalid of [wrongSign, mixedInteger, corruptMiddle])
    rejectPacketOperation(() => callStandard3(booleCode, invalid, shortOne, boxedOne));
  assert.equal(vm.javascript.integer(checkedAnd(shortOne, boxedOne)), 1n);
  for (const [value, number] of negativeLimbs) {
    assert.equal(vm.javascript.integer(callStandard2(logeqvCode, value, shortOne)), ~(number ^ 1n));
    assert.equal(vm.javascript.integer(callStandard2(andc1Code, value, shortOne)), ~number & 1n);
    for (const selector of [booleXor, limbXor])
      assert.equal(vm.javascript.integer(callStandard3(booleCode, selector, value, shortOne)), number ^ 1n);
  }
  // Bounded sequence indices and nonnegative list counts share this
  // representation check. A successful NTHCDR must still share its tail.
  const boundsTail = vm.vm['native-cons'](boxedOne, null);
  const boundsHead = vm.vm['native-cons'](freshZero, boundsTail);
  const subseqCode = canonicalCode('subseq');
  const boundSlice = start => callStandard3(subseqCode, boundsHead, start, null);
  rejectPacketOperation(() => boundSlice(corruptMiddle));
  assert.deepEqual(vm.javascript.list(boundSlice(shortOne), x => vm.javascript.integer(x)), [1n]);
  assert.equal(call2(packetFunction("#'nthcdr"), shortOne, boundsHead), boundsTail);
  for (const name of ['logbitp', 'logtest']) {
    const code = canonicalCode(name), held = packetFunction(`#'${name}`);
    const captured = (x, y) => {
      vm.vm['native-return2'](integerOne, integerOne);
      const [value, , , , count] = vm.vm['native-fixed-call-captured'](held, x, y, null, null, 2);
      assert.equal(count, 1);
      return value;
    };
    const bit = name === 'logbitp';
    for (const apply of [(x, y) => callStandard2(code, x, y), (x, y) => call2(held, x, y), captured]) {
      for (const invalid of [privateArray, wrongSign, mixedInteger, corruptMiddle]) {
        rejectPacketOperation(() => apply(invalid, boxedOne));
        rejectPacketOperation(() => apply(integerOne, invalid));
      }
      assert.notEqual(apply(bit ? freshZero : integerOne, shortOne), null);
      for (const [value, number] of negativeLimbs)
        assert.equal(apply(bit ? 15 : 32768, value) !== null, (number & (1n << 15n)) !== 0n);
      assert.equal(apply(boxedOne, boxedOne) !== null, !bit);
    }
  }
  const missingDigits = rank1Clone(bValue, fields => {fields[magnitude] = null;});
  const invalidIntegers = [wrongSign, mixedInteger, missingDigits, corruptMiddle];
  // An integer decoder miss is not proof of a usable magnitude. Exercise
  // both ordinary binary dispatch and the loop accumulator's boxed fallback.
  const divideCode = canonicalCode('/'), gcdCode = canonicalCode('gcd');
  for (const invalid of invalidIntegers) {
    rejectPacketOperation(() => callStandard2(divideCode, freshOne, invalid));
    rejectPacketOperation(() => callStandard2(gcdCode, invalid, boxedOne));
    rejectPacketOperation(() => integerFlow(1, 0n, 0, invalid, 1n, 1, null));
    rejectPacketOperation(() => vm.vm['native-apply-list'](add, vm.vm['native-cons'](invalid, null), 3));
    rejectPacketOperation(() => vm.vm['native-apply-list'](add, vm.vm['native-list2'](freshOne, invalid), 3));
    rejectPacketOperation(() => vm.vm['native-mul-integer'](invalid, boxedOne));
  }
  rank1Equal(vm.vm['native-apply-list'](add, vm.vm['native-list2'](shortOne, freshZero), 3), freshOne);
  // A one-digit denominator of one must reduce to an integer. A low
  // digit of one in a longer magnitude does not make it a unit.
  for (const scalar of [freshOne, boxedOne]) {
    rank1Equal(callStandard2(divideCode, shortOne, scalar), freshOne);
    rank1Equal(callStandard2(divideCode, scalar, shortOne), freshOne);
  }
  rank1Equal(callStandard2(divideCode, freshOne, withLimbs(bValue, 1, 1)),
    callStandard2(divideCode, freshOne, 32769));
  rank1Equal(callStandard2(gcdCode, boxedOne, shortOne), freshOne);
  rank1Equal(integerFlowBox(...integerFlow(1, 0n, 0, boxedOne, 1n, 1, null)), freshZero);
  const rawIntegerLength = vm.vm['native-integer-length-inline'];
  const rawCodeChar = vm.vm['native-code-character-inline'];
  for (const raw of [rawIntegerLength, rawCodeChar])
    for (const invalid of [foreign, privateArray, ...invalidIntegers])
      rejectPacketOperation(() => raw(invalid));
  const shortCode = withLimbs(bValue, 65);
  assert.equal(vm.javascript.integer(vm.vm['native-character-code-inline'](rawCodeChar(shortCode))), 65n);
  assert.equal(vm.javascript.integer(rawIntegerLength(shortCode)), 7n);
  for (const [name, expected] of [['integer-length', 16n], ['logcount', 1n], ['lognot', 32768n]]) {
    const held = packetFunction(`#'${name}`);
    for (const invalid of invalidIntegers) rejectPacketOperation(() => call1(held, invalid));
    // The complement of -(2^15 + 1) has one bit set in its second limb.
    assert.equal(vm.javascript.integer(call1(held, withLimbs(aValue, 1, 1))), expected);
  }
  // The evaluator specializes both induction-variable and constant collection.
  // Reversed bounds keep the rejection probes finite even if a check is lost.
  const collectBounds = packetFunction('(lambda (start stop) (loop for i from start below stop collect i))');
  const collectConstant = packetFunction('(lambda (start stop) (loop for i from start to stop collect 7))');
  const collected = (fn, a, b) => vm.javascript.list(call2(fn, a, b), x => vm.javascript.integer(x));
  for (const fn of [collectBounds, collectConstant]) {
    for (const invalid of invalidIntegers) {
      rejectPacketOperation(() => call2(fn, invalid, aValue));
      rejectPacketOperation(() => call2(fn, bValue, invalid));
    }
  }
  const shortMinusOne = withLimbs(aValue, 1);
  for (const [a, b] of [[shortMinusOne, shortOne], [shortMinusOne, boxedOne], [-1, shortOne],
    [shortMinusOne, rank1Value('1/2')]])
    assert.deepEqual(collected(collectBounds, a, b), [-1n, 0n]);
  assert.deepEqual(collected(collectConstant, shortMinusOne, shortOne), [7n, 7n, 7n]);
  rejectBitOperands(missingDigits);
  rejectByteCount(missingDigits);
  const readSvref = packetFunction("#'svref");
  const writeSvref = packetFunction("#'(setf svref)");
  for (const forged of [missingDigits, shortOne]) {
    for (const read of [vm.vm['native-svref'], (v, i) => call2(readSvref, v, i)])
      rejectPacketOperation(() => read(indexed, forged));
    for (const write of [vm.vm['native-set-svref'], (x, v, i) => vm.vm['native-call3'](writeSvref, x, v, i)])
      rejectPacketOperation(() => write(boxedOne, indexed, forged));
    assert.equal(vm.vm['native-svref'](indexed, 0), null);
  }
  for (const [index, invalid] of [[0, 32768], [3, -1]]) {
    const original = readDigit(bigintDigits, index);
    setDigit(bigintDigits, index, invalid);
    try {
      rejectBitOperands(aValue);
      rejectPacketOperation(() => multiplyInteger(aValue, bValue));
      rejectPacketOperation(() => multiplyInteger(bValue, aValue));
      rejectPacketOperation(() => nativeMod(bValue, aValue));
    } finally {
      setDigit(bigintDigits, index, original);
    }
    assert.equal(vm.javascript.integer(multiplyInteger(aValue, bValue)), -aNumber * bNumber);
    const remainder = bNumber % aNumber;
    assert.equal(vm.javascript.integer(nativeMod(bValue, aValue)), remainder - aNumber);
  }
  assert.equal(vm.javascript.integer(multiplyInteger(aValue, aValue)), aNumber * aNumber);
  assert.equal(vm.javascript.integer(aValue), -aNumber);
  assert.equal(vm.javascript.integer(bValue), bNumber);
  for (const [name, expected] of [['1+', 1n], ['1-', -1n], ['-', 0n]])
    wideInteger(vm.vm['native-standard-call1'](canonicalCode(name), boxedInteger(0n)), expected);
  // Native unary ingress accepts restored scalar boxes as well as fresh
  // immediates and bignums. Carry/borrow and promotion must leave shared
  // input snapshots intact, including across complete base-2^15 limbs.
  for (const name of ['1+', '1-']) {
    const step = name === '1+' ? 1n : -1n, code = canonicalCode(name);
    const held = packetFunction(`#'${name}`);
    for (const apply of [x => vm.vm['native-standard-call1'](code, x), x => call1(held, x),
      x => vm.vm['native-apply-list'](held, vm.vm['native-cons'](x, null), 3)]) {
      for (const invalid of [privateArray, ...invalidIntegers])
        rejectPacketOperation(() => apply(invalid));
      assert.equal(vm.javascript.integer(apply(shortOne)), 1n + step);
    }
    for (const bits of [30n, 63n, 75n, 150n]) {
      for (const number of [(1n << bits) - 1n, 1n << bits, -(1n << bits), -(1n << bits) + 1n]) {
        const inputs = [freshInteger(number)];
        if (number >= -(1n << 63n) && number < (1n << 63n)) inputs.push(boxedInteger(number));
        for (const input of inputs) {
          assert.equal(vm.javascript.integer(vm.vm['native-standard-call1'](code, input)), number + step);
          assert.equal(vm.javascript.integer(input), number, 'Unary arithmetic preserves shared integer snapshots.');
        }
      }
    }
  }
  for (const [name, expected] of [['add', 6n], ['sub', 4n], ['mul', 5n]])
    for (const suffix of ['', '-checked'])
      wideInteger(vm.vm[`native-${name}-int64${suffix}`](5n, 1n), expected);
  const large = 1n << 80n, largeValue = freshInteger(large);
  wideInteger(vm.vm['native-standard-call2'](canonicalCode('-'), largeValue,
    freshInteger(large - 7n)), 7n);
  wideInteger(vm.vm['native-standard-call2'](canonicalCode('-'), largeValue, largeValue), 0n);
  wideInteger(vm.vm['native-standard-call2'](canonicalCode('*'), largeValue, freshZero), 0n);
  const promoted = vm.vm['native-add-int64-checked']((1n << 63n) - 1n, 1n);
  wideInteger(vm.vm['native-standard-call2'](canonicalCode('-'), promoted, freshOne), (1n << 63n) - 1n);
  check(`(and (typep (- (expt 2 80) (- (expt 2 80) 7)) 'fixnum)
    (not (typep (- (expt 2 80) (- (expt 2 80) 7)) 'bignum)))`);
  const narrowedInteger = packetFunction(`(compile-native '(lambda (x)
    (declare (optimize (safety 0) (debug 0)))
    (if (integerp x)
        (if (>= x 0) (if (< x 10) (+ x 1) x) x)
        0)))`);
  for (const number of [-1073741825n, -1n, 0n, 5n, 9n, 10n, 1073741823n, 1073741824n]) {
    const expected = number >= 0n && number < 10n ? number + 1n : number;
    for (const value of [vm.vm['native-int64'](number), boxedInteger(number)]) {
      // Exercise range-based arithmetic with an actual heap operand, even
      // for small values. A newly computed result can use either scalar tier.
      assert.equal(typeof value, 'object');
      const result = vm.vm['native-call1'](narrowedInteger, value);
      assert.equal(vm.javascript.integer(result), expected);
      assert.equal(vm.javascript.integer(value), number);
    }
  }
  const provenInteger = packetFunction(`(compile-native '(lambda (x)
    (declare (optimize (safety 1) (debug 0))) (+ (logand x 7) 1)))`);
  assert.equal(vm.javascript.integer(vm.vm['native-call1'](provenInteger, boxedInteger(5n))), 6n);
  recover();

  const reject = (source, reason, conditionType = 'compiler-input-error') => {
    const output = evaluate(`(handler-case (progn ${source} :unexpected-acceptance)
      (${conditionType} (condition) (princ-to-string condition)))`);
    assert.doesNotMatch(output, /:UNEXPECTED-ACCEPTANCE/, source);
    assert.match(output, reason, source);
    assert.match(output, /Input:/, 'The condition identifies the offending input.');
    assert.ok(output.length < 4096, 'Malformed graphs must have bounded diagnostics.');
    recover();
  };
  // Malformed source spines must fail before unchecked evaluator traversal;
  // repairing the same source must leave all subsequent values intact.
  check(await fs.readFile(new URL('./soundness-local-functions.lisp', import.meta.url), 'utf8'));
  for (const tail of ['arguments', ':dotted']) {
    check(`(let* ((arguments (list 1 nil 3 :fourth :fifth))
        (last (last arguments)) (form (cons 'values arguments)) (rejected nil))
      (setf (cdr last) ${tail})
      (handler-case (eval form)
        (type-error (condition)
          (setq rejected (and (eq (type-error-datum condition) arguments)
            (type-error-expected-type condition)))))
      (setf (cdr last) nil)
      (and rejected
        (equal (multiple-value-list (eval form)) '(1 nil 3 :fourth :fifth))))`);
  }
  for (const tail of ['arguments', ':dotted']) {
    check(`(let* ((arguments (list 1 2 3 4 5))
        (last (last arguments)) (form (cons '+ arguments)) (rejected nil))
      (setf (cdr last) ${tail})
      (handler-case (eval form)
        (type-error (condition)
          (setq rejected (and (consp (type-error-datum condition))
            (type-error-expected-type condition)))))
      (setf (cdr last) nil)
      (and rejected (equal (multiple-value-list (eval form)) '(15))))`);
  }
  // APPLY's public boundary requires a proper final list even though the
  // private destructuring binder also accepts finite dotted spines.
  for (const tail of ['arguments', ':dotted']) {
    check(`(let* ((arguments (list 1 nil 3)) (end (last arguments))
        (native (compile-native '(lambda (arguments) (apply #'list arguments)))))
      (every (lambda (function)
        (setf (cdr end) ${tail})
        (let ((rejected
            (handler-case (progn (funcall function arguments) nil)
              (type-error (condition)
                (and (type-error-expected-type condition)
                  (plusp (length (princ-to-string condition))))))))
          (setf (cdr end) nil)
          (and rejected (equal (funcall function arguments) '(1 nil 3)))))
        (list (lambda (arguments) (apply #'list arguments)) native)))`);
  }
  for (const [source, reason] of [
    ["(compile-native '(lambda (x . tail) x))", /dotted tail/],
    ["(compile-native '(lambda (x x) x))", /duplicate parameter/],
    ["(compile-native '(lambda (&rest &key) nil))", /lambda-list keyword/],
    ["(compile-native '(lambda (&optional (x nil &rest)) x))", /lambda-list keyword/],
    ["(compile-native '(lambda () (multiple-value-bind (x))))", /value form/],
    ["(compile-native '(lambda () (multiple-value-bind (x x) (values 1 2) x)))", /duplicate variable/],
    ["(compile-native '(lambda () (multiple-value-bind (x . y) (values 1 2) x)))", /dotted tail/],
    ["(compile-native '(lambda () (multiple-value-bind (:constant) 1 nil)))", /nonconstant variable/],
    [`(let ((variables (list 'x))) (setf (cdr variables) variables)
       (compile-native (list 'lambda nil (list 'multiple-value-bind variables nil nil))))`, /circular list/],
    ["(compile-native '(lambda () (declare (optimize (safety 4))) nil))", /level from 0 through 3/],
    ["(compile-native '(lambda (x) (declare (type (array t (-1)) x)) x))", /array dimension/],
    ["(compile-native '(lambda (x) (declare (type (satisfies) x)) x))", /symbol naming a predicate/],
    ["(compile-native '(lambda (x) (declare (type (satisfies 17) x)) x))", /symbol naming a predicate/],
    ["(compile-native '(lambda (x) (declare (type (and integer satisfies) x)) x))", /predicate name/],
    ["(compile-native '(lambda (x) (declare ((12) x)) x))", /symbol naming the compound type/],
    ["(compile-native '(lambda (x) (declare ((integer 0 2) 12)) x))", /variable name/],
    ["(compile-native '(lambda (x) (declare ((integer . 2) x)) x))", /dotted tail/],
    [`(let ((form (list 'progn nil))) (setf (second form) form)
       (compile-to-hir (list 'lambda nil form)))`, /circular executable/],
    [`(let ((parameters (list 'x))) (setf (cdr parameters) parameters)
       (compile-to-hir (list 'lambda parameters 'x)))`, /circular list/],
    [`(let ((type (list 'array nil '(5)))) (setf (second type) type)
       (compile-to-hir (list 'lambda '(x) (list 'declare (list 'type type 'x)) 'x)))`, /circular type/],
    [`(let ((type (list 'and nil))) (setf (second type) type)
       (compile-to-hir (list 'lambda '(x) (list 'declare (list type 'x)) 'x)))`, /circular type/],
    [`(let ((part (list 'and nil))) (setf (second part) part)
       (compile-to-hir (list 'lambda '(x) (list 'declare (list 'type (list 'complex part) 'x)) 'x)))`, /circular type/],
    ['(compile-native-module 4)', /module definitions/],
    ['(emit-native-module #())', /HIR unit/],
    ['(infer-hir-types nil)', /HIR unit/],
    ['(native-read-uleb #(128) 0)', /truncated/],
    ['(native-read-sleb #(128 128 128 128 128 128 128 128 128 128 0) 0)', /exceeds 64 bits/],
  ]) reject(source, reason);
  // Reachability analysis consumes source without expanding opaque macro
  // operands. Their dotted or cyclic data must not become executable code.
  evaluate(`(defmacro soundness-scanner-syntax (&rest syntax)
    (declare (ignore syntax)) (error "Reachability must not expand macros.")) (values)`);
  check(`(let ((operand (cons 'scanner-first 'scanner-rest)))
    (setf (cdr operand) operand)
    (multiple-value-bind (references barriers)
        (form-references (list 'soundness-scanner-syntax operand))
      (and barriers
        (member (list :literal (symbol-key 'scanner-first)) references :test #'equal) t)))`);
  check(`(and
    (nth-value 1 (form-references
      '(lambda (node) (loop :for (a . b) :in node :collect a))))
    (nth-value 1 (form-references
      '(macrolet ((pattern ((a . b)) (list 'quote a))) (pattern (1 . 2))))) t)`);
  const caseOperator = "(car (macroexpand '(case nil (otherwise nil))))";
  check(await fs.readFile(new URL('./soundness-file-parameters.lisp', import.meta.url), 'utf8'));
  // Private selection syntax keeps operator-looking keys opaque while writes
  // in its executable key form and bodies still invalidate function values.
  check(`(let ((key (list 'multiple-value-bind)))
    (setf (cdr key) key)
    (let ((form (list ${caseOperator} 0 nil
                  (list (list key) '(values 42)))))
      (and (not (nth-value 1 (form-written-variables form)))
        (member (list :literal (symbol-key 'multiple-value-bind))
          (form-references form) :test #'equal) t)))`);
  check(`(every (lambda (selection)
      (member (list :indirect-call (symbol-name 'funcall))
        (nth-value 1 (form-references
          (list 'let '((fn (lambda (x) x)))
            (cons ${caseOperator} selection) '(funcall fn 42))))
        :test #'equal))
    '((0 (setq fn (soundness-scanner-producer))
        (multiple-value-bind (values 42)))
      (2 nil
        ((multiple-value-bind setq) (setq fn (soundness-scanner-producer))))))`);
  check(`(and
    (every (lambda (mode)
      (nth-value 1 (form-written-variables
        (list ${caseOperator} mode 'fn
          '((satisfies soundness-scanner-syntax) (values 42)))))) '(1 3 4 5))
    (nth-value 1 (form-written-variables
      (list ${caseOperator} 0 nil
        '(otherwise (declare (special fn)) fn)))) t)`);
  // Retained standard MVB syntax is executable binding structure. Its body
  // must mask outer function-value facts before reachability removes roots.
  check(`(let* ((plain '(let ((fn (lambda (x) x)))
                         (multiple-value-bind (x) (values 42) (funcall fn x))))
      (plain-barriers (nth-value 1 (form-references plain)))
      (shadowed-barriers (nth-value 1 (form-references
        '(let ((fn (lambda (x) x)))
           (multiple-value-bind (fn) (soundness-scanner-producer) (funcall fn 42)))))))
    (and (not (nth-value 1 (form-written-variables plain)))
      (not (member "UNEXPANDED-MACRO" plain-barriers :test #'equal))
      (not (member (list :indirect-call (symbol-name 'funcall)) plain-barriers :test #'equal))
      (member (list :indirect-call (symbol-name 'funcall)) shadowed-barriers :test #'equal) t))`);
  for (const source of [
    "(form-references '(progn (+ 1 . 2)))",
    `(form-references '(flet ((soundness-scanner-syntax (x) x))
       (soundness-scanner-syntax (+ 1 . 2))))`,
    `(let ((form (list '+ 1))) (setf (cddr form) form) (form-references form))`,
    `(form-references (list ${caseOperator} 0 nil
       '(multiple-value-bind . 42)))`,
    `(let ((keys (list :key))) (setf (cdr keys) keys)
       (form-references (list ${caseOperator} 0 nil (list keys 42))))`,
    `(let ((clause (list 'multiple-value-bind))) (setf (cdr clause) clause)
       (form-references (list ${caseOperator} 0 nil clause)))`,
  ]) reject(source, /dotted tail|circular list/);
  reject(`(form-references (list ${caseOperator} 0))`, /mode and key form/);
  reject(`(form-references (list ${caseOperator} :invalid nil))`, /mode from 0 through 5/);
  reject(`(form-references (list ${caseOperator} 0 nil nil))`, /expected a key/);
  evaluate("(fmakunbound 'soundness-scanner-syntax) (values)");
  evaluate("(defmacro soundness-bad-expansion () '(let ((x 1 2)) x)) (values)");
  reject("(compile-native '(lambda () (soundness-bad-expansion)))", /binding/);
  // Preserving MVB bypasses its ordinary macro expansion, so both native and
  // file preparation must still validate a macro-produced binding structure.
  evaluate(`(defmacro soundness-bad-mvb ()
    '(multiple-value-bind (x x) (values 1 2) x)) (values)`);
  reject("(compile-native '(lambda () (soundness-bad-mvb)))", /duplicate variable/);
  reject(`(compile-native '(lambda ()
    (macrolet ((bad () '(multiple-value-bind (x x) (values 1 2) x))) (bad))))`, /duplicate variable/);
  check(`(let ((worker (compile-native '(lambda (producer)
      (symbol-macrolet ((item :outer))
        (macrolet ((next () '(funcall producer item)))
          (multiple-value-bind (item absent) (next)
            (values item absent))))))))
    (equal (multiple-value-list (funcall worker (lambda (outer) (list outer)))) '((:outer) nil)))`);
  vm.mountFile('/soundness-mvb.lisp', `(in-package :miricl-compiler)
    (defun soundness-file-mvb () (soundness-bad-mvb))`);
  reject('(compile-file "/soundness-mvb.lisp" :verbose nil)', /duplicate variable/);
  vm.mountFile('/soundness-mvb.lisp', `(in-package :miricl-compiler)
    (defun soundness-file-mvb ()
      (multiple-value-bind (x y) (values 42) (values x y)))`);
  check(`(and (pathnamep (compile-file "/soundness-mvb.lisp" :verbose nil))
    (load "/soundness-mvb.wasm")
    (equal (multiple-value-list (soundness-file-mvb)) '(42 nil)))`);
  // Dead code in a raw debugging form is still compiler input. Exercise
  // both immediate emission and the delayed block flush before publication.
  await vm.mountFile('/soundness-dead-binding.lisp',
    await fs.readFile(new URL('./fixtures/dead-file-binding.lisp', import.meta.url), 'utf8'));
  const publishedMvb = await vm.readFile('/soundness-mvb.wasm');
  for (const block of ['nil', 't']) {
    reject(`(compile-file "/soundness-dead-binding.lisp" :output-file "/soundness-mvb.wasm"
      :compact t :verbose nil :block-compile ${block})`, /duplicate variable/);
    assert.deepEqual(await vm.readFile('/soundness-mvb.wasm'), publishedMvb);
  }
  check(`(and (pathnamep (compile-file "/soundness-mvb.lisp" :compact t :verbose nil))
    (load "/soundness-mvb.wasm")
    (equal (multiple-value-list (soundness-file-mvb)) '(42 nil)))`);
  vm.mountFile('/soundness-case.lisp', `(in-package :miricl-compiler)
    (defun soundness-file-case (key)
      (let ((events nil))
        (case (progn (setq events (cons :key events)) key)
          (multiple-value-bind
            (setq events (cons :mvb events)) (values 42 events))
          ((setq) (setq events (cons :setq events)) (values 43 events))
          (otherwise (values 44 events)))))`);
  check(`(and (pathnamep (compile-file "/soundness-case.lisp" :verbose nil))
    (load "/soundness-case.wasm")
    (equal (multiple-value-list (soundness-file-case 'multiple-value-bind)) '(42 (:mvb :key)))
    (equal (multiple-value-list (soundness-file-case 'setq)) '(43 (:setq :key)))
    (equal (multiple-value-list (soundness-file-case :other)) '(44 (:key))))`);
  for (const [mutation, reason] of [
    ['(setf (hir-function-parent function) function)', /parent chain/],
    ['(setf (hir-block-id block) -1)', /block record or ID/],
    ['(setf (hir-instruction-opcode instruction) :unknown)', /unknown opcode/],
    ['(setf (hir-instruction-safety-level instruction) -1)', /safety level/],
    ['(push instruction (hir-block-instructions block))', /duplicate instruction placement/],
  ]) for (const consumer of ['emit-native-module', 'emit-hir-code', 'optimize-hir', 'infer-hir-types'])
    reject(`(let* ((unit (compile-to-hir '(lambda (x) (+ x 1))))
      (function (first (hir-unit-functions unit)))
      (block (first (hir-function-blocks function)))
      (instruction (first (hir-block-instructions block))))
    ${mutation} (${consumer} unit))`, reason);
  reject(`(let* ((unit (lower-source-to-hir
        '(lambda (value) (let ((context-value value))
                          (declare (special context-value)) context-value))))
      (function (first (hir-unit-functions unit)))
      (bind (find :dynamic-bind (hir-block-instructions (hir-function-entry function))
                  :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (setf (hir-value-kind (hir-instruction-output bind)) :single)
    (emit-hir-code unit))`, /must produce a dynamic environment/);
  // Type inference and native scalar admission depend on dominating definitions.
  for (const consumer of ['emit-native-module', 'infer-hir-types'])
    reject(`(let* ((unit (lower-source-to-hir '(lambda () (values 7 9))))
      (function (first (hir-unit-functions unit)))
      (block (hir-function-entry function))
      (instructions (hir-block-instructions block))
      (group (find :values instructions :key (lambda (instruction) (hir-instruction-opcode instruction))))
      (producer (hir-value-producer (first (hir-instruction-inputs group)))))
    (setf (hir-block-instructions block)
      (append (remove producer instructions) (list producer)))
    (${consumer} unit))`, /used before its definition/, 'hir-code-input-error');
  for (const consumer of ['emit-native-module', 'infer-hir-types'])
    reject(`(let* ((unit (lower-source-to-hir '(lambda (flag)
                      (if flag (values 17 29) (values 47 61)))))
      (function (first (hir-unit-functions unit)))
      (groups (loop for block in (hir-function-blocks function)
        for group = (find :values (hir-block-instructions block)
                      :key (lambda (instruction) (hir-instruction-opcode instruction)))
        when (and group (= 2 (length (hir-instruction-inputs group)))) collect group)))
    (setf (first (hir-instruction-inputs (first groups)))
          (first (hir-instruction-inputs (second groups))))
    (${consumer} unit))`, /does not dominate/, 'hir-code-input-error');
  reject(`(let* ((unit (lower-source-to-hir '(lambda (x) (values x *soundness-context*))))
      (function (first (hir-unit-functions unit)))
      (instructions (hir-block-instructions (hir-function-entry function)))
      (access (find :global-read instructions :key (lambda (instruction) (hir-instruction-opcode instruction))))
      (argument (find :argument instructions :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (setf (first (hir-instruction-inputs access)) (hir-instruction-output argument))
    (emit-native-module unit))`, /dynamic environment/, 'hir-code-input-error');
  for (const mutation of [
    '(setf (hir-instruction-attributes enter) (hir-instruction-attributes (block-entry child)))',
    '(setf (hir-target-token (first (hir-instruction-attributes enter))) (hir-function-environment root))',
  ]) reject(`(flet ((block-entry (function)
      (loop for block in (hir-function-blocks function) thereis
        (find :block-enter (hir-block-instructions block)
          :key (lambda (instruction) (hir-instruction-opcode instruction))))))
    (let* ((unit (lower-source-to-hir '(lambda ()
                   (block outer (values 1 (lambda () (block inner (values 2 3))))))))
           (root (first (hir-unit-functions unit)))
           (child (second (hir-unit-functions unit)))
           (enter (block-entry root)))
      ${mutation}
      (emit-native-module unit)))`, /target owner or token/, 'hir-code-input-error');
  check(`(multiple-value-bind (bytes literals)
      (emit-native-module (lower-source-to-hir '(lambda (flag)
                            (if flag (values 17 29) (values 47 61)))))
    (let ((function (compiler-primitive 17 bytes literals nil)))
      (and (equal (multiple-value-list (funcall function t)) '(17 29))
           (equal (multiple-value-list (funcall function nil)) '(47 61)))))`);
  // Public CALL metadata is validated before compiler internals or retained-code
  // serialization; malformed policy data must leave the compiler usable.
  for (const attributes of [':speed', '17', "'(:unknown)", "'(:speed :speed)",
    "(cons :speed :dotted)", "(let ((cycle (list :speed))) (setf (cdr cycle) cycle) cycle)"]) {
    reject(`(let* ((unit (lower-source-to-hir '(lambda (x) (soundness-unknown x))))
        (instructions (mapcan (lambda (function)
          (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
            (hir-function-blocks function))) (hir-unit-functions unit)))
        (call (find :call instructions :key (lambda (instruction) (hir-instruction-opcode instruction)))))
      (setf (hir-instruction-attributes call) ${attributes})
      (emit-native-module unit))`, /attribute|policy|dotted|circular/);
  }
  for (const selectEntry of [
    '(emit-native-module unit :entries (list function))',
    '(setf (hir-unit-functions unit) (cons function (remove function (hir-unit-functions unit)))) (emit-native-module unit)',
  ]) reject(`(let* ((unit (compile-to-hir '(lambda (x) (lambda () x))))
      (function (find-if (lambda (function) (hir-function-captures function)) (hir-unit-functions unit))))
    ${selectEntry})`, /entry requires a closure environment/);
  // Private activation reads carry checked attributes through public HIR and
  // the current wire codec. Ordinary lambda-list semantics live in ANSI tests.
  for (const consumer of ['emit-native-module', 'emit-hir-code'])
    reject(`(let* ((unit (lower-source-to-hir '(lambda (x &rest tail) x)))
        (function (first (hir-unit-functions unit)))
        (argument (find :argument (hir-block-instructions (hir-function-entry function))
                    :key (lambda (instruction) (hir-instruction-opcode instruction)))))
      (setf (hir-instruction-opcode argument) :check-arguments
            (hir-instruction-attributes argument) '(1 -1)
            (hir-instruction-effect argument) :check)
      (${consumer} unit))`, /no output/);
  for (const [opcode, attributes, reason] of [
    [':check-arguments', "'(#x80000000 -1)", /argument count/],
    [':argument', "'(#x80000000)", /index/],
    [':argument-present', "'(-1)", /index/],
    [':keyword-present', "'(#x80000000 :sample)", /index/],
    [':keyword-present', "'(0 17)", /symbol/],
    [':keyword-argument', "'(-1 :sample)", /index/],
    [':check-keywords', "'(0 (:sample . :tail) nil)", /dotted/],
    [':check-keywords', "'(0 (17) nil)", /symbol/],
    [':check-keywords', "'(0 (:sample) :yes)", /boolean/],
    [':check-keywords', "(let ((keys (list :sample))) (setf (cdr keys) keys) (list 0 keys nil))", /circular/],
  ]) reject(`(let* ((unit (lower-source-to-hir
        '(lambda (&optional (x nil xp) &key (sample nil sp)) (values x xp sample sp))))
      (instructions (mapcan (lambda (function)
        (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
          (hir-function-blocks function))) (hir-unit-functions unit)))
      (instruction (find ${opcode} instructions
        :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (setf (hir-instruction-attributes instruction) ${attributes})
    (emit-hir-code unit))`, reason);

  evaluate(`(defun soundness-keyword-wire ()
      (emit-hir-code (compile-to-hir
        '(lambda (&optional (x :default xp) &key ((soundness-key y) :other yp))
           (values x xp y yp)))))
    (defun soundness-keyword-descriptor-slot (wire)
      (let* ((payload (validate-hir-code wire))
             (functions (svref payload 1)))
        (loop for function across functions do
          (let ((scratch (make-array (+ 6 (svref function 7)) :initial-element 0)))
            (loop for block across (svref function 5) do
              (let ((pc 0) (code (svref block 2)))
                (loop while (< pc (length code)) do
                  (setq pc (read-hir-code-instruction code pc scratch))
                  (when (eq (first (svref *hir-code-operations* (svref scratch 0))) :check-keywords)
                    (return-from soundness-keyword-descriptor-slot (svref scratch 5))))))))
        (error "Missing keyword descriptor"))) (values)`);
  for (const descriptor of ["'(nil)", "'((17) nil)", "'((soundness-key . :tail) nil)",
    "'((soundness-key) :yes)",
    "(let ((keys (list 'soundness-key))) (setf (cdr keys) keys) (list keys nil))"]) {
    reject(`(let* ((wire (soundness-keyword-wire))
        (slot (soundness-keyword-descriptor-slot wire)))
      (setf (svref (svref wire 0) slot) ${descriptor})
      (load-hir-code wire))`, /keyword|symbol|circular|dotted/, 'hir-code-input-error');
  }
  check(`(let* ((wire (soundness-keyword-wire))
      (decoded (validate-hir-code wire))
      (slot (soundness-keyword-descriptor-slot wire))
      (interpreted (load-hir-code wire))
      (native (compile-native-hir (copy-hir-code decoded))))
    ;; Both loading and exporting privately copy executable keyword metadata.
    (setf (first (svref (svref wire 0) slot)) nil
          (second (svref (svref wire 0) slot)) t)
    (let ((exported (copy-hir-code decoded)))
      (setf (first (svref (svref exported 0) slot)) nil
            (second (svref (svref exported 0) slot)) t))
    (every (lambda (function)
      (and (equal (multiple-value-list (funcall function)) '(:default nil :other nil))
        (equal (multiple-value-list (funcall function nil 'soundness-key nil)) '(nil t nil t))
        (handler-case (progn (funcall function nil :unrecognized 1) nil) (program-error () t))
        (equal (multiple-value-list (funcall function 7 'soundness-key 9)) '(7 t 9 t))))
      (list interpreted native (load-hir-code (copy-hir-code decoded)))))`);
  evaluate("(fmakunbound 'soundness-keyword-wire) (fmakunbound 'soundness-keyword-descriptor-slot) (values)");
  // Capture metadata describes the actual closure environment. Public HIR
  // must not name an absent slot or mistake the private child-cache slot for
  // a binding, even when the individual records and operands are well formed.
  for (const [opcode, mutation, reason] of [
    [':capture', '(setf (hir-instruction-output instruction) nil)', /capture must produce/],
    [':capture', '(setf (hir-value-kind (hir-instruction-output instruction)) :dynamic)', /capture must produce/],
    [':capture', '(setf (first (hir-instruction-attributes instruction)) (length (hir-function-captures function)))', /index and identity/],
    [':capture', '(setf (second (hir-instruction-attributes instruction)) (second (hir-function-captures function)))', /index and identity/],
    [':capture', `(let* ((attrs (hir-instruction-attributes instruction))
                         (alias (copy-seq (second attrs))))
                    (setf (nth (first attrs) (hir-function-captures function)) alias
                          (second attrs) alias))`, /lexical cell allocation/],
    [':closure', '(setf (hir-instruction-inputs instruction) (cdr (hir-instruction-inputs instruction)))', /operand count/],
    [':closure', '(push (first (hir-instruction-inputs instruction)) (hir-instruction-inputs instruction))', /operand count/],
    [':closure', '(setf (hir-function-bindings function) nil)', /allocation/],
    [':closure', `(setf (hir-function-bindings (first (hir-instruction-attributes instruction)))
                      (hir-function-bindings function))`, /wrong function/],
  ]) reject(`(let* ((unit (compile-to-hir '(lambda (x y) (lambda () (values x y)))))
      (function (find-if (lambda (function)
        (find ${opcode} (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
          (hir-function-blocks function)) :key (lambda (instruction) (hir-instruction-opcode instruction)))) (hir-unit-functions unit)))
      (instruction (find ${opcode} (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
        (hir-function-blocks function)) :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    ${mutation} (emit-native-module unit))`, reason);
  // Sharing and literal cycles are valid inputs, unlike cyclic executable code.
  check(`(let ((object (list :cycle)) (shared '(+ x 1)))
    (setf (cdr object) object)
    (and (eq object (funcall (compile-native (list 'lambda nil (list 'quote object)))))
      (equal (funcall (compile-native (list 'lambda '(x) (list 'list shared shared))) 1) '(2 2))))`);
  // Optimization declarations survive retained-code round trips without
  // changing values or turning advisory metadata into an unchecked boundary.
  check(`(loop for space from 0 to 3 for speed in '(3 2 1 0)
      for effort from 0 to 3 always
      (let* ((source (list 'lambda '(x)
              (list 'declare (list 'optimize (list 'space space) (list 'speed speed)
                (list 'compilation-speed effort) '(debug 0))) '(values x nil)))
             (unit (compile-to-hir source))
             (wire (emit-hir-code-checked unit))
             (decoded (validate-hir-code wire))
             (exported (copy-hir-code decoded))
             (rebuilt (hir-code-to-unit-checked decoded))
             (expected (+ speed (* 4 space) (* 16 effort))))
        (and (= expected (hir-function-optimization-policy (first (hir-unit-functions unit))))
          (= expected (hir-function-optimization-policy (first (hir-unit-functions rebuilt))))
          (equalp wire exported)
          (every (lambda (function)
            (equal (multiple-value-list (funcall function 42)) '(42 nil)))
            (list (load-hir-code exported) (compile-native-hir exported))))))`);
  // Inline cost analysis must not execute an unknown macro to speculate about
  // its emitted body. The actual lowering gets its single expansion normally.
  evaluate(`(defvar *soundness-inline-expanded* nil)
    (defmacro soundness-inline-expansion (value)
      (when *soundness-inline-expanded* (error "Repeated speculative expansion"))
      (setq *soundness-inline-expanded* t)
      (list 'values value nil :expanded)) (values)`);
  for (const effort of [0, 3]) {
    check(`(let* ((*soundness-inline-expanded* nil)
        (function (compile-native '(lambda (x)
          (declare (optimize (speed 3) (space 1) (debug 0)
            (compilation-speed ${effort})))
          (flet ((worker (selected value)
                   (if selected (soundness-inline-expansion value) (values))))
            (declare (inline worker)) (worker t x))))))
      (and *soundness-inline-expanded*
        (equal (multiple-value-list (funcall function 42)) '(42 nil :expanded))
        (equal (multiple-value-list (funcall function 43)) '(43 nil :expanded))))`);
  }
  // OPTIMIZE is a free declaration: lambda initializers inherit their outer
  // scope. Whole-function sharing must conservatively retain both policies.
  check(`(let ((outer (compiler-primitive 52 nil)))
    (loop for space from 0 to 3 for speed in '(3 2 1 0)
      for effort from 0 to 3 always
      (let* ((source (list 'lambda '(x &optional (y x) &aux (z y))
              (list 'declare (list 'optimize (list 'space space) (list 'speed speed)
                (list 'compilation-speed effort) '(debug 0))) '(values z nil)))
             (unit (compile-to-hir source)) (wire (emit-hir-code-checked unit))
             (expected (+ (max speed (logand outer 3))
               (* 4 (min space (logand 3 (ash outer -2))))
               (* 16 (max effort (ash outer -4))))))
        (and (= expected (hir-function-optimization-policy (first (hir-unit-functions unit))))
          (every (lambda (function)
            (and (equal (multiple-value-list (funcall function 42)) '(42 nil))
                 (equal (multiple-value-list (funcall function 42 43)) '(43 nil))))
            (list (load-hir-code wire) (compile-native-hir wire)))))))`);
  for (const policy of ['-1', '64', 'nil'])
    reject(`(let* ((unit (compile-to-hir '(lambda () 42)))
        (function (first (hir-unit-functions unit))))
      (setf (hir-function-optimization-policy function) ${policy})
      (emit-native-module unit))`, /optimization policy/);
  for (const policy of ['-1', '256', 'nil'])
    reject(`(let* ((wire (emit-hir-code-checked (compile-to-hir '(lambda () 42))))
        (descriptor (svref (svref wire 1) 0)))
      (setf (svref descriptor (1- (length descriptor))) ${policy})
      (load-hir-code wire))`, /function descriptor/, 'hir-code-input-error');
  reject(`(let ((wire (emit-hir-code-checked (compile-to-hir '(lambda () (lambda (x) x))))))
    (initializer-hir-unit (vector :hir wire 1 (vector (vector most-positive-fixnum 0)))))`,
    /file call register/, 'hir-code-input-error');
  console.log('Soundness: compiler boundaries reject malformed graphs and recover.');

  for (const consumer of ['emit-native-module', 'emit-hir-code'])
    reject(`(let* ((unit (lower-source-to-hir
          '(lambda (flag) (if flag (values 1 2) (values 3 4)))))
        (function (first (hir-unit-functions unit)))
        (join (find-if (lambda (block) (hir-block-parameters block))
                       (hir-function-blocks function)))
        (parameters (hir-block-parameters join)))
      (setf (cdr parameters) parameters)
      (${consumer} unit))`, /circular/, 'compiler-input-error');

  for (const consumer of ['emit-native-module', 'emit-hir-code'])
    reject(`(let* ((unit (lower-source-to-hir
          '(lambda (flag) (if flag (values 1 2) (values 3 4)))))
        (function (first (hir-unit-functions unit)))
        (join (find-if (lambda (block) (hir-block-parameters block))
                       (hir-function-blocks function)))
        (instruction (first (hir-block-instructions (hir-function-entry function)))))
      (setf (hir-instruction-output instruction) (first (hir-block-parameters join)))
      (${consumer} unit))`, /output|producer/, 'compiler-input-error');

  for (const consumer of ['emit-native-module', 'emit-hir-code']) {
    for (const mutation of [
      '(setf (hir-value-owner output) (second (hir-unit-functions unit)))',
      '(setf (hir-value-producer output) (hir-function-entry function))',
    ]) reject(`(let* ((unit (lower-source-to-hir '(lambda () (lambda () 42))))
        (function (first (hir-unit-functions unit)))
        (instruction (find-if (lambda (instruction) (hir-instruction-output instruction))
                       (hir-block-instructions (hir-function-entry function))))
        (output (hir-instruction-output instruction)))
      ${mutation}
      (${consumer} unit))`, /output|owner|producer/, 'compiler-input-error');
  }

  // Captured writes need a shared cell on both sides of the closure.
  for (const consumer of ['infer-hir-types', 'emit-native-module', 'emit-hir-code'])
    for (const flag of ['captured', 'assigned'])
      reject(`(let* ((unit (compile-to-hir '(lambda (replacement)
          (declare (optimize (safety 1) (debug 0)))
          (let ((x 0))
            (flet ((change () (setq x replacement))) (change) x)))))
        (root (first (hir-unit-functions unit)))
        (binding (find 'x (hir-function-bindings root)
          :key (lambda (binding) (hir-binding-name binding)))))
      (setf (hir-binding-${flag}-p binding) nil)
      (${consumer} unit))`, new RegExp(`marked ${flag}`));
  check(`(let ((function (compile-native '(lambda (replacement)
        (declare (optimize (safety 1) (debug 0)))
        (let ((x 0))
          (flet ((change () (setq x replacement))) (change) x))))))
    (and (eq (funcall function :replacement) :replacement)
      (= (funcall function 1073741824) 1073741824)))`);

  // Block-group metadata is untrusted current-format input. Check both
  // callable loading and native reconstruction, with recovery after each
  // malformed descriptor. The scalar parameter field encodes register+1.
  for (const consumer of ['load-hir-code', 'compile-native-hir']) {
    reject(`(let* ((wire (emit-hir-code-checked (compile-to-hir
          '(lambda (flag) (declare (optimize (debug 0)))
             (if flag (values 1 2) (values 3 4))))))
        (descriptor (svref (svref wire 1) 0))
        (blocks (unpack-hir-blocks (svref descriptor 5)))
        (join (find-if (lambda (block) (plusp (svref block 0))) blocks)))
      (setf (svref join 0) (1+ (svref descriptor 1)))
      (setf (svref descriptor 5) (pack-hir-blocks blocks))
      (${consumer} wire))`, /block descriptor|parameter|register/, 'hir-code-input-error');
    reject(`(let* ((wire (emit-hir-code-checked (compile-to-hir '(lambda () 42))))
        (descriptor (svref (svref wire 1) 0)))
      (setf (svref descriptor 1) #x7fffffff)
      (${consumer} wire))`, /register count/, 'hir-code-input-error');
  }

  // Exercise the complete retained-code transport contract. Parallel DO stepping
  // permutes live locals across backedges; both branches assign a live value.
  check(`(let* ((wire (emit-hir-code (compile-to-hir
        '(lambda (n choose empty effect)
           (declare (optimize (debug 0)))
           (let ((state :seed))
             (do ((i n (1- i)) (a :a b) (b :b c) (c :c a))
                 ((zerop i) (if empty (values) (values a b c state)))
               (funcall effect i)
               (if choose (setq state (multiple-value-list (values a b)))
                          (setq state (multiple-value-list (values b c))))))))))
      (decoded (validate-hir-code wire))
      (exported (copy-hir-code decoded))
      (rebuilt (hir-code-to-unit exported)))
    (verify-hir rebuilt)
    (every (lambda (function)
      (let ((effects nil))
        (labels ((effect (i) (push i effects) (values :ignored :extra)))
          (and (equal (multiple-value-list (funcall function 0 t nil #'effect))
                      '(:a :b :c :seed))
               (null effects)
               (equal (multiple-value-list (funcall function 1 t nil #'effect))
                      '(:b :c :a (:a :b)))
               (equal effects '(1))
               (progn (setq effects nil)
                 (equal (multiple-value-list (funcall function 2 nil nil #'effect))
                        '(:c :a :b (:c :a))))
               (equal effects '(1 2))
               (null (multiple-value-list (funcall function 3 t t #'effect)))))))
      (list (load-hir-code exported) (compile-native-hir exported)
            (compile-native-hir (emit-hir-code rebuilt)))))`);
  console.log('Soundness: retained code preserves parallel loop transfers, effects and values, and rejects malformed metadata with recovery.');
  check(await fs.readFile(new URL('./soundness-hir-call-inputs.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-hir-locations.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-hir-control.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-hir-block-return.lisp', import.meta.url), 'utf8'));

  // Both file-lowering paths retain the snapshot and its scoped declaration
  // when a callback changes the captured original between reads.
  for (const lower of ['lower-source-to-hir', 'compile-to-hir'])
    check(`(let* ((wire (emit-hir-code-checked (${lower}
        '(lambda (x typed callback)
           (declare (optimize (safety 1) (debug 1)))
           (let ((snapshot x))
             (if typed
                 (locally (declare (fixnum snapshot))
                   (values snapshot (funcall callback (lambda (next) (setq x next)))
                           snapshot x (1+ snapshot)))
                 (values snapshot x)))))))
      (exported (copy-hir-code (validate-hir-code wire)))
      (rebuilt (hir-code-to-unit exported)))
    (every (lambda (function)
      (let ((updates 0))
        (flet ((update (write)
                 (incf updates) (funcall write :replacement) (values :updated :extra)))
          (and (equal (multiple-value-list (funcall function :outside nil #'update))
                      '(:outside :outside))
               (zerop updates)
               (equal (multiple-value-list (funcall function 41 t #'update))
                      '(41 :updated 41 :replacement 42))
               (= updates 1)))))
      (list (load-hir-code exported) (compile-native-hir exported)
            (compile-native-hir (emit-hir-code rebuilt)))))`);

  // Shared branch tails must remain valid through public retained-code
  // validation and reconstruction, including definitions no longer executed.
  check(`(let* ((wire (emit-hir-code (compile-to-hir
        '(lambda (flag callback) (declare (optimize (debug 0)))
           (if flag
             (progn (funcall callback :left) (funcall callback :tail))
             (progn (funcall callback :right) (funcall callback :tail)))))))
      (exported (copy-hir-code (validate-hir-code wire)))
      (rebuilt (hir-code-to-unit exported)))
    (verify-hir rebuilt)
    (every (lambda (function)
      (loop for flag in '(t nil) always (let ((events nil))
        (and (equal (multiple-value-list (funcall function flag (lambda (event)
                 (push event events) (values event nil :extra)))) '(:tail nil :extra))
          (equal (reverse events) (list (if flag :left :right) :tail))))))
      (list (load-hir-code exported) (compile-native-hir exported)
        (compile-native-hir (emit-hir-code rebuilt)))))`);

  // Construct corrupt wire using the private emitter only as a fixture. A
  // well-formed byte stream is not proof of lexical or control-flow semantics
  // when stored code is admitted to the unchecked native compiler.
  for (const [source, mutation, reason] of [
    ["(lambda () (lambda () 42))", `
      (let ((closure (find :closure (hir-block-instructions (first (hir-function-blocks function)))
                      :key (lambda (instruction) (hir-instruction-opcode instruction)))))
        (setf (hir-instruction-attributes closure) (list function)))`, /parent|lexical|circular|cycle/],
    ["(lambda (x) (if x (values 1 2) (values 3 4)))", `
      (let* ((join (find-if (lambda (block) (hir-block-parameters block)) (hir-function-blocks function)))
             (branch (find :branch (mapcar (lambda (block) (hir-block-terminator block))
                                    (hir-function-blocks function))
                       :key (lambda (instruction) (hir-instruction-opcode instruction)))))
        (setf (hir-instruction-attributes branch) (list join join)))`, /conditional|branch|parameter|block arguments/],
    ["(lambda (x) (if x (values 1 2) (values 3 4)))", `
      (let ((jump (find-if (lambda (instruction)
                    (and (eq (hir-instruction-opcode instruction) :jump)
                         (hir-block-parameters (first (hir-instruction-attributes instruction)))))
                   (mapcar (lambda (block) (hir-block-terminator block))
                     (hir-function-blocks function)))))
        (setf (hir-instruction-inputs jump) nil))`, /group|parameter|block arguments/],
  ]) reject(`(let* ((unit (compile-to-hir '${source}))
      (function (first (hir-unit-functions unit))))
    ${mutation}
    (compile-native-hir (emit-hir-code-checked unit)))`, reason, 'hir-code-input-error');

  // Group kinds determine the executable calling convention. They cannot be
  // forged into single-value certificates through the public HIR boundary.
  for (const [form, opcode] of [
    ['(lambda () (values nil nil))', ':values'],
    ['(lambda (f) (funcall f))', ':call'],
  ]) reject(`(let* ((unit (compile-to-hir '${form}))
      (function (first (hir-unit-functions unit)))
      (instruction (find ${opcode} (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
        (hir-function-blocks function)) :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (setf (hir-value-kind (hir-instruction-output instruction)) :single)
    (emit-native-module unit))`, /multiple-value group/);
  reject(`(let* ((unit (compile-to-hir '(lambda (x) (if x (values 1 2) (values 3 4)))))
      (function (first (hir-unit-functions unit)))
      (join (find-if (lambda (block) (hir-block-parameters block)) (hir-function-blocks function))))
    (setf (hir-value-kind (first (hir-block-parameters join))) :single)
    (emit-native-module unit))`, /multiple-value group|block arguments/);

  // The prover distinguishes zero values from one NIL and does not infer a
  // fixed result count from a union of different return counts.
  check(`(and (loop for count from 0 to 5 always
      (let* ((unit (compile-to-hir (list 'lambda nil (cons 'values (make-list count)))))
             (facts (hir-result-arities-checked unit)))
        (eql count (gethash (first (hir-unit-functions unit)) facts))))
    (let* ((unit (compile-to-hir '(lambda (x) (if x (values nil nil) (values)))))
           (facts (hir-result-arities-checked unit)))
      (null (gethash (first (hir-unit-functions unit)) facts))))`);
  // Closed-call facts belong to one emission. The default first entry remains
  // open even when valid public HIR also creates and calls its closure.
  check(`(let* ((unit (compile-to-hir '(lambda ()
        (declare (optimize (debug 0)))
        (flet ((worker (flag) (if flag :true :false)))
          (declare (notinline worker)) (worker nil)))))
      (worker (hir-local-function (hir-binding-local
        (find 'worker (hir-function-bindings (first (hir-unit-functions unit)))
          :key (lambda (binding) (hir-binding-name binding)))))))
    (setf (hir-unit-functions unit) (cons worker (remove worker (hir-unit-functions unit))))
    (verify-hir unit)
    (multiple-value-bind (bytes literals) (emit-native-module unit)
      (let ((native (compiler-primitive 17 bytes literals nil)))
        (and (eq :true (funcall native t)) (eq :false (funcall native nil))))))`);

  check(`(let* ((unit (compile-to-hir '(lambda ()
        (declare (optimize (debug 0)))
        (flet ((worker (flag) (if flag :true :false)))
          (declare (notinline worker)) (worker nil)))))
      (worker (hir-local-function (hir-binding-local
        (find 'worker (hir-function-bindings (first (hir-unit-functions unit)))
          :key (lambda (binding) (hir-binding-name binding))))))
      (before (emit-hir-code unit)))
    (and (verify-hir unit)
      (multiple-value-bind (bytes literals) (emit-native-module unit)
        (eq :false (funcall (compiler-primitive 17 bytes literals nil))))
      (equalp before (emit-hir-code unit))
      (multiple-value-bind (bytes literals) (emit-native-module unit :entries (list worker))
        (let ((native (compiler-primitive 17 (cons bytes 0) (first literals) nil)))
          (and (eq :true (funcall native t)) (eq :false (funcall native nil)))))
      (equalp before (emit-hir-code unit))
      (progn
        (setf (hir-unit-functions unit) (cons worker (remove worker (hir-unit-functions unit))))
        (verify-hir unit)
        (multiple-value-bind (bytes literals) (emit-native-module unit)
          (let ((native (compiler-primitive 17 bytes literals nil)))
            (and (eq :true (funcall native t)) (eq :false (funcall native nil))))))))`);

  // Public value-list order is independent of IDs. A long forwarded closure
  // alias returned to outside callers must keep unrestricted arguments.
  check(`(let* ((unit (compile-to-hir '(lambda () (declare (optimize (debug 0)))
                 (flet ((worker (flag) (if flag :true :false)))
                   (declare (notinline worker)) (worker nil)))))
       (root (first (hir-unit-functions unit)))
       (closure (loop for block in (hir-function-blocks root)
                      thereis (find :closure (hir-block-instructions block)
                                :key (lambda (i) (hir-instruction-opcode i)))))
       (exit (find-if (lambda (b) (eq :return (hir-instruction-opcode (hir-block-terminator b))))
                     (hir-function-blocks root)))
       (value (hir-instruction-output closure)) (chain nil))
  (dotimes (index 120)
    (let* ((out (make-hir-value-record (hir-function-value-count root) :single root nil t))
           (copy (make-hir-instruction-record :copy (list value) out nil nil :pure)))
      (incf (hir-function-value-count root)) (push out (hir-function-values root))
      (setf (hir-value-producer out) copy) (push copy chain) (setq value out)))
  (let* ((out (make-hir-value-record (hir-function-value-count root) :multiple root nil t))
         (group (make-hir-instruction-record :values (list value) out nil nil :pure)))
    (incf (hir-function-value-count root)) (push out (hir-function-values root))
    (setf (hir-value-producer out) group
          (hir-block-instructions exit) (append (hir-block-instructions exit) (nreverse chain) (list group))
          (hir-instruction-inputs (hir-block-terminator exit)) (list out)
          (hir-function-values root) (reverse (hir-function-values root))))
  (verify-hir unit)
  (multiple-value-bind (bytes literals) (emit-native-module unit)
    (let ((callback (funcall (compiler-primitive 17 bytes literals nil))))
      (and (eq :true (funcall callback t)) (eq :false (funcall callback nil))))))`);

  // Explicit sibling exports share their lexical literal bank in every entry
  // order, including an exported parent beside its no-capture children.
  check(`(let* ((unit (compile-to-hir '(lambda () (declare (optimize (debug 0)))
                  (flet ((one (flag) (if flag :one-true :one-false))
                         (two (flag) (if flag :two-true :two-false)))
                    (declare (notinline one two)) (values (one nil) (two nil))))))
       (root (first (hir-unit-functions unit)))
       (one (hir-local-function (hir-binding-local (find 'one (hir-function-bindings root)
                           :key (lambda (b) (hir-binding-name b))))))
       (two (hir-local-function (hir-binding-local (find 'two (hir-function-bindings root)
                           :key (lambda (b) (hir-binding-name b)))))))
  (verify-hir unit)
  (loop for entries in (list (list one two) (list two one) (list root one two) (list two one root)) always
    (multiple-value-bind (bytes literals) (emit-native-module unit :entries entries)
      (loop for entry in entries for bank in literals for index from 0 always
        (let ((function (compiler-primitive 17 (cons bytes index) bank nil)))
          (cond ((eq entry root) (equal (multiple-value-list (funcall function)) '(:one-false :two-false)))
                ((eq entry one) (and (eq (funcall function t) :one-true) (eq (funcall function nil) :one-false)))
                (t (and (eq (funcall function t) :two-true) (eq (funcall function nil) :two-false)))))))))`);

  // Factory entries escape through ordinary list construction, including the
  // default-all entry selection. Only explicitly private helpers are closed.
  for (const entries of ['', ":entry-points '(soundness-ipcp-root)", ':entry-points nil']) {
    check(`(let ((module (compile-native-module
        '((defun soundness-ipcp-worker (flag)
            (declare (optimize (debug 0))) (if flag :true :false))
          (defun soundness-ipcp-root ()
            (declare (notinline soundness-ipcp-worker) (optimize (debug 0)))
            (soundness-ipcp-worker nil))) :inline nil ${entries})))
      ${entries === ':entry-points nil' ? '(null module)' : `(and
        (eq :false (funcall (cdr (assoc 'soundness-ipcp-root module))))
        ${entries === '' ? `(let ((worker (cdr (assoc 'soundness-ipcp-worker module))))
          (and (eq :true (funcall worker t)) (eq :false (funcall worker nil))))` : 't'})`})`);
  }

  // The retained leaf can feed a raw consumer only while its ingress and
  // successful value count are closed. Boxed fallback retains ordinary CL.
  for (const [input, expected] of [
    ['1073741824', '1073741829'], ['-2', '3'],
    ['9223372036854775807', '9223372036854775812'],
  ]) {
    check(`(let* ((module (compile-native-module
        '((defun soundness-scalar-entry ()
            (declare (optimize (debug 0) (safety 1) (speed 3) (space 1)))
            (locally (declare (notinline soundness-scalar-leaf))
              (+ (soundness-scalar-leaf ${input}) 3)))
          (defun soundness-scalar-leaf (argument)
            (declare (optimize (debug 0) (safety 1))) (+ argument 2)))
        :entry-points '(soundness-scalar-entry) :inline nil)))
      (equal (multiple-value-list (funcall (cdr (assoc 'soundness-scalar-entry module))))
        '(${expected})))`);
  }
  for (const [body, expected] of [
    ['(values)', 'nil'], ['(values (+ argument 2) :extra)', '(1073741826 :extra)'],
  ]) {
    check(`(let* ((module (compile-native-module
        '((defun soundness-scalar-entry (full)
            (declare (optimize (debug 0) (safety 1) (speed 3) (space 1)))
            (if full (soundness-scalar-leaf 1073741824)
                (list (soundness-scalar-leaf 1073741824))))
          (defun soundness-scalar-leaf (argument)
            (declare (ignorable argument) (optimize (debug 0) (safety 1))) ${body}))
        :entry-points '(soundness-scalar-entry) :inline nil))
        (entry (cdr (assoc 'soundness-scalar-entry module))))
      (and (equal (multiple-value-list (funcall entry t)) '${expected})
           (equal (funcall entry nil) (list (first '${expected})))))`);
  }
  for (const debug of [0, 2]) check(`(let ((package (make-package "SOUNDNESS-SCALAR-CALLS" :use nil)))
    (unwind-protect
      (let ((leaf (intern "LEAF" package)))
        (export leaf package)
        (setf (symbol-function leaf) (lambda (x) (values x :before)))
        (let* ((module (compile-native-module
                  \`((defun soundness-scalar-entry (mode)
                      (declare (optimize (debug 0) (safety 1) (speed 3) (space 1)))
                      (case mode (:escape (function ,leaf))
                        (:global (funcall ',leaf 7))
                        (otherwise (+ (,leaf 1073741824) 3))))
                    (defun ,leaf (argument)
                      (declare (optimize (debug ${debug}) (safety 1))) (+ argument 2)))
                  :entry-points '(soundness-scalar-entry) :inline nil))
               (entry (cdr (assoc 'soundness-scalar-entry module)))
               (escaped (funcall entry :escape)))
          (and (equal (multiple-value-list (funcall entry :global)) '(7 :before))
               (progn (setf (symbol-function leaf) (lambda (x) (values x :after))) t)
               (equal (multiple-value-list (funcall entry :global)) '(7 :after))
               (equal (multiple-value-list (funcall entry :direct)) '(1073741829))
               (eql (funcall escaped 0.5d0) 2.5d0)
               (= (funcall escaped 9223372036854775808) 9223372036854775810)
               (handler-case (progn (funcall escaped "invalid") nil) (type-error () t))
               (= (funcall escaped 40) 42))))
      (delete-package package)))`);

  check(await fs.readFile(new URL('./soundness-integer-flow.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-map-output.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-bit-measures.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-predicates.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-escape.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-double-flow.lisp', import.meta.url), 'utf8'));
  check(await fs.readFile(new URL('./soundness-float-traps.lisp', import.meta.url), 'utf8'));

  // A character read remains an observation across the fixed call and a
  // callback. The caller uses the old character and the live destination.
  check(`(let* ((module (compile-native-module
      '((defun soundness-character-leaf (text)
          (declare (optimize (debug 0) (safety 1)))
          (char text 0))
        (defun soundness-character-entry (text output transition)
          (declare (notinline soundness-character-leaf)
                   (optimize (debug 0) (safety 1) (speed 3) (space 1)))
          (let ((observed (soundness-character-leaf text)))
            (funcall transition)
            (setf (aref output 0) (logxor (char-code observed) 255)))
          (values nil :stored)))
      :entry-points '(soundness-character-entry) :inline nil))
    (entry (cdr (assoc 'soundness-character-entry module)))
    (text (make-array 1 :element-type 'character :initial-element (code-char #x1f642)))
    (output (make-array 1 :element-type 'fixnum :adjustable t :initial-element 0))
    (backing (make-array 3 :element-type 'fixnum :initial-contents '(11 12 13)))
    (effects 0))
    (and (equal (multiple-value-list
                 (funcall entry text output
                   (lambda ()
                     (incf effects)
                     (setf (char text 0) (code-char 0))
                     (assert (eq output (adjust-array output 1 :displaced-to backing
                                                       :displaced-index-offset 1))))))
                '(nil :stored))
         (= (aref backing 1) (logxor #x1f642 255))
         (eq :invalid (catch 'read-error
                        (handler-bind ((error (lambda (condition)
                                                (declare (ignore condition))
                                                (throw 'read-error :invalid))))
                          (funcall entry 27 output (lambda () (incf effects))))))
         (= effects 1)
         (equal (multiple-value-list (funcall entry text output (lambda () (incf effects))))
                '(nil :stored))
         (= effects 2) (= 255 (aref output 0))))`);

  // Primary truth cannot discard an ordinary worker call, its argument
  // effects, a secondary VALUES error, or the distinction between groups.
  for (const returned of ['(values)', '(values nil)', '(values nil :second :third)']) {
    check(`(let ((effects nil) (function (compile-native '(lambda (effect full)
          (declare (optimize (debug 0)))
          (flet ((worker (left right)
                   (funcall effect :body) ${returned}))
            (declare (notinline worker))
            (if full
              (multiple-value-list (worker (funcall effect :left) (funcall effect :right)))
              (if (worker (funcall effect :left) (funcall effect :right)) :true :false)))))))
      (and (eq :false (funcall function (lambda (event) (push event effects)) nil))
        (equal effects '(:body :right :left))
        (progn (setq effects nil)
          (and (equal (funcall function (lambda (event) (push event effects)) t)
                      '${returned === '(values)' ? 'nil' : returned === '(values nil)' ? '(nil)' : '(nil :second :third)'})
            (equal effects '(:body :right :left))))))`);
  }
  check(`(let ((events nil) (function (compile-native '(lambda (effect bad)
        (declare (optimize (debug 0)))
        (flet ((worker (x)
                 (declare (inline car) (optimize (safety 1)))
                 (funcall effect :body) (values nil (car x))))
          (declare (notinline worker))
          (if (worker (progn (funcall effect :argument) bad)) :true :false))))))
    (and (handler-case
        (progn (funcall function (lambda (event) (push event events)) :invalid) nil)
        (type-error () (equal events '(:body :argument))))
      (eq :false (funcall function (lambda (event) (push event events)) '(17)))))`);
  // Unsupported argument protocols keep their ordinary default/supplied-p
  // effects, and one malformed call must not seal the other call sites.
  check(`(let ((events nil) (function (compile-native '(lambda (effect)
        (declare (optimize (debug 0)))
        (flet ((worker (flag &optional (extra (progn (funcall effect :default) :default) supplied))
                 (values flag extra supplied)))
          (declare (notinline worker))
          (list (if (worker nil) :true :false)
                (multiple-value-list (worker nil :explicit))))))))
    (and (equal (funcall function (lambda (event) (push event events)))
                '(:false (nil :explicit t)))
      (equal events '(:default))))`);
  check(`(let ((function (compile-native '(lambda (bad effect)
        (declare (optimize (debug 0)))
        (flet ((worker (flag) (declare (ignore flag)) nil))
          (declare (notinline worker))
          (if bad (worker (funcall effect :first) (funcall effect :second))
            (if (worker nil) :true :false)))))) (events nil))
    (and (eq :false (funcall function nil (lambda (event) (push event events))))
      (handler-case
        (progn (funcall function t (lambda (event) (push event events))) nil)
        (program-error () (equal events '(:second :first))))
      (eq :false (funcall function nil (lambda (event) (push event events))))))`);
  console.log('Soundness: closed-call facts retain open entries, fresh emission ownership, effects, arity and complete value groups.');
  // A primary return fact describes successful returns; it cannot replace a
  // call that diverges. Interrupt it using the same VM boundary as ANSI, then
  // prove that ordinary compilation still works in the unwound VM.
  evaluate(`(setf (symbol-function 'soundness-ipcp-diverge)
    (compile-native '(lambda (flag)
      (declare (optimize (debug 0)))
      (labels ((worker (flag) (if flag nil (worker flag))))
        (declare (notinline worker))
        (if (worker flag) :true :false))))) (values)`);
  try {
    const context = createContext({run: () => evaluate('(soundness-ipcp-diverge nil)')});
    assert.throws(() => new Script('run()').runInContext(context, {timeout: 250}),
      error => error.code === 'ERR_SCRIPT_EXECUTION_TIMEOUT');
  } finally {vm.vm.unwind();}
  recover();

  // Wide, valid nonalias operands still consume provenance work. Keep this
  // graph proof-only: it deliberately exceeds the bounded audit's work cap.
  check(`(let* ((unit (lower-source-to-hir '(lambda (x effect)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (values y y)))
          (declare (notinline worker))
          (funcall #'worker (progn (funcall effect :operand) x))))))
      (root (first (hir-unit-functions unit)))
      (binding (find 'worker (hir-function-bindings root)
        :key (lambda (binding) (hir-binding-name binding))))
      (worker (hir-local-function (hir-binding-local binding)))
      (barriers (hir-optimization-barriers unit))
      (facts (hir-result-callees unit barriers))
      (call (find-if (lambda (instruction)
        (and (eq (hir-instruction-opcode instruction) :call)
          (eq worker (hir-result-callee (second (hir-instruction-inputs instruction)) facts))))
        (mapcan (lambda (block) (copy-list (hir-block-instructions block))) (hir-function-blocks root))))
      (callee (and call (second (hir-instruction-inputs call))))
      (group (find :values
        (mapcan (lambda (block) (copy-list (hir-block-instructions block))) (hir-function-blocks worker))
        :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (and (verify-hir unit) callee (null (hir-result-callee callee))
      (let ((sources (hir-primary-flow unit barriers)))
        (and (null (gethash callee sources))
          (progn (hir-local-callee-flow unit barriers sources) (gethash callee sources))))
      (progn
        (setf (hir-instruction-inputs group)
          (make-list 100000 :initial-element (first (hir-instruction-inputs group))))
        (verify-hir unit)
        (and (null (hir-result-callee callee (hir-result-callees unit barriers)))
          (let ((sources (make-hash-table :test 'eq)))
            (setf (gethash :retained sources) :retained)
            (hir-local-callee-flow unit barriers sources)
            (and (null (gethash callee sources))
              (eq :retained (gethash :retained sources))))))))`);
  // A small unproved call retains selected closure context, operand order
  // and the complete replacement return group after a conservative fallback.
  check(`(let* ((unit (compile-to-hir '(lambda (flag replacement capture x effect)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (values capture y)))
          (declare (notinline worker))
          (funcall (progn (funcall effect :selected) (if flag #'worker replacement))
            (progn (funcall effect :operand) x))))))
      (root (first (hir-unit-functions unit)))
      (return (find :return (mapcar (lambda (block) (hir-block-terminator block)) (hir-function-blocks root))
        :key (lambda (instruction) (hir-instruction-opcode instruction))))
      (call (hir-value-producer (first (hir-instruction-inputs return))))
      (effects nil)
      (replacement (lambda (y) (values :replacement y :extra))))
    (and (eq (hir-instruction-opcode call) :call)
      (null (hir-result-callee (second (hir-instruction-inputs call))
                 (hir-result-callees unit (hir-optimization-barriers unit))))
      (let ((native (compile-native-hir (emit-hir-code-checked unit))))
        (and (equal (multiple-value-list
                 (funcall native t replacement 17 19 (lambda (event) (push event effects)))) '(17 19))
          (equal effects '(:operand :selected))
          (progn (setq effects nil)
            (and (equal (multiple-value-list
                   (funcall native nil replacement 23 29 (lambda (event) (push event effects))))
                   '(:replacement 29 :extra))
              (equal effects '(:operand :selected))))))))`);
  // Executable same-code joins retain the selected closure's context and
  // operand effects. NOTINLINE keeps the worker out of the caller's body.
  for (const count of [2, 4]) for (const full of [false, true]) {
    const returned = ['capture', ...Array(count - 1).fill('y')].join(' ');
    const call = '(funcall selected (progn (funcall effect :operand) x))';
    check(`(let ((effects nil) (function (compile-native '(lambda (flag capture x effect)
          (declare (optimize (debug 0)))
          (flet ((worker (y) (declare (optimize (debug 0))) (values ${returned})))
            (declare (notinline worker))
            (let ((selected (if flag #'worker (values #'worker (funcall effect :branch)))))
              ${full ? `(multiple-value-list ${call})` : `(values ${call})`}))))))
      (and (equal (funcall function t 17 19 (lambda (x) (push x effects)))
                  ${full ? `'(17 ${Array(count - 1).fill('19').join(' ')})` : '17'})
        (equal effects '(:operand))
        (progn (setq effects nil)
          (and (equal (funcall function nil 23 29 (lambda (x) (push x effects)))
                      ${full ? `'(23 ${Array(count - 1).fill('29').join(' ')})` : '23'})
            (equal effects '(:operand :branch))))))`);
  }
  // Closed tuple forwarders retain each escaped closure's context and full
  // value group across calls that replace the ambient multiple-value state.
  for (const count of [2, 3]) {
    const names = ['a', 'b', 'c'].slice(0, count).join(' ');
    check(`(let* ((factory (compile-native '(lambda (capture)
          (declare (optimize (debug 0)))
          (flet ((leaf (x) (values capture x ${count === 3 ? 'nil' : ''})))
            (declare (notinline leaf))
            (flet ((forward (x)
                     (multiple-value-bind (${names}) (leaf x) (values ${names}))))
              (declare (notinline forward))
              (flet ((forward2 (x)
                       (multiple-value-bind (${names}) (forward x) (values ${names}))))
                (declare (notinline forward2))
                (lambda (x effect)
                  (multiple-value-prog1 (forward2 x) (funcall effect)))))))))
        (object (list :identity))
        (left (funcall factory object)) (right (funcall factory nil))
        (events nil) (snapshot nil))
      (and (loop for effect in
            (list (lambda () (push :effect events) (values))
                  (lambda () (push :effect events) (values :noise))
                  (lambda () (push :effect events) (values 1 2 3 4 5))) always
          (loop for entry in (list (list left object nil) (list right nil object)
                                   (list left object object)) always
            (progn (setq events nil)
              (let ((result (multiple-value-list (funcall (first entry) (third entry) effect))))
                (unless snapshot (setq snapshot result))
                (and (= (length result) ${count})
                  (eq (first result) (second entry)) (eq (second result) (third entry))
                  ${count === 3 ? '(null (third result))' : 't'}
                  (equal events '(:effect)))))))
        (eq (first snapshot) object) (null (second snapshot))
        ${count === 3 ? '(null (third snapshot))' : 't'}))`);
  }
  // Ordinary DEBUG 1 entries retain their own frame contract while adapting
  // exact private results. Exercise both lexical call shapes and escaped
  // entries, including live named dispatch after the original entry is warm.
  for (const count of [2, 3]) {
    check(`(let* ((factory (compile-native '(lambda (mode capture x)
          (declare (optimize (debug 1)))
          (flet ((worker (y) (values capture y ${count === 3 ? 'nil' : ''})))
            (declare (notinline worker))
            (case mode
              (:escape #'worker)
              (:list (multiple-value-list (worker x)))
              (otherwise (worker x)))))))
        (unknown (compile-native '(lambda (function x)
          (declare (optimize (debug 1))) (funcall function x))))
        (named (compile-native '(lambda (x)
          (declare (optimize (debug 1))) (soundness-normal-tuple x))))
        (object (list :identity)) (snapshot nil))
      (unwind-protect
        (and
          (loop for entry in (list (list object nil) (list nil object) (list nil nil)) always
            (let* ((capture (first entry)) (x (second entry))
                   (expected (list capture x ${count === 3 ? 'nil' : ''}))
                   (worker (funcall factory :escape capture nil)))
              (setf (symbol-function 'soundness-normal-tuple) worker)
              (dotimes (i 8) (funcall named x))
              (let ((result (multiple-value-list (funcall named x))))
                (unless snapshot (setq snapshot result))
                (and (equal result expected)
                  (equal (multiple-value-list (funcall unknown worker x)) expected)
                  (equal (multiple-value-list (funcall factory :tail capture x)) expected)
                  (equal (funcall factory :list capture x) expected)))))
          (eq (first snapshot) object) (null (second snapshot))
          ${count === 3 ? '(null (third snapshot))' : 't'}
          (loop for replacement in
              (list (compile-native '(lambda (x) (declare (ignore x)) (values)))
                    (compile-native '(lambda (x) (declare (ignore x)) (values nil)))
                    (compile-native '(lambda (x) (values x nil :third :fourth :fifth))))
                for expected in '(nil (nil) (:changed nil :third :fourth :fifth)) always
            (progn (setf (symbol-function 'soundness-normal-tuple) replacement)
              (equal (multiple-value-list (funcall named :changed)) expected))))
        (fmakunbound 'soundness-normal-tuple)))`);
  }
  // A checked secondary result fails inside the retained named leaf, before
  // any result group is committed. Cleanup still sees its dynamic scope and
  // the same entry remains usable after unwinding across the host boundary.
  evaluate(`(defvar *soundness-normal-scope* :outside)
    (defvar *soundness-normal-cleanup* nil)
    (setf (symbol-function 'soundness-normal-checked)
      (compile-native '(lambda (x)
        (declare (inline car) (optimize (debug 1) (safety 1)))
        (values nil (car x) nil)) :name 'soundness-normal-checked))
    (setf (symbol-function 'soundness-normal-cleanup-call)
      (compile-native '(lambda (x)
        (declare (optimize (debug 1)))
        (let ((*soundness-normal-scope* :inside))
          (unwind-protect (soundness-normal-checked x)
            (push *soundness-normal-scope* *soundness-normal-cleanup*)))))) (values)`);
  try {
    assert.throws(() => evaluate('(soundness-normal-cleanup-call :invalid)'), error =>
      /SOUNDNESS-NORMAL-CHECKED/.test(error.backtrace ?? ''));
    check(`(and (eq *soundness-normal-scope* :outside)
      (equal *soundness-normal-cleanup* '(:inside))
      (equal (multiple-value-list (soundness-normal-cleanup-call '(17))) '(nil 17 nil))
      (equal *soundness-normal-cleanup* '(:inside :inside))
      (eq *soundness-normal-scope* :outside))`);
  } finally {
    evaluate("(fmakunbound 'soundness-normal-checked) (fmakunbound 'soundness-normal-cleanup-call) (values)");
  }
  console.log('Soundness: ordinary tuple entries retain complete values, live bindings, checked leaf frames and dynamic cleanup.');

  // Retained-frame recursion preserves distinct closure contexts beyond the
  // backtrace ring, and wrong-arity rejection leaves the same entry usable.
  check(`(let* ((factory (compile-native '(lambda (capture)
        (declare (optimize (debug 1)))
        (labels ((walk (n) (if (< n 1) capture (progn (walk (- n 1)) capture))))
          (declare (notinline walk)) #'walk))))
      (one (list :one)) (two (list :two))
      (left (funcall factory one)) (right (funcall factory two)))
    (and (eq (funcall left 70) one) (eq (funcall right 70) two)
      (handler-case (progn (funcall left) nil) (program-error () t))
      (eq (funcall left 70) one)))`);
  // A primary recursive use is not an exact-one-result certificate. The
  // self call observes only primary truth; every level can return zero or two.
  check(`(let ((function (compile-native '(lambda (choose capture)
        (declare (optimize (debug 1)))
        (labels ((walk (n)
                   (if (< n 1)
                       (if choose (values capture :secondary) (values))
                       (if (walk (- n 1)) (values capture :secondary) (values)))))
          (declare (notinline walk)) (values (walk 70)))))))
    (and (equal (multiple-value-list (funcall function t :one)) '(:one))
      (equal (multiple-value-list (funcall function nil :one)) '(nil))))`);
  evaluate(`(defvar *soundness-recursive-scope* :outside)
    (defvar *soundness-recursive-cleanup* nil)
    (setf (symbol-function 'soundness-framed-recursion)
      (compile-native '(lambda (input)
        (declare (optimize (debug 1) (safety 1)))
        (labels ((walk (n) (if (< n 1) (+ input 0) (+ 1 (walk (- n 1))))))
          (declare (notinline walk)) (values (walk 70))))
        :name 'soundness-framed-recursion)) (values)`);
  try {
    assert.throws(() => evaluate('(soundness-framed-recursion :invalid)'), error =>
      /:\+\n/.test(error.backtrace ?? '') &&
      (error.backtrace?.match(/:LAMBDA\b/g) ?? []).length >= 60);
    check(`(and
      (eq (catch 'recursive-exit
        (let ((*soundness-recursive-scope* :inside))
          (unwind-protect
            (handler-bind ((type-error (lambda (condition)
              (declare (ignore condition))
              (throw 'recursive-exit *soundness-recursive-scope*))))
              (soundness-framed-recursion :invalid))
            (push *soundness-recursive-scope* *soundness-recursive-cleanup*)))) :inside)
      (eq *soundness-recursive-scope* :outside)
      (equal *soundness-recursive-cleanup* '(:inside))
      (= (soundness-framed-recursion 0) 70))`);
  } finally {evaluate("(fmakunbound 'soundness-framed-recursion) (values)");}
  console.log('Soundness: framed recursive calls retain captures, primary boundaries, error frames, transfer cleanup and ring recovery.');

  await vm.mountFile('/soundness-named-recursion.lisp',
    await fs.readFile(new URL('./soundness-named-recursion.lisp', import.meta.url), 'utf8'));
  try {
    check('(load "/soundness-named-recursion.lisp")');
    assert.throws(() => evaluate('(soundness-named-frame 5 :invalid)'), error =>
      (error.backtrace?.match(/\bSOUNDNESS-NAMED-FRAME\b/g) ?? []).length >= 3);
    assert.equal(evaluate('(soundness-named-frame 5 0)'), '5\n');
  } finally {
    evaluate(`(mapc #'fmakunbound
      '(soundness-named-frame soundness-named-values soundness-named-shadow soundness-named-carrier)) (values)`);
  }
  console.log('Soundness: named recursive calls preserve binding scope, multiple values and owned frames across errors and transfers.');

  // A typed result crosses DEBUG 1 frames. An error shows the callee and
  // caller, and a transfer through the callee leaves the frame stack usable.
  evaluate(`(setf (fdefinition 'soundness-framed-scalar)
    (cdr (assoc 'soundness-framed-scalar
      (compile-native-module
        '((defun soundness-framed-leaf (text)
            (declare (optimize (debug 1) (safety 1)))
            (char text 0))
          (defun soundness-framed-scalar (text array)
            (declare (notinline soundness-framed-leaf)
                     (optimize (debug 1) (safety 1) (speed 1) (space 2)))
            (setf (aref array 0) (logxor (char-code (soundness-framed-leaf text)) 255))
            (values nil :stored)))
        :entry-points '(soundness-framed-scalar) :inline nil))))
    (values)`);
  try {
    assert.throws(() => evaluate('(soundness-framed-scalar 77 (vector 0))'), error => {
      const trace = error.backtrace ?? '';
      return /\b(?:LAMBDA|SOUNDNESS-FRAMED-LEAF)\b[^\n]*\n[^\n]*\bSOUNDNESS-FRAMED-SCALAR\b/.test(trace);
    });
    check(`(let ((output (vector :untouched)))
      (and (eq (catch 'read-transfer
                 (handler-bind ((error (lambda (condition)
                                        (declare (ignore condition))
                                        (throw 'read-transfer :transferred))))
                   (soundness-framed-scalar 77 output)))
               :transferred)
           (eq (aref output 0) :untouched)
           (equal (multiple-value-list (soundness-framed-scalar "x" output)) '(nil :stored))
           (= (aref output 0) (logxor (char-code #\\x) 255))))`);
  } finally {evaluate("(fmakunbound 'soundness-framed-scalar) (values)");}

  check(`(let* ((module
          (compile-native-module
            '((defun soundness-index-leaf (index source)
                (declare (optimize (debug 1) (safety 1)))
                (logand (aref source index) #xffffffff))
              (defun soundness-index-entry (indices source destination transition)
                (declare (optimize (debug 1) (safety 1) (speed 1) (space 2))
                         (notinline soundness-index-leaf))
                (setf (aref destination 0)
                  (logxor (soundness-index-leaf (logand (aref indices 0) 255)
                                               (progn (funcall transition) source)) 255))
                (setf (aref destination 1)
                  (logxor (soundness-index-leaf (logand (aref indices 1) 255) source) 255))
                (values :stored nil)))
            :entry-points '(soundness-index-entry) :inline nil))
         (entry (cdr (assoc 'soundness-index-entry module)))
         (indices (make-array 2 :element-type 'fixnum :initial-contents '(0 1)))
         (old (make-array 2 :element-type 'fixnum :initial-contents '(44 55)))
         (next (make-array 2 :element-type 'fixnum :initial-contents '(-1 42)))
         (source (make-array 2 :element-type 'fixnum :adjustable t :displaced-to old))
         (destination (make-array 2 :element-type 'fixnum :initial-element 0))
         (events 0)
         (transition (lambda ()
                       (incf events)
                       (setf (aref indices 0) 1)
                       (adjust-array source 2 :displaced-to next))))
     (and (equal (multiple-value-list (funcall entry indices source destination transition)) '(:stored nil))
          (= events 1)
          (= (aref destination 0) (logxor #xffffffff 255))
          (= (aref destination 1) (logxor 42 255))
          (eq (catch 'bad-index
                (handler-bind ((error (lambda (condition)
                                        (declare (ignore condition))
                                        (throw 'bad-index :transferred))))
                  (funcall entry #(99 0) source destination transition)))
              :transferred)
          (= events 2)
          (equal (multiple-value-list
                    (funcall entry (vector (+ (ash 1 100) 1) 0) source destination transition))
                 '(:stored nil))
          (= events 3)
          (= (aref destination 0) (logxor 42 255))
          (= (aref destination 1) (logxor #xffffffff 255))))`);

  check(`(let* ((module
          (compile-native-module
            '((defun soundness-joined-mask (choice indices other destination)
                (declare (optimize (debug 1) (safety 1) (speed 1) (space 2)))
                (let ((result (logand (if choice (logand (aref indices 0) 255) other) 127)))
                  (setf (aref destination 0) result)
                  (values result :stored))))
            :entry-points '(soundness-joined-mask) :inline nil))
         (entry (cdr (assoc 'soundness-joined-mask module)))
         (indices (make-array 1 :element-type 'fixnum :initial-element -1))
         (destination (make-array 1 :element-type 'fixnum :initial-element 0)))
     (and (equal (multiple-value-list (funcall entry t indices nil destination)) '(127 :stored))
          (= (aref destination 0) 127)
          (handler-case (progn (funcall entry nil indices nil destination) nil)
            (type-error () t))
          (= (aref destination 0) 127)
          (equal (multiple-value-list
                    (funcall entry nil indices (+ (ash 1 100) 42) destination))
                 '(42 :stored))
          (= (aref destination 0) 42)))`);

  // Distinct captured workers may call arbitrary callbacks and own dynamic
  // bindings. Full-value transport must retain their cleanup on every exit.
  evaluate(`(defvar *soundness-known-scope* :outside)
    (defvar *soundness-known-cleanup* nil) (values)`);
  check(`(let* ((factory (compile-native '(lambda (capture)
        (declare (optimize (space 3) (speed 1) (debug 1) (safety 1)))
        (labels ((worker (function input)
                   (let ((*soundness-known-scope* capture))
                     (unwind-protect (funcall function input)
                       (push *soundness-known-scope* *soundness-known-cleanup*)))))
          (declare (notinline worker))
          (lambda (function input) (multiple-value-list (worker function input)))))))
      (object (list :capture)) (left (funcall factory object)) (right (funcall factory nil)))
    (and
      (null (funcall left (lambda (x) (declare (ignore x)) (values)) nil))
      (equal (funcall right #'identity :one) '(:one))
      (equal (funcall left (lambda (x) (values *soundness-known-scope* x nil 4 5 6 7 8 9)) :input)
             (list object :input nil 4 5 6 7 8 9))
      (equal (multiple-value-list
        (catch 'soundness-known-exit
          (funcall left (lambda (x) (throw 'soundness-known-exit (values *soundness-known-scope* x))) :escaped)))
        (list object :escaped))
      (handler-case (progn (funcall right #'car :invalid) nil) (type-error () t))
      (handler-case (progn (funcall left #'identity) nil) (program-error () t))
      (eq *soundness-known-scope* :outside)
      (equal *soundness-known-cleanup* (list nil object object nil object))
      (equal (funcall left #'identity :recovered) '(:recovered))
      (eq *soundness-known-scope* :outside)))`);
  console.log('Soundness: nonrecursive fixed calls retain captured workers, full values and callee-owned dynamic cleanup.');

  // Scalar forwarders keep each closure's capture and the primary-value
  // boundary, including checked effects in a discarded secondary value.
  check(`(let* ((factory (compile-native '(lambda (capture)
        (declare (optimize (debug 1)))
        (labels ((leaf (choose input)
                   (declare (inline car) (optimize (debug 0) (safety 1)))
                   (if choose (values capture (car input)) (values)))
                 (forward (choose input)
                   (declare (optimize (debug 0))) (values (leaf choose input)))
                 (forward2 (choose input)
                   (declare (optimize (debug 0))) (values (forward choose input))))
          (declare (notinline leaf forward forward2))
          (lambda (choose input observe)
            (multiple-value-prog1 (values (forward2 choose input)) (funcall observe)))))))
      (object (list :identity)) (left (funcall factory object)) (right (funcall factory nil))
      (events nil))
    (flet ((observe () (push :effect events) (values :noise :secondary :third)))
      (and
        (let ((result (multiple-value-list (funcall left t '(17) #'observe))))
          (and (null (cdr result)) (eq (car result) object)))
        (equal (multiple-value-list (funcall right t '(19) #'observe)) '(nil))
        (equal (multiple-value-list (funcall left nil :unused #'observe)) '(nil))
        (equal events '(:effect :effect :effect))
        (handler-case (progn (funcall left t :invalid #'observe) nil)
          (type-error (condition) (eq (type-error-datum condition) :invalid)))
        (equal events '(:effect :effect :effect))
        (eq (funcall left t '(23) #'observe) object))))`);
  evaluate(`(defvar *soundness-scalar-scope* :outside)
    (defvar *soundness-scalar-cleanup* nil)
    (setf (symbol-function 'soundness-scalar-root)
      (compile-native '(lambda (input)
        (declare (optimize (debug 1)))
        (labels ((leaf (x) (declare (inline car) (optimize (debug 0) (safety 1))) (car x))
                 (forward (x) (declare (optimize (debug 0))) (values (leaf x)))
                 (forward2 (x) (declare (optimize (debug 0))) (values (forward x))))
          (declare (notinline leaf forward forward2))
          (let ((*soundness-scalar-scope* :inside))
            (unwind-protect (list (forward2 input) :done)
              (push *soundness-scalar-scope* *soundness-scalar-cleanup*)))))
        :name 'soundness-scalar-root)) (values)`);
  try {
    assert.throws(() => evaluate('(soundness-scalar-root :invalid)'), error =>
      /SOUNDNESS-SCALAR-ROOT/.test(error.backtrace ?? ''));
    check(`(and (eq *soundness-scalar-scope* :outside)
      (equal *soundness-scalar-cleanup* '(:inside))
      (equal (soundness-scalar-root '(17)) '(17 :done))
      (equal *soundness-scalar-cleanup* '(:inside :inside))
      (eq *soundness-scalar-scope* :outside))`);
  } finally {
    evaluate("(fmakunbound 'soundness-scalar-root) (values)");
  }
  console.log('Soundness: scalar closed chains retain captures, primary boundaries, checked effects and ancestor cleanup/frame.');
  // A wide valid call to a known small callee keeps its runtime arity error;
  // rejecting its private-call proof must leave other invocations reusable.
  check(`(let ((function (compile-native '(lambda (bad)
      (declare (optimize (debug 0)))
      (labels ((leaf (x) x)
               (wide () (values (leaf ${Array.from({length: 128}, (_, index) => index).join(' ')}))))
        (declare (notinline leaf wide))
        (if bad (wide) (leaf :ok)))))))
    (and (eq (funcall function nil) :ok)
      (handler-case (progn (funcall function t) nil)
        (program-error (condition) (plusp (length (princ-to-string condition)))))
      (eq (funcall function nil) :ok)))`);

  // Mixed targets, unknown ingress and a captured mutable function variable
  // must retain general dispatch and the replacement's complete return group.
  for (const selection of [
    "(if flag #'worker #'other)",
    "(if flag #'worker replacement)",
    `(let ((selected #'worker))
       (flet ((replace () (setq selected replacement)))
         (declare (notinline replace))
         (unless flag (replace)) selected))`,
    `(block chosen
       (flet ((escape () (return-from chosen replacement)))
         (declare (notinline escape))
         (if flag #'worker (escape))))`,
  ]) check(`(let* ((function (compile-native '(lambda (flag replacement x)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (values y y))
               (other (y) (declare (ignore y)) (values :replacement :second :third)))
          (declare (notinline worker other))
          (funcall ${selection} x)))))
      (replacement (lambda (y) (declare (ignore y)) (values :replacement :second :third))))
    (and (equal (multiple-value-list (funcall function t replacement 29)) '(29 29))
      (equal (multiple-value-list (funcall function nil replacement 29)) '(:replacement :second :third))))`);
  check(`(let* ((factory (compile-native '(lambda (flag)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (declare (inline car) (optimize (safety 1))) (car y)))
          (declare (notinline worker))
          (let ((selected (if flag #'worker (values #'worker :ignored))))
            (funcall selected '(17)) selected)))))
      (worker (funcall factory nil)))
    (and (handler-case (progn (funcall worker :invalid) nil)
           (type-error (condition) (eq (type-error-datum condition) :invalid)))
      (= 23 (funcall worker '(23)))))`);
  check(`(let* ((unit (compile-to-hir '(lambda (flag replacement x)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (values y y)))
          (declare (notinline worker))
          (let ((selected #'worker))
            (when flag (setq selected replacement))
            (funcall selected x))))))
      (function (first (hir-unit-functions unit)))
      (bindings (hir-function-bindings function))
      (selected (find 'selected bindings :key (lambda (binding) (hir-binding-name binding))))
      (worker (find 'worker bindings :key (lambda (binding) (hir-binding-name binding))))
      (call (find :call (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
                          (hir-function-blocks function))
                 :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (setf (hir-binding-local selected) (hir-binding-local worker))
    (verify-hir unit)
    (and (null (hir-result-callee (second (hir-instruction-inputs call))
                 (hir-result-callees unit (hir-optimization-barriers unit))))
      (multiple-value-bind (bytes literals) (emit-native-module unit)
        (let* ((native (compiler-primitive 17 bytes literals nil))
               (replacement (lambda (y) (declare (ignore y)) (values :replacement :second :third))))
          (and (equal (multiple-value-list (funcall native nil replacement 29)) '(29 29))
            (equal (multiple-value-list (funcall native t replacement 29)) '(:replacement :second :third)))))))`);
  // Capture identities describe a slot, not the executable cell supplied by
  // every closure creation. Re-emission must audit a changed context operand.
  check(`(let* ((unit (compile-to-hir '(lambda (stop replacement x)
        (declare (optimize (debug 0)))
        (labels ((worker (stop y) (if stop y (worker t y))))
          (declare (notinline worker))
          (worker stop x)))))
      (root (first (hir-unit-functions unit)))
      (replacement-binding (find 'replacement (hir-function-bindings root)
        :key (lambda (binding) (hir-binding-name binding))))
      (worker-binding (find 'worker (hir-function-bindings root)
        :key (lambda (binding) (hir-binding-name binding))))
      (worker (hir-local-function (hir-binding-local worker-binding)))
      (closure (find-if (lambda (instruction)
        (and (eq (hir-instruction-opcode instruction) :closure)
             (eq (first (hir-instruction-attributes instruction)) worker)))
        (mapcan (lambda (block) (copy-list (hir-block-instructions block))) (hir-function-blocks root))))
      (recursive (find :call
        (mapcan (lambda (block) (copy-list (hir-block-instructions block))) (hir-function-blocks worker))
        :key (lambda (instruction) (hir-instruction-opcode instruction)))))
    (emit-native-module unit)
    (flet ((rejected ()
             (handler-case (progn (verify-hir unit) nil)
               (compiler-input-error (c) (plusp (length (compiler-error-reason c)))))))
      (setf (hir-binding-assigned-p worker-binding) nil)
      (assert (rejected))
      (setf (hir-binding-assigned-p worker-binding) t
            (first (hir-instruction-inputs closure)) (hir-binding-cell replacement-binding)
            (hir-binding-captured-p replacement-binding) t (hir-binding-assigned-p replacement-binding) nil)
      (assert (rejected))
      (setf (hir-binding-assigned-p replacement-binding) t (hir-binding-captured-p replacement-binding) nil)
      (assert (rejected))
      (setf (hir-binding-captured-p replacement-binding) t))
    (verify-hir unit)
    (and (null (hir-result-callee (second (hir-instruction-inputs recursive))
                 (hir-result-callees unit (hir-optimization-barriers unit))))
      (multiple-value-bind (bytes literals) (emit-native-module unit)
        (let* ((native (compiler-primitive 17 bytes literals nil))
               (replacement (lambda (stop y) (declare (ignore stop)) (values :replacement y :extra))))
          (and (= 29 (funcall native t replacement 29))
            (equal (multiple-value-list (funcall native nil replacement 29)) '(:replacement 29 :extra)))))))`);
  // A valid client mutation after emission invalidates the earlier join proof.
  // Neither a retained certificate nor descriptive local metadata may seal it.
  check(`(let* ((unit (compile-to-hir '(lambda (flag replacement x)
        (declare (optimize (debug 0)))
        (flet ((worker (y) (values y y)))
          (declare (notinline worker))
          (funcall (if flag #'worker (values #'worker :branch)) x)))))
      (function (first (hir-unit-functions unit)))
      (call (find :call (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
                      (hir-function-blocks function))
                    :key (lambda (instruction) (hir-instruction-opcode instruction))))
      (callee (second (hir-instruction-inputs call)))
      (join (find-if (lambda (block) (hir-block-parameters block)) (hir-function-blocks function)))
      (edge (hir-block-terminator (first (hir-block-predecessors join))))
      (group (hir-value-producer (first (hir-instruction-inputs edge))))
      (replacement-argument (find-if (lambda (value)
        (let ((producer (hir-value-producer value)))
          (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :argument)
               (= 1 (first (hir-instruction-attributes producer)))))) (hir-function-values function))))
    (and (hir-result-callee callee (hir-result-callees unit (hir-optimization-barriers unit)))
      (progn
        (emit-native-module unit)
        (setf (first (hir-instruction-inputs group)) replacement-argument)
        (verify-hir unit)
        (and (null (hir-result-callee callee (hir-result-callees unit (hir-optimization-barriers unit))))
          (let* ((native (compile-native-hir (emit-hir-code-checked unit)))
                 (replacement (lambda (y) (declare (ignore y)) (values :replacement :second :third)))
                 (answers (list (multiple-value-list (funcall native t replacement 29))
                                (multiple-value-list (funcall native nil replacement 29)))))
            (and (member '(29 29) answers :test #'equal)
                 (not (null (member '(:replacement :second :third) answers :test #'equal)))))))))`);
  // A closed consumer and a later dynamic caller share the same function.
  // Its fixed native results preserve padding, complete returns and identity.
  for (const count of [2, 3, 4]) {
    const values = Array(count).fill('y').join(' ');
    check(`(let* ((factory (compile-native '(lambda (escape x)
          (declare (optimize (debug 0)))
          (flet ((worker (y) (declare (optimize (debug 0))) (values ${values})))
            (declare (notinline worker))
            (if escape #'worker
              (multiple-value-bind (a b c d e) (worker x) (list a b c d e)))))))
        (worker (funcall factory t nil)))
      (and (equal (multiple-value-list (funcall worker 17)) (make-list ${count} :initial-element 17))
        (equal (funcall factory nil 19)
          (append (make-list ${count} :initial-element 19) (make-list (- 5 ${count}))))))`);
  }
  // Discarding native secondary results must retain operand order and errors.
  check(`(let ((effects nil) (function (compile-native '(lambda (x y effect)
        (declare (optimize (debug 0)))
        (flet ((pair (a b) (declare (inline car) (optimize (debug 0) (safety 1)))
                 (values a (car b))))
          (declare (notinline pair))
          (values (pair (progn (funcall effect :first) x)
                        (progn (funcall effect :second) y))))))))
    (and (= 17 (funcall function 17 '(18) (lambda (x) (push x effects))))
      (equal effects '(:second :first))
      (progn (setq effects nil)
        (handler-case (progn (funcall function 17 18 (lambda (x) (push x effects))) nil)
          (type-error () (equal effects '(:second :first)))))))`);

  // Trimming private secondary results can make a formal newly unused. Its
  // caller operands still run in order, and a checked secondary still signals.
  for (const discard of [false, true]) {
    const call = `(worker (funcall effect :kept)
      (progn (funcall effect :checked) bad) (funcall effect :unused))`;
    check(`(let ((function (compile-native '(lambda (bad effect)
          (declare (optimize (debug 0) (safety 1)))
          (flet ((worker (kept checked unused)
                   (declare (inline car cons) (optimize (debug 0) (safety 1)))
                   (values kept (car checked) (cons unused unused))))
            (declare (notinline worker))
            ${discard ? `(progn ${call} 42)` : `(values ${call})`})))))
      (labels ((run (bad failure)
                 (let ((events nil))
                   (handler-case
                     (values (funcall function bad (lambda (event)
                               (push event events)
                               (when (eq event failure) (error "Private operand failure"))
                               17))
                       (reverse events) nil)
                     (error (condition) (values nil (reverse events) condition)))))
               (recover ()
                 (multiple-value-bind (answer events condition) (run '(18) nil)
                   (and (= answer ${discard ? 42 : 17})
                     (equal events '(:kept :checked :unused)) (null condition)))))
        (and (recover)
          (loop for failure in '(:kept :checked :unused)
                for prefix in '((:kept) (:kept :checked) (:kept :checked :unused)) always
            (multiple-value-bind (answer events condition) (run '(18) failure)
              (and (null answer) (equal events prefix) (typep condition 'simple-error))))
          (multiple-value-bind (answer events condition) (run :invalid nil)
            (and (null answer) (equal events '(:kept :checked :unused))
              (typep condition 'type-error)))
          (recover))))`);
  }

  // Open wide calls keep MIRICL's lookup-before-operands contract even when
  // their result is primary-only or discarded. A full consumer of the same
  // dynamically replaced callee still receives its complete value group.
  check(`(let* ((name 'soundness-wide-boundary)
      (original (compile-native '(lambda (group b c d e f fail)
        (declare (ignore b c d e f))
        (when fail (error "Wide boundary failure"))
        (values-list group))))
      (replacement (compile-native '(lambda (&rest arguments)
        (declare (ignore arguments)) (values :replacement nil :new))))
      (primary (compile-native '(lambda (effect fail)
        (let ((answer (soundness-wide-boundary (funcall effect) nil 3 4 5 6 fail)))
          (values answer :caller)))))
      (discard (compile-native '(lambda (effect fail)
        (soundness-wide-boundary (funcall effect) nil 3 4 5 6 fail)
        (values :discarded :caller))))
      (full (compile-native '(lambda (effect fail)
        (multiple-value-list
          (soundness-wide-boundary (funcall effect) nil 3 4 5 6 fail))))))
    (unwind-protect
      (and
        (loop for group in '(nil (nil) (:old nil :third 4 5 6 7 8 :last)) always
          (loop for caller in (list primary discard full)
                for expected in (list (list (car group) :caller)
                                      '(:discarded :caller) (list group)) always
            (let ((effects nil))
              (setf (symbol-function name) original)
              (and (equal (multiple-value-list
                  (funcall caller (lambda ()
                    (push :argument effects)
                    (setf (symbol-function name) replacement) group) nil)) expected)
                (equal effects '(:argument))
                (equal (multiple-value-list
                  (funcall primary (lambda () group) nil)) '(:replacement :caller))))))
        (let ((effects nil))
          (setf (symbol-function name) original)
          (and (handler-case
              (unwind-protect
                (progn (funcall primary (lambda ()
                  (push :argument effects)
                  (setf (symbol-function name) replacement) nil) t) nil)
                (push :cleanup effects))
              (error () (equal effects '(:cleanup :argument))))
            (equal (multiple-value-list
              (funcall primary (lambda () nil) nil)) '(:replacement :caller)))))
      (fmakunbound name)))`);

  // Macro headers are untrusted even when their bodies will be interpreted.
  // Conditions retain the input for inspection without printing cyclic data.
  for (const [prepare, reason] of [
    ["(setf (cddr binding) binding)", 'circular binding'],
    ["(setf binding (append binding '(:unknown 1)))", 'unrecognized keyword'],
  ]) {
    check(`(let ((binding (list 'stream "abc")))
      ${prepare}
      (handler-case (progn (macroexpand-1 (list 'with-input-from-string binding)) nil)
        (program-error (condition)
          (and (typep condition 'simple-condition)
            (eq binding (first (simple-condition-format-arguments condition)))
            (let ((message (princ-to-string condition)))
              (and (< (length message) 256) (search "${reason}" message) t))))))`);
    check('(eq (with-input-from-string (stream "ok") (read-char stream)) #\\o)');
  }

  // Native DO expanders reject every spine they traverse before entering the
  // unchecked CL worker, retaining the offending object without printing it.
  for (const [mutation, reason] of [
    ['(setf (cdddr form) :dotted offending form)', 'proper list'],
    ['(setf (cdddr form) form offending form)', 'circular list'],
    ["(setf form (list 'do) offending form)", 'variable and termination'],
    ['(setf (cdr bindings) :dotted offending bindings)', 'proper list'],
    ['(setf (cdr bindings) bindings offending bindings)', 'circular list'],
    ['(setf (cdddr binding) :dotted offending binding)', 'proper list'],
    ['(setf (cdddr binding) binding offending binding)', 'circular list'],
    ['(setf (cdddr binding) (list :extra) offending binding)', 'one to three'],
    ['(setf (car binding) 17 offending 17)', 'variable name'],
    ['(setf (cdr termination) :dotted offending termination)', 'proper list'],
    ['(setf (cdr termination) termination offending termination)', 'circular list'],
    ['(setf (third form) nil offending nil)', 'end test'],
  ]) {
    check(`(let* ((binding (list 'x 0 '(1+ x))) (bindings (list binding))
        (termination (list t :ok)) (form (list 'do bindings termination)) (offending nil))
      ${mutation}
      (handler-case (progn (macroexpand-1 form) nil)
        (program-error (condition)
          (and (typep condition 'simple-condition)
            (eq offending (first (simple-condition-format-arguments condition)))
            (let ((message (princ-to-string condition)))
              (and (< (length message) 256) (search "DO/DO*" message)
                (search "${reason}" message) t))))))`);
    check(`(equal (multiple-value-list
      (do ((x 0 (1+ x))) ((= x 3) (values x :ok)))) '(3 :ok))`);
  }

  // Resolve the current private bootstrap identity directly. Macro functions
  // may omit their source through FUNCTION-LAMBDA-EXPRESSION.
  evaluate(`(defparameter *soundness-iteration-helper*
    (compiler-primitive 10 1 "%ITERATION-EXPANSION")) (values)`);
  for (const mutation of [
    '(setf body :dotted)',
    '(setf (cdr body) :dotted)',
    '(setf (cdr body) body)',
  ]) {
    check(`(let ((body (list '(identity x))))
      ${mutation}
      (handler-case (progn (funcall *soundness-iteration-helper* 'x 'source nil body nil) nil)
        (program-error (condition)
          (and (typep condition 'simple-condition)
            (eq body (first (simple-condition-format-arguments condition)))
            (< (length (princ-to-string condition)) 256)))))`);
    check(`(equal (multiple-value-list (dolist (x '(1 2) (values x :recovered))))
      '(nil :recovered))`);
  }
  for (const variable of ['17', 'nil', ':constant']) {
    check(`(handler-case
      (progn (funcall *soundness-iteration-helper* ${variable} 'source nil nil nil) nil)
      (program-error (condition)
        (and (typep condition 'simple-condition)
          (eql ${variable} (first (simple-condition-format-arguments condition))))))`);
    recover();
  }

  evaluate(`(defun soundness-proven-result (source)
    (let* ((unit (compile-to-hir source))
           (facts (infer-hir-types-checked unit nil nil nil t)))
      (gethash (first (hir-unit-functions unit)) facts t))) (values)`);
  // A private literal cursor retains proper suffixes across control flow and
  // effects. Early exits keep sharing and the complete multiple-value result.
  check(`(let* ((source '(lambda (stop)
        (declare (optimize (safety 1) (debug 0)))
        (let* ((cursor '(a b c)) (original cursor) (seen nil))
          (block done
            (loop while cursor do
              (when (eq stop :zero) (return-from done (values)))
              (when (eq (car cursor) stop)
                (return-from done (values cursor (nreverse seen) original)))
              (push (car cursor) seen)
              (setq cursor (cdr cursor)))
            (values cursor (nreverse seen) original)))))
      (function (compile-native source))
      (early (multiple-value-list (funcall function 'b)))
      (complete (multiple-value-list (funcall function :absent))))
    (and (hir-type-proves-p (soundness-proven-result source) 'list)
      (equal early '((b c) (a) (a b c)))
      (eq (first early) (cdr (third early)))
      (equal complete '(nil (a b c) (a b c)))
      (null (multiple-value-list (funcall function :zero)))))`);
  // One arbitrary replacement invalidates the suffix invariant. Dotted tails
  // remain observable; invalid CAR/CDR arguments keep checked Lisp failures.
  check(`(let* ((source '(lambda (replacement)
        (declare (optimize (safety 1) (debug 0)))
        (let ((cursor '(a b c)))
          (setq cursor replacement) (setq cursor (cdr cursor)) cursor)))
      (function (compile-native source)))
    (and (not (hir-type-proves-p (soundness-proven-result source) 'list))
      (eq (funcall function '(a . :tail)) :tail)
      (handler-case (progn (funcall function :invalid) nil) (type-error () t))
      (equal (funcall function '(a b)) '(b))))`);
  // The bounded proof inspection must accept legal dotted and cyclic quoted
  // data without trying to establish a proper-spine invariant for it.
  check(`(and
    (eq (funcall (compile-native '(lambda ()
      (declare (optimize (safety 1) (debug 0)))
      (let ((cursor '(a . :tail))) (setq cursor (cdr cursor)) cursor)))) :tail)
    (equal (multiple-value-list (funcall (compile-native '(lambda ()
      (declare (optimize (safety 1) (debug 0)))
      (let ((cursor '#1=(a . #1#)))
        (dotimes (i 3) (setq cursor (cdr cursor)))
        (values (eq cursor (cdr cursor)) (car cursor))))))) '(t a)))`);
  // Literal traversals bound integer counters in both ordinary and executable
  // inference. Mixed steps and LOOP's final increment remain observable.
  for (const [body, expected, result] of [
    ["(let ((i 0)) (dolist (x '(a b c) i) (incf i)))", '(integer 0 16)', 3],
    ["(loop for x in '(a b c) for i from 0 finally (return i))", '(integer 0 16)', 3],
    ["(let ((i 5)) (dolist (x '(a b c) i) (decf i 2) (incf i)))", '(integer -16 16)', 2],
    ["(let ((i 5)) (dolist (x '() i) (incf i)))", '(integer 0 16)', 5],
  ]) check(`(let* ((source '(lambda ()
        (declare (optimize (safety 1) (debug 0))) ${body}))
      (unit (compile-to-hir source)) (owner (first (hir-unit-functions unit)))
      (ordinary (infer-hir-types unit)))
    (and (hir-type-proves-p (gethash owner ordinary t) '${expected})
      (hir-type-proves-p (soundness-proven-result source) '${expected})
      (= (funcall (compile-native source)) ${result})))`);
  // Scalar private storage preserves a read observed after a later write,
  // including integer representation boundaries and a bignum fallback.
  for (const initial of ['0', '1073741822', '2147483646', '9223372036854775806']) {
    check(`(equal (multiple-value-list (funcall (compile-native '(lambda ()
        (declare (optimize (safety 1) (debug 0)))
        (let ((i ${initial}) (seen nil))
          (dolist (x '(a b c))
            (let ((before i)) (incf i) (push before seen)))
          (values i (nreverse seen)))))))
      (list (+ ${initial} 3) (list ${initial} (+ ${initial} 1) (+ ${initial} 2))))`);
  }
  // Speed-oriented unit steps can share private tiered storage.
  // Both that path and compact checked calls preserve snapshots, generic
  // numeric fallback and recovery after rejection.
  for (const policy of ['(speed 1) (space 3)', '(speed 3) (space 1)']) {
    for (const operator of ['+', '-', '1+', '1-']) {
      const update = value => `(${operator} ${value}${operator === '+' || operator === '-' ? ' 1' : ''})`;
      check(`(let ((function (compile-native '(lambda (x observe)
        (declare (optimize ${policy} (safety 1) (debug 0)))
        (dotimes (i 3 x)
          (let ((before x)) (setq x ${update('x')}) (funcall observe before x)))))))
      (and
        (loop for initial in '(0 1073741823 -1073741824 9223372036854775807
                              -9223372036854775808 1267650600228229401496703205376
                              -1267650600228229401496703205376 1/2 0.5d0 #c(1 2)) always
          (let ((expected initial) (valid t))
            (and (= (funcall function initial (lambda (before after)
                         (unless (and (= before expected) (= after ${update('expected')}))
                           (setq valid nil))
                         (setq expected ${update('expected')}))) expected)
                 valid)))
        (handler-case (progn (funcall function :invalid (lambda (a b) (declare (ignore a b)))) nil)
          (type-error () t))
        (= (funcall function 10 (lambda (a b) (declare (ignore a b)))) ${update(update(update('10')))})))`);
    }
  }
  // A repeated body GO and an unknown write must not inherit the traversal's
  // counter envelope. Errors still leave the compiled function reusable.
  check(`(let* ((source '(lambda (replacement)
        (declare (optimize (safety 1) (debug 0)))
        (let ((i 0))
          (dolist (x '(a b c) i) (setq i replacement) (incf i)))))
      (function (compile-native source)))
    (and (not (hir-type-proves-p (soundness-proven-result source) 'integer))
      (= (funcall function 0.5d0) 1.5d0)
      (handler-case (progn (funcall function :invalid) nil) (type-error () t))
      (= (funcall function 100) 101)))`);
  check(`(let* ((source '(lambda ()
        (declare (optimize (safety 1) (debug 0)))
        (let ((i 0)) (dolist (x '(a b c) i)
          (tagbody again (incf i) (when (< i 20) (go again)))))))
      (function (compile-native source)))
    (and (not (hir-type-proves-p (soundness-proven-result source) '(integer 0 16)))
      (= (funcall function) 22)))`);
  // Bounded recurrences retain executable finite ranges without declarations.
  // Check useful bounds rather than the widening ladder's exact thresholds.
  for (const [test, update, expected] of [
    ['(< i 100)', '(incf i)', '(integer 0 2147483647)'],
    ['(> i -100)', '(decf i)', '(integer -2147483648 0)'],
  ]) check(`(hir-type-proves-p
    (soundness-proven-result '(lambda ()
      (declare (optimize (safety 1) (debug 0)))
      (let ((i 0)) (loop while ${test} do ${update}) i))) '${expected})`);
  // Every write participates in the recurrence. Unknown replacement values
  // must retain floating-point arithmetic and its ordinary checked failures.
  check(`(let* ((source '(lambda (replacement)
        (declare (optimize (safety 1) (debug 0)))
        (let ((i 0))
          (loop while (< i 100) do
            (when (= i 0) (setq i replacement)) (incf i)) i)))
      (function (compile-native source)))
    (and (not (hir-type-proves-p (soundness-proven-result source) 'integer))
      (= (funcall function 0.5d0) 100.5d0)
      (handler-case (progn (funcall function :invalid) nil) (type-error () t))
      (= (funcall function 1000) 1001)))`);
  // Standard result facts remain valid for out-of-line calls. Result counts
  // are independent of primary types and remain unknown for forwarded values.
  check(`(let ((function (compile-native '(lambda (value)
      (declare (optimize (safety 3) (debug 0)))
      (if (typep value '(integer 0 10)) (values (+ value 1) :inside)
          (values 0 :outside))))))
      (and (equal (multiple-value-list (funcall function 7)) '(8 :inside))
        (equal (multiple-value-list (funcall function -1)) '(0 :outside))))`);
  check(`(and
    (hir-type-proves-p
      (soundness-proven-result '(lambda (x) (declare (notinline abs)) (abs x))) 'real)
    (hir-type-proves-p
      (soundness-proven-result '(lambda (x) (declare (notinline reverse)) (reverse x))) 'sequence)
    (loop for source in
        '((lambda (x) (declare (notinline abs)) (abs x))
          (lambda (x) (declare (notinline floor)) (floor x))
          (lambda (function x) (funcall function x))
          (lambda (arguments) (values-list arguments)))
      for expected in '(1 2 nil nil) always
        (let* ((unit (compile-to-hir source))
               (facts (hir-result-arities-checked unit)))
          (eql expected (gethash (first (hir-unit-functions unit)) facts)))))`);
  // Queue after entering the native worker and snapshot immediately after
  // the operation. The control without TRUNCATE checks that arming the
  // interrupt alone does not deliver it before this observation.
  const armRounding = `(funcall arm (lambda () (setq delivered t) (values :interrupt :extra)))`;
  for (const [name, body, expected] of [
    ['no rounding', `(progn ${armRounding} (values delivered nil :tail))`,
      `(equal results '(nil nil :tail))`],
    ['discarded rounding values', `(multiple-value-bind (quotient remainder)
       (truncate (progn ${armRounding} -17) 3)
       (values delivered nil :tail))`, `(equal results '(t nil :tail))`],
    ['captured remainder', `(multiple-value-bind (quotient remainder)
       (truncate (progn ${armRounding} -17) 3)
       (values delivered (lambda () (values quotient remainder)) :tail))`,
      `(and (eq (first results) t) (equal (cddr results) '(:tail))
            (equal (multiple-value-list (funcall (second results))) '(-5 -2)))`],
  ]) {
    evaluate(`(setf (symbol-function 'soundness-rounding-checkpoint)
      (compile-native '(lambda (arm)
        (declare (optimize (safety 1) (debug 0)))
        (let ((delivered nil)) ${body})))) (values)`);
    assert.equal((await vm.evaluateAsync(`(let ((armed 0))
      (let ((results (multiple-value-list
        (soundness-rounding-checkpoint (lambda (mark)
          (incf armed)
          (miricl-threads:without-interrupts
            (miricl-threads:interrupt-thread (miricl-threads:current-thread) mark)))))))
        (miricl-threads:thread-yield)
        (and (= armed 1) ${expected})))`, {eof: true})).output, 'T\n', name);
  }
  const predicateCheckpoints = await fs.readFile(new URL('./soundness-predicate-checkpoints.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(predicateCheckpoints, {eof: true})).output, 'T\n', 'predicate checkpoints');
  const bitwiseCheckpoints = await fs.readFile(new URL('./soundness-bitwise-checkpoints.lisp', import.meta.url), 'utf8');
  const arrayCheckpoints = await fs.readFile(new URL('./soundness-array-checkpoints.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(arrayCheckpoints, {eof: true})).output, 'T\n', 'array access checkpoints');
  assert.equal((await vm.evaluateAsync(bitwiseCheckpoints, {eof: true})).output, 'T\n', 'typed bitwise checkpoints');
  const consMutationCheckpoints = await fs.readFile(new URL('./soundness-cons-mutation-checkpoints.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(consMutationCheckpoints, {eof: true})).output, 'T\n', 'cons mutation checkpoints');
  const heldPrimitive = await fs.readFile(new URL('./soundness-held-primitive-checkpoints.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(heldPrimitive, {eof: true})).output, 'T\n', 'held primitive observes both entry interrupts');
  const consObservations = await fs.readFile(new URL('./soundness-cons-observations.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(consObservations, {eof: true})).output, 'T\n', 'live cons observations and control flow');
  const maskJoin = await fs.readFile(new URL('./soundness-mask-checkpoint-join.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(maskJoin, {eof: true})).output, 'T\n', 'mask result followed by a callback on one predecessor');
  const vectorCheckpoints = await fs.readFile(new URL('./soundness-svref-checkpoints.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(vectorCheckpoints, {eof: true})).output, 'T\n', 'SVREF read and write checkpoints');
  const inlinePoll = await fs.readFile(new URL('./soundness-lexical-inline-poll.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(inlinePoll, {eof: true})).output, 'T\n', 'lexical inline entry checkpoint');
  await vm.mountFile('/soundness-load-inline.lisp',
    await fs.readFile(new URL('./soundness-load-inline.lisp', import.meta.url)));
  assert.equal((await vm.evaluateAsync(`(let ((miricl-compiler:*compile-evaluations* t))
    (and (load "/soundness-load-inline.lisp") t))`, {eof: true})).output, 'T\n', 'source LOAD entry and redefinition');
  const packedIntegerFlow = await fs.readFile(new URL('./soundness-packed-integer-flow.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(packedIntegerFlow, {eof: true})).output, 'T\n', 'packed integer flow');
  const packedWordIterations = await fs.readFile(new URL('./soundness-packed-word-iterations.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(packedWordIterations, {eof: true})).output, 'T\n', 'packed word iterations');
  const traversal = await fs.readFile(new URL('./soundness-list-traversal.lisp', import.meta.url), 'utf8');
  assert.equal((await vm.evaluateAsync(traversal, {eof: true})).output, 'T\n', 'owned list traversal');
  // A private literal bytespec bounds a successful field result. An escaped
  // bytespec and a dynamic width keep the ordinary full-width path.
  check(`(let ((compare (compile-native '(lambda (x)
                    (declare (optimize (safety 1) (debug 1)))
                    (< (ldb (byte 32 0) x) #x80000000))))
               (dynamic (compile-native '(lambda (width x)
                    (declare (optimize (safety 1) (debug 1)))
                    (< (ldb (byte width 0) x) #x80000000)))))
    (and (hir-type-proves-p
           (soundness-proven-result '(lambda (x) (ldb (byte 32 0) x))) '(unsigned-byte 32))
         (not (hir-type-proves-p
           (soundness-proven-result '(lambda (x observe)
                (let ((spec (byte 32 0))) (funcall observe spec) (ldb spec x)))) '(unsigned-byte 32)))
         (equal (multiple-value-list (funcall compare #x7fffffff)) '(t))
         (equal (multiple-value-list (funcall compare #x80000000)) '(nil))
         (equal (multiple-value-list (funcall compare (+ (ash 1 100) 1))) '(t))
         (equal (multiple-value-list (funcall dynamic 100 (ash 1 99))) '(nil))
         (handler-case (progn (funcall compare :invalid) nil) (type-error () t))
         (equal (multiple-value-list (funcall compare -1)) '(nil))))`);
  check(`(let ((bounded (compile-native '(lambda (word count)
                    (declare (optimize (safety 1)))
                    (ldb (byte 64 0) (ash word count)))))
               (visible (compile-native '(lambda (word count)
                    (declare (optimize (safety 1)))
                    (let ((shifted (ash word count)))
                      (values (ldb (byte 64 0) shifted) shifted))))))
    (and (= (funcall bounded #x8000000000000001 -1) #x4000000000000000)
         (= (funcall bounded -1 -65) #xffffffffffffffff)
         (equal (multiple-value-list (funcall visible #x8000000000000001 1))
                '(2 #x10000000000000002))))`);
  // Canonical numeric predicates refine unbounded and bignum integer ranges;
  // their truth facts must not depend on a scalar Wasm representation.
  for (const type of ['integer', '(integer -1267650600228229401496703205376 1267650600228229401496703205376)']) {
    for (const [predicate, alternate, expected] of [
      ['plusp', '1', '(integer 1 *)'],
      ['minusp', '-1', '(integer * -1)'],
      ['zerop', '0', '(integer 0 0)'],
    ]) {
      check(`(let* ((unit (compile-to-hir
          '(lambda (x)
             (declare (type ${type} x) (notinline ${predicate})
                      (optimize (safety 0) (debug 0)))
             (if (${predicate} x) x ${alternate}))))
          (facts (infer-hir-types unit)))
        (hir-type-proves-p (gethash (first (hir-unit-functions unit)) facts t) '${expected}))`);
    }
  }
  // Executed integer predicates, rather than declarations, justify rounding
  // ordered bounds. Both arms and operand orientations include bignum limits.
  check(`(and
    (loop for (left right expected) in
        '(((integer * 9) integer (integer * 9))
          ((integer 4 *) integer (integer 4 *))
          ((integer * 9) (integer 4 *) (integer 4 9))) always
      (and (hir-type-proves-p (hir-type-restrict left right) expected)
           (hir-type-proves-p (hir-type-restrict right left) expected)))
    (null (hir-type-restrict '(integer 10 *) '(integer * 9)))
    (null (hir-type-restrict '(integer * 9) '(integer 10 *))))`);
  for (const threshold of [
    10n, -1073741825n, -1073741824n, 1073741823n, 1073741824n,
    9223372036854775807n, -9223372036854775808n,
  ]) {
    for (const [operator, upper, inclusive] of [
      ['<', true, false], ['<=', true, true],
      ['>', false, false], ['>=', false, true],
    ]) {
      for (const positive of [true, false]) {
        const bound = positive
          ? threshold + (inclusive ? 0n : upper ? -1n : 1n)
          : threshold + (inclusive ? upper ? 1n : -1n : 0n);
        const expected = (positive ? upper : !upper)
          ? `(integer * ${bound})` : `(integer ${bound} *)`;
        const reversed = { '<': '>', '<=': '>=', '>': '<', '>=': '<=' }[operator];
        for (const test of [`(${operator} x ${threshold})`, `(${reversed} ${threshold} x)`]) {
          check(`(hir-type-proves-p
            (soundness-proven-result
              '(lambda (x)
                 (declare (notinline ${operator} ${reversed})
                          (optimize (safety 1) (debug 0)))
                 (if (integerp x)
                     (if ${test} ${positive ? 'x' : bound} ${positive ? bound : 'x'})
                     ${bound}))) '${expected})`);
        }
      }
    }
  }
  // A declaration cannot supply executable integer membership to a proof.
  check(`(not (hir-type-proves-p
    (soundness-proven-result
      '(lambda (x)
         (declare (type integer x) (optimize (safety 1) (debug 0)))
         (if (< x 10) x 9))) '(integer * 9)))`);
  // Observed comparisons cannot transfer a range to a later cell value.
  // Keep threshold effects, primary extraction and saved predicate identity.
  for (const body of [
    '(if (< x (progn (setq x 20) (values 10 :extra))) (< x 10) t)',
    '(let ((test (< x 10))) (setq x 20) (if test (< x 10) t))',
    '(if (not (>= x 10)) (progn (setq x 20) (< x 10)) t)',
    '(if (< x 10) (progn (funcall (lambda () (setq x 20))) (< x 10)) t)',
    '(if (< x 10) (progn (if flag (setq x 20) (setq x 30)) (< x 10)) t)',
  ]) {
    check(`(let ((function (compile-native
        '(lambda (flag)
           (declare (optimize (safety 0) (debug 0)))
           (let ((x 1)) ${body})))))
      (and (null (funcall function nil)) (null (funcall function t))))`);
  }
  // Comparisons against integers do not establish integer membership for
  // rational/float inputs, and must retain operand effects and checked errors.
  for (const safety of [0, 1, 3]) {
    check(`(let ((function (compile-native
        '(lambda (x effect)
           (declare (optimize (safety ${safety}) (debug 0)))
           (if (< x (progn (funcall effect) (values 10 :extra)))
               (values (<= x 9) x) (values nil x))))) (effects 0))
      (and (equal (multiple-value-list
          (funcall function 19/2 (lambda () (incf effects)))) '(nil 19/2))
        (equal (multiple-value-list
          (funcall function 9.5d0 (lambda () (incf effects)))) '(nil 9.5d0))
        (handler-case
          (progn (funcall function :invalid (lambda () (incf effects))) nil)
          (type-error () t))
        (equal (multiple-value-list
          (funcall function 7 (lambda () (incf effects)))) '(t 7))
        (= effects 4)))`);
  }
  // Executed bounds can narrow arithmetic while retaining checked entry facts.
  check(`(let ((function (compile-native
      '(lambda (x)
         (declare (optimize (safety 0) (debug 0)))
         (if (integerp x)
             (if (>= x 0)
                 (if (< x 10) (values (+ x 1) :small) (values x :large))
                 (values x :negative))
             (values x :other))))))
    (and (equal (multiple-value-list (funcall function 7)) '(8 :small))
         (equal (multiple-value-list (funcall function 1073741824)) '(1073741824 :large))
         (equal (multiple-value-list (funcall function -1)) '(-1 :negative))
         (equal (multiple-value-list (funcall function 7.5d0)) '(7.5d0 :other))))`);
  // Default-safety scalar chains retain snapshots, multiple values and
  // canonical promotion when an intermediate leaves the immediate range.
  for (const declaration of ['', '(notinline + - 1+ 1-)']) {
    check(`(let ((function (compile-native
        '(lambda (x)
           (declare ${declaration} (optimize (safety 1) (debug 0)))
           (let* ((a (logand x 1023))
                  (b (+ a 1073741823))
                  (c (- b 1073741824)))
             (values b (1+ (1- c)) a))))))
      (and (loop for x in '(0 1 1023 -1 1267650600228229401496703205375) always
          (let ((a (logand x 1023)))
            (equal (multiple-value-list (funcall function x))
              (list (+ a 1073741823) (- a 1) a))))
        (handler-case (progn (funcall function :invalid) nil) (type-error () t))
        (equal (multiple-value-list (funcall function 7)) '(1073741830 6 7))))`);
  }
  // Ordered comparisons consume saved arithmetic results across later writes
  // and callbacks, retaining values when the result crosses the i31 boundary.
  for (const operator of ['<', '<=', '>', '>=']) {
    check(`(let ((function (compile-native
        '(lambda (x effect)
           (declare (optimize (safety 1) (debug 0)))
           (let ((a (+ (logand x 1023) 1073741823)))
             (setq x 0)
             (funcall effect)
             (values (${operator} a 1073741824) (- a 1073741823) x)))))
        (inputs '(0 1 1023 -1 1267650600228229401496703205375)) (effects 0))
      (and (loop for x in inputs always
          (let ((low (logand x 1023)))
            (equal (multiple-value-list
                (funcall function x (lambda () (incf effects) (values :extra :ignored))))
              (list (${operator} (+ low 1073741823) 1073741824) low 0))))
        (= effects (length inputs))
        (handler-case
          (progn (funcall function :invalid (lambda () (incf effects))) nil)
          (type-error () t))
        (= effects (length inputs))
        (equal (multiple-value-list (funcall function 1 (lambda () (incf effects))))
          (list (${operator} 1073741824 1073741824) 1 0))
        (= effects (1+ (length inputs)))))`);
  }
  // Dynamic integer bounds justify the final strict update, while inclusive
  // guards at the scalar endpoints still require exact bignum promotion.
  for (const [operator, initial, limit, step, expected, reversed] of [
    ['<', '9223372036854775806', '9223372036854775807', '1+', '9223372036854775807'],
    ['<=', '9223372036854775806', '9223372036854775807', '1+', '9223372036854775808'],
    ['>', '-9223372036854775807', '-9223372036854775808', '1-', '-9223372036854775808'],
    ['>=', '-9223372036854775807', '-9223372036854775808', '1-', '-9223372036854775809'],
    ['>', '9223372036854775806', '9223372036854775807', '1+', '9223372036854775807', true],
    ['<', '-9223372036854775807', '-9223372036854775808', '1-', '-9223372036854775808', true],
  ]) {
    check(`(let ((function (compile-native
        '(lambda (limit)
           (declare (type fixnum limit)
             (optimize (space 3) (speed 1) (safety 1) (debug 1)))
           (let ((index ${initial}))
             (loop while (${operator} ${reversed ? 'limit index' : 'index limit'})
               do (setq index (${step} index)))
             (values index :done))))))
      (equal (multiple-value-list (funcall function ${limit})) '(${expected} :done)))`);
  }
  check(`(let ((function (compile-native
      '(lambda (count)
         (declare (type fixnum count)
           (optimize (space 3) (speed 1) (safety 1) (debug 1)))
         (dotimes (index count (values index :done)) nil)))))
    (and (equal (multiple-value-list (funcall function -3)) '(0 :done))
      (equal (multiple-value-list (funcall function 0)) '(0 :done))
      (equal (multiple-value-list (funcall function 7)) '(7 :done))))`);
  check(`(let ((function (compile-native
        '(lambda (x)
           (declare (optimize (safety 1) (debug 0)))
           (1+ (logand x 1023))))))
      (= (funcall function 7) 8))`);
  check(`(let ((function (compile-native
        '(lambda (x)
           (declare (notinline + - 1+ 1-) (optimize (safety 1) (debug 0)))
           (let ((a (logand x 1023))) (1+ (- (+ a 17) 3)))))))
      (= (funcall function 7) 22))`);
  // A proved integer range is independent of storage representation. Outside
  // the range, ordinary arithmetic preserves floating point and large values.
  check(`(let ((function (compile-native
      '(lambda (x)
         (declare (optimize (safety 1) (debug 0)))
         (if (and (integerp x) (>= x -2147483647) (<= x 2147483646))
             (values (+ x 1) :bounded) (values (+ x 1) :general))))))
    (and (loop for x in '(-2147483647 -1073741824 0 1073741823 2147483646) always
        (equal (multiple-value-list (funcall function x)) (list (+ x 1) :bounded)))
      (loop for x in '(-2147483648 2147483647 9223372036854775807 1/2 0.5d0) always
        (equal (multiple-value-list (funcall function x)) (list (+ x 1) :general)))
      (handler-case (progn (funcall function :invalid) nil) (type-error () t))
      (equal (multiple-value-list (funcall function 4)) '(5 :bounded))))`);
  // A bounded operand does not prove a bounded arithmetic result. The last
  // increment can leave signed i32 and must retain the ordinary exact path.
  check(`(let ((function (compile-native
      '(lambda (x)
         (declare (optimize (safety 1) (debug 0)))
         (+ (logand x 2147483647) 1)))))
    (and (= (funcall function 2147483647) 2147483648)
         (= (funcall function 0) 1)))`);
  // Later writes cannot change raw SSA observations or inherit old facts.
  check(`(let ((function (compile-native
      '(lambda (value effect)
         (declare (optimize (safety 1) (debug 0)))
         (let* ((x (logand value 15)) (saved (+ x 1)))
           (setq x (funcall effect))
           (values saved (+ x 1)))))) (effects 0))
    (and (equal (multiple-value-list
        (funcall function 7 (lambda () (incf effects) 0.5d0))) '(8 1.5d0))
      (= effects 1)))`);
  // The final update may leave i64 even when the executed loop guard fits.
  check(`(let ((function (compile-native
      '(lambda (x)
         (declare (type integer x) (inline + <=)
                  (optimize (safety 0) (debug 0)))
         (loop while (<= x 9223372036854775807) do (setq x (+ x 1)))
         (values x :done)))))
    (equal (multiple-value-list (funcall function 9223372036854775806))
      '(9223372036854775808 :done)))`);
  for (const source of [
    '(lambda (x) (declare (type (eql 7) x)) x)',
    '(lambda (x) (the (eql 7) x))',
    `(lambda () (declare (ftype (function () (eql 7)) soundness-external)) (soundness-external))`,
    '(lambda () (let ((x 7)) (funcall (lambda () (setq x 8))) x))',
    '(lambda (flag) (let ((x 7)) (when flag (setq x 8)) x))',
  ]) check(`(not (hir-type-proves-p (soundness-proven-result '${source}) '(eql 7)))`);
  check("(hir-type-proves-p (soundness-proven-result '(lambda () 7)) '(eql 7))");
  // A false n-ary comparison can fail after its first pair. Relational
  // proofs must not turn that arm into the inverse of the first comparison.
  for (const [operator, arguments_, expected] of [
    ['<', '1 2 1', 't'], ['<=', '1 2 1', 't'],
    ['>', '2 1 2', 't'], ['>=', '2 1 2', 't'],
    ['=', '1 1 2', 't'], ['/=', '1 2 2', 't'],
  ]) check(`(let ((function (compile-native
      '(lambda (a b c)
         (declare (type (integer -10 10) a b c) (inline ${operator})
                  (optimize (debug 0) (safety 0)))
         (if (${operator} a b c) :all (${operator} a b))))))
    (eq (funcall function ${arguments_}) ${expected}))`);
  // Integer storage proofs must cover every incoming value. An assertion in
  // the arithmetic scope ends before a later, unrestricted assignment.
  check(`(let* ((function (compile-native
        '(lambda (n replacement)
           (declare (type (integer 0 8) n) (inline + <)
                    (optimize (debug 0) (safety 0)))
           (let ((x 1099511627776))
             (dotimes (i n)
               (setq x (+ (the (integer 0 4503599627370495) x) 1))
               (setq x replacement))
             x))))
      (token (list :retained)) (large (expt 2 90)))
    (and (= (funcall function 0 token) 1099511627776)
         (eq (funcall function 1 token) token)
         (eql (funcall function 1 1/2) 1/2)
         (eql (funcall function 1 0.5d0) 0.5d0)
         (eql (funcall function 1 large) large)
         (= (funcall function 2 42) 42)))`);
  // Earlier boxed observations remain snapshots when integer loop state is
  // stored without boxes. The same edges also carry the reference history.
  check(`(let* ((base 1099511627776)
      (function (compile-native
        '(lambda (n)
           (declare (type (integer 0 8) n) (inline + <)
                    (optimize (debug 0) (safety 0)))
           (let ((x 1099511627776) (y 1099511627786) (history nil))
             (declare (type (integer 0 4503599627370495) x y))
             (dotimes (i n)
               (let ((old x)) (setq x (+ y 1) y (+ old 2)))
               (push (list x y) history))
             (values x y (nreverse history)))))))
    (and (equal (multiple-value-list (funcall function 0))
                (list base (+ base 10) nil))
         (equal (multiple-value-list (funcall function 2))
                (list (+ base 3) (+ base 13)
                      (list (list (+ base 11) (+ base 2))
                            (list (+ base 3) (+ base 13)))))))`);
  // Widen a recurrence's storage without losing the finite range supplied by
  // its declared operand reads. Executable-only proofs still ignore promises.
  evaluate(`(defparameter *soundness-bounded-recurrence*
    '(lambda (count)
       (declare (type (integer 0 16) count) (inline + eql)
                (optimize (safety 0) (debug 0)))
       (let ((index 0))
         (declare (type (integer 0 16) index))
         (tagbody next (if (eql index count) (go done))
           (setq index (+ index 1)) (go next) done)
         (+ index 1)))) (values)`);
  check(`(let* ((unit (compile-to-hir *soundness-bounded-recurrence*))
                (facts (infer-hir-types unit)))
    (and (hir-type-proves-p (gethash (first (hir-unit-functions unit)) facts t)
                            '(integer 1 17))
      (not (hir-type-proves-p (soundness-proven-result *soundness-bounded-recurrence*)
                              '(signed-byte 64)))))`);
  check(`(let ((function (compile-native *soundness-bounded-recurrence*)))
    (loop for count from 0 to 16 always (= (funcall function count) (1+ count))))`);
  await vm.mountFile('/soundness-integer-recurrence.lisp',
    await fs.readFile(new URL('./soundness-integer-recurrence.lisp', import.meta.url), 'utf8'));
  check('(load "/soundness-integer-recurrence.lisp")');
  evaluate(`(deftype soundness-opaque () (error "Proof expanded an opaque DEFTYPE"))
    (defun soundness-predicate (value) (declare (ignore value))
      (error "Proof executed a SATISFIES predicate")) (values)`);
  check(`(and (not (hir-type-proves-p 'soundness-opaque 'integer))
    (not (hir-type-proves-p '(satisfies soundness-predicate) 'integer))
    (hir-type-proves-p '(and integer (satisfies soundness-predicate)) 'integer))`);
  // Query inference must leave opaque runtime work alone. These callbacks
  // deliberately fail if compilation tries to answer the query itself.
  for (const query of [
    "(typep value 'soundness-opaque)",
    "(typep value '(satisfies soundness-predicate))",
    "(subtypep 'soundness-opaque 'integer)",
    "(subtypep '(satisfies soundness-predicate) 'integer)",
  ]) {
    check(`(let ((function (compile-native '(lambda (value)
        (declare (optimize (safety 3) (debug 0))) ${query}))))
      (and (functionp function)
        (let ((type (soundness-proven-result '(lambda (value) ${query}))))
          (and (not (hir-type-proves-p type 'null))
               (not (hir-type-proves-p type '(not null)))))))`);
  }
  // Quoted type operands bypass declaration parsing. A malformed spine or
  // cycle must still finish inference without providing a branch proof.
  check(`(let ((cycle (list 'or 'integer)) (nested 'integer))
    (setf (cddr cycle) cycle)
    (dotimes (i 20) (setq nested (list 'not nested)))
    (and (every (lambda (type)
      (handler-case
        (let ((result (soundness-proven-result
              (list 'lambda '(value) (list 'typep 'value (list 'quote type))))))
          (and (not (hir-type-proves-p result 'null))
               (not (hir-type-proves-p result '(not null)))))
        (error (condition)
          (let ((*print-circle* t)) (plusp (length (princ-to-string condition)))))))
      (list cycle nested '(integer . 3) '(integer (0 1) 5)
            '(not integer integer) '(mod 0)))
      (= (funcall (compile-native '(lambda (value) (+ value 1))) 41) 42)))`);
  // An exhausted proof budget supplies no proof, even for a true relationship.
  check(`(and (not (hir-type-proves-p 'integer 'integer 0))
    (not (hir-type-proves-p 'integer 'integer 32 (list 0))))`);
  // Negative facts use target disjointness, including the overlap of NIL's
  // symbol and list types. Unknown alternatives cannot prove a complement.
  check(`(and
    (every (lambda (case) (hir-type-proves-p (first case) (second case)))
      '((cons (not vector)) (symbol (not number)) (null (not cons))
        (list (not number)) ((or cons string) (not number))
        ((and cons soundness-opaque) (not vector))
        ((member nil :key "text") (not number))
        (cons (not (or number character)))
        (symbol (not (and number integer)))))
    (every (lambda (case) (not (hir-type-proves-p (first case) (second case))))
      '((null (not symbol)) (list (not symbol)) (sequence (not symbol))
        ((or cons number) (not number)) (soundness-opaque (not number))
        ((or cons soundness-opaque) (not vector))
        ((satisfies soundness-predicate) (not number))))
    (not (hir-type-proves-p 'cons '(not vector) 0))
    (not (hir-type-proves-p 'cons '(not vector) 32 (list 0))))`);
  for (const [type, value, predicate] of [
    ['cons', '(cons 1 2)', 'vectorp'],
    ['symbol', ':value', 'integerp'],
    ['simple-vector', '#(1)', 'consp'],
    ['character', '#\\a', 'symbolp'],
  ]) {
    check(`(let ((effects 0)
        (function (compile-native '(lambda (value effect)
          (declare (type ${type} value)
            (optimize (safety 0) (debug 0)))
          (if (${predicate} (progn (funcall effect) value))
            :wrong (values :disjoint nil :extra))))))
      (and (equal (multiple-value-list
          (funcall function ${value} (lambda () (incf effects))))
        '(:disjoint nil :extra)) (= effects 1)))`);
  }
  // A declaration alone cannot remove a checked predicate's other outcome.
  for (const safety of [1, 2, 3]) {
    check(`(let ((function (compile-native '(lambda (value)
      (declare (type cons value) (inline integerp)
        (optimize (safety ${safety}) (debug 0)))
      (if (integerp value) :integer :other)))))
      (and (eq (funcall function 7) :integer)
        (eq (funcall function '(7)) :other)))`);
  }
  // A nonnumeric operand permits identity comparison; a union containing
  // numbers must retain value comparison. Both operands keep their effects.
  for (const [type, left, right, expected] of [
    ['cons', 'object', 'object', 't'],
    ['cons', 'object', '(copy-list object)', 'nil'],
    ['(or cons number)', '(parse-integer text)', '(parse-integer text)', 't'],
  ]) {
    check(`(let* ((object (list :value)) (text "18446744073709551617") (effects nil)
        (function (compile-native '(lambda (left right effect)
          (declare (type ${type} left) (inline eql)
            (optimize (safety 0) (debug 0)))
          (values (eql (progn (funcall effect :left) left)
                       (progn (funcall effect :right) right)) :extra)))))
      (and (equal (multiple-value-list
          (funcall function ${left} ${right} (lambda (tag) (push tag effects))))
        '(${expected} :extra)) (equal effects '(:right :left))))`);
  }
  // Variable shift proofs must enclose every result, including negative
  // operands and counts. Leaving signed i64 supplies no scalar proof.
  check(`(and
    (every (lambda (case)
      (let* ((operand (first case)) (count (second case))
             (result (hir-inline-result-type 'ash (list operand count))))
        (and (hir-type-proves-p result '(signed-byte 64))
          (loop for value from (second operand) to (third operand) always
            (loop for shift from (second count) to (third count) always
              (typep (ash value shift) result))))))
      '(((integer -7 -1) (integer -3 3))
        ((integer -7 7) (integer -3 3))
        ((integer 0 7) (integer -3 3))))
    (hir-type-proves-p
      (hir-inline-result-type 'ash '((integer -1 0) (integer 0 63))) '(signed-byte 64))
    (not (hir-type-proves-p
      (hir-inline-result-type 'ash '((integer 1 1) (integer 0 63))) '(signed-byte 64))))`);
  for (const [countType, count, expected] of [
    ['(integer 0 5)', 3, -136], ['(integer -5 0)', -2, -5],
  ]) {
    check(`(let ((effects nil)
        (function (compile-native '(lambda (value count effect)
          (declare (type (integer -100 100) value) (type ${countType} count)
            (inline ash) (optimize (safety 0) (debug 0)))
          (values (ash (progn (funcall effect :left) value)
                       (progn (funcall effect :right) count)) :extra)))))
      (and (equal (multiple-value-list
          (funcall function -17 ${count} (lambda (value) (push value effects))))
        '(${expected} :extra))
        (equal effects '(:right :left))))`);
  }
  // The compound shift and field extraction must preserve both operand
  // snapshots and the field through the native bundle's function return.
  const shiftBody = `(value count suffix)
    (declare (optimize (safety 1) (debug 0)))
    (let ((field (ldb (byte 63 0) (ash value count))))
      (funcall suffix field value count field))`;
  await vm.mountFile('/soundness-field-shift.lisp', `(in-package :miricl-compiler)
    (defun soundness-field-shift ${shiftBody})`);
  evaluate(`(let ((*compile-fasl-initializers* nil))
      (compile-file "/soundness-field-shift.lisp" :verbose nil))
    (load "/soundness-field-shift.wasm")
    (compile-native-bundle "/soundness-field-shift.wasm" "/soundness-field-shift-native.wasm")
    (load "/soundness-field-shift-native.wasm") (values)`);
  for (const expression of [
    `(compile-native '(lambda ${shiftBody}))`,
    `#'soundness-field-shift`,
  ]) {
    check(`(let ((calls 0) (function ${expression}))
      (flet ((record (field value count again)
               (incf calls)
               (values field value count again)))
        (and (equal (multiple-value-list (funcall function 2147483649 1 #'record))
                    '(4294967298 2147483649 1 4294967298))
             (handler-case (progn (funcall function :value :count #'record) nil)
               (type-error (condition) (eq (type-error-datum condition) :value)))
             (handler-case (progn (funcall function 0 :count #'record) nil)
               (type-error (condition) (eq (type-error-datum condition) :count)))
             (equal (multiple-value-list (funcall function 1 63 #'record))
                    '(0 1 63 0))
             (null (multiple-value-list (funcall function 1 0
                      (lambda (field value count again)
                        (record field value count again)
                        (values)))))
             (= calls 3))))`);
  }
  // A private literal BYTE can feed LDB without changing suffix values or
  // the checked behavior of a discarded extraction.
  check(`(let ((field (compile-native '(lambda (value)
                 (declare (optimize (debug 0)))
                 (values (ldb (byte 13 64) value) value))))
               (discard (compile-native '(lambda (value)
                 (declare (optimize (debug 0)))
                 (ldb (byte 0 17) value)
                 :done))))
      (and (equal (multiple-value-list (funcall field -1)) '(8191 -1))
           (equal (multiple-value-list (funcall field 9223372036854775807))
                  '(0 9223372036854775807))
           (equal (multiple-value-list (funcall field 115292150460684697600))
                  '(6 115292150460684697600))
           (handler-case (progn (funcall discard :wrong-type) nil)
             (type-error (condition) (eq (type-error-datum condition) :wrong-type)))
           (eq (funcall discard 17) :done)))`);
  check(`(let ((field (compile-native '(lambda (spec value) (ldb spec value)))))
      (and (equal (multiple-value-list (funcall field (byte 64 0) 9223372036854775807))
                  '(9223372036854775807))
           (equal (multiple-value-list (funcall field (byte 64 1) 9223372036854775807))
                  '(4611686018427387903))))`);
  // The shared deposit worker preserves the order of checked errors and
  // leaves the native caller usable after a miss, including at width zero.
  for (const [operation, expected] of [['dpb', 42333], ['deposit-field', 93]]) {
    check(`(let ((deposit (compile-native '(lambda (replacement spec destination)
                   (${operation} (values replacement :extra) spec destination))))
                 (fixed (compile-native '(lambda (replacement spec destination)
                   (values (${operation} replacement spec destination) :kept)))))
      (flet ((reject (replacement spec destination datum expected-type)
               (handler-case (progn (funcall deposit replacement spec destination) nil)
                 (type-error (condition)
                   (and (eq (type-error-datum condition) datum)
                        (eq (type-error-expected-type condition) expected-type))))))
        (and (reject :replacement :spec :destination :destination 'integer)
             (reject :replacement :spec 0 :replacement 'integer)
             (reject 1 :spec 0 :spec 'list)
             (reject 1 nil 0 nil 'unsigned-byte)
             (reject :replacement (byte 0 7) 0 :replacement 'integer)
             (equal (multiple-value-list (funcall deposit 165 (byte 8 8) 93))
                    '(${expected}))
             (equal (multiple-value-list (funcall fixed 165 (byte 8 8) 93))
                    '(${expected} :kept))
             (equal (multiple-value-list (funcall fixed 0 (byte 4 60) -1))
                    '(-17293822569102704641 :kept)))))`);
  }
  // Non-NIL proofs share the target's numeric/array rules. General sequences
  // and symbols can contain NIL; an opaque restriction supplies no new fact.
  check(`(and
    (every (lambda (type) (hir-type-proves-p type '(not null)))
      '(bignum ratio bit-vector (simple-bit-vector 8) base-string
        (simple-array bit (8)) (and bit-vector (satisfies soundness-predicate))))
    (every (lambda (type) (not (hir-type-proves-p type '(not null))))
      '(null list symbol sequence (or null bit-vector) soundness-opaque
        (satisfies soundness-predicate))))`);
  check(`(let ((effects 0)
      (function (compile-native '(lambda (value effect)
        (declare (type bit-vector value) (inline null)
          (optimize (safety 0) (debug 0)))
        (values (null (progn (funcall effect) value)) :kept)))))
    (and (equal (multiple-value-list
        (funcall function #* (lambda () (incf effects)))) '(nil :kept))
      (= effects 1)))`);
  // A direct truth proof removes only the test, preserving its effects and
  // the selected arm's entire value group. Mutable cells keep both outcomes.
  for (const [type, value, expected] of [
    ['bit-vector', '#*', '(:present nil :extra)'],
    ['ratio', '1/2', '(:present nil :extra)'],
    ['null', 'nil', '(:missing :extra)'],
    ['(or null bit-vector)', 'nil', '(:missing :extra)'],
    ['(or null bit-vector)', '#*', '(:present nil :extra)'],
  ]) {
    check(`(let ((effects 0)
        (function (compile-native '(lambda (value effect)
          (declare (type ${type} value) (optimize (safety 0) (debug 0)))
          (if (progn (funcall effect) value)
            (values :present nil :extra) (values :missing :extra))))))
      (and (equal (multiple-value-list
          (funcall function ${value} (lambda () (incf effects)))) '${expected})
        (= effects 1)))`);
  }
  check(`(let ((function (compile-native '(lambda (replace)
      (declare (optimize (safety 0) (debug 0)))
      (let ((value #*))
        (funcall (lambda () (when replace (setq value nil))))
        (if value (values :present :extra) (values :missing)))))))
    (and (equal (multiple-value-list (funcall function nil)) '(:present :extra))
      (equal (multiple-value-list (funcall function t)) '(:missing))))`);
  // Executed truth tests establish facts at checked safeties too. Their
  // extent is limited by real writes, capture and control-flow joins, rather
  // than by declared parameter types or the result of an ordinary callee.
  for (const safety of [1, 2, 3]) {
    check(`(let ((effects 0)
        (function (compile-native '(lambda (value effect)
          (declare (optimize (safety ${safety}) (debug 0)))
          (if value
            (progn (funcall effect)
              (if value (values :present nil :extra) :wrong))
            (progn (funcall effect)
              (if value :wrong (values :missing :extra))))))))
      (and (equal (multiple-value-list
          (funcall function :value (lambda () (incf effects)))) '(:present nil :extra))
        (equal (multiple-value-list
          (funcall function nil (lambda () (incf effects)))) '(:missing :extra))
        (= effects 2)))`);
    check(`(let ((function (compile-native '(lambda (value)
        (declare (optimize (safety ${safety}) (debug 0)))
        (if value
          (progn (setq value nil) (if value :wrong (values :cleared :extra)))
          (progn (setq value :new) (if value (values :set :extra) :wrong)))))))
      (and (equal (multiple-value-list (funcall function t)) '(:cleared :extra))
        (equal (multiple-value-list (funcall function nil)) '(:set :extra))))`);
    check(`(let ((function (compile-native '(lambda (value)
        (declare (optimize (safety ${safety}) (debug 0)))
        (let ((change (lambda () (setq value (not value)))))
          (if value
            (progn (funcall change) (if value :wrong :cleared))
            (progn (funcall change) (if value :set :wrong))))))))
      (and (eq (funcall function t) :cleared)
        (eq (funcall function nil) :set)))`);
    check(`(let ((function (compile-native '(lambda (value observe)
        (declare (optimize (safety ${safety}) (debug 0)))
        (when observe (if value :present :missing))
        (if value (values :present :extra) (values :missing :extra))))))
      (and (equal (multiple-value-list (funcall function t nil)) '(:present :extra))
        (equal (multiple-value-list (funcall function nil nil)) '(:missing :extra))
        (equal (multiple-value-list (funcall function t t)) '(:present :extra))
        (equal (multiple-value-list (funcall function nil t)) '(:missing :extra))))`);
  }
  // A false canonical predicate establishes a complement for later reads.
  // Writes, captured aliases and paths which skipped the test end that fact.
  for (const safety of [0, 3]) {
    for (const change of [
      '(setq value (list :new))',
      '(funcall (lambda () (setq value (list :new))))',
    ]) {
      check(`(let ((effects 0)
          (function (compile-native '(lambda (value effect)
            (declare (optimize (safety ${safety}) (debug 0)))
            (if (consp value) :wrong
              (progn (funcall effect)
                (unless (consp value) ${change})
                (if (consp value) (values :changed nil :extra) :wrong)))))))
        (and (equal (multiple-value-list
            (funcall function :old (lambda () (incf effects))))
          '(:changed nil :extra)) (= effects 1)))`);
    }
    check(`(let ((function (compile-native '(lambda (value observe)
      (declare (optimize (safety ${safety}) (debug 0)))
      (when observe (if (consp value) :cons :atom))
      (if (consp value) (values :cons nil :extra) (values :atom :extra))))))
      (every (lambda (observe)
        (and (equal (multiple-value-list (funcall function '(1) observe)) '(:cons nil :extra))
          (equal (multiple-value-list (funcall function :atom observe)) '(:atom :extra))))
        '(nil t)))`);
  }
  // Both size preferences preserve predicate operands, branch polarity and
  // value groups, including the debugger's retained-code configuration.
  for (const [space, speed] of [[3, 1], [1, 3]]) {
    for (const safety of [0, 3]) {
      for (const debug of [0, 2]) {
        check(`(let ((function (compile-native '(lambda (x y effect)
            (declare (optimize (space ${space}) (speed ${speed}) (safety ${safety}) (debug ${debug})))
            (values (consp (funcall effect :object x))
              (eq (funcall effect :left x) (funcall effect :right y))
              (if (consp x) :cons :atom) (if (eq x y) :same :different)))))
            (objects (list nil 17 (ash 1 80) :symbol #\\a #(1) '(1))))
          (every (lambda (object)
            (every (lambda (other)
              (let ((effects nil))
                (and (equal (multiple-value-list
                    (funcall function object other
                      (lambda (tag value) (push tag effects) (values value :discarded))))
                  (list (consp object) (eq object other)
                    (if (consp object) :cons :atom) (if (eq object other) :same :different)))
                  (equal effects '(:right :left :object)))))
              objects)) objects))`);
      }
    }
  }

  // Inline APPLY preserves fresh spines, operand order and all values.
  for (const safety of [0, 1, 2, 3]) {
    for (const constructor of [
      '(list (funcall effect :first) (funcall effect :second))',
      '(cons (funcall effect :first) (cons (funcall effect :second) nil))',
    ]) {
      check(`(let ((effects nil)
          (function (compile-native '(lambda (effect)
            (declare (inline list cons) (optimize (safety ${safety}) (debug 0)))
            (apply (lambda (&rest arguments) (values arguments :extra)) ${constructor})))))
        (flet ((effect (tag) (push tag effects)
                 (values (if (eq tag :first) 11 22) :discarded)))
          (let* ((first (multiple-value-list (funcall function #'effect)))
                 (second (multiple-value-list (funcall function #'effect))))
            (and (equal first '((11 22) :extra)) (equal second first)
              (not (eq (car first) (car second)))
              (equal effects '(:second :first :second :first))))))`);
    }
    // Check the current argument spine after aliased mutation, including
    // mutations through a callback.
    // A useful TYPE-ERROR may identify the whole bad input or its dotted tail.
    for (const mutation of [
      '(rplacd alias :dotted)',
      '(rplacd alias arguments)',
      '(funcall mutate alias)',
    ]) {
      check(`(let* ((arguments (list 1 2))
          (function (compile-native '(lambda (arguments mutate)
            (declare (inline list cons rplacd)
              (optimize (safety ${safety}) (debug 0)))
            (apply (lambda (&rest checked) (declare (ignore checked)) nil) arguments)
            (let ((alias arguments)) ${mutation})
            (apply (lambda (&rest result) result) arguments)))))
        (and (handler-case
               (progn (funcall function arguments
                 (lambda (alias) (rplacd alias :dotted))) nil)
               (type-error (condition)
                 (and (type-error-expected-type condition)
                   (or (eq (type-error-datum condition) arguments)
                     ${mutation === '(rplacd alias arguments)' ? 'nil' : '(eq (type-error-datum condition) :dotted)'}))))
          (progn (rplacd arguments nil)
            (equal (apply (lambda (&rest result) result) arguments) '(1)))))`);
    }
    check(`(let ((function (compile-native '(lambda (arguments)
        (declare (type list arguments) (optimize (safety ${safety}) (debug 0)))
        (apply (lambda (&rest result) result) arguments)))))
      (let ((arguments (cons 1 :dotted)))
        (handler-case (progn (funcall function arguments) nil)
          (type-error (condition)
            (and (type-error-expected-type condition)
              (or (eq (type-error-datum condition) arguments)
                  (eq (type-error-datum condition) :dotted)))))))`);
    recover();
  }
  // Check the argument spine selected after multiple-value binding or a join.
  for (const body of [
    `(multiple-value-bind (proper arguments) (values (list 1 2) supplied)
       (declare (ignore proper)) (apply (lambda (&rest result) result) arguments))`,
    `(let ((arguments (list 1 2)))
       (when supplied (rplacd arguments :dotted))
       (apply (lambda (&rest result) result) arguments))`,
    `(let ((arguments (list 1 2)))
       (let ((mutate (lambda () (rplacd arguments :dotted))))
         (funcall mutate))
       (apply (lambda (&rest result) result) arguments))`,
  ]) {
    check(`(let ((function (compile-native '(lambda (supplied)
        (declare (inline list cons rplacd) (optimize (safety 0) (debug 0))) ${body}))))
      (handler-case (progn (funcall function :dotted) nil) (type-error () t)))`);
  }

  // Field and bit facts must meet all paths and end at observations. ANSI
  // covers the individual operators; these exercise their optimized composition.
  for (const safety of [0, 3]) {
    check(`(let ((function (compile-native '(lambda (change)
        (declare (inline cons car cdr rplaca) (optimize (safety ${safety}) (debug 0)))
        (let ((object (cons :old :tail)))
          (when change (rplaca object :new))
          (values (car object) (cdr object)))))))
      (and (equal (multiple-value-list (funcall function nil)) '(:old :tail))
        (equal (multiple-value-list (funcall function t)) '(:new :tail))))`);
    check(`(let ((function (compile-native '(lambda (value)
        (declare (inline cons car rplaca eq) (optimize (safety ${safety}) (debug 0)))
        (let* ((object (cons :old nil)) (first (rplaca object :intermediate))
               (last (rplaca object value)))
          (values (eq first object) (eq last object) (car object) :extra))))))
      (equal (multiple-value-list (funcall function :final)) '(t t :final :extra)))`);
    check(`(let ((function (compile-native '(lambda ()
        (declare (inline cons car rplaca) (optimize (safety ${safety}) (debug 0)))
        (let ((object (cons :old nil)))
          (rplaca object :observed)
          (let ((observed (car object)))
            (rplaca object :final) (values observed (car object))))))))
      (equal (multiple-value-list (funcall function)) '(:observed :final)))`);
    check(`(let ((function (compile-native '(lambda (observe)
        (declare (inline cons car rplaca) (optimize (safety ${safety}) (debug 0)))
        (let ((object (cons :old nil)))
          (handler-case
            (progn (rplaca object :observed) (funcall observe object)
              (rplaca object :final))
            (error () (values (car object) :recovered))))))))
      (equal (multiple-value-list
        (funcall function (lambda (object)
          (unless (eq (car object) :observed) (throw 'soundness-wrong-store nil))
          (error "Observe the preceding store")))) '(:observed :recovered)))`);
    check(`(let ((function (compile-native '(lambda (value choose)
        (declare (type integer value) (inline logand logior evenp)
          (optimize (safety ${safety}) (debug 0)))
        (evenp (if choose (logand value -2) (logior value 1)))))))
      (and (funcall function 37 t) (not (funcall function 37 nil))))`);
    check(`(let ((function (compile-native '(lambda (input)
        (declare (type integer input) (inline logand logior evenp)
          (optimize (safety ${safety}) (debug 0)))
        (let ((value (logand input -2)))
          (funcall (lambda () (setq value (logior value 1))))
          (evenp value))))))
      (not (funcall function 37)))`);
    check(`(let ((effects nil)
        (function (compile-native '(lambda (effect)
          (declare (inline logand evenp) (optimize (safety ${safety}) (debug 0)))
          (values (evenp (logand (funcall effect) -2)) :extra)))))
      (and (equal (multiple-value-list
          (funcall function (lambda () (push :operand effects) (values 37 :discarded))))
        '(t :extra)) (equal effects '(:operand))))`);
  }
  check(`(let ((function (compile-native '(lambda (value)
      (declare (integer value) (inline evenp) (optimize (safety 3) (debug 0)))
      (evenp value)))))
    (and (handler-case (progn (funcall function 2.0) nil) (type-error () t))
      (funcall function 2) (not (funcall function 3))))`);
  // Ordinary standard calls keep checked boundaries and operand effects when
  // composed, including the debugger's retained-code configuration.
  for (const debug of [0, 2]) {
    check(`(let ((character (compile-native '(lambda (object index effect)
          (declare (optimize (safety 3) (debug ${debug})))
          (values (char-code (char (progn (funcall effect :string) object)
                                  (progn (funcall effect :index) index))) :extra))))
        (head (compile-native '(lambda (object effect)
          (declare (optimize (safety 3) (debug ${debug})))
          (values (car (progn (funcall effect :list) object)) :extra))))
        (string (make-array 2 :element-type 'character :fill-pointer 0
                   :initial-contents "ab"))
        (events nil))
      (labels ((effect (tag) (push tag events)))
        (and (equal (multiple-value-list (funcall character string 1 #'effect))
                    (list (char-code #\\b) :extra))
          (equal events '(:index :string))
          (progn (setq events nil)
            (handler-case (progn (funcall character :not-a-string 0 #'effect) nil)
              (type-error () (member :string events))))
          (progn (setq events nil)
            (handler-case (progn (funcall head :not-a-list #'effect) nil)
              (type-error () (equal events '(:list)))))
          (equal (multiple-value-list (funcall head (cons :head :tail) #'effect))
                 '(:head :extra))
          (equal (multiple-value-list (funcall head nil #'effect)) '(nil :extra))
          (equal (multiple-value-list (funcall character string 1 #'effect))
                 (list (char-code #\\b) :extra)))))`);
  }
  // Only exact CL symbols have standard result facts. Shadowed names keep
  // live user dispatch, complete values and captured function identities.
  evaluate(`(defpackage :soundness-shadow (:use :cl)
    (:shadow :consp :eq :evenp :svref :list :abs :class-name)) (values)`);
  // Conditional operation facts need explicit domains and independent
  // obligations. An opaque type query must never execute user code.
  evaluate(`(deftype soundness-query-opaque ()
    (error "Proof query expanded an opaque type")) (values)`);
  check(`(let* ((unit (compile-to-hir '(lambda (x y) (< x y))))
        (function (first (hir-unit-functions unit)))
        (call (loop for block in (hir-function-blocks function) thereis
          (find-if (lambda (instruction) (eq (hir-instruction-opcode instruction) :call))
            (hir-block-instructions block))))
        (operands (cddr (hir-instruction-inputs call)))
        (left (first operands)) (right (second operands))
        (facts (make-hash-table :test 'eq)))
    (setf (gethash left facts) 'list (gethash right facts) 'integer)
    (and (hir-standard-property-negative-p 'endp (list left) :may-signal facts)
      (not (hir-standard-property-negative-p 'endp operands :may-signal facts))
      (not (hir-standard-property-negative-p 'endp (list right) :may-signal facts))
      (not (hir-standard-property-negative-p 'endp (list left) :poll-free facts))
      (not (hir-standard-property-negative-p 'identity (list left) :allocation facts))
      (not (hir-standard-property-negative-p 'funcall operands :callbacks facts))
      (not (hir-standard-property-negative-p (make-symbol "ENDP") (list left) :may-signal facts))
      (not (hir-standard-property-negative-p 'endp (list left) :may-signal facts (list 0)))
      (progn (setf (gethash left facts) 'integer)
        (multiple-value-bind (answer dependencies)
            (hir-standard-property-negative-p '< operands :may-signal facts)
          (and answer (equal dependencies operands))))
      (progn (setf (gethash right facts) t)
        (not (hir-standard-property-negative-p '< operands :may-signal facts)))
      (every (lambda (type)
        (setf (gethash left facts) type)
        (not (hir-standard-property-negative-p 'endp (list left) :may-signal facts)))
        '(soundness-query-opaque (satisfies soundness-query-never-run)))))`);
  // A retained helper's return type supplies the domain while its callback
  // and errors remain observable before the discarded operation checkpoint.
  check(`(let ((events nil)
      (function (compile-native '(lambda (effect)
        (declare (optimize (space 3) (speed 1) (safety 1) (debug 0)))
        (labels ((empty (callback) (funcall callback :operand) nil))
          (declare (notinline empty))
          (endp (empty effect)) (values :after nil :tail))))))
    (and (equal (multiple-value-list
        (funcall function (lambda (event) (push event events)))) '(:after nil :tail))
      (equal events '(:operand))
      (handler-case (progn (funcall function (lambda (event)
        (declare (ignore event)) (error "Operand callback"))) nil) (simple-error () t))
      (equal (multiple-value-list (funcall function
        (lambda (event) (declare (ignore event))))) '(:after nil :tail))))`);
  check(`(let ((function (compile-native '(lambda (replacement)
      (declare (optimize (space 3) (speed 1) (safety 1) (debug 0)))
      (let ((object nil))
        (when (listp object)
          (funcall (lambda () (setq object replacement))) (endp object)) :after)))))
    (and (handler-case (progn (funcall function :atom) nil) (type-error () t))
      (eq (funcall function nil) :after)))`);
  // Inventory membership alone supplies no generic-method result proof.
  // Exact standardized function identity excludes other CL symbols and
  // same-name user functions; malformed function-name shapes stay bounded.
  check(`(and
    (every #'standard-function-name-p
      '(cl:abs cl:mapcar cl:compile-file cl:make-instance cl:class-name
        (cl:setf cl:class-name) (cl:setf cl:documentation)))
    (notany #'standard-function-name-p
      '(cl:when cl:if cl:fixnum cl:*package* soundness-shadow::abs
        (cl:setf cl:car) (cl:setf soundness-shadow::class-name)
        (cl:setf cl:class-name :extra) (cl:setf . cl:class-name)))
    (let ((name (list 'cl:setf 'cl:class-name)))
      (setf (cddr name) name)
      (not (standard-function-name-p name)))
    (null (standard-function-result-count 'cl:funcall))
    (null (standard-function-result-count 'cl:make-instance))
    (not (hir-type-proves-p
      (soundness-proven-result
        '(lambda (x) (declare (notinline soundness-shadow::abs))
           (soundness-shadow::abs x))) 'real)))`);
  check(`(let ((effects nil)
        (function (compile-native '(lambda (object effect)
          (declare (optimize (safety 3) (debug 0)))
          (setf (third (progn (funcall effect :object) object))
                (progn (funcall effect :value) (values 42 :discarded)))))))
    (flet ((effect (event) (push event effects)))
      (and
        (handler-case (progn (funcall function '(a b . c) #'effect) nil)
          (type-error () (equal effects '(:value :object))))
        (let ((object (list 'a 'b 'c 'd)))
          (setq effects nil)
          (and (equal (multiple-value-list (funcall function object #'effect)) '(42))
            (equal effects '(:value :object)) (equal object '(a b 42 d)))))))`);
  for (const [name, arguments_, expected] of [
    ['consp', 'object', '(nil)'],
    ['eq', 'object object', '(t)'],
    ['evenp', '2', '(t)'],
    ['svref', '#(42) 0', '(42)'],
    ['list', 'object', '((:identity))'],
  ]) {
    check(`(let* ((name 'soundness-shadow::${name}) (object :identity)
        (initial (compile-native '(lambda (&rest arguments) (declare (ignore arguments))
          (values :initial :second))))
        (replacement (compile-native '(lambda (&rest arguments) (declare (ignore arguments))
          (values :replacement :extra)))))
      (setf (symbol-function name) initial)
      (let* ((ordinary (compile-native '(lambda (object)
                 (declare (optimize (safety 3) (debug 0)))
                 (soundness-shadow::${name} ${arguments_}))))
             (indirect (compile-native '(lambda (object)
                 (declare (notinline soundness-shadow::${name}))
                 (soundness-shadow::${name} ${arguments_}))))
             (standard (compile-native '(lambda (object) (cl:${name} ${arguments_}))))
             (captured (symbol-function name))
             (closure (funcall (compile-native '(lambda (saved object)
               (lambda () (funcall saved object)))) captured object)))
        (and (equal (multiple-value-list (funcall ordinary object)) '(:initial :second))
          (equal (multiple-value-list (funcall standard object)) '${expected})
          (progn (setf (symbol-function name) replacement)
            (and (equal (multiple-value-list (funcall ordinary object)) '(:replacement :extra))
              (equal (multiple-value-list (funcall indirect object)) '(:replacement :extra))
              (equal (multiple-value-list (funcall closure)) '(:initial :second))
              (eq captured initial)
              (equal (multiple-value-list
                (funcall (compile-native '(lambda (object)
                  (declare (inline soundness-shadow::${name}))
                  (soundness-shadow::${name} ${arguments_}))) object)) '(:replacement :extra)))))))`);
  }
  check(`(let* ((name 'soundness-shadow::list) (original #'list)
      (replacement (compile-native '(lambda (x) (declare (ignore x))
        (values :replacement :extra)))))
    (setf (symbol-function name) original)
    (let* ((module (compile-native-module
              '((defun soundness-module-list (x) (soundness-shadow::list x))
                (defun soundness-module-list-notinline (x)
                  (declare (notinline soundness-shadow::list)) (soundness-shadow::list x)))
              :inline nil))
           (callers (mapcar (lambda (name) (cdr (assoc name module)))
             '(soundness-module-list soundness-module-list-notinline)))
           (ordinary-apply (compile-native '(lambda (x)
             (apply (lambda (&rest result) result) (soundness-shadow::list x))))))
      (and (every #'functionp callers)
        (every (lambda (function) (equal (funcall function 1) '(1))) callers)
        (equal (funcall ordinary-apply 2) '(2))
        (progn (setf (symbol-function name) replacement)
          (and (every (lambda (function)
                 (equal (multiple-value-list (funcall function 1)) '(:replacement :extra))) callers)
            (handler-case (progn (funcall ordinary-apply 2) nil)
              (type-error (condition) (eq (type-error-datum condition) :replacement))))))))`);
  // A named call saves its callable before operand effects and still uses
  // the live definition on the next invocation. Exercise primary cleanup
  // for a callee returning secondary values and for a callee returning none.
  check(`(let* ((name 'soundness-shadow::five-primary)
      (original (lambda (a b c d e) (values (list a b c d e) :secondary)))
      (replacement (lambda (a b c d e) (declare (ignore a b c d e)) (values)))
      (events nil))
    (unwind-protect
         (progn
           (setf (fdefinition name) original)
           (let ((caller (compile-native '(lambda (a b c d e observe)
                    (declare (optimize (space 2) (speed 1) (safety 1) (debug 0)))
                    (let ((result (soundness-shadow::five-primary
                                    (progn (funcall observe :a) a)
                                    (progn (funcall observe :b) b)
                                    (progn (funcall observe :c) c)
                                    (progn (funcall observe :d) d)
                                    (progn (funcall observe :e) e))))
                      (values result))))))
             (and (equal (multiple-value-list
                           (funcall caller 1 2 3 4 5
                             (lambda (event)
                               (push event events)
                               (when (eq event :a) (setf (fdefinition name) replacement)))))
                         '((1 2 3 4 5)))
                  (equal (reverse events) '(:a :b :c :d :e))
                  (equal (multiple-value-list (funcall caller 1 2 3 4 5 #'identity))
                         '(nil)))))
      (fmakunbound name)))`);
  // Exercise both fixed and packet argument transport with fresh standard LIST
  // results, primary argument values, and observable left-to-right effects.
  for (const count of [9, 129]) {
    const operands = Array.from({length: count}, (_, index) =>
      `(progn (funcall effect ${index}) (values x :discarded))`).join(' ');
    for (const declaration of ['', '(notinline list)', '(inline list)']) {
      check(`(let ((function (compile-native '(lambda (x effect)
          (declare ${declaration} (optimize (safety 3) (debug 0)))
          (list ${operands}))))
          (events nil) (object (list :identity)))
        (let* ((first (funcall function object (lambda (index) (push index events))))
               (second (funcall function object (lambda (index) (declare (ignore index)))))
               (expected (make-list ${count} :initial-element object)))
          (and (equal (reverse events) (loop for index below ${count} collect index))
            (equal first expected) (equal second expected)
            (every (lambda (item) (eq item object)) first)
            (loop for left on first for right on second always (not (eq left right)))
            (progn (rplaca first :changed) (eq (car second) object)))))`);
    }
  }
  // ANSI covers MEMBER generally; this targets quoted integer selection while
  // retaining the original tail and first duplicate, including a bignum key.
  for (const declaration of ['', '(notinline member)', '(inline member)']) {
    check(`(let ((function (compile-native '(lambda (item)
      (declare ${declaration} (optimize (safety 3) (debug 0)))
      (values (member item '#1=(3 4 5 4 6 7 8 1180591620717411303424)) '#1#)))))
    (every (lambda (key)
      (multiple-value-bind (tail items) (funcall function key)
        (let ((expected (member key items :test #'eql)))
          (and (eq tail expected) (equal tail expected)))))
      '(3 4 5 8 1180591620717411303424 0 9 4.0 #\\a)))`);
  }
  // Standard-operation facts describe executable values, including reads
  // through immutable captures. Writes and mixed joins must retain complete
  // values from an arbitrary replacement rather than inherit CAR's contract.
  for (const [body, changed] of [
    ["(let ((operation #'car)) (funcall operation object))", false],
    ["(let ((operation (if choose #'car #'car))) (funcall operation object))", false],
    ["(let ((operation #'car)) (funcall (lambda () (funcall operation object))))", false],
    ["(let ((operation (if choose #'car replacement))) (funcall operation object))", true],
    ["(let ((operation #'car)) (let ((call (lambda () (funcall operation object)))) (setq operation replacement) (funcall call)))", true],
    ["(let ((operation #'car)) (let ((saved operation)) (funcall (lambda () (setq operation replacement))) (funcall saved object)))", false],
  ]) {
    check(`(let ((function (compile-native '(lambda (object replacement choose)
          (declare (optimize (safety 3) (debug 0))) ${body})))
        (replacement (lambda (object) (values :replacement object :extra)))
        (object (list :head :tail)))
      (and (equal (multiple-value-list (funcall function object replacement nil))
                  ${changed ? '(list :replacement object :extra)' : "'(:head)"})
        (equal (multiple-value-list (funcall function object replacement t))
          ${changed && body.includes('if choose') ? "'(:head)" : changed ? '(list :replacement object :extra)' : "'(:head)"})))`);
  }
  check(`(let ((events nil)
      (function (compile-native '(lambda (object effect)
        (declare (optimize (safety 3) (debug 0)))
        (funcall (progn (funcall effect :designator) #'car)
                 (progn (funcall effect :argument) (values object :discarded)))))))
    (and (equal (multiple-value-list
        (funcall function '(:head) (lambda (event) (push event events)))) '(:head))
      (equal events '(:argument :designator))
      (progn (setq events nil)
        (handler-case
          (progn (funcall function 17 (lambda (event) (push event events))) nil)
          (type-error () (equal events '(:argument :designator)))))
      (eq (funcall function '(:recovered) (lambda (event) (declare (ignore event)))) :recovered)))`);
  // Known test designators may select a checked shared search, while all
  // designator/operand effects and the original tail or pair stay observable.
  for (const name of ['member', 'assoc']) {
    for (const declaration of ['', `(notinline ${name})`]) {
      for (const control of [':test', ':test-not']) {
        check(`(let* ((events nil)
            (first (cons :first :one)) (match (cons :match :two))
            (items ${name === 'assoc' ? '(list nil first match (cons :match :duplicate))' : "(list :first :match :match)"})
            (function (compile-native '(lambda (item items effect)
              (declare ${declaration} (optimize (safety 3) (debug 0)))
              (let ((test (progn (funcall effect :test) #'${control === ':test' ? 'eql' : 'eq'})))
                (${name} (progn (funcall effect :item) (values item :discarded))
                         (progn (funcall effect :items) items)
                         ${control} test :key (progn (funcall effect :key) nil)))))))
          (labels ((effect (event) (push event events))
                   (probe (item)
                     (let ((answer (multiple-value-list (funcall function item items #'effect))))
                       (and (null (cdr answer))
                            (eq (car answer) ${name === 'assoc' ? 'match' : '(cdr items)'})))))
            (and (probe ${control === ':test' ? ':match' : ':first'})
              (equal events '(:key :items :item :test))
              (handler-case (progn (funcall function :match 17 #'effect) nil)
                (type-error (condition) (eq (type-error-datum condition) 17)))
              (probe ${control === ':test' ? ':match' : ':first'}))))`);
      }
      check(`(let ((seen nil)
          (function (compile-native '(lambda (items key)
            (declare ${declaration} (optimize (safety 3) (debug 0)))
            (${name} :match items :test #'eql :key key)))))
        (let* ((first (list :first)) (match (list :match))
            (items ${name === 'assoc' ? '(list nil (cons first :one) (cons match :two))' : '(list first match)'})
            (expected ${name === 'assoc' ? '(third items)' : '(cdr items)'}))
          (and (let ((answer (multiple-value-list
              (funcall function items (lambda (object)
                (push object seen) (values (car object) :discarded))))))
              (and (null (cdr answer)) (eq (car answer) expected)))
            (member first seen :test #'eq) (member match seen :test #'eq)
            (handler-case
              (progn (funcall function items (lambda (object)
                (declare (ignore object)) (error "Search key callback"))) nil)
              (simple-error () t))
            (eq (funcall function items #'car) expected))))`);
    }
  }
  recover();
  console.log('Soundness: proofs remain conservative across declarations, mutation and opaque types; user names retain live dispatch and values.');

  // Constants used after recursion must not create large retained frames.
  // This case overflowed the ordinary browser-compatible stack when every
  // repeated function name was cached for the entire native invocation.
  const names = Array.from({length: 80}, (_, index) => `soundness-effect-${index}`);
  const repetitions = 8, depth = 1024;
  const calls = Array.from({length: repetitions}, () => names.map(name => `(${name} n)`).join(' ')).join('\n');
  evaluate(`(defparameter *soundness-effects* 0)
    (setf (fdefinition 'soundness-effect) (compile-native
      '(lambda (x) (declare (ignore x)) (incf *soundness-effects*) nil)))
    (dolist (name '(${names.join(' ')})) (setf (symbol-function name) #'soundness-effect))
    (setf (fdefinition 'soundness-recur) (compile-native
      '(lambda (n) (declare (type (integer 0 4096) n) (inline zerop 1- 1+)
                           (optimize (safety 0) (debug 0)))
         (if (zerop n) 0
           (let ((answer (soundness-recur (1- n)))) ${calls} (1+ answer)))))) (values)`);
  assert.equal((await vm.evaluateAsync(`(let ((answer (soundness-recur ${depth})))
    (and (= answer ${depth}) (= *soundness-effects* ${depth * names.length * repetitions})))`,
    {eof: true})).output, 'T\n');
  await vm.mountFile('/soundness-wide-native-recursion.lisp',
    await fs.readFile(new URL('./soundness-wide-native-recursion.lisp', import.meta.url), 'utf8'));
  evaluate('(load "/soundness-wide-native-recursion.lisp") (values)');
  assert.equal((await vm.evaluateAsync('(cl-user::check-wide-native-recursion)',
    {eof: true})).output, 'T\n', 'Wide mutual recursion preserves values across retained frames.');
  // Signaling can also reenter a function while its failing frame is retained.
  evaluate(`(defparameter *soundness-reentry* (compile-native
    '(lambda (fail) (declare (special *soundness-unbound*))
       (if fail *soundness-unbound* (values :kept :kept :kept :kept :kept :kept))))) (values)`);
  check(`(equal (block done
    (handler-bind ((unbound-variable (lambda (condition) (declare (ignore condition))
      (return-from done (multiple-value-list (funcall *soundness-reentry* nil))))))
      (funcall *soundness-reentry* t))) '(:kept :kept :kept :kept :kept :kept))`);
  console.log('Soundness: native recursion preserves stack depth and effects; condition handlers can reenter with multiple values.');

  // Policy metadata is a retained-code capability: delayed definitions keep
  // each default initializer's original context after later proclamations.
  evaluate(`(defun soundness-policy-flags (unit)
  (labels ((source (value)
             (dotimes (fuel 16 value)
               (let ((producer (hir-value-producer value)))
                 (unless (and (%hir-instruction-p producer)
                              (member (hir-instruction-opcode producer) '(:primary :copy)))
                   (return value))
                 (setq value (first (hir-instruction-inputs producer))))))
           (constant (value)
             (let ((producer (hir-value-producer (source value))))
               (when (and (%hir-instruction-p producer)
                          (eq (hir-instruction-opcode producer) :constant))
                 (first (hir-instruction-attributes producer))))))
    (let ((flags nil))
      (dolist (function (hir-unit-functions unit))
        (dolist (block (hir-function-blocks function))
          (dolist (instruction (hir-block-instructions block))
            (when (eq (hir-instruction-opcode instruction) :call)
              (let* ((inputs (hir-instruction-inputs instruction))
                     (reference (hir-value-producer (second inputs))))
                (when (and (%hir-instruction-p reference)
                           (eq (hir-instruction-opcode reference) :function-reference)
                           (eq (first (hir-instruction-attributes reference)) 'consp))
                  (let ((probe (hir-value-producer (source (third inputs)))))
                    (when (and (%hir-instruction-p probe)
                               (eq (hir-instruction-opcode probe) :call))
                      (let ((tag (constant (third (hir-instruction-inputs probe)))))
                        (when (keywordp tag)
                          (let ((policy (hir-function-optimization-policy function)))
                            (push (cons tag (> (logand 3 (ash policy -2))
                                               (logand policy 3))) flags))))))))))))
      flags)))

(defun soundness-policy-probe (tag object) (declare (ignore tag)) object) (values)`);
  const savedSize = Number(evaluate('(values (compiler-primitive 52 nil))').trim());
  const savedDebug = Number(evaluate('(values (compiler-primitive 33 nil))').trim());
  if (!Number.isInteger(savedSize) || savedSize < 0 || savedSize > 63
      || !Number.isInteger(savedDebug) || savedDebug < 0 || savedDebug > 3)
    throw Error('Invalid initial optimization policy');
  try {
    for (const debug of [0, 3]) {
      vm.mountFile('/soundness-policy.lisp', `(in-package :cl-user)
        (declaim (optimize (debug 1) (space 3) (speed 1)))
        (defun soundness-policy-early (&optional (object
            (progn (consp (miricl-compiler::soundness-policy-probe :optional nil)) nil))
            &key ((:sample sample) (consp (miricl-compiler::soundness-policy-probe :key object)) supplied)
            &aux (aux (consp (miricl-compiler::soundness-policy-probe :aux object))))
          (declare (inline consp) (optimize (debug ${debug})))
          (values (consp (miricl-compiler::soundness-policy-probe :early object)) sample supplied aux))
        (declaim (optimize (space 1) (speed 3)))
        (defun soundness-policy-late (object)
          (declare (inline consp) (optimize (debug ${debug})))
          (consp (miricl-compiler::soundness-policy-probe :late object)))
        (declaim (optimize (space 0) (speed 0)))`);
      check(`(let* ((*compile-fasl-initializers* nil)
          (result (multiple-value-list (compile-file "/soundness-policy.lisp"
          :verbose nil :block-compile t))))
        (and (pathnamep (first result)) (null (third result))
          (load "/soundness-policy.wasm")))`);
      check(`(let* ((recipe (compiler-primitive 44 #'cl-user::soundness-policy-early))
          (code (car recipe)) (flags (soundness-policy-flags (hir-code-to-unit code))))
        (and (every (lambda (tag) (let ((entry (assoc tag flags))) (and entry (cdr entry))))
               '(:optional :key :aux :early))
          (let ((entry (assoc :late flags))) (and entry (null (cdr entry))))
          (every (lambda (tag)
            (let* ((copy (copy-hir-code (validate-hir-code code)))
                   (entry (assoc tag (soundness-policy-flags (hir-code-to-unit copy)))))
              (and entry (cdr entry)))) '(:optional :key :aux :early))
          (equal (multiple-value-list (cl-user::soundness-policy-early)) '(nil nil nil nil))
          (equal (multiple-value-list (cl-user::soundness-policy-early '(x))) '(t t nil t))
          (equal (multiple-value-list (cl-user::soundness-policy-early '(x) :sample 99)) '(t 99 t t))
          (cl-user::soundness-policy-late '(x)) (not (cl-user::soundness-policy-late 17))))`);
    }
  } finally {
    evaluate(`(proclaim '(optimize (space ${(savedSize >> 2) & 3}) (speed ${savedSize & 3})
      (compilation-speed ${savedSize >> 4})
      (debug ${savedDebug}))) (values)`);
  }

check(await fs.readFile(new URL('./soundness-evaluation.lisp', import.meta.url), 'utf8'));

// Explicit lambda compilation checks input and can recover without starting
// the optimized compiler on an otherwise loader-equipped runtime.
check(`(let ((*compile-evaluations* t) (*compiler-state* :cold)
             (source (list 'lambda nil 42)))
  (setf (cdddr source) source)
  (and (handler-case (progn (compile nil source) nil)
         (compiler-input-error (condition) (eq (compiler-error-datum condition) source)))
       (eq *compiler-state* :cold)
       (= (funcall (compile nil '(lambda () (declare (optimize (debug 1))) 42))) 42)
       (eq *compiler-state* :cold)))`);

// Ordinary COMPILE must inherit the current global preference even when the
// source function has a live lexical environment and retains no debug source.
check(`(let ((saved-policy (compiler-primitive 52 nil))
    (saved-debug (compiler-primitive 33 nil)))
  (labels ((retained-policy (function)
             (let* ((recipe (compiler-primitive 44 function))
                    (payload (validate-hir-code (car recipe)))
                    (functions (svref payload 1)) (index (cdr recipe)))
               ;; A retained factory may capture a live external cell through
               ;; its argument. Read its validated metadata without requiring
               ;; a closed lexical graph for another native compilation.
               (and (typep index '(unsigned-byte 31)) (< index (length functions))
                    (svref (svref functions index) 13)))))
    (unwind-protect
        (every (lambda (policy)
          (proclaim (list 'optimize (list 'space (first policy))
                                   (list 'speed (second policy)) '(debug 0)))
          (multiple-value-bind (raw captured)
              (eval '(let ((captured (list :captured)))
                       (values (lambda (object effect)
                                 (declare (inline consp) (optimize (debug 0)))
                                 (values captured (consp (funcall effect object))))
                               captured)))
            (and (not (compiled-function-p raw))
              (nth-value 1 (function-lambda-expression raw))
              (let* ((compiled (compile nil raw))
                     (preference (retained-policy compiled))
                     (expected (+ (* 4 (first policy)) (second policy)
                                  (* 16 (ash saved-policy -4))))
                     (effects nil))
                (setf (car captured) :changed)
                (and (= preference expected)
                  (let ((results (multiple-value-list
                          (funcall compiled '(x)
                            (lambda (object) (push :effect effects)
                              (values object :discarded))))))
                    (and (eq (first results) captured)
                      (equal results '((:changed) t))
                      (equal effects '(:effect)))))))))
          '((0 3) (3 1)))
      (proclaim (list 'optimize (list 'space (logand 3 (ash saved-policy -2)))
                               (list 'compilation-speed (ash saved-policy -4))
                               (list 'speed (logand saved-policy 3))
                               (list 'debug saved-debug))))))`);

  vm.mountFile('/soundness.lisp',
    await fs.readFile(new URL('./soundness-fasl-graph.lisp', import.meta.url), 'utf8'));
  check('(pathnamep (compile-file "/soundness.lisp" :verbose nil))');
  const bytes = await vm.readFile('/soundness.wasm');
  assert.ok(WebAssembly.validate(bytes), 'Current FASLs are valid Wasm containers.');
  const graphCheck = `(and (load "/soundness.wasm")
    (let ((graph cl-user::*soundness-graph*))
      (and (string= (first graph) "λ𝄞") (eq (second graph) (third graph))
        (eq graph (cdddr graph))))
    (let ((graph cl-user::*soundness-functions*))
      (and (eq (svref graph 0) (svref graph 1))
           (= (funcall (svref graph 0) 3) 46)
           (= (funcall (svref graph 2) 2) 42)
           (= (funcall (svref graph 0) 0) 42)
           (eq (svref graph 3) (funcall (svref graph 4) :arguments)))))`;
  // COMPILE-FILE chooses the representation. Repeated loads must run
  // each recipe afresh without calling back into the compiler.
  check(`(let ((*compiler-state* :failed) (*compile-fasl-initializers* nil))
    (and ${graphCheck}
         (every (lambda (fn) (plusp (or (compiler-primitive 26 fn) 0)))
                (list #'cl-user::soundness-reader (cl-user::soundness-reader)))))`);
  check(`(let ((cl-user::*soundness-load-input* 14) (*compiler-state* :failed)) ${graphCheck})`);
  // Rebundling an already native file must retain the recipe even when
  // its result in the build environment is an immediate value.
  check(`(let ((cl-user::*soundness-load-input* 7))
    (pathnamep (compile-native-bundle "/soundness.wasm" "/soundness.wasm" :load t)))`);
  check(`(let ((*compiler-state* :failed)) ${graphCheck})`);
  check(`(let ((*compile-fasl-initializers* nil))
    (pathnamep (compile-file "/soundness.lisp" :verbose nil)))`);
  check(`(let ((*compiler-state* :failed))
    (and ${graphCheck} (null (compiler-primitive 26 #'cl-user::soundness-reader))))`);
  vm.mountFile('/soundness-instances.lisp',
    await fs.readFile(new URL('./soundness-fasl-instances.lisp', import.meta.url), 'utf8'));
  check('(load (compile-file "/soundness-instances.lisp" :verbose nil))');
  // The image loader feeds current binary record descriptions directly from
  // a byte-valued string; decoding must preserve records and the input string.
  check(`(let* ((text (map 'string #'code-char
                         (loop for code below 256 collect code)))
      (records (vector '(0) (list 3 text) '(5 1 0 0) '(5 1 2 0)
                       '(4 "KEYWORD" "COMMON-LISP" 0) '(11 0 0 (-1 1))
                       '(6 (1) 0 (1))))
      (octets (compiler-primitive 15 records 0))
      (packed (map 'string #'code-char octets))
      (saved (copy-seq packed)) (size (length packed)))
    (labels ((decode (source start end) (compiler-primitive 16 source start end))
             (reject (source start end)
               (and (handler-case (progn (decode source start end) nil)
                      (error (condition) (not (null (princ-to-string condition)))))
                    (equalp (decode packed 0 size) records))))
      (and (equalp (decode packed 0 size) records)
        ;; General strings use their actual view, including displacement.
        (equalp (decode (make-array size :element-type 'character
                         :displaced-to (concatenate 'string "pad" packed)
                         :displaced-index-offset 3) 0 size) records)
        (equalp (decode (concatenate 'string (string (code-char 256)) packed
                                    (string (code-char 256))) 1 (1+ size)) records)
        (reject packed 0 (1- size)) (reject packed -1 size)
        (reject packed 1 0) (reject packed 0 (1+ size))
        (reject "" 0 0) (reject packed size size)
        (reject (make-array 0 :element-type 'character :displaced-to packed) 0 0)
        ;; A nonbyte in an otherwise valid byte-string payload must not be
        ;; copied through as a wider character by the binary decoder.
        (let ((raw (map 'string #'code-char
                        (compiler-primitive 15 (string (code-char 255))))))
          (setf (char raw (1- (length raw))) (code-char 256))
          (reject raw 0 (length raw)))
        (equal packed saved) (= (length packed) size))))`);
  recover();
  evaluate(await fs.readFile(new URL('./soundness-fasl-vectors.lisp', import.meta.url), 'utf8'));
  check('(check-fasl-vector-records "/vector-records.bin")');
  recover();
  for (const invalid of [
    "(vector '(5 0 9 0))", "(vector '(12 0 0 0 7 0))",
    "(vector '(12 1 9 0 -1 0))", "(let ((record (list 0))) (setf (cdr record) record) (vector record))",
  ]) {
    check(`(and (handler-case (progn (validate-fasl-graph '(0) ${invalid}) nil)
                  (program-error (condition) (not (null (princ-to-string condition)))))
                (= (+ 20 22) 42))`);
  }
  check(`(let ((shell (compiler-primitive 50 0 (vector 0 0) nil)))
    (and (handler-case (progn (funcall shell) nil) (program-error () t))
         (handler-case (progn (compiler-primitive 50 1 shell (vector 0 (vector) 0 (vector) nil)) nil)
           (program-error (condition) (not (null (princ-to-string condition)))))
         (= (+ 20 22) 42)))`);
  // Derive Wasm section offsets from the produced file; no fixed section
  // inventory, object count, or encoded-size expectation is needed.
  let cursor = 8, payloadStart, payloadEnd;
  const readULEB = () => {
    let value = 0, shift = 0, octet;
    do {octet = bytes[cursor++]; value += (octet & 127) * 2 ** shift; shift += 7;} while (octet & 128);
    return value;
  };
  while (cursor < bytes.length) {
    const kind = bytes[cursor++], length = readULEB(), end = cursor + length;
    if (kind === 0) {
      const nameLength = readULEB();
      const name = new TextDecoder().decode(bytes.subarray(cursor, cursor + nameLength));
      cursor += nameLength;
      if (name === 'miricl.fasl') {payloadStart = cursor; payloadEnd = end; break;}
    }
    cursor = end;
  }
  assert.ok(payloadStart !== undefined, 'The compiled file contains its current FASL payload.');
  const corruptions = [
    ['magic', copy => {copy[payloadStart] ^= 255;}],
    ['missing required grammar feature', copy => {copy[payloadStart + 4] ^= 64;}],
    ['unknown grammar feature', copy => {copy[payloadStart + 4] |= 128;}],
    ['record block width', copy => {copy[payloadStart + 16] ^= 1;}],
    ['directory offset', copy => {
      // The current FASL header is five u32s, then four-u32 directory entries:
      // kind, key, payload-relative offset and size. Corrupt the first offset.
      const headerBytes = 5 * Uint32Array.BYTES_PER_ELEMENT;
      const offsetField = 2 * Uint32Array.BYTES_PER_ELEMENT;
      new DataView(copy.buffer, copy.byteOffset + payloadStart)
        .setUint32(headerBytes + offsetField, 0xffffffff, true);
    }],
    ['truncation', copy => copy.subarray(0, payloadEnd - 1)],
  ];
  for (const [name, mutate] of corruptions) {
    const copy = bytes.slice(), broken = mutate(copy) ?? copy;
    vm.mountFile('/soundness-bad.wasm', broken);
    const output = evaluate(`(handler-case (progn (load "/soundness-bad.wasm") :unexpected-acceptance)
      (error (condition) (princ-to-string condition)))`);
    assert.doesNotMatch(output, /:UNEXPECTED-ACCEPTANCE/, name);
    assert.ok(output.trim().length > 2, `${name}: Lisp condition has a diagnostic.`);
    check(graphCheck);
    recover();
  }
  console.log('Soundness: current FASLs preserve shared/cyclic literals and reject corruption without poisoning later loads.');
  // The optional declaration service shares real lexical contours with the
  // evaluator/compiler; opaque data and explicit NIL must survive both paths.
  evaluate(await fs.readFile(new URL('../compatibility/environments/environments.lisp', import.meta.url), 'utf8'));
  evaluate(`(in-package :miricl-compiler)
    (miricl-environment:define-declaration soundness-free (specifier environment)
      (if (eq (second specifier) :invalid)
          (values :declare :invalid-shell)
          (values :declare (cons 'soundness-free-key (second specifier)))))
    (defmacro soundness-free-value (&environment environment)
      (list 'quote (miricl-environment:declaration-information 'soundness-free-key environment)))
    (proclaim '(soundness-free :global)) (values)`);
  // A file lambda can retain its optional parameters through preparation.
  // Only its documentation may precede the declarations seen by the service.
  await vm.mountFile('/soundness-declaration-bodies.lisp',
    await fs.readFile(new URL('./soundness-declaration-bodies.lisp', import.meta.url), 'utf8'));
  reject(`(compile-native '(lambda () "Doc" "Form" (declare (soundness-free :invalid)) nil))`,
    /declaration after an executable string/);
  reject(`(compile-native '(lambda () (locally "Form" (declare (soundness-free :invalid)) nil)))`,
    /declaration after an executable string/);
  check(`(and (load (compile-file "/soundness-declaration-bodies.lisp" :verbose nil :block-compile nil))
              (eq :local (soundness-documented 'x))
              (equal '(:inner 42) (soundness-documented-local 42))
              (equal "Result" (soundness-string-result))
              (eq :global (miricl-environment:declaration-information 'soundness-free-key)))`);
  check(`(let* ((source '(lambda ()
                  (locally (declare (soundness-free :outer))
                    (list (soundness-free-value)
                      (locally (declare (soundness-free nil)) (soundness-free-value))
                      (soundness-free-value)
                      (let ((soundness-opaque :runtime-value))
                        (declare (ignorable soundness-opaque) (soundness-free soundness-opaque))
                        (soundness-free-value))))))
                (expected '(:outer nil :outer soundness-opaque)))
      (and (equal (funcall (eval source)) expected)
           (equal (funcall (compile-native source)) expected)
           (eq :global (miricl-environment:declaration-information 'soundness-free-key))))`);
  check(`(let* ((payload (list :opaque))
                 (base (miricl-environment:augment-environment nil :declare '((soundness-free :base))))
                 (inner (miricl-environment:augment-environment base :declare '((soundness-free nil)))))
      (setf (cdr payload) payload)
      (and (= 1 (length (multiple-value-list (miricl-environment:augment-environment base))))
           (eq :base (miricl-environment:declaration-information 'soundness-free-key base))
           (null (miricl-environment:declaration-information 'soundness-free-key inner))
           (eq payload (miricl-environment:declaration-information 'soundness-free-key
             (miricl-environment:augment-environment nil :declare (list (list 'soundness-free payload)))))
           (handler-case (progn (proclaim '(soundness-free :invalid)) nil)
             (error (condition) (plusp (length (princ-to-string condition)))))
           (handler-case (progn (miricl-environment:declaration-information 'soundness-free-key '(invalid)) nil)
             (type-error () t))
           (eq :global (miricl-environment:declaration-information 'soundness-free-key))
           (= 4 (funcall (compile-native '(lambda (x) (declare ((integer 0 10) x)) (+ x 1))) 3))))`);
  recover();
  console.log('Soundness: optional free declarations preserve lexical NIL and opaque data, with checked rejection and recovery.');
  // Gray extensions must reach ordinary CL entry points and checked callback
  // boundaries. Native string streams retain their canonical generic methods.
  evaluate(await fs.readFile(new URL('../compatibility/gray-streams/miricl-gray.lisp', import.meta.url), 'utf8'));
  evaluate(`(in-package :miricl-compiler)
    (defclass soundness-gray (miricl-gray:fundamental-input-stream miricl-gray:fundamental-output-stream)
      ((input :initform "" :initarg :input :reader soundness-gray-input)
       (position :initform 0 :accessor soundness-gray-position)
       (output :initform nil :accessor soundness-gray-output)
       (bad :initform nil :initarg :bad :reader soundness-gray-bad)
       (closed :initform nil :accessor soundness-gray-closed)))
    (defmethod miricl-gray:stream-read-char ((stream soundness-gray))
      (if (eq (soundness-gray-bad stream) :character) 42
          (let ((position (soundness-gray-position stream)))
            (if (= position (length (soundness-gray-input stream))) :eof
                (prog1 (char (soundness-gray-input stream) position)
                  (incf (soundness-gray-position stream)))))))
    (defmethod miricl-gray:stream-unread-char ((stream soundness-gray) character)
      (declare (ignore character)) (decf (soundness-gray-position stream)) nil)
    (defmethod miricl-gray:stream-write-char ((stream soundness-gray) character)
      (push character (soundness-gray-output stream)) :ignored)
    (defmethod miricl-gray:stream-line-column ((stream soundness-gray))
      (if (eq (soundness-gray-bad stream) :column) -1
          (loop for character in (soundness-gray-output stream)
                until (char= character #\\Newline) count 1)))
    (defmethod close ((stream soundness-gray) &key abort)
      (declare (ignore abort)) (setf (soundness-gray-closed stream) t) t)
    (defclass soundness-gray-index (soundness-gray) ())
    (defmethod miricl-gray:stream-read-sequence
        ((stream soundness-gray-index) sequence start end &key)
      (declare (ignore sequence start)) (1+ end))
    (defclass soundness-gray-byte (miricl-gray:fundamental-binary-input-stream
                                  miricl-gray:fundamental-binary-output-stream) ())
    (defmethod stream-element-type ((stream soundness-gray-byte)) '(unsigned-byte 4))
    (defmethod miricl-gray:stream-read-byte ((stream soundness-gray-byte)) 42)
    (defmethod miricl-gray:stream-write-byte ((stream soundness-gray-byte) byte)
      (error "Invalid bytes must be rejected before this callback."))
    (defmethod open-stream-p ((stream soundness-gray))
      (unless (soundness-gray-closed stream) (values :open :secondary)))
    (defclass soundness-gray-printable () ())
    (defmethod print-object ((object soundness-gray-printable) stream)
      (write-string "PRINTED" stream) object)
    (defvar *soundness-gray-native-query* nil)
    (defmethod stream-element-type :around ((stream string-stream))
      (when *soundness-gray-native-query* (incf *soundness-gray-native-query*))
      (call-next-method)) (values)`);
  check(`(let* ((stream (make-instance 'soundness-gray :input "#| comment |# (1 2)Q"))
                 (marker (list :eof)))
      (and (streamp stream) (typep stream 'stream)
           (equal (read stream) '(1 2)) (char= #\\Q (read-char stream))
           (null (unread-char #\\Q stream)) (char= #\\Q (read-char stream))
           (eq marker (read-char stream nil marker))
           (null (format stream (lambda (destination &rest arguments)
              (declare (ignore arguments)) (assert (eq destination stream))
              (write-char #\\A destination) (format destination "~D" 42))))
           (string= "A42" (coerce (reverse (soundness-gray-output stream)) 'string))
           (close stream) (soundness-gray-closed stream) (not (open-stream-p stream))
           (handler-case (progn (write-char #\\X stream) nil) (stream-error () t))))`);
  check(`(let ((caller (compile-native '(lambda (stream) (stream-element-type stream))))
               (stream (make-string-output-stream)))
      (let ((*soundness-gray-native-query* 0))
        (and (eq 'character (funcall caller stream)) (plusp *soundness-gray-native-query*))))`);
  check(`(and
      (handler-case (progn (read-char (make-instance 'soundness-gray :bad :character)) nil)
        (type-error (condition) (eql 42 (type-error-datum condition))))
      (handler-case (progn (fresh-line (make-instance 'soundness-gray :bad :column)) nil)
        (type-error (condition) (eql -1 (type-error-datum condition))))
      (handler-case (progn (read-byte (make-instance 'soundness-gray-byte)) nil)
        (type-error (condition) (eql 42 (type-error-datum condition))))
      (handler-case (progn (write-sequence #(:eof) (make-instance 'soundness-gray-byte)) nil)
        (type-error (condition) (eq :eof (type-error-datum condition))))
      (handler-case (progn (read-sequence (make-string 1) (make-instance 'soundness-gray-index)) nil)
        (type-error (condition) (= 2 (type-error-datum condition))))
      (char= #\\R (read-char (make-instance 'soundness-gray :input "R"))))`);
  recover();
  check(`(let* ((stream (make-instance 'soundness-gray))
                 (caller (compile-native '(lambda (stream) (open-stream-p stream))))
                 (expected '(:open :secondary)))
      (and (equal expected (multiple-value-list (open-stream-p stream)))
           (equal expected (multiple-value-list (funcall (fdefinition 'open-stream-p) stream)))
           (equal expected (multiple-value-list (funcall caller stream)))))`);
  check(`(let ((*print-circle* t) (object (make-instance 'soundness-gray-printable))
                (condition (make-condition 'simple-error :format-control "condition ~D"
                                           :format-arguments '(7))))
      (and (every (lambda (control)
                    (let ((stream (make-string-output-stream)))
                      (format stream control object)
                      (string= "pre PRINTED post" (get-output-stream-string stream))))
                  '("pre ~A post" "pre ~S post" "pre ~W post"))
           (let ((stream (make-string-output-stream)))
             (format stream "pre ~A post" condition)
             (string= "pre condition 7 post" (get-output-stream-string stream)))
           (let ((stream (make-instance 'soundness-gray)))
             (format stream "pre ~A post" object)
             (string= "pre PRINTED post"
                      (coerce (reverse (soundness-gray-output stream)) 'string)))
           (let ((stream (make-string-output-stream)) (width 12))
             (format stream "pre ~vA post" width object)
             (string= (concatenate 'string "pre PRINTED"
                         (make-string (- width (length "PRINTED")) :initial-element #\\Space) " post")
                      (get-output-stream-string stream)))))`);
  console.log('Soundness: ordinary Gray I/O preserves generic dispatch and rejects malformed callback results.');
} finally {vm.close();}
