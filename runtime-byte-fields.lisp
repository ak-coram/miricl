;;;; Byte-field adapters to ordinary CL extraction and replacement workers.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $check-byte-count-layout
    (($value :nullable-object) ($poll i32)) ()
  #@(call $validate-bit-integer-layout (local.get $value))
  #@(if (i32.ne (call $tag (local.get $value)) (i32.const 1))
    (then
      (call $list-type-error (local.get $value) (i32.const ,(runtime-symbol-id 'unsigned-byte)))
      (return)))
  #@(if (if (result i32) (local.get $poll)
        (then
          ;; Preserve the existing linked MINUSP invocation and its poll on
          ;; the bytespec's first, ordered validation.
          (i32.eqz (ref.is_null (any.convert_extern (call $native-call1
            (extern.convert_any (call $kernel-function-reference (call $symbol
              (i32.const ,(runtime-symbol-id 'minusp)))))
            (extern.convert_any (local.get $value)))))))
        (else (i32.lt_s (call $value-n (local.get $value)) (i32.const 0))))
    (then (call $list-type-error (local.get $value) (i32.const ,(runtime-symbol-id 'unsigned-byte))))))

(define-runtime-function $byte-spec-component
    (($spec :nullable-object) ($position-p :nullable-object)) (:nullable-object)
  (:locals ($size :nullable-object) ($position :nullable-object))
  ;; CAR/CDR already diagnose ordinary non-list Lisp values. Their tag read
  ;; requires an object or immediate before either access.
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $spec))) :malformed-form)
  #@(if (ref.test (ref $fixnum) (local.get $spec))
    (then (call $validate-bit-integer-layout (local.get $spec))))
  #@(local.set $size (call $car (local.get $spec)))
  #@(local.set $position (call $cdr (local.get $spec)))
  #@(call $check-byte-count-layout (local.get $size) (i32.const 1))
  #@(call $check-byte-count-layout (local.get $position) (i32.const 1))
  #@(select (result (ref null eq)) (local.get $position) (local.get $size)
    (i32.eqz (ref.is_null (local.get $position-p)))))

(define-runtime-function $byte-component (($spec :nullable-object) ($position i32)) (:nullable-object)
  #@(call $byte-spec-component (local.get $spec) (call $bool (local.get $position))))

(defun $extract-integer-field-cl ()
  (runtime-function-definition '$extract-integer-field-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$extract-integer-field-cl 'miricl-runtime:extract-integer-field))))

(define-runtime-function $try-word-integer-field
    (($x :nullable-object) ($size :nullable-object) ($position :nullable-object)
     ($aligned i32) ($framed i32)) (i64 i32)
  (:locals ($bits i64) ($width i64) ($shift i64) ($object (ref $obj))
           ($digits (ref $digits)) ($length i32) ($sign i32) ($limb i32) ($index i32)
           ($signed i32) ($exact i32))
  ;; Return kind zero on a miss, one for an unsigned result, or two when
  ;; X already represents the result. Inspect the complete count before
  ;; converting it to a shift. Wasm reduces shift counts modulo 64.
  #@(block $miss
    ,(wat-decode-scalar-integer '$size '$width '$miss)
    (br_if $miss (i64.gt_u (local.get $width) (i64.const 64)))
    ,(wat-decode-scalar-integer '$position '$shift '$miss)
    (br_if $miss (i64.lt_s (local.get $shift) (i64.const 0)))
    (block $decoded
      (block $magnitude
        ,(wat-decode-scalar-integer '$x '$bits '$magnitude)
        (local.set $signed (i32.const 1))
        (local.set $exact (i64.ge_s (local.get $bits) (i64.const 0)))
        (br $decoded))
      (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $x))))
      (local.set $object (ref.cast (ref $obj) (local.get $x)))
      (br_if $miss (ref.test (ref $fixnum) (local.get $object)))
      (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $object)) (i32.const 63)) (i32.const 1)))
      (local.set $sign (struct.get $obj $n (local.get $object)))
      (br_if $miss (i32.and (i32.ne (local.get $sign) (i32.const 1))
                           (i32.ne (local.get $sign) (i32.const -1))))
      (local.set $digits (br_on_null $miss (struct.get $obj $digits (local.get $object))))
      (local.set $length (array.len (local.get $digits)))
      (br_if $miss (i32.lt_u (local.get $length) (i32.const 5)))
      (if (i32.gt_u (local.get $length) (i32.const 6))
        (then
          ;; Preserve bounded work before creating the application frame.
          ;; The shared validator checks the interior limbs above the word.
          (br_if $miss (i32.eqz (local.get $framed)))
          (call $validate-bit-integer-layout (local.get $x))))
      (local.set $limb (array.get $digits (local.get $digits) (i32.sub (local.get $length) (i32.const 1))))
      (br_if $miss (i32.ge_u (i32.sub (local.get $limb) (i32.const 1)) (i32.const 32767)))
      (local.set $exact (i32.and (i32.eq (local.get $sign) (i32.const 1))
        (i32.and (i32.eq (local.get $length) (i32.const 5)) (i32.lt_u (local.get $limb) (i32.const 16)))))
      ;; Other magnitudes only supply their low word. Use it when the whole
      ;; field fits. Negation below is modulo 2^64, including a zero low word.
      (br_if $miss (i32.and (i32.eqz (local.get $exact))
        (i64.gt_u (local.get $shift) (i64.sub (i64.const 64) (local.get $width)))))
      (local.set $index (i32.const 5))
      (local.set $bits (i64.const 0))
      (loop $low-limbs
        (local.set $index (i32.sub (local.get $index) (i32.const 1)))
        (local.set $limb (array.get $digits (local.get $digits) (local.get $index)))
        (br_if $miss (i32.ge_u (local.get $limb) (i32.const 32768)))
        (local.set $bits (i64.or (i64.shl (local.get $bits) (i64.const 15)) (i64.extend_i32_u (local.get $limb))))
        (br_if $low-limbs (local.get $index)))
      (if (i32.lt_s (local.get $sign) (i32.const 0))
        (then (local.set $bits (i64.sub (i64.const 0) (local.get $bits))))))
    (if (i32.and (i64.eq (local.get $width) (i64.const 64)) (i64.eqz (local.get $shift)))
      (then (return (local.get $bits) (i32.add (i32.const 1) (local.get $exact)))))
    (local.set $bits
      (if (result i64) (i64.ge_u (local.get $shift) (i64.const 64))
        (then (select (i64.shr_s (local.get $bits) (i64.const 63)) (i64.const 0) (local.get $signed)))
        (else (if (result i64) (local.get $signed)
          (then (i64.shr_s (local.get $bits) (local.get $shift)))
          (else (i64.shr_u (local.get $bits) (local.get $shift)))))))
    (if (i64.lt_u (local.get $width) (i64.const 64))
      (then (local.set $bits (i64.and (local.get $bits)
        (i64.sub (i64.shl (i64.const 1) (local.get $width)) (i64.const 1))))))
    (if (i32.and (local.get $aligned) (i64.ne (local.get $bits) (i64.const 0)))
      (then
        (br_if $miss (i64.gt_u (local.get $shift) (i64.clz (local.get $bits))))
        (local.set $bits (i64.shl (local.get $bits) (local.get $shift)))))
    (return (local.get $bits) (i32.const 1)))
  #@(i64.const 0)
  #@(i32.const 0))

(define-runtime-function $word-integer-field-value
    (($x :nullable-object) ($bits i64) ($kind i32) ($predicate i32)) (:nullable-object)
  #@(if (local.get $predicate)
    (then (return (call $bool (i64.ne (local.get $bits) (i64.const 0))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2)) (then (return (local.get $x))))
  #@(return_call $uint64 (local.get $bits)))

(define-runtime-function $ldb-native
    (($x :nullable-object) ($size :nullable-object) ($position :nullable-object) ($predicate i32)) (:nullable-object)
  ;; A foreign canonical object can hold conflicting tags or private GC
  ;; values. Check the storage before the CL worker reads tags or digits.
  #@(call $validate-bit-integer-layout (local.get $x))
  #@(call $validate-bit-integer-layout (local.get $size))
  #@(call $validate-bit-integer-layout (local.get $position))
  ;; The CL boundary validates VALUE, SIZE and POSITION in that order; counts
  ;; remain arbitrary precision until exact support bounds establish a result.
  #@(call $extract-integer-field-cl (local.get $x) (local.get $size)
    (local.get $position) (call $bool (local.get $predicate))))

(defun $deposit-native-cl ()
  (runtime-function-definition '$deposit-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$deposit-native-cl 'miricl-runtime:deposit-integer-field))))

(define-runtime-function $try-deposit-scalar
    (($new :nullable-object) ($spec :nullable-object) ($x :nullable-object) ($aligned i32)) (:nullable-object)
  (:locals ($value i64) ($replacement i64) ($size i64) ($position i64) ($delta i64)
           ($bytespec (ref $cons)) ($component :nullable-object))
  #@(block $fallback
    ;; This probe neither polls nor signals. NIL means that the caller still
    ;; owns the original operands, validation order and application frame.
    ,(wat-decode-scalar-integer '$x '$value '$fallback)
    ,(wat-decode-scalar-integer '$new '$replacement '$fallback)
    (br_if $fallback (i32.eqz (ref.test (ref $cons) (local.get $spec))))
    (local.set $bytespec (ref.cast (ref $cons) (local.get $spec)))
    (local.set $component (struct.get $cons $car (local.get $bytespec)))
    ,(wat-decode-scalar-integer '$component '$size '$fallback)
    (br_if $fallback (i64.gt_u (local.get $size) (i64.const 63)))
    (local.set $component (struct.get $cons $cdr (local.get $bytespec)))
    ,(wat-decode-scalar-integer '$component '$position '$fallback)
    (if (i64.eqz (local.get $size))
      (then
        (br_if $fallback (i64.lt_s (local.get $position) (i64.const 0)))
        (return (local.get $x))))
    ;; An unsigned bound rejects negative positions and ensures that all
    ;; changed bits lie below bit 63, preserving VALUE's infinite sign bits.
    (br_if $fallback (i64.gt_u (local.get $position)
      (i64.sub (i64.const 63) (local.get $size))))
    (if (i32.eqz (local.get $aligned))
      (then (local.set $replacement (i64.shl (local.get $replacement) (local.get $position)))))
    (local.set $delta (i64.and (i64.xor (local.get $value) (local.get $replacement))
      (i64.shl (i64.sub (i64.shl (i64.const 1) (local.get $size)) (i64.const 1))
        (local.get $position))))
    (if (i64.eqz (local.get $delta)) (then (return (local.get $x))))
    (return_call $int64 (i64.xor (local.get $value) (local.get $delta))))
  #@(ref.null eq))

(define-runtime-function $deposit-native
    (($new :nullable-object) ($spec :nullable-object) ($x :nullable-object) ($aligned i32)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $try-deposit-scalar
    (local.get $new) (local.get $spec) (local.get $x) (local.get $aligned)))
  #@(if (i32.eqz (ref.is_null (local.get $result))) (then (return (local.get $result))))
  #@(local.set $x (call $require-bit-integer (local.get $x)))
  #@(local.set $new (call $require-bit-integer (local.get $new)))
  #@(drop (call $byte-component (local.get $spec) (i32.const 1)))
  ;; The first validator can poll after capturing both slots. Check what the
  ;; CL kernel will actually read next. Its slot reads precede any Lisp call.
  #@(call $check-byte-count-layout (call $car (local.get $spec)) (i32.const 0))
  #@(call $check-byte-count-layout (call $cdr (local.get $spec)) (i32.const 0))
  #@(call $deposit-native-cl (local.get $new) (local.get $spec) (local.get $x) (call $bool (local.get $aligned))))

(define-runtime-section byte-fields-runtime-wat ()
  ($check-byte-count-layout) ($byte-spec-component) ($byte-component) ($extract-integer-field-cl)
  ($try-word-integer-field) ($word-integer-field-value)
  ($ldb-native) ($deposit-native-cl) ($try-deposit-scalar) ($deposit-native))
