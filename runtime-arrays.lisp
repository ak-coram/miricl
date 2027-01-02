;;;; Array storage, shape, and views; simple strings/vectors keep their fast paths.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $arrayp-native (($x :nullable-object)) (i32)
  #@(i32.or (i32.eq (call $tag (local.get $x)) (i32.const 10))
    (i32.le_u (i32.sub (call $tag (local.get $x)) (i32.const 34)) (i32.const 2))))

(define-runtime-function $array-shape (($x :nullable-object)) (:digits)
  #@(struct.get $array $shape (ref.cast (ref $array) (local.get $x))))

(define-runtime-function $array-rank-value (($x :nullable-object)) (i32)
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (i32.const 1))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (return (array.len (call $array-shape (local.get $x))))))
  #@(if (call $arrayp-native (local.get $x)) (then (return (i32.const 1))))
  #@(call $list-type-error (local.get $x) (i32.const ,(runtime-symbol-id 'array)))
  #@(i32.const 0))

(define-runtime-function $vectorp-native (($x :nullable-object)) (i32)
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (i32.const 1))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (return (i32.eq (array.len (call $array-shape (local.get $x))) (i32.const 1)))))
  #@(call $arrayp-native (local.get $x)))

(define-runtime-function $array-flags-kind (($flags i32)) (i32)
  #@(i32.or (i32.and (local.get $flags) (i32.const 3))
    (i32.and (i32.shr_u (local.get $flags) (i32.const 2)) (i32.const -4))))

(define-runtime-function $array-kind-flags (($kind i32)) (i32)
  (wat-fail-when #@(i32.gt_u (local.get $kind) (i32.const 38)) :malformed-type)
  #@(i32.or (i32.and (local.get $kind) (i32.const 3))
    (i32.shl (i32.and (local.get $kind) (i32.const -4)) (i32.const 2))))

(define-runtime-function $array-kind (($x :nullable-object)) (i32)
  (:locals ($kind i32))
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (call $packed-kind (local.get $x)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (local.set $kind (call $array-flags-kind (call $value-n (local.get $x))))
      ,(wat-fail-when #@(i32.gt_u (local.get $kind) (i32.const 38)) :malformed-form)
      (return (local.get $kind))))
  #@(i32.const 0))

(define-runtime-function $array-simple-p (($x :nullable-object)) (i32)
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (i32.const 1))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (return (i32.and (i32.eqz (i32.and (call $value-n (local.get $x)) (i32.const 12)))
      (i32.lt_s (struct.get $array $fill (ref.cast (ref $array) (local.get $x))) (i32.const 0))))))
  #@(call $arrayp-native (local.get $x)))

(define-runtime-function $stringp-native (($x :nullable-object)) (i32)
  #@(i32.and (call $vectorp-native (local.get $x))
    (i32.or (i32.eq (call $array-kind (local.get $x)) (i32.const 1))
      (i32.eq (call $array-kind (local.get $x)) (i32.const 3)))))

(defun $upgraded-array-kind-cl ()
  (runtime-function-definition '$upgraded-array-kind-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$upgraded-array-kind-cl 'miricl-runtime:upgraded-array-kind-value
      :fixed-callbacks '((2 %%array-upgrade-metadata))))))

(define-runtime-function $array-upgrade-metadata-function () (:nullable-object)
  #@(if (ref.is_null (global.get $array-upgrade-metadata-function))
    (then (global.set $array-upgrade-metadata-function
      (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%array-upgrade-metadata)))
        (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(global.get $array-upgrade-metadata-function))

(define-runtime-function $array-upgrade-metadata-primitive (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($tail :nullable-object))
  #@(local.set $tail (local.get $args))
  (wat-fail-when #@(i32.ne (call $tag (local.get $tail)) (i32.const 7)) :wrong-arity)
  #@(local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $tail)) (i32.const 7)) :wrong-arity)
  #@(local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $tail)) (i32.const 7)) :wrong-arity)
  #@(local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
  (wat-fail-when #@(i32.eqz (ref.is_null (local.get $tail))) :wrong-arity)
  #@(call $array-upgrade-metadata-value (call $car (local.get $args))
    (call $car (call $cdr (local.get $args))) (call $car (call $cdr (call $cdr (local.get $args))))))

;; The endpoint objects are private, but this callback also has a public APPLY
;; boundary. Check their representation before the existing SAFETY 0 CL worker.
(define-runtime-function $array-upgrade-endpoint-check (($value :nullable-object)) ()
  (:locals ($parts (ref $vector)) ($sign :nullable-object) ($exponent :nullable-object) ($ones :nullable-object))
  #@(if (i32.eq (call $tag (local.get $value)) (i32.const 1)) (then (return)))
  (wat-fail-when #@(i32.ne (call $tag (local.get $value)) (i32.const 34)) :malformed-type)
  #@(local.set $parts (call $vector-data (local.get $value)))
  (wat-fail-when #@(i32.ne (call $vector-length (local.get $parts)) (i32.const 3)) :malformed-type)
  #@(local.set $sign (array.get $vector (local.get $parts) (i32.const 0)))
  #@(local.set $exponent (array.get $vector (local.get $parts) (i32.const 1)))
  #@(local.set $ones (array.get $vector (local.get $parts) (i32.const 2)))
  (wat-fail-when #@(i32.eqz (call $scalar-integer-p (local.get $sign))) :malformed-type)
  (wat-fail-when #@(i32.and
    (i64.ne (call $scalar-integer-value (local.get $sign)) (i64.const -1))
    (i64.ne (call $scalar-integer-value (local.get $sign)) (i64.const 1))) :malformed-type)
  (wat-fail-when #@(i32.ne (call $tag (local.get $exponent)) (i32.const 1)) :malformed-type)
  (wat-fail-when #@(i32.le_s (call $value-n (local.get $exponent)) (i32.const 0)) :malformed-type)
  (wat-fail-when #@(i32.and (i32.eqz (ref.is_null (local.get $ones)))
    (i32.eqz (ref.eq (local.get $ones) (call $symbol (i32.const 1))))) :malformed-type))

;; Existing target services only: expansion, integer descriptors, comparison,
;; finite-list checks and diagnostic signaling. Specialization decisions are CL.
(define-runtime-function $array-upgrade-metadata-value
    (($selector :nullable-object) ($value :nullable-object) ($argument :nullable-object)) (:nullable-object)
  (:locals ($code i64))
  (wat-fail-when #@(i32.eqz (call $scalar-integer-p (local.get $selector))) :malformed-type)
  #@(local.set $code (call $scalar-integer-value (local.get $selector)))
  (wat-fail-when #@(i64.gt_u (local.get $code) (i64.const 6)) :malformed-type)
  #@(call $clear-values)
  #@(if (i64.eqz (local.get $code))
    (then (call $check-type-control-structure (local.get $value))
      (local.set $value (call $expand-derived-type (local.get $value) (local.get $argument)))
      (call $check-type-control-structure (local.get $value))
      (return (local.get $value))))
  #@(if (i64.eq (local.get $code) (i64.const 1))
    (then (return_call $integer-query (local.get $value) (ref.null eq) (i32.const 0) (i32.const 0) (local.get $argument))))
  #@(if (i64.eq (local.get $code) (i64.const 2))
    (then (call $array-upgrade-endpoint-check (local.get $value))
      (call $array-upgrade-endpoint-check (local.get $argument))
      (return (call $int (call $integer-endpoint-compare (ref.as_non_null (local.get $value)) (ref.as_non_null (local.get $argument)))))))
  #@(if (i64.eq (local.get $code) (i64.const 5))
    (then (return_call $array-type-metadata-value (call $int (i32.const 2))
      (local.get $value) (local.get $argument))))
  #@(if (i64.eq (local.get $code) (i64.const 6))
    (then
      ;; The numeric type service validates the interval before selection.
      (if (i64.eq (call $scalar-integer-value (call $real-type-worker
           (local.get $value) (ref.null eq) (i32.const 2))) (i64.const 1))
        (then (return (call $int (i32.const 3)))))
      (return (call $int (select (i32.const 7) (i32.const 5)
        (i32.or (i32.eq (call $id (local.get $argument)) (i32.const ,(runtime-symbol-id 'single-float)))
                (i32.eq (call $id (local.get $argument)) (i32.const ,(runtime-symbol-id 'short-float)))))))))
  #@(return_call $array-type-metadata-value (local.get $selector) (local.get $value) (local.get $argument)))

(define-runtime-function $upgraded-array-kind-environment (($type :nullable-object) ($env :nullable-object)) (i32)
  (:locals ($saved :nullable-object) ($count i32) ($result :nullable-object))
  #@(local.set $saved (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (call $check-type-control-structure (local.get $type))
    (local.set $result (call $upgraded-array-kind-cl (local.get $type) (local.get $env)
      (call $array-upgrade-metadata-function)))
    (global.set $extra-values (local.get $saved)) (global.set $value-count (local.get $count))
    (return (i32.wrap_i64 (call $scalar-integer-value (local.get $result))))))
  #@(global.set $extra-values (local.get $saved)) #@(global.set $value-count (local.get $count))
  #@(throw $transfer))

(define-runtime-function $upgraded-array-kind (($type :nullable-object)) (i32)
  #@(call $upgraded-array-kind-environment (local.get $type) (global.get $derived-type-environment)))

(define-runtime-function $array-length (($array :nullable-object)) (i32)
  (:locals ($shape :digits) ($i i32) ($length i32))
  #@(if (ref.test (ref $packed-vector) (local.get $array)) (then (return (call $packed-length (local.get $array)))))
  #@(if (i32.eq (call $tag (local.get $array)) (i32.const 34))
    (then (return (call $vector-length (call $vector-data (local.get $array))))))
  #@(if (i32.eq (call $tag (local.get $array)) (i32.const 35))
    (then
      (local.set $shape (call $array-shape (local.get $array)))
      (local.set $length (i32.const 1))
      (block $done (loop $next (br_if $done (i32.eq (local.get $i) (array.len (local.get $shape))))
        (local.set $length (i32.mul (local.get $length) (array.get $digits (local.get $shape) (local.get $i))))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
      (return (local.get $length))))
  #@(call $list-type-error (local.get $array) (i32.const ,(runtime-symbol-id 'array)))
  #@(i32.const 0))

(define-runtime-function $array-dimension-value (($x :nullable-object) ($axis i32)) (i32)
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (call $packed-length (local.get $x)))))
  #@(if (result i32) (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (array.get $digits (call $array-shape (local.get $x)) (local.get $axis)))
    (else (call $array-length (local.get $x)))))

(define-runtime-function $array-sequence-length (($x :nullable-object)) (i32)
  #@(if (ref.test (ref $packed-vector) (local.get $x)) (then (return (call $packed-length (local.get $x)))))
  #@(if (i32.eqz (call $vectorp-native (local.get $x)))
    (then (call $list-type-error (local.get $x) (i32.const ,(runtime-symbol-id 'vector)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 35))
    (then (if (i32.ge_s (struct.get $array $fill (ref.cast (ref $array) (local.get $x))) (i32.const 0))
      (then (return (struct.get $array $fill (ref.cast (ref $array) (local.get $x))))))))
  #@(call $array-length (local.get $x)))

(defun $bit-value-cl ()
  (runtime-function-definition '$bit-value-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$bit-value-cl 'miricl-runtime:checked-bit-value))))

(define-runtime-function $bit-value (($value :nullable-object)) (i32)
  #@(i32.wrap_i64 (call $scalar-integer-value (call $bit-value-cl (local.get $value)))))

(define-runtime-function $make-bit-vector (($length i32) ($initial :nullable-object)) (:object)
  #@(call $array-numeric-new (i32.const 2) (local.get $length)
    (i64.sub (i64.const 0) (i64.extend_i32_u (call $bit-value (local.get $initial))))))

;; Convert an integer at the Lisp store boundary. A whole block is one
;; element only for widths above 64; smaller slots use its low lane.
;; STATUS is 1 for an exact lane, 0 for an integer outside the element type,
;; and -1 for a layout that needs the checked caller. Never signal here.
(define-runtime-function $array-integer-lane (($kind i32) ($value :nullable-object)) (v128 i32)
  (:locals ($lo i64) ($hi i64) ($negative i32) ($width i32) ($length i32) ($bits i32)
           ($digit i32) ($digits (ref null $digits)) ($sign i32))
  #@(block $malformed (block $wrong
    (local.set $sign (call $value-n (local.get $value)))
    (local.set $negative (i32.lt_s (local.get $sign) (i32.const 0)))
    (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
    (if (call $scalar-integer-p (local.get $value))
      (then
        ,(wat-decode-scalar-integer '$value '$lo '$malformed)
        (local.set $lo (select (i64.sub (i64.const 0) (local.get $lo)) (local.get $lo)
          (i32.lt_s (local.get $sign) (i32.const 0)))))
      (else
        (br_if $malformed (i32.and (i32.ne (local.get $sign) (i32.const -1))
          (i32.ne (local.get $sign) (i32.const 1))))
        (local.set $digits (struct.get $obj $digits (ref.cast (ref $obj) (local.get $value))))
        (br_if $malformed (ref.is_null (local.get $digits)))
        (local.set $length (array.len (local.get $digits)))
        (br_if $malformed (i32.or (i32.eqz (local.get $length))
          (i32.gt_u (local.get $length) (i32.const ,(floor #xffffffff 15)))))
        (local.set $digit (array.get $digits (local.get $digits) (i32.sub (local.get $length) (i32.const 1))))
        (br_if $malformed (i32.ge_u (i32.sub (local.get $digit) (i32.const 1)) (i32.const 32767)))
        (br_if $wrong (i32.and (local.get $negative) (i32.ge_s (local.get $width) (i32.const 0))))
        (br_if $wrong (i32.gt_u (local.get $length) (i32.const 9)))
        (if (i32.eq (local.get $length) (i32.const 9))
          (then (br_if $wrong (i32.gt_u (local.get $digit) (i32.const 255)))))
        (loop $limbs
          (local.set $length (i32.sub (local.get $length) (i32.const 1)))
          (local.set $digit (array.get $digits (local.get $digits) (local.get $length)))
          (br_if $malformed (i32.gt_u (local.get $digit) (i32.const 32767)))
          (local.set $hi (i64.or (i64.shl (local.get $hi) (i64.const 15))
            (i64.shr_u (local.get $lo) (i64.const 49))))
          (local.set $lo (i64.or (i64.shl (local.get $lo) (i64.const 15)) (i64.extend_i32_u (local.get $digit))))
          (br_if $limbs (local.get $length)))))
    (br_if $wrong (i32.and (local.get $negative) (i32.ge_s (local.get $width) (i32.const 0))))
    ;; For a negative value count bits of magnitude-1, as INTEGER-LENGTH
    ;; does. Complementing this magnitude gives its two's-complement lanes.
    (if (local.get $negative)
      (then (local.set $hi (i64.sub (local.get $hi) (i64.extend_i32_u (i64.eqz (local.get $lo)))))
        (local.set $lo (i64.sub (local.get $lo) (i64.const 1)))))
    (local.set $bits (if (result i32) (i64.eqz (local.get $hi))
      (then (i32.sub (i32.const 64) (i32.wrap_i64 (i64.clz (local.get $lo)))))
      (else (i32.sub (i32.const 128) (i32.wrap_i64 (i64.clz (local.get $hi)))))))
    (if (i32.lt_s (local.get $width) (i32.const 0))
      (then (local.set $width (i32.sub (i32.const -1) (local.get $width)))))
    (br_if $wrong (i32.gt_u (local.get $bits) (local.get $width)))
    (if (local.get $negative)
      (then (local.set $lo (i64.xor (local.get $lo) (i64.const -1)))
        (local.set $hi (i64.xor (local.get $hi) (i64.const -1)))))
    (return (i64x2.replace_lane 1 (i64x2.splat (local.get $lo)) (local.get $hi)) (i32.const 1)))
    (return (i64x2.splat (i64.const 0)) (i32.const 0)))
  #@(i64x2.splat (i64.const 0))
  #@(i32.const -1))

(define-runtime-function $array-pack-integer (($kind i32) ($value :nullable-object)) (v128)
  (:locals ($element v128) ($status i32))
  #@(if (i32.eq (call $tag (local.get $value)) (i32.const 1))
    (then
      (call $array-integer-lane (local.get $kind) (local.get $value))
      (local.set $status) (local.set $element)
      (if (i32.eq (local.get $status) (i32.const 1)) (then (return (local.get $element))))
      ,(wat-fail-when #@(i32.lt_s (local.get $status) (i32.const 0)) :malformed-form)))
  #@(call $type-fail-detail (local.get $value) (call $array-kind-type (local.get $kind))
    (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :element-type))
  #@(unreachable))

(define-runtime-function $array-pack-value (($kind i32) ($value :nullable-object)) (v128)
  (:locals ($tag i32) ($float f64))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then
      ;; The caller already resolved live storage. Admit the character here
      ;; so a successful store cannot poll between resolution and mutation.
      (if (i32.ne (call $tag (local.get $value)) (i32.const 16))
        (then (call $type-fail-detail (local.get $value) (call $symbol (i32.const ,(runtime-symbol-id 'character)))
          (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :element-type))))
      (return (i32x4.splat (call $array-checked-character-code (call $value-n (local.get $value)))))))
  #@(if (i32.and (i32.ne (local.get $kind) (i32.const 5)) (i32.ne (local.get $kind) (i32.const 7)))
    (then (return_call $array-pack-integer (local.get $kind) (local.get $value))))
  #@(local.set $tag (select (i32.const 3) (i32.const 4) (i32.eq (local.get $kind) (i32.const 7))))
  #@(if (i32.ne (call $tag (local.get $value)) (local.get $tag))
    (then (call $type-fail-detail (local.get $value) (call $array-kind-type (local.get $kind))
      (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :element-type))))
  ;; A foreign boxed integer can carry a forged float tag. Its payload
  ;; is not a float, even though its inherited header has an F field.
  (wat-fail-when #@(ref.test (ref $fixnum) (local.get $value)) :malformed-form)
  #@(local.set $float (call $checked-float (local.get $tag) (struct.get $obj $f (ref.cast (ref $obj) (local.get $value)))))
  #@(if (result v128) (i32.eq (local.get $kind) (i32.const 7))
    (then (f32x4.splat (f32.demote_f64 (local.get $float)))) (else (f64x2.splat (local.get $float)))))

;; Ignore padding within a physical lane. WIDTH is signed and its absolute
;; value is in 0..64. Width 64 shifts by zero under Wasm shift semantics.
(define-runtime-function $array-extend-lane (($bits i64) ($width i32)) (i64)
  (:locals ($shift i64))
  #@(if (i32.eqz (local.get $width)) (then (return (i64.const 0))))
  #@(if (i32.lt_s (local.get $width) (i32.const 0))
    (then (local.set $shift (i64.extend_i32_u (local.get $width)))
      (return (i64.shr_s (i64.shl (local.get $bits) (local.get $shift)) (local.get $shift)))))
  #@(local.set $shift (i64.extend_i32_u (i32.sub (i32.const 0) (local.get $width))))
  #@(i64.shr_u (i64.shl (local.get $bits) (local.get $shift)) (local.get $shift)))

(define-runtime-function $array-box-wide (($lo i64) ($hi i64) ($signed i32)) (:object)
  (:locals ($negative i32) ($digits :digits) ($i i32))
  #@(local.set $negative (i32.and (local.get $signed) (i64.lt_s (local.get $hi) (i64.const 0))))
  #@(if (i64.eqz (local.get $hi)) (then (return_call $uint64 (local.get $lo))))
  #@(if (local.get $negative)
    (then
      (if (i32.and (i64.eq (local.get $hi) (i64.const -1)) (i64.lt_s (local.get $lo) (i64.const 0)))
        (then (return_call $int64 (local.get $lo))))
      (local.set $hi (i64.add (i64.xor (local.get $hi) (i64.const -1)) (i64.extend_i32_u (i64.eqz (local.get $lo)))))
      (local.set $lo (i64.sub (i64.const 0) (local.get $lo)))))
  ;; The magnitude has at least 64 bits. Allocate ceil(bit-length / 15)
  ;; limbs so INTEGER never trims or polls inside a file transfer strip.
  #@(local.set $digits (array.new_default $digits
    (i32.div_u (i32.sub (i32.const ,(+ 128 14)) (i32.wrap_i64 (i64.clz (local.get $hi)))) (i32.const 15))))
  #@(loop $limbs
    (array.set $digits (local.get $digits) (local.get $i) (i32.and (i32.wrap_i64 (local.get $lo)) (i32.const 32767)))
    (local.set $lo (i64.or (i64.shr_u (local.get $lo) (i64.const 15)) (i64.shl (local.get $hi) (i64.const 49))))
    (local.set $hi (i64.shr_u (local.get $hi) (i64.const 15)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (br_if $limbs (i64.ne (i64.or (local.get $lo) (local.get $hi)) (i64.const 0))))
  #@(call $integer (select (i32.const -1) (i32.const 1) (local.get $negative)) (local.get $digits)))

;; Callers have checked the integer kind, backing and physical index since
;; the last possible callback. Reject out-of-range values before writing.
;; Lanes wider than 64 bits can hold every signed i64, or every nonnegative
;; i64 for unsigned kinds. Narrower lanes can have padding bits.
(define-runtime-function $array-store-integer64
    (($kind i32) ($data :nullable-object) ($index i32) ($value i64)) (i32)
  (:locals ($width i32) ($scale i32))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(local.set $scale (call $array-kind-scale (local.get $kind)))
  #@(if (i32.and (i32.ge_s (local.get $width) (i32.const 0)) (i64.lt_s (local.get $value) (i64.const 0)))
    (then (return (i32.const 0))))
  #@(if (i32.eq (local.get $scale) (i32.const 7))
    (then (array.set $array-blocks (call $packed-blocks (local.get $data)) (local.get $index)
      (i64x2.replace_lane 1 (i64x2.splat (local.get $value)) (i64.shr_s (local.get $value) (i64.const 63)))))
    (else
      (if (i64.ne (local.get $value) (call $array-extend-lane (local.get $value) (local.get $width)))
        (then (return (i32.const 0))))
      (call $array-slot-set (call $packed-blocks (local.get $data)) (local.get $index) (local.get $scale) (local.get $value))))
  #@(i32.const 1))

(define-runtime-function $array-packed-element
    (($kind i32) ($data :nullable-object) ($index i32) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($scale i32) ($blocks (ref $array-blocks)) ($block v128) ($bits i64) ($width i32) ($precision i32) ($float f64))
  #@(local.set $blocks (call $packed-blocks (local.get $data)))
  ;; The checked backing fixes a float's format. Reads can box the slot
  ;; directly. Writes admit only matching physical float headers, returning
  ;; the original operand. Keep ordinary type errors in ARRAY-PACK-VALUE.
  #@(if (i32.or (i32.eq (local.get $kind) (i32.const 5)) (i32.eq (local.get $kind) (i32.const 7)))
    (then
      (local.set $precision (select (i32.const 3) (i32.const 4) (i32.eq (local.get $kind) (i32.const 7))))
      (if (i32.eqz (local.get $write))
        (then (return (call $float (local.get $precision)
          (f64.reinterpret_i64 (call $array-numeric-get (local.get $kind) (local.get $data) (local.get $index)))))))
      (block $ordinary
        (br_if $ordinary (i32.eqz (ref.test (ref $obj) (local.get $value))))
        (br_if $ordinary (ref.test (ref $fixnum) (local.get $value)))
        (br_if $ordinary (i32.ne (i32.and (struct.get $obj $tag
          (ref.cast (ref $obj) (local.get $value))) (i32.const 63)) (local.get $precision)))
        (local.set $float (struct.get $obj $f (ref.cast (ref $obj) (local.get $value))))
        (if (i32.eq (local.get $precision) (i32.const 3))
          (then (call $array-slot-set (local.get $blocks) (local.get $index) (i32.const 5)
            (i64.extend_i32_u (i32.reinterpret_f32 (f32.demote_f64 (local.get $float))))))
          (else (call $array-word-set (local.get $blocks) (local.get $index) (i64.reinterpret_f64 (local.get $float)))))
        (return (local.get $value)))))
  #@(local.set $scale (call $array-kind-scale (local.get $kind)))
  #@(if (local.get $write)
    (then
      (if (i32.and (ref.test (ref i31) (local.get $value))
                   (call $array-numeric-request-p (local.get $kind) (i32.const 4)))
        (then (if (call $array-store-integer64 (local.get $kind) (local.get $data) (local.get $index)
                    (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $value)))))
          (then (return (local.get $value))))))
      (local.set $block (call $array-pack-value (local.get $kind) (local.get $value)))
      (if (i32.eq (local.get $scale) (i32.const 7))
        (then (array.set $array-blocks (local.get $blocks) (local.get $index) (local.get $block)))
        (else (call $array-slot-set (local.get $blocks) (local.get $index) (local.get $scale)
          (i64x2.extract_lane 0 (local.get $block)))))
      (return (local.get $value))))
  ;; A byte or bit already is a valid immediate. LOAD uses the physical
  ;; lane width; the other narrow integer kinds can have padded lanes.
  #@(if (i32.eq (local.get $kind) (i32.const 6))
    (then (return (ref.i31 (call $packed-octet
      (ref.cast (ref $packed-vector) (local.get $data)) (local.get $index))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then (return (ref.i31 (i32.wrap_i64
      (call $array-slot-get (local.get $blocks) (local.get $index) (i32.const 0)))))))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(if (i32.and (i32.ge_u (local.get $kind) (i32.const 8))
      (i32.le_u (i32.add (local.get $width) (i32.const 31)) (i32.const 61)))
    (then (return (ref.i31 (i32.wrap_i64 (call $array-extend-lane
      (call $array-slot-get (local.get $blocks) (local.get $index) (local.get $scale))
      (local.get $width)))))))
  #@(if (i32.eq (local.get $scale) (i32.const 7))
    (then
      (local.set $block (array.get $array-blocks (local.get $blocks) (local.get $index)))
      (return_call $array-box-wide (i64x2.extract_lane 0 (local.get $block))
        (call $array-extend-lane (i64x2.extract_lane 1 (local.get $block)) (select
          (i32.add (local.get $width) (i32.const 64)) (i32.sub (local.get $width) (i32.const 64))
          (i32.lt_s (local.get $width) (i32.const 0))))
        (i32.lt_s (local.get $width) (i32.const 0)))))
  #@(local.set $bits (call $array-numeric-get (local.get $kind) (local.get $data) (local.get $index)))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (return (call $node (i32.const 16) (call $array-checked-character-code (i32.wrap_i64 (local.get $bits)))
      (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(if (i32.eq (local.get $width) (i32.const 64)) (then (return_call $uint64 (local.get $bits))))
  #@(call $int64 (local.get $bits)))

(define-runtime-function $packed-splat (($scale i32) ($element v128)) (v128)
  (:locals ($bits i64) ($mask i64))
  #@(if (i32.lt_u (local.get $scale) (i32.const 7))
    (then
      (local.set $bits (i64x2.extract_lane 0 (local.get $element)))
      (if (i32.lt_u (local.get $scale) (i32.const 6))
        (then
          (local.set $mask (i64.sub (i64.shl (i64.const 1)
            (i64.extend_i32_u (i32.shl (i32.const 1) (local.get $scale)))) (i64.const 1)))
          (local.set $bits (i64.mul (i64.and (local.get $bits) (local.get $mask))
            (i64.div_u (i64.const -1) (local.get $mask))))))
      (local.set $element (i64x2.splat (local.get $bits)))))
  #@(local.get $element))

(define-runtime-function $packed-new (($kind i32) ($length i32) ($element v128)) (:object)
  (:locals ($scale i32))
  #@(local.set $scale (call $array-kind-scale (local.get $kind)))
  #@(struct.new $packed-vector (i32.const 0) (local.get $length) (local.get $kind)
    (array.new $array-blocks (call $packed-splat (local.get $scale) (local.get $element))
      (call $array-block-count (local.get $length) (local.get $scale)))))

;; The word index selects an i64 lane directly. No Lisp integer is needed
;; between the GC block load and a scalar arithmetic or comparison consumer.
(define-runtime-function $array-word-get (($blocks (ref $array-blocks)) ($index i32)) (i64)
  (:locals ($block v128))
  #@(local.set $block (array.get $array-blocks (local.get $blocks)
    (i32.shr_u (local.get $index) (i32.const 1))))
  #@(if (result i64) (i32.and (local.get $index) (i32.const 1))
    (then (i64x2.extract_lane 1 (local.get $block)))
    (else (i64x2.extract_lane 0 (local.get $block)))))

(define-runtime-function $array-word-set
    (($blocks (ref $array-blocks)) ($index i32) ($value i64)) ()
  (:locals ($slot i32) ($block v128))
  #@(local.set $slot (i32.shr_u (local.get $index) (i32.const 1)))
  #@(local.set $block (array.get $array-blocks (local.get $blocks) (local.get $slot)))
  #@(array.set $array-blocks (local.get $blocks) (local.get $slot)
    (if (result v128) (i32.and (local.get $index) (i32.const 1))
      (then (i64x2.replace_lane 1 (local.get $block) (local.get $value)))
      (else (i64x2.replace_lane 0 (local.get $block) (local.get $value))))))

;; SCALE is log2 of the physical slot width in bits (0 through 6).
(define-runtime-function $array-slot-get
    (($blocks (ref $array-blocks)) ($index i32) ($scale i32)) (i64)
  (:locals ($word i64) ($shift i64) ($mask i64))
  #@(local.set $word (call $array-word-get (local.get $blocks)
    (i32.shr_u (local.get $index) (i32.sub (i32.const 6) (local.get $scale)))))
  #@(if (i32.eq (local.get $scale) (i32.const 6)) (then (return (local.get $word))))
  #@(local.set $shift (i64.extend_i32_u (i32.shl (local.get $index) (local.get $scale))))
  #@(local.set $mask (i64.sub (i64.shl (i64.const 1)
    (i64.extend_i32_u (i32.shl (i32.const 1) (local.get $scale)))) (i64.const 1)))
  #@(i64.and (i64.shr_u (local.get $word) (local.get $shift)) (local.get $mask)))

(define-runtime-function $array-slot-set
    (($blocks (ref $array-blocks)) ($index i32) ($scale i32) ($value i64)) ()
  (:locals ($slot i32) ($word i64) ($shift i64) ($mask i64))
  #@(local.set $slot (i32.shr_u (local.get $index) (i32.sub (i32.const 6) (local.get $scale))))
  #@(if (i32.ne (local.get $scale) (i32.const 6))
    (then
      (local.set $shift (i64.extend_i32_u (i32.shl (local.get $index) (local.get $scale))))
      (local.set $mask (i64.sub (i64.shl (i64.const 1)
        (i64.extend_i32_u (i32.shl (i32.const 1) (local.get $scale)))) (i64.const 1)))
      (local.set $word (call $array-word-get (local.get $blocks) (local.get $slot)))
      (local.set $value (i64.or
        (i64.and (local.get $word) (i64.xor (i64.shl (local.get $mask) (local.get $shift)) (i64.const -1)))
        (i64.shl (i64.and (local.get $value) (local.get $mask)) (local.get $shift))))))
  #@(call $array-word-set (local.get $blocks) (local.get $slot) (local.get $value)))

(define-runtime-function $array-block-count (($length i32) ($scale i32)) (i32)
  (:locals ($shift i32))
  #@(local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
  #@(i32.shr_u (i32.add (local.get $length)
    (i32.sub (i32.shl (i32.const 1) (local.get $shift)) (i32.const 1))) (local.get $shift)))

(define-runtime-function $array-kind-scale (($kind i32)) (i32)
  #@(array.get $digits (global.get $array-scales) (local.get $kind)))

(define-runtime-function $packed-capacity (($packed (ref $packed-vector))) (i32)
  (:locals ($kind i32) ($length i32))
  #@(local.set $kind (struct.get $packed-vector $kind (local.get $packed)))
  #@(if (i32.gt_u (i32.sub (local.get $kind) (i32.const 1)) (i32.const 37)) (then (return (i32.const -1))))
  #@(local.set $length (struct.get $packed-vector $dimension (local.get $packed)))
  #@(if (i32.or (i32.gt_u (struct.get $packed-vector $hash (local.get $packed)) (i32.const 67108863))
        (i32.or (i32.gt_u (local.get $length)
          (select (i32.const 0) (i32.const 536870910) (i32.eq (local.get $kind) (i32.const 3))))
          (i32.ne (call $array-block-count (local.get $length) (call $array-kind-scale (local.get $kind)))
            (array.len (struct.get $packed-vector $blocks (local.get $packed))))))
    (then (return (i32.const -1))))
  #@(local.get $length))

(define-runtime-function $array-numeric-capacity (($kind i32) ($data :nullable-object)) (i32)
  (:locals ($packed (ref $packed-vector)))
  #@(if (i32.eqz (ref.test (ref $packed-vector) (local.get $data))) (then (return (i32.const -1))))
  #@(local.set $packed (ref.cast (ref $packed-vector) (local.get $data)))
  #@(if (i32.ne (local.get $kind) (struct.get $packed-vector $kind (local.get $packed)))
    (then (return (i32.const -1))))
  #@(return_call $packed-capacity (local.get $packed)))

(define-runtime-function $packed-blocks (($data :nullable-object)) ((ref $array-blocks))
  #@(struct.get $packed-vector $blocks (ref.cast (ref $packed-vector) (local.get $data))))

(define-runtime-function $packed-octet (($data (ref $packed-vector)) ($index i32)) (i32)
  #@(i32.wrap_i64 (call $array-slot-get (struct.get $packed-vector $blocks (local.get $data))
    (local.get $index) (i32.const 3))))

(define-runtime-function $packed-fixnum (($data (ref $packed-vector)) ($index i32)) (i64)
  #@(call $array-word-get (struct.get $packed-vector $blocks (local.get $data)) (local.get $index)))

(define-runtime-function $array-numeric-get (($kind i32) ($data :nullable-object) ($index i32)) (i64)
  (:locals ($bits i64))
  ;; Load binary64 as bits. For binary32 select the low or high half of
  ;; its containing word and promote once. All physical patterns are valid.
  #@(if (i32.eq (local.get $kind) (i32.const 5))
    (then (return_call $array-word-get (call $packed-blocks (local.get $data)) (local.get $index))))
  #@(if (i32.eq (local.get $kind) (i32.const 7))
    (then
      (local.set $bits (call $array-word-get (call $packed-blocks (local.get $data))
        (i32.shr_u (local.get $index) (i32.const 1))))
      (return (i64.reinterpret_f64 (f64.promote_f32 (f32.reinterpret_i32 (i32.wrap_i64
        (i64.shr_u (local.get $bits) (i64.extend_i32_u (i32.shl (local.get $index) (i32.const 5)))))))))))
  #@(local.set $bits (call $array-slot-get (call $packed-blocks (local.get $data)) (local.get $index)
    (call $array-kind-scale (local.get $kind))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 8))
    (then (return_call $array-extend-lane (local.get $bits)
      (array.get $digits (global.get $array-widths) (local.get $kind)))))
  #@(local.get $bits))

(define-runtime-function $array-numeric-new (($kind i32) ($length i32) ($bits i64)) (:object)
  #@(call $packed-new (local.get $kind) (local.get $length) (i64x2.splat (local.get $bits))))

;; A direct rank-one header or a single rank-one displacement can supply
;; numeric backing. Keep the result local to an access after its entry checkpoint.
(define-runtime-function $array-numeric-request-p (($kind i32) ($requested i32)) (i32)
  #@(if (i32.ne (local.get $requested) (i32.const 4)) (then (return (i32.eq (local.get $kind) (local.get $requested)))))
  #@(i32.or (i32.eq (local.get $kind) (i32.const 2)) (i32.or (i32.eq (local.get $kind) (i32.const 4))
    (i32.or (i32.eq (local.get $kind) (i32.const 6))
      (i32.le_u (i32.sub (local.get $kind) (i32.const 8)) (i32.const 30))))))

;; Probe without signaling: an ordinary access owns the condition and the
;; checkpoint preceding it. Only the physical dimension bounds AREF.
(define-runtime-function $array-rank1-header-dimension (($header (ref $array))) (i32)
  (:locals ($shape :digits) ($dimension i32) ($fill i32))
  #@(if (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 35))
    (then (return (i32.const -1))))
  #@(local.set $shape (struct.get $array $shape (local.get $header)))
  #@(if (i32.ne (array.len (local.get $shape)) (i32.const 1)) (then (return (i32.const -1))))
  #@(local.set $dimension (array.get $digits (local.get $shape) (i32.const 0)))
  #@(local.set $fill (struct.get $array $fill (local.get $header)))
  #@(if (i32.or (i32.gt_u (local.get $dimension) (i32.const 536870910))
    (i32.and (i32.ne (local.get $fill) (i32.const -1)) (i32.gt_u (local.get $fill) (local.get $dimension))))
    (then (return (i32.const -1))))
  #@(local.get $dimension))

(define-runtime-function $array-rank1-numeric-backing
    (($array :nullable-object) ($index i64) ($requested i32)) (:nullable-object i32 i32)
  (:locals ($header (ref $array)) ($flags i32) ($kind i32) ($length i32)
           ($offset i32) ($storage :nullable-object) ($view-kind i32))
  #@(block $miss (loop $target
    (if (ref.test (ref $packed-vector) (local.get $array))
      (then
        (local.set $kind (call $packed-kind (local.get $array)))
        (br_if $miss (i32.and (i32.ne (local.get $view-kind) (i32.const 0)) (i32.ne (local.get $kind) (local.get $view-kind))))
        (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (local.get $requested))))
        (local.set $length (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array))))
        (br_if $miss (i32.lt_s (local.get $length) (i32.const 0)))
        (br_if $miss (i64.ge_u (local.get $index) (i64.extend_i32_u (local.get $length))))
        (return (local.get $array) (i32.wrap_i64 (local.get $index)) (local.get $kind))))
    (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $array))))
    (local.set $header (ref.cast (ref $array) (local.get $array)))
    (local.set $length (call $array-rank1-header-dimension (local.get $header)))
    (br_if $miss (i32.lt_s (local.get $length) (i32.const 0)))
    (local.set $flags (struct.get $obj $n (local.get $header)))
    (local.set $kind (call $array-flags-kind (local.get $flags)))
    (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (local.get $requested))))
    (br_if $miss (i32.and (i32.ne (local.get $view-kind) (i32.const 0))
                         (i32.ne (local.get $view-kind) (local.get $kind))))
    (local.set $offset (struct.get $array $offset (local.get $header)))
    (br_if $miss (i32.or (i32.gt_u (local.get $offset) (i32.const 536870910))
      (i64.ge_u (local.get $index) (i64.extend_i32_u (local.get $length)))))
    (local.set $storage (struct.get $obj $a (local.get $header)))
    (if (i32.and (local.get $flags) (i32.const 8))
      (then
        (br_if $miss (local.get $view-kind))
        (local.set $view-kind (local.get $kind))
        (local.set $index (i64.add (local.get $index) (i64.extend_i32_u (local.get $offset))))
        (local.set $array (local.get $storage))
        (br $target)))
    (br_if $miss (local.get $offset))
    (br_if $miss (i32.gt_s (local.get $length)
      (call $array-numeric-capacity (local.get $kind) (local.get $storage))))
    (return (local.get $storage) (i32.wrap_i64 (local.get $index)) (local.get $kind))))
  #@(ref.null eq)
  #@(i32.const 0)
  #@(i32.const 0))

;; A successful read or write returns a Lisp integer. NIL leaves generic
;; shape, subscript and type errors to the original continuation.
(define-runtime-function $array-rank1-integer-element
    (($array :nullable-object) ($subscript :nullable-object) ($value :nullable-object) ($write i32))
    (:nullable-object)
  #@(if (i32.eqz (ref.test (ref i31) (local.get $subscript)))
    (then (return (ref.null eq))))
  #@(return_call $array-rank1-integer-element64 (local.get $array)
    (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $subscript))))
    (local.get $value) (local.get $write)))

(define-runtime-function $array-rank1-integer-element64
    (($array :nullable-object) ($subscript i64) ($value :nullable-object) ($write i32))
    (:nullable-object)
  (:locals ($storage :nullable-object) ($index i32) ($kind i32) ($bits i64))
  #@(call $array-rank1-numeric-backing (local.get $array) (local.get $subscript) (i32.const 4))
  #@(local.set $kind)
  #@(local.set $index)
  #@(local.set $storage)
  #@(if (ref.is_null (local.get $storage)) (then (return (ref.null eq))))
  #@(return_call $array-packed-element (local.get $kind) (local.get $storage) (local.get $index)
    (local.get $value) (local.get $write)))

;; Fixed AREF entries probe the live logical dimension after their checkpoint.
(define-runtime-function $array-rank1-dimension (($array :nullable-object)) (i32)
  (:locals ($shape :digits) ($dimension i32) ($tag i32))
  #@(if (ref.test (ref $packed-vector) (local.get $array)) (then (return (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array))))))
  #@(local.set $tag (call $tag (local.get $array)))
  #@(block $dimension-ready
    (if (i32.eq (local.get $tag) (i32.const 35))
      (then
        (if (i32.eqz (ref.test (ref $array) (local.get $array)))
          (then (return (i32.const -1))))
        (local.set $shape (call $array-shape (local.get $array)))
        (if (i32.ne (array.len (local.get $shape)) (i32.const 1))
          (then (return (i32.const -1))))
        (local.set $dimension (array.get $digits (local.get $shape) (i32.const 0)))
        (br $dimension-ready)))
    (if (i32.eq (local.get $tag) (i32.const 34))
      (then
        (if (i32.eqz (ref.test (ref $vector) (local.get $array)))
          (then (return (i32.const -1))))
        (local.set $dimension (call $vector-length (call $vector-data (local.get $array))))
        (br $dimension-ready)))
    (return (i32.const -1)))
  #@(if (i32.gt_u (local.get $dimension) (i32.const 536870910))
    (then (return (i32.const -1))))
  #@(local.get $dimension))

;; The following index is logical; ARRAY-RAW-ELEMENT resolves backing and views.
(define-runtime-function $array-rank1-index64 (($dimension i32) ($wide i64)) (i32)
  #@(if (i32.or (i32.lt_s (local.get $dimension) (i32.const 0))
                (i64.ge_u (local.get $wide) (i64.extend_i32_u (local.get $dimension))))
    (then (return (i32.const -1))))
  #@(i32.wrap_i64 (local.get $wide)))

(define-runtime-function $array-rank1-index
    (($array :nullable-object) ($index :nullable-object)) (i32)
  (:locals ($dimension i32))
  #@(local.set $dimension (call $array-rank1-dimension (local.get $array)))
  #@(if (i32.or (i32.lt_s (local.get $dimension) (i32.const 0))
                (i32.eqz (call $scalar-integer-p (local.get $index))))
    (then (return (i32.const -1))))
  #@(return_call $array-rank1-index64 (local.get $dimension)
    (call $scalar-integer-value (local.get $index))))

;; The shape and fill pointer can be checked without inspecting the backing
;; or invoking Lisp. A failed probe leaves error ordering to the caller.
(define-runtime-function $array-header-extent (($header (ref $array))) (i32)
  (:locals ($shape :digits) ($rank i32) ($axis i32) ($dimension i32) ($total i64))
  #@(local.set $shape (struct.get $array $shape (local.get $header)))
  #@(local.set $rank (array.len (local.get $shape)))
  #@(if (i32.eq (local.get $rank) (i32.const 1))
    (then (return_call $array-rank1-header-dimension (local.get $header))))
  #@(if (i32.or (i32.ge_u (local.get $rank) (i32.const 256))
    (i32.or (i32.ne (struct.get $array $fill (local.get $header)) (i32.const -1))
      (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 35))))
    (then (return (i32.const -1))))
  #@(local.set $total (i64.const 1))
  #@(block $sized (loop $next
    (br_if $sized (i32.eq (local.get $axis) (local.get $rank)))
    (local.set $dimension (array.get $digits (local.get $shape) (local.get $axis)))
    (if (i32.gt_u (local.get $dimension) (i32.const 536870910)) (then (return (i32.const -1))))
    ;; Saturate above the implementation limit without overflow. A later
    ;; zero dimension can still bring the size back to zero.
    (local.set $total (i64.mul (local.get $total) (i64.extend_i32_u (local.get $dimension))))
    (local.set $total (select (i64.const 536870911) (local.get $total)
      (i64.gt_u (local.get $total) (i64.const 536870911))))
    (local.set $axis (i32.add (local.get $axis) (i32.const 1)))
    (br $next)))
  #@(select (i32.const -1) (i32.wrap_i64 (local.get $total))
    (i64.eq (local.get $total) (i64.const 536870911))))

(define-runtime-function $array-shape-query
    (($id i32) ($array :nullable-object) ($index :nullable-object) ($signal i32)) (i32)
  (:locals ($header (ref $array)) ($extent i32) ($rank i32) ($axis i32) ($wide i64))
  ;; No callback or poll separates classification, extent and dimension reads.
  ;; The fixed caller requests a miss so errors retain the ordinary APPLY frame.
  #@(block $malformed
    (block $classified
      (if (ref.test (ref $array) (local.get $array))
        (then
          (local.set $header (ref.cast (ref $array) (local.get $array)))
          (br_if $malformed (i32.gt_u
            (call $array-flags-kind (struct.get $obj $n (local.get $header))) (i32.const 38)))
          (local.set $extent (call $array-header-extent (local.get $header)))
          (local.set $rank (array.len (struct.get $array $shape (local.get $header))))
          (br $classified)))
      (local.set $rank (i32.const 1))
      (if (ref.test (ref $vector) (local.get $array))
        (then (local.set $extent (call $vector-shape-length (ref.cast (ref $vector) (local.get $array))))
          (br $classified)))
      (if (ref.test (ref $packed-vector) (local.get $array))
        (then (local.set $extent (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array)))) (br $classified)))
      (if (local.get $signal)
        (then (drop (call $tag (local.get $array)))
          (call $list-type-error (local.get $array) (i32.const ,(runtime-symbol-id 'array)))))
      (return (i32.const -1)))
    (br_if $malformed (i32.lt_s (local.get $extent) (i32.const 0)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-rank)))
      (then (return (local.get $rank))))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-total-size)))
      (then (return (local.get $extent))))
    (block $axis-miss
      ,(wat-decode-scalar-integer '$index '$wide '$axis-miss)
      (br_if $axis-miss (i64.ge_u (local.get $wide) (i64.extend_i32_u (local.get $rank))))
      ;; For every rank-one representation the total size equals dimension zero.
      (if (i32.eq (local.get $rank) (i32.const 1)) (then (return (local.get $extent))))
      (return (array.get $digits (struct.get $array $shape (ref.cast (ref $array) (local.get $array)))
        (i32.wrap_i64 (local.get $wide)))))
    (if (local.get $signal)
      (then
        (call $validate-bit-integer-layout (local.get $index))
        (local.set $axis (call $natural-count (local.get $index)))
        (if (i32.ge_u (local.get $axis) (local.get $rank))
          (then (call $index-error (local.get $index) (local.get $rank))))
        ;; General integer conversion can call Lisp. Observe shape again.
        (return_call $array-shape-query (local.get $id) (local.get $array)
          (call $int (local.get $axis)) (local.get $signal))))
    (return (i32.const -1)))
  (wat-fail-when #@(local.get $signal) :malformed-form)
  #@(i32.const -1))

(define-runtime-function $array-storage-capacity (($kind i32) ($storage :nullable-object)) (i32)
  #@(if (local.get $kind)
    (then (return_call $array-numeric-capacity (local.get $kind) (local.get $storage))))
  #@(if (ref.test (ref $vector) (local.get $storage))
    (then (return_call $vector-shape-length (ref.cast (ref $vector) (local.get $storage)))))
  #@(i32.const -1))

;; Check the entire logical extent of an owned header at raw AREF ingress.
;; A view's target is live. Validate each target when the resolver reaches it,
;; without requiring the entire view to fit a target that has since shrunk.
(define-runtime-function $array-check-header-layout
    (($header (ref $array)) ($storage :nullable-object) ($kind i32)) (i32)
  (:locals ($extent i32) ($flags i32) ($offset i32) ($capacity i32))
  #@(local.set $flags (struct.get $obj $n (local.get $header)))
  (wat-fail-when #@(i32.gt_u (call $array-flags-kind (local.get $flags)) (i32.const 38)) :malformed-form)
  #@(local.set $extent (call $array-header-extent (local.get $header)))
  (wat-fail-when #@(i32.lt_s (local.get $extent) (i32.const 0)) :malformed-form)
  #@(local.set $offset (struct.get $array $offset (local.get $header)))
  #@(if (i32.and (local.get $flags) (i32.const 8))
    (then
      ,(wat-fail-when #@(i32.or
        (i32.gt_u (local.get $offset) (i32.const 536870910))
        (i32.eqz (call $lisp-value-p (local.get $storage)))) :malformed-form)
      ,(wat-fail-when #@(i32.or (i32.eqz (call $arrayp-native (local.get $storage)))
        (i32.ne (call $array-kind (local.get $storage)) (local.get $kind))) :malformed-form)
      (return (local.get $extent))))
  (wat-fail-when #@(local.get $offset) :malformed-form)
  #@(if (i32.eq (local.get $kind) (i32.const 3))
    (then
      ,(wat-fail-when #@(i32.eqz (ref.is_null (local.get $storage))) :malformed-form)
      (return (local.get $extent))))
  #@(local.set $capacity (call $array-storage-capacity (local.get $kind) (local.get $storage)))
  (wat-fail-when #@(i32.lt_s (local.get $capacity) (local.get $extent)) :malformed-form)
  #@(local.get $extent))

;; A hit certifies the logical interval and its physical storage, including
;; every admitted displacement link. Use active length only on the original
;; sequence. A live target can have shrunk outside the requested interval.
;; The bounded probe makes no Lisp calls and misses on deeper paths and cycles.
(define-runtime-function $array-region
    (($array :nullable-object) ($first i32) ($count i32) ($active i32))
    (:nullable-object i32 i32)
  (:locals ($header (ref $array)) ($flags i32) ($kind i32) ($view-kind i32)
           ($extent i32) ($owned-extent i32) ($offset i32) ($storage :nullable-object) ($hops i32))
  #@(local.set $view-kind (i32.const -1))
  #@(block $miss
    (block $backing (loop $resolve
      (br_if $backing (i32.eqz (ref.test (ref $array) (local.get $array))))
      (local.set $header (ref.cast (ref $array) (local.get $array)))
      (local.set $flags (struct.get $obj $n (local.get $header)))
      (local.set $kind (call $array-flags-kind (local.get $flags)))
      (br_if $miss (i32.or (i32.gt_u (local.get $kind) (i32.const 38))
        (i32.or (i32.eq (local.get $kind) (i32.const 3))
          (i32.and (i32.ge_s (local.get $view-kind) (i32.const 0))
            (i32.ne (local.get $kind) (local.get $view-kind))))))
      (local.set $extent (if (result i32) (local.get $active)
        (then (call $array-rank1-header-dimension (local.get $header)))
        (else (call $array-header-extent (local.get $header)))))
      (br_if $miss (i32.lt_s (local.get $extent) (i32.const 0)))
      (local.set $offset (struct.get $array $fill (local.get $header)))
      (local.set $offset
        (select (local.get $offset) (local.get $extent)
          (i32.and (local.get $active) (i32.ge_s (local.get $offset) (i32.const 0)))))
      (br_if $miss (i32.or (i32.gt_u (local.get $first) (local.get $offset))
        (i32.gt_u (local.get $count) (i32.sub (local.get $offset) (local.get $first)))))
      (local.set $offset (struct.get $array $offset (local.get $header)))
      (local.set $storage (struct.get $obj $a (local.get $header)))
      (if (i32.and (local.get $flags) (i32.const 8))
        (then
          ;; FIRST is already in range. Subtract before adding to reject wrap.
          (br_if $miss (i32.gt_u (local.get $offset) (i32.sub (i32.const 536870910) (local.get $first))))
          (local.set $hops (i32.add (local.get $hops) (i32.const 1)))
          (br_if $miss (i32.gt_u (local.get $hops) (i32.const 4)))
          (local.set $first (i32.add (local.get $first) (local.get $offset)))
          (local.set $view-kind (local.get $kind))
          (local.set $active (i32.const 0))
          (local.set $array (local.get $storage))
          (br $resolve)))
      (br_if $miss (local.get $offset))
      (local.set $owned-extent (local.get $extent))
      (local.set $array (local.get $storage))
      (local.set $view-kind (local.get $kind))))
    (if (ref.test (ref $packed-vector) (local.get $array))
      (then
        (local.set $kind (call $packed-kind (local.get $array)))
        (br_if $miss (i32.eq (local.get $kind) (i32.const 3)))
        (local.set $extent (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array))))
        (local.set $storage (call $packed-blocks (local.get $array))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $array))))
        (local.set $kind (i32.const 0))
        (local.set $extent (call $vector-shape-length (ref.cast (ref $vector) (local.get $array))))
        (local.set $storage (local.get $array))))
    (br_if $miss (i32.and (i32.ge_s (local.get $view-kind) (i32.const 0))
      (i32.ne (local.get $kind) (local.get $view-kind))))
    (br_if $miss (i32.or (i32.lt_s (local.get $extent) (local.get $owned-extent))
      (i32.or (i32.gt_u (local.get $first) (local.get $extent))
        (i32.gt_u (local.get $count) (i32.sub (local.get $extent) (local.get $first))))))
    (return (local.get $storage) (local.get $first) (local.get $kind)))
  #@(ref.null eq)
  #@(i32.const 0)
  #@(i32.const 0))

(define-runtime-function $packed-region
    (($array :nullable-object) ($first i32) ($count i32) ($active i32))
    ((ref null $array-blocks) i32 i32)
  (:locals ($storage :nullable-object) ($kind i32))
  #@(call $array-region (local.get $array) (local.get $first) (local.get $count) (local.get $active))
  #@(local.set $kind) #@(local.set $first) #@(local.set $storage)
  #@(if (i32.eqz (local.get $kind)) (then (return (ref.null $array-blocks) (i32.const 0) (i32.const 0))))
  #@(ref.cast (ref $array-blocks) (local.get $storage))
  #@(local.get $first)
  #@(local.get $kind))

(define-runtime-function $packed-bulk-inert-p () (i32)
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    ,(wat-fragment (miricl-cross::thread-work-gate-wat '(br $miss)))
    (return (i32.const 1)))
  #@(i32.const 0))

;; SHIFT is log2 of the number of elements per block. The returned head and
;; tail counts are in elements, with an intervening count of complete blocks.
(define-runtime-function $packed-region-parts (($first i32) ($count i32) ($shift i32)) (i32 i32 i32)
  (:locals ($mask i32) ($head i32))
  #@(local.set $mask (i32.sub (i32.shl (i32.const 1) (local.get $shift)) (i32.const 1)))
  #@(local.set $head (i32.and (i32.sub (i32.const 0) (local.get $first)) (local.get $mask)))
  #@(local.set $head (select (local.get $count) (local.get $head) (i32.lt_u (local.get $count) (local.get $head))))
  #@(local.set $count (i32.sub (local.get $count) (local.get $head)))
  #@(local.get $head)
  #@(i32.shr_u (local.get $count) (local.get $shift))
  #@(i32.and (local.get $count) (local.get $mask)))

(define-runtime-function $packed-low-word-mask (($bits i32)) (i64)
  #@(select (i64.const -1)
    (i64.sub (i64.shl (i64.const 1) (i64.extend_i32_u (local.get $bits))) (i64.const 1))
    (i32.ge_u (local.get $bits) (i32.const 64))))

;; Closed-open range of bits, within a single block.
(define-runtime-function $packed-block-mask (($first i32) ($stop i32)) (v128)
  (:locals ($low i64) ($high i64))
  #@(local.set $low (i64.xor (call $packed-low-word-mask (local.get $first))
    (call $packed-low-word-mask (local.get $stop))))
  #@(if (i32.gt_u (local.get $stop) (i32.const 64))
    (then
      (local.set $high (call $packed-low-word-mask (i32.sub (local.get $stop) (i32.const 64))))
      (if (i32.gt_u (local.get $first) (i32.const 64))
        (then (local.set $high (i64.xor (local.get $high)
          (call $packed-low-word-mask (i32.sub (local.get $first) (i32.const 64)))))))))
  #@(i64x2.replace_lane 1 (i64x2.splat (local.get $low)) (local.get $high)))

(define-runtime-function $packed-fringe-mask (($first i32) ($count i32) ($shift i32)) (v128)
  (:locals ($scale i32))
  #@(local.set $scale (i32.sub (i32.const 7) (local.get $shift)))
  #@(local.set $first (i32.and (i32.shl (local.get $first) (local.get $scale)) (i32.const 127)))
  #@(return_call $packed-block-mask (local.get $first)
    (i32.add (local.get $first) (i32.shl (local.get $count) (local.get $scale)))))

(define-runtime-function $packed-write-fringe
    (($blocks (ref $array-blocks)) ($first i32) ($count i32) ($shift i32) ($value v128)) ()
  (:locals ($block i32))
  #@(local.set $block (i32.shr_u (local.get $first) (local.get $shift)))
  #@(array.set $array-blocks (local.get $blocks) (local.get $block)
    (v128.bitselect (local.get $value) (array.get $array-blocks (local.get $blocks) (local.get $block))
      (call $packed-fringe-mask (local.get $first) (local.get $count) (local.get $shift)))))

;; Check the complete requested interval. A shortened grant must not hide
;; the bounds or layout miss that belongs to the ordinary scalar path.
(define-runtime-function $packed-fill-region
    (($blocks (ref $array-blocks)) ($first i32) ($count i32) ($scale i32) ($value v128)) ()
  (:locals ($shift i32) ($head i32) ($middle i32) ($tail i32))
  #@(local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
  #@(call $packed-region-parts (local.get $first) (local.get $count) (local.get $shift))
  #@(local.set $tail)
  #@(local.set $middle)
  #@(local.set $head)
  #@(local.set $value (call $packed-splat (local.get $scale) (local.get $value)))
  #@(if (local.get $head)
    (then (call $packed-write-fringe (local.get $blocks) (local.get $first) (local.get $head) (local.get $shift) (local.get $value))))
  #@(local.set $first (i32.add (local.get $first) (local.get $head)))
  #@(if (local.get $middle)
    (then (array.fill $array-blocks (local.get $blocks) (i32.shr_u (local.get $first) (local.get $shift))
      (local.get $value) (local.get $middle))))
  #@(if (local.get $tail)
    (then (call $packed-write-fringe (local.get $blocks)
      (i32.add (local.get $first) (i32.shl (local.get $middle) (local.get $shift)))
      (local.get $tail) (local.get $shift) (local.get $value)))))

;; Every IEEE word is a valid lane. Character storage requires Unicode scalars.
(defun wat-invalid-character-code (code)
  `(i32.or (i32.gt_u ,code (i32.const 1114111))
    (i32.lt_u (i32.sub ,code (i32.const 55296)) (i32.const 2048))))

(define-runtime-function $packed-invalid-characters (($value v128)) (v128)
  #@(v128.or
    (i32x4.gt_u (local.get $value) (i32x4.splat (i32.const 1114111)))
    (i32x4.lt_u (i32x4.sub (local.get $value) (i32x4.splat (i32.const 55296)))
      (i32x4.splat (i32.const 2048)))))

;; SINGLE-FLOAT EQL compares the promoted representation. NaN payloads
;; can change on promotion, so let the scalar reader perform that comparison.
(define-runtime-function $packed-scan-fallback-lanes (($kind i32) ($value v128)) (v128)
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (return_call $packed-invalid-characters (local.get $value))))
  #@(f32x4.ne (local.get $value) (local.get $value)))

(defun wat-packed-lane-equal (scale left right)
  (list (ecase scale (3 'i8x16.eq) (4 'i16x8.eq) (5 'i32x4.eq) (6 'i64x2.eq))
        left right))

;; An equality mask has every bit set in matching byte-sized and wider lanes.
;; Sub-byte lanes use only their low bit. Inversion is clipped to those same
;; marker bits before selection.
(define-runtime-function $packed-match-lanes (($scale i32) ($a v128) ($b v128) ($invert i32)) (v128)
  (:locals ($mask v128) ($bits v128) ($markers v128))
  #@(local.set $markers (i64x2.splat (i64.const -1)))
  #@(block $matched
    ,(runtime-wat-forms
      (loop for scale from 3 to 6 collect
        `(if (i32.eq (local.get $scale) (i32.const ,scale))
           (then (local.set $mask ,(wat-packed-lane-equal scale '(local.get $a) '(local.get $b)))
                 (br $matched)))))
    (local.set $bits (v128.xor (local.get $a) (local.get $b)))
    (if (i32.eq (local.get $scale) (i32.const 7))
      (then (local.set $mask (i64x2.splat (i64.sub (i64.const 0)
        (i64.extend_i32_u (i32.eqz (v128.any_true (local.get $bits))))))) (br $matched)))
    (if (local.get $scale)
      (then
        (local.set $bits (v128.or (local.get $bits) (i64x2.shr_u (local.get $bits) (i32.const 1))))
        (local.set $markers (i64x2.splat (i64.const 6148914691236517205)))
        (if (i32.eq (local.get $scale) (i32.const 2))
          (then
            (local.set $bits (v128.or (local.get $bits) (i64x2.shr_u (local.get $bits) (i32.const 2))))
            (local.set $markers (i64x2.splat (i64.const 1229782938247303441)))))))
    (local.set $mask (v128.andnot (local.get $markers) (local.get $bits))))
  #@(if (result v128) (local.get $invert)
    (then (v128.xor (local.get $mask) (local.get $markers))) (else (local.get $mask))))

;; Shift a block by a signed bit distance, zero-filling from outside the block.
;; For byte-sized lanes the first swizzle suffices. For sub-byte lanes each
;; output byte combines the high and low parts of two adjacent input bytes.
(define-runtime-function $packed-align-block (($value v128) ($shift i32)) (v128)
  (:locals ($indices v128) ($low v128) ($high v128) ($bits i32))
  #@(local.set $shift (i32.sub (i32.const 0) (local.get $shift)))
  #@(local.set $indices (i8x16.add
    (v128.const i8x16 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)
    (i8x16.splat (i32.shr_s (local.get $shift) (i32.const 3)))))
  #@(local.set $low (i8x16.swizzle (local.get $value) (local.get $indices)))
  #@(local.set $bits (i32.and (local.get $shift) (i32.const 7)))
  #@(if (i32.eqz (local.get $bits)) (then (return (local.get $low))))
  #@(local.set $high (i8x16.swizzle (local.get $value)
    (i8x16.add (local.get $indices) (i8x16.splat (i32.const 1)))))
  #@(v128.bitselect (i16x8.shr_u (local.get $low) (local.get $bits))
    (i16x8.shl (local.get $high) (i32.sub (i32.const 8) (local.get $bits)))
    (i8x16.splat (i32.shr_u (i32.const 255) (local.get $bits)))))

(define-runtime-function $packed-logical-lanes (($kind i32) ($scale i32)) (v128)
  (:locals ($width i32) ($low v128))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(local.set $width (select (i32.sub (i32.const 0) (local.get $width)) (local.get $width)
    (i32.lt_s (local.get $width) (i32.const 0))))
  #@(local.set $low (i64x2.splat (call $packed-low-word-mask (local.get $width))))
  #@(if (i32.eq (local.get $scale) (i32.const 7))
    (then (return (i64x2.replace_lane 1 (local.get $low)
      (call $packed-low-word-mask (i32.sub (local.get $width) (i32.const 64)))))))
  #@(return_call $packed-splat (local.get $scale) (local.get $low)))

;; NIL is an ordinary different-type EQL operand. Status 0 is a valid needle
;; with no equal lanes. Malformed or unchecked representations return -1.
(define-runtime-function $packed-eql-needle (($kind i32) ($item :nullable-object)) (v128 i32)
  (:locals ($tag i32) ($code i32) ($float f64) ($single f32))
  #@(block $malformed (block $absent
    (br_if $malformed (i32.eqz (call $lisp-value-p (local.get $item))))
    (local.set $tag (call $tag (local.get $item)))
    (if (i32.eq (local.get $kind) (i32.const 1))
      (then
        (br_if $absent (i32.ne (local.get $tag) (i32.const 16)))
        (local.set $code (call $value-n (local.get $item)))
        (br_if $malformed ,(wat-invalid-character-code '(local.get $code)))
        (return (i32x4.splat (local.get $code)) (i32.const 1))))
    (if (i32.or (i32.eq (local.get $kind) (i32.const 5)) (i32.eq (local.get $kind) (i32.const 7)))
      (then
        (br_if $absent (i32.ne (local.get $tag) (select (i32.const 3) (i32.const 4)
          (i32.eq (local.get $kind) (i32.const 7)))))
        (local.set $float (struct.get $obj $f (ref.cast (ref $obj) (local.get $item))))
        (if (i32.eq (local.get $kind) (i32.const 7))
          (then
            (br_if $malformed (f64.ne (local.get $float) (local.get $float)))
            (local.set $single (f32.demote_f64 (local.get $float)))
            (br_if $absent (i64.ne (i64.reinterpret_f64 (local.get $float))
              (i64.reinterpret_f64 (f64.promote_f32 (local.get $single)))))
            (return (f32x4.splat (local.get $single)) (i32.const 1))))
        (return (f64x2.splat (local.get $float)) (i32.const 1))))
    (br_if $absent (i32.ne (local.get $tag) (i32.const 1)))
    (return_call $array-integer-lane (local.get $kind) (local.get $item)))
    (return (i64x2.splat (i64.const 0)) (i32.const 0)))
  #@(i64x2.splat (i64.const 0))
  #@(i32.const -1))

(defconstant +packed-scan-invert+ 1)
(defconstant +packed-scan-reverse+ 2)
(defconstant +packed-scan-count+ 4)
(defconstant +packed-scan-numeric+ 8)
(defconstant +packed-scan-fold+ 16)
(defconstant +packed-scan-no-needle+ 32)
(defconstant +packed-scan-last+ 64)
(defconstant +scan-prefix+ 128)
(defconstant +scan-references+ 256)

(defun wat-packed-scan-flags (&key invert reverse count)
  (reduce (lambda (a b) `(i32.or ,a ,b))
          (remove nil
            (list invert (when reverse `(i32.shl ,reverse (i32.const 1)))
                  (when count `(i32.shl ,count (i32.const 2)))))))

(defun wat-packed-lanes-left (lane lanes reverse)
  `(select (i32.add (local.get ,lane) (i32.const 1))
     (i32.sub (local.get ,lanes) (local.get ,lane)) (local.get ,reverse)))

(defun wat-unsigned-min (left right)
  `(select ,left ,right (i32.lt_u ,left ,right)))

(define-runtime-function $packed-ascii-uppercase (($block v128)) (v128)
  #@(v128.andnot (local.get $block)
    (v128.and (i32x4.splat (i32.const 32)) (i32x4.lt_u
      (i32x4.sub (local.get $block) (i32x4.splat (i32.const 97)))
      (i32x4.splat (i32.const 26))))))

;; One bit per physical character lane. The first and last masks intersect
;; when the selected range fits in one block, in either traversal direction.
(define-runtime-function $packed-character-item-scan
    (($blocks (ref $array-blocks)) ($first i32) ($length i32) ($needle v128) ($flags i32)) (i32)
  (:locals ($block i32) ($end i32) ($last-index i32) ($step i32)
           ($active i32) ($end-mask i32) ($invert i32) ($count i32) ($last i32)
           ($highest i32) ($result i32) ($value v128) ($hits i32))
  #@(local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
  #@(local.set $result (select (i32.const 0) (i32.const -1) (local.get $count)))
  #@(if (i32.eqz (local.get $length)) (then (return (local.get $result))))
  #@(local.set $last-index (i32.sub (i32.add (local.get $first) (local.get $length)) (i32.const 1)))
  #@(local.set $block (i32.shr_u (local.get $first) (i32.const 2)))
  #@(local.set $end (i32.shr_u (local.get $last-index) (i32.const 2)))
  #@(local.set $active (i32.and (i32.const 15)
    (i32.shl (i32.const 15) (i32.and (local.get $first) (i32.const 3)))))
  #@(local.set $end-mask (i32.shr_u (i32.const 15)
    (i32.xor (i32.and (local.get $last-index) (i32.const 3)) (i32.const 3))))
  #@(local.set $step (i32.const 1))
  #@(if (i32.and (local.get $flags) (i32.const ,+packed-scan-reverse+))
    (then
      (local.get $block) (local.get $end) (local.set $block) (local.set $end)
      (local.get $active) (local.get $end-mask) (local.set $active) (local.set $end-mask)
      (local.set $step (i32.const -1))))
  #@(local.set $last (i32.and (local.get $flags) (i32.const ,+packed-scan-last+)))
  #@(local.set $highest (i32.and (local.get $flags) (i32.const ,(logior +packed-scan-reverse+ +packed-scan-last+))))
  #@(local.set $invert (select (i32.const 15) (i32.const 0)
    (i32.and (local.get $flags) (i32.const ,+packed-scan-invert+))))
  #@(block $done (loop $next
    (if (i32.eq (local.get $block) (local.get $end))
      (then (local.set $active (i32.and (local.get $active) (local.get $end-mask)))))
    (local.set $value (array.get $array-blocks (local.get $blocks) (local.get $block)))
    (local.set $hits (i32x4.bitmask (i32x4.eq (local.get $value) (local.get $needle))))
    ;; Equality to the validated needle proves validity for matching lanes.
    (if (i32.ne (local.get $hits) (i32.const 15))
      (then (if (i32.and (local.get $active)
        (i32x4.bitmask (call $packed-invalid-characters (local.get $value))))
        (then (return (i32.const -2))))))
    (local.set $hits (i32.and (local.get $active) (i32.xor (local.get $hits) (local.get $invert))))
    (if (local.get $hits)
      (then
        (if (local.get $count)
          (then (local.set $result (i32.add (local.get $result) (i32.popcnt (local.get $hits)))))
          (else
            (local.set $result (i32.sub (i32.add (i32.shl (local.get $block) (i32.const 2))
              (select (i32.sub (i32.const 31) (i32.clz (local.get $hits))) (i32.ctz (local.get $hits))
                (local.get $highest))) (local.get $first)))
            (br_if $done (i32.eqz (local.get $last)))))))
    (br_if $done (i32.eq (local.get $block) (local.get $end)))
    (local.set $block (i32.add (local.get $block) (local.get $step)))
    (local.set $active (i32.const 15))
    (br $next)))
  #@(local.get $result))

;; A complete block starting between physical boundaries uses two adjacent
;; blocks. Merge their contributing bits, then rotate the result right.
;; Prepare the constant phase once per region for both copying and scanning.
(defun wat-packed-rotation-setup (phase)
  (runtime-wat-sequence
    #@(local.set $residual (i32.shl ,phase (local.get $scale)))
    #@(local.set $phase-mask (call $packed-block-mask (i32.const 0) (local.get $residual)))
    #@(local.set $indices (v128.and (i8x16.splat (i32.const 15))
      (i8x16.add (v128.const i8x16 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)
        (i8x16.splat (i32.shr_u (local.get $residual) (i32.const 3))))))
    #@(local.set $residual (i32.and (local.get $residual) (i32.const 7)))))

(defun wat-packed-rotated-block (source result)
  (runtime-wat-sequence
    #@(local.set ,result (i8x16.swizzle
      (v128.bitselect (array.get $array-blocks (local.get ,source) (i32.add (local.get $src) (i32.const 1)))
        (array.get $array-blocks (local.get ,source) (local.get $src)) (local.get $phase-mask))
      (local.get $indices)))
    #@(if (local.get $residual)
      (then
        (local.set ,result (v128.or (i64x2.shr_u (local.get ,result) (local.get $residual))
          (i64x2.shl (i8x16.shuffle 8 9 10 11 12 13 14 15 0 1 2 3 4 5 6 7
            (local.get ,result) (local.get ,result))
            (i32.sub (i32.const 64) (local.get $residual)))))))))

;; Both regions have passed structural checks. A nonnegative result is an
;; offset into A or a count, -1 means no hit, and -2 replays the checked path.
;; A single NaN or invalid character in an observed block may follow a decisive
;; lane. Replaying preserves the order of matches and signals. The worker
;; holds the backing only while scheduling and callbacks are inert.
(define-runtime-function $packed-match-scan
    (($a (ref $array-blocks)) ($first i32) ($remaining i32) ($kind i32)
     ($b (ref null $array-blocks)) ($other-first i32) ($needle v128) ($flags i32)) (i32)
  (:locals ($scale i32) ($shift i32) ($lanes i32) ($lane-mask i32) ($cursor i32)
           ($offset i32) ($other-cursor i32) ($lane i32) ($other-lane i32)
           ($chunk i32) ($other-chunk i32) ($i i32)
           ($reverse i32) ($invert i32) ($count i32) ($last i32) ($result i32)
           ($validate i32) ($normalize i32) ($absent i32) ($numeric i32) ($fold i32)
           ($left v128) ($right v128) ($fringe v128) ($mask v128) ($logical v128)
           ($low i64) ($high i64) ($bits i32)
           ($whole-lane i32) ($step i32) ($src i32) ($phase i32)
           ($phase-mask v128) ($indices v128) ($residual i32) ($raw i32))
  #@(if (i32.and (i32.eq (local.get $kind) (i32.const 1)) (i32.and (ref.is_null (local.get $b))
    (i32.eqz (i32.and (local.get $flags) (i32.const ,(logior +packed-scan-no-needle+ +packed-scan-fold+ +packed-scan-numeric+))))))
    (then (return_call $packed-character-item-scan (local.get $a) (local.get $first)
      (local.get $remaining) (local.get $needle) (local.get $flags))))
  #@(local.set $invert (i32.and (local.get $flags) (i32.const ,+packed-scan-invert+)))
  #@(local.set $reverse (i32.and (local.get $flags) (i32.const ,+packed-scan-reverse+)))
  #@(local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
  #@(local.set $numeric (i32.and (local.get $flags) (i32.const ,+packed-scan-numeric+)))
  #@(local.set $fold (i32.and (local.get $flags) (i32.const ,+packed-scan-fold+)))
  #@(local.set $absent (i32.and (local.get $flags) (i32.const ,+packed-scan-no-needle+)))
  #@(local.set $last (i32.and (local.get $flags) (i32.const ,+packed-scan-last+)))
  #@(local.set $result (select (i32.const 0) (i32.const -1) (local.get $count)))
  #@(local.set $scale (call $array-kind-scale (local.get $kind)))
  #@(local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
  #@(local.set $lanes (i32.shl (i32.const 1) (local.get $shift)))
  #@(local.set $lane-mask (i32.sub (local.get $lanes) (i32.const 1)))
  #@(local.set $offset (i32.sub (local.get $other-first) (local.get $first)))
  #@(local.set $validate (i32.or (i32.eq (local.get $kind) (i32.const 1))
    (i32.eq (local.get $kind) (i32.const 7))))
  #@(if (i32.eqz (local.get $validate))
    (then
      (if (local.get $absent)
        (then
          (if (i32.eqz (local.get $remaining)) (then (return (local.get $result))))
          (if (i32.eqz (local.get $invert)) (then (return (local.get $result))))
          (return (select (local.get $remaining)
            (select (i32.sub (local.get $remaining) (i32.const 1)) (i32.const 0)
              (i32.or (local.get $reverse) (local.get $last)))
            (local.get $count)))))
      (if (i32.ne (local.get $kind) (i32.const 5))
        (then
          (local.set $logical (call $packed-logical-lanes (local.get $kind) (local.get $scale)))
          (local.set $normalize (v128.any_true (v128.not (local.get $logical))))))))
  #@(local.set $cursor (select
    (i32.sub (i32.add (local.get $first) (local.get $remaining)) (i32.const 1))
    (local.get $first) (local.get $reverse)))
  #@(local.set $whole-lane (i32.const -1))
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $b))) (i32.ge_u (local.get $remaining) (local.get $lanes)))
    (then
      (local.set $whole-lane (select (local.get $lane-mask) (i32.const 0) (local.get $reverse)))
      (local.set $step (select (i32.sub (i32.const 0) (local.get $lanes)) (local.get $lanes) (local.get $reverse)))
      (local.set $phase (i32.and (local.get $offset) (local.get $lane-mask)))
      (if (local.get $phase)
        (then ,(wat-packed-rotation-setup '(local.get $phase))))
      ;; Bit identity proves a match even with padding or character folding.
      ;; Numeric float equality must still compare NaNs and signed zeros.
      (local.set $raw (i32.and (i32.eqz (local.get $numeric))
        (i32.ne (i32.or (local.get $invert) (local.get $count)) (i32.const 0))))))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $remaining)))
    (local.set $lane (i32.and (local.get $cursor) (local.get $lane-mask)))
    (block $loaded
      (if (i32.and (i32.eq (local.get $lane) (local.get $whole-lane))
            (i32.ge_u (local.get $remaining) (local.get $lanes)))
        (then
          ;; A full A block covers a full logical B block. With nonzero
          ;; phase both physical B blocks must intersect that interval.
          (local.set $chunk (local.get $lanes))
          (loop $whole
            (local.set $left (array.get $array-blocks (local.get $a)
              (i32.shr_u (local.get $cursor) (local.get $shift))))
            (local.set $src (i32.shr_u (i32.add (local.get $offset)
              (i32.sub (local.get $cursor) (local.get $whole-lane))) (local.get $shift)))
            (if (local.get $phase)
              (then ,(wat-packed-rotated-block '$b '$right))
              (else (local.set $right (array.get $array-blocks (local.get $b) (local.get $src)))))
            (br_if $loaded (i32.eqz (local.get $raw)))
            (br_if $loaded (v128.any_true (v128.xor (local.get $left) (local.get $right))))
            ;; Equality permits validating just one copy. An identical
            ;; invalid character or single-float NaN still requires replay.
            (if (local.get $validate)
              (then (if (v128.any_true (call $packed-scan-fallback-lanes (local.get $kind) (local.get $left)))
                (then (return (i32.const -2))))))
            (if (i32.eqz (local.get $invert))
              (then (local.set $result (i32.add (local.get $result) (local.get $lanes)))))
            (local.set $cursor (i32.add (local.get $cursor) (local.get $step)))
            (local.set $remaining (i32.sub (local.get $remaining) (local.get $lanes)))
            (br_if $whole (i32.ge_u (local.get $remaining) (local.get $lanes)))
            (br $next))))
      (local.set $chunk ,(wat-packed-lanes-left '$lane '$lanes '$reverse))
      (local.set $right (local.get $needle))
      (if (i32.eqz (ref.is_null (local.get $b)))
        (then
          (local.set $other-cursor (i32.add (local.get $cursor) (local.get $offset)))
          (local.set $right (array.get $array-blocks (local.get $b)
            (i32.shr_u (local.get $other-cursor) (local.get $shift))))
          (local.set $other-lane (i32.and (local.get $other-cursor) (local.get $lane-mask)))
          (if (i32.ne (local.get $lane) (local.get $other-lane))
            (then
              (local.set $other-chunk ,(wat-packed-lanes-left '$other-lane '$lanes '$reverse))
              (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $other-chunk)))
              (local.set $right (call $packed-align-block (local.get $right)
                (i32.shl (i32.sub (local.get $lane) (local.get $other-lane)) (local.get $scale))))))))
      (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $remaining)))
      (local.set $left (array.get $array-blocks (local.get $a)
        (i32.shr_u (local.get $cursor) (local.get $shift)))))
    (local.set $i (i32.and (local.get $cursor) (i32.xor (local.get $lane-mask) (i32.const -1))))
    (local.set $fringe (if (result v128) (i32.eq (local.get $chunk) (local.get $lanes))
      (then (i64x2.splat (i64.const -1)))
      (else (call $packed-fringe-mask
        (select (i32.sub (i32.add (local.get $lane) (i32.const 1)) (local.get $chunk))
          (local.get $lane) (local.get $reverse))
        (local.get $chunk) (local.get $shift)))))
    (block $ready
      (block $replay
        (if (local.get $validate)
          (then
            (local.set $mask (call $packed-scan-fallback-lanes (local.get $kind) (local.get $left)))
            (if (i32.eqz (ref.is_null (local.get $b)))
              (then (local.set $mask (v128.or (local.get $mask)
                (call $packed-scan-fallback-lanes (local.get $kind) (local.get $right))))))
            (br_if $replay (v128.any_true (v128.and (local.get $mask) (local.get $fringe))))))
        (if (local.get $normalize)
          (then
            (local.set $left (v128.and (local.get $left) (local.get $logical)))
            (local.set $right (v128.and (local.get $right) (local.get $logical)))))
        (if (local.get $fold)
          (then
            (br_if $replay (v128.any_true (v128.and (local.get $fringe) (v128.andnot
              (i32x4.gt_u (v128.or (local.get $left) (local.get $right)) (i32x4.splat (i32.const 127)))
              (i32x4.eq (local.get $left) (local.get $right))))))
            (local.set $left (call $packed-ascii-uppercase (local.get $left)))
            (local.set $right (call $packed-ascii-uppercase (local.get $right)))))
        (br $ready))
      ;; A hit in the first physical fragment may precede a later reason
      ;; for replay. Retry split at that boundary before entering Lisp.
      (if (i32.and (i32.ne (local.get $phase) (i32.const 0))
            (i32.eq (local.get $chunk) (local.get $lanes)))
        (then (local.set $whole-lane (i32.const -1)) (br $next)))
      (return (i32.const -2)))
    (local.set $mask (if (result v128) (local.get $absent)
      (then (i32x4.splat (i32.sub (i32.const 0) (local.get $invert))))
      (else (if (result v128) (local.get $numeric)
        (then (if (result v128) (i32.eq (local.get $scale) (i32.const 5))
          (then (f32x4.ne (local.get $left) (local.get $right)))
          (else (f64x2.ne (local.get $left) (local.get $right)))))
        (else (call $packed-match-lanes (local.get $scale) (local.get $left) (local.get $right)
          (local.get $invert)))))))
    (local.set $mask (v128.and (local.get $mask) (local.get $fringe)))
    (if (v128.any_true (local.get $mask))
      (then
        (local.set $low (i64x2.extract_lane 0 (local.get $mask)))
        (local.set $high (i64x2.extract_lane 1 (local.get $mask)))
        (if (local.get $count)
          (then (local.set $result (i32.add (local.get $result) (i32.shr_u
            (i32.wrap_i64 (i64.add (i64.popcnt (local.get $low)) (i64.popcnt (local.get $high))))
            (select (local.get $scale) (i32.const 0) (i32.ge_u (local.get $scale) (i32.const 3)))))))
          (else
            (local.set $bits (if (result i32) (i32.or (local.get $reverse) (local.get $last))
              (then (i32.sub (i32.const 127) (i32.wrap_i64 (select (i64.clz (local.get $high))
                (i64.add (i64.const 64) (i64.clz (local.get $low))) (i64.ne (local.get $high) (i64.const 0))))))
              (else (i32.wrap_i64 (select (i64.ctz (local.get $low))
                (i64.add (i64.const 64) (i64.ctz (local.get $high))) (i64.ne (local.get $low) (i64.const 0)))))))
            (local.set $result (i32.sub (i32.add (local.get $i) (i32.shr_u (local.get $bits) (local.get $scale)))
              (local.get $first)))
            (if (i32.eqz (local.get $last)) (then (return (local.get $result))))))))
    (local.set $remaining (i32.sub (local.get $remaining) (local.get $chunk)))
    (local.set $cursor (select (i32.sub (local.get $cursor) (local.get $chunk))
      (i32.add (local.get $cursor) (local.get $chunk)) (local.get $reverse)))
    (br $next)))
  #@(local.get $result))

;; A held identity operand has already passed physical validation. In this
;; read-only strip an identical reference, or the preceding validated miss,
;; is still valid. Keep neither witness across an observable boundary.
;; Count raw equalities without branching on their outcome. Negation then
;; subtracts that count from the number of visits.
(define-runtime-function $vector-identity-scan
    (($data (ref $vector)) ($start i32) ($n i32) ($step i32)
     ($item :nullable-object) ($flags i32)) (i32)
  (:locals ($x :nullable-object) ($prior :nullable-object) ($equal i32)
           ($count i32) ($invert i32) ($result i32) ($i i32))
  #@(local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
  #@(local.set $invert (i32.and (local.get $flags) (i32.const ,+packed-scan-invert+)))
  #@(local.set $result (select (i32.const 0) (i32.const -1) (local.get $count)))
  #@(block $unknown
    (block $done (loop $next
      (br_if $done (i32.eq (local.get $i) (local.get $n)))
      (local.set $x (array.get $vector (local.get $data) (local.get $start)))
      (local.set $equal (ref.eq (local.get $x) (local.get $item)))
      (if (i32.eqz (i32.or (local.get $equal) (ref.eq (local.get $x) (local.get $prior))))
        (then
          (br_if $unknown (i32.eqz (call $lisp-value-p (local.get $x))))
          (local.set $prior (local.get $x))))
      (if (local.get $count)
        (then (local.set $result (i32.add (local.get $result) (local.get $equal))))
        (else
          (if (i32.xor (local.get $equal) (local.get $invert))
            (then
              (local.set $result (local.get $i))
              (br_if $done (i32.eqz (i32.and (local.get $flags) (i32.const ,+packed-scan-last+))))))))
      (local.set $start (i32.add (local.get $start) (local.get $step)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br $next)))
    (return (select (i32.sub (local.get $n) (local.get $result)) (local.get $result)
      (i32.and (i32.ne (local.get $count) (i32.const 0)) (local.get $invert)))))
  #@(select (local.get $i) (i32.const -2) (i32.and (local.get $flags) (i32.const ,+scan-prefix+))))

;; A reference scan has the same result and sentinel values as the packed
;; scan, with positions measured in visits from the iteration's first read.
;; The owner proved all addresses for this grant. Validate each selected
;; slot even for identity tests. An uncertain comparison ends a compiler
;; prefix immediately before the observation, or replays a sequence strip.
;; OTHER is the first position of a second window, or -1 for a held ITEM.
(define-runtime-function $vector-item-scan
    (($data (ref $vector)) ($start i32) ($n i32) ($step i32)
     ($other i32) ($item :nullable-object) ($op i32) ($flags i32)) (i32)
  (:locals ($x :nullable-object) ($y :nullable-object) ($i i32) ($test i32)
           ($kind i32) ($left i32) ($right i32) ($result i32) ($count i32))
  #@(local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
  #@(local.set $result (select (i32.const 0) (i32.const -1) (local.get $count)))
  #@(block $unknown
    (if (i32.lt_s (local.get $other) (i32.const 0))
      (then
        (br_if $unknown (i32.eqz (call $lisp-value-p (local.get $item))))
        (local.set $y (local.get $item))
        ;; An invariant EQL operand outside numbers and characters makes
        ;; every comparison an identity test, even on a mixed vector.
        (if (i32.eq (local.get $op) (i32.const 1))
          (then
            (local.set $kind (call $tag (local.get $y)))
            (if (i32.and (i32.gt_u (i32.sub (local.get $kind) (i32.const 1)) (i32.const 4))
                         (i32.ne (local.get $kind) (i32.const 16)))
              (then (local.set $op (i32.const 2))))))
        (if (i32.eq (local.get $op) (i32.const 2))
          (then (return_call $vector-identity-scan (local.get $data)
            (local.get $start) (local.get $n) (local.get $step) (local.get $y) (local.get $flags))))))
    (block $done (loop $next
      (br_if $done (i32.eq (local.get $i) (local.get $n)))
      (local.set $x (array.get $vector (local.get $data) (local.get $start)))
      (br_if $unknown (i32.eqz (call $lisp-value-p (local.get $x))))
      (if (i32.ge_s (local.get $other) (i32.const 0))
        (then
          (local.set $y (array.get $vector (local.get $data) (local.get $other)))
          (br_if $unknown (i32.eqz (call $lisp-value-p (local.get $y))))
          (local.set $other (i32.add (local.get $other) (local.get $step)))))
      (block $tested
        (if (i32.le_u (local.get $op) (i32.const 2))
          (then
            (local.set $test (ref.eq (local.get $x) (local.get $y)))
            (br_if $tested (i32.or (local.get $test) (i32.eq (local.get $op) (i32.const 2))))
            (br_if $tested ,(wat-i31-pair-p '$x '$y))
            (local.set $kind (call $tag (local.get $x)))
            (br_if $tested (i32.ne (local.get $kind) (call $tag (local.get $y))))
            ;; Arbitrary-precision, ratio and complex comparisons can
            ;; service or signal. Their original checked call owns that.
            (br_if $unknown (i32.or (i32.le_u (i32.sub (local.get $kind) (i32.const 1)) (i32.const 1))
                                    (i32.eq (local.get $kind) (i32.const 5))))
            (local.set $test (call $eql-same-tag (local.get $x) (local.get $y) (local.get $kind)))
            (br $tested)))
        (if (i32.le_u (local.get $op) (i32.const 5))
          (then
            (br_if $unknown (i32.eqz ,(wat-i31-pair-p '$x '$y)))
            (local.set $left (i31.get_s (ref.cast (ref i31) (local.get $x))))
            (local.set $right (i31.get_s (ref.cast (ref i31) (local.get $y))))
            (local.set $test (select (i32.eq (local.get $left) (local.get $right))
              (select (i32.lt_s (local.get $left) (local.get $right)) (i32.gt_s (local.get $left) (local.get $right))
                (i32.eq (local.get $op) (i32.const 4))) (i32.eq (local.get $op) (i32.const 3))))
            (br $tested)))
        (if (i32.eq (local.get $op) (i32.const 9))
          (then
            (br_if $unknown (i32.eqz (ref.test (ref i31) (local.get $x))))
            (local.set $test (i32.and (i31.get_u (ref.cast (ref i31) (local.get $x))) (i32.const 1)))
            (br $tested)))
        ;; The tag normalizes every integer representation. VECTORP and
        ;; STRINGP also need rank and element kind from the live descriptor.
        (if (i32.ge_u (local.get $op) (i32.const 10))
          (then
            (if (i32.lt_u (local.get $op) (i32.const 14))
              (then
                (local.set $test (i32.eq (call $tag (local.get $x))
                  (select (select (i32.const 1) (i32.const 16) (i32.eq (local.get $op) (i32.const 10)))
                    (select (i32.const 8) (i32.const 34) (i32.eq (local.get $op) (i32.const 12)))
                    (i32.lt_u (local.get $op) (i32.const 12)))))
                (br $tested)))
            (if (i32.eq (local.get $op) (i32.const 14))
              (then (local.set $test (call $vectorp-native (local.get $x))) (br $tested)))
            ;; ARRAY-KIND can signal on a malformed header. Defer that
            ;; observation to the ordinary iteration in source order.
            (if (ref.test (ref $array) (local.get $x))
              (then (br_if $unknown (i32.gt_u (call $array-flags-kind (call $value-n (local.get $x)))
                (i32.const 38)))))
            (local.set $test (call $stringp-native (local.get $x)))
            (br $tested)))
        (local.set $test (ref.test (ref $cons) (local.get $x)))
        (br_if $tested (i32.eq (local.get $op) (i32.const 6)))
        (if (i32.eq (local.get $op) (i32.const 7))
          (then (local.set $test (i32.eq (call $tag (local.get $x)) (i32.const 6)))))
        (local.set $test (i32.or (local.get $test) (ref.is_null (local.get $x)))))
      (if (i32.xor (local.get $test) (i32.and (local.get $flags) (i32.const ,+packed-scan-invert+)))
        (then
          (if (local.get $count)
            (then (local.set $result (i32.add (local.get $result) (i32.const 1))))
            (else
              (local.set $result (local.get $i))
              (br_if $done (i32.eqz (i32.and (local.get $flags) (i32.const ,+packed-scan-last+))))))))
      (local.set $start (i32.add (local.get $start) (local.get $step)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br $next)))
    (return (local.get $result)))
  #@(select (local.get $i) (i32.const -2) (i32.and (local.get $flags) (i32.const ,+scan-prefix+))))

(define-runtime-function $try-packed-item-scan
    (($item :nullable-object) ($sequence :nullable-object) ($first i32) ($stop i32)
     ($flags i32) ($character-only i32)) (i32)
  #@(if (i32.eqz (call $packed-bulk-inert-p)) (then (return (i32.const -2))))
  #@(return_call $packed-item-strip (local.get $item) (local.get $sequence) (local.get $first)
    (local.get $stop) (local.get $flags) (local.get $character-only)))

(define-runtime-function $packed-held-scan
    (($item :nullable-object) ($data (ref $array-blocks)) ($start i32) ($count i32)
     ($kind i32) ($flags i32) ($character-only i32)) (i32)
  (:locals ($status i32) ($needle v128))
  #@(block $miss
    (br_if $miss (i32.and (local.get $character-only) (i32.ne (local.get $kind) (i32.const 1))))
    (call $packed-eql-needle (local.get $kind) (local.get $item))
    (local.set $status) (local.set $needle)
    (br_if $miss (i32.lt_s (local.get $status) (i32.const 0)))
    (if (i32.eqz (local.get $status))
      (then
        (br_if $miss (local.get $character-only))
        (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-no-needle+)))))
    (return_call $packed-match-scan (local.get $data)
      (local.get $start) (local.get $count) (local.get $kind) (ref.null $array-blocks)
      (local.get $start) (call $packed-splat (call $array-kind-scale (local.get $kind)) (local.get $needle))
      (local.get $flags)))
  #@(i32.const -2))

(define-runtime-function $packed-item-strip
    (($item :nullable-object) ($sequence :nullable-object) ($first i32) ($stop i32)
     ($flags i32) ($character-only i32)) (i32)
  (:locals ($data :nullable-object) ($start i32) ($kind i32) ($reverse i32)
           ($result i32) ($count i32))
  #@(block $miss
    (local.set $count (i32.sub (local.get $stop) (local.get $first)))
    (call $array-region (local.get $sequence) (local.get $first) (local.get $count) (i32.const 1))
    (local.set $kind) (local.set $start) (local.set $data)
    (br_if $miss (ref.is_null (local.get $data)))
    (if (i32.eqz (local.get $kind))
      (then
        ;; Only the canonical EQL strip family admits reference storage.
        ;; Other callers use a successful probe to authorize packed edits.
        (br_if $miss (local.get $character-only))
        (br_if $miss (i32.eqz (i32.and (local.get $flags) (i32.const ,+scan-references+))))
        (local.set $reverse (i32.and (local.get $flags) (i32.const ,+packed-scan-reverse+)))
        (if (local.get $reverse)
          (then (local.set $start (i32.add (local.get $start) (i32.sub (local.get $count) (i32.const 1))))))
        (local.set $result (call $vector-item-scan (ref.cast (ref $vector) (local.get $data))
          (local.get $start) (local.get $count) (select (i32.const -1) (i32.const 1) (local.get $reverse))
          (i32.const -1) (local.get $item) (i32.const 1) (local.get $flags)))
        (if (i32.or (i32.lt_s (local.get $result) (i32.const 0))
                    (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
          (then (return (local.get $result))))
        (return (select (i32.sub (i32.sub (local.get $stop) (i32.const 1)) (local.get $result))
                        (i32.add (local.get $first) (local.get $result)) (local.get $reverse)))))
    (local.set $result (call $packed-held-scan (local.get $item) (ref.cast (ref $array-blocks) (local.get $data))
      (local.get $start) (local.get $count) (local.get $kind) (local.get $flags) (local.get $character-only)))
    (return (select (i32.add (local.get $first) (local.get $result)) (local.get $result)
      (i32.and (i32.ge_s (local.get $result) (i32.const 0))
        (i32.eqz (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))))))
  #@(i32.const -2))

;; Scan in the caller's direction. LAST inspects every candidate in forward
;; order and retains the latest one. A failed strip returns to checked Lisp,
;; which distinguishes a decisive earlier match from a malformed later lane.
(define-runtime-function $packed-item-scan-strips
    (($item :nullable-object) ($sequence :nullable-object) ($first i32) ($stop i32)
     ($flags i32) ($character-only i32) ($capture i32) ($pattern :nullable-object) ($anchor i32))
    (:nullable-object i32)
  (:locals ($strip i32) ($start i32) ($end i32) ($hit i32) ($result i32) ($reverse i32) ($count i32) ($value :nullable-object))
  #@(local.set $reverse (i32.and (local.get $flags) (i32.const ,+packed-scan-reverse+)))
  #@(local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
  #@(local.set $result (select (i32.const 0) (i32.const -1) (local.get $count)))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $first) (local.get $stop)))
    (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $stop) (local.get $first)) (i32.const 1)))
    (if (i32.eqz (local.get $strip)) (then (return (ref.null eq) (i32.const -2))))
    ;; Generic SEARCH retains a live list cursor or logical array index.
    ;; Read the actual anchor again after any service.
    (if (i32.eqz (ref.is_null (local.get $pattern)))
      (then
        (if (ref.test (ref $cons) (local.get $pattern))
          (then (local.set $item (call $car (local.get $pattern))))
          (else
            (call $array-region (local.get $pattern) (local.get $anchor) (i32.const 1) (i32.const 1))
            (drop) (drop)
            (if (ref.is_null) (then (return (ref.null eq) (i32.const -2))))
            (local.set $item (call $array-raw-element (local.get $pattern) (local.get $anchor)
              (ref.null eq) (i32.const 0)))))))
    (local.set $start (select (i32.sub (local.get $stop) (local.get $strip)) (local.get $first) (local.get $reverse)))
    (local.set $end (i32.add (local.get $start) (local.get $strip)))
    (local.set $hit (call $packed-item-strip (local.get $item) (local.get $sequence)
      (local.get $start) (local.get $end)
      (i32.or (local.get $flags) (i32.const ,+scan-references+)) (local.get $character-only)))
    (if (i32.eq (local.get $hit) (i32.const -2)) (then (return (ref.null eq) (local.get $hit))))
    (block $advance
      (if (local.get $count)
        (then (local.set $result (i32.add (local.get $result) (local.get $hit))) (br $advance)))
      (br_if $advance (i32.lt_s (local.get $hit) (i32.const 0)))
      (local.set $result (local.get $hit))
      (br_if $advance (i32.and (local.get $flags) (i32.const ,+packed-scan-last+)))
      ;; FIND captures the element before completion can service a peer
      ;; that writes to this slot.
      (if (local.get $capture)
        (then (local.set $value (call $array-raw-element (local.get $sequence) (local.get $hit)
          (ref.null eq) (i32.const 0)))))
      (call $sequence-strip-complete
        (select (i32.sub (local.get $end) (local.get $hit))
          (i32.add (i32.sub (local.get $hit) (local.get $start)) (i32.const 1)) (local.get $reverse))
        (i32.const 1))
      (return (local.get $value) (local.get $hit)))
    (call $sequence-strip-complete (local.get $strip) (i32.const 1))
    (if (local.get $reverse) (then (local.set $stop (local.get $start))) (else (local.set $first (local.get $end))))
    (br $next)))
  #@(ref.null eq) #@(local.get $result))

(define-runtime-function $try-packed-compare
    (($a :nullable-object) ($b :nullable-object) ($first i32) ($other-first i32)
     ($count i32) ($active i32) ($flags i32) ($fold i32) ($character-only i32)) (i32)
  (:locals ($a-blocks (ref null $array-blocks)) ($b-blocks (ref null $array-blocks))
           ($kind i32) ($b-kind i32) ($a-start i32) ($b-start i32))
  #@(block $miss
    (call $packed-region (local.get $a) (local.get $first) (local.get $count) (local.get $active))
    (local.set $kind) (local.set $a-start) (local.set $a-blocks)
    (br_if $miss (ref.is_null (local.get $a-blocks)))
    (br_if $miss (i32.and (local.get $character-only) (i32.ne (local.get $kind) (i32.const 1))))
    (call $packed-region (local.get $b) (local.get $other-first) (local.get $count) (local.get $active))
    (local.set $b-kind) (local.set $b-start) (local.set $b-blocks)
    (br_if $miss (i32.ne (local.get $kind) (local.get $b-kind)))
    (if (local.get $fold)
      (then
        (if (i32.eq (local.get $kind) (i32.const 1))
          (then (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-fold+))))
          (else
            (if (i32.or (i32.eq (local.get $kind) (i32.const 5)) (i32.eq (local.get $kind) (i32.const 7)))
              (then (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-numeric+)))))))))
    (return_call $packed-match-scan (ref.as_non_null (local.get $a-blocks))
      (local.get $a-start) (local.get $count) (local.get $kind) (local.get $b-blocks)
      (local.get $b-start) (i64x2.splat (i64.const 0)) (local.get $flags)))
  #@(i32.const -2))

;; Separate the logical cursor from each pair of physical views. Return
;; (completed, -2) for checked continuation or (ordering, hit-offset/-1).
;; ORDER is requested only for flat string relations, where the actual
;; decisive character codes must be captured before a peer can write.
(define-runtime-function $packed-compare-strips
    (($a :nullable-object) ($b :nullable-object) ($first i32) ($other-first i32)
     ($count i32) ($active i32) ($flags i32) ($fold i32) ($character-only i32) ($order i32)) (i32 i32)
  (:locals ($done i32) ($strip i32) ($offset i32) ($hit i32) ($reverse i32)
           ($left i32) ($right i32) ($comparison i32))
  #@(local.set $reverse (i32.and (local.get $flags) (i32.const ,+packed-scan-reverse+)))
  #@(block $end (loop $next
    (br_if $end (i32.eq (local.get $done) (local.get $count)))
    (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $count) (local.get $done)) (i32.const 2)))
    (if (i32.eqz (local.get $strip)) (then (return (local.get $done) (i32.const -2))))
    (local.set $offset (select (i32.sub (i32.sub (local.get $count) (local.get $done)) (local.get $strip))
      (local.get $done) (local.get $reverse)))
    (local.set $hit (call $try-packed-compare (local.get $a) (local.get $b)
      (i32.add (local.get $first) (local.get $offset)) (i32.add (local.get $other-first) (local.get $offset))
      (local.get $strip) (local.get $active) (local.get $flags) (local.get $fold) (local.get $character-only)))
    (if (i32.eq (local.get $hit) (i32.const -2)) (then (return (local.get $done) (local.get $hit))))
    (if (i32.ge_s (local.get $hit) (i32.const 0))
      (then
        (local.set $offset (i32.add (local.get $offset) (local.get $hit)))
        (if (local.get $order)
          (then
            (local.set $left (call $simple-string-code (local.get $a) (i32.add (local.get $first) (local.get $offset))))
            (local.set $right (call $simple-string-code (local.get $b) (i32.add (local.get $other-first) (local.get $offset))))
            (if (local.get $fold)
              (then (local.set $left (call $string-upcase-code (local.get $left)))
                    (local.set $right (call $string-upcase-code (local.get $right)))))
            (local.set $comparison (i32.sub (i32.gt_u (local.get $left) (local.get $right))
                                           (i32.lt_u (local.get $left) (local.get $right))))))
        (call $sequence-strip-complete
          (select (i32.sub (local.get $strip) (local.get $hit)) (i32.add (local.get $hit) (i32.const 1))
            (local.get $reverse)) (i32.const 2))
        (return (local.get $comparison) (local.get $offset))))
    (local.set $done (i32.add (local.get $done) (local.get $strip)))
    (call $sequence-strip-complete (local.get $strip) (i32.const 2))
    (br $next)))
  #@(i32.const 0) #@(i32.const -1))

(define-runtime-function $packed-payload-valid-p
    (($blocks (ref $array-blocks)) ($first i32) ($count i32) ($kind i32) ($shift i32)) (i32)
  (:locals ($lanes i32) ($edge i32) ($invalid v128))
  #@(if (i32.ne (local.get $kind) (i32.const 1))
    (then (return (i32.const 1))))
  #@(local.set $lanes (i32.shl (i32.const 1) (local.get $shift)))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $count)))
    (local.set $edge (i32.sub (local.get $lanes)
      (i32.and (local.get $first) (i32.sub (local.get $lanes) (i32.const 1)))))
    (local.set $edge (select (local.get $count) (local.get $edge)
      (i32.lt_u (local.get $count) (local.get $edge))))
    (local.set $invalid (call $packed-invalid-characters
      (array.get $array-blocks (local.get $blocks) (i32.shr_u (local.get $first) (local.get $shift)))))
    (if (v128.any_true (local.get $invalid))
      (then
        (if (i32.ne (local.get $edge) (local.get $lanes))
          (then (local.set $invalid (v128.and (local.get $invalid)
            (call $packed-fringe-mask (local.get $first) (local.get $edge) (local.get $shift))))))
        (if (v128.any_true (local.get $invalid)) (then (return (i32.const 0))))))
    (local.set $first (i32.add (local.get $first) (local.get $edge)))
    (local.set $count (i32.sub (local.get $count) (local.get $edge)))
    (br $next)))
  #@(i32.const 1))

(define-runtime-function $packed-copy-fringe
    (($target (ref $array-blocks)) ($source (ref $array-blocks))
     ($first i32) ($from i32) ($count i32) ($shift i32)) ()
  #@(if (local.get $count)
    (then (call $packed-write-fringe (local.get $target) (local.get $first) (local.get $count) (local.get $shift)
      (array.get $array-blocks (local.get $source) (i32.shr_u (local.get $from) (local.get $shift)))))))

;; Visit both fringes and the complete destination blocks in physical move order.
(define-runtime-function $packed-copy-shifted-region
    (($target (ref $array-blocks)) ($source (ref $array-blocks))
     ($first i32) ($from i32) ($count i32) ($shift i32) ($reverse i32)) ()
  (:locals ($scale i32) ($lanes i32) ($lane-mask i32) ($offset i32)
           ($cursor i32) ($other-cursor i32) ($lane i32) ($other-lane i32)
           ($chunk i32) ($other-chunk i32) ($block v128)
           ($head i32) ($tail i32) ($end i32) ($edge i32) ($middle i32)
           ($src i32) ($dst i32) ($step i32) ($residual i32) ($phase-mask v128) ($indices v128))
  #@(local.set $scale (i32.sub (i32.const 7) (local.get $shift)))
  #@(local.set $lanes (i32.shl (i32.const 1) (local.get $shift)))
  #@(local.set $lane-mask (i32.sub (local.get $lanes) (i32.const 1)))
  ;; A short edge fits the ordinary shifted worker; it never enters this branch.
  #@(if (i32.ge_u (local.get $count) (i32.shl (local.get $lanes) (i32.const 1)))
    (then
      (call $packed-region-parts (local.get $first) (local.get $count) (local.get $shift))
      (local.set $tail) (local.set $middle) (local.set $head)
      (local.set $end (i32.sub (local.get $count) (local.get $tail)))
      (local.set $edge (select (local.get $end) (i32.const 0) (local.get $reverse)))
      (call $packed-copy-shifted-region (local.get $target) (local.get $source)
        (i32.add (local.get $first) (local.get $edge)) (i32.add (local.get $from) (local.get $edge))
        (select (local.get $tail) (local.get $head) (local.get $reverse)) (local.get $shift) (local.get $reverse))
      (local.set $dst (i32.shr_u (i32.add (local.get $first) (local.get $head)) (local.get $shift)))
      (local.set $src (i32.add (local.get $from) (local.get $head)))
      ,(wat-packed-rotation-setup '(i32.and (local.get $src) (local.get $lane-mask)))
      (local.set $src (i32.shr_u (local.get $src) (local.get $shift)))
      (local.set $step (select (i32.const -1) (i32.const 1) (local.get $reverse)))
      (if (local.get $reverse)
        (then
          (local.set $dst (i32.add (local.get $dst) (i32.sub (local.get $middle) (i32.const 1))))
          (local.set $src (i32.add (local.get $src) (i32.sub (local.get $middle) (i32.const 1))))))
      (loop $whole
        ,(wat-packed-rotated-block '$source '$block)
        (array.set $array-blocks (local.get $target) (local.get $dst) (local.get $block))
        (local.set $dst (i32.add (local.get $dst) (local.get $step)))
        (local.set $src (i32.add (local.get $src) (local.get $step)))
        (br_if $whole (local.tee $middle (i32.sub (local.get $middle) (i32.const 1)))))
      (local.set $edge (i32.sub (local.get $end) (local.get $edge)))
      (return_call $packed-copy-shifted-region (local.get $target) (local.get $source)
        (i32.add (local.get $first) (local.get $edge)) (i32.add (local.get $from) (local.get $edge))
        (select (local.get $head) (local.get $tail) (local.get $reverse)) (local.get $shift) (local.get $reverse))))
  #@(local.set $offset (i32.sub (local.get $from) (local.get $first)))
  #@(local.set $cursor (select (i32.sub (i32.add (local.get $first) (local.get $count)) (i32.const 1))
    (local.get $first) (local.get $reverse)))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $count)))
    (local.set $other-cursor (i32.add (local.get $cursor) (local.get $offset)))
    (local.set $lane (i32.and (local.get $cursor) (local.get $lane-mask)))
    (local.set $other-lane (i32.and (local.get $other-cursor) (local.get $lane-mask)))
    (local.set $chunk ,(wat-packed-lanes-left '$lane '$lanes '$reverse))
    (local.set $other-chunk ,(wat-packed-lanes-left '$other-lane '$lanes '$reverse))
    (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $other-chunk)))
    (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $count)))
    (local.set $block (call $packed-align-block
      (array.get $array-blocks (local.get $source) (i32.shr_u (local.get $other-cursor) (local.get $shift)))
      (i32.shl (i32.sub (local.get $lane) (local.get $other-lane)) (local.get $scale))))
    (call $packed-write-fringe (local.get $target)
      (select (i32.sub (i32.add (local.get $cursor) (i32.const 1)) (local.get $chunk))
        (local.get $cursor) (local.get $reverse))
      (local.get $chunk) (local.get $shift) (local.get $block))
    (local.set $count (i32.sub (local.get $count) (local.get $chunk)))
    (local.set $cursor (select (i32.sub (local.get $cursor) (local.get $chunk))
      (i32.add (local.get $cursor) (local.get $chunk)) (local.get $reverse)))
    (br $next))))

;; With equal phase the head and tail each come from one source block.
;; Copy a trailing overlap tail-first so the interior copy cannot overwrite
;; lanes the tail still needs. Whole-block ARRAY.COPY owns interior overlap.
(define-runtime-function $packed-copy-region
    (($target (ref $array-blocks)) ($source (ref $array-blocks))
     ($first i32) ($from i32) ($count i32) ($shift i32)) ()
  (:locals ($head i32) ($middle i32) ($tail i32) ($end i32) ($edge i32) ($reverse i32))
  #@(local.set $reverse (i32.and (ref.eq (local.get $target) (local.get $source))
    (i32.gt_u (local.get $first) (local.get $from))))
  #@(if (i32.eqz (call $packed-same-phase-p (local.get $first) (local.get $from) (local.get $shift)))
    (then (return_call $packed-copy-shifted-region (local.get $target) (local.get $source)
      (local.get $first) (local.get $from) (local.get $count) (local.get $shift) (local.get $reverse))))
  #@(call $packed-region-parts (local.get $first) (local.get $count) (local.get $shift))
  #@(local.set $tail)
  #@(local.set $middle)
  #@(local.set $head)
  #@(local.set $end (i32.sub (local.get $count) (local.get $tail)))
  #@(local.set $edge (select (local.get $end) (i32.const 0) (local.get $reverse)))
  #@(call $packed-copy-fringe (local.get $target) (local.get $source)
    (i32.add (local.get $first) (local.get $edge)) (i32.add (local.get $from) (local.get $edge))
    (select (local.get $tail) (local.get $head) (local.get $reverse)) (local.get $shift))
  #@(if (local.get $middle)
    (then (array.copy $array-blocks $array-blocks
      (local.get $target) (i32.shr_u (i32.add (local.get $first) (local.get $head)) (local.get $shift))
      (local.get $source) (i32.shr_u (i32.add (local.get $from) (local.get $head)) (local.get $shift))
      (local.get $middle))))
  #@(local.set $edge (i32.sub (local.get $end) (local.get $edge)))
  #@(call $packed-copy-fringe (local.get $target) (local.get $source)
    (i32.add (local.get $first) (local.get $edge)) (i32.add (local.get $from) (local.get $edge))
    (select (local.get $head) (local.get $tail) (local.get $reverse)) (local.get $shift)))

(define-runtime-function $packed-same-phase-p (($first i32) ($from i32) ($shift i32)) (i32)
  #@(i32.eqz (i32.and (i32.xor (local.get $first) (local.get $from))
    (i32.sub (i32.shl (i32.const 1) (local.get $shift)) (i32.const 1)))))

;; Admit top-level headers before a raw read falls back to general AREF.
(define-runtime-function $array-check-raw-read-miss (($array :nullable-object)) ()
  (:locals ($tag i32) ($header (ref $array)))
  #@(local.set $tag (call $tag (local.get $array)))
  #@(if (ref.test (ref $packed-vector) (local.get $array)) (then (return)))
  #@(if (i32.eq (local.get $tag) (i32.const 35))
    (then
      ,(wat-fail-when #@(i32.eqz (ref.test (ref $array) (local.get $array))) :malformed-form)
      (local.set $header (ref.cast (ref $array) (local.get $array)))
      (drop (call $array-check-header-layout (local.get $header)
        (struct.get $obj $a (local.get $header)) (call $array-kind (local.get $array))))
      (return)))
  #@(if (i32.eq (local.get $tag) (i32.const 34))
    (then ,(wat-fail-when #@(i32.eqz (ref.test (ref $vector) (local.get $array))) :malformed-form))))

;; No trapping casts on the raw standard-call operands. The checked
;; decoder also validates a boxed scalar's digit, sign and tag fields.
(defun wat-decode-ranked-coordinate (source destination miss)
  (wat-fragment #@(if (ref.test (ref i31) (local.get ,source))
    (then (local.set ,destination
      (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get ,source))))))
    (else
      (br_if ,miss (i32.eqz (ref.test (ref $fixnum) (local.get ,source))))
      (call $decode-scalar-integer (ref.cast (ref $fixnum) (local.get ,source)))
      (br_if ,miss) (local.set ,destination)))))

;; Pure position probe for rank two and three. Negative positions distinguish
;; misses (-1), an integer subscript outside the bounds (-2), and a malformed
;; shape (-3). A primary standard-call can safely inspect this before its entry
;; checkpoint, including on raw operands. All misses resume ordinary ingress.
(define-runtime-function $array-position-probe
    (($array (ref null any)) ($i (ref null any)) ($j (ref null any))
     ($k (ref null any)) ($rank i32)) (i32 i32)
  (:locals ($header (ref $array)) ($shape :digits) ($rows i32) ($columns i32)
           ($depth i32) ($row i64) ($column i64) ($plane i64) ($total i64) ($position i32))
  #@(block $malformed
    (block $miss
      (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $array))))
      (local.set $header (ref.cast (ref $array) (local.get $array)))
      (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63))
        (i32.const 35)))
      (local.set $shape (struct.get $array $shape (local.get $header)))
      (br_if $miss (i32.ne (array.len (local.get $shape)) (local.get $rank)))
      (local.set $rows (array.get $digits (local.get $shape) (i32.const 0)))
      (local.set $columns (array.get $digits (local.get $shape) (i32.const 1)))
      (br_if $malformed (i32.or
        (i32.or (i32.ne (struct.get $array $fill (local.get $header)) (i32.const -1))
          (i32.gt_u (call $array-flags-kind (struct.get $obj $n (local.get $header))) (i32.const 38)))
        (i32.or (i32.gt_u (local.get $rows) (i32.const 536870910))
          (i32.gt_u (local.get $columns) (i32.const 536870910)))))
      (local.set $total (i64.mul (i64.extend_i32_u (local.get $rows))
                                (i64.extend_i32_u (local.get $columns))))
      (if (i32.eq (local.get $rank) (i32.const 3))
        (then
          (local.set $depth (array.get $digits (local.get $shape) (i32.const 2)))
          (br_if $malformed (i32.gt_u (local.get $depth) (i32.const 536870910)))
          ;; Saturate before multiplying; a final zero axis still gives extent zero.
          (local.set $total (i64.mul (i64.extend_i32_u (local.get $depth))
            (select (i64.const 536870911) (local.get $total)
              (i64.gt_u (local.get $total) (i64.const 536870910)))))))
      (br_if $malformed (i64.gt_u (local.get $total) (i64.const 536870910)))
      ,(wat-decode-ranked-coordinate '$i '$row '$miss)
      ,(wat-decode-ranked-coordinate '$j '$column '$miss)
      (if (i32.eq (local.get $rank) (i32.const 3))
        (then
          ,(wat-decode-ranked-coordinate '$k '$plane '$miss)
          (if (i64.ge_u (local.get $plane) (i64.extend_i32_u (local.get $depth)))
            (then (return (i32.const -2) (i32.const 0))))))
      (if (i32.or (i64.ge_u (local.get $row) (i64.extend_i32_u (local.get $rows)))
                  (i64.ge_u (local.get $column) (i64.extend_i32_u (local.get $columns))))
        (then (return (i32.const -2) (i32.const 0))))
      (local.set $position (i32.add (i32.mul (i32.wrap_i64 (local.get $row)) (local.get $columns))
                                    (i32.wrap_i64 (local.get $column))))
      (if (i32.eq (local.get $rank) (i32.const 3))
        (then (local.set $position (i32.add (i32.mul (local.get $position) (local.get $depth))
                                            (i32.wrap_i64 (local.get $plane))))))
      (return (local.get $position) (i32.wrap_i64 (local.get $total))))
    (return (i32.const -1) (i32.const 0)))
  #@(i32.const -3) #@(i32.const 0))

(define-runtime-function $array-fixed-position
    (($array :nullable-object) ($i :nullable-object) ($j :nullable-object)
     ($k :nullable-object) ($rank i32)) (i32 i32)
  (:locals ($index i32) ($extent i32))
  #@(call $array-position-probe (local.get $array) (local.get $i) (local.get $j) (local.get $k) (local.get $rank))
  #@(local.set $extent) #@(local.set $index)
  (wat-fail-when #@(i32.eq (local.get $index) (i32.const -3)) :malformed-form)
  #@(if (i32.eq (local.get $index) (i32.const -1))
    (then
      (call $validate-bit-integer-layout (local.get $i))
      (call $validate-bit-integer-layout (local.get $j))
      (if (i32.eq (local.get $rank) (i32.const 3))
        (then (call $validate-bit-integer-layout (local.get $k))))))
  #@(local.get $index) #@(local.get $extent))

(define-runtime-function $array-checked-character-code (($code i32)) (i32)
  ;; Character interning indexes the Unicode page table with this value.
  (wat-fail-when (wat-string (wat-invalid-character-code '(local.get $code))) :malformed-form)
  #@(local.get $code))

;; Sequence bounds certify the index at the entry array. Check the physical
;; extent at each owned header and the selected index at each live target.
(define-runtime-function $array-raw-element
    (($array :nullable-object) ($index i32) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($storage :nullable-object) ($header (ref $array)) ($flags i32) ($capacity i32)
           ($wide i64) ($offset i32) ($anchor :nullable-object) ($distance i64) ($power i64) ($kind i32))
  #@(local.set $anchor (local.get $array))
  #@(local.set $power (i64.const 1))
  #@(block $resolved (loop $resolve
    (if (i32.eqz (ref.test (ref $array) (local.get $array)))
      (then
        (local.set $storage (local.get $array))
        (if (ref.test (ref $packed-vector) (local.get $storage))
          (then
            (local.set $kind (call $packed-kind (local.get $storage)))
            (local.set $capacity (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $storage))))
            ,(wat-fail-when #@(i32.lt_s (local.get $capacity) (i32.const 0)) :malformed-form))
          (else
            (local.set $kind (i32.const 0))
            (local.set $capacity (call $vector-length (call $vector-data (local.get $storage))))))
        ,(wat-fail-when #@(i32.ge_u (local.get $index) (local.get $capacity)) :malformed-form)
        (br $resolved)))
    (local.set $header (ref.cast (ref $array) (local.get $array)))
    (local.set $flags (struct.get $obj $n (local.get $header)))
    (local.set $kind (call $array-flags-kind (local.get $flags)))
    (local.set $storage (struct.get $obj $a (local.get $header)))
    ,(wat-fail-when #@(i32.ge_u (local.get $index) (call $array-check-header-layout
      (local.get $header) (local.get $storage) (local.get $kind))) :malformed-form)
    (if (i32.eq (local.get $kind) (i32.const 3))
      (then (call $type-fail (local.get $value) (ref.null eq) (i32.const ,(runtime-error-code :expected-designator)))))
    ;; An owned header's full extent fits its kind-matched storage at offset zero.
    (br_if $resolved (i32.eqz (i32.and (local.get $flags) (i32.const 8))))
    (local.set $offset (struct.get $array $offset (local.get $header)))
    (local.set $wide (i64.add (i64.extend_i32_u (local.get $index)) (i64.extend_i32_s (local.get $offset))))
    ,(wat-fail-when #@(i32.or (i32.lt_s (local.get $offset) (i32.const 0))
      (i64.gt_u (local.get $wide) (i64.const 536870910))) :malformed-form)
    (local.set $index (i32.wrap_i64 (local.get $wide)))
    ;; Brent's constant-space cycle check also protects forged view headers.
    ,(wat-fail-when #@(ref.eq (local.get $storage) (local.get $anchor)) :malformed-form)
    (local.set $distance (i64.add (local.get $distance) (i64.const 1)))
    (if (i64.eq (local.get $distance) (local.get $power))
      (then (local.set $anchor (local.get $storage)) (local.set $distance (i64.const 0))
        (local.set $power (i64.shl (local.get $power) (i64.const 1)))))
    (local.set $array (local.get $storage)) (br $resolve)))
  #@(return_call $array-storage-element (local.get $kind) (local.get $storage) (local.get $index)
    (local.get $value) (local.get $write)))

;; The resolver has admitted a kind-matched backing and a physical index.
(define-runtime-function $array-storage-element
    (($kind i32) ($storage :nullable-object) ($index i32) ($value :nullable-object) ($write i32))
    (:nullable-object)
  #@(if (local.get $kind)
    (then (return_call $array-packed-element (local.get $kind) (local.get $storage) (local.get $index)
      (local.get $value) (local.get $write))))
  #@(if (local.get $write)
    (then (array.set $vector (ref.cast (ref $vector) (local.get $storage)) (local.get $index)
            (call $checked-vector-value (local.get $value)))
      (return (local.get $value))))
  #@(call $checked-vector-value
    (array.get $vector (ref.cast (ref $vector) (local.get $storage)) (local.get $index))))

;; The caller established INDEX < EXTENT in this header's live shape.
;; Resolve an owned buffer or one flat displacement without polling. A
;; physical index stays valid only until the next callback or checkpoint.
;; Emit this test next to the read or store so the checked storage, kind
;; and index need not cross a second multiple-value call boundary.
(define-runtime-section array-header-backing-wat ()
  #@(local.set $flags (struct.get $obj $n (local.get $header)))
  #@(local.set $kind (call $array-flags-kind (local.get $flags)))
  #@(br_if $miss (i32.or (i32.gt_u (local.get $kind) (i32.const 38)) (i32.eq (local.get $kind) (i32.const 3))))
  #@(local.set $storage (struct.get $obj $a (local.get $header)))
  #@(local.set $capacity (call $array-storage-capacity (local.get $kind) (local.get $storage)))
  #@(local.set $offset (struct.get $array $offset (local.get $header)))
  #@(if (i32.and (local.get $flags) (i32.const 8))
    (then
      ;; INDEX and OFFSET each fit 29 bits. Negative capacity declines.
      (br_if $miss (i32.gt_u (local.get $offset) (i32.const 536870910)))
      (br_if $miss (i32.ge_s (i32.add (local.get $index) (local.get $offset)) (local.get $capacity))))
    (else
      (br_if $miss (i32.or (local.get $offset) (i32.lt_s (local.get $capacity) (local.get $extent))))))
  #@(local.set $index (i32.add (local.get $index) (local.get $offset))))

(define-runtime-function $array-header-element
    (($header (ref $array)) ($extent i32) ($index i32) ($value :nullable-object) ($write i32))
    (:nullable-object)
  (:locals ($flags i32) ($kind i32) ($storage :nullable-object) ($offset i32) ($capacity i32))
  #@(block $miss
    ,(array-header-backing-wat)
    (return_call $array-storage-element (local.get $kind) (local.get $storage)
      (local.get $index) (local.get $value) (local.get $write)))
  #@(return_call $array-raw-element (local.get $header) (local.get $index) (local.get $value) (local.get $write)))

(define-runtime-function $array-element
    (($array :nullable-object) ($index :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($length i32) ($n i32) ($kind i32) ($header (ref $array)))
  ;; A physical immediate supplies a checked candidate. On a miss retain
  ;; original error construction for wrong type, negative and large indices.
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $index))))
    (local.set $n (i31.get_s (ref.cast (ref i31) (local.get $index))))
    (if (ref.test (ref $array) (local.get $array))
      (then
        (local.set $header (ref.cast (ref $array) (local.get $array)))
        (local.set $length (call $array-header-extent (local.get $header)))
        (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
          (i32.ge_u (local.get $n) (local.get $length))))
        (return_call $array-header-element (local.get $header) (local.get $length)
          (local.get $n) (local.get $value) (local.get $write))))
    (if (ref.test (ref $packed-vector) (local.get $array))
      (then
        (local.set $kind (call $packed-kind (local.get $array)))
        (local.set $length (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array)))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $array))))
        (local.set $length (call $vector-shape-length (ref.cast (ref $vector) (local.get $array))))))
    (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
      (i32.ge_u (local.get $n) (local.get $length))))
    (return_call $array-storage-element (local.get $kind) (local.get $array)
      (local.get $n) (local.get $value) (local.get $write)))
  #@(local.set $length (call $array-length (local.get $array)))
  #@(local.set $n (call $natural-count (local.get $index)))
  #@(if (i32.ge_u (local.get $n) (local.get $length))
    (then
      ;; A linear position is an axis coordinate only for a vector.
      (if (call $vectorp-native (local.get $array))
        (then (call $vector-index-error (local.get $index) (local.get $length)))
        (else (call $index-error (local.get $index) (local.get $length))))))
  #@(call $array-raw-element (local.get $array) (local.get $n) (local.get $value) (local.get $write)))

(define-runtime-function $sequence-value (($sequence :nullable-object) ($index i32)) (:nullable-object)
  #@(if (result (ref null eq)) (i32.eq (call $tag (local.get $sequence)) (i32.const 7))
    (then (call $car (local.get $sequence)))
    (else (call $array-raw-element (local.get $sequence) (local.get $index) (ref.null eq) (i32.const 0)))))

(defun $array-subscript-index-cl ()
  (runtime-function-definition '$array-subscript-index-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$array-subscript-index-cl 'miricl-runtime:array-subscript-value))))

(define-runtime-function $array-subscript-error
    (($problem :nullable-object) ($rule :nullable-object) ($code i32)) ()
  (:locals ($condition :nullable-object) ($type :nullable-object) ($dimension :nullable-object))
  ;; Keep the original program/type condition classes, datum and type
  ;; slots, and the code used by the Lisp ERROR path.
  #@(if (i32.and (ref.eq (local.get $rule) ,(clos-library-reference :array-subscript))
                 (ref.is_null (call $car (local.get $problem))))
    (then (local.set $condition (call $make-condition
            (call $symbol (i32.const ,(runtime-symbol-id 'program-error))) (ref.null eq))))
    (else
      (local.set $dimension (call $car (call $cdr (call $cdr (local.get $problem)))))
      (local.set $type (call $symbol (i32.const ,(runtime-symbol-id 'integer))))
      (if (i32.eqz (ref.is_null (local.get $dimension)))
        (then (local.set $type (call $cons2 (local.get $type) (call $int (i32.const 0))
          (call $cons (call $cons (local.get $dimension) (ref.null eq)) (ref.null eq))))))
      (local.set $condition (call $make-condition (call $symbol (i32.const ,(runtime-symbol-id 'type-error)))
        (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id :datum))) (call $car (call $cdr (local.get $problem)))
          (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id :expected-type))) (local.get $type) (ref.null eq)))))))
  #@(if (local.get $code)
    (then (struct.set $obj $n (ref.cast (ref $obj) (local.get $condition)) (local.get $code))))
  #@(call $put-condition-slot (local.get $condition) ,(clos-library-reference :diagnostic-rule)
      (call $cons (local.get $rule) (local.get $problem)))
  #@(call $signal-condition (local.get $condition))
  #@(return_call $debug-condition (local.get $condition)))

(define-runtime-function $array-subscript-index (($array :nullable-object) ($subscripts :nullable-object) ($query i32)) (i32)
  (:locals ($rest :nullable-object) ($tail :nullable-object) ($k :nullable-object) ($rank i32) ($index i32))
  #@(call $check-apply-list (local.get $subscripts))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $subscripts))))
    (local.set $rest (call $cdr (local.get $subscripts)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $rest))))
    (local.set $tail (call $cdr (local.get $rest)))
    (local.set $rank (i32.const 2))
    (if (i32.eqz (ref.is_null (local.get $tail)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $tail))))
        (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $tail)))))
        (local.set $k (call $car (local.get $tail)))
        (local.set $rank (i32.const 3))))
    (call $array-position-probe (local.get $array) (call $car (local.get $subscripts))
      (call $car (local.get $rest)) (local.get $k) (local.get $rank))
    (drop) (local.set $index)
    ,(wat-fail-when #@(i32.eq (local.get $index) (i32.const -3)) :malformed-form)
    (br_if $miss (i32.and (i32.lt_s (local.get $index) (i32.const 0))
      (i32.eqz (i32.and (local.get $query) (i32.eq (local.get $index) (i32.const -2))))))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (select (i32.const -1) (local.get $index) (i32.lt_s (local.get $index) (i32.const 0)))))
  ;; The list is proper. Validate integer storage before unchecked Lisp
  ;; arithmetic. Longer lists fail the rank check before any coordinate use.
  #@(local.set $rest (local.get $subscripts))
  #@(local.set $rank (i32.const 255))
  #@(loop $validate
    (if (i32.eqz (ref.is_null (local.get $rest)))
      (then
        (call $validate-bit-integer-layout (call $car (local.get $rest)))
        (local.set $rest (call $cdr (local.get $rest)))
        (br_if $validate (local.tee $rank (i32.sub (local.get $rank) (i32.const 1)))))))
  #@(local.set $rest (call $array-subscript-index-cl (local.get $array) (local.get $subscripts) (call $bool (local.get $query))))
  #@(if (ref.test (ref $cons) (local.get $rest))
    (then (call $array-subscript-error (local.get $rest) ,(clos-library-reference :array-subscript) (i32.const 0))))
  #@(i32.wrap_i64 (call $scalar-integer-value (local.get $rest))))

(define-runtime-function $array-new
    (($shape :digits) ($flags i32) ($storage :nullable-object) ($offset i32) ($fill i32)) (:object)
  #@(if (i32.and (ref.test (ref $packed-vector) (local.get $storage))
    (i32.and (i32.eq (array.len (local.get $shape)) (i32.const 1))
      (i32.and (i32.eqz (i32.and (local.get $flags) (i32.const 12)))
        (i32.eq (local.get $fill) (i32.const -1)))))
    (then (return (ref.as_non_null (local.get $storage)))))
  #@(struct.new $array (call $allocate-object-tag (i32.const 35)) (local.get $flags) (f64.const 0)
    (ref.null $digits) (local.get $storage) (ref.null eq) (ref.null eq)
    (local.get $shape) (local.get $offset) (local.get $fill)))

(defun $array-contents-length-cl ()
  (runtime-function-definition '$array-contents-length-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$array-contents-length-cl 'miricl-runtime:array-contents-count))))

(define-runtime-function $array-contents-length (($contents :nullable-object) ($reader i32)) (i32)
  #@(i32.wrap_i64 (call $scalar-integer-value (call $array-contents-length-cl (local.get $contents) (call $bool (local.get $reader))))))

(define-runtime-function $array-initialize-contents
    (($storage :nullable-object) ($shape :digits) ($axis i32) ($contents :nullable-object)
     ($index i32) ($element-type :nullable-object) ($reader i32)) (i32)
  (:locals ($length i32) ($i i32) ($cursor :nullable-object) ($value :nullable-object) ($list i32))
  #@(if (i32.eq (local.get $axis) (array.len (local.get $shape)))
    (then (call $check-type (local.get $contents) (local.get $element-type))
      (drop (call $array-raw-element (local.get $storage) (local.get $index) (local.get $contents) (i32.const 1)))
      (return (i32.add (local.get $index) (i32.const 1)))))
  #@(local.set $length (array.get $digits (local.get $shape) (local.get $axis)))
  #@(local.set $value (call $array-contents-length-cl (local.get $contents) (call $bool (local.get $reader))))
  #@(if (i64.ne (call $scalar-integer-value (local.get $value)) (i64.extend_i32_u (local.get $length)))
    (then (call $fail-detail (select (i32.const ,(runtime-error-code :reader-syntax))
                             (i32.const ,(runtime-error-code :malformed-form)) (local.get $reader))
            ,(clos-library-reference :array-contents)
            (call $cons2 (call $int (local.get $axis)) (local.get $value)
              (call $cons (call $int (local.get $length)) (ref.null eq))))))
  #@(local.set $list (i32.eq (call $tag (local.get $contents)) (i32.const 7)))
  #@(local.set $cursor (local.get $contents))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (local.set $value (call $sequence-value (local.get $cursor) (local.get $i)))
    (local.set $index (call $array-initialize-contents (local.get $storage) (local.get $shape)
      (i32.add (local.get $axis) (i32.const 1)) (local.get $value) (local.get $index) (local.get $element-type) (local.get $reader)))
    (if (local.get $list) (then (local.set $cursor (call $cdr (local.get $cursor)))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $index))

(define-runtime-function $make-array-native
    (($dimensions :nullable-object) ($kind i32) ($initial :nullable-object) ($contents :nullable-object)
     ($supplied i32) ($adjustable i32) ($fill :nullable-object) ($displaced :nullable-object)
     ($offset :nullable-object) ($element-type :nullable-object)) (:nullable-object)
  (:locals ($shape :digits) ($rank i32) ($axis i32) ($dimension i32) ($total i32) ($overflow i32)
           ($flags i32) ($offset-value i32) ($fill-value i32) ($storage :nullable-object) ($count :nullable-object))
  #@(if (i32.eq (call $tag (local.get $dimensions)) (i32.const 1))
    (then (local.set $dimensions (call $cons (local.get $dimensions) (ref.null eq)))))
  #@(local.set $count (call $list-length-native (local.get $dimensions)))
  (wat-fail-when #@(ref.is_null (local.get $count)) :malformed-form)
  #@(local.set $rank (call $natural-count (local.get $count)))
  (wat-fail-when #@(i32.ge_u (local.get $rank) (i32.const 256)) :allocation)
  #@(local.set $shape (array.new_default $digits (local.get $rank)))
  #@(local.set $total (i32.const 1))
  #@(block $shaped (loop $shape (br_if $shaped (i32.eq (local.get $axis) (local.get $rank)))
    (local.set $dimension (call $bounded-index (call $car (local.get $dimensions)) (i32.const 536870910)))
    (local.set $dimensions (call $cdr (local.get $dimensions)))
    (array.set $digits (local.get $shape) (local.get $axis) (local.get $dimension))
    (if (i32.eqz (local.get $dimension))
      (then (local.set $total (i32.const 0)) (local.set $overflow (i32.const 0)))
      (else (if (i32.eqz (local.get $overflow))
        (then (if (i32.gt_u (local.get $total) (i32.div_u (i32.const 536870910) (local.get $dimension)))
          (then (local.set $overflow (i32.const 1)))
          (else (local.set $total (i32.mul (local.get $total) (local.get $dimension)))))))))
    (local.set $axis (i32.add (local.get $axis) (i32.const 1))) (br $shape)))
  (wat-fail-when #@(local.get $overflow) :allocation)
  #@(local.set $flags (i32.or (call $array-kind-flags (local.get $kind))
    (select (i32.const 4) (i32.const 0) (local.get $adjustable))))
  #@(local.set $fill-value (i32.const -1))
  #@(if (i32.eqz (ref.is_null (local.get $fill)))
    (then ,(wat-fail-when #@(i32.ne (local.get $rank) (i32.const 1)) :malformed-form)
      (local.set $fill-value (if (result i32) (i32.eq (call $id (local.get $fill)) (i32.const 1))
        (then (local.get $total)) (else (call $bounded-index (local.get $fill) (local.get $total)))))))
  #@(if (i32.eqz (ref.is_null (local.get $displaced)))
    (then
      (local.set $offset-value (call $bounded-index (local.get $offset) (call $array-length (local.get $displaced))))
      ,(wat-fail-when #@(i32.gt_u (local.get $total)
        (i32.sub (call $array-length (local.get $displaced)) (local.get $offset-value))) :malformed-form)
      ,(wat-fail-when #@(i32.ne (call $array-kind (local.get $displaced)) (local.get $kind)) :malformed-form)
      (return (call $array-new (local.get $shape) (i32.or (local.get $flags) (i32.const 8))
        (local.get $displaced) (local.get $offset-value) (local.get $fill-value)))))
  #@(if (i32.and (local.get $supplied) (i32.const 1))
    (then (call $check-type (local.get $initial) (local.get $element-type))))
  #@(if (i32.eq (local.get $kind) (i32.const 0))
    (then (local.set $storage (call $vector-filled (local.get $initial) (local.get $total)))))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (local.set $storage (call $make-string-native (call $int (local.get $total))
      (if (result (ref null eq)) (i32.and (local.get $supplied) (i32.const 1))
        (then (local.get $initial)) (else (call $node (i32.const 16) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq))))
      (i32.const 0)))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then (local.set $storage (call $make-bit-vector (local.get $total)
      (if (result (ref null eq)) (i32.and (local.get $supplied) (i32.const 1))
        (then (local.get $initial)) (else (call $int (i32.const 0))))))))
  #@(if (i32.eq (local.get $kind) (i32.const 3))
    (then (local.set $storage (call $array-new (local.get $shape) (local.get $flags)
      (ref.null eq) (i32.const 0) (local.get $fill-value)))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 4))
    (then (local.set $storage (call $array-new (local.get $shape) (local.get $flags)
      (call $packed-new (local.get $kind) (local.get $total)
        (if (result v128) (i32.and (local.get $supplied) (i32.const 1))
          (then (call $array-pack-value (local.get $kind) (local.get $initial)))
          (else (i64x2.splat (i64.const 0)))))
      (i32.const 0) (local.get $fill-value)))))
  #@(if (i32.and (local.get $supplied) (i32.const 2))
    (then (drop (call $array-initialize-contents (local.get $storage) (local.get $shape) (i32.const 0)
      (local.get $contents) (i32.const 0) (local.get $element-type) (i32.and (local.get $supplied) (i32.const 4))))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3)) (then (return (local.get $storage))))
  #@(if (i32.and (i32.eq (local.get $rank) (i32.const 1))
        (i32.and (i32.eqz (local.get $adjustable)) (i32.lt_s (local.get $fill-value) (i32.const 0))))
    (then (return (local.get $storage))))
  #@(call $array-new (local.get $shape) (local.get $flags) (local.get $storage) (i32.const 0) (local.get $fill-value)))

(defun $require-fill-pointer-cl ()
  (runtime-function-definition '$require-fill-pointer-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$require-fill-pointer-cl 'miricl-runtime:checked-fill-pointer-value))))

(define-runtime-function $require-fill-pointer (($array :nullable-object)) ((ref $array))
  #@(ref.cast (ref $array) (call $require-fill-pointer-cl (local.get $array))))

(define-runtime-function $array-fill-pointer
    (($array :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($vector (ref $array)))
  #@(local.set $vector (call $require-fill-pointer (local.get $array)))
  #@(if (local.get $write)
    (then (struct.set $array $fill (local.get $vector)
      (call $bounded-index (local.get $value) (call $array-length (local.get $array)))) (return (local.get $value))))
  #@(call $int (struct.get $array $fill (local.get $vector))))

(define-runtime-function $array-apply (($id i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($array :nullable-object) ($index :nullable-object) ($length i32) ($axis i32)
           ($value :nullable-object) ($kind i32))
  #@(local.set $array (call $car (local.get $args)))
  #@(local.set $index (call $car (call $cdr (local.get $args))))
  (wat-symbol-case #@(local.get $id)
    (upgraded-array-element-type (wat-arity 1 2)
      #@(return (call $array-kind-type (call $upgraded-array-kind-environment (local.get $array) (local.get $index)))))
    ((aref bit sbit) (wat-arity 1 2147483647)
      #@(if (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
        (then (call $array-bit-check (local.get $array) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'sbit))))))
      #@(return (call $array-raw-element (local.get $array)
        (call $array-subscript-index (local.get $array) (call $cdr (local.get $args)) (i32.const 0))
        (ref.null eq) (i32.const 0))))
    ((array-in-bounds-p array-row-major-index) (wat-arity 1 2147483647)
      #@(local.set $axis (call $array-subscript-index (local.get $array) (call $cdr (local.get $args))
        (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-in-bounds-p)))))
      #@(return (if (result (ref null eq)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-in-bounds-p)))
        (then (call $bool (i32.ge_s (local.get $axis) (i32.const 0)))) (else (call $int (local.get $axis))))))
    (row-major-aref (wat-arity 2)
      #@(return (call $array-element (local.get $array) (local.get $index) (ref.null eq) (i32.const 0))))
    (schar (wat-arity 2)
      #@(return (call $string-element (local.get $array) (local.get $index) (ref.null eq) (i32.const 0))))
    (fill-pointer (wat-arity 1)
      #@(return (call $array-fill-pointer (local.get $array) (ref.null eq) (i32.const 0))))
    (array-dimension (wat-arity 2)
      #@(return (call $int (call $array-shape-query (local.get $id) (local.get $array)
        (local.get $index) (i32.const 1)))))
    (array-dimensions (wat-arity 1)
      #@(local.set $axis (call $array-shape-query (i32.const ,(runtime-symbol-id 'array-rank))
        (local.get $array) (ref.null eq) (i32.const 1)))
      #@(block $done (loop $next (br_if $done (i32.eqz (local.get $axis)))
        (local.set $axis (i32.sub (local.get $axis) (i32.const 1)))
        (local.set $value (call $cons (call $int (call $array-dimension-value (local.get $array) (local.get $axis))) (local.get $value)))
        (br $next))) #@(return (local.get $value)))
    ((array-rank array-total-size) (wat-arity 1)
      #@(return (call $int (call $array-shape-query (local.get $id) (local.get $array)
        (ref.null eq) (i32.const 1))))))
  (wat-arity 1)
  #@(local.set $length (call $array-length (local.get $array)))
  (wat-symbol-case #@(local.get $id)
    (array-element-type #@(return (call $array-kind-type (call $array-kind (local.get $array)))))
    (array-displacement
      #@(if (i32.eq (call $tag (local.get $array)) (i32.const 35))
        (then (if (i32.and (call $value-n (local.get $array)) (i32.const 8))
          (then (return (call $two-values (struct.get $obj $a (ref.cast (ref $obj) (local.get $array)))
            (call $int (struct.get $array $offset (ref.cast (ref $array) (local.get $array))))))))))
      #@(return (call $two-values (ref.null eq) (call $int (i32.const 0)))))
    ((adjustable-array-p array-has-fill-pointer-p)
      #@(if (i32.eqz (ref.test (ref $array) (local.get $array))) (then (return (ref.null eq))))
      #@(return (call $bool (if (result i32) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'adjustable-array-p)))
        (then (i32.ne (i32.and (call $value-n (local.get $array)) (i32.const 4)) (i32.const 0)))
        (else (i32.ge_s (struct.get $array $fill (ref.cast (ref $array) (local.get $array))) (i32.const 0))))))))
  #@(call $int (local.get $length)))

(define-runtime-function $print-array-content
    (($array :nullable-object) ($axis i32) ($rank i32) ($index i32) ($depth i32) ($aesthetic i32)) (i32)
  (:locals ($i i32) ($length i32) ($limit i32) ($step i32) ($scan i32))
  #@(if (i32.eq (local.get $axis) (local.get $rank))
    (then (if (local.get $aesthetic)
      (then (call $print-aesthetic-depth (call $array-raw-element (local.get $array) (local.get $index)
        (ref.null eq) (i32.const 0)) (local.get $depth)))
      (else (call $print-object (call $array-raw-element (local.get $array) (local.get $index)
        (ref.null eq) (i32.const 0)) (local.get $depth))))
      (return (i32.add (local.get $index) (i32.const 1)))))
  #@(local.set $length (call $array-dimension-value (local.get $array) (local.get $axis)))
  #@(local.set $step (i32.const 1))
  #@(local.set $scan (i32.add (local.get $axis) (i32.const 1)))
  #@(block $sized (loop $size (br_if $sized (i32.eq (local.get $scan) (local.get $rank)))
    (local.set $step (i32.mul (local.get $step) (call $array-dimension-value (local.get $array) (local.get $scan))))
    (local.set $scan (i32.add (local.get $scan) (i32.const 1))) (br $size)))
  #@(if (i32.ge_u (local.get $depth) (call $print-limit (i32.const ,(runtime-symbol-id '*print-level*))))
    (then (call $emit-char (i32.const 35))
      (return (i32.add (local.get $index) (i32.mul (local.get $length) (local.get $step))))))
  #@(local.set $limit (call $print-limit (i32.const ,(runtime-symbol-id '*print-length*))))
  #@(call $emit-char (i32.const 40))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (if (local.get $i) (then (call $emit-char (i32.const 32))))
    (if (i32.eq (local.get $i) (local.get $limit))
      (then ,(emit-text "...")
        (local.set $index (i32.add (local.get $index) (i32.mul (i32.sub (local.get $length) (local.get $i)) (local.get $step))))
        (br $done)))
    (local.set $index (call $print-array-content (local.get $array) (i32.add (local.get $axis) (i32.const 1))
      (local.get $rank) (local.get $index) (i32.add (local.get $depth) (i32.const 1)) (local.get $aesthetic)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(call $emit-char (i32.const 41))
  #@(local.get $index))

(define-runtime-function $print-array (($array :nullable-object) ($depth i32) ($aesthetic i32)) ()
  (:locals ($rank i32) ($kind i32) ($length i32) ($i i32) ($code i32) ($value :nullable-object) ($limit i32))
  #@(local.set $rank (call $array-rank-value (local.get $array)))
  #@(local.set $kind (call $array-kind (local.get $array)))
  ;; Standard #nA/#(...) syntax does not retain a numeric specialization.
  #@(if (i32.ge_u (local.get $kind) (i32.const 4))
    (then (call $require-printable-readably (local.get $array))))
  #@(if (i32.or (i32.ne (local.get $rank) (i32.const 1))
                 (i32.and (i32.ne (local.get $kind) (i32.const 1)) (i32.ne (local.get $kind) (i32.const 3))))
    (then (if (call $print-array-suppressed (local.get $array)) (then (return)))))
  #@(if (i32.or (i32.ne (local.get $rank) (i32.const 1))
      (i32.or (i32.eqz (local.get $kind)) (i32.ge_u (local.get $kind) (i32.const 4))))
    (then (if (i32.ge_u (local.get $depth) (call $print-limit (i32.const ,(runtime-symbol-id '*print-level*))))
      (then (call $emit-char (i32.const 35)) (return)))))
  #@(local.set $limit (call $print-limit (i32.const ,(runtime-symbol-id '*print-length*))))
  #@(if (i32.eq (local.get $kind) (i32.const 3))
    (then
      (if (i32.and (i32.eq (local.get $rank) (i32.const 1)) (i32.eqz (call $array-sequence-length (local.get $array))))
        (then (call $emit-char (i32.const 34)) (call $emit-char (i32.const 34)) (return)))
      (call $require-printable-readably (local.get $array)) ,(emit-text "#<ARRAY NIL>") (return)))
  ;; #nA syntax cannot retain nonzero dimensions after an empty axis.
  ;; Refuse a falsely readable representation instead of losing array shape.
  #@(block $shape (loop $next
    (br_if $shape (i32.ge_u (local.get $i) (local.get $rank)))
    (local.set $code (call $array-dimension-value (local.get $array) (local.get $i)))
    (if (i32.and (local.get $length) (i32.ne (local.get $code) (i32.const 0)))
      (then (call $require-printable-readably (local.get $array)) (br $shape)))
    (if (i32.eqz (local.get $code)) (then (local.set $length (i32.const 1))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.set $i (i32.const 0))
  #@(if (i32.ne (local.get $rank) (i32.const 1))
    (then (call $emit-char (i32.const 35)) (call $print-integer (call $int (local.get $rank)))
      (call $emit-char (i32.const 65))
      (drop (call $print-array-content (local.get $array) (i32.const 0) (local.get $rank)
        (i32.const 0) (local.get $depth) (local.get $aesthetic))) (return)))
  #@(local.set $length (call $array-sequence-length (local.get $array)))
  #@(if (i32.eq (local.get $kind) (i32.const 1)) (then (call $emit-char (i32.const 34)))
    (else (call $emit-char (i32.const 35))
      (call $emit-char (select (i32.const 42) (i32.const 40) (i32.eq (local.get $kind) (i32.const 2))))))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (if (i32.and (i32.or (i32.eqz (local.get $kind)) (i32.ge_u (local.get $kind) (i32.const 4)))
        (i32.eq (local.get $i) (local.get $limit)))
      (then (if (local.get $i) (then (call $emit-char (i32.const 32)))) ,(emit-text "...") (br $done)))
    (local.set $value (call $array-raw-element (local.get $array) (local.get $i) (ref.null eq) (i32.const 0)))
    (if (i32.eq (local.get $kind) (i32.const 1))
      (then (local.set $code (call $value-n (local.get $value)))
        (if (i32.or (i32.eq (local.get $code) (i32.const 34)) (i32.eq (local.get $code) (i32.const 92)))
          (then (call $emit-char (i32.const 92)))) (call $emit-char (local.get $code)))
      (else (if (i32.eq (local.get $kind) (i32.const 2))
        (then (call $emit-char (i32.add (i32.const 48) (call $bit-value (local.get $value)))))
        (else (if (local.get $i) (then (call $emit-char (i32.const 32))))
          (if (local.get $aesthetic)
            (then (call $print-aesthetic-depth (local.get $value) (i32.add (local.get $depth) (i32.const 1))))
            (else (call $print-object (local.get $value) (i32.add (local.get $depth) (i32.const 1)))))))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(if (i32.ne (local.get $kind) (i32.const 2))
    (then (call $emit-char (select (i32.const 34) (i32.const 41) (i32.eq (local.get $kind) (i32.const 1)))))))

(define-runtime-function $read-bit-vector () (:nullable-object)
  (:locals ($length i32) ($words i32) ($i i32) ($array :object))
  #@(local.set $length (call $read32))
  (wat-fail-when #@(i32.gt_u (local.get $length) (i32.const 536870910)) :malformed-form)
  #@(local.set $words (i32.shr_u (i32.add (local.get $length) (i32.const 31)) (i32.const 5)))
  (wat-fail-when #@(i32.gt_u (local.get $words)
    (i32.div_u (i32.sub (global.get $limit) (global.get $cursor)) (i32.const 4))) :malformed-form)
  #@(local.set $array (call $array-numeric-new (i32.const 2) (local.get $length) (i64.const 0)))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $words)))
    (call $packed-word32-set (call $packed-blocks (local.get $array)) (local.get $i) (call $read32))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $array))

(define-runtime-function $write-bit-vector (($array :nullable-object)) ()
  (:locals ($length i32) ($offset i32) ($word i32))
  #@(local.set $length (call $packed-length (local.get $array)))
  #@(call $write32 (local.get $length))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $offset) (local.get $length)))
    (local.set $word (call $packed-word32-get (call $packed-blocks (local.get $array))
      (i32.shr_u (local.get $offset) (i32.const 5))))
    (if (i32.lt_u (i32.sub (local.get $length) (local.get $offset)) (i32.const 32))
      (then (local.set $word (i32.and (local.get $word) (i32.shr_u (i32.const -1)
        (i32.sub (local.get $offset) (local.get $length)))))))
    (call $write32 (local.get $word))
    (local.set $offset (i32.add (local.get $offset) (i32.const 32))) (br $next))))

(define-runtime-function $write-array (($array :nullable-object)) ()
  (:locals ($rank i32) ($i i32) ($length i32))
  #@(call $write32 (i32.and (call $value-n (local.get $array)) (i32.const -9)))
  #@(local.set $rank (call $array-rank-value (local.get $array)))
  #@(call $write32 (local.get $rank))
  #@(block $shaped (loop $shape (br_if $shaped (i32.eq (local.get $i) (local.get $rank)))
    (call $write32 (call $array-dimension-value (local.get $array) (local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $shape)))
  #@(call $write32 (if (result i32) (ref.test (ref $packed-vector) (local.get $array))
    (then (i32.const -1)) (else (struct.get $array $fill (ref.cast (ref $array) (local.get $array))))))
  #@(if (i32.eq (call $array-kind (local.get $array)) (i32.const 3)) (then (return)))
  #@(local.set $i (i32.const 0))
  #@(local.set $length (call $array-length (local.get $array)))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (call $write (call $array-raw-element (local.get $array) (local.get $i) (ref.null eq) (i32.const 0)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next))))

(define-runtime-function $read-array () (:nullable-object)
  (:locals ($flags i32) ($rank i32) ($shape :digits) ($i i32) ($zero i32) ($dimension i32)
           ($fill i32) ($length i32) ($kind i32) ($storage :nullable-object))
  #@(local.set $flags (call $read32))
  #@(local.set $rank (call $read32))
  (wat-fail-when #@(i32.or
    (i32.or (i32.ne (i32.and (local.get $flags) (i32.const 8)) (i32.const 0))
      (i32.gt_u (call $array-flags-kind (local.get $flags)) (i32.const 38)))
    (i32.ge_u (local.get $rank) (i32.const 256))) :malformed-form)
  #@(local.set $shape (array.new_default $digits (local.get $rank)))
  #@(block $shaped (loop $shape (br_if $shaped (i32.eq (local.get $i) (local.get $rank)))
    (local.set $dimension (call $read32))
    ,(wat-fail-when #@(i32.gt_u (local.get $dimension) (i32.const 536870910)) :malformed-form)
    (array.set $digits (local.get $shape) (local.get $i) (local.get $dimension))
    (if (i32.eqz (local.get $dimension)) (then (local.set $zero (i32.const 1))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $shape)))
  #@(local.set $fill (call $read32))
  #@(local.set $length (i32.eqz (local.get $zero)))
  #@(local.set $i (i32.const 0))
  #@(if (i32.eqz (local.get $zero))
    (then (block $sized (loop $size (br_if $sized (i32.eq (local.get $i) (local.get $rank)))
      (local.set $dimension (array.get $digits (local.get $shape) (local.get $i)))
      ,(wat-fail-when #@(i32.gt_u (local.get $length) (i32.div_u (i32.const 536870910) (local.get $dimension))) :malformed-form)
      (local.set $length (i32.mul (local.get $length) (local.get $dimension)))
      (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $size)))))
  (wat-fail-when #@(i32.and (i32.ne (local.get $fill) (i32.const -1))
    (i32.or (i32.ne (local.get $rank) (i32.const 1)) (i32.gt_u (local.get $fill) (local.get $length)))) :malformed-form)
  #@(local.set $kind (call $array-flags-kind (local.get $flags)))
  #@(if (i32.ne (local.get $kind) (i32.const 3))
    (then ,(wat-fail-when #@(i32.gt_u (local.get $length)
      (i32.div_u (i32.sub (global.get $limit) (global.get $cursor)) (i32.const 4))) :malformed-form)))
  #@(if (i32.eqz (local.get $kind))
    (then (local.set $storage (call $vector-allocate (local.get $length)))))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (local.set $storage (call $text (array.new_default $digits (local.get $length))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then (local.set $storage (call $make-bit-vector (local.get $length) (call $int (i32.const 0))))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 4))
    (then (local.set $storage (call $array-new (local.get $shape) (local.get $flags)
      (call $array-numeric-new (local.get $kind) (local.get $length) (i64.const 0))
      (i32.const 0) (local.get $fill)))))
  #@(if (i32.ne (local.get $kind) (i32.const 3))
    (then (local.set $i (i32.const 0))
      (block $filled (loop $fill (br_if $filled (i32.eq (local.get $i) (local.get $length)))
        (drop (call $array-raw-element (local.get $storage) (local.get $i) (call $read) (i32.const 1)))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $fill)))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 4)) (then (return (local.get $storage))))
  #@(if (i32.and (i32.eq (local.get $rank) (i32.const 1))
        (i32.and (i32.eqz (i32.and (local.get $flags) (i32.const 4)))
          (i32.and (i32.eq (local.get $fill) (i32.const -1)) (i32.ne (local.get $kind) (i32.const 3)))))
    (then (return (local.get $storage))))
  #@(call $array-new (local.get $shape) (local.get $flags) (local.get $storage) (i32.const 0) (local.get $fill)))

(defun $sequence-allocate-like-cl ()
  (runtime-function-definition '$sequence-allocate-like-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$sequence-allocate-like-cl 'miricl-runtime:allocate-like-vector))))

(define-runtime-function $sequence-allocate-like (($source :nullable-object) ($length i32)) (:nullable-object)
  #@(call $sequence-allocate-like-cl (local.get $source) (call $int (local.get $length))))

;; Reflect byte groups of one physical element without changing their byte
;; order. Below one byte, also reflect groups of 1, 2 or 4 bits in each byte.
(defun wat-packed-reverse-bytes (bytes)
  `(i8x16.shuffle ,@(loop for index below 16 collect (logxor index (- 16 bytes)))
    (local.get $block) (local.get $block)))

(define-runtime-function $packed-reverse-block (($block v128) ($scale i32) ($distance i32)) (v128)
  #@(block $reversed
    ,@(loop for scale from 4 to 7 collect
        `(if (i32.eq (local.get $scale) (i32.const ,scale))
           (then ,@(unless (= scale 7)
                     `((local.set $block ,(wat-packed-reverse-bytes (ash 1 (- scale 3))))))
             (br $reversed))))
    (local.set $block ,(wat-packed-reverse-bytes 1))
    ,@(loop for scale from 2 downto 0
            for width = (ash 1 scale)
            for mask in '(#x0f #x33 #x55)
            collect
            `(if (i32.le_u (local.get $scale) (i32.const ,scale))
               (then (local.set $block (v128.bitselect
                 (i16x8.shr_u (local.get $block) (i32.const ,width))
                 (i16x8.shl (local.get $block) (i32.const ,width))
                 (i8x16.splat (i32.const ,mask))))))))
  #@(if (local.get $distance)
    (then (return_call $packed-align-block (local.get $block) (local.get $distance))))
  #@(local.get $block))

(define-runtime-function $packed-reverse-store
    (($blocks (ref $array-blocks)) ($first i32) ($count i32) ($shift i32) ($value v128)) ()
  #@(if (i32.eq (local.get $count) (i32.shl (i32.const 1) (local.get $shift)))
    (then (array.set $array-blocks (local.get $blocks)
      (i32.shr_u (local.get $first) (local.get $shift)) (local.get $value)))
    (else (call $packed-write-fringe (local.get $blocks) (local.get $first)
      (local.get $count) (local.get $shift) (local.get $value)))))

;; LEFT and RIGHT are inclusive indices into the target and source. Reflection
;; followed by a shift of LEFT-LANE + RIGHT-LANE - (LANES-1) puts either
;; end at its partner's phase, so the same transform serves both directions.
(define-runtime-function $packed-reverse-region
    (($target (ref $array-blocks)) ($source (ref $array-blocks))
     ($left i32) ($right i32) ($count i32) ($scale i32) ($write i32)) ()
  (:locals ($shift i32) ($mask i32) ($left-lane i32) ($right-lane i32)
           ($distance i32) ($chunk i32) ($left-block i32) ($right-block i32)
           ($value v128))
  #@(local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
  #@(local.set $mask (i32.sub (i32.shl (i32.const 1) (local.get $shift)) (i32.const 1)))
  ;; Mirrored block boundaries remain aligned for the whole run.
  #@(if (i32.and (i32.eqz (i32.and (local.get $left) (local.get $mask)))
          (i32.and (i32.eq (i32.and (local.get $right) (local.get $mask)) (local.get $mask))
            (i32.gt_u (local.get $count) (local.get $mask))))
      (then
        (local.set $left-block (i32.shr_u (local.get $left) (local.get $shift)))
        (local.set $right-block (i32.shr_u (local.get $right) (local.get $shift)))
        (loop $whole
          (local.set $value (array.get $array-blocks (local.get $source) (local.get $right-block)))
          (if (local.get $write)
            (then (array.set $array-blocks (local.get $source) (local.get $right-block)
              (call $packed-reverse-block
                (array.get $array-blocks (local.get $target) (local.get $left-block))
                (local.get $scale) (i32.const 0)))))
          (array.set $array-blocks (local.get $target) (local.get $left-block)
            (call $packed-reverse-block (local.get $value) (local.get $scale) (i32.const 0)))
          (local.set $left-block (i32.add (local.get $left-block) (i32.const 1)))
          (local.set $right-block (i32.sub (local.get $right-block) (i32.const 1)))
          (local.set $count (i32.sub (local.get $count) (i32.add (local.get $mask) (i32.const 1))))
          (br_if $whole (i32.gt_u (local.get $count) (local.get $mask))))
        (if (i32.eqz (local.get $count)) (then (return)))
        (local.set $left (i32.shl (local.get $left-block) (local.get $shift)))
        (local.set $right (i32.or (i32.shl (local.get $right-block) (local.get $shift)) (local.get $mask)))))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $count)))
    (local.set $left-block (i32.shr_u (local.get $left) (local.get $shift)))
    (local.set $right-block (i32.shr_u (local.get $right) (local.get $shift)))
    (local.set $left-lane (i32.and (local.get $left) (local.get $mask)))
    (local.set $right-lane (i32.and (local.get $right) (local.get $mask)))
    (local.set $distance (i32.shl
      (i32.sub (i32.add (local.get $left-lane) (local.get $right-lane)) (local.get $mask))
      (local.get $scale)))
    (local.set $value (call $packed-reverse-block
      (array.get $array-blocks (local.get $source) (local.get $right-block))
      (local.get $scale) (local.get $distance)))
    ;; A partial grant can stop within the central block. Write only the
    ;; selected pair of fringes, using the original reflected block for both.
    (if (i32.and (local.get $write) (i32.eq (local.get $left-block) (local.get $right-block)))
      (then
        (call $packed-reverse-store (local.get $target) (local.get $left) (local.get $count)
          (local.get $shift) (local.get $value))
        (return_call $packed-reverse-store (local.get $source)
          (i32.sub (i32.add (local.get $right) (i32.const 1)) (local.get $count))
          (local.get $count) (local.get $shift) (local.get $value))))
    (local.set $chunk (i32.add (i32.const 1)
      ,(wat-unsigned-min '(i32.sub (local.get $mask) (local.get $left-lane)) '(local.get $right-lane))))
    (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $count)))
    (if (local.get $write)
      (then (call $packed-reverse-store (local.get $source)
        (i32.sub (i32.add (local.get $right) (i32.const 1)) (local.get $chunk))
        (local.get $chunk) (local.get $shift)
        (call $packed-reverse-block (array.get $array-blocks (local.get $target) (local.get $left-block))
          (local.get $scale) (local.get $distance)))))
    (call $packed-reverse-store (local.get $target) (local.get $left)
      (local.get $chunk) (local.get $shift) (local.get $value))
    (local.set $left (i32.add (local.get $left) (local.get $chunk)))
    (local.set $right (i32.sub (local.get $right) (local.get $chunk)))
    (local.set $count (i32.sub (local.get $count) (local.get $chunk)))
    (br $next))))

(defun $reverse-array-sequence-cl ()
  (runtime-function-definition '$reverse-array-sequence-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$reverse-array-sequence-cl 'miricl-runtime:reverse-vector-value))))

(define-runtime-function $reverse-array-sequence (($source :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($size i32) ($pairs i32) ($done i32) ($strip i32) ($low i32) ($high i32)
           ($left i32) ($right i32) ($kind i32) ($other-kind i32) ($scale i32) ($shift i32)
           ($from :nullable-object) ($to :nullable-object) ($value :nullable-object) ($other-value :nullable-object) ($result :nullable-object))
  #@(local.set $size (call $array-sequence-length (local.get $source)))
  #@(if (global.get $debug-evaluating)
    (then (return_call $reverse-array-sequence-cl (local.get $source) (call $bool (local.get $write)))))
  #@(local.set $pairs (select (i32.shr_u (local.get $size) (i32.const 1)) (local.get $size) (local.get $write)))
  #@(local.set $result (if (result (ref null eq)) (local.get $write)
    (then (local.get $source))
    (else (call $sequence-allocate-like (local.get $source) (local.get $size)))))
  #@(block $end (loop $next
    (br_if $end (i32.eq (local.get $done) (local.get $pairs)))
    (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $pairs) (local.get $done)) (i32.const 4)))
    (block $scalar
      (br_if $scalar (i32.eqz (local.get $strip)))
      ;; Use the same logical read order as the scalar reverse: copy from
      ;; the low source end into the high destination end, or swap both.
      (local.set $high (i32.sub (i32.sub (local.get $size) (local.get $done)) (local.get $strip)))
      (call $array-region (local.get $source) (local.get $done) (local.get $strip) (i32.const 1))
      (local.set $kind) (local.set $left) (local.set $from)
      (call $array-region (local.get $result) (local.get $high) (local.get $strip) (i32.const 1))
      (local.set $other-kind) (local.set $right) (local.set $to)
      (br_if $scalar (i32.or (ref.is_null (local.get $from)) (i32.or (ref.is_null (local.get $to))
        (i32.ne (local.get $kind) (local.get $other-kind)))))
      (if (i32.eqz (local.get $kind))
        (then
          (local.set $low (i32.const 0))
          (loop $refs
            (local.set $value (array.get $vector (ref.cast (ref $vector) (local.get $from)) (local.get $left)))
            ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
            (local.set $high (i32.sub (i32.add (local.get $right) (local.get $strip)) (i32.add (local.get $low) (i32.const 1))))
            (if (local.get $write)
              (then
                (local.set $other-value (array.get $vector (ref.cast (ref $vector) (local.get $to)) (local.get $high)))
                ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $other-value))) :malformed-form)
                (array.set $vector (ref.cast (ref $vector) (local.get $from)) (local.get $left) (local.get $other-value))))
            (array.set $vector (ref.cast (ref $vector) (local.get $to)) (local.get $high) (local.get $value))
            (local.set $left (i32.add (local.get $left) (i32.const 1)))
            (local.set $low (i32.add (local.get $low) (i32.const 1)))
            (br_if $refs (i32.lt_u (local.get $low) (local.get $strip)))))
        (else
          (local.set $scale (call $array-kind-scale (local.get $kind)))
          (local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
          (br_if $scalar (i32.eqz (call $packed-payload-valid-p (ref.cast (ref $array-blocks) (local.get $from))
            (local.get $left) (local.get $strip) (local.get $kind) (local.get $shift))))
          (if (local.get $write)
            (then
              (br_if $scalar (i32.eqz (call $packed-payload-valid-p (ref.cast (ref $array-blocks) (local.get $to))
                (local.get $right) (local.get $strip) (local.get $kind) (local.get $shift))))
              (call $packed-reverse-region (ref.cast (ref $array-blocks) (local.get $from))
                (ref.cast (ref $array-blocks) (local.get $to)) (local.get $left)
                (i32.sub (i32.add (local.get $right) (local.get $strip)) (i32.const 1))
                (local.get $strip) (local.get $scale) (i32.const 1)))
            (else
              (call $packed-reverse-region (ref.cast (ref $array-blocks) (local.get $to))
                (ref.cast (ref $array-blocks) (local.get $from)) (local.get $right)
                (i32.sub (i32.add (local.get $left) (local.get $strip)) (i32.const 1))
                (local.get $strip) (local.get $scale) (i32.const 0))))))
      (local.set $done (i32.add (local.get $done) (local.get $strip)))
      (call $sequence-strip-complete (local.get $strip) (i32.const 4))
      (br $next))
    ;; Only the unprocessed pair is retried when a live view becomes deep or
    ;; a packed block contains a bad lane. Prior swaps are never repeated.
    (call $thread-checkpoint)
    (local.set $high (i32.sub (local.get $size) (i32.add (local.get $done) (i32.const 1))))
    (local.set $value (call $elt-element (local.get $source) (call $int (local.get $done)) (ref.null eq) (i32.const 0)))
    (if (local.get $write)
      (then (drop (call $elt-element (local.get $result) (call $int (local.get $done))
        (call $elt-element (local.get $source) (call $int (local.get $high)) (ref.null eq) (i32.const 0)) (i32.const 1)))))
    (drop (call $elt-element (local.get $result) (call $int (local.get $high)) (local.get $value) (i32.const 1)))
    (local.set $done (i32.add (local.get $done) (i32.const 1))) (br $next)))
  #@(call $clear-values) #@(local.get $result))

(defun $fill-array-region-cl ()
  (runtime-function-definition '$fill-array-region-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$fill-array-region-cl 'miricl-runtime:fill-array-values))))

(define-runtime-function $fill-array-region (($array :nullable-object) ($first i32) ($count i32) ($value :nullable-object)) ()
  #@(drop (call $fill-array-region-cl (local.get $array) (call $int (local.get $first)) (call $int (local.get $count)) (local.get $value))))

(define-runtime-function $index-error (($index :nullable-object) ($bound i32)) ()
  #@(return_call $array-subscript-error
    (call $cons2 (ref.null eq) (local.get $index) (call $cons (call $int (local.get $bound)) (ref.null eq)))
    ,(clos-library-reference :index-bounds) (i32.const ,(runtime-error-code :expected-designator))))

(define-runtime-function $elt-element
    (($sequence :nullable-object) ($index :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($n i32) ($i i32) ($length i32))
  #@(local.set $n (call $natural-count (local.get $index)))
  #@(if (call $arrayp-native (local.get $sequence))
    (then (local.set $length (call $array-sequence-length (local.get $sequence)))
      (if (i32.ge_u (local.get $n) (local.get $length)) (then (call $index-error (local.get $index) (local.get $length))))
      (return (call $array-raw-element (local.get $sequence) (local.get $n) (local.get $value) (local.get $write)))))
  #@(block $positioned (loop $skip (br_if $positioned (i32.eq (local.get $i) (local.get $n)))
    (if (ref.is_null (local.get $sequence)) (then (call $index-error (local.get $index) (local.get $i))))
    (local.set $sequence (call $cdr (local.get $sequence)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $skip)))
  #@(call $require-list (local.get $sequence))
  #@(if (ref.is_null (local.get $sequence)) (then (call $index-error (local.get $index) (local.get $i))))
  #@(if (local.get $write)
    (then (struct.set $cons $car (ref.cast (ref $cons) (local.get $sequence)) (local.get $value)) (return (local.get $value))))
  #@(call $car (local.get $sequence)))

(define-runtime-function $character-element
    (($string :nullable-object) ($index :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  #@(if (i32.eqz (call $stringp-native (local.get $string)))
    (then (call $list-type-error (local.get $string) (i32.const ,(runtime-symbol-id 'string)))))
  #@(call $array-element (local.get $string) (local.get $index) (local.get $value) (local.get $write)))

(defun $array-bit-check-cl ()
  (runtime-function-definition '$array-bit-check-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$array-bit-check-cl 'miricl-runtime:checked-bit-array-value))))

(define-runtime-function $array-bit-check (($array :nullable-object) ($simple i32)) ()
  #@(drop (call $array-bit-check-cl (local.get $array) (call $bool (local.get $simple)))))

(define-runtime-function $array-kind-type (($kind i32)) (:nullable-object)
  (:locals ($width i32))
  (wat-fail-when #@(i32.gt_u (local.get $kind) (i32.const 38)) :malformed-type)
  (apply #'runtime-wat-sequence
    (loop for (kind name) in '((0 t) (1 character) (2 bit) (4 fixnum) (5 double-float) (7 single-float))
          collect #@(if (i32.eq (local.get $kind) (i32.const ,kind))
                        (then (return (call $symbol (i32.const ,(runtime-symbol-id name))))))))
  #@(if (i32.eq (local.get $kind) (i32.const 3)) (then (return (ref.null eq))))
  ;; (MOD 1) is the singleton zero. An unsigned-byte width must be positive.
  #@(if (i32.eq (local.get $kind) (i32.const 8))
        (then (return (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id 'mod)))
                       (call $int (i32.const 1)) (ref.null eq)))))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(call $cons2 (call $symbol (select (i32.const ,(runtime-symbol-id 'signed-byte))
                                      (i32.const ,(runtime-symbol-id 'unsigned-byte))
                                      (i32.lt_s (local.get $width) (i32.const 0))))
    (call $int (select (i32.sub (i32.const 0) (local.get $width)) (local.get $width)
                       (i32.lt_s (local.get $width) (i32.const 0)))) (ref.null eq)))

(define-runtime-function $array-equal-native
    (($a :nullable-object) ($b :nullable-object) ($fold i32)) (i32)
  (:locals ($rank i32) ($length i32) ($i i32) ($kind i32) ($difference i32))
  #@(if (i32.eqz (i32.and (call $arrayp-native (local.get $a)) (call $arrayp-native (local.get $b))))
    (then (return (i32.const 0))))
  #@(local.set $rank (call $array-rank-value (local.get $a)))
  #@(if (i32.ne (local.get $rank) (call $array-rank-value (local.get $b))) (then (return (i32.const 0))))
  #@(if (i32.eqz (local.get $fold))
    (then
      (if (i32.ne (local.get $rank) (i32.const 1)) (then (return (i32.const 0))))
      (local.set $kind (call $array-kind (local.get $a)))
      (if (i32.eq (local.get $kind) (i32.const 2))
        (then (if (i32.ne (call $array-kind (local.get $b)) (i32.const 2)) (then (return (i32.const 0)))))
        (else (if (i32.eqz (i32.and (call $stringp-native (local.get $a)) (call $stringp-native (local.get $b))))
          (then (return (i32.const 0))))))))
  #@(if (i32.eq (local.get $rank) (i32.const 1))
    (then (local.set $length (call $array-sequence-length (local.get $a)))
      (if (i32.ne (local.get $length) (call $array-sequence-length (local.get $b))) (then (return (i32.const 0)))))
    (else
      (block $shaped (loop $shape (br_if $shaped (i32.eq (local.get $i) (local.get $rank)))
        (if (i32.ne (call $array-dimension-value (local.get $a) (local.get $i))
                     (call $array-dimension-value (local.get $b) (local.get $i))) (then (return (i32.const 0))))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $shape)))
      (local.set $length (call $array-length (local.get $a)))))
  #@(local.set $i (i32.const 0))
  #@(if (local.get $length)
    (then
      (call $packed-compare-strips (local.get $a) (local.get $b)
        (i32.const 0) (i32.const 0) (local.get $length) (i32.eq (local.get $rank) (i32.const 1))
        (i32.const ,+packed-scan-invert+) (local.get $fold) (i32.const 0) (i32.const 0))
      (local.set $difference) (local.set $i)
      (if (i32.ne (local.get $difference) (i32.const -2))
        (then (return (i32.eq (local.get $difference) (i32.const -1)))))))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    ;; A Unicode or layout miss can leave the entire remaining input to
    ;; this loop. Each pair can recursively compare arbitrarily large objects.
    (call $thread-checkpoint)
    (if (i32.eqz (if (result i32) (local.get $fold)
      (then (call $object-equalp
        (call $array-raw-element (local.get $a) (local.get $i) (ref.null eq) (i32.const 0))
        (call $array-raw-element (local.get $b) (local.get $i) (ref.null eq) (i32.const 0))))
      (else (call $eql
        (call $array-raw-element (local.get $a) (local.get $i) (ref.null eq) (i32.const 0))
        (call $array-raw-element (local.get $b) (local.get $i) (ref.null eq) (i32.const 0))))))
      (then (return (i32.const 0))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(i32.const 1))

(define-runtime-function $hash-array-code (($test i32) ($array :nullable-object) ($depth i32)) (i32)
  (:locals ($rank i32) ($length i32) ($kind i32) ($hash i32) ($characters i32) ($fold i32) ($i i32) ($value :nullable-object))
  #@(local.set $fold (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'equalp))))
  #@(local.set $rank (call $array-rank-value (local.get $array)))
  #@(local.set $kind (call $array-kind (local.get $array)))
  ;; Public SXHASH must agree for equal bit vectors, including differently
  ;; displaced ones. The bounded placement sampler hashes logical bit values
  ;; and the active length, independently of padding, backing and identity.
  #@(if (i32.and (i32.eqz (local.get $test))
        (i32.and (i32.eq (local.get $rank) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 2))))
    (then (return_call $strong-hash-placement-code (i32.const ,(runtime-symbol-id 'equal)) (local.get $array))))
  #@(if (i32.and (i32.eq (local.get $rank) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 3)))
    (then (local.set $kind (i32.const 1))))
  #@(if (i32.eqz (local.get $fold))
    (then
      (if (i32.or (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))
            (i32.or (i32.ne (local.get $rank) (i32.const 1))
              (i32.or (i32.ge_u (local.get $kind) (i32.const 3)) (i32.eqz (local.get $kind)))))
        (then (return (call $hash-mix (i32.const -2128831035)
          (if (result i32) (local.get $test) (then (call $placement-identity-word (local.get $array))) (else (i32.const 34)))))))))
  #@(local.set $length (if (result i32) (i32.eq (local.get $rank) (i32.const 1))
    (then (call $array-sequence-length (local.get $array))) (else (call $array-length (local.get $array)))))
  #@(if (i32.eq (local.get $rank) (i32.const 1))
    (then
      (local.set $characters (i32.eq (local.get $kind) (i32.const 1)))
      (if (i32.and (local.get $fold) (i32.or (i32.eqz (local.get $kind)) (i32.eqz (local.get $length))))
        (then (local.set $characters (i32.const 1))
          (block $checked (loop $check (br_if $checked (i32.eq (local.get $i) (local.get $length)))
            (if (i32.ne (call $tag (call $array-raw-element (local.get $array) (local.get $i) (ref.null eq) (i32.const 0))) (i32.const 16))
              (then (local.set $characters (i32.const 0)) (br $checked)))
            (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $check)))))
      (local.set $hash (call $hash-mix (i32.const -2128831035)
        (select (i32.const 10) (select (i32.const 34) (i32.const 36) (local.get $fold)) (local.get $characters))))
      (if (i32.and (local.get $characters) (i32.eqz (local.get $fold)))
        (then
          (call $array-check-raw-read-miss (local.get $array))
          (return_call $hash-avalanche32 (call $hash-character-region (local.get $array)
            (i32.const 0) (local.get $length) (local.get $hash))))))
    (else
      (local.set $hash (call $hash-mix (i32.const -2128831035) (i32.const 35)))
      (local.set $hash (call $hash-mix (local.get $hash) (local.get $rank)))
      (local.set $i (i32.const 0))
      (block $shaped (loop $shape (br_if $shaped (i32.eq (local.get $i) (local.get $rank)))
        (local.set $hash (call $hash-mix (local.get $hash) (call $array-dimension-value (local.get $array) (local.get $i))))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $shape)))))
  #@(if (i32.and (local.get $fold) (i32.eqz (local.get $characters)))
    (then (if (i32.eqz (local.get $depth)) (then (return (local.get $hash))))
      (if (i32.gt_u (local.get $length) (i32.const 16)) (then (local.set $length (i32.const 16))))))
  #@(local.set $i (i32.const 0))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (local.set $value (call $array-raw-element (local.get $array) (local.get $i) (ref.null eq) (i32.const 0)))
    (local.set $hash (call $hash-mix (local.get $hash)
      (if (result i32) (local.get $characters)
        (then (if (result i32) (local.get $fold)
          (then (call $string-upcase-code (call $value-n (local.get $value)))) (else (call $value-n (local.get $value)))))
        (else (if (result i32) (local.get $fold)
          (then (call $hash-code (local.get $test) (local.get $value) (i32.sub (local.get $depth) (i32.const 1))))
          (else (call $bit-value (local.get $value))))))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $hash))

(define-runtime-function $string-contents (($string :nullable-object)) (:nullable-object)
  (:locals ($length i32) ($i i32) ($data :object))
  #@(if (i32.eq (call $tag (local.get $string)) (i32.const 10)) (then (return (local.get $string))))
  #@(if (i32.eqz (call $stringp-native (local.get $string)))
    (then (call $list-type-error (local.get $string) (i32.const ,(runtime-symbol-id 'string)))))
  #@(local.set $length (call $array-sequence-length (local.get $string)))
  #@(local.set $data (call $simple-string-new (local.get $length) (i32.const 0) (i32.const 0)))
  #@(if (call $try-array-copy-region (local.get $data) (local.get $string)
      (i32.const 0) (i32.const 0) (local.get $length) (i32.const 1))
    (then (return (local.get $data))))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (call $simple-string-set-code (local.get $data) (local.get $i) (call $value-n (call $array-raw-element (local.get $string) (local.get $i) (ref.null eq) (i32.const 0))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $data))

(define-runtime-function $array-construction-apply (($args :nullable-object) ($adjust i32)) (:nullable-object)
  (:locals ($dimensions :nullable-object) ($element :nullable-object) ($initial :nullable-object)
           ($contents :nullable-object) ($fill :nullable-object) ($displaced :nullable-object) ($offset :nullable-object)
           ($old :nullable-object) ($scan :nullable-object) ($keyword :nullable-object) ($value :nullable-object)
           ($seen i32) ($id i32) ($unknown i32) ($offender :nullable-object) ($allow i32) ($adjustable i32))
  #@(if (local.get $adjust)
    (then ,(wat-arity 2 2147483647)
      (local.set $old (call $car (local.get $args)))
      (drop (call $array-length (local.get $old)))
      (local.set $dimensions (call $car (call $cdr (local.get $args))))
      (local.set $element (call $array-kind-type (call $array-kind (local.get $old))))
      (local.set $scan (call $cdr (call $cdr (local.get $args)))))
    (else ,(wat-arity 1 2147483647)
      (local.set $dimensions (call $car (local.get $args)))
      (local.set $element (call $symbol (i32.const 1)))
      (local.set $scan (call $cdr (local.get $args)))))
  #@(local.set $offset (call $int (i32.const 0)))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $scan)))
    (local.set $keyword (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
    ,(wat-fail-when #@(ref.is_null (local.get $scan)) :wrong-arity :odd-keywords #@(local.get $keyword))
    (local.set $value (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
    (local.set $id (call $id (local.get $keyword)))
    ,(runtime-wat-forms
      (loop for (keyword variable) in '((:element-type $element) (:initial-element $initial)
             (:initial-contents $contents) (:adjustable $adjustable) (:fill-pointer $fill)
             (:displaced-to $displaced) (:displaced-index-offset $offset) (:allow-other-keys $allow))
        for bit = 1 then (* bit 2) collect
        `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id keyword)))
          (then
            ,@(when (eq keyword :adjustable)
                '((if (local.get $adjust) (then (local.set $unknown (i32.const 1))
                                               (local.set $offender (local.get $keyword)) (br $keys)))))
            (if (i32.eqz (i32.and (local.get $seen) (i32.const ,bit)))
              (then (local.set ,variable ,(if (member variable '($adjustable $allow))
                '(i32.eqz (ref.is_null (local.get $value))) '(local.get $value)))
                (local.set $seen (i32.or (local.get $seen) (i32.const ,bit)))))
            (br $keys)))))
    (local.set $offender (local.get $keyword)) (local.set $unknown (i32.const 1)) (br $keys)))
  #@(if (i32.and (local.get $unknown) (i32.eqz (local.get $allow)))
    (then (call $unknown-keyword (local.get $offender))))
  (wat-fail-when #@(i32.or (i32.eq (i32.and (local.get $seen) (i32.const 6)) (i32.const 6))
    (i32.or (i32.and (i32.eqz (ref.is_null (local.get $displaced))) (i32.ne (i32.and (local.get $seen) (i32.const 6)) (i32.const 0)))
      (i32.and (i32.ne (i32.and (local.get $seen) (i32.const 64)) (i32.const 0)) (ref.is_null (local.get $displaced))))) :wrong-arity :array-options)
  #@(if (local.get $adjust)
    (then (return (call $adjust-array-native (local.get $old) (local.get $dimensions) (local.get $element)
      (local.get $initial) (local.get $contents) (i32.and (i32.shr_u (local.get $seen) (i32.const 1)) (i32.const 3))
      (local.get $fill) (local.get $displaced) (local.get $offset)))))
  #@(call $make-array-native (local.get $dimensions) (call $upgraded-array-kind (local.get $element))
    (local.get $initial) (local.get $contents) (i32.and (i32.shr_u (local.get $seen) (i32.const 1)) (i32.const 3))
    (local.get $adjustable) (local.get $fill) (local.get $displaced) (local.get $offset) (local.get $element)))

(define-runtime-section array-runtime-wat ()
  #@(global $array-widths (ref $digits) (array.new_fixed $digits 39
    ,@(loop for kind below 39 collect
        `(i32.const ,(or (miricl-runtime::array-integer-kind-width kind) 0)))))
  ;; Smallest requested signed/unsigned byte width that upgrades to KIND,
  ;; generated from the same target mapping used by the array constructor.
  #@(global $packed-map-min-widths (ref $digits) (array.new_fixed $digits 39
    ,@(loop for kind below 39
            for width = (miricl-runtime::array-integer-kind-width kind)
            collect `(i32.const ,(or (and width (loop for bits from 1 to (abs width)
              when (eql kind (miricl-runtime::%array-upgrade-width-kind (minusp width) bits))
                return bits)) 0)))))
  #@(global $array-scales (ref $digits) (array.new_fixed $digits 39
    ,@(loop for kind below 39
            for width = (case kind ((1 7) 32) (5 64)
                          (otherwise (abs (or (miricl-runtime::array-integer-kind-width kind) 0))))
            collect `(i32.const ,(integer-length (max 0 (1- width)))))))
  #@(global $array-upgrade-metadata-function (mut (ref null eq)) (ref.null eq))
  ($upgraded-array-kind-cl) ($upgraded-array-kind-environment)
  ($array-upgrade-metadata-function) ($array-upgrade-metadata-primitive)
  ($array-upgrade-metadata-value) ($array-upgrade-endpoint-check)
  ($arrayp-native) ($array-shape) ($array-rank-value) ($vectorp-native)
  ($array-flags-kind) ($array-kind-flags) ($array-kind)
  ($array-simple-p) ($stringp-native) ($upgraded-array-kind)
  ($array-length) ($array-dimension-value) ($array-sequence-length)
  ($bit-value-cl) ($bit-value) ($make-bit-vector) ($array-integer-lane) ($array-pack-integer) ($array-pack-value) ($array-extend-lane)
  ($array-box-wide) ($array-store-integer64) ($array-packed-element) ($packed-splat) ($packed-new)
  ($array-word-get) ($array-word-set) ($array-slot-get) ($array-slot-set) ($array-block-count)
  ($array-kind-scale) ($packed-blocks) ($packed-octet) ($packed-fixnum)
  ($packed-capacity) ($array-numeric-capacity) ($array-numeric-get) ($array-numeric-new)
  ($array-rank1-integer-element) ($array-rank1-integer-element64) ($array-numeric-request-p)
  ($array-rank1-header-dimension) ($array-rank1-numeric-backing)
  ($array-rank1-dimension) ($array-rank1-index) ($array-rank1-index64)
  ($array-check-raw-read-miss) ($array-shape-query) ($array-header-extent) ($array-storage-capacity) ($array-check-header-layout)
  ($array-region) ($packed-region) ($packed-bulk-inert-p) ($packed-region-parts)
  ($packed-low-word-mask) ($packed-block-mask) ($packed-fringe-mask) ($packed-write-fringe)
  ($packed-fill-region) ($packed-invalid-characters) ($packed-scan-fallback-lanes) ($packed-payload-valid-p)
  ($packed-match-lanes) ($packed-align-block) ($packed-logical-lanes) ($packed-eql-needle)
  ($packed-ascii-uppercase) ($packed-character-item-scan) ($packed-match-scan)
  ($vector-identity-scan) ($vector-item-scan) ($packed-held-scan)
  ($packed-item-strip) ($try-packed-item-scan) ($packed-item-scan-strips) ($try-packed-compare) ($packed-compare-strips)
  ($packed-copy-fringe) ($packed-copy-shifted-region) ($packed-copy-region) ($packed-same-phase-p)
  ($array-position-probe) ($array-fixed-position) ($array-raw-element) ($array-storage-element)
  ($array-checked-character-code) ($array-header-element) ($array-element) ($sequence-value)
  ($array-construction-apply) ($array-subscript-index-cl) ($array-subscript-error) ($array-subscript-index)
  ($array-new) ($array-contents-length-cl) ($array-contents-length) ($array-initialize-contents) ($make-array-native)
  ($index-error) ($elt-element) ($character-element) ($array-bit-check-cl) ($array-bit-check) ($array-kind-type)
  ($array-equal-native) ($hash-array-code) ($string-contents)
  ($require-fill-pointer-cl) ($require-fill-pointer) ($array-fill-pointer) ($array-apply) ($sequence-allocate-like-cl) ($sequence-allocate-like) ($packed-reverse-block) ($packed-reverse-store) ($packed-reverse-region)
  ($reverse-array-sequence-cl) ($reverse-array-sequence) ($fill-array-region-cl) ($fill-array-region)
  ($print-array-content) ($print-array) ($read-bit-vector) ($write-bit-vector) ($read-array) ($write-array))
