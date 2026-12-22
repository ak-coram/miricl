;;;; Numeric tower: integers, ratios, floats, and complex arithmetic.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Operands are immutable integer magnitudes, and the accumulators belong
;; to this call. One step handles a fixed number of digits; nested products
;; and quotient estimates bound their inner terms independently.
(defun wat-limb-loop (count step)
  (wat-fragment
    #@(block $limbs-done
      (local.set $limb-remaining ,(wat-fragment count))
      (loop $limb-chunk
        (br_if $limbs-done (i32.eqz (local.get $limb-remaining)))
        (local.set $limb-strip (call $unit-strip-limit (local.get $limb-remaining)))
        (local.set $limb-left (local.get $limb-strip))
        (loop $limb
          ,(wat-fragment step)
          (local.set $limb-left (i32.sub (local.get $limb-left) (i32.const 1)))
          (br_if $limb (local.get $limb-left)))
        (local.set $limb-remaining (i32.sub (local.get $limb-remaining) (local.get $limb-strip)))
        (call $sequence-strip-complete (local.get $limb-strip) (i32.const 1))
        (br $limb-chunk)))))

;; Integers have three representations: immediate signed i31,
;; boxed signed i64, then immutable signed-magnitude base-2^15 bignums.
;; The common object layout and the portable digit transport remain independent
;; of these representations. Only the boxed scalar subtype has an i64 field.
;;
;; Bias the entire signed i31 interval into [0,2^31). Unsigned comparison
;; also rejects values below -2^30 and any wraparound at the i64 limits.
(defun wat-materialize-int64 (bits)
  (wat-fragment #@(if (result (ref eq))
    (i64.lt_u (i64.add (local.get ,bits) (i64.const 1073741824)) (i64.const 2147483648))
    (then (ref.i31 (i32.wrap_i64 (local.get ,bits))))
    (else (call $box-int64 (local.get ,bits))))))

(define-runtime-function $int64 (($value i64)) (:object)
  (wat-materialize-int64 '$value))

;; Arithmetic which has reached the scalar i64 tier keeps that tier, even
;; when cancellation produces a value in the immediate range.
(define-runtime-function $box-int64 (($value i64)) (:object)
  #@(struct.new $fixnum (call $allocate-object-tag (i32.const 1))
    (i32.sub (i64.gt_s (local.get $value) (i64.const 0)) (i64.lt_s (local.get $value) (i64.const 0)))
    (f64.const 0) (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $value)))

(define-runtime-function $int (($n i32)) (:object)
  #@(call $int64 (i64.extend_i32_s (local.get $n))))

(define-runtime-function $scalar-integer-p (($x :nullable-object)) (i32)
  #@(i32.or (ref.test (ref i31) (local.get $x)) (ref.test (ref $fixnum) (local.get $x))))

(define-runtime-function $scalar-integer-value (($x :nullable-object)) (i64)
  ;; Linked callers share this null check before either scalar extraction.
  #@(if (result i64) (ref.test (ref i31) (ref.as_non_null (local.get $x)))
    (then (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $x)))))
    (else (struct.get $fixnum $value (ref.cast (ref $fixnum) (local.get $x))))))

(define-runtime-function $decode-scalar-integer (($x :nullable-object)) (i64 i32)
  (:locals ($boxed (ref $fixnum)) ($value i64))
  ;; Each cast also establishes the corresponding representation. A foreign
  ;; canonical boxed scalar still needs the Lisp integer tag before extraction.
  #@(block $miss (result (ref null eq))
    (local.set $boxed
      (br_on_cast_fail $miss (ref null eq) (ref $fixnum)
        (block $try-boxed (result (ref null eq))
          (return (i64.extend_i32_s (i31.get_s
            (br_on_cast_fail $try-boxed (ref null eq) (ref i31) (local.get $x))))
            (i32.const 0)))))
    (local.set $value (struct.get $fixnum $value (local.get $boxed)))
    (if (i32.and
          (i32.and (ref.is_null (struct.get $obj $digits (local.get $boxed)))
            (i32.eq (i32.and (struct.get $obj $tag (local.get $boxed)) (i32.const 63)) (i32.const 1)))
          (i32.eq (struct.get $obj $n (local.get $boxed))
            (i32.sub (i64.gt_s (local.get $value) (i64.const 0))
                     (i64.lt_s (local.get $value) (i64.const 0)))))
      (then (return (local.get $value) (i32.const 0))))
    (ref.null eq))
  #@(drop)
  #@(i64.const 0)
  #@(i32.const 1))

(defun wat-decode-scalar-integer (source destination miss)
  ;; A miss branches before assigning the payload and leaves SOURCE intact.
  (runtime-wat-sequence
    #@(call $decode-scalar-integer (local.get ,source))
    #@(br_if ,miss)
    #@(local.set ,destination)))

(defun unsigned-scalar-magnitude-wat (value)
  ;; MIN-I64's magnitude is an unsigned i64; no signed ABS or division traps.
  (wat-fragment #@(select (i64.sub (i64.const 0) (local.get ,value)) (local.get ,value)
                    (i64.lt_s (local.get ,value) (i64.const 0)))))

(define-runtime-function $magnitude64 (($x :object)) (i64)
  (:locals ($value i64))
  #@(local.set $value (call $scalar-integer-value (local.get $x)))
  (unsigned-scalar-magnitude-wat '$value))

(define-runtime-function $integer-length (($x :object)) (i32)
  (:locals ($bits i32))
  #@(if (call $scalar-integer-p (local.get $x))
    (then (local.set $bits (i32.sub (i32.const 64) (i32.wrap_i64 (i64.clz (call $magnitude64 (local.get $x))))))
      (return (select (i32.div_u (i32.add (local.get $bits) (i32.const 14)) (i32.const 15))
        (i32.const 1) (local.get $bits)))))
  #@(array.len (struct.get $obj $digits (ref.cast (ref $obj) (local.get $x)))))

(define-runtime-function $digit (($x :object) ($i i32)) (i32)
  #@(if (call $scalar-integer-p (local.get $x))
    (then
      (if (i32.ge_u (local.get $i) (i32.const 5)) (then (return (i32.const 0))))
      (return (i32.and (i32.wrap_i64 (i64.shr_u (call $magnitude64 (local.get $x))
        (i64.extend_i32_u (i32.mul (local.get $i) (i32.const 15))))) (i32.const 32767)))))
  #@(if (result i32) (i32.lt_u (local.get $i) (call $integer-length (local.get $x)))
    (then (array.get $digits (struct.get $obj $digits (ref.cast (ref $obj) (local.get $x))) (local.get $i)))
    (else (i32.const 0))))

(define-runtime-function $normalized-digit-length (($digits :digits) ($length i32)) (i32)
  (:locals ($strip i32) ($left i32))
  #@(loop $next
    (if (i32.le_u (local.get $length) (i32.const 1)) (then (return (local.get $length))))
    (if (array.get $digits (local.get $digits) (i32.sub (local.get $length) (i32.const 1))) (then (return (local.get $length))))
    (local.set $strip (call $unit-strip-limit (i32.sub (local.get $length) (i32.const 1))))
    (local.set $left (local.get $strip))
    (block $nonzero (loop $trim
      (br_if $nonzero (array.get $digits (local.get $digits) (i32.sub (local.get $length) (i32.const 1))))
      (local.set $length (i32.sub (local.get $length) (i32.const 1)))
      (local.set $left (i32.sub (local.get $left) (i32.const 1)))
      (br_if $trim (local.get $left))))
    (call $sequence-strip-complete (i32.sub (local.get $strip) (local.get $left)) (i32.const 1))
    (br $next))
  #@(unreachable))

(define-runtime-function $copy-private-digits (($target :digits) ($source :digits) ($length i32)) ()
  (:locals ($i i32) ($strip i32))
  #@(if (i32.le_u (local.get $length) (i32.const 32))
    (then (array.copy $digits $digits (local.get $target) (i32.const 0) (local.get $source) (i32.const 0) (local.get $length)) (return)))
  #@(loop $next
    (local.set $strip (call $unit-strip-limit (i32.sub (local.get $length) (local.get $i))))
    (array.copy $digits $digits (local.get $target) (local.get $i) (local.get $source) (local.get $i) (local.get $strip))
    (local.set $i (i32.add (local.get $i) (local.get $strip)))
    (call $sequence-strip-complete (local.get $strip) (i32.const 1))
    (br_if $next (i32.lt_u (local.get $i) (local.get $length)))))

(define-runtime-function $integer-normalized
    (($sign i32) ($digits :digits) ($wide i32)) (:object)
  (:locals ($length i32) ($trimmed :digits) ($bits i64) ($i i32) ($high i32))
  #@(local.set $length (call $normalized-digit-length (local.get $digits) (array.len (local.get $digits))))
  #@(if (i32.or (i32.eqz (local.get $sign))
        (i32.and (i32.eq (local.get $length) (i32.const 1)) (i32.eqz (array.get $digits (local.get $digits) (i32.const 0)))))
    (then (return (if (result (ref eq)) (local.get $wide)
      (then (call $box-int64 (i64.const 0))) (else (ref.i31 (i32.const 0)))))))
  #@(local.set $high (array.get $digits (local.get $digits) (i32.sub (local.get $length) (i32.const 1))))
  #@(if (i32.or (i32.lt_u (local.get $length) (i32.const 5))
        (i32.and (i32.eq (local.get $length) (i32.const 5)) (i32.le_u (local.get $high) (i32.const 8))))
    (then
      (local.set $i (local.get $length))
      (block $loaded (loop $load (br_if $loaded (i32.eqz (local.get $i)))
        (local.set $i (i32.sub (local.get $i) (i32.const 1)))
        (local.set $bits (i64.or (i64.shl (local.get $bits) (i64.const 15))
          (i64.extend_i32_u (array.get $digits (local.get $digits) (local.get $i))))) (br $load)))
      (if (i32.or (i64.ge_s (local.get $bits) (i64.const 0))
            (i32.and (i32.lt_s (local.get $sign) (i32.const 0)) (i64.eq (local.get $bits) (i64.const -9223372036854775808))))
        (then
          (local.set $bits (select (i64.sub (i64.const 0) (local.get $bits)) (local.get $bits)
            (i32.lt_s (local.get $sign) (i32.const 0))))
          (return (if (result (ref eq)) (local.get $wide)
            (then (call $box-int64 (local.get $bits)))
            (else (call $int64 (local.get $bits)))))))))
  #@(local.set $trimmed (local.get $digits))
  #@(if (i32.ne (local.get $length) (array.len (local.get $digits)))
    (then (local.set $trimmed (array.new_default $digits (local.get $length)))
      (call $copy-private-digits (local.get $trimmed) (local.get $digits) (local.get $length))))
  (wat-new-object :integer :n #@(local.get $sign) :digits #@(local.get $trimmed)))

(define-runtime-function $integer (($sign i32) ($digits :digits)) (:object)
  ;; Fresh source and transport integers may use the immediate tier.
  #@(call $integer-normalized (local.get $sign) (local.get $digits) (i32.const 0)))

(define-runtime-function $wide-integer (($sign i32) ($digits :digits)) (:object)
  ;; Arithmetic digit results normalize to boxed i64, never to immediate i31.
  #@(call $integer-normalized (local.get $sign) (local.get $digits) (i32.const 1)))

(define-runtime-function $small-integer-value (($x :object)) (i32)
  ;; Callers prove scalar storage and a signed i32 value.
  #@(i32.wrap_i64 (call $scalar-integer-value (local.get $x))))

(define-runtime-function $negative (($x :object)) (:object)
  (:locals ($value i64))
  #@(if (ref.test (ref i31) (local.get $x))
    (then (return (call $int (i32.sub (i32.const 0)
      (i31.get_s (ref.cast (ref i31) (local.get $x))))))))
  #@(if (call $scalar-integer-p (local.get $x))
    (then (local.set $value (call $scalar-integer-value (local.get $x)))
      (if (i64.eq (local.get $value) (i64.const -9223372036854775808))
        (then (return (call $uint64 (local.get $value)))))
      (return (call $box-int64 (i64.sub (i64.const 0) (local.get $value))))))
  ;; Negating positive 2^63 demotes to MIN-I64; other bignums retain their digits.
  #@(call $wide-integer (i32.sub (i32.const 0) (call $value-n (local.get $x)))
    (ref.as_non_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $x))))))

(define-runtime-function $iabs
    (($x :object))
    (:object)
  #@(if (result (ref eq)) (i32.lt_s (call $value-n (local.get $x)) (i32.const 0))
      (then (call $negative (local.get $x))) (else (local.get $x))))

(define-runtime-function $cmpabs
    (($a :object) ($b :object))
    (i32)
  (:locals ($na i32)
           ($nb i32)
           ($i i32)
           ($x i32)
           ($y i32))
  #@(local.set $na (call $integer-length (ref.as_non_null (local.get $a))))
  #@(local.set $nb (call $integer-length (ref.as_non_null (local.get $b))))
  #@(if (i32.ne (local.get $na) (local.get $nb))
      (then (return (select (i32.const -1) (i32.const 1) (i32.lt_u (local.get $na) (local.get $nb))))))
  #@(local.set $i (local.get $na))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $i)))
    (local.set $i (i32.sub (local.get $i) (i32.const 1)))
    (local.set $x (call $digit (local.get $a) (local.get $i)))
    (local.set $y (call $digit (local.get $b) (local.get $i)))
    (if (i32.ne (local.get $x) (local.get $y))
        (then (return (select (i32.const -1) (i32.const 1) (i32.lt_u (local.get $x) (local.get $y))))))
    (br $next)))
  #@(i32.const 0))

;; Wide comparisons can service a checkpoint. The private synchronous
;; comparator remains available to callers with an outstanding observation.
(define-runtime-function $compare-magnitudes (($a :object) ($b :object)) (i32)
  (:locals ($i i32) ($x i32) ($y i32) ($limb-remaining i32) ($limb-strip i32) ($limb-left i32))
  #@(local.set $i (call $integer-length (local.get $a)))
  #@(if (i32.or (i32.lt_u (local.get $i) (i32.const 16))
        (i32.ne (local.get $i) (call $integer-length (local.get $b))))
    (then (return_call $cmpabs (local.get $a) (local.get $b))))
  (wat-limb-loop #@(local.get $i) #@(block
    (local.set $i (i32.sub (local.get $i) (i32.const 1)))
    (local.set $x (call $digit (local.get $a) (local.get $i)))
    (local.set $y (call $digit (local.get $b) (local.get $i)))
    (if (i32.ne (local.get $x) (local.get $y))
      (then
        (call $sequence-strip-complete
          (i32.add (i32.sub (local.get $limb-strip) (local.get $limb-left)) (i32.const 1)) (i32.const 1))
        (return (select (i32.const -1) (i32.const 1) (i32.lt_u (local.get $x) (local.get $y))))))))
  #@(i32.const 0))

;; Share the same read-only views for sums and products. A scalar has at
;; most five digits, so every scalar shift within its length is below 64.
(defun wat-binary-magnitudes ()
  (runtime-wat-sequence
    #@(local.set $na (call $integer-length (local.get $a)))
    #@(local.set $nb (call $integer-length (local.get $b)))
    #@(if (call $scalar-integer-p (local.get $a))
      (then (local.set $av (call $magnitude64 (local.get $a))))
      (else (local.set $a-digits (struct.get $obj $digits (ref.cast (ref $obj) (local.get $a))))))
    #@(if (call $scalar-integer-p (local.get $b))
      (then (local.set $bv (call $magnitude64 (local.get $b))))
      (else (local.set $b-digits (struct.get $obj $digits (ref.cast (ref $obj) (local.get $b))))))))

(defun wat-magnitude-digit (digits scalar index)
  (wat-fragment #@(if (result i32) (ref.is_null (local.get ,digits))
    (then (i32.and (i32.wrap_i64 (i64.shr_u (local.get ,scalar)
      (i64.extend_i32_u (i32.mul (local.get ,index) (i32.const 15))))) (i32.const 32767)))
    (else (array.get $digits (ref.as_non_null (local.get ,digits)) (local.get ,index))))))

;; Only a final +1 needs another limb. Ordered differences cannot borrow
;; past the high digit. Normalize once, with the actual sign, including -2^63.
(define-runtime-function $finish-add (($sign i32) ($digits :digits) ($carry i32)) (:object)
  (:locals ($n i32) ($grown :digits))
  #@(if (local.get $carry)
    (then
      (local.set $n (array.len (local.get $digits)))
      (local.set $grown (array.new_default $digits (i32.add (local.get $n) (i32.const 1))))
      (call $copy-private-digits (local.get $grown) (local.get $digits) (local.get $n))
      (array.set $digits (local.get $grown) (local.get $n) (i32.const 1))
      (local.set $digits (local.get $grown))))
  #@(return_call $wide-integer (local.get $sign) (local.get $digits)))

;; SIGN * (|A| + FACTOR * |B|). A negative factor requires |A| >= |B|.
(define-runtime-function $addabs
    (($a :object) ($b :object) ($factor i32) ($sign i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($digits :digits) ($av i64) ($bv i64)
           ($a-digits (ref null $digits)) ($b-digits (ref null $digits))
           ($na i32) ($nb i32) ($n i32) ($i i32) ($carry i32) ($v i32))
  (wat-binary-magnitudes)
  #@(local.set $n (select (local.get $na) (local.get $nb) (i32.gt_u (local.get $na) (local.get $nb))))
  #@(local.set $digits (array.new_default $digits (local.get $n)))
  (wat-limb-loop #@(local.get $n) #@(block
    (local.set $v (i32.add (local.get $carry)
      (if (result i32) (i32.lt_u (local.get $i) (local.get $na))
        (then ,(wat-magnitude-digit '$a-digits '$av '$i)) (else (i32.const 0)))))
    (if (i32.lt_u (local.get $i) (local.get $nb))
      (then (local.set $v (i32.add (local.get $v)
        (i32.mul (local.get $factor) ,(wat-magnitude-digit '$b-digits '$bv '$i))))))
    (array.set $digits (local.get $digits) (local.get $i) (i32.and (local.get $v) (i32.const 32767)))
    (local.set $carry (i32.shr_s (local.get $v) (i32.const 15)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(return_call $finish-add (local.get $sign) (local.get $digits) (local.get $carry)))

;; Change the sign of the second operand logically. Negating MIN-I64 as
;; a signed scalar would wrap, and negating a magnitude would box it twice.
(define-runtime-function $wide-sum (($a :object) ($b :object) ($direction i32)) (:object)
  (:locals ($sa i32) ($sb i32) ($order i32) ($source (ref null $digits))
           ($wide :nullable-object) ($sign i32) ($delta i32))
  #@(local.set $sa (call $value-n (local.get $a)))
  #@(if (i32.eqz (local.get $sa))
    (then (if (i32.lt_s (local.get $direction) (i32.const 0))
      (then (return_call $negative (local.get $b))))
      (return (local.get $b))))
  #@(local.set $sb (i32.mul (local.get $direction) (call $value-n (local.get $b))))
  #@(if (i32.eqz (local.get $sb)) (then (return (local.get $a))))
  ;; A three-limb magnitude is at least 2^30. It can absorb every i31
  ;; delta, including MIN-I31 in either order. Digit arrays can also be
  ;; shorter, and a scalar pair can reach this worker on i64 overflow.
  #@(block $general
    (if (ref.test (ref i31) (local.get $b))
      (then
        (local.set $wide (local.get $a))
        (local.set $sign (local.get $sa))
        (local.set $delta (i32.mul (local.get $direction)
          (i31.get_s (ref.cast (ref i31) (local.get $b))))))
      (else
        (br_if $general (i32.eqz (ref.test (ref i31) (local.get $a))))
        (local.set $wide (local.get $b))
        (local.set $sign (local.get $sb))
        (local.set $delta (i31.get_s (ref.cast (ref i31) (local.get $a))))))
    (local.set $source (struct.get $obj $digits (ref.cast (ref $obj) (local.get $wide))))
    (br_if $general (ref.is_null (local.get $source)))
    (br_if $general (i32.lt_u (array.len (local.get $source)) (i32.const 3)))
    (return_call $add-delta (ref.as_non_null (local.get $source))
      (local.get $sign) (i32.mul (local.get $delta) (local.get $sign))))
  #@(if (i32.eq (local.get $sa) (local.get $sb))
    (then (return_call $addabs (local.get $a) (local.get $b) (i32.const 1) (local.get $sa))))
  #@(local.set $order (call $compare-magnitudes (local.get $a) (local.get $b)))
  #@(if (i32.eqz (local.get $order)) (then (return_call $box-int64 (i64.const 0))))
  #@(if (i32.lt_s (local.get $order) (i32.const 0))
    (then (return_call $addabs (local.get $b) (local.get $a) (i32.const -1) (local.get $sb))))
  #@(return_call $addabs (local.get $a) (local.get $b) (i32.const -1) (local.get $sa)))

(define-runtime-function $iadd
    (($a :object) ($b :object))
    (:object)
  (:locals ($av i64) ($bv i64) ($sum i64))
  ;; Two signed i31 values add exactly in i32. No overflow test is needed
  ;; until an operand has already reached the boxed scalar tier.
  #@(if (i32.and (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b)))
    (then (return (call $int (i32.add
      (i31.get_s (ref.cast (ref i31) (local.get $a)))
      (i31.get_s (ref.cast (ref i31) (local.get $b))))))))
  #@(if (i32.and (call $scalar-integer-p (local.get $a)) (call $scalar-integer-p (local.get $b)))
    (then
      (local.set $av (call $scalar-integer-value (local.get $a)))
      (local.set $bv (call $scalar-integer-value (local.get $b)))
      (local.set $sum (i64.add (local.get $av) (local.get $bv)))
      (if (i64.ge_s (i64.and (i64.xor (local.get $av) (local.get $sum))
                             (i64.xor (local.get $bv) (local.get $sum))) (i64.const 0))
        (then (return (call $box-int64 (local.get $sum)))))))
  #@(return_call $wide-sum (local.get $a) (local.get $b) (i32.const 1)))

(define-runtime-function $isub (($a :object) ($b :object)) (:object)
  (:locals ($av i64) ($bv i64) ($difference i64))
  #@(if (i32.and (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b)))
    (then (return (call $int (i32.sub
      (i31.get_s (ref.cast (ref i31) (local.get $a)))
      (i31.get_s (ref.cast (ref i31) (local.get $b))))))))
  #@(if (i32.and (call $scalar-integer-p (local.get $a)) (call $scalar-integer-p (local.get $b)))
    (then
      (local.set $av (call $scalar-integer-value (local.get $a)))
      (local.set $bv (call $scalar-integer-value (local.get $b)))
      (local.set $difference (i64.sub (local.get $av) (local.get $bv)))
      (if (i64.ge_s (i64.and (i64.xor (local.get $av) (local.get $bv))
                             (i64.xor (local.get $av) (local.get $difference))) (i64.const 0))
        (then (return (call $box-int64 (local.get $difference)))))))
  #@(return_call $wide-sum (local.get $a) (local.get $b) (i32.const -1)))

;; The initial signed carry is bounded by 2^30 in magnitude. Even after
;; adding a full 15-bit digit it fits i32. After two digits it is 0 or ±1.
(defun wat-delta-digit ()
  (runtime-wat-sequence
    #@(local.set $value (i32.add (array.get $digits (local.get $source) (local.get $i)) (local.get $carry)))
    #@(array.set $digits (local.get $digits) (local.get $i) (i32.and (local.get $value) (i32.const 32767)))
    #@(local.set $carry (i32.shr_s (local.get $value) (i32.const 15)))
    #@(local.set $i (i32.add (local.get $i) (i32.const 1)))))

(define-runtime-function $add-delta (($source :digits) ($sign i32) ($carry i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($digits :digits) ($n i32) ($i i32) ($value i32))
  #@(local.set $n (array.len (local.get $source)))
  #@(local.set $digits (array.new_default $digits (local.get $n)))
  ;; Short magnitudes need just one bounded pass. For long magnitudes,
  ;; copy in strips and visit only the affected prefix in the second pass.
  #@(if (i32.le_u (local.get $n) (i32.const 32))
    (then (loop $short
      ,(wat-delta-digit)
      (br_if $short (i32.lt_u (local.get $i) (local.get $n)))))
    (else
      (call $copy-private-digits (local.get $digits) (local.get $source) (local.get $n))
      (block $carried
        ,(wat-limb-loop #@(local.get $n) #@(block
          ,(wat-delta-digit)
          (if (i32.eqz (local.get $carry))
            (then
              (call $sequence-strip-complete
                (i32.add (i32.sub (local.get $limb-strip) (local.get $limb-left)) (i32.const 1))
                (i32.const 1))
              (br $carried))))))))
  #@(return_call $finish-add (local.get $sign) (local.get $digits) (local.get $carry)))

;; Successor/predecessor do not need binary numeric dispatch for scalar
;; integers. STEP is the internal constant +1 or -1, never a Lisp argument.
(define-runtime-function $number-step (($x :nullable-object) ($step i32)) (:object)
  (:locals ($value i64) ($object (ref $obj)) ($sign i32))
  #@(if (ref.test (ref i31) (local.get $x))
    (then (return (call $int (i32.add
      (i31.get_s (ref.cast (ref i31) (local.get $x))) (local.get $step))))))
  ;; The raw, held and APPLY entries can supply unchecked integer fields.
  ;; Validate the header and all digits before entering the carry worker.
  #@(block $other
    (br_if $other (i32.eqz (ref.test (ref $obj) (local.get $x))))
    (local.set $object (ref.cast (ref $obj) (local.get $x)))
    (br_if $other (i32.ne ,(wat-header-kind '(local.get $object)) (i32.const 1)))
    (call $check-integer-layout (local.get $object) (i32.const 1))
    (if (ref.test (ref $fixnum) (local.get $object))
      (then
        (local.set $value (struct.get $fixnum $value (ref.cast (ref $fixnum) (local.get $object))))
        (if (i64.ne (local.get $value)
              (select (i64.const 9223372036854775807) (i64.const -9223372036854775808)
                (i32.gt_s (local.get $step) (i32.const 0))))
          (then (return (call $box-int64 (i64.add (local.get $value)
            (i64.extend_i32_s (local.get $step)))))))
        (return_call $iadd (local.get $object) (ref.i31 (local.get $step)))))
    (local.set $sign (struct.get $obj $n (local.get $object)))
    (return_call $add-delta (ref.as_non_null (struct.get $obj $digits (local.get $object)))
      (local.get $sign) (i32.mul (local.get $step) (local.get $sign))))
  #@(drop (call $checked-numeric-layout (local.get $x) (i32.const 5)))
  ;; The rest of the numeric tower retains checked
  ;; arithmetic, including numeric contagion and useful type conditions.
  #@(drop (call $numeric-argument-tag (local.get $x)
    (select (i32.const ,(runtime-symbol-id '1+)) (i32.const ,(runtime-symbol-id '1-))
      (i32.gt_s (local.get $step) (i32.const 0))) (i32.const 1) (i32.const 1)))
  #@(call $op (i32.const 0) (local.get $x) (ref.i31 (local.get $step))))

(define-runtime-function $radix30-bignum-length (($value :object)) (i32)
  ;; Callers exclude scalars first. Validate the object, sign and canonical
  ;; top limb before using the backing length to size a scratch allocation.
  #@(call $check-integer-layout (local.get $value) (i32.const 1))
  (wat-fail-when #@(i32.ne (call $tag (local.get $value)) (i32.const 1)) :malformed-form)
  #@(array.len (struct.get $obj $digits (ref.cast (ref $obj) (local.get $value)))))

(define-runtime-function $radix30-pack
    (($source :object) ($length i32) ($extra i32)) (:digits)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($input :digits) ($scratch :digits) ($i i32) ($j i32) ($lo i32) ($hi i32))
  ;; LENGTH comes from the checked backing above. EXTRA reserves space for
  ;; an optional carry. Pairing also validates each limb before arithmetic.
  ;; The scratch array is local to the arithmetic worker.
  #@(local.set $input
    (ref.as_non_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $source)))))
  #@(local.set $scratch (array.new_default $digits
    (i32.add (i32.shr_u (i32.add (local.get $length) (i32.const 1)) (i32.const 1))
      (local.get $extra))))
  (wat-limb-loop #@(i32.shr_u (i32.add (local.get $length) (i32.const 1)) (i32.const 1)) #@(block
    (local.set $lo (array.get $digits (local.get $input) (local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (local.set $hi (i32.const 0))
    (if (i32.lt_u (local.get $i) (local.get $length))
      (then
        (local.set $hi (array.get $digits (local.get $input) (local.get $i)))
        (local.set $i (i32.add (local.get $i) (i32.const 1)))))
    (if (i32.gt_u (i32.or (local.get $lo) (local.get $hi)) (i32.const 32767))
      (then
        ;; Report the actual bad limb without exposing its malformed bigint to
        ;; Lisp condition printers. Negative i32 digits also fail the check.
        (call $type-fail
          (call $int (select (local.get $lo) (local.get $hi)
            (i32.gt_u (local.get $lo) (i32.const 32767))))
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
            (call $cons (ref.i31 (i32.const 0)) (call $cons (ref.i31 (i32.const 32767)) (ref.null eq))))
          (i32.const ,(runtime-error-code :expected-designator)))
        (unreachable)))
    (array.set $digits (local.get $scratch) (local.get $j)
      (i32.or (local.get $lo) (i32.shl (local.get $hi) (i32.const 15))))
    (local.set $j (i32.add (local.get $j) (i32.const 1)))))
  #@(local.get $scratch))

(define-runtime-function $radix30-box
    (($scratch :digits) ($length i32) ($sign i32) ($wide i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($result :digits) ($head i32) ($length15 i32)
           ($i i32) ($j i32) ($digit i32))
  ;; Allocate the exact number of base-2^15 limbs for the ordinary boxer.
  ;; LENGTH excludes any private high carry slot.
  #@(local.set $length (call $normalized-digit-length (local.get $scratch) (local.get $length)))
  #@(local.set $head (array.get $digits (local.get $scratch) (i32.sub (local.get $length) (i32.const 1))))
  #@(local.set $length15 (i32.sub (i32.shl (local.get $length) (i32.const 1))
    (i32.lt_u (local.get $head) (i32.const 32768))))
  #@(local.set $result (array.new_default $digits (local.get $length15)))
  (wat-limb-loop #@(local.get $length) #@(block
    (local.set $digit (array.get $digits (local.get $scratch) (local.get $i)))
    (array.set $digits (local.get $result) (local.get $j)
      (i32.and (local.get $digit) (i32.const 32767)))
    (local.set $j (i32.add (local.get $j) (i32.const 1)))
    (if (i32.lt_u (local.get $j) (local.get $length15))
      (then
        (array.set $digits (local.get $result) (local.get $j)
          (i32.shr_u (local.get $digit) (i32.const 15)))
        (local.set $j (i32.add (local.get $j) (i32.const 1)))))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(return_call $integer-normalized (local.get $sign) (local.get $result) (local.get $wide)))

;; Both conversions stream low bits first. Read only as far as the
;; prescribed output needs. An incomplete final chunk is zero extended.
(defun wat-repack-magnitude-digits (from to pad)
  (wat-fragment #@(block
      (loop $out
        (block $ready (loop $fill
          (br_if $ready (i32.ge_u (local.get $bits) (i32.const ,to)))
          (if (i32.lt_u (local.get $read) (array.len (local.get $src)))
            (then
              (local.set $bucket (i64.or (local.get $bucket)
                (i64.shl (i64.extend_i32_u (array.get $digits (local.get $src) (local.get $read)))
                         (i64.extend_i32_u (local.get $bits)))))
              (local.set $read (i32.add (local.get $read) (i32.const 1)))))
          (local.set $bits (i32.add (local.get $bits) (i32.const ,from)))
          (br $fill)))
        (array.set $digits (local.get $dst) (i32.add (local.get $write) (i32.const ,pad))
          (i32.and (i32.wrap_i64 (local.get $bucket)) (i32.const ,(1- (ash 1 to)))))
        (local.set $bucket (i64.shr_u (local.get $bucket) (i64.const ,to)))
        (local.set $bits (i32.sub (local.get $bits) (i32.const ,to)))
        (local.set $write (i32.add (local.get $write) (i32.const 1)))
        (br_if $out (i32.lt_u (local.get $write) (local.get $count)))))))

(defun wat-radix28-length (length)
  (wat-fragment
   #@(i32.div_u (i32.add (i32.mul (local.get ,length) (i32.const 15)) (i32.const 27))
                (i32.const 28))))

(define-runtime-function $radix28-pack (($operand :object) ($count i32)) (:digits)
  (:locals ($src :digits) ($dst :digits) ($read i32) ($write i32) ($bits i32) ($bucket i64))
  ;; Leave a zero on either end for the adjacent-column windows.
  #@(local.set $src
    (ref.as_non_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $operand)))))
  #@(local.set $dst (array.new_default $digits (i32.add (local.get $count) (i32.const 2))))
  (wat-repack-magnitude-digits 15 28 1)
  #@(local.get $dst))

(define-runtime-function $radix28-multiply
    (($a :object) ($b :object) ($na i32) ($nb i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($left :digits) ($right :digits) ($product :digits)
           ($src :digits) ($dst :digits) ($windows (ref $array-blocks))
           ($count i32) ($read i32) ($write i32) ($bits i32) ($bucket i64)
           ($output i32) ($square i32) ($middle i32) ($k i32) ($i i32) ($end i32) ($j i32) ($x i32)
           ($w v128) ($s v128) ($lo i64) ($hi i64) ($carry i64) ($center i64))
  ;; Both inputs have validated signs and digits and at most 256 public limbs.
  ;; For B=2^28 there are at most m=138 packed digits per operand. Each
  ;; column plus its incoming carry is at most m*(B-1)^2 + m*(B-1)
  ;; = m*B*(B-1) < 2^64. Its outgoing carry is at most m*(B-1).
  #@(local.set $square (ref.eq (local.get $a) (local.get $b)))
  #@(local.set $output (i32.add (local.get $na) (local.get $nb)))
  #@(local.set $na ,(wat-radix28-length '$na))
  #@(local.set $nb ,(wat-radix28-length '$nb))
  #@(local.set $left (call $radix28-pack (local.get $a) (local.get $na)))
  #@(local.set $right (if (result (ref $digits)) (local.get $square)
      (then (local.get $left))
      (else (call $radix28-pack (local.get $b) (local.get $nb)))))
  ;; For adjacent diagonals k,k+1, the terms for fixed i are x_i
  ;; times y_j,y_{j+1}. The zero digit at either end handles both edges.
  #@(local.set $windows (array.new_default $array-blocks (i32.add (local.get $nb) (i32.const 1))))
  #@(loop $window
      (array.set $array-blocks (local.get $windows) (local.get $j)
        (i32x4.replace_lane 1 (i32x4.splat (array.get $digits (local.get $right) (local.get $j)))
          (array.get $digits (local.get $right) (i32.add (local.get $j) (i32.const 1)))))
      (local.set $j (i32.add (local.get $j) (i32.const 1)))
      (br_if $window (i32.le_u (local.get $j) (local.get $nb))))
  #@(local.set $count (i32.add (local.get $na) (local.get $nb)))
  #@(local.set $product (array.new_default $digits (i32.add (local.get $count) (i32.const 1))))
  #@(loop $pair
    (local.set $s (v128.const i32x4 0 0 0 0))
    (local.set $end (i32.add (local.get $k) (i32.const 2)))
    (local.set $end (select (local.get $na) (local.get $end) (i32.lt_u (local.get $na) (local.get $end))))
    (local.set $middle (i32.shr_u (local.get $k) (i32.const 1)))
    (local.set $end (select (local.get $middle) (local.get $end) (local.get $square)))
    (local.set $i (select (i32.sub (i32.add (local.get $k) (i32.const 1)) (local.get $nb)) (i32.const 0)
                   (i32.ge_u (local.get $k) (local.get $nb))))
    (block $accumulated ,(wat-limb-loop #@(select (i32.sub (local.get $end) (local.get $i)) (i32.const 0) (i32.gt_u (local.get $end) (local.get $i))) #@(block
      (local.set $x (array.get $digits (local.get $left) (i32.add (local.get $i) (i32.const 1))))
      (local.set $j (i32.sub (i32.add (local.get $k) (i32.const 1)) (local.get $i)))
      (local.set $w (array.get $array-blocks (local.get $windows) (local.get $j)))
      (local.set $s (i64x2.add (local.get $s)
        (i64x2.extmul_low_i32x4_u (i32x4.splat (local.get $x)) (local.get $w))))
      (local.set $i (i32.add (local.get $i) (i32.const 1))))))
    (local.set $lo (i64x2.extract_lane 0 (local.get $s)))
    (local.set $hi (i64x2.extract_lane 1 (local.get $s)))
    ;; For even k=2*h the visited rows i<h contain one copy of each
    ;; symmetric pair except the central pair of the odd column. Add the
    ;; center h*h once to the even column and h*(h+1) twice to the odd.
    ;; At the final pair h=m-1, the padded digit at m represents zero.
    (if (local.get $square)
      (then
        (local.set $w (array.get $array-blocks (local.get $windows)
          (i32.add (local.get $middle) (i32.const 1))))
        (local.set $center (i64.extend_i32_u (i32x4.extract_lane 0 (local.get $w))))
        (local.set $lo (i64.add (i64.shl (local.get $lo) (i64.const 1))
          (i64.mul (local.get $center) (local.get $center))))
        (local.set $hi (i64.shl (i64.add (local.get $hi)
          (i64.mul (local.get $center) (i64.extend_i32_u (i32x4.extract_lane 1 (local.get $w)))))
          (i64.const 1)))))
    (local.set $lo (i64.add (local.get $lo) (local.get $carry)))
    (local.set $hi (i64.add (local.get $hi) (i64.shr_u (local.get $lo) (i64.const 28))))
    (array.set $digits (local.get $product) (local.get $k)
      (i32.and (i32.wrap_i64 (local.get $lo)) (i32.const 268435455)))
    (array.set $digits (local.get $product) (i32.add (local.get $k) (i32.const 1))
      (i32.and (i32.wrap_i64 (local.get $hi)) (i32.const 268435455)))
    (local.set $carry (i64.shr_u (local.get $hi) (i64.const 28)))
    (local.set $k (i32.add (local.get $k) (i32.const 2)))
    (br_if $pair (i32.lt_u (local.get $k) (local.get $count))))
  #@(local.set $src (local.get $product))
  #@(local.set $count (local.get $output))
  #@(local.set $dst (array.new_default $digits (local.get $count)))
  (wat-repack-magnitude-digits 28 15 0)
  #@(return_call $integer-normalized (i32.mul (call $value-n (local.get $a)) (call $value-n (local.get $b)))
          (local.get $dst) (i32.const 1)))

(define-runtime-function $radix30-multiply
    (($a :object) ($b :object) ($na i32) ($nb i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($left :digits) ($right :digits) ($product :digits)
           ($i i32) ($j i32) ($k i32) ($size i32)
           ($factor i64) ($mid i64) ($carry i64))
  #@(if (if (result i32) (ref.eq (local.get $a) (local.get $b))
        (then (i32.ge_u (local.get $na) (i32.const 32)))
        (else (i32.and (i32.ge_u (local.get $na) (i32.const 80))
                       (i32.ge_u (local.get $nb) (i32.const 80)))))
    (then (return_call $radix28-multiply (local.get $a) (local.get $b)
            (local.get $na) (local.get $nb))))
  ;; An aliased square can reuse the checked operand snapshot. The product
  ;; always has its own backing.
  #@(local.set $left (call $radix30-pack (local.get $a) (local.get $na) (i32.const 0)))
  #@(local.set $right (if (result (ref $digits)) (ref.eq (local.get $a) (local.get $b))
    (then (local.get $left))
    (else (call $radix30-pack (local.get $b) (local.get $nb) (i32.const 0)))))
  #@(local.set $na (array.len (local.get $left)))
  #@(local.set $nb (array.len (local.get $right)))
  #@(local.set $size (i32.add (local.get $na) (local.get $nb)))
  #@(local.set $product (array.new_default $digits (local.get $size)))
  #@(loop $row
    (local.set $factor (i64.extend_i32_u (array.get $digits (local.get $left) (local.get $i))))
    (local.set $j (i32.const 0))
    (local.set $carry (i64.const 0))
    ,(wat-limb-loop #@(local.get $nb) #@(block
      (local.set $k (i32.add (local.get $i) (local.get $j)))
      ;; (B-1)^2 + 2*(B-1) = B^2-1, where B = 2^30.
      (local.set $mid (i64.add (i64.add (local.get $carry)
        (i64.extend_i32_u (array.get $digits (local.get $product) (local.get $k))))
        (i64.mul (local.get $factor)
          (i64.extend_i32_u (array.get $digits (local.get $right) (local.get $j))))))
      (array.set $digits (local.get $product) (local.get $k)
        (i32.and (i32.wrap_i64 (local.get $mid)) (i32.const 1073741823)))
      (local.set $carry (i64.shr_u (local.get $mid) (i64.const 30)))
      (local.set $j (i32.add (local.get $j) (i32.const 1)))))
    (array.set $digits (local.get $product) (i32.add (local.get $i) (local.get $nb))
      (i32.wrap_i64 (local.get $carry)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (br_if $row (i32.lt_u (local.get $i) (local.get $na))))
  #@(return_call $radix30-box (local.get $product) (local.get $size)
    (i32.mul (call $value-n (local.get $a)) (call $value-n (local.get $b))) (i32.const 1)))

(define-runtime-function $imul
    (($a :object) ($b :object))
    (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($digits :digits) ($av i64) ($bv i64) ($limit i64) ($product64 i64) ($negative i32)
           ($a-digits (ref null $digits)) ($b-digits (ref null $digits))
           ($a-digit i32)
           ($na i32)
           ($nb i32)
           ($i i32)
           ($j i32)
           ($carry i32)
           ($v i32)
           ($k i32))
  ;; An i31 product fits signed i64, including MIN-I31 squared.
  #@(if (i32.and (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b)))
    (then (return (call $int64 (i64.mul
      (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $a))))
      (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $b)))))))))
  #@(if (i32.and (call $scalar-integer-p (local.get $a)) (call $scalar-integer-p (local.get $b)))
    (then
      (local.set $av (call $magnitude64 (local.get $a)))
      (local.set $bv (call $magnitude64 (local.get $b)))
      (if (i64.eqz (local.get $bv)) (then (return (call $box-int64 (i64.const 0)))))
      (local.set $negative (i32.lt_s (i32.mul (call $value-n (local.get $a)) (call $value-n (local.get $b))) (i32.const 0)))
      (local.set $limit (select (i64.const -9223372036854775808) (i64.const 9223372036854775807) (local.get $negative)))
      (if (i64.le_u (local.get $av) (i64.div_u (local.get $limit) (local.get $bv)))
        (then (local.set $product64 (i64.mul (local.get $av) (local.get $bv)))
          (return (call $box-int64 (select (i64.sub (i64.const 0) (local.get $product64))
            (local.get $product64) (local.get $negative))))))))
  #@(block $narrow-multiply
    (br_if $narrow-multiply (i32.or (call $scalar-integer-p (local.get $a))
                                  (call $scalar-integer-p (local.get $b))))
    (local.set $na (call $radix30-bignum-length (local.get $a)))
    (local.set $nb (call $radix30-bignum-length (local.get $b)))
    ;; Converting each operand pays off for sufficiently large, balanced
    ;; products. The upper bound limits work between caller checkpoints
    ;; and keeps radix-28 diagonal sums within unsigned i64.
    (br_if $narrow-multiply
      (i32.or (i32.gt_u (i32.sub (local.get $na) (i32.const 15)) (i32.const 241))
              (i32.gt_u (i32.sub (local.get $nb) (i32.const 15)) (i32.const 241))))
    (br_if $narrow-multiply
      (i32.or (i32.gt_u (local.get $na) (i32.shl (local.get $nb) (i32.const 1)))
              (i32.gt_u (local.get $nb) (i32.shl (local.get $na) (i32.const 1)))))
    (return_call $radix30-multiply (local.get $a) (local.get $b) (local.get $na) (local.get $nb)))
  (wat-binary-magnitudes)
  #@(local.set $digits (array.new_default $digits (i32.add (local.get $na) (local.get $nb))))
  #@(block $done (loop $outer
    (br_if $done (i32.ge_u (local.get $i) (local.get $na)))
    (local.set $a-digit ,(wat-magnitude-digit '$a-digits '$av '$i))
    (local.set $j (i32.const 0)) (local.set $carry (i32.const 0))
    (block $inner-done ,(wat-limb-loop #@(local.get $nb) #@(block
      (local.set $k (i32.add (local.get $i) (local.get $j)))
      (local.set $v (i32.add (local.get $carry)
        (i32.add (array.get $digits (local.get $digits) (local.get $k))
          (i32.mul (local.get $a-digit)
            ,(wat-magnitude-digit '$b-digits '$bv '$j)))))
      (array.set $digits (local.get $digits) (local.get $k) (i32.and (local.get $v) (i32.const 32767)))
      (local.set $carry (i32.shr_u (local.get $v) (i32.const 15)))
      (local.set $j (i32.add (local.get $j) (i32.const 1))))))
    (array.set $digits (local.get $digits) (i32.add (local.get $i) (local.get $nb)) (local.get $carry))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $outer)))
  #@(call $wide-integer (i32.mul (call $value-n (local.get $a)) (call $value-n (local.get $b)))
        (local.get $digits)))

(define-runtime-function $radix30-normalize
    (($scratch :digits) ($length i32) ($shift i32)) (i32)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($i i32) ($carry i32) ($digit i32) ($unshift i32))
  #@(local.set $unshift (i32.sub (i32.const 30) (local.get $shift)))
  (wat-limb-loop #@(local.get $length) #@(block
    (local.set $digit (array.get $digits (local.get $scratch) (local.get $i)))
    (array.set $digits (local.get $scratch) (local.get $i)
      (i32.or (i32.and (i32.shl (local.get $digit) (local.get $shift)) (i32.const 1073741823))
        (local.get $carry)))
    (local.set $carry (i32.shr_u (local.get $digit) (local.get $unshift)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(local.get $carry))

(define-runtime-function $radix30-remainder
    (($a :object) ($b :object) ($na i32) ($nb i32)) (:object :object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($u :digits) ($v :digits) ($i i32) ($j i32) ($k i32) ($high i32)
           ($shift i32) ($unshift i32) ($carry i32) ($borrow i32)
           ($digit i32) ($difference i32) ($top i64) ($next i64) ($trial i64) ($rest i64) ($mid i64))
  ;; The dividend is larger, both magnitudes are canonical and the divisor
  ;; has at least eight wide digits. The dividend has an extra carry slot.
  #@(local.set $u (call $radix30-pack (local.get $a) (local.get $na) (i32.const 1)))
  #@(local.set $v (call $radix30-pack (local.get $b) (local.get $nb) (i32.const 0)))
  #@(local.set $na (i32.sub (array.len (local.get $u)) (i32.const 1)))
  #@(local.set $nb (array.len (local.get $v)))
  #@(local.set $shift (i32.sub
    (i32.clz (array.get $digits (local.get $v) (i32.sub (local.get $nb) (i32.const 1)))) (i32.const 2)))
  #@(local.set $unshift (i32.sub (i32.const 30) (local.get $shift)))
  #@(array.set $digits (local.get $u) (local.get $na)
    (call $radix30-normalize (local.get $u) (local.get $na) (local.get $shift)))
  #@(drop (call $radix30-normalize (local.get $v) (local.get $nb) (local.get $shift)))
  #@(local.set $top (i64.extend_i32_u
    (array.get $digits (local.get $v) (i32.sub (local.get $nb) (i32.const 1)))))
  #@(local.set $next (i64.extend_i32_u
    (array.get $digits (local.get $v) (i32.sub (local.get $nb) (i32.const 2)))))
  #@(local.set $j (i32.sub (local.get $na) (local.get $nb)))
  #@(loop $quotient-limb
    (local.set $high (i32.add (local.get $j) (local.get $nb)))
    (local.set $mid (i64.or
      (i64.shl (i64.extend_i32_u (array.get $digits (local.get $u) (local.get $high))) (i64.const 30))
      (i64.extend_i32_u (array.get $digits (local.get $u) (i32.sub (local.get $high) (i32.const 1))))))
    (local.set $trial (i64.div_u (local.get $mid) (local.get $top)))
    (if (i64.ge_u (local.get $trial) (i64.const 1073741824))
      (then (local.set $trial (i64.const 1073741823))))
    (local.set $rest (i64.sub (local.get $mid) (i64.mul (local.get $trial) (local.get $top))))
    (block $estimated (loop $estimate
      (br_if $estimated (i64.ge_u (local.get $rest) (i64.const 1073741824)))
      (br_if $estimated (i64.le_u (i64.mul (local.get $trial) (local.get $next))
        (i64.or (i64.shl (local.get $rest) (i64.const 30))
          (i64.extend_i32_u (array.get $digits (local.get $u) (i32.sub (local.get $high) (i32.const 2)))))))
      (local.set $trial (i64.sub (local.get $trial) (i64.const 1)))
      (local.set $rest (i64.add (local.get $rest) (local.get $top)))
      (br $estimate)))
    (local.set $i (i32.const 0))
    (local.set $carry (i32.const 0))
    (local.set $borrow (i32.const 0))
    ,(wat-limb-loop #@(local.get $nb) #@(block
      (local.set $k (i32.add (local.get $j) (local.get $i)))
      (local.set $mid (i64.add (i64.mul (local.get $trial)
        (i64.extend_i32_u (array.get $digits (local.get $v) (local.get $i))))
        (i64.extend_i32_u (local.get $carry))))
      (local.set $difference (i32.sub (i32.sub (array.get $digits (local.get $u) (local.get $k))
        (i32.and (i32.wrap_i64 (local.get $mid)) (i32.const 1073741823))) (local.get $borrow)))
      (array.set $digits (local.get $u) (local.get $k)
        (i32.and (local.get $difference) (i32.const 1073741823)))
      (local.set $carry (i32.wrap_i64 (i64.shr_u (local.get $mid) (i64.const 30))))
      (local.set $borrow (i32.lt_s (local.get $difference) (i32.const 0)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))))
    (local.set $difference (i32.sub (i32.sub (array.get $digits (local.get $u) (local.get $high))
      (local.get $carry)) (local.get $borrow)))
    (array.set $digits (local.get $u) (local.get $high)
      (i32.and (local.get $difference) (i32.const 1073741823)))
    (if (i32.lt_s (local.get $difference) (i32.const 0))
      (then
        (local.set $i (i32.const 0))
        (local.set $carry (i32.const 0))
        ,(wat-limb-loop #@(local.get $nb) #@(block
          (local.set $k (i32.add (local.get $j) (local.get $i)))
          (local.set $digit (i32.add (i32.add (array.get $digits (local.get $u) (local.get $k))
            (array.get $digits (local.get $v) (local.get $i))) (local.get $carry)))
          (array.set $digits (local.get $u) (local.get $k) (i32.and (local.get $digit) (i32.const 1073741823)))
          (local.set $carry (i32.shr_u (local.get $digit) (i32.const 30)))
          (local.set $i (i32.add (local.get $i) (i32.const 1)))))
        (array.set $digits (local.get $u) (local.get $high)
          (i32.and (i32.add (array.get $digits (local.get $u) (local.get $high))
            (local.get $carry)) (i32.const 1073741823)))))
    (local.set $j (i32.sub (local.get $j) (i32.const 1)))
    (br_if $quotient-limb (i32.ge_s (local.get $j) (i32.const 0))))
  #@(local.set $i (i32.const 0))
  (wat-limb-loop #@(local.get $nb) #@(block
    (array.set $digits (local.get $u) (local.get $i)
      (i32.and (i32.or (i32.shr_u (array.get $digits (local.get $u) (local.get $i)) (local.get $shift))
        (i32.shl (array.get $digits (local.get $u) (i32.add (local.get $i) (i32.const 1)))
          (local.get $unshift))) (i32.const 1073741823)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(ref.i31 (i32.const 0))
  #@(call $radix30-box (local.get $u) (local.get $nb) (i32.const 1) (i32.const 0)))

(define-runtime-function $division-head (($digits :digits) ($end i32) ($start i32)) (i64)
  (:locals ($head i64))
  ;; Three or four aligned, validated limbs. The largest head fits u64.
  #@(loop $next
    (local.set $end (i32.sub (local.get $end) (i32.const 1)))
    (local.set $head (i64.or (i64.shl (local.get $head) (i64.const 15))
      (i64.extend_i32_u (array.get $digits (local.get $digits) (local.get $end)))))
    (br_if $next (i32.gt_u (local.get $end) (local.get $start))))
  #@(local.get $head))

(define-runtime-function $single-limb-quotient
    (($a :digits) ($b :digits) ($na i32) ($nb i32)) (i32)
  (:locals ($start i32) ($x i64) ($y i64) ($q i64))
  #@(if (i32.or (i32.lt_u (local.get $na) (i32.const 4))
                (i32.gt_u (i32.sub (local.get $na) (local.get $nb)) (i32.const 1)))
    (then (return (i32.const 0))))
  #@(local.set $start (i32.sub (local.get $na) (i32.const 4)))
  #@(local.set $x (call $division-head (local.get $a) (local.get $na) (local.get $start)))
  #@(local.set $y (call $division-head (local.get $b) (local.get $nb) (local.get $start)))
  ;; In units of the common discarded suffix, A is in [X,X+1) and B
  ;; in [Y,Y+1). For Q=floor(X/Y), A < X+1 <= (Q+1)Y. If X-QY >= Q,
  ;; then QB <= A also. Ambiguous estimates return to ordinary division.
  #@(local.set $q (i64.div_u (local.get $x) (local.get $y)))
  #@(if (i32.or (i64.gt_u (local.get $q) (i64.const 32767))
                (i64.lt_u (i64.sub (local.get $x) (i64.mul (local.get $q) (local.get $y)))
                          (local.get $q)))
    (then (return (i32.const 0))))
  #@(i32.wrap_i64 (local.get $q)))

(define-runtime-function $single-limb-remainder (($a :digits) ($b :digits) ($q i32)) (:object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($digits :digits) ($i i32) ($carry i32) ($difference i32))
  ;; The exact remainder is below B, so the low NB limbs suffice even
  ;; when A has an extra high limb. The signed difference fits i32:
  ;; its carry is in [-Q,0], and Q and each input limb are at most 32767.
  #@(local.set $digits (array.new_default $digits (array.len (local.get $b))))
  (wat-limb-loop #@(array.len (local.get $b)) #@(block
    (local.set $difference (i32.sub
      (i32.add (local.get $carry) (array.get $digits (local.get $a) (local.get $i)))
      (i32.mul (local.get $q) (array.get $digits (local.get $b) (local.get $i)))))
    (array.set $digits (local.get $digits) (local.get $i)
      (i32.and (local.get $difference) (i32.const 32767)))
    (local.set $carry (i32.shr_s (local.get $difference) (i32.const 15)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(return_call $integer (i32.const 1) (local.get $digits)))

(define-runtime-function $idiv-magnitudes
    (($a :object) ($b :object) ($quotient i32))
    (:object :object)
  (:locals ($limb-remaining i32) ($limb-strip i32) ($limb-left i32)
           ($q (ref null $digits)) ($av i64) ($bv i64)
           ($u :digits) ($v :digits) ($remainder :digits)
           ($i i32) ($j i32) ($n i32) ($shift i32) ($carry i32) ($borrow i32)
           ($top i32) ($next i32) ($trial i32) ($rest i32) ($product i32) ($difference i32)
           ($lo i32) ($hi i32) ($mid i32))
  ;; The divisor is nonzero. Callers discarding the quotient receive an
  ;; immediate zero in its place, without constructing its magnitude.
  #@(if (i32.and (call $scalar-integer-p (local.get $a)) (call $scalar-integer-p (local.get $b)))
    (then
      (local.set $av (call $magnitude64 (local.get $a)))
      (local.set $bv (call $magnitude64 (local.get $b)))
      (return (if (result (ref eq)) (local.get $quotient)
                (then (call $uint64 (i64.div_u (local.get $av) (local.get $bv))))
                (else (ref.i31 (i32.const 0))))
              (call $uint64 (i64.rem_u (local.get $av) (local.get $bv))))))
  #@(block $narrow-remainder
    (br_if $narrow-remainder (i32.or (call $scalar-integer-p (local.get $a))
                                   (call $scalar-integer-p (local.get $b))))
    (local.set $i (call $radix30-bignum-length (local.get $a)))
    (local.set $n (call $radix30-bignum-length (local.get $b)))
    (local.set $u (ref.as_non_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $a)))))
    (local.set $v (ref.as_non_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $b)))))
    (local.set $trial (call $single-limb-quotient (local.get $u) (local.get $v) (local.get $i) (local.get $n)))
    (if (local.get $trial)
      (then (return
        (ref.i31 (select (local.get $trial) (i32.const 0) (local.get $quotient)))
        (call $single-limb-remainder (local.get $u) (local.get $v) (local.get $trial)))))
    (br_if $narrow-remainder (local.get $quotient))
    ;; A greater canonical limb count proves a greater magnitude. The
    ;; divisor limit and 2:1 ratio bound scratch and long-division work.
    (br_if $narrow-remainder
      (i32.gt_u (i32.sub (local.get $n) (i32.const 15)) (i32.const 241)))
    (br_if $narrow-remainder
      (i32.or (i32.le_u (local.get $i) (local.get $n))
              (i32.gt_u (local.get $i) (i32.shl (local.get $n) (i32.const 1)))))
    (return_call $radix30-remainder (local.get $a) (local.get $b) (local.get $i) (local.get $n)))
  #@(local.set $i (call $integer-length (ref.as_non_null (local.get $a))))
  ;; Most quotients and GCD steps fit two base-2^15 limbs. Avoid allocating
  ;; trial products for their quotient digits.
  #@(if (i32.and (i32.le_u (local.get $i) (i32.const 2))
                 (i32.le_u (call $integer-length (ref.as_non_null (local.get $b))) (i32.const 2)))
    (then
      (local.set $lo (i32.or (call $digit (local.get $a) (i32.const 0))
        (i32.shl (call $digit (local.get $a) (i32.const 1)) (i32.const 15))))
      (local.set $hi (i32.or (call $digit (local.get $b) (i32.const 0))
        (i32.shl (call $digit (local.get $b) (i32.const 1)) (i32.const 15))))
      (return (if (result (ref eq)) (local.get $quotient)
                (then (call $int (i32.div_u (local.get $lo) (local.get $hi))))
                (else (ref.i31 (i32.const 0))))
        (call $int (i32.rem_u (local.get $lo) (local.get $hi))))))
  #@(local.set $mid (call $compare-magnitudes (local.get $a) (local.get $b)))
  #@(if (i32.le_s (local.get $mid) (i32.const 0))
    (then
      (if (i32.eqz (local.get $mid)) (then (return (ref.i31 (local.get $quotient)) (ref.i31 (i32.const 0)))))
      (return (ref.i31 (i32.const 0)) (call $iabs (local.get $a)))))
  #@(if (local.get $quotient)
    (then (local.set $q (array.new_default $digits (local.get $i)))))
  #@(if (i32.eq (call $integer-length (ref.as_non_null (local.get $b))) (i32.const 1))
    (then
      (local.set $lo (call $digit (local.get $b) (i32.const 0)))
      (block $done ,(wat-limb-loop #@(local.get $i) #@(block
        (local.set $i (i32.sub (local.get $i) (i32.const 1)))
        (local.set $mid (i32.or (i32.shl (local.get $hi) (i32.const 15)) (call $digit (local.get $a) (local.get $i))))
        (if (local.get $quotient)
          (then (array.set $digits (local.get $q) (local.get $i) (i32.div_u (local.get $mid) (local.get $lo)))))
        (local.set $hi (i32.rem_u (local.get $mid) (local.get $lo))))))
      (return (if (result (ref eq)) (local.get $quotient)
                (then (call $integer (i32.const 1) (ref.as_non_null (local.get $q))))
                (else (ref.i31 (i32.const 0))))
        (call $int (local.get $hi)))))
  ;; Knuth's normalized long division in base 2^15. All products fit u32;
  ;; quotient estimation and correction mutate only these fresh scratch arrays.
  #@(local.set $n (call $integer-length (ref.as_non_null (local.get $b))))
  #@(local.set $shift (i32.sub (i32.clz (call $digit (local.get $b)
    (i32.sub (local.get $n) (i32.const 1)))) (i32.const 17)))
  #@(local.set $u (array.new_default $digits (i32.add (local.get $i) (i32.const 1))))
  #@(local.set $v (array.new_default $digits (local.get $n)))
  #@(local.set $j (i32.const 0))
  (wat-limb-loop #@(local.get $i) #@(block
    (local.set $mid (i32.or (i32.shl (call $digit (local.get $a) (local.get $j)) (local.get $shift))
      (local.get $carry)))
    (array.set $digits (local.get $u) (local.get $j) (i32.and (local.get $mid) (i32.const 32767)))
    (local.set $carry (i32.shr_u (local.get $mid) (i32.const 15)))
    (local.set $j (i32.add (local.get $j) (i32.const 1)))))
  #@(array.set $digits (local.get $u) (local.get $i) (local.get $carry))
  #@(local.set $carry (i32.const 0))
  #@(local.set $j (i32.const 0))
  (wat-limb-loop #@(local.get $n) #@(block
    (local.set $mid (i32.or (i32.shl (call $digit (local.get $b) (local.get $j)) (local.get $shift))
      (local.get $carry)))
    (array.set $digits (local.get $v) (local.get $j) (i32.and (local.get $mid) (i32.const 32767)))
    (local.set $carry (i32.shr_u (local.get $mid) (i32.const 15)))
    (local.set $j (i32.add (local.get $j) (i32.const 1)))))
  #@(local.set $top (array.get $digits (local.get $v) (i32.sub (local.get $n) (i32.const 1))))
  #@(local.set $next (array.get $digits (local.get $v) (i32.sub (local.get $n) (i32.const 2))))
  #@(local.set $j (i32.sub (local.get $i) (local.get $n)))
  #@(loop $quotient-limb
    (local.set $mid (i32.add
      (i32.shl (array.get $digits (local.get $u) (i32.add (local.get $j) (local.get $n))) (i32.const 15))
      (array.get $digits (local.get $u) (i32.sub (i32.add (local.get $j) (local.get $n)) (i32.const 1)))))
    (local.set $trial (i32.div_u (local.get $mid) (local.get $top)))
    (if (i32.ge_u (local.get $trial) (i32.const 32768)) (then (local.set $trial (i32.const 32767))))
    (local.set $rest (i32.sub (local.get $mid) (i32.mul (local.get $trial) (local.get $top))))
    (block $estimated (loop $estimate
      (br_if $estimated (i32.ge_u (local.get $rest) (i32.const 32768)))
      (br_if $estimated (i32.le_u (i32.mul (local.get $trial) (local.get $next))
        (i32.add (i32.shl (local.get $rest) (i32.const 15))
          (array.get $digits (local.get $u) (i32.sub (i32.add (local.get $j) (local.get $n)) (i32.const 2))))))
      (local.set $trial (i32.sub (local.get $trial) (i32.const 1)))
      (local.set $rest (i32.add (local.get $rest) (local.get $top))) (br $estimate)))
    (local.set $i (i32.const 0)) (local.set $carry (i32.const 0)) (local.set $borrow (i32.const 0))
    ,(wat-limb-loop #@(local.get $n) #@(block
      (local.set $product (i32.add (i32.mul (local.get $trial) (array.get $digits (local.get $v) (local.get $i)))
        (local.get $carry)))
      (local.set $difference (i32.sub (i32.sub (array.get $digits (local.get $u)
        (i32.add (local.get $j) (local.get $i))) (i32.and (local.get $product) (i32.const 32767)))
        (local.get $borrow)))
      (array.set $digits (local.get $u) (i32.add (local.get $j) (local.get $i))
        (i32.and (local.get $difference) (i32.const 32767)))
      (local.set $carry (i32.shr_u (local.get $product) (i32.const 15)))
      (local.set $borrow (i32.lt_s (local.get $difference) (i32.const 0)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))))
    (local.set $difference (i32.sub (i32.sub (array.get $digits (local.get $u)
      (i32.add (local.get $j) (local.get $n))) (local.get $carry)) (local.get $borrow)))
    (array.set $digits (local.get $u) (i32.add (local.get $j) (local.get $n))
      (i32.and (local.get $difference) (i32.const 32767)))
    (if (i32.lt_s (local.get $difference) (i32.const 0))
      (then
        (if (local.get $quotient)
          (then (local.set $trial (i32.sub (local.get $trial) (i32.const 1)))))
        (local.set $i (i32.const 0)) (local.set $carry (i32.const 0))
        ,(wat-limb-loop #@(local.get $n) #@(block
          (local.set $mid (i32.add (i32.add (array.get $digits (local.get $u)
            (i32.add (local.get $j) (local.get $i))) (array.get $digits (local.get $v) (local.get $i)))
            (local.get $carry)))
          (array.set $digits (local.get $u) (i32.add (local.get $j) (local.get $i))
            (i32.and (local.get $mid) (i32.const 32767)))
          (local.set $carry (i32.shr_u (local.get $mid) (i32.const 15)))
          (local.set $i (i32.add (local.get $i) (i32.const 1)))))
        (array.set $digits (local.get $u) (i32.add (local.get $j) (local.get $n))
          (i32.and (i32.add (array.get $digits (local.get $u) (i32.add (local.get $j) (local.get $n)))
            (local.get $carry)) (i32.const 32767)))))
    (if (local.get $quotient)
      (then (array.set $digits (local.get $q) (local.get $j) (local.get $trial))))
    (local.set $j (i32.sub (local.get $j) (i32.const 1)))
    (br_if $quotient-limb (i32.ge_s (local.get $j) (i32.const 0))))
  #@(local.set $remainder (array.new_default $digits (local.get $n)))
  #@(local.set $i (i32.const 0))
  (wat-limb-loop #@(local.get $n) #@(block
    (array.set $digits (local.get $remainder) (local.get $i)
      (i32.and (i32.or (i32.shr_u (array.get $digits (local.get $u) (local.get $i)) (local.get $shift))
        (i32.shl (array.get $digits (local.get $u) (i32.add (local.get $i) (i32.const 1)))
          (i32.sub (i32.const 15) (local.get $shift)))) (i32.const 32767)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))))
  #@(if (result (ref eq)) (local.get $quotient)
    (then (call $integer (i32.const 1) (ref.as_non_null (local.get $q))))
    (else (ref.i31 (i32.const 0))))
  #@(call $integer (i32.const 1) (local.get $remainder)))

(define-runtime-function $idiv (($a :object) ($b :object)) (:object :object)
  (wat-fail-when #@(i32.eqz (call $value-n (local.get $b))) :division-by-zero)
  #@(return_call $idiv-magnitudes (local.get $a) (local.get $b) (i32.const 1)))

(define-runtime-function $irem-magnitude (($a :object) ($b :object)) (:object)
  (:locals ($remainder :object))
  #@(call $idiv-magnitudes (local.get $a) (local.get $b) (i32.const 0))
  #@(local.set $remainder) #@(drop)
  #@(local.get $remainder))

(define-runtime-function $quotient
    (($a :object) ($b :object))
    (:object)
  #@(call $idiv (local.get $a) (local.get $b))
  #@(drop))

(define-runtime-function $scalar-gcd (($x i64) ($y i64)) (i64)
  ;; Unsigned magnitudes. Fewer than 94 Euclidean steps for this width.
  (:locals ($r i64))
  #@(block $done (loop $next
    (br_if $done (i64.eqz (local.get $y)))
    (local.set $r (i64.rem_u (local.get $x) (local.get $y)))
    (local.set $x (local.get $y))
    (local.set $y (local.get $r))
    (br $next)))
  #@(local.get $x))

(define-runtime-function $gcd
    (($a :object) ($b :object))
    (:object)
  (:locals ($r :object) ($x i64) ($y i64))
  #@(block $miss
    ,(wat-decode-scalar-integer '$a '$x '$miss)
    ,(wat-decode-scalar-integer '$b '$y '$miss)
    (return_call $uint64 (call $scalar-gcd ,(unsigned-scalar-magnitude-wat '$x)
                                          ,(unsigned-scalar-magnitude-wat '$y))))
  ;; A failed scalar decode can also indicate malformed storage. Check
  ;; both original operands before ABS reads signs or touches digits.
  #@(call $check-integer-layout (local.get $a) (i32.const 1))
  #@(call $check-integer-layout (local.get $b) (i32.const 1))
  #@(local.set $a (call $iabs (local.get $a)))
  #@(local.set $b (call $iabs (local.get $b)))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (call $value-n (local.get $b))))
    (local.set $r (call $irem-magnitude (local.get $a) (local.get $b)))
    (local.set $a (local.get $b)) (local.set $b (local.get $r)) (br $next)))
  #@(local.get $a))

(defun wat-progression-integer (bits status object dest)
  ;; Integer-flow operands are either the original box or a raw snapshot.
  ;; Decline wide and malformed packets before extracting any value.
  (runtime-wat-sequence
    #@(if (local.get ,status)
      (then
        (br_if $miss (i32.ne (local.get ,status) (i32.const 1)))
        (br_if $miss (i32.eqz (ref.is_null (local.get ,object))))
        (br_if $miss (i64.gt_u (i64.add (local.get ,bits) (i64.const 1073741824))
                             (i64.const 2147483647)))
        (local.set ,dest (i32.wrap_i64 (local.get ,bits))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get ,object)))))
        (local.set ,dest (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get ,object)))))))))

(defun wat-progression-endpoint (term)
  (runtime-wat-sequence
    #@(local.set $extreme (i64.add (i64.extend_i32_s (local.get $sum))
        (i64.mul (local.get $factor) (i64.extend_i32_s (local.get ,term)))))
    #@(br_if $miss (i64.gt_u (i64.add (local.get $extreme) (i64.const 1073741824))
                            (i64.const 2147483647)))
    #@(local.set ,term (i32.wrap_i64 (local.get $extreme)))))

;; Do not signal on the speculative path. LENGTH on a list or a
;; malformed descriptor belongs to ordinary code at the original site.
;; The array worker independently certifies every physical access.
(define-runtime-function $progression-active-limit (($input externref)) (externref)
  (:locals ($x (ref null any)) ($header (ref $array)) ($size i32) ($fill i32))
  #@(local.set $x (any.convert_extern (local.get $input)))
  #@(block $miss
    (block $known
      (if (ref.test (ref $vector) (local.get $x))
        (then (local.set $size (call $vector-shape-length (ref.cast (ref $vector) (local.get $x))))
              (br $known)))
      (if (ref.test (ref $packed-vector) (local.get $x))
        (then (local.set $size (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $x))))
              (br $known)))
      (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $x))))
      (local.set $header (ref.cast (ref $array) (local.get $x)))
      (local.set $size (call $array-rank1-header-dimension (local.get $header)))
      (br_if $miss (i32.lt_s (local.get $size) (i32.const 0)))
      (local.set $fill (struct.get $array $fill (local.get $header)))
      (if (i32.ge_s (local.get $fill) (i32.const 0)) (then (local.set $size (local.get $fill)))))
    (br_if $miss (i32.lt_s (local.get $size) (i32.const 0)))
    (return (extern.convert_any (ref.i31 (local.get $size)))))
  #@(ref.null extern))

;; Shared checked range ingress. SHIFT includes the comparison adjustment.
;; Signed 30-bit endpoints leave room for both the bound displacement and
;; the bias. N counts complete steps in the requested direction.
(define-runtime-section progression-inputs-wat ()
  #@(br_if $miss (i32.eqz (local.get $step)))
  #@(br_if $miss (i32.gt_u (i32.add (local.get $step) (i32.const 65536)) (i32.const 131072)))
  ;; A disjoint SHIFT interval requests the vector's active length.
  ;; Keep malformed counts distinct from a legitimate bound of zero.
  #@(if (i32.gt_s (local.get $shift) (i32.const 131072))
    (then (local.set $shift (i32.sub (local.get $shift) (i32.const 524288)))
          (local.set $bound (call $progression-active-limit (local.get $bound)))))
  #@(br_if $miss (i32.gt_u (i32.add (local.get $shift) (i32.const 131072)) (i32.const 262144)))
  #@(br_if $miss (i32.gt_u (i32.add (local.get $bias) (i32.const 65536)) (i32.const 131072)))
  (wat-progression-integer '$ib '$it '$io '$index)
  #@(br_if $miss (i32.ge_u (i32.add (local.get $index) (i32.const 536870912)) (i32.const 1073741824)))
  #@(br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $bound)))))
  #@(local.set $end (i32.add (local.get $shift)
    (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $bound))))))
  #@(br_if $miss (i32.ge_u (i32.add (local.get $end) (i32.const 536870912)) (i32.const 1073741824)))
  #@(local.set $n (i32.div_s (i32.sub (local.get $end) (local.get $index)) (local.get $step)))
  #@(br_if $miss (i32.le_s (local.get $n) (i32.const 0)))
  (wat-progression-integer '$sb '$st '$so '$sum))

(define-runtime-function $native-i31-range
    (($ib i64) ($it i32) ($io externref) ($sb i64) ($st i32) ($so externref)
     ($bound externref) ($step i32) ($shift i32) ($bias i32) ($mode i32))
    (i32 i32 i32)
  (:export-raw "native-i31-range")
  (:locals ($index i32) ($sum i32) ($end i32) ($n i32) ($cost i32)
           ($first i32) ($last i32) ($factor i64) ($extreme i64))
  #@(block $miss
    ,(progression-inputs-wat)
    (local.set $cost (i32.shr_u (local.get $mode) (i32.const 3)))
    (local.set $n (call $native-loop-limit (local.get $n) (local.get $cost)))
    (if (i32.eqz (local.get $n))
      (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
    ;; Bit 0 selects a constant addend, bit 1 subtraction, bit 2 an
    ;; application checkpoint that also clears multiple values.
    (local.set $first (local.get $bias))
    (local.set $last (local.get $bias))
    (local.set $end (i32.add (local.get $index) (i32.mul (local.get $n) (local.get $step))))
    (if (i32.eqz (i32.and (local.get $mode) (i32.const 1)))
      (then
        (local.set $first (i32.add (local.get $index) (local.get $bias)))
        (local.set $last (i32.add (i32.sub (local.get $end) (local.get $step)) (local.get $bias)))))
    (local.set $factor (i64.extend_i32_s (select (i32.sub (i32.const 0) (local.get $n))
      (local.get $n) (i32.and (local.get $mode) (i32.const 2)))))
    ;; Every partial sum lies between the initial sum and the two projections
    ;; obtained by repeating one endpoint N times. Their exact mean is the
    ;; result. Two i31 projections have a signed i32 sum, including subtraction.
    ,(wat-progression-endpoint '$first)
    ,(wat-progression-endpoint '$last)
    (local.set $sum (i32.shr_s (i32.add (local.get $first) (local.get $last)) (i32.const 1)))
    (if (i32.and (local.get $mode) (i32.const 4)) (then (call $clear-values)))
    (call $native-work-complete (i32.mul (local.get $n) (local.get $cost)))
    (return (local.get $end) (local.get $sum) (i32.const 1)))
  #@(i32.const 0)
  #@(i32.const 0)
  #@(i32.const 2))

(define-runtime-section integer-runtime-wat ()
  ($box-int64) ($int64) ($scalar-integer-p) ($scalar-integer-value) ($decode-scalar-integer)
  ($magnitude64) ($integer-length)
  ($normalized-digit-length) ($copy-private-digits) ($integer-normalized) ($integer) ($wide-integer)
  ($int)
  ($small-integer-value)
  ($digit)
  ($negative)
  ($iabs)
  ($cmpabs) ($compare-magnitudes)
  ($finish-add) ($addabs) ($wide-sum)
  ($iadd) ($isub) ($add-delta) ($number-step)
  ($radix30-bignum-length) ($radix30-pack) ($radix30-box) ($radix28-pack) ($radix28-multiply) ($radix30-multiply)
  ($radix30-normalize) ($radix30-remainder)
  ($imul)
  ($division-head) ($single-limb-quotient) ($single-limb-remainder)
  ($idiv-magnitudes) ($idiv) ($irem-magnitude)
  ($quotient)
  ($scalar-gcd) ($gcd) ($progression-active-limit) ($native-i31-range))

(define-runtime-function $integer-one-p (($x :object)) (i32)
  #@(if (ref.test (ref i31) (local.get $x))
    (then (return (ref.eq (local.get $x) (ref.i31 (i32.const 1))))))
  #@(if (ref.test (ref $fixnum) (local.get $x))
    (then (return (i64.eq (struct.get $fixnum $value (ref.cast (ref $fixnum) (local.get $x))) (i64.const 1)))))
  ;; A normalized magnitude can also represent one. Integer EQL checks
  ;; the sign and length before a single digit can establish equality.
  #@(return_call $eql-same-tag (local.get $x) (ref.i31 (i32.const 1)) (i32.const 1)))

(define-runtime-function $cancel-factors (($a :object) ($b :object)) (:object :object)
  ;; Both integer magnitudes are positive.
  (:locals ($g :object))
  #@(if (i32.or (call $integer-one-p (local.get $a)) (call $integer-one-p (local.get $b)))
    (then (return (local.get $a) (local.get $b))))
  #@(if (ref.eq (local.get $a) (local.get $b))
    (then (return (ref.i31 (i32.const 1)) (ref.i31 (i32.const 1)))))
  #@(local.set $g (call $gcd (local.get $a) (local.get $b)))
  #@(if (call $integer-one-p (local.get $g)) (then (return (local.get $a) (local.get $b))))
  #@(call $quotient (local.get $a) (local.get $g))
  #@(call $quotient (local.get $b) (local.get $g)))

(define-runtime-function $factor-product (($a :object) ($b :object)) (:object)
  #@(if (call $integer-one-p (local.get $a)) (then (return (local.get $b))))
  #@(if (call $integer-one-p (local.get $b)) (then (return (local.get $a))))
  #@(return_call $imul (local.get $a) (local.get $b)))

(define-runtime-function $reduced-ratio (($a :object) ($b :object)) (:object)
  ;; A/B is in lowest terms with B positive.
  #@(if (call $integer-one-p (local.get $b)) (then (return (local.get $a))))
  #@(call $node (i32.const 2) (i32.const 0) (local.get $a) (local.get $b) (ref.null eq)))

;; Signed scalars with Y nonzero. A known nonzero truncation remainder
;; supplies the first Euclidean step. Zero asks for complete cancellation.
(define-runtime-function $scalar-ratio (($x i64) ($y i64) ($r i64)) (:object)
  (:locals ($negative i32) ($g i64) ($a :object))
  #@(local.set $negative (i64.lt_s (i64.xor (local.get $x) (local.get $y)) (i64.const 0)))
  #@(local.set $x ,(unsigned-scalar-magnitude-wat '$x))
  #@(local.set $y ,(unsigned-scalar-magnitude-wat '$y))
  #@(local.set $g (if (result i64) (i64.eqz (local.get $r))
    (then (call $scalar-gcd (local.get $x) (local.get $y)))
    (else (call $scalar-gcd (local.get $y) ,(unsigned-scalar-magnitude-wat '$r)))))
  ;; Unsigned division admits both signs of 2^63 after reduction. An
  ;; unsigned quotient of 2^63 becomes MIN-I64 only on the negative arm.
  #@(local.set $x (i64.div_u (local.get $x) (local.get $g)))
  #@(local.set $a (if (result (ref eq)) (local.get $negative)
    (then (call $int64 (i64.sub (i64.const 0) (local.get $x))))
    (else (call $uint64 (local.get $x)))))
  #@(if (i64.eq (local.get $g) (local.get $y)) (then (return (local.get $a))))
  #@(return_call $reduced-ratio (local.get $a) (call $uint64 (i64.div_u (local.get $y) (local.get $g)))))

(define-runtime-function $ratio
    (($a :object) ($b :object))
    (:object)
  (:locals ($negative i32) ($x i64) ($y i64))
  (wat-fail-when #@(i32.eqz (call $value-n (local.get $b))) :division-by-zero)
  #@(block $miss
    ,(wat-decode-scalar-integer '$a '$x '$miss)
    ,(wat-decode-scalar-integer '$b '$y '$miss)
    (return_call $scalar-ratio (local.get $x) (local.get $y) (i64.const 0)))
  #@(if (i32.eqz (call $value-n (local.get $a))) (then (return (local.get $a))))
  #@(local.set $negative (i32.lt_s (i32.mul (call $value-n (local.get $a))
                                                       (call $value-n (local.get $b))) (i32.const 0)))
  #@(call $cancel-factors (call $iabs (local.get $a)) (call $iabs (local.get $b)))
  #@(local.set $b) #@(local.set $a)
  #@(if (local.get $negative) (then (local.set $a (call $negative (local.get $a)))))
  #@(return_call $reduced-ratio (local.get $a) (local.get $b)))

(define-runtime-function $numerator
    (($x :object))
    (:object)
  #@(if (result (ref eq)) (i32.eq (call $tag (local.get $x)) (i32.const 2))
      (then (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $x))))) (else (local.get $x))))

(define-runtime-function $denominator
    (($x :object))
    (:object)
  #@(if (result (ref eq)) (i32.eq (call $tag (local.get $x)) (i32.const 2))
      (then (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $x))))) (else (call $int (i32.const 1)))))

(define-runtime-section rational-runtime-wat ()
  ($integer-one-p) ($cancel-factors) ($factor-product) ($reduced-ratio)
  ($scalar-ratio) ($ratio)
  ($numerator)
  ($denominator))

;; A nonzero ordinal belongs to the actual numeric call. Internal numeric
;; helpers have no source operands and pass zero. Preserve the distinction
;; between a non-number and a complex value rejected by a real operation.
(define-runtime-function $numeric-argument-tag
    (($x :nullable-object) ($id i32) ($ordinal i32) ($complex i32)) (i32)
  (:locals ($kind i32))
  #@(if (i32.ge_u (i32.sub (local.tee $kind (call $tag (local.get $x))) (i32.const 1))
                   (i32.add (i32.const 4) (local.get $complex)))
    (then (call $type-fail-at (local.get $x)
      (call $symbol (select (i32.const ,(runtime-symbol-id 'real)) (i32.const ,(runtime-symbol-id 'number))
        (i32.eq (local.get $kind) (i32.const 5))))
      (i32.const ,(runtime-error-code :expected-number)) ,(clos-library-reference :numeric-argument)
      (if (result (ref null eq)) (local.get $ordinal)
        (then (call $cons (call $symbol (local.get $id)) (call $int (local.get $ordinal))))
        (else (ref.null eq))))))
  #@(local.get $kind))

(define-runtime-function $number-tag (($x :nullable-object)) (i32)
  #@(return_call $numeric-argument-tag (local.get $x) (i32.const 0) (i32.const 0) (i32.const 1)))

(define-runtime-function $numeric-argument
    (($x :nullable-object) ($id i32) ($ordinal i32) ($complex i32)) (:object)
  #@(drop (call $numeric-argument-tag (local.get $x) (local.get $id) (local.get $ordinal) (local.get $complex)))
  #@(ref.as_non_null (local.get $x)))

(define-runtime-function $number (($x :nullable-object)) (:object)
  #@(drop (call $number-tag (local.get $x)))
  #@(ref.as_non_null (local.get $x)))

(define-runtime-function $real-tag (($x :nullable-object)) (i32)
  #@(return_call $numeric-argument-tag (local.get $x) (i32.const 0) (i32.const 0) (i32.const 0)))

(define-runtime-function $real (($x :nullable-object)) (:object)
  #@(drop (call $real-tag (local.get $x)))
  #@(ref.as_non_null (local.get $x)))

(define-runtime-function $to-float-tagged
    (($x :object) ($kind i32))
    (f64)
  (:locals ($f f64) ($digits (ref null $digits)) ($i i32) ($sign i32) ($limb i32))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
      (then (return (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
      (then (return (f64.div (call $to-float (call $numerator (local.get $x)))
                            (call $to-float (call $denominator (local.get $x)))))))
  #@(if (call $scalar-integer-p (local.get $x))
    (then (return (f64.convert_i64_s (call $scalar-integer-value (local.get $x))))))
  #@(local.set $digits (struct.get $obj $digits (ref.cast (ref $obj) (local.get $x))))
  (wat-fail-when #@(ref.is_null (local.get $digits)) :malformed-form)
  #@(local.set $i (array.len (local.get $digits)))
  (wat-fail-when #@(i32.eqz (local.get $i)) :malformed-form)
  #@(local.set $sign (call $value-n (local.get $x)))
  (wat-fail-when #@(i32.and (i32.ne (local.get $sign) (i32.const 1))
                            (i32.ne (local.get $sign) (i32.const -1))) :malformed-form)
  (wat-fail-when #@(i32.ge_u (i32.sub (array.get $digits (local.get $digits)
    (i32.sub (local.get $i) (i32.const 1))) (i32.const 1)) (i32.const 32767)) :malformed-form)
  ;; A nonzero high digit in a 70-limb magnitude contributes at least
  ;; 2^(69*15). No unsigned lower digit can affect its binary64 overflow.
  #@(if (i32.gt_u (local.get $i) (i32.const 69))
    (then (return (f64.copysign (f64.const inf) (f64.convert_i32_s (local.get $sign))))))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $i)))
    (local.set $i (i32.sub (local.get $i) (i32.const 1)))
    (local.set $limb (array.get $digits (local.get $digits) (local.get $i)))
    ,(wat-fail-when #@(i32.gt_u (local.get $limb) (i32.const 32767)) :malformed-form)
    (local.set $f (f64.add (f64.mul (local.get $f) (f64.const 32768))
                          (f64.convert_i32_u (local.get $limb))))
    (br $next)))
  #@(f64.mul (local.get $f) (f64.convert_i32_s (local.get $sign))))

(define-runtime-function $to-float (($x :object)) (f64)
  #@(return_call $to-float-tagged (local.get $x) (call $tag (local.get $x))))

(define-runtime-function $pow2
    (($bits i32))
    (:object)
  (:locals ($digits :digits))
  #@(if (i32.lt_u (local.get $bits) (i32.const 63))
    (then (return (call $int64 (i64.shl (i64.const 1) (i64.extend_i32_u (local.get $bits)))))))
  #@(local.set $digits (array.new_default $digits (i32.add (i32.div_u (local.get $bits) (i32.const 15)) (i32.const 1))))
  #@(array.set $digits (local.get $digits) (i32.div_u (local.get $bits) (i32.const 15))
             (i32.shl (i32.const 1) (i32.rem_u (local.get $bits) (i32.const 15))))
  #@(call $integer (i32.const 1) (local.get $digits)))

(define-runtime-function $bitlength
    (($x :object))
    (i32)
  (:locals ($n i32))
  #@(if (call $scalar-integer-p (local.get $x))
    (then (return (i32.sub (i32.const 64) (i32.wrap_i64 (i64.clz (call $magnitude64 (local.get $x))))))))
  #@(local.set $n (call $integer-length (ref.as_non_null (local.get $x))))
  #@(i32.add (i32.mul (i32.sub (local.get $n) (i32.const 1)) (i32.const 15))
           (i32.sub (i32.const 32) (i32.clz (call $digit (local.get $x) (i32.sub (local.get $n) (i32.const 1)))))))

(define-runtime-function $uint64
    (($bits i64))
    (:object)
  (:locals ($digits :digits)
           ($i i32))
  #@(if (i64.ge_s (local.get $bits) (i64.const 0)) (then (return (call $int64 (local.get $bits)))))
  #@(local.set $digits (array.new_default $digits (i32.const 5)))
  #@(loop $next
    (array.set $digits (local.get $digits) (local.get $i)
               (i32.wrap_i64 (i64.and (local.get $bits) (i64.const 32767))))
    (local.set $bits (i64.shr_u (local.get $bits) (i64.const 15)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (br_if $next (i32.lt_u (local.get $i) (i32.const 5))))
  #@(call $integer (i32.const 1) (local.get $digits)))

(define-runtime-function $rational
    (($x :object))
    (:object)
  (:locals ($bits i64)
           ($mantissa i64)
           ($exp i32) ($zeros i32)
           ($n :object))
  #@(if (i32.le_u (call $tag (local.get $x)) (i32.const 2)) (then (return (local.get $x))))
  (wat-fail-when #@(i64.eq
    (i64.and (i64.reinterpret_f64 (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))
      (i64.const 9218868437227405312)) (i64.const 9218868437227405312)) :invalid-float)
  ;; Common integral floats need neither mantissa arrays nor a GCD with a
  ;; power-of-two denominator. Guard the trapping conversion at both bounds.
  #@(if (i32.and (f64.ge (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.const -2147483648))
        (i32.and (f64.le (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.const 2147483647))
          (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.trunc (struct.get $obj $f (ref.cast (ref $obj) (local.get $x)))))))
    (then (return (call $int (i32.trunc_f64_s (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))))
  #@(local.set $bits (i64.reinterpret_f64 (struct.get $obj $f (ref.cast (ref $obj) (local.get $x)))))
  #@(local.set $exp (i32.wrap_i64 (i64.and (i64.shr_u (local.get $bits) (i64.const 52)) (i64.const 2047))))
  #@(local.set $mantissa (i64.and (local.get $bits) (i64.const 4503599627370495)))
  #@(if (local.get $exp)
      (then (local.set $mantissa (i64.or (local.get $mantissa) (i64.const 4503599627370496)))
            (local.set $exp (i32.sub (local.get $exp) (i32.const 1075))))
      (else (local.set $exp (i32.const -1074))))
  ;; Cancel powers of two before building bignums. An odd mantissa and a
  ;; power-of-two denominator are already coprime, so no division/GCD is needed.
  #@(local.set $zeros (i32.wrap_i64 (i64.ctz (local.get $mantissa))))
  #@(local.set $mantissa (i64.shr_u (local.get $mantissa) (i64.extend_i32_u (local.get $zeros))))
  #@(local.set $exp (i32.add (local.get $exp) (local.get $zeros)))
  #@(local.set $n (call $uint64 (local.get $mantissa)))
  #@(if (i64.lt_s (local.get $bits) (i64.const 0)) (then (local.set $n (call $negative (local.get $n)))))
  #@(if (result (ref eq)) (i32.ge_s (local.get $exp) (i32.const 0))
      (then (call $imul (local.get $n) (call $pow2 (local.get $exp))))
      (else (call $node (i32.const 2) (i32.const 0) (local.get $n)
        (call $pow2 (i32.sub (i32.const 0) (local.get $exp))) (ref.null eq)))))

;; Round exact rationals once, to nearest/even, including subnormal results.
(define-runtime-function $coerce-float (($x :object) ($kind i32)) (f64)
  ;; Decimal I/O and private reductions round subnormal approximations as
  ;; part of their algorithms. Only Lisp conversions trap loss of precision
  ;; below the normal range. Keep overflow checked in this internal entry.
  (:locals ($f f64))
  #@(local.set $f (call $coerce-float-raw (local.get $x) (local.get $kind)))
  #@(if (i32.eqz (call $finite-float-value-p (local.get $f)))
    (then (if (call $finite-number-p (local.get $x))
      (then (call $float-error (i32.const 0) (i32.const ,(runtime-symbol-id 'floating-point-overflow))
        (i32.const ,(runtime-symbol-id 'float)) (call $cons (local.get $x) (ref.null eq)))))))
  #@(local.get $f))

(define-runtime-function $coerce-float-mode (($x :object) ($kind i32) ($ieee i32)) (f64)
  (:locals ($f f64) ($type i32))
  #@(if (i32.eq (call $tag (local.get $x)) (local.get $kind))
    (then (return (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))
  #@(local.set $f (call $coerce-float-raw (local.get $x) (local.get $kind)))
  #@(if (local.get $ieee) (then (return (local.get $f))))
  #@(if (i32.eqz (call $finite-float-value-p (local.get $f)))
    (then
      (if (i32.ge_u (call $tag (local.get $x)) (i32.const 3))
        (then (if (i32.eqz (call $finite-float-value-p (struct.get $obj $f (ref.cast (ref $obj) (local.get $x)))))
          (then (return (local.get $f))))))
      (local.set $type (i32.const ,(runtime-symbol-id 'floating-point-overflow))))
    (else (if (f64.eq (local.get $f) (f64.const 0))
      (then (if (i32.eqz (call $zero (local.get $x)))
        (then (local.set $type (i32.const ,(runtime-symbol-id 'floating-point-underflow)))))))))
  #@(if (local.get $type)
    (then (call $float-error (local.get $ieee) (local.get $type) (i32.const ,(runtime-symbol-id 'float))
      (call $cons (local.get $x) (call $cons (call $float (local.get $kind) (f64.const 1)) (ref.null eq))))))
  #@(local.get $f))

(define-runtime-function $coerce-float-raw
    (($x :object) ($kind i32))
    (f64)
  (:locals ($a :object)
           ($b :object)
           ($q :object)
           ($r :object)
           ($e i32)
           ($scale i32)
           ($min i32)
           ($max i32)
           ($precision i32)
           ($cmp i32)
           ($sign i32)
           ($f f64)
           ($factor f64))
  ;; Physical immediates fit exactly in binary64. Round to the requested
  ;; format before the arithmetic operation, just as for other integers.
  #@(if (ref.test (ref i31) (local.get $x))
    (then (return_call $checked-float (local.get $kind)
      (f64.convert_i32_s (i31.get_s (ref.cast (ref i31) (local.get $x)))))))
  #@(if (i32.ge_u (call $tag (local.get $x)) (i32.const 3))
    (then (return_call $checked-float (local.get $kind)
      (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))
  ;; Integers through 53 bits convert exactly to binary64 before the one
  ;; possible binary32 rounding. Larger integers retain the exact algorithm.
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 1))
    (then (if (i32.le_u (call $bitlength (local.get $x)) (i32.const 53))
      (then (return_call $checked-float (local.get $kind) (call $to-float (local.get $x)))))))
  #@(local.set $a (call $numerator (local.get $x)))
  #@(local.set $b (call $denominator (local.get $x)))
  #@(local.set $sign (call $value-n (local.get $a)))
  #@(if (i32.eqz (local.get $sign)) (then (return (f64.const 0))))
  #@(local.set $a (call $iabs (local.get $a)))
  #@(local.set $min (select (i32.const -126) (i32.const -1022) (i32.eq (local.get $kind) (i32.const 3))))
  #@(local.set $max (select (i32.const 127) (i32.const 1023) (i32.eq (local.get $kind) (i32.const 3))))
  #@(local.set $precision (select (i32.const 24) (i32.const 53) (i32.eq (local.get $kind) (i32.const 3))))
  #@(local.set $e (i32.sub (call $bitlength (local.get $a)) (call $bitlength (local.get $b))))
  #@(if (i32.gt_s (local.get $e) (i32.add (local.get $max) (i32.const 1)))
    (then (return (f64.copysign (f64.const inf) (f64.convert_i32_s (local.get $sign))))))
  #@(if (i32.lt_s (local.get $e) (i32.sub (local.get $min) (local.get $precision)))
      (then (return (f64.mul (f64.const 0) (f64.convert_i32_s (local.get $sign))))))
  #@(local.set $cmp (if (result i32) (i32.ge_s (local.get $e) (i32.const 0))
    (then (call $cmpabs (local.get $a) (call $imul (local.get $b) (call $pow2 (local.get $e)))))
    (else (call $cmpabs (call $imul (local.get $a) (call $pow2 (i32.sub (i32.const 0) (local.get $e)))) (local.get $b)))))
  #@(if (i32.lt_s (local.get $cmp) (i32.const 0)) (then (local.set $e (i32.sub (local.get $e) (i32.const 1)))))
  #@(if (i32.gt_s (local.get $e) (local.get $max))
    (then (return (f64.copysign (f64.const inf) (f64.convert_i32_s (local.get $sign))))))
  #@(local.set $scale (i32.sub (i32.sub (local.get $precision) (i32.const 1))
    (select (local.get $e) (local.get $min) (i32.gt_s (local.get $e) (local.get $min)))))
  #@(if (i32.ge_s (local.get $scale) (i32.const 0))
      (then (local.set $a (call $imul (local.get $a) (call $pow2 (local.get $scale)))))
      (else (local.set $b (call $imul (local.get $b) (call $pow2 (i32.sub (i32.const 0) (local.get $scale)))))))
  #@(call $idiv (local.get $a) (local.get $b))
  #@(local.set $r)
  #@(local.set $q)
  #@(local.set $cmp (call $cmpabs (call $imul (local.get $r) (call $int (i32.const 2))) (local.get $b)))
  #@(if (i32.or (i32.gt_s (local.get $cmp) (i32.const 0))
               (i32.and (i32.eqz (local.get $cmp)) (i32.and (call $digit (local.get $q) (i32.const 0)) (i32.const 1))))
      (then (local.set $q (call $iadd (local.get $q) (call $int (i32.const 1))))))
  #@(local.set $e (i32.sub (i32.const 0) (local.get $scale)))
  #@(local.set $factor (f64.reinterpret_i64
    (if (result i64) (i32.ge_s (local.get $e) (i32.const -1022))
        (then (i64.shl (i64.extend_i32_s (i32.add (local.get $e) (i32.const 1023))) (i64.const 52)))
        (else (i64.shl (i64.const 1) (i64.extend_i32_s (i32.add (local.get $e) (i32.const 1074))))))))
  #@(local.set $f (f64.mul (call $to-float (local.get $q)) (local.get $factor)))
  #@(call $checked-float (local.get $kind) (f64.mul (local.get $f) (f64.convert_i32_s (local.get $sign)))))

(define-runtime-function $checked-float
    (($kind i32) ($f f64))
    (f64)
  #@(if (i32.eq (local.get $kind) (i32.const 3))
      (then (local.set $f (f64.promote_f32 (f32.demote_f64 (local.get $f))))))
  #@(local.get $f))

(define-runtime-function $float
    (($kind i32) ($f f64))
    (:object)
  (wat-new-object #@(local.get $kind)
                  :f #@(call $checked-float (local.get $kind) (local.get $f))))

;; IEEE nonfinite values are ordinary stored values. Only the operation that
;; creates an exception knows whether its inputs were already nonfinite.
(define-runtime-function $float-trap-type (($type i32)) (i32)
  (wat-symbol-case #@(local.get $type)
    (floating-point-overflow
      #@(if (call $float-trapped (i32.const ,(runtime-symbol-id '*trap-floating-point-overflow*)))
        (then (return (local.get $type)))))
    (floating-point-underflow
      #@(if (call $float-trapped (i32.const ,(runtime-symbol-id '*trap-floating-point-underflow*)))
        (then (return (local.get $type))))))
  #@(i32.const 0))

(define-runtime-function $float-error
    (($ieee i32) ($type i32) ($operation i32) ($args :nullable-object)) ()
  #@(if (i32.eqz (local.get $ieee))
    (then (if (call $float-trap-type (local.get $type))
      (then (call $elementary-error (local.get $type) (local.get $operation) (local.get $args)))))))

(define-runtime-function $float-exception
    (($op i32) ($x f64) ($y f64) ($r f64)) (i32)
  #@(if (i32.eqz (call $finite-float-value-p (local.get $r)))
    (then
      ;; Only finite inputs and a nonzero divisor can overflow. Other
      ;; nonfinite results, including 0/0 and infinity - infinity, propagate.
      (if (i32.and (call $finite-float-value-p (local.get $x)) (call $finite-float-value-p (local.get $y)))
        (then (if (i32.or (i32.ne (local.get $op) (i32.const 3)) (f64.ne (local.get $y) (f64.const 0)))
          (then (return (i32.const ,(runtime-symbol-id 'floating-point-overflow)))))))
      (return (i32.const 0))))
  ;; The format includes subnormals. Only multiplication and division
  ;; can round a nonzero exact result to zero with same-format operands.
  #@(if (i32.and (i32.ge_u (local.get $op) (i32.const 2)) (f64.eq (local.get $r) (f64.const 0)))
    (then (if (i32.and (f64.ne (local.get $x) (f64.const 0))
                       (call $finite-float-value-p (local.get $y)))
      (then (if (f64.ne (local.get $y) (f64.const 0))
        (then (return (i32.const ,(runtime-symbol-id 'floating-point-underflow)))))))))
  #@(i32.const 0))

;; Share the same per-operation rounding in ordinary and range arithmetic.
(define-runtime-function $float-binary (($op i32) ($kind i32) ($x f64) ($y f64)) (f64)
  (:locals ($r f64))
  #@(block $done
    (if (i32.eqz (local.get $op))
      (then (local.set $r (f64.add (local.get $x) (local.get $y))) (br $done)))
    (if (i32.eq (local.get $op) (i32.const 1))
      (then (local.set $r (f64.sub (local.get $x) (local.get $y))) (br $done)))
    (if (i32.eq (local.get $op) (i32.const 2))
      (then (local.set $r (f64.mul (local.get $x) (local.get $y))) (br $done)))
    (local.set $r (if (result f64) (i32.eq (local.get $kind) (i32.const 3))
      (then (f64.promote_f32 (f32.div (f32.demote_f64 (local.get $x)) (f32.demote_f64 (local.get $y)))))
      (else (f64.div (local.get $x) (local.get $y))))))
  #@(call $checked-float (local.get $kind) (local.get $r)))

;; A reciprocal and a multi-argument fold report their actual arguments.
;; Only an internal operation without a source list reconstructs a pair.
(define-runtime-function $float-operands
    (($a :nullable-object) ($b :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(if (ref.is_null (local.get $args))
    (then (return (call $cons (local.get $a) (call $cons (local.get $b) (ref.null eq))))))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (return_call $native-arguments-list (local.get $args))))
  #@(local.get $args))

;; Reconstruct only omitted floats. Keep each boxed operand in its original
;; type, including an integer converted to the other operand's precision.
;; EXPT supplies its argument list instead of the intermediate factors.
(define-runtime-function $float-op
    (($op i32) ($kind i32) ($x f64) ($y f64) ($ieee i32)
     ($a :nullable-object) ($b :nullable-object) ($args :nullable-object)) (f64)
  (:locals ($r f64) ($type i32) ($id i32))
  #@(local.set $r (call $float-binary (local.get $op) (local.get $kind) (local.get $x) (local.get $y)))
  #@(if (local.get $ieee) (then (return (local.get $r))))
  #@(local.set $type (call $float-exception (local.get $op)
    (local.get $x) (local.get $y) (local.get $r)))
  #@(if (local.get $type)
    (then (if (call $float-trap-type (local.get $type))
      (then
        (if (i32.and (ref.is_null (local.get $a)) (i32.eqz (ref.is_null (local.get $args))))
          (then (local.set $id (i32.const ,(runtime-symbol-id 'expt))))
          (else
            (if (ref.is_null (local.get $a))
              (then (local.set $a (call $float (local.get $kind) (local.get $x)))))
            (if (ref.is_null (local.get $b))
              (then (local.set $b (call $float (local.get $kind) (local.get $y)))))
            (local.set $args (call $float-operands (local.get $a) (local.get $b) (local.get $args)))
            (local.set $id (select
              (select (i32.const ,(runtime-symbol-id '+)) (i32.const ,(runtime-symbol-id '-)) (i32.eqz (local.get $op)))
              (select (i32.const ,(runtime-symbol-id '*)) (i32.const ,(runtime-symbol-id '/))
                (i32.eq (local.get $op) (i32.const 2)))
              (i32.lt_u (local.get $op) (i32.const 2))))))
        (call $elementary-error (local.get $type) (local.get $id) (local.get $args))))))
  #@(local.get $r))

(define-runtime-section float-runtime-wat ()
  ($number-tag)
  ($number)
  ($real-tag)
  ($real)
  ($to-float-tagged)
  ($to-float)
  ($pow2)
  ($bitlength)
  ($uint64)
  ($rational)
  ($coerce-float) ($coerce-float-mode) ($coerce-float-raw)
  ($float-trap-type) ($float-error)
  ($float-exception) ($float-binary) ($float-operands) ($float-op)
  ($checked-float)
  ($float))

(define-runtime-function $zero
    (($x :object))
    (i32)
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 5))
      (then (return (i32.and (call $zero (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $x)))))
                             (call $zero (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $x)))))))))
  #@(if (i32.ge_u (call $tag (local.get $x)) (i32.const 3))
      (then (return (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.const 0)))))
  #@(i32.eqz (call $value-n (call $numerator (local.get $x)))))

(define-runtime-function $negate-number (($x :object)) (:object)
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 1))
    (then (return (call $negative (local.get $x)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 2))
    (then (return (call $node (i32.const 2) (i32.const 0)
      (call $negative (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $x)))))
      (struct.get $obj $b (ref.cast (ref $obj) (local.get $x))) (ref.null eq)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 5))
    (then (return (call $complex
      (call $negate-number (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $x)))))
      (call $negate-number (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $x)))))))))
  #@(call $float (call $tag (local.get $x)) (f64.neg (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))

(defun $lcm-native-cl ()
  (runtime-function-definition '$lcm-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$lcm-native-cl 'miricl-runtime:integer-lcm-list))))

(define-runtime-function $lcm-native (($args :nullable-object)) (:nullable-object)
  #@(call $check-apply-list (local.get $args))
  #@(call $lcm-native-cl (local.get $args)))

(defun $isqrt-native-cl ()
  (runtime-function-definition '$isqrt-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$isqrt-native-cl 'miricl-runtime:integer-square-root))))

(define-runtime-function $isqrt-native (($x :nullable-object)) (:nullable-object)
  #@(local.set $x (call $require-integer (local.get $x)))
  #@(if (i32.lt_s (call $value-n (local.get $x)) (i32.const 0))
    (then (call $list-type-error (local.get $x) (i32.const ,(runtime-symbol-id 'unsigned-byte)))))
  #@(call $isqrt-native-cl (local.get $x)))

(define-runtime-function $hypotenuse (($x f64) ($y f64)) (f64)
  (:locals ($scale f64) ($ratio f64))
  #@(local.set $x (f64.abs (local.get $x)))
  #@(local.set $y (f64.abs (local.get $y)))
  #@(local.set $scale (f64.max (local.get $x) (local.get $y)))
  #@(if (f64.eq (local.get $scale) (f64.const 0)) (then (return (f64.const 0))))
  #@(local.set $ratio (f64.div (f64.min (local.get $x) (local.get $y)) (local.get $scale)))
  #@(f64.mul (local.get $scale) (f64.sqrt (f64.add (f64.const 1) (f64.mul (local.get $ratio) (local.get $ratio))))))

(define-runtime-function $complex-absolute (($z :object) ($ieee i32)) (:object)
  (:locals ($a :object) ($b :object) ($kind i32))
  #@(drop (call $checked-numeric-layout (local.get $z) (i32.const 5)))
  #@(local.set $a (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $z)))))
  #@(local.set $b (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $z)))))
  #@(local.set $kind (select (i32.const 4) (i32.const 3) (i32.eq (call $tag (local.get $a)) (i32.const 4))))
  #@(call $elementary-float (local.get $kind) (call $hypotenuse
    (call $coerce-float-mode (local.get $a) (i32.const 4) (local.get $ieee))
    (call $coerce-float-mode (local.get $b) (i32.const 4) (local.get $ieee)))
    (i32.const ,(runtime-symbol-id 'abs)) (call $cons (local.get $z) (ref.null eq)) (local.get $ieee)))

(define-runtime-function $root-signum-native (($number :nullable-object) ($signum i32) ($ieee i32)) (:nullable-object)
  (:locals ($z :object) ($a :object) ($b :object) ($scale-object :object)
           ($kind i32) ($x f64) ($y f64) ($scale f64) ($norm f64) ($root f64) ($real f64) ($imag f64))
  #@(local.set $z (call $numeric-argument (local.get $number)
    (select (i32.const ,(runtime-symbol-id 'signum)) (i32.const ,(runtime-symbol-id 'sqrt))
      (local.get $signum)) (i32.const 1) (i32.const 1)))
  #@(if (local.get $signum)
    (then (if (call $zero (local.get $z)) (then (return (local.get $z))))))
  #@(if (i32.ne (call $tag (local.get $z)) (i32.const 5))
    (then
      (if (i32.and (local.get $signum) (i32.le_u (call $tag (local.get $z)) (i32.const 2)))
        (then (return (call $int (call $value-n (call $numerator (local.get $z)))))))
      (local.set $kind (select (i32.const 4) (i32.const 3) (i32.eq (call $tag (local.get $z)) (i32.const 4))))
      (local.set $x (call $coerce-float-mode (local.get $z) (i32.const 4) (local.get $ieee)))
      (if (local.get $signum)
        (then (return (call $float (local.get $kind) (f64.copysign (f64.const 1) (local.get $x))))))
      (if (f64.lt (local.get $x) (f64.const 0))
        (then (return (call $complex (call $float (local.get $kind) (f64.const 0))
          (call $elementary-float (local.get $kind) (f64.sqrt (f64.neg (local.get $x)))
            (i32.const ,(runtime-symbol-id 'sqrt)) (call $cons (local.get $z) (ref.null eq)) (local.get $ieee))))))
      (return (call $elementary-float (local.get $kind) (f64.sqrt (local.get $x))
        (i32.const ,(runtime-symbol-id 'sqrt)) (call $cons (local.get $z) (ref.null eq)) (local.get $ieee)))))
  #@(local.set $a (ref.as_non_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $z)))))
  #@(local.set $b (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $z)))))
  #@(local.set $kind (select (i32.const 4) (i32.const 3) (i32.eq (call $tag (local.get $a)) (i32.const 4))))
  #@(if (i32.and (local.get $signum) (i32.le_u (call $tag (local.get $a)) (i32.const 2)))
    (then
      ;; A rational complex can have arbitrarily large or tiny components.
      ;; Divide exactly before floating conversion so its unit vector remains
      ;; representable even when neither original component fits a float.
      (local.set $scale-object (if (result (ref eq))
        (i32.lt_s (call $value-n (call $numerator (local.get $a))) (i32.const 0))
        (then (call $negate-number (local.get $a))) (else (local.get $a))))
      (local.set $b (if (result (ref eq))
        (i32.lt_s (call $value-n (call $numerator (local.get $b))) (i32.const 0))
        (then (call $negate-number (local.get $b))) (else (local.get $b))))
      (if (i32.lt_s (call $compare (local.get $scale-object) (local.get $b)) (i32.const 0))
        (then (local.set $scale-object (local.get $b))))
      (local.set $b (ref.as_non_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $z)))))
      (local.set $x (call $coerce-float-mode (call $real-op (i32.const 3) (local.get $a) (local.get $scale-object)) (i32.const 4) (local.get $ieee)))
      (local.set $y (call $coerce-float-mode (call $real-op (i32.const 3) (local.get $b) (local.get $scale-object)) (i32.const 4) (local.get $ieee))))
    (else
      (local.set $x (call $coerce-float-mode (local.get $a) (i32.const 4) (local.get $ieee)))
      (local.set $y (call $coerce-float-mode (local.get $b) (i32.const 4) (local.get $ieee)))))
  #@(local.set $scale (f64.max (f64.abs (local.get $x)) (f64.abs (local.get $y))))
  #@(if (f64.eq (local.get $scale) (f64.const 0))
    (then (return (call $complex (call $float (local.get $kind) (f64.const 0))
      (call $float (local.get $kind) (local.get $y))))))
  #@(local.set $norm (call $hypotenuse (f64.div (local.get $x) (local.get $scale))
    (f64.div (local.get $y) (local.get $scale))))
  #@(if (local.get $signum)
    (then (return (call $complex
      (call $float (local.get $kind) (f64.div (f64.div (local.get $x) (local.get $scale)) (local.get $norm)))
      (call $float (local.get $kind) (f64.div (f64.div (local.get $y) (local.get $scale)) (local.get $norm)))))))
  ;; Compute the larger root component first, then divide to obtain the
  ;; smaller one. Scaling prevents both square overflow and cancellation.
  #@(local.set $root (f64.mul (f64.sqrt (local.get $scale))
    (f64.sqrt (f64.mul (f64.const 0.5)
      (f64.add (local.get $norm) (f64.div (f64.abs (local.get $x)) (local.get $scale)))))))
  #@(if (f64.ge (local.get $x) (f64.const 0))
    (then (local.set $real (local.get $root))
      (local.set $imag (f64.mul (f64.div (local.get $y) (local.get $root)) (f64.const 0.5))))
    (else (local.set $real (f64.mul (f64.div (f64.abs (local.get $y)) (local.get $root)) (f64.const 0.5)))
      (local.set $imag (f64.copysign (local.get $root) (local.get $y)))))
  #@(call $complex (call $float (local.get $kind) (local.get $real)) (call $float (local.get $kind) (local.get $imag))))

(define-runtime-function $real-op (($op i32) ($a :object) ($b :object)) (:object)
  #@(return_call $real-op-mode (local.get $op) (local.get $a) (local.get $b) (i32.const 0)))

(define-runtime-function $real-op-mode
    (($op i32) ($a :object) ($b :object) ($ieee i32))
    (:object)
  #@(return_call $real-op-mode-arguments (local.get $op) (local.get $a) (local.get $b)
    (local.get $ieee) (ref.null eq) (call $tag (local.get $a)) (call $tag (local.get $b))))

(define-runtime-function $real-op-mode-arguments
    (($op i32) ($a :object) ($b :object) ($ieee i32) ($args :nullable-object)
     ($ta i32) ($tb i32))
    (:object)
  (:locals ($kind i32)
           ($x f64)
           ($y f64)
           ($an :object)
           ($ad :object)
           ($bn :object)
           ($bd :object)
           ($g :object)
           ($negative i32))
  #@(local.set $kind (select (local.get $ta) (local.get $tb)
    (i32.gt_u (local.get $ta) (local.get $tb))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
    (then
      (local.set $x (call $coerce-float-mode (local.get $a) (local.get $kind) (local.get $ieee)))
      (local.set $y (call $coerce-float-mode (local.get $b) (local.get $kind) (local.get $ieee)))
      (return (call $float (local.get $kind) (call $float-op (local.get $op) (local.get $kind)
        (local.get $x) (local.get $y) (local.get $ieee) (local.get $a) (local.get $b) (local.get $args))))))
  #@(if (i32.and (i32.eq (local.get $op) (i32.const 3)) (call $zero (local.get $b)))
    (then (call $division-error (local.get $a) (local.get $b))))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
      (then (if (i32.eq (local.get $op) (i32.const 3)) (then (return_call $ratio (local.get $a) (local.get $b))))
            (if (i32.eq (local.get $op) (i32.const 2)) (then (return (call $imul (local.get $a) (local.get $b)))))
            (if (i32.eq (local.get $op) (i32.const 1)) (then (return_call $isub (local.get $a) (local.get $b))))
            (return_call $iadd (local.get $a) (local.get $b))))
  #@(local.set $an (call $numerator (local.get $a)))
  #@(local.set $ad (call $denominator (local.get $a)))
  #@(local.set $bn (call $numerator (local.get $b)))
  #@(local.set $bd (call $denominator (local.get $b)))
  #@(if (i32.le_u (local.get $op) (i32.const 1))
      (then
        (if (i32.eq (local.get $op) (i32.const 1)) (then (local.set $bn (call $negative (local.get $bn)))))
        ;; Adding an integer to a reduced nonintegral ratio cannot introduce
        ;; a common divisor. Keep its immutable denominator without a new GCD.
        (if (i32.ne (call $tag (local.get $a)) (call $tag (local.get $b)))
          (then (return (call $node (i32.const 2) (i32.const 0)
            (call $iadd (call $imul (local.get $an) (local.get $bd))
              (call $imul (local.get $bn) (local.get $ad)))
            (if (result (ref eq)) (i32.eq (call $tag (local.get $a)) (i32.const 2))
              (then (local.get $ad)) (else (local.get $bd))) (ref.null eq)))))
        ;; For reduced ratios, only common denominator factors can divide
        ;; the sum's numerator. Cancel those factors before forming the
        ;; denominator, instead of taking a GCD of the full cross products.
        (local.set $g (call $gcd (local.get $ad) (local.get $bd)))
        (if (call $integer-one-p (local.get $g))
          (then
            (local.set $an (call $iadd (call $imul (local.get $an) (local.get $bd))
              (call $imul (local.get $bn) (local.get $ad)))))
          (else
            (local.set $ad (call $quotient (local.get $ad) (local.get $g)))
            (local.set $an (call $iadd
              (call $imul (local.get $an) (call $quotient (local.get $bd) (local.get $g)))
              (call $imul (local.get $bn) (local.get $ad))))
            (local.set $g (call $gcd (local.get $an) (local.get $g)))
            (if (i32.eqz (call $integer-one-p (local.get $g)))
              (then
                ;; $QUOTIENT divides magnitudes; restore the numerator sign.
                (local.set $negative (i32.lt_s (call $value-n (local.get $an)) (i32.const 0)))
                (local.set $an (call $quotient (local.get $an) (local.get $g)))
                (if (local.get $negative) (then (local.set $an (call $negative (local.get $an)))))
                (local.set $bd (call $quotient (local.get $bd) (local.get $g)))))))
        (local.set $ad (call $imul (local.get $ad) (local.get $bd)))
        (return_call $reduced-ratio (local.get $an) (local.get $ad))))
  #@(if (ref.eq (local.get $a) (local.get $b))
    (then
      ;; Squaring a reduced fraction preserves coprimality.
      (if (i32.eq (local.get $op) (i32.const 3)) (then (return (ref.i31 (i32.const 1)))))
      (return_call $reduced-ratio (call $imul (local.get $an) (local.get $an))
                                  (call $imul (local.get $ad) (local.get $ad)))))
  #@(local.set $negative (i32.mul (call $value-n (local.get $an)) (call $value-n (local.get $bn))))
  #@(if (i32.eqz (local.get $negative)) (then (return (ref.i31 (i32.const 0)))))
  #@(local.set $an (call $iabs (local.get $an)))
  #@(local.set $bn (call $iabs (local.get $bn)))
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then (local.set $g (local.get $bn))
          (local.set $bn (local.get $bd))
          (local.set $bd (local.get $g))))
  ;; In (AN/AD)*(BN/BD) each input pair is already coprime. Only
  ;; factors crossing from one numerator to the other denominator can cancel.
  #@(call $cancel-factors (local.get $an) (local.get $bd))
  #@(local.set $bd) #@(local.set $an)
  #@(call $cancel-factors (local.get $ad) (local.get $bn))
  #@(local.set $bn) #@(local.set $ad)
  #@(local.set $an (call $factor-product (local.get $an) (local.get $bn)))
  #@(if (i32.lt_s (local.get $negative) (i32.const 0))
    (then (local.set $an (call $negative (local.get $an)))))
  #@(return_call $reduced-ratio (local.get $an) (call $factor-product (local.get $ad) (local.get $bd))))

(define-runtime-function $part
    (($x :object) ($imaginary i32))
    (:object)
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 5))
      (then (return (ref.as_non_null (if (result (ref null eq)) (local.get $imaginary)
                    (then (struct.get $obj $b (ref.cast (ref $obj) (local.get $x)))) (else (struct.get $obj $a (ref.cast (ref $obj) (local.get $x)))))))))
  #@(if (result (ref eq)) (local.get $imaginary)
      (then (if (result (ref eq)) (i32.ge_u (call $tag (local.get $x)) (i32.const 3))
                (then (call $float (call $tag (local.get $x)) (f64.copysign (f64.const 0) (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))))))
                (else (call $int (i32.const 0))))) (else (local.get $x))))

(define-runtime-function $complex (($a :object) ($b :object)) (:object)
  #@(return_call $complex-mode (local.get $a) (local.get $b) (i32.const 0)))

(define-runtime-function $complex-mode
    (($a :object) ($b :object) ($ieee i32))
    (:object)
  (:locals ($kind i32))
  #@(drop (call $real (local.get $a)))
  #@(drop (call $real (local.get $b)))
  #@(local.set $kind (select (call $tag (local.get $a)) (call $tag (local.get $b))
                          (i32.gt_u (call $tag (local.get $a)) (call $tag (local.get $b)))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
      (then
        (if (i32.ne (call $tag (local.get $a)) (local.get $kind))
          (then (local.set $a (call $float (local.get $kind) (call $coerce-float-mode (local.get $a) (local.get $kind) (local.get $ieee))))))
        (if (i32.ne (call $tag (local.get $b)) (local.get $kind))
          (then (local.set $b (call $float (local.get $kind) (call $coerce-float-mode (local.get $b) (local.get $kind) (local.get $ieee)))))))
      (else (if (call $zero (local.get $b)) (then (return (local.get $a))))))
  #@(call $node (i32.const 5) (i32.const 0) (local.get $a) (local.get $b) (ref.null eq)))

;; Component pairs stay in registers after contagion. Both result components
;; have the same known float format, so even a zero imaginary part stays
;; complex. Leave the ordinary object layout visible to all other consumers.
(define-runtime-function $box-float-complex (($kind i32) ($x f64) ($y f64)) (:object)
  (wat-new-object #@(i32.const 5)
    :a #@(call $float (local.get $kind) (local.get $x))
    :b #@(call $float (local.get $kind) (local.get $y))))

;; The scalar trap path reconstructs intermediate operands only on error.
;; Preserve every product's rounding before either sum, including at SAFETY 3.
(defun complex-float-component-wat (op x y)
  (flet ((operand (value) (if (symbolp value) `(local.get ,value) value)))
    `(call $float-op ,(if (integerp op) `(i32.const ,op) `(local.get ,op)) (local.get $kind)
       ,(operand x) ,(operand y) (local.get $ieee) (ref.null eq) (ref.null eq) (ref.null eq))))

;; Both components of each operand have already been rounded to KIND.
;; Status zero requests exact division. The caller retains the original
;; inputs, and a speculative IEEE packet must decline before any service.
(define-runtime-function $complex-float-binary
    (($op i32) ($kind i32) ($ar f64) ($ai f64) ($br f64) ($bi f64) ($ieee i32)) (f64 f64 i32)
  #@(if (i32.lt_u (local.get $op) (i32.const 2))
    (then (return ,(complex-float-component-wat '$op '$ar '$br)
                  ,(complex-float-component-wat '$op '$ai '$bi) (i32.const 1))))
  #@(if (i32.eq (local.get $op) (i32.const 2))
    (then (return
      ,(complex-float-component-wat 1 (complex-float-component-wat 2 '$ar '$br)
                                    (complex-float-component-wat 2 '$ai '$bi))
      ,(complex-float-component-wat 0 (complex-float-component-wat 2 '$ar '$bi)
                                    (complex-float-component-wat 2 '$ai '$br))
      (i32.const 1))))
  #@(return_call $complex-float-quotient (local.get $ar) (local.get $ai) (local.get $br) (local.get $bi)))

;; Scale before squaring. An overflowing intermediate can still cancel
;; or multiply by zero. Conversely, shrinking either component into the
;; subnormal range can discard bits before a subsequent rescaling or sum.
;; Request exact recovery only for finite inputs.
(define-runtime-function $complex-float-quotient
    (($ar f64) ($ai f64) ($x f64) ($y f64)) (f64 f64 i32)
  (:locals ($scale f64) ($d f64) ($u f64) ($v f64) ($finite i32)
           ($small f64) ($bound f64) ($recover i32))
  #@(local.set $scale (f64.max (f64.abs (local.get $x)) (f64.abs (local.get $y))))
  #@(if (f64.eq (local.get $scale) (f64.const 0))
    (then (return (f64.div (local.get $ar) (local.get $x))
                  (f64.div (local.get $ai) (local.get $x)) (i32.const 1))))
  #@(local.set $finite (call $finite-float-value-p (local.get $scale)))
  #@(local.set $small (f64.min (f64.abs (local.get $x)) (f64.abs (local.get $y))))
  #@(local.set $x (f64.div (local.get $x) (local.get $scale)))
  #@(local.set $y (f64.div (local.get $y) (local.get $scale)))
  ;; On an axis the normalized components are a signed unit and zero.
  ;; Form the exact numerators before scaling. This keeps the sign of a
  ;; tiny result and avoids multiplying an overflowing quotient by zero.
  #@(if (f64.eq (local.get $small) (f64.const 0))
    (then (return
      (f64.div (f64.add (f64.mul (local.get $ar) (local.get $x))
                        (f64.mul (local.get $ai) (local.get $y))) (local.get $scale))
      (f64.div (f64.sub (f64.mul (local.get $ai) (local.get $x))
                        (f64.mul (local.get $ar) (local.get $y))) (local.get $scale))
      (i32.const 1))))
  #@(local.set $d (f64.add (f64.mul (local.get $x) (local.get $x)) (f64.mul (local.get $y) (local.get $y))))
  #@(if (f64.ge (local.get $scale) (f64.const 1))
    (then (local.set $u (f64.div (f64.div (local.get $ar) (local.get $scale)) (local.get $d)))
          (local.set $v (f64.div (f64.div (local.get $ai) (local.get $scale)) (local.get $d))))
    (else (local.set $u (f64.div (f64.div (local.get $ar) (local.get $d)) (local.get $scale)))
          (local.set $v (f64.div (f64.div (local.get $ai) (local.get $d)) (local.get $scale)))))
  ;; Protect X/SCALE and Y/SCALE, and both numerator components
  ;; divided by D*max(1,SCALE). Test before shrinking, including the case
  ;; where the quotient would already be zero. Keep signed zeros for 0/Z.
  #@(if (i32.or (f64.ne (local.get $ar) (f64.const 0)) (f64.ne (local.get $ai) (f64.const 0)))
    (then
      (local.set $bound (f64.const 2.2250738585072014e-308))
      (local.set $recover (f64.lt (local.get $small) (f64.mul (local.get $scale) (local.get $bound))))
      (local.set $bound (f64.mul (f64.mul (local.get $bound) (f64.max (f64.const 1) (local.get $scale))) (local.get $d)))
      ,@(loop for part in '($ar $ai) collect
          `(if (i32.and (f64.ne (local.get ,part) (f64.const 0))
                        (f64.lt (f64.abs (local.get ,part)) (local.get $bound)))
             (then (local.set $recover (i32.const 1)))))))
  #@(if (i32.or (local.get $recover)
               (i32.eqz (i32.and (call $finite-float-value-p (local.get $u))
                                 (call $finite-float-value-p (local.get $v)))))
    (then (if (i32.and (local.get $finite) (i32.and (call $finite-float-value-p (local.get $ar))
                                                   (call $finite-float-value-p (local.get $ai))))
      (then (return (f64.const 0) (f64.const 0) (i32.const 0))))))
  ;; Both divisor components are nonzero. With just one nonzero numerator
  ;; component, adding a zero term could erase a negative underflow sign.
  #@(if (f64.eq (local.get $v) (f64.const 0))
    (then (if (f64.ne (local.get $u) (f64.const 0))
      (then (return (f64.mul (local.get $u) (local.get $x))
                    (f64.neg (f64.mul (local.get $u) (local.get $y))) (i32.const 1)))))
    (else (if (f64.eq (local.get $u) (f64.const 0))
      (then (return (f64.mul (local.get $v) (local.get $y))
                    (f64.mul (local.get $v) (local.get $x)) (i32.const 1))))))
  #@(f64.add (f64.mul (local.get $u) (local.get $x)) (f64.mul (local.get $v) (local.get $y)))
  #@(f64.sub (f64.mul (local.get $v) (local.get $x)) (f64.mul (local.get $u) (local.get $y)))
  #@(i32.const 1))

;; In checked arithmetic a rounded zero is ambiguous only if one of its
;; two numerator products has nonzero factors. Preserve zeros from two
;; zero products, including their signs, without an exact recomputation.
(defun ambiguous-quotient-zero-wat (part first second)
  (flet ((term (x y)
           `(i32.and (f64.ne (local.get ,x) (f64.const 0))
                     (f64.ne (local.get ,y) (f64.const 0)))))
    `(i32.and (f64.eq (call $checked-float (local.get $kind) (local.get ,part)) (f64.const 0))
              (i32.or ,(term '$x first) ,(term '$y second)))))

(define-runtime-function $complex-quotient-part
    (($kind i32) ($nonzero i32) ($a :nullable-object) ($b :nullable-object)
     ($args :nullable-object) ($value f64)) (:object)
  (:locals ($type i32))
  #@(local.set $value (call $checked-float (local.get $kind) (local.get $value)))
  #@(if (i32.eqz (call $finite-float-value-p (local.get $value)))
    (then (if (i32.and (call $finite-number-p (ref.as_non_null (local.get $a)))
                       (call $finite-number-p (ref.as_non_null (local.get $b))))
      (then (local.set $type (i32.const ,(runtime-symbol-id 'floating-point-overflow))))))
    (else (if (i32.and (local.get $nonzero) (f64.eq (local.get $value) (f64.const 0)))
      (then (local.set $type (i32.const ,(runtime-symbol-id 'floating-point-underflow)))))))
  #@(if (local.get $type)
    (then (if (call $float-trap-type (local.get $type))
      (then (call $elementary-error (local.get $type) (i32.const ,(runtime-symbol-id '/))
        (call $float-operands (local.get $a) (local.get $b) (local.get $args)))))))
  #@(call $float (local.get $kind) (local.get $value)))

(define-runtime-function $finite-number-p (($x :object)) (i32)
  #@(if (i32.lt_u (call $tag (local.get $x)) (i32.const 3)) (then (return (i32.const 1))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 5))
    (then (return (i32.and (call $finite-number-p (call $part (local.get $x) (i32.const 0)))
      (call $finite-number-p (call $part (local.get $x) (i32.const 1)))))))
  #@(call $finite-float-value-p (struct.get $obj $f (ref.cast (ref $obj) (local.get $x)))))

(define-runtime-function $op (($op i32) ($a :nullable-object) ($b :nullable-object)) (:object)
  #@(return_call $op-mode (local.get $op) (local.get $a) (local.get $b) (i32.const 0)))

(define-runtime-function $op-mode
    (($op i32) ($a :nullable-object) ($b :nullable-object) ($ieee i32))
    (:object)
  #@(return_call $op-mode-arguments (local.get $op) (local.get $a) (local.get $b)
    (local.get $ieee) (ref.null eq) (i32.const 0)))

(define-runtime-function $op-mode-arguments
    (($op i32) ($a :nullable-object) ($b :nullable-object) ($ieee i32) ($args :nullable-object) ($ordinal i32))
    (:object)
  (:locals ($ta i32) ($tb i32)
           ($ar :object)
           ($ai :object)
           ($br :object)
           ($bi :object)
           ($den :object)
           ($kind i32)
           ($x f64)
           ($y f64)
           ($u f64)
           ($v f64)
           ($real f64) ($imag f64) ($ok i32) ($nonzero-r i32) ($nonzero-i i32))
  ;; Integer arithmetic needs no numeric contagion or floating/complex
  ;; dispatch. This also keeps small loop counters on IADD's short path.
  #@(if (i32.and (i32.eq (local.tee $ta (call $tag (local.get $a))) (i32.const 1))
                 (i32.eq (local.tee $tb (call $tag (local.get $b))) (i32.const 1)))
    (then
      (if (i32.eqz (local.get $op))
        (then (return (call $iadd (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))))
      (if (i32.eq (local.get $op) (i32.const 1))
        (then
          (return (call $isub (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))))
      (if (i32.eq (local.get $op) (i32.const 2))
        (then (return (call $imul (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))))))
  ;; Reuse both checked tags before any intervening call. Keep the ordered
  ;; NUMBER errors and complex dispatch for every other combination.
  #@(if (i32.and (i32.lt_u (i32.sub (local.get $ta) (i32.const 1)) (i32.const 4))
                 (i32.lt_u (i32.sub (local.get $tb) (i32.const 1)) (i32.const 4)))
      (then (return_call $real-op-mode-arguments (local.get $op)
        (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $ieee)
        (local.get $args) (local.get $ta) (local.get $tb))))
  #@(drop (call $number (local.get $a)))
  #@(drop (call $numeric-argument-tag (local.get $b)
    (i32.add (i32.const ,(runtime-symbol-id '+)) (local.get $op)) (local.get $ordinal) (i32.const 1)))
  ;; List and fixed call entries can supply unchecked component slots.
  #@(if (i32.eq (local.get $ta) (i32.const 5))
    (then (drop (call $checked-numeric-layout (local.get $a) (i32.const 5)))))
  #@(if (i32.eq (local.get $tb) (i32.const 5))
    (then (drop (call $checked-numeric-layout (local.get $b) (i32.const 5)))))
  #@(local.set $ar (call $part (ref.as_non_null (local.get $a)) (i32.const 0)))
  #@(local.set $ai (call $part (ref.as_non_null (local.get $a)) (i32.const 1)))
  #@(local.set $br (call $part (ref.as_non_null (local.get $b)) (i32.const 0)))
  #@(local.set $bi (call $part (ref.as_non_null (local.get $b)) (i32.const 1)))
  #@(local.set $kind (i32.const 0))
  (runtime-wat-forms (loop for part in '($ar $ai $br $bi) collect
      `(if (i32.gt_u (call $tag (local.get ,part)) (local.get $kind))
           (then (local.set $kind (call $tag (local.get ,part)))))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
    (then
      ,@(loop for part in '($ar $ai $br $bi) for value in '($x $y $u $v) collect
          `(local.set ,value (call $checked-float (local.get $kind)
             (call $coerce-float-mode (local.get ,part) (local.get $kind) (local.get $ieee)))))
      (call $complex-float-binary (local.get $op) (local.get $kind)
        (local.get $x) (local.get $y) (local.get $u) (local.get $v) (local.get $ieee))
      (local.set $ok) (local.set $imag) (local.set $real)
      (if (i32.and (i32.eq (local.get $op) (i32.const 3)) (i32.eqz (local.get $ieee)))
        (then
          (if (i32.or ,(ambiguous-quotient-zero-wat '$real '$u '$v)
                      ,(ambiguous-quotient-zero-wat '$imag '$v '$u))
            (then
              ;; Exclude ordinary cancellations. If both numerator parts
              ;; exceed SCALE * 2^-64, each dot product has a term larger
              ;; than SCALE^2 * 2^-64. Even cancellation of two 2p-bit
              ;; products can leave no nonzero quotient smaller than
              ;; 2^(-64-2p-3), above the zero-rounding threshold at p=24
              ;; and p=53. The strict comparison also tolerates rounding
              ;; the bound in the subnormal range.
              (if (i32.and
                    (f64.le (f64.min (f64.abs (local.get $x)) (f64.abs (local.get $y)))
                            (f64.mul (f64.max (f64.abs (local.get $u)) (f64.abs (local.get $v)))
                                     (f64.const 5.421010862427522e-20)))
                    (i32.and (i32.and (call $finite-float-value-p (local.get $x))
                                      (call $finite-float-value-p (local.get $y)))
                             (i32.and (call $finite-float-value-p (local.get $u))
                                      (call $finite-float-value-p (local.get $v)))))
                (then (local.set $ok (i32.const 0))))))))
      (if (i32.eqz (local.get $ok))
        (then
          ;; Reconstruct the already coerced components only for exact division.
          (local.set $den (call $op (i32.const 3)
            (call $complex (call $rational (call $float (local.get $kind) (local.get $x)))
                           (call $rational (call $float (local.get $kind) (local.get $y))))
            (call $complex (call $rational (call $float (local.get $kind) (local.get $u)))
                           (call $rational (call $float (local.get $kind) (local.get $v))))))
          ;; Save the exact nonzero bits before narrowing. A component that
          ;; was already an exact signed zero keeps its original sign.
          ,@(loop for part in '($ar $ai) for value in '($real $imag)
                  for flag in '($nonzero-r $nonzero-i) for index from 0
                  append `((local.set ,part (call $part (local.get $den) (i32.const ,index)))
                           (local.set ,flag (i32.eqz (call $zero (local.get ,part))))
                           (if (i32.or (local.get ,flag) (f64.ne (local.get ,value) (f64.const 0)))
                             (then (local.set ,value (call $coerce-float-raw (local.get ,part) (local.get $kind)))))))))
      ;; Division classifies the final components with the original operands.
      ;; A zero float divisor produces IEEE results at every safety level.
      (if (i32.and (i32.eq (local.get $op) (i32.const 3)) (i32.eqz (local.get $ieee)))
        (then (if (i32.or (f64.ne (local.get $u) (f64.const 0)) (f64.ne (local.get $v) (f64.const 0)))
          (then (return (call $complex
            (call $complex-quotient-part (local.get $kind) (local.get $nonzero-r)
              (local.get $a) (local.get $b) (local.get $args) (local.get $real))
            (call $complex-quotient-part (local.get $kind) (local.get $nonzero-i)
              (local.get $a) (local.get $b) (local.get $args) (local.get $imag))))))))
      (return_call $box-float-complex (local.get $kind) (local.get $real) (local.get $imag))))
  #@(if (i32.le_u (local.get $op) (i32.const 1))
      (then (return (call $complex (call $real-op-mode (local.get $op) (local.get $ar) (local.get $br) (local.get $ieee))
                                  (call $real-op-mode (local.get $op) (local.get $ai) (local.get $bi) (local.get $ieee))))))
  #@(if (i32.eq (local.get $op) (i32.const 2))
      (then (return (call $complex
        (call $real-op-mode (i32.const 1) (call $real-op-mode (i32.const 2) (local.get $ar) (local.get $br) (local.get $ieee))
                                   (call $real-op-mode (i32.const 2) (local.get $ai) (local.get $bi) (local.get $ieee)) (local.get $ieee))
        (call $real-op-mode (i32.const 0) (call $real-op-mode (i32.const 2) (local.get $ar) (local.get $bi) (local.get $ieee))
                                   (call $real-op-mode (i32.const 2) (local.get $ai) (local.get $br) (local.get $ieee)) (local.get $ieee))))))
  #@(local.set $den (call $real-op (i32.const 0) (call $real-op (i32.const 2) (local.get $br) (local.get $br))
                                            (call $real-op (i32.const 2) (local.get $bi) (local.get $bi))))
  #@(call $complex
    (call $real-op (i32.const 3)
      (call $real-op (i32.const 0) (call $real-op (i32.const 2) (local.get $ar) (local.get $br))
                                 (call $real-op (i32.const 2) (local.get $ai) (local.get $bi))) (local.get $den))
    (call $real-op (i32.const 3)
      (call $real-op (i32.const 1) (call $real-op (i32.const 2) (local.get $ai) (local.get $br))
                                 (call $real-op (i32.const 2) (local.get $ar) (local.get $bi))) (local.get $den))))

(define-runtime-function $comparison-floatp (($x :object) ($kind i32)) (i32)
  ;; Every stored float is exactly representable as f64. Three base-2^15
  ;; integer digits also fit exactly; larger integers retain rational comparison.
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
    (then (return (i32.const 1))))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (return (i32.le_u (call $integer-length (ref.as_non_null (local.get $x))) (i32.const 3)))))
  #@(i32.const 0))

(define-runtime-function $compare-rationally (($a :object) ($b :object)) (i32)
  #@(local.set $a (call $rational (local.get $a)))
  #@(local.set $b (call $rational (local.get $b)))
  #@(call $value-n (call $iadd
    (call $imul (call $numerator (local.get $a)) (call $denominator (local.get $b)))
    (call $negative (call $imul (call $numerator (local.get $b)) (call $denominator (local.get $a)))))))

(define-runtime-function $compare-reals-tagged
    (($a :object) ($b :object) ($tag-a i32) ($tag-b i32))
    (i32)
  (:locals ($sign-a i32) ($sign-b i32) ($x f64) ($y f64))
  #@(if (i32.and (i32.eq (local.get $tag-a) (i32.const 1))
                 (i32.eq (local.get $tag-b) (i32.const 1)))
    (then
      (if (i32.and (call $scalar-integer-p (local.get $a)) (call $scalar-integer-p (local.get $b)))
        (then (return (i32.sub
          (i64.gt_s (call $scalar-integer-value (local.get $a)) (call $scalar-integer-value (local.get $b)))
          (i64.lt_s (call $scalar-integer-value (local.get $a)) (call $scalar-integer-value (local.get $b)))))))
      (local.set $sign-a (call $value-n (local.get $a)))
      (local.set $sign-b (call $value-n (local.get $b)))
      (if (i32.ne (local.get $sign-a) (local.get $sign-b))
        (then (return (i32.sub (local.get $sign-a) (local.get $sign-b)))))
      (return (i32.mul (local.get $sign-a) (call $compare-magnitudes (local.get $a) (local.get $b))))))
  #@(if (i32.and (call $comparison-floatp (local.get $a) (local.get $tag-a))
                 (call $comparison-floatp (local.get $b) (local.get $tag-b)))
    (then
      (local.set $x (call $to-float-tagged (local.get $a) (local.get $tag-a)))
      (local.set $y (call $to-float-tagged (local.get $b) (local.get $tag-b)))
      (return (i32.sub (f64.gt (local.get $x) (local.get $y)) (f64.lt (local.get $x) (local.get $y))))))
  #@(return_call $compare-rationally (local.get $a) (local.get $b)))

(define-runtime-function $compare (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($tag-a i32) ($tag-b i32))
  #@(local.set $tag-a (call $real-tag (local.get $a)))
  #@(local.set $tag-b (call $real-tag (local.get $b)))
  #@(return_call $compare-reals-tagged
    (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $tag-a) (local.get $tag-b)))

(define-runtime-function $finite-float-value-p (($value f64)) (i32)
  #@(f64.lt (f64.abs (local.get $value)) (f64.const inf)))

(define-runtime-function $numeric-equal-tagged
    (($a :object) ($b :object) ($tag-a i32) ($tag-b i32))
    (i32)
  (:locals ($float f64))
  #@(if (i32.or (i32.eq (local.get $tag-a) (i32.const 5))
              (i32.eq (local.get $tag-b) (i32.const 5)))
      (then (return (i32.and
        (call $equal (call $part (local.get $a) (i32.const 0))
                     (call $part (local.get $b) (i32.const 0)))
        (call $equal (call $part (local.get $a) (i32.const 1))
                     (call $part (local.get $b) (i32.const 1)))))))
  ;; BITS-FLOAT can supply values outside ordinary CL arithmetic. A NaN
  ;; is unordered, and an infinity can equal only another float of that sign.
  #@(if (i32.or (i32.ge_u (local.get $tag-a) (i32.const 3))
                (i32.ge_u (local.get $tag-b) (i32.const 3)))
    (then
      (if (i32.and (call $comparison-floatp (local.get $a) (local.get $tag-a))
                   (call $comparison-floatp (local.get $b) (local.get $tag-b)))
        (then (return (f64.eq (call $to-float-tagged (local.get $a) (local.get $tag-a))
                             (call $to-float-tagged (local.get $b) (local.get $tag-b))))))
      (local.set $float (struct.get $obj $f (ref.cast (ref $obj)
        (select (result (ref null eq)) (local.get $a) (local.get $b)
          (i32.ge_u (local.get $tag-a) (i32.const 3))))))
      (if (i32.eqz (call $finite-float-value-p (local.get $float)))
        (then (return (i32.const 0))))
      (return (i32.eqz (call $compare-rationally (local.get $a) (local.get $b))))))
  #@(i32.eqz (call $compare-reals-tagged (local.get $a) (local.get $b) (local.get $tag-a) (local.get $tag-b))))

(define-runtime-function $equal (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($tag-a i32) ($tag-b i32))
  #@(local.set $tag-a (call $number-tag (local.get $a)))
  #@(local.set $tag-b (call $number-tag (local.get $b)))
  #@(return_call $numeric-equal-tagged
    (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $tag-a) (local.get $tag-b)))

(define-runtime-function $extremum (($args :nullable-object) ($minimum i32)) (:nullable-object)
  (:locals ($result :object) ($candidate :object) ($comparison i32) ($id i32) ($ordinal i32))
  (wat-arity 1 2147483647)
  #@(local.set $id (select (i32.const ,(runtime-symbol-id 'min)) (i32.const ,(runtime-symbol-id 'max))
    (local.get $minimum)))
  #@(local.set $ordinal (i32.const 1))
  #@(local.set $result (call $numeric-argument (call $car (local.get $args))
    (local.get $id) (local.get $ordinal) (i32.const 0)))
  #@(local.set $args (call $cdr (local.get $args)))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $args)))
    (local.set $ordinal (i32.add (local.get $ordinal) (i32.const 1)))
    (local.set $candidate (call $numeric-argument (call $car (local.get $args))
      (local.get $id) (local.get $ordinal) (i32.const 0)))
    (local.set $comparison (call $compare (local.get $candidate) (local.get $result)))
    ;; Returning an original argument is permitted without float contagion.
    ;; Keep the first argument in a tie, including signed zero.
    (if (if (result i32) (local.get $minimum)
          (then (i32.lt_s (local.get $comparison) (i32.const 0)))
          (else (i32.gt_s (local.get $comparison) (i32.const 0))))
      (then (local.set $result (local.get $candidate))))
    (local.set $args (call $cdr (local.get $args))) (br $next)))
  #@(local.get $result))

(define-runtime-function $oddp-native (($x :nullable-object)) (:nullable-object)
  #@(if (i32.ne (call $tag (local.get $x)) (i32.const 1))
    (then (call $type-fail (local.get $x) (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(call $bool (i32.and (call $digit (ref.as_non_null (local.get $x)) (i32.const 0)) (i32.const 1))))

(define-runtime-function $expt-one (($a :object) ($b :object)) (:object)
  (:locals ($ak i32) ($bk i32) ($kind i32) ($one :object))
  #@(local.set $ak (call $tag (call $part (local.get $a) (i32.const 0))))
  #@(local.set $bk (call $tag (call $part (local.get $b) (i32.const 0))))
  #@(local.set $kind (select (local.get $ak) (local.get $bk) (i32.gt_u (local.get $ak) (local.get $bk))))
  #@(if (i32.lt_u (local.get $kind) (i32.const 3)) (then (return (call $int (i32.const 1)))))
  #@(local.set $one (call $float (local.get $kind) (f64.const 1)))
  #@(if (i32.or (i32.eq (call $tag (local.get $a)) (i32.const 5))
                (i32.eq (call $tag (local.get $b)) (i32.const 5)))
    (then (return (call $complex (local.get $one) (call $float (local.get $kind) (f64.const 0))))))
  #@(local.get $one))

(define-runtime-section numeric-runtime-wat ()
  ($numeric-argument-tag) ($numeric-argument)
  ($zero)
  ($negate-number) ($lcm-native-cl) ($lcm-native) ($isqrt-native-cl) ($isqrt-native)
  ($hypotenuse) ($complex-absolute) ($root-signum-native)
  ($real-op) ($real-op-mode) ($real-op-mode-arguments)
  ($part)
  ($complex) ($complex-mode) ($complex-quotient-part)
  ($box-float-complex) ($complex-float-binary) ($complex-float-quotient)
  ($op) ($op-mode) ($op-mode-arguments) ($expt-one)
  ($comparison-floatp)
  ($compare-rationally)
  ($compare-reals-tagged)
  ($compare)
  ($finite-number-p) ($finite-float-value-p) ($numeric-equal-tagged) ($equal) ($extremum) ($oddp-native))
