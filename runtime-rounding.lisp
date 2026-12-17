;;;; Real quotient/remainder operations; integer and rational division is exact.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Modes: FLOOR=0, CEILING=1, TRUNCATE=2, ROUND=3.
(define-runtime-function $rounding-native
    (($a :object) ($b :object) ($mode i32) ($floating i32)) (:object :object)
  #@(return_call $rounding-native-mode (local.get $a) (local.get $b) (local.get $mode)
    (local.get $floating) (i32.const 0)))

(define-runtime-function $rounding-i31 (($a i32) ($b i32) ($mode i32)) (i32 i32)
  (:locals ($q i32) ($r i32) ($negative i32) ($adjust i32) ($twice i32) ($divisor i32))
  ;; Callers prove both inputs are signed i31 and B is nonzero.
  ;; Division fits i32. The positive 2^30 quotient of -2^30 / -1 needs promotion.
  #@(local.set $q (i32.div_s (local.get $a) (local.get $b)))
  #@(local.set $r (i32.rem_s (local.get $a) (local.get $b)))
  #@(if (local.get $r)
    (then
      (local.set $negative (i32.lt_s (i32.xor (local.get $a) (local.get $b)) (i32.const 0)))
      (if (i32.eq (local.get $mode) (i32.const 0))
        (then (local.set $adjust (local.get $negative))))
      (if (i32.eq (local.get $mode) (i32.const 1))
        (then (local.set $adjust (i32.eqz (local.get $negative)))))
      (if (i32.eq (local.get $mode) (i32.const 3))
        (then
          ;; |R| < |B| <= 2^30, so both magnitudes and twice |R| fit i32.
          (local.set $twice (i32.shl
            (select (i32.sub (i32.const 0) (local.get $r)) (local.get $r)
              (i32.lt_s (local.get $r) (i32.const 0))) (i32.const 1)))
          (local.set $divisor
            (select (i32.sub (i32.const 0) (local.get $b)) (local.get $b)
              (i32.lt_s (local.get $b) (i32.const 0))))
          (local.set $adjust (i32.or (i32.gt_s (local.get $twice) (local.get $divisor))
            (i32.and (i32.eq (local.get $twice) (local.get $divisor))
              (i32.and (local.get $q) (i32.const 1)))))))
      (if (local.get $adjust)
        (then
          ;; Moving Q one unit away from zero subtracts D*B from R.
          ;; This flips the sign of R and leaves its magnitude below |B|.
          (local.set $adjust (select (i32.const -1) (i32.const 1) (local.get $negative)))
          (local.set $q (i32.add (local.get $q) (local.get $adjust)))
          (local.set $r (i32.sub (local.get $r) (i32.mul (local.get $adjust) (local.get $b))))))))
  #@(local.get $q) #@(local.get $r))

(define-runtime-function $rounding-i31-pair
    (($a i32) ($b i32) ($mode i32) ($floating i32)) (:object :object)
  (:locals ($q i32) ($r i32))
  #@(call $rounding-i31 (local.get $a) (local.get $b) (local.get $mode))
  #@(local.set $r) #@(local.set $q)
  ;; The quotient fits exactly in binary64, then FLOAT rounds to binary32.
  ;; The signed remainder is strictly smaller in magnitude than its divisor.
  #@(if (result (ref eq)) (local.get $floating)
    (then (call $float (i32.const 3) (f64.convert_i32_s (local.get $q))))
    (else (call $int (local.get $q))))
  #@(ref.i31 (local.get $r)))

(defun rounding-float-integral-wat ()
  (runtime-wat-sequence
    #@(if (i32.eq (local.get $mode) (i32.const 0)) (then (local.set $value (f64.floor (local.get $value)))))
    #@(if (i32.eq (local.get $mode) (i32.const 1)) (then (local.set $value (f64.ceil (local.get $value)))))
    #@(if (i32.eq (local.get $mode) (i32.const 2)) (then (local.set $value (f64.trunc (local.get $value)))))
    #@(if (i32.eq (local.get $mode) (i32.const 3)) (then (local.set $value (f64.nearest (local.get $value)))))))

;; No callback or allocation before the grant. An unsupported operand,
;; quotient or intermediate leaves both results to the ordinary path.
;; Only an exact non-tail IEEE call may request just the primary value.
(define-runtime-function $rounding-float-pair
    (($a :nullable-object) ($b :nullable-object) ($mode i32) ($floating i32)
     ($native i32) ($primary i32)) (:nullable-object :object)
  (:locals ($kind i32) ($other i32) ($x f64) ($y f64) ($value f64) ($r f64))
  #@(block $miss
    (call $native-real-scalar (local.get $a))
    (local.set $kind) (local.set $x)
    (br_if $miss (i32.eqz (local.get $kind)))
    (call $native-real-scalar (local.get $b))
    (local.set $other) (local.set $y)
    (br_if $miss (i32.eqz (local.get $other)))
    (br_if $miss (i32.eqz (i32.and (call $finite-float-value-p (local.get $x))
      (call $finite-float-value-p (local.get $y)))))
    (if (i32.gt_u (local.get $other) (local.get $kind)) (then (local.set $kind (local.get $other))))
    (br_if $miss (i32.eq (local.get $kind) (i32.const 1)))
    (br_if $miss (f64.eq (local.get $y) (f64.const 0)))
    ;; Convert an integer partner before division. Preserve the format's
    ;; rounding at each operation, including the multiply in the remainder.
    (local.set $x (call $checked-float (local.get $kind) (local.get $x)))
    (local.set $y (call $checked-float (local.get $kind) (local.get $y)))
    (local.set $value (call $float-binary (i32.const 3) (local.get $kind) (local.get $x) (local.get $y)))
    (br_if $miss (call $float-exception (i32.const 3) (local.get $x) (local.get $y) (local.get $value)))
    ,(rounding-float-integral-wat)
    (if (i32.eqz (local.get $floating))
      (then
        ;; The finite rounded value must fit the signed conversion.
        ;; The negative endpoint fits, but positive 2^63 is a bignum.
        (br_if $miss (f64.lt (local.get $value) (f64.const -9223372036854775808)))
        (br_if $miss (f64.ge (local.get $value) (f64.const 9223372036854775808)))
        ;; Integer zero has no sign when converted back for multiplication.
        (if (f64.eq (local.get $value) (f64.const 0)) (then (local.set $value (f64.const 0))))))
    (if (i32.eqz (local.get $primary))
      (then
        ;; A nonzero integral multiplier has magnitude >= 1. Its product
        ;; cannot underflow. The subtraction is between same-format floats.
        (local.set $r (call $float-binary (i32.const 2) (local.get $kind) (local.get $value) (local.get $y)))
        (br_if $miss (i32.eqz (call $finite-float-value-p (local.get $r))))
        (local.set $r (call $float-binary (i32.const 1) (local.get $kind) (local.get $x) (local.get $r)))
        (br_if $miss (i32.eqz (call $finite-float-value-p (local.get $r))))))
    (if (local.get $native) (then ,(native-bounded-work-debit-wat '(i32.const 2))))
    (return
      (if (result (ref eq)) (local.get $floating)
        (then (call $float (local.get $kind) (local.get $value)))
        (else (call $int64 (i64.trunc_f64_s (local.get $value)))))
      (if (result (ref eq)) (local.get $primary)
        (then (ref.i31 (i32.const 0)))
        (else (call $float (local.get $kind) (local.get $r))))))
  #@(ref.null eq) #@(ref.i31 (i32.const 0)))

;; REAL has checked the public type. A header can still have incompatible
;; storage. Only integers and ratios may lack a valid scalar or float layout.
(define-runtime-function $rounding-check-real (($x :object)) ()
  (:locals ($kind i32))
  #@(call $native-real-scalar (local.get $x))
  #@(local.set $kind) #@(drop)
  #@(if (i32.eqz (local.get $kind))
    (then (drop (call $checked-numeric-layout (local.get $x) (i32.const 2))))))

(define-runtime-function $rounding-native-mode
    (($a :object) ($b :object) ($mode i32) ($floating i32) ($ieee i32)) (:object :object)
  (:locals ($short :nullable-object) ($an :object) ($bn :object) ($q :object) ($r :object)
           ($kind i32) ($sign i32) ($adjust i32) ($cmp i32) ($value f64))
  #@(if ,(wat-i31-pair-p '$a '$b)
    (then
      (if (local.tee $cmp (i31.get_s (ref.cast (ref i31) (local.get $b))))
        (then (return_call $rounding-i31-pair
          (i31.get_s (ref.cast (ref i31) (local.get $a))) (local.get $cmp)
          (local.get $mode) (local.get $floating))))))
  #@(local.set $kind (select (call $tag (local.get $a)) (call $tag (local.get $b))
    (i32.gt_u (call $tag (local.get $a)) (call $tag (local.get $b)))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
    (then
      (call $rounding-float-pair (local.get $a) (local.get $b) (local.get $mode) (local.get $floating)
        (i32.const 0) (i32.const 0))
      (local.set $r) (local.set $short)
      (if (i32.eqz (ref.is_null (local.get $short))) (then (return (ref.as_non_null (local.get $short)) (local.get $r))))))
  #@(call $rounding-check-real (local.get $a))
  #@(call $rounding-check-real (local.get $b))
  ;; There is no IEEE representation for an infinite integer quotient.
  #@(if (i32.and (call $zero (local.get $b))
        (i32.or (i32.eqz (local.get $floating)) (i32.lt_u (local.get $kind) (i32.const 3))))
    (then (call $division-error (local.get $a) (local.get $b))))
  #@(if (i32.ge_u (local.get $kind) (i32.const 3))
    (then
      ;; Contagion applies to both operands before quotient and remainder
      ;; arithmetic, including the integer-quotient operations.
      (if (i32.ne (call $tag (local.get $a)) (local.get $kind))
        (then (local.set $a (call $float (local.get $kind) (call $coerce-float-mode (local.get $a) (local.get $kind) (local.get $ieee))))))
      (if (i32.ne (call $tag (local.get $b)) (local.get $kind))
        (then (local.set $b (call $float (local.get $kind) (call $coerce-float-mode (local.get $b) (local.get $kind) (local.get $ieee))))))
      (local.set $value (struct.get $obj $f (ref.cast (ref $obj) (call $real-op-mode (i32.const 3) (local.get $a) (local.get $b) (local.get $ieee)))))
      ,(rounding-float-integral-wat)
      (local.set $q (call $float (local.get $kind) (local.get $value)))
      (if (i32.eqz (local.get $floating)) (then (local.set $q (call $rational (local.get $q)))))
      (return (local.get $q) (call $real-op-mode (i32.const 1) (local.get $a)
        (call $real-op-mode (i32.const 2) (local.get $q) (local.get $b) (local.get $ieee)) (local.get $ieee)))))
  #@(local.set $an (call $numerator (local.get $a)))
  #@(local.set $bn (call $numerator (local.get $b)))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then
      (local.set $an (call $imul (local.get $an) (call $denominator (local.get $b))))
      (local.set $bn (call $imul (local.get $bn) (call $denominator (local.get $a))))))
  #@(local.set $sign (i32.mul (call $value-n (local.get $an)) (call $value-n (local.get $bn))))
  #@(local.set $an (call $iabs (local.get $an))) #@(local.set $bn (call $iabs (local.get $bn)))
  #@(call $idiv (local.get $an) (local.get $bn)) #@(local.set $r) #@(local.set $q)
  #@(if (call $value-n (local.get $r))
    (then
      (if (i32.eq (local.get $mode) (i32.const 0)) (then (local.set $adjust (i32.lt_s (local.get $sign) (i32.const 0)))))
      (if (i32.eq (local.get $mode) (i32.const 1)) (then (local.set $adjust (i32.gt_s (local.get $sign) (i32.const 0)))))
      (if (i32.eq (local.get $mode) (i32.const 3))
        (then
          (local.set $cmp (call $cmpabs (call $imul (local.get $r) (call $int (i32.const 2))) (local.get $bn)))
          (local.set $adjust (i32.or (i32.gt_s (local.get $cmp) (i32.const 0))
            (i32.and (i32.eqz (local.get $cmp)) (i32.and (call $digit (local.get $q) (i32.const 0)) (i32.const 1)))))))
      (if (local.get $adjust) (then (local.set $q (call $iadd (local.get $q) (call $int (i32.const 1))))))))
  #@(if (i32.lt_s (local.get $sign) (i32.const 0)) (then (local.set $q (call $negative (local.get $q)))))
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then
      (if (local.get $adjust) (then (local.set $r (call $addabs (local.get $bn) (local.get $r) (i32.const 1)))))
      (if (i32.xor (i32.lt_s (call $value-n (local.get $a)) (i32.const 0)) (local.get $adjust))
        (then (local.set $r (call $negative (local.get $r))))))
    (else (local.set $r (call $real-op (i32.const 1) (local.get $a)
      (call $real-op (i32.const 2) (local.get $q) (local.get $b))))))
  #@(if (local.get $floating) (then (local.set $q (call $float (i32.const 3) (call $coerce-float-mode (local.get $q) (i32.const 3) (local.get $ieee))))))
  #@(local.get $q) #@(local.get $r))

(define-runtime-function $rounding-remainder
    (($left (ref null any)) ($right (ref null any)) ($floor i32)) (:object)
  #@(return_call $rounding-remainder-mode (local.get $left) (local.get $right) (local.get $floor) (i32.const 0)))

(define-runtime-function $rounding-remainder-mode
    (($left (ref null any)) ($right (ref null any)) ($floor i32) ($ieee i32)) (:object)
  (:locals ($a :object) ($b :object) ($remainder :object)
           ($av i32) ($bv i32) ($rem i32) ($kind-a i32) ($kind-b i32)
           ($sign-a i32) ($sign-b i32) ($negative-p i32))
  #@(if (i32.and (ref.test (ref i31) (local.get $left))
                 (ref.test (ref i31) (local.get $right)))
    (then
      (local.set $av (i31.get_s (ref.cast (ref i31) (local.get $left))))
      (local.set $bv (i31.get_s (ref.cast (ref i31) (local.get $right))))
      (if (local.get $bv)
        (then
          (local.set $rem (i32.rem_s (local.get $av) (local.get $bv)))
          (if (i32.and (local.get $floor)
                (i32.and (i32.ne (local.get $rem) (i32.const 0))
                  (i32.lt_s (i32.xor (local.get $rem) (local.get $bv)) (i32.const 0))))
            (then (local.set $rem (i32.add (local.get $rem) (local.get $bv)))))
          (return (ref.i31 (local.get $rem)))))))
  ;; This worker also receives external references from the native import.
  ;; Check each shape and real kind before inspecting its integer payload.
  (wat-fail-when #@(i32.eqz (ref.test (ref null eq) (local.get $left))) :malformed-form)
  #@(local.set $kind-a (call $real-tag (ref.cast (ref null eq) (local.get $left))))
  #@(local.set $a (ref.cast (ref eq) (local.get $left)))
  (wat-fail-when #@(i32.eqz (ref.test (ref null eq) (local.get $right))) :malformed-form)
  #@(local.set $kind-b (call $real-tag (ref.cast (ref null eq) (local.get $right))))
  #@(local.set $b (ref.cast (ref eq) (local.get $right)))
  #@(if (i32.and (i32.eq (local.get $kind-a) (i32.const 1))
                 (i32.eq (local.get $kind-b) (i32.const 1)))
    (then
      (call $validate-bit-integer-layout (local.get $a))
      (call $validate-bit-integer-layout (local.get $b))
      (local.set $sign-b (call $value-n (local.get $b)))
      (if (i32.eqz (local.get $sign-b))
        (then (call $division-error (local.get $a) (local.get $b)) (unreachable)))
      (local.set $remainder (call $irem-magnitude (local.get $a) (local.get $b)))
      (if (i32.eqz (call $value-n (local.get $remainder)))
        (then (return (local.get $remainder))))
      (local.set $sign-a (call $value-n (local.get $a)))
      (local.set $negative-p (i32.lt_s (local.get $sign-a) (i32.const 0)))
      ;; A nonzero floor remainder has the sign of the divisor.
      (if (local.get $floor)
        (then
          (if (i32.ne (local.get $sign-a) (local.get $sign-b))
            (then (local.set $remainder (call $addabs (local.get $b) (local.get $remainder) (i32.const 1)))))
          (local.set $negative-p (i32.lt_s (local.get $sign-b) (i32.const 0)))))
      (if (local.get $negative-p)
        (then (return_call $negative (local.get $remainder))))
      (return (local.get $remainder))))
  #@(call $rounding-native-mode (local.get $a) (local.get $b)
    (select (i32.const 0) (i32.const 2) (local.get $floor)) (i32.const 0) (local.get $ieee))
  #@(local.set $remainder) #@(drop)
  #@(local.get $remainder))

(define-runtime-function $rounding-apply (($id i32) ($args :nullable-object) ($ieee i32)) (:nullable-object)
  (:locals ($a :object) ($b :object) ($q :object) ($r :object) ($mode i32) ($floating i32) ($floor i32))
  #@(local.set $floor (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'mod))))
  #@(if (i32.or (local.get $floor) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'rem))))
    (then ,(wat-arity 2)
      (local.set $r (call $rounding-remainder-mode (call $car (local.get $args))
        (call $car (call $cdr (local.get $args))) (local.get $floor) (local.get $ieee)))
      (call $clear-values)
      (return (local.get $r))))
  (wat-arity 1 2)
  #@(local.set $a (call $real (call $car (local.get $args))))
  #@(local.set $args (call $cdr (local.get $args)))
  #@(local.set $b (if (result (ref eq)) (ref.is_null (local.get $args))
    (then (call $int (i32.const 1))) (else (call $real (call $car (local.get $args))))))
  (wat-symbol-case #@(local.get $id)
    ((ceiling fceiling) #@(local.set $mode (i32.const 1)))
    ((truncate ftruncate) #@(local.set $mode (i32.const 2)))
    ((round fround) #@(local.set $mode (i32.const 3))))
  #@(local.set $floating (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'ffloor))) (i32.const 3)))
  #@(call $rounding-native-mode (local.get $a) (local.get $b) (local.get $mode) (local.get $floating) (local.get $ieee))
  #@(local.set $r) #@(local.set $q)
  #@(call $two-values (local.get $q) (local.get $r)))

;; Continued fractions select a simple rational inside an exact rounding
;; interval. A null upper endpoint denotes positive infinity after inversion.
(defun $rational-in-interval-cl ()
  (runtime-function-definition '$rational-in-interval-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$rational-in-interval-cl 'miricl-runtime:rational-in-interval-value))))

(define-runtime-function $check-rational-interval
    (($a :nullable-object) ($b :nullable-object) ($inclusive i32)) ()
  ;; Numeric kind and interval validation precede the SAFETY 0 CL worker.
  #@(if (i32.gt_u (i32.sub (call $tag (local.get $a)) (i32.const 1)) (i32.const 1))
    (then (call $list-type-error (local.get $a) (i32.const ,(runtime-symbol-id 'rational)))))
  #@(if (i32.lt_s (call $compare (local.get $a) (call $int (i32.const 0))) (i32.const 0))
    (then (call $type-fail (local.get $a)
      (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'rational)))
        (call $cons (call $int (i32.const 0)) (ref.null eq)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (i32.eqz (ref.is_null (local.get $b)))
    (then
      (if (i32.gt_u (i32.sub (call $tag (local.get $b)) (i32.const 1)) (i32.const 1))
        (then (call $list-type-error (local.get $b) (i32.const ,(runtime-symbol-id 'rational)))))
      (if (if (result i32) (local.get $inclusive)
            (then (i32.lt_s (call $compare (local.get $b) (local.get $a)) (i32.const 0)))
            (else (i32.le_s (call $compare (local.get $b) (local.get $a)) (i32.const 0))))
        (then (call $type-fail (local.get $b)
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'rational)))
            (call $cons (if (result (ref null eq)) (local.get $inclusive)
              (then (local.get $a)) (else (call $cons (local.get $a) (ref.null eq)))) (ref.null eq)))
          (i32.const ,(runtime-error-code :expected-designator))))))))

(define-runtime-function $rational-in-interval
    (($a :nullable-object) ($b :nullable-object) ($inclusive i32)) (:object)
  (:locals ($values :nullable-object) ($count i32) ($result :nullable-object))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (call $check-rational-interval (local.get $a) (local.get $b) (local.get $inclusive))
    (local.set $result (call $rational-in-interval-cl (local.get $a) (local.get $b)
      (call $bool (local.get $inclusive))))
    (global.set $extra-values (local.get $values))
    (global.set $value-count (local.get $count))
    (return (ref.as_non_null (local.get $result)))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(throw $transfer))

(define-runtime-function $rationalize-native (($x :object)) (:object)
  (:locals ($value :object) ($unit :object) ($lower :object) ($upper :object)
           ($mantissa i64) ($exponent i32) ($precision i32) ($minimum i32) ($lower-divisor i32) ($negative i32))
  #@(if (i32.le_u (call $tag (local.get $x)) (i32.const 2)) (then (return (local.get $x))))
  ;; Integral floats already have denominator one. This path also handles
  ;; signed zero, and keeps integer round-trip loops as cheap as RATIONAL.
  #@(if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.trunc (struct.get $obj $f (ref.cast (ref $obj) (local.get $x)))))
    (then (return (call $rational (local.get $x)))))
  #@(local.set $negative (f64.lt (struct.get $obj $f (ref.cast (ref $obj) (local.get $x))) (f64.const 0)))
  #@(local.set $value (call $rational (local.get $x)))
  #@(if (local.get $negative)
    (then (local.set $value (call $real-op (i32.const 1) (call $int (i32.const 0)) (local.get $value)))))
  #@(call $float-parts (local.get $x)) #@(local.set $exponent) #@(local.set $mantissa)
  #@(local.set $precision (select (i32.const 24) (i32.const 53) (i32.eq (call $tag (local.get $x)) (i32.const 3))))
  #@(local.set $minimum (select (i32.const -149) (i32.const -1074) (i32.eq (call $tag (local.get $x)) (i32.const 3))))
  #@(local.set $unit (if (result (ref eq)) (i32.ge_s (local.get $exponent) (i32.const 0))
    (then (call $pow2 (local.get $exponent)))
    (else (call $ratio (call $int (i32.const 1)) (call $pow2 (i32.sub (i32.const 0) (local.get $exponent)))))))
  ;; Immediately below a normal power of two, the spacing is half as large.
  ;; At the normal/subnormal boundary both adjacent spacings are equal.
  #@(local.set $lower-divisor (select (i32.const 4) (i32.const 2)
    (i32.and (i32.gt_s (local.get $exponent) (local.get $minimum))
      (i64.eq (local.get $mantissa) (i64.shl (i64.const 1)
        (i64.extend_i32_u (i32.sub (local.get $precision) (i32.const 1))))))))
  #@(local.set $lower (call $real-op (i32.const 1) (local.get $value)
    (call $real-op (i32.const 3) (local.get $unit) (call $int (local.get $lower-divisor)))))
  #@(local.set $upper (call $real-op (i32.const 0) (local.get $value)
    (call $real-op (i32.const 3) (local.get $unit) (call $int (i32.const 2)))))
  #@(local.set $value (call $rational-in-interval (local.get $lower) (local.get $upper)
    (i64.eqz (i64.and (local.get $mantissa) (i64.const 1)))))
  #@(if (result (ref eq)) (local.get $negative)
    (then (call $real-op (i32.const 1) (call $int (i32.const 0)) (local.get $value)))
    (else (local.get $value))))

(define-runtime-section rounding-runtime-wat ()
  ($rounding-i31) ($rounding-i31-pair) ($rounding-float-pair) ($rounding-check-real)
  ($rounding-native) ($rounding-native-mode) ($rounding-remainder) ($rounding-remainder-mode) ($rounding-apply)
  ($rational-in-interval-cl) ($check-rational-interval) ($rational-in-interval) ($rationalize-native))
