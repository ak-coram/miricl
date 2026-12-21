;;;; Native bounded reduction, retaining callback order and argument identity.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun $reduce-sequence-cl ()
  (runtime-function-definition '$reduce-sequence-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$reduce-sequence-cl 'miricl-runtime:reduce-sequence-value))))

;; Generate only unary, callback-free target operations with known
;; result and effect contracts. The integer domain and the operation
;; itself justify the transform, including exclusion of signaling cases.
(defun reduce-integer-key-wat (names gain delta &optional (max-unsigned-width -1))
  (let ((eligible
          (loop for name in names
                for arity = (miricl-compiler::standard-function-property name :arity)
                when (and (member name *runtime-functions*)
                          (member (miricl-compiler::standard-function-property name :kind)
                                  '(:function :accessor))
                          (consp arity) (<= (car arity) 1) (or (null (cdr arity)) (>= (cdr arity) 1))
                          (member (miricl-compiler::standard-function-result-count name 1) '(1 2))
                          (loop for property in '(:reads :writes :callbacks)
                                always (multiple-value-bind (value known)
                                           (miricl-compiler::standard-function-property name property)
                                         (and known (not value)))))
                  collect name)))
    (if eligible
        (wat-symbol-branch '(local.get $id) eligible
          (wat-fragment #@(return (i32.const ,gain) (i32.const ,delta)
            (i32.const ,max-unsigned-width))))
        (wat-fragment ""))))

;; Only the primary result of a unary key is consumed. In particular
;; FLOOR and its relatives return a quotient and remainder. The first
;; value with no explicit divisor is the original integer. The third
;; result is zero for a miss, -1 for any admitted integer, or a
;; positive upper bound on the width of an unsigned element.
(define-runtime-function $reduce-integer-key (($key :nullable-object)) (i32 i32 i32)
  (:locals ($id i32))
  #@(block $miss
    (local.set $id (i32.sub (call $native-function-header-code (local.get $key)) (i32.const 1)))
    (br_if $miss (i32.ge_u (local.get $id)
      (i32.shr_u (array.len (global.get $canonical-builtin-functions)) (i32.const 1))))
    (br_if $miss (i32.eqz (ref.eq (local.get $key) (array.get $objects
      (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    ,(reduce-integer-key-wat '(1+) 1 1)
    ,(reduce-integer-key-wat '(1-) 1 -1)
    ,(reduce-integer-key-wat '(-) -1 0)
    ,(reduce-integer-key-wat '(lognot) -1 -1)
    ,(reduce-integer-key-wat '(imagpart) 0 0)
    ,(reduce-integer-key-wat '(denominator) 0 1)
    ,(reduce-integer-key-wat '(abs gcd lcm) 1 0 32)
    ,(reduce-integer-key-wat '(signum isqrt logcount integer-length) 1 0 1)
    ,(reduce-integer-key-wat '(identity values + * min max logand logior logxor logeqv
                               realpart conjugate complex numerator rational rationalize
                               floor ceiling truncate round) 1 0))
  #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

;; Sum unsigned lanes of one masked block. The two sub-byte folds fit
;; without carry in four and eight bits respectively. Pairwise widening
;; then leaves at most four 32-bit lanes. Widen again before adding them.
(define-runtime-function $packed-block-sum (($value v128) ($scale i32)) (i64)
  #@(if (i32.eqz (local.get $scale))
    (then (return (i64.add (i64.popcnt (i64x2.extract_lane 0 (local.get $value)))
                           (i64.popcnt (i64x2.extract_lane 1 (local.get $value)))))))
  (runtime-wat-forms
    (loop for bits in '(2 4) for scale from 1
          for mask = (if (= bits 2) #x33 #x0f) collect
      `(if (i32.le_u (local.get $scale) (i32.const ,scale))
         (then (local.set $value (i8x16.add
           (v128.and (local.get $value) (i8x16.splat (i32.const ,mask)))
           (v128.and (i8x16.shr_u (local.get $value) (i32.const ,bits))
                     (i8x16.splat (i32.const ,mask)))))))))
  #@(if (i32.le_u (local.get $scale) (i32.const 3))
    (then (local.set $value (i16x8.extadd_pairwise_i8x16_u (local.get $value)))))
  #@(if (i32.le_u (local.get $scale) (i32.const 4))
    (then (local.set $value (i32x4.extadd_pairwise_i16x8_u (local.get $value)))))
  #@(local.set $value (i64x2.add (i64x2.extend_low_i32x4_u (local.get $value))
                                (i64x2.extend_high_i32x4_u (local.get $value))))
  #@(i64.add (i64x2.extract_lane 0 (local.get $value)) (i64x2.extract_lane 1 (local.get $value))))

;; The caller owns a checked, nonempty region through 32-bit slots.
;; Ignore padding within each lane. Flipping the logical sign bit adds
;; 2^(width-1) to each signed value, including negative values. Mask off
;; any inactive lanes after the flip, and remove this bias once.
(define-runtime-function $packed-integer-sum
    (($blocks (ref $array-blocks)) ($first i32) ($count i32) ($kind i32) ($scale i32)
     ($alternate i32)) (i64)
  (:locals ($width i32) ($shift i32) ($lanes i32) ($chunk i32) ($logical v128)
           ($sign v128) ($value v128) ($bias i64) ($sum i64) ($mask i64))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
  #@(local.set $lanes (i32.shl (i32.const 1) (local.get $shift)))
  #@(local.set $logical (call $packed-logical-lanes (local.get $kind) (local.get $scale)))
  #@(if (i32.lt_s (local.get $width) (i32.const 0))
    (then
      (local.set $bias (i64.shl (i64.const 1) (i64.extend_i32_u (i32.sub (i32.const -1) (local.get $width)))))
      (local.set $sign (call $packed-splat (local.get $scale) (i64x2.splat (local.get $bias))))))
  ;; For alternating sums complement the logical bits in every second
  ;; lane. A positive lane now supplies x+bias, a negative one supplies
  ;; mask-x-bias. Subtract the masks and any unpaired bias just once.
  #@(if (local.get $alternate)
    (then
      (local.set $mask (call $packed-low-word-mask
        (select (i32.sub (i32.const 0) (local.get $width)) (local.get $width)
          (i32.lt_s (local.get $width) (i32.const 0)))))
      (local.set $value (call $packed-splat (i32.add (local.get $scale) (i32.const 1))
        (i64x2.splat (local.get $mask))))
      (if (i32.eqz (i32.and (local.get $first) (i32.const 1)))
        (then (local.set $value (v128.xor (local.get $value) (local.get $logical)))))
      (local.set $sign (v128.xor (local.get $sign) (local.get $value)))
      (local.set $sum (i64.sub (i64.sub (i64.const 0) (i64.mul (local.get $mask)
        (i64.extend_i32_u (i32.shr_u (local.get $count) (i32.const 1)))))
        (select (local.get $bias) (i64.const 0) (i32.and (local.get $count) (i32.const 1))))))
    (else
      (local.set $sum (i64.sub (i64.const 0) (i64.mul (local.get $bias) (i64.extend_i32_u (local.get $count)))))))
  #@(loop $next
    (local.set $chunk (i32.sub (local.get $lanes)
      (i32.and (local.get $first) (i32.sub (local.get $lanes) (i32.const 1)))))
    (local.set $chunk ,(wat-unsigned-min '(local.get $chunk) '(local.get $count)))
    (local.set $value (v128.xor (local.get $sign) (v128.and (local.get $logical)
      (array.get $array-blocks (local.get $blocks) (i32.shr_u (local.get $first) (local.get $shift))))))
    (if (i32.ne (local.get $chunk) (local.get $lanes))
      (then (local.set $value (v128.and (local.get $value)
        (call $packed-fringe-mask (local.get $first) (local.get $chunk) (local.get $shift))))))
    (local.set $sum (i64.add (local.get $sum) (call $packed-block-sum (local.get $value) (local.get $scale))))
    (local.set $first (i32.add (local.get $first) (local.get $chunk)))
    (local.set $count (i32.sub (local.get $count) (local.get $chunk)))
    (br_if $next (local.get $count)))
  #@(local.get $sum))

;; The ordinary vector walk and checked cursor walks use the same exact
;; recurrence. Emit the domain test only for callers with a key bound.
(define-runtime-section integer-prefix-item-wat (bounded)
  #@(br_if $finish (i32.eqz (ref.test (ref i31) (local.get $value))))
  #@(local.set $n (i31.get_s (ref.cast (ref i31) (local.get $value))))
  (if bounded #@(br_if $finish (i32.gt_u (local.get $n) (local.get $maximum))) "")
  #@(local.set $sum (i64.add (select (i64.sub (i64.const 0) (local.get $sum)) (local.get $sum)
    (local.get $alternate)) (i64.extend_i32_s (local.get $n))))
  #@(local.set $done (i32.add (local.get $done) (i32.const 1))))

;; Keep the general vector loop independent of list traversal. This loop
;; also implements the compiler's contiguous reference array reduction.
(define-runtime-function $vector-integer-prefix
    (($data (ref $vector)) ($start i32) ($count i32) ($reverse i32) ($alternate i32)) (i64 i32)
  (:locals ($value :nullable-object) ($n i32) ($step i32) ($done i32) ($sum i64))
  #@(local.set $step (select (i32.const -1) (i32.const 1) (local.get $reverse)))
  #@(if (local.get $reverse)
    (then (local.set $start (i32.sub (i32.add (local.get $start) (local.get $count)) (i32.const 1)))))
  #@(block $finish (loop $next
    (local.set $value (array.get $vector (local.get $data) (local.get $start)))
    ,(integer-prefix-item-wat nil)
    (local.set $start (i32.add (local.get $start) (local.get $step)))
    (br_if $next (i32.ne (local.get $done) (local.get $count)))))
  #@(local.get $sum) #@(local.get $done))

;; DATA is a forward cursor, a private buffer of reverse cursors, or a
;; general vector with a restricted key. Commit the next cursor only
;; after the representation and key domain both match.
(define-runtime-function $checked-integer-prefix
    (($data :nullable-object) ($start i32) ($count i32) ($reverse i32) ($alternate i32)
     ($list i32) ($maximum i32)) (i64 i32 :nullable-object)
  (:locals ($value :nullable-object) ($cell (ref $cons)) ($n i32)
           ($vector (ref $vector)) ($step i32) ($done i32) ($sum i64))
  #@(block $finish
    (if (i32.and (local.get $list) (i32.eqz (local.get $reverse)))
      (then (loop $next
        (br_if $finish (i32.eqz (ref.test (ref $cons) (local.get $data))))
        (local.set $cell (ref.cast (ref $cons) (local.get $data)))
        (local.set $value (struct.get $cons $car (local.get $cell)))
        ,(integer-prefix-item-wat t)
        (local.set $data (struct.get $cons $cdr (local.get $cell)))
        (br_if $next (i32.ne (local.get $done) (local.get $count)))))
      (else
        (local.set $vector (ref.cast (ref $vector) (local.get $data)))
        (local.set $step (select (i32.const -1) (i32.const 1) (local.get $reverse)))
        (if (local.get $reverse)
          (then (local.set $start (i32.sub (i32.add (local.get $start) (local.get $count)) (i32.const 1)))))
        (loop $next
          (local.set $value (array.get $vector (local.get $vector) (local.get $start)))
          (if (local.get $list)
            (then
              (br_if $finish (i32.eqz (ref.test (ref $cons) (local.get $value))))
              (local.set $value (struct.get $cons $car (ref.cast (ref $cons) (local.get $value))))))
          ,(integer-prefix-item-wat t)
          (local.set $start (i32.add (local.get $start) (local.get $step)))
          (br_if $next (i32.ne (local.get $done) (local.get $count)))))))
  #@(local.get $sum) #@(local.get $done) #@(local.get $data))

;; Maintain logical progress in reduction order. Only storage reached
;; after this grant can be consumed before it is charged. Arrays have
;; fewer than 2^29 elements of at most 32 bits and bounded lists have
;; fewer than 2^31 immediate integers. Each partial sum fits in i64.
;; Keep the seed separate.
(define-runtime-function $reduce-sum-strips
    (($sequence :nullable-object) ($first i32) ($stop i32) ($reverse i32)
     ($alternate i32) ($peel i32) ($max-unsigned-width i32) ($list i32)) (i64 i32 :nullable-object)
  (:locals ($data :nullable-object) ($kind i32) ($start i32) ($scale i32) ($maximum i32)
           ($strip i32) ($done i32) ($sum i64) ($partial i64) ($consumed i32))
  ;; For an unsigned-only key also exclude negative immediate values
  ;; when its allowed width is 32. An unrestricted key accepts all i31s.
  #@(local.set $maximum (if (result i32) (i32.gt_s (local.get $max-unsigned-width) (i32.const 0))
    (then (i32.and (i32.const 2147483647)
      (i32.shr_u (i32.const -1) (i32.sub (i32.const 32) (local.get $max-unsigned-width)))))
    (else (i32.const -1))))
  ;; A complete, unobservable integer fold can run in physical list order.
  ;; Reversing the alternating recurrence flips its sign for even lengths.
  ;; A miss commits nothing. Visit the live cells right to left in that case.
  #@(if (i32.and (local.get $list) (local.get $reverse))
    (then
      (if (i32.eq (local.get $stop) (call $sequence-strip-limit (local.get $stop) (i32.const 1)))
        (then
          (call $checked-integer-prefix (local.get $sequence) (i32.const 0) (local.get $stop)
            (i32.const 0) (local.get $alternate) (i32.const 1) (local.get $maximum))
          (drop) (local.set $consumed) (local.set $partial)
          (if (i32.eq (local.get $consumed) (local.get $stop))
            (then
              (call $sequence-strip-complete (local.get $consumed) (i32.const 1))
              (return (select (i64.sub (i64.const 0) (local.get $partial)) (local.get $partial)
                (i32.and (local.get $alternate) (i32.eqz (i32.and (local.get $stop) (i32.const 1)))))
                (local.get $stop) (local.get $sequence))))))
      (local.set $sequence (call $sequence-list-buffer (local.get $sequence) (local.get $stop)))))
  #@(block $finish (loop $next
    ;; In an unseeded forward difference the first value has the
    ;; opposite sign. Give that value its own one-element grant.
    (local.set $strip (call $sequence-strip-limit
      (select (i32.const 1) (i32.sub (local.get $stop) (local.get $first)) (local.get $peel)) (i32.const 1)))
    (br_if $finish (i32.eqz (local.get $strip)))
    (local.set $start (select (i32.sub (local.get $stop) (local.get $strip))
                             (local.get $first) (local.get $reverse)))
    (if (local.get $list)
      (then (local.set $data (local.get $sequence)))
      (else
        (call $array-region (local.get $sequence) (local.get $start) (local.get $strip) (i32.const 1))
        (local.set $kind) (local.set $start) (local.set $data)
        (br_if $finish (ref.is_null (local.get $data)))))
    (if (i32.eqz (local.get $kind))
      (then
        (if (result i64 i32) (i32.or (local.get $list) (i32.gt_s (local.get $max-unsigned-width) (i32.const 0)))
          (then
            (call $checked-integer-prefix (local.get $data) (local.get $start) (local.get $strip)
              (local.get $reverse) (local.get $alternate) (local.get $list) (local.get $maximum))
            (local.set $data)
            (if (local.get $list) (then (local.set $sequence (local.get $data)))))
          (else
            (call $vector-integer-prefix (ref.cast (ref $vector) (local.get $data))
              (local.get $start) (local.get $strip) (local.get $reverse) (local.get $alternate))))
        (local.set $consumed) (local.set $partial))
      (else
        ;; Recheck the logical width on each grant. An unsigned comparison
        ;; also rejects every signed kind, including the signed one-bit type.
        (if (i32.gt_s (local.get $max-unsigned-width) (i32.const 0))
          (then (br_if $finish (i32.gt_u (array.get $digits (global.get $array-widths)
            (local.get $kind)) (local.get $max-unsigned-width)))))
        (br_if $finish (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))
        (local.set $scale (call $array-kind-scale (local.get $kind)))
        (br_if $finish (i32.gt_u (local.get $scale) (i32.const 5)))
        (local.set $partial (call $packed-integer-sum (ref.cast (ref $array-blocks) (local.get $data))
          (local.get $start) (local.get $strip) (local.get $kind) (local.get $scale) (local.get $alternate)))
        (local.set $consumed (local.get $strip))))
    ;; A new reverse prefix combines with the prior suffix with a
    ;; sign determined by the number of newly consumed elements.
    (local.set $sum (i64.add (local.get $partial)
      (select (i64.sub (i64.const 0) (local.get $sum)) (local.get $sum)
        (i32.and (local.get $alternate) (local.get $consumed)))))
    (if (local.get $peel) (then
      (local.set $sum (i64.sub (i64.const 0) (local.get $sum)))
      (local.set $peel (i32.const 0))))
    (local.set $done (i32.add (local.get $done) (local.get $consumed)))
    (call $sequence-strip-complete (local.get $consumed) (i32.const 1))
    (br_if $finish (i32.ne (local.get $consumed) (local.get $strip)))
    (if (local.get $reverse)
      (then (local.set $stop (i32.sub (local.get $stop) (local.get $strip))))
      (else (local.set $first (i32.add (local.get $first) (local.get $strip)))))
    (br_if $next (i32.ne (local.get $first) (local.get $stop)))))
  #@(local.get $sum) #@(local.get $done) #@(local.get $sequence))

(define-runtime-function $reduce-apply (($args :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object) ($sequence :nullable-object) ($key :nullable-object)
           ($start :nullable-object) ($end :nullable-object) ($initial :nullable-object)
           ($scan :nullable-object) ($keyword :nullable-object) ($value :nullable-object)
           ($result :nullable-object) ($sum i64) ($done i32) ($delta i32)
           ($minus i32) ($alternate i32) ($peel i32) ($gain i32) ($max-unsigned-width i32)
           ($seen i32) ($id i32) ($unknown i32) ($offender :nullable-object) ($allow i32) ($reverse i32)
           ($length i32) ($first i32) ($stop i32) ($list i32))
  (wat-arity 2 2147483647)
  #@(local.set $function (call $car (local.get $args)))
  #@(local.set $sequence (call $car (call $cdr (local.get $args))))
  #@(local.set $scan (call $cdr (call $cdr (local.get $args))))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $scan)))
    (local.set $keyword (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    ,(wat-fail-when #@(ref.is_null (local.get $scan)) :wrong-arity :odd-keywords #@(local.get $keyword))
    (local.set $value (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    (local.set $id (call $id (local.get $keyword)))
    ,(runtime-wat-forms
      (loop for (keyword variable) in '((:key $key) (:start $start) (:end $end)
                                       (:initial-value $initial) (:from-end $reverse) (:allow-other-keys $allow))
        for bit = 1 then (* bit 2) collect
        `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id keyword)))
          (then
            (if (i32.eqz (i32.and (local.get $seen) (i32.const ,bit)))
              (then (local.set ,variable
                ,(if (member variable '($reverse $allow))
                     '(i32.eqz (ref.is_null (local.get $value))) '(local.get $value)))
                (local.set $seen (i32.or (local.get $seen) (i32.const ,bit)))))
            (br $keys)))))
    (local.set $offender (local.get $keyword)) (local.set $unknown (i32.const 1)) (br $keys)))
  #@(if (i32.and (local.get $unknown) (i32.eqz (local.get $allow)))
    (then (call $unknown-keyword (local.get $offender))))
  #@(local.set $length (call $proper-sequence-length (local.get $sequence)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end))
    (then (local.get $length)) (else (call $bounded-index (local.get $end) (local.get $length)))))
  #@(local.set $first (if (result i32) (i32.and (local.get $seen) (i32.const 2))
    (then (call $bounded-index (local.get $start) (local.get $stop))) (else (i32.const 0))))
  #@(local.set $function (call $callable (local.get $function)))
  #@(if (i32.eqz (ref.is_null (local.get $key))) (then (local.set $key (call $callable (local.get $key)))))
  ;; Normalize a nonempty list slice once for both the arithmetic prefix
  ;; and ordinary callbacks. Never replay a visited link after service.
  #@(local.set $list (ref.test (ref $cons) (local.get $sequence)))
  #@(if (i32.and (local.get $list) (i32.lt_u (local.get $first) (local.get $stop)))
    (then
      (if (local.get $first)
        (then
          (call $list-advance (local.get $sequence) (local.get $first) (i32.const 0))
          (drop) (local.set $sequence)
          (if (i32.eqz (call $checked-consp (local.get $sequence)))
            (then (call $list-type-error (local.get $sequence) (i32.const ,(runtime-symbol-id 'cons)))))
          (local.set $stop (i32.sub (local.get $stop) (local.get $first)))
          (local.set $first (i32.const 0))))))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eq (local.get $first) (local.get $stop)))
    (local.set $minus (ref.eq (local.get $function)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.const ,(* 2 (runtime-symbol-id '-))))))
    (br_if $ordinary (i32.eqz (i32.or (local.get $minus) (ref.eq (local.get $function)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.const ,(* 2 (runtime-symbol-id '+))))))))
    (local.set $gain (i32.const 1))
    (local.set $max-unsigned-width (i32.const -1))
    (if (i32.eqz (ref.is_null (local.get $key)))
      (then
        (call $reduce-integer-key (local.get $key))
        (local.set $max-unsigned-width) (local.set $delta) (local.set $gain)
        (br_if $ordinary (i32.eqz (local.get $max-unsigned-width)))))
    (if (i32.and (local.get $seen) (i32.const 8))
      (then (br_if $ordinary (i32.ne (call $tag (local.get $initial)) (i32.const 1)))))
    (local.set $alternate (i32.and (local.get $minus) (local.get $reverse)))
    (local.set $peel (i32.and (local.get $minus)
      (i32.eqz (i32.or (local.get $reverse) (i32.and (local.get $seen) (i32.const 8))))))
    (call $reduce-sum-strips (local.get $sequence) (local.get $first) (local.get $stop)
      (local.get $reverse) (local.get $alternate) (local.get $peel) (local.get $max-unsigned-width) (local.get $list))
    (local.set $sequence) (local.set $done) (local.set $sum)
    (br_if $ordinary (i32.eqz (local.get $done)))
    ;; Key increments cancel in alternating pairs. A peeled first
    ;; value contributes once with the opposite sign.
    (local.set $sum (i64.add (i64.mul (local.get $sum) (i64.extend_i32_s (local.get $gain)))
      (i64.extend_i32_s (i32.mul (local.get $delta)
        (select (i32.and (local.get $done) (i32.const 1))
          (i32.sub (local.get $done) (i32.shl (local.get $peel) (i32.const 1)))
          (local.get $alternate))))))
    (local.set $result (call $int64
      (select (i64.sub (i64.const 0) (local.get $sum)) (local.get $sum)
        (i32.and (local.get $minus) (i32.eqz (local.get $reverse))))))
    ;; Include the seed only once. A reverse subtraction changes
    ;; its sign with every processed element.
    (if (i32.and (local.get $seen) (i32.const 8))
      (then
        (local.set $initial (call $require-bit-integer (local.get $initial)))
        (local.set $result (if (result (ref eq)) (i32.and (local.get $alternate) (local.get $done))
          (then (call $isub (ref.as_non_null (local.get $result)) (ref.as_non_null (local.get $initial))))
          (else (call $iadd (ref.as_non_null (local.get $initial)) (ref.as_non_null (local.get $result))))))))
    (if (i32.eq (local.get $done) (i32.sub (local.get $stop) (local.get $first)))
      (then (call $clear-values) (return (local.get $result))))
    ;; After a change of state continue at the first unconsumed element.
    (local.set $initial (local.get $result))
    (local.set $seen (i32.or (local.get $seen) (i32.const 8)))
    (if (i32.or (local.get $reverse) (local.get $list))
      (then (local.set $stop (i32.sub (local.get $stop) (local.get $done))))
      (else (local.set $first (i32.add (local.get $first) (local.get $done))))))
  ;; An arithmetic miss after buffering already carries the cursor vector.
  #@(if (i32.and (local.get $reverse) (i32.and (ref.test (ref $cons) (local.get $sequence))
          (i32.ne (local.get $first) (local.get $stop))))
    (then (local.set $sequence (call $sequence-list-buffer (local.get $sequence) (local.get $stop)))))
  #@(local.set $result (call $reduce-sequence-cl (local.get $function) (local.get $sequence) (local.get $key)
    (array.new_fixed $vector 5 (call $int (local.get $first)) (call $int (local.get $stop))
      (local.get $initial)
      (call $int (i32.or (i32.shl (local.get $list) (i32.const 2))
        (i32.or (local.get $reverse)
          (i32.shr_u (i32.and (local.get $seen) (i32.const 8)) (i32.const 2))))) (ref.null eq))))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-section sequence-reduce-runtime-wat ()
  ($reduce-sequence-cl) ($reduce-integer-key) ($packed-block-sum) ($packed-integer-sum)
  ($vector-integer-prefix) ($checked-integer-prefix) ($reduce-sum-strips) ($reduce-apply))
