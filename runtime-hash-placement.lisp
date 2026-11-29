;;;; Candidate placement hashes for strong tables.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defconstant +placement-hash-budget+ 48)
(defconstant +placement-hash-offset+ -2128831035)

(define-runtime-function $placement-fold-multiply (($word i32)) (i32)
  (:locals ($product i64))
  ;; Wasm can compute both halves of an unsigned 32-by-32 product with
  ;; one multiply. The two constants salt this single-word variant.
  #@(local.set $product (i64.mul (i64.extend_i32_u (i32.xor (local.get $word) (i32.const 0xa0761d65)))
                                 (i64.const 0xe7037ed1)))
  #@(i32.xor (i32.wrap_i64 (local.get $product))
              (i32.wrap_i64 (i64.shr_u (local.get $product) (i64.const 32)))))

(define-runtime-function $placement-identity-word (($key :nullable-object)) (i32)
  #@(if (ref.is_null (local.get $key)) (then (return (i32.const 0))))
  #@(if (ref.test (ref i31) (local.get $key))
    (then (return (i31.get_s (ref.cast (ref i31) (local.get $key))))))
  ;; The header's serial belongs to the object for its entire lifetime.
  ;; The tag bits are identical for successive allocations of the same type.
  #@(i32.shr_u (struct.get $obj $tag (ref.cast (ref $obj) (local.get $key))) (i32.const 6)))

(define-runtime-function $placement-scalar-integer-word (($key :nullable-object)) (i32)
  (:locals ($value i64) ($low i32))
  #@(local.set $value (call $scalar-integer-value (local.get $key)))
  #@(local.set $low (i32.wrap_i64 (local.get $value)))
  #@(if (i64.eq (local.get $value) (i64.extend_i32_s (local.get $low)))
    (then (return (local.get $low))))
  #@(i32.add (local.get $low) (i32.mul
    (i32.wrap_i64 (i64.shr_u (local.get $value) (i64.const 32))) (i32.const 0x9e3779b9))))

(define-runtime-function $placement-character-word (($code i32) ($fold i32)) (i32)
  #@(if (local.get $fold) (then (local.set $code (call $string-upcase-code (local.get $code)))))
  #@(i32.xor (local.get $code) (i32.const 0x43480000)))

(define-runtime-function $placement-check-key (($key :nullable-object)) ()
  (wat-fail-when #@(i32.eqz (i32.or
    (ref.test (ref null i31) (local.get $key)) (ref.test (ref $obj) (local.get $key)))) :malformed-form))

(define-runtime-function $placement-atom-word (($key :nullable-object) ($tag i32) ($fold i32)) (i32)
  (:locals ($length i32) ($index i32) ($hash i32) ($bits i64))
  #@(if (i32.eq (local.get $tag) (i32.const 16))
    (then (return (call $placement-character-word (call $value-n (local.get $key)) (local.get $fold)))))
  #@(if (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 4))
    (then
      ;; EQUALP admits real/complex and exact/inexact numeric equivalence.
      ;; BITS-FLOAT also exposes NaNs, which the current numeric comparison
      ;; can treat as equal to finite floats and small integers.
      (if (local.get $fold) (then (return (i32.const 0x4e554d42))))
      (if (i32.eq (local.get $tag) (i32.const 1))
        (then
          (if (call $scalar-integer-p (local.get $key))
            (then (return (call $placement-scalar-integer-word (local.get $key)))))
          ,(wat-fail-when #@(ref.is_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $key))))
            :malformed-form)
          (local.set $length (call $integer-length (ref.as_non_null (local.get $key))))
          ,(wat-fail-when #@(i32.eqz (local.get $length)) :malformed-form)
          (local.set $hash (call $hash-mix (local.get $length) (call $value-n (local.get $key))))
          (block $done (loop $digit
            (br_if $done (i32.ge_u (local.get $index) (local.get $length)))
            (br_if $done (i32.eq (local.get $index) (i32.const 4)))
            (local.set $hash (call $hash-mix (local.get $hash)
              (call $digit (ref.as_non_null (local.get $key)) (local.get $index))))
            (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $digit)))
          (return (call $hash-mix (local.get $hash)
            (call $digit (ref.as_non_null (local.get $key)) (i32.sub (local.get $length) (i32.const 1)))))))
      (if (i32.or (i32.eq (local.get $tag) (i32.const 2)) (i32.eq (local.get $tag) (i32.const 5)))
        (then
          ;; Ratios are reduced and complex components are real.
          (return (call $hash-mix (call $hash-mix (local.get $tag)
            (call $placement-number-part-word (struct.get $obj $a (ref.cast (ref $obj) (local.get $key)))
              (local.get $tag)))
            (call $placement-number-part-word (struct.get $obj $b (ref.cast (ref $obj) (local.get $key)))
              (local.get $tag))))))
      (local.set $bits (i64.reinterpret_f64 (struct.get $obj $f (ref.cast (ref $obj) (local.get $key)))))
      (return (call $hash-mix (i32.xor (local.get $tag) (i32.wrap_i64 (local.get $bits)))
        (i32.wrap_i64 (i64.shr_u (local.get $bits) (i64.const 32)))))))
  #@(call $placement-identity-word (local.get $key)))

(define-runtime-function $placement-number-part-word (($key :nullable-object) ($parent-tag i32)) (i32)
  (:locals ($tag i32))
  #@(call $placement-check-key (local.get $key))
  #@(local.set $tag (call $tag (local.get $key)))
  (wat-fail-when #@(i32.gt_u (i32.sub (local.get $tag) (i32.const 1))
    (i32.sub (local.get $parent-tag) (i32.const 2))) :malformed-form)
  #@(return_call $placement-atom-word (local.get $key) (local.get $tag) (i32.const 0)))

(define-runtime-function $placement-mix-atom (($hash i32) ($word i32)) (i32)
  ;; A terminal atom contributes its own marker after a cons's two children.
  #@(call $hash-mix (call $hash-mix (local.get $hash) (i32.const 0x41544f4d)) (local.get $word)))

(define-runtime-function $placement-array-walk
    (($array :nullable-object) ($tag i32) ($fold i32) ($hash i32) ($budget i32)) (i32 i32)
  (:locals ($rank i32) ($length i32) ($kind i32) ($index i32) ($sample i32) ($code i32)
           ($value :nullable-object) ($data (ref null $digits)))
  #@(call $array-check-raw-read-miss (local.get $array))
  #@(local.set $rank (call $array-rank-value (local.get $array)))
  #@(if (i32.eqz (local.get $fold))
    (then
      ;; EQUAL only descends strings and bit vectors.
      (if (i32.ne (local.get $rank) (i32.const 1))
        (then (return (call $hash-mix (local.get $hash) (call $placement-identity-word (local.get $array)))
                      (local.get $budget))))
      (local.set $kind (call $array-kind (local.get $array)))
      (if (i32.or (i32.eqz (local.get $kind)) (i32.gt_u (local.get $kind) (i32.const 3)))
        (then (return (call $hash-mix (local.get $hash) (call $placement-identity-word (local.get $array)))
                      (local.get $budget))))
      (local.set $hash (call $hash-mix (local.get $hash)
        (select (i32.const 36) (i32.const 10) (i32.eq (local.get $kind) (i32.const 2)))))))
  #@(local.set $hash (call $hash-mix (call $hash-mix (local.get $hash) (i32.const 0x41525259)) (local.get $rank)))
  #@(if (i32.ne (local.get $rank) (i32.const 1))
    (then
      ;; A bounded shape sample suffices for non-vectors. Equal arrays
      ;; agree on every axis and element, irrespective of specialization.
      (block $done (loop $axis
        (br_if $done (i32.or (i32.eq (local.get $index) (local.get $rank)) (i32.eqz (local.get $budget))))
        (local.set $hash (call $hash-mix (local.get $hash) (call $array-dimension-value (local.get $array) (local.get $index))))
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (local.set $budget (i32.sub (local.get $budget) (i32.const 1))) (br $axis)))
      (return (local.get $hash) (local.get $budget))))
  #@(local.set $length (call $array-sequence-length (local.get $array)))
  #@(local.set $hash (call $hash-mix (local.get $hash) (local.get $length)))
  #@(if (i32.eq (local.get $tag) (i32.const 10))
    (then (local.set $data (struct.get $obj $digits (ref.cast (ref $obj) (local.get $array))))
      ,(wat-fail-when #@(ref.is_null (local.get $data)) :malformed-form)))
  ;; Hash the whole short vector. For a long vector, visit both ends
  ;; first so common prefixes do not consume the entire sample.
  #@(block $done (loop $next
    (br_if $done (i32.or (i32.eq (local.get $index) (local.get $length)) (i32.eqz (local.get $budget))))
    (local.set $sample (local.get $index))
    (if (i32.gt_u (local.get $length) (i32.const 24))
      (then
        (local.set $sample (i32.shr_u (local.get $index) (i32.const 1)))
        (if (i32.and (local.get $index) (i32.const 1))
          (then (local.set $sample (i32.sub (i32.sub (local.get $length) (i32.const 1)) (local.get $sample)))))))
    (if (i32.eq (local.get $tag) (i32.const 10))
      (then
        (local.set $code (call $array-checked-character-code
          (array.get $digits (ref.as_non_null (local.get $data)) (local.get $sample))))
        (local.set $hash (call $placement-mix-atom (local.get $hash)
          (call $placement-character-word (local.get $code) (local.get $fold))))
        (local.set $budget (i32.sub (local.get $budget) (i32.const 1))))
      (else
        (local.set $value (call $array-raw-element (local.get $array) (local.get $sample) (ref.null eq) (i32.const 0)))
        (call $placement-walk (local.get $value) (local.get $fold) (local.get $hash) (local.get $budget))
        (local.set $budget) (local.set $hash)))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(local.get $hash) #@(local.get $budget))

(define-runtime-function $placement-walk
    (($key :nullable-object) ($fold i32) ($hash i32) ($budget i32)) (i32 i32)
  (:locals ($tag i32) ($cons (ref $obj)))
  #@(if (i32.eqz (local.get $budget))
    (then (return (call $hash-mix (local.get $hash) (i32.const 0x454e4442)) (i32.const 0))))
  #@(call $placement-check-key (local.get $key))
  #@(local.set $tag (call $tag (local.get $key)))
  #@(local.set $budget (i32.sub (local.get $budget) (i32.const 1)))
  #@(if (i32.eq (local.get $tag) (i32.const 7))
    (then
      (local.set $cons (ref.cast (ref $obj) (local.get $key)))
      (call $placement-walk (struct.get $obj $a (local.get $cons)) (local.get $fold)
        (call $hash-mix (local.get $hash) (i32.const 0x434f4e53)) (local.get $budget))
      (local.set $budget) (local.set $hash)
      ;; The tail call keeps the common list spine off the Wasm stack.
      (return_call $placement-walk (struct.get $obj $b (local.get $cons)) (local.get $fold)
        (local.get $hash) (local.get $budget))))
  #@(if (i32.or (i32.eq (local.get $tag) (i32.const 10))
                (i32.le_u (i32.sub (local.get $tag) (i32.const 34)) (i32.const 2)))
    (then (return_call $placement-array-walk
      (local.get $key) (local.get $tag) (local.get $fold) (local.get $hash) (local.get $budget))))
  #@(if (i32.or (i32.eq (local.get $tag) (i32.const 28))
        (i32.and (local.get $fold)
          (i32.or (i32.eq (local.get $tag) (i32.const 23)) (i32.eq (local.get $tag) (i32.const 29)))))
    (then
      ;; Pathnames, structures and hash tables may compare by content.
      ;; A type marker avoids invoking lazy pathname or table operations.
      (return (call $hash-mix (local.get $hash) (local.get $tag)) (local.get $budget))))
  #@(call $placement-mix-atom (local.get $hash)
    (call $placement-atom-word (local.get $key) (local.get $tag) (local.get $fold)))
  #@(local.get $budget))

(define-runtime-function $strong-hash-placement-code (($test i32) ($key :nullable-object) ($mode i32)) (i32)
  (:locals ($tag i32) ($word i32))
  #@(call $placement-check-key (local.get $key))
  #@(if (i32.eqz (local.get $mode))
    (then (return_call $hash-code (local.get $test) (local.get $key) (i32.const 4))))
  #@(if (i32.eq (local.get $mode) (i32.const 5))
    (then (return_call $hash-avalanche32 (call $hash-code (local.get $test) (local.get $key) (i32.const 4)))))
  #@(local.set $tag (call $tag (local.get $key)))
  #@(block $digest
    (if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
      (then (local.set $word (call $placement-identity-word (local.get $key))))
      (else (if (i32.or (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))
                    (i32.or (i32.eq (local.get $tag) (i32.const 6))
                            (i32.eq (local.get $tag) (i32.const 0))))
        (then (local.set $word (call $placement-atom-word (local.get $key) (local.get $tag) (i32.const 0))))
        (else
          (call $placement-walk (local.get $key)
            (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'equalp)))
            (i32.const ,+placement-hash-offset+) (i32.const ,+placement-hash-budget+))
          (drop) (local.set $word) (br $digest)))))
    ;; The direct candidates avoid the extra FNV step for canonical atomic words.
    (if (i32.le_u (local.get $mode) (i32.const 2))
      (then (local.set $word (call $hash-mix (i32.const ,+placement-hash-offset+) (local.get $word))))))
  ;; 0 legacy, 1 canonical FNV input, 2 canonical FNV plus fmix32,
  ;; 3 direct atomic fmix32, 4 direct atomic folded multiplication,
  ;; 5 legacy followed by fmix32.
  #@(if (i32.eq (local.get $mode) (i32.const 1)) (then (return (local.get $word))))
  #@(if (i32.eq (local.get $mode) (i32.const 4))
    (then (return_call $placement-fold-multiply (local.get $word))))
  #@(return_call $hash-avalanche32 (local.get $word)))

(define-runtime-section hash-placement-runtime-wat ()
  ($placement-fold-multiply) ($placement-identity-word)
  ($placement-scalar-integer-word) ($placement-character-word) ($placement-check-key)
  ($placement-atom-word) ($placement-number-part-word) ($placement-mix-atom) ($placement-array-walk)
  ($placement-walk) ($strong-hash-placement-code))
