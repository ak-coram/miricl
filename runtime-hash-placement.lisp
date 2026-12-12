;;;; Private placement hashes for standard hash-table tests.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defconstant +placement-hash-budget+ 48)
(defconstant +placement-hash-offset+ -2128831035)

;; All mutators run cooperatively. This leaf has no poll or callback between
;; reading and publishing the hash. The serial and the slot are image state.
(define-runtime-function $next-identity-word () (i32)
  #@(global.set $object-serial (i32.add (global.get $object-serial) (i32.const 64)))
  #@(if (i32.eqz (global.get $object-serial)) (then (global.set $object-serial (i32.const 64))))
  #@(i32.shr_u (global.get $object-serial) (i32.const 6)))

(define-runtime-function $vector-identity-word (($key (ref $vector))) (i32)
  (:locals ($index i32) ($slot (ref null eq)) ($word i32))
  #@(local.set $index (call $vector-length (local.get $key)))
  #@(local.set $slot (array.get $vector (local.get $key) (local.get $index)))
  #@(if (ref.is_null (local.get $slot))
    (then (local.set $word (call $next-identity-word))
      (array.set $vector (local.get $key) (local.get $index) (ref.i31 (local.get $word)))
      (return (local.get $word))))
  #@(i31.get_u (ref.cast (ref i31) (local.get $slot))))

(define-runtime-function $cons-identity-word (($key (ref $cons))) (i32)
  (:locals ($word i32))
  #@(if (local.tee $word (struct.get $cons $hash (local.get $key))) (then (return (local.get $word))))
  #@(local.set $word (call $next-identity-word))
  #@(struct.set $cons $hash (local.get $key) (local.get $word))
  #@(local.get $word))

(define-runtime-function $placement-identity-word (($key :nullable-object)) (i32)
  #@(if (ref.is_null (local.get $key)) (then (return (i32.const 0))))
  #@(if (ref.test (ref i31) (local.get $key))
    (then (return (i31.get_s (ref.cast (ref i31) (local.get $key))))))
  #@(if (ref.test (ref $cons) (local.get $key))
    (then (return_call $cons-identity-word (ref.cast (ref $cons) (local.get $key)))))
  #@(if (ref.test (ref $vector) (local.get $key))
    (then (return_call $vector-identity-word (ref.cast (ref $vector) (local.get $key)))))
  #@(if (ref.test (ref $packed-vector) (local.get $key))
    (then
      (if (i32.eqz (struct.get $packed-vector $hash (ref.cast (ref $packed-vector) (local.get $key))))
        (then (struct.set $packed-vector $hash (ref.cast (ref $packed-vector) (local.get $key)) (call $next-identity-word))))
      (return (struct.get $packed-vector $hash (ref.cast (ref $packed-vector) (local.get $key))))))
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
  #@(local.set $code (call $array-checked-character-code (local.get $code)))
  #@(if (local.get $fold) (then (local.set $code (call $string-upcase-code (local.get $code)))))
  #@(i32.xor (local.get $code) (i32.const 0x43480000)))

(define-runtime-function $placement-check-key (($key :nullable-object)) ()
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $key))) :malformed-form))

(define-runtime-function $placement-atom-word (($key :nullable-object) ($tag i32) ($fold i32)) (i32)
  (:locals ($length i32) ($index i32) ($hash i32) ($real i32) ($imaginary i32) ($float f64))
  #@(if (i32.eq (local.get $tag) (i32.const 16))
    (then (return (call $placement-character-word (call $value-n (local.get $key)) (local.get $fold)))))
  ;; EQUALP uses the exact value of a finite float. This also gives both
  ;; signs of zero and both float formats the same word as equal rationals.
  #@(if (i32.and (local.get $fold) (i32.le_u (i32.sub (local.get $tag) (i32.const 3)) (i32.const 1)))
    (then
      (local.set $float (struct.get $obj $f (ref.cast (ref $obj) (local.get $key))))
      (if (i32.eqz (call $finite-float-value-p (local.get $float)))
        (then (return (select (i32.const 0x7ff80000)
          (i32.wrap_i64 (i64.shr_u (i64.reinterpret_f64 (local.get $float)) (i64.const 32)))
          (f64.ne (local.get $float) (local.get $float))))))
      (local.set $key (call $rational (ref.as_non_null (local.get $key))))
      (local.set $tag (call $tag (local.get $key)))))
  #@(if (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 4))
    (then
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
          (local.set $real (call $placement-number-part-word
            (struct.get $obj $a (ref.cast (ref $obj) (local.get $key))) (local.get $tag) (local.get $fold)))
          (local.set $imaginary (call $placement-number-part-word
            (struct.get $obj $b (ref.cast (ref $obj) (local.get $key))) (local.get $tag) (local.get $fold)))
          ;; Zero has word 0. A nonzero value with the same word may
          ;; also use the real hash, introducing only a collision.
          (if (i32.and (local.get $fold) (i32.and (i32.eq (local.get $tag) (i32.const 5))
                                                (i32.eqz (local.get $imaginary))))
            (then (return (local.get $real))))
          (return (call $hash-mix (call $hash-mix (local.get $tag) (local.get $real))
            (local.get $imaginary)))))
      (return (call $hash-float-code (local.get $key)
        (call $hash-mix (i32.const ,+placement-hash-offset+) (local.get $tag))))))
  #@(call $placement-identity-word (local.get $key)))

(define-runtime-function $placement-number-part-word (($key :nullable-object) ($parent-tag i32) ($fold i32)) (i32)
  (:locals ($tag i32))
  #@(call $placement-check-key (local.get $key))
  #@(local.set $tag (call $tag (local.get $key)))
  (wat-fail-when #@(i32.gt_u (i32.sub (local.get $tag) (i32.const 1))
    (i32.sub (local.get $parent-tag) (i32.const 2))) :malformed-form)
  #@(return_call $placement-atom-word (local.get $key) (local.get $tag) (local.get $fold)))

(define-runtime-function $placement-mix-atom (($hash i32) ($word i32)) (i32)
  ;; A terminal atom contributes its own marker after a cons's two children.
  #@(call $hash-mix (call $hash-mix (local.get $hash) (i32.const 0x41544f4d)) (local.get $word)))

(define-runtime-function $placement-array-walk
    (($array :nullable-object) ($tag i32) ($fold i32) ($hash i32) ($budget i32)) (i32 i32)
  (:locals ($rank i32) ($length i32) ($kind i32) ($index i32) ($sample i32) ($middle i32) ($code i32)
           ($value :nullable-object) ($data :nullable-object))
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
    (then (local.set $data (local.get $array))
      ,(wat-fail-when #@(ref.is_null (local.get $data)) :malformed-form)))
  ;; In each half visit its outer and inner edges alternately: 0, last,
  ;; middle-1, middle, then one further in from each edge. Giving the lower
  ;; half the extra element makes this a permutation even for odd lengths.
  #@(local.set $middle (i32.shr_u (i32.add (local.get $length) (i32.const 1)) (i32.const 1)))
  #@(block $done (loop $next
    (br_if $done (i32.or (i32.eq (local.get $index) (local.get $length)) (i32.eqz (local.get $budget))))
    (local.set $sample (local.get $index))
    (if (i32.gt_u (local.get $length) (i32.const 24))
      (then
        (local.set $sample (i32.shr_u (local.get $index) (i32.const 2)))
        (if (i32.and (local.get $index) (i32.const 2))
          (then (local.set $sample (select
            (i32.add (local.get $middle) (local.get $sample))
            (i32.sub (i32.sub (local.get $middle) (i32.const 1)) (local.get $sample))
            (i32.and (local.get $index) (i32.const 1)))))
          (else (if (i32.and (local.get $index) (i32.const 1))
            (then (local.set $sample (i32.sub (i32.sub (local.get $length) (i32.const 1)) (local.get $sample)))))))))
    (if (i32.eq (local.get $tag) (i32.const 10))
      (then
        (local.set $code (call $simple-string-code (local.get $data) (local.get $sample)))
        (local.set $hash (call $placement-mix-atom (local.get $hash)
          (call $placement-character-word (local.get $code) (local.get $fold))))
        (local.set $budget (i32.sub (local.get $budget) (i32.const 1))))
      (else
        (local.set $value (call $array-raw-element (local.get $array) (local.get $sample) (ref.null eq) (i32.const 0)))
        (call $placement-walk (local.get $value) (local.get $fold) (local.get $hash) (local.get $budget))
        (local.set $budget) (local.set $hash)))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(local.get $hash) #@(local.get $budget))

(define-runtime-function $placement-spine-word (($hash i32) ($word i32)) (i32)
  #@(call $placement-mix-atom (call $hash-mix (local.get $hash) (i32.const 0x434f4e53)) (local.get $word)))

(define-runtime-function $placement-identity-prefix
    (($key :nullable-object) ($hash i32) ($budget i32)) (:nullable-object i32 i32)
  (:locals ($tag i32) ($cons (ref $cons)) ($item :nullable-object) ($word i32))
  ;; Fold an EQUAL list of identity atoms directly into the normal walk.
  ;; Each cons and its car consume one node apiece, including a NIL car.
  #@(block $general
    (loop $spine
      (br_if $general (i32.lt_u (local.get $budget) (i32.const 2)))
      (br_if $general (i32.eqz (ref.test (ref $cons) (local.get $key))))
      (local.set $cons (ref.cast (ref $cons) (local.get $key)))
      (local.set $item (struct.get $cons $car (local.get $cons)))
      (if (ref.test (ref $obj) (local.get $item))
        (then
          (local.set $tag (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $item))) (i32.const 63)))
          (br_if $general (i32.and (i32.ne (local.get $tag) (i32.const 6)) (i32.ne (local.get $tag) (i32.const 23))))
          (local.set $word (i32.shr_u (struct.get $obj $tag (ref.cast (ref $obj) (local.get $item))) (i32.const 6))))
        (else
          (br_if $general (i32.eqz (ref.test (ref null i31) (local.get $item))))
          (local.set $word (call $placement-identity-word (local.get $item)))))
      (local.set $hash (call $placement-spine-word (local.get $hash) (local.get $word)))
      (local.set $budget (i32.sub (local.get $budget) (i32.const 2)))
      (local.set $key (struct.get $cons $cdr (local.get $cons)))
      (br $spine)))
  #@(local.get $key) #@(local.get $hash) #@(local.get $budget))

(define-runtime-function $placement-walk
    (($key :nullable-object) ($fold i32) ($hash i32) ($budget i32)) (i32 i32)
  (:locals ($tag i32) ($cons (ref $cons)))
  #@(if (i32.and (i32.eqz (local.get $fold)) (ref.test (ref $cons) (local.get $key)))
    (then
      (call $placement-identity-prefix (local.get $key) (local.get $hash) (local.get $budget))
      (local.set $budget) (local.set $hash) (local.set $key)))
  #@(if (i32.eqz (local.get $budget))
    (then (return (call $hash-mix (local.get $hash) (i32.const 0x454e4442)) (i32.const 0))))
  #@(call $placement-check-key (local.get $key))
  #@(local.set $tag (call $tag (local.get $key)))
  #@(local.set $budget (i32.sub (local.get $budget) (i32.const 1)))
  #@(if (i32.eq (local.get $tag) (i32.const 7))
    (then
      (local.set $cons (ref.cast (ref $cons) (local.get $key)))
      (call $placement-walk (struct.get $cons $car (local.get $cons)) (local.get $fold)
        (call $hash-mix (local.get $hash) (i32.const 0x434f4e53)) (local.get $budget))
      (local.set $budget) (local.set $hash)
      ;; The tail call keeps the common list spine off the Wasm stack.
      (return_call $placement-walk (struct.get $cons $cdr (local.get $cons)) (local.get $fold)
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

(define-runtime-function $placement-string-word (($key :nullable-object)) (i32)
  (:locals ($length i32) ($hash i32) ($seed i32) ($width i32) ($span i32)
           ($step i32) ($offset i32) ($i i32) ($first-word i32) ($word i32) ($different i32))
  #@(if (ref.test (ref $packed-vector) (local.get $key))
    (then (local.set $length (call $simple-string-length (local.get $key))))
    (else
      (call $array-check-raw-read-miss (local.get $key))
      (local.set $length (call $array-sequence-length (local.get $key)))))
  #@(local.set $seed (call $hash-mix (i32.const ,+placement-hash-offset+) (local.get $length)))
  #@(if (i32.le_u (local.get $length) (i32.const 1024))
    (then (return_call $hash-character-region (local.get $key) (i32.const 0)
      (local.get $length) (local.get $seed))))
  ;; Equal-width window digests can be compared independent of their position.
  ;; Uniform samples often mean that all distinguishing characters lie in a gap.
  #@(local.set $width (select (i32.const 16) (i32.const 256)
    (i32.le_u (local.get $length) (i32.const 16384))))
  #@(local.set $span (i32.sub (local.get $length) (local.get $width)))
  #@(local.set $step (i32.shr_u (local.get $span) (i32.const 3)))
  #@(local.set $first-word (call $hash-character-region (local.get $key)
    (i32.const 0) (local.get $width) (i32.const 0)))
  #@(local.set $hash (call $hash-mix (local.get $seed) (local.get $first-word)))
  #@(local.set $i (i32.const 1))
  #@(loop $windows
    (local.set $offset (select (local.get $span) (i32.mul (local.get $i) (local.get $step))
      (i32.eq (local.get $i) (i32.const 8))))
    (local.set $word (call $hash-character-region (local.get $key)
      (local.get $offset) (local.get $width) (i32.const 0)))
    (local.set $different (i32.or (local.get $different)
      (i32.xor (local.get $first-word) (local.get $word))))
    (local.set $hash (call $hash-mix (local.get $hash) (local.get $word)))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (br_if $windows (i32.le_u (local.get $i) (i32.const 8))))
  ;; Cap the uniform-sample fallback to bound uninterrupted placement work.
  #@(if (i32.and (i32.eqz (local.get $different))
                 (i32.le_u (local.get $length) (i32.const 16384)))
    (then (return_call $hash-character-region (local.get $key)
      (i32.const 0) (local.get $length) (local.get $seed))))
  #@(local.get $hash))

(define-runtime-function $strong-hash-placement-code (($test i32) ($key :nullable-object)) (i32)
  (:locals ($tag i32) ($word i32) ($fold i32))
  #@(call $placement-check-key (local.get $key))
  #@(local.set $tag (call $tag (local.get $key)))
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
    (then (return_call $hash-avalanche32 (call $placement-identity-word (local.get $key)))))
  #@(local.set $fold (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'equalp))))
  #@(if (i32.or (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))
        (i32.and (i32.ne (local.get $tag) (i32.const 7))
          (i32.and (i32.ne (local.get $tag) (i32.const 10))
            (i32.and (i32.ne (local.get $tag) (i32.const 28))
              (i32.and (i32.ne (local.get $tag) (i32.const 23))
                (i32.and (i32.ne (local.get $tag) (i32.const 29))
                         (i32.gt_u (i32.sub (local.get $tag) (i32.const 34)) (i32.const 2))))))))
    (then (return_call $hash-avalanche32
      (call $placement-atom-word (local.get $key) (local.get $tag) (local.get $fold)))))
  #@(if (i32.eqz (local.get $fold))
    (then
      (if (i32.eq (local.get $tag) (i32.const 10))
        (then (return_call $hash-avalanche32 (call $placement-string-word (local.get $key)))))
      (if (i32.eq (local.get $tag) (i32.const 35))
        (then (if (call $stringp-native (local.get $key))
          (then (return_call $hash-avalanche32 (call $placement-string-word (local.get $key)))))))))
  #@(call $placement-walk (local.get $key) (local.get $fold)
    (i32.const ,+placement-hash-offset+) (i32.const ,+placement-hash-budget+))
  #@(drop) #@(local.set $word)
  #@(return_call $hash-avalanche32 (local.get $word)))

(define-runtime-section hash-placement-runtime-wat ()
  ($next-identity-word) ($vector-identity-word) ($cons-identity-word) ($placement-identity-word)
  ($placement-scalar-integer-word) ($placement-character-word) ($placement-check-key)
  ($placement-atom-word) ($placement-number-part-word) ($placement-mix-atom) ($placement-array-walk)
  ($placement-spine-word) ($placement-identity-prefix) ($placement-walk) ($placement-string-word) ($strong-hash-placement-code))
