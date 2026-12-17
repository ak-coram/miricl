;;;; Native bounded comparison, with unboxed string and linear list traversal.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Canonical comparisons use CL traversal as well as the general callback path.
(defun $mismatch-characters-cl ()
  (runtime-function-definition '$mismatch-characters-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$mismatch-characters-cl 'miricl-runtime:mismatch-character-regions))))

(define-runtime-function $mismatch-characters
    (($a :nullable-object) ($b :nullable-object) ($first1 i32) ($stop1 i32) ($first2 i32) ($stop2 i32)
     ($fast i32) ($negate i32) ($reverse i32)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $mismatch-characters-cl (local.get $a) (local.get $b)
    (array.new_fixed $vector 7
      (call $int (local.get $first1)) (call $int (local.get $stop1))
      (call $int (local.get $first2)) (call $int (local.get $stop2))
      (call $int (i32.or (local.get $negate) (i32.shl (local.get $reverse) (i32.const 1))))
      (call $sequence-character-fold-function (i32.eq (local.get $fast) (i32.const 3))) (ref.null eq))))
  #@(call $clear-values) #@(local.get $result))

(defun $mismatch-sequence-value-cl ()
  (runtime-function-definition '$mismatch-sequence-value-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$mismatch-sequence-value-cl 'miricl-runtime:mismatch-sequence-value))))

(define-runtime-function $mismatch-native
    (($a :nullable-object) ($b :nullable-object) ($first1 i32) ($stop1 i32) ($first2 i32) ($stop2 i32)
     ($key :nullable-object) ($function :nullable-object) ($negate i32) ($reverse i32)) (:nullable-object)
  (:locals ($fast i32) ($count1 i32) ($count2 i32) ($common i32)
           ($i i32) ($j i32) ($difference i32) ($done i32))
  #@(if (ref.is_null (local.get $key))
    (then
      (local.set $fast (call $sequence-character-kind (local.get $function)))
      (if (local.get $fast)
        (then
          (local.set $count1 (i32.sub (local.get $stop1) (local.get $first1)))
          (local.set $count2 (i32.sub (local.get $stop2) (local.get $first2)))
          (local.set $common (select (local.get $count1) (local.get $count2)
            (i32.lt_u (local.get $count1) (local.get $count2))))
          (local.set $i (select (i32.sub (local.get $stop1) (local.get $common))
            (local.get $first1) (local.get $reverse)))
          (local.set $j (select (i32.sub (local.get $stop2) (local.get $common))
            (local.get $first2) (local.get $reverse)))
          (call $packed-compare-strips (local.get $a) (local.get $b)
            (local.get $i) (local.get $j) (local.get $common) (i32.const 1)
            ,(wat-packed-scan-flags :invert '(i32.eqz (local.get $negate)) :reverse '(local.get $reverse))
            (i32.eq (local.get $fast) (i32.const 3)) (i32.ne (local.get $fast) (i32.const 1)) (i32.const 0))
          (local.set $difference) (local.set $done)
          (if (i32.ne (local.get $difference) (i32.const -2))
            (then
              (call $clear-values)
              (if (i32.ge_s (local.get $difference) (i32.const 0))
                (then (return (call $int (i32.add (local.get $i)
                  (i32.add (local.get $difference) (local.get $reverse)))))))
              (if (i32.eq (local.get $count1) (local.get $count2)) (then (return (ref.null eq))))
              (return (call $int (select (local.get $i) (i32.add (local.get $i) (local.get $common))
                (local.get $reverse))))))
          (if (local.get $reverse)
            (then (local.set $stop1 (i32.sub (local.get $stop1) (local.get $done)))
                  (local.set $stop2 (i32.sub (local.get $stop2) (local.get $done))))
            (else (local.set $first1 (i32.add (local.get $first1) (local.get $done)))
                  (local.set $first2 (i32.add (local.get $first2) (local.get $done)))))))
      (if (i32.and (i32.ne (local.get $fast) (i32.const 0))
          (i32.and (i32.eq (call $tag (local.get $a)) (i32.const 10))
                   (i32.eq (call $tag (local.get $b)) (i32.const 10))))
        (then (return (call $mismatch-characters (local.get $a) (local.get $b)
          (local.get $first1) (local.get $stop1) (local.get $first2) (local.get $stop2)
          (local.get $fast) (local.get $negate) (local.get $reverse)))))))
  #@(call $clear-values)
  #@(call $mismatch-sequence-value-cl (local.get $a) (local.get $b) (local.get $function)
    (array.new_fixed $vector 7 (local.get $key)
      (call $int (local.get $first1)) (call $int (local.get $stop1))
      (call $int (local.get $first2)) (call $int (local.get $stop2))
      (call $int (i32.or (local.get $negate) (i32.shl (local.get $reverse) (i32.const 1)))) (ref.null eq))))

;; The CL worker retains KMP for canonical equivalences only.
(defun $search-characters-cl ()
  (runtime-function-definition '$search-characters-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$search-characters-cl 'miricl-runtime:search-character-regions))))

(define-runtime-function $search-characters
    (($pattern :nullable-object) ($source :nullable-object) ($first1 i32) ($stop1 i32) ($first2 i32) ($stop2 i32)
     ($fold i32) ($reverse i32)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $search-characters-cl (local.get $pattern) (local.get $source)
    (array.new_fixed $vector 7
      (call $int (local.get $first1)) (call $int (local.get $stop1))
      (call $int (local.get $first2)) (call $int (local.get $stop2))
      (call $bool (local.get $reverse)) (call $sequence-character-fold-function (local.get $fold)) (ref.null eq))))
  #@(call $clear-values) #@(local.get $result))

(defun $search-sequence-value-cl ()
  (runtime-function-definition '$search-sequence-value-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$search-sequence-value-cl 'miricl-runtime:search-sequence-value))))

(define-runtime-function $search-sequence-native
    (($a :nullable-object) ($b :nullable-object) ($first1 i32) ($stop1 i32) ($first2 i32) ($stop2 i32)
     ($key :nullable-object) ($function :nullable-object) ($negate i32) ($reverse i32)) (:nullable-object)
  (:locals ($length i32) ($fast i32) ($flags i32) ($found i32) ($character-path i32) ($anchor i32)
           ($needle :nullable-object) ($saved :nullable-object))
  #@(call $clear-values)
  #@(local.set $length (i32.sub (local.get $stop1) (local.get $first1)))
  #@(if (i32.eqz (local.get $length))
    (then (return (call $int (select (local.get $stop2) (local.get $first2) (local.get $reverse))))))
  #@(if (i32.gt_u (local.get $length) (i32.sub (local.get $stop2) (local.get $first2)))
    (then (return (ref.null eq))))
  #@(if (ref.is_null (local.get $key))
    (then
      (local.set $fast (call $sequence-character-kind (local.get $function)))
      (local.set $character-path (i32.and (i32.eqz (local.get $negate))
        (i32.and (i32.eq (call $tag (local.get $a)) (i32.const 10))
                 (i32.eq (call $tag (local.get $b)) (i32.const 10)))))
      (block $ordinary
        (br_if $ordinary (global.get $debug-evaluating))
        (br_if $ordinary (i32.eqz (local.get $fast)))
        (br_if $ordinary (i32.and (i32.ne (local.get $fast) (i32.const 1)) (i32.eqz (local.get $character-path))))
        (br_if $ordinary (i32.eqz (call $arrayp-native (local.get $b))))
        ;; A nonempty proper list is already bounded. Select its starting
        ;; cursor once, as in SEARCH-SEQUENCE-VALUE. Its CAR remains live
        ;; after service, including when a later match needs the full worker.
        (if (ref.test (ref $cons) (local.get $a))
          (then
            (call $list-advance (local.get $a) (local.get $first1) (i32.const 0))
            (br_if $ordinary)
            (local.set $saved)
            (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $saved))))
            (local.set $a (local.get $saved))
            (local.set $first1 (i32.const 0))
            (local.set $stop1 (local.get $length)))
          (else (br_if $ordinary (i32.eqz (call $arrayp-native (local.get $a))))))
        ;; The character KMP snapshots all pattern codes before inspecting
        ;; the source. Keep a checked private pattern when pruning its input.
        (if (i32.and (local.get $character-path) (i32.gt_u (local.get $length) (i32.const 1)))
          (then
            (local.set $saved (call $try-array-slice (local.get $a) (local.get $first1) (local.get $length) (i32.const 1)))
            (br_if $ordinary (ref.is_null (local.get $saved)))
            (local.set $a (local.get $saved))
            (local.set $first1 (i32.const 0))
            (local.set $stop1 (local.get $length))))
        ;; Service before acquiring the first live element, including a
        ;; one-element pattern. The grant itself does not consume any work.
        (br_if $ordinary (i32.eqz (call $sequence-strip-limit (i32.const 1) (i32.const 1))))
        (local.set $flags (local.get $negate))
        (local.set $anchor (local.get $first1))
        (if (local.get $character-path)
          (then
            (if (local.get $reverse)
              (then (local.set $flags (i32.const ,+packed-scan-reverse+))
                (local.set $anchor (i32.sub (local.get $stop1) (i32.const 1)))))
            (if (i32.eq (local.get $fast) (i32.const 3))
              (then (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-fold+))))))
          (else
            ;; Generic SEARCH walks candidate starts from left to right.
            (if (i32.and (local.get $reverse) (i32.eq (local.get $length) (i32.const 1)))
              (then (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-last+)))))))
        (if (local.get $character-path)
          (then (local.set $needle (call $array-raw-element (local.get $a) (local.get $anchor) (ref.null eq) (i32.const 0)))))
        (call $packed-item-scan-strips (local.get $needle) (local.get $b) (local.get $first2)
          (select (local.get $stop2) (i32.add (i32.sub (local.get $stop2) (local.get $length)) (i32.const 1))
            (local.get $character-path))
          (local.get $flags) (i32.ne (local.get $fast) (i32.const 1)) (i32.const 0)
          (if (result (ref null eq)) (local.get $character-path) (then (ref.null eq)) (else (local.get $a))) (local.get $anchor))
        (local.set $found) (drop)
        (br_if $ordinary (i32.eq (local.get $found) (i32.const -2)))
        (if (i32.lt_s (local.get $found) (i32.const 0)) (then (call $clear-values) (return (ref.null eq))))
        (if (i32.eq (local.get $length) (i32.const 1)) (then (call $clear-values) (return (call $int (local.get $found)))))
        ;; First possible candidate: hand the whole remaining interval to
        ;; the original worker once. Matches can straddle any strip boundary,
        ;; and long repeated prefixes never cause repeated KMP construction.
        (if (i32.and (local.get $character-path) (local.get $reverse))
          (then (if (i32.ge_u (i32.sub (i32.add (local.get $found) (i32.const 1)) (local.get $first2)) (local.get $length))
            (then (local.set $stop2 (i32.add (local.get $found) (i32.const 1))))))
          (else (if (i32.ge_u (i32.sub (local.get $stop2) (local.get $found)) (local.get $length))
            (then (local.set $first2 (local.get $found)))))))
      (if (i32.and (local.get $character-path) (i32.ne (local.get $fast) (i32.const 0)))
        (then (return (call $search-characters
          (local.get $a)
          (local.get $b)
          (local.get $first1) (local.get $stop1) (local.get $first2) (local.get $stop2)
          (i32.eq (local.get $fast) (i32.const 3)) (local.get $reverse)))))))
  #@(call $search-sequence-value-cl (local.get $a) (local.get $b) (local.get $function)
    (array.new_fixed $vector 7 (local.get $key)
      (call $int (local.get $first1)) (call $int (local.get $stop1))
      (call $int (local.get $first2)) (call $int (local.get $stop2))
      (call $int (i32.or (local.get $negate) (i32.shl (local.get $reverse) (i32.const 1)))) (ref.null eq))))

;; Both sequence bounds are validated even when an empty region determines
;; the result. SEEN distinguishes missing bounds from explicit NIL starts.
(define-runtime-function $sequence-comparison-apply (($args :nullable-object) ($search i32)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($scan :nullable-object)
           ($keyword :nullable-object) ($value :nullable-object) ($key :nullable-object)
           ($test :nullable-object) ($test-not :nullable-object)
           ($start1 :nullable-object) ($end1 :nullable-object) ($start2 :nullable-object) ($end2 :nullable-object)
           ($seen i32) ($id i32) ($unknown i32) ($offender :nullable-object) ($allow i32) ($reverse i32) ($negate i32)
           ($first1 i32) ($first2 i32) ($stop1 i32) ($stop2 i32) ($length1 i32) ($length2 i32))
  (wat-arity 2 2147483647)
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $b (call $car (call $cdr (local.get $args))))
  #@(local.set $scan (call $cdr (call $cdr (local.get $args))))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $scan)))
    (local.set $keyword (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    ,(wat-fail-when #@(ref.is_null (local.get $scan)) :wrong-arity :odd-keywords #@(local.get $keyword))
    (local.set $value (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    (local.set $id (call $id (local.get $keyword)))
    ,(runtime-wat-forms
      (loop for (keyword variable) in '((:start1 $start1) (:end1 $end1) (:start2 $start2) (:end2 $end2)
                                       (:key $key) (:test $test) (:test-not $test-not)
                                       (:from-end $reverse) (:allow-other-keys $allow))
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
  (wat-fail-when #@(i32.eq (i32.and (local.get $seen) (i32.const 96)) (i32.const 96)) :wrong-arity :conflicting-tests)
  #@(local.set $length1 (call $proper-sequence-length (local.get $a)))
  #@(local.set $length2 (call $proper-sequence-length (local.get $b)))
  #@(local.set $stop1 (if (result i32) (ref.is_null (local.get $end1))
    (then (local.get $length1)) (else (call $bounded-index (local.get $end1) (local.get $length1)))))
  #@(local.set $stop2 (if (result i32) (ref.is_null (local.get $end2))
    (then (local.get $length2)) (else (call $bounded-index (local.get $end2) (local.get $length2)))))
  #@(if (i32.and (local.get $seen) (i32.const 1))
    (then (local.set $first1 (call $bounded-index (local.get $start1) (local.get $stop1)))))
  #@(if (i32.and (local.get $seen) (i32.const 4))
    (then (local.set $first2 (call $bounded-index (local.get $start2) (local.get $stop2)))))
  #@(if (i32.eqz (ref.is_null (local.get $key))) (then (local.set $key (call $callable (local.get $key)))))
  #@(local.set $negate (i32.ne (i32.and (local.get $seen) (i32.const 64)) (i32.const 0)))
  #@(if (i32.eqz (i32.and (local.get $seen) (i32.const 96)))
    (then (local.set $test (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'eql)) (i32.const 0)))))
  #@(local.set $test (call $callable (if (result (ref null eq)) (local.get $negate)
    (then (local.get $test-not)) (else (local.get $test)))))
  #@(if (local.get $search)
    (then (return (call $search-sequence-native (local.get $a) (local.get $b)
      (local.get $first1) (local.get $stop1) (local.get $first2) (local.get $stop2)
      (local.get $key) (local.get $test) (local.get $negate) (local.get $reverse)))))
  #@(call $mismatch-native (local.get $a) (local.get $b)
    (local.get $first1) (local.get $stop1) (local.get $first2) (local.get $stop2)
    (local.get $key) (local.get $test) (local.get $negate) (local.get $reverse)))

(define-runtime-section sequence-comparison-runtime-wat ()
  ($mismatch-characters-cl) ($mismatch-characters) ($mismatch-sequence-value-cl) ($mismatch-native) ($search-characters-cl) ($search-characters) ($search-sequence-value-cl) ($search-sequence-native) ($sequence-comparison-apply))
