;;;; Guest strings and string designators.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Bootstrap the host Lisp's single-character case pairs into compact ranges.
;; Each record is START, END, DELTA, FLAGS: bit 0 selects alternating codes;
;; bit 1 marks a Unicode mapping without a reciprocal Common Lisp case pair.
;; Comparison needs no host callbacks or temporary uppercase strings.
(defun string-case-ranges (function)
  (let* ((opposite (if (eq function #'char-upcase) #'char-downcase #'char-upcase))
         (pairs (loop for code from 128 below (min char-code-limit #x110000)
                     for char = (code-char code)
                     when (and char (char/= char (funcall function char)))
                       collect (list code (char-code (funcall function char))
                         (if (char= char (funcall opposite (funcall function char))) 0 2)))))
    (loop while pairs
          for (start upper flags) = (pop pairs)
          for delta = (- upper start)
          for end = start
          for step = (if (and pairs (= (- (cadar pairs) (caar pairs)) delta)
                              (= (caddar pairs) flags)
                              (member (- (caar pairs) start) '(1 2)))
                         (- (caar pairs) start) 1)
          do (loop while (and pairs (= (caar pairs) (+ end step))
                              (= (- (cadar pairs) (caar pairs)) delta) (= (caddar pairs) flags))
                   do (setf end (car (pop pairs))))
          append (list start end delta (logior flags (1- step))))))

(defun ansi-character-upcase (character)
  (let ((mapped (char-upcase character)))
    (if (char= character (char-downcase mapped)) mapped character)))
(defun ansi-character-downcase (character)
  (let ((mapped (char-downcase character)))
    (if (char= character (char-upcase mapped)) mapped character)))

(defparameter *string-case-ranges* (string-case-ranges #'char-upcase))
(defparameter *string-downcase-ranges* (string-case-ranges #'char-downcase))

(defun string-case-table-values (ranges)
  "Validate generated case records, then encode every field as a code point."
  ;; These host-generated tables are the checked boundary for the private CL
  ;; search. The native and Lisp representations are initialized independently.
  (let ((count (list-length ranges)) (previous -1) (values nil))
    (unless count (error "Circular character case table; expected finite four-field records."))
    (unless (<= count #x1ffffffe)
      (error "Character case table exceeds the target's array-size limit: ~D fields." count))
    (unless (zerop (mod count 4))
      (error "Malformed character case table: ~D fields cannot form four-field records." count))
    (loop for (start end delta flags) on ranges by #'cddddr do
      (unless (and (integerp start) (integerp end) (integerp delta) (integerp flags)
                   (<= 128 start end #x10ffff) (> start previous) (<= 0 flags 3)
                   (<= 0 (+ start delta) (+ end delta) #x10ffff))
        (error "Malformed character case record: ~A"
               (let ((*print-circle* t)) (prin1-to-string (list start end delta flags)))))
      (let ((encoded (if (minusp delta) (1- (* -2 delta)) (* 2 delta))))
        (unless (<= 0 encoded #x10ffff)
          (error "Character case delta cannot fit the packed code-point table: ~S" delta))
        (push start values) (push end values) (push encoded values) (push flags values))
      (setf previous end))
    (nreverse values)))

;; Keep this hot binary search in the original raw Wasm representation.
;; STRING-CASE-TABLE-VALUES still validates the host-generated records before
;; their raw signed deltas are emitted; public character checks stay in callers.
(defun string-case-code-wat (ansi)
  (let* ((parity (wat-fragment #@(i32.eqz (i32.and (i32.sub (local.get $c) (local.get $start))
                     (i32.and (local.get $flags) (i32.const 1))))))
         (eligible (if ansi (wat-fragment #@(i32.and ,parity
           (i32.eqz (i32.and (local.get $flags) (i32.const 2))))) parity)))
    (runtime-wat-sequence
  #@(if (i32.lt_u (local.get $c) (i32.const 128))
    (then
      (if (i32.eqz (local.get $down)) (then (return (call $upper (local.get $c)))))
      (return (i32.add (local.get $c) (select (i32.const 32) (i32.const 0)
        (i32.and (i32.ge_u (local.get $c) (i32.const 65)) (i32.le_u (local.get $c) (i32.const 90))))))))
  #@(local.set $ranges (if (result (ref $digits)) (local.get $down)
    (then (global.get $string-downcase-ranges)) (else (global.get $string-case-ranges))))
  #@(local.set $high (i32.shr_u (array.len (local.get $ranges)) (i32.const 2)))
  #@(block $done (loop $search (br_if $done (i32.ge_u (local.get $low) (local.get $high)))
    (local.set $mid (i32.shr_u (i32.add (local.get $low) (local.get $high)) (i32.const 1)))
    (local.set $offset (i32.mul (local.get $mid) (i32.const 4)))
    (local.set $start (array.get $digits (local.get $ranges) (local.get $offset)))
    (local.set $end (array.get $digits (local.get $ranges) (i32.add (local.get $offset) (i32.const 1))))
    (if (i32.lt_u (local.get $c) (local.get $start))
      (then (local.set $high (local.get $mid)))
      (else (if (i32.gt_u (local.get $c) (local.get $end))
        (then (local.set $low (i32.add (local.get $mid) (i32.const 1))))
        (else
          (local.set $flags (array.get $digits (local.get $ranges) (i32.add (local.get $offset) (i32.const 3))))
          (if ,eligible
            (then (return (i32.add (local.get $c)
              (array.get $digits (local.get $ranges) (i32.add (local.get $offset) (i32.const 2)))))))
          (br $done))))) (br $search)))
  #@(local.get $c))))

(defmacro define-runtime-case-code (name ansi)
  `(define-runtime-function ,name (($c i32) ($down i32)) (i32)
     (:locals ($low i32) ($high i32) ($mid i32) ($offset i32) ($start i32) ($end i32) ($flags i32)
              ($ranges (ref $digits)))
     (string-case-code-wat ,ansi)))
(define-runtime-case-code $string-case-code t)
(define-runtime-case-code $unicode-case-code nil)

(define-runtime-function $string-upcase-code (($c i32)) (i32)
  ;; Preserve Unicode simple folding for case-insensitive comparisons.
  #@(call $unicode-case-code (local.get $c) (i32.const 0)))

(define-runtime-function $simple-string-length (($text :nullable-object)) (i32)
  (:locals ($shape (ref $packed-vector)) ($length i32) ($kind i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $packed-vector) (local.get $text))) :malformed-form)
  #@(local.set $shape (ref.cast (ref $packed-vector) (local.get $text)))
  #@(local.set $kind (struct.get $packed-vector $kind (local.get $shape)))
  #@(local.set $length (struct.get $packed-vector $dimension (local.get $shape)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $length) (i32.const 536870910))
    (i32.and (i32.ne (local.get $kind) (i32.const 1))
      (i32.or (i32.ne (local.get $kind) (i32.const 3)) (i32.ne (local.get $length) (i32.const 0))))) :malformed-form)
  (wat-fail-when #@(i32.ne (array.len (struct.get $packed-vector $blocks (local.get $shape)))
    (call $array-block-count (local.get $length) (i32.const 5))) :malformed-form)
  #@(local.get $length))

(define-runtime-function $simple-string-code (($text :nullable-object) ($index i32)) (i32)
  (wat-fail-when #@(i32.ge_u (local.get $index) (call $simple-string-length (local.get $text))) :malformed-form)
  #@(return_call $array-checked-character-code (i32.wrap_i64
    (call $array-slot-get (call $packed-blocks (local.get $text)) (local.get $index) (i32.const 5)))))

;; Native modules and raw FASL strings hold one byte per character.
;; Check the storage once, then validate each live lane before narrowing.
;; Leave the scratch cursor in place for the caller.
(define-runtime-function $simple-string-octets (($text :nullable-object)) (i32)
  (:locals ($size i32) ($blocks (ref $array-blocks)) ($i i32) ($chunk v128) ($byte i32))
  #@(local.set $size (call $simple-string-length (local.get $text)))
  #@(local.set $blocks (call $packed-blocks (local.get $text)))
  #@(call $reserve (local.get $size))
  #@(block $tail (loop $copy
    (br_if $tail (i32.gt_u (i32.add (local.get $i) (i32.const 4)) (local.get $size)))
    (local.set $chunk (array.get $array-blocks (local.get $blocks) (i32.shr_u (local.get $i) (i32.const 2))))
    ,(wat-fail-when #@(v128.any_true (i32x4.gt_u (local.get $chunk) (i32x4.splat (i32.const 255)))) :malformed-form)
    (i32.store align=1 (i32.add (global.get $cursor) (local.get $i))
      (i32x4.extract_lane 0
        (i8x16.shuffle 0 4 8 12 0 0 0 0 0 0 0 0 0 0 0 0 (local.get $chunk) (local.get $chunk))))
    (local.set $i (i32.add (local.get $i) (i32.const 4))) (br $copy)))
  #@(block $done (loop $last (br_if $done (i32.eq (local.get $i) (local.get $size)))
    (local.set $byte (call $packed-word32-get (local.get $blocks) (local.get $i)))
    ,(wat-fail-when #@(i32.gt_u (local.get $byte) (i32.const 255)) :malformed-form)
    (i32.store8 (i32.add (global.get $cursor) (local.get $i)) (local.get $byte))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $last)))
  #@(local.get $size))

(define-runtime-function $simple-string-set-code (($text :nullable-object) ($index i32) ($code i32)) ()
  (wat-fail-when #@(i32.ge_u (local.get $index) (call $simple-string-length (local.get $text))) :malformed-form)
  #@(call $array-slot-set (call $packed-blocks (local.get $text)) (local.get $index) (i32.const 5)
    (i64.extend_i32_u (call $array-checked-character-code (local.get $code)))))

(define-runtime-function $simple-string-new (($length i32) ($code i32) ($empty-kind i32)) (:object)
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $length) (i32.const 536870910))
    (i32.and (i32.ne (local.get $empty-kind) (i32.const 0)) (i32.ne (local.get $length) (i32.const 0)))) :malformed-form)
  #@(struct.new $packed-vector (i32.const 0) (local.get $length)
    (select (i32.const 3) (i32.const 1) (local.get $empty-kind))
    (array.new $array-blocks (i32x4.splat (call $array-checked-character-code (local.get $code)))
      (call $array-block-count (local.get $length) (i32.const 5)))))

(define-runtime-function $simple-string-slice (($source :nullable-object) ($start i32) ($length i32)) (:object)
  (:locals ($target :object) ($index i32) ($size i32) ($blocks (ref $array-blocks)))
  #@(local.set $size (call $simple-string-length (local.get $source)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $start) (local.get $size))
    (i32.gt_u (local.get $length) (i32.sub (local.get $size) (local.get $start)))) :malformed-form)
  #@(local.set $target (call $simple-string-new (local.get $length) (i32.const 0) (i32.const 0)))
  ;; Simple slices already own checked flat bounds and run without polls.
  ;; Use the shared worker when the region spans at least a block of lanes.
  #@(block $scalar
    (br_if $scalar (i32.lt_u (local.get $length) (i32.const 4)))
    (local.set $blocks (call $packed-blocks (local.get $source)))
    (br_if $scalar (i32.eqz (call $packed-payload-valid-p (local.get $blocks)
      (local.get $start) (local.get $length) (i32.const 1) (i32.const 2))))
    (call $packed-copy-region (call $packed-blocks (local.get $target)) (local.get $blocks)
      (i32.const 0) (local.get $start) (local.get $length) (i32.const 2))
    (return (local.get $target)))
  #@(block $done (loop $copy (br_if $done (i32.eq (local.get $index) (local.get $length)))
    (call $simple-string-set-code (local.get $target) (local.get $index)
      (call $simple-string-code (local.get $source) (i32.add (local.get $start) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
  #@(local.get $target))

(define-runtime-function $copy-string-digits
    (($target :digits) ($offset i32) ($text :nullable-object) ($start i32) ($count i32)) ()
  (:locals ($index i32))
  #@(block $done (loop $copy (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (array.set $digits (local.get $target) (i32.add (local.get $offset) (local.get $index))
      (call $simple-string-code (local.get $text) (i32.add (local.get $start) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy))))

(define-runtime-function $simple-string-digits (($text :nullable-object)) (:digits)
  (:locals ($index i32) ($length i32) ($digits :digits))
  #@(local.set $length (call $simple-string-length (local.get $text)))
  #@(local.set $digits (array.new_default $digits (local.get $length)))
  #@(block $done (loop $copy (br_if $done (i32.eq (local.get $index) (local.get $length)))
    (array.set $digits (local.get $digits) (local.get $index) (call $simple-string-code (local.get $text) (local.get $index)))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
  #@(local.get $digits))

(define-runtime-function $text (($characters :digits)) (:object)
  #@(return_call $slice (local.get $characters) (i32.const 0) (array.len (local.get $characters))))

;; Bootstrap and ordinary flat-string equality make no Lisp calls.
(define-runtime-function $bootstrap-string-equal (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($i i32) ($n i32) ($difference i32) ($left :nullable-object) ($right :nullable-object))
  #@(if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
  #@(local.set $left (local.get $a))
  #@(local.set $right (local.get $b))
  #@(local.set $n (call $simple-string-length (local.get $left)))
  #@(if (i32.ne (local.get $n) (call $simple-string-length (local.get $right))) (then (return (i32.const 0))))
  #@(if (i32.ge_u (local.get $n) (i32.const 8))
    (then
      (local.set $difference (call $packed-match-scan (call $packed-blocks (local.get $a))
        (i32.const 0) (local.get $n) (i32.const 1) (call $packed-blocks (local.get $b))
        (i32.const 0) (i64x2.splat (i64.const 0)) (i32.const ,+packed-scan-invert+)))
      (if (i32.ne (local.get $difference) (i32.const -2))
        (then (return (i32.eq (local.get $difference) (i32.const -1)))))))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $n)))
    (if (i32.ne (call $simple-string-code (local.get $left) (local.get $i))
                 (call $simple-string-code (local.get $right) (local.get $i)))
      (then (return (i32.const 0))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(i32.const 1))

(define-runtime-function $string-equal (($a :nullable-object) ($b :nullable-object)) (i32)
  #@(if (i32.eqz (global.get $cl-kernel-functions-ready))
    (then (return (call $bootstrap-string-equal (local.get $a) (local.get $b)))))
  #@(if (i32.ne (call $tag (local.get $a)) (i32.const 10))
    (then (call $list-type-error (local.get $a) (i32.const ,(runtime-symbol-id 'string)))))
  #@(if (i32.ne (call $tag (local.get $b)) (i32.const 10))
    (then (call $list-type-error (local.get $b) (i32.const ,(runtime-symbol-id 'string)))))
  #@(call $bootstrap-string-equal (local.get $a) (local.get $b)))

(defun $string-fold-equal-cl ()
  (runtime-function-definition '$string-fold-equal-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$string-fold-equal-cl 'miricl-runtime:text-fold-equal-p :result :truth))))

(define-runtime-function $string-fold-equal (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($length i32))
  #@(if (i32.ne (call $tag (local.get $a)) (i32.const 10))
    (then (call $list-type-error (local.get $a) (i32.const ,(runtime-symbol-id 'string)))))
  #@(if (i32.ne (call $tag (local.get $b)) (i32.const 10))
    (then (call $list-type-error (local.get $b) (i32.const ,(runtime-symbol-id 'string)))))
  #@(if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
  #@(local.set $length (call $simple-string-length (local.get $a)))
  #@(if (i32.ne (local.get $length) (call $simple-string-length (local.get $b)))
    (then (return (i32.const 0))))
  #@(if (i32.ge_u (local.get $length) (i32.const 8))
    (then (return_call $array-equal-native (local.get $a) (local.get $b) (i32.const 1))))
  #@(call $string-fold-equal-cl (local.get $a) (local.get $b)))

(defun $string-designator-cl ()
  (runtime-function-definition '$string-designator-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$string-designator-cl 'miricl-runtime:text-designator))))

(define-runtime-function $string-designator (($x :nullable-object)) (:nullable-object)
  ;; Package creation precedes installation of ordinary Lisp function bindings.
  #@(if (call $stringp-native (local.get $x)) (then (return (local.get $x))))
  #@(call $string-designator-cl (local.get $x)))

(define-runtime-function $string-element
    (($string :nullable-object) ($index :nullable-object) ($value :nullable-object) ($mutate i32)) (:nullable-object)
  (:locals ($n i32) ($length i32))
  #@(if (i32.ne (call $tag (local.get $string)) (i32.const 10))
    (then (call $type-fail (local.get $string) (call $symbol (i32.const ,(runtime-symbol-id 'string)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(local.set $length (call $simple-string-length (local.get $string)))
  #@(local.set $n (call $natural-count (local.get $index)))
  #@(if (i32.or (i32.ge_u (local.get $n) (local.get $length))
                 (i32.gt_u (call $bitlength (ref.as_non_null (local.get $index))) (i32.const 31)))
    (then (call $type-fail (local.get $index)
      (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
        (call $cons (call $int (i32.const 0))
          (call $cons (call $cons (call $int (local.get $length)) (ref.null eq)) (ref.null eq))))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (local.get $mutate)
    (then
      (if (i32.ne (call $tag (local.get $value)) (i32.const 16))
        (then (call $type-fail (local.get $value) (call $symbol (i32.const ,(runtime-symbol-id 'character)))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (call $simple-string-set-code (local.get $string) (local.get $n)
        (call $value-n (local.get $value)))
      (return (local.get $value))))
  #@(call $node (i32.const 16)
    (call $simple-string-code (local.get $string) (local.get $n))
    (ref.null eq) (ref.null eq) (ref.null eq)))

(define-runtime-function $string-comparison (($args :nullable-object) ($op i32)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($scan :nullable-object)
           ($key :nullable-object) ($value :nullable-object)
           ($start1 :nullable-object) ($end1 :nullable-object)
           ($start2 :nullable-object) ($end2 :nullable-object)
           ($seen i32) ($bit i32) ($key-index i32) ($unknown i32) ($offender :nullable-object) ($allow i32)
           ($i i32) ($j i32) ($stop1 i32) ($stop2 i32) ($length1 i32) ($length2 i32)
           ($fold i32) ($cmp i32) ($difference i32) ($common i32)
           ($saved-extra :nullable-object) ($saved-count i32) ($result :nullable-object))
  ;; Bind keywords directly: no rest closure, environment, or per-character
  ;; Lisp calls. SEEN preserves the leftmost occurrence, including NIL bounds
  ;; and :ALLOW-OTHER-KEYS. Validate the whole plist before comparing strings.
  #@(if (ref.is_null (local.get $args))
    (then (call $arity-count (i32.const 0) (i32.const 2) (i32.const 2147483647))))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $scan (call $cdr (local.get $args)))
  #@(if (ref.is_null (local.get $scan))
    (then (call $arity-count (i32.const 1) (i32.const 2) (i32.const 2147483647))))
  #@(local.set $b (call $car (local.get $scan)))
  #@(local.set $scan (call $cdr (local.get $scan)))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $scan)))
    (local.set $key (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    ,(wat-fail-when #@(ref.is_null (local.get $scan)) :wrong-arity :odd-keywords #@(local.get $key))
    (local.set $value (call $car (local.get $scan)))
    (local.set $scan (call $cdr (local.get $scan)))
    (local.set $key-index (i32.sub (call $id (local.get $key))
      (i32.const ,(runtime-symbol-id :start1))))
    (if (i32.le_u (local.get $key-index) (i32.const 3))
      (then
        (local.set $bit (i32.shl (i32.const 1) (local.get $key-index)))
        (if (i32.eqz (i32.and (local.get $seen) (local.get $bit)))
          (then
            ,(runtime-wat-forms
              (loop for variable in '($start1 $end1 $start2 $end2) for index from 0 collect
                `(if (i32.eq (local.get $key-index) (i32.const ,index))
                  (then (local.set ,variable (local.get $value))))))
            (local.set $seen (i32.or (local.get $seen) (local.get $bit))))))
      (else
        (if (i32.eq (call $id (local.get $key)) (i32.const ,(runtime-symbol-id :allow-other-keys)))
          (then (if (i32.eqz (i32.and (local.get $seen) (i32.const 16)))
            (then (local.set $allow (i32.eqz (ref.is_null (local.get $value))))
              (local.set $seen (i32.or (local.get $seen) (i32.const 16))))))
          (else (local.set $offender (local.get $key)) (local.set $unknown (i32.const 1))))))
    (br $keys)))
  #@(if (i32.and (local.get $unknown) (i32.eqz (local.get $allow)))
    (then (call $unknown-keyword (local.get $offender))))
  #@(local.set $a (call $string-contents (call $string-designator (local.get $a))))
  #@(local.set $b (call $string-contents (call $string-designator (local.get $b))))
  #@(local.set $length1 (call $simple-string-length (local.get $a)))
  #@(local.set $length2 (call $simple-string-length (local.get $b)))
  #@(local.set $stop1 (if (result i32) (ref.is_null (local.get $end1))
    (then (local.get $length1)) (else (call $bounded-index (local.get $end1) (local.get $length1)))))
  #@(if (i32.and (local.get $seen) (i32.const 1))
    (then (local.set $i (call $bounded-index (local.get $start1) (local.get $stop1)))))
  #@(local.set $stop2 (if (result i32) (ref.is_null (local.get $end2))
    (then (local.get $length2)) (else (call $bounded-index (local.get $end2) (local.get $length2)))))
  #@(if (i32.and (local.get $seen) (i32.const 4))
    (then (local.set $j (call $bounded-index (local.get $start2) (local.get $stop2)))))
  #@(local.set $fold (i32.ge_u (local.get $op) (i32.const 6)))
  #@(if (local.get $fold) (then (local.set $op (i32.sub (local.get $op) (i32.const 6)))))
  #@(if (i32.and (i32.eqz (local.get $op))
      (i32.ne (i32.sub (local.get $stop1) (local.get $i)) (i32.sub (local.get $stop2) (local.get $j))))
    (then (return (ref.null eq))))
  ;; Preserve the tight internal equality loop for whole, case-sensitive
  ;; strings, including its object-identity shortcut.
  #@(if (i32.and (i32.eqz (i32.or (local.get $op) (local.get $fold)))
      (i32.and (i32.eqz (i32.or (local.get $i) (local.get $j)))
        (i32.and (i32.eq (local.get $stop1) (local.get $length1))
                 (i32.eq (local.get $stop2) (local.get $length2)))))
    (then (return (call $bool (call $string-equal (local.get $a) (local.get $b))))))
  #@(block $scalar
      (br_if $scalar (global.get $debug-evaluating))
      (local.set $length1 (i32.sub (local.get $stop1) (local.get $i)))
      (local.set $length2 (i32.sub (local.get $stop2) (local.get $j)))
      (local.set $common (select (local.get $length1) (local.get $length2)
        (i32.lt_u (local.get $length1) (local.get $length2))))
      (local.set $difference (i32.const -1))
      (if (i32.eqz (i32.and (ref.eq (local.get $a) (local.get $b))
           (i32.and (i32.eq (local.get $i) (local.get $j)) (i32.eq (local.get $stop1) (local.get $stop2)))))
        (then (call $packed-compare-strips (local.get $a) (local.get $b)
          (local.get $i) (local.get $j) (local.get $common) (i32.const 1)
          (i32.const ,+packed-scan-invert+) (local.get $fold) (i32.const 1) (i32.const 1))
          (local.set $difference) (local.set $cmp)))
      (if (i32.eq (local.get $difference) (i32.const -2))
        (then (local.set $i (i32.add (local.get $i) (local.get $cmp)))
              (local.set $j (i32.add (local.get $j) (local.get $cmp)))
              (br $scalar)))
          (if (i32.ge_s (local.get $difference) (i32.const 0))
            (then (local.set $i (i32.add (local.get $i) (local.get $difference))))
            (else
              (local.set $i (i32.add (local.get $i) (local.get $common)))
              (local.set $cmp (i32.sub (i32.gt_u (local.get $length1) (local.get $length2))
                                      (i32.lt_u (local.get $length1) (local.get $length2))))))
          (if (i32.eqz (local.get $op))
            (then (return (call $bool (i32.eqz (local.get $cmp))))))
          (if (i32.eq (local.get $op) (i32.const 1))
            (then (return (if (result (ref null eq)) (local.get $cmp)
              (then (call $int (local.get $i))) (else (ref.null eq))))))
          (if (select
            (i32.lt_s (local.get $cmp) (i32.shr_u (local.get $op) (i32.const 2)))
            (i32.gt_s (local.get $cmp) (i32.sub (i32.const 0) (i32.shr_u (local.get $op) (i32.const 2))))
            (i32.eqz (i32.and (local.get $op) (i32.const 1))))
            (then (return (call $int (local.get $i)))))
          (return (ref.null eq)))
  #@(local.set $saved-extra (call $extra-value-list))
  #@(local.set $saved-count (global.get $value-count))
  #@(local.set $result (call $compare-character-regions-cl (local.get $a) (local.get $b)
    (array.new_fixed $vector 7
      (call $int (local.get $i)) (call $int (local.get $stop1))
      (call $int (local.get $j)) (call $int (local.get $stop2)) (call $int (local.get $op))
      (call $sequence-character-fold-function (local.get $fold)) (ref.null eq))))
  #@(global.set $extra-values (local.get $saved-extra))
  #@(global.set $value-count (local.get $saved-count))
  #@(local.get $result))

(defun $compare-character-regions-cl ()
  (runtime-function-definition '$compare-character-regions-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$compare-character-regions-cl 'miricl-runtime:compare-character-regions))))

(defun $character-bag-contains-cl ()
  (runtime-function-definition '$character-bag-contains-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$character-bag-contains-cl 'miricl-runtime:character-bag-member-p :result :truth))))

(define-runtime-function $character-bag-contains (($bag :digits) ($code i32)) (i32)
  #@(call $character-bag-contains-cl (call $text (local.get $bag))
    (call $node (i32.const 16) (local.get $code) (ref.null eq) (ref.null eq) (ref.null eq))))

(defun $string-trim-native-cl ()
  (runtime-function-definition '$string-trim-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$string-trim-native-cl 'miricl-runtime:trim-text-value))))

;; Return the first surviving index on the left or its exclusive upper bound
;; on the right. A changed bag or unsupported view continues at the live end.
(define-runtime-function $trim-singleton-end
    (($bag :nullable-object) ($string :nullable-object) ($first i32) ($stop i32) ($right i32)) (i32)
  (:locals ($strip i32) ($at i32) ($hit i32) ($item :nullable-object) ($flags i32))
  #@(local.set $flags (i32.or (i32.const ,+packed-scan-invert+)
    (select (i32.const ,+packed-scan-reverse+) (i32.const 0) (local.get $right))))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $first) (local.get $stop)))
    (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $stop) (local.get $first)) (i32.const 1)))
    (block $checked
      (br_if $checked (i32.eqz (local.get $strip)))
      (if (ref.test (ref $cons) (local.get $bag))
        (then
          (br_if $checked (i32.eqz (ref.is_null (call $cdr (local.get $bag)))))
          (local.set $item (call $car (local.get $bag))))
        (else
          (br_if $checked (i32.ne (call $array-sequence-length (local.get $bag)) (i32.const 1)))
          (call $array-region (local.get $bag) (i32.const 0) (i32.const 1) (i32.const 1))
          (drop) (drop) (br_if $checked (ref.is_null))
          (local.set $item (call $array-raw-element (local.get $bag) (i32.const 0) (ref.null eq) (i32.const 0)))))
      (local.set $at (select (i32.sub (local.get $stop) (local.get $strip)) (local.get $first) (local.get $right)))
      (local.set $hit (call $packed-item-strip (local.get $item) (local.get $string)
        (local.get $at) (i32.add (local.get $at) (local.get $strip)) (local.get $flags) (i32.const 1)))
      (br_if $checked (i32.eq (local.get $hit) (i32.const -2)))
      (if (i32.ge_s (local.get $hit) (i32.const 0))
        (then
          (call $sequence-strip-complete (select (i32.sub (local.get $stop) (local.get $hit))
            (i32.add (i32.sub (local.get $hit) (local.get $first)) (i32.const 1)) (local.get $right)) (i32.const 1))
          (return (i32.add (local.get $hit) (local.get $right)))))
      (call $sequence-strip-complete (local.get $strip) (i32.const 1))
      (if (local.get $right) (then (local.set $stop (local.get $at)))
        (else (local.set $first (i32.add (local.get $first) (local.get $strip)))))
      (br $next))
    (call $thread-checkpoint)
    (local.set $at (select (i32.sub (local.get $stop) (i32.const 1)) (local.get $first) (local.get $right)))
    (br_if $done (i32.eqz (call $character-bag-contains-cl (local.get $bag)
      (call $elt-element (local.get $string) (call $int (local.get $at)) (ref.null eq) (i32.const 0)))))
    (if (local.get $right) (then (local.set $stop (local.get $at)))
      (else (local.set $first (i32.add (local.get $first) (i32.const 1)))))
    (br $next)))
  #@(select (local.get $stop) (local.get $first) (local.get $right)))

(define-runtime-function $string-trim-native (($bag :nullable-object) ($string :nullable-object) ($mode i32)) (:nullable-object)
  (:locals ($result :nullable-object) ($length i32) ($first i32) ($stop i32))
  #@(local.set $string (call $string-designator (local.get $string)))
  #@(if (i32.eq (call $proper-sequence-length (local.get $bag)) (i32.const 1))
    (then
      ;; Validate the sole bag element even when the input string is empty.
      (drop (call $character-code (call $elt-element (local.get $bag) (call $int (i32.const 0)) (ref.null eq) (i32.const 0))))
      (local.set $length (call $array-sequence-length (local.get $string)))
      (local.set $stop (local.get $length))
      (if (i32.ne (local.get $mode) (i32.const 2))
        (then (local.set $first (call $trim-singleton-end (local.get $bag) (local.get $string)
          (local.get $first) (local.get $stop) (i32.const 0)))))
      (if (i32.ne (local.get $mode) (i32.const 1))
        (then (local.set $stop (call $trim-singleton-end (local.get $bag) (local.get $string)
          (local.get $first) (local.get $stop) (i32.const 1)))))
      (local.set $result (local.get $string))
      (if (i32.or (local.get $first) (i32.ne (local.get $stop) (local.get $length)))
        (then (local.set $result (call $subsequence-native (local.get $string) (call $int (local.get $first))
          (call $int (local.get $stop)) (ref.null eq) (i32.const 0)))))
      (call $clear-values))
    (else (local.set $result (call $string-trim-native-cl (local.get $bag) (local.get $string) (call $int (local.get $mode))))))
  ;; The target accepts empty NIL-element vectors as string designators.
  ;; TRIM may return a fresh string: supply an ordinary character-string view
  ;; rather than leaking the impossible element type through an unchanged tail.
  #@(if (i32.eq (call $array-kind (local.get $result)) (i32.const 3))
    (then (return (call $text (array.new_default $digits (i32.const 0))))))
  #@(local.get $result))

;; OR the caller's small flags indexed by the live character codes. NIL
;; means no answer, including an out-of-alphabet character or an unlabelled
;; entry. Simple storage has fixed bounds, but neither input is frozen
;; across a checkpoint. Callers needing a single observation must verify it.
(define-runtime-function $simple-string-flags
    (($text :nullable-object) ($labels :nullable-object)) (:nullable-object)
  (:locals ($flags i32) ($code i32) ($n i32) ($limit i32) ($i i32) ($start i32)
           ($blocks (ref $array-blocks)) ($table (ref $vector)) ($size i32) ($item :nullable-object))
  #@(if (i32.ne (call $tag (local.get $text)) (i32.const 10))
    (then
      (if (call $stringp-native (local.get $text)) (then (return (ref.null eq))))
      (call $type-fail (local.get $text) (call $symbol (i32.const ,(runtime-symbol-id 'string)))
        (i32.const ,(runtime-error-code :expected-designator)))))
  #@(local.set $n (call $simple-string-length (local.get $text)))
  #@(local.set $blocks (call $packed-blocks (local.get $text)))
  #@(call $vector-checked-data-length (local.get $labels))
  #@(local.set $size) #@(local.set $table)
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $i) (local.get $n)))
    (local.set $start (local.get $i))
    (local.set $limit (call $sequence-strip-limit (i32.sub (local.get $n) (local.get $i)) (i32.const 1)))
    (if (i32.eqz (local.get $limit)) (then (return (ref.null eq))))
    (local.set $limit (i32.add (local.get $i) (local.get $limit)))
    (block $unknown (loop $scan
      (local.set $code (call $array-checked-character-code
        (i32.wrap_i64 (call $array-slot-get (local.get $blocks) (local.get $i) (i32.const 5)))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $unknown (i32.ge_u (local.get $code) (local.get $size)))
      (local.set $item (array.get $vector (local.get $table) (local.get $code)))
      (br_if $unknown (i32.eqz (ref.test (ref i31) (local.get $item))))
      (local.set $flags (i32.or (local.get $flags) (i31.get_s (ref.cast (ref i31) (local.get $item)))))
      (br_if $unknown (i32.lt_s (local.get $flags) (i32.const 0)))
      (br_if $scan (i32.lt_u (local.get $i) (local.get $limit)))
      (call $sequence-strip-complete (i32.sub (local.get $i) (local.get $start)) (i32.const 1))
      (br $next)))
    (call $sequence-strip-complete (i32.sub (local.get $i) (local.get $start)) (i32.const 1))
    (return (ref.null eq))))
  #@(ref.i31 (local.get $flags)))

(define-runtime-section string-runtime-wat ()
  #@(global $cl-kernel-functions-ready (mut i32) (i32.const 0))
  ($bootstrap-string-equal)
  (progn
    (string-case-table-values *string-case-ranges*)
    (runtime-word-table '$string-case-ranges *string-case-ranges*))
  (progn
    (string-case-table-values *string-downcase-ranges*)
    (runtime-word-table '$string-downcase-ranges *string-downcase-ranges*))
  ($string-case-code) ($unicode-case-code) ($string-upcase-code) ($string-fold-equal-cl) ($string-fold-equal)
  ($simple-string-length) ($simple-string-code) ($simple-string-octets) ($simple-string-set-code)
  ($simple-string-new) ($simple-string-slice) ($copy-string-digits) ($simple-string-digits) ($text)
  ($string-equal)
  ($string-designator-cl) ($string-designator) ($string-element) ($compare-character-regions-cl) ($string-comparison)
  ($character-bag-contains-cl) ($character-bag-contains) ($string-trim-native-cl) ($trim-singleton-end) ($string-trim-native)
  ($simple-string-flags))
