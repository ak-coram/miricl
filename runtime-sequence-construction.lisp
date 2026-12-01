;;;; Allocation and copying loops for lists, strings, and general vectors.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $proper-sequence-length (($sequence :nullable-object)) (i32)
  (:locals ($length :nullable-object))
  #@(if (call $arrayp-native (local.get $sequence))
    (then (return (call $array-sequence-length (local.get $sequence)))))
  #@(if (i32.or (ref.is_null (local.get $sequence))
                 (i32.eq (call $tag (local.get $sequence)) (i32.const 7)))
    (then (local.set $length (call $list-length-native (local.get $sequence)))
      (if (i32.eqz (ref.is_null (local.get $length)))
        (then (return (call $natural-count (local.get $length)))))))
  #@(call $type-fail (local.get $sequence)
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'satisfies)))
      (call $cons ,(clos-library-reference '%proper-sequence-p) (ref.null eq)))
    (i32.const ,(runtime-error-code :expected-designator)))
  #@(i32.const 0))

(define-runtime-function $sequence-character-fold-function (($fold i32)) (:nullable-object)
  #@(if (i32.eqz (local.get $fold)) (then (return (ref.null eq))))
  #@(call $initialize-case-string-functions)
  #@(array.get $vector (call $vector-data (global.get $case-string-functions)) (i32.const 2)))

(defun $sequence-character-scan-cl ()
  (runtime-function-definition '$sequence-character-scan-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$sequence-character-scan-cl 'miricl-runtime:scan-character-region))))

(define-runtime-function $sequence-character-scan
    (($data :nullable-object) ($first i32) ($stop i32) ($needle i32) ($fold i32)
     ($negate i32) ($from-end i32) ($count-result i32)) (i32)
  (:locals ($saved-extra :nullable-object) ($saved-count i32) ($result i32))
  ;; The raw scanner never owns Lisp multiple-value state. Canonical folding
  ;; now calls Lisp through the primary-value ABI, so preserve the caller's.
  #@(local.set $saved-extra (call $extra-value-list))
  #@(local.set $saved-count (global.get $value-count))
  #@(local.set $result (i32.wrap_i64 (call $scalar-integer-value
    (call $sequence-character-scan-cl (local.get $data)
      (array.new_fixed $vector 6
        (call $int (local.get $first)) (call $int (local.get $stop)) (call $int (local.get $needle))
        (call $int (i32.or (local.get $negate)
          (i32.or (i32.shl (local.get $from-end) (i32.const 1)) (i32.shl (local.get $count-result) (i32.const 2)))))
        (call $sequence-character-fold-function (local.get $fold)) (ref.null eq))))))
  #@(global.set $extra-values (local.get $saved-extra))
  #@(global.set $value-count (local.get $saved-count))
  #@(local.get $result))

(defun $list-cursor-buffer ()
  (runtime-function-definition '$list-cursor-buffer
    (wat-fragment (miricl-cross:runtime-kernel-wat '$list-cursor-buffer 'miricl-runtime:list-cursor-buffer))))

(define-runtime-function $sequence-list-buffer (($cursor :nullable-object) ($count i32)) ((ref $vector))
  #@(call $vector-data (call $list-cursor-buffer (local.get $cursor) (call $int (local.get $count)))))

(define-runtime-function $make-string-native
    (($size :nullable-object) ($initial :nullable-object) ($nil-element i32)) (:nullable-object)
  (:locals ($size-value i32) ($code i32))
  #@(local.set $size-value (call $bounded-index (local.get $size) (i32.const 536870910)))
  #@(local.set $code (call $character-code (local.get $initial)))
  (wat-fail-when #@(i32.and (local.get $nil-element) (local.get $size-value)) :unsupported)
  #@(call $simple-string-new (local.get $size-value) (local.get $code) (local.get $nil-element)))

(defun $concatenate-native-cl ()
  (runtime-function-definition '$concatenate-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$concatenate-native-cl 'miricl-runtime:concatenate-sequence-values))))

(define-runtime-function $concatenate-native (($sequences :nullable-object) ($element-type :nullable-object)) (:nullable-object)
  #@(call $check-apply-list (local.get $sequences))
  #@(call $concatenate-native-cl (local.get $sequences) (local.get $element-type)))

(defun $copy-sequence-region-cl ()
  (runtime-function-definition '$copy-sequence-region-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-sequence-region-cl 'miricl-runtime:copy-sequence-values))))

(define-runtime-function $try-array-copy-region
    (($target :nullable-object) ($source :nullable-object) ($first i32) ($from i32)
     ($count i32) ($active i32)) (i32)
  (:locals ($target-data :nullable-object) ($source-data :nullable-object)
           ($kind i32) ($source-kind i32) ($shift i32))
  #@(block $miss
    (br_if $miss (i32.eqz (call $packed-bulk-inert-p)))
    (call $array-region (local.get $target) (local.get $first) (local.get $count) (local.get $active))
    (local.set $kind) (local.set $first) (local.set $target-data)
    (br_if $miss (ref.is_null (local.get $target-data)))
    (call $array-region (local.get $source) (local.get $from) (local.get $count) (local.get $active))
    (local.set $source-kind) (local.set $from) (local.set $source-data)
    (br_if $miss (i32.or (ref.is_null (local.get $source-data))
      (i32.ne (local.get $kind) (local.get $source-kind))))
    (if (i32.eqz (local.get $kind))
      (then
        (call $copy-reference-region (ref.cast (ref $vector) (local.get $target-data))
          (ref.cast (ref $vector) (local.get $source-data)) (local.get $first) (local.get $from) (local.get $count))
        (return (i32.const 1))))
    (local.set $shift (i32.sub (i32.const 7) (call $array-kind-scale (local.get $kind))))
    ;; The scalar fallback reads the complete source before committing any
    ;; stores. Malformed payloads must reach its checked read path.
    (br_if $miss (i32.eqz (call $packed-payload-valid-p (ref.cast (ref $array-blocks) (local.get $source-data))
      (local.get $from) (local.get $count) (local.get $kind) (local.get $shift))))
    (call $packed-copy-region (ref.cast (ref $array-blocks) (local.get $target-data)) (ref.cast (ref $array-blocks) (local.get $source-data))
      (local.get $first) (local.get $from) (local.get $count) (local.get $shift))
    (return (i32.const 1)))
  #@(i32.const 0))

;; Sealed CONCATENATE/COERCE kernels offer one segment at a time. A miss
;; retains their scalar conversion and checked source traversal.
(define-runtime-function $copy-packed-segment
    (($target :nullable-object) ($source :nullable-object)
     ($first :nullable-object) ($count :nullable-object)) (:nullable-object)
  (:locals ($start i32) ($length i32))
  ;; Lowered index arithmetic can materialize small results as boxed i64s.
  ;; Decode the logical range before probing the two actual vector extents.
  #@(local.set $start (call $vector-index-in-range (local.get $first) (i32.const 536870911)))
  #@(local.set $length (call $vector-index-in-range (local.get $count) (i32.const 536870911)))
  #@(if (i32.lt_s (i32.or (local.get $start) (local.get $length)) (i32.const 0))
    (then (return (ref.null eq))))
  #@(call $bool (call $try-array-copy-region (local.get $target) (local.get $source)
    (local.get $start) (i32.const 0) (local.get $length) (i32.const 1))))

(define-runtime-function $copy-sequence-region (($target :nullable-object) ($source :nullable-object) ($first i32) ($from i32) ($count i32)) ()
  #@(if (call $try-array-copy-region (local.get $target) (local.get $source)
    (local.get $first) (local.get $from) (local.get $count) (i32.const 0))
    (then (return)))
  #@(drop (call $copy-sequence-region-cl (local.get $target) (local.get $source)
    (call $cons (call $int (local.get $first)) (call $cons (call $int (local.get $from)) (call $cons (call $int (local.get $count)) (ref.null eq)))))))

(defun $fill-sequence-native-cl ()
  (runtime-function-definition '$fill-sequence-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$fill-sequence-native-cl 'miricl-runtime:fill-sequence-values))))

(define-runtime-function $fill-sequence-native (($sequence :nullable-object) ($value :nullable-object) ($start :nullable-object) ($end :nullable-object)) (:nullable-object)
  (:locals ($size i32) ($first i32) ($stop i32) ($count i32) ($offset i32) ($kind i32)
           ($storage :nullable-object))
  #@(local.set $size (call $proper-sequence-length (local.get $sequence)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end)) (then (local.get $size)) (else (call $bounded-index (local.get $end) (local.get $size)))))
  #@(local.set $first (call $bounded-index (local.get $start) (local.get $stop)))
  #@(local.set $count (i32.sub (local.get $stop) (local.get $first)))
  #@(block $scalar
    (br_if $scalar (i32.or (i32.eqz (local.get $count)) (i32.eqz (call $packed-bulk-inert-p))))
    (call $array-region (local.get $sequence) (local.get $first) (local.get $count) (i32.const 1))
    (local.set $kind) (local.set $offset) (local.set $storage)
    (br_if $scalar (ref.is_null (local.get $storage)))
    (if (i32.eqz (local.get $kind))
      (then (array.fill $vector (ref.cast (ref $vector) (local.get $storage)) (local.get $offset)
        (call $checked-vector-value (local.get $value)) (local.get $count)))
      (else (call $packed-fill-region (ref.cast (ref $array-blocks) (local.get $storage)) (local.get $offset) (local.get $count)
      (call $array-kind-scale (local.get $kind)) (call $array-pack-value (local.get $kind) (local.get $value)))))
    (call $clear-values)
    (return (local.get $sequence)))
  #@(call $fill-sequence-native-cl (local.get $sequence) (local.get $value) (call $int (local.get $first)) (call $int (local.get $stop))))

(define-runtime-function $replace-sequence-native
    (($target :nullable-object) ($source :nullable-object) ($start :nullable-object) ($end :nullable-object)
     ($from :nullable-object) ($to :nullable-object)) (:nullable-object)
  (:locals ($length i32) ($first i32) ($stop i32) ($from-index i32) ($to-index i32) ($count i32))
  #@(local.set $length (call $proper-sequence-length (local.get $target)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end))
    (then (local.get $length)) (else (call $bounded-index (local.get $end) (local.get $length)))))
  #@(local.set $first (call $bounded-index (local.get $start) (local.get $stop)))
  #@(local.set $length (call $proper-sequence-length (local.get $source)))
  #@(local.set $to-index (if (result i32) (ref.is_null (local.get $to))
    (then (local.get $length)) (else (call $bounded-index (local.get $to) (local.get $length)))))
  #@(local.set $from-index (call $bounded-index (local.get $from) (local.get $to-index)))
  #@(local.set $count (i32.sub (local.get $stop) (local.get $first)))
  #@(if (i32.gt_u (local.get $count) (i32.sub (local.get $to-index) (local.get $from-index)))
    (then (local.set $count (i32.sub (local.get $to-index) (local.get $from-index)))))
  #@(call $copy-sequence-region (local.get $target) (local.get $source)
    (local.get $first) (local.get $from-index) (local.get $count))
  #@(local.get $target))

(defun $subsequence-native-cl ()
  (runtime-function-definition '$subsequence-native-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$subsequence-native-cl 'miricl-runtime:copy-subsequence-values))))

(define-runtime-function $subsequence-native (($sequence :nullable-object) ($start :nullable-object) ($end :nullable-object) ($new :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($size i32) ($first i32) ($stop i32) ($count i32) ($new-length i32)
           ($storage :nullable-object) ($offset i32) ($kind i32) ($scale i32) ($shift i32)
           ($result :nullable-object))
  #@(local.set $size (call $proper-sequence-length (local.get $sequence)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end)) (then (local.get $size)) (else (call $bounded-index (local.get $end) (local.get $size)))))
  #@(local.set $first (call $bounded-index (local.get $start) (local.get $stop)))
  #@(local.set $count (i32.sub (local.get $stop) (local.get $first)))
  #@(if (local.get $write)
    (then (local.set $new-length (call $proper-sequence-length (local.get $new)))
      (if (i32.lt_u (local.get $new-length) (local.get $count)) (then (local.set $count (local.get $new-length))))
      (call $copy-sequence-region (local.get $sequence) (local.get $new) (local.get $first) (i32.const 0) (local.get $count))
      (return (local.get $new))))
  #@(block $scalar
    (br_if $scalar (i32.eqz (call $packed-bulk-inert-p)))
    (call $array-region (local.get $sequence) (local.get $first) (local.get $count) (i32.const 1))
    (local.set $kind) (local.set $offset) (local.set $storage)
    (br_if $scalar (ref.is_null (local.get $storage)))
    (if (i32.eqz (local.get $kind))
      (then (return (call $reference-slice (ref.cast (ref $vector) (local.get $storage))
        (local.get $offset) (local.get $count)))))
    (local.set $scale (call $array-kind-scale (local.get $kind)))
    (local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
    (br_if $scalar (i32.eqz (call $packed-payload-valid-p (ref.cast (ref $array-blocks) (local.get $storage))
      (local.get $offset) (local.get $count) (local.get $kind) (local.get $shift))))
    ;; Fresh owned storage is private until the copy finishes.
    (local.set $result (call $packed-new (local.get $kind) (local.get $count) (i64x2.splat (i64.const 0))))
    (call $packed-copy-region (call $packed-blocks (local.get $result)) (ref.cast (ref $array-blocks) (local.get $storage))
      (i32.const 0) (local.get $offset) (local.get $count) (local.get $shift))
    (call $clear-values)
    (return (local.get $result)))
  #@(call $subsequence-native-cl (local.get $sequence) (call $int (local.get $first)) (call $int (local.get $stop))))

(defun $case-string-region-cl ()
  (runtime-function-definition '$case-string-region-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$case-string-region-cl 'miricl-runtime:case-string-region-value))))

(define-runtime-function $initialize-case-string-functions () ()
  ;; These private canonical objects preserve the existing primitive contract
  ;; even if user code replaces a global character function binding.
  #@(if (ref.is_null (global.get $case-string-functions))
    (then (global.set $case-string-functions (array.new_fixed $vector 7
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'char-upcase))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'char-downcase))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'unicode-char-upcase))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'unicode-char-downcase))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'alphanumericp))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'subseq))) (ref.null eq) (ref.null eq) (ref.null eq)) (ref.null eq))))))

;; Return the next logical position and the possibly copied string. Each
;; completed block held only selected ASCII lanes and is final. A mixed
;; block resumes with the checked character worker at its first selected lane.
(define-runtime-function $packed-ascii-case-prefix
    (($string :nullable-object) ($first i32) ($stop i32) ($write i32) ($mode i32))
    (:nullable-object i32 i32)
  (:locals ($blocks (ref null $array-blocks)) ($offset i32) ($kind i32)
           ($slot i32) ($chunk i32) ($available i32) ($value v128) ($mapped v128)
           ($flip v128) ($mask v128))
  #@(block $done
    ;; XOR 32 on both sides of uppercasing exchanges the two ASCII letter
    ;; ranges. Other ASCII characters round-trip without modification.
    (local.set $flip (i32x4.splat (i32.shl (i32.and (local.get $mode) (i32.const 1)) (i32.const 5))))
    (loop $resolve
      (br_if $done (i32.eq (local.get $first) (local.get $stop)))
      (call $packed-region (local.get $string) (local.get $first)
        (i32.sub (local.get $stop) (local.get $first)) (i32.const 1))
      (local.set $kind) (local.set $offset) (local.set $blocks)
      (br_if $done (i32.ne (local.get $kind) (i32.const 1)))
      (loop $next
        (local.set $slot (i32.shr_u (local.get $offset) (i32.const 2)))
        (local.set $available (i32.sub (i32.const 4) (i32.and (local.get $offset) (i32.const 3))))
        (local.set $chunk ,(wat-unsigned-min '(local.get $available) '(i32.sub (local.get $stop) (local.get $first))))
        (local.set $mask (if (result v128) (i32.eq (local.get $chunk) (i32.const 4))
          (then (i32x4.splat (i32.const -1)))
          (else (call $packed-fringe-mask (local.get $offset) (local.get $chunk) (i32.const 2)))))
        (local.set $value (array.get $array-blocks (local.get $blocks) (local.get $slot)))
        (br_if $done (v128.any_true (v128.and (local.get $mask)
          (i32x4.gt_u (local.get $value) (i32x4.splat (i32.const 127))))))
        (local.set $mapped (v128.xor (local.get $flip)
          (call $packed-ascii-uppercase (v128.xor (local.get $value) (local.get $flip)))))
        (local.set $mapped (v128.bitselect (local.get $mapped) (local.get $value) (local.get $mask)))
        (if (v128.any_true (v128.xor (local.get $mapped) (local.get $value)))
          (then
            (if (i32.eqz (local.get $write))
              (then
                ;; Validate and copy the whole active result, including its
                ;; unchanged prefix and suffix. Reacquire the new backing.
                (local.set $string (call $subsequence-native (local.get $string) (call $int (i32.const 0))
                  (ref.null eq) (ref.null eq) (i32.const 0)))
                (local.set $write (i32.const 1))
                (br_if $done (i32.eqz (call $packed-bulk-inert-p)))
                (br $resolve)))
            (array.set $array-blocks (local.get $blocks) (local.get $slot) (local.get $mapped))))
        (local.set $offset (i32.add (local.get $offset) (local.get $chunk)))
        (local.set $first (i32.add (local.get $first) (local.get $chunk)))
        (br_if $next (i32.lt_u (local.get $first) (local.get $stop))))))
  #@(local.get $string) #@(local.get $first) #@(local.get $write))

(define-runtime-function $string-case-native
    (($string :nullable-object) ($start :nullable-object) ($end :nullable-object) ($write i32) ($mode i32)) (:nullable-object)
  (:locals ($first i32) ($stop i32) ($length i32) ($offset i32) ($functions (ref $vector)))
  #@(if (local.get $write)
    (then (if (i32.eqz (call $stringp-native (local.get $string)))
      (then (call $type-fail (local.get $string) (call $symbol (i32.const ,(runtime-symbol-id 'string)))
        (i32.const ,(runtime-error-code :expected-designator))))))
    (else (local.set $string (call $string-contents (call $string-designator (local.get $string))))))
  #@(local.set $length (call $array-sequence-length (local.get $string)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end))
    (then (local.get $length)) (else (call $bounded-index (local.get $end) (local.get $length)))))
  #@(local.set $first (call $bounded-index (local.get $start) (local.get $stop)))
  #@(if (i32.and (i32.eqz (i32.and (local.get $mode) (i32.const 2))) (call $packed-bulk-inert-p))
    (then
      (call $packed-ascii-case-prefix (local.get $string) (local.get $first) (local.get $stop) (local.get $write) (local.get $mode))
      (local.set $write) (local.set $first) (local.set $string)
      (if (i32.eq (local.get $first) (local.get $stop)) (then (call $clear-values) (return (local.get $string))))))
  #@(call $initialize-case-string-functions)
  #@(local.set $functions (call $vector-data (global.get $case-string-functions)))
  #@(local.set $offset (i32.shr_u (i32.and (local.get $mode) (i32.const 4)) (i32.const 1)))
  #@(call $case-string-region-cl (local.get $string) (call $int (local.get $first)) (call $int (local.get $stop))
    (array.new_fixed $vector 6
      (call $int (i32.or (local.get $write)
        (i32.or (i32.shl (i32.and (local.get $mode) (i32.const 1)) (i32.const 1))
          (i32.shl (i32.eq (i32.and (local.get $mode) (i32.const 3)) (i32.const 2)) (i32.const 2)))))
      (array.get $vector (local.get $functions) (local.get $offset))
      (array.get $vector (local.get $functions) (i32.add (local.get $offset) (i32.const 1)))
      (array.get $vector (local.get $functions) (i32.const 4))
      (array.get $vector (local.get $functions) (i32.const 5)) (ref.null eq))))

(define-runtime-function $concatenate-apply (($args :nullable-object)) (:nullable-object)
  (wat-arity 1 2147483647)
  (wat-symbol-case #@(call $id (call $car (local.get $args)))
    (list #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id 'list))))))
    ((vector simple-vector) #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id t))))))
    ((string base-string simple-string simple-base-string)
      #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id 'character)))))))
  ;; Compound result types retain the full type and fixed-length checks.
  #@(call $apply ,(clos-library-reference '%concatenate) (local.get $args)))

(define-runtime-function $coerce-native
    (($object :nullable-object) ($type :nullable-object)) (:nullable-object)
  (:locals ($kind i32) ($expanded :nullable-object) ($args :nullable-object)
           ($real :object) ($imaginary :object) ($result :nullable-object))
  ;; Numeric loops should reach the existing correctly rounded conversion
  ;; directly, without interpreting the general sequence/type dispatch.
  (wat-symbol-case #@(call $id (local.get $type))
    ((short-float single-float) #@(local.set $kind (i32.const 3)))
    ((double-float long-float) #@(local.set $kind (i32.const 4)))
    (float
      #@(if (i32.and (i32.ge_u (call $tag (local.get $object)) (i32.const 3))
                     (i32.le_u (call $tag (local.get $object)) (i32.const 4)))
        (then (return (local.get $object))))
      #@(local.set $kind (i32.const 3))))
  #@(if (local.get $kind)
    (then
      (if (i32.eq (call $tag (local.get $object)) (local.get $kind))
        (then (return (local.get $object))))
      (return (call $float (local.get $kind)
        (call $coerce-float (call $real (local.get $object)) (local.get $kind))))))
  ;; Atomic sequence targets use the checked native copying kernel. COERCE
  ;; must retain an object already of the requested type, including list spines
  ;; and specialized or displaced vectors; validate only actual conversions.
  (wat-symbol-case #@(call $id (local.get $type))
    ((list null cons) #@(local.set $kind (i32.const ,(runtime-symbol-id 'list))))
    ((string base-string simple-string simple-base-string) #@(local.set $kind (i32.const ,(runtime-symbol-id 'character))))
    ((vector simple-vector) #@(local.set $kind (i32.const ,(runtime-symbol-id t))))
    ((bit-vector simple-bit-vector) #@(local.set $kind (i32.const ,(runtime-symbol-id 'bit)))))
  #@(if (local.get $kind)
    (then
      (if (call $typep (local.get $object) (local.get $type))
        (then (return (local.get $object))))
      (drop (call $proper-sequence-length (local.get $object)))
      (local.set $result (call $concatenate-native
        (call $cons (local.get $object) (ref.null eq)) (call $symbol (local.get $kind))))
      (if (i32.eqz (call $typep (local.get $result) (local.get $type)))
        (then (call $type-fail (local.get $object) (local.get $type)
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return (local.get $result))))
  #@(local.set $expanded (call $expand-derived-type (local.get $type) (ref.null eq)))
  #@(if (i32.eqz (ref.eq (local.get $type) (local.get $expanded)))
    (then (return (call $coerce-native (local.get $object) (local.get $expanded)))))
  #@(if (i32.eq (call $tag (local.get $type)) (i32.const 23))
    (then (local.set $expanded (call $subtype-class (local.get $type)))
      (if (i32.eqz (ref.is_null (local.get $expanded)))
      (then (return (call $coerce-native (local.get $object)
        (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $expanded)))
          ,(clos-library-reference :name)))))))))
  ;; Expanded DEFTYPEs may spell a float format with interval bounds rather
  ;; than its atomic name. Convert in that format and retain the bounds check.
  (wat-symbol-case #@(call $operator (local.get $type))
    ((float short-float single-float double-float long-float)
      #@(if (call $typep (local.get $object) (local.get $type)) (then (return (local.get $object))))
      #@(local.set $result (call $coerce-native (local.get $object) (call $car (local.get $type))))
      #@(if (i32.eqz (call $typep (local.get $result) (local.get $type)))
        (then (call $type-fail (local.get $object) (local.get $type)
          (i32.const ,(runtime-error-code :expected-designator)))))
      #@(return (local.get $result))))
  #@(if (i32.eq (call $operator (local.get $type)) (i32.const ,(runtime-symbol-id 'complex)))
    (then
      (local.set $args (call $cdr (local.get $type)))
      (call $arity (local.get $args) (i32.const 0) (i32.const 1))
      (if (call $typep (local.get $object) (local.get $type)) (then (return (local.get $object))))
      (local.set $real (call $part (call $number (local.get $object)) (i32.const 0)))
      (local.set $imaginary (if (result (ref eq)) (i32.eq (call $tag (local.get $object)) (i32.const 5))
        (then (call $part (ref.as_non_null (local.get $object)) (i32.const 1)))
        (else (call $int (i32.const 0)))))
      (local.set $expanded (call $symbol (i32.const ,(runtime-symbol-id 'real))))
      (if (i32.eqz (ref.is_null (local.get $args)))
        (then (if (i32.ne (call $id (call $car (local.get $args))) (i32.const ,(runtime-symbol-id '*)))
          (then (local.set $expanded (call $upgraded-complex-part-type
            (call $car (local.get $args)) (ref.null eq)))))))
      (if (ref.is_null (local.get $expanded))
        (then (call $type-fail (local.get $object) (local.get $type)
          (i32.const ,(runtime-error-code :expected-designator)))))
      (local.set $real (ref.as_non_null (call $coerce-native (local.get $real) (local.get $expanded))))
      (local.set $imaginary (ref.as_non_null (call $coerce-native (local.get $imaginary) (local.get $expanded))))
      (return (call $complex (local.get $real) (local.get $imaginary)))))
  #@(call $apply ,(clos-library-reference '%coerce)
    (call $cons (local.get $object) (call $cons (local.get $type) (ref.null eq)))))

(define-runtime-function $sequence-construction-primitive (($args :nullable-object)) (:nullable-object)
  (:locals ($op i32))
  (wat-arity 1 2147483647)
  #@(local.set $op (call $sequence-index (call $car (local.get $args))))
  #@(local.set $args (call $cdr (local.get $args)))
  #@(if (i32.eq (local.get $op) (i32.const 0))
    (then ,(wat-arity 3)
      (return (call $make-string-native ,(list-operation-argument 0) ,(list-operation-argument 1)
        (i32.eqz (ref.is_null ,(list-operation-argument 2)))))))
  #@(if (i32.eq (local.get $op) (i32.const 1))
    (then ,(wat-arity 3)
      (return (call $subsequence-native ,(list-operation-argument 0) ,(list-operation-argument 1)
        ,(list-operation-argument 2) (ref.null eq) (i32.const 0)))))
  #@(if (i32.eq (local.get $op) (i32.const 2))
    (then ,(wat-arity 4)
      (return (call $subsequence-native ,(list-operation-argument 1) ,(list-operation-argument 2)
        ,(list-operation-argument 3) ,(list-operation-argument 0) (i32.const 1)))))
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then ,(wat-arity 2)
      (return (call $concatenate-native ,(list-operation-argument 1) ,(list-operation-argument 0)))))
  #@(if (i32.eq (local.get $op) (i32.const 4))
    (then ,(wat-arity 1) (return (call $string-designator ,(list-operation-argument 0)))))
  #@(if (i32.eq (local.get $op) (i32.const 5))
    (then ,(wat-arity 5)
      (return (call $string-case-native ,(list-operation-argument 0) ,(list-operation-argument 1)
        ,(list-operation-argument 2) (i32.eqz (ref.is_null ,(list-operation-argument 3)))
        (call $sequence-index ,(list-operation-argument 4))))))
  #@(if (i32.eq (local.get $op) (i32.const 6))
    (then ,(wat-arity 2)
      (return (call $make-vector-native ,(list-operation-argument 0) ,(list-operation-argument 1)))))
  #@(if (i32.eq (local.get $op) (i32.const 7))
    (then ,(wat-arity 4)
      (return (call $fill-sequence-native ,(list-operation-argument 0) ,(list-operation-argument 1)
        ,(list-operation-argument 2) ,(list-operation-argument 3)))))
  #@(if (i32.eq (local.get $op) (i32.const 8))
    (then ,(wat-arity 6)
      (return (call $replace-sequence-native ,(list-operation-argument 0) ,(list-operation-argument 1)
        ,(list-operation-argument 2) ,(list-operation-argument 3)
        ,(list-operation-argument 4) ,(list-operation-argument 5)))))
  (wat-fail :unsupported)
  #@(ref.null eq))

(define-runtime-section sequence-construction-runtime-wat ()
  #@(global $case-string-functions (mut (ref null eq)) (ref.null eq))
  ($proper-sequence-length) ($sequence-character-fold-function) ($sequence-character-scan-cl) ($sequence-character-scan) ($list-cursor-buffer) ($sequence-list-buffer) ($make-string-native) ($concatenate-native-cl) ($concatenate-native)
  ($copy-sequence-region-cl) ($try-array-copy-region) ($copy-packed-segment) ($copy-sequence-region)
  ($fill-sequence-native-cl) ($fill-sequence-native) ($replace-sequence-native)
  ($subsequence-native-cl) ($subsequence-native) ($case-string-region-cl) ($initialize-case-string-functions) ($packed-ascii-case-prefix) ($string-case-native) ($concatenate-apply) ($coerce-native) ($sequence-construction-primitive))
