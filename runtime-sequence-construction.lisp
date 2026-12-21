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

(define-runtime-function $sequence-list-buffer (($cursor :nullable-object) ($count i32)) ((ref $vector))
  (:locals ($buffer (ref $vector)))
  #@(local.set $buffer (call $vector-allocate (local.get $count)))
  #@(call $copy-list-segment (local.get $buffer) (local.get $cursor) (i32.const 0) (local.get $count) (i32.const 1))
  #@(local.get $buffer))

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

;; DATA is a private result with room for COUNT elements at FIRST. Keep
;; only the next cursor across service. Store either the live elements of
;; a complete list or cursors for a bounded slice without reading its CARs.
(define-runtime-function $copy-list-segment
    (($data :object) ($cursor :nullable-object) ($first i32) ($count i32) ($cells i32)) ()
  (:locals ($strip i32) ($left i32) ($cell (ref $cons)) ($item :nullable-object))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $count)))
    (local.set $strip (call $unit-strip-limit (local.get $count)))
    (local.set $left (local.get $strip))
    (loop $copy
      (if (i32.eqz (ref.test (ref $cons) (local.get $cursor)))
        (then (call $list-type-error (call $checked-vector-value (local.get $cursor))
          (i32.const ,(runtime-symbol-id 'cons)))))
      (local.set $cell (ref.cast (ref $cons) (local.get $cursor)))
      (local.set $item (if (result (ref null eq)) (local.get $cells)
        (then (local.get $cell))
        (else (call $checked-vector-value (struct.get $cons $car (local.get $cell))))))
      (if (ref.test (ref $vector) (local.get $data))
        (then (array.set $vector (ref.cast (ref $vector) (local.get $data))
          (local.get $first) (local.get $item)))
        (else (drop (call $array-raw-element (local.get $data) (local.get $first)
          (local.get $item) (i32.const 1)))))
      (local.set $cursor (struct.get $cons $cdr (local.get $cell)))
      (local.set $first (i32.add (local.get $first) (i32.const 1)))
      (br_if $copy (local.tee $left (i32.sub (local.get $left) (i32.const 1)))))
    (local.set $count (i32.sub (local.get $count) (local.get $strip)))
    (call $sequence-strip-complete (local.get $strip) (i32.const 1))
    (br $next)))
  #@(if (i32.eqz (i32.or (local.get $cells) (ref.is_null (local.get $cursor))))
    (then (call $list-type-error (call $checked-vector-value (local.get $cursor))
      (i32.const ,(runtime-symbol-id 'null))))))

(define-runtime-function $list-vector
    (($items :nullable-object) ($element-type :nullable-object)) (:nullable-object)
  (:locals ($length :nullable-object) ($size i32) ($data :object))
  ;; The public counter services long list walks and detects dotted tails
  ;; and cycles. Enforce the dimension bound before allocating any storage.
  #@(local.set $length (call $public-list-length (local.get $items)))
  #@(if (ref.is_null (local.get $length)) (then (call $list-cycle-error (local.get $items))))
  #@(local.set $size (call $natural-count (local.get $length)))
  (wat-fail-when #@(i32.gt_u (local.get $size) (i32.const 536870910)) :allocation)
  #@(local.set $data (if (result (ref eq))
    (ref.eq (local.get $element-type) (call $symbol (i32.const ,(runtime-symbol-id t))))
    (then (call $vector-allocate (local.get $size)))
    (else (ref.as_non_null (call $make-array-native (local.get $length) (call $upgraded-array-kind (local.get $element-type))
      (ref.null eq) (ref.null eq) (i32.const 0) (i32.const 0)
      (ref.null eq) (ref.null eq) (ref.null eq) (local.get $element-type))))))
  #@(call $copy-list-segment (local.get $data) (local.get $items) (i32.const 0) (local.get $size) (i32.const 0))
  #@(call $clear-values)
  #@(local.get $data))

;; Delay constructing a one-slot argument list until the general kernel
;; needs it. COERCE identity and final result TYPEP remain outside.
(define-runtime-function $convert-one-sequence
    (($input :nullable-object) ($element-type :nullable-object)) (:nullable-object)
  #@(if (ref.eq (local.get $element-type) (call $symbol (i32.const ,(runtime-symbol-id 'list))))
    (then
      (if (ref.test (ref $vector) (local.get $input))
        (then (return_call $vector-list (call $vector-data (local.get $input))))))
    (else
      (if (ref.test (ref null $cons) (local.get $input))
        (then (return_call $list-vector (local.get $input) (local.get $element-type))))))
  #@(drop (call $proper-sequence-length (local.get $input)))
  #@(call $concatenate-native-cl (call $cons (local.get $input) (ref.null eq)) (local.get $element-type)))

(define-runtime-function $concatenate-native (($sequences :nullable-object) ($element-type :nullable-object)) (:nullable-object)
  #@(call $check-apply-list (local.get $sequences))
  #@(if (i32.and (ref.test (ref $cons) (local.get $sequences))
                 (ref.is_null (call $cdr (local.get $sequences))))
    (then (return_call $convert-one-sequence (call $car (local.get $sequences)) (local.get $element-type))))
  ;; The outer argument spine may be borrowed from APPLY. Freeze it while
  ;; CHECK-APPLY-LIST is still authoritative, before LENGTH can service.
  #@(call $concatenate-native-cl (call $copy-checked-spine (local.get $sequences)) (local.get $element-type)))

(defun $copy-sequence-region-cl ()
  (runtime-function-definition '$copy-sequence-region-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-sequence-region-cl 'miricl-runtime:copy-sequence-values))))

;; A unit is an element visit. Copying reserves two visits per element
;; (validation and movement). A denied grant can deliver an interrupt, so
;; callers resolve all live storage only after this function returns.
(define-runtime-function $sequence-strip-limit (($count i32) ($cost i32)) (i32)
  (:locals ($units i32))
  #@(if (global.get $debug-evaluating) (then (return (i32.const 0))))
  #@(if (call $packed-bulk-inert-p) (then (return (local.get $count))))
  #@(local.set $units (call $native-work-limit (i32.const 2048)))
  #@(if (i32.lt_u (local.get $units) (local.get $cost))
    (then (call $thread-checkpoint)
      (if (global.get $debug-evaluating) (then (return (i32.const 0))))
      (local.set $units (call $native-work-limit (i32.const 2048)))))
  #@(local.set $units (i32.div_u (local.get $units) (local.get $cost)))
  #@(select (local.get $count) (local.get $units) (i32.lt_u (local.get $count) (local.get $units))))

(define-runtime-function $sequence-strip-complete (($count i32) ($cost i32)) ()
  ;; A probe may reach EOF before consuming any work. The native boundary
  ;; accepts positive debits only.
  #@(if (i32.eqz (local.get $count)) (then (return)))
  ;; Inert execution can consume a whole region in one step. Test before
  ;; multiplying so even a maximum-size region cannot wrap the unit count.
  #@(if (i32.le_u (local.get $count) (i32.div_u (i32.const 2048) (local.get $cost)))
    (then (call $native-work-complete (i32.mul (local.get $count) (local.get $cost))))))

;; A caller with a checked scalar step can keep progressing under DEBUG.
(define-runtime-function $unit-strip-limit (($count i32)) (i32)
  (:locals ($grant i32))
  #@(local.set $grant (call $sequence-strip-limit (local.get $count) (i32.const 1)))
  #@(if (i32.eqz (local.get $grant)) (then (call $thread-checkpoint) (return (i32.const 1))))
  #@(local.get $grant))

(define-runtime-function $copy-array-strip
    (($target :nullable-object) ($source :nullable-object) ($first i32) ($from i32)
     ($count i32) ($active i32)) (i32)
  (:locals ($target-data :nullable-object) ($source-data :nullable-object)
           ($kind i32) ($source-kind i32) ($shift i32))
  #@(block $miss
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

;; Only a private source or destination may be passed here. The completed
;; prefix is authoritative if subsequent servicing changes a view or enables
;; debugging. Neither a backing pointer nor a checked offset crosses service.
(define-runtime-function $copy-array-strips
    (($target :nullable-object) ($source :nullable-object) ($first i32) ($from i32)
     ($count i32) ($active i32)) (i32)
  (:locals ($done i32) ($strip i32))
  #@(block $stop (loop $next
    (br_if $stop (i32.eq (local.get $done) (local.get $count)))
    (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $count) (local.get $done)) (i32.const 2)))
    (br_if $stop (i32.eqz (local.get $strip)))
    (br_if $stop (i32.eqz (call $copy-array-strip (local.get $target) (local.get $source)
      (i32.add (local.get $first) (local.get $done)) (i32.add (local.get $from) (local.get $done))
      (local.get $strip) (local.get $active))))
    (local.set $done (i32.add (local.get $done) (local.get $strip)))
    (call $sequence-strip-complete (local.get $strip) (i32.const 2))
    (br $next)))
  #@(local.get $done))

(define-runtime-function $try-array-slice
    (($source :nullable-object) ($from i32) ($count i32) ($active i32)) (:nullable-object)
  (:locals ($storage :nullable-object) ($kind i32) ($result :object))
  #@(if (global.get $debug-evaluating) (then (return (ref.null eq))))
  #@(call $thread-checkpoint)
  #@(call $array-region (local.get $source) (local.get $from) (local.get $count) (local.get $active))
  #@(local.set $kind) #@(drop) #@(local.set $storage)
  #@(if (ref.is_null (local.get $storage)) (then (return (ref.null eq))))
  #@(local.set $result (if (result (ref eq)) (local.get $kind)
    (then (call $packed-new (local.get $kind) (local.get $count) (i64x2.splat (i64.const 0))))
    (else (call $vector-allocate (local.get $count)))))
  #@(if (i32.ne (local.get $count) (call $copy-array-strips (local.get $result) (local.get $source)
      (i32.const 0) (local.get $from) (local.get $count) (local.get $active)))
    (then (return (ref.null eq))))
  #@(local.get $result))

(define-runtime-function $try-array-copy-region
    (($target :nullable-object) ($source :nullable-object) ($first i32) ($from i32)
     ($count i32) ($active i32)) (i32)
  (:locals ($strip i32) ($kind i32) ($storage :nullable-object) ($snapshot :nullable-object)
           ($value :nullable-object))
  #@(if (i32.eqz (local.get $count)) (then (return (i32.const 0))))
  #@(local.set $strip (call $sequence-strip-limit (local.get $count) (i32.const 2)))
  #@(if (i32.eqz (local.get $strip)) (then (return (i32.const 0))))
  #@(if (i32.eq (local.get $strip) (local.get $count))
    (then
      (if (i32.eqz (call $copy-array-strip (local.get $target) (local.get $source) (local.get $first)
          (local.get $from) (local.get $count) (local.get $active))) (then (return (i32.const 0))))
      (call $sequence-strip-complete (local.get $count) (i32.const 2))
      (return (i32.const 1))))
  ;; Validate and gather the whole source before exposing any destination
  ;; writes. A compact snapshot also preserves overlap across strip boundaries.
  #@(call $array-region (local.get $target) (local.get $first) (local.get $count) (local.get $active))
  #@(local.set $kind) #@(drop) #@(local.set $storage)
  #@(if (i32.or (ref.is_null (local.get $storage))
    (i32.ne (local.get $kind) (call $array-kind (local.get $source)))) (then (return (i32.const 0))))
  #@(local.set $snapshot (call $try-array-slice (local.get $source) (local.get $from) (local.get $count) (local.get $active)))
  #@(if (ref.is_null (local.get $snapshot)) (then (return (i32.const 0))))
  #@(local.set $strip (call $copy-array-strips (local.get $target) (local.get $snapshot)
    (local.get $first) (i32.const 0) (local.get $count) (local.get $active)))
  ;; A live target may now require the deep displacement resolver. Finish
  ;; from the snapshot at the next unwritten position, checking each store.
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $strip) (local.get $count)))
    (call $thread-checkpoint)
    (local.set $value (call $array-raw-element (local.get $snapshot) (local.get $strip) (ref.null eq) (i32.const 0)))
    (if (local.get $active)
      (then (drop (call $elt-element (local.get $target) (call $int (i32.add (local.get $first) (local.get $strip)))
        (local.get $value) (i32.const 1))))
      (else (drop (call $array-raw-element (local.get $target) (i32.add (local.get $first) (local.get $strip))
        (local.get $value) (i32.const 1)))))
    (local.set $strip (i32.add (local.get $strip) (i32.const 1)))
    (br $next)))
  #@(i32.const 1))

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
  ;; The sealed kernel passes a private non-list result. Both indices are
  ;; bounded by #x1ffffffe and their sum fits before the physical check.
  #@(if (ref.test (ref $cons) (local.get $source))
    (then
      ,(wat-fail-when #@(i32.gt_u (i32.add (local.get $start) (local.get $length))
        (call $proper-sequence-length (local.get $target))) :malformed-form)
      (call $copy-list-segment (ref.as_non_null (local.get $target)) (local.get $source)
        (local.get $start) (local.get $length) (i32.const 0))
      (return (call $symbol (i32.const ,(runtime-symbol-id t))))))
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
  #@(block $scalar (loop $next
    (br_if $scalar (i32.eq (local.get $first) (local.get $stop)))
    (local.set $count (call $sequence-strip-limit (i32.sub (local.get $stop) (local.get $first)) (i32.const 1)))
    (br_if $scalar (i32.eqz (local.get $count)))
    (call $array-region (local.get $sequence) (local.get $first) (local.get $count) (i32.const 1))
    (local.set $kind) (local.set $offset) (local.set $storage)
    (br_if $scalar (ref.is_null (local.get $storage)))
    (if (i32.eqz (local.get $kind))
      (then (array.fill $vector (ref.cast (ref $vector) (local.get $storage)) (local.get $offset)
        (call $checked-vector-value (local.get $value)) (local.get $count)))
      (else (call $packed-fill-region (ref.cast (ref $array-blocks) (local.get $storage)) (local.get $offset) (local.get $count)
        (call $array-kind-scale (local.get $kind)) (call $array-pack-value (local.get $kind) (local.get $value)))))
    (local.set $first (i32.add (local.get $first) (local.get $count)))
    (call $sequence-strip-complete (local.get $count) (i32.const 1))
    (br_if $next (i32.lt_u (local.get $first) (local.get $stop)))
    (call $clear-values)
    (return (local.get $sequence))))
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
  #@(local.set $result (call $try-array-slice (local.get $sequence) (local.get $first) (local.get $count) (i32.const 1)))
  #@(if (i32.eqz (ref.is_null (local.get $result))) (then (call $clear-values) (return (local.get $result))))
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

;; On a changed block in a read-only scan, stop before committing it and
;; request a private copy. The caller settles this strip before copying.
(define-runtime-function $packed-ascii-case-prefix
    (($string :nullable-object) ($first i32) ($stop i32) ($write i32) ($mode i32) ($word i32))
    (i32 i32 i32)
  (:locals ($blocks (ref null $array-blocks)) ($offset i32) ($kind i32)
           ($slot i32) ($chunk i32) ($available i32) ($value v128) ($mapped v128)
           ($flip v128) ($mask v128) ($alnum v128) ($prior v128) ($upper v128) ($copy i32))
  #@(block $done
    (call $packed-region (local.get $string) (local.get $first)
      (i32.sub (local.get $stop) (local.get $first)) (i32.const 1))
    (local.set $kind) (local.set $offset) (local.set $blocks)
    (br_if $done (i32.ne (local.get $kind) (i32.const 1)))
    (local.set $flip (i32x4.splat (i32.shl (i32.and (local.get $mode) (i32.const 1)) (i32.const 5))))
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
      (if (i32.and (local.get $mode) (i32.const 2))
        (then
          (local.set $upper (call $packed-ascii-uppercase (local.get $value)))
          (local.set $alnum (v128.or
            (i32x4.lt_u (i32x4.sub (local.get $upper) (i32x4.splat (i32.const 65))) (i32x4.splat (i32.const 26)))
            (i32x4.lt_u (i32x4.sub (local.get $value) (i32x4.splat (i32.const 48))) (i32x4.splat (i32.const 10)))))
          ;; A lane starts a word exactly when its previous character was
          ;; not alphanumeric. The first selected lane inherits WORD.
          (local.set $prior (v128.bitselect (i32x4.splat (i32.sub (i32.const 0) (local.get $word)))
            (i8x16.shuffle 0 1 2 3 0 1 2 3 4 5 6 7 8 9 10 11 (local.get $alnum) (local.get $alnum))
            (call $packed-fringe-mask (local.get $offset) (i32.const 1) (i32.const 2))))
          (local.set $mapped (v128.bitselect
            (v128.xor (i32x4.splat (i32.const 32))
              (call $packed-ascii-uppercase (v128.xor (i32x4.splat (i32.const 32)) (local.get $value))))
            (local.get $upper) (local.get $prior))))
        (else (local.set $mapped (v128.xor (local.get $flip)
          (call $packed-ascii-uppercase (v128.xor (local.get $value) (local.get $flip)))))))
      (local.set $mapped (v128.bitselect (local.get $mapped) (local.get $value) (local.get $mask)))
      (if (v128.any_true (v128.xor (local.get $mapped) (local.get $value)))
        (then
          (if (i32.eqz (local.get $write)) (then (local.set $copy (i32.const 1)) (br $done)))
          (array.set $array-blocks (local.get $blocks) (local.get $slot) (local.get $mapped))))
      (local.set $offset (i32.add (local.get $offset) (local.get $chunk)))
      (local.set $first (i32.add (local.get $first) (local.get $chunk)))
      (if (i32.and (local.get $mode) (i32.const 2))
        (then (local.set $word (i32.and (i32.const 1) (i32.shr_u (i32x4.bitmask (local.get $alnum))
          (i32.and (i32.sub (local.get $offset) (i32.const 1)) (i32.const 3)))))))
      (br_if $next (i32.lt_u (local.get $first) (local.get $stop)))))
  #@(local.get $first) #@(local.get $word) #@(local.get $copy))

(define-runtime-function $string-case-native
    (($string :nullable-object) ($start :nullable-object) ($end :nullable-object) ($write i32) ($mode i32)) (:nullable-object)
  (:locals ($first i32) ($stop i32) ($length i32) ($offset i32) ($functions (ref $vector))
           ($word i32) ($limit i32) ($start-index i32) ($copy i32))
  #@(if (local.get $write)
    (then (if (i32.eqz (call $stringp-native (local.get $string)))
      (then (call $type-fail (local.get $string) (call $symbol (i32.const ,(runtime-symbol-id 'string)))
        (i32.const ,(runtime-error-code :expected-designator))))))
    (else (local.set $string (call $string-contents (call $string-designator (local.get $string))))))
  #@(local.set $length (call $array-sequence-length (local.get $string)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end))
    (then (local.get $length)) (else (call $bounded-index (local.get $end) (local.get $length)))))
  #@(local.set $first (call $bounded-index (local.get $start) (local.get $stop)))
  #@(block $scalar (loop $strip
    (if (i32.eq (local.get $first) (local.get $stop)) (then (call $clear-values) (return (local.get $string))))
    (local.set $limit (call $sequence-strip-limit (i32.sub (local.get $stop) (local.get $first)) (i32.const 1)))
    (br_if $scalar (i32.eqz (local.get $limit)))
    (local.set $start-index (local.get $first))
    (local.set $limit (i32.add (local.get $first) (local.get $limit)))
    (call $packed-ascii-case-prefix (local.get $string) (local.get $first) (local.get $limit)
      (local.get $write) (local.get $mode) (local.get $word))
    (local.set $copy) (local.set $word) (local.set $first)
    (if (i32.ne (local.get $first) (local.get $start-index))
      (then (call $sequence-strip-complete (i32.sub (local.get $first) (local.get $start-index)) (i32.const 1))))
    (if (local.get $copy)
      (then
        (local.set $string (call $subsequence-native (local.get $string) (call $int (i32.const 0))
          (ref.null eq) (ref.null eq) (i32.const 0)))
        (local.set $write (i32.const 1))
        (br $strip)))
    (br_if $strip (i32.eq (local.get $first) (local.get $limit)))))
  #@(call $initialize-case-string-functions)
  #@(local.set $functions (call $vector-data (global.get $case-string-functions)))
  #@(local.set $offset (i32.shr_u (i32.and (local.get $mode) (i32.const 4)) (i32.const 1)))
  #@(call $case-string-region-cl (local.get $string) (call $int (local.get $first)) (call $int (local.get $stop))
    (array.new_fixed $vector 6
      (call $int (i32.or (i32.or (local.get $write) (i32.shl (local.get $word) (i32.const 3)))
        (i32.or (i32.shl (i32.and (local.get $mode) (i32.const 1)) (i32.const 1))
          (i32.shl (i32.eq (i32.and (local.get $mode) (i32.const 3)) (i32.const 2)) (i32.const 2)))))
      (array.get $vector (local.get $functions) (local.get $offset))
      (array.get $vector (local.get $functions) (i32.add (local.get $offset) (i32.const 1)))
      (array.get $vector (local.get $functions) (i32.const 4))
      (array.get $vector (local.get $functions) (i32.const 5)) (ref.null eq))))

(define-runtime-function $concatenate-apply (($args :nullable-object)) (:nullable-object)
  (:locals ($type-id i32))
  (wat-arity 1 2147483647)
  #@(local.set $type-id (call $id (call $car (local.get $args))))
  (wat-symbol-case #@(local.get $type-id)
    (list #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id 'list))))))
    ((vector simple-vector) #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id t))))))
    ((string base-string simple-string simple-base-string)
      #@(return (call $concatenate-native (call $cdr (local.get $args)) (call $symbol (i32.const ,(runtime-symbol-id 'character)))))))
  ;; Compound result types retain the full type and fixed-length checks.
  #@(call $apply ,(clos-library-reference '%concatenate) (local.get $args)))

(define-runtime-function $coerce-native
    (($object :nullable-object) ($type :nullable-object) ($ieee i32)) (:nullable-object)
  (:locals ($type-id i32) ($kind i32) ($expanded :nullable-object) ($args :nullable-object)
           ($real :object) ($imaginary :object) ($result :nullable-object))
  ;; Numeric loops should reach the existing correctly rounded conversion
  ;; directly, without interpreting the general sequence/type dispatch.
  #@(local.set $type-id (call $id (local.get $type)))
  (wat-symbol-case #@(local.get $type-id)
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
        (call $coerce-float-mode (call $real (local.get $object)) (local.get $kind) (local.get $ieee))))))
  ;; Atomic sequence targets use the checked native copying kernel. COERCE
  ;; must retain an object already of the requested type, including list spines
  ;; and specialized or displaced vectors; validate only actual conversions.
  (wat-symbol-case #@(local.get $type-id)
    ((list null cons) #@(local.set $kind (i32.const ,(runtime-symbol-id 'list))))
    ((string base-string simple-string simple-base-string) #@(local.set $kind (i32.const ,(runtime-symbol-id 'character))))
    ((vector simple-vector) #@(local.set $kind (i32.const ,(runtime-symbol-id t))))
    ((bit-vector simple-bit-vector) #@(local.set $kind (i32.const ,(runtime-symbol-id 'bit)))))
  #@(if (local.get $kind)
    (then
      (if (call $typep (local.get $object) (local.get $type))
        (then (return (local.get $object))))
      (local.set $result (call $convert-one-sequence (local.get $object) (call $symbol (local.get $kind))))
      (if (i32.eqz (call $typep (local.get $result) (local.get $type)))
        (then (call $type-fail (local.get $object) (local.get $type)
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return (local.get $result))))
  #@(local.set $expanded (call $expand-derived-type (local.get $type) (ref.null eq)))
  #@(if (i32.eqz (ref.eq (local.get $type) (local.get $expanded)))
    (then (return (call $coerce-native (local.get $object) (local.get $expanded) (local.get $ieee)))))
  #@(if (i32.eq (call $tag (local.get $type)) (i32.const 23))
    (then (local.set $expanded (call $subtype-class (local.get $type)))
      (if (i32.eqz (ref.is_null (local.get $expanded)))
      (then (return (call $coerce-native (local.get $object)
        (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $expanded)))
          ,(clos-library-reference :name))) (local.get $ieee)))))))
  ;; Expanded DEFTYPEs may spell a float format with interval bounds rather
  ;; than its atomic name. Convert in that format and retain the bounds check.
  #@(local.set $type-id (call $operator (local.get $type)))
  (wat-symbol-case #@(local.get $type-id)
    ((float short-float single-float double-float long-float)
      #@(if (call $typep (local.get $object) (local.get $type)) (then (return (local.get $object))))
      #@(local.set $result (call $coerce-native (local.get $object) (call $car (local.get $type)) (local.get $ieee)))
      #@(if (i32.eqz (call $typep (local.get $result) (local.get $type)))
        (then (call $type-fail (local.get $object) (local.get $type)
          (i32.const ,(runtime-error-code :expected-designator)))))
      #@(return (local.get $result))))
  #@(if (i32.eq (local.get $type-id) (i32.const ,(runtime-symbol-id 'complex)))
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
      (local.set $real (ref.as_non_null (call $coerce-native (local.get $real) (local.get $expanded) (local.get $ieee))))
      (local.set $imaginary (ref.as_non_null (call $coerce-native (local.get $imaginary) (local.get $expanded) (local.get $ieee))))
      (return (call $complex-mode (local.get $real) (local.get $imaginary) (local.get $ieee)))))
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
  ($proper-sequence-length) ($sequence-character-fold-function) ($sequence-character-scan-cl) ($sequence-character-scan) ($sequence-list-buffer) ($make-string-native) ($concatenate-native-cl)
  ($copy-list-segment) ($list-vector) ($convert-one-sequence) ($concatenate-native)
  ($copy-sequence-region-cl) ($sequence-strip-limit) ($sequence-strip-complete) ($unit-strip-limit) ($copy-array-strip)
  ($copy-array-strips) ($try-array-slice) ($try-array-copy-region) ($copy-packed-segment) ($copy-sequence-region)
  ($fill-sequence-native-cl) ($fill-sequence-native) ($replace-sequence-native)
  ($subsequence-native-cl) ($subsequence-native) ($case-string-region-cl) ($initialize-case-string-functions) ($packed-ascii-case-prefix) ($string-case-native) ($concatenate-apply) ($coerce-native) ($sequence-construction-primitive))
