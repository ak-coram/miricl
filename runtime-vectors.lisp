(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $vector-length (($data (ref $vector))) (i32)
  #@(i32.sub (array.len (local.get $data)) (i32.const 1)))

(define-runtime-function $vector-data (($x (ref null any))) ((ref $vector))
  (:locals ($data (ref $vector)))
  #@(block $invalid (result (ref null any))
    (local.set $data (br_on_cast_fail $invalid (ref null any) (ref $vector) (local.get $x)))
    (if (i32.ge_s (call $vector-shape-length (local.get $data)) (i32.const 0))
      (then (return (local.get $data))))
    (ref.null any))
  #@(drop)
  (wat-fail :malformed-form)
  #@(unreachable))

(define-runtime-function $vector-allocate (($size i32)) ((ref $vector))
  (wat-fail-when #@(i32.gt_u (local.get $size) (i32.const 536870910)) :allocation)
  #@(array.new_default $vector (i32.add (local.get $size) (i32.const 1))))

(define-runtime-function $vector-filled (($initial :nullable-object) ($size i32)) ((ref $vector))
  (:locals ($result (ref $vector)))
  #@(local.set $result (call $vector-allocate (local.get $size)))
  #@(if (i32.eqz (ref.is_null (local.get $initial)))
    (then (array.fill $vector (local.get $result) (i32.const 0) (local.get $initial) (local.get $size))))
  #@(local.get $result))

(define-runtime-function $make-vector-native (($size :nullable-object) ($initial :nullable-object)) (:object)
  #@(call $vector-filled (local.get $initial)
    (call $bounded-index (local.get $size) (i32.const 536870910))))

(define-runtime-function $vector-from-list (($list :nullable-object) ($length i32)) (:object)
  (wat-fail-when #@(i32.gt_u (local.get $length) (i32.const 536870910)) :allocation)
  #@(ref.as_non_null (call $fill-vector-from-list
    (call $vector-allocate (local.get $length)) (local.get $list))))

(defun $fill-vector-from-list ()
  (runtime-function-definition '$fill-vector-from-list
    (wat-fragment (miricl-cross:runtime-kernel-wat '$fill-vector-from-list 'miricl-runtime:fill-vector-from-list))))

(defun $vector-list ()
  (runtime-function-definition '$vector-list
    (wat-fragment (miricl-cross:runtime-kernel-wat '$vector-list 'miricl-runtime:vector-list-copy))))

(defun $vector-slice-cl ()
  (runtime-function-definition '$vector-slice-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$vector-slice-cl 'miricl-runtime:slice-simple-vector))))

;; FIRST, FROM and COUNT already fit the checked backing vectors. Validate
;; every selected source slot before any reference becomes visible in TARGET.
(define-runtime-function $copy-reference-region
    (($target (ref $vector)) ($source (ref $vector)) ($first i32) ($from i32) ($count i32)) ()
  (:locals ($index i32) ($stop i32))
  #@(local.set $index (local.get $from))
  #@(local.set $stop (i32.add (local.get $from) (local.get $count)))
  #@(block $valid (loop $next
    (br_if $valid (i32.eq (local.get $index) (local.get $stop)))
    (drop (call $checked-vector-value (array.get $vector (local.get $source) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (br $next)))
  #@(array.copy $vector $vector (local.get $target) (local.get $first)
    (local.get $source) (local.get $from) (local.get $count)))

(define-runtime-function $reference-slice (($source (ref $vector)) ($first i32) ($count i32)) (:object)
  (:locals ($result (ref $vector)))
  #@(local.set $result (call $vector-allocate (local.get $count)))
  #@(call $copy-reference-region (local.get $result) (local.get $source) (i32.const 0)
    (local.get $first) (local.get $count))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $vector-slice (($vector :nullable-object) ($first i32) ($count i32)) (:object)
  (:locals ($data (ref $vector)) ($length i32))
  #@(if (call $packed-bulk-inert-p)
    (then
      (local.set $data (call $vector-data (local.get $vector)))
      (local.set $length (call $vector-length (local.get $data)))
      (if (i32.and (i32.le_u (local.get $first) (local.get $length))
        (i32.le_u (local.get $count) (i32.sub (local.get $length) (local.get $first))))
        (then (return_call $reference-slice (local.get $data) (local.get $first) (local.get $count))))))
  #@(ref.as_non_null (call $vector-slice-cl (local.get $vector) (call $int (local.get $first)) (call $int (local.get $count)))))

(define-runtime-function $vector-reverse (($vector :nullable-object) ($write i32)) (:nullable-object)
  #@(if (i32.eqz (local.get $write))
    (then (local.set $vector (call $vector-slice (local.get $vector) (i32.const 0)
      (call $vector-length (call $vector-data (local.get $vector)))))))
  #@(call $vector-reverse-in-place (local.get $vector)))

(defun $vector-reverse-in-place ()
  (runtime-function-definition '$vector-reverse-in-place
    (wat-fragment (miricl-cross:runtime-kernel-wat '$vector-reverse-in-place 'miricl-runtime:reverse-simple-vector-in-place))))

(define-runtime-function $vector-checked-data-length (($value (ref null any))) ((ref $vector) i32)
  (:locals ($data (ref $vector)) ($length i32))
  #@(block $wrong-type (result (ref null any))
    (local.set $data (br_on_cast_fail $wrong-type (ref null any) (ref $vector) (local.get $value)))
    (local.set $length (call $vector-shape-length (local.get $data)))
    ,(wat-fail-when #@(i32.lt_s (local.get $length) (i32.const 0)) :malformed-form)
    (return (local.get $data) (local.get $length)))
  #@(drop)
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
  #@(call $type-fail (ref.cast (ref null eq) (local.get $value))
    (call $symbol (i32.const ,(runtime-symbol-id 'simple-vector)))
    (i32.const ,(runtime-error-code :expected-designator)))
  #@(unreachable))

(define-runtime-function $vector-index-error (($index :nullable-object) ($length i32)) ()
  #@(call $type-fail (local.get $index)
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
      (call $cons (call $int (i32.const 0))
        (call $cons (call $cons (call $int (local.get $length)) (ref.null eq)) (ref.null eq))))
    (i32.const ,(runtime-error-code :expected-designator))))

(define-runtime-function $vector-index-in-range (($index (ref null any)) ($length i32)) (i32)
  (:locals ($slot i32) ($wide i64) ($miss i32))
  ;; -1 is outside every logical vector. A miss can still enter the ordinary
  ;; framed operation. Malformed heap integers never reach unchecked readers.
  #@(if (ref.test (ref i31) (local.get $index))
    (then
      (local.set $slot (i31.get_s (ref.cast (ref i31) (local.get $index))))
      (if (i32.lt_u (local.get $slot) (local.get $length))
        (then (return (local.get $slot)))))
    (else
      (call $validate-bit-integer-layout (local.get $index))
      (call $decode-scalar-integer (ref.cast (ref null eq) (local.get $index)))
      (local.set $miss) (local.set $wide)
      (if (i32.and (i32.eqz (local.get $miss)) (i64.lt_u (local.get $wide) (i64.extend_i32_u (local.get $length))))
        (then (return (i32.wrap_i64 (local.get $wide)))))))
  #@(i32.const -1))

(define-runtime-function $vector-checked-index
    (($vector (ref null any)) ($index (ref null any))) ((ref $vector) i32)
  (:locals ($length i32) ($slot i32) ($data (ref $vector)))
  #@(call $vector-checked-data-length (local.get $vector))
  #@(local.set $length) #@(local.set $data)
  #@(local.set $slot (call $vector-index-in-range (local.get $index) (local.get $length)))
  #@(if (i32.ge_s (local.get $slot) (i32.const 0))
    (then (return (local.get $data) (local.get $slot))))
  #@(call $vector-index-error (ref.cast (ref null eq) (local.get $index)) (local.get $length))
  #@(unreachable))

(define-runtime-function $vector-constant-data (($vector (ref null any)) ($index i32)) ((ref $vector))
  (:locals ($length i32) ($data (ref $vector)))
  #@(call $vector-checked-data-length (local.get $vector))
  #@(local.set $length) #@(local.set $data)
  #@(if (i32.ge_u (local.get $index) (local.get $length))
    (then (call $vector-index-error (call $int (local.get $index)) (local.get $length))))
  #@(local.get $data))

(define-runtime-function $checked-vector-value (($value (ref null any))) (:nullable-object)
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
  #@(ref.cast (ref null eq) (local.get $value)))

(define-runtime-function $vector-slot (($data (ref $vector)) ($index i32)) (:nullable-object)
  (wat-fail-when #@(i32.ge_u (local.get $index) (call $vector-length (local.get $data))) :malformed-form)
  #@(call $checked-vector-value (array.get $vector (local.get $data) (local.get $index))))

(define-runtime-function $vector-ref (($vector (ref null any)) ($index (ref null any))) (:nullable-object)
  #@(call $vector-checked-index (local.get $vector) (local.get $index))
  #@(array.get $vector)
  #@(call $checked-vector-value))

(define-runtime-function $vector-ref-constant (($vector (ref null any)) ($index i32)) (:nullable-object)
  #@(call $checked-vector-value
    (array.get $vector (call $vector-constant-data (local.get $vector) (local.get $index)) (local.get $index))))

(define-runtime-function $vector-set
    (($vector (ref null any)) ($index (ref null any)) ($value (ref null any))) (:nullable-object)
  (:locals ($checked :nullable-object))
  #@(call $vector-checked-index (local.get $vector) (local.get $index))
  #@(local.tee $checked (call $checked-vector-value (local.get $value)))
  #@(array.set $vector)
  #@(local.get $checked))

(define-runtime-function $vector-set-constant
    (($vector (ref null any)) ($index i32) ($value (ref null any))) (:nullable-object)
  (:locals ($checked :nullable-object))
  #@(array.set $vector (call $vector-constant-data (local.get $vector) (local.get $index))
    (local.get $index) (local.tee $checked (call $checked-vector-value (local.get $value))))
  #@(local.get $checked))

(defun $vector-equalp-cl ()
  (runtime-function-definition '$vector-equalp-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$vector-equalp-cl 'miricl-runtime:vector-elements-equalp :result :truth))))

(define-runtime-function $vector-equalp (($a :nullable-object) ($b :nullable-object)) (i32)
  #@(call $vector-equalp-cl (local.get $a) (local.get $b)))

(define-runtime-function $source-vector (($size :nullable-object)) (:nullable-object)
  (:locals ($items :nullable-object) ($scan :nullable-object) ($count i32) ($length i32))
  #@(local.set $items (call $source-list))
  #@(if (i32.or (global.get $text-status) (global.get $source-suppress)) (then (return (ref.null eq))))
  #@(local.set $scan (local.get $items))
  #@(block $counted (loop $count (br_if $counted (ref.is_null (local.get $scan)))
    ,(wat-fail-when #@(i32.ne (call $tag (local.get $scan)) (i32.const 7)) :reader-syntax)
    (local.set $count (i32.add (local.get $count) (i32.const 1)))
    (local.set $scan (call $cdr (local.get $scan))) (br $count)))
  #@(local.set $length (local.get $count))
  #@(if (i32.eqz (ref.is_null (local.get $size)))
    (then (local.set $length (call $natural-count (local.get $size)))
      ,(wat-fail-when #@(i32.or (i32.lt_u (local.get $length) (local.get $count))
        (i32.and (i32.ne (local.get $length) (i32.const 0)) (i32.eqz (local.get $count)))) :reader-syntax)))
  #@(call $vector-from-list (local.get $items) (local.get $length)))

(define-runtime-function $read-vector () (:nullable-object)
  (:locals ($length i32) ($i i32) ($data (ref $vector)))
  #@(local.set $length (call $read32))
  (wat-fail-when #@(i32.gt_u (local.get $length)
    (i32.div_u (i32.sub (global.get $limit) (global.get $cursor)) (i32.const 4))) :malformed-form)
  #@(local.set $data (call $vector-allocate (local.get $length)))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (array.set $vector (local.get $data) (local.get $i) (call $read))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $data))

(define-runtime-function $write-vector (($vector :nullable-object)) ()
  (:locals ($data (ref $vector)) ($i i32))
  #@(local.set $data (call $vector-data (local.get $vector)))
  #@(call $write32 (call $vector-length (local.get $data)))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (call $vector-length (local.get $data))))
    (call $write (array.get $vector (local.get $data) (local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next))))

(define-runtime-function $print-vector (($vector :nullable-object) ($depth i32) ($aesthetic i32)) ()
  (:locals ($data (ref $vector)) ($i i32) ($limit i32))
  #@(if (call $print-array-suppressed (local.get $vector)) (then (return)))
  #@(if (i32.ge_u (local.get $depth) (call $print-limit (i32.const ,(runtime-symbol-id '*print-level*))))
    (then (call $emit-char (i32.const 35)) (return)))
  #@(local.set $limit (call $print-limit (i32.const ,(runtime-symbol-id '*print-length*))))
  #@(local.set $data (call $vector-data (local.get $vector)))
  (wat-string (emit-text "#("))
  #@(block $done (loop $next (br_if $done (i32.eq (local.get $i) (call $vector-length (local.get $data))))
    (if (local.get $i) (then (call $emit-char (i32.const 32))))
    (if (i32.eq (local.get $i) (local.get $limit)) (then ,(emit-text "...") (br $done)))
    (if (local.get $aesthetic)
      (then (call $print-aesthetic-depth (array.get $vector (local.get $data) (local.get $i)) (i32.add (local.get $depth) (i32.const 1))))
      (else (call $print-object (array.get $vector (local.get $data) (local.get $i)) (i32.add (local.get $depth) (i32.const 1)))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(call $emit-char (i32.const 41)))

(define-runtime-section vector-runtime-wat ()
  ($vector-length) ($vector-data) ($vector-allocate) ($vector-filled) ($make-vector-native) ($fill-vector-from-list) ($vector-from-list) ($vector-list) ($vector-slice-cl) ($copy-reference-region) ($reference-slice) ($vector-slice) ($vector-reverse-in-place) ($vector-reverse)
  ($vector-checked-data-length) ($vector-index-error) ($vector-index-in-range) ($vector-checked-index) ($vector-constant-data)
  ($checked-vector-value) ($vector-slot) ($vector-ref) ($vector-ref-constant) ($vector-set) ($vector-set-constant)
  ($vector-equalp-cl) ($vector-equalp)
  ($source-vector) ($read-vector) ($write-vector) ($print-vector))
