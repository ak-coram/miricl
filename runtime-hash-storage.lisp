;;;; Shared strong-table owner, bounded probe driver and traversal.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun $strong-hash-slot-install-cl ()
  (runtime-function-definition '$strong-hash-slot-install-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat
      '$strong-hash-slot-install-cl 'miricl-runtime::strong-hash-slot-install))))

(defun $strong-hash-slot-replace-cl ()
  (runtime-function-definition '$strong-hash-slot-replace-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat
      '$strong-hash-slot-replace-cl 'miricl-runtime::strong-hash-slot-replace))))

(defun $strong-hash-slot-remove-cl ()
  (runtime-function-definition '$strong-hash-slot-remove-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat
      '$strong-hash-slot-remove-cl 'miricl-runtime::strong-hash-slot-remove))))

(define-runtime-function $strong-hash-array-data (($array :nullable-object)) (:nullable-object)
  #@(struct.get $obj $a (ref.cast (ref $array) (local.get $array))))

(define-runtime-function $strong-hash-pairs (($storage :nullable-object)) ((ref $objects))
  #@(call $vector-data (array.get $objects (call $vector-data (local.get $storage)) (i32.const 2))))

(define-runtime-function $strong-hash-capacity (($storage :nullable-object)) (i32)
  #@(i32.shr_u (array.len (call $strong-hash-pairs (local.get $storage))) (i32.const 1)))

(define-runtime-function $strong-hash-control (($controls :nullable-object) ($slot i32)) (i32)
  #@(array.get_u $array-i8-data (ref.cast (ref $array-i8-data)
    (call $strong-hash-array-data (local.get $controls))) (local.get $slot)))

(define-runtime-function $strong-hash-live-p (($controls :nullable-object) ($slot i32)) (i32)
  #@(if (result i32) (call $scalar-integer-p (local.get $controls))
    (then (i32.and (i32.shr_u (i32.wrap_i64 (call $scalar-integer-value (local.get $controls)))
      (local.get $slot)) (i32.const 1)))
    (else (i32.gt_u (call $strong-hash-control (local.get $controls) (local.get $slot))
      (i32.const 1)))))

(define-runtime-function $strong-hash-tiny-test-p (($test i32)) (i32)
  #@(i32.or (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
            (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))))

(define-runtime-function $strong-hash-load-limit (($capacity i32)) (i32)
  #@(i32.sub (local.get $capacity) (i32.shr_u (local.get $capacity) (i32.const 2))))

(define-runtime-function $strong-hash-initial-capacity (($table (ref $hash-table))) (i32)
  (:locals ($hint :nullable-object) ($size i64) ($capacity i32))
  ;; The hint is advisory. Limit a lazy allocation's initial reservation;
  ;; subsequent growth depends on the number of mappings actually installed.
  #@(local.set $hint (struct.get $hash-table $size-hint (local.get $table)))
  #@(if (ref.is_null (local.get $hint)) (then (return (i32.const 16))))
  #@(if (i32.eqz (call $scalar-integer-p (local.get $hint)))
    (then (return (i32.const 1024))))
  #@(local.set $size (call $scalar-integer-value (local.get $hint)))
  #@(local.set $capacity (i32.const 16))
  #@(block $done (loop $grow
    (br_if $done (i32.eq (local.get $capacity) (i32.const 1024)))
    (br_if $done (i64.le_s (local.get $size)
      (i64.extend_i32_u (call $strong-hash-load-limit (local.get $capacity)))))
    (local.set $capacity (i32.shl (local.get $capacity) (i32.const 1)))
    (br $grow)))
  #@(local.get $capacity))

(define-runtime-function $strong-hash-new (($capacity i32) ($tiny i32)) (:object)
  (:locals ($shape :digits) ($pairs :object))
  ;; At this maximum 2*CAPACITY fits the private vector and the kernel's
  ;; immediate index range. A private candidate starts completely empty.
  (wat-fail-when #@(i32.gt_u (local.get $capacity) (i32.const 134217728)) :allocation)
  #@(local.set $pairs (call $vector-new (array.new_default $objects (i32.shl (local.get $capacity) (i32.const 1)))))
  #@(if (local.get $tiny)
    (then (return (call $vector-new (array.new_fixed $objects 5
      (ref.i31 (i32.const 0)) (ref.null eq) (local.get $pairs)
      (ref.i31 (i32.const 0)) (ref.i31 (i32.const 0)))))))
  #@(local.set $shape (array.new_fixed $digits 1 (local.get $capacity)))
  #@(call $vector-new (array.new_fixed $objects 5
    (call $array-new (local.get $shape) (call $array-kind-flags (i32.const 6))
      (array.new_default $array-i8-data (local.get $capacity)) (i32.const 0) (i32.const -1))
    (call $array-new (local.get $shape) (call $array-kind-flags (i32.const 4))
      (array.new_default $array-i64-data (local.get $capacity)) (i32.const 0) (i32.const -1))
    (local.get $pairs)
    (ref.i31 (i32.const 0)) (ref.i31 (i32.const 0)))))

(define-runtime-function $strong-hash-current-p
    (($table (ref $hash-table)) ($storage :nullable-object) ($epoch :nullable-object) ($version i64))
    (i32)
  #@(i32.and (i64.eq (local.get $version) (struct.get $hash-table $hash-version (local.get $table)))
    (i32.and (ref.eq (local.get $storage) (struct.get $obj $c (local.get $table)))
      (ref.eq (local.get $epoch) (struct.get $hash-table $hash-epoch (local.get $table))))))

(defun strong-hash-version-advance-wat (version epoch)
  ;; An old observation might survive an entire counter cycle. The unexposed
  ;; identity token prevents a reused version from authenticating that observation.
  (runtime-wat-sequence
    #@(local.set $next (i64.add (struct.get $hash-table ,version (local.get $table)) (i64.const 1)))
    #@(if (i64.eqz (local.get $next))
      (then (struct.set $hash-table ,epoch (local.get $table)
        (array.new_default $objects (i32.const 0)))))
    #@(struct.set $hash-table ,version (local.get $table) (local.get $next))))

(define-runtime-function $strong-hash-edited (($table (ref $hash-table))) ()
  (:locals ($next i64))
  (strong-hash-version-advance-wat '$hash-version '$hash-epoch))

(define-runtime-function $strong-hash-layout-edited (($table (ref $hash-table))) ()
  (:locals ($next i64))
  (strong-hash-version-advance-wat '$hash-layout-version '$hash-layout-epoch))

(define-runtime-function $strong-hash-checkpoint
    (($table (ref $hash-table)) ($observed :nullable-object) ($epoch :nullable-object) ($version i64))
    (i32)
  #@(call $thread-checkpoint)
  #@(call $strong-hash-current-p (local.get $table) (local.get $observed) (local.get $epoch) (local.get $version)))

;; Probe results are live slots, complemented insertion slots, or these
;; sentinels outside the private array's index range.
(defconstant +strong-hash-retry+ -2147483648)
(defconstant +strong-hash-full+ -2147483647)

;; The owner has already established the private array shapes. Scan one
;; segment without Lisp array dispatch or boxing the index and full hash.
(define-runtime-function $strong-hash-flat-event
    (($controls (ref $array-i8-data)) ($hashes (ref $array-i64-data))
     ($hash i32) ($step i32) ($mask i32)) (i32)
  (:locals ($home i32) ($stop i32) ($slot i32) ($control i32)
           ($fingerprint i32) ($wide-hash i64))
  #@(local.set $home (i32.and (local.get $hash) (local.get $mask)))
  #@(local.set $stop (i32.add (i32.or (local.get $step) (i32.const 31)) (i32.const 1)))
  #@(if (i32.gt_u (local.get $stop) (array.len (local.get $controls)))
    (then (local.set $stop (array.len (local.get $controls)))))
  #@(local.set $fingerprint (i32.add (i32.const 2) (i32.shr_u (local.get $hash) (i32.const 25))))
  #@(local.set $wide-hash (i64.extend_i32_u (local.get $hash)))
  #@(block $done (loop $scan
    (br_if $done (i32.ge_u (local.get $step) (local.get $stop)))
    (local.set $slot (i32.and (i32.add (local.get $home) (local.get $step)) (local.get $mask)))
    (local.set $control (array.get_u $array-i8-data (local.get $controls) (local.get $slot)))
    (if (i32.lt_u (local.get $control) (i32.const 2)) (then (return (local.get $step))))
    (if (i32.eq (local.get $control) (local.get $fingerprint))
      (then
        (if (i64.eq (array.get $array-i64-data (local.get $hashes) (local.get $slot)) (local.get $wide-hash))
          (then (return (local.get $step))))))
    (local.set $step (i32.add (local.get $step) (i32.const 1)))
    (br $scan)))
  #@(i32.xor (local.get $step) (i32.const -1)))

(define-runtime-function $strong-hash-match
    (($test i32) ($key :nullable-object) ($candidate :nullable-object)) (i32)
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
    (then (return (ref.eq (local.get $key) (local.get $candidate)))))
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))
    (then (return_call $eql (local.get $key) (local.get $candidate))))
  ;; EQUAL extends EQL for selected aggregates. A float takes the EQL result.
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'equal)))
    (then
      (if (i32.le_u (i32.sub (call $tag (local.get $key)) (i32.const 3)) (i32.const 1))
        (then (return_call $eql (local.get $key) (local.get $candidate))))))
  #@(return_call $hash-key-match (local.get $test) (local.get $key) (local.get $candidate)))

(define-runtime-function $strong-hash-probe-slot
    (($table (ref $hash-table)) ($observed :nullable-object) ($epoch :nullable-object) ($version i64)
     ($storage :nullable-object) ($key :nullable-object) ($hash i32) ($test i32)) (i32)
  (:locals ($descriptor (ref $objects)) ($pairs (ref $objects))
           ($controls :nullable-object) ($control-bytes (ref $array-i8-data)) ($hashes (ref $array-i64-data))
           ($step i32) ($event i32) ($slot i32) ($control i32) ($capacity i32)
           ($mask i32) ($home i32) ($reusable i32) ($live i32) ($match i32))
  #@(local.set $descriptor (call $vector-data (local.get $storage)))
  #@(local.set $controls (array.get $objects (local.get $descriptor) (i32.const 0)))
  #@(local.set $pairs (call $vector-data (array.get $objects (local.get $descriptor) (i32.const 2))))
  #@(if (call $scalar-integer-p (local.get $controls))
    (then
      (local.set $mask (i32.wrap_i64 (call $scalar-integer-value (local.get $controls))))
      (local.set $live (local.get $mask))
      (block $tested (loop $tiny
        (br_if $tested (i32.eqz (local.get $live)))
        ;; TEST=0 is reserved for a known-new mapping in a private candidate.
        (br_if $tested (i32.eqz (local.get $test)))
        (local.set $slot (i32.ctz (local.get $live)))
        (local.set $match (call $strong-hash-match (local.get $test) (local.get $key)
          (array.get $objects (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1)))))
        (if (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $observed)
          (local.get $epoch) (local.get $version)))
          (then (return (i32.const ,+strong-hash-retry+))))
        (if (local.get $match) (then (return (local.get $slot))))
        (local.set $live (i32.and (local.get $live) (i32.sub (local.get $live) (i32.const 1))))
        (br $tiny)))
      (if (i32.eq (local.get $mask) (i32.const 255))
        (then (return (i32.const ,+strong-hash-full+))))
      (return (i32.xor (i32.ctz (i32.xor (local.get $mask) (i32.const 255))) (i32.const -1)))))
  #@(local.set $control-bytes (ref.cast (ref $array-i8-data)
    (call $strong-hash-array-data (local.get $controls))))
  #@(local.set $hashes (ref.cast (ref $array-i64-data)
    (call $strong-hash-array-data (array.get $objects (local.get $descriptor) (i32.const 1)))))
  #@(local.set $capacity (i32.shr_u (array.len (local.get $pairs)) (i32.const 1)))
  #@(local.set $mask (i32.sub (local.get $capacity) (i32.const 1)))
  #@(local.set $home (i32.and (local.get $hash) (local.get $mask)))
  #@(local.set $reusable (i32.const -1))
  #@(block $exhausted (loop $flat
    (br_if $exhausted (i32.eq (local.get $step) (local.get $capacity)))
    (if (i32.and (i32.ne (local.get $step) (i32.const 0))
          (i32.eqz (i32.and (local.get $step) (i32.const 31))))
      (then (if (i32.eqz (call $strong-hash-checkpoint (local.get $table) (local.get $observed)
          (local.get $epoch) (local.get $version)))
        (then (return (i32.const ,+strong-hash-retry+))))))
    (local.set $event (call $strong-hash-flat-event (local.get $control-bytes) (local.get $hashes)
      (local.get $hash) (local.get $step) (local.get $mask)))
    (if (i32.lt_s (local.get $event) (i32.const 0))
      (then (local.set $step (i32.xor (local.get $event) (i32.const -1))) (br $flat)))
    (local.set $slot (i32.and (i32.add (local.get $home) (local.get $event)) (local.get $mask)))
    (local.set $control (array.get_u $array-i8-data (local.get $control-bytes) (local.get $slot)))
    (if (i32.eqz (local.get $control))
      (then (return (i32.xor (select (local.get $slot) (local.get $reusable)
        (i32.lt_s (local.get $reusable) (i32.const 0))) (i32.const -1)))))
    (if (i32.eq (local.get $control) (i32.const 1))
      (then (if (i32.lt_s (local.get $reusable) (i32.const 0))
        (then (local.set $reusable (local.get $slot)))))
      (else (if (local.get $test)
        (then
          (local.set $match (call $strong-hash-match (local.get $test) (local.get $key)
            (array.get $objects (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1)))))
          (if (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $observed)
            (local.get $epoch) (local.get $version)))
            (then (return (i32.const ,+strong-hash-retry+))))
          (if (local.get $match) (then (return (local.get $slot))))))))
    (local.set $step (i32.add (local.get $event) (i32.const 1)))
    (br $flat)))
  #@(select (i32.const ,+strong-hash-full+) (i32.xor (local.get $reusable) (i32.const -1))
    (i32.lt_s (local.get $reusable) (i32.const 0))))

(define-runtime-function $strong-hash-observe
    (($key :nullable-object) ($table (ref $hash-table)) ($insert i32))
    (:nullable-object :nullable-object i64 i32 i32 i32)
  (:locals ($storage :nullable-object) ($epoch :nullable-object) ($version i64)
           ($test i32) ($hash i32) ($slot i32))
  #@(local.set $test (call $id (struct.get $obj $a (local.get $table))))
  #@(loop $retry
    (local.set $storage (struct.get $obj $c (local.get $table)))
    (local.set $epoch (struct.get $hash-table $hash-epoch (local.get $table)))
    (local.set $version (struct.get $hash-table $hash-version (local.get $table)))
    (local.set $hash (i32.const 0))
    (if (if (result i32) (ref.is_null (local.get $storage))
          (then (i32.and (local.get $insert) (i32.eqz (call $strong-hash-tiny-test-p (local.get $test)))))
          (else (i32.eqz (call $scalar-integer-p
            (array.get $objects (call $vector-data (local.get $storage)) (i32.const 0))))))
      (then
        (local.set $hash (call $strong-placement-hash (local.get $test) (local.get $key)))
        (br_if $retry (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $storage)
          (local.get $epoch) (local.get $version))))))
    (local.set $slot (if (result i32) (ref.is_null (local.get $storage))
      (then (i32.const -1))
      (else (call $strong-hash-probe-slot (local.get $table) (local.get $storage) (local.get $epoch)
        (local.get $version) (local.get $storage) (local.get $key) (local.get $hash) (local.get $test)))))
    (br_if $retry (i32.eq (local.get $slot) (i32.const ,+strong-hash-retry+))))
  #@(local.get $storage) #@(local.get $epoch) #@(local.get $version)
  #@(local.get $test) #@(local.get $hash) #@(local.get $slot))

(define-runtime-function $strong-hash-rebuild
    (($table (ref $hash-table)) ($source :nullable-object) ($epoch :nullable-object) ($version i64)
     ($capacity i32) ($test i32)) (:nullable-object)
  (:locals ($destination :object) ($descriptor (ref $objects)) ($pairs (ref $objects))
           ($controls :nullable-object) ($hashes (ref null $array-i64-data))
           ($key :nullable-object) ($value :nullable-object) ($hash i32) ($placement i32)
           ($slot i32) ($stop i32) ($offset i32) ($tiny i32))
  #@(local.set $destination (call $strong-hash-new (local.get $capacity) (i32.const 0)))
  #@(local.set $descriptor (call $vector-data (local.get $source)))
  #@(local.set $pairs (call $vector-data (array.get $objects (local.get $descriptor) (i32.const 2))))
  #@(local.set $controls (array.get $objects (local.get $descriptor) (i32.const 0)))
  #@(local.set $stop (i32.shr_u (array.len (local.get $pairs)) (i32.const 1)))
  #@(local.set $tiny (call $scalar-integer-p (local.get $controls)))
  #@(if (i32.eqz (local.get $tiny))
    (then (local.set $hashes (ref.cast (ref $array-i64-data)
      (call $strong-hash-array-data (array.get $objects (local.get $descriptor) (i32.const 1)))))))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $slot) (local.get $stop)))
    (if (i32.eqz (i32.and (local.get $slot) (i32.const 31)))
      (then (if (i32.eqz (call $strong-hash-checkpoint (local.get $table) (local.get $source)
        (local.get $epoch) (local.get $version)))
        (then (return (ref.null eq))))))
    (if (call $strong-hash-live-p (local.get $controls) (local.get $slot))
      (then
        (local.set $offset (i32.shl (local.get $slot) (i32.const 1)))
        (local.set $key (array.get $objects (local.get $pairs) (local.get $offset)))
        (local.set $value (array.get $objects (local.get $pairs) (i32.add (local.get $offset) (i32.const 1))))
        (local.set $hash (if (result i32) (local.get $tiny)
          (then (call $strong-placement-hash (local.get $test) (local.get $key)))
          (else (i32.wrap_i64 (array.get $array-i64-data (local.get $hashes) (local.get $slot))))))
        (if (i32.and (local.get $tiny) (i32.eqz (call $strong-hash-current-p (local.get $table)
          (local.get $source) (local.get $epoch) (local.get $version))))
          (then (return (ref.null eq))))
        (local.set $placement (call $strong-hash-probe-slot (local.get $table) (local.get $source)
          (local.get $epoch) (local.get $version) (local.get $destination)
          (local.get $key) (local.get $hash) (i32.const 0)))
        (if (i32.eq (local.get $placement) (i32.const ,+strong-hash-retry+))
          (then (return (ref.null eq))))
        ;; The candidate can never fill: the chosen capacity reserves space
        ;; for both all source mappings and the pending insertion.
        (drop (call $strong-hash-slot-install-cl (local.get $destination)
          (ref.i31 (i32.xor (local.get $placement) (i32.const -1))) (local.get $key) (local.get $value)
          (call $int64 (i64.extend_i32_u (local.get $hash)))))))
    (local.set $slot (i32.add (local.get $slot) (i32.const 1)))
    (br $copy)))
  #@(local.get $destination))

(define-runtime-function $strong-hash-lookup
    (($key :nullable-object) ($table (ref $hash-table)) ($default :nullable-object))
    (:nullable-object i32)
  (:locals ($storage :nullable-object) ($slot i32))
  #@(call $thread-checkpoint)
  #@(call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 0))
  #@(local.set $slot) #@(drop) #@(drop) #@(drop) #@(drop) #@(local.set $storage)
  #@(if (i32.lt_s (local.get $slot) (i32.const 0))
    (then (return (local.get $default) (i32.const 0))))
  #@(array.get $objects (call $strong-hash-pairs (local.get $storage))
    (i32.add (i32.shl (local.get $slot) (i32.const 1)) (i32.const 1)))
  #@(i32.const 1))

(define-runtime-function $strong-hash-put
    (($key :nullable-object) ($table (ref $hash-table)) ($value :nullable-object))
    (:nullable-object)
  (:locals ($source :nullable-object) ($epoch :nullable-object) ($version i64)
           ($destination :nullable-object) ($descriptor (ref $objects)) ($controls :nullable-object)
           ($test i32) ($hash i32) ($slot i32) ($capacity i32) ($tiny i32) ($limit i32)
           ($live i32) ($occupied i32))
  #@(call $thread-checkpoint)
  #@(loop $retry
    (call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 1))
    (local.set $slot) (local.set $hash) (local.set $test)
    (local.set $version) (local.set $epoch) (local.set $source)
    (if (i32.ge_s (local.get $slot) (i32.const 0))
      (then
        (call $strong-hash-edited (local.get $table))
        (return (call $strong-hash-slot-replace-cl (local.get $source)
          (ref.i31 (local.get $slot)) (local.get $value)))))
    (local.set $destination (local.get $source))
    (block $install
      (if (ref.is_null (local.get $source))
        (then
          (local.set $tiny (call $strong-hash-tiny-test-p (local.get $test)))
          (local.set $capacity (if (result i32) (local.get $tiny)
            (then (i32.const 8)) (else (call $strong-hash-initial-capacity (local.get $table)))))
          (local.set $destination (call $strong-hash-new (local.get $capacity) (local.get $tiny)))
          (br $install)))
      (local.set $descriptor (call $vector-data (local.get $source)))
      (local.set $controls (array.get $objects (local.get $descriptor) (i32.const 0)))
      (if (call $scalar-integer-p (local.get $controls))
        (then
          (br_if $install (i32.ne (local.get $slot) (i32.const ,+strong-hash-full+)))
          (local.set $capacity (call $strong-hash-initial-capacity (local.get $table)))
          (local.set $hash (call $strong-placement-hash (local.get $test) (local.get $key)))
          (br_if $retry (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $source)
            (local.get $epoch) (local.get $version)))))
        (else
          (local.set $capacity (call $strong-hash-capacity (local.get $source)))
          (local.set $limit (call $strong-hash-load-limit (local.get $capacity)))
          (local.set $occupied (i32.wrap_i64 (call $scalar-integer-value
            (array.get $objects (local.get $descriptor) (i32.const 4)))))
          (if (i32.ne (local.get $slot) (i32.const ,+strong-hash-full+))
            (then
              (br_if $install (i32.lt_u (local.get $occupied) (local.get $limit)))
              (br_if $install (call $strong-hash-control (local.get $controls)
                (i32.xor (local.get $slot) (i32.const -1))))))
          (local.set $live (i32.add (struct.get $obj $n (local.get $table)) (i32.const 1)))
          (if (i32.gt_u (local.get $live) (i32.shr_u (local.get $capacity) (i32.const 1)))
            (then
              (if (i32.lt_u (local.get $capacity) (i32.const 134217728))
                (then (local.set $capacity (i32.shl (local.get $capacity) (i32.const 1))))
                (else ,(wat-fail-when #@(i32.gt_u (local.get $live) (local.get $limit)) :allocation)))))))
      (local.set $destination (call $strong-hash-rebuild (local.get $table) (local.get $source)
        (local.get $epoch) (local.get $version) (local.get $capacity) (local.get $test)))
      (br_if $retry (ref.is_null (local.get $destination))))
    (if (i32.eqz (ref.eq (local.get $source) (local.get $destination)))
      (then
        (local.set $slot (call $strong-hash-probe-slot (local.get $table) (local.get $source)
          (local.get $epoch) (local.get $version) (local.get $destination)
          (local.get $key) (local.get $hash) (i32.const 0)))
        (br_if $retry (i32.eq (local.get $slot) (i32.const ,+strong-hash-retry+)))))
    ;; No user code, checkpoint or reentrant import between these writes.
    (call $strong-hash-edited (local.get $table))
    (call $strong-hash-layout-edited (local.get $table))
    (drop (call $strong-hash-slot-install-cl (local.get $destination)
      (ref.i31 (i32.xor (local.get $slot) (i32.const -1))) (local.get $key) (local.get $value)
      (call $int64 (i64.extend_i32_u (local.get $hash)))))
    (struct.set $obj $c (local.get $table) (local.get $destination))
    (struct.set $obj $n (local.get $table)
      (i32.add (struct.get $obj $n (local.get $table)) (i32.const 1))))
  #@(local.get $value))

(define-runtime-function $strong-hash-remove
    (($key :nullable-object) ($table (ref $hash-table))) (:nullable-object)
  (:locals ($storage :nullable-object) ($slot i32))
  #@(call $thread-checkpoint)
  #@(call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 0))
  #@(local.set $slot) #@(drop) #@(drop) #@(drop) #@(drop) #@(local.set $storage)
  #@(if (i32.lt_s (local.get $slot) (i32.const 0))
    (then (return (ref.null eq))))
  #@(call $strong-hash-edited (local.get $table))
  #@(drop (call $strong-hash-slot-remove-cl (local.get $storage) (ref.i31 (local.get $slot))))
  #@(struct.set $obj $n (local.get $table) (i32.sub (struct.get $obj $n (local.get $table)) (i32.const 1)))
  #@(call $symbol (i32.const 1)))

(define-runtime-function $strong-hash-clear (($table (ref $hash-table))) (:object)
  #@(call $thread-checkpoint)
  #@(call $strong-hash-edited (local.get $table))
  #@(call $strong-hash-layout-edited (local.get $table))
  #@(struct.set $obj $c (local.get $table) (ref.null eq))
  #@(struct.set $obj $n (local.get $table) (i32.const 0))
  #@(local.get $table))

(define-runtime-function $strong-hash-snapshot (($table (ref $hash-table))) ((ref null $strong-hash-scan))
  (:locals ($storage :nullable-object))
  #@(local.set $storage (struct.get $obj $c (local.get $table)))
  #@(if (i32.eqz (struct.get $obj $n (local.get $table)))
    (then (return (ref.null $strong-hash-scan))))
  #@(struct.new $strong-hash-scan (local.get $table) (ref.as_non_null (local.get $storage))
    (i32.const 0) (struct.get $hash-table $hash-layout-version (local.get $table))
    (struct.get $hash-table $hash-layout-epoch (local.get $table))))

(define-runtime-function $strong-hash-scan-current-p
    (($scan (ref $strong-hash-scan)) ($table (ref $hash-table)) ($storage :object)) (i32)
  #@(i32.and (ref.eq (local.get $storage) (struct.get $obj $c (local.get $table)))
    (i32.and
      (i64.eq (struct.get $strong-hash-scan $version (local.get $scan))
        (struct.get $hash-table $hash-layout-version (local.get $table)))
      (ref.eq (struct.get $strong-hash-scan $epoch (local.get $scan))
        (struct.get $hash-table $hash-layout-epoch (local.get $table))))))

(define-runtime-function $strong-hash-snapshot-step (($scan (ref $strong-hash-scan)))
    ((ref null $strong-hash-scan) :nullable-object :nullable-object i32)
  (:locals ($table (ref $hash-table)) ($storage :object) ($descriptor (ref $objects))
           ($pairs (ref $objects)) ($controls :nullable-object) ($slot i32) ($capacity i32) ($offset i32))
  #@(local.set $table (struct.get $strong-hash-scan $owner (local.get $scan)))
  #@(local.set $storage (struct.get $strong-hash-scan $storage (local.get $scan)))
  #@(block $done
    (br_if $done (i32.eqz (call $strong-hash-scan-current-p
      (local.get $scan) (local.get $table) (local.get $storage))))
    (br_if $done (i32.eqz (struct.get $obj $n (local.get $table))))
    (local.set $descriptor (call $vector-data (local.get $storage)))
    (local.set $pairs (call $vector-data (array.get $objects (local.get $descriptor) (i32.const 2))))
    (local.set $capacity (i32.shr_u (array.len (local.get $pairs)) (i32.const 1)))
    (loop $advance
      (local.set $slot (struct.get $strong-hash-scan $next (local.get $scan)))
      (br_if $done (i32.ge_u (local.get $slot) (local.get $capacity)))
      (if (i32.eqz (i32.and (local.get $slot) (i32.const 31)))
        (then
          (call $thread-checkpoint)
          (br_if $done (i32.eqz (call $strong-hash-scan-current-p
            (local.get $scan) (local.get $table) (local.get $storage))))
          ;; The same iterator may have been advanced by an interrupt.
          ;; Read the live cursor and controls after the checkpoint.
          (local.set $slot (struct.get $strong-hash-scan $next (local.get $scan)))
          (br_if $done (i32.ge_u (local.get $slot) (local.get $capacity)))))
      (local.set $controls (array.get $objects (local.get $descriptor) (i32.const 0)))
      (struct.set $strong-hash-scan $next (local.get $scan) (i32.add (local.get $slot) (i32.const 1)))
      (if (call $strong-hash-live-p (local.get $controls) (local.get $slot))
        (then
          (local.set $offset (i32.shl (local.get $slot) (i32.const 1)))
          (return (local.get $scan)
            (array.get $objects (local.get $pairs) (local.get $offset))
            (array.get $objects (local.get $pairs) (i32.add (local.get $offset) (i32.const 1)))
            (i32.const 1))))
      (br $advance)))
  #@(ref.null $strong-hash-scan) #@(ref.null eq) #@(ref.null eq) #@(i32.const 0))

(define-runtime-section strong-hash-storage-wat ()
  #@(type $strong-hash-scan (struct
    (field $owner (ref $hash-table))
    (field $storage (ref eq))
    (field $next (mut i32))
    (field $version i64)
    (field $epoch (ref null eq))))
  ($strong-hash-flat-event)
  ($strong-hash-match)
  ($strong-hash-slot-install-cl) ($strong-hash-slot-replace-cl) ($strong-hash-slot-remove-cl)
  ($strong-hash-array-data) ($strong-hash-pairs) ($strong-hash-capacity)
  ($strong-hash-control) ($strong-hash-live-p) ($strong-hash-tiny-test-p)
  ($strong-hash-load-limit) ($strong-hash-initial-capacity) ($strong-hash-new)
  ($strong-hash-current-p) ($strong-hash-edited) ($strong-hash-layout-edited) ($strong-hash-checkpoint)
  ($strong-hash-probe-slot) ($strong-hash-observe) ($strong-hash-rebuild)
  ($strong-hash-lookup) ($strong-hash-put) ($strong-hash-remove) ($strong-hash-clear)
  ($strong-hash-snapshot) ($strong-hash-scan-current-p) ($strong-hash-snapshot-step))
