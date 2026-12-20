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

(define-runtime-function $strong-hash-pairs (($storage :nullable-object)) ((ref $vector))
  #@(call $vector-data (array.get $vector (call $vector-data (local.get $storage)) (i32.const 2))))

(define-runtime-function $strong-hash-capacity (($storage :nullable-object)) (i32)
  #@(i32.shr_u (call $vector-length (call $strong-hash-pairs (local.get $storage))) (i32.const 1)))

(define-runtime-function $strong-hash-control (($controls :nullable-object) ($slot i32)) (i32)
  #@(call $packed-octet (ref.cast (ref $packed-vector)
    (local.get $controls)) (local.get $slot)))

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
  (:locals ($pairs :object))
  ;; At this maximum 2*CAPACITY fits the private vector and the kernel's
  ;; immediate index range. A private candidate starts completely empty.
  (wat-fail-when #@(i32.gt_u (local.get $capacity) (i32.const 134217728)) :allocation)
  #@(local.set $pairs (call $vector-allocate (i32.shl (local.get $capacity) (i32.const 1))))
  #@(if (local.get $tiny)
    (then (return (array.new_fixed $vector 6
      (ref.i31 (i32.const 0)) (ref.null eq) (local.get $pairs)
      (ref.i31 (i32.const 0)) (ref.i31 (i32.const 0)) (ref.null eq)))))
  #@(array.new_fixed $vector 6
    (call $array-numeric-new (i32.const 6) (local.get $capacity) (i64.const 0))
    (call $array-numeric-new (i32.const 4) (local.get $capacity) (i64.const 0))
    (local.get $pairs)
    (ref.i31 (i32.const 0)) (ref.i31 (i32.const 0)) (ref.null eq)))

(define-runtime-function $strong-hash-current-p
    (($table (ref $hash-table)) ($storage :nullable-object) ($prior :nullable-object)
     ($epoch :nullable-object) ($version i64))
    (i32)
  #@(i32.and (i64.eq (local.get $version) (struct.get $hash-table $hash-version (local.get $table)))
    (i32.and (ref.eq (local.get $storage) (struct.get $obj $c (local.get $table)))
      (i32.and (ref.eq (local.get $prior) (struct.get $hash-table $hash-source (local.get $table)))
        (ref.eq (local.get $epoch) (struct.get $hash-table $hash-epoch (local.get $table)))))))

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
    (($table (ref $hash-table)) ($observed :nullable-object) ($prior :nullable-object)
     ($epoch :nullable-object) ($version i64))
    (i32)
  #@(call $thread-checkpoint)
  #@(call $strong-hash-current-p (local.get $table) (local.get $observed) (local.get $prior) (local.get $epoch) (local.get $version)))

;; Probe results are live slots, complemented insertion slots, or these
;; sentinels outside the private array's index range.
(defconstant +strong-hash-retry+ -2147483648)
(defconstant +strong-hash-full+ -2147483647)

;; The owner has already established the private array shapes. Scan one
;; segment without Lisp array dispatch or boxing the index and full hash.
(define-runtime-function $strong-hash-flat-event
    (($controls (ref $packed-vector)) ($hashes (ref $packed-vector))
     ($hash i32) ($step i32) ($mask i32)) (i32)
  (:locals ($home i32) ($stop i32) ($slot i32) ($control i32)
           ($fingerprint i32) ($wide-hash i64))
  #@(local.set $home (i32.and (local.get $hash) (local.get $mask)))
  #@(local.set $stop (i32.add (i32.or (local.get $step) (i32.const 31)) (i32.const 1)))
  #@(if (i32.gt_u (local.get $stop) (struct.get $packed-vector $dimension (local.get $controls)))
    (then (local.set $stop (struct.get $packed-vector $dimension (local.get $controls)))))
  #@(local.set $fingerprint (i32.add (i32.const 2) (i32.shr_u (local.get $hash) (i32.const 25))))
  #@(local.set $wide-hash (i64.extend_i32_u (local.get $hash)))
  #@(block $done (loop $scan
    (br_if $done (i32.ge_u (local.get $step) (local.get $stop)))
    (local.set $slot (i32.and (i32.add (local.get $home) (local.get $step)) (local.get $mask)))
    (local.set $control (call $packed-octet (local.get $controls) (local.get $slot)))
    (if (i32.lt_u (local.get $control) (i32.const 2)) (then (return (local.get $step))))
    (if (i32.eq (local.get $control) (local.get $fingerprint))
      (then
        (if (i64.eq (call $packed-fixnum (local.get $hashes) (local.get $slot)) (local.get $wide-hash))
          (then (return (local.get $step))))))
    (local.set $step (i32.add (local.get $step) (i32.const 1)))
    (br $scan)))
  #@(i32.xor (local.get $step) (i32.const -1)))

;; Independent proper lists with identical elements compare EQUAL. A false
;; result is inconclusive; the ordinary comparator receives the original keys.
(define-runtime-function $strong-hash-identical-spines-p
    (($left :nullable-object) ($right :nullable-object)) (i32)
  (:locals ($item :nullable-object) ($steps i32))
  #@(block $general (loop $spine
    (br_if $general (i32.eqz (ref.test (ref $cons) (local.get $left))))
    (br_if $general (i32.eqz (ref.test (ref $cons) (local.get $right))))
    (local.set $item (struct.get $cons $car (ref.cast (ref $cons) (local.get $left))))
    (br_if $general (i32.eqz (ref.eq (local.get $item)
      (struct.get $cons $car (ref.cast (ref $cons) (local.get $right))))))
    (br_if $general (i32.eqz (call $lisp-value-p (local.get $item))))
    (local.set $left (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $left))))
    (local.set $right (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $right))))
    (if (i32.and (ref.is_null (local.get $left)) (ref.is_null (local.get $right)))
      (then (return (i32.const 1))))
    (local.set $steps (i32.add (local.get $steps) (i32.const 1)))
    (br_if $general (i32.eq (local.get $steps) (i32.const 24)))
    (br $spine)))
  #@(i32.const 0))

(define-runtime-function $strong-hash-match
    (($table (ref $hash-table)) ($test i32) ($key :nullable-object) ($candidate :nullable-object)) (i32)
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
    (then (return (ref.eq (local.get $key) (local.get $candidate)))))
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eql)))
    (then (return_call $eql (local.get $key) (local.get $candidate))))
  #@(if (i32.eq (local.get $test) (i32.const ,+custom-hash-test+))
    (then (return (i32.eqz (ref.is_null (call $hash-callback-primary
      (struct.get $hash-table $hash-predicate (local.get $table))
      (local.get $key) (local.get $candidate) (i32.const 1)))))))
  ;; EQUAL extends EQL for selected aggregates. A float takes the EQL result.
  #@(if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'equal)))
    (then
      (if (call $strong-hash-identical-spines-p (local.get $key) (local.get $candidate))
        (then (return (i32.const 1))))
      (if (i32.le_u (i32.sub (call $tag (local.get $key)) (i32.const 3)) (i32.const 1))
        (then (return_call $eql (local.get $key) (local.get $candidate))))))
  #@(return_call $hash-key-match (local.get $test) (local.get $key) (local.get $candidate)))

(define-runtime-function $strong-hash-probe-slot
    (($table (ref $hash-table)) ($observed :nullable-object) ($prior :nullable-object)
     ($epoch :nullable-object) ($version i64)
     ($storage :nullable-object) ($key :nullable-object) ($hash i32) ($test i32)) (i32)
  (:locals ($descriptor (ref $vector)) ($pairs (ref $vector))
           ($controls :nullable-object) ($control-bytes (ref $packed-vector)) ($hashes (ref $packed-vector))
           ($step i32) ($event i32) ($slot i32) ($control i32) ($capacity i32)
           ($mask i32) ($home i32) ($reusable i32) ($live i32) ($match i32))
  #@(local.set $descriptor (call $vector-data (local.get $storage)))
  #@(local.set $controls (array.get $vector (local.get $descriptor) (i32.const 0)))
  #@(local.set $pairs (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 2))))
  #@(if (call $scalar-integer-p (local.get $controls))
    (then
      (local.set $mask (i32.wrap_i64 (call $scalar-integer-value (local.get $controls))))
      (local.set $live (local.get $mask))
      (block $tested (loop $tiny
        (br_if $tested (i32.eqz (local.get $live)))
        ;; TEST=0 is reserved for a known-new mapping in a private candidate.
        (br_if $tested (i32.eqz (local.get $test)))
        (local.set $slot (i32.ctz (local.get $live)))
        (local.set $match (call $strong-hash-match (local.get $table) (local.get $test) (local.get $key)
          (array.get $vector (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1)))))
        (if (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $observed) (local.get $prior)
          (local.get $epoch) (local.get $version)))
          (then (return (i32.const ,+strong-hash-retry+))))
        (if (local.get $match) (then (return (local.get $slot))))
        (local.set $live (i32.and (local.get $live) (i32.sub (local.get $live) (i32.const 1))))
        (br $tiny)))
      (if (i32.eq (local.get $mask) (i32.const 255))
        (then (return (i32.const ,+strong-hash-full+))))
      (return (i32.xor (i32.ctz (i32.xor (local.get $mask) (i32.const 255))) (i32.const -1)))))
  #@(local.set $control-bytes (ref.cast (ref $packed-vector)
    (local.get $controls)))
  #@(local.set $hashes (ref.cast (ref $packed-vector)
    (array.get $vector (local.get $descriptor) (i32.const 1))))
  #@(local.set $capacity (i32.shr_u (call $vector-length (local.get $pairs)) (i32.const 1)))
  #@(local.set $mask (i32.sub (local.get $capacity) (i32.const 1)))
  #@(local.set $home (i32.and (local.get $hash) (local.get $mask)))
  #@(local.set $reusable (i32.const -1))
  #@(block $exhausted (loop $flat
    (br_if $exhausted (i32.eq (local.get $step) (local.get $capacity)))
    (if (i32.and (i32.ne (local.get $step) (i32.const 0))
          (i32.eqz (i32.and (local.get $step) (i32.const 31))))
      (then (if (i32.eqz (call $strong-hash-checkpoint (local.get $table) (local.get $observed) (local.get $prior)
          (local.get $epoch) (local.get $version)))
        (then (return (i32.const ,+strong-hash-retry+))))))
    (local.set $event (call $strong-hash-flat-event (local.get $control-bytes) (local.get $hashes)
      (local.get $hash) (local.get $step) (local.get $mask)))
    (if (i32.lt_s (local.get $event) (i32.const 0))
      (then (local.set $step (i32.xor (local.get $event) (i32.const -1))) (br $flat)))
    (local.set $slot (i32.and (i32.add (local.get $home) (local.get $event)) (local.get $mask)))
    (local.set $control (call $packed-octet (local.get $control-bytes) (local.get $slot)))
    (if (i32.eqz (local.get $control))
      (then (return (i32.xor (select (local.get $slot) (local.get $reusable)
        (i32.lt_s (local.get $reusable) (i32.const 0))) (i32.const -1)))))
    (if (i32.eq (local.get $control) (i32.const 1))
      (then (if (i32.lt_s (local.get $reusable) (i32.const 0))
        (then (local.set $reusable (local.get $slot)))))
      (else (if (local.get $test)
        (then
          (local.set $match (call $strong-hash-match (local.get $table) (local.get $test) (local.get $key)
            (array.get $vector (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1)))))
          (if (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $observed) (local.get $prior)
            (local.get $epoch) (local.get $version)))
            (then (return (i32.const ,+strong-hash-retry+))))
          (if (local.get $match) (then (return (local.get $slot))))))))
    (local.set $step (i32.add (local.get $event) (i32.const 1)))
    (br $flat)))
  #@(select (i32.const ,+strong-hash-full+) (i32.xor (local.get $reusable) (i32.const -1))
    (i32.lt_s (local.get $reusable) (i32.const 0))))

(define-runtime-function $strong-hash-observe
    (($key :nullable-object) ($table (ref $hash-table)) ($insert i32))
    (:nullable-object :nullable-object :nullable-object :nullable-object i64 i32 i32 i32)
  (:locals ($storage :nullable-object) ($epoch :nullable-object) ($version i64)
           ($prior :nullable-object) ($found :nullable-object)
           ($old-slot i32) ($function :nullable-object) ($test i32) ($hash i32) ($slot i32))
  #@(loop $retry
    (local.set $test (struct.get $hash-table $hash-test-kind (local.get $table)))
    (local.set $function (struct.get $hash-table $hash-function (local.get $table)))
    (local.set $hash (i32.const 0))
    ;; Callback hashes never select the tiny layout. Observe the live
    ;; backing after the callback, which can edit or replace it.
    (if (i32.eqz (ref.is_null (local.get $function)))
      (then (local.set $hash (call $hash-callback-code (local.get $function) (local.get $key)))))
    (local.set $storage (struct.get $obj $c (local.get $table)))
    (local.set $prior (struct.get $hash-table $hash-source (local.get $table)))
    (local.set $found (local.get $storage))
    (local.set $epoch (struct.get $hash-table $hash-epoch (local.get $table)))
    (local.set $version (struct.get $hash-table $hash-version (local.get $table)))
    (if (i32.and (ref.is_null (local.get $function))
        (if (result i32) (ref.is_null (local.get $storage))
          (then (i32.and (local.get $insert) (i32.eqz (call $strong-hash-tiny-test-p (local.get $test)))))
          (else (i32.eqz (call $scalar-integer-p
            (array.get $vector (call $vector-data (local.get $storage)) (i32.const 0)))))))
      (then
        (local.set $hash (call $strong-placement-hash (local.get $test) (local.get $key)))
        (br_if $retry (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $storage) (local.get $prior)
          (local.get $epoch) (local.get $version))))))
    (local.set $slot (if (result i32) (ref.is_null (local.get $storage))
      (then (i32.const -1))
      (else (call $strong-hash-probe-slot (local.get $table) (local.get $storage) (local.get $prior) (local.get $epoch)
        (local.get $version) (local.get $storage) (local.get $key) (local.get $hash) (local.get $test)))))
    (br_if $retry (i32.eq (local.get $slot) (i32.const ,+strong-hash-retry+)))
    (if (i32.and (i32.lt_s (local.get $slot) (i32.const 0))
                  (i32.eqz (ref.is_null (local.get $prior))))
      (then
        (local.set $old-slot (call $strong-hash-probe-slot (local.get $table) (local.get $storage)
          (local.get $prior) (local.get $epoch) (local.get $version)
          (local.get $prior) (local.get $key) (local.get $hash) (local.get $test)))
        (br_if $retry (i32.eq (local.get $old-slot) (i32.const ,+strong-hash-retry+)))
        (if (i32.ge_s (local.get $old-slot) (i32.const 0))
          (then (local.set $slot (local.get $old-slot))
                (local.set $found (local.get $prior)))))))
  #@(local.get $storage) #@(local.get $prior) #@(local.get $found) #@(local.get $epoch) #@(local.get $version)
  #@(local.get $test) #@(local.get $hash) #@(local.get $slot))

(define-runtime-function $strong-hash-rebuild
    (($table (ref $hash-table)) ($source :nullable-object) ($epoch :nullable-object) ($version i64)
     ($capacity i32) ($test i32)) (:nullable-object)
  (:locals ($destination :object) ($descriptor (ref $vector)) ($pairs (ref $vector))
           ($controls :nullable-object) ($hashes (ref null $packed-vector))
           ($key :nullable-object) ($value :nullable-object) ($hash i32) ($placement i32)
           ($slot i32) ($stop i32) ($offset i32) ($tiny i32))
  #@(local.set $destination (call $strong-hash-new (local.get $capacity) (i32.const 0)))
  #@(local.set $descriptor (call $vector-data (local.get $source)))
  #@(local.set $pairs (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 2))))
  #@(local.set $controls (array.get $vector (local.get $descriptor) (i32.const 0)))
  #@(local.set $stop (i32.shr_u (call $vector-length (local.get $pairs)) (i32.const 1)))
  #@(local.set $tiny (call $scalar-integer-p (local.get $controls)))
  #@(if (i32.eqz (local.get $tiny))
    (then (local.set $hashes (ref.cast (ref $packed-vector)
      (array.get $vector (local.get $descriptor) (i32.const 1))))))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $slot) (local.get $stop)))
    (if (i32.eqz (i32.and (local.get $slot) (i32.const 31)))
      (then (if (i32.eqz (call $strong-hash-checkpoint (local.get $table) (local.get $source) (ref.null eq)
        (local.get $epoch) (local.get $version)))
        (then (return (ref.null eq))))))
    (if (call $strong-hash-live-p (local.get $controls) (local.get $slot))
      (then
        (local.set $offset (i32.shl (local.get $slot) (i32.const 1)))
        (local.set $key (array.get $vector (local.get $pairs) (local.get $offset)))
        (local.set $value (array.get $vector (local.get $pairs) (i32.add (local.get $offset) (i32.const 1))))
        (local.set $hash (if (result i32) (local.get $tiny)
          (then (call $strong-placement-hash (local.get $test) (local.get $key)))
          (else (i32.wrap_i64 (call $packed-fixnum (ref.as_non_null (local.get $hashes)) (local.get $slot))))))
        (if (i32.and (local.get $tiny) (i32.eqz (call $strong-hash-current-p (local.get $table)
          (local.get $source) (ref.null eq) (local.get $epoch) (local.get $version))))
          (then (return (ref.null eq))))
        (local.set $placement (call $strong-hash-probe-slot (local.get $table) (local.get $source) (ref.null eq)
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

(define-runtime-function $strong-hash-read
    (($key :nullable-object) ($table (ref $hash-table)) ($default :nullable-object) ($observe i32))
    (:nullable-object i32)
  (:locals ($storage :nullable-object) ($slot i32) ($controls :nullable-object)
           ($descriptor (ref $vector)) ($pairs (ref $vector)) ($live i32) ($control i32) ($hit i32)
           ($test i32) ($word i32) ($budget i32) ($tail :nullable-object) ($candidate :nullable-object)
           ($mask i32) ($step i32))
  ;; Mark a bounded read when the entry checkpoint has sufficient credit
  ;; and no pending delivery. Always execute the checkpoint itself. Status
  ;; 0 means absent, 1 means present, and 2 + physical key offset records
  ;; a completed nonpolling hit when the caller requested the observation.
  #@(local.set $hit (i32.const 1))
  #@(if (local.get $observe)
    (then (local.set $hit (i32.add (i32.const 1)
      (i32.eq (call $native-work-limit (i32.const 2)) (i32.const 2))))))
  #@(call $thread-checkpoint)
  ;; A standard test compares a symbol, including NIL, by identity and
  ;; uses the same placement word as EQ. EQUAL cons keys use a separate walk.
  #@(block $ordinary
    (local.set $test (struct.get $hash-table $hash-test-kind (local.get $table)))
    (if (i32.ne (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
      (then
        (if (ref.test (ref $cons) (local.get $key))
          (then (br_if $ordinary (i32.ne (local.get $test) (i32.const ,(runtime-symbol-id 'equal)))))
          (else
            (br_if $ordinary (i32.eqz (i32.or (ref.is_null (local.get $key))
              (call $header-symbol-p (local.get $key)))))
            (br_if $ordinary (i32.eqz (call $hash-standard-test-id (local.get $test))))
            (local.set $test (i32.const ,(runtime-symbol-id 'eq)))))))
    (br_if $ordinary (i32.eqz (ref.is_null (struct.get $hash-table $hash-function (local.get $table)))))
    (br_if $ordinary (i32.eqz (ref.is_null (struct.get $hash-table $hash-source (local.get $table)))))
    (local.set $storage (struct.get $obj $c (local.get $table)))
    (br_if $ordinary (ref.is_null (local.get $storage)))
    (local.set $descriptor (call $vector-data (local.get $storage)))
    (local.set $controls (array.get $vector (local.get $descriptor) (i32.const 0)))
    (local.set $pairs (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 2))))
    (if (i32.eqz (call $scalar-integer-p (local.get $controls)))
      (then
        (if (i32.eq (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
          (then
            (call $placement-check-key (local.get $key))
            (local.set $word (call $placement-identity-word (local.get $key))))
          (else
            (call $placement-identity-prefix (local.get $key) (i32.const ,+placement-hash-offset+) (i32.const ,+placement-hash-budget+))
            (local.set $budget) (local.set $word) (local.set $tail)
            (br_if $ordinary (i32.or (i32.eqz (ref.is_null (local.get $tail))) (i32.eqz (local.get $budget))))
            (local.set $word (call $placement-mix-atom (local.get $word) (i32.const 0)))))
        (local.set $mask (i32.sub (i32.shr_u (call $vector-length (local.get $pairs)) (i32.const 1)) (i32.const 1)))
        (local.set $slot (i32.and (call $hash-avalanche32 (local.get $word)) (local.get $mask)))
        (block $found (loop $probe
          (local.set $control (call $strong-hash-control (local.get $controls) (local.get $slot)))
          (if (i32.eqz (local.get $control)) (then (return (local.get $default) (i32.const 0))))
          (if (i32.gt_u (local.get $control) (i32.const 1))
            (then
              (local.set $candidate (array.get $vector (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1))))
              (br_if $found (ref.eq (local.get $key) (local.get $candidate)))))
          ;; An EQUAL cons can match at home even with distinct spines.
          ;; An inconclusive comparison needs the ordinary structural test.
          (if (i32.ne (local.get $test) (i32.const ,(runtime-symbol-id 'eq)))
            (then
              (br_if $ordinary (i32.eq (local.get $control) (i32.const 1)))
              (br_if $found (call $strong-hash-identical-spines-p (local.get $key) (local.get $candidate)))
              (br $ordinary)))
          (local.set $step (i32.add (local.get $step) (i32.const 1)))
          (br_if $ordinary (i32.eq (local.get $step) (i32.const 8)))
          (local.set $slot (i32.and (i32.add (local.get $slot) (i32.const 1)) (local.get $mask)))
          (br $probe)))
        (local.set $slot (i32.shl (local.get $slot) (i32.const 1)))
        (return (array.get $vector (local.get $pairs) (i32.add (local.get $slot) (i32.const 1)))
          (select (i32.add (local.get $slot) (i32.const 2)) (i32.const 1) (i32.eq (local.get $hit) (i32.const 2))))))
    (br_if $ordinary (i32.ne (local.get $test) (i32.const ,(runtime-symbol-id 'eq))))
    (local.set $live (i32.wrap_i64 (call $scalar-integer-value (local.get $controls))))
    (loop $tiny
      (if (i32.eqz (local.get $live)) (then (return (local.get $default) (i32.const 0))))
      (local.set $slot (i32.shl (i32.ctz (local.get $live)) (i32.const 1)))
      (if (ref.eq (local.get $key) (array.get $vector (local.get $pairs) (local.get $slot)))
        (then (return (array.get $vector (local.get $pairs) (i32.add (local.get $slot) (i32.const 1)))
          (select (i32.add (local.get $slot) (i32.const 2)) (i32.const 1) (i32.eq (local.get $hit) (i32.const 2))))))
      (local.set $live (i32.and (local.get $live) (i32.sub (local.get $live) (i32.const 1))))
      (br $tiny)))
  #@(call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 0))
  #@(local.set $slot) #@(drop) #@(drop) #@(drop) #@(drop)
  #@(local.set $storage) #@(drop) #@(drop)
  #@(if (i32.lt_s (local.get $slot) (i32.const 0))
    (then (return (local.get $default) (i32.const 0))))
  #@(array.get $vector (call $strong-hash-pairs (local.get $storage))
    (i32.add (i32.shl (local.get $slot) (i32.const 1)) (i32.const 1)))
  #@(i32.const 1))

(define-runtime-function $strong-hash-lookup
    (($key :nullable-object) ($table (ref $hash-table)) ($default :nullable-object))
    (:nullable-object i32)
  #@(return_call $strong-hash-read (local.get $key) (local.get $table) (local.get $default) (i32.const 0)))

(defconstant +strong-hash-migration-minimum+ 128)
(defconstant +strong-hash-migration-budget+ 32)

(define-runtime-function $strong-hash-live-count (($storage :nullable-object)) (i32)
  #@(i32.wrap_i64 (call $scalar-integer-value
    (array.get $vector (call $vector-data (local.get $storage)) (i32.const 3)))))

(define-runtime-function $strong-hash-reset-migration
    (($table (ref $hash-table)) ($source :nullable-object)) ()
  #@(struct.set $hash-table $hash-source (local.get $table) (local.get $source))
  #@(struct.set $hash-table $hash-source-slot (local.get $table) (i32.const 0))
  #@(struct.set $hash-table $hash-destination-step (local.get $table) (i32.const 0)))

(define-runtime-function $strong-hash-migration-slice (($table (ref $hash-table))) (i32)
  (:locals ($source :nullable-object) ($destination :nullable-object)
           ($source-desc (ref $vector)) ($destination-desc (ref $vector)) ($source-pairs (ref $vector))
           ($source-controls (ref $packed-vector)) ($destination-controls (ref $packed-vector))
           ($source-hashes (ref $packed-vector)) ($key :nullable-object) ($value :nullable-object)
           ($slot i32) ($step i32) ($remaining i32) ($hash i64) ($mask i32)
           ($offset i32) ($placement i32))
  #@(local.set $source (struct.get $hash-table $hash-source (local.get $table)))
  #@(if (ref.is_null (local.get $source)) (then (return (i32.const 0))))
  #@(block $retire
    (br_if $retire (i32.eqz (call $strong-hash-live-count (local.get $source))))
    (local.set $destination (struct.get $obj $c (local.get $table)))
    (local.set $source-desc (call $vector-data (local.get $source)))
    (local.set $destination-desc (call $vector-data (local.get $destination)))
    (local.set $source-controls (ref.cast (ref $packed-vector) (array.get $vector (local.get $source-desc) (i32.const 0))))
    (local.set $source-hashes (ref.cast (ref $packed-vector) (array.get $vector (local.get $source-desc) (i32.const 1))))
    (local.set $source-pairs (call $vector-data
      (array.get $vector (local.get $source-desc) (i32.const 2))))
    (local.set $destination-controls (ref.cast (ref $packed-vector) (array.get $vector (local.get $destination-desc) (i32.const 0))))
    (local.set $mask (i32.sub (struct.get $packed-vector $dimension (local.get $destination-controls)) (i32.const 1)))
    (local.set $slot (struct.get $hash-table $hash-source-slot (local.get $table)))
    (local.set $step (struct.get $hash-table $hash-destination-step (local.get $table)))
    (local.set $remaining (i32.const ,+strong-hash-migration-budget+))
    (block $pause (loop $scan
      (br_if $retire (i32.eq (local.get $slot) (struct.get $packed-vector $dimension (local.get $source-controls))))
      (br_if $pause (i32.eqz (local.get $remaining)))
      (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
      (if (i32.gt_u (call $packed-octet (local.get $source-controls) (local.get $slot))
            (i32.const 1))
        (then
          (local.set $hash (call $packed-fixnum (local.get $source-hashes) (local.get $slot)))
          (loop $probe
            (br_if $pause (i32.eqz (local.get $remaining)))
            (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
            (local.set $placement (i32.and (local.get $mask)
              (i32.add (i32.wrap_i64 (local.get $hash)) (local.get $step))))
            (if (i32.gt_u (call $packed-octet (local.get $destination-controls)
                  (local.get $placement)) (i32.const 1))
              (then (local.set $step (i32.add (local.get $step) (i32.const 1))) (br $probe))))
          (local.set $offset (i32.shl (local.get $slot) (i32.const 1)))
          (local.set $key (array.get $vector (local.get $source-pairs) (local.get $offset)))
          (local.set $value (array.get $vector (local.get $source-pairs)
            (i32.add (local.get $offset) (i32.const 1))))
          ;; A place and its source value are consumed within the same
          ;; callback-free interval. Count stays constant across the move.
          (call $strong-hash-edited (local.get $table))
          (call $strong-hash-layout-edited (local.get $table))
          (drop (call $strong-hash-slot-install-cl (local.get $destination)
            (ref.i31 (local.get $placement)) (local.get $key) (local.get $value) (call $int64 (local.get $hash))))
          (drop (call $strong-hash-slot-remove-cl (local.get $source) (ref.i31 (local.get $slot))))))
      (local.set $step (i32.const 0))
      (local.set $slot (i32.add (local.get $slot) (i32.const 1)))
      (br $scan)))
    ;; A prior destination slot was live when skipped and can only turn
    ;; into a tombstone. Lookup at the eventual slot retains reachability.
    (struct.set $hash-table $hash-source-slot (local.get $table) (local.get $slot))
    (struct.set $hash-table $hash-destination-step (local.get $table) (local.get $step))
    (br_if $retire (i32.eqz (call $strong-hash-live-count (local.get $source))))
    (return (i32.const 1)))
  #@(call $strong-hash-edited (local.get $table))
  #@(call $strong-hash-layout-edited (local.get $table))
  #@(call $strong-hash-reset-migration (local.get $table) (ref.null eq))
  #@(i32.const 0))

(define-runtime-function $strong-hash-finish-migration (($table (ref $hash-table))) ()
  #@(block $done (loop $continue
    (br_if $done (i32.eqz (call $strong-hash-migration-slice (local.get $table))))
    (br_if $done (i32.eqz (call $strong-hash-checkpoint (local.get $table)
      (struct.get $obj $c (local.get $table))
      (struct.get $hash-table $hash-source (local.get $table))
      (struct.get $hash-table $hash-epoch (local.get $table))
      (struct.get $hash-table $hash-version (local.get $table)))))
    (br $continue))))

(define-runtime-function $strong-hash-put
    (($key :nullable-object) ($table (ref $hash-table)) ($value :nullable-object))
    (:nullable-object)
  (:locals ($source :nullable-object) ($prior :nullable-object) ($found :nullable-object)
           ($epoch :nullable-object) ($version i64) ($begin i32)
           ($destination :nullable-object) ($descriptor (ref $vector)) ($controls :nullable-object)
           ($test i32) ($hash i32) ($slot i32) ($capacity i32) ($tiny i32) ($limit i32)
           ($live i32) ($occupied i32))
  #@(call $thread-checkpoint)
  #@(loop $retry
    (call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 1))
    (local.set $slot) (local.set $hash) (local.set $test)
    (local.set $version) (local.set $epoch)
    (local.set $found) (local.set $prior) (local.set $source)
    (if (i32.ge_s (local.get $slot) (i32.const 0))
      (then
        (call $strong-hash-edited (local.get $table))
        (return (call $strong-hash-slot-replace-cl (local.get $found)
          (ref.i31 (local.get $slot)) (local.get $value)))))
    (local.set $destination (local.get $source))
    (local.set $begin (i32.const 0))
    (block $install
      (if (ref.is_null (local.get $source))
        (then
          (local.set $tiny (i32.and (call $strong-hash-tiny-test-p (local.get $test))
            (ref.is_null (struct.get $hash-table $hash-function (local.get $table)))))
          (local.set $capacity (if (result i32) (local.get $tiny)
            (then (i32.const 8)) (else (call $strong-hash-initial-capacity (local.get $table)))))
          (local.set $destination (call $strong-hash-new (local.get $capacity) (local.get $tiny)))
          (br $install)))
      (local.set $descriptor (call $vector-data (local.get $source)))
      (local.set $controls (array.get $vector (local.get $descriptor) (i32.const 0)))
      (if (call $scalar-integer-p (local.get $controls))
        (then
          (br_if $install (i32.ne (local.get $slot) (i32.const ,+strong-hash-full+)))
          (local.set $capacity (call $strong-hash-initial-capacity (local.get $table)))
          (local.set $hash (call $strong-placement-hash (local.get $test) (local.get $key)))
          (br_if $retry (i32.eqz (call $strong-hash-current-p (local.get $table) (local.get $source)
            (local.get $prior) (local.get $epoch) (local.get $version)))))
        (else
          (local.set $capacity (call $strong-hash-capacity (local.get $source)))
          (local.set $limit (call $strong-hash-load-limit (local.get $capacity)))
          (local.set $occupied (i32.wrap_i64 (call $scalar-integer-value
            (array.get $vector (local.get $descriptor) (i32.const 4)))))
          (if (i32.eqz (ref.is_null (local.get $prior)))
            (then (local.set $occupied (i32.add (local.get $occupied)
              (call $strong-hash-live-count (local.get $prior))))))
          (if (i32.ne (local.get $slot) (i32.const ,+strong-hash-full+))
            (then
              (br_if $install (i32.lt_u (local.get $occupied) (local.get $limit)))
              (br_if $install (call $strong-hash-control (local.get $controls)
                (i32.xor (local.get $slot) (i32.const -1))))))
          (if (i32.eqz (ref.is_null (local.get $prior)))
            (then
              (call $strong-hash-finish-migration (local.get $table))
              (br $retry)))
          (local.set $begin (i32.ge_u (local.get $capacity) (i32.const ,+strong-hash-migration-minimum+)))
          (local.set $live (i32.add (struct.get $obj $n (local.get $table)) (i32.const 1)))
          (if (i32.gt_u (local.get $live) (i32.shr_u (local.get $capacity) (i32.const 1)))
            (then
              (if (i32.lt_u (local.get $capacity) (i32.const 134217728))
                (then (local.set $capacity (i32.shl (local.get $capacity) (i32.const 1))))
                (else ,(wat-fail-when #@(i32.gt_u (local.get $live) (local.get $limit)) :allocation)))))))
      (local.set $destination (if (result (ref null eq)) (local.get $begin)
        (then (call $strong-hash-new (local.get $capacity) (i32.const 0)))
        (else (call $strong-hash-rebuild (local.get $table) (local.get $source)
          (local.get $epoch) (local.get $version) (local.get $capacity) (local.get $test)))))
      (br_if $retry (ref.is_null (local.get $destination))))
    (if (i32.eqz (ref.eq (local.get $source) (local.get $destination)))
      (then
        (local.set $slot (call $strong-hash-probe-slot (local.get $table) (local.get $source)
          (local.get $prior) (local.get $epoch) (local.get $version) (local.get $destination)
          (local.get $key) (local.get $hash) (i32.const 0)))
        (br_if $retry (i32.eq (local.get $slot) (i32.const ,+strong-hash-retry+)))))
    (call $strong-hash-edited (local.get $table))
    (call $strong-hash-layout-edited (local.get $table))
    (drop (call $strong-hash-slot-install-cl (local.get $destination)
      (ref.i31 (i32.xor (local.get $slot) (i32.const -1))) (local.get $key) (local.get $value)
      (call $int64 (i64.extend_i32_u (local.get $hash)))))
    (struct.set $obj $c (local.get $table) (local.get $destination))
    (struct.set $obj $n (local.get $table)
      (i32.add (struct.get $obj $n (local.get $table)) (i32.const 1)))
    (if (local.get $begin)
      (then (call $strong-hash-reset-migration (local.get $table) (local.get $source))))
    (if (i32.or (local.get $begin) (i32.eqz (ref.is_null (local.get $prior))))
      (then (drop (call $strong-hash-migration-slice (local.get $table))))))
  #@(local.get $value))


(define-runtime-function $strong-hash-remove
    (($key :nullable-object) ($table (ref $hash-table))) (:nullable-object)
  (:locals ($storage :nullable-object) ($slot i32))
  #@(call $thread-checkpoint)
  #@(call $strong-hash-observe (local.get $key) (local.get $table) (i32.const 0))
  #@(local.set $slot) #@(drop) #@(drop) #@(drop) #@(drop)
  #@(local.set $storage) #@(drop) #@(drop)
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
  #@(call $strong-hash-reset-migration (local.get $table) (ref.null eq))
  #@(struct.set $obj $n (local.get $table) (i32.const 0))
  #@(local.get $table))

(define-runtime-function $strong-hash-snapshot (($table (ref $hash-table))) ((ref null $strong-hash-scan))
  #@(if (i32.eqz (struct.get $obj $n (local.get $table)))
    (then (return (ref.null $strong-hash-scan))))
  (wat-fail-when #@(ref.is_null (struct.get $obj $c (local.get $table))) :malformed-form)
  #@(struct.new $strong-hash-scan (local.get $table)
    (ref.as_non_null (struct.get $obj $c (local.get $table)))
    (struct.get $hash-table $hash-source (local.get $table))
    (i32.const 0) (struct.get $hash-table $hash-layout-version (local.get $table))
    (struct.get $hash-table $hash-layout-epoch (local.get $table))))

(define-runtime-function $strong-hash-scan-current-p
    (($scan (ref $strong-hash-scan)) ($table (ref $hash-table))) (i32)
  #@(i32.and (ref.eq (struct.get $strong-hash-scan $storage (local.get $scan))
               (struct.get $obj $c (local.get $table)))
    (i32.and (ref.eq (struct.get $strong-hash-scan $prior (local.get $scan))
               (struct.get $hash-table $hash-source (local.get $table)))
      (i32.and
        (i64.eq (struct.get $strong-hash-scan $version (local.get $scan))
          (struct.get $hash-table $hash-layout-version (local.get $table)))
        (ref.eq (struct.get $strong-hash-scan $epoch (local.get $scan))
          (struct.get $hash-table $hash-layout-epoch (local.get $table)))))))

(defun cursor-vector-wat (target input &optional length)
  ;; Private vectors generally have no identity hash. Check the physical
  ;; bounds before their trailer read. A hashed vector needs the complete
  ;; shape check. A speculative caller must leave signaling to the frame.
  (let ((last (if length `(i32.const ,length)
                  `(i32.sub (array.len (local.get ,target)) (i32.const 1)))))
    (wat-fragment #@(local.set ,target (block $checked (result (ref $vector))
      (block $other (result (ref null eq))
        (local.set ,target (br_on_cast_fail $other (ref null eq) (ref $vector) ,input))
        (if ,(if length `(i32.eq (array.len (local.get ,target)) (i32.const ,(1+ length)))
                 `(i32.le_u ,last (i32.const 536870910)))
          (then (drop (br_if $checked (local.get ,target)
            (ref.is_null (array.get $vector (local.get ,target) ,last))))))
        (drop (br_if $checked (local.get ,target)
          (i32.ge_s (call $vector-shape-length (local.get ,target)) (i32.const 0))))
        (ref.null eq))
      (drop)
      (br $invalid))))))

;; Both a single step and a nonservicing group use these exact physical
;; checks. The caller owns progress, invalidation and error timing.
(define-runtime-section strong-hash-cursor-select-wat ()
  #@(br_if $miss (i32.eqz (call $strong-hash-scan-current-p (local.get $scan) (local.get $table))))
  #@(br_if $miss (i32.eqz (struct.get $obj $n (local.get $table))))
  ;; NEXT spans both generations. SLOT indexes the selected descriptor.
  #@(local.set $next (struct.get $strong-hash-scan $next (local.get $scan)))
  #@(local.set $slot (local.get $next))
  (cursor-vector-wat '$descriptor '(struct.get $strong-hash-scan $storage (local.get $scan)) 5)
  ;; A cursor's canonical GC shape alone does not establish a valid
  ;; descriptor, control mask or physical pair offset.
  #@(br_if $invalid (i32.lt_u (call $vector-length (local.get $descriptor)) (i32.const 3)))
  (cursor-vector-wat '$pairs '(array.get $vector (local.get $descriptor) (i32.const 2)))
  #@(local.set $capacity (i32.shr_u (call $vector-length (local.get $pairs)) (i32.const 1)))
  #@(if (i32.ge_u (local.get $slot) (local.get $capacity))
    (then
      (br_if $miss (ref.is_null (struct.get $strong-hash-scan $prior (local.get $scan))))
      (local.set $slot (i32.sub (local.get $slot) (local.get $capacity)))
      ,(cursor-vector-wat '$descriptor '(struct.get $strong-hash-scan $prior (local.get $scan)) 5)
      (br_if $invalid (i32.lt_u (call $vector-length (local.get $descriptor)) (i32.const 3)))
      ,(cursor-vector-wat '$pairs '(array.get $vector (local.get $descriptor) (i32.const 2)))
      (local.set $capacity (i32.shr_u (call $vector-length (local.get $pairs)) (i32.const 1)))
      (br_if $miss (i32.ge_u (local.get $slot) (local.get $capacity))))))

(define-runtime-section strong-hash-cursor-mask-wat ()
  ;; Tiny tables have an eight-bit mask and no prior generation.
  ;; Both flat generations contain whole blocks of sixteen bytes,
  ;; so NEXT and SLOT have the same lane. Skip empty (0) and deleted (1).
  #@(local.set $controls (array.get $vector (local.get $descriptor) (i32.const 0)))
  #@(local.set $live
    (if (result i32) (ref.test (ref $packed-vector) (local.get $controls))
      (then
        ;; PACKED-CAPACITY for complete octet blocks. The checked
        ;; pair vector already bounds CAPACITY below the array limit.
        (local.set $packed (ref.cast (ref $packed-vector) (local.get $controls)))
        (local.set $blocks (struct.get $packed-vector $blocks (local.get $packed)))
        (br_if $invalid (i32.or
          (i32.or (i32.ne (struct.get $packed-vector $kind (local.get $packed)) (i32.const 6))
                  (i32.gt_u (struct.get $packed-vector $hash (local.get $packed)) (i32.const 67108863)))
          (i32.or (i32.ne (struct.get $packed-vector $dimension (local.get $packed)) (local.get $capacity))
            (i32.or (i32.and (local.get $capacity) (i32.const 15))
              (i32.ne (array.len (local.get $blocks)) (i32.shr_u (local.get $capacity) (i32.const 4)))))))
        (i8x16.bitmask (i8x16.gt_u
          (array.get $array-blocks (local.get $blocks) (i32.shr_u (local.get $slot) (i32.const 4)))
          (i8x16.splat (i32.const 1)))))
      (else
        (br_if $invalid (i32.ne (local.get $capacity) (i32.const 8)))
        ,(wat-decode-scalar-integer '$controls '$mask '$invalid)
        (br_if $invalid (i64.gt_u (local.get $mask) (i64.const 255)))
        (i32.wrap_i64 (local.get $mask)))))
  #@(local.set $live (i32.shr_u (local.get $live) (i32.and (local.get $slot) (i32.const 15)))))

;; Framed callers pass zero. A speculative caller offers two outstanding
;; observations for CALL and APPLY. Only a fully validated in-block hit can
;; debit that work and commit NEXT. Every other outcome leaves the cursor,
;; work budget and ambient values untouched for the ordinary operation.
(define-runtime-function $strong-hash-snapshot-step (($scan (ref $strong-hash-scan)) ($units i32))
    ((ref null $strong-hash-scan) :nullable-object :nullable-object i32)
  (:locals ($table (ref $hash-table)) ($descriptor (ref $vector)) ($pairs (ref $vector))
           ($controls :nullable-object) ($packed (ref $packed-vector)) ($blocks (ref $array-blocks))
           ($next i32) ($slot i32) ($capacity i32) ($polled i32) ($mask i64)
           ($live i32) ($skip i32) ($offset i32) ($key :nullable-object) ($value :nullable-object))
  #@(local.set $table (struct.get $strong-hash-scan $owner (local.get $scan)))
  #@(local.set $polled (i32.const -1))
  #@(block $miss (block $invalid
    (loop $generation
      ,(strong-hash-cursor-select-wat)
      (loop $advance
        ;; Reload the roots, position and storage after service. A nested
        ;; step can move NEXT. Do not service this same position twice.
        (if (i32.eqz (i32.and (local.get $next) (i32.const 31)))
          (then
            (if (local.get $units)
              (then (local.set $units (i32.const 3)))
              (else (if (i32.ne (local.get $next) (local.get $polled))
                (then (local.set $polled (local.get $next))
                  (call $thread-checkpoint)
                  (br $generation)))))))
        ,(strong-hash-cursor-mask-wat)
        (if (i32.eqz (local.get $live))
          (then
            (br_if $miss (i32.or (local.get $units) (i32.lt_u (local.get $capacity) (i32.const 16))))
            (local.set $next (i32.add (i32.or (local.get $next) (i32.const 15)) (i32.const 1)))
            (struct.set $strong-hash-scan $next (local.get $scan) (local.get $next))
            (local.set $slot (i32.add (i32.or (local.get $slot) (i32.const 15)) (i32.const 1)))
            (br_if $advance (i32.lt_u (local.get $slot) (local.get $capacity)))
            (br $generation)))
        (local.set $skip (i32.ctz (local.get $live)))
        (local.set $offset (i32.shl (i32.add (local.get $slot) (local.get $skip)) (i32.const 1)))
        (local.set $key (array.get $vector (local.get $pairs) (local.get $offset)))
        (local.set $value (array.get $vector (local.get $pairs) (i32.add (local.get $offset) (i32.const 1))))
        (if (local.get $units) (then
          (br_if $miss (i32.eqz (i32.and (call $lisp-value-p (local.get $key))
                                         (call $lisp-value-p (local.get $value)))))
          ,(native-bounded-work-debit-wat '(local.get $units))))
        (struct.set $strong-hash-scan $next (local.get $scan)
          (i32.add (i32.add (local.get $next) (local.get $skip)) (i32.const 1)))
        (return (local.get $scan) (local.get $key) (local.get $value) (i32.const 1)))))
    (if (i32.eqz (local.get $units)) (then ,(wat-fail :malformed-form))))
  #@(ref.null $strong-hash-scan) #@(ref.null eq) #@(ref.null eq) #@(i32.const 0))


(define-runtime-section strong-hash-storage-wat ()
  #@(type $strong-hash-scan (struct
    (field $owner (ref $hash-table))
    (field $storage (ref eq))
    (field $prior (ref null eq))
    (field $next (mut i32))
    (field $version i64)
    (field $epoch (ref null eq))))
  ($strong-hash-flat-event)
  ($strong-hash-identical-spines-p) ($strong-hash-match)
  ($strong-hash-slot-install-cl) ($strong-hash-slot-replace-cl) ($strong-hash-slot-remove-cl)
  ($strong-hash-pairs) ($strong-hash-capacity)
  ($strong-hash-control) ($strong-hash-live-p) ($strong-hash-tiny-test-p)
  ($strong-hash-load-limit) ($strong-hash-initial-capacity) ($strong-hash-new)
  ($strong-hash-current-p) ($strong-hash-edited) ($strong-hash-layout-edited) ($strong-hash-checkpoint)
  ($strong-hash-probe-slot) ($strong-hash-observe) ($strong-hash-rebuild)
  ($strong-hash-live-count) ($strong-hash-reset-migration) ($strong-hash-migration-slice)
  ($strong-hash-finish-migration) ($strong-hash-read) ($strong-hash-lookup) ($strong-hash-put) ($strong-hash-remove) ($strong-hash-clear)
  ($strong-hash-snapshot) ($strong-hash-scan-current-p) ($strong-hash-snapshot-step))
