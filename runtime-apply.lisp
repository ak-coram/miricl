;;;; Closure application and builtin function dispatch.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun wat-apply-frame (expression &optional (owner '$name) outer)
  ;; Reuse a bounded ring, restoring overwritten entries on return as well as
  ;; nonlocal exits. Most pushes reuse a vacant slot.
  (runtime-wat-sequence
    #@(local.set $backtrace-depth (global.get $backtrace-depth))
    #@(local.set $backtrace-frame (call $push-backtrace-frame
      (local.tee $backtrace-slot ,(backtrace-slot-wat '(local.get $backtrace-depth))) (local.get ,(or outer owner))))
    ;; Two adjacent Lisp activations can share the dynamic root snapshot
    ;; if no guest call or checkpoint can intervene. Keep both names live.
    (if outer
        #@(local.set $inner-frame (call $push-backtrace-frame
          (local.tee $inner-slot ,(backtrace-slot-wat '(i32.add (local.get $backtrace-depth) (i32.const 1))))
          (local.get ,owner)))
        "")
    #@(global.set $backtrace-depth (i32.add (local.get $backtrace-depth) (i32.const ,(if outer 2 1))))
    #@(call $clear-values)
    (wat-dynamic-call expression
      :cleanup #@(block
        ,@(when outer '((call $replace-backtrace-frame (local.get $inner-slot) (local.get $inner-frame))))
        (call $replace-backtrace-frame (local.get $backtrace-slot) (local.get $backtrace-frame))
        (global.set $backtrace-depth (local.get $backtrace-depth))))))

(define-runtime-function $apply0
    (($name :nullable-object) ($args :nullable-object))
    (:nullable-object)
  #@(return_call $apply0-mode (local.get $name) (local.get $args) (i32.const 0)))

(define-runtime-function $apply0-mode
    (($name :nullable-object) ($args :nullable-object) ($ieee i32))
    (:nullable-object)
  ;; Internal APPLY owns raw slot storage. Exported native/JS call adapters
  ;; snapshot foreign raw arrays before arriving here or reaching a checkpoint.
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (call $native-validate-packet (ref.cast (ref $objects) (local.get $args)))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(return_call $apply0-ready-mode (local.get $name) (local.get $args) (local.get $ieee)))

;; Only checked internal callers enter after raw admission and the application
;; checkpoint. Keeping the ordinary owner here also serves speculative misses.
(define-runtime-function $apply0-ready
    (($name :nullable-object) ($args :nullable-object))
    (:nullable-object)
  #@(return_call $apply0-ready-mode (local.get $name) (local.get $args) (i32.const 0)))

(define-runtime-function $apply0-ready-mode
    (($name :nullable-object) ($args :nullable-object) ($ieee i32))
    (:nullable-object)
  (:locals ($scope-snapshot (ref $objects))
           ($thrown i32)
           ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object)
           ($result :nullable-object))
  ;; Resolved native functions already carry a typed entry. Preserve the same
  ;; dynamic cleanup and backtrace frame while bypassing generic dispatch.
  (wat-apply-frame
    #@(if (result (ref null eq)) (ref.test (ref $native-function) (local.get $name))
      (then
        ;; A listed packet owns its ingress and the site of its arity check.
        (if (result (ref null eq))
            (i32.or (ref.test (ref $native-debug-function) (local.get $name))
              (ref.is_null (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $name)))))
          (then (call $native-checked-value
            (call_ref $native-entry (extern.convert_any (local.get $name)) (extern.convert_any (local.get $args))
              (struct.get $native-function $entry (ref.cast (ref $native-function) (local.get $name))))))
          (else (call $native-checked-value
            (call $native-shared-entry (extern.convert_any (local.get $name))
              (extern.convert_any (local.get $args)))))))
      (else (call $apply1-mode (local.get $name) (local.get $args) (local.get $ieee))))))

;; Fixed callbacks can use their local operands for direct structure calls
;; and shared attached native entries. Selection permits a framed call.
;; Loop and leaf paths separately reject listed functions.
(define-runtime-function $callback-entry
    (($name :nullable-object) ($count i32)) ((ref null $native-function))
  (:locals ($function (ref $native-function)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $name))))
    (local.set $function (ref.cast (ref $native-function) (local.get $name)))
    (br_if $miss (f64.ne (struct.get $obj $f (local.get $function))
      (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
    (br_if $miss (ref.is_null (struct.get $native-function $direct (local.get $function))))
    (return (local.get $function)))
  #@(ref.null $native-function))

(defun runtime-callback-wat (parameters)
  (let* ((arguments (loop for p in parameters collect (list 'local.get p)))
         (count (length arguments))
         (slots (append arguments (make-list (- 4 count) :initial-element '(ref.null eq))))
         (checks (loop for argument in arguments collect
                       `(br_if $ordinary (i32.eqz (call $lisp-value-p ,argument)))))
         (spine (reduce (lambda (item tail) (list 'call '$cons item tail))
                        arguments :from-end t :initial-value '(ref.null eq))))
    (runtime-wat-sequence
      ;; Select the debugger envelope before its checkpoint, as APPLY does.
      #@(local.set $debug (global.get $debug-evaluating))
      #@(block $ordinary
        (br_if $ordinary (local.get $debug))
        (if (global.get $thread-active) (then (call $thread-checkpoint)))
        ,(fixed-structure-call-wat '(local.get $name) (list 'i32.const count) 0)
        (block $try-scalar
          (local.set $function (br_on_null $try-scalar
            (call $callback-entry (local.get $name) (i32.const ,count))))
          ,@checks
          (return_call $native-direct-full (local.get $function) ,@slots))
        ;; Check the live attachment after the checkpoint. The callback
        ;; owns its positional operands, but must admit each one.
        (br_if $ordinary (i32.eqz (ref.test (ref $native-scalar-function) (local.get $name))))
        (br_if $ordinary (global.get $debug-evaluating))
        (local.set $scalar (ref.cast (ref $native-scalar-function) (local.get $name)))
        (br_if $ordinary (i32.eqz ,(native-scalar-resident-p-wat)))
        (br_if $ordinary (struct.get $obj $n (local.get $scalar)))
        (br_if $ordinary (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $scalar)))))
        ,@checks
        (return_call $native-scalar-full (local.get $scalar)
            (i32.const ,count) ,@slots (ref.null eq)))
      #@(local.set $args ,spine)
      #@(if (local.get $debug)
        (then (return_call $debug-apply (local.get $name) (local.get $args) (i32.const 0))))
      #@(return_call $apply0-ready (local.get $name) (local.get $args)))))

(defmacro define-runtime-callback (name &rest parameters)
  `(define-runtime-function ,name
       (($name :nullable-object) ,@(loop for p in parameters collect (list p :nullable-object)))
       (:nullable-object)
     (:locals ($function (ref $native-function)) ($scalar (ref $native-scalar-function))
              ($debug i32) ($args :nullable-object))
     (runtime-callback-wat ',parameters)))

(define-runtime-callback $callback0)
(define-runtime-callback $callback1 $a)
(define-runtime-callback $callback2 $a $b)
(define-runtime-callback $callback3 $a $b $c)
(define-runtime-callback $callback4 $a $b $c $d)

;; Selection is private and bounded. Enter only if the existing checks
;; on both slots still hold and no work can run before frame installation.
(define-runtime-function $fixed-list-map-code
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object) ($units i32)) (i32)
  (:locals ($mapping i32) ($id i32))
  #@(block $miss
    (local.set $id (call $native-builtin-id (local.get $name)))
    (br_if $miss (i32.lt_s (local.tee $mapping (call $list-map-code (local.get $id))) (i32.const 0)))
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.shl (local.get $id) (i32.const 1))))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $a))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $b))))
    (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
    (return (local.get $mapping)))
  #@(i32.const -1))

(define-runtime-function $native-list-map
    (($name :nullable-object) ($function :nullable-object) ($source :nullable-object) ($mapping i32)
     ($flags i32)) (externref)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(drop ,(wat-apply-frame (map-one-list-wat)))
  #@(call $clear-values)
  ;; A list mapper always returns exactly one value. A tail transfer
  ;; therefore has the same transport as an ordinary primary demand.
  #@(if (i32.eqz (local.get $flags))
    (then (local.set $result (call $cons (local.get $result) (ref.null eq)))))
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-list-map-full
    (($name :nullable-object) ($function :nullable-object) ($source :nullable-object) ($mapping i32))
    (:nullable-object)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (wat-apply-frame (map-one-list-wat))
  #@(call $clear-values))

(define-runtime-function $fixed-byte-apply
    (($name :nullable-object) ($id i32) ($a :nullable-object) ($b :nullable-object)) (externref)
  (:locals ($spec (ref $cons)) ($size :nullable-object) ($position :nullable-object)
           ($field i64) ($field-kind i32) ($predicate i32) ($result :nullable-object))
  ;; CALL2 has checked the operands, run its checkpoint and selected the
  ;; ordinary APPLY entry. Retain APPLY0's checkpoint before the frame and
  ;; any reads of the bytespec. The admitted ID bounds the canonical lookup.
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    (br_if $ordinary (i32.ne (struct.get $obj $n (ref.cast (ref $obj) (local.get $name)))
      (i32.add (local.get $id) (i32.const 1))))
    (block $framed
      ;; The admitted paths do bounded work with no guest calls or polls.
      ;; Clear values before constructing the result, including a fresh cons
      ;; for BYTE or a boxed integer when LDB needs one.
      (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'byte)))
        (then
          (br_if $framed (i32.eqz (i32.and
            (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b)))))
          (br_if $framed (i32.lt_s (i32.or
            (i31.get_s (ref.cast (ref i31) (local.get $a)))
            (i31.get_s (ref.cast (ref i31) (local.get $b)))) (i32.const 0)))
          (call $clear-values)
          (return (extern.convert_any (call $cons (local.get $a) (local.get $b))))))
      ,(wat-symbol-branch '(local.get $id) '(ldb ldb-test mask-field)
        (runtime-wat-sequence
          ;; Observe the live slots after the second checkpoint. A miss
          ;; leaves the original arguments for the ordinary checked worker.
          #@(br_if $framed (i32.eqz (ref.test (ref $cons) (local.get $a))))
          #@(local.set $spec (ref.cast (ref $cons) (local.get $a)))
          #@(local.set $size (struct.get $cons $car (local.get $spec)))
          #@(local.set $position (struct.get $cons $cdr (local.get $spec)))
          #@(local.set $predicate (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'ldb-test))))
          #@(call $try-word-integer-field (local.get $b) (local.get $size) (local.get $position)
            (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'mask-field))) (i32.const 0))
          #@(local.set $field-kind)
          #@(local.set $field)
          #@(br_if $framed (i32.eqz (local.get $field-kind)))
          #@(call $clear-values)
          #@(return (extern.convert_any (call $word-integer-field-value
            (local.get $b) (local.get $field) (local.get $field-kind) (local.get $predicate)))))))
    (return_call $fixed-byte-apply-framed (local.get $name) (local.get $id) (local.get $a) (local.get $b)))
  ;; Resume the original ordinary entry after its checkpoint.
  #@(local.set $result (call $apply0-ready (local.get $name)
    (call $cons2 (local.get $a) (local.get $b) (ref.null eq))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $fixed-byte-apply-framed
    (($name :nullable-object) ($id i32) ($a :nullable-object) ($b :nullable-object)) (externref)
  (:locals ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32)
           ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(drop ,(wat-apply-frame #@(call $binary-byte-operation (local.get $id) (local.get $a) (local.get $b))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(defun $spread-arguments ()
  (runtime-function-definition '$spread-arguments
    (wat-fragment (miricl-cross:runtime-kernel-wat '$spread-arguments 'miricl-runtime:spread-call-arguments))))

;; Physical APPLY adaptation copies a validated public final spine into owned
;; storage. Raw callers just checked every outer slot and the minimum width
;; of two, or rebuilt that packet from checked exact operands. No service
;; or callback may intervene between those checks and the spread.
(define-runtime-function $native-spread-arguments (($args :nullable-object)) (:nullable-object)
  (:locals ($source (ref null $objects)) ($count i32))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $args)))
    (then (return (call $spread-arguments (local.get $args)))))
  #@(local.set $source (ref.cast (ref $objects) (local.get $args)))
  #@(local.set $count (array.len (local.get $source)))
  #@(return_call $native-spread-list (local.get $source)
    (i32.sub (local.get $count) (i32.const 2))
    (array.get $objects (local.get $source) (i32.sub (local.get $count) (i32.const 1)))))

;; SOURCE is an owned checked packet, or NIL when PREFIX is zero. Validate and
;; copy the public tail in one nonpolling interval, before the selected call.
(define-runtime-function $native-spread-list
    (($source (ref null $objects)) ($prefix i32) ($tail :nullable-object)) (:nullable-object)
  (:locals ($tail-count i32) ($total i32))
  ;; Reuse the proper-list walk's count immediately, before any callback or
  ;; checkpoint can mutate the public final spine.
  #@(local.set $tail-count (call $checked-apply-tail (local.get $tail)))
  (wat-fail-when #@(i32.ge_u (local.get $tail-count) (i32.sub (i32.const 65536) (local.get $prefix))) :malformed-form)
  #@(local.set $total (i32.add (local.get $prefix) (local.get $tail-count)))
  #@(return_call $copy-apply-arguments
    (local.get $source) (local.get $prefix) (local.get $tail) (local.get $total)))

;; The caller admitted exactly TOTAL minus PREFIX conses and owns the interval
;; until this copy ends. A dotted tail leaves callers on their list path.
(define-runtime-function $copy-apply-arguments
    (($source (ref null $objects)) ($prefix i32) ($tail :nullable-object) ($total i32)) ((ref null $objects))
  (:locals ($data (ref $objects)) ($index i32))
  #@(local.set $data (array.new_default $objects (local.get $total)))
  #@(block $prefix-done (loop $copy-prefix
    (br_if $prefix-done (i32.eq (local.get $index) (local.get $prefix)))
    (array.set $objects (local.get $data) (local.get $index)
      (array.get $objects (local.get $source) (i32.add (local.get $index) (i32.const 1))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy-prefix)))
  #@(block $done (loop $copy-tail
    (br_if $done (i32.eq (local.get $index) (local.get $total)))
    (array.set $objects (local.get $data) (local.get $index)
      (struct.get $cons $car (ref.cast (ref $cons) (local.get $tail))))
    (local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy-tail)))
  #@(if (result (ref null $objects)) (ref.is_null (local.get $tail))
    (then (local.get $data)) (else (ref.null $objects))))

;; A bounded, nonpolling read of the final public spine. Never commit
;; a prefix of a malformed or long list. The original operands stay live
;; in the caller until it selects the ordinary error or packet path.
(define-runtime-function $native-apply-slots
    (($count i32) ($a :nullable-object) ($b :nullable-object) ($tail :nullable-object))
    (:nullable-object :nullable-object :nullable-object :nullable-object i32)
  (:locals ($prefix i32) ($index i32) ($scan :nullable-object) ($item :nullable-object)
           ($c :nullable-object) ($d :nullable-object))
  #@(local.set $prefix (i32.sub (local.get $count) (i32.const 2)))
  #@(if (i32.eqz (local.get $prefix))
    (then (local.set $tail (local.get $a)) (local.set $a (ref.null eq)))
    (else (if (i32.eq (local.get $prefix) (i32.const 1))
      (then (local.set $tail (local.get $b)) (local.set $b (ref.null eq))))))
  #@(local.set $index (local.get $prefix))
  #@(local.set $scan (local.get $tail))
  #@(block $long
    (block $done (loop $extract
      (br_if $done (ref.is_null (local.get $scan)))
      (br_if $long (i32.eq (local.get $index) (i32.const 4)))
      (br_if $long (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $item (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
      (br_if $long (i32.eqz (call $lisp-value-p (local.get $item))))
      (if (i32.eqz (local.get $index)) (then (local.set $a (local.get $item)))
        (else (if (i32.eq (local.get $index) (i32.const 1)) (then (local.set $b (local.get $item)))
          (else (if (i32.eq (local.get $index) (i32.const 2)) (then (local.set $c (local.get $item)))
            (else (local.set $d (local.get $item))))))))
      (local.set $scan (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $scan))))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $extract)))
    (return (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $index)))
  ;; The prefix slots are untouched. On a miss, return them and the
  ;; original tail with the complemented prefix length for the full check.
  #@(local.get $a) #@(local.get $b) #@(local.get $tail) #@(ref.null eq)
  #@(i32.xor (local.get $prefix) (i32.const -1)))

;; The outer APPLY frame is live. A due callee checkpoint must see the
;; private snapshot, including operands the eventual worker might ignore.
(define-runtime-function $native-spread-fallback
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($index i32) ($ieee i32)) (:nullable-object)
  (:locals ($prefix i32) ($args :nullable-object))
  #@(local.set $args (block $packet (result (ref null eq))
    (if (i32.ge_s (local.get $index) (i32.const 0))
      (then
        ,(fixed-structure-call-wat '(local.get $name) '(local.get $index) 1)
        (br $packet (call $generic-recent-small-packet (local.get $index)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
    (local.set $prefix (i32.xor (local.get $index) (i32.const -1)))
    (call $native-spread-list (if (result (ref null $objects)) (local.get $prefix)
      (then (array.new_fixed $objects 3 (local.get $name) (local.get $a) (local.get $b)))
      (else (ref.null $objects))) (local.get $prefix) (local.get $c))))
  #@(if (ref.test (ref $native-scalar-function) (local.get $name))
    (then (return_call $native-apply-list-selected (local.get $name) (local.get $args))))
  #@(return_call $apply-mode (local.get $name) (local.get $args) (local.get $ieee)))

(defun native-apply-slots-wat ()
  (runtime-wat-sequence
    #@(call $native-apply-slots (local.get $count) (local.get $first) (local.get $second) (local.get $last))
    #@(local.set $index) #@(local.set $d) #@(local.set $c) #@(local.set $b) #@(local.set $a)))

;; An ordinary caller already owns APPLY's frame. The checked IEEE entry
;; can transfer both activations to one cleanup owner if the callee's
;; checkpoint cannot service work. On a miss, establish the outer frame
;; before reporting errors, servicing work or invoking arbitrary code.
(defun native-small-packet-apply-wat (paired)
  (let ((fallback `($native-spread-fallback (local.get $name) (local.get $a) (local.get $b)
                    (local.get $c) (local.get $d) (local.get $index)
                    ,(if paired '(i32.const 1) '(local.get $ieee)))))
    (runtime-wat-sequence
      (native-apply-slots-wat)
      #@(block $miss
        (br_if $miss (i32.lt_s (local.get $index) (i32.const 0)))
        (if (ref.test (ref $native-scalar-function) (local.get $name))
          (then
            (br_if $miss (global.get $debug-evaluating))
            ,(native-short-scalar-wat '$index 1 (if paired :spread :full))))
        (local.set $body (br_on_null $miss (call $callback-entry (local.get $name) (local.get $index))))
        ,(native-bounded-work-debit-wat '(i32.const 1))
        (local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
        (local.set $usage (call $native-packet-usage (local.get $code) (local.get $index)))
        (return_call ,(if paired '$native-ordinary-spread '$native-ordinary-full)
          (local.get $body)
          ,@(native-masked-local-slots-wat) ,@(when paired '((local.get $outer) (local.get $flags)))))
      (if paired
          (runtime-wat-sequence
            #@(drop ,(wat-apply-frame #@(call ,@fallback) '$outer))
            (native-ieee-result-wat))
          #@(return_call ,@fallback)))))

(define-runtime-function $native-small-packet-apply
    (($count i32) ($name :nullable-object) ($first :nullable-object) ($second :nullable-object)
     ($last :nullable-object) ($ieee i32)) (:nullable-object)
  (:locals ($index i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
           ($body (ref $native-function)) ($code (ref $native-direct-code)) ($usage i32)
           ($scalar (ref $native-scalar-function)))
  (native-small-packet-apply-wat nil))

;; Both exact entry points have checked the canonical APPLY identity.
;; Recover it immediately and unpack the same width and mode as the direct ABI.
(define-runtime-function $native-ieee-apply-ready
    (($name :nullable-object) ($first :nullable-object) ($second :nullable-object)
     ($last :nullable-object) ($flags i32)) (externref)
  (:locals ($outer :nullable-object) ($count i32)
           ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object)
           ($index i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
           ($body (ref $native-function)) ($code (ref $native-direct-code)) ($usage i32)
           ($scalar (ref $native-scalar-function)))
  #@(local.set $outer ,(native-canonical-apply-wat))
  #@(local.set $count (i32.shr_u (local.get $flags) (i32.const 2)))
  #@(local.set $flags (i32.and (local.get $flags) (i32.const 3)))
  (native-small-packet-apply-wat t))

;; A canonical APPLY tail call has no outer Lisp frame. Only its first
;; dispatch checkpoint is prepaid. Build the private argument packet
;; before the target's checkpoint and leave live selection, the wrapper
;; and full-value forwarding to the tail dispatcher.
(define-runtime-function $native-ieee-apply-tail
    (($count i32) ($name :nullable-object) ($first :nullable-object)
     ($second :nullable-object) ($last :nullable-object)) (externref)
  (:locals ($index i32) ($a :nullable-object) ($b :nullable-object)
           ($c :nullable-object) ($d :nullable-object))
  (native-apply-slots-wat)
  #@(return_call $native-tail-dispatch-mode (local.get $name)
    (if (result (ref null eq)) (i32.ge_s (local.get $index) (i32.const 0))
      (then (call $generic-recent-small-packet (local.get $index)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
      ;; Discard the partial extraction. Rebuild the checked outer packet
      ;; and validate the entire original tail as in ordinary dispatch.
      (else (call $native-spread-arguments (call $generic-recent-small-packet
        (local.get $count) (local.get $name) (local.get $first) (local.get $second) (local.get $last)))))
    (i32.const 0) (i32.const 1)))

;; Select only after P3: a public list may have changed since validation, while
;; a packet snapshot is privately owned. Failed bounded extraction keeps the
;; original arguments and ordinary postcheckpoint binder, including its errors.
(define-runtime-function $native-apply-list-selected
    (($name :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($function (ref $native-function)) ($data (ref null $objects))
           ($scan :nullable-object) ($item :nullable-object) ($count i64) ($index i32) ($size i32)
           ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
  #@(if (global.get $debug-evaluating)
    (then (return_call $apply (local.get $name) (local.get $args))))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (call $native-validate-packet (ref.cast (ref $objects) (local.get $args)))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.test (ref $native-function) (local.get $name))))
    (local.set $function (ref.cast (ref $native-function) (local.get $name)))
    (br_if $ordinary (i32.and (ref.is_null (struct.get $native-function $direct (local.get $function)))
      (i32.eqz (ref.test (ref $native-scalar-function) (local.get $function)))))
    (if (ref.test (ref $objects) (local.get $args))
      (then
        (local.set $data (ref.cast (ref $objects) (local.get $args)))
        (local.set $size (array.len (local.get $data)))
        (br_if $ordinary (i32.gt_u (local.get $size) (i32.const 4))))
      (else (local.set $scan (local.get $args))))
    (block $done (loop $extract
      (if (ref.is_null (local.get $data))
        (then
          (br_if $done (ref.is_null (local.get $scan)))
          (br_if $ordinary (i32.eq (local.get $index) (i32.const 4)))
          (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $scan))))
          (local.set $item (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
          (local.set $scan (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $scan)))))
        (else
          (br_if $done (i32.eq (local.get $index) (local.get $size)))
          (local.set $item (array.get $objects (local.get $data) (local.get $index)))))
      (br_if $ordinary (i32.eqz (call $lisp-value-p (local.get $item))))
      (if (i32.eqz (local.get $index)) (then (local.set $a (local.get $item)))
        (else (if (i32.eq (local.get $index) (i32.const 1)) (then (local.set $b (local.get $item)))
          (else (if (i32.eq (local.get $index) (i32.const 2)) (then (local.set $c (local.get $item)))
            (else (local.set $d (local.get $item))))))))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $extract)))
    (if (ref.test (ref $native-scalar-function) (local.get $function))
      (then
        (br_if $ordinary (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $function)))))
        (br_if $ordinary (i32.eqz (call $native-scalar-owner-p
          (ref.cast (ref $native-scalar-function) (local.get $function)))))
        (return_call $native-scalar-full (ref.cast (ref $native-scalar-function) (local.get $function))
            (local.get $index) (local.get $a) (local.get $b) (local.get $c) (local.get $d)
            (ref.null eq))))
    (br_if $ordinary (f64.ne (struct.get $obj $f (local.get $function))
      (f64.convert_i32_u (i32.add (local.get $index) (i32.const 2)))))
    ;; No callback or poll separates extraction, current-entry admission and
    ;; the shared executor's independently authenticated leaf permission.
    (return_call $native-direct-full (local.get $function)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
  ;; A short proper spine can use the boxed native binder's indexed packet
  ;; after P3, when the shared input's current values have been observed.
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $args)))
    (then
      ;; The postcheckpoint boundary admits finite dotted private REST tails.
      ;; The packet copy below declines those tails and keeps the original.
      (local.set $count (call $checked-spine-count (local.get $args) (i32.const 3)))
      (block $ordinary-spine
        (br_if $ordinary-spine (global.get $debug-evaluating))
        (br_if $ordinary-spine (i64.gt_u
          (local.get $count) (i64.const 8)))
        (br_if $ordinary-spine (i32.eqz (ref.test (ref $native-function) (local.get $name))))
        (br_if $ordinary-spine (ref.test (ref $native-debug-function) (local.get $name)))
        (br_if $ordinary-spine (i32.eqz (ref.is_null
          (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $name))))))
        (local.set $data (call $copy-apply-arguments (ref.null $objects) (i32.const 0)
          (local.get $args) (i32.wrap_i64 (local.get $count))))
        (br_if $ordinary-spine (ref.is_null (local.get $data)))
        (local.set $args (local.get $data)))))
  #@(return_call $apply0-ready (local.get $name) (local.get $args)))

(define-runtime-function $native-short-apply-tail-p (($tail :nullable-object)) (i32)
  (:locals ($count i32) ($cell (ref $cons)))
  #@(block $miss (loop $next
    (if (ref.is_null (local.get $tail)) (then (return (i32.const 1))))
    (br_if $miss (i32.eq (local.get $count) (i32.const 5)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $tail))))
    (local.set $cell (ref.cast (ref $cons) (local.get $tail)))
    (br_if $miss (i32.eqz (call $lisp-value-p (struct.get $cons $car (local.get $cell)))))
    (local.set $tail (struct.get $cons $cdr (local.get $cell)))
    (local.set $count (i32.add (local.get $count) (i32.const 1)))
    (br $next)))
  #@(i32.const 0))

(define-runtime-function $native-prefixed-apply-ready
    (($name :nullable-object) ($target :nullable-object) ($first :nullable-object) ($second :nullable-object)
     ($tail :nullable-object) ($two i32)) (externref)
  (:locals ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32)
           ($backtrace-frame :nullable-object) ($result :nullable-object))
  ;; The fixed caller owns P1 and the nonservicing P2. Retain the shared
  ;; final spine for P3 and all subsequent observations by the callee.
  #@(drop ,(wat-apply-frame #@(call $apply (local.get $target)
    (call $cons (local.get $first) (if (result (ref null eq)) (local.get $two)
      (then (call $cons (local.get $second) (local.get $tail))) (else (local.get $tail)))))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

;; No-prefix APPLY has two existing transport observations: fixed CALL2 shares
;; its public tail and supplies P1; generic packet calls snapshot it without P1.
;; MODE bit zero selects primary demand; bit one preserves that fixed ABI.
(define-runtime-function $native-apply-list-ready
    (($function externref) ($arguments externref) ($mode i32)) (:nullable-object)
  (:locals ($name :nullable-object) ($args :nullable-object) ($outer :nullable-object)
           ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32)
           ($backtrace-frame :nullable-object) ($result :nullable-object))
  (wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 3)) :malformed-form)
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  #@(local.set $args (call $native-checked-value (local.get $arguments)))
  #@(local.set $outer (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'apply)) (i32.const 0)))
  ;; P1 belongs only to the original fixed CALL2 route.
  #@(if (i32.and (local.get $mode) (i32.const 2))
    (then (if (global.get $thread-active) (then (call $thread-checkpoint)))))
  #@(if (global.get $debug-evaluating)
    (then
      ;; Debugger evaluation retains the ordinary adapter and its entry owner.
      (local.set $result (call $apply (local.get $outer)
        (if (result (ref null eq)) (i32.and (local.get $mode) (i32.const 2))
          (then (call $cons (local.get $name) (call $cons (local.get $args) (ref.null eq))))
          (else (array.new_fixed $objects 2 (local.get $name) (local.get $args)))))))
    (else
      ;; P2 precedes installation of the outer APPLY frame, as in APPLY0.
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      ,(wat-apply-frame
        #@(block (result (ref null eq))
          (if (i32.and (local.get $mode) (i32.const 2))
            (then (drop (call $checked-apply-tail (local.get $args))))
            (else (local.set $args (call $native-spread-list (ref.null $objects) (i32.const 0) (local.get $args)))))
          (call $native-apply-list-selected (local.get $name) (local.get $args)))
        '$outer)
      (drop)))
  #@(local.get $result))

(define-runtime-function $native-apply-list
    (($function externref) ($arguments externref) ($mode i32)) (externref)
  (:export-raw "native-apply-list")
  (:locals ($result :nullable-object))
  #@(local.set $result
    (call $native-apply-list-ready (local.get $function) (local.get $arguments) (local.get $mode)))
  #@(if (i32.eqz (i32.and (local.get $mode) (i32.const 1)))
    (then (local.set $result (call $value-list (local.get $result)))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-apply-captured-list
    (($function externref) ($arguments externref)) (externref externref externref externref i32)
  (:export-raw "native-apply-captured-list")
  #@(call $native-capture-result
    (call $native-apply-list-ready (local.get $function) (local.get $arguments) (i32.const 0))
    (i32.const 1)))

(define-runtime-function $apply-source (($name :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($params :nullable-object) ($param :nullable-object) ($env :nullable-object) ($stop :nullable-object)
           ($bound i32))
  #@(block (result (ref null eq))
        (local.set $params (struct.get $obj $a (ref.cast (ref $obj) (local.get $name))))
        ;; Successful binding checks names and allocates private cells without a
        ;; callback or checkpoint. Retain its original environment as STOP.
        (local.set $env (local.tee $stop (call $function-name-or-env (local.get $name))))
        (block $done (loop $next
          (br_if $done (ref.is_null (local.get $params)))
          (local.set $param (call $car (local.get $params)))
          (if (i32.eq (call $id (local.get $param)) (i32.const ,(runtime-symbol-id '&rest)))
            (then
              (local.set $env (call $bind (local.get $env) (call $car (call $cdr (local.get $params))) (local.get $args)))
              (local.set $args (ref.null eq)) (br $done)))
          (if (ref.is_null (local.get $args))
            (then (drop (call $check-remaining-arity (local.get $params) (ref.null eq) (local.get $bound)))
              ,(wat-fail :wrong-arity)))
          (local.set $env (call $bind (local.get $env) (local.get $param) (call $car (local.get $args))))
          (local.set $bound (i32.add (local.get $bound) (i32.const 1)))
          ;; Each checked CAR above proved its current non-NIL cell. Successful
          ;; binding cannot callback or checkpoint before these same-cell reads.
          (local.set $args (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $args))))
          (local.set $params (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $params)))) (br $next)))
        (if (i32.eqz (ref.is_null (local.get $args)))
          (then (call $arity-count (i32.add (local.get $bound) (call $checked-apply-count (local.get $args)))
                  (local.get $bound) (local.get $bound))))
        (call $activate-bindings (local.get $env) (local.get $stop))
        (local.set $args (struct.get $obj $b (ref.cast (ref $obj) (local.get $name))))
        ;; Activation may checkpoint while resolving *PACKAGE*. Reload the
        ;; closure environment after it, excluding metadata on both reads.
        (return_call $body (local.get $args) (local.get $env) (call $function-name-or-env (local.get $name)))
  ))

(defun array-packet-access-wat ()
  '(call $native-fixed-array-result (local.get $id) (local.get $array) (local.get $i) (local.get $j)
    (local.get $k) (local.get $rank) (local.get $value) (local.get $write)))

(define-runtime-function $array-packet-result
    (($name :nullable-object) ($code i32) ($packet (ref $objects)) ($raw i32)) (:nullable-object i32)
  (:locals ($write i32) ($id i32) ($rank i32) ($array :nullable-object) ($i :nullable-object)
           ($j :nullable-object) ($k :nullable-object) ($value :nullable-object)
           ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $write (i32.lt_s (local.get $code) (i32.const 0)))
    (local.set $rank (i32.sub (array.len (local.get $packet)) (i32.add (local.get $write) (i32.const 1))))
    (br_if $miss (i32.gt_u (i32.sub (local.get $rank) (i32.const 2)) (i32.const 1)))
    (local.set $id (i32.sub (select (i32.sub (i32.const 0) (local.get $code)) (local.get $code)
      (local.get $write)) (i32.const 1)))
    (br_if $miss (i32.eqz (ref.eq (local.get $name) (array.get $objects (global.get $canonical-builtin-functions)
      (i32.add (i32.shl (local.get $id) (i32.const 1)) (local.get $write))))))
    (if (local.get $write) (then (local.set $value (array.get $objects (local.get $packet) (i32.const 0)))))
    (local.set $array (array.get $objects (local.get $packet) (local.get $write)))
    (local.set $i (array.get $objects (local.get $packet) (i32.add (local.get $write) (i32.const 1))))
    (local.set $j (array.get $objects (local.get $packet) (i32.add (local.get $write) (i32.const 2))))
    (local.set $k (if (result (ref null eq)) (i32.eq (local.get $rank) (i32.const 3))
      (then (array.get $objects (local.get $packet) (i32.add (local.get $write) (i32.const 3))))
      (else (ref.i31 (i32.const 0)))))
    (if (i32.eqz (call $native-ranked-arguments-p (local.get $array) (local.get $i) (local.get $j)
          (local.get $k) (local.get $value)))
      (then (br_if $miss (local.get $raw)) (call $native-validate-packet (local.get $packet))))
    (if (i32.eqz (local.get $raw)) (then (return ,(array-packet-access-wat))))
    ;; These slots are admitted and live in locals. Debit the raw application's
    ;; entry only when it cannot service. The ordinary frame owns any errors.
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return ,(wat-apply-frame
      #@(block $done (result (ref null eq))
        ,(array-packet-access-wat)
        (br_if $done) (drop)
        ;; On a miss no callback or service has occurred. Snapshot before
        ;; entering the general dispatcher, which may retain slots or yield.
        (call $apply1 (local.get $name) ,(native-object
          '(call $native-ingress-arguments (extern.convert_any (local.get $packet)))))))
      (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $checked-numeric-layout
    (($value :nullable-object) ($limit i32)) (:nullable-object)
  (:locals ($kind i32) ($child-limit i32) ($object (ref $obj)))
  ;; A valid Lisp header can still contain invalid numeric fields. A complex
  ;; number contains reals, and a ratio contains integers, so descending the
  ;; tower checks all component shapes and rejects cycles at bounded depth.
  ;; At the outer level the operation supplies its own ordinary type error.
  #@(if (ref.test (ref i31) (local.get $value)) (then (return (local.get $value))))
  #@(local.set $kind (call $tag (local.get $value)))
  #@(if (i32.lt_u (local.get $limit) (i32.const 5))
    (then ,(wat-fail-when #@(i32.ge_u (i32.sub (local.get $kind) (i32.const 1))
      (local.get $limit)) :malformed-form)))
  #@(if (i32.or (ref.test (ref $fixnum) (local.get $value)) (i32.eq (local.get $kind) (i32.const 1)))
    (then (call $check-integer-layout (local.get $value) (i32.const 1)) (return (local.get $value))))
  #@(if (i32.or (i32.eq (local.get $kind) (i32.const 2)) (i32.eq (local.get $kind) (i32.const 5)))
    (then
      (local.set $object (ref.cast (ref $obj) (local.get $value)))
      (local.set $child-limit (select (i32.const 1) (i32.const 4) (i32.eq (local.get $kind) (i32.const 2))))
      (drop (call $checked-numeric-layout (struct.get $obj $a (local.get $object)) (local.get $child-limit)))
      (drop (call $checked-numeric-layout (struct.get $obj $b (local.get $object)) (local.get $child-limit)))
      (if (i32.eq (local.get $kind) (i32.const 2))
        (then ,(wat-fail-when #@(i32.le_s (call $value-n (struct.get $obj $b (local.get $object)))
          (i32.const 0)) :malformed-form)))))
  #@(local.get $value))

;; A nonempty sum or product starts at its first argument. In particular,
;; adding an implicit positive zero could lose a negative zero.
(define-runtime-function $short-arithmetic
    (($op i32) ($count i32) ($value :nullable-object) ($ieee i32) ($args :nullable-object)) (:object)
  #@(if (i32.eqz (local.get $count))
    (then
      (if (i32.and (local.get $op) (i32.const 1))
        (then (call $arity-count (i32.const 0) (i32.const 1) (i32.const 2147483647))))
      (return (ref.i31 (i32.eq (local.get $op) (i32.const 2))))))
  #@(drop (call $numeric-argument-tag (local.get $value)
    (i32.add (i32.const ,(runtime-symbol-id '+)) (local.get $op)) (i32.const 1) (i32.const 1)))
  #@(if (i32.eq (local.get $op) (i32.const 1))
    (then (return_call $negate-number (ref.as_non_null (local.get $value)))))
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then (return_call $op-mode-arguments (local.get $op) (ref.i31 (i32.const 1))
      (local.get $value) (local.get $ieee) (local.get $args) (i32.const 1))))
  #@(ref.as_non_null (local.get $value)))

(define-runtime-function $packet-arithmetic
    (($op i32) ($packet (ref $objects)) ($count i32) ($ieee i32)) (:object)
  (:locals ($index i32) ($value :nullable-object) ($result :nullable-object)
           ($word i64) ($term i64) ($next i64))
  ;; APPLY owns the named frame and all slots. Keep an exact scalar prefix
  ;; until the first step needing the numeric tower. No operand is applied
  ;; twice, including when a later argument introduces float contagion.
  #@(block $general
    (block $scalar-miss
      (if (local.get $count)
        (then (local.set $value (array.get $objects (local.get $packet) (i32.const 0)))))
      (if (i32.le_u (local.get $count) (i32.const 1))
        (then (return_call $short-arithmetic (local.get $op) (local.get $count)
          (call $checked-numeric-layout (local.get $value) (i32.const 5)) (local.get $ieee) (local.get $packet))))
      (local.set $index (i32.const 1))
      (block $decoded
        (block $initial-miss
          ,(wat-decode-scalar-integer '$value '$word '$initial-miss)
          (br $decoded))
        (local.set $result (call $numeric-argument (call $checked-numeric-layout (local.get $value) (i32.const 5))
          (i32.add (i32.const ,(runtime-symbol-id '+)) (local.get $op)) (i32.const 1) (i32.const 1)))
        (br $general))
      (loop $scalar
        (if (i32.eq (local.get $index) (local.get $count))
          (then (return_call $int64 (local.get $word))))
        (local.set $value (array.get $objects (local.get $packet) (local.get $index)))
        ,(wat-decode-scalar-integer '$value '$term '$scalar-miss)
        (if (i32.lt_u (local.get $op) (i32.const 2))
          (then
            (local.set $next (if (result i64) (local.get $op)
              (then (i64.sub (local.get $word) (local.get $term)))
              (else (i64.add (local.get $word) (local.get $term)))))
            ;; On overflow the prefix and result have different signs.
            ;; The term shares the prefix sign for + and the result sign for -.
            (br_if $scalar-miss (i64.lt_s
              (i64.and (i64.xor (local.get $word) (local.get $next))
                (i64.xor (local.get $term) (select (local.get $word) (local.get $next) (local.get $op))))
              (i64.const 0))))
          (else (if (i32.eq (local.get $op) (i32.const 2))
            (then
              ;; Two signed 32-bit factors always fit. IMUL handles wider factors.
              (br_if $scalar-miss (i32.eqz (i32.and
                (i64.eq (local.get $word) (i64.extend_i32_s (i32.wrap_i64 (local.get $word))))
                (i64.eq (local.get $term) (i64.extend_i32_s (i32.wrap_i64 (local.get $term)))))))
              (local.set $next (i64.mul (local.get $word) (local.get $term))))
            (else
              (br_if $scalar-miss (i64.eqz (local.get $term)))
              (block $exact
                ;; Use unsigned reduction for MIN-I64, including MIN-I64 / -1.
                ;; Otherwise keep the remainder for the first fractional step.
                (local.set $next (i64.const 0))
                (if (i32.and (i64.ne (local.get $word) (i64.const -9223372036854775808))
                             (i64.ne (local.get $term) (i64.const -9223372036854775808)))
                  (then (br_if $exact (i64.eqz (local.tee $next (i64.rem_s (local.get $word) (local.get $term)))))))
                (local.set $result (call $scalar-ratio (local.get $word) (local.get $term) (local.get $next)))
                (local.set $index (i32.add (local.get $index) (i32.const 1)))
                (br_if $general (i32.lt_u (local.get $index) (local.get $count)))
                (return (ref.as_non_null (local.get $result))))
              (local.set $next (i64.div_s (local.get $word) (local.get $term)))))))
        (local.set $word (local.get $next))
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (br $scalar)))
    (local.set $result (call $int64 (local.get $word))))
  #@(loop $next-operand
    (local.set $result (call $op-mode-arguments (local.get $op) (local.get $result)
      (call $checked-numeric-layout (array.get $objects (local.get $packet) (local.get $index)) (i32.const 5))
      (local.get $ieee) (local.get $packet) (i32.add (local.get $index) (i32.const 1))))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (br_if $next-operand (i32.lt_u (local.get $index) (local.get $count))))
  #@(ref.as_non_null (local.get $result)))

(define-runtime-function $numeric-pair-test
    (($id i32) ($a :nullable-object) ($b :nullable-object) ($tag-a i32) ($tag-b i32)) (i32)
  (:locals ($cmp i32))
  (wat-symbol-branch '(local.get $id) '(= /=)
    (wat-fragment #@(return (i32.xor
      (call $numeric-equal-tagged (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))
        (local.get $tag-a) (local.get $tag-b))
      (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '/=)))))))
  #@(local.set $cmp (call $compare-reals-tagged
    (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $tag-a) (local.get $tag-b)))
  ;; MIN and MAX replace the selected operand only on strict improvement.
  (wat-symbol-case #@(local.get $id)
    ((< max) #@(return (i32.lt_s (local.get $cmp) (i32.const 0))))
    ((> min) #@(return (i32.gt_s (local.get $cmp) (i32.const 0))))
    (<= #@(return (i32.le_s (local.get $cmp) (i32.const 0)))))
  #@(i32.ge_s (local.get $cmp) (i32.const 0)))

(define-runtime-function $packet-comparison
    (($id i32) ($packet (ref $objects)) ($count i32)) (:nullable-object)
  (:locals ($index i32) ($other i32) ($distinct i32) ($numeric-equality i32) ($extreme i32)
           ($test i32) ($pair i32) ($tag-a i32) ($tag-b i32)
           ($selected :nullable-object) ($value :nullable-object))
  (wat-arity 1 2147483647 #@(local.get $count))
  #@(local.set $distinct (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '/=))))
  #@(local.set $numeric-equality (i32.or (local.get $distinct)
    (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '=)))))
  (wat-symbol-branch '(local.get $id) '(max min) (wat-fragment #@(local.set $extreme (i32.const 1))))
  #@(local.set $selected (call $checked-numeric-layout (array.get $objects (local.get $packet) (i32.const 0))
    (i32.const 5)))
  #@(local.set $tag-a (call $numeric-argument-tag (local.get $selected)
    (local.get $id) (i32.const 1) (local.get $numeric-equality)))
  #@(local.set $index (i32.const 1))
  #@(local.set $test (i32.const 1))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (local.set $value (call $checked-numeric-layout (array.get $objects (local.get $packet) (local.get $index))
      (i32.const 5)))
    (local.set $tag-b (call $numeric-argument-tag (local.get $value)
      (local.get $id) (i32.add (local.get $index) (i32.const 1)) (local.get $numeric-equality)))
    (local.set $other (i32.const 0))
    (loop $compare
      (if (local.get $distinct)
        (then
          (local.set $selected (array.get $objects (local.get $packet) (local.get $other)))
          (local.set $tag-a (call $number-tag (local.get $selected)))))
      (local.set $pair (call $numeric-pair-test (local.get $id) (local.get $selected) (local.get $value)
        (local.get $tag-a) (local.get $tag-b)))
      (local.set $test (i32.and (local.get $test) (local.get $pair)))
      ;; /= requires every pair, including nonadjacent operands.
      (local.set $other (i32.add (local.get $other) (i32.const 1)))
      (br_if $compare (i32.and (local.get $distinct) (i32.lt_u (local.get $other) (local.get $index)))))
    (if (i32.or (i32.eqz (local.get $extreme)) (local.get $pair))
      (then (local.set $selected (local.get $value)) (local.set $tag-a (local.get $tag-b))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(if (local.get $extreme) (then (return (local.get $selected))))
  #@(call $bool (local.get $test)))

;; A single &KEY parameter still accepts duplicates and :ALLOW-OTHER-KEYS.
;; Check the whole tail before effects. The first matching cell distinguishes
;; an explicit NIL from an absent argument.
(define-runtime-function $single-keyword-value
    (($args :nullable-object) ($id i32) ($default :nullable-object)) (:nullable-object)
  (:locals ($key :nullable-object) ($cell :nullable-object))
  #@(if (ref.is_null (local.get $args)) (then (return (local.get $default))))
  #@(local.set $key (call $symbol (local.get $id)))
  #@(drop (call $check-keywords-native (local.get $args)
    (call $cons (local.get $key) (ref.null eq)) (i32.const 0)))
  #@(local.set $cell (call $checked-property-cell (local.get $args) (local.get $key)))
  #@(if (ref.is_null (local.get $cell)) (then (return (local.get $default))))
  #@(call $car (local.get $cell)))

(define-runtime-function $apply1
    (($name :nullable-object) ($args :nullable-object))
    (:nullable-object)
  #@(return_call $apply1-mode (local.get $name) (local.get $args) (i32.const 0)))

(define-runtime-function $apply1-mode
    (($name :nullable-object) ($args :nullable-object) ($ieee i32))
    (:nullable-object)
  (:locals ($code i32) ($id i32) ($mapping i32)
           ($n i32)
           ($op i32)
           ($cmp i32)
           ($tag-a i32) ($numeric-equality i32) ($ordinal i32) ($other i32)
           ($a :nullable-object)
           ($b :nullable-object)
           ($result :nullable-object)
           ($rest :nullable-object)
           ($scan :nullable-object)
           ($env :nullable-object)
           ($params :nullable-object)
           ($binding :nullable-object)
           ($power :object)
           ($r :object)
           ($negative i32)
           ($packet (ref $objects)) ($bit-operation i32) ($bit-count i32)
           ($bit-index i32) ($bit-value :nullable-object) ($bit-word i64) ($bit-next i64))
  #@(if (call $symbolp (local.get $name))
      (then (local.set $name (call $fdefinition (local.get $name)))
        ;; Markers authenticate the actual callable, including a symbol
        ;; designator that has been rebound since the frame was entered.
        (if (global.get $backtrace-depth)
          (then (if (i32.or (i32.eqz (ref.is_null (call $native-location-code (local.get $name))))
                            (i32.eq (call $value-n (local.get $name)) (i32.const 2147483641)))
            (then (call $replace-backtrace-frame
              ,(backtrace-slot-wat)
              (local.get $name))))))))
  #@(if (i32.ne (call $tag (local.get $name)) (i32.const 8))
      (then (global.set $undefined-name (local.get $name))
            ,(wat-fail :undefined-function :function-designator #@(local.get $name))))
  #@(if (ref.test (ref $native-function) (local.get $name))
    (then (return (call $native-checked-value
      (call_ref $native-entry (extern.convert_any (local.get $name)) (extern.convert_any (local.get $args))
        (struct.get $native-function $entry (ref.cast (ref $native-function) (local.get $name))))))))
  ;; The resolved function has one immutable dispatch code.
  #@(local.set $code (struct.get $obj $n (ref.cast (ref $obj) (local.get $name))))
  #@(if (i32.eq (local.get $code) (i32.const 2147483645))
    (then (return_call $generic-apply (local.get $name) (local.get $args))))
  #@(if (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'funcall))))
    (then
      (call $native-check-arguments (extern.convert_any (local.get $args)) (i32.const 1) (i32.const -1))
      (return_call $apply-mode (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 0)))
        (call $native-packet-tail (local.get $args) (i32.const 1)) (local.get $ieee))))
  #@(if (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'apply))))
    (then
      (call $native-check-arguments (extern.convert_any (local.get $args)) (i32.const 2) (i32.const -1))
      (if (ref.test (ref $objects) (local.get $args))
        (then
          (local.set $packet (ref.cast (ref $objects) (local.get $args)))
          (if (i32.le_u (local.tee $n (array.len (local.get $packet))) (i32.const 4))
            (then (return_call $native-small-packet-apply (local.get $n)
              (array.get $objects (local.get $packet) (i32.const 0))
              (array.get $objects (local.get $packet) (i32.const 1))
              (if (result (ref null eq)) (i32.gt_u (local.get $n) (i32.const 2))
                (then (array.get $objects (local.get $packet) (i32.const 2))) (else (ref.null eq)))
              (if (result (ref null eq)) (i32.eq (local.get $n) (i32.const 4))
                (then (array.get $objects (local.get $packet) (i32.const 3))) (else (ref.null eq)))
              (local.get $ieee))))))
      (local.set $a (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 0))))
      (local.set $b (call $native-spread-arguments (local.get $args)))
      ;; Raw outer packets have already captured every final-spine slot.
      ;; A list splice shares its public tail and keeps the ordinary binder.
      (if (i32.and (ref.test (ref $objects) (local.get $b)) (ref.test (ref $native-scalar-function) (local.get $a)))
        (then (return_call $native-apply-list-selected (local.get $a) (local.get $b))))
      (return_call $apply-mode (local.get $a) (local.get $b) (local.get $ieee))))
  ;; HIR argument binders accept owned raw packets as well as Lisp lists.
  ;; APPLY0 has validated every raw slot before its checkpoint, independently
  ;; of whether the public HIR body contains CHECK-ARGUMENTS. A shared cons
  ;; spine can change at the checkpoint, so validate its current slots here.
  #@(if (i32.eq (local.get $code) (i32.const 2147483641))
    (then
      (if (ref.test (ref $cons) (local.get $args))
        (then (drop (call $checked-spine-count (local.get $args) (i32.const 3)))))
      (return_call $hir-apply (local.get $name) (local.get $args))))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then
      ;; BOA has no observable rest list. Check the current packet before
      ;; reading a plan or invoking an initializer, as list conversion does.
      (block $ordinary-arguments
        (br_if $ordinary-arguments (local.get $code))
        (br_if $ordinary-arguments (i32.eqz (ref.test (ref $direct-function) (local.get $name))))
        (br_if $ordinary-arguments (i32.ne (struct.get $direct-function $mode
          (ref.cast (ref $direct-function) (local.get $name))) (i32.const 20)))
        (call $native-validate-packet (ref.cast (ref $objects) (local.get $args)))
        (return_call $boa-constructor-call (ref.cast (ref $direct-function) (local.get $name))
          (local.get $args) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))
      ,(wat-integer-branch '(local.get $code)
        (mapcar (lambda (name) (1+ (runtime-symbol-id name))) (numeric-packet-functions))
        (wat-fragment #@(block $miss
          (br_if $miss (global.get $debug-evaluating))
          (local.set $packet (ref.cast (ref $objects) (local.get $args)))
          (br_if $miss (i32.gt_u (local.tee $n (array.len (local.get $packet))) (i32.const 8)))
          (local.set $id (i32.sub (local.get $code) (i32.const 1)))
          (br_if $miss (i32.eqz (ref.eq (local.get $name) (array.get $objects
            (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
          (if (i32.le_u (local.tee $op (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id '+))))
                        (i32.const 3))
            (then (return_call $packet-arithmetic (local.get $op) (local.get $packet) (local.get $n) (local.get $ieee))))
          (return_call $packet-comparison (local.get $id) (local.get $packet) (local.get $n)))))
      ,(wat-integer-branch '(local.get $code)
        (append (fixed-array-codes nil) (fixed-array-codes t))
        (wat-fragment #@(block $array-miss
          (call $array-packet-result (local.get $name) (local.get $code)
            (ref.cast (ref $objects) (local.get $args)) (i32.const 0))
          (i32.eqz) (br_if $array-miss)
          (return))))
      (block $bit-packet-miss
        ;; APPLY0 admitted the owned slots before its checkpoint. Match the
        ;; actual resolved function after that checkpoint and frame setup.
        (br_if $bit-packet-miss
          (i32.gt_u (local.tee $bit-operation
            (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'logand)))))
            (i32.const ,(1- (length *variadic-integer-bit-operations*)))))
        (br_if $bit-packet-miss (global.get $debug-evaluating))
        (local.set $packet (ref.cast (ref $objects) (local.get $args)))
        ;; Bound the fold to four through eight slots, with no guest calls or polls.
        (br_if $bit-packet-miss
          (i32.gt_u (i32.sub (local.tee $bit-count (array.len (local.get $packet)))
            (i32.const 4)) (i32.const 4)))
        (br_if $bit-packet-miss (i32.eqz (ref.eq (local.get $name)
          (array.get $objects (global.get $canonical-builtin-functions)
            (i32.shl (i32.sub (local.get $code) (i32.const 1)) (i32.const 1))))))
        (local.set $bit-operation ,(wat-integer-bit-operation
          '(local.get $bit-operation) *variadic-integer-bit-operations*))
        ;; Check every slot in order, even after an absorbing value. A decoding
        ;; miss leaves the original arguments and values for normal dispatch.
        (local.set $bit-value (array.get $objects (local.get $packet) (i32.const 0)))
        ,(wat-decode-scalar-integer '$bit-value '$bit-word '$bit-packet-miss)
        (local.set $bit-index (i32.const 1))
        (block $bit-packet-done
          (loop $bit-packet-next
            (br_if $bit-packet-done (i32.eq (local.get $bit-index) (local.get $bit-count)))
            (local.set $bit-value (array.get $objects (local.get $packet) (local.get $bit-index)))
            ,(wat-decode-scalar-integer '$bit-value '$bit-next '$bit-packet-miss)
            (local.set $bit-word (call $boole64-word (local.get $bit-operation)
              (local.get $bit-word) (local.get $bit-next)))
            (local.set $bit-index (i32.add (local.get $bit-index) (i32.const 1)))
            (br $bit-packet-next)))
        ;; The application frame already cleared secondary values.
        (return_call $int64 (local.get $bit-word)))
      ;; The frame already owns the checkpoint. Validate both current
      ;; slots and pass them by value before resolving a symbol callback.
      (block $ordinary-map
        (local.set $packet (ref.cast (ref $objects) (local.get $args)))
        (br_if $ordinary-map (i32.ne (local.tee $n (array.len (local.get $packet))) (i32.const 2)))
        (local.set $mapping (call $fixed-list-map-code (local.get $name)
          (array.get $objects (local.get $packet) (i32.const 0))
          (array.get $objects (local.get $packet) (i32.const 1)) (i32.const 0)))
        (br_if $ordinary-map (i32.lt_s (local.get $mapping) (i32.const 0)))
        (return_call $map-one-list
          (array.get $objects (local.get $packet) (i32.const 0))
          (array.get $objects (local.get $packet) (i32.const 1)) (local.get $mapping)))
      ;; Source, remaining builtins and public MOP protocols consume Lisp lists.
      (local.set $args (call $native-arguments-list (local.get $args)))
      ;; Conversion checks every slot and builds exactly N fresh conses.
      ;; VALUES can keep this spine. Borrowed lists still need a snapshot.
      (if (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'values))))
        (then (return_call $return-values-count (local.get $args) (local.get $n))))))
  ;; Source and direct closures need no builtin dispatch. Keep the checked
  ;; packet-to-list conversion above this early dispatch.
  #@(if (i32.eqz (local.get $code))
      (then
        (if (ref.test (ref $direct-function) (local.get $name))
          (then (return_call $direct-function-call
            (ref.cast (ref $direct-function) (local.get $name)) (local.get $args))))
        (if (ref.test (ref $generic-discriminator) (local.get $name))
          (then (return_call $apply
            (struct.get $obj $a (ref.cast (ref $obj) (local.get $name))) (local.get $args))))
        ,(if *source-bootstrap-p*
             '(return_call $apply-source (local.get $name) (local.get $args))
             (wat-fail :malformed-form))))
  #@(if (i32.eq (local.get $code) (i32.const 2147483642))
    (then ,(wat-arity 1 2147483647)
      (return_call $formatter-call (call $car (local.get $args))
        (struct.get $obj $a (ref.cast (ref $obj) (local.get $name))) (call $cdr (local.get $args)))))
  #@(if (i32.eq (local.get $code) (i32.const 2147483643))
    (then (local.set $result (call $apply (struct.get $obj $a (ref.cast (ref $obj) (local.get $name))) (local.get $args)))
      (call $clear-values)
      (return (call $bool (ref.is_null (local.get $result))))))
  ;; CONSTANTLY and constant macro expanders retain one immutable value.
  #@(if (i32.eq (local.get $code) (i32.const 2147483644))
    (then (if (i32.eqz (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $name)))))
        (then ,(wat-arity 2)
          (if (i32.eq (call $natural-count (struct.get $obj $b (ref.cast (ref $obj) (local.get $name)))) (i32.const 1))
            (then (call $arity (call $cdr (call $car (local.get $args))) (i32.const 0) (i32.const 0))))))
      (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $name))))))
  ;; A current-format FASL function shell is not callable until initialization.
  #@(if (i32.eq (local.get $code) (i32.const 2147483640)) (then ,(wat-fail :malformed-form)))
  #@(if (i32.and (i32.ge_u (local.get $code) (i32.const ,+clos-primitive-base+))
                 (i32.lt_u (local.get $code) (i32.const 2147483641)))
      (then (return_call $clos-primitive
        (i32.sub (local.get $code) (i32.const ,+clos-primitive-base+)) (local.get $args))))
  #@(if (i32.ge_u (local.get $code) (i32.const 2147483646))
      (then (if (i32.le_u (local.get $code) (i32.const 2147483647))
        (then (return_call $condition-reader (local.get $name) (local.get $args))))))
  #@(local.set $id (i32.sub (local.get $code) (i32.const 1)))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'string)))
    (then ,(wat-arity 1) (return (call $string-designator (call $car (local.get $args))))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'string=)))
    (then (return (call $string-comparison (local.get $args) (i32.const 0)))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'string-equal)))
    (then (return (call $string-comparison (local.get $args) (i32.const 6)))))
  #@(if (i32.and (i32.ge_u (local.get $id) (i32.const ,(runtime-symbol-id 'string/=)))
                (i32.le_u (local.get $id) (i32.const ,(runtime-symbol-id 'string-not-lessp))))
    (then (return (call $string-comparison (local.get $args)
      (i32.add (i32.sub (local.get $id) (i32.const ,(1- (runtime-symbol-id 'string/=))))
        (i32.ge_u (local.get $id) (i32.const ,(runtime-symbol-id 'string-not-equal))))))))
  (wat-symbol-case #@(local.get $id)
    ((exit quit)
      (wat-arity 0 1)
      ;; Both names target the same symbol. Lisp CATCH targets are frames,
      ;; even when the tag is MIRICL:QUIT.
      #@(call $transfer-to (call $symbol (i32.const ,(runtime-symbol-id 'quit)))
          (call $int (if (result i32) (ref.is_null (local.get $args))
            (then (i32.const 0))
            (else (call $bounded-index (call $car (local.get $args)) (i32.const 255))))))
      #@(unreachable))
    (float-bits
      (wat-arity 1)
      #@(return (call $float-bits (call $car (local.get $args)))))
    (bits-float
      (wat-arity 2)
      #@(return (call $bits-float (call $car (local.get $args)) (call $car (call $cdr (local.get $args))))))
    (readtable-macro-characters
      (wat-arity 1 2)
      #@(return (call $readtable-macro-characters (call $car (local.get $args))
        (call $car (call $cdr (local.get $args))))))
    (subtypep
      (wat-arity 2 3)
      #@(return (call $subtypep-native (call $car (local.get $args))
        (call $car (call $cdr (local.get $args)))
        (call $car (call $cdr (call $cdr (local.get $args)))))))
    (rationalize
      (wat-arity 1)
      #@(return (call $rationalize-native (call $real (call $car (local.get $args))))))
    (upgraded-complex-part-type
      (wat-arity 1 2)
      #@(return (call $upgraded-complex-part-type (call $car (local.get $args))
        (call $car (call $cdr (local.get $args))))))
    ((decode-float scale-float float-radix float-sign float-digits float-precision integer-decode-float)
      #@(return_call $float-property-apply (local.get $id) (local.get $args) (local.get $ieee)))
    (close
      (wat-arity 1 2147483647)
      ;; Keep the live Gray bridge and its full result, even for a builtin
      ;; function captured before the public binding became a generic.
      #@(return_call $string-stream-operation (i32.const 2) (call $car (local.get $args))
        (call $single-keyword-value (call $cdr (local.get $args))
          (i32.const ,(runtime-symbol-id :abort)) (ref.null eq))))
    (make-string-output-stream
      #@(return_call $string-stream-operation (i32.const 0)
        (call $single-keyword-value (local.get $args) (i32.const ,(runtime-symbol-id :element-type))
          (call $symbol (i32.const ,(runtime-symbol-id 'character)))) (ref.null eq)))
    (get-output-stream-string
      (wat-arity 1)
      #@(return_call $string-stream-operation (i32.const 1) (call $car (local.get $args)) (ref.null eq)))
    ((clear-output finish-output force-output)
      (wat-arity 0 1)
      #@(drop (call $string-stream-operation
        (select (i32.const 5) (select (i32.const 6) (i32.const 7)
          (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'finish-output))))
          (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'clear-output))))
        (call $car (local.get $args)) (ref.null eq)))
      #@(call $clear-values)
      #@(return (ref.null eq)))
    ((make-concatenated-stream concatenated-stream-streams make-echo-stream echo-stream-input-stream echo-stream-output-stream
      make-broadcast-stream broadcast-stream-streams file-length file-position file-string-length stream-external-format read-byte write-byte
      make-two-way-stream two-way-stream-input-stream two-way-stream-output-stream
      make-synonym-stream synonym-stream-symbol streamp open-stream-p input-stream-p
      output-stream-p stream-element-type interactive-stream-p)
      #@(return_call $constructed-stream-apply (local.get $id) (local.get $args))))
  (wat-symbol-case #@(local.get $id)
    (make-list
      (wat-arity 1 2147483647)
      #@(return_call $make-list-native (call $car (local.get $args))
        (call $single-keyword-value (call $cdr (local.get $args))
          (i32.const ,(runtime-symbol-id :initial-element)) (ref.null eq))))
    (list*
      #@(return_call $list-star-native (local.get $args)))
    ((last butlast nbutlast)
      (wat-arity 1 2 #@(call $checked-apply-count (local.get $args)))
      #@(local.set $a (call $car (local.get $args)))
      ;; Default only an absent count. The checked walk rejects explicit NIL.
      #@(local.set $b (if (result (ref null eq)) (ref.is_null (local.tee $rest (call $cdr (local.get $args))))
        (then (call $int (i32.const 1))) (else (call $car (local.get $rest)))))
      #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'last)))
        (then (return_call $last-native (local.get $a) (local.get $b))))
      #@(return_call $butlast-native (local.get $a) (local.get $b)
        (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'nbutlast)))))
    (fresh-line
      (wat-arity 0 1)
      #@(return (call $fresh-line-native (call $car (local.get $args)))))
    (terpri
      (wat-arity 0 1)
      #@(call $terpri-native (call $car (local.get $args)))
      #@(return (ref.null eq))))
  #@(if (i32.and (i32.ge_s (local.get $id) (i32.const ,(runtime-symbol-id 'eval)))
                (i32.le_s (local.get $id) (i32.const ,(runtime-symbol-id 'sxhash))))
    (then (return_call $development-apply (local.get $id) (local.get $args))))
  #@(if (i32.ge_s (local.get $id) (i32.const ,(runtime-symbol-id 'append)))
      (then (return_call $sequence-apply (local.get $id) (local.get $args) (local.get $ieee))))
  #@(if (i32.ge_s (local.get $id) (i32.const ,(runtime-symbol-id 'condition)))
      (then (return_call $condition-apply (local.get $id) (local.get $args))))
  #@(if (i32.lt_s (local.get $code) (i32.const 0))
      (then (return_call $symbol-setter (i32.sub (i32.const -1) (local.get $code)) (local.get $args))))
  #@(if (i32.and (i32.ge_u (local.get $id) (i32.const ,(runtime-symbol-id 'make-package)))
               (i32.le_u (local.get $id) (i32.const ,(runtime-symbol-id 'values))))
      (then (return_call $package-apply (local.get $id) (local.get $args))))
  #@(if (i32.and (i32.ge_u (local.get $id) (i32.const ,(runtime-symbol-id 'copy-symbol)))
               (i32.le_u (local.get $id) (i32.const ,(runtime-symbol-id 'special-operator-p))))
      (then (return_call $symbol-apply (local.get $id) (local.get $args))))
  ;; Validate once before reading operands. Every arity check below reuses N
  ;; before callbacks or mutations; builtin loops may consume ARGS afterwards.
  #@(local.set $n (call $length (local.get $args)))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $rest (call $cdr (local.get $args)))
  #@(local.set $b (call $car (local.get $rest)))
  #@(if (i32.and (i32.ge_s (local.get $id) (i32.const ,(runtime-symbol-id '+)))
               (i32.le_s (local.get $id) (i32.const ,(runtime-symbol-id '/))))
      (then
        (local.set $op (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id '+))))
        ;; Shared lists and long or debug calls bypass packet arithmetic.
        ;; Check each operand when consumed, preserving earlier errors.
        (local.set $a (call $checked-numeric-layout (local.get $a) (i32.const 5)))
        (if (i32.le_u (local.get $n) (i32.const 1))
          (then (return_call $short-arithmetic (local.get $op) (local.get $n)
            (local.get $a) (local.get $ieee) (local.get $args))))
        (local.set $result (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 1)))
        (local.set $ordinal (i32.const 1))
        ;; Keep the original argument list available to arithmetic conditions.
        (block $done (loop $next (br_if $done (ref.is_null (local.get $rest)))
          (local.set $result (call $op-mode-arguments (local.get $op) (local.get $result)
            (call $checked-numeric-layout (call $car (local.get $rest)) (i32.const 5))
            (local.get $ieee) (local.get $args)
            (local.tee $ordinal (i32.add (local.get $ordinal) (i32.const 1)))))
          (local.set $rest (call $cdr (local.get $rest))) (br $next))) (return (local.get $result))))
  #@(if (i32.and (i32.ge_s (local.get $id) (i32.const ,(runtime-symbol-id '=)))
               (i32.le_s (local.get $id) (i32.const ,(runtime-symbol-id '/=))))
      (then
        ,(wat-arity 1 2147483647 #@(local.get $n))
        (local.set $numeric-equality (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '=)))
          (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '/=)))))
        (local.set $op (i32.const 1))
        (block $done (loop $next
          (br_if $done (ref.is_null (local.get $args)))
          (local.set $a (call $car (local.get $args)))
          (local.set $ordinal (i32.add (local.get $ordinal) (i32.const 1)))
          (local.set $tag-a (call $numeric-argument-tag (local.get $a) (local.get $id)
            (local.get $ordinal) (local.get $numeric-equality)))
          (local.set $other (local.get $ordinal))
          (local.set $scan (call $cdr (local.get $args)))
          (block $scan-done (loop $pair
            (br_if $scan-done (ref.is_null (local.get $scan)))
            (local.set $b (call $car (local.get $scan)))
            (local.set $op (i32.and (local.get $op) (call $numeric-pair-test
              (local.get $id) (local.get $a) (local.get $b) (local.get $tag-a)
              (call $numeric-argument-tag (local.get $b) (local.get $id)
                (local.tee $other (i32.add (local.get $other) (i32.const 1))) (local.get $numeric-equality)))))
            (if (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id '/=))) (then (br $scan-done)))
            (local.set $scan (call $cdr (local.get $scan))) (br $pair)))
          (local.set $args (call $cdr (local.get $args))) (br $next)))
        (return (call $bool (local.get $op)))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '1+)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '1-))))
      (then ,(wat-arity 1 1 #@(local.get $n))
            (return (call $number-step (local.get $a)
              (select (i32.const 1) (i32.const -1) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '1+))))))))
  (wat-symbol-case #@(local.get $id)
    (abs
      (wat-arity 1 1 #@(local.get $n))
      #@(drop (call $numeric-argument-tag (local.get $a) (local.get $id) (i32.const 1) (i32.const 1)))
      #@(if (i32.eq (call $tag (local.get $a)) (i32.const 5))
          (then (return (call $complex-absolute (ref.as_non_null (local.get $a)) (local.get $ieee)))))
      #@(if (i32.ge_u (call $tag (local.get $a)) (i32.const 3))
          (then (return (call $float (call $tag (local.get $a)) (f64.abs (struct.get $obj $f (ref.cast (ref $obj) (local.get $a))))))))
      #@(return (if (result (ref eq)) (i32.lt_s (call $compare (local.get $a) (call $int (i32.const 0))) (i32.const 0))
                  (then (call $negate-number (ref.as_non_null (local.get $a))))
                  (else (ref.as_non_null (local.get $a)))))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'numerator)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'denominator))))
      (then ,(wat-arity 1 1 #@(local.get $n))
            ,(wat-fail-when #@(i32.eqz (call $typep (local.get $a) (call $symbol (i32.const ,(runtime-symbol-id 'rational))))) :expected-number)
            (return (if (result (ref eq)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'numerator)))
                        (then (call $numerator (ref.as_non_null (local.get $a)))) (else (call $denominator (ref.as_non_null (local.get $a))))))))
  (wat-symbol-case #@(local.get $id)
    (complex
      (wat-arity 1 2 #@(local.get $n))
      #@(if (ref.is_null (local.get $rest)) (then (local.set $b (call $int (i32.const 0)))))
      #@(return (call $complex-mode
        (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 0))
        (call $numeric-argument (local.get $b) (local.get $id) (i32.const 2) (i32.const 0)) (local.get $ieee)))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'realpart)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'imagpart))))
      (then ,(wat-arity 1 1 #@(local.get $n))
            (return (call $part (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 1))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'imagpart)))))))
  (wat-symbol-case #@(local.get $id)
    (rational
      (wat-arity 1 1 #@(local.get $n))
      #@(return (call $rational (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 0)))))
    (float
      (wat-arity 1 2 #@(local.get $n))
      #@(drop (call $numeric-argument-tag (local.get $a) (local.get $id) (i32.const 1) (i32.const 0)))
      #@(local.set $op (select (call $tag (local.get $a)) (i32.const 3) (i32.ge_u (call $tag (local.get $a)) (i32.const 3))))
      #@(if (i32.eqz (ref.is_null (local.get $rest)))
          (then ,(wat-fail-when #@(i32.eqz (call $typep (local.get $b) (call $symbol (i32.const ,(runtime-symbol-id 'float))))) :expected-number)
                (local.set $op (call $tag (local.get $b)))))
      #@(return (call $float (local.get $op) (call $coerce-float-mode (ref.as_non_null (local.get $a)) (local.get $op) (local.get $ieee)))))
    (typep
      (wat-arity 2 3 #@(local.get $n))
      #@(return (call $bool (call $typep-environment (local.get $a) (local.get $b)
        (call $car (call $cdr (call $cdr (local.get $args)))))))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'zerop)))
      (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'plusp)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'minusp)))))
      (then ,(wat-arity 1 1 #@(local.get $n))
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'zerop)))
                (then (return (call $bool (call $zero
                  (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 1)))))))
            (local.set $tag-a (call $numeric-argument-tag (local.get $a) (local.get $id) (i32.const 1) (i32.const 0)))
            (local.set $cmp (call $compare-reals-tagged
              (ref.as_non_null (local.get $a)) (call $int (i32.const 0)) (local.get $tag-a) (i32.const 1)))
            (return (call $bool (if (result i32) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'plusp)))
                 (then (i32.gt_s (local.get $cmp) (i32.const 0))) (else (i32.lt_s (local.get $cmp) (i32.const 0))))))))
  (wat-symbol-case #@(local.get $id)
    ((not null)
      (wat-arity 1 1 #@(local.get $n))
      #@(return (call $bool (ref.is_null (local.get $a))))))
  (runtime-wat-forms (loop for predicate in '(numberp integerp rationalp realp complexp floatp)
          for type in '(number integer rational real complex float)
          collect `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id predicate)))
                       (then ,(wat-arity 1 1 #@(local.get $n))
                             (return (call $bool (call $typep (local.get $a) (call $symbol (i32.const ,(runtime-symbol-id type))))))))))
  (wat-symbol-case #@(local.get $id)
    (cons
      (wat-arity 2 2 #@(local.get $n))
      #@(return (call $cons (local.get $a) (local.get $b))))
    (car
      (wat-arity 1 1 #@(local.get $n))
      #@(return (call $car (local.get $a))))
    (cdr
      (wat-arity 1 1 #@(local.get $n))
      #@(return (call $cdr (local.get $a))))
    (list
      #@(return (local.get $args)))
    (gcd
      #@(local.set $power (call $int (i32.const 0)))
      #@(block $done (loop $next (br_if $done (ref.is_null (local.get $args)))
        (local.set $a (call $car (local.get $args)))
        (if (i32.ne (call $tag (local.get $a)) (i32.const 1))
          (then (call $list-type-error (local.get $a) (i32.const ,(runtime-symbol-id 'integer)))))
        (local.set $power (call $gcd (local.get $power) (ref.as_non_null (local.get $a))))
        (local.set $args (call $cdr (local.get $args))) (br $next)))
      #@(return (local.get $power)))
    (expt
      (wat-arity 2 2 #@(local.get $n))
      #@(drop (call $numeric-argument-tag (local.get $a) (local.get $id) (i32.const 1) (i32.const 1)))
      #@(drop (call $numeric-argument-tag (local.get $b) (local.get $id) (i32.const 2) (i32.const 1)))
      #@(if (i32.ne (call $tag (local.get $b)) (i32.const 1))
        (then
          (if (call $zero (ref.as_non_null (local.get $b)))
            (then (return (call $expt-one (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))))
          ;; Nonfinite powers cannot be decomposed into an exact rational.
          (if (i32.eqz (call $finite-number-p (ref.as_non_null (local.get $b))))
            (then (return (call $expt-transcendental
              (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $ieee)))))
          (if (call $zero (ref.as_non_null (local.get $a)))
            (then (if (i32.gt_s (call $compare (call $part (ref.as_non_null (local.get $b)) (i32.const 0))
              (call $int (i32.const 0))) (i32.const 0))
              (then (return (call $op-mode (i32.const 2) (local.get $a) (local.get $b) (local.get $ieee)))))))
          (if (i32.gt_u (i32.sub (call $tag (local.get $b)) (i32.const 3)) (i32.const 1))
            (then (return (call $expt-transcendental
              (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $ieee)))))
          (local.set $power (call $rational (ref.as_non_null (local.get $b))))
          (if (i32.ne (call $tag (local.get $power)) (i32.const 1))
            (then (return (call $expt-transcendental
              (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $ieee)))))
          ;; Float integral powers retain contagion while using exact integer
          ;; exponent bits. Convert the base before squaring to bound storage.
          (local.set $a (call $op-mode (i32.const 2) (local.get $a)
            (call $float (call $tag (local.get $b)) (f64.const 1)) (local.get $ieee)))
          (local.set $b (local.get $power))))
      #@(if (i32.le_u (i32.sub (call $tag (local.get $a)) (i32.const 3)) (i32.const 1))
        (then (return (call $expt-float-integer (ref.as_non_null (local.get $a))
          (ref.as_non_null (local.get $b)) (local.get $args) (local.get $ieee)))))
      #@(local.set $negative (i32.lt_s (call $value-n (local.get $b)) (i32.const 0)))
      #@(local.set $power (call $iabs (ref.as_non_null (local.get $b))))
      #@(local.set $result (call $expt-one (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))
      #@(block $done (loop $next
        (br_if $done (call $zero (local.get $power)))
        (call $idiv (local.get $power) (call $int (i32.const 2))) (local.set $r) (local.set $power)
        (if (i32.eqz (call $zero (local.get $r))) (then (local.set $result (call $op-mode (i32.const 2) (local.get $result) (local.get $a) (local.get $ieee)))))
        (if (i32.eqz (call $zero (local.get $power))) (then (local.set $a (call $op-mode (i32.const 2) (local.get $a) (local.get $a) (local.get $ieee)))))
        (br $next)))
      #@(if (local.get $negative) (then (local.set $result (call $op-mode (i32.const 3) (call $int (i32.const 1)) (local.get $result) (local.get $ieee)))))
      #@(return (local.get $result))))
  (wat-fail :undefined-function)
  #@(ref.null eq))

(define-runtime-section apply-runtime-wat ()
  ($apply0) ($apply0-mode) ($apply0-ready) ($apply0-ready-mode) ($fixed-byte-apply) ($fixed-byte-apply-framed)
  ($fixed-list-map-code) ($native-list-map) ($native-list-map-full)
  ($callback-entry) ($callback0) ($callback1) ($callback2) ($callback3) ($callback4)
  (if *source-bootstrap-p* ($apply-source) "")
  ($spread-arguments) ($native-spread-arguments) ($native-spread-list) ($copy-apply-arguments)
  ($native-apply-slots) ($native-spread-fallback) ($native-small-packet-apply) ($native-ieee-apply-ready)
  ($native-ieee-apply-tail)
  ($native-apply-list-selected) ($native-apply-list-ready) ($native-apply-list) ($native-apply-captured-list)
  ($native-short-apply-tail-p) ($native-prefixed-apply-ready)
  ($array-packet-result) ($checked-numeric-layout) ($short-arithmetic) ($packet-arithmetic) ($numeric-pair-test) ($packet-comparison)
  ($single-keyword-value) ($apply1) ($apply1-mode))
