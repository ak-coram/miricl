;;;; One shared Lisp heap with stackful green threads. Host adapters only
;;;; suspend/resume native Wasm stacks; scheduling and Lisp state live here.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Bound the size of one ABI report independently of the clock sample policy.
(defconstant +thread-work-max-units+ 2048)

(defconstant +poll-epoch-stride+ 64)
(defconstant +poll-epoch-max-credit+ 31)
(defconstant +poll-epoch-exhausted+ (1- (ash 1 63)))

(defparameter *thread-state*
  (append
    (loop for name in '($extra-values $secondary-value $tertiary-value $dynamic-package $dynamic-variables $handlers $restarts
                       $restart-associations $catches $targets $transfer-target
                       $transfer-values $transfer-function $last-condition $undefined-name
                       $debug-frames $derived-type-environment $format-stream $format-list-stream
                       $format-list-state $source-labels $reader-stream $reader-readtable $warnings
                       $diagnostic-event $diagnostic-warnings $diagnostic-expansion $diagnostic-eval
                       $backtrace-locations)
          collect (list name '(ref null eq) '(ref.null eq)))
    (loop for name in '($error $unbound-symbol $backtrace-depth $backtrace-saved-depth
                       $debug-evaluating $debug-internal $debug-depth $cursor $limit $loop-expansion-slot $source-generic $source-end $source-position
                       $source-depth $source-bq-depth $source-suppress $text-status
                       $text-output-length $format-base $format-column $method-print-depth
                       $circle-phase $circle-label $javascript-depth $thread-mask
                       $diagnostic-eof $diagnostic-binary $diagnostic-busy $diagnostic-warning-count)
          collect (list name 'i32 '(i32.const 0)))
    '(($debug-step-depth i32 (i32.const -1))
      ($value-count i32 (i32.const 1))
      ($prompt-scope (ref null $prompt-scope) (ref.null $prompt-scope))
      ($reader-standard-syntax i32 (i32.const 1))
      ($reader-object-present i32 (i32.const 1))
      ($circle-table (ref null eq) (ref.null eq))
      ($circle-stream (ref null eq) (ref.null eq))
      ($source (ref null eq) (ref.null eq))
      ($diagnostic-input (ref null $diagnostic-input) (ref.null $diagnostic-input))
      ($diagnostic-request (ref null $vector) (ref.null $vector))
      ;; Grow the live ring on push. Parked workers that never capture
      ;; a diagnostic need no space for saved frames or source sites.
      ($backtrace-sites (ref $objects) (array.new_default $objects (i32.const 0)))
      ($backtrace-frames (ref $objects) (array.new_default $objects (i32.const 24)))
      ($backtrace-saved (ref $objects) (array.new_default $objects (i32.const 0))))))

(defun thread-context-constructor (fresh)
  `(struct.new $thread-context
     ,@(loop for (name type initial) in *thread-state* collect
       (if fresh initial `(global.get ,name)))))

(define-runtime-function $thread-find (($id i32)) ((ref $green-thread))
  (:locals ($thread :nullable-object))
  #@(if (i32.lt_u (local.get $id) (array.len (global.get $thread-index)))
    (then (local.set $thread (array.get $objects (global.get $thread-index) (local.get $id)))
      (if (ref.test (ref $green-thread) (local.get $thread))
        (then (return (ref.cast (ref $green-thread) (local.get $thread)))))))
  (wat-fail :unsupported)
  #@(unreachable))

;; The ready ring includes the running thread. Direct JS entries can run
;; off-head, so unlink by identity. Parked and finished handles retain no
;; links. States are -1 idle main, 0 runnable, 1 parked, 2 finished.
(define-runtime-function $thread-set-state (($thread (ref $green-thread)) ($state i32)) ()
  (:locals ($next (ref null $green-thread)) ($prev (ref null $green-thread)))
  #@(local.set $next (struct.get $green-thread $next (local.get $thread)))
  #@(struct.set $green-thread $state (local.get $thread) (local.get $state))
  #@(if (local.get $state)
    (then
      (if (ref.is_null (local.get $next)) (then (return)))
      (local.set $prev (struct.get $green-thread $prev (local.get $thread)))
      (struct.set $green-thread $next (local.get $prev) (local.get $next))
      (struct.set $green-thread $prev (local.get $next) (local.get $prev))
      (if (ref.eq (global.get $thread-ready) (local.get $thread))
        (then (global.set $thread-ready (select (result (ref null $green-thread))
          (ref.null $green-thread) (local.get $next) (ref.eq (local.get $next) (local.get $thread))))))
      (struct.set $green-thread $next (local.get $thread) (ref.null $green-thread))
      (struct.set $green-thread $prev (local.get $thread) (ref.null $green-thread)))
    (else
      (if (i32.eqz (ref.is_null (local.get $next))) (then (return)))
      (local.set $next (global.get $thread-ready))
      (if (ref.is_null (local.get $next))
        (then (global.set $thread-ready (local.get $thread))
          (local.set $next (local.get $thread)) (local.set $prev (local.get $thread)))
        (else
          (local.set $prev (struct.get $green-thread $prev (local.get $next)))
          (struct.set $green-thread $next (local.get $prev) (local.get $thread))
          (struct.set $green-thread $prev (local.get $next) (local.get $thread))))
      (struct.set $green-thread $next (local.get $thread) (local.get $next))
      (struct.set $green-thread $prev (local.get $thread) (local.get $prev)))))

(define-runtime-function $thread-create (($function :nullable-object)) ((ref $green-thread))
  (:locals ($thread (ref $green-thread)) ($id i32) ($grown (ref $objects)))
  #@(if (ref.is_null (global.get $thread-free-ids))
    (then (local.set $id (global.get $next-thread))
      ;; Fresh IDs are consecutive. Recycled IDs already have a slot.
      (if (i32.eq (local.get $id) (array.len (global.get $thread-index)))
        (then
          (local.set $grown (array.new_default $objects (i32.add (local.get $id) (local.get $id))))
          (array.copy $objects $objects (local.get $grown) (i32.const 0)
            (global.get $thread-index) (i32.const 0) (local.get $id))
          (global.set $thread-index (local.get $grown))))
      (global.set $next-thread (i32.add (global.get $next-thread) (i32.const 1))))
    (else (local.set $id (call $natural-count (call $car (global.get $thread-free-ids))))
      (global.set $thread-free-ids (call $cdr (global.get $thread-free-ids)))))
  #@(local.set $thread (struct.new $green-thread (i32.const 48)
    (local.get $id) (f64.const -1) (ref.null $digits)
    (local.get $function) (ref.null eq) (ref.null eq)
    (i32.const 0) ,(thread-context-constructor t) (i32.const 0) (i32.const 0)
    (i32.const 0) (ref.null eq) (ref.null eq) (f64.const -1) (i32.const 0)
    (i32.const 0) (i32.const 0) (ref.null eq) (ref.null $green-thread) (ref.null $green-thread)))
  #@(global.set $threads (call $cons (local.get $thread) (global.get $threads)))
  #@(array.set $objects (global.get $thread-index) (local.get $id) (local.get $thread))
  #@(call $thread-set-state (local.get $thread) (i32.const 0))
  #@(local.get $thread))

(define-runtime-function $thread-current () ((ref $green-thread))
  #@(if (ref.is_null (global.get $current-thread))
    (then (global.set $current-thread (call $thread-create (ref.null eq)))))
  #@(ref.as_non_null (global.get $current-thread)))

(define-runtime-function $thread-free-scratch (($thread (ref $green-thread))) ()
  #@(if (struct.get $green-thread $capacity (local.get $thread))
    (then
      (global.set $thread-free-blocks (struct.new $thread-scratch-block
        (struct.get $green-thread $memory-offset (local.get $thread))
        (struct.get $green-thread $capacity (local.get $thread)) (global.get $thread-free-blocks)))
      (struct.set $green-thread $capacity (local.get $thread) (i32.const 0))
      (struct.set $green-thread $memory-bytes (local.get $thread) (i32.const 0)))))

(define-runtime-function $thread-allocate-scratch (($thread (ref $green-thread)) ($pages i32)) ()
  (:locals ($scan (ref null $thread-scratch-block)) ($previous (ref null $thread-scratch-block)) ($offset i32))
  #@(local.set $scan (global.get $thread-free-blocks))
  #@(block $done (loop $find
    (br_if $done (ref.is_null (local.get $scan)))
    (if (i32.ge_u (struct.get $thread-scratch-block $capacity (local.get $scan)) (local.get $pages))
      (then
        (if (ref.is_null (local.get $previous))
          (then (global.set $thread-free-blocks (struct.get $thread-scratch-block $next (local.get $scan))))
          (else (struct.set $thread-scratch-block $next (local.get $previous)
            (struct.get $thread-scratch-block $next (local.get $scan)))))
        (call $thread-free-scratch (local.get $thread))
        (struct.set $green-thread $memory-offset (local.get $thread) (struct.get $thread-scratch-block $offset (local.get $scan)))
        (struct.set $green-thread $capacity (local.get $thread) (struct.get $thread-scratch-block $capacity (local.get $scan)))
        (return)))
    (local.set $previous (local.get $scan))
    (local.set $scan (struct.get $thread-scratch-block $next (local.get $scan))) (br $find)))
  #@(local.set $offset (memory.grow $thread-memory (local.get $pages)))
  (wat-fail-when #@(i32.eq (local.get $offset) (i32.const -1)) :allocation)
  #@(call $thread-free-scratch (local.get $thread))
  #@(struct.set $green-thread $memory-offset (local.get $thread) (i32.shl (local.get $offset) (i32.const 16)))
  #@(struct.set $green-thread $capacity (local.get $thread) (local.get $pages)))

(define-runtime-function $thread-save () ()
  (:export-raw "thread-save")
  (:locals ($thread (ref $green-thread)) ($pages i32) ($bytes i32))
  #@(local.set $thread (call $thread-current))
  #@(struct.set $green-thread $context (local.get $thread) ,(thread-context-constructor nil))
  ;; Linear memory is transport/reader/printer scratch, not the Lisp heap.
  ;; Capacity can remain huge after mounting a file. Only the output prefix
  ;; and the current binary input extent are live across a Lisp safepoint.
  ;; Keep their offsets, but never copy unused capacity on a context switch.
  #@(local.set $bytes (select (global.get $cursor) (global.get $limit)
    (i32.gt_u (global.get $cursor) (global.get $limit))))
  #@(local.set $pages (i32.shr_u (i32.add (local.get $bytes) (i32.const 65535)) (i32.const 16)))
  #@(if (i32.gt_u (local.get $pages) (struct.get $green-thread $capacity (local.get $thread)))
    (then (call $thread-allocate-scratch (local.get $thread) (local.get $pages))))
  #@(struct.set $green-thread $memory-bytes (local.get $thread) (local.get $bytes))
  #@(memory.copy $thread-memory 0 (struct.get $green-thread $memory-offset (local.get $thread))
    (i32.const 0) (local.get $bytes)))

(define-runtime-function $poll-epoch-advance () ()
  ;; Every grant is in [base+1, base+31]. A stride of 64 invalidates all
  ;; outstanding grants with a signed comparison, including on saturation.
  ;; The sentinel is greater than the last possible token and stays fixed.
  #@(global.set $poll-epoch-base
    (if (result i64)
      (i64.ge_s (global.get $poll-epoch-base)
        (i64.const ,(- (1+ +poll-epoch-exhausted+) +poll-epoch-stride+)))
      (then (i64.const ,+poll-epoch-exhausted+))
      (else (i64.add (global.get $poll-epoch-base) (i64.const ,+poll-epoch-stride+))))))

(define-runtime-function $thread-enter (($id i32)) ()
  (:export-raw "thread-enter")
  (:locals ($thread (ref $green-thread)) ($context (ref $thread-context)))
  #@(local.set $thread (call $thread-find (local.get $id)))
  #@(call $poll-epoch-advance)
  #@(global.set $thread-observation (global.get $poll-epoch-base))
  #@(global.set $current-thread (local.get $thread))
  #@(local.set $context (ref.as_non_null (struct.get $green-thread $context (local.get $thread))))
  (runtime-wat-forms
    (loop for (name type initial) in *thread-state* for i from 0 collect
      `(global.set ,name (struct.get $thread-context ,i (local.get $context)))))
  #@(memory.copy 0 $thread-memory (i32.const 0)
    (struct.get $green-thread $memory-offset (local.get $thread))
    (struct.get $green-thread $memory-bytes (local.get $thread)))
  #@(global.set $thread-budget (i32.const 2048))
  ;; Poll cheaply between clock samples, and yield by elapsed time rather than
  ;; taking a host round trip every few microseconds of native execution.
  #@(global.set $thread-slice-deadline
    (f64.add (call $host-service (i32.const 1) (f64.const 0)) (f64.const 4)))
  #@(global.set $thread-pending (struct.get $green-thread $interrupts (local.get $thread))))

(define-runtime-function $thread-callback-enter () (i32)
  (:export-raw "thread-callback-enter")
  (:locals ($id i32))
  ;; The asynchronous driver has saved the parked thread already. An external
  ;; synchronous callback must not inherit its in-flight transfers, handlers,
  ;; reader state or scratch buffers. THREAD-ENTER restores that saved state
  ;; after the host has converted the callback's result and output.
  #@(call $poll-epoch-advance)
  #@(global.set $thread-observation (global.get $poll-epoch-base))
  #@(local.set $id (call $thread-id))
  (runtime-wat-forms
    (loop for (name type initial) in *thread-state* collect
      `(global.set ,name ,initial)))
  ;; Synchronous JS callbacks cannot suspend through the host's JS frames.
  #@(global.set $javascript-depth (i32.const 1))
  #@(local.get $id))

(define-runtime-function $thread-check-switch () ()
  (wat-fail-when #@(i32.or (i32.eqz (global.get $thread-active))
    (ref.is_null (table.get $thread-services (i32.const 0)))) :unsupported)
  (wat-fail-when #@(global.get $javascript-depth) :unsupported))

(define-runtime-function $thread-switch () ()
  (:locals ($thread (ref $green-thread)))
  #@(call $thread-check-switch)
  #@(call $thread-save)
  ;; Rotate on yield so peers created during this turn also run first.
  #@(local.set $thread (ref.as_non_null (global.get $current-thread)))
  #@(if (ref.eq (local.get $thread) (global.get $thread-ready))
    (then (global.set $thread-ready (struct.get $green-thread $next (local.get $thread))))
    (else (if (i32.eqz (struct.get $green-thread $state (local.get $thread)))
      (then (call $thread-set-state (local.get $thread) (i32.const 1))
        (call $thread-set-state (local.get $thread) (i32.const 0))))))
  #@(global.set $suspended-threads (i32.add (global.get $suspended-threads) (i32.const 1)))
  #@(call_indirect $thread-services (type $thread-service-type) (i32.const 0))
  #@(global.set $suspended-threads (i32.sub (global.get $suspended-threads) (i32.const 1))))

(define-runtime-function $thread-checkpoint () ()
  (miricl-cross::thread-checkpoint-wat))

(define-runtime-function $native-poll-token () (i64)
  (:export-raw "native-poll-token")
  #@(call $thread-checkpoint)
  #@(i64.const 0))

(define-runtime-function $poll-epoch-token () (i64)
  (:export-raw "poll-epoch-token")
  (:locals ($base i64) ($remaining i32) ($credit i32))
  ;; The ordinary observation can run callbacks, suspend, or transfer.
  ;; Read the live scheduler state after it returns.
  #@(call $thread-checkpoint)
  #@(if (i32.eqz (global.get $thread-active)) (then (return (i64.const 0))))
  #@(if (i32.or (global.get $thread-mask) (global.get $javascript-depth))
    (then (return (i64.const 0))))
  #@(if (i32.eqz (ref.is_null (global.get $thread-pending)))
    (then (return (i64.const 0))))
  #@(local.set $base (global.get $poll-epoch-base))
  #@(if (i64.eq (local.get $base) (i64.const ,+poll-epoch-exhausted+))
    (then (return (i64.const 0))))
  #@(local.set $remaining (global.get $thread-budget))
  #@(if (i32.le_s (local.get $remaining) (i32.const 1))
    (then (return (i64.const 0))))
  ;; Reserve credit before issuing it and leave one unit to trigger the next
  ;; service. Refills invalidate old grants, bounding work even across calls.
  #@(local.set $credit (i32.sub (local.get $remaining) (i32.const 1)))
  #@(local.set $credit (select (local.get $credit) (i32.const ,+poll-epoch-max-credit+)
    (i32.lt_s (local.get $credit) (i32.const ,+poll-epoch-max-credit+))))
  #@(global.set $thread-budget (i32.sub (local.get $remaining) (local.get $credit)))
  #@(i64.add (local.get $base) (i64.extend_i32_u (local.get $credit))))

(defun interpreter-checkpoint-wat ()
  ;; Both interpreter entry points spend the same credit. Read it from live
  ;; state each time. If service reenters, replacing the reentrant token can
  ;; discard its unused credit but cannot spend it twice.
  (wat-fragment
    #@(if (global.get $thread-active)
      (then
        (global.set $interpreter-poll-token
          (if (result i64)
            (i64.gt_s (global.get $interpreter-poll-token) (global.get $poll-epoch-base))
            (then (i64.sub (global.get $interpreter-poll-token) (i64.const 1)))
            (else (call $poll-epoch-token))))))))

(define-runtime-function $thread-work-range-error (($units i32)) ()
  #@(call $type-fail (call $int (local.get $units))
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
      (call $cons (call $int (i32.const 1))
        (call $cons (call $int (i32.const ,+thread-work-max-units+)) (ref.null eq))))
    (i32.const ,(runtime-error-code :expected-designator))))

(defun thread-work-range-check-wat ()
  ;; One unsigned comparison rejects zero, negatives and oversized counts.
  #@(if (i32.ge_u (i32.sub (local.get $units) (i32.const 1)) (i32.const ,+thread-work-max-units+))
    (then (call $thread-work-range-error (local.get $units)))))

(define-runtime-function $native-work-limit (($units i32)) (i32)
  (:export-raw "native-work-limit")
  (thread-work-range-check-wat)
  ;; A denied grant leaves pending delivery to the ordinary path. A grant
  ;; neither reserves units nor authorizes bypassing an observation.
  (miricl-cross::thread-work-gate-wat
    '(if (i32.or (i32.le_s (global.get $thread-budget) (i32.const 0))
                 (i32.eqz (ref.is_null (global.get $thread-pending))))
       (then (return (i32.const 0))))
    '(return (select (global.get $thread-budget) (local.get $units)
                     (i32.lt_s (global.get $thread-budget) (local.get $units)))))
  #@(local.get $units))

(define-runtime-function $native-work-complete (($units i32)) ()
  (:export-raw "native-work-complete")
  (thread-work-range-check-wat)
  ;; The service may suspend or transfer. Leave no debit below zero when a
  ;; caller reports more than remains or a previous service exited nonlocally.
  (apply #'miricl-cross::thread-work-gate-wat
    (miricl-cross::thread-work-charge-forms '(local.get $units) :saturate t)))

(define-runtime-function $native-loop-limit (($count i32) ($cost i32)) (i32)
  (:locals ($units i32))
  ;; No service or reservation. Keep a unit for the next ordinary observation.
  ;; The caller must complete its charge before any possible transfer.
  #@(if (i32.or (global.get $debug-evaluating)
          (i32.or (i32.le_s (local.get $count) (i32.const 0))
                  (i32.eqz (local.get $cost))))
    (then (return (i32.const 0))))
  #@(local.set $units (call $native-work-limit (i32.const ,+thread-work-max-units+)))
  #@(if (i32.le_u (local.get $units) (local.get $cost))
    (then (return (i32.const 0))))
  #@(local.set $units (i32.div_u (i32.sub (local.get $units) (i32.const 1)) (local.get $cost)))
  #@(select (local.get $count) (local.get $units) (i32.lt_u (local.get $count) (local.get $units))))

(define-runtime-function $native-loop-boundary (($units i32)) ()
  (:export-raw "native-loop-boundary")
  (thread-work-range-check-wat)
  ;; The final backedge has already been paid and published. If another
  ;; complete turn cannot fit, sample the clock here. The ordinary service
  ;; invalidates outstanding credit and checks the same slice deadline.
  (miricl-cross::thread-work-gate-wat
    '(if (i32.le_s (global.get $thread-budget) (local.get $units))
       (then (global.set $thread-budget (i32.const 0)))
       (else (if (ref.is_null (global.get $thread-pending)) (then (return)))))
    '(call $thread-checkpoint-service)))

(define-runtime-function $thread-checkpoint-service () ()
  (:locals ($thread (ref $green-thread)) ($pending :nullable-object)
           ($values :nullable-object) ($secondary :nullable-object)
           ($tertiary :nullable-object) ($count i32))
  #@(local.set $values (global.get $extra-values))
  #@(local.set $secondary (global.get $secondary-value))
  #@(local.set $tertiary (global.get $tertiary-value))
  #@(local.set $count (global.get $value-count))
  #@(local.set $thread (call $thread-current))
  #@(if (i32.or (i32.eqz (struct.get $green-thread $started (local.get $thread)))
      (i32.eq (struct.get $green-thread $state (local.get $thread)) (i32.const 2))) (then (return)))
  #@(local.set $pending (struct.get $green-thread $interrupts (local.get $thread)))
  #@(if (i32.eqz (ref.is_null (local.get $pending)))
    (then
      (struct.set $green-thread $interrupts (local.get $thread) (call $cdr (local.get $pending)))
      (global.set $thread-pending (call $cdr (local.get $pending)))
      ;; Do not recursively deliver the remaining queue while entering this
      ;; callback. A nonlocal exit there could otherwise discard a callback
      ;; already removed from the queue. WITH-INTERRUPTS can explicitly nest.
      (drop (call $thread-interrupt-scope (call $car (local.get $pending)) (i32.const 0) (i32.const 1)))))
  #@(if (i32.le_s (global.get $thread-budget) (i32.const 0))
    (then
      (call $poll-epoch-advance)
      (global.set $thread-budget (i32.const 2048))
      (if (f64.ge (call $host-service (i32.const 1) (f64.const 0)) (global.get $thread-slice-deadline))
        (then (call $thread-switch)))))
  #@(call $restore-values (local.get $secondary) (local.get $tertiary)
    (local.get $values) (local.get $count)))

;; Every check-and-park gets a fresh identity, including retries after a
;; returning interrupt. A delayed host notification carries only this token.
(define-runtime-function $thread-arm () (externref)
  (:locals ($token :nullable-object))
  #@(local.set $token (array.new_default $digits (i32.const 0)))
  #@(struct.set $green-thread $park (call $thread-current) (local.get $token))
  #@(extern.convert_any (local.get $token)))

(define-runtime-function $thread-disarm () ()
  #@(struct.set $green-thread $park (call $thread-current) (ref.null eq)))

(define-runtime-function $thread-notify (($thread (ref $green-thread)) ($token :nullable-object)) ()
  #@(if (i32.and (i32.eq (struct.get $green-thread $state (local.get $thread)) (i32.const 1))
          (i32.and (ref.eq (local.get $token) (struct.get $green-thread $park (local.get $thread)))
                   (i32.eqz (ref.is_null (local.get $token)))))
    (then (call $thread-set-state (local.get $thread) (i32.const 0)))))

(define-runtime-function $thread-wake (($token externref)) ()
  (:export-raw "thread-wake")
  (:locals ($scan :nullable-object) ($identity :nullable-object))
  ;; Check this instance's live threads. Neither numeric ID reuse nor
  ;; another instance sharing the same WasmGC types grants wake authority.
  #@(if (i32.eqz (ref.test (ref $digits) (any.convert_extern (local.get $token)))) (then (return)))
  #@(local.set $identity (ref.cast (ref $digits) (any.convert_extern (local.get $token))))
  #@(local.set $scan (global.get $threads))
  (wat-list-loop ($scan)
    #@(call $thread-notify (ref.cast (ref $green-thread) (call $car (local.get $scan)))
                           (local.get $identity))))

(define-runtime-function $thread-note-deadline (($time f64)) ()
  #@(if (i32.or (f64.lt (global.get $thread-deadline) (f64.const 0))
                (f64.lt (local.get $time) (global.get $thread-deadline)))
    (then (global.set $thread-deadline (local.get $time)))))

(define-runtime-function $thread-park (($milliseconds f64)) ()
  (:locals ($thread (ref $green-thread)) ($mask i32) ($time f64))
  #@(local.set $thread (call $thread-current))
  #@(local.set $time (f64.const -1))
  #@(if (f64.ge (local.get $milliseconds) (f64.const 0))
    (then (local.set $time (f64.add (call $host-service (i32.const 1) (f64.const 0)) (local.get $milliseconds)))
      (call $thread-note-deadline (local.get $time))))
  #@(struct.set $green-thread $deadline (local.get $thread) (local.get $time))
  #@(call $thread-set-state (local.get $thread) (i32.const 1))
  #@(call $thread-switch)
  ;; A pending interrupt can park this same thread in a different wait.
  #@(call $thread-disarm)
  #@(struct.set $green-thread $waiting-loopback (local.get $thread) (i32.const 0))
  ;; Internal critical sections allow delivery after a wait, before rechecking
  ;; its predicate. Explicit WITHOUT-INTERRUPTS scopes continue to defer it.
  #@(local.set $mask (global.get $thread-mask))
  #@(global.set $thread-mask (i32.and (local.get $mask) (i32.const 2)))
  #@(call $thread-checkpoint)
  #@(global.set $thread-mask (local.get $mask)))

;; Early wakes may leave a lower bound. Refresh it before returning idle
;; so a cancelled timer cannot keep the host waiting.
(define-runtime-function $thread-next () (i32)
  (:export-raw "thread-next")
  (:locals ($now f64))
  #@(if (f64.ge (global.get $thread-deadline) (f64.const 0))
    (then (local.set $now (call $host-service (i32.const 1) (f64.const 0)))
      (if (i32.or (ref.is_null (global.get $thread-ready))
                  (f64.ge (local.get $now) (global.get $thread-deadline)))
        (then (call $thread-expire (local.get $now))))))
  #@(if (ref.is_null (global.get $thread-ready)) (then (return (i32.const -1))))
  #@(call $value-n (global.get $thread-ready)))

(define-runtime-function $thread-expire (($now f64)) ()
  (:locals ($scan :nullable-object) ($thread (ref $green-thread)) ($time f64))
  #@(global.set $thread-deadline (f64.const -1))
  #@(local.set $scan (global.get $threads))
  (wat-list-loop ($scan)
    #@(local.set $thread (ref.cast (ref $green-thread) (call $car (local.get $scan))))
    #@(if (i32.eq (struct.get $green-thread $state (local.get $thread)) (i32.const 1))
      (then (local.set $time (struct.get $green-thread $deadline (local.get $thread)))
        (if (f64.ge (local.get $time) (f64.const 0))
          (then (if (f64.le (local.get $time) (local.get $now))
            (then (call $thread-set-state (local.get $thread) (i32.const 0)))
            (else (call $thread-note-deadline (local.get $time))))))))))

(define-runtime-function $thread-delay () (f64)
  (:export-raw "thread-delay")
  #@(if (i32.eqz (ref.is_null (global.get $thread-ready))) (then (return (f64.const 0))))
  #@(if (f64.lt (global.get $thread-deadline) (f64.const 0)) (then (return (f64.const -1))))
  #@(f64.max (f64.const 0) (f64.sub (global.get $thread-deadline)
    (call $host-service (i32.const 1) (f64.const 0)))))

(define-runtime-function $thread-run (($id i32)) ()
  (:export-raw "thread-run")
  (:locals ($thread (ref $green-thread)))
  #@(local.set $thread (call $thread-find (local.get $id)))
  #@(block $finished
    (block $escaped
      (try_table (catch $transfer $escaped)
        (drop (call $callback0 (struct.get $obj $a (ref.cast (ref $obj) (local.get $thread)))))
        (br $finished)))
    ;; Preserve the actual condition for JOIN-THREAD. A platform failure
    ;; or unrelated transfer must still take the host failure path.
    (if (i32.or (i32.eqz (global.get $error))
                (i32.eqz (ref.is_null (global.get $transfer-target)))) (then (throw $transfer)))
    (global.set $error (i32.const 0))
    (drop (call $apply ,(clos-library-reference 'miricl-threads::%finish)
      (call $cons2 (struct.get $green-thread $public (local.get $thread))
        (call $cons (ref.null eq) (global.get $last-condition)) (ref.null eq)))))
  #@(call $thread-set-state (local.get $thread) (i32.const 2)))

(define-runtime-function $thread-failed (($id i32)) ()
  (:export-raw "thread-failed")
  #@(global.set $error (i32.const 0))
  #@(drop (call $apply ,(clos-library-reference 'miricl-threads::%host-failed)
    (call $cons (struct.get $green-thread $public (call $thread-find (local.get $id))) (ref.null eq)))))

(define-runtime-function $thread-id () (i32)
  (:export-raw "thread-current-id")
  #@(call $value-n (call $thread-current)))

(define-runtime-function $thread-main-state (($state i32)) ()
  (:export-raw "thread-main-state")
  (:locals ($thread (ref $green-thread)))
  ;; Between evaluations main is live but has no suspended stack to wake.
  #@(local.set $thread (call $thread-find (i32.const 0)))
  #@(call $thread-set-state (local.get $thread) (i32.sub (i32.const 0) (local.get $state)))
  #@(struct.set $green-thread $deadline (local.get $thread) (f64.const -1)))

(define-runtime-function $thread-retire (($id i32)) ()
  (:export-raw "thread-retire")
  (:locals ($scan :nullable-object) ($previous :nullable-object) ($thread (ref $green-thread)))
  #@(local.set $thread (call $thread-find (local.get $id)))
  #@(call $thread-set-state (local.get $thread) (i32.const 2))
  #@(call $thread-free-scratch (local.get $thread))
  #@(array.set $objects (global.get $thread-index) (local.get $id) (ref.null eq))
  #@(global.set $thread-free-ids (call $cons (call $int (local.get $id)) (global.get $thread-free-ids)))
  #@(struct.set $green-thread $context (local.get $thread) (ref.null $thread-context))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $thread)) (ref.null eq))
  #@(struct.set $green-thread $interrupts (local.get $thread) (ref.null eq))
  #@(local.set $scan (global.get $threads))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
    (if (i32.eq (call $value-n (call $car (local.get $scan))) (local.get $id))
      (then
        (if (ref.is_null (local.get $previous)) (then (global.set $threads (call $cdr (local.get $scan))))
          (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $previous)) (call $cdr (local.get $scan)))))
        (br $done)))
    (local.set $previous (local.get $scan)) (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  ;; A later external callback saves/restores the current thread. Do not leave
  ;; it pointing at a retired record whose context and scratch were released.
  #@(if (ref.eq (global.get $current-thread) (local.get $thread))
    (then (call $thread-enter (i32.const 0)))))

(define-runtime-function $thread-interrupt-scope
    (($function :nullable-object) ($enable i32) ($interrupt i32)) (:nullable-object)
  (:locals ($mask i32) ($result :nullable-object) ($thrown i32)
           ($scope-snapshot (ref $objects)) ($outer (ref null $prompt-scope)))
  #@(local.set $mask (global.get $thread-mask))
  #@(local.set $outer (global.get $prompt-scope))
  ;; Establish the transfer handler before enabling delivery. Restore the mask
  ;; directly in Wasm before any cleanup safepoint can deliver another interrupt.
  (wat-dynamic-call
    (runtime-wat-sequence
      #@(global.set $thread-mask
        (if (result i32) (local.get $enable)
          (then (i32.and (local.get $mask) (i32.const -3)))
          (else (i32.or (local.get $mask) (i32.const 2)))))
      ;; An interrupt may run its own prompt. Hide the interrupted key
      ;; while still preventing a save of the live outer computation.
      #@(if (i32.and (local.get $interrupt) (i32.eqz (ref.is_null (local.get $outer))))
        (then (global.set $prompt-scope (struct.new_default $prompt-scope))))
      #@(call $callback0 (local.get $function)))
    :cleanup #@(block
      (global.set $prompt-scope (local.get $outer))
      (global.set $thread-mask (local.get $mask)))))

;; Only the running thread's innermost scope can grant access. Its key is
;; the prompt during production, a fresh handle during the handler, and
;; NIL after the handler leaves. The guest frame alone conveys no grant.
(define-runtime-function $live-prompt
    (($frame :nullable-object) ($handler i32)) ((ref null $prompt-scope))
  (:locals ($scope (ref $prompt-scope)) ($key (ref eq)))
  #@(block $absent
    (local.set $scope (br_on_null $absent (global.get $prompt-scope)))
    (local.set $key (br_on_null $absent (struct.get $prompt-scope $key (local.get $scope))))
    (br_if $absent (i32.eqz (ref.eq (local.get $frame) (struct.get $prompt-scope $frame (local.get $scope)))))
    (br_if $absent (i32.ne (global.get $javascript-depth) (struct.get $prompt-scope $depth (local.get $scope))))
    (br_if $absent (global.get $debug-internal))
    (br_if $absent (i32.eq (local.get $handler)
      (ref.eq (local.get $key) (struct.get $prompt-scope $prompt (local.get $scope)))))
    (return (local.get $scope)))
  #@(ref.null $prompt-scope))

(define-runtime-function $thread-prompt
    (($operation i32) ($a :nullable-object) ($b :nullable-object)) (:nullable-object)
  (:locals ($outer (ref null $prompt-scope)) ($scope (ref $prompt-scope))
           ($frame :nullable-object) ($key :nullable-object) ($handler i32)
           ($scope-snapshot (ref $objects)) ($result :nullable-object) ($thrown i32))
  #@(if (i32.eq (local.get $operation) (i32.const 24))
    (then (return (call $bool (i32.eqz (ref.is_null (global.get $prompt-scope)))))))
  (wat-fail-when #@(i32.gt_u (local.get $operation) (i32.const 23)) :unsupported)
  ;; Check a producer (22) or consume a resumption (23). No service or
  ;; guest code can intervene between the identity check and the switch.
  #@(if (i32.ge_u (local.get $operation) (i32.const 22))
    (then
      (local.set $handler (i32.eq (local.get $operation) (i32.const 23)))
      (block $invalid
        (local.set $scope (br_on_null $invalid (call $live-prompt (local.get $b) (local.get $handler))))
        (br_if $invalid (i32.eqz (ref.eq (local.get $a) (struct.get $prompt-scope $key (local.get $scope)))))
        (if (local.get $handler)
          (then (struct.set $prompt-scope $key (local.get $scope)
            (struct.get $prompt-scope $prompt (local.get $scope)))))
        (return (call $symbol (i32.const 1))))
      (return (ref.null eq))))
  ;; Enter a prompt (20) or a handler (21). The caller supplies a frame
  ;; and a prototype. Always issue a new identity, even for a reused
  ;; prototype, and recheck the active frame after class finalization.
  #@(local.set $frame (call $car (local.get $b)))
  (wat-fail-when #@(i32.ne (call $tag (local.get $frame)) (i32.const 23)) :malformed-form)
  (wat-fail-when #@(i32.ne (call $tag (local.get $a)) (i32.const 8)) :malformed-form)
  #@(local.set $key (call $structure-copy (call $cdr (local.get $b))))
  #@(local.set $outer (global.get $prompt-scope))
  #@(local.set $scope
    (if (result (ref $prompt-scope)) (i32.eq (local.get $operation) (i32.const 20))
      (then (struct.new $prompt-scope
        (local.get $frame) (local.get $key) (ref.null eq) (global.get $javascript-depth)))
      (else
        ,(wat-fail-when #@(ref.is_null (call $live-prompt (local.get $frame) (i32.const 0))) :control-error)
        (ref.as_non_null (local.get $outer)))))
  (wat-dynamic-call
    (runtime-wat-sequence
      #@(struct.set $prompt-scope $key (local.get $scope) (local.get $key))
      #@(global.set $prompt-scope (local.get $scope))
      #@(call $callback1 (local.get $a) (local.get $key)))
    ;; Revoke before any Lisp cleanup can service another callback. A
    ;; handler shares its prompt's scope, so a transfer never revives K.
    :cleanup #@(block
      (struct.set $prompt-scope $key (local.get $scope) (ref.null eq))
      (global.set $prompt-scope (local.get $outer)))))

(define-runtime-function $thread-operation (($operation i32) ($a :nullable-object) ($b :nullable-object)) (:nullable-object)
  (:locals ($thread (ref $green-thread)) ($old i32) ($scan :nullable-object) ($result :nullable-object)
           ($milliseconds f64))
  #@(if (i32.eq (local.get $operation) (i32.const 0)) (then (return (call $thread-current))))
  #@(if (i32.eq (local.get $operation) (i32.const 16))
    (then (struct.set $green-thread $started (call $thread-current) (i32.const 1))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 14))
    (then (return (call $bool (global.get $thread-active)))))
  #@(if (i32.eq (local.get $operation) (i32.const 1))
    (then (return (call $thread-create (local.get $a)))))
  #@(if (i32.eq (local.get $operation) (i32.const 4))
    (then (call $thread-switch) (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 5))
    (then (local.set $milliseconds (if (result f64) (ref.is_null (local.get $a)) (then (f64.const -1))
      (else (f64.mul (call $coerce-float (ref.as_non_null (local.get $a)) (i32.const 4)) (f64.const 1000)))))
      (call $thread-check-switch)
      (struct.set $green-thread $park (call $thread-current) (local.get $b))
      (call $thread-park (local.get $milliseconds))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 13))
    (then (local.set $old (global.get $thread-mask))
      (global.set $thread-mask (call $natural-count (local.get $a)))
      (return (call $int (local.get $old)))))
  #@(if (i32.eq (local.get $operation) (i32.const 17))
    (then (local.set $old (global.get $thread-mask))
      (global.set $thread-mask (i32.or (local.get $old) (call $natural-count (local.get $a))))
      (return (call $int (local.get $old)))))
  ;; A callback-free scan can span a budget refill if control stayed
  ;; with the caller. Debug hooks and queued interrupts can run in the
  ;; current thread, so decline when either could intervene. This grants
  ;; no poll credit and must not survive calls into user code.
  #@(if (i32.eq (local.get $operation) (i32.const 18))
    (then
      (if (i32.or (i32.or (global.get $debug-evaluating)
                          (i32.eqz (ref.is_null (global.get $debug-frames))))
            (i32.or (i32.eqz (ref.is_null (global.get $thread-pending)))
                    (i64.eq (global.get $poll-epoch-base) (i64.const ,+poll-epoch-exhausted+))))
        (then (return (ref.null eq))))
      (return (call $int64 (global.get $thread-observation)))))
  #@(if (i32.eq (local.get $operation) (i32.const 19))
    (then (return_call $thread-interrupt-scope (local.get $a) (i32.eqz (ref.is_null (local.get $b))) (i32.const 0))))
  #@(if (i32.ge_u (local.get $operation) (i32.const 20))
    (then (return_call $thread-prompt (local.get $operation) (local.get $a) (local.get $b))))
  #@(if (i32.eq (local.get $operation) (i32.const 11))
    (then (local.set $scan (global.get $threads))
      (loop $all
        (if (ref.is_null (local.get $scan)) (then (return (local.get $result))))
        (local.set $thread (ref.cast (ref $green-thread) (call $car (local.get $scan))))
        (if (i32.lt_s (struct.get $green-thread $state (local.get $thread)) (i32.const 2))
          (then (local.set $result (call $cons (struct.get $green-thread $public (local.get $thread)) (local.get $result)))))
        (local.set $scan (call $cdr (local.get $scan))) (br $all))))
  #@(local.set $thread (ref.cast (ref $green-thread) (local.get $a)))
  #@(if (i32.eq (local.get $operation) (i32.const 2))
    (then (struct.set $green-thread $public (local.get $thread) (local.get $b))
      (if (i32.eqz (call $value-n (local.get $thread)))
        (then (struct.set $green-thread $started (local.get $thread) (i32.const 1))))
      (return (local.get $b))))
  #@(if (i32.eq (local.get $operation) (i32.const 3))
    (then (return (struct.get $green-thread $public (local.get $thread)))))
  #@(if (i32.eq (local.get $operation) (i32.const 6))
    (then (call $thread-notify (local.get $thread) (local.get $b)) (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 7))
    (then (return (call $bool (i32.lt_s (struct.get $green-thread $state (local.get $thread)) (i32.const 2))))))
  #@(if (i32.eq (local.get $operation) (i32.const 8))
    (then (call $thread-set-state (local.get $thread) (i32.const 2))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $thread)) (call $car (local.get $b)))
      (struct.set $obj $c (ref.cast (ref $obj) (local.get $thread)) (call $cdr (local.get $b)))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 9))
    (then (return (struct.get $obj $b (ref.cast (ref $obj) (local.get $thread))))))
  #@(if (i32.eq (local.get $operation) (i32.const 10))
    (then (return (struct.get $obj $c (ref.cast (ref $obj) (local.get $thread))))))
  #@(if (i32.eq (local.get $operation) (i32.const 12))
    (then
      (struct.set $green-thread $interrupts (local.get $thread)
        (call $cons (local.get $b) (struct.get $green-thread $interrupts (local.get $thread))))
      (if (ref.eq (local.get $thread) (global.get $current-thread))
        (then
          (call $poll-epoch-advance)
          (global.set $thread-observation (global.get $poll-epoch-base))
          (global.set $thread-pending (struct.get $green-thread $interrupts (local.get $thread)))))
      (if (i32.eq (struct.get $green-thread $state (local.get $thread)) (i32.const 1))
        (then (call $thread-set-state (local.get $thread) (i32.const 0))))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $operation) (i32.const 15))
    (then (return (call $int (call $value-n (local.get $thread))))))
  (wat-fail :unsupported)
  #@(ref.null eq))

(define-runtime-section thread-runtime-wat ()
  #@(type $prompt-scope (struct (field $frame (ref null eq)) (field $prompt (ref null eq))
    (field $key (mut (ref null eq))) (field $depth i32)))
  #@(global $prompt-scope (mut (ref null $prompt-scope)) (ref.null $prompt-scope))
  (runtime-wat-forms (list `(type $thread-context (struct
    ,@(loop for (name type initial) in *thread-state* collect
      `(field ,type))))))
  #@(type $green-thread (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $state (mut i32)) (field $context (mut (ref null $thread-context)))
    (field $memory-offset (mut i32)) (field $capacity (mut i32)) (field $memory-bytes (mut i32))
    (field $public (mut (ref null eq))) (field $interrupts (mut (ref null eq))) (field $deadline (mut f64)) (field $started (mut i32))
    (field $waiting-loopback (mut i32)) (field $waiting-events (mut i32))
    (field $park (mut (ref null eq)))
    (field $next (mut (ref null $green-thread))) (field $prev (mut (ref null $green-thread))))))
  #@(global $suspended-threads (mut i32) (i32.const 0))
  #@(type $thread-scratch-block (struct (field $offset i32) (field $capacity i32)
    (field $next (mut (ref null $thread-scratch-block)))))
  #@(global $thread-free-blocks (mut (ref null $thread-scratch-block)) (ref.null $thread-scratch-block))
  #@(type $thread-service-type (func))
  #@(table $thread-services (export "thread-services") 1 1 funcref)
  #@(memory $thread-memory (export "thread-scratch-memory") 0)
  #@(global $threads (mut (ref null eq)) (ref.null eq))
  ;; Hosts hand back numeric IDs. Avoid walking the live list again on
  ;; every resume. Park notifications still use fresh object identities.
  #@(global $thread-index (mut (ref $objects)) (array.new_default $objects (i32.const 8)))
  #@(global $thread-ready (mut (ref null $green-thread)) (ref.null $green-thread))
  #@(global $thread-deadline (mut f64) (f64.const -1))
  #@(global $current-thread (mut (ref null $green-thread)) (ref.null $green-thread))
  #@(global $next-thread (mut i32) (i32.const 0))
  #@(global $thread-free-ids (mut (ref null eq)) (ref.null eq))
  #@(global $thread-active (export "thread-active") (mut i32) (i32.const 0))
  #@(global $thread-mask (mut i32) (i32.const 0))
  #@(global $thread-budget (mut i32) (i32.const 2048))
  ;; Live bindings are private to the installer and verified consumers. The
  ;; immutable ordinary bindings always run the real observation via token 0.
  #@(global $poll-epoch-base (export "poll-epoch-base") (mut i64)
    (i64.const ,+poll-epoch-stride+))
  ;; Private across threads. Track reentry and interruptions independently
  ;; of the budget clock used to invalidate outstanding native grants.
  #@(global $thread-observation (mut i64) (i64.const ,+poll-epoch-stride+))
  #@(global $poll-epoch-ordinary (export "poll-epoch-ordinary") i64 (i64.const 0))
  #@(global $poll-active-ordinary (export "poll-active-ordinary") i32 (i32.const 1))
  ;; Credit belongs to the active epoch. Never save it in a thread or image.
  #@(global $interpreter-poll-token (mut i64) (i64.const 0))
  ;; Derived from the current thread on entry, never restored from a stale
  ;; saved context: another thread can enqueue an interrupt while it sleeps.
  #@(global $thread-pending (mut (ref null eq)) (ref.null eq))
  #@(global $thread-slice-deadline (mut f64) (f64.const 0))
  ($thread-find) ($thread-create) ($thread-current) ($thread-free-scratch) ($thread-allocate-scratch) ($thread-save) ($thread-enter) ($thread-callback-enter)
  ($thread-check-switch) ($thread-switch) ($thread-checkpoint) ($thread-checkpoint-service)
  ($poll-epoch-advance) ($native-poll-token) ($poll-epoch-token)
  ($thread-work-range-error) ($native-work-limit) ($native-work-complete) ($native-loop-limit) ($native-loop-boundary)
  ($thread-set-state) ($thread-arm) ($thread-disarm) ($thread-notify) ($thread-wake) ($thread-park)
  ($thread-note-deadline) ($thread-expire) ($thread-next) ($thread-delay)
  ($thread-run) ($thread-failed) ($thread-id) ($thread-main-state) ($thread-retire)
  ($thread-interrupt-scope) ($live-prompt) ($thread-prompt) ($thread-operation))
