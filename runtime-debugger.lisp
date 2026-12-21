;;;; Interpreter debugging and live HIR inspection.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun $optimization-quality-level-cl ()
  (runtime-function-definition '$optimization-quality-level-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$optimization-quality-level-cl
                   'miricl-runtime:optimization-quality-level))))

(define-runtime-function $optimize-debug-level
    (($qualities :nullable-object) ($inherited :nullable-object)) (:nullable-object)
  ;; The outer list is public source data. Check cycles and dotted tails before
  ;; entering the worker; each quality pair is checked within the worker.
  #@(call $check-apply-list (local.get $qualities))
  #@(call $optimization-quality-level-cl (local.get $qualities) (local.get $inherited)
      ,(clos-library-reference 'debug)
      ,(clos-library-reference '%optimization-quality-error)))

(defun debug-protected-call (expression cleanup)
  (runtime-wat-sequence
    #@(block $returned
      (block $thrown
        (try_table (catch $transfer $thrown)
          (local.set $result ,(runtime-wat-sequence expression)) (br $returned)))
      (local.set $thrown (i32.const 1)))
    cleanup
    #@(if (local.get $thrown) (then (throw $transfer)))
    #@(local.get $result)))

(define-runtime-function $debug-declarations (($specs :nullable-object) ($level i32)) (i32)
  (:locals ($spec :nullable-object) ($value :nullable-object))
  #@(if (i32.eqz (global.get $debug-ready)) (then (return (local.get $level))))
  (wat-list-loop ($specs)
    #@(local.set $spec (call $car (local.get $specs)))
    #@(if (i32.eq (call $operator (local.get $spec)) (i32.const ,(runtime-symbol-id 'optimize)))
      (then
        (local.set $value (call $apply ,(clos-library-reference '%optimize-debug-level)
          (call $cons (call $cdr (local.get $spec))
            (call $cons (if (result (ref null eq)) (i32.lt_s (local.get $level) (i32.const 0))
              (then (ref.null eq)) (else (call $int (local.get $level)))) (ref.null eq)))))
        (if (i32.eqz (ref.is_null (local.get $value)))
          (then (local.set $level (call $natural-count (local.get $value))))))))
  #@(local.get $level))

(define-runtime-function $debug-closure-body (($body :nullable-object) ($env :nullable-object)) (:nullable-object)
  (:locals ($scan :nullable-object) ($binding :nullable-object) ($level i32))
  #@(if (i32.eqz (global.get $debug-ready)) (then (return (local.get $body))))
  #@(local.set $level (i32.const -1))
  #@(local.set $scan (local.get $body))
  #@(block $done (loop $next
    (br_if $done (i32.ne (call $operator (call $car (local.get $scan))) (i32.const ,(runtime-symbol-id 'declare))))
    (local.set $level (call $debug-declarations (call $cdr (call $car (local.get $scan))) (local.get $level)))
    (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  #@(if (i32.ge_s (local.get $level) (i32.const 0)) (then (return (local.get $body))))
  #@(local.set $binding (call $find (local.get $env) (call $id ,(clos-library-reference '%debug-level))))
  #@(if (ref.is_null (local.get $binding))
    (then
      (if (i32.eqz (call $boundp ,(clos-library-reference '%debug-default-level))) (then (return (local.get $body))))
      (local.set $level (call $natural-count (call $symbol-value ,(clos-library-reference '%debug-default-level)))))
    (else (local.set $level (call $natural-count (call $binding-value (local.get $binding))))))
  #@(if (i32.ne (local.get $level) (i32.const 3)) (then (return (local.get $body))))
  ;; Capture the lexical policy, sharing the existing executable body.
  #@(call $cons (call $symbol-value ,(clos-library-reference '%debug-declaration)) (local.get $body)))

(define-runtime-function $debug-body
    (($body :nullable-object) ($env :nullable-object) ($stop :nullable-object) ($level i32)) (:nullable-object)
  (:locals ($saved :nullable-object) ($enabled i32) ($frame :nullable-object)
           ($name :nullable-object) ($result :nullable-object) ($thrown i32))
  #@(local.set $saved (global.get $debug-frames))
  #@(local.set $enabled (global.get $debug-evaluating))
  #@(local.set $env (call $bind (local.get $env) ,(clos-library-reference '%debug-level) (call $int (local.get $level))))
  #@(global.set $debug-evaluating (i32.eq (local.get $level) (i32.const 3)))
  #@(if (global.get $debug-evaluating)
    (then
      (local.set $name (if (result (ref null eq)) (global.get $backtrace-depth)
        (then (call $backtrace-name (call $materialize-backtrace-frame
          ,(backtrace-slot-wat))))
        (else (call $symbol (i32.const ,(runtime-symbol-id 'eval))))))
      (local.set $frame (call $vector-from-list
        (call $cons (local.get $name) (call $cons (ref.null eq)
          (call $cons (local.get $env) (call $cons (call $int (global.get $debug-depth))
            (call $cons (ref.null eq) (call $cons (call $int (global.get $backtrace-depth)) (ref.null eq))))))) (i32.const 6)))
      (global.set $debug-frames (struct.new $debug-link (i32.const 0) (local.get $frame)
        (global.get $debug-frames) (global.get $backtrace-depth) (i32.const 0) (ref.null eq)))))
  (debug-protected-call #@(call $body (local.get $body) (local.get $env) (local.get $stop))
    #@(block (global.set $debug-frames (local.get $saved)) (global.set $debug-evaluating (local.get $enabled)))))

(define-runtime-function $eval (($form :nullable-object) ($env :nullable-object)) (:nullable-object)
  ;; Only a reader occurrence establishes dynamic state. Ordinary library
  ;; forms and tail calls retain the small evaluator entry.
  #@(if (i32.and (ref.test (ref $cons) (local.get $form))
                 (i32.eqz (ref.is_null (global.get $diagnostic-input))))
    (then (if (struct.get $cons $hash (ref.cast (ref $cons) (local.get $form)))
      (then (return_call $diagnostic-run
        (call $diagnostic-index (local.get $form) (ref.null eq) (i32.const 0))
        (local.get $form) (local.get $env) (i32.const 0))))))
  #@(return_call $eval-entry (local.get $form) (local.get $env)))

(define-runtime-function $eval-entry (($form :nullable-object) ($env :nullable-object)) (:nullable-object)
  #@(if (global.get $debug-evaluating)
    (then (return_call $debug-eval (local.get $form) (local.get $env))))
  #@(return_call $eval0 (local.get $form) (local.get $env)))

(define-runtime-function $debug-eval (($form :nullable-object) ($env :nullable-object)) (:nullable-object)
  (:locals ($frame (ref $vector)) ($form0 :nullable-object) ($env0 :nullable-object)
           ($result :nullable-object) ($thrown i32) ($depth i32) ($entry :nullable-object))
  #@(local.set $frame (call $vector-data (call $car (global.get $debug-frames))))
  #@(local.set $form0 (array.get $vector (local.get $frame) (i32.const 1)))
  #@(local.set $env0 (array.get $vector (local.get $frame) (i32.const 2)))
  #@(local.set $depth (global.get $debug-depth))
  #@(global.set $debug-depth (i32.add (local.get $depth) (i32.const 1)))
  #@(array.set $vector (local.get $frame) (i32.const 1) (local.get $form))
  #@(array.set $vector (local.get $frame) (i32.const 2) (local.get $env))
  #@(local.set $entry (call $bool (ref.is_null (array.get $vector (local.get $frame) (i32.const 4)))))
  #@(array.set $vector (local.get $frame) (i32.const 4) (call $symbol (i32.const 1)))
  (debug-protected-call
    #@(block (result (ref null eq))
      (drop (call $apply ,(clos-library-reference 'miricl-debugger::%before-form)
        (call $cons (call $car (global.get $debug-frames)) (call $cons (local.get $entry) (ref.null eq)))))
      (call $eval0 (local.get $form) (local.get $env)))
    #@(block
      (array.set $vector (local.get $frame) (i32.const 1) (local.get $form0))
      (array.set $vector (local.get $frame) (i32.const 2) (local.get $env0))
      (global.set $debug-depth (local.get $depth)))))

(define-runtime-function $apply (($name :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(return_call $apply-mode (local.get $name) (local.get $args) (i32.const 0)))

(define-runtime-function $apply-mode (($name :nullable-object) ($args :nullable-object) ($ieee i32)) (:nullable-object)
  #@(if (global.get $debug-evaluating)
    (then (return_call $debug-apply-mode (local.get $name) (local.get $args) (i32.const 0) (local.get $ieee))))
  #@(return_call $apply0-mode (local.get $name) (local.get $args) (local.get $ieee)))

;; Like APPLY0-READY, this requires checked internal arguments and an entry
;; checkpoint already performed by the caller.
(define-runtime-function $apply-ready (($name :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(return_call $apply-ready-mode (local.get $name) (local.get $args) (i32.const 0)))

(define-runtime-function $apply-ready-mode (($name :nullable-object) ($args :nullable-object) ($ieee i32)) (:nullable-object)
  #@(if (global.get $debug-evaluating)
    (then (return_call $debug-apply-mode (local.get $name) (local.get $args) (i32.const 1) (local.get $ieee))))
  #@(return_call $apply0-ready-mode (local.get $name) (local.get $args) (local.get $ieee)))

(define-runtime-function $debug-apply
    (($name :nullable-object) ($args :nullable-object) ($ready i32)) (:nullable-object)
  #@(return_call $debug-apply-mode (local.get $name) (local.get $args) (local.get $ready) (i32.const 0)))

(define-runtime-function $debug-apply-mode
    (($name :nullable-object) ($args :nullable-object) ($ready i32) ($ieee i32)) (:nullable-object)
  (:locals ($result :nullable-object) ($thrown i32))
  ;; Callees select their own lexical policy. Debugger/library/native calls do
  ;; not inherit stepping dynamically from their interpreted caller.
  #@(global.set $debug-evaluating (i32.const 0))
  (debug-protected-call #@(if (result (ref null eq)) (local.get $ready)
    (then (call $apply0-ready-mode (local.get $name) (local.get $args) (local.get $ieee)))
    (else (call $apply0-mode (local.get $name) (local.get $args) (local.get $ieee))))
    #@(global.set $debug-evaluating (i32.const 1))))

(define-runtime-function $debug-stack-string () (:nullable-object)
  (:locals ($cursor i32) ($i i32) ($bytes (ref $digits)) ($text :nullable-object))
  ;; Diagnostic formatting shares the transport scratch buffer. Preserve output
  ;; already produced by the stopped application before formatting the trace.
  #@(local.set $cursor (global.get $cursor))
  #@(local.set $bytes (array.new_default $digits (local.get $cursor)))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $cursor)))
    (array.set $digits (local.get $bytes) (local.get $i) (i32.load8_u (local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(global.set $cursor (i32.const 0))
  #@(call $print-backtrace)
  #@(local.set $text (call $decode-text (i32.const 0) (global.get $cursor)))
  #@(local.set $i (i32.const 0))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $cursor)))
    (i32.store8 (local.get $i) (array.get $digits (local.get $bytes) (local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(global.set $cursor (local.get $cursor))
  #@(local.get $text))

;; A stopped backtrace uses the depth at entry. Neither that display index
;; nor the public vector's mutable slots can authorize a nonlocal transfer.
;; Only the running thread owns the link, and only HIR calls with an active
;; site and a replayable argument packet install a landing.
(define-runtime-function $debug-frame-command
    (($args :nullable-object) ($op i32) ($frame :nullable-object) ($values :nullable-object)) (:nullable-object)
  (:locals ($scan :nullable-object) ($link (ref $debug-link)) ($depth i32) ($site :nullable-object)
           ($target (ref $obj)) ($tags :nullable-object))
  #@(if (i32.eq (local.get $op) (i32.const 35))
    (then ,(wat-arity 3)) (else ,(wat-arity 2)))
  ;; CATCH records the installing activation's absolute depth in N. Look
  ;; only in this thread's dynamic chain, including calls without a debug
  ;; link. Expose the tags themselves on a fresh spine, never the targets.
  #@(if (i32.eq (local.get $op) (i32.const 36))
    (then
      (local.set $depth (call $natural-count (local.get $frame)))
      (local.set $scan (global.get $catches))
      ,(wat-list-loop ($scan)
         #@(local.set $target (ref.cast (ref $obj) (call $car (local.get $scan))))
         #@(if (i32.eq (struct.get $obj $n (local.get $target)) (local.get $depth))
           (then (local.set $tags (call $cons (struct.get $obj $a (local.get $target)) (local.get $tags))))))
      (return (local.get $tags))))
  #@(if (i32.eq (local.get $op) (i32.const 32))
    (then (local.set $depth (call $natural-count (local.get $frame)))))
  #@(local.set $scan (global.get $debug-frames))
  #@(block $absent (loop $next
    (br_if $absent (ref.is_null (local.get $scan)))
    (local.set $link (ref.cast (ref $debug-link) (local.get $scan)))
    (local.set $scan (struct.get $debug-link $cdr (local.get $link)))
    (if (i32.eq (local.get $op) (i32.const 32))
      (then
        (br_if $next (i32.ne (struct.get $debug-link $depth (local.get $link)) (local.get $depth)))
        (return (struct.get $debug-link $car (local.get $link)))))
    (br_if $next (i32.eqz (ref.eq (local.get $frame) (struct.get $debug-link $car (local.get $link)))))
    (br_if $absent (global.get $javascript-depth))
    (br_if $absent (i32.eqz (struct.get $debug-link $replay (local.get $link))))
    (br_if $absent (ref.is_null (local.tee $site (struct.get $debug-link $site (local.get $link)))))
    (br_if $absent (i32.eqz (ref.eq (local.get $site)
      (array.get $vector (call $vector-data (local.get $frame)) (i32.const 6)))))
    (if (i32.eq (local.get $op) (i32.const 33)) (then (return (call $symbol (i32.const 1)))))
    ;; Preserve the command and its owned result spine across cleanup calls
    ;; in the ordinary transfer packet. A cleanup may supersede this exit.
    (call $check-apply-list (local.get $values))
    (call $transfer-to (struct.new $debug-exit (local.get $link)
      (i32.eq (local.get $op) (i32.const 35)) (call $copy-checked-spine (local.get $values)))
      (ref.null eq))))
  #@(if (i32.ge_u (local.get $op) (i32.const 34)) (then ,(wat-fail :control-error :expired-frame)))
  #@(ref.null eq))

(define-runtime-function $debug-operation (($args :nullable-object)) (:nullable-object)
  (:locals ($op i32) ($a :nullable-object) ($b :nullable-object) ($env :nullable-object)
           ($frame-data (ref $vector)) ($live (ref $vector))
           ($binding :nullable-object) ($result :nullable-object) ($seen :nullable-object) ($name :nullable-object))
  (wat-arity 1 3)
  #@(local.set $op (call $natural-count (call $car (local.get $args))))
  #@(local.set $a (call $car (call $cdr (local.get $args))))
  #@(local.set $b (call $car (call $cdr (call $cdr (local.get $args)))))
  ;; Only the main WASI thread owns the terminal's input subscription.
  #@(if (i32.eq (local.get $op) (i32.const 30))
    (then (return (call $bool (i32.and (i32.eqz (call $thread-id))
      (i32.eqz (ref.is_null (table.get $debug-terminal-services (i32.const 0)))))))))
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const 28)) (i32.const 1))
    (then (return_call $function-attribute (local.get $a) (local.get $b)
            (i32.sub (local.get $op) (i32.const 26)))))
  ;; Give a closure a debug symbol without publishing a global binding.
  #@(if (i32.eq (local.get $op) (i32.const 31))
    (then ,(wat-arity 3)
      (if (i32.ne (call $tag (local.get $a)) (i32.const 8))
        (then (call $list-type-error (local.get $a) (i32.const ,(runtime-symbol-id 'function)))))
      (call $require-symbol (local.get $b))
      (return_call $maybe-name-function (local.get $b) (local.get $a))))
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const 32)) (i32.const 4))
    (then (return_call $debug-frame-command (local.get $args) (local.get $op) (local.get $a) (local.get $b))))
  #@(if (i32.ge_u (local.get $op) (i32.const 14))
    (then (return_call $diagnostic-operation (local.get $op) (local.get $a) (local.get $b))))
  #@(if (i32.eqz (local.get $op)) (then (return (call $copy-spine (global.get $debug-frames) (i32.const 0)))))
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then (return_call $debug-stack-string)))
  #@(if (i32.eq (local.get $op) (i32.const 4))
    (then (global.set $debug-step-depth
      (if (result i32) (ref.is_null (local.get $a)) (then (i32.const -1))
        (else (i32.sub (call $natural-count (local.get $a)) (i32.const 2))))) (return (ref.null eq))))
  #@(if (i32.eq (local.get $op) (i32.const 5))
    (then (return (call $bool (i32.or (i32.eq (global.get $debug-step-depth) (i32.const -2))
      (i32.and (i32.ge_s (global.get $debug-step-depth) (i32.const 0))
        (i32.le_s (global.get $debug-depth) (global.get $debug-step-depth))))))))
  #@(if (i32.eq (local.get $op) (i32.const 6)) (then (return (call $int (global.get $debug-depth)))))
  #@(if (i32.eq (local.get $op) (i32.const 8)) (then (return (call $int (global.get $backtrace-saved-depth)))))
  #@(if (i32.eq (local.get $op) (i32.const 9)) (then (return (call $int (call $thread-id)))))
  #@(if (i32.eq (local.get $op) (i32.const 10))
    (then (global.set $debug-internal (i32.eqz (ref.is_null (local.get $a)))) (return (ref.null eq))))
  #@(if (i32.eq (local.get $op) (i32.const 11))
    (then (return (call $bool (i32.and (global.get $debug-connected) (i32.eqz (global.get $debug-internal)))))))
  #@(if (i32.or (i32.eq (local.get $op) (i32.const 12)) (i32.eq (local.get $op) (i32.const 13)))
    (then
      (if (ref.is_null (table.get $debug-terminal-services (i32.const 0))) (then ,(wat-fail :unsupported)))
      (return (call_indirect $debug-terminal-services (type $debug-terminal-service-type)
        (i32.sub (local.get $op) (i32.const 12)) (local.get $a) (i32.const 0)))))
  #@(if (i32.eqz (call $member-eq (local.get $a) (global.get $debug-frames))) (then ,(wat-fail :control-error :expired-frame)))
  #@(local.set $frame-data (call $vector-data (local.get $a)))
  #@(if (i32.lt_u (call $vector-length (local.get $frame-data)) (i32.const 6)) (then ,(wat-fail :malformed-form)))
  #@(if (i32.and (i32.eq (local.get $op) (i32.const 1)) (i32.gt_u (call $vector-length (local.get $frame-data)) (i32.const 6)))
    (then
      (if (i32.eqz (ref.test (ref $vector) (array.get $vector (local.get $frame-data) (i32.const 6))))
        (then ,(wat-fail :malformed-form)))
      (local.set $live (call $vector-data (array.get $vector (local.get $frame-data) (i32.const 6))))
      (if (i32.ne (call $vector-length (local.get $live)) (i32.const 3)) (then ,(wat-fail :malformed-form)))
      (return (call $apply ,(clos-library-reference 'miricl-compiler::eval-hir-in-frame)
        (call $cons (local.get $b) (call $cons (array.get $vector (local.get $live) (i32.const 0))
          (call $cons (array.get $vector (local.get $live) (i32.const 1))
            (call $cons (array.get $vector (local.get $live) (i32.const 2)) (ref.null eq)))))))))
  #@(local.set $env (array.get $vector (local.get $frame-data) (i32.const 2)))
  #@(if (i32.eq (local.get $op) (i32.const 1))
    (then ,(if *source-bootstrap-p* '(return_call $eval (local.get $b) (local.get $env))
               (wat-fail :control-error))))
  #@(if (i32.eq (local.get $op) (i32.const 2))
    (then
      (block $done (loop $next (br_if $done (ref.is_null (local.get $env)))
        (local.set $binding (call $car (local.get $env)))
        (if (i32.and (ref.test (ref $environment-binding) (local.get $binding))
                    (i32.and (i32.eq (call $tag (local.get $binding)) (i32.const 9))
                      (i32.and (i32.ge_s (call $value-n (local.get $binding)) (i32.const 0))
                      (i32.eqz (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))))))))
          (then
            (local.set $name (struct.get $environment-binding $name (ref.cast (ref $environment-binding) (local.get $binding))))
            (if (i32.and (i32.eqz (call $member-eq (local.get $name) (local.get $seen)))
                        (i32.ne (call $id (local.get $name)) (call $id ,(clos-library-reference '%debug-level))))
              (then
                (local.set $seen (call $cons (local.get $name) (local.get $seen)))
                (if (ref.is_null (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding))))
                  (then (local.set $result (call $cons
                    (call $cons (local.get $name) (call $binding-value (local.get $binding))) (local.get $result)))))))))
        (local.set $env (call $cdr (local.get $env))) (br $next)))
      (return (call $reverse-onto (local.get $result) (ref.null eq) (i32.const 1)))))
  (wat-fail :unsupported)
  #@(ref.null eq))

(define-runtime-section source-debugger-runtime-wat ()
  ($debug-declarations) ($debug-closure-body) ($debug-body) ($eval) ($eval-entry) ($debug-eval))

(define-runtime-section debugger-runtime-wat ()
  #@(type $debug-terminal-service-type (func (param i32 (ref null eq)) (result (ref null eq))))
  #@(table $debug-terminal-services 1 1 funcref)
  #@(global $debug-ready (mut i32) (i32.const 0))
  #@(global $debug-connected (export "debugger-connected") (mut i32) (i32.const 0))
  #@(global $debug-evaluating (export "debug-evaluating") (mut i32) (i32.const 0))
  #@(global $debug-internal (mut i32) (i32.const 0))
  #@(global $debug-depth (mut i32) (i32.const 0))
  #@(global $debug-step-depth (mut i32) (i32.const -1))
  ;; FRAMES copies this private spine. Only the frame vectors are public.
  #@(type $debug-link (sub final $cons (struct ,@(cons-layout-fields)
    (field $depth i32) (field $replay i32) (field $site (mut (ref null eq))))))
  #@(type $debug-exit (struct (field $link (ref $debug-link)) (field $return i32) (field $values (ref null eq))))
  #@(global $debug-frames (mut (ref null eq)) (ref.null eq))
  ($optimization-quality-level-cl) ($optimize-debug-level)
  (if *source-bootstrap-p* (source-debugger-runtime-wat) "")
  ($apply) ($apply-mode) ($apply-ready) ($apply-ready-mode) ($debug-apply) ($debug-apply-mode) ($debug-stack-string)
  ($debug-frame-command) ($debug-operation))
