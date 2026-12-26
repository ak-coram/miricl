;;;; Evaluation and special forms.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $operator
    (($form :nullable-object))
    (i32)
  #@(if (result i32) (i32.eq (call $tag (local.get $form)) (i32.const 7))
      (then (call $id (call $car (local.get $form)))) (else (i32.const -1))))

(define-runtime-function $body
    (($body :nullable-object) ($env :nullable-object) ($stop :nullable-object))
    (:nullable-object)
  (:locals ($value :nullable-object) ($debug i32))
  ;; All adjacent declarations share the incoming contour for callbacks.
  #@(if (call $custom-body-declarations-p (local.get $body))
    (then (local.set $env (call $apply ,(clos-library-reference '%body-declaration-environment)
      (call $cons (local.get $body) (call $cons (local.get $env) (ref.null eq)))))
      (local.set $body (call $secondary-value))))
  #@(local.set $debug (i32.const -1))
  #@(call $clear-values)
  #@(block $declarations-done (loop $declarations
    (br_if $declarations-done (i32.ne (call $operator (call $car (local.get $body)))
                                      (i32.const ,(runtime-symbol-id 'declare))))
    (local.set $debug (call $debug-declarations (call $cdr (call $car (local.get $body))) (local.get $debug)))
    (local.set $env (call $declare (call $cdr (call $car (local.get $body))) (local.get $env) (local.get $stop)))
    (local.set $body (call $cdr (local.get $body))) (br $declarations)))
  #@(if (i32.ge_s (local.get $debug) (i32.const 0))
    (then (return_call $debug-body (local.get $body) (local.get $env) (local.get $stop) (local.get $debug))))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $body)))
    ;; No work remains after the final body form. Keep the evaluator's
    ;; dispatch frames off the native stack; the caller still owns unwinding.
    (if (ref.is_null (call $cdr (local.get $body)))
      (then (return_call $eval-cell (local.get $body) (local.get $env))))
    (local.set $value (call $eval-cell (local.get $body) (local.get $env)))
    (local.set $body (call $cdr (local.get $body))) (br $next)))
  #@(local.get $value))

(define-runtime-function $eval-list
    (($args :nullable-object) ($env :nullable-object))
    (:nullable-object)
  #@(if (result (ref null eq)) (ref.is_null (local.get $args)) (then (ref.null eq))
      (else (call $cons (call $eval-cell (local.get $args) (local.get $env))
                        (call $eval-list (call $cdr (local.get $args)) (local.get $env))))))

(define-runtime-function $eval-small-values
    (($args :nullable-object) ($env :nullable-object) ($count i32))
    (:nullable-object :nullable-object :nullable-object i32)
  (:locals ($a :nullable-object) ($b :nullable-object) ($c :nullable-object))
  ;; COUNT comes from a checked proper-list probe, at most three. Capture the
  ;; forms before callbacks can mutate their source spine, then evaluate them
  ;; left to right and retain only each operand's primary value.
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $b (call $car (call $cdr (local.get $args))))
  #@(local.set $c (call $car (call $cdr (call $cdr (local.get $args)))))
  #@(if (local.get $count) (then (local.set $a (call $eval (local.get $a) (local.get $env)))))
  #@(if (i32.gt_u (local.get $count) (i32.const 1))
    (then (local.set $b (call $eval (local.get $b) (local.get $env)))))
  #@(if (i32.gt_u (local.get $count) (i32.const 2))
    (then (local.set $c (call $eval (local.get $c) (local.get $env)))))
  #@(local.get $a) #@(local.get $b) #@(local.get $c) #@(local.get $count))

(define-runtime-function $small-value-count (($args :nullable-object)) (i32)
  (:locals ($scan :nullable-object) ($count i32))
  #@(local.set $scan (local.get $args))
  ;; A bounded probe avoids a whole-spine prewalk for overflow calls. The
  ;; overflow collector validates the remainder while evaluating its forms.
  #@(loop $next
    (if (ref.is_null (local.get $scan)) (then (return (local.get $count))))
    (if (i32.eq (local.get $count) (i32.const 3)) (then (return (i32.const -1))))
    (local.set $scan (call $cdr (local.get $scan)))
    (local.set $count (i32.add (local.get $count) (i32.const 1))) (br $next))
  #@(unreachable))

(define-runtime-function $eval-overflow-values
    (($args :nullable-object) ($env :nullable-object)) (:nullable-object i32)
  (:locals ($scan :nullable-object) ($slow :nullable-object) ($head :nullable-object)
           ($tail :nullable-object) ($cell :nullable-object) ($count i32))
  #@(local.set $scan (local.get $args))
  #@(local.set $slow (local.get $args))
  ;; Build an owned argument spine and its count in one traversal. Validate
  ;; every source cell and detect cycles before another iteration can recur.
  #@(block $invalid
    (block $done (loop $next
      (br_if $done (ref.is_null (local.get $scan)))
      (br_if $invalid (i32.ne (call $tag (local.get $scan)) (i32.const 7)))
      (local.set $cell (call $cons (call $eval-cell (local.get $scan) (local.get $env)) (ref.null eq)))
      (if (ref.is_null (local.get $tail)) (then (local.set $head (local.get $cell)))
        (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (local.get $cell))))
      (local.set $tail (local.get $cell))
      (local.set $scan (call $cdr (local.get $scan)))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (if (i32.eqz (i32.and (local.get $count) (i32.const 1)))
        (then (local.set $slow (call $cdr (local.get $slow)))
          (br_if $invalid (ref.eq (local.get $scan) (local.get $slow)))))
      (br $next)))
    (return (local.get $head) (local.get $count)))
  #@(call $type-fail (local.get $args) (call $symbol-value ,(clos-library-reference '%proper-list-type))
    (i32.const ,(runtime-error-code :expected-designator)))
  #@(unreachable))

;; Keep the first two evaluated arguments in native Wasm results. Follow the
;; source spine after each evaluation so callbacks retain their mutation order;
;; larger calls use the checked, owned overflow collector.
(define-runtime-function $eval-call-arguments
    (($forms :nullable-object) ($env :nullable-object))
    (:nullable-object :nullable-object :nullable-object i32)
  (:locals ($a :nullable-object) ($b :nullable-object) ($tail :nullable-object)
           ($scan :nullable-object) ($count i32))
  #@(local.set $scan (local.get $forms))
  #@(if (i32.eqz (ref.is_null (local.get $scan)))
    (then
      (local.set $a (call $eval-cell (local.get $scan) (local.get $env)))
      (local.set $scan (call $cdr (local.get $scan)))
      (local.set $count (i32.const 1))
      (if (i32.eqz (ref.is_null (local.get $scan)))
        (then
          (local.set $b (call $eval-cell (local.get $scan) (local.get $env)))
          (local.set $scan (call $cdr (local.get $scan)))
          (local.set $count (i32.const 2))
          (if (i32.eqz (ref.is_null (local.get $scan)))
            (then
              (call $eval-overflow-values (local.get $scan) (local.get $env))
              (local.set $count) (local.set $tail)
              (local.set $count (i32.add (local.get $count) (i32.const 2)))))))))
  #@(local.get $a) #@(local.get $b) #@(local.get $tail) #@(local.get $count))

(define-runtime-function $eval-apply-fixed
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object)
     ($tail :nullable-object) ($arity i32))
    (:nullable-object i32)
  (:locals ($function :nullable-object) ($id i32)
           ($result :nullable-object) ($thrown i32)
           ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object))
  #@(block $fast
    (block $ordinary
      ;; The checked fixed ABI accepts at most four evaluated operands.
      ;; Reject other arities before classifying the function.
      (br_if $ordinary (i32.gt_u (local.get $arity) (i32.const 4)))
      (br_if $ordinary (global.get $debug-evaluating))
      ;; The fixed whitelist below contains only standard CL functions.
      ;; Their symbol calls may rely on the ANSI definitions; actual function
      ;; objects still carry their own identity and implementation.
      (if (i32.lt_s (local.tee $id (call $id (local.get $name))) (i32.const 0))
        (then
          (local.set $function (local.get $name))
          (local.set $id (call $native-builtin-id (local.get $function)))))
      ;; Every supported fixed ID is inside the bootstrap symbol table.
      (br_if $ordinary (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*))))
      ,(native-standard-fixed-dispatch-wat #@(local.get $id)
        #@(local.get $arity) #@(br $fast) #@(br $ordinary)))
    (return (ref.null eq) (i32.const 0)))
  ;; A function-object hit is non-NIL; the default NIL local marks a symbol.
  ;; Whitelist membership proves the canonical factory's bounded builtin ID.
  #@(if (ref.is_null (local.get $function))
    (then
      (local.set $function (array.get $objects (global.get $canonical-builtin-functions)
        (i32.shl (local.get $id) (i32.const 1))))
      (if (ref.is_null (local.get $function))
        (then (local.set $function (call $canonical-builtin-function (local.get $id) (i32.const 0)))))))
  #@(local.set $backtrace-depth (global.get $backtrace-depth))
  #@(local.set $backtrace-frame (call $push-backtrace-frame
    (local.tee $backtrace-slot ,(backtrace-slot-wat '(local.get $backtrace-depth))) (local.get $name)))
  #@(global.set $backtrace-depth (i32.add (local.get $backtrace-depth) (i32.const 1)))
  #@(call $clear-values)
  ;; TAIL is the collector's checked, owned overflow spine. Read its values
  ;; without changing it so a miss retains the ordinary argument packet.
  ;; The contract selector proves one result even in a full values context.
  (debug-protected-call
    #@(ref.cast (ref null eq) (any.convert_extern
      (block $fixed-call (result externref)
        ;; LIST can own this unescaped collector spine. Reusing its overflow
        ;; cells preserves freshness without allocating them again in CALL3/4.
        ;; Shared contracts already proved a supported LIST arity (one to four).
        (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'list)))
          (then
            (if (global.get $thread-active) (then (call $thread-checkpoint)))
            (br $fixed-call (extern.convert_any
              (call $cons (local.get $a)
                (if (result (ref null eq)) (i32.gt_u (local.get $arity) (i32.const 1))
                  (then (call $cons (local.get $b) (local.get $tail)))
                  (else (ref.null eq))))))))
        ,@(loop for arity in '(1 2 0 3) collect
            `(if (i32.eq (local.get $arity) (i32.const ,arity))
               (then (br $fixed-call
                 (call ,(nth arity '($native-call0 $native-call1 $native-call2 $native-call3))
                   (extern.convert_any (local.get $function))
                   ,@(loop for argument in '((local.get $a) (local.get $b)
                                             (call $car (local.get $tail)))
                           repeat arity collect `(extern.convert_any ,argument)))))))
        (call $native-call4 (extern.convert_any (local.get $function))
          (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
          (extern.convert_any (call $car (local.get $tail)))
          (extern.convert_any (call $car (call $cdr (local.get $tail))))))))
    #@(block
      (call $replace-backtrace-frame (local.get $backtrace-slot) (local.get $backtrace-frame))
      (global.set $backtrace-depth (local.get $backtrace-depth))))
  #@(i32.const 1))

(define-runtime-function $ieee-dispatch-p (($name :nullable-object) ($ieee i32)) (i32)
  (:locals ($id i32))
  ;; Keep fixed arity calls for operations unaffected by the float policy.
  #@(if (i32.eqz (local.get $ieee)) (then (return (i32.const 0))))
  #@(local.set $id (call $id (local.get $name)))
  #@(if (i32.lt_s (local.get $id) (i32.const 0))
    (then (local.set $id (call $native-builtin-id (local.get $name)))))
  (wat-symbol-branch '(local.get $id) (miricl-compiler::native-ieee-operations)
    (wat-fragment #@(return (i32.const 1))))
  #@(i32.const 0))

(define-runtime-function $eval-apply
    (($name :nullable-object) ($args :nullable-object) ($ieee i32)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($rest :nullable-object)
           ($arity i32) ($result :nullable-object) ($hit i32))
  #@(block $ordinary
    (br_if $ordinary (call $ieee-dispatch-p (local.get $name) (local.get $ieee)))
    (br_if $ordinary (i32.ne (call $tag (local.get $args)) (i32.const 7)))
    (local.set $a (call $car (local.get $args)))
    (local.set $rest (call $cdr (local.get $args)))
    (local.set $arity (i32.const 1))
    (if (i32.eqz (ref.is_null (local.get $rest)))
      (then
        (br_if $ordinary (i32.ne (call $tag (local.get $rest)) (i32.const 7)))
        (br_if $ordinary (i32.eqz (ref.is_null (call $cdr (local.get $rest)))))
        (local.set $b (call $car (local.get $rest)))
        (local.set $arity (i32.const 2))))
    (call $eval-apply-fixed (local.get $name) (local.get $a) (local.get $b) (ref.null eq) (local.get $arity))
    (local.set $hit) (local.set $result)
    (if (local.get $hit) (then (return (local.get $result)))))
  #@(return_call $apply-mode (local.get $name) (local.get $args) (local.get $ieee)))

(define-runtime-function $source-ieee-mode (($env :nullable-object)) (i32)
  (:locals ($binding :nullable-object))
  ;; The initial package forms precede installation of the library symbols.
  #@(if (i32.eqz (array.len (global.get $clos-library-symbols))) (then (return (i32.const 0))))
  #@(local.set $binding (call $find-declaration (local.get $env) ,(clos-library-reference '%optimize-safety-level)))
  #@(if (ref.is_null (local.get $binding)) (then (return (i32.const 1))))
  #@(i32.lt_u (call $natural-count (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))) (i32.const 3)))

(define-runtime-function $source-default-environment (($env :nullable-object)) (:nullable-object)
  (:locals ($level :nullable-object))
  ;; No binding represents the default safety 1. Capture other proclamations
  ;; at definition time so later changes cannot affect an existing closure.
  #@(if (i32.eqz (ref.is_null (local.get $env))) (then (return (local.get $env))))
  #@(if (array.len (global.get $clos-library-symbols))
    (then
      (if (call $boundp ,(clos-library-reference '%safety-default-level))
        (then
          (local.set $level (call $symbol-value ,(clos-library-reference '%safety-default-level)))
          (if (i32.ne (call $natural-count (local.get $level)) (i32.const 1))
            (then (return (call $bind-declaration (local.get $env) ,(clos-library-reference '%optimize-safety-level)
              (local.get $level)))))))))
  #@(local.get $env))

(define-runtime-function $validate-params (($params :nullable-object)) ()
  (:locals ($seen :nullable-object) ($name :nullable-object) ($id i32))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $params)))
    (local.set $name (call $car (local.get $params)))
    (if (i32.eq (call $id (local.get $name)) (i32.const ,(runtime-symbol-id '&rest)))
      (then (local.set $params (call $cdr (local.get $params)))
        (call $arity (local.get $params) (i32.const 1) (i32.const 1))
        (local.set $name (call $car (local.get $params)))))
    (local.set $id (call $id (local.get $name)))
    (call $check-variable (local.get $name))
    ,(wat-fail-when #@(i32.and (i32.ge_u (local.get $id) (i32.const ,(runtime-symbol-id '&optional)))
                 (i32.le_u (local.get $id) (i32.const ,(runtime-symbol-id '&environment)))) :malformed-form)
    ,(wat-fail-when #@(i32.eqz (ref.is_null (call $find (local.get $seen) (local.get $id)))) :malformed-form)
    (local.set $seen (call $cons (call $node (i32.const 9) (local.get $id) (ref.null eq) (ref.null eq) (ref.null eq)) (local.get $seen)))
    (local.set $params (call $cdr (local.get $params))) (br $next))))

(define-runtime-function $declared-special-p
    (($name :nullable-object) ($body :nullable-object)) (i32)
  (:locals ($specs :nullable-object) ($spec :nullable-object))
  #@(block $done (loop $next
    (br_if $done (i32.ne (call $operator (call $car (local.get $body))) (i32.const ,(runtime-symbol-id 'declare))))
    (local.set $specs (call $cdr (call $car (local.get $body))))
    (block $specs-done (loop $spec-next (br_if $specs-done (ref.is_null (local.get $specs)))
      (local.set $spec (call $car (local.get $specs)))
      (if (i32.eq (call $id (call $car (local.get $spec))) (i32.const ,(runtime-symbol-id 'special)))
          (then (if (call $member-eq (local.get $name) (call $cdr (local.get $spec))) (then (return (i32.const 1))))))
      (local.set $specs (call $cdr (local.get $specs))) (br $spec-next)))
    (local.set $body (call $cdr (local.get $body))) (br $next)))
  #@(i32.const 0))

(define-runtime-function $eval-backquote
    (($form :nullable-object) ($env :nullable-object) ($depth i32)) (:nullable-object)
  (:locals ($id i32) ($splice i32) ($part :nullable-object) ($left :nullable-object) ($right :nullable-object)
           ($tail :nullable-object) ($splices :nullable-object) ($pending :nullable-object) ($next :nullable-object))
  #@(if (i32.eq (call $tag (local.get $form)) (i32.const 34))
    (then (local.set $left (call $eval-backquote (call $vector-list (local.get $form)) (local.get $env) (local.get $depth)))
      (call $clear-values)
      (return (call $vector-from-list (local.get $left) (call $proper-sequence-length (local.get $left))))))
  #@(if (i32.ne (call $tag (local.get $form)) (i32.const 7)) (then (return (local.get $form))))
  #@(local.set $id (call $id (call $car (local.get $form))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'quasiquote)))
    (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote)))
      (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-splicing)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-nsplicing))))))
    (then
      (call $arity (call $cdr (local.get $form)) (i32.const 1) (i32.const 1))
      (local.set $part (call $car (call $cdr (local.get $form))))
      (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'quasiquote)))
        (then
          (return (call $eval-backquote
            (call $apply ,(clos-library-reference '%expand-backquote)
              (call $cons (local.get $part) (ref.null eq)))
            (local.get $env) (local.get $depth))))
        (else
          (if (i32.eq (local.get $depth) (i32.const 1))
            (then
              (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote)))
                (then (return (call $eval (local.get $part) (local.get $env)))))
              ,(wat-fail :malformed-form)))
          (local.set $depth (i32.sub (local.get $depth) (i32.const 1)))))
      (local.set $part (call $eval-backquote (local.get $part) (local.get $env) (local.get $depth)))
      (call $clear-values)
      (return (call $cons (call $car (local.get $form)) (call $cons (local.get $part) (ref.null eq))))))
  ;; Keep the pending spine on the GC heap, so long templates use bounded
  ;; call-stack space. Reuse ordinary pending cells as the resulting list.
  #@(block $evaluated (loop $evaluate
    (br_if $evaluated (i32.ne (call $tag (local.get $form)) (i32.const 7)))
    (local.set $id (call $id (call $car (local.get $form))))
    (if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'quasiquote)))
      (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote)))
        (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-splicing)))
                (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-nsplicing))))))
      (then (local.set $form (call $eval-backquote (local.get $form) (local.get $env) (local.get $depth)))
        (br $evaluated)))
    (local.set $part (call $car (local.get $form)))
    (local.set $id (call $id (if (result (ref null eq)) (i32.eq (call $tag (local.get $part)) (i32.const 7))
      (then (call $car (local.get $part))) (else (ref.null eq)))))
    (local.set $splice (i32.and (i32.eq (local.get $depth) (i32.const 1))
      (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-splicing)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unquote-nsplicing))))))
    (if (local.get $splice)
      (then
        (call $arity (call $cdr (local.get $part)) (i32.const 1) (i32.const 1))
        (local.set $left (call $eval (call $car (call $cdr (local.get $part))) (local.get $env))))
      (else (local.set $left (call $eval-backquote (local.get $part) (local.get $env) (local.get $depth)))))
    (local.set $pending (call $cons (local.get $left) (local.get $pending)))
    (if (local.get $splice) (then (local.set $splices (call $cons (local.get $pending) (local.get $splices)))))
    (local.set $form (call $cdr (local.get $form))) (br $evaluate)))
  #@(local.set $right (local.get $form))
  #@(block $built (loop $build (br_if $built (ref.is_null (local.get $pending)))
    (local.set $next (call $cdr (local.get $pending)))
    (if (ref.eq (local.get $pending) (call $car (local.get $splices)))
      (then (local.set $splices (call $cdr (local.get $splices)))
        ;; Copy after evaluating all unquotes, just as APPEND does after its
        ;; arguments have been evaluated. Comma-dot also permits this copying.
        (local.set $left (call $copy-spine (call $car (local.get $pending)) (i32.const 0)))
        (if (i32.eqz (ref.is_null (local.get $left)))
          (then
            (local.set $tail (local.get $left))
            (block $last (loop $advance
              (local.set $part (call $cdr (local.get $tail)))
              (br_if $last (ref.is_null (local.get $part)))
              (local.set $tail (local.get $part)) (br $advance)))
            (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (local.get $right))
            (local.set $right (local.get $left)))))
      (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $pending)) (local.get $right))
        (local.set $right (local.get $pending))))
    (local.set $pending (local.get $next)) (br $build)))
  #@(call $clear-values)
  #@(local.get $right))

(define-runtime-function $evaluate-form (($form :nullable-object)) (:nullable-object)
  #@(return_call $evaluate-source-form (local.get $form) (ref.null eq)))

(define-runtime-function $evaluate-source-form
    (($form :nullable-object) ($definitions :nullable-object)) (:nullable-object)
  ;; The public policy dispatcher preserves ordered top-level effects even
  ;; when native compilation is disabled. Lexical/internal evaluation shares
  ;; the same checked HIR frontend through EVALUATE-IN-ENVIRONMENT.
  #@(if (global.get $debug-ready)
    (then
      (if (i32.eq (call $tag (local.get $form)) (i32.const 7))
        (then
          (if (i32.eqz (ref.is_null (call $function-binding ,(clos-library-reference '%compiler-evaluate))))
            (then (return (call $apply ,(clos-library-reference '%compiler-evaluate)
              (call $cons (local.get $form)
                (if (result (ref null eq)) (ref.is_null (local.get $definitions))
                  (then (ref.null eq))
                  (else (call $cons (local.get $definitions) (ref.null eq)))))))))))))
  #@(return_call $evaluate-in-environment (local.get $form) (ref.null eq)))

(define-runtime-function $eval0
    (($form :nullable-object) ($env :nullable-object))
    (:nullable-object)
  (:locals ($scope-snapshot (ref $objects))
           ($thrown i32)
           ($id i32)
           ($header (ref $obj))
           ($operator :nullable-object)
           ($result :nullable-object))
  (interpreter-checkpoint-wat)
  #@(call $clear-values)
  ;; Atomic reads introduce no dynamic state. Keep the save/unwind boundary
  ;; around compound evaluation, where forms can establish bindings/handlers.
  #@(if (i32.eqz (ref.test (ref $cons) (local.get $form)))
    (then
      ;; Kind 6 is an ordinary header on every OBJ subtype. Reuse its ID
      ;; through lexical lookup. Other atoms still need TAG's shape checks.
      (drop (block $constant (result (ref null eq))
        (local.set $header (br_on_cast_fail $constant (ref null eq) (ref $obj) (local.get $form)))
        (br_if $constant (local.get $header) (i32.ne ,(wat-header-kind '(local.get $header)) (i32.const 6)))
        (local.set $id (struct.get $obj $n (local.get $header)))
        (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
          (then (return (call $active-package))))
        (if (i32.or (i32.eq (local.get $id) (i32.const 1))
                    (ref.eq (struct.get $obj $b (local.get $header)) (global.get $keyword-package)))
          (then (return (local.get $form))))
        (return_call $lookup (local.get $env) (local.get $form) (local.get $id))))
      (drop (call $tag (local.get $form)))
      (return (local.get $form))))
  #@(local.set $operator (struct.get $cons $car (ref.cast (ref $cons) (local.get $form))))
  ;; Only a symbol header can request dynamic scope. ID still validates
  ;; every other operator and distinguishes NIL from a lambda form.
  #@(local.set $header (block $symbol (result (ref $obj))
    (drop (block $other (result (ref null eq))
      (local.set $header (br_on_cast_fail $other (ref null eq) (ref $obj) (local.get $operator)))
      (br_if $symbol (local.get $header) (i32.eq ,(wat-header-kind '(local.get $header)) (i32.const 6)))))
    (return_call $eval1 (local.get $form) (local.get $env) (call $id (local.get $operator)))))
  #@(local.set $id (struct.get $obj $n (local.get $header)))
  ;; These operators establish no dynamic scope of their own. Their evaluated
  ;; subforms own any bindings and transfers, so another unwind frame here
  ;; only consumes stack during nested conditionals and function bodies.
  #@(if (f64.eq (struct.get $obj $f (local.get $header)) (f64.const 0))
    (then (return_call $eval1 (local.get $form) (local.get $env) (local.get $id))))
  (wat-symbol-branch '(local.get $id) '(if progn quote function)
    (wat-fragment #@(return_call $eval1 (local.get $form) (local.get $env) (local.get $id))))
  (wat-dynamic-call #@(call $eval1 (local.get $form) (local.get $env) (local.get $id))))

;; A macro result can reach the source evaluator without going through
;; the compiler input checker. The operands here describe syntax, not an
;; evaluated argument list. Keep the original error code on rejection.
(defun wat-form-arity (rule min &optional (max min))
  (wat-fail-when #@(i32.gt_u
    (i32.sub (local.tee $index (call $length (local.get $args))) (i32.const ,min))
    (i32.const ,(- max min))) :wrong-arity rule #@(call $int (local.get $index))))

(define-runtime-function $eval1
    (($form :nullable-object) ($env :nullable-object) ($id i32))
    (:nullable-object)
  (:locals ($values-count i32) ($ieee i32)
           ($secondary :nullable-object) ($tertiary :nullable-object)
           ($call-env :nullable-object) ($link (ref $cons)) ($variable (ref $obj))
           ($index i32)
           ($args :nullable-object)
           ($name :nullable-object)
           ($value :nullable-object)
           ($bindings :nullable-object)
           ($binding :nullable-object)
           ($new-env :nullable-object)
           ($params :nullable-object))
  ;; EVAL0 supplies the operator ID after its checkpoint; no callback or
  ;; checkpoint occurs between that query and this entry.
  #@(local.set $name (struct.get $cons $car (ref.cast (ref $cons) (local.get $form))))
  #@(local.set $args (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $form))))
  #@(if (i32.ne (call $form-flags (local.get $form)) (i32.const 0))
    (then (return_call $eval-compiled (local.get $form) (local.get $env))))
  ;; Standard special operators cannot be rebound as functions or macros.
  ;; Dispatch common forms before unrelated lexical/macro lookup; each keeps
  ;; its checked arity, operand order, checkpoints and final-value tail call.
  (wat-symbol-case #@(local.get $id)
    (quote
      (wat-form-arity :quote-form 1)
      #@(return (call $car (local.get $args))))
    (if
      (wat-form-arity :if-form 2 3)
      #@(local.set $value (call $eval-cell (local.get $args) (local.get $env)))
      #@(local.set $args (call $cdr (local.get $args)))
      #@(if (ref.is_null (local.get $value)) (then (local.set $args (call $cdr (local.get $args)))))
      #@(return_call $eval-cell (local.get $args) (local.get $env)))
    (function
      (wat-form-arity :function-form 1)
      #@(local.set $name (call $car (local.get $args)))
      #@(if (call $symbolp (local.get $name))
        (then (local.set $value (call $lexical-function (local.get $name) (local.get $env)))
          (if (i32.eq (call $tag (local.get $value)) (i32.const 30))
            (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $value))))))
          (return (call $fdefinition (local.get $name)))))
      #@(if (i32.eq (call $operator (local.get $name)) (i32.const ,(runtime-symbol-id 'setf)))
          (then (local.set $value (call $lexical-function (local.get $name) (local.get $env)))
            (if (i32.eq (call $tag (local.get $value)) (i32.const 32))
              (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $value))))))
            (return (call $fdefinition (local.get $name)))))
      (wat-fail-when #@(i32.ne (call $operator (local.get $name)) (i32.const ,(runtime-symbol-id 'lambda)))
                     :malformed-form :function-name #@(local.get $name))
      #@(local.set $args (call $cdr (local.get $name)))
      #@(return (call $closure (call $car (local.get $args))
                          (call $cdr (local.get $args)) (local.get $env)))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'progn)))
      (then
        (block $done (loop $next (br_if $done (ref.is_null (local.get $args)))
          (if (ref.is_null (call $cdr (local.get $args)))
            (then (return_call $eval (call $car (local.get $args)) (local.get $env))))
          (local.set $value (call $eval-cell (local.get $args) (local.get $env)))
          (local.set $args (call $cdr (local.get $args))) (br $next))) (return (local.get $value))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'quasiquote)))
    (then ,(wat-arity 1)
      (return (call $eval-backquote (call $car (local.get $args)) (local.get $env) (i32.const 1)))))
  (wat-symbol-branch '(local.get $id) *development-operators*
    (wat-fragment #@(return (call $development-eval (local.get $id) (local.get $args) (local.get $env)))))
  #@(local.set $call-env (local.get $env))
  #@(if (i32.ne (local.get $id) (i32.const -1))
    (then
      ;; Resolve the lexical function namespace once for both macro expansion
      ;; and application. The same binding must shadow a global macro in both.
      ;; The supplied ID already proves a symbol (including NIL), so reuse it
      ;; instead of classifying the operator and querying its ID again.
      ;; Variable bindings can supply neither a lexical operator nor an
      ;; OPTIMIZE declaration. Skip a checked prefix for both lookups.
      ;; Any remaining suffix, including a cycle, still goes through the
      ;; ordinary checked walk. Only callback-free paths reuse the suffix.
      (block $resolved
        (local.set $index (i32.const 64))
        (drop (block $other (result (ref null eq))
          (loop $skip
            (br_if $resolved (ref.is_null (local.get $call-env)))
            (local.set $link (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $call-env)))
            (local.set $variable (br_on_cast_fail $other (ref null eq) (ref $obj)
              (struct.get $cons $car (local.get $link))))
            (if (i32.ne ,(wat-header-kind '(local.get $variable)) (i32.const 9))
              (then (br $other (local.get $variable))))
            (local.set $call-env (struct.get $cons $cdr (local.get $link)))
            (br_if $skip (local.tee $index (i32.sub (local.get $index) (i32.const 1)))))
          (ref.null eq)))
        (local.set $binding (call $lexical-function-id (local.get $id) (local.get $call-env) (i32.const 0))))
      (local.set $value (if (result (ref null eq)) (ref.is_null (local.get $binding))
        (then (call $symbol-index-get (global.get $macro-bindings) (local.get $id)))
        (else (if (result (ref null eq)) (i32.eq (call $tag (local.get $binding)) (i32.const 31))
          (then (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))) (else (ref.null eq))))))
      (if (ref.test (ref $direct-function) (local.get $value))
        (then (if (i32.and
            (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $value))) (i32.const 7))
            (ref.eq (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $value))) (local.get $name)))
          (then (local.set $value (ref.null eq))))))
      (if (if (result i32) (ref.is_null (local.get $value)) (then (i32.const 0))
            (else (i32.and
              (i32.ne (call $value-n (local.get $value))
                (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%loop-expander))))
              (i32.and (i32.or
                (i32.ne (call $value-n (local.get $value))
                  (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%logical-expander))))
                (i32.gt_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'and))) (i32.const 1)))
                (i32.or (i32.ne (call $value-n (local.get $value))
                  (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%values-expander))))
                  (i32.and (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'multiple-value-list)))
                    (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'nth-value)))))))))
        (then (local.set $value (call $macroexpand-1 (local.get $form) (local.get $env)))
          (return_call $diagnostic-run (global.get $diagnostic-expansion)
            (local.get $value) (local.get $env) (i32.const 1))))))
  ;; Public condition macros expand to one internal special form. This keeps
  ;; their lexical environment and the native unwind/restart implementation.
  #@(if (if (result i32) (array.len (global.get $clos-library-symbols))
      (then (ref.eq (local.get $name) ,(clos-library-reference '%%condition-form))) (else (i32.const 0)))
    (then
      (local.set $id (call $id (call $car (local.get $args))))
      ,(wat-fail-when #@(i32.eqz (call $condition-operator-p (local.get $id))) :malformed-form)
      (return (call $condition-eval (local.get $id) (call $cdr (local.get $args)) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%list-test))
    (then (return (call $eval-list-test (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%case-form))
    (then (return (call $eval-case (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%parallel-place-form))
    (then (return (call $eval-parallel-places (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%list-accumulate))
    (then (return (call $eval-list-accumulate (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%numeric-collect))
    (then (return (call $eval-numeric-collect (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%arithmetic-step))
    (then (return (call $eval-arithmetic-step (local.get $args) (local.get $env)))))
  #@(if (ref.eq (local.get $name) ,(loop-library-reference '%%while))
      (then
        (block $done (loop $next
          (br_if $done (ref.is_null (call $eval-cell (local.get $args) (local.get $env))))
          (drop (call $body (call $cdr (local.get $args)) (local.get $env) (local.get $env)))
          (br $next)))
        (call $clear-values) (return (ref.null eq))))
  #@(if (if (result i32) (array.len (global.get $clos-library-symbols))
    (then (ref.eq (local.get $name) ,(clos-library-reference '%%symbol-iterate))) (else (i32.const 0)))
    (then
      (local.set $params (call $eval (call $car (call $cdr (local.get $args))) (local.get $env)))
      (local.set $name (call $car (local.get $args)))
      (local.set $args (call $cdr (call $cdr (local.get $args))))
      (block $done (loop $next (br_if $done (ref.is_null (local.get $params)))
        (call $assign (local.get $env) (local.get $name) (call $car (local.get $params)))
        (drop (call $body (local.get $args) (local.get $env) (local.get $env)))
        (local.set $params (call $cdr (local.get $params))) (br $next)))
      (call $clear-values) (return (ref.null eq))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'loop)))
      (then (return (call $eval-loop (local.get $args) (local.get $env)))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'loop-finish)))
      (then ,(wat-arity 0)
        (return (call $condition-eval (i32.const ,(runtime-symbol-id 'return-from))
          (call $cons ,(loop-library-reference '%finish) (ref.null eq)) (local.get $env)))))
  (wat-symbol-branch '(local.get $id) *clos-operators*
     (wat-fragment #@(return (call $eval (call $apply ,(clos-library-reference '%expand-object-form)
       (call $cons (local.get $name) (call $cons (local.get $args) (ref.null eq)))) (local.get $env)))))
  #@(if (call $condition-operator-p (local.get $id))
      (then (return (call $condition-eval (local.get $id) (local.get $args) (local.get $env)))))
  (wat-symbol-case #@(local.get $id)
    (lambda
      (wat-arity 1 2147483647)
      #@(return (call $closure (call $car (local.get $args)) (call $cdr (local.get $args)) (local.get $env))))
    (defpackage
      (wat-arity 1 2147483647)
      #@(return (call $defpackage (call $car (local.get $args)) (call $cdr (local.get $args)))))
    (in-package
      (wat-arity 1)
      #@(call $set-current-package (call $require-package (call $car (local.get $args))))
      #@(return (call $active-package)))
    (multiple-value-call
      (wat-arity 1 2147483647)
      #@(local.set $name (call $eval-cell (local.get $args) (local.get $env)))
      #@(local.set $bindings (ref.null eq))
      #@(local.set $binding (ref.null eq))
      #@(local.set $args (call $cdr (local.get $args)))
      (wat-list-loop ($args)
        #@(local.set $params (call $value-list (call $eval-cell (local.get $args) (local.get $env))))
        #@(if (i32.eqz (ref.is_null (local.get $params)))
          (then
            (if (ref.is_null (local.get $binding)) (then (local.set $bindings (local.get $params)))
              (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $binding)) (local.get $params))))
            ;; Value spines are private snapshots; join them without recopying.
            (local.set $binding (local.get $params))
            (block $last (loop $next
              (br_if $last (ref.is_null (call $cdr (local.get $binding))))
              (local.set $binding (call $cdr (local.get $binding))) (br $next))))))
      #@(return (call $apply-mode (local.get $name) (local.get $bindings) (call $source-ieee-mode (local.get $env)))))
    (multiple-value-prog1
      (wat-arity 1 2147483647)
      #@(local.set $value (call $eval-cell (local.get $args) (local.get $env)))
      #@(call $capture-values)
      #@(local.set $values-count) #@(local.set $params)
      #@(local.set $tertiary) #@(local.set $secondary)
      #@(local.set $args (call $cdr (local.get $args)))
      (wat-list-loop ($args) #@(drop (call $eval-cell (local.get $args) (local.get $env))))
      #@(call $restore-values (local.get $secondary) (local.get $tertiary)
        (local.get $params) (local.get $values-count))
      #@(return (local.get $value)))
    (multiple-value-list
      (wat-arity 1)
      #@(local.set $value (call $eval-cell (local.get $args) (local.get $env)))
      #@(local.set $value (call $value-list (local.get $value)))
      #@(call $clear-values)
      #@(return (local.get $value)))
    (multiple-value-bind
      (wat-arity 2 2147483647)
      #@(local.set $bindings (call $car (local.get $args)))
      #@(call $validate-params (local.get $bindings))
      #@(local.set $value (call $eval (call $car (call $cdr (local.get $args))) (local.get $env)))
      #@(call $capture-value-cursor)
      #@(local.set $values-count) #@(local.set $params)
      #@(local.set $tertiary) #@(local.set $secondary)
      #@(local.set $index (i32.const 0))
      #@(local.set $new-env (local.get $env))
      #@(block $done (loop $next (br_if $done (ref.is_null (local.get $bindings)))
        (call $project-captured-value (local.get $index) (local.get $values-count)
          (local.get $value) (local.get $secondary) (local.get $tertiary) (local.get $params))
        (local.set $params) (local.set $binding)
        (local.set $new-env (call $bind (local.get $new-env) (call $car (local.get $bindings)) (local.get $binding)))
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (local.set $bindings (call $cdr (local.get $bindings))) (br $next)))
      #@(call $activate-bindings (local.get $new-env) (local.get $env))
      #@(return (call $body (call $cdr (call $cdr (local.get $args))) (local.get $new-env) (local.get $env))))
    (nth-value
      (wat-arity 2)
      #@(local.set $value (call $eval-cell (local.get $args) (local.get $env)))
      #@(local.set $id (call $natural-count (local.get $value)))
      #@(local.set $value (call $eval (call $car (call $cdr (local.get $args))) (local.get $env)))
      #@(call $capture-value-cursor)
      #@(local.set $values-count) #@(local.set $params)
      #@(local.set $tertiary) #@(local.set $secondary)
      #@(if (i32.and (i32.lt_u (local.get $id) (local.get $values-count))
                     (i32.eqz (ref.test (ref $secondary-values) (local.get $params))))
        (then (local.set $index (i32.const 3))
          (block $done (loop $skip (br_if $done (i32.ge_u (local.get $index) (local.get $id)))
            (local.set $params (call $cdr (local.get $params)))
            (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $skip)))))
      #@(call $project-captured-value (local.get $id) (local.get $values-count)
        (local.get $value) (local.get $secondary) (local.get $tertiary) (local.get $params))
      #@(drop) #@(local.set $value)
      #@(call $clear-values)
      #@(return (local.get $value))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'let)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'let*))))
      (then
        ,(wat-arity 1 2147483647)
        (local.set $bindings (call $car (local.get $args))) (local.set $new-env (local.get $env))
        (block $done (loop $next (br_if $done (ref.is_null (local.get $bindings)))
          (local.set $binding (call $car (local.get $bindings)))
          (if (i32.eq (call $tag (local.get $binding)) (i32.const 6))
              (then (local.set $name (local.get $binding)) (local.set $value (ref.null eq)))
              (else (call $arity (local.get $binding) (i32.const 1) (i32.const 2))
                    (local.set $name (call $car (local.get $binding)))
                    (local.set $value (call $eval (call $car (call $cdr (local.get $binding)))
                      (if (result (ref null eq)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'let*)))
                          (then (local.get $new-env)) (else (local.get $env)))))))
          (local.set $new-env (call $bind (local.get $new-env) (local.get $name) (local.get $value)))
          (if (call $declared-special-p (local.get $name) (call $cdr (local.get $args)))
              (then (struct.set $obj $c (ref.cast (ref $obj) (call $car (local.get $new-env))) (call $symbol (i32.const 1)))))
          (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'let*)))
              (then (call $activate-bindings (local.get $new-env) (call $cdr (local.get $new-env)))))
          (local.set $bindings (call $cdr (local.get $bindings))) (br $next)))
        (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'let)))
            (then (call $activate-bindings (local.get $new-env) (local.get $env))))
        (return (call $body (call $cdr (local.get $args)) (local.get $new-env) (local.get $env)))))
  #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'and)))
              (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'or))))
      (then (local.set $value (call $bool (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'and)))))
            (block $done (loop $next (br_if $done (ref.is_null (local.get $args)))
              (local.set $value (call $eval-cell (local.get $args) (local.get $env)))
              (local.set $args (call $cdr (local.get $args)))
              (br_if $done (ref.is_null (local.get $args)))
              (if (i32.eq (ref.is_null (local.get $value))
                          (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'and))))
                  (then (call $clear-values) (br $done)))
              (br $next))) (return (local.get $value))))
  (wat-symbol-case #@(local.get $id)
    ((defvar defparameter)
      (wat-arity 1 3)
      #@(local.set $name (call $car (local.get $args)))
      #@(call $check-variable (local.get $name))
      #@(drop (call $check-definition (local.get $name)))
      #@(local.set $args (call $cdr (local.get $args)))
      #@(if (i32.eqz (ref.is_null (call $cdr (local.get $args))))
        (then (local.set $value (call $car (call $cdr (local.get $args))))
          (call $check-type (local.get $value) (call $symbol (i32.const ,(runtime-symbol-id 'string))))
          (drop (call $put-property (local.get $name) ,(clos-library-reference '%variable-documentation) (local.get $value)))))
      #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'defparameter)))
          (then (call $arity (local.get $args) (i32.const 1) (i32.const 2))))
      #@(call $proclaim-special (local.get $name))
      #@(if (i32.and (i32.eqz (ref.is_null (local.get $args)))
                    (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'defparameter)))
                            (i32.eqz (call $boundp (local.get $name)))))
          (then (drop (call $set-symbol-value (local.get $name) (call $eval-cell (local.get $args) (local.get $env))))))
      #@(call $clear-values)
      #@(return (local.get $name)))
    (setf
      #@(call $clear-values)
      #@(block $done (loop $next (br_if $done (ref.is_null (local.get $args)))
        (local.set $params (local.get $args))
        (local.set $name (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
        ,(wat-fail-when #@(ref.is_null (local.get $args)) :wrong-arity :setf-pair #@(local.get $name))
        (local.set $value (call $diagnostic-place (local.get $params) (local.get $name) (call $car (local.get $args)) (local.get $env)))
        (local.set $args (call $cdr (local.get $args))) (br $next)))
      #@(return (local.get $value)))
    (setq
      #@(block $done (loop $next
              (br_if $done (ref.is_null (local.get $args)))
              (local.set $params (local.get $args))
              (local.set $name (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
              ,(wat-fail-when #@(ref.is_null (local.get $args)) :wrong-arity :setq-pair #@(local.get $name))
              (if (ref.is_null (call $symbol-macro-binding (local.get $name) (local.get $env)))
                (then (local.set $value (call $eval-cell (local.get $args) (local.get $env)))
                  (call $assign (local.get $env) (local.get $name) (local.get $value)))
                (else (local.set $value (call $diagnostic-place (local.get $params) (local.get $name) (call $car (local.get $args)) (local.get $env)))))
              (local.set $args (call $cdr (local.get $args))) (br $next)))
      #@(call $clear-values)
      #@(return (local.get $value)))
    (defun
      (wat-arity 2 2147483647)
      #@(local.set $name (call $car (local.get $args)))
      #@(local.set $args (call $cdr (local.get $args)))
      #@(local.set $params (call $car (local.get $args)))
      #@(local.set $args (call $cdr (local.get $args)))
      #@(call $function-body-documentation (local.get $args))
      #@(local.set $binding) #@(local.set $args)
      #@(local.set $value (call $closure (local.get $params)
        (call $function-block-body (local.get $name) (local.get $args)) (local.get $env)))
      #@(if (i32.eqz (ref.is_null (local.get $binding)))
        (then (drop (call $function-documentation (local.get $value) (local.get $binding) (i32.const 1)))))
      #@(drop (call $set-fdefinition (local.get $name) (local.get $value)))
      #@(return (local.get $name)))
    (the
      (wat-form-arity :the-form 2)
      #@(local.set $value (call $eval (call $car (call $cdr (local.get $args))) (local.get $env)))
      #@(call $check-value-types (local.get $value) (call $car (local.get $args)))
      #@(return (local.get $value)))
    (load-time-value
      (wat-arity 1 2)
      ;; EVAL evaluates this form in the null lexical environment and returns
      ;; only its primary value. Dynamic bindings remain in effect.
      #@(local.set $value (call $evaluate-in-environment (call $car (local.get $args)) (ref.null eq)))
      #@(call $clear-values)
      #@(return (local.get $value)))
    (locally
      #@(return (call $body (local.get $args) (local.get $env) (local.get $env)))))
  #@(if (i32.eq (call $tag (local.get $name)) (i32.const 7))
      (then ,(wat-fail-when #@(i32.ne (call $id (call $car (local.get $name))) (i32.const ,(runtime-symbol-id 'lambda)))
                           :malformed-form :operator-name #@(local.get $name))
            (local.set $params (call $cdr (local.get $name)))
            (local.set $name (call $closure (call $car (local.get $params))
                                         (call $cdr (local.get $params)) (local.get $env)))))
  #@(if (call $symbolp (local.get $name))
    (then (if (i32.eq (call $tag (local.get $binding)) (i32.const 30))
      (then (local.set $name (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))))))))
  #@(local.set $ieee (call $source-ieee-mode (local.get $call-env)))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'values)))
    (then
      (local.set $values-count (call $small-value-count (local.get $args)))
      (if (i32.le_u (local.get $values-count) (i32.const 3))
        (then
          (call $eval-small-values (local.get $args) (local.get $env) (local.get $values-count))
          (local.set $values-count) (local.set $tertiary) (local.set $secondary) (local.set $value)
          ;; A lexical binding was selected above. Global function lookup
          ;; retains its ordinary position after operand evaluation.
          (if (call $symbolp (local.get $name))
            (then (local.set $name (call $fdefinition (local.get $name)))))
          (if (if (result i32) (i32.eq (call $tag (local.get $name)) (i32.const 8))
                (then (i32.eq (call $value-n (local.get $name)) (i32.const ,(1+ (runtime-symbol-id 'values)))))
                (else (i32.const 0)))
            (then (return (call $small-values (local.get $value) (local.get $secondary)
              (local.get $tertiary) (local.get $values-count)))))
          (local.set $args (ref.null eq))
          (if (i32.gt_u (local.get $values-count) (i32.const 2))
            (then (local.set $args (call $cons (local.get $tertiary) (local.get $args)))))
          (if (i32.gt_u (local.get $values-count) (i32.const 1))
            (then (local.set $args (call $cons (local.get $secondary) (local.get $args)))))
          (if (local.get $values-count)
            (then (local.set $args (call $cons (local.get $value) (local.get $args)))))
          (return_call $eval-apply (local.get $name) (local.get $args) (local.get $ieee))))
      (call $eval-overflow-values (local.get $args) (local.get $env))
      (local.set $values-count) (local.set $args))
    (else
      (call $eval-call-arguments (local.get $args) (local.get $env))
      (local.set $values-count) (local.set $args) (local.set $secondary) (local.set $value)
      (if (i32.eqz (call $ieee-dispatch-p (local.get $name) (local.get $ieee)))
        (then
          (call $eval-apply-fixed (local.get $name) (local.get $value) (local.get $secondary)
            (local.get $args) (local.get $values-count))
          (local.set $index) (local.set $tertiary)
          (if (local.get $index) (then (return (local.get $tertiary))))))
      (if (i32.gt_u (local.get $values-count) (i32.const 1))
        (then (local.set $args (call $cons (local.get $secondary) (local.get $args)))))
      (if (local.get $values-count)
        (then (local.set $args (call $cons (local.get $value) (local.get $args)))))
      (return_call $apply-mode (local.get $name) (local.get $args) (local.get $ieee))))
  ;; A direct VALUES call owns this freshly evaluated argument spine. Other
  ;; public calls snapshot their values because APPLY may share a user's list.
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'values)))
    (then
      (if (call $symbolp (local.get $name)) (then (local.set $name (call $fdefinition (local.get $name)))))
      (if (if (result i32) (i32.eq (call $tag (local.get $name)) (i32.const 8))
              (then (i32.eq (call $value-n (local.get $name)) (i32.const ,(1+ (runtime-symbol-id 'values)))))
              (else (i32.const 0)))
        (then (return (call $return-values-count (local.get $args) (local.get $values-count)))))))
  #@(return_call $eval-apply (local.get $name) (local.get $args) (local.get $ieee)))

(define-runtime-function $eval-setf
    (($place :nullable-object) ($form :nullable-object) ($env :nullable-object))
    (:nullable-object)
  (:locals ($args :nullable-object) ($value :nullable-object) ($setter :nullable-object)
           ($binding :nullable-object) ($id i32))
  #@(if (call $symbolp (local.get $place))
      (then (if (i32.eqz (ref.is_null (call $symbol-macro-binding (local.get $place) (local.get $env))))
              (then (return (call $diagnostic-place (ref.null eq) (call $macroexpand-1 (local.get $place) (local.get $env))
                (local.get $form) (local.get $env)))))
            (local.set $value (call $eval (local.get $form) (local.get $env)))
            (call $assign (local.get $env) (local.get $place) (local.get $value))
            (call $clear-values)
            (return (local.get $value))))
  #@(if (i32.and (i32.eq (call $operator (local.get $place)) (i32.const ,(runtime-symbol-id 'getf)))
      (call $native-place-p (local.get $place) (local.get $env)))
    (then
      (local.set $setter (call $capture-place (local.get $place) (local.get $env)))
      (local.set $value (call $eval (local.get $form) (local.get $env)))
      (call $write-captured-place (local.get $setter) (local.get $value) (local.get $env))
      (call $clear-values) (return (local.get $value))))
  #@(if ,(reduce (lambda (a b) `(i32.or ,a ,b))
    (loop for name in '(ldb mask-field values getf the apply) collect
      `(i32.eq (call $operator (local.get $place)) (i32.const ,(runtime-symbol-id name)))))
    (then (return (call $eval (call $apply ,(clos-library-reference '%expand-setf)
      (call $cons (local.get $place) (call $cons (local.get $form) (call $cons (local.get $env) (ref.null eq)))))
      (local.get $env)))))
  #@(if (i32.or
      (i32.eqz (ref.is_null (call $setf-expander-access (call $car (local.get $place))
        (ref.null eq) (local.get $env) (i32.const 0))))
      (i32.eqz (ref.is_null (call $macro-function (call $car (local.get $place)) (local.get $env)))))
    (then (return (call $eval (call $apply ,(clos-library-reference '%expand-setf)
      (call $cons (local.get $place) (call $cons (local.get $form) (call $cons (local.get $env) (ref.null eq)))))
      (local.get $env)))))
  ;; Setter names are already symbols here. Look up their IDs directly rather
  ;; than allocating a fresh (SETF name) list on each assignment.
  #@(local.set $id (call $id (call $car (local.get $place))))
  #@(local.set $binding (call $lexical-function-id (local.get $id) (local.get $env) (i32.const 1)))
  #@(if (ref.is_null (local.get $binding))
    (then
      (local.set $setter (call $symbol-index-get (global.get $setf-bindings) (local.get $id)))
      (if (ref.is_null (local.get $setter))
        (then (local.set $setter (call $fdefinition
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'setf)))
            (call $cons (call $car (local.get $place)) (ref.null eq))))))))
    (else (local.set $setter (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))))))
  #@(local.set $args (call $eval-list (call $cdr (local.get $place)) (local.get $env)))
  #@(local.set $value (call $eval (local.get $form) (local.get $env)))
  #@(call $apply (local.get $setter) (call $cons (local.get $value) (local.get $args))))

(define-runtime-section source-eval-runtime-wat ()
  ;; Only the temporary seed-producing image executes source trees. The
  ;; shipped runtime evaluates checked HIR through EVALUATE-IN-ENVIRONMENT.
  ($eval-backquote)
  ($eval-setf)
  ($body)
  ($eval-list)
  ($eval-small-values)
  ($small-value-count) ($eval-overflow-values)
  ($validate-params)
  ($declared-special-p)
  ($eval0)
  ($eval1) ($eval-call-arguments) ($source-ieee-mode) ($source-default-environment))

(define-runtime-section eval-runtime-wat ()
  ($evaluate-form) ($evaluate-source-form)
  ($operator)
  ($ieee-dispatch-p) ($eval-apply) ($eval-apply-fixed)
  (if *source-bootstrap-p* (source-eval-runtime-wat) ""))
