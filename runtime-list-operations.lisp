;;;; Checked list and sequence operations, argument binding and traversal.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun wat-invalid-spine (datum)
  `(call $type-fail ,datum (call $symbol-value ,(clos-library-reference '%proper-list-type))
     (i32.const ,(runtime-error-code :expected-designator))))

(define-runtime-function $check-apply-list (($args :nullable-object)) ()
  (:locals ($cursor :nullable-object) ($cell (ref $cons)) ($remaining i32) ($header (ref $obj)))
  ;; Check a bounded prefix without counting or testing for cycles. A cycle
  ;; remains reachable from the suffix, even if it includes prefix cells.
  ;; Neither walk polls. Report the original argument on every failure.
  #@(local.set $cursor (local.get $args))
  #@(local.set $remaining (i32.const 64))
  #@(block $invalid
    (block $end (result (ref null eq))
      (loop $next
        (local.set $cell (br_on_cast_fail $end (ref null eq) (ref $cons) (local.get $cursor)))
        (drop ,(wat-scan-value '(struct.get $cons $car (local.get $cell))))
        (local.set $cursor (struct.get $cons $cdr (local.get $cell)))
        (br_if $next (local.tee $remaining (i32.sub (local.get $remaining) (i32.const 1)))))
      (local.get $cursor))
    (if (ref.is_null) (then (return)))
    (if (i64.ge_s (call $checked-list-length (local.get $cursor) (i32.const 1)) (i64.const 0))
      (then (return))))
  (wat-string (wat-invalid-spine '(local.get $args))))

;; Keep the first matching value cons, even when its CAR is NIL. A final
;; unpaired indicator has no value cons. Validate past any hit without
;; polling or invoking user code, just like mode 1 of $checked-list-length.
(define-runtime-function $checked-property-cell
    (($root :nullable-object) ($key :nullable-object)) (:nullable-object)
  (:locals ($cursor :nullable-object) ($remaining i32) ($link (ref $cons))
           ($indicator :nullable-object) ($found :nullable-object))
  #@(local.set $cursor (local.get $root))
  #@(local.set $remaining (i32.const 32))
  #@(block $invalid
    (block $end (result (ref null eq))
      (loop $next
        (local.set $link (br_on_cast_fail $end (ref null eq) (ref $cons) (local.get $cursor)))
        (local.set $indicator (struct.get $cons $car (local.get $link)))
        (br_if $invalid (i32.eqz (call $lisp-value-p (local.get $indicator))))
        (local.set $link (br_on_cast_fail $end (ref null eq) (ref $cons)
          (struct.get $cons $cdr (local.get $link))))
        (br_if $invalid (i32.eqz (call $lisp-value-p (struct.get $cons $car (local.get $link)))))
        (if (i32.and (ref.eq (local.get $indicator) (local.get $key)) (ref.is_null (local.get $found)))
          (then (local.set $found (local.get $link))))
        (local.set $cursor (struct.get $cons $cdr (local.get $link)))
        (br_if $next (local.tee $remaining (i32.sub (local.get $remaining) (i32.const 1)))))
      (local.get $cursor))
    (if (ref.is_null) (then (return (local.get $found))))
    ;; At the pair limit any cycle remains reachable from the suffix.
    ;; A non-NIL cast failure also leaves a malformed spine at CURSOR.
    (br_if $invalid (i64.lt_s
      (call $checked-list-length (local.get $cursor) (i32.const 1)) (i64.const 0)))
    (if (ref.is_null (local.get $found))
      (then (return_call $property-cell (local.get $cursor) (local.get $key))))
    (return (local.get $found)))
  (wat-string (wat-invalid-spine '(local.get $root)))
  #@(unreachable))

(define-runtime-function $checked-spine-count (($args :nullable-object) ($mode i32)) (i64)
  (:locals ($count i64))
  #@(local.set $count (call $checked-list-length (local.get $args) (local.get $mode)))
  #@(if (i64.lt_s (local.get $count) (i64.const 0))
    (then ,(wat-invalid-spine '(local.get $args))))
  #@(local.get $count))

(define-runtime-function $checked-apply-count (($args :nullable-object)) (i32)
  (:locals ($count i64))
  #@(local.set $count (call $checked-spine-count (local.get $args) (i32.const 1)))
  ;; Arity and array bounds admit at most INT32_MAX.
  ;; Preserve an out-of-range count across narrowing.
  #@(if (result i32) (i64.gt_u (local.get $count) (i64.const 2147483647))
    (then (i32.const -1)) (else (i32.wrap_i64 (local.get $count)))))

;; Only APPLY's final argument gets this rule. Other argument and property
;; spines reuse the same checked walker and keep their own error context.
(define-runtime-function $checked-apply-tail (($tail :nullable-object)) (i32)
  (:locals ($count i64))
  #@(local.set $count (call $checked-list-length (local.get $tail) (i32.const 1)))
  #@(if (i64.lt_s (local.get $count) (i64.const 0))
    (then (call $type-fail-detail (local.get $tail)
      (call $symbol-value ,(clos-library-reference '%proper-list-type))
      (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :apply-tail))))
  #@(if (result i32) (i64.gt_u (local.get $count) (i64.const 2147483647))
    (then (i32.const -1)) (else (i32.wrap_i64 (local.get $count)))))

(define-runtime-function $validate-apply-tail (($tail :nullable-object)) (:nullable-object)
  #@(drop (call $checked-apply-tail (local.get $tail)))
  #@(local.get $tail))

(define-runtime-function $check-apply-arguments (($args :nullable-object) ($count i32)) (:nullable-object)
  #@(call $arity-count (call $checked-apply-tail (local.get $args)) (local.get $count) (local.get $count))
  #@(ref.null eq))

(defun $list-star-cl ()
  (runtime-function-definition '$list-star-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$list-star-cl 'miricl-runtime:list-star-value))))

(define-runtime-function $list-star-native (($args :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object))
  ;; Validate the caller-owned argument spine, never the arbitrary last object.
  (wat-arity 1 2147483647)
  #@(local.set $result (call $list-star-cl (local.get $args)))
  #@(call $clear-values)
  #@(local.get $result))

(defun $pop-argument-cl ()
  (runtime-function-definition '$pop-argument-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$pop-argument-cl 'miricl-runtime:pop-argument-box))))

;; The source evaluator normalizes optional arguments into an &REST box.
;; A nested pattern checks the same shape before handing the original
;; sublist to its private binder. The path describes the pattern, never a
;; source operand recovered from the identity of the argument value.
(define-runtime-function $argument-box
    (($args :nullable-object) ($minimum i32) ($maximum :nullable-object) ($path :nullable-object)) (:nullable-object)
  (:locals ($count i64) ($upper i32) ($n i32))
  #@(local.set $upper (if (result i32) (ref.is_null (local.get $maximum))
    (then (i32.const 2147483647)) (else (call $natural-count (local.get $maximum)))))
  (wat-fail-when #@(i32.lt_u (local.get $upper) (local.get $minimum)) :malformed-form)
  #@(local.set $count (call $checked-list-length (local.get $args)
    (select (i32.const 3) (i32.const 1) (ref.is_null (local.get $maximum)))))
  #@(if (i64.lt_s (local.get $count) (i64.const 0))
    (then (call $type-fail-at (local.get $args) (call $symbol-value ,(clos-library-reference '%proper-list-type))
            (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :pattern-path) (local.get $path))))
  (wat-fail-when #@(i64.gt_u (local.get $count) (i64.const 2147483647)) :malformed-form)
  #@(local.set $n (i32.wrap_i64 (local.get $count)))
  #@(if (i32.or (i32.lt_u (local.get $n) (local.get $minimum)) (i32.gt_u (local.get $n) (local.get $upper)))
    (then (call $arity-error (local.get $n) (local.get $minimum) (local.get $upper) (local.get $path))))
  #@(if (i32.eqz (ref.is_null (local.get $path))) (then (return (local.get $args))))
  #@(call $cons (local.get $args) (ref.null eq)))

(define-runtime-function $pop-argument (($box :nullable-object) ($required :nullable-object)) (:nullable-object)
  #@(if (i32.ne (call $tag (local.get $box)) (i32.const 7))
    (then (call $list-type-error (local.get $box) (i32.const ,(runtime-symbol-id 'cons)))))
  #@(call $pop-argument-cl (local.get $box) (local.get $required)))

(define-runtime-function $list-eq (($left :nullable-object) ($right :nullable-object)) (:nullable-object)
  (:locals ($left-cell (ref $cons)) ($right-cell (ref $cons)) ($item :nullable-object)
           ($bad :nullable-object) ($allowance i32) ($remaining i32) ($completed i32))
  ;; The first successful pair uses the ordinary backedge, so an empty,
  ;; mismatching or singleton comparison needs no work-limit query.
  #@(local.set $remaining (i32.const 1))
  #@(block $done
    (local.set $bad (block $list-end (result (ref null eq))
      (loop $chunk
        (loop $next
          ;; Validate the left cell before observing the right. A null cast
          ;; miss is a normal exit; all other misses preserve the offending tail.
          (local.set $left-cell
            (br_on_cast_fail $list-end (ref null eq) (ref $cons) (local.get $left)))
          (local.set $item (struct.get $cons $car (local.get $left-cell)))
          (local.set $right-cell
            (br_on_cast_fail $list-end (ref null eq) (ref $cons) (local.get $right)))
          (br_if $done (i32.eqz (ref.eq (local.get $item) (struct.get $cons $car (local.get $right-cell)))))
          (local.set $left (struct.get $cons $cdr (local.get $left-cell)))
          (local.set $right (struct.get $cons $cdr (local.get $right-cell)))
          (br_if $next (local.tee $remaining (i32.sub (local.get $remaining) (i32.const 1)))))
        ;; Both cursors have advanced. If service runs Lisp or suspends,
        ;; only these cursors carry across it, and their cells are checked anew.
        (if (local.get $allowance)
          (then (call $native-work-complete (local.get $allowance)))
          (else (call $thread-checkpoint)))
        (local.set $allowance (if (result i32)
          (i32.or (ref.is_null (local.get $left)) (ref.is_null (local.get $right)))
          (then (i32.const 0))
          (else (call $native-work-limit (i32.const 2048)))))
        ;; Pending work or exhaustion requires one ordinary checked iteration.
        (local.set $remaining (select (local.get $allowance) (i32.const 1) (local.get $allowance)))
        (br $chunk))
      (unreachable))))
  ;; Settle matched pairs before returning or taking the signaling path. A
  ;; failed comparison or cast did not advance and contributes no backedge.
  #@(local.set $completed (i32.sub (local.get $allowance) (local.get $remaining)))
  #@(if (i32.gt_s (local.get $completed) (i32.const 0))
    (then (call $native-work-complete (local.get $completed))))
  #@(if (i32.eqz (ref.is_null (local.get $bad)))
    (then
      ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $bad))) :malformed-form)
      ;; The legacy checked CAR call observed interrupts on entry for an
      ;; ordinary Lisp atom before issuing the LIST type error.
      (call $thread-checkpoint)
      (call $list-type-error (local.get $bad) (i32.const ,(runtime-symbol-id 'list)))))
  #@(call $clear-values)
  #@(call $bool (i32.and (ref.is_null (local.get $left)) (ref.is_null (local.get $right)))))

(define-runtime-function $find-method-list
    (($methods :nullable-object) ($qualifiers :nullable-object) ($specializers :nullable-object)) (:nullable-object)
  (:locals ($method :nullable-object))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $methods)))
    (local.set $method (call $car (local.get $methods)))
    (if (call $object-equal (local.get $qualifiers)
          (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))) ,(clos-library-reference :qualifiers))))
      (then (if (i32.eqz (ref.is_null (call $list-eq (local.get $specializers)
        (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))) ,(clos-library-reference :specializers))))))
        (then (return (local.get $method))))))
    (local.set $methods (call $cdr (local.get $methods))) (call $thread-checkpoint) (br $next)))
  #@(ref.null eq))

(defun $check-generic-arguments ()
  (runtime-function-definition '$check-generic-arguments
    (wat-fragment (miricl-cross:runtime-kernel-wat '$check-generic-arguments 'miricl-runtime:check-generic-arguments))))

(define-runtime-function $check-generic-arity (($params :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(return_call $check-remaining-arity (local.get $params) (local.get $args) (i32.const 0)))

;; The source binder has already consumed BOUND required arguments. Inspect
;; only the unconsumed suffix, with no reread of the caller's argument list.
(define-runtime-function $check-remaining-arity
    (($params :nullable-object) ($args :nullable-object) ($bound i32)) (:nullable-object)
  (:locals ($counts :nullable-object) ($maximum i32))
  #@(call $check-apply-list (local.get $params))
  #@(local.set $counts (call $check-generic-arguments (local.get $params) (local.get $args)))
  #@(if (i32.eqz (ref.is_null (local.get $counts)))
    (then
      (local.set $maximum (call $natural-count (call $car (call $cdr (call $cdr (local.get $counts))))))
      (call $arity-count
        (i32.add (local.get $bound) (call $natural-count (call $car (local.get $counts))))
        (i32.add (local.get $bound) (call $natural-count (call $car (call $cdr (local.get $counts)))))
        (select (local.get $maximum) (i32.add (local.get $bound) (local.get $maximum))
          (i32.eq (local.get $maximum) (i32.const 2147483647))))))
  #@(ref.null eq))

(define-runtime-function $list-type-error (($x :nullable-object) ($type i32)) ()
  #@(call $type-fail (local.get $x) (call $symbol (local.get $type))
    (i32.const ,(runtime-error-code :expected-designator))))

(defun $require-list-cl ()
  (runtime-function-definition '$require-list-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$require-list-cl 'miricl-runtime:require-list-value))))

(define-runtime-function $require-list (($x :nullable-object)) ()
  #@(drop (call $require-list-cl (local.get $x))))

;; Callers establish integer layout and the full unsigned 32-bit range.
;; A small value can still have normalized digit storage at a native boundary.
(define-runtime-function $unsigned-word-value (($x :object)) (i32)
  #@(if (call $scalar-integer-p (local.get $x))
    (then (return (i32.wrap_i64 (call $scalar-integer-value (local.get $x))))))
  #@(i32.or (call $digit (local.get $x) (i32.const 0))
    (i32.or (i32.shl (call $digit (local.get $x) (i32.const 1)) (i32.const 15))
            (i32.shl (call $digit (local.get $x) (i32.const 2)) (i32.const 30)))))

;; Saturation is useful for finite list lengths. NTHCDR separately retains
;; large counters because its input can also be circular.
(define-runtime-function $natural-count (($x :nullable-object)) (i32)
  (:locals ($value i32) ($wide i64))
  ;; Immediate counts dominate indexing. Preserve the single shape test.
  #@(if (ref.test (ref i31) (local.get $x))
    (then (local.set $value (i31.get_s (ref.cast (ref i31) (local.get $x))))
      (if (i32.ge_s (local.get $value) (i32.const 0)) (then (return (local.get $value))))))
  #@(block $checked
    (br_if $checked (i32.eqz (ref.test (ref $fixnum) (local.get $x))))
    ,(wat-decode-scalar-integer '$x '$wide '$checked)
    (if (i64.ge_s (local.get $wide) (i64.const 0))
      (then (return (if (result i32) (i64.gt_s (local.get $wide) (i64.const 2147483647))
        (then (i32.const 2147483647)) (else (i32.wrap_i64 (local.get $wide))))))))
  ;; The slow CL kernel may call Lisp. Validate all storage before handing it
  ;; an object, and retain cooperative limb validation for large magnitudes.
  #@(call $check-integer-layout (local.get $x) (i32.const 1))
  #@(if (i32.and (i32.eq (call $tag (local.get $x)) (i32.const 1))
                 (i32.eqz (call $scalar-integer-p (local.get $x))))
    (then
      (if (i32.gt_s (call $value-n (local.get $x)) (i32.const 0))
        (then
          (if (i32.gt_u (call $bitlength (ref.as_non_null (local.get $x))) (i32.const 31))
            (then (return (i32.const 2147483647))))
          (return_call $unsigned-word-value (ref.as_non_null (local.get $x)))))))
  #@(i32.wrap_i64 (call $scalar-integer-value
    (call $natural-count-cl (local.get $x) (call $int (i32.const 2147483647))))))

(defun $natural-count-cl ()
  (runtime-function-definition '$natural-count-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$natural-count-cl 'miricl-runtime:natural-count-value))))

(defun $copy-list-spine ()
  (runtime-function-definition '$copy-list-spine
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-list-spine 'miricl-runtime:copy-list-spine))))

(defun $copy-alist-spine ()
  (runtime-function-definition '$copy-alist-spine
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-alist-spine 'miricl-runtime:copy-alist-spine))))

(defun $copy-tree-value-cl ()
  (runtime-function-definition '$copy-tree-value-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-tree-value-cl 'miricl-runtime:copy-tree-value))))

(define-runtime-function $clos-copy-spine
    (($source :nullable-object)) (:nullable-object i32)
  (:locals ($count i64))
  ;; No checkpoints between checked traversal and the raw reads.
  #@(local.set $count (call $checked-list-length (local.get $source) (i32.const 1)))
  #@(if (i64.lt_s (local.get $count) (i64.const 0))
    (then (return (ref.null eq) (i32.wrap_i64 (i64.sub (i64.const 0) (local.get $count))))))
  #@(call $copy-checked-spine (local.get $source)) #@(i32.const 0))

;; The caller has validated the full spine and every element. Copy before any
;; guest callback or polling interval can change a retained APPLY argument list.
(define-runtime-function $copy-checked-spine (($source :nullable-object)) (:nullable-object)
  (:locals ($head :nullable-object) ($tail (ref null $cons)) ($cell (ref $cons)))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $source)))
    (local.set $cell (ref.cast (ref $cons) (local.get $source)))
    (local.set $source (struct.get $cons $cdr (local.get $cell)))
    (local.set $cell (ref.cast (ref $cons)
      (call $cons (struct.get $cons $car (local.get $cell)) (ref.null eq))))
    (if (ref.is_null (local.get $tail))
      (then (local.set $head (local.get $cell)))
      (else (struct.set $cons $cdr (local.get $tail) (local.get $cell))))
    (local.set $tail (local.get $cell))
    (br $next)))
  #@(local.get $head))

(define-runtime-function $clos-list-snapshot
    (($source :nullable-object) ($lambda-list i32)) (:nullable-object)
  (:locals ($head :nullable-object) ($outer :nullable-object)
           ($cell (ref $cons)) ($parameter :nullable-object) ($copy :nullable-object)
           ($first :nullable-object) ($keys i32) ($status i32) ($context i32))
  ;; A failed traversal returns the offending spine and a private status.
  ;; Lisp constructs the condition after this callback-free observation.
  #@(call $clear-values)
  #@(if (i32.eqz (call $lisp-value-p (local.get $source)))
    (then ,(wat-fail :malformed-form) (return (ref.null eq))))
  #@(block $invalid
    (call $clos-copy-spine (local.get $source))
    (local.set $status)
    (local.set $head)
    (br_if $invalid (local.get $status))
    (if (local.get $lambda-list)
      (then
        (local.set $outer (local.get $head))
        (block $done (loop $next
          (br_if $done (ref.is_null (local.get $outer)))
          (local.set $cell (ref.cast (ref $cons) (local.get $outer)))
          (local.set $parameter (struct.get $cons $car (local.get $cell)))
          (block $advance
            (if (ref.eq (local.get $parameter) (call $symbol (i32.const ,(runtime-symbol-id '&key))))
              (then (local.set $keys (i32.const 1)) (br $advance)))
            ,@(loop for marker in '(&optional &rest &allow-other-keys &aux &body &whole &environment)
                    collect `(if (ref.eq (local.get $parameter)
                                   (call $symbol (i32.const ,(runtime-symbol-id marker))))
                               (then (local.set $keys (i32.const 0)) (br $advance))))
            (br_if $advance (i32.eqz (ref.test (ref $cons) (local.get $parameter))))
            (local.set $source (local.get $parameter))
            (local.set $context (i32.const 4))
            (call $clos-copy-spine (local.get $source))
            (local.set $status)
            (local.set $copy)
            (br_if $invalid (local.get $status))
            (struct.set $cons $car (local.get $cell) (local.get $copy))
            (local.set $cell (ref.cast (ref $cons) (local.get $copy)))
            (local.set $first (struct.get $cons $car (local.get $cell)))
            (br_if $advance (i32.eqz (i32.and (local.get $keys) (ref.test (ref $cons) (local.get $first)))))
            (local.set $source (local.get $first))
            (local.set $context (i32.const 8))
            (call $clos-copy-spine (local.get $source))
            (local.set $status)
            (local.set $copy)
            (br_if $invalid (local.get $status))
            (struct.set $cons $car (local.get $cell) (local.get $copy)))
          (local.set $outer (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $outer))))
          (br $next)))))
    (return (local.get $head)))
  #@(call $small-values (ref.null eq) (local.get $source)
    (call $int (i32.or (local.get $context) (local.get $status))) (i32.const 3)))

(define-runtime-function $copy-spine (($x :nullable-object) ($mode i32)) (:nullable-object)
  ;; Modes COPY-LIST=0, COPY-ALIST=1, COPY-TREE=2 share sealed CL workers.
  #@(if (i32.eq (local.get $mode) (i32.const 2))
    (then (return_call $copy-tree-value-cl (local.get $x))))
  #@(if (result (ref null eq)) (i32.eq (local.get $mode) (i32.const 1))
    (then (call $copy-alist-spine (local.get $x)))
    (else (call $copy-list-spine (local.get $x)))))

(defun $reverse-copy-onto ()
  (runtime-function-definition '$reverse-copy-onto
    (wat-fragment (miricl-cross:runtime-kernel-wat '$reverse-copy-onto 'miricl-runtime:reverse-copy-onto))))

(defun $reverse-mutate-onto ()
  (runtime-function-definition '$reverse-mutate-onto
    (wat-fragment (miricl-cross:runtime-kernel-wat '$reverse-mutate-onto 'miricl-runtime:reverse-mutate-onto))))

(define-runtime-function $reverse-onto (($x :nullable-object) ($tail :nullable-object) ($mutate i32)) (:nullable-object)
  #@(if (result (ref null eq)) (local.get $mutate)
    (then (call $reverse-mutate-onto (local.get $x) (local.get $tail)))
    (else (call $reverse-copy-onto (local.get $x) (local.get $tail)))))

(define-runtime-function $reverse-sequence (($x :nullable-object) ($mutate i32)) (:nullable-object)
  #@(if (i32.or (i32.eq (call $tag (local.get $x)) (i32.const 35))
                 (i32.eq (call $tag (local.get $x)) (i32.const 36)))
    (then (return (call $reverse-array-sequence (local.get $x) (local.get $mutate)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 34))
    (then (return (call $vector-reverse (local.get $x) (local.get $mutate)))))
  #@(if (i32.eq (call $tag (local.get $x)) (i32.const 10))
    (then (return (call $reverse-array-sequence (local.get $x) (local.get $mutate)))))
  #@(call $require-list (local.get $x))
  #@(call $reverse-onto (local.get $x) (ref.null eq) (local.get $mutate)))

(defun $make-list-bounded ()
  (runtime-function-definition '$make-list-bounded
    (wat-fragment (miricl-cross:runtime-kernel-wat '$make-list-bounded 'miricl-runtime:make-list-bounded))))

(define-runtime-function $make-list-native (($size :nullable-object) ($value :nullable-object)) (:nullable-object)
  #@(drop (call $natural-count (local.get $size)))
  (wat-fail-when #@(i32.gt_u (call $bitlength (ref.as_non_null (local.get $size))) (i32.const 31)) :allocation)
  #@(call $make-list-bounded (local.get $size) (local.get $value)))

;; A list can end on any hop. Keep the actual count separate from the
;; grant and capture the cursor before a work completion can suspend.
(define-runtime-function $list-tail-span (($cursor :nullable-object) ($limit i32) ($anchor :nullable-object))
    (:nullable-object i32 i32)
  (:locals ($done i32) ($repeat i32))
  #@(block $end (loop $next
    (br_if $end (i32.eqz (ref.test (ref $cons) (local.get $cursor))))
    (local.set $cursor (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $cursor))))
    (local.set $done (i32.add (local.get $done) (i32.const 1)))
    (br_if $end (local.tee $repeat (ref.eq (local.get $cursor) (local.get $anchor))))
    (br_if $next (i32.lt_u (local.get $done) (local.get $limit)))))
  #@(if (local.get $done) (then (call $sequence-strip-complete (local.get $done) (i32.const 1))))
  #@(local.get $cursor) #@(local.get $done) #@(local.get $repeat))

(define-runtime-function $list-cycle-error (($items :nullable-object)) ()
  #@(call $type-fail-detail (local.get $items)
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'satisfies)))
      (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'list-length))) (ref.null eq)))
    (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :circular-list)))

(define-runtime-function $list-advance (($cursor :nullable-object) ($count i32) ($finite i32)) (:nullable-object i32)
  (:locals ($done i32) ($strip i32) ($repeat i32) ($power i64) ($span i64)
           ($anchor :nullable-object) ($original :nullable-object))
  #@(local.set $original (local.get $cursor))
  #@(if (local.get $finite)
    (then (local.set $anchor (local.get $cursor)) (local.set $power (i64.const 1))))
  #@(block $end (loop $next
    (br_if $end (i32.eqz (local.get $count)))
    (local.set $strip (call $unit-strip-limit (local.get $count)))
    (if (i32.and (local.get $finite)
          (i64.lt_u (i64.sub (local.get $power) (local.get $span)) (i64.extend_i32_u (local.get $strip))))
      (then (local.set $strip (i32.wrap_i64 (i64.sub (local.get $power) (local.get $span))))))
    (call $list-tail-span (local.get $cursor) (local.get $strip) (local.get $anchor))
    (local.set $repeat) (local.set $done) (local.set $cursor)
    (if (local.get $finite)
      (then
        (if (local.get $repeat) (then (call $list-cycle-error (local.get $original))))
        (local.set $span (i64.add (local.get $span) (i64.extend_i32_u (local.get $done))))
        (if (i64.eq (local.get $span) (local.get $power))
          (then (local.set $span (i64.const 0)) (local.set $anchor (local.get $cursor))
                (local.set $power (i64.shl (local.get $power) (i64.const 1)))))))
    (local.set $count (i32.sub (local.get $count) (local.get $done)))
    (br_if $next (i32.and (i32.eq (local.get $done) (local.get $strip)) (ref.test (ref $cons) (local.get $cursor))))))
  #@(local.get $cursor) #@(local.get $count))

(define-runtime-function $nthcdr-native (($count :nullable-object) ($x :nullable-object)) (:nullable-object)
  (:locals ($n i32) ($left i32))
  #@(loop $wide
    (local.set $n (call $natural-count (local.get $count)))
    (if (i32.or (i32.eqz (local.get $n)) (ref.is_null (local.get $x))) (then (return (local.get $x))))
    (call $list-advance (local.get $x) (local.get $n) (i32.const 0))
    (local.set $left) (local.set $x)
    (if (ref.is_null (local.get $x)) (then (return (ref.null eq))))
    (if (local.get $left) (then (return_call $cdr (local.get $x))))
    (if (i32.lt_u (local.get $n) (i32.const 2147483647)) (then (return (local.get $x))))
    ;; Saturation is possible only here. Subtract outside the bounded walk.
    (local.set $count (call $isub (ref.as_non_null (local.get $count)) (call $int (local.get $n))))
    (br $wide))
  #@(unreachable))

(defun $public-nth-cl ()
  (runtime-function-definition '$public-nth-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$public-nth-cl 'miricl-runtime:public-nth-value))))

;; LAST, BUTLAST and NBUTLAST share the checked lead/lag walk. Only the
;; copying case allocates cells. The destructive case has one final store.
(define-runtime-function $list-last-region (($items :nullable-object) ($count :nullable-object) ($mode i32)) (:nullable-object)
  (:locals ($ahead :nullable-object) ($scan :nullable-object) ($end (ref null $cons)) ($copy (ref null $cons))
           ($result :nullable-object) ($limit i32) ($done i32) ($cell (ref $cons))
           ($anchor :nullable-object) ($power i64) ($span i64))
  #@(call $require-list (local.get $items))
  #@(call $list-advance (local.get $items) (call $natural-count (local.get $count)) (i32.const 1))
  #@(drop) #@(local.set $ahead)
  #@(local.set $anchor (local.get $ahead)) #@(local.set $power (i64.const 1))
  #@(local.set $scan (local.get $items))
  #@(block $end-walk (loop $strip
    (br_if $end-walk (i32.eqz (call $checked-consp (local.get $ahead))))
    (local.set $limit (call $unit-strip-limit (i32.const 2048)))
    (local.set $done (i32.const 0))
    (block $finish (loop $next
      (br_if $finish (i32.eqz (ref.test (ref $cons) (local.get $ahead))))
      (br_if $finish (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $cell (ref.cast (ref $cons) (local.get $scan)))
      (if (i32.eq (local.get $mode) (i32.const 1))
        (then
          (local.set $copy (ref.cast (ref $cons) (call $cons (struct.get $cons $car (local.get $cell)) (ref.null eq))))
          (if (ref.is_null (local.get $end)) (then (local.set $result (local.get $copy)))
            (else (struct.set $cons $cdr (local.get $end) (local.get $copy))))
          (local.set $end (local.get $copy)))
        (else (local.set $end (local.get $cell))))
      (local.set $ahead (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $ahead))))
      (if (ref.eq (local.get $ahead) (local.get $anchor)) (then (call $list-cycle-error (local.get $items))))
      (local.set $span (i64.add (local.get $span) (i64.const 1)))
      (if (i64.eq (local.get $span) (local.get $power))
        (then (local.set $span (i64.const 0)) (local.set $anchor (local.get $ahead))
              (local.set $power (i64.shl (local.get $power) (i64.const 1)))))
      (local.set $scan (struct.get $cons $cdr (local.get $cell)))
      (local.set $done (i32.add (local.get $done) (i32.const 1)))
      (br_if $next (i32.lt_u (local.get $done) (local.get $limit)))))
    (br_if $end-walk (i32.eqz (call $checked-consp (local.get $ahead))))
    (if (local.get $done) (then (call $sequence-strip-complete (local.get $done) (i32.const 1))))
    (local.set $done (i32.const 0))
    (if (i32.and (ref.test (ref $cons) (local.get $ahead)) (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (then (call $list-type-error (local.get $scan) (i32.const ,(runtime-symbol-id 'cons)))))
    (br $strip)))
  #@(if (i32.eqz (local.get $mode)) (then (local.set $result (local.get $scan))))
  #@(if (i32.and (i32.eq (local.get $mode) (i32.const 2)) (i32.eqz (ref.is_null (local.get $end))))
    (then (struct.set $cons $cdr (local.get $end) (ref.null eq)) (local.set $result (local.get $items))))
  #@(if (local.get $done) (then (call $sequence-strip-complete (local.get $done) (i32.const 1))))
  #@(local.get $result))

(define-runtime-function $last-native (($x :nullable-object) ($count :nullable-object)) (:nullable-object)
  #@(return_call $list-last-region (local.get $x) (local.get $count) (i32.const 0)))

(define-runtime-function $butlast-native (($x :nullable-object) ($count :nullable-object) ($mutate i32)) (:nullable-object)
  #@(return_call $list-last-region (local.get $x) (local.get $count) (i32.add (i32.const 1) (local.get $mutate))))

(defun $copy-before-tail ()
  (runtime-function-definition '$copy-before-tail
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-before-tail 'miricl-runtime:copy-before-tail))))

(defun $tail-member-p ()
  (runtime-function-definition '$tail-member-p
    (wat-fragment (miricl-cross:runtime-kernel-wat '$tail-member-p 'miricl-runtime:tail-member-p))))

(define-runtime-function $tail-difference (($x :nullable-object) ($object :nullable-object) ($copy i32)) (:nullable-object)
  #@(call $require-list (local.get $x))
  #@(if (local.get $copy)
    (then (return (call $copy-before-tail (local.get $x) (local.get $object)))))
  #@(call $tail-member-p (local.get $x) (local.get $object)))

(defun $list-length-native ()
  (runtime-function-definition '$list-length-native
    (wat-fragment (miricl-cross:runtime-kernel-wat '$list-length-native
                    'miricl-runtime:list-length-or-cycle :result :count-or-nil))))

;; Brent's anchor and power survive service, while each new span checks the
;; physical shape of the live cursor before dereferencing it. Internal
;; validators which require a nonservicing observation still use their own entry.
(define-runtime-function $public-list-length (($items :nullable-object)) (:nullable-object)
  (:locals ($anchor :nullable-object) ($count i64) ($span i64) ($power i64)
           ($limit i32) ($done i32) ($repeat i32))
  #@(local.set $anchor (local.get $items))
  #@(local.set $power (i64.const 1))
  #@(loop $next
    (if (ref.is_null (local.get $items)) (then (return (call $int64 (local.get $count)))))
    (if (i32.eqz (ref.test (ref $cons) (local.get $items)))
      (then
        (if (i64.eqz (local.get $count)) (then (return_call $cdr (local.get $items))))
        (return_call $proper-tail-cdr (local.get $items))))
    (local.set $limit (call $unit-strip-limit (if (result i32)
      (i64.ge_u (i64.sub (local.get $power) (local.get $span)) (i64.const 2048))
      (then (i32.const 2048)) (else (i32.wrap_i64 (i64.sub (local.get $power) (local.get $span)))))))
    (call $list-tail-span (local.get $items) (local.get $limit) (local.get $anchor))
    (local.set $repeat) (local.set $done) (local.set $items)
    (if (local.get $repeat) (then (return (ref.null eq))))
    (local.set $count (i64.add (local.get $count) (i64.extend_i32_u (local.get $done))))
    (local.set $span (i64.add (local.get $span) (i64.extend_i32_u (local.get $done))))
    (if (i64.eq (local.get $span) (local.get $power))
      (then (local.set $anchor (local.get $items)) (local.set $span (i64.const 0))
            (local.set $power (i64.shl (local.get $power) (i64.const 1)))))
    (br $next))
  #@(unreachable))

(define-runtime-function $checked-compiler-list-length
    (($object :nullable-object) ($context :nullable-object)) (:nullable-object)
  (:locals ($count :nullable-object) ($status i64))
  ;; Share the checked spine traversal with source, HIR and FASL validation.
  ;; Its count is a full scalar integer, never a truncated length selector.
  #@(local.set $count (call $compiler-list-length (local.get $object)))
  #@(local.set $status (call $scalar-integer-value (local.get $count)))
  #@(if (i32.or (i64.eq (local.get $status) (i64.const -1))
                (i64.eq (local.get $status) (i64.const -2)))
    ;; Keep ordinary helper rebinding, effects and all returned values, even
    ;; when a replacement returns normally instead of signaling a condition.
    (then (return_call $apply ,(clos-library-reference 'miricl-compiler::compiler-input-fail)
      (call $cons (local.get $context) (call $cons (local.get $object)
        (call $cons (if (result (ref null eq)) (i64.eq (local.get $status) (i64.const -1))
          (then ,(wat-text-literal "expected a proper list; found a dotted tail"))
          (else ,(wat-text-literal "circular list"))) (ref.null eq)))))))
  #@(call $clear-values)
  #@(local.get $count))

(defun $pair-lists-onto ()
  (runtime-function-definition '$pair-lists-onto
    (wat-fragment (miricl-cross:runtime-kernel-wat '$pair-lists-onto 'miricl-runtime:pair-lists-onto))))

(define-runtime-function $pairlis-native (($keys :nullable-object) ($data :nullable-object) ($alist :nullable-object)) (:nullable-object)
  #@(call $require-list (local.get $alist))
  #@(call $pair-lists-onto (local.get $keys) (local.get $data) (local.get $alist)))

(defun $callable ()
  (runtime-function-definition '$callable
    (wat-fragment (miricl-cross:runtime-kernel-wat '$callable 'miricl-runtime:callable-value))))

;; Modes: MAPCAR=0, MAPC=1, MAPLIST=2, MAPL=3, EVERY=4, SOME=5.
;; Keep cursors separately from callback argument lists: an &REST callback
;; may retain its arguments after this iteration has finished.
(defun $mapping-argument-cl ()
  (runtime-function-definition '$mapping-argument-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$mapping-argument-cl 'miricl-runtime:mapping-argument-value))))

(define-runtime-function $mapping-argument
    (($sequence :nullable-object) ($index i32) ($mode i32)) (:nullable-object)
  #@(call $mapping-argument-cl (local.get $sequence) (call $int (local.get $index)) (call $int (local.get $mode))))

;; These probes link only into the sealed CL mapping kernels. The selected
;; operation lives until the first ordinary callback. Nothing on a successful
;; iteration may service the scheduler, enter Lisp or invoke a host adapter.
(defun mapping-object-operations (binary)
  ;; The same clauses select the arity-specific operation at entry and
  ;; dispatch its compact code on each validated element or tail.
  (if binary
      (list
        (cons '(cons list*) #@(return (call $cons (local.get $a) (local.get $b))))
        (cons '(list) #@(return (call $cons2 (local.get $a) (local.get $b) (ref.null eq))))
        (cons '(eq) #@(return (call $bool (ref.eq (local.get $a) (local.get $b)))))
        (cons '(eql)
          #@(if (i32.or (ref.eq (local.get $a) (local.get $b))
                  (i32.or (ref.test (ref null $cons) (local.get $a))
                    (i32.or (ref.test (ref null $cons) (local.get $b))
                      (i32.and (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b))))))
            (then (return (call $bool (ref.eq (local.get $a) (local.get $b))))))))
      (list
        (cons '(identity list*) #@(return (local.get $a)))
        (cons '(list) #@(return (call $cons (local.get $a) (ref.null eq))))
        (cons '(not null) #@(return (call $bool (ref.is_null (local.get $a)))))
        (cons '(consp) #@(return (call $bool (ref.test (ref $cons) (local.get $a)))))
        (cons '(atom) #@(return (call $bool (i32.eqz (ref.test (ref $cons) (local.get $a))))))
        (cons '(listp) #@(return (call $bool (ref.test (ref null $cons) (local.get $a)))))
        (cons '(car first) (mapping-projection-wat '$car))
        (cons '(cdr rest) (mapping-projection-wat '$cdr)))))

(defun mapping-projection-wat (field)
  ;; A projection can expose a nested private GC value. Validate its result
  ;; before admitting it to the private result list.
  (runtime-wat-sequence
    #@(if (ref.is_null (local.get $a)) (then (return (ref.null eq))))
    #@(if (ref.test (ref $cons) (local.get $a))
      (then (local.set $value (struct.get $cons ,field (ref.cast (ref $cons) (local.get $a))))
        (if (call $lisp-value-p (local.get $value)) (then (return (local.get $value))))))))

(define-runtime-function $mapping-scalar-kind
    (($function :nullable-object) ($binary :nullable-object) ($mode :nullable-object)) (:nullable-object)
  (:locals ($header (ref $obj)) ($id i32))
  #@(block $miss
    (br_if $miss (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $function))))
    (br_if $miss (ref.test (ref $native-function) (local.get $function)))
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $mode))))
    (local.set $header (ref.cast (ref $obj) (local.get $function)))
    (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 8)))
    (local.set $id (i32.sub (struct.get $obj $n (local.get $header)) (i32.const 1)))
    (br_if $miss (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*))))
    (br_if $miss (i32.eqz (ref.eq (local.get $header)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    (if (ref.is_null (local.get $binary))
      (then ,(mapping-scalar-selection-wat nil))
      (else ,(mapping-scalar-selection-wat t))))
  #@(ref.null eq))

(defun mapping-scalar-selection-wat (binary)
  (wat-symbol-dispatch '(local.get $id)
    (cons (cons (if binary (mapcar #'car *native-small-binary-operations*) '(1+ 1-))
            (wat-fragment #@(if (i32.lt_u (i31.get_u (ref.cast (ref i31) (local.get $mode))) (i32.const 2))
              (then (return (ref.i31 (i32.xor (local.get $id) (i32.const -1))))))))
      (loop for (names) in (mapping-object-operations binary) for kind from 0
            collect (cons names (wat-fragment #@(return (ref.i31 (i32.const ,kind)))))))))

(defun mapping-object-invocation-wat (binary)
  (wat-integer-dispatch '(local.get $opcode)
    (loop for (nil . body) in (mapping-object-operations binary) for kind from 0
          collect (cons (list kind) (runtime-wat-sequence body)))))

(define-runtime-function $mapping-scalar-unary
    (($kind :nullable-object) ($a :nullable-object) ($miss :nullable-object)) (:nullable-object)
  (:locals ($opcode i32) ($value :nullable-object))
  #@(local.set $opcode (i31.get_s (ref.cast (ref i31) (local.get $kind))))
  #@(if (i32.lt_s (local.get $opcode) (i32.const 0))
    (then (if (ref.test (ref i31) (local.get $a))
      (then (return (call $int (i32.add (i31.get_s (ref.cast (ref i31) (local.get $a)))
        (select (i32.const 1) (i32.const -1)
          (i32.eq (local.get $opcode) (i32.const ,(lognot (runtime-symbol-id '1+)))))))))))
    (else (if (call $lisp-value-p (local.get $a))
      (then ,(mapping-object-invocation-wat nil)))))
  #@(local.get $miss))

(define-runtime-function $mapping-scalar-binary
    (($kind :nullable-object) ($a :nullable-object) ($b :nullable-object) ($miss :nullable-object)) (:nullable-object)
  (:locals ($opcode i32))
  #@(local.set $opcode (i31.get_s (ref.cast (ref i31) (local.get $kind))))
  #@(if (i32.lt_s (local.get $opcode) (i32.const 0))
    (then (if (i32.and (ref.test (ref i31) (local.get $a)) (ref.test (ref i31) (local.get $b)))
      (then (return_call $native-small-binary (i32.xor (local.get $opcode) (i32.const -1))
        (i31.get_s (ref.cast (ref i31) (local.get $a))) (i31.get_s (ref.cast (ref i31) (local.get $b)))))))
    (else (if (i32.and (call $lisp-value-p (local.get $a)) (call $lisp-value-p (local.get $b)))
      (then ,(mapping-object-invocation-wat t)))))
  #@(local.get $miss))

(defun $map-lists-cl ()
  (runtime-function-definition '$map-lists-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$map-lists-cl 'miricl-runtime:map-list-values))))

(defun $map-unary-list-cl ()
  (runtime-function-definition '$map-unary-list-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$map-unary-list-cl 'miricl-runtime:map-unary-list-entry))))

;; Snapshot the two argument slots before CALLABLE can run Lisp. Keep
;; the source list live and publish NCONC links only after every callback.
(defun map-one-list-wat ()
  #@(block (result (ref null eq))
    (local.set $result (call $map-unary-list-cl (call $callable (local.get $function))
      (local.get $source) (ref.i31 (i32.and (local.get $mapping) (i32.const 3)))))
    (if (i32.and (local.get $mapping) (i32.const 4))
      (then (local.set $result (call $join-lists (local.get $result) (i32.const 0)))))
    (local.get $result)))

(define-runtime-function $map-one-list
    (($function :nullable-object) ($source :nullable-object) ($mapping i32)) (:nullable-object)
  (:locals ($result :nullable-object))
  (map-one-list-wat)
  #@(call $clear-values))

(define-runtime-function $map-lists-native
    (($function :nullable-object) ($inputs :nullable-object) ($mode i32) ($output :nullable-object)) (:nullable-object)
  (:locals ($single (ref $cons)) ($second (ref $cons)) ($a :nullable-object) ($b :nullable-object)
           ($kind i32) ($left i32) ($right i32) ($all i32) ($miss :nullable-object))
  #@(block $ordinary
    (br_if $ordinary (i32.gt_u (i32.sub (local.get $mode) (i32.const 4)) (i32.const 1)))
    (br_if $ordinary (i32.eqz (ref.is_null (local.get $output))))
    (br_if $ordinary (global.get $debug-evaluating))
    (if (call $symbolp (local.get $function))
      (then (local.set $function (call $callable (local.get $function)))))
    (local.set $kind (call $sequence-character-kind (local.get $function)))
    (br_if $ordinary (i32.eqz (local.get $kind)))
    ;; Resolve the designator before reading the live input spine and lengths.
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $inputs))))
    (local.set $single (ref.cast (ref $cons) (local.get $inputs)))
    (local.set $b (struct.get $cons $cdr (local.get $single)))
    (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $b))))
    (local.set $second (ref.cast (ref $cons) (local.get $b)))
    (br_if $ordinary (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $second)))))
    (local.set $a (struct.get $cons $car (local.get $single)))
    (local.set $b (struct.get $cons $car (local.get $second)))
    (br_if $ordinary (i32.eqz (call $vectorp-native (local.get $a))))
    (br_if $ordinary (i32.eqz (call $vectorp-native (local.get $b))))
    (local.set $left (call $array-sequence-length (local.get $a)))
    (local.set $right (call $array-sequence-length (local.get $b)))
    (local.set $all (i32.eq (local.get $mode) (i32.const 4)))
    ;; MISMATCH owns checked continuation and short-circuit order. Limit both
    ;; sequences to their common prefix, including on the scalar fallback.
    (local.set $left ,(wat-unsigned-min '(local.get $left) '(local.get $right)))
    (local.set $miss (call $mismatch-native (local.get $a) (local.get $b)
      (i32.const 0) (local.get $left) (i32.const 0) (local.get $left)
      (ref.null eq) (local.get $function) (i32.eqz (local.get $all)) (i32.const 0)))
    (call $clear-values)
    (return (call $bool (i32.eq (local.get $all) (ref.is_null (local.get $miss))))))
  #@(return_call $map-lists-cl (local.get $function) (local.get $inputs) (call $int (local.get $mode)) (local.get $output)))

(defun $map-sequence-result-cl ()
  (runtime-function-definition '$map-sequence-result-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$map-sequence-result-cl 'miricl-runtime:map-sequence-result-value))))

;; MAKE-SEQUENCE may run user type expansion or service a checkpoint. Observe
;; the current callback, argument spine, active lengths and storage together
;; after it returns. No guest calls intervene between admission and the stores.
(define-runtime-function $try-packed-map
    (($function :nullable-object) ($inputs :nullable-object) ($output :nullable-object)) (i32)
  (:locals ($left :nullable-object) ($right :nullable-object) ($tail :nullable-object)
           ($source :nullable-object) ($other (ref null $array-blocks))
           ($id i32) ($family i32) ($opcode i32) ($kind i32) ($source-kind i32)
           ($count i32) ($first i32) ($second i32) ($scale i32) ($done i32) ($strip i32) ($args :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $function))))
    (local.set $id (i32.sub (struct.get $obj $n (ref.cast (ref $obj) (local.get $function))) (i32.const 1)))
    (br_if $miss (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*))))
    (br_if $miss (i32.eqz (ref.eq (local.get $function)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $inputs))))
    (local.set $left (struct.get $cons $car (ref.cast (ref $cons) (local.get $inputs))))
    (local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $inputs))))
    (local.set $family (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'logand))))
    (if (ref.is_null (local.get $tail))
      (then
        ;; A one-argument variadic bit operation reduces to its integer input.
        (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'lognot)))
          (then (local.set $opcode (i32.const ,(cdr (assoc 'bit-not *bit-array-functions*)))))
          (else (br_if $miss (i32.and
            (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'identity)))
            (i32.ge_u (local.get $family) (i32.const ,(length *variadic-integer-bit-operations*))))))))
      (else
        (br_if $miss (i32.ge_u (local.get $family) (i32.const ,(length *binary-integer-bit-operations*))))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $tail))))
        (br_if $miss (i32.eqz (ref.is_null (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))))
        (local.set $right (struct.get $cons $car (ref.cast (ref $cons) (local.get $tail))))
        (local.set $opcode ,(wat-integer-bit-operation '(local.get $family) *binary-integer-bit-operations*))))
    (if (ref.test (ref $packed-vector) (local.get $output))
      (then
        (local.set $kind (call $packed-kind (local.get $output)))
        (local.set $count (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $output)))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $output))))
        (local.set $count (call $vector-shape-length (ref.cast (ref $vector) (local.get $output))))))
    (br_if $miss (i32.lt_s (local.get $count) (i32.const 0)))
    (if (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'identity)))
      (then
        (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))
        ;; An unsigned lane has zero high bits. A table with bit zero set
        ;; would produce infinitely many high ones, outside the result type.
        (br_if $miss (i32.and (i32.and (local.get $opcode) (i32.const 1))
          (i32.ge_s (array.get $digits (global.get $array-widths) (local.get $kind)) (i32.const 0))))))
    (call $array-region (local.get $left) (i32.const 0) (local.get $count) (i32.const 1))
    (local.set $source-kind) (local.set $first) (local.set $source)
    (br_if $miss (i32.or (ref.is_null (local.get $source)) (i32.ne (local.get $kind) (local.get $source-kind))))
    (if (ref.is_null (local.get $tail))
      (then
        (br_if $miss (i32.ne (local.get $count) (call $array-sequence-length (local.get $left))))
        (local.set $right (local.get $left)))
      (else
        (call $packed-region (local.get $right) (i32.const 0) (local.get $count) (i32.const 1))
        (local.set $source-kind) (local.set $second) (local.set $other)
        (br_if $miss (i32.ne (local.get $source-kind) (local.get $kind)))
        ;; Both active ranges cover COUNT. At least one must still end there.
        (if (i32.ne (local.get $count) (call $array-sequence-length (local.get $left)))
          (then (br_if $miss (i32.ne (local.get $count) (call $array-sequence-length (local.get $right))))))))
    (local.set $scale (call $array-kind-scale (local.get $kind)))
    (block $done (loop $next
      (br_if $done (i32.eq (local.get $done) (local.get $count)))
      (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $count) (local.get $done)) (i32.const 3)))
      (block $scalar
        (br_if $scalar (i32.eqz (local.get $strip)))
        (if (i32.eqz (local.get $opcode))
          (then (br_if $scalar (i32.eqz (call $copy-array-strip (local.get $output) (local.get $left)
            (local.get $done) (local.get $done) (local.get $strip) (i32.const 1)))))
          (else
            (call $array-region (local.get $left) (local.get $done) (local.get $strip) (i32.const 1))
            (local.set $source-kind) (local.set $first) (local.set $source)
            (br_if $scalar (i32.or (ref.is_null (local.get $source)) (i32.ne (local.get $source-kind) (local.get $kind))))
            (call $packed-region (local.get $right) (local.get $done) (local.get $strip) (i32.const 1))
            (local.set $source-kind) (local.set $second) (local.set $other)
            (br_if $scalar (i32.ne (local.get $source-kind) (local.get $kind)))
            (br_if $scalar (i32.gt_u (i32.add (local.get $strip)
              (select (local.get $first) (local.get $second) (i32.gt_u (local.get $first) (local.get $second))))
              (i32.shr_u (i32.const -1) (local.get $scale))))
            (call $bit-array-transform (local.get $opcode) (ref.cast (ref $array-blocks) (local.get $source))
              (ref.as_non_null (local.get $other)) (call $packed-blocks (local.get $output))
              (i32.shl (local.get $first) (local.get $scale)) (i32.shl (local.get $second) (local.get $scale))
              (i32.shl (local.get $done) (local.get $scale)) (i32.shl (local.get $strip) (local.get $scale)))))
        (local.set $done (i32.add (local.get $done) (local.get $strip)))
        (call $sequence-strip-complete (local.get $strip) (i32.const 3)) (br $next))
      (call $thread-checkpoint)
      (local.set $args (ref.null eq))
      (if (i32.eqz (ref.is_null (local.get $tail)))
        (then (local.set $args (call $cons (call $elt-element (local.get $right) (call $int (local.get $done))
          (ref.null eq) (i32.const 0)) (ref.null eq)))))
      (local.set $args (call $cons (call $elt-element (local.get $left) (call $int (local.get $done))
        (ref.null eq) (i32.const 0)) (local.get $args)))
      (drop (call $elt-element (local.get $output) (call $int (local.get $done))
        (call $apply (local.get $function) (local.get $args)) (i32.const 1)))
      (local.set $done (i32.add (local.get $done) (i32.const 1))) (br $next)))
    (return (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $map-sequences-native
    (($type :nullable-object) ($function :nullable-object) ($inputs :nullable-object)) (:nullable-object)
  (:locals ($output :nullable-object))
  #@(local.set $function (call $callable (local.get $function)))
  #@(local.set $output (call $map-sequence-result-cl (local.get $type) (local.get $inputs)))
  #@(if (call $try-packed-map (local.get $function) (local.get $inputs) (local.get $output))
    (then (call $clear-values) (return (local.get $output))))
  #@(return_call $map-lists-native (local.get $function) (local.get $inputs)
    (select (i32.const 6) (i32.const 7) (i32.eqz (ref.is_null (local.get $type)))) (local.get $output)))

(define-runtime-function $mapping-apply (($args :nullable-object) ($mode i32) ($finish i32)) (:nullable-object)
  (:locals ($type :nullable-object) ($function :nullable-object) ($inputs :nullable-object)
           ($count i32) ($result :nullable-object))
  ;; Modes 0..5 take a designator followed by sources. MAP also takes a
  ;; result type. Only the argument slots are private; source sequences stay live.
  #@(call $arity-count (local.tee $count (call $checked-apply-count (local.get $args)))
    (select (i32.const 3) (i32.const 2) (i32.eq (local.get $mode) (i32.const 6))) (i32.const 2147483647))
  #@(if (i32.eq (local.get $mode) (i32.const 6))
    (then (local.set $type (call $car (local.get $args)))
          (local.set $args (call $cdr (local.get $args)))))
  #@(local.set $function (call $car (local.get $args)))
  #@(if (i32.and (i32.eq (local.get $count) (i32.const 2)) (i32.lt_u (local.get $mode) (i32.const 4)))
    (then (return_call $map-one-list (local.get $function) (call $car (call $cdr (local.get $args)))
      (i32.or (local.get $mode) (i32.shl (local.get $finish) (i32.const 2))))))
  #@(local.set $inputs (call $copy-checked-spine (call $cdr (local.get $args))))
  #@(local.set $result (if (result (ref null eq)) (i32.eq (local.get $mode) (i32.const 6))
    (then (call $map-sequences-native (local.get $type) (local.get $function) (local.get $inputs)))
    (else (call $map-lists-native (local.get $function) (local.get $inputs) (local.get $mode) (ref.null eq)))))
  ;; MAPCAN/MAPCON finish collecting before publishing any NCONC links.
  #@(if (i32.eq (local.get $finish) (i32.const 1))
    (then (local.set $result (call $join-lists (local.get $result) (i32.const 0)))))
  #@(if (i32.eq (local.get $finish) (i32.const 2))
    (then (local.set $result (call $bool (ref.is_null (local.get $result))))))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $map-into-apply (($args :nullable-object)) (:nullable-object)
  (:locals ($output :nullable-object) ($inputs :nullable-object) ($scan :nullable-object))
  (wat-arity 2 2147483647)
  #@(local.set $output (call $car (local.get $args)))
  #@(if (ref.is_null (local.get $output)) (then (call $clear-values) (return (ref.null eq))))
  #@(drop (call $proper-sequence-length (local.get $output)))
  #@(local.set $inputs (call $cdr (call $cdr (local.get $args))))
  #@(local.set $scan (local.get $inputs))
  #@(block $done (loop $validate (br_if $done (ref.is_null (local.get $scan)))
    (drop (call $proper-sequence-length (call $car (local.get $scan))))
    (local.set $scan (call $cdr (local.get $scan))) (br $validate)))
  #@(return_call $map-lists-native (call $car (call $cdr (local.get $args)))
    (local.get $inputs) (i32.const 8) (local.get $output)))

;; KIND: MEMBER=0, ASSOC=1, RASSOC=2. MODE: item=0, IF=1, IF-NOT=2.
;; Resolve designators once, then stop at the first match without copying.
(defun $search-list-cl ()
  (runtime-function-definition '$search-list-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$search-list-cl 'miricl-runtime:search-list-values
                                                   :interruptible t))))

(define-runtime-function $native-search-list (($item externref) ($list externref) ($code i32)) (externref)
  (:export-raw "native-search-list")
  #@(if (i32.gt_u (local.get $code) (i32.const 7))
    (then (call $type-fail (call $int (local.get $code))
      (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
        (call $int (i32.const 0)) (call $cons (call $int (i32.const 7)) (ref.null eq)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(extern.convert_any (call $canonical-list-search (call $native-checked-value (local.get $item))
    (call $native-checked-value (local.get $list)) (local.get $code))))

;; Bits select EQL, ASSOC, negation, and RASSOC respectively.
(define-runtime-function $canonical-list-search (($needle :nullable-object) ($original :nullable-object) ($code i32))
    (:nullable-object)
  (:locals ($cursor :nullable-object) ($anchor :nullable-object) ($entry :nullable-object) ($value :nullable-object)
           ($result :nullable-object) ($cell (ref $cons)) ($match i32) ($span i64) ($power i64)
           ($limit i32) ($done i32) ($kind i32) ($bounded i32))
  #@(call $require-list (local.get $original))
  #@(local.set $cursor (local.get $original))
  #@(local.set $anchor (local.get $cursor))
  #@(local.set $power (i64.const 1))
  #@(call $thread-checkpoint)
  ;; For EQL, a scalar integer needle has at most five limbs, even if a
  ;; candidate is wider (CMPABS first compares physical lengths). A ratio,
  ;; complex or wide integer needle stays on the ordinary poll-per-pair path.
  #@(local.set $bounded (i32.const 1))
  #@(if (i32.and (local.get $code) (i32.const 1))
    (then (local.set $kind (call $tag (local.get $needle)))
      (local.set $bounded (i32.eqz (i32.or
        (i32.or (i32.eq (local.get $kind) (i32.const 2)) (i32.eq (local.get $kind) (i32.const 5)))
        (i32.and (i32.eq (local.get $kind) (i32.const 1)) (i32.eqz (call $scalar-integer-p (local.get $needle)))))))))
  #@(block $done (block $invalid (result (ref null eq)) (loop $next
    (br_if $done (ref.is_null (local.get $cursor)))
    (if (i32.and (local.get $bounded) (i32.eqz (local.get $limit)))
      (then (local.set $limit (call $unit-strip-limit (i32.const 2048)))))
    (local.set $cell (br_on_cast_fail $invalid (ref null eq) (ref $cons) (local.get $cursor)))
    (local.set $done (i32.add (local.get $done) (i32.const 1)))
    (local.set $entry (struct.get $cons $car (local.get $cell)))
    (local.set $value (local.get $entry))
    (block $skip
      (if (i32.and (local.get $code) (i32.const 10))
        (then
          (br_if $skip (ref.is_null (local.get $entry)))
          (local.set $value (if (result (ref null eq)) (i32.and (local.get $code) (i32.const 8))
            (then (call $cdr (local.get $entry))) (else (call $car (local.get $entry)))))))
      (local.set $match (if (result i32) (i32.and (local.get $code) (i32.const 1))
        (then (call $eql (local.get $needle) (local.get $value)))
        (else (ref.eq (local.get $needle) (local.get $value)))))
      (if (i32.xor (local.get $match) (i32.and (i32.shr_u (local.get $code) (i32.const 2)) (i32.const 1)))
        (then
          (local.set $result (if (result (ref null eq)) (i32.and (local.get $code) (i32.const 10))
            (then (local.get $entry)) (else (local.get $cursor))))
          (br $done))))
    ;; Brent's check observes visited cursors only. Early matches share their
    ;; original tail; a miss cannot follow a stationary cycle indefinitely.
    (local.set $cursor (struct.get $cons $cdr (local.get $cell)))
    (local.set $span (i64.add (local.get $span) (i64.const 1)))
    (if (i32.eqz (ref.is_null (local.get $cursor)))
      (then
        (if (ref.eq (local.get $cursor) (local.get $anchor))
          (then (call $list-cycle-error (local.get $original))))
        (if (i64.eq (local.get $span) (local.get $power))
          (then (local.set $anchor (local.get $cursor)) (local.set $span (i64.const 0))
            (local.set $power (i64.shl (local.get $power) (i64.const 1)))))))
    (if (local.get $bounded)
      (then (if (i32.eq (local.get $done) (local.get $limit))
        (then (call $sequence-strip-complete (local.get $done) (i32.const 1))
          (local.set $limit (i32.const 0)) (local.set $done (i32.const 0)))))
      (else (call $thread-checkpoint) (local.set $done (i32.const 0))))
    (br $next))
    (unreachable))
    ;; A non-NIL cursor that failed the cast takes the checked list error.
    (drop (call $car)) (unreachable))
  #@(if (i32.and (local.get $bounded) (i32.ne (local.get $done) (i32.const 0)))
    (then (call $sequence-strip-complete (local.get $done) (i32.const 1))))
  #@(call $clear-values)
  #@(local.get $result))

;; Only $LIST-TEST-APPLY calls this internal adapter. Its selectors
;; decode the nine constants in $SEQUENCE-APPLY, so KIND and MODE lie
;; in 0..2. The separate raw native-search-list import checks CODE.
(define-runtime-function $search-list-native
    (($kind i32) ($mode i32) ($item :nullable-object) ($list :nullable-object)
     ($key :nullable-object) ($test :nullable-object) ($test-not :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object) ($result :nullable-object))
  #@(call $require-list (local.get $list))
  #@(if (i32.eqz (ref.is_null (local.get $key)))
    (then (local.set $key (call $callable (local.get $key)))))
  #@(local.set $function (call $callable
    (if (result (ref null eq)) (local.get $mode) (then (local.get $item))
      (else (if (result (ref null eq)) (ref.is_null (local.get $test-not))
        (then (local.get $test)) (else (local.get $test-not)))))))
  #@(block $general
    (br_if $general (i32.or (local.get $mode) (i32.eqz (ref.is_null (local.get $key)))))
    (if (ref.eq (local.get $function) (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'eql)) (i32.const 0)))
      (then (local.set $mode (i32.const 1)))
      (else (br_if $general (i32.eqz (ref.eq (local.get $function)
        (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'eq)) (i32.const 0)))))))
    (return_call $canonical-list-search (local.get $item) (local.get $list)
      (i32.or (local.get $mode) (i32.or (i32.shl (i32.eqz (ref.is_null (local.get $test-not))) (i32.const 2))
        (select (i32.const 8) (i32.shl (local.get $kind) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 2)))))))
  #@(call $thread-checkpoint)
  #@(local.set $result (call $search-list-cl (local.get $list) (local.get $item) (local.get $key)
    (call $int (local.get $kind)) (call $int (local.get $mode))
    (local.get $function) (call $bool (i32.eqz (ref.is_null (local.get $test-not))))))
  #@(call $clear-values)
  #@(local.get $result))

;; ADJOIN=0, SUBSETP=1, INTERSECTION=2, SET-DIFFERENCE=3, UNION=4.
;; Keys apply to both inputs; the comparison keeps list-1 first even for
;; asymmetric predicates. UNION can share list-2 without modifying it.
(defun $list-exclusive-cl ()
  (runtime-function-definition '$list-exclusive-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$list-exclusive-cl 'miricl-runtime:list-exclusive-values))))

(define-runtime-function $list-exclusive-native
    (($a :nullable-object) ($b :nullable-object) ($key :nullable-object)
     ($test :nullable-object) ($test-not :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object) ($other :nullable-object))
  #@(call $clear-values)
  #@(if (i32.and (ref.is_null (local.get $test-not)) (call $hash-test-function-id (local.get $test)))
    (then
      (drop (call $proper-sequence-length (local.get $a)))
      (drop (call $proper-sequence-length (local.get $b)))
      (if (ref.is_null (local.get $a)) (then (return (local.get $b))))
      (if (ref.is_null (local.get $b)) (then (return (local.get $a))))
      (local.set $result (call $list-set-native (i32.const 3) (local.get $a) (local.get $b)
        (local.get $key) (local.get $test) (ref.null eq)))
      (local.set $other (call $list-set-native (i32.const 3) (local.get $b) (local.get $a)
        (local.get $key) (local.get $test) (ref.null eq)))
      (return (call $reverse-onto (local.get $result) (local.get $other) (i32.const 1)))))
  ;; General predicates retain the original left/right ordered pair semantics.
  #@(local.set $result (call $list-exclusive-cl (local.get $a) (local.get $b) (local.get $key)
    (call $cons (local.get $test) (local.get $test-not))))
  #@(call $clear-values)
  #@(local.get $result))

;; Set modes 0..5 and search selectors 8 + 4 * mode + kind share two
;; required arguments and leftmost keyword binding. Validate the full
;; current APPLY list, including ignored values, before consuming it.
(define-runtime-function $list-test-apply (($args :nullable-object) ($mode i32)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($key :nullable-object)
           ($test :nullable-object) ($test-not :nullable-object) ($keyword :nullable-object)
           ($value :nullable-object) ($seen i32) ($id i32) ($unknown i32) ($offender :nullable-object) ($allow i32))
  (wat-arity 2 2147483647 #@(call $checked-apply-count (local.get $args)))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $b (call $car (call $cdr (local.get $args))))
  #@(local.set $args (call $cdr (call $cdr (local.get $args))))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $args)))
    (local.set $keyword (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
    ,(wat-fail-when #@(ref.is_null (local.get $args)) :wrong-arity :odd-keywords #@(local.get $keyword))
    (local.set $value (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
    (local.set $id (call $id (local.get $keyword)))
    ,(runtime-wat-forms
      (loop for (keyword variable) in '((:key $key) (:test $test) (:test-not $test-not) (:allow-other-keys $allow))
        for bit = 1 then (* bit 2) collect
        `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id keyword)))
          (then
            (if (i32.eqz (i32.and (local.get $seen) (i32.const ,bit)))
              (then (local.set ,variable ,(if (eq variable '$allow)
                '(i32.eqz (ref.is_null (local.get $value))) '(local.get $value)))
                (local.set $seen (i32.or (local.get $seen) (i32.const ,bit))))) (br $keys)))))
    (local.set $offender (local.get $keyword)) (local.set $unknown (i32.const 1)) (br $keys)))
  #@(if (i32.and (local.get $unknown) (i32.eqz (local.get $allow)))
    (then (call $unknown-keyword (local.get $offender))))
  ;; Both test keywords are unknown for unary searches. Suppression can
  ;; come later in the list. Never resolve a discarded designator.
  #@(if (i32.ge_u (local.get $mode) (i32.const 12))
    (then
      (if (i32.and (i32.eqz (local.get $allow))
            (i32.ne (i32.and (local.get $seen) (i32.const 6)) (i32.const 0)))
        (then (call $unknown-keyword (call $symbol
          (select (i32.const ,(runtime-symbol-id :test)) (i32.const ,(runtime-symbol-id :test-not))
            (i32.and (local.get $seen) (i32.const 2)))))))
      (return_call $search-list-native (i32.and (local.get $mode) (i32.const 3))
        (i32.shr_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 2))
        (local.get $a) (local.get $b) (local.get $key) (ref.null eq) (ref.null eq))))
  (wat-fail-when #@(i32.eq (i32.and (local.get $seen) (i32.const 6)) (i32.const 6)) :wrong-arity :conflicting-tests)
  #@(if (i32.eqz (i32.and (local.get $seen) (i32.const 2)))
    (then (local.set $test (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'eql)) (i32.const 0)))))
  #@(if (i32.and (local.get $seen) (i32.const 4))
    (then (local.set $test-not (call $callable (local.get $test-not)))))
  #@(if (i32.ge_u (local.get $mode) (i32.const 8))
    (then (return_call $search-list-native (i32.sub (local.get $mode) (i32.const 8))
      (i32.const 0) (local.get $a) (local.get $b) (local.get $key) (local.get $test) (local.get $test-not))))
  #@(return_call $list-set-native (local.get $mode) (local.get $a) (local.get $b)
    (local.get $key) (local.get $test) (local.get $test-not)))

(defun $list-set-values-cl ()
  (runtime-function-definition '$list-set-values-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$list-set-values-cl 'miricl-runtime:list-set-values))))

(define-runtime-function $list-set-native
    (($mode i32) ($a :nullable-object) ($b :nullable-object) ($key :nullable-object)
     ($test :nullable-object) ($test-not :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object) ($hash-test i32) ($key-id i32))
  #@(call $require-list (local.get $b))
  #@(if (local.get $mode) (then (call $require-list (local.get $a))))
  #@(if (i32.eqz (ref.is_null (local.get $key))) (then (local.set $key (call $callable (local.get $key)))))
  #@(if (ref.is_null (local.get $test-not))
    (then (local.set $test (call $callable (local.get $test))))
    (else (local.set $test-not (call $callable (local.get $test-not)))))
  #@(if (i32.eq (local.get $mode) (i32.const 5))
    (then (return (call $list-exclusive-native (local.get $a) (local.get $b) (local.get $key)
      (local.get $test) (local.get $test-not)))))
  ;; Function-object identity, rather than a source name, grants canonical
  ;; hash indexing. Callback-free key selection retains the existing contract.
  #@(block $selected
    (br_if $selected (i32.eqz (ref.is_null (local.get $test-not))))
    (local.set $hash-test (call $hash-test-function-id (local.get $test)))
    (if (i32.eqz (ref.is_null (local.get $key)))
      (then
        (local.set $key-id (i32.sub (call $value-n (local.get $key)) (i32.const 1)))
        ,(wat-symbol-case #@(local.get $key-id)
          ((identity car cdr char-code char-int 1+ 1-) #@(local.set $key-id (i32.const 0))))
        (if (local.get $key-id) (then (local.set $hash-test (i32.const 0)))))))
  #@(local.set $result (call $list-set-values-cl (local.get $a) (local.get $b) (local.get $key)
    (array.new_fixed $vector 5 (call $int (local.get $mode))
      (local.get $test) (local.get $test-not)
      (if (result (ref null eq)) (local.get $hash-test)
        (then (call $symbol (local.get $hash-test))) (else (ref.null eq))) (ref.null eq))))
  #@(call $clear-values)
  #@(local.get $result))

(defun $bounded-index-cl ()
  (runtime-function-definition '$bounded-index-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$bounded-index-cl 'miricl-runtime:bounded-index-value))))

(define-runtime-function $bounded-index (($x :nullable-object) ($limit i32)) (i32)
  ;; Check storage before the CL range check. Only magnitudes too large
  ;; for any legal index can reach a validation checkpoint.
  #@(call $check-integer-layout (local.get $x) (i32.const 1))
  #@(return_call $unsigned-word-value (ref.as_non_null
    (call $bounded-index-cl (local.get $x) (call $int (local.get $limit))))))

(define-runtime-function $sequence-character-kind (($function :nullable-object)) (i32)
  (:locals ($id i32))
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $function))) (then (return (i32.const 0))))
  #@(local.set $id (call $value-n (local.get $function)))
  (runtime-wat-forms
    (loop for name in '(eql char= char-equal) for kind from 1
      for id = (runtime-symbol-id name) collect
      `(if (i32.eq (local.get $id) (i32.const ,(1+ id)))
        (then (return (select (i32.const ,kind) (i32.const 0)
          (ref.eq (local.get $function) (call $canonical-builtin-function (i32.const ,id) (i32.const 0)))))))))
  #@(i32.const 0))

(define-runtime-function $sequence-character-needle (($kind i32) ($item :nullable-object)) (i32)
  (:locals ($code i32))
  #@(if (i32.and (i32.eq (local.get $kind) (i32.const 1))
                 (i32.ne (call $tag (local.get $item)) (i32.const 16)))
    (then (return (i32.const -1))))
  #@(local.set $code (call $character-code (local.get $item)))
  #@(if (i32.eq (local.get $kind) (i32.const 3))
    (then (return (call $string-upcase-code (local.get $code)))))
  #@(local.get $code))

(define-runtime-function $simple-predicate-value (($id i32) ($value :nullable-object)) (i32)
  (wat-symbol-case #@(local.get $id)
    (null #@(return (ref.is_null (local.get $value))))
    (consp #@(return (i32.eq (call $tag (local.get $value)) (i32.const 7))))
    (atom #@(return (i32.ne (call $tag (local.get $value)) (i32.const 7))))
    (listp #@(return (i32.or (ref.is_null (local.get $value)) (i32.eq (call $tag (local.get $value)) (i32.const 7)))))
    (numberp #@(return (i32.le_u (i32.sub (call $tag (local.get $value)) (i32.const 1)) (i32.const 4))))
    (integerp #@(return (i32.eq (call $tag (local.get $value)) (i32.const 1))))
    (stringp #@(return (call $stringp-native (local.get $value)))))
  #@(i32.const -1))

(defun $sequence-key-value ()
  (runtime-function-definition '$sequence-key-value
    (wat-fragment (miricl-cross:runtime-kernel-wat '$sequence-key-value 'miricl-runtime:sequence-key))))

(define-runtime-function $sequence-item-match
    (($mode i32) ($item :nullable-object) ($value :nullable-object) ($key :nullable-object)
     ($function :nullable-object) ($negate i32)) (i32)
  (:locals ($match i32))
  #@(local.set $value (call $sequence-key-value (local.get $key) (local.get $value)))
  #@(if (local.get $mode)
    (then
      (local.set $match (call $simple-predicate-value
        (i32.sub (call $value-n (local.get $function)) (i32.const 1)) (local.get $value)))
      (if (i32.ge_s (local.get $match) (i32.const 0))
        (then (return (i32.xor (local.get $match) (i32.eq (local.get $mode) (i32.const 2))))))
      (if (i32.or
            (i32.eq (call $value-n (local.get $function)) (i32.const ,(1+ (runtime-symbol-id 'oddp))))
            (i32.eq (call $value-n (local.get $function)) (i32.const ,(1+ (runtime-symbol-id 'evenp)))))
        (then (local.set $match (i32.eqz (ref.is_null (call $oddp-native (local.get $value)))))
          (if (i32.eq (call $value-n (local.get $function)) (i32.const ,(1+ (runtime-symbol-id 'evenp))))
            (then (local.set $match (i32.eqz (local.get $match))))))
        (else (local.set $match (i32.eqz (ref.is_null
          (call $callback1 (local.get $function) (local.get $value)))))))
      (return (i32.xor (local.get $match) (i32.eq (local.get $mode) (i32.const 2))))))
  #@(if (i32.eq (call $value-n (local.get $function)) (i32.const ,(1+ (runtime-symbol-id 'eql))))
    (then (local.set $match (call $eql (local.get $item) (local.get $value))))
    (else (if (i32.eq (call $value-n (local.get $function)) (i32.const ,(1+ (runtime-symbol-id 'eq))))
      (then (local.set $match (ref.eq (local.get $item) (local.get $value))))
      (else (local.set $match (i32.eqz (ref.is_null (call $callback2 (local.get $function)
        (local.get $item) (local.get $value)))))))))
  #@(i32.xor (local.get $match) (local.get $negate)))

;; COUNT=0, COUNT-IF=1, COUNT-IF-NOT=2. Forward lists use a single
;; cursor. Reverse traversal buffers only the selected range, in O(n).
(defun $count-sequence-value-cl ()
  (runtime-function-definition '$count-sequence-value-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$count-sequence-value-cl 'miricl-runtime:count-sequence-value))))

(define-runtime-function $count-sequence-native
    (($mode i32) ($item :nullable-object) ($sequence :nullable-object) ($key :nullable-object)
     ($test :nullable-object) ($test-not :nullable-object) ($start :nullable-object)
     ($end :nullable-object) ($from-end :nullable-object) ($negate i32)) (:nullable-object)
  (:locals ($string i32) ($length i32) ($i i32) ($stop i32) ($left i32) ($count i32)
           ($character-kind i32) ($needle i32)
           ($value :nullable-object) ($function :nullable-object))
  #@(local.set $string (i32.eq (call $tag (local.get $sequence)) (i32.const 10)))
  #@(local.set $length (call $proper-sequence-length (local.get $sequence)))
  #@(local.set $stop (if (result i32) (ref.is_null (local.get $end))
    (then (local.get $length)) (else (call $bounded-index (local.get $end) (local.get $length)))))
  #@(local.set $i (call $bounded-index (local.get $start) (local.get $stop)))
  #@(local.set $left (i32.sub (local.get $stop) (local.get $i)))
  #@(if (i32.eqz (ref.is_null (local.get $key))) (then (local.set $key (call $callable (local.get $key)))))
  #@(if (local.get $mode)
    (then (local.set $function (call $callable (local.get $item))))
    (else (local.set $function (call $callable (if (result (ref null eq)) (local.get $negate)
      (then (local.get $test-not)) (else (local.get $test)))))))
  #@(if (i32.and (i32.ne (local.get $left) (i32.const 0))
                 (i32.and (i32.eqz (local.get $mode)) (ref.is_null (local.get $key))))
    (then
      (local.set $character-kind (call $sequence-character-kind (local.get $function)))
      (if (local.get $character-kind)
        (then
          (call $packed-item-scan-strips (local.get $item) (local.get $sequence)
            (local.get $i) (local.get $stop)
            (i32.or (select (i32.const ,+packed-scan-fold+) (i32.const 0) (i32.eq (local.get $character-kind) (i32.const 3)))
              ,(wat-packed-scan-flags :invert '(local.get $negate)
                 :reverse '(i32.eqz (ref.is_null (local.get $from-end))) :count '(i32.const 1)))
            (i32.ne (local.get $character-kind) (i32.const 1)) (i32.const 0) (ref.null eq) (i32.const 0))
          (local.set $count) (drop)
          (if (i32.ge_s (local.get $count) (i32.const 0))
            (then (call $clear-values) (return (call $int (local.get $count)))))))))
  #@(if (i32.and (i32.ne (local.get $left) (i32.const 0)) (i32.and (local.get $string)
        (i32.and (i32.eqz (local.get $mode)) (ref.is_null (local.get $key)))))
    (then
      (if (local.get $character-kind)
        (then
          (local.set $needle (call $sequence-character-needle (local.get $character-kind) (local.get $item)))
          (local.set $count (call $sequence-character-scan
            (local.get $sequence)
            (local.get $i) (local.get $stop) (local.get $needle)
            (i32.eq (local.get $character-kind) (i32.const 3)) (local.get $negate)
            (i32.eqz (ref.is_null (local.get $from-end))) (i32.const 1)))
          (call $clear-values) (return (call $int (local.get $count)))))))
  #@(if (i32.and (ref.is_null (local.get $key)) (call $vectorp-native (local.get $sequence)))
    (then
      (call $sequence-predicate-prefix (local.get $function) (local.get $mode) (local.get $item) (local.get $sequence)
        (local.get $i) (local.get $stop) (i32.eqz (ref.is_null (local.get $from-end))) (local.get $negate)
        (i32.const 1) (i32.const 0))
      (local.set $count) (local.set $stop) (local.set $i) (drop)
      (if (i32.eq (local.get $i) (local.get $stop))
        (then (call $clear-values) (return (call $int (local.get $count)))))))
  #@(local.set $value (call $count-sequence-value-cl (local.get $item) (local.get $sequence) (local.get $function)
    (array.new_fixed $vector 5 (local.get $key) (call $int (local.get $i))
      (call $int (local.get $stop))
      (call $int (i32.or (local.get $mode) (i32.or (i32.shl (local.get $negate) (i32.const 2))
        (i32.shl (i32.eqz (ref.is_null (local.get $from-end))) (i32.const 3))))) (ref.null eq))))
  ;; A failed packed EQL or character probe leaves a negative sentinel on lists.
  #@(if (i32.gt_s (local.get $count) (i32.const 0))
    (then (local.set $value (call $int (i32.add (local.get $count)
      (i32.wrap_i64 (call $scalar-integer-value (local.get $value))))))))
  #@(call $clear-values)
  #@(local.get $value))

;; Decode the fixed-size native calling convention once per public call.
(defun list-operation-argument (n)
  `(call $car ,(loop with form = '(local.get $args) repeat n
                    do (setf form `(call $cdr ,form)) finally (return form))))

(defun $check-keyword-pairs ()
  (runtime-function-definition '$check-keyword-pairs
    (wat-fragment (miricl-cross:runtime-kernel-wat '$check-keyword-pairs 'miricl-runtime:check-keyword-pairs))))

(define-runtime-function $unknown-keyword (($key :nullable-object)) ()
  #@(if (call $symbolp (local.get $key))
    (then ,(wat-fail :wrong-arity :unknown-keyword #@(local.get $key)))
    (else ,(wat-fail :wrong-arity :invalid-keyword #@(local.get $key)))))

(define-runtime-function $keyword-result (($problem :nullable-object)) (:nullable-object)
  ;; Both binders return the offending key directly, including NIL. Never
  ;; traverse the arguments again or run a default just for a diagnostic.
  #@(if (i32.eqz (ref.is_null (local.get $problem)))
    (then
      ,(wat-fail-when #@(i32.eqz (ref.is_null (call $car (local.get $problem))))
                      :wrong-arity :odd-keywords #@(call $cdr (local.get $problem)))
      (call $unknown-keyword (call $cdr (local.get $problem)))))
  #@(ref.null eq))

(define-runtime-function $keyword-single-pair-valid-p
    (($name :nullable-object) ($allowed :nullable-object) ($allow i32)) (i32)
  #@(if (i32.eqz (call $symbolp (local.get $name))) (then (return (i32.const 0))))
  #@(if (i32.or (local.get $allow) (ref.eq (local.get $name)
        (call $symbol (i32.const ,(runtime-symbol-id :allow-other-keys)))))
    (then (return (i32.const 1))))
  #@(call $member-eq (local.get $name) (local.get $allowed)))

(define-runtime-function $check-keywords-native
    (($args :nullable-object) ($allowed :nullable-object) ($allow i32)) (:nullable-object)
  (:locals ($count i32))
  #@(local.set $count (call $checked-apply-count (local.get $args)))
  #@(call $check-apply-list (local.get $allowed))
  #@(if (ref.is_null (local.get $args)) (then (return (ref.null eq))))
  #@(if (i32.eq (local.get $count) (i32.const 2))
    (then (if (call $keyword-single-pair-valid-p (call $car (local.get $args))
                (local.get $allowed) (local.get $allow))
            (then (return (ref.null eq))))))
  #@(call $keyword-result
    (call $check-keyword-pairs (local.get $args) (local.get $allowed) (call $bool (local.get $allow)))))

;; One descriptor table and operand decoder serve the ordinary APPLY dispatcher
;; and checked fixed object adapters. Selector conversion retains the same
;; SEQUENCE-INDEX boundary in both calling conventions.
(defun list-primitive-entries ()
  (append
    '((%%output-string-expander 2 $output-string-expansion (0))
      (%%input-string-expander 2 $input-string-expansion (0))
      (%%allocate-method 3 $clos-allocate-method (0 1 2))
      (%%standard-default-initargs 2 $standard-default-initargs (0 1))
      (%%make-hash-table 1 $make-scratch-hash-table (0))
      (%%named-class 1 $named-class (0))
      (%%subtypep-integers 2 $numeric-subtypep (0 1 (:null)))
      (%%derived-type 4 $derived-type-operation ((:natural 0) 1 2 3))
      (%%string-stream 3 $string-stream-operation ((:natural 0) 1 2))
      (%%write-object 3 $write-object-native (0 1 (:truth 2)))
      (%cell 2 $property-cell (0 1))
      (%classp 1 $class-metaobject-flag (0))
      (%%condition-info 1 $condition-class (0))
      (%%eval 1 $evaluate-in-environment (0 (:null)))
      (%%apply 2 $apply (0 1))
      (%%generic-info 1 $instance-slot-storage (0))
      (%%reader-dispatch-sub 4 $read-input-action
        (0 (:constant 1) (:constant 1) (:true) (:null) (:index 1 256) (:character 2) 3)))
    (loop for (code name) in '((34 %%reader-string) (35 %%reader-dispatch) (39 %%reader-quote)
                              (40 %%reader-list) (41 %%reader-close) (44 %%reader-comma)
                              (59 %%reader-comment) (96 %%reader-backquote)) collect
      `(,name 2 $read-input-action
        (0 (:constant 1) (:constant 1) (:true) (:null) (:constant ,code) (:character 1) (:null))))
    '((%check-keys 3 $check-keywords-native (0 1 (:truth 2)))
        (%%list-copy 2 $copy-spine (0 (:index 1)))
        (%%make-list 2 $make-list-native (0 1))
        (%%pairlis 3 $pairlis-native (0 1 2))
        (%%nthcdr 2 $nthcdr-native (0 1))
        (%%list-last 2 $last-native (0 1))
        (%%list-butlast 3 $butlast-native (0 1 (:truth 2)))
        (%%tail-difference 3 $tail-difference (0 1 (:truth 2)))
        (%%list-length 1 $public-list-length (0))
        (%%vector-length 1 $checked-vector-length (0))
        (%%reverse-onto 3 $reverse-onto (0 1 (:truth 2)))
        (%%reverse-sequence 2 $reverse-sequence (0 (:truth 1)))
        (%%count-sequence 9 $count-sequence-native ((:index 0) 1 2 3 4 5 6 7 8 (:truth 5)))
        (%%oddp 1 $oddp-native (0))
        (%%string-element 4 $string-element (0 1 2 (:truth 3)))
        (%%list-set 6 $list-set-native ((:index 0) 1 2 3 4 5))
        (%%directory 2 $directory-native (0 (:truth 1)))
        (%%make-logical-path 2 $make-logical-path (0 1))
        (%%host-service 2 $host-service-object (0 1))
        (%%javascript 4 $javascript ((:index 0) 1 2 3))
        (%%javascript-pretty 4 $javascript-pretty (0 1 2 (:truth 3)))
        (%%thread 3 $thread-operation ((:index 0) 1 2))
        (%%loopback 6 $loopback ((:index 0) (:index 1) 2 (:index 3) (:index 4) 5))
        (%%calendar 3 $calendar-native ((:index 0) 1 2))
        (%%pathname-metadata 2 $pathname-metadata (0 1))
        (%%pathname-match 2 $pathname-match-native (0 1))
        (%%filesystem 3 $filesystem-native ((:index 0) 1 2))
        (%%open-file 8 $open-file-native (0 1 (:index 2) (:index 3) (:index 4) 5 (:index 6) (:truth 7)))
        (%%structure-access 5 $structure-access (0 1 2 3 (:truth 4)))
        (%%structure-copy 1 $structure-copy (0))
        (%%structure-make 3 $structure-make (0 1 2))
        (%%typed-structure-p 2 $typed-structure-p (0 1))
        (%%structure-function 4 $direct-function (0 1 2 (:index 3)))
        (%%incf-expander 2 $modifier-expansion (0 1 (:constant 0)))
        (%%decf-expander 2 $modifier-expansion (0 1 (:constant 1)))
        (%%when-expander 2 $conditional-expansion (0 (:constant 0)))
        (%%unless-expander 2 $conditional-expansion (0 (:constant 1)))
        (%%cond-expander 2 $conditional-expansion (0 (:constant 2)))
        (%%case-expander 2 $case-expansion (0 (:constant 0)))
        (%%typecase-expander 2 $case-expansion (0 (:constant 1)))
        (%%ecase-expander 2 $case-expansion (0 (:constant 2)))
        (%%etypecase-expander 2 $case-expansion (0 (:constant 3)))
        (%%ccase-expander 2 $case-expansion (0 (:constant 4)))
        (%%ctypecase-expander 2 $case-expansion (0 (:constant 5)))
        (%%psetf-expander 2 $parallel-place-expansion (0 1 (:constant 0)))
        (%%rotatef-expander 2 $parallel-place-expansion (0 1 (:constant 1)))
        (%%shiftf-expander 2 $parallel-place-expansion (0 1 (:constant 2)))
        (%%multiple-value-setq-expander 2 $parallel-place-expansion (0 1 (:constant 3)))
        (%%remf-expander 2 $parallel-place-expansion (0 1 (:constant 4)))
        (%%pushnew-expander 2 $parallel-place-expansion (0 1 (:constant 5)))
        (%%hash-iterator-state 1 $hash-iterator-state (0))
        (%%hash-iterator-next 1 $hash-iterator-next (0))
        (%%package-iterator-state 2 $package-iterator-state (0 (:index 1)))
        (%%package-iterator-next 1 $package-iterator-next (0))
        (%%package-symbol-list 2 $package-symbol-list (0 (:index 1)))
        (%%constant-macro-function 1 $constant-macro-function (0))
        (%%formatter-function 1 $formatter-function (0))
        (%%formatter-expander 2 $formatter-expansion (0))
        (%%pretty-start 4 $pretty-start (0 1 2 (:truth 3)))
        (%%pretty-event 4 $pretty-event (0 (:index 1) 2 3))
        (%%pretty-finish 1 $pretty-finish (0))
        (%%pretty-call 2 $pretty-call (0 1))
        (%%pretty-reference 3 $pretty-reference (0 1 (:index 2)))
        (%%print-structure 2 $print-structure-default (0 1))
        (%%pretty-next 2 $pretty-next (0 1))
        (%%pretty-list-body 4 $pretty-list-body (0 1 (:index 2) 3))
        (%%object-identity 1 $object-identity (0))
        (%%format-logical-body 3 $format-logical-body (0 1 2))
        (%%hash-register-test 3 $hash-register-test (0 1 2))
        (%%hash-table-descriptor 1 $hash-table-descriptor (0))
        (%%hash-table-load-shell 3 $hash-table-load-shell (0 1 2))
        (%%hash-table-load-descriptor 5 $hash-table-load-descriptor (0 1 2 3 4))
        (%%fasl-builtin-function-code 1 $fasl-builtin-function-code (0))
        (%%fasl-builtin-function 1 $fasl-builtin-function (0))
        (%%function-name-symbol 1 $function-name-symbol (0))
        (%%check-definition 1 $check-definition (0))
        (%%package-locked-p 1 $package-locked-p (0))
        (%%function-documentation 3 $function-documentation (0 1 (:truth 2)))
        (%%psetq-expander 2 $psetq-expansion (0 1))
        (%prog-expansion 3 $prog-expansion (0 1 2))
        (%%do-expander 2 $do-expansion (0 (:constant 0)))
        (%%do*-expander 2 $do-expansion (0 (:constant 1)))
        (%iteration-expansion 5 $iteration-expansion (0 1 2 3 4))
        (%%define-symbol-macro 2 $define-symbol-macro (0 1))
        (%%setf-expander 4 $setf-expander-access (1 2 3 (:truth 0)))
        (%%loop-expander 2 $loop-expansion (0))
        (%%logical-expander 2 $logical-expansion (0))
        (%%property-list-edit 4 $property-list-edit-values (0 1 2 (:truth 3)))
        (%%remove-sequence 12 $remove-sequence-native ((:index 0) 1 2 3 4 5 (:truth 6) 7 8 (:truth 9) 10 (:truth 11) (:null) (:constant 0)))
        (%%find-sequence 11 $find-sequence-native ((:index 0) 1 2 3 4 5 (:truth 6) 7 8 (:truth 9) (:truth 10)))
        (%%fresh-line 1 $fresh-line-native (0))
        (%%check-generic-arity 2 $check-generic-arity (0 1))
        (%%generic-discriminator 2 $generic-discriminator (0 1))
        (%%define-condition 1 $define-condition (0 (:null)))
        (%%dispatch-eql-key 2 $dispatch-eql-key (0 1))
        (%pop-arg 2 $pop-argument (0 1))
        (%%argument-box 3 $argument-box (0 (:index 1) 2 (:null)))
        (%%pattern-arguments 4 $argument-box (0 (:index 1) 2 3))
        (%list-eq 2 $list-eq (0 1))
        (%nth 2 $method-context-element (0 1))
        (%%find-method 3 $find-method-list (0 1 2))
        (%make-argument-context 1 $argument-context (0))
        (%argument-context-p 1 $argument-context-p (0))
        (%context-argument 2 $context-argument (0 1))
        (%context-present 2 $context-present (0 1))
        (%context-rest 2 $context-rest (0 1))
        (%context-keyword-present 3 $context-keyword-present (0 1 2))
        (%context-keyword-argument 3 $context-keyword-argument (0 1 2))
        (%context-invoke-method 5 $context-invoke-method (0 1 2 3 4 (:constant 0)))
        (%context-invoke-without-next 3 $context-invoke-method (0 1 (:null) 2 (:null) (:constant 1)))
        (%apply-effective 2 $effective-apply (0 1))
        (%call-next 2 $call-next (0 1))
        (miricl-runtime:packet-length 1 $native-packet-length-cl (0))
        (miricl-runtime:packet-ref 2 $native-packet-ref-cl (0 1))
        (%invoke-method 5 $invoke-method (0 1 2 3 4 (:constant 0)))
        (%invoke-method-without-next 3 $invoke-method (0 1 (:null) 2 (:null) (:constant 1)))
        (%ensure-layout 1 $ensure-instance-layout (0))
        (%%property-method 2 $direct-function (0 (:null) 1 (:constant 3)))
        (%%property-effective 4 $property-effective (0 1 2 3))
        (%%values-expander 2 $values-expansion (0))
        (%%condition-method 4 $direct-function (0 1 2 (:index 3)))
        (%find-slot 2 $find-instance-slot (0 1))
        (%%slot-operation 4 $instance-slot-operation ((:index 0) 1 2 3))
        (%%restore-saved-slots 4 $restore-saved-slots (0 1 2 3))
        (%%builtin-macro 2 $direct-function (1 0 (:null) (:constant 7)))
        (%%define-constant 2 $define-constant (0 1))
        (%%define-package 2 $defpackage (0 1))
        (%%copy-list 1 $copy-spine (0 (:constant 0)))
        (%%slot-value 2 $instance-slot-operation ((:constant 0) 0 1 (:null)))
        (%%set-slot-value 3 $instance-slot-operation ((:constant 1) 1 2 0))
        (%%slot-boundp 2 $instance-slot-operation ((:constant 2) 0 1 (:null)))
        (%%slot-exists-p 2 $instance-slot-operation ((:constant 3) 0 1 (:null)))
        (%%slot-makunbound 2 $instance-slot-operation ((:constant 4) 0 1 (:null)))
        (%%optimize-debug-level 2 $optimize-debug-level (0 1))
        (%%compiler-list-length 2 $checked-compiler-list-length (0 1))
        (%%clos-list-snapshot 2 $clos-list-snapshot (0 (:truth 1)))
        (%%nth 2 $public-nth-cl (0 1))
        (%%simple-string-flags 2 $simple-string-flags (0 1)))))

(defun list-primitive-operand-wat (operand argument)
  (if (integerp operand) (funcall argument operand)
      (ecase (car operand)
        (:null '(ref.null eq))
        (:true '(call $symbol (i32.const 1)))
        (:constant `(i32.const ,(second operand)))
        (:index (let ((value `(call $sequence-index ,(funcall argument (second operand)))))
                  (if (third operand) `(i32.add (i32.const ,(third operand)) ,value) value)))
        (:natural `(call $natural-count ,(funcall argument (second operand))))
        (:character `(call $character-code ,(funcall argument (second operand))))
        (:truth `(i32.eqz (ref.is_null ,(funcall argument (second operand))))))))

(defun list-primitive-fixed-call-wat (name arguments)
  (destructuring-bind (primitive arity function operands)
      (assoc name (list-primitive-entries))
    (declare (ignore primitive))
    (assert (= arity (length arguments)))
    (wat-string `(call ,function
      ,@(mapcar (lambda (operand)
                  (list-primitive-operand-wat operand
                    (lambda (index) `(local.get ,(nth index arguments)))))
                operands)))))

(defun javascript-short-primitive-entries ()
  ;; Optional and variadic operations have their own list adapters.
  ;; The short list reader needs a first slot.
  (loop for (name primitive operation minimum maximum) in *native-javascript-functions*
        when (and (eql minimum maximum) (plusp minimum))
          collect (list primitive minimum '$javascript
                    (cons (list :constant operation)
                      (ecase minimum
                        (1 '(0 (:null) (:null)))
                        (2 '(0 1 (:null)))
                        (3 (if (consp name) '(1 2 0) '(0 1 2))))))))

(defun short-primitive-entries ()
  ;; Sealed kernel imports cover a few additional bootstrap operations. Keep
  ;; that registry independent of the public, checked calling convention.
  (let ((entries (remove-if (lambda (entry) (> (second entry) 4))
                            (list-primitive-entries))))
    (append entries
      (javascript-short-primitive-entries)
      (loop for (name arity target) in (native-fixed-primitive-entries)
            unless (assoc name entries) collect
              (list name arity target (loop for i below arity collect i))))))

(defun primitive-live-list-reads-p (entry)
  ;; A checked conversion may service or call Lisp before a subsequent
  ;; operand read. Preserve those read points on a caller-owned APPLY list.
  (loop for (operand . later) on (fourth entry)
        thereis (and (consp operand) (member (car operand) '(:index :natural :character))
                     (some (lambda (item) (or (integerp item)
                              (member (car item) '(:index :natural :character :truth)))) later))))

(define-runtime-function $short-primitive-layout (($op i32)) (i32)
  ;; Low three bits carry the arity. Bit 3 keeps a list caller on its
  ;; interleaved read/conversion adapter. Unsupported operations return -1.
  (let ((layouts (loop for entry in (short-primitive-entries) collect
                   (cons (clos-primitive-op (first entry))
                         (+ (second entry) (if (primitive-live-list-reads-p entry) 8 0))))))
    (wat-integer-dispatch '(local.get $op)
      (loop for layout in (remove-duplicates (mapcar #'cdr layouts)) collect
        (cons (loop for (op . value) in layouts when (= value layout) collect op)
              (wat-fragment #@(return (i32.const ,layout)))))))
  #@(i32.const -1))

;; Only callers which established the exact arity of OP enter here. The
;; operand recipes are shared with the public argument-list convention.
(define-runtime-function $short-primitive-invoke
    (($op i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  (wat-integer-dispatch '(local.get $op)
    (loop for (name nil function operands) in (short-primitive-entries) collect
      (cons (list (clos-primitive-op name))
        (wat-fragment (wat-string
          `(return_call ,function
             ,@(loop for operand in operands collect
                 (list-primitive-operand-wat operand
                   (lambda (index) `(local.get ,(nth index '($a $b $c $d))))))))))))
  #@(unreachable))

(define-runtime-function $list-copy-fixed
    (($x :nullable-object) ($mode :nullable-object)) (:nullable-object)
  (list-primitive-fixed-call-wat '%%list-copy '($x $mode)))

(define-runtime-function $slot-operation-fixed
    (($mode :nullable-object) ($object :nullable-object)
     ($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (list-primitive-fixed-call-wat '%%slot-operation '($mode $object $name $value)))

(define-runtime-function $copy-list-native (($x :nullable-object)) (:nullable-object)
  (list-primitive-fixed-call-wat '%%copy-list '($x)))

(define-runtime-function $slot-value-native
    (($object :nullable-object) ($name :nullable-object)) (:nullable-object)
  (list-primitive-fixed-call-wat '%%slot-value '($object $name)))

(define-runtime-function $list-primitive (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($arity i32) ($cell (ref $cons)) ($a :nullable-object)
           ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
  #@(local.set $arity (call $short-primitive-layout (local.get $op)))
  #@(if (i32.lt_u (local.get $arity) (i32.const 5))
    (then
      ;; LENGTH validates the entire original list, including dotted tails and
      ;; cycles. No service occurs between this proof and the bounded reads.
      (call $arity (local.get $args) (local.get $arity) (local.get $arity))
      (block $read
        ,@(loop for arg in '($a $b $c $d) append
            `((local.set $cell (ref.cast (ref $cons) (local.get $args)))
              (local.set ,arg (struct.get $cons $car (local.get $cell)))
              ,@(unless (eq arg '$d)
                  '((local.set $args (struct.get $cons $cdr (local.get $cell)))
                    (br_if $read (ref.is_null (local.get $args))))))))
      (return_call $short-primitive-invoke (local.get $op)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%proclaim-variable)))
    (then ,(wat-arity 1)
      (call $check-variable (call $car (local.get $args)))
      (call $proclaim-special (call $car (local.get $args)))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%sequence-construction)))
    (then (return (call $sequence-construction-primitive (local.get $args)))))
  ;; Share the existing compact integer dispatcher with symbol cases. Each
  ;; adapter retains its checked boundary and evaluates its arguments in order.
  (wat-integer-dispatch (runtime-wat-sequence #@(local.get $op))
    (loop for entry in (list-primitive-entries) for (name arity function arguments) = entry
      when (or (> arity 4) (primitive-live-list-reads-p entry))
      collect (cons (list (clos-primitive-op name))
        (runtime-wat-sequence (wat-arity arity)
          ;; These CLOS operations load their second argument before the
          ;; selector conversion, then read the remaining list after it.
          (if (member name '(%%derived-type %%string-stream))
              #@(local.set $b ,(list-operation-argument 1)) "")
          (wat-string `(return (call ,function
            ,@(mapcar (lambda (argument)
                        (list-primitive-operand-wat argument
                          (lambda (i)
                            (if (and (= i 1) (member name '(%%derived-type %%string-stream)))
                                '(local.get $b) (list-operation-argument i)))))
                      arguments))))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%storage-state)))
    (then ,(wat-arity 0)
      (return (call $three-values
        (call $uint64 (i64.shl (i64.extend_i32_u (memory.size)) (i64.const 16)))
        (call $int (global.get $next-symbol))
        (call $int (call $length (global.get $packages)))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%package-documentation)))
    (then ,(wat-arity 3)
      (if (i32.ne (call $tag ,(list-operation-argument 0)) (i32.const ,(runtime-object-tag :package)))
        (then (call $list-type-error ,(list-operation-argument 0) (i32.const ,(runtime-symbol-id 'package)))))
      (if (i32.eqz (ref.is_null ,(list-operation-argument 2)))
        (then
          (struct.set $obj $c (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) ,(list-operation-argument 0)))) ,(list-operation-argument 1))
          (return ,(list-operation-argument 1))))
      (return (struct.get $obj $c (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) ,(list-operation-argument 0))))))))
  (wat-fail :unsupported)
  #@(ref.null eq))

(define-runtime-section list-operations-runtime-wat ()
  ($check-apply-list) ($checked-property-cell) ($checked-spine-count) ($checked-apply-count) ($checked-apply-tail)
  ($validate-apply-tail) ($check-apply-arguments) ($list-star-cl) ($list-star-native) ($argument-box)
  ($pop-argument-cl) ($pop-argument) ($list-eq) ($find-method-list)
  ($check-generic-arguments) ($check-generic-arity) ($check-remaining-arity)
  ($check-keyword-pairs) ($unknown-keyword) ($keyword-result) ($keyword-single-pair-valid-p) ($check-keywords-native)
  ($list-type-error) ($require-list-cl) ($require-list) ($unsigned-word-value) ($natural-count-cl) ($natural-count)
  ($copy-list-spine) ($copy-alist-spine) ($copy-tree-value-cl) ($copy-spine)
  ($clos-copy-spine) ($copy-checked-spine) ($clos-list-snapshot)
  ($reverse-copy-onto) ($reverse-mutate-onto) ($reverse-onto) ($reverse-sequence)
  ($make-list-bounded) ($make-list-native) ($list-tail-span) ($list-cycle-error) ($list-advance) ($nthcdr-native) ($public-nth-cl) ($list-last-region) ($last-native)
  ($butlast-native)
  ($copy-before-tail) ($tail-member-p) ($tail-difference)
  ($list-length-native) ($public-list-length) ($checked-compiler-list-length) ($pair-lists-onto) ($pairlis-native) ($callable) ($mapping-argument-cl) ($mapping-argument) ($mapping-scalar-kind) ($mapping-scalar-unary) ($mapping-scalar-binary) ($map-lists-cl) ($map-unary-list-cl) ($map-one-list) ($map-lists-native) ($map-sequence-result-cl) ($try-packed-map) ($map-sequences-native) ($mapping-apply) ($map-into-apply) ($bounded-index-cl) ($bounded-index)
  ($short-primitive-layout) ($short-primitive-invoke)
  ($sequence-character-kind) ($sequence-character-needle) ($simple-predicate-value) ($sequence-key-value) ($sequence-item-match)
  ($search-list-cl) ($canonical-list-search) ($native-search-list) ($search-list-native) ($list-exclusive-cl) ($list-exclusive-native) ($list-test-apply) ($list-set-values-cl) ($list-set-native) ($count-sequence-value-cl) ($count-sequence-native) ($list-copy-fixed) ($slot-operation-fixed) ($copy-list-native) ($slot-value-native) ($list-primitive))
