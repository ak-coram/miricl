;;;; Cons cells and list traversal.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $cons
    (($a :nullable-object) ($b :nullable-object))
    (:object)
  #@(struct.new $cons (i32.const 0) (local.get $a) (local.get $b)))

(define-runtime-function $cons2
    (($a :nullable-object) ($b :nullable-object) ($tail :nullable-object)) (:object)
  #@(call $cons (local.get $a) (call $cons (local.get $b) (local.get $tail))))

(define-runtime-function $car
    (($x :nullable-object))
    (:nullable-object)
  #@(if (ref.is_null (local.get $x)) (then (return (ref.null eq))))
  #@(if (i32.eqz (call $checked-consp (local.get $x)))
    (then (call $type-fail (local.get $x) (call $symbol (i32.const ,(runtime-symbol-id 'list)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(struct.get $cons $car (ref.cast (ref $cons) (local.get $x))))

(define-runtime-function $cdr
    (($x :nullable-object))
    (:nullable-object)
  #@(if (ref.is_null (local.get $x)) (then (return (ref.null eq))))
  #@(if (i32.eqz (call $checked-consp (local.get $x)))
    (then (call $type-fail (local.get $x) (call $symbol (i32.const ,(runtime-symbol-id 'list)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(struct.get $cons $cdr (ref.cast (ref $cons) (local.get $x))))

;; A non-null tail in a proper-list walk has a stronger obligation than
;; an arbitrary CDR argument. Keep the rejected tail as TYPE-ERROR-DATUM.
(define-runtime-function $proper-tail-cdr (($x :nullable-object)) (:nullable-object)
  #@(if (i32.eqz (call $checked-consp (local.get $x)))
    (then (call $type-fail-detail (local.get $x) (call $symbol (i32.const ,(runtime-symbol-id 'list)))
      (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :dotted-list))))
  #@(struct.get $cons $cdr (ref.cast (ref $cons) (local.get $x))))

;; Checked proper-list count for internal argument spines. Keep the original
;; raw ABI while rejecting dotted and cyclic input before unchecked callers.
(define-runtime-function $length (($list :nullable-object)) (i32)
  (:locals ($fast :nullable-object) ($slow :nullable-object) ($count i32))
  #@(local.set $fast (local.get $list)) #@(local.set $slow (local.get $list))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $fast)))
    (local.set $fast (call $proper-tail-cdr (local.get $fast)))
    (local.set $count (i32.add (local.get $count) (i32.const 1)))
    (br_if $done (ref.is_null (local.get $fast)))
    (local.set $fast (call $proper-tail-cdr (local.get $fast)))
    ;; FAST has already checked every cell traversed by SLOW.
    (local.set $slow (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $slow))))
    (local.set $count (i32.add (local.get $count) (i32.const 1)))
    (if (ref.eq (local.get $fast) (local.get $slow)) (then (call $list-cycle-error (local.get $list))))
    (br $next)))
  #@(local.get $count))

(define-runtime-function $arity
    (($args :nullable-object) ($min i32) ($max i32))
    ()
  #@(return_call $arity-count (call $length (local.get $args)) (local.get $min) (local.get $max)))

;; Reuse a checked count only while the spine is unchanged and no callback or
;; checkpoint has run. This worker does not validate a public argument list.
(define-runtime-function $arity-count
    (($n i32) ($min i32) ($max i32))
    ()
  #@(if (i32.or (i32.lt_u (local.get $n) (local.get $min)) (i32.gt_u (local.get $n) (local.get $max)))
    (then (return_call $arity-error (local.get $n) (local.get $min) (local.get $max) (ref.null eq)))))

(define-runtime-function $arity-error
    (($n i32) ($min i32) ($max i32) ($path :nullable-object)) ()
  (:locals ($condition :nullable-object))
  #@(local.set $condition (call $make-condition (call $symbol (i32.const ,(runtime-symbol-id 'program-error)))
    (call $cons2 ,(clos-library-reference :arity)
      (call $cons2 (call $int (local.get $n)) (call $int (local.get $min))
        (call $cons (call $int (local.get $max)) (ref.null eq))) (ref.null eq))))
  #@(struct.set $obj $n (ref.cast (ref $obj) (local.get $condition)) (i32.const ,(runtime-error-code :wrong-arity)))
  #@(if (i32.eqz (ref.is_null (local.get $path)))
    (then (call $put-condition-slot (local.get $condition) ,(clos-library-reference :pattern-path) (local.get $path))))
  #@(call $signal-condition (local.get $condition))
  #@(return_call $debug-condition (local.get $condition)))

;; Fixed native entries know the count before there is an argument spine.
;; The scalar import never authorizes an unchecked call or a packet read.
(define-runtime-function $native-arity-count (($n i32) ($min i32) ($max i32)) ()
  (:export-raw "native-arity-count")
  (wat-fail-when #@(i32.or (i32.lt_s (i32.or (local.get $n) (local.get $max)) (i32.const 0))
                           (i32.gt_u (local.get $min) (local.get $max))) :malformed-form :arity-range)
  #@(return_call $arity-count (local.get $n) (local.get $min) (local.get $max)))

;; Shared exact checks avoid repeating two constant operands at every call.
;; LENGTH retains the same dotted-list validation as the general checker.
(define-runtime-function $arity0 (($args :nullable-object)) ()
  #@(return_call $arity (local.get $args) (i32.const 0) (i32.const 0)))
(define-runtime-function $arity1 (($args :nullable-object)) ()
  #@(return_call $arity (local.get $args) (i32.const 1) (i32.const 1)))
(define-runtime-function $arity2 (($args :nullable-object)) ()
  (:locals ($tail :nullable-object))
  ;; Ending at NIL after two checked cons cells proves the common successful
  ;; shape without a count or cycle cursor. On every miss, LENGTH still sees
  ;; the original input, preserving dotted/cyclic errors before arity errors.
  #@(block $slow
    (br_if $slow (i32.ne (call $tag (local.get $args)) (i32.const 7)))
    (local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $args))))
    (br_if $slow (i32.ne (call $tag (local.get $tail)) (i32.const 7)))
    (if (ref.is_null (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
      (then (return))))
  #@(return_call $arity (local.get $args) (i32.const 2) (i32.const 2)))
(define-runtime-function $arity3 (($args :nullable-object)) ()
  #@(return_call $arity (local.get $args) (i32.const 3) (i32.const 3)))

(define-runtime-function $list-accessor-code (($id i32)) (i32)
  ;; The low bit selects the first traversal step (A=0/D=1), and the
  ;; highest set bit terminates it. Preserve established bootstrap IDs.
  (runtime-wat-forms
    (loop for (first last base) in '((caar cddr 4) (caaar cdddr 8)) collect
      `(if (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id first)))
                     (i32.const ,(- (runtime-symbol-id last) (runtime-symbol-id first))))
        (then (return (i32.add (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id first))) (i32.const ,base)))))))
  #@(if (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'first))) (i32.const 4))
    (then (return (i32.sub (i32.shl (i32.const 3)
      (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'first)))) (i32.const 1)))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'rest))) (then (return (i32.const 3))))
  #@(if (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'sixth))) (i32.const 4))
    (then (return (i32.sub (i32.shl (i32.const 96)
      (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'sixth)))) (i32.const 1)))))
  #@(if (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'cadddr))) (i32.const 1))
    (then (return (i32.add (i32.const 23)
      (i32.shl (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'cadddr))) (i32.const 3))))))
  #@(local.set $id (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'caaaar))))
  #@(if (i32.lt_u (local.get $id) (i32.const 14))
    (then (return (i32.add (i32.const 16) (i32.add (local.get $id) (i32.div_u (local.get $id) (i32.const 7)))))))
  #@(i32.const 0))

;; Builtin IDs give at most ten steps. The checked raw entry admits at
;; most thirty. A reader consumes all selectors down to the terminator 1.
;; A writer leaves one selector (2 or 3) for the checked terminal store.
(define-runtime-function $list-accessor
    (($x :nullable-object) ($code i32) ($write i32) ($value :nullable-object)) (:nullable-object)
  (:locals ($cell (ref $cons)) ($limit i32))
  #@(local.set $limit (select (i32.const 3) (i32.const 1) (local.get $write)))
  #@(block $done
    (block $atom (result (ref null eq))
      (loop $step
        (br_if $done (i32.le_u (local.get $code) (local.get $limit)))
        (local.set $cell (br_on_cast_fail $atom (ref null eq) (ref $cons) (local.get $x)))
        (local.set $x (if (result (ref null eq)) (i32.and (local.get $code) (i32.const 1))
          (then (struct.get $cons $cdr (local.get $cell)))
          (else (struct.get $cons $car (local.get $cell)))))
        (local.set $code (i32.shr_u (local.get $code) (i32.const 1)))
        (br $step))
      (unreachable))
    ;; CAR and CDR both reject invalid input and leave NIL unchanged.
    (local.set $x (call $car)))
  #@(if (i32.eqz (local.get $write)) (then (return (local.get $x))))
  ;; Only an existing cons has a writable component. Reject private
  ;; values before constructing the same TYPE-ERROR as ERROR would.
  #@(block $invalid (result (ref null eq))
    (local.set $cell (br_on_cast_fail $invalid (ref null eq) (ref $cons) (local.get $x)))
    (if (i32.eq (local.get $code) (i32.const 2))
      (then (struct.set $cons $car (local.get $cell) (local.get $value)))
      (else (struct.set $cons $cdr (local.get $cell) (local.get $value))))
    (return (local.get $value)))
  #@(call $type-fail (call $checked-vector-value)
    (call $symbol (i32.const ,(runtime-symbol-id 'cons))) (i32.const ,(runtime-error-code :condition)))
  #@(unreachable))

(define-runtime-function $checked-list-path-root (($object externref) ($code i32)) (:nullable-object)
  (:locals ($x :nullable-object))
  ;; A physical cons or NIL is already a Lisp value. Other inputs require
  ;; full admission before the code check. Read no fields before service.
  #@(local.set $x (block $valid (result (ref null eq))
    (br_on_cast $valid (ref null any) (ref null $cons) (any.convert_extern (local.get $object)))
    (call $checked-vector-value)))
  #@(if (i32.lt_s (local.get $code) (i32.const 2))
    (then (call $type-fail (call $int (local.get $code))
      (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id 'integer)))
        (call $int (i32.const 2))
        (call $cons (call $int (i32.const 2147483647)) (ref.null eq)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(local.get $x))

(define-runtime-function $native-list-path (($object externref) ($code i32)) (externref)
  (:export-raw "native-list-path")
  #@(call $list-accessor (call $checked-list-path-root (local.get $object) (local.get $code))
    (local.get $code) (i32.const 0) (ref.null eq))
  #@(call $clear-values)
  #@(extern.convert_any))

(define-runtime-function $native-set-list-path
    (($value externref) ($object externref) ($code i32)) (externref)
  (:export-raw "native-set-list-path")
  (:locals ($new :nullable-object))
  ;; The value-first ABI matches a SETF writer. HIR evaluates place operands
  ;; and the new value before loading these already computed operands.
  #@(local.set $new (call $native-checked-value (local.get $value)))
  #@(call $list-accessor (call $checked-list-path-root (local.get $object) (local.get $code))
    (local.get $code) (i32.const 1) (local.get $new))
  #@(call $clear-values)
  #@(extern.convert_any))

(define-runtime-section list-runtime-wat ()
  ($cons) ($cons2)
  ($car)
  ($cdr)
  ($proper-tail-cdr)
  ($length)
  ($arity) ($arity-count) ($arity-error) ($native-arity-count) ($arity0) ($arity1) ($arity2) ($arity3)
  ($list-accessor-code) ($list-accessor)
  ($checked-list-path-root) ($native-list-path) ($native-set-list-path))

(defun $member-eq ()
  (runtime-function-definition '$member-eq
    (wat-fragment (miricl-cross:runtime-kernel-wat '$member-eq 'miricl-runtime:member-eq :result :truth))))

(defun $remove-eq ()
  (runtime-function-definition '$remove-eq
    (wat-fragment (miricl-cross:runtime-kernel-wat '$remove-eq 'miricl-runtime:remove-first-eq))))

(defun $as-list ()
  (runtime-function-definition '$as-list
    (wat-fragment (miricl-cross:runtime-kernel-wat '$as-list 'miricl-runtime:ensure-list))))

(define-runtime-section list-utilities-runtime-wat ()
  ($member-eq)
  ($remove-eq)
  ($as-list))
