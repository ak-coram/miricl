;;;; Guest package tables, visibility, and package operations.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Package: n identity, a (name . nicknames), b present entries,
;; c metadata (n present count, a use-list, b shadowing symbols, c documentation).
;; Entry: n 1 internal/2 external, a symbol (possibly NIL), c bucket link.
;; Keep the enumeration list while indexing names for reader/INTERN lookups.

(define-runtime-function $active-package
    ()
    (:nullable-object)
  #@(if (i32.eqz (call $boundp (call $symbol (i32.const ,(runtime-symbol-id '*package*)))))
      (then (global.set $unbound-symbol (i32.const ,(runtime-symbol-id '*package*))) ,(wat-fail :unbound-variable)))
  #@(if (result (ref null eq)) (ref.is_null (global.get $dynamic-package))
      (then (global.get $current-package))
      (else (call $cell-value (call $car (global.get $dynamic-package))))))

(define-runtime-function $set-current-package
    (($p :nullable-object))
    ()
  #@(if (ref.is_null (global.get $dynamic-package)) (then (global.set $current-package (local.get $p)) (global.set $package-bound (i32.const 1)))
      (else (call $store-cell (call $car (global.get $dynamic-package)) (i32.const 0) (local.get $p)))))

(define-runtime-function $activate-bindings
    (($env :nullable-object) ($stop :nullable-object))
    ()
  (:locals ($binding :nullable-object))
  #@(if (ref.eq (local.get $env) (local.get $stop)) (then (return)))
  #@(call $activate-bindings (call $cdr (local.get $env)) (local.get $stop))
  #@(local.set $binding (call $car (local.get $env)))
  #@(if (i32.eqz (ref.is_null (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding)))))
      (then (global.set $dynamic-variables (call $cons (local.get $binding) (global.get $dynamic-variables)))))
  #@(if (i32.eq (call $value-n (local.get $binding)) (i32.const ,(runtime-symbol-id '*package*)))
      (then (drop (call $require-package (call $binding-value (local.get $binding))))
            (global.set $dynamic-package (call $cons (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))) (global.get $dynamic-package))))))

(define-runtime-function $unwind
    ()
    ()
  (:export "unwind")
  #@(global.set $diagnostic-input (ref.null $diagnostic-input))
  #@(global.set $diagnostic-request (ref.null $vector))
  #@(global.set $diagnostic-eval (ref.null eq))
  #@(global.set $diagnostic-expansion (ref.null eq))
  #@(global.set $diagnostic-busy (i32.const 0))
  #@(global.set $debug-frames (ref.null eq))
  #@(global.set $debug-evaluating (i32.const 0))
  #@(global.set $debug-internal (i32.const 0))
  #@(global.set $debug-depth (i32.const 0))
  #@(global.set $debug-step-depth (i32.const -1))
  #@(global.set $backtrace-depth (i32.const 0))
  #@(array.fill $objects (global.get $backtrace-frames) (i32.const 0) (ref.null eq)
    (array.len (global.get $backtrace-frames)))
  #@(global.set $javascript-depth (i32.const 0))
  #@(global.set $thread-mask (i32.const 0))
  #@(global.set $derived-type-environment (ref.null eq))
  #@(global.set $dynamic-package (ref.null eq))
  #@(global.set $dynamic-variables (ref.null eq))
  #@(call $clear-binding-cache)
  #@(global.set $native-environment-cache (ref.null $native-context))
  #@(global.set $format-base (i32.const 0))
  #@(global.set $format-column (i32.const 0))
  #@(global.set $format-stream (ref.null eq))
  #@(global.set $format-list-stream (ref.null eq))
  #@(global.set $format-list-state (ref.null eq))
  #@(global.set $source-labels (ref.null eq))
  #@(global.set $reader-stream (ref.null eq))
  #@(global.set $reader-readtable (ref.null eq))
  #@(global.set $reader-standard-syntax (i32.const 1))
  #@(global.set $reader-object-present (i32.const 1))
  #@(global.set $source-end (if (result i32) (ref.is_null (global.get $source)) (then (i32.const 0))
    (else (call $array-sequence-length (global.get $source)))))
  #@(global.set $method-print-depth (i32.const 0))
  #@(global.set $circle-phase (i32.const 0))
  #@(global.set $circle-label (i32.const 0))
  #@(global.set $circle-table (ref.null eq))
  #@(global.set $circle-stream (ref.null eq))
  (runtime-wat-forms (loop for name in '($handlers $restarts $restart-associations $catches $targets $transfer-target $transfer-values)
                         collect `(global.set ,name (ref.null eq)))))

(define-runtime-function $package-by-id
    (($id i32))
    (:nullable-object)
  (:locals ($list :nullable-object)
           ($p :nullable-object))
  #@(local.set $list (global.get $packages))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $list)))
    (local.set $p (call $car (local.get $list)))
    (if (i32.eq (call $value-n (local.get $p)) (local.get $id)) (then (return (local.get $p))))
    (local.set $list (call $cdr (local.get $list))) (br $next)))
  (wat-fail :invalid-package)
  #@(ref.null eq))

(defun $find-global-package-name-cl ()
  (runtime-function-definition '$find-global-package-name-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$find-global-package-name-cl
      'miricl-runtime:find-global-package-name
      :fixed-callbacks '((2 %%package-node-ref))))))

(define-runtime-function $find-global-package (($name :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  #@(if (i32.eq (call $tag (local.get $name)) (i32.const 12)) (then (return (local.get $name))))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $name (call $string-contents (call $string-designator (local.get $name))))
  #@(local.set $result (call $find-global-package-name-cl (local.get $name) (global.get $packages)
    (call $package-entry-function (i32.const 0))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(defun $find-local-package-name-cl ()
  (runtime-function-definition '$find-local-package-name-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$find-local-package-name-cl 'miricl-runtime:find-local-package-name))))

(define-runtime-function $find-package (($name :nullable-object)) (:nullable-object)
  (:locals ($entry :nullable-object))
  #@(if (i32.eq (call $tag (local.get $name)) (i32.const 12)) (then (return (local.get $name))))
  #@(local.set $name (call $string-contents (call $string-designator (local.get $name))))
  #@(if (call $boundp (call $symbol (i32.const ,(runtime-symbol-id '*package*))))
    (then
      (local.set $entry (call $find-local-package-name-cl (local.get $name)
        (array.get $objects (global.get $package-local-names) (call $value-n (call $active-package)))))
      (if (i32.eqz (ref.is_null (local.get $entry))) (then (return (local.get $entry))))))
  #@(call $find-global-package (local.get $name)))

(define-runtime-function $require-package
    (($name :nullable-object))
    (:object)
  (:locals ($p :nullable-object))
  #@(local.set $p (call $find-package (local.get $name)))
  (wat-fail-when #@(ref.is_null (local.get $p)) :invalid-package :unknown-package #@(local.get $name))
  (wat-fail-when #@(ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $p)))) :invalid-package :unknown-package #@(local.get $name))
  #@(ref.as_non_null (local.get $p)))

(defun $copy-package-local-names-cl ()
  (runtime-function-definition '$copy-package-local-names-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-package-local-names-cl
      'miricl-runtime:copy-package-local-names))))

;; Descriptors carry a registry index and entries an accessibility flag.
;; A speculative cursor defers errors to the framed operation, where TAG
;; retains the malformed-value diagnostic for invalid physical layouts.
(define-runtime-function $package-node-header
    (($node :nullable-object) ($kind i32) ($probe i32)) ((ref null $obj))
  (:locals ($header (ref $obj)) ($n i32))
  #@(block $bad
    (br_if $bad (i32.eqz (ref.test (ref $obj) (local.get $node))))
    (local.set $header (ref.cast (ref $obj) (local.get $node)))
    (br_if $bad (i32.ne ,(wat-header-kind '(local.get $header)) (local.get $kind)))
    (local.set $n (struct.get $obj $n (local.get $header)))
    (if (i32.eq (local.get $kind) (i32.const 12))
      (then (br_if $bad (i32.ge_u (local.get $n) (array.len (global.get $package-indexes)))))
      (else (br_if $bad (i32.gt_u (i32.sub (local.get $n) (i32.const 1)) (i32.const 1)))))
    (return (local.get $header)))
  #@(if (local.get $probe) (then (return (ref.null $obj))))
  #@(drop (call $tag (local.get $node)))
  (wat-fail :invalid-package)
  #@(unreachable))

(define-runtime-function $package-index-table
    (($node :nullable-object) ($probe i32)) ((ref null $objects))
  #@(block $bad
    (return (br_on_null $bad (array.get $package-indexes (global.get $package-indexes)
      (struct.get $obj $n (br_on_null $bad
        (call $package-node-header (local.get $node) (i32.const 12) (local.get $probe))))))))
  #@(if (local.get $probe) (then (return (ref.null $objects))))
  (wat-fail :invalid-package)
  #@(unreachable))

(define-runtime-function $package-entry-symbol (($entry (ref $obj))) (:nullable-object)
  (:locals ($symbol :nullable-object))
  #@(local.set $symbol (struct.get $obj $a (local.get $entry)))
  (wat-fail-when #@(i32.eqz (call $symbolp (local.get $symbol))) :invalid-package)
  #@(local.get $symbol))

(define-runtime-function $package-node-ref (($node :nullable-object) ($selector i32) ($index :nullable-object)) (:nullable-object)
  (:locals ($meta :nullable-object) ($table (ref $objects)) ($id i32) ($slot i64) ($entry (ref $obj)))
  (wat-fail-when #@(i32.gt_u (local.get $selector) (i32.const 14)) :invalid-package)
  #@(if (i32.ge_u (local.get $selector) (i32.const 13))
    (then
      (local.set $node (call $require-package (local.get $node)))
      (local.set $id (call $value-n (local.get $node)))
      ,(wat-fail-when #@(i32.ge_u (local.get $id) (array.len (global.get $package-local-names))) :invalid-package)
      (if (i32.eq (local.get $selector) (i32.const 13))
        (then (return_call $copy-package-local-names-cl
          (array.get $objects (global.get $package-local-names) (local.get $id)))))
      (local.set $meta (call $copy-package-local-names-cl (local.get $index)))
      (call $check-package-write (local.get $node) ,(wat-text-literal "LOCAL-NICKNAMES"))
      (array.set $objects (global.get $package-local-names) (local.get $id) (local.get $meta))
      (return (local.get $node))))
  ;; Canonical saved PACKAGE-NAME and PACKAGE-NICKNAMES semantics, including
  ;; unnamed deleted package objects. FIND-PACKAGE validates designators.
  #@(if (i32.ge_u (local.get $selector) (i32.const 11))
    (then
      (local.set $node (call $find-package (local.get $node)))
      ,(wat-fail-when #@(ref.is_null (local.get $node)) :invalid-package)
      (return (if (result (ref null eq)) (i32.eq (local.get $selector) (i32.const 11))
        (then (call $car (struct.get $obj $a (ref.cast (ref $obj) (local.get $node)))))
        (else (call $cdr (struct.get $obj $a (ref.cast (ref $obj) (local.get $node)))))))))
  #@(if (i32.eq (local.get $selector) (i32.const 10))
    (then (return_call $list-length-native (local.get $node))))
  #@(if (i32.eq (local.get $selector) (i32.const 8))
    (then (return_call $find-global-package (local.get $node))))
  #@(if (i32.eq (local.get $selector) (i32.const 9))
    (then (return_call $require-package (local.get $node))))
  #@(if (i32.eq (local.get $selector) (i32.const 7))
    (then (return (struct.get $obj $b
      (call $package-node-header (local.get $node) (i32.const 12) (i32.const 0))))))
  #@(if (i32.le_u (local.get $selector) (i32.const 3))
    (then
      (local.set $table (ref.as_non_null (call $package-index-table (local.get $node) (i32.const 0))))
      (if (i32.eqz (local.get $selector))
        (then (return (call $int (array.len (local.get $table))))))
      (if (i32.eq (local.get $selector) (i32.const 1))
        (then
          ,(wat-fail-when #@(i32.eqz (call $scalar-integer-p (local.get $index))) :invalid-package)
          (local.set $slot (call $scalar-integer-value (local.get $index)))
          ,(wat-fail-when #@(i64.ge_u (local.get $slot) (i64.extend_i32_u (array.len (local.get $table)))) :invalid-package)
          (return (array.get $objects (local.get $table) (i32.wrap_i64 (local.get $slot))))))
      (local.set $meta (struct.get $obj $c (ref.cast (ref $obj) (local.get $node))))
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $meta)) (i32.const 15)) :invalid-package)
      (return (if (result (ref null eq)) (i32.eq (local.get $selector) (i32.const 2))
        (then (struct.get $obj $a (ref.cast (ref $obj) (local.get $meta))))
        (else (struct.get $obj $b (ref.cast (ref $obj) (local.get $meta))))))))
  #@(local.set $entry (ref.as_non_null
    (call $package-node-header (local.get $node) (i32.const 13) (i32.const 0))))
  #@(if (i32.eq (local.get $selector) (i32.const 6))
    (then (return (call $int (struct.get $obj $n (local.get $entry))))))
  #@(if (i32.eq (local.get $selector) (i32.const 5))
    (then (return (struct.get $obj $c (local.get $entry)))))
  #@(call $package-entry-symbol (local.get $entry)))

(define-runtime-function $package-node-ref-value
    (($node :nullable-object) ($selector :nullable-object) ($index :nullable-object)) (:nullable-object)
  (:locals ($code i64))
  (wat-fail-when #@(i32.eqz (call $scalar-integer-p (local.get $selector))) :invalid-package)
  #@(local.set $code (call $scalar-integer-value (local.get $selector)))
  (wat-fail-when #@(i64.gt_u (local.get $code) (i64.const 14)) :invalid-package)
  #@(return_call $package-node-ref (local.get $node) (i32.wrap_i64 (local.get $code)) (local.get $index)))

(defun package-entry-primitive-arity (count)
  ;; Exact, bounded structural validation before symbols exist. Ordinary ARITY
  ;; uses CL workers with hoisted error literals and cannot run at this stage.
  (apply #'runtime-wat-sequence
   (append
    (list #@(local.set $tail (local.get $args)))
    (loop repeat count append
      (list (wat-fail-when #@(i32.ne (call $tag (local.get $tail)) (i32.const 7)) :wrong-arity)
            #@(local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))))
    (list (wat-fail-when #@(i32.eqz (ref.is_null (local.get $tail))) :wrong-arity)))))

(define-runtime-function $package-entry-primitive (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($tail :nullable-object) ($node :nullable-object) ($selector :nullable-object) ($code i64))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%package-node-ref)))
    (then
      ,(package-entry-primitive-arity 3)
      (local.set $node (call $car (local.get $args)))
      (local.set $selector (call $car (call $cdr (local.get $args))))
      (call $clear-values)
      (return_call $package-node-ref-value (local.get $node) (local.get $selector)
        (call $car (call $cdr (call $cdr (local.get $args)))))))
  (package-entry-primitive-arity 2)
  #@(call $clear-values)
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%package-present-entry)))
    (then (return_call $present (call $car (local.get $args)) (call $car (call $cdr (local.get $args))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%package-inherited-entry)))
    (then (return_call $inherited (call $car (local.get $args)) (call $car (call $cdr (local.get $args))))))
  (wat-fail :invalid-package)
  #@(ref.null eq))

(define-runtime-function $package-entry-function (($index i32)) (:nullable-object)
  #@(if (ref.is_null (global.get $package-entry-functions))
    (then (global.set $package-entry-functions (array.new_fixed $vector 5
        (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%package-node-ref))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%package-present-entry))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%package-inherited-entry))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'symbol-name))) (ref.null eq) (ref.null eq) (ref.null eq)) (ref.null eq)))))
  #@(array.get $vector (call $vector-data (global.get $package-entry-functions)) (local.get $index)))

(defun $present-entry-cl ()
  (runtime-function-definition '$present-entry-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$present-entry-cl 'miricl-runtime:find-present-package-entry
      :fixed-callbacks '((2 %%package-node-ref))))))

(define-runtime-function $present (($name :nullable-object) ($p :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32)
           ($table (ref $objects)) ($entries :nullable-object) ($slot i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $name (call $string-contents (local.get $name)))
  ;; A checked bucket callback can service an interrupt. Insertion and
  ;; removal replace the entries spine, and a rehash replaces the index.
  ;; Restart before committing a stale miss or operating on a detached hit.
  #@(loop $retry
    (local.set $table (ref.as_non_null (call $package-index-table (local.get $p) (i32.const 0))))
    (local.set $entries (struct.get $obj $b (ref.cast (ref $obj) (local.get $p))))
    (local.set $slot (call $package-name-bucket (local.get $name)
      (i32.sub (array.len (local.get $table)) (i32.const 1))))
    ,(wat-fail-when #@(i32.ge_u (local.get $slot) (array.len (local.get $table))) :invalid-package)
    (local.set $result (call $present-entry-cl (local.get $name)
      (array.get $objects (local.get $table) (local.get $slot))
      (call $package-entry-function (i32.const 0)) (call $package-entry-function (i32.const 3))))
    (if (i32.or (global.get $thread-active) (global.get $debug-evaluating)) (then
      (br_if $retry (i32.eqz (ref.eq (local.get $entries)
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $p))))))
      (br_if $retry (i32.eqz (ref.eq (local.get $table)
        (call $package-index-table (local.get $p) (i32.const 0))))))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(defun $package-name-hash-cl ()
  (runtime-function-definition '$package-name-hash-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-name-hash-cl 'miricl-runtime:package-name-hash))))

(define-runtime-function $package-name-bucket (($name :nullable-object) ($mask i32)) (i32)
  #@(i32.wrap_i64 (call $scalar-integer-value
    (call $package-name-hash-cl (call $string-contents (local.get $name)) (call $int (local.get $mask))))))

(define-runtime-function $initialize-package-index (($id i32)) ()
  (:locals ($new (ref $package-indexes)) ($names (ref $objects)))
  #@(if (i32.ge_u (local.get $id) (array.len (global.get $package-indexes)))
    (then
      (local.set $new (array.new_default $package-indexes
        (i32.mul (i32.add (local.get $id) (i32.const 1)) (i32.const 2))))
      (array.copy $package-indexes $package-indexes (local.get $new) (i32.const 0)
        (global.get $package-indexes) (i32.const 0) (array.len (global.get $package-indexes)))
      (global.set $package-indexes (local.get $new))))
  #@(if (i32.ge_u (local.get $id) (array.len (global.get $package-local-names)))
    (then
      (local.set $names (array.new_default $objects
        (i32.mul (i32.add (local.get $id) (i32.const 1)) (i32.const 2))))
      (array.copy $objects $objects (local.get $names) (i32.const 0)
        (global.get $package-local-names) (i32.const 0) (array.len (global.get $package-local-names)))
      (global.set $package-local-names (local.get $names))))
  #@(array.set $package-indexes (global.get $package-indexes) (local.get $id)
    (array.new_default $objects (i32.const 32))))

(define-runtime-function $rehash-package-index (($package :nullable-object) ($size i32)) ()
  (:locals ($table (ref $objects)) ($scan :nullable-object) ($entry :nullable-object) ($bucket i32))
  #@(local.set $table (array.new_default $objects (local.get $size)))
  #@(local.set $scan (struct.get $obj $b (ref.cast (ref $obj) (local.get $package))))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
    (local.set $entry (call $car (local.get $scan)))
    (local.set $bucket (call $package-name-bucket (call $symbol-name (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry))))
      (i32.sub (local.get $size) (i32.const 1))))
    (struct.set $obj $c (ref.cast (ref $obj) (local.get $entry)) (array.get $objects (local.get $table) (local.get $bucket)))
    (array.set $objects (local.get $table) (local.get $bucket) (local.get $entry))
    (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  #@(array.set $package-indexes (global.get $package-indexes) (call $value-n (local.get $package)) (local.get $table)))

(defun $inherited-entry-cl ()
  (runtime-function-definition '$inherited-entry-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$inherited-entry-cl 'miricl-runtime:find-inherited-package-entry
      :fixed-callbacks '((2 %%package-node-ref) (3 %%package-present-entry))))))

;; A callback during an inherited lookup can change a previously
;; visited package without changing the receiver. Share a fresh identity
;; across overlapping reads until membership, status or a use-list changes.
;; No package or symbol is retained by this transient observation.
(define-runtime-function $observe-packages () ((ref null $objects))
  #@(if (i32.or (global.get $thread-active) (global.get $debug-evaluating))
    (then (if (ref.is_null (global.get $package-visibility))
      (then (global.set $package-visibility (array.new_default $objects (i32.const 0)))))))
  #@(global.get $package-visibility))

(define-runtime-function $inherited (($name :nullable-object) ($p :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32) ($token (ref null $objects)))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(loop $retry
    (local.set $token (call $observe-packages))
    (local.set $result (call $inherited-entry-cl (call $string-contents (local.get $name))
      (call $package-node-ref (local.get $p) (i32.const 2) (ref.null eq))
      (call $package-entry-function (i32.const 0)) (call $package-entry-function (i32.const 1))))
    (br_if $retry (i32.eqz (ref.eq (local.get $token) (global.get $package-visibility)))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  (wat-fail-when #@(i32.eq (call $tag (local.get $result)) (i32.const 1)) :package-conflict
                 :symbol-conflict #@(call $cons (local.get $name) (local.get $p)))
  #@(local.get $result))

(defun $accessible-entry-cl ()
  (runtime-function-definition '$accessible-entry-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$accessible-entry-cl 'miricl-runtime:find-accessible-package-entry
      :fixed-callbacks '((2 %%package-present-entry) (3 %%package-inherited-entry))))))

(define-runtime-function $accessible (($name :nullable-object) ($p :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32) ($token (ref null $objects)))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(loop $retry
    (local.set $token (call $observe-packages))
    (local.set $result (call $accessible-entry-cl (local.get $name) (local.get $p)
      (call $package-entry-function (i32.const 1)) (call $package-entry-function (i32.const 2))))
    (br_if $retry (i32.eqz (ref.eq (local.get $token) (global.get $package-visibility)))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

;; FIND-SYMBOL and IMPORT both need to distinguish a present entry
;; from an inherited one. The second result is the accessible entry.
(define-runtime-function $package-lookup
    (($name :nullable-object) ($p :nullable-object)) (:nullable-object :nullable-object)
  (:locals ($entry :nullable-object) ($token (ref null $objects)))
  #@(loop $retry
    (local.set $entry (call $present (local.get $name) (local.get $p)))
    (if (i32.eqz (ref.is_null (local.get $entry)))
      (then (return (local.get $entry) (local.get $entry))))
    (local.set $token (call $observe-packages))
    (local.set $entry (call $inherited (local.get $name) (local.get $p)))
    (br_if $retry (i32.eqz (ref.eq (local.get $token) (global.get $package-visibility)))))
  #@(ref.null eq) #@(local.get $entry))

(define-runtime-function $find-symbol
    (($name :nullable-object) ($p :nullable-object))
    (:nullable-object)
  (:locals ($entry :nullable-object) ($found :nullable-object))
  #@(call $package-lookup (call $string-contents (local.get $name)) (local.get $p))
  #@(local.set $found) #@(local.set $entry)
  #@(if (i32.eqz (ref.is_null (local.get $entry)))
      (then (return (call $two-values (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry)))
        (call $symbol (if (result i32) (i32.eq (call $value-n (local.get $entry)) (i32.const 2))
          (then (i32.const ,(runtime-symbol-id :external))) (else (i32.const ,(runtime-symbol-id :internal)))))))))
  #@(if (i32.eqz (ref.is_null (local.get $found)))
      (then (return (call $two-values (struct.get $obj $a (ref.cast (ref $obj) (local.get $found))) (call $symbol (i32.const ,(runtime-symbol-id :inherited)))))))
  #@(call $two-values (ref.null eq) (ref.null eq)))

(define-runtime-function $add-entry
    (($symbol :nullable-object) ($p :nullable-object) ($status i32))
    ()
  (:locals ($entry :object) ($table (ref $objects)) ($bucket i32) ($meta :nullable-object) ($count i32))
  #@(local.set $table (ref.as_non_null
    (array.get $package-indexes (global.get $package-indexes) (call $value-n (local.get $p)))))
  #@(local.set $bucket (call $package-name-bucket (call $symbol-name (local.get $symbol)) (i32.sub (array.len (local.get $table)) (i32.const 1))))
  #@(local.set $entry (call $node (i32.const 13) (local.get $status) (local.get $symbol)
    (ref.null eq) (array.get $objects (local.get $table) (local.get $bucket))))
  #@(global.set $package-visibility (ref.null $objects))
  #@(array.set $objects (local.get $table) (local.get $bucket) (local.get $entry))
  #@(struct.set $obj $b (ref.cast (ref $obj) (local.get $p))
    (call $cons (local.get $entry)
                (struct.get $obj $b (ref.cast (ref $obj) (local.get $p)))))
  #@(local.set $meta (struct.get $obj $c (ref.cast (ref $obj) (local.get $p))))
  #@(local.set $count (i32.add (call $value-n (local.get $meta)) (i32.const 1)))
  #@(struct.set $obj $n (ref.cast (ref $obj) (local.get $meta)) (local.get $count))
  #@(if (i32.gt_u (local.get $count) (array.len (local.get $table)))
    (then (call $rehash-package-index (local.get $p) (i32.mul (array.len (local.get $table)) (i32.const 2))))))

(define-runtime-function $intern
    (($name :nullable-object) ($p :nullable-object))
    (:nullable-object)
  (:locals ($symbol :nullable-object))
  #@(local.set $name (call $string-contents (local.get $name)))
  #@(local.set $symbol (call $find-symbol (local.get $name) (local.get $p)))
  #@(if (i32.eqz (ref.is_null (call $secondary-value))) (then (return (local.get $symbol))))
  ;; Reading an existing name in a locked package is always permitted.
  #@(call $check-package-write (local.get $p) (local.get $name))
  #@(local.set $symbol (call $new-symbol (local.get $name) (local.get $p)))
  #@(call $add-entry (local.get $symbol) (local.get $p)
    (select (i32.const 2) (i32.const 1) (ref.eq (local.get $p) (global.get $keyword-package))))
  #@(call $two-values (local.get $symbol) (ref.null eq)))

(defun $package-names-available-cl ()
  (runtime-function-definition '$package-names-available-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-names-available-cl 'miricl-runtime:package-names-available-p :result :truth
      :fixed-callbacks '((2 %%package-node-ref))))))

(define-runtime-function $names-available (($names :nullable-object) ($p :nullable-object)) ()
  (:locals ($values :nullable-object) ($count i32) ($ok i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $ok (call $package-names-available-cl (local.get $names) (local.get $p)
    (call $package-entry-function (i32.const 0))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  (wat-fail-when #@(i32.eqz (local.get $ok)) :package-conflict :package-names #@(local.get $names)))

(defun $bootstrap-package-name-list-cl ()
  (runtime-function-definition '$bootstrap-package-name-list-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$bootstrap-package-name-list-cl 'miricl-runtime:package-bootstrap-name-list))))

(defun $package-name-list-cl ()
  (runtime-function-definition '$package-name-list-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-name-list-cl 'miricl-runtime:package-name-list))))

(define-runtime-function $name-list (($names :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  ;; Only the host-generated startup call sites can enter before initialization.
  ;; Their strings precede the symbols used by the ordinary checked worker.
  #@(if (i32.eqz (global.get $cl-kernel-functions-ready))
    (then (return (call $bootstrap-package-name-list-cl (local.get $names)))))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $package-name-list-cl (local.get $names)))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(define-runtime-function $package-cerror
    (($message :nullable-object) ($package :nullable-object) ($rule :nullable-object) ($detail :nullable-object)) ()
  (:locals ($condition :nullable-object))
  #@(local.set $condition (call $make-condition (call $symbol (i32.const ,(runtime-symbol-id 'package-error)))
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id :package)))
      (call $cons (local.get $package) (ref.null eq)))))
  ;; Keep the host frontend's package error classification after an unhandled
  ;; correctable error, just as for native package validation failures.
  #@(struct.set $obj $n (ref.cast (ref $obj) (local.get $condition)) (i32.const ,(runtime-error-code :invalid-package)))
  #@(call $put-condition-slot (local.get $condition) ,(clos-library-reference :diagnostic-rule)
      (call $cons (local.get $rule) (local.get $detail)))
  #@(drop (call $condition-apply (i32.const ,(runtime-symbol-id 'cerror))
    (call $cons (local.get $message) (call $cons (local.get $condition) (ref.null eq))))))

(define-runtime-function $make-package
    (($name :nullable-object) ($nicknames :nullable-object))
    (:object)
  (:locals ($p :object) ($found :nullable-object) ($scan :nullable-object) ($next :nullable-object)
           ($names :nullable-object))
  #@(local.set $names (call $cons (call $string-contents (call $string-designator (local.get $name))) (call $name-list (local.get $nicknames))))
  ;; Continuing a duplicate primary name returns its existing package;
  ;; continuing a duplicate nickname omits that nickname from the new one.
  #@(local.set $found (call $find-global-package (call $car (local.get $names))))
  #@(if (i32.eqz (ref.is_null (local.get $found)))
    (then (call $package-cerror ,(wat-text-literal "Use the existing package.") (local.get $found)
            ,(clos-library-reference :package-name-taken) (call $car (local.get $names)))
      (return (ref.as_non_null (local.get $found)))))
  #@(local.set $scan (local.get $names))
  #@(block $done (loop $next
    (local.set $next (call $cdr (local.get $scan)))
    (br_if $done (ref.is_null (local.get $next)))
    (local.set $found (call $find-global-package (call $car (local.get $next))))
    (if (ref.is_null (local.get $found)) (then (local.set $scan (local.get $next)))
      (else (call $package-cerror ,(wat-text-literal "Omit this nickname.") (local.get $found)
              ,(clos-library-reference :package-name-taken) (call $car (local.get $next)))
        (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $scan)) (call $cdr (local.get $next)))))
    (br $next)))
  #@(local.set $p (call $node (i32.const 12) (global.get $next-package) (local.get $names) (ref.null eq)
    (call $node (i32.const 15) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(call $initialize-package-index (global.get $next-package))
  #@(global.set $next-package (i32.add (global.get $next-package) (i32.const 1)))
  #@(global.set $packages (call $cons (local.get $p) (global.get $packages)))
  #@(local.get $p))

(defun $symbol-shadowed-cl ()
  (runtime-function-definition '$symbol-shadowed-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$symbol-shadowed-cl 'miricl-runtime:package-symbol-shadowed-p :result :truth))))

(define-runtime-function $shadowed (($symbol :nullable-object) ($p :nullable-object)) (i32)
  (:locals ($values :nullable-object) ($count i32) ($result i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $symbol-shadowed-cl (local.get $symbol)
    (call $package-node-ref (local.get $p) (i32.const 3) (ref.null eq))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(defun $entry-conflict-cl ()
  (runtime-function-definition '$entry-conflict-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$entry-conflict-cl 'miricl-runtime:package-entry-conflict-p :result :truth))))

(define-runtime-function $check-conflict (($symbol :nullable-object) ($p :nullable-object)) ()
  (:locals ($entry :nullable-object) ($values :nullable-object) ($count i32) ($result i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $entry (call $accessible (call $symbol-name (local.get $symbol)) (local.get $p)))
  #@(if (i32.eqz (ref.is_null (local.get $entry)))
    (then (local.set $result (call $entry-conflict-cl (local.get $symbol)
      (call $package-node-ref (local.get $entry) (i32.const 4) (ref.null eq))
      (call $package-node-ref (local.get $p) (i32.const 3) (ref.null eq))))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  (wat-fail-when #@(local.get $result) :package-conflict :symbol-conflict
                 #@(call $cons (call $symbol-name (local.get $symbol)) (local.get $p))))

(define-runtime-function $use-package
    (($used :nullable-object) ($p :nullable-object))
    ()
  (:locals ($list :nullable-object)
           ($entry :nullable-object)
           ($meta :nullable-object))
  (wat-fail-when #@(i32.or (ref.eq (local.get $p) (global.get $keyword-package))
              (ref.eq (local.get $used) (global.get $keyword-package))) :invalid-package)
  #@(local.set $meta (struct.get $obj $c (ref.cast (ref $obj) (local.get $p))))
  #@(if (call $member-eq (local.get $used) (struct.get $obj $a (ref.cast (ref $obj) (local.get $meta)))) (then (return)))
  #@(call $check-package-write (local.get $p) ,(wat-text-literal "USE-PACKAGE"))
  ;; A package with neither present nor inherited symbols cannot conflict.
  ;; Recheck on each USE, including the second package in a :USE option.
  #@(if (i32.eqz (i32.and (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $p))))
                           (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $meta))))))
    (then (local.set $list (struct.get $obj $b (ref.cast (ref $obj) (local.get $used))))))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $list)))
    (local.set $entry (call $car (local.get $list)))
    (if (i32.eq (call $value-n (local.get $entry)) (i32.const 2))
        (then (call $check-conflict (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry))) (local.get $p))))
    (local.set $list (call $cdr (local.get $list))) (br $next)))
  #@(global.set $package-visibility (ref.null $objects))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $meta)) (call $cons (local.get $used) (struct.get $obj $a (ref.cast (ref $obj) (local.get $meta))))))

(define-runtime-function $unuse-package
    (($used :nullable-object) ($p :nullable-object))
    ()
  (:locals ($meta :nullable-object))
  #@(local.set $meta (struct.get $obj $c (ref.cast (ref $obj) (local.get $p))))
  #@(call $check-package-write (local.get $p) ,(wat-text-literal "UNUSE-PACKAGE"))
  #@(global.set $package-visibility (ref.null $objects))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $meta)) (call $remove-eq (local.get $used) (struct.get $obj $a (ref.cast (ref $obj) (local.get $meta))))))

(defun $package-users-cl ()
  (runtime-function-definition '$package-users-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-users-cl 'miricl-runtime:collect-package-users))))

(define-runtime-function $package-kernel-function (($index i32)) (:nullable-object)
  ;; Private canonical accessors preserve package operations when a global
  ;; public function binding changes. Only their representation lives here.
  #@(if (ref.is_null (global.get $package-kernel-functions))
    (then (global.set $package-kernel-functions (array.new_fixed $vector 5
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'package-name))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'package-use-list))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'package-nicknames))) (ref.null eq) (ref.null eq) (ref.null eq))
        (call $node (i32.const 8) (i32.const ,(1+ (runtime-symbol-id 'find-symbol))) (ref.null eq) (ref.null eq) (ref.null eq)) (ref.null eq)))))
  #@(array.get $vector (call $vector-data (global.get $package-kernel-functions)) (local.get $index)))

(define-runtime-function $used-by (($p :nullable-object)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $package-users-cl (local.get $p) (global.get $packages)
    (call $package-kernel-function (i32.const 1))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(defun $live-packages-cl ()
  (runtime-function-definition '$live-packages-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$live-packages-cl 'miricl-runtime:collect-live-packages))))

;; Check the whole live spine even if the requested symbol occurs early.
;; The caller can hold the shadow list, so no result survives a callback.
(define-runtime-function $checked-shadow-member
    (($symbol :nullable-object) ($list :nullable-object)) (i32)
  (:locals ($slow :nullable-object) ($scan :nullable-object) ($tail :nullable-object)
           ($phase i32) ($found i32))
  #@(local.set $scan (local.get $list))
  #@(local.set $slow (local.get $list))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $scan)))
    (local.set $tail (call $proper-tail-cdr (local.get $scan)))
    (local.set $found (i32.or (local.get $found)
      (ref.eq (local.get $symbol) (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))))
    (local.set $scan (local.get $tail))
    (if (local.get $phase) (then
      (local.set $slow (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $slow))))
      (if (ref.eq (local.get $scan) (local.get $slow))
        (then (call $list-cycle-error (local.get $list))))))
    (local.set $phase (i32.eqz (local.get $phase))) (br $next)))
  #@(local.get $found))

;; Partition a single SHADOW or SHADOWING-IMPORT by symbol identity. An
;; ID only selects a bucket. EQ still handles collisions and NIL. No
;; cached facts about the caller-visible list survive the operation.
(define-runtime-function $index-shadow
    (($index (ref $objects)) ($item :nullable-object) ($remove i32)) (i32)
  (:locals ($bucket :nullable-object) ($slot i32))
  #@(local.set $slot (call $id (local.get $item)))
  (wat-fail-when #@(i32.eq (local.get $slot) (i32.const -1)) :invalid-package)
  #@(local.set $slot (i32.rem_u (local.get $slot) (array.len (local.get $index))))
  #@(local.set $bucket (array.get $objects (local.get $index) (local.get $slot)))
  #@(if (local.get $remove)
    (then (local.set $bucket (call $remove-eq (local.get $item) (local.get $bucket))))
    (else
      (if (call $member-eq (local.get $item) (local.get $bucket)) (then (return (i32.const 1))))
      (local.set $bucket (call $cons (local.get $item) (local.get $bucket)))))
  #@(array.set $objects (local.get $index) (local.get $slot) (local.get $bucket))
  #@(i32.const 0))

(define-runtime-function $package-shadow-index (($p :nullable-object) ($count i32)) ((ref null $objects))
  (:locals ($scan :nullable-object) ($index (ref $objects)) ($size i32))
  ;; A checked bucket callback can service the debugger or scheduler.
  ;; Leave membership and cycle checks on the live list in that case.
  #@(if (i32.or (i32.lt_u (local.get $count) (i32.const 16))
        (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
    (then (return (ref.null $objects))))
  #@(local.set $scan (call $package-node-ref (local.get $p) (i32.const 3) (ref.null eq)))
  #@(local.set $size (call $length (local.get $scan)))
  #@(if (i32.lt_u (local.get $size) (local.get $count)) (then (local.set $size (local.get $count))))
  #@(if (i32.gt_u (local.get $size) (i32.const 65536)) (then (local.set $size (i32.const 65536))))
  #@(local.set $index (array.new_default $objects (local.get $size)))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $scan)))
    ,(wat-fail-when #@(call $index-shadow (local.get $index) (call $car (local.get $scan)) (i32.const 0))
      :invalid-package)
    (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  #@(local.get $index))

(define-runtime-function $import
    (($symbol :nullable-object) ($p :nullable-object) ($shadow i32) ($index (ref null $objects)))
    ()
  (:locals ($entry :nullable-object) ($name :nullable-object) ($old :nullable-object)
           ($found :nullable-object) ($shadows :nullable-object) ($member i32))
  ;; SHADOW receives a name. The import operations receive a symbol,
  ;; which can itself be NIL. Only a null entry denotes absence.
  #@(if (i32.eq (local.get $shadow) (i32.const 2))
    (then (local.set $name (call $string-contents (call $string-designator (local.get $symbol)))))
    (else
      ,(wat-fail-when #@(i32.eqz (call $symbolp (local.get $symbol))) :expected-designator)
      (local.set $name (call $symbol-name (local.get $symbol)))))
  #@(if (local.get $shadow)
    (then (local.set $entry (call $present (local.get $name) (local.get $p))))
    (else
      (call $package-lookup (local.get $name) (local.get $p))
      (local.set $found) (local.set $entry)
      (if (i32.eqz (ref.is_null (local.get $found))) (then
        (if (i32.eqz (ref.eq (call $package-entry-symbol (ref.cast (ref $obj) (local.get $found)))
                           (local.get $symbol))) (then
          (call $package-cerror ,(wat-text-literal "Skip this import.") (local.get $p)
            ,(clos-library-reference :symbol-conflict) (call $cons (local.get $name) (local.get $p)))
          (return)))))))
  #@(call $check-package-write (local.get $p) (local.get $name))
  ;; No callback from the live membership observation through publication.
  #@(if (local.get $shadow) (then
    (local.set $shadows (call $package-node-ref (local.get $p) (i32.const 3) (ref.null eq)))
    (if (i32.eq (local.get $shadow) (i32.const 2))
      (then (local.set $symbol (if (result (ref null eq)) (ref.is_null (local.get $entry))
        (then (call $new-symbol (local.get $name) (local.get $p)))
        (else (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry))))))))
    (local.set $member (if (result i32) (ref.is_null (local.get $index))
      (then (call $checked-shadow-member (local.get $symbol) (local.get $shadows)))
      (else (call $index-shadow (ref.as_non_null (local.get $index)) (local.get $symbol) (i32.const 0)))))))
  #@(if (ref.is_null (local.get $entry))
    (then (call $add-entry (local.get $symbol) (local.get $p) (i32.const 1)))
    (else (if (i32.eq (local.get $shadow) (i32.const 1)) (then
      ;; The displaced symbol has the same name and bucket. Keep the
      ;; entry and copy the shadow prefix, which can alias the inputs.
      (global.set $package-visibility (ref.null $objects))
      (local.set $old (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry))))
      (if (i32.eqz (ref.eq (local.get $old) (local.get $symbol))) (then
        (local.set $shadows (call $remove-eq (local.get $old) (local.get $shadows)))
        (if (i32.eqz (ref.is_null (local.get $index))) (then
          (drop (call $index-shadow (ref.as_non_null (local.get $index)) (local.get $old) (i32.const 1)))))
        (if (ref.eq (call $symbol-home (local.get $old)) (local.get $p))
          (then (call $set-home (local.get $old) (ref.null eq))))
        (struct.set $obj $a (ref.cast (ref $obj) (local.get $entry)) (local.get $symbol))))
      (struct.set $obj $n (ref.cast (ref $obj) (local.get $entry)) (i32.const 1))))))
  ;; SHADOW marks a present symbol without adopting it. A symbol
  ;; created by NEW-SYMBOL already has the receiver as its home.
  #@(if (i32.and (i32.ne (local.get $shadow) (i32.const 2))
          (ref.is_null (call $symbol-home (local.get $symbol))))
    (then (call $set-home (local.get $symbol) (local.get $p))))
  #@(if (local.get $shadow) (then
    (if (i32.eqz (local.get $member))
      (then (local.set $shadows (call $cons (local.get $symbol) (local.get $shadows)))))
    (struct.set $obj $b (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p))))
      (local.get $shadows)))))

(define-runtime-function $remove-present
    (($entry :nullable-object) ($p :nullable-object))
    ()
  (:locals ($symbol :nullable-object)
           ($meta :nullable-object) ($table (ref $objects)) ($bucket i32)
           ($scan :nullable-object) ($previous :nullable-object))
  ;; The caller selected the live entry without an intervening checkpoint.
  #@(local.set $symbol (call $package-entry-symbol (ref.as_non_null
    (call $package-node-header (local.get $entry) (i32.const 13) (i32.const 0)))))
  #@(global.set $package-visibility (ref.null $objects))
  #@(local.set $table (ref.as_non_null
    (array.get $package-indexes (global.get $package-indexes) (call $value-n (local.get $p)))))
  #@(local.set $bucket (call $package-name-bucket (call $symbol-name (local.get $symbol)) (i32.sub (array.len (local.get $table)) (i32.const 1))))
  #@(local.set $scan (array.get $objects (local.get $table) (local.get $bucket)))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
    (if (ref.eq (local.get $scan) (local.get $entry))
      (then
        (if (ref.is_null (local.get $previous))
          (then (array.set $objects (local.get $table) (local.get $bucket)
            (struct.get $obj $c (ref.cast (ref $obj) (local.get $scan)))))
          (else (struct.set $obj $c (ref.cast (ref $obj) (local.get $previous)) (struct.get $obj $c (ref.cast (ref $obj) (local.get $scan))))))
        (br $done)))
    (local.set $previous (local.get $scan))
    (local.set $scan (struct.get $obj $c (ref.cast (ref $obj) (local.get $scan)))) (br $next)))
  #@(struct.set $obj $b (ref.cast (ref $obj) (local.get $p)) (call $remove-eq (local.get $entry) (struct.get $obj $b (ref.cast (ref $obj) (local.get $p)))))
  #@(local.set $meta (struct.get $obj $c (ref.cast (ref $obj) (local.get $p))))
  #@(struct.set $obj $n (ref.cast (ref $obj) (local.get $meta))
    (i32.sub (call $value-n (local.get $meta)) (i32.const 1)))
  #@(struct.set $obj $b (ref.cast (ref $obj) (local.get $meta)) (call $remove-eq (local.get $symbol) (struct.get $obj $b (ref.cast (ref $obj) (local.get $meta)))))
  #@(if (ref.eq (call $symbol-home (local.get $symbol)) (local.get $p)) (then (call $set-home (local.get $symbol) (ref.null eq)))))

(define-runtime-function $unintern
    (($symbol :nullable-object) ($p :nullable-object))
    (i32)
  (:locals ($entry :nullable-object) ($token (ref null $objects)))
  #@(loop $retry
    (local.set $entry (call $present (call $symbol-name (local.get $symbol)) (local.get $p)))
    (if (ref.is_null (local.get $entry)) (then (return (i32.const 0))))
    (if (i32.eqz (ref.eq (call $package-entry-symbol (ref.cast (ref $obj) (local.get $entry)))
                       (local.get $symbol))) (then (return (i32.const 0))))
    (local.set $token (call $observe-packages))
    (drop (call $inherited (call $symbol-name (local.get $symbol)) (local.get $p)))
    (br_if $retry (i32.eqz (ref.eq (local.get $token) (global.get $package-visibility)))))
  #@(call $check-package-write (local.get $p) (call $symbol-name (local.get $symbol)))
  #@(call $remove-present (local.get $entry) (local.get $p))
  #@(i32.const 1))

(define-runtime-function $shadow
    (($name :nullable-object) ($p :nullable-object))
    ()
  #@(return_call $import (local.get $name) (local.get $p) (i32.const 2) (ref.null $objects)))

(define-runtime-function $export
    (($symbol :nullable-object) ($p :nullable-object) ($export i32))
    ()
  (:locals ($entry :nullable-object)
           ($list :nullable-object))
  #@(call $check-package-write (local.get $p) (call $symbol-name (local.get $symbol)))
  #@(local.set $entry (call $accessible (call $symbol-name (local.get $symbol)) (local.get $p)))
  (wat-fail-when #@(ref.is_null (local.get $entry)) :invalid-package :inaccessible-symbol
                 #@(call $cons (call $symbol-name (local.get $symbol)) (local.get $p)))
  (wat-fail-when #@(i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $entry))) (local.get $symbol)))
                 :package-conflict :symbol-conflict #@(call $cons (call $symbol-name (local.get $symbol)) (local.get $p)))
  #@(if (local.get $export)
      (then
        (local.set $list (call $used-by (local.get $p)))
        (block $done (loop $next (br_if $done (ref.is_null (local.get $list)))
          (call $check-conflict (local.get $symbol) (call $car (local.get $list)))
          (local.set $list (call $cdr (local.get $list))) (br $next)))
        (call $import (local.get $symbol) (local.get $p) (i32.const 0) (ref.null $objects))))
  #@(local.set $entry (call $present (call $symbol-name (local.get $symbol)) (local.get $p)))
  #@(if (i32.eqz (ref.is_null (local.get $entry))) (then
    (if (ref.eq (call $package-entry-symbol (ref.cast (ref $obj) (local.get $entry))) (local.get $symbol))
      (then
        (global.set $package-visibility (ref.null $objects))
        (struct.set $obj $n (ref.cast (ref $obj) (local.get $entry))
          (i32.add (i32.const 1) (local.get $export))))))))

(define-runtime-function $rename-package
    (($p :nullable-object) ($name :nullable-object) ($nicknames :nullable-object))
    ()
  (:locals ($names :nullable-object))
  #@(call $check-package-write (local.get $p) ,(wat-text-literal "RENAME-PACKAGE"))
  #@(local.set $names (call $cons (call $string-contents (call $string-designator (local.get $name))) (call $name-list (local.get $nicknames))))
  #@(call $names-available (local.get $names) (local.get $p))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $p)) (local.get $names)))

(define-runtime-function $delete-package
    (($p :nullable-object))
    (i32)
  (:locals ($entries :nullable-object) ($users :nullable-object)
           ($names :nullable-object) ($kept :nullable-object) ($id i32))
  #@(if (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $p)))) (then (return (i32.const 0))))
  #@(call $check-package-write (local.get $p) ,(wat-text-literal "DELETE-PACKAGE"))
  #@(if (i32.eqz (ref.is_null (call $used-by (local.get $p))))
    (then (call $package-cerror ,(wat-text-literal "Remove dependencies and delete the package.") (local.get $p)
            ,(clos-library-reference :package-in-use) (call $car (struct.get $obj $a (ref.cast (ref $obj) (local.get $p)))))
      (local.set $users (call $used-by (local.get $p)))
      (block $done (loop $next (br_if $done (ref.is_null (local.get $users)))
        (call $unuse-package (local.get $p) (call $car (local.get $users)))
        (local.set $users (call $cdr (local.get $users))) (br $next)))))
  ;; Each removal drops the live head. An interrupt may have removed it
  ;; already, added another symbol, or even deleted the package.
  #@(block $done (loop $next
    (if (global.get $thread-active) (then
      (call $thread-checkpoint)
      (if (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $p))))
        (then (return (i32.const 0))))))
    (local.set $entries (struct.get $obj $b (ref.cast (ref $obj) (local.get $p))))
    (br_if $done (ref.is_null (local.get $entries)))
    (call $remove-present (call $car (local.get $entries)) (local.get $p))
    (br $next)))
  ;; Remove incoming aliases and the owner's own state from the one registry.
  #@(block $done (loop $owner
    (br_if $done (i32.ge_u (local.get $id) (array.len (global.get $package-local-names))))
    (local.set $names (array.get $objects (global.get $package-local-names) (local.get $id)))
    (local.set $kept (ref.null eq))
    (if (i32.ne (local.get $id) (call $value-n (local.get $p)))
      (then (block $names-done (loop $name
        (br_if $names-done (ref.is_null (local.get $names)))
        (if (i32.eqz (ref.eq (call $cdr (call $car (local.get $names))) (local.get $p)))
          (then (local.set $kept (call $cons (call $car (local.get $names)) (local.get $kept)))))
        (local.set $names (call $cdr (local.get $names))) (br $name)))))
    (array.set $objects (global.get $package-local-names) (local.get $id) (local.get $kept))
    (local.set $id (i32.add (local.get $id) (i32.const 1))) (br $owner)))
  #@(global.set $package-visibility (ref.null $objects))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $p)) (ref.null eq))
  #@(struct.set $obj $a (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p)))) (ref.null eq))
  #@(array.set $package-indexes (global.get $package-indexes) (call $value-n (local.get $p))
    (ref.null $objects))
  #@(i32.const 1))

(defun bootstrap-symbol-name-bytes (&optional (symbols *runtime-symbols*) kind-function)
  ;; Every bootstrap name is ASCII. Keep the source spelling in one passive
  ;; byte segment, rather than an I32.CONST instruction for every character.
  ;; Metadata records share a prefix with the previous name. Name-only callers
  ;; retain the original length/name format.
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (previous ""))
    (dolist (symbol symbols bytes)
      (when kind-function
        (let ((kind (funcall kind-function symbol)))
          (assert (typep kind '(unsigned-byte 8)))
          (vector-push-extend kind bytes)))
      (let ((name (symbol-name symbol)))
        (assert (< (length name) 256))
        (let ((prefix (if kind-function (or (mismatch previous name) (length name)) 0)))
          (when kind-function (vector-push-extend prefix bytes))
          (vector-push-extend (- (length name) prefix) bytes)
          (loop for index from prefix below (length name) for code = (char-code (char name index)) do
            (assert (< code 128)) (vector-push-extend code bytes)))
        (setf previous name)))))

(defun bootstrap-public-symbol-bytes ()
  (bootstrap-symbol-name-bytes *runtime-symbols*
    (lambda (symbol)
      (logior (cond ((keywordp symbol) 1) ((member symbol *mop-symbols*) 2)
                   ((member symbol *extension-symbols*) 3)
                   ;; Runtime substrate identities need early bindings, but
                   ;; are private implementation symbols, not CL exports.
                   ((eq (symbol-package symbol) (find-package :miricl-runtime)) 11)
                   (t 0))
        (if (or (member symbol *runtime-special-operators*) (member symbol *runtime-macros*)) 4 0)))))

(defun bootstrap-private-symbol-bytes (symbols &optional primitives (bindings primitives))
  ;; Each bank selects its bindings from the same dispatch ordinals.
  (bootstrap-symbol-name-bytes symbols
    (lambda (symbol)
      (cond ((member symbol bindings) (+ 2 (position symbol primitives)))
            ((keywordp symbol) 1)
            (t 0)))))

(define-runtime-function $bootstrap-symbol-name
    (($bytes (ref $bootstrap-names)) ($position i32) ($previous :nullable-object)) (:object i32)
  (:locals ($length i32) ($prefix i32) ($i i32) ($digits :digits))
  #@(local.set $prefix (array.get_u $bootstrap-names (local.get $bytes) (local.get $position)))
  #@(local.set $position (i32.add (local.get $position) (i32.const 1)))
  #@(local.set $length (array.get_u $bootstrap-names (local.get $bytes) (local.get $position)))
  #@(local.set $position (i32.add (local.get $position) (i32.const 1)))
  #@(local.set $digits (array.new_default $digits (i32.add (local.get $prefix) (local.get $length))))
  #@(if (local.get $prefix)
    (then (call $copy-string-digits (local.get $digits) (i32.const 0)
      (local.get $previous) (i32.const 0) (local.get $prefix))))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (array.set $digits (local.get $digits) (i32.add (local.get $prefix) (local.get $i))
      (array.get_u $bootstrap-names (local.get $bytes) (i32.add (local.get $position) (local.get $i))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $copy)))
  #@(call $text (local.get $digits))
  #@(i32.add (local.get $position) (local.get $length)))

(define-runtime-function $bootstrap-symbol
    (($id i32) ($name :nullable-object) ($p :nullable-object) ($flags i32))
    ()
  (:locals ($symbol :nullable-object))
  #@(if (local.get $id)
      (then (local.set $symbol ,(wat-new-object :symbol :n #@(local.get $id)
        :a #@(local.get $name) :b #@(local.get $p)
        :f #@(f64.convert_i32_u (i32.and (local.get $flags) (i32.const 4)))))
            (call $register-symbol (ref.as_non_null (local.get $symbol)))))
  #@(call $add-entry (local.get $symbol) (local.get $p)
    (if (result i32) (i32.and (local.get $flags) (i32.const 8))
      (then (i32.const 1)) (else (i32.const 2))))
  ;; Retain qualified access for older host integrations, without exporting
  ;; implementation extensions from the standard COMMON-LISP package.
  #@(if (i32.and (ref.eq (local.get $p) (global.get $implementation-package))
                 (i32.eqz (i32.and (local.get $flags) (i32.const 8))))
    (then (call $add-entry (local.get $symbol) (global.get $cl-package) (i32.const 1))))
  #@(if (ref.eq (local.get $p) (global.get $keyword-package))
      (then (call $install-keyword (local.get $symbol)))))

(define-runtime-function $bootstrap-private-symbols
    (($names (ref $bootstrap-names)) ($count i32)) ((ref $objects))
  (:locals ($symbols (ref $objects)) ($index i32) ($position i32) ($kind i32)
           ($name :nullable-object) ($symbol :nullable-object))
  #@(local.set $symbols (array.new_default $objects (local.get $count)))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (local.set $kind (array.get_u $bootstrap-names (local.get $names) (local.get $position)))
    (call $bootstrap-symbol-name (local.get $names) (i32.add (local.get $position) (i32.const 1)) (local.get $name))
    (local.set $position) (local.set $name)
    (local.set $symbol (if (result (ref null eq)) (i32.eq (local.get $kind) (i32.const 1))
      (then (call $intern (local.get $name) (global.get $keyword-package)))
      (else (call $new-symbol (local.get $name) (ref.null eq)))))
    (array.set $objects (local.get $symbols) (local.get $index) (local.get $symbol))
    (if (i32.ge_u (local.get $kind) (i32.const 2))
      (then (drop (call $set-fdefinition (local.get $symbol)
        (call $node (i32.const 8) (i32.add (local.get $kind) (i32.const ,(- +clos-primitive-base+ 2)))
          (ref.null eq) (ref.null eq) (ref.null eq))))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(local.get $symbols))

(define-runtime-function $initialize
    (($restore i32))
    ()
  (:export "initialize")
  (:locals ($names (ref $bootstrap-names)) ($position i32) ($name :nullable-object)
           ($id i32) ($kind i32))
  #@(if (i32.eqz (ref.is_null (global.get $cl-package))) (then (return)))
  ;; Check before installing any roots so a rejected cold start can be
  ;; retried with the saved graph, including on a directly instantiated VM.
  #@(if (i32.eqz (local.get $restore))
    (then (if (i32.eqz (call $cold-library-size)) (then (throw $missing-image-graph)))))
  (if *runtime-word-tables* #@(call $initialize-word-tables) (wat-fragment ""))
  #@(global.set $cl-package (call $make-package ,(wat-text-literal "COMMON-LISP")
    (call $cons ,(wat-text-literal "CL") (ref.null eq))))
  #@(global.set $mop-package (call $make-package ,(wat-text-literal "MIRICL-MOP")
    (call $cons ,(wat-text-literal "CLOSER-MOP") (call $cons ,(wat-text-literal "MOP") (ref.null eq)))))
  #@(global.set $keyword-package (call $make-package ,(wat-text-literal "KEYWORD") (ref.null eq)))
  #@(global.set $current-package (call $make-package ,(wat-text-literal "COMMON-LISP-USER")
    (call $cons ,(wat-text-literal "CL-USER") (ref.null eq))))
  #@(global.set $implementation-package (call $make-package ,(wat-text-literal "MIRICL") (ref.null eq)))
  #@(global.set $nil-name ,(wat-text-literal "NIL"))
  #@(global.set $nil-package (global.get $cl-package))
  #@(local.set $names (call $unpack-bytes
    (array.new_data $bootstrap-bytes $bootstrap-name-data (i32.const 0)
      (i32.const ,(length (compress-runtime-library-bytes (bootstrap-public-symbol-bytes)))))
    (i32.const ,(length (bootstrap-public-symbol-bytes)))))
  #@(data.drop $bootstrap-name-data)
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $id) (i32.const ,(length *runtime-symbols*))))
    (local.set $kind (array.get_u $bootstrap-names (local.get $names) (local.get $position)))
    (call $bootstrap-symbol-name (local.get $names) (i32.add (local.get $position) (i32.const 1)) (local.get $name))
    (local.set $position) (local.set $name)
    (call $bootstrap-symbol (local.get $id) (local.get $name)
      (if (result (ref null eq)) (i32.eq (i32.and (local.get $kind) (i32.const 3)) (i32.const 1))
        (then (global.get $keyword-package))
        (else (if (result (ref null eq)) (i32.eq (i32.and (local.get $kind) (i32.const 3)) (i32.const 2))
          (then (global.get $mop-package))
          (else (if (result (ref null eq)) (i32.eq (i32.and (local.get $kind) (i32.const 3)) (i32.const 3))
            (then (global.get $implementation-package)) (else (global.get $cl-package)))))))
      (i32.and (local.get $kind) (i32.const 12)))
    ;; F is unused by symbols. A scope marker lets ordinary applications use
    ;; APPLY's dynamic boundary without a second save/restore in EVAL.
    (local.set $id (i32.add (local.get $id) (i32.const 1))) (br $next)))
  #@(call $use-package (global.get $cl-package) (global.get $current-package))
  #@(call $use-package (global.get $implementation-package) (global.get $current-package))
  #@(call $use-package (global.get $cl-package) (global.get $implementation-package))
  #@(call $initialize-symbol-functions)
  #@(global.set $cl-kernel-functions-ready (i32.const 1))
  #@(call $initialize-random)
  #@(call $initialize-conditions)
  #@(call $use-package (global.get $cl-package) (global.get $mop-package))
  ;; Keep condition classes and symbol identities available while the adapter
  ;; validates the saved graph. Its roots supply the installed Lisp libraries.
  #@(if (local.get $restore)
    (then (call $initialize-loop-symbols))
    (else (call $initialize-loop)))
  #@(call $initialize-character-properties)
  #@(if (local.get $restore)
    (then (call $initialize-clos-symbols)
      (global.set $debug-ready (i32.const 1))
      (call $clear-values))
    (else (call $initialize-clos)))
  #@(data.drop $cold-library-data))

(define-runtime-function $resolve-symbol
    (($length i32) ($mode i32))
    (i32)
  (:export "resolve-symbol")
  (:locals ($args :nullable-object)
           ($p :nullable-object)
           ($symbol :nullable-object))
  #@(global.set $cursor (i32.const 0))
  #@(global.set $limit (local.get $length))
  #@(local.set $args (call $read))
  #@(call $clear-values)
  #@(if (i32.eq (local.get $mode) (i32.const 2))
      (then (local.set $symbol (call $new-symbol (call $car (local.get $args)) (ref.null eq))))
      (else
        (local.set $p (call $car (call $cdr (local.get $args))))
        (if (ref.is_null (local.get $p)) (then (local.set $p (call $active-package)))
            (else (local.set $p (call $require-package (local.get $p)))))
        (if (local.get $mode)
            (then (local.set $symbol (call $find-symbol (call $car (local.get $args)) (local.get $p)))
                  ,(wat-fail-when #@(i32.ne (call $id (call $secondary-value)) (i32.const ,(runtime-symbol-id :external))) :invalid-package))
            (else (local.set $symbol (call $intern (call $car (local.get $args)) (local.get $p)))))))
  #@(global.set $cursor (i32.const 0))
  #@(call $write32 (i32.const 14))
  #@(call $write (call $value-list (local.get $symbol)))
  #@(global.get $cursor))

(defun $collect-package-symbols-cl ()
  (runtime-function-definition '$collect-package-symbols-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$collect-package-symbols-cl 'miricl-runtime:collect-package-symbols
      :interruptible t :fixed-callbacks '((2 %%package-node-ref) (3 %%package-present-entry))))))

(define-runtime-function $package-symbols (($p :nullable-object) ($external i32)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $collect-package-symbols-cl (local.get $p)
    (if (result (ref null eq)) (local.get $external) (then (call $int (i32.const 1))) (else (ref.null eq)))
    (call $package-entry-function (i32.const 0)) (call $package-entry-function (i32.const 1))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(define-runtime-function $package-symbol-list (($package :nullable-object) ($mode i32)) (:nullable-object)
  #@(if (i32.eq (local.get $mode) (i32.const 2))
    (then (return (call $all-symbols))))
  #@(call $package-symbols (call $require-package (local.get $package))
    (local.get $mode)))

(defun $make-package-iteration-state-cl ()
  (runtime-function-definition '$make-package-iteration-state-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$make-package-iteration-state-cl 'miricl-runtime:make-package-iteration-state
      :interruptible t :fixed-callbacks '((2 %%package-node-ref))))))

(define-runtime-function $package-iterator-state (($packages :nullable-object) ($mask i32)) (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $make-package-iteration-state-cl (local.get $packages)
    (call $int (local.get $mask)) (call $package-entry-function (i32.const 0))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(define-runtime-function $package-cursor-count (($x :nullable-object)) (i32)
  ;; The unsigned bounds below reject both negative counts and this
  ;; sentinel. Never signal while probing outside an application frame.
  #@(if (i32.eqz (ref.test (ref i31) (local.get $x))) (then (return (i32.const -1))))
  #@(i31.get_u (ref.cast (ref i31) (local.get $x))))

(define-runtime-function $package-iterator-next (($state :nullable-object)) (:nullable-object)
  #@(return_call $package-iterator-step (local.get $state) (i32.const 0)))

;; Zero units means the ordinary, framed iterator. Positive units include
;; the step checkpoint and any outstanding CALL and APPLY observations.
;; Only a present hit can commit while probing. NIL leaves the cursor,
;; budget and values unchanged for ordinary dispatch on a miss.
(define-runtime-function $package-iterator-step
    (($state :nullable-object) ($units i32)) (:nullable-object)
  (:locals ($data (ref $vector)) ($sources (ref $vector))
           ($source :nullable-object) ($owner :nullable-object) ($used :nullable-object)
           ($package :nullable-object) ($pending :nullable-object) ($cell :nullable-object)
           ($record :nullable-object) ($tail :nullable-object) ($symbol :nullable-object)
           ($status :nullable-object) ($hidden :nullable-object) ($entry (ref $obj)) ($capacity i32)
           ($mask i32) ($group i32) ($remaining i32) ($left i32) ($flag i32) ($hit i32))
  ;; #(mask sources group pending remaining). A group starts at (NIL, 0).
  ;; LIST-LENGTH-NATIVE checks the initial spine without servicing Lisp.
  ;; Validate each successive cell and publish progress before polling.
  ;; ADD-ENTRY grows the index to cover every present entry, so its physical
  ;; capacity bounds even a subsequently forged count or circular suffix.
  #@(block $miss (block $invalid (loop $next
    (if (i32.and (i32.eqz (local.get $units)) (global.get $thread-active))
      (then (call $thread-checkpoint)))
    ,(cursor-vector-wat '$data '(local.get $state) 5)
    (br_if $invalid (i32.ne (call $vector-length (local.get $data)) (i32.const 5)))
    (local.set $mask (call $package-cursor-count (array.get $vector (local.get $data) (i32.const 0))))
    (br_if $invalid (i32.ge_u (i32.sub (local.get $mask) (i32.const 1)) (i32.const 7)))
    ,(cursor-vector-wat '$sources '(array.get $vector (local.get $data) (i32.const 1)))
    (local.set $group (call $package-cursor-count (array.get $vector (local.get $data) (i32.const 2))))
    (local.set $pending (array.get $vector (local.get $data) (i32.const 3)))
    (local.set $remaining (call $package-cursor-count (array.get $vector (local.get $data) (i32.const 4))))
    (br_if $invalid (i32.ne (ref.is_null (local.get $pending)) (i32.eqz (local.get $remaining))))
    (br_if $invalid (i32.gt_u (local.get $group) (call $vector-length (local.get $sources))))
    (if (i32.eq (local.get $group) (call $vector-length (local.get $sources)))
      (then (br_if $miss (local.get $units))
            (br_if $invalid (local.get $remaining)) (call $clear-values) (return (ref.null eq))))
    (local.set $source (array.get $vector (local.get $sources) (local.get $group)))
    (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $source))))
    (local.set $owner (struct.get $cons $car (ref.cast (ref $cons) (local.get $source))))
    (local.set $used (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $source))))
    (if (ref.is_null (local.get $used))
      (then (br_if $invalid (i32.eqz (i32.and (local.get $mask) (i32.const 3))))
            (local.set $package (local.get $owner)))
      (else (br_if $miss (local.get $units))
            (br_if $invalid (i32.eqz (i32.and (local.get $mask) (i32.const 4))))
            (br_if $invalid (i32.ne (call $tag (local.get $owner)) (i32.const 12)))
            (local.set $package (local.get $used))))
    (local.set $cell (local.get $pending))
    (local.set $left (local.get $remaining))
    (if (ref.is_null (local.get $cell))
      (then (br_if $miss (local.get $units))
            (local.set $cell (call $package-node-ref (local.get $package) (i32.const 7) (ref.null eq)))
            (local.set $left (call $package-cursor-count (call $list-length-native (local.get $cell))))))
    (local.set $capacity (array.len (br_on_null $miss
      (call $package-index-table (local.get $package) (local.get $units)))))
    (br_if $invalid (i32.or (i32.gt_u (local.get $capacity) (i32.const 1073741823))
                            (i32.gt_u (local.get $left) (local.get $capacity))))
    (local.set $hit (i32.const 0))
    (local.set $tail (ref.null eq))
    (if (local.get $left) (then
      (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $cell))))
      (local.set $record (struct.get $cons $car (ref.cast (ref $cons) (local.get $cell))))
      (local.set $tail (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $cell))))
      (local.set $left (i32.sub (local.get $left) (i32.const 1)))
      (br_if $invalid (i32.ne (ref.is_null (local.get $tail)) (i32.eqz (local.get $left))))
      (if (local.get $left) (then
        (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $tail))))
        (br_if $invalid (ref.eq (local.get $cell) (local.get $tail)))))
      ;; Reuse selector 4's checked entry for the symbol and access flag.
      (local.set $entry (br_on_null $miss
        (call $package-node-header (local.get $record) (i32.const 13) (local.get $units))))
      (if (local.get $units)
        (then
          (local.set $symbol (struct.get $obj $a (local.get $entry)))
          (if (i32.eqz (ref.is_null (local.get $symbol))) (then
            (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $symbol))))
            (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $symbol))) (i32.const 6))))))
        (else (local.set $symbol (call $package-entry-symbol (local.get $entry)))))
      (local.set $flag (struct.get $obj $n (local.get $entry)))
      (if (ref.is_null (local.get $used))
        (then (local.set $hit (i32.and (local.get $mask) (local.get $flag))))
        (else (if (i32.eq (local.get $flag) (i32.const 2)) (then
          ;; A present name hides the export even if the symbols are EQ.
          ;; PRESENT can service an interrupt which consumes this cursor.
          (local.set $hidden (call $present (call $symbol-name (local.get $symbol)) (local.get $owner)))
          ,@(loop for saved in '((ref.i31 (local.get $mask)) (local.get $sources)
                                 (ref.i31 (local.get $group)) (local.get $pending)
                                 (ref.i31 (local.get $remaining)))
                  for i from 0 collect
              `(br_if $next (i32.eqz (ref.eq ,saved (array.get $vector (local.get $data) (i32.const ,i))))))
          (br_if $next (i32.eqz (ref.eq (local.get $source) (array.get $vector (local.get $sources) (local.get $group)))))
          (br_if $next (i32.eqz (ref.eq (local.get $owner) (call $car (local.get $source)))))
          (br_if $next (i32.eqz (ref.eq (local.get $used) (call $cdr (local.get $source)))))
          (br_if $next (i32.eqz (ref.eq (local.get $record) (call $car (local.get $cell)))))
          (br_if $next (i32.eqz (ref.eq (local.get $tail) (call $cdr (local.get $cell)))))
          (br_if $next (i32.eqz (ref.eq (local.get $symbol)
            (call $package-node-ref (local.get $record) (i32.const 4) (ref.null eq)))))
          (br_if $next (i32.ne (local.get $flag) (call $value-n (local.get $record))))
          (local.set $hit (ref.is_null (local.get $hidden)))))))))
    (if (local.get $units) (then
      (br_if $miss (i32.eqz (local.get $hit)))
      ,(native-bounded-work-debit-wat '(local.get $units))))
    (if (i32.eqz (local.get $left))
      (then (array.set $vector (local.get $data) (i32.const 2)
              (ref.i31 (i32.add (local.get $group) (i32.const 1))))))
    (array.set $vector (local.get $data) (i32.const 3) (local.get $tail))
    (array.set $vector (local.get $data) (i32.const 4) (ref.i31 (local.get $left)))
    (br_if $next (i32.eqz (local.get $hit)))
    (local.set $status (call $symbol
      (if (result i32) (ref.is_null (local.get $used))
        (then (select (i32.const ,(runtime-symbol-id :internal)) (i32.const ,(runtime-symbol-id :external))
                (i32.eq (local.get $flag) (i32.const 1))))
        (else (i32.const ,(runtime-symbol-id :inherited))))))
    (call $restore-values (local.get $symbol) (local.get $status)
      (array.new_fixed $secondary-values 7
        (local.get $symbol) (local.get $status) (local.get $owner)
        (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq))
      (i32.const 4))
    (return (call $symbol (i32.const 1)))))
    (if (i32.eqz (local.get $units)) (then ,(wat-fail :malformed-form))))
  #@(ref.null eq))

(defun $collect-all-package-symbols-cl ()
  (runtime-function-definition '$collect-all-package-symbols-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$collect-all-package-symbols-cl 'miricl-runtime:collect-all-package-symbols
      :interruptible t :fixed-callbacks '((1 %%package-node-ref))))))

(define-runtime-function $all-symbols () (:nullable-object)
  (:locals ($values :nullable-object) ($result :nullable-object) ($count i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $result (call $collect-all-package-symbols-cl (global.get $packages)
    (call $package-entry-function (i32.const 0))))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $result))

(defun $package-fold-name-cl ()
  (runtime-function-definition '$package-fold-name-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-fold-name-cl 'miricl-runtime:package-fold-name))))

(define-runtime-function $package-fold-function () (:nullable-object)
  #@(call $initialize-case-string-functions)
  #@(array.get $vector (call $vector-data (global.get $case-string-functions)) (i32.const 2)))

(defun $package-name-contains-folded-cl ()
  (runtime-function-definition '$package-name-contains-folded-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$package-name-contains-folded-cl 'miricl-runtime:package-name-contains-folded-p :result :truth))))

(define-runtime-function $name-contains-folded (($pattern :digits) ($name :nullable-object)) (i32)
  #@(call $package-name-contains-folded-cl (call $text (local.get $pattern)) (local.get $name)
    (call $package-fold-function)))

(defun $filter-apropos-symbols-cl ()
  (runtime-function-definition '$filter-apropos-symbols-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$filter-apropos-symbols-cl 'miricl-runtime:filter-apropos-symbols))))

(define-runtime-function $apropos-list (($string :nullable-object) ($package :nullable-object)) (:nullable-object)
  (:locals ($pattern :nullable-object) ($symbols :nullable-object) ($result :nullable-object))
  #@(local.set $string (call $string-contents (call $string-designator (local.get $string))))
  #@(local.set $pattern (call $package-fold-name-cl (local.get $string) (call $package-fold-function)))
  #@(local.set $symbols (if (result (ref null eq)) (ref.is_null (local.get $package))
    (then (call $all-symbols))
    (else (call $package-symbols (call $require-package (local.get $package)) (i32.const 0)))))
  ;; Enumeration owns a fresh spine, so the CL filter can reuse its cells.
  #@(local.set $result (call $filter-apropos-symbols-cl (local.get $pattern) (local.get $symbols)
    (call $package-fold-function)))
  #@(call $clear-values)
  #@(local.get $result))

(defun $check-defpackage-cl ()
  (runtime-function-definition '$check-defpackage-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$check-defpackage-cl 'miricl-runtime:check-package-options))))

(define-runtime-function $check-defpackage (($options :nullable-object)) ()
  (:locals ($values :nullable-object) ($count i32))
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(drop (call $check-defpackage-cl (local.get $options)))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count)))

(define-runtime-function $defpackage-import
    (($name :nullable-object) ($source :nullable-object) ($target :nullable-object) ($shadow i32)) ()
  (:locals ($symbol :nullable-object))
  #@(local.set $symbol (call $find-symbol (call $string-designator (local.get $name)) (local.get $source)))
  #@(if (ref.is_null (call $secondary-value))
    (then
      ;; Continuing skips the missing name; never intern into the source.
      (drop (call $condition-apply (i32.const ,(runtime-symbol-id 'cerror))
        (call $cons ,(wat-text-literal "Skip this missing import.")
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'package-error)))
            (call $cons (call $symbol (i32.const ,(runtime-symbol-id :package)))
              (call $cons (local.get $source) (ref.null eq)))))))
      (return)))
  #@(call $import (local.get $symbol) (local.get $target) (local.get $shadow) (ref.null $objects)))

(define-runtime-function $defpackage-local-names
    (($options :nullable-object) ($p :nullable-object)) (:nullable-object)
  (:locals ($names :nullable-object) ($items :nullable-object)
           ($pair :nullable-object) ($target :nullable-object) ($name :nullable-object))
  #@(if (i32.eqz (ref.is_null (local.get $p)))
    (then (local.set $names (array.get $objects (global.get $package-local-names) (call $value-n (local.get $p))))))
  ;; CHECK-DEFPACKAGE has validated every finite nested pair before this scan.
  #@(block $done (loop $option (br_if $done (ref.is_null (local.get $options)))
    (local.set $pair (call $car (local.get $options)))
    (if (i32.eq (call $id (call $car (local.get $pair))) (i32.const ,(runtime-symbol-id :local-nicknames)))
      (then
        (local.set $items (call $cdr (local.get $pair)))
        (block $names-done (loop $next (br_if $names-done (ref.is_null (local.get $items)))
          (local.set $pair (call $car (local.get $items)))
          (local.set $name (call $string-contents (call $string-designator (call $car (local.get $pair)))))
          ;; Declaration targets use global names independently of active aliases.
          (local.set $target (call $find-global-package (call $car (call $cdr (local.get $pair)))))
          ,(wat-fail-when #@(ref.is_null (local.get $target)) :invalid-package)
          (local.set $names (call $cons (call $cons (local.get $name) (local.get $target)) (local.get $names)))
          (local.set $items (call $cdr (local.get $items))) (br $next)))))
    (local.set $options (call $cdr (local.get $options))) (br $option)))
  #@(return_call $copy-package-local-names-cl (local.get $names)))

(define-runtime-function $defpackage
    (($name :nullable-object) ($options :nullable-object))
    (:nullable-object)
  (:locals ($p :nullable-object)
           ($scan :nullable-object)
           ($option :nullable-object)
           ($items :nullable-object)
           ($source :nullable-object)
           ($symbol :nullable-object)
           ($nicknames :nullable-object)
           ($local-names :nullable-object)
           ($nicknames-p i32)
           ($id i32)
           ($pass i32)
           ($use-specified i32))
  #@(call $check-defpackage (local.get $options))
  #@(local.set $p (call $find-package (local.get $name)))
  #@(call $check-package-write (local.get $p) ,(wat-text-literal "DEFPACKAGE"))
  #@(local.set $local-names (call $defpackage-local-names (local.get $options) (local.get $p)))
  #@(if (ref.is_null (local.get $p)) (then (local.set $p (call $make-package (local.get $name) (ref.null eq)))))
  #@(array.set $objects (global.get $package-local-names) (call $value-n (local.get $p)) (local.get $local-names))
  #@(block $done (loop $passes
    (local.set $scan (local.get $options))
    (block $options-done (loop $next (br_if $options-done (ref.is_null (local.get $scan)))
      (local.set $option (call $car (local.get $scan))) (local.set $id (call $id (call $car (local.get $option))))
      (local.set $items (call $cdr (local.get $option)))
      (if (i32.eqz (local.get $pass))
          (then
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :nicknames)))
                (then (local.set $nicknames-p (i32.const 1))
                  (local.set $nicknames (call $reverse-onto (local.get $items) (local.get $nicknames) (i32.const 0)))))
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :documentation)))
                (then (call $arity (local.get $items) (i32.const 1) (i32.const 1))
                      (struct.set $obj $c (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p)))) (call $car (local.get $items)))))
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :use))) (then (local.set $use-specified (i32.const 1))))
            ))
      (if (i32.eq (local.get $pass) (i32.const 1))
          (then
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :shadow)))
                (then (block $items-done (loop $item (br_if $items-done (ref.is_null (local.get $items)))
                  (call $shadow (call $car (local.get $items)) (local.get $p))
                  (local.set $items (call $cdr (local.get $items))) (br $item)))))
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :shadowing-import-from)))
                (then (local.set $source (call $require-package (call $car (local.get $items))))
                      (local.set $items (call $cdr (local.get $items)))
                      (block $items-done (loop $item (br_if $items-done (ref.is_null (local.get $items)))
                        (call $defpackage-import (call $car (local.get $items)) (local.get $source) (local.get $p) (i32.const 1))
                        (local.set $items (call $cdr (local.get $items))) (br $item)))))))
      (if (i32.and (i32.eq (local.get $pass) (i32.const 2)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :use))))
          (then (block $items-done (loop $item (br_if $items-done (ref.is_null (local.get $items)))
            (call $use-package (call $require-package (call $car (local.get $items))) (local.get $p))
            (local.set $items (call $cdr (local.get $items))) (br $item)))))
      (if (i32.and (i32.eq (local.get $pass) (i32.const 3)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :import-from))))
          (then (local.set $source (call $require-package (call $car (local.get $items))))
                (local.set $items (call $cdr (local.get $items)))
                (block $items-done (loop $item (br_if $items-done (ref.is_null (local.get $items)))
                  (call $defpackage-import (call $car (local.get $items)) (local.get $source) (local.get $p) (i32.const 0))
                  (local.set $items (call $cdr (local.get $items))) (br $item)))))
      (if (i32.or (i32.and (i32.eq (local.get $pass) (i32.const 3)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :intern))))
                  (i32.and (i32.eq (local.get $pass) (i32.const 4)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :export)))))
          (then (block $items-done (loop $item (br_if $items-done (ref.is_null (local.get $items)))
            (local.set $symbol (call $intern (call $string-designator (call $car (local.get $items))) (local.get $p)))
            (if (i32.eq (local.get $pass) (i32.const 4)) (then (call $export (local.get $symbol) (local.get $p) (i32.const 1))))
            (local.set $items (call $cdr (local.get $items))) (br $item)))))
      (local.set $scan (call $cdr (local.get $scan))) (br $next)))
    (if (i32.and (i32.eqz (local.get $pass)) (local.get $nicknames-p))
      (then (call $rename-package (local.get $p) (call $car (struct.get $obj $a (ref.cast (ref $obj) (local.get $p)))) (local.get $nicknames))))
    (if (i32.eq (local.get $pass) (i32.const 1))
        (then (global.set $package-visibility (ref.null $objects))
              (struct.set $obj $a (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p)))) (ref.null eq))
              (if (i32.eqz (local.get $use-specified)) (then (call $use-package (global.get $cl-package) (local.get $p))))))
    (local.set $pass (i32.add (local.get $pass) (i32.const 1)))
    (br_if $passes (i32.lt_u (local.get $pass) (i32.const 5)))))
  #@(call $clear-values)
  #@(local.get $p))

(define-runtime-function $package-apply
    (($id i32) ($args :nullable-object))
    (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $package-apply1 (local.get $id) (local.get $args)))
  #@(if (i32.and (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'intern)))
      (i32.and (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'find-symbol)))
               (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'values))))) (then (call $clear-values)))
  #@(local.get $result))

(defun $find-all-package-symbols-cl ()
  (runtime-function-definition '$find-all-package-symbols-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$find-all-package-symbols-cl 'miricl-runtime:find-all-package-symbols))))

(define-runtime-function $package-apply1
    (($id i32) ($args :nullable-object))
    (:nullable-object)
  (:locals ($a :nullable-object)
           ($b :nullable-object)
           ($rest :nullable-object)
           ($p :nullable-object)
           ($item :nullable-object)
           ($result :nullable-object)
           ($options :nullable-object)
           ($nicknames :nullable-object)
           ($uses :nullable-object) ($left i32) ($mode i32) ($index (ref null $objects)))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $rest (call $cdr (local.get $args)))
  #@(local.set $b (call $car (local.get $rest)))
  (wat-symbol-case #@(local.get $id)
    (values
      #@(return (call $snapshot-values (local.get $args))))
    (make-package
      (wat-arity 1 2147483647)
      ;; Resolve the leftmost option, including an explicit :USE NIL. Check
      ;; the entire list before publishing any package or nickname.
      #@(if (i32.eqz (ref.is_null (local.get $rest)))
        (then
          (drop (call $check-keywords-native (local.get $rest)
            (call $cons2 (call $symbol (i32.const ,(runtime-symbol-id :nicknames)))
                         (call $symbol (i32.const ,(runtime-symbol-id :use))) (ref.null eq))
            (i32.const 0)))
          (local.set $nicknames (call $car (call $checked-property-cell
            (local.get $rest) (call $symbol (i32.const ,(runtime-symbol-id :nicknames))))))
          (local.set $options (call $checked-property-cell
            (local.get $rest) (call $symbol (i32.const ,(runtime-symbol-id :use)))))))
      #@(local.set $uses (if (result (ref null eq)) (ref.is_null (local.get $options))
        (then (call $cons (global.get $cl-package) (ref.null eq)))
        (else (call $car (local.get $options)))))
      #@(local.set $p (call $make-package (local.get $a) (local.get $nicknames)))
      #@(block $done (loop $next (br_if $done (ref.is_null (local.get $uses)))
        (call $use-package (call $require-package (call $car (local.get $uses))) (local.get $p))
        (local.set $uses (call $cdr (local.get $uses))) (br $next)))
      #@(return (local.get $p)))
    (find-package
      (wat-arity 1)
      #@(return (call $find-package (local.get $a))))
    (list-all-packages
      (wat-arity 0)
      #@(return (call $live-packages-cl (global.get $packages) (call $package-kernel-function (i32.const 0)))))
    (rename-package
      (wat-arity 2 3)
      #@(local.set $p (call $require-package (local.get $a)))
      #@(call $rename-package (local.get $p) (local.get $b) (call $car (call $cdr (local.get $rest))))
      #@(return (local.get $p)))
    (delete-package
      (wat-arity 1)
      #@(local.set $p (call $find-package (local.get $a)))
      #@(if (ref.is_null (local.get $p))
        (then (call $package-cerror ,(wat-text-literal "Ignore the missing package.") (local.get $a)
                ,(clos-library-reference :unknown-package) (local.get $a))
          (return (ref.null eq))))
      #@(return (call $bool (call $delete-package (local.get $p))))))
  (runtime-wat-forms (loop for function in '(package-name package-nicknames package-use-list package-used-by-list package-shadowing-symbols)
          for expression in '((call $car (struct.get $obj $a (ref.cast (ref $obj) (local.get $p))))
                              (call $cdr (struct.get $obj $a (ref.cast (ref $obj) (local.get $p))))
                              (struct.get $obj $a (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p)))))
                              (call $used-by (local.get $p))
                              (struct.get $obj $b (ref.cast (ref $obj) (struct.get $obj $c (ref.cast (ref $obj) (local.get $p)))))) collect
      `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id function)))
           (then ,(wat-arity 1)
                 (local.set $p (call $find-package (local.get $a)))
                 ,(wat-fail-when #@(ref.is_null (local.get $p)) :invalid-package)
                 (return ,expression)))))
  (runtime-wat-forms (loop for function in '(symbol-name symbol-package make-symbol symbolp keywordp packagep)
          for expression in '((call $symbol-name (local.get $a)) (call $symbol-home (local.get $a))
                              (call $new-symbol (local.get $a) (ref.null eq))
                              (call $bool (call $symbolp (local.get $a))) (call $bool (call $keywordp (local.get $a)))
                              (call $bool (i32.eq (call $tag (local.get $a)) (i32.const 12)))) collect
      `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id function)))
           (then ,(wat-arity 1) (return ,expression)))))
  ;; APPLY's list spine can carry unchecked elements, even on an identity hit.
  (runtime-wat-forms (loop for function in '(eq eql equal)
          for expression in '((call $native-eq-test (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b)))
                              (call $native-eql-test (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b)))
                              (call $object-equal (local.get $a) (local.get $b))) collect
      `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id function)))
           (then ,(wat-arity 2) (return (call $bool ,expression))))))
  (wat-symbol-case #@(local.get $id)
    (find-all-symbols
      (wat-arity 1)
      #@(local.set $a (call $string-contents (call $string-designator (local.get $a))))
      #@(local.set $result (call $find-all-package-symbols-cl (local.get $a) (global.get $packages)
        (array.new_fixed $vector 3
          (call $package-kernel-function (i32.const 0)) (call $package-kernel-function (i32.const 3)) (ref.null eq))))
      #@(call $clear-values)
      #@(return (local.get $result))))
  (wat-arity 1 2)
  #@(local.set $p (if (result (ref null eq)) (ref.is_null (local.get $rest))
                   (then (call $active-package)) (else (call $require-package (local.get $b)))))
  (wat-symbol-case #@(local.get $id)
    (intern
      #@(return (call $intern (local.get $a) (local.get $p))))
    (find-symbol
      #@(return (call $find-symbol (local.get $a) (local.get $p))))
    (unintern
      #@(return (call $bool (call $unintern (local.get $a) (local.get $p))))))
  #@(local.set $rest (call $as-list (local.get $a)))
  #@(local.set $left (call $length (local.get $rest)))
  #@(local.set $mode (select (i32.const 2)
    (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'shadowing-import)))
    (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'shadow)))))
  #@(if (local.get $mode)
    (then (local.set $index (call $package-shadow-index (local.get $p) (local.get $left)))))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $rest)))
    ,(wat-fail-when #@(i32.eqz (local.get $left)) :malformed-form)
    (local.set $left (i32.sub (local.get $left) (i32.const 1)))
    (if (global.get $thread-active) (then (call $thread-checkpoint)))
    (local.set $item (call $car (local.get $rest)))
    (if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'export)))
                (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unexport))))
        (then (call $export (local.get $item) (local.get $p) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'export))))))
    (if (i32.or (local.get $mode) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'import))))
        (then (call $import (local.get $item) (local.get $p) (local.get $mode) (local.get $index))))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'use-package))) (then (call $use-package (call $require-package (local.get $item)) (local.get $p))))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unuse-package))) (then (call $unuse-package (call $require-package (local.get $item)) (local.get $p))))
    (local.set $rest (call $cdr (local.get $rest))) (br $next)))
  #@(call $symbol (i32.const 1)))

(define-runtime-section package-runtime-wat ()
  #@(type $bootstrap-bytes (array i8))
  #@(type $bootstrap-names (array (mut i8)))
  #@(data $bootstrap-name-data ,(runtime-library-data
    (compress-runtime-library-bytes (bootstrap-public-symbol-bytes))))
  #@(type $package-indexes (array (mut (ref null $objects))))
  #@(global $package-visibility (mut (ref null $objects)) (ref.null $objects))
  #@(global $package-indexes (mut (ref $package-indexes))
    (array.new_default $package-indexes (i32.const 16)))
  #@(global $mop-package (mut (ref null eq)) (ref.null eq))
  #@(global $implementation-package (mut (ref null eq)) (ref.null eq))
  #@(global $packages (mut (ref null eq)) (ref.null eq))
  #@(global $package-entry-functions (mut (ref null eq)) (ref.null eq))
  #@(global $package-kernel-functions (mut (ref null eq)) (ref.null eq))
  #@(global $package-local-names (mut (ref $objects)) (array.new_default $objects (i32.const 0)))
  #@(global $cl-package (mut (ref null eq)) (ref.null eq))
  #@(global $keyword-package (mut (ref null eq)) (ref.null eq))
  #@(global $package-bound (mut i32) (i32.const 1))
  #@(global $current-package (mut (ref null eq)) (ref.null eq))
  #@(global $dynamic-package (mut (ref null eq)) (ref.null eq))
  ($active-package)
  ($set-current-package)
  ($activate-bindings)
  ($unwind)
  #@(global $next-package (mut i32) (i32.const 1))
  ($package-by-id)
  ($find-global-package-name-cl) ($find-global-package) ($find-local-package-name-cl) ($find-package)
  ($require-package)
  ($package-name-bucket)
  ($initialize-package-index) ($rehash-package-index)
  ($package-node-header) ($package-index-table) ($package-entry-symbol)
  ($copy-package-local-names-cl) ($package-node-ref) ($package-node-ref-value) ($package-entry-primitive) ($package-entry-function)
  ($present-entry-cl) ($package-name-hash-cl) ($inherited-entry-cl) ($accessible-entry-cl)
  ($symbol-shadowed-cl) ($entry-conflict-cl)
  ($present)
  ($inherited)
  ($accessible)
  ($find-symbol)
  ($add-entry)
  ($intern)
  ($package-names-available-cl) ($names-available)
  ($bootstrap-package-name-list-cl) ($package-name-list-cl) ($name-list)
  ($package-cerror) ($make-package)
  ($shadowed)
  ($check-conflict)
  ($use-package)
  ($unuse-package)
  ($package-kernel-function) ($package-users-cl) ($used-by) ($live-packages-cl)
  ($observe-packages) ($package-lookup)
  ($checked-shadow-member) ($index-shadow) ($package-shadow-index) ($import)
  ($remove-present)
  ($unintern)
  ($shadow)
  ($export)
  ($rename-package)
  ($delete-package)
  ($bootstrap-symbol-name) ($bootstrap-symbol) ($bootstrap-private-symbols)
  ($initialize)
  ($resolve-symbol)
  ($collect-package-symbols-cl) ($package-symbols) ($package-symbol-list)
  ($make-package-iteration-state-cl) ($package-iterator-state) ($package-cursor-count)
  ($package-iterator-next) ($package-iterator-step)
  ($collect-all-package-symbols-cl) ($all-symbols) ($package-fold-name-cl) ($package-fold-function) ($package-name-contains-folded-cl) ($name-contains-folded)
  ($filter-apropos-symbols-cl) ($apropos-list)
  ($check-defpackage-cl) ($check-defpackage)
  ($defpackage-import) ($defpackage-local-names) ($defpackage)
  ($package-apply)
  ($find-all-package-symbols-cl) ($package-apply1))
