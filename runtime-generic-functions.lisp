;;;; Native cache hits and method invocation. Cache misses retain the MOP.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $generic-discriminator (($gf :nullable-object) ($function :nullable-object)) (:object)
  (wat-fail-when #@(i32.ne (call $tag (local.get $function)) (i32.const 8)) :malformed-form)
  #@(struct.new $generic-discriminator (call $allocate-object-tag (i32.const 8)) (i32.const 0)
    (struct.get $obj $f (ref.cast (ref $obj) (local.get $function))) (ref.null $digits)
    (local.get $function) (ref.null eq) (ref.null eq) (local.get $gf)))

(define-runtime-function $make-funcallable (($storage (ref $obj))) (:object)
  (:locals ($wrapper (ref $obj)))
  #@(local.set $wrapper (ref.cast (ref $obj)
    (call $node (i32.const 8) (i32.const 2147483645)
      (local.get $storage) (ref.null eq) (ref.null eq))))
  #@(struct.set $obj $b (local.get $wrapper)
    (struct.new $generic-state (call $allocate-object-tag (i32.const 23)) (i32.const 0)
      (f64.const 0) (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq)
      (local.get $wrapper)))
  #@(local.get $wrapper))

(define-runtime-function $funcallable-state (($wrapper :nullable-object)) (:nullable-object)
  (:locals ($state :nullable-object))
  #@(block $miss
    (if (i32.eqz (ref.test (ref $obj) (local.get $wrapper)))
      (then (drop (call $tag (local.get $wrapper))) (br $miss)))
    (if (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $wrapper))) (i32.const 63)) (i32.const 8))
      (then (drop (call $tag (local.get $wrapper))) (br $miss)))
    (br_if $miss (i32.ne (struct.get $obj $n (ref.cast (ref $obj) (local.get $wrapper))) (i32.const 2147483645)))
    (local.set $state (struct.get $obj $b (ref.cast (ref $obj) (local.get $wrapper))))
    (br_if $miss (i32.eqz (ref.test (ref $generic-state) (local.get $state))))
    (if (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $generic-state) (local.get $state))) (i32.const 63)) (i32.const 23))
      (then (drop (call $tag (local.get $state))) (br $miss)))
    (br_if $miss (i32.eqz (ref.eq (local.get $wrapper)
      (struct.get $generic-state $owner (ref.cast (ref $generic-state) (local.get $state))))))
    (return (local.get $state)))
  #@(ref.null eq))

;; The namespace and slot ID identify dependency domains. Generate both
;; mutation paths from one inventory: binding replacement and owner edits.
(defparameter *dispatch-protocol-binding-names*
  '(compute-applicable-methods compute-effective-method compute-discriminating-function))
(defparameter *slot-protocol-binding-names*
  '(class-slots class-finalized-p slot-definition-name slot-definition-allocation
    slot-definition-type slot-definition-initargs slot-definition-initfunction
    slot-boundp-using-class slot-value-using-class method-lambda-list class-default-initargs allocate-instance))
(defparameter *setf-slot-protocol-binding-names* '(slot-value-using-class))
(defparameter *constructor-protocol-binding-names* '(initialize-instance shared-initialize))

;; Only these two operations leave positive or negative permissions in
;; the allocation plan. MAKE-INSTANCE is selected anew at site admission.
;; A binding write has already matched its ID. On a token write, match
;; the actual owner against the current bindings, including aliases.
(define-runtime-function $clear-constructor-plans (($owner :nullable-object)) ()
  #@(if (ref.is_null (global.get $constructor-plans)) (then (return)))
  #@(block $clear
    (br_if $clear (ref.is_null (local.get $owner)))
    ,@(loop for name in *constructor-protocol-binding-names* collect
        `(br_if $clear (ref.eq (local.get $owner)
          (call $symbol-index-get (global.get $function-bindings)
            (i32.const ,(runtime-symbol-id name))))))
    (return))
  #@(global.set $constructor-plans (ref.null $objects))
  #@(global.set $constructor-site-rows (ref.null $objects)))

(define-runtime-function $live-dispatch-protocol-p (($owner :nullable-object)) (i32)
  #@(if (ref.is_null (local.get $owner)) (then (return (i32.const 0))))
  (runtime-wat-forms
    (loop for name in *dispatch-protocol-binding-names* collect
      `(if (ref.eq (local.get $owner)
               (call $symbol-index-get (global.get $function-bindings)
                 (i32.const ,(runtime-symbol-id name))))
           (then (return (i32.const 1))))))
  #@(i32.const 0))

(define-runtime-function $clos-protocol-changed (($dispatch i32) ($slot i32)) ()
  #@(if (i32.eqz (i32.or (local.get $dispatch) (local.get $slot))) (then (return)))
  #@(if (i32.eqz (array.len (global.get $clos-library-symbols))) (then (return)))
  #@(if (i32.eqz (call $boundp ,(clos-library-reference '%booting))) (then (return)))
  #@(if (i32.eqz (ref.is_null (call $symbol-value ,(clos-library-reference '%booting)))) (then (return)))
  #@(if (local.get $dispatch)
    (then
      (global.set $generic-protocol-dirty (i32.const 1))
      (global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
      (global.set $slot-access-token (global.get $generic-dispatch-version)))
    (else (global.set $slot-access-token (call $cons (ref.null eq) (ref.null eq))))))

(define-runtime-function $clos-protocol-binding-changed (($id i32) ($setf i32)) ()
  #@(if (local.get $setf)
    (then
      ,(runtime-wat-forms
         (loop for name in *setf-slot-protocol-binding-names* collect
           `(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id name)))
               (then (return_call $clos-protocol-changed (i32.const 0) (i32.const 1))))))
      (return)))
  (wat-symbol-dispatch (runtime-wat-sequence #@(local.get $id))
    (list
      (cons *dispatch-protocol-binding-names*
        (runtime-wat-sequence #@(return_call $clos-protocol-changed (i32.const 1) (i32.const 1))))
      (cons *constructor-protocol-binding-names*
        (runtime-wat-sequence #@(return_call $clear-constructor-plans (ref.null eq))))
      (cons *slot-protocol-binding-names*
        (runtime-wat-sequence #@(return_call $clos-protocol-changed (i32.const 0) (i32.const 1)))))))

(define-runtime-function $clos-protocol-owner-changed (($owner (ref $obj))) ()
  (:locals ($dispatch i32) ($slot i32))
  #@(local.set $dispatch (call $live-dispatch-protocol-p (local.get $owner)))
  (runtime-wat-forms
    (loop for (global names) in
          `(($function-bindings ,*slot-protocol-binding-names*)
            ($setf-bindings ,*setf-slot-protocol-binding-names*))
          append
          (loop for name in names collect
            `(local.set $slot (i32.or (local.get $slot) (ref.eq (local.get $owner)
                 (call $symbol-index-get (global.get ,global) (i32.const ,(runtime-symbol-id name)))))))))
  #@(return_call $clos-protocol-changed (local.get $dispatch) (local.get $slot)))

;; Snapshot both views at one observation, after layout work and before
;; ALLOCATE-INSTANCE or slot callbacks. Values keep their identities.
(define-runtime-function $copy-instance-storage (($storage (ref $obj))) (:object)
  (:locals ($source-values (ref $objects)) ($dest-values (ref $objects)) ($root :nullable-object) ($scan :nullable-object) ($slow :nullable-object)
           ($pair (ref $cons)) ($copy :nullable-object) ($tail :nullable-object)
           ($key-cell (ref $cons)) ($value-cell (ref $cons)) ($advance i32))
  #@(if (ref.test (ref $objects) (struct.get $obj $b (local.get $storage)))
    (then
      (local.set $source-values (ref.as_non_null (call $dense-values (local.get $storage))))
      (local.set $dest-values (array.new_default $objects (array.len (local.get $source-values))))
      (array.copy $objects $objects (local.get $dest-values) (i32.const 0) (local.get $source-values) (i32.const 0)
        (array.len (local.get $source-values)))
      (return (call $node (i32.const 23) (i32.const 0) (struct.get $obj $a (local.get $storage))
        (struct.get $obj $b (local.get $storage)) (local.get $dest-values)))))
  #@(local.set $scan (struct.get $obj $b (local.get $storage)))
  #@(local.set $slow (local.get $scan))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $scan)))
    (if (i32.eqz (ref.test (ref $cons) (local.get $scan)))
      (then ,(wat-fail :malformed-form)))
    (local.set $key-cell (ref.cast (ref $cons) (local.get $scan)))
    (local.set $scan (struct.get $cons $cdr (local.get $key-cell)))
    (if (i32.eqz (ref.test (ref $cons) (local.get $scan)))
      (then ,(wat-fail :malformed-form)))
    (local.set $pair (ref.cast (ref $cons) (local.get $scan)))
    (local.set $value-cell (struct.new $cons (i32.const 0) (struct.get $cons $car (local.get $pair)) (ref.null eq)))
    (local.set $copy (call $cons (struct.get $cons $car (local.get $key-cell)) (local.get $value-cell)))
    (if (ref.is_null (local.get $tail))
      (then (local.set $root (local.get $copy)))
      (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (local.get $copy))))
    (local.set $tail (local.get $value-cell))
    (local.set $scan (struct.get $cons $cdr (local.get $pair)))
    (if (local.get $advance)
      (then (local.set $slow (call $cdr (call $cdr (local.get $slow))))))
    (local.set $advance (i32.eqz (local.get $advance)))
    (if (i32.and (i32.eqz (ref.is_null (local.get $scan))) (ref.eq (local.get $scan) (local.get $slow)))
      (then ,(wat-fail :malformed-form)))
    (br $next)))
  ;; A snapshot receives an ordinary detached list. Keep the existing
  ;; storage of the original method intact if the class change aborts.
  #@(block $ordinary
    (local.set $pair (br_on_null $ordinary (call $method-execution-cell (local.get $storage))))
    (local.set $root (call $cons ,(clos-library-reference :function)
      (call $cons (struct.get $cons $car (local.get $pair)) (local.get $root)))))
  #@(call $node (i32.const 23) (i32.const 0) (struct.get $obj $a (local.get $storage))
    (local.get $root) (ref.null eq)))

(define-runtime-function $snapshot-instance (($current :nullable-object)) (:nullable-object)
  (:locals ($previous :nullable-object) ($storage :nullable-object)
           ($destination :nullable-object) ($source :nullable-object)
           ($scan :nullable-object) ($pair :nullable-object) ($key :nullable-object)
           ($remaining i32) ($copy :nullable-object))
  #@(local.set $storage (call $instance-slot-storage (local.get $current)))
  (wat-fail-when #@(i32.ne (call $tag (local.get $storage)) (i32.const 23)) :expected-designator)
  #@(local.set $previous (call $copy-instance-storage (ref.cast (ref $obj) (local.get $storage))))
  #@(if (ref.eq (local.get $current) (local.get $storage)) (then (return (local.get $previous))))
  #@(local.set $source (call $funcallable-state (local.get $current)))
  (wat-fail-when #@(ref.is_null (local.get $source)) :malformed-form)
  #@(local.set $previous (call $make-funcallable (ref.cast (ref $obj) (local.get $previous))))
  #@(local.set $destination (call $funcallable-state (local.get $previous)))
  ;; A previous wrapper gets its own cells and no derived dispatch history
  ;; or installed callable. The current wrapper keeps its discriminator.
  #@(local.set $scan (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $source))))
  #@(local.set $remaining (i32.const 32))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $scan)))
    (if (i32.or (i32.eqz (local.get $remaining))
          (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (then ,(wat-fail :malformed-form)))
    (local.set $pair (call $cdr (local.get $scan)))
    (if (i32.eqz (ref.test (ref $cons) (local.get $pair)))
      (then ,(wat-fail :malformed-form)))
    (local.set $key (call $car (local.get $scan)))
    (block $skip
      ,@(loop for key in '(:discriminating-function :untraced-discriminator :cache :applicable-cache :cache-token
                           :dispatch-profile :eql-dispatch-profile :cache-protocol
                           :slot-cache-dependent :slot-cache-token)
          collect `(br_if $skip (ref.eq (local.get $key) ,(clos-library-reference key))))
      (local.set $copy (call $cons (local.get $key)
        (call $cons (call $car (local.get $pair)) (local.get $copy)))))
    (local.set $scan (call $cdr (local.get $pair)))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (br $next)))
  #@(struct.set $obj $b (ref.cast (ref $generic-state) (local.get $destination)) (local.get $copy))
  #@(local.get $previous))

(define-runtime-function $change-funcallable-storage
    (($wrapper :nullable-object) ($fresh :nullable-object)) (:nullable-object)
  (:locals ($state :nullable-object) ($backing :nullable-object) ($properties :nullable-object))
  #@(local.set $state (call $funcallable-state (local.get $wrapper)))
  (wat-fail-when #@(ref.is_null (local.get $state)) :malformed-form)
  #@(local.set $backing (call $instance-slot-storage (local.get $wrapper)))
  (wat-fail-when #@(i32.or (i32.ne (call $tag (local.get $backing)) (i32.const 23))
    (i32.or (i32.ne (call $tag (local.get $fresh)) (i32.const 23))
      (ref.test (ref $generic-state) (local.get $fresh)))) :malformed-form)
  #@(local.set $properties (call $materialize-instance-slots (ref.cast (ref $obj) (local.get $fresh))))
  #@(call $clear-funcallable-history (ref.cast (ref $generic-state) (local.get $state)))
  #@(if (ref.test (ref $executable-method) (local.get $backing))
    (then (struct.set $executable-method $execution (ref.cast (ref $executable-method) (local.get $backing)) (ref.null eq))))
  #@(global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
  #@(global.set $slot-access-token (global.get $generic-dispatch-version))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $backing))
    (struct.get $obj $a (ref.cast (ref $obj) (local.get $fresh))))
  #@(struct.set $obj $b (ref.cast (ref $obj) (local.get $backing)) (local.get $properties))
  #@(struct.set $obj $c (ref.cast (ref $obj) (local.get $backing)) (ref.null eq))
  #@(local.get $wrapper))

(defparameter *generic-property-cache-keys*
  '(:discriminating-function :cache :lambda-list :methods :cache-protocol :name :eql-dispatch-profile :cache-token
    :dispatch-profile :applicable-cache :method-combination-name))

(defun wat-generic-property (gf key &optional info cache)
  (let ((index (1+ (position key *generic-property-cache-keys*))))
    (if cache
        `(call $generic-property-value (local.get ,info) (local.get ,cache)
               ,(clos-library-reference key) (i32.const ,index))
        `(call $generic-property-at (local.get ,gf) ,(clos-library-reference key)
               (i32.const ,index)))))

(define-runtime-function $generic-default-discriminator-p (($gf :nullable-object)) (i32)
  (:locals ($function :nullable-object))
  #@(if (ref.is_null (call $funcallable-state (local.get $gf))) (then (return (i32.const 0))))
  #@(local.set $function ,(wat-generic-property '$gf :discriminating-function))
  #@(if (ref.is_null (local.get $function)) (then (return (i32.const 1))))
  #@(if (i32.eqz (ref.test (ref $generic-discriminator) (local.get $function))) (then (return (i32.const 0))))
  #@(ref.eq (local.get $gf)
    (struct.get $generic-discriminator $owner (ref.cast (ref $generic-discriminator) (local.get $function)))))

(define-runtime-function $generic-protocol-pristine () (:nullable-object)
  #@(if (global.get $generic-protocol-dirty) (then (return (ref.null eq))))
  #@(call $symbol (i32.const 1)))

(defparameter *generic-history-index* (1+ (length *generic-property-cache-keys*)))
(defparameter *generic-validation-index* (1+ *generic-history-index*))
(defparameter *generic-plan-index* (1+ *generic-validation-index*))
(defparameter *generic-layout-index* (1+ *generic-plan-index*))
(defparameter *generic-bank-index* (1+ *generic-layout-index*))
(defparameter *generic-property-cache-size* (1+ *generic-bank-index*))

(defparameter *generic-cache-row-entry-index* 4)
(defparameter *generic-cache-row-plan-index* 6)
(defparameter *generic-cache-row-counts-index* (1+ *generic-cache-row-plan-index*))
(defparameter *generic-cache-row-size* (1+ *generic-cache-row-counts-index*))

;; INFO comes from FUNCALLABLE-STATE for the owner being observed. The
;; restored store's null C and a stale proof both decline speculative reads.
(define-runtime-function $generic-checked-metadata-cache
    (($info :nullable-object)) ((ref null $objects))
  (:locals ($owned :nullable-object) ($cache (ref $objects)))
  #@(block $unchecked
    (br_if $unchecked (ref.is_null (local.get $info)))
    (local.set $owned (struct.get $obj $c (ref.cast (ref $generic-state) (local.get $info))))
    (br_if $unchecked (i32.eqz (ref.test (ref $objects) (local.get $owned))))
    (local.set $cache (ref.cast (ref $objects) (local.get $owned)))
    (br_if $unchecked (i32.ne (array.len (local.get $cache)) (i32.const ,*generic-property-cache-size*)))
    (br_if $unchecked (i32.eqz (ref.eq (array.get $objects (local.get $cache) (i32.const 0)) (call $symbol (i32.const 1)))))
    (br_if $unchecked (ref.is_null (global.get $generic-metadata-proof)))
    (br_if $unchecked (i32.eqz (ref.eq (array.get $objects (local.get $cache) (i32.const ,*generic-validation-index*))
      (global.get $generic-metadata-proof))))
    (return (local.get $cache)))
  #@(ref.null $objects))

(define-runtime-function $generic-property-index (($key :nullable-object)) (i32)
  (runtime-wat-forms
    (loop for key in *generic-property-cache-keys* for index from 1 collect
      `(if (ref.eq (local.get $key) ,(clos-library-reference key))
           (then (return (i32.const ,index))))))
  #@(i32.const 0))

(define-runtime-function $generic-property-read-cache
    (($gf :nullable-object) ($info :nullable-object)) ((ref null $objects))
  (:locals ($cache (ref null $objects)))
  (wat-fail-when #@(ref.is_null (local.get $info)) :malformed-form)
  #@(local.set $cache (call $generic-checked-metadata-cache (local.get $info)))
  #@(if (ref.is_null (local.get $cache))
    (then (drop (call $generic-metadata-properties (local.get $gf) (local.get $info)))
      (return_call $generic-checked-metadata-cache (local.get $info))))
  #@(local.get $cache))

(define-runtime-function $generic-property-value
    (($info :nullable-object) ($cache (ref null $objects)) ($key :nullable-object) ($index i32)) (:nullable-object)
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $cache))) (i32.ne (local.get $index) (i32.const 0)))
    (then (return_call $car (array.get $objects (local.get $cache) (local.get $index)))))
  #@(return_call $car (call $property-cell
    (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $info))) (local.get $key))))

(define-runtime-function $generic-property-at
    (($gf :nullable-object) ($key :nullable-object) ($index i32)) (:nullable-object)
  (:locals ($info :nullable-object))
  #@(local.set $info (call $funcallable-state (local.get $gf)))
  #@(return_call $generic-property-value (local.get $info)
    (call $generic-property-read-cache (local.get $gf) (local.get $info)) (local.get $key) (local.get $index)))

(define-runtime-function $generic-property (($gf :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(return_call $generic-property-at (local.get $gf) (local.get $key)
    (call $generic-property-index (local.get $key))))

;; Opaque activation objects keep owned packets out of ordinary Lisp argument-
;; list variables. Raw storage here is private: public native call ingress
;; already copied foreign arrays before any callback/checkpoint. A structural
;; array type or completed builder alone is never evidence of ownership.
;; The public list view is made only on request; method hops retain the packet.
(define-runtime-function $argument-context (($args :nullable-object)) (:nullable-object)
  (:locals ($packet (ref null $objects)) ($scan :nullable-object) ($count i32) ($index i32))
  #@(if (ref.test (ref $method-context) (local.get $args))
    (then
      ;; A restored activation must contain the same checked value packet as
      ;; a newly constructed one, including positions before a keyword suffix.
      (local.set $scan (struct.get $method-context $args (ref.cast (ref $method-context) (local.get $args))))
      ,(wat-fail-when #@(i32.eqz (ref.test (ref $objects) (local.get $scan))) :malformed-form)
      (call $native-validate-packet (ref.cast (ref $objects) (local.get $scan)))
      (return (local.get $args))))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (local.set $packet (ref.cast (ref $objects) (local.get $args)))
      (call $native-validate-packet (ref.as_non_null (local.get $packet))))
    (else
      (local.set $count (call $checked-apply-count (local.get $args)))
      ,(wat-fail-when #@(i32.ge_u (local.get $count) (i32.const 65536)) :malformed-form)
      (local.set $packet (array.new_default $objects (local.get $count)))
      (local.set $scan (local.get $args))
      (block $done (loop $copy
        (br_if $done (i32.eq (local.get $index) (local.get $count)))
        (array.set $objects (local.get $packet) (local.get $index) (call $car (local.get $scan)))
        (local.set $scan (call $cdr (local.get $scan)))
        (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))))
  #@(struct.new $method-context (call $allocate-object-tag (i32.const 53)) (i32.const 0)
    (f64.const 0) (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq)
    (local.get $packet) (ref.null eq)))

(define-runtime-function $argument-context-p (($context :nullable-object)) (:nullable-object)
  #@(call $bool (ref.test (ref $method-context) (local.get $context))))

(define-runtime-function $argument-context-arguments (($context :nullable-object)) (:nullable-object)
  #@(if (result (ref null eq)) (ref.test (ref $method-context) (local.get $context))
    (then (struct.get $method-context $args (ref.cast (ref $method-context) (local.get $context))))
    (else (local.get $context))))

(define-runtime-function $context-argument (($context :nullable-object) ($index :nullable-object)) (:nullable-object)
  #@(call $native-packet-ref-cl (call $argument-context-arguments (local.get $context)) (local.get $index)))
(define-runtime-function $context-present (($context :nullable-object) ($index :nullable-object)) (:nullable-object)
  #@(ref.cast (ref null eq) (any.convert_extern (call $native-argument-present
    (extern.convert_any (call $argument-context-arguments (local.get $context))) (call $sequence-index (local.get $index))))))
(define-runtime-function $context-rest (($context :nullable-object) ($index :nullable-object)) (:nullable-object)
  #@(ref.cast (ref null eq) (any.convert_extern (call $native-rest-argument
    (extern.convert_any (call $argument-context-arguments (local.get $context))) (call $sequence-index (local.get $index))))))
(define-runtime-function $check-effective-keywords
    (($args :nullable-object) ($contract :nullable-object)) ()
  (:locals ($start :nullable-object) ($names :nullable-object) ($allow i32) ($position i32))
  ;; Callers have checked the three contract cells and their Lisp values.
  ;; Capture them together before numeric conversion or validation can poll.
  #@(local.set $start (call $car (local.get $contract)))
  #@(local.set $contract (call $cdr (local.get $contract)))
  #@(local.set $names (call $car (local.get $contract)))
  #@(local.set $allow (i32.eqz (ref.is_null (call $car (call $cdr (local.get $contract))))))
  #@(local.set $position (call $natural-count (local.get $start)))
  ;; No generated lambda list can have LAMBDA-PARAMETERS-LIMIT positions.
  (wat-fail-when #@(i32.ge_u (local.get $position) (i32.const 65536)) :malformed-form)
  #@(call $native-check-keywords (extern.convert_any (call $argument-context-arguments (local.get $args)))
    (local.get $position) (extern.convert_any (local.get $names)) (local.get $allow)))
(define-runtime-function $context-keyword-present
    (($context :nullable-object) ($start :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(ref.cast (ref null eq) (any.convert_extern (call $native-keyword-present
    (extern.convert_any (call $argument-context-arguments (local.get $context)))
    (call $sequence-index (local.get $start)) (extern.convert_any (local.get $key))))))
(define-runtime-function $context-keyword-argument
    (($context :nullable-object) ($start :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(ref.cast (ref null eq) (any.convert_extern (call $native-keyword-argument
    (extern.convert_any (call $argument-context-arguments (local.get $context)))
    (call $sequence-index (local.get $start)) (extern.convert_any (local.get $key))))))

(define-runtime-function $effective-apply (($function :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($mode i32) ($plan :nullable-object) ($context :nullable-object)
           ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object))
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then
      (local.set $mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $function))))
      (if (i32.eq (local.get $mode) (i32.const 25))
        (then
          (local.set $context (call $argument-context (local.get $args)))
          (return_call $method-sequence (ref.cast (ref $direct-function) (local.get $function))
            (ref.cast (ref $objects) (call $argument-context-arguments (local.get $context))))))
      (if (i32.eq (local.get $mode) (i32.const 21))
        (then (return_call $keyword-effective-call (ref.cast (ref $direct-function) (local.get $function))
          (local.get $args))))
      (if (i32.eq (local.get $mode) (i32.const 19))
        (then
          (local.set $context (call $argument-context (local.get $args)))
          (local.set $plan (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function))))
          (if (i32.eqz (ref.is_null (local.get $plan)))
            (then
              ;; The public argument spine has already been snapshotted. An
              ;; interrupt may edit live data before the keyword operation.
              (if (global.get $thread-active) (then (call $thread-checkpoint)))
              ,(wat-arity 3 3 #@(call $checked-apply-count (local.get $plan)))
              (call $check-effective-keywords (local.get $context) (local.get $plan))))
          (local.set $plan (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function))))
          ,(wat-fail-when #@(i32.ne (call $tag (local.get $plan)) (i32.const 8)) :malformed-form)
          ;; The generic/public adapter already entered this operation. Keep
          ;; the selected effective body inside that checked interval.
          (return (if (result (ref null eq)) (global.get $debug-evaluating)
            (then (call $apply (local.get $plan) (array.new_fixed $objects 1 (local.get $context))))
            (else (call $apply0-ready (local.get $plan) (array.new_fixed $objects 1 (local.get $context))))))))
      (if (i32.eq (local.get $mode) (i32.const 8))
        (then (return_call $invoke-method
          (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function)))
          (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
          (ref.null eq) (call $argument-context-arguments (local.get $args)) (ref.null eq) (i32.const 0))))
      (if (i32.eq (local.get $mode) (i32.const 9))
        (then
          (call $checked-method-triple
            (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function))))
          (local.set $next) (local.set $rest) (local.set $method)
          (return_call $invoke-method
            (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function)))
            (local.get $method) (local.get $rest) (local.get $args) (local.get $next) (i32.const 0))))))
  ;; A custom/public effective function retains its unary list protocol.
  #@(return_call $callback1 (local.get $function)
    (call $native-arguments-list (call $argument-context-arguments (local.get $args)))))

;; Read the live four-cell contract once. Both callers still check the
;; whole names list and the actual pairs before accepting the inner step.
(define-runtime-function $short-keyword-contract
    (($function (ref $direct-function)))
    ((ref null $direct-function) i32 :nullable-object i32)
  (:locals ($cell (ref $cons)) ($inner (ref $direct-function)) ($start i32)
           ($names :nullable-object) ($allow :nullable-object))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
        (struct.get $direct-function $slot (local.get $function))))
      (local.set $inner (br_on_cast_fail $other (ref null eq) (ref $direct-function)
        (struct.get $cons $car (local.get $cell))))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $inner)) (i32.const 8)))
      (br_if $miss (i32.gt_u (i32.sub (struct.get $direct-function $mode (local.get $inner))
        (i32.const 8)) (i32.const 1)))
      (br_if $miss (i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $function))
        (struct.get $direct-function $owner (local.get $inner)))))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (struct.get $cons $cdr (local.get $cell))))
      (local.set $start (i31.get_u (br_on_cast_fail $other (ref null eq) (ref i31)
        (struct.get $cons $car (local.get $cell)))))
      (br_if $miss (i32.ge_u (local.get $start) (i32.const 65536)))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (struct.get $cons $cdr (local.get $cell))))
      (local.set $names (struct.get $cons $car (local.get $cell)))
      (br_if $miss (i32.eqz (ref.test (ref null $cons) (local.get $names))))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (struct.get $cons $cdr (local.get $cell))))
      (local.set $allow (struct.get $cons $car (local.get $cell)))
      (br_if $miss (i32.eqz (call $lisp-value-p (local.get $allow))))
      (br_if $miss (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $cell)))))
      (return (local.get $inner) (local.get $start) (local.get $names) (i32.eqz (ref.is_null (local.get $allow)))))
    (ref.null eq)))
  #@(ref.null $direct-function) #@(i32.const 0) #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $keyword-effective-call
    (($function (ref $direct-function)) ($args :nullable-object)) (:nullable-object)
  (:locals ($packet (ref $objects)) ($step (ref $direct-function)) ($start i32) ($names :nullable-object) ($allow i32))
  #@(block $general
    (br_if $general (i32.eqz (ref.test (ref $objects) (local.get $args))))
    (local.set $packet (ref.cast (ref $objects) (local.get $args)))
    (br_if $general (i32.gt_u (array.len (local.get $packet)) (i32.const 65536)))
    (call $short-keyword-contract (local.get $function))
    (local.set $allow) (local.set $names) (local.set $start)
    (br_on_null $general) (local.set $step)
    (if (call $native-short-keyword-pairs-p (local.get $packet) (local.get $start)
          (array.len (local.get $packet)) (local.get $names) (local.get $allow))
      (then (return_call $keyword-effective-step (local.get $function) (local.get $args) (local.get $step)))))
  #@(return_call $keyword-effective-step (local.get $function) (local.get $args) (ref.null eq)))

(define-runtime-function $keyword-effective-step
    (($function (ref $direct-function)) ($args :nullable-object) ($inner :nullable-object)) (:nullable-object)
  (:locals ($plan :nullable-object) ($method :nullable-object)
           ($rest :nullable-object) ($next :nullable-object) ($mode i32)
           ($step (ref $direct-function)) ($binder (ref $direct-function)) ($packet (ref $objects)))
  #@(if (ref.is_null (local.get $inner))
    (then
      (local.set $plan (struct.get $direct-function $slot (local.get $function)))
      ,(wat-arity 4 4 #@(call $checked-apply-count (local.get $plan)))
      (local.set $inner (call $car (local.get $plan)))
      ,(wat-fail-when #@(i32.eqz (ref.test (ref $direct-function) (local.get $inner))) :malformed-form)
      ,(wat-fail-when #@(i32.gt_u (i32.sub (struct.get $direct-function $mode
          (ref.cast (ref $direct-function) (local.get $inner))) (i32.const 8)) (i32.const 1)) :malformed-form)
      ,(wat-fail-when #@(i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $function))
        (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $inner))))) :malformed-form)
      (call $check-effective-keywords (local.get $args) (call $cdr (local.get $plan)))))
  #@(local.set $step (ref.cast (ref $direct-function) (local.get $inner)))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $step)))
  ;; Restoration validates representations, not the meaning of an arbitrary
  ;; descriptor. Check the method and its finite metadata before invocation.
  #@(local.set $method (struct.get $direct-function $slot (local.get $step)))
  #@(if (i32.eq (local.get $mode) (i32.const 9))
    (then
      (call $checked-method-triple (local.get $method))
      (local.set $next) (local.set $rest) (local.set $method)
      (call $check-apply-list (local.get $rest))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $method)) (i32.const 23)) :malformed-form)
  #@(call $check-apply-list (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
  #@(if (i32.and (i32.eqz (global.get $debug-evaluating))
            (ref.test (ref $objects) (local.get $args)))
    (then
      (local.set $packet (ref.cast (ref $objects) (local.get $args)))
      ;; The metadata walks above cannot service. Use these exact operands
      ;; and pay the sequence and binder observations together, or let the
      ;; ordinary sequence select again after its own checkpoint.
      (block $miss
        (local.set $binder (br_on_null $miss (call $method-step-binder (local.get $step) (local.get $method))))
        (br_if $miss (i32.eqz (call $native-valid-packet-p (local.get $packet))))
        ,(native-bounded-work-debit-wat '(i32.const 2))
        (return_call $method-bound-call (local.get $binder) (ref.null eq) (local.get $packet)
          (local.get $step) (local.get $method) (local.get $rest) (local.get $next)))
      (return_call $method-sequence-step (local.get $inner) (local.get $packet))))
  #@(return_call $effective-apply (local.get $inner) (local.get $args)))

(define-runtime-function $context-invoke-method
    (($gf :nullable-object) ($method :nullable-object) ($rest :nullable-object)
     ($context :nullable-object) ($continuation :nullable-object) ($forbidden i32)) (:nullable-object)
  #@(return_call $invoke-method (local.get $gf) (local.get $method) (local.get $rest)
    (call $argument-context-arguments (local.get $context)) (local.get $continuation) (local.get $forbidden)))

;; A program contains ordinary method objects and lexical functions. It is
;; executable data, including after image restoration. Snapshot the bounded
;; instruction/operand vector and validate it before any method can run.
(define-runtime-function $checked-method-operand (($method :nullable-object)) ()
  (:locals ($class :nullable-object) ($properties :nullable-object))
  (wat-fail-when #@(i32.ne (call $tag (local.get $method)) (i32.const 23)) :malformed-form)
  #@(local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $method))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $class)) (i32.const 23)) :malformed-form)
  #@(if (i32.eqz (ref.eq (local.get $class) (call $named-class ,(clos-library-reference 'standard-method))))
    (then
      (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))))
      (call $check-apply-list (call $car (call $checked-property-cell (local.get $properties) ,(clos-library-reference :cpl))))
      ,(wat-fail-when #@(i32.eqz (call $class-subclassp (local.get $class)
                            (call $named-class ,(clos-library-reference 'method)))) :malformed-form)))
  #@(local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
  (wat-fail-when #@(i32.and (call $checked-apply-count (local.get $properties)) (i32.const 1)) :malformed-form)
  (wat-fail-when #@(i32.ne (call $tag (call $car (call $method-property-cell
                  (ref.cast (ref $obj) (local.get $method)) ,(clos-library-reference :function))))
                  (i32.const 8)) :malformed-form))

;; Read the three live operands of a primary method together. A failed
;; probe keeps the ordinary complete walk for properness and arity errors.
(defun read-method-triple-wat (failure)
  (wat-fragment #@(block $complete
    (block $not-cons (result (ref null eq))
      ,@(loop for name in '($method $rest $next)
              for cursor = '(local.get $data) then '(struct.get $cons $cdr (local.get $cell))
              append
              `((local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) ,cursor))
                (local.set ,name (struct.get $cons $car (local.get $cell)))
                (br_if ,failure (i32.eqz (call $lisp-value-p (local.get ,name))))))
      (br_if $complete (ref.is_null (struct.get $cons $cdr (local.get $cell))))
      (br ,failure))
    (br ,failure))))

(define-runtime-function $checked-method-triple
    (($data :nullable-object)) (:nullable-object :nullable-object :nullable-object)
  (:locals ($cell (ref $cons)) ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object))
  #@(block $invalid
    ,(read-method-triple-wat '$invalid)
    (return (local.get $method) (local.get $rest) (local.get $next)))
  (wat-arity 3 3 #@(call $checked-apply-count (local.get $data)))
  #@(unreachable))

(define-runtime-function $checked-method-step (($entry :nullable-object)) ()
  (:locals ($mode i32) ($data :nullable-object) ($method :nullable-object) ($next :nullable-object))
  (wat-fail-when #@(i32.ne (call $tag (local.get $entry)) (i32.const 8)) :malformed-form)
  (wat-fail-when #@(i32.eqz (ref.test (ref $direct-function) (local.get $entry))) :malformed-form)
  #@(local.set $mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $entry))))
  (wat-fail-when #@(i32.eqz (i32.or (i32.le_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 1))
        (i32.eq (local.get $mode) (i32.const 24)))) :malformed-form)
  #@(local.set $method (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $entry))))
  #@(if (i32.eq (local.get $mode) (i32.const 9))
    (then
      (call $checked-method-triple (local.get $method))
      (local.set $data) (local.set $next) (local.set $method)
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $data)) (i32.const 8)) :malformed-form)
      (call $check-apply-list (local.get $next))
      (block $done (loop $methods
        (br_if $done (ref.is_null (local.get $next)))
        (call $checked-method-operand (call $car (local.get $next)))
        (local.set $next (call $cdr (local.get $next))) (br $methods)))))
  #@(call $checked-method-operand (local.get $method)))

(define-runtime-function $method-program-snapshot (($source :nullable-object) ($bound i32)) ((ref $vector))
  (:locals ($data (ref $vector)) ($copy (ref $vector)) ($length i32))
  #@(local.set $data (call $vector-data (local.get $source)))
  #@(local.set $length (call $vector-length (local.get $data)))
  (wat-fail-when #@(i32.or (i32.lt_u (local.get $length) (i32.const 2))
    (i32.gt_u (local.get $length) (select (i32.const 32) (i32.const 65) (local.get $bound)))) :malformed-form)
  #@(local.set $copy (call $vector-allocate (local.get $length)))
  #@(call $copy-reference-region (local.get $copy) (local.get $data) (i32.const 0) (i32.const 0) (local.get $length))
  #@(local.get $copy))

;; Expand the short suffix into the fixed worker's four operand slots.
;; These fields come from the runtime's checked private copy of the layout.
(define-runtime-function $method-binding
    (($data (ref $vector)) ($length i32) ($required i32) ($keyed i32)) ((ref $method-binding))
  (:locals ($bound i32))
  #@(local.set $bound (i32.add (local.get $required) (i32.shr_u (i32.sub (local.get $length) (i32.const 2)) (i32.const 1))))
  #@(struct.new $method-binding (local.get $data) (local.get $required) (local.get $bound) (local.get $keyed)
    ,@(loop for position below 4 append
        (loop for element from 2 to 3 collect
          `(if (result (ref null eq))
             (i32.and (i32.ge_u (i32.const ,position) (local.get $required))
                      (i32.lt_u (i32.const ,position) (local.get $bound)))
             (then (array.get $vector (local.get $data)
               (i32.add (i32.const ,element) (i32.shl (i32.sub (i32.const ,position) (local.get $required)) (i32.const 1)))))
             (else (ref.null eq)))))))

(defun method-program-slot-wat (function)
  `(i32.and (i32.shr_u (struct.get $obj $tag ,function) (i32.const 6)) (i32.const 255)))

;; The immutable mode selects a sequence vector or a positional binding plan.
;; Keep the checked counts independent of any boxed integer in the source.
(define-runtime-function $method-program-data (($function (ref $direct-function))) (:object)
  (:locals ($slot i32) ($bound i32) ($source :nullable-object) ($data (ref $vector)) ($length i32)
           ($index i32) ($keyed :nullable-object) ($required i32) ($key :nullable-object))
  #@(local.set $slot ,(method-program-slot-wat '(local.get $function)))
  #@(if (ref.eq (local.get $function) (array.get $objects (global.get $method-program-owners) (local.get $slot)))
    (then (return (ref.as_non_null (array.get $objects (global.get $method-programs) (local.get $slot))))))
  #@(local.set $bound (i32.eq (struct.get $direct-function $mode (local.get $function)) (i32.const 26)))
  #@(local.set $source (select (result (ref null eq))
    (struct.get $direct-function $owner (local.get $function)) (struct.get $direct-function $slot (local.get $function)) (local.get $bound)))
  #@(local.set $data (call $method-program-snapshot (local.get $source) (local.get $bound)))
  #@(local.set $length (call $vector-length (local.get $data)))
  #@(if (local.get $bound)
    (then
      ,(wat-fail-when #@(i32.and (local.get $length) (i32.const 1)) :malformed-form)
      ,(wat-fail-when #@(i32.ne (call $tag (struct.get $direct-function $slot (local.get $function))) (i32.const 8)) :malformed-form)))
  #@(local.set $required (call $natural-count (array.get $vector (local.get $data) (i32.const 0))))
  #@(if (local.get $bound)
    (then
      ,(wat-fail-when #@(i32.gt_u (local.get $required) (i32.const 15)) :malformed-form)
      ,(wat-fail-when #@(i32.gt_u (i32.add (local.get $required) (i32.shr_u (i32.sub (local.get $length) (i32.const 2)) (i32.const 1))) (i32.const 15)) :malformed-form)
      (local.set $keyed (array.get $vector (local.get $data) (i32.const 1)))
      ,(wat-fail-when #@(i32.eqz (i32.or (ref.is_null (local.get $keyed))
            (ref.eq (local.get $keyed) (call $symbol (i32.const 1))))) :malformed-form)
      (local.set $index (i32.const 2))
      (block $done (loop $slots
        (br_if $done (i32.eq (local.get $index) (local.get $length)))
        (local.set $key (array.get $vector (local.get $data) (local.get $index)))
        ,(wat-fail-when #@(if (result i32) (ref.is_null (local.get $keyed))
          (then (i32.eqz (ref.is_null (local.get $key))))
          (else (i32.eqz (call $native-keyword-symbol-p (local.get $key))))) :malformed-form)
        (local.set $index (i32.add (local.get $index) (i32.const 2))) (br $slots))))
    (else
      ;; A zero-based primary index, or the two short-circuit operators
      ;; just beyond the largest index in a 64-step program.
      ,(wat-fail-when #@(i32.and
        (i32.ge_u (local.get $required) (i32.sub (local.get $length) (i32.const 1)))
        (i32.gt_u (i32.sub (local.get $required) (i32.const 64)) (i32.const 1))) :malformed-form)
      (array.set $vector (local.get $data) (i32.const 0) (ref.i31 (local.get $required)))
      (local.set $index (i32.const 1))
      (loop $steps
        (call $checked-method-step (array.get $vector (local.get $data) (local.get $index)))
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (br_if $steps (i32.lt_u (local.get $index) (local.get $length))))))
  #@(local.set $source (if (result (ref eq)) (local.get $bound)
      (then (call $method-binding (local.get $data) (local.get $length) (local.get $required)
              (i32.eqz (ref.is_null (local.get $keyed)))))
      (else (local.get $data))))
  #@(array.set $objects (global.get $method-program-owners) (local.get $slot) (local.get $function))
  #@(array.set $objects (global.get $method-programs) (local.get $slot) (local.get $source))
  #@(ref.as_non_null (local.get $source)))

;; MODE 26 has one executable body. Its layout maps the original operands
;; to that closure's ordinary positional arguments, both for the public
;; method protocol and for a prepared generic call.
(define-runtime-function $method-bound-general
    (($binder (ref $direct-function)) ($context :nullable-object) ($packet (ref $objects))
     ($plan (ref $method-binding))) (:nullable-object)
  (:locals ($layout (ref $vector)) ($length i32) ($required i32) ($keyed i32) ($bound i32) ($count i32)
           ($position i32) ($index i32) ($key :nullable-object) ($value :nullable-object)
           ($arguments (ref null $objects))
           ($x :nullable-object) ($y :nullable-object) ($z :nullable-object))
  #@(local.set $layout (struct.get $method-binding $layout (local.get $plan)))
  #@(local.set $required (struct.get $method-binding $required (local.get $plan)))
  #@(local.set $keyed (struct.get $method-binding $keyed (local.get $plan)))
  #@(local.set $bound (struct.get $method-binding $bound (local.get $plan)))
  #@(local.set $count (array.len (local.get $packet)))
  #@(call $arity-count (local.get $count) (local.get $required)
    (select (i32.const 2147483647) (local.get $bound) (local.get $keyed)))
  #@(if (local.get $keyed)
    (then (call $native-check-keywords (extern.convert_any (local.get $packet))
      (local.get $required) (ref.null extern) (i32.const 1))))
  ;; A wide positional worker receives a distinct packet of bound variables.
  ;; The lexical context always keeps the original unmodified arguments.
  #@(if (i32.gt_u (local.get $bound) (i32.const 3))
    (then (local.set $arguments (array.new_default $objects (i32.add (local.get $bound) (i32.const 1))))
      (array.set $objects (local.get $arguments) (i32.const 0) (local.get $context))))
  #@(local.set $index (i32.const 2))
  #@(block $done (loop $slots
    (br_if $done (i32.eq (local.get $position) (local.get $bound)))
    (if (i32.lt_u (local.get $position) (local.get $required))
      (then (local.set $value (array.get $objects (local.get $packet) (local.get $position))))
      (else
        (local.set $key (array.get $vector (local.get $layout) (local.get $index)))
        (if (local.get $keyed)
          (then
            ,(wat-fail-when #@(i32.eqz (call $native-keyword-symbol-p (local.get $key))) :malformed-form)
            (local.set $length (call $native-keyword-find (extern.convert_any (local.get $packet))
              (local.get $required) (extern.convert_any (local.get $key)))))
          (else
            (local.set $length (select (local.get $position) (i32.const -1)
              (i32.lt_u (local.get $position) (local.get $count))))))
        (local.set $value (if (result (ref null eq))
            (if (result i32) (local.get $keyed) (then (i32.eqz (local.get $length)))
                (else (i32.lt_s (local.get $length) (i32.const 0))))
          (then (array.get $vector (local.get $layout) (i32.add (local.get $index) (i32.const 1))))
          (else (array.get $objects (local.get $packet) (local.get $length)))))
        (local.set $index (i32.add (local.get $index) (i32.const 2)))))
    ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
    (if (ref.is_null (local.get $arguments))
      (then (if (i32.eqz (local.get $position)) (then (local.set $x (local.get $value)))
        (else (if (i32.eq (local.get $position) (i32.const 1))
          (then (local.set $y (local.get $value))) (else (local.set $z (local.get $value)))))))
      (else (array.set $objects (local.get $arguments) (i32.add (local.get $position) (i32.const 1)) (local.get $value))))
    (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $slots)))
  #@(if (i32.eqz (ref.is_null (local.get $arguments)))
    (then (return_call $method-bound-wide (struct.get $direct-function $slot (local.get $binder))
      (ref.as_non_null (local.get $arguments)))))
  #@(return_call $method-bound-invoke (local.get $binder) (local.get $context) (local.get $bound)
    (local.get $x) (local.get $y) (local.get $z)))

;; The private packet has between 5 and 16 slots. Service can replace the
;; attachment and change the shape of an already bound vector. Recheck
;; every bound value before selecting the worker, even for ignored slots.
(define-runtime-function $method-bound-wide
    (($name :nullable-object) ($args (ref $objects))) (:nullable-object)
  (:locals ($count i32) ($direct (ref null $native-function)) ($entry (ref $native-wide-entry)))
  #@(if (global.get $debug-evaluating)
    (then (return_call $apply (local.get $name) (local.get $args))))
  #@(if (global.get $thread-active)
    (then (call $thread-checkpoint) (call $native-validate-packet (local.get $args))))
  #@(block $miss
    (local.set $count (array.len (local.get $args)))
    (local.set $direct (br_on_null $miss (call $callback-entry (local.get $name) (local.get $count))))
    (local.set $entry ,(method-wide-entry-wat))
    (return_call $native-packet-worker (ref.as_non_null (local.get $direct)) (local.get $args)
      (local.get $entry) (i32.sub (i32.shl (i32.const 1) (local.get $count)) (i32.const 1))))
  #@(return_call $apply0-ready (local.get $name) (local.get $args)))

(define-runtime-function $method-bound-invoke
    (($binder (ref $direct-function)) ($context :nullable-object) ($bound i32)
     ($x :nullable-object) ($y :nullable-object) ($z :nullable-object)) (:nullable-object)
  (:locals ($count i32) ($name :nullable-object) ($worker (ref null $native-function)))
  #@(local.set $name (struct.get $direct-function $slot (local.get $binder)))
  #@(if (global.get $debug-evaluating)
    (then (return_call $apply (local.get $name) (call $generic-recent-small-packet
      (i32.add (local.get $bound) (i32.const 1)) (local.get $context) (local.get $x) (local.get $y) (local.get $z)))))
  #@(if (global.get $thread-active)
    (then
      (call $thread-checkpoint)
      ,@(loop for arg in '($context $x $y $z)
              collect (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get ,arg))) :malformed-form))))
  #@(local.set $count (i32.add (local.get $bound) (i32.const 1)))
  #@(local.set $worker (call $callback-entry (local.get $name) (local.get $count)))
  #@(if (i32.eqz (ref.is_null (local.get $worker)))
    (then (return_call $native-direct-full (ref.as_non_null (local.get $worker))
        (local.get $context) (local.get $x) (local.get $y) (local.get $z))))
  #@(return_call $apply0-ready (local.get $name) (call $generic-recent-small-packet
    (local.get $count) (local.get $context) (local.get $x) (local.get $y) (local.get $z))))

;; Check the leftmost supplied pair first, including an explicit NIL.
;; The same rule supplies scalar operands and the wide packet suffix.
(defun method-bound-value-wat (key default)
  `(block $value (result (ref null eq))
     (if (i32.and (i32.ne (local.get $pairs) (i32.const 0)) (ref.eq (local.get $first) ,key))
       (then (br $value (local.get $left))))
     (if (i32.and (i32.gt_u (local.get $pairs) (i32.const 2)) (ref.eq (local.get $second) ,key))
       (then (br $value (local.get $right))))
     ,default))

;; In a four-argument call the first pair can start at positions 0, 1
;; or 2. A second pair can only occupy the last two positions.
(defun method-fixed-pair-operand-wat (offset)
  (if (>= offset 2)
      `(local.get ,(if (= offset 2) '$c '$d))
      (destructuring-bind (first second third) (if (zerop offset) '($a $b $c) '($b $c $d))
        `(select (result (ref null eq)) (local.get ,first)
           (select (result (ref null eq)) (local.get ,second) (local.get ,third)
             (i32.eq (local.get $position) (i32.const 1)))
           (i32.eqz (local.get $position))))))

;; The ordinary binder checks each supplied value. The admitted generic
;; has checked them all and uses the same operands for union membership.
(defun method-short-pairs-wat (&key admitted)
  (flet ((operand (offset)
           (let ((read `(array.get $objects (local.get $packet)
                         (i32.add (local.get ,(if admitted '$position '$required)) (i32.const ,offset)))))
             (if admitted
                 `(if (result (ref null eq)) (ref.is_null (local.get $packet))
                    (then ,(method-fixed-pair-operand-wat offset)) (else ,read))
                 read))))
    (loop for offset in '(0 2) for key in '($first $second) for value in '($left $right) for bit from 1 collect
      `(if (i32.gt_u (local.get $pairs) (i32.const ,offset))
         (then
           (local.set ,key ,(operand offset))
           (br_if $general (i32.eqz (call $native-keyword-symbol-p (local.get ,key))))
           (local.set ,value ,(operand (1+ offset)))
           ,(if admitted
                (native-keyword-pending-wat key value `(i32.const ,bit))
                `(br_if $general (i32.eqz (call $lisp-value-p (local.get ,value))))))))))

;; With an uninterrupted argument check only a missing argument introduces
;; a new value. The checked layout can still contain a mutable default.
(defun method-fixed-bindings-wat (&key admitted)
  (loop for i below 4 for arg in '($x $y $z $w) for actual in '($a $b $c $d)
        for name in '($key0 $key1 $key2 $key3) for default in '($default0 $default1 $default2 $default3)
        for supplied = `(array.get $objects (local.get $packet) (i32.const ,i))
        for value = `(struct.get $method-binding ,default (local.get $plan))
        for check = `(br_if $general (i32.eqz (call $lisp-value-p (local.get ,arg))))
        collect
        `(if (i32.gt_u (local.get $bound) (i32.const ,i))
           (then
             (local.set ,arg (if (result (ref null eq)) (i32.gt_u (local.get $position) (i32.const ,i))
               (then ,(if admitted
                          `(if (result (ref null eq)) (ref.is_null (local.get $packet))
                             (then (local.get ,actual)) (else ,supplied))
                          supplied))
               (else ,(method-bound-value-wat `(struct.get $method-binding ,name (local.get $plan))
                        (if admitted
                            `(block (result (ref null eq)) (local.set ,arg ,value) ,check (local.get ,arg))
                            value)))))
             ,@(unless admitted (list check))))))

(defun method-activation-wat ()
  (wat-fragment
    #@(struct.new $method-context (call $allocate-object-tag (i32.const 53))
        (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 24))
        (f64.const 0) (ref.null $digits) (struct.get $direct-function $owner (local.get $step))
        (local.get $method) (local.get $rest) (local.get $packet) (local.get $next))))

;; Only a prepared method step can defer its activation. Public calls
;; carry their own context, which can be a list. A deferred activation
;; always captures the original arguments, including the keyword names.
(defun method-bound-context-wat ()
  (wat-fragment
    #@(if (result (ref null eq)) (ref.is_null (local.get $pending))
      (then (local.get $context))
      (else (local.set $step (ref.as_non_null (local.get $pending)))
        ,(method-activation-wat)))))

(define-runtime-function $method-bound-call
    (($binder (ref $direct-function)) ($context :nullable-object) ($packet (ref $objects))
     ($pending (ref null $direct-function)) ($method :nullable-object)
     ($rest :nullable-object) ($next :nullable-object)) (:nullable-object)
  (:locals ($count i32) ($required i32) ($bound i32) ($pairs i32) ($keyed i32)
           ($plan (ref $method-binding)) ($first :nullable-object) ($second :nullable-object)
           ($left :nullable-object) ($right :nullable-object) ($position i32)
           ($arguments (ref $objects)) ($layout (ref $vector)) ($index i32) ($key :nullable-object)
           ($step (ref $direct-function)) ($direct (ref null $native-function)) ($entry (ref null $native-wide-entry))
           ($x :nullable-object) ($y :nullable-object) ($z :nullable-object) ($w :nullable-object))
  #@(local.set $plan (ref.cast (ref $method-binding) (call $method-program-data (local.get $binder))))
  #@(block $general
    (local.set $count (array.len (local.get $packet)))
    (local.set $required (struct.get $method-binding $required (local.get $plan)))
    (local.set $bound (struct.get $method-binding $bound (local.get $plan)))
    (local.set $keyed (struct.get $method-binding $keyed (local.get $plan)))
    (br_if $general (i32.lt_u (local.get $count) (local.get $required)))
    (if (local.get $keyed)
      (then
        (local.set $pairs (i32.sub (local.get $count) (local.get $required)))
        (br_if $general (i32.or (i32.and (local.get $pairs) (i32.const 1)) (i32.gt_u (local.get $pairs) (i32.const 4))))
        ,@(method-short-pairs-wat))
      (else (br_if $general (i32.gt_u (local.get $count) (local.get $bound)))))
    ;; Resolve the same short suffix at any worker width. The positional
    ;; prefix is contiguous. Keep the original packet for CALL-NEXT-METHOD
    ;; and validate all projected slots, including defaults, before entry.
    (local.set $position (select (local.get $required) (local.get $count) (local.get $keyed)))
    (if (i32.gt_u (local.get $bound) (i32.const 4))
      (then
        (local.set $arguments (array.new_default $objects (i32.add (local.get $bound) (i32.const 1))))
        (array.set $objects (local.get $arguments) (i32.const 0) ,(method-bound-context-wat))
        (array.copy $objects $objects (local.get $arguments) (i32.const 1)
          (local.get $packet) (i32.const 0) (local.get $position))
        (local.set $layout (struct.get $method-binding $layout (local.get $plan)))
        (local.set $index (i32.add (i32.const 2)
          (i32.shl (i32.sub (local.get $position) (local.get $required)) (i32.const 1))))
        (block $done (loop $suffix
          (br_if $done (i32.eq (local.get $position) (local.get $bound)))
          (local.set $key (array.get $vector (local.get $layout) (local.get $index)))
          (local.set $position (i32.add (local.get $position) (i32.const 1)))
          (array.set $objects (local.get $arguments) (local.get $position)
            ,(method-bound-value-wat '(local.get $key)
              '(array.get $vector (local.get $layout) (i32.add (local.get $index) (i32.const 1)))))
          (local.set $index (i32.add (local.get $index) (i32.const 2))) (br $suffix)))
        (call $native-validate-packet (local.get $arguments))
        (return_call $method-bound-wide (struct.get $direct-function $slot (local.get $binder))
          (local.get $arguments))))
    ,@(method-fixed-bindings-wat)
    ;; Select the actual positional closure at its bound arity. Its
    ;; checkpoint must be unable to service before using either the
    ;; attachment or its loader proof about the hidden operand.
    (block $miss
      (br_if $miss (i32.eqz (ref.test (ref null $method-context) (local.get $context))))
      (local.set $direct (br_on_null $miss (call $callback-entry
        (struct.get $direct-function $slot (local.get $binder)) (i32.add (local.get $bound) (i32.const 1)))))
      (if (i32.eq (local.get $bound) (i32.const 4))
        (then (local.set $entry ,(method-wide-entry-wat))))
      ,(native-bounded-work-debit-wat '(i32.const 1))
      (if (call $method-needs-context-p (local.get $direct) (ref.null $native-scalar-function) (local.get $bound))
        (then (local.set $context ,(method-bound-context-wat))))
      (return_call $method-bound-fixed (ref.cast (ref null $method-context) (local.get $context))
        (local.get $entry) (ref.as_non_null (local.get $direct)) (local.get $bound)
        ,@(loop for arg in '($x $y $z $w) collect `(extern.convert_any (local.get ,arg)))))
    ;; A servicing checkpoint can replace the attachment. Supply the
    ;; concrete activation and let the ordinary call select again.
    (local.set $context ,(method-bound-context-wat))
    (if (i32.eq (local.get $bound) (i32.const 4))
      (then (return_call $method-bound-wide (struct.get $direct-function $slot (local.get $binder))
        (array.new_fixed $objects 5 (local.get $context) (local.get $x) (local.get $y) (local.get $z) (local.get $w)))))
    (return_call $method-bound-invoke (local.get $binder) (local.get $context) (local.get $bound)
      (local.get $x) (local.get $y) (local.get $z)))
  #@(return_call $method-bound-general (local.get $binder) ,(method-bound-context-wat)
    (local.get $packet) (local.get $plan)))

(define-runtime-function $method-bound-public
    (($binder (ref $direct-function)) ($arguments :nullable-object)) (:nullable-object)
  (:locals ($packet (ref $objects)) ($context :nullable-object))
  #@(local.set $packet (ref.cast (ref $objects) (call $argument-context-arguments (call $argument-context (local.get $arguments)))))
  #@(call $arity-count (array.len (local.get $packet)) (i32.const 1) (i32.const 2147483647))
  #@(local.set $context (array.get $objects (local.get $packet) (i32.const 0)))
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $context))) :malformed-form)
  #@(return_call $method-bound-call (local.get $binder) (local.get $context)
    (ref.cast (ref $objects) (call $native-packet-tail (local.get $packet) (i32.const 1)))
    (ref.null $direct-function) (ref.null eq) (ref.null eq) (ref.null eq)))

;; Compare the actual symbol in the current bank, including after restore.
(defun method-key-wat (key)
  (let ((id (position key *runtime-symbols*)))
    (if id
        `(ref.as_non_null (array.get $objects (global.get $symbols) (i32.const ,id)))
        (clos-library-reference key))))

;; The owner and adapter are normally both functions. Preserve general
;; value admission for other representations, including a detached owner.
(defun method-callable-slot-wat ()
  (wat-fragment
    #@(block $admitted
      (block $other (result (ref null eq))
        (br_if $admitted (i32.eq (i32.and (struct.get $obj $tag
          (br_on_cast_fail $other (ref null eq) (ref $obj) (struct.get $cons $car (local.get $cell))))
          (i32.const 63)) (i32.const 8)))
        (struct.get $cons $car (local.get $cell)))
      (br_if $general (i32.eqz (call $lisp-value-p))))))

;; The separate execution cell is the storage of the method function.
;; It is neither a capability nor a cache of a location in B. Re-read its
;; physical shape and contents before use, including on restored methods.
(define-runtime-function $method-execution-cell (($method (ref $obj))) ((ref null $cons))
  (:locals ($cell :nullable-object))
  #@(if (i32.eqz (ref.test (ref $executable-method) (local.get $method)))
    (then (return (ref.null $cons))))
  #@(local.set $cell (struct.get $executable-method $execution (ref.cast (ref $executable-method) (local.get $method))))
  #@(if (ref.is_null (local.get $cell)) (then (return (ref.null $cons))))
  (wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $cell))) :malformed-form)
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (struct.get $cons $car (ref.cast (ref $cons) (local.get $cell))))) :malformed-form)
  #@(ref.cast (ref $cons) (local.get $cell)))

(define-runtime-function $method-property-cell (($method (ref $obj)) ($key :nullable-object)) (:nullable-object)
  #@(block $found (result (ref null eq))
    (if (ref.eq (local.get $key) ,(method-key-wat :function))
      (then (br_on_non_null $found (call $method-execution-cell (local.get $method)))))
    (return_call $property-cell (struct.get $obj $b (local.get $method)) (local.get $key))))

(define-runtime-function $method-plan-cell (($method (ref $obj))) ((ref null $cons))
  (:locals ($cell :nullable-object) ($value :nullable-object))
  ;; A hint may inspect an unconsumed receiver. Any invalid shape is
  ;; only a miss. The plan also compares CAR with its original adapter.
  #@(block $ordinary
    (br_if $ordinary (i32.eqz (ref.test (ref $executable-method) (local.get $method))))
    (local.set $cell (br_on_null $ordinary
      (struct.get $executable-method $execution (ref.cast (ref $executable-method) (local.get $method)))))
    (if (i32.eqz (ref.test (ref $cons) (local.get $cell))) (then (return (ref.null $cons))))
    (local.set $value (struct.get $cons $car (ref.cast (ref $cons) (local.get $cell))))
    (if (i32.eqz (ref.test (ref $direct-function) (local.get $value))) (then (return (ref.null $cons))))
    (if (i32.ne ,(wat-header-kind '(ref.cast (ref $direct-function) (local.get $value))) (i32.const 8))
      (then (return (ref.null $cons))))
    (return (ref.cast (ref $cons) (local.get $cell))))
  #@(ref.cast (ref null $cons) (call $call-next-property-cell
      (struct.get $obj $b (local.get $method)) ,(clos-library-reference :function))))

(define-runtime-function $method-active-cell (($method (ref $obj))) ((ref null $cons))
  #@(block $found (result (ref null $cons))
    (br_on_non_null $found (call $method-execution-cell (local.get $method)))
    (return_call $standard-method-function-cell (struct.get $obj $b (local.get $method)))))

;; %ENSURE-METHOD builds four pairs and ADD-METHOD prepends the owner.
;; A source location often precedes the owner. Check zero or one prefix
;; pair directly, then share the entire live suffix with the bounded walk.
;; Neither a stable root nor the old adapter excludes an interior edit.
(define-runtime-function $standard-method-function-cell (($root :nullable-object)) ((ref null $cons))
  (:locals ($cell (ref $cons)) ($key :nullable-object) ($remaining i32))
  #@(block $general
    (block $not-cons (result (ref null eq))
      (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) (local.get $root)))
      (local.set $key (struct.get $cons $car (local.get $cell)))
      (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons)
        (struct.get $cons $cdr (local.get $cell))))
      (block $owner
        (br_if $owner (ref.eq (local.get $key) ,(method-key-wat :generic-function)))
        (br_if $general (ref.eq (local.get $key) ,(method-key-wat :function)))
        (block $extended
          (br_if $extended (i32.eqz (ref.test (ref $obj) (local.get $key))))
          (br_if $extended (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $key))) (i32.const 6)))
          (br_if $extended (i32.eqz (ref.test (ref null $cons) (struct.get $cons $car (local.get $cell)))))
          (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $cell))))
          (br_if $extended (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell))
            ,(method-key-wat :generic-function))))
          (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $cell))))
          (br $owner))
        ;; Restart at the original root. Reserve five of the 32 pairs for
        ;; :GENERIC-FUNCTION and the four required method properties.
        (local.set $remaining (i32.const 27))
        (loop $prefix
          (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) (local.get $root)))
          (local.set $key (struct.get $cons $car (local.get $cell)))
          (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $cell))))
          (br_if $owner (ref.eq (local.get $key) ,(method-key-wat :generic-function)))
          (br_if $general (i32.eqz (local.get $remaining)))
          (br_if $general (ref.eq (local.get $key) ,(method-key-wat :function)))
          (br_if $general (i32.eqz (call $lisp-value-p (local.get $key))))
          (br_if $general (i32.eqz (call $lisp-value-p (struct.get $cons $car (local.get $cell)))))
          (local.set $root (struct.get $cons $cdr (local.get $cell)))
          (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
          (br $prefix)))
      ,(method-callable-slot-wat)
      ,@(loop for key in '(:qualifiers :lambda-list :specializers :function)
              for next = '(struct.get $cons $cdr (local.get $cell))
              for value = '(struct.get $cons $car (local.get $cell))
              append
              `((local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) ,next))
                (br_if $general (i32.eqz (ref.eq ,value ,(method-key-wat key))))
                (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) ,next))
                ,(if (eq key :function)
                     (method-callable-slot-wat)
                     `(br_if $general (i32.eqz (ref.test (ref null $cons) ,value))))))
      (if (ref.is_null (struct.get $cons $cdr (local.get $cell))) (then (return (local.get $cell))))
      (br $general))
    (drop))
  #@(ref.null $cons))

;; The descriptor is an executable unary CALL-METHOD, not a second claimed
;; method body. Bind its accelerated entry to the same live :FUNCTION cell.
;; A different root or cell value at a later stage takes the ordinary call.
(define-runtime-function $prepare-method-worker
    (($entry (ref $direct-function)) ($method (ref $obj)) ($slot i32) ($root :nullable-object)
     ($cell (ref $cons)) ($adapter (ref $direct-function)) ($body (ref $obj))) ((ref null $method-worker))
  (:locals ($plan (ref $method-worker)))
  #@(block $miss
    (block $eligible
      (if (ref.test (ref $direct-function) (local.get $body))
        (then (br_if $eligible (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 26)))))
      (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $body))))
      (if (ref.test (ref $native-scalar-function) (local.get $body))
        (then (br_if $miss (i32.eqz (call $native-scalar-owner-p (ref.cast (ref $native-scalar-function) (local.get $body))))))
        (else (br_if $miss (ref.is_null (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $body))))))))
    (local.set $plan (struct.new $method-worker (local.get $entry) (local.get $method)
      (local.get $root) (local.get $cell) (local.get $adapter) (local.get $body)))
    (array.set $objects (global.get $method-workers) (local.get $slot) (local.get $plan))
    (return (local.get $plan)))
  #@(ref.null $method-worker))

;; Read the current attachment in the same interval as CALLBACK-ENTRY.
(defun method-wide-entry-wat ()
  (wat-fragment
    #@(block $found (result (ref $native-wide-entry))
      (br_on_cast $found (ref func) (ref $native-wide-entry)
        (struct.get $native-direct-code $entry
          (ref.as_non_null (struct.get $native-function $direct (ref.as_non_null (local.get $direct))))))
      (br $miss))))

;; A positional method can drop the context only when its actual worker
;; cannot read the incoming first operand, at any arity. The loader checks
;; that worker's final body. Its private query never calls Lisp or polls.
;; The code descriptor owns an immutable entry. Re-read the live attachment
;; on every use, caching both answers by identity, never by a usage mask.
;; A scalar caller has already authenticated its separate count proof.
(define-runtime-function $method-needs-context-p
    (($direct (ref null $native-function)) ($scalar (ref null $native-scalar-function)) ($count i32)) (i32)
  #@(if (i32.eqz (ref.is_null (local.get $scalar)))
    (then (return (i32.eqz (call $native-scalar-ignores-first-p
      (ref.as_non_null (local.get $scalar)) (i32.add (local.get $count) (i32.const 1)))))))
  #@(block $unknown
    (return (i32.eqz (i32.and (i32.const 1) (call $native-direct-permissions
      (br_on_null $unknown (struct.get $native-function $direct (br_on_null $unknown (local.get $direct)))))))))
  #@(i32.const 1))

(define-runtime-function $method-worker-call
    (($entry (ref $direct-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($packet (ref null $objects))) (:nullable-object)
  (:locals ($mode i32) ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($root :nullable-object) ($live (ref null $cons)) ($cell (ref $cons)) ($adapter (ref $direct-function))
           ($slot i32) ($plan (ref $method-worker)) ($wide (ref null $native-wide-entry))
           ($body (ref $obj)) ($scalar (ref null $native-scalar-function)) ($direct (ref null $native-function))
           ($context (ref null $method-context)))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $entry)))
  #@(local.set $method (struct.get $direct-function $slot (local.get $entry)))
  #@(if (i32.eq (local.get $mode) (i32.const 9))
    (then
      (call $checked-method-triple (local.get $method))
      (local.set $next) (local.set $rest) (local.set $method)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    ;; An interior edit can detach a cached cell without changing its
    ;; contents or the root. Resolve the first live :FUNCTION on every call.
    (br_if $miss (i32.ne (call $tag (local.get $method)) (i32.const 23)))
    (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
    (local.set $cell (block $found (result (ref $cons))
      (if (i32.ge_u (local.get $count) (i32.const 4))
        (then (br_on_non_null $found (local.tee $live (call $method-active-cell (ref.cast (ref $obj) (local.get $method))))))
        (else (br_on_non_null $found (call $method-execution-cell (ref.cast (ref $obj) (local.get $method))))))
      (ref.cast (ref $cons) (br_on_null $miss
        (call $call-next-property-cell (local.get $root) ,(clos-library-reference :function))))))
    (local.set $slot (i32.and (i32.shr_u (struct.get $obj $tag (local.get $entry)) (i32.const 6)) (i32.const 255)))
    (local.set $plan (block $prepared (result (ref $method-worker))
      (block $prepare
        (local.set $plan (ref.cast (ref $method-worker) (br_on_null $prepare
          (array.get $objects (global.get $method-workers) (local.get $slot)))))
        (br_if $prepare (i32.eqz (ref.eq (local.get $entry) (struct.get $method-worker $entry (local.get $plan)))))
        (br_if $prepare (i32.eqz (ref.eq (local.get $method) (struct.get $method-worker $method (local.get $plan)))))
        (br_if $prepare (i32.eqz (ref.eq (local.get $root) (struct.get $method-worker $root (local.get $plan)))))
        (br_if $prepare (i32.eqz (ref.eq (local.get $cell) (struct.get $method-worker $cell (local.get $plan)))))
        (br_if $prepare (i32.eqz (ref.eq (struct.get $method-worker $adapter (local.get $plan))
          (struct.get $cons $car (local.get $cell)))))
        (br $prepared (local.get $plan)))
      (local.set $adapter (block $found (result (ref $direct-function))
        (br_on_cast $found (ref null eq) (ref $direct-function) (struct.get $cons $car (local.get $cell)))
        (br $miss)))
      (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get $adapter)) (i32.const 18)))
      (local.set $body (block $found (result (ref $obj))
        (br_on_cast $found (ref null eq) (ref $obj) (struct.get $direct-function $slot (local.get $adapter)))
        (br $miss)))
      (block $cacheable
        (br_if $cacheable (ref.is_null (local.get $live)))
        (br_if $cacheable (i32.eqz (ref.test (ref $native-function) (local.get $body))))
        (br_if $cacheable (ref.test (ref $native-scalar-function) (local.get $body)))
        ;; Four actuals plus context cannot fit a narrow worker. Keep the
        ;; original packet for any escaped continuation. With no packet,
        ;; the small caller supplied exactly four positional operands.
        (if (ref.is_null (local.get $packet))
          (then (local.set $packet (array.new_fixed $objects 4
            (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
        (block $checked
          (block $miss
            (br_if $miss (i32.gt_u (local.get $count) (i32.const 15)))
            (local.set $direct (br_on_null $miss
              (call $callback-entry (local.get $body) (i32.add (local.get $count) (i32.const 1)))))
            (local.set $wide ,(method-wide-entry-wat))
            (call $native-validate-packet (ref.as_non_null (local.get $packet)))
            ,(native-bounded-work-debit-wat '(i32.const 1))
            (br $checked))
          (local.set $direct (ref.null $native-function)))
        (if (call $method-needs-context-p (local.get $direct) (ref.null $native-scalar-function) (local.get $count))
          (then (local.set $context (struct.new $method-context (call $allocate-object-tag (i32.const 53))
            (i32.eq (local.get $mode) (i32.const 24)) (f64.const 0) (ref.null $digits)
            (struct.get $direct-function $owner (local.get $entry)) (local.get $method)
            (local.get $rest) (local.get $packet) (local.get $next)))))
        (if (i32.eqz (ref.is_null (local.get $direct)))
          (then (return_call $method-wide-worker (local.get $context) (local.get $wide)
            (ref.as_non_null (local.get $direct)) (ref.as_non_null (local.get $packet)))))
        ;; Service, debugger and changed attachment use the captured body
        ;; and the same lexical context through the ordinary APPLY entry.
        (return_call $apply (local.get $body)
          (call $native-prepend-argument (local.get $context) (ref.as_non_null (local.get $packet)))))
      (br_on_null $miss (call $prepare-method-worker (local.get $entry) (ref.cast (ref $obj) (local.get $method))
        (local.get $slot) (local.get $root) (local.get $cell) (local.get $adapter) (local.get $body)))))
    (local.set $body (struct.get $method-worker $body (local.get $plan)))
    (block $ready
      (if (ref.test (ref $direct-function) (local.get $body))
        (then (br_if $miss (struct.get $obj $n (local.get $body))) (br $ready)))
      (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
      ;; Four actuals leave room for the context only in a scalar worker
      ;; or in the wide invocation after the live property lookup.
      (if (i32.lt_u (local.get $count) (i32.const 4))
        (then
          (local.set $direct (call $callback-entry (local.get $body) (i32.add (local.get $count) (i32.const 1))))
          (br_if $ready (i32.eqz (ref.is_null (local.get $direct))))))
      (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $body))))
      (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $body))))))
      (local.set $scalar (ref.cast (ref $native-scalar-function) (local.get $body))))
    ;; Positional and scalar native entries consume slots. A prepared binder
    ;; and the public fallback consume the packet itself.
    (if (i32.and (i32.eqz (ref.is_null (local.get $packet))) (i32.eqz (ref.test (ref $direct-function) (local.get $body))))
      (then
        ,@(loop for arg in '($a $b $c $d) for index from 0 collect
            `(local.set ,arg (call $native-packed-argument (ref.as_non_null (local.get $packet)) (i32.const ,index))))))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (if (call $method-needs-context-p (local.get $direct) (local.get $scalar) (local.get $count))
      (then
        (if (ref.is_null (local.get $packet))
          (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
            (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
        ;; A binder needs the original packet. Its positional worker
        ;; decides whether the lexical activation is also needed.
        (if (ref.test (ref $direct-function) (local.get $body))
          (then (return_call $method-bound-call (ref.cast (ref $direct-function) (local.get $body))
            (ref.null eq) (ref.as_non_null (local.get $packet))
            (local.get $entry) (local.get $method) (local.get $rest) (local.get $next))))
        (local.set $context (struct.new $method-context (call $allocate-object-tag (i32.const 53))
          (i32.eq (local.get $mode) (i32.const 24)) (f64.const 0) (ref.null $digits)
          (struct.get $direct-function $owner (local.get $entry)) (local.get $method)
          (local.get $rest) (local.get $packet) (local.get $next)))))
    (if (i32.eqz (ref.is_null (local.get $direct)))
      (then (return_call $native-direct-full
        (ref.as_non_null (local.get $direct)) (local.get $context) (local.get $a) (local.get $b) (local.get $c))))
    (return_call $native-scalar-full (ref.as_non_null (local.get $scalar))
      (i32.add (local.get $count) (i32.const 1)) (local.get $context)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
  #@(if (ref.is_null (local.get $packet))
    (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(return_call $invoke-method (struct.get $direct-function $owner (local.get $entry)) (local.get $method)
    (local.get $rest) (local.get $packet) (local.get $next) (i32.eq (local.get $mode) (i32.const 24))))

;; The program is the public effective itself. Each instruction calls the
;; actual expanded callable, on the same invocation's original arguments.
(define-runtime-function $method-sequence-step
    (($entry :nullable-object) ($packet (ref $objects))) (:nullable-object)
  (:locals ($mode i32) ($step (ref $direct-function)) ($target (ref $method-target))
           ($count i32) ($bits i32) ($direct (ref $native-function)) ($code (ref $native-direct-code))
           ($context (ref null $method-context)) ($method :nullable-object) ($rest :nullable-object)
           ($next :nullable-object) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
  ;; Select after all preceding callbacks. A warm short instruction can
  ;; transfer the exact operands it just checked to the selected worker.
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $count (array.len (local.get $packet)))
    (block $cold
      (br_if $cold (i32.gt_u (local.get $count) (i32.const 4)))
      (local.set $step (block $found (result (ref $direct-function))
        (br_on_cast $found (ref null eq) (ref $direct-function) (local.get $entry))
        (br $miss)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $step)) (i32.const 8)))
      (br_if $miss (struct.get $obj $n (local.get $step)))
      (local.set $target (br_on_null $cold (call $current-method-target
        ,(method-target-slot-wat) (local.get $step) (local.get $count))))
      ;; Even a scalar worker that validates its own inputs must never
      ;; install its frame or take its debit before packet admission.
      (block $done
        ,@(loop for name in '($a $b $c $d) for index from 0 append
            `((br_if $done (i32.eq (local.get $count) (i32.const ,index)))
              (br_if $miss (i32.eqz (call $lisp-value-p (local.tee ,name
                (array.get $objects (local.get $packet) (i32.const ,index)))))))))
      ,(native-bounded-work-debit-wat '(i32.const 2))
      (local.set $bits (struct.get $method-target $bits (local.get $target)))
      (if (i32.eqz (i32.and (local.get $bits) (i32.const 1)))
        (then
          ,@(loop for name in '($method $rest $next) collect
              `(local.set ,name (struct.get $method-target ,name (local.get $target))))
          (local.set $context ,(method-activation-wat))))
      (local.set $direct (struct.get $method-target $direct (local.get $target)))
      ;; A null attachment on this live target denotes an authenticated
      ;; scalar worker. Otherwise count four needs the wide entry.
      (local.set $code (block $attached (result (ref $native-direct-code))
        (br_on_non_null $attached (struct.get $method-target $code (local.get $target)))
        (return_call $native-scalar-full (ref.cast (ref $native-scalar-function) (local.get $direct))
          (i32.add (local.get $count) (i32.const 1)) (local.get $context)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
      (if (i32.eq (local.get $count) (i32.const 4))
        (then (return_call $method-bound-fixed (local.get $context)
          (struct.get $method-target $entry (local.get $target)) (local.get $direct) (local.get $count)
          (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
          (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)))))
      (block $framed
        (br_if $framed (i32.lt_u (local.get $bits) (i32.const 4)))
        (br_if $framed (i32.eqz (call $native-leaf-ready-p (local.get $direct)
          (local.get $code) (local.get $bits) (i32.const 0))))
        (return (ref.cast (ref null eq) (any.convert_extern
          (call_ref $native-direct-entry (ref.null extern)
            (extern.convert_any (local.get $context)) (extern.convert_any (local.get $a))
            (extern.convert_any (local.get $b)) (extern.convert_any (local.get $c))
            (ref.cast (ref $native-direct-entry) (struct.get $native-direct-code $entry (local.get $code))))))))
      (return_call $native-ordinary-full (local.get $direct)
        (local.get $context) (local.get $a) (local.get $b) (local.get $c)))
    (call $method-select (local.get $entry) (local.get $count)
      (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $packet))
    (br_on_null $miss)
    (return_call $method-wide-worker (local.get $packet)))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.test (ref $direct-function) (local.get $entry))))
    (local.set $step (ref.cast (ref $direct-function) (local.get $entry)))
    (br_if $ordinary (i32.ne (i32.and (struct.get $obj $tag (local.get $step)) (i32.const 63)) (i32.const 8)))
    (br_if $ordinary (struct.get $obj $n (local.get $step)))
    (local.set $mode (struct.get $direct-function $mode (local.get $step)))
    (br_if $ordinary (i32.eqz (i32.or (i32.le_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 1))
      (i32.eq (local.get $mode) (i32.const 24)))))
    ;; A prior method or the checkpoint can invalidate a mutable argument.
    ;; The direct worker can ignore a raw slot. Admit the entire packet
    ;; here just as ARGUMENT-CONTEXT does on the public path below.
    (call $native-validate-packet (local.get $packet))
    (return_call $method-worker-call (local.get $step) (array.len (local.get $packet))
      (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)
      (local.get $packet)))
  #@(return_call $apply-ready (local.get $entry)
    (array.new_fixed $objects 1 (call $argument-context (local.get $packet)))))

(define-runtime-function $method-sequence
    (($effective (ref $direct-function)) ($packet (ref $objects))) (:nullable-object)
  (:locals ($program (ref $vector)) ($primary i32) ($limit i32) ($index i32) ($stop i32) ($keys :nullable-object)
           ($result :nullable-object) ($second :nullable-object) ($third :nullable-object)
           ($extra :nullable-object) ($count i32))
  #@(local.set $program (ref.cast (ref $vector) (call $method-program-data (local.get $effective))))
  #@(local.set $limit (call $vector-length (local.get $program)))
  #@(local.set $primary (call $natural-count (array.get $vector (local.get $program) (i32.const 0))))
  #@(if (i32.ge_u (local.get $primary) (i32.const 64))
    (then (local.set $stop (local.get $primary))
          (local.set $primary (i32.sub (local.get $limit) (i32.const 1))))
    (else (local.set $primary (i32.add (local.get $primary) (i32.const 1)))))
  #@(local.set $keys (struct.get $direct-function $owner (local.get $effective)))
  #@(if (i32.eqz (ref.is_null (local.get $keys)))
    (then
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      ,(wat-arity 3 3 #@(call $checked-apply-count (local.get $keys)))
      (call $check-effective-keywords (local.get $packet) (local.get $keys))))
  #@(local.set $index (i32.const 1))
  #@(block $done (loop $before
    (br_if $done (i32.eq (local.get $index) (local.get $primary)))
    (local.set $result (call $method-sequence-step (array.get $vector (local.get $program) (local.get $index)) (local.get $packet)))
    ;; AND stops on NIL, OR on a true primary. An early exit supplies
    ;; exactly one value. The final step below passes through all values.
    (if (i32.eq (local.get $stop) (select (i32.const 64) (i32.const 65) (ref.is_null (local.get $result))))
      (then (call $clear-values) (return (local.get $result))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $before)))
  #@(local.set $index (i32.add (local.get $primary) (i32.const 1)))
  #@(if (i32.eq (local.get $index) (local.get $limit))
    (then (return_call $method-sequence-step (array.get $vector (local.get $program) (local.get $primary)) (local.get $packet))))
  #@(local.set $result (call $method-sequence-step (array.get $vector (local.get $program) (local.get $primary)) (local.get $packet)))
  #@(call $capture-values)
  #@(local.set $count) #@(local.set $extra) #@(local.set $third) #@(local.set $second)
  #@(loop $after
    (drop (call $method-sequence-step (array.get $vector (local.get $program) (local.get $index)) (local.get $packet)))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (br_if $after (i32.lt_u (local.get $index) (local.get $limit))))
  #@(call $restore-values (local.get $second) (local.get $third) (local.get $extra) (local.get $count))
  #@(local.get $result))

;; These speculative readers are bounded and never call Lisp or poll. A
;; missing/borrowed/malformed fact keeps the ordinary applicability check.
(define-runtime-function $call-next-property-cell (($properties :nullable-object) ($key :nullable-object)) (:nullable-object)
  (:locals ($remaining i32) ($indicator (ref $cons)) ($cell (ref $cons)) ($found :nullable-object))
  #@(local.set $remaining (i32.const 32))
  #@(block $end (result (ref null eq))
    (loop $next
      (local.set $indicator (br_on_cast_fail $end (ref null eq) (ref $cons) (local.get $properties)))
      (local.set $cell (br_on_cast_fail $end (ref null eq) (ref $cons)
        (struct.get $cons $cdr (local.get $indicator))))
      ;; Keep the first occurrence but require a complete, paired spine.
      (if (i32.and (ref.is_null (local.get $found))
            (ref.eq (struct.get $cons $car (local.get $indicator)) (local.get $key)))
        (then (local.set $found (local.get $cell))))
      (local.set $properties (struct.get $cons $cdr (local.get $cell)))
      (br_if $next (local.tee $remaining (i32.sub (local.get $remaining) (i32.const 1)))))
    (local.get $properties))
  #@(drop)
  ;; On an unpaired indicator PROPERTIES still points to that indicator.
  #@(select (result (ref null eq)) (local.get $found) (ref.null eq) (ref.is_null (local.get $properties))))

(define-runtime-function $call-next-property (($properties :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(call $car (call $call-next-property-cell (local.get $properties) (local.get $key))))

;; INTERN-EQL-SPECIALIZER installs :OBJECT and ADD-DIRECT-METHOD prepends
;; :DIRECT-METHODS. Skip one complete nonmatching pair at most. Check the
;; entire spine, restarting the bounded first-key reader on any other shape.
(define-runtime-function $generic-specializer-cell (($properties :nullable-object)) ((ref null $cons))
  (:locals ($cell (ref $cons)) ($key :nullable-object))
  #@(local.set $key ,(clos-library-reference :object))
  #@(block $general
    (block $other (result (ref null eq))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $properties)))
      (if (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell)) (local.get $key)))
        (then
          (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $cell))))
          (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $cell))))
          (br_if $general (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell)) (local.get $key))))))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
        (struct.get $cons $cdr (local.get $cell))))
      (br_if $general (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $cell)))))
      (return (local.get $cell)))
    (drop))
  #@(ref.cast (ref null $cons) (call $call-next-property-cell (local.get $properties) (local.get $key))))

(define-runtime-function $call-next-small-count (($args :nullable-object)) (i32)
  (:locals ($count i32) ($size i32) ($item :nullable-object))
  #@(local.set $args (call $argument-context-arguments (local.get $args)))
  #@(block $miss
    (if (ref.test (ref $objects) (local.get $args))
      (then
        (local.set $size (array.len (ref.cast (ref $objects) (local.get $args))))
        (br_if $miss (i32.gt_u (local.get $size) (i32.const 4)))
        (block $done (loop $packet
          (br_if $done (i32.eq (local.get $count) (local.get $size)))
          (local.set $item (array.get $objects (ref.cast (ref $objects) (local.get $args)) (local.get $count)))
          (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
          (local.set $count (i32.add (local.get $count) (i32.const 1))) (br $packet)))
        (return (local.get $size))))
    (loop $list
      (if (ref.is_null (local.get $args)) (then (return (local.get $count))))
      (br_if $miss (i32.ge_u (local.get $count) (i32.const 4)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $args))))
      (local.set $item (call $car (local.get $args)))
      (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
      (local.set $args (call $cdr (local.get $args)))
      (local.set $count (i32.add (local.get $count) (i32.const 1))) (br $list)))
  #@(i32.const -1))

(define-runtime-function $call-next-small-list-count (($list :nullable-object)) (i32)
  #@(if (i32.or (ref.test (ref $objects) (local.get $list))
        (ref.test (ref $method-context) (local.get $list)))
    (then (return (i32.const -1))))
  #@(call $call-next-small-count (local.get $list)))

(define-runtime-function $dispatch-ready-cpl (($object :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($cpl :nullable-object) ($scan :nullable-object)
           ($remaining i32) ($top i32) ($tag i32))
  ;; Unknown representations and classes that may finalize through a user MOP
  ;; method retain the protocol. In particular do not lazily create conditions.
  #@(if (i32.eqz (ref.is_null (local.get $object)))
    (then
      (if (i32.eqz (ref.test (ref i31) (local.get $object)))
        (then
          (if (i32.eqz (call $lisp-value-p (local.get $object))) (then (return (ref.null eq))))
          (local.set $tag (call $tag (local.get $object)))
          (if (i32.or (i32.eq (local.get $tag) (i32.const 17))
                (i32.or (i32.eq (local.get $tag) (i32.const 35))
                  (i32.and (i32.eq (local.get $tag) (i32.const 1))
                    (i32.eqz (ref.test (ref $fixnum) (local.get $object))))))
            (then (return (ref.null eq))))
          (if (i32.and (i32.eq (local.get $tag) (i32.const 8))
                (i32.eq (call $value-n (local.get $object)) (i32.const 2147483645)))
            (then (return (ref.null eq))))))))
  #@(local.set $class (call $dispatch-class-known (local.get $object)))
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $class))) (then (return (ref.null eq))))
  #@(if (i32.ne (call $tag (local.get $class)) (i32.const 23)) (then (return (ref.null eq))))
  #@(if (ref.is_null (call $call-next-property
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :finalized)))
    (then (return (ref.null eq))))
  #@(local.set $cpl (call $call-next-property
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :cpl)))
  #@(local.set $scan (local.get $cpl))
  #@(if (i32.eqz (ref.test (ref $cons) (local.get $scan))) (then (return (ref.null eq))))
  #@(if (i32.eqz (ref.eq (call $car (local.get $scan)) (local.get $class)))
    (then (return (ref.null eq))))
  #@(local.set $remaining (i32.const 64))
  #@(loop $next
    (if (ref.is_null (local.get $scan))
      (then (return (if (result (ref null eq)) (local.get $top)
        (then (local.get $cpl)) (else (ref.null eq))))))
    (if (i32.eqz (local.get $remaining)) (then (return (ref.null eq))))
    (if (i32.eqz (ref.test (ref $cons) (local.get $scan))) (then (return (ref.null eq))))
    (if (ref.eq (call $car (local.get $scan)) (call $named-class ,(clos-library-reference t)))
      (then (local.set $top (i32.const 1))))
    (local.set $scan (call $cdr (local.get $scan)))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1))) (br $next))
  #@(ref.null eq))

(define-runtime-function $call-next-argument-ready-p (($object :nullable-object)) (i32)
  #@(i32.eqz (ref.is_null (call $dispatch-ready-cpl (local.get $object)))))

(define-runtime-function $call-next-replacement-ready-p
    (($gf :nullable-object) ($original :nullable-object) ($replacement :nullable-object)) (i32)
  (:locals ($info :nullable-object) ($cache (ref null $objects))
           ($cell :nullable-object) ($parameters :nullable-object) ($methods :nullable-object)
           ($token :nullable-object) ($version :nullable-object) ($proof :nullable-object)
           ($protocol :nullable-object) ($standard :nullable-object) ($binding :nullable-object)
           ($old :nullable-object) ($new :nullable-object) ($a :nullable-object) ($b :nullable-object)
           ($specs :nullable-object) ($specializer :nullable-object) ($count i32) ($position i32)
           ($changed i32) ($remaining i32))
  #@(block $miss
    ;; The caller owns the application checkpoint. Selection itself is pure.
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.is_null (call $symbol-value ,(clos-library-reference '%booting)))))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $gf))))
    (br_if $miss (i32.ne (call $tag (local.get $gf)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $gf)) (i32.const 2147483645)))
    (local.set $info (call $funcallable-state (local.get $gf)))
    (local.set $cache (call $generic-checked-metadata-cache (local.get $info)))
    (br_if $miss (ref.is_null (local.get $cache)))
    ,@(loop for (name local) in '((:lambda-list $parameters) (:methods $methods) (:cache-token $token)) collect
      `(block
         (local.set $cell (array.get $objects (local.get $cache)
           (i32.const ,(1+ (position name *generic-property-cache-keys*)))))
         (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $cell))))
         ;; A canonical array and its owned marker do not authenticate cached
         ;; cells. Require the first live property cell that CAM will observe.
         (br_if $miss (i32.eqz (ref.eq (local.get $cell)
           (call $call-next-property-cell (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $info)))
             ,(clos-library-reference name)))))
         (local.set ,local (call $car (local.get $cell)))))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $token)) (i32.const 1)))
    (local.set $version (global.get $generic-dispatch-version))
    (if (ref.is_null (call $generic-protocol-pristine))
      (then
        (local.set $cell (array.get $objects (local.get $cache)
          (i32.const ,(1+ (position :cache-protocol *generic-property-cache-keys*)))))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $cell))))
        (br_if $miss (i32.eqz (ref.eq (local.get $cell)
          (call $call-next-property-cell (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $info)))
            ,(clos-library-reference :cache-protocol)))))
        (local.set $proof (call $car (local.get $cell)))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $proof))))
        (br_if $miss (i32.eqz (ref.eq (call $car (local.get $proof)) (local.get $version))))
        (br_if $miss (ref.is_null (call $cdr (local.get $proof))))))
    ;; Also observe the actual public CAM binding, not just a cached epoch.
    (local.set $protocol (call $symbol-value ,(clos-library-reference '%standard-dispatch-protocols)))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $protocol)) (i32.const 3)))
    (local.set $protocol (call $car (local.get $protocol)))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $protocol)) (i32.const 3)))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $protocol))
      (call $symbol (i32.const ,(runtime-symbol-id 'compute-applicable-methods))))))
    (local.set $standard (call $car (call $cdr (local.get $protocol))))
    (local.set $binding (call $function-binding (call $symbol (i32.const ,(runtime-symbol-id 'compute-applicable-methods)))))
    (br_if $miss (ref.is_null (local.get $binding)))
    (br_if $miss (i32.eqz (ref.eq (local.get $binding) (local.get $standard))))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $standard))))
    (br_if $miss (i32.ne (call $tag (local.get $standard)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $standard)) (i32.const 2147483645)))
    (local.set $cell (call $funcallable-state (local.get $standard)))
    (br_if $miss (ref.is_null (call $generic-checked-metadata-cache (local.get $cell))))
    (local.set $proof (struct.get $obj $b (ref.cast (ref $obj) (local.get $cell))))
    (local.set $cell (call $call-next-property (local.get $proof) ,(clos-library-reference :methods)))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $cell)) (i32.const 1)))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $cell))
      (call $car (call $cdr (call $cdr (local.get $protocol)))))))
    (local.set $cell (call $call-next-property (local.get $proof) ,(clos-library-reference :method-combination-name)))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $cell)) (i32.const 1)))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $cell)) ,(clos-library-reference 'standard))))
    (local.set $cell (call $call-next-property (local.get $proof) ,(clos-library-reference :discriminating-function)))
    (if (i32.eqz (ref.is_null (local.get $cell)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref $generic-discriminator) (local.get $cell))))
        (br_if $miss (i32.eqz (ref.eq (struct.get $generic-discriminator $owner
          (ref.cast (ref $generic-discriminator) (local.get $cell))) (local.get $standard))))))
    (local.set $old (call $argument-context-arguments (local.get $original)))
    (local.set $new (call $argument-context-arguments (local.get $replacement)))
    (local.set $count (call $call-next-small-count (local.get $new)))
    (br_if $miss (i32.or (i32.eqz (local.get $count)) (i32.gt_u (local.get $count) (i32.const 4))))
    (br_if $miss (i32.ne (call $call-next-small-count (local.get $old)) (local.get $count)))
    (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $parameters)) (local.get $count)))
    (br_if $miss (i32.eqz (call $generic-fixed-arity-p (local.get $parameters) (local.get $count))))
    (block $compared (loop $arguments
      (br_if $compared (i32.eq (local.get $position) (local.get $count)))
      ,@(loop for (input result) in '(($old $a) ($new $b)) collect
        `(if (ref.test (ref $objects) (local.get ,input))
           (then (local.set ,result (array.get $objects (ref.cast (ref $objects) (local.get ,input)) (local.get $position))))
           (else (local.set ,result (call $car (local.get ,input)))
             (local.set ,input (call $cdr (local.get ,input))))))
      (br_if $miss (i32.eqz (call $call-next-argument-ready-p (local.get $a))))
      (if (i32.eqz (ref.eq (local.get $a) (local.get $b)))
        (then
          (br_if $miss (i32.eqz (call $call-next-argument-ready-p (local.get $b))))
          (local.set $changed (i32.or (local.get $changed) (i32.shl (i32.const 1) (local.get $position))))))
      (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $arguments)))
    ;; A profile CELL is not authority for its mutable contents. Validate every
    ;; changed position against the current method specializers themselves.
    (local.set $remaining (i32.const 16))
    (block $checked (loop $methods
      (br_if $checked (ref.is_null (local.get $methods)))
      (br_if $miss (i32.eqz (local.get $remaining)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $methods))))
      (local.set $cell (call $car (local.get $methods)))
      (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $cell))))
      (br_if $miss (i32.ne (call $tag (local.get $cell)) (i32.const 23)))
      (local.set $specs (call $call-next-property
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $cell))) ,(clos-library-reference :specializers)))
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $specs)) (local.get $count)))
      (local.set $position (i32.const 0))
      (block $specialized (loop $specializers
        (br_if $specialized (ref.is_null (local.get $specs)))
        (local.set $specializer (call $car (local.get $specs)))
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $specializer))))
        (br_if $miss (i32.ne (call $tag (local.get $specializer)) (i32.const 23)))
        (br_if $miss (ref.is_null (call $call-next-property
          (struct.get $obj $b (ref.cast (ref $obj) (local.get $specializer))) ,(clos-library-reference :class-metaobject))))
        (if (i32.and (local.get $changed) (i32.shl (i32.const 1) (local.get $position)))
          (then (br_if $miss (i32.eqz (ref.eq (local.get $specializer) (call $named-class ,(clos-library-reference t)))))))
        (local.set $specs (call $cdr (local.get $specs)))
        (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $specializers)))
      (local.set $methods (call $cdr (local.get $methods)))
      (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1))) (br $methods)))
    (return (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $call-next (($context :nullable-object) ($replacement :nullable-object)) (:nullable-object)
  (:locals ($packed (ref null $method-context)) ($next :nullable-object) ($arguments :nullable-object)
           ($call-args (ref null $objects)))
  ;; Public method functions can use a dynamically bound list context.
  #@(if (i32.eqz (ref.test (ref $method-context) (local.get $context)))
    (then (return_call $apply ,(clos-library-reference '%call-next-list)
      (array.new_fixed $objects 2 (local.get $context) (local.get $replacement)))))
  #@(local.set $packed (ref.cast (ref $method-context) (local.get $context)))
  (wat-fail-when #@(struct.get $obj $n (local.get $packed)) :control-error)
  #@(local.set $next (struct.get $method-context $next (local.get $packed)))
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $replacement))) (i32.eqz (ref.is_null (local.get $next))))
    (then
      (if (i32.eqz (global.get $debug-evaluating))
        (then
          ;; Retain precisely the old helper application's admission and entry
          ;; checkpoint. Misses use its ordinary postcheckpoint frame owner.
          (local.set $call-args (array.new_fixed $objects 2 (local.get $context) (local.get $replacement)))
          (call $native-validate-packet (ref.as_non_null (local.get $call-args)))
          (if (global.get $thread-active) (then (call $thread-checkpoint)))
          (call $clear-values)
          (block $ordinary
            (br_if $ordinary (struct.get $obj $n (local.get $packed)))
            (br_if $ordinary (i32.eqz (ref.test (ref $obj) (local.get $next))))
            (br_if $ordinary (i32.ne (call $tag (local.get $next)) (i32.const 8)))
            ;; A raw replacement packet is not part of this Lisp list protocol.
            (br_if $ordinary (ref.test (ref $objects) (local.get $replacement)))
            (br_if $ordinary (i32.eqz (call $call-next-replacement-ready-p
              (struct.get $obj $a (local.get $packed))
              (struct.get $method-context $args (local.get $packed)) (local.get $replacement))))
            ;; ARGUMENT-CONTEXT preserves each argument and cannot poll
            ;; or call Lisp on success. The applicability check still holds.
            (local.set $arguments (call $argument-context (local.get $replacement)))
            (return_call $apply (local.get $next) (array.new_fixed $objects 1 (local.get $arguments))))
          (return_call $apply0-ready ,(clos-library-reference '%call-next-list) (local.get $call-args))))))
  ;; Changed applicability and NO-NEXT-METHOD are live public MOP boundaries.
  #@(if (i32.or (i32.eqz (ref.is_null (local.get $replacement))) (ref.is_null (local.get $next)))
    (then (return_call $apply ,(clos-library-reference '%call-next-list)
      (array.new_fixed $objects 2 (local.get $context) (local.get $replacement)))))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.test (ref $direct-function) (local.get $next))))
    (local.set $arguments (struct.get $method-context $args (local.get $packed)))
    (br_if $ordinary (i32.eqz (ref.test (ref $objects) (local.get $arguments))))
    (br_if $ordinary (i32.gt_u (i32.sub (struct.get $direct-function $mode
      (ref.cast (ref $direct-function) (local.get $next))) (i32.const 8)) (i32.const 1)))
    (call $native-validate-packet (ref.cast (ref $objects) (local.get $arguments)))
    (return_call $method-sequence-step (local.get $next) (ref.cast (ref $objects) (local.get $arguments))))
  #@(return_call $apply (local.get $next) (array.new_fixed $objects 1 (local.get $context))))

;; A fixed call supplies up to four operands. Read the actual slots once
;; and pad the remaining worker positions without consulting usage hints.
(defun method-packet-slots-wat (width)
  (loop for index below width collect
        `(if (result externref) (i32.gt_u (array.len (local.get $packet)) (i32.const ,index))
           (then (extern.convert_any (array.get $objects (local.get $packet) (i32.const ,index))))
           (else (ref.null extern)))))

;; Fixed callers already have every slot in hand. A continuation passes
;; the original packet separately, even if the next worker needs no
;; lexical context of its own.
(define-runtime-function $method-short-body
    (($context (ref null $method-context)) ($entry (ref null $native-wide-entry)) ($name (ref $native-function))
     ($owner externref) ($count i32) ($a externref) ($b externref) ($c externref) ($d externref))
    (externref)
  #@(if (i32.eqz (ref.is_null (local.get $entry)))
    (then (return_call_ref $native-wide-entry
      (local.get $owner) (extern.convert_any (local.get $context))
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      ,@(make-list 11 :initial-element '(ref.null extern))
      (ref.as_non_null (local.get $entry)))))
  #@(if (ref.is_null (struct.get $native-function $direct (local.get $name)))
    (then (return_call_ref $native-scalar-entry (extern.convert_any (local.get $name))
      (i32.add (local.get $count) (i32.const 1)) (extern.convert_any (local.get $context))
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $name))))))
  #@(return_call_ref $native-direct-entry (local.get $owner)
    (extern.convert_any (local.get $context)) (local.get $a) (local.get $b) (local.get $c)
    (call $native-narrow-entry (local.get $name)
      (ref.as_non_null (struct.get $native-function $direct (local.get $name))))))

(define-runtime-function $method-selected-body
    (($context (ref null $method-context)) ($entry (ref null $native-wide-entry)) ($name (ref $native-function))
     ($owner externref) ($packet (ref $objects)))
    (externref)
  #@(if (i32.le_u (array.len (local.get $packet)) (i32.const 4))
    (then (return_call $method-short-body (local.get $context) (local.get $entry) (local.get $name)
      (local.get $owner) (array.len (local.get $packet)) ,@(method-packet-slots-wat 4))))
  ;; A packet with 5..15 actuals always uses a checked wide attachment.
  #@(return_call_ref $native-wide-entry
    (local.get $owner) (extern.convert_any (local.get $context))
    ,@(loop for index below 5 collect
        `(extern.convert_any (array.get $objects (local.get $packet) (i32.const ,index))))
    ,@(loop for index from 5 below 15 collect
        `(extern.convert_any (call $native-packed-argument (local.get $packet) (i32.const ,index))))
    (ref.as_non_null (local.get $entry))))

;; The selector has admitted the entire packet or every positional slot,
;; including padding, and paid all observations without service. Only an
;; audited direct worker may take a NIL closure. Never change its lexical
;; operand or the packet supplied to an escaped continuation.
(defun method-worker-entry-wat (fixed leaf)
  #@(call ,(if fixed '$method-short-body '$method-selected-body)
    (local.get $context) (local.get $entry) (local.get $name)
    ,(if leaf
         '(block (result externref)
            (br_if $framed (i32.eqz (call $native-leaf-p (local.get $name) (i32.eqz (ref.is_null (local.get $entry))))))
            (ref.null extern))
         '(extern.convert_any (local.get $name)))
    ,@(if fixed
          '((local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))
          '((local.get $packet)))))

;; The private primitive makes no dynamic bindings. Unless the entire
;; invocation is an unobservable leaf, paired workers share one cleanup
;; and retain both backtrace entries through result admission and transfers.
(defmacro define-method-worker (name demand &key paired fixed)
  `(define-runtime-function ,name
       (($context (ref null $method-context)) ($entry (ref null $native-wide-entry))
        ($name (ref $native-function))
        ,@(if fixed '(($count i32) ($a externref) ($b externref) ($c externref) ($d externref))
                    '(($packet (ref $objects))))
        ,@(when paired '(($outer :nullable-object)))
        ,@(when (eq demand :external) '(($flags i32))))
       ,(ecase demand
          (:full '(:nullable-object))
          (:external '(externref))
          (:capture '(externref externref externref externref i32)))
     (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
              ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object)
              ,@(when paired '(($inner-slot i32) ($inner-frame :nullable-object))))
     (native-framed-worker-wat (method-worker-entry-wat ,fixed nil)
       ,(not (eq demand :external)) ',(and paired '$outer) (method-worker-entry-wat ,fixed t))
     ,@(when (eq demand :capture) (list '#@(return_call $native-fixed-captured-result)))))

(define-method-worker $method-next-worker :full :paired t)
(define-method-worker $method-next-fixed :external :paired t)
(define-method-worker $method-next-captured :capture :paired t)
(define-method-worker $method-wide-worker :full)
(define-method-worker $method-bound-fixed :full :fixed t)
(define-method-worker $method-fixed :external :fixed t)
(define-method-worker $method-captured :capture :fixed t)

;; A target caches only the immutable part of decoding a particular
;; executable step. Keep the actual setter-visible execution cell. A
;; method exposed through a plist instead needs the ordinary live walk.
;; The validated mode 9 spine can be checked by identity only while each
;; operand's admission depends on its immutable representation. A null
;; code means a runtime-authenticated scalar worker at this exact count.
(define-runtime-function $remember-method-target
    (($slot i32) ($step (ref $direct-function)) ($count i32) ($method :nullable-object)
     ($rest :nullable-object) ($next :nullable-object) ($cell (ref $cons))
     ($direct (ref $native-function)) ($code (ref null $native-direct-code))
     ($entry (ref null $native-wide-entry)) ($bits i32)) ()
  (:locals ($head (ref null $cons)) ($second (ref null $cons)) ($last (ref null $cons))
           ($owner (ref $executable-method)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $executable-method) (local.get $method))))
    (local.set $owner (ref.cast (ref $executable-method) (local.get $method)))
    (br_if $miss (i32.eqz (ref.eq (local.get $cell) (struct.get $executable-method $execution (local.get $owner)))))
    (if (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 9))
      (then
        ,@(loop for arg in '($rest $next) collect
            `(br_if $miss (i32.eqz (i32.or (ref.test (ref null $cons) (local.get ,arg))
              (ref.test (ref $obj) (local.get ,arg))))))
        (local.set $head (ref.cast (ref $cons) (struct.get $direct-function $slot (local.get $step))))
        (local.set $second (ref.cast (ref $cons) (struct.get $cons $cdr (ref.as_non_null (local.get $head)))))
        (local.set $last (ref.cast (ref $cons) (struct.get $cons $cdr (ref.as_non_null (local.get $second)))))))
    (array.set $objects (global.get $method-targets) (local.get $slot)
      (struct.new $method-target (local.get $step) (local.get $count)
        (local.get $owner) (local.get $cell) (struct.get $cons $car (local.get $cell))
        (local.get $direct) (local.get $code) (local.get $entry) (local.get $bits)
        (local.get $head) (local.get $second) (local.get $last) (local.get $rest) (local.get $next)))))

;; The step fixes its mode, owner and slot. The adapter fixes the native
;; body and that body fixes its width and debug class. All three CDRs and
;; CARs in a primary chain remain mutable, even with no lexical reads.
(define-runtime-function $live-method-target
    (($target (ref $method-target)) ($count i32)) ((ref null $method-target))
  (:locals ($cell (ref $cons)) ($head (ref $cons))
           ($second (ref $cons)) ($last (ref $cons)))
  #@(block $miss
    (br_if $miss (i32.ne (local.get $count) (struct.get $method-target $count (local.get $target))))
    (local.set $cell (struct.get $method-target $cell (local.get $target)))
    (br_if $miss (i32.eqz (ref.eq (local.get $cell)
      (struct.get $executable-method $execution (struct.get $method-target $method (local.get $target))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell))
      (struct.get $method-target $adapter (local.get $target)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $native-function $direct (struct.get $method-target $direct (local.get $target)))
      (struct.get $method-target $code (local.get $target)))))
    (block $single
      (local.set $head (br_on_null $single (struct.get $method-target $head (local.get $target))))
      (local.set $second (ref.as_non_null (struct.get $method-target $second (local.get $target))))
      (local.set $last (ref.as_non_null (struct.get $method-target $last (local.get $target))))
      ,@(loop for position in '($head $second $last) for name in '($method $rest $next)
              for tail in '((local.get $second) (local.get $last) (ref.null eq))
              append
              `((br_if $miss (i32.eqz (ref.eq (struct.get $cons $car (local.get ,position))
                  (struct.get $method-target ,name (local.get $target)))))
                (br_if $miss (i32.eqz (ref.eq (struct.get $cons $cdr (local.get ,position)) ,tail))))))
    (return (local.get $target)))
  #@(ref.null $method-target))

(define-runtime-function $current-method-target
    (($slot i32) ($step (ref $direct-function)) ($count i32)) ((ref null $method-target))
  (:locals ($target (ref $method-target)))
  #@(block $miss
    (local.set $target (ref.cast (ref $method-target) (br_on_null $miss
      (array.get $objects (global.get $method-targets) (local.get $slot)))))
    (br_if $miss (i32.eqz (ref.eq (local.get $step) (struct.get $method-target $step (local.get $target)))))
    (return_call $live-method-target (local.get $target) (local.get $count)))
  #@(ref.null $method-target))

(defun method-target-slot-wat ()
  '(i32.and (i32.shr_u (struct.get $obj $tag (local.get $step)) (i32.const 6)) (i32.const 255)))

(define-runtime-section method-step-operands-wat (miss)
  #@(local.set $data (struct.get $direct-function $slot (local.get $step)))
  #@(if (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 9))
    (then ,(read-method-triple-wat miss))
    (else (local.set $method (local.get $data)))))

;; A binder maps the original packet to a different worker arity. Inspect
;; the actual execution cell directly. Only the positional selector may
;; publish a target, and a plist method always retains its live walk.
(define-runtime-function $method-step-binder
    (($step (ref $direct-function)) ($method :nullable-object)) ((ref null $direct-function))
  (:locals ($owner (ref $executable-method)) ($cell (ref $cons))
           ($adapter (ref $direct-function)) ($binder (ref $direct-function)))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $step)) (i32.const 8)))
      (br_if $miss (struct.get $obj $n (local.get $step)))
      (local.set $owner (br_on_cast_fail $other (ref null eq) (ref $executable-method) (local.get $method)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $owner)) (i32.const 23)))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
        (struct.get $executable-method $execution (local.get $owner))))
      ,@(loop for name in '($adapter $binder) for mode in '(18 26)
              for slot in '((struct.get $cons $car (local.get $cell))
                            (struct.get $direct-function $slot (local.get $adapter))) append
          `((local.set ,name (br_on_cast_fail $other (ref null eq) (ref $direct-function) ,slot))
            (br_if $miss (i32.ne ,(wat-header-kind `(local.get ,name)) (i32.const 8)))
            (br_if $miss (struct.get $obj $n (local.get ,name)))
            (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get ,name)) (i32.const ,mode)))))
      (return (local.get $binder)))
    (ref.null eq)))
  #@(ref.null $direct-function))

;; The private primary and packet entries have already admitted every
;; operand. A plain 8/9 binder owes its entry, without a sequence step.
(define-runtime-section method-optional-step-wat ()
  (method-step-operands-wat '$decode)
  #@(local.set $binder (br_on_null $decode (call $method-step-binder (local.get $step) (local.get $method))))
  (native-bounded-work-debit-wat '(i32.const 1)))

;; Only a nonservicing selection on checked arguments enters here. Check
;; the effective union once, then project its pairs into the live binder's
;; private positional layout. Fixed calls need a packet only for a lexical
;; activation or the ordinary fallback. Keep all original operands until
;; then, including names and any shadowed values.
(define-runtime-function $admitted-keyword-call
    (($function (ref $direct-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($packet (ref null $objects))) (:nullable-object)
  (:locals ($inner (ref null $direct-function)) ($step (ref $direct-function))
           ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($binder (ref $direct-function)) ($slot i32) ($plan (ref $method-binding))
           ($names :nullable-object) ($allow i32) ($allow-key :nullable-object) ($pending i32) ($seen i32)
           ($position i32) ($bound i32) ($pairs i32) ($first :nullable-object) ($second :nullable-object)
           ($left :nullable-object) ($right :nullable-object)
           ($direct (ref null $native-function)) ($entry (ref null $native-wide-entry)) ($context (ref null $method-context))
           ($x :nullable-object) ($y :nullable-object) ($z :nullable-object) ($w :nullable-object))
  #@(block $general
    (call $short-keyword-contract (local.get $function))
    (local.set $allow) (local.set $names) (local.set $position)
    (br_on_null $general) (local.set $step)
    (local.set $pairs (i32.sub (local.get $count) (local.get $position)))
    (if (i32.gt_u (local.get $pairs) (i32.const 4))
      (then
        ;; A longer suffix may still satisfy the ordinary short checker.
        (br_if $general (ref.is_null (local.get $packet)))
        (if (call $native-short-keyword-pairs-p (ref.as_non_null (local.get $packet)) (local.get $position)
              (local.get $count) (local.get $names) (local.get $allow))
          (then (local.set $inner (local.get $step))))
        (br $general)))
    (br_if $general (i32.and (local.get $pairs) (i32.const 1)))
    (local.set $allow-key (call $symbol (i32.const ,(runtime-symbol-id :allow-other-keys))))
    ,@(method-short-pairs-wat :admitted t)
    (br_if $general (i32.eqz (call $native-short-keyword-names-p
      (local.get $names) (local.get $first) (local.get $second)
      (select (i32.const 0) (local.get $pending) (local.get $allow)) (ref.null $objects) (i32.const 0))))
    ;; Only a completed union check permits the fallback to reuse the step.
    (local.set $inner (local.get $step))
    (local.set $method (struct.get $direct-function $slot (local.get $step)))
    (if (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 9))
      (then
        (call $checked-method-triple (local.get $method))
        (local.set $next) (local.set $rest) (local.set $method)
        (call $check-apply-list (local.get $rest))))
    (local.set $binder (br_on_null $general (call $method-step-binder (local.get $step) (local.get $method))))
    ;; Rebuilding a cold layout can service Lisp. Transfer the observation
    ;; only for the checked cache entry of this exact binder.
    (local.set $slot ,(method-program-slot-wat '(local.get $binder)))
    (br_if $general (i32.eqz (ref.eq (local.get $binder)
      (array.get $objects (global.get $method-program-owners) (local.get $slot)))))
    (local.set $plan (ref.cast (ref $method-binding) (array.get $objects (global.get $method-programs) (local.get $slot))))
    (br_if $general (i32.eqz (struct.get $method-binding $keyed (local.get $plan))))
    (br_if $general (i32.ne (local.get $position) (struct.get $method-binding $required (local.get $plan))))
    (local.set $bound (struct.get $method-binding $bound (local.get $plan)))
    (br_if $general (i32.gt_u (local.get $bound) (i32.const 4)))
    ,@(method-fixed-bindings-wat :admitted t)
    (block $miss
      (local.set $direct (br_on_null $miss (call $callback-entry
        (struct.get $direct-function $slot (local.get $binder)) (i32.add (local.get $bound) (i32.const 1)))))
      (if (i32.eq (local.get $bound) (i32.const 4))
        (then (local.set $entry ,(method-wide-entry-wat))))
      ;; Pay for the sequence step, binder and positional worker together.
      ;; On failure the selected effective still owns all three observations.
      ,(native-bounded-work-debit-wat '(i32.const 3))
      (if (call $method-needs-context-p (local.get $direct) (ref.null $native-scalar-function) (local.get $bound))
        (then
          (if (ref.is_null (local.get $packet))
            (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
              (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
          (local.set $context ,(method-activation-wat))))
      (return_call $method-bound-fixed (local.get $context) (local.get $entry)
        (ref.as_non_null (local.get $direct)) (local.get $bound)
        ,@(loop for arg in '($x $y $z $w) collect `(extern.convert_any (local.get ,arg))))))
  #@(if (ref.is_null (local.get $packet))
    (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(return_call $keyword-effective-step (local.get $function) (local.get $packet) (local.get $inner)))

;; Both the public program and a continuation must supply the live method
;; and current attachment.
(defun method-target-wat ()
  (wat-fragment
    #@(block $ready
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $step)) (i32.const 8)))
      (br_if $miss (struct.get $obj $n (local.get $step)))
      (local.set $slot ,(method-target-slot-wat))
      (block $decode
        (local.set $target (br_on_null $decode (call $current-method-target
          (local.get $slot) (local.get $step) (local.get $count))))
        ,@(loop for name in '($direct $code $entry $bits $method $rest $next) collect
            `(local.set ,name (struct.get $method-target ,name (local.get $target))))
        (br $ready))
      (br_if $miss (i32.and
        (i32.gt_u (i32.sub (struct.get $direct-function $mode (local.get $step)) (i32.const 8)) (i32.const 1))
        (i32.ne (struct.get $direct-function $mode (local.get $step)) (i32.const 24))))
      ,(method-step-operands-wat '$miss)
      (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $method))))
      (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $method))) (i32.const 23)))
      ;; This nonservicing selector can decline a malformed descriptor.
      ;; The ordinary invocation validates it and reports the condition.
      (local.set $cell (block $found (result (ref $cons))
        (block $ordinary
          (br_if $ordinary (i32.eqz (ref.test (ref $executable-method) (local.get $method))))
          (br_on_cast $found (ref null eq) (ref $cons)
            (br_on_null $ordinary
              (struct.get $executable-method $execution (ref.cast (ref $executable-method) (local.get $method)))))
          (br $miss))
        (br_on_null $miss (call $standard-method-function-cell
          (struct.get $obj $b (ref.cast (ref $obj) (local.get $method)))))))
      (local.set $adapter (br_on_cast_fail $not-object (ref null eq) (ref $direct-function)
        (struct.get $cons $car (local.get $cell))))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $adapter)) (i32.const 8)))
      (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get $adapter)) (i32.const 18)))
      (local.set $body (struct.get $direct-function $slot (local.get $adapter)))
      (local.set $direct (call $callback-entry (local.get $body) (i32.add (local.get $count) (i32.const 1))))
      (if (ref.is_null (local.get $direct))
        (then
          (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
          (local.set $scalar (br_on_cast_fail $not-object (ref null eq) (ref $native-scalar-function) (local.get $body)))
          (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $scalar)))))
          (br_if $miss (i32.eqz ,(native-scalar-resident-p-wat)))
          (local.set $direct (local.get $scalar))
          (local.set $bits (call $native-scalar-ignores-first-p (ref.as_non_null (local.get $scalar))
            (i32.add (local.get $count) (i32.const 1)))))
        (else
          (if (i32.ge_u (local.get $count) (i32.const 4))
            (then (local.set $entry ,(method-wide-entry-wat))))
          (local.set $bits (call $native-direct-permissions (ref.as_non_null (local.tee $code
            (struct.get $native-function $direct (ref.as_non_null (local.get $direct)))))))))
      (call $remember-method-target (local.get $slot) (local.get $step) (local.get $count)
        (local.get $method) (local.get $rest) (local.get $next) (local.get $cell)
        (ref.as_non_null (local.get $direct)) (local.get $code)
        (local.get $entry) (local.get $bits)))))

;; The generic selector or a lexical continuation supplies the committed
;; method program. Validate operands, descriptor and the live :FUNCTION
;; cell in one callback-free interval. Every body owes one application
;; checkpoint. Packet calls also owe METHOD-SEQUENCE-STEP's checkpoint.
(define-runtime-function $method-select
    (($selected :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($packet (ref null $objects)))
    ((ref null $method-context) (ref null $native-wide-entry) (ref null $native-function))
  (:locals ($step (ref $direct-function))
           ($slot i32) ($target (ref $method-target)) ($bits i32) ($code (ref null $native-direct-code))
           ($data :nullable-object) ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($cell (ref $cons)) ($adapter (ref $direct-function)) ($body :nullable-object)
           ($direct (ref null $native-function)) ($entry (ref null $native-wide-entry))
           ($scalar (ref null $native-scalar-function)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 15)))
    (block $not-object (result (ref null eq))
      (local.set $step (br_on_cast_fail $not-object (ref null eq) (ref $direct-function) (local.get $selected)))
      ,(method-target-wat)
      ;; The fixed caller owns slots and the continuation owns a packet.
      ;; Delay allocating the former's packet until the direct call commits.
      (if (ref.is_null (local.get $packet))
        (then
          ;; GENERIC-FIXED-TRANSFER-WAT receives four checked values,
          ;; including padding. For a header, admission depends only on
          ;; immutable physical type and tag. Recheck all other heap values
          ;; here, since service can change vector trailers and packed hashes.
          ,@(loop for arg in '($a $b $c $d) collect
              `(block $ready
                 (br_if $ready (ref.test (ref null i31) (local.get ,arg)))
                 (br_if $ready (ref.test (ref $obj) (local.get ,arg)))
                 (br_if $miss (i32.eqz (call $lisp-value-p (local.get ,arg))))))
          ,(native-bounded-work-debit-wat '(i32.const 1)))
        (else
          (br_if $miss (i32.eqz (call $native-valid-packet-p (ref.as_non_null (local.get $packet)))))
          ,(native-bounded-work-debit-wat '(i32.const 2))))
      (if (i32.and (local.get $bits) (i32.const 1))
        (then (return (ref.null $method-context) (local.get $entry) (local.get $direct))))
      (if (ref.is_null (local.get $packet))
        (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
      (return ,(method-activation-wat) (local.get $entry) (local.get $direct)))
    (drop))
  #@(ref.null $method-context) #@(ref.null $native-wide-entry) #@(ref.null $native-function))

;; The entry checkpoint has already run. Check the two trailing padding
;; slots as well as the empty replacement list before skipping APPLY.
(define-runtime-function $method-select-next
    (($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
    ((ref null $method-context) (ref null $native-wide-entry) (ref null $native-function))
  (:locals ($context (ref $method-context)) ($packet (ref $objects)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $method-context) (local.get $a))))
    ,@(loop for slot in '($b $c $d) collect
        `(br_if $miss (i32.eqz (ref.is_null (local.get ,slot)))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $a))))
    (local.set $context (ref.cast (ref $method-context) (local.get $a)))
    (br_if $miss (struct.get $obj $n (local.get $context)))
    (local.set $packet (block $found (result (ref $objects))
      (br_on_cast $found (ref null eq) (ref $objects) (struct.get $method-context $args (local.get $context)))
      (br $miss)))
    (br_if $miss (i32.gt_u (array.len (local.get $packet)) (i32.const 15)))
    (return_call $method-select (struct.get $method-context $next (local.get $context))
      (array.len (local.get $packet)) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)
      (local.get $packet)))
  #@(ref.null $method-context) #@(ref.null $native-wide-entry) #@(ref.null $native-function))

;; BR_ON_NULL leaves the optional context, entry and body on the stack.
;; The incoming context's immutable packet reference was checked on success.
(defun method-next-transfer-wat (demand)
  (wat-fragment
    #@(block $miss
      (call $method-select-next (local.get $a) (local.get $b) (local.get $c) (local.get $d))
      (br_on_null $miss)
      (return_call ,(ecase demand (:full '$method-next-worker) (:external '$method-next-fixed)
                           (:capture '$method-next-captured))
        (ref.cast (ref $objects) (struct.get $method-context $args (ref.cast (ref $method-context) (local.get $a))))
        (local.get $name) ,@(when (eq demand :external) '((local.get $flags)))))))

;; Reuse the fixed dispatcher's ready observation and preserve its miss
;; flag. A selected public program must run exactly once, even on a miss
;; in the direct body probe. Completed accessors already supplied a result.
(defun generic-fixed-transfer-wat (captured)
  (let ((args '((local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
    (wat-fragment
      #@(block
        (call $generic-recent-plan-ready (local.get $name) ,@args (i32.const 1) (ref.null $objects) (i32.const 0))
        (br_if $completed)
        (local.set $result (br_on_null $ordinary))
        (block $public
          (call $method-select (local.get $result) ,@args (ref.null $objects))
          (br_on_null $public)
          (return_call ,(if captured '$method-captured '$method-fixed)
            (local.get $count)
            ,@(loop for arg in (cdr args) for index from 0 collect
                `(extern.convert_any (select (result (ref null eq)) ,arg (ref.null eq)
                                      (i32.gt_u (local.get $count) (i32.const ,index)))))
            ,@(unless captured '((local.get $flags)))))
        (br $completed (call $generic-recent-invoke-ready (local.get $name) ,@args (local.get $result)))))))

;; Validate the current private history once, before either index reader.
(define-runtime-section generic-checked-history-wat (miss)
  #@(local.set $history (br_on_null ,miss (call $car (array.get $objects (local.get $recent)
    (i32.const ,(1+ (position :cache *generic-property-cache-keys*)))))))
  #@(br_if ,miss (i32.eqz (ref.eq (local.get $history)
    (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*))))))

;; The named and held primary entries checked the generic header, every
;; actual and generated NIL padding. No entry service intervened. A hit
;; on a private positional target can pay both remaining checks together.
;; When either service is due, the ordinary lookup still owns both.
(define-runtime-function $generic-checked-primary
    (($name (ref $obj)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (externref)
  (:locals ($hit (ref null $generic-hit)) ($target (ref $method-target))
           ($selected :nullable-object) ($status i32) ($result :nullable-object)
           ($step (ref $direct-function)) ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($binder (ref $direct-function)) ($data :nullable-object) ($cell (ref $cons))
           ($direct (ref $native-function)) ($entry (ref null $native-wide-entry)) ($packet (ref $objects))
           ($code (ref null $native-direct-code)) ($bits i32) ($context (ref null $method-context)))
  #@(local.set $hit (call $generic-owned-program (local.get $name) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d) (i32.const 0)))
  #@(local.set $target (block $ready (result (ref $method-target))
    (block $miss
      (local.set $target (br_on_null $miss (call $live-method-target
        (br_on_null $miss (struct.get $generic-hit $target (br_on_null $miss (local.get $hit))))
        (local.get $count))))
      ,(native-bounded-work-debit-wat '(i32.const 2))
      (br $ready (local.get $target)))
    (local.set $result (block $done (result (ref null eq))
      ;; The same selection supplies the public entry even when the
      ;; optional positional worker was absent or has changed.
      (call $generic-resolve-program (local.get $hit) (local.get $name) (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d) (i32.const 2) (ref.null $objects) (i32.const 0))
      (local.set $status) (local.set $selected)
      (block $public
        ;; Completed accessors include NIL. An uncommitted miss must see
        ;; live dispatch, including any new custom discriminator.
        (if (i32.eq (local.get $status) (i32.const 1)) (then (br $done (local.get $selected))))
        (if (ref.is_null (local.get $selected))
          (then (br $done (call $native-fixed-apply-ready (local.get $name) (local.get $a)
            (local.get $b) (local.get $c) (local.get $d) (local.get $count) (i32.const 1)))))
        ;; Only a nonservicing short lookup can transfer its observation.
        (block $decode
          (br_if $decode (i32.ne (local.get $status) (i32.const 2)))
          (local.set $step (ref.cast (ref $direct-function) (local.get $selected)))
          (if (i32.gt_u (struct.get $direct-function $mode (local.get $step)) (i32.const 9))
            (then
              (if (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 21))
                (then (br $done (call $admitted-keyword-call (local.get $step) (local.get $count)
                  (local.get $a) (local.get $b) (local.get $c) (local.get $d) (ref.null $objects)))))
              (br $done (call $generic-class-invoke (local.get $step) (local.get $count)
                (local.get $a) (local.get $b) (local.get $c) (local.get $d) (ref.null $objects)))))
          (block $cold
            (local.set $target (br_on_null $cold (call $current-method-target
              ,(method-target-slot-wat) (local.get $step) (local.get $count))))
            (if (i32.eqz (ref.is_null (local.get $hit)))
              (then (struct.set $generic-hit $target (local.get $hit) (local.get $target))))
            (block $miss
              ,(native-bounded-work-debit-wat '(i32.const 1))
              (br $ready (local.get $target)))
            (br $public))
          ;; An optional method has no positional target. Admission of
          ;; these four locals still holds until the binder entry.
          (block $miss
            ,(method-optional-step-wat)
            (br $done (call $method-bound-call (local.get $binder) (ref.null eq)
              (call $generic-recent-small-packet (local.get $count)
                (local.get $a) (local.get $b) (local.get $c) (local.get $d))
              (local.get $step) (local.get $method) (local.get $rest) (local.get $next))))
          (br $public))
        ;; Keep post-service vector checks on general selections.
        (call $method-select (local.get $selected) (local.get $count) (local.get $a)
          (local.get $b) (local.get $c) (local.get $d) (ref.null $objects))
        (br_on_null $public)
        (return_call $method-fixed (local.get $count)
          (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
          (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (i32.const 1)))
      ;; Preserve the committed public program on every body miss.
      (call $generic-recent-invoke-ready (local.get $name) (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $selected))))
    (call $clear-values)
    (return (extern.convert_any (local.get $result)))))
  #@(local.set $direct (struct.get $method-target $direct (local.get $target)))
  #@(local.set $entry (struct.get $method-target $entry (local.get $target)))
  #@(local.set $code (struct.get $method-target $code (local.get $target)))
  #@(local.set $bits (struct.get $method-target $bits (local.get $target)))
  #@(if (i32.eqz (i32.and (local.get $bits) (i32.const 1)))
    (then
      ,@(loop for name in '($step $method $rest $next) collect
          `(local.set ,name (struct.get $method-target ,name (local.get $target))))
      (local.set $packet (call $generic-recent-small-packet (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
      (local.set $context ,(method-activation-wat))))
  ;; The audited worker observes its closure only in valid SITE markers.
  ;; NIL leaves even a same-owner caller's location untouched.
  #@(block $framed
    (br_if $framed (i32.lt_u (local.get $bits) (i32.const 4)))
    (br_if $framed (i32.eqz (call $native-leaf-ready-p (local.get $direct)
      (ref.as_non_null (local.get $code)) (local.get $bits) (i32.eqz (ref.is_null (local.get $entry))))))
    (if (ref.is_null (local.get $entry))
      (then (return_call_ref $native-direct-entry (ref.null extern)
        (extern.convert_any (local.get $context)) (extern.convert_any (local.get $a))
        (extern.convert_any (local.get $b)) (extern.convert_any (local.get $c))
        (ref.cast (ref $native-direct-entry) (struct.get $native-direct-code $entry (ref.as_non_null (local.get $code)))))))
    (return_call_ref $native-wide-entry (ref.null extern)
      (extern.convert_any (local.get $context)) (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
      (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d))
      ,@(make-list 11 :initial-element '(ref.null extern)) (ref.as_non_null (local.get $entry))))
  ;; The ordinary framed worker checks the narrow attachment inside
  ;; the frame. Pass every positional operand.
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $code))) (ref.is_null (local.get $entry)))
    (then (return_call $native-ordinary-primary (local.get $direct)
      (local.get $context) (local.get $a) (local.get $b) (local.get $c))))
  #@(return_call $method-fixed (local.get $context) (local.get $entry)
    (local.get $direct) (local.get $count)
    (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
    (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (i32.const 1)))

;; INVOKE-METHOD just read the live method function. Its lexical context
;; retains the original packet for any escaped next-method continuation.
(define-runtime-function $apply-method-body
    (($body :nullable-object) ($context (ref $method-context)) ($args (ref $objects))) (:nullable-object)
  (:locals ($worker (ref null $native-scalar-function)) ($count i32)
           ($direct (ref null $native-function)) ($wide (ref null $native-wide-entry)))
  #@(if (i32.and (i32.eqz (global.get $debug-evaluating)) (ref.test (ref $direct-function) (local.get $body)))
    (then (if (i32.and (i32.eqz (struct.get $obj $n (ref.cast (ref $obj) (local.get $body))))
                (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 26)))
      (then (call $native-validate-packet (local.get $args))
        (return_call $method-bound-call (ref.cast (ref $direct-function) (local.get $body))
          (local.get $context) (local.get $args) (ref.null $direct-function) (ref.null eq) (ref.null eq) (ref.null eq))))))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $count (array.len (local.get $args)))
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 15)))
    (local.set $direct (call $callback-entry (local.get $body) (i32.add (local.get $count) (i32.const 1))))
    (block $ready
      (if (ref.is_null (local.get $direct))
        (then
          (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
          (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $body))))
          (local.set $worker (ref.cast (ref $native-scalar-function) (local.get $body)))
          (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $worker)))))
          (br_if $miss (i32.eqz (call $native-scalar-owner-p (ref.as_non_null (local.get $worker)))))
          (br $ready)))
      (br_if $ready (i32.lt_u (local.get $count) (i32.const 4)))
      (local.set $wide ,(method-wide-entry-wat)))
    ;; APPLY validates the activation before its checkpoint. An interrupt or
    ;; exhausted quantum goes through that entry with the captured operands.
    (call $native-validate-packet (local.get $args))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (if (i32.eqz (ref.is_null (local.get $wide)))
      (then (return_call $method-wide-worker (local.get $context) (local.get $wide)
        (ref.as_non_null (local.get $direct)) (local.get $args))))
    (if (i32.eqz (ref.is_null (local.get $direct)))
      (then (return_call $native-direct-full (ref.as_non_null (local.get $direct)) (local.get $context)
          ,@(loop for index below 3 collect
              `(call $native-packed-argument (local.get $args) (i32.const ,index))))))
    (return_call $native-scalar-full (ref.as_non_null (local.get $worker))
        (i32.add (local.get $count) (i32.const 1)) (local.get $context)
        ,@(loop for index below 4 collect
            `(call $native-packed-argument (local.get $args) (i32.const ,index)))))
  #@(return_call $apply (local.get $body)
    (call $native-prepend-argument (local.get $context) (local.get $args))))

(define-runtime-function $invoke-method
    (($gf :nullable-object) ($method :nullable-object) ($rest :nullable-object)
     ($args :nullable-object) ($continuation :nullable-object) ($forbidden i32)) (:nullable-object)
  (:locals ($saved :nullable-object) ($context (ref $method-context)) ($result :nullable-object)
           ($root :nullable-object) ($function :nullable-object) ($thrown i32))
  (wat-fail-when #@(i32.ne (call $tag (local.get $method)) (i32.const 23)) :malformed-form)
  ;; A staged call can supply a method context, an owned packet, or a public
  ;; argument list. The native method body receives an owned packet.
  #@(local.set $args (call $argument-context-arguments (local.get $args)))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $args)))
    (then (local.set $args (call $argument-context-arguments (call $argument-context (local.get $args))))))
  #@(local.set $context (struct.new $method-context
    (call $allocate-object-tag (i32.const 53)) (local.get $forbidden) (f64.const 0) (ref.null $digits)
    (local.get $gf) (local.get $method) (local.get $rest) (local.get $args) (local.get $continuation)))
  #@(local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
  #@(local.set $function (call $car (block $found (result (ref null eq))
    (br_on_non_null $found (call $method-active-cell (ref.cast (ref $obj) (local.get $method))))
    (call $checked-property-cell (local.get $root) ,(clos-library-reference :function)))))
  ;; Method bodies receive their lexical next-method context as an
  ;; explicit operand. No dynamic binding or restoration is needed here.
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then (if (i32.eq (struct.get $direct-function $mode
        (ref.cast (ref $direct-function) (local.get $function))) (i32.const 18))
      (then (return_call $apply-method-body
        (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
        (local.get $context) (ref.cast (ref $objects) (local.get $args)))))))
  #@(local.set $saved (global.get $dynamic-variables))
  #@(global.set $dynamic-variables (call $bind (local.get $saved)
    ,(clos-library-reference '%next-context) (local.get $context)))
  #@(block $returned
    (block $thrown
      (try_table (catch $transfer $thrown)
        ;; These private adapters only unpack the original arguments. Retain
        ;; the same next-method binding and cleanup while avoiding their fresh
        ;; (arguments next-methods) packet and an extra APPLY frame.
        (if (if (result i32) (ref.test (ref $direct-function) (local.get $function))
              (then (i32.or
                (i32.eq (struct.get $direct-function $mode
                  (ref.cast (ref $direct-function) (local.get $function))) (i32.const 10))
                (i32.eq (struct.get $direct-function $mode
                  (ref.cast (ref $direct-function) (local.get $function))) (i32.const 17))))
              (else (i32.const 0)))
          (then (local.set $result (call $apply
            (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
            (local.get $args))))
          (else (local.set $result (call $apply (local.get $function)
            (call $native-two-arguments (local.get $function) (call $native-arguments-list (local.get $args)) (local.get $rest))))))
        (br $returned)))
    (local.set $thrown (i32.const 1)))
  #@(global.set $dynamic-variables (local.get $saved))
  #@(if (local.get $thrown) (then (throw $transfer)))
  #@(local.get $result))

;; %NTH is private to the object system. Ordinary lists remain supported for
;; callers that construct effective-method contexts themselves.
(define-runtime-function $method-context-element (($index :nullable-object) ($context :nullable-object)) (:nullable-object)
  (:locals ($n i32) ($packed (ref null $method-context)))
  #@(if (ref.test (ref $method-context) (local.get $context))
    (then
      (local.set $n (call $natural-count (local.get $index)))
      (local.set $packed (ref.cast (ref $method-context) (local.get $context)))
      (if (i32.eqz (local.get $n)) (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $context))))))
      (if (i32.eq (local.get $n) (i32.const 1)) (then (return (struct.get $obj $b (ref.cast (ref $obj) (local.get $context))))))
      (if (i32.eq (local.get $n) (i32.const 2)) (then (return (struct.get $obj $c (ref.cast (ref $obj) (local.get $context))))))
      (if (i32.eq (local.get $n) (i32.const 3)) (then (return (call $native-arguments-list (struct.get $method-context $args (local.get $packed))))))
      (if (i32.eq (local.get $n) (i32.const 4)) (then (return (struct.get $method-context $next (local.get $packed)))))
      (if (i32.eq (local.get $n) (i32.const 5))
        (then (return (if (result (ref null eq)) (call $value-n (local.get $context))
          (then (call $symbol (i32.const 1))) (else (ref.null eq))))))
      (return (ref.null eq))))
  #@(call $car (call $nthcdr-native (local.get $index) (local.get $context))))

;; A cache probe cannot create classes or call user code. An uninitialized
;; condition class supplies no proof and must use ordinary dispatch.
(define-runtime-function $dispatch-class-known (($object :nullable-object)) (:nullable-object)
  (:locals ($tag i32) ($id i32) ($kind i32))
  #@(local.set $tag (call $tag (local.get $object)))
  #@(if (i32.eq (local.get $tag) (i32.const 23))
    (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))))
  ;; The table selects a name. Resolve it against live class bindings below.
  #@(local.set $id (i32.const ,(runtime-symbol-id t)))
  (wat-integer-dispatch '(local.get $tag)
    (list*
      (cons '(1) (wat-fragment
        #@(local.set $id (select (i32.const ,(runtime-symbol-id 'fixnum))
          (i32.const ,(runtime-symbol-id 'bignum)) (call $scalar-integer-p (local.get $object))))))
      (cons '(8) (runtime-wat-sequence
        ;; A funcallable wrapper's mutable storage needs its own instance check.
        #@(if (i32.eq (call $value-n (local.get $object)) (i32.const 2147483645))
          (then (return (struct.get $obj $a (ref.cast (ref $obj)
            (call $instance-slot-storage (local.get $object)))))))
        #@(local.set $id (i32.const ,(runtime-symbol-id 'function)))))
      (cons '(17) (wat-fragment
        #@(return (call $named-class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object)))))))
      (cons '(22) (wat-fragment
        #@(local.set $id (select (i32.const ,(runtime-symbol-id 'stream))
          (i32.const ,(runtime-symbol-id 'string-stream)) (call $console-stream-p (local.get $object))))))
      (cons '(28) (wat-fragment
        #@(local.set $id (select (i32.const ,(runtime-symbol-id 'logical-pathname))
          (i32.const ,(runtime-symbol-id 'pathname)) (call $value-n (local.get $object))))))
      (cons '(35) (runtime-wat-sequence
        #@(local.set $id (i32.const ,(runtime-symbol-id 'array)))
        #@(if (i32.eq (call $array-rank-value (local.get $object)) (i32.const 1))
          (then
            (local.set $kind (call $array-kind (local.get $object)))
            (local.set $id (if (result i32) (i32.or (i32.eq (local.get $kind) (i32.const 1))
                                                    (i32.eq (local.get $kind) (i32.const 3)))
              (then (i32.const ,(runtime-symbol-id 'string)))
              (else (select (i32.const ,(runtime-symbol-id 'bit-vector))
                (i32.const ,(runtime-symbol-id 'vector)) (i32.eq (local.get $kind) (i32.const 2))))))))))
      (cons '(47) (wat-fragment
        #@(return (call $named-class ,(clos-library-reference 'miricl-js:value)))))
      (loop for (tag name) in '((0 null) (2 ratio) (3 single-float) (4 double-float) (5 complex)
                                (6 symbol) (7 cons) (10 string) (12 package) (16 character)
                                (19 restart) (29 hash-table) (34 vector) (36 bit-vector)
                                (37 readtable) (39 string-stream) (40 two-way-stream)
                                (41 synonym-stream) (42 random-state) (43 broadcast-stream)
                                (44 file-stream) (45 concatenated-stream) (46 echo-stream))
        collect (cons (list tag) (wat-fragment #@(local.set $id (i32.const ,(runtime-symbol-id name))))))))
  ;; Only bootstrap symbol IDs reach here. Read the current class binding
  ;; without converting a known ID to its symbol and back.
  #@(return_call $symbol-index-get (global.get $class-bindings) (local.get $id)))

;; CLASS-OF and ordinary dispatch retain lazy condition class creation.
(define-runtime-function $dispatch-class (($object :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object))
  #@(local.set $class (call $dispatch-class-known (local.get $object)))
  #@(if (i32.and (ref.is_null (local.get $class)) (i32.eq (call $tag (local.get $object)) (i32.const 17)))
    (then (return (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'find-class)))
      (call $cons (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))) (ref.null eq))))))
  #@(local.get $class))

;; The callback exposes checked representation reads and the existing dynamic
;; protocol fallback. Cache selection and list algorithms live in CL workers.
(define-runtime-function $generic-dispatch-metadata-function () (:nullable-object)
  #@(if (ref.is_null (global.get $generic-dispatch-metadata-function))
    (then (global.set $generic-dispatch-metadata-function
      (call $node (i32.const 8)
        (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%generic-dispatch-metadata)))
        (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(global.get $generic-dispatch-metadata-function))

(define-runtime-function $generic-dispatch-metadata-call (($args :nullable-object)) (:nullable-object)
  (wat-arity 3 3 #@(call $checked-apply-count (local.get $args)))
  #@(return_call $generic-dispatch-metadata-value (call $car (local.get $args))
    (call $car (call $cdr (local.get $args))) (call $car (call $cdr (call $cdr (local.get $args))))))

(define-runtime-function $generic-dispatch-invalid
    (($object :nullable-object) ($reason :nullable-object)) ()
  #@(drop ,(clos-default-call 'error
    (list (clos-library-reference 'simple-type-error) (clos-library-reference :datum) #@(local.get $object)
          (clos-library-reference :expected-type) #@(ref.null eq)
          (clos-library-reference :format-control) #@(local.get $reason)
          (clos-library-reference :format-arguments) #@(ref.null eq)))))

;; A loaded store supplies no metadata proof. Validate the owner and
;; bounded symbol-keyed plist before publishing derived metadata.
(define-runtime-function $generic-property-topology-p (($root :nullable-object)) (i32)
  (:locals ($scan :nullable-object) ($key :nullable-object) ($cell (ref $cons))
           ($remaining i32))
  #@(local.set $scan (local.get $root))
  #@(local.set $remaining (i32.const 32))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $scan)))
    (if (i32.or (i32.eqz (local.get $remaining))
          (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (then (return (i32.const 0))))
    (local.set $cell (ref.cast (ref $cons) (local.get $scan)))
    (local.set $key (struct.get $cons $car (local.get $cell)))
    (if (i32.eqz (ref.test (ref $obj) (local.get $key))) (then (return (i32.const 0))))
    (if (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $key)))
          (i32.const 63)) (i32.const 6))
      (then (return (i32.const 0))))
    (local.set $scan (struct.get $cons $cdr (local.get $cell)))
    (if (i32.eqz (ref.test (ref $cons) (local.get $scan))) (then (return (i32.const 0))))
    (local.set $scan (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $scan))))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (br $next)))
  #@(i32.const 1))

(define-runtime-function $generic-metadata-properties
    (($gf :nullable-object) ($info :nullable-object)) (:nullable-object)
  (:locals ($properties :nullable-object) ($owned :nullable-object)
           ($cache (ref null $objects)) ($scan :nullable-object) ($pair (ref $cons)) ($index i32)
           ($key :nullable-object) ($link (ref $cons)) ($cell (ref $cons)) ($tail (ref null $cons)))
  (wat-fail-when #@(i32.or (ref.is_null (local.get $info))
    (i32.eqz (ref.eq (local.get $info) (call $funcallable-state (local.get $gf))))) :malformed-form)
  #@(local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
  #@(local.set $owned (struct.get $obj $c (ref.cast (ref $obj) (local.get $info))))
  #@(if (i32.eqz (ref.is_null (call $generic-checked-metadata-cache (local.get $info))))
    (then (return (local.get $properties))))
  #@(if (i32.eqz (call $generic-property-topology-p (local.get $properties)))
    (then (call $generic-dispatch-invalid (local.get $gf)
      ,(wat-text-literal "Generic metadata requires a bounded list of symbol key/value pairs."))))
  #@(if (i32.and (ref.eq (call $funcallable-state (local.get $gf)) (local.get $info))
        (i32.and (ref.eq (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))) (local.get $properties))
          (ref.eq (struct.get $obj $c (ref.cast (ref $obj) (local.get $info))) (local.get $owned))))
    (then
      ;; Rebuild from the complete validated spine. The first matching cell
      ;; owns its index and a null entry establishes absence. An exposed
      ;; store keeps its ordinary property reads.
      (if (i32.eqz (ref.is_null (local.get $owned)))
        (then
          (if (i32.eqz (ref.test (ref $objects) (local.get $owned))) (then (return (local.get $properties))))
          (local.set $cache (ref.cast (ref $objects) (local.get $owned)))
          (if (i32.ne (array.len (local.get $cache)) (i32.const ,*generic-property-cache-size*))
            (then (return (local.get $properties))))
          (if (i32.eqz (ref.eq (array.get $objects (local.get $cache) (i32.const 0)) (call $symbol (i32.const 1))))
            (then (return (local.get $properties))))))
      (local.set $cache (array.new_default $objects (i32.const ,*generic-property-cache-size*)))
      (array.set $objects (local.get $cache) (i32.const 0) (call $symbol (i32.const 1)))
      ;; Image loading can reconstruct shared conses. Detach just the spine
      ;; before claiming its locations; the metadata values stay live.
      (local.set $scan (local.get $properties))
      (local.set $properties (ref.null eq))
      (block $done (loop $index-pair
        (br_if $done (ref.is_null (local.get $scan)))
        (local.set $key (call $car (local.get $scan)))
        (local.set $index (call $generic-property-index (local.get $key)))
        (local.set $pair (ref.cast (ref $cons) (call $cdr (local.get $scan))))
        (local.set $cell (struct.new $cons (i32.const 0) (struct.get $cons $car (local.get $pair)) (ref.null eq)))
        (local.set $link (struct.new $cons (i32.const 0) (local.get $key) (local.get $cell)))
        (if (ref.is_null (local.get $tail))
          (then (local.set $properties (local.get $link)))
          (else (struct.set $cons $cdr (local.get $tail) (local.get $link))))
        (local.set $tail (local.get $cell))
        (if (local.get $index)
          (then (if (ref.is_null (array.get $objects (local.get $cache) (local.get $index)))
            (then (array.set $objects (local.get $cache) (local.get $index) (local.get $cell))))))
        (local.set $scan (struct.get $cons $cdr (local.get $pair)))
        (br $index-pair)))
      (if (ref.is_null (global.get $generic-metadata-proof))
        (then (global.set $generic-metadata-proof (call $cons (ref.null eq) (ref.null eq)))))
      (array.set $objects (local.get $cache) (i32.const ,*generic-validation-index*) (global.get $generic-metadata-proof))
      (struct.set $obj $b (ref.cast (ref $generic-state) (local.get $info)) (local.get $properties))
      (struct.set $obj $c (ref.cast (ref $generic-state) (local.get $info)) (local.get $cache))))
  #@(local.get $properties))

(define-runtime-function $generic-dispatch-metadata-value
    (($selector-value :nullable-object) ($object :nullable-object) ($extra :nullable-object)) (:nullable-object)
  (:locals ($selector i32) ($mode i32) ($data (ref $vector)) ($info :nullable-object)
           ($properties :nullable-object) ($length :nullable-object) ($cell :nullable-object) ($value :nullable-object))
  #@(local.set $selector (call $natural-count (local.get $selector-value)))
  #@(if (i32.eqz (local.get $selector))
    (then
      ;; The proper-list check already computes the count. Retain it instead
      ;; of walking and boxing the same spine a second time.
      (local.set $length (call $list-length-native (local.get $object)))
      (if (ref.is_null (local.get $length))
        (then (call $type-fail (local.get $object)
          (call $symbol-value ,(clos-library-reference '%proper-list-type))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return (local.get $length))))
  #@(if (i32.eq (local.get $selector) (i32.const 3))
    (then (return (call $generic-protocol-pristine))))
  #@(if (i32.eq (local.get $selector) (i32.const 5))
    (then (return (global.get $generic-dispatch-version))))
  ;; The remaining low selectors read instance or generic metadata.
  #@(if (i32.le_u (local.get $selector) (i32.const 6))
    (then
      (local.set $info (local.get $object))
      (if (i32.ne (local.get $selector) (i32.const 1))
        (then
          (if (i32.ne (call $tag (local.get $object)) (i32.const 8))
            (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Expected a generic function."))))
          (if (i32.ne (call $value-n (local.get $object)) (i32.const 2147483645))
            (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Expected a generic function."))))
          (local.set $info (call $funcallable-state (local.get $object)))))
      (if (i32.eqz (ref.test (ref $obj) (local.get $info)))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic metadata requires instance storage."))))
      (if (i32.ne (call $tag (local.get $info)) (i32.const 23))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic metadata requires instance storage."))))
      (if (i32.eq (local.get $selector) (i32.const 1))
        (then
          (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
          ;; A bounded hit establishes properness and parity in the same pass.
          ;; On a miss retain the full walk for long lists and precise errors.
          (local.set $cell (call $generic-specializer-cell (local.get $properties)))
          (if (ref.is_null (local.get $cell))
            (then
              (local.set $length (call $list-length-native (local.get $properties)))
              (if (ref.is_null (local.get $length))
                (then (call $type-fail (local.get $properties)
                  (call $symbol-value ,(clos-library-reference '%proper-list-type))
                  (i32.const ,(runtime-error-code :expected-designator)))))
              (if (i32.and (i32.wrap_i64 (call $scalar-integer-value (local.get $length))) (i32.const 1))
                (then (call $generic-dispatch-invalid (local.get $object)
                  ,(wat-text-literal "Generic metadata property list must contain key/value pairs."))))
              (local.set $cell (call $property-cell (local.get $properties) ,(clos-library-reference :object)))))
          (local.set $value (call $car (local.get $cell)))
          ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
          (return (local.get $value))))
      (drop (call $generic-metadata-properties (local.get $object) (local.get $info)))
      (if (i32.eq (local.get $selector) (i32.const 2))
        (then (return ,(wat-generic-property '$object :eql-dispatch-profile))))
      (if (i32.eq (local.get $selector) (i32.const 4))
        (then (return ,(wat-generic-property '$object :cache-protocol))))
      (return (call $apply ,(clos-library-reference '%dispatch-cache-permitted-p)
        (call $cons (local.get $object) (ref.null eq))))))
  #@(if (i32.eq (local.get $selector) (i32.const 10))
    (then
      (if (i32.ne (call $tag (local.get $object)) (i32.const 7))
        (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'cons)))))
      (return (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 7))
    (then
      (if (i32.ne (call $tag (local.get $object)) (i32.const 34))
        (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'simple-vector)))))
      (local.set $data (call $vector-data (local.get $object)))
      (if (i32.ne (call $vector-length (local.get $data)) (i32.const 7))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic dispatch state must have seven elements."))))
      (local.set $mode (call $natural-count (array.get $vector (local.get $data) (i32.const 6))))
      (if (i32.gt_u (local.get $mode) (i32.const 8191))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic dispatch mode has unsupported bits."))))
      (if (i32.gt_u (i32.and (local.get $mode) (i32.const 7)) (i32.const 4))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic dispatch mode exceeds the direct-call arity."))))
      (if (i32.ne
        (i32.and (i32.shr_u (local.get $mode) (i32.const 8)) (i32.const 15))
        (i32.and (i32.shr_u (local.get $mode) (i32.const 8))
          (i32.and (i32.shr_u (local.get $mode) (i32.const 4)) (i32.const 15))))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "EQL dispatch tests require a matching class test."))))
      (return (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 9))
    (then
      (local.set $mode (call $natural-count (local.get $object)))
      (if (i32.gt_u (local.get $mode) (i32.const 4))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic direct-call arity must be between zero and four."))))
      (return (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 15))
    (then (return (call $bool (call $generic-default-discriminator-p (local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 16))
    (then (return_call $change-funcallable-storage (local.get $object) (local.get $extra))))
  #@(if (i32.eq (local.get $selector) (i32.const 17))
    (then (return_call $snapshot-instance (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 18))
    (then
      (local.set $info (call $funcallable-state (local.get $object)))
      ,(wat-fail-when #@(ref.is_null (local.get $info)) :malformed-form)
      (call $clear-funcallable-history (ref.cast (ref $generic-state) (local.get $info)))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $selector) (i32.const 20))
    (then (return_call $generic-prepend-history (local.get $object) (local.get $extra))))
  #@(if (i32.eq (local.get $selector) (i32.const 19))
    (then (return (call $bool (call $live-dispatch-protocol-p (local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 11))
    (then (return_call $generic-native-methods (local.get $object) (local.get $extra) (i32.const 0))))
  #@(if (i32.eq (local.get $selector) (i32.const 12))
    (then (return (call $bool (call $generic-selection-key-ready-p (local.get $object) (local.get $extra))))))
  #@(if (i32.eq (local.get $selector) (i32.const 13))
    (then (return (call $bool (call $generic-selection-current-p (local.get $object) (local.get $extra))))))
  #@(if (i32.eq (local.get $selector) (i32.const 14))
    (then
      ;; Renewal is nonpolling and carries no caller-supplied authority.
      (global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
      (if (i32.eqz (ref.is_null (local.get $object)))
        (then (global.set $slot-access-token (global.get $generic-dispatch-version))))
      (return (ref.null eq))))
  #@(call $generic-dispatch-invalid (local.get $selector-value) ,(wat-text-literal "Unknown generic dispatch metadata operation."))
  #@(unreachable))

(defun $dispatch-eql-key-cl ()
  (runtime-function-definition '$dispatch-eql-key-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$dispatch-eql-key-cl 'miricl-runtime:dispatch-eql-key-value
      :fixed-callbacks '((2 %%generic-dispatch-metadata))))))
(defun $generic-cache-permitted-cl ()
  (runtime-function-definition '$generic-cache-permitted-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$generic-cache-permitted-cl 'miricl-runtime:generic-cache-permitted-value
      :result :truth :fixed-callbacks '((1 %%generic-dispatch-metadata))))))
(defun $generic-key-match-cl ()
  (runtime-function-definition '$generic-key-match-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$generic-key-match-cl 'miricl-runtime:generic-key-match-value
      :result :truth :fixed-callbacks '((2 %%generic-dispatch-metadata))))))

(define-runtime-function $dispatch-eql-key
    (($object :nullable-object) ($specializers :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object) ($saved :nullable-object) ($saved-count i32))
  #@(local.set $saved (call $extra-value-list))
  #@(local.set $saved-count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (local.set $result (call $dispatch-eql-key-cl (local.get $object) (local.get $specializers)
    (call $generic-dispatch-metadata-function)))
    (global.set $extra-values (local.get $saved))
    (global.set $value-count (local.get $saved-count))
    (return (local.get $result))))
  #@(global.set $extra-values (local.get $saved))
  #@(global.set $value-count (local.get $saved-count))
  #@(throw $transfer))

(define-runtime-function $generic-key-match
    (($key :nullable-object) ($gf :nullable-object) ($a :nullable-object)
     ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object) ($mode i32)) (i32)
  (:locals ($result i32) ($saved :nullable-object) ($saved-count i32))
  #@(local.set $saved (call $extra-value-list))
  #@(local.set $saved-count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (local.set $result (call $generic-key-match-cl (local.get $key)
    (array.new_fixed $vector 8 (local.get $gf) (call $argument-context (local.get $a))
      (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd) (call $int (local.get $mode)) (ref.null eq))
    (call $generic-dispatch-metadata-function)))
    (global.set $extra-values (local.get $saved))
    (global.set $value-count (local.get $saved-count))
    (return (local.get $result))))
  #@(global.set $extra-values (local.get $saved))
  #@(global.set $value-count (local.get $saved-count))
  #@(throw $transfer))

;; Callers have the owner's checked metadata index. Read the live
;; property value and compare against the observed dispatch epoch. Only
;; the protocol's own T and NIL decisions take the shortcut.
(define-runtime-section generic-current-permission-wat (miss version)
  #@(local.set $object (array.get $objects (local.get $recent)
    (i32.const ,(1+ (position :cache-protocol *generic-property-cache-keys*)))))
  #@(br_if ,miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
  #@(local.set $object (struct.get $cons $car (ref.cast (ref $cons) (local.get $object))))
  #@(br_if ,miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
  #@(local.set $cell (ref.cast (ref $cons) (local.get $object)))
  #@(br_if ,miss (i32.eqz (ref.eq ,version (struct.get $cons $car (local.get $cell)))))
  #@(local.set $object (struct.get $cons $cdr (local.get $cell)))
  #@(br_if ,miss (i32.eqz (i32.or (ref.is_null (local.get $object))
    (ref.eq (local.get $object) (call $symbol (i32.const 1)))))))

(define-runtime-function $generic-cache-permitted-p (($gf :nullable-object)) (i32)
  (:locals ($result i32) ($saved :nullable-object) ($saved-count i32)
           ($recent (ref $objects)) ($object :nullable-object) ($cell (ref $cons)))
  ;; Preserve validation of secondary arrays even on a pure hit.
  #@(local.set $saved (call $extra-value-list))
  #@(if (i32.eqz (global.get $generic-protocol-dirty)) (then (return (i32.const 1))))
  #@(local.set $saved-count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (block $miss
      (local.set $recent (br_on_null $miss
        (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf)))))
      ,(generic-current-permission-wat '$miss '(global.get $generic-dispatch-version))
      (return (i32.eqz (ref.is_null (local.get $object)))))
    (local.set $result (call $generic-cache-permitted-cl (local.get $gf) (call $generic-dispatch-metadata-function)))
    (global.set $extra-values (local.get $saved))
    (global.set $value-count (local.get $saved-count))
    (return (local.get $result))))
  #@(global.set $extra-values (local.get $saved))
  #@(global.set $value-count (local.get $saved-count))
  #@(throw $transfer))

;; Read the live lambda-list within the fixed callers' small count bound.
;; On a shape failure, use the checked predicates before declining eligibility.
(define-runtime-function $generic-fixed-arity-p (($params :nullable-object) ($count i32)) (i32)
  (:locals ($cell (ref $cons)) ($name :nullable-object) ($symbol (ref $obj)))
  #@(if (i32.gt_u (local.get $count) (i32.const 4)) (then (return (i32.const 0))))
  #@(block $miss
    (block $not-cons (result (ref null eq))
      (loop $next
        (if (i32.eqz (local.get $count))
          (then (return (ref.is_null (local.get $params)))))
        (local.set $cell (br_on_cast_fail $not-cons (ref null eq) (ref $cons) (local.get $params)))
        (local.set $name (struct.get $cons $car (local.get $cell)))
        (if (i32.eqz (ref.is_null (local.get $name)))
          (then
            (block $symbol-ready
              (block $not-symbol (result (ref null eq))
                (local.set $symbol (br_on_cast_fail $not-symbol (ref null eq) (ref $obj) (local.get $name)))
                (br_if $symbol-ready (i32.eq
                  (i32.and (struct.get $obj $tag (local.get $symbol)) (i32.const 63))
                  (i32.const ,(runtime-object-tag :symbol))))
                (local.get $name))
              (drop (call $symbolp))
              (br $miss))
            ;; Match marker identity using the current dense bootstrap
            ;; table, including images whose symbols have been restored.
            ,@(loop for marker in '(&optional &rest &body &key &allow-other-keys &aux &whole &environment)
                    for id = (runtime-symbol-id marker)
                    do (assert (< id (length *runtime-symbols*)))
                    collect
                    `(br_if $miss (ref.eq (local.get $name)
                       (ref.as_non_null (array.get $objects (global.get $symbols) (i32.const ,id))))))))
        (local.set $params (struct.get $cons $cdr (local.get $cell)))
        (local.set $count (i32.sub (local.get $count) (i32.const 1)))
        (br $next))
      (unreachable))
    (drop (call $checked-consp)))
  #@(i32.const 0))

(define-runtime-function $generic-variable-arity-ready-p
    (($params :nullable-object) ($required i32) ($count i32)) (i32)
  (:locals ($cell (ref $cons)) ($name :nullable-object) ($budget i32)
           ($minimum i32) ($maximum i32) ($optional i32) ($tail i32))
  #@(if (i32.lt_u (local.get $count) (local.get $required)) (then (return (i32.const 0))))
  #@(local.set $budget (i32.const 16))
  #@(block $miss
    (block $done (loop $next
      (br_if $done (ref.is_null (local.get $params)))
      (br_if $miss (i32.eqz (local.get $budget)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $params))))
      (local.set $cell (ref.cast (ref $cons) (local.get $params)))
      (local.set $name (struct.get $cons $car (local.get $cell)))
      (br_if $miss (i32.eqz (call $lisp-value-p (local.get $name))))
      (block $counted
        (br_if $counted (local.get $tail))
        (if (ref.eq (local.get $name) (call $symbol (i32.const ,(runtime-symbol-id '&optional))))
          (then (local.set $optional (i32.const 1)) (br $counted)))
        (if (i32.or
              (ref.eq (local.get $name) (call $symbol (i32.const ,(runtime-symbol-id '&rest))))
              (ref.eq (local.get $name) (call $symbol (i32.const ,(runtime-symbol-id '&key)))))
          (then (local.set $tail (i32.const 2)) (br $counted)))
        (if (ref.eq (local.get $name) (call $symbol (i32.const ,(runtime-symbol-id '&aux))))
          (then (local.set $tail (i32.const 1)) (br $counted)))
        (local.set $maximum (i32.add (local.get $maximum) (i32.const 1)))
        (local.set $minimum (i32.add (local.get $minimum) (i32.eqz (local.get $optional)))))
      (local.set $params (struct.get $cons $cdr (local.get $cell)))
      (local.set $budget (i32.sub (local.get $budget) (i32.const 1)))
      (br $next)))
    (br_if $miss (i32.ne (local.get $required) (local.get $minimum)))
    ;; A checked row can enter its public effective at fixed arity even when
    ;; there is no corresponding private scalar worker.
    (if (i32.eqz (i32.or (local.get $optional) (local.get $tail)))
      (then (return (i32.shl (i32.eq (local.get $count) (local.get $required)) (i32.const 1)))))
    (return (i32.or (i32.eq (local.get $tail) (i32.const 2))
                    (i32.le_u (local.get $count) (local.get $maximum)))))
  #@(i32.const 0))

;; Fixed-argument callers can enter a recent executable plan without first
;; allocating an argument container or invoking the universal dispatcher.
(define-runtime-function $generic-recent-call
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (:nullable-object i32)
  #@(if (global.get $debug-evaluating) (then (return (ref.null eq) (i32.const 0))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(return_call $generic-recent-call-ready (local.get $gf) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d) (i32.const 0)))

;; Both matchers keep the positive EQL evidence on the live property cell.
;; A negative profile or a different identity declines this fixed entry.
(define-runtime-section generic-recent-positive-eql-wat (miss object)
  #@(br_if ,miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
  #@(local.set $class (call $car (local.get $key)))
  #@(br_if ,miss (i32.eqz (ref.test (ref $obj) (local.get $class))))
  #@(br_if ,miss (i32.ne (call $tag (local.get $class)) (i32.const 23)))
  #@(local.set $proof (call $generic-specializer-cell
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))))
  #@(br_if ,miss (ref.is_null (local.get $proof)))
  #@(br_if ,miss (i32.eqz (ref.eq ,object (call $car (local.get $proof)))))
  #@(local.set $key (call $cdr (local.get $key))))

;; Fixed operands and owned packets use the same bounded key proof. The
;; packet can also carry optional, rest and keyword arguments beyond the
;; required dispatch prefix.
(define-runtime-function $generic-recent-key-ready-p
    (($key :nullable-object) ($mode i32) ($packet (ref null $objects))
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (i32)
  (:locals ($position i32) ($object :nullable-object) ($class :nullable-object)
           ($proof :nullable-object))
  #@(block $miss
    (local.set $position (i32.and (local.get $mode) (i32.const 7)))
    (br_if $miss (i32.gt_u (local.get $position) (i32.const 4)))
    (br_if $miss (i32.gt_u (local.get $position)
      (if (result i32) (ref.is_null (local.get $packet))
        (then (i32.const 4))
        (else (array.len (ref.as_non_null (local.get $packet)))))))
    (block $matched (loop $keys
      (br_if $matched (i32.eqz (local.get $position)))
      (local.set $position (i32.sub (local.get $position) (i32.const 1)))
      (if (i32.and (local.get $mode) (i32.shl (i32.const 16) (local.get $position)))
        (then
          (local.set $object
            (if (result (ref null eq)) (ref.is_null (local.get $packet))
              (then (select (result (ref null eq))
                (select (result (ref null eq)) (local.get $a) (local.get $b) (i32.eqz (local.get $position)))
                (select (result (ref null eq)) (local.get $c) (local.get $d) (i32.eq (local.get $position) (i32.const 2)))
                (i32.lt_u (local.get $position) (i32.const 2))))
              (else (array.get $objects (ref.as_non_null (local.get $packet)) (local.get $position)))))
          (if (i32.and (local.get $mode) (i32.shl (i32.const 256) (local.get $position)))
            (then
              ,(generic-recent-positive-eql-wat '$miss '(local.get $object))))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
          (local.set $class (call $dispatch-class-known (local.get $object)))
          (br_if $miss (ref.is_null (local.get $class)))
          (br_if $miss (i32.eqz (ref.eq (call $car (local.get $key)) (local.get $class))))
          (local.set $key (call $cdr (local.get $key)))))
      (br $keys)))
    (br_if $miss (i32.eqz (ref.is_null (local.get $key))))
    (return (i32.const 1)))
  #@(i32.const 0))

;; The semantic history names a publicly callable unary effective function.
;; It grants no permission to call a raw method worker. For a standard
;; primary chain independently rank the owner's current methods, verify
;; the candidate describes that chain, and construct private continuations
;; from the ranked methods. No submitted descriptor spine enters the plan.
(define-runtime-function $generic-verified-primary
    (($gf :nullable-object) ($candidate (ref $direct-function)) ($packet (ref $objects)) ($layout i32))
    ((ref null $direct-function))
  (:locals ($info :nullable-object) ($root :nullable-object) ($methods :nullable-object)
           ($scan :nullable-object) ($actual :nullable-object) ($reversed :nullable-object)
           ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($cursor :nullable-object) ($tail :nullable-object) ($descriptor (ref $direct-function))
           ($data :nullable-object) ($mode i32) ($result (ref null $direct-function)))
  #@(block $miss
    (local.set $mode (struct.get $direct-function $mode (local.get $candidate)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 1)))
    (local.set $info (call $funcallable-state (local.get $gf)))
    (br_if $miss (ref.is_null (local.get $info)))
    (local.set $root (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $info))))
    (local.set $data (call $call-next-property (local.get $root) ,(clos-library-reference :method-combination-name)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $data))))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $data)) ,(clos-library-reference 'standard))))
    (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $data)))))
    (local.set $actual (call $generic-native-methods (local.get $gf)
      (call $native-arguments-list (local.get $packet)) (local.get $layout)))
    (local.set $methods (call $cdr (local.get $actual)))
    (br_if $miss (ref.is_null (local.get $methods)))
    (local.set $descriptor (local.get $candidate))
    (local.set $scan (local.get $methods))
    (block $verified (loop $verify
      (local.set $method (call $car (local.get $scan)))
      (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
      (br_if $miss (i32.eqz (call $generic-property-topology-p (local.get $root))))
      (br_if $miss (i32.eqz (ref.is_null (call $call-next-property (local.get $root) ,(clos-library-reference :qualifiers)))))
      (br_if $miss (i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $descriptor)) (local.get $gf))))
      (local.set $mode (struct.get $direct-function $mode (local.get $descriptor)))
      (local.set $data (struct.get $direct-function $slot (local.get $descriptor)))
      (local.set $reversed (call $cons (local.get $method) (local.get $reversed)))
      (local.set $scan (call $cdr (local.get $scan)))
      (if (ref.is_null (local.get $scan))
        (then
          (br_if $miss (i32.ne (local.get $mode) (i32.const 8)))
          (br_if $miss (i32.eqz (ref.eq (local.get $data) (local.get $method))))
          (br $verified)))
      (br_if $miss (i32.ne (local.get $mode) (i32.const 9)))
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $data)) (i32.const 3)))
      (br_if $miss (i32.eqz (ref.eq (call $car (local.get $data)) (local.get $method))))
      (local.set $tail (call $car (call $cdr (local.get $data))))
      (local.set $cursor (local.get $scan))
      (block $matching (loop $remaining
        (br_if $matching (ref.is_null (local.get $cursor)))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $tail))))
        (br_if $miss (i32.eqz (ref.eq (call $car (local.get $cursor)) (call $car (local.get $tail)))))
        (local.set $tail (call $cdr (local.get $tail))) (local.set $cursor (call $cdr (local.get $cursor)))
        (br $remaining)))
      (br_if $miss (i32.eqz (ref.is_null (local.get $tail))))
      (local.set $next (call $car (call $cdr (call $cdr (local.get $data)))))
      (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $next))))
      (local.set $descriptor (ref.cast (ref $direct-function) (local.get $next))) (br $verify)))
    (loop $construct
      (if (ref.is_null (local.get $reversed)) (then (return (local.get $result))))
      (local.set $method (call $car (local.get $reversed)))
      (local.set $reversed (call $cdr (local.get $reversed)))
      (local.set $data (if (result (ref null eq)) (ref.is_null (local.get $result))
        (then (local.get $method))
        (else (call $cons (local.get $method) (call $cons (local.get $rest)
          (call $cons (local.get $result) (ref.null eq)))))))
      (local.set $result (ref.cast (ref $direct-function) (call $direct-function
        (local.get $candidate) (local.get $gf) (local.get $data)
        (select (i32.const 8) (i32.const 9) (ref.is_null (local.get $result))))))
      (local.set $rest (call $cons (local.get $method) (local.get $rest))) (br $construct)))
  #@(ref.null $direct-function))

(define-runtime-function $public-accessor-entry
    (($selected :nullable-object) ($count i32)) ((ref null $direct-function))
  (:locals ($function (ref $direct-function)) ($mode i32))
  ;; Match APPLY1's ordinary function dispatch before interpreting mode.
  ;; The public accessor descriptors alone consume their list as fixed operands.
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $selected))))
    (local.set $function (ref.cast (ref $direct-function) (local.get $selected)))
    (br_if $miss (i32.ne (call $tag (local.get $function)) (i32.const 8)))
    (br_if $miss (struct.get $obj $n (local.get $function)))
    (local.set $mode (struct.get $direct-function $mode (local.get $function)))
    (if (i32.eq (local.get $count) (i32.const 1))
      (then (if (i32.or (i32.eq (local.get $mode) (i32.const 4))
                  (i32.or (i32.eq (local.get $mode) (i32.const 13)) (i32.eq (local.get $mode) (i32.const 15))))
              (then (return (local.get $function))))))
    (if (i32.and (i32.eq (local.get $count) (i32.const 2))
          (i32.or (i32.eq (local.get $mode) (i32.const 14)) (i32.eq (local.get $mode) (i32.const 16))))
      (then (return (local.get $function)))))
  #@(ref.null $direct-function))

(define-runtime-function $public-accessor-apply
    (($name (ref $direct-function)) ($a :nullable-object) ($b :nullable-object)) (:nullable-object)
  (:locals ($mode i32) ($writer i32) ($object :nullable-object)
           ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object)
           ($result :nullable-object) ($hit i32))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $name)))
  #@(local.set $writer (i32.eqz (i32.and (local.get $mode) (i32.const 1))))
  #@(local.set $object (select (result (ref null eq)) (local.get $b) (local.get $a) (local.get $writer)))
  #@(block $ordinary
    (br_if $ordinary (i32.lt_u (local.get $mode) (i32.const 15)))
    (call $bound-specialized-access (local.get $name) (local.get $object) (local.get $a) (local.get $writer) (i32.const 0))
    (local.set $hit) (local.set $result)
    (if (local.get $hit) (then (call $clear-values) (return (local.get $result)))))
  (wat-apply-frame
    #@(block $operation (result (ref null eq))
      (if (i32.eq (local.get $mode) (i32.const 4))
        (then (br $operation (call $method-property-read (local.get $name) (local.get $a)))))
      (if (i32.ge_u (local.get $mode) (i32.const 15))
        (then (br $operation (call $specialized-slot-operation
          (local.get $name) (local.get $object) (local.get $a) (local.get $writer)))))
      (call $instance-slot-operation (local.get $writer) (local.get $object)
        (struct.get $direct-function $slot (local.get $name)) (local.get $a)))))

;; These four runtime adapters implement the public unary effective operation
;; on an owned packet. Keep its dynamic cleanup, multiple values and frame.
(define-runtime-function $packet-effective-apply
    (($name (ref $direct-function)) ($packet (ref $objects))) (:nullable-object)
  (:locals ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object)
           ($result :nullable-object))
  (wat-apply-frame #@(call $effective-apply (local.get $name) (local.get $packet))))

;; Enter the selected public program on natural operands. An invocation's
;; owned packet is shared by qualifiers and the lexical next continuation.
(define-runtime-function $generic-class-invoke
    (($entry (ref $direct-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($packet (ref null $objects))) (:nullable-object)
  (:locals ($mode i32))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $entry)))
  #@(if (i32.le_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 1))
    (then (return_call $method-worker-call (local.get $entry) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $packet))))
  #@(if (ref.is_null (local.get $packet))
    (then (local.set $packet (call $generic-recent-small-packet (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(if (i32.eq (local.get $mode) (i32.const 25))
    (then (return_call $method-sequence (local.get $entry) (ref.as_non_null (local.get $packet)))))
  #@(return_call $keyword-effective-call (local.get $entry) (local.get $packet)))

(defun wat-method-program-p (mode)
  `(i32.or (i32.le_u (i32.sub ,mode (i32.const 8)) (i32.const 1))
     (i32.or (i32.eq ,mode (i32.const 21)) (i32.eq ,mode (i32.const 25)))))

;; Both callers admitted the complete owned packet without intervening
;; service. Only the live positional target at this exact count can use
;; that observation. Stored continuations still need METHOD-SELECT.
(define-runtime-function $generic-method-packet
    (($step (ref $direct-function)) ($packet (ref $objects))) (:nullable-object)
  (:locals ($target (ref $method-target)) ($context (ref null $method-context))
           ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
           ($binder (ref $direct-function)) ($data :nullable-object) ($cell (ref $cons)))
  #@(if (i32.le_u (i32.sub (struct.get $direct-function $mode (local.get $step))
           (i32.const 8)) (i32.const 1))
    (then (block $fallback
      (block $decode
        (block $miss
          (block $cold
            (local.set $target (br_on_null $cold (call $current-method-target
              ,(method-target-slot-wat) (local.get $step) (array.len (local.get $packet)))))
            ,(native-bounded-work-debit-wat '(i32.const 2))
            (if (i32.eqz (i32.and (struct.get $method-target $bits (local.get $target)) (i32.const 1)))
              (then
                ,@(loop for name in '($method $rest $next) collect
                    `(local.set ,name (struct.get $method-target ,name (local.get $target))))
                (local.set $context ,(method-activation-wat))))
            (return_call $method-wide-worker (local.get $context)
              (struct.get $method-target $entry (local.get $target))
              (struct.get $method-target $direct (local.get $target)) (local.get $packet)))
          ,(method-optional-step-wat)
          (return_call $method-bound-call (local.get $binder) (ref.null eq) (local.get $packet)
            (local.get $step) (local.get $method) (local.get $rest) (local.get $next)))
        (br $fallback))
      (call $method-select (local.get $step) (array.len (local.get $packet))
        (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $packet))
      (br_on_null $fallback)
      (return_call $method-wide-worker (local.get $packet)))))
  #@(if (i32.eq (struct.get $direct-function $mode (local.get $step)) (i32.const 21))
    (then (return_call $admitted-keyword-call (local.get $step) (array.len (local.get $packet))
      (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $packet))))
  #@(return_call $generic-class-invoke (local.get $step) (array.len (local.get $packet))
    (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $packet)))

;; Other public functions receive one Lisp argument, the complete list.
(define-runtime-function $generic-public-effective (($selected :nullable-object) ($packet (ref $objects))) (:nullable-object)
  (:locals ($function (ref $direct-function)) ($mode i32))
  #@(block $ordinary
    (local.set $function (br_on_null $ordinary
      (call $public-accessor-entry (local.get $selected) (array.len (local.get $packet)))))
    (call $native-validate-packet (local.get $packet))
    (return_call $public-accessor-apply (local.get $function) (array.get $objects (local.get $packet) (i32.const 0))
      (call $native-packed-argument (local.get $packet) (i32.const 1))))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (br_if $ordinary (i32.eqz (ref.test (ref $direct-function) (local.get $selected))))
    (local.set $function (ref.cast (ref $direct-function) (local.get $selected)))
    (br_if $ordinary (i32.ne (call $tag (local.get $function)) (i32.const 8)))
    (br_if $ordinary (struct.get $obj $n (local.get $function)))
    (local.set $mode (struct.get $direct-function $mode (local.get $function)))
    (if ,(wat-method-program-p '(local.get $mode))
      (then (call $native-validate-packet (local.get $packet))
        (return_call $generic-method-packet (local.get $function) (local.get $packet))))
    (br_if $ordinary (i32.ne (local.get $mode) (i32.const 19)))
    (call $native-validate-packet (local.get $packet))
    (return_call $packet-effective-apply (local.get $function) (local.get $packet)))
  #@(return_call $apply0-ready (local.get $selected)
    (call $cons (call $native-arguments-list (local.get $packet)) (ref.null eq))))

;; The public descriptor nominates keyword names. Parse each current lambda
;; list and resolve implicit names in the keyword package without interning.
;; Seen bits let duplicate names from different methods share one descriptor.
(define-runtime-function $generic-key-profile
    (($ll :nullable-object) ($names :nullable-object)) (i32 i32 i32 i32)
  (:locals ($mode i32) ($flags i32) ($required i32) ($positional i32) ($seen i32)
           ($scan :nullable-object) ($name :nullable-object) ($item :nullable-object)
           ($bit i32) ($found i32) ($size i32) ($budget i32))
  #@(local.set $budget (i32.const 16))
  #@(block $miss (loop $parameter
    (if (ref.is_null (local.get $ll))
      (then (return (local.get $required) (local.get $positional) (local.get $flags) (local.get $seen))))
    (br_if $miss (i32.eqz (local.get $budget)))
    (local.set $budget (i32.sub (local.get $budget) (i32.const 1)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $ll))))
    (local.set $item (call $car (local.get $ll)))
    (local.set $ll (call $cdr (local.get $ll)))
    (block $next
      ,@(loop for (marker mode flags) in '((&optional 1 1) (&rest 2 2) (&key 3 6) (&aux 4 0))
              collect `(if (ref.eq (local.get $item) (call $symbol (i32.const ,(runtime-symbol-id marker))))
                         (then
                           (br_if $miss (i32.ge_u (local.get $mode) (i32.const ,mode)))
                           (local.set $mode (i32.const ,mode))
                           (local.set $flags (i32.or (local.get $flags) (i32.const ,flags)))
                           ,@(when (eq marker '&rest)
                               '((br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $ll))))
                                 (br_if $miss (i32.eqz (call $native-keyword-symbol-p (call $car (local.get $ll)))))
                                 (local.set $ll (call $cdr (local.get $ll)))))
                           (br $next))))
      (if (ref.eq (local.get $item) (call $symbol (i32.const ,(runtime-symbol-id '&allow-other-keys))))
        (then (br_if $miss (i32.ne (local.get $mode) (i32.const 3)))
          (local.set $flags (i32.or (local.get $flags) (i32.const 8))) (br $next)))
      (if (i32.lt_u (local.get $mode) (i32.const 2))
        (then
          (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
          (local.set $required (i32.add (local.get $required) (i32.eqz (local.get $mode))))
          (local.set $positional (i32.add (local.get $positional) (i32.const 1))) (br $next)))
      (br_if $next (i32.eq (local.get $mode) (i32.const 4)))
      (br_if $miss (i32.ne (local.get $mode) (i32.const 3)))
      (block $resolved
        (if (ref.test (ref $cons) (local.get $item))
          (then
            (local.set $size (call $call-next-small-list-count (local.get $item)))
            (br_if $miss (i32.gt_u (i32.sub (local.get $size) (i32.const 1)) (i32.const 2)))
            (local.set $item (call $car (local.get $item)))
            (if (ref.test (ref $cons) (local.get $item))
              (then
                (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $item)) (i32.const 2)))
                (local.set $name (call $car (local.get $item)))
                (br_if $miss (i32.eqz (call $native-keyword-symbol-p (local.get $name))))
                (br $resolved)))))
        (br_if $miss (i32.eqz (call $native-keyword-symbol-p (local.get $item))))
        (local.set $name (call $symbol-name (local.get $item)))
        (br_if $miss (i32.gt_u (call $simple-string-length (local.get $name)) (i32.const 64)))
        (local.set $name (call $present (local.get $name) (global.get $keyword-package)))
        (br_if $miss (ref.is_null (local.get $name)))
        (local.set $name (struct.get $obj $a (ref.cast (ref $obj) (local.get $name)))))
      (local.set $scan (local.get $names)) (local.set $bit (i32.const 1)) (local.set $found (i32.const 0))
      (block $done (loop $match
        (br_if $done (ref.is_null (local.get $scan)))
        (if (ref.eq (call $car (local.get $scan)) (local.get $name))
          (then (local.set $found (i32.or (local.get $found) (local.get $bit)))))
        (local.set $bit (i32.shl (local.get $bit) (i32.const 1)))
        (local.set $scan (call $cdr (local.get $scan))) (br $match)))
      (br_if $miss (i32.eqz (local.get $found)))
      (local.set $seen (i32.or (local.get $seen) (local.get $found))))
    (br $parameter)))
  #@(i32.const -1) #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

(define-runtime-function $generic-variable-plan
    (($gf :nullable-object) ($public :nullable-object) ($mode i32) ($args (ref $objects)) ($ll :nullable-object)
     ($recent (ref $objects)) ($row (ref $objects))) ((ref null $generic-variable-plan))
  (:locals ($effective (ref $direct-function)) ($verified (ref null $direct-function))
           ($data :nullable-object) ($method (ref $obj)) ($rest :nullable-object) ($next :nullable-object)
           ($root :nullable-object) ($cell :nullable-object) ($adapter :nullable-object) ($body :nullable-object)
           ($keys :nullable-object) ($key-copy :nullable-object) ($descriptor-start i32) ($allows i32)
           ($keyword i32) ($flags i32) ($seen i32) ($all i32) ($required i32) ($start i32)
           ($method-flags i32) ($method-seen i32) ($method-start i32) ($method-required i32) ($remaining :nullable-object) ($plan (ref $generic-variable-plan))
           ($epoch :nullable-object) ($poll i64) ($token :nullable-object))
  #@(block $miss
    ;; A pending interrupt or service during cold package lookup declines
    ;; publication; the outer selector re-enters live dispatch on service.
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.is_null (global.get $thread-pending))))
    (local.set $poll (global.get $poll-epoch-base))
    (br_if $miss (i64.eq (local.get $poll) (i64.const ,+poll-epoch-exhausted+)))
    (local.set $epoch (global.get $generic-dispatch-version))
    (local.set $token (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :cache-token *generic-property-cache-keys*))))))
    (br_if $miss (i32.gt_u (array.len (local.get $args)) (i32.const 4)))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $public))))
    (local.set $effective (ref.cast (ref $direct-function) (local.get $public)))
    (br_if $miss (struct.get $obj $n (local.get $effective)))
    (br_if $miss (i32.ne (call $tag (local.get $public)) (i32.const 8)))
    (br_if $miss (i32.eqz (ref.eq (local.get $gf) (struct.get $direct-function $owner (local.get $effective)))))
    (local.set $keyword (i32.eq (struct.get $direct-function $mode (local.get $effective)) (i32.const 21)))
    (if (local.get $keyword)
      (then
        (local.set $data (struct.get $direct-function $slot (local.get $effective)))
        (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $data)) (i32.const 4)))
        (br_if $miss (i32.eqz (ref.test (ref $direct-function) (call $car (local.get $data)))))
        (local.set $effective (ref.cast (ref $direct-function) (call $car (local.get $data))))
        (local.set $data (call $cdr (local.get $data)))
        (br_if $miss (i32.eqz (call $scalar-integer-p (call $car (local.get $data)))))
        (br_if $miss (i64.gt_u (call $scalar-integer-value (call $car (local.get $data))) (i64.const 16)))
        (local.set $descriptor-start (i32.wrap_i64 (call $scalar-integer-value (call $car (local.get $data)))))
        (local.set $data (call $cdr (local.get $data)))
        (local.set $keys (call $car (local.get $data)))
        (br_if $miss (i32.eqz (ref.is_null (call $native-keyword-names-tail (local.get $keys)))))
        (local.set $allows (i32.eqz (ref.is_null (call $car (call $cdr (local.get $data))))))
        (local.set $data (local.get $keys))
        (block $copied (loop $copy
          (br_if $copied (ref.is_null (local.get $data)))
          (local.set $all (i32.or (i32.shl (local.get $all) (i32.const 1)) (i32.const 1)))
          (local.set $key-copy (call $cons (call $car (local.get $data)) (local.get $key-copy)))
          (local.set $data (call $cdr (local.get $data))) (br $copy)))))
    (local.set $verified (call $generic-verified-primary (local.get $gf) (local.get $effective)
      (local.get $args) (i32.and (local.get $mode) (i32.const 4095))))
    (br_if $miss (ref.is_null (local.get $verified)))
    (local.set $data (struct.get $direct-function $slot (local.get $verified)))
    (if (i32.eq (struct.get $direct-function $mode (local.get $verified)) (i32.const 9))
      (then
        (local.set $rest (call $car (call $cdr (local.get $data))))
        (local.set $next (call $car (call $cdr (call $cdr (local.get $data)))))
        (local.set $data (call $car (local.get $data)))))
    (local.set $method (ref.cast (ref $obj) (local.get $data)))
    (local.set $root (struct.get $obj $b (local.get $method)))
    (local.set $cell (call $method-plan-cell (local.get $method)))
    (br_if $miss (ref.is_null (local.get $cell)))
    (local.set $adapter (call $car (local.get $cell)))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $adapter))))
    (br_if $miss (i32.ne (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $adapter))) (i32.const 18)))
    (local.set $body (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $adapter))))
    (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $body))))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $body))))))
    (br_if $miss (i32.eqz (call $native-scalar-owner-p (ref.cast (ref $native-scalar-function) (local.get $body)))))
    (call $generic-key-profile (local.get $ll) (local.get $key-copy))
    (local.set $seen) (local.set $flags) (local.set $start) (local.set $required)
    (br_if $miss (i32.ne (local.get $required) (i32.and (local.get $mode) (i32.const 7))))
    (br_if $miss (i32.eqz (i32.and (local.get $flags) (i32.const 3))))
    (local.set $remaining (local.get $rest))
    (loop $method
      (call $generic-key-profile (call $call-next-property
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $data))) ,(clos-library-reference :lambda-list))
        (local.get $key-copy))
      (local.set $method-seen) (local.set $method-flags) (local.set $method-start) (local.set $method-required)
      (br_if $miss (i32.ne (local.get $required) (local.get $method-required)))
      (br_if $miss (i32.ne (local.get $start) (local.get $method-start)))
      (br_if $miss (i32.and (i32.xor (local.get $flags) (local.get $method-flags)) (i32.const 2)))
      (local.set $flags (i32.or (local.get $flags) (local.get $method-flags)))
      (local.set $seen (i32.or (local.get $seen) (local.get $method-seen)))
      (if (i32.eqz (ref.is_null (local.get $remaining)))
        (then (local.set $data (call $car (local.get $remaining)))
          (local.set $remaining (call $cdr (local.get $remaining))) (br $method))))
    (br_if $miss (i32.ne (local.get $keyword) (i32.ne (i32.and (local.get $flags) (i32.const 4)) (i32.const 0))))
    (if (local.get $keyword)
      (then (br_if $miss (i32.ne (local.get $start) (local.get $descriptor-start)))
        (br_if $miss (i32.ne (local.get $seen) (local.get $all)))
        (br_if $miss (i32.ne (local.get $allows) (i32.ne (i32.and (local.get $flags) (i32.const 8)) (i32.const 0))))))
    (br_if $miss (i64.ne (local.get $poll) (global.get $poll-epoch-base)))
    (local.set $plan (struct.new $generic-variable-plan (local.get $gf) (local.get $row) (local.get $public)
      (ref.cast (ref $hash-table) (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
      (call $copy-checked-spine (call $car (call $cdr (array.get $objects (local.get $row)
        (i32.const ,*generic-cache-row-entry-index*)))))
      (local.get $mode) (array.get $objects (local.get $row) (i32.const 5))
      (local.get $epoch) (local.get $token) (global.get $generic-variable-next) (local.get $method) (local.get $root) (ref.cast (ref $cons) (local.get $cell))
      (local.get $adapter) (ref.cast (ref $native-scalar-function) (local.get $body)) (local.get $rest) (local.get $next)
      (local.get $start) (local.get $flags) (local.get $key-copy)))
    (call $runtime-owner-remember (global.get $generic-variable-owners) (global.get $generic-variable-next) (local.get $plan))
    (global.set $generic-variable-next (i32.and (i32.add (global.get $generic-variable-next) (i32.const 1)) (i32.const 63)))
    (return (local.get $plan)))
  #@(ref.null $generic-variable-plan))

;; Authorize one invocation. A rejection takes the ordinary effective operation
;; before checking a keyword can signal or a method default can execute.
(define-runtime-function $generic-variable-plan-ready-p
    (($recent (ref $objects)) ($row (ref $objects)) ($plan (ref $generic-variable-plan))
     ($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (i32)
  (:locals ($mode i32) ($start i32) ($flags i32) ($key :nullable-object) ($scan :nullable-object))
  #@(block $miss
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $table (local.get $plan))
      (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $epoch (local.get $plan))
      (global.get $generic-dispatch-version))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $token (local.get $plan))
      (call $car (array.get $objects (local.get $recent)
        (i32.const ,(1+ (position :cache-token *generic-property-cache-keys*))))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $public (local.get $plan))
      (array.get $objects (local.get $row) (i32.const 2)))))
    (local.set $mode (struct.get $generic-variable-plan $mode (local.get $plan)))
    (br_if $miss (i32.lt_u (local.get $count) (i32.and (local.get $mode) (i32.const 7))))
    (if (i32.and (local.get $mode) (i32.const 4096))
      (then (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $slot-token (local.get $plan))
        (global.get $slot-access-token))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $root (local.get $plan))
      (struct.get $obj $b (struct.get $generic-variable-plan $method (local.get $plan))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $cell (local.get $plan))
      (call $method-plan-cell (struct.get $generic-variable-plan $method (local.get $plan))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-variable-plan $adapter (local.get $plan))
      (struct.get $cons $car (struct.get $generic-variable-plan $cell (local.get $plan))))))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct
      (struct.get $generic-variable-plan $body (local.get $plan))))))
    (local.set $start (struct.get $generic-variable-plan $start (local.get $plan)))
    (local.set $flags (struct.get $generic-variable-plan $flags (local.get $plan)))
    (if (i32.le_u (local.get $count) (local.get $start)) (then (return (i32.const 1))))
    (br_if $miss (i32.eqz (i32.and (local.get $flags) (i32.const 2))))
    (if (i32.eqz (i32.and (local.get $flags) (i32.const 4))) (then (return (i32.const 1))))
    ;; Most short calls have at most one pair. Two pairs retain the common
    ;; bounded scan, including the first :ALLOW-OTHER-KEYS occurrence.
    (if (i32.eq (i32.sub (local.get $count) (local.get $start)) (i32.const 2))
      (then
        (local.set $key (select (result (ref null eq)) (local.get $c)
          (select (result (ref null eq)) (local.get $a) (local.get $b) (i32.eqz (local.get $start)))
          (i32.eq (local.get $start) (i32.const 2))))
        (br_if $miss (i32.eqz (call $native-keyword-symbol-p (local.get $key))))
        (if (i32.or (i32.and (local.get $flags) (i32.const 8))
              (ref.eq (local.get $key) (call $symbol (i32.const ,(runtime-symbol-id :allow-other-keys)))))
          (then (return (i32.const 1))))
        (local.set $scan (struct.get $generic-variable-plan $keys (local.get $plan)))
        (loop $names
          (br_if $miss (ref.is_null (local.get $scan)))
          (if (ref.eq (local.get $key) (call $car (local.get $scan))) (then (return (i32.const 1))))
          (local.set $scan (call $cdr (local.get $scan))) (br $names))))
    (br_if $miss (i32.ne (local.get $count) (i32.const 4)))
    (br_if $miss (local.get $start))
    (return_call $native-short-keyword-pairs-p
      (array.new_fixed $objects 4 (local.get $a) (local.get $b) (local.get $c) (local.get $d))
      (i32.const 0) (i32.const 4) (struct.get $generic-variable-plan $keys (local.get $plan))
      (i32.and (local.get $flags) (i32.const 8))))
  #@(i32.const 0))

(define-runtime-function $generic-variable-context
    (($gf :nullable-object) ($plan (ref $generic-variable-plan)) ($count i32) ($a :nullable-object)
     ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  #@(if (call $native-scalar-ignores-first-p (struct.get $generic-variable-plan $body (local.get $plan))
            (i32.add (local.get $count) (i32.const 1)))
    (then (return (ref.null eq))))
  #@(struct.new $method-context (call $allocate-object-tag (i32.const 53))
    (i32.const 0) (f64.const 0) (ref.null $digits) (local.get $gf)
    (struct.get $generic-variable-plan $method (local.get $plan)) (struct.get $generic-variable-plan $rest (local.get $plan))
    (call $generic-recent-small-packet (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))
    (struct.get $generic-variable-plan $next (local.get $plan))))

(define-runtime-function $generic-variable-invoke
    (($gf :nullable-object) ($plan (ref $generic-variable-plan)) ($count i32) ($a :nullable-object)
     ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  #@(return_call $native-scalar-full (struct.get $generic-variable-plan $body (local.get $plan))
      (i32.add (local.get $count) (i32.const 1))
      (call $generic-variable-context (local.get $gf) (local.get $plan) (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))

;; Check the target against the same ownership and native-entry requirements
;; as fixed selection. The method's ordinary property root and value cell
;; retain their live meanings. A cached body depends on both.
(define-runtime-function $generic-fixed-plan
    (($gf :nullable-object) ($epoch :nullable-object) ($key :nullable-object)
     ($selected-object :nullable-object) ($mode i32) ($count i32) ($slot-token :nullable-object)
     ($packet (ref $objects)))
    ((ref null $generic-fixed-plan))
  (:locals ($verified (ref null $direct-function)) ($selected (ref $direct-function)) ($target-mode i32)
           ($class-a :nullable-object) ($class-b :nullable-object) ($class-c :nullable-object)
           ($eql-a (ref null $obj)) ($eql-b (ref null $obj)) ($eql-c (ref null $obj))
           ($object :nullable-object) ($key-cell (ref $cons)) ($adapter-mode i32)
           ($method (ref null $obj)) ($method-root :nullable-object)
           ($method-cell (ref null $cons)) ($adapter :nullable-object)
           ($function :nullable-object) ($body (ref null $native-function))
           ($rest :nullable-object) ($next :nullable-object))
  #@(block $miss
    (br_if $miss (i32.or (i32.eqz (local.get $mode))
      (i32.gt_u (local.get $mode) (i32.const 8191))))
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 3)))
    (br_if $miss (i32.ne (i32.and (local.get $mode) (i32.const 7)) (local.get $count)))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $selected-object))))
    (local.set $verified (call $generic-verified-primary (local.get $gf)
      (ref.cast (ref $direct-function) (local.get $selected-object)) (local.get $packet) (i32.and (local.get $mode) (i32.const 4095))))
    (local.set $selected (ref.cast (ref $direct-function) (local.get $selected-object)))
    (if (i32.eqz (ref.is_null (local.get $verified)))
      (then (local.set $selected (ref.as_non_null (local.get $verified)))))
    (local.set $target-mode (struct.get $direct-function $mode (local.get $selected)))
    ;; The ordinary selector proved this key against the post-callback
    ;; packet. Flatten only its required prefix in the same order.
    ,@(loop for (position class eql) in '((2 $class-c $eql-c) (1 $class-b $eql-b) (0 $class-a $eql-a))
            collect
            `(if (i32.and (i32.gt_u (local.get $count) (i32.const ,position))
                          (i32.ne (i32.and (local.get $mode) (i32.const ,(ash 16 position))) (i32.const 0)))
               (then
                 (if (i32.and (local.get $mode) (i32.const ,(ash 256 position)))
                   (then
                     (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
                     (local.set $key-cell (ref.cast (ref $cons) (local.get $key)))
                     (local.set $object (struct.get $cons $car (local.get $key-cell)))
                     (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $object))))
                     (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))
                     (local.set ,eql (ref.cast (ref $obj) (local.get $object)))
                     (local.set $key (struct.get $cons $cdr (local.get $key-cell)))))
                 (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
                 (local.set $key-cell (ref.cast (ref $cons) (local.get $key)))
                 (local.set ,class (struct.get $cons $car (local.get $key-cell)))
                 (br_if $miss (ref.is_null (local.get ,class)))
                 (local.set $key (struct.get $cons $cdr (local.get $key-cell))))))
    (br_if $miss (i32.eqz (ref.is_null (local.get $key))))
    (block $target-ready
      ;; The semantic row permits its public unary call. Only an independently
      ;; verified method chain supplies the private context and native body.
      (br_if $target-ready (ref.is_null (local.get $verified)))
      (local.set $function (struct.get $direct-function $slot (local.get $selected)))
      (if (i32.eq (local.get $target-mode) (i32.const 9))
        (then
          ;; These descriptors were constructed from the verified methods.
          (local.set $rest (call $car (call $cdr (local.get $function))))
          (local.set $next (call $car (call $cdr (call $cdr (local.get $function)))))
          (local.set $function (call $car (local.get $function)))))
      (local.set $method (ref.cast (ref $obj) (local.get $function)))
      (local.set $method-root (struct.get $obj $b (ref.as_non_null (local.get $method))))
      (local.set $object (call $method-plan-cell (ref.as_non_null (local.get $method))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
      (local.set $method-cell (ref.cast (ref $cons) (local.get $object)))
      (local.set $adapter (struct.get $cons $car (ref.as_non_null (local.get $method-cell))))
      (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $adapter))))
      (local.set $adapter-mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $adapter))))
      (if (i32.ne (local.get $adapter-mode) (i32.const 18))
        (then
          (br_if $miss (i32.ne (local.get $target-mode) (i32.const 8)))
          (br_if $miss (i32.eqz (i32.or (i32.eq (local.get $adapter-mode) (i32.const 10))
            (i32.eq (local.get $adapter-mode) (i32.const 17)))))
          (br $target-ready)))
      (local.set $function (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $adapter))))
      (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $function))))
      (br_if $miss (ref.test (ref $native-debug-function) (local.get $function)))
      (local.set $body (ref.cast (ref $native-function) (local.get $function)))
      (br_if $miss (f64.ne (struct.get $obj $f (ref.as_non_null (local.get $body)))
        (f64.convert_i32_u (i32.add (local.get $count) (i32.const 3)))))
      (br_if $miss (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body))))))
    (return (struct.new $generic-fixed-plan (local.get $epoch) (local.get $slot-token)
      (i32.and (local.get $mode) (i32.const 4096)) (local.get $count) (local.get $selected)
      (local.get $class-a) (local.get $class-b) (local.get $class-c)
      (local.get $eql-a) (local.get $eql-b) (local.get $eql-c)
      (local.get $body) (local.get $method) (local.get $method-root)
      (local.get $method-cell) (local.get $adapter) (local.get $rest) (local.get $next))))
  #@(ref.null $generic-fixed-plan))

;; A negative observation needs every current EQL specializer. Long scans
;; use ordinary checkpoint credit. If a checkpoint might run Lisp, service
;; it and abandon the current speculative selection immediately.
(define-runtime-function $generic-index-continue-p () (i32)
  (:locals ($ready i32))
  #@(local.set $ready (i32.eq (call $native-work-limit (i32.const 2)) (i32.const 2)))
  #@(call $thread-checkpoint)
  #@(local.get $ready))

(define-runtime-function $generic-specializer-eql
    (($specializer :nullable-object) ($argument :nullable-object)) (i32)
  (:locals ($cell (ref $cons)) ($value :nullable-object) ($tag i32))
  #@(block $unknown
    (br_if $unknown (i32.eqz (ref.test (ref $obj) (local.get $specializer))))
    (br_if $unknown (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $specializer))) (i32.const 23)))
    (local.set $cell (br_on_null $unknown (call $generic-specializer-cell
      (struct.get $obj $b (ref.cast (ref $obj) (local.get $specializer))))))
    (local.set $value (struct.get $cons $car (local.get $cell)))
    ;; Each immediate represents one exact integer. A boxed integer with
    ;; the same value still needs the ordinary numeric comparison below.
    (if ,(wat-i31-pair-p '$value '$argument)
      (then (return (ref.eq (local.get $value) (local.get $argument)))))
    (br_if $unknown (i32.eqz (call $lisp-value-p (local.get $value))))
    (if (ref.eq (local.get $value) (local.get $argument)) (then (return (i32.const 1))))
    (local.set $tag (call $tag (local.get $argument)))
    (if (i32.ne (local.get $tag) (call $tag (local.get $value))) (then (return (i32.const 0))))
    ;; Rationals/complex components and arbitrary-width magnitudes can
    ;; require work outside the bounded, callback-free commit interval.
    (br_if $unknown (i32.or (i32.eq (local.get $tag) (i32.const 2)) (i32.eq (local.get $tag) (i32.const 5))))
    (if (i32.eq (local.get $tag) (i32.const 1))
      (then (br_if $unknown (i32.eqz (i32.and (call $scalar-integer-p (local.get $argument))
        (call $scalar-integer-p (local.get $value)))))))
    (return_call $eql-same-tag (local.get $value) (local.get $argument) (local.get $tag)))
  #@(i32.const -1))

;; Both the fixed selector and the ordinary publisher check the mutable
;; method and body edges before reusing a plan. The rest of the target
;; fields on the plan or adapter are immutable.
(define-runtime-section generic-fixed-target-current-wat (miss)
  #@(local.set $method (struct.get $generic-fixed-plan $method (local.get $plan)))
  #@(if (i32.eqz (ref.is_null (local.get $method)))
    (then
      (br_if ,miss (i32.eqz (ref.eq (struct.get $obj $b (ref.as_non_null (local.get $method)))
        (struct.get $generic-fixed-plan $method-root (local.get $plan)))))
      (br_if ,miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $method-cell (local.get $plan))
        (call $method-plan-cell (ref.as_non_null (local.get $method))))))
      (br_if ,miss (i32.eqz (ref.eq
        (struct.get $cons $car (ref.as_non_null (struct.get $generic-fixed-plan $method-cell (local.get $plan))))
        (struct.get $generic-fixed-plan $adapter (local.get $plan)))))))
  #@(local.set $body (struct.get $generic-fixed-plan $body (local.get $plan)))
  #@(if (i32.eqz (ref.is_null (local.get $body)))
    (then (br_if ,miss (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body))))))))

;; One constrained class is its own EQ key. Larger projections use EQUAL
;; on private cons spines of class and interned EQL specializer identities.
;; NIL marks an unmatched EQL position. No receiver object is retained.
(define-runtime-function $generic-single-class-key-p (($mode i32)) (i32)
  (:locals ($classes i32))
  #@(local.set $classes (i32.and (local.get $mode) (i32.const 240)))
  #@(i32.and (i32.ne (local.get $mode) (i32.const 0))
    (i32.and (i32.eqz (i32.and (local.get $mode) (i32.const 3840)))
      (i32.le_u (i32.popcnt (local.get $classes)) (i32.const 1)))))

;; A NIL projection excludes every current specializer. Even a positive
;; observation needs a proper profile spine, including the remaining tail.
;; Do not carry any observation through a serviceable checkpoint.
(define-runtime-function $generic-project-specializer
    (($scan :nullable-object) ($argument :nullable-object)) (:nullable-object i32)
  (:locals ($slow :nullable-object) ($index i32) ($candidate :nullable-object)
           ($specializer :nullable-object) ($match i32))
  #@(local.set $slow (local.get $scan))
  #@(block $miss
    (loop $test
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $candidate (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
      (if (ref.is_null (local.get $specializer))
        (then
          (local.set $match (call $generic-specializer-eql (local.get $candidate) (local.get $argument)))
          (br_if $miss (i32.lt_s (local.get $match) (i32.const 0)))
          (if (local.get $match) (then (local.set $specializer (local.get $candidate)))))
        (else (br_if $miss (i32.eqz (call $lisp-value-p (local.get $candidate))))))
      ;; Advance the slow cursor only along already checked cells.
      (local.set $scan (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $scan))))
      (if (i32.and (local.get $index) (i32.const 1))
        (then (local.set $slow (call $cdr (local.get $slow)))))
      (br_if $miss (i32.and (i32.eqz (ref.is_null (local.get $scan)))
        (ref.eq (local.get $scan) (local.get $slow))))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (if (i32.eqz (i32.and (local.get $index) (i32.const 31)))
        (then
          (br_if $miss (i32.ne (call $native-work-limit (i32.const 2)) (i32.const 2)))
          (call $thread-checkpoint)))
      (br_if $test (i32.eqz (ref.is_null (local.get $scan)))))
    (return (local.get $specializer) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; BIT names one constrained position in a fixed dispatch layout.
(defun generic-axis-argument-wat ()
  '(select (result (ref null eq))
     (select (result (ref null eq)) (local.get $a) (local.get $b) (i32.eq (local.get $bit) (i32.const 16)))
     (select (result (ref null eq)) (local.get $c) (local.get $d) (i32.eq (local.get $bit) (i32.const 64)))
     (i32.lt_u (local.get $bit) (i32.const 64))))

(define-runtime-function $generic-index-key
    (($mode i32) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($profile :nullable-object))
    (:nullable-object i32)
  (:locals ($position i32) ($bit i32) ($argument :nullable-object)
           ($bounded i32) ($no-fixed-plan i32) ($match i32)
           ($class :nullable-object) ($key :nullable-object) ($specializer :nullable-object))
  #@(block $miss
    (br_if $miss (i32.lt_u (local.get $count) (i32.and (local.get $mode) (i32.const 7))))
    (if (call $generic-single-class-key-p (local.get $mode))
      (then
        (local.set $bit (i32.and (local.get $mode) (i32.const 240)))
        (if (i32.eqz (local.get $bit)) (then (return (ref.null eq) (i32.const 1))))
        (local.set $argument ,(generic-axis-argument-wat))
        ;; Both the direct instance field and successful built-in class
        ;; resolution are nonpolling. Status two retains that observation
        ;; only if the following EQ lookup also completes without service.
        (local.set $class (call $generic-argument-class (local.get $argument)))
        (br_if $miss (ref.is_null (local.get $class)))
        (return (local.get $class) (i32.const 2))))
    (if (i32.and (local.get $mode) (i32.const 3840))
      (then
        (local.set $bounded (i32.eq (call $call-next-small-list-count (local.get $profile))
          (i32.and (local.get $mode) (i32.const 7))))
        ;; Keep the identity check on all-positive fixed candidates. For
        ;; distinct EQL numbers its miss can prepare a native tail plan.
        (local.set $no-fixed-plan (i32.or (i32.gt_u (local.get $count) (i32.const 3))
          (i32.ne (local.get $count) (i32.and (local.get $mode) (i32.const 7)))))))
    (loop $position
      (if (i32.eq (local.get $position) (i32.and (local.get $mode) (i32.const 7)))
        (then (return (local.get $key)
          (i32.add (i32.const 1) (i32.and (local.get $bounded) (local.get $no-fixed-plan))))))
      (local.set $bit (i32.shl (i32.const 16) (local.get $position)))
      (if (i32.and (local.get $mode) (local.get $bit))
        (then
          (local.set $argument ,(generic-axis-argument-wat))
          (local.set $class (call $dispatch-class-known (local.get $argument)))
          (br_if $miss (ref.is_null (local.get $class)))
          (local.set $key (call $cons (local.get $class) (local.get $key)))
          (if (i32.and (local.get $mode) (i32.shl (local.get $bit) (i32.const 4)))
            (then
              (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $profile))))
              (block $matched
                (block $ordinary
                  (br_if $ordinary (i32.eqz (local.get $bounded)))
                  (call $generic-project-specializer (call $car (local.get $profile)) (local.get $argument))
                  (local.set $match) (local.set $specializer)
                  (br_if $ordinary (i32.eqz (local.get $match)))
                  (br_if $matched (i32.eqz (ref.is_null (local.get $specializer))))
                  (local.set $no-fixed-plan (i32.const 1))
                  (br $matched))
                (local.set $bounded (i32.const 0))
                (local.set $specializer (call $dispatch-eql-key (local.get $argument) (call $car (local.get $profile)))))
              (local.set $key (call $cons (local.get $specializer) (local.get $key)))))))
      (if (ref.test (ref $cons) (local.get $profile))
        (then (local.set $profile (call $cdr (local.get $profile)))))
      (local.set $position (i32.add (local.get $position) (i32.const 1)))
      (br $position)))
  #@(ref.null eq) #@(i32.const 0))

;; Derive a private key from a backing entry independently of its caller.
;; Positive EQL and class tokens are opaque metaobjects. A NIL EQL token
;; denotes the unmatched branch and can occur only in its designated slot.
(define-runtime-function $generic-history-key (($key :nullable-object) ($mode i32)) (:nullable-object i32)
  (:locals ($position i32) ($eql i32) ($object :nullable-object)
           ($copy :nullable-object) ($tail (ref null $cons)) ($cell (ref $cons)))
  #@(block $miss
    (if (i32.eqz (local.get $mode))
      (then
        ;; A wide key contains at most two opaque tokens per argument.
        ;; CALL-ARGUMENTS-LIMIT bounds untrusted cyclic and oversized keys.
        (loop $wide
          (if (ref.is_null (local.get $key)) (then (return (local.get $copy) (i32.const 1))))
          (br_if $miss (i32.ge_u (local.get $position) (i32.const 131072)))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
          (local.set $object (call $car (local.get $key)))
          (if (i32.eqz (ref.is_null (local.get $object)))
            (then
              (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $object))))
              (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))))
          (local.set $cell (ref.cast (ref $cons) (call $cons (local.get $object) (ref.null eq))))
          (if (ref.is_null (local.get $tail))
            (then (local.set $copy (local.get $cell)))
            (else (struct.set $cons $cdr (ref.as_non_null (local.get $tail)) (local.get $cell))))
          (local.set $tail (local.get $cell))
          (local.set $position (i32.add (local.get $position) (i32.const 1)))
          (local.set $key (call $cdr (local.get $key))) (br $wide))))
    (local.set $position (i32.and (local.get $mode) (i32.const 7)))
    (br_if $miss (i32.gt_u (local.get $position) (i32.const 4)))
    (block $done (loop $position
      (br_if $done (i32.eqz (local.get $position)))
      (local.set $position (i32.sub (local.get $position) (i32.const 1)))
      (if (i32.and (local.get $mode) (i32.shl (i32.const 16) (local.get $position)))
        (then
          (local.set $eql (i32.and (local.get $mode) (i32.shl (i32.const 256) (local.get $position))))
          (loop $component
            (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
            (local.set $object (call $car (local.get $key)))
            (local.set $key (call $cdr (local.get $key)))
            (if (ref.is_null (local.get $object))
              (then (br_if $miss (i32.eqz (local.get $eql))))
              (else
                (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $object))))
                (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))))
            (if (call $generic-single-class-key-p (local.get $mode))
              (then (br_if $miss (i32.eqz (ref.is_null (local.get $key))))
                (return (local.get $object) (i32.const 1))))
            (local.set $cell (ref.cast (ref $cons) (call $cons (local.get $object) (ref.null eq))))
            (if (ref.is_null (local.get $tail))
              (then (local.set $copy (local.get $cell)))
              (else (struct.set $cons $cdr (ref.as_non_null (local.get $tail)) (local.get $cell))))
            (local.set $tail (local.get $cell))
            (if (local.get $eql) (then (local.set $eql (i32.const 0)) (br $component))))))
      (br $position)))
    (br_if $miss (i32.eqz (ref.is_null (local.get $key))))
    (return (local.get $copy) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; Current checked metadata cells are read without a property-list search.
;; The owning ordinary entry already observed each required property. A
;; missing cache-protocol proof never enables an extensible discriminator.
(define-runtime-function $generic-index-eligible-p
    (($gf :nullable-object) ($recent (ref $objects)) ($version :nullable-object)) (i32)
  (:locals ($object :nullable-object) ($cell (ref $cons)))
  #@(block $miss
    (local.set $object (array.get $objects (local.get $recent) (i32.const ,(1+ (position :discriminating-function *generic-property-cache-keys*)))))
    (block $default
      (br_if $default (ref.is_null (local.get $object)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
      (local.set $object (struct.get $cons $car (ref.cast (ref $cons) (local.get $object))))
      (br_if $default (ref.is_null (local.get $object)))
      (br_if $miss (i32.eqz (ref.test (ref $generic-discriminator) (local.get $object))))
      (br_if $miss (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-discriminator $owner
        (ref.cast (ref $generic-discriminator) (local.get $object)))))))
    (if (global.get $generic-protocol-dirty)
      (then
        ,(generic-current-permission-wat '$miss '(local.get $version))
        (br_if $miss (ref.is_null (local.get $object)))))
    (return (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $generic-index-current-p
    (($gf :nullable-object) ($recent (ref $objects)) ($history :nullable-object) ($version :nullable-object)) (i32)
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.eq (local.get $recent)
      (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf))))))
    (br_if $miss (i32.eqz (ref.eq (local.get $version) (global.get $generic-dispatch-version))))
    (br_if $miss (i32.eqz (ref.eq (local.get $history)
      (call $car (array.get $objects (local.get $recent) (i32.const ,(1+ (position :cache *generic-property-cache-keys*))))))))
    (br_if $miss (i32.eqz (ref.eq (local.get $history)
      (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))))
    (return_call $generic-index-eligible-p (local.get $gf) (local.get $recent) (local.get $version)))
  #@(i32.const 0))

;; Authenticate the selected function by identity. The two private
;; indices can retain the result for this class and slot epoch.
(define-runtime-function $dense-accessor-plan
    (($function (ref $direct-function)) ($class :nullable-object)) ((ref null $dense-accessor))
  (:locals ($position i32) ($plan (ref $dense-accessor)))
  #@(local.set $position ,(dense-accessor-owner-index-wat '$function))
  #@(block $miss (loop $probe
    (local.set $plan (br_on_null $miss
      (array.get $dense-accessors (global.get $dense-accessor-owners) (local.get $position))))
    (if (ref.eq (local.get $function) (struct.get $dense-accessor $function (local.get $plan)))
      (then
        (br_if $miss (i32.eqz (ref.eq (local.get $class) (struct.get $dense-accessor $class (local.get $plan)))))
        (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token) (struct.get $dense-accessor $token (local.get $plan)))))
        (return (local.get $plan))))
    (br_if $probe (i32.and (local.tee $position (i32.add (local.get $position) (i32.const 1))) (i32.const 3)))))
  #@(ref.null $dense-accessor))

(define-runtime-function $bound-slot-value
    (($value :nullable-object) ($entry i32)) (:nullable-object i32)
  #@(block $miss
    (br_if $miss (ref.eq (local.get $value) ,(clos-library-reference '%slot-unbound-marker)))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value))))
    (if (local.get $entry) (then ,(native-bounded-work-debit-wat '(i32.const 2))))
    (return (local.get $value) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; The caller checked the instance, its class and the plan's epoch.
;; Validate the current storage, slot location and value before committing.
(define-runtime-function $bound-dense-slot
    (($plan (ref $dense-accessor)) ($instance (ref $obj)) ($value :nullable-object) ($writer i32) ($entry i32))
    (:nullable-object i32)
  (:locals ($descriptor (ref $objects)) ($values (ref $objects)) ($raw :nullable-object) ($position i32))
  #@(block $miss
    (local.set $raw (struct.get $obj $b (local.get $instance)))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $raw))))
    (local.set $descriptor (ref.cast (ref $objects) (local.get $raw)))
    (local.set $values (br_on_null $miss (call $dense-storage-values
      (local.get $descriptor) (struct.get $obj $c (local.get $instance)))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $descriptor) (i32.const 0))
      (struct.get $dense-accessor $layout (local.get $plan)))))
    (local.set $position (struct.get $dense-accessor $position (local.get $plan)))
    (br_if $miss (i32.ge_u (local.get $position) (array.len (local.get $values))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $descriptor) (local.get $position))
      (struct.get $dense-accessor $name (local.get $plan)))))
    (if (local.get $writer)
      (then
        (br_if $miss (i32.eqz (call $initialization-value-proven-p (local.get $value)
          (struct.get $dense-accessor $type (local.get $plan)))))
        (if (local.get $entry) (then ,(native-bounded-work-debit-wat '(i32.const 2))))
        (array.set $objects (local.get $values) (local.get $position) (local.get $value))
        (return (local.get $value) (i32.const 1))))
    (local.set $value (array.get $objects (local.get $values) (local.get $position)))
    (return_call $bound-slot-value (local.get $value) (local.get $entry)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $bound-specialized-access
    (($function (ref $direct-function)) ($object :nullable-object) ($value :nullable-object) ($writer i32) ($entry i32))
    (:nullable-object i32)
  (:locals ($instance (ref $obj)) ($plan (ref $objects)) ($raw :nullable-object)
           ($dense (ref $dense-accessor)))
  ;; The callers have checked the public executable mode, arity and debug
  ;; state. A miss must leave the named accessor responsible for any signal.
  #@(block $miss
    (local.set $instance (br_on_null $miss (call $instance-header (local.get $object))))
    (block $shared
      (local.set $dense (br_on_null $shared (call $dense-accessor-plan
        (local.get $function) (struct.get $obj $a (local.get $instance)))))
      (return_call $bound-dense-slot (local.get $dense) (local.get $instance)
        (local.get $value) (local.get $writer) (local.get $entry)))
    ;; Only a nonthreaded read of a shared cell can proceed here.
    (br_if $miss (i32.or (local.get $writer) (global.get $thread-active)))
    (local.set $raw (struct.get $direct-function $slot (local.get $function)))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $raw))))
    (local.set $plan (ref.cast (ref $objects) (local.get $raw)))
    (br_if $miss (i32.ne (array.len (local.get $plan)) (i32.const 8)))
    (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token) (array.get $objects (local.get $plan) (i32.const 0)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $instance))
      (array.get $objects (local.get $plan) (i32.const 1)))))
    (local.set $raw (array.get $objects (local.get $plan) (i32.const 6)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $raw))))
    (return_call $bound-slot-value (struct.get $cons $car (ref.cast (ref $cons) (local.get $raw))) (local.get $entry)))
  #@(ref.null eq) #@(i32.const 0))

;; The occupied row and fixed plan agree on this public reader or writer.
;; Check the actual storage at every access. Leave unbound slots, lazy
;; layout updates and calling type checks to the selected public entry.
(define-runtime-function $generic-accessor-hit
    (($gf :nullable-object) ($accessor (ref $direct-function)) ($count i32)
     ($a :nullable-object) ($b :nullable-object) ($tail i32) ($plan (ref null $dense-accessor))) (:nullable-object i32)
  (:locals ($value :nullable-object) ($writer i32) ($object :nullable-object) ($instance (ref null $obj)))
  #@(local.set $writer (i32.eq (local.get $count) (i32.const 2)))
  #@(local.set $object (select (result (ref null eq)) (local.get $b) (local.get $a) (local.get $writer)))
  ;; Both lookups have paid for selection. A private hit also supplies
  ;; the class and epoch proof, but still needs a physical instance.
  #@(if (result (ref null eq) i32) (ref.is_null (local.get $plan))
    (then (call $bound-specialized-access (local.get $accessor)
      (local.get $object) (local.get $a) (local.get $writer) (i32.const 0)))
    (else
      (local.set $instance (call $instance-header (local.get $object)))
      (if (ref.is_null (local.get $instance)) (then (return (local.get $accessor) (i32.const 0))))
      (call $bound-dense-slot (ref.as_non_null (local.get $plan)) (ref.as_non_null (local.get $instance))
        (local.get $a) (local.get $writer) (i32.const 0))))
  #@(if (i32.eqz) (then (return (local.get $accessor) (i32.const 0))))
  #@(local.set $value)
  #@(return_call $generic-accessor-result (local.get $gf) (local.get $value) (local.get $tail)))

(define-runtime-function $generic-accessor-result
    (($gf :nullable-object) ($value :nullable-object) ($tail i32)) (:nullable-object i32)
  #@(if (i32.and (local.get $tail) (i32.ne (global.get $backtrace-depth) (i32.const 0)))
    (then (call $replace-backtrace-frame ,(backtrace-slot-wat) (local.get $gf))))
  #@(call $clear-values)
  ;; Status 1 includes a successful NIL read or write.
  #@(local.get $value) #@(i32.const 1))

(defun generic-index-storage-wat (test)
  ;; Splice into the lookup's block so its non-nullable locals stay
  ;; definitely initialized for the following probe and row checks.
  `((local.set $object (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
    (br_if $miss (i32.eqz (ref.test (ref $hash-table) (local.get $object))))
    (local.set $table (ref.cast (ref $hash-table) (local.get $object)))
    (br_if $miss (i32.ne (struct.get $hash-table $hash-test-kind (local.get $table)) (i32.const ,(runtime-symbol-id test))))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $hash-table $hash-function (local.get $table)))))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $hash-table $hash-source (local.get $table)))))
    (local.set $object (struct.get $obj $c (local.get $table)))
    (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $object))))
    (local.set $storage (ref.cast (ref $vector) (local.get $object)))
    (br_if $miss (i32.ne (array.len (local.get $storage)) (i32.const 6)))
    (local.set $object (array.get $vector (local.get $storage) (i32.const 2)))
    (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $object))))
    (local.set $pairs (ref.cast (ref $vector) (local.get $object)))
    (local.set $controls (array.get $vector (local.get $storage) (i32.const 0)))))

(defun generic-published-row-wat ()
  `((local.set $object (array.get $vector (local.get $pairs) (i32.add (local.get $slot) (i32.const 1))))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
    (local.set $object (struct.get $cons $car (ref.cast (ref $cons) (local.get $object))))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $object))))
    (local.set $row (ref.cast (ref $objects) (local.get $object)))
    (br_if $miss (i32.ne (array.len (local.get $row)) (i32.const ,*generic-cache-row-size*)))
    (br_if $miss (ref.is_null (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*))))))

;; Wide keys retain the actual table rows, so check the table, storage
;; and hash version before exposing them. A short projection is fully
;; detached. Its marker in the metadata is just the owning function.
(define-runtime-function $generic-bank-current
    (($recent (ref $objects)) ($history :nullable-object))
    ((ref null $generic-bank))
  (:locals ($bank (ref $generic-bank)) ($table (ref $hash-table)))
  #@(block $miss
    (drop (block $other (result (ref null eq))
      (local.set $bank (br_on_cast_fail $other (ref null eq) (ref $generic-bank)
        (array.get $objects (local.get $recent) (i32.const ,*generic-bank-index*))))
      (br_if $miss (i32.eqz (ref.eq (local.get $recent) (struct.get $generic-bank $metadata (local.get $bank)))))
      (br_if $miss (i32.eqz (ref.eq (local.get $history) (struct.get $generic-bank $history (local.get $bank)))))
      (local.set $table (struct.get $generic-bank $table (local.get $bank)))
      (br_if $miss (i32.eqz (ref.eq (local.get $table)
        (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))))
      (br_if $miss (i32.eqz (call $strong-hash-current-p (local.get $table)
        (struct.get $generic-bank $storage (local.get $bank)) (ref.null eq)
        (struct.get $generic-bank $epoch (local.get $bank)) (struct.get $generic-bank $version (local.get $bank)))))
      (return (local.get $bank))))
    (return (ref.null $generic-bank)))
  #@(call $generic-drop-bank (local.get $recent))
  #@(ref.null $generic-bank))

(defun generic-owner-slot-wat (owner)
  `(i32.and (i32.shr_u (struct.get $obj $tag ,owner) (i32.const 6)) (i32.const 254)))

;; An identity hash is only a hint to try the accessor probe. Stale
;; entries and hash collisions cannot authorize a dispatch.
(defun generic-accessor-hint-wat (owner)
  `(i32.and (i32.shr_u (struct.get $obj $tag ,owner) (i32.const 6)) (i32.const 511)))

(define-runtime-function $generic-owner-slot (($slot i32)) ((ref null $objects))
  #@(block $miss
    (return (struct.get $generic-owner $metadata (ref.cast (ref $generic-owner)
      (br_on_null $miss (array.get $objects (global.get $generic-owner-banks) (local.get $slot)))))))
  #@(ref.null $objects))

;; Remove only this metadata's private projection. Evicted owners can
;; recover from the ordinary table, including an independently validated
;; wide bank whose entries are never used as private worker permissions.
(define-runtime-function $generic-drop-bank (($recent (ref $objects))) ()
  (:locals ($marker :nullable-object) ($slot i32))
  #@(local.set $marker (array.get $objects (local.get $recent) (i32.const ,*generic-bank-index*)))
  #@(if (ref.is_null (local.get $marker)) (then (return)))
  #@(array.set $objects (local.get $recent) (i32.const ,*generic-bank-index*) (ref.null eq))
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $marker))) (then (return)))
  #@(local.set $slot ,(generic-owner-slot-wat '(ref.cast (ref $obj) (local.get $marker))))
  #@(if (ref.eq (local.get $recent) (call $generic-owner-slot (local.get $slot)))
    (then (array.set $objects (global.get $generic-owner-banks) (local.get $slot)
      (array.get $objects (global.get $generic-owner-banks) (i32.add (local.get $slot) (i32.const 1)))))
    (else (if (i32.eqz (ref.eq (local.get $recent) (call $generic-owner-slot
      (i32.add (local.get $slot) (i32.const 1))))) (then (return)))))
  #@(array.set $objects (global.get $generic-owner-banks) (i32.add (local.get $slot) (i32.const 1)) (ref.null eq)))

;; The caller checked the generic header. Only this runtime-owned index
;; can supply a private program. Its authority comes from the current
;; generic state, validated property spine, history and discriminator.
;; Insertion of a missing property changes the root. Otherwise the setter
;; writes the existing cell, whose current CAR must still agree.
(define-runtime-function $generic-owner-entry (($gf (ref $obj))) ((ref null $generic-owner))
  (:locals ($owner (ref $generic-owner)) ($state (ref $generic-state)) ($slot i32)
           ($recent (ref $objects)) ($object :nullable-object) ($cell (ref $cons)))
  #@(block $miss
    (local.set $slot ,(generic-owner-slot-wat '(local.get $gf)))
    (local.set $owner (ref.cast (ref $generic-owner) (br_on_null $miss
      (array.get $objects (global.get $generic-owner-banks) (local.get $slot)))))
    (if (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-owner $gf (local.get $owner))))
      (then
        (local.set $owner (ref.cast (ref $generic-owner) (br_on_null $miss
          (array.get $objects (global.get $generic-owner-banks) (i32.add (local.get $slot) (i32.const 1))))))
        (br_if $miss (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-owner $gf (local.get $owner)))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-owner $version (local.get $owner))
      (global.get $generic-dispatch-version))))
    (local.set $state (struct.get $generic-owner $state (local.get $owner)))
    (br_if $miss (i32.eqz (ref.eq (local.get $state) (struct.get $obj $b (local.get $gf)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (local.get $state)) (struct.get $generic-owner $root (local.get $owner)))))
    (local.set $recent (struct.get $generic-owner $metadata (local.get $owner)))
    (br_if $miss (i32.eqz (ref.eq (local.get $recent) (struct.get $obj $c (local.get $state)))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $recent) (i32.const ,*generic-validation-index*))
      (br_on_null $miss (global.get $generic-metadata-proof)))))
    (br_if $miss (i32.eqz (ref.eq (local.get $gf)
      (array.get $objects (local.get $recent) (i32.const ,*generic-bank-index*)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-owner $history (local.get $owner))
      (struct.get $cons $car (struct.get $generic-owner $cache (local.get $owner))))))
    (block $absent
      (local.set $cell (br_on_null $absent (struct.get $generic-owner $discriminator (local.get $owner))))
      (br_if $miss (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell))
        (struct.get $generic-owner $expected (local.get $owner))))))
    (if (global.get $generic-protocol-dirty)
      (then
        ,(generic-current-permission-wat '$miss '(global.get $generic-dispatch-version))
        (br_if $miss (ref.is_null (local.get $object)))))
    (return (local.get $owner)))
  #@(ref.null $generic-owner))

(defparameter *generic-class-bank-size* 64)
(defparameter *generic-small-bank-size* 4)

;; Caller just checked the standard table, history and eligibility.
;; The discriminator's private owner is immutable. Keep its exact cell
;; and expected value, including NIL during bootstrap.
(define-runtime-function $generic-ensure-owner
    (($gf (ref $obj)) ($recent (ref $objects)) ($history :nullable-object)
     ($layout i32) ($classes i32)) ((ref null $generic-owner))
  (:locals ($owner (ref $generic-owner)) ($state (ref $generic-state)) ($cache (ref $cons))
           ($table (ref $hash-table)) ($slot i32) ($cell (ref null $cons)))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (block $fresh
        (local.set $owner (br_on_null $fresh (call $generic-owner-entry (local.get $gf))))
        (br_if $miss (i32.ne (local.get $layout) (struct.get $generic-owner $layout (local.get $owner))))
        (return (local.get $owner)))
      (local.set $state (br_on_cast_fail $other (ref null eq) (ref $generic-state) (call $funcallable-state (local.get $gf))))
      (local.set $cache (br_on_cast_fail $other (ref null eq) (ref $cons)
        (array.get $objects (local.get $recent) (i32.const ,(1+ (position :cache *generic-property-cache-keys*))))))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref null $cons)
        (array.get $objects (local.get $recent) (i32.const ,(1+ (position :discriminating-function *generic-property-cache-keys*))))))
      (local.set $table (br_on_cast_fail $other (ref null eq) (ref $hash-table)
        (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*))))
      (local.set $owner (struct.new $generic-owner
        (local.get $gf) (global.get $generic-dispatch-version) (local.get $state)
        (struct.get $obj $b (local.get $state)) (local.get $recent)
        (local.get $cache) (local.get $history) (local.get $cell) (call $car (local.get $cell))
        (local.get $layout) (i32.and (local.get $classes) (i32.sub (i32.const 0) (local.get $classes)))
        (i32.and (local.get $classes) (i32.sub (local.get $classes) (i32.const 1)))
        (array.new_default $generic-hits
          (select (i32.const ,*generic-class-bank-size*) (i32.const ,*generic-small-bank-size*)
            (i32.gt_u (struct.get $obj $n (local.get $table)) (i32.const ,*generic-small-bank-size*))))))
      (call $generic-drop-bank (local.get $recent))
      (array.set $objects (local.get $recent) (i32.const ,*generic-bank-index*) (local.get $gf))
      (local.set $slot ,(generic-owner-slot-wat '(local.get $gf)))
      (array.set $objects (global.get $generic-owner-banks) (i32.add (local.get $slot) (i32.const 1))
        (array.get $objects (global.get $generic-owner-banks) (local.get $slot)))
      (array.set $objects (global.get $generic-owner-banks) (local.get $slot) (local.get $owner))
      (return (local.get $owner)))
    (ref.null eq)))
  #@(ref.null $generic-owner))

;; A small bank is dense up to its first empty entry. In a larger bank
;; a hash nominates just one position. Always compare both identities.
(define-runtime-function $generic-hit-slot
    (($slots (ref $generic-hits)) ($lower (ref eq)) ($higher :nullable-object)) (i32)
  (:locals ($word i32))
  #@(if (i32.eq (array.len (local.get $slots)) (i32.const ,*generic-small-bank-size*))
    (then (return (i32.const 0))))
  #@(local.set $word (call $generic-class-word (local.get $lower)))
  #@(if (i32.eqz (ref.is_null (local.get $higher)))
    (then (local.set $word (call $placement-spine-word (local.get $word) (call $generic-class-word (local.get $higher))))))
  #@(i32.and (i32.const ,(1- *generic-class-bank-size*)) (call $hash-avalanche32 (local.get $word))))

(define-runtime-function $generic-key-hit
    (($owner (ref $generic-owner)) ($lower (ref eq)) ($higher :nullable-object)) ((ref null $generic-hit))
  (:locals ($slots (ref $generic-hits)) ($index i32) ($hit (ref $generic-hit)))
  #@(block $miss
    (local.set $slots (struct.get $generic-owner $slots (local.get $owner)))
    (local.set $index (call $generic-hit-slot (local.get $slots) (local.get $lower) (local.get $higher)))
    (loop $next
      (local.set $hit (br_on_null $miss (array.get $generic-hits (local.get $slots) (local.get $index))))
      (if (i32.and (ref.eq (local.get $lower) (struct.get $generic-hit $lower (local.get $hit)))
                   (ref.eq (local.get $higher) (struct.get $generic-hit $higher (local.get $hit))))
        (then
          (br_if $miss (struct.get $obj $n (struct.get $generic-hit $program (local.get $hit))))
          (return (local.get $hit))))
      (br_if $miss (i32.ne (array.len (local.get $slots)) (i32.const ,*generic-small-bank-size*)))
      (br_if $next (i32.lt_u (local.tee $index (i32.add (local.get $index) (i32.const 1))) (array.len (local.get $slots))))))
  #@(ref.null $generic-hit))

;; Publish one entry for the complete observed key, with the selected
;; public program and all admitted counts. Zero counts represents a
;; fixed reader or writer, whose slot epoch must agree at the call.
;; Only the verified dense accessor can supply a private storage plan.
(define-runtime-function $generic-bank-record
    (($gf :nullable-object) ($recent (ref $objects)) ($history :nullable-object) ($layout i32)
     ($key :nullable-object) ($row (ref $objects)) ($program (ref $direct-function))) ()
  (:locals ($cell (ref $cons)) ($higher :nullable-object) ($lower :nullable-object)
           ($classes i32) ($eqls i32) ($index i32) ($slots (ref $generic-hits))
           ($owner (ref $generic-owner)) ($previous (ref $generic-hit)) ($counts i32)
           ($plan (ref null $dense-accessor)) ($token :nullable-object))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $classes (i32.and (local.get $layout) (i32.const 240)))
      (local.set $eqls (i32.and (local.get $layout) (i32.const 3840)))
      (br_if $miss (i32.eqz (local.get $classes)))
      (br_if $miss (i32.gt_u (i32.and (local.get $layout) (i32.const 7)) (i32.const 4)))
      (br_if $miss (i32.ge_u (local.get $classes)
        (i32.shl (i32.const 16) (i32.and (local.get $layout) (i32.const 7)))))
      (if (i32.eq (i32.popcnt (i32.or (local.get $classes) (local.get $eqls))) (i32.const 1))
        (then (local.set $lower (local.get $key)))
        (else
          (br_if $miss (i32.ne (i32.popcnt (i32.or (local.get $classes) (local.get $eqls))) (i32.const 2)))
          (if (local.get $eqls)
            (then (br_if $miss (i32.ne (local.get $eqls) (i32.shl (local.get $classes) (i32.const 4))))))
          (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $key)))
          (local.set $higher (struct.get $cons $car (local.get $cell)))
          (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (struct.get $cons $cdr (local.get $cell))))
          (br_if $miss (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $cell)))))
          (local.set $lower (struct.get $cons $car (local.get $cell)))))
      (br_if $miss (ref.is_null (local.get $lower)))
      (if (i32.le_u (i32.sub (struct.get $direct-function $mode (local.get $program)) (i32.const 15)) (i32.const 1))
        (then
          (local.set $token (global.get $slot-access-token))
          (local.set $plan (call $dense-accessor-plan (local.get $program) (local.get $lower))))
        (else (local.set $counts (i31.get_u (ref.cast (ref i31)
          (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)))))))
      (local.set $owner (br_on_null $miss (call $generic-ensure-owner (ref.cast (ref $obj) (local.get $gf))
        (local.get $recent) (local.get $history) (local.get $layout) (local.get $classes))))
      (local.set $slots (struct.get $generic-owner $slots (local.get $owner)))
      (local.set $index (call $generic-hit-slot (local.get $slots) (ref.as_non_null (local.get $lower)) (local.get $higher)))
      (block $insert
        (br_if $insert (i32.ne (array.len (local.get $slots)) (i32.const ,*generic-small-bank-size*)))
        (loop $next
          (local.set $previous (br_on_null $insert (array.get $generic-hits (local.get $slots) (local.get $index))))
          (br_if $insert (i32.and (ref.eq (local.get $lower) (struct.get $generic-hit $lower (local.get $previous)))
            (ref.eq (local.get $higher) (struct.get $generic-hit $higher (local.get $previous)))))
          (br_if $next (i32.lt_u (local.tee $index (i32.add (local.get $index) (i32.const 1))) (array.len (local.get $slots))))
          (br $miss)))
      (array.set $generic-hits (local.get $slots) (local.get $index)
        (struct.new $generic-hit (ref.as_non_null (local.get $lower)) (local.get $higher) (local.get $program)
          (local.get $counts) (local.get $token) (local.get $plan) (ref.null $method-target))))
    (ref.null eq))))

;; EQL projections still check every live specializer on a negative hit.
;; Validate the entire profile, including inactive axes and the final tail.
(define-runtime-function $generic-eql-hit
    (($owner (ref $generic-owner)) ($lower (ref eq)) ($arg :nullable-object) ($required i32) ($bit i32))
    ((ref null $generic-hit))
  (:locals ($profile :nullable-object) ($cell (ref $cons)) ($item :nullable-object)
           ($higher :nullable-object) ($axis i32) ($ok i32))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $profile (call $car (array.get $objects (struct.get $generic-owner $metadata (local.get $owner))
        (i32.const ,(1+ (position :eql-dispatch-profile *generic-property-cache-keys*))))))
      (local.set $axis (i32.const 16))
      (loop $profiles
        (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $profile)))
        (local.set $item (struct.get $cons $car (local.get $cell)))
        (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
        (if (i32.eq (local.get $axis) (local.get $bit))
          (then
            (call $generic-project-specializer (local.get $item) (local.get $arg))
            (local.set $ok) (local.set $higher)
            (br_if $miss (i32.eqz (local.get $ok)))))
        (local.set $profile (struct.get $cons $cdr (local.get $cell)))
        (local.set $axis (i32.shl (local.get $axis) (i32.const 1)))
        (br_if $profiles (local.tee $required (i32.sub (local.get $required) (i32.const 1)))))
      (br_if $miss (i32.eqz (ref.is_null (local.get $profile))))
      (return_call $generic-key-hit (local.get $owner) (local.get $lower) (local.get $higher)))
    (ref.null eq)))
  #@(ref.null $generic-hit))

;; Select once for primary, full-value, capture and owned packet calls.
;; A tail caller still needs its separate worker plan unless an accessor
;; completes the call. A dispatch count proves arity only, never keywords.
(define-runtime-function $generic-owned-program
    (($gf (ref $obj)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($tail i32)) ((ref null $generic-hit))
  (:locals ($owner (ref $generic-owner)) ($hit (ref $generic-hit)) ($bit i32)
           ($layout i32) ($required i32) ($arg :nullable-object) ($lower (ref eq)) ($higher :nullable-object))
  #@(block $miss
    (local.set $owner (br_on_null $miss (call $generic-owner-entry (local.get $gf))))
    (local.set $layout (struct.get $generic-owner $layout (local.get $owner)))
    (if (local.get $tail)
      (then (br_if $miss (i32.ne (local.get $layout) (i32.mul (local.get $count) (i32.const 17))))))
    (local.set $required (i32.and (local.get $layout) (i32.const 7)))
    (br_if $miss (i32.lt_u (local.get $count) (local.get $required)))
    (local.set $bit (struct.get $generic-owner $low (local.get $owner)))
    (local.set $arg ,(generic-axis-argument-wat))
    (local.set $lower (br_on_null $miss (call $generic-argument-class (local.get $arg))))
    (local.set $hit (br_on_null $miss (if (result (ref null $generic-hit)) (i32.and (local.get $layout) (i32.const 3840))
      (then (call $generic-eql-hit (local.get $owner) (local.get $lower) (local.get $arg) (local.get $required) (local.get $bit)))
      (else
        (if (local.tee $bit (struct.get $generic-owner $high (local.get $owner)))
          (then (local.set $higher (br_on_null $miss (call $generic-argument-class ,(generic-axis-argument-wat))))))
        (call $generic-key-hit (local.get $owner) (local.get $lower) (local.get $higher))))))
    (if (struct.get $generic-hit $counts (local.get $hit))
      (then
        (br_if $miss (local.get $tail))
        (br_if $miss (i32.ge_u (local.get $count) (i32.const 31)))
        (br_if $miss (i32.eqz (i32.and (i32.shl (i32.const 1) (local.get $count))
          (struct.get $generic-hit $counts (local.get $hit))))))
      (else
        (br_if $miss (i32.ne (local.get $count) (local.get $required)))
        (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token) (struct.get $generic-hit $slot-token (local.get $hit)))))))
    (return (local.get $hit)))
  #@(ref.null $generic-hit))

;; Only an exact unary reader or binary writer uses this single receiver
;; key. The hit and immutable location agree on that exact class and
;; slot token by construction. The header and storage remain live.
(define-runtime-function $generic-direct-access
    (($gf (ref $obj)) ($count i32) ($a :nullable-object) ($b :nullable-object) ($tail i32))
    (:nullable-object i32)
  (:locals ($instance (ref $obj)) ($owner (ref $generic-owner)) ($hit (ref $generic-hit))
           ($plan (ref $dense-accessor)) ($class (ref eq)) ($value :nullable-object))
  #@(block $miss
    (local.set $instance (br_on_null $miss (call $instance-header (select (result (ref null eq))
      (local.get $a) (local.get $b) (i32.eq (local.get $count) (i32.const 1))))))
    (local.set $class (br_on_null $miss (struct.get $obj $a (local.get $instance))))
    (local.set $owner (br_on_null $miss (call $generic-owner-entry (local.get $gf))))
    (br_if $miss (i32.ne (i32.mul (local.get $count) (i32.const 17))
      (struct.get $generic-owner $layout (local.get $owner))))
    (local.set $hit (br_on_null $miss (call $generic-key-hit (local.get $owner) (local.get $class) (ref.null eq))))
    (local.set $plan (br_on_null $miss (struct.get $generic-hit $dense (local.get $hit))))
    (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token) (struct.get $generic-hit $slot-token (local.get $hit)))))
    (call $bound-dense-slot (local.get $plan) (local.get $instance) (local.get $a)
      (i32.eq (local.get $count) (i32.const 2)) (i32.const 1))
    (br_if $miss (i32.eqz))
    (local.set $value)
    (return_call $generic-accessor-result (local.get $gf) (local.get $value) (local.get $tail)))
  #@(ref.null eq) #@(i32.const 0))

;; The projected key is already resolved. Inspect the live EQ table directly.
;; Its tiny form uses key identity and the occupancy bitmap alone. Only a
;; flat table needs the class hash. The same reader serves compiled scans.
(define-runtime-function $generic-class-index-row
    (($recent (ref $objects)) ($class :nullable-object)) ((ref null $objects))
  (:locals ($table (ref $hash-table)) ($storage (ref $vector)) ($pairs (ref $vector))
           ($object :nullable-object) ($row (ref $objects)) ($controls :nullable-object)
           ($slot i32) ($live i32) ($count i32) ($mask i32) ($word i32) ($control i32))
  #@(block $miss
    (br_if $miss (ref.is_null (local.get $class)))
    ,@(generic-index-storage-wat 'eq)
    (block $found
      (if (ref.test (ref i31) (local.get $controls))
        (then
          (br_if $miss (i32.ne (array.len (local.get $pairs)) (i32.const 17)))
          (local.set $live (i32.and (i31.get_u (ref.cast (ref i31) (local.get $controls))) (i32.const 255)))
          (loop $tiny
            (br_if $miss (i32.eqz (local.get $live)))
            (local.set $slot (i32.shl (i32.ctz (local.get $live)) (i32.const 1)))
            (br_if $found (ref.eq (local.get $class) (array.get $vector (local.get $pairs) (local.get $slot))))
            (local.set $live (i32.and (local.get $live) (i32.sub (local.get $live) (i32.const 1))))
            (br $tiny))))
      (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (local.get $controls))))
      (local.set $count (i32.shr_u (array.len (local.get $pairs)) (i32.const 1)))
      (br_if $miss (i32.eqz (local.get $count)))
      (br_if $miss (i32.ne (array.len (local.get $pairs))
        (i32.add (i32.shl (local.get $count) (i32.const 1)) (i32.const 1))))
      (br_if $miss (i32.ne (call $array-numeric-capacity (i32.const 6) (local.get $controls)) (local.get $count)))
      (local.set $mask (i32.sub (local.get $count) (i32.const 1)))
      (br_if $miss (i32.and (local.get $count) (local.get $mask)))
      (local.set $word (call $generic-class-word (local.get $class)))
      (br_if $miss (i32.lt_s (local.get $word) (i32.const 0)))
      (local.set $slot (i32.and (call $hash-avalanche32 (local.get $word)) (local.get $mask)))
      (local.set $count (i32.const 8))
      (loop $flat
        (local.set $control (call $strong-hash-control (local.get $controls) (local.get $slot)))
        (br_if $miss (i32.eqz (local.get $control)))
        (if (i32.and (i32.gt_u (local.get $control) (i32.const 1)) (ref.eq (local.get $class)
          (array.get $vector (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1)))))
          (then (local.set $slot (i32.shl (local.get $slot) (i32.const 1))) (br $found)))
        (local.set $slot (i32.and (i32.add (local.get $slot) (i32.const 1)) (local.get $mask)))
        (br_if $flat (local.tee $count (i32.sub (local.get $count) (i32.const 1)))))
      (br $miss))
    ,@(generic-published-row-wat)
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (local.get $row)))
  #@(ref.null $objects))

(define-runtime-function $generic-hinted-plan
    (($gf (ref $obj)) ($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object))
    ((ref null $generic-fixed-plan))
  (:locals ($recent (ref $objects)) ($history :nullable-object)
           ($row (ref $objects)) ($plan (ref $generic-fixed-plan)) ($mode i32)
           ($object :nullable-object) ($method (ref null $obj)) ($body (ref null $native-function))
           ($class :nullable-object))
  #@(block $miss
    (br_if $miss (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
    (local.set $recent (br_on_null $miss (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf)))))
    (local.set $object (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*)))
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $object))))
    (local.set $mode (i31.get_u (ref.cast (ref i31) (local.get $object))))
    (br_if $miss (i32.ne (local.get $count) (i32.and (local.get $mode) (i32.const 7))))
    (local.set $class (block $axis (result (ref null eq))
      ,@(loop for bit in '(16 32 64) for arg in '($a $b $c) append
          (list `(br_if $axis (local.get ,arg)
                   (i32.eq (i32.and (local.get $mode) (i32.const -8)) (i32.const ,bit))) '(drop)))
      (br $miss)))
    ;; The scan may see raw elements. Stop before a noninstance without
    ;; invoking Lisp validation on an unconsumed element.
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $class))))
    (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $class))) (i32.const 63)) (i32.const 23)))
    (local.set $class (br_on_null $miss (struct.get $obj $a (ref.cast (ref $obj) (local.get $class)))))
    (local.set $row (br_on_null $miss (call $generic-class-index-row (local.get $recent) (local.get $class))))
    (local.set $object (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)))
    (br_if $miss (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $object))))
    (local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $object)))
    ;; The live table nominates a row. Its fixed plan must still describe the
    ;; same single class and constrained operand; no EQL observations qualify.
    ,@(loop for key in '($class-a $class-b $class-c) for eql in '($eql-a $eql-b $eql-c)
            for bit in '(16 32 64) append
        (list `(br_if $miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan ,key (local.get $plan))
                 (select (result (ref null eq)) (local.get $class) (ref.null eq)
                   (i32.and (local.get $mode) (i32.const ,bit))))))
              `(br_if $miss (i32.eqz (ref.is_null (struct.get $generic-fixed-plan ,eql (local.get $plan)))))))
    (br_if $miss (i32.ne (local.get $count) (struct.get $generic-fixed-plan $count (local.get $plan))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $epoch (local.get $plan)) (global.get $generic-dispatch-version))))
    (if (struct.get $generic-fixed-plan $slot-sensitive (local.get $plan))
      (then (br_if $miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $slot-token (local.get $plan)) (global.get $slot-access-token))))))
    (local.set $history (br_on_null $miss (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*))))
    (local.set $object (array.get $objects (local.get $recent) (i32.const ,(1+ (position :cache *generic-property-cache-keys*)))))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
    (br_if $miss (i32.eqz (ref.eq (local.get $history) (struct.get $cons $car (ref.cast (ref $cons) (local.get $object))))))
    (br_if $miss (i32.eqz (call $generic-index-eligible-p (local.get $gf) (local.get $recent)
      (global.get $generic-dispatch-version))))
    ,(generic-fixed-target-current-wat '$miss)
    (return (local.get $plan)))
  #@(ref.null $generic-fixed-plan))

;; In dispatch key order each EQL token immediately precedes its class.
;; A null class omits that position but a null EQL token is a real key.
(defun generic-projected-tokens-wat (body)
  (loop for class in '($cd $cc $cb $ca) for eql in '($ed $ec $eb $ea)
        for bit in '(2048 1024 512 256)
        collect
        `(if (i32.eqz (ref.is_null (local.get ,class)))
           (then
             (if (i32.and (local.get $layout) (i32.const ,bit))
               (then ,@(funcall body eql t)))
             ,@(funcall body class nil)))))

(define-runtime-function $generic-tuple-key-p
    (($key :nullable-object) ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)
     ($layout i32) ($ea :nullable-object) ($eb :nullable-object) ($ec :nullable-object) ($ed :nullable-object)) (i32)
  #@(block $miss
    ,@(generic-projected-tokens-wat
       (lambda (token eql)
         (declare (ignore eql))
         `((br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
           (br_if $miss (i32.eqz (ref.eq (local.get ,token)
             (struct.get $cons $car (ref.cast (ref $cons) (local.get $key))))))
           (local.set $key (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $key)))))))
    (return (ref.is_null (local.get $key))))
  #@(i32.const 0))

(define-runtime-function $generic-pair-key-p
    (($key :nullable-object) ($first :nullable-object) ($last :nullable-object)) (i32)
  (:locals ($cell (ref $cons)))
  #@(block $other (result (ref null eq))
    (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $key)))
    (if (i32.eqz (ref.eq (local.get $first) (struct.get $cons $car (local.get $cell))))
      (then (return (i32.const 0))))
    (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons)
      (struct.get $cons $cdr (local.get $cell))))
    (return (i32.and (ref.eq (local.get $last) (struct.get $cons $car (local.get $cell)))
      (ref.is_null (struct.get $cons $cdr (local.get $cell))))))
  #@(drop)
  #@(i32.const 0))

(define-runtime-function $generic-class-key-p
    (($key :nullable-object) ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)) (i32)
  #@(return_call $generic-tuple-key-p (local.get $key) (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd)
    (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))

;; OBSERVATION is a checked hint or a key from a nonservicing table hit.
;; The one-class EQ table stores a bare class. Row and plan keys use lists.
(define-runtime-function $generic-observed-key-p
    (($key :nullable-object) ($mode i32) ($observation :nullable-object) ($layout i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (i32)
  #@(if (ref.is_null (local.get $observation))
    (then (return_call $generic-recent-key-ready-p (local.get $key) (local.get $mode)
      (ref.null $objects) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
  #@(if (i32.ne (i32.and (local.get $mode) (i32.const 4095)) (local.get $layout))
    (then (return (i32.const 0))))
  #@(if (ref.test (ref $cons) (local.get $observation))
    (then
      (if (ref.eq (local.get $key) (local.get $observation)) (then (return (i32.const 1))))
      (return_call $strong-hash-identical-spines-p (local.get $key) (local.get $observation))))
  #@(return_call $generic-class-key-p (local.get $key) (local.get $observation)
    (ref.null eq) (ref.null eq) (ref.null eq)))

;; Matching an authenticated plan key needs identity only. Hashing a class
;; needs its actual object header, so check the representation at extraction.
(define-runtime-function $generic-argument-class (($object :nullable-object)) (:nullable-object)
  ;; These physical representations determine the class name directly.
  ;; Resolve its current binding on each observation, even on a bank hit.
  #@(if (ref.test (ref i31) (local.get $object))
    (then (return_call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id 'fixnum)))))
  #@(if (ref.test (ref $obj) (local.get $object))
    (then
      (if (i32.eq ,(wat-header-kind '(ref.cast (ref $obj) (local.get $object))) (i32.const 23))
        (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))))
      (if (i32.eq ,(wat-header-kind '(ref.cast (ref $obj) (local.get $object))) (i32.const 6))
        (then (return_call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id 'symbol)))))))
  #@(if (ref.test (ref $cons) (local.get $object))
    (then (return_call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id 'cons)))))
  #@(if (ref.is_null (local.get $object))
    (then (return_call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id 'null)))))
  #@(return_call $dispatch-class-known (local.get $object)))

(define-runtime-function $generic-class-word (($class :nullable-object)) (i32)
  (:locals ($header i32))
  #@(if (ref.test (ref $obj) (local.get $class))
    (then
      (local.set $header (struct.get $obj $tag (ref.cast (ref $obj) (local.get $class))))
      (if (i32.eq (i32.and (local.get $header) (i32.const 63)) (i32.const 23))
        (then (return (i32.shr_u (local.get $header) (i32.const 6)))))))
  #@(i32.const -1))

;; Classes and positive EQL specializers both carry an instance serial.
;; Only a negative EQL observation contributes the NIL identity word.
(defun generic-projected-hash-wat (token nullable)
  (let ((word `(call $generic-class-word (local.get ,token))))
    `((local.set $component ,(if nullable
          `(if (result i32) (ref.is_null (local.get ,token))
             (then (i32.const 0)) (else ,word))
          word))
      (br_if $miss (i32.lt_s (local.get $component) (i32.const 0)))
      (local.set $word (call $placement-spine-word (local.get $word) (local.get $component))))))

;; Read the current standard table. A short EQUAL key has a placement hash
;; even though its probe spine never exists. Complete identity comparisons
;; distinguish colliding tuples. An unfinished resize, unusual storage or a
;; longer collision chain goes through the full table reader.
(define-runtime-function $generic-projected-lookup
    (($recent (ref $objects)) ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)
     ($layout i32) ($ea :nullable-object) ($eb :nullable-object) ($ec :nullable-object) ($ed :nullable-object))
    ((ref null $objects) :nullable-object)
  (:locals ($table (ref $hash-table)) ($storage (ref $vector)) ($pairs (ref $vector))
           ($controls :nullable-object) ($key :nullable-object) ($first :nullable-object) ($last :nullable-object)
           ($object :nullable-object) ($row (ref $objects)) ($word i32) ($slot i32)
           ($mask i32) ($capacity i32) ($step i32) ($control i32) ($component i32))
  #@(block $miss
    ,@(generic-index-storage-wat 'equal)
    (block $found
      (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (local.get $controls))))
      (local.set $capacity (i32.shr_u (array.len (local.get $pairs)) (i32.const 1)))
      (br_if $miss (i32.eqz (local.get $capacity)))
      (br_if $miss (i32.ne (array.len (local.get $pairs))
        (i32.add (i32.shl (local.get $capacity) (i32.const 1)) (i32.const 1))))
      (br_if $miss (i32.ne (call $array-numeric-capacity (i32.const 6) (local.get $controls)) (local.get $capacity)))
      (local.set $mask (i32.sub (local.get $capacity) (i32.const 1)))
      (br_if $miss (i32.and (local.get $mask) (local.get $capacity)))
      (local.set $word (i32.const ,+placement-hash-offset+))
      ;; Two tokens mean one EQL axis or two class axes. Project once
      ;; into key order and use the exact pair through every probe. LAST
      ;; is the earliest constrained class, hence always non-NIL for a pair.
      (if (i32.eq (i32.popcnt (i32.and (local.get $layout) (i32.const 4080))) (i32.const 2))
        (then
          (if (i32.and (local.get $layout) (i32.const 3840))
            (then
              (br_if $miss (i32.ne (i32.and (local.get $layout) (i32.const 3840))
                (i32.shl (i32.and (local.get $layout) (i32.const 240)) (i32.const 4))))
              (local.set $first (block $eql (result (ref null eq))
                (br_on_non_null $eql (local.get $ea)) (br_on_non_null $eql (local.get $eb))
                (br_on_non_null $eql (local.get $ec)) (local.get $ed))))
            (else
              (local.set $first (block $higher (result (ref null eq))
                (br_on_non_null $higher (local.get $cd)) (br_on_non_null $higher (local.get $cc))
                (local.get $cb)))
              (br_if $miss (ref.is_null (local.get $first)))))
          (local.set $last (block $lower (result (ref null eq))
            (br_on_non_null $lower (local.get $ca)) (br_on_non_null $lower (local.get $cb))
            (br_on_non_null $lower (local.get $cc)) (local.get $cd)))
          ,@(generic-projected-hash-wat '$first t)
          ,@(generic-projected-hash-wat '$last nil))
        (else ,@(generic-projected-tokens-wat #'generic-projected-hash-wat)))
      (local.set $word (call $placement-mix-atom (local.get $word) (i32.const 0)))
      (local.set $slot (i32.and (call $hash-avalanche32 (local.get $word)) (local.get $mask)))
      (loop $flat
        (local.set $control (call $strong-hash-control (local.get $controls) (local.get $slot)))
        (br_if $miss (i32.eqz (local.get $control)))
        (if (i32.gt_u (local.get $control) (i32.const 1))
          (then
            (local.set $key (array.get $vector (local.get $pairs) (i32.shl (local.get $slot) (i32.const 1))))
            (br_if $found (if (result i32) (ref.is_null (local.get $last))
              (then (call $generic-tuple-key-p (local.get $key) (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd)
                (local.get $layout) (local.get $ea) (local.get $eb) (local.get $ec) (local.get $ed)))
              (else (call $generic-pair-key-p (local.get $key) (local.get $first) (local.get $last)))))))
        (local.set $slot (i32.and (i32.add (local.get $slot) (i32.const 1)) (local.get $mask)))
        (br_if $flat (i32.lt_u (local.tee $step (i32.add (local.get $step) (i32.const 1))) (i32.const 8))))
      (br $miss))
    (local.set $slot (i32.shl (local.get $slot) (i32.const 1)))
    ,@(generic-published-row-wat)
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (local.get $row) (local.get $key)))
  #@(ref.null $objects) #@(ref.null eq))

;; Resolve all class and EQL axes without constructing a temporary key.
;; The bounded profile check also covers inactive and trailing positions.
(define-runtime-function $generic-eql-projected-lookup
    (($recent (ref $objects)) ($layout i32) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) ((ref null $objects) :nullable-object)
  (:locals ($profile :nullable-object) ($cell (ref $cons)) ($item :nullable-object) ($required i32) ($ok i32)
           ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)
           ($ea :nullable-object) ($eb :nullable-object) ($ec :nullable-object) ($ed :nullable-object))
  #@(block $miss
    (local.set $required (i32.and (local.get $layout) (i32.const 7)))
    (br_if $miss (i32.gt_u (local.get $required) (i32.const 4)))
    (br_if $miss (i32.lt_u (local.get $count) (local.get $required)))
    (local.set $profile (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :eql-dispatch-profile *generic-property-cache-keys*))))))
    (block $done
      (block $other (result (ref null eq))
        ,@(loop for arg in '($a $b $c $d) for class in '($ca $cb $cc $cd) for index from 0
                for eql in '($ea $eb $ec $ed) for bit in '(16 32 64 128) append
            `((br_if $done (i32.eq (local.get $required) (i32.const ,index)))
              (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $profile)))
              (local.set $item (struct.get $cons $car (local.get $cell)))
              (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
              (local.set $profile (struct.get $cons $cdr (local.get $cell)))
              (if (i32.and (local.get $layout) (i32.const ,bit))
                (then
                  (local.set ,class (br_on_null $miss (call $generic-argument-class (local.get ,arg))))
                  (if (i32.and (local.get $layout) (i32.const ,(ash bit 4)))
                    (then
                      (call $generic-project-specializer (local.get $item) (local.get ,arg))
                      (local.set $ok) (local.set ,eql)
                      (br_if $miss (i32.eqz (local.get $ok)))))))))
        (br $done))
      (br $miss))
    (br_if $miss (i32.eqz (ref.is_null (local.get $profile))))
    (return_call $generic-projected-lookup (local.get $recent)
      (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd)
      (local.get $layout) (local.get $ea) (local.get $eb) (local.get $ec) (local.get $ed)))
  #@(ref.null $objects) #@(ref.null eq))

(define-runtime-function $generic-index-lookup
    (($recent (ref $objects)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) ((ref null $objects) :nullable-object)
  (:locals ($table :nullable-object) ($row :nullable-object) ($key :nullable-object) ($ok i32))
  #@(block $miss
    (local.set $table (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
    (br_if $miss (ref.is_null (local.get $table)))
    (br_if $miss (ref.eq (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*)) (ref.i31 (i32.const 0))))
    (call $generic-index-key
      (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*))))
      (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      (call $car (array.get $objects (local.get $recent)
        (i32.const ,(1+ (position :eql-dispatch-profile *generic-property-cache-keys*))))))
    (local.set $ok) (local.set $key)
    (br_if $miss (i32.eqz (local.get $ok)))
    (call $strong-hash-read (local.get $key) (ref.cast (ref $hash-table) (local.get $table)) (ref.null eq)
      (i32.eq (local.get $ok) (i32.const 2)))
    (local.set $ok) (local.set $row)
    (local.set $row (call $car (local.get $row)))
    (br_if $miss (ref.is_null (local.get $row)))
    (br_if $miss (i32.eqz (ref.eq (local.get $table)
      (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))))
    (br_if $miss (ref.is_null (array.get $objects (ref.cast (ref $objects) (local.get $row))
      (i32.const ,*generic-cache-row-entry-index*))))
    (return (ref.cast (ref $objects) (local.get $row))
      (select (result (ref null eq)) (local.get $key) (ref.null eq) (i32.ge_u (local.get $ok) (i32.const 2)))))
  #@(ref.null $objects) #@(ref.null eq))

;; Install an empty row ahead of the ordinary selector's final checks.
;; Neither a yielded insertion nor an abandoned reservation grants authority.
(define-runtime-function $generic-index-reserve
    (($recent (ref $objects)) ($history :nullable-object) ($entry :nullable-object) ($mode i32))
    ((ref null $objects))
  (:locals ($table :nullable-object) ($key :nullable-object) ($ok i32) ($row (ref $objects)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (local.get $history)
      (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))))
    (br_if $miss (i32.gt_u (local.get $mode) (i32.const 8191)))
    (local.set $mode (i32.and (local.get $mode) (i32.const 4095)))
    (call $generic-history-key (call $car (call $cdr (local.get $entry))) (local.get $mode))
    (local.set $ok) (local.set $key)
    (br_if $miss (i32.eqz (local.get $ok)))
    (local.set $table (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
    (if (ref.is_null (local.get $table))
      (then
        (local.set $table (call $make-scratch-hash-table (call $symbol
          (select (i32.const ,(runtime-symbol-id 'eq)) (i32.const ,(runtime-symbol-id 'equal))
            (call $generic-single-class-key-p (local.get $mode))))))
        (array.set $objects (local.get $recent) (i32.const ,*generic-plan-index*) (local.get $table))
        (array.set $objects (local.get $recent) (i32.const ,*generic-layout-index*) (ref.i31 (local.get $mode))))
      (else (br_if $miss (i32.ne (local.get $mode) (i31.get_u (ref.cast (ref i31)
        (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*))))))))
    (local.set $row (array.new_default $objects (i32.const ,*generic-cache-row-size*)))
    (if (i32.or (i32.eqz (local.get $mode)) (i32.ne (i32.and (local.get $mode) (i32.const 3840)) (i32.const 0)))
      (then
        (array.set $objects (local.get $row) (i32.const 1) (call $reverse-copy-onto (local.get $key) (ref.null eq)))
        (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*) (local.get $table))))
    ;; A reservation can replace a key. Detach projections before a yielding edit.
    (call $generic-drop-bank (local.get $recent))
    (drop (call $strong-hash-put (local.get $key) (ref.cast (ref $hash-table) (local.get $table)) (call $cons (local.get $row) (ref.null eq))))
    (return (local.get $row)))
  #@(ref.null $objects))

;; Unlike a four-slot call, the full packet can discriminate on any
;; position. Keep a few published rows with their complete forward keys.
;; A count bit comes from CHECK-GENERIC-ARITY in the same interval as
;; publication. Keyword checks remain in the selected effective method.
(define-runtime-function $generic-wide-record
    (($recent (ref $objects)) ($history :nullable-object)
     ($table (ref $hash-table)) ($row (ref $objects)) ($count i32)) ()
  (:locals ($bank (ref $generic-bank)) ($slots (ref $objects)) ($i i32)
           ($counts :nullable-object) ($bits i32))
  #@(if (i32.ge_u (local.get $count) (i32.const 31)) (then (return)))
  #@(if (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 3)) (ref.i31 (i32.const 0))))
    (then (return)))
  #@(block
    (local.set $bank (block $ready (result (ref $generic-bank))
      (br_on_non_null $ready (call $generic-bank-current (local.get $recent) (local.get $history)))
      (call $generic-drop-bank (local.get $recent))
      (local.set $bank (struct.new $generic-bank
        (local.get $recent) (local.get $history) (local.get $table) (struct.get $obj $c (local.get $table))
        (struct.get $hash-table $hash-epoch (local.get $table)) (struct.get $hash-table $hash-version (local.get $table))
        (i32.const 0) (array.new_default $objects (i32.const ,*generic-small-bank-size*))))
      (array.set $objects (local.get $recent) (i32.const ,*generic-bank-index*) (local.get $bank))
      (local.get $bank)))
    (local.set $slots (struct.get $generic-bank $slots (local.get $bank)))
    (local.set $counts (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)))
    (if (ref.test (ref i31) (local.get $counts))
      (then (local.set $bits (i31.get_u (ref.cast (ref i31) (local.get $counts))))))
    (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)
      (ref.i31 (i32.or (local.get $bits) (i32.shl (i32.const 1) (local.get $count)))))
    (block $insert (loop $next
      (br_if $insert (i32.eq (local.get $i) (struct.get $generic-bank $size (local.get $bank))))
      (if (ref.eq (local.get $row) (array.get $objects (local.get $slots) (local.get $i))) (then (return)))
      (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
    (if (i32.lt_u (local.get $i) (i32.const ,*generic-small-bank-size*))
      (then (array.set $objects (local.get $slots) (local.get $i) (local.get $row))
        (struct.set $generic-bank $size (local.get $bank) (i32.add (local.get $i) (i32.const 1)))))))

;; At most 30 arguments, so the profile walk cannot reach its 32nd
;; checkpoint. EQL scans decline before service. A wrong arity,
;; an unknown class or an ineligible row resumes ordinary packet dispatch.
(define-runtime-function $generic-wide-hit
    (($gf :nullable-object) ($bank (ref $generic-bank)) ($packet (ref null $objects)) ($validate i32))
    (:nullable-object i32)
  (:locals ($recent (ref $objects)) ($row (ref $objects)) ($profile :nullable-object)
           ($selected :nullable-object) ($program (ref $direct-function))
           ($eqls :nullable-object) ($i i32) ($bit i32) ($ok i32))
  #@(block $miss
    (br_if $miss (ref.is_null (local.get $packet)))
    (br_if $miss (i32.ge_u (array.len (local.get $packet)) (i32.const 31)))
    (local.set $recent (struct.get $generic-bank $metadata (local.get $bank)))
    (br_if $miss (i32.eqz (call $generic-index-eligible-p (local.get $gf) (local.get $recent)
      (global.get $generic-dispatch-version))))
    (local.set $bit (i32.shl (i32.const 1) (array.len (local.get $packet))))
    (local.set $profile (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :dispatch-profile *generic-property-cache-keys*))))))
    (local.set $eqls (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :eql-dispatch-profile *generic-property-cache-keys*))))))
    (loop $probe
      (br_if $miss (i32.ge_u (local.get $i) (struct.get $generic-bank $size (local.get $bank))))
      (local.set $row (ref.cast (ref $objects)
        (array.get $objects (struct.get $generic-bank $slots (local.get $bank)) (local.get $i))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $probe (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 0))
        (global.get $generic-dispatch-version))))
      (br_if $probe (i32.eqz (i32.and (local.get $bit) (i31.get_u (ref.cast (ref i31)
        (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)))))))
      ,(native-bounded-work-debit-wat '(i32.const 1))
      (call $generic-wide-projection (local.get $profile) (local.get $eqls) (ref.as_non_null (local.get $packet))
        (array.get $objects (local.get $row) (i32.const 1)) (i32.const 1))
      (local.set $ok) (drop)
      (br_if $probe (i32.eqz (local.get $ok)))
      ;; The row can name any public effective function. Transfer packet
      ;; admission only for the checked method programs, as for short rows.
      (local.set $selected (array.get $objects (local.get $row) (i32.const 2)))
      (block $public
        (br_if $public (i32.ne (local.get $validate) (i32.const 2)))
        (br_if $public (global.get $debug-evaluating))
        (br_if $public (i32.eqz (ref.test (ref $direct-function) (local.get $selected))))
        (local.set $program (ref.cast (ref $direct-function) (local.get $selected)))
        (br_if $public (i32.ne ,(wat-header-kind '(local.get $program)) (i32.const 8)))
        (br_if $public (struct.get $obj $n (local.get $program)))
        (if ,(wat-method-program-p '(struct.get $direct-function $mode (local.get $program)))
          (then (return (local.get $program) (i32.const 2)))))
      (return (local.get $selected) (i32.const 0))))
  #@(ref.null eq) #@(i32.const 0))

;; MODE zero is the ordinary library's full-width dispatch profile. It has
;; one flag per required argument; its size is independent of the native
;; fixed-call convention. Only the marked positions take part in the key.
(define-runtime-function $generic-wide-projection
    (($profile :nullable-object) ($eqls :nullable-object) ($args (ref $objects))
     ($key :nullable-object) ($check i32)) (:nullable-object i32)
  (:locals ($position i32) ($flags i32) ($argument :nullable-object) ($class :nullable-object)
           ($specializer :nullable-object) ($item :nullable-object) ($ok i32))
  #@(block $miss
    (loop $position
      (if (ref.is_null (local.get $profile))
        (then
          (br_if $miss (i32.and (local.get $check) (i32.eqz (ref.is_null (local.get $key)))))
          (return (local.get $key) (i32.const 1))))
      (br_if $miss (i32.ge_u (local.get $position) (array.len (local.get $args))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $profile))))
      (local.set $item (call $car (local.get $profile)))
      (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $item))))
      (local.set $flags (i31.get_u (ref.cast (ref i31) (local.get $item))))
      (br_if $miss (i32.and (i32.ne (local.get $flags) (i32.const 3)) (i32.gt_u (local.get $flags) (i32.const 1))))
      (if (local.get $flags)
        (then
          (local.set $argument (array.get $objects (local.get $args) (local.get $position)))
          (local.set $class (call $generic-argument-class (local.get $argument)))
          (br_if $miss (ref.is_null (local.get $class)))
          (if (local.get $check)
            (then
              (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
              (br_if $miss (i32.eqz (ref.eq (local.get $class) (call $car (local.get $key)))))
              (local.set $key (call $cdr (local.get $key))))
            (else (local.set $key (call $cons (local.get $class) (local.get $key)))))
          (if (i32.eq (local.get $flags) (i32.const 3))
            (then
              (if (local.get $check)
                (then
                  (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
                  (local.set $specializer (call $car (local.get $key)))
                  (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $eqls))))
                  ;; A bank probe has no preceding hash lookup. Recompute
                  ;; the first match against the entire live profile.
                  (call $generic-project-specializer (call $car (local.get $eqls)) (local.get $argument))
                  (local.set $ok)
                  (br_if $miss (i32.eqz (ref.eq (local.get $specializer))))
                  (br_if $miss (i32.eqz (local.get $ok)))
                  (local.set $key (call $cdr (local.get $key))))
                (else
                  (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $eqls))))
                  (local.set $specializer (call $dispatch-eql-key (local.get $argument) (call $car (local.get $eqls))))
                  (local.set $key (call $cons (local.get $specializer) (local.get $key)))))))))
      (local.set $profile (call $cdr (local.get $profile)))
      (if (ref.test (ref $cons) (local.get $eqls)) (then (local.set $eqls (call $cdr (local.get $eqls)))))
      (local.set $position (i32.add (local.get $position) (i32.const 1)))
      (if (i32.eqz (i32.and (local.get $position) (i32.const 31)))
        (then (if (local.get $check)
          (then (br_if $miss (i32.eqz (call $generic-index-continue-p))))
          (else (call $thread-checkpoint)))))
      (br $position)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $generic-wide-row
    (($gf :nullable-object) ($recent (ref $objects)) ($args (ref $objects)) ($activation :nullable-object))
    ((ref null $objects))
  (:locals ($table :nullable-object) ($row (ref $objects)) ($item :nullable-object)
           ($profile :nullable-object) ($eqls :nullable-object) ($mode i32) ($count i32) ($required i32) ($plan :nullable-object) ($params :nullable-object) ($history :nullable-object)
           ($version :nullable-object) ($key :nullable-object) ($ok i32) ($poll i64))
  #@(block $miss
    (local.set $table (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
    (br_if $miss (ref.is_null (local.get $table)))
    (local.set $mode (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*)))))
    (br_if $miss (i32.and (i32.ne (local.get $mode) (i32.const 0)) (i32.eqz (i32.and (local.get $mode) (i32.const 3840)))))
    (local.set $history (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))
    (local.set $version (global.get $generic-dispatch-version))
    (local.set $poll (global.get $poll-epoch-base))
    (local.set $params ,(wat-generic-property '$gf :lambda-list))
    (drop (call $check-generic-arity (local.get $params) (local.get $activation)))
    (local.set $profile ,(wat-generic-property '$gf :dispatch-profile))
    (local.set $eqls ,(wat-generic-property '$gf :eql-dispatch-profile))
    (call $generic-wide-projection (local.get $profile) (local.get $eqls)
      (local.get $args) (ref.null eq) (i32.const 0))
    (local.set $ok) (local.set $key)
    (br_if $miss (i32.eqz (local.get $ok)))
    (call $strong-hash-lookup (local.get $key) (ref.cast (ref $hash-table) (local.get $table)) (ref.null eq))
    (drop) (local.set $item)
    (local.set $item (call $car (local.get $item)))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $item))))
    (local.set $row (ref.cast (ref $objects) (local.get $item)))
    (br_if $miss (ref.is_null (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*))))
    (br_if $miss (i32.eqz (call $generic-index-current-p (local.get $gf) (local.get $recent)
      (local.get $history) (local.get $version))))
    (br_if $miss (i32.eqz (ref.eq (local.get $table) (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))))
    (br_if $miss (i32.eqz (ref.eq (local.get $params) (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :lambda-list *generic-property-cache-keys*))))))))
    (br_if $miss (i32.eqz (ref.eq (local.get $profile) (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :dispatch-profile *generic-property-cache-keys*))))))))
    (br_if $miss (i32.eqz (ref.eq (local.get $version) (array.get $objects (local.get $row) (i32.const 0)))))
    (if (i32.and (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $row) (i32.const 3)))) (i32.const 4096))
      (then (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token) (array.get $objects (local.get $row) (i32.const 5)))))))
    (br_if $miss (i32.eqz (ref.eq (local.get $eqls) (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :eql-dispatch-profile *generic-property-cache-keys*))))))))
    (call $generic-wide-projection (local.get $profile) (local.get $eqls) (local.get $args)
      (array.get $objects (local.get $row) (i32.const 1)) (i32.const 1))
    (local.set $ok) (drop)
    (br_if $miss (i32.eqz (local.get $ok)))
    (if (i32.and (i32.eqz (local.get $mode)) (i32.and
          (i64.ne (local.get $poll) (i64.const ,+poll-epoch-exhausted+))
          (i64.eq (local.get $poll) (global.get $poll-epoch-base))))
      (then (call $generic-wide-record (local.get $recent) (local.get $history)
        (ref.cast (ref $hash-table) (local.get $table)) (local.get $row) (array.len (local.get $args)))))
    (if (i32.and (i32.ne (local.get $mode) (i32.const 0)) (ref.is_null (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*))))
      (then
        (local.set $count (array.len (local.get $args)))
        (local.set $required (i32.and (local.get $mode) (i32.const 7)))
        (block $ordinary
          (if (i32.eqz (call $generic-fixed-arity-p (local.get $params) (local.get $count)))
            (then (return (local.get $row))))
          (br_if $ordinary (i32.gt_u (local.get $required) (i32.const 3)))
          (br_if $ordinary (i32.ne (local.get $required) (local.get $count)))
          (local.set $plan (call $generic-fixed-plan (local.get $gf) (local.get $version)
            (call $car (call $cdr (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*))))
            (array.get $objects (local.get $row) (i32.const 2))
            (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $row) (i32.const 3)))) (local.get $required)
            (array.get $objects (local.get $row) (i32.const 5)) (local.get $args))))
        (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)
          (select (result (ref null eq)) (call $symbol (i32.const 1)) (local.get $plan) (ref.is_null (local.get $plan))))))
    (return (local.get $row)))
  #@(ref.null $objects))

;; %DISPATCH-KEY reserves zero for a wide profile and eight for no
;; required arguments. Validation and native method verification both
;; reconstruct that encoding from independently observed specializers.
(defun wat-generic-fixed-layout (count bits)
  `(select (i32.const 8) (i32.or (local.get ,bits) (local.get ,count))
           (i32.eqz (local.get ,count))))

;; The metadata primitive is callable independently of the library
;; publisher. Snapshot its three list spines before a hash operation can
;; yield. Only Lisp functions, opaque dispatch tokens and method objects
;; can enter the ordinary history through this interface.
(define-runtime-function $generic-history-entry (($entry :nullable-object) ($profile :nullable-object) ($current i32)) (:nullable-object)
  (:locals ($copy :nullable-object) ($key :nullable-object) ($mode i32) ($required i32)
           ($object :nullable-object) ($cell :nullable-object) ($methods :nullable-object)
           ($flags i32) ($count i32) ($bits i32) ($tokens i32))
  #@(block $invalid
    (br_if $invalid (i64.ne (call $checked-list-length (local.get $entry) (i32.const 1)) (i64.const 6)))
    (local.set $copy (call $copy-checked-spine (local.get $entry)))
    (local.set $cell (call $cdr (local.get $copy)))
    (local.set $key (call $car (local.get $cell)))
    (br_if $invalid (i64.gt_u (call $checked-list-length (local.get $key) (i32.const 1)) (i64.const 131072)))
    (local.set $key (call $copy-checked-spine (local.get $key)))
    (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $key))
    (local.set $cell (call $cdr (local.get $cell)))
    (local.set $object (call $car (local.get $cell)))
    (br_if $invalid (i32.ne (call $tag (local.get $object)) (i32.const 8)))
    (local.set $cell (call $cdr (local.get $cell)))
    (local.set $object (call $car (local.get $cell)))
    (br_if $invalid (i32.eqz (call $scalar-integer-p (local.get $object))))
    (br_if $invalid (i64.gt_u (call $scalar-integer-value (local.get $object)) (i64.const 8191)))
    (local.set $mode (i32.and (i32.wrap_i64 (call $scalar-integer-value (local.get $object))) (i32.const 4095)))
    (local.set $cell (call $cdr (local.get $cell)))
    (local.set $methods (call $car (local.get $cell)))
    (br_if $invalid (i64.le_s (call $checked-list-length (local.get $methods) (i32.const 1)) (i64.const 0)))
    (local.set $methods (call $copy-checked-spine (local.get $methods)))
    (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $methods))
    (block $methods-done (loop $method
      (br_if $methods-done (ref.is_null (local.get $methods)))
      (br_if $invalid (i32.ne (call $tag (call $car (local.get $methods))) (i32.const 23)))
      (local.set $methods (call $cdr (local.get $methods))) (br $method)))
    (if (i32.eqz (local.get $current)) (then (return (ref.null eq))))
    (block $profile-done (loop $position
      (br_if $profile-done (ref.is_null (local.get $profile)))
      (br_if $invalid (i32.ge_u (local.get $count) (i32.const 65536)))
      (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $profile))))
      (local.set $object (call $car (local.get $profile)))
      (br_if $invalid (i32.eqz (call $scalar-integer-p (local.get $object))))
      (br_if $invalid (i64.gt_u (call $scalar-integer-value (local.get $object)) (i64.const 3)))
      (local.set $flags (i32.wrap_i64 (call $scalar-integer-value (local.get $object))))
      (br_if $invalid (i32.eq (local.get $flags) (i32.const 2)))
      (if (local.get $flags)
        (then
          (local.set $tokens (i32.add (local.get $tokens) (i32.add (i32.const 1) (i32.eq (local.get $flags) (i32.const 3)))))
          (if (i32.lt_u (local.get $count) (i32.const 4))
            (then
              (local.set $bits (i32.or (local.get $bits) (i32.shl (i32.const 16) (local.get $count))))
              (if (i32.eq (local.get $flags) (i32.const 3))
                (then (local.set $bits (i32.or (local.get $bits) (i32.shl (i32.const 256) (local.get $count))))))))))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $profile (call $cdr (local.get $profile))) (br $position)))
    (local.set $required (select (i32.const 0) ,(wat-generic-fixed-layout '$count '$bits)
      (i32.gt_u (local.get $count) (i32.const 4))))
    (br_if $invalid (i32.ne (local.get $mode) (local.get $required)))
    (block $key-done (loop $component
      (br_if $key-done (ref.is_null (local.get $key)))
      (br_if $invalid (i32.eqz (local.get $tokens)))
      (local.set $object (call $car (local.get $key)))
      (if (i32.eqz (ref.is_null (local.get $object)))
        (then (br_if $invalid (i32.ne (call $tag (local.get $object)) (i32.const 23)))))
      (local.set $key (call $cdr (local.get $key)))
      (local.set $tokens (i32.sub (local.get $tokens) (i32.const 1))) (br $component)))
    (br_if $invalid (local.get $tokens))
    (return (local.get $copy)))
  #@(call $generic-dispatch-invalid (local.get $entry)
    ,(wat-text-literal "Expected a six-field dispatch entry with a callable target, method list and key matching the generic function's current profile."))
  #@(unreachable))

;; The normal publisher requests a prepend; the runtime constructs the new
;; cons on the live history. Other :CACHE writes clear the whole table.
;; Remove the submitted key first, including on an independently requested
;; duplicate prepend. An unrecognized projection discards the table.
(define-runtime-function $generic-prepend-history (($gf :nullable-object) ($entry :nullable-object)) (:nullable-object)
  (:locals ($info (ref $generic-state)) ($recent (ref null $objects)) ($history :nullable-object)
           ($version :nullable-object) ($token :nullable-object) ($slot-token :nullable-object) ($table :nullable-object)
           ($key :nullable-object) ($mode i32) ($slot-sensitive i32) ($ok i32) ($polled i32) ($cursor :nullable-object)
           ($row (ref null $objects)) ($selected :nullable-object) ($root :nullable-object) ($expected-token :nullable-object))
  #@(local.set $cursor (call $funcallable-state (local.get $gf)))
  (wat-fail-when #@(ref.is_null (local.get $cursor)) :malformed-form)
  #@(local.set $info (ref.cast (ref $generic-state) (local.get $cursor)))
  #@(local.set $root (struct.get $obj $b (local.get $info)))
  (wat-fail-when #@(i32.eqz (call $generic-property-topology-p (local.get $root))) :malformed-form)
  (wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $entry))) :malformed-form)
  #@(local.set $expected-token (call $car (local.get $entry)))
  #@(local.set $entry (call $cdr (local.get $entry)))
  #@(local.set $history (call $call-next-property (local.get $root) ,(clos-library-reference :cache)))
  #@(local.set $version (global.get $generic-dispatch-version))
  #@(local.set $token (call $call-next-property (local.get $root) ,(clos-library-reference :cache-token)))
  #@(local.set $slot-token (global.get $slot-access-token))
  #@(local.set $entry (call $generic-history-entry (local.get $entry)
    (call $call-next-property (local.get $root) ,(clos-library-reference :dispatch-profile))
    (i32.and (ref.eq (local.get $expected-token) (local.get $token))
      (ref.eq (local.get $version) (call $car (local.get $entry))))))
  #@(if (ref.is_null (local.get $entry)) (then (return (ref.null eq))))
  #@(if (i32.eqz (ref.eq (local.get $slot-token)
    (call $car (call $cdr (call $cdr (call $cdr (call $cdr (call $cdr (local.get $entry)))))))))
    (then (return (ref.null eq))))
  #@(local.set $recent (call $generic-checked-metadata-cache (local.get $info)))
  #@(block $reset
    (br_if $reset (global.get $debug-evaluating))
    (br_if $reset (ref.is_null (local.get $recent)))
    (local.set $mode (call $natural-count (call $car (call $cdr (call $cdr (call $cdr (local.get $entry)))))))
    (br_if $reset (i32.gt_u (local.get $mode) (i32.const 8191)))
    (local.set $slot-sensitive (i32.and (local.get $mode) (i32.const 4096)))
    (local.set $mode (i32.and (local.get $mode) (i32.const 4095)))
    (local.set $table (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))
    (if (ref.is_null (local.get $table))
      (then
        (br_if $reset (i32.and (i32.ne (local.get $mode) (i32.const 0)) (i32.eqz (i32.and (local.get $mode) (i32.const 3840)))))
        (array.set $objects (local.get $recent) (i32.const ,*generic-history-index*) (local.get $history)))
      (else
        (br_if $reset (i32.eqz (ref.eq (local.get $history)
          (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))))
        (br_if $reset (i32.ne (local.get $mode)
          (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*))))))))
    (if (i32.or (i32.eqz (local.get $mode)) (i32.ne (i32.and (local.get $mode) (i32.const 3840)) (i32.const 0)))
      (then
        (local.set $selected (call $car (call $cdr (call $cdr (local.get $entry)))))
        (br_if $reset (i32.eqz (ref.test (ref $obj) (local.get $selected))))
        (br_if $reset (i32.ne (call $tag (local.get $selected)) (i32.const 8)))
        (local.set $row (call $generic-index-reserve (ref.as_non_null (local.get $recent))
          (local.get $history) (local.get $entry) (local.get $mode)))
        (br_if $reset (ref.is_null (local.get $row)))
        (local.set $table (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*))))
      (else
        (call $generic-history-key (call $car (call $cdr (local.get $entry))) (local.get $mode))
        (local.set $ok) (local.set $key)
        (br_if $reset (i32.eqz (local.get $ok)))
        (call $generic-drop-bank (ref.as_non_null (local.get $recent)))
        (drop (call $strong-hash-remove (local.get $key) (ref.cast (ref $hash-table) (local.get $table))))))
    (local.set $polled (i32.const 1))
    (if (i32.eqz (call $generic-index-current-p (local.get $gf) (ref.as_non_null (local.get $recent))
      (local.get $history) (local.get $version))) (then (return (ref.null eq))))
    (if (i32.eqz (ref.eq (local.get $root) (struct.get $obj $b (local.get $info)))) (then (return (ref.null eq))))
    (if (i32.eqz (ref.eq (local.get $slot-token) (global.get $slot-access-token))) (then (return (ref.null eq))))
    (if (i32.eqz (ref.eq (local.get $token) (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :cache-token *generic-property-cache-keys*))))))) (then (return (ref.null eq))))
    (br_if $reset (i32.eqz (ref.eq (local.get $table)
      (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*)))))
    ;; A callback while editing the table could have re-populated the old history.
    (call $generic-drop-bank (ref.as_non_null (local.get $recent)))
    (local.set $history (call $cons (local.get $entry) (local.get $history)))
    (call $store-funcallable-property (local.get $info) ,(clos-library-reference :cache) (local.get $history))
    (array.set $objects (local.get $recent) (i32.const ,*generic-history-index*) (local.get $history))
    (if (i32.eqz (ref.is_null (local.get $row)))
      (then
        (array.set $objects (local.get $row) (i32.const 0) (local.get $version))
        (array.set $objects (local.get $row) (i32.const 2) (local.get $selected))
        (array.set $objects (local.get $row) (i32.const 3) (ref.i31 (i32.or (local.get $slot-sensitive) (local.get $mode))))
        (array.set $objects (local.get $row) (i32.const 5) (call $car (call $cdr (call $cdr (call $cdr (call $cdr (call $cdr (local.get $entry))))))))
        (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*) (ref.null eq))
        (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*) (local.get $entry))))
    (return (ref.null eq)))
  #@(if (i32.eqz (ref.eq (call $car (call $car (local.get $history))) (local.get $version)))
    (then (local.set $history (ref.null eq))))
  #@(drop (call $put-funcallable-property (local.get $info) (local.get $gf) ,(clos-library-reference :cache)
    (call $cons (local.get $entry) (local.get $history))))
  #@(call $bool (i32.eqz (local.get $polled))))

;; A completed standard-table lookup nominates one row for subsequent calls.
;; Validate its exact backing roots/version before using the private projection.
(define-runtime-function $generic-variable-remember (($plan (ref $generic-variable-plan))) ()
  (:locals ($table (ref $hash-table)))
  #@(local.set $table (struct.get $generic-variable-plan $table (local.get $plan)))
  #@(global.set $generic-variable-last (local.get $plan))
  #@(global.set $generic-variable-storage (struct.get $obj $c (local.get $table)))
  #@(global.set $generic-variable-source (struct.get $hash-table $hash-source (local.get $table)))
  #@(global.set $generic-variable-hash-epoch (struct.get $hash-table $hash-epoch (local.get $table)))
  #@(global.set $generic-variable-hash-version (struct.get $hash-table $hash-version (local.get $table))))

(define-runtime-function $generic-hinted-variable-plan
    (($gf :nullable-object) ($recent (ref $objects)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($plan (ref $generic-variable-plan))) ((ref null $generic-variable-plan))
  (:locals ($row (ref $objects)))
  ;; LAST is installed only after verifying the indexed plan. The caller
  ;; matched its immutable owner and key with these actual arguments.
  #@(block $miss
    (br_if $miss (i32.eqz (call $strong-hash-current-p (struct.get $generic-variable-plan $table (local.get $plan))
      (global.get $generic-variable-storage) (global.get $generic-variable-source)
      (global.get $generic-variable-hash-epoch) (global.get $generic-variable-hash-version))))
    (local.set $row (struct.get $generic-variable-plan $row (local.get $plan)))
    (br_if $miss (i32.eqz (ref.eq (local.get $plan)
      (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)))))
    (br_if $miss (i32.eqz (call $generic-index-eligible-p (local.get $gf) (local.get $recent)
      (global.get $generic-dispatch-version))))
    (br_if $miss (i32.eqz (call $generic-variable-plan-ready-p (local.get $recent) (local.get $row)
      (local.get $plan) (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
    ,(native-bounded-work-debit-wat '(i32.const 2))
    (return (local.get $plan)))
  #@(ref.null $generic-variable-plan))

;; Callers have checked the live table, complete key and published history.
;; Keep the count mask separate from the forward key used by EQL and wide
;; rows. A semantic write, including a new lambda list, detaches the index.
(define-runtime-function $generic-row-program
    (($recent (ref $objects)) ($row (ref $objects)) ($layout i32) ($count i32))
    ((ref null $direct-function))
  (:locals ($effective :nullable-object) ($entry (ref $direct-function)) ($value :nullable-object)
           ($counts i32) ($bit i32) ($arity i32))
  #@(block $miss
    (br_if $miss (i32.ge_u (local.get $count) (i32.const 31)))
    ;; Exact layout excludes slot-sensitive rows and wide profiles.
    (br_if $miss (i32.eqz (ref.eq (ref.i31 (local.get $layout))
      (array.get $objects (local.get $row) (i32.const 3)))))
    (br_if $miss (i32.eqz (ref.eq (global.get $generic-dispatch-version)
      (array.get $objects (local.get $row) (i32.const 0)))))
    (local.set $effective (array.get $objects (local.get $row) (i32.const 2)))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $effective))))
    (local.set $entry (ref.cast (ref $direct-function) (local.get $effective)))
    (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $entry)) (i32.const 63)) (i32.const 8)))
    (br_if $miss (struct.get $obj $n (local.get $entry)))
    (br_if $miss (i32.eqz ,(wat-method-program-p '(struct.get $direct-function $mode (local.get $entry)))))
    (local.set $bit (i32.shl (i32.const 1) (local.get $count)))
    (local.set $value (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)))
    (if (ref.test (ref i31) (local.get $value))
      (then
        (local.set $counts (i31.get_u (ref.cast (ref i31) (local.get $value))))
        (if (i32.and (local.get $counts) (local.get $bit)) (then (return (local.get $entry))))))
    (local.set $arity (call $generic-variable-arity-ready-p
      (call $car (array.get $objects (local.get $recent)
        (i32.const ,(1+ (position :lambda-list *generic-property-cache-keys*)))))
      (i32.and (local.get $layout) (i32.const 7)) (local.get $count)))
    (br_if $miss (i32.eqz (local.get $arity)))
    ;; A short variable-arity tuple can acquire a checked scalar plan
    ;; unless it names a sequence. Each step retains its own binder.
    (if (i32.and (i32.eq (local.get $arity) (i32.const 1)) (i32.le_u (local.get $count) (i32.const 4)))
      (then (br_if $miss (i32.and (i32.ne (struct.get $direct-function $mode (local.get $entry)) (i32.const 25))
        (i32.eqz (call $generic-single-class-key-p (local.get $layout)))))))
    (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-counts-index*)
      (ref.i31 (i32.or (local.get $counts) (local.get $bit))))
    (return (local.get $entry)))
  #@(ref.null $direct-function))

(define-runtime-function $generic-variable-effective
    (($gf :nullable-object) ($recent (ref $objects)) ($row (ref $objects)) ($version :nullable-object) ($count i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
     ($observation :nullable-object) ($layout i32)) (:nullable-object i32)
  (:locals ($mode i32) ($entry :nullable-object) ($selected :nullable-object) ($plan :nullable-object)
           ($params :nullable-object) ($poll i64) ($arity i32) ($owned (ref $generic-variable-plan)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (local.get $version)
      (array.get $objects (local.get $row) (i32.const 0)))))
    (local.set $mode (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $row) (i32.const 3)))))
    (if (i32.and (local.get $mode) (i32.const 4096))
      (then (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token)
        (array.get $objects (local.get $row) (i32.const 5)))))))
    (br_if $miss (i32.lt_u (local.get $count) (i32.and (local.get $mode) (i32.const 7))))
    (local.set $entry (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*)))
    (br_if $miss (i32.eqz (call $generic-observed-key-p (call $car (call $cdr (local.get $entry)))
      (local.get $mode) (local.get $observation) (local.get $layout) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
    (local.set $plan (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)))
    (local.set $selected (array.get $objects (local.get $row) (i32.const 2)))
    (block $prepared
      (br_if $prepared (i32.eqz (ref.is_null (local.get $plan))))
      (br_if $prepared (i32.gt_u (local.get $count) (i32.const 4)))
      (br_if $prepared (i32.eqz (ref.is_null (global.get $thread-pending))))
      (local.set $params (call $car (array.get $objects (local.get $recent)
        (i32.const ,(1+ (position :lambda-list *generic-property-cache-keys*))))))
      (local.set $arity (call $generic-variable-arity-ready-p (local.get $params)
        (i32.and (local.get $mode) (i32.const 7)) (local.get $count)))
      (br_if $prepared (i32.ne (local.get $arity) (i32.const 1)))
      (local.set $poll (global.get $poll-epoch-base))
      (local.set $plan (call $generic-variable-plan (local.get $gf) (local.get $selected) (local.get $mode)
        (call $generic-recent-small-packet (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))
        (local.get $params) (local.get $recent) (local.get $row)))
      (br_if $miss (i64.ne (local.get $poll) (global.get $poll-epoch-base)))
      (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)
        (select (result (ref null eq)) (call $symbol (i32.const 1)) (local.get $plan) (ref.is_null (local.get $plan)))))
    (block $public
      (br_if $public (i32.eqz (ref.test (ref $generic-variable-plan) (local.get $plan))))
      (local.set $owned (ref.cast (ref $generic-variable-plan) (local.get $plan)))
      ;; A value obtained from the row needs the runtime's registration for
      ;; this exact plan and both endpoints of its owner/row relation.
      (br_if $public (i32.eqz (call $runtime-owner-p (global.get $generic-variable-owners)
        (struct.get $generic-variable-plan $slot (local.get $owned)) (local.get $owned))))
      (br_if $public (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-variable-plan $owner (local.get $owned)))))
      (br_if $public (i32.eqz (ref.eq (local.get $row) (struct.get $generic-variable-plan $row (local.get $owned)))))
      (br_if $public (i32.eqz (call $generic-observed-key-p (struct.get $generic-variable-plan $key (local.get $owned))
        (struct.get $generic-variable-plan $mode (local.get $owned)) (local.get $observation) (local.get $layout)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
      (br_if $public (i32.eqz (call $generic-variable-plan-ready-p (local.get $recent) (local.get $row)
        (local.get $owned) (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
      ;; No selected private worker crosses a servicing checkpoint.
      (if (global.get $thread-active)
        (then (br_if $miss (i32.eqz (call $generic-index-continue-p)))))
      (call $generic-variable-remember (local.get $owned))
      (return (local.get $owned) (i32.const 0)))
    (if (i32.eqz (local.get $arity))
      (then (br_if $miss (i32.eqz (call $generic-variable-arity-ready-p
        (call $car (array.get $objects (local.get $recent)
          (i32.const ,(1+ (position :lambda-list *generic-property-cache-keys*)))))
        (i32.and (local.get $mode) (i32.const 7)) (local.get $count))))))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $selected))))
    (return (local.get $selected) (i32.const 0)))
  #@(ref.null eq) #@(i32.const 0))

;; Use the private owner at most once per selection. Its caller checked
;; the immutable header tag at publication. The function code stays live.
;; Packet callers retain the complete owned packet for the effective call.
;; VALIDATE 1 allows one metadata refresh. Checked primary and packet
;; entries can request status 2. A refresh cancels that privilege.
(define-runtime-function $generic-recent-plan-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($validate i32) ($packet (ref null $objects)) ($tail i32))
    (:nullable-object i32)
  (:locals ($hit (ref null $generic-hit)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.and (ref.is_null (local.get $packet))
      (i32.gt_u (local.get $count) (i32.const 4))))
    (block $cold
      (br_if $cold (i32.eqz (ref.test (ref $obj) (local.get $gf))))
      (br_if $cold (i32.ne (struct.get $obj $n (ref.cast (ref $obj) (local.get $gf))) (i32.const 2147483645)))
      (local.set $hit (call $generic-owned-program (ref.cast (ref $obj) (local.get $gf))
        (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $tail))))
    (return_call $generic-resolve-program (local.get $hit) (local.get $gf) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      (local.get $validate) (local.get $packet) (local.get $tail)))
  #@(ref.null eq) #@(i32.const 0))

;; Commit the selected public program or resume checked dispatch. A due
;; service leaves the debit to the ordinary lookup, discarding the private
;; observation. No admission can be transferred across that service.
(define-runtime-function $generic-resolve-program
    (($hit (ref null $generic-hit)) ($gf :nullable-object) ($count i32) ($a :nullable-object)
     ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
     ($validate i32) ($packet (ref null $objects)) ($tail i32)) (:nullable-object i32)
  (:locals ($recent (ref $objects)) ($history :nullable-object) ($bank (ref $generic-bank))
           ($program (ref $direct-function)))
  #@(if (i32.eqz (ref.is_null (local.get $hit)))
    (then
      (block $miss
        ,(native-bounded-work-debit-wat '(i32.const 1))
        (local.set $program (struct.get $generic-hit $program (local.get $hit)))
        (if (struct.get $generic-hit $counts (local.get $hit))
          (then (return (local.get $program) (i32.and (local.get $validate) (i32.const 2)))))
        (return_call $generic-accessor-hit (local.get $gf) (local.get $program)
          (local.get $count) (local.get $a) (local.get $b) (local.get $tail)
          (struct.get $generic-hit $dense (local.get $hit))))
      (local.set $validate (i32.const 0))))
  #@(block $miss
    (local.set $recent (block $prepared (result (ref $objects))
      (loop $observe
        (block $unchecked
          ;; The stamp certifies the current owned metadata spine. A checked
          ;; miss never scans rows before validation or reuses pre-poll roots.
          (br $prepared
            (br_on_null $unchecked
              (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf))))))
        ;; Packet misses already refresh metadata at GENERIC-APPLY-LIVE.
        (br_if $miss (i32.eqz (local.get $validate)))
        (br_if $miss (i32.eqz (ref.is_null (local.get $packet))))
        (drop (call $generic-dispatch-metadata-value (call $int (i32.const 2))
          (local.get $gf) (ref.null eq)))
        (br_if $miss (global.get $debug-evaluating))
        (local.set $validate (i32.const 0))
        (br $observe))
      (unreachable)))
    ,(generic-checked-history-wat '$miss)
    (local.set $validate (i32.and (local.get $validate) (i32.const 2)))
    (block $unpublished
      (br_if $unpublished (ref.is_null (array.get $objects (local.get $recent) (i32.const ,*generic-bank-index*))))
      (local.set $bank (br_on_null $unpublished (call $generic-bank-current (local.get $recent) (local.get $history))))
      (return_call $generic-wide-hit (local.get $gf) (local.get $bank) (local.get $packet) (local.get $validate)))
    (return_call $generic-history-lookup (local.get $gf) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      (local.get $validate) (local.get $tail) (local.get $recent) (local.get $history)))
  #@(ref.null eq) #@(i32.const 0))

;; Only a caller that passed entry without service may request status 2
;; on a short lookup. A full table search cancels that privilege.
(define-runtime-function $generic-history-lookup
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($validate i32) ($tail i32)
     ($recent (ref $objects)) ($history :nullable-object))
    (:nullable-object i32)
  (:locals ($plan (ref $generic-fixed-plan)) ($plan-object :nullable-object)
           ($row (ref null $objects)) ($accessor (ref $direct-function)) ($value :nullable-object) ($receiver :nullable-object)
           ($version :nullable-object) ($program (ref $direct-function))
           ($method (ref null $obj)) ($body (ref null $native-function))
           ($expected :nullable-object) ($observed-class :nullable-object) ($specializer (ref null $obj))
           ($required i32) ($layout i32) ($tuple-layout i32) ($full-lookup i32) ($observation :nullable-object) ($poll i64) ($hint (ref $generic-variable-plan))
           ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object))
  #@(block $miss
    (block $looked-up
      (block $full
        ;; Reader and writer layouts constrain just their receiver. Reuse its
        ;; exact class for dispatch and for the selected accessor below.
        (block $other-layout
          (br_if $other-layout (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 1)))
          ;; 17 selects the first operand at arity one, 34 the second at arity two.
          (local.set $layout (i32.mul (local.get $count) (i32.const 17)))
          (br_if $other-layout (i32.eqz (ref.eq (array.get $objects (local.get $recent)
            (i32.const ,*generic-layout-index*)) (ref.i31 (local.get $layout)))))
          (local.set $receiver (select (result (ref null eq)) (local.get $a) (local.get $b)
            (i32.eq (local.get $count) (i32.const 1))))
          (br_if $other-layout (i32.eqz (ref.test (ref $obj) (local.get $receiver))))
          (br_if $other-layout (i32.ne (i32.and (struct.get $obj $tag
            (ref.cast (ref $obj) (local.get $receiver))) (i32.const 63)) (i32.const 23)))
          (local.set $observation (br_on_null $other-layout (struct.get $obj $a (ref.cast (ref $obj) (local.get $receiver)))))
          (if (i32.eq (local.get $count) (i32.const 1))
            (then (local.set $ca (local.get $observation))) (else (local.set $cb (local.get $observation))))
          (local.set $row (call $generic-class-index-row (local.get $recent) (local.get $observation)))
          (br_if $looked-up (i32.eqz (ref.is_null (local.get $row))))
          (br $full))
        (block $projected
          (block $ordinary
            (local.set $plan-object (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*)))
            (br_if $ordinary (i32.eqz (ref.test (ref i31) (local.get $plan-object))))
            (local.set $layout (i31.get_u (ref.cast (ref i31) (local.get $plan-object))))
            (br_if $ordinary (i32.gt_u (local.get $layout) (i32.const 255)))
            (br_if $ordinary (i32.eqz (i32.and (local.get $layout) (i32.const 240))))
            (br_if $ordinary (i32.lt_u (local.get $count) (i32.and (local.get $layout) (i32.const 7))))
            ,@(loop for arg in '($a $b $c $d) for axis in '($ca $cb $cc $cd) for bit in '(16 32 64 128) collect
                `(if (i32.and (local.get $layout) (i32.const ,bit))
                   (then (local.set ,axis (br_on_null $ordinary (call $generic-argument-class (local.get ,arg)))))))
            (br $projected))
          (local.set $layout (i32.const 0)))
        (block $no-hint
          (br_if $no-hint (call $generic-single-class-key-p (local.get $layout)))
          (local.set $hint (br_on_null $no-hint (global.get $generic-variable-last)))
          (br_if $no-hint (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-variable-plan $owner (local.get $hint)))))
          (local.set $expected (struct.get $generic-variable-plan $key (local.get $hint)))
          (local.set $required (struct.get $generic-variable-plan $mode (local.get $hint)))
          (if (local.get $layout)
            (then
              (br_if $no-hint (i32.ne (local.get $layout) (i32.and (local.get $required) (i32.const 4095))))
              (br_if $no-hint (i32.eqz (call $generic-class-key-p (local.get $expected)
                (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd)))))
            (else
              (br_if $no-hint (i32.eqz (call $generic-recent-key-ready-p (local.get $expected) (local.get $required)
                (ref.null $objects) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))))
          ;; Preserve the observed layout in PLAN-OBJECT if the hint fails.
          (local.set $value (call $generic-hinted-variable-plan (local.get $gf) (local.get $recent) (local.get $count)
            (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $hint)))
          (if (i32.eqz (ref.is_null (local.get $value))) (then (return (local.get $value) (i32.const 0)))))
        (if (i32.eqz (local.get $layout))
          (then
            (br_if $full (i32.eqz (ref.test (ref i31) (local.get $plan-object))))
            (local.set $required (i31.get_u (ref.cast (ref i31) (local.get $plan-object))))
            (br_if $full (i32.eqz (i32.and (local.get $required) (i32.const 3840))))
            ;; Distinct EQL numbers can require ordinary fixed-plan
            ;; preparation for a native tail transfer.
            (br_if $full (i32.and (local.get $tail)
              (i32.and (i32.le_u (local.get $count) (i32.const 3))
                (i32.eq (local.get $count) (i32.and (local.get $required) (i32.const 7))))))
            (call $generic-eql-projected-lookup (local.get $recent) (local.get $required) (local.get $count)
              (local.get $a) (local.get $b) (local.get $c) (local.get $d))
            (local.set $observation) (local.set $row)
            (br_if $full (ref.is_null (local.get $row)))
            (local.set $tuple-layout (local.get $required))
            (br $looked-up)))
          (block $multiple
            (br_if $multiple (i32.ne (i32.popcnt (i32.and (local.get $layout) (i32.const 240))) (i32.const 1)))
            (local.set $observation (block $axis (result (ref null eq))
              (br_on_non_null $axis (local.get $ca)) (br_on_non_null $axis (local.get $cb))
              (br_on_non_null $axis (local.get $cc)) (local.get $cd)))
            (local.set $row (call $generic-class-index-row (local.get $recent) (local.get $observation)))
            (br_if $looked-up (i32.eqz (ref.is_null (local.get $row))))
            (br $full))
          (call $generic-projected-lookup (local.get $recent)
            (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd)
            (local.get $layout) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq))
          (local.set $observation) (local.set $row)
          (br_if $looked-up (i32.eqz (ref.is_null (local.get $row)))))
      ;; All short projections, including EQL, decline before a checkpoint
      ;; could service work. The full lookup can poll. Keep that distinction
      ;; even when both paths produce a whole tuple.
      (local.set $full-lookup (i32.const 1))
      ;; A serviced checkpoint discards the original dispatch selection.
      (local.set $layout (i32.const 0))
      (local.set $observation (ref.null eq))
      (br_if $miss (i32.eqz (ref.is_null (global.get $thread-pending))))
      (local.set $poll (global.get $poll-epoch-base))
      (br_if $miss (i64.eq (local.get $poll) (i64.const ,+poll-epoch-exhausted+)))
      (call $generic-index-lookup (local.get $recent) (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))
      (local.set $observed-class) (local.set $row (br_on_null $miss))
      (br_if $miss (i64.ne (local.get $poll) (global.get $poll-epoch-base)))
      ;; The EQL table observes a whole key, distinct from a single class.
      (if (ref.test (ref $cons) (local.get $observed-class))
        (then
          (local.set $tuple-layout (i31.get_u (ref.cast (ref i31)
            (array.get $objects (local.get $recent) (i32.const ,*generic-layout-index*)))))
          (br_if $miss (i32.eqz (i32.and (local.get $tuple-layout) (i32.const 3840))))
          (local.set $observation (local.get $observed-class))
          (local.set $observed-class (ref.null eq)))))
    (local.set $version (global.get $generic-dispatch-version))
    (br_if $miss (i32.eqz (if (result i32) (i32.and (local.get $full-lookup) (ref.is_null (local.get $observed-class)))
      (then (call $generic-index-current-p (local.get $gf) (local.get $recent)
        (local.get $history) (local.get $version)))
      (else (call $generic-index-eligible-p (local.get $gf) (local.get $recent) (local.get $version))))))
    (block $general
      ;; A tail caller needs the row's checked worker plan so it can replace
      ;; its frame. Invoking the public program would retain a Wasm frame.
      (br_if $general (local.get $tail))
      (br_if $general (ref.eq (array.get $objects (local.get $row) (i32.const 3))
        (ref.i31 (i32.or (local.get $layout) (i32.const 4096)))))
      (br_if $general (i32.eqz (i32.or (local.get $layout) (local.get $tuple-layout))))
      (local.set $program (br_on_null $general (call $generic-row-program (local.get $recent)
        (ref.as_non_null (local.get $row)) (i32.or (local.get $layout) (local.get $tuple-layout))
        (local.get $count))))
      (if (i32.eqz (local.get $full-lookup))
        (then (call $generic-bank-record (local.get $gf) (local.get $recent) (local.get $history)
          (i32.or (local.get $layout) (local.get $tuple-layout)) (local.get $observation) (ref.as_non_null (local.get $row))
          (local.get $program))))
      (return (local.get $program) (select (i32.const 2) (i32.const 0)
          (i32.and (i32.eq (local.get $validate) (i32.const 2)) (i32.eqz (local.get $full-lookup))))))
    (block $row-miss
        (local.set $plan-object (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)))
        (if (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $plan-object)))
          (then
            (return_call $generic-variable-effective (local.get $gf) (local.get $recent) (ref.as_non_null (local.get $row))
              (local.get $version) (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)
              (local.get $observation) (i32.or (local.get $layout) (local.get $tuple-layout)))))
        (local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $plan-object)))
        (br_if $row-miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $epoch (local.get $plan))
          (local.get $version))))
        (local.set $required (struct.get $generic-fixed-plan $count (local.get $plan)))
        (br_if $row-miss (i32.ne (local.get $required) (local.get $count)))
        (if (struct.get $generic-fixed-plan $slot-sensitive (local.get $plan))
          (then
            (br_if $row-miss (i32.eqz (ref.eq (global.get $slot-access-token)
              (struct.get $generic-fixed-plan $slot-token (local.get $plan)))))
            ;; The occupied EQ row supplies the only constrained class. The
            ;; checked fixed plan supplies arity and the identical public entry.
            (block $ordinary
              (br_if $ordinary (i32.eqz (i32.or (i32.eq (local.get $layout) (i32.const 17))
                (i32.eq (local.get $layout) (i32.const 34)))))
              (br_if $ordinary (i32.ne (local.get $count) (i32.and (local.get $layout) (i32.const 7))))
              (br_if $ordinary (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 3))
                (ref.i31 (i32.or (local.get $layout) (i32.const 4096))))))
              (br_if $ordinary (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 0)) (local.get $version))))
              (br_if $ordinary (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 5)) (global.get $slot-access-token))))
              (br_if $ordinary (i32.eqz (ref.is_null (struct.get $generic-fixed-plan $method (local.get $plan)))))
              (br_if $ordinary (i32.eqz (ref.eq (local.get $observation) (select (result (ref null eq))
                (struct.get $generic-fixed-plan $class-a (local.get $plan)) (struct.get $generic-fixed-plan $class-b (local.get $plan))
                (i32.eq (local.get $count) (i32.const 1))))))
              (local.set $accessor (struct.get $generic-fixed-plan $selected (local.get $plan)))
              (br_if $ordinary (i32.eqz (ref.eq (array.get $objects (local.get $row) (i32.const 2)) (local.get $accessor))))
              (br_if $ordinary (i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $accessor)) (local.get $gf))))
              (br_if $ordinary (struct.get $obj $n (local.get $accessor)))
              (br_if $ordinary (i32.ne (struct.get $direct-function $mode (local.get $accessor))
                (i32.add (i32.const 14) (local.get $count))))
              (if (i32.ne ,(wat-header-kind '(local.get $accessor)) (i32.const 8))
                (then (return (local.get $accessor) (i32.const 0))))
              ;; Only a nonservicing EQ lookup supplies this exact layout
              ;; and observation. Record the row before a possible store.
              (call $generic-bank-record (local.get $gf) (local.get $recent) (local.get $history)
                (local.get $layout) (local.get $observation) (ref.as_non_null (local.get $row)) (local.get $accessor))
              (array.set $digits (global.get $generic-accessor-hints)
                ,(generic-accessor-hint-wat '(ref.cast (ref $obj) (local.get $gf)))
                (struct.get $obj $tag (ref.cast (ref $obj) (local.get $gf))))
              (return_call $generic-accessor-hit (local.get $gf) (local.get $accessor)
                (local.get $count) (local.get $a) (local.get $b) (local.get $tail) (ref.null $dense-accessor)))))
        ,@(loop for (operand axis class-field eql-field)
                  in '(($c $cc $class-c $eql-c) ($b $cb $class-b $eql-b) ($a $ca $class-a $eql-a))
                collect
                `(block $position-done
                   (local.set $expected (struct.get $generic-fixed-plan ,class-field (local.get $plan)))
                   (if (local.get $layout)
                     (then
                       (br_if $row-miss (i32.eqz (ref.eq (local.get $expected) (local.get ,axis))))
                       (br_if $row-miss (i32.eqz (ref.is_null (struct.get $generic-fixed-plan ,eql-field (local.get $plan)))))
                       (br $position-done)))
                   (br_if $position-done (ref.is_null (local.get $expected)))
                   (local.set $specializer (struct.get $generic-fixed-plan ,eql-field (local.get $plan)))
                   (if (i32.eqz (ref.is_null (local.get $specializer)))
                     (then (br_if $row-miss (i32.eqz (i32.eq (call $generic-specializer-eql
                       (ref.as_non_null (local.get $specializer)) (local.get ,operand)) (i32.const 1))))))
                   (br_if $row-miss (i32.eqz (ref.eq (local.get $expected)
                     (if (result (ref null eq)) (ref.is_null (local.get $observed-class))
                       (then (call $dispatch-class-known (local.get ,operand)))
                       (else (local.get $observed-class))))))))
        ,(generic-fixed-target-current-wat '$row-miss)
        (if (ref.is_null (local.get $method))
          (then (return (struct.get $generic-fixed-plan $selected (local.get $plan)) (i32.const 0))))
        (return (local.get $plan) (i32.const 0))))
  #@(ref.null eq) #@(i32.const 0))

;; A full-value caller can consume a completed accessor here or transfer
;; directly to the selected method. Only a miss resumes ordinary dispatch.
;; Keep selection and commitment together, without a callback or checkpoint.
(defun generic-recent-transfer-wat (name &key unary (validate '(i32.const 0)))
  (let ((args `((local.get ,name)
                ,(if unary '(i32.const 1) '(local.get $count)) (local.get $a)
                ,@(if unary '((ref.null eq) (ref.null eq) (ref.null eq))
                      '((local.get $b) (local.get $c) (local.get $d))))))
    (runtime-wat-sequence
      #@(call $generic-recent-plan-ready ,@args ,validate (ref.null $objects) (i32.const 0))
      #@(local.set $hit) #@(local.set $result)
      #@(if (local.get $hit) (then (return (local.get $result))))
      #@(if (i32.eqz (ref.is_null (local.get $result)))
        (then (return_call $generic-recent-invoke-ready ,@args (local.get $result)))))))

(define-runtime-function $generic-recent-call-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($validate i32)) (:nullable-object i32)
  (:locals ($selected :nullable-object) ($done i32))
  #@(call $generic-recent-plan-ready (local.get $gf) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $validate) (ref.null $objects) (i32.const 0))
  #@(local.set $done) #@(local.set $selected)
  #@(if (local.get $done) (then (return (local.get $selected) (i32.const 1))))
  #@(if (ref.is_null (local.get $selected)) (then (return (ref.null eq) (i32.const 0))))
  #@(call $generic-recent-invoke-ready (local.get $gf) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $selected))
  #@(i32.const 1))

(define-runtime-function $generic-recent-small-packet
    (($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) ((ref $objects))
  #@(if (i32.eq (local.get $count) (i32.const 1))
    (then (return (array.new_fixed $objects 1 (local.get $a)))))
  #@(if (i32.eq (local.get $count) (i32.const 2))
    (then (return (array.new_fixed $objects 2 (local.get $a) (local.get $b)))))
  #@(if (i32.eq (local.get $count) (i32.const 4))
    (then (return (array.new_fixed $objects 4 (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(if (local.get $count)
    (then (return (array.new_fixed $objects 3 (local.get $a) (local.get $b) (local.get $c)))))
  #@(array.new_fixed $objects 0))

;; Execute a committed plan without repeating the lookup or polling.
(define-runtime-function $generic-recent-invoke-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($selected :nullable-object)) (:nullable-object)
  (:locals ($plan (ref $generic-fixed-plan)) ($body (ref null $native-function)) ($context :nullable-object)
           ($function (ref $direct-function)))
  #@(if (ref.test (ref $generic-variable-plan) (local.get $selected))
    (then (return_call $generic-variable-invoke (local.get $gf)
      (ref.cast (ref $generic-variable-plan) (local.get $selected)) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
  #@(if (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $selected)))
    (then
      (block $public
        (br_if $public (i32.eqz (ref.test (ref $direct-function) (local.get $selected))))
        (local.set $function (ref.cast (ref $direct-function) (local.get $selected)))
        (br_if $public (struct.get $obj $n (local.get $function)))
        (br_if $public (i32.eqz ,(wat-method-program-p '(struct.get $direct-function $mode (local.get $function)))))
        (return_call $generic-class-invoke (local.get $function) (local.get $count) (local.get $a)
          (local.get $b) (local.get $c) (local.get $d) (ref.null $objects)))
      (block $ordinary
        (local.set $function (br_on_null $ordinary
          (call $public-accessor-entry (local.get $selected) (local.get $count))))
        (return_call $public-accessor-apply (local.get $function) (local.get $a) (local.get $b)))
      (return_call $generic-public-effective (local.get $selected)
        (call $generic-recent-small-packet (local.get $count)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $selected)))
  #@(local.set $body (struct.get $generic-fixed-plan $body (local.get $plan)))
  #@(if (ref.is_null (local.get $body))
    (then
      (return_call $invoke-method (local.get $gf) (struct.get $generic-fixed-plan $method (local.get $plan))
        (struct.get $generic-fixed-plan $rest (local.get $plan))
        (call $generic-recent-small-packet (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))
        (struct.get $generic-fixed-plan $next (local.get $plan)) (i32.const 0))))
  #@(local.set $context (call $generic-recent-context (local.get $gf)
    (local.get $plan) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c)))
  #@(return_call $native-direct-full (ref.as_non_null (local.get $body)) (local.get $context)
      (local.get $a) (local.get $b) (local.get $c)))

;; Both the ordinary and tail callers enter the live positional worker.
;; The separate shared packet entry interprets its own argument usage mask.
(define-runtime-function $generic-recent-context
    (($gf :nullable-object) ($plan (ref $generic-fixed-plan))
     ($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object)) (:nullable-object)
  #@(if (i32.eqz (call $method-needs-context-p (struct.get $generic-fixed-plan $body (local.get $plan))
         (ref.null $native-scalar-function) (local.get $count)))
    (then (return (ref.null eq))))
  #@(struct.new $method-context (call $allocate-object-tag (i32.const 53))
    (i32.const 0) (f64.const 0) (ref.null $digits) (local.get $gf)
    (struct.get $generic-fixed-plan $method (local.get $plan))
    (struct.get $generic-fixed-plan $rest (local.get $plan))
    (call $generic-recent-small-packet (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (ref.null eq))
    (struct.get $generic-fixed-plan $next (local.get $plan))))

;; A projection is private to the applicability operation. Metadata bridge
;; callers still supply checked objects and must never reach unchecked reads.
(define-runtime-function $generic-selection-projection-count (($tuple (ref $vector))) (i32)
  (:locals ($size i32))
  #@(local.set $size (call $vector-shape-length (local.get $tuple)))
  #@(if (i32.or (i32.gt_u (local.get $size) (i32.const 12))
        (i32.rem_u (local.get $size) (i32.const 3)))
    (then (return (i32.const -1))))
  #@(i32.div_u (local.get $size) (i32.const 3)))

(define-runtime-function $generic-selection-operands-current-p
    (($observation :nullable-object) ($args :nullable-object)) (i32)
  (:locals ($tuple (ref $vector)) ($count i32) ($index i32) ($object :nullable-object)
           ($cpl :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $observation))))
    (local.set $tuple (ref.cast (ref $vector) (local.get $observation)))
    (local.set $count (call $generic-selection-projection-count (local.get $tuple)))
    (br_if $miss (i32.lt_s (local.get $count) (i32.const 0)))
    (loop $compare
      (if (i32.eq (local.get $index) (local.get $count)) (then (return (i32.const 1))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $args))))
      (local.set $object (call $car (local.get $args)))
      (br_if $miss (i32.eqz (ref.eq (local.get $object) (array.get $vector (local.get $tuple) (local.get $index)))))
      (local.set $cpl (call $dispatch-ready-cpl (local.get $object)))
      (br_if $miss (ref.is_null (local.get $cpl)))
      (br_if $miss (i32.eqz (ref.eq (local.get $cpl)
        (array.get $vector (local.get $tuple) (i32.add (local.get $index) (local.get $count))))))
      (local.set $args (call $cdr (local.get $args)))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $compare)))
  #@(i32.const 0))

(define-runtime-function $generic-selection-current-p
    (($observation :nullable-object) ($state :nullable-object)) (i32)
  (:locals ($expected (ref $vector)) ($gf :nullable-object) ($info :nullable-object)
           ($root :nullable-object) ($field :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $state))))
    (local.set $expected (ref.cast (ref $vector) (local.get $state)))
    (br_if $miss (i32.ne (call $vector-shape-length (local.get $expected)) (i32.const 6)))
    (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token)
      (array.get $vector (local.get $expected) (i32.const 5)))))
    (br_if $miss (i32.eqz (ref.eq (global.get $generic-dispatch-version)
      (array.get $vector (local.get $expected) (i32.const 3)))))
    (local.set $gf (array.get $vector (local.get $expected) (i32.const 0)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $gf))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $gf))))
    (br_if $miss (i32.ne (call $tag (local.get $gf)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $gf)) (i32.const 2147483645)))
    (local.set $info (call $funcallable-state (local.get $gf)))
    (br_if $miss (i32.eqz (ref.test (ref $generic-state) (local.get $info))))
    (br_if $miss (i32.ne (call $tag (local.get $info)) (i32.const 23)))
    (br_if $miss (ref.is_null (call $generic-checked-metadata-cache (local.get $info))))
    (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
    (local.set $field (call $call-next-property-cell (local.get $root)
      ,(clos-library-reference :discriminating-function)))
    (br_if $miss (ref.is_null (local.get $field)))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $field))
      (array.get $vector (local.get $expected) (i32.const 2)))))
    (local.set $field (call $call-next-property-cell (local.get $root)
      ,(clos-library-reference :cache-token)))
    (br_if $miss (ref.is_null (local.get $field)))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $field))
      (array.get $vector (local.get $expected) (i32.const 4)))))
    (return (call $generic-selection-operands-current-p (local.get $observation)
      (array.get $vector (local.get $expected) (i32.const 1)))))
  #@(i32.const 0))

;; Compare a proposed cache key with the selector's original operand
;; projection. Reading current classes here would permit an ABA mutation to
;; associate a selection made for a different class with the old key.
(define-runtime-function $generic-selection-key-ready-p
    (($observation :nullable-object) ($key-mode :nullable-object)) (i32)
  (:locals ($tuple (ref $vector)) ($count i32) ($position i32) ($mode i32)
           ($key :nullable-object) ($item :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $observation))))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key-mode))))
    (local.set $item (call $cdr (local.get $key-mode)))
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $item))))
    (local.set $mode (i31.get_s (ref.cast (ref i31) (local.get $item))))
    (br_if $miss (i32.gt_u (local.get $mode) (i32.const 4095)))
    (local.set $tuple (ref.cast (ref $vector) (local.get $observation)))
    (local.set $count (call $generic-selection-projection-count (local.get $tuple)))
    (local.set $position (i32.and (local.get $mode) (i32.const 7)))
    (br_if $miss (i32.ne (local.get $count) (local.get $position)))
    (local.set $key (call $car (local.get $key-mode)))
    (loop $keys
      (if (i32.eqz (local.get $position)) (then (return (ref.is_null (local.get $key)))))
      (local.set $position (i32.sub (local.get $position) (i32.const 1)))
      (if (i32.and (local.get $mode) (i32.shl (i32.const 16) (local.get $position)))
        (then
          (if (i32.and (local.get $mode) (i32.shl (i32.const 256) (local.get $position)))
            (then
              (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
              (br_if $miss (i32.eqz (ref.eq (call $car (local.get $key))
                (array.get $vector (local.get $tuple)
                  (i32.add (i32.shl (local.get $count) (i32.const 1)) (local.get $position))))))
              (local.set $key (call $cdr (local.get $key)))))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
          (local.set $item (array.get $vector (local.get $tuple) (i32.add (local.get $count) (local.get $position))))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $item))))
          (br_if $miss (i32.eqz (ref.eq (call $car (local.get $item)) (call $car (local.get $key)))))
          (local.set $key (call $cdr (local.get $key)))))
      (br $keys)))
  #@(i32.const 0))

;; CPL scans are bounded by $dispatch-ready-cpl. Return -1 for a mismatch
;; and -2 for a specializer that requires the ordinary applicability path.
(define-runtime-function $generic-specializer-rank
    (($specializer :nullable-object) ($argument :nullable-object) ($cpl :nullable-object)) (i32)
  (:locals ($properties :nullable-object) ($cell :nullable-object) ($rank i32) ($tag i32))
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $specializer))) (then (return (i32.const -2))))
  #@(if (i32.ne (call $tag (local.get $specializer)) (i32.const 23)) (then (return (i32.const -2))))
  #@(local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $specializer))))
  #@(if (ref.is_null (call $call-next-property (local.get $properties) ,(clos-library-reference :class-metaobject)))
    (then
      (local.set $cell (call $named-class ,(clos-library-reference 'eql-specializer)))
      (if (ref.is_null (local.get $cell)) (then (return (i32.const -2))))
      (if (i32.eqz (ref.eq (call $dispatch-class-known (local.get $specializer)) (local.get $cell)))
        (then (return (i32.const -2))))
      (local.set $cell (call $generic-specializer-cell (local.get $properties)))
      (if (ref.is_null (local.get $cell)) (then (return (i32.const -2))))
      (local.set $cell (call $car (local.get $cell)))
      (if (i32.eqz (call $lisp-value-p (local.get $cell))) (then (return (i32.const -2))))
      (if (ref.eq (local.get $argument) (local.get $cell)) (then (return (i32.const 0))))
      (if ,(wat-i31-pair-p '$argument '$cell) (then (return (i32.const -1))))
      (local.set $tag (call $tag (local.get $argument)))
      (if (i32.ne (local.get $tag) (call $tag (local.get $cell))) (then (return (i32.const -1))))
      ;; Ratio and complex comparisons can traverse arbitrary-precision limbs.
      (if (i32.or (i32.eq (local.get $tag) (i32.const 2)) (i32.eq (local.get $tag) (i32.const 5)))
        (then (return (i32.const -2))))
      (return (select (i32.const 0) (i32.const -1) (call $eql-same-tag (local.get $argument) (local.get $cell) (local.get $tag))))))
  #@(local.set $rank (i32.const 1))
  #@(loop $classes
    (if (ref.is_null (local.get $cpl)) (then (return (i32.const -1))))
    (if (ref.eq (local.get $specializer) (call $car (local.get $cpl))) (then (return (local.get $rank))))
    (local.set $cpl (call $cdr (local.get $cpl)))
    (local.set $rank (i32.add (local.get $rank) (i32.const 1))) (br $classes))
  #@(i32.const -2))

;; A single native worker reads live method definitions and ranks the
;; applicable methods. No compilation, generated code, or retained selector
;; is required for an unobserved argument class.
(define-runtime-function $generic-native-methods
    (($gf :nullable-object) ($args :nullable-object) ($verification i32)) (:nullable-object)
  (:locals ($info :nullable-object) ($root :nullable-object) ($discriminator :nullable-object)
           ($methods :nullable-object) ($method :nullable-object) ($specs :nullable-object)
           ($order :nullable-object) ($required :nullable-object) ($scan :nullable-object)
           ($name :nullable-object) ($seen i32) ($shifts i32) ($count i32) ($size i32)
           ($tuple (ref $vector)) ($ranks (ref $objects)) ($hits i32)
           ($index i32) ($position i32) ($limit i32) ($offset i32) ($rank i32) ($score i32)
           ($argument :nullable-object) ($cpl :nullable-object) ($result :nullable-object)
           ($specializer :nullable-object) ($eql-key :nullable-object) ($layout i32) ($top :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $gf))))
    (br_if $miss (i32.ne (call $tag (local.get $gf)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $gf)) (i32.const 2147483645)))
    (local.set $info (call $funcallable-state (local.get $gf)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $info))))
    (br_if $miss (i32.ne (call $tag (local.get $info)) (i32.const 23)))
    (br_if $miss (ref.is_null (call $generic-checked-metadata-cache (local.get $info))))
    (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
    (local.set $discriminator (call $call-next-property (local.get $root) ,(clos-library-reference :discriminating-function)))
    (br_if $miss (i32.eqz (ref.test (ref $generic-discriminator) (local.get $discriminator))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-discriminator $owner
      (ref.cast (ref $generic-discriminator) (local.get $discriminator))) (local.get $gf))))
    (local.set $methods (call $call-next-property (local.get $root) ,(clos-library-reference :methods)))
    (local.set $scan (local.get $methods))
    (block $counted (loop $count-methods
      (br_if $counted (ref.is_null (local.get $scan)))
      ;; Verification also compares the continuation suffixes. Keep its
      ;; smaller bound independent of ordinary method ranking.
      (br_if $miss (i32.eq (local.get $size) (select (i32.const 32) (i32.const 128) (local.get $verification))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $size (i32.add (local.get $size) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan))) (br $count-methods)))
    (br_if $miss (i32.lt_u (local.get $size) (select (i32.const 1) (i32.const 2) (local.get $verification))))
    ;; Prepay one observation per eight methods for a large set. Each
    ;; method examines at most four bounded CPLs. Leave a due service to
    ;; ordinary selection, without carrying an earlier observation across it.
    (if (i32.gt_u (local.get $size) (i32.const 12))
      (then ,(native-bounded-work-debit-wat '(i32.shr_u (i32.add (local.get $size) (i32.const 7)) (i32.const 3)))))
    (local.set $order (call $call-next-property (local.get $root) ,(clos-library-reference :argument-precedence-order)))
    (local.set $count (call $call-next-small-list-count (local.get $order)))
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
    (local.set $required (call $call-next-property (local.get $root) ,(clos-library-reference :lambda-list)))
    ;; Map each required parameter to its lexicographic digit. Four
    ;; seven-bit ranks, including the leading EQL rank, fit in an i31.
    (local.set $index (local.get $count))
    (block $ordered (loop $precedence
      (br_if $ordered (i32.eqz (local.get $index)))
      (local.set $index (i32.sub (local.get $index) (i32.const 1)))
      (local.set $name (call $car (local.get $order)))
      (local.set $order (call $cdr (local.get $order)))
      (local.set $scan (local.get $required))
      (local.set $position (i32.const 0))
      (block $found (loop $find
        (br_if $miss (i32.eq (local.get $position) (local.get $count)))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
        (br_if $found (ref.eq (local.get $name) (call $car (local.get $scan))))
        (local.set $scan (call $cdr (local.get $scan)))
        (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $find)))
      (local.set $offset (i32.shl (i32.const 1) (local.get $position)))
      (br_if $miss (i32.and (local.get $seen) (local.get $offset)))
      (local.set $seen (i32.or (local.get $seen) (local.get $offset)))
      (local.set $shifts (i32.or (local.get $shifts)
        (i32.shl (i32.mul (local.get $index) (i32.const 7)) (i32.mul (local.get $position) (i32.const 5)))))
      (br $precedence)))
    (local.set $tuple (call $vector-allocate (i32.mul (local.get $count) (i32.const 3))))
    (block $projected (loop $project
      (br_if $projected (i32.eq (local.get $index) (local.get $count)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $args))))
      (local.set $argument (call $car (local.get $args)))
      (local.set $cpl (call $dispatch-ready-cpl (local.get $argument)))
      (br_if $miss (ref.is_null (local.get $cpl)))
      (array.set $vector (local.get $tuple) (local.get $index) (local.get $argument))
      (array.set $vector (local.get $tuple) (i32.add (local.get $index) (local.get $count)) (local.get $cpl))
      (local.set $args (call $cdr (local.get $args)))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $project)))
    (if (local.get $verification)
      (then (local.set $top (call $named-class (call $symbol (i32.const 1))))))
    (local.set $ranks (array.new_default $objects (i32.mul (local.get $size) (i32.const 2))))
    (block $ranked (loop $each
      (br_if $ranked (ref.is_null (local.get $methods)))
      (local.set $method (call $car (local.get $methods)))
      (local.set $methods (call $cdr (local.get $methods)))
      (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $method))))
      (br_if $miss (i32.ne (call $tag (local.get $method)) (i32.const 23)))
      (local.set $specs (call $call-next-property
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))) ,(clos-library-reference :specializers)))
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $specs)) (local.get $count)))
      (local.set $index (i32.const 0))
      (local.set $score (i32.const 0))
      (block $scored (loop $specializers
        (br_if $scored (i32.eq (local.get $index) (local.get $count)))
        (local.set $specializer (call $car (local.get $specs)))
        (if (i32.and (i32.ne (local.get $verification) (i32.const 0)) (i32.eqz (ref.eq (local.get $specializer) (local.get $top))))
          (then
            (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $specializer))))
            (local.set $layout (i32.or (local.get $layout) (i32.shl (i32.const 16) (local.get $index))))
            (if (ref.is_null (call $call-next-property (struct.get $obj $b (ref.cast (ref $obj) (local.get $specializer)))
              ,(clos-library-reference :class-metaobject)))
              (then (local.set $layout (i32.or (local.get $layout) (i32.shl (i32.const 256) (local.get $index))))))))
        (local.set $rank (call $generic-specializer-rank (local.get $specializer)
          (array.get $vector (local.get $tuple) (local.get $index))
          (array.get $vector (local.get $tuple) (i32.add (local.get $index) (local.get $count)))))
        (br_if $miss (i32.eq (local.get $rank) (i32.const -2)))
        ;; Include matches from otherwise inapplicable methods. The key
        ;; describes the argument's EQL profile, even for a negative match.
        (if (i32.eqz (local.get $rank))
          (then
            (local.set $offset (i32.add (i32.shl (local.get $count) (i32.const 1)) (local.get $index)))
            (local.set $eql-key (array.get $vector (local.get $tuple) (local.get $offset)))
            (br_if $miss (i32.and (i32.eqz (ref.is_null (local.get $eql-key)))
              (i32.eqz (ref.eq (local.get $eql-key) (local.get $specializer)))))
            (array.set $vector (local.get $tuple) (local.get $offset) (local.get $specializer))))
        ;; Continue validating later specializers even after a mismatch.
        (if (i32.lt_s (local.get $rank) (i32.const 0))
          (then (local.set $score (i32.const -1)))
          (else (local.set $score (i32.or (local.get $score)
            (i32.shl (local.get $rank) (i32.and (i32.const 31)
              (i32.shr_u (local.get $shifts) (i32.mul (local.get $index) (i32.const 5)))))))))
        (local.set $specs (call $cdr (local.get $specs)))
        (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $specializers)))
      (if (i32.ge_s (local.get $score) (i32.const 0))
        (then
          ;; Binary search the descending scores at even indices.
          ;; Inserting before ties preserves the original definition
          ;; order when the result list is built in reverse.
          (local.set $index (i32.const 0))
          (local.set $limit (local.get $hits))
          (block $placed (loop $insert
            (br_if $placed (i32.eq (local.get $index) (local.get $limit)))
            (local.set $position (i32.and (i32.const -2)
              (i32.shr_u (i32.add (local.get $index) (local.get $limit)) (i32.const 1))))
            (local.set $rank (i31.get_s (ref.cast (ref i31) (array.get $objects (local.get $ranks) (local.get $position)))))
            (if (i32.gt_s (local.get $rank) (local.get $score))
              (then (local.set $index (i32.add (local.get $position) (i32.const 2))))
              (else (local.set $limit (local.get $position))))
            (br $insert)))
          (if (i32.ne (local.get $index) (local.get $hits))
            (then (array.copy $objects $objects (local.get $ranks) (i32.add (local.get $index) (i32.const 2))
              (local.get $ranks) (local.get $index) (i32.sub (local.get $hits) (local.get $index)))))
          (array.set $objects (local.get $ranks) (local.get $index) (ref.i31 (local.get $score)))
          (array.set $objects (local.get $ranks) (i32.add (local.get $index) (i32.const 1)) (local.get $method))
          (local.set $hits (i32.add (local.get $hits) (i32.const 2)))))
      (br $each)))
    (if (local.get $verification)
      (then (br_if $miss (i32.ne (local.get $verification) ,(wat-generic-fixed-layout '$count '$layout)))))
    (local.set $offset (i32.const 0))
    (block $assembled (loop $result-list
      (br_if $assembled (i32.eq (local.get $offset) (local.get $hits)))
      (local.set $result (call $cons (array.get $objects (local.get $ranks) (i32.add (local.get $offset) (i32.const 1)))
        (local.get $result)))
      (local.set $offset (i32.add (local.get $offset) (i32.const 2))) (br $result-list)))
    (return (call $cons (local.get $tuple) (local.get $result))))
  #@(ref.null eq))

(define-runtime-function $generic-apply (($gf :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(if (i32.and (i32.eqz (global.get $debug-evaluating)) (ref.test (ref $objects) (local.get $args)))
    (then (return_call $generic-apply-packet (local.get $gf)
      (ref.cast (ref $objects) (local.get $args)) (i32.const 0))))
  #@(return_call $generic-apply-live (local.get $gf) (local.get $args)))

;; APPLY already owns this invocation's packet and supplied the checkpoint.
;; Only the required prefix participates in selection. A short lookup can
;; carry the nonservicing entry observation through to the public program.
(define-runtime-function $generic-apply-packet
    (($gf :nullable-object) ($packet (ref $objects)) ($validate i32)) (:nullable-object)
  (:locals ($selected :nullable-object) ($status i32))
  #@(call $generic-recent-plan-ready (local.get $gf) (array.len (local.get $packet))
    ,@(loop for index below 4 collect `(call $native-packed-argument (local.get $packet) (i32.const ,index)))
    (local.get $validate) (local.get $packet) (i32.const 0))
  #@(local.set $status) #@(local.set $selected)
  #@(if (i32.eq (local.get $status) (i32.const 2))
    (then (return_call $generic-method-packet (ref.cast (ref $direct-function) (local.get $selected))
      (local.get $packet))))
  #@(if (local.get $status) (then (return (local.get $selected))))
  #@(if (ref.is_null (local.get $selected))
    (then (return_call $generic-apply-live (local.get $gf) (local.get $packet))))
  #@(if (ref.test (ref $generic-variable-plan) (local.get $selected))
    (then (return_call $generic-variable-invoke (local.get $gf)
      (ref.cast (ref $generic-variable-plan) (local.get $selected)) (array.len (local.get $packet))
      ,@(loop for index below 4 collect `(call $native-packed-argument (local.get $packet) (i32.const ,index))))))
  #@(if (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $selected)))
    (then (return_call $generic-public-effective (local.get $selected) (local.get $packet))))
  #@(return_call $effective-apply (struct.get $generic-fixed-plan $selected
    (ref.cast (ref $generic-fixed-plan) (local.get $selected))) (local.get $packet)))

(define-runtime-function $generic-apply-live (($gf :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object) ($cache :nullable-object) ($entry :nullable-object)
           ($version :nullable-object) ($key :nullable-object) ($mode-object :nullable-object)
           ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)
           ($mode i32) ($computed i32) ($index-attempted i32) ($key-ready i32) ($arity-ready i32)
           ($metadata :nullable-object) ($recent (ref null $objects))
           ($row (ref null $objects)) ($reserved (ref null $objects))
           ($selected :nullable-object) ($epoch :nullable-object) ($slot-token :nullable-object)
           ($scan :nullable-object) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
           ($result :nullable-object) ($count i32) ($hit i32) ($activation :nullable-object)
           ($history :nullable-object) ($token :nullable-object) ($info :nullable-object)
           ($owned :nullable-object) ($params :nullable-object)
           ($root :nullable-object) ($protocol-token :nullable-object)
           ($plan-object :nullable-object)
           ($packet (ref $objects)) ($required i32)
           ($method (ref null $obj)) ($body (ref null $native-function)))
  ;; Validate the metadata before any unchecked representation reads.
  #@(drop (call $generic-dispatch-metadata-value (call $int (i32.const 2))
    (local.get $gf) (ref.null eq)))
  ;; This ingress owns an argument spine rather than fixed operand values.
  ;; Poll before reading it, then recognize only a complete bounded proper
  ;; list. Long, dotted and cyclic inputs retain ordinary checked dispatch.
  #@(block $ordinary
    (br_if $ordinary (ref.test (ref $objects) (local.get $args)))
    (if (global.get $thread-active) (then (call $thread-checkpoint)))
    (local.set $scan (local.get $args))
    (block $arguments (loop $argument
      (br_if $arguments (ref.is_null (local.get $scan)))
      (br_if $ordinary (i32.ge_u (local.get $count) (i32.const 4)))
      (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $metadata (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
      (br_if $ordinary (i32.eqz (call $lisp-value-p (local.get $metadata))))
      (if (i32.eqz (local.get $count))
        (then (local.set $a (local.get $metadata)))
        (else (if (i32.eq (local.get $count) (i32.const 1))
          (then (local.set $b (local.get $metadata)))
          (else (if (i32.eq (local.get $count) (i32.const 2))
            (then (local.set $c (local.get $metadata))) (else (local.set $d (local.get $metadata))))))))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan))) (br $argument)))
    ,(generic-recent-transfer-wat '$gf))
  #@(local.set $activation (call $argument-context (local.get $args)))
  #@(local.set $args (call $argument-context-arguments (local.get $activation)))
  #@(local.set $function ,(wat-generic-property '$gf :discriminating-function))
  ;; Bootstrap generics use NIL for the same default dispatcher. Custom
  ;; discriminators and trace wrappers retain their own call path.
  #@(if (if (result i32) (ref.is_null (local.get $function)) (then (i32.const 1))
    (else (if (result i32) (ref.test (ref $generic-discriminator) (local.get $function))
      (then (ref.eq (struct.get $generic-discriminator $owner
        (ref.cast (ref $generic-discriminator) (local.get $function))) (local.get $gf)))
      (else (i32.const 0)))))
    (then
      (if (call $generic-cache-permitted-p (local.get $gf))
        (then
          (local.set $cache ,(wat-generic-property '$gf :cache))
          (local.set $history (local.get $cache))
          (local.set $token ,(wat-generic-property '$gf :cache-token))
          (local.set $info (call $funcallable-state (local.get $gf)))
          (local.set $owned (struct.get $obj $c (ref.cast (ref $obj) (local.get $info))))
          (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
          (local.set $protocol-token (global.get $slot-access-token))
          (local.set $version (global.get $generic-dispatch-version))
          (local.set $recent (call $generic-checked-metadata-cache (local.get $info)))
          (block $no-recent
            (br_if $no-recent (ref.is_null (local.get $recent)))
            (if (i32.eqz (ref.eq (local.get $cache)
                  (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*))))
              (then
                (array.set $objects (local.get $recent) (i32.const ,*generic-plan-index*) (ref.null eq))
                (call $generic-drop-bank (ref.as_non_null (local.get $recent)))
                (array.set $objects (local.get $recent) (i32.const ,*generic-history-index*) (local.get $cache)))))
          (block $miss
            (if (i32.and (i32.eqz (ref.is_null (local.get $recent))) (ref.test (ref $objects) (local.get $args)))
              (then
                (local.set $row (call $generic-wide-row (local.get $gf) (ref.as_non_null (local.get $recent))
                  (ref.cast (ref $objects) (local.get $args)) (local.get $activation)))
                (if (i32.eqz (ref.is_null (local.get $row)))
                  (then (return_call $generic-public-effective (array.get $objects (local.get $row) (i32.const 2)) (ref.cast (ref $objects) (local.get $args)))))))
            (loop $next
            (local.set $row (ref.null $objects))
            (if (i32.eqz (local.get $index-attempted))
              (then
                (local.set $index-attempted (i32.const 1))
                (if (i32.and (i32.eqz (ref.is_null (local.get $recent))) (ref.test (ref $objects) (local.get $args)))
                  (then
                    (local.set $packet (ref.cast (ref $objects) (local.get $args)))
                    (call $generic-index-lookup (ref.as_non_null (local.get $recent)) (array.len (local.get $packet))
                      ,@(loop for index below 4 collect `(call $native-packed-argument (local.get $packet) (i32.const ,index))))
                    (drop) (local.set $row)))
                (if (ref.is_null (local.get $row)) (then (br $next)))
                (local.set $entry (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*)))
                (local.set $epoch (array.get $objects (local.get $row) (i32.const 0)))
                (local.set $key (call $car (call $cdr (local.get $entry))))
                (local.set $selected (array.get $objects (local.get $row) (i32.const 2)))
                (local.set $mode-object (array.get $objects (local.get $row) (i32.const 3)))
                (local.set $slot-token (array.get $objects (local.get $row) (i32.const 5))))
              (else
                (br_if $miss (ref.is_null (local.get $cache)))
                (local.set $entry (call $car (local.get $cache)))
                (local.set $epoch (call $car (local.get $entry)))
                (local.set $key (call $car (call $cdr (local.get $entry))))
                (local.set $selected (call $car (call $cdr (call $cdr (local.get $entry)))))
                (local.set $mode-object (call $car (call $cdr (call $cdr (call $cdr (local.get $entry))))))
                (local.set $slot-token
                  (call $car (call $cdr (call $cdr (call $cdr (call $cdr (call $cdr (local.get $entry))))))))))
            (if (ref.eq (local.get $epoch) (local.get $version))
              (then
                (local.set $mode (call $natural-count (local.get $mode-object)))
                (br_if $miss (i32.eqz (local.get $mode)))
                (if (i32.and (local.get $mode) (i32.const 4096))
                  (then (br_if $miss (i32.eqz (ref.eq (global.get $slot-access-token)
                    (local.get $slot-token))))))
                (local.set $key-ready (i32.const 0))
                (if (i32.and (i32.eqz (global.get $debug-evaluating))
                      (ref.test (ref $objects) (local.get $args)))
                  (then (local.set $key-ready (call $generic-recent-key-ready-p
                    (local.get $key) (local.get $mode) (ref.cast (ref $objects) (local.get $args))
                    (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))))
                (if (if (result i32) (local.get $key-ready)
                      (then (i32.const 1))
                      (else
                        (if (i32.eqz (local.get $computed))
                          (then
                            (if (i32.and (local.get $mode) (i32.const 16))
                              (then (local.set $ca (call $dispatch-class (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 0)))))))
                            (if (i32.and (local.get $mode) (i32.const 32))
                              (then (local.set $cb (call $dispatch-class (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 1)))))))
                            (if (i32.and (local.get $mode) (i32.const 64))
                              (then (local.set $cc (call $dispatch-class (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 2)))))))
                            (if (i32.and (local.get $mode) (i32.const 128))
                              (then (local.set $cd (call $dispatch-class (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 3)))))))
                            (local.set $computed (i32.const 1))))
                        (call $generic-key-match (local.get $key) (local.get $gf) (local.get $activation)
                          (local.get $ca) (local.get $cb) (local.get $cc) (local.get $cd) (local.get $mode))))
                  (then
                    (local.set $params ,(wat-generic-property '$gf :lambda-list))
                    ;; Fixed packet admission is bounded and nonpolling. Other
                    ;; lambda lists retain their ordinary checked validator.
                    (local.set $arity-ready
                      (if (result i32) (ref.test (ref $objects) (local.get $args))
                        (then (call $generic-fixed-arity-p (local.get $params)
                          (array.len (ref.cast (ref $objects) (local.get $args)))))
                        (else (i32.const 0))))
                    (if (i32.eqz (local.get $arity-ready))
                      (then (drop (call $check-generic-arity (local.get $params) (local.get $activation)))))
                    (local.set $reserved (ref.null $objects))
                    (if (i32.and (local.get $key-ready)
                          (i32.and (ref.is_null (local.get $row)) (i32.eqz (ref.is_null (local.get $recent)))))
                      (then (local.set $reserved (call $generic-index-reserve (ref.as_non_null (local.get $recent))
                        (local.get $history) (local.get $entry) (local.get $mode)))))
                    ;; Checked keys and arity can yield or call Lisp. Commit
                    ;; only a still-current owned cache and actual argument
                    ;; classes; borrowed metadata and changed roots reselect.
                    (br_if $miss (i32.eqz (ref.eq (local.get $version)
                      (global.get $generic-dispatch-version))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $token)
                      ,(wat-generic-property '$gf :cache-token))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $function)
                      ,(wat-generic-property '$gf :discriminating-function))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $history)
                      ,(wat-generic-property '$gf :cache))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $params)
                      ,(wat-generic-property '$gf :lambda-list))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $info)
                      (call $funcallable-state (local.get $gf)))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $owned)
                      (struct.get $obj $c (ref.cast (ref $obj) (local.get $info))))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $root)
                      (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $protocol-token) (global.get $slot-access-token))))
                    (if (i32.eqz (ref.is_null (local.get $recent)))
                      (then (br_if $miss (i32.eqz (ref.eq
                        (array.get $objects (local.get $recent) (i32.const 0))
                        (call $symbol (i32.const 1)))))))
                    (if (i32.and (local.get $mode) (i32.const 4096))
                      (then (br_if $miss (i32.eqz (ref.eq (local.get $slot-token)
                        (global.get $slot-access-token))))))
                    (if (local.get $key-ready)
                      (then
                        ;; Arity validation can yield. Confirm every depended-on
                        ;; class and positive key again against the owned packet.
                        (if (i32.or (i32.eqz (local.get $arity-ready)) (i32.eqz (ref.is_null (local.get $reserved))))
                          (then (br_if $miss (i32.eqz (call $generic-recent-key-ready-p
                            (local.get $key) (local.get $mode) (ref.cast (ref $objects) (local.get $args))
                            (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))))))
                      (else
                        ,@(loop for value in '($ca $cb $cc $cd) for index from 0 collect
                          `(if (i32.and (local.get $mode) (i32.const ,(ash 16 index)))
                            (then
                              ;; These final reads neither call Lisp nor poll.
                              ;; Unknown/list transport supplies no such proof.
                              (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $args))))
                              (br_if $miss (i32.ge_u (i32.const ,index)
                                (array.len (ref.cast (ref $objects) (local.get $args)))))
                              (local.set $metadata (call $dispatch-class-known
                                (array.get $objects (ref.cast (ref $objects) (local.get $args)) (i32.const ,index))))
                              (br_if $miss (ref.is_null (local.get $metadata)))
                              (br_if $miss (i32.eqz (ref.eq (local.get $metadata) (local.get ,value)))))))))
                    (if (i32.eqz (ref.is_null (local.get $recent)))
                      (then
                        (br_if $miss (i32.eqz (ref.eq (local.get $recent)
                          (call $generic-checked-metadata-cache (local.get $info)))))
                        (br_if $miss (i32.eqz (ref.eq (local.get $history)
                          (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))))
                        (if (i32.eqz (ref.is_null (local.get $reserved)))
                          (then
                            (local.set $row (local.get $reserved))
                            (array.set $objects (local.get $row) (i32.const 0) (local.get $epoch))
                            (array.set $objects (local.get $row) (i32.const 2) (local.get $selected))
                            (array.set $objects (local.get $row) (i32.const 3) (local.get $mode-object))
                            (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*) (local.get $entry))
                            (array.set $objects (local.get $row) (i32.const 5) (local.get $slot-token))
                            (local.set $plan-object (block $fixed (result (ref null eq))
                              (if (i32.eqz (ref.test (ref $objects) (local.get $args)))
                                (then (br $fixed (ref.null eq))))
                              (local.set $count (array.len (ref.cast (ref $objects) (local.get $args))))
                              (local.set $required (i32.and (local.get $mode) (i32.const 7)))
                              (if (i32.eqz (local.get $arity-ready)) (then (br $fixed (ref.null eq))))
                              (if (i32.gt_u (local.get $required) (i32.const 3)) (then (br $fixed (ref.null eq))))
                              (if (i32.ne (local.get $required) (local.get $count)) (then (br $fixed (ref.null eq))))
                              (call $generic-fixed-plan (local.get $gf) (local.get $version)
                                (local.get $key) (local.get $selected) (local.get $mode) (local.get $required)
                                (local.get $slot-token) (ref.cast (ref $objects) (local.get $args)))))
                            (array.set $objects (local.get $row) (i32.const ,*generic-cache-row-plan-index*)
                              (local.get $plan-object))))))
                    (return (call $generic-public-effective (local.get $selected) (ref.cast (ref $objects) (local.get $args))))))))
            (if (ref.is_null (local.get $row)) (then (local.set $cache (call $cdr (local.get $cache)))))
            (br $next)))))))
  ;; A callback-sensitive miss can have installed a new discriminator. Enter
  ;; the live dispatcher after ordinary entry handling instead of invoking a
  ;; default selected before that callback. Public dispatch observes a list.
  #@(call $apply ,(clos-library-reference '%dispatch-generic)
    (call $cons (local.get $gf) (call $cons (call $native-arguments-list (local.get $args)) (ref.null eq)))))

(define-runtime-function $standard-property-generic-p
    (($function :nullable-object) ($method :nullable-object)) (i32)
  (:locals ($methods :nullable-object) ($discriminator :nullable-object)
           ($info :nullable-object) ($cache (ref null $objects)))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8)) (then (return (i32.const 0))))
  #@(if (i32.ne (call $value-n (local.get $function)) (i32.const 2147483645)) (then (return (i32.const 0))))
  #@(if (i32.eqz (call $generic-cache-permitted-p (local.get $function)))
    (then (return (i32.const 0))))
  #@(local.set $info (call $funcallable-state (local.get $function)))
  #@(local.set $cache (call $generic-property-read-cache (local.get $function) (local.get $info)))
  #@(local.set $methods ,(wat-generic-property '$function :method-combination-name '$info '$cache))
  #@(if (i32.eqz (ref.eq (call $car (local.get $methods)) ,(clos-library-reference 'standard)))
    (then (return (i32.const 0))))
  #@(if (i32.eqz (ref.is_null (call $cdr (local.get $methods)))) (then (return (i32.const 0))))
  #@(local.set $methods ,(wat-generic-property '$function :methods '$info '$cache))
  #@(if (i32.eqz (ref.eq (call $car (local.get $methods)) (local.get $method))) (then (return (i32.const 0))))
  #@(if (i32.eqz (ref.is_null (call $cdr (local.get $methods)))) (then (return (i32.const 0))))
  #@(local.set $discriminator ,(wat-generic-property '$function :discriminating-function '$info '$cache))
  #@(if (ref.is_null (local.get $discriminator)) (then (return (i32.const 1))))
  #@(if (i32.eqz (ref.test (ref $generic-discriminator) (local.get $discriminator))) (then (return (i32.const 0))))
  #@(ref.eq (struct.get $generic-discriminator $owner (ref.cast (ref $generic-discriminator) (local.get $discriminator)))
    (local.get $function)))

(define-runtime-function $find-instance-slot (($class :nullable-object) ($name :nullable-object)) (:nullable-object)
  (:locals ($slots :nullable-object) ($slot :nullable-object) ($found :nullable-object)
           ($slot-name :nullable-object) ($direct-names i32) ($direct-slots i32))
  ;; The standard MOP getters expose class metadata. Keep custom methods and
  ;; discriminators observable, including changes made during finalization.
  #@(if (call $boundp ,(clos-library-reference '%standard-class-slots-method))
    (then (local.set $direct-slots (call $standard-property-generic-p
      (call $fdefinition (call $symbol (i32.const ,(runtime-symbol-id 'class-slots))))
      (call $symbol-value ,(clos-library-reference '%standard-class-slots-method))))))
  #@(if (i32.and (local.get $direct-slots) (i32.eqz (ref.is_null (call $car (call $property-cell
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :finalized))))))
    (then (local.set $slots (call $car (call $property-cell
      (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :slots)))))
    (else (local.set $slots (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'class-slots)))
      (call $cons (local.get $class) (ref.null eq))))))
  #@(if (call $boundp ,(clos-library-reference '%standard-slot-definition-name-method))
    (then (local.set $direct-names (call $standard-property-generic-p
      (call $fdefinition (call $symbol (i32.const ,(runtime-symbol-id 'slot-definition-name))))
      (call $symbol-value ,(clos-library-reference '%standard-slot-definition-name-method))))))
  #@(local.set $found (call $clos-find-slot-cl (local.get $slots) (local.get $name)
    (call $bool (local.get $direct-names)) (call $clos-method-metadata-function)))
  #@(call $clear-values)
  #@(local.get $found))

(define-runtime-function $instance-slot-operation-general
    (($mode i32) ($object :nullable-object) ($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($storage :nullable-object) ($class :nullable-object) ($slot :nullable-object)
           ($function :nullable-object) ($args :nullable-object) ($result :nullable-object))
  #@(local.set $storage (local.get $object))
  #@(if (if (result i32) (i32.eq (call $tag (local.get $object)) (i32.const 8))
      (then (i32.eq (call $value-n (local.get $object)) (i32.const 2147483645))) (else (i32.const 0)))
    (then (local.set $storage (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))))
  #@(drop (call $ensure-instance-layout (local.get $storage)))
  #@(local.set $class (call $dispatch-class (local.get $object)))
  #@(local.set $slot (call $find-instance-slot (local.get $class) (local.get $name)))
  #@(if (i32.eq (local.get $mode) (i32.const 3))
    (then (return (call $bool (i32.eqz (ref.is_null (local.get $slot)))))))
  #@(if (ref.is_null (local.get $slot))
    (then
      (local.set $function (call $symbol (i32.const ,(runtime-symbol-id 'slot-missing))))
      (local.set $args (call $cons (local.get $class) (call $cons (local.get $object)
        (call $cons (local.get $name) (call $cons
          (call $symbol (if (result i32) (i32.eqz (local.get $mode))
            (then (i32.const ,(runtime-symbol-id 'slot-value)))
            (else (if (result i32) (i32.eq (local.get $mode) (i32.const 1))
              (then (i32.const ,(runtime-symbol-id 'setf)))
              (else (select (i32.const ,(runtime-symbol-id 'slot-boundp)) (i32.const ,(runtime-symbol-id 'slot-makunbound))
                (i32.eq (local.get $mode) (i32.const 2))))))))
          (if (result (ref null eq)) (i32.eq (local.get $mode) (i32.const 1))
            (then (call $cons (local.get $value) (ref.null eq))) (else (ref.null eq)))))))))
    (else
      (local.set $function (call $symbol (if (result i32) (i32.le_u (local.get $mode) (i32.const 1))
        (then (i32.const ,(runtime-symbol-id 'slot-value-using-class)))
        (else (select (i32.const ,(runtime-symbol-id 'slot-boundp-using-class)) (i32.const ,(runtime-symbol-id 'slot-makunbound-using-class))
          (i32.eq (local.get $mode) (i32.const 2)))))))
      (local.set $args (call $cons (local.get $class) (call $cons (local.get $object) (call $cons (local.get $slot) (ref.null eq)))))
      (if (i32.eq (local.get $mode) (i32.const 1))
        (then (local.set $function (call $fdefinition (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'setf)))
          (call $cons (local.get $function) (ref.null eq)))))
          (local.set $args (call $cons (local.get $value) (local.get $args)))))))
  #@(local.set $result (call $apply (local.get $function) (local.get $args)))
  #@(call $clear-values)
  #@(if (i32.eq (local.get $mode) (i32.const 1)) (then (return (local.get $value))))
  #@(if (i32.eq (local.get $mode) (i32.const 2)) (then (return (call $bool (i32.eqz (ref.is_null (local.get $result)))))))
  #@(if (i32.eq (local.get $mode) (i32.const 4)) (then (return (local.get $object))))
  #@(local.get $result))

(define-runtime-function $property-effective
    (($function :nullable-object) ($form :nullable-object) ($gf :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($method :nullable-object) ($item :nullable-object) ($body :nullable-object) ($scan :nullable-object) ($next :nullable-object)
           ($specialized :nullable-object) ($probe i32) ($keys i32))
  #@(local.set $probe (ref.is_null (local.get $function)))
  #@(if (local.get $probe)
    ;; This is an inert descriptor base, immediately wrapped by direct dispatch.
    (then (local.set $function (call $node (i32.const 8) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(block $ordinary
    (br_if $ordinary (i32.ne (call $operator (local.get $form)) (i32.const ,(runtime-symbol-id 'call-method))))
    (br_if $ordinary (i32.eqz (ref.is_null (call $cdr (call $cdr (call $cdr (local.get $form)))))))
    (br_if $ordinary (ref.is_null (call $cdr (call $cdr (local.get $form)))))
    (local.set $next (call $car (call $cdr (call $cdr (local.get $form)))))
    (local.set $method (call $car (call $cdr (local.get $form))))
    ;; Accept precisely the method operands of this returned form. A custom
    ;; combination can supply another method, a MAKE-METHOD, or its own list
    ;; spine. Keep a private spine before any class or compilation callback.
    (call $check-apply-list (local.get $next))
    (local.set $next (call $copy-checked-spine (local.get $next)))
    (local.set $scan (local.get $next))
    (local.set $item (local.get $method))
    (loop $methods
      (br_if $ordinary (i32.ne (call $tag (local.get $item)) (i32.const 23)))
      (if (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $item)))
                           (call $named-class ,(clos-library-reference 'standard-method))))
        (then (br_if $ordinary (i32.eqz (call $member-eq (call $named-class ,(clos-library-reference 'method))
          (call $dispatch-ready-cpl (local.get $item)))))))
      (if (i32.eqz (ref.is_null (local.get $scan)))
        (then (local.set $item (call $car (local.get $scan)))
          (local.set $scan (call $cdr (local.get $scan))) (br $methods))))
    (local.set $scan ,(wat-generic-property '$gf :lambda-list))
    (block $checked (loop $parameter (br_if $checked (ref.is_null (local.get $scan)))
      (if (i32.or
        (ref.eq (call $car (local.get $scan)) (call $symbol (i32.const ,(runtime-symbol-id '&key))))
        (ref.eq (call $car (local.get $scan)) (call $symbol (i32.const ,(runtime-symbol-id '&rest)))))
        (then (local.set $keys (i32.const 1)) (br $checked)))
      (local.set $scan (call $cdr (local.get $scan))) (br $parameter)))
    (local.set $body (call $car (call $method-property-cell (ref.cast (ref $obj) (local.get $method)) ,(clos-library-reference :function))))
    (block $checked-call
      (br_if $checked-call (local.get $keys))
      (br_if $checked-call (i32.eqz (ref.test (ref $direct-function) (local.get $body))))
      ;; Only the generated property and accessor method functions can use a
      ;; slot recipe. Other method functions keep live lookup at invocation.
      (br_if $checked-call (i32.eqz (i32.or
        (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 3))
        (i32.le_u (i32.sub (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body)))
          (i32.const 11)) (i32.const 1)))))
      (br_if $checked-call (i32.eqz (ref.eq
        (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $method)))
          ,(clos-library-reference :generic-function))) (local.get $gf))))
      (br_if $checked-call (i32.eqz (ref.eq (call $car ,(wat-generic-property '$gf :method-combination-name))
        ,(clos-library-reference 'standard))))
      (br_if $checked-call (i32.eqz (call $generic-cache-permitted-p (local.get $gf))))
        (if (i32.or
              (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 11))
              (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 12)))
          (then
            ;; Generated accessors do not call their inherited primary methods.
              (local.set $specialized (call $specialize-accessor (local.get $function) (local.get $gf)
                (ref.cast (ref $direct-function) (local.get $body)) (local.get $args)))
              (if (i32.eqz (ref.is_null (local.get $specialized))) (then (return (local.get $specialized))))
              (if (ref.is_null (local.get $next))
                (then (return (call $direct-function (local.get $function)
                  (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $body)))
                  (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $body)))
                  (i32.add (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 2))))))))
        (if (i32.and (ref.is_null (local.get $next))
              (i32.eq (struct.get $direct-function $mode
                       (ref.cast (ref $direct-function) (local.get $body))) (i32.const 3)))
        (then (return (call $direct-function (local.get $function) (ref.null eq)
          (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $body))) (i32.const 4))))))
    ;; A CALL-METHOD plan can invoke the primary directly. Its next-method
    ;; continuation is shared by the plan. The caller wraps the jointly
    ;; computed keyword contract when one is needed.
    (if (i32.eqz (ref.is_null (local.get $next)))
      (then
        (return (call $apply ,(clos-library-reference '%primary-effective)
          (call $cons (local.get $function) (call $cons (local.get $gf)
            (call $cons (local.get $method) (call $cons (local.get $next) (ref.null eq)))))))))
    (return (call $direct-function (local.get $function) (local.get $gf) (local.get $method) (i32.const 8))))
  #@(if (result (ref null eq)) (local.get $probe) (then (ref.null eq)) (else (local.get $function))))

(define-runtime-function $ensure-instance-layout (($object :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($function :nullable-object)
           ($layout :nullable-object) ($expected :nullable-object))
  #@(if (i32.ne (call $tag (local.get $object)) (i32.const 23)) (then (return (local.get $object))))
  ;; The default CLASS-SLOTS method reads finalized class metadata. Comparing
  ;; the existing layout directly avoids an interpreted method call per slot
  ;; access. Custom methods and discriminators keep their ordinary path.
  #@(block $general
    (br_if $general (i32.eqz (call $boundp ,(clos-library-reference '%standard-class-slots-method))))
    (local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
    (br_if $general (ref.is_null (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
      ,(clos-library-reference :finalized)))))
    (local.set $function (call $fdefinition (call $symbol (i32.const ,(runtime-symbol-id 'class-slots)))))
    (br_if $general (i32.eqz (call $standard-property-generic-p (local.get $function)
      (call $symbol-value ,(clos-library-reference '%standard-class-slots-method)))))
    (local.set $layout (call $instance-property-value (ref.cast (ref $obj) (local.get $object)) ,(clos-library-reference '%layout) (ref.null eq)))
    (br_if $general (ref.is_null (local.get $layout)))
    (local.set $expected (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :slots))))
    (if (ref.is_null (local.get $expected))
      (then (local.set $expected (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
        ,(clos-library-reference :empty-layout))))))
    (br_if $general (i32.eqz (ref.eq (local.get $layout) (local.get $expected))))
    (return (local.get $object)))
  #@(call $apply ,(clos-library-reference '%ensure-layout-general) (call $cons (local.get $object) (ref.null eq))))

(define-runtime-function $restore-saved-slots
    (($object :nullable-object) ($names :nullable-object) ($values :nullable-object) ($bound :nullable-object)) (:nullable-object)
  (:locals ($index i32) ($present i32))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $names)))
    (local.set $present (i32.eqz (ref.is_null
      (call $logbitp-native (call $int (local.get $index)) (local.get $bound)))))
    ;; Retain the ordinary slot protocol, including class slots and MOP hooks.
    (drop (call $instance-slot-operation (select (i32.const 1) (i32.const 4) (local.get $present))
      (local.get $object) (call $car (local.get $names))
      (if (result (ref null eq)) (local.get $present)
        (then (call $car (local.get $values))) (else (ref.null eq)))))
    (local.set $names (call $cdr (local.get $names)))
    (local.set $values (call $cdr (local.get $values)))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (call $thread-checkpoint) (br $next)))
  #@(call $clear-values)
  #@(local.get $object))

(define-runtime-section generic-fixed-plan-type-wat ()
  #@(type $executable-method (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $execution (mut (ref null eq))))))
  #@(type $method-binding (struct (field $layout (ref $vector)) (field $required i32) (field $bound i32) (field $keyed i32)
    (field $key0 (ref null eq)) (field $default0 (ref null eq))
    (field $key1 (ref null eq)) (field $default1 (ref null eq))
    (field $key2 (ref null eq)) (field $default2 (ref null eq))
    (field $key3 (ref null eq)) (field $default3 (ref null eq))))
  #@(type $method-worker (struct (field $entry (ref $direct-function)) (field $method (ref $obj))
    (field $root (ref null eq)) (field $cell (ref $cons)) (field $adapter (ref null eq))
    (field $body (ref $obj))))
  #@(type $method-target (struct (field $step (ref $direct-function)) (field $count i32)
    (field $method (ref $executable-method)) (field $cell (ref $cons)) (field $adapter (ref null eq))
    (field $direct (ref $native-function)) (field $code (ref null $native-direct-code))
    (field $entry (ref null $native-wide-entry)) (field $bits i32)
    (field $head (ref null $cons)) (field $second (ref null $cons)) (field $last (ref null $cons))
    (field $rest (ref null eq)) (field $next (ref null eq))))
  ;; Only the private runtime index retains these projections.
  #@(type $generic-hit (struct (field $lower (ref eq)) (field $higher (ref null eq))
    (field $program (ref $direct-function)) (field $counts i32) (field $slot-token (ref null eq))
    (field $dense (ref null $dense-accessor)) (field $target (mut (ref null $method-target)))))
  #@(type $generic-hits (array (mut (ref null $generic-hit))))
  #@(type $generic-owner (struct (field $gf (ref $obj)) (field $version (ref null eq))
    (field $state (ref $generic-state)) (field $root (ref null eq)) (field $metadata (ref $objects))
    (field $cache (ref $cons)) (field $history (ref null eq))
    (field $discriminator (ref null $cons)) (field $expected (ref null eq))
    (field $layout i32) (field $low i32) (field $high i32) (field $slots (ref $generic-hits))))
  ;; Values of this type are constructed and retained only in the checked
  ;; owner's derived cache. The image codec strips the entire derived cache.
  #@(type $generic-variable-plan (struct
    (field $owner (ref null eq)) (field $row (ref $objects)) (field $public (ref null eq)) (field $table (ref $hash-table))
    (field $key (ref null eq)) (field $mode i32) (field $slot-token (ref null eq))
    (field $epoch (ref null eq)) (field $token (ref null eq)) (field $slot i32)
    (field $method (ref $obj)) (field $root (ref null eq)) (field $cell (ref $cons))
    (field $adapter (ref null eq)) (field $body (ref $native-scalar-function))
    (field $rest (ref null eq)) (field $next (ref null eq))
    (field $start i32) (field $flags i32) (field $keys (ref null eq))))
  #@(type $generic-fixed-plan (struct
    (field $epoch (ref null eq)) (field $slot-token (ref null eq)) (field $slot-sensitive i32)
    (field $count i32) (field $selected (ref $direct-function))
    (field $class-a (ref null eq)) (field $class-b (ref null eq)) (field $class-c (ref null eq))
    (field $eql-a (ref null $obj)) (field $eql-b (ref null $obj)) (field $eql-c (ref null $obj))
    (field $body (ref null $native-function)) (field $method (ref null $obj))
    (field $method-root (ref null eq)) (field $method-cell (ref null $cons))
    (field $adapter (ref null eq)) (field $rest (ref null eq)) (field $next (ref null eq)))))

(define-runtime-section generic-functions-runtime-wat ()
  ($method-execution-cell) ($method-property-cell) ($method-plan-cell) ($method-active-cell)
  ($method-needs-context-p) ($method-step-binder)
  ($generic-row-program) ($generic-class-invoke)
  #@(global $method-programs (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $method-program-owners (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $method-workers (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $method-targets (ref $objects) (array.new_default $objects (i32.const 256)))
  ($remember-method-target) ($live-method-target) ($current-method-target)
  #@(global $generic-dispatch-metadata-function (mut (ref null eq)) (ref.null eq))
  #@(global $generic-variable-owners (ref $objects) (array.new_default $objects (i32.const 64)))
  #@(global $generic-variable-last (mut (ref null $generic-variable-plan)) (ref.null $generic-variable-plan))
  #@(global $generic-variable-storage (mut (ref null eq)) (ref.null eq))
  #@(global $generic-variable-source (mut (ref null eq)) (ref.null eq))
  #@(global $generic-variable-hash-epoch (mut (ref null eq)) (ref.null eq))
  #@(global $generic-variable-hash-version (mut i64) (i64.const 0))
  #@(global $generic-variable-next (mut i32) (i32.const 0))
  #@(global $generic-metadata-proof (mut (ref null eq)) (ref.null eq))
  ;; The cold bootstrap has its original protocol functions. A restored
  ;; image checks its current bindings before admitting any dispatch row.
  #@(global $generic-protocol-dirty (mut i32) (i32.const 0))
  #@(global $generic-dispatch-version (mut (ref null eq)) (ref.null eq))
  ($generic-property-index) ($generic-property-read-cache) ($generic-property-at) ($generic-property-value)
  ($generic-property-topology-p) ($generic-checked-metadata-cache) ($generic-metadata-properties)
  ($generic-hinted-plan) ($bound-specialized-access) ($generic-class-index-row) ($generic-argument-class)
  ($generic-class-key-p) ($generic-observed-key-p) ($generic-class-word) ($generic-projected-lookup)
  ($generic-tuple-key-p) ($generic-pair-key-p) ($generic-project-specializer) ($generic-eql-projected-lookup)
  ($generic-single-class-key-p) ($generic-index-eligible-p) ($generic-index-current-p) ($generic-history-key) ($generic-index-key) ($generic-index-lookup)
  ($generic-wide-record) ($generic-wide-hit)
  ($generic-index-reserve) ($generic-history-entry) ($generic-wide-projection) ($generic-wide-row) ($generic-prepend-history)
  ($generic-verified-primary) ($public-accessor-entry) ($public-accessor-apply) ($packet-effective-apply) ($apply-method-body) ($generic-public-effective) ($generic-fixed-plan) ($generic-index-continue-p) ($generic-specializer-eql)
  ($generic-key-profile) ($generic-variable-plan) ($generic-variable-plan-ready-p) ($generic-variable-context) ($generic-variable-invoke)
  ($generic-variable-remember) ($generic-hinted-variable-plan) ($generic-variable-effective) ($generic-recent-small-packet) ($generic-recent-invoke-ready)
  ($method-sequence-step) ($method-sequence) ($method-worker-call) ($prepare-method-worker) ($method-wide-worker)
  ($method-select) ($method-select-next) ($method-selected-body) ($method-short-body) ($generic-checked-primary)
  ($method-next-worker) ($method-next-fixed) ($method-next-captured)
  ($method-fixed) ($method-captured) ($method-bound-fixed)
  ($standard-method-function-cell) ($checked-method-triple)
  ($method-bound-call) ($method-bound-general) ($method-bound-wide) ($method-bound-invoke) ($method-binding)
  ($method-bound-public) ($method-program-snapshot) ($method-program-data) ($checked-method-step) ($checked-method-operand)
  ($generic-selection-projection-count) ($generic-selection-operands-current-p) ($generic-selection-current-p)
  ($generic-selection-key-ready-p) ($generic-specializer-rank) ($generic-native-methods)
  ($generic-dispatch-metadata-function) ($generic-dispatch-metadata-call) ($generic-dispatch-metadata-value) ($generic-dispatch-invalid)
  ($dispatch-eql-key-cl) ($generic-cache-permitted-cl) ($generic-key-match-cl)
  #@(type $method-context (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $args (ref null eq)) (field $next (ref null eq)))))
  ($argument-context) ($argument-context-p) ($argument-context-arguments)
  ($context-argument) ($context-present) ($context-rest) ($check-effective-keywords)
  ($context-keyword-present) ($context-keyword-argument) ($effective-apply) ($short-keyword-contract)
  ($keyword-effective-call) ($keyword-effective-step) ($admitted-keyword-call)
  ($context-invoke-method) ($call-next-property-cell) ($generic-specializer-cell) ($call-next-property) ($call-next-small-count) ($call-next-small-list-count)
  ($dispatch-ready-cpl) ($call-next-argument-ready-p) ($call-next-replacement-ready-p) ($call-next)
  ($make-funcallable) ($funcallable-state) ($live-dispatch-protocol-p) ($clos-protocol-changed)
  ($clear-constructor-plans) ($clos-protocol-binding-changed) ($clos-protocol-owner-changed) ($copy-instance-storage) ($generic-protocol-pristine)
  ($generic-default-discriminator-p) ($change-funcallable-storage) ($snapshot-instance)
  ($dispatch-eql-key) ($generic-discriminator) ($generic-property) ($invoke-method) ($method-context-element) ($dispatch-class-known) ($dispatch-class) ($generic-key-match) ($generic-fixed-arity-p) ($generic-variable-arity-ready-p) ($generic-recent-call) ($generic-recent-key-ready-p) ($generic-recent-plan-ready) ($generic-history-lookup) ($generic-recent-context) ($generic-recent-call-ready) ($generic-cache-permitted-p) ($generic-apply)
  ($generic-apply-packet) ($generic-method-packet) ($generic-apply-live)
  ($standard-property-generic-p) ($find-instance-slot) ($instance-slot-operation-general) ($restore-saved-slots) ($property-effective) ($ensure-instance-layout)
  #@(type $generic-bank (struct
    (field $metadata (ref $objects)) (field $history (ref null eq)) (field $table (ref $hash-table))
    (field $storage (ref null eq)) (field $epoch (ref null eq)) (field $version i64)
    (field $size (mut i32)) (field $slots (ref $objects))))
  #@(global $generic-owner-banks (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $generic-accessor-hints (ref $digits) (array.new_default $digits (i32.const 512)))
  ($generic-owner-slot) ($generic-owner-entry) ($generic-drop-bank) ($generic-ensure-owner)
  ($generic-bank-current) ($generic-bank-record) ($generic-hit-slot) ($generic-key-hit)
  ($generic-eql-hit) ($generic-owned-program) ($generic-resolve-program)
  ($dense-accessor-plan) ($bound-slot-value) ($bound-dense-slot)
  ($generic-direct-access) ($generic-accessor-hit) ($generic-accessor-result))
