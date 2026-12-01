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
    (br_if $miss (i32.ne (call $tag (local.get $wrapper)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $wrapper)) (i32.const 2147483645)))
    (local.set $state (struct.get $obj $b (ref.cast (ref $obj) (local.get $wrapper))))
    (br_if $miss (i32.eqz (ref.test (ref $generic-state) (local.get $state))))
    (br_if $miss (i32.ne (call $tag (local.get $state)) (i32.const 23)))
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
    slot-definition-type slot-value-using-class method-lambda-list))
(defparameter *setf-slot-protocol-binding-names* '(slot-value-using-class))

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
  (:locals ($root :nullable-object) ($scan :nullable-object) ($slow :nullable-object)
           ($pair (ref $cons)) ($copy :nullable-object) ($tail :nullable-object)
           ($key-cell (ref $cons)) ($value-cell (ref $cons)) ($advance i32))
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
  (:locals ($state :nullable-object) ($backing :nullable-object))
  #@(local.set $state (call $funcallable-state (local.get $wrapper)))
  (wat-fail-when #@(ref.is_null (local.get $state)) :malformed-form)
  #@(local.set $backing (call $instance-slot-storage (local.get $wrapper)))
  (wat-fail-when #@(i32.or (i32.ne (call $tag (local.get $backing)) (i32.const 23))
    (i32.or (i32.ne (call $tag (local.get $fresh)) (i32.const 23))
      (ref.test (ref $generic-state) (local.get $fresh)))) :malformed-form)
  #@(call $clear-funcallable-history (ref.cast (ref $generic-state) (local.get $state)))
  #@(global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
  #@(global.set $slot-access-token (global.get $generic-dispatch-version))
  #@(struct.set $obj $a (ref.cast (ref $obj) (local.get $backing))
    (struct.get $obj $a (ref.cast (ref $obj) (local.get $fresh))))
  #@(struct.set $obj $b (ref.cast (ref $obj) (local.get $backing))
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $fresh))))
  #@(struct.set $obj $c (ref.cast (ref $obj) (local.get $backing)) (ref.null eq))
  #@(local.get $wrapper))

(define-runtime-function $generic-default-discriminator-p (($gf :nullable-object)) (i32)
  (:locals ($function :nullable-object))
  #@(if (ref.is_null (call $funcallable-state (local.get $gf))) (then (return (i32.const 0))))
  #@(local.set $function (call $generic-property (local.get $gf) ,(clos-library-reference :discriminating-function)))
  #@(if (ref.is_null (local.get $function)) (then (return (i32.const 1))))
  #@(if (i32.eqz (ref.test (ref $generic-discriminator) (local.get $function))) (then (return (i32.const 0))))
  #@(ref.eq (local.get $gf)
    (struct.get $generic-discriminator $owner (ref.cast (ref $generic-discriminator) (local.get $function)))))

(define-runtime-function $generic-protocol-pristine () (:nullable-object)
  #@(if (global.get $generic-protocol-dirty) (then (return (ref.null eq))))
  #@(call $symbol (i32.const 1)))

(defparameter *generic-property-cache-keys*
  '(:discriminating-function :cache :lambda-list :methods :cache-protocol :name :eql-dispatch-profile :cache-token
    :dispatch-profile :applicable-cache))

;; The owned metadata vector also holds recent flattened dispatch rows
;; and the call-history identity under which they were populated. These
;; entries belong to the semantic store and are rebuilt after image restore.
(defparameter *generic-recent-count* 8)
(defparameter *generic-recent-index* (1+ (length *generic-property-cache-keys*)))
(defparameter *generic-history-index* (+ *generic-recent-index* *generic-recent-count*))
(defparameter *generic-validation-index* (1+ *generic-history-index*))
(defparameter *generic-fixed-recent-index* (1+ *generic-validation-index*))
(defparameter *generic-property-cache-size* (+ *generic-fixed-recent-index* *generic-recent-count*))

(defparameter *generic-cache-row-size* 6)
(defparameter *generic-cache-row-entry-index* 4)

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

(define-runtime-function $generic-property (($gf :nullable-object) ($key :nullable-object)) (:nullable-object)
  (:locals ($info :nullable-object) ($cache (ref null $objects))
           ($properties :nullable-object) ($cell :nullable-object) ($index i32))
  #@(local.set $info (call $funcallable-state (local.get $gf)))
  (wat-fail-when #@(ref.is_null (local.get $info)) :malformed-form)
  #@(local.set $cache (call $generic-checked-metadata-cache (local.get $info)))
  #@(if (ref.is_null (local.get $cache))
    (then
      (local.set $properties (call $generic-metadata-properties (local.get $gf) (local.get $info)))
      (local.set $cache (call $generic-checked-metadata-cache (local.get $info))))
    (else
      (local.set $properties (struct.get $obj $b (ref.cast (ref $generic-state) (local.get $info))))))
  #@(block $ordinary
    (br_if $ordinary (ref.is_null (local.get $cache)))
    (block $selected
      ,@(loop for key in *generic-property-cache-keys* for index from 1 collect
          `(if (ref.eq (local.get $key) ,(clos-library-reference key))
              (then (local.set $index (i32.const ,index)) (br $selected))))
      (br $ordinary))
    (local.set $cell (array.get $objects (local.get $cache) (local.get $index)))
    (if (ref.is_null (local.get $cell))
      (then
        (local.set $cell (call $property-cell (local.get $properties) (local.get $key)))
        (array.set $objects (local.get $cache) (local.get $index) (local.get $cell))))
    (return (call $car (local.get $cell))))
  #@(call $car (call $property-cell (local.get $properties) (local.get $key))))

;; Opaque activation objects keep owned packets out of ordinary Lisp argument-
;; list variables. Raw storage here is private: public native call ingress
;; already copied foreign arrays before any callback/checkpoint. A structural
;; array type or completed builder alone is never evidence of ownership.
;; The public list view is made only on request; method hops retain the packet.
(define-runtime-function $argument-context (($args :nullable-object)) (:nullable-object)
  (:locals ($packet (ref null $objects)) ($scan :nullable-object) ($count i32) ($index i32))
  #@(if (ref.test (ref $method-context) (local.get $args)) (then (return (local.get $args))))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (local.set $packet (ref.cast (ref $objects) (local.get $args)))
      (call $native-validate-packet (ref.as_non_null (local.get $packet))))
    (else
      (call $check-apply-list (local.get $args))
      (local.set $count (call $natural-count (call $list-length-native (local.get $args))))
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
(define-runtime-function $context-check-keywords
    (($context :nullable-object) ($start :nullable-object) ($keys :nullable-object) ($allow i32)) (:nullable-object)
  #@(call $native-check-keywords (extern.convert_any (call $argument-context-arguments (local.get $context)))
    (call $sequence-index (local.get $start)) (extern.convert_any (local.get $keys)) (local.get $allow))
  #@(ref.null eq))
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
  (:locals ($mode i32) ($plan :nullable-object) ($context :nullable-object))
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then
      (local.set $mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $function))))
      (if (i32.eq (local.get $mode) (i32.const 21))
        (then (return_call $keyword-effective-call (ref.cast (ref $direct-function) (local.get $function))
          (local.get $args))))
      (if (i32.eq (local.get $mode) (i32.const 19))
        (then
          (local.set $context (call $argument-context (local.get $args)))
          ;; The generic/public adapter already entered this operation. Keep
          ;; the selected effective body inside that checked interval.
          (return (if (result (ref null eq)) (global.get $debug-evaluating)
            (then (call $apply
              (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
              (array.new_fixed $objects 1 (local.get $context))))
            (else (call $apply0-ready
              (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
              (array.new_fixed $objects 1 (local.get $context))))))))
      (if (i32.eq (local.get $mode) (i32.const 8))
        (then (return_call $invoke-method
          (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function)))
          (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
          (ref.null eq) (call $argument-context-arguments (local.get $args)) (ref.null eq) (i32.const 0))))
      (if (i32.eq (local.get $mode) (i32.const 9))
        (then
          (local.set $plan (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function))))
          (return_call $invoke-method
            (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function)))
            (call $car (local.get $plan)) (call $car (call $cdr (local.get $plan)))
            (call $argument-context-arguments (local.get $args))
            (call $car (call $cdr (call $cdr (local.get $plan)))) (i32.const 0))))))
  ;; A custom/public effective function retains its unary list protocol.
  #@(return_call $apply (local.get $function) (call $cons
    (call $native-arguments-list (call $argument-context-arguments (local.get $args))) (ref.null eq))))

(define-runtime-function $keyword-effective-call
    (($function (ref $direct-function)) ($args :nullable-object)) (:nullable-object)
  (:locals ($plan :nullable-object) ($inner :nullable-object) ($method :nullable-object)
           ($next :nullable-object) ($start :nullable-object) ($keys :nullable-object)
           ($allow i32) ($mode i32))
  #@(local.set $plan (struct.get $direct-function $slot (local.get $function)))
  #@(call $check-apply-list (local.get $plan))
  #@(call $arity (local.get $plan) (i32.const 4) (i32.const 4))
  #@(local.set $inner (call $car (local.get $plan)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $direct-function) (local.get $inner))) :malformed-form)
  #@(local.set $mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $inner))))
  (wat-fail-when #@(i32.and (i32.ne (local.get $mode) (i32.const 8))
    (i32.ne (local.get $mode) (i32.const 9))) :malformed-form)
  (wat-fail-when #@(i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $function))
    (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $inner))))) :malformed-form)
  #@(local.set $start (call $car (call $cdr (local.get $plan))))
  #@(local.set $keys (call $car (call $cdr (call $cdr (local.get $plan)))))
  #@(local.set $allow (i32.eqz (ref.is_null (call $car (call $cdr (call $cdr (call $cdr (local.get $plan))))))))
  #@(call $native-check-keywords (extern.convert_any (call $argument-context-arguments (local.get $args)))
    (call $natural-count (local.get $start)) (extern.convert_any (local.get $keys)) (local.get $allow))
  ;; Restoration validates representations, not the meaning of an arbitrary
  ;; descriptor. Check the method and its finite metadata before invocation.
  #@(local.set $method (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $inner))))
  #@(if (i32.eq (local.get $mode) (i32.const 9))
    (then
      (call $check-apply-list (local.get $method))
      (call $arity (local.get $method) (i32.const 3) (i32.const 3))
      (local.set $next (call $car (call $cdr (local.get $method))))
      (call $check-apply-list (local.get $next))
      (local.set $method (call $car (local.get $method)))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $method)) (i32.const 23)) :malformed-form)
  #@(call $check-apply-list (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
  #@(return_call $effective-apply (local.get $inner) (local.get $args)))

(define-runtime-function $context-invoke-method
    (($gf :nullable-object) ($method :nullable-object) ($rest :nullable-object)
     ($context :nullable-object) ($continuation :nullable-object) ($forbidden i32)) (:nullable-object)
  #@(return_call $invoke-method (local.get $gf) (local.get $method) (local.get $rest)
    (call $argument-context-arguments (local.get $context)) (local.get $continuation) (local.get $forbidden)))

;; These speculative readers are bounded and never call Lisp or poll. A
;; missing/borrowed/malformed fact keeps the ordinary applicability check.
(define-runtime-function $call-next-property-cell (($properties :nullable-object) ($key :nullable-object)) (:nullable-object)
  (:locals ($remaining i32) ($cell :nullable-object) ($found :nullable-object))
  #@(local.set $remaining (i32.const 32))
  #@(block $miss (loop $next
    (if (ref.is_null (local.get $properties)) (then (return (local.get $found))))
    (br_if $miss (i32.eqz (local.get $remaining)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $properties))))
    (local.set $cell (call $cdr (local.get $properties)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $cell))))
    ;; GETF observes the first occurrence, but validate the complete bounded
    ;; spine before admitting even an early property as a speculative fact.
    (if (i32.and (ref.is_null (local.get $found))
          (ref.eq (call $car (local.get $properties)) (local.get $key)))
      (then (local.set $found (local.get $cell))))
    (local.set $properties (call $cdr (local.get $cell)))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1))) (br $next)))
  #@(ref.null eq))

(define-runtime-function $call-next-property (($properties :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(call $car (call $call-next-property-cell (local.get $properties) (local.get $key))))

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

(define-runtime-function $call-next-packet (($context :nullable-object) ($replacement :nullable-object)) (:nullable-object)
  (:locals ($packed (ref null $method-context)) ($next :nullable-object) ($arguments :nullable-object)
           ($call-args (ref null $objects)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $method-context) (local.get $context))) :control-error)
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
            (local.set $arguments (call $argument-context (local.get $replacement)))
            ;; Re-probe the owned copy after checked workers, not the source
            ;; spine that may have changed at one of their observations.
            (br_if $ordinary (struct.get $obj $n (local.get $packed)))
            (br_if $ordinary (i32.eqz (call $call-next-replacement-ready-p
              (struct.get $obj $a (local.get $packed))
              (struct.get $method-context $args (local.get $packed)) (local.get $arguments))))
            (return_call $apply (local.get $next) (array.new_fixed $objects 1 (local.get $arguments))))
          (return_call $apply0-ready ,(clos-library-reference '%call-next-list) (local.get $call-args))))))
  ;; Changed applicability and NO-NEXT-METHOD are live public MOP boundaries.
  #@(if (i32.or (i32.eqz (ref.is_null (local.get $replacement))) (ref.is_null (local.get $next)))
    (then (return_call $apply ,(clos-library-reference '%call-next-list)
      (array.new_fixed $objects 2 (local.get $context) (local.get $replacement)))))
  #@(return_call $apply (local.get $next) (array.new_fixed $objects 1 (local.get $context))))

;; The next-method context has lexical extent through the method's closures.
;; Pack the private context into one object while retaining the same dynamic
;; binding and lexical lifetime as the former five/six-element list.
(define-runtime-function $invoke-method
    (($gf :nullable-object) ($method :nullable-object) ($rest :nullable-object)
     ($args :nullable-object) ($continuation :nullable-object) ($forbidden i32)) (:nullable-object)
  (:locals ($saved :nullable-object) ($context :nullable-object) ($result :nullable-object) ($function :nullable-object) ($thrown i32))
  ;; Recent fixed calls retain a list in their method context, while ordinary
  ;; calls retain a packet. Unwrap either context before normalizing its
  ;; arguments: the native method adapter below requires an owned packet.
  #@(local.set $args (call $argument-context-arguments (local.get $args)))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $args)))
    (then (local.set $args (call $argument-context-arguments (call $argument-context (local.get $args))))))
  #@(local.set $context (struct.new $method-context
    (call $allocate-object-tag (i32.const 53)) (local.get $forbidden) (f64.const 0) (ref.null $digits)
    (local.get $gf) (local.get $method) (local.get $rest) (local.get $args) (local.get $continuation)))
  #@(local.set $function (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $method)))
    ,(clos-library-reference :function))))
  ;; Method bodies receive their lexical next-method context as an
  ;; explicit operand. No dynamic binding or restoration is needed here.
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then (if (i32.eq (struct.get $direct-function $mode
        (ref.cast (ref $direct-function) (local.get $function))) (i32.const 18))
      (then (return_call $apply
        (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function)))
        (call $native-prepend-argument (local.get $context) (local.get $args)))))))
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
  (:locals ($tag i32) ($id i32) ($length i32) ($high i32))
  #@(local.set $tag (call $tag (local.get $object)))
  #@(if (i32.eq (local.get $tag) (i32.const 47))
    (then (return (call $named-class ,(clos-library-reference 'miricl-js:value)))))
  #@(if (i32.eq (local.get $tag) (i32.const 23))
    (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))))
  #@(if (i32.eq (local.get $tag) (i32.const 17))
    (then (return (call $named-class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object)))))))
  #@(if (i32.eq (local.get $tag) (i32.const 8))
    (then (if (i32.eq (call $value-n (local.get $object)) (i32.const 2147483645))
      (then (return (struct.get $obj $a (ref.cast (ref $obj) (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))))))))
  #@(if (i32.eq (local.get $tag) (i32.const 35))
    (then
      (local.set $id (i32.const ,(runtime-symbol-id 'array)))
      (if (i32.eq (call $array-rank-value (local.get $object)) (i32.const 1))
        (then
          (local.set $high (call $array-kind (local.get $object)))
          (local.set $id (if (result i32) (i32.or (i32.eq (local.get $high) (i32.const 1)) (i32.eq (local.get $high) (i32.const 3)))
            (then (i32.const ,(runtime-symbol-id 'string)))
            (else (if (result i32) (i32.eq (local.get $high) (i32.const 2))
              (then (i32.const ,(runtime-symbol-id 'bit-vector))) (else (i32.const ,(runtime-symbol-id 'vector)))))))))
      (return (call $named-class (call $symbol (local.get $id))))))
  #@(if (i32.eq (local.get $tag) (i32.const 28))
    (then (return (call $named-class (call $symbol
      (select (i32.const ,(runtime-symbol-id 'logical-pathname)) (i32.const ,(runtime-symbol-id 'pathname))
        (call $value-n (local.get $object))))))))
  #@(local.set $id (i32.const ,(runtime-symbol-id t)))
  (runtime-wat-forms
    (loop for (tag name) in '((0 null) (2 ratio) (3 single-float) (4 double-float) (5 complex)
                            (6 symbol) (7 cons) (8 function) (10 string) (12 package)
                            (16 character) (19 restart) (29 hash-table)
                            (34 vector) (36 bit-vector) (37 readtable) (39 string-stream)
                            (40 two-way-stream) (41 synonym-stream) (42 random-state) (43 broadcast-stream) (44 file-stream) (45 concatenated-stream) (46 echo-stream))
      collect `(if (i32.eq (local.get $tag) (i32.const ,tag))
        (then (return (call $named-class (call $symbol (i32.const ,(runtime-symbol-id name)))))))))
  #@(if (i32.eq (local.get $tag) (i32.const 22))
    (then (local.set $id (if (result i32) (call $console-stream-p (local.get $object))
      (then (i32.const ,(runtime-symbol-id 'stream))) (else (i32.const ,(runtime-symbol-id 'string-stream)))))))
  #@(if (i32.eq (local.get $tag) (i32.const 1))
    (then
      (local.set $id (i32.const ,(runtime-symbol-id 'bignum)))
      (if (call $scalar-integer-p (local.get $object))
        (then (local.set $id (i32.const ,(runtime-symbol-id 'fixnum)))))))
  #@(call $named-class (call $symbol (local.get $id))))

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
  #@(call $check-apply-list (local.get $args))
  (wat-arity 3)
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
           ($cache (ref null $objects)))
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
      (if (ref.is_null (local.get $owned))
        (then
          (local.set $cache (array.new_default $objects (i32.const ,*generic-property-cache-size*)))
          (array.set $objects (local.get $cache) (i32.const 0) (call $symbol (i32.const 1)))
          (struct.set $obj $c (ref.cast (ref $obj) (local.get $info)) (local.get $cache))))
      (if (ref.test (ref $objects) (local.get $owned))
        (then (local.set $cache (ref.cast (ref $objects) (local.get $owned)))))
      (if (ref.is_null (local.get $cache)) (then (return (local.get $properties))))
      (if (i32.ne (array.len (local.get $cache)) (i32.const ,*generic-property-cache-size*))
        (then (return (local.get $properties))))
      (if (i32.eqz (ref.eq (array.get $objects (local.get $cache) (i32.const 0)) (call $symbol (i32.const 1))))
        (then (return (local.get $properties))))
      (if (ref.is_null (global.get $generic-metadata-proof))
        (then (global.set $generic-metadata-proof (call $cons (ref.null eq) (ref.null eq)))))
      (array.set $objects (local.get $cache) (i32.const ,*generic-validation-index*) (global.get $generic-metadata-proof))))
  #@(local.get $properties))

(define-runtime-function $generic-dispatch-metadata-value
    (($selector-value :nullable-object) ($object :nullable-object) ($extra :nullable-object)) (:nullable-object)
  (:locals ($selector i32) ($mode i32) ($data (ref $vector)) ($info :nullable-object)
           ($properties :nullable-object) ($length :nullable-object))
  #@(local.set $selector (call $natural-count (local.get $selector-value)))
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
  #@(if (i32.eq (local.get $selector) (i32.const 19))
    (then (return (call $bool (call $live-dispatch-protocol-p (local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 11))
    (then (return_call $generic-native-methods (local.get $object) (local.get $extra))))
  #@(if (i32.eq (local.get $selector) (i32.const 12))
    (then (return (call $bool (call $generic-selection-key-ready-p (local.get $object) (local.get $extra))))))
  #@(if (i32.eq (local.get $selector) (i32.const 13))
    (then (return (call $bool (call $generic-selection-current-p (local.get $object) (local.get $extra))))))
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
  #@(if (i32.eq (local.get $selector) (i32.const 9))
    (then
      (local.set $mode (call $natural-count (local.get $object)))
      (if (i32.gt_u (local.get $mode) (i32.const 4))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic direct-call arity must be between zero and four."))))
      (return (local.get $object))))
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
  #@(if (i32.eq (local.get $selector) (i32.const 3))
    (then (return (call $generic-protocol-pristine))))
  #@(if (i32.eq (local.get $selector) (i32.const 14))
    (then
      ;; Renewal is nonpolling and carries no caller-supplied authority.
      (global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
      (if (i32.eqz (ref.is_null (local.get $object)))
        (then (global.set $slot-access-token (global.get $generic-dispatch-version))))
      (return (ref.null eq))))
  #@(if (i32.eq (local.get $selector) (i32.const 5))
    (then (return (global.get $generic-dispatch-version))))
  #@(if (i32.or (i32.eq (local.get $selector) (i32.const 1))
        (i32.or (i32.eq (local.get $selector) (i32.const 2))
          (i32.or (i32.eq (local.get $selector) (i32.const 4)) (i32.eq (local.get $selector) (i32.const 6)))))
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
      (if (i32.ne (local.get $selector) (i32.const 1))
        (then (local.set $properties (call $generic-metadata-properties (local.get $object) (local.get $info))))
        (else
      (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
      ;; Retain the checked count instead of traversing the same spine again
      ;; for parity. LIST-LENGTH-NATIVE rejects dotted spines and returns NIL
      ;; for cycles; its successful count fits a nonnegative signed i64.
      (local.set $length (call $list-length-native (local.get $properties)))
      (if (ref.is_null (local.get $length))
        (then (call $type-fail (local.get $properties)
          (call $symbol-value ,(clos-library-reference '%proper-list-type))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (if (i32.and (i32.wrap_i64 (call $scalar-integer-value (local.get $length))) (i32.const 1))
        (then (call $generic-dispatch-invalid (local.get $object) ,(wat-text-literal "Generic metadata property list must contain key/value pairs."))))))
      (if (i32.eq (local.get $selector) (i32.const 1))
        (then (return (call $car (call $property-cell (local.get $properties) ,(clos-library-reference :object))))))
      (if (i32.eq (local.get $selector) (i32.const 2))
        (then (return (call $generic-property (local.get $object) ,(clos-library-reference :eql-dispatch-profile)))))
      (if (i32.eq (local.get $selector) (i32.const 4))
        (then (return (call $generic-property (local.get $object) ,(clos-library-reference :cache-protocol)))))
      (return (call $apply ,(clos-library-reference '%dispatch-cache-permitted-p)
        (call $cons (local.get $object) (ref.null eq))))))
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

(define-runtime-function $generic-cache-permitted-p (($gf :nullable-object)) (i32)
  (:locals ($result i32) ($saved :nullable-object) ($saved-count i32))
  #@(local.set $saved (call $extra-value-list))
  #@(local.set $saved-count (global.get $value-count))
  #@(block $failed (try_table (catch $transfer $failed)
    (local.set $result (call $generic-cache-permitted-cl (local.get $gf) (call $generic-dispatch-metadata-function)))
    (global.set $extra-values (local.get $saved))
    (global.set $value-count (local.get $saved-count))
    (return (local.get $result))))
  #@(global.set $extra-values (local.get $saved))
  #@(global.set $value-count (local.get $saved-count))
  #@(throw $transfer))

(define-runtime-function $generic-cache-row (($entry :nullable-object)) ((ref $objects))
  (:locals ($row (ref $objects)) ($scan :nullable-object))
  #@(local.set $row (array.new_default $objects (i32.const ,*generic-cache-row-size*)))
  #@(local.set $scan (local.get $entry))
  ;; Keep the backing entry identity in place of the unused methods field.
  (runtime-wat-forms
    (loop for index below *generic-cache-row-size* collect
      `(block
         (array.set $objects (local.get $row) (i32.const ,index)
           ,(if (= index *generic-cache-row-entry-index*) '(local.get $entry) '(call $car (local.get $scan))))
         (local.set $scan (call $cdr (local.get $scan))))))
  #@(local.get $row))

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

;; Count arity as CHECK-GENERIC-ARGUMENTS does, and validate the complete
;; live spine even beyond a marker that ends arity counting. This speculative
;; check neither signals nor polls. A miss uses the ordinary checked path.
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
    (br_if $miss (i32.eqz (i32.or (local.get $optional) (local.get $tail))))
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
    (local.get $a) (local.get $b) (local.get $c) (i32.const 0)))

;; Both matchers keep the positive EQL evidence on the live property cell.
;; A negative profile or a different identity declines this fixed entry.
(define-runtime-section generic-recent-positive-eql-wat (miss object)
  #@(br_if ,miss (i32.eqz (ref.test (ref $cons) (local.get $key))))
  #@(local.set $class (call $car (local.get $key)))
  #@(br_if ,miss (i32.eqz (ref.test (ref $obj) (local.get $class))))
  #@(br_if ,miss (i32.ne (call $tag (local.get $class)) (i32.const 23)))
  #@(local.set $proof (call $call-next-property-cell
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
    ,(clos-library-reference :object)))
  #@(br_if ,miss (ref.is_null (local.get $proof)))
  #@(br_if ,miss (i32.eqz (ref.eq ,object (call $car (local.get $proof)))))
  #@(local.set $key (call $cdr (local.get $key))))

;; Fixed operands and owned packets use the same bounded key proof. The
;; packet can also carry optional, rest and keyword arguments beyond the
;; required dispatch prefix.
(define-runtime-function $generic-recent-key-ready-p
    (($key :nullable-object) ($mode i32) ($packet (ref null $objects))
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object)) (i32)
  (:locals ($position i32) ($object :nullable-object) ($class :nullable-object)
           ($proof :nullable-object))
  #@(block $miss
    (local.set $position (i32.and (local.get $mode) (i32.const 7)))
    (br_if $miss (i32.gt_u (local.get $position) (i32.const 4)))
    (br_if $miss (i32.gt_u (local.get $position)
      (if (result i32) (ref.is_null (local.get $packet))
        (then (i32.const 3))
        (else (array.len (ref.as_non_null (local.get $packet)))))))
    (block $matched (loop $keys
      (br_if $matched (i32.eqz (local.get $position)))
      (local.set $position (i32.sub (local.get $position) (i32.const 1)))
      (if (i32.and (local.get $mode) (i32.shl (i32.const 16) (local.get $position)))
        (then
          (local.set $object
            (if (result (ref null eq)) (ref.is_null (local.get $packet))
              (then (if (result (ref null eq)) (i32.eq (local.get $position) (i32.const 2))
                (then (local.get $c)) (else (if (result (ref null eq)) (local.get $position)
                  (then (local.get $b)) (else (local.get $a))))))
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

;; Check the target against the same ownership and native-entry requirements
;; as fixed selection. The method's ordinary property root and value cell
;; retain their live meanings. A cached body depends on both.
(define-runtime-function $generic-fixed-plan
    (($gf :nullable-object) ($epoch :nullable-object) ($key :nullable-object)
     ($selected-object :nullable-object) ($mode i32) ($count i32) ($slot-token :nullable-object)
     ($row :nullable-object) ($params :nullable-object) ($variable i32))
    ((ref null $generic-fixed-plan))
  (:locals ($selected (ref $direct-function)) ($target-mode i32)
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
    (local.set $selected (ref.cast (ref $direct-function) (local.get $selected-object)))
    (local.set $target-mode (struct.get $direct-function $mode (local.get $selected)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $direct-function $owner (local.get $selected))
      (if (result (ref null eq)) (i32.eq (local.get $target-mode) (i32.const 4))
        (then (ref.null eq))
        (else (if (result (ref null eq)) (i32.eq (local.get $target-mode) (i32.const 19))
          (then (struct.get $direct-function $slot (local.get $selected)))
          (else (local.get $gf))))))))
    (block $supported-target
      (if (local.get $variable)
        (then (br_if $supported-target (i32.eq (local.get $target-mode) (i32.const 21))))
        (else
          (br_if $supported-target (i32.and (i32.eq (local.get $target-mode) (i32.const 4)) (i32.eq (local.get $count) (i32.const 1))))
          (br_if $supported-target (i32.and (i32.eq (local.get $target-mode) (i32.const 15)) (i32.eq (local.get $count) (i32.const 1))))
          (br_if $supported-target (i32.and (i32.eq (local.get $target-mode) (i32.const 16)) (i32.eq (local.get $count) (i32.const 2))))))
      (br_if $miss (i32.and (i32.ne (local.get $target-mode) (i32.const 8))
        (i32.and (i32.ne (local.get $target-mode) (i32.const 9))
                 (i32.ne (local.get $target-mode) (i32.const 19))))))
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
      ;; A variable plan commits only selection. Its ordinary effective
      ;; adapter still interprets and validates the live descriptor.
      (br_if $target-ready (local.get $variable))
      (br_if $target-ready (i32.eq (local.get $target-mode) (i32.const 4)))
      (br_if $target-ready (i32.eq (local.get $target-mode) (i32.const 15)))
      (br_if $target-ready (i32.eq (local.get $target-mode) (i32.const 16)))
      (local.set $function (struct.get $direct-function $slot (local.get $selected)))
      (if (i32.ne (local.get $target-mode) (i32.const 19))
        (then
          (if (i32.eq (local.get $target-mode) (i32.const 9))
            (then
              ;; A private mode-9 descriptor contains exactly three cells.
              ;; Speculative publication can decline a malformed descriptor.
              (local.set $object (local.get $function))
              ,@(loop for value in '($function $rest $next) collect
                  `(block
                     (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
                     (local.set $key-cell (ref.cast (ref $cons) (local.get $object)))
                     (local.set ,value (struct.get $cons $car (local.get $key-cell)))
                     (local.set $object (struct.get $cons $cdr (local.get $key-cell)))))
              (br_if $miss (i32.eqz (ref.is_null (local.get $object))))))
          (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $function))))
          (br_if $miss (i32.ne (call $tag (local.get $function)) (i32.const 23)))
          (local.set $method (ref.cast (ref $obj) (local.get $function)))
          (local.set $method-root (struct.get $obj $b (ref.as_non_null (local.get $method))))
          (local.set $object (call $call-next-property-cell (local.get $method-root)
            ,(clos-library-reference :function)))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
          (local.set $method-cell (ref.cast (ref $cons) (local.get $object)))
          (local.set $adapter (struct.get $cons $car (ref.as_non_null (local.get $method-cell))))
          (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $adapter))))
          (local.set $adapter-mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $adapter))))
          (if (i32.ne (local.get $adapter-mode) (i32.const 18))
            (then
              ;; Promoted and original-argument adapters still enter the
              ;; ordinary method invocation with its context.
              (br_if $miss (i32.ne (local.get $target-mode) (i32.const 8)))
              (br_if $miss (i32.eqz (i32.or
                (i32.eq (local.get $adapter-mode) (i32.const 10))
                (i32.eq (local.get $adapter-mode) (i32.const 17)))))
              (br $target-ready)))
          (local.set $function (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $adapter))))))
      (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $function))))
      (br_if $miss (ref.test (ref $native-debug-function) (local.get $function)))
      (local.set $body (ref.cast (ref $native-function) (local.get $function)))
      (br_if $miss (f64.ne (struct.get $obj $f (ref.as_non_null (local.get $body)))
        (if (result f64) (i32.eq (local.get $target-mode) (i32.const 19))
          (then (f64.const 3))
          (else (f64.convert_i32_u (i32.add (local.get $count) (i32.const 3)))))))
      (br_if $miss (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body))))))
    (return (struct.new $generic-fixed-plan (local.get $epoch) (local.get $slot-token)
      (i32.and (local.get $mode) (i32.const 4096)) (local.get $count) (local.get $selected)
      (local.get $class-a) (local.get $class-b) (local.get $class-c)
      (local.get $eql-a) (local.get $eql-b) (local.get $eql-c)
      (local.get $body) (local.get $method) (local.get $method-root)
      (local.get $method-cell) (local.get $adapter) (local.get $rest) (local.get $next)
      (local.get $variable) (local.get $row) (local.get $params))))
  #@(ref.null $generic-fixed-plan))

(define-runtime-function $generic-fixed-positive-eql-p
    (($specializer (ref $obj)) ($argument :nullable-object)) (i32)
  (:locals ($cell :nullable-object))
  #@(local.set $cell (call $call-next-property-cell (struct.get $obj $b (local.get $specializer))
    ,(clos-library-reference :object)))
  #@(i32.and (i32.eqz (ref.is_null (local.get $cell)))
    (ref.eq (local.get $argument) (call $car (local.get $cell)))))

;; Both the fixed selector and the ordinary publisher check the mutable
;; method and body edges before reusing a plan. The rest of the target
;; fields on the plan or adapter are immutable.
(define-runtime-section generic-fixed-target-current-wat (miss)
  #@(local.set $method (struct.get $generic-fixed-plan $method (local.get $plan)))
  #@(if (i32.eqz (ref.is_null (local.get $method)))
    (then
      (br_if ,miss (i32.eqz (ref.eq (struct.get $obj $b (ref.as_non_null (local.get $method)))
        (struct.get $generic-fixed-plan $method-root (local.get $plan)))))
      (br_if ,miss (i32.eqz (ref.eq
        (struct.get $cons $car (ref.as_non_null (struct.get $generic-fixed-plan $method-cell (local.get $plan))))
        (struct.get $generic-fixed-plan $adapter (local.get $plan)))))))
  #@(local.set $body (struct.get $generic-fixed-plan $body (local.get $plan)))
  #@(if (i32.eqz (ref.is_null (local.get $body)))
    (then (br_if ,miss (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body))))))))

;; Callers poll before capturing operands. Class and positive identity-EQL
;; selection is nonpolling; execution can yield. A packet caller makes its
;; first three operands available and needs a variable continuation.
(define-runtime-function $generic-recent-plan-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($validate i32) ($packet i32))
    (:nullable-object :nullable-object :nullable-object :nullable-object :nullable-object)
  (:locals ($recent (ref $objects)) ($plan (ref $generic-fixed-plan)) ($plan-object :nullable-object)
           ($selected (ref $direct-function)) ($phase i32)
           ($version :nullable-object) ($history :nullable-object) ($discriminator :nullable-object)
           ($proof :nullable-object) ($object :nullable-object)
           ($method (ref null $obj)) ($body (ref null $native-function))
           ($expected :nullable-object) ($specializer (ref null $obj))
           ($class-a :nullable-object) ($class-b :nullable-object) ($class-c :nullable-object)
           ($class-observed i32) ($required i32) ($variable i32) ($params :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $recent (block $prepared (result (ref $objects))
      (loop $observe
        (block $unchecked
          ;; The stamp certifies the current owned metadata spine. A checked
          ;; miss never scans rows before validation or reuses pre-poll roots.
          (br $prepared
            (br_on_null $unchecked
              (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf))))))
        (br_if $miss (i32.ne (local.get $validate) (i32.const 1)))
        (drop (call $generic-dispatch-metadata-value (call $int (i32.const 2))
          (local.get $gf) (ref.null eq)))
        (br_if $miss (global.get $debug-evaluating))
        (local.set $validate (i32.const -1))
        (br $observe))
      (unreachable)))
    (br_if $miss (i32.and (i32.eqz (local.get $packet))
      (i32.gt_u (local.get $count) (i32.const 3))))
    (local.set $history (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :cache *generic-property-cache-keys*))))))
    (br_if $miss (ref.is_null (local.get $history)))
    (br_if $miss (i32.eqz (ref.eq (local.get $history)
      (array.get $objects (local.get $recent) (i32.const ,*generic-history-index*)))))
    (local.set $discriminator (call $car (array.get $objects (local.get $recent)
      (i32.const ,(1+ (position :discriminating-function *generic-property-cache-keys*))))))
    (if (i32.eqz (ref.is_null (local.get $discriminator)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref $generic-discriminator) (local.get $discriminator))))
        (br_if $miss (i32.eqz (ref.eq (struct.get $generic-discriminator $owner
          (ref.cast (ref $generic-discriminator) (local.get $discriminator))) (local.get $gf))))))
    (local.set $version (global.get $generic-dispatch-version))
    ;; Do not run a MOP eligibility callback on a speculative fast-path miss.
    (if (ref.is_null (call $generic-protocol-pristine))
      (then
        (local.set $proof (call $car (array.get $objects (local.get $recent)
          (i32.const ,(1+ (position :cache-protocol *generic-property-cache-keys*))))))
        (br_if $miss (ref.is_null (local.get $proof)))
        (br_if $miss (i32.eqz (ref.eq (call $car (local.get $proof)) (local.get $version))))
        (br_if $miss (ref.is_null (call $cdr (local.get $proof))))))
    (loop $rows
      (br_if $miss (i32.ge_u (local.get $phase) (i32.const ,*generic-recent-count*)))
      (block $row-miss
        (local.set $plan-object (array.get $objects (local.get $recent)
          (i32.add (i32.const ,*generic-fixed-recent-index*) (local.get $phase))))
        (br_if $row-miss (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $plan-object))))
        (local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $plan-object)))
        (br_if $row-miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $epoch (local.get $plan))
          (local.get $version))))
        (local.set $required (struct.get $generic-fixed-plan $count (local.get $plan)))
        (local.set $variable (struct.get $generic-fixed-plan $variable (local.get $plan)))
        (if (local.get $variable)
          (then (br_if $row-miss (i32.lt_u (local.get $count) (local.get $required))))
          (else
            (br_if $row-miss (local.get $packet))
            (br_if $row-miss (i32.ne (local.get $required) (local.get $count)))))
        (if (struct.get $generic-fixed-plan $slot-sensitive (local.get $plan))
          (then (br_if $row-miss (i32.eqz (ref.eq (global.get $slot-access-token)
            (struct.get $generic-fixed-plan $slot-token (local.get $plan)))))))
        ,@(loop for (position operand class class-field eql-field)
                  in '((2 $c $class-c $class-c $eql-c)
                       (1 $b $class-b $class-b $eql-b)
                       (0 $a $class-a $class-a $eql-a))
                for seen = (ash 1 position)
                collect
                `(block $position-done
                   (local.set $expected (struct.get $generic-fixed-plan ,class-field (local.get $plan)))
                   (br_if $position-done (ref.is_null (local.get $expected)))
                   (local.set $specializer (struct.get $generic-fixed-plan ,eql-field (local.get $plan)))
                   (if (i32.eqz (ref.is_null (local.get $specializer)))
                     (then (br_if $row-miss (i32.eqz (call $generic-fixed-positive-eql-p
                       (ref.as_non_null (local.get $specializer)) (local.get ,operand))))))
                   (if (i32.eqz (i32.and (local.get $class-observed) (i32.const ,seen)))
                     (then
                       (local.set ,class (call $dispatch-class-known (local.get ,operand)))
                       (local.set $class-observed (i32.or (local.get $class-observed) (i32.const ,seen)))))
                   (br_if $row-miss (i32.eqz (ref.eq (local.get $expected) (local.get ,class))))))
        (if (local.get $variable)
          (then
            (br_if $row-miss (i32.eqz (ref.eq (struct.get $generic-fixed-plan $row (local.get $plan))
              (array.get $objects (local.get $recent)
                (i32.add (i32.const ,*generic-recent-index*) (local.get $phase))))))
            (local.set $params (call $car (array.get $objects (local.get $recent)
              (i32.const ,(1+ (position :lambda-list *generic-property-cache-keys*))))))
            (br_if $row-miss (i32.eqz (ref.eq (local.get $params)
              (struct.get $generic-fixed-plan $params (local.get $plan)))))
            (br_if $row-miss (i32.eqz (call $generic-variable-arity-ready-p
              (local.get $params) (local.get $required) (local.get $count))))))
        ,(generic-fixed-target-current-wat '$row-miss)
        (local.set $selected (struct.get $generic-fixed-plan $selected (local.get $plan)))
        (if (i32.eq (struct.get $direct-function $mode (local.get $selected)) (i32.const 4))
          (then
            (local.set $object (local.get $a))
            (if (i32.eq (call $tag (local.get $object)) (i32.const 8))
              (then (local.set $object (call $funcallable-state (local.get $object)))))
            (br_if $row-miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))))
        (return (local.get $selected) (local.get $body) (local.get $method)
          (struct.get $generic-fixed-plan $rest (local.get $plan))
          (struct.get $generic-fixed-plan $next (local.get $plan))))
      (local.set $phase (i32.add (local.get $phase) (i32.const 1))) (br $rows)))
  #@(ref.null eq) #@(ref.null eq) #@(ref.null eq) #@(ref.null eq) #@(ref.null eq))

;; Fixed and tail calls share this executor for a committed scalar plan.
;; The nonpolling selector checked shape, owner, arity, classes and epochs,
;; including the metadata reader's object representation. The reader's
;; receiver may be a different owner and gets its own checked property read.
(define-runtime-function $generic-recent-scalar-call
    (($selected (ref $direct-function)) ($a :nullable-object) ($b :nullable-object)) (:nullable-object)
  (:locals ($mode i32) ($object :nullable-object))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $selected)))
  #@(if (i32.eq (local.get $mode) (i32.const 4))
    (then
      (local.set $object (local.get $a))
      (if (i32.eq (call $tag (local.get $object)) (i32.const 8))
        (then
          (call $clear-values)
          (return (call $generic-property
            (local.get $object)
            (struct.get $direct-function $slot (local.get $selected))))))
      (call $clear-values)
      (return (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))
        (struct.get $direct-function $slot (local.get $selected)))))))
  #@(if (i32.eq (local.get $mode) (i32.const 15))
    (then (return_call $specialized-slot-operation (local.get $selected) (local.get $a) (local.get $a))))
  ;; The only remaining selected scalar mode is the standard two-arg writer.
  #@(return_call $specialized-slot-operation (local.get $selected) (local.get $b) (local.get $a)))

(define-runtime-function $generic-recent-call-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($validate i32)) (:nullable-object i32)
  (:locals ($selected :nullable-object) ($function :nullable-object)
           ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object))
  #@(call $generic-recent-plan-ready (local.get $gf) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $validate) (i32.const 0))
  #@(local.set $next) #@(local.set $rest) #@(local.set $method)
  #@(local.set $function) #@(local.set $selected)
  #@(if (ref.is_null (local.get $selected)) (then (return (ref.null eq) (i32.const 0))))
  #@(call $generic-recent-invoke-ready (local.get $gf) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c)
    (ref.cast (ref $direct-function) (local.get $selected))
    (local.get $function) (local.get $method) (local.get $rest) (local.get $next))
  #@(i32.const 1))

(define-runtime-function $generic-recent-small-packet
    (($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object)) ((ref $objects))
  #@(if (i32.eq (local.get $count) (i32.const 1))
    (then (return (array.new_fixed $objects 1 (local.get $a)))))
  #@(if (i32.eq (local.get $count) (i32.const 2))
    (then (return (array.new_fixed $objects 2 (local.get $a) (local.get $b)))))
  #@(if (local.get $count)
    (then (return (array.new_fixed $objects 3 (local.get $a) (local.get $b) (local.get $c)))))
  #@(array.new_fixed $objects 0))

;; Execute a committed plan without repeating the lookup or polling.
(define-runtime-function $generic-recent-invoke-ready
    (($gf :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($selected (ref $direct-function)) ($function :nullable-object)
     ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)) (:nullable-object)
  (:locals ($body (ref $native-function)) ($context :nullable-object) ($mode i32))
  ;; A method without a direct native body uses ordinary method invocation.
  ;; The bounded fixed operands form an owned packet before any callback.
  #@(if (ref.is_null (local.get $function))
    (then
      (if (i32.eqz (ref.is_null (local.get $method)))
        (then (return_call $invoke-method (local.get $gf) (local.get $method) (local.get $rest)
          (call $generic-recent-small-packet (local.get $count) (local.get $a) (local.get $b) (local.get $c))
          (local.get $next) (i32.const 0))))
      (local.set $mode (struct.get $direct-function $mode (local.get $selected)))
      ;; The remaining non-scalar modes are variable continuations. Keep
      ;; their effective adapter and pass every supplied operand unchanged.
      (if (i32.or (i32.le_u (i32.sub (local.get $mode) (i32.const 8)) (i32.const 1))
            (i32.or (i32.eq (local.get $mode) (i32.const 19)) (i32.eq (local.get $mode) (i32.const 21))))
        (then (return_call $effective-apply (local.get $selected)
          (call $generic-recent-small-packet (local.get $count) (local.get $a) (local.get $b) (local.get $c)))))
      (return (call $generic-recent-scalar-call
        (local.get $selected) (local.get $a) (local.get $b)))))
  #@(local.set $body (ref.cast (ref $native-function) (local.get $function)))
  #@(local.set $context (call $generic-recent-context (local.get $gf) (local.get $body)
    (local.get $method) (local.get $rest) (local.get $next) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c)))
  #@(if (i32.eq (struct.get $direct-function $mode (local.get $selected)) (i32.const 19))
    (then (return (ref.cast (ref null eq) (any.convert_extern
      (call $native-direct-apply-ready (local.get $body) (local.get $context)
        (ref.null eq) (ref.null eq) (ref.null eq) (i32.const 0)))))))
  #@(ref.cast (ref null eq) (any.convert_extern
    (call $native-direct-apply-ready (local.get $body) (local.get $context)
      (local.get $a) (local.get $b) (local.get $c) (i32.const 0)))))

;; This internal helper cannot call Lisp or poll. Retain original operands in
;; an owned packet only when the worker reads its method or effective context.
;; The public list view is materialized at its existing observation boundary.
(define-runtime-function $generic-recent-context
    (($gf :nullable-object) ($body (ref $native-function))
     ($method :nullable-object) ($rest :nullable-object) ($next :nullable-object)
     ($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object)) (:nullable-object)
  (:locals ($index i32) ($position i32) ($args (ref null $objects)))
  #@(local.set $index (struct.get $obj $n
    (ref.as_non_null (struct.get $native-function $direct (local.get $body)))))
  #@(if (i32.or (i32.eqz (local.get $index))
        (i32.and (i32.sub (local.get $index) (i32.const 1)) (i32.const 1)))
    (then
      (local.set $args (array.new_default $objects (local.get $count)))
      (local.set $position (local.get $count))
      (block $arguments (loop $argument
        (br_if $arguments (i32.eqz (local.get $position)))
        (local.set $position (i32.sub (local.get $position) (i32.const 1)))
        (array.set $objects (ref.as_non_null (local.get $args)) (local.get $position)
          (if (result (ref null eq)) (i32.eq (local.get $position) (i32.const 2))
            (then (local.get $c)) (else (if (result (ref null eq)) (local.get $position)
              (then (local.get $b)) (else (local.get $a))))))
        (br $argument)))
      (return (struct.new $method-context (call $allocate-object-tag (i32.const 53))
        (i32.const 0) (f64.const 0) (ref.null $digits) (local.get $gf) (local.get $method)
        (local.get $rest) (local.get $args) (local.get $next)))))
  #@(ref.null eq))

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
      (local.set $cell (call $call-next-property-cell (local.get $properties) ,(clos-library-reference :object)))
      (if (ref.is_null (local.get $cell)) (then (return (i32.const -2))))
      (local.set $cell (call $car (local.get $cell)))
      (if (i32.eqz (call $lisp-value-p (local.get $cell))) (then (return (i32.const -2))))
      (if (ref.eq (local.get $argument) (local.get $cell)) (then (return (i32.const 0))))
      (local.set $tag (call $tag (local.get $argument)))
      (if (i32.ne (local.get $tag) (call $tag (local.get $cell))) (then (return (i32.const -1))))
      ;; Ratio and complex comparisons can traverse arbitrary-precision limbs.
      (if (i32.or (i32.eq (local.get $tag) (i32.const 2)) (i32.eq (local.get $tag) (i32.const 5)))
        (then (return (i32.const -2))))
      (return (select (i32.const 0) (i32.const -1) (call $eql (local.get $argument) (local.get $cell))))))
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
    (($gf :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($info :nullable-object) ($root :nullable-object) ($discriminator :nullable-object)
           ($methods :nullable-object) ($method :nullable-object) ($specs :nullable-object)
           ($order :nullable-object) ($required :nullable-object) ($scan :nullable-object)
           ($name :nullable-object) ($seen i32) ($shifts i32) ($count i32) ($size i32)
           ($tuple (ref $vector)) ($ranks (ref $objects)) ($hits i32)
           ($index i32) ($position i32) ($offset i32) ($rank i32) ($score i32)
           ($argument :nullable-object) ($cpl :nullable-object) ($result :nullable-object)
           ($specializer :nullable-object) ($eql-key :nullable-object))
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
      (br_if $miss (i32.eq (local.get $size) (i32.const 12)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $size (i32.add (local.get $size) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan))) (br $count-methods)))
    (br_if $miss (i32.lt_u (local.get $size) (i32.const 2)))
    (local.set $order (call $call-next-property (local.get $root) ,(clos-library-reference :argument-precedence-order)))
    (local.set $count (call $call-next-small-list-count (local.get $order)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 3)))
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
          ;; Store least-specific first. Inserting before equal scores here
          ;; preserves the definition list's order in the final result.
          (local.set $index (local.get $hits))
          (block $placed (loop $insert
            (br_if $placed (i32.eqz (local.get $index)))
            (local.set $position (i32.sub (local.get $index) (i32.const 2)))
            (local.set $rank (i31.get_s (ref.cast (ref i31) (array.get $objects (local.get $ranks) (local.get $position)))))
            (br_if $placed (i32.gt_s (local.get $rank) (local.get $score)))
            (array.set $objects (local.get $ranks) (local.get $index) (ref.i31 (local.get $rank)))
            (array.set $objects (local.get $ranks) (i32.add (local.get $index) (i32.const 1))
              (array.get $objects (local.get $ranks) (i32.add (local.get $position) (i32.const 1))))
            (local.set $index (local.get $position)) (br $insert)))
          (array.set $objects (local.get $ranks) (local.get $index) (ref.i31 (local.get $score)))
          (array.set $objects (local.get $ranks) (i32.add (local.get $index) (i32.const 1)) (local.get $method))
          (local.set $hits (i32.add (local.get $hits) (i32.const 2)))))
      (br $each)))
    (local.set $offset (i32.const 0))
    (block $assembled (loop $result-list
      (br_if $assembled (i32.eq (local.get $offset) (local.get $hits)))
      (local.set $result (call $cons (array.get $objects (local.get $ranks) (i32.add (local.get $offset) (i32.const 1)))
        (local.get $result)))
      (local.set $offset (i32.add (local.get $offset) (i32.const 2))) (br $result-list)))
    (return (call $cons (local.get $tuple) (local.get $result))))
  #@(ref.null eq))

(define-runtime-function $generic-apply (($gf :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object) ($cache :nullable-object) ($entry :nullable-object)
           ($version :nullable-object) ($key :nullable-object) ($mode-object :nullable-object)
           ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object)
           ($mode i32) ($computed i32) ($phase i32) ($key-ready i32) ($arity-ready i32)
           ($metadata :nullable-object) ($recent (ref null $objects))
           ($row (ref null $objects)) ($current-row (ref $objects))
           ($selected :nullable-object) ($epoch :nullable-object) ($slot-token :nullable-object)
           ($scan :nullable-object) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object)
           ($result :nullable-object) ($count i32) ($hit i32) ($activation :nullable-object)
           ($history :nullable-object) ($token :nullable-object) ($info :nullable-object)
           ($owned :nullable-object) ($params :nullable-object)
           ($root :nullable-object) ($protocol-token :nullable-object)
           ($plan-object :nullable-object) ($plan (ref $generic-fixed-plan))
           ($packet (ref $objects)) ($required i32) ($variable i32)
           ($method (ref null $obj)) ($body (ref null $native-function)))
  ;; APPLY's internal packet callers already validated an owned snapshot and
  ;; ran the entry checkpoint. Only the required prefix participates in
  ;; selection, and the effective adapter receives the original packet.
  #@(block $packet-miss
    (br_if $packet-miss (global.get $debug-evaluating))
    (br_if $packet-miss (i32.eqz (ref.test (ref $objects) (local.get $args))))
    (local.set $packet (ref.cast (ref $objects) (local.get $args)))
    (call $generic-recent-plan-ready (local.get $gf) (array.len (local.get $packet))
      (call $native-packed-argument (local.get $packet) (i32.const 0))
      (call $native-packed-argument (local.get $packet) (i32.const 1))
      (call $native-packed-argument (local.get $packet) (i32.const 2))
      (i32.const 0) (i32.const 1))
    (drop) (drop) (drop) (drop) (local.set $selected)
    (br_if $packet-miss (ref.is_null (local.get $selected)))
    (return_call $effective-apply (local.get $selected) (local.get $packet)))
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
      (br_if $ordinary (i32.ge_u (local.get $count) (i32.const 3)))
      (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $metadata (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
      (br_if $ordinary (i32.eqz (call $lisp-value-p (local.get $metadata))))
      (if (i32.eqz (local.get $count))
        (then (local.set $a (local.get $metadata)))
        (else (if (i32.eq (local.get $count) (i32.const 1))
          (then (local.set $b (local.get $metadata)))
          (else (local.set $c (local.get $metadata))))))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan))) (br $argument)))
    (call $generic-recent-call-ready (local.get $gf) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (i32.const 0))
    (local.set $hit) (local.set $result)
    ;; Preserve the committed method's complete value group, including zero
    ;; values. Scalar metadata/slot plans clear their own transient values.
    (if (local.get $hit) (then (return (local.get $result)))))
  #@(local.set $activation (call $argument-context (local.get $args)))
  #@(local.set $args (call $argument-context-arguments (local.get $activation)))
  #@(local.set $function (call $generic-property (local.get $gf) ,(clos-library-reference :discriminating-function)))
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
          (local.set $cache (call $generic-property (local.get $gf) ,(clos-library-reference :cache)))
          (local.set $history (local.get $cache))
          (local.set $token (call $generic-property (local.get $gf) ,(clos-library-reference :cache-token)))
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
                (array.fill $objects (local.get $recent) (i32.const ,*generic-recent-index*)
                  (ref.null eq) (i32.const ,*generic-recent-count*))
                (array.fill $objects (local.get $recent) (i32.const ,*generic-fixed-recent-index*)
                  (ref.null eq) (i32.const ,*generic-recent-count*))
                (array.set $objects (local.get $recent) (i32.const ,*generic-history-index*) (local.get $cache)))))
          (block $miss
            (loop $next
            (local.set $row (ref.null $objects))
            (if (i32.lt_u (local.get $phase) (i32.const ,*generic-recent-count*))
              (then
                (if (i32.eqz (ref.is_null (local.get $recent)))
                  (then
                    (local.set $metadata (array.get $objects (local.get $recent)
                      (i32.add (i32.const ,*generic-recent-index*) (local.get $phase))))
                    (if (ref.test (ref $objects) (local.get $metadata))
                      (then
                        (local.set $row (ref.cast (ref $objects) (local.get $metadata)))
                        (if (i32.ne (array.len (local.get $row)) (i32.const ,*generic-cache-row-size*))
                          (then (local.set $row (ref.null $objects))))))))
                (if (ref.is_null (local.get $row))
                  (then
                    (local.set $phase (i32.add (local.get $phase) (i32.const 1)))
                    (br $next)))
                (local.set $entry (array.get $objects (local.get $row) (i32.const ,*generic-cache-row-entry-index*)))
                (local.set $epoch (array.get $objects (local.get $row) (i32.const 0)))
                (local.set $key (array.get $objects (local.get $row) (i32.const 1)))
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
                      (i32.and (i32.eqz (ref.is_null (local.get $row)))
                        (ref.test (ref $objects) (local.get $args))))
                  (then (local.set $key-ready (call $generic-recent-key-ready-p
                    (local.get $key) (local.get $mode) (ref.cast (ref $objects) (local.get $args))
                    (ref.null eq) (ref.null eq) (ref.null eq)))))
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
                    (local.set $params (call $generic-property (local.get $gf) ,(clos-library-reference :lambda-list)))
                    ;; Fixed packet admission is bounded and nonpolling. Other
                    ;; lambda lists retain their ordinary checked validator.
                    (local.set $arity-ready
                      (if (result i32) (ref.test (ref $objects) (local.get $args))
                        (then (call $generic-fixed-arity-p (local.get $params)
                          (array.len (ref.cast (ref $objects) (local.get $args)))))
                        (else (i32.const 0))))
                    (if (i32.eqz (local.get $arity-ready))
                      (then (drop (call $check-generic-arity (local.get $params) (local.get $activation)))))
                    ;; Checked keys and arity can yield or call Lisp. Commit
                    ;; only a still-current owned cache and actual argument
                    ;; classes; borrowed metadata and changed roots reselect.
                    (br_if $miss (i32.eqz (ref.eq (local.get $version)
                      (global.get $generic-dispatch-version))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $token)
                      (call $generic-property (local.get $gf) ,(clos-library-reference :cache-token)))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $function)
                      (call $generic-property (local.get $gf) ,(clos-library-reference :discriminating-function)))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $history)
                      (call $generic-property (local.get $gf) ,(clos-library-reference :cache)))))
                    (br_if $miss (i32.eqz (ref.eq (local.get $params)
                      (call $generic-property (local.get $gf) ,(clos-library-reference :lambda-list)))))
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
                        (if (i32.eqz (local.get $arity-ready))
                          (then (br_if $miss (i32.eqz (call $generic-recent-key-ready-p
                            (local.get $key) (local.get $mode) (ref.cast (ref $objects) (local.get $args))
                            (ref.null eq) (ref.null eq) (ref.null eq)))))))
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
                        ;; A callback or poll can move or admit this entry
                        ;; while leaving the owned cache and history current.
                        (local.set $phase (i32.const 0))
                        (block $found (loop $find-row
                          (br_if $found (i32.ge_u (local.get $phase) (i32.const ,*generic-recent-count*)))
                          (block $next-row
                            (local.set $metadata (array.get $objects (local.get $recent)
                              (i32.add (i32.const ,*generic-recent-index*) (local.get $phase))))
                            (br_if $next-row (i32.eqz (ref.test (ref $objects) (local.get $metadata))))
                            (local.set $current-row (ref.cast (ref $objects) (local.get $metadata)))
                            (br_if $next-row (i32.ne (array.len (local.get $current-row)) (i32.const ,*generic-cache-row-size*)))
                            (br_if $next-row (i32.eqz (ref.eq (local.get $entry)
                              (array.get $objects (local.get $current-row) (i32.const ,*generic-cache-row-entry-index*)))))
                            (local.set $row (local.get $current-row))
                            (br $found))
                          (local.set $phase (i32.add (local.get $phase) (i32.const 1)))
                          (br $find-row)))
                        (if (ref.is_null (local.get $row))
                          (then (local.set $row (call $generic-cache-row (local.get $entry)))))
                        (local.set $plan-object (block $fixed (result (ref null eq))
                          (if (i32.eqz (ref.test (ref $objects) (local.get $args)))
                            (then (br $fixed (ref.null eq))))
                          (local.set $count (array.len (ref.cast (ref $objects) (local.get $args))))
                          (local.set $required (i32.and (local.get $mode) (i32.const 7)))
                          (local.set $variable (i32.eqz (local.get $arity-ready)))
                          (if (i32.gt_u (local.get $required) (i32.const 3))
                            (then (br $fixed (ref.null eq))))
                          (if (local.get $variable)
                            (then
                              (if (i32.eqz (call $generic-variable-arity-ready-p
                                  (local.get $params) (local.get $required) (local.get $count)))
                                (then (br $fixed (ref.null eq)))))
                            (else
                              (if (i32.ne (local.get $required) (local.get $count))
                                (then (br $fixed (ref.null eq))))))
                          (block $new-plan
                            (br_if $new-plan (i32.ge_u (local.get $phase) (i32.const ,*generic-recent-count*)))
                            (local.set $plan-object (array.get $objects (local.get $recent)
                              (i32.add (i32.const ,*generic-fixed-recent-index*) (local.get $phase))))
                            (br_if $new-plan (i32.eqz (ref.test (ref $generic-fixed-plan) (local.get $plan-object))))
                            (local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $plan-object)))
                            (br_if $new-plan (i32.eqz (ref.eq (local.get $version)
                              (struct.get $generic-fixed-plan $epoch (local.get $plan)))))
                            (br_if $new-plan (i32.ne (local.get $variable)
                              (struct.get $generic-fixed-plan $variable (local.get $plan))))
                            (br_if $new-plan (i32.eqz (ref.eq (local.get $selected)
                              (struct.get $generic-fixed-plan $selected (local.get $plan)))))
                            (br_if $new-plan (i32.ne (local.get $required)
                              (struct.get $generic-fixed-plan $count (local.get $plan))))
                            (if (local.get $variable)
                              (then
                                (br_if $new-plan (i32.eqz (ref.eq (local.get $row)
                                  (struct.get $generic-fixed-plan $row (local.get $plan)))))
                                (br_if $new-plan (i32.eqz (ref.eq (local.get $params)
                                  (struct.get $generic-fixed-plan $params (local.get $plan)))))))
                            ,(generic-fixed-target-current-wat '$new-plan)
                            (br $fixed (local.get $plan)))
                          (call $generic-fixed-plan (local.get $gf) (local.get $version)
                            (local.get $key) (local.get $selected) (local.get $mode) (local.get $required)
                            (local.get $slot-token) (local.get $row) (local.get $params) (local.get $variable))))
                        (if (i32.eq (local.get $phase) (i32.const ,*generic-recent-count*))
                          (then (local.set $phase (i32.const ,(1- *generic-recent-count*)))))
                        (if (local.get $phase)
                          (then
                            (array.copy $objects $objects (local.get $recent) (i32.const ,(1+ *generic-recent-index*))
                              (local.get $recent) (i32.const ,*generic-recent-index*) (local.get $phase))
                            (array.copy $objects $objects (local.get $recent) (i32.const ,(1+ *generic-fixed-recent-index*))
                              (local.get $recent) (i32.const ,*generic-fixed-recent-index*) (local.get $phase))
                            (array.set $objects (local.get $recent) (i32.const ,*generic-recent-index*) (local.get $row))))
                        ;; Both tiers describe the same current history. This
                        ;; publisher runs after the ordinary selector's final
                        ;; callback, epoch, cache, owner and operand checks.
                        (array.set $objects (local.get $recent) (i32.const ,*generic-fixed-recent-index*)
                          (local.get $plan-object))))
                    (return (call $effective-apply (local.get $selected) (local.get $activation)))))))
            (if (i32.lt_u (local.get $phase) (i32.const ,*generic-recent-count*))
              (then (local.set $phase (i32.add (local.get $phase) (i32.const 1))))
              (else (local.set $cache (call $cdr (local.get $cache)))))
            (br $next)))))))
  ;; A callback-sensitive miss can have installed a new discriminator. Enter
  ;; the live dispatcher after ordinary entry handling instead of invoking a
  ;; default selected before that callback. Public dispatch observes a list.
  #@(call $apply ,(clos-library-reference '%dispatch-generic)
    (call $cons (local.get $gf) (call $cons (call $native-arguments-list (local.get $args)) (ref.null eq)))))

(define-runtime-function $standard-property-generic-p
    (($function :nullable-object) ($method :nullable-object)) (i32)
  (:locals ($methods :nullable-object) ($discriminator :nullable-object))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8)) (then (return (i32.const 0))))
  #@(if (i32.ne (call $value-n (local.get $function)) (i32.const 2147483645)) (then (return (i32.const 0))))
  #@(if (i32.eqz (call $generic-cache-permitted-p (local.get $function)))
    (then (return (i32.const 0))))
  #@(local.set $methods (call $generic-property (local.get $function) ,(clos-library-reference :method-combination-name)))
  #@(if (i32.eqz (ref.eq (call $car (local.get $methods)) ,(clos-library-reference 'standard)))
    (then (return (i32.const 0))))
  #@(if (i32.eqz (ref.is_null (call $cdr (local.get $methods)))) (then (return (i32.const 0))))
  #@(local.set $methods (call $generic-property (local.get $function) ,(clos-library-reference :methods)))
  #@(if (i32.eqz (ref.eq (call $car (local.get $methods)) (local.get $method))) (then (return (i32.const 0))))
  #@(if (i32.eqz (ref.is_null (call $cdr (local.get $methods)))) (then (return (i32.const 0))))
  #@(local.set $discriminator (call $generic-property (local.get $function) ,(clos-library-reference :discriminating-function)))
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
  (:locals ($method :nullable-object) ($body :nullable-object) ($scan :nullable-object) ($next :nullable-object)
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
    (br_if $ordinary (i32.ne (call $tag (local.get $method)) (i32.const 23)))
    (local.set $scan (call $generic-property (local.get $gf) ,(clos-library-reference :lambda-list)))
    (block $checked (loop $parameter (br_if $checked (ref.is_null (local.get $scan)))
      (if (i32.or
        (ref.eq (call $car (local.get $scan)) (call $symbol (i32.const ,(runtime-symbol-id '&key))))
        (ref.eq (call $car (local.get $scan)) (call $symbol (i32.const ,(runtime-symbol-id '&rest)))))
        (then (local.set $keys (i32.const 1)) (br $checked)))
      (local.set $scan (call $cdr (local.get $scan))) (br $parameter)))
    (local.set $body (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))) ,(clos-library-reference :function))))
    (if (i32.and (i32.eqz (local.get $keys)) (ref.test (ref $direct-function) (local.get $body)))
      (then
        (if (i32.or
              (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 11))
              (i32.eq (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 12)))
          (then
            ;; Generated accessors do not call their inherited primary methods.
            ;; Keep the checked next-method boundary before trying a slot proof;
            ;; synthesized methods retain the ordinary effective expansion.
            (block $accessor
              (if (i32.eqz (ref.is_null (local.get $next)))
                (then
                  (call $check-apply-list (local.get $next))
                  (local.set $scan (local.get $next))
                  (block $checked (loop $method
                    (br_if $checked (ref.is_null (local.get $scan)))
                    (br_if $accessor (i32.ne (call $tag (call $car (local.get $scan))) (i32.const 23)))
                    (local.set $scan (call $cdr (local.get $scan))) (br $method)))))
              (if (call $generic-cache-permitted-p (local.get $gf))
                (then (local.set $specialized (call $specialize-accessor (local.get $function) (local.get $gf)
                  (ref.cast (ref $direct-function) (local.get $body)) (local.get $args)))
                  (if (i32.eqz (ref.is_null (local.get $specialized))) (then (return (local.get $specialized))))))
              (if (ref.is_null (local.get $next))
                (then (return (call $direct-function (local.get $function)
                  (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $body)))
                  (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $body)))
                  (i32.add (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $body))) (i32.const 2)))))))))
        (if (i32.and (ref.is_null (local.get $next))
              (i32.eq (struct.get $direct-function $mode
                       (ref.cast (ref $direct-function) (local.get $body))) (i32.const 3)))
        (then (return (call $direct-function (local.get $function) (ref.null eq)
          (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $body))) (i32.const 4)))))))
    ;; A CALL-METHOD plan can invoke the primary directly. Its next-method
    ;; continuation is shared by the plan. The caller wraps the jointly
    ;; computed keyword contract when one is needed.
    (if (i32.eqz (ref.is_null (local.get $next)))
      (then
        (call $check-apply-list (local.get $next))
        (local.set $scan (local.get $next))
        (block $checked (loop $method
          (br_if $checked (ref.is_null (local.get $scan)))
          ;; Synthesized MAKE-METHOD forms retain their general expansion.
          (br_if $ordinary (i32.ne (call $tag (call $car (local.get $scan))) (i32.const 23)))
          (local.set $scan (call $cdr (local.get $scan))) (br $method)))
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
    (local.set $layout (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))) ,(clos-library-reference '%layout)))
    (br_if $general (ref.is_null (local.get $layout)))
    (local.set $expected (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :slots))))
    (if (ref.is_null (local.get $expected))
      (then (local.set $expected (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
        ,(clos-library-reference :empty-layout))))))
    (br_if $general (i32.eqz (ref.eq (call $car (local.get $layout)) (local.get $expected))))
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
  ;; Values of this type are constructed and retained only in the checked
  ;; owner's derived cache. The image codec strips the entire derived cache.
  #@(type $generic-fixed-plan (struct
    (field $epoch (ref null eq)) (field $slot-token (ref null eq)) (field $slot-sensitive i32)
    (field $count i32) (field $selected (ref $direct-function))
    (field $class-a (ref null eq)) (field $class-b (ref null eq)) (field $class-c (ref null eq))
    (field $eql-a (ref null $obj)) (field $eql-b (ref null $obj)) (field $eql-c (ref null $obj))
    (field $body (ref null $native-function)) (field $method (ref null $obj))
    (field $method-root (ref null eq)) (field $method-cell (ref null $cons))
    (field $adapter (ref null eq)) (field $rest (ref null eq)) (field $next (ref null eq))
    (field $variable i32) (field $row (ref null eq)) (field $params (ref null eq)))))

(define-runtime-section generic-functions-runtime-wat ()
  #@(global $generic-dispatch-metadata-function (mut (ref null eq)) (ref.null eq))
  #@(global $generic-metadata-proof (mut (ref null eq)) (ref.null eq))
  ;; The cold bootstrap has its original protocol functions. A restored
  ;; image checks its current bindings before admitting any dispatch row.
  #@(global $generic-protocol-dirty (mut i32) (i32.const 0))
  #@(global $generic-dispatch-version (mut (ref null eq)) (ref.null eq))
  ($generic-property-topology-p) ($generic-checked-metadata-cache) ($generic-metadata-properties)
  ($generic-fixed-plan) ($generic-fixed-positive-eql-p) ($generic-variable-arity-ready-p)
  ($generic-recent-small-packet) ($generic-recent-invoke-ready)
  ($generic-selection-projection-count) ($generic-selection-operands-current-p) ($generic-selection-current-p)
  ($generic-selection-key-ready-p) ($generic-specializer-rank) ($generic-native-methods)
  ($generic-dispatch-metadata-function) ($generic-dispatch-metadata-call) ($generic-dispatch-metadata-value) ($generic-dispatch-invalid)
  ($dispatch-eql-key-cl) ($generic-cache-permitted-cl) ($generic-key-match-cl)
  #@(type $method-context (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $args (ref null eq)) (field $next (ref null eq)))))
  ($argument-context) ($argument-context-p) ($argument-context-arguments)
  ($context-argument) ($context-present) ($context-rest) ($context-check-keywords)
  ($context-keyword-present) ($context-keyword-argument) ($effective-apply) ($keyword-effective-call)
  ($context-invoke-method) ($call-next-property-cell) ($call-next-property) ($call-next-small-count) ($call-next-small-list-count)
  ($dispatch-ready-cpl) ($call-next-argument-ready-p) ($call-next-replacement-ready-p) ($call-next-packet)
  ($make-funcallable) ($funcallable-state) ($live-dispatch-protocol-p) ($clos-protocol-changed)
  ($clos-protocol-binding-changed) ($clos-protocol-owner-changed) ($copy-instance-storage) ($generic-protocol-pristine)
  ($generic-default-discriminator-p) ($change-funcallable-storage) ($snapshot-instance)
  ($dispatch-eql-key) ($generic-discriminator) ($generic-property) ($invoke-method) ($method-context-element) ($dispatch-class-known) ($dispatch-class) ($generic-key-match) ($generic-fixed-arity-p) ($generic-recent-call) ($generic-recent-key-ready-p) ($generic-recent-plan-ready) ($generic-recent-context) ($generic-recent-scalar-call) ($generic-recent-call-ready) ($generic-cache-permitted-p) ($generic-cache-row) ($generic-apply)
  ($standard-property-generic-p) ($find-instance-slot) ($instance-slot-operation-general) ($restore-saved-slots) ($property-effective) ($ensure-instance-layout))
