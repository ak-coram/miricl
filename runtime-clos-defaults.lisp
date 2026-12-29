;;;; Standard CLOS method bodies. Calls to extensible MOP operations stay generic.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun clos-default-arguments (arguments &optional (tail #@(ref.null eq)))
  (reduce (lambda (argument rest)
            (wat-fragment #@(call $cons ,(if (stringp argument) (wat-fragment argument) argument) ,rest)))
    arguments :from-end t :initial-value (if (stringp tail) (wat-fragment tail) tail)))

(defun clos-default-call (name arguments &optional (tail #@(ref.null eq) tail-supplied-p))
  (if (and (not tail-supplied-p) (= (length arguments) 1))
      (wat-fragment #@(call $clos-default-call1 ,(clos-library-reference name)
        ,(let ((argument (first arguments)))
           (if (stringp argument) (wat-fragment argument) argument))))
      (wat-fragment #@(call $apply ,(clos-library-reference name) ,(clos-default-arguments arguments tail)))))

(define-runtime-function $clos-default-call1
    (($name :nullable-object) ($argument :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object) ($hit i32)
           ($scope-snapshot (ref $objects))
           ($thrown i32) ($result :nullable-object)
           ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object))
  ;; Evaluate the operand before resolving the name: it may call Lisp that
  ;; changes the global function binding. Debugger calls keep ordinary APPLY.
  #@(if (global.get $debug-evaluating)
    (then (return_call $apply (local.get $name) (call $cons (local.get $argument) (ref.null eq)))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  (wat-apply-frame
    #@(block $done (result (ref null eq))
      (local.set $function (call $fdefinition (local.get $name)))
      (if (i32.eq (call $native-builtin-id (local.get $function)) (i32.const 2147483644))
        (then
          (call $generic-recent-call (local.get $function) (i32.const 1)
            (local.get $argument) (ref.null eq) (ref.null eq) (ref.null eq))
          (local.set $hit) (local.set $result)
          ;; The selected method owns its complete value group. Do not use
          ;; the scalar NATIVE-CALL1 ABI, which clears secondary values.
          (br_if $done (local.get $result) (local.get $hit))
          (drop)))
      ;; Retain the resolved binding across the selector's scheduler poll,
      ;; as ordinary generic APPLY does. Misses allocate the original packet.
      (call $apply1 (local.get $function) (call $cons (local.get $argument) (ref.null eq))))))

(defun clos-default-get (object key)
  (wat-fragment #@(call $clos-meta-value ,(if (stringp object) (wat-fragment object) object) ,(clos-library-reference key))))

(define-runtime-function $clos-meta-value (($object :nullable-object) ($key :nullable-object)) (:nullable-object)
  ;; Private primitives are callable by Lisp too; reject bad inputs before
  ;; using the instance storage layout, rather than trapping on REF.CAST.
  #@(if (i32.and (i32.ne (call $tag (local.get $object)) (i32.const 23))
                (i32.ne (call $tag (local.get $object)) (i32.const 17)))
    (then (call $type-fail (local.get $object) (call $symbol (i32.const ,(runtime-symbol-id 'standard-object)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (ref.test (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))
    (then (return_call $instance-property-value (ref.cast (ref $obj) (local.get $object)) (local.get $key) (ref.null eq))))
  #@(call $car (call $method-property-cell (ref.cast (ref $obj) (local.get $object)) (local.get $key))))

(define-runtime-function $instance-slot-storage (($object :nullable-object)) (:nullable-object)
  (:locals ($storage :nullable-object))
  #@(local.set $storage (local.get $object))
  #@(if (i32.eq (call $tag (local.get $object)) (i32.const 8))
    (then
      (if (i32.eq (call $value-n (local.get $object)) (i32.const 2147483645))
        (then
          (local.set $storage (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
          ,(wat-fail-when #@(i32.ne (call $tag (local.get $storage)) (i32.const 23)) :malformed-form)))))
  (wat-fail-when #@(ref.test (ref $generic-state) (local.get $storage)) :malformed-form)
  #@(local.get $storage))

(defparameter *initialization-slot-protocol*
  '((class-slots (class) %%standard-class-slots)
    (class-default-initargs (class) %%standard-class-default-initargs)
    (allocate-instance (class) %%standard-allocate-instance)
    (method-lambda-list (method) :lambda-list)
    (class-finalized-p (class) :finalized)
    (slot-definition-allocation (slot-definition) :allocation)
    (slot-definition-name (slot-definition) :name)
    (slot-definition-type (slot-definition) :type)
    (slot-definition-initargs (slot-definition) :initargs)
    (slot-definition-initfunction (slot-definition) :initfunction)
    (slot-boundp-using-class (class t slot-definition) %%standard-slot-boundp)
    ((setf slot-value-using-class) (t class t slot-definition) %%standard-set-slot-value)))

(defun initialization-mask (&rest operations)
  (if operations
      (reduce #'logior operations :key (lambda (name)
        (ash 1 (position name *initialization-slot-protocol* :key #'car :test #'equal))))
      (1- (ash 1 (length *initialization-slot-protocol*)))))

;; The high bits are required as a group for every constructor shortcut
;; after restore or a dispatch edit. They never admit class-scoped proofs.
(defparameter *initialization-dispatch-protocol*
  '((compute-applicable-methods (generic-function t))
    (compute-effective-method (generic-function t t))
    (compute-discriminating-function (generic-function))))

(defun initialization-dispatch-mask ()
  (ash (1- (ash 1 (length *initialization-dispatch-protocol*)))
       (length *initialization-slot-protocol*)))

(defparameter *initialization-roots*
  '($function-bindings $setf-bindings $class-bindings $clos-library-symbols $symbols $generic-dispatch-version))

(define-runtime-function $initialization-arity-p
    (($params :nullable-object) ($count i32) ($rest i32) ($generic i32)) (i32)
  ;; Match the fixed %PROMOTE signatures, or its constructor &REST lists.
  ;; The promoted generic, unlike its primary, accepts &KEY &ALLOW-OTHER-KEYS.
  #@(block $miss
    (block $done (loop $required
      (br_if $done (i32.eqz (local.get $count)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $params))))
      (br_if $miss (i32.eqz (call $header-symbol-p (call $car (local.get $params)))))
      (br_if $miss (i32.eqz (call $generic-fixed-arity-p
        (call $cons (call $car (local.get $params)) (ref.null eq)) (i32.const 1))))
      (local.set $count (i32.sub (local.get $count) (i32.const 1)))
      (local.set $params (call $cdr (local.get $params))) (br $required)))
    (if (local.get $rest) (then
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $params))
        (select (i32.const 4) (i32.const 2) (local.get $generic))))
      (br_if $miss (i32.eqz (ref.eq (call $car (local.get $params)) ,(clos-library-reference '&rest))))
      (local.set $params (call $cdr (local.get $params)))
      (br_if $miss (i32.eqz (call $header-symbol-p (call $car (local.get $params)))))
      (local.set $params (call $cdr (local.get $params)))
      (if (local.get $generic) (then
        (br_if $miss (i32.eqz (ref.eq (call $car (local.get $params)) ,(clos-library-reference '&key))))
        (br_if $miss (i32.eqz (ref.eq (call $car (call $cdr (local.get $params))) ,(clos-library-reference '&allow-other-keys))))
        (return (i32.const 1))))))
    (return (ref.is_null (local.get $params))))
  #@(i32.const 0))

(define-runtime-function $initialization-primary-p
    (($gf :nullable-object) ($info :nullable-object) ($method :nullable-object) ($arity i32) ($rest i32)) (i32)
  #@(block $miss
    (br_if $miss (i32.eqz (call $exact-clos-instance-p
      (struct.get $obj $a (ref.cast (ref $obj) (local.get $gf))) ,(clos-library-reference 'standard-generic-function))))
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $method) ,(clos-library-reference 'standard-method))))
    (br_if $miss (i32.eqz (ref.eq (local.get $gf)
      (call $constructor-property (local.get $method) ,(clos-library-reference :generic-function)))))
    (br_if $miss (i32.eqz (call $initialization-arity-p
      (call $constructor-property (local.get $info) ,(clos-library-reference :lambda-list))
      (local.get $arity) (local.get $rest) (i32.const 1))))
    (return_call $initialization-arity-p
      (call $constructor-property (local.get $method) ,(clos-library-reference :lambda-list))
      (local.get $arity) (local.get $rest) (i32.const 0)))
  #@(i32.const 0))

(define-runtime-function $initialization-sole-method
    (($methods :nullable-object) ($domain (ref $objects)) ($require-applicable i32)) (:nullable-object)
  (:locals ($selected :nullable-object) ($method :nullable-object) ($specs :nullable-object)
           ($class :nullable-object) ($index i32) ($remaining i32) ($applies i32) ($match i32) ($unknown i32))
  ;; An unknown value (including the writer value) cannot exclude a method.
  ;; A disjoint class in another required position can still exclude it.
  #@(local.set $remaining (i32.const 64))
  #@(block $miss (loop $method-loop
    (if (ref.is_null (local.get $methods)) (then (return (local.get $selected))))
    (br_if $miss (i32.eqz (local.get $remaining)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $methods))))
    (local.set $method (call $car (local.get $methods)))
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $method) ,(clos-library-reference 'standard-method))))
    (local.set $specs (call $constructor-property (local.get $method) ,(clos-library-reference :specializers)))
    (local.set $index (i32.const 0)) (local.set $applies (i32.const 1)) (local.set $unknown (i32.const 0))
    (block $checked (loop $argument
      (br_if $checked (i32.eq (local.get $index) (array.len (local.get $domain))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $specs))))
      (local.set $class (array.get $objects (local.get $domain) (local.get $index)))
      (local.set $match (i32.const -1))
      (if (i32.eqz (ref.is_null (local.get $class)))
        (then (local.set $match (call $constructor-class-match (local.get $class) (call $car (local.get $specs))))))
      (if (i32.eqz (local.get $match)) (then (local.set $applies (i32.const 0))))
      (if (i32.lt_s (local.get $match) (i32.const 0)) (then (local.set $unknown (i32.const 1))))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (local.set $specs (call $cdr (local.get $specs))) (br $argument)))
    (br_if $miss (i32.eqz (ref.is_null (local.get $specs))))
    (if (local.get $applies) (then
      (br_if $miss (i32.and (local.get $require-applicable) (local.get $unknown)))
      (br_if $miss (i32.eqz (ref.is_null (local.get $selected))))
      (local.set $selected (local.get $method))))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (local.set $methods (call $cdr (local.get $methods))) (br $method-loop)))
  #@(ref.null eq))

(define-runtime-function $initialization-binding
    (($gf :nullable-object) ($specializers :nullable-object) ($property :nullable-object) ($opcode i32)
     ($domain (ref null $objects)) ($name :nullable-object)) ((ref null $initialization-check))
  (:locals ($info :nullable-object) ($method :nullable-object) ($body :nullable-object)
           ($scan :nullable-object) ($actual :nullable-object) ($arity i32) ($root :nullable-object)
           ($cell :nullable-object) ($adapter (ref $direct-function)) ($properties :nullable-object)
           ($token-cell :nullable-object) ($discriminator-cell :nullable-object) ($discriminator :nullable-object)
           ($constructor i32))
  ;; No generic dispatch or polling during admission. Match the method's
  ;; actual executable operation and domain, including the writer value.
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $gf))))
    (br_if $miss (ref.test (ref $native-function) (local.get $gf)))
    (local.set $info (call $funcallable-state (local.get $gf)))
    (br_if $miss (ref.is_null (local.get $info)))
    (local.set $constructor (i32.eqz (ref.is_null (local.get $name))))
    (if (local.get $constructor)
      (then (br_if $miss (ref.is_null (call $generic-checked-metadata-cache (local.get $info)))))
      (else
        ;; Detach borrowed metadata on untouched restored GFs without
        ;; calling any public readers or running Lisp.
        (if (global.get $generic-protocol-dirty) (then
          (br_if $miss (i32.eqz (call $generic-property-topology-p
            (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))))
          (br_if $miss (ref.is_null (call $generic-property-read-cache (local.get $gf) (local.get $info))))))))
    (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $info))))
    (if (local.get $constructor) (then
      (local.set $token-cell (call $call-next-property-cell (local.get $properties) ,(clos-library-reference :cache-token)))
      (br_if $miss (ref.is_null (local.get $token-cell)))))
    (local.set $discriminator-cell (call $call-next-property-cell (local.get $properties) ,(clos-library-reference :discriminating-function)))
    (local.set $discriminator (call $car (local.get $discriminator-cell)))
    (if (i32.eqz (ref.is_null (local.get $discriminator)))
      (then
        ;; A restored discriminator can wrap arbitrary code even with a
        ;; matching owner. Only the implicit dispatcher is known here.
        (br_if $miss (global.get $generic-protocol-dirty))
        (br_if $miss (i32.eqz (ref.test (ref $generic-discriminator) (local.get $discriminator))))
        (br_if $miss (i32.eqz (ref.eq (local.get $gf) (struct.get $generic-discriminator $owner
          (ref.cast (ref $generic-discriminator) (local.get $discriminator))))))))
    (local.set $scan (call $constructor-property (local.get $info) ,(clos-library-reference :method-combination-name)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $scan)) ,(clos-library-reference 'standard))))
    (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $scan)))))
    (local.set $scan (call $constructor-property (local.get $info) ,(clos-library-reference :methods)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
    ;; Named constructors need a proven sole applicable primary, even
    ;; when the generic has just one method. Other operations match their
    ;; exact public specializers and can exclude disjoint slot methods.
    (if (i32.and (i32.eqz (local.get $constructor)) (ref.is_null (call $cdr (local.get $scan))))
      (then (local.set $method (call $car (local.get $scan))))
      (else
        (br_if $miss (ref.is_null (local.get $domain)))
        (local.set $method (call $initialization-sole-method (local.get $scan)
          (ref.as_non_null (local.get $domain)) (local.get $constructor)))
        (br_if $miss (ref.is_null (local.get $method)))))
    (br_if $miss (i32.eqz (ref.is_null (call $constructor-property (local.get $method) ,(clos-library-reference :qualifiers)))))
    (if (local.get $constructor)
      (then (local.set $arity (array.len (ref.as_non_null (local.get $domain)))))
      (else
        (local.set $actual (call $constructor-property (local.get $method) ,(clos-library-reference :specializers)))
        (block $checked (loop $parameter
          (br_if $checked (ref.is_null (local.get $specializers)))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $actual))))
          (br_if $miss (i32.eqz (ref.eq (call $car (local.get $actual)) (call $car (local.get $specializers)))))
          (local.set $arity (i32.add (local.get $arity) (i32.const 1)))
          (local.set $specializers (call $cdr (local.get $specializers)))
          (local.set $actual (call $cdr (local.get $actual))) (br $parameter)))
        (br_if $miss (i32.eqz (ref.is_null (local.get $actual))))))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $method))))
    ;; Promoted system methods use the ordinary representation. Only
    ;; those may underlie a direct constructor or protocol certificate.
    (br_if $miss (ref.test (ref $executable-method) (local.get $method)))
    (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $method))))
    (local.set $cell (call $call-next-property-cell (local.get $root) ,(clos-library-reference :function)))
    (br_if $miss (ref.is_null (local.get $cell)))
    (local.set $body (call $car (local.get $cell)))
    (br_if $miss (i32.eqz (ref.test (ref $direct-function) (local.get $body))))
    (br_if $miss (i32.ne (call $tag (local.get $body)) (i32.const 8)))
    (br_if $miss (call $value-n (local.get $body)))
    (local.set $adapter (ref.cast (ref $direct-function) (local.get $body)))
    (if (global.get $generic-protocol-dirty) (then
      (br_if $miss (i32.eqz (call $initialization-primary-p (local.get $gf) (local.get $info)
        (local.get $method) (local.get $arity)
        (i32.or (local.get $constructor)
          (i32.eq (local.get $opcode) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%standard-allocate-instance))))))))))
    ;; A property reader is its own body (N = 0). A forwarding method
    ;; must call the actual non-native builtin, not a matching wrapper.
    (if (i32.eqz (local.get $opcode))
      (then
        (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get $adapter)) (i32.const 3)))
        (br_if $miss (i32.eqz (ref.eq (local.get $property) (struct.get $direct-function $slot (local.get $adapter))))))
      (else
        (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get $adapter)) (i32.const 10)))
        (local.set $body (struct.get $direct-function $slot (local.get $adapter)))
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $body))))
        (br_if $miss (ref.test (ref $native-function) (local.get $body)))
        (br_if $miss (i32.ne (call $native-builtin-id (local.get $body)) (i32.sub (local.get $opcode) (i32.const 1))))))
    (return (struct.new $initialization-check (local.get $adapter) (ref.cast (ref $obj) (local.get $body)) (local.get $opcode)
      (ref.cast (ref $generic-state) (local.get $info)) (local.get $properties)
      (ref.cast (ref $obj) (local.get $method)) (local.get $root) (ref.cast (ref $cons) (local.get $cell))
      (ref.cast (ref null $obj) (local.get $name))
      (ref.cast (ref null $cons) (local.get $token-cell)) (call $car (local.get $token-cell))
      (ref.cast (ref null $cons) (local.get $discriminator-cell)) (local.get $discriminator))))
  #@(ref.null $initialization-check))

(define-runtime-function $initialization-method-p
    (($gf :nullable-object) ($specializers :nullable-object) ($property :nullable-object) ($opcode i32)
     ($domain (ref null $objects)) ($headers (ref $objects)) ($index i32)) (i32)
  (:locals ($proof (ref null $initialization-check)))
  #@(local.set $proof (call $initialization-binding (local.get $gf) (local.get $specializers)
    (local.get $property) (local.get $opcode) (local.get $domain) (ref.null eq)))
  #@(array.set $objects (local.get $headers) (local.get $index) (local.get $proof))
  #@(i32.eqz (ref.is_null (local.get $proof))))

(defun initialization-domain-argument (spec tail)
  (cond ((eq spec 'class) (wat-fragment #@(call $named-class ,(clos-library-reference 'standard-class))))
        ((eq spec 'slot-definition)
         (wat-fragment #@(call $named-class ,(clos-library-reference 'standard-effective-slot-definition))))
        ;; The instance precedes the effective slot in both using-class operations.
        ((equal tail '(t slot-definition)) '(local.get $class))
        (t '(ref.null eq))))

(define-runtime-function $initialization-certify
    (($headers (ref $objects)) ($requested i32) ($class :nullable-object) ($scoped i32)) (i32)
  (:locals ($standard i32))
  (runtime-wat-forms
    (loop for (name specializers operation) in (append *initialization-slot-protocol* *initialization-dispatch-protocol*)
          for bit from 0 for i from (length *initialization-roots*)
          for opcode = (cond ((null operation) (standard-dispatch-operation name))
                             ((not (keywordp operation)) (clos-primitive-op operation))) collect
      `(if (if (result i32) (i32.and (local.get $requested) (i32.const ,(ash 1 bit)))
           (then (call $initialization-method-p
             (call $symbol-index-get (global.get ,(if (consp name) '$setf-bindings '$function-bindings))
               (i32.const ,(runtime-symbol-id (if (consp name) (second name) name))))
             ,(clos-default-arguments (loop for spec in specializers collect
                (wat-fragment #@(call $named-class ,(clos-library-reference spec)))))
             ,(if opcode '(ref.null eq) (clos-library-reference operation))
             (i32.const ,(if opcode (+ +clos-primitive-base+ opcode) 0))
             ,(if operation
                  `(if (result (ref null $objects)) (local.get $scoped)
                     (then (array.new_fixed $objects ,(length specializers)
                             ,@(loop for tail on specializers collect (initialization-domain-argument (car tail) tail))))
                     (else (ref.null $objects)))
                  '(ref.null $objects))
             (local.get $headers) (i32.const ,i))) (else (i32.const 0)))
         (then (local.set $standard (i32.or (local.get $standard) (i32.const ,(ash 1 bit))))))))
  #@(local.get $standard))

(define-runtime-function $initialization-scoped-headers
    (($class :nullable-object) ($needed i32) ($universal (ref $objects))) ((ref null $objects))
  (:locals ($index i32) ($mask i32) ($entry (ref null $objects)) ($headers (ref $objects)))
  ;; The cache is private to the current universal proof (roots and slot
  ;; epoch). A class redefinition also renews the generic dispatch version.
  #@(local.set $headers (local.get $universal))
  #@(if (ref.is_null (global.get $initialization-scopes))
    (then (global.set $initialization-scopes (array.new_default $objects (i32.const 32)))))
  #@(if (i32.eqz (ref.is_null (local.get $class)))
    (then (local.set $index (i32.and (call $hash-avalanche32 (call $placement-identity-word (local.get $class))) (i32.const 31)))))
  #@(local.set $entry (ref.cast (ref null $objects) (array.get $objects
    (ref.as_non_null (global.get $initialization-scopes)) (local.get $index))))
  #@(block $ready
    (block $build
      (br_if $build (ref.is_null (local.get $entry)))
      (br_if $build (i32.eqz (ref.eq (local.get $class) (array.get $objects (ref.as_non_null (local.get $entry)) (i32.const 0)))))
      (br_if $build (i32.eqz (ref.eq (global.get $generic-dispatch-version)
                               (array.get $objects (ref.as_non_null (local.get $entry)) (i32.const 1)))))
      (local.set $mask (i31.get_u (ref.cast (ref i31) (array.get $objects (ref.as_non_null (local.get $entry)) (i32.const 2)))))
      (local.set $headers (ref.cast (ref $objects) (array.get $objects (ref.as_non_null (local.get $entry)) (i32.const 3))))
      (br $ready))
    (local.set $headers (array.new_default $objects (array.len (local.get $universal))))
    (array.copy $objects $objects (local.get $headers) (i32.const 0) (local.get $universal) (i32.const 0) (array.len (local.get $universal)))
    (local.set $mask (i32.or (global.get $initialization-standard)
      (call $initialization-certify (local.get $headers)
        (i32.and (i32.xor (global.get $initialization-standard) (i32.const -1)) (i32.const ,(initialization-mask)))
        (local.get $class) (i32.const 1))))
    (array.set $objects (ref.as_non_null (global.get $initialization-scopes)) (local.get $index)
      (array.new_fixed $objects 4 (local.get $class) (global.get $generic-dispatch-version) (ref.i31 (local.get $mask)) (local.get $headers))))
  #@(if (i32.ne (i32.and (local.get $mask) (local.get $needed)) (local.get $needed)) (then (return (ref.null $objects))))
  #@(local.get $headers))

(define-runtime-function $initialization-current-p (($proof (ref $initialization-check)) ($live i32)) (i32)
  (:locals ($state (ref $generic-state)) ($owner (ref $obj)))
  ;; The checked header tags, adapter slot and state owner are immutable.
  ;; Verify mutable N fields, roots and function cells at each use.
  #@(block $miss
    (br_if $miss (struct.get $obj $n (struct.get $initialization-check $adapter (local.get $proof))))
    (br_if $miss (i32.ne (struct.get $obj $n (struct.get $initialization-check $body (local.get $proof)))
      (struct.get $initialization-check $opcode (local.get $proof))))
    (if (i32.eqz (local.get $live)) (then (return (i32.const 1))))
    (local.set $state (struct.get $initialization-check $state (local.get $proof)))
    (local.set $owner (struct.get $generic-state $owner (local.get $state)))
    (br_if $miss (i32.ne (struct.get $obj $n (local.get $owner)) (i32.const 2147483645)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (local.get $owner)) (local.get $state))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (local.get $state))
      (struct.get $initialization-check $properties (local.get $proof)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (struct.get $initialization-check $method (local.get $proof)))
      (struct.get $initialization-check $root (local.get $proof)))))
    (return (ref.eq (struct.get $cons $car (struct.get $initialization-check $cell (local.get $proof)))
      (struct.get $initialization-check $adapter (local.get $proof)))))
  #@(i32.const 0))

;; In a complete bundle, INITIALIZATION-BINDING has proved every adapter
;; has N = 0. Property readers are their own body. Forwarders also need
;; the live builtin opcode. OR the mismatches without calling Lisp or
;; servicing work between reads of these private, typed proofs.
(defun initialization-bundle-mismatch-wat ()
  (reduce (lambda (a b) `(i32.or ,a ,b))
    (loop for (nil nil operation) in *initialization-slot-protocol*
          for index from 0
          for entry = `(array.get $initialization-bundle (local.get $bundle) (i32.const ,index))
          collect
          (if (keywordp operation)
              `(struct.get $obj $n (struct.get $initialization-check $adapter ,entry))
              `(i32.or
                 (struct.get $obj $n (struct.get $initialization-check $adapter (local.tee $proof ,entry)))
                 (i32.xor (struct.get $obj $n (struct.get $initialization-check $body (local.get $proof)))
                          (struct.get $initialization-check $opcode (local.get $proof))))))))

(define-runtime-function $initialization-protocol-p (($needed i32) ($class :nullable-object)) (i32)
  (:locals ($headers (ref $objects)) ($scoped (ref null $objects)) ($mask i32) ($dispatch i32)
           ($proof (ref $initialization-check)) ($bundle (ref $initialization-bundle)) ($i i32))
  #@(if (global.get $debug-evaluating) (then (return (i32.const 0))))
  #@(if (global.get $generic-protocol-dirty)
    (then (local.set $dispatch (i32.const ,(initialization-dispatch-mask)))))
  #@(block $ready (block $rebuild
    (br_if $rebuild (ref.is_null (global.get $initialization-headers)))
    (br_if $rebuild (i32.eqz (ref.eq (global.get $slot-access-token) (global.get $initialization-epoch))))
    (local.set $headers (ref.as_non_null (global.get $initialization-headers)))
      ,@(loop for root in *initialization-roots* for i from 0
            collect `(br_if $rebuild (i32.eqz (ref.eq (global.get ,root)
                       (array.get $objects (local.get $headers) (i32.const ,i))))))
    (br $ready))
    (if (i32.eqz (call $boundp ,(clos-library-reference '%booting))) (then (return (i32.const 0))))
    (if (i32.eqz (ref.is_null (call $symbol-value ,(clos-library-reference '%booting)))) (then (return (i32.const 0))))
    (local.set $headers (array.new_default $objects (i32.const ,(+ (length *initialization-roots*)
      (length *initialization-slot-protocol*) (length *initialization-dispatch-protocol*)))))
  ,@(loop for root in *initialization-roots* for i from 0
          collect `(array.set $objects (local.get $headers) (i32.const ,i) (global.get ,root)))
    ;; A signaling check must leave the preceding complete proof in place.
    (local.set $mask (call $initialization-certify (local.get $headers)
      (i32.or (i32.const ,(initialization-mask)) (local.get $dispatch)) (ref.null eq) (i32.const 0)))
    ;; A complete universal mask is a dense prefix, extended by the
    ;; dispatch operations after restore or a protocol edit. Build the
    ;; private projection before publication. Partial proofs stay sparse.
    (global.set $initialization-bundle (ref.null $initialization-bundle))
    (if (i32.eq (local.get $mask) (i32.or (i32.const ,(initialization-mask)) (local.get $dispatch)))
      (then
        (local.set $i (i32.popcnt (local.get $mask)))
        (local.set $bundle (array.new $initialization-bundle
          (ref.cast (ref $initialization-check) (array.get $objects (local.get $headers)
            (i32.const ,(length *initialization-roots*))))
          (local.get $i)))
        (block $copied (loop $copy
          (br_if $copied (i32.eqz (local.tee $i (i32.sub (local.get $i) (i32.const 1)))))
          (array.set $initialization-bundle (local.get $bundle) (local.get $i)
            (ref.cast (ref $initialization-check) (array.get $objects (local.get $headers)
              (i32.add (i32.const ,(length *initialization-roots*)) (local.get $i)))))
          (br $copy)))
        (global.set $initialization-bundle (local.get $bundle))))
    (global.set $initialization-scopes (ref.null $objects))
    (global.set $initialization-epoch (global.get $slot-access-token))
    (global.set $initialization-headers (local.get $headers))
    (global.set $initialization-standard (local.get $mask)))
  #@(local.set $headers (ref.as_non_null (global.get $initialization-headers)))
  #@(if (i32.ne (i32.and (global.get $initialization-standard) (local.get $dispatch)) (local.get $dispatch))
    (then (return (i32.const 0))))
  #@(local.set $needed (i32.or (local.get $needed) (local.get $dispatch)))
  ;; Recheck the adapter and body opcodes as in the sparse path. After a
  ;; restore or dispatch edit, also verify the owner, metadata roots and
  ;; method function. No service or callback separates these checks from use.
  #@(if (i32.eq (local.get $needed) (global.get $initialization-standard))
    (then (if (i32.eqz (ref.is_null (global.get $initialization-bundle))) (then
      (local.set $bundle (ref.as_non_null (global.get $initialization-bundle)))
      (if (i32.eqz (local.get $dispatch)) (then
        (if (i32.eqz ,(initialization-bundle-mismatch-wat)) (then (return (i32.const 1))))
        (global.set $initialization-headers (ref.null $objects))
        (return (i32.const 0))))
      (loop $check
        (if (i32.eqz (call $initialization-current-p (array.get $initialization-bundle (local.get $bundle) (local.get $i)) (local.get $dispatch)))
          (then (global.set $initialization-headers (ref.null $objects)) (return (i32.const 0))))
        (local.set $i (i32.add (local.get $i) (i32.const 1)))
        (br_if $check (i32.lt_u (local.get $i) (array.len (local.get $bundle)))))
      (return (i32.const 1))))))
  #@(if (i32.ne (i32.and (global.get $initialization-standard) (local.get $needed)) (local.get $needed))
    (then
      (local.set $scoped (call $initialization-scoped-headers (local.get $class) (local.get $needed) (local.get $headers)))
      (if (ref.is_null (local.get $scoped)) (then (return (i32.const 0))))
      (local.set $headers (ref.as_non_null (local.get $scoped)))))
  #@(loop $operation
      (if (i32.eqz (local.get $needed)) (then (return (i32.const 1))))
      (local.set $proof (ref.cast (ref $initialization-check) (array.get $objects (local.get $headers)
        (i32.add (i32.const ,(length *initialization-roots*)) (i32.ctz (local.get $needed))))))
      ;; Metadata roots can change independently of the epoch. Rebuild
      ;; after a miss without resuming the interrupted observation.
      (if (i32.eqz (call $initialization-current-p (local.get $proof) (local.get $dispatch)))
        (then (global.set $initialization-headers (ref.null $objects)) (return (i32.const 0))))
      (local.set $needed (i32.and (local.get $needed) (i32.sub (local.get $needed) (i32.const 1))))
      (br $operation))
  #@(i32.const 0))

(define-runtime-function $exact-clos-instance-p (($object :nullable-object) ($name :nullable-object)) (i32)
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $object))) (then (return (i32.const 0))))
  #@(if (i32.ne (call $tag (local.get $object)) (i32.const 23)) (then (return (i32.const 0))))
  #@(ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))) (call $named-class (local.get $name))))

(defun initialization-tag-ranges ()
  ;; Each positive entry covers whole target representation kinds. The
  ;; high byte is the first tag, the low byte the distance to the last.
  ;; Zero leaves a more specific test or the ordinary protocol in charge.
  (let ((ranges (make-array (length *runtime-symbols*) :initial-element 0))
        (numbers '((:integer integer signed-byte) (:ratio ratio) (:complex complex)
                   (:single-float single-float) (:double-float double-float))))
    (dolist (entry (append numbers
                    '((:cons cons) (:function function) (:character character base-char)
                      (:vector simple-vector) (:package package) (:hash-table hash-table)
                      (:pathname pathname) (:random-state random-state) (:readtable readtable)
                      (:restart restart) (:two-way-stream two-way-stream) (:synonym-stream synonym-stream)
                      (:broadcast-stream broadcast-stream) (:file-stream file-stream)
                      (:concatenated-stream concatenated-stream) (:echo-stream echo-stream))))
      (dolist (name (cdr entry))
        (setf (aref ranges (runtime-symbol-id name)) (ash (runtime-object-tag (car entry)) 8))))
    (dolist (name '(short-float long-float))
      (setf (aref ranges (runtime-symbol-id name)) (ash (miricl-compiler::native-float-type-precision name) 8)))
    (dolist (name '(rational real float number))
      (let* ((tags (loop for (kind type) in numbers
                         when (miricl-compiler::hir-type-proves-p type name)
                           collect (runtime-object-tag kind)))
             (first (reduce #'min tags)) (span (- (reduce #'max tags) first)))
        (assert (loop for tag from first to (+ first span) always (member tag tags)))
        (setf (aref ranges (runtime-symbol-id name)) (logior (ash first 8) span))))
    ranges))

;; ID names an authenticated bootstrap symbol and VALUE has passed physical
;; validation. Only prove stable memberships since templates retain defaults.
;; A writer can hold a selected location, so neither outcome may signal,
;; poll or call Lisp. User types and mutable tests such as KEYWORD miss.
(define-runtime-function $initialization-predicate (($id i32) ($value :nullable-object)) (i32)
  (:locals ($bits i64) ($kind i32) ($range i32))
  #@(if (i32.eq (local.get $id) (i32.const 1)) (then (return (i32.const 1))))
  ;; Only request a tag when needed. Packed vector predicates can use the
  ;; validated representation without checking storage capacity again.
  #@(local.set $range (array.get $digits (global.get $initialization-tag-ranges) (local.get $id)))
  #@(if (local.get $range)
    (then (return (i32.le_u (i32.sub (call $tag (local.get $value)) (i32.shr_u (local.get $range) (i32.const 8)))
      (i32.and (local.get $range) (i32.const 255))))))
  ;; $array-kind can signal on malformed flags even after header admission.
  #@(if (ref.test (ref $array) (local.get $value))
    (then (if (i32.gt_u (call $array-flags-kind (struct.get $obj $n (ref.cast (ref $array) (local.get $value))))
                        (i32.const 38)) (then (return (i32.const 0))))))
  (wat-symbol-case #@(local.get $id)
    (null #@(return (ref.is_null (local.get $value))))
    (atom #@(return (i32.eqz (ref.test (ref $cons) (local.get $value)))))
    (list #@(return (i32.or (ref.is_null (local.get $value)) (ref.test (ref $cons) (local.get $value)))))
    (symbol #@(return_call $symbolp (local.get $value)))
    (boolean #@(return (i32.or (ref.is_null (local.get $value))
      (ref.eq (local.get $value) (call $symbol (i32.const 1))))))
    ((fixnum bit unsigned-byte bignum)
      ;; A failed scalar decode cannot establish BIGNUM. Check a boxed
      ;; scalar's payload and sign together, including for UNSIGNED-BYTE.
      #@(if (call $scalar-integer-p (local.get $value))
        (then
          (call $decode-scalar-integer (local.get $value))
          (local.set $kind) (local.set $bits)
          (if (local.get $kind) (then (return (i32.const 0))))
          (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'bit)))
            (then (return (i64.le_u (local.get $bits) (i64.const 1)))))
          (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unsigned-byte)))
            (then (return (i64.ge_s (local.get $bits) (i64.const 0)))))
          (return (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'fixnum))))))
      #@(if (i32.ne (call $tag (local.get $value)) (i32.const ,(runtime-object-tag :integer))) (then (return (i32.const 0))))
      #@(if (ref.is_null (struct.get $obj $digits (ref.cast (ref $obj) (local.get $value))))
        (then (return (i32.const 0))))
      #@(return (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'bignum)))
        (i32.and (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'unsigned-byte)))
          (i32.eq (call $value-n (local.get $value)) (i32.const 1))))))
    (standard-char
      #@(if (i32.ne (call $tag (local.get $value)) (i32.const ,(runtime-object-tag :character))) (then (return (i32.const 0))))
      #@(local.set $kind (call $value-n (local.get $value)))
      #@(return (i32.or (i32.eq (local.get $kind) (i32.const 10))
        (i32.le_u (i32.sub (local.get $kind) (i32.const 32)) (i32.const 94)))))
    (logical-pathname
      #@(if (i32.ne (call $tag (local.get $value)) (i32.const ,(runtime-object-tag :pathname))) (then (return (i32.const 0))))
      #@(return (i32.eq (call $value-n (local.get $value)) (i32.const 1))))
    ;; Gray instances require live dispatch even when other calls hit.
    (stream #@(return_call $streamp-native (local.get $value)))
    (string-stream
      #@(if (i32.eq (call $tag (local.get $value)) (i32.const ,(runtime-object-tag :input-stream))) (then (return (i32.const 1))))
      #@(if (i32.ne (call $tag (local.get $value)) (i32.const ,(runtime-object-tag :report-stream))) (then (return (i32.const 0))))
      ;; CLOSE changes the closed flag, leaving the console marker intact.
      #@(if (i32.eqz (call $lisp-value-p (struct.get $obj $c (ref.cast (ref $obj) (local.get $value)))))
        (then (return (i32.const 0))))
      #@(return (i32.eqz (call $console-stream-p (local.get $value)))))
    (array #@(return_call $arrayp-native (local.get $value)))
    (simple-array #@(return_call $array-simple-p (local.get $value)))
    (vector #@(return_call $vectorp-native (local.get $value)))
    (sequence #@(return (i32.or (call $vectorp-native (local.get $value))
      (i32.or (ref.is_null (local.get $value)) (ref.test (ref $cons) (local.get $value))))))
    ((string simple-string)
      #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'simple-string)))
        (then (if (i32.eqz (call $array-simple-p (local.get $value))) (then (return (i32.const 0))))))
      #@(return_call $stringp-native (local.get $value)))
    ((base-string simple-base-string bit-vector simple-bit-vector)
      #@(if (i32.eqz (call $vectorp-native (local.get $value))) (then (return (i32.const 0))))
      (wat-symbol-branch '(local.get $id) '(simple-base-string simple-bit-vector)
        (wat-fragment #@(if (i32.eqz (call $array-simple-p (local.get $value))) (then (return (i32.const 0))))))
      #@(local.set $kind (call $array-kind (local.get $value)))
      (wat-symbol-branch '(local.get $id) '(bit-vector simple-bit-vector)
        (wat-fragment #@(return (i32.eq (local.get $kind) (i32.const 2)))))
      ;; NIL-element strings do not have BASE-CHAR specialization.
      #@(return (i32.eq (local.get $kind) (i32.const 1)))))
  #@(i32.const 0))

(define-runtime-function $initialization-value-proven-p (($value :nullable-object) ($type :nullable-object)) (i32)
  (:locals ($id i32) ($header (ref $obj)))
  ;; Authenticate the bootstrap symbol before using its ID. NIL is empty.
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $type))))
    (local.set $header (ref.cast (ref $obj) (local.get $type)))
    (br_if $miss (i32.ne ,(wat-header-kind '(local.get $header)) (i32.const ,(runtime-object-tag :symbol))))
    (local.set $id (struct.get $obj $n (local.get $header)))
    (br_if $miss (i32.ge_u (i32.sub (local.get $id) (i32.const 1)) (i32.const ,(1- (length *runtime-symbols*)))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (global.get $symbols) (local.get $id)) (local.get $type))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value))))
    (return (i32.eq (call $initialization-predicate (local.get $id) (local.get $value)) (i32.const 1))))
  #@(i32.const 0))

;; Runtime metaobjects have separately owned property storage for dispatch.
;; Check the complete CPL once, including the built-in allocation exclusion.
;; Resolve the excluded classes once per walk, outside the ancestor loop.
(define-runtime-function $ordinary-dense-class-p (($class :nullable-object)) (i32)
  (:locals ($scan :nullable-object) ($ancestor :nullable-object) ($count i32)
           ($class-meta :nullable-object) ($method-meta :nullable-object) ($generic-meta :nullable-object)
           ($slot-meta :nullable-object) ($combination-meta :nullable-object) ($specializer-meta :nullable-object)
           ($builtin-meta :nullable-object))
  #@(block $miss
    (br_if $miss (ref.is_null (call $instance-header (local.get $class))))
    (br_if $miss (i32.ne (call $constructor-class-match (call $dispatch-class-known (local.get $class))
      (call $named-class ,(clos-library-reference 'standard-class))) (i32.const 1)))
    (call $checked-structure-properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
      ,(clos-library-reference :finalized) ,(clos-library-reference :cpl) (i32.const 1))
    (local.set $scan)
    (br_if $miss (ref.is_null))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
    (br_if $miss (i32.eqz (ref.eq (local.get $class) (call $car (local.get $scan)))))
    ,@(loop for name in '(class method generic-function slot-definition method-combination specializer built-in-class)
            for meta in '($class-meta $method-meta $generic-meta $slot-meta $combination-meta $specializer-meta $builtin-meta)
            collect `(local.set ,meta (call $named-class ,(clos-library-reference name))))
    (br_if $miss (ref.is_null (call $instance-header (local.get $builtin-meta))))
    (loop $ancestor-loop
      (br_if $miss (i32.eq (local.get $count) (i32.const 64)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $ancestor (br_on_null $miss (call $instance-header (call $car (local.get $scan)))))
      ,@(loop for meta in '($class-meta $method-meta $generic-meta $slot-meta $combination-meta $specializer-meta $builtin-meta)
              collect `(br_if $miss (ref.eq (local.get $ancestor) (local.get ,meta))))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan)))
      (br_if $ancestor-loop (i32.eqz (ref.is_null (local.get $scan)))))
    (return (ref.eq (local.get $ancestor)
      (call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id t))))))
  #@(i32.const 0))

;; Standard slot operations resolve a shared cell or a local 1-based array
;; index immediately before use, after any extensible metadata operations.
(define-runtime-function $slot-location-value (($object :nullable-object) ($location :nullable-object)) (:nullable-object)
  #@(call $checked-vector-value
    (if (result (ref null eq)) (ref.test (ref i31) (local.get $location))
      (then (array.get $objects (call $checked-location-values (local.get $object) (local.get $location))
        (i31.get_u (ref.cast (ref i31) (local.get $location)))))
      (else (call $car (local.get $location))))))

(define-runtime-function $checked-location-values (($object :nullable-object) ($location :nullable-object)) ((ref $objects))
  (:locals ($values (ref null $objects)) ($index i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $obj) (local.get $object))) :malformed-form)
  #@(local.set $values (call $dense-values (ref.cast (ref $obj) (local.get $object))))
  (wat-fail-when #@(ref.is_null (local.get $values)) :malformed-form)
  #@(local.set $index (i31.get_u (ref.cast (ref i31) (local.get $location))))
  (wat-fail-when #@(i32.or (i32.eqz (local.get $index)) (i32.ge_u (local.get $index) (array.len (local.get $values)))) :malformed-form)
  #@(ref.as_non_null (local.get $values)))

(define-runtime-function $checked-slot-cell (($cell :nullable-object)) (:nullable-object)
  ;; A shared-cell reference or property-list tail cannot supply a packed
  ;; slot index, including when it comes from a restored accessor.
  (wat-fail-when #@(i32.eqz (ref.test (ref null $cons) (local.get $cell))) :malformed-form)
  #@(local.get $cell))

(define-runtime-function $store-slot-location (($object :nullable-object) ($location :nullable-object) ($value :nullable-object)) ()
  #@(drop (call $checked-vector-value (local.get $value)))
  #@(if (ref.test (ref i31) (local.get $location))
    (then (array.set $objects (call $checked-location-values (local.get $object) (local.get $location))
      (i31.get_u (ref.cast (ref i31) (local.get $location))) (local.get $value)) (return)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $location))) :malformed-form)
  #@(struct.set $cons $car (ref.cast (ref $cons) (local.get $location)) (local.get $value)))

(define-runtime-function $instance-slot-location (($object :nullable-object) ($name :nullable-object)) (:nullable-object)
  (:locals ($offset i32))
  #@(if (ref.test (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))
    (then
      (drop (call $dense-values (ref.cast (ref $obj) (local.get $object))))
      (local.set $offset (call $dense-slot-index (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))) (local.get $name)))
      (if (local.get $offset) (then (return (ref.i31 (local.get $offset)))))
      (return (ref.null eq))))
  #@(call $forget-structure-properties (ref.cast (ref $obj) (local.get $object)))
  #@(call $checked-slot-cell (call $method-property-cell (ref.cast (ref $obj) (local.get $object)) (local.get $name))))

(define-runtime-function $initialization-slot-cell
    (($class :nullable-object) ($object :nullable-object) ($slot :nullable-object) ($needed i32)) (:nullable-object)
  (:locals ($descriptor (ref $objects)) ($layout :nullable-object) ($name :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $class) ,(clos-library-reference 'standard-class))))
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $slot) ,(clos-library-reference 'standard-effective-slot-definition))))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $object))))
    (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))) (local.get $class))))
    (br_if $miss (i32.eqz (call $initialization-protocol-p (local.get $needed) (local.get $class))))
    (br_if $miss (ref.is_null ,(clos-default-get #@(local.get $class) :finalized)))
    (br_if $miss (ref.is_null (call $dense-values (ref.cast (ref $obj) (local.get $object)))))
    (local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))))
    (local.set $layout ,(clos-default-get #@(local.get $class) :slots))
    (br_if $miss (ref.is_null (local.get $layout)))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $descriptor) (i32.const 0)) (local.get $layout))))
    (br_if $miss (i32.eqz (ref.eq ,(clos-default-get #@(local.get $slot) :allocation) ,(clos-library-reference :instance))))
    ;; A caller may present another class's slot. The standard operation uses
    ;; the supplied slot's name, never its unauthenticated ordinal location.
    (local.set $name ,(clos-default-get #@(local.get $slot) :name))
    (return (call $instance-slot-location (local.get $object) (local.get $name))))
  #@(ref.null eq))

(define-runtime-function $standard-slot-cell
    (($object :nullable-object) ($slot :nullable-object)) (:nullable-object)
  (:locals ($allocation :nullable-object) ($owner :nullable-object) ($name :nullable-object))
  #@(local.set $object (call $instance-slot-storage (local.get $object)))
  #@(drop (call $clos-meta-value (local.get $object) ,(clos-library-reference '%layout)))
  #@(drop (call $ensure-instance-layout (local.get $object)))
  #@(local.set $allocation ,(clos-default-call 'slot-definition-allocation (list #@(local.get $slot))))
  #@(local.set $name ,(clos-default-call 'slot-definition-name (list #@(local.get $slot))))
  #@(if (ref.eq (local.get $allocation) ,(clos-library-reference :class))
    (then (local.set $owner ,(clos-default-get #@(local.get $slot) :owner))
      (return (call $checked-slot-cell (call $property-cell ,(clos-default-get #@(local.get $owner) :shared-slots) (local.get $name))))))
  #@(call $instance-slot-location (local.get $object) (local.get $name)))

(define-runtime-function $standard-slot-call (($op i32) ($args :nullable-object) ($count i32)) (:nullable-object)
  (:locals ($class :nullable-object) ($object :nullable-object) ($slot :nullable-object)
           ($storage :nullable-object) ($cell :nullable-object) ($name :nullable-object) ($value :nullable-object) ($result :nullable-object))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-set-slot-value)))
    (then ,(wat-arity 4 4 #@(local.get $count))
      (local.set $value (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args))))
    (else ,(wat-arity 3 3 #@(local.get $count))))
  #@(local.set $class (call $car (local.get $args)))
  #@(local.set $object (call $car (call $cdr (local.get $args))))
  #@(local.set $slot (call $car (call $cdr (call $cdr (local.get $args)))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-set-slot-value)))
    (then (call $check-type (local.get $value)
      ,(clos-default-call 'slot-definition-type (list #@(local.get $slot))))))
  #@(local.set $storage (call $instance-slot-storage (local.get $object)))
  #@(local.set $cell (call $standard-slot-cell (local.get $object) (local.get $slot)))
  #@(block $done
    (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-slot-value)))
      (then
        (if (i32.or (ref.is_null (local.get $cell))
              (ref.eq (call $slot-location-value (local.get $storage) (local.get $cell)) ,(clos-library-reference '%slot-unbound-marker)))
          (then (return ,(clos-default-call 'slot-unbound
            (list #@(local.get $class) #@(local.get $object)
              (clos-default-call 'slot-definition-name (list #@(local.get $slot))))))))
        (local.set $result (call $slot-location-value (local.get $storage) (local.get $cell))) (br $done)))
    (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-slot-boundp)))
      (then (local.set $result (call $bool (i32.and (i32.eqz (ref.is_null (local.get $cell)))
        (i32.eqz (ref.eq (call $slot-location-value (local.get $storage) (local.get $cell)) ,(clos-library-reference '%slot-unbound-marker))))))
        (br $done)))
    (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-slot-makunbound)))
      (then
        (if (i32.eqz (ref.is_null (local.get $cell)))
          (then (call $store-slot-location (local.get $storage) (local.get $cell)
            ,(clos-library-reference '%slot-unbound-marker))))
        (local.set $result (local.get $object)) (br $done)))
    (if (ref.is_null (local.get $cell))
      (then
        (local.set $name ,(clos-default-call 'slot-definition-name (list #@(local.get $slot))))
        (drop ,(clos-default-call '%%put (list #@(call $instance-slot-storage (local.get $object)) #@(local.get $name) #@(local.get $value)))))
      (else (call $store-slot-location (local.get $storage) (local.get $cell) (local.get $value))))
    (local.set $result (local.get $value)))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $standard-allocate-storage (($class :nullable-object)) (:nullable-object)
  (:locals ($slots :nullable-object) ($slot :nullable-object) ($storage :nullable-object)
           ($tail :nullable-object) ($pair :nullable-object) ($name :nullable-object)
           ($layout :nullable-object) ($object :nullable-object) ($candidate (ref $objects)) ($packed i32)
           ($locations (ref null $objects)) ($location i32) ($indexed i32) ($count i32))
  #@(call $check-type (local.get $class) ,(clos-library-reference 'class))
  #@(local.set $slots ,(clos-default-call 'class-slots (list #@(local.get $class))))
  #@(local.set $count (call $checked-apply-count (local.get $slots)))
  (wat-fail-when #@(i32.ge_u (local.get $count) (i32.const 2147483647)) :allocation)
  #@(local.set $layout (local.get $slots))
  #@(if (ref.is_null (local.get $layout))
    (then (local.set $layout ,(clos-default-get #@(local.get $class) :empty-layout))))
  ;; Slot metadata methods may run Lisp. Keep their callbacks from changing
  ;; the validated iteration spine or exceeding the index allocation.
  #@(local.set $slots (call $copy-checked-spine (local.get $slots)))
  #@(local.set $indexed (i32.const 1))
  #@(local.set $packed (call $ordinary-dense-class-p (local.get $class)))
  #@(if (local.get $packed)
    (then (local.set $locations (array.new_default $objects (i32.add (i32.const 1) (local.get $count))))
      (array.set $objects (local.get $locations) (i32.const 0) (local.get $layout)))
    (else (local.set $tail (call $cons (local.get $layout) (ref.null eq)))
      (local.set $storage (call $cons ,(clos-library-reference '%layout) (local.get $tail)))))
  (wat-list-loop ($slots)
    #@(local.set $slot (call $car (local.get $slots)))
    #@(if (ref.eq ,(clos-default-call 'slot-definition-allocation (list #@(local.get $slot)))
          ,(clos-library-reference :instance))
      (then
        (local.set $name ,(clos-default-call 'slot-definition-name (list #@(local.get $slot))))
        (if (local.get $packed)
          (then
            (if (i32.eqz (call $eql ,(clos-default-get #@(local.get $slot) :location) (call $int (local.get $location))))
              (then (local.set $indexed (i32.const 0))))
            (local.set $location (i32.add (local.get $location) (i32.const 1)))
            (array.set $objects (local.get $locations) (local.get $location) (local.get $name)))
          (else
            (local.set $pair (call $cons ,(clos-library-reference '%slot-unbound-marker) (ref.null eq)))
            (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (call $cons (local.get $name) (local.get $pair)))
            (local.set $tail (local.get $pair)))))))
  #@(if (i32.eq (call $tag (local.get $layout)) (i32.const 7))
    (then (call $check-apply-list (local.get $layout))))
  ;; The effective slots may include shared slots. Save precisely the names
  ;; returned by the allocation protocol; metadata accessors can run Lisp.
  #@(if (local.get $packed)
    (then
      (local.set $candidate (ref.as_non_null (local.get $locations)))
      (if (i32.ne (local.get $count) (local.get $location))
        (then
          (local.set $candidate (array.new_default $objects (i32.add (local.get $location) (i32.const 1))))
          (array.copy $objects $objects (local.get $candidate) (i32.const 0) (local.get $locations) (i32.const 0)
            (array.len (local.get $candidate)))))
      ;; The MOP may give an effective slot another name, allocation, or
      ;; location, or change the class while a getter runs. Use the captured
      ;; names for that object without publishing an ordinal layout.
      (block $named
        (br_if $named (i32.eqz (local.get $indexed)))
        (br_if $named (i32.eqz (call $ordinary-dense-class-p (local.get $class))))
        (br_if $named (i32.eqz (call $dense-layout-names-match (local.get $candidate)
          ,(clos-library-reference :name) ,(clos-library-reference :allocation)
          ,(clos-library-reference :instance) ,(clos-library-reference :class))))
        (local.set $candidate (call $publish-dense-descriptor (local.get $class) (local.get $candidate)))
        (call $clear-values) (return (call $new-dense-instance (local.get $class) (local.get $candidate))))
      (local.set $object (call $new-dense-instance (local.get $class) (local.get $candidate)))
      (drop (call $materialize-instance-slots (ref.cast (ref $obj) (local.get $object))))
      (call $clear-values) (return (local.get $object))))
  #@(local.set $object (call $node (i32.const 23) (i32.const 0) (local.get $class) (local.get $storage)
    (ref.null eq)))
  #@(call $clear-values)
  #@(local.get $object))


(define-runtime-function $clos-method-metadata-function () (:nullable-object)
  #@(if (ref.is_null (global.get $clos-method-metadata-function))
    (then (global.set $clos-method-metadata-function
      (call $node (i32.const 8)
        (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%clos-method-metadata)))
        (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(global.get $clos-method-metadata-function))

;; One checked representation/protocol operation per callback. All selection,
;; argument traversal, copying and initialization order live in the CL workers.
(define-runtime-function $clos-method-metadata-call (($args :nullable-object)) (:nullable-object)
  (wat-arity 3 3 #@(call $checked-apply-count (local.get $args)))
  #@(return_call $clos-method-metadata-value (call $car (local.get $args))
    (call $car (call $cdr (local.get $args))) (call $car (call $cdr (call $cdr (local.get $args))))))

(define-runtime-function $clos-method-metadata-value
    (($selector-value :nullable-object) ($object :nullable-object) ($extra :nullable-object)) (:nullable-object)
  (:locals ($selector i32) ($count i32) ($data (ref $vector)) ($cell :nullable-object))
  #@(local.set $selector (call $natural-count (local.get $selector-value)))
  #@(if (i32.eq (local.get $selector) (i32.const 0))
    (then (return ,(clos-default-call 'class-finalized-p (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 1))
    (then (return ,(clos-default-call 'finalize-inheritance (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 2))
    (then (return ,(clos-default-call 'class-default-initargs (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 3))
    (then (return ,(clos-default-call 'class-slots (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 15))
    (then (return (call $clos-meta-value (local.get $object)
      (if (result (ref null eq)) (ref.is_null (local.get $extra))
        (then ,(clos-library-reference :slots)) (else ,(clos-library-reference :default-initargs)))))))
  #@(if (i32.eq (local.get $selector) (i32.const 16))
    (then (return (call $bool (ref.eq (call $dispatch-class (local.get $object))
      ,(clos-default-call 'find-class (list (clos-library-reference 'forward-referenced-class))))))))
  #@(if (i32.eq (local.get $selector) (i32.const 17))
    (then (return ,(clos-default-call 'error
      (list (wat-text-literal "Class ~S has not been finalized.")
        (clos-default-call 'class-name (list #@(local.get $object))))))))
  #@(if (i32.eq (local.get $selector) (i32.const 18))
    (then
      (call $require-cpl-class (local.get $object))
      (local.set $object ,(clos-default-call 'class-direct-superclasses (list #@(local.get $object))))
      (call $clos-copy-spine (local.get $object))
      (local.set $count) (local.set $extra)
      (if (local.get $count)
        (then (local.set $extra ,(clos-default-call '%copy-checked-spine
          (list #@(local.get $object) (wat-text-literal "direct superclass list"))))))
      ;; Validate each key before the kernel indexes it or calls a MOP
      ;; reader on it. The snapshot is private and its spine is finite.
      (local.set $object (local.get $extra))
      (block $checked (loop $parent
        (br_if $checked (ref.is_null (local.get $object)))
        (call $require-cpl-class (call $car (local.get $object)))
        (local.set $object (call $cdr (local.get $object))) (br $parent)))
      (return (local.get $extra))))
  #@(if (i32.eq (local.get $selector) (i32.const 19))
    (then (return ,(clos-default-call 'error
      (list (wat-text-literal "Inconsistent class precedence for ~S.")
        (clos-default-call 'class-name (list #@(local.get $object))))))))
  #@(if (i32.eq (local.get $selector) (i32.const 4))
    (then
      (if (i32.and (call $initialization-protocol-p (i32.const ,(initialization-mask 'slot-definition-name)) (ref.null eq))
            (call $exact-clos-instance-p (local.get $object) ,(clos-library-reference 'standard-effective-slot-definition)))
        (then (return ,(clos-default-get #@(local.get $object) :name))))
      (return ,(clos-default-call 'slot-definition-name (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 5))
    (then
      (if (i32.and (call $initialization-protocol-p (i32.const ,(initialization-mask 'slot-definition-initargs)) (ref.null eq))
            (call $exact-clos-instance-p (local.get $object) ,(clos-library-reference 'standard-effective-slot-definition)))
        (then (return ,(clos-default-get #@(local.get $object) :initargs))))
      (return ,(clos-default-call 'slot-definition-initargs (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 7))
    (then
      (if (i32.and (call $initialization-protocol-p (i32.const ,(initialization-mask 'slot-definition-initfunction)) (ref.null eq))
            (call $exact-clos-instance-p (local.get $object) ,(clos-library-reference 'standard-effective-slot-definition)))
        (then (return ,(clos-default-get #@(local.get $object) :initfunction))))
      (return ,(clos-default-call 'slot-definition-initfunction (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 14))
    (then (return (call $bool (i32.eq (call $tag (local.get $object)) (i32.const 8))))))
  #@(if (i32.eq (local.get $selector) (i32.const 11))
    (then (return (call $dispatch-class (local.get $object)))))
  #@(if (i32.or (i32.eq (local.get $selector) (i32.const 9))
                (i32.eq (local.get $selector) (i32.const 10)))
    (then
      ;; LENGTH validates dotted and cyclic spines while counting. Reuse that
      ;; checked count for both the initarg parity check and the result.
      (local.set $count (call $length (local.get $object)))
      ,(wat-fail-when #@(i32.and (i32.eq (local.get $selector) (i32.const 10))
                        (i32.and (local.get $count) (i32.const 1)))
                       :wrong-arity :odd-keyword-count #@(call $int (local.get $count)))
      (return (call $int (local.get $count)))))
  #@(if (i32.eq (local.get $selector) (i32.const 12))
    (then (return ,(clos-default-call 'error
      (list (clos-library-reference 'simple-type-error) (clos-library-reference :datum) #@(local.get $object)
            (clos-library-reference :expected-type) #@(ref.null eq)
            (clos-library-reference :format-control) (wat-text-literal "Malformed CLOS initialization metadata.")
            (clos-library-reference :format-arguments) #@(ref.null eq))))))
  #@(if (i32.eq (local.get $selector) (i32.const 13))
    (then
      (if (ref.is_null (local.get $extra))
        (then (return ,(clos-default-call 'slot-definition-name (list #@(local.get $object))))))
      (return ,(clos-default-get #@(local.get $object) :name))))
  #@(if (i32.or (i32.eq (local.get $selector) (i32.const 6))
                (i32.eq (local.get $selector) (i32.const 8)))
    (then
      (if (i32.ne (call $tag (local.get $object)) (i32.const 34))
        (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'simple-vector)))))
      (local.set $data (call $vector-data (local.get $object)))
      (if (i32.ne (call $vector-length (local.get $data)) (i32.const 3))
        (then (call $type-fail (local.get $object)
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'simple-vector)))
            (call $cons (call $int (i32.const 3)) (ref.null eq)))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (local.set $cell (call $initialization-slot-cell
        ,@(loop for i below 3 collect `(array.get $vector (local.get $data) (i32.const ,i)))
        (select (i32.const ,(initialization-mask 'class-slots 'class-finalized-p 'slot-definition-name
                                'slot-definition-allocation 'slot-boundp-using-class))
                (i32.const ,(initialization-mask 'class-slots 'class-finalized-p 'slot-definition-name
                                'slot-definition-allocation 'slot-definition-type '(setf slot-value-using-class)))
                (i32.eq (local.get $selector) (i32.const 6)))))
      (if (i32.eqz (ref.is_null (local.get $cell)))
        (then
          (if (i32.eq (local.get $selector) (i32.const 6))
            (then (return (call $bool (i32.eqz (ref.eq (call $slot-location-value (array.get $vector (local.get $data) (i32.const 1)) (local.get $cell)) ,(clos-library-reference '%slot-unbound-marker)))))))
          ;; A type predicate may run Lisp and replace the layout. Choose the
          ;; normal checked setter before evaluating any such predicate.
          (if (call $initialization-value-proven-p (local.get $extra) ,(clos-default-get #@(array.get $vector (local.get $data) (i32.const 2)) :type))
            (then (call $store-slot-location (array.get $vector (local.get $data) (i32.const 1)) (local.get $cell) (local.get $extra))
              (return (local.get $extra))))))
      (if (i32.eq (local.get $selector) (i32.const 6))
        (then (return ,(clos-default-call 'slot-boundp-using-class
          (loop for i below 3 collect #@(array.get $vector (local.get $data) (i32.const ,i)))))))
      (return (call $callback4
        (call $fdefinition ,(clos-default-arguments
          (list (clos-library-reference 'setf) (clos-library-reference 'slot-value-using-class))))
        (local.get $extra)
        ,@(loop for i below 3 collect `(array.get $vector (local.get $data) (i32.const ,i)))))))
  (wat-fail :malformed-form)
  #@(unreachable))

;; The private WAT ingresses below supply the saved immutable metadata
;; callback. Prove its uses through the CL workers while preserving the
;; checked service and every dynamic MOP call inside it.
(defun $clos-class-precedence-cl ()
  (runtime-function-definition '$clos-class-precedence-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-class-precedence-cl 'miricl-runtime:clos-class-precedence-value
      :interruptible t :fixed-callbacks '((1 %%clos-method-metadata))))))
(defun $clos-class-slots-cl ()
  (runtime-function-definition '$clos-class-slots-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-class-slots-cl 'miricl-runtime:clos-class-slots-value
      :fixed-callbacks '((1 %%clos-method-metadata))))))
(defun $clos-class-default-initargs-cl ()
  (runtime-function-definition '$clos-class-default-initargs-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-class-default-initargs-cl 'miricl-runtime:clos-class-default-initargs-value
      :fixed-callbacks '((1 %%clos-method-metadata))))))
(defun $clos-default-initargs-cl ()
  (runtime-function-definition '$clos-default-initargs-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-default-initargs-cl 'miricl-runtime:clos-default-initargs-value
      :fixed-callbacks '((2 %%clos-method-metadata))))))
(defun $clos-shared-initialize-cl ()
  (runtime-function-definition '$clos-shared-initialize-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-shared-initialize-cl 'miricl-runtime:clos-shared-initialize-value
      :fixed-callbacks '((3 %%clos-method-metadata))))))
(defun $clos-find-slot-cl ()
  (runtime-function-definition '$clos-find-slot-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-find-slot-cl 'miricl-runtime:clos-find-slot-value
      :fixed-callbacks '((3 %%clos-method-metadata))))))

(define-runtime-function $constructor-find-plan
    (($class :nullable-object) ($args :nullable-object) ($class-only i32)) ((ref null $constructor-plan))
  (:locals ($base i32) ($position i32) ($entry :nullable-object) ($plan (ref $constructor-plan)))
  #@(block $miss
    (br_if $miss (ref.is_null (global.get $constructor-plans)))
    (br_if $miss (i32.eqz (ref.eq (global.get $constructor-plan-version) (global.get $generic-dispatch-version))))
    (local.set $base (call $constructor-plan-base (local.get $class)))
    (loop $entries
      (br_if $miss (i32.eq (local.get $position) (i32.const 8)))
      (local.set $entry (array.get $objects (ref.as_non_null (global.get $constructor-plans))
                        (i32.add (local.get $base) (local.get $position))))
      (br_if $miss (ref.is_null (local.get $entry)))
      (local.set $plan (ref.cast (ref $constructor-plan) (local.get $entry)))
      (if (ref.eq (struct.get $constructor-plan $class (local.get $plan)) (local.get $class))
        (then
          (if (local.get $class-only) (then (return (local.get $plan))))
          (if (call $constructor-arguments-match-p (struct.get $constructor-plan $keys (local.get $plan)) (local.get $args))
            (then (return (local.get $plan))))))
      (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $entries)))
  #@(ref.null $constructor-plan))

;; The selected SHARED primary needs only the live storage and slot
;; protocol. The standard INITIALIZE primary must additionally prove that
;; SHARED would select just this primary for the actual class and T.
(define-runtime-function $shared-plan-fill
    (($object :nullable-object) ($selector :nullable-object) ($args :nullable-object) ($from-initialize i32)) (i32)
  (:locals ($class :nullable-object) ($plan (ref $constructor-plan)) ($descriptor (ref $objects))
           ($values (ref $objects)) ($packet (ref $objects)) ($scan :nullable-object)
           ($arity i32) ($position i32))
  #@(block $miss
    (br_if $miss (ref.is_null (call $instance-header (local.get $object))))
    (local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))))
    (local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))))
    (br_if $miss (i32.gt_u (i32.sub (array.len (local.get $descriptor)) (i32.const 1)) (i32.const 64)))
    (local.set $values (br_on_null $miss (call $constructor-residual-values
      (local.get $class) (ref.cast (ref $obj) (local.get $object)) (local.get $descriptor)
      (array.get $objects (local.get $descriptor) (i32.const 0)))))
    (if (local.get $from-initialize)
      (then
        ;; The proof has no dependence on initarg keys. CALL-NEXT-METHOD
        ;; may have supplied different arguments. Read those below.
        (local.set $plan (br_on_null $miss (call $constructor-find-plan
          (local.get $class) (local.get $args) (i32.const 1))))
        (br_if $miss (i32.eqz (ref.eq (local.get $descriptor) (struct.get $constructor-plan $descriptor (local.get $plan)))))
        (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $descriptor) (i32.const 0))
          (struct.get $constructor-plan $layout (local.get $plan)))))
        (br_if $miss (i32.eqz (call $constructor-binding-current
          (br_on_null $miss (struct.get $constructor-plan $shared (local.get $plan)))))))
      (else
        (br_if $miss (i32.eqz (ref.eq (local.get $descriptor)
          (call $dense-descriptor (local.get $class) (array.get $objects (local.get $descriptor) (i32.const 0))))))))
    (if (i32.eqz (ref.eq (local.get $selector) (call $symbol (i32.const 1))))
      (then (br_if $miss (i32.lt_s (call $call-next-small-list-count (local.get $selector)) (i32.const 0)))))
    ;; Snapshot actuals once, including duplicate keys and NIL values, in
    ;; the same odd-length packet used for positional initializations.
    (local.set $scan (local.get $args))
    (block $sized (loop $pair
      (br_if $sized (ref.is_null (local.get $scan)))
      (br_if $miss (i32.eq (local.get $arity) (i32.const 16)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (br_if $miss (i32.eqz (call $constructor-symbol-p (call $car (local.get $scan)))))
      (local.set $scan (call $cdr (local.get $scan)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (call $car (local.get $scan)))) :malformed-form)
      (local.set $arity (i32.add (local.get $arity) (i32.const 2)))
      (local.set $scan (call $cdr (local.get $scan))) (br $pair)))
    (local.set $packet (array.new_default $objects (i32.add (local.get $arity) (i32.const 1))))
    (array.set $objects (local.get $packet) (i32.const 0) (local.get $object))
    (block $copied (loop $copy
      (br_if $copied (ref.is_null (local.get $args)))
      (local.set $position (i32.add (local.get $position) (i32.const 1)))
      (array.set $objects (local.get $packet) (local.get $position) (call $car (local.get $args)))
      (local.set $args (call $cdr (local.get $args))) (br $copy)))
    ,(native-bounded-work-debit-wat '(array.len (local.get $descriptor)))
    (drop (call $initialize-dense-slots (local.get $class) (ref.cast (ref $obj) (local.get $object))
      (local.get $descriptor) (local.get $values) (local.get $selector) (local.get $packet) (ref.null eq) (ref.null eq)))
    (return (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $standard-shared-initialize
    (($object :nullable-object) ($slot-names :nullable-object) ($args :nullable-object)) (:nullable-object)
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(if (call $shared-plan-fill (local.get $object) (local.get $slot-names) (local.get $args) (i32.const 0))
    (then (call $clear-values) (return (local.get $object))))
  #@(return_call $shared-initialize-general (local.get $object) (local.get $slot-names) (local.get $args)))

(define-runtime-function $shared-initialize-general
    (($object :nullable-object) ($slot-names :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $clos-shared-initialize-cl
    (local.get $object) (local.get $slot-names) (local.get $args) (call $clos-method-metadata-function) (ref.null eq)))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $standard-default-initargs
    (($class :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $clos-default-initargs-cl
    (local.get $class) (local.get $args) (call $clos-method-metadata-function)))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $standard-check-initargs
    (($object :nullable-object) ($args :nullable-object) ($names :nullable-object)
     ($slot-names :nullable-object) ($previous :nullable-object)) (:nullable-object)
  (:locals ($state (ref $vector)) ($result :nullable-object))
  #@(local.set $state (call $vector-allocate (i32.const 3)))
  #@(array.set $vector (local.get $state) (i32.const 0) (local.get $names))
  #@(array.set $vector (local.get $state) (i32.const 1) (local.get $slot-names))
  #@(array.set $vector (local.get $state) (i32.const 2) (local.get $previous))
  #@(local.set $result (call $clos-check-initargs-cl (local.get $object) (local.get $args)
    (local.get $state)
    (call $clos-initarg-metadata-function)))
  #@(call $clear-values)
  #@(local.get $result))

;; A non-NIL name proves a complete standard slot plist. Only local slots
;; contribute to the descriptor. For them check the name at the actual
;; storage offset as well as the zero-based metadata location.
(define-runtime-function $constructor-layout-slot
    (($slot :nullable-object) ($descriptor (ref $objects)) ($index i32)) (:nullable-object i32)
  (:locals ($name :nullable-object) ($allocation :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $slot)
      ,(clos-library-reference 'standard-effective-slot-definition))))
    (call $checked-structure-properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot)))
      ,(clos-library-reference :name) ,(clos-library-reference :allocation) (i32.const 1))
    (local.set $allocation) (local.set $name)
    (br_if $miss (i32.eqz (call $header-symbol-p (local.get $name))))
    (if (ref.eq (local.get $allocation) ,(clos-library-reference :class))
      (then (return (local.get $name) (i32.const 0))))
    (br_if $miss (i32.eqz (ref.eq (local.get $allocation) ,(clos-library-reference :instance))))
    (br_if $miss (i32.ge_u (local.get $index) (array.len (local.get $descriptor))))
    (br_if $miss (i32.eqz (ref.eq (local.get $name) (array.get $objects (local.get $descriptor) (local.get $index)))))
    (br_if $miss (i32.eqz (ref.eq (call $constructor-property (local.get $slot) ,(clos-library-reference :location))
      (call $int (i32.sub (local.get $index) (i32.const 1))))))
    (return (local.get $name) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; Use the same first matching name as the ordinary setter. This check is
;; bounded by the 64-slot limit, even with mutable or repeated names.
(define-runtime-function $constructor-local-name
    (($slot :nullable-object) ($descriptor (ref $objects)) ($index i32)) (:nullable-object)
  (:locals ($name :nullable-object) ($local i32))
  #@(call $constructor-layout-slot (local.get $slot) (local.get $descriptor) (local.get $index))
  #@(local.set $local) #@(local.set $name)
  #@(if (i32.eqz (local.get $local)) (then (return (ref.null eq))))
  #@(if (i32.ne (local.get $index) (call $dense-slot-index (local.get $descriptor) (local.get $name)))
    (then (return (ref.null eq))))
  #@(local.get $name))

(define-runtime-function $standard-allocate-instance (($class :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object) ($slots :nullable-object) ($layout :nullable-object) ($name :nullable-object)
           ($descriptor (ref $objects)) ($count i32) ($index i32) ($local i32)
           ($seen i64) ($bit i64) ($collision i32))
  ;; Already in the standard primary, including through CALL-NEXT-METHOD.
  ;; The descriptor is a hint. Check the live class and allocation policy,
  ;; then allocate fresh unbound storage without running any initializer.
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $class-storage) (local.get $class))))
    (br_if $miss (ref.is_null (struct.get $class-storage $descriptor (ref.cast (ref $class-storage) (local.get $class)))))
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $class) ,(clos-library-reference 'standard-class))))
    (local.set $name (call $constructor-property (local.get $class) ,(clos-library-reference :name)))
    (br_if $miss (i32.eqz (call $header-symbol-p (local.get $name))))
    (br_if $miss (i32.eqz (ref.eq (local.get $class) (call $named-class (local.get $name)))))
    (br_if $miss (i32.eqz (call $initialization-protocol-p
      (i32.const ,(initialization-mask 'class-slots 'class-finalized-p 'slot-definition-name 'slot-definition-allocation))
      (local.get $class))))
    (br_if $miss (i32.eqz (call $ordinary-dense-class-p (local.get $class))))
    (local.set $slots (call $constructor-property (local.get $class) ,(clos-library-reference :slots)))
    (local.set $layout (local.get $slots))
    (if (ref.is_null (local.get $layout))
      (then
        (local.set $layout (call $constructor-property (local.get $class) ,(clos-library-reference :empty-layout)))
        (br_if $miss (i32.eqz (call $header-symbol-p (local.get $layout))))
        (br_if $miss (i32.eqz (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $layout))))))))
    (local.set $descriptor (br_on_null $miss (call $dense-descriptor (local.get $class) (local.get $layout))))
    (br_if $miss (i32.gt_u (array.len (local.get $descriptor)) (i32.const 65)))
    (local.set $index (i32.const 1))
    (block $checked (loop $next
      (br_if $checked (ref.is_null (local.get $slots)))
      (br_if $miss (i32.eq (local.get $count) (i32.const 64)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $slots))))
      (call $constructor-layout-slot (call $car (local.get $slots)) (local.get $descriptor) (local.get $index))
      (local.set $local) (local.set $name)
      (br_if $miss (ref.is_null (local.get $name)))
      ;; Distinct low bits imply distinct symbol IDs, including shared names.
      ;; A collision requires the complete existing uniqueness check.
      (local.set $bit (i64.shl (i64.const 1) (i64.extend_i32_u (call $id (local.get $name)))))
      (if (i64.ne (i64.and (local.get $seen) (local.get $bit)) (i64.const 0))
        (then (local.set $collision (i32.const 1))))
      (local.set $seen (i64.or (local.get $seen) (local.get $bit)))
      (local.set $index (i32.add (local.get $index) (local.get $local)))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $slots (call $cdr (local.get $slots))) (br $next)))
    (br_if $miss (i32.ne (local.get $index) (array.len (local.get $descriptor))))
    (if (local.get $collision) (then
      (br_if $miss (i32.eqz (call $dense-layout-names-match (local.get $descriptor)
        ,(clos-library-reference :name) ,(clos-library-reference :allocation)
        ,(clos-library-reference :instance) ,(clos-library-reference :class))))))
    ,(native-bounded-work-debit-wat '(i32.add (local.get $count) (i32.const 1)))
    (call $clear-values)
    (return (call $new-dense-instance (local.get $class) (local.get $descriptor))))
  #@(local.set $result (call $clos-allocate-instance-cl (local.get $class) (call $clos-initarg-metadata-function)))
  #@(call $clear-values)
  #@(local.get $result))

;; Constructor permissions and metadata belong to this runtime instance.
;; Selection uses the live generic and finalized CPLs. Restoring Lisp objects
;; does not restore these plans.
(define-runtime-function $constructor-property (($object :nullable-object) ($key :nullable-object)) (:nullable-object)
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $object))) (then (return (ref.null eq))))
  #@(call $car (call $call-next-property-cell
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))) (local.get $key))))

(define-runtime-function $constructor-symbol-p (($value :nullable-object)) (i32)
  #@(i32.or (ref.is_null (local.get $value)) (call $header-symbol-p (local.get $value))))

(define-runtime-function $constructor-class-match (($class :nullable-object) ($specializer :nullable-object)) (i32)
  ;; A method can have an EQL specializer. Only a known class permits
  ;; excluding a method from the initialization protocol by ancestry.
  #@(if (ref.is_null (call $constructor-property (local.get $specializer) ,(clos-library-reference :class-metaobject)))
    (then (return (i32.const -1))))
  #@(return_call $bounded-class-match (local.get $class) (local.get $specializer)))

;; Read both properties from the live class in one nonservicing walk.
;; Keep first occurrences, including NIL. Require a complete paired root
;; and CPL before either answer. -1 leaves finalization and errors to the
;; ordinary protocol and never grants a dispatch permission.
(define-runtime-function $bounded-class-match (($class :nullable-object) ($specializer :nullable-object)) (i32)
  (:locals ($scan :nullable-object) ($header (ref $obj)))
  #@(block $unknown
    (br_if $unknown (ref.is_null (call $instance-header (local.get $specializer))))
    (local.set $header (br_on_null $unknown (call $instance-header (local.get $class))))
    (call $checked-structure-properties (struct.get $obj $b (local.get $header))
      ,(clos-library-reference :finalized) ,(clos-library-reference :cpl) (i32.const 1))
    (local.set $scan)
    (br_if $unknown (ref.is_null))
    (return_call $bounded-cpl-match (local.get $header) (local.get $specializer) (local.get $scan)))
  #@(i32.const -1))

;; The caller has checked both class headers and the live :FINALIZED flag.
;; DEFSTRUCT can obtain the layout and this CPL in the same class walk.
(define-runtime-function $bounded-cpl-match
    (($class (ref $obj)) ($specializer :nullable-object) ($scan :nullable-object)) (i32)
  (:locals ($cell (ref $cons)) ($header (ref $obj)) ($remaining i32) ($found i32))
  #@(local.set $header (local.get $class))
  #@(block $unknown
    (block $invalid (result (ref null eq))
      (local.set $cell (br_on_cast_fail $invalid (ref null eq) (ref $cons) (local.get $scan)))
      (br_if $unknown (i32.eqz (ref.eq (local.get $class) (struct.get $cons $car (local.get $cell)))))
      (local.set $remaining (i32.const 64))
      (loop $ancestor
        (local.set $found (i32.or (local.get $found) (ref.eq (local.get $specializer) (local.get $header))))
        (local.set $scan (struct.get $cons $cdr (local.get $cell)))
        (if (ref.is_null (local.get $scan))
          (then
            (br_if $unknown (i32.eqz (ref.eq (local.get $header)
              (call $symbol-index-get (global.get $class-bindings) (i32.const ,(runtime-symbol-id t))))))
            (return (local.get $found))))
        (local.set $cell (br_on_cast_fail $invalid (ref null eq) (ref $cons) (local.get $scan)))
        (local.set $header (br_on_null $unknown (call $instance-header (struct.get $cons $car (local.get $cell)))))
        (br_if $ancestor (local.tee $remaining (i32.sub (local.get $remaining) (i32.const 1)))))
      (br $unknown))
    (drop))
  #@(i32.const -1))

(define-runtime-function $constructor-default-binding
    (($name :nullable-object) ($class :nullable-object) ($shared i32) ($opcode i32)) ((ref null $initialization-check))
  ;; Only non-NIL symbol names enter private constructor proofs. Their
  ;; physical header and tag remain fixed even when the binding changes.
  #@(if (i32.eqz (call $header-symbol-p (local.get $name))) (then (return (ref.null $initialization-check))))
  #@(return_call $initialization-binding (call $function-binding (local.get $name))
    (ref.null eq) (ref.null eq) (local.get $opcode)
    (if (result (ref $objects)) (local.get $shared)
      (then (array.new_fixed $objects 2 (local.get $class) (call $dispatch-class-known (call $symbol (i32.const 1)))))
      (else (array.new_fixed $objects 1 (local.get $class))))
    (local.get $name)))

(define-runtime-function $constructor-binding-current (($proof (ref $initialization-check))) (i32)
  (:locals ($cell (ref null $cons)))
  ;; MAKE, INITIALIZE and SHARED also depend on a per-GF token, the active
  ;; discriminator and the current binding of the exact function name.
  #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (call $symbol-index-get (global.get $function-bindings)
      (struct.get $obj $n (struct.get $initialization-check $name (local.get $proof))))
      (struct.get $generic-state $owner (struct.get $initialization-check $state (local.get $proof))))))
    ;; INITIALIZATION-BINDING requires a token cell. A discriminator
    ;; cell can be absent, so preserve NIL-aware access there.
    (br_if $miss (i32.eqz (ref.eq (struct.get $cons $car
      (struct.get $initialization-check $token-cell (local.get $proof)))
      (struct.get $initialization-check $token (local.get $proof)))))
    (local.set $cell (struct.get $initialization-check $discriminator-cell (local.get $proof)))
    (if (i32.eqz (ref.is_null (local.get $cell)))
      (then (br_if $miss (i32.eqz (ref.eq (struct.get $cons $car (local.get $cell))
        (struct.get $initialization-check $discriminator (local.get $proof)))))))
    (return_call $initialization-current-p (local.get $proof) (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $constructor-arguments-match-p
    (($keys (ref $objects)) ($args :nullable-object)) (i32)
  (:locals ($i i32))
  #@(block $miss (loop $key
    (if (i32.eq (local.get $i) (array.len (local.get $keys))) (then (return (ref.is_null (local.get $args)))))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $args))))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $args)) (array.get $objects (local.get $keys) (local.get $i)))))
    (local.set $args (call $cdr (local.get $args)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $args))))
    (local.set $args (call $cdr (local.get $args)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $key)))
  #@(i32.const 0))

(define-runtime-function $constructor-constant-function-p (($function :nullable-object)) (i32)
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $function))))
    (br_if $miss (ref.test (ref $native-function) (local.get $function)))
    (br_if $miss (i32.ne (call $native-builtin-id (local.get $function)) (i32.const 2147483643)))
    (return (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $function))))))
  #@(i32.const 0))

(define-runtime-function $constructor-fill-values
    (($plan (ref $constructor-plan)) ($args :nullable-object) ($locations (ref $objects))) (i32)
  (:locals ($index i32) ($slot (ref $objects)) ($item :nullable-object) ($function :nullable-object) ($scan :nullable-object) ($position i32))
  ;; Store into a fresh private array. Its caller discards or clears a partial
  ;; fill before the instance is observable.
  #@(block $miss (loop $slot
    (if (i32.eq (local.get $index) (struct.get $constructor-plan $count (local.get $plan))) (then (return (i32.const 1))))
    (local.set $slot (ref.cast (ref $objects)
      (array.get $objects (struct.get $constructor-plan $slots (local.get $plan)) (local.get $index))))
    (block $value-ready
      (if (i32.eqz (ref.is_null (array.get $objects (local.get $slot) (i32.const 1))))
        (then
          (local.set $position (i31.get_u (ref.cast (ref i31) (array.get $objects (local.get $slot) (i32.const 1)))))
          (local.set $scan (local.get $args))
          (block $found (loop $key
            (br_if $found (i32.eqz (local.get $position)))
            (local.set $scan (call $cdr (call $cdr (local.get $scan))))
            (local.set $position (i32.sub (local.get $position) (i32.const 1))) (br $key)))
          (local.set $item (call $car (call $cdr (local.get $scan)))))
        (else
          (local.set $function (array.get $objects (local.get $slot) (i32.const 3)))
          (if (ref.is_null (local.get $function))
            (then (local.set $item ,(clos-library-reference '%slot-unbound-marker)) (br $value-ready)))
          ;; APPLY executes native entries before their builtin opcode. The B
          ;; field distinguishes CONSTANTLY from the arity-checked macro forms.
          (br_if $miss (i32.eqz (call $constructor-constant-function-p (local.get $function))))
          (local.set $item (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))))))
      ;; A CONSTANTLY object can carry private Wasm data in its A field.
      ;; Validate the value before calling any type predicate or retaining it.
      ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $item))) :malformed-form)
      (br_if $miss (i32.eqz (call $initialization-value-proven-p (local.get $item) (array.get $objects (local.get $slot) (i32.const 2))))))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (array.set $objects (local.get $locations) (local.get $index) (local.get $item))
    (br $slot)))
  #@(i32.const 0))

(define-runtime-function $constructor-plan-base (($class :nullable-object)) (i32)
  ;; Retain several call shapes per class without searching unrelated classes.
  #@(i32.and (call $hash-avalanche32 (call $placement-identity-word (local.get $class))) (i32.const 120)))

(define-runtime-function $constructor-plan-build
    (($class :nullable-object) ($args :nullable-object) ($object :nullable-object)) ()
  (:locals ($key :nullable-object) ($slots :nullable-object) ($slot :nullable-object) ($keys :nullable-object)
           ($layout :nullable-object) ($fields (ref $objects)) ($init (ref null $initialization-check)) ($shared (ref null $initialization-check))
           ($shape (ref $objects)) ($scan :nullable-object) ($allocation :nullable-object)
           ($count i32) ($arity i32) ($argument i32) ($supplied :nullable-object) ($accepted i32)
           ($entry :nullable-object) ($base i32) ($position i32) ($shared-storage i32) ($total i32) ($remaining i32) ($name :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (call $initialization-protocol-p (i32.const ,(initialization-mask)) (local.get $class))))
    (local.set $scan (local.get $args))
    (block $counted (loop $pair
      (br_if $counted (ref.is_null (local.get $scan)))
      ;; Seven supplied keyword/value pairs fit the positional ABI, plus a default.
      (br_if $miss (i32.eq (local.get $arity) (i32.const 8)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (br_if $miss (i32.eqz (call $constructor-symbol-p (call $car (local.get $scan)))))
      (local.set $scan (call $cdr (local.get $scan)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $scan (call $cdr (local.get $scan)))
      (local.set $arity (i32.add (local.get $arity) (i32.const 1))) (br $pair)))
    (br_if $miss (i32.eqz (ref.eq (call $dispatch-class-known (local.get $class))
      (call $named-class ,(clos-library-reference 'standard-class)))))
    (local.set $name (call $constructor-property (local.get $class) ,(clos-library-reference :name)))
    (br_if $miss (i32.eqz (call $constructor-symbol-p (local.get $name))))
    (br_if $miss (i32.eqz (ref.eq (call $named-class (local.get $name)) (local.get $class))))
    (br_if $miss (ref.is_null (call $constructor-property (local.get $class) ,(clos-library-reference :finalized))))
    (local.set $slots (call $constructor-property (local.get $class) ,(clos-library-reference :slots)))
    (local.set $layout (local.get $slots))
    (if (ref.is_null (local.get $layout))
      (then (local.set $layout (call $constructor-property (local.get $class) ,(clos-library-reference :empty-layout)))))
    ;; A custom allocator or a funcallable result has different storage.
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $object))))
    (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))) (local.get $class))))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (struct.get $obj $c (ref.cast (ref $obj) (local.get $object))))))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))))
    (drop (call $dense-values (ref.cast (ref $obj) (local.get $object))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))) (i32.const 0)) (local.get $layout))))
    (local.set $fields (array.new_default $objects (i32.const 64)))
    (local.set $shape (array.new_default $objects (local.get $arity)))
    (local.set $scan (local.get $args))
    (block $shaped (loop $pair
      (br_if $shaped (ref.is_null (local.get $scan)))
      (local.set $key (call $car (local.get $scan)))
      (array.set $objects (local.get $shape) (local.get $argument) (local.get $key))
      (if (ref.eq (local.get $key) ,(clos-library-reference :allow-other-keys))
        (then (local.set $accepted (i32.or (local.get $accepted) (i32.shl (i32.const 1) (local.get $argument))))))
      (local.set $scan (call $cdr (call $cdr (local.get $scan))))
      (local.set $argument (i32.add (local.get $argument) (i32.const 1))) (br $pair)))
    (block $slots-done (loop $slot-loop
      (br_if $slots-done (ref.is_null (local.get $slots)))
      (br_if $miss (i32.eq (local.get $total) (i32.const 64)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $slots))))
      (local.set $slot (call $car (local.get $slots)))
      (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $slot) ,(clos-library-reference 'standard-effective-slot-definition))))
      (local.set $allocation (call $constructor-property (local.get $slot) ,(clos-library-reference :allocation)))
      (if (ref.eq (local.get $allocation) ,(clos-library-reference :class))
        (then (local.set $shared-storage (i32.const 1)))
        (else
          (br_if $miss (i32.eqz (ref.eq (local.get $allocation) ,(clos-library-reference :instance))))
          (br_if $miss (i32.eqz (ref.eq (call $constructor-property (local.get $slot) ,(clos-library-reference :location))
                                     (call $int (local.get $count)))))))
      (local.set $supplied (ref.null eq))
      (local.set $name (call $constructor-property (local.get $slot) ,(clos-library-reference :name)))
      (br_if $miss (i32.eqz (call $constructor-symbol-p (local.get $name))))
      (local.set $keys (call $constructor-property (local.get $slot) ,(clos-library-reference :initargs)))
      (local.set $remaining (i32.const 16))
      (block $keys-done (loop $key-loop
        (br_if $keys-done (ref.is_null (local.get $keys)))
        (br_if $miss (i32.eqz (local.get $remaining)))
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $keys))))
        (br_if $miss (i32.eqz (call $constructor-symbol-p (call $car (local.get $keys)))))
        ;; Every supplied key must be permitted. One key may fill several
        ;; slots, and each slot takes the leftmost matching alias or duplicate.
        (local.set $argument (i32.const 0))
        (block $matched (loop $key
          (br_if $matched (i32.eq (local.get $argument) (local.get $arity)))
          (if (ref.eq (call $car (local.get $keys)) (array.get $objects (local.get $shape) (local.get $argument)))
            (then
              (local.set $accepted (i32.or (local.get $accepted) (i32.shl (i32.const 1) (local.get $argument))))
              (if (if (result i32) (ref.is_null (local.get $supplied)) (then (i32.const 1))
                    (else (i32.lt_u (local.get $argument) (i31.get_u (ref.cast (ref i31) (local.get $supplied))))))
                (then (local.set $supplied (ref.i31 (local.get $argument)))))))
          (local.set $argument (i32.add (local.get $argument) (i32.const 1))) (br $key)))
        (local.set $keys (call $cdr (local.get $keys)))
        (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1))) (br $key-loop)))
      (if (ref.eq (local.get $allocation) ,(clos-library-reference :instance))
        (then
          (br_if $miss (i32.ge_u (i32.add (local.get $count) (i32.const 1)) (array.len (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))))))
          (br_if $miss (i32.eqz (ref.eq (array.get $objects (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))) (i32.add (local.get $count) (i32.const 1))) (local.get $name))))
          (array.set $objects (local.get $fields) (local.get $count)
            (array.new_fixed $objects 4 (local.get $name) (local.get $supplied)
              (call $constructor-property (local.get $slot) ,(clos-library-reference :type))
              (call $constructor-property (local.get $slot) ,(clos-library-reference :initfunction))))
          (local.set $count (i32.add (local.get $count) (i32.const 1)))))
      (local.set $total (i32.add (local.get $total) (i32.const 1)))
      (local.set $slots (call $cdr (local.get $slots))) (br $slot-loop)))
    (br_if $miss (i32.ne (local.get $accepted) (i32.sub (i32.shl (i32.const 1) (local.get $arity)) (i32.const 1))))
    (br_if $miss (i32.ne (array.len (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))) (i32.add (local.get $count) (i32.const 1))))
    (local.set $init (call $constructor-default-binding ,(clos-library-reference 'initialize-instance)
      (local.get $class) (i32.const 0)
      (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%standard-initialize-instance)))))
    ;; A user INITIALIZE method may still invoke the standard primary.
    ;; Its nested SHARED call has an independent dispatch proof.
    (local.set $shared (call $constructor-default-binding ,(clos-library-reference 'shared-initialize)
      (local.get $class) (i32.const 1)
      (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%standard-shared-initialize)))))
    (if (i32.or (ref.is_null (global.get $constructor-plans))
          (i32.eqz (ref.eq (global.get $constructor-plan-version) (global.get $generic-dispatch-version))))
      (then (global.set $constructor-plans (array.new_default $objects (i32.const 128)))
            (global.set $constructor-plan-version (global.get $generic-dispatch-version))))
    (local.set $base (call $constructor-plan-base (local.get $class)))
    (block $place (loop $probe
      (if (i32.eq (local.get $position) (i32.const 8))
        (then (local.set $position (global.get $constructor-plan-next))
              (global.set $constructor-plan-next (i32.and (i32.add (local.get $position) (i32.const 1)) (i32.const 7)))
              (br $place)))
      (local.set $entry (array.get $objects (ref.as_non_null (global.get $constructor-plans))
                         (i32.add (local.get $base) (local.get $position))))
      (br_if $place (ref.is_null (local.get $entry)))
      (if (ref.eq (struct.get $constructor-plan $class (ref.cast (ref $constructor-plan) (local.get $entry))) (local.get $class))
        (then (br_if $place (call $constructor-arguments-match-p
          (struct.get $constructor-plan $keys (ref.cast (ref $constructor-plan) (local.get $entry))) (local.get $args)))))
      (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $probe)))
    (array.set $objects (ref.as_non_null (global.get $constructor-plans)) (i32.add (local.get $base) (local.get $position))
      (struct.new $constructor-plan (local.get $class) (local.get $shape) (local.get $layout) (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))
        (local.get $fields) (local.get $count) (local.get $shared-storage)
        (local.get $init) (local.get $shared)))))

(define-runtime-function $constructor-live-init-p (($plan (ref $constructor-plan))) (i32)
  #@(i32.or (ref.is_null (struct.get $constructor-plan $init (local.get $plan)))
            (ref.is_null (struct.get $constructor-plan $shared (local.get $plan)))))

(define-runtime-function $constructor-plan-call (($class :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($hit (ref null $constructor-plan)) ($plan (ref $constructor-plan)) ($layout :nullable-object)
           ($locations (ref $objects)) ($object :nullable-object) ($direct i32) ($fill i32))
  #@(block $miss
    (local.set $hit (call $constructor-find-plan (local.get $class) (local.get $args) (i32.const 0)))
    (br_if $miss (ref.is_null (local.get $hit)))
    (local.set $plan (ref.as_non_null (local.get $hit)))
    (br_if $miss (i32.eqz (call $initialization-protocol-p (i32.const ,(initialization-mask)) (local.get $class))))
    (br_if $miss (ref.is_null ,(clos-default-get #@(local.get $class) :finalized)))
    (br_if $miss (i32.eqz (ref.eq (local.get $class)
      (call $named-class ,(clos-default-get #@(local.get $class) :name)))))
    (local.set $layout ,(clos-default-get #@(local.get $class) :slots))
    (if (ref.is_null (local.get $layout))
      (then (local.set $layout ,(clos-default-get #@(local.get $class) :empty-layout))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $constructor-plan $layout (local.get $plan)) (local.get $layout))))
    (if (i32.eqz (call $constructor-live-init-p (local.get $plan)))
      (then
        ;; A checked method or property root may change independently of
        ;; a token. Rebuild stale proofs after ordinary initialization.
        ;; A plan with no proof still supports allocation and live dispatch.
        (br_if $miss (i32.eqz (call $constructor-binding-current (ref.as_non_null (struct.get $constructor-plan $init (local.get $plan))))))
        (br_if $miss (i32.eqz (call $constructor-binding-current (ref.as_non_null (struct.get $constructor-plan $shared (local.get $plan))))))
        (local.set $direct (i32.const 1))))
    (local.set $object (call $new-dense-instance (local.get $class) (struct.get $constructor-plan $descriptor (local.get $plan))))
    (local.set $locations (ref.cast (ref $objects) (struct.get $obj $c (ref.cast (ref $obj) (local.get $object)))))
    (if (i32.and (local.get $direct) (i32.eqz (struct.get $constructor-plan $shared-storage (local.get $plan))))
      (then
        (local.set $fill (call $constructor-fill-values (local.get $plan) (local.get $args) (local.get $locations)))
        ;; A declined fill may have written a prefix into the fresh array.
        (if (i32.eqz (local.get $fill)) (then
          (array.fill $objects (local.get $locations) (i32.const 1) ,(clos-library-reference '%slot-unbound-marker)
            (struct.get $constructor-plan $count (local.get $plan)))))))
    (if (local.get $direct)
      (then (if (i32.eqz (local.get $fill))
        (then (drop (call $shared-initialize-general (local.get $object) (call $symbol (i32.const 1)) (local.get $args))))))
      (else (drop ,(clos-default-call 'initialize-instance (list #@(local.get $object)) #@(local.get $args)))))
    (return (local.get $object)))
  #@(ref.null eq))

(define-runtime-function $standard-clos-call (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($count i32) ($class :nullable-object) ($object :nullable-object) ($initargs :nullable-object) ($slots :nullable-object) ($defaults-cell :nullable-object) ($empty i32))
  #@(local.set $count (call $checked-apply-count (local.get $args)))
  #@(if (i32.or (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-class-slots)))
                (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-class-default-initargs))))
    (then ,(wat-arity 1 1 #@(local.get $count))
      (local.set $class (call $car (local.get $args)))
      (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-class-slots)))
        (then (local.set $object (call $clos-class-slots-cl
          (local.get $class) (call $clos-method-metadata-function))))
        (else (local.set $object (call $clos-class-default-initargs-cl
          (local.get $class) (call $clos-method-metadata-function)))))
      (call $clear-values)
      (return (local.get $object))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-default-initargs)))
    (then ,(wat-arity 2 2 #@(local.get $count))
      (return_call $standard-default-initargs (call $car (local.get $args)) (call $car (call $cdr (local.get $args))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-check-initargs)))
    (then ,(wat-arity 5 5 #@(local.get $count))
      (return_call $standard-check-initargs (call $car (local.get $args)) (call $car (call $cdr (local.get $args)))
        (call $car (call $cdr (call $cdr (local.get $args))))
        (call $car (call $cdr (call $cdr (call $cdr (local.get $args)))))
        (call $car (call $cdr (call $cdr (call $cdr (call $cdr (local.get $args)))))))))
  #@(if (i32.ge_u (local.get $op) (i32.const ,(clos-primitive-op '%%standard-slot-value)))
    (then (return_call $standard-slot-call (local.get $op) (local.get $args) (local.get $count))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-shared-initialize)))
    (then ,(wat-arity 2 2147483647 #@(local.get $count))
      (return_call $standard-shared-initialize (call $car (local.get $args))
        (call $car (call $cdr (local.get $args))) (call $cdr (call $cdr (local.get $args))))))
  (wat-arity 1 2147483647 #@(local.get $count))
  #@(local.set $class (call $car (local.get $args)))
  #@(local.set $initargs (call $cdr (local.get $args)))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-allocate-instance)))
    (then (return_call $standard-allocate-instance (local.get $class))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-initialize-instance)))
    (then
      ;; The generic entry can service work. Select against the live object
      ;; and SHARED binding after that observation, including after :BEFORE.
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (if (call $shared-plan-fill (local.get $class) (call $symbol (i32.const 1)) (local.get $initargs) (i32.const 1))
        (then (call $clear-values) (return (local.get $class))))
      (return ,(clos-default-call 'shared-initialize
        (list #@(local.get $class) #@(call $symbol (i32.const 1))) #@(local.get $initargs)))))
  ;; Symbol designators redispatch on the class, so user class methods run.
  #@(if (call $symbolp (local.get $class))
    (then
      (local.set $object (call $named-class (local.get $class)))
      ;; FIND-CLASS is a standard operation. A registered hit needs no generic
      ;; function-call transport; misses retain lazy condition creation/errors.
      (local.set $class (if (result (ref null eq)) (ref.is_null (local.get $object))
        (then ,(clos-default-call 'find-class (list #@(local.get $class))))
        (else (local.get $object))))
      (return ,(clos-default-call 'make-instance (list #@(local.get $class)) #@(local.get $initargs)))))
  #@(call $check-type (local.get $class) ,(clos-library-reference 'class))
  #@(if (i32.eqz (ref.is_null ,(clos-default-get #@(local.get $class) :condition)))
    (then (return ,(clos-default-call 'make-condition
      (list (clos-default-call 'class-name (list #@(local.get $class)))) #@(local.get $initargs)))))
  ;; This is a new bounded implementation of the selected standard body.
  ;; Preserve its entry observation before reading any plan permission.
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  ;; Only an effective :DEFAULT-INITARGS cell actually found with NIL as its
  ;; value permits a raw hit. A missing cell or inconclusive bounded walk
  ;; takes the ordinary defaulting path, even if a raw shape matches.
  #@(local.set $defaults-cell (call $call-next-property-cell
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :default-initargs)))
  #@(local.set $empty (i32.and (i32.eqz (ref.is_null (local.get $defaults-cell)))
    (ref.is_null (call $car (local.get $defaults-cell)))))
  #@(if (local.get $empty) (then
      (local.set $object (call $constructor-plan-call (local.get $class) (local.get $initargs)))
      (if (i32.eqz (ref.is_null (local.get $object))) (then (call $clear-values) (return (local.get $object))))))
  ;; Defaulting may run Lisp and invalidate every prior fact. Probe only
  ;; after it returns, using the current protocol, class and effective keys.
  #@(local.set $initargs ,(clos-default-call '%default-initargs (list #@(local.get $class) #@(local.get $initargs))))
  #@(if (i32.eqz (local.get $empty)) (then
      (local.set $object (call $constructor-plan-call (local.get $class) (local.get $initargs)))
      (if (i32.eqz (ref.is_null (local.get $object))) (then (call $clear-values) (return (local.get $object))))))
  #@(local.set $object ,(clos-default-call 'allocate-instance (list #@(local.get $class)) #@(local.get $initargs)))
  #@(drop ,(clos-default-call '%check-initargs
    (list #@(local.get $object) #@(local.get $initargs)
      (clos-default-arguments (mapcar #'clos-library-reference '(initialize-instance shared-initialize allocate-instance)))
      #@(call $symbol (i32.const 1)) #@(ref.null eq))))
  #@(drop ,(clos-default-call 'initialize-instance (list #@(local.get $object)) #@(local.get $initargs)))
  #@(call $clear-values)
  #@(call $constructor-plan-build (local.get $class) (local.get $initargs) (local.get $object))
  #@(local.get $object))

(define-runtime-function $invalidate-slot-access (($name :nullable-object)) ()
  #@(if (ref.eq (local.get $name) (call $symbol (i32.const 1)))
    (then (global.set $slot-access-token (call $cons (ref.null eq) (ref.null eq))) (return)))
  #@(call $clos-protocol-binding-changed (call $id (call $function-name-symbol (local.get $name)))
    (call $checked-consp (local.get $name))))

(define-runtime-function $slot-protocols-standard-p
    (($class :nullable-object) ($object :nullable-object) ($slot :nullable-object)) (i32)
  (:locals ($protocols :nullable-object) ($entry :nullable-object) ($function :nullable-object)
           ($discriminator :nullable-object))
  #@(if (i32.eqz (call $boundp ,(clos-library-reference '%standard-slot-protocols)))
    (then (return (i32.const 0))))
  #@(local.set $protocols (call $symbol-value ,(clos-library-reference '%standard-slot-protocols)))
  #@(call $check-apply-list (local.get $protocols))
  (wat-list-loop ($protocols)
    #@(local.set $entry (call $car (local.get $protocols)))
    #@(local.set $function (call $fdefinition (call $car (local.get $entry))))
    #@(if (i32.eqz (ref.eq (local.get $function) (call $car (call $cdr (local.get $entry)))))
      (then (return (i32.const 0))))
    #@(if (i32.eqz (call $standard-property-generic-p (local.get $function)
          (call $car (call $cdr (call $cdr (local.get $entry))))))
      (then
        (if (i32.eqz (call $generic-cache-permitted-p (local.get $function))) (then (return (i32.const 0))))
        (local.set $discriminator ,(wat-generic-property '$function :discriminating-function))
        (if (i32.eqz (ref.is_null (local.get $discriminator)))
          (then
            (if (i32.eqz (ref.test (ref $generic-discriminator) (local.get $discriminator))) (then (return (i32.const 0))))
            (if (i32.eqz (ref.eq (struct.get $generic-discriminator $owner
                  (ref.cast (ref $generic-discriminator) (local.get $discriminator))) (local.get $function)))
              (then (return (i32.const 0))))))
        (if (ref.is_null ,(clos-default-call '%standard-slot-protocol-for-args-p
              (list #@(local.get $entry) #@(local.get $class) #@(local.get $object) #@(local.get $slot))))
          (then (return (i32.const 0)))))))
  #@(i32.const 1))

(define-runtime-function $specialize-accessor
    (($function :nullable-object) ($gf :nullable-object) ($body (ref $direct-function))
     ($args :nullable-object)) (:nullable-object)
  (:locals ($object :nullable-object) ($class :nullable-object) ($layout :nullable-object)
           ($slot :nullable-object) ($name :nullable-object) ($scan :nullable-object)
           ($entry :nullable-object) ($cell :nullable-object) ($token :nullable-object)
           ($plan (ref $objects)) ($accessor (ref $direct-function)) ($type :nullable-object)
           ($writer i32) ($offset i32) ($found i32) ($index i32))
  #@(local.set $token (global.get $slot-access-token))
  #@(local.set $writer (i32.eq (struct.get $direct-function $mode (local.get $body)) (i32.const 12)))
  #@(local.set $object (if (result (ref null eq)) (local.get $writer)
    (then (call $car (call $cdr (local.get $args)))) (else (call $car (local.get $args)))))
  #@(if (i32.ne (call $tag (local.get $object)) (i32.const 23)) (then (return (ref.null eq))))
  #@(local.set $class (call $dispatch-class (local.get $object)))
  #@(if (ref.is_null ,(clos-default-get #@(local.get $class) :finalized)) (then (return (ref.null eq))))
  #@(local.set $layout ,(clos-default-get #@(local.get $class) :slots))
  #@(local.set $name (struct.get $direct-function $slot (local.get $body)))
  #@(local.set $slot (call $find-instance-slot (local.get $class) (local.get $name)))
  #@(if (ref.is_null (local.get $slot)) (then (return (ref.null eq))))
  #@(if (i32.eqz (call $slot-protocols-standard-p (local.get $class) (local.get $object) (local.get $slot)))
    (then (return (ref.null eq))))
  #@(if (ref.eq ,(clos-default-get #@(local.get $slot) :allocation) ,(clos-library-reference :class))
    (then
      (local.set $entry ,(clos-default-get #@(local.get $slot) :owner))
      (local.set $cell (call $property-cell ,(clos-default-get #@(local.get $entry) :shared-slots) (local.get $name)))
      (if (ref.is_null (local.get $cell)) (then (return (ref.null eq)))))
    (else
      (local.set $scan (local.get $layout))
      (call $check-apply-list (local.get $scan))
      (block $found (loop $slot
        (br_if $found (ref.is_null (local.get $scan)))
        (local.set $entry (call $car (local.get $scan)))
        (if (ref.eq ,(clos-default-get #@(local.get $entry) :allocation) ,(clos-library-reference :instance))
          (then
            (if (ref.eq ,(clos-default-get #@(local.get $entry) :name) (local.get $name))
              (then (local.set $found (i32.const 1)) (br $found)))
            (local.set $offset (i32.add (local.get $offset) (i32.const 1)))))
        (local.set $scan (call $cdr (local.get $scan))) (br $slot)))
      (if (i32.or (i32.eqz (local.get $found)) (i32.ge_u (local.get $offset) (i32.const 4096)))
        (then (return (ref.null eq))))))
  #@(if (i32.eqz (ref.eq (local.get $token) (global.get $slot-access-token))) (then (return (ref.null eq))))
  #@(local.set $type ,(clos-default-get #@(local.get $slot) :type))
  #@(if (i32.eqz (ref.eq (local.get $token) (global.get $slot-access-token))) (then (return (ref.null eq))))
  ;; The public descriptor remains available to the framed operation. Only
  ;; the checked locals supply the private location, never this array.
  #@(local.set $plan (array.new_fixed $objects 8 (local.get $token) (local.get $class)
    (local.get $layout) (local.get $name) (call $int (local.get $offset)) (local.get $type)
    (local.get $cell) (local.get $slot)))
  #@(local.set $accessor (ref.cast (ref $direct-function)
    (call $direct-function (local.get $function) (local.get $gf) (local.get $plan)
      (i32.add (i32.const 15) (local.get $writer)))))
  ;; Only an instance accessor produced by this protocol check may perform
  ;; a dense operation outside its frame. Eviction or restore costs a miss.
  #@(if (ref.is_null (local.get $cell))
    (then
      (local.set $index ,(dense-accessor-owner-index-wat '$accessor))
      (array.copy $dense-accessors $dense-accessors (global.get $dense-accessor-owners)
        (i32.add (local.get $index) (i32.const 1)) (global.get $dense-accessor-owners)
        (local.get $index) (i32.const 3))
      (array.set $dense-accessors (global.get $dense-accessor-owners) (local.get $index)
        (struct.new $dense-accessor (local.get $accessor) (local.get $token) (local.get $class)
          (local.get $layout) (local.get $name) (i32.add (local.get $offset) (i32.const 1)) (local.get $type)))))
  #@(local.get $accessor))

(define-runtime-function $specialized-slot-call
    (($function (ref $direct-function)) ($args :nullable-object)) (:nullable-object)
  (:locals ($object :nullable-object) ($value :nullable-object) ($writer i32))
  (wat-arity 1)
  #@(local.set $args (call $car (local.get $args)))
  #@(local.set $writer (i32.eq (struct.get $direct-function $mode (local.get $function)) (i32.const 16)))
  #@(call $arity (local.get $args) (i32.add (i32.const 1) (local.get $writer))
    (i32.add (i32.const 1) (local.get $writer)))
  #@(local.set $value (call $car (local.get $args)))
  #@(local.set $object (if (result (ref null eq)) (local.get $writer)
    (then (call $car (call $cdr (local.get $args)))) (else (local.get $value))))
  #@(return_call $specialized-slot-operation (local.get $function) (local.get $object) (local.get $value) (local.get $writer)))

(define-runtime-function $specialized-slot-operation
    (($function (ref $direct-function)) ($object :nullable-object) ($value :nullable-object) ($writer i32)) (:nullable-object)
  (:locals ($plan (ref $objects)) ($cell :nullable-object) ($scan :nullable-object) ($name :nullable-object)
           ($slot :nullable-object) ($descriptor :nullable-object) ($locations (ref null $objects)) ($offset i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $objects) (struct.get $direct-function $slot (local.get $function)))) :malformed-form)
  #@(local.set $plan (ref.cast (ref $objects) (struct.get $direct-function $slot (local.get $function))))
  (wat-fail-when #@(i32.ne (array.len (local.get $plan)) (i32.const 8)) :malformed-form)
  #@(local.set $name (array.get $objects (local.get $plan) (i32.const 3)))
  #@(block $general
    (br_if $general (i32.eqz (ref.eq (array.get $objects (local.get $plan) (i32.const 0)) (global.get $slot-access-token))))
    (br_if $general (i32.ne (call $tag (local.get $object)) (i32.const 23)))
    (br_if $general (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $object)))
      (array.get $objects (local.get $plan) (i32.const 1)))))
    (local.set $cell (call $checked-slot-cell (array.get $objects (local.get $plan) (i32.const 6))))
    (if (ref.is_null (local.get $cell))
      (then
        (local.set $locations (call $dense-values (ref.cast (ref $obj) (local.get $object))))
        (br_if $general (ref.is_null (local.get $locations)))
        (local.set $descriptor (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))
        (br_if $general (i32.eqz (ref.eq
          (array.get $objects (ref.cast (ref $objects) (local.get $descriptor)) (i32.const 0))
          (array.get $objects (local.get $plan) (i32.const 2)))))
        (local.set $offset (call $natural-count (array.get $objects (local.get $plan) (i32.const 4))))
        (br_if $general (i32.ge_u (local.get $offset) (i32.const 4096)))
        (local.set $offset (i32.add (local.get $offset) (i32.const 1)))
        (br_if $general (i32.ge_u (local.get $offset) (array.len (local.get $locations))))
        (br_if $general (i32.eqz (ref.eq (array.get $objects (ref.cast (ref $objects) (local.get $descriptor)) (local.get $offset))
                                         (local.get $name))))
        ;; Finish a proven dense store before any call that could run Lisp.
        (if (local.get $writer)
          (then (if (call $initialization-value-proven-p (local.get $value)
                    (array.get $objects (local.get $plan) (i32.const 5)))
            (then (array.set $objects (local.get $locations) (local.get $offset) (local.get $value))
              (call $clear-values) (return (local.get $value))))))
        (local.set $cell (ref.i31 (local.get $offset)))))
    (if (local.get $writer)
      (then
        (call $check-type (local.get $value) (array.get $objects (local.get $plan) (i32.const 5)))
        ;; SATISFIES and type expansion can run user code. Resume the selected
        ;; standard setter after validation, without repeating predicate effects.
        (if (i32.or
              (i32.eqz (ref.eq (array.get $objects (local.get $plan) (i32.const 0)) (global.get $slot-access-token)))
              (if (result i32) (ref.is_null (array.get $objects (local.get $plan) (i32.const 6)))
                (then (i32.or
                  (i32.eqz (ref.eq (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))) (local.get $descriptor)))
                  (i32.eqz (ref.eq (struct.get $obj $c (ref.cast (ref $obj) (local.get $object))) (local.get $locations)))))
                (else (i32.const 0))))
          (then
            (local.set $slot (array.get $objects (local.get $plan) (i32.const 7)))
            (local.set $cell (call $standard-slot-cell (local.get $object) (local.get $slot)))
            (if (ref.is_null (local.get $cell))
              (then
                (local.set $name ,(clos-default-call 'slot-definition-name (list #@(local.get $slot))))
                (drop ,(clos-default-call '%%put (list #@(call $instance-slot-storage (local.get $object))
                  #@(local.get $name) #@(local.get $value))))
                (call $clear-values) (return (local.get $value))))))
        (call $store-slot-location (local.get $object) (local.get $cell) (local.get $value))
        (call $clear-values) (return (local.get $value))))
    (local.set $value (call $slot-location-value (local.get $object) (local.get $cell)))
    (if (ref.eq (local.get $value) ,(clos-library-reference '%slot-unbound-marker))
      (then (local.set $value ,(clos-default-call 'slot-unbound
        (list (wat-fragment #@(array.get $objects (local.get $plan) (i32.const 1))) #@(local.get $object) #@(local.get $name))))))
    (call $clear-values) (return (local.get $value)))
  #@(return_call $instance-slot-operation-general (local.get $writer) (local.get $object) (local.get $name) (local.get $value)))

(define-runtime-function $raw-instance-access (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($object :nullable-object) ($storage :nullable-object) ($class :nullable-object) ($location :nullable-object)
           ($value :nullable-object) ($descriptor (ref $objects))
           ($protocol :nullable-object) ($function :nullable-object)
           ($locations (ref null $objects)) ($writer i32) ($index i32))
  #@(local.set $writer (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-raw-instance-access))))
  #@(call $arity (local.get $args) (i32.add (i32.const 2) (local.get $writer))
    (i32.add (i32.const 2) (local.get $writer)))
  #@(if (local.get $writer)
    (then (local.set $value (call $checked-vector-value (call $car (local.get $args)))) (local.set $args (call $cdr (local.get $args)))))
  #@(local.set $object (call $car (local.get $args)))
  #@(local.set $location (call $car (call $cdr (local.get $args))))
  #@(local.set $storage (call $instance-slot-storage (local.get $object)))
  #@(block $ordinary
    (br_if $ordinary (i32.eqz (call $boundp ,(clos-library-reference '%standard-slot-location-protocol))))
    (local.set $protocol (call $symbol-value ,(clos-library-reference '%standard-slot-location-protocol)))
    (local.set $function (call $fdefinition ,(clos-library-reference 'slot-definition-location)))
    (br_if $ordinary (i32.eqz (ref.eq (local.get $function) (call $car (local.get $protocol)))))
    (br_if $ordinary (i32.eqz (call $standard-property-generic-p (local.get $function) (call $cdr (local.get $protocol)))))
    (br_if $ordinary (i32.ne (call $tag (local.get $storage)) (i32.const 23)))
    (local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $storage))))
    ;; DEFSTRUCT shares the array representation. Raw MOP locations apply
    ;; only to standard instances with a finalized, current slot protocol.
    (br_if $ordinary (i32.eqz (call $exact-clos-instance-p (local.get $class) ,(clos-library-reference 'standard-class))))
    (br_if $ordinary (i32.eqz (call $initialization-protocol-p
      (i32.const ,(initialization-mask 'class-slots 'class-finalized-p 'slot-definition-allocation)) (ref.null eq))))
    (br_if $ordinary (ref.is_null (call $constructor-property (local.get $class) ,(clos-library-reference :finalized))))
    (local.set $locations (call $dense-values (ref.cast (ref $obj) (local.get $storage))))
    (br_if $ordinary (ref.is_null (local.get $locations)))
    (local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $storage)))))
    (br_if $ordinary (i32.eqz (ref.eq (array.get $objects (local.get $descriptor) (i32.const 0))
      (call $constructor-property (local.get $class) ,(clos-library-reference :slots)))))
    (local.set $index (call $natural-count (local.get $location)))
    (br_if $ordinary (i32.ge_u (local.get $index) (i32.sub (array.len (local.get $locations)) (i32.const 1))))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (if (local.get $writer)
      (then (array.set $objects (local.get $locations) (local.get $index) (local.get $value)))
      (else
        (local.set $value (call $checked-vector-value (array.get $objects (local.get $locations) (local.get $index))))
        (br_if $ordinary (ref.eq (local.get $value) ,(clos-library-reference '%slot-unbound-marker)))))
    (call $clear-values) (return (local.get $value)))
  #@(if (local.get $writer)
    (then (return ,(clos-default-call '%set-raw-instance-access-general
      (list #@(local.get $value) #@(local.get $object) #@(local.get $location))))))
  #@(return_call $checked-vector-value ,(clos-default-call '%raw-instance-access-general (list #@(local.get $object) #@(local.get $location)))))

;; This bounded cache is derived process state, deliberately absent from the
;; saved core roots. Only this runtime owns its array and entries. Epoch changes
;; discard the complete table, so old layouts cannot accumulate without bound.
(defparameter *slot-access-cache-size* 1024)

(defun slot-access-index-wat (tag id)
  (assert (and (<= 1 *slot-access-cache-size* 4096)
               (zerop (logand *slot-access-cache-size* (1- *slot-access-cache-size*)))))
  `(i32.and (i32.xor (i32.shr_u ,tag (i32.const 6)) ,id)
     (i32.const ,(1- *slot-access-cache-size*))))

;; Only the framed operation below installs these synthetic readers. A
;; positive entry certifies both directions on an instance slot. Compare
;; both key components by identity before using the live dense storage.
(define-runtime-function $cached-instance-slot
    (($writer i32) ($object :nullable-object) ($name :nullable-object) ($value :nullable-object) ($enter i32))
    (:nullable-object i32)
  (:locals ($cache (ref $objects)) ($class :nullable-object) ($tag i32) ($id i32)
           ($instance (ref $obj)) ($entry :nullable-object) ($plan (ref $dense-accessor)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $cache (br_on_null $miss (global.get $slot-access-cache)))
    (br_if $miss (i32.eqz (ref.eq (global.get $slot-cache-epoch) (global.get $slot-access-token))))
    (local.set $instance (br_on_null $miss (call $instance-header (local.get $object))))
    (local.set $class (struct.get $obj $a (local.get $instance)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $class))))
    (local.set $tag (struct.get $obj $tag (ref.cast (ref $obj) (local.get $class))))
    ;; Class and name tags are immutable. NIL has ID zero. A hash
    ;; collision alone never admits a class or a non-symbol name.
    (if (i32.eqz (ref.is_null (local.get $name)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $name))))
        (local.set $id (struct.get $obj $n (ref.cast (ref $obj) (local.get $name))))))
    (local.set $entry (array.get $objects (local.get $cache)
      ,(slot-access-index-wat '(local.get $tag) '(local.get $id))))
    (br_if $miss (i32.eqz (ref.test (ref $dense-accessor) (local.get $entry))))
    (local.set $plan (ref.cast (ref $dense-accessor) (local.get $entry)))
    (br_if $miss (i32.eqz (ref.eq (local.get $name) (struct.get $dense-accessor $name (local.get $plan)))))
    (br_if $miss (i32.eqz (ref.eq (local.get $class) (struct.get $dense-accessor $class (local.get $plan)))))
    (return_call $bound-dense-slot (local.get $plan) (local.get $instance)
      (local.get $value) (local.get $writer) (local.get $enter)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $slot-access-probe-permitted () (i32)
  (:locals ($scan :nullable-object) ($entry :nullable-object) ($name :nullable-object)
           ($function :nullable-object))
  #@(if (i32.eqz (call $boundp ,(clos-library-reference '%standard-slot-protocols)))
    (then (return (i32.const 0))))
  #@(local.set $scan (call $symbol-value ,(clos-library-reference '%standard-slot-protocols)))
  #@(call $check-apply-list (local.get $scan))
  (wat-list-loop ($scan)
    #@(local.set $entry (call $car (local.get $scan)))
    #@(local.set $name (call $car (local.get $entry)))
    #@(local.set $function (call $function-binding (local.get $name)))
    #@(if (ref.is_null (local.get $function)) (then (return (i32.const 0))))
    #@(if (i32.eqz (ref.eq (local.get $function) (call $car (call $cdr (local.get $entry)))))
      (then (return (i32.const 0))))
    (runtime-wat-forms
      (loop for name in '(class-slots class-finalized-p slot-definition-name slot-definition-allocation slot-definition-type)
            collect `(if (ref.eq (local.get $name) ,(clos-library-reference name))
              (then (if (i32.eqz (call $standard-property-generic-p (local.get $function)
                    (call $car (call $cdr (call $cdr (local.get $entry))))))
                (then (return (i32.const 0)))))))))
  #@(i32.const 1))

(define-runtime-function $instance-slot-operation
    (($mode i32) ($object :nullable-object) ($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($entry :nullable-object) ($function :nullable-object)
           ($plan (ref $dense-accessor)) ($index i32) ($cache (ref null $objects)) ($proof-token :nullable-object))
  #@(block $general
    (br_if $general (i32.gt_u (local.get $mode) (i32.const 1)))
    (br_if $general (i32.ne (call $tag (local.get $object)) (i32.const 23)))
    (br_if $general (i32.eqz (call $symbolp (local.get $name))))
    (local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
    (br_if $general (i32.and (i32.ne (call $tag (local.get $class)) (i32.const 17))
      (i32.ne (call $tag (local.get $class)) (i32.const 23))))
    (if (i32.or (ref.is_null (global.get $slot-access-cache))
          (i32.eqz (ref.eq (global.get $slot-cache-epoch) (global.get $slot-access-token))))
      (then
        (global.set $slot-access-cache (array.new_default $objects (i32.const ,*slot-access-cache-size*)))
        (global.set $slot-cache-epoch (global.get $slot-access-token))))
    (local.set $cache (global.get $slot-access-cache))
    (local.set $index ,(slot-access-index-wat
      '(struct.get $obj $tag (ref.cast (ref $obj) (local.get $class))) '(call $id (local.get $name))))
    (local.set $entry (array.get $objects (local.get $cache) (local.get $index)))
    (block $miss
      (br_if $miss (i32.eqz (ref.test (ref $dense-accessor) (local.get $entry))))
      (local.set $plan (ref.cast (ref $dense-accessor) (local.get $entry)))
      (br_if $miss (i32.eqz (ref.eq (struct.get $dense-accessor $class (local.get $plan)) (local.get $class))))
      (br_if $miss (i32.eqz (ref.eq (struct.get $dense-accessor $name (local.get $plan)) (local.get $name))))
      (return (call $specialized-slot-operation (struct.get $dense-accessor $function (local.get $plan))
        (local.get $object) (local.get $value) (local.get $mode))))
    (if (if (result i32) (ref.test (ref $cons) (local.get $entry))
          (then (ref.eq (call $car (local.get $entry)) (local.get $class))) (else (i32.const 0)))
      (then (br_if $general (ref.eq (call $cdr (local.get $entry)) (local.get $name)))))
    ;; Cold probing cannot invoke overridden metadata getters and then repeat
    ;; their effects on fallback. Validate those getters before consulting them.
    (if (i32.or (i32.lt_s (global.get $slot-access-probe-allowed) (i32.const 0))
          (i32.eqz (ref.eq (global.get $slot-access-probe-epoch) (global.get $slot-access-token))))
      (then
        (local.set $proof-token (global.get $slot-access-token))
        (global.set $slot-access-probe-allowed (i32.const 0))
        (global.set $slot-access-probe-epoch (local.get $proof-token))
        (global.set $slot-access-probe-allowed (call $slot-access-probe-permitted))
        (br_if $general (i32.eqz (ref.eq (local.get $proof-token) (global.get $slot-access-token))))
        (global.set $slot-access-probe-epoch (local.get $proof-token))))
    (if (i32.eqz (global.get $slot-access-probe-allowed))
      (then (array.set $objects (local.get $cache) (local.get $index)
        (call $cons (local.get $class) (local.get $name))) (br $general)))
    ;; Mark a miss before calling Lisp: recursive or cooperative accesses use the
    ;; ordinary path until a complete, epoch-checked plan is available.
    (array.set $objects (local.get $cache) (local.get $index)
      (call $cons (local.get $class) (local.get $name)))
    ;; The synthetic reader supplies the name and receiver. Specialization
    ;; checks BOTH protocols, including all possible writer values. The
    ;; private cache can therefore share one location across reads and writes.
    (local.set $function (call $node (i32.const 8) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq)))
    (local.set $entry (call $specialize-accessor (local.get $function) (ref.null eq)
      (ref.cast (ref $direct-function) (call $direct-function
        (local.get $function) (ref.null eq) (local.get $name) (i32.const 11)))
      (call $cons (local.get $object) (ref.null eq))))
    ;; Specialization may have run Lisp. Publish only to the same live
    ;; cache, with its epoch and both key components proved at insertion.
    (br_if $general (ref.is_null (local.get $entry)))
    (br_if $general (i32.eqz (ref.eq (local.get $cache) (global.get $slot-access-cache))))
    (br_if $general (i32.eqz (ref.eq (global.get $slot-cache-epoch) (global.get $slot-access-token))))
    (local.set $plan (br_on_null $general (call $dense-accessor-plan
      (ref.cast (ref $direct-function) (local.get $entry)) (local.get $class))))
    (br_if $general (i32.eqz (ref.eq (struct.get $dense-accessor $name (local.get $plan)) (local.get $name))))
    (array.set $objects (local.get $cache) (local.get $index) (local.get $plan))
    (return (call $specialized-slot-operation (struct.get $dense-accessor $function (local.get $plan))
      (local.get $object) (local.get $value) (local.get $mode))))
  #@(return_call $instance-slot-operation-general (local.get $mode) (local.get $object) (local.get $name) (local.get $value)))

;; This service has its own selector space. The established method metadata
;; callback (including its invalid-selector contract) is unchanged.
(define-runtime-function $clos-initarg-metadata-function () (:nullable-object)
  #@(if (ref.is_null (global.get $clos-initarg-metadata-function))
    (then (global.set $clos-initarg-metadata-function
      (call $node (i32.const 8)
        (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%clos-initarg-metadata)))
        (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(global.get $clos-initarg-metadata-function))

(define-runtime-function $clos-initarg-metadata-call (($args :nullable-object)) (:nullable-object)
  (wat-arity 3 3 #@(call $checked-apply-count (local.get $args)))
  #@(return_call $clos-initarg-metadata-value (call $car (local.get $args))
    (call $car (call $cdr (local.get $args))) (call $car (call $cdr (call $cdr (local.get $args))))))

(define-runtime-function $clos-applicable-class-key-p
    (($key :nullable-object) ($profile :nullable-object) ($args :nullable-object)) (i32)
  (:locals ($count i32) ($mask i32) ($flag :nullable-object) ($class :nullable-object)
           ($ca :nullable-object) ($cb :nullable-object) ($cc :nullable-object) ($cd :nullable-object))
  ;; Intrinsic keys contain selected classes in reverse argument order. Keep
  ;; EQL profiles ordinary. This bounded probe neither calls Lisp nor polls.
  #@(block $miss
    (block $classified (loop $next
      (br_if $classified (ref.is_null (local.get $profile)))
      (br_if $miss (i32.ge_u (local.get $count) (i32.const 4)))
      (br_if $miss (i32.ne (call $tag (local.get $profile)) (i32.const 7)))
      (br_if $miss (i32.ne (call $tag (local.get $args)) (i32.const 7)))
      (local.set $flag (call $car (local.get $profile)))
      (if (call $eql (local.get $flag) (call $int (i32.const 1)))
        (then
          (local.set $class (call $dispatch-class-known (call $car (local.get $args))))
          (br_if $miss (ref.is_null (local.get $class)))
          (local.set $mask (i32.or (local.get $mask) (i32.shl (i32.const 1) (local.get $count))))
          (if (i32.eqz (local.get $count)) (then (local.set $ca (local.get $class))))
          (if (i32.eq (local.get $count) (i32.const 1)) (then (local.set $cb (local.get $class))))
          (if (i32.eq (local.get $count) (i32.const 2)) (then (local.set $cc (local.get $class))))
          (if (i32.eq (local.get $count) (i32.const 3)) (then (local.set $cd (local.get $class)))))
        (else (br_if $miss (i32.eqz (call $eql (local.get $flag) (call $int (i32.const 0)))))))
      (local.set $profile (call $cdr (local.get $profile)))
      (local.set $args (call $cdr (local.get $args)))
      (local.set $count (i32.add (local.get $count) (i32.const 1))) (br $next)))
    (block $matched (loop $keys
      (br_if $matched (i32.eqz (local.get $count)))
      (local.set $count (i32.sub (local.get $count) (i32.const 1)))
      (if (i32.and (local.get $mask) (i32.shl (i32.const 1) (local.get $count)))
        (then
          (br_if $miss (i32.ne (call $tag (local.get $key)) (i32.const 7)))
          (local.set $class (if (result (ref null eq)) (i32.eqz (local.get $count))
            (then (local.get $ca)) (else (if (result (ref null eq)) (i32.eq (local.get $count) (i32.const 1))
              (then (local.get $cb)) (else (if (result (ref null eq)) (i32.eq (local.get $count) (i32.const 2))
                (then (local.get $cc)) (else (local.get $cd))))))))
          (br_if $miss (i32.eqz (ref.eq (call $car (local.get $key)) (local.get $class))))
          (local.set $key (call $cdr (local.get $key)))))
      (br $keys)))
    (return (ref.is_null (local.get $key))))
  #@(i32.const 0))

(define-runtime-function $clos-applicable-cache-hit
    (($gf :nullable-object) ($args :nullable-object)) (:nullable-object i32)
  (:locals ($info (ref $obj)) ($owned :nullable-object) ($metadata (ref $objects))
           ($version :nullable-object) ($token :nullable-object) ($profile :nullable-object) ($parameters :nullable-object)
           ($cache :nullable-object) ($scan :nullable-object) ($entry :nullable-object)
           ($key :nullable-object) ($methods :nullable-object) ($remaining i32))
  #@(block $miss
    (br_if $miss (i32.ne (call $tag (local.get $gf)) (i32.const 8)))
    (br_if $miss (i32.ne (call $value-n (local.get $gf)) (i32.const 2147483645)))
    (br_if $miss (i32.eqz (ref.is_null (call $symbol-value ,(clos-library-reference '%booting)))))
    ;; Check arity before capturing proofs: checked workers can poll.
    (local.set $parameters ,(wat-generic-property '$gf :lambda-list))
    (drop (call $check-generic-arity (local.get $parameters) (local.get $args)))
    (br_if $miss (i32.eqz (ref.eq (local.get $parameters)
      ,(wat-generic-property '$gf :lambda-list))))
    (local.set $cache ,(wat-generic-property '$gf :applicable-cache))
    (br_if $miss (ref.is_null (local.get $cache)))
    (local.set $token ,(wat-generic-property '$gf :cache-token))
    (local.set $profile ,(wat-generic-property '$gf :dispatch-profile))
    (local.set $version (global.get $generic-dispatch-version))
    (local.set $info (ref.cast (ref $obj) (call $funcallable-state (local.get $gf))))
    (local.set $owned (struct.get $obj $c (local.get $info)))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $owned))))
    (local.set $metadata (ref.cast (ref $objects) (local.get $owned)))
    (br_if $miss (i32.ne (array.len (local.get $metadata)) (i32.const ,*generic-property-cache-size*)))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $metadata) (i32.const 0)) (call $symbol (i32.const 1)))))
    (br_if $miss (i32.eqz (ref.eq (call $car (call $car (local.get $cache))) (local.get $version))))
    (local.set $scan (local.get $cache)) (local.set $remaining (i32.const 16))
    (loop $next
      (br_if $miss (ref.is_null (local.get $scan)))
      (br_if $miss (i32.eqz (local.get $remaining)))
      (br_if $miss (i32.ne (call $tag (local.get $scan)) (i32.const 7)))
      (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
      (local.set $entry (call $car (local.get $scan)))
      (br_if $miss (i32.eqz (call $eql (call $list-length-native (local.get $entry)) (call $int (i32.const 4)))))
      (local.set $key (call $car (call $cdr (call $cdr (local.get $entry)))))
      (if (i32.and (ref.eq (call $car (call $cdr (local.get $entry))) (local.get $token))
            (call $clos-applicable-class-key-p (local.get $key) (local.get $profile) (local.get $args)))
        (then
          (local.set $methods (call $car (call $cdr (call $cdr (call $cdr (local.get $entry))))))
          (call $check-apply-list (local.get $methods))
          ;; Revalidate after the final checked worker, then classify again:
          ;; CHANGE-CLASS and list edits need not change the dispatch epoch.
          (br_if $miss (i32.eqz (ref.eq (struct.get $obj $c (local.get $info)) (local.get $owned))))
          (br_if $miss (i32.eqz (ref.eq (local.get $version)
            (global.get $generic-dispatch-version))))
          (br_if $miss (i32.eqz (ref.eq (local.get $token)
            ,(wat-generic-property '$gf :cache-token))))
          (br_if $miss (i32.eqz (ref.eq (local.get $cache)
            ,(wat-generic-property '$gf :applicable-cache))))
          (br_if $miss (i32.eqz (ref.eq (local.get $profile)
            ,(wat-generic-property '$gf :dispatch-profile))))
          (br_if $miss (i32.eqz (ref.eq (local.get $parameters)
            ,(wat-generic-property '$gf :lambda-list))))
          (br_if $miss (i32.eqz (call $clos-applicable-class-key-p
            (local.get $key) (local.get $profile) (local.get $args))))
          (call $clear-values)
          (call $copy-spine (local.get $methods) (i32.const 0)) (i32.const 1) (return)))
      (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  #@(ref.null eq) #@(i32.const 0))

;; Owned definition-time keyword identities live with the method and therefore
;; survive image save/restore. Ordinary MOP lambda lists remain unchanged.
;; Return a fresh reverse-order key spine. Stored profiles use declaration
;; order, while the shared normalization service returns reverse order.
(define-runtime-function $clos-initarg-copy-profile (($profile :nullable-object)) (:nullable-object)
  (:locals ($scan :nullable-object) ($head :nullable-object) ($key :nullable-object))
  #@(local.set $scan (call $car (local.get $profile)))
  ;; Private descriptors also arrive through untrusted core images. Reject
  ;; malformed or cyclic profiles before the no-poll copy loop.
  #@(drop (call $length (local.get $scan)))
  (wat-list-loop ($scan)
    #@(local.set $key (call $car (local.get $scan)))
    #@(if (i32.eqz (call $symbolp (local.get $key)))
      (then (call $type-fail (local.get $key) (call $symbol (i32.const ,(runtime-symbol-id 'symbol)))
        (i32.const ,(runtime-error-code :expected-designator)))))
    #@(local.set $head (call $cons (local.get $key) (local.get $head))))
  #@(call $cons (local.get $head) (call $cdr (local.get $profile))))

(define-runtime-function $clos-initialize-method-profile
    (($method :nullable-object) ($canonical :nullable-object)) (:nullable-object)
  (:locals ($ll :nullable-object) ($profile :nullable-object) ($ownership :nullable-object)
           ($source :nullable-object) ($proof :nullable-object))
  #@(call $check-type (local.get $method) ,(clos-library-reference 'method))
  ;; Custom method classes retain their ordinary metadata protocol. Descriptor
  ;; installation never accepts a caller-provided normalized profile.
  #@(if (i32.eqz (ref.eq (call $dispatch-class (local.get $method))
        (call $named-class ,(clos-library-reference 'standard-method)))) (then (return (local.get $method))))
  #@(if (ref.test (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $method))))
    (then (return (local.get $method))))
  #@(local.set $ownership (struct.get $obj $c (ref.cast (ref $obj) (local.get $method))))
  #@(local.set $ll ,(clos-default-get #@(local.get $method) :lambda-list))
  #@(if (ref.is_null (local.get $canonical)) (then (local.set $canonical (local.get $ll)))
    (else
      (if (ref.is_null (call $clos-canonical-method-p-cl (local.get $ll) (local.get $canonical)
            (call $clos-initarg-metadata-function)))
        (then (drop (call $clos-method-metadata-value (call $int (i32.const 12)) (local.get $canonical) (ref.null eq)))))))
  #@(local.set $profile (call $clos-initarg-copy-profile
    (call $clos-initarg-profile-cl (local.get $canonical) (call $clos-initarg-metadata-function))))
  #@(local.set $source (call $clos-initarg-source-cl (local.get $ll) (call $clos-initarg-metadata-function)))
  ;; Semantic key identities survive raw borrowing. Only an unchanged owned
  ;; storage proof permits the cheap path; a borrower receives checked reuse.
  #@(if (ref.is_null (global.get $method-profile-proof))
    (then (global.set $method-profile-proof (call $cons (ref.null eq) (ref.null eq)))))
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $ownership)))
        (ref.eq (local.get $ownership) (struct.get $obj $c (ref.cast (ref $obj) (local.get $method)))))
    (then (local.set $proof (global.get $method-profile-proof))))
  #@(if (i32.and (ref.eq (local.get $ll) ,(clos-default-get #@(local.get $method) :lambda-list))
        (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $method)))
          (call $named-class ,(clos-library-reference 'standard-method))))
    (then
      (if (i32.eqz (ref.test (ref $method-initarg-profile)
            (struct.get $obj $c (ref.cast (ref $obj) (local.get $method)))))
        (then (struct.set $obj $c (ref.cast (ref $obj) (local.get $method))
          (struct.new $method-initarg-profile (local.get $ll) (local.get $profile) (local.get $source) (local.get $proof)))))))
  #@(local.get $method))

(define-runtime-function $clos-allocate-method
    (($class :nullable-object) ($properties :nullable-object) ($canonical :nullable-object)) (:nullable-object)
  (:locals ($method :nullable-object) ($count i32) ($cursor :nullable-object)
           ($previous (ref null $cons)) ($cell (ref $cons)))
  #@(call $check-type (local.get $class) ,(clos-library-reference 'class))
  #@(local.set $count (call $checked-apply-count (local.get $properties)))
  (wat-fail-when #@(i32.and (local.get $count) (i32.const 1))
                 :wrong-arity :odd-keyword-count #@(call $int (local.get $count)))
  ;; Own the property spine before attaching a private descriptor. No caller
  ;; can retain its cells through the allocation input.
  #@(local.set $method (block $done (result (ref null eq))
    (block $ordinary
      (if (i32.gt_u (local.get $count) (i32.const 64))
        (then
          (local.set $properties (call $copy-spine (local.get $properties) (i32.const 0)))
          (br $ordinary)))
      (local.set $properties (call $copy-checked-spine (local.get $properties)))
      ;; Only standard methods have a closed set of implementation slots.
      ;; Lift the terminal :FUNCTION value from the fresh copy. A duplicate,
      ;; non-terminal or absent key leaves the entire property list intact.
      (br_if $ordinary (i32.eqz (ref.eq (local.get $class) (call $named-class ,(clos-library-reference 'standard-method)))))
      (local.set $cursor (local.get $properties))
      (loop $next
        (br_if $ordinary (ref.is_null (local.get $cursor)))
        (local.set $cell (ref.cast (ref $cons) (call $cdr (local.get $cursor))))
        (if (ref.eq (call $car (local.get $cursor)) ,(clos-library-reference :function))
          (then
            (br_if $ordinary (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $cell)))))
            (if (ref.is_null (local.get $previous))
              (then (local.set $properties (ref.null eq)))
              (else (struct.set $cons $cdr (local.get $previous) (ref.null eq))))
            (br $done (struct.new $executable-method
              (call $allocate-object-tag (i32.const 23)) (i32.const 0) (f64.const 0) (ref.null $digits)
              (local.get $class) (local.get $properties) (call $symbol (i32.const 1)) (local.get $cell)))))
        (local.set $previous (local.get $cell))
        (local.set $cursor (struct.get $cons $cdr (local.get $cell)))
        (br $next)))
    (call $node (i32.const 23) (i32.const 0)
      (local.get $class) (local.get $properties) (call $symbol (i32.const 1)))))
  #@(if (ref.is_null (local.get $canonical)) (then (return (local.get $method))))
  #@(call $clos-initialize-method-profile (local.get $method) (local.get $canonical)))

(define-runtime-function $clos-initarg-profile
    (($method :nullable-object) ($ll :nullable-object)) (:nullable-object)
  (:locals ($protocol :nullable-object) ($function :nullable-object) ($token :nullable-object)
           ($owned :nullable-object) ($proof :nullable-object))
  #@(if (i32.ne (call $tag (local.get $method)) (i32.const 23)) (then (return (ref.null eq))))
  #@(if (i32.eqz (call $boundp ,(clos-library-reference '%standard-initarg-protocol)))
    (then (return (ref.null eq))))
  #@(local.set $protocol (call $symbol-value ,(clos-library-reference '%standard-initarg-protocol)))
  #@(local.set $token (global.get $slot-access-token))
  #@(local.set $function (call $fdefinition ,(clos-library-reference 'method-lambda-list)))
  #@(if (i32.eqz (ref.eq (local.get $function) (call $car (local.get $protocol))))
    (then (return (ref.null eq))))
  #@(if (i32.eqz (call $standard-property-generic-p (local.get $function) (call $car (call $cdr (local.get $protocol)))))
    (then (return (ref.null eq))))
  ;; The owned fast-hit checks and returned copy do not poll. Borrowed and
  ;; restored metadata instead use checked live matching below, which may poll.
  ;; The live reader already ran before this query.
  #@(if (i32.eqz (ref.eq (local.get $token) (global.get $slot-access-token))) (then (return (ref.null eq))))
  #@(if (i32.eqz (ref.eq ,(clos-default-get #@(call $car (call $cdr (local.get $protocol))) :function)
        (call $car (call $cdr (call $cdr (local.get $protocol)))))) (then (return (ref.null eq))))
  #@(local.set $owned (struct.get $obj $c (ref.cast (ref $obj) (local.get $method))))
  #@(if (i32.eqz (ref.test (ref $method-initarg-profile) (local.get $owned))) (then (return (ref.null eq))))
  #@(if (i32.eqz (ref.eq (local.get $ll) ,(clos-default-get #@(local.get $method) :lambda-list)))
    (then (return (ref.null eq))))
  #@(if (ref.is_null (global.get $method-profile-proof))
    (then (global.set $method-profile-proof (call $cons (ref.null eq) (ref.null eq)))))
  #@(local.set $proof (struct.get $method-initarg-profile $proof (ref.cast (ref $method-initarg-profile) (local.get $owned))))
  #@(if (i32.and (ref.eq (local.get $proof) (global.get $method-profile-proof))
        (ref.eq (local.get $ll) (struct.get $method-initarg-profile $lambda-list
          (ref.cast (ref $method-initarg-profile) (local.get $owned)))))
    (then (return (call $clos-initarg-copy-profile
      (struct.get $method-initarg-profile $profile (ref.cast (ref $method-initarg-profile) (local.get $owned)))))))
  ;; Borrowed metadata is checked on every request. A restored non-null proof
  ;; is from a different process: validate its source mapping before reusing it.
  #@(if (ref.is_null (call $clos-initarg-profile-matches-cl (local.get $ll)
        (struct.get $method-initarg-profile $source (ref.cast (ref $method-initarg-profile) (local.get $owned)))
        (struct.get $method-initarg-profile $profile (ref.cast (ref $method-initarg-profile) (local.get $owned)))
        (call $clos-initarg-metadata-function))) (then (return (ref.null eq))))
  ;; The matcher may call checked workers. Never reinstate a proof revoked by
  ;; a borrower, setter, reader change, or class/storage change during it.
  #@(if (i32.and (i32.eqz (ref.is_null (local.get $proof)))
        (i32.and (ref.eq (local.get $token) (global.get $slot-access-token))
          (i32.and (ref.eq (local.get $owned) (struct.get $obj $c (ref.cast (ref $obj) (local.get $method))))
            (i32.and (ref.eq (local.get $ll) ,(clos-default-get #@(local.get $method) :lambda-list))
              (ref.eq (local.get $proof) (struct.get $method-initarg-profile $proof
                (ref.cast (ref $method-initarg-profile) (local.get $owned))))))))
    (then (struct.set $method-initarg-profile $proof (ref.cast (ref $method-initarg-profile) (local.get $owned))
      (global.get $method-profile-proof))))
  #@(call $clos-initarg-copy-profile
    (struct.get $method-initarg-profile $profile (ref.cast (ref $method-initarg-profile) (local.get $owned)))))

(define-runtime-function $clos-initarg-metadata-value
    (($selector-value :nullable-object) ($object :nullable-object) ($extra :nullable-object)) (:nullable-object)
  (:locals ($selector i32) ($class :nullable-object) ($metaclass :nullable-object) ($data (ref $vector))
           ($methods :nullable-object) ($hit i32) ($ll :nullable-object) ($profile :nullable-object))
  #@(local.set $selector (call $natural-count (local.get $selector-value)))
  #@(if (i32.eq (local.get $selector) (i32.const 31))
    (then
      (local.set $ll ,(clos-default-call 'method-lambda-list (list #@(local.get $object))))
      ;; Match the separate reader callback's primary-value cleanup and the
      ;; following profile callback's checkpoint before observing its proofs.
      ;; The live reader still runs exactly once, including custom methods.
      (call $clear-values)
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (local.set $profile (call $clos-initarg-profile (local.get $object) (local.get $ll)))
      (if (i32.eqz (ref.is_null (local.get $profile))) (then (return (local.get $profile))))
      (call $clear-values)
      (return_call $clos-initarg-profile-cl (local.get $ll) (call $clos-initarg-metadata-function))))
  #@(if (i32.eq (local.get $selector) (i32.const 30))
    (then (return_call $clos-initarg-profile-cl (local.get $object) (call $clos-initarg-metadata-function))))
  #@(if (i32.eq (local.get $selector) (i32.const 29))
    (then (return_call $clos-initialize-method-profile (local.get $object) (ref.null eq))))
  #@(if (i32.eq (local.get $selector) (i32.const 28))
    (then (return_call $clos-initarg-profile (local.get $object) (local.get $extra))))
  #@(if (i32.le_u (local.get $selector) (i32.const 14))
    (then (return_call $clos-method-metadata-value (local.get $selector-value) (local.get $object) (local.get $extra))))
  #@(if (i32.eq (local.get $selector) (i32.const 15))
    (then (return (call $fdefinition (local.get $object)))))
  #@(if (i32.eq (local.get $selector) (i32.const 16))
    (then
      (call $check-type (local.get $object) ,(clos-library-reference 'generic-function))
      (call $check-apply-list (local.get $extra))
      (call $clos-applicable-cache-hit (local.get $object) (local.get $extra))
      (local.set $hit) (local.set $methods)
      (if (local.get $hit) (then (return (local.get $methods))))
      (return ,(clos-default-call '%compute-applicable (list #@(local.get $object) #@(local.get $extra))))))
  #@(if (i32.eq (local.get $selector) (i32.const 17))
    (then (return ,(clos-default-call 'method-lambda-list (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 18))
    (then
      (if (i32.eqz (call $symbolp (local.get $object)))
        (then (call $type-fail (local.get $object) (call $symbol (i32.const ,(runtime-symbol-id 'symbol)))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return ,(clos-default-call '%keyword (list #@(local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 19))
    (then
      (if (i32.ne (call $tag (local.get $extra)) (i32.const 7))
        (then (call $list-type-error (local.get $extra) (i32.const ,(runtime-symbol-id 'cons)))))
      (call $check-apply-list (call $car (local.get $extra)))
      (return ,(clos-default-call '%check-keys
        (list #@(local.get $object) #@(call $car (local.get $extra)) #@(call $cdr (local.get $extra)))))))
  #@(if (i32.eq (local.get $selector) (i32.const 20))
    (then
      (if (i32.ne (call $tag (local.get $object)) (i32.const 34))
        (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'simple-vector)))))
      (local.set $data (call $vector-data (local.get $object)))
      (if (i32.ne (call $vector-length (local.get $data)) (i32.const 3))
        (then (call $type-fail (local.get $object)
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'simple-vector)))
            (call $cons (call $int (i32.const 3)) (ref.null eq)))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 21))
    (then (return (call $bool (call $symbolp (local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 22))
    (then
      (if (call $symbolp (local.get $object))
        (then (local.set $object ,(clos-default-call 'find-class (list #@(local.get $object))))))
      (call $check-type (local.get $object) ,(clos-library-reference 'class))
      (return (local.get $object))))
  #@(if (i32.or (i32.eq (local.get $selector) (i32.const 23))
                (i32.eq (local.get $selector) (i32.const 25)))
    (then
      (call $check-type (local.get $object) ,(clos-library-reference 'class))
      (if (i32.eq (local.get $selector) (i32.const 23))
        (then
          (local.set $metaclass (call $dispatch-class (local.get $object)))
          ,(wat-fail-when #@(i32.or
            (call $class-subclassp (local.get $object) (call $named-class ,(clos-library-reference 'built-in-class)))
            (ref.eq (local.get $metaclass) (call $named-class ,(clos-library-reference 'built-in-class)))) :condition)
          (return (local.get $metaclass))))
      (call $check-type (local.get $extra) ,(clos-library-reference 'class))
      (return (call $bool (i32.or
        (call $class-subclassp (local.get $object) (call $named-class ,(clos-library-reference 'generic-function)))
        (call $class-subclassp (local.get $extra) (call $named-class ,(clos-library-reference 'funcallable-standard-class))))))))
  #@(if (i32.eq (local.get $selector) (i32.const 24))
    (then (return_call $standard-allocate-storage (local.get $object))))
  #@(if (i32.eq (local.get $selector) (i32.const 26))
    (then
      (if (i32.ne (call $tag (local.get $object)) (i32.const 23))
        (then (call $type-fail (local.get $object) ,(clos-library-reference 'standard-object)
          (i32.const ,(runtime-error-code :expected-designator)))))
      (return (call $make-funcallable (ref.cast (ref $obj) (local.get $object))))))
  #@(if (i32.eq (local.get $selector) (i32.const 27))
    (then (return (call $bool (i32.and (call $symbolp (local.get $object))
      (i32.and (i32.and (i32.eqz (ref.is_null (local.get $object)))
          (i32.eqz (ref.eq (local.get $object) (call $symbol (i32.const 1)))))
        (i32.eqz (call $keywordp (local.get $object)))))))))
  (wat-fail :malformed-form)
  #@(unreachable))

(defun $clos-initarg-source-cl ()
  (runtime-function-definition '$clos-initarg-source-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-initarg-source-cl 'miricl-runtime:clos-initarg-source-value
      :fixed-callbacks '((1 %%clos-initarg-metadata))))))
(defun $clos-initarg-profile-matches-cl ()
  (runtime-function-definition '$clos-initarg-profile-matches-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-initarg-profile-matches-cl 'miricl-runtime:clos-initarg-profile-matches-value
      :fixed-callbacks '((3 %%clos-initarg-metadata))))))

(defun $clos-canonical-method-p-cl ()
  (runtime-function-definition '$clos-canonical-method-p-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-canonical-method-p-cl 'miricl-runtime:clos-canonical-method-metadata-p
      :fixed-callbacks '((2 %%clos-initarg-metadata))))))

(defun $clos-initarg-profile-cl ()
  (runtime-function-definition '$clos-initarg-profile-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-initarg-profile-cl 'miricl-runtime:clos-initarg-profile-value
      :fixed-callbacks '((1 %%clos-initarg-metadata))))))

(defun $clos-check-initargs-cl ()
  (runtime-function-definition '$clos-check-initargs-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-check-initargs-cl 'miricl-runtime:clos-check-initargs-value
      :fixed-callbacks '((3 %%clos-initarg-metadata))))))
(defun $clos-allocate-instance-cl ()
  (runtime-function-definition '$clos-allocate-instance-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$clos-allocate-instance-cl 'miricl-runtime:clos-allocate-instance-value
      :fixed-callbacks '((1 %%clos-initarg-metadata))))))

;; The caller owns a checked positional packet. Index zero is the designator.
;; Materialize an initarg list only while building a row or calling Lisp.
(define-runtime-function $constructor-site-args
    (($packet (ref $objects)) ($d :nullable-object) ($z :nullable-object)) (:nullable-object)
  (:locals ($tail :nullable-object) ($index i32))
  #@(if (i32.eqz (ref.is_null (local.get $d)))
    (then (local.set $tail (call $cons (local.get $d) (call $cons (local.get $z) (ref.null eq))))))
  #@(local.set $index (array.len (local.get $packet)))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $index) (i32.const 1)))
    (local.set $index (i32.sub (local.get $index) (i32.const 1)))
    (local.set $tail (call $cons (array.get $objects (local.get $packet) (local.get $index)) (local.get $tail)))
    (br $copy)))
  #@(local.get $tail))

(define-runtime-function $constructor-site-packet
    (($designator :nullable-object) ($key :nullable-object) ($value :nullable-object)
     ($count i32) ($packet (ref null $objects))) ((ref $objects))
  #@(if (i32.eqz (ref.is_null (local.get $packet))) (then (return (ref.as_non_null (local.get $packet)))))
  #@(if (result (ref $objects)) (i32.eq (local.get $count) (i32.const 1))
    (then (array.new_fixed $objects 1 (local.get $designator)))
    (else (array.new_fixed $objects 3 (local.get $designator) (local.get $key) (local.get $value)))))

(define-runtime-function $constructor-site-match
    (($row (ref $constructor-site)) ($designator :nullable-object) ($key :nullable-object)
     ($count i32) ($packet (ref null $objects))) (i32)
  (:locals ($index i32) ($keys (ref $objects)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (struct.get $constructor-site $designator (local.get $row)) (local.get $designator))))
    (br_if $miss (i32.ne (local.get $count) (struct.get $constructor-site $argument-count (local.get $row))))
    (if (i32.eq (local.get $count) (i32.const 1)) (then (return (i32.const 1))))
    (local.set $keys (struct.get $constructor-plan $keys (ref.as_non_null (struct.get $constructor-site $plan (local.get $row)))))
    (if (i32.eq (local.get $count) (i32.const 3))
      (then (return (ref.eq (local.get $key) (array.get $objects (local.get $keys) (i32.const 0))))))
    (local.set $index (i32.const 1))
    (loop $key
      (if (i32.eq (local.get $index) (local.get $count)) (then (return (i32.const 1))))
      (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $packet) (local.get $index))
        (array.get $objects (local.get $keys) (i32.shr_u (local.get $index) (i32.const 1))))))
      (local.set $index (i32.add (local.get $index) (i32.const 2))) (br $key)))
  #@(i32.const 0))

;; The caller owns a nonempty descriptor. After every callback or possible
;; service, recheck the object, the current layout and live slot protocols.
(define-runtime-function $constructor-residual-values
    (($class :nullable-object) ($object (ref $obj)) ($descriptor (ref $objects)) ($layout :nullable-object)) ((ref null $objects))
  (:locals ($slots :nullable-object))
  #@(block $miss
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $class) ,(clos-library-reference 'standard-class))))
    (br_if $miss (i32.ne (call $tag (local.get $object)) (i32.const 23)))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $object)) (local.get $class))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (local.get $object)) (local.get $descriptor))))
    (br_if $miss (i32.eqz (call $initialization-protocol-p (i32.const ,(initialization-mask
      'class-slots 'class-finalized-p 'slot-definition-name 'slot-definition-allocation
      'slot-definition-type 'slot-definition-initargs 'slot-definition-initfunction
      'slot-boundp-using-class '(setf slot-value-using-class))) (local.get $class))))
    (call $checked-structure-properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
      ,(clos-library-reference :finalized) ,(clos-library-reference :slots) (i32.const 1))
    (local.set $slots)
    (br_if $miss (ref.is_null))
    (br_if $miss (ref.is_null (local.get $layout)))
    (br_if $miss (i32.eqz (ref.eq (local.get $slots) (local.get $layout))))
    (br_if $miss (i32.eqz (ref.eq (local.get $layout) (array.get $objects (local.get $descriptor) (i32.const 0)))))
    (return_call $dense-storage-values (local.get $descriptor) (struct.get $obj $c (local.get $object))))
  #@(ref.null $objects))

(defun constructor-make-binding-wat (receiver)
  (wat-fragment #@(br_on_null $miss
    (call $constructor-default-binding ,(clos-library-reference 'make-instance)
      (call $dispatch-class-known (local.get ,receiver)) (i32.const 0)
      (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%%standard-make-instance)))))))

(define-runtime-function $constructor-site-build
    (($owner :nullable-object) ($designator :nullable-object) ($packet (ref $objects))) ((ref null $constructor-site))
  (:locals ($row (ref $constructor-site)) ($class :nullable-object) ($name :nullable-object) ($root :nullable-object)
           ($cell :nullable-object) ($defaults :nullable-object) ($entry :nullable-object) ($key :nullable-object)
           ($d :nullable-object) ($z :nullable-object) ($fn :nullable-object) ($args :nullable-object)
           ($hit (ref null $constructor-plan)) ($plan (ref $constructor-plan))
           ($binding (ref $initialization-check)) ($symbol-make (ref $initialization-check))
           ($slot (ref $objects)) ($slots (ref $objects)) ($template (ref $objects)) ($moves (ref $digits))
           ($type :nullable-object) ($id i32)
           ($constants :nullable-object) ($i i32) ($arity i32) ($pos :nullable-object) ($offset i32) ($key-index i32))
  #@(block $miss
    (br_if $miss (ref.is_null (global.get $constructor-plans)))
    (br_if $miss (i32.eqz (ref.eq (local.get $owner) (call $function-binding ,(clos-library-reference 'make-instance)))))
    (local.set $class (local.get $designator))
    (if (call $constructor-symbol-p (local.get $designator))
      (then (local.set $class (call $named-class (local.get $designator)))))
    (br_if $miss (i32.eqz (call $exact-clos-instance-p (local.get $class) ,(clos-library-reference 'standard-class))))
    (br_if $miss (i32.eqz (call $initialization-protocol-p (i32.const ,(initialization-mask)) (local.get $class))))
    (local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))))
    (local.set $name (call $constructor-property (local.get $class) ,(clos-library-reference :name)))
    (br_if $miss (i32.eqz (call $constructor-symbol-p (local.get $name))))
    (br_if $miss (i32.eqz (ref.eq (local.get $class) (call $named-class (local.get $name)))))
    (br_if $miss (i32.eqz (ref.is_null (call $constructor-property (local.get $class) ,(clos-library-reference :condition)))))
    (local.set $row (struct.new_default $constructor-site))
    (struct.set $constructor-site $designator (local.get $row) (local.get $designator))
    (struct.set $constructor-site $class (local.get $row) (ref.cast (ref $obj) (local.get $class)))
    (struct.set $constructor-site $name (local.get $row) (local.get $name))
    (struct.set $constructor-site $class-root (local.get $row) (local.get $root))
    (struct.set $constructor-site $argument-count (local.get $row) (array.len (local.get $packet)))
    (struct.set $constructor-site $version (local.get $row) (global.get $generic-dispatch-version))
    (struct.set $constructor-site $epoch (local.get $row) (global.get $slot-access-token))
    (local.set $cell (call $call-next-property-cell (local.get $root) ,(clos-library-reference :finalized)))
    (br_if $miss (ref.is_null (call $car (local.get $cell))))
    (struct.set $constructor-site $finalized (local.get $row) (ref.cast (ref $cons) (local.get $cell)))
    (local.set $cell (call $call-next-property-cell (local.get $root) ,(clos-library-reference :slots)))
    (br_if $miss (ref.is_null (local.get $cell)))
    (struct.set $constructor-site $layout (local.get $row) (ref.cast (ref $cons) (local.get $cell)))
    (local.set $cell (call $call-next-property-cell (local.get $root) ,(clos-library-reference :default-initargs)))
    (br_if $miss (ref.is_null (local.get $cell)))
    (struct.set $constructor-site $defaults-cell (local.get $row) (ref.cast (ref $cons) (local.get $cell)))
    (local.set $defaults (call $car (local.get $cell)))
    (struct.set $constructor-site $defaults (local.get $row) (local.get $defaults))
    ;; Admit at most one effective default in addition to the supplied keys.
    ;; A supplied key suppresses its default without invoking the initfunction.
    (if (i32.eqz (ref.is_null (local.get $defaults))) (then
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $defaults)) (i32.const 1)))
      (local.set $entry (call $car (local.get $defaults)))
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $entry)) (i32.const 3)))
      (local.set $key (call $car (local.get $entry)))
      (br_if $miss (ref.is_null (local.get $key)))
      (br_if $miss (i32.eqz (call $constructor-symbol-p (local.get $key))))
      (struct.set $constructor-site $effective-default-name (local.get $row) (local.get $key))
      (block $supplied
          (local.set $key-index (i32.const 1))
          (block $unsupplied (loop $search
            (br_if $unsupplied (i32.eq (local.get $key-index) (array.len (local.get $packet))))
            (br_if $supplied (ref.eq (array.get $objects (local.get $packet) (local.get $key-index)) (local.get $key)))
            (local.set $key-index (i32.add (local.get $key-index) (i32.const 2))) (br $search)))
          (local.set $fn (call $car (call $cdr (call $cdr (local.get $entry)))))
          (br_if $miss (i32.eqz (call $constructor-constant-function-p (local.get $fn))))
          (local.set $d (local.get $key))
          (local.set $z (struct.get $obj $a (ref.cast (ref $obj) (local.get $fn))))
          (br_if $miss (i32.eqz (call $lisp-value-p (local.get $z))))
          (struct.set $constructor-site $default-key (local.get $row) (local.get $d))
          (struct.set $constructor-site $default-value (local.get $row) (local.get $z))
          (struct.set $constructor-site $default-function (local.get $row) (local.get $fn)))))
    (local.set $args (call $constructor-site-args (local.get $packet) (local.get $d) (local.get $z)))
    (local.set $hit (call $constructor-find-plan (local.get $class) (local.get $args) (i32.const 0)))
    (br_if $miss (ref.is_null (local.get $hit)))
    (local.set $plan (ref.as_non_null (local.get $hit)))
    (struct.set $constructor-site $plan (local.get $row) (local.get $plan))
    ;; Prove applicability separately for the class and symbol. Neither
    ;; selection can call Lisp or poll. For the same generic state and
    ;; method the two proofs then describe identical live locations.
    (local.set $binding ,(constructor-make-binding-wat '$class))
    (struct.set $constructor-site $make (local.get $row) (local.get $binding))
    (if (i32.eqz (ref.eq (local.get $class) (local.get $designator))) (then
      (local.set $symbol-make ,(constructor-make-binding-wat '$designator))
      (if (i32.and
            (ref.eq (struct.get $initialization-check $state (local.get $binding))
                    (struct.get $initialization-check $state (local.get $symbol-make)))
            (ref.eq (struct.get $initialization-check $method (local.get $binding))
                    (struct.get $initialization-check $method (local.get $symbol-make))))
        (then (local.set $symbol-make (local.get $binding))))
      (struct.set $constructor-site $symbol-make (local.get $row) (local.get $symbol-make))))
    ;; Validate the live layout and executables before inspecting slot constants.
    ;; Template construction from here to publication cannot call Lisp or poll.
    (br_if $miss (i32.eqz (call $constructor-site-current (local.get $row) (local.get $owner))))
    ;; An allocation-only row remembers no user callback or slot value.
    ;; The live generic or the standard shared body handles the whole object.
    (if (i32.or (call $constructor-live-init-p (local.get $plan))
                (struct.get $constructor-plan $shared-storage (local.get $plan)))
      (then (return (local.get $row))))
    (local.set $slots (struct.get $constructor-plan $slots (local.get $plan)))
    (local.set $arity (i32.shr_u (array.len (local.get $packet)) (i32.const 1)))
    (local.set $template (array.new_default $objects (array.len (struct.get $constructor-plan $descriptor (local.get $plan)))))
    (local.set $moves (array.new_default $digits (i32.mul (i32.const 2) (struct.get $constructor-plan $count (local.get $plan)))))
    (block $residual
      (br_if $residual (i32.eqz (call $constructor-fill-values (local.get $plan) (local.get $args) (local.get $template))))
      (array.set $objects (local.get $template) (i32.const 0) (struct.get $constructor-plan $descriptor (local.get $plan)))
      (block $done (loop $slot-loop
        (br_if $done (i32.eq (local.get $i) (struct.get $constructor-plan $count (local.get $plan))))
        (local.set $slot (ref.cast (ref $objects) (array.get $objects (local.get $slots) (local.get $i))))
        (local.set $pos (array.get $objects (local.get $slot) (i32.const 1)))
        (if (ref.is_null (local.get $pos))
          (then
            (local.set $fn (array.get $objects (local.get $slot) (i32.const 3)))
            (if (i32.eqz (ref.is_null (local.get $fn))) (then
              (local.set $constants (call $cons (local.get $fn) (call $cons
                (struct.get $obj $a (ref.cast (ref $obj) (local.get $fn))) (local.get $constants)))))))
          (else
            (if (i32.lt_u (i31.get_u (ref.cast (ref i31) (local.get $pos))) (local.get $arity))
              (then
                ;; The successful fill authenticated this type's bootstrap
                ;; symbol and proved the first value in the same interval.
                ;; Keep its identity for the check on each subsequent move.
                (local.set $type (array.get $objects (local.get $slot) (i32.const 2)))
                (local.set $id (struct.get $obj $n (ref.cast (ref $obj) (local.get $type))))
                (array.set $objects (local.get $template) (i32.add (local.get $i) (i32.const 1)) (local.get $type))
                (array.set $digits (local.get $moves) (local.get $offset)
                  (i32.or (i32.shl (i32.add (local.get $i) (i32.const 1)) (i32.const 3))
                          (i31.get_u (ref.cast (ref i31) (local.get $pos)))))
                (array.set $digits (local.get $moves) (i32.add (local.get $offset) (i32.const 1)) (local.get $id))
                (local.set $offset (i32.add (local.get $offset) (i32.const 2)))))))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $slot-loop)))
      (struct.set $constructor-site $moves (local.get $row) (local.get $moves))
      (struct.set $constructor-site $constants (local.get $row) (local.get $constants))
      (struct.set $constructor-site $template (local.get $row) (local.get $template)))
    (return (local.get $row)))
  #@(ref.null $constructor-site))

(define-runtime-function $constructor-site-current
    (($row (ref $constructor-site)) ($owner :nullable-object)) (i32)
  (:locals ($plan (ref $constructor-plan)) ($class (ref $obj)) ($fn :nullable-object)
           ($symbol-make (ref null $initialization-check)) ($constant (ref $obj)) ($pair (ref $cons))
           ($name :nullable-object) ($scan :nullable-object) ($entry :nullable-object) ($binding (ref $initialization-check)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (struct.get $constructor-site $version (local.get $row)) (global.get $generic-dispatch-version))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $constructor-site $epoch (local.get $row)) (global.get $slot-access-token))))
    ;; Site admission already required an instance header. Only the class
    ;; pointer and its current binding can change.
    (local.set $class (ref.as_non_null (struct.get $constructor-site $class (local.get $row))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $class))
      (call $named-class ,(clos-library-reference 'standard-class)))))
    (local.set $plan (ref.as_non_null (struct.get $constructor-site $plan (local.get $row))))
    ;; The row builder checked the proper name as a symbol. An alias
    ;; needs its own live lookup, even for the same underlying class.
    (local.set $name (struct.get $constructor-site $name (local.get $row)))
    (br_if $miss (i32.eqz (ref.eq (local.get $class)
      (call $symbol-index-get (global.get $class-bindings) ,(checked-class-name-id-wat)))))
    (local.set $binding (ref.as_non_null (struct.get $constructor-site $make (local.get $row))))
    (local.set $symbol-make (struct.get $constructor-site $symbol-make (local.get $row)))
    (if (i32.eqz (ref.is_null (local.get $symbol-make))) (then
      (if (i32.eqz (ref.eq (local.get $name) (struct.get $constructor-site $designator (local.get $row))))
        (then (br_if $miss (i32.eqz (ref.eq (local.get $class) (call $named-class (struct.get $constructor-site $designator (local.get $row))))))))
      (if (i32.eqz (ref.eq (local.get $binding) (local.get $symbol-make)))
        (then (br_if $miss (i32.eqz (call $constructor-binding-current (ref.as_non_null (local.get $symbol-make)))))))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $constructor-site $class-root (local.get $row)) (struct.get $obj $b (local.get $class)))))
    (br_if $miss (ref.is_null (struct.get $cons $car (struct.get $constructor-site $finalized (local.get $row)))))
    (local.set $entry (struct.get $cons $car (struct.get $constructor-site $layout (local.get $row))))
    (if (ref.is_null (local.get $entry))
      (then (local.set $entry (call $constructor-property (local.get $class) ,(clos-library-reference :empty-layout)))))
    (br_if $miss (i32.eqz (ref.eq (local.get $entry) (struct.get $constructor-plan $layout (local.get $plan)))))
    (br_if $miss (i32.eqz (ref.eq (struct.get $generic-state $owner
      (struct.get $initialization-check $state (local.get $binding))) (local.get $owner))))
    (br_if $miss (i32.eqz (call $constructor-binding-current (local.get $binding))))
    (if (i32.eqz (call $constructor-live-init-p (local.get $plan))) (then
      (br_if $miss (i32.eqz (call $constructor-binding-current (ref.as_non_null (struct.get $constructor-plan $init (local.get $plan))))))
      (br_if $miss (i32.eqz (call $constructor-binding-current (ref.as_non_null (struct.get $constructor-plan $shared (local.get $plan))))))))
    (br_if $miss (i32.eqz (call $initialization-protocol-p (i32.const ,(initialization-mask)) (local.get $class))))
    (local.set $scan (struct.get $cons $car (struct.get $constructor-site $defaults-cell (local.get $row))))
    (br_if $miss (i32.eqz (ref.eq (local.get $scan) (struct.get $constructor-site $defaults (local.get $row)))))
    (if (i32.eqz (ref.is_null (local.get $scan))) (then
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $scan)) (i32.const 1)))
      (local.set $entry (call $car (local.get $scan)))
      (br_if $miss (i32.ne (call $call-next-small-list-count (local.get $entry)) (i32.const 3)))
      (br_if $miss (i32.eqz (ref.eq (call $car (local.get $entry)) (struct.get $constructor-site $effective-default-name (local.get $row)))))
      (local.set $fn (call $function-binding ,(clos-library-reference '%default-initargs)))
      (br_if $miss (ref.test (ref $native-function) (local.get $fn)))
      (br_if $miss (i32.ne (call $native-builtin-id (local.get $fn))
        (i32.const ,(1- (+ +clos-primitive-base+ (clos-primitive-op '%%standard-default-initargs))))))
      (local.set $fn (struct.get $constructor-site $default-function (local.get $row)))
      (if (i32.eqz (ref.is_null (local.get $fn))) (then
        (br_if $miss (i32.eqz (ref.eq (local.get $fn) (call $car (call $cdr (call $cdr (local.get $entry)))))))
        (br_if $miss (i32.eqz (call $constructor-constant-function-p (local.get $fn))))
        (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $fn))) (struct.get $constructor-site $default-value (local.get $row)))))))))
    (local.set $scan (struct.get $constructor-site $constants (local.get $row)))
    (loop $constant
      (if (ref.is_null (local.get $scan)) (then (return (i32.const 1))))
      ;; The private spine contains only CONSTANTLY objects admitted by
      ;; CONSTRUCTOR-FILL-VALUES. Recheck all mutable header fields.
      (local.set $pair (ref.cast (ref $cons) (local.get $scan)))
      (local.set $constant (ref.cast (ref $obj) (struct.get $cons $car (local.get $pair))))
      (local.set $pair (ref.cast (ref $cons) (struct.get $cons $cdr (local.get $pair))))
      (br_if $miss (i32.ne (struct.get $obj $n (local.get $constant)) (i32.const 2147483644)))
      (br_if $miss (i32.eqz (ref.is_null (struct.get $obj $b (local.get $constant)))))
      (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $constant)) (struct.get $cons $car (local.get $pair)))))
      (local.set $scan (struct.get $cons $cdr (local.get $pair))) (br $constant)))
  #@(i32.const 0))

;; Return a value index, 0 for absent, -1 for a matching default, or -2
;; for a malformed/oversized alias list. The operand packet is runtime-owned.
(define-runtime-function $constructor-site-position
    (($keys :nullable-object) ($packet (ref $objects)) ($default :nullable-object)) (i32)
  (:locals ($best i32) ($i i32) ($n i32) ($key :nullable-object))
  #@(loop $alias
    (if (ref.is_null (local.get $keys)) (then (return (local.get $best))))
    (if (i32.or (i32.eq (local.get $n) (i32.const 16))
          (i32.eqz (ref.test (ref $cons) (local.get $keys)))) (then (return (i32.const -2))))
    (local.set $key (call $car (local.get $keys)))
    (if (i32.eqz (call $constructor-symbol-p (local.get $key))) (then (return (i32.const -2))))
    (local.set $i (i32.const 1))
    (block $matched (loop $arg
      (br_if $matched (i32.ge_u (local.get $i) (array.len (local.get $packet))))
      (if (ref.eq (local.get $key) (array.get $objects (local.get $packet) (local.get $i)))
        (then
          ;; The default (-1 unsigned) follows every supplied value.
          (if (i32.or (i32.eqz (local.get $best)) (i32.lt_u (local.get $i) (local.get $best)))
            (then (local.set $best (i32.add (local.get $i) (i32.const 1)))))
          (br $matched)))
      (local.set $i (i32.add (local.get $i) (i32.const 2))) (br $arg)))
    (if (i32.and (i32.eqz (local.get $best))
          (i32.and (i32.eqz (ref.is_null (local.get $default))) (ref.eq (local.get $key) (local.get $default))))
      (then (local.set $best (i32.const -1))))
    (local.set $n (i32.add (local.get $n) (i32.const 1)))
    (local.set $keys (call $cdr (local.get $keys))) (br $alias))
  #@(i32.const -2))

;; One live ordered walk for the selected standard SHARED primary and
;; positional construction without a template. Snapshot the slot spine
;; before the first write. The slots, selectors and their metadata stay live.
(define-runtime-function $initialize-dense-slots
    (($class :nullable-object) ($object (ref $obj)) ($descriptor (ref $objects)) ($values (ref null $objects))
     ($selector :nullable-object) ($packet (ref $objects)) ($default-key :nullable-object) ($default-value :nullable-object))
    (:nullable-object)
  (:locals ($layout :nullable-object) ($slots :nullable-object) ($snapshot (ref $objects))
           ($n i32) ($index i32) ($slot :nullable-object) ($offset i32) ($name :nullable-object)
           ($pos i32) ($scan :nullable-object) ($value :nullable-object) ($fn :nullable-object)
           ($args :nullable-object) ($resume :nullable-object) ($pending :nullable-object))
  #@(local.set $layout (array.get $objects (local.get $descriptor) (i32.const 0)))
  #@(local.set $slots (local.get $layout))
  #@(block $general
    (br_if $general (i32.gt_u (array.len (local.get $descriptor)) (i32.const 65)))
    (local.set $snapshot (array.new_default $objects (i32.sub (array.len (local.get $descriptor)) (i32.const 1))))
    (block $copied (loop $copy
      (br_if $copied (i32.eq (local.get $n) (array.len (local.get $snapshot))))
      (br_if $general (i32.eqz (ref.test (ref $cons) (local.get $slots))))
      (local.set $slot (call $car (local.get $slots)))
      (br_if $general (ref.is_null (call $instance-header (local.get $slot))))
      (array.set $objects (local.get $snapshot) (local.get $n) (local.get $slot))
      (local.set $slots (call $cdr (local.get $slots)))
      (local.set $n (i32.add (local.get $n) (i32.const 1))) (br $copy)))
    (br_if $general (i32.eqz (ref.is_null (local.get $slots))))
    (block $slow (loop $next
      (if (i32.eq (local.get $index) (local.get $n)) (then (return (local.get $object))))
      ,(wat-fragment (miricl-cross::thread-work-gate-wat
        '(if (i32.or (i32.le_s (global.get $thread-budget) (i32.const 1))
                (i32.eqz (ref.is_null (global.get $thread-pending))))
           (then (local.set $values (ref.null $objects))))))
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (if (ref.is_null (local.get $values)) (then
        (local.set $values (call $constructor-residual-values
          (local.get $class) (local.get $object) (local.get $descriptor) (local.get $layout)))
        (br_if $slow (ref.is_null (local.get $values)))))
      (local.set $slot (array.get $objects (local.get $snapshot) (local.get $index)))
      (local.set $offset (i32.add (local.get $index) (i32.const 1)))
      (local.set $name (br_on_null $slow (call $constructor-local-name
        (local.get $slot) (local.get $descriptor) (local.get $offset))))
      (local.set $pos (call $constructor-site-position
        (call $constructor-property (local.get $slot) ,(clos-library-reference :initargs))
        (local.get $packet) (local.get $default-key)))
      (br_if $slow (i32.eq (local.get $pos) (i32.const -2)))
      (block $advance
        (if (local.get $pos)
          (then
            (if (i32.lt_s (local.get $pos) (i32.const 0))
              (then (local.set $value (local.get $default-value)))
              (else (local.set $value (array.get $objects (local.get $packet) (local.get $pos))))))
          (else
            ;; Explicit arguments win over prior writes, including NIL.
            ;; The selector affects only unsupplied, still unbound slots.
            (if (i32.eqz (ref.eq (local.get $selector) (call $symbol (i32.const 1)))) (then
              (br_if $slow (i32.lt_s (call $call-next-small-list-count (local.get $selector)) (i32.const 0)))
              (local.set $scan (local.get $selector))
              (block $selected (loop $name-loop
                (br_if $advance (ref.is_null (local.get $scan)))
                (br_if $selected (ref.eq (local.get $name) (call $car (local.get $scan))))
                (local.set $scan (call $cdr (local.get $scan))) (br $name-loop)))))
            (br_if $advance (i32.eqz (ref.eq (call $checked-vector-value (array.get $objects (ref.as_non_null (local.get $values)) (local.get $offset)))
              ,(clos-library-reference '%slot-unbound-marker))))
            (local.set $fn (call $constructor-property (local.get $slot) ,(clos-library-reference :initfunction)))
            (br_if $advance (ref.is_null (local.get $fn)))
            (br_if $slow (i32.eqz (ref.test (ref $obj) (local.get $fn))))
            (br_if $slow (i32.ne (call $tag (local.get $fn)) (i32.const 8)))
            (if (call $constructor-constant-function-p (local.get $fn))
              (then (local.set $value (struct.get $obj $a (ref.cast (ref $obj) (local.get $fn)))))
              (else
                (local.set $value (call $apply0 (local.get $fn) (ref.null eq)))
                (call $clear-values)
                ;; Save the already computed primary even if it is NIL.
                ;; A live setter after this checkpoint may be a user method.
                (if (global.get $thread-active) (then (call $thread-checkpoint)))
                (local.set $values (call $constructor-residual-values
                  (local.get $class) (local.get $object) (local.get $descriptor) (local.get $layout)))
                (if (if (result i32) (ref.is_null (local.get $values)) (then (i32.const 1))
                      (else (ref.is_null (call $constructor-local-name
                        (local.get $slot) (local.get $descriptor) (local.get $offset)))))
                  (then (local.set $pending (call $cons (local.get $value) (ref.null eq))) (br $slow)))))))
        (local.set $value (call $checked-vector-value (local.get $value)))
        (if (i32.eqz (call $initialization-value-proven-p (local.get $value)
              (call $constructor-property (local.get $slot) ,(clos-library-reference :type))))
          (then (local.set $pending (call $cons (local.get $value) (ref.null eq))) (br $slow)))
        (array.set $objects (ref.as_non_null (local.get $values)) (local.get $offset) (local.get $value)))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (br $next)))
    ;; Never replay a completed prefix, a callback or a computed value.
    (loop $remaining
      (local.set $n (i32.sub (local.get $n) (i32.const 1)))
      (local.set $slots (call $cons (array.get $objects (local.get $snapshot) (local.get $n)) (local.get $slots)))
      (br_if $remaining (i32.gt_u (local.get $n) (local.get $index))))
    (local.set $resume (call $cons (local.get $class) (call $cons (local.get $slots) (local.get $pending)))))
  #@(local.set $args (call $constructor-site-args (local.get $packet) (local.get $default-key) (local.get $default-value)))
  #@(return_call $clos-shared-initialize-cl (local.get $object) (local.get $selector)
    (local.get $args) (call $clos-method-metadata-function) (local.get $resume)))

(define-runtime-function $constructor-site-residual
    (($row (ref $constructor-site)) ($packet (ref $objects)) ($object :nullable-object)) (:nullable-object)
  (:locals ($plan (ref $constructor-plan)) ($args :nullable-object))
  #@(local.set $plan (ref.as_non_null (struct.get $constructor-site $plan (local.get $row))))
  ;; The constructor's protected APPLY frame discards all initializer
  ;; values. Pass every supplied and defaulted argument to the live call.
  #@(if (call $constructor-live-init-p (local.get $plan))
    (then
      (local.set $args (call $constructor-site-args (local.get $packet)
        (struct.get $constructor-site $default-key (local.get $row))
        (struct.get $constructor-site $default-value (local.get $row))))
      (drop ,(clos-default-call 'initialize-instance (list #@(local.get $object)) #@(local.get $args)))
      (call $clear-values)
      (return (local.get $object))))
  #@(return_call $initialize-dense-slots (struct.get $constructor-site $class (local.get $row))
    (ref.cast (ref $obj) (local.get $object)) (struct.get $constructor-plan $descriptor (local.get $plan))
    (ref.cast (ref $objects) (struct.get $obj $c (ref.cast (ref $obj) (local.get $object))))
    (call $symbol (i32.const 1)) (local.get $packet)
    (struct.get $constructor-site $default-key (local.get $row)) (struct.get $constructor-site $default-value (local.get $row))))

(define-runtime-function $constructor-site-instantiate
    (($row (ref $constructor-site)) ($packet (ref null $objects)) ($single :nullable-object)
     ($name :nullable-object)) (:nullable-object)
  (:locals ($plan (ref $constructor-plan)) ($descriptor (ref $objects)) ($source (ref $objects))
           ($values (ref $objects)) ($moves (ref $digits)) ($i i32) ($id i32)
           ($position i32) ($offset i32) ($item :nullable-object) ($object :nullable-object)
           ($scope-snapshot (ref $objects)) ($thrown i32) ($result :nullable-object)
           ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object))
  #@(local.set $plan (ref.as_non_null (struct.get $constructor-site $plan (local.get $row))))
  #@(local.set $descriptor (struct.get $constructor-plan $descriptor (local.get $plan)))
  #@(if (ref.is_null (struct.get $constructor-site $template (local.get $row)))
    (then
      (local.set $object (call $new-dense-instance (struct.get $constructor-site $class (local.get $row)) (local.get $descriptor)))
      (drop ,(wat-apply-frame #@(call $constructor-site-residual (local.get $row) (ref.as_non_null (local.get $packet)) (local.get $object))))
      (return (local.get $object))))
  #@(local.set $source (ref.as_non_null (struct.get $constructor-site $template (local.get $row))))
  #@(local.set $values (array.new_default $objects (array.len (local.get $source))))
  #@(array.copy $objects $objects (local.get $values) (i32.const 0) (local.get $source) (i32.const 0) (array.len (local.get $source)))
  #@(local.set $moves (ref.as_non_null (struct.get $constructor-site $moves (local.get $row))))
  #@(block $done (loop $move-loop
    (br_if $done (i32.eq (local.get $i) (array.len (local.get $moves))))
    (local.set $position (array.get $digits (local.get $moves) (local.get $i)))
    (br_if $done (i32.eqz (local.get $position)))
    (local.set $offset (i32.shr_u (local.get $position) (i32.const 3)))
    (local.set $item (if (result (ref null eq)) (ref.is_null (local.get $packet))
      (then (local.get $single))
      (else (array.get $objects (local.get $packet) (i32.add (i32.const 2)
        (i32.shl (i32.and (local.get $position) (i32.const 7)) (i32.const 1)))))))
    ;; Recheck each supplied value, including each destination of a
    ;; shared key. No object is observable until every move has succeeded.
    ;; On failure leave the checked call to the original captured callee.
    (local.set $id (array.get $digits (local.get $moves) (i32.add (local.get $i) (i32.const 1))))
    (if (i32.eqz (ref.eq (array.get $objects (global.get $symbols) (local.get $id))
        (array.get $objects (local.get $source) (local.get $offset))))
      (then (return (ref.null eq))))
    (if (i32.ne (call $initialization-predicate (local.get $id) (local.get $item)) (i32.const 1))
      (then (return (ref.null eq))))
    (array.set $objects (local.get $values) (local.get $offset) (local.get $item))
    (local.set $i (i32.add (local.get $i) (i32.const 2))) (br $move-loop)))
  #@(call $node (i32.const 23) (i32.const 0) (struct.get $constructor-site $class (local.get $row)) (local.get $descriptor) (local.get $values)))

;; Fixed native calls pass one or three operands directly. HIR and wide
;; native calls supply an owned packet. A sole key and its value also
;; travel separately for the direct match and store. Every caller checks
;; all operands and takes the entry checkpoint before this lookup.
(define-runtime-function $constructor-site-call
    (($owner :nullable-object) ($designator :nullable-object) ($key :nullable-object)
     ($value :nullable-object) ($count i32) ($packet (ref null $objects))) (:nullable-object)
  (:locals ($rows (ref $objects)) ($row (ref $constructor-site)) ($entry (ref null $constructor-site)) ($i i32)
           ($limit i32) ($cost i32))
  #@(block $fallback
    (br_if $fallback (global.get $debug-evaluating))
    ;; Leave one unit for the next serviceable observation. A validated
    ;; row gives the exact slot count. Cold admission needs room for 64.
    (local.set $limit (call $native-work-limit (i32.const 67)))
    (br_if $fallback (i32.le_u (local.get $limit) (i32.const 2)))
    ;; A hit matches every key against an already validated plan. On a
    ;; miss, only an exact match to an existing plan can authorize building.
    (if (ref.is_null (global.get $constructor-site-rows)) (then
      (global.set $constructor-site-rows (array.new_default $objects (i32.const 8)))))
    (local.set $rows (ref.as_non_null (global.get $constructor-site-rows)))
    (block $found (block $build (loop $probe
      (br_if $build (i32.eq (local.get $i) (i32.const 8)))
      (local.set $entry (ref.cast (ref null $constructor-site) (array.get $objects (local.get $rows) (local.get $i))))
      (br_if $build (ref.is_null (local.get $entry)))
      (local.set $row (ref.as_non_null (local.get $entry)))
      (if (call $constructor-site-match (local.get $row) (local.get $designator) (local.get $key)
            (local.get $count) (local.get $packet))
        (then
          (local.set $cost (i32.add (i32.const 2)
            (struct.get $constructor-plan $count (ref.as_non_null (struct.get $constructor-site $plan (local.get $row))))))
          (br_if $fallback (i32.le_u (local.get $limit) (local.get $cost)))
          (br_if $found (call $constructor-site-current (local.get $row) (local.get $owner)))
          (br $build)))
      (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $probe)))
      (br_if $fallback (i32.le_u (local.get $limit) (i32.const 66)))
      (local.set $packet (call $constructor-site-packet (local.get $designator)
        (local.get $key) (local.get $value) (local.get $count) (local.get $packet)))
      (local.set $entry (call $constructor-site-build (local.get $owner) (local.get $designator) (ref.as_non_null (local.get $packet))))
      (br_if $fallback (ref.is_null (local.get $entry)))
      (local.set $row (ref.as_non_null (local.get $entry)))
      (local.set $cost (i32.add (i32.const 2)
        (struct.get $constructor-plan $count (ref.as_non_null (struct.get $constructor-site $plan (local.get $row))))))
      (if (i32.eq (local.get $i) (i32.const 8)) (then
        (local.set $i (global.get $constructor-site-next))
        (global.set $constructor-site-next (i32.and (i32.add (local.get $i) (i32.const 1)) (i32.const 7)))))
      (array.set $objects (local.get $rows) (local.get $i) (local.get $row)))
    ;; Account for the constructor entry, symbol redispatch and the bounded
    ;; slot traversal before any initializer can run and reenter.
    ,(wat-fragment (miricl-cross::thread-work-gate-wat
       '(global.set $thread-budget (i32.sub (global.get $thread-budget) (local.get $cost)))))
    (if (ref.is_null (struct.get $constructor-site $template (local.get $entry)))
      (then (local.set $packet (call $constructor-site-packet (local.get $designator)
        (local.get $key) (local.get $value) (local.get $count) (local.get $packet)))))
    (return_call $constructor-site-instantiate (ref.as_non_null (local.get $entry))
      (local.get $packet) (local.get $value) (local.get $owner)))
  #@(ref.null eq))

(define-runtime-section clos-defaults-runtime-wat ()

  #@(global $constructor-site-rows (mut (ref null $objects)) (ref.null $objects))
  #@(global $constructor-site-next (mut i32) (i32.const 0))
  ($constructor-site-args) ($constructor-site-packet) ($constructor-site-match) ($constructor-site-build)
  ($constructor-layout-slot) ($constructor-local-name) ($constructor-residual-values) ($initialize-dense-slots)
  ($constructor-site-position) ($constructor-site-residual)
  ($constructor-site-current) ($constructor-site-instantiate) ($constructor-site-call)

  ;; These roots are absent from saved Lisp roots. Restoring an image starts
  ;; with no executable constructor permissions, just like the slot-read cache.
  #@(type $initialization-check (struct
    (field $adapter (ref $direct-function)) (field $body (ref $obj)) (field $opcode i32)
    (field $state (ref $generic-state)) (field $properties (ref null eq))
    (field $method (ref $obj)) (field $root (ref null eq)) (field $cell (ref $cons))
    (field $name (ref null $obj)) (field $token-cell (ref null $cons)) (field $token (ref null eq))
    (field $discriminator-cell (ref null $cons)) (field $discriminator (ref null eq))))
  #@(type $initialization-bundle (array (mut (ref $initialization-check))))
  #@(global $initialization-bundle (mut (ref null $initialization-bundle)) (ref.null $initialization-bundle))
  #@(type $constructor-plan (struct (field $class (ref null eq)) (field $keys (ref $objects))
    (field $layout (ref null eq)) (field $descriptor (ref $objects)) (field $slots (ref $objects)) (field $count i32) (field $shared-storage i32)
    (field $init (ref null $initialization-check)) (field $shared (ref null $initialization-check))))
  ;; Runtime-only rows are populated before publication. Their typed fields
  ;; carry checked locations. The values of those locations stay live.
  #@(type $constructor-site (struct
     (field $designator (mut (ref null eq))) (field $argument-count (mut i32))
     (field $class (mut (ref null $obj))) (field $name (mut (ref null eq)))
     (field $plan (mut (ref null $constructor-plan))) (field $make (mut (ref null $initialization-check)))
     (field $symbol-make (mut (ref null $initialization-check))) (field $effective-default-name (mut (ref null eq)))
     (field $defaults-cell (mut (ref null $cons))) (field $defaults (mut (ref null eq)))
     (field $default-key (mut (ref null eq))) (field $default-function (mut (ref null eq)))
     (field $default-value (mut (ref null eq))) (field $finalized (mut (ref null $cons)))
     (field $layout (mut (ref null $cons))) (field $class-root (mut (ref null eq)))
     (field $template (mut (ref null $objects))) (field $moves (mut (ref null $digits)))
     (field $constants (mut (ref null eq))) (field $version (mut (ref null eq)))
     (field $epoch (mut (ref null eq)))))
  #@(global $constructor-plans (mut (ref null $objects)) (ref.null $objects))
  #@(global $constructor-plan-version (mut (ref null eq)) (ref.null eq))
  #@(global $constructor-plan-next (mut i32) (i32.const 0))
  #@(global $initialization-epoch (mut (ref null eq)) (ref.null eq))
  #@(global $initialization-headers (mut (ref null $objects)) (ref.null $objects))
  #@(global $initialization-scopes (mut (ref null $objects)) (ref.null $objects))
  #@(global $initialization-standard (mut i32) (i32.const 0))
  (runtime-word-table '$initialization-tag-ranges (initialization-tag-ranges))
  ($initialization-predicate) ($initialization-value-proven-p) ($initialization-sole-method) ($initialization-arity-p) ($initialization-primary-p)
  ($initialization-binding) ($initialization-method-p) ($initialization-certify) ($initialization-current-p)
  ($ordinary-dense-class-p) ($instance-slot-location) ($checked-slot-cell)
  ($checked-location-values) ($slot-location-value) ($store-slot-location)
  ($initialization-scoped-headers) ($initialization-protocol-p) ($exact-clos-instance-p) ($initialization-slot-cell)
  ($constructor-property) ($constructor-symbol-p) ($constructor-class-match) ($bounded-class-match) ($constructor-default-binding) ($constructor-binding-current)
  ($constructor-arguments-match-p) ($constructor-constant-function-p) ($constructor-fill-values) ($constructor-plan-base) ($constructor-find-plan) ($constructor-plan-build) ($constructor-live-init-p) ($constructor-plan-call)
  ($clos-default-call1)
  #@(global $clos-method-metadata-function (mut (ref null eq)) (ref.null eq))
  ($clos-method-metadata-function) ($clos-method-metadata-call) ($clos-method-metadata-value)
  ($clos-class-precedence-cl) ($clos-class-slots-cl) ($clos-class-default-initargs-cl)
  ($clos-default-initargs-cl) ($clos-shared-initialize-cl) ($clos-find-slot-cl)
  #@(global $clos-initarg-metadata-function (mut (ref null eq)) (ref.null eq))
  ($clos-initarg-metadata-function) ($clos-initarg-metadata-call) ($clos-initarg-metadata-value)
  #@(type $method-initarg-profile (struct (field $lambda-list (ref null eq)) (field $profile (ref null eq))
    (field $source (ref null eq)) (field $proof (mut (ref null eq)))))
  ;; Process-only capability: deserialized profiles must validate their compact
  ;; source mapping before acquiring this process's fast-path proof.
  #@(global $method-profile-proof (mut (ref null eq)) (ref.null eq))
  ($clos-initarg-copy-profile) ($clos-initialize-method-profile) ($clos-allocate-method)
  ($clos-initarg-profile) ($clos-initarg-profile-cl) ($clos-canonical-method-p-cl)
  ($clos-initarg-source-cl) ($clos-initarg-profile-matches-cl)
  ($clos-check-initargs-cl) ($clos-allocate-instance-cl) ($standard-allocate-storage)
  ($clos-applicable-class-key-p) ($clos-applicable-cache-hit)
  #@(global $slot-access-token (mut (ref null eq)) (ref.null eq))
  #@(type $dense-accessor (struct (field $function (ref $direct-function))
    (field $token (ref null eq)) (field $class (ref null eq)) (field $layout (ref null eq))
    (field $name (ref null eq)) (field $position i32) (field $type (ref null eq))))
  #@(type $dense-accessors (array (mut (ref null $dense-accessor))))
  #@(global $dense-accessor-owners (ref $dense-accessors)
    (array.new_default $dense-accessors (i32.const ,*dense-accessor-owner-count*)))
  #@(global $slot-access-cache (mut (ref null $objects)) (ref.null $objects))
  #@(global $slot-cache-epoch (mut (ref null eq)) (ref.null eq))
  #@(global $slot-access-probe-epoch (mut (ref null eq)) (ref.null eq))
  #@(global $slot-access-probe-allowed (mut i32) (i32.const -1))
  ($slot-access-probe-permitted) ($cached-instance-slot) ($instance-slot-operation)
  ($invalidate-slot-access) ($slot-protocols-standard-p) ($specialize-accessor) ($specialized-slot-call) ($specialized-slot-operation)
  ($raw-instance-access)
  ($clos-meta-value) ($instance-slot-storage) ($standard-slot-cell) ($standard-slot-call)
  ($standard-allocate-instance) ($shared-plan-fill) ($shared-initialize-general) ($standard-shared-initialize) ($standard-default-initargs)
  ($standard-check-initargs) ($standard-clos-call))
