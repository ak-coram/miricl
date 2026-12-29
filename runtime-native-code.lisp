;;;; Stable boxed entry convention for independently compiled Wasm modules.
;;;; Extern references cross the module boundary; values remain WasmGC objects.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun native-object (form) `(ref.cast (ref null eq) (any.convert_extern ,form)))
(defun native-external (form) `(extern.convert_any ,form))
(defun native-context (form) `(ref.cast (ref $native-context) (any.convert_extern ,form)))

(define-runtime-function $native-install
    (($code :nullable-object) ($literals :nullable-object) ($name :nullable-object)) (:nullable-object)
  (:locals ($bank (ref $native-bank)) ($size i32) ($done i32) ($strip i32))
  (wat-fail-when #@(ref.is_null (table.get ,(if *wasi-static-linking* '$wasi-linked '$native-services)
                                 (i32.const 0))) :unsupported)
  ;; EMIT-NATIVE-MODULE returns its literal vector to callers. Own the pool's
  ;; container before installing code whose proofs depend on constant entries;
  ;; preserve the identity and mutability of the literal objects themselves.
  #@(if (i32.eqz (ref.is_null (local.get $literals)))
    (then
      (call $check-type (local.get $literals) (call $symbol (i32.const ,(runtime-symbol-id 'simple-vector))))
      ;; The physical length is fixed. As in TRY-ARRAY-SLICE, recheck
      ;; mutable storage after every service opportunity, even at size zero.
      (local.set $size (call $vector-length (call $vector-data (local.get $literals))))
      (block $owned
        (block $fallback
          (br_if $fallback (global.get $debug-evaluating))
          (call $thread-checkpoint)
          (drop (call $vector-data (local.get $literals)))
          (local.set $bank (array.new_default $native-bank (local.get $size)))
          (block $complete (loop $next
            (br_if $complete (i32.eq (local.get $done) (local.get $size)))
            (local.set $strip (call $sequence-strip-limit (i32.sub (local.get $size) (local.get $done)) (i32.const 2)))
            (br_if $fallback (i32.eqz (local.get $strip)))
            (call $copy-reference-region (local.get $bank) (call $vector-data (local.get $literals))
              (local.get $done) (local.get $done) (local.get $strip))
            (local.set $done (i32.add (local.get $done) (local.get $strip)))
            (call $sequence-strip-complete (local.get $strip) (i32.const 2))
            (br $next)))
          (call $clear-values)
          (local.set $literals (local.get $bank))
          (br $owned))
        ;; No prefix escaped. Restart the checked kernel from the live vector.
        (local.set $literals (ref.as_non_null
          (call $vector-slice-cl (local.get $literals) (call $int (i32.const 0)) (call $int (local.get $size))))))))
  (if *wasi-static-linking*
      #@(return_call $wasi-install (local.get $code) (local.get $literals) (local.get $name))
      #@(ref.cast (ref null eq) (any.convert_extern
        (call_indirect $native-services (type $native-service)
          (extern.convert_any (local.get $code)) (extern.convert_any (local.get $literals))
          (extern.convert_any (local.get $name)) (i32.const 0))))))

(define-runtime-function $compiler-image-function
    (($index i32) ($literals :nullable-object) ($name :nullable-object)) (:nullable-object)
  (if *native-compiler-image*
      (runtime-wat-sequence
        ;; Only the leading factory entries accept the packet ABI. The rest
        ;; of the table also retains typed workers for image serialization.
        (wat-fail-when #@(i32.ge_u (local.get $index)
          (i32.const ,(length (third *native-compiler-image*)))) :malformed-form)
        #@(ref.cast (ref null eq) (any.convert_extern
          (call $native-function (table.get $compiler-entries (local.get $index))
            (extern.convert_any (local.get $literals)) (extern.convert_any (local.get $name)) (i32.const 0)))))
      (runtime-wat-sequence (wat-fail :unsupported) #@(unreachable))))

(define-runtime-function $native-function
    (($entry funcref) ($literals externref) ($name externref) ($size i32)) (externref)
  (:export-raw "native-function")
  #@(return_call $native-function-with-code (local.get $entry) (local.get $literals)
    (local.get $name) (local.get $size) (ref.null extern)))

(define-runtime-function $native-function-with-code
    (($entry funcref) ($literals externref) ($name externref) ($size i32) ($code externref)) (externref)
  (:export-raw "core-native-function")
  #@(extern.convert_any (struct.new $native-function (call $allocate-object-tag (i32.const 8))
    (i32.const 0) (f64.const 1) (ref.null $digits)
    ,(native-object '(local.get $literals)) (ref.null eq) ,(native-object '(local.get $name))
    (ref.cast (ref null $native-bytes) (any.convert_extern (local.get $code)))
    (ref.cast (ref $native-entry) (local.get $entry)) (local.get $size) (ref.null $native-direct-code))))

(define-runtime-section native-check-closure-wat ()
  (wat-fail-when #@(i32.eqz (i32.and (ref.test (ref $native-entry) (local.get $entry))
    (ref.test (ref $native-function) (any.convert_extern (local.get $parent))))) :malformed-form))

;; Validate even on a cache hit. Neither lookup nor packet copying calls Lisp.
(define-runtime-function $native-capture-count
    (($entry funcref) ($parent externref) ($captures externref)) (i32)
  (:locals ($values :nullable-object) ($count i64))
  (native-check-closure-wat)
  #@(if (ref.is_null (local.get $captures)) (then (return (i32.const 0))))
  #@(local.set $values (call $native-checked-object (local.get $captures)))
  #@(if (ref.test (ref $objects) (local.get $values))
    (then (call $native-validate-packet (ref.cast (ref $objects) (local.get $values)))
      (return (array.len (ref.cast (ref $objects) (local.get $values))))))
  #@(local.set $count (call $checked-list-length (local.get $values) (i32.const 1)))
  (wat-fail-when #@(i64.gt_u (local.get $count) (i64.const 536870909)) :malformed-form)
  #@(i32.wrap_i64 (local.get $count)))

;; The entry and parent have passed NATIVE-CHECK-CLOSURE-WAT. VALUES
;; holds owned slots and ends with a private NIL cache slot. The closure
;; acquires no direct or scalar worker authority by construction.
(define-runtime-section native-new-closure-wat ()
  #@(extern.convert_any (struct.new $native-function (call $allocate-object-tag (i32.const 8))
    (i32.const 0) (f64.convert_i32_s (i32.add (local.get $arity) (i32.const 2)))
    (ref.null $digits)
    (struct.get $obj $a (ref.cast (ref $obj) ,(native-object '(local.get $parent))))
    (local.get $values) (ref.null eq)
    (struct.get $native-function $module (ref.cast (ref $native-function) ,(native-object '(local.get $parent))))
    (ref.cast (ref $native-entry) (local.get $entry))
    (struct.get $native-function $code-size (ref.cast (ref $native-function) ,(native-object '(local.get $parent)))) (ref.null $native-direct-code))))

;; F=1 denotes a general native entry. F=2+arity permits packed fixed calls.
(define-runtime-function $native-close-with-arity
    (($entry funcref) ($parent externref) ($captures externref) ($arity i32) ($count i32)) (externref)
  (:locals ($values :nullable-object) ($vector (ref $vector)) ($bank (ref $native-bank)))
  #@(local.set $values ,(native-object '(local.get $captures)))
  ;; Own the slots, sharing the captured objects (including mutable cells).
  ;; Leave the last logical element NIL for the private child cache.
  #@(if (i32.or (i32.eqz (local.get $count)) (ref.test (ref $objects) (local.get $values)))
    (then
      (local.set $bank (array.new_default $native-bank (i32.add (local.get $count) (i32.const 1))))
      (if (local.get $count)
        (then (array.copy $native-bank $objects (local.get $bank) (i32.const 0)
          (ref.cast (ref $objects) (local.get $values)) (i32.const 0) (local.get $count))))
      (local.set $values (local.get $bank)))
    (else
      ;; The checked list kernel needs a Lisp vector and repeats the last item.
      (local.set $vector (call $vector-allocate (i32.add (local.get $count) (i32.const 1))))
      (drop (call $fill-vector-from-list (local.get $vector) (local.get $values)))
      (array.set $vector (local.get $vector) (local.get $count) (ref.null eq))
      (local.set $values (local.get $vector))))
  (native-new-closure-wat))

(define-runtime-function $native-close
    (($entry funcref) ($parent externref) ($captures externref)) (externref)
  (:export-raw "native-close")
  #@(return_call $native-close-fixed (local.get $entry) (local.get $parent) (local.get $captures) (i32.const -1)))

(define-runtime-function $native-close-fixed
    (($entry funcref) ($parent externref) ($captures externref) ($arity i32)) (externref)
  (:export-raw "native-close-fixed")
  #@(return_call $native-close-with-arity (local.get $entry) (local.get $parent) (local.get $captures) (local.get $arity)
    (call $native-capture-count (local.get $entry) (local.get $parent) (local.get $captures))))

(define-runtime-function $native-close-cached
    (($entry funcref) ($parent externref) ($captured externref) ($arity i32) ($slot i32)) (externref)
  (:export-raw "native-close-cached")
  #@(return_call $native-close-cached-entries (local.get $entry) (ref.null func)
    (local.get $parent) (local.get $captured) (local.get $arity) (local.get $slot)))

(define-runtime-function $native-close-cached-entries
    (($entry funcref) ($worker funcref) ($parent externref) ($captured externref) ($arity i32) ($slot i32)) (externref)
  (:locals ($count i32) ($function :nullable-object) ($captures :nullable-object) ($data (ref $vector-base))
           ($index i32) ($cached :nullable-object) ($slow :nullable-object) ($step i32) ($value :nullable-object))
  #@(local.set $count (call $native-capture-count (local.get $entry) (local.get $parent) (local.get $captured)))
  #@(local.set $function ,(native-object '(local.get $parent)))
  #@(local.set $captures (struct.get $obj $b (ref.cast (ref $obj) (local.get $function))))
  #@(if (ref.is_null (local.get $captures))
    (then (local.set $captures (array.new_default $native-bank (i32.const 1)))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $function)) (local.get $captures))))
  #@(local.set $data (if (result (ref $vector-base)) (ref.test (ref $native-bank) (local.get $captures))
    (then (ref.cast (ref $native-bank) (local.get $captures)))
    (else (call $vector-data (local.get $captures)))))
  #@(local.set $index (i32.sub (array.len (local.get $data)) (ref.test (ref $vector) (local.get $data))))
  (wat-fail-when #@(i32.eqz (local.get $index)) :malformed-form)
  #@(local.set $index (i32.sub (local.get $index) (i32.const 1)))
  #@(local.set $cached (array.get $vector-base (local.get $data) (local.get $index)))
  #@(local.set $slow (local.get $cached))
  #@(block $missing (loop $next (br_if $missing (ref.is_null (local.get $cached)))
    ,(wat-fail-when #@(i32.eqz (ref.test (ref $obj) (local.get $cached))) :malformed-form)
    (if (i32.eq (call $value-n (local.get $cached)) (local.get $slot))
      (then
        (local.set $value (struct.get $obj $a (ref.cast (ref $obj) (local.get $cached))))
        ,(wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (local.get $value))) :malformed-form)
        (return (extern.convert_any (local.get $value)))))
    (local.set $cached (struct.get $obj $b (ref.cast (ref $obj) (local.get $cached))))
    (if (local.get $step) (then (local.set $slow (struct.get $obj $b (ref.cast (ref $obj) (local.get $slow))))))
    (local.set $step (i32.xor (local.get $step) (i32.const 1)))
    ,(wat-fail-when #@(i32.and (i32.eqz (ref.is_null (local.get $cached)))
                            (ref.eq (local.get $slow) (local.get $cached))) :malformed-form)
    (br $next)))
  #@(local.set $value ,(native-object '(call $native-close-with-arity
    (local.get $entry) (local.get $parent) (local.get $captured) (local.get $arity) (local.get $count))))
  #@(if (i32.eqz (ref.is_null (local.get $worker)))
    (then (local.set $value ,(native-object '(call $native-attach-scalar-root
      (extern.convert_any (local.get $value)) (local.get $worker))))))
  #@(array.set $vector-base (local.get $data) (local.get $index)
    (call $node (i32.const 9) (local.get $slot) (local.get $value)
      (array.get $vector-base (local.get $data) (local.get $index)) (ref.null eq)))
  #@(extern.convert_any (local.get $value)))

(define-runtime-function $native-close-scalar
    (($entry funcref) ($worker funcref) ($parent externref) ($captures externref) ($slot i32)) (externref)
  (:export-raw "native-close-scalar")
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-scalar-entry) (local.get $worker))) :malformed-form)
  (wat-fail-when #@(i32.lt_s (local.get $slot) (i32.const -1)) :malformed-form)
  #@(if (i32.ge_s (local.get $slot) (i32.const 0))
    (then (return_call $native-close-cached-entries (local.get $entry) (local.get $worker)
      (local.get $parent) (local.get $captures) (i32.const -1) (local.get $slot))))
  #@(return_call $native-attach-scalar-root (call $native-close (local.get $entry)
    (local.get $parent) (local.get $captures)) (local.get $worker)))

(define-runtime-function $native-close-static
    (($entry funcref) ($parent externref) ($arity i32) ($slot i32)) (externref)
  (:export-raw "native-close-static")
  #@(return_call $native-close-cached (local.get $entry) (local.get $parent) (ref.null extern)
    (local.get $arity) (local.get $slot)))

(define-runtime-function $native-location-code (($function :nullable-object)) ((ref null $obj))
  ;; A scalar worker can carry sites without losing its authenticated
  ;; calling convention. An unmarked scalar has no descriptor.
  #@(if (ref.test (ref $native-located-function) (local.get $function))
    (then (return (struct.get $native-located-function $debug-code
      (ref.cast (ref $native-located-function) (local.get $function))))))
  #@(ref.null $obj))

(define-runtime-function $native-with-arity (($function :nullable-object) ($arity i32)) (:nullable-object)
  (:locals ($copy (ref $native-function)) ($code (ref null $obj)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $arity) (i32.const 16))
    (i32.eqz (ref.test (ref $native-function) (local.get $function)))) :expected-designator)
  ;; The installer has already set the arity of a checked direct root.
  ;; Preserve that owner's identity. Incompatible copies acquire no grant.
  #@(if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $function)))
    (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2))))
    (then (return (local.get $function))))
  #@(local.set $copy (struct.new $native-function (call $allocate-object-tag (i32.const 8)) (i32.const 0)
    (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2)))
    (ref.null $digits)
    (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))
    (struct.get $obj $c (ref.cast (ref $obj) (local.get $function)))
    (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $function)))
    (struct.get $native-function $entry (ref.cast (ref $native-function) (local.get $function)))
    (struct.get $native-function $code-size (ref.cast (ref $native-function) (local.get $function)))
    (if (result (ref null $native-direct-code))
      (i32.and (i32.eqz (ref.test (ref $native-arity-code)
        (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $function)))))
        (i32.eq (i32.gt_u (local.get $arity) (i32.const 4))
          (f64.gt (struct.get $obj $f (ref.cast (ref $obj) (local.get $function))) (f64.const 6))))
      (then (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $function))))
      (else (ref.null $native-direct-code)))))
  #@(local.set $code (call $native-location-code (local.get $function)))
  #@(if (i32.eqz (ref.is_null (local.get $code)))
    (then (return_call $native-debug-wrap (local.get $copy) (ref.as_non_null (local.get $code))
      (struct.get $native-located-function $debug-id (ref.cast (ref $native-located-function) (local.get $function)))
      (ref.cast (ref $native-located-function) (local.get $function)))))
  #@(local.get $copy))

(define-runtime-function $native-code-size (($function :nullable-object)) (:nullable-object)
  (:locals ($size i32))
  ;; Methods expose a MOP adapter while normal invocation uses
  ;; the retained body. Report that body's native code just as for an ordinary
  ;; compiled closure, including when the adapter itself has no module bytes.
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then (if (i32.and (i32.ge_u (struct.get $direct-function $mode
        (ref.cast (ref $direct-function) (local.get $function))) (i32.const 17))
        (i32.le_u (struct.get $direct-function $mode
        (ref.cast (ref $direct-function) (local.get $function))) (i32.const 19)))
      (then (return_call $native-code-size
        (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function))))))))
  #@(if (ref.test (ref $native-function) (local.get $function))
    (then
      (local.set $size (struct.get $native-function $code-size (ref.cast (ref $native-function) (local.get $function))))
      (if (local.get $size) (then (return (call $int (local.get $size)))))))
  #@(ref.null eq))

(defun native-location-wrapper (type)
  (wat-fragment #@(struct.new ,type (call $allocate-object-tag (i32.const 8)) (i32.const 0)
    (struct.get $obj $f (ref.cast (ref $obj) (local.get $function)))
    (ref.null $digits)
    (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))
    (struct.get $obj $c (ref.cast (ref $obj) (local.get $function)))
    (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $function)))
    (struct.get $native-function $entry (ref.cast (ref $native-function) (local.get $function)))
    (struct.get $native-function $code-size (ref.cast (ref $native-function) (local.get $function)))
    (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $function)))
    (local.get $code) (local.get $id) (local.get $map))))

(define-runtime-function $native-debug-wrap
    (($function :nullable-object) ($code (ref $obj)) ($id i32) ($copy-of (ref null $native-located-function))) (:object)
  (:locals ($raw :nullable-object) ($map (ref null $vector)))
  ;; Retained sites alone allow ordinary direct calls and tail reuse.
  ;; Only listed functions require the stronger debug dispatch policy.
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (local.get $function))) :malformed-form)
  (wat-fail-when #@(i32.ge_u (local.get $id) (call $vector-length (call $vector-data
    (struct.get $obj $a (local.get $code))))) :malformed-form)
  ;; The directory selects the initial map for each new root and child.
  ;; Once installed the owner holds the live map, including for arity copies.
  #@(if (ref.is_null (local.get $copy-of))
    (then
      (local.set $raw (struct.get $obj $b (local.get $code)))
      (if (i32.eqz (ref.is_null (local.get $raw)))
        (then (local.set $raw (call $vector-slot (call $vector-data (local.get $raw)) (local.get $id))))))
    (else (local.set $raw (struct.get $native-located-function $debug-map (local.get $copy-of)))))
  #@(if (i32.eqz (ref.is_null (local.get $raw))) (then (local.set $map (call $vector-data (local.get $raw)))))
  #@(if (i32.eqz (ref.is_null (call $vector-slot (call $vector-data (struct.get $obj $a (local.get $code)))
      (local.get $id))))
    (then (return ,(native-location-wrapper '$native-debug-function))))
  ;; A canonical WasmGC type cannot authorize a worker. Recheck the
  ;; original runtime owner and construct a fresh grant for this exact
  ;; entry and worker. In particular never copy the old count mask.
  #@(if (ref.test (ref $native-scalar-function) (local.get $function))
    (then (if (call $native-scalar-owner-p (ref.cast (ref $native-scalar-function) (local.get $function)))
      (then (if (ref.is_null (struct.get $native-function $direct (ref.cast (ref $native-function) (local.get $function))))
        (then (return_call $native-scalar-owner
          (ref.cast (ref $native-function) (local.get $function))
          (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $function)))
          (local.get $code) (local.get $id) (local.get $map))))))))
  (native-location-wrapper '$native-located-function))

(define-runtime-function $native-debug-attach
    (($function :nullable-object) ($descriptor :nullable-object) ($id i32)) (:object)
  (:locals ($slots (ref $vector)) ($source :nullable-object) ($info :nullable-object)
           ($code (ref null $obj)) ($data (ref null $native-bytes)) ($module (ref null $native-bytes))
           ($start i32) ($length i32) ($i i32))
  ;; Release the one in-progress FASL snapshot on normal and exceptional
  ;; exits. A nested load can evict it. The next root then validates anew.
  #@(if (i32.and (ref.is_null (local.get $function)) (ref.is_null (local.get $descriptor)))
    (then
      (global.set $native-debug-descriptor (ref.null eq))
      (global.set $native-debug-code (ref.null $obj))
      (global.set $native-debug-data (ref.null $native-bytes))
      (global.set $native-debug-module (ref.null $native-bytes))
      (return (call $symbol (i32.const 1)))))
  #@(local.set $slots (call $vector-data (local.get $descriptor)))
  (wat-fail-when #@(i32.ne (call $vector-length (local.get $slots)) (i32.const 4)) :malformed-form)
  ;; A native FASL validates and packs a private snapshot before installing
  ;; any entry. Its entries share that snapshot, keyed by descriptor identity.
  ;; The cache has one slot outside image roots and never owns a callable.
  #@(if (ref.eq (local.get $descriptor) (global.get $native-debug-descriptor))
    (then (local.set $code (ref.as_non_null (global.get $native-debug-code)))
      (local.set $data (global.get $native-debug-data)))
    (else
      (local.set $info ,(if *wasi-static-linking*
                            (wat-fragment #@(call $wasi-native-debug-info (local.get $descriptor) (local.get $slots)))
                            (wat-fragment #@(call $apply ,(clos-library-reference 'miricl-compiler::copy-native-debug-info)
                              (call $cons (local.get $descriptor) (ref.null eq))))))
      (local.set $slots (call $vector-data (local.get $info)))
      (local.set $source (call $vector-slot (local.get $slots) (i32.const 3)))
      (if (i32.eqz (ref.is_null (local.get $source))) (then
        (call $native-code-bytes (extern.convert_any (local.get $source)))
        (local.set $length) (local.set $start)
        (local.set $data (array.new_default $native-bytes (local.get $length)))
        (block $done (loop $pack (br_if $done (i32.eq (local.get $i) (local.get $length)))
          (array.set $native-bytes (local.get $data) (local.get $i)
            (i32.load8_u (i32.add (local.get $start) (local.get $i))))
          (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $pack)))))
      (local.set $code ,(wat-new-object #@(i32.const 9) :n #@(local.get $length)
        :a #@(call $vector-slot (local.get $slots) (i32.const 0))
        :b #@(call $vector-slot (local.get $slots) (i32.const 1))
        :c #@(call $vector-slot (local.get $slots) (i32.const 2))))
      (if (ref.is_null (local.get $function)) (then
        (global.set $native-debug-descriptor (local.get $descriptor))
        (global.set $native-debug-data (local.get $data))
        (global.set $native-debug-module (ref.null $native-bytes))
        (global.set $native-debug-code (local.get $code))))))
  #@(if (ref.is_null (local.get $function)) (then (return (call $symbol (i32.const 1)))))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (local.get $function))) :malformed-form)
  #@(local.set $module (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $function))))
  ;; Only the executable owns the module in an image. Slot C preserves
  ;; the sparse root ordinals. Hosts without packed module storage use
  ;; that slot instead for the private listing bytes.
  #@(if (ref.is_null (local.get $module))
    (then (struct.set $obj $c (local.get $code) (local.get $data)))
    (else
    (if (i32.eqz (ref.is_null (local.get $data)))
      (then
        (local.set $length (struct.get $obj $n (local.get $code)))
        ,(wat-fail-when #@(i32.ne (array.len (local.get $module)) (local.get $length)) :malformed-form)
        (local.set $i (i32.const 0))
        (block $done (loop $check (br_if $done (i32.eq (local.get $i) (local.get $length)))
          ,(wat-fail-when #@(i32.ne (array.get_u $native-bytes (local.get $module) (local.get $i))
                                    (array.get_u $native-bytes (local.get $data) (local.get $i))) :malformed-form)
          (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $check)))
        (if (ref.eq (global.get $native-debug-code) (local.get $code))
          (then (global.set $native-debug-module (local.get $module))
            (global.set $native-debug-data (ref.null $native-bytes)))))
      (else
        ,(wat-fail-when #@(i32.and (i32.ne (struct.get $obj $n (local.get $code)) (i32.const 0))
          (i32.eqz (ref.eq (global.get $native-debug-module) (local.get $module)))) :malformed-form)))))
  #@(call $native-debug-wrap (local.get $function) (ref.as_non_null (local.get $code)) (local.get $id)
    (ref.null $native-located-function)))

(define-runtime-function $native-debug-close
    (($function externref) ($parent externref) ($id i32)) (externref)
  (:export-raw "native-debug-close")
  (:locals ($owner :nullable-object) ($child :nullable-object) ($code (ref null $obj)))
  #@(local.set $owner (call $native-checked-object (local.get $parent)))
  #@(local.set $code (call $native-location-code (local.get $owner)))
  #@(if (i32.eqz (ref.is_null (local.get $code)))
    (then
      (local.set $child (call $native-checked-object (local.get $function)))
      ,(wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (local.get $child))) :malformed-form)
      ,(wat-fail-when #@(i32.eqz (ref.eq
        (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $child)))
        (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $owner))))) :malformed-form)
      (return (extern.convert_any (call $native-debug-wrap (local.get $child)
        (ref.as_non_null (local.get $code)) (local.get $id) (ref.null $native-located-function))))))
  #@(local.get $function))

;; Listings and the general marker decoder share the live owner map.
;; Count decoding can run Lisp. The next marker must read the owner again.
(define-runtime-function $native-location-map
    (($function (ref $native-located-function))) ((ref null $vector) (ref null $obj))
  (:locals ($code (ref null $obj)) ($map (ref null $vector)))
  #@(local.set $code (struct.get $native-located-function $debug-code (local.get $function)))
  #@(block $found (result (ref null $vector))
    (if (ref.is_null (local.get $code)) (then (br $found (ref.null $vector))))
    (local.set $map (struct.get $native-located-function $debug-map (local.get $function)))
    (if (ref.is_null (local.get $map)) (then (br $found (ref.null $vector))))
    (call $vector-data (local.get $map)))
  #@(local.get $code))

;; HIR and native markers share the live slot and ordinary writes. A failed
;; marker probe does not run Lisp or poll, so the slot remains current.
(define-runtime-section active-frame-wat ()
  #@(if (i32.eqz (global.get $backtrace-depth)) (then (return)))
  #@(local.set $slot ,(backtrace-slot-wat))
  #@(local.set $frame (array.get $objects (global.get $backtrace-frames) (local.get $slot))))

(define-runtime-section write-frame-location-wat (source &key native)
  ;; A frameless entry cannot borrow its caller's site. A previously saved
  ;; frame can cross the host boundary. Always resolve the live map.
  #@(if (i32.eqz (ref.eq (local.get $frame) (local.get $function)))
    (then
      (if (i32.eqz (call $located-frame-p (local.get $frame))) (then (return)))
      (if (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $frame)))
                            (local.get $function))) (then (return)))))
  ;; A missing live map clears the previous site just like an explicit
  ;; zero marker. In both cases $map is null and a bare frame stays bare.
  #@(if (local.get $index)
    (then
      (if (ref.is_null (local.tee $map ,source))
        (then (local.set $index (i32.const 0)))
        (else
          ,(wat-fail-when #@(i32.ne (array.len (local.get $map)) (i32.const 5)) :malformed-form)
          ,(wat-fragment (if native
               ;; Native workers can reuse a publication over a quiet interval.
               ;; Only accept a count that NATURAL-COUNT will validate without
               ;; servicing work. A positive count through 4096 fits one limb.
               ;; Updating a materialized frame must not change its own count.
               #@(block
                 (local.set $raw (array.get $vector (local.get $map) (i32.const 3)))
                 (block $quiet
                   (block $bad
                     (br_if $bad (ref.eq (local.get $raw) (local.get $frame)))
                     (if (ref.test (ref i31) (local.get $raw))
                       (then
                         (br_if $quiet (i32.ge_s (i31.get_s (ref.cast (ref i31) (local.get $raw))) (i32.const 0)))
                         (br $bad)))
                     (br_if $bad (i32.eqz (ref.test (ref $obj) (local.get $raw))))
                     (br_if $bad (i32.ne (i32.and (struct.get $obj $tag
                       (ref.cast (ref $obj) (local.get $raw))) (i32.const 63)) (i32.const 1)))
                     (br_if $bad (i32.ne (struct.get $obj $n
                       (ref.cast (ref $obj) (local.get $raw))) (i32.const 1)))
                     (br_if $quiet (ref.test (ref $fixnum) (local.get $raw)))
                     (br_if $quiet (i32.eq (array.len (br_on_null $bad
                       (struct.get $obj $digits (ref.cast (ref $obj) (local.get $raw))))) (i32.const 1))))
                   ;; Keep the ordinary diagnostics and limb checks on errors.
                   (drop (call $natural-count (local.get $raw)))
                   ,(wat-fail :malformed-form))
                 (local.set $count (call $natural-count (local.get $raw))))
               #@(local.set $count (call $natural-count (array.get $vector (local.get $map) (i32.const 3))))))
          ,(wat-fail-when #@(i32.or (i32.gt_u (local.get $index) (local.get $count))
                                    (i32.gt_u (local.get $count) (i32.const 4096))) :malformed-form)))))
  #@(if (ref.eq (local.get $frame) (local.get $function))
    (then
      (if (local.get $index)
        (then (array.set $objects (global.get $backtrace-frames) (local.get $slot)
          ,(wat-new-object #@(i32.const 9) :n #@(local.get $index) :a #@(local.get $function)
                           :b #@(local.get $map) :c #@(global.get $location-marker))))))
    (else
      (struct.set $obj $n (ref.cast (ref $obj) (local.get $frame)) (local.get $index))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $frame)) (local.get $map)))))

(define-runtime-section set-frame-location-wat (source)
  (active-frame-wat)
  ;; As for native sites, keep a bare HIR owner's map and index in its
  ;; ring slot until a diagnostic or displacement needs a wrapper.
  ;; Only an immediate count can take this path without running Lisp.
  #@(block $ordinary
    (br_if $ordinary (i32.eqz (ref.eq (local.get $frame) (local.get $function))))
    (if (local.get $index)
      (then
        (local.set $map (br_on_null $ordinary ,source))
        (br_if $ordinary (i32.ne (array.len (local.get $map)) (i32.const 5)))
        (local.set $raw (array.get $vector (local.get $map) (i32.const 3)))
        (br_if $ordinary (i32.eqz (ref.test (ref i31) (local.get $raw))))
        (local.set $count (i31.get_u (ref.cast (ref i31) (local.get $raw))))
        (br_if $ordinary (i32.gt_u (local.get $count) (i32.const 4096)))
        (br_if $ordinary (i32.gt_u (local.get $index) (local.get $count)))
        (array.set $objects (global.get $backtrace-frames)
          (i32.add (local.get $slot) (i32.const 2)) (ref.i31 (local.get $index)))))
    ;; A zero marker clears the map, leaving the old immediate unreachable.
    (if (i32.eqz (ref.eq (local.get $map) (array.get $objects (global.get $backtrace-frames)
        (i32.add (local.get $slot) (i32.const 1)))))
      (then (array.set $objects (global.get $backtrace-frames)
        (i32.add (local.get $slot) (i32.const 1)) (local.get $map))))
    (return))
  #@(local.set $frame (call $materialize-backtrace-frame (local.get $slot)))
  (write-frame-location-wat source))

(define-runtime-function $native-site-slow
    (($function (ref $native-located-function)) ($index i32) ($slot i32) ($frame :nullable-object)) ()
  (:locals ($map (ref null $vector)) ($count i32) ($raw :nullable-object))
  ;; The general count decoder can service work before the packet's
  ;; first arity check. Fall back to an ordinary slot scan there.
  #@(global.set $native-arity-transfer (ref.null $objects))
  (write-frame-location-wat
    '(block (result (ref null $vector))
       (call $native-location-map (local.get $function))
       (drop)) :native t))

;; The caller has checked the extent. Inline the remaining test from
;; $vector-shape-length so the live links need not spill across a call.
;; The identity word must be null or an i31 in [1, 2^26 - 1].
(define-runtime-section native-site-word-wat (data length)
  #@(block $done
    (br_if $miss (i32.ge_u (i32.sub (i31.get_u (br_on_cast_fail $ordinary (ref eq) (ref i31)
      (br_on_null $done (array.get $vector (local.get ,data) ,length)))) (i32.const 1))
      (i32.const 67108863)))))

;; Publication, loop guards and leaf guards check the same live owner
;; without servicing work. Check the physical extent before either read.
(define-runtime-section native-site-map-wat ()
  #@(br_if $miss (ref.is_null
    (struct.get $native-located-function $debug-code (local.get $function))))
  #@(local.set $map (br_on_null $miss
    (struct.get $native-located-function $debug-map (local.get $function))))
  #@(br_if $miss (i32.ne (array.len (local.get $map)) (i32.const 5)))
  #@(local.set $count (i31.get_u (br_on_cast_fail $ordinary (ref null eq) (ref i31)
    (array.get $vector (local.get $map) (i32.const 3)))))
  #@(br_if $miss (i32.gt_u (local.get $count) (i32.const 4096)))
  #@(br_if $miss (i32.gt_u (local.get $index) (local.get $count)))
  (native-site-word-wat '$map '(i32.const 4)))

(define-runtime-function $native-site (($owner externref) ($index i32)) ()
  (:export-raw "native-site")
  ;; Check the actual owner and its live map, even on a repeated site.
  ;; A foreign or materialized frame keeps the general sentinel checks.
  (:locals ($function (ref $native-located-function))
           ($slot i32) ($frames (ref $objects))
           ($map (ref $vector)) ($count i32))
  ;; A certified frameless call can pass a null owner.
  #@(if (ref.is_null (local.get $owner)) (then (return)))
  #@(drop (block $unlocated (result (ref null any))
    (local.set $function (br_on_cast_fail $unlocated (ref null any) (ref $native-located-function)
      (any.convert_extern (local.get $owner))))
    (if (i32.eqz (global.get $backtrace-depth)) (then (return)))
    (local.set $slot ,(backtrace-slot-wat))
    (local.set $frames (global.get $backtrace-frames))
    (drop (block $ordinary (result (ref null eq))
      (block $miss
        (br_if $miss (i32.eqz (local.get $index)))
        (br_if $miss (i32.eqz (ref.eq (local.get $function)
          (array.get $objects (local.get $frames) (local.get $slot)))))
        ,(native-site-map-wat)
        (if (i32.eqz (ref.eq (local.get $map) (array.get $objects (local.get $frames)
          (i32.add (local.get $slot) (i32.const 1)))))
          (then (array.set $objects (local.get $frames)
            (i32.add (local.get $slot) (i32.const 1)) (local.get $map))))
        (array.set $objects (local.get $frames)
          (i32.add (local.get $slot) (i32.const 2)) (ref.i31 (local.get $index)))
        (return))
      (ref.null eq)))
    (return_call $native-site-slow (local.get $function) (local.get $index) (local.get $slot)
      (call $materialize-backtrace-frame (local.get $slot))))))

;; A nonservicing group or a leaf can pass only valid markers. Recheck
;; the actual owner's map, including its vector identity word. Leave a
;; malformed map to the original marker and its servicing count decoder.
(define-runtime-function $native-sites-valid (($owner externref) ($index i32)) (i32)
  (:export-raw "native-sites-valid")
  (:locals ($function (ref $native-located-function)) ($frame :nullable-object)
           ($map (ref $vector)) ($count i32))
  #@(drop (block $unlocated (result (ref null any))
    (local.set $function (br_on_cast_fail $unlocated (ref null any) (ref $native-located-function)
      (any.convert_extern (local.get $owner))))
    (drop (block $ordinary (result (ref null eq))
      (block $miss
        ,(native-site-map-wat)
        ;; A restored frame can alias the code object. Only genuine wrapper
        ;; tags exclude its mutable N field from checked numeric or character
        ;; operands, including fixed axes of a ranked access.
        (if (global.get $backtrace-depth)
          (then
            (local.set $frame (array.get $objects (global.get $backtrace-frames) ,(backtrace-slot-wat)))
            (br_if $miss (ref.eq (struct.get $native-located-function $debug-code (local.get $function))
                                 (local.get $frame)))
            (if (call $located-frame-p (local.get $frame))
              (then (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $frame)))
                (i32.const 9)))))))
        (return (i32.const 1)))
      (ref.null eq)))
    (return (i32.const 0))))
  #@(i32.const 1))

(define-runtime-function $native-debug-info (($function :nullable-object)) (:nullable-object)
  (:locals ($code (ref null $obj)) ($index :nullable-object) ($bytes (ref $vector)) ($map :nullable-object)
           ($data (ref null $native-bytes)) ($length i32) ($i i32))
  #@(if (i32.eqz (ref.test (ref $native-debug-function) (local.get $function))) (then (return (ref.null eq))))
  #@(call $native-location-map (ref.cast (ref $native-located-function) (local.get $function)))
  #@(local.set $code) #@(local.set $map)
  #@(if (ref.is_null (local.get $code)) (then (return (ref.null eq))))
  #@(local.set $index (call $vector-slot (call $vector-data (struct.get $obj $a (local.get $code)))
    (struct.get $native-located-function $debug-id (ref.cast (ref $native-located-function) (local.get $function)))))
  #@(if (ref.is_null (local.get $index)) (then (return (ref.null eq))))
  ;; Expand only while DISASSEMBLE runs, for the existing Lisp byte reader.
  #@(local.set $length (call $value-n (local.get $code)))
  #@(if (ref.is_null (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $function))))
    (then
      ,(wat-fail-when #@(i32.eqz (ref.test (ref $native-bytes)
        (struct.get $obj $c (local.get $code)))) :malformed-form)
      (local.set $data (ref.cast (ref $native-bytes) (struct.get $obj $c (local.get $code)))))
    (else (local.set $data (ref.as_non_null
      (struct.get $native-function $module (ref.cast (ref $native-function) (local.get $function)))))))
  (wat-fail-when #@(i32.ne (local.get $length) (array.len (local.get $data))) :malformed-form)
  #@(local.set $bytes (call $vector-allocate (local.get $length)))
  #@(block $done (loop $unpack (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (array.set $vector (local.get $bytes) (local.get $i)
      (call $int (array.get_u $native-bytes (local.get $data) (local.get $i))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $unpack)))
  #@(if (i32.eqz (ref.is_null (local.get $map))) (then
    (local.set $index (call $cons (local.get $index)
      (call $apply ,(clos-library-reference 'miricl-compiler::export-location-map)
        (call $cons (local.get $map) (call $cons (local.get $index) (ref.null eq))))))))
  #@(call $cons (local.get $bytes) (local.get $index)))

(defun native-bank-slot-wat (field)
  ;; Mutable owners and banks can be supplied by foreign Wasm. Validate
  ;; both on every read. The caller still has to admit the eqref payload.
  (wat-fragment
    #@(block $slot (result (ref null eq))
      (drop
        (block $malformed (result (ref null any))
          (local.set $data (call $vector-data
            (block $ordinary (result (ref null eq))
              (local.set $bank
                (br_on_cast_fail $ordinary (ref null eq) (ref $native-bank)
                  (struct.get $native-function ,field
                    (br_on_cast_fail $malformed (ref null any) (ref $native-function)
                      (any.convert_extern (local.get $owner))))))
              (drop (br_if $malformed (ref.null any)
                (i32.ge_u (local.get $index) (array.len (local.get $bank)))))
              (br $slot (array.get $native-bank (local.get $bank) (local.get $index))))))
          ;; Foreign raw constructors, checked list closures and compiler
          ;; image factories can supply Lisp vectors with live hash words.
          (drop (br_if $malformed (ref.null any)
            (i32.ge_u (local.get $index) (call $vector-length (local.get $data)))))
          (br $slot (array.get $vector (local.get $data) (local.get $index)))))
      ,(wat-fail :malformed-form)
      unreachable)))

;; Resolve the executing closure's literal or capture bank at every grant.
;; Do not signal on malformed slots ahead of their ordinary observations.
(define-runtime-function $native-transfer-data (($name :nullable-object)) ((ref null $vector-base) i32)
  (:locals ($bank (ref $vector-base)) ($length i32))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $vector-base) (local.get $name))))
    (local.set $bank (ref.cast (ref $vector-base) (local.get $name)))
    (if (ref.test (ref $native-bank) (local.get $bank))
      (then (local.set $length (array.len (local.get $bank))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $bank))))
        (local.set $length (call $vector-shape-length (ref.cast (ref $vector) (local.get $bank))))
        (br_if $miss (i32.lt_s (local.get $length) (i32.const 0)))))
    (return (local.get $bank) (local.get $length)))
  #@(ref.null $vector-base) #@(i32.const 0))

(define-runtime-function $native-transfer-bank (($owner externref)) ((ref null $vector-base) i32)
  #@(if (ref.test (ref $native-function) (any.convert_extern (local.get $owner)))
    (then (return_call $native-transfer-data (struct.get $native-function $a
      (ref.cast (ref $native-function) (any.convert_extern (local.get $owner)))))))
  #@(ref.null $vector-base) #@(i32.const 0))

;; Each byte in SLOTS gives a one-based index in the live literal bank.
;; ID zero selects scalar TYPEP literals. For setters, also check every
;; name and the canonical binding of the supplied accessor ID.
(define-runtime-function $native-loop-literals-p (($owner externref) ($slots i32) ($id i32)) (i32)
  (:locals ($bank (ref null $vector-base)) ($pair (ref $cons)) ($length i32) ($index i32)
           ($setf (ref null $obj)) ($accessor (ref null $obj)) ($fn :nullable-object))
  #@(block $miss (result (ref null eq))
    (call $native-transfer-bank (local.get $owner)) (local.set $length) (local.set $bank)
    ;; No service can intervene. Validate both expected symbols once, then
    ;; require those exact objects in every live pair. Avoid signaling ID
    ;; or SYMBOLP on malformed speculative operands.
    (if (local.get $id)
      (then
        (if (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
          (then (return (i32.const 0))))
        ,@(loop for symbol in '($setf $accessor)
                for id in (list `(i32.const ,(runtime-symbol-id 'setf)) '(local.get $id))
                append `((local.set ,symbol (br_on_cast_fail $miss (ref null eq) (ref $obj)
                           (array.get $objects (global.get $symbols) ,id)))
                         (if (i32.or (i32.ne ,(wat-header-kind `(local.get ,symbol)) (i32.const 6))
                                     (i32.ne (struct.get $obj $n (local.get ,symbol)) ,id))
                           (then (return (i32.const 0))))))))
    (loop $next
      (local.set $index (i32.sub (i32.and (local.get $slots) (i32.const 255)) (i32.const 1)))
      (if (i32.ge_u (local.get $index) (local.get $length)) (then (return (i32.const 0))))
      ;; A physical cons passes both NATIVE-LITERAL and NATIVE-CHECKED-VALUE.
      ;; Scalar TYPEP then compares immediate bounds without reading the list.
      (local.set $pair (br_on_cast_fail $miss (ref null eq) (ref $cons)
        (array.get $vector-base (local.get $bank) (local.get $index))))
      (if (local.get $id)
        (then
          (if (i32.eqz (ref.eq (struct.get $cons $car (local.get $pair)) (local.get $setf)))
            (then (return (i32.const 0))))
          (local.set $pair (br_on_cast_fail $miss (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $pair))))
          (if (i32.eqz (i32.and (ref.eq (struct.get $cons $car (local.get $pair)) (local.get $accessor))
                               (ref.is_null (struct.get $cons $cdr (local.get $pair)))))
            (then (return (i32.const 0))))))
      (local.set $slots (i32.shr_u (local.get $slots) (i32.const 8)))
      (br_if $next (local.get $slots)))
    (if (i32.eqz (local.get $id)) (then (return (i32.const 1))))
    (local.set $fn (array.get $objects (struct.get $symbol-index $dense (global.get $setf-bindings))
      (local.get $id)))
    (return (i32.and (i32.eq (call $native-function-header-code (local.get $fn))
                             (i32.sub (i32.const -1) (local.get $id)))
      (ref.eq (local.get $fn) (array.get $objects (global.get $canonical-builtin-functions)
        (i32.add (i32.shl (local.get $id) (i32.const 1)) (i32.const 1)))))))
  #@(drop)
  #@(i32.const 0))

;; Scalar path. Gather the old window, then commit its final field mapping.
;; If windows overlap, the next iteration gathers the new live bits.
(define-runtime-function $packed-transfer-scalar
    (($blocks (ref $array-blocks)) ($first i32) ($n i32) ($step i32)
     ($span i32) ($scale i32) ($width i32) ($routes i32) ($weights i32)) (i64)
  (:locals ($i i32) ($snapshot i64) ($v i64) ($entry i32) ($sum i64))
  #@(loop $next
    (local.set $i (i32.const 0))
    (local.set $snapshot (i64.const 0))
    (loop $read
      (local.set $v (call $array-slot-get (local.get $blocks)
        (i32.add (local.get $first) (local.get $i)) (local.get $scale)))
      (local.set $snapshot (i64.or (local.get $snapshot) (i64.shl (local.get $v)
        (i64.extend_i32_u (i32.shl (local.get $i) (local.get $scale))))))
      (local.set $entry (i32.shr_u (local.get $weights) (local.get $i)))
      (if (i32.and (local.get $entry) (i32.const 257))
        (then
          (local.set $v (call $array-extend-lane (local.get $v) (local.get $width)))
          (local.set $sum (i64.add (local.get $sum) (select (local.get $v)
            (i64.sub (i64.const 0) (local.get $v)) (i32.and (local.get $entry) (i32.const 1)))))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $read (i32.lt_u (local.get $i) (local.get $span))))
    (loop $write
      (local.set $i (i32.sub (local.get $i) (i32.const 1)))
      (local.set $entry (i32.and (i32.shr_u (local.get $routes) (i32.shl (local.get $i) (i32.const 2)))
                               (i32.const 15)))
      (if (local.get $entry)
        (then (call $array-slot-set (local.get $blocks) (i32.add (local.get $first) (local.get $i))
          (local.get $scale) (i64.shr_u (local.get $snapshot)
            (i64.extend_i32_u (i32.shl (i32.sub (local.get $entry) (i32.const 1)) (local.get $scale)))))))
      (br_if $write (local.get $i)))
    (local.set $first (i32.add (local.get $first) (local.get $step)))
    (local.set $n (i32.sub (local.get $n) (i32.const 1)))
    (br_if $next (local.get $n)))
  #@(local.get $sum))

;; A common gather consists of fields shifted left and fields shifted
;; right, potentially by different amounts. All other fields survive.
;; This handles permutations, broadcasts, and partial rearrangements.
(define-runtime-function $packed-transfer
    (($blocks (ref $array-blocks)) ($first i32) ($n i32) ($step i32)
     ($span i32) ($kind i32) ($scale i32) ($width i32) ($routes i32) ($weights i32)) (i64)
  (:locals ($start i32) ($count i32) ($arg i32) ($to i32) ($from i32)
           ($distance i32) ($left i32) ($right i32) ($low i64) ($high i64)
           ($mask i64) ($shift i32) ($up v128) ($down v128) ($both v128)
           ($v v128) ($moved v128) ($base i32) ($size i32) ($sum i64))
  #@(block $scalar
    (br_if $scalar (i32.ne (local.get $span) (select (i32.sub (i32.const 0) (local.get $step))
      (local.get $step) (i32.lt_s (local.get $step) (i32.const 0)))))
    (br_if $scalar (i32.and (i32.or (local.get $span) (local.get $first))
      (i32.sub (local.get $span) (i32.const 1))))
    (local.set $count (i32.mul (local.get $n) (local.get $span)))
    (local.set $start (select (i32.sub (i32.add (local.get $first) (local.get $span)) (local.get $count))
      (local.get $first) (i32.lt_s (local.get $step) (i32.const 0))))
    (local.set $arg (local.get $routes))
    (local.set $mask (call $packed-low-word-mask (i32.shl (i32.const 1) (local.get $scale))))
    (loop $field
      (local.set $from (i32.sub (i32.and (local.get $arg) (i32.const 15)) (i32.const 1)))
      (if (i32.ge_s (local.get $from) (i32.const 0))
        (then
          (if (i32.gt_u (local.get $from) (local.get $to))
            (then
              (local.set $distance (i32.sub (local.get $from) (local.get $to)))
              (if (local.get $right) (then (br_if $scalar (i32.ne (local.get $distance) (local.get $right)))))
              (local.set $right (local.get $distance))
              (local.set $low (i64.or (local.get $low) (local.get $mask))))
            (else
              (if (i32.lt_u (local.get $from) (local.get $to))
                (then
                  (local.set $distance (i32.sub (local.get $to) (local.get $from)))
                  (if (local.get $left) (then (br_if $scalar (i32.ne (local.get $distance) (local.get $left)))))
                  (local.set $left (local.get $distance))
                  (local.set $high (i64.or (local.get $high) (local.get $mask)))))))))
      (local.set $mask (i64.shl (local.get $mask) (i64.extend_i32_u (i32.shl (i32.const 1) (local.get $scale)))))
      (local.set $to (i32.add (local.get $to) (i32.const 1)))
      (local.set $arg (i32.shr_u (local.get $arg) (i32.const 4)))
      (br_if $field (local.get $arg)))
    (if (local.get $weights)
      (then
        (local.set $arg (i32.sub (i32.shl (i32.const 1) (local.get $span)) (i32.const 1)))
        (br_if $scalar (i32.and (i32.ne (local.get $weights) (local.get $arg))
          (i32.ne (local.get $weights) (i32.shl (local.get $arg) (i32.const 8)))))
        (local.set $sum (call $packed-integer-sum (local.get $blocks) (local.get $start) (local.get $count)
          (local.get $kind) (local.get $scale) (i32.const 0)))
        (if (i32.ne (local.get $weights) (local.get $arg))
          (then (local.set $sum (i64.sub (i64.const 0) (local.get $sum)))))))
    (if (i32.eqz (local.get $routes)) (then (return (local.get $sum))))
    (local.set $shift (i32.add (local.get $scale) (i32.ctz (local.get $span))))
    (local.set $up (call $packed-splat (local.get $shift) (i64x2.splat (local.get $high))))
    (local.set $down (call $packed-splat (local.get $shift) (i64x2.splat (local.get $low))))
    (local.set $left (i32.shl (local.get $left) (local.get $scale)))
    (local.set $right (i32.shl (local.get $right) (local.get $scale)))
    (local.set $shift (i32.sub (i32.const 7) (local.get $scale)))
    (local.set $both (v128.or (local.get $up) (local.get $down)))
    (loop $block
      (local.set $base (i32.shr_u (local.get $start) (local.get $shift)))
      (local.set $v (array.get $array-blocks (local.get $blocks) (local.get $base)))
      (local.set $moved (v128.or
        (v128.and (i64x2.shl (local.get $v) (local.get $left)) (local.get $up))
        (v128.and (i64x2.shr_u (local.get $v) (local.get $right)) (local.get $down))))
      (local.set $size (i32.sub (i32.shl (i32.add (local.get $base) (i32.const 1)) (local.get $shift))
        (local.get $start)))
      (local.set $size ,(wat-unsigned-min '(local.get $size) '(local.get $count)))
      (array.set $array-blocks (local.get $blocks) (local.get $base)
        (v128.bitselect (local.get $moved) (local.get $v)
          (if (result v128) (i32.eq (local.get $size) (i32.shl (i32.const 1) (local.get $shift)))
            (then (local.get $both))
            (else (v128.and (local.get $both)
              (call $packed-fringe-mask (local.get $start) (local.get $size) (local.get $shift)))))))
      (local.set $start (i32.add (local.get $start) (local.get $size)))
      (local.set $count (i32.sub (local.get $count) (local.get $size)))
      (br_if $block (local.get $count)))
    (return (local.get $sum)))
  #@(return_call $packed-transfer-scalar (local.get $blocks) (local.get $first) (local.get $n)
    (local.get $step) (local.get $span) (local.get $scale) (local.get $width)
    (local.get $routes) (local.get $weights)))

;; Through 32-bit slots the absolute sum of up to eight lanes, a
;; translation and 2047 iterations fits in i64. A symmetric i31 bound
;; also covers X - ACC, where a negative seed may be negated.
(define-runtime-function $native-projection-safe-p
    (($n i32) ($width i32) ($seed i32) ($lanes i32) ($delta i32)) (i32)
  (:locals ($span i64))
  #@(local.set $span (i64.shl (i64.extend_i32_u (local.get $lanes))
    (i64.extend_i32_u (select (local.get $width) (i32.sub (i32.const 0) (local.get $width))
      (i32.gt_s (local.get $width) (i32.const 0))))))
  #@(local.set $span (i64.add (local.get $span) (i64.extend_i32_u
    (select (local.get $delta) (i32.sub (i32.const 0) (local.get $delta))
      (i32.gt_s (local.get $delta) (i32.const 0))))))
  #@(i64.le_s (i64.mul (local.get $span) (i64.extend_i32_u (local.get $n)))
    (i64.extend_i32_s (i32.sub (i32.const 1073741823)
      (select (local.get $seed) (i32.sub (i32.const 0) (local.get $seed))
        (i32.ge_s (local.get $seed) (i32.const 0)))))))

;; Compare a signed i31 against a fixed operand. Mask first for parity.
;; Then use an unsigned offset into one interval, including the empty
;; and universal intervals. EQ and EQL reach this code only after their
;; two operands have been reduced to actual immediates or a type test.
(define-runtime-function $native-i31-filter (($op i32) ($needle i32)) (i32 i32 i32)
  #@(if (i32.eq (local.get $op) (i32.const 9))
    (then (return (i32.const 1) (i32.const 1) (i32.const 1))))
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const 1)) (i32.const 2))
    (then (return (i32.const -1) (local.get $needle) (i32.const 1))))
  #@(if (i32.eq (local.get $op) (i32.const 4))
    (then (return (i32.const -1) (i32.const -1073741824)
      (i32.add (local.get $needle) (i32.const 1073741824)))))
  #@(if (i32.eq (local.get $op) (i32.const 5))
    (then (return (i32.const -1) (i32.add (local.get $needle) (i32.const 1))
      (i32.sub (i32.const 1073741823) (local.get $needle)))))
  ;; Only INTEGERP succeeds on a physical immediate. A zero operator
  ;; produces a false exit condition, leaving the update unconditional.
  #@(i32.const 0) #@(i32.const 0)
  #@(i32.eq (local.get $op) (i32.const 10)))

(defun wat-native-i31-test (lane)
  `(i32.lt_u (i32.sub (i32.and ,lane (local.get $test-mask))
               (local.get $test-low)) (local.get $test-size)))

;; The grant checked this position and resolved the logical width once.
;; Shifts select the containing word and then its lane. The sign bit is
;; zero on unsigned storage. Ignore all physical padding before extension.
(defun wat-native-i31-lane (blocks position)
  `(i32.sub (i32.xor (local.get $sign)
     (i32.and (local.get $mask) (i32.wrap_i64 (i64.shr_u
       (call $array-word-get ,blocks
         (i32.shr_u ,position (i32.sub (i32.const 6) (local.get $scale))))
       (i64.extend_i32_u (i32.shl ,position (local.get $scale))))))) (local.get $sign)))

;; A single observed lane, optionally translated by a small integer.
;; The ordinary scalar loop takes over at the first unconsumed element.
;; WEIGHTS selects addition, subtraction, or term minus prior result.
;; START is the lower physical endpoint, independent of direction.
;; A filter tests the original immediate. Count only committed hits,
;; including when the next selected arithmetic operation would overflow.
(define-runtime-function $native-reduction-prefix
    (($data :object) ($start i32) ($n i32) ($step i32) ($kind i32)
     ($seed i32) ($weights i32) ($delta i32) ($codes i32)
     ($filter i32) ($invert i32) ($needle i32)) (i32 i32 i32)
  (:locals ($scale i32) ($width i32) ($reverse i32) ($alternate i32) ($minus i32)
           ($sum i64) ($value i64) ($next i32) ($done i32) ($item :nullable-object)
           ($hits i32) ($lane i32) ($small i32) ($mask i32) ($sign i32)
           ($test-mask i32) ($test-low i32) ($test-size i32)
           ($blocks (ref null $array-blocks)) ($block v128) ($high i64))
  #@(local.set $reverse (i32.lt_s (local.get $step) (i32.const 0)))
  #@(local.set $minus (i32.eq (local.get $weights) (i32.const 256)))
  #@(local.set $alternate (i32.eq (local.get $weights) (i32.const 65536)))
  #@(if (i32.eqz (i32.or (i32.eq (local.get $weights) (i32.const 1))
                         (i32.or (local.get $minus) (local.get $alternate))))
    (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
  #@(if (local.get $kind)
    (then
      (local.set $blocks (ref.cast (ref $array-blocks) (local.get $data)))
      (local.set $scale (call $array-kind-scale (local.get $kind)))
      (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))))
  ;; Reuse REDUCE's exact i64 strip for contiguous lanes. With service
  ;; active, require that every read and intermediate result remains
  ;; immediate. Otherwise no intermediate promotion is observable.
  #@(block $scalar
    (br_if $scalar (local.get $filter))
    (br_if $scalar (i32.ne (local.get $step)
      (select (i32.const -1) (i32.const 1) (local.get $reverse))))
    (br_if $scalar (i32.gt_u (local.get $scale) (i32.const 5)))
    (if (i32.eqz (call $packed-bulk-inert-p))
      (then
        (br_if $scalar (i32.eqz (local.get $kind)))
        (br_if $scalar (i32.eqz (call $native-projection-safe-p
          (local.get $n) (select (i32.const 21) (local.get $width) (local.get $codes))
          (local.get $seed) (i32.const 1) (local.get $delta))))))
    ;; Only checked Unicode scalars can use the unsigned 32-bit sum.
    ;; Ordinary reference vectors still need a per-element shape check.
    (if (local.get $codes)
      (then
        (br_if $scalar (i32.eqz (local.get $kind)))
        (br_if $scalar (i32.eqz (call $packed-payload-valid-p (ref.as_non_null (local.get $blocks))
          (local.get $start) (local.get $n) (i32.const 1) (i32.const 2))))))
    (if (local.get $kind)
      (then
        (local.set $sum (call $packed-integer-sum (ref.as_non_null (local.get $blocks))
          (local.get $start) (local.get $n) (local.get $kind) (local.get $scale) (local.get $alternate)))
        ;; For X - ACC the last observed element has a positive sign.
        (if (i32.and (local.get $alternate) (i32.eqz (i32.or (local.get $reverse)
              (i32.and (local.get $n) (i32.const 1)))))
          (then (local.set $sum (i64.sub (i64.const 0) (local.get $sum))))))
      (else
        (call $vector-integer-prefix (ref.cast (ref $vector) (local.get $data))
          (local.get $start) (local.get $n) (local.get $reverse) (local.get $alternate))
        (local.set $n) (local.set $sum)))
    (local.set $sum (i64.add (local.get $sum) (i64.mul (i64.extend_i32_s (local.get $delta))
      (i64.extend_i32_u (select (i32.and (local.get $n) (i32.const 1)) (local.get $n)
        (local.get $alternate))))))
    (if (local.get $minus) (then (local.set $sum (i64.sub (i64.const 0) (local.get $sum)))))
    (local.set $sum (i64.add (local.get $sum) (i64.extend_i32_s
      (select (i32.sub (i32.const 0) (local.get $seed)) (local.get $seed)
        (i32.and (local.get $alternate) (local.get $n))))))
    (if (i64.gt_u (i64.add (local.get $sum) (i64.const 1073741824)) (i64.const 2147483647))
      (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
    (return (i32.wrap_i64 (local.get $sum)) (local.get $n) (i32.const 0)))
  ;; With active service, preserve the proven scalar charge only while
  ;; every operand and result is immediate. The same guard handles wide
  ;; packed slots and non-unit physical strides.
  #@(call $native-i31-filter (local.get $filter) (local.get $needle))
  #@(local.set $test-size) #@(local.set $test-low) #@(local.set $test-mask)
  #@(if (local.get $kind)
    (then
      (call $native-packed-kind-layout (local.get $kind) (local.get $n))
      (local.set $sign) (local.set $mask) (drop) (local.set $small)))
  #@(if (local.get $reverse)
    (then (local.set $start (i32.sub (local.get $start)
      (i32.mul (i32.sub (local.get $n) (i32.const 1)) (local.get $step))))))
  #@(block $finish (loop $next
    (block $loaded
      (if (i32.eqz (local.get $kind))
        (then
          (local.set $item (array.get $vector (ref.cast (ref $vector) (local.get $data)) (local.get $start)))
          (if (local.get $codes)
            (then
              (br_if $finish (i32.eqz (ref.test (ref $obj) (local.get $item))))
              (br_if $finish (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $item))) (i32.const 16)))
              (local.set $lane (struct.get $obj $n (ref.cast (ref $obj) (local.get $item)))))
            (else
              (br_if $finish (i32.eqz (ref.test (ref i31) (local.get $item))))
              (local.set $lane (i31.get_s (ref.cast (ref i31) (local.get $item))))))
          (br $loaded)))
      (if (local.get $small)
        (then
          (local.set $lane ,(wat-native-i31-lane '(ref.as_non_null (local.get $blocks)) '(local.get $start)))
          (br $loaded)))
      (if (i32.eq (local.get $scale) (i32.const 7))
        (then
          (local.set $block (array.get $array-blocks (local.get $blocks) (local.get $start)))
          (local.set $value (i64x2.extract_lane 0 (local.get $block)))
          (local.set $high (call $array-extend-lane (i64x2.extract_lane 1 (local.get $block))
            (select (i32.add (local.get $width) (i32.const 64))
                    (i32.sub (local.get $width) (i32.const 64))
                    (i32.lt_s (local.get $width) (i32.const 0)))))
          (br_if $finish (i64.ne (local.get $high) (i64.shr_s (local.get $value) (i64.const 63)))))
        (else
          (local.set $value (call $array-extend-lane (call $array-slot-get
            (ref.as_non_null (local.get $blocks)) (local.get $start) (local.get $scale)) (local.get $width)))))
      (br_if $finish (i32.and (i32.ge_s (local.get $width) (i32.const 0))
                              (i64.lt_s (local.get $value) (i64.const 0))))
      (br_if $finish (i64.gt_u (i64.add (local.get $value) (i64.const 1073741824)) (i64.const 2147483647)))
      (local.set $lane (i32.wrap_i64 (local.get $value))))
    (if (local.get $codes)
      (then (br_if $finish ,(wat-invalid-character-code '(local.get $lane)))))
    (block $skip
      (br_if $skip (i32.xor (local.get $invert) ,(wat-native-i31-test '(local.get $lane))))
      ;; The bounded translation and every sum or difference of two i31s
      ;; fit signed i32. Stop *before* a selected intermediate goes wide.
      (local.set $lane (i32.add (local.get $lane) (local.get $delta)))
      (br_if $finish (i32.lt_s (i32.add (local.get $lane) (i32.const 1073741824)) (i32.const 0)))
      (local.set $next (i32.add
        (select (i32.sub (i32.const 0) (local.get $lane)) (local.get $lane) (local.get $minus))
        (select (i32.sub (i32.const 0) (local.get $seed)) (local.get $seed) (local.get $alternate))))
      (br_if $finish (i32.lt_s (i32.add (local.get $next) (i32.const 1073741824)) (i32.const 0)))
      (local.set $seed (local.get $next))
      (local.set $hits (i32.add (local.get $hits) (i32.const 1))))
    (local.set $done (i32.add (local.get $done) (i32.const 1)))
    (local.set $start (i32.add (local.get $start) (local.get $step)))
    (br_if $next (i32.ne (local.get $done) (local.get $n)))))
  #@(local.get $seed) #@(local.get $done) #@(local.get $hits))

;; A standard CALL can owe APPLY as well. Check the actual private
;; binding and builtin header before charging its fixed success path.
(define-runtime-function $native-transfer-reader-p (($id i32)) (i32)
  (:locals ($function :nullable-object))
  ;; Callers establish a dense bootstrap ID before the first array read.
  #@(local.set $function (array.get $objects (global.get $canonical-builtin-functions)
    (i32.shl (local.get $id) (i32.const 1))))
  #@(i32.and (ref.eq (local.get $function)
    (array.get $objects (struct.get $symbol-index $dense (global.get $standard-function-bindings))
      (local.get $id)))
    (i32.eq (call $native-function-header-code (local.get $function))
      (i32.add (local.get $id) (i32.const 1)))))

;; A negative result leaves the checked sequence operation in charge.
;; Read the live fill pointer only after validating the rank and extent.
(define-runtime-function $native-loop-length (($x :nullable-object) ($text i32)) (i32)
  (:locals ($array (ref $array)) ($size i32) ($kind i32) ($fill i32))
  #@(block $miss
    (if (ref.test (ref $packed-vector) (local.get $x))
      (then (local.set $size (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $x))))
            (local.set $kind (call $packed-kind (local.get $x))))
      (else
        (if (ref.test (ref $vector) (local.get $x))
          (then (br_if $miss (local.get $text))
            (return_call $vector-shape-length (ref.cast (ref $vector) (local.get $x)))))
        (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $x))))
        (local.set $array (ref.cast (ref $array) (local.get $x)))
        (local.set $size (call $array-rank1-header-dimension (local.get $array)))
        (br_if $miss (i32.lt_s (local.get $size) (i32.const 0)))
        (local.set $kind (call $array-flags-kind (struct.get $obj $n (local.get $array))))
        (br_if $miss (i32.gt_u (local.get $kind) (i32.const 38)))
        (local.set $fill (struct.get $array $fill (local.get $array)))
        (if (i32.ge_s (local.get $fill) (i32.const 0)) (then (local.set $size (local.get $fill))))))
    (if (local.get $text)
      (then (br_if $miss (i32.and (i32.ne (local.get $kind) (i32.const 1))
                                  (i32.ne (local.get $kind) (i32.const 3))))))
    (return (local.get $size)))
  #@(i32.const -1))

;; Only the caller commits polls and value cleanup. Nonpositive selectors
;; cover inline reads and encoded list paths. Positive selectors must be
;; exact live standard readers, even when called by independently supplied Wasm.
(define-runtime-function $native-loop-read (($value externref) ($code i32)) (externref i32)
  (:export-raw "native-loop-read")
  (:locals ($x :nullable-object) ($id i32) ($header (ref $obj)) ($size i32) ($cell (ref $cons)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get $value)))))
    (local.set $x ,(native-object '(local.get $value)))
    ;; Selectors below -3 carry a low-bit-first path with one high
    ;; terminator. Accept at most ten steps, even on a circular list.
    (if (i32.lt_s (local.get $code) (i32.const -3))
      (then
        (local.set $code (i32.sub (i32.const -2) (local.get $code)))
        (br_if $miss (i32.gt_u (local.get $code) (i32.const 2047)))
        (block $done (loop $step
          (br_if $done (ref.is_null (local.get $x)))
          (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $x))))
          (local.set $cell (ref.cast (ref $cons) (local.get $x)))
          (local.set $x (if (result (ref null eq)) (i32.and (local.get $code) (i32.const 1))
            (then (struct.get $cons $cdr (local.get $cell)))
            (else (struct.get $cons $car (local.get $cell)))))
          (local.set $code (i32.shr_u (local.get $code) (i32.const 1)))
          (br_if $step (i32.gt_u (local.get $code) (i32.const 1)))))
        (br_if $miss (i32.eqz (call $lisp-value-p (local.get $x))))
        (return (extern.convert_any (local.get $x)) (i32.const 1))))
    (block $number
      (block $length
        (block $character
          (br_if $length (i32.eqz (local.get $code)))
          (br_if $character (i32.eq (local.get $code) (i32.const -2)))
          ;; Only general and list LENGTH accept NIL without a traversal.
          (if (i32.le_s (local.get $code) (i32.const 0))
            (then
              (if (i32.ne (local.get $code) (i32.const -1))
                (then (br_if $miss (i32.ne (local.get $code) (i32.const -3)))
                      (br_if $miss (i32.eqz (ref.is_null (local.get $x))))))
              (br_if $number (ref.is_null (local.get $x))) (br $length)))
          (br_if $miss (global.get $debug-evaluating))
          (local.set $id (i32.sub (local.get $code) (i32.const 1)))
          (block $allowed
            ,(wat-symbol-branch '(local.get $id) (miricl-compiler::native-loop-readers)
               (wat-fragment #@(br $allowed)))
            (br $miss))
          (br_if $miss (i32.eqz (call $native-transfer-reader-p (local.get $id))))
          (br_if $length (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'length))))
          ,(wat-symbol-branch '(local.get $id) '(char-code char-int) (wat-fragment #@(br $character)))
          ,(wat-symbol-branch '(local.get $id) '(array-rank array-total-size)
             (runtime-wat-sequence
               #@(local.set $size (call $array-shape-query (local.get $id) (local.get $x)
                 (ref.null eq) (i32.const 0)))
               #@(br $number)))
          (block $text
            ;; STRING on a string returns it unchanged without clearing
            ;; values. Admit it only when the group clear is a no-op.
            (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'string)))
              (then (if (i32.or (ref.test (ref $packed-vector) (local.get $x))
                               (ref.test (ref $array) (local.get $x)))
                      (then (br_if $miss (i32.eqz ,(values-cleared-p-wat))) (br $text)))))
            (if (i32.eqz (ref.is_null (local.get $x)))
              (then
                (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $x))))
                (local.set $header (ref.cast (ref $obj) (local.get $x)))
                (br_if $miss (i32.ne ,(wat-header-kind '(local.get $header)) (i32.const 6)))
                (br_if $miss (i32.eq (struct.get $obj $n (local.get $header)) (i32.const -1)))))
            ,(wat-symbol-branch '(local.get $id) '(symbol-package keywordp)
               (runtime-wat-sequence
                 #@(local.set $x (call $symbol-home (local.get $x)))
                 #@(if (i32.eqz (ref.is_null (local.get $x)))
                   (then (br_if $miss (ref.is_null (call $package-node-header (local.get $x)
                     (i32.const 12) (i32.const 1))))))
                 #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'keywordp)))
                   (then (local.set $x (call $bool (ref.eq (local.get $x) (global.get $keyword-package))))))
                 #@(return (extern.convert_any (local.get $x)) (i32.const 1))))
            (local.set $x (call $symbol-name (local.get $x))))
          (br_if $miss (i32.lt_s (call $native-loop-length (local.get $x) (i32.const 1)) (i32.const 0)))
          (return (extern.convert_any (local.get $x)) (i32.const 1)))
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $x))))
        (local.set $header (ref.cast (ref $obj) (local.get $x)))
        (br_if $miss (i32.ne ,(wat-header-kind '(local.get $header)) (i32.const 16)))
        (local.set $size (struct.get $obj $n (local.get $header)))
        (br_if $miss ,(wat-invalid-character-code '(local.get $size)))
        (br $number))
      (local.set $size (call $native-loop-length (local.get $x) (i32.const 0))))
    (br_if $miss (i32.lt_s (local.get $size) (i32.const 0)))
    (return (extern.convert_any (ref.i31 (local.get $size))) (i32.const 1)))
  #@(ref.null extern) #@(i32.const 0))

;; Read-only admission. A zero count leaves every ordinary observation to
;; the original loop. The low byte of MODE counts actual observations per
;; iteration, including the latch. Bits 8..11 select descending order,
;; an inclusive bound, subtracting STRIDE and keeping the final iteration
;; ordinary. Bits 12 and 13 are mutually exclusive. SLOTS holds one-based
;; indices for AREF setters or scalar TYPEP literals. HIGHEST is -1 only for
;; bodies without a location builder. Zero still denotes an explicit clear.
(define-runtime-function $native-packed-loop-limit
    (($ib i64) ($it i32) ($io externref) ($bound externref) ($stride externref)
     ($owner externref) ($highest i32) ($slots i32) ($mode i32)) (i32 i32 i32)
  (:export-raw "native-packed-loop-limit")
  (:locals ($index i32) ($step i32) ($distance i32) ($magnitude i32)
           ($n i32) ($allowance i32) ($after i64))
  #@(block $miss
    (br_if $miss (i32.ge_u (local.get $mode) (i32.const 12288)))
    ;; The scheduler bounds even a maximum signed count to its work limit.
    (local.set $allowance (call $native-loop-limit (i32.const 2147483647)
      (i32.and (local.get $mode) (i32.const 255))))
    (br_if $miss (i32.eqz (local.get $allowance)))
    ,(wat-progression-integer '$ib '$it '$io '$index)
    (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $bound)))))
    (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $stride)))))
    ;; The difference of any two i31 values is in [-2147483647,2147483647].
    ;; Negation and the adjustment for an exclusive bound each fit i32.
    (local.set $distance (i32.sub (i31.get_s (ref.cast (ref i31)
      (any.convert_extern (local.get $bound)))) (local.get $index)))
    (local.set $step (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $stride)))))
    (if (i32.and (local.get $mode) (i32.const 1024))
      (then (local.set $step (i32.sub (i32.const 0) (local.get $step)))))
    (local.set $magnitude (local.get $step))
    (if (i32.and (local.get $mode) (i32.const 256))
      (then
        (local.set $distance (i32.sub (i32.const 0) (local.get $distance)))
        (local.set $magnitude (i32.sub (i32.const 0) (local.get $step)))))
    (br_if $miss (i32.le_s (local.get $magnitude) (i32.const 0)))
    (local.set $distance (i32.sub (local.get $distance)
      (i32.eqz (i32.and (local.get $mode) (i32.const 512)))))
    (br_if $miss (i32.lt_s (local.get $distance) (i32.const 0)))
    ;; The full inclusive i31 interval contains 2^31 values. Clamp the
    ;; unsigned request before using it as a bounded signed product.
    (local.set $n (i32.add (i32.div_u (local.get $distance) (local.get $magnitude))
      (i32.eqz (i32.and (local.get $mode) (i32.const 2048)))))
    (br_if $miss (i32.eqz (local.get $n)))
    (local.set $n (select (local.get $n) (local.get $allowance)
      (i32.lt_u (local.get $n) (local.get $allowance))))
    ;; The first and post-latch values bound every intermediate value.
    (local.set $after (i64.add (i64.extend_i32_s (local.get $index))
      (i64.mul (i64.extend_i32_u (local.get $n)) (i64.extend_i32_s (local.get $step)))))
    (br_if $miss (i64.gt_u (i64.add (local.get $after) (i64.const 1073741824))
                             (i64.const 2147483647)))
    (br_if $miss (i32.eqz (ref.test (ref null $native-function) (any.convert_extern (local.get $owner)))))
    ;; An unmarked scalar closure has a physical location field but no map.
    (if (i32.ne (local.get $highest) (i32.const -1))
      (then
        (br_if $miss (i32.gt_u (local.get $highest) (i32.const 4096)))
        (br_if $miss (i32.eqz (call $native-sites-valid (local.get $owner) (local.get $highest))))))
    (br_if $miss (i32.ne (i32.eqz (local.get $slots)) (i32.lt_u (local.get $mode) (i32.const 4096))))
    (if (local.get $slots)
      (then (br_if $miss (i32.eqz (call $native-loop-literals-p
        (local.get $owner) (local.get $slots)
        (select (i32.const ,(runtime-symbol-id 'aref)) (i32.const 0) (i32.and (local.get $mode) (i32.const 4096))))))))
    ;; Test the finite admitted operation family against live bindings.
    ;; No name lookup, allocation, application or poll occurs during a probe.
    ,@(loop for name in '(aref + - * / abs) collect
        `(br_if $miss (i32.eqz (call $native-transfer-reader-p (i32.const ,(runtime-symbol-id name))))))
    (return (local.get $index) (local.get $step) (local.get $n)))
  #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

;; Extend a granted inner row across a checked outer progression. The grant
;; remains unreserved until all array and scalar witnesses have passed.
;; RETRY asks for the original row after rejecting a wider rectangle.
(define-runtime-function $native-packed-loop-rows
    (($i i32) ($s i32) ($n i32) ($bound externref) ($mode i32)
     ($owner externref) ($highest i32) ($jb i64) ($jt i32) ($jo externref)
     ($end externref) ($step externref) ($outer i32) ($retry i32))
    (i32 i32 i32 i32 i32)
  (:export-raw "native-packed-loop-rows")
  (:locals ($price i32) ($last i32) ($j i32) ($h i32) ($count i32) ($fee i32)
           ($room i32) ($rest i32) ($size i32) ($extra i32) ($move i32) ($after i64))
  #@(local.set $price (i32.mul (local.get $n) (i32.and (local.get $mode) (i32.const 255))))
  #@(local.set $last (i32.add (local.get $i)
    (i32.mul (i32.sub (local.get $n) (i32.const 1)) (local.get $s))))
  #@(block $one
    (br_if $one (local.get $retry))
    (br_if $one (i32.ge_u (local.get $outer) (i32.const 2048)))
    (br_if $one (i32.ge_u (local.get $mode) (i32.const 512)))
    (br_if $one (i32.ge_u (i32.sub (local.get $price) (i32.const 1))
      (i32.const ,+thread-work-max-units+)))
    (br_if $one (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $bound)))))
    ;; The distance to the last admitted index must be smaller than one
    ;; stride. Otherwise service clamped the inner grant mid-row.
    (local.set $rest (i32.sub (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $bound))))
      (local.get $last)))
    (local.set $size (local.get $s))
    (if (i32.lt_s (local.get $s) (i32.const 0))
      (then (local.set $rest (i32.sub (i32.const 0) (local.get $rest)))
            (local.set $size (i32.sub (i32.const 0) (local.get $size)))))
    (local.set $rest (i32.sub (local.get $rest) (i32.shr_u (local.get $mode) (i32.const 8))))
    (br_if $one (i32.ge_u (local.get $rest) (local.get $size)))
    (local.set $fee (i32.and (local.get $outer) (i32.const 255)))
    (local.set $room (call $native-loop-limit (i32.const ,+thread-work-max-units+) (i32.const 1)))
    (br_if $one (i32.lt_u (local.get $room) (i32.add (local.get $fee)
      (i32.mul (local.get $price) (i32.const 2)))))
    ;; Reuse the exact checked sign, bound, site and post-latch proofs.
    ;; From this point both strides are nonzero and both counters i31.
    (call $native-packed-loop-limit (local.get $jb) (local.get $jt) (local.get $jo)
      (local.get $end) (local.get $step) (local.get $owner) (local.get $highest)
      (i32.const 0) (local.get $outer))
    (local.set $count) (local.set $h) (local.set $j)
    (br_if $one (i32.lt_u (local.get $count) (i32.const 2)))
    (br_if $one (i32.ne (local.get $i) (local.get $j)))
    (local.set $count (i32.sub (local.get $count) (i32.const 1)))
    (local.set $fee (i32.add (local.get $fee) (local.get $price)))
    (local.set $room (i32.div_u (i32.sub (local.get $room) (local.get $price)) (local.get $fee)))
    (local.set $extra ,(wat-unsigned-min '(local.get $room) '(local.get $count)))
    ;; Moving against the inner direction grows the remainder instead
    ;; of shrinking it. Do not let the next omitted position become live.
    (if (i32.lt_s (i32.xor (local.get $h) (local.get $s)) (i32.const 0))
      (then (local.set $rest (i32.sub (i32.sub (local.get $size) (i32.const 1))
        (local.get $rest)))))
    (local.set $count (i32.div_u (local.get $rest)
      (select (local.get $h) (i32.sub (i32.const 0) (local.get $h)) (i32.gt_s (local.get $h) (i32.const 0)))))
    (local.set $extra ,(wat-unsigned-min '(local.get $extra) '(local.get $count)))
    (br_if $one (i32.eqz (local.get $extra)))
    (local.set $move (i32.mul (local.get $extra) (local.get $h)))
    (local.set $after (i64.add (i64.extend_i32_s (i32.add (local.get $last) (local.get $s)))
      (i64.extend_i32_s (local.get $move))))
    (br_if $one (i64.gt_u (i64.add (local.get $after) (i64.const 1073741824)) (i64.const 2147483647)))
    (return
      (i32.add (local.get $price) (i32.mul (local.get $extra) (local.get $fee)))
      (select (local.get $last) (i32.add (local.get $last) (local.get $move))
        (i32.lt_s (i32.xor (local.get $h) (local.get $s)) (i32.const 0)))
      (i32.sub (i32.add (local.get $i) (local.get $h)) (local.get $last))
      (i32.add (local.get $j) (local.get $move)) (local.get $extra)))
  #@(local.get $price) #@(local.get $last) #@(i32.const 0) #@(local.get $i) #@(i32.const 0))

;; Integer lanes of at most 31 signed or 30 unsigned bits fit i31.
;; A zero extent declines. Both callers have checked the actual capacity.
(define-runtime-function $native-packed-kind-layout (($kind i32) ($size i32)) (i32 i32 i32 i32)
  (:locals ($width i32) ($bias i32))
  #@(block $miss
    (br_if $miss (i32.le_s (local.get $size) (i32.const 0)))
    (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))
    (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
    (br_if $miss (i32.gt_u (i32.add (local.get $width) (i32.const 31)) (i32.const 61)))
    (if (i32.lt_s (local.get $width) (i32.const 0))
      (then (local.set $width (i32.sub (i32.const 0) (local.get $width)))
        (local.set $bias (i32.shl (i32.const 1) (i32.sub (local.get $width) (i32.const 1))))))
    (return (local.get $size) (call $array-kind-scale (local.get $kind))
      (i32.sub (i32.shl (i32.const 1) (local.get $width)) (i32.const 1)) (local.get $bias)))
  #@(i32.const 0) #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

;; Validate a line of packed data. MODE contains precision, rank and
;; zero-based moving axis. Rank zero means a linear row-major index for
;; any rank. Return the actual blocks, physical origin and multiplier,
;; extent of the moving axis and integer layout. The caller tests BOTH
;; logical endpoints before linearizing. Nothing survives service.
(define-runtime-function $native-packed-loop-data
    (($input externref) ($mode i32) ($a externref) ($b externref))
    (externref i32 i32 i32 i32 i32 i32)
  (:export-raw "native-packed-loop-data")
  (:locals ($array :nullable-object) ($header (ref $array)) ($shape :digits)
           ($data (ref null $array-blocks)) ($kind i32) ($precision i32) ($rank i32)
           ($axis i32) ($total i32) ($extent i32) ($origin i32) ($offset i32) ($stride i32))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $input)))))
    (local.set $array (ref.cast (ref eq) (any.convert_extern (local.get $input))))
    (local.set $precision (i32.and (local.get $mode) (i32.const 7)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $precision) (i32.const 2)) (i32.const 2)))
    (local.set $rank (i32.and (i32.shr_u (local.get $mode) (i32.const 3)) (i32.const 3)))
    (local.set $axis (i32.shr_u (local.get $mode) (i32.const 5)))
    (local.set $stride (i32.const 1))
    (if (i32.ge_u (local.get $rank) (i32.const 2))
      (then
        (br_if $miss (i32.ge_u (local.get $axis) (local.get $rank)))
        (call $array-position-probe (local.get $array)
          (select (result (ref null any)) (ref.i31 (i32.const 0)) (any.convert_extern (local.get $a))
            (i32.eqz (local.get $axis)))
          (select (result (ref null any)) (ref.i31 (i32.const 0))
            (any.convert_extern (select (result externref) (local.get $a) (local.get $b)
              (i32.eqz (local.get $axis)))) (i32.eq (local.get $axis) (i32.const 1)))
          (select (result (ref null any)) (ref.i31 (i32.const 0)) (any.convert_extern (local.get $b))
            (i32.eq (local.get $axis) (i32.const 2))) (local.get $rank))
        (local.set $total) (local.set $origin)
        (br_if $miss (i32.lt_s (local.get $origin) (i32.const 0)))
        (local.set $header (ref.cast (ref $array) (local.get $array)))
        ;; Deeper views can reach the slower ranked APPLY/subscript path
        ;; with additional checkpoints. Keep them on that path.
        (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (struct.get $obj $a (local.get $header)))))
        (local.set $shape (struct.get $array $shape (local.get $header)))
        (local.set $extent (array.get $digits (local.get $shape) (local.get $axis)))
        (block $done (loop $next
          (local.set $axis (i32.add (local.get $axis) (i32.const 1)))
          (br_if $done (i32.eq (local.get $axis) (local.get $rank)))
          (local.set $stride (i32.mul (local.get $stride)
            (array.get $digits (local.get $shape) (local.get $axis))))
          (br $next))))
      (else
        (br_if $miss (local.get $axis))
        (if (ref.test (ref $packed-vector) (local.get $array))
          (then
            ;; The entire flat vector is its own region. A positive
            ;; capacity checks the live hash, kind and exact block count
            ;; and excludes the empty element type.
            (local.set $total (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $array))))
            (local.set $kind (call $packed-kind (local.get $array)))
            (local.set $data (call $packed-blocks (local.get $array))))
          (else
            (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $array))))
            (local.set $header (ref.cast (ref $array) (local.get $array)))
            (local.set $total (if (result i32) (local.get $rank)
              (then (call $array-rank1-header-dimension (local.get $header)))
              (else (call $array-header-extent (local.get $header)))))))
        (br_if $miss (i32.le_s (local.get $total) (i32.const 0)))
        (local.set $extent (local.get $total))))
    (if (ref.is_null (local.get $data))
      (then
        (call $packed-region (local.get $array) (i32.const 0) (local.get $total) (i32.const 0))
        (local.set $kind) (local.set $offset) (local.set $data)
        (br_if $miss (ref.is_null (local.get $data)))
        (local.set $origin (i32.add (local.get $origin) (local.get $offset)))))
    (if (i32.eq (local.get $precision) (i32.const 2))
      (then (return (extern.convert_any (local.get $data)) (local.get $origin) (local.get $stride)
                    (call $native-packed-kind-layout (local.get $kind) (local.get $extent)))))
    (br_if $miss (i32.ne (local.get $kind) (select (i32.const 7) (i32.const 5)
      (i32.eq (local.get $precision) (i32.const 3)))))
    (return (extern.convert_any (local.get $data)) (local.get $origin) (local.get $stride)
      (local.get $extent) (i32.const 0) (i32.const 0) (i32.const 0)))
  #@(ref.null extern) #@(i32.const 0) #@(i32.const 0) #@(i32.const 0)
  #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

;; The emitter selects this debit when a completed iteration cleared
;; secondary values (for example through AREF or a named arithmetic call).
;; Other spans debit via $native-work-complete alone. A zero prefix does
;; neither. The unreserved grant left one unit for service.
(define-runtime-function $native-packed-loop-complete (($units i32)) ()
  (:export-raw "native-packed-loop-complete")
  #@(call $native-work-complete (local.get $units))
  #@(call $clear-values))


;; Check one reference stream before the worker publishes any stores.
;; Negative counts designate writes. Zero admits an invariant store value.
;; During a grant only validated references can replace an earlier read.
(define-runtime-function $native-reference-span
    (($input externref) ($index i32) ($step i32) ($count i32)) (i32)
  (:export-raw "native-reference-span")
  (:locals ($data (ref $vector)) ($length i32) ($header (ref $obj)) ($n i32))
  #@(block $invalid
    (if (i32.eqz (local.get $count))
      (then (return_call $lisp-value-p (any.convert_extern (local.get $input)))))
    (br_if $invalid (i32.eqz (ref.test (ref $vector) (any.convert_extern (local.get $input)))))
    (local.set $data (ref.cast (ref $vector) (any.convert_extern (local.get $input))))
    (local.set $length (call $vector-shape-length (local.get $data)))
    (br_if $invalid (i32.lt_s (local.get $length) (i32.const 0)))
    (br_if $invalid (i32.ge_u (local.get $index) (local.get $length)))
    (local.set $n (select (local.get $count) (i32.sub (i32.const 0) (local.get $count))
      (i32.gt_s (local.get $count) (i32.const 0))))
    (br_if $invalid (i32.gt_u (local.get $n) (i32.const ,+thread-work-max-units+)))
    (br_if $invalid (i64.ge_u
      (i64.add (i64.extend_i32_u (local.get $index))
        (i64.mul (i64.extend_i32_s (local.get $step))
          (i64.extend_i32_u (i32.sub (local.get $n) (i32.const 1)))))
      (i64.extend_i32_u (local.get $length))))
    (if (i32.gt_s (local.get $count) (i32.const 0))
      (then (loop $next
        (drop ,(wat-scan-value '(array.get $vector (local.get $data) (local.get $index))))
        (local.set $index (i32.add (local.get $index) (local.get $step)))
        (br_if $next (local.tee $n (i32.sub (local.get $n) (i32.const 1)))))))
    (return (i32.const 1)))
  #@(i32.const 0))

;; Return visits before the first exit. A -2 leaves the whole attempt
;; ordinary. Reuse packed EQL's checked needle and SIMD comparisons for
;; unit strides. Ordered predicates and strided scans need immediate lanes.
(define-runtime-function $native-packed-predicate
    (($data (ref $array-blocks)) ($start i32) ($n i32) ($step i32)
     ($other i32) ($item :nullable-object) ($op i32) ($flags i32) ($kind i32)) (i32)
  (:locals ($scale i32) ($width i32) ($paired i32) ($reverse i32) ($small i32)
           ($count i32) ($subtotal i32) ($lo i32) ($hi i32)
           ($mask i32) ($sign i32) ($test-mask i32) ($test-low i32) ($test-size i32)
           ($hit i32) ($left i32) ($right i32) ($test i32) ($i i32))
  #@(block $miss
    (local.set $count (i32.and (local.get $flags) (i32.const ,+packed-scan-count+)))
    (local.set $paired (i32.ge_s (local.get $other) (i32.const 0)))
    (local.set $reverse (i32.lt_s (local.get $step) (i32.const 0)))
    (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
    (call $native-packed-kind-layout (local.get $kind) (local.get $n))
    (local.set $sign) (local.set $mask) (local.set $scale) (local.set $small)
    (if (i32.or (i32.eq (local.get $op) (i32.const 1))
                (i32.and (i32.gt_u (local.get $op) (i32.const 5)) (i32.ne (local.get $op) (i32.const 9))))
      (then
        ;; A wide read or comparison can have further checkpoints.
        (if (i32.eqz (local.get $small))
          (then (br_if $miss (i32.eqz (call $packed-bulk-inert-p)))))
        ;; Every lane has the same type. Only INTEGERP or CHARACTERP can
        ;; hold. Check every observed character code even for a type test.
        (if (i32.ne (local.get $op) (i32.const 1))
          (then
            (local.set $test (i32.and (i32.eq (local.get $op) (i32.const 10))
              (call $array-numeric-request-p (local.get $kind) (i32.const 4))))
            (if (i32.eq (local.get $kind) (i32.const 1))
              (then
                (local.set $test (i32.eq (local.get $op) (i32.const 11)))
                (loop $characters
                  (local.set $left (i32.wrap_i64 (call $array-slot-get
                    (local.get $data) (local.get $start) (i32.const 5))))
                  (br_if $miss ,(wat-invalid-character-code '(local.get $left)))
                  (local.set $start (i32.add (local.get $start) (local.get $step)))
                  (br_if $characters (i32.lt_u (local.tee $i (i32.add (local.get $i) (i32.const 1))) (local.get $n))))))
            (return (select (select (local.get $n) (i32.const 0) (local.get $count))
                            (select (i32.const 0) (i32.const -1) (local.get $count))
                            (i32.xor (i32.and (local.get $flags) (i32.const 1)) (local.get $test)))))))
      (else (br_if $miss (i32.eqz (local.get $small)))))
    (if (i32.and (i32.ge_u (local.get $op) (i32.const 2))
                 (i32.le_u (local.get $op) (i32.const 5)))
      (then (br_if $miss (i32.eqz (i32.or (local.get $paired) (ref.test (ref i31) (local.get $item)))))))
    ;; Compare the signed immediate with the full logical interval. Padding
    ;; bits cannot introduce a witness outside the lane's logical width.
    (block $unknown
      (br_if $unknown (local.get $paired))
      (br_if $unknown (i32.gt_u (i32.sub (local.get $op) (i32.const 3)) (i32.const 2)))
      (local.set $right (i31.get_s (ref.cast (ref i31) (local.get $item))))
      (if (i32.lt_s (local.get $width) (i32.const 0))
        (then
          (local.set $lo (i32.shl (i32.const -1) (i32.sub (i32.const -1) (local.get $width))))
          (local.set $hi (i32.xor (local.get $lo) (i32.const -1))))
        (else (local.set $hi (i32.sub (i32.shl (i32.const 1) (local.get $width)) (i32.const 1)))))
      (if (i32.eq (local.get $op) (i32.const 3))
        (then
          (br_if $unknown (i32.and (i32.ge_s (local.get $right) (local.get $lo))
                                    (i32.le_s (local.get $right) (local.get $hi)))))
        (else
          (if (i32.eq (local.get $op) (i32.const 4))
            (then
              (local.set $test (i32.lt_s (local.get $lo) (local.get $right)))
              (br_if $unknown (i32.ne (local.get $test) (i32.lt_s (local.get $hi) (local.get $right)))))
            (else
              (local.set $test (i32.gt_s (local.get $lo) (local.get $right)))
              (br_if $unknown (i32.ne (local.get $test) (i32.gt_s (local.get $hi) (local.get $right))))))))
      (local.set $test (i32.xor (local.get $test) (i32.and (local.get $flags) (i32.const 1))))
      (return (select (select (local.get $n) (i32.const 0) (local.get $count))
                      (select (i32.const 0) (i32.const -1) (local.get $count)) (local.get $test))))
    (if (i32.and (i32.le_u (local.get $op) (i32.const 3))
                 (i32.eq (local.get $step) (select (i32.const -1) (i32.const 1) (local.get $reverse))))
      (then
        (if (local.get $reverse)
          (then
            (local.set $start (i32.sub (local.get $start) (i32.sub (local.get $n) (i32.const 1))))
            (local.set $other (i32.sub (local.get $other) (i32.sub (local.get $n) (i32.const 1))))
            (local.set $flags (i32.or (local.get $flags) (i32.const ,+packed-scan-reverse+)))))
        (local.set $hit (if (result i32) (local.get $paired)
          (then (call $packed-match-scan (local.get $data) (local.get $start) (local.get $n)
            (local.get $kind) (local.get $data) (local.get $other) (i64x2.splat (i64.const 0)) (local.get $flags)))
          (else (call $packed-held-scan (local.get $item) (local.get $data) (local.get $start)
            (local.get $n) (local.get $kind) (local.get $flags) (i32.const 0)))))
        (if (i32.or (local.get $count) (i32.lt_s (local.get $hit) (i32.const 0))) (then (return (local.get $hit))))
        (return (select (i32.sub (i32.sub (local.get $n) (i32.const 1)) (local.get $hit))
          (local.get $hit) (local.get $reverse)))))
    (br_if $miss (i32.eqz (local.get $small)))
    (if (i32.and (i32.eqz (local.get $paired)) (i32.le_u (local.get $op) (i32.const 5)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $item))))
        (local.set $right (i31.get_s (ref.cast (ref i31) (local.get $item))))))
    (call $native-i31-filter (local.get $op) (local.get $right))
    (local.set $test-size) (local.set $test-low) (local.set $test-mask)
    (loop $next
      (local.set $left ,(wat-native-i31-lane '(local.get $data) '(local.get $start)))
      (if (local.get $paired)
        (then
          (local.set $right ,(wat-native-i31-lane '(local.get $data) '(local.get $other)))
          (local.set $other (i32.add (local.get $other) (local.get $step)))
          (local.set $test (select (i32.eq (local.get $left) (local.get $right))
            (select (i32.lt_s (local.get $left) (local.get $right)) (i32.gt_s (local.get $left) (local.get $right))
              (i32.eq (local.get $op) (i32.const 4)))
            (i32.le_u (local.get $op) (i32.const 3)))))
        (else (local.set $test ,(wat-native-i31-test '(local.get $left)))))
      (if (i32.xor (local.get $test) (i32.and (local.get $flags) (i32.const 1)))
        (then (if (i32.eqz (local.get $count)) (then (return (local.get $i))))
          (local.set $subtotal (i32.add (local.get $subtotal) (i32.const 1)))))
      (local.set $start (i32.add (local.get $start) (local.get $step)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $next (i32.lt_u (local.get $i) (local.get $n))))
    (return (select (local.get $subtotal) (i32.const -1) (local.get $count))))
  #@(i32.const -2))

;; The grant covers the whole window. Probe only its read-only tests,
;; shrinking the prefix after each test. No edge can service during this
;; interval, including malformed inputs. No storage reference survives it.
;; For a single conditional update retain the visit count even if no
;; element matches. Return the updated sum, visits and selected visits.
(define-runtime-function $native-predicate-prefix
    (($data :object) ($start i32) ($n i32) ($step i32) ($kind i32) ($span i32)
     ($routes i32) ($sources i32) ($slots i32) ($axis externref) ($owner externref)
     ($sum i32) ($delta i32) ($conditional i32)) (i32 i32 i32)
  (:locals ($bank (ref null $vector-base)) ($size i32) ($index i32) ($item :nullable-object)
           ($source i32) ($left i32) ($other i32) ($op i32) ($flags i32) ($hit i32)
           ($lower i32) ($update i32) ($needle i32))
  #@(block $miss
    (local.set $lower (local.get $start))
    (if (local.get $conditional)
      (then
        (br_if $miss (i32.gt_u (local.get $routes) (i32.const 255)))
        (local.set $update (i32.and (i32.shr_u (local.get $sources) (i32.const 8)) (i32.const 3)))
        (local.set $sources (i32.and (local.get $sources) (i32.const 15)))))
    (if (local.get $slots)
      (then (call $native-transfer-bank (local.get $owner)) (local.set $size) (local.set $bank)))
    (if (i32.lt_s (local.get $step) (i32.const 0))
      (then (local.set $start (i32.sub (local.get $start)
        (i32.mul (i32.sub (local.get $n) (i32.const 1)) (local.get $step))))))
    (block $counted (loop $next
      (local.set $left (i32.and (i32.shr_u (local.get $routes) (i32.const 5)) (i32.const 7)))
      (br_if $miss (i32.ge_u (local.get $left) (local.get $span)))
      (local.set $left (i32.add (local.get $start) (local.get $left)))
      (local.set $op (i32.and (i32.shr_u (local.get $routes) (i32.const 1)) (i32.const 15)))
      (br_if $miss (i32.eqz (local.get $op)))
      (local.set $flags (i32.and (local.get $routes) (i32.const 1)))
      (local.set $source (i32.and (local.get $sources) (i32.const 15)))
      ;; Unary tests use the NIL placeholder and have no second read.
      (br_if $miss (i32.and (i32.gt_u (local.get $op) (i32.const 5)) (i32.ne (local.get $source) (i32.const 11))))
      (local.set $other (i32.const -1))
      (local.set $item (ref.null eq))
      (block $ready
        (if (i32.eqz (local.get $source))
          (then
            (local.set $index (i32.sub (i32.and (local.get $slots) (i32.const 255)) (i32.const 1)))
            (br_if $miss (i32.ge_u (local.get $index) (local.get $size)))
            (local.set $item (array.get $vector-base (local.get $bank) (local.get $index)))
            (local.set $slots (i32.shr_u (local.get $slots) (i32.const 8)))
            (br $ready)))
        (if (i32.le_u (local.get $source) (i32.const 8))
          (then
            (br_if $miss (i32.gt_u (local.get $source) (local.get $span)))
            (local.set $other (i32.add (local.get $start) (i32.sub (local.get $source) (i32.const 1))))
            (br $ready)))
        (if (i32.le_u (local.get $source) (i32.const 10))
          (then
            (drop (block $foreign (result (ref null any))
              (local.set $item (br_on_cast_fail $foreign (ref null any) (ref null eq)
                (any.convert_extern (select (result externref) (local.get $axis) (local.get $owner)
                  (i32.eq (local.get $source) (i32.const 9))))))
              (br $ready)))
            (br $miss)))
        (br_if $miss (i32.gt_u (local.get $source) (i32.const 13)))
        (if (i32.eq (local.get $source) (i32.const 12)) (then (local.set $item (ref.i31 (i32.const 0)))))
        (if (i32.eq (local.get $source) (i32.const 13)) (then (local.set $item (call $bool (i32.const 1))))))
      (if (local.get $conditional)
        (then
          (br_if $miss (local.get $slots))
          (if (local.get $update)
            (then
              (br_if $miss (i32.ne (local.get $span) (i32.const 1)))
              (if (local.get $kind)
                (then (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))))
              (if (i32.le_u (local.get $op) (i32.const 5))
                (then
                  (if (i32.ge_s (local.get $other) (i32.const 0))
                    ;; Comparing the sole immediate lane with itself.
                    (then (local.set $op (select (i32.const 10) (i32.const 6)
                      (i32.le_u (local.get $op) (i32.const 3)))))
                    (else
                      (if (ref.test (ref i31) (local.get $item))
                        (then (local.set $needle (i31.get_s (ref.cast (ref i31) (local.get $item)))))
                        (else
                          ;; A physical i31 cannot be EQ or EQL to NIL or T.
                          (br_if $miss (i32.gt_u (local.get $op) (i32.const 2)))
                          (br_if $miss (i32.eqz (i32.or (ref.is_null (local.get $item))
                            (ref.eq (local.get $item) (call $bool (i32.const 1))))))
                          (local.set $op (i32.const 6))))))))
              (return_call $native-reduction-prefix (local.get $data) (local.get $lower)
                (local.get $n) (local.get $step) (local.get $kind) (local.get $sum)
                (i32.shl (i32.const 1) (i32.shl (i32.sub (local.get $update) (i32.const 1)) (i32.const 3)))
                (local.get $delta) (i32.const 0) (local.get $op) (local.get $flags) (local.get $needle))))
          ;; The route identifies the *exit* from the updating arm.
          (local.set $flags (i32.xor (local.get $flags) (i32.const ,(logior 1 +packed-scan-count+))))))
      (local.set $hit (if (result i32) (local.get $kind)
        (then (call $native-packed-predicate (ref.cast (ref $array-blocks) (local.get $data))
          (local.get $left) (local.get $n) (local.get $step) (local.get $other)
          (local.get $item) (local.get $op) (local.get $flags) (local.get $kind)))
        (else (call $vector-item-scan (ref.cast (ref $vector) (local.get $data))
          (local.get $left) (local.get $n) (local.get $step) (local.get $other)
          (local.get $item) (local.get $op) (i32.or (local.get $flags)
            (select (i32.const 0) (i32.const ,+scan-prefix+) (local.get $conditional)))))))
      (if (local.get $conditional)
        (then (br_if $miss (i32.gt_u (local.get $hit) (local.get $n))) (br $counted)))
      (br_if $miss (i32.lt_s (local.get $hit) (i32.const -1)))
      (if (i32.lt_u (local.get $hit) (local.get $n)) (then (local.set $n (local.get $hit))))
      (if (i32.eqz (local.get $n)) (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
      (local.set $sources (i32.shr_u (local.get $sources) (i32.const 4)))
      (local.set $routes (i32.shr_u (local.get $routes) (i32.const 8)))
      (br_if $next (local.get $routes)))
    (br_if $miss (i32.or (local.get $slots) (local.get $sources)))
    (local.set $hit (local.get $n)))
    ;; Fewer than 2048 additions of a signed 16-bit step to an i31
    ;; fit i32. Checking the endpoint admits every intermediate.
    (local.set $sum (i32.add (local.get $sum) (i32.mul (local.get $hit) (local.get $delta))))
    (br_if $miss (i32.gt_u (i32.add (local.get $sum) (i32.const 1073741824)) (i32.const 2147483647)))
    (return (local.get $sum) (local.get $n) (local.get $hit)))
  #@(i32.const 0) #@(i32.const -1) #@(i32.const 0))

;; When a conditional arm has its own observations, a miss frees part
;; of the original grant. Spend that credit on more complete iterations
;; before returning to the scalar loop. The caller checked the physical
;; interval for the cheapest arm. Each strip fits even the expensive arm.
;; No service, mutable observation or reservation occurs between strips.
(define-runtime-function $native-conditional-strips
    (($data :object) ($first i32) ($left i32) ($stride i32) ($kind i32) ($span i32)
     ($routes i32) ($weights i32) ($slots i32) ($axis externref) ($owner externref)
     ($sum i32) ($strip i32) ($budget i32) ($cost i32) ($debit i32)) (i32 i32 i32)
  (:locals ($done i32) ($hits i32) ($visited i32) ($selected i32) ($next i32)
           ($reverse i32) ($origin i32))
  #@(local.set $reverse (i32.lt_s (local.get $stride) (i32.const 0)))
  #@(block $finish (loop $more
    ;; Both prefix workers expect the *lower* address, even in reverse.
    (local.set $origin (i32.add (local.get $first) (i32.mul (local.get $stride)
      (select (i32.sub (local.get $strip) (local.get $left)) (local.get $done) (local.get $reverse)))))
    (call $native-predicate-prefix (local.get $data)
      (local.get $origin) (local.get $strip) (local.get $stride) (local.get $kind) (local.get $span)
      (local.get $routes) (i32.and (local.get $weights) (i32.const 65535))
      (local.get $slots) (local.get $axis) (local.get $owner) (local.get $sum)
      (i32.shr_s (local.get $weights) (i32.const 16)) (i32.const 1))
    (local.set $selected) (local.set $visited) (local.set $next)
    (if (i32.le_s (local.get $visited) (i32.const 0))
      (then (br_if $finish (local.get $done))
            (return (i32.const 0) (local.get $visited) (i32.const 0))))
    (local.set $sum (local.get $next))
    (local.set $done (i32.add (local.get $done) (local.get $visited)))
    (local.set $hits (i32.add (local.get $hits) (local.get $selected)))
    (br_if $finish (i32.lt_u (local.get $visited) (local.get $strip)))
    (local.set $left (i32.sub (local.get $left) (local.get $visited)))
    (br_if $finish (i32.eqz (local.get $left)))
    (local.set $budget (i32.sub (local.get $budget)
      (i32.sub (i32.mul (local.get $visited) (local.get $cost))
        (i32.mul (i32.sub (local.get $visited) (local.get $selected)) (local.get $debit)))))
    (local.set $strip (i32.div_u (local.get $budget) (local.get $cost)))
    (local.set $strip ,(wat-unsigned-min '(local.get $strip) '(local.get $left)))
    (br_if $more (local.get $strip))))
  #@(local.get $sum) #@(local.get $done) #@(local.get $hits))

;; Resolve the live bank on every attempt. NIL is a valid slot. Each
;; consumer still has to check its payload before use.
(define-runtime-function $native-loop-slot (($owner externref) ($slot i32)) (:nullable-object i32)
  (:locals ($bank (ref null $vector-base)) ($length i32))
  #@(block $miss
    (call $native-transfer-bank (local.get $owner)) (local.set $length) (local.set $bank)
    (br_if $miss (i32.ge_u (local.get $slot) (local.get $length)))
    ;; A nonempty bank implies a physical native function.
    (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $native-function)
      (any.convert_extern (local.get $owner)))) (i32.const 8)))
    (return (array.get $vector-base (local.get $bank) (local.get $slot)) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; Self-valued symbols and *PACKAGE* cannot supply ordinary dynamic inputs.
(define-runtime-function $native-binding-id (($value :nullable-object)) (i32)
  (:locals ($symbol (ref $obj)) ($id i32))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $value))))
    (local.set $symbol (ref.cast (ref $obj) (local.get $value)))
    (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
    (local.set $id (struct.get $obj $n (local.get $symbol)))
    (br_if $miss (i32.or (i32.lt_s (local.get $id) (i32.const 2))
      (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
              (ref.eq (struct.get $obj $b (local.get $symbol)) (global.get $keyword-package)))))
    (return (local.get $id)))
  #@(i32.const 0))

(define-runtime-function $native-special-id (($owner externref) ($slot i32)) (i32)
  #@(call $native-loop-slot (local.get $owner) (local.get $slot))
  #@(drop) ; NIL also declines a symbol read.
  #@(return_call $native-binding-id))

;; The private numeric path can both read and rebind this name. Check
;; global writability independently of the nearest binding. Probe a
;; bounded prefix of native contexts without changing the lookup cache.
;; An unknown link, unbound cell or non-immediate value requests replay
;; from entry. No runtime permission or reference escapes this query.
(define-runtime-function $native-special-input (($owner externref) ($slot i32)) (i32 i32)
  (:export-raw "native-special-input")
  (:locals ($id i32) ($scan :nullable-object) ($binding (ref $bound-context))
           ($value :nullable-object) ($left i32))
  #@(block $miss
    (br_if $miss (i32.eqz (local.tee $id (call $native-special-id (local.get $owner) (local.get $slot)))))
    (local.set $value (call $global-binding (local.get $id)))
    (if (i32.eqz (ref.is_null (local.get $value)))
      (then
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $value))))
        (br_if $miss (i32.gt_u (call $cell-record-state
          (struct.get $obj $a (ref.cast (ref $obj) (local.get $value)))) (i32.const 1)))))
    (local.set $scan (global.get $dynamic-variables))
    (local.set $left (i32.const 4))
    (loop $next
      (br_if $miss (i32.eqz (ref.test (ref $bound-context) (local.get $scan))))
      (local.set $binding (ref.cast (ref $bound-context) (local.get $scan)))
      (if (i32.eq (struct.get $bound-context $id (local.get $binding)) (local.get $id))
        (then
          (br_if $miss (struct.get $bound-context $state (local.get $binding)))
          (local.set $value (struct.get $bound-context $value (local.get $binding)))
          (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $value))))
          (return (local.get $id) (i31.get_s (ref.cast (ref i31) (local.get $value))))))
      (local.set $scan (struct.get $native-context $variables (local.get $binding)))
      (br_if $next (local.tee $left (i32.sub (local.get $left) (i32.const 1))))))
  #@(i32.const 0) #@(i32.const 0))

;; Only a bound location or a constant supplies a value. Even an unbound
;; dynamic location shadows the global. A successful read can return NIL.
(define-runtime-function $native-bound-input (($value :nullable-object)) (:nullable-object i32)
  (:locals ($state i32))
  #@(block $miss
    (if (ref.test (ref $bound-context) (local.get $value))
      (then
        (local.set $state (struct.get $bound-context $state (ref.cast (ref $bound-context) (local.get $value))))
        (local.set $value (struct.get $bound-context $value (ref.cast (ref $bound-context) (local.get $value))))
        (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value)))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $value))))
        (local.set $value (struct.get $obj $a (ref.cast (ref $obj) (local.get $value))))
        (local.set $state (call $cell-record-state (local.get $value)))
        (br_if $miss (i32.gt_u (local.get $state) (i32.const 3)))
        (local.set $value (array.get $vector (ref.cast (ref $vector) (local.get $value)) (i32.const 1)))))
    (br_if $miss (i32.and (i32.ne (local.get $state) (i32.const 0)) (i32.ne (local.get $state) (i32.const 3))))
    (return (local.get $value) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; The array transfer can treat NIL as a failed probe.
(define-runtime-function $native-transfer-special (($owner externref) ($slot i32)) (:nullable-object)
  (:locals ($id i32))
  #@(if (i32.eqz (local.tee $id (call $native-special-id (local.get $owner) (local.get $slot))))
    (then (return (ref.null eq))))
  #@(call $native-bound-input (call $value-binding (local.get $id)))
  #@(drop))

;; Probe the same prefix as $dynamic-binding without filling or resetting
;; its cache. A cached location or absence applies only after excluding
;; every newer link. Leave an unknown suffix for the ordinary read.
(define-runtime-function $native-loop-binding (($id i32)) (:nullable-object)
  (:locals ($scan :nullable-object) ($binding :nullable-object) ($slot i32) ($left i32))
  #@(local.set $scan (global.get $dynamic-variables))
  #@(local.set $slot (i32.and (local.get $id) (i32.const 31)))
  #@(local.set $left (i32.const 4))
  #@(block $miss
    (block $global
      (loop $next
        (br_if $global (ref.is_null (local.get $scan)))
        (if (ref.eq (local.get $scan) (global.get $binding-cache-environment))
          (then
            (if (i32.eq (array.get $digits (global.get $binding-cache-ids) (local.get $slot)) (local.get $id))
              (then
                (return (br_on_null $global
                  (array.get $objects (global.get $binding-cache-cells) (local.get $slot))))))))
        (br_if $miss (i32.eqz (local.get $left)))
        (local.set $left (i32.sub (local.get $left) (i32.const 1)))
        (if (i32.eqz (ref.test (ref $bound-context) (local.get $scan)))
          (then
            (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
            (br_if $miss (i32.eqz (ref.test (ref $obj)
              (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))))))
        ,(dynamic-binding-step-wat '(return (local.get $binding)))
        (br $next)))
    (return_call $global-binding (local.get $id)))
  #@(ref.null eq))

;; Modes 0 and 1 observe a fresh literal slot, modes 2 and 3 a held input.
;; Modes 1 and 2 then read the current value of that symbol. Every result
;; expires at the next possible service. A materialized frame's N and B
;; writes can alias a binding, so leave those activations ordinary.
(define-runtime-function $native-loop-reference
    (($input externref) ($slot i32) ($mode i32)) (externref i32)
  (:export-raw "native-loop-reference")
  (:locals ($value :nullable-object) ($id i32))
  #@(block $miss
    (if (global.get $backtrace-depth)
      (then (br_if $miss (call $located-frame-p
        (array.get $objects (global.get $backtrace-frames) ,(backtrace-slot-wat))))))
    (if (i32.le_u (local.get $mode) (i32.const 1))
      (then
        (call $native-loop-slot (local.get $input) (local.get $slot))
        (br_if $miss (i32.eqz))
        (local.set $value))
      (else
        (br_if $miss (i32.or (local.get $slot) (i32.gt_u (local.get $mode) (i32.const 3))))
        (br_if $miss (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get $input)))))
        (local.set $value ,(native-object '(local.get $input)))))
    (if (i32.le_u (i32.sub (local.get $mode) (i32.const 1)) (i32.const 1))
      (then
        (br_if $miss (i32.eqz (local.tee $id (call $native-binding-id (local.get $value)))))
        (call $native-bound-input (call $native-loop-binding (local.get $id)))
        (br_if $miss (i32.eqz))
        (local.set $value))
      (else (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value))))))
    (return (extern.convert_any (local.get $value)) (i32.const 1)))
  #@(ref.null extern) #@(i32.const 0))

;; The low mode byte selects rank, accessor, span minus one and a values
;; clear. The next byte is the per-iteration debit. BIT on a live header
;; has additional APPLY observations in bits 16..19. Bit 20 allows the
;; final transfer to exit before its latch. Bits 21..22 count fixed axes
;; after the varying index. Bits 23..24 select character projection of
;; an array read, CHAR or SCHAR. Bit 25 records a standard CHAR-INT call.
;; Bit 26 selects a read-only predicate prefix. ROUTES then holds predicate
;; bytes, WEIGHTS the four source nibbles and a signed second step.
;; For a single predicate, a second source of 15 means both arms continue.
;; WEIGHTS bits 8..9 select a count or signed lane update. Bits 10..11
;; charge only the updating arm. Its step translates the selected lane.
;; Bits 27..31 hold a one-based special variable slot. INPUT then carries
;; the actual closure. Recheck its current bank and binding each grant.
;; A read-only reduction needs no setter slots.
;; OWNER can then supply the second fixed axis and SLOTS the term bias.
(define-runtime-function $native-transfer-range
    (($ib i64) ($it i32) ($io externref) ($sb i64) ($st i32) ($so externref)
     ($bound externref) ($step i32) ($shift i32) ($bias i32) ($mode i32)
     ($input externref) ($axis externref) ($owner externref) ($slots i32)
     ($routes i32) ($weights i32)) (i32 i32 i32)
  (:export-raw "native-transfer-range")
  (:locals ($index i32) ($sum i32) ($end i32) ($n i32) ($requested i32) ($cost i32)
           ($array :nullable-object) ($header (ref $array)) ($blocks (ref null $array-blocks))
           ($rank i32) ($op i32) ($id i32) ($kind i32) ($scale i32) ($width i32)
           ($span i32) ($first i32) ($count i32) ($i i32) ($offset i32) ($arg i32)
           ($mask i32) ($clear i32) ($data :nullable-object) ($codes i32)
           ($trailing i32) ($stride i32) ($shape :digits) ($tests i32)
           ($conditional i32) ($debit i32) ($hits i32) ($strip i32) ($budget i32))
  #@(block $miss
    ,(progression-inputs-wat)
    (local.set $requested (local.get $n))
    (local.set $trailing (i32.and (i32.shr_u (local.get $mode) (i32.const 21)) (i32.const 3)))
    (if (local.tee $arg (i32.shr_u (local.get $mode) (i32.const 27)))
      (then
        (br_if $miss (i32.and (i32.ne (local.get $routes) (i32.const 0))
                               (i32.eqz (i32.and (local.get $mode) (i32.const 67108864)))))
        (local.set $mode (i32.and (local.get $mode) (i32.const 134217727)))
        (local.set $array (call $native-transfer-special (local.get $input)
          (i32.sub (local.get $arg) (i32.const 1))))
        (br_if $miss (ref.is_null (local.get $array))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $input)))))
        (local.set $array (ref.cast (ref eq) (any.convert_extern (local.get $input))))))
    (local.set $cost (i32.and (i32.shr_u (local.get $mode) (i32.const 8)) (i32.const 255)))
    (br_if $miss (i32.eqz (local.get $cost)))
    (local.set $clear (i32.and (local.get $mode) (i32.const 128)))
    (if (ref.test (ref $array) (local.get $array))
      (then
        (local.set $arg (i32.and (i32.shr_u (local.get $mode) (i32.const 16)) (i32.const 15)))
        (if (local.get $arg)
          (then (local.set $clear (i32.const 1))
            (local.set $cost (i32.add (local.get $cost) (local.get $arg)))))))
    (local.set $n (call $native-loop-limit (local.get $requested) (local.get $cost)))
    (if (i32.eqz (local.get $n))
      (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
    (local.set $rank (i32.and (local.get $mode) (i32.const 3)))
    (local.set $op (i32.and (i32.shr_u (local.get $mode) (i32.const 2)) (i32.const 3)))
    (local.set $span (i32.add (i32.const 1)
      (i32.and (i32.shr_u (local.get $mode) (i32.const 4)) (i32.const 7))))
    (if (i32.and (local.get $mode) (i32.const 67108864))
      (then
        (br_if $miss (i32.and (local.get $mode) (i32.const 1048576)))
        (br_if $miss (i32.eqz (local.get $routes)))
        (local.set $tests (local.get $routes))
        (if (local.tee $conditional (i32.eq (i32.and (local.get $weights) (i32.const 240)) (i32.const 240)))
          (then
            (local.set $debit (i32.and (i32.shr_u (local.get $weights) (i32.const 10)) (i32.const 63)))
            (br_if $miss (i32.gt_u (local.get $debit) (i32.const 2)))
            (br_if $miss (i32.ge_u (local.get $debit) (local.get $cost)))
            (if (i32.and (i32.ne (local.get $debit) (i32.const 0))
                         (i32.lt_u (local.get $n) (local.get $requested)))
              (then
                ;; The ordinary limit already ruled out pending service.
                ;; Keep one unit free until the next ordinary observation.
                (local.set $budget (i32.sub
                  (call $native-work-limit (i32.const ,+thread-work-max-units+)) (i32.const 1)))
                (local.set $strip (local.get $n))
                (local.set $n (i32.div_u (local.get $budget)
                  (i32.sub (local.get $cost) (local.get $debit))))
                (local.set $n ,(wat-unsigned-min '(local.get $n) '(local.get $requested)))))))
        (local.set $routes (i32.const 0))
        (local.set $mode (i32.xor (local.get $mode) (i32.const 67108864)))))
    (if (local.tee $codes (i32.shr_u (local.get $mode) (i32.const 23)))
      (then
        (br_if $miss (local.get $routes))
        (br_if $miss (i32.gt_u (local.get $codes) (i32.const 7)))
        (if (i32.and (local.get $codes) (i32.const 4))
          (then (br_if $miss (i32.eqz (call $native-transfer-reader-p (i32.const ,(runtime-symbol-id 'char-int)))))))
        (local.set $codes (i32.and (local.get $codes) (i32.const 3)))
        (br_if $miss (i32.eqz (local.get $codes)))
        (if (i32.gt_u (local.get $codes) (i32.const 1))
          (then
            (br_if $miss (local.get $op))
            (br_if $miss (i32.ne (local.get $rank) (i32.const 1)))))
        (if (i32.eq (local.get $codes) (i32.const 3))
          (then
            (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (local.get $array))))
            (br_if $miss (i32.eqz (call $native-transfer-reader-p (i32.const ,(runtime-symbol-id 'schar)))))))))
    (if (local.get $trailing)
      (then
        (br_if $miss (i32.ge_u (local.get $trailing) (local.get $rank)))
        (br_if $miss (i32.ne (local.get $span) (i32.const 1)))
        (br_if $miss (local.get $routes))))
    (if (i32.eq (local.get $op) (i32.const 3))
      (then
        ;; Rank zero encodes flat ROW-MAJOR-AREF. Rank one selects
        ;; SVREF, which requires an actual simple general vector.
        (if (local.get $rank)
          (then
            (br_if $miss (i32.ne (local.get $rank) (i32.const 1)))
            (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $array))))
            (br_if $miss (local.get $routes)))))
      (else (br_if $miss (i32.eqz (local.get $rank)))))
    (local.set $id (select (i32.const ,(runtime-symbol-id 'aref))
      (select (i32.const ,(runtime-symbol-id 'bit)) (i32.const ,(runtime-symbol-id 'sbit))
        (i32.eq (local.get $op) (i32.const 1))) (i32.eqz (local.get $op))))
    (if (local.get $routes)
      (then
        (br_if $miss (i32.gt_u (local.get $rank) (i32.const 2)))
        (br_if $miss (i32.ne (i32.eqz (local.get $rank)) (i32.eqz (local.get $slots))))
        (if (local.get $rank)
          (then (br_if $miss (i32.eqz (call $native-loop-literals-p
            (local.get $owner) (local.get $slots) (local.get $id)))))))
      (else
        (if (i32.eqz (local.get $tests))
          (then
            (br_if $miss (i32.eqz (local.get $weights)))
            (br_if $miss (i32.gt_u (i32.add (local.get $slots) (i32.const 65536)) (i32.const 131072)))
            (if (local.get $slots) (then (br_if $miss (i32.ne (local.get $span) (i32.const 1)))))))))
    (if (i32.ge_u (local.get $rank) (i32.const 2))
      (then (br_if $miss (i32.eqz (call $native-transfer-reader-p (local.get $id))))))
    ;; The requested group spans every operand between the first and last
    ;; iterations. For ranks two and three, prove the entire axis span before
    ;; flattening. For AREF, consider all active AND inactive elements.
    (local.set $first (i32.add (local.get $index) (local.get $bias)))
    (local.set $offset (i32.mul (i32.sub (local.get $n) (i32.const 1)) (local.get $step)))
    (if (i32.lt_s (local.get $offset) (i32.const 0))
      (then (local.set $first (i32.add (local.get $first) (local.get $offset)))
        (local.set $offset (i32.sub (i32.const 0) (local.get $offset)))))
    (local.set $count (i32.add (local.get $offset) (local.get $span)))
    (local.set $stride (local.get $step))
    (br_if $miss (i32.gt_u (local.get $first) (i32.const 536870910)))
    (if (ref.test (ref $array) (local.get $array))
      (then
        (local.set $header (ref.cast (ref $array) (local.get $array)))
        (if (i32.eq (local.get $op) (i32.const 2))
          (then
            (br_if $miss (i32.and (struct.get $obj $n (local.get $header)) (i32.const 12)))
            (br_if $miss (i32.ne (struct.get $array $fill (local.get $header)) (i32.const -1)))))
        (if (local.get $rank)
          (then
            (br_if $miss (i32.ne (array.len (struct.get $array $shape (local.get $header))) (local.get $rank)))
            (if (i32.ge_u (local.get $rank) (i32.const 2))
              (then
                (local.set $shape (struct.get $array $shape (local.get $header)))
                (br_if $miss (i32.gt_u (i32.add (local.get $first) (local.get $count))
                  (array.get $digits (local.get $shape)
                    (i32.sub (i32.sub (local.get $rank) (i32.const 1)) (local.get $trailing)))))
                (local.set $arg (i32.sub (local.get $rank) (local.get $trailing)))
                (call $array-position-probe (local.get $header)
                  (select (result (ref null any)) (ref.i31 (local.get $first)) (any.convert_extern (local.get $axis))
                    (i32.eq (local.get $arg) (i32.const 1)))
                  (select (result (ref null any)) (ref.i31 (local.get $first))
                    (any.convert_extern (select (result externref) (local.get $axis) (local.get $owner)
                      (i32.eq (local.get $arg) (i32.const 1)))) (i32.eq (local.get $arg) (i32.const 2)))
                  (select (result (ref null any)) (ref.i31 (local.get $first)) (any.convert_extern (local.get $owner))
                    (i32.eq (local.get $arg) (i32.const 3))) (local.get $rank))
                (drop)
                (local.set $first)
                (br_if $miss (i32.lt_s (local.get $first) (i32.const 0)))
                ;; A valid first position and the axis bound above put
                ;; the last position in the same checked physical extent.
                (if (i32.and (i32.ne (local.get $trailing) (i32.const 0))
                             (i32.gt_u (local.get $n) (i32.const 1)))
                  (then
                    (local.set $arg (array.get $digits (local.get $shape)
                      (i32.sub (local.get $rank) (i32.const 1))))
                    (if (i32.eq (local.get $trailing) (i32.const 2))
                      (then (local.set $arg (i32.mul (local.get $arg)
                        (array.get $digits (local.get $shape) (i32.const 1))))))
                    (local.set $stride (i32.mul (local.get $step) (local.get $arg)))
                    (local.set $count (i32.add (i32.const 1)
                      (i32.mul (local.get $offset) (local.get $arg)))))))))))
      (else (br_if $miss (i32.ge_u (local.get $rank) (i32.const 2)))))
    (call $array-region (local.get $array) (local.get $first) (local.get $count) (i32.const 0))
    (local.set $kind) (local.set $first) (local.set $data)
    (br_if $miss (ref.is_null (local.get $data)))
    (if (i32.le_u (i32.sub (local.get $op) (i32.const 1)) (i32.const 1))
      (then (br_if $miss (i32.ne (local.get $kind) (i32.const 2)))))
    (block $committed
      (if (local.get $tests)
        (then
          (if (local.get $codes)
            (then (br_if $miss (i32.ne (local.get $kind) (i32.const 1)))))
          (if (local.get $strip)
            (then
              (call $native-conditional-strips (ref.as_non_null (local.get $data))
                (local.get $first) (local.get $n) (local.get $stride) (local.get $kind) (local.get $span)
                (local.get $tests) (local.get $weights) (local.get $slots)
                (local.get $axis) (local.get $owner) (local.get $sum) (local.get $strip)
                (local.get $budget) (local.get $cost) (local.get $debit))
              (local.set $hits) (local.set $n) (local.set $sum))
            (else
              (call $native-predicate-prefix (ref.as_non_null (local.get $data))
                (local.get $first) (local.get $n) (local.get $stride) (local.get $kind) (local.get $span)
                (local.get $tests) (i32.and (local.get $weights) (i32.const 65535))
                (local.get $slots) (local.get $axis) (local.get $owner) (local.get $sum)
                (i32.shr_s (local.get $weights) (i32.const 16)) (local.get $conditional))
              (local.set $hits) (local.set $n) (local.set $sum)))
          (br_if $miss (i32.lt_s (local.get $n) (i32.const 0)))
          (if (i32.eqz (local.get $n))
            (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
          (br $committed)))
    (if (local.get $codes)
      (then
        ;; The target's CHAR-CODE and CHAR-INT are both the Unicode
        ;; scalar. Only general array reads can also observe boxed values.
        (if (local.get $kind)
          (then
            (br_if $miss (i32.ne (local.get $kind) (i32.const 1)))
            (local.set $kind (i32.const ,(miricl-runtime::%array-upgrade-width-kind nil 32))))
          (else (br_if $miss (i32.ne (local.get $codes) (i32.const 1))))))
      (else (if (local.get $kind)
        (then (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))))))
      (if (i32.and (i32.eqz (local.get $routes)) (i32.eq (local.get $span) (i32.const 1)))
        (then
          (call $native-reduction-prefix (ref.as_non_null (local.get $data))
            (local.get $first) (local.get $n) (local.get $stride) (local.get $kind)
            (local.get $sum) (local.get $weights) (local.get $slots) (local.get $codes)
            (i32.const 0) (i32.const 0) (i32.const 0))
          (drop) (local.set $n) (local.set $sum)
          (br_if $miss (i32.eqz (local.get $n)))
          (br $committed)))
      (br_if $miss (i32.eqz (local.get $kind)))
      (local.set $blocks (ref.cast (ref $array-blocks) (local.get $data)))
      (if (local.get $codes)
        (then
          ;; A sparse window can span many more lanes than the grant.
          (br_if $miss (i32.gt_u (local.get $count) (i32.shl (local.get $n) (i32.const 1))))
          (br_if $miss (i32.eqz (call $packed-payload-valid-p (ref.as_non_null (local.get $blocks))
            (local.get $first) (local.get $count) (i32.const 1) (i32.const 2))))))
      (if (i32.lt_s (local.get $step) (i32.const 0))
        (then (local.set $first (i32.add (local.get $first) (local.get $offset)))))
      (local.set $scale (call $array-kind-scale (local.get $kind)))
      (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
      (br_if $miss (i32.gt_u (local.get $scale) (i32.const 5)))
      (br_if $miss (i32.gt_u (i32.shl (local.get $span) (local.get $scale)) (i32.const 64)))
      ;; Independently validate the route nibbles (zero means no write)
      ;; and both masks, including for hostile raw imports.
      (local.set $arg (local.get $routes))
      (loop $check
        (br_if $miss (i32.gt_u (i32.and (local.get $arg) (i32.const 15)) (local.get $span)))
        (local.set $arg (i32.shr_u (local.get $arg) (i32.const 4)))
        (local.set $i (i32.add (local.get $i) (i32.const 1)))
        (br_if $check (i32.lt_u (local.get $i) (local.get $span))))
      (br_if $miss (local.get $arg))
      (if (local.get $weights)
        (then
          (local.set $mask (i32.sub (i32.shl (i32.const 1) (local.get $span)) (i32.const 1)))
          (br_if $miss (i32.and (local.get $weights)
            (i32.xor (i32.mul (local.get $mask) (i32.const 257)) (i32.const -1))))
          (br_if $miss (i32.and (local.get $weights) (i32.shr_u (local.get $weights) (i32.const 8))))
          (br_if $miss (i32.eqz (call $native-projection-safe-p
            (local.get $n) (select (i32.const 21) (local.get $width) (local.get $codes)) (local.get $sum)
            (i32.popcnt (local.get $weights)) (i32.const 0))))))
      (local.set $sum (i32.add (local.get $sum) (i32.wrap_i64 (call $packed-transfer
        (ref.as_non_null (local.get $blocks)) (local.get $first) (local.get $n) (local.get $step)
        (local.get $span) (local.get $kind) (local.get $scale) (local.get $width)
        (local.get $routes) (local.get $weights))))))
    (if (local.get $clear) (then (call $clear-values)))
    ;; Admission used the expensive path. Debit only observed work.
    (local.set $cost (i32.sub (i32.mul (local.get $n) (local.get $cost))
      (i32.mul (i32.sub (local.get $n) (local.get $hits)) (local.get $debit))))
    (if (i32.and (i32.ne (i32.and (local.get $mode) (i32.const 1048576)) (i32.const 0))
                 (i32.eq (local.get $n) (local.get $requested)))
      (then (local.set $cost (i32.sub (local.get $cost) (i32.const 1)))))
    ;; A final row-major transfer may have had only the skipped latch.
    (if (local.get $cost) (then (call $native-work-complete (local.get $cost))))
    (return (i32.add (local.get $index) (i32.mul (local.get $n) (local.get $step)))
      (local.get $sum) (i32.const 1)))
  #@(i32.const 0)
  #@(i32.const 0)
  #@(i32.const 2))

(define-runtime-function $native-literal-slot (($owner externref) ($index i32)) (:nullable-object)
  (:locals ($bank (ref $native-bank)) ($data (ref $vector)))
  (native-bank-slot-wat '$a))

(define-runtime-function $native-capture-slot (($owner externref) ($index i32)) (:nullable-object)
  (:locals ($bank (ref $native-bank)) ($data (ref $vector)))
  (native-bank-slot-wat '$b))

;; Captures often contain ordinary Lisp vectors, including cells. Prioritize
;; that shape after NIL and i31, retaining the shared shape and word validator.
(define-runtime-function $native-capture (($owner externref) ($index i32)) (externref)
  (:export-raw "native-capture")
  (:locals ($bank (ref $native-bank)) ($data (ref $vector)))
  #@(extern.convert_any (block $ready (result (ref null eq))
    (block $ordinary (result (ref null eq))
      (br_on_cast $ready (ref null eq) (ref null i31) ,(native-bank-slot-wat '$b))
      (local.set $data (br_on_cast_fail $ordinary (ref null eq) (ref $vector)))
      ,(wat-fail-when #@(i32.lt_s (call $vector-shape-length (local.get $data)) (i32.const 0)) :malformed-form)
      (br $ready (local.get $data)))
    (call $checked-vector-value))))

(define-runtime-function $native-capture-cell (($owner externref) ($index i32)) (externref)
  (:export-raw "native-capture-cell")
  ;; REQUIRE-CELL checks the slot's physical vector shape, binding state
  ;; and Lisp payload. That admits the slot as a Lisp value as well.
  #@(extern.convert_any (array.get $vector
    (call $require-cell (call $native-capture-slot (local.get $owner) (local.get $index))) (i32.const 1))))

(define-runtime-function $native-code-storage (($code externref)) (externref)
  (:export-raw "native-code-storage")
  (:locals ($value :nullable-object))
  #@(local.set $value ,(native-object '(local.get $code)))
  #@(extern.convert_any (if (result (ref null eq)) (i32.eq (call $tag (local.get $value)) (i32.const 7))
    (then (call $car (local.get $value))) (else (local.get $value)))))

(define-runtime-function $native-code-entry (($code externref)) (i32)
  (:export-raw "native-code-entry")
  (:locals ($value :nullable-object))
  #@(local.set $value ,(native-object '(local.get $code)))
  #@(if (result i32) (i32.eq (call $tag (local.get $value)) (i32.const 7))
    (then (call $natural-count (call $cdr (local.get $value)))) (else (i32.const -1))))

(define-runtime-function $native-code-bytes (($code externref)) (i32 i32)
  (:export-raw "native-code-bytes")
  (:locals ($value :nullable-object) ($size i32) ($i i32) ($text :nullable-object) ($byte i32))
  #@(local.set $value ,(native-object '(local.get $code)))
  #@(if (i32.eq (call $tag (local.get $value)) (i32.const 7))
    (then (local.set $value (call $car (local.get $value)))))
  #@(if (i32.eq (call $tag (local.get $value)) (i32.const 10))
    (then (local.set $text (local.get $value))
      (local.set $size (call $simple-string-length (local.get $text)))
      (call $reserve (local.get $size))
      (block $done (loop $copy
        (br_if $done (i32.eq (local.get $i) (local.get $size)))
        (local.set $byte (call $simple-string-code (local.get $text) (local.get $i)))
        ,(wat-fail-when #@(i32.gt_u (local.get $byte) (i32.const 255)) :malformed-form)
        (i32.store8 (i32.add (global.get $cursor) (local.get $i)) (local.get $byte))
        (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $copy)))
      (return (global.get $cursor) (local.get $size))))
  #@(local.set $size (call $array-sequence-length (local.get $value)))
  #@(call $reserve (local.get $size))
  #@(block $done (loop $copy (br_if $done (i32.eq (local.get $i) (local.get $size)))
    (local.set $byte (call $natural-count (call $sequence-value (local.get $value) (local.get $i))))
    ,(wat-fail-when #@(i32.gt_u (local.get $byte) (i32.const 255)) :malformed-form)
    (i32.store8 (i32.add (global.get $cursor) (local.get $i)) (local.get $byte))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $copy)))
  #@(global.get $cursor) #@(local.get $size))

(define-runtime-function $native-literal (($owner externref) ($index i32)) (externref)
  (:export-raw "native-literal")
  #@(extern.convert_any (call $checked-vector-value
    (call $native-literal-slot (local.get $owner) (local.get $index)))))

(define-runtime-function $native-two-arguments
    (($function :nullable-object) ($a :nullable-object) ($b :nullable-object)) (:nullable-object)
  #@(if (ref.test (ref $native-function) (local.get $function))
    (then (if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $function))) (f64.const 4))
      (then (return (array.new_fixed $objects 2 (local.get $a) (local.get $b)))))))
  #@(call $cons (local.get $a) (call $cons (local.get $b) (ref.null eq))))

;; Packet slots start with an inaccessible non-Lisp sentinel. The builder fills
;; each slot once, but a foreign canonical GC array can still alias its storage.
;; Public calls snapshot foreign storage before retention or service, or
;; extract checked operands into independent worker arguments beforehand.
(define-runtime-function $native-checked-object (($value externref)) (:nullable-object)
  ;; Only packet-aware callers accept $objects. They still check the slots.
  #@(block $admitted (result (ref null eq))
    (br_on_cast $admitted (ref null any) (ref $objects)
      (any.convert_extern (local.get $value)))
    (return_call $checked-vector-value)))

(define-runtime-function $native-checked-value (($value externref)) (:nullable-object)
  #@(call $checked-vector-value (any.convert_extern (local.get $value))))

;; Keep narrow operands on the stack at fixed call boundaries. The slow
;; path still checks array layouts and rejects private and foreign values.
(defun native-call-operand-wat (name)
  (wat-fragment (wat-admit-value `(any.convert_extern (local.get ,name))
                                 '(call $checked-vector-value))))

;; This admits a Lisp value only. Dispatch still checks the live callee.
;; Both kinds are ordinary headers by the assertion in WAT-ORDINARY-HEADER-P.
(define-runtime-function $native-checked-designator (($value externref)) (:nullable-object)
  (:locals ($header (ref $obj)) ($kind i32))
  #@(block $other (result (ref null any))
    (local.set $header (br_on_cast_fail $other (ref null any) (ref $obj)
      (any.convert_extern (local.get $value))))
    (if (i32.eq (local.tee $kind ,(wat-header-kind '(local.get $header))) (i32.const 8))
      (then (return (local.get $header))))
    (if (i32.eq (local.get $kind) (i32.const 6)) (then (return (local.get $header))))
    (local.get $header))
  #@(drop)
  #@(return_call $native-checked-value (local.get $value)))

;; Fixed private callbacks carry raw kernel operands on the stack. Preserve
;; their order and use the same physical admission as ordinary native calls.
(defmacro define-kernel-check (name arguments)
  `(define-runtime-function ,name
       ,(loop for arg in arguments collect (list arg :nullable-object))
       ,(make-list (length arguments) :initial-element :nullable-object)
     #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
     ,@(loop for arg in arguments collect
         `(wat-string '(call $native-checked-value (extern.convert_any (local.get ,arg)))))))

(define-kernel-check $kernel-check1 ($a))
(define-kernel-check $kernel-check2 ($a $b))
(define-kernel-check $kernel-check3 ($a $b $c))

(define-runtime-function $native-arguments (($count i32)) (externref)
  (:export-raw "native-arguments")
  (wat-fail-when #@(i32.ge_u (local.get $count) (i32.const 65536)) :malformed-form)
  #@(if (ref.is_null (global.get $native-argument-empty))
    (then (global.set $native-argument-empty (array.new_default $objects (i32.const 0)))))
  #@(extern.convert_any (array.new $objects (global.get $native-argument-empty) (local.get $count))))

;; Exact packets have no unfilled slots. Check every external value before
;; publishing fresh storage, including a distinct empty packet at arity zero.
(defun native-checked-operands-wat (arguments)
  (loop for name in arguments collect
        `(call $native-checked-value (local.get ,name))))

(defun native-exact-arguments-wat (arguments)
  #@(extern.convert_any
      (array.new_fixed $objects ,(length arguments)
        ,@(native-checked-operands-wat arguments))))

(defmacro define-native-exact-arguments (name export arguments)
  `(define-runtime-function ,name
       ,(loop for arg in arguments collect `(,arg externref)) (externref)
     (:export-raw ,export)
     (native-exact-arguments-wat ',arguments)))

(define-native-exact-arguments $native-args0 "native-args0" ())
(define-native-exact-arguments $native-args1 "native-args1" ($a))
(define-native-exact-arguments $native-args2 "native-args2" ($a $b))
(define-native-exact-arguments $native-args3 "native-args3" ($a $b $c))
(define-native-exact-arguments $native-args4 "native-args4" ($a $b $c $d))

;; Only the exact constructors below pass a bank to this private helper.
;; The same WasmGC type in another module would not prove ownership.
(define-runtime-function $native-close-owned
    (($entry funcref) ($parent externref) ($values (ref $native-bank)) ($arity i32)) (externref)
  (native-check-closure-wat)
  (wat-fail-when #@(i32.gt_u (i32.add (local.get $arity) (i32.const 1)) (i32.const 17))
    :malformed-form)
  (native-new-closure-wat))

(defun native-exact-closure-wat (arguments)
  ;; Check every external field in order before publishing fresh storage.
  ;; No callback or service separates admission from delivery of the bank.
  #@(return_call $native-close-owned (local.get $entry) (local.get $parent)
    (array.new_fixed $native-bank ,(1+ (length arguments))
      ,@(native-checked-operands-wat arguments) (ref.null eq))
    (local.get $arity)))

(defmacro define-native-exact-closure (name export arguments)
  `(define-runtime-function ,name
       (($entry funcref) ($parent externref)
        ,@(loop for arg in arguments collect (list arg 'externref)) ($arity i32)) (externref)
     (:export-raw ,export)
     (native-exact-closure-wat ',arguments)))

(define-native-exact-closure $native-close1 "native-close1" ($a))
(define-native-exact-closure $native-close2 "native-close2" ($a $b))
(define-native-exact-closure $native-close3 "native-close3" ($a $b $c))

;; Initialize a private prefix in fresh storage before publishing the packet.
;; For complete prefixes ARRAY.NEW_DEFAULT needs no non-Lisp sentinel.
(define-runtime-function $native-args-prefix
    (($count i32) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref)) (externref)
  (:export-raw "native-args-prefix")
  (:locals ($data (ref $objects)) ($extra i32) ($header (ref $obj)))
  (wat-fail-when #@(i32.ge_u (i32.sub (local.get $count) (i32.const 5)) (i32.const 65531))
    :malformed-form)
  #@(local.set $extra (i32.and (i32.sub (local.get $count) (i32.const 5)) (i32.const 3)))
  #@(local.set $data
      (if (result (ref $objects)) (i32.le_u (local.get $count) (i32.const 8))
        (then (array.new_default $objects (local.get $count)))
        (else (ref.cast (ref $objects) (any.convert_extern
                (call $native-arguments (local.get $count)))))))
  #@(block $done
    ,@(loop for name in '($a $b $c $d $e $f $g $h) for i from 0
            when (>= i 5) collect
              `(br_if $done (i32.eq (local.get $extra) (i32.const ,(- i 5))))
            collect `(array.set $objects (local.get $data) (i32.const ,i)
                       ,(native-call-operand-wat name))))
  #@(extern.convert_any (local.get $data)))

(define-runtime-function $native-argument-set
    (($packet externref) ($index i32) ($element externref)) (externref)
  (:export-raw "native-argument-set")
  (:locals ($value (ref null any)) ($item (ref null any)) ($data (ref null $objects)))
  #@(local.set $value (any.convert_extern (local.get $packet)))
  #@(local.set $item (any.convert_extern (local.get $element)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $objects) (local.get $value))) :malformed-form)
  #@(local.set $data (ref.cast (ref $objects) (local.get $value)))
  (wat-fail-when #@(i32.ge_u (local.get $index) (array.len (local.get $data))) :malformed-form)
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $item))) :malformed-form)
  (wat-fail-when #@(i32.or (ref.is_null (global.get $native-argument-empty))
    (i32.eqz (ref.eq (array.get $objects (local.get $data) (local.get $index))
      (global.get $native-argument-empty)))) :malformed-form)
  #@(array.set $objects (local.get $data) (local.get $index) (ref.cast (ref null eq) (local.get $item)))
  #@(local.get $packet))

;; Fill a complete group without separately crossing the native adapter for
;; each slot. Perform every check before mutating the caller's packet.
(define-runtime-function $native-argument-fill4
    (($packet externref) ($start i32)
     ($a externref) ($b externref) ($c externref) ($d externref)) (externref)
  (:export-raw "native-argument-fill4")
  (:locals ($value (ref null any)) ($data (ref $objects)) ($length i32)
           ($first :nullable-object) ($second :nullable-object)
           ($third :nullable-object) ($fourth :nullable-object)
           ($empty :nullable-object))
  #@(local.set $value (any.convert_extern (local.get $packet)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $objects) (local.get $value))) :malformed-form)
  #@(local.set $data (ref.cast (ref $objects) (local.get $value)))
  #@(local.set $length (array.len (local.get $data)))
  (wat-fail-when #@(i32.or (i32.lt_u (local.get $length) (i32.const 4))
                          (i32.gt_u (local.get $start) (i32.sub (local.get $length) (i32.const 4))))
    :malformed-form)
  #@(local.set $empty (global.get $native-argument-empty))
  (wat-fail-when #@(i32.or (ref.is_null (local.get $empty))
    (i32.eqz (i32.and
      (i32.and
        (ref.eq (local.get $empty) (array.get $objects (local.get $data) (local.get $start)))
        (ref.eq (local.get $empty) (array.get $objects (local.get $data) (i32.add (local.get $start) (i32.const 1)))))
      (i32.and
        (ref.eq (local.get $empty) (array.get $objects (local.get $data) (i32.add (local.get $start) (i32.const 2))))
        (ref.eq (local.get $empty) (array.get $objects (local.get $data) (i32.add (local.get $start) (i32.const 3))))))))
    :malformed-form)
  #@(local.set $first (call $native-checked-value (local.get $a)))
  #@(local.set $second (call $native-checked-value (local.get $b)))
  #@(local.set $third (call $native-checked-value (local.get $c)))
  #@(local.set $fourth (call $native-checked-value (local.get $d)))
  #@(array.set $objects (local.get $data) (local.get $start) (local.get $first))
  #@(array.set $objects (local.get $data) (i32.add (local.get $start) (i32.const 1)) (local.get $second))
  #@(array.set $objects (local.get $data) (i32.add (local.get $start) (i32.const 2)) (local.get $third))
  #@(array.set $objects (local.get $data) (i32.add (local.get $start) (i32.const 3)) (local.get $fourth))
  #@(local.get $packet))

(define-runtime-function $native-valid-packet-p (($args (ref $objects))) (i32)
  (:locals ($index i32) ($header (ref $obj)))
  #@(block $invalid
    (br_if $invalid (i32.gt_u (array.len (local.get $args)) (i32.const 65536)))
    (loop $next
      (if (i32.eq (local.get $index) (array.len (local.get $args))) (then (return (i32.const 1))))
      (drop ,(wat-scan-value '(array.get $objects (local.get $args) (local.get $index))))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(i32.const 0))

(define-runtime-function $native-validate-packet (($args (ref $objects))) ()
  (wat-fail-when #@(i32.eqz (call $native-valid-packet-p (local.get $args))) :malformed-form))

(define-runtime-function $native-vector-argument-count (($args (ref $vector))) (i32)
  (:locals ($count i32) ($index i32))
  ;; A shared Lisp vector has a private identity word. Check its layout
  ;; and all actuals, even those discarded by a usage mask. As for raw
  ;; packets, allow one hidden method operand in addition to the public ones.
  #@(local.set $count (call $vector-shape-length (local.get $args)))
  (wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 65536)) :malformed-form)
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (drop (call $checked-vector-value (array.get $vector (local.get $args) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(local.get $count))

(define-runtime-function $native-ingress-arguments (($args externref)) (externref)
  (:export-raw "native-ingress-arguments")
  (:locals ($value :nullable-object) ($source (ref null $objects))
           ($packet (ref null $objects)) ($item :nullable-object) ($index i32) ($count i32))
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $value)))
    (then
      (if (ref.test (ref $cons) (local.get $value))
        (then (drop (call $checked-spine-count (local.get $value) (i32.const 3))))
        (else (if (ref.test (ref $vector) (local.get $value))
          (then (drop (call $native-vector-argument-count (ref.cast (ref $vector) (local.get $value))))))))
      (return (local.get $args))))
  #@(local.set $source (ref.cast (ref $objects) (local.get $value)))
  ;; Only the authenticated first instruction of a packet entry receives
  ;; this unexposed snapshot. Consume the transfer before publishing it.
  #@(if (ref.eq (local.get $source) (global.get $native-ingress-transfer))
    (then (global.set $native-ingress-transfer (ref.null $objects)) (return (local.get $args))))
  #@(local.set $count (array.len (local.get $source)))
  ;; Generated method entries may include one extra hidden context operand.
  ;; Keep the same bounded shape admission as private packet validation.
  (wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 65536)) :malformed-form)
  #@(local.set $packet (array.new_default $objects (local.get $count)))
  ;; No checkpoint, callback or user-visible object precedes completion. Copy
  ;; slots only: referenced Lisp objects retain their ordinary shared identity.
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (local.set $item (array.get $objects (local.get $source) (local.get $index)))
    ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $item))) :malformed-form)
    (array.set $objects (local.get $packet) (local.get $index) (local.get $item))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
  #@(extern.convert_any (local.get $packet)))

(define-runtime-function $native-packed-argument (($args (ref $objects)) ($index i32)) (:nullable-object)
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(if (result (ref null eq)) (i32.lt_u (local.get $index) (array.len (local.get $args)))
    (then (array.get $objects (local.get $args) (local.get $index))) (else (ref.null eq))))

;; Representation copies allocate owned packets. No caller spine is modified.
(define-runtime-function $native-prepend-argument (($head :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($source (ref null $objects)) ($data (ref null $objects)) ($index i32) ($count i32))
  #@(local.set $source (ref.cast (ref $objects) (local.get $args)))
  #@(local.set $count (array.len (local.get $source)))
  (wat-fail-when #@(i32.ge_u (local.get $count) (i32.const 65536)) :malformed-form)
  #@(local.set $data (array.new_default $objects (i32.add (local.get $count) (i32.const 1))))
  #@(array.set $objects (local.get $data) (i32.const 0) (local.get $head))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (array.set $objects (local.get $data) (i32.add (local.get $index) (i32.const 1))
      (array.get $objects (local.get $source) (local.get $index)))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
  #@(local.get $data))

(define-runtime-function $native-packet-tail (($args :nullable-object) ($start i32)) (:nullable-object)
  (:locals ($source (ref null $objects)) ($data (ref null $objects)) ($index i32) ($count i32))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $args)))
    (then (call $native-check-private-spine (local.get $args)) (return (call $native-list-tail (local.get $args) (local.get $start)))))
  #@(local.set $source (ref.cast (ref $objects) (local.get $args)))
  #@(local.set $count (array.len (local.get $source)))
  #@(if (i32.gt_u (local.get $start) (local.get $count)) (then (local.set $start (local.get $count))))
  #@(local.set $count (i32.sub (local.get $count) (local.get $start)))
  #@(local.set $data (array.new_default $objects (local.get $count)))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $index) (local.get $count)))
    (array.set $objects (local.get $data) (local.get $index)
      (array.get $objects (local.get $source) (i32.add (local.get $start) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
  #@(local.get $data))

;; Representation adapters used only by sealed portable CL packet kernels.
(define-runtime-function $native-packet-length-cl (($args :nullable-object)) (:nullable-object)
  (:locals ($count :nullable-object))
  #@(local.set $args (call $argument-context-arguments (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $args))
    (then (return (call $int (array.len (ref.cast (ref $objects) (local.get $args)))))))
  ;; Earlier defaults can mutate even duplicate and ignored keyword values.
  #@(if (ref.test (ref $vector) (local.get $args))
    (then (return (call $int (call $native-vector-argument-count (ref.cast (ref $vector) (local.get $args)))))))
  ;; The checked walker already supplies the count. Keep its cycle rejection
  ;; here instead of validating and then traversing the same spine again.
  #@(local.set $count (call $list-length-native (local.get $args)))
  #@(if (ref.is_null (local.get $count))
    (then (call $type-fail-detail (local.get $args) (call $symbol-value ,(clos-library-reference '%proper-list-type))
      (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :circular-list))))
  #@(local.get $count))

(define-runtime-function $native-packet-ref-cl (($args :nullable-object) ($index :nullable-object)) (:nullable-object)
  #@(local.set $args (call $argument-context-arguments (local.get $args)))
  #@(ref.cast (ref null eq) (any.convert_extern
    (call $native-argument (extern.convert_any (local.get $args)) (call $sequence-index (local.get $index))))))

(defun $native-list-tail-cl ()
  (runtime-function-definition '$native-list-tail-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-list-tail-cl 'miricl-runtime:native-list-tail-value))))

(define-runtime-function $native-list-tail (($value :nullable-object) ($index i32)) (:nullable-object)
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(call $native-list-tail-cl (local.get $value) (call $int (local.get $index))))

(defun $native-private-spine-count-cl ()
  (runtime-function-definition '$native-private-spine-count-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-private-spine-count-cl 'miricl-runtime:private-argument-spine-count))))

(define-runtime-function $native-check-private-spine (($value :nullable-object)) ()
  (:locals ($size i64))
  ;; Raw exports can receive a list without ingress, or after a default mutated
  ;; it. Admit a Lisp atomic tail and check every CAR, including skipped slots.
  #@(local.set $size (call $checked-list-length (local.get $value) (i32.const 3)))
  (wat-fail-when #@(i64.eq (local.get $size) (i64.const -1)) :malformed-form)
  ;; Replay a cycle at its original root for the portable TYPE-ERROR datum.
  #@(if (i64.eq (local.get $size) (i64.const -2))
    (then (drop (call $native-private-spine-count-cl (local.get $value) (ref.null eq))))))

(defun $native-rest-argument-cl ()
  (runtime-function-definition '$native-rest-argument-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-rest-argument-cl 'miricl-runtime:rest-argument-values))))

(define-runtime-function $native-rest-argument (($args externref) ($index i32)) (externref)
  (:export-raw "native-rest-argument")
  (:locals ($value :nullable-object) ($result :nullable-object) ($count i32) ($data (ref null $objects)))
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $value))
    (then
      (local.set $data (ref.cast (ref $objects) (local.get $value)))
      (call $native-validate-packet (ref.as_non_null (local.get $data)))
      (local.set $count (array.len (local.get $data)))
      (block $done (loop $copy
        (br_if $done (i32.le_u (local.get $count) (local.get $index)))
        (local.set $count (i32.sub (local.get $count) (i32.const 1)))
        (local.set $result (call $cons (array.get $objects (local.get $data) (local.get $count)) (local.get $result)))
        (br $copy)))
      (return (extern.convert_any (local.get $result)))))
  #@(if (ref.test (ref $vector) (local.get $value))
    (then (drop (call $native-vector-argument-count (ref.cast (ref $vector) (local.get $value)))))
    (else (call $native-check-private-spine (local.get $value))))
  #@(extern.convert_any (call $native-rest-argument-cl (local.get $value) (call $int (local.get $index)))))

(define-runtime-function $native-prepare-dynamic-rest (($args externref) ($index i32)) (externref)
  (:export-raw "native-prepare-dynamic-rest")
  (:locals ($value :nullable-object))
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $value))
    (then
      (call $native-validate-packet (ref.cast (ref $objects) (local.get $value)))
      (return (local.get $args))))
  ;; Materialize other representations at the original binding observation,
  ;; preserving private-tail errors and aliases before later body effects.
  #@(return_call $native-rest-argument (local.get $args) (local.get $index)))

(define-runtime-function $native-dynamic-rest-length (($args externref) ($index i32)) (externref)
  (:export-raw "native-dynamic-rest-length")
  (:locals ($value :nullable-object) ($count i32))
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $value))
    (then
      (call $native-validate-packet (ref.cast (ref $objects) (local.get $value)))
      (local.set $count (array.len (ref.cast (ref $objects) (local.get $value))))
      (return (extern.convert_any (call $int
        (if (result i32) (i32.le_u (local.get $count) (local.get $index))
          (then (i32.const 0)) (else (i32.sub (local.get $count) (local.get $index)))))))))
  #@(return_call $native-length-inline (local.get $args)))

(define-runtime-function $native-arguments-list (($args :nullable-object)) (:nullable-object)
  #@(ref.cast (ref null eq) (any.convert_extern
    (call $native-rest-argument (extern.convert_any (local.get $args)) (i32.const 0)))))

(define-runtime-function $native-positional-suffix
    (($tail :nullable-object) ($index i32) ($prefix i32) ($value :nullable-object)) (:nullable-object i32)
  (:locals ($size i64))
  ;; The bounded prefix has already checked its cells. A cycle reachable from
  ;; that prefix remains reachable from the suffix. This boundary cannot poll.
  #@(local.set $size (call $checked-list-length (local.get $tail) (i32.const 1)))
  #@(if (i64.gt_u (local.get $size) (i64.extend_i32_u (i32.sub (i32.const 2147483647) (local.get $prefix))))
    (then (return (ref.null eq) (i32.const -1))))
  #@(local.set $size (i64.add (local.get $size) (i64.extend_i32_u (local.get $prefix))))
  ;; Presence and arity pass -1. Only a selected suffix cell needs a second
  ;; traversal. Its proven proper path has no callback or scheduler boundary.
  #@(if (i32.and (i32.ge_s (local.get $index) (local.get $prefix))
                 (i32.lt_u (local.get $index) (i32.wrap_i64 (local.get $size))))
    (then (local.set $value (call $native-argument-cl (local.get $tail)
      (call $int (i32.sub (local.get $index) (local.get $prefix)))))))
  #@(local.get $value) #@(i32.wrap_i64 (local.get $size)))

(defconstant +native-positional-prefix+ 16)
;; The captured-result reader handles every short group before its polling loop.
(assert (>= +native-positional-prefix+ 7))

;; Count and select in one bounded observation of the current list. Keep the
;; error path rooted at the original call argument. Nothing survives this call.
(define-runtime-function $native-positional-list
    (($tail :nullable-object) ($index i32)) (:nullable-object i32)
  (:locals ($cell (ref $cons)) ($size i32) ($item :nullable-object) ($value :nullable-object))
  #@(block $other (loop $next
    (if (ref.is_null (local.get $tail)) (then (return (local.get $value) (local.get $size))))
    (if (i32.eq (local.get $size) (i32.const ,+native-positional-prefix+)) (then
      (return_call $native-positional-suffix (local.get $tail) (local.get $index) (local.get $size) (local.get $value))))
    (br_if $other (i32.eqz (ref.test (ref $cons) (local.get $tail))))
    (local.set $cell (ref.cast (ref $cons) (local.get $tail)))
    (local.set $item (struct.get $cons $car (local.get $cell)))
    ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $item))) :malformed-form)
    (if (i32.eq (local.get $size) (local.get $index)) (then (local.set $value (local.get $item))))
    (local.set $tail (struct.get $cons $cdr (local.get $cell)))
    (local.set $size (i32.add (local.get $size) (i32.const 1))) (br $next)))
  ;; Arity and supplied-p ask for the count alone. Only an original vector
  ;; is a vector packet. A dotted vector tail still belongs to the list.
  #@(if (i32.and (i32.eqz (local.get $size)) (i32.lt_s (local.get $index) (i32.const 0)))
    (then (if (ref.test (ref $vector) (local.get $tail))
      (then (return (ref.null eq)
        (call $native-vector-argument-count (ref.cast (ref $vector) (local.get $tail))))))))
  #@(ref.null eq) #@(i32.const -1))

(define-runtime-function $native-argument-present (($args externref) ($index i32)) (externref)
  (:export-raw "native-argument-present")
  (:locals ($value :nullable-object) ($size i32))
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $value))
    (then (return (extern.convert_any (call $bool
      (i32.lt_u (local.get $index) (array.len (ref.cast (ref $objects) (local.get $value)))))))))
  #@(call $native-positional-list (local.get $value) (i32.const -1))
  #@(local.set $size) #@(drop)
  #@(if (i32.ge_s (local.get $size) (i32.const 0)) (then
    (return (extern.convert_any (call $bool (i32.lt_u (local.get $index) (local.get $size)))))))
  #@(call $native-check-private-spine (local.get $value))
  #@(extern.convert_any (call $bool (i32.eqz (ref.is_null (call $native-list-tail (local.get $value) (local.get $index)))))))

(defun $native-argument-cl ()
  (runtime-function-definition '$native-argument-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-argument-cl 'miricl-runtime:argument-value))))

(define-runtime-function $native-argument (($args externref) ($index i32)) (externref)
  (:export-raw "native-argument")
  (:locals ($value :nullable-object) ($selected :nullable-object) ($size i32))
  (wat-fail-when #@(i32.lt_s (local.get $index) (i32.const 0)) :malformed-form)
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(if (ref.test (ref $objects) (local.get $value))
    ;; Read a raw packet without allocating a Lisp vector or boxing the index.
    (then
      (if (i32.ge_u (local.get $index) (array.len (ref.cast (ref $objects) (local.get $value))))
        (then (return (ref.null extern))))
      (local.set $value (array.get $objects (ref.cast (ref $objects) (local.get $value)) (local.get $index))))
    (else
      (call $native-positional-list (local.get $value) (local.get $index))
      (local.set $size)
      (local.set $selected)
      (if (i32.ge_s (local.get $size) (i32.const 0))
        (then (return (extern.convert_any (local.get $selected)))))
      (call $native-check-private-spine (local.get $value))
      (local.set $value (call $native-argument-cl (local.get $value) (call $int (local.get $index))))))
  ;; The container's shape does not establish the shape of its slots.
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
  #@(extern.convert_any (local.get $value)))

(defun $native-check-arguments-cl ()
  (runtime-function-definition '$native-check-arguments-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-check-arguments-cl 'miricl-runtime:private-arguments-valid-p :result :truth))))

(define-runtime-function $native-check-arguments (($args externref) ($count i32) ($maximum i32)) ()
  (:export-raw "native-check-arguments")
  (:locals ($value :nullable-object) ($data (ref null $objects)) ($size i32) ($admitted (ref null $objects)))
  ;; Consume the exact private packet before a failure could run Lisp.
  ;; Only a loader-audited prefix can reach this point with a grant.
  #@(local.set $admitted (global.get $native-arity-transfer))
  #@(global.set $native-arity-transfer (ref.null $objects))
  #@(local.set $value (call $native-checked-object (local.get $args)))
  (wat-fail-when #@(i32.or (i32.lt_s (local.get $count) (i32.const 0))
    (i32.and (i32.ge_s (local.get $maximum) (i32.const 0))
      (i32.lt_s (local.get $maximum) (local.get $count)))) :malformed-form)
  #@(if (ref.test (ref $objects) (local.get $value))
    (then
      (local.set $data (ref.cast (ref $objects) (local.get $value)))
      (if (i32.eqz (ref.eq (local.get $data) (local.get $admitted)))
        (then (call $native-validate-packet (ref.as_non_null (local.get $data)))))
      (local.set $size (array.len (local.get $data))))
    (else
      (call $native-positional-list (local.get $value) (i32.const -1))
      (local.set $size) (drop)
      (if (i32.lt_s (local.get $size) (i32.const 0)) (then
        (call $native-check-private-spine (local.get $value))
        ,(wat-fail-when #@(i32.eqz (call $native-check-arguments-cl
          (local.get $value) (call $int (local.get $count)) (call $int (local.get $maximum)))) :wrong-arity)
        (return)))))
  #@(call $arity-count (local.get $size) (local.get $count)
    (select (i32.const 2147483647) (local.get $maximum) (i32.lt_s (local.get $maximum) (i32.const 0)))))

(define-runtime-function $native-unpack4 (($args externref) ($arity i32))
    (externref externref externref externref)
  (:export-raw "native-unpack4")
  (:locals ($packet (ref $objects)) ($a :nullable-object) ($b :nullable-object)
           ($c :nullable-object) ($d :nullable-object))
  (wat-fail-when #@(i32.gt_u (local.get $arity) (i32.const 4)) :malformed-form)
  ;; Check every supplied slot, even if the worker ignores it. No callback
  ;; or checkpoint separates the snapshot from admission of its last slot.
  #@(block $other (result (ref null any))
    (local.set $packet (br_on_cast_fail $other (ref null any) (ref $objects)
      (any.convert_extern (local.get $args))))
    (br_if $other (ref.null any) (i32.ne (array.len (local.get $packet)) (local.get $arity)))
    (drop)
    (block $done
      ,@(loop for slot in '($a $b $c $d) for i from 0 append
          (list `(br_if $done (i32.eq (local.get $arity) (i32.const ,i)))
                (wat-fail-when #@(i32.eqz (call $lisp-value-p
                  (local.tee ,slot (array.get $objects (local.get $packet) (i32.const ,i)))))
                  :malformed-form))))
    (return (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
            (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d))))
  #@(drop)
  ;; Preserve list checks and full packet validation before arity rejection.
  #@(call $native-check-arguments (local.get $args) (local.get $arity) (local.get $arity))
  (runtime-wat-forms (loop for i below 4 collect
    `(if (result externref) (i32.gt_u (local.get $arity) (i32.const ,i))
       (then (call $native-argument (local.get $args) (i32.const ,i))) (else (ref.null extern))))))

(defun $native-keyword-find-cl ()
  (runtime-function-definition '$native-keyword-find-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-keyword-find-cl 'miricl-runtime:packet-keyword-index))))
(defun $native-check-keywords-cl ()
  (runtime-function-definition '$native-check-keywords-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-check-keywords-cl 'miricl-runtime:check-packet-keywords))))

(define-runtime-function $native-keyword-find (($args externref) ($start i32) ($key externref)) (i32)
  (:locals ($source (ref null any)) ($name (ref null any)) ($actual :nullable-object)
           ($packet (ref $objects)) ($count i32) ($index i32) ($found :nullable-object))
  (wat-fail-when #@(i32.lt_s (local.get $start) (i32.const 0)) :malformed-form)
  #@(local.set $source (any.convert_extern (local.get $args)))
  #@(local.set $name (any.convert_extern (local.get $key)))
  (wat-fail-when #@(i32.eqz (call $native-keyword-symbol-p (local.get $name))) :malformed-form)
  #@(if (ref.test (ref $objects) (local.get $source))
    (then
      (local.set $packet (ref.cast (ref $objects) (local.get $source)))
      (local.set $count (array.len (local.get $packet)))
      ,(wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 65536)) :malformed-form)
      (local.set $index (local.get $start))
      (block $done (loop $pairs
        ;; Zero means absent. A complete pair's absolute value index is positive.
        (br_if $done (i32.ge_u (i32.add (local.get $index) (i32.const 1)) (local.get $count)))
        (local.set $actual (array.get $objects (local.get $packet) (local.get $index)))
        (if (ref.eq (local.get $actual) (ref.cast (ref null eq) (local.get $name)))
          (then (return (i32.add (local.get $index) (i32.const 1)))))
        ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $actual))) :malformed-form)
        (local.set $index (i32.add (local.get $index) (i32.const 2))) (br $pairs)))
      (return (i32.const 0))))
  #@(local.set $found (call $native-keyword-find-cl (call $native-checked-value (local.get $args))
    (call $int (local.get $start)) (ref.cast (ref null eq) (local.get $name))))
  #@(if (result i32) (ref.is_null (local.get $found)) (then (i32.const 0))
    (else (call $natural-count (local.get $found)))))

(define-runtime-function $native-keyword-position (($args externref) ($start i32) ($key externref)) (i32)
  (:export-raw "native-keyword-position")
  (:locals ($index i32))
  #@(local.set $index (call $native-keyword-find (local.get $args) (local.get $start) (local.get $key)))
  ;; A servicing lookup in a shared list/vector cannot authorize its later
  ;; value read. The compiler retains both original observations on that path.
  #@(if (result i32) (i32.and (i32.ne (local.get $index) (i32.const 0))
                          (i32.eqz (ref.test (ref $objects) (any.convert_extern (local.get $args)))))
    (then (i32.const -1)) (else (local.get $index))))

(define-runtime-function $native-keyword-present (($args externref) ($start i32) ($key externref)) (externref)
  (:export-raw "native-keyword-present")
  #@(extern.convert_any (call $bool (call $native-keyword-find (local.get $args) (local.get $start) (local.get $key)))))

(define-runtime-function $native-keyword-argument (($args externref) ($start i32) ($key externref)) (externref)
  (:export-raw "native-keyword-argument")
  (:locals ($index i32))
  #@(local.set $index (call $native-keyword-find (local.get $args) (local.get $start) (local.get $key)))
  #@(if (result externref) (local.get $index)
    (then (call $native-argument (local.get $args) (local.get $index))) (else (ref.null extern))))

(define-runtime-function $native-keyword-symbol-p (($value (ref null any))) (i32)
  ;; A header carrying the symbol tag and the null reference both pass.
  ;; Check the physical type before inspecting the tag.
  #@(if (ref.is_null (local.get $value)) (then (return (i32.const 1))))
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $value))) (then (return (i32.const 0))))
  #@(i32.eq (i32.const 6)
    (i32.and (i32.const 63) (struct.get $obj $tag (ref.cast (ref $obj) (local.get $value))))))

(define-runtime-function $native-keyword-shift (($name (ref null any))) (i32)
  ;; Return the shift for one of eight four-bit buckets. Identity hash bits
  ;; are immutable even on foreign objects with a matching physical layout.
  (:locals ($tag i32))
  #@(if (ref.is_null (local.get $name)) (then (return (i32.const 0))))
  #@(if (ref.test (ref $obj) (local.get $name))
    (then
      (local.set $tag (struct.get $obj $tag (ref.cast (ref $obj) (local.get $name))))
      (if (i32.eq (i32.and (local.get $tag) (i32.const 63)) (i32.const 6))
        (then (return (i32.and (i32.shr_u (local.get $tag) (i32.const 4)) (i32.const 28)))))))
  #@(i32.const -1))

(define-runtime-function $native-keyword-layout (($args externref) ($start i32)) (i32)
  (:export-raw "native-keyword-layout")
  (:locals ($source (ref null any)) ($packet (ref $objects)) ($end i32) ($index i32) ($shift i32) ($layout i32))
  ;; This bounded speculative scan neither resolves literals nor signals.
  ;; The emitted entry supplies its private snapshot. A shared container or
  ;; an unusual name leaves every observation on its checked lookup path.
  #@(local.set $source (any.convert_extern (local.get $args)))
  #@(if (i32.eqz (ref.test (ref $objects) (local.get $source))) (then (return (i32.const -1))))
  #@(local.set $packet (ref.cast (ref $objects) (local.get $source)))
  #@(local.set $end (array.len (local.get $packet)))
  #@(if (i32.or (i32.gt_u (local.get $start) (i32.const 16))
                (i32.gt_u (local.get $end) (i32.add (local.get $start) (i32.const 8))))
    (then (return (i32.const -1))))
  #@(local.set $index (local.get $start))
  #@(block $done (loop $pair
    (br_if $done (i32.ge_u (i32.add (local.get $index) (i32.const 1)) (local.get $end)))
    (local.set $shift (call $native-keyword-shift (array.get $objects (local.get $packet) (local.get $index))))
    (if (i32.lt_s (local.get $shift) (i32.const 0)) (then (return (i32.const -1))))
    ;; Store the first complete pair in each bucket. Offsets 1,3,5,7 keep
    ;; the sign bit clear; zero denotes an empty bucket.
    (if (i32.eqz (i32.and (i32.shr_u (local.get $layout) (local.get $shift)) (i32.const 15)))
      (then (local.set $layout (i32.or (local.get $layout)
        (i32.shl (i32.sub (i32.add (local.get $index) (i32.const 1)) (local.get $start)) (local.get $shift))))))
    (local.set $index (i32.add (local.get $index) (i32.const 2))) (br $pair)))
  #@(local.get $layout))

(define-runtime-function $native-keyword-lookup
    (($args externref) ($start i32) ($key externref) ($layout i32) ($present i32)) (externref)
  (:export-raw "native-keyword-lookup")
  (:locals ($source (ref null any)) ($packet (ref $objects)) ($name (ref null any))
           ($shift i32) ($offset i32) ($index i32))
  #@(block $fallback
    (br_if $fallback (i32.lt_s (local.get $layout) (i32.const 0)))
    (local.set $source (any.convert_extern (local.get $args)))
    (br_if $fallback (i32.eqz (ref.test (ref $objects) (local.get $source))))
    (local.set $packet (ref.cast (ref $objects) (local.get $source)))
    (br_if $fallback (i32.or (i32.gt_u (local.get $start) (i32.const 16))
      (i32.gt_u (array.len (local.get $packet)) (i32.add (local.get $start) (i32.const 8)))))
    (local.set $name (any.convert_extern (local.get $key)))
    (local.set $shift (call $native-keyword-shift (local.get $name)))
    (br_if $fallback (i32.lt_s (local.get $shift) (i32.const 0)))
    (local.set $offset (i32.and (i32.shr_u (local.get $layout) (local.get $shift)) (i32.const 15)))
    (if (i32.eqz (local.get $offset)) (then (return (ref.null extern))))
    (local.set $index (i32.add (local.get $start) (local.get $offset)))
    (br_if $fallback (i32.ge_u (local.get $index) (array.len (local.get $packet))))
    (br_if $fallback (i32.eqz (ref.eq (ref.cast (ref null eq) (local.get $name))
      (array.get $objects (local.get $packet) (i32.sub (local.get $index) (i32.const 1))))))
    (if (local.get $present) (then (return (extern.convert_any (call $bool (i32.const 1))))))
    (return (extern.convert_any (call $checked-vector-value
      (array.get $objects (local.get $packet) (local.get $index))))))
  #@(if (local.get $present)
    (then (return_call $native-keyword-present (local.get $args) (local.get $start) (local.get $key))))
  #@(return_call $native-keyword-argument (local.get $args) (local.get $start) (local.get $key)))

(define-runtime-function $native-keyword-names-tail (($names :nullable-object)) (:nullable-object)
  (:locals ($scan :nullable-object) ($cell (ref $cons)) ($budget i32))
  ;; Return the first unchecked tail. A malformed prefix requires the checked
  ;; path from the root so whole-list validation still precedes symbol errors.
  #@(local.set $scan (local.get $names))
  #@(local.set $budget (i32.const 8))
  #@(block $miss
    (loop $next
      (if (ref.is_null (local.get $scan)) (then (return (ref.null eq))))
      (if (i32.eqz (local.get $budget)) (then (return (local.get $scan))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $cell (ref.cast (ref $cons) (local.get $scan)))
      (br_if $miss (i32.eqz (call $native-keyword-symbol-p (struct.get $cons $car (local.get $cell)))))
      (local.set $scan (struct.get $cons $cdr (local.get $cell)))
      (local.set $budget (i32.sub (local.get $budget) (i32.const 1)))
      (br $next)))
  #@(local.get $names))

(define-runtime-function $native-short-keyword-names-p
    (($names :nullable-object) ($first :nullable-object) ($second :nullable-object)
     ($pending i32) ($packet (ref null $objects)) ($start i32)) (i32)
  (:locals ($cell (ref $cons)) ($name :nullable-object) ($budget i32) ($bits i32) ($bit i32))
  ;; PENDING has one bit per actual pair still needing a descriptor match.
  ;; The first two names can come from fixed arguments. Higher bits
  ;; refer to checked packet slots. Validate the entire spine even after
  ;; every pair has matched or allowance has removed the membership check.
  #@(local.set $budget (i32.const 8))
  #@(loop $next
    (if (ref.is_null (local.get $names)) (then (return (i32.eqz (local.get $pending)))))
    (if (i32.eqz (local.get $budget)) (then (return (i32.const 0))))
    (if (i32.eqz (ref.test (ref $cons) (local.get $names))) (then (return (i32.const 0))))
    (local.set $cell (ref.cast (ref $cons) (local.get $names)))
    (local.set $name (struct.get $cons $car (local.get $cell)))
    (if (i32.eqz (call $native-keyword-symbol-p (local.get $name))) (then (return (i32.const 0))))
    (if (local.get $pending) (then
      (if (ref.eq (local.get $name) (local.get $first))
        (then (local.set $pending (i32.and (local.get $pending) (i32.const -2)))))
      (if (ref.eq (local.get $name) (local.get $second))
        (then (local.set $pending (i32.and (local.get $pending) (i32.const -3)))))
      (local.set $bits (i32.and (local.get $pending) (i32.const -4)))
      (if (local.get $bits) (then (loop $pairs
        (local.set $bit (i32.and (local.get $bits) (i32.sub (i32.const 0) (local.get $bits))))
        (if (ref.eq (local.get $name) (array.get $objects (local.get $packet)
              (i32.add (local.get $start) (i32.shl (i32.ctz (local.get $bits)) (i32.const 1)))))
          (then (local.set $pending (i32.xor (local.get $pending) (local.get $bit)))))
        (local.set $bits (i32.xor (local.get $bits) (local.get $bit)))
        (br_if $pairs (local.get $bits)))))))
    (local.set $names (struct.get $cons $cdr (local.get $cell)))
    (local.set $budget (i32.sub (local.get $budget) (i32.const 1))) (br $next))
  #@(unreachable))

;; Count only ordinary names as pending. The leftmost :ALLOW-OTHER-KEYS
;; can remove the membership requirement, including for earlier pairs.
(defun native-keyword-pending-wat (name value bit)
  `(if (ref.eq (local.get ,name) (local.get $allow-key))
     (then (if (i32.eqz (local.get $seen)) (then
       (local.set $seen (i32.const 1))
       (local.set $allow (i32.or (local.get $allow) (i32.eqz (ref.is_null (local.get ,value))))))))
     (else (local.set $pending (i32.or (local.get $pending) ,bit)))))

(define-runtime-function $native-short-keyword-pairs-p
    (($packet (ref $objects)) ($start i32) ($count i32) ($names :nullable-object) ($allow i32)) (i32)
  (:locals ($allow-key :nullable-object) ($name :nullable-object) ($value :nullable-object) ($first :nullable-object)
           ($second :nullable-object) ($index i32) ($bit i32) ($pending i32) ($seen i32))
  #@(if (i32.ge_u (local.get $start) (local.get $count)) (then
    (return_call $native-short-keyword-names-p (local.get $names) (ref.null eq) (ref.null eq) (i32.const 0)
      (ref.null $objects) (i32.const 0))))
  #@(if (i32.or (i32.gt_u (i32.sub (local.get $count) (local.get $start)) (i32.const 8))
                (i32.and (i32.sub (local.get $count) (local.get $start)) (i32.const 1)))
    (then (return (i32.const 0))))
  #@(local.set $allow-key (call $symbol (i32.const ,(runtime-symbol-id :allow-other-keys))))
  #@(local.set $index (local.get $start))
  #@(local.set $first (array.get $objects (local.get $packet) (local.get $index)))
  #@(if (i32.gt_u (i32.sub (local.get $count) (local.get $start)) (i32.const 2))
    (then (local.set $second (array.get $objects (local.get $packet) (i32.add (local.get $index) (i32.const 2))))))
  #@(local.set $bit (i32.const 1))
  #@(loop $pairs
    (local.set $name (array.get $objects (local.get $packet) (local.get $index)))
    (local.set $value (array.get $objects (local.get $packet) (i32.add (local.get $index) (i32.const 1))))
    (if (i32.eqz (i32.and (call $native-keyword-symbol-p (local.get $name)) (call $lisp-value-p (local.get $value))))
      (then (return (i32.const 0))))
    ,(native-keyword-pending-wat '$name '$value '(local.get $bit))
    (local.set $bit (i32.shl (local.get $bit) (i32.const 1)))
    (local.set $index (i32.add (local.get $index) (i32.const 2)))
    (br_if $pairs (i32.lt_u (local.get $index) (local.get $count))))
  #@(return_call $native-short-keyword-names-p (local.get $names) (local.get $first) (local.get $second)
    (select (i32.const 0) (local.get $pending) (local.get $allow)) (local.get $packet) (local.get $start)))

(define-runtime-function $native-check-keywords (($args externref) ($start i32) ($keys externref) ($allow i32)) ()
  (:export-raw "native-check-keywords")
  (:locals ($names :nullable-object) ($scan :nullable-object) ($value :nullable-object)
           ($packet-object :nullable-object) ($packet (ref $objects))
           ($short i32) ($count i32) ($index i32))
  (wat-fail-when #@(i32.lt_s (local.get $start) (i32.const 0)) :malformed-form)
  #@(local.set $names (call $native-checked-value (local.get $keys)))
  ;; Try the complete bounded decision without signaling. The checked
  ;; fallback diagnoses the descriptor before a malformed argument packet.
  #@(if (ref.test (ref $objects) (any.convert_extern (local.get $args))) (then
    (local.set $packet (ref.cast (ref $objects) (any.convert_extern (local.get $args))))
    (local.set $count (array.len (local.get $packet)))
    (if (i32.le_u (local.get $count) (i32.const 65536)) (then
      (if (call $native-short-keyword-pairs-p (local.get $packet) (local.get $start) (local.get $count)
            (local.get $names) (local.get $allow)) (then (return)))))))
  #@(local.set $scan (call $native-keyword-names-tail (local.get $names)))
  #@(local.set $short (ref.is_null (local.get $scan)))
  #@(if (i32.eqz (local.get $short))
    (then
      (if (i64.lt_s (call $checked-list-length (local.get $scan) (i32.const 1))
                    (i64.const 0))
        (then (call $type-fail (local.get $names) (call $symbol-value ,(clos-library-reference '%proper-list-type))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (block $done (loop $keys
        (br_if $done (ref.is_null (local.get $scan)))
        ,(wat-fail-when #@(i32.eqz (call $symbolp (call $car (local.get $scan)))) :malformed-form)
        (local.set $scan (call $cdr (local.get $scan))) (br $keys)))))
  #@(local.set $value (call $native-checked-object (local.get $args)))
  #@(local.set $packet-object (call $argument-context-arguments (local.get $value)))
  #@(if (ref.test (ref $objects) (local.get $packet-object))
    (then
      (local.set $packet (ref.cast (ref $objects) (local.get $packet-object)))
      (local.set $count (array.len (local.get $packet)))
      ,(wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 65536)) :malformed-form)
      (if (i32.ge_u (local.get $start) (local.get $count)) (then (return)))
      ;; The Lisp fallback accesses only the values it needs for acceptance.
      ;; Still reject hidden non-Lisp slots at the raw boundary, including
      ;; duplicate keys and ignored allowance values.
      (local.set $index (local.get $start))
      (block $done (loop $slots
        (br_if $done (i32.eq (local.get $index) (local.get $count)))
        ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (array.get $objects (local.get $packet) (local.get $index)))) :malformed-form)
        (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $slots)))
      ;; Keep the established one-pair acceptance for a wide descriptor.
      (if (i32.and (i32.eqz (local.get $short))
                   (i32.eq (i32.sub (local.get $count) (local.get $start)) (i32.const 2)))
        (then
          (if (call $keyword-single-pair-valid-p (array.get $objects (local.get $packet) (local.get $start))
                (local.get $names) (local.get $allow))
            (then (return)))))))
  #@(drop (call $keyword-result (call $native-check-keywords-cl (local.get $value)
    (call $int (local.get $start)) (local.get $names) (call $bool (local.get $allow))))))

(define-runtime-function $native-check-apply-arguments (($args externref) ($count i32)) ()
  (:export-raw "native-check-apply-arguments")
  #@(drop (call $check-apply-arguments (call $native-checked-value (local.get $args)) (local.get $count))))

(define-runtime-function $native-scalar-match
    (($name (ref null any)) ($key externref) ($value externref) ($pair i32) ($present i32)) (externref)
  (:locals ($actual :nullable-object) ($argument :nullable-object))
  (wat-fail-when #@(i32.eqz (call $native-keyword-symbol-p (local.get $name))) :malformed-form)
  (wat-fail-when #@(i32.gt_u (i32.or (local.get $pair) (local.get $present)) (i32.const 1)) :malformed-form)
  #@(local.set $actual (call $native-checked-value (local.get $key)))
  #@(local.set $argument (call $native-checked-value (local.get $value)))
  #@(if (i32.and (local.get $pair) (ref.eq (ref.cast (ref null eq) (local.get $name)) (local.get $actual)))
    (then (if (local.get $present) (then (return (extern.convert_any (call $bool (i32.const 1))))))
      (return (extern.convert_any (local.get $argument)))))
  #@(ref.null extern))

(define-runtime-function $native-scalar-key-lookup
    (($expected externref) ($key externref) ($value externref) ($pair i32) ($present i32)) (externref)
  (:export-raw "native-scalar-key-lookup")
  #@(return_call $native-scalar-match (any.convert_extern (local.get $expected))
    (local.get $key) (local.get $value) (local.get $pair) (local.get $present)))

(define-runtime-function $native-scalar-check-key
    (($keys externref) ($allow i32) ($pair i32) ($key externref) ($value externref)) ()
  (:export-raw "native-scalar-check-key")
  (:locals ($names :nullable-object) ($actual :nullable-object) ($argument :nullable-object) ($pending i32))
  #@(local.set $names (call $native-checked-value (local.get $keys)))
  (wat-fail-when #@(i32.gt_u (i32.or (local.get $pair) (local.get $allow)) (i32.const 1)) :malformed-form)
  #@(local.set $actual (call $native-checked-value (local.get $key)))
  #@(local.set $argument (call $native-checked-value (local.get $value)))
  ;; Check the current descriptor even when the caller supplied no key.
  #@(block $fallback
    (if (local.get $pair) (then
      (br_if $fallback (i32.eqz (call $native-keyword-symbol-p (local.get $actual))))
      (if (i32.eqz (local.get $allow)) (then
        (local.set $pending (i32.eqz (ref.eq (local.get $actual)
          (call $symbol (i32.const ,(runtime-symbol-id :allow-other-keys))))))))))
    (if (call $native-short-keyword-names-p (local.get $names) (local.get $actual) (ref.null eq)
          (local.get $pending) (ref.null $objects) (i32.const 0))
      (then (return))))
  #@(return_call $native-check-keywords
    (extern.convert_any (if (result (ref $objects)) (local.get $pair)
      (then (array.new_fixed $objects 2 (local.get $actual) (local.get $argument)))
      (else (array.new_fixed $objects 0))))
    (i32.const 0) (local.get $keys) (local.get $allow)))

(define-runtime-function $native-check-apply-list (($args externref)) ()
  (:export-raw "native-check-apply-list")
  #@(drop (call $checked-apply-tail (call $native-checked-value (local.get $args)))))

(defun native-variable-root-wat ()
  ;; A binding context is itself the new head. Its inherited variables
  ;; field holds the parent. Plain snapshots point at the current head.
  '(if (result (ref null eq)) (ref.test (ref $bound-context) (local.get $context))
    (then (local.get $context))
    (else (struct.get $native-context $variables (local.get $context)))))

(define-runtime-function $native-environment () (externref)
  (:export-raw "native-environment")
  (:locals ($context (ref null $native-context)))
  #@(local.set $context (global.get $native-environment-cache))
  #@(if (i32.eqz (ref.is_null (local.get $context)))
    (then (return (extern.convert_any (local.get $context)))))
  #@(local.set $context (struct.new $native-context (global.get $dynamic-variables)
    (global.get $dynamic-package) (global.get $targets)))
  #@(global.set $native-environment-cache (local.get $context))
  #@(extern.convert_any (local.get $context)))

(define-runtime-function $native-restore-environment (($environment externref)) ()
  (:export-raw "native-restore-environment")
  (:locals ($context (ref $native-context)))
  #@(local.set $context ,(native-context '(local.get $environment)))
  ;; Every other writer of these roots clears the active context. A
  ;; checked hit identifies the current roots even after a suspension.
  #@(if (ref.eq (local.get $context) (global.get $native-environment-cache))
    (then (return)))
  (let ((*wat-global-set-hook* nil))
    (runtime-wat-sequence
      #@(global.set $cached-dynamic-scope (ref.null $objects))
      #@(global.set $dynamic-variables ,(native-variable-root-wat))
      #@(global.set $dynamic-package (struct.get $native-context $packages (local.get $context)))
      #@(global.set $targets (struct.get $native-context $targets (local.get $context)))))
  #@(global.set $native-environment-cache (local.get $context)))

(define-runtime-function $native-bind
    (($environment externref) ($name externref) ($external externref)) (externref)
  (:export-raw "native-bind")
  (:locals ($context (ref null $native-context)) ($x :nullable-object) ($value :nullable-object)
           ($symbol (ref $obj)) ($id i32) ($global-binding :nullable-object)
           ($variables :nullable-object) ($packages :nullable-object))
  #@(if (i32.eqz (ref.eq ,(native-context '(local.get $environment)) (global.get $native-environment-cache)))
    (then (call $native-restore-environment (local.get $environment))))
  #@(local.set $x (call $native-checked-value (local.get $name)))
  #@(call $require-symbol (local.get $x))
  (symbol-global-constant-wat (wat-fail :malformed-form))
  #@(local.set $value (call $native-checked-value (local.get $external)))
  ;; The binder always introduces a dynamic location, including a lexical
  ;; SPECIAL on a symbol with no global proclamation. Package operations
  ;; also share their mutable cell with the dedicated package stack.
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
    (then
      (drop (call $require-package (local.get $value)))
      (local.set $variables (call $bind (global.get $dynamic-variables) (local.get $x) (local.get $value)))
      (local.set $packages (call $cons (struct.get $obj $a (ref.cast (ref $obj) (call $car (local.get $variables))))
        (global.get $dynamic-package)))
      (local.set $context (struct.new $native-context (local.get $variables) (local.get $packages) (global.get $targets)))
      (global.set $dynamic-variables (local.get $variables))
      (global.set $dynamic-package (local.get $packages)))
    (else
      (local.set $context (struct.new $bound-context (global.get $dynamic-variables)
        (global.get $dynamic-package) (global.get $targets) (local.get $id) (i32.const 0) (local.get $value)))
      (global.set $dynamic-variables (local.get $context))))
  #@(global.set $native-environment-cache (local.get $context))
  #@(extern.convert_any (local.get $context)))

(define-runtime-function $native-global-read (($name externref)) (externref)
  (:export-raw "native-global-read")
  #@(extern.convert_any (call $symbol-value ,(native-object '(local.get $name)))))

(define-runtime-function $native-global-write
    (($name externref) ($value externref)) (externref)
  (:export-raw "native-global-write")
  #@(extern.convert_any (call $set-symbol-value ,(native-object '(local.get $name)) ,(native-object '(local.get $value)))))

(define-runtime-function $native-scalar-literal-lookup
    (($owner externref) ($index i32) ($key externref) ($value externref) ($pair i32) ($present i32)) (externref)
  (:export-raw "native-scalar-literal-lookup")
  #@(call $native-literal-slot (local.get $owner) (local.get $index))
  #@(local.get $key) #@(local.get $value) #@(local.get $pair) #@(local.get $present)
  #@(return_call $native-scalar-match))

(define-runtime-function $native-literal-symbol-read (($owner externref) ($index i32)) (externref)
  (:export-raw "native-literal-symbol-read")
  #@(call $native-literal-slot (local.get $owner) (local.get $index))
  #@(call $symbol-value)
  #@(extern.convert_any))

(define-runtime-function $native-literal-standard-function (($owner externref) ($index i32)) (externref)
  (:export-raw "native-literal-standard-function")
  #@(call $native-literal-slot (local.get $owner) (local.get $index))
  #@(call $standard-function-reference)
  #@(extern.convert_any))

(define-runtime-function $native-literal-symbol-write (($owner externref) ($index i32) ($external externref)) (externref)
  (:export-raw "native-literal-symbol-write")
  (:locals ($name :nullable-object))
  #@(call $native-literal-slot (local.get $owner) (local.get $index))
  #@(local.set $name)
  ;; On failed RHS ingress, preserve rejection of a malformed earlier slot.
  #@(if (i32.eqz (call $lisp-value-p (any.convert_extern (local.get $external))))
    (then (drop (call $checked-vector-value (local.get $name))) ,(wat-fail :malformed-form)))
  #@(extern.convert_any (call $set-symbol-value (local.get $name) ,(native-object '(local.get $external)))))

(define-runtime-function $native-function-reference (($name externref)) (externref)
  (:export-raw "native-function-reference")
  (:locals ($object (ref null any)))
  #@(local.set $object (any.convert_extern (local.get $name)))
  (wat-fail-when #@(i32.eqz (ref.test (ref null eq) (local.get $object))) :malformed-form)
  #@(extern.convert_any (call $fdefinition (ref.cast (ref null eq) (local.get $object)))))

(define-runtime-function $native-standard-function-reference (($name externref)) (externref)
  (:export-raw "native-standard-function-reference")
  #@(extern.convert_any (call $standard-function-reference
    (call $native-checked-designator (local.get $name)))))

(defun native-literal-function-wat ()
  #@(block $resolved (result (ref null eq))
    (local.set $literal (call $native-literal-slot (local.get $owner) (local.get $index)))
    (drop
      (block $other-name (result (ref null eq))
        (local.set $symbol
          (br_on_cast_fail $other-name (ref null eq) (ref $obj) (local.get $literal)))
        (if (i32.eq (i32.and (struct.get $obj $tag (local.get $symbol)) (i32.const 63)) (i32.const 6))
          (then
            (br_on_non_null $resolved
              (call $symbol-index-get (global.get $function-bindings)
                (struct.get $obj $n (local.get $symbol))))))
        (local.get $literal)))
    (if (ref.test (ref $cons) (local.get $literal))
      (then (br_on_non_null $resolved (call $setf-name-binding (local.get $literal)))))
    (call $fdefinition (call $checked-vector-value (local.get $literal)))))

(define-runtime-function $native-literal-function (($owner externref) ($index i32)) (externref)
  (:export-raw "native-literal-function")
  (:locals ($literal :nullable-object) ($symbol (ref $obj)))
  #@(extern.convert_any ,(wat-fragment (native-literal-function-wat))))

(define-runtime-function $native-entry-valid (($entry funcref) ($direct i32)) (i32)
  (:export-raw "native-entry-valid")
  #@(if (i32.eq (local.get $direct) (i32.const 4))
    (then (return (ref.test (ref $native-scalar-entry) (local.get $entry)))))
  #@(if (result i32) (i32.eqz (local.get $direct))
    (then (ref.test (ref $native-entry) (local.get $entry)))
    (else (i32.or
      (i32.and (local.get $direct) (ref.test (ref $native-direct-entry) (local.get $entry)))
      (i32.and (i32.shr_u (local.get $direct) (i32.const 1))
        (ref.test (ref $native-wide-entry) (local.get $entry)))))))

(define-runtime-function $native-narrow-entry (($fn (ref $native-function)) ($code (ref $native-direct-code))) ((ref $native-direct-entry))
  (:locals ($entry (ref func)))
  #@(if (ref.test (ref $native-arity-code) (local.get $code))
    (then
      ,(wat-fail-when #@(f64.ne (struct.get $obj $f (local.get $code))
        (struct.get $obj $f (local.get $fn))) :malformed-form)
      (return (struct.get $native-arity-code $entry (ref.cast (ref $native-arity-code) (local.get $code))))))
  #@(local.set $entry (struct.get $native-direct-code $entry (local.get $code)))
  #@(block $narrow (result (ref $native-direct-entry))
    (br_on_cast $narrow (ref func) (ref $native-direct-entry) (local.get $entry))
    drop
    ,(wat-fail :malformed-form) unreachable))

(define-runtime-function $native-module-error (($message externref)) (externref)
  (:export-raw "native-module-error")
  #@(drop (call $apply
    (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'error)) (i32.const 0))
    (call $cons ,(wat-text-literal "~A")
      (call $cons ,(native-object '(local.get $message)) (ref.null eq)))))
  #@(unreachable))

(define-runtime-function $native-cons (($a externref) ($b externref)) (externref)
  (:export-raw "native-cons")
  #@(extern.convert_any (call $cons ,(native-object '(local.get $a)) ,(native-object '(local.get $b)))))

(define-runtime-function $native-cons2 (($a externref) ($b externref) ($tail externref)) (externref)
  (:export-raw "native-cons2")
  #@(extern.convert_any (call $cons2 ,(native-object '(local.get $a))
    ,(native-object '(local.get $b)) ,(native-object '(local.get $tail)))))

(define-runtime-function $native-list2 (($a externref) ($b externref)) (externref)
  (:export-raw "native-list2")
  #@(extern.convert_any (call $cons2 ,(native-object '(local.get $a))
    ,(native-object '(local.get $b)) (ref.null eq))))

(define-runtime-function $native-cell (($value externref)) (externref)
  (:export-raw "native-cell")
  #@(extern.convert_any (call $make-cell (i32.const 0) (call $native-checked-value (local.get $value)))))

(define-runtime-function $native-cell-read (($cell externref)) (externref)
  (:export-raw "native-cell-read")
  #@(extern.convert_any (array.get $vector (call $require-cell (any.convert_extern (local.get $cell))) (i32.const 1))))

(define-runtime-function $native-primary (($values externref)) (externref)
  (:export-raw "native-primary")
  ;; Value packets and checked CAR calls share this read.
  #@(extern.convert_any (call $car ,(native-object '(local.get $values)))))

(define-runtime-function $native-cell-write (($cell externref) ($value externref)) (externref)
  (:export-raw "native-cell-write")
  #@(extern.convert_any (call $write-bound-cell (call $require-cell (any.convert_extern (local.get $cell)))
    (any.convert_extern (local.get $value)))))

(define-runtime-function $native-block-enter (($environment externref)) (externref)
  (:export-raw "native-block-enter")
  (:locals ($context (ref $native-context)) ($target :nullable-object))
  #@(call $native-restore-environment (local.get $environment))
  #@(local.set $context ,(native-context '(local.get $environment)))
  ;; A regular Lisp object can travel through the existing closure capture
  ;; vector. Keep the environment fields here without boxing all native contexts.
  #@(local.set $target (call $node (i32.const 21) (i32.const 0)
    (global.get $dynamic-variables)
    (struct.get $native-context $packages (local.get $context)) (ref.null eq)))
  #@(global.set $targets (call $cons (local.get $target) (global.get $targets)))
  #@(struct.set $obj $c (ref.cast (ref $obj) (local.get $target)) (global.get $targets))
  #@(extern.convert_any (local.get $target)))

(define-runtime-function $native-block-environment (($token externref)) (externref)
  (:export-raw "native-block-environment")
  (:locals ($target :nullable-object))
  #@(local.set $target ,(native-object '(local.get $token)))
  #@(extern.convert_any (struct.new $native-context (struct.get $obj $a (ref.cast (ref $obj) (local.get $target)))
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $target))) (struct.get $obj $c (ref.cast (ref $obj) (local.get $target))))))

(define-runtime-function $native-block-return
    (($token externref) ($values externref)) ()
  (:export-raw "native-block-return")
  (:locals ($target :nullable-object))
  #@(local.set $target ,(native-object '(local.get $token)))
  (wat-fail-when #@(i32.ne (call $tag (local.get $target)) (i32.const 21)) :control-error :invalid-transfer)
  ;; Source TAGBODY entries retain the resume spine and their shared owner.
  ;; HIR closures can capture these tokens while their enclosing source frame
  ;; is still active; use its ordinary transfer packet and cleanup machinery.
  #@(if (i32.eq (call $value-n (local.get $target)) (i32.const 1))
    (then
      ,(wat-fail-when #@(i32.eqz (call $member-eq
        (struct.get $obj $c (ref.cast (ref $obj) (local.get $target))) (global.get $targets)))
          :control-error :expired-tag #@(struct.get $obj $a (ref.cast (ref $obj) (local.get $target))))
      (call $transfer-to (struct.get $obj $c (ref.cast (ref $obj) (local.get $target))) (local.get $target))
      (unreachable)))
  (wat-fail-when #@(i32.eqz (call $member-eq (local.get $target) (global.get $targets))) :control-error :expired-target)
  #@(call $transfer-to (local.get $target) ,(native-object '(local.get $values))))

(define-runtime-function $native-block-match (($token externref)) (i32)
  (:export-raw "native-block-match")
  #@(if (ref.is_null (local.get $token)) (then (return (i32.const 0))))
  #@(ref.eq (global.get $transfer-target) ,(native-object '(local.get $token))))

(define-runtime-function $native-block-values () (externref)
  (:export-raw "native-block-values")
  #@(global.set $error (i32.const 0))
  #@(call $clear-values)
  #@(extern.convert_any (global.get $transfer-values)))

;; A straight-line protected body can stay in its caller. Keep the ordinary
;; dynamic chain for THROW from arbitrary callees and for debugger queries.
;; Save all roots before publication, including handlers temporarily hidden
;; while a condition is signalled. No service between publication and TRY.
(define-runtime-function $native-catch-enter (($environment externref) ($tag externref)) (externref)
  (:export-raw "native-catch-enter")
  (:locals ($target :nullable-object) ($snapshot (ref $objects)))
  #@(call $native-restore-environment (local.get $environment))
  #@(local.set $snapshot (block $ready (result (ref $objects))
    (br_on_non_null $ready (global.get $cached-dynamic-scope))
    (call $capture-dynamic-scope)))
  #@(local.set $target (call $node (i32.const 21) (global.get $backtrace-depth)
    (call $native-checked-value (local.get $tag)) (local.get $snapshot) (ref.null eq)))
  #@(global.set $catches (call $cons (local.get $target) (global.get $catches)))
  #@(extern.convert_any (local.get $target)))

(define-runtime-function $native-catch-leave
    (($token externref) ($values externref) ($thrown i32)) (externref)
  (:export-raw "native-catch-leave")
  (:locals ($target (ref $obj)) ($snapshot :nullable-object))
  (wat-fail-when #@(i32.eqz (ref.test (ref $obj) (any.convert_extern (local.get $token)))) :malformed-form)
  #@(local.set $target (ref.cast (ref $obj) (any.convert_extern (local.get $token))))
  (wat-fail-when #@(i32.eqz (ref.eq (local.get $target) (call $car (global.get $catches)))) :malformed-form)
  #@(local.set $snapshot (struct.get $obj $b (local.get $target)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $objects) (local.get $snapshot))) :malformed-form)
  #@(call $restore-dynamic-scope (ref.cast (ref $objects) (local.get $snapshot)))
  ;; The transfer register can retain the target after this extent ends.
  #@(struct.set $obj $b (local.get $target) (ref.null eq))
  #@(if (local.get $thrown)
    (then
      (if (i32.eqz (ref.eq (global.get $transfer-target) (local.get $target))) (then (throw $transfer)))
      (return_call $native-block-values)))
  #@(call $clear-values)
  #@(local.get $values))

;; General dynamic-control paths keep exception plumbing out of complex bodies.
(define-runtime-function $control-result (($primary :nullable-object) ($scalar i32)) (:nullable-object)
  #@(if (i32.eqz (local.get $scalar)) (then (return_call $value-list (local.get $primary))))
  ;; A foreign module can supply an immutable array with invalid slots.
  ;; Check even the discarded components, without building a values list.
  #@(if (ref.test (ref $secondary-values) (global.get $extra-values))
    (then (call $capture-value-cursor) (drop) (drop) (drop) (drop)))
  #@(if (result (ref null eq)) (global.get $value-count)
    (then (local.get $primary)) (else (ref.null eq))))

(define-runtime-function $control-environment (($environment externref)) ()
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-context) (any.convert_extern (local.get $environment))))
    :malformed-form)
  #@(call $native-restore-environment (local.get $environment)))

(define-runtime-function $control-restarts (($scan :nullable-object)) (:nullable-object)
  ;; Association tests only need identity membership. Own the spine
  ;; across condition creation, callbacks and the protected body.
  (:locals ($result :nullable-object) ($restart :nullable-object))
  #@(call $check-apply-list (local.get $scan))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
    (local.set $restart (call $car (local.get $scan)))
    ,(wat-fail-when #@(i32.ne (call $tag (local.get $restart)) (i32.const 19)) :expected-designator)
    (local.set $result (call $cons (local.get $restart) (local.get $result)))
    (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  #@(local.get $result))

(define-runtime-function $native-control
    (($environment externref) ($mode i32) ($thunk externref) ($data externref) ($no-error externref)) (externref)
  (:export-raw "native-control")
  (:locals ($handlers :nullable-object) ($catches :nullable-object) ($target :nullable-object)
           ($scan :nullable-object) ($cluster :nullable-object) ($type :nullable-object)
           ($function :nullable-object) ($values :nullable-object) ($saved-target :nullable-object)
           ($saved-function :nullable-object) ($condition :nullable-object) ($error-code i32) ($symbol i32)
           ($restarts :nullable-object) ($associations :nullable-object) ($new :nullable-object) ($options :nullable-object)
           ($binding :nullable-object) ($thrown i32) ($scalar i32) ($count i64)
           ($body :nullable-object) ($normal :nullable-object) ($payload :nullable-object)
           ($variables :nullable-object) ($packages :nullable-object))
  (wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 15)) :malformed-form)
  #@(local.set $scalar (i32.ge_u (local.get $mode) (i32.const 8)))
  #@(local.set $mode (i32.and (local.get $mode) (i32.const 7)))
  #@(local.set $body (call $native-checked-designator (local.get $thunk)))
  #@(local.set $normal (call $native-checked-designator (local.get $no-error)))
  #@(local.set $payload (call $native-checked-value (local.get $data)))
  #@(if (i32.and (i32.ne (local.get $mode) (i32.const 0)) (i32.ne (local.get $mode) (i32.const 3)))
    (then
      (local.set $count (call $checked-spine-count (local.get $payload) (i32.const 1)))
      ,(wat-fail-when #@(if (result i32) (i32.ge_u (local.get $mode) (i32.const 6))
        (then (i64.ne (local.get $count) (i64.const 2)))
        (else (i32.wrap_i64 (i64.rem_u (local.get $count)
          (select (i64.const 2) (i64.const 3) (i32.lt_u (local.get $mode) (i32.const 3))))))) :malformed-form)))
  #@(call $control-environment (local.get $environment))
  #@(local.set $handlers (global.get $handlers)) #@(local.set $catches (global.get $catches))
  #@(local.set $restarts (global.get $restarts)) #@(local.set $associations (global.get $restart-associations))
  #@(if (i32.eqz (local.get $mode))
    (then
      (local.set $target (call $node (i32.const 21) (global.get $backtrace-depth)
        (local.get $payload) (ref.null eq) (ref.null eq)))
      (global.set $catches (call $cons (local.get $target) (local.get $catches))))
    (else (if (i32.le_u (local.get $mode) (i32.const 2))
      (then
        (if (i32.eq (local.get $mode) (i32.const 2))
          (then (local.set $target (call $node (i32.const 21) (i32.const 0)
            (ref.null eq) (ref.null eq) (ref.null eq)))))
        (local.set $scan (local.get $payload))
        (block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
          (local.set $type (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
          (local.set $function (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
          (local.set $cluster (call $cons (call $node (i32.const 20)
            (i32.eq (local.get $mode) (i32.const 2)) (local.get $type) (local.get $function) (local.get $target))
            (local.get $cluster))) (br $next)))
        (global.set $handlers (call $cons (call $reverse-onto (local.get $cluster) (ref.null eq) (i32.const 0))
          (local.get $handlers)))))))
  #@(if (i32.and (i32.ge_u (local.get $mode) (i32.const 4)) (i32.le_u (local.get $mode) (i32.const 5)))
    (then
      (if (i32.eq (local.get $mode) (i32.const 5))
        (then (local.set $target (call $node (i32.const 21) (i32.const 0)
          (ref.null eq) (ref.null eq) (ref.null eq)))))
      (local.set $scan (local.get $payload))
      (block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
        (local.set $type (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
        (local.set $function (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
        (local.set $options (call $car (local.get $scan))) (local.set $scan (call $cdr (local.get $scan)))
        ,(wat-fail-when #@(i32.and (i32.wrap_i64
          (call $checked-spine-count (local.get $options) (i32.const 1))) (i32.const 1)) :malformed-form)
        (local.set $new (call $cons (call $new-restart (local.get $type) (local.get $function)
          (local.get $target) (call $prepend-list (local.get $options) (ref.null eq))
          (i32.eq (local.get $mode) (i32.const 5))) (local.get $new)))
        (br $next)))
      (local.set $new (call $reverse-onto (local.get $new) (ref.null eq) (i32.const 0)))
      (global.set $restarts (call $prepend-list (local.get $new) (local.get $restarts)))))
  #@(if (i32.eq (local.get $mode) (i32.const 6))
    (then
      (local.set $condition (call $car (local.get $payload)))
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $condition)) (i32.const 17)) :expected-designator)
      (local.set $new (call $control-restarts (call $car (call $cdr (local.get $payload)))))
      (global.set $restart-associations (call $cons (call $cons (local.get $condition) (local.get $new))
        (local.get $associations)))))
  #@(if (i32.eq (local.get $mode) (i32.const 7))
    (then
      (local.set $scan (call $car (local.get $payload)))
      (local.set $options (call $car (call $cdr (local.get $payload))))
      (call $check-apply-list (local.get $scan)) (call $check-apply-list (local.get $options))
      (local.set $variables (global.get $dynamic-variables)) (local.set $packages (global.get $dynamic-package))
      (block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
        (local.set $type (call $car (local.get $scan))) (call $check-variable (local.get $type))
        (local.set $binding (call $node (i32.const 9) (call $id (local.get $type))
          (call $make-cell (ref.is_null (local.get $options)) (call $car (local.get $options)))
          (call $symbol (i32.const 1)) (call $symbol (i32.const 1))))
        (local.set $variables (call $cons (local.get $binding) (local.get $variables)))
        (if (i32.eq (call $id (local.get $type)) (i32.const ,(runtime-symbol-id '*package*)))
          (then
            (if (i32.eqz (ref.is_null (local.get $options)))
              (then (drop (call $require-package (call $car (local.get $options))))))
            (local.set $packages (call $cons (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))
              (local.get $packages)))))
        (local.set $scan (call $cdr (local.get $scan)))
        (local.set $options (call $cdr (local.get $options))) (br $next)))
      (global.set $dynamic-variables (local.get $variables))
      (global.set $dynamic-package (local.get $packages))))
  ;; Only the protected body can transfer to this frame. A cleanup
  ;; or :NO-ERROR exit belongs to the enclosing dynamic context.
  #@(block $returned
    (block $failed
      (try_table (catch $transfer $failed)
        ;; :NO-ERROR consumes every value as an argument. Otherwise
        ;; capture the final result here, before any cleanup can run.
        (local.set $values (call $control-result
          (call $apply (local.get $body)
            (if (result (ref null eq)) (i32.eq (local.get $mode) (i32.const 5))
              (then (call $cons (local.get $new) (ref.null eq))) (else (ref.null eq))))
          (i32.and (local.get $scalar) (ref.is_null (local.get $normal)))))
        (br $returned)))
    (local.set $thrown (i32.const 1)))
  #@(global.set $handlers (local.get $handlers)) #@(global.set $catches (local.get $catches))
  #@(global.set $restarts (local.get $restarts)) #@(global.set $restart-associations (local.get $associations))
  #@(if (i32.eq (local.get $mode) (i32.const 7))
    (then (call $native-restore-environment (local.get $environment))))
  #@(if (i32.eqz (local.get $thrown))
    (then
      (if (i32.eq (local.get $mode) (i32.const 3))
        (then (drop (call $apply (local.get $payload) (ref.null eq)))))
      (if (i32.eqz (ref.is_null (local.get $normal)))
        (then (local.set $values (call $control-result
          (call $apply (local.get $normal) (local.get $values)) (local.get $scalar)))))
      (call $clear-values) (return (extern.convert_any (local.get $values)))))
  #@(if (i32.eq (local.get $mode) (i32.const 3))
    (then
      (local.set $saved-target (global.get $transfer-target))
      (local.set $saved-function (global.get $transfer-function))
      (local.set $values (global.get $transfer-values)) (local.set $condition (global.get $last-condition))
      (local.set $error-code (global.get $error)) (local.set $symbol (global.get $unbound-symbol))
      (drop (call $apply (local.get $payload) (ref.null eq)))
      (global.set $transfer-target (local.get $saved-target))
      (global.set $transfer-function (local.get $saved-function))
      (global.set $transfer-values (local.get $values)) (global.set $last-condition (local.get $condition))
      (global.set $error (local.get $error-code)) (global.set $unbound-symbol (local.get $symbol))
      (throw $transfer)))
  #@(if (i32.or (i32.or (i32.eq (local.get $mode) (i32.const 1))
                       (i32.or (i32.eq (local.get $mode) (i32.const 4))
                         (i32.ge_u (local.get $mode) (i32.const 6))))
                (i32.eqz (ref.eq (global.get $transfer-target) (local.get $target))))
    (then (throw $transfer)))
  #@(local.set $values (global.get $transfer-values))
  #@(global.set $error (i32.const 0))
  #@(if (i32.or (i32.eq (local.get $mode) (i32.const 2)) (i32.eq (local.get $mode) (i32.const 5)))
    (then (local.set $values (call $control-result
      (call $apply (global.get $transfer-function) (local.get $values)) (local.get $scalar))))
    (else (if (local.get $scalar) (then (local.set $values (call $car (local.get $values)))))))
  #@(call $clear-values) #@(extern.convert_any (local.get $values)))

(define-runtime-function $native-restart-signal
    (($environment externref) ($mode i32) ($arguments externref) ($restarts externref)) (externref)
  (:export-raw "native-restart-signal")
  (:locals ($args :nullable-object) ($values :nullable-object) ($operator i32)
           ($scalar i32) ($associated :nullable-object))
  (wat-fail-when #@(i32.and (local.get $mode) (i32.const -12)) :malformed-form)
  #@(local.set $scalar (i32.ge_u (local.get $mode) (i32.const 8)))
  #@(local.set $mode (i32.and (local.get $mode) (i32.const 3)))
  #@(local.set $args (call $native-checked-value (local.get $arguments)))
  #@(call $check-apply-list (local.get $args))
  #@(local.set $associated (call $control-restarts (call $native-checked-value (local.get $restarts))))
  #@(call $control-environment (local.get $environment))
  #@(local.set $operator (if (result i32) (i32.eqz (local.get $mode))
    (then (i32.const ,(runtime-symbol-id 'signal)))
    (else (if (result i32) (i32.eq (local.get $mode) (i32.const 1))
      (then (i32.const ,(runtime-symbol-id 'error)))
      (else (if (result i32) (i32.eq (local.get $mode) (i32.const 2))
        (then (i32.const ,(runtime-symbol-id 'warn))) (else (i32.const ,(runtime-symbol-id 'cerror)))))))))
  #@(local.set $values (call $control-result
    (call $restart-signal (local.get $operator) (local.get $args) (local.get $associated)) (local.get $scalar)))
  #@(call $clear-values) #@(extern.convert_any (local.get $values)))

(define-runtime-function $native-throw (($environment externref) ($tag externref) ($values externref)) ()
  (:export-raw "native-throw")
  (:locals ($scan :nullable-object) ($target :nullable-object))
  #@(call $native-restore-environment (local.get $environment))
  #@(local.set $scan (global.get $catches))
  #@(block $missing (loop $next (br_if $missing (ref.is_null (local.get $scan)))
    (local.set $target (call $car (local.get $scan)))
    (if (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $target))) ,(native-object '(local.get $tag)))
      (then (call $transfer-to (local.get $target) ,(native-object '(local.get $values)))))
    (local.set $scan (call $cdr (local.get $scan))) (br $next)))
  (wat-fail :control-error :unmatched-throw (wat-string (native-object '(local.get $tag)))))

(defun fixed-array-operations (write)
  (if write '(aref bit sbit) '(aref bit sbit array-in-bounds-p array-row-major-index)))

(defun fixed-array-codes (write)
  (mapcar (lambda (name) (let ((code (1+ (runtime-symbol-id name)))) (if write (- code) code)))
          (fixed-array-operations write)))

(define-runtime-function $native-call
    (($environment externref) ($function externref) ($args externref)) (externref)
  (:export-raw "native-call")
  #@(return_call $native-packet-value (call $native-checked-designator (local.get $function))
    (local.get $args) (i32.const 1) (i32.const 0)))

(define-runtime-function $native-primary-call
    (($environment externref) ($function externref) ($args externref)) (externref)
  (:export-raw "native-primary-call")
  #@(return_call $native-packet-value (call $native-checked-designator (local.get $function))
    (local.get $args) (i32.const 1) (i32.const 1)))

;; The selector and public adapter expire before arbitrary guest execution.
;; A nonnegative mask commits one nonservicing entry observation. A null
;; entry on such a hit denotes an authenticated five-argument scalar binder.
(define-runtime-function $native-compact-select
    (($name :nullable-object) ($count i32) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref)) ((ref null $native-wide-entry) i32)
  (:locals ($body (ref $native-function)) ($code (ref $native-direct-code)) ($usage i32)
           ($entry (ref null $native-wide-entry)) ($scalar (ref null $native-scalar-function)))
  (wat-fail-when #@(i32.gt_u (i32.sub (local.get $count) (i32.const 5)) (i32.const 3)) :malformed-form)
  ;; Check padding in the same order as for a packet. Only the supplied
  ;; prefix can pass through the clamped mask, even with non-NIL padding.
  #@(block ,@(loop for name in '($h $g $f) for i downfrom 7
                   append `((br_if 0 (i32.gt_u (local.get $count) (i32.const ,i)))
                            (drop (call $native-checked-value (local.get ,name))))))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $name))))
    (local.set $body (ref.cast (ref $native-function) (local.get $name)))
    (block $selected
      (if (ref.is_null (struct.get $native-function $direct (local.get $body)))
        (then
          (br_if $miss (i32.ne (local.get $count) (i32.const 5)))
          (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $body))))
          (local.set $scalar (ref.cast (ref $native-scalar-function) (local.get $body)))
          (br_if $miss (i32.eqz ,(native-scalar-resident-p-wat)))
          (local.set $usage (i32.const 31))
          (br $selected)))
      (br_if $miss (f64.ne (struct.get $obj $f (local.get $body))
        (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
      (local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
      ;; Preserve the existing authenticated projection path.
      (br_if $miss (struct.get $native-direct-code $call-proof (local.get $code)))
      (br_if $miss (i32.eqz (ref.test (ref $native-wide-entry) (struct.get $native-direct-code $entry (local.get $code)))))
      (local.set $entry (ref.cast (ref $native-wide-entry) (struct.get $native-direct-code $entry (local.get $code))))
      (local.set $usage (call $native-packet-usage (local.get $code) (local.get $count))))
    ;; Admission includes the supplied but unused slots. A failed validation
    ;; transfers immediately. A servicing checkpoint still takes the packet path.
    (block $admitted
      ,@(loop for name in '($a $b $c $d $e $f $g $h) for i from 0
              when (>= i 5) collect `(br_if $admitted (i32.eq (local.get $count) (i32.const ,i)))
              collect `(drop (call $native-checked-value (local.get ,name)))))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (local.get $entry) (local.get $usage)))
  #@(ref.null $native-wide-entry) #@(i32.const -1))

(define-runtime-section native-compact-call-wat (captured)
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  #@(call $native-compact-select (local.get $name) (i32.and (local.get $flags) (i32.const 31))
    ,@(loop for name in '($a $b $c $d $e $f $g $h) collect `(local.get ,name)))
  #@(local.set $usage) #@(local.set $entry)
  #@(if (i32.ge_s (local.get $usage) (i32.const 0)) (then
    (return_call ,(if captured '$native-compact-worker-captured '$native-compact-worker)
      (local.get $name) (local.get $entry)
      ,@(loop for name in '($a $b $c $d $e $f $g $h) for i from 0
              collect `(select (result externref) (local.get ,name) (ref.null extern)
                         (i32.and (local.get $usage) (i32.const ,(ash 1 i)))))
      ,@(unless captured '((i32.and (local.get $flags) (i32.const 32)))))))
  ;; No entry observation was committed. Only native functions can still
  ;; use a projection or a nonresident scalar entry. Other callees take
  ;; the checked packet directly to ordinary application.
  #@(local.set $packet (call $native-args-prefix (i32.and (local.get $flags) (i32.const 31))
    ,@(loop for name in '($a $b $c $d $e $f $g $h) collect `(local.get ,name))))
  #@(if (ref.test (ref $native-function) (local.get $name))
    (then (return_call ,(if captured '$native-packet-capture '$native-packet-value)
      (local.get $name) (local.get $packet) (i32.const 0)
      ,@(unless captured '((i32.shr_u (local.get $flags) (i32.const 5)))))))
  #@(return_call ,(if captured '$native-miss-captured '$native-miss-value)
    (local.get $name) ,(native-object '(local.get $packet)) (i32.const 0)
    ,@(unless captured '((i32.shr_u (local.get $flags) (i32.const 5))))))

;; The checked operands are already masked. No service or callout
;; separates selection and invocation. Scalar entries keep their frame.
(defun native-compact-worker-wat ()
  (let ((slots (append (loop for name in '($a $b $c $d $e $f $g $h) collect `(local.get ,name))
                 (make-list 8 :initial-element '(ref.null extern)) '((ref.as_non_null (local.get $entry))))))
    (runtime-wat-sequence
      (native-framed-worker-wat
        #@(if (result externref) (ref.is_null (local.get $entry))
          (then (call_ref $native-scalar-entry (extern.convert_any (local.get $name)) (i32.const 5)
            ,@(subseq slots 0 5)
            (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $name)))))
          (else (call_ref $native-wide-entry (extern.convert_any (local.get $name)) ,@slots)))
        t nil
        #@(block (result externref)
          (br_if $framed (ref.is_null (local.get $entry)))
          (br_if $framed (i32.eqz (call $native-leaf-p (ref.cast (ref $native-function) (local.get $name)) (i32.const 1))))
          (call_ref $native-wide-entry (ref.null extern) ,@slots)))
      #@(drop))))

(define-runtime-section finish-compact-result-wat ()
  #@(if (i32.eqz (local.get $primary))
    (then (local.set $result (call $value-list (local.get $result)))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-compact-worker
    (($name :nullable-object) ($entry (ref null $native-wide-entry))
     ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($primary i32)) (externref)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (native-compact-worker-wat)
  (finish-compact-result-wat))

(define-runtime-function $native-compact-worker-captured
    (($name :nullable-object) ($entry (ref null $native-wide-entry))
     ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref)) (externref externref externref externref i32)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (native-compact-worker-wat)
  #@(return_call $native-compact-captured-result (local.get $result)))

;; Exact wrappers just built a private packet from checked operands.
;; General ingress has copied and checked every packet slot, but can
;; also return a list. A servicing checkpoint could invalidate a shared
;; referent. In that case leave both observations and the repeat check
;; to the ordinary path, which selects the debugger after the first poll.
(defun native-ieee-checked-packet-wat (exact)
  (let ((apply '($apply0-ready-mode (local.get $name) (local.get $args) (i32.const 1))))
    (wat-fragment #@(block $miss
      ,@(unless exact '((br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $args))))))
      (br_if $miss (global.get $debug-evaluating))
      ,(native-bounded-work-debit-wat '(i32.const 2))
      ,(if exact `(br $ready (call ,@apply)) `(return_call ,@apply))))))

;; Bit 0 borrows slot storage until extraction or snapshot. Otherwise this
;; is a private checked packet. Bit 1 requests the computed IEEE checkpoint.
;; The selector and public adapters expire before invoking a direct worker.
;; No guest call, service or poll may separate the committed mask from slot
;; extraction. The ordinary miss path starts from its own checked snapshot.
(define-runtime-section native-packet-dispatch-wat (captured)
  #@(local.set $ieee (i32.shr_u (local.get $mode) (i32.const 1)))
  #@(local.set $borrowed (i32.and (local.get $mode) (i32.const 1)))
  #@(block $ready
    (block $miss
      (br_if $miss (i32.eqz (ref.test (ref $objects) (any.convert_extern (local.get $raw)))))
      (local.set $packet (ref.cast (ref $objects) (any.convert_extern (local.get $raw))))
      (local.set $count (array.len (local.get $packet)))
      (if (i32.and (i32.eq (local.get $mode) (i32.const 1))
                   (i32.le_u (i32.sub (local.get $count) (i32.const 3)) (i32.const 2)))
        (then
          (local.set $id (call $native-function-header-code (local.get $name)))
          ,(wat-integer-branch '(local.get $id) (append (fixed-array-codes nil) (fixed-array-codes t))
            (wat-fragment #@(block $ordinary
              (call $array-packet-result (local.get $name) (local.get $id) (local.get $packet) (i32.const 1))
              (i32.eqz) (br_if $ordinary)
              (local.set $result) (br $ready))))))
      (br_if $miss (i32.gt_u (local.get $count) (i32.const 16)))
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $name))))
      (local.set $body (ref.cast (ref $native-function) (local.get $name)))
      (local.set $code (struct.get $native-function $direct (local.get $body)))
      (if (ref.is_null (local.get $code))
        (then
          (br_if $miss (i32.ne (local.get $count) (i32.const 5)))
          (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $body))))
          ;; Scalar ownership can consult a host service on eviction. Snapshot
          ;; first and keep IEEE calls on their ordinary wrapper path.
          (br_if $miss (local.get $ieee))
          (if (local.get $borrowed) (then
            (return_call ,(if captured '$native-packet-capture '$native-packet-value) (local.get $name)
              (call $native-ingress-arguments (local.get $raw)) (i32.const 0)
              ,@(unless captured '((local.get $flags))))))
          (br_if $miss (i32.eqz (call $native-scalar-owner-p
            (ref.cast (ref $native-scalar-function) (local.get $body))))))
        (else
          (br_if $miss (f64.ne (struct.get $obj $f (local.get $body))
            (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
          (if (i32.gt_u (local.get $count) (i32.const 4)) (then
            (br_if $miss (i32.eqz (ref.test (ref $native-wide-entry)
              (struct.get $native-direct-code $entry (ref.as_non_null (local.get $code))))))
            (local.set $entry (ref.cast (ref $native-wide-entry)
              (struct.get $native-direct-code $entry (ref.as_non_null (local.get $code)))))))
          (local.set $usage (call $native-packet-usage (ref.as_non_null (local.get $code)) (local.get $count)))))
      ;; Validate ignored slots too. A computed IEEE call owns an extra entry
      ;; observation. Neither observation can service work on this path.
      (if (local.get $borrowed) (then (call $native-validate-packet (local.get $packet))))
      ,(native-bounded-work-debit-wat '(i32.add (i32.const 1) (local.get $ieee)))
      ;; The extractor reads only checked slots and supplies NIL for padding.
      ;; An audited projection calls RETURN1 with one of those values. It cannot
      ;; inspect a frame or change dynamic state before normalizing the group.
      (if (i32.and (i32.eqz (local.get $ieee)) (i32.eqz (ref.is_null (local.get $entry)))) (then
        (local.set $proof (struct.get $native-direct-code $call-proof (ref.as_non_null (local.get $code))))
        (if (i32.and (i32.ne (local.get $proof) (i32.const 0))
                     (i32.eqz (ref.test (ref $native-debug-function) (local.get $body)))) (then
          (if ,(wat-fragment (native-call-proof-wat nil '(local.get $code))) (then
            (local.set $result (ref.cast (ref null eq) (any.convert_extern
              (call $native-shared-wide-packet (local.get $packet) (extern.convert_any (local.get $body))
                (local.get $usage) (ref.as_non_null (local.get $entry))))))
            (br $ready)))))))
      (return_call ,(if captured '$native-packet-worker-captured '$native-packet-worker-value)
        (local.get $body) (local.get $packet) (local.get $entry) (local.get $usage)
        ,@(unless captured '((local.get $flags)))))
    ;; No debit on a miss. Own every slot before a checkpoint, then resolve
    ;; dispatch afresh. IEEE chooses its debugger envelope after the first poll.
    (if (local.get $borrowed) (then (local.set $raw (call $native-ingress-arguments (local.get $raw)))))
    (return_call ,(if captured '$native-miss-captured '$native-miss-value)
      (local.get $name) ,(native-object '(local.get $raw)) (local.get $ieee)
      ,@(unless captured '((local.get $flags)))))
  (if captured
      #@(return_call $native-compact-captured-result (local.get $result))
      (native-ieee-result-wat)))

(define-runtime-function $native-packet-value
    (($name :nullable-object) ($raw externref) ($mode i32) ($flags i32)) (externref)
  (:locals ($packet (ref $objects)) ($count i32) ($body (ref $native-function))
           ($code (ref null $native-direct-code)) ($entry (ref null $native-wide-entry))
           ($usage i32) ($proof i32) ($id i32) ($ieee i32) ($borrowed i32) ($result :nullable-object))
  (native-packet-dispatch-wat nil))

(define-runtime-function $native-packet-capture
    (($name :nullable-object) ($raw externref) ($mode i32)) (externref externref externref externref i32)
  (:locals ($packet (ref $objects)) ($count i32) ($body (ref $native-function))
           ($code (ref null $native-direct-code)) ($entry (ref null $native-wide-entry))
           ($usage i32) ($proof i32) ($id i32) ($ieee i32) ($borrowed i32) ($result :nullable-object))
  (native-packet-dispatch-wat t))

;; A fresh or snapshotted packet passed admission and the application
;; checkpoint without service. Preserve APPLY's generic frame on every
;; exit. The selector can carry this observation through a short lookup.
(define-runtime-function $native-generic-packet
    (($name :nullable-object) ($packet (ref $objects))) (:nullable-object)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32)
           ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object)
           ($result :nullable-object))
  (wat-apply-frame #@(call $generic-apply-packet (local.get $name) (local.get $packet) (i32.const 2))))

;; Release the wide adapter's operand slots before arbitrary guest execution.
(define-runtime-function $native-generic-packet-tail
    (($name :nullable-object) ($packet (ref $objects))) (externref)
  #@(extern.convert_any (call $native-generic-packet (local.get $name) (local.get $packet))))

;; The caller excluded native headers and the debugger. A computed IEEE
;; call or a wide tail call also owes its own dispatch checkpoint.
(defun native-generic-packet-entry-wat (extra)
  (runtime-wat-sequence
    #@(br_if $miss (i32.ne (call $native-function-header-code (local.get $name)) (i32.const 2147483645)))
    (native-bounded-work-debit-wat `(i32.add (i32.const 1) ,extra))))

(define-runtime-function $native-apply-packet-miss
    (($name :nullable-object) ($args :nullable-object) ($ieee i32)) (:nullable-object)
  (:locals ($body (ref $native-function)) ($proof i32))
  ;; Keep the fresh, fully checked snapshot when the callee is about to
  ;; take exactly the same one. Its first operation must consume the transfer.
  ;; APPLY0-READY-MODE only enters the ordinary frame and clears values
  ;; before invoking this exact entry. Source, bounds and individual reads
  ;; stay in the frame. Never transfer through service or a direct adapter.
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $args))))
    (if (i32.eqz (ref.test (ref $native-function) (local.get $name)))
      (then
        ,(native-generic-packet-entry-wat '(local.get $ieee))
        (return_call $native-generic-packet (local.get $name) (ref.cast (ref $objects) (local.get $args)))))
    (br_if $miss (ref.test (ref $native-debug-function) (local.get $name)))
    (br_if $miss (ref.test (ref $native-scalar-function) (local.get $name)))
    (local.set $body (ref.cast (ref $native-function) (local.get $name)))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $body)))))
    ;; Query this instance's weak registry by the actual immutable entry.
    ;; Keeping an owner alive could retain a closure's entire object graph.
    ;; Recheck mutable dispatch state before committing the transfer.
    (br_if $miss (ref.is_null (table.get $native-scalar-services (i32.const 1))))
    (local.set $proof (call_indirect $native-scalar-services (type $native-scalar-proof-service)
      (struct.get $native-function $entry (local.get $body)) (ref.null func) (i32.const 1)))
    (br_if $miss (i32.eqz (local.get $proof)))
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $body)))))
    ,(native-bounded-work-debit-wat '(i32.add (i32.const 1) (local.get $ieee)))
    (global.set $native-ingress-transfer (ref.cast (ref $objects) (local.get $args)))
    ;; Proof 2 authenticates this packet's immediately following count
    ;; check as well. A slow source marker cancels it before any service.
    (if (i32.eq (local.get $proof) (i32.const 2))
      (then (global.set $native-arity-transfer (global.get $native-ingress-transfer))))
    (return_call $apply0-ready-mode (local.get $name) (local.get $args) (local.get $ieee)))
  #@(if (local.get $ieee) (then
    ,(native-ieee-checked-packet-wat nil)
    (if (global.get $thread-active) (then (call $thread-checkpoint)))
    (return_call $apply-mode (local.get $name) (local.get $args) (i32.const 1))))
  #@(if (global.get $debug-evaluating)
    (then (return_call $debug-apply (local.get $name) (local.get $args) (i32.const 0))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(return_call $apply0-ready (local.get $name) (local.get $args)))

(define-runtime-function $native-miss-value
    (($name :nullable-object) ($args :nullable-object) ($ieee i32) ($flags i32)) (externref)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $native-apply-packet-miss (local.get $name) (local.get $args) (local.get $ieee)))
  (native-ieee-result-wat))

(define-runtime-function $native-miss-captured
    (($name :nullable-object) ($args :nullable-object) ($ieee i32)) (externref externref externref externref i32)
  #@(return_call $native-compact-captured-result
    (call $native-apply-packet-miss (local.get $name) (local.get $args) (local.get $ieee))))

;; The direct exits in WAT-ADMIT-VALUE depend only on immutable shape or
;; header tag. Array admission can read a mutable identity word or hash.
;; An unrelated public builder can request another check, never cancel it.
(define-runtime-function $native-bulk-value (($value externref)) (:nullable-object)
  (:locals ($header (ref $obj)))
  (wat-admit-value '(any.convert_extern (local.get $value))
    (runtime-wat-sequence
      #@(global.set $native-prepared-recheck (i32.const 1))
      #@(call $checked-vector-value)) :cons-first t))

;; Construct a complete packet in one public call. The private destination
;; has no aliases and the writer is entered at base zero or sixteen.
(define-runtime-function $native-fill-bulk
    (($data (ref $objects)) ($base i32) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($i externref) ($j externref)
     ($k externref) ($l externref) ($m externref) ($n externref) ($o externref) ($p externref)) ()
  (:locals ($size i32))
  #@(local.set $size (i32.sub (array.len (local.get $data)) (local.get $base)))
  #@(block $invalid
    ,@(loop for name in '($a $b $c $d $e $f $g $h $i $j $k $l $m $n $o $p) for i from 0 collect
        `(if (i32.gt_u (local.get $size) (i32.const ,i))
           (then (array.set $objects (local.get $data) (i32.add (local.get $base) (i32.const ,i))
             (call $native-bulk-value (local.get ,name))))
           (else (br_if $invalid (i32.eqz (ref.is_null (local.get ,name)))))))
    (return))
  (wat-fail :malformed-form))

;; Exposed packets always use ordinary ingress. For an adjacent dispatch
;; the runtime can instead hold a single private packet until it is taken.
(define-runtime-function $native-forget-prepared () ()
  #@(global.set $native-prepared-recheck (i32.const 0))
  #@(global.set $native-prepared-key (ref.null $native-prepare-key))
  #@(global.set $native-prepared-packet (ref.null $objects)))

(define-runtime-section native-bulk-arguments-wat (args)
  (wat-fail-when #@(i32.ge_u
    (i32.sub (local.get $count) (i32.const ,(1+ (ash (length args) -1))))
    (i32.const ,(ash (length args) -1))) :malformed-form)
  ;; A full packet needs neither padding checks nor a second pass over
  ;; the fresh storage. Both paths admit every actual in argument order.
  #@(local.set $packet (if (result (ref $objects))
    (i32.eq (local.get $count) (i32.const ,(length args)))
    (then (array.new_fixed $objects ,(length args)
      ,@(loop for name in args collect `(call $native-bulk-value (local.get ,name)))))
    (else
      (local.set $packet (array.new_default $objects (local.get $count)))
      ,@(loop for index from 0 below (length args) by 16 collect
          `(call $native-fill-bulk (local.get $packet) (i32.const ,index)
             ,@(loop for name in (nthcdr index args) repeat 16 collect `(local.get ,name))))
      (local.get $packet))))
  #@(extern.convert_any (local.get $packet)))

(define-runtime-section native-prepare32-wat (args)
  ;; Invalidate before even the count check. A direct, intramodule call
  ;; to the same checked constructor gives us a fresh, unexposed array.
  ;; Both wide activations return before the separate dispatch operation.
  #@(call $native-forget-prepared)
  #@(local.set $packet (ref.cast (ref $objects) (any.convert_extern
    (call $native-args32 (local.get $count)
      ,@(loop for name in args collect `(local.get ,name))))))
  #@(global.set $native-prepared-key (struct.new_default $native-prepare-key))
  #@(global.set $native-prepared-packet (local.get $packet))
  #@(extern.convert_any (global.get $native-prepared-key)))

(defmacro define-native-bulk-arguments (name export width &optional prepare)
  (let ((args (loop for i below width collect (intern (format nil "$ARG~D" i) :miricl))))
    `(define-runtime-function ,name
         (($count i32) ,@(loop for arg in args collect (list arg 'externref))) (externref)
       (:export-raw ,export)
       (:locals ($packet (ref $objects)))
       (,(if prepare 'native-prepare32-wat 'native-bulk-arguments-wat) ',args))))

(define-native-bulk-arguments $native-args16 "native-args16" 16)
(define-native-bulk-arguments $native-args32 "native-args32" 32)
(define-native-bulk-arguments $native-prepare32 "native-prepare32" 32 t)

;; A canonical GC layout does not prove ownership. The fresh key has no
;; packet field. Consume the pair even on rejection, before any service.
(define-runtime-function $native-take-prepared (($key externref)) ((ref $objects))
  (:locals ($expected (ref null $native-prepare-key)) ($packet (ref null $objects)) ($recheck i32))
  #@(local.set $recheck (global.get $native-prepared-recheck))
  #@(local.set $expected (global.get $native-prepared-key))
  #@(local.set $packet (global.get $native-prepared-packet))
  #@(call $native-forget-prepared)
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-prepare-key) (any.convert_extern (local.get $key))))
    :malformed-form)
  (wat-fail-when #@(i32.eqz (ref.eq (local.get $expected)
    (ref.cast (ref $native-prepare-key) (any.convert_extern (local.get $key))))) :malformed-form)
  ;; A foreign caller can delay consumption and mutate referenced values.
  #@(if (local.get $recheck) (then (call $native-validate-packet (ref.as_non_null (local.get $packet)))))
  #@(ref.as_non_null (local.get $packet)))

;; Bits 0 and 1 select primary and tail respectively. Bit 2 selects the
;; computed IEEE entry, including its additional checkpoint.
(define-runtime-function $native-prepared-call
    (($function externref) ($key externref) ($flags i32)) (externref)
  (:export-raw "native-prepared-call")
  (:locals ($packet (ref $objects)) ($name :nullable-object) ($ieee i32))
  #@(local.set $packet (call $native-take-prepared (local.get $key)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $flags) (i32.const 6))
    (i32.eq (local.get $flags) (i32.const 3))) :malformed-form)
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  #@(local.set $ieee (i32.shr_u (local.get $flags) (i32.const 2)))
  #@(if (i32.and (local.get $flags) (i32.const 2))
    (then (return_call $native-tail-dispatch-mode (local.get $name) (local.get $packet)
      (i32.const 0) (local.get $ieee))))
  #@(return_call $native-packet-value (local.get $name) (extern.convert_any (local.get $packet))
    (i32.shl (local.get $ieee) (i32.const 1)) (local.get $flags)))

(define-runtime-function $native-prepared-captured
    (($function externref) ($key externref)) (externref externref externref externref i32)
  (:export-raw "native-prepared-captured")
  (:locals ($packet (ref $objects)))
  #@(local.set $packet (call $native-take-prepared (local.get $key)))
  #@(return_call $native-packet-capture (call $native-checked-designator (local.get $function))
    (extern.convert_any (local.get $packet)) (i32.const 0)))

;; Signed i31 operands suffice to bound every intermediate sum of eight terms
;; by 2^33. Other arithmetic keeps the normal checked numeric tower on a miss.
(defun native-short-integer-code-p-wat (code)
  (assert (= (1+ (runtime-symbol-id '+)) (runtime-symbol-id '-)))
  (wat-fragment #@(block $accepted (result i32)
    ,(wat-symbol-branch `(i32.sub ,code (i32.const 1))
       (append (numeric-packet-functions) (mapcar #'first *variadic-integer-bit-operations*))
       (wat-fragment #@(br $accepted (i32.const 1))))
    (i32.const 0))))

(defun native-short-integer-last-wat (operands count minimum)
  (loop with last = (nth (1- minimum) operands)
        for operand in (nthcdr minimum operands) for i from minimum
        do (setf last `(select (result externref) ,operand ,last (i32.gt_u ,count (i32.const ,i))))
        finally (return last)))

(defun native-short-integer-call-wat (names kind demand units)
  (let* ((width (length names)) (compact (> width 4))
         (registers (if compact 8 4)) (minimum (if compact 5 3))
         (mask (if compact 31 7)) (primary-bit (1+ mask))
         (dynamic (member kind '(:fixed :compact :compact-tail)))
         (selector (if (eq kind :compact-tail) '(local.get $count) '(local.get $flags)))
         (count (if dynamic (if (eq demand :value) `(i32.and ,selector (i32.const ,mask)) selector)
                    `(i32.const ,width)))
         (operands (loop for name in names collect `(local.get ,name)))
         (last (if dynamic (native-short-integer-last-wat operands count minimum) (car (last operands))))
         (code '(local.get $code))
         (owner (if (eq kind :standard)
                    `(array.get $objects (struct.get $symbol-index $dense (global.get $standard-function-bindings))
                       (i32.sub ,code (i32.const 1)))
                    '(any.convert_extern (local.get $function)))))
    (wat-fragment #@(block $miss
      ;; DISPATCH has already serviced CALL and checked the current true header.
      ;; Standard codes also bound the direct read of the live binding below.
      ,@(when (member kind '(:dispatch :standard))
          `((br_if $miss (i32.eqz ,(native-short-integer-code-p-wat code)))))
      (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern ,(first operands)))))
      ,@(when dynamic
          (append (when (eq demand :value)
                    `((br_if $miss (i32.gt_u ,selector (i32.const ,(+ width primary-bit))))))
                  `((br_if $miss (i32.gt_u (i32.sub ,count (i32.const ,minimum))
                                          (i32.const ,(- width minimum)))))))
      (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern ,last))))
      (call ,(if compact '$native-short-integer8 '$native-short-integer4)
        ,owner ,(if (eq kind :standard) code '(i32.const 0)) ,count (i32.const ,units)
        ,(cond ((and (= width 3) (member kind '(:standard :dispatch))) `(i32.const ,(1- units)))
               (t `(i32.const ,units)))
        ,@operands ,@(make-list (- registers width) :initial-element '(ref.null extern)))
      (i32.eqz) (br_if $miss) (local.set $integer-result)
      (call $clear-values)
      ,(ecase demand
         (:primary '(return (extern.convert_any (local.get $integer-result))))
         (:value `(return (extern.convert_any
                   (if (result (ref null eq)) (i32.and ,selector (i32.const ,primary-bit))
                     (then (local.get $integer-result))
                     (else (call $cons (local.get $integer-result) (ref.null eq)))))))
         (:capture '(return (extern.convert_any (local.get $integer-result))
                      (ref.null extern) (ref.null extern) (ref.null extern) (i32.const 1))))))))

(defun native-short-integer-term-wat (name)
  `(i64.extend_i32_s (i31.get_s (br_on_cast_fail $foreign (ref null any) (ref i31)
     (any.convert_extern (local.get ,name))))))

;; Packet callers have bounded the arithmetic code. Integer register
;; calls derive it from the header and may supply an expected code.
(defun native-short-arithmetic-owner-wat (owner &key known-code)
  (when known-code
    (assert (loop for op in '(+ - * /) for id from (runtime-symbol-id '+)
                  always (= id (runtime-symbol-id op)))))
  `((br_if $miss (ref.test (ref $native-function) ,owner))
    ,@(if known-code
          `((br_if $miss (i32.ne (local.get $code) (call $native-function-header-code ,owner))))
          `((local.set $code (call $native-function-header-code ,owner))
            (br_if $miss (i32.eqz ,(native-short-integer-code-p-wat '(local.get $code))))
            (br_if $miss (i32.and (i32.ne (local.get $expected) (i32.const 0))
                                   (i32.ne (local.get $expected) (local.get $code))))))
    (br_if $miss (i32.eqz (ref.eq ,owner
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.shl (i32.sub (local.get $code) (i32.const 1)) (i32.const 1))))))))

(defun native-short-integer-sum-wat ()
  `(call $int64 (if (result i64) (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+))))
     (then (i64.add (local.get $head) (local.get $terms)))
     (else (i64.sub (local.get $head) (local.get $terms))))))

(defun native-short-integer-fold-wat (names minimum)
  (wat-fragment #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (block $foreign (result (ref null any))
      (local.set $header (br_on_cast_fail $foreign (ref null any) (ref $obj) (local.get $owner)))
      ,@(native-short-arithmetic-owner-wat '(local.get $header))
      (if (i32.gt_u (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+)))) (i32.const 1))
        (then (return_call $native-short-integer-aux (local.get $code) (local.get $count)
          (local.get $units) (local.get $bit-units)
          (array.new_fixed $objects ,(length names)
            ,@(loop for name in names for index from 0
                    for value = `(br_on_cast_fail $foreign (ref null any) (ref i31) (any.convert_extern (local.get ,name)))
                    collect (if (< index minimum) value
                                `(if (result (ref null eq)) (i32.gt_u (local.get $count) (i32.const ,index))
                                   (then ,value) (else
                                     (br_if $miss (i32.eqz (ref.is_null (local.get ,name)))) (ref.null eq)))))))))
      (local.set $head ,(native-short-integer-term-wat (first names)))
      (local.set $terms ,(native-short-integer-term-wat (second names)))
      ,@(loop for name in (cddr names) for index from 2
              for add = `(local.set $terms (i64.add (local.get $terms) ,(native-short-integer-term-wat name)))
              collect (if (< index minimum) add
                          `(if (i32.gt_u (local.get $count) (i32.const ,index)) (then ,add)
                             (else (br_if $miss (i32.eqz (ref.is_null (local.get ,name))))))))
      ,(native-bounded-work-debit-wat '(local.get $units))
      (return ,(native-short-integer-sum-wat) (i32.const 1)))
    (drop))))

;; Register calls own the packet. Named * and / may borrow a checked packet
;; because the arithmetic loop finishes all reads before the debit and
;; neither polls nor calls user code. Only owned packets reach comparisons.
(define-runtime-function $native-short-integer-aux
    (($code i32) ($count i32) ($units i32) ($bit-units i32) ($packet (ref $objects))) (:nullable-object i32)
  (:locals ($id i32) ($bit i32) ($op i32) ($value i64) ($term i64) ($i i32) ($remainder i64))
  #@(local.set $id (i32.sub (local.get $code) (i32.const 1)))
  #@(block $miss
    ,(wat-symbol-branch '(local.get $id) '(= < > <= >= /= min max)
      (runtime-wat-sequence
        (native-bounded-work-debit-wat '(local.get $units))
        #@(return (call $packet-comparison (local.get $id) (local.get $packet) (local.get $count))
                  (i32.const 1))))
    (local.set $bit (i32.le_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'logand))) (i32.const 3)))
    (if (local.get $bit) (then
      ;; The fixed three-operand bit worker has only its CALL observation.
      (local.set $units (local.get $bit-units))
      (local.set $op ,(wat-integer-bit-operation
        `(i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'logand))) *variadic-integer-bit-operations*))))
    (local.set $value (i64.extend_i32_s (i31.get_s (ref.cast (ref i31)
      (array.get $objects (local.get $packet) (i32.const 0))))))
    (local.set $i (i32.const 1))
    (loop $next
      (local.set $term (i64.extend_i32_s (i31.get_s (ref.cast (ref i31)
        (array.get $objects (local.get $packet) (local.get $i))))))
      (if (local.get $bit)
        (then (local.set $value (call $boole64-word (local.get $op) (local.get $value) (local.get $term))))
        (else (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*)))
          (then
            ;; A signed 32-bit prefix and an i31 factor always fit in i64.
            (br_if $miss (i64.ne (local.get $value) (i64.extend_i32_s (i32.wrap_i64 (local.get $value)))))
            (local.set $value (i64.mul (local.get $value) (local.get $term))))
          (else
            ;; A nonzero integer divisor cannot grow the numerator's magnitude.
            (br_if $miss (i64.eqz (local.get $term)))
            (block $exact
              (br_if $exact (i64.eqz (local.tee $remainder (i64.rem_s (local.get $value) (local.get $term)))))
              ;; Only a final fraction completes all packet reads. Commit its
              ;; entry before allocating and keep the integer exit independent.
              (br_if $miss (i32.ne (i32.add (local.get $i) (i32.const 1)) (local.get $count)))
              ,(native-bounded-work-debit-wat '(local.get $units))
              (return (call $scalar-ratio (local.get $value) (local.get $term) (local.get $remainder))
                (i32.const 1)))
            (local.set $value (i64.div_s (local.get $value) (local.get $term)))))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $next (i32.lt_u (local.get $i) (local.get $count))))
    ,(native-bounded-work-debit-wat '(local.get $units))
    (return (call $int64 (local.get $value)) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

(defmacro define-native-short-integer-fold (name arguments minimum)
  `(define-runtime-function ,name
       (($owner (ref null any)) ($expected i32) ($count i32) ($units i32) ($bit-units i32)
        ,@(loop for arg in arguments collect `(,arg externref))) (:nullable-object i32)
     (:locals ($header (ref $obj)) ($code i32) ($head i64) ($terms i64))
     (native-short-integer-fold-wat ',arguments ,minimum)
     #@(ref.null eq) #@(i32.const 0)))

(define-native-short-integer-fold $native-short-integer4 ($a $b $c $d) 3)
(define-native-short-integer-fold $native-short-integer8 ($a $b $c $d $e $f $g $h) 5)

(define-runtime-function $native-compact-call
    (($function externref) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($flags i32)) (externref)
  (:export-raw "native-compact-call")
  (:locals ($integer-result :nullable-object) ($name :nullable-object)
           ($entry (ref null $native-wide-entry)) ($usage i32) ($packet externref))
  (native-short-integer-call-wat '($a $b $c $d $e $f $g $h) :compact :value 1)
  (wat-fail-when #@(i32.gt_u (local.get $flags) (i32.const 40)) :malformed-form)
  (native-compact-call-wat nil))

(define-runtime-function $native-compact-tail
    (($function externref) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($count i32)) (externref)
  (:export-raw "native-compact-tail")
  (:locals ($integer-result :nullable-object))
  (native-short-integer-call-wat '($a $b $c $d $e $f $g $h) :compact-tail :primary 2)
  (wat-fail-when #@(i32.gt_u (i32.sub (local.get $count) (i32.const 5)) (i32.const 3)) :malformed-form)
  ;; The wide terminal checks the function and all operands, owns the tail
  ;; checkpoint, and replaces the frame before control reaches the callee.
  #@(return_call $native-wide-call (local.get $function)
    ,@(loop for name in '($a $b $c $d $e $f $g $h) collect `(local.get ,name))
    ,@(make-list 8 :initial-element '(ref.null extern)) (i32.or (local.get $count) (i32.const 64))))

(define-runtime-function $native-return (($values externref)) (externref)
  (:export-raw "native-return")
  #@(extern.convert_any (call $return-values ,(native-object '(local.get $values)))))

(define-runtime-function $native-return1 (($value externref)) (externref)
  (:export-raw "native-return1")
  #@(call $clear-values)
  #@(local.get $value))

(define-runtime-function $native-return2 (($a externref) ($b externref)) (externref)
  (:export-raw "native-return2")
  #@(extern.convert_any (call $two-values
    ,(native-object '(local.get $a)) ,(native-object '(local.get $b)))))

(define-runtime-function $native-return3 (($a externref) ($b externref) ($c externref)) (externref)
  (:export-raw "native-return3")
  #@(extern.convert_any (call $three-values
    ,(native-object '(local.get $a)) ,(native-object '(local.get $b))
    ,(native-object '(local.get $c)))))

(define-runtime-function $native-return-counted8
    (($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($count i32)) (externref)
  (:export-raw "native-return-counted8")
  (:locals ($first :nullable-object) ($second :nullable-object) ($third :nullable-object)
           ($payload (ref $secondary-values)))
  ;; Check every externally supplied slot before publishing anything, even
  ;; padding. Allocation and publication have no intervening callback.
  (wat-fail-when #@(i32.ge_u (i32.sub (local.get $count) (i32.const 4)) (i32.const 5)) :malformed-form)
  #@(local.set $first (call $native-checked-value (local.get $a)))
  #@(local.set $second (call $native-checked-value (local.get $b)))
  #@(local.set $third (call $native-checked-value (local.get $c)))
  #@(local.set $payload (array.new_fixed $secondary-values 7
    (local.get $second) (local.get $third)
    (call $native-checked-value (local.get $d)) (call $native-checked-value (local.get $e))
    (call $native-checked-value (local.get $f)) (call $native-checked-value (local.get $g))
    (call $native-checked-value (local.get $h))))
  #@(call $restore-values (local.get $second) (local.get $third)
    (local.get $payload) (local.get $count))
  #@(extern.convert_any (local.get $first)))

(define-runtime-function $native-check-result-spine (($list :nullable-object) ($count i32)) ()
  (wat-fail-when #@(i64.ne
    (call $checked-list-length (local.get $list) (i32.const 1))
    (i64.extend_i32_u (i32.sub (local.get $count) (i32.const 1)))) :malformed-form))

(define-runtime-function $native-captured-result-ref
    (($payload externref) ($index i32) ($count i32)) (externref)
  (:export-raw "native-captured-result-ref")
  (:locals ($array (ref $secondary-values)) ($cell (ref $cons))
           ($list :nullable-object) ($value :nullable-object) ($size i32) ($offset i32))
  ;; INDEX includes the primary. The three earliest slots are caller locals.
  #@(block $invalid
    (br_if $invalid (i32.or (i32.lt_u (local.get $index) (i32.const 3))
      (i32.lt_s (local.get $count) (i32.const 4))))
    (block $spine (result (ref null any))
      (local.set $array (br_on_cast_fail $spine (ref null any) (ref $secondary-values)
        (any.convert_extern (local.get $payload))))
      (br_if $invalid (i32.or
        (i32.ge_u (i32.sub (local.get $count) (i32.const 4)) (i32.const 5))
        (i32.ne (array.len (local.get $array)) (i32.const 7))))
      (if (i32.ge_u (local.get $index) (local.get $count)) (then (return (ref.null extern))))
      (return (extern.convert_any (call $checked-vector-value
        (array.get $secondary-values (local.get $array) (i32.sub (local.get $index) (i32.const 1)))))))
    (local.set $list (call $checked-vector-value))
    ;; The secondary list starts at INDEX 1. Its checked length walk can
    ;; select a prefix element without another traversal or a service point.
    (if (i32.and (i32.le_u (local.get $index) (i32.const ,+native-positional-prefix+))
                 (i32.lt_u (local.get $index) (local.get $count)))
      (then
        (call $native-positional-list (local.get $list)
          (local.tee $offset (i32.sub (local.get $index) (i32.const 1))))
        (local.set $size) (local.set $value)
        (br_if $invalid (i32.ne (local.get $size) (i32.sub (local.get $count) (i32.const 1))))
        ;; Keep the selected object across interrupt delivery. VALUES-LIST
        ;; already copied the caller's cells when it published the values.
        (block $miss
          (if (i32.gt_u (local.get $count) (i32.const 8))
            (then ,(native-bounded-work-debit-wat '(local.get $offset))))
          (return (extern.convert_any (local.get $value))))
        (loop $service
          (call $native-poll)
          (br_if $service (local.tee $offset (i32.sub (local.get $offset) (i32.const 1)))))
        ;; A foreign caller can still change a vector's backing storage.
        (return (extern.convert_any (call $checked-vector-value (local.get $value))))))
    ;; Absent requests also validate the entire payload.
    (call $native-check-result-spine (local.get $list) (local.get $count))
    (if (i32.ge_u (local.get $index) (local.get $count)) (then (return (ref.null extern))))
    ;; Later positions need a longer walk. Check each cell before accessing it.
    (drop (block $noncons (result (ref null eq))
      (loop $next
        (local.set $cell (br_on_cast_fail $noncons (ref null eq) (ref $cons) (local.get $list)))
        (if (i32.eq (local.get $index) (i32.const 1))
          (then (return (extern.convert_any (call $checked-vector-value
            (struct.get $cons $car (local.get $cell)))))))
        (local.set $list (struct.get $cons $cdr (local.get $cell)))
        (local.set $index (i32.sub (local.get $index) (i32.const 1)))
        (call $native-poll)
        (br $next))
      unreachable)))
  (wat-fail :malformed-form)
  #@(unreachable))

(define-runtime-function $native-captured-extra-list
    (($payload externref) ($count i32)) (externref)
  (:export-raw "native-captured-extra-list")
  (:locals ($value (ref null any)) ($list :nullable-object))
  (wat-fail-when #@(i32.lt_s (local.get $count) (i32.const 4)) :malformed-form)
  #@(local.set $value (any.convert_extern (local.get $payload)))
  #@(if (ref.test (ref $secondary-values) (local.get $value))
    (then (return (extern.convert_any (call $secondary-values-list
      (ref.cast (ref $secondary-values) (local.get $value)) (local.get $count))))))
  #@(local.set $list (call $native-checked-value (local.get $payload)))
  #@(call $native-check-result-spine (local.get $list) (local.get $count))
  #@(extern.convert_any (local.get $list)))

(define-runtime-function $native-int64 (($value i64)) (externref)
  (:export-raw "native-int64")
  #@(extern.convert_any (call $box-int64 (local.get $value))))

(define-runtime-function $native-unbox-int64 (($value externref)) (i64)
  (:export-raw "native-unbox-int64")
  #@(call $scalar-integer-value (ref.as_non_null ,(native-object '(local.get $value)))))

(define-runtime-function $native-check-int64 (($value externref)) (externref)
  (:export-raw "native-check-int64")
  (:locals ($object :nullable-object) ($miss i32))
  #@(local.set $object (call $native-checked-value (local.get $value)))
  #@(call $decode-scalar-integer (local.get $object))
  #@(local.set $miss)
  #@(drop)
  #@(if (local.get $miss)
    (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'fixnum)))))
  #@(local.get $value))

(defun native-object-integer-entry-wat (worker)
  (runtime-wat-sequence
     ;; Keep actual immediate operands immediate without constructing boxes
     ;; merely to call the raw-i64 ABI. This entry adds no poll or values reset.
     #@(if (i32.and (ref.test (ref i31) (any.convert_extern (local.get $left)))
                    (ref.test (ref i31) (any.convert_extern (local.get $right))))
       (then (return (extern.convert_any (call ,worker
         (ref.as_non_null ,(native-object '(local.get $left)))
         (ref.as_non_null ,(native-object '(local.get $right))))))))
     ;; A scalar box still needs a matching integer tag, sign and payload.
     #@(extern.convert_any (call ,worker
       (ref.as_non_null ,(native-object '(call $native-check-int64 (local.get $left))))
       (ref.as_non_null ,(native-object '(call $native-check-int64 (local.get $right))))))))

(defmacro define-native-object-integer-entry (name export worker)
  `(define-runtime-function ,name (($left externref) ($right externref)) (externref)
     (:export-raw ,export)
     (native-object-integer-entry-wat ',worker)))

(define-native-object-integer-entry $native-add-integer "native-add-integer" $iadd)
(define-native-object-integer-entry $native-sub-integer "native-sub-integer" $isub)
(define-native-object-integer-entry $native-mul-integer "native-mul-integer" $imul)

(defun native-integer-fit-wat (function)
  ;; The computed result has wrapped i64 bits. Test whether the mathematical
  ;; result fits before boxing it; the ordinary arithmetic path promotes.
  (runtime-wat-sequence (ecase function
    (+ #@(i64.ge_s (i64.and
          (i64.xor (local.get $left) (local.get $computed))
          (i64.xor (local.get $right) (local.get $computed))) (i64.const 0)))
    (- #@(i64.ge_s (i64.and
          (i64.xor (local.get $left) (local.get $right))
          (i64.xor (local.get $left) (local.get $computed))) (i64.const 0)))
    (* ;; Unsigned magnitudes also represent ABS(MIN-I64). Guard zero before
       ;; division, and allow magnitude 2^63 only for a negative product.
       #@(if (result i32) (i64.eqz (local.get $right)) (then (i32.const 1))
         (else (i64.le_u
           (select (i64.sub (i64.const 0) (local.get $left)) (local.get $left)
             (i64.lt_s (local.get $left) (i64.const 0)))
           (i64.div_u
             (select (i64.const -9223372036854775808) (i64.const 9223372036854775807)
               (i64.lt_s (i64.xor (local.get $left) (local.get $right)) (i64.const 0)))
             (select (i64.sub (i64.const 0) (local.get $right)) (local.get $right)
               (i64.lt_s (local.get $right) (i64.const 0)))))))))))

(defun native-integer-entry-wat (function opcode result &optional checked)
  ;; These scalar entries are selected only for exact standard CL operations.
  ;; Overflow uses the same checked standard arithmetic worker directly.
  (if checked
    (runtime-wat-sequence
      #@(block $overflow
        (local.set $computed (,opcode (local.get $left) (local.get $right)))
        (br_if $overflow (i32.eqz ,(native-integer-fit-wat function)))
        (return (extern.convert_any (call ,result (local.get $computed)))))
      #@(extern.convert_any (call $op (i32.const ,(ecase function (+ 0) (- 1) (* 2)))
        (call $box-int64 (local.get $left)) (call $box-int64 (local.get $right)))))
    #@(extern.convert_any (call ,result (,opcode (local.get $left) (local.get $right))))))

(defmacro define-native-integer-entry (name export function opcode result &optional checked)
  `(define-runtime-function ,name (($left i64) ($right i64)) (externref)
     (:export-raw ,export)
     ,@(when checked '((:locals ($computed i64))))
     ,@(when (member function '(logand logior logxor)) (list '#@(call $native-bit-checkpoints)))
     (native-integer-entry-wat ',function ',opcode ',result ,checked)))

(define-native-integer-entry $native-add-int64 "native-add-int64" + i64.add $box-int64)
(define-native-integer-entry $native-sub-int64 "native-sub-int64" - i64.sub $box-int64)
(define-native-integer-entry $native-mul-int64 "native-mul-int64" * i64.mul $box-int64)
(define-native-integer-entry $native-logand-int64 "native-logand-int64" logand i64.and $int64)
(define-native-integer-entry $native-logior-int64 "native-logior-int64" logior i64.or $int64)
(define-native-integer-entry $native-logxor-int64 "native-logxor-int64" logxor i64.xor $int64)

(define-runtime-function $native-ash-int64
    (($left i64) ($right i64)) (externref)
  (:export-raw "native-ash-int64")
  (:locals ($computed i64))
  #@(if (i64.lt_s (local.get $right) (i64.const 0))
    (then
      ;; Wasm masks shift counts; Lisp saturates an arithmetic right
      ;; shift once every value bit has been shifted out.
      (return (extern.convert_any (call $int64
        (if (result i64) (i64.le_s (local.get $right) (i64.const -64))
          (then (select (i64.const -1) (i64.const 0) (i64.lt_s (local.get $left) (i64.const 0))))
          (else (i64.shr_s (local.get $left) (i64.sub (i64.const 0) (local.get $right))))))))))
  #@(if (i64.eqz (local.get $left)) (then (return (extern.convert_any (call $int (i32.const 0))))))
  #@(if (i64.lt_u (local.get $right) (i64.const 64))
    (then
      (local.set $computed (i64.shl (local.get $left) (local.get $right)))
      (if (i64.eq (i64.shr_s (local.get $computed) (local.get $right)) (local.get $left))
        (then (return (extern.convert_any (call $int64 (local.get $computed))))))))
  ;; Positive shifts that overflow i64 use arbitrary-precision arithmetic.
  #@(extern.convert_any (call $ash-integer-digits
    (call $int64 (local.get $left)) (call $int64 (local.get $right)))))
(define-native-integer-entry $native-add-int64-checked "native-add-int64-checked" + i64.add $box-int64 t)
(define-native-integer-entry $native-sub-int64-checked "native-sub-int64-checked" - i64.sub $box-int64 t)
(define-native-integer-entry $native-mul-int64-checked "native-mul-int64-checked" * i64.mul $box-int64 t)

;; A snapshot carries either its original object (0), an integer with the
;; normal i31/i64 conversion (1), or an integer already in the i64 tier (2).
(define-runtime-function $native-integer-flow-object
    (($bits i64) ($status i32) ($object externref)) (:nullable-object)
  #@(if (i32.eqz (local.get $status))
    (then (return (call $native-checked-value (local.get $object)))))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $status) (i32.const 2))
    (i32.eqz (ref.is_null (local.get $object)))) :malformed-form)
  #@(if (result (ref eq)) (i32.eq (local.get $status) (i32.const 2))
    (then (call $box-int64 (local.get $bits)))
    (else (call $int64 (local.get $bits)))))

(define-runtime-function $native-integer-flow-box
    (($bits i64) ($status i32) ($object externref)) (externref)
  (:export-raw "native-integer-flow-box")
  #@(extern.convert_any (call $native-integer-flow-object
    (local.get $bits) (local.get $status) (local.get $object))))

(defun native-integer-flow-operand-wat (bits status object boxed)
  (runtime-wat-sequence
    #@(if (local.get ,status)
      (then
        ,(wat-fail-when #@(i32.or (i32.gt_u (local.get ,status) (i32.const 2))
          (i32.eqz (ref.is_null (local.get ,object)))) :malformed-form)
        (local.set $wide (i32.or (local.get $wide)
          (i32.or (i32.eq (local.get ,status) (i32.const 2))
            (i64.gt_u (i64.add (local.get ,bits) (i64.const 1073741824)) (i64.const 2147483647))))))
      (else
        (local.set ,boxed (call $native-checked-value (local.get ,object)))
        (local.set $wide (i32.or (local.get $wide) (ref.test (ref $fixnum) (local.get ,boxed))))
        ,(wat-decode-scalar-integer boxed bits '$miss)))))

(define-runtime-function $native-integer-flow
    (($op i32) ($left i64) ($left-status i32) ($left-object externref)
     ($right i64) ($right-status i32) ($right-object externref)) (i64 i32 externref)
  (:export-raw "native-integer-flow")
  (:locals ($a :nullable-object) ($b :nullable-object) ($wide i32) ($computed i64) ($ieee i32))
  #@(local.set $ieee (i32.and (local.get $op) (i32.const 4)))
  #@(local.set $op (i32.xor (local.get $op) (local.get $ieee)))
  (wat-fail-when #@(i32.gt_u (local.get $op) (i32.const 1)) :malformed-form)
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    ,(native-integer-flow-operand-wat '$left '$left-status '$left-object '$a)
    ,(native-integer-flow-operand-wat '$right '$right-status '$right-object '$b)
    (if (i32.eqz (local.get $op))
      (then
        (local.set $computed (i64.add (local.get $left) (local.get $right)))
        (br_if $miss (i32.eqz ,(native-integer-fit-wat '+))))
      (else
        (local.set $computed (i64.sub (local.get $left) (local.get $right)))
        (br_if $miss (i32.eqz ,(native-integer-fit-wat '-)))))
    ;; The arithmetic inputs are immutable snapshots. Service the original
    ;; operation entry before publishing the computed result.
    (if (global.get $thread-active) (then (call $thread-checkpoint)))
    (return (local.get $computed) (i32.add (i32.const 1) (local.get $wide)) (ref.null extern)))
  ;; No checkpoint has run on this path. Reconstruct only missing objects
  ;; and let the ordinary checked operation own the checkpoint and promotion.
  ;; Decoding only overwrites bits when the original object is present.
  #@(local.set $a (call $native-integer-flow-object
    (local.get $left) (local.get $left-status) (local.get $left-object)))
  #@(local.set $b (call $native-integer-flow-object
    (local.get $right) (local.get $right-status) (local.get $right-object)))
  #@(if (local.get $ieee)
    (then (return (i64.const 0) (i32.const 0) (call $native-ieee-binary
      (i32.add (local.get $op) (i32.const ,(1+ (runtime-symbol-id '+))))
      (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))))))
  #@(i64.const 0)
  #@(i32.const 0)
  #@(call $native-call2-checked (call $native-checked-designator (extern.convert_any
      (call $standard-function-code (i32.add (local.get $op) (i32.const ,(1+ (runtime-symbol-id '+)))))))
    (local.get $a) (local.get $b)))

(define-native-integer-entry $native-lt-int64 "native-lt-int64" < i64.lt_s $bool)
(define-native-integer-entry $native-gt-int64 "native-gt-int64" > i64.gt_s $bool)
(define-native-integer-entry $native-le-int64 "native-le-int64" <= i64.le_s $bool)
(define-native-integer-entry $native-ge-int64 "native-ge-int64" >= i64.ge_s $bool)
(define-native-integer-entry $native-eq-int64 "native-eq-int64" = i64.eq $bool)
(define-native-integer-entry $native-ne-int64 "native-ne-int64" /= i64.ne $bool)

(define-runtime-function $simple-vector-slot-index
    (($vector :nullable-object) ($index :nullable-object)) (i32)
  ;; The callers have admitted their operands. Recheck the live trailer
  ;; after any checkpoint before interpreting the vector's physical extent.
  #@(if (ref.test (ref $vector) (local.get $vector))
    (then (return_call $vector-index-in-range (local.get $index)
      (call $vector-length (call $vector-data (local.get $vector))))))
  ;; AREF can continue into a general array worker that extracts a boxed
  ;; subscript. Its logical integer tag alone does not validate its storage.
  #@(if (i32.eqz (ref.test (ref i31) (local.get $index)))
    (then (call $validate-bit-integer-layout (local.get $index))))
  #@(i32.const -1))

(defun native-aref-identity-wat (function write)
  ;; Both callers check the function header at their own observation.
  (wat-fragment #@(ref.eq ,function (array.get $objects (global.get $canonical-builtin-functions)
    (i32.add (i32.const ,(* 2 (runtime-symbol-id 'aref))) ,write)))))

;; Each in-bounds fixed access owns one entry checkpoint. Probe without
;; signaling, then debit only if it cannot service Lisp. No path after a
;; debit resumes outer dispatch. Due service and misses take the original
;; entry, which can observe changes to the shape or backing before access.
(define-runtime-function $native-direct-aref
    (($function externref) ($value externref) ($array externref) ($index i32) ($write i32))
    (externref)
  (:locals ($data (ref null any)) ($packed (ref $packed-vector)) ($vector (ref $vector))
           ($element :nullable-object) ($kind i32) ($length i32) ($header (ref $array)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (if (local.get $write)
      (then
        ;; A failed probe must leave argument conditions and pending work to CALL3.
        (br_if $miss (i32.ne (call $native-function-header-code (any.convert_extern (local.get $function)))
          (i32.const ,(- -1 (runtime-symbol-id 'aref)))))
        (br_if $miss (i32.eqz ,(native-aref-identity-wat
          '(ref.cast (ref $obj) (any.convert_extern (local.get $function))) '(i32.const 1))))
        (br_if $miss (i32.eqz (call $lisp-value-p (any.convert_extern (local.get $value)))))
        (local.set $element (ref.cast (ref null eq) (any.convert_extern (local.get $value))))))
    (local.set $data (any.convert_extern (local.get $array)))
    (block $accessed
      ;; On an adjustable or displaced vector, resolve the live extent and
      ;; backing in this call. The ordinary call owns rank and subscript errors.
      (if (ref.test (ref $array) (local.get $data))
        (then
          (local.set $header (ref.cast (ref $array) (local.get $data)))
          (local.set $length (call $array-rank1-header-dimension (local.get $header)))
          (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
            (i32.ge_u (local.get $index) (local.get $length))))
          ,(native-bounded-work-debit-wat '(i32.const 1))
          (local.set $element (call $array-header-element (local.get $header) (local.get $length) (local.get $index)
            (local.get $element) (local.get $write)))
          (br $accessed)))
      (if (ref.test (ref $packed-vector) (local.get $data))
        (then
          (local.set $packed (ref.cast (ref $packed-vector) (local.get $data)))
          (local.set $kind (call $packed-kind (local.get $packed)))
          (local.set $length (call $packed-capacity (local.get $packed)))
          (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
            (i32.ge_u (local.get $index) (local.get $length))))
          ,(native-bounded-work-debit-wat '(i32.const 1))
          (local.set $element (call $array-packed-element
            (local.get $kind) (local.get $packed) (local.get $index)
            (local.get $element) (local.get $write))))
        (else
          (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $data))))
          (local.set $vector (ref.cast (ref $vector) (local.get $data)))
          (local.set $length (call $vector-shape-length (local.get $vector)))
          (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
            (i32.ge_u (local.get $index) (local.get $length))))
          ,(native-bounded-work-debit-wat '(i32.const 1))
          (if (local.get $write)
            (then (array.set $vector (local.get $vector) (local.get $index) (local.get $element)))
            (else (local.set $element (call $checked-vector-value
              (array.get $vector (local.get $vector) (local.get $index)))))))))
    (call $clear-values)
    (return (extern.convert_any (local.get $element))))
  #@(if (local.get $write)
    (then (return_call $native-call3
      (local.get $function) (local.get $value) (local.get $array) (extern.convert_any (call $int (local.get $index))))))
  #@(return_call $native-standard-call2 (i32.const ,(1+ (runtime-symbol-id 'aref)))
    (local.get $array) (extern.convert_any (call $int (local.get $index)))))

(define-runtime-function $native-aref-checked (($array externref) ($index externref)) (externref)
  (:export-raw "native-aref-checked")
  #@(if (ref.test (ref i31) (any.convert_extern (local.get $index)))
    (then (return_call $native-aref-i31-index (local.get $array)
      (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $index)))))))
  #@(return_call $native-standard-call2 (i32.const ,(1+ (runtime-symbol-id 'aref)))
    (local.get $array) (local.get $index)))

(define-runtime-function $native-packed-index-layout (($array externref)) (i32 i32 i32 i32)
  (:export-raw "native-packed-index-layout")
  (:locals ($data (ref $packed-vector)))
  ;; A zero extent declines without signaling, including before a zero-trip
  ;; loop. Extent, kind and backing cannot change. HASH is checked at access.
  #@(if (i32.eqz (ref.test (ref $packed-vector) (any.convert_extern (local.get $array))))
    (then (return (i32.const 0) (i32.const 0) (i32.const 0) (i32.const 0))))
  #@(local.set $data (ref.cast (ref $packed-vector) (any.convert_extern (local.get $array))))
  #@(return_call $native-packed-kind-layout (call $packed-kind (local.get $data))
    (call $packed-capacity (local.get $data))))

(define-runtime-function $native-set-aref-checked
    (($function externref) ($value externref) ($array externref) ($index externref)) (externref)
  (:export-raw "native-set-aref-checked")
  #@(if (ref.test (ref i31) (any.convert_extern (local.get $index)))
    (then (return_call $native-direct-aref (local.get $function) (local.get $value) (local.get $array)
      (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $index)))) (i32.const 1))))
  #@(return_call $native-call3 (local.get $function) (local.get $value)
    (local.get $array) (local.get $index)))

(define-runtime-function $native-svref (($vector externref) ($index externref)) (externref)
  (:export-raw "native-svref")
  (:locals ($data :nullable-object) ($subscript :nullable-object) ($slot i32))
  #@(local.set $data (call $native-checked-value (local.get $vector)))
  #@(local.set $subscript (call $native-checked-value (local.get $index)))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(local.set $slot (call $simple-vector-slot-index (local.get $data) (local.get $subscript)))
  #@(if (i32.ge_s (local.get $slot) (i32.const 0))
    (then (return (extern.convert_any (call $checked-vector-value
      (array.get $vector (ref.cast (ref $vector) (local.get $data)) (local.get $slot)))))))
  #@(return_call $native-primary-apply-external
    (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'svref)) (i32.const 0))
    (call $cons2 (local.get $data) (local.get $subscript) (ref.null eq))))

(define-runtime-function $native-set-svref
    (($value externref) ($vector externref) ($index externref)) (externref)
  (:export-raw "native-set-svref")
  (:locals ($element :nullable-object) ($data :nullable-object) ($subscript :nullable-object) ($slot i32))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(local.set $element (call $native-checked-value (local.get $value)))
  #@(local.set $data (call $native-checked-value (local.get $vector)))
  #@(local.set $subscript (call $native-checked-value (local.get $index)))
  #@(local.set $slot (call $simple-vector-slot-index (local.get $data) (local.get $subscript)))
  #@(if (i32.ge_s (local.get $slot) (i32.const 0))
    (then
      (array.set $vector (ref.cast (ref $vector) (local.get $data)) (local.get $slot) (local.get $element))
      (return (local.get $value))))
  #@(return_call $native-primary-apply-external
    (call $canonical-builtin-function (i32.const ,(runtime-symbol-id 'svref)) (i32.const 1))
    (call $cons (local.get $element) (call $cons2 (local.get $data) (local.get $subscript) (ref.null eq)))))

(define-runtime-function $native-vector-ref (($vector externref) ($index externref)) (externref)
  (:export-raw "native-vector-ref")
  #@(extern.convert_any (call $vector-ref (any.convert_extern (local.get $vector))
    (any.convert_extern (local.get $index)))))

(define-runtime-function $native-vector-ref-constant (($vector externref) ($index i32)) (externref)
  (:export-raw "native-vector-ref-constant")
  #@(extern.convert_any (call $vector-ref-constant (any.convert_extern (local.get $vector)) (local.get $index))))

(define-runtime-function $native-vector-set (($vector externref) ($index externref) ($value externref)) (externref)
  (:export-raw "native-vector-set")
  #@(extern.convert_any (call $vector-set (any.convert_extern (local.get $vector))
    (any.convert_extern (local.get $index)) (any.convert_extern (local.get $value)))))

(define-runtime-function $native-vector-set-constant (($vector externref) ($index i32) ($value externref)) (externref)
  (:export-raw "native-vector-set-constant")
  #@(extern.convert_any (call $vector-set-constant (any.convert_extern (local.get $vector)) (local.get $index)
    (any.convert_extern (local.get $value)))))

(defun native-vector-index64-wat (original operands checkpoint)
  ;; Inspect the physical shape and full subscript before any debit. Service
  ;; and all misses reach the boxed entry with its original validation order.
  (runtime-wat-sequence
    #@(block $miss
      (local.set $raw (any.convert_extern (local.get $vector)))
      (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $raw))))
      (local.set $data (ref.cast (ref $vector) (local.get $raw)))
      (local.set $slot (call $array-rank1-index64
        (call $vector-shape-length (local.get $data)) (local.get $index)))
      (br_if $miss (i32.lt_s (local.get $slot) (i32.const 0)))
      ,(if checkpoint (native-bounded-work-debit-wat '(i32.const 1)) (wat-fragment ""))
      ,(wat-fragment
         (if (member '$value operands)
             #@(return (block (result externref)
                 (array.set $vector (local.get $data) (local.get $slot)
                   (call $native-checked-value (local.get $value)))
                 (local.get $value)))
             #@(return (extern.convert_any (call $checked-vector-value
                 (array.get $vector (local.get $data) (local.get $slot))))))))
    (wat-string `(return_call ,original
      ,@(loop for name in operands collect
          (if (eq name '$index) '(call $native-int64 (local.get $index)) `(local.get ,name)))))))

(defmacro define-native-vector-index64 (name export original operands &optional checkpoint)
  `(define-runtime-function ,name
       ,(loop for operand in operands collect (list operand (if (eq operand '$index) 'i64 'externref))) (externref)
     (:export-raw ,export)
     (:locals ($raw (ref null any)) ($data (ref $vector)) ($slot i32))
     (native-vector-index64-wat ',original ',operands ,checkpoint)))

(define-native-vector-index64 $native-svref64 "native-svref64" $native-svref ($vector $index) t)
(define-native-vector-index64 $native-set-svref64 "native-set-svref64" $native-set-svref ($value $vector $index) t)
(define-native-vector-index64 $native-vector-ref64 "native-vector-ref64" $native-vector-ref ($vector $index))
(define-native-vector-index64 $native-vector-set64 "native-vector-set64" $native-vector-set ($vector $index $value))

(define-runtime-function $native-vector-value (($value externref)) (externref)
  (:export-raw "native-vector-value")
  #@(extern.convert_any (call $native-checked-value (local.get $value))))

;; A successful bit is never NIL. No call to Lisp or poll can occur here.
(define-runtime-function $packed-bit-ref
    (($array :nullable-object) ($index :nullable-object)) (:nullable-object)
  (:locals ($wide i64) ($length i32))
  #@(block $miss
    ,(wat-decode-ranked-coordinate '$index '$wide '$miss)
    (local.set $length (call $array-numeric-capacity (i32.const 2) (local.get $array)))
    (br_if $miss (i32.or (i32.lt_s (local.get $length) (i32.const 0))
      (i64.ge_u (local.get $wide) (i64.extend_i32_u (local.get $length)))))
    (return (ref.i31 (i32.wrap_i64 (call $array-slot-get
      (call $packed-blocks (local.get $array)) (i32.wrap_i64 (local.get $wide)) (i32.const 0))))))
  #@(ref.null eq))

(define-runtime-function $checked-sbit-ref
    (($array :nullable-object) ($index :nullable-object)) (:nullable-object)
  (:locals ($bit :nullable-object) ($rank i32))
  #@(local.set $bit (call $packed-bit-ref (local.get $array) (local.get $index)))
  #@(if (i32.eqz (ref.is_null (local.get $bit))) (then (return (local.get $bit))))
  #@(call $array-bit-check (local.get $array) (i32.const 1))
  (wat-fail-when #@(i32.ne (local.tee $rank (call $array-rank-value (local.get $array))) (i32.const 1))
    :wrong-arity :array-subscript #@(call $cons2 (ref.null eq) (call $int (i32.const 1))
      (call $cons (call $int (local.get $rank)) (ref.null eq))))
  #@(call $array-element (local.get $array) (local.get $index) (ref.null eq) (i32.const 0)))

(define-runtime-function $checked-sbit-raw (($array :nullable-object) ($index :nullable-object)) (i64)
  (:locals ($i i64) ($length i32))
  #@(if (call $scalar-integer-p (local.get $index))
    (then
      (call $validate-bit-integer-layout (local.get $index))
      (local.set $length (call $array-numeric-capacity (i32.const 2) (local.get $array)))
      (local.set $i (call $scalar-integer-value (local.get $index)))
      (if (i32.and (i32.ge_s (local.get $length) (i32.const 0)) (i64.lt_u (local.get $i) (i64.extend_i32_u (local.get $length))))
        (then (return (call $array-slot-get (call $packed-blocks (local.get $array)) (i32.wrap_i64 (local.get $i)) (i32.const 0)))))))
  #@(call $scalar-integer-value (call $checked-sbit-ref (local.get $array) (local.get $index))))

(define-runtime-function $native-sbit-raw (($array externref) ($index externref)) (i64)
  (:export-raw "native-sbit-raw")
  #@(call $checked-sbit-raw (call $native-checked-value (local.get $array)) (call $native-checked-value (local.get $index))))

;; Reject foreign references before decoding. The checked workers validate
;; Lisp layout, including private arrays and the live physical capacity.
(defun native-inline-array-access-wat (worker operands &rest extra)
  (runtime-wat-sequence
    #@(block $malformed (result (ref null any))
      (return (extern.convert_any (call ,worker
        ,@(loop for name in operands collect
            `(br_on_cast_fail $malformed (ref null any) (ref null eq) (any.convert_extern (local.get ,name))))
        ,@extra))))
    #@(drop)
    (wat-fail :malformed-form)
    #@(unreachable)))

(define-runtime-function $native-sbit-ref-inline (($array externref) ($index externref)) (externref)
  (:export-raw "native-sbit-ref-inline")
  (native-inline-array-access-wat '$checked-sbit-ref '($array $index)))

(define-runtime-function $native-row-major-ref-inline (($array externref) ($index externref)) (externref)
  (:export-raw "native-row-major-ref-inline")
  ;; ARRAY-ELEMENT resolves live displacement against the physical extent.
  (native-inline-array-access-wat '$array-element '($array $index) '(ref.null eq) '(i32.const 0)))

(define-runtime-function $checked-row-major-set
    (($value :nullable-object) ($array :nullable-object) ($index :nullable-object)) (:nullable-object)
  ;; Retain the checked array/index boundary and live displacement resolution.
  ;; The ordinary representation store validates specialized element values
  ;; before writing, and returns exactly the supplied value.
  #@(call $array-element (local.get $array) (local.get $index)
    (local.get $value) (i32.const 1)))

(define-runtime-function $native-row-major-set-inline
    (($value externref) ($array externref) ($index externref)) (externref)
  (:export-raw "native-row-major-set-inline")
  (native-inline-array-access-wat '$checked-row-major-set '($value $array $index)))

(define-runtime-function $native-character-code-inline (($character externref)) (externref)
  (:export-raw "native-character-code-inline")
  (:locals ($header (ref $obj)))
  ;; A checked Unicode scalar fits i31. Retain the ordinary Lisp condition
  ;; for noncharacters and the value boundary for arbitrary raw references.
  #@(drop (block $other (result (ref null any))
    (local.set $header (br_on_cast_fail $other (ref null any) (ref $obj)
      (any.convert_extern (local.get $character))))
    (if (i32.eq ,(wat-header-kind '(local.get $header)) (i32.const 16))
      (then (return (extern.convert_any (ref.i31 (call $array-checked-character-code
        (struct.get $obj $n (local.get $header))))))))
    (ref.null any)))
  #@(extern.convert_any (call $int (call $character-code (call $native-checked-value (local.get $character))))))

(define-runtime-function $native-character-ref-inline (($string externref) ($index externref)) (externref)
  (:export-raw "native-character-ref-inline")
  (:locals ($position i32) ($text :nullable-object) ($subscript :nullable-object) ($data :nullable-object))
  ;; A bounded flat-string read is a representation operation. Displaced,
  ;; adjustable and fill-pointer strings use the ordinary array implementation;
  ;; CHAR must use the capacity rather than the fill pointer.
  #@(local.set $text (call $native-checked-value (local.get $string)))
  #@(local.set $subscript (call $native-checked-value (local.get $index)))
  #@(if (i32.and (i32.eq (call $tag (local.get $text)) (i32.const 10))
            (ref.test (ref i31) (local.get $subscript)))
        (then
          (local.set $position (i31.get_s (ref.cast (ref i31) (local.get $subscript))))
          (local.set $data (local.get $text))
          ,(wat-fail-when #@(ref.is_null (local.get $data)) :malformed-form)
          (if (i32.lt_u (local.get $position) (call $simple-string-length (local.get $data)))
            (then (return (extern.convert_any
              (call $node (i32.const 16)
                (call $array-checked-character-code (call $simple-string-code (local.get $data) (local.get $position)))
                (ref.null eq) (ref.null eq) (ref.null eq))))))))
  #@(call $native-check-aref-miss (local.get $text) (local.get $subscript))
  #@(extern.convert_any (call $character-element (local.get $text)
    (local.get $subscript) (ref.null eq) (i32.const 0))))

(define-runtime-function $native-make-character-vector-inline (($size externref)) (externref)
  (:export-raw "native-make-character-vector-inline")
  (:locals ($n i32))
  #@(if (ref.test (ref i31) ,(native-object '(local.get $size)))
    (then
      (local.set $n (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $size)))))
      (if (i32.le_u (local.get $n) (i32.const 536870910))
        (then (return (extern.convert_any (call $simple-string-new (local.get $n) (i32.const 0) (i32.const 0))))))))
  #@(extern.convert_any (call $make-string-native ,(native-object '(local.get $size))
    (call $node (i32.const 16) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq)) (i32.const 0))))

(define-runtime-function $native-make-string-inline (($size externref)) (externref)
  (:export-raw "native-make-string-inline")
  ;; MIRICL's chosen MAKE-STRING default is #\Space. Unlike uninitialized
  ;; MAKE-ARRAY storage, these characters are observable immediately.
  #@(extern.convert_any (call $make-string-native ,(native-object '(local.get $size))
    (call $node (i32.const 16) (i32.const 32) (ref.null eq) (ref.null eq) (ref.null eq)) (i32.const 0))))

(define-runtime-function $native-make-vector-inline (($size externref) ($initial externref)) (externref)
  (:export-raw "native-make-vector-inline")
  ;; The default MAKE-ARRAY element type and absent layout keywords produce a
  ;; simple general vector. Share the ordinary checked allocation primitive.
  #@(extern.convert_any (call $make-vector-native
    ,(native-object '(local.get $size)) ,(native-object '(local.get $initial)))))

(define-runtime-function $native-code-character-inline (($code externref)) (externref)
  (:export-raw "native-code-character-inline")
  (:locals ($n i32))
  #@(block $validated
    (if (ref.test (ref i31) (any.convert_extern (local.get $code)))
      (then
        (local.set $n (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $code)))))
        (br_if $validated (i32.le_u (local.get $n) (i32.const 1114111)))))
    (local.set $n (call $bounded-index (call $native-checked-value (local.get $code)) (i32.const 1114111))))
  #@(if (i32.and (i32.ge_u (local.get $n) (i32.const 55296))
                 (i32.le_u (local.get $n) (i32.const 57343)))
    (then (return (ref.null extern))))
  #@(extern.convert_any (call $node (i32.const 16) (local.get $n)
    (ref.null eq) (ref.null eq) (ref.null eq))))

(define-runtime-function $native-simple-character-set-inline
    (($value externref) ($string externref) ($index i64)) (externref)
  (:export-raw "native-simple-character-set-inline")
  (:locals ($data :nullable-object))
  #@(local.set $data ,(native-object '(local.get $string)))
  ;; The proof removes representation checks, while the unsigned comparison
  ;; keeps negative, large and out-of-bounds indexes on the Lisp error path.
  ;; Empty NIL-element strings are simple strings with no character backing.
  #@(if (ref.test (ref $packed-vector) (local.get $data))
    (then
      (if (i64.lt_u (local.get $index) (i64.extend_i32_u (call $simple-string-length (local.get $data))))
        (then
          (call $simple-string-set-code (local.get $data) (i32.wrap_i64 (local.get $index))
            (call $character-code ,(native-object '(local.get $value))))
          (return (local.get $value))))))
  #@(extern.convert_any (call $character-element ,(native-object '(local.get $string))
    (call $int64 (local.get $index)) ,(native-object '(local.get $value)) (i32.const 1))))

(define-runtime-function $native-character-set-inline
    (($value externref) ($string externref) ($index externref)) (externref)
  (:export-raw "native-character-set-inline")
  (:locals ($text :nullable-object) ($data :nullable-object) ($position i32))
  #@(local.set $text ,(native-object '(local.get $string)))
  #@(if (i32.and (i32.eq (call $tag (local.get $text)) (i32.const 10))
                 (ref.test (ref i31) ,(native-object '(local.get $index))))
    (then
      (local.set $position (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $index)))))
      (local.set $data (local.get $text))
      (if (i32.lt_u (local.get $position) (call $simple-string-length (local.get $data)))
        (then
          (call $simple-string-set-code (local.get $data) (local.get $position)
            (if (result i32) (i32.eq (call $tag ,(native-object '(local.get $value))) (i32.const 16))
              (then (call $value-n ,(native-object '(local.get $value))))
              (else (call $character-code ,(native-object '(local.get $value))))))
          (return (local.get $value))))))
  #@(extern.convert_any (call $character-element
    ,(native-object '(local.get $string)) ,(native-object '(local.get $index))
    ,(native-object '(local.get $value)) (i32.const 1))))

(define-runtime-function $native-character-set-code-inline
    (($code i32) ($string externref) ($index externref)) ()
  (:export-raw "native-character-set-code-inline")
  (:locals ($text :nullable-object) ($subscript :nullable-object)
           ($data :nullable-object) ($position i64))
  #@(local.set $text (call $native-checked-value (local.get $string)))
  #@(local.set $subscript (call $native-checked-value (local.get $index)))
  #@(local.set $code (call $array-checked-character-code (local.get $code)))
  #@(block $miss
    (br_if $miss (i32.ne (call $tag (local.get $text)) (i32.const 10)))
    ,(wat-decode-scalar-integer '$subscript '$position '$miss)
    (local.set $data (local.get $text))
    (br_if $miss (ref.is_null (local.get $data)))
    (br_if $miss (i64.ge_u (local.get $position) (i64.extend_i32_u (call $simple-string-length (local.get $data)))))
    (if (ref.test (ref $fixnum) (local.get $subscript))
      (then (call $validate-bit-integer-layout (local.get $subscript))))
    (call $simple-string-set-code (local.get $data) (i32.wrap_i64 (local.get $position)) (local.get $code))
    (return))
  #@(call $native-check-aref-miss (local.get $text) (local.get $subscript))
  #@(drop (call $character-element (local.get $text) (local.get $subscript)
    (call $node (i32.const 16) (local.get $code) (ref.null eq) (ref.null eq) (ref.null eq)) (i32.const 1))))

(define-runtime-function $native-character-code-at-inline (($string externref) ($index externref)) (externref)
  (:export-raw "native-character-code-at-inline")
  #@(extern.convert_any (call $int64
    (call $native-character-code-at-unboxed-inline (local.get $string) (local.get $index)))))

(define-runtime-function $native-character-code-at64-inline (($string externref) ($index i64)) (externref)
  (:export-raw "native-character-code-at64-inline")
  #@(extern.convert_any (call $int64
    (call $native-character-code-at64-unboxed-inline (local.get $string) (local.get $index)))))

(define-runtime-function $native-character-code-at-unboxed-inline (($string externref) ($index externref)) (i64)
  (:export-raw "native-character-code-at-unboxed-inline")
  (:locals ($subscript :nullable-object))
  #@(local.set $subscript (call $native-checked-value (local.get $index)))
  #@(if (call $scalar-integer-p (local.get $subscript))
    (then (call $validate-bit-integer-layout (local.get $subscript))
      (return_call $native-character-code-at64-unboxed-inline (local.get $string)
        (call $scalar-integer-value (local.get $subscript)))))
  #@(call $native-unbox-int64
    (call $native-character-code-inline
      (call $native-character-ref-inline (local.get $string) (local.get $index)))))

(define-runtime-function $native-character-code-at64-unboxed-inline (($string externref) ($index i64)) (i64)
  (:export-raw "native-character-code-at64-unboxed-inline")
  (:locals ($text :nullable-object) ($data :nullable-object))
  ;; Canonical CHAR followed only by canonical CHAR-CODE needs no character
  ;; object. Keep CHAR's checked capacity/index behavior and the general view
  ;; fallback, including errors, at the original element-read instruction.
  #@(local.set $text (call $native-checked-value (local.get $string)))
  #@(if (i32.eq (call $tag (local.get $text)) (i32.const 10))
        (then
          (local.set $data (local.get $text))
          ,(wat-fail-when #@(ref.is_null (local.get $data)) :malformed-form)
          ;; Full-width unsigned comparison rejects negatives and oversized
          ;; values before the narrowing conversion used for array indexing.
          (if (i64.lt_u (local.get $index) (i64.extend_i32_u (call $simple-string-length (local.get $data))))
            (then (return (i64.extend_i32_u
              (call $simple-string-code (local.get $data) (i32.wrap_i64 (local.get $index)))))))))
  #@(call $native-unbox-int64
    (call $native-character-code-inline
      (call $native-character-ref-inline (local.get $string) (extern.convert_any (call $int64 (local.get $index)))))))

(define-runtime-function $native-car-list-inline (($list externref)) (externref)
  (:export-raw "native-car-list-inline")
  #@(if (ref.is_null ,(native-object '(local.get $list))) (then (return (ref.null extern))))
  #@(extern.convert_any (struct.get $cons $car
    (ref.cast (ref $cons) ,(native-object '(local.get $list))))))

(define-runtime-function $native-cdr-inline-checked (($list externref)) (externref)
  (:export-raw "native-cdr-inline-checked")
  #@(extern.convert_any (call $cdr ,(native-object '(local.get $list)))))

(define-runtime-function $native-cdr-list-inline (($list externref)) (externref)
  (:export-raw "native-cdr-list-inline")
  #@(if (ref.is_null ,(native-object '(local.get $list))) (then (return (ref.null extern))))
  #@(extern.convert_any (struct.get $cons $cdr
    (ref.cast (ref $cons) ,(native-object '(local.get $list))))))

(define-runtime-function $native-boolean (($value i32)) (externref)
  (:export-raw "native-boolean")
  #@(extern.convert_any (call $bool (local.get $value))))

(define-runtime-function $native-eq-inline (($left externref) ($right externref)) (externref)
  (:export-raw "native-eq-inline")
  #@(extern.convert_any (call $bool (call $native-eq-test (local.get $left) (local.get $right)))))

(define-runtime-function $native-eq-test (($left externref) ($right externref)) (i32)
  (:export-raw "native-eq-test")
  (:locals ($header (ref $obj)))
  ;; Even identical references can be private arrays or malformed Lisp values.
  #@(ref.eq ,(native-call-operand-wat '$left) ,(native-call-operand-wat '$right)))

(define-runtime-function $native-js-eq-test (($left externref) ($right externref)) (i32)
  (:export-raw "native-js-eq-test")
  (:locals ($header (ref $obj)))
  #@(return_call $javascript-reference-eq
    ,(native-call-operand-wat '$left) ,(native-call-operand-wat '$right)))

(define-runtime-function $native-eql-test (($left externref) ($right externref)) (i32)
  (:export-raw "native-eql-test")
  (:locals ($a :nullable-object) ($b :nullable-object) ($kind i32))
  ;; The EQ casts reject foreign references. A physical i31 pair needs no
  ;; tag checks. Otherwise TAG checks Lisp shape before comparing identity.
  #@(block $malformed (result (ref null any))
    (local.set $a (br_on_cast_fail $malformed (ref null any) (ref null eq)
      (any.convert_extern (local.get $left))))
    (local.set $b (br_on_cast_fail $malformed (ref null any) (ref null eq)
      (any.convert_extern (local.get $right))))
    (if ,(wat-i31-pair-p '$a '$b) (then (return (ref.eq (local.get $a) (local.get $b)))))
    (local.set $kind (call $tag (local.get $a)))
    (if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
    (if (i32.ne (local.get $kind) (call $tag (local.get $b))) (then (return (i32.const 0))))
    (return_call $eql-same-tag (local.get $a) (local.get $b) (local.get $kind)))
  #@(drop)
  (wat-fail :malformed-form)
  #@(unreachable))

(define-runtime-function $native-eql-inline (($left externref) ($right externref)) (externref)
  (:export-raw "native-eql-inline")
  #@(extern.convert_any (call $bool (call $native-eql-test (local.get $left) (local.get $right)))))

(define-runtime-function $native-length-inline (($sequence externref)) (externref)
  (:export-raw "native-length-inline")
  (:locals ($list :nullable-object) ($size :nullable-object))
  #@(if (i32.eq (call $tag ,(native-object '(local.get $sequence))) (i32.const 10))
    (then (return (extern.convert_any (call $int (call $simple-string-length ,(native-object '(local.get $sequence))))))))
  #@(local.set $list ,(native-object '(local.get $sequence)))
  #@(if (ref.test (ref null $cons) (local.get $list))
    (then (local.set $size (call $public-list-length (local.get $list)))
      (if (ref.is_null (local.get $size))
        (then (call $type-fail-detail (local.get $list) (call $symbol-value ,(clos-library-reference '%proper-list-type))
          (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :circular-list))))
      (return (extern.convert_any (local.get $size)))))
  #@(extern.convert_any (call $int (call $proper-sequence-length
    ,(native-object '(local.get $sequence))))))

(define-runtime-function $native-list-length-inline (($value externref)) (externref)
  (:export-raw "native-list-length-inline")
  #@(extern.convert_any (call $public-list-length ,(native-object '(local.get $value)))))

(define-runtime-function $checked-vector-length (($vector (ref null any))) (:nullable-object)
  (:locals ($data :nullable-object) ($size i32) ($header (ref $array)))
  #@(local.set $data (call $checked-vector-value (local.get $vector)))
  #@(if (ref.test (ref $array) (local.get $data))
    (then
      (local.set $header (ref.cast (ref $array) (local.get $data)))
      (local.set $size (call $array-rank1-header-dimension (local.get $header)))
      (if (i32.lt_s (local.get $size) (i32.const 0))
        (then (call $list-type-error (local.get $data) (i32.const ,(runtime-symbol-id 'vector)))))
      (if (i32.ge_s (struct.get $array $fill (local.get $header)) (i32.const 0))
        (then (local.set $size (struct.get $array $fill (local.get $header))))))
    (else
      ;; The boundary already checked the complete flat layout and its extent.
      (if (ref.test (ref $packed-vector) (local.get $data))
        (then (local.set $size (call $packed-length (local.get $data))))
        (else
          (if (i32.eqz (ref.test (ref $vector) (local.get $data)))
            (then (call $list-type-error (local.get $data) (i32.const ,(runtime-symbol-id 'vector)))))
          (local.set $size (call $vector-length (ref.cast (ref $vector) (local.get $data))))))))
  #@(ref.i31 (local.get $size)))

(define-runtime-function $native-vector-length-inline (($vector externref)) (externref)
  (:export-raw "native-vector-length-inline")
  #@(extern.convert_any (call $checked-vector-length (any.convert_extern (local.get $vector)))))

(define-runtime-function $native-gethash-inline
    (($key externref) ($table externref) ($default externref) ($full i32)) (externref)
  (:export-raw "native-gethash-inline")
  (:locals ($present i32) ($value :nullable-object))
  #@(call $hash-lookup (call $native-checked-value (local.get $key))
    (call $native-checked-value (local.get $table)) (call $native-checked-value (local.get $default)))
  #@(local.set $present) #@(local.set $value)
  #@(if (local.get $full)
    (then (local.set $value (call $cons (local.get $value)
      (call $cons (call $bool (local.get $present)) (ref.null eq))))))
  #@(extern.convert_any (local.get $value)))

(define-runtime-function $checked-gethash-primary (($key :nullable-object) ($table :nullable-object)) (:nullable-object)
  (:locals ($value :nullable-object) ($values :nullable-object) ($count i32))
  ;; User hash predicates can return extra values. A primary-only lookup must
  ;; not expose those through a raw runtime caller's pending value packet.
  #@(local.set $values (call $extra-value-list))
  #@(local.set $count (global.get $value-count))
  #@(local.set $value (call $hash-lookup-value (local.get $key) (local.get $table)))
  #@(global.set $extra-values (local.get $values))
  #@(global.set $value-count (local.get $count))
  #@(local.get $value))

(define-runtime-function $native-gethash-primary-inline (($key externref) ($table externref)) (externref)
  (:export-raw "native-gethash-primary-inline")
  #@(extern.convert_any (call $checked-gethash-primary
    (call $native-checked-value (local.get $key)) (call $native-checked-value (local.get $table)))))

(define-runtime-function $native-puthash-inline
    (($value externref) ($key externref) ($table externref)) (externref)
  (:export-raw "native-puthash-inline")
  #@(extern.convert_any (call $puthash-native (call $native-checked-value (local.get $key))
    (call $native-checked-value (local.get $table)) (call $native-checked-value (local.get $value)))))

(define-runtime-function $native-consp-inline (($value externref)) (externref)
  (:export-raw "native-consp-inline")
  #@(extern.convert_any (call $bool (call $checked-consp
    (any.convert_extern (local.get $value))))))

(define-runtime-function $native-consp-test (($value externref)) (i32)
  (:export-raw "native-consp-test")
  #@(return_call $checked-consp (any.convert_extern (local.get $value))))

(define-runtime-function $native-simple-vector-p-inline (($value externref)) (externref)
  (:export-raw "native-simple-vector-p-inline")
  #@(extern.convert_any (call $bool (i32.eq
    (call $tag ,(native-object '(local.get $value))) (i32.const 34)))))

(define-runtime-function $native-vector-p-inline (($value externref)) (externref)
  (:export-raw "native-vector-p-inline")
  ;; Rank is fixed for an array's lifetime, including across ADJUST-ARRAY.
  ;; The canonical predicate is total, so arbitrary Lisp objects are valid.
  #@(extern.convert_any (call $bool (call $vectorp-native
    ,(native-object '(local.get $value))))))

(define-runtime-function $native-string-p-inline (($value externref)) (externref)
  (:export-raw "native-string-p-inline")
  ;; This uses the same representation predicate as ordinary STRINGP, covering
  ;; displaced/adjustable strings and the empty NIL-element string subtype.
  #@(extern.convert_any (call $bool (call $stringp-native
    ,(native-object '(local.get $value))))))

(define-runtime-function $native-integer-length-inline (($value externref)) (externref)
  (:export-raw "native-integer-length-inline")
  #@(extern.convert_any (call $integer-bit-measure
    (any.convert_extern (local.get $value)) (i32.const 1))))

(define-runtime-function $native-ash-general-inline (($value externref) ($count externref)) (externref)
  (:export-raw "native-ash-general-inline")
  #@(extern.convert_any (call $ash-native
    (any.convert_extern (local.get $value)) (any.convert_extern (local.get $count)))))

(define-runtime-function $native-logand-general-inline (($left externref) ($right externref)) (externref)
  (:export-raw "native-logand-general-inline")
  #@(return_call $native-standard-call2 (i32.const ,(1+ (runtime-symbol-id 'logand)))
    (local.get $left) (local.get $right)))

(define-runtime-function $native-zero-inline (($value externref)) (externref)
  (:export-raw "native-zero-inline")
  #@(if (ref.test (ref i31) ,(native-object '(local.get $value)))
    (then (return (extern.convert_any (call $bool (i32.eqz
      (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $value))))))))))
  #@(extern.convert_any (call $bool (call $zero
    (call $numeric-argument ,(native-object '(local.get $value))
      (i32.const ,(runtime-symbol-id 'zerop)) (i32.const 1) (i32.const 1))))))

(define-runtime-function $ordered-compare-native
    (($left :nullable-object) ($right :nullable-object) ($mode i32)) (:nullable-object)
  (:locals ($id i32))
  ;; The emitted modes are in the same order as <, >, <= and >=.
  (wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 3)) :malformed-form)
  #@(local.set $id (i32.add (i32.const ,(runtime-symbol-id '<)) (local.get $mode)))
  #@(call $bool (call $numeric-pair-test (local.get $id) (local.get $left) (local.get $right)
    (call $numeric-argument-tag (local.get $left) (local.get $id) (i32.const 1) (i32.const 0))
    (call $numeric-argument-tag (local.get $right) (local.get $id) (i32.const 2) (i32.const 0)))))

(define-runtime-function $native-ordered-compare-inline
    (($left externref) ($right externref) ($mode i32)) (externref)
  (:export-raw "native-ordered-compare-inline")
  (:locals ($a i32) ($b i32))
  ;; Actual i31 operands are real integers throughout their signed range.
  ;; Other representations and modes retain the checked general comparison.
  #@(if (i32.and (i32.le_u (local.get $mode) (i32.const 3))
          (i32.and (ref.test (ref i31) ,(native-object '(local.get $left)))
                   (ref.test (ref i31) ,(native-object '(local.get $right)))))
    (then
      (local.set $a (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $left)))))
      (local.set $b (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $right)))))
      (return (extern.convert_any (call $bool
        (if (result i32) (i32.eq (local.get $mode) (i32.const 0))
          (then (i32.lt_s (local.get $a) (local.get $b)))
          (else (if (result i32) (i32.eq (local.get $mode) (i32.const 1))
            (then (i32.gt_s (local.get $a) (local.get $b)))
            (else (if (result i32) (i32.eq (local.get $mode) (i32.const 2))
              (then (i32.le_s (local.get $a) (local.get $b)))
              (else (i32.ge_s (local.get $a) (local.get $b)))))))))))))
  #@(extern.convert_any (call $ordered-compare-native
    ,(native-object '(local.get $left)) ,(native-object '(local.get $right)) (local.get $mode))))

(define-runtime-function $native-mod-general-inline (($left externref) ($right externref)) (externref)
  (:export-raw "native-mod-general-inline")
  #@(extern.convert_any (call $rounding-remainder
    (any.convert_extern (local.get $left)) (any.convert_extern (local.get $right)) (i32.const 1))))

(define-runtime-function $native-rounding-primary-inline
    (($left externref) ($right externref) ($mode i32)) (externref)
  (:locals ($quotient :object) ($remainder :object) ($a i32) ($b i32))
  #@(if (i32.and (ref.test (ref i31) ,(native-object '(local.get $left)))
                 (ref.test (ref i31) ,(native-object '(local.get $right))))
    (then
      (local.set $a (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $left)))))
      (local.set $b (i31.get_s (ref.cast (ref i31) ,(native-object '(local.get $right)))))
      ;; i31 operands cannot overflow signed i32 division, including -2^30/-1.
      ;; INT still promotes that quotient rather than wrapping it to i31.
      (if (local.get $b)
        (then
          (call $rounding-i31 (local.get $a) (local.get $b) (local.get $mode))
          (drop) (call $int) (extern.convert_any) (return)))))
  ;; Only the primary quotient is observed. Other reals and zero divisors
  ;; retain ordinary exact rounding, contagion and checked Lisp conditions.
  #@(call $rounding-native (call $real ,(native-object '(local.get $left)))
    (call $real ,(native-object '(local.get $right))) (local.get $mode) (i32.const 0))
  #@(local.set $remainder) #@(local.set $quotient)
  #@(extern.convert_any (local.get $quotient)))

(define-runtime-function $native-truncate-primary-inline (($left externref) ($right externref)) (externref)
  (:export-raw "native-truncate-primary-inline")
  #@(return_call $native-rounding-primary-inline
    (local.get $left) (local.get $right) (i32.const 2)))

(define-runtime-function $native-character-p-inline (($value externref)) (externref)
  (:export-raw "native-character-p-inline")
  #@(extern.convert_any (call $bool (i32.eq
    (call $tag ,(native-object '(local.get $value))) (i32.const 16)))))

(define-runtime-function $native-integer-p-inline (($value externref)) (externref)
  (:export-raw "native-integer-p-inline")
  ;; TAG normalizes immediate integers and all scalar/limb integer objects.
  #@(extern.convert_any (call $bool (i32.eq
    (call $tag ,(native-object '(local.get $value))) (i32.const 1)))))

(defun native-primary-apply-wat (apply &optional external)
  (runtime-wat-sequence
    #@(local.set $value (call ,apply (local.get $function) (local.get $args)))
    #@(call $clear-values)
    (if external #@(extern.convert_any (local.get $value)) #@(local.get $value))))

(define-runtime-function $native-primary-apply
    (($function :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($value :nullable-object))
  (native-primary-apply-wat '$apply))

(define-runtime-function $native-primary-apply-external
    (($function :nullable-object) ($args :nullable-object)) (externref)
  (:locals ($value :nullable-object))
  (native-primary-apply-wat '$apply t))

(define-runtime-function $native-builtin-id (($function :nullable-object)) (i32)
  (:locals ($header (ref $obj)) ($kind i32))
  (wat-designator-header '$function 8
    #@(i32.sub (struct.get $obj $n (local.get $header)) (i32.const 1)) -1))

(define-runtime-function $native-poll () ()
  (:export-raw "native-poll")
  (miricl-cross::thread-checkpoint-wat))

(define-runtime-function $native-apply-checkpoints () ()
  (:export-raw "native-apply-checkpoints")
  #@(return_call $fixed-call-checkpoints (i32.const 1)))

(define-runtime-function $native-bit-checkpoints () ()
  (:export-raw "native-bit-checkpoints")
  #@(return_call $fixed-call-checkpoints (i32.const 0)))

(define-runtime-function $fixed-call-checkpoints (($apply i32)) ()
  (:locals ($result :nullable-object) ($thrown i32))
  ;; Scalar bitwise dispatch enters APPLY only under debugger evaluation. The
  ;; second checkpoint runs under DEBUG-APPLY's flag, even if it transfers.
  #@(if (global.get $thread-active)
    (then
      (call $thread-checkpoint)
      (if (global.get $debug-evaluating)
        (then
          (global.set $debug-evaluating (i32.const 0))
          (drop ,(debug-protected-call
                   (runtime-wat-sequence #@(call $thread-checkpoint) #@(ref.null eq))
                   #@(global.set $debug-evaluating (i32.const 1)))))
        (else (if (local.get $apply) (then (call $thread-checkpoint)))))))
  #@(call $clear-values))

(define-runtime-function $native-frame-enter (($function externref)) (i32 externref)
  (:export-raw "native-frame-enter")
  ;; A suspended/throwing checkpoint has not acquired this activation's frame.
  #@(call $thread-checkpoint)
  #@(return_call $native-frame-enter-ready (local.get $function)))

(define-runtime-function $native-frame-enter-ready (($function externref)) (i32 externref)
  (:export-raw "native-frame-enter-ready")
  (:locals ($name :nullable-object) ($depth i32) ($frame :nullable-object))
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (local.get $name))) :malformed-form)
  #@(local.set $depth (global.get $backtrace-depth))
  #@(local.set $frame (call $push-backtrace-frame
    ,(backtrace-slot-wat '(local.get $depth)) (local.get $name)))
  #@(global.set $backtrace-depth (i32.add (local.get $depth) (i32.const 1)))
  #@(call $clear-values)
  #@(local.get $depth)
  #@(extern.convert_any (local.get $frame)))

(defun native-frame-exit-wat (results)
  ;; Check and collect while the generated catch still owns the frame.
  ;; Leave the results stacked. Only infallible restoration follows.
  (runtime-wat-sequence
    (wat-fail-when #@(i32.or (i32.eqz (global.get $backtrace-depth))
      (i32.ne (i32.add (local.get $depth) (i32.const 1)) (global.get $backtrace-depth))) :malformed-form)
    #@(local.set $frame (call $native-checked-value (local.get $saved)))
    results
    #@(call $replace-backtrace-frame
      ,(backtrace-slot-wat '(local.get $depth)) (local.get $frame))
    #@(global.set $backtrace-depth (local.get $depth))))

(define-runtime-function $native-frame-leave
    (($value externref) ($depth i32) ($saved externref) ($mode i32)) (externref)
  (:export-raw "native-frame-leave")
  (:locals ($frame :nullable-object) ($result :nullable-object))
  ;; Exceptional cleanup (0) preserves the transfer group. A normal call
  ;; takes either its primary (1) or its complete list, including NILs (2).
  (wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 2)) :malformed-form)
  (native-frame-exit-wat
    (runtime-wat-sequence
      #@(if (local.get $mode) (then
        (local.set $result (call $native-checked-value (local.get $value)))
        (if (i32.eq (local.get $mode) (i32.const 2)) (then
          (local.set $result (call $value-list (local.get $result)))
          ,(wat-fail-when #@(i64.ne (call $checked-list-length (local.get $result) (i32.const 1))
            (i64.extend_i32_u (global.get $value-count))) :malformed-form)
          (local.set $value (extern.convert_any (local.get $result)))))
        (call $clear-values)))
      #@(local.get $value))))

(define-runtime-function $native-frame-captured
    (($value externref) ($depth i32) ($saved externref)) (externref externref externref externref i32)
  (:export-raw "native-frame-captured")
  (:locals ($frame :nullable-object))
  (native-frame-exit-wat
    #@(call $native-fixed-captured-result (call $native-checked-value (local.get $value)))))

(define-runtime-function $native-tail-enter (($function externref)) (externref)
  (:export-raw "native-tail-enter")
  #@(drop (call $native-checked-designator (local.get $function)))
  ;; Match the dispatcher's checkpoint, frame and multiple-value setup.
  #@(call $thread-checkpoint)
  #@(if (global.get $backtrace-depth)
    (then (call $replace-backtrace-frame
      ,(backtrace-slot-wat)
      ,(native-object '(local.get $function)))))
  #@(call $clear-values)
  #@(local.get $function))

(define-runtime-function $native-tail-direct (($function externref)) (i32)
  (:export-raw "native-tail-direct")
  #@(drop (call $native-checked-designator (local.get $function)))
  #@(if (i32.or (global.get $debug-evaluating)
                (ref.test (ref $native-debug-function) ,(native-object '(local.get $function))))
    (then (return (i32.const 0))))
  #@(drop (call $native-tail-enter (local.get $function)))
  #@(i32.const 1))

(define-runtime-function $native-tail-call (($function externref) ($arguments externref)) (externref)
  (:export-raw "native-tail-call")
  #@(return_call $native-tail-dispatch (local.get $function)
    (call $native-ingress-arguments (local.get $arguments)) (i32.const 0)))

;; Allocate only for the ordinary adapter; never share a mutable argument spine.
(define-runtime-function $native-tail-arguments
    (($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  (:locals ($args :nullable-object))
  #@(if (i32.ge_u (local.get $count) (i32.const 4))
    (then (local.set $args (call $cons (local.get $d) (local.get $args)))))
  #@(if (i32.ge_u (local.get $count) (i32.const 3))
    (then (local.set $args (call $cons (local.get $c) (local.get $args)))))
  #@(if (i32.ge_u (local.get $count) (i32.const 2))
    (then (local.set $args (call $cons (local.get $b) (local.get $args)))))
  #@(if (local.get $count) (then (local.set $args (call $cons (local.get $a) (local.get $args)))))
  #@(local.get $args))

(defun short-primitive-call-wat (function count arguments result &key ready reversed-id)
  ;; Most named and held callees miss with one interval test. Only the live
  ;; function header after application service selects a worker.
  (let* ((id '(local.get $id))
         (base (1- +clos-primitive-base+))
         (op (if reversed-id
                 `(i32.sub (i32.const ,(- -2 base)) ,id)
                 `(i32.sub ,id (i32.const ,base))))
         (call `(call $short-primitive-apply ,function ,count
                       ,@arguments ,@(make-list (- 4 (length arguments)) :initial-element '(ref.null eq))
                       (i32.const ,(if ready 1 0)))))
    (wat-fragment #@(if (i32.lt_u ,op (i32.const ,(length *clos-primitives*)))
      (then ,@(ecase result
                (:primary `((local.set $direct-result ,call) (call $clear-values)
                            (return (extern.convert_any (local.get $direct-result)))))
                (:full `((return_call ,@(cdr call))))
                (:external `((return (extern.convert_any ,call))))))))))

(defun cached-slot-call-wat (arguments enter miss)
  ;; Public read and write take different argument orders. The private
  ;; selector admits only physical 0 and 1, including a checked but unused
  ;; fourth argument on reads. Keep every failure free of visible effects.
  (destructuring-bind (a b &optional c d) arguments
    `(call $cached-instance-slot
       ,@(ecase (length arguments)
           (2 `((i32.const 0) ,a ,b (ref.null eq)))
           (3 `((i32.const 1) ,b ,c ,a))
           (4 `((if (result i32) (ref.eq ,a (ref.i31 (i32.const 0)))
                  (then (br_if ,miss (i32.eqz (call $lisp-value-p ,d))) (i32.const 0))
                  (else (br_if ,miss (i32.eqz (ref.eq ,a (ref.i31 (i32.const 1))))) (i32.const 1)))
                ,b ,c ,d)))
       (i32.const ,(if enter 1 0)))))

;; Only a fixed arity with the matching live primitive header can enter
;; here. A hit admits receiver, slot symbol and any store value in the
;; cache probe. Leave signaling checks and service in their original order
;; on a miss. The primary dispatcher has already excluded physical natives.
(defun native-slot-entry-wat (arguments target &key primary)
  (let* ((primitive (ecase (length arguments)
                      (2 '%%slot-value) (3 '%%set-slot-value) (4 '%%slot-operation)))
         (code (+ +clos-primitive-base+ (clos-primitive-op primitive)))
         (operands (loop for arg in arguments collect
                     `(br_on_cast_fail $foreign (ref null any) (ref null eq)
                        (any.convert_extern (local.get ,arg))))))
    (runtime-wat-sequence
      (if primary
          (runtime-wat-sequence
            #@(br_if $miss (i32.ne (struct.get $obj $n ,target) (i32.const ,code)))
            #@(br_if $miss (i32.ne ,(wat-header-kind target) (i32.const 8))))
          (runtime-wat-sequence
            #@(br_if $miss (i32.ne (call $native-function-header-code ,target) (i32.const ,code)))
            #@(br_if $miss (ref.test (ref $native-function) ,target))))
      #@(drop (block $foreign (result (ref null any))
        ,(cached-slot-call-wat operands t '$miss)
        (br_if $foreign (i32.eqz))
        (call $clear-values)
        (return (extern.convert_any)))))))

(defun short-slot-access-wat ()
  ;; Fixed operands only, after APPLY service and the exact arity check.
  ;; Keep padding and selector conversion in sync with the framed recipes.
  (dolist (entry '((%%slot-value 2 $instance-slot-operation ((:constant 0) 0 1 (:null)))
                   (%%set-slot-value 3 $instance-slot-operation ((:constant 1) 1 2 0))
                   (%%slot-operation 4 $instance-slot-operation ((:index 0) 1 2 3))))
    (assert (equal entry (assoc (first entry) (short-primitive-entries)))))
  (wat-fragment #@(block $framed
    (block $slot (result (ref null eq) i32)
      (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%slot-value)))
        (then
          (br_if $framed (i32.eqz (i32.and (ref.is_null (local.get $c)) (ref.is_null (local.get $d)))))
          (br $slot ,(cached-slot-call-wat '((local.get $a) (local.get $b)) nil '$framed))))
      (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-slot-value)))
        (then
          (br_if $framed (i32.eqz (ref.is_null (local.get $d))))
          (br $slot ,(cached-slot-call-wat '((local.get $a) (local.get $b) (local.get $c)) nil '$framed))))
      (br_if $framed (i32.ne (local.get $op) (i32.const ,(clos-primitive-op '%%slot-operation))))
      ,(cached-slot-call-wat '((local.get $a) (local.get $b) (local.get $c) (local.get $d)) nil '$framed))
    (br_if $framed (i32.eqz))
    (call $clear-values)
    (return))))

;; Both unary adapters have already checked the live opcode, exact arity
;; and native precedence, and paid for CALL and APPLY. Keep malformed
;; padding on the fixed adapter's usual checked path.
(defun short-structure-copy-wat (arg &optional padding)
  (assert (equal (assoc '%%structure-copy (short-primitive-entries))
                 '(%%structure-copy 1 $structure-copy (0))))
  (wat-fragment #@(block $framed
    (br_if $framed (i32.ne (local.get $op) (i32.const ,(clos-primitive-op '%%structure-copy))))
    ,@(when padding
        '((br_if $framed (global.get $debug-evaluating))
          (br_if $framed (i32.eqz (i32.and (ref.is_null (local.get $b))
            (i32.and (ref.is_null (local.get $c)) (ref.is_null (local.get $d))))))))
    (br_on_null $framed (call $bound-structure-copy (ref.null $direct-function) (local.get ,arg) (i32.const 0)))
    (call $clear-values)
    (return))))

(define-runtime-function $short-primitive-apply
    (($name :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($ready i32)) (:nullable-object)
  (:locals ($op i32) ($raw i32)
           ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32)
           ($backtrace-frame :nullable-object) ($result :nullable-object))
  ;; APPLY selects its debugger envelope before its checkpoint. The captured
  ;; operand may change during service. Read its current dispatch code here,
  ;; respecting APPLY0's precedence for physically native functions.
  #@(if (global.get $debug-evaluating)
    (then (return_call $apply (local.get $name) (call $native-tail-arguments
      (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
  #@(if (i32.and (i32.eqz (local.get $ready)) (global.get $thread-active))
    (then (call $thread-checkpoint)))
  #@(block $ordinary
    (br_if $ordinary (ref.test (ref $native-function) (local.get $name)))
    (local.set $op (i32.sub (call $native-function-header-code (local.get $name))
      (i32.const ,+clos-primitive-base+)))
    ;; Resolve the common continuation directly after application service.
    ;; Ready state 2 has already tried it at fixed ingress. A replaced
    ;; argument list or a changed target keeps ordinary primitive dispatch.
    (if (i32.and (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%call-next)))
          (i32.and (i32.eq (local.get $count) (i32.const 2)) (i32.ne (local.get $ready) (i32.const 2))))
      (then ,(method-next-transfer-wat :full)))
    ;; Variable arity JS primitives fit the existing four scalar slots.
    ;; Select against the actual captured function, including FUNCALL.
    (if (i32.ne (i32.and (call $short-primitive-layout (local.get $op)) (i32.const 7))
                (local.get $count))
      (then
        ,@(loop for (nil name operation minimum) in *native-javascript-functions*
                when (member operation '(40 43 44)) collect
                `(if (i32.and (i32.eq (local.get $op) (i32.const ,(clos-primitive-op name)))
                              (i32.ge_u (local.get $count) (i32.const ,minimum)))
                   (then (local.set $raw (i32.const ,operation)))))
        (br_if $ordinary (i32.eqz (local.get $raw)))))
    ;; Fixed primary, full and tail calls already paid CALL and APPLY.
    ;; Defer non-NIL padding to the ordinary scalar ingress. The cursor
    ;; probe validates A, including its physical shape, after service.
    (if (i32.eq (local.get $op)
      (i32.const ,(captured-iterator-op '%%package-iterator-next '$package-iterator-next)))
      (then (block $framed
        (br_if $framed (global.get $debug-evaluating))
        (br_if $framed (i32.eqz (i32.and (ref.is_null (local.get $b))
          (i32.and (ref.is_null (local.get $c)) (ref.is_null (local.get $d))))))
        (return (br_on_null $framed (call $package-iterator-step (local.get $a) (i32.const 1)))))))
    ,(short-structure-copy-wat '$a t)
    ,(short-slot-access-wat)
    (return ,(wat-apply-frame #@(block $primitive-result (result (ref null eq))
      (if (global.get $thread-active)
        (then (call $native-check-scalar-inputs (local.get $count)
          (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
          (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (ref.null extern))))
      (if (local.get $raw)
        (then
          (if (i32.eq (local.get $raw) (i32.const 43))
            (then (br $primitive-result (call $javascript-fixed (local.get $raw)
              (i32.sub (local.get $count) (i32.const 1))
              (local.get $a) (ref.null eq) (local.get $b) (local.get $c) (local.get $d)))))
          (br $primitive-result (call $javascript-fixed (local.get $raw)
            (i32.sub (local.get $count) (i32.const 2))
            (local.get $a) (local.get $b) (local.get $c) (local.get $d) (ref.null eq)))))
      (call $short-primitive-invoke (local.get $op)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))))))
  #@(return_call $apply0-ready (local.get $name) (call $native-tail-arguments
    (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d))))

;; Fixed operands enter the same guarded workers without an argument packet.
;; Unknown arities, debugger entries and adapters retain the ordinary path.
(defun fixed-structure-call-wat (name count units &optional (demand :full))
  ;; Only the fixed adapters have independent slots. A miss consumes no
  ;; checkpoint and leaves the original argument builder in charge.
  (let ((arity (if (eq (car count) 'i32.const) (second count) 4)))
    (wat-fragment #@(block $skip-structure
      (br_if $skip-structure (i32.eqz (ref.test (ref $direct-function) ,name)))
      (call $fixed-structure-values (ref.cast (ref $direct-function) ,name)
        ,count
        ,@(loop for arg in '($a $b $c $d) for i from 0
                for value = `(local.get ,arg)
                collect (cond ((>= i arity) '(ref.null eq))
                              ((and (eq demand :primary) (> arity 2)) (native-object value))
                              (t value)))
        (i32.const ,units))
      (br_if $skip-structure (i32.eqz))
      ,@(ecase demand
          (:full '((return)))
          (:primary '((call $clear-values) (return (extern.convert_any))))
          (:tail '((return (extern.convert_any))))
          (:ieee '((local.set $result)
                   (if (i32.eq (local.get $flags) (i32.const 2))
                     (then (return (extern.convert_any (local.get $result)))))
                   (br $ready (local.get $result)))))))))

;; These built-ins need only a checked tag and bounded metadata reads for
;; class selection. Leave callable wrappers, lazy conditions, stream
;; designators, general array flags and extensions to ordinary APPLY.
;; The caller handles NIL separately. CLASS-OF also accepts direct instances.
(defun fixed-class-operand-wat (object &key instances (fallback '$miss))
  (let ((kinds '(:integer :ratio :single-float :double-float :complex :symbol :cons
                 :string :package :character :restart :pathname :hash-table :vector
                 :bit-vector :readtable :input-stream :two-way-stream :synonym-stream
                 :random-state :broadcast-stream :file-stream :concatenated-stream :echo-stream)))
    (when instances (push :instance kinds))
    (runtime-wat-sequence
      #@(br_if $miss (i32.eqz (call $lisp-value-p ,object)))
      #@(br_if ,fallback (i64.eqz (i64.and
        (i64.shl (i64.const 1) (i64.extend_i32_u (call $tag ,object)))
        (i64.const ,(reduce #'logior kinds :key (lambda (kind) (ash 1 (runtime-object-tag kind)))))))))))

;; The operation ID selects a canonical slot. Held callers read it from
;; the live function header. A standard call must also check its supplied
;; code against that header. No call here can service work before admission.
(defun fixed-object-query-wat (name units demand &optional counted)
  ;; A primary STRING, SYMBOL-NAME or SYMBOLP already ends at the CALL1
  ;; leaf. All other queries and result conventions also reach APPLY.
  (let ((leaves '(string symbol-name symbolp)))
    (wat-fragment #@(block $skip-predicate
      ,@(when counted '((br_if $skip-predicate (i32.ne (local.get $count) (i32.const 1)))))
      ,@(when (member demand '(:ieee :capture))
          '((local.set $id (i32.sub (call $native-function-header-code (local.get $name)) (i32.const 1)))))
      (block $query-result (result (ref null eq) i32)
        ,(wat-symbol-branch '(local.get $id)
           (append '(fboundp special-operator-p boundp symbol-package keywordp)
             (unless (and (eq demand :external) (not counted)) leaves))
           (wat-fragment #@(block
             ,@(when (eq demand :standard)
                 '((br_if $skip-predicate (i32.ne (call $native-function-header-code (local.get $function))
                                           (local.get $code)))))
             (br $query-result (call $fixed-symbol-query (local.get ,name) (local.get $id) (local.get $a)
               ,(if (eq demand :standard)
                    (wat-fragment #@(block $polls (result i32)
                      ,(wat-symbol-branch '(local.get $id) leaves (wat-fragment #@(br $polls (i32.const 1))))
                      (i32.const ,units)))
                    `(i32.const ,units)))))))
        (br_if $skip-predicate (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'class-of))))
        (call $fixed-class-query (local.get ,name) (i32.const ,(if (eq demand :standard) 1 0))
          (local.get $a) (i32.const ,units)))
      (br_if $skip-predicate (i32.eqz))
      ,@(ecase demand
          (:full '((return)))
          (:capture '((return_call $native-fixed-captured-result)))
          ((:standard :external) '((return (extern.convert_any))))
          (:ieee '((local.set $result)
                   (if (i32.eq (local.get $flags) (i32.const 2))
                     (then (return (extern.convert_any (local.get $result)))))
                   (br $ready (local.get $result)))))))))

(define-runtime-function $fixed-class-query
    (($name :nullable-object) ($standard i32) ($a :nullable-object) ($units i32)) (:nullable-object i32)
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.const ,(* 2 (runtime-symbol-id 'class-of)))))))
    (if (local.get $standard)
      (then (br_if $miss (i32.ne (call $native-function-header-code (local.get $name))
        (i32.const ,(1+ (runtime-symbol-id 'class-of)))))))
    (block $ordinary
      (if (i32.eqz (ref.test (ref null i31) (local.get $a)))
        (then ,(fixed-class-operand-wat '(local.get $a) :instances t :fallback '$ordinary)))
      (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
      (call $clear-values)
      (return (call $dispatch-class-known (local.get $a)) (i32.const 1)))
    ;; A checked standard caller would otherwise repeat this probe in CALL1.
    ;; Only pay CALL if it cannot service work. The original APPLY still owns
    ;; its checkpoint, debugger, argument validation and all lazy class hooks.
    (br_if $miss (i32.eqz (local.get $standard)))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (call $native-primary-apply (local.get $name)
      (call $cons (local.get $a) (ref.null eq))) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $fixed-symbol-query
    (($name :nullable-object) ($id i32) ($a :nullable-object) ($units i32)) (:nullable-object i32)
  (:locals ($symbol (ref $obj)) ($symbol-id i32) ($setf i32)
           ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    ;; Recheck without signaling after a possible earlier service. NIL
    ;; has ID zero. Defer every read of a SETF name until inside the frame.
    (block $operand
      (br_if $operand (ref.is_null (local.get $a)))
      (if (ref.test (ref $obj) (local.get $a))
        (then
          (local.set $symbol (ref.cast (ref $obj) (local.get $a)))
          (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
          (br_if $miss (i32.eq (local.tee $symbol-id (struct.get $obj $n (local.get $symbol))) (i32.const -1)))
          (br $operand)))
      (br_if $miss (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'fboundp))))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $a))))
      (local.set $setf (i32.const 1)))
    ;; A miss commits no observation. Inspect the live fields only in
    ;; the admitted interval. NIL keeps its name and home in global slots.
    (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
    (if (i32.or (local.get $setf) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'boundp))))
      ;; FUNCTION-BINDING validates the complete SETF name. Retain the
      ;; application frame and cleanup for that check and dynamic cell reads.
      (then ,(wat-apply-frame #@(call $bool (if (result i32) (local.get $setf)
              (then (i32.eqz (ref.is_null (call $function-binding (local.get $a)))))
              (else (call $boundp (local.get $a))))))
        (i32.const 1) (return)))
    (call $clear-values)
    ,(wat-symbol-case #@(local.get $id)
       ((symbol-name string)
         #@(return (call $symbol-name (local.get $a)) (i32.const 1)))
       (symbol-package
         #@(return (call $symbol-home (local.get $a)) (i32.const 1)))
       (keywordp
         #@(return (call $bool (ref.eq (call $symbol-home (local.get $a)) (global.get $keyword-package)))
                   (i32.const 1)))
       (symbolp #@(return (call $symbol (i32.const 1)) (i32.const 1))))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'fboundp)))
      (then (return (call $symbol-fboundp (local.get $symbol-id)) (i32.const 1))))
    (return (call $bool (i32.and (call $native-function-flags (local.get $symbol-id)) (i32.const 4)))
      (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

(defun native-fixed-list-map-wat (demand)
  ;; Fixed primary and tail entries have already polled once. The full
  ;; entry is ready, while computed IEEE still owes both observations.
  (let ((name (if (eq demand :primary) '$function-object '$name))
        (units (ecase demand (:full 0) ((:primary :tail) 1) (:ieee 2))))
    (wat-fragment #@(block $ordinary-map
      ,@(unless (eq demand :primary) '((br_if $ordinary-map (i32.ne (local.get $count) (i32.const 2)))))
      (local.set $mapping (call $fixed-list-map-code
        (local.get ,name) (local.get $a) (local.get $b) (i32.const ,units)))
      (br_if $ordinary-map (i32.lt_s (local.get $mapping) (i32.const 0)))
      (return_call ,(if (eq demand :full) '$native-list-map-full '$native-list-map)
        (local.get ,name) (local.get $a) (local.get $b) (local.get $mapping)
        ,@(ecase demand (:full nil) ((:primary :tail) '((i32.const 1))) (:ieee '((local.get $flags)))))))))

(define-runtime-function $native-fixed-tail-call
    (($name :nullable-object) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (externref)
  (:locals ($body (ref null $native-function)) ($header (ref $obj)) ($code i32) ($id i32) ($mapping i32))
  #@(call $thread-checkpoint)
  ;; A live function header excludes symbols. A nonzero code also
  ;; excludes structure operations. Keep it only through a direct,
  ;; non-native dispatch with no intervening service.
  #@(block $resolved
    (drop (block $other (result (ref null eq))
      (local.set $header (br_on_cast_fail $other (ref null eq) (ref $obj) (local.get $name)))
      (if (i32.eq ,(wat-header-kind '(local.get $header)) (i32.const 8))
        (then (local.set $code (struct.get $obj $n (local.get $header))) (br $resolved)))
      (local.get $header)))
    (if (call $symbolp (local.get $name)) (then (local.set $name (call $fdefinition (local.get $name))))))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (if (ref.test (ref $native-function) (local.get $name))
      (then
        (local.set $code (i32.const 0))
        (block $not-direct
          (br_if $not-direct (ref.test (ref $native-debug-function) (local.get $name)))
          (local.set $body (ref.cast (ref $native-function) (local.get $name)))
          (if (ref.test (ref $native-scalar-function) (local.get $body))
            (then
              (br_if $not-direct (i32.eqz (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body))))))
              (br_if $not-direct (i32.eqz (call $native-scalar-owner-p
                (ref.cast (ref $native-scalar-function) (local.get $body)))))
              ;; The fixed tail adapter validated the slots before polling.
              ;; Check their current physical shapes before replacing its frame.
              (if (global.get $thread-active)
                (then (call $native-check-scalar-inputs (local.get $count)
                  (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
                  (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (ref.null extern))))
              (if (global.get $backtrace-depth)
                (then (call $replace-backtrace-frame
                  ,(backtrace-slot-wat) (local.get $name))))
              (call $clear-values)
              (return_call_ref $native-scalar-entry (extern.convert_any (local.get $name)) (local.get $count)
                (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
                (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (ref.null extern)
                (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $body))))))
          (br_if $not-direct (f64.ne (struct.get $obj $f (ref.as_non_null (local.get $body)))
            (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
          (br_if $not-direct (ref.is_null (struct.get $native-function $direct (ref.as_non_null (local.get $body)))))
          (if (global.get $backtrace-depth)
            (then (call $replace-backtrace-frame
              ,(backtrace-slot-wat) (local.get $name))))
          (call $clear-values)
          (return_call_ref $native-direct-entry
            (extern.convert_any (local.get $name)) (extern.convert_any (local.get $a))
            (extern.convert_any (local.get $b)) (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d))
            (call $native-narrow-entry (ref.as_non_null (local.get $body))
              (ref.as_non_null (struct.get $native-function $direct (ref.as_non_null (local.get $body)))))))
        ;; These fixed operands have no shared spine. A boxed entry accepts
        ;; a fresh packet as on ordinary fixed calls. Keep NIL for zero
        ;; arguments and recheck live inputs after any owner service.
        (block $list
          (br_if $list (i32.eqz (local.get $count)))
          (br_if $list (global.get $debug-evaluating))
          (br_if $list (ref.is_null (local.get $body)))
          (br_if $list (struct.get $obj $n (ref.as_non_null (local.get $body))))
          (br_if $list (i32.ne ,(wat-header-kind '(ref.as_non_null (local.get $body))) (i32.const 8)))
          ,@(loop for arg in '($a $b $c $d) collect
              `(br_if $list (i32.eqz (call $lisp-value-p (local.get ,arg)))))
          (return_call $native-tail-dispatch (extern.convert_any (local.get $name))
            (extern.convert_any (call $generic-recent-small-packet (local.get $count)
              (local.get $a) (local.get $b) (local.get $c) (local.get $d))) (i32.const 1)))))
    (if (local.get $code)
      (then (local.set $id (i32.sub (local.get $code) (i32.const 1))))
      (else
        ,(fixed-structure-call-wat '(local.get $name) '(local.get $count) 1 :tail)
        (local.set $id (call $native-builtin-id (local.get $name)))))
    ;; The live generic header excludes every builtin family below.
    (if (i32.and (i32.le_u (local.get $count) (i32.const 4))
          (i32.eq (local.get $id) (i32.const 2147483644)))
      (then (return_call $native-generic-fixed-tail-call (local.get $name) (ref.null eq) (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
    ,(short-primitive-call-wat '(local.get $name) '(local.get $count)
       '((local.get $a) (local.get $b) (local.get $c) (local.get $d)) :external)
    ,(fixed-object-query-wat '$name 1 :external t)
    ,(bounded-item-call-wat :tail)
    ,(native-fixed-list-map-wat :tail)

    ;; Tail dispatch already owns the first checkpoint. Preserve the application
    ;; observation and its full-value ABI while passing the checked slots.
    ,(wat-symbol-branch '(local.get $id) (numeric-packet-functions)
      (wat-fragment #@(return (extern.convert_any (call $apply (local.get $name)
        (call $generic-recent-small-packet (local.get $count)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d))))))))
  #@(return_call $native-tail-dispatch (extern.convert_any (local.get $name))
    (extern.convert_any (call $native-tail-arguments (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d))) (i32.const 1)))

(define-runtime-function $native-tail-dispatch (($function externref) ($arguments externref) ($ready i32)) (externref)
  #@(return_call $native-tail-dispatch-mode
    (call $native-checked-designator (local.get $function))
    (call $native-checked-object (local.get $arguments)) (local.get $ready) (i32.const 0)))

(define-runtime-function $native-tail-dispatch-mode
    (($name :nullable-object) ($args :nullable-object) ($ready i32) ($ieee i32)) (externref)
  (:locals ($id i32) ($body (ref $native-function)))
  ;; The fixed-operand entry already supplied its checkpoint. Adapter loops
  ;; still checkpoint before reading each subsequently selected mutable spine.
  #@(loop $dispatch
    (if (local.get $ready) (then (local.set $ready (i32.const 0))) (else (call $thread-checkpoint)))
    (block $ordinary
      (local.set $body
        (block $resolved (result (ref $native-function))
          ;; After service a native function with tag 8 and N zero is
          ;; neither a symbol nor an adapter. Read the live header even
          ;; on repeated dispatch and forget any previous adapter ID.
          (drop (block $other (result (ref null eq))
            (local.set $body (br_on_cast_fail $other (ref null eq) (ref $native-function) (local.get $name)))
            (local.set $id (i32.const -1))
            (br_if $resolved (local.get $body)
              (i32.and (i32.eqz (struct.get $obj $n (local.get $body)))
                (i32.eq (i32.and (struct.get $obj $tag (local.get $body)) (i32.const 63)) (i32.const 8))))))
          (if (call $symbolp (local.get $name))
            (then (local.set $name (call $fdefinition (local.get $name)))))
          ;; APPLY and FUNCALL are dispatch adapters, not additional Lisp frames.
          ;; Inspect the actual function so global redefinitions still take effect.
          (local.set $id (call $native-builtin-id (local.get $name)))
          (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'funcall)))
            (then (call $native-check-arguments (extern.convert_any (local.get $args)) (i32.const 1) (i32.const -1))
              (local.set $name (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 0))))
              (local.set $args (call $native-packet-tail (local.get $args) (i32.const 1))) (br $dispatch)))
          (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'apply)))
            (then (call $native-check-arguments (extern.convert_any (local.get $args)) (i32.const 2) (i32.const -1))
              (local.set $name (call $native-packet-ref-cl (local.get $args) (call $int (i32.const 0))))
              (local.set $args (call $native-spread-arguments (local.get $args))) (br $dispatch)))
          (br_on_cast $resolved (ref null eq) (ref $native-function) (local.get $name))
          (drop) (br $ordinary)))
      ;; Preserve interactive debugger entry and frames for debug-enabled code.
      (br_if $ordinary (global.get $debug-evaluating))
      (br_if $ordinary (ref.test (ref $native-debug-function) (local.get $body)))
      (if (global.get $backtrace-depth)
        (then (call $replace-backtrace-frame
          ,(backtrace-slot-wat)
          (local.get $body))))
      (call $clear-values)
      (return_call_ref $native-entry
        (extern.convert_any (local.get $body)) (extern.convert_any (local.get $args))
        (struct.get $native-function $entry (local.get $body))))
    ;; Generic functions need an actual tail worker entry, not APPLY cleanup.
    (if (i32.and (i32.eqz (global.get $debug-evaluating))
          (i32.eq (local.get $id) (i32.const 2147483644)))
      (then (return_call $native-generic-tail-call
        (extern.convert_any (local.get $name)) (extern.convert_any (local.get $args)))))
    (return (extern.convert_any (call $apply-mode (local.get $name) (local.get $args) (local.get $ieee)))))
  #@(unreachable))

;; Checked packet ingress shares the guarded selector and worker entry below.
(define-runtime-function $native-generic-tail-call
    (($function externref) ($arguments externref)) (externref)
  (:locals ($gf :nullable-object) ($args :nullable-object) ($scan :nullable-object) ($item :nullable-object)
           ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object) ($count i32)
           ($packet (ref $objects)))
  #@(local.set $gf ,(native-object '(local.get $function)))
  #@(local.set $args ,(native-object '(local.get $arguments)))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    ;; Revalidate after dispatch service and snapshot the slots before
    ;; selection can poll. Only a miss needs a fresh argument list.
    (if (ref.test (ref $objects) (local.get $args))
      (then
        (local.set $count (array.len (local.tee $packet (ref.cast (ref $objects) (local.get $args)))))
        (call $native-validate-packet (local.get $packet))
        ;; Wider packets use APPLY's ordinary frame and full value group.
        ;; The validation above follows any service at tail dispatch.
        (if (i32.gt_u (local.get $count) (i32.const 4))
          (then (return (extern.convert_any (call $native-apply-packet-miss
            (local.get $gf) (local.get $packet) (i32.const 0))))))
        (return_call $native-generic-fixed-tail-call (local.get $gf) (ref.null eq) (local.get $count)
          ,@(loop for index below 4 collect
              `(call $native-packed-argument (local.get $packet) (i32.const ,index))))))
    ;; Read the mutable spine only after the dispatcher's checkpoint.
    (local.set $scan (local.get $args))
    (block $arguments (loop $argument
      (br_if $arguments (ref.is_null (local.get $scan)))
      (br_if $ordinary (i32.ge_u (local.get $count) (i32.const 4)))
      (br_if $ordinary (i32.eqz (ref.test (ref $cons) (local.get $scan))))
      (local.set $item (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
      (br_if $ordinary (i32.eqz (call $lisp-value-p (local.get $item))))
      (if (i32.eqz (local.get $count))
        (then (local.set $a (local.get $item)))
        (else (if (i32.eq (local.get $count) (i32.const 1))
          (then (local.set $b (local.get $item)))
          (else (if (i32.eq (local.get $count) (i32.const 2))
            (then (local.set $c (local.get $item))) (else (local.set $d (local.get $item))))))))
      (local.set $count (i32.add (local.get $count) (i32.const 1)))
      (local.set $scan (call $cdr (local.get $scan))) (br $argument)))
    (return_call $native-generic-fixed-tail-call
      (local.get $gf) (local.get $args) (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
  #@(extern.convert_any (call $apply (local.get $gf) (local.get $args))))

(define-runtime-function $native-generic-fixed-tail-call
    (($gf :nullable-object) ($args :nullable-object) ($count i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (externref)
  (:locals ($done i32) ($selected :nullable-object) ($plan (ref null $generic-fixed-plan))
           ($body (ref null $native-function)) ($context :nullable-object) ($variable (ref $generic-variable-plan))
           ($worker (ref $native-scalar-function)))
  #@(block $ordinary
    (br_if $ordinary (global.get $debug-evaluating))
    (call $generic-recent-plan-ready (local.get $gf) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d) (i32.const 0) (ref.null $objects) (i32.const 1))
    (local.set $done) (local.set $selected)
    (if (local.get $done) (then (return (extern.convert_any (local.get $selected)))))
    ;; Native methods enter their direct worker in tail position. Other
    ;; committed plans share the fixed executor and its callback behavior.
    (br_if $ordinary (ref.is_null (local.get $selected)))
    (if (ref.test (ref $generic-variable-plan) (local.get $selected))
      (then
        (local.set $variable (ref.cast (ref $generic-variable-plan) (local.get $selected)))
        (local.set $worker (struct.get $generic-variable-plan $body (local.get $variable)))
        (local.set $context (call $generic-variable-context (local.get $gf) (local.get $variable) (local.get $count)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
        (if (global.get $backtrace-depth)
          (then (call $replace-backtrace-frame
            ,(backtrace-slot-wat) (local.get $worker))))
        (call $clear-values)
        (return_call_ref $native-scalar-entry (extern.convert_any (local.get $worker))
          (i32.add (local.get $count) (i32.const 1)) (extern.convert_any (local.get $context))
          (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
          (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d))
          (struct.get $native-scalar-function $worker (local.get $worker)))))
    (if (ref.test (ref $generic-fixed-plan) (local.get $selected))
      (then
        (local.set $plan (ref.cast (ref $generic-fixed-plan) (local.get $selected)))
        (local.set $body (struct.get $generic-fixed-plan $body (local.get $plan)))))
    (if (ref.is_null (local.get $body))
      (then
        ;; Match native tail entry's frame/value contract before callbacks.
        (if (global.get $backtrace-depth)
          (then (call $replace-backtrace-frame
            ,(backtrace-slot-wat)
            (local.get $gf))))
        (call $clear-values)
        (return (extern.convert_any (call $generic-recent-invoke-ready
          (local.get $gf) (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)
          (local.get $selected))))))
    (local.set $context (call $generic-recent-context (local.get $gf)
      (ref.as_non_null (local.get $plan)) (local.get $count)
      (local.get $a) (local.get $b) (local.get $c)))
    ;; Selection, context assembly and frame replacement are one nonpolling
    ;; interval. The dispatcher already supplied the cooperative checkpoint.
    (if (global.get $backtrace-depth)
      (then (call $replace-backtrace-frame
        ,(backtrace-slot-wat)
        (local.get $body))))
    (call $clear-values)
    (return_call_ref $native-direct-entry
      (extern.convert_any (local.get $body)) (extern.convert_any (local.get $context))
      (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b)) (extern.convert_any (local.get $c))
      (call $native-narrow-entry (ref.as_non_null (local.get $body))
        (ref.as_non_null (struct.get $native-function $direct (ref.as_non_null (local.get $body)))))))
  ;; This fallback intentionally retains the existing APPLY cleanup contract.
  #@(extern.convert_any (call $apply (local.get $gf) (if (result (ref null eq)) (ref.is_null (local.get $args))
      (then (call $native-tail-arguments (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
      (else (local.get $args))))))

(define-runtime-function $native-tail-call0
    (($function externref)) (externref)
  (:export-raw "native-tail-call0")
  #@(return_call $native-fixed-tail-call (call $native-checked-designator (local.get $function)) (i32.const 0)
    (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))

(defun native-structure-entry-wat (arity &optional primary-target)
  ;; A hit in FIXED-STRUCTURE-VALUES admits the live callable header
  ;; and all supplied arguments before committing either observation.
  ;; Leave other representations to ordinary ordered ingress.
  (let ((target (or primary-target '(any.convert_extern (local.get $function)))))
    (wat-fragment
      #@(block $ordinary
      (br_if $ordinary (i32.eqz (ref.test (ref $direct-function) ,target)))
      ;; Only a writer has the same single-value contract at CALL2.
      ,@(when primary-target
          `((br_if $ordinary (i32.ne (struct.get $direct-function $mode
            (ref.cast (ref $direct-function) ,target)) (i32.const 1)))))
      ,@(loop for name in '($a $b) repeat arity collect
          `(br_if $ordinary (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get ,name))))))
      (call $fixed-structure-values
        (ref.cast (ref $direct-function) ,target)
        (i32.const ,arity)
        ,@(loop for name in '($a $b $c $d) for i from 0 collect
            (if (< i arity) `(ref.cast (ref null eq) (any.convert_extern (local.get ,name))) '(ref.null eq)))
        (i32.const 2))
      (br_if $ordinary (i32.eqz))
      (return (extern.convert_any))))))

(defun native-tail-call-wat (arguments)
  (runtime-wat-sequence
    (if (cdr arguments)
        #@(block $miss ,(native-slot-entry-wat arguments '(any.convert_extern (local.get $function))))
        "")
    #@(return_call $native-fixed-tail-call (call $native-checked-designator (local.get $function))
      (i32.const ,(length arguments)) ,@(mapcar #'native-call-operand-wat arguments)
      ,@(make-list (- 4 (length arguments)) :initial-element '(ref.null eq)))))

;; For a fixed call the selected generic function and individual operands
;; are still available. A miss leaves all observations to normal dispatch.
(defun native-generic-access-wat (arguments tail)
  (if (> (length arguments) 2)
      ""
      (wat-fragment
        #@(block $ordinary
          ,@(when tail
              `((br_if $ordinary (i32.eqz (ref.test (ref $obj) (any.convert_extern (local.get $function)))))
                (local.set $header (ref.cast (ref $obj) (any.convert_extern (local.get $function))))
                (br_if $ordinary (i32.ne (struct.get $obj $n (local.get $header)) (i32.const 2147483645)))
                (br_if $ordinary (global.get $debug-evaluating))))
          ,(let ((gf (if tail '(local.get $header) '(local.get $candidate))))
             `(br_if $ordinary (i32.ne (struct.get $obj $tag ,gf)
               (array.get $digits (global.get $generic-accessor-hints) ,(generic-accessor-hint-wat gf)))))
          ,@(loop for arg in arguments collect
              `(br_if $ordinary (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get ,arg))))))
          (call $generic-direct-access (local.get ,(if tail '$header '$candidate)) (i32.const ,(length arguments))
            ,@(loop for arg in arguments collect (native-object `(local.get ,arg)))
            ,@(unless (second arguments) '((ref.null eq)))
            (i32.const ,(if tail 1 0)))
          (br_if $ordinary (i32.eqz))
          (return (extern.convert_any))))))

;; A cost query and a speculative call must both decline malformed
;; names without signaling. Neither can commit to a saved binding.
(define-runtime-function $accessor-binding (($name :nullable-object)) ((ref null $obj))
  (:locals ($candidate (ref $obj)) ($bindings (ref $symbol-index))
           ($pair (ref $cons)) ($symbol (ref $obj)))
  #@(drop (block $ordinary (result (ref null eq))
    (block $miss
      (local.set $bindings (global.get $function-bindings))
      (if (ref.test (ref $cons) (local.get $name))
        (then
          (local.set $pair (ref.cast (ref $cons) (local.get $name)))
          (local.set $symbol (br_on_cast_fail $ordinary (ref null eq) (ref $obj)
            (struct.get $cons $car (local.get $pair))))
          (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
          (br_if $miss (i32.ne (struct.get $obj $n (local.get $symbol)) (i32.const ,(runtime-symbol-id 'setf))))
          (local.set $pair (br_on_cast_fail $ordinary (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $pair))))
          (br_if $miss (i32.eqz (ref.is_null (struct.get $cons $cdr (local.get $pair)))))
          (local.set $name (struct.get $cons $car (local.get $pair)))
          (local.set $bindings (global.get $setf-bindings))))
      (local.set $symbol (br_on_cast_fail $ordinary (ref null eq) (ref $obj) (local.get $name)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
      (local.set $candidate (br_on_cast_fail $ordinary (ref null eq) (ref $obj)
        (call $symbol-index-get (local.get $bindings) (struct.get $obj $n (local.get $symbol)))))
      (br_if $miss (ref.test (ref $native-function) (local.get $candidate)))
      (br_if $miss (i32.ne (struct.get $obj $n (local.get $candidate)) (i32.const 2147483645)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $candidate)) (i32.const 8)))
      (return (local.get $candidate)))
    (ref.null eq)))
  #@(ref.null $obj))

(define-runtime-function $native-try-accessor
    (($owner externref) ($index i32) ($slot i32) ($a externref) ($b externref) ($arity i32))
    (externref i32)
  (:export-raw "native-try-accessor")
  (:locals ($function (ref $native-located-function)) ($map (ref $vector)) ($count i32)
           ($bank (ref null $vector-base)) ($length i32) ($name :nullable-object)
           ($candidate (ref $obj)))
  #@(drop (block $external (result (ref null any))
    (local.set $function (br_on_cast_fail $external (ref null any) (ref $native-located-function)
      (any.convert_extern (local.get $owner))))
    (drop (block $ordinary (result (ref null eq))
      (block $miss
        (br_if $miss (global.get $debug-evaluating))
        (br_if $miss (i32.gt_u (i32.sub (local.get $arity) (i32.const 1)) (i32.const 1)))
        (br_if $miss (i32.eqz (local.get $index)))
        (br_if $miss (i32.eqz (global.get $backtrace-depth)))
        (br_if $miss (i32.eqz (ref.eq (local.get $function)
          (array.get $objects (global.get $backtrace-frames) ,(backtrace-slot-wat)))))
        ,(native-site-map-wat)
        ;; Resolve the live name without entering FDEFINITION or invoking
        ;; a signaling validator. SETF names must still be proper pairs.
        (call $native-transfer-bank (local.get $owner)) (local.set $length) (local.set $bank)
        (br_if $miss (i32.ge_u (local.get $slot) (local.get $length)))
        (local.set $name (array.get $vector-base (local.get $bank) (local.get $slot)))
        (local.set $candidate (br_on_null $miss (call $accessor-binding (local.get $name))))
        (br_if $miss (i32.ne (struct.get $obj $tag (local.get $candidate))
          (array.get $digits (global.get $generic-accessor-hints) ,(generic-accessor-hint-wat '(local.get $candidate)))))
        ;; The ordinary direct probe admits the instance, writer argument
        ;; and read value before the two nonservicing observations. Its
        ;; success clears secondary values and includes a NIL result.
        (call $generic-direct-access (local.get $candidate) (local.get $arity)
          (br_on_cast_fail $external (ref null any) (ref null eq) (any.convert_extern (local.get $a)))
          (br_on_cast_fail $external (ref null any) (ref null eq) (any.convert_extern (local.get $b)))
          (i32.const 0))
        (br_if $miss (i32.eqz))
        (return (extern.convert_any) (i32.const 1)))
      (ref.null eq)))
    (ref.null any)))
  #@(ref.null extern) #@(i32.const 0))

(defmacro define-native-tail-call (name arguments)
  (let ((count (length arguments)))
    `(define-runtime-function ,name
         (($function externref) ,@(loop for arg in arguments collect `(,arg externref))) (externref)
       (:export-raw ,(string-downcase (subseq (symbol-name name) 1)))
       (:locals ($header (ref $obj)) ,@(when (>= count 3) '(($integer-result :nullable-object))))
       ,(if (<= count 2)
            `(native-structure-entry-wat ,count)
            `(native-short-integer-call-wat ',arguments :held :primary 2))
       (native-generic-access-wat ',arguments t)
       (native-tail-call-wat ',arguments))))

(define-native-tail-call $native-tail-call1 ($a))
(define-native-tail-call $native-tail-call2 ($a $b))
(define-native-tail-call $native-tail-call3 ($a $b $c))
(define-native-tail-call $native-tail-call4 ($a $b $c $d))

;; Ordinary narrow descriptors contain only code data. The attachment's
;; mutable fields are never consulted for usage or executable permissions.
(define-runtime-function $native-required-arity (($encoded f64)) (i32)
  (:locals ($arity i32))
  #@(local.set $arity (i32.sub (i32.trunc_sat_f64_u (local.get $encoded)) (i32.const 2)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $arity) (i32.const 16))
    (f64.ne (local.get $encoded) (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2))))) :malformed-form)
  #@(local.get $arity))

(define-runtime-function $native-make-arity-code
    (($entry funcref) ($module externref) ($arity i32) ($usage i32)) (externref)
  (:export-raw "core-make-arity-code")
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $arity) (i32.const 4))
    (i32.eqz (ref.test (ref $native-direct-entry) (local.get $entry)))) :malformed-form)
  (wat-fail-when #@(i32.gt_u (local.get $usage) (i32.shl (i32.const 1) (local.get $arity))) :malformed-form)
  (wat-fail-when #@(i32.eqz (ref.test (ref null $native-bytes)
    (any.convert_extern (local.get $module)))) :malformed-form)
  #@(extern.convert_any (struct.new $native-arity-code
    (call $allocate-object-tag (i32.const 55)) (i32.const 0)
    (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2)))
    (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq)
    (ref.cast (ref null $native-bytes) (any.convert_extern (local.get $module)))
    (ref.cast (ref $native-direct-entry) (local.get $entry)) (i32.const 0) (local.get $usage))))

(define-runtime-function $native-arity-code-for
    (($fn (ref $native-function)) ($entry (ref $native-direct-entry)) ($arity i32) ($usage i32))
    ((ref $native-arity-code))
  (:locals ($module externref))
  #@(local.set $module (extern.convert_any (struct.get $native-function $module (local.get $fn))))
  #@(ref.cast (ref $native-arity-code) (any.convert_extern
    (if (result externref) (ref.is_null (table.get $native-arity-services (i32.const 0)))
      (then (call $native-make-arity-code (local.get $entry) (local.get $module)
        (local.get $arity) (local.get $usage)))
      (else (call_indirect $native-arity-services (type $native-arity-service)
        (local.get $entry) (struct.get $native-function $entry (local.get $fn))
        (local.get $module) (local.get $arity) (local.get $usage) (i32.const 0)))))))

(define-runtime-function $core-intern-restored-arity (($function externref)) ()
  (:export-raw "core-intern-restored-arity")
  (:locals ($fn (ref $native-function)) ($code (ref $native-arity-code)) ($arity i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  #@(local.set $fn (ref.cast (ref $native-function) (any.convert_extern (local.get $function))))
  #@(if (i32.eqz (ref.test (ref $native-arity-code) (struct.get $native-function $direct (local.get $fn))))
    (then (return)))
  #@(local.set $code (ref.cast (ref $native-arity-code) (struct.get $native-function $direct (local.get $fn))))
  #@(local.set $arity (call $native-required-arity (struct.get $obj $f (local.get $code))))
  (wat-fail-when #@(i32.gt_u (local.get $arity) (i32.const 4)) :malformed-form)
  (wat-fail-when #@(i32.or (f64.ne (struct.get $obj $f (local.get $code)) (struct.get $obj $f (local.get $fn)))
    (i32.eqz (ref.eq (struct.get $native-arity-code $module (local.get $code))
      (struct.get $native-function $module (local.get $fn))))) :malformed-form)
  (wat-fail-when #@(i32.gt_u (struct.get $native-arity-code $usage (local.get $code))
    (i32.shl (i32.const 1) (local.get $arity))) :malformed-form)
  #@(struct.set $native-function $direct (local.get $fn)
    (call $native-arity-code-for (local.get $fn) (struct.get $native-arity-code $entry (local.get $code))
      (local.get $arity) (struct.get $native-arity-code $usage (local.get $code)))))

(define-runtime-function $native-code-usage (($code (ref $native-direct-code))) (i32)
  #@(if (result i32) (ref.test (ref $native-arity-code) (local.get $code))
    (then (struct.get $native-arity-code $usage (ref.cast (ref $native-arity-code) (local.get $code))))
    (else (struct.get $obj $n (local.get $code)))))

(define-runtime-function $native-attach-direct (($function externref) ($entry funcref)) (externref)
  (:export-raw "native-attach-direct")
  #@(return_call $native-attach-code (local.get $function) (local.get $entry) (i32.const 0)))

(define-runtime-function $native-attach-code (($function externref) ($entry funcref) ($usage i32)) (externref)
  (:locals ($fn (ref $native-function)) ($arity i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  #@(local.set $fn (ref.cast (ref $native-function) (any.convert_extern (local.get $function))))
  #@(local.set $arity (call $native-required-arity (struct.get $obj $f (local.get $fn))))
  (wat-fail-when #@(i32.gt_u (local.get $usage) (i32.shl (i32.const 1) (local.get $arity))) :malformed-form)
  (wat-fail-when #@(i32.eqz (call $native-entry-valid (local.get $entry)
    (i32.add (i32.const 1) (i32.gt_u (local.get $arity) (i32.const 4))))) :malformed-form)
  ;; A static closure may already own its worker. An explicitly supplied
  ;; usage mask updates that attachment after both inputs have been checked.
  #@(if (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $fn))))
    (then
      (if (local.get $usage) (then (return_call $native-set-argument-usage
        (local.get $function) (i32.sub (local.get $usage) (i32.const 1)))))
      (return (local.get $function))))
  #@(if (i32.le_u (local.get $arity) (i32.const 4))
    (then (struct.set $native-function $direct (local.get $fn)
      (call $native-arity-code-for (local.get $fn) (ref.cast (ref $native-direct-entry) (local.get $entry))
        (local.get $arity) (local.get $usage)))
      (return (local.get $function))))
  #@(struct.set $native-function $direct (local.get $fn)
    (struct.new $native-direct-code (call $allocate-object-tag (i32.const 55)) (local.get $usage) (f64.const 0)
      (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq)
      (struct.get $native-function $module (local.get $fn))
      (ref.as_non_null (local.get $entry)) (i32.const 0)))
  #@(local.get $function))

(define-runtime-function $native-attach-direct-root
    (($function externref) ($entry funcref) ($arity i32)) (externref)
  (:export-raw "native-attach-direct-root")
  #@(return_call $native-attach-direct
    (extern.convert_any (call $native-with-arity (call $native-checked-designator (local.get $function)) (local.get $arity)))
    (local.get $entry)))

(define-runtime-function $core-attach-direct-root-usage
    (($function externref) ($entry funcref) ($arity i32) ($usage i32)) (externref)
  (:export-raw "core-attach-direct-root-usage")
  #@(return_call $native-attach-direct-usage
    (extern.convert_any (call $native-with-arity (call $native-checked-designator (local.get $function)) (local.get $arity)))
    (local.get $entry) (local.get $usage)))

(define-runtime-function $native-attach-certified-root
    (($function externref) ($entry funcref) ($arity i32)) (externref)
  ;; Only the trusted adapter may call this after auditing the final worker.
  ;; CORE exports are deliberately absent from native module imports.
  (:export-raw "core-native-attach-certified-root")
  (:locals ($fn (ref $native-function)) ($code (ref $native-direct-code)) ($slot i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  (wat-fail-when #@(i32.gt_u (local.get $arity) (i32.const 16)) :malformed-form)
  (wat-fail-when #@(i32.eqz (call $native-entry-valid (local.get $entry)
    (i32.add (i32.const 1) (i32.gt_u (local.get $arity) (i32.const 4))))) :malformed-form)
  #@(local.set $fn (ref.cast (ref $native-function) ,(native-object '(local.get $function))))
  (wat-fail-when #@(i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $fn)))) :malformed-form)
  #@(local.set $fn (ref.cast (ref $native-function)
    (call $native-with-arity (local.get $fn) (local.get $arity))))
  #@(local.set $slot (global.get $native-call-proof-next))
  #@(local.set $code (struct.new $native-direct-code
    (call $allocate-object-tag (i32.const 55)) (i32.const 0) (f64.const 0)
    (ref.null $digits) (ref.null eq) (ref.null eq) (ref.null eq)
      (struct.get $native-function $module (local.get $fn))
    (ref.as_non_null (local.get $entry))
    (i32.or (i32.shl (local.get $slot) (i32.const 5)) (i32.add (local.get $arity) (i32.const 1)))))
  ;; Canonical WasmGC types can be reproduced by supplied modules. The hint
  ;; alone is not authority: own this exact immutable code object privately.
  #@(array.set $objects (global.get $native-call-proofs) (local.get $slot) (local.get $code))
  #@(global.set $native-call-proof-next (i32.and (i32.add (local.get $slot) (i32.const 1)) (i32.const 15)))
  #@(struct.set $native-function $direct (local.get $fn) (local.get $code))
  #@(extern.convert_any (local.get $fn)))

(defun native-call-proof-wat (&optional arity (descriptor '(local.get $direct)))
  #@(i32.and
    (ref.eq ,descriptor (array.get $objects (global.get $native-call-proofs)
      (i32.and (i32.shr_u (local.get $proof) (i32.const 5)) (i32.const 15))))
    ,(wat-fragment
       (if arity
           #@(i32.eq (i32.and (local.get $proof) (i32.const 31)) (i32.const ,(1+ arity)))
           #@(f64.eq (struct.get $obj $f (ref.cast (ref $native-function) (local.get $name)))
             (f64.convert_i32_u (i32.add (i32.and (local.get $proof) (i32.const 31)) (i32.const 1))))))))

(define-runtime-function $native-check-scalar-inputs
    (($count i32) ($a externref) ($b externref) ($c externref) ($d externref) ($e externref)) ()
  (:export-raw "native-check-scalar-inputs")
  (wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 5)) :malformed-form)
  (runtime-wat-forms (loop for arg in '($a $b $c $d $e) collect
    `(drop (call $native-checked-value (local.get ,arg))))))

(define-runtime-function $native-scalar-ingress
    (($count i32) ($a externref) ($b externref) ($c externref) ($d externref) ($e externref)
     ($mode i32)) (i32 externref externref externref externref externref)
  (:export-raw "native-scalar-ingress")
  (:locals ($start i32) ($packet (ref $objects)))
  ;; Return A on top for the loader-checked overwrite. The remaining
  ;; results replace B..E and count, never retaining an earlier copy of A.
  #@(local.set $start (i32.and (local.get $mode) (i32.const 7)))
  #@(if (i32.eq (local.get $count) (i32.const -1)) (then
    ;; Snapshot short packets in the result tuple. Discard masks and
    ;; length-only dynamic rests retain the ordinary packet path.
    (block $ordinary
      (br_if $ordinary (i32.gt_u (local.get $mode) (i32.const 5)))
      (br_if $ordinary (i32.eqz (ref.test (ref $objects) (any.convert_extern (local.get $a)))))
      (local.set $packet (ref.cast (ref $objects) (any.convert_extern (local.get $a))))
      (local.set $count (array.len (local.get $packet)))
      (br_if $ordinary (i32.gt_u (local.get $count) (i32.const 5)))
      (br_if $ordinary (i32.and (i32.gt_s (local.get $count) (local.get $start))
        (i32.ne (local.get $count) (i32.add (local.get $start) (i32.const 2)))))
      (call $native-validate-packet (local.get $packet))
      ;; Successful padding checks cannot service callbacks or poll.
      (call $native-check-scalar-inputs (i32.const 0) (ref.null extern)
        (local.get $b) (local.get $c) (local.get $d) (local.get $e))
      (return (local.get $count)
        ,@(loop for index downfrom 4 to 0 collect
            `(extern.convert_any (call $native-packed-argument (local.get $packet) (i32.const ,index))))))
    (local.set $a (call $native-ingress-arguments (local.get $a)))
    (call $native-check-scalar-inputs (i32.const 0) (ref.null extern)
      (local.get $b) (local.get $c) (local.get $d) (local.get $e))
    (return (i32.const -1) (local.get $e) (local.get $d) (local.get $c) (local.get $b) (local.get $a))))
  #@(call $native-check-scalar-inputs (local.get $count) (local.get $a) (local.get $b)
    (local.get $c) (local.get $d) (local.get $e))
  ;; An odd or longer keyword suffix uses the full packet binder. Preserve
  ;; every operand including the first, even if a normal count discards it.
  #@(if (i32.and (i32.gt_s (local.get $count) (local.get $start))
        (i32.ne (local.get $count) (i32.add (local.get $start) (i32.const 2))))
    (then
      (local.set $packet (array.new_default $objects (local.get $count)))
      (block $done
        ,@(loop for arg in '($a $b $c $d $e) for i from 0
                append `((br_if $done (i32.eq (local.get $count) (i32.const ,i)))
                         (array.set $objects (local.get $packet) (i32.const ,i)
                           (ref.cast (ref null eq) (any.convert_extern (local.get ,arg)))))))
      (return (i32.const -1) (local.get $e) (local.get $d) (local.get $c) (local.get $b)
        (extern.convert_any (local.get $packet)))))
  #@(local.get $count) #@(local.get $e) #@(local.get $d) #@(local.get $c) #@(local.get $b)
  #@(if (result externref) (i32.and (local.get $mode)
        (i32.shl (i32.const 8) (local.get $count)))
    (then (ref.null extern)) (else (local.get $a))))

(define-runtime-function $native-attach-scalar-root (($function externref) ($worker funcref)) (externref)
  (:export-raw "core-native-attach-scalar-root")
  (:locals ($source (ref $native-function)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  #@(local.set $source (ref.cast (ref $native-function) (any.convert_extern (local.get $function))))
  (wat-fail-when #@(i32.or (i32.eqz (ref.test (ref $native-scalar-entry) (local.get $worker)))
    (i32.or (f64.ne (struct.get $obj $f (local.get $source)) (f64.const 1))
      (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $source)))))) :malformed-form)
  #@(extern.convert_any (call $native-scalar-owner (local.get $source)
    (ref.cast (ref $native-scalar-entry) (local.get $worker)) (ref.null $obj) (i32.const 0) (ref.null $vector))))

(define-runtime-function $native-scalar-owner
    (($source (ref $native-function)) ($worker (ref $native-scalar-entry)) ($code (ref null $obj)) ($id i32)
     ($map (ref null $vector)))
    (:object)
  (:locals ($fn (ref $native-scalar-function)) ($slot i32) ($counts i32))
  #@(local.set $slot (global.get $native-scalar-next))
  #@(if (i32.eqz (ref.is_null (table.get $native-scalar-services (i32.const 1)))) (then
    (local.set $counts (call_indirect $native-scalar-services (type $native-scalar-proof-service)
      (struct.get $native-function $entry (local.get $source)) (local.get $worker) (i32.const 1)))))
  #@(local.set $fn (struct.new $native-scalar-function
    (call $allocate-object-tag (i32.const 8)) (i32.const 0) (f64.const 1) (ref.null $digits)
    (struct.get $obj $a (local.get $source)) (struct.get $obj $b (local.get $source))
    (struct.get $obj $c (local.get $source)) (struct.get $native-function $module (local.get $source))
    (struct.get $native-function $entry (local.get $source)) (struct.get $native-function $code-size (local.get $source))
    (ref.null $native-direct-code) (local.get $code) (local.get $id) (local.get $map) (local.get $worker)
    (i32.or (local.get $slot) (i32.shl (local.get $counts) (i32.const 6)))))
  #@(call $runtime-owner-remember (global.get $native-scalar-owners) (local.get $slot) (local.get $fn))
  #@(global.set $native-scalar-next (i32.and (i32.add (local.get $slot) (i32.const 1)) (i32.const 63)))
  #@(local.get $fn))

;; Only runtime constructors can publish. Scalar workers and variable method
;; plans have disjoint physical types and separate bounded strong caches.
;; The per-instance weak service remembers their identities across eviction.
(define-runtime-function $runtime-owner-remember
    (($owners (ref $objects)) ($slot i32) ($object (ref eq))) ()
  #@(if (i32.eqz (ref.is_null (table.get $native-scalar-services (i32.const 0))))
    (then (drop (call_indirect $native-scalar-services (type $native-scalar-service)
      (extern.convert_any (local.get $object)) (i32.const 1) (i32.const 0)))))
  #@(array.set $objects (local.get $owners) (local.get $slot) (local.get $object)))

(define-runtime-function $runtime-owner-p
    (($owners (ref $objects)) ($slot i32) ($object (ref eq))) (i32)
  #@(local.set $slot (i32.and (local.get $slot) (i32.const 63)))
  #@(if (ref.eq (local.get $object) (array.get $objects (local.get $owners) (local.get $slot)))
    (then (return (i32.const 1))))
  #@(if (ref.is_null (table.get $native-scalar-services (i32.const 0))) (then (return (i32.const 0))))
  #@(if (call_indirect $native-scalar-services (type $native-scalar-service)
      (extern.convert_any (local.get $object)) (i32.const 0) (i32.const 0))
    (then
      (array.set $objects (local.get $owners) (local.get $slot) (local.get $object))
      (return (i32.const 1))))
  #@(i32.const 0))

(define-runtime-function $native-scalar-owner-p (($name (ref $native-scalar-function))) (i32)
  #@(return_call $runtime-owner-p (global.get $native-scalar-owners)
    (struct.get $native-scalar-function $slot (local.get $name)) (local.get $name)))

(define-runtime-function $native-scalar-ignores-first-p (($name (ref $native-scalar-function)) ($count i32)) (i32)
  ;; The caller authenticates the scalar body directly or through a
  ;; runtime-owned method plan and checks the mutable direct override.
  ;; The worker, entry and count bits on the scalar body are immutable.
  #@(i32.and (i32.le_u (local.get $count) (i32.const 5))
    (i32.and (i32.const 1) (i32.shr_u (struct.get $native-scalar-function $slot (local.get $name))
      (i32.add (local.get $count) (i32.const 6))))))

(defun native-held-scalar-wat (arguments ready capture)
  (let ((count (length arguments)))
    (wat-fragment #@(block $miss
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $held)))))
      (br_if $miss (i32.eqz (call $native-scalar-owner-p
        (ref.cast (ref $native-scalar-function) (local.get $held)))))
      ,@(loop for arg in arguments for val in '($arg0 $arg1 $arg2 $arg3)
              collect `(local.set ,val (call $native-checked-value (local.get ,arg))))
      ;; Keep the CALL and APPLY observations. A due service takes the ordinary
      ;; path before any debit or Lisp effects. CALL0 only enters APPLY.
      ,(native-bounded-work-debit-wat `(i32.const ,(if (or ready (zerop count)) 1 2)))
      ,(if capture
           '(return_call $native-unary-captured (local.get $held) (local.get $arg0) (local.get $compact))
           `(return_call $native-scalar-apply-ready
              (ref.cast (ref $native-scalar-function) (local.get $held)) (i32.const ,count)
              ,@(loop for val in '($arg0 $arg1 $arg2 $arg3) for i from 0
                      collect (if (< i count) `(local.get ,val) '(ref.null eq)))
              (ref.null eq) (i32.const 1)))))))

;; Elide only generated NIL padding. A dynamic arity or usage mask cannot
;; justify dropping a raw slot passed through the checked fixed-call ABI.
(defun native-ordinary-primary-call-wat (owner slots)
  (assert (= 4 (length slots)))
  (if (equal (cddr slots) '((ref.null eq) (ref.null eq)))
      `(return_call $native-ordinary-primary2 (local.get ,owner) ,@(subseq slots 0 2))
      `(return_call $native-admitted-primary (local.get ,owner) ,@slots)))

;; Dispatch a non-native generic directly from either a held or a named
;; entry. CALL3/4 observe entry before admitting operands, CALL1/2 after.
;; A failed debit leaves the entire observation to the ordinary path.
;; Only a physical native reference can survive service into the held path.
(defun native-primary-entry-wat (arguments target early)
  (let ((count (length arguments)))
    (wat-fragment
      #@(local.set $held (br_on_null $miss (block (result (ref null $native-function))
        (block $native (result (ref null $native-function))
          (local.set $candidate (block $object (result (ref $obj))
            (br_on_cast $native (ref null any) (ref $native-function) ,target)
            (br_on_cast $object (ref null any) (ref $obj))
            drop (br $native (ref.null $native-function))))
          (block $miss
            (br_if $miss (global.get $debug-evaluating))
            ;; Keep the generic hit on the same single header comparison.
            ,(let ((other '(i32.ne (struct.get $obj $n (local.get $candidate)) (i32.const 2147483645))))
               (if (cdr arguments)
                   `(if ,other (then ,(native-slot-entry-wat arguments '(local.get $candidate) :primary t)
                                     (br $miss)))
                   `(br_if $miss ,other)))
            (br_if $miss (i32.ne ,(wat-header-kind '(local.get $candidate)) (i32.const 8)))
            ,@(unless early (list (native-generic-access-wat arguments nil)))
            ,@(when early (list (native-bounded-work-debit-wat '(i32.const 1))))
            (local.get $candidate) (i32.const ,count)
            ,@(mapcar #'native-call-operand-wat arguments)
            ,@(unless early (list (native-bounded-work-debit-wat '(i32.const 1))))
            ,@(make-list (- 4 count) :initial-element '(ref.null eq))
            (return_call $generic-checked-primary))
          (ref.null $native-function))
        ,@(when early '((if (global.get $thread-active) (then (call $thread-checkpoint)))))))))))

(defun native-held-call-wat (arguments &key capture (target '(any.convert_extern (local.get $function))))
  (when capture (assert (= 1 (length arguments))))
  (let ((early-entry (>= (length arguments) 3))
        (arity (+ 2 (length arguments)))
        (slots (loop for val in '($arg0 $arg1 $arg2 $arg3) for i from 0
                     collect (if (< i (length arguments)) `(local.get ,val) '(ref.null eq)))))
    (wat-fragment
      #@(block $miss
        ,(if (and arguments (not capture))
             (native-primary-entry-wat arguments target early-entry)
             (runtime-wat-sequence
               #@(br_if $miss (i32.eqz (ref.test (ref $native-function) ,target)))
               #@(local.set $held (ref.cast (ref $native-function) ,target))))
        (br_if $miss (i32.or (struct.get $obj $n (local.get $held))
          (i32.ne (i32.and (struct.get $obj $tag (local.get $held)) (i32.const 63)) (i32.const 8))))
        (if (f64.ne (struct.get $obj $f (local.get $held)) (f64.const ,arity))
          (then
            (if (ref.test (ref $native-scalar-function) (local.get $held))
              (then ,(native-held-scalar-wat arguments early-entry capture)))
            (br $miss)))
        (local.set $direct (br_on_null $miss (struct.get $native-function $direct (local.get $held))))
        (br_if $miss (global.get $debug-evaluating))
        ;; Admit operands before debiting the nonservicing entry observation.
        ;; CALL3 and CALL4 own that observation before deciding dispatch.
        ,@(loop for arg in arguments for val in '($arg0 $arg1 $arg2 $arg3)
                collect `(local.set ,val (call $native-checked-value (local.get ,arg))))
        ,@(unless early-entry (list (native-bounded-work-debit-wat '(i32.const 1))))
        ;; Base descriptors carry an untrusted hint. The ready adapter checks
        ;; the runtime-owned certificate before ordinary entry selection.
        ,@(if capture
              `((if (i32.or (ref.test (ref $native-arity-code) (local.get $direct))
                            (i32.eqz (struct.get $native-direct-code $call-proof (local.get $direct))))
                  (then (return_call $native-unary-captured (local.get $held) (local.get $arg0) (local.get $compact))))
                (return_call $native-capture-result
                  (call $native-direct-full (local.get $held) ,@slots) (local.get $compact)))
              `((if (ref.test (ref $native-arity-code) (local.get $direct))
                  (then ,(native-ordinary-primary-call-wat '$held slots)))
                (return_call $native-direct-apply-ready (local.get $held) ,@slots)))))))

;; A framed call returns either a full internal value group or an external
;; primary / value list. Match that result type at the cleanup owner so
;; selection and argument adapters need not remain on the Wasm stack.
(defun native-ieee-result-wat ()
  (runtime-wat-sequence
    #@(if (i32.eqz (i32.and (local.get $flags) (i32.const 1)))
      (then (local.set $result (call $value-list (local.get $result)))))
    #@(call $clear-values)
    #@(extern.convert_any (local.get $result))))

(defun native-framed-worker-wat (invoke &optional internal-result outer leaf)
  ;; A leaf expression branches to FRAMED on a failed proof. Otherwise
  ;; its only exit calls RETURN1 on an admitted value. Both paths use
  ;; exactly the same group conversion, including a one-value NIL.
  (let ((protected #@(drop ,(wat-apply-frame #@(call $native-checked-value ,(wat-fragment invoke)) '$name outer))))
    (runtime-wat-sequence
      (if leaf
          #@(block $complete
            (block $framed
              (local.set $result (ref.cast (ref null eq) (any.convert_extern ,(wat-fragment leaf))))
              (br $complete))
            ,(wat-fragment protected))
          protected)
      (if internal-result #@(local.get $result) (native-ieee-result-wat)))))

;; The caller owns the checkpoint and has not called Lisp or polled since
;; checking the selected entry. A leaf must have a runtime-owned certificate.
(defun native-direct-ready-wat (full)
  (let ((leaf '(call_ref $native-direct-entry (extern.convert_any (local.get $name))
                 (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
                 (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d))
                 (call $native-narrow-entry (local.get $name) (local.get $direct)))))
    (runtime-wat-sequence
      #@(local.set $direct (ref.as_non_null (struct.get $native-function $direct (local.get $name))))
      #@(local.set $proof (struct.get $native-direct-code $call-proof (local.get $direct)))
      #@(if (i32.and (i32.ne (local.get $proof) (i32.const 0))
            (i32.and (i32.eqz (global.get $debug-evaluating))
              (i32.eqz (ref.test (ref $native-debug-function) (local.get $name)))))
        (then
          (if ,(wat-fragment (native-call-proof-wat))
            ;; The audited worker cannot poll, signal or change dynamic roots.
            ;; Its final RETURN1 normalizes exactly one value.
            (then ,(if full
                       `(return (ref.cast (ref null eq) (any.convert_extern ,leaf)))
                       `(return_call_ref ,@(cdr leaf)))))))
      #@(return_call ,(if full '$native-ordinary-full '$native-ordinary-primary)
        (local.get $name)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))

(define-runtime-function $native-direct-apply-ready
    (($name (ref $native-function)) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (externref)
  (:locals ($direct (ref $native-direct-code)) ($proof i32))
  (native-direct-ready-wat nil))

(define-runtime-function $native-direct-full
    (($name (ref $native-function)) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  (:locals ($direct (ref $native-direct-code)) ($proof i32))
  (native-direct-ready-wat t))

(defun native-packet-slots-wat (width)
  (loop for index below width collect
        (wat-fragment
          #@(if (result externref) (i32.and (local.get $usage) (i32.const ,(ash 1 index)))
            (then (extern.convert_any (array.get $objects (local.get $packet) (i32.const ,index))))
            (else (ref.null extern))))))

;; The null entry case is either an exact direct call with up to four slots
;; or a runtime-authenticated five-argument scalar. Check a narrow descriptor
;; inside the frame. All packet reads precede transfer to the guest worker.
(define-runtime-function $native-short-packet
    (($name (ref $native-function)) ($packet (ref $objects)) ($usage i32)) (externref)
  #@(if (i32.le_u (array.len (local.get $packet)) (i32.const 4))
    (then (return_call_ref $native-direct-entry (extern.convert_any (local.get $name))
      ,@(native-packet-slots-wat 4)
      (call $native-narrow-entry (local.get $name)
        (ref.as_non_null (struct.get $native-function $direct (local.get $name)))))))
  #@(return_call_ref $native-scalar-entry (extern.convert_any (local.get $name)) (i32.const 5)
    ,@(loop for i below 5 collect `(extern.convert_any (array.get $objects (local.get $packet) (i32.const ,i))))
    (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $name)))))

;; Selection, leaf admission and slot extraction share one interval.
;; Otherwise the frame protects both execution and result validation.
(defun native-packet-worker-wat (internal &optional admitted)
  (native-framed-worker-wat
    #@(if (result externref) (ref.is_null (local.get $entry))
      (then (call $native-short-packet (local.get $name) (local.get $packet) (local.get $usage)))
      (else (call $native-shared-wide-packet (local.get $packet) (extern.convert_any (local.get $name))
        (local.get $usage) (ref.as_non_null (local.get $entry)))))
    internal nil
    (when admitted #@(block (result externref)
      (br_if $framed (i32.eqz (call $native-leaf-p (local.get $name) (i32.eqz (ref.is_null (local.get $entry))))))
      (if (result externref) (ref.is_null (local.get $entry))
        (then (call_ref $native-direct-entry (ref.null extern) ,@(native-packet-slots-wat 4)
          (call $native-narrow-entry (local.get $name)
            (ref.as_non_null (struct.get $native-function $direct (local.get $name))))))
        (else (call $native-shared-wide-packet (local.get $packet) (ref.null extern)
          (local.get $usage) (ref.as_non_null (local.get $entry)))))))))

(define-runtime-function $native-packet-worker
    (($name (ref $native-function)) ($packet (ref $objects)) ($entry (ref null $native-wide-entry))
     ($usage i32)) (:nullable-object)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  ;; Binding and service can intervene between slot checks for a bound
  ;; method, so this packet still needs its ordinary frame.
  (native-packet-worker-wat t))

(define-runtime-function $native-packet-worker-value
    (($name (ref $native-function)) ($packet (ref $objects)) ($entry (ref null $native-wide-entry))
     ($usage i32) ($flags i32)) (externref)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (native-packet-worker-wat nil t))

(define-runtime-function $native-packet-worker-captured
    (($name (ref $native-function)) ($packet (ref $objects)) ($entry (ref null $native-wide-entry))
     ($usage i32)) (externref externref externref externref i32)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (native-packet-worker-wat t t)
  #@(return_call $native-compact-captured-result))

(defmacro define-native-workers (full captured paired parameters invoke &key external spread-check)
  (let ((locals '(:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
                          ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))))
    `(progn
       ,@(when external
           `((define-runtime-function ,external (,@parameters ($flags i32)) (externref)
               ,locals (native-framed-worker-wat ,invoke))))
       (define-runtime-function ,full ,parameters (:nullable-object)
         ,locals (native-framed-worker-wat ,invoke t))
       ;; Capture before any checkpoint or callout can replace the group.
       (define-runtime-function ,captured ,parameters (externref externref externref externref i32)
         ,locals (native-framed-worker-wat ,invoke t)
         #@(return_call $native-fixed-captured-result))
       (define-runtime-function ,paired (,@parameters ($outer :nullable-object) ($flags i32)) (externref)
         (,@locals ($inner-slot i32) ($inner-frame :nullable-object))
         (native-framed-worker-wat ,(if spread-check `(,spread-check ,invoke) invoke) nil '$outer)))))

;; No poll or callout separates selection from this frame. Recover the live
;; descriptor from NAME and check its actual entry in the protected region.
(defun native-ordinary-worker-wat (&optional (width 4))
  #@(call_ref $native-direct-entry (extern.convert_any (local.get $name))
    ,@(loop for slot in '($a $b $c $d) for index from 0
            collect (if (< index width) `(extern.convert_any (local.get ,slot)) '(ref.null extern)))
    (call $native-narrow-entry (local.get $name)
      (ref.as_non_null (struct.get $native-function $direct (local.get $name))))))

;; The worker can return any number of values. Admit the result in the
;; protected frame and consume the group after cleanup. Keep only the
;; supplied slots in the owner frame when padding is statically NIL.
(defmacro define-native-ordinary-result (name width &key list-result admitted)
  `(define-runtime-function ,name
       (($name (ref $native-function))
        ,@(loop for slot in '($a $b $c $d) repeat width collect `(,slot :nullable-object)))
       (externref)
     (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
              ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
     ,@(when admitted
         `(#@(if (call $native-leaf-p (local.get $name) (i32.const 0))
             (then (return_call_ref $native-direct-entry (ref.null extern)
               ,@',(loop for arg in '($a $b $c $d) for index from 0
                        collect (if (< index width) `(extern.convert_any (local.get ,arg)) '(ref.null extern)))
               (ref.cast (ref $native-direct-entry) (struct.get $native-direct-code $entry
                 (ref.as_non_null (struct.get $native-function $direct (local.get $name))))))))))
     (native-framed-worker-wat (native-ordinary-worker-wat ,width) t)
     ,@(when list-result (list #@(call $value-list)))
     #@(call $clear-values)
     #@(extern.convert_any)))

(define-native-ordinary-result $native-ordinary-primary 4)
;; Held and exact IEEE entries have checked every slot with no intervening
;; service. The ordinary post-service adapters keep their original frames.
(define-native-ordinary-result $native-ordinary-primary2 2 :admitted t)
(define-native-ordinary-result $native-admitted-primary 4 :admitted t)
(define-native-ordinary-result $native-ordinary-list 4 :list-result t)

(define-native-workers $native-ordinary-full $native-ordinary-captured $native-ordinary-spread
    (($name (ref $native-function))
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
  (native-ordinary-worker-wat))

;; Short APPLY has already checked and copied up to four operands. Authenticate
;; inside the paired frame so even a displaced owner can use the same stack
;; depth. An unauthenticated function gets only its ordinary packet entry,
;; as in APPLY0-READY-MODE. Neither path owes another checkpoint or frame.
(defun native-checked-spread-wat (invoke)
  #@(if (result externref) (call $native-scalar-owner-p (local.get $name))
    (then ,(wat-fragment invoke))
    (else (call_ref $native-entry (extern.convert_any (local.get $name))
      (extern.convert_any (call $generic-recent-small-packet (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
      (struct.get $native-function $entry (local.get $name))))))

(define-native-workers $native-scalar-full $native-scalar-captured $native-scalar-spread
    (($name (ref $native-scalar-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($e :nullable-object))
  #@(call_ref $native-scalar-entry (extern.convert_any (local.get $name))
    (local.get $count) (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
    (extern.convert_any (local.get $c)) (extern.convert_any (local.get $d)) (extern.convert_any (local.get $e))
    (struct.get $native-scalar-function $worker (local.get $name)))
  :external $native-scalar-apply-ready :spread-check native-checked-spread-wat)

(define-runtime-function $native-set-argument-usage (($function externref) ($usage i32)) (externref)
  (:export-raw "native-set-argument-usage")
  (:locals ($body (ref $native-function)) ($arity i32))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  #@(local.set $body (ref.cast (ref $native-function) (any.convert_extern (local.get $function))))
  (wat-fail-when #@(ref.is_null (struct.get $native-function $direct (local.get $body))) :malformed-form)
  #@(local.set $arity (call $native-required-arity (struct.get $obj $f (local.get $body))))
  (wat-fail-when #@(i32.ge_u (local.get $usage) (i32.shl (i32.const 1) (local.get $arity))) :malformed-form)
  ;; A mask change replaces only this closure's immutable narrow descriptor.
  #@(if (ref.test (ref $native-arity-code) (struct.get $native-function $direct (local.get $body)))
    (then
      (struct.set $native-function $direct (local.get $body)
        (call $native-arity-code-for (local.get $body)
          (call $native-narrow-entry (local.get $body)
            (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
          (local.get $arity) (i32.add (local.get $usage) (i32.const 1))))
      (return (local.get $function))))
  ;; Zero denotes an unknown argument usage mask.
  #@(struct.set $obj $n (ref.as_non_null (struct.get $native-function $direct (local.get $body)))
    (i32.add (local.get $usage) (i32.const 1)))
  #@(local.get $function))

(define-runtime-function $native-shared-argument
    (($args externref) ($usage i32) ($index i32)) (externref)
  (:locals ($tail (ref null any)) ($cell (ref $cons)) ($offset i32))
  ;; Only the fixed-arity adapter calls this helper. The mask excludes
  ;; padding and the arity check validated each packet slot, vector slot or CAR.
  #@(if (i32.eqz (i32.and (i32.shr_u (local.get $usage) (local.get $index)) (i32.const 1)))
    (then (return (ref.null extern))))
  #@(block $list (result (ref null any))
    (return (extern.convert_any (array.get $objects
      (br_on_cast_fail $list (ref null any) (ref $objects) (any.convert_extern (local.get $args)))
      (local.get $index)))))
  #@(local.set $tail)
  ;; At most fifteen CDRs, with no service point between validation and
  ;; projection. Keep the original root and index for other representations.
  #@(block $other (result (ref null any))
    (loop $next
      (local.set $cell (br_on_cast_fail $other (ref null any) (ref $cons) (local.get $tail)))
      (if (i32.eq (local.get $offset) (local.get $index))
        (then (return (extern.convert_any (struct.get $cons $car (local.get $cell))))))
      (local.set $tail (struct.get $cons $cdr (local.get $cell)))
      (local.set $offset (i32.add (local.get $offset) (i32.const 1)))
      (br $next))
    unreachable)
  #@(drop)
  #@(return_call $native-argument (local.get $args) (local.get $index)))

(defun native-packed-argument-wat (index)
  `(call $native-shared-argument (local.get $args) (local.get $usage) (i32.const ,index)))

(define-runtime-function $native-packet-usage (($code (ref $native-direct-code)) ($arity i32)) (i32)
  ;; Zero encodes unknown usage. Subtracting one then includes every actual.
  #@(i32.and (i32.sub (i32.shl (i32.const 1) (local.get $arity)) (i32.const 1))
             (i32.sub (call $native-code-usage (local.get $code)) (i32.const 1))))

(define-runtime-function $native-shared-entry (($function externref) ($args externref)) (externref)
  (:export-raw "native-shared-entry")
  (:locals ($body (ref $native-function)) ($arity i32) ($usage i32) ($code (ref $native-direct-code))
           ($entry (ref func)))
  ;; The caller established its Lisp frame and cleanup. Tail-call the worker
  ;; from this checked adapter without adding another Lisp frame.
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $function)))) :malformed-form)
  #@(local.set $body (ref.cast (ref $native-function) (any.convert_extern (local.get $function))))
  (wat-fail-when #@(ref.is_null (struct.get $native-function $direct (local.get $body))) :malformed-form)
  #@(local.set $arity (call $native-required-arity (struct.get $obj $f (local.get $body))))
  #@(local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
  #@(local.set $usage (call $native-packet-usage (local.get $code) (local.get $arity)))
  #@(call $native-check-arguments (local.get $args) (local.get $arity) (local.get $arity))
  #@(if (i32.le_u (local.get $arity) (i32.const 4))
    (then (return_call_ref $native-direct-entry (local.get $function)
      ,@(loop for index below 4 collect (native-packed-argument-wat index))
      (call $native-narrow-entry (local.get $body) (local.get $code)))))
  #@(local.set $entry (struct.get $native-direct-code $entry (local.get $code)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $native-wide-entry) (local.get $entry))) :malformed-form)
  ;; The arity check validated every raw slot. Split only the extraction
  ;; after admission, leaving the narrow and list adapter frame unchanged.
  #@(block $list-arguments (result (ref null any))
    (return_call $native-shared-wide-packet
      (br_on_cast_fail $list-arguments (ref null any) (ref $objects)
        (any.convert_extern (local.get $args)))
      (local.get $function) (local.get $usage)
      (ref.cast (ref $native-wide-entry) (local.get $entry))))
  #@(drop)
  #@(return_call_ref $native-wide-entry (local.get $function)
    ,@(loop for index below 16 collect (native-packed-argument-wat index))
    (ref.cast (ref $native-wide-entry) (local.get $entry))))

(defun native-wide-integer-call-wat (operands)
  ;; Closed workers can enter this sixteen-slot ABI with five through eight
  ;; operands. Its boundary, entry observation and live name resolution are
  ;; complete. Only a tail application has another checkpoint to debit.
  (wat-fragment #@(block $integer-miss
    (br_if $integer-miss (i32.or (i32.gt_u (local.get $arity) (i32.const 8))
      (i32.and (local.get $flags) (i32.const 128))))
    (br_if $integer-miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $arg0)))))
    (br_if $integer-miss (i32.eqz (ref.test (ref i31) (any.convert_extern
      ,(native-short-integer-last-wat (subseq operands 0 8) '(local.get $arity) 5)))))
    (call $native-short-integer8 (local.get $name) (i32.const 0) (local.get $arity)
      (i32.ne (local.get $tail) (i32.const 0)) (i32.ne (local.get $tail) (i32.const 0))
      ,@(subseq operands 0 8))
    (i32.eqz) (br_if $integer-miss) (local.set $result)
    (call $clear-values)
    (if (local.get $tail) (then (return (extern.convert_any (local.get $result)))))
    (br $wide-result))))

(defmacro define-native-wide-call ()
  (let* ((arguments (loop for i below 16 collect (intern (format nil "$ARG~D" i) :miricl)))
         (operands (mapcar (lambda (name) `(local.get ,name)) arguments))
         (call-operands `((extern.convert_any (local.get $name)) ,@operands
                          (ref.as_non_null (local.get $entry)))))
    `(define-runtime-function $native-wide-call
         (($function externref) ,@(mapcar (lambda (name) (list name 'externref)) arguments) ($flags i32)) (externref)
       (:export-raw "native-wide-call")
       (:locals ($name :nullable-object) ($args (ref $objects)) ($arity i32)
                ($tail i32) ($body (ref $native-function)) ($target funcref) ($entry (ref null $native-wide-entry))
                ($direct (ref $native-direct-code)) ($proof i32) ($generic i32)
                ($scope-snapshot (ref $objects))
                ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32) ($backtrace-frame :nullable-object)
                ($result :nullable-object))
       #@(local.set $arity (i32.and (local.get $flags) (i32.const 31)))
       ;; Bit 128 requests a constructor probe only for an odd primary call.
       ;; Every other flag combination retains its ordinary validation.
       (wat-fail-when #@(i32.or
         (i32.and (i32.gt_u (local.get $flags) (i32.const 80))
           (i32.ne (i32.and (local.get $flags) (i32.const -31)) (i32.const 161)))
         (i32.or (i32.lt_u (local.get $arity) (i32.const 5))
                 (i32.gt_u (local.get $arity) (i32.const 16)))) :malformed-form)
       #@(local.set $name (call $native-checked-designator (local.get $function)))
       ,@(loop for operand in operands collect `(wat-fragment (wat-string '(drop (call $native-checked-value ,operand)))))
       #@(local.set $tail (i32.and (local.get $flags) (i32.const 64)))
       ;; Only a nonservicing generic entry can reuse the checked slots.
       ;; Wider generic tails already use APPLY's frame and full results.
       ;; Leave constructor probes and live symbol resolution in place.
       #@(block $wide-result (block $pack
       (block $miss
         (br_if $miss (i32.or (i32.and (local.get $flags) (i32.const 128)) (global.get $debug-evaluating)))
         (br_if $miss (ref.test (ref $native-function) (local.get $name)))
         ,(native-generic-packet-entry-wat '(i32.ne (local.get $tail) (i32.const 0)))
         (local.set $generic (i32.const 1))
         (br $pack))
       (if (i32.or (local.get $tail) (global.get $thread-active)) (then (call $thread-checkpoint)))
       (if (call $symbolp (local.get $name))
         (then (local.set $name (call $fdefinition (local.get $name)))))
       (block $fallback
         (br_if $fallback (global.get $debug-evaluating))
         (br_if $fallback (i32.eqz (ref.test (ref $native-function) (local.get $name))))
         (br_if $fallback (i32.and (i32.ne (local.get $tail) (i32.const 0))
           (ref.test (ref $native-debug-function) (local.get $name))))
         (local.set $body (ref.cast (ref $native-function) (local.get $name)))
         (br_if $fallback (f64.ne (struct.get $obj $f (local.get $body))
           (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2)))))
         (br_if $fallback (ref.is_null (struct.get $native-function $direct (local.get $body))))
         (local.set $direct (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
         (local.set $target (struct.get $native-direct-code $entry (local.get $direct)))
         (br_if $fallback (i32.eqz (ref.test (ref $native-wide-entry) (local.get $target))))
         (local.set $entry (ref.cast (ref $native-wide-entry) (local.get $target)))
         (if (local.get $tail)
           (then
             (if (global.get $backtrace-depth)
               (then (call $replace-backtrace-frame
                 ,(backtrace-slot-wat) (local.get $name))))
             (call $clear-values)
             (return_call_ref $native-wide-entry ,@',call-operands)))
         (local.set $proof (struct.get $native-direct-code $call-proof (local.get $direct)))
         (if (i32.and (i32.ne (local.get $proof) (i32.const 0))
               (i32.eqz (ref.test (ref $native-debug-function) (local.get $name))))
           (then (if ,(wat-fragment (native-call-proof-wat))
             (then
               (local.set $result (call $native-checked-value (call_ref $native-wide-entry ,@',call-operands)))
               (br $wide-result)))))
         ,(wat-apply-frame #@(call $native-checked-value (call_ref $native-wide-entry ,@',call-operands)))
         (drop)
         (br $wide-result))
       ,(native-wide-integer-call-wat ',operands))
       (local.set $args (array.new_default $objects (local.get $arity)))
       (block $packet-ready
         ,@',(loop for operand in operands for index from 0 append
                 (when (>= index 5)
                   (list `(br_if $packet-ready (i32.eq (local.get $arity) (i32.const ,index)))))
                 collect `(array.set $objects (local.get $args) (i32.const ,index) (ref.cast (ref null eq) (any.convert_extern ,operand)))))
       (if (local.get $generic) (then
         (if (local.get $tail)
           (then (return_call $native-generic-packet-tail (local.get $name) (local.get $args))))
         (local.set $result (call $native-generic-packet (local.get $name) (local.get $args)))
         (br $wide-result)))
       (if (i32.and (local.get $flags) (i32.const 128)) (then
         (local.set $result (call $constructor-site-call (local.get $name)
           (array.get $objects (local.get $args) (i32.const 0)) (ref.null eq) (ref.null eq)
           (local.get $arity) (local.get $args)))
         (br_if $wide-result (i32.eqz (ref.is_null (local.get $result))))))
       (if (local.get $tail)
         (then (return_call $native-tail-dispatch (extern.convert_any (local.get $name))
           (extern.convert_any (local.get $args)) (i32.const 1))))
       (local.set $result (call $apply-ready (local.get $name) (local.get $args))))
       #@(if (i32.eqz (i32.and (local.get $flags) (i32.const 32)))
         (then (local.set $result (call $value-list (local.get $result)))))
       #@(call $clear-values)
       #@(extern.convert_any (local.get $result)))))

(define-native-wide-call)

(define-runtime-function $native-attach-direct-usage
    (($function externref) ($entry funcref) ($usage i32)) (externref)
  (:export-raw "native-attach-direct-usage")
  (wat-fail-when #@(i32.lt_s (local.get $usage) (i32.const 0)) :malformed-form)
  #@(return_call $native-attach-code (local.get $function) (local.get $entry)
    (i32.add (local.get $usage) (i32.const 1))))

(defun native-direct-call-wat (arity &optional typed-function arguments)
  ;; The caller has serviced entry and checked the function and exact arity.
  (let ((fn (or typed-function
                `(ref.cast (ref $native-function) ,(native-object '(local.get $function))))))
    (wat-fragment
      #@(if (i32.eqz (i32.or (global.get $debug-evaluating)
                           (ref.is_null (struct.get $native-function $direct ,fn))))
          (then (return_call $native-direct-apply-ready ,fn
            ,@(or arguments
                  (loop for arg in '($a $b $c $d) repeat arity
                        collect (native-object `(local.get ,arg))))
            ,@(make-list (- 4 arity) :initial-element '(ref.null eq))))))))

;; Checked callers already own the application checkpoint. Resolve the live
;; binding and admit its exact attached worker without polling or calling Lisp.
(define-runtime-function $native-symbol-fixed-function
    (($name :nullable-object) ($count i32)) (:nullable-object)
  (:locals ($value :nullable-object) ($body (ref $native-function)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (call $symbolp (local.get $name))))
    (local.set $value (call $function-binding (local.get $name)))
    (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $value))))
    (local.set $body (ref.cast (ref $native-function) (local.get $value)))
    (br_if $miss (f64.ne (struct.get $obj $f (local.get $body))
      (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
    (br_if $miss (ref.is_null (struct.get $native-function $direct (local.get $body))))
    (return (local.get $body)))
  #@(ref.null eq))

(defun native-symbol-fixed-call-wat (arity &optional (function-object (native-object '(local.get $function))))
  ;; Keep actual-function and builtin fast paths ahead of this speculative
  ;; fallback. DIRECT-RESULT is scratch until either this hit or ordinary APPLY.
  (let ((arguments (case arity (1 '((local.get $a)))
                     (2 '((local.get $a) (local.get $b)))
                     (3 (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c)))
                     (4 (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c $d))))))
    (wat-fragment #@(block $symbol-miss
      (local.set $direct-result (call $native-symbol-fixed-function
        ,function-object (i32.const ,arity)))
      (br_if $symbol-miss (ref.is_null (local.get $direct-result)))
      (return_call $native-direct-apply-ready
        (ref.cast (ref $native-function) (local.get $direct-result))
        ,@(loop for index below 4 collect (if (< index arity) (nth index arguments) '(ref.null eq))))))))

(defun native-generic-fast-call-wat (arity &optional ready
                                    (function-object '(call $native-checked-designator (local.get $function)))
                                    arguments)
  (let* ((names (case arity (0 nil) (1 '($value)) (2 '($left $right))
                         (3 '($a $b $c)) (4 '($a $b $c $d))))
         (id (if (zerop arity) `(call $native-builtin-id ,(native-object '(local.get $function))) '(local.get $id)))
         (expected (if (= arity 3) -2147483646 2147483644)))
    (wat-fragment #@(if (i32.and (i32.eq ,id (i32.const ,expected))
                                (i32.eqz (global.get $debug-evaluating)))
      (then
        ,@(unless ready '((if (global.get $thread-active) (then (call $thread-checkpoint)))))
        (return_call $native-fixed-value-ready
          ,function-object
          ,@(loop for index below 4 collect (if (< index arity)
               (if arguments (nth index arguments)
                   `(call $native-checked-value (local.get ,(nth index names)))) '(ref.null eq)))
          (i32.const ,(logior 8 arity))))))))

(defun fixed-input-character-functions (arity)
  ;; Only an explicit stream can take the bounded read path.
  (case arity
    (1 '(read-char read-char-no-hang))
    ((2 3 4) '(read-char read-char-no-hang peek-char))))

(defun fixed-character-functions (arity)
  (case arity (1 '(code-char char-code char-int)) (2 '(char schar))))

;; A success may be NIL. Each adapter consumes the status separately,
;; retaining every original operand and checkpoint on a miss.
(defun bounded-item-call-wat (mode)
  (let* ((standard (eq mode :standard))
         (full (eq mode :full))
         (ids (mapcar #'runtime-symbol-id '(find position count)))
         (name (case mode
                 (:standard '(call $standard-function-code (local.get $code)))
                 (:held '(local.get $function-object))
                 (t '(local.get $name))))
         (id (if standard '(i32.sub (local.get $code) (i32.const 1)) '(local.get $id)))
         (units (ecase mode (:standard 2) ((:held :tail) 1) (:full 0))))
    (wat-integer-branch (if standard '(local.get $code) id)
      (if standard (mapcar #'1+ ids) ids)
      (wat-fragment #@(block $skip-item
        ,(if (member mode '(:full :tail))
             '(br_if $skip-item (i32.ne (local.get $count) (i32.const 2)))
             (wat-fragment ""))
        (call $bounded-packed-item ,name ,id (local.get $a) (local.get $b) (i32.const ,units))
        (br_if $skip-item (i32.eqz))
        ,(if full '(return) '(return (extern.convert_any))))))))

;; The exact operation and arity bound the dense standard binding read.
;; Held CALL3 reverses IDs for SETF. A and B enter the worker as raw values.
;; Check the unused EOF and recursive options too, before consuming input.
(defun fixed-input-character-call-wat (arity &optional (demand :external))
  (let* ((standard (eq demand :standard))
         (ids (mapcar #'runtime-symbol-id (fixed-input-character-functions arity)))
         (reversed (and (not standard) (= arity 3)))
         (id (cond (standard '(i32.sub (local.get $code) (i32.const 1)))
                   (reversed '(i32.sub (i32.const -2) (local.get $id)))
                   (t '(local.get $id))))
         (name (if standard
                   `(array.get $objects (struct.get $symbol-index $dense
                      (global.get $standard-function-bindings)) ,id)
                   '(local.get $function-object)))
         (args (cond ((and standard (= arity 1)) '($value))
                     ((and standard (= arity 2)) '($left $right))
                     (t (subseq '($a $b $c $d) 0 arity))))
         (operands (loop for arg in args collect
                     (if (or standard (>= arity 3)) `(any.convert_extern (local.get ,arg))
                         `(local.get ,arg))))
         (hit `(br_on_null $skip-character (call $fixed-input-character ,name ,id
                   ,(first operands) ,(or (second operands) '(ref.null eq))
                   (i32.const ,(if standard 2 1))))))
    (wat-integer-branch (if standard '(local.get $code) '(local.get $id))
      (cond (standard (mapcar #'1+ ids))
            (reversed (mapcar (lambda (id) (- -2 id)) ids))
            (t ids))
      (wat-fragment #@(block $skip-character
        ,@(when standard
            (loop for operand in (cddr operands) collect
              `(if (i32.eqz (ref.is_null ,operand))
                 (then (br_if $skip-character (i32.eqz (call $lisp-value-p ,operand)))))))
        (return ,(if (eq demand :full) hit `(extern.convert_any ,hit))))))))

;; A prefix uses the same nonservicing guards as a successful scalar read.
;; The source, cursor and construction-time bounds must all still be live.
(define-runtime-section flat-input-window-wat (input)
  #@(br_if $miss (i32.eqz (ref.test (ref $obj) ,input)))
  #@(local.set $stream (ref.cast (ref $obj) ,input))
  #@(br_if $miss (i32.ne ,(wat-header-kind '(local.get $stream)) (i32.const 39)))
  #@(br_if $miss (ref.eq (local.get $stream) (global.get $reader-stream)))
  #@(br_if $miss (i32.eqz (ref.is_null (struct.get $obj $c (local.get $stream)))))
  #@(local.set $position (struct.get $obj $n (local.get $stream)))
  #@(local.set $end (call $string-input-limit (local.get $stream) (local.get $position)))
  #@(br_if $miss (i32.lt_s (local.get $end) (i32.const 0)))
  #@(br_if $miss (i32.eq (local.get $position) (local.get $end)))
  #@(local.set $text (struct.get $obj $a (local.get $stream)))
  #@(br_if $miss (i32.gt_s (local.get $end) (call $array-numeric-capacity (i32.const 1) (local.get $text)))))

(define-runtime-function $fixed-input-character
    (($name :nullable-object) ($id i32) ($a (ref null any)) ($b (ref null any)) ($units i32))
    (:nullable-object)
  (:locals ($stream (ref $obj)) ($peek i32) ($position i32) ($end i32)
           ($text :nullable-object) ($code i32))
  ;; Only an open, inactive, flat string stream can succeed. EOF, views,
  ;; skipping peeks, designators and callback protocols retain framed APPLY.
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.ne (call $native-function-header-code (local.get $name))
                         (i32.add (local.get $id) (i32.const 1))))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.shl (local.get $id) (i32.const 1))))))
    (if (local.tee $peek (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'peek-char))))
      (then (br_if $miss (i32.eqz (ref.is_null (local.get $a))))
        (local.set $a (local.get $b)))
      (else (if (i32.eqz (ref.is_null (local.get $b)))
        (then (br_if $miss (i32.eqz (call $lisp-value-p (local.get $b))))))))
    ,(flat-input-window-wat '(local.get $a))
    (local.set $code (call $packed-word32-get (call $packed-blocks (local.get $text)) (local.get $position)))
    (br_if $miss ,(wat-invalid-character-code '(local.get $code)))
    ;; A servicing observation must retry all checks through ordinary dispatch.
    ,(native-bounded-work-debit-wat '(local.get $units))
    (call $clear-values)
    (call $commit-input-position (local.get $stream)
      (i32.add (local.get $position) (i32.eqz (local.get $peek)))
      (select (i32.const -1) (local.get $position) (local.get $peek)))
    (return (call $node (i32.const 16) (local.get $code) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(ref.null eq))

;; Check the operation and arity before indexing the canonical function
;; table. All callers have already validated every supplied operand.
(defun fixed-character-call-wat (arity &optional (demand :external))
  (let* ((ids (mapcar #'runtime-symbol-id (fixed-character-functions arity)))
         (standard (eq demand :standard))
         (reversed (and (not standard) (= arity 3)))
         (name (case (and standard arity)
                 (1 '(local.get $function))
                 (2 '(call $standard-function-code (local.get $code)))
                 (t '(local.get $function-object))))
         (id (cond (standard '(i32.sub (local.get $code) (i32.const 1)))
                   (reversed '(i32.sub (i32.const -2) (local.get $id)))
                   (t '(local.get $id))))
         (args (loop for arg in '($a $b $c) for i from 1
                     collect (cond ((> i arity) '(ref.null eq))
                                   ((< arity 3) `(local.get ,arg))
                                   (t (native-object `(local.get ,arg))))))
         (hit `(br_on_null $skip-character
                (call $fixed-character ,name ,id ,@args (i32.const ,(if standard 2 1))))))
    (wat-integer-branch (if standard '(local.get $code) '(local.get $id))
      (cond (standard (mapcar #'1+ ids))
            ;; Held CALL3 reverses IDs, giving SETF operations positive IDs.
            (reversed (mapcar #'runtime-symbol-id '(char schar)))
            (t ids))
      (wat-fragment #@(block $skip-character
        (return ,(if (eq demand :full) hit `(extern.convert_any ,hit))))))))

(define-runtime-function $fixed-character
    (($name :nullable-object) ($id i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($units i32)) (:nullable-object)
  (:locals ($write i32) ($slot i32) ($text :nullable-object)
           ($position i32) ($size i32) ($code i32) ($numeric i32))
  ;; Only bounded callback-free successes can omit the APPLY frame. NIL
  ;; returns to ordinary dispatch with all operands and checkpoints intact.
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.ne (call $native-function-header-code (local.get $name))
                         (i32.add (local.get $id) (i32.const 1))))
    (local.set $write (i32.lt_s (local.get $id) (i32.const 0)))
    (local.set $slot (i32.add (local.get $write)
      (i32.shl (select (i32.sub (i32.const -2) (local.get $id)) (local.get $id)
                       (local.get $write)) (i32.const 1))))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions) (local.get $slot)))))
    (block $validate
      (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'code-char)))
        (then
          (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $a))))
          (local.set $code (i31.get_s (ref.cast (ref i31) (local.get $a))))
          (br $validate)))
      (block $character
        ,(wat-symbol-branch '(local.get $id) '(char-code char-int)
          (runtime-wat-sequence #@(local.set $numeric (i32.const 1)) #@(br $character)))
        (if (local.get $write)
          (then (local.set $text (local.get $b)) (local.set $b (local.get $c)))
          (else (local.set $text (local.get $a))))
        (local.set $size (call $array-numeric-capacity (i32.const 1) (local.get $text)))
        (br_if $miss (i32.lt_s (local.get $size) (i32.const 0)))
        (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $b))))
        (local.set $position (i31.get_s (ref.cast (ref i31) (local.get $b))))
        (br_if $miss (i32.ge_u (local.get $position) (local.get $size)))
        (br_if $character (local.get $write))
        (local.set $code (call $packed-word32-get (call $packed-blocks (local.get $text)) (local.get $position)))
        (br $validate))
      (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $a))))
      (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $a))) (i32.const 16)))
      (local.set $code (struct.get $obj $n (ref.cast (ref $obj) (local.get $a)))))
    (br_if $miss ,(wat-invalid-character-code '(local.get $code)))
    ;; Standard calls still owe CALL and APPLY. The held adapters have
    ;; already observed CALL. No poll can intervene before the commit.
    ,(native-bounded-work-debit-wat '(local.get $units))
    (call $clear-values)
    (if (local.get $numeric) (then (return (ref.i31 (local.get $code)))))
    (if (local.get $write)
      (then (call $array-slot-set (call $packed-blocks (local.get $text)) (local.get $position)
              (i32.const 5) (i64.extend_i32_u (local.get $code)))
        (return (local.get $a))))
    (return (call $node (i32.const 16) (local.get $code) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(ref.null eq))

(defun native-fixed-builtin-functions (arity)
  "Conservative checked builtin capabilities of NATIVE-CALL0..4.
This records implementations, not signatures or successful result counts."
  (append
   (fixed-input-character-functions arity)
   (fixed-character-functions arity)
   (case arity
     (0 '(vector))
     ;; The accessor decoder already provides checked fixed entries for this
     ;; shared implementation family; the contract join still proves arity
     ;; and exact value count independently for every member.
     (1 (append '(car cdr not null identity consp atom symbolp listp stringp class-of
                  integerp numberp rationalp realp complexp floatp 1+ 1- length list vector
                  string symbol-name char-upcase char-downcase alphanumericp oddp evenp abs signum)
                *list-accessors*))
     (2 '(eq eql cons + - * / = /= < > <= >= list vector string=
          vector-push vector-push-extend bit sbit aref svref))
     ((3 4) '(list vector)))))

(defun native-standard-fixed-functions (arity)
  "Join checked implementation capabilities with shared ANSI contracts.
Unknown identity, arity or result count leaves the ordinary evaluator path."
  (when (and (integerp arity) (<= 0 arity 4))
    (remove-if-not
      (lambda (name)
        (and (member name *runtime-functions* :test #'eq)
             (not (assoc name *native-public-functions* :test #'eq))
             (member (miricl-compiler::standard-function-property name :kind)
                     '(:function :accessor) :test #'eq)
             (let ((limits (miricl-compiler::standard-function-property name :arity)))
               (and limits (<= (car limits) arity)
                    (or (null (cdr limits)) (<= arity (cdr limits)))))
             (eql (miricl-compiler::standard-function-result-count name arity) 1)))
      (native-fixed-builtin-functions arity))))

(defun native-standard-fixed-dispatch-wat (value arity hit miss)
  ;; Resolve contracts during runtime generation. No guest table or query is
  ;; added; eligible entries keep the existing compact symbol-ID dispatcher.
  ;; These facts do not prove operand types or replace checked native entries.
  ;; The caller checked ARITY in 0..4. Group identical capability intersections
  ;; so constructor-only arities share their dispatcher, retaining the common
  ;; one/two-argument order without widening their symbol lookup trees.
  (let ((groups nil))
    (dolist (count '(1 2 0 3 4))
      (let* ((eligible (native-standard-fixed-functions count))
             (group (find eligible groups :key #'cdr :test #'equal)))
        (if group
            (setf (car group) (append (car group) (list count)))
            (setf groups (append groups (list (cons (list count) eligible)))))))
    (apply #'runtime-wat-sequence
      (loop for ((counts . eligible) . rest) on groups
            for dispatch = (if eligible
                (wat-symbol-dispatch (runtime-wat-sequence value)
                  (list (cons eligible (runtime-wat-sequence hit))))
                (runtime-wat-sequence))
            collect (if rest
                (wat-integer-branch (runtime-wat-sequence arity) counts
                  (runtime-wat-sequence dispatch miss))
                dispatch)))))

(defun native-fixed-primitive-entries ()
  ;; Only checked object-argument entries belong here. Their fixed ABI accepts
  ;; already evaluated Lisp values and never exposes the caller's argument
  ;; packet. These descriptors do not change private primitive ordinals.
  '((%%list-length 1 $public-list-length)
    (%%oddp 1 $oddp-native)
    (%%copy-list 1 $copy-list-native)
    (%%nthcdr 2 $nthcdr-native)
    (%%nth 2 $public-nth-cl)
    (%%slot-value 2 $slot-value-native)
    (%%list-copy 2 $list-copy-fixed)
    (%cell 2 $property-cell)
    (%list-eq 2 $list-eq)
    (%%package-present-entry 2 $present)
    (%%package-inherited-entry 2 $inherited)
    (%%package-node-ref 3 $package-node-ref-value)
    (%%array-type-metadata 3 $array-type-metadata-value)
    (%%stream-sequence-metadata 3 $stream-sequence-metadata-value)
    (%%clos-method-metadata 3 $clos-method-metadata-value)
    (%%real-type-metadata 3 $real-type-metadata-value)
    (%%array-upgrade-metadata 3 $array-upgrade-metadata-value)
    (%%clos-initarg-metadata 3 $clos-initarg-metadata-value)
    (%%complex-type-metadata 3 $complex-type-metadata-value)
    (%%generic-dispatch-metadata 3 $generic-dispatch-metadata-value)
    (%%compound-type-metadata 3 $compound-type-metadata-value)
    (%%array-adjust-metadata 3 $array-adjust-metadata-value)
    (%%slot-operation 4 $slot-operation-fixed)))

(defun native-fixed-vector-call-wat (arity)
  ;; VECTOR accepts arbitrary objects and returns a fresh simple general
  ;; vector. Recognize the saved builtin's immutable code, never its current
  ;; global binding. The fixed ABI already owns evaluated argument values;
  ;; allocating its backing array directly avoids an APPLY argument list.
  (let* ((arguments (ecase arity
                      (0 nil) (1 '($a)) (2 '($a $b))
                      (3 '($a $b $c)) (4 '($a $b $c $d))))
         (id (if (member arity '(1 2 3 4)) '(local.get $id)
                 `(call $native-builtin-id ,(native-object '(local.get $function)))))
         (expected (runtime-symbol-id 'vector)))
    (wat-fragment #@(if (i32.eq ,id (i32.const ,(if (= arity 3) (- -2 expected) expected)))
      (then
        ;; CALL1..4 checkpoint before their builtin cases. CALL0 normally
        ;; reaches APPLY's checkpoint, which this constructor now bypasses.
        ,@(when (zerop arity)
            '((if (global.get $thread-active) (then (call $thread-checkpoint)))))
        (local.set $direct-result
          (array.new_fixed $vector ,(1+ arity)
            ,@(mapcar (lambda (name)
                        (if (member arity '(1 2)) `(local.get ,name)
                            (native-object `(local.get ,name)))) arguments) (ref.null eq)))
        (call $clear-values)
        (return (extern.convert_any (local.get $direct-result))))))))

(defun numeric-packet-functions ()
  '(+ - * / = < > <= >= /= max min))

(defun native-numeric-packet-call-wat (arity)
  ;; The checked CALL entry owns the first observation. Pass its captured
  ;; values to the ordinary owned APPLY entry, which owns the second. Its
  ;; frame resolves the actual builtin again after any service.
  (let* ((names (subseq '($a $b $c $d) 0 arity))
         (functions (append (numeric-packet-functions)
                            (when (= arity 4) (mapcar #'first *variadic-integer-bit-operations*))))
         (id (if (= arity 3) '(i32.sub (i32.const -2) (local.get $id)) '(local.get $id))))
    (wat-symbol-branch id functions
      (wat-fragment #@(if (ref.eq (local.get $function-object)
          (array.get $objects (global.get $canonical-builtin-functions) (i32.shl ,id (i32.const 1))))
        (then (return_call $native-packet-value (local.get $function-object)
          (extern.convert_any (array.new_fixed $objects ,arity
            ,@(loop for name in names collect (native-object `(local.get ,name)))))
          (i32.const 0) (i32.const 1))))))))

(defun native-fixed-fallback-arguments-wat (arity
                                            &optional (function-object '(local.get $function-object)))
  ;; Checked native functions, HIR and generic functions accept owned packets.
  ;; This selects storage only; ordinary application owns frames and cleanup,
  ;; and native entry ingress still snapshots the packet before callbacks.
  (let* ((arguments (ecase arity
                      (1 '((local.get $a)))
                      (2 '((local.get $a) (local.get $b)))
                      (3 (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c)))
                      (4 (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c $d)))))
         (id '(local.get $id))
         (hir-id (if (= arity 3) (- -2 2147483640) 2147483640)))
    `(if (result (ref null eq))
         (block $packet (result i32)
           ,@(when (<= arity 2)
               (list (wat-symbol-branch id (numeric-packet-functions) (wat-fragment #@(br $packet (i32.const 1))))))
           (i32.or (ref.test (ref $native-function) ,function-object)
           (i32.or (i32.eq ,id (i32.const ,hir-id))
             (i32.eq ,id (i32.const ,(if (= arity 3) -2147483646 2147483644))))))
       (then (array.new_fixed $objects ,arity ,@arguments))
       (else ,(reduce (lambda (argument tail) `(call $cons ,argument ,tail))
                      arguments :from-end t :initial-value '(ref.null eq))))))

(defun native-bit-predicates-wat (id left right function &key ready)
  ;; A standard ID or a held canonical entry selects the predicate. Prepay
  ;; CALL2 and APPLY together only if neither can service work. The probe
  ;; and all misses leave the untouched operands for the ordinary call.
  ;; A ready fixed entry has already checked padding and handled its poll.
  (wat-symbol-branch id '(logbitp logtest)
    (wat-fragment #@(block $miss
      ,@(when ready (list '(br_if $miss (i32.ne (local.get $count) (i32.const 2)))))
      (br_if $miss (global.get $debug-evaluating))
      ,@(when function
          (list `(br_if $miss (i32.eqz (ref.eq ,function
                   (array.get $objects (global.get $canonical-builtin-functions)
                     (i32.shl ,id (i32.const 1))))))))
      (call $try-scalar-bit-predicate ,id ,left ,right)
      (br_if $miss)
      ,@(unless ready (list (native-bounded-work-debit-wat '(i32.const 2))))
      (call $clear-values)
      ,(if ready '(return_call $bool) '(return (extern.convert_any (call $bool))))))))

;; Checked callers own the operation-entry checkpoint and fixed operands.
;; Selection and protected invocation share this nonpolling ready interval.
(define-runtime-function $native-fixed-apply-ready
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($count i32) ($probed i32)) (:nullable-object)
  (:locals ($body (ref $native-function)) ($args :nullable-object)
           ($result :nullable-object) ($id i32) ($hit i32) ($mapping i32))
  #@(block (result (ref null eq))
    (block $direct-miss
      (br_if $direct-miss (global.get $debug-evaluating))
      (local.set $body (if (result (ref $native-function))
        (ref.test (ref $native-function) (local.get $name))
        (then (ref.cast (ref $native-function) (local.get $name)))
        (else (ref.cast (ref $native-function)
          (br_on_null $direct-miss (call $native-symbol-fixed-function
            (local.get $name) (local.get $count)))))))
      (if (ref.test (ref $native-scalar-function) (local.get $body))
        (then
          (if (i32.and (ref.is_null (struct.get $native-function $direct (local.get $body)))
                (call $native-scalar-owner-p (ref.cast (ref $native-scalar-function) (local.get $body))))
            (then (return_call $native-scalar-full (ref.cast (ref $native-scalar-function) (local.get $body))
                (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)
                (ref.null eq))))))
      (br_if $direct-miss (f64.ne (struct.get $obj $f (local.get $body))
        (f64.convert_i32_u (i32.add (local.get $count) (i32.const 2)))))
      (br_if $direct-miss (ref.is_null (struct.get $native-function $direct (local.get $body))))
      (return_call $native-direct-full (local.get $body)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
    (local.set $id (call $native-builtin-id (local.get $name)))
    (block $generic-miss
      ;; Do not repeat a failed probe on the same boxed arguments.
      (br_if $generic-miss (local.get $probed))
      (br_if $generic-miss (global.get $debug-evaluating))
      (br_if $generic-miss (i32.ne (local.get $id) (i32.const 2147483644)))
      ,(generic-recent-transfer-wat '$name :validate '(i32.const 1)))
    ,(short-primitive-call-wat '(local.get $name) '(local.get $count)
       '((local.get $a) (local.get $b) (local.get $c) (local.get $d)) :full :ready t)
    ,(native-bit-predicates-wat '(local.get $id) '(local.get $a) '(local.get $b)
                               '(local.get $name) :ready t)
    ,(fixed-structure-call-wat '(local.get $name) '(local.get $count) 0)
    ,(fixed-object-query-wat '$name 0 :full t)
    ,(bounded-item-call-wat :full)
    ,(native-fixed-list-map-wat :full)
    ;; Binary misses use the same storage selection as ordinary CALL2.
    ;; List consumers can use their fresh spine without converting a packet.
    (local.set $args
      (if (result (ref null eq)) (i32.eq (local.get $count) (i32.const 2))
        (then ,(native-fixed-fallback-arguments-wat 2 '(local.get $name)))
        (else (call $generic-recent-small-packet (local.get $count)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
    ;; Debugger calls keep ordinary entry handling. Other callers already
    ;; own the checkpoint.
    (if (global.get $debug-evaluating)
      (then (return_call $apply (local.get $name) (local.get $args))))
    (return_call $apply0-ready (local.get $name) (local.get $args))))

(defun native-fixed-call-wat (captured)
  ;; Validate every raw operand, including padding, independently of proofs.
  (runtime-wat-sequence
    (wat-fail-when
      (if captured
          #@(i32.gt_u (local.get $flags) (i32.const 4))
          #@(i32.and (i32.ne (i32.and (local.get $flags) (i32.const -3)) (i32.const 137))
            (i32.or (i32.gt_u (local.get $flags) (i32.const 12))
              (i32.gt_u (i32.and (local.get $flags) (i32.const 7)) (i32.const 4)))))
      :malformed-form)
    #@(local.set $name (call $native-checked-designator (local.get $function)))
    #@(local.set $left (call $native-checked-value (local.get $a)))
    #@(local.set $right (call $native-checked-value (local.get $arg-b)))
    #@(local.set $third (call $native-checked-value (local.get $arg-c)))
    #@(local.set $fourth (call $native-checked-value (local.get $d)))
    #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
    (if captured ""
        #@(if (i32.and (local.get $flags) (i32.const 128)) (then
          (local.set $result (call $constructor-site-call (local.get $name)
            (local.get $left) (local.get $right) (local.get $third)
            (i32.and (local.get $flags) (i32.const 7)) (ref.null $objects)))
          (if (i32.eqz (ref.is_null (local.get $result))) (then
            (call $clear-values) (return (extern.convert_any (local.get $result))))))))
    ;; Resolve held fixed workers after the checkpoint. Leave certificates
    ;; to their authenticated leaf path. These operands are already checked,
    ;; including padding. Pass every slot, independent of packet usage hints.
    #@(block $ordinary
      (local.set $body (br_on_null $ordinary (call $callback-entry (local.get $name)
        ,(if captured '(local.get $flags) '(i32.and (local.get $flags) (i32.const 7))))))
      (br_if $ordinary (struct.get $native-direct-code $call-proof
        (ref.as_non_null (struct.get $native-function $direct (local.get $body)))))
      ,@(unless captured
          '((if (i32.and (local.get $flags) (i32.const 8))
              (then (return_call $native-ordinary-primary (local.get $body)
                      (local.get $left) (local.get $right) (local.get $third) (local.get $fourth))))))
      (return_call ,(if captured '$native-ordinary-captured '$native-ordinary-list)
        (local.get $body) (local.get $left) (local.get $right) (local.get $third) (local.get $fourth)))
    #@(return_call ,(if captured '$native-fixed-capture-ready '$native-fixed-value-ready)
      (local.get $name) (local.get $left) (local.get $right) (local.get $third) (local.get $fourth)
      (local.get $flags))))

;; Only the checked inputs survive direct selection. Use the live operation
;; after service and preserve the precedence of physical native functions.
(defun native-fixed-dispatch-wat (captured)
  #@(local.set $result (block $completed (result (ref null eq))
    (block $ordinary
      (br_if $ordinary (global.get $debug-evaluating))
      (br_if $ordinary (ref.test (ref $native-function) (local.get $name)))
      (local.set $code (call $native-function-header-code (local.get $name)))
      (if (i32.and (i32.eq (local.get $count) (i32.const 2))
                   (i32.eq (local.get $code) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op '%call-next)))))
        (then
          ,(method-next-transfer-wat (if captured :capture :external))
          (br $completed (call $short-primitive-apply (local.get $name) (local.get $count)
            (local.get $a) (local.get $b) (local.get $c) (local.get $d) (i32.const 2)))))
      (br_if $ordinary (i32.ne (local.get $code) (i32.const 2147483645)))
      (local.set $probe (i32.const 1))
      ,(generic-fixed-transfer-wat captured))
    (call $native-fixed-apply-ready (local.get $name) (local.get $a) (local.get $b)
      (local.get $c) (local.get $d) (local.get $count) (local.get $probe)))))

;; Keep count and demand in the checked fixed-call format until dispatch.
;; Bit 3 becomes bit 0 for the shared primary/list result handler.
(define-runtime-function $native-fixed-value-ready
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($flags i32)) (externref)
  (:locals ($result :nullable-object) ($code i32) ($probe i32) ($count i32))
  #@(local.set $count (i32.and (local.get $flags) (i32.const 7)))
  #@(local.set $flags (i32.shr_u (local.get $flags) (i32.const 3)))
  (native-fixed-dispatch-wat nil)
  (native-ieee-result-wat))

(define-runtime-function $native-fixed-capture-ready
    (($name :nullable-object) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($count i32))
    (externref externref externref externref i32)
  (:locals ($result :nullable-object) ($code i32) ($probe i32))
  (native-fixed-dispatch-wat t)
  #@(return_call $native-fixed-captured-result (local.get $result)))

(define-runtime-function $native-fixed-call
    (($function externref) ($a externref) ($arg-b externref) ($arg-c externref) ($d externref) ($flags i32)) (externref)
  (:export-raw "native-fixed-call")
  (:locals ($integer-result :nullable-object) ($name :nullable-object) ($left :nullable-object) ($right :nullable-object)
           ($body (ref $native-function))
           ($third :nullable-object) ($fourth :nullable-object) ($result :nullable-object))
  (native-short-integer-call-wat '($a $arg-b $arg-c $d) :fixed :value 1)
  (native-fixed-call-wat nil))

(define-runtime-function $native-scalar-box
    (($bits i64) ($kind i32) ($boxed externref) ($expected i32)) (externref)
  (:export-raw "native-scalar-box")
  (wat-fail-when #@(i32.and (i32.ne (local.get $kind) (i32.const 0))
    (i32.ne (local.get $kind) (local.get $expected))) :malformed-form)
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (return (extern.convert_any (call $int64 (local.get $bits))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then
      ,(wat-fail-when #@(i64.gt_u (local.get $bits) (i64.const 1114111)) :malformed-form)
      (return (extern.convert_any (call $node (i32.const 16)
        (call $array-checked-character-code (i32.wrap_i64 (local.get $bits)))
        (ref.null eq) (ref.null eq) (ref.null eq))))))
  #@(if (i32.le_u (i32.sub (local.get $kind) (i32.const 3)) (i32.const 1))
    (then (return (extern.convert_any (call $float (local.get $kind)
      (f64.reinterpret_i64 (local.get $bits)))))))
  (wat-fail-when #@(local.get $kind) :malformed-form)
  #@(extern.convert_any (call $native-checked-value (local.get $boxed))))

(define-runtime-function $native-call0-dispatch (($function externref)) (externref)
  (:locals ($direct-result :nullable-object) ($hit i32))
  #@(drop (call $native-checked-designator (local.get $function)))
  ;; A held hit already owns the checkpoint. A miss can service work,
  ;; so leave selection of the live attachment to ordinary APPLY.
  (fixed-structure-call-wat (native-object '(local.get $function)) '(i32.const 0) 1 :primary)
  (native-generic-fast-call-wat 0)
  (native-fixed-vector-call-wat 0)
  #@(return_call $native-primary-apply-external
    ,(native-object '(local.get $function)) (ref.null eq)))

(defun captured-iterator-op (name target)
  ;; A new arity or checked conversion must update this preflight too.
  (assert (equal (assoc name (short-primitive-entries)) (list name 1 target '(0))))
  (clos-primitive-op name))

(define-runtime-function $native-call-values1-ready
    (($function externref) ($value externref) ($compact i32)) (externref externref externref externref i32)
  (:locals ($held (ref $native-function)) ($direct (ref $native-direct-code))
           ($arg0 :nullable-object) ($op i32) ($scan :nullable-object)
           ($key :nullable-object) ($item :nullable-object) ($hit i32))
  (native-held-call-wat '($value) :capture t)
  ;; A held primitive can use its checked entry while both CALL and APPLY
  ;; are nonservicing. Resolve the actual function header, including the
  ;; precedence of native attachments, before committing either observation.
  #@(block $miss
    (local.set $op (i32.sub (call $native-function-header-code (any.convert_extern (local.get $function)))
      (i32.const ,+clos-primitive-base+)))
    (br_if $miss (i32.ge_u (local.get $op) (i32.const ,(length *clos-primitives*))))
    (br_if $miss (i32.or (global.get $debug-evaluating)
      (ref.test (ref $native-function) (any.convert_extern (local.get $function)))))
    ;; A package hit publishes all four values. Preserve each caller's
    ;; representation of the extra payload, including the receiver.
    (if (i32.eq (local.get $op)
      (i32.const ,(captured-iterator-op '%%package-iterator-next '$package-iterator-next)))
      (then (block $framed
        (return_call $native-capture-result
          (br_on_null $framed (call $package-iterator-step
            (call $native-checked-value (local.get $value)) (i32.const 3)))
          (local.get $compact)))))
    ;; A nonempty strong cursor is a cons whose CAR is the scan itself.
    ;; Its in-block hit advances the scan in place without calling Lisp,
    ;; servicing a checkpoint or publishing an intermediate result group.
    (block $ordinary
      (br_if $ordinary (i32.ne (local.get $op)
        (i32.const ,(captured-iterator-op '%%hash-iterator-next '$hash-iterator-next))))
      (br_if $ordinary (i32.eqz (ref.test (ref $cons) (any.convert_extern (local.get $value)))))
      (local.set $scan (struct.get $cons $car (ref.cast (ref $cons) (any.convert_extern (local.get $value)))))
      (br_if $ordinary (i32.eqz (ref.test (ref $strong-hash-scan) (local.get $scan))))
      (call $strong-hash-snapshot-step (ref.cast (ref $strong-hash-scan) (local.get $scan)) (i32.const 2))
      (local.set $hit) (local.set $item) (local.set $key) (drop)
      (br_if $ordinary (i32.eqz (local.get $hit)))
      (call $clear-values)
      (return (extern.convert_any (call $symbol (i32.const 1)))
        (extern.convert_any (local.get $key)) (extern.convert_any (local.get $item))
        (ref.null extern) (i32.const 3)))
    (br_if $miss (i32.ne (i32.and (call $short-primitive-layout (local.get $op)) (i32.const 7))
                         (i32.const 1)))
    (local.set $arg0 (call $native-checked-value (local.get $value)))
    ,(native-bounded-work-debit-wat '(i32.const 2))
    (return_call $native-capture-result
      (call $native-unary-primitive ,(native-object '(local.get $function)) (local.get $op) (local.get $arg0))
      (local.get $compact)))
  #@(return_call $native-capture-result
    (call $native-call-values1-miss (local.get $function) (local.get $value)) (local.get $compact)))

(define-runtime-function $native-unary-primitive
    (($name :nullable-object) ($op i32) ($arg :nullable-object)) (:nullable-object)
  (:locals ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  (short-structure-copy-wat '$arg)
  ;; Reuse the complete checked conversion recipes, frame and transfer cleanup.
  (wat-apply-frame #@(call $short-primitive-invoke (local.get $op) (local.get $arg)
    (ref.null eq) (ref.null eq) (ref.null eq))))

;; Selection cannot service work before this read. A null descriptor
;; denotes the already authenticated scalar worker.
;; Keep unary callers' list and counted-array conventions distinct.
(define-runtime-function $native-unary-captured
    (($name (ref $native-function)) ($value :nullable-object) ($compact i32))
    (externref externref externref externref i32)
  (:locals ($direct (ref null $native-direct-code))
           ($scope-snapshot (ref $objects)) ($thrown i32) ($backtrace-depth i32)
           ($backtrace-slot i32) ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(local.set $direct (struct.get $native-function $direct (local.get $name)))
  (native-framed-worker-wat
    #@(if (result externref) (ref.is_null (local.get $direct))
      (then (call_ref $native-scalar-entry (extern.convert_any (local.get $name)) (i32.const 1)
        (extern.convert_any (local.get $value)) (ref.null extern) (ref.null extern)
        (ref.null extern) (ref.null extern)
        (struct.get $native-scalar-function $worker (ref.cast (ref $native-scalar-function) (local.get $name)))))
      (else (call_ref $native-direct-entry (extern.convert_any (local.get $name))
        (extern.convert_any (local.get $value)) (ref.null extern) (ref.null extern) (ref.null extern)
        (call $native-narrow-entry (local.get $name) (ref.as_non_null (local.get $direct)))))) t nil
    #@(block (result externref)
      (br_if $framed (i32.eqz (call $native-leaf-p (local.get $name) (i32.const 0))))
      (call_ref $native-direct-entry (ref.null extern) (extern.convert_any (local.get $value))
        (ref.null extern) (ref.null extern) (ref.null extern)
        (ref.cast (ref $native-direct-entry) (struct.get $native-direct-code $entry (ref.as_non_null (local.get $direct)))))))
  #@(return_call $native-capture-result (local.get $compact)))

(define-runtime-function $native-call-values1-miss
    (($function externref) ($value externref)) (:nullable-object)
  (:locals ($function-object :nullable-object) ($a :nullable-object) ($result :nullable-object)
           ($id i32) ($hit i32) ($native-function (ref $native-function)) ($reader (ref $direct-function)))
  ;; A live structure function can validate both operands and acquire both
  ;; observations together. A miss leaves all checks to ordinary dispatch.
  #@(drop (block $other (result (ref null any))
    (local.set $reader (br_on_cast_fail $other (ref null any) (ref $direct-function)
      (any.convert_extern (local.get $function))))
    (call $fixed-structure-values (local.get $reader) (i32.const 1)
      (br_on_cast_fail $other (ref null any) (ref null eq) (any.convert_extern (local.get $value)))
      (ref.null eq) (ref.null eq) (ref.null eq) (i32.const 2))
    (local.set $hit) (local.set $result)
    (if (local.get $hit) (then (return (local.get $result))))
    (ref.null any)))
  ;; This raw export has the same checked Lisp-value boundary as NATIVE-CALL.
  ;; Preserve the public scalar worker ABI and its ordinary frame/cleanup owner.
  #@(local.set $function-object (call $native-checked-designator (local.get $function)))
  #@(local.set $a (call $native-checked-value (local.get $value)))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(block (result (ref null eq))
    (if (ref.test (ref $native-function) (local.get $function-object))
      (then
        (local.set $native-function (ref.cast (ref $native-function) (local.get $function-object)))
        (if (f64.eq (struct.get $obj $f (local.get $native-function)) (f64.const 3))
          (then
            (if (i32.or (global.get $debug-evaluating)
                  (ref.is_null (struct.get $native-function $direct (local.get $native-function))))
              (then (return_call $apply (local.get $function-object)
                (array.new_fixed $objects 1 (local.get $a)))))
            (return_call $native-direct-full (local.get $native-function)
              (local.get $a) (ref.null eq) (ref.null eq) (ref.null eq))))))
    (local.set $id (call $native-builtin-id (local.get $function-object)))
    (if (i32.eq (local.get $id) (i32.const 2147483644))
      (then
        ;; The checked selector owns the live generic metadata and can
        ;; admit positive EQL hits on this full-value path.
        ,(generic-recent-transfer-wat '$function-object :unary t)))
    ,(fixed-input-character-call-wat 1 :full)
    ,(fixed-character-call-wat 1 :full)
    ,(short-primitive-call-wat '(local.get $function-object) '(i32.const 1) '((local.get $a)) :full)

    ,(fixed-structure-call-wat '(local.get $function-object) '(i32.const 1) 1)
    ,(fixed-object-query-wat '$function-object 1 :full)
    (return_call $apply (local.get $function-object) ,(native-fixed-fallback-arguments-wat 1))))

(defun native-capture-result-wat (capture &optional check-primary-and-count)
  (runtime-wat-sequence
    capture
    #@(local.set $count) #@(local.set $extra) #@(local.set $c) #@(local.set $b)
    #@(call $clear-values)
    (if check-primary-and-count
        (wat-fail-when #@(i32.or (i32.lt_s (local.get $count) (i32.const 0))
          (i32.eqz (call $lisp-value-p (local.get $result)))) :malformed-form)
        "")
    ;; Even workers with a checked primary can publish private references.
    ;; Projections consume these slots without another checked read.
    (wat-fail-when #@(i32.eqz (i32.and
      (call $lisp-value-p (local.get $b)) (call $lisp-value-p (local.get $c))))
      :malformed-form)
    #@(extern.convert_any (local.get $result))
    #@(extern.convert_any (local.get $b)) #@(extern.convert_any (local.get $c))
    #@(extern.convert_any (local.get $extra)) #@(local.get $count)))

(define-runtime-function $native-fixed-call-captured
    (($function externref) ($a externref) ($arg-b externref) ($arg-c externref) ($d externref) ($flags i32))
    (externref externref externref externref i32)
  (:export-raw "native-fixed-call-captured")
  (:locals ($integer-result :nullable-object) ($name :nullable-object) ($left :nullable-object) ($right :nullable-object)
           ($body (ref $native-function))
           ($third :nullable-object) ($fourth :nullable-object))
  (native-short-integer-call-wat '($a $arg-b $arg-c $d) :fixed :capture 1)
  (native-fixed-call-wat t))

(define-runtime-function $native-fixed-captured-result
    (($result :nullable-object)) (externref externref externref externref i32)
  (:locals ($b :nullable-object) ($c :nullable-object) ($extra :nullable-object) ($count i32))
  (native-capture-result-wat #@(call $capture-values) t))

(define-runtime-function $native-capture-result
    (($result :nullable-object) ($compact i32)) (externref externref externref externref i32)
  (:locals ($b :nullable-object) ($c :nullable-object) ($extra :nullable-object) ($count i32))
  (native-capture-result-wat
    #@(if (result (ref null eq) (ref null eq) (ref null eq) i32) (local.get $compact)
      (then (call $capture-values))
      (else (call $capture-values-list))) t))

(define-runtime-function $native-call-captured
    (($environment externref) ($function externref) ($args externref)) (externref externref externref externref i32)
  (:export-raw "native-call-captured")
  #@(return_call $native-packet-capture (call $native-checked-designator (local.get $function))
    (local.get $args) (i32.const 1)))


(define-runtime-function $native-compact-captured-result
    (($result :nullable-object)) (externref externref externref externref i32)
  (:locals ($b :nullable-object) ($c :nullable-object)
           ($extra :nullable-object) ($count i32))
  (native-capture-result-wat #@(call $capture-values)))

(define-runtime-function $native-compact-call-captured
    (($function externref) ($a externref) ($b externref) ($c externref) ($d externref)
     ($e externref) ($f externref) ($g externref) ($h externref) ($flags i32))
    (externref externref externref externref i32)
  (:export-raw "native-compact-call-captured")
  (:locals ($integer-result :nullable-object) ($name :nullable-object)
           ($entry (ref null $native-wide-entry)) ($usage i32) ($packet externref))
  (native-short-integer-call-wat '($a $b $c $d $e $f $g $h) :compact :capture 1)
  (wat-fail-when #@(i32.gt_u (local.get $flags) (i32.const 8)) :malformed-form)
  (native-compact-call-wat t))

(define-runtime-function $native-call-values1
    (($function externref) ($value externref)) (externref externref externref externref i32)
  (:export-raw "native-call-values1")
  #@(return_call $native-call-values1-ready (local.get $function) (local.get $value) (i32.const 0)))

(define-runtime-function $native-call-captured1
    (($function externref) ($value externref)) (externref externref externref externref i32)
  (:export-raw "native-call-captured1")
  #@(return_call $native-call-values1-ready (local.get $function) (local.get $value) (i32.const 1)))

(defun native-unary-apply-ready-wat ()
  (runtime-wat-sequence
    (native-direct-call-wat 1 '(local.get $native-function) '((local.get $a)))
    #@(return_call $native-primary-apply-external
      (local.get $function-object) (array.new_fixed $objects 1 (local.get $a)))))

(define-runtime-function $native-literal-call1-int64
    (($owner externref) ($index i32) ($bits i64)) (externref)
  (:export-raw "native-literal-call1-int64")
  (:locals ($literal :nullable-object) ($symbol (ref $obj))
           ($a :nullable-object) ($function-object :nullable-object)
           ($native-function (ref $native-function)) ($direct (ref $native-direct-code)) ($proof i32))
  #@(local.set $function-object ,(wat-fragment (native-literal-function-wat)))
  ;; Match INTEGER-FLOW-BOX status 1, including signed i64 values outside
  ;; the immediate tier. Only materialization follows the literal lookup.
  #@(local.set $a ,(wat-materialize-int64 '$bits))
  #@(drop
    (block $ordinary (result (ref null eq))
      (local.set $native-function
        (br_on_cast_fail $ordinary (ref null eq) (ref $native-function) (local.get $function-object)))
      (drop (br_if $ordinary (ref.null eq)
        (i32.or (i32.ne (i32.and (struct.get $obj $tag (local.get $native-function)) (i32.const 63))
                        (i32.const 8))
                (f64.ne (struct.get $obj $f (local.get $native-function)) (f64.const 3)))))
      ;; Hold the selected function over the ordinary application poll. A
      ;; callback may rebind the name or change the held function's attachment.
      ,(wat-fragment (miricl-cross::thread-checkpoint-wat))
      (block $fallback
        (br_if $fallback (i32.or (global.get $debug-evaluating)
          (ref.test (ref $native-debug-function) (local.get $native-function))))
        (local.set $direct
          (br_on_null $fallback (struct.get $native-function $direct (local.get $native-function))))
        (local.set $proof (struct.get $native-direct-code $call-proof (local.get $direct)))
        (br_if $fallback (i32.eqz ,(wat-fragment (native-call-proof-wat 1))))
        (drop
          (block $wrong-entry (result (ref func))
            (return_call_ref $native-direct-entry
              (extern.convert_any (local.get $native-function)) (extern.convert_any (local.get $a))
              (ref.null extern) (ref.null extern) (ref.null extern)
              (br_on_cast_fail $wrong-entry (ref func) (ref $native-direct-entry)
                (struct.get $native-direct-code $entry (local.get $direct)))))))
      ,(native-unary-apply-ready-wat)
      unreachable))
  #@(return_call $native-call1
    (extern.convert_any (local.get $function-object)) (extern.convert_any (local.get $a))))

(defparameter *native-small-binary-operations*
  '((+ i32.add $int) (- i32.sub $int) (* i64.mul $int64)
    (= i32.eq $bool) (/= i32.ne $bool) (< i32.lt_s $bool) (> i32.gt_s $bool)
    (<= i32.le_s $bool) (>= i32.ge_s $bool)))

(define-runtime-function $native-small-binary
    (($id i32) ($left i32) ($right i32)) (:nullable-object)
  (:locals ($bits i64))
  ;; Actual signed i31 sums and differences fit i32 and products fit i64.
  ;; Share one immediate result and promotion check across the three operations.
  #@(local.set $bits (block $number (result i64)
    ,(wat-symbol-dispatch '(local.get $id)
       (loop for (name op result) in *native-small-binary-operations*
             for a = '(local.get $left) for b = '(local.get $right)
             collect (cons (list name)
               (wat-fragment (wat-string
                 (ecase result
                   ($bool `(return (call $bool (,op ,a ,b))))
                   ($int `(br $number (i64.extend_i32_s (,op ,a ,b))))
                   ($int64 `(br $number (,op (i64.extend_i32_s ,a) (i64.extend_i32_s ,b))))))))))
    unreachable))
  (wat-materialize-int64 '$bits))

(defun native-small-callback-wat ()
  ;; Select the callable before checking arithmetic arguments or policy.
  ;; The bounded ID permits the canonical table lookup. Its identity and
  ;; tag authenticate the callable for the duration of this nonreentrant path.
  #@(drop (block $ordinary (result (ref null any))
    (local.set $header (br_on_cast_fail $ordinary (ref null any) (ref $obj)
      (any.convert_extern (local.get $function))))
    (local.set $id (i32.sub (struct.get $obj $n (local.get $header)) (i32.const 1)))
    ,(wat-symbol-branch '(local.get $id) (mapcar #'car *native-small-binary-operations*)
      (wat-fragment #@(block $miss
        (br_if $miss (global.get $debug-evaluating))
        (br_if $miss (ref.test (ref $native-function) (local.get $header)))
        (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63))
                              (i32.const 8)))
        (br_if $miss (i32.eqz (ref.eq (local.get $header)
          (array.get $objects (global.get $canonical-builtin-functions)
            (i32.shl (local.get $id) (i32.const 1))))))
        (local.set $small-left (br_on_cast_fail $ordinary (ref null any) (ref i31)
          (any.convert_extern (local.get $left))))
        (local.set $small-right (br_on_cast_fail $ordinary (ref null any) (ref i31)
          (any.convert_extern (local.get $right))))
        ;; These arithmetic and comparison leaves finish after CALL2's
        ;; entry checkpoint. If it can service, let ordinary dispatch own it.
        ,(native-bounded-work-debit-wat '(i32.const 1))
        (return (extern.convert_any (call $native-small-binary (local.get $id)
          (i31.get_s (local.get $small-left)) (i31.get_s (local.get $small-right))))))))
    (ref.null any))))

;; A serial collision can only lose an answer. Each cache must still
;; compare the descriptor itself before consulting any cached fields.
(define-runtime-section native-permission-index-wat ()
  #@(i32.and (i32.shr_u (struct.get $obj $tag (local.get $code)) (i32.const 6)) (i32.const 255)))

;; The private loader service recognizes final bodies, keyed by their
;; instantiated worker. Cache positive and negative answers against the
;; immutable descriptor of that entry. A serial collision only costs a
;; new query. No hint on a closure, packet or arity copy grants a proof.
(define-runtime-function $native-direct-permissions (($code (ref $native-direct-code))) (i32)
  (:locals ($slot i32) ($bits i32))
  #@(local.set $slot ,(native-permission-index-wat))
  #@(if (ref.eq (local.get $code) (array.get $objects (global.get $native-permission-owners) (local.get $slot)))
    (then (return (array.get $digits (global.get $native-permissions) (local.get $slot)))))
  #@(if (ref.is_null (table.get $projection-services (i32.const 0))) (then (return (i32.const 0))))
  #@(local.set $bits (call_indirect $projection-services (type $projection-service)
    (struct.get $native-direct-code $entry (local.get $code)) (i32.const -1) (i32.const 0)))
  #@(array.set $digits (global.get $native-permissions) (local.get $slot) (local.get $bits))
  #@(array.set $objects (global.get $native-permission-owners) (local.get $slot) (local.get $code))
  #@(local.get $bits))

;; The private adapter audited the final path and its instantiated imports.
;; It supplies the arity descriptor just interned for that worker, or the
;; fresh certified root immediately after its direct attachment. Keep this
;; authority outside the image graph, independent of leaf and call proofs.
(define-runtime-function $core-install-loop-worker
    (($owner externref) ($n i32) ($operation i32) ($left i32) ($right i32) ($immediate i32)
     ($reads i32) ($poll i32) ($highest i32) ($literal i32)) ()
  (:export-raw "core-install-loop-worker")
  (:locals ($name (ref $native-function)) ($code (ref null $native-direct-code)) ($proof i32)
           ($arity i32) ($op i32) ($debit i32) ($slot i32))
  #@(block $miss
    (if (ref.test (ref $native-arity-code) (any.convert_extern (local.get $owner)))
      (then
        (local.set $code (ref.cast (ref $native-arity-code) (any.convert_extern (local.get $owner))))
        (local.set $arity (call $native-required-arity (struct.get $obj $f (local.get $code)))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $owner)))))
        (local.set $name (ref.cast (ref $native-function) (any.convert_extern (local.get $owner))))
        (local.set $code (br_on_null $miss (struct.get $native-function $direct (local.get $name))))
        (local.set $proof (struct.get $native-direct-code $call-proof (local.get $code)))
        (br_if $miss (i32.eqz ,(wat-fragment (native-call-proof-wat nil '(local.get $code)))))
        (local.set $arity (i32.sub (i32.and (local.get $proof) (i32.const 31)) (i32.const 1)))))
    (br_if $miss (i32.gt_u (i32.sub (local.get $arity) (i32.const 1)) (i32.const 3)))
    (br_if $miss (i32.ge_u (local.get $reads) (i32.shl (i32.const 1) (local.get $arity))))
    (br_if $miss (i32.gt_u (local.get $poll) (i32.const 1)))
    (br_if $miss (i32.gt_u (local.get $highest) (i32.const 4096)))
    (br_if $miss (i32.gt_u (local.get $literal) (i32.const 255)))
    ;; IEEE primary entry owes two observations. Each admitted arithmetic
    ;; import on i31s owes one, and the checked scalar range owes two.
    (local.set $debit (i32.add (i32.add (i32.const 2) (local.get $poll))
      (i32.add (i32.ne (local.get $n) (i32.const 0))
               (select (i32.const 2) (i32.const 0) (local.get $literal)))))
    (if (i32.eq (local.get $n) (i32.const 2))
      (then
        ;; STANDARD-CALL2 and IEEE-BINARY both select the same contiguous
        ;; +, -, * entries in NATIVE-STANDARD-SMALL-BINARY-WAT.
        (local.set $op (i32.sub (local.get $operation) (i32.const ,(1+ (runtime-symbol-id '+)))))
        (br_if $miss (i32.gt_u (local.get $op) (i32.const 2)))
        (br_if $miss (i32.gt_u (local.get $left) (i32.const 4)))
        (br_if $miss (i32.gt_u (local.get $right) (i32.const 4)))
        (br_if $miss (i32.lt_s (i32.add (local.get $immediate) (i32.const 1073741824)) (i32.const 0))))
      (else
        ;; A projection adds zero. Normalize a checked successor or
        ;; predecessor to the same addition with a signed immediate.
        (br_if $miss (i32.ge_u (local.get $left) (i32.const 4)))
        (local.set $right (i32.const 4))
        (local.set $immediate (i32.const 0))
        (if (local.get $n)
          (then
            (br_if $miss (i32.ne (local.get $n) (i32.const 1)))
            (local.set $op (i32.sub (local.get $operation) (i32.const ,(1+ (runtime-symbol-id '1+)))))
            (br_if $miss (i32.gt_u (local.get $op) (i32.const 1)))
            (local.set $immediate (select (i32.const -1) (i32.const 1) (local.get $op)))
            (local.set $op (i32.const 0))))))
    ;; The two three-bit selectors denote positions 0..3 or immediate 4.
    ;; Every selected actual must be a read, including a repeated operand.
    ,@(loop for selector in '($left $right) collect
        `(br_if $miss (i32.eqz (i32.and (i32.or (local.get $reads) (i32.const 16))
          (i32.shl (i32.const 1) (local.get ,selector))))))
    (local.set $slot ,(native-permission-index-wat))
    (array.set $objects (global.get $native-loop-proofs) (local.get $slot)
      (array.new_fixed $digits 7
        (i32.add (i32.add (local.get $left) (i32.shl (local.get $right) (i32.const 3)))
          (i32.shl (local.get $op) (i32.const 6)))
        (local.get $immediate) (local.get $debit) (local.get $arity) (local.get $reads)
        (local.get $highest) (local.get $literal)))
    (array.set $objects (global.get $native-loop-owners) (local.get $slot) (local.get $code))))

;; Silent and nonservicing. The caller has a grant, checks all actuals
;; (including unused arguments) as physical i31s, and checks each result
;; before committing the turn. No answer survives the current grant.
(define-runtime-function $native-loop-worker (($owner externref) ($arity i32)) (i32 i32 i32)
  (:export-raw "native-loop-worker")
  (:locals ($fn (ref $native-function)) ($code (ref $native-direct-code)) ($slot i32)
           ($data (ref $digits)) ($reads i32) ($usage i32) ($highest i32) ($literal i32))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get $owner)))))
    (local.set $fn (br_on_null $miss (call $callback-entry ,(native-object '(local.get $owner)) (local.get $arity))))
    (br_if $miss (ref.test (ref $native-debug-function) (local.get $fn)))
    (br_if $miss (i32.ne ,(wat-header-kind '(local.get $fn)) (i32.const 8)))
    (local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $fn))))
    (local.set $slot ,(native-permission-index-wat))
    (br_if $miss (i32.eqz (ref.eq (local.get $code)
      (array.get $objects (global.get $native-loop-owners) (local.get $slot)))))
    (local.set $data (ref.cast (ref $digits)
      (array.get $objects (global.get $native-loop-proofs) (local.get $slot))))
    (br_if $miss (i32.ne (local.get $arity) (array.get $digits (local.get $data) (i32.const 3))))
    ;; Usage zero passes every argument. A certified root's mask is
    ;; mutable. A narrow arity copy instead replaces the descriptor.
    (local.set $reads (array.get $digits (local.get $data) (i32.const 4)))
    (local.set $usage (call $native-code-usage (local.get $code)))
    (br_if $miss (i32.gt_u (local.get $usage) (i32.shl (i32.const 1) (local.get $arity))))
    (br_if $miss (i32.ne (local.get $reads)
      (i32.and (local.get $reads) (i32.sub (local.get $usage) (i32.const 1)))))
    (if (global.get $backtrace-depth)
      (then (br_if $miss (call $located-frame-p
        (array.get $objects (global.get $backtrace-frames) ,(backtrace-slot-wat))))))
    (if (local.tee $highest (array.get $digits (local.get $data) (i32.const 5)))
      (then (br_if $miss (i32.eqz (call $native-sites-valid (local.get $owner) (local.get $highest))))))
    (if (local.tee $literal (array.get $digits (local.get $data) (i32.const 6)))
      (then (br_if $miss (i32.eqz (call $native-loop-literals-p
        (local.get $owner) (local.get $literal) (i32.const 0))))))
    (return (array.get $digits (local.get $data) (i32.const 0))
            (array.get $digits (local.get $data) (i32.const 1))
            (array.get $digits (local.get $data) (i32.const 2))))
  #@(i32.const 0) #@(i32.const 0) #@(i32.const 0))

;; The caller owns entry, attachment, arity and argument admission
;; in this interval. Bit zero is independent context discard. A leaf has
;; the worker width in bit one and one plus the highest SITE in bits
;; 2..14. Only a granted loop can discharge higher obligations. Reject
;; them here even for unlocated methods with a cached permission.
;; Keep malformed attachments and source maps on the original framed path.
(define-runtime-function $native-leaf-ready-p
    (($name (ref $native-function)) ($code (ref $native-direct-code)) ($bits i32) ($wide i32)) (i32)
  ;; Cached method targets reach this check without going through LEAF-P.
  ;; Their worker permissions do not authorize omitting a listed frame.
  #@(if (ref.test (ref $native-debug-function) (local.get $name)) (then (return (i32.const 0))))
  #@(if (i32.ge_u (local.get $bits) (i32.const 32768)) (then (return (i32.const 0))))
  #@(if (i32.ne (i32.and (local.get $bits) (i32.const 2)) (i32.shl (local.get $wide) (i32.const 1)))
    (then (return (i32.const 0))))
  #@(if (i32.and (ref.test (ref $native-arity-code) (local.get $code))
         (f64.ne (struct.get $obj $f (local.get $code)) (struct.get $obj $f (local.get $name))))
    (then (return (i32.const 0))))
  #@(local.set $bits (i32.shr_u (local.get $bits) (i32.const 2)))
  #@(if (i32.le_u (local.get $bits) (i32.const 1)) (then (return (local.get $bits))))
  #@(return_call $native-sites-valid (extern.convert_any (local.get $name)) (i32.sub (local.get $bits) (i32.const 1))))

;; Query the current entry only. A null attachment may instead select a
;; scalar worker with a different ABI. A caller supplies the width chosen
;; by its checked arity and must still admit every operand in this interval.
(define-runtime-function $native-leaf-p (($name (ref $native-function)) ($wide i32)) (i32)
  (:locals ($code (ref $native-direct-code)) ($bits i32))
  #@(block $miss
    (local.set $code (br_on_null $miss (struct.get $native-function $direct (local.get $name))))
    (local.set $bits (call $native-direct-permissions (local.get $code)))
    (br_if $miss (i32.lt_u (local.get $bits) (i32.const 4)))
    (br_if $miss (global.get $debug-evaluating))
    (return_call $native-leaf-ready-p (local.get $name) (local.get $code) (local.get $bits) (local.get $wide)))
  #@(i32.const 0))

(define-runtime-function $native-leaf-value-p (($x (ref null any)) ($bits i32)) (i32)
  ;; A mixed identity operation can reach the host only through physical
  ;; wrappers. Keep them out of the entire closed input set in that case.
  #@(if (i32.and (local.get $bits) (i32.const 65536))
    (then (if (ref.test (ref $javascript-value) (local.get $x)) (then (return (i32.const 0))))))
  #@(return_call $lisp-value-p (local.get $x)))

;; The high bit of ROUTE terminates a mask of feedback positions. This
;; describes dataflow only. Every slot must pass admission before the
;; actual descriptor's usage mask can replace unused arguments with NIL.
(define-runtime-function $native-loop-leaf
    (($owner externref) ($n i32) ($route i32) ($a externref) ($b externref) ($c externref) ($d externref))
    (externref i32)
  (:export-raw "native-loop-leaf")
  (:locals ($fn (ref $native-function)) ($code (ref $native-direct-code)) ($entry (ref $native-direct-entry))
           ($slot i32) ($arity i32) ($bits i32) ($usage i32) ($poll i32) ($extent i32)
           ($bank (ref null $vector-base)) ($view externref) ($result externref) ($owed i32)
           ($checkpoint :nullable-object) ($distance i32) ($window i32))
  #@(block $miss
    (br_if $miss (i32.gt_u (i32.sub (local.get $route) (i32.const 2)) (i32.const 29)))
    (local.set $arity (i32.sub (i32.const 31) (i32.clz (local.get $route))))
    (br_if $miss (i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $owner)))))
    (local.set $fn (br_on_null $miss (call $callback-entry ,(native-object '(local.get $owner)) (local.get $arity))))
    (br_if $miss (ref.test (ref $native-debug-function) (local.get $fn)))
    (br_if $miss (i32.ne ,(wat-header-kind '(local.get $fn)) (i32.const 8)))
    (local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $fn))))
    ;; Never query the host in this interval. A cold or evicted descriptor
    ;; resumes in ordinary dispatch with no debit.
    (local.set $slot ,(native-permission-index-wat))
    (br_if $miss (i32.eqz (ref.eq (local.get $code)
      (array.get $objects (global.get $native-permission-owners) (local.get $slot)))))
    (local.set $bits (array.get $digits (global.get $native-permissions) (local.get $slot)))
    (br_if $miss (i32.eqz (call $native-leaf-ready-p (local.get $fn) (local.get $code)
      (i32.and (local.get $bits) (i32.const 32767)) (i32.const 0))))
    (if (global.get $backtrace-depth)
      (then (br_if $miss (call $located-frame-p
        (array.get $objects (global.get $backtrace-frames) ,(backtrace-slot-wat))))))
    (br_if $miss (i32.eqz (ref.test (ref $native-direct-entry)
      (struct.get $native-direct-code $entry (local.get $code)))))
    (local.set $entry (ref.cast (ref $native-direct-entry)
      (struct.get $native-direct-code $entry (local.get $code))))
    (local.set $usage (call $native-code-usage (local.get $code)))
    (local.set $slot (i32.shl (i32.const 1) (local.get $arity)))
    (br_if $miss (i32.gt_u (local.get $usage) (local.get $slot)))
    (local.set $usage (i32.sub (local.get $usage) (i32.const 1)))
    (local.set $route (i32.and (local.get $usage) (i32.sub (local.get $route) (local.get $slot))))
    ,@(loop for arg in '($a $b $c $d) for i from 0 append
        (list
          `(br_if $miss (i32.eqz (call $native-leaf-value-p (any.convert_extern (local.get ,arg)) (local.get $bits))))
          `(br_if $miss (i32.and (i32.le_u (local.get $arity) (i32.const ,i)) (i32.eqz (ref.is_null (local.get ,arg)))))
          `(if (i32.eqz (i32.and (local.get $usage) (i32.const ,(ash 1 i))))
             (then (local.set ,arg (ref.null extern))))))
    ;; A worker poll pays itself only when executed. Every turn owes
    ;; both IEEE observations, including any omitted complete periods.
    ;; The caller separately admits and pays its own latch and body.
    (local.set $poll (i32.and (i32.shr_u (local.get $bits) (i32.const 15)) (i32.const 1)))
    (br_if $miss (i32.eqz (local.get $n)))
    (br_if $miss (i32.ne (local.get $n) (call $native-loop-limit
      (local.get $n) (i32.add (local.get $poll) (i32.const 2)))))
    (if (local.tee $extent (i32.shr_u (local.get $bits) (i32.const 18)))
      (then
        (call $native-transfer-data (struct.get $native-function $b (local.get $fn)))
        (local.set $slot) (local.set $bank)
        (br_if $miss (i32.lt_u (local.get $slot) (local.get $extent)))
        (loop $check
          (local.set $extent (i32.sub (local.get $extent) (i32.const 1)))
          (br_if $miss (i32.eqz (call $native-leaf-value-p
            (array.get $vector-base (local.get $bank) (local.get $extent)) (local.get $bits))))
          (br_if $check (local.get $extent)))
        ;; Only CAPTURE sees the live bank. SITE cannot materialize the
        ;; caller's frame through this private unlocated owner.
        (local.set $view (extern.convert_any (struct.new $native-function
          (i32.const 8) (i32.const 0) (f64.const 0) (ref.null $digits)
          (ref.null eq) (local.get $bank) (ref.null eq) (ref.null $native-bytes)
          (struct.get $native-function $entry (local.get $fn)) (i32.const 0) (ref.null $native-direct-code))))))
    (local.set $owed (i32.mul (local.get $n) (i32.add (local.get $poll) (i32.const 2))))
    (block $done (loop $next
      (local.set $result (call_ref $native-direct-entry (local.get $view)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $entry)))
      (local.set $owed (i32.sub (local.get $owed) (local.get $poll)))
      (br_if $done (i32.eqz (local.tee $n (i32.sub (local.get $n) (i32.const 1)))))
      ;; The entire next input is fixed by the primary result. Equality
      ;; with an earlier output proves a cycle even for a transient prefix.
      ;; Grow the search window geometrically without speculative calls.
      (if (local.get $distance)
        (then (if (ref.eq (local.get $checkpoint) ,(native-object '(local.get $result)))
          (then (br_if $done (i32.eqz (local.tee $n (i32.rem_u (local.get $n) (local.get $distance)))))))))
      (if (i32.eq (local.get $distance) (local.get $window))
        (then
          (local.set $checkpoint ,(native-object '(local.get $result)))
          (local.set $window (i32.add (i32.shl (local.get $window) (i32.const 1)) (i32.const 1)))
          (local.set $distance (i32.const 0))))
      (local.set $distance (i32.add (local.get $distance) (i32.const 1)))
      ,@(loop for arg in '($a $b $c $d) for i from 0 collect
          `(local.set ,arg (select (result externref) (local.get $result) (local.get ,arg)
            (i32.and (local.get $route) (i32.const ,(ash 1 i))))))
      (br $next)))
    (call $native-packed-loop-complete (local.get $owed))
    (return (local.get $result) (i32.const 1)))
  #@(ref.null extern) #@(i32.const 0))

(define-runtime-function $native-direct-projection
    (($name (ref $native-function)) ($direct (ref $native-direct-code)) ($arity i32)) (i32)
  (:locals ($origin i32))
  #@(block $miss
    (br_if $miss (i32.gt_u (local.get $arity) (i32.const 16)))
    (br_if $miss (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
    (br_if $miss (ref.test (ref $native-debug-function) (local.get $name)))
    (br_if $miss (i32.eqz (ref.eq (local.get $direct) (struct.get $native-function $direct (local.get $name)))))
    (br_if $miss (f64.ne (struct.get $obj $f (local.get $name))
      (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2)))))
    (br_if $miss (i32.and (ref.test (ref $native-arity-code) (local.get $direct))
      (f64.ne (struct.get $obj $f (local.get $direct)) (struct.get $obj $f (local.get $name)))))
    (br_if $miss (ref.is_null (table.get $projection-services (i32.const 0))))
    (local.set $origin (call_indirect $projection-services (type $projection-service)
      (struct.get $native-direct-code $entry (local.get $direct)) (local.get $arity) (i32.const 0)))
    (br_if $miss (i32.gt_u (local.get $origin) (i32.add (local.get $arity) (i32.const 1))))
    (return (local.get $origin)))
  #@(i32.const 0))

;; Consume a bounded, callback-free prefix at the live Lisp operation. Return
;; the first unconsumed index on every miss, including invalid raw arguments.
(define-runtime-function $native-scan-call
    (($owner externref) ($literal i32) ($input externref) ($output externref)
     ($i i32) ($stop i32) ($mode i32)) (i32)
  (:export-raw "native-scan-call")
  (:locals ($source (ref $vector)) ($dest (ref $vector)) ($pool (ref $vector-base))
           ($length i32) ($argc i32) ($receiver-origin i32) ($symbol (ref $obj)) ($gf :nullable-object)
           ($class :nullable-object) ($receiver :nullable-object) ($value :nullable-object)
           ($recent (ref $objects)) ($table (ref $hash-table)) ($storage (ref $vector))
           ($plan (ref $generic-fixed-plan)) ($reader (ref null $direct-function)) ($ok i32)
           ($name (ref null $native-function)) ($direct (ref $native-direct-code)) ($projection i32))
  #@(block $done
    (br_if $done (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
    (br_if $done (i32.gt_u (i32.sub (local.get $mode) (i32.const 1)) (i32.const 2)))
    (local.set $argc (select (i32.const 1) (i32.const 2) (i32.eq (local.get $mode) (i32.const 1))))
    (local.set $receiver-origin (select (i32.const 4) (i32.const 3) (i32.eq (local.get $mode) (i32.const 3))))
    (br_if $done (i32.ge_u (local.get $i) (local.get $stop)))
    (br_if $done (i32.gt_u (local.get $stop) (i32.const 536870910)))
    (local.set $stop (select (i32.add (local.get $i) (i32.const 128)) (local.get $stop)
      (i32.gt_u (i32.sub (local.get $stop) (local.get $i)) (i32.const 128))))
    (br_if $done (i32.eqz (ref.test (ref $vector) (any.convert_extern (local.get $input)))))
    (local.set $source (ref.cast (ref $vector) (any.convert_extern (local.get $input))))
    (br_if $done (i32.eqz (ref.test (ref $vector) (any.convert_extern (local.get $output)))))
    (local.set $dest (ref.cast (ref $vector) (any.convert_extern (local.get $output))))
    ,@(loop for name in '($source $dest) append
        (list `(local.set $length (i32.sub (array.len (local.get ,name)) (i32.const 1)))
              '(br_if $done (i32.gt_u (local.get $length) (i32.const 536870910)))
              '(br_if $done (i32.gt_u (local.get $stop) (local.get $length)))
              `(br_if $done (i32.eqz (ref.is_null (array.get $vector (local.get ,name) (local.get $length)))))))
    (br_if $done (i32.eqz (ref.test (ref $native-function) (any.convert_extern (local.get $owner)))))
    (local.set $value (struct.get $obj $a (ref.cast (ref $native-function) (any.convert_extern (local.get $owner)))))
    (br_if $done (i32.eqz (ref.test (ref $vector-base) (local.get $value))))
    (local.set $pool (ref.cast (ref $vector-base) (local.get $value)))
    (br_if $done (ref.eq (local.get $pool) (local.get $dest)))
    (if (ref.test (ref $native-bank) (local.get $pool))
      (then (local.set $length (array.len (local.get $pool))))
      (else
        (br_if $done (i32.eqz (ref.test (ref $vector) (local.get $pool))))
        (local.set $length (call $vector-shape-length (ref.cast (ref $vector) (local.get $pool))))
        (br_if $done (i32.lt_s (local.get $length) (i32.const 0)))))
    (br_if $done (i32.ge_u (local.get $literal) (local.get $length)))
    (local.set $value (array.get $vector-base (local.get $pool) (local.get $literal)))
    (br_if $done (i32.eqz (ref.test (ref $obj) (local.get $value))))
    (local.set $symbol (ref.cast (ref $obj) (local.get $value)))
    (br_if $done (i32.ne (i32.and (struct.get $obj $tag (local.get $symbol)) (i32.const 63)) (i32.const 6)))
    (local.set $gf (call $symbol-index-get (global.get $function-bindings) (struct.get $obj $n (local.get $symbol))))
    (local.set $receiver (array.get $vector (local.get $source) (local.get $i)))
    (br_if $done (i32.eqz (ref.test (ref $obj) (local.get $gf))))
    (local.set $plan (br_on_null $done (call $generic-hinted-plan (ref.cast (ref $obj) (local.get $gf))
      (local.get $argc)
      (select (result (ref null eq)) (ref.i31 (local.get $i)) (local.get $receiver) (i32.eq (local.get $mode) (i32.const 3)))
      (select (result (ref null eq)) (local.get $receiver) (ref.i31 (local.get $i)) (i32.eq (local.get $mode) (i32.const 3)))
      (ref.null eq))))
    (local.set $class (br_on_null $done (select (result (ref null eq))
      (struct.get $generic-fixed-plan $class-b (local.get $plan))
      (struct.get $generic-fixed-plan $class-a (local.get $plan)) (i32.eq (local.get $mode) (i32.const 3)))))
    (local.set $recent (br_on_null $done (call $generic-checked-metadata-cache (call $funcallable-state (local.get $gf)))))
    (local.set $table (ref.cast (ref $hash-table)
      (array.get $objects (local.get $recent) (i32.const ,*generic-plan-index*))))
    (br_if $done (i32.eqz (ref.is_null (struct.get $hash-table $hash-source (local.get $table)))))
    (local.set $value (struct.get $obj $c (local.get $table)))
    (br_if $done (i32.eqz (ref.test (ref $vector) (local.get $value))))
    (local.set $storage (ref.cast (ref $vector) (local.get $value)))
    (br_if $done (ref.eq (local.get $dest) (local.get $storage)))
    (br_if $done (i32.le_u (array.len (local.get $storage)) (i32.const 2)))
    (br_if $done (ref.eq (local.get $dest) (array.get $vector (local.get $storage) (i32.const 2))))
    (if (ref.is_null (struct.get $generic-fixed-plan $method (local.get $plan)))
      (then
        (br_if $done (i32.ne (local.get $argc) (i32.const 1)))
        (local.set $reader (struct.get $generic-fixed-plan $selected (local.get $plan)))
        (br_if $done (struct.get $obj $n (ref.as_non_null (local.get $reader))))
        (br_if $done (i32.ne (struct.get $direct-function $mode (ref.as_non_null (local.get $reader))) (i32.const 15)))
        (br_if $done (i32.ne (i32.and (struct.get $obj $tag (ref.as_non_null (local.get $reader))) (i32.const 63)) (i32.const 8))))
      (else
        (local.set $name (br_on_null $done (struct.get $generic-fixed-plan $body (local.get $plan))))
        (br_if $done (ref.test (ref $native-debug-function) (ref.as_non_null (local.get $name))))
        (local.set $direct (br_on_null $done (struct.get $native-function $direct (ref.as_non_null (local.get $name)))))
        (local.set $projection (call $native-direct-projection (ref.as_non_null (local.get $name)) (local.get $direct)
                                (i32.add (local.get $argc) (i32.const 1))))
        (br_if $done (i32.eqz (local.get $projection)))
        (br_if $done (i32.eq (local.get $projection) (i32.const 2)))))
    (loop $next
      (local.set $receiver (array.get $vector (local.get $source) (local.get $i)))
      (br_if $done (i32.eqz (ref.test (ref $obj) (local.get $receiver))))
      (br_if $done (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $receiver))) (i32.const 63)) (i32.const 23)))
      (br_if $done (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $receiver))) (local.get $class))))
      (if (ref.is_null (struct.get $generic-fixed-plan $method (local.get $plan)))
        (then
          (call $bound-specialized-access (ref.as_non_null (local.get $reader)) (local.get $receiver)
            (ref.null eq) (i32.const 0) (i32.const 0))
          (local.set $ok) (local.set $value)
          (br_if $done (i32.eqz (local.get $ok))))
        (else
          (local.set $value (if (result (ref null eq)) (i32.eq (local.get $projection) (i32.const 1))
            (then (ref.null eq))
            (else (if (result (ref null eq)) (i32.eq (local.get $projection) (local.get $receiver-origin))
              (then (local.get $receiver)) (else (ref.i31 (local.get $i)))))))))
      (array.set $vector (local.get $dest) (local.get $i) (local.get $value))
      (call $clear-values)
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $next (i32.lt_u (local.get $i) (local.get $stop)))))
  #@(local.get $i))

;; Generate the checked path directly in each entry. A named call holds
;; the live definition through service and externalizes it only on a miss.
;; Both entries join the same fallback after the same observations.
(defun native-primary-call-wat (dispatch arguments named)
  (let ((target (if named '(local.get $function) '(any.convert_extern (local.get $function)))))
    (runtime-wat-sequence
      (if named #@(local.set $function ,(wat-fragment (native-literal-function-wat))) "")
      (native-held-call-wat arguments :target target)
      (case (length arguments)
        (1 #@(drop (block $other (result (ref null any))
             (return_call $native-direct-unary
               (br_on_cast_fail $other (ref null any) (ref $direct-function) ,target)
               (local.get $a)))))
        (2 (native-structure-entry-wat 2 target))
        (otherwise ""))
      #@(return_call ,dispatch ,(if named '(extern.convert_any (local.get $function)) '(local.get $function))
          ,@(loop for arg in arguments collect `(local.get ,arg))))))

(defmacro define-native-primary-call (call named dispatch arguments)
  (let ((count (length arguments)))
    `(progn
       ,@(loop for name in (list call named) for lookup = (eq name named) collect
           `(define-runtime-function ,name
                (,@(if lookup '(($owner externref) ($index i32)) '(($function externref)))
                 ,@(loop for arg in arguments collect `(,arg externref))) (externref)
              (:export-raw ,(string-downcase (subseq (symbol-name name) 1)))
              (:locals ,@(when lookup '(($literal :nullable-object) ($symbol (ref $obj)) ($function :nullable-object)))
                       ($held (ref $native-function)) ($direct (ref $native-direct-code))
                       ,@(loop for arg in '($arg0 $arg1 $arg2 $arg3) repeat count collect `(,arg :nullable-object))
                       ,@(when arguments '(($candidate (ref $obj)) ($header (ref $obj)))))
              (native-primary-call-wat ',dispatch ',arguments ,lookup))))))

(define-native-primary-call $native-call0 $native-named0 $native-call0-dispatch ())
(define-native-primary-call $native-call1 $native-named1 $native-call1-dispatch ($a))
(define-native-primary-call $native-call2 $native-named2 $native-call2-dispatch ($a $b))
(define-native-primary-call $native-call3 $native-named3 $native-call3-dispatch ($a $b $c))
(define-native-primary-call $native-call4 $native-named4 $native-call4-dispatch ($a $b $c $d))

(define-runtime-function $native-call1-dispatch (($function externref) ($value externref)) (externref)
  (:locals ($header (ref $obj)) ($subtract i32) ($operand (ref i31)))
  ;; Compare only non-null header objects with the two runtime-owned slots:
  ;; an uninitialized slot also contains null. Most other Lisp functions
  ;; miss here, before argument validation or scheduler/debugger checks.
  #@(drop (block $ordinary (result (ref null any))
    (local.set $header (br_on_cast_fail $ordinary (ref null any) (ref $obj)
      (any.convert_extern (local.get $function))))
    (local.set $subtract (i32.eqz (ref.eq (local.get $header)
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.const ,(* 2 (runtime-symbol-id '1+)))))))
    (if (local.get $subtract)
      (then (drop (br_if $ordinary (ref.null any) (i32.eqz (ref.eq (local.get $header)
        (array.get $objects (global.get $canonical-builtin-functions)
          (i32.const ,(* 2 (runtime-symbol-id '1-))))))))))
    (drop (br_if $ordinary (ref.null any) (global.get $debug-evaluating)))
    (drop (br_if $ordinary (ref.null any) (ref.test (ref $native-function) (local.get $header))))
    (local.set $operand (br_on_cast_fail $ordinary (ref null any) (ref i31)
      (any.convert_extern (local.get $value))))
    ;; Identity identifies the candidate. Verify its live callable header
    ;; also agrees with that operation. No service or reentry occurs here.
    (drop (br_if $ordinary (ref.null any) (i32.or
      (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 8))
      (i32.ne (struct.get $obj $n (local.get $header))
        (select (i32.const ,(1+ (runtime-symbol-id '1-))) (i32.const ,(1+ (runtime-symbol-id '1+)))
          (local.get $subtract))))))
    ;; 1+ and 1- reach the CALL1 leaf with a single entry checkpoint.
    (block $miss
      ,(native-bounded-work-debit-wat '(i32.const 1))
      (return (extern.convert_any (call $int (i32.add (i31.get_s (local.get $operand))
        (select (i32.const -1) (i32.const 1) (local.get $subtract)))))))
    (ref.null any)))
  #@(return_call $native-call1-ordinary (local.get $function) (local.get $value)))

;; The function factory records LIST or (VECTOR element-type), the slot
;; index for a reader and the name and marker index for a predicate.
;; Admit the current representation and result before the nonservicing
;; debit. Allocate packed results only after that debit succeeds.
(define-runtime-function $bound-structure-sequence
    (($name (ref $direct-function)) ($object :nullable-object) ($units i32)) (:nullable-object i32)
  (:locals ($mode i32) ($representation :nullable-object) ($symbol (ref $obj)) ($raw :nullable-object)
           ($index i32) ($kind i32) ($storage :nullable-object) ($code i32))
  #@(block $miss
    (local.set $mode (struct.get $direct-function $mode (local.get $name)))
    (if (local.get $mode)
      (then
        (br_if $miss (i32.ne (local.get $mode) (i32.const 22)))
        (local.set $representation (struct.get $direct-function $slot (local.get $name)))
        (local.set $raw (struct.get $obj $c (local.get $name))))
      (else
        (local.set $representation (struct.get $obj $c (local.get $name)))
        (local.set $raw (struct.get $obj $b (local.get $name)))))
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $raw))))
    (local.set $index (i31.get_u (ref.cast (ref i31) (local.get $raw))))
    (block $validate
      (if (ref.test (ref $obj) (local.get $representation))
        (then
          (local.set $symbol (ref.cast (ref $obj) (local.get $representation)))
          (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
          (br_if $miss (i32.ne (struct.get $obj $n (local.get $symbol)) (i32.const ,(runtime-symbol-id 'list))))
          ;; Bound the probe to a short prefix. NTHCDR charges one unit
          ;; per CDR. Marker walks do not poll below 256 links.
          (br_if $miss (i32.gt_u (local.get $index) (i32.const 31)))
          (if (i32.eqz (local.get $mode))
            (then (local.set $units (i32.add (local.get $units) (local.get $index)))))
          (block $found (loop $next
            (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $object))))
            (br_if $found (i32.eqz (local.get $index)))
            (local.set $object (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $object))))
            (local.set $index (i32.sub (local.get $index) (i32.const 1))) (br $next)))
          (local.set $raw (struct.get $cons $car (ref.cast (ref $cons) (local.get $object))))
          (br $validate)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $representation))))
      (if (ref.test (ref $vector) (local.get $object))
        (then
          (local.set $storage (local.get $object))
          (br_if $miss (i32.ge_s (local.get $index)
            (call $vector-shape-length (ref.cast (ref $vector) (local.get $storage))))))
        (else
          ;; ARRAY-REGION admits a live bounded displacement chain. Only
          ;; a marker uses active length. A reader also needs rank one.
          (if (ref.test (ref $array) (local.get $object))
            (then (br_if $miss (i32.ne (i32.const 1)
              (array.len (struct.get $array $shape (ref.cast (ref $array) (local.get $object))))))))
          (call $array-region (local.get $object) (local.get $index) (i32.const 1)
            (i32.ne (local.get $mode) (i32.const 0)))
          (local.set $kind) (local.set $index) (local.set $storage)
          (br_if $miss (ref.is_null (local.get $storage)))))
      (if (local.get $kind)
        (then
          ;; The packed reader needs the owner of the admitted blocks.
          ;; No service intervenes in this bounded chain.
          (br_if $miss (local.get $mode))
          (local.set $storage (local.get $object))
          (loop $owner
            (if (ref.test (ref $array) (local.get $storage))
              (then (local.set $storage (struct.get $obj $a (ref.cast (ref $array) (local.get $storage))))
                (br $owner))))
          ;; Wide normalization may trim up to eight of nine digits.
          ;; It charges its own work after admission. Leave room for it.
          (if (i32.eq (call $array-kind-scale (local.get $kind)) (i32.const 7))
            (then (br_if $miss (i32.eqz (call $native-loop-limit (i32.const 1)
              (i32.add (local.get $units) (i32.const 8)))))))
          (if (i32.eq (local.get $kind) (i32.const 1))
            (then
              (local.set $code (i32.wrap_i64 (call $array-numeric-get (local.get $kind)
                (local.get $storage) (local.get $index))))
              (br_if $miss ,(wat-invalid-character-code '(local.get $code)))))
          (local.set $raw (ref.null eq)))
        (else (local.set $raw
          (array.get $vector (ref.cast (ref $vector) (local.get $storage)) (local.get $index))))))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $raw))))
    (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
    (if (local.get $kind)
      (then (local.set $raw (call $array-packed-element (local.get $kind) (local.get $storage)
        (local.get $index) (ref.null eq) (i32.const 0)))))
    (if (local.get $mode)
      (then (local.set $raw (call $bool (ref.eq (local.get $raw) (struct.get $obj $b (local.get $name)))))))
    (return (local.get $raw) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; Exact and inherited writers both require a complete live slot plist.
;; Leave noncanonical layouts and signaling checks to the framed writer.
(define-runtime-function $structure-write-proven-p
    (($slot :nullable-object) ($value :nullable-object)) (i32)
  (:locals ($type :nullable-object))
  #@(block $miss
    (call $checked-structure-slot
      (br_on_null $miss (call $instance-header (local.get $slot))) (i32.const -1))
    (drop) (drop) (local.set $type) (drop)
    (return_call $initialization-value-proven-p (local.get $value) (local.get $type)))
  #@(i32.const 0))

;; A class identity match still requires a physical instance header.
;; Otherwise only a complete live finalized CPL supplies an answer.
(define-runtime-function $bounded-structure-match
    (($actual :nullable-object) ($owner :nullable-object)) (i32)
  (:locals ($class (ref $obj)) ($cpl :nullable-object))
  #@(block $unknown
    (local.set $class (br_on_null $unknown (call $instance-header (local.get $actual))))
    (if (ref.eq (local.get $actual) (local.get $owner)) (then (return (i32.const 1))))
    (if ,(structure-property-candidate-p-wat '$class '$structure-class-index)
      (then
        (call $structure-class-data (local.get $class) (i32.const 1))
        (local.set $cpl) (drop) (drop)
        (if (i32.eqz (ref.is_null (local.get $cpl)))
          (then
            (br_if $unknown (ref.is_null (call $instance-header (local.get $owner))))
            (return_call $bounded-cpl-match (local.get $class) (local.get $owner) (local.get $cpl))))))
    (return_call $bounded-class-match (local.get $actual) (local.get $owner)))
  #@(i32.const -1))

;; The generated copier holds its owner. COPY-STRUCTURE instead needs
;; the current STRUCTURE-OBJECT binding. Keep a missing or malformed
;; bootstrap name on the framed path before calling NAMED-CLASS.
(define-runtime-function $bound-structure-copy
    (($name (ref null $direct-function)) ($object :nullable-object) ($units i32)) ((ref null $obj))
  (:locals ($instance (ref $obj)) ($actual :nullable-object) ($owner :nullable-object)
           ($descriptor (ref $objects)) ($values (ref $objects)) ($copy (ref $objects))
           ($i i32) ($item :nullable-object))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $instance (br_on_null $miss (call $instance-header (local.get $object))))
      (local.set $actual (struct.get $obj $a (local.get $instance)))
      (if (ref.is_null (local.get $name))
        (then
          (br_if $miss (i32.ge_u (i32.const ,(runtime-symbol-id 'structure-object)) (global.get $next-symbol)))
          (local.set $owner (array.get $objects (global.get $symbols) (i32.const ,(runtime-symbol-id 'structure-object))))
          (br_if $miss (i32.ne ,(wat-header-kind '(br_on_cast_fail $other (ref null eq) (ref $obj)
            (local.get $owner))) (i32.const 6)))
          (local.set $owner (call $named-class (local.get $owner))))
        (else (local.set $owner (struct.get $direct-function $owner (local.get $name)))))
      (br_if $miss (i32.ne (call $bounded-structure-match (local.get $actual) (local.get $owner)) (i32.const 1)))
      (local.set $descriptor (br_on_cast_fail $other (ref null eq) (ref $objects)
        (struct.get $obj $b (local.get $instance))))
      (br_if $miss ,(dense-copy-checkpoint-wat '(array.len (local.get $descriptor)) :length t))
      (local.set $values (br_on_null $miss (call $dense-storage-values
        (local.get $descriptor) (struct.get $obj $c (local.get $instance)))))
      ;; No Lisp callback or service can intervene. Check and copy each
      ;; value once, including unbound markers. Discard the private bank
      ;; on a miss before allocating a public identity or charging work.
      (local.set $copy (array.new_default $objects (array.len (local.get $values))))
      (local.set $i (i32.const 1))
      (block $done (loop $next
        (br_if $done (i32.ge_u (local.get $i) (array.len (local.get $values))))
        (local.set $item (array.get $objects (local.get $values) (local.get $i)))
        (br_if $miss (i32.eqz (call $lisp-value-p (local.get $item))))
        (array.set $objects (local.get $copy) (local.get $i) (local.get $item))
        (local.set $i (i32.add (local.get $i) (i32.const 1)))
        (br $next)))
      (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
      (return (call $dense-instance (local.get $actual) (local.get $descriptor) (local.get $copy))))
    (ref.null eq)))
  #@(ref.null $obj))

;; Keep the less common predicate and sequence checks out of the dense
;; slot path. The predicate alone can return false for an unrelated class.
(define-runtime-function $bound-structure-predicate
    (($name (ref $direct-function)) ($object :nullable-object) ($units i32)) (:nullable-object i32)
  (:locals ($instance (ref $obj)) ($raw :nullable-object) ($match i32))
  #@(block $miss
    (br_if $miss (i32.ne (struct.get $direct-function $mode (local.get $name)) (i32.const 22)))
    (if (i32.eqz (ref.is_null (struct.get $direct-function $slot (local.get $name))))
      (then (return_call $bound-structure-sequence (local.get $name) (local.get $object) (local.get $units))))
    (block $found
      (local.set $instance (block $dense (result (ref $obj))
        (br_on_non_null $dense (call $instance-header (local.get $object)))
        ;; Repeat the factory's untyped predicate check on the held class.
        ;; Its name may now denote another class.
        (local.set $instance (br_on_null $miss (call $instance-header
          (struct.get $direct-function $owner (local.get $name)))))
        (br_if $miss (struct.get $obj $n (local.get $instance)))
        (br_if $miss (ref.is_null (struct.get $obj $a (local.get $instance))))
        (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $instance))
          (call $named-class ,(clos-library-reference 'structure-class)))))
        ;; CLHS 4.2.2 makes these built-ins disjoint from ordinary DEFSTRUCT
        ;; types. RAW is still NIL.
        (br_if $found (ref.test (ref null i31) (local.get $object)))
        ,(fixed-class-operand-wat '(local.get $object))
        (br $found)))
      (local.set $match (call $bounded-structure-match (struct.get $obj $a (local.get $instance))
        (struct.get $direct-function $owner (local.get $name))))
      (br_if $miss (i32.lt_s (local.get $match) (i32.const 0)))
      (local.set $raw (call $bool (local.get $match))))
    (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
    (return (local.get $raw) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

;; Each successful operation returns one value without a frame. A miss
;; consumes no checkpoint and leaves the receiver untouched.
(define-runtime-function $bound-structure-access
    (($name (ref $direct-function)) ($object :nullable-object) ($value :nullable-object) ($units i32))
    (:nullable-object i32)
  (:locals ($instance (ref $obj)) ($descriptor (ref $objects)) ($values (ref $objects))
           ($index i32) ($mode i32))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $mode (struct.get $direct-function $mode (local.get $name)))
      (if (i32.gt_u (local.get $mode) (i32.const 1))
        (then
          (if (i32.eq (local.get $mode) (i32.const 23))
            (then
              (br_on_null $miss (call $bound-structure-copy (local.get $name) (local.get $object) (local.get $units)))
              (i32.const 1) (return)))
          (return_call $bound-structure-predicate (local.get $name) (local.get $object) (local.get $units))))
      (if (i32.eqz (ref.test (ref i31) (struct.get $obj $c (local.get $name))))
        (then
          (br_if $miss (local.get $mode))
          (return_call $bound-structure-sequence (local.get $name) (local.get $object) (local.get $units))))
      (local.set $instance (br_on_cast_fail $other (ref null eq) (ref $obj) (local.get $object)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $instance)) (i32.const 23)))
      (local.set $descriptor (br_on_cast_fail $other (ref null eq) (ref $objects) (struct.get $obj $b (local.get $instance))))
      ;; Children can relocate inherited slots. Search a short descriptor
      ;; by name on a wrong hint, never a borrowed property list.
      (local.set $index (call $structure-slot-index (local.get $descriptor)
        (struct.get $obj $b (local.get $name)) (struct.get $obj $c (local.get $name))
        (i32.le_u (array.len (local.get $descriptor)) (i32.const 33))))
      (br_if $miss (i32.eqz (local.get $index)))
      (local.set $values (br_on_null $miss (call $dense-storage-values
        (local.get $descriptor) (struct.get $obj $c (local.get $instance)))))
      (if (ref.eq (struct.get $obj $a (local.get $instance)) (struct.get $direct-function $owner (local.get $name)))
        (then
          (if (local.get $mode)
            (then (br_if $miss (i32.eqz (call $structure-write-proven-p
              (struct.get $direct-function $slot (local.get $name)) (local.get $value)))))))
        (else (br_if $miss (i32.eqz (call $included-structure-access-proven-p
          (struct.get $obj $a (local.get $instance)) (local.get $name) (local.get $value)
          (local.get $mode) (array.len (local.get $descriptor)))))))
      (if (i32.eqz (local.get $mode))
        (then
          (local.set $value (array.get $objects (local.get $values) (local.get $index)))
          (br_if $miss (ref.eq (local.get $value) ,(clos-library-reference '%slot-unbound-marker)))
          (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value))))))
      (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
      (if (local.get $mode)
        (then (array.set $objects (local.get $values) (local.get $index) (local.get $value))))
      (return (local.get $value) (i32.const 1)))
    (ref.null eq)))
  #@(ref.null eq) #@(i32.const 0))

;; Keep CALL1's original held target and validation order if a service is
;; due. Readers own one checkpoint. Predicates and copiers also enter APPLY.
(define-runtime-function $native-direct-unary
    (($name (ref $direct-function)) ($a externref)) (externref)
  ;; A live zero code rules out both generic and arithmetic dispatch.
  ;; Other headers keep all original probes on the held definition.
  #@(if (i32.or (struct.get $obj $n (local.get $name))
               (i32.ne ,(wat-header-kind '(local.get $name)) (i32.const 8)))
    (then (return_call $native-call1-dispatch (extern.convert_any (local.get $name)) (local.get $a))))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref null eq) (any.convert_extern (local.get $a)))))
    (br_if $miss (i32.eq (struct.get $direct-function $mode (local.get $name)) (i32.const 1)))
    (call $bound-structure-access (local.get $name) (ref.cast (ref null eq) (any.convert_extern (local.get $a))) (ref.null eq)
      (select (i32.const 2) (i32.const 1) (struct.get $direct-function $mode (local.get $name))))
    (br_if $miss (i32.eqz))
    (call $clear-values)
    (return (extern.convert_any)))
  #@(return_call $native-call1-ordinary (extern.convert_any (local.get $name)) (local.get $a)))

(define-runtime-function $fixed-structure-values
    (($name (ref $direct-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($units i32)) (:nullable-object i32)
  (:locals ($mode i32) ($scope-snapshot (ref $objects))
           ($thrown i32) ($backtrace-depth i32) ($backtrace-slot i32)
           ($backtrace-frame :nullable-object) ($result :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (struct.get $obj $n (local.get $name)))
    (br_if $miss (i32.ne (i32.and (struct.get $obj $tag (local.get $name)) (i32.const 63)) (i32.const 8)))
    (local.set $mode (struct.get $direct-function $mode (local.get $name)))
    ;; A prior checkpoint can change an admitted operand's representation.
    ;; BOA arity depends on the live plan. Keep all diagnostics framed.
    (block $framed
      (if (i32.or (i32.eq (local.get $mode) (i32.const 20))
                  (i32.eq (local.get $mode) (i32.const 2)))
        (then
          (br_if $miss (i32.gt_u (local.get $count) (i32.const 4)))
          ;; Leave an unpaired keyword to ordinary APPLY for diagnostics.
          (br_if $miss (i32.and (i32.eq (local.get $mode) (i32.const 2)) (local.get $count)))
          ,@(loop for arg in '($b $c $d $a) collect
              `(br_if $miss (i32.eqz (call $lisp-value-p (local.get ,arg)))))
          (br_on_null $framed (call $fixed-structure-constructor (local.get $name)
            (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $units)))
          (i32.const 1) (return)))
      (if (i32.eq (local.get $mode) (i32.const 1))
        (then (br_if $miss (i32.ne (local.get $count) (i32.const 2)))
          (block $ordinary-writer
            (call $bound-structure-access (local.get $name) (local.get $b) (local.get $a) (local.get $units))
            (br_if $ordinary-writer (i32.eqz))
            (call $clear-values) (i32.const 1) (return))
          (br_if $miss (i32.eqz (call $lisp-value-p (local.get $b))))
          (br $framed)))
      (br_if $miss (i32.ne (local.get $count) (i32.const 1)))
      (br_if $miss (i32.and (i32.ne (local.get $mode) (i32.const 0))
        (i32.gt_u (i32.sub (local.get $mode) (i32.const 22)) (i32.const 1))))
      (call $bound-structure-access (local.get $name) (local.get $a) (ref.null eq) (local.get $units))
      (br_if $framed (i32.eqz))
      (call $clear-values) (i32.const 1) (return))
    (br_if $miss (i32.eqz (call $lisp-value-p (local.get $a))))
    ;; Ready calls already own the observation. Otherwise commit only
    ;; if every outstanding checkpoint can proceed without service.
    (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
    ,(wat-apply-frame
      #@(block $done (result (ref null eq))
        (if (i32.eq (local.get $mode) (i32.const 20))
          (then (br $done (call $boa-constructor-call (local.get $name) (ref.null eq)
            (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
        (if (i32.eq (local.get $mode) (i32.const 2))
          (then (br $done (call $structure-keywords (struct.get $direct-function $owner (local.get $name))
            (ref.null eq) (ref.null eq) (i32.const 1)
            (local.get $count) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))))
        (if (i32.eqz (local.get $mode))
          (then (br $done (call $structure-accessor-call (local.get $name) (local.get $a) (ref.null eq)))))
        (if (i32.eq (local.get $mode) (i32.const 1))
          (then (br $done (call $structure-accessor-call (local.get $name) (local.get $b) (local.get $a)))))
        (if (i32.eq (local.get $mode) (i32.const 22))
          (then (br $done (call $structure-predicate-call (local.get $name) (local.get $a)))))
        (call $copy-structure-instance (local.get $a) (struct.get $direct-function $owner (local.get $name)))))
    ;; A NIL primary value is still a hit. Keep all values until the caller
    ;; has applied its own demand, including after SLOT-UNBOUND.
    (i32.const 1) (return))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $fixed-structure-apply
    (($name (ref $direct-function)) ($a :nullable-object)) (externref)
  ;; CALL1 already observed its checkpoint. Leave a pending APPLY
  ;; checkpoint to ordinary primary dispatch on a miss.
  #@(block $miss
    (call $fixed-structure-values (local.get $name) (i32.const 1) (local.get $a)
      (ref.null eq) (ref.null eq) (ref.null eq) (i32.const 1))
    (br_if $miss (i32.eqz))
    (call $clear-values)
    (return (extern.convert_any)))
  #@(return_call $native-primary-apply-external (local.get $name)
    (call $cons (local.get $a) (ref.null eq))))

(define-runtime-function $native-call1-ordinary (($function externref) ($value externref)) (externref)
  (:locals ($a :nullable-object) ($function-object :nullable-object)
           ($native-function (ref $native-function)) ($reader (ref $direct-function)) ($id i32) ($direct-result :nullable-object))
  #@(local.set $a (call $native-checked-value (local.get $value)))
  #@(local.set $function-object (call $native-checked-designator (local.get $function)))
  ;; A serviced checkpoint may have changed the header of an admitted operand.
  #@(if (global.get $thread-active)
    (then (call $thread-checkpoint) (drop (call $tag (local.get $a)))))
  #@(if (ref.test (ref $native-function) (local.get $function-object))
    (then (if (f64.eq (struct.get $obj $f
        (local.tee $native-function (ref.cast (ref $native-function) (local.get $function-object)))) (f64.const 3))
      (then ,(native-unary-apply-ready-wat)))))
  ;; Check the selected callable after the checkpoint. Unary structure
  ;; operations inspect the receiver's current class or sequence storage.
  #@(drop (block $other (result (ref null eq))
    (local.set $reader (br_on_cast_fail $other (ref null eq) (ref $direct-function) (local.get $function-object)))
    (drop (br_if $other (local.get $reader) (struct.get $obj $n (local.get $reader))))
    (drop (br_if $other (local.get $reader)
      (i32.ne (i32.and (struct.get $obj $tag (local.get $reader)) (i32.const 63)) (i32.const 8))))
    (if (i32.or (i32.eq (struct.get $direct-function $mode (local.get $reader)) (i32.const 20))
                (i32.le_u (i32.sub (struct.get $direct-function $mode (local.get $reader)) (i32.const 22)) (i32.const 1)))
      (then (return_call $fixed-structure-apply (local.get $reader) (local.get $a))))
    (drop (br_if $other (local.get $reader) (struct.get $direct-function $mode (local.get $reader))))
    (if (i32.eqz (ref.test (ref null i31) (struct.get $obj $c (local.get $reader))))
      (then (drop (call $tag (local.get $a)))))
    (local.set $a (call $structure-accessor-call (local.get $reader) (local.get $a) (ref.null eq)))
    (call $clear-values)
    (return (extern.convert_any (local.get $a)))))
  #@(local.set $id (call $native-builtin-id (local.get $function-object)))
  (native-generic-fast-call-wat 1 t '(local.get $function-object) '((local.get $a)))
  #@(if (i32.ne (local.get $id) (i32.const -1))
    (then (return_call $native-call1-leaf (local.get $function-object) (local.get $a) (local.get $id))))
  ;; The builtin leaves also observe the argument's current shape after the
  ;; checkpoint. Preserve this check for other function designators.
  #@(drop (call $tag (local.get $a)))
  #@(return_call $native-call1-fallback (local.get $function-object) (local.get $a) (local.get $id)))

(defun native-fixed-shape-query-wat (operations axis)
  (wat-symbol-branch '(local.get $id) operations
    (wat-fragment
      #@(block $shape-miss
        (br_if $shape-miss (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
        (br_if $shape-miss (i32.eqz (ref.eq (local.get $function-object)
          (array.get $objects (global.get $canonical-builtin-functions)
            (i32.shl (local.get $id) (i32.const 1))))))
        (br_if $shape-miss (i32.ne (call $native-builtin-id (local.get $function-object)) (local.get $id)))
        (local.set $size (call $array-shape-query (local.get $id) (local.get $a) ,axis (i32.const 0)))
        (br_if $shape-miss (i32.lt_s (local.get $size) (i32.const 0)))
        (call $clear-values)
        (return (extern.convert_any (call $int (local.get $size))))))))

(define-runtime-function $native-call1-leaf
    (($function-object :nullable-object) ($a :nullable-object) ($id i32)) (externref)
  (:locals ($tag i32) ($size i32))
  (native-fixed-shape-query-wat '(array-rank array-total-size) '(ref.null eq))
  #@(local.set $tag (call $tag (local.get $a)))
  (wat-symbol-case #@(local.get $id)
    ((symbol-name string)
      #@(if (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'symbol-name)))
                    (i32.or (ref.is_null (local.get $a)) (i32.eq (local.get $tag) (i32.const 6))))
        (then (return (extern.convert_any (call $symbol-name (local.get $a))))))
      #@(return (extern.convert_any (call $string-designator (local.get $a)))))
    (symbolp #@(return (extern.convert_any
      (call $bool (i32.or (ref.is_null (local.get $a)) (i32.eq (local.get $tag) (i32.const 6)))))))
    ((not null) #@(return (extern.convert_any (call $bool (ref.is_null (local.get $a))))))
    (identity #@(return (extern.convert_any (local.get $a))))
    ((car first)
      #@(if (i32.or (ref.is_null (local.get $a)) (i32.eq (local.get $tag) (i32.const 7)))
        (then (return (extern.convert_any (call $native-checked-value
          (extern.convert_any (call $car (local.get $a)))))))))
    ((cdr rest)
      #@(if (i32.or (ref.is_null (local.get $a)) (i32.eq (local.get $tag) (i32.const 7)))
        (then (return (extern.convert_any (call $native-checked-value
          (extern.convert_any (call $cdr (local.get $a)))))))))
    (consp #@(return (extern.convert_any (call $bool (i32.eq (local.get $tag) (i32.const 7))))))
    (atom #@(return (extern.convert_any (call $bool (i32.ne (local.get $tag) (i32.const 7))))))
    ((1+ 1-)
      #@(if (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 4))
        (then (return (extern.convert_any (call $number-step (local.get $a)
          (select (i32.const 1) (i32.const -1)
            (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '1+)))))))))))
  #@(return_call $native-call1-other (local.get $function-object) (local.get $a) (local.get $id) (local.get $tag)))

(define-runtime-function $native-call1-other
    (($function-object :nullable-object) ($a :nullable-object) ($id i32) ($tag i32)) (externref)
  (:locals ($direct-result :nullable-object) ($accessor i32))
  (native-fixed-vector-call-wat 1)
  (wat-symbol-case #@(local.get $id)
    (list #@(return (extern.convert_any (call $cons (local.get $a) (ref.null eq)))))
    (char-upcase #@(return (extern.convert_any
      (call $character-case-native (local.get $a) (i32.const 0)))))
    (char-downcase #@(return (extern.convert_any
      (call $character-case-native (local.get $a) (i32.const 1)))))
    (unicode-char-upcase #@(return (extern.convert_any
      (call $character-case-native (local.get $a) (i32.const 2)))))
    (unicode-char-downcase #@(return (extern.convert_any
      (call $character-case-native (local.get $a) (i32.const 3)))))
    (alphanumericp #@(return (extern.convert_any
      (call $character-property-apply (local.get $id) (local.get $a)))))
    ((listp stringp)
      #@(return (extern.convert_any (call $bool (call $simple-predicate-value (local.get $id) (local.get $a))))))
    (integerp #@(return (extern.convert_any (call $bool (i32.eq (local.get $tag) (i32.const 1))))))
    ((oddp evenp)
      ;; Dispatch on the saved builtin function object, rather than its current
      ;; global binding. The ordinary checked predicate handles all integers
      ;; and reports noninteger arguments before EVENP inverts its result.
      #@(return (extern.convert_any (call $bool (i32.xor
        (i32.eqz (ref.is_null (call $oddp-native (local.get $a))))
        (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'evenp))))))))
    (numberp #@(return (extern.convert_any (call $bool
      (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 4))))))
    (rationalp #@(return (extern.convert_any (call $bool
      (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 1))))))
    (realp #@(return (extern.convert_any (call $bool
      (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 3))))))
    (complexp #@(return (extern.convert_any (call $bool (i32.eq (local.get $tag) (i32.const 5))))))
    (abs
      ;; Validate before the shared magnitude helpers inspect numeric fields.
      ;; REAL-ABSOLUTE preserves the target's real type and signed-zero rules.
      #@(local.set $a (call $numeric-argument (local.get $a) (local.get $id) (i32.const 1) (i32.const 1)))
      #@(local.set $direct-result
        (if (result (ref eq)) (i32.eq (local.get $tag) (i32.const 5))
          (then (call $complex-absolute (ref.as_non_null (local.get $a)) (i32.const 0)))
          (else (call $real-absolute (ref.as_non_null (local.get $a))))))
      #@(call $clear-values)
      #@(return (extern.convert_any (local.get $direct-result))))
    (signum
      #@(local.set $direct-result (call $root-signum-native (local.get $a) (i32.const 1) (i32.const 0)))
      #@(call $clear-values)
      #@(return (extern.convert_any (local.get $direct-result))))
    ((floor ceiling truncate round)
      #@(if (i32.le_u (i32.sub (local.get $tag) (i32.const 1)) (i32.const 3))
        (then
          (call $native-rounding-primary-inline (extern.convert_any (local.get $a))
            (extern.convert_any (call $int (i32.const 1)))
            (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'floor))))
          (call $clear-values)
          (return))))
    (floatp #@(return (extern.convert_any (call $bool
      (i32.le_u (i32.sub (local.get $tag) (i32.const 3)) (i32.const 1))))))
    (length
      #@(if (call $vectorp-native (local.get $a))
        (then (return (extern.convert_any (call $int (call $array-sequence-length (local.get $a)))))))))
  #@(local.set $accessor (call $list-accessor-code (local.get $id)))
  #@(if (local.get $accessor)
    (then (return (extern.convert_any (call $list-accessor
      (local.get $a) (local.get $accessor) (i32.const 0) (ref.null eq))))))
  #@(return_call $native-call1-fallback (local.get $function-object) (local.get $a) (local.get $id)))

(define-runtime-function $native-call1-fallback
    (($function-object :nullable-object) ($a :nullable-object) ($id i32)) (externref)
  (:locals ($direct-result :nullable-object))
  (fixed-input-character-call-wat 1)
  (fixed-character-call-wat 1)
  (short-primitive-call-wat '(local.get $function-object) '(i32.const 1) '((local.get $a)) :primary)
  (fixed-object-query-wat '$function-object 1 :external)

  (native-symbol-fixed-call-wat 1 '(local.get $function-object))
  #@(return_call $native-primary-apply-external (local.get $function-object)
    ,(native-fixed-fallback-arguments-wat 1)))

;; A canonical builtin and two actual i31 values prove these operations exact.
;; Signed i31 addition fits i32; INT retains promotion beyond the i31 range.
;; Misses leave the ordinary checked dispatcher, including its poll, in place.
(defun native-small-number-call-wat ()
  (runtime-wat-sequence
    #@(block $small-miss (result (ref null eq))
      (br_if $small-miss (ref.null eq)
        (i32.and (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id '+)))
                 (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id '<)))))
      (local.set $small-left
        (br_on_cast_fail $small-miss (ref null eq) (ref i31) (local.get $a)))
      (local.set $small-right
        (br_on_cast_fail $small-miss (ref null eq) (ref i31) (local.get $b)))
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '+)))
        (then (return (extern.convert_any (call $int
          (i32.add (i31.get_s (local.get $small-left)) (i31.get_s (local.get $small-right)))))))
        (else (return (extern.convert_any (call $bool
          (i32.lt_s (i31.get_s (local.get $small-left)) (i31.get_s (local.get $small-right)))))))))
    #@(drop)))

(defun native-fixed-integer-bits-wat (arity)
  (wat-integer-branch '(local.get $id)
    (loop for (name) in *variadic-integer-bit-operations*
          for id = (runtime-symbol-id name)
          collect (if (= arity 2) id (- -2 id)))
    (runtime-wat-sequence
      #@(local.set $direct-result (call $fixed-scalar-integer-bits (local.get $function-object)
        ,(if (= arity 2) '(local.get $id) '(i32.sub (i32.const -2) (local.get $id)))
        ,@(if (= arity 2) '((local.get $a) (local.get $b) (ref.null eq))
              (list (native-object '(local.get $a)) '(local.get $array) '(local.get $subscript)))
        (i32.const ,(if (= arity 2) 0 1))))
      #@(if (i32.eqz (ref.is_null (local.get $direct-result)))
        (then (return (extern.convert_any (local.get $direct-result))))))))

(define-runtime-function $native-call2-dispatch
    (($function externref) ($left externref) ($right externref)) (externref)
  (:locals ($header (ref $obj)) ($id i32) ($small-left (ref i31)) ($small-right (ref i31)))
  (native-small-callback-wat)
  #@(return_call $native-call2-checked
    (call $native-checked-designator (local.get $function))
    (call $native-checked-value (local.get $left))
    (call $native-checked-value (local.get $right))))

;; A known standard operation identifies the field. For a held function
;; the live builtin ID selects the candidate and the canonical slot confirms
;; its identity. No callback may intervene between admission and the store.
(defun native-prepaid-cons-store-wat (id &optional function)
  (wat-fragment #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $a))))
    ,@(when function
        (list `(br_if $miss (i32.eqz (ref.eq ,function
                  (array.get $objects (global.get $canonical-builtin-functions)
                    (i32.shl ,id (i32.const 1))))))))
    ,(native-bounded-work-debit-wat '(i32.const 2))
    (return_call $native-cons-store ,id (ref.cast (ref $cons) (local.get $a)) (local.get $b)))))

(defun native-prepaid-integer-bits-wat (id left right &optional function)
  ;; The bounded ID permits the canonical slot lookup for held functions.
  ;; Bitwise operations on two i31s preserve sign extension. At arity two
  ;; the variadic operators finish in FIXED-SCALAR-INTEGER-BITS after CALL2.
  ;; Binary-only operators also enter APPLY. Leave both observations to
  ;; ordinary dispatch if service is possible.
  (let ((op `(i32.sub ,id (i32.const ,(runtime-symbol-id 'logand)))))
    (runtime-wat-sequence
      #@(block $miss
         (br_if $miss (i32.ge_u ,op (i32.const ,(length *binary-integer-bit-operations*))))
         (br_if $miss (global.get $debug-evaluating))
         ,@(when function
             (list `(br_if $miss (i32.eqz (ref.eq ,function
                      (array.get $objects (global.get $canonical-builtin-functions)
                        (i32.shl ,id (i32.const 1))))))))
         (br_if $miss (i32.eqz (i32.and (ref.test (ref i31) ,left)
                                        (ref.test (ref i31) ,right))))
         ,(native-bounded-work-debit-wat
           `(i32.add (i32.const 1) (i32.ge_u ,op (i32.const ,(length *variadic-integer-bit-operations*)))))
         (call $clear-values)
         (return (extern.convert_any (call $boole-i31
           ,(wat-integer-bit-operation op *binary-integer-bit-operations*)
           (ref.cast (ref i31) ,left)
           (ref.cast (ref i31) ,right)))))
      (native-bit-predicates-wat id left right function))))

;; Division can signal on zero and resets secondary values on success, so
;; it stays separate from the unconditional small callback operations.
;; NIL leaves both the entry checkpoint and arithmetic to ordinary dispatch.
(define-runtime-function $native-small-division
    (($a (ref i31)) ($b (ref i31))) (:nullable-object)
  (:locals ($q i32) ($r i32))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (i31.get_s (local.get $b))))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (call $clear-values)
    ;; TRUNCATE fits i32. INT handles the positive 2^30 result of -2^30 / -1.
    (call $rounding-i31 (i31.get_s (local.get $a)) (i31.get_s (local.get $b)) (i32.const 2))
    (local.set $r) (local.set $q)
    (if (i32.eqz (local.get $r)) (then (return (call $int (local.get $q)))))
    (return (call $scalar-ratio
      (i64.extend_i32_s (i31.get_s (local.get $a)))
      (i64.extend_i32_s (i31.get_s (local.get $b)))
      (i64.extend_i32_s (local.get $r)))))
  #@(ref.null eq))

;; The inline arithmetic probe needs the ID before polling. Refresh the
;; selected callable and operand shapes if a checkpoint intervenes.
(define-runtime-function $native-call2-checked
    (($function-object :nullable-object) ($a :nullable-object) ($b :nullable-object)) (externref)
  (:locals ($id i32) ($small-left (ref i31)) ($small-right (ref i31)))
  #@(local.set $id (call $native-builtin-id (local.get $function-object)))
  (native-small-number-call-wat)
  ;; A held operator also needs the current canonical callable.
  (wat-symbol-branch '(local.get $id) '(/)
    (wat-fragment #@(block $miss
      (br_if $miss (i32.eqz (ref.eq (local.get $function-object)
        (array.get $objects (global.get $canonical-builtin-functions)
          (i32.const ,(* 2 (runtime-symbol-id '/)))))))
      (br_if $miss (i32.eqz ,(wat-i31-pair-p '$a '$b)))
      (return (extern.convert_any (br_on_null $miss (call $native-small-division
        (ref.cast (ref i31) (local.get $a)) (ref.cast (ref i31) (local.get $b)))))))))
  (native-prepaid-integer-bits-wat '(local.get $id) '(local.get $a) '(local.get $b)
                                   '(local.get $function-object))
  (wat-symbol-branch '(local.get $id) '(rplaca rplacd)
    (native-prepaid-cons-store-wat '(local.get $id) '(local.get $function-object)))
  #@(if (global.get $thread-active)
    (then (call $thread-checkpoint)
      (local.set $id (call $native-builtin-id (local.get $function-object)))
      (drop (call $tag (local.get $a))) (drop (call $tag (local.get $b)))))
  #@(return_call $native-call2-ready
    (local.get $function-object) (local.get $a) (local.get $b) (local.get $id)))

(define-runtime-function $native-cons-store
    (($id i32) ($cell (ref $cons)) ($value :nullable-object)) (externref)
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'rplaca)))
    (then (struct.set $cons $car (local.get $cell) (local.get $value)))
    (else (struct.set $cons $cdr (local.get $cell) (local.get $value))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $cell)))

(define-runtime-function $fixed-cons-mutation
    (($function :nullable-object) ($id i32) ($cell (ref $cons)) ($value :nullable-object))
    (externref)
  (:locals ($result :nullable-object))
  ;; CALL2 already ran its checkpoint and selected plain APPLY0. Run the
  ;; application checkpoint before touching the cons, then authenticate
  ;; the captured builtin against the current runtime-owned entry.
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(if (i32.and
      (ref.eq (local.get $function)
        (array.get $objects (global.get $canonical-builtin-functions)
          (i32.shl (local.get $id) (i32.const 1))))
      (i32.eq (call $native-builtin-id (local.get $function)) (local.get $id)))
    (then (return_call $native-cons-store (local.get $id) (local.get $cell) (local.get $value))))
  ;; The checkpoint already ran under the same debugger policy as APPLY0.
  #@(local.set $result (call $apply0-ready (local.get $function)
    (call $cons2 (local.get $cell) (local.get $value) (ref.null eq))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

;; Fixed calls have already entered CALL2 or CALL3. A standard call owes
;; both observations. The standard caller has checked the exact operation.
(define-runtime-function $native-bit-header-result
    (($id i32) ($array :nullable-object) ($subscript :nullable-object)
     ($value :nullable-object) ($write i32) ($units i32)) (:nullable-object i32)
  (:locals ($header (ref $array)) ($extent i32) ($wide i64))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $array) (local.get $array))))
    (local.set $header (ref.cast (ref $array) (local.get $array)))
    (local.set $extent (call $array-rank1-header-dimension (local.get $header)))
    (br_if $miss (i32.lt_s (local.get $extent) (i32.const 0)))
    (br_if $miss (i32.and (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'sbit)))
      (i32.ne (struct.get $array $fill (local.get $header)) (i32.const -1))))
    ;; Leave bad values to the ordinary framed operation.
    (if (local.get $write)
      (then
        ,(wat-decode-scalar-integer '$value '$wide '$miss)
        (br_if $miss (i64.gt_u (local.get $wide) (i64.const 1)))))
    ,(wat-decode-scalar-integer '$subscript '$wide '$miss)
    (br_if $miss (i64.ge_u (local.get $wide) (i64.extend_i32_u (local.get $extent))))
    (return_call $native-ranked-element (local.get $id) (local.get $array)
      (i32.wrap_i64 (local.get $wide)) (local.get $extent) (local.get $value) (local.get $write) (local.get $units)))
  #@(ref.null eq) #@(i32.const 0))

(defun native-bit-header-wat (array index &optional value)
  (let ((write (if value 1 0)))
    (wat-fragment #@(block $miss
      (br_if $miss (i32.eqz (ref.eq (local.get $function-object)
        (array.get $objects (global.get $canonical-builtin-functions)
          (i32.add (i32.shl (local.get $id) (i32.const 1)) (i32.const ,write))))))
      (call $native-bit-header-result (local.get $id)
        ,array ,index ,(or value '(ref.null eq)) (i32.const ,write) (i32.const 1))
      (i32.eqz) (br_if $miss) (local.set $direct-result)
      (call $clear-values)
      (return (extern.convert_any (local.get $direct-result)))))))

(define-runtime-function $native-call2-ready
    (($function-object :nullable-object) ($a :nullable-object) ($b :nullable-object) ($id i32))
    (externref)
  (:locals ($direct-result :nullable-object) ($hit i32) ($at i32) ($bt i32) ($index i32) ($cmp i32)
           ($vector (ref $array)) ($size i32) ($mapping i32))
  (fixed-input-character-call-wat 2)
  (fixed-character-call-wat 2)
  (bounded-item-call-wat :held)
  (short-primitive-call-wat '(local.get $function-object) '(i32.const 2)
    '((local.get $a) (local.get $b)) :primary)
  #@(if (ref.test (ref $native-function) (local.get $function-object))
    (then (if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) (local.get $function-object))) (f64.const 4))
      (then ,(native-direct-call-wat 2 '(ref.cast (ref $native-function) (local.get $function-object))
               '((local.get $a) (local.get $b)))
        (return_call $native-primary-apply-external
        (local.get $function-object) (array.new_fixed $objects 2 (local.get $a) (local.get $b)))))))
  (native-generic-fast-call-wat 2 t '(local.get $function-object) '((local.get $a) (local.get $b)))
  (wat-symbol-branch '(local.get $id) '(write-sequence write-string write-line)
    (wat-fragment
      #@(if (i32.and (ref.test (ref $text-stream) (local.get $b))
                     (i32.eqz (global.get $debug-evaluating)))
        (then (if (ref.eq (local.get $function-object)
                    (array.get $objects (global.get $canonical-builtin-functions)
                      (i32.shl (local.get $id) (i32.const 1))))
          (then (return_call $fixed-stream-write (local.get $function-object)
            (local.get $id) (local.get $a) (local.get $b))))))))
  (native-fixed-shape-query-wat '(array-dimension) '(local.get $b))
  (wat-symbol-branch '(local.get $id) '(rplaca rplacd)
    (wat-fragment
      ;; Successful stores have no observable work inside the APPLY frame.
      ;; Leave type errors and debugger evaluation to the ordinary entry.
      #@(if (i32.and (ref.test (ref $cons) (local.get $a))
          (i32.and (i32.eqz (global.get $debug-evaluating))
            (ref.eq (local.get $function-object)
              (array.get $objects (global.get $canonical-builtin-functions)
                (i32.shl (local.get $id) (i32.const 1))))))
        (then (return_call $fixed-cons-mutation (local.get $function-object) (local.get $id)
          (ref.cast (ref $cons) (local.get $a)) (local.get $b))))))
  (wat-symbol-branch '(local.get $id) '(byte ldb ldb-test mask-field)
    (wat-fragment
      #@(if (i32.and (i32.eqz (global.get $debug-evaluating))
          (ref.eq (local.get $function-object)
            (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1)))))
        (then (return_call $fixed-byte-apply (local.get $function-object)
          (local.get $id) (local.get $a) (local.get $b))))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'eql)))
    (then (if ,(wat-i31-pair-p '$a '$b)
      (then (return (extern.convert_any (call $bool (ref.eq (local.get $a) (local.get $b)))))))))
  ;; Exact native workers need only checked Lisp values, not builtin tags.
  #@(local.set $at (call $tag (local.get $a)))
  #@(local.set $bt (call $tag (local.get $b)))
  (native-fixed-vector-call-wat 2)
  (wat-symbol-case #@(local.get $id)
    (eq #@(return (extern.convert_any (call $bool (ref.eq (local.get $a) (local.get $b))))))
    (eql #@(return (extern.convert_any (call $bool
      (if (result i32) (ref.eq (local.get $a) (local.get $b))
        (then (i32.const 1))
        (else (if (result i32) (i32.eq (local.get $at) (local.get $bt))
          (then (call $eql-same-tag (local.get $a) (local.get $b) (local.get $at)))
          (else (i32.const 0)))))))))
    (string= #@(return (extern.convert_any (call $bool (call $string-equal
      (call $string-contents (call $string-designator (local.get $a)))
      (call $string-contents (call $string-designator (local.get $b))))))))
    ((= /=)
      #@(if (i32.and (i32.le_u (i32.sub (local.get $at) (i32.const 1)) (i32.const 4))
                     (i32.le_u (i32.sub (local.get $bt) (i32.const 1)) (i32.const 4)))
        (then (return (extern.convert_any (call $bool
          (i32.xor (call $numeric-equal-tagged
            (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $at) (local.get $bt))
            (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '/=))))))))))
    (cons #@(return (extern.convert_any (call $cons (local.get $a) (local.get $b)))))
    (list #@(return (extern.convert_any
      (call $cons (local.get $a) (call $cons (local.get $b) (ref.null eq))))))
    ((vector-push vector-push-extend)
      ;; The common append needs no argument list or general APPLY dispatch.
      ;; Retain the full path for missing fill pointers and capacity growth.
      #@(if (ref.test (ref $array) (local.get $b))
        (then
          (local.set $vector (ref.cast (ref $array) (local.get $b)))
          (local.set $index (struct.get $array $fill (local.get $vector)))
          (if (i32.and (i32.ge_s (local.get $index) (i32.const 0))
                      (i32.lt_u (local.get $index) (call $array-length (local.get $b))))
            (then
              (drop (call $array-raw-element (local.get $b) (local.get $index) (local.get $a) (i32.const 1)))
              (struct.set $array $fill (local.get $vector) (i32.add (local.get $index) (i32.const 1)))
              (return (extern.convert_any (call $int (local.get $index)))))))))
    (gethash
      #@(if (i32.eq (local.get $bt) (i32.const 29))
        (then (return (extern.convert_any (call $checked-gethash-primary (local.get $a) (local.get $b)))))))
    ((bit sbit)
      #@(if (i32.eq (local.get $at) (i32.const 36))
        (then
          (local.set $index (call $vector-index-in-range (local.get $b) (call $packed-length (local.get $a))))
          (if (i32.ge_s (local.get $index) (i32.const 0))
            (then (return (extern.convert_any (call $array-packed-element (i32.const 2)
              (local.get $a) (local.get $index) (ref.null eq) (i32.const 0))))))))
      (native-bit-header-wat '(local.get $a) '(local.get $b)))
    ;; Ordinary headers alone do not prove a valid integer magnitude or
    ;; rational components. Check both numeric layouts after CALL2's poll,
    ;; as on the IEEE and packet paths, before entering unchecked arithmetic.
    ((+ - *)
      #@(if (i32.and (i32.le_u (i32.sub (local.get $at) (i32.const 1)) (i32.const 4))
                     (i32.le_u (i32.sub (local.get $bt) (i32.const 1)) (i32.const 4)))
        (then (return (extern.convert_any (call $op
          (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id '+)))
          (call $checked-numeric-layout (local.get $a) (i32.const 5))
          (call $checked-numeric-layout (local.get $b) (i32.const 5))))))))
    (/
      #@(if (i32.and (i32.le_u (i32.sub (local.get $at) (i32.const 1)) (i32.const 4))
                     (i32.le_u (i32.sub (local.get $bt) (i32.const 1)) (i32.const 4)))
        (then
          (local.set $direct-result (call $op (i32.const 3)
            (call $checked-numeric-layout (local.get $a) (i32.const 5))
            (call $checked-numeric-layout (local.get $b) (i32.const 5))))
          (call $clear-values)
          (return (extern.convert_any (local.get $direct-result))))))
    ((floor ceiling truncate round)
      ;; This ABI consumes only the primary value. Reuse the ordinary exact
      ;; rounding operation, avoiding APPLY's argument and second-value packets.
      ;; Complex/non-number inputs retain the checked general call path.
      #@(if (i32.and (i32.le_u (i32.sub (local.get $at) (i32.const 1)) (i32.const 3))
                     (i32.le_u (i32.sub (local.get $bt) (i32.const 1)) (i32.const 3)))
        (then
          (call $native-rounding-primary-inline
            (extern.convert_any (local.get $a)) (extern.convert_any (local.get $b))
            (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'floor))))
          (call $clear-values)
          (return))))
    ((< > <= >=)
      #@(if (i32.and (i32.le_u (i32.sub (local.get $at) (i32.const 1)) (i32.const 3))
                     (i32.le_u (i32.sub (local.get $bt) (i32.const 1)) (i32.const 3)))
        (then
          (local.set $cmp (call $compare-reals-tagged
            (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $at) (local.get $bt)))
          (return (extern.convert_any (call $bool
            (if (result i32) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '<)))
              (then (i32.lt_s (local.get $cmp) (i32.const 0)))
              (else (if (result i32) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '>)))
                (then (i32.gt_s (local.get $cmp) (i32.const 0)))
                (else (if (result i32) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '<=)))
                  (then (i32.le_s (local.get $cmp) (i32.const 0)))
                  (else (i32.ge_s (local.get $cmp) (i32.const 0))))))))))))))
    ((aref svref)
      #@(local.set $index (call $simple-vector-slot-index (local.get $a) (local.get $b)))
      #@(if (i32.ge_s (local.get $index) (i32.const 0))
        (then (return (extern.convert_any (call $checked-vector-value
          (array.get $vector (ref.cast (ref $vector) (local.get $a)) (local.get $index)))))))))
  #@(if (ref.test (ref $direct-function) (local.get $function-object))
    (then (if (i32.eq (struct.get $direct-function $mode
        (ref.cast (ref $direct-function) (local.get $function-object))) (i32.const 1))
      (then (return (extern.convert_any (call $structure-accessor-call
        (ref.cast (ref $direct-function) (local.get $function-object)) (local.get $b) (local.get $a))))))))
  ;; Specialized rank-one arrays retain their live dimension and backing.
  ;; SVREF's SIMPLE-VECTOR contract stays on its ordinary path.
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
    (then
      (local.set $direct-result (call $array-rank1-integer-element
        (local.get $a) (local.get $b) (ref.null eq) (i32.const 0)))
      (if (i32.eqz (ref.is_null (local.get $direct-result)))
        (then (call $clear-values) (return (extern.convert_any (local.get $direct-result)))))
      (local.set $index (call $array-rank1-index (local.get $a) (local.get $b)))
      (if (i32.ge_s (local.get $index) (i32.const 0))
        (then
          (local.set $direct-result (call $array-raw-element (local.get $a)
            (local.get $index) (ref.null eq) (i32.const 0)))
          (call $clear-values)
          (return (extern.convert_any (local.get $direct-result)))))))

  (native-fixed-integer-bits-wat 2)
  (fixed-structure-call-wat '(local.get $function-object) '(i32.const 2) 1 :primary)
  (native-symbol-fixed-call-wat 2 '(local.get $function-object))
  (native-fixed-list-map-wat :primary)
  #@(return_call $native-primary-apply-external (local.get $function-object)
    ,(native-fixed-fallback-arguments-wat 2)))

(define-runtime-function $fixed-deposit-apply
    (($function :nullable-object) ($id i32)
     ($new :nullable-object) ($spec :nullable-object) ($base :nullable-object)) (externref)
  (:locals ($result :nullable-object))
  ;; CALL3 has completed its entry checkpoint and selected ordinary APPLY.
  ;; APPLY0's checkpoint precedes the live bytespec reads and any fast result.
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(if (i32.and (i32.eqz (global.get $debug-evaluating))
      (i32.and (ref.eq (local.get $function)
        (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))
        (i32.eq (call $native-builtin-id (local.get $function)) (local.get $id))))
    (then
      (local.set $result (call $try-deposit-scalar (local.get $new) (local.get $spec)
        (local.get $base) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'deposit-field)))))))
  #@(if (ref.is_null (local.get $result))
    (then (local.set $result (call $apply0-ready (local.get $function)
      (call $cons (local.get $new) (call $cons2 (local.get $spec) (local.get $base) (ref.null eq)))))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

;; Accept either a successful coordinate probe or the proven false result
;; of ARRAY-IN-BOUNDS-P. No callback may intervene before the actual access.
(define-runtime-function $native-ranked-element
    (($id i32) ($array (ref null any)) ($index i32) ($extent i32)
     ($value (ref null any)) ($write i32) ($units i32)) (:nullable-object i32)
  (:locals ($header (ref $array)) ($flags i32) ($kind i32) ($storage :nullable-object)
           ($offset i32) ($capacity i32))
  #@(block $miss
    (block $query
      (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-in-bounds-p)))
        (then (br_if $miss (i32.and (i32.lt_s (local.get $index) (i32.const 0))
                              (i32.ne (local.get $index) (i32.const -2))))
          (br $query)))
      (br_if $miss (i32.lt_s (local.get $index) (i32.const 0)))
      (br_if $query (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-row-major-index))))
      (if (local.get $write)
        (then (br_if $miss (i32.eqz (call $lisp-value-p (local.get $value))))))
      (local.set $header (ref.cast (ref $array) (local.get $array)))
      ,(array-header-backing-wat)
      (if (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
        (then
          (br_if $miss (i32.ne (local.get $kind) (i32.const 2)))
          ;; Callers have excluded fill pointers for SBIT. Check both flags
          ;; here, since an adjustable or displaced array can have offset zero.
          (br_if $miss (i32.and (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'sbit)))
            (i32.ne (i32.and (local.get $flags) (i32.const 12)) (i32.const 0))))))
      ,(native-bounded-work-debit-wat '(local.get $units))
      (return (call $array-storage-element (local.get $kind) (local.get $storage) (local.get $index)
        (ref.cast (ref null eq) (local.get $value)) (local.get $write)) (i32.const 1)))
    ,(native-bounded-work-debit-wat '(local.get $units))
    (return (if (result (ref null eq)) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'array-in-bounds-p)))
      (then (call $bool (i32.ge_s (local.get $index) (i32.const 0))))
      (else (call $int (local.get $index)))) (i32.const 1)))
  #@(ref.null eq) #@(i32.const 0))

(define-runtime-function $native-fixed-array-result
    (($id i32) ($array :nullable-object) ($i :nullable-object) ($j :nullable-object) ($k :nullable-object)
     ($rank i32) ($value :nullable-object) ($write i32)) (:nullable-object i32)
  #@(if (global.get $debug-evaluating) (then (return (ref.null eq) (i32.const 0))))
  #@(local.get $id) #@(local.get $array)
  #@(call $array-fixed-position (local.get $array) (local.get $i) (local.get $j) (local.get $k) (local.get $rank))
  #@(local.get $value) #@(local.get $write) #@(i32.const 1)
  #@(return_call $native-ranked-element))

(define-runtime-function $native-ranked-coordinate-p (($index (ref null any))) (i32)
  ;; The boxed integer tag satisfies Lisp-value admission. The position
  ;; worker still validates the sign and digit fields before using its payload.
  #@(if (ref.test (ref i31) (local.get $index)) (then (return (i32.const 1))))
  #@(if (i32.eqz (ref.test (ref $fixnum) (local.get $index))) (then (return (i32.const 0))))
  #@(i32.eq (i32.and (struct.get $obj $tag (ref.cast (ref $fixnum) (local.get $index))) (i32.const 63))
    (i32.const 1)))

(define-runtime-function $native-ranked-arguments-p
    (($array (ref null any)) ($i (ref null any)) ($j (ref null any))
     ($k (ref null any)) ($value (ref null any))) (i32)
  ;; For a two-axis operation K is the immediate zero. Readers supply NIL as
  ;; VALUE. A positive result admits every raw operand as a Lisp value, without
  ;; consulting dimensions or backing before the operation's entry checkpoint.
  #@(if (i32.eqz (ref.test (ref $array) (local.get $array))) (then (return (i32.const 0))))
  #@(if (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $array) (local.get $array))) (i32.const 63))
      (i32.const 35)) (then (return (i32.const 0))))
  #@(if (i32.eqz (i32.and (call $native-ranked-coordinate-p (local.get $i))
        (i32.and (call $native-ranked-coordinate-p (local.get $j)) (call $native-ranked-coordinate-p (local.get $k)))))
    (then (return (i32.const 0))))
  #@(if (ref.test (ref null i31) (local.get $value)) (then (return (i32.const 1))))
  #@(call $lisp-value-p (local.get $value)))

(define-runtime-function $native-function-header-code (($function (ref null any))) (i32)
  ;; Only read the builtin dispatch field of a physically valid function
  ;; header. Zero leaves other callables and malformed values to normal ingress.
  #@(if (ref.test (ref $obj) (local.get $function))
    (then (if (i32.eq (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $function)))
        (i32.const 63)) (i32.const 8))
      (then (return (struct.get $obj $n (ref.cast (ref $obj) (local.get $function))))))))
  #@(i32.const 0))

(defun native-fixed-array-return-wat (id rank write)
  (let* ((operands (if write '($b $c $d) '($a $b $c $d)))
         (args (mapcar (lambda (name) (native-object `(local.get ,name))) operands)))
    (runtime-wat-sequence
      #@(block $rank-hit (result (ref null eq))
        (call $native-fixed-array-result ,id ,@(subseq args 0 3)
          ,(if (= rank 3) (fourth args) '(ref.null eq)) (i32.const ,rank)
          ,(if write (native-object '(local.get $a)) '(ref.null eq)) (i32.const ,(if write 1 0)))
        (br_if $rank-hit)
        (drop) (br $miss))
      #@(local.set $direct-result)
      #@(call $clear-values)
      #@(return (extern.convert_any (local.get $direct-result))))))

(defun native-fixed-array-call-wat (rank write)
  ;; CALL3 transforms ordinary IDs. CALL4 receives reader or setter IDs directly.
  (let* ((negative (or write (= rank 2)))
         (id (if negative '(i32.sub (i32.const -2) (local.get $id)) '(local.get $id))))
    (wat-integer-branch '(local.get $id)
      (mapcar (lambda (name) (let ((id (runtime-symbol-id name))) (if negative (- -2 id) id)))
              (fixed-array-operations write))
      (wat-fragment #@(block $miss
        (br_if $miss (i32.eqz (ref.eq (local.get $function-object)
          (array.get $objects (global.get $canonical-builtin-functions)
            (i32.add (i32.shl ,id (i32.const 1)) (i32.const ,(if write 1 0)))))))
        ,(native-fixed-array-return-wat id rank write))))))

(defun native-ranked-ingress-wat (rank write standard)
  ;; Array setters are held callables, outside the standard SETF function names.
  (assert (not (and standard write)))
  (let* ((names (subseq '($a $b $c $d) 0 (+ rank (if write 2 1))))
         (args (loop for name in names collect `(any.convert_extern (local.get ,name))))
         (coords (if write (rest args) args))
         (slot `(i32.add (i32.shl (local.get $id) (i32.const 1)) (i32.const ,(if write 1 0)))))
    (wat-integer-branch '(local.get $code) (fixed-array-codes write)
      (wat-fragment #@(block $miss
        (br_if $miss (global.get $debug-evaluating))
        (local.set $id (i32.sub ,(if write '(i32.const -1) '(local.get $code))
                                ,(if write '(local.get $code) '(i32.const 1))))
        ,(if standard
           (runtime-wat-sequence
             #@(local.set $bindings (struct.get $symbol-index $dense
               (global.get $standard-function-bindings)))
             (native-canonical-binding-identity-wat '(local.get $id) slot)
             #@(br_if $miss (i32.ne (call $native-function-header-code (local.get $binding)) (local.get $code))))
           (wat-fragment #@(br_if $miss (i32.eqz (ref.eq ,(native-object '(local.get $function))
               (array.get $objects (global.get $canonical-builtin-functions) ,slot))))))
        ;; A standard call owes both CALL and APPLY checkpoints. Held
        ;; dispatch has already entered CALL. On a miss, ordinary dispatch
        ;; handles all remaining checkpoints and observes the layout again.
        (block $hit (result (ref null eq))
          (local.get $id) ,(first coords)
          (call $array-position-probe ,@(subseq coords 0 3)
            ,(or (fourth coords) '(ref.null eq)) (i32.const ,rank))
          ,(if write (first args) '(ref.null eq))
          (i32.const ,(if write 1 0)) (i32.const ,(if standard 2 1))
          (call $native-ranked-element)
          (br_if $hit)
          (drop) (br $miss))
        (local.set $direct-result)
        (call $clear-values)
        (return (extern.convert_any (local.get $direct-result))))))))

(define-runtime-function $native-call3-dispatch
    (($function externref) ($a externref) ($b externref) ($c externref)) (externref)
  (:locals ($integer-result :nullable-object) ($id i32) ($code i32) ($direct-result :nullable-object) ($function-object :nullable-object))
  #@(local.set $code (call $native-function-header-code (any.convert_extern (local.get $function))))
  (native-short-integer-call-wat '($a $b $c) :dispatch :primary 1)
  (native-ranked-ingress-wat 2 nil nil)
  #@(local.set $function-object (call $native-checked-designator (local.get $function)))
  #@(drop (call $native-checked-value (local.get $a)))
  #@(drop (call $native-checked-value (local.get $b)))
  #@(drop (call $native-checked-value (local.get $c)))
  #@(return_call $native-call3-ready (local.get $function-object)
    (local.get $function) (local.get $a) (local.get $b) (local.get $c)))

(defun native-prefixed-apply-wat (arity)
  (let ((tail (if (= arity 3) '$c '$d)))
    (wat-fragment #@(block $miss
      (br_if $miss (i32.ne (local.get $id) (i32.const ,(if (= arity 3) (- -2 (runtime-symbol-id 'apply))
                                                             (runtime-symbol-id 'apply)))))
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (ref.eq (local.get $function-object) (array.get $objects
        (global.get $canonical-builtin-functions) (i32.const ,(* 2 (runtime-symbol-id 'apply)))))))
      (br_if $miss (i32.eqz (call $native-short-apply-tail-p ,(native-object `(local.get ,tail)))))
      ,(native-bounded-work-debit-wat '(i32.const 1))
      (return_call $native-prefixed-apply-ready (local.get $function-object)
        ,(native-object '(local.get $a)) ,(native-object '(local.get $b))
        ,(if (= arity 3) '(ref.null eq) (native-object '(local.get $c)))
        ,(native-object `(local.get ,tail)) (i32.const ,(- arity 3)))))))

(define-runtime-function $native-call3-ready
    (($function-object :nullable-object) ($function externref) ($a externref) ($b externref) ($c externref))
    (externref)
  (:locals ($direct-result :nullable-object) ($hit i32) ($id i32) ($index i32)
           ($array :nullable-object) ($subscript :nullable-object))
  #@(local.set $id (i32.sub (i32.const -2)
    (call $native-builtin-id (local.get $function-object))))
  (fixed-structure-call-wat '(local.get $function-object) '(i32.const 3) 1 :primary)
  (fixed-input-character-call-wat 3)
  (fixed-character-call-wat 3)
  (short-primitive-call-wat '(local.get $function-object) '(i32.const 3)
    (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c)) :primary :reversed-id t)
  (native-numeric-packet-call-wat 3)
  (native-prefixed-apply-wat 3)
  (native-fixed-array-call-wat 2 nil)
  (wat-integer-branch '(local.get $id)
    (mapcar (lambda (name) (- -2 (runtime-symbol-id name))) '(dpb deposit-field))
    (runtime-wat-sequence
      #@(if (i32.and (i32.eqz (global.get $debug-evaluating))
          (ref.eq (local.get $function-object) (array.get $objects
            (global.get $canonical-builtin-functions)
            (i32.shl (i32.sub (i32.const -2) (local.get $id)) (i32.const 1)))))
        (then (return_call $fixed-deposit-apply (local.get $function-object)
          (i32.sub (i32.const -2) (local.get $id))
          ,(native-object '(local.get $a)) ,(native-object '(local.get $b)) ,(native-object '(local.get $c)))))))
  #@(if (ref.test (ref $native-function) ,(native-object '(local.get $function)))
    (then (if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) ,(native-object '(local.get $function)))) (f64.const 5))
      (then ,(native-direct-call-wat 3)
        (return_call $native-primary-apply-external
        ,(native-object '(local.get $function)) (array.new_fixed $objects 3
          ,(native-object '(local.get $a)) ,(native-object '(local.get $b)) ,(native-object '(local.get $c))))))))
  (native-generic-fast-call-wat 3 t '(local.get $function-object)
    (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c)))
  (native-fixed-vector-call-wat 3)
  #@(if (i32.eq (local.get $id) (i32.const ,(- -2 (runtime-symbol-id 'list))))
    (then (return (extern.convert_any
      (call $cons ,(native-object '(local.get $a)) (call $cons ,(native-object '(local.get $b))
        (call $cons ,(native-object '(local.get $c)) (ref.null eq))))))))
  ;; All raw operands were admitted before any fixed worker or builtin path.
  #@(local.set $array ,(native-object '(local.get $b)))
  #@(local.set $subscript ,(native-object '(local.get $c)))
  (wat-symbol-case #@(local.get $id)
    ((bit sbit)
      #@(if (i32.eq (call $tag (local.get $array)) (i32.const 36))
        (then
          (local.set $index (call $vector-index-in-range (local.get $subscript) (call $packed-length (local.get $array))))
          (if (i32.ge_s (local.get $index) (i32.const 0))
            (then (return (extern.convert_any (call $array-packed-element (i32.const 2)
              (local.get $array) (local.get $index) ,(native-object '(local.get $a)) (i32.const 1))))))))
      (native-bit-header-wat '(local.get $array) '(local.get $subscript) (native-object '(local.get $a))))
    ((aref svref row-major-aref)
      #@(local.set $index (call $simple-vector-slot-index (local.get $array) (local.get $subscript)))
      #@(if (i32.ge_s (local.get $index) (i32.const 0))
        (then (array.set $vector (ref.cast (ref $vector) (local.get $array)) (local.get $index)
                ,(native-object '(local.get $a)))
              (return (local.get $a))))))
  #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
    (then
      (local.set $direct-result (call $array-rank1-integer-element
        (local.get $array) (local.get $subscript) ,(native-object '(local.get $a)) (i32.const 1)))
      (if (i32.eqz (ref.is_null (local.get $direct-result)))
        (then (call $clear-values) (return (local.get $a))))
      (local.set $index (call $array-rank1-index (local.get $array) (local.get $subscript)))
      (if (i32.ge_s (local.get $index) (i32.const 0))
        (then
          (drop (call $array-raw-element (local.get $array) (local.get $index)
            ,(native-object '(local.get $a)) (i32.const 1)))
          (call $clear-values)
          (return (local.get $a))))))

  (native-fixed-integer-bits-wat 3)
  (native-symbol-fixed-call-wat 3)
  #@(return_call $native-primary-apply-external ,(native-object '(local.get $function))
    ,(native-fixed-fallback-arguments-wat 3)))

(define-runtime-function $native-call4-dispatch
    (($function externref) ($a externref) ($b externref) ($c externref) ($d externref)) (externref)
  (:locals ($integer-result :nullable-object) ($id i32) ($code i32) ($direct-result :nullable-object) ($function-object :nullable-object))
  #@(local.set $code (call $native-function-header-code (any.convert_extern (local.get $function))))
  (native-short-integer-call-wat '($a $b $c $d) :dispatch :primary 1)
  (native-ranked-ingress-wat 3 nil nil)
  (native-ranked-ingress-wat 2 t nil)
  #@(local.set $function-object (call $native-checked-designator (local.get $function)))
  #@(drop (call $native-checked-value (local.get $a)))
  #@(drop (call $native-checked-value (local.get $b)))
  #@(drop (call $native-checked-value (local.get $c)))
  #@(drop (call $native-checked-value (local.get $d)))
  #@(return_call $native-call4-ready (local.get $function-object)
    (local.get $function) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))

(define-runtime-function $native-call4-ready
    (($function-object :nullable-object) ($function externref) ($a externref) ($b externref)
     ($c externref) ($d externref)) (externref)
  (:locals ($direct-result :nullable-object) ($id i32))
  #@(local.set $id (call $native-builtin-id (local.get $function-object)))
  (fixed-structure-call-wat '(local.get $function-object) '(i32.const 4) 1 :primary)
  (fixed-input-character-call-wat 4)
  (short-primitive-call-wat '(local.get $function-object) '(i32.const 4)
    (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c $d)) :primary)
  (native-numeric-packet-call-wat 4)
  (native-prefixed-apply-wat 4)
  (native-fixed-array-call-wat 2 t)
  (native-fixed-array-call-wat 3 nil)
  #@(if (ref.test (ref $native-function) ,(native-object '(local.get $function)))
    (then (if (f64.eq (struct.get $obj $f (ref.cast (ref $obj) ,(native-object '(local.get $function)))) (f64.const 6))
      (then ,(native-direct-call-wat 4)
        (return_call $native-primary-apply-external
        ,(native-object '(local.get $function)) (array.new_fixed $objects 4
          ,(native-object '(local.get $a)) ,(native-object '(local.get $b))
          ,(native-object '(local.get $c)) ,(native-object '(local.get $d))))))))
  (native-generic-fast-call-wat 4 t '(local.get $function-object)
    (mapcar (lambda (name) (native-object `(local.get ,name))) '($a $b $c $d)))
  (native-fixed-vector-call-wat 4)
  #@(if (i32.eq (local.get $id)
                 (i32.const ,(runtime-symbol-id 'list)))
    (then (return (extern.convert_any
      (call $cons ,(native-object '(local.get $a)) (call $cons ,(native-object '(local.get $b))
        (call $cons ,(native-object '(local.get $c)) (call $cons ,(native-object '(local.get $d)) (ref.null eq)))))))))

  (native-symbol-fixed-call-wat 4)
  #@(return_call $native-primary-apply-external ,(native-object '(local.get $function))
    ,(native-fixed-fallback-arguments-wat 4)))

;; Fixed primary-value calls use exact standard identities independently of
;; inline expansion. The retained helpers are also suitable for NOTINLINE.
;; Lookup uses implementation-owned installed entries, so Lisp functions and
;; live generic protocols keep the same checked invocation paths as builtins.
(define-runtime-function $native-standard-call0 (($code i32)) (externref)
  (:export-raw "native-standard-call0")
  #@(return_call $native-call0
    (extern.convert_any (call $standard-function-code (local.get $code)))))

(define-runtime-function $native-standard-call1 (($code i32) ($value externref)) (externref)
  (:export-raw "native-standard-call1")
  (:locals ($function :nullable-object) ($a :nullable-object) ($id i32) ($result :nullable-object))
  ;; Actual scalar storage proves this checked successor/predecessor path.
  ;; The shared worker promotes at both immediate and signed-i64 endpoints.
  #@(if (i32.and
      (i32.or
        (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id '1+))))
        (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id '1-)))))
      (i32.or (ref.test (ref i31) (any.convert_extern (local.get $value)))
        (ref.test (ref $fixnum) (any.convert_extern (local.get $value)))))
    (then
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (return (extern.convert_any (call $number-step
        (ref.cast (ref eq) (any.convert_extern (local.get $value)))
        (select (i32.const 1) (i32.const -1)
          (i32.eq (local.get $code) (i32.const ,(1+ (runtime-symbol-id '1+))))))))))
  (fixed-input-character-call-wat 1 :standard)
  #@(local.set $function (call $standard-function-code (local.get $code)))
  #@(local.set $a (call $native-checked-value (local.get $value)))
  #@(local.set $id (i32.sub (local.get $code) (i32.const 1)))
  (fixed-character-call-wat 1 :standard)
  (fixed-object-query-wat '$function 2 :standard)
  ;; These operations have no signaling/callback path after ingress checks.
  ;; Shared semantic workers cover the other fixed operations without copies
  ;; of their checks, allocation loops or arbitrary-precision arithmetic.
  #@(block $ordinary
    (block $done
      ,(wat-symbol-case #@(local.get $id)
        (identity #@(local.set $result (local.get $a)) #@(br $done))
        (functionp #@(local.set $result (call $bool
          (i32.eq (call $tag (local.get $a)) (i32.const 8)))) #@(br $done))
        ((atom listp numberp) #@(local.set $result (call $bool
          (call $simple-predicate-value (local.get $id) (local.get $a)))) #@(br $done)))
      (br $ordinary))
    (if (global.get $thread-active) (then (call $thread-checkpoint)))
    (call $clear-values)
    (return (extern.convert_any (local.get $result))))
  #@(return_call $native-call1 (extern.convert_any (local.get $function)) (local.get $value)))

(define-runtime-function $native-i31-bit-mask
    (($value externref) ($mask i32) ($zero i32)) (externref i32)
  (:export-raw "native-i31-bit-mask")
  ;; On a miss the caller enters the original operation with untouched
  ;; arguments, debugger state, checkpoints and multiple-value registers.
  #@(if (i32.and (i32.eqz (i32.or (global.get $thread-active) (global.get $debug-evaluating)))
                 (ref.test (ref i31) (any.convert_extern (local.get $value))))
    (then
      (call $clear-values)
      (return (extern.convert_any (ref.i31 (i32.xor (local.get $zero)
        (i32.and (local.get $mask) (i31.get_s (ref.cast (ref i31)
          (any.convert_extern (local.get $value)))))))) (i32.const 1))))
  #@(ref.null extern)
  #@(i32.const 0))

(define-runtime-function $native-typep-integer-range
    (($mode i32) ($value externref) ($type externref) ($low i64) ($span i64)) (externref)
  (:export-raw "native-typep-integer-range")
  (:locals ($object :nullable-object) ($number i64))
  ;; MODE bit 0 retains the original arity. Bit 2 marks an empty scalar
  ;; interval. LOW and SPAN describe only a Boolean calculation on actual
  ;; checked scalar bits. Neither input authenticates a runtime object.
  (wat-fail-when #@(i32.ne (i32.and (local.get $mode) (i32.const -6)) (i32.const 2)) :malformed-form)
  #@(block $ordinary
    (local.set $object (call $native-checked-value (local.get $value)))
    (drop (call $native-checked-value (local.get $type)))
    (block $bad-layout
      ,(wat-decode-scalar-integer '$object '$number '$bad-layout)
      (br_if $ordinary (global.get $debug-evaluating))
      ;; Both checked arities visit fixed CALL and APPLY0 once. Only commit
      ;; when neither can service work. The snapshot cannot cross a callback.
      (block $miss
        ,(native-bounded-work-debit-wat '(i32.const 2))
        (call $clear-values)
        (return (extern.convert_any (call $bool
          (i32.and (i32.lt_u (local.get $mode) (i32.const 4))
                   (i64.le_u (i64.sub (local.get $number) (local.get $low)) (local.get $span)))))))
      (br $ordinary))
    ;; Distinguish ordinary bignums from malformed boxed signs, private
    ;; storage or badly formed digits before the generic numeric operation.
    (call $check-integer-layout (local.get $object) (i32.const 1)))
  #@(if (i32.and (local.get $mode) (i32.const 1))
    (then (return_call $native-standard-call3 (i32.const ,(1+ (runtime-symbol-id 'typep)))
      (local.get $value) (local.get $type) (ref.null extern))))
  #@(return_call $native-standard-call2 (i32.const ,(1+ (runtime-symbol-id 'typep)))
    (local.get $value) (local.get $type)))

(defun native-standard-small-binary-wat ()
  ;; Both entry points have checked a pair of physical immediates. None of
  ;; these fixed operations can enter APPLY or change dispatch after CALL2.
  (let ((a '(ref.cast (ref i31) (any.convert_extern (local.get $left))))
        (b '(ref.cast (ref i31) (any.convert_extern (local.get $right)))))
    (runtime-wat-sequence
      (wat-integer-branch '(local.get $code)
        (loop for (name) in *native-small-binary-operations* collect (1+ (runtime-symbol-id name)))
        (runtime-wat-sequence
          #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
          #@(return (extern.convert_any (call $native-small-binary
            (i32.sub (local.get $code) (i32.const 1)) (i31.get_s ,a) (i31.get_s ,b))))))
      (wat-integer-branch '(local.get $code) (list (1+ (runtime-symbol-id '/)))
        (wat-fragment #@(block $miss
          (return (extern.convert_any (br_on_null $miss (call $native-small-division ,a ,b))))))))))

(define-runtime-function $native-standard-call2
    (($code i32) ($left externref) ($right externref)) (externref)
  (:export-raw "native-standard-call2")
  (:locals ($a :nullable-object) ($b :nullable-object) ($same i32) ($direct-result :nullable-object)
           ($binding :nullable-object))
  ;; SLOT-VALUE is a standard function. Its SETF place uses a separately
  ;; resolved function and has no negative standard function code.
  #@(block $miss
    (br_if $miss (i32.ne (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'slot-value)))))
    (local.set $binding (array.get $objects (struct.get $symbol-index $dense (global.get $standard-function-bindings))
      (i32.const ,(runtime-symbol-id 'slot-value))))
    ,(native-slot-entry-wat '($left $right) '(local.get $binding)))
  (native-prepaid-integer-bits-wat '(i32.sub (local.get $code) (i32.const 1))
                                   '(any.convert_extern (local.get $left))
                                   '(any.convert_extern (local.get $right)))
  #@(if ,(wat-i31-pair-p '$left '$right t)
    (then ,(native-standard-small-binary-wat)))
  ;; Standard BIT and SBIT select the same checked packed read as inline
  ;; SBIT. Commit only when the CALL2 observation cannot run a callback.
  ;; A live header also owes APPLY. Leave every miss to ordinary dispatch.
  (wat-integer-branch '(local.get $code)
    (loop for name in '(bit sbit) collect (1+ (runtime-symbol-id name)))
    (wat-fragment #@(block $miss
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $left)))))
      (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $right)))))
      (local.set $a ,(native-object '(local.get $left)))
      (local.set $b ,(native-object '(local.get $right)))
      (if (ref.test (ref $array) (local.get $a))
        (then
          (call $native-bit-header-result (i32.sub (local.get $code) (i32.const 1))
            (local.get $a) (local.get $b) (ref.null eq) (i32.const 0) (i32.const 2))
          (i32.eqz) (br_if $miss) (local.set $direct-result))
        (else
          (local.set $direct-result (call $packed-bit-ref (local.get $a) (local.get $b)))
          (br_if $miss (ref.is_null (local.get $direct-result)))
          ,(native-bounded-work-debit-wat '(i32.const 1))))
      (call $clear-values)
      (return (extern.convert_any (local.get $direct-result))))))
  (fixed-input-character-call-wat 2 :standard)
  #@(local.set $a (call $native-checked-value (local.get $left)))
  #@(local.set $b (call $native-checked-value (local.get $right)))
  (fixed-character-call-wat 2 :standard)
  (bounded-item-call-wat :standard)
  (wat-integer-branch '(local.get $code)
    (loop for name in '(rplaca rplacd) collect (1+ (runtime-symbol-id name)))
    (native-prepaid-cons-store-wat '(i32.sub (local.get $code) (i32.const 1))))
  ;; Both structural predicates accept identity. Distinct immediates are
  ;; distinct integers, while a boxed integer can equal an immediate one.
  ;; Commit only when neither the CALL2 nor the APPLY checkpoint can service
  ;; work. Otherwise ordinary dispatch owns both observations and the frame.
  (wat-integer-branch '(local.get $code)
    (loop for name in '(equal equalp) collect (1+ (runtime-symbol-id name)))
    (wat-fragment #@(block $miss
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (i32.or
        (local.tee $same (ref.eq (local.get $a) (local.get $b))) ,(wat-i31-pair-p '$a '$b))))
      ,(native-bounded-work-debit-wat '(i32.const 2))
      (call $clear-values)
      (return (extern.convert_any (call $bool (local.get $same)))))))
  ;; Lookup validates the signed identity. The selected slot still needs
  ;; the same Lisp-value shape check as a raw callable argument.
  #@(return_call $native-call2-checked
    (call $native-checked-designator (extern.convert_any (call $standard-function-code (local.get $code))))
    (local.get $a) (local.get $b)))

;; The first two integers still need exact arithmetic. Once a float is
;; present, coerce immediate partners before combining and widen a rounded
;; prefix only when the next operand requires it. A packet transfers its
;; real prefix to the complex worker at the first unrecognized operand.
(defun native-ieee-float-step-wat (&optional mode)
  (runtime-wat-sequence
    #@(br_if ,(if (eq mode :packet) '$complex '$miss) (i32.eqz (local.get $other)))
    #@(if (i32.eq (local.get $kind) (i32.const 1))
      (then
        (br_if $miss (i32.eq (local.get $other) (i32.const 1)))
        (local.set $x (call $checked-float (local.get $other) (local.get $x)))))
    #@(if (i32.eq (local.get $other) (i32.const 1))
      (then (local.set $y (call $checked-float (local.get $kind) (local.get $y)))))
    #@(if (i32.gt_u (local.get $other) (local.get $kind)) (then (local.set $kind (local.get $other))))
    (if (eq mode :complex)
        (runtime-wat-sequence
          #@(call $complex-float-binary (local.get $op) (local.get $kind)
            (local.get $x) (local.get $xi) (local.get $y) (local.get $yi) (i32.const 1))
          #@(br_if $miss (i32.eqz)) #@(local.set $xi) #@(local.set $x)
          ;; Division works in binary64, even for single components.
          #@(if (i32.eq (local.get $op) (i32.const 3))
            (then
              (local.set $x (call $checked-float (local.get $kind) (local.get $x)))
              (local.set $xi (call $checked-float (local.get $kind) (local.get $xi))))))
        #@(local.set $x (call $float-binary (local.get $op) (local.get $kind) (local.get $x) (local.get $y))))))

;; The ordinary scalar pair already declined. Require a complex operand
;; before checking the live operation and reserving the named checkpoint.
(define-runtime-function $native-ieee-complex-pair
    (($code i32) ($left externref) ($right externref)) (:nullable-object)
  (:locals ($op i32) ($x f64) ($xi f64) ($y f64) ($yi f64) ($kind i32) ($other i32) ($complex i32))
  #@(block $miss
    (call $native-number-scalar (any.convert_extern (local.get $left)))
    (local.set $complex) (local.set $kind) (local.set $xi) (local.set $x)
    (br_if $miss (i32.eqz (local.get $kind)))
    (call $native-number-scalar (any.convert_extern (local.get $right)))
    (local.set $complex (i32.or (local.get $complex))) (local.set $other) (local.set $yi) (local.set $y)
    (br_if $miss (i32.eqz (local.get $complex)))
    (local.set $op (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+)))))
    ,(native-ieee-float-step-wat :complex)
    (br_if $miss (i32.eqz (call $native-float-checkpoint (local.get $code))))
    (return_call $box-float-complex (local.get $kind) (local.get $x) (local.get $xi)))
  #@(ref.null eq))

;; The two callers bound OP to + through / and validate raw statuses and
;; precision. A zero precision accepts any floating result for a boxed call.
;; Otherwise expose bits only if the result matches the requested lane.
(define-runtime-function $native-ieee-float-pair
    (($op i32) ($precision i32) ($left externref) ($right externref)
     ($raw-a i32) ($raw-b i32) ($a i64) ($b i64)) (f64 i32)
  (:locals ($x f64) ($y f64) ($kind i32) ($other i32) ($id i32) ($function :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (if (local.get $raw-a)
      (then
        (br_if $miss (i32.eqz (ref.is_null (local.get $left))))
        (local.set $kind (local.get $precision))
        (local.set $x (call $checked-float (local.get $kind) (f64.reinterpret_i64 (local.get $a)))))
      (else
        (call $native-real-scalar (any.convert_extern (local.get $left)))
        (local.set $kind) (local.set $x)
        (br_if $miss (i32.eqz (local.get $kind)))))
    (if (local.get $raw-b)
      (then
        (br_if $miss (i32.eqz (ref.is_null (local.get $right))))
        (local.set $other (local.get $precision))
        (local.set $y (call $checked-float (local.get $other) (f64.reinterpret_i64 (local.get $b)))))
      (else
        (call $native-real-scalar (any.convert_extern (local.get $right)))
        (local.set $other) (local.set $y)))
    ,(native-ieee-float-step-wat)
    (if (local.get $precision)
      (then (br_if $miss (i32.ne (local.get $kind) (local.get $precision)))))
    ;; Match the installed arithmetic entry exactly as FLOAT-TRANSPORT
    ;; does. A nonservicing checkpoint keeps this decision current.
    (local.set $id (i32.add (local.get $op) (i32.const ,(runtime-symbol-id '+))))
    (local.set $function (array.get $objects (struct.get $symbol-index $dense
      (global.get $standard-function-bindings)) (local.get $id)))
    (br_if $miss (ref.test (ref $native-function) (local.get $function)))
    (br_if $miss (i32.ne (call $native-function-header-code (local.get $function))
                         (i32.add (local.get $id) (i32.const 1))))
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return (local.get $x) (local.get $kind)))
  #@(f64.const 0) #@(i32.const 0))

(define-runtime-function $native-ieee-binary
    (($code i32) ($left externref) ($right externref)) (externref)
  (:export-raw "native-ieee-binary")
  (:locals ($function :nullable-object) ($a :nullable-object) ($b :nullable-object) ($value f64) ($kind i32))
  #@(if ,(wat-i31-pair-p '$left '$right t)
    (then
      ,(native-standard-small-binary-wat)
      (return_call $native-standard-call2 (local.get $code) (local.get $left) (local.get $right))))
  #@(if (i32.le_u (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+)))) (i32.const 3))
    (then
      (call $native-ieee-float-pair (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+))))
        (i32.const 0) (local.get $left) (local.get $right)
        (i32.const 0) (i32.const 0) (i64.const 0) (i64.const 0))
      (local.set $kind) (local.set $value)
      (if (local.get $kind)
        (then
          (call $clear-values)
          (return (extern.convert_any (call $float (local.get $kind) (local.get $value))))))
      (local.set $a (call $native-ieee-complex-pair (local.get $code) (local.get $left) (local.get $right)))
      (if (i32.eqz (ref.is_null (local.get $a))) (then (return (extern.convert_any (local.get $a)))))))
  #@(local.set $function (call $native-checked-designator
    (extern.convert_any (call $standard-function-code (local.get $code)))))
  #@(local.set $a (call $native-checked-value (local.get $left)))
  #@(local.set $b (call $native-checked-value (local.get $right)))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(return_call $native-ieee-binary-ready (local.get $function) (local.get $a) (local.get $b)
    (call $native-builtin-id (local.get $function))))

(define-runtime-function $native-ieee-binary-ready
    (($function :nullable-object) ($a :nullable-object) ($b :nullable-object) ($id i32)) (externref)
  (:locals ($result :nullable-object))
  (wat-symbol-branch '(local.get $id) '(+ - * /)
    ;; Keep the ordinary builtin frame for a type error.
    (wat-fragment #@(if (i32.and (i32.eqz (ref.test (ref $native-function) (local.get $function)))
              (i32.and (i32.lt_u (i32.sub (call $tag (local.get $a)) (i32.const 1)) (i32.const 5))
                       (i32.lt_u (i32.sub (call $tag (local.get $b)) (i32.const 1)) (i32.const 5))))
      (then
        (local.set $result (call $op-mode
          (select (i32.const 3) (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id '+)))
            (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '/))))
          (call $checked-numeric-layout (local.get $a) (i32.const 5))
          (call $checked-numeric-layout (local.get $b) (i32.const 5)) (i32.const 1)))
        (call $clear-values)
        (return (extern.convert_any (local.get $result)))))))
  #@(return_call $native-call2-ready (local.get $function) (local.get $a) (local.get $b) (local.get $id)))

(define-runtime-function $native-float-pair
    (($op i32) ($kind i32) ($mode i32) ($bits i64) ($left externref) ($right externref))
    (i64 i32 externref)
  (:export-raw "native-float-pair")
  (:locals ($status i32))
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then
      ,(wat-fail-when #@(i32.or (i32.gt_u (local.get $mode) (i32.const 2))
        (i32.eqz (ref.is_null (local.get $right)))) :malformed-form)
      (call $native-float-flow (local.get $op) (local.get $kind)
        (local.get $bits) (i32.eq (local.get $mode) (i32.const 1)) (local.get $left)
        (i64.const 0) (i32.const 0) (ref.null extern))
      (local.set $left) (local.set $status) (local.set $bits)
      (if (local.get $mode)
        (then (return (i64.const 0) (i32.const 0) (call $native-scalar-box (local.get $bits)
          (i32.mul (local.get $status) (local.get $kind)) (local.get $left) (local.get $kind)))))
      (return (local.get $bits) (local.get $status) (local.get $left))))
  #@(return_call $native-float-transport (local.get $op) (local.get $kind) (local.get $mode)
    (local.get $bits) (local.get $left) (local.get $right) (i64.const 0) (i32.const 0)))

;; Structured-loop packets use the same checked transport as local pairs.
(define-runtime-function $native-float-flow
    (($op i32) ($precision i32) ($left i64) ($left-status i32) ($left-object externref)
     ($right i64) ($right-status i32) ($right-object externref)) (i64 i32 externref)
  (:export-raw "native-float-flow")
  (:locals ($arg :nullable-object) ($number f64))
  (wat-fail-when #@(i32.or
    (i32.gt_u (i32.or (local.get $left-status) (local.get $right-status)) (i32.const 1))
    (i32.or (i32.and (local.get $left-status) (i32.eqz (ref.is_null (local.get $left-object))))
            (i32.and (local.get $right-status) (i32.eqz (ref.is_null (local.get $right-object)))))) :malformed-form)
  #@(if (i32.eq (local.get $op) (i32.const 3))
    (then
      ,(wat-fail-when #@(i32.or
        (i32.gt_u (i32.sub (local.get $precision) (i32.const 3)) (i32.const 1))
        (i32.or (i64.ne (local.get $right) (i64.const 0))
          (i32.or (local.get $right-status) (i32.eqz (ref.is_null (local.get $right-object))))))
        :malformed-form)
      (local.set $arg (call $native-checked-value (local.get $left-object)))
      (block $miss
        (if (local.get $left-status)
          (then (local.set $number (call $checked-float (local.get $precision)
            (f64.reinterpret_i64 (local.get $left)))))
          (else
            (br_if $miss (i32.ne (call $tag (local.get $arg)) (local.get $precision)))
            ,(wat-fail-when #@(ref.test (ref $fixnum) (local.get $arg)) :malformed-form)
            (local.set $number (call $checked-float (local.get $precision)
              (struct.get $obj $f (ref.cast (ref $obj) (local.get $arg)))))))
        ;; Ordinary unary dispatch owns both the entry and APPLY checkpoints.
        (br_if $miss (global.get $debug-evaluating))
        ,(native-bounded-work-debit-wat '(i32.const 2))
        (call $clear-values)
        (return (i64.reinterpret_f64 (f64.neg (local.get $number))) (i32.const 1) (ref.null extern)))
      (if (local.get $left-status)
        (then (local.set $arg (call $float (local.get $precision) (local.get $number)))))
      (return (i64.const 0) (i32.const 0)
        (call $native-standard-call1 (i32.const ,(1+ (runtime-symbol-id '-)))
          (extern.convert_any (local.get $arg))))))
  #@(return_call $native-float-transport (local.get $op) (local.get $precision) (i32.const 0)
    (local.get $left) (local.get $left-object) (local.get $right-object)
    (local.get $right) (i32.or (local.get $left-status) (i32.shl (local.get $right-status) (i32.const 1)))))

(define-runtime-function $native-float-transport
    (($op i32) ($kind i32) ($mode i32) ($bits i64) ($left externref) ($right externref)
     ($right-bits i64) ($input-mask i32))
    (i64 i32 externref)
  (:locals ($id i32) ($function :nullable-object) ($a :nullable-object) ($b :nullable-object)
           ($raw-a i32) ($raw-b i32) ($ieee i32)
           ($x f64) ($y f64) ($result f64) ($tag-a i32) ($tag-b i32))
  ;; Mode 0 produces a snapshot, mode 1 consumes its raw left operand, and
  ;; mode 2 consumes its boxed miss. Even a native caller supplies untrusted
  ;; ingress. Validate the mode and precision independently of the compiler.
  #@(local.set $ieee (i32.and (local.get $op) (i32.const 4)))
  #@(local.set $op (i32.xor (local.get $op) (local.get $ieee)))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $op) (i32.const 2))
    (i32.or (i32.gt_u (local.get $mode) (i32.const 2))
      (i32.or (i32.gt_u (local.get $input-mask) (i32.const 3))
        (i32.gt_u (i32.sub (local.get $kind) (i32.const 3)) (i32.const 1))))) :malformed-form)
  #@(local.set $id (i32.add (local.get $op) (i32.const ,(runtime-symbol-id '+))))
  #@(if (i32.eq (local.get $mode) (i32.const 2))
    (then (return (i64.const 0) (i32.const 0)
      (if (result externref) (local.get $ieee)
        (then (call $native-ieee-binary (i32.add (local.get $id) (i32.const 1))
          (local.get $left) (local.get $right)))
        (else (call $native-standard-call2 (i32.add (local.get $id) (i32.const 1))
          (local.get $left) (local.get $right)))))))
  ;; A pair consumer and a loop packet both omit the raw operand's box.
  ;; An unsuccessful IEEE probe leaves the original bits for the checked
  ;; path, which rounds them before polling or reconstructing a box.
  #@(local.set $raw-a (i32.or (local.get $mode) (i32.and (local.get $input-mask) (i32.const 1))))
  #@(local.set $raw-b (i32.shr_u (local.get $input-mask) (i32.const 1)))
  #@(if (local.get $ieee)
    (then
      (call $native-ieee-float-pair (local.get $op) (local.get $kind) (local.get $left) (local.get $right)
        (local.get $raw-a) (local.get $raw-b) (local.get $bits) (local.get $right-bits))
      (local.set $tag-a) (local.set $result)
      (if (local.get $tag-a)
        (then
          (if (local.get $mode)
            (then (return (i64.const 0) (i32.const 0)
              (extern.convert_any (call $float (local.get $kind) (local.get $result))))))
          (return (i64.reinterpret_f64 (local.get $result)) (i32.const 1) (ref.null extern))))))
  #@(local.set $a (call $native-checked-value (local.get $left)))
  #@(local.set $b (call $native-checked-value (local.get $right)))
  #@(if (local.get $raw-a)
    (then
      ,(wat-fail-when #@(i32.eqz (ref.is_null (local.get $a))) :malformed-form)
      (local.set $x (call $checked-float (local.get $kind) (f64.reinterpret_i64 (local.get $bits))))))
  #@(if (local.get $raw-b)
    (then
      ,(wat-fail-when #@(i32.eqz (ref.is_null (local.get $b))) :malformed-form)
      (local.set $y (call $checked-float (local.get $kind) (f64.reinterpret_i64 (local.get $right-bits))))))
  #@(local.set $function (call $native-checked-designator
    (extern.convert_any (call $standard-function-code (i32.add (local.get $id) (i32.const 1))))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(local.set $tag-a (select (local.get $kind) (call $tag (local.get $a)) (local.get $raw-a)))
  #@(local.set $tag-b (select (local.get $kind) (call $tag (local.get $b)) (local.get $raw-b)))
  #@(local.set $id (call $native-builtin-id (local.get $function)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    ;; APPLY1 checks the native subtype first and dispatches other function
    ;; objects by code. Restored builtin objects have that same executable
    ;; identity even when their address differs from the bootstrap cache.
    (br_if $miss (ref.test (ref $native-function) (local.get $function)))
    (br_if $miss (i32.ne (local.get $id)
      (i32.add (local.get $op) (i32.const ,(runtime-symbol-id '+)))))
    ;; Require an actual float of the selected precision. Its partner can
    ;; be another such float or a physical immediate. Two integers, wider
    ;; boxes and other representations retain checked numeric dispatch.
    (br_if $miss (i32.and (i32.ne (local.get $tag-a) (local.get $kind))
                          (i32.ne (local.get $tag-b) (local.get $kind))))
    (br_if $miss (i32.and (i32.ne (local.get $tag-a) (local.get $kind))
                          (i32.eqz (ref.test (ref i31) (local.get $a)))))
    (br_if $miss (i32.and (i32.ne (local.get $tag-b) (local.get $kind))
                          (i32.eqz (ref.test (ref i31) (local.get $b)))))
    ,(wat-fail-when #@(i32.or (ref.test (ref $fixnum) (local.get $a))
                               (ref.test (ref $fixnum) (local.get $b))) :malformed-form)
    (if (i32.eqz (local.get $raw-a))
      (then (local.set $x (call $coerce-float (ref.as_non_null (local.get $a)) (local.get $kind)))))
    (if (i32.eqz (local.get $raw-b))
      (then (local.set $y (call $coerce-float (ref.as_non_null (local.get $b)) (local.get $kind)))))
    (local.set $result (call $float-op (local.get $op) (local.get $kind)
      (local.get $x) (local.get $y) (i32.ne (local.get $ieee) (i32.const 0))
      (local.get $a) (local.get $b) (ref.null eq)))
    (if (local.get $mode)
      (then (return (i64.const 0) (i32.const 0)
        (extern.convert_any (call $float (local.get $kind) (local.get $result))))))
    ;; The producer rounds and signals before the consumer's operands run.
    (return (i64.reinterpret_f64 (local.get $result))
      (i32.const 1) (ref.null extern)))
  #@(if (local.get $raw-a)
    (then (local.set $a (call $float (local.get $kind) (local.get $x)))))
  #@(if (local.get $raw-b)
    (then (local.set $b (call $float (local.get $kind) (local.get $y)))))
  #@(if (local.get $ieee)
    (then (return (i64.const 0) (i32.const 0)
      (call $native-ieee-binary-ready (local.get $function) (local.get $a) (local.get $b) (local.get $id)))))
  #@(i64.const 0)
  #@(i32.const 0)
  #@(call $native-call2-ready (local.get $function) (local.get $a) (local.get $b) (local.get $id)))

;; Each three-bit operation selects a binary +, - or * (1 through 3).
;; The next three codes preserve the opposite evaluation order. Only
;; successfully checked IEEE operations can enter this bounded worker.
(define-runtime-function $native-float-combine
    (($op i32) ($precision i32) ($x f64) ($y f64)) (f64)
  (:locals ($reverse i32))
  #@(local.set $reverse (i32.gt_u (local.get $op) (i32.const 3)))
  #@(call $float-binary
    (i32.sub (local.get $op) (select (i32.const 4) (i32.const 1) (local.get $reverse)))
    (local.get $precision)
    (select (local.get $y) (local.get $x) (local.get $reverse))
    (select (local.get $x) (local.get $y) (local.get $reverse))))

;; All codes have passed the range decoder. Dispatch once for the block.
;; Keep operand order, including for addition and multiplication.
(defun native-float-fold-wat (code operators target operands)
  (wat-integer-dispatch `(local.get ,code)
    (loop for index from 1 to 6
          for operator in (append operators operators)
          collect
          (cons (list index)
            (wat-fragment #@(local.set ,target
              ,(reduce (lambda (x y)
                         (if (<= index 3) `(,operator ,x ,y) `(,operator ,y ,x)))
                       operands :initial-value `(local.get ,target))))))))

;; Only complete blocks lie in the grant. Transform independent terms in
;; parallel. The recurrence always folds individual lanes in source order.
;; Direct binary32 arithmetic agrees with the scalar f64 path. Products
;; need at most 48 bits. Sums and differences are exact in f64 for an
;; exponent gap up to 29. Beyond that even f64 rounding leaves the
;; smaller operand below half a binary32 step.
(defun native-float-blocks-wat (single)
  (let ((width (if single 4 2))
        (sum (if single '$single '$sum))
        (scalar (if single '(f32.add f32.sub f32.mul) '(f64.add f64.sub f64.mul)))
        (packed (if single '(f32x4.add f32x4.sub f32x4.mul) '(f64x2.add f64x2.sub f64x2.mul)))
        (extract (if single 'f32x4.extract_lane 'f64x2.extract_lane))
        (convert (if single 'f32x4.convert_i32x4_s 'f64x2.convert_low_i32x4_s)))
    (flet ((splat (value)
             (if single `(f32x4.splat (f32.demote_f64 (local.get ,value)))
                 `(f64x2.splat (local.get ,value)))))
      (wat-fragment #@(block
        (if (local.get $load) (then (local.set $blocks (call $packed-blocks (local.get $data)))))
        (if (local.get $first) (then (local.set $xs ,(splat '$x)) (local.set $ys ,(splat '$y))))
        ,@(when single '((local.set $single (f32.demote_f64 (local.get $sum)))))
        (loop $aligned
          (local.set $terms (if (result v128) (local.get $load)
            (then (array.get $array-blocks (local.get $blocks)
              (i32.shr_u (i32.add (local.get $offset) (local.get $i)) (i32.const ,(if single 2 1)))))
            (else (,convert (i32x4.add (i32x4.splat (local.get $i)) (v128.const i32x4 0 1 2 3))))))
          (if (local.get $first)
            (then
              ,(native-float-fold-wat '$first packed '$terms '((local.get $xs)))
              (if (local.get $second)
                (then ,(native-float-fold-wat '$second packed '$terms '((local.get $ys)))))))
          ,(native-float-fold-wat '$op scalar sum
             (loop for i below width collect `(,extract ,i (local.get $terms))))
          (local.set $i (i32.add (local.get $i) (i32.const ,width)))
          (br_if $aligned (i32.ge_u (i32.sub (local.get $end) (local.get $i)) (i32.const ,width))))
        ,@(when single '((local.set $sum (f64.promote_f32 (local.get $single))))))))))

(define-runtime-function $native-float-range
    (($i i32) ($limit i32) ($mirror externref)
     ($bits i64) ($status i32) ($object externref) ($array externref)
     ($mode i32) ($a i64) ($b i64))
    (i64 i32 externref)
  (:export-raw "native-float-range")
  (:locals ($end i32) ($n i32) ($cost i32) ($kind i32) ($format i32)
           ($op i32) ($first i32) ($second i32) ($load i32)
           ($data :nullable-object) ($offset i32)
           ($mask i32) ($blocks (ref null $array-blocks)) ($terms v128)
           ($xs v128) ($ys v128) ($single f32)
           ($sum f64) ($term f64) ($x f64) ($y f64))
  ;; No observation on a miss. Keep the final iteration ordinary to
  ;; refresh temporaries visible on exit. Bounds also rule out a sentinel,
  ;; negative indices and overflow when advancing the boxed mirror.
  #@(block $miss
    (br_if $miss (i32.ne (local.get $status) (i32.const 1)))
    (br_if $miss (i32.eqz (ref.is_null (local.get $object))))
    (br_if $miss (i32.gt_u (local.get $limit) (i32.const 1073741823)))
    (br_if $miss (i32.ge_u (local.get $i) (local.get $limit)))
    (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $mirror)))))
    (br_if $miss (i32.ne (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $mirror))))
      (local.get $i)))
    (local.set $format (i32.sub (i32.const 4) (i32.and (local.get $mode) (i32.const 1))))
    (local.set $load (i32.and (i32.shr_u (local.get $mode) (i32.const 1)) (i32.const 1)))
    (local.set $op (i32.and (i32.shr_u (local.get $mode) (i32.const 2)) (i32.const 7)))
    (local.set $first (i32.and (i32.shr_u (local.get $mode) (i32.const 5)) (i32.const 7)))
    (local.set $second (i32.shr_u (local.get $mode) (i32.const 8)))
    (br_if $miss (i32.ge_u (i32.sub (local.get $op) (i32.const 1)) (i32.const 6)))
    (br_if $miss (i32.gt_u (local.get $first) (i32.const 6)))
    (br_if $miss (i32.gt_u (local.get $second) (i32.const 6)))
    (br_if $miss (i32.and (i32.eqz (local.get $first)) (i32.ne (local.get $second) (i32.const 0))))
    (if (local.get $load)
      (then
        ;; The final logical slot proves all earlier slots during this
        ;; grant. Each accepted view adds a nonnegative displacement.
        (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $array)))))
        (local.set $offset (i32.sub (local.get $limit) (i32.const 1)))
        (call $array-rank1-numeric-backing
          (ref.cast (ref eq) (any.convert_extern (local.get $array)))
          (i64.extend_i32_u (local.get $offset))
          (select (i32.const 7) (i32.const 5) (i32.and (local.get $mode) (i32.const 1))))
        (local.set $kind)
        (local.set $offset)
        (local.set $data)
        (br_if $miss (ref.is_null (local.get $data)))
        (local.set $offset (i32.sub (local.get $offset) (i32.sub (local.get $limit) (i32.const 1)))))
      (else (br_if $miss (i32.eqz (ref.is_null (local.get $array))))))
    ;; Charge the update, induction poll and latch, one for each additional
    ;; arithmetic node and one for the optional checked array read.
    (local.set $cost (i32.add (i32.add (i32.const 3) (local.get $load))
      (i32.add (i32.ne (local.get $first) (i32.const 0)) (i32.ne (local.get $second) (i32.const 0)))))
    (local.set $n (call $native-loop-limit
      (i32.sub (i32.sub (local.get $limit) (local.get $i)) (i32.const 1)) (local.get $cost)))
    (br_if $miss (i32.eqz (local.get $n)))
    (local.set $end (i32.add (local.get $i) (local.get $n)))
    (local.set $sum (call $checked-float (local.get $format) (f64.reinterpret_i64 (local.get $bits))))
    (local.set $x (call $checked-float (local.get $format) (f64.reinterpret_i64 (local.get $a))))
    (local.set $y (call $checked-float (local.get $format) (f64.reinterpret_i64 (local.get $b))))
    ;; Peel a displaced start and partial final block with the scalar code.
    ;; Index terms can start anywhere. Each i31 is converted independently.
    (local.set $mask (select (i32.const 3) (i32.const 1) (i32.and (local.get $mode) (i32.const 1))))
    (block $done (loop $next
      (if (i32.and (i32.gt_u (i32.sub (local.get $end) (local.get $i)) (local.get $mask))
                   (i32.or (i32.eqz (local.get $load))
                     (i32.eqz (i32.and (i32.add (local.get $offset) (local.get $i)) (local.get $mask)))))
        (then
          (if (i32.eq (local.get $format) (i32.const 3))
            (then ,(native-float-blocks-wat t)) (else ,(native-float-blocks-wat nil)))
          (br_if $done (i32.eq (local.get $i) (local.get $end)))))
      (local.set $term (if (result f64) (local.get $load)
        (then (f64.reinterpret_i64 (call $array-numeric-get (local.get $kind) (local.get $data) (i32.add (local.get $offset) (local.get $i)))))
        (else (call $checked-float (local.get $format) (f64.convert_i32_s (local.get $i))))))
      (if (local.get $first)
        (then (local.set $term (call $native-float-combine
          (local.get $first) (local.get $format) (local.get $term) (local.get $x)))))
      (if (local.get $second)
        (then (local.set $term (call $native-float-combine
          (local.get $second) (local.get $format) (local.get $term) (local.get $y)))))
      (local.set $sum (call $native-float-combine
        (local.get $op) (local.get $format) (local.get $sum) (local.get $term)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $next (i32.lt_u (local.get $i) (local.get $end)))))
    (if (local.get $load) (then (call $clear-values)))
    (call $native-work-complete (i32.mul (local.get $n) (local.get $cost)))
    (return (i64.reinterpret_f64 (local.get $sum)) (local.get $i)
      (extern.convert_any (ref.i31 (local.get $i)))))
  #@(local.get $bits) #@(local.get $i) #@(local.get $mirror))

(defun native-canonical-binding-identity-wat (id slot)
  (runtime-wat-sequence
    #@(local.set $binding (array.get $objects (local.get $bindings) ,id))
    #@(br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $binding))))
    #@(br_if $miss (i32.eqz (ref.eq (local.get $binding)
      (array.get $objects (global.get $canonical-builtin-functions) ,slot))))))

(defun native-canonical-binding-wat (name)
  (let ((id (runtime-symbol-id name)))
    (runtime-wat-sequence
      (native-canonical-binding-identity-wat `(i32.const ,id) `(i32.const ,(* 2 id)))
      #@(br_if $miss (i32.ne (call $native-builtin-id (local.get $binding)) (i32.const ,id))))))

(defun native-bounded-work-debit-wat (units)
  (wat-fragment (miricl-cross::thread-work-gate-wat
      `(br_if $miss (i32.or (i32.le_s (global.get $thread-budget) ,units)
                           (i32.eqz (ref.is_null (global.get $thread-pending)))))
      `(global.set $thread-budget (i32.sub (global.get $thread-budget) ,units)))))

(define-runtime-function $native-byte-literals (($width i32) ($position i32)) (externref)
  (:export-raw "native-byte-literals")
  (:locals ($bindings (ref $objects)) ($binding :nullable-object))
  (wat-fail-when #@(i32.gt_u (i32.or (local.get $width) (local.get $position))
                             (i32.const 1073741823)) :malformed-form)
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $bindings (struct.get $symbol-index $dense (global.get $standard-function-bindings)))
    ,(native-canonical-binding-wat 'byte)
    ,(native-bounded-work-debit-wat '(i32.const 2))
    (call $clear-values)
    (return (extern.convert_any (call $cons (ref.i31 (local.get $width))
                                            (ref.i31 (local.get $position))))))
  #@(return_call $native-standard-call2 (i32.const ,(1+ (runtime-symbol-id 'byte)))
    (extern.convert_any (ref.i31 (local.get $width))) (extern.convert_any (ref.i31 (local.get $position)))))

(define-runtime-function $native-word-field (($code i32) ($left externref) ($right externref)) (externref)
  (:export-raw "native-word-field")
  (:locals ($a :nullable-object) ($b :nullable-object) ($binding :nullable-object) ($id i32))
  #@(local.set $id (i32.sub (local.get $code) (i32.const 1)))
  #@(block $valid
    ,(wat-symbol-branch '(local.get $id) '(byte ldb ldb-test mask-field) (wat-fragment #@(br $valid)))
    ,(wat-fail :malformed-form))
  #@(local.set $a (call $native-checked-value (local.get $left)))
  #@(local.set $b (call $native-checked-value (local.get $right)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (local.set $binding (array.get $objects
      (struct.get $symbol-index $dense (global.get $standard-function-bindings)) (local.get $id)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $binding))))
    (br_if $miss (i32.eqz (ref.eq (local.get $binding)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    (br_if $miss (i32.ne (call $native-builtin-id (local.get $binding)) (local.get $id)))
    ;; Service and debugging retain the ordinary CALL2 frame. On a silent
    ;; CALL2, fixed APPLY owns its original checkpoint and reads the live slots.
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (return_call $fixed-byte-apply (local.get $binding) (local.get $id) (local.get $a) (local.get $b)))
  #@(return_call $native-standard-call2 (local.get $code) (local.get $left) (local.get $right)))

(define-runtime-function $native-standard-call3
    (($code i32) ($a externref) ($b externref) ($c externref)) (externref)
  (:export-raw "native-standard-call3")
  (:locals ($integer-result :nullable-object) ($function-object :nullable-object) ($bindings (ref $objects)) ($binding :nullable-object)
           ($id i32) ($direct-result :nullable-object))
  (fixed-input-character-call-wat 3 :standard)
  (native-short-integer-call-wat '($a $b $c) :standard :primary 2)
  (native-ranked-ingress-wat 2 nil t)
  #@(drop (call $native-checked-value (local.get $a)))
  #@(drop (call $native-checked-value (local.get $b)))
  #@(drop (call $native-checked-value (local.get $c)))
  #@(local.set $function-object (call $standard-function-code (local.get $code)))
  ;; A callback may change the operands' header tags. The active call
  ;; checks all live operands and the selected callable after its checkpoint.
  #@(if (global.get $thread-active)
    (then (return_call $native-call3 (extern.convert_any (local.get $function-object))
      (local.get $a) (local.get $b) (local.get $c))))
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $function-object))) :malformed-form)
  #@(return_call $native-call3-ready (local.get $function-object) (extern.convert_any (local.get $function-object))
    (local.get $a) (local.get $b) (local.get $c)))

;; Check the selected callable after polling before relying on its builtin body.
(define-runtime-function $native-canonical-aref-p (($function :nullable-object) ($write i32)) (i32)
  (:locals ($id i32))
  #@(local.set $id (i32.const ,(runtime-symbol-id 'aref)))
  #@(i32.and
    (i32.eq (call $native-builtin-id (local.get $function))
      (select (i32.sub (i32.const -2) (local.get $id)) (local.get $id) (local.get $write)))
    ,(native-aref-identity-wat '(local.get $function) '(local.get $write))))

(define-runtime-function $native-check-aref-miss
    (($array :nullable-object) ($subscript :nullable-object)) ()
  #@(call $array-check-raw-read-miss (local.get $array))
  #@(call $validate-bit-integer-layout (local.get $subscript)))

(define-runtime-function $native-primary-apply-ready
    (($function :nullable-object) ($args :nullable-object)) (externref)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $apply-ready (local.get $function) (local.get $args)))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-file-entry (($function externref) ($arity i32)) (funcref)
  (:export-raw "native-file-entry")
  (:locals ($value :nullable-object) ($body (ref $native-function)) ($direct (ref null $native-direct-code)))
  ;; The function operand has been evaluated. Observe its attached executable
  ;; only after the application checkpoint, in the same interval as invocation.
  #@(call $thread-checkpoint)
  #@(local.set $value (call $native-checked-designator (local.get $function)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $native-function) (local.get $value))))
    (br_if $miss (ref.test (ref $native-debug-function) (local.get $value)))
    (local.set $body (ref.cast (ref $native-function) (local.get $value)))
    (br_if $miss (f64.ne (struct.get $obj $f (local.get $body))
                         (f64.convert_i32_u (i32.add (local.get $arity) (i32.const 2)))))
    (local.set $direct (struct.get $native-function $direct (local.get $body)))
    (br_if $miss (ref.is_null (local.get $direct)))
    (br_if $miss (i32.and (ref.test (ref $native-arity-code) (local.get $direct))
      (f64.ne (struct.get $obj $f (ref.as_non_null (local.get $direct))) (struct.get $obj $f (local.get $body)))))
    (return (struct.get $native-direct-code $entry (ref.as_non_null (local.get $direct)))))
  #@(ref.null func))

(define-runtime-function $native-file-call-miss (($function externref) ($arguments externref)) (externref)
  (:export-raw "native-file-call-miss")
  (:locals ($name :nullable-object) ($args :nullable-object) ($packet (ref $objects))
           ($count i32) ($result :nullable-object))
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  #@(local.set $args (call $native-checked-object (call $native-ingress-arguments (local.get $arguments))))
  (wat-fail-when #@(i32.eqz (ref.test (ref $objects) (local.get $args))) :malformed-form)
  #@(local.set $count (array.len (local.tee $packet (ref.cast (ref $objects) (local.get $args)))))
  #@(local.set $result (if (result (ref null eq)) (i32.le_u (local.get $count) (i32.const 4))
    (then (call $native-fixed-apply-ready (local.get $name)
      (call $native-packed-argument (local.get $packet) (i32.const 0))
      (call $native-packed-argument (local.get $packet) (i32.const 1))
      (call $native-packed-argument (local.get $packet) (i32.const 2))
      (call $native-packed-argument (local.get $packet) (i32.const 3))
      (local.get $count) (i32.const 0)))
    (else (if (result (ref null eq)) (global.get $debug-evaluating)
      (then (call $apply (local.get $name) (local.get $args)))
      (else (call $apply0-ready (local.get $name) (local.get $args)))))))
  #@(call $clear-values)
  #@(extern.convert_any (call $native-checked-value (extern.convert_any (local.get $result)))))

;; Hosts with a funcref identity operation supply it at native installation.
;; The portable import is conservative on hosts without that operation.
(define-runtime-function $native-same-entry (($actual funcref) ($expected funcref)) (i32)
  (:export-raw "native-same-entry")
  #@(i32.const 0))

;; A bounded LOGAND consumer only observes the low 64 bits. This raw
;; entry's success status makes no claim about fitting signed i64.
(define-runtime-function $native-aref-low-word
    (($array externref) ($subscript externref)) (i64 i32 externref)
  (:export-raw "native-aref-low-word")
  #@(return_call $native-aref-snapshot-worker (local.get $array) (local.get $subscript)
    (i64.const 0) (i32.const 0) (i32.const -4)))

(define-runtime-function $native-aref-low-word64
    (($array externref) ($index i64)) (i64 i32 externref)
  (:export-raw "native-aref-low-word64")
  #@(return_call $native-aref-snapshot-worker (local.get $array) (ref.null extern) (local.get $index)
    (i32.const 1) (i32.const -4)))

(define-runtime-function $native-aref-snapshot
    (($array externref) ($subscript externref)) (i64 i32 externref)
  (:export-raw "native-aref-snapshot")
  #@(return_call $native-aref-snapshot-worker
    (local.get $array) (local.get $subscript) (i64.const 0) (i32.const 0) (i32.const 4)))

(define-runtime-function $native-aref-snapshot64
    (($array externref) ($subscript i64)) (i64 i32 externref)
  (:export-raw "native-aref-snapshot64")
  #@(return_call $native-aref-snapshot-worker
    (local.get $array) (ref.null extern) (local.get $subscript) (i32.const 1) (i32.const 4)))

(define-runtime-function $native-aref-float-snapshot
    (($array externref) ($subscript externref) ($wide i64) ($raw-index i32) ($precision i32)) (i64 i32 externref)
  (:export-raw "native-aref-float-snapshot")
  (wat-fail-when #@(i32.gt_u (i32.sub (local.get $precision) (i32.const 3)) (i32.const 1)) :malformed-form)
  #@(return_call $native-aref-snapshot-worker (local.get $array) (local.get $subscript)
    (local.get $wide) (i32.ne (local.get $raw-index) (i32.const 0))
    (select (i32.const 7) (i32.const 5) (i32.eq (local.get $precision) (i32.const 3)))))

(define-runtime-function $native-packed-snapshot
    (($kind i32) ($data :nullable-object) ($index i32)) (i64 i32 externref)
  (:locals ($block v128) ($lo i64) ($hi i64) ($width i32) ($signed i32))
  #@(local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
  #@(if (i32.eq (call $array-kind-scale (local.get $kind)) (i32.const 7))
    (then
      (local.set $block (array.get $array-blocks (call $packed-blocks (local.get $data)) (local.get $index)))
      (local.set $lo (i64x2.extract_lane 0 (local.get $block)))
      (local.set $signed (i32.lt_s (local.get $width) (i32.const 0)))
      (local.set $hi (call $array-extend-lane (i64x2.extract_lane 1 (local.get $block))
        (select (i32.add (local.get $width) (i32.const 64)) (i32.sub (local.get $width) (i32.const 64)) (local.get $signed))))
      (if (i32.or (i32.and (i64.eqz (local.get $hi)) (i64.ge_s (local.get $lo) (i64.const 0)))
        (i32.and (local.get $signed) (i32.and (i64.eq (local.get $hi) (i64.const -1)) (i64.lt_s (local.get $lo) (i64.const 0)))))
        (then (return (local.get $lo) (i32.const 1) (ref.null extern))))
      (return (i64.const 0) (i32.const 0) (extern.convert_any
        (call $array-box-wide (local.get $lo) (local.get $hi) (local.get $signed))))))
  #@(local.set $lo (call $array-numeric-get (local.get $kind) (local.get $data) (local.get $index)))
  #@(if (i32.and (i32.eq (local.get $width) (i32.const 64)) (i64.lt_s (local.get $lo) (i64.const 0)))
    (then (return (i64.const 0) (i32.const 0) (extern.convert_any (call $uint64 (local.get $lo))))))
  #@(return (local.get $lo) (i32.const 1) (ref.null extern)))

(define-runtime-function $native-aref-snapshot-worker
    (($array externref) ($subscript externref) ($wide i64) ($raw-index i32) ($requested i32)) (i64 i32 externref)
  (:locals ($a :nullable-object) ($b :nullable-object) ($function :nullable-object)
           ($id i32) ($canonical i32) ($data :nullable-object) ($boxed externref)
           ($index i32) ($kind i32) ($low-word i32) ($bindings (ref $objects)) ($binding :nullable-object))
  #@(local.set $low-word (i32.eq (local.get $requested) (i32.const -4)))
  #@(if (local.get $low-word) (then (local.set $requested (i32.const 4))))
  #@(block $resolved
    ;; The numeric probe admits the whole representation, including physical
    ;; capacity and each view, without signaling. Avoid a second validation
    ;; of the same packed vector when no callback can intervene.
    (block $miss
      (br_if $miss (global.get $debug-evaluating))
      (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $array)))))
      (if (i32.eqz (local.get $raw-index))
        (then
          (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $subscript)))))
          (local.set $b (ref.cast (ref eq) (any.convert_extern (local.get $subscript))))
          ,(wat-decode-scalar-integer '$b '$wide '$miss)))
      (call $array-rank1-numeric-backing (ref.cast (ref eq) (any.convert_extern (local.get $array)))
        (local.get $wide) (local.get $requested))
      (local.set $kind) (local.set $index) (local.set $data)
      ;; A simple vector or a view of one can return its boxed element
      ;; without another dispatch. AREF still requires rank one, unlike
      ;; ARRAY-REGION. Check the full subscript before narrowing it.
      (if (ref.is_null (local.get $data))
        (then
          (br_if $miss (i64.gt_u (local.get $wide) (i64.const 536870910)))
          (local.set $a (ref.cast (ref eq) (any.convert_extern (local.get $array))))
          (if (ref.test (ref $array) (local.get $a))
            (then (br_if $miss (i32.ne (array.len (call $array-shape (local.get $a))) (i32.const 1)))))
          (call $array-region (local.get $a) (i32.wrap_i64 (local.get $wide)) (i32.const 1) (i32.const 0))
          (local.set $kind) (local.set $index) (local.set $data)
          (br_if $miss (i32.eqz (ref.test (ref $vector) (local.get $data))))))
      (local.set $bindings (struct.get $symbol-index $dense (global.get $standard-function-bindings)))
      ,(native-canonical-binding-wat 'aref)
      ,(native-bounded-work-debit-wat '(i32.const 1))
      (br_if $resolved (local.get $kind))
      (local.set $a (call $checked-vector-value
        (array.get $vector (ref.cast (ref $vector) (local.get $data)) (local.get $index))))
      (call $clear-values)
      (return (i64.const 0) (i32.const 0) (extern.convert_any (local.get $a))))
    ;; On a miss perform the original ingress and checkpoint. A callback can
    ;; change the backing or stored value. Recheck both before committing.
    (local.set $a (call $native-checked-value (local.get $array)))
    (if (i32.ne (local.get $raw-index) (i32.const 1))
      (then (local.set $b (call $native-checked-value (local.get $subscript)))))
    (local.set $function (call $native-checked-designator
      (extern.convert_any (call $standard-function-code (i32.const ,(1+ (runtime-symbol-id 'aref)))))))
    (local.set $id (call $native-builtin-id (local.get $function)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
      (then
        (if (global.get $thread-active) (then (call $thread-checkpoint)))
        (local.set $canonical (i32.and (i32.eqz (global.get $debug-evaluating))
          (call $native-canonical-aref-p (local.get $function) (i32.const 0))))
        (block $miss
          (br_if $miss (i32.eqz (local.get $canonical)))
          (if (i32.eqz (local.get $raw-index))
            (then ,(wat-decode-scalar-integer '$b '$wide '$miss)))
          (call $array-rank1-numeric-backing (local.get $a) (local.get $wide) (local.get $requested))
          (local.set $kind) (local.set $index) (local.set $data)
          (br_if $resolved (i32.eqz (ref.is_null (local.get $data))))
          (if (i32.eq (local.get $raw-index) (i32.const 1))
            (then (return (i64.const 0) (i32.const 0) (call $native-aref-scalar-miss
              (local.get $a) (local.get $function) (local.get $wide) (i32.const 0))))))
        (if (i32.eq (local.get $raw-index) (i32.const 1))
          (then (local.set $b (call $box-int64 (local.get $wide)))))
        (call $native-check-aref-miss (local.get $a) (local.get $b))
        (local.set $boxed (if (result externref) (local.get $canonical)
          (then (call $native-call2-ready
            (local.get $function) (local.get $a) (local.get $b) (local.get $id)))
          (else (call $native-primary-apply-ready (local.get $function)
            (call $cons2 (local.get $a) (local.get $b) (ref.null eq)))))))
      (else
        (if (i32.eq (local.get $raw-index) (i32.const 1))
          (then (local.set $b (call $box-int64 (local.get $wide)))))
        (local.set $boxed (call $native-call2-checked (local.get $function) (local.get $a) (local.get $b)))))
    ;; A boxed NIL is a valid observation, distinguished by the separate status.
    (drop (call $native-checked-value (local.get $boxed)))
    (return (i64.const 0) (i32.const 0) (local.get $boxed)))
  ;; DECODE-SCALAR-INTEGER already checks the tag, sign and lack of digits
  ;; on a boxed subscript. No Lisp service can occur after its last decode.
  #@(call $clear-values)
  #@(if (i32.ne (local.get $requested) (i32.const 4))
    (then (return (call $array-numeric-get (local.get $kind) (local.get $data) (local.get $index))
      (i32.const 1) (ref.null extern))))
  #@(if (local.get $low-word)
    (then (return (if (result i64) (i32.eq (call $array-kind-scale (local.get $kind)) (i32.const 7))
      (then (i64x2.extract_lane 0 (array.get $array-blocks (call $packed-blocks (local.get $data)) (local.get $index))))
      (else (call $array-numeric-get (local.get $kind) (local.get $data) (local.get $index))))
      (i32.const 1) (ref.null extern))))
  #@(return_call $native-packed-snapshot (local.get $kind) (local.get $data) (local.get $index)))

(define-runtime-function $native-set-aref-int64
    (($function externref) ($value i64) ($array externref) ($subscript externref)) ()
  (:export-raw "native-set-aref-int64")
  (:locals ($function-object :nullable-object) ($a :nullable-object) ($b :nullable-object)
           ($data :nullable-object) ($kind i32) ($wide i64) ($boxed :nullable-object)
           ($index i32))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  #@(local.set $function-object (call $native-checked-designator (local.get $function)))
  #@(local.set $a (call $native-checked-value (local.get $array)))
  #@(local.set $b (call $native-checked-value (local.get $subscript)))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (call $native-canonical-aref-p (local.get $function-object) (i32.const 1))))
    ,(wat-decode-scalar-integer '$b '$wide '$miss)
    (call $array-rank1-numeric-backing (local.get $a) (local.get $wide) (i32.const 4))
    (local.set $kind)
    (local.set $index)
    (local.set $data)
    (br_if $miss (ref.is_null (local.get $data)))
    (br_if $miss (i32.eqz (call $array-store-integer64
      (local.get $kind) (local.get $data) (local.get $index) (local.get $value))))
    (call $clear-values)
    (return))
  ;; The ordinary continuation invokes the already captured setter. Only the
  ;; miss needs a Lisp box because this entry consumes no result values.
  #@(local.set $boxed (call $int64 (local.get $value)))
  #@(if (i32.eq (call $native-builtin-id (local.get $function-object))
        (i32.const ,(- -2 (runtime-symbol-id 'aref))))
    (then
      (call $native-check-aref-miss (local.get $a) (local.get $b))
      (if (i32.or (global.get $debug-evaluating)
          (i32.eqz (call $native-canonical-aref-p (local.get $function-object) (i32.const 1))))
        (then
          (drop (call $native-primary-apply-ready (local.get $function-object)
            (call $cons (local.get $boxed) (call $cons2 (local.get $a) (local.get $b) (ref.null eq)))))
          (return)))))
  #@(drop (call $native-call3-ready (local.get $function-object) (local.get $function)
    (extern.convert_any (local.get $boxed)) (local.get $array) (local.get $subscript))))

(define-runtime-function $native-aref-scalar-index (($subscript i64) ($normalize i32)) (:object)
  ;; The raw i64 result tier keeps its box on a miss. The separate i32
  ;; entry preserves the immediate tier whenever the full value fits i31.
  #@(if (local.get $normalize)
    (then (return_call $int64 (local.get $subscript))))
  #@(return_call $box-int64 (local.get $subscript)))

(define-runtime-function $native-aref-int64 (($array externref) ($subscript i64)) (externref)
  (:export-raw "native-aref-int64")
  #@(return_call $native-aref-scalar (local.get $array) (local.get $subscript) (i32.const 0)))

(define-runtime-function $native-aref-i31-index (($array externref) ($subscript i32)) (externref)
  (:export-raw "native-aref-i31-index")
  ;; A miss boxes the full signed i32, including raw callers outside i31.
  #@(return_call $native-direct-aref (ref.null extern) (ref.null extern)
    (local.get $array) (local.get $subscript) (i32.const 0)))

;; The returned index is the next unfinished trip. -1 leaves the remaining
;; loop checked, 0 runs one checked trip before retrying, and -2-index carries
;; an already observed match to the original matching arm. The low nine bits
;; of the target carry the needle (256 never matches), followed by an inversion
;; bit and the comparison kind: inline EQL or ZEROP, ordinary =, or ordinary /=.
(define-runtime-function $native-aref-scalar
    (($array externref) ($subscript i64) ($normalize i32)) (externref)
  (:locals ($a :nullable-object) ($function :nullable-object) ($result :nullable-object))
  #@(local.set $a (call $native-checked-value (local.get $array)))
  #@(local.set $function (call $standard-function-code (i32.const ,(1+ (runtime-symbol-id 'aref)))))
  #@(if (i32.ne (call $native-builtin-id (local.get $function)) (i32.const ,(runtime-symbol-id 'aref)))
    (then
      (call $array-check-raw-read-miss (local.get $a))
      (return_call $native-call2 (extern.convert_any (local.get $function))
        (local.get $array) (extern.convert_any (call $native-aref-scalar-index (local.get $subscript) (local.get $normalize))))))
  (miricl-cross::thread-checkpoint-wat)
  #@(if (if (result i32) (local.get $normalize)
          (then (i32.or (global.get $debug-evaluating)
            (i32.eqz (call $native-canonical-aref-p (local.get $function) (i32.const 0)))))
          (else (i32.const 0)))
    (then
      (local.set $result (call $int64 (local.get $subscript)))
      (call $native-check-aref-miss (local.get $a) (local.get $result))
      (return_call $native-primary-apply-ready (local.get $function)
        (call $cons2 (local.get $a) (local.get $result) (ref.null eq)))))
  ;; The checkpoint can change array shape or backing. Read both live.
  #@(local.set $result (call $array-rank1-integer-element64
    (local.get $a) (local.get $subscript) (ref.null eq) (i32.const 0)))
  #@(if (ref.is_null (local.get $result))
    (then (return_call $native-aref-scalar-miss
      (local.get $a) (local.get $function) (local.get $subscript) (local.get $normalize))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-aref-scalar-miss
    (($a :nullable-object) ($function :nullable-object) ($subscript i64) ($normalize i32)) (externref)
  (:locals ($result :nullable-object) ($index i32))
  #@(local.set $index (call $array-rank1-index64
    (call $array-rank1-dimension (local.get $a)) (local.get $subscript)))
  #@(if (i32.ge_s (local.get $index) (i32.const 0))
    (then
      (local.set $result (call $array-raw-element (local.get $a) (local.get $index)
        (ref.null eq) (i32.const 0))))
    (else
      ;; Ordinary application owns the rank/index errors and the frame.
      ;; Only here does the original scalar snapshot need its Lisp box.
      (call $array-check-raw-read-miss (local.get $a))
      (local.set $result (call $apply-ready (local.get $function)
        (call $cons2 (local.get $a) (call $native-aref-scalar-index (local.get $subscript) (local.get $normalize))
          (ref.null eq))))))
  #@(drop (call $native-checked-value (extern.convert_any (local.get $result))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $result)))

(define-runtime-function $native-packed-map4
    (($type externref) ($callback externref) ($a externref) ($b externref)) (externref)
  (:export-raw "native-packed-map4")
  (:locals ($left :nullable-object) ($right :nullable-object) ($function :nullable-object)
           ($result :nullable-object) ($kind i32) ($count i32) ($id i32)
           ($spec :nullable-object) ($element :nullable-object) ($size :nullable-object) ($head :nullable-object)
           ($opcode i32) ($scale i32) ($bits i32) ($width i32) ($requested i32) ($units i32) ($numeric i64))
  #@(block $miss
    (local.set $spec (call $native-checked-value (local.get $type)))
    (local.set $function (call $native-checked-designator (local.get $callback)))
    (local.set $left (call $native-checked-value (local.get $a)))
    (local.set $right (call $native-checked-value (local.get $b)))
    (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (local.get $left))))
    (local.set $kind (call $packed-kind (local.get $left)))
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $packed-vector) (local.get $right))))
    (br_if $miss (i32.ne (local.get $kind) (call $packed-kind (local.get $right))))
    (br_if $miss (i32.eqz (call $array-numeric-request-p (local.get $kind) (i32.const 4))))
    ;; Both packed headers, dimensions and backing stores were checked at ingress.
    (local.set $count ,(wat-unsigned-min '(call $packed-length (local.get $left)) '(call $packed-length (local.get $right))))
    (local.set $width (array.get $digits (global.get $array-widths) (local.get $kind)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $spec))))
    (local.set $head (call $car (local.get $spec)))
    (local.set $spec (call $cdr (local.get $spec)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $spec))))
    (local.set $element (call $car (local.get $spec)))
    (local.set $spec (call $cdr (local.get $spec)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $element))))
    (br_if $miss (i32.eqz (ref.eq (call $car (local.get $element))
      (call $symbol (select (i32.const ,(runtime-symbol-id 'signed-byte))
        (i32.const ,(runtime-symbol-id 'unsigned-byte)) (i32.lt_s (local.get $width) (i32.const 0)))))))
    (local.set $element (call $cdr (local.get $element)))
    (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $element))))
    (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $element)))))
    (local.set $element (call $car (local.get $element)))
    ,(wat-decode-scalar-integer '$element '$numeric '$miss)
    (br_if $miss (i64.ge_u (i64.sub (local.get $numeric) (i64.const 1)) (i64.const 128)))
    (local.set $requested (i32.wrap_i64 (local.get $numeric)))
    ;; A width between two target specializations upgrades to the larger one.
    ;; Read lower endpoints generated from the same target rules as MAKE-ARRAY.
    (br_if $miss (i32.gt_u (local.get $requested)
      (select (i32.sub (i32.const 0) (local.get $width)) (local.get $width) (i32.lt_s (local.get $width) (i32.const 0)))))
    (br_if $miss (i32.lt_u (local.get $requested)
      (array.get $digits (global.get $packed-map-min-widths) (local.get $kind))))
    (if (ref.is_null (local.get $spec))
      (then (br_if $miss (i32.eqz (ref.eq (local.get $head) (call $symbol (i32.const ,(runtime-symbol-id 'vector)))))))
      (else
        (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $spec))))
        (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $spec)))))
        (local.set $size (call $car (local.get $spec)))
        (if (i32.eqz (ref.eq (local.get $head) (call $symbol (i32.const ,(runtime-symbol-id 'vector)))))
          (then
            (br_if $miss (i32.eqz (i32.or
              (ref.eq (local.get $head) (call $symbol (i32.const ,(runtime-symbol-id 'array))))
              (ref.eq (local.get $head) (call $symbol (i32.const ,(runtime-symbol-id 'simple-array)))))))
            (if (ref.test (ref $cons) (local.get $size))
              (then
                (br_if $miss (i32.eqz (ref.is_null (call $cdr (local.get $size)))))
                (local.set $size (call $car (local.get $size))))
              (else
                ,(wat-decode-scalar-integer '$size '$numeric '$miss)
                (br_if $miss (i64.ne (local.get $numeric) (i64.const 1)))
                (local.set $size (call $symbol (i32.const ,(runtime-symbol-id '*))))))))
        (if (i32.eqz (ref.eq (local.get $size) (call $symbol (i32.const ,(runtime-symbol-id '*)))))
          (then
            ,(wat-decode-scalar-integer '$size '$numeric '$miss)
            (br_if $miss (i64.ne (local.get $numeric) (i64.extend_i32_u (local.get $count))))))))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $function))))
    (local.set $id (i32.sub (struct.get $obj $n (ref.cast (ref $obj) (local.get $function))) (i32.const 1)))
    (br_if $miss (i32.ge_u (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'logand)))
      (i32.const ,(length *binary-integer-bit-operations*))))
    (br_if $miss (i32.eqz (ref.eq (local.get $function)
      (array.get $objects (global.get $canonical-builtin-functions) (i32.shl (local.get $id) (i32.const 1))))))
    (local.set $opcode ,(wat-integer-bit-operation
      `(i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'logand))) *binary-integer-bit-operations*))
    (br_if $miss (i32.and (i32.and (local.get $opcode) (i32.const 1)) (i32.ge_s (local.get $width) (i32.const 0))))
    (local.set $scale (call $array-kind-scale (local.get $kind)))
    (br_if $miss (i32.gt_u (local.get $count) (i32.shr_u (i32.const -1) (local.get $scale))))
    (local.set $bits (i32.shl (local.get $count) (local.get $scale)))
    ;; One entry observation and one unit per result block for each of its
    ;; initialization and transform. An insufficient budget or a pending
    ;; interrupt enters ordinary MAP with the original budget and values.
    ;; No service, guest call or host callback separates a debit and return.
    (local.set $units (i32.add (i32.const 1) (i32.shl
      (call $array-block-count (local.get $count) (local.get $scale)) (i32.const 1))))
    ,(native-bounded-work-debit-wat '(local.get $units))
    (if (i32.eq (local.get $bits) (i32.const 128))
      (then (local.set $result (struct.new $packed-vector (i32.const 0) (local.get $count) (local.get $kind)
        (array.new_fixed $array-blocks 1 (call $boole-block (local.get $opcode)
          (array.get $array-blocks (call $packed-blocks (local.get $left)) (i32.const 0))
          (array.get $array-blocks (call $packed-blocks (local.get $right)) (i32.const 0)))))))
      (else
        (local.set $result (call $packed-new (local.get $kind) (local.get $count) (i64x2.splat (i64.const 0))))
        (call $bit-array-aligned (local.get $opcode)
          (call $packed-blocks (local.get $left)) (call $packed-blocks (local.get $right))
          (call $packed-blocks (local.get $result)) (i32.const 0) (i32.const 0) (i32.const 0) (local.get $bits))))
    (call $clear-values)
    (return (extern.convert_any (local.get $result))))
  #@(return_call $native-call4 (extern.convert_any (call $standard-function-code (i32.const ,(1+ (runtime-symbol-id 'map)))) )
    (local.get $type) (local.get $callback) (local.get $a) (local.get $b)))

(define-runtime-function $native-standard-call4
    (($code i32) ($a externref) ($b externref) ($c externref) ($d externref)) (externref)
  (:export-raw "native-standard-call4")
  (:locals ($integer-result :nullable-object) ($function-object :nullable-object) ($bindings (ref $objects)) ($binding :nullable-object)
           ($id i32) ($direct-result :nullable-object))
  (fixed-input-character-call-wat 4 :standard)
  (native-short-integer-call-wat '($a $b $c $d) :standard :primary 2)
  (native-ranked-ingress-wat 3 nil t)
  #@(drop (call $native-checked-value (local.get $a)))
  #@(drop (call $native-checked-value (local.get $b)))
  #@(drop (call $native-checked-value (local.get $c)))
  #@(drop (call $native-checked-value (local.get $d)))
  #@(local.set $function-object (call $standard-function-code (local.get $code)))
  ;; A callback may change the operands' header tags. The active call
  ;; checks all live operands and the selected callable after its checkpoint.
  #@(if (global.get $thread-active)
    (then (return_call $native-call4 (extern.convert_any (local.get $function-object))
      (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $function-object))) :malformed-form)
  #@(return_call $native-call4-ready (local.get $function-object) (extern.convert_any (local.get $function-object))
    (local.get $a) (local.get $b) (local.get $c) (local.get $d)))

(defun $native-value-arguments-cl ()
  (runtime-function-definition '$native-value-arguments-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$native-value-arguments-cl 'miricl-runtime:flatten-value-groups))))

(define-runtime-function $native-value-arguments (($groups externref)) (:nullable-object)
  #@(call $check-apply-list ,(native-object '(local.get $groups)))
  #@(call $native-value-arguments-cl ,(native-object '(local.get $groups))))

(define-runtime-function $native-multiple-value-call
    (($environment externref) ($function externref) ($groups externref)) (externref)
  (:export-raw "native-multiple-value-call")
  #@(return_call $native-multiple-value-call-mode
    (local.get $environment) (local.get $function) (local.get $groups) (i32.const 0)))

(define-runtime-function $native-multiple-value-call-mode
    (($environment externref) ($function externref) ($groups externref) ($ieee i32)) (externref)
  (:locals ($values :nullable-object))
  #@(local.set $values (call $value-list (call $apply-mode (call $native-checked-designator (local.get $function))
    (call $native-value-arguments (local.get $groups)) (local.get $ieee))))
  #@(call $clear-values)
  #@(extern.convert_any (local.get $values)))

(defun native-ieee-packet-wat (&optional code)
  ;; Poll after ingress, before APPLY selects the debugger envelope
  ;; and supplies the second checkpoint.
  (runtime-wat-sequence
    (if code "" (native-ieee-checked-packet-wat t))
    #@(if ,(if code `(i32.and (global.get $thread-active) (i32.eqz ,code))
                    '(global.get $thread-active))
      (then (call $thread-checkpoint)))
    #@(call $apply-mode (local.get $name) (local.get $args) (i32.const 1))))

(defun native-ieee-dispatch-wat (&optional code)
  ;; Tail dispatch owns the first checkpoint and invokes the actual wrapper.
  (runtime-wat-sequence
    #@(if (i32.and (local.get $flags) (i32.const 2))
      ;; Exact wrappers validated every operand and the name immediately
      ;; before allocating the private packet. General ingress can traverse
      ;; lists or flatten groups, so retain its checks after that work.
      (then (return_call $native-tail-dispatch-mode
        ,(if code '(call $native-checked-designator (extern.convert_any (local.get $name))) '(local.get $name))
        ,(if code '(call $native-checked-object (extern.convert_any (local.get $args))) '(local.get $args))
        (i32.const 0) (i32.const 1))))
    (native-ieee-packet-wat code)))

(defun native-masked-local-slots-wat ()
  (loop for name in '($a $b $c $d) for index from 0 collect
        `(select (result (ref null eq)) (local.get ,name) (ref.null eq)
           (i32.and (local.get $usage) (i32.const ,(ash 1 index))))))

;; A resident hit identifies the worker without calling the host. A
;; displaced owner must take the regular attachment check.
(defun native-scalar-resident-p-wat ()
  '(ref.eq (local.get $scalar)
    (array.get $objects (global.get $native-scalar-owners)
      (i32.and (struct.get $native-scalar-function $slot (local.get $scalar)) (i32.const 63)))))

;; Exact computed calls and short APPLY have checked A..D and supplied
;; NIL padding. The caller has ruled out debugging and tested NAME's
;; physical type. Only the paired frame can defer authentication until
;; both names are live. Selection itself must never call the host.
(defun native-short-scalar-wat (count units &optional (result :external))
  (runtime-wat-sequence
    #@(local.set $scalar (ref.cast (ref $native-scalar-function) (local.get $name)))
    #@(br_if $miss (i32.eqz (ref.is_null (struct.get $native-function $direct (local.get $scalar)))))
    (if (eq result :spread) ""
      #@(br_if $miss (i32.eqz ,(native-scalar-resident-p-wat))))
    (native-bounded-work-debit-wat `(i32.const ,units))
    #@(return_call ,(ecase result
                      (:capture '$native-scalar-captured)
                      (:full '$native-scalar-full)
                      (:spread '$native-scalar-spread)
                      (:external '$native-scalar-apply-ready))
      (local.get $scalar) (local.get ,count) (local.get $a) (local.get $b) (local.get $c)
      (local.get $d) (ref.null eq)
      ,@(when (eq result :spread) '((local.get $outer)))
      ,@(unless (member result '(:full :capture)) '((local.get $flags))))))

;; Primary callers know their exact width. Complete and projected groups
;; each use one worker for all widths and the same direct entry checks.
(defun native-ieee-worker-wat (width &optional captured)
  (let* ((count (or width 4))
         (slots (append (subseq (native-masked-local-slots-wat) 0 count)
                        (make-list (- 4 count) :initial-element '(ref.null eq)))))
    (wat-fragment #@(block $miss
      ,@(unless captured
          (list (list 'br_if '$miss
                      (if width '(i32.ne (local.get $flags) (i32.const 1)) '(local.get $flags)))))
      (local.set $body (br_on_null $miss (call $callback-entry (local.get $name)
        ,(if width `(i32.const ,width) '(local.get $count)))))
      (local.set $code (ref.as_non_null (struct.get $native-function $direct (local.get $body))))
      ;; Usage zero includes every argument. Unused padding is already NIL.
      ;; A mismatched attachment stays with NATIVE-NARROW-ENTRY inside its frame.
      (local.set $usage (i32.sub (call $native-code-usage (local.get $code)) (i32.const 1)))
      ;; Commit only when neither checkpoint can service work.
      ,(native-bounded-work-debit-wat '(i32.const 2))
      ,(cond (captured `(return_call $native-ordinary-captured (local.get $body) ,@slots))
             (width (native-ordinary-primary-call-wat '$body slots))
             (t `(return_call $native-ordinary-list (local.get $body) ,@slots)))))))

;; Check operands, then the designator, before validating FLAGS. A failed
;; primary probe passes the original checked locals without a partial debit.
(defun native-exact-ieee-wat (arguments)
  (let* ((count (length arguments))
         (slots (subseq '($a $b $c $d) 0 count)))
    (runtime-wat-sequence
      (runtime-wat-forms (loop for slot in slots for check in (native-checked-operands-wat arguments)
                               collect `(local.set ,slot ,check)))
      #@(local.set $name (call $native-checked-designator (local.get $function)))
      (native-ieee-worker-wat count)
      #@(return_call $native-exact-ieee (i32.const ,count)
        ,@(loop for slot in slots collect `(local.get ,slot))
        ,@(make-list (- 4 count) :initial-element '(ref.null eq))
        (local.get $name) (local.get $flags)))))

(defmacro define-native-exact-ieee (name export arguments)
  (let ((raw (subseq '($arg0 $arg1 $arg2 $arg3) 0 (length arguments))))
    `(define-runtime-function ,name
         (($function externref) ,@(loop for arg in raw collect `(,arg externref)) ($flags i32)) (externref)
       (:export-raw ,export)
       (:locals ,@(loop for arg in arguments collect `(,arg :nullable-object))
                ($name :nullable-object) ($body (ref $native-function)) ($code (ref $native-direct-code))
                ($usage i32))
       (native-exact-ieee-wat ',raw))))

(define-native-exact-ieee $native-ieee0 "native-ieee0" ())
(define-native-exact-ieee $native-ieee1 "native-ieee1" ($a))
(define-native-exact-ieee $native-ieee2 "native-ieee2" ($a $b))
(define-native-exact-ieee $native-ieee3 "native-ieee3" ($a $b $c))
(define-native-exact-ieee $native-ieee4 "native-ieee4" ($a $b $c $d))

;; The private selector reads this same slot before any poll or callout.
(defun native-canonical-apply-wat ()
  (wat-fragment #@(array.get $objects (global.get $canonical-builtin-functions)
    (i32.const ,(* 2 (runtime-symbol-id 'apply))))))

;; Only prepay observations that cannot service work. The paired path
;; retains its two observations. A failed gate leaves all operands live.
(defun native-ieee-apply-wat ()
  (wat-fragment #@(block $miss
    (br_if $miss (i32.eqz (ref.eq (local.get $name) ,(native-canonical-apply-wat))))
    (br_if $miss (i32.lt_u (local.get $count) (i32.const 2)))
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.ne (call $native-function-header-code (local.get $name))
      (i32.const ,(1+ (runtime-symbol-id 'apply)))))
    ,(native-bounded-work-debit-wat
       '(select (i32.const 1) (i32.const 2) (i32.eq (local.get $flags) (i32.const 2))))
    (if (i32.eq (local.get $flags) (i32.const 2))
      (then (return_call $native-ieee-apply-tail (local.get $count)
        (local.get $a) (local.get $b) (local.get $c) (local.get $d))))
    (return_call $native-ieee-apply-ready
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)
      (i32.or (i32.shl (local.get $count) (i32.const 2)) (local.get $flags))))))

;; A direct global CL:APPLY reference has no caller-owned symbol slot.
;; WIDTH occupies the bits above the ordinary exact IEEE result flags.
(define-runtime-function $native-ieee-apply
    (($arg0 externref) ($arg1 externref) ($arg2 externref) ($arg3 externref) ($flags i32)) (externref)
  (:export-raw "native-ieee-apply")
  (:locals ($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
           ($name :nullable-object))
  #@(local.set $count (i32.shr_u (local.get $flags) (i32.const 2)))
  #@(local.set $flags (i32.and (local.get $flags) (i32.const 3)))
  (wat-fail-when #@(i32.or (i32.gt_u (i32.sub (local.get $count) (i32.const 2)) (i32.const 2))
    (i32.eq (local.get $flags) (i32.const 3))) :malformed-form)
  #@(local.set $a (call $native-checked-value (local.get $arg0)))
  #@(local.set $b (call $native-checked-value (local.get $arg1)))
  #@(local.set $c (call $native-checked-value (local.get $arg2)))
  #@(local.set $d (call $native-checked-value (local.get $arg3)))
  (wat-fail-when #@(i32.or
    (i32.and (i32.lt_u (local.get $count) (i32.const 3)) (i32.eqz (ref.is_null (local.get $c))))
    (i32.and (i32.lt_u (local.get $count) (i32.const 4)) (i32.eqz (ref.is_null (local.get $d)))))
    :malformed-form)
  #@(local.set $name (array.get $objects (struct.get $symbol-index $dense (global.get $standard-function-bindings))
    (i32.const ,(runtime-symbol-id 'apply))))
  #@(if (ref.is_null (local.get $name))
    (then (local.set $name (call $standard-function-code (i32.const ,(1+ (runtime-symbol-id 'apply)))))))
  #@(local.set $name (call $native-checked-designator (extern.convert_any (local.get $name))))
  (native-ieee-apply-wat)
  #@(return_call $native-exact-ieee (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d) (local.get $name) (local.get $flags)))

(defun native-ieee-rounding-wat (&optional captured)
  (assert (loop for f in '(floor ceiling truncate round ffloor fceiling ftruncate fround)
                for id from (runtime-symbol-id 'floor) always (= id (runtime-symbol-id f))))
  ;; The exact caller has already checked each supplied operand, the function
  ;; and FLAGS. Do not retain selection or spend any credit on a miss.
  (wat-fragment #@(block $miss
    (br_if $miss (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 1)))
    (br_if $miss (i32.eq (local.get $flags) (i32.const 2)))
    (br_if $miss (global.get $debug-evaluating))
    (local.set $id (call $native-builtin-id (local.get $name)))
    (local.set $round-op (i32.sub (local.get $id) (i32.const ,(runtime-symbol-id 'floor))))
    (br_if $miss (i32.gt_u (local.get $round-op) (i32.const 7)))
    (br_if $miss (ref.test (ref $native-function) (local.get $name)))
    (br_if $miss (i32.eqz (ref.eq (local.get $name)
      (array.get $objects (global.get $canonical-builtin-functions)
        (i32.shl (local.get $id) (i32.const 1))))))
    (block $done (result (ref null eq) (ref eq))
      (block $float
        (br_if $float (i32.eqz (ref.test (ref i31) (local.get $a))))
        (local.set $divisor (i32.const 1))
        (if (i32.eq (local.get $count) (i32.const 2))
          (then
            (br_if $float (i32.eqz (ref.test (ref i31) (local.get $b))))
            (local.set $divisor (i31.get_s (ref.cast (ref i31) (local.get $b))))
            (br_if $miss (i32.eqz (local.get $divisor)))))
        ;; The regular exact IEEE packet path pays CALL and APPLY before
        ;; reaching the signed leaf. Its full result is a two-element list.
        ,(native-bounded-work-debit-wat '(i32.const 2))
        (call $rounding-i31-pair (i31.get_s (ref.cast (ref i31) (local.get $a)))
          (local.get $divisor) (i32.and (local.get $round-op) (i32.const 3))
          (i32.shr_u (local.get $round-op) (i32.const 2)))
        (br $done))
      (call $rounding-float-pair (local.get $a)
        (select (result (ref null eq)) (ref.i31 (i32.const 1)) (local.get $b)
          (i32.eq (local.get $count) (i32.const 1)))
        (i32.and (local.get $round-op) (i32.const 3))
        (i32.shr_u (local.get $round-op) (i32.const 2))
        (i32.const 1) (local.get $flags)))
    (local.set $remainder) (local.set $result)
    (br_if $miss (ref.is_null (local.get $result)))
    ,@(if captured
          '((return_call $native-fixed-captured-result
              (call $two-values (local.get $result) (local.get $remainder))))
          '((if (i32.eqz (local.get $flags))
              (then (local.set $result (call $cons2
                (local.get $result) (local.get $remainder) (ref.null eq)))))
            (call $clear-values)
            (return (extern.convert_any (local.get $result))))))))

(define-runtime-function $native-exact-ieee
    (($count i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
     ($name :nullable-object) ($flags i32)) (externref)
  (:locals ($body (ref $native-function)) ($code (ref $native-direct-code)) ($usage i32)
           ($scalar (ref $native-scalar-function))
           ($round-op i32) ($divisor i32) ($remainder :object)
           ($args :nullable-object) ($result :nullable-object) ($id i32) ($mapping i32))
  (wat-fail-when #@(i32.gt_u (local.get $flags) (i32.const 2)) :malformed-form)
  #@(local.set $result (block $ready (result (ref null eq))
    ,(native-ieee-worker-wat nil)
    (block $miss
      (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $name))))
      (br_if $miss (i32.or (global.get $debug-evaluating) (i32.eq (local.get $flags) (i32.const 2))))
      ,(native-short-scalar-wat '$count 2))
    ,(native-ieee-rounding-wat)
    ,(fixed-structure-call-wat '(local.get $name) '(local.get $count) 2 :ieee)
    ,(fixed-object-query-wat '$name 2 :ieee t)
    ,(native-ieee-apply-wat)
    ,(native-fixed-list-map-wat :ieee)
    ;; Reconsider dispatch after service with all original operands.
    (local.set $args (call $generic-recent-small-packet (local.get $count)
      (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
    (if (i32.ne (local.get $flags) (i32.const 2))
      (then (br_on_non_null $ready (call $native-ieee-number-packet
        (local.get $name) (local.get $args) (i32.const 0)))))
    ,(native-ieee-dispatch-wat)))
  (native-ieee-result-wat))

;; Check all raw inputs before using the live descriptor and its usage mask.
(define-runtime-function $native-ieee-captured
    (($function externref) ($arg0 externref) ($arg1 externref) ($arg2 externref) ($arg3 externref) ($count i32))
    (externref externref externref externref i32)
  (:export-raw "native-ieee-captured")
  (:locals ($name :nullable-object) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)
           ($body (ref $native-function)) ($code (ref $native-direct-code)) ($usage i32))
  (runtime-wat-forms
    (loop for slot in '($a $b $c $d)
          for check in (native-checked-operands-wat '($arg0 $arg1 $arg2 $arg3))
          collect (list 'local.set slot check)))
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  (wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 4)) :malformed-form)
  #@(block $padded
    ,@(loop for slot in '($d $c $b $a) for width downfrom 4
            append (list `(br_if $padded (i32.eq (local.get $count) (i32.const ,width)))
                         (wat-fail-when #@(i32.eqz (ref.is_null (local.get ,slot))) :malformed-form))))
  (native-ieee-worker-wat nil t)
  #@(return_call $native-ieee-captured-miss (local.get $name) (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d)))

;; Tail-transfer the fallback so its scalar and numeric probes do not
;; enlarge the ordinary call frame. Neither checkpoint has run on a miss.
;; The zero-initialized flags local requests both rounding results.
(define-runtime-function $native-ieee-captured-miss
    (($name :nullable-object) ($count i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
    (externref externref externref externref i32)
  (:locals ($scalar (ref $native-scalar-function)) ($args :nullable-object)
           ($round-op i32) ($divisor i32) ($remainder :object) ($id i32) ($flags i32) ($result :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $native-scalar-function) (local.get $name))))
    ,(native-short-scalar-wat '$count 2 :capture))
  (native-ieee-rounding-wat t)
  (fixed-object-query-wat '$name 2 :capture t)
  ;; APPLY-MODE chooses the debugger after CALL's checkpoint.
  #@(local.set $args (call $generic-recent-small-packet (local.get $count)
    (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
  #@(return_call $native-fixed-captured-result
    (block $ready (result (ref null eq))
      (br_on_non_null $ready (call $native-ieee-number-packet
        (local.get $name) (local.get $args) (i32.const 0)))
      ,(native-ieee-packet-wat))))

;; The tag and float payload are immutable. Like CHECKED-NUMERIC-LAYOUT,
;; accept ordinary float headers but exclude conflicting integer storage.
;; A zero kind leaves all other representations to ordinary ingress.
(define-runtime-function $native-real-scalar (($arg (ref null any))) (f64 i32)
  (:locals ($header (ref $obj)) ($kind i32) ($value f64))
  #@(if (ref.test (ref i31) (local.get $arg))
    (then (return (f64.convert_i32_s (i31.get_s (ref.cast (ref i31) (local.get $arg)))) (i32.const 1))))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $arg))))
    (local.set $header (ref.cast (ref $obj) (local.get $arg)))
    (local.set $kind ,(wat-header-kind '(local.get $header)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $kind) (i32.const 3)) (i32.const 1)))
    (br_if $miss (ref.test (ref $fixnum) (local.get $header)))
    (local.set $value (struct.get $obj $f (local.get $header)))
    ;; A foreign single header can hold a wider finite value. Its normal
    ;; conversion may round or signal. NaNs and infinities can propagate.
    (if (i32.eq (local.get $kind) (i32.const 3))
      (then (br_if $miss (i32.and (call $finite-float-value-p (local.get $value))
        (f64.ne (local.get $value) (f64.promote_f32 (f32.demote_f64 (local.get $value))))))))
    (return (local.get $value) (local.get $kind)))
  #@(f64.const 0) #@(i32.const 0))

;; One arithmetic term, with the imaginary part that PART would supply for
;; a real. Accept only actual floats of one precision in a complex. A raw
;; caller can supply a private array, a cyclic pair, or a forged fixnum.
(define-runtime-function $native-number-scalar (($arg (ref null any))) (f64 f64 i32 i32)
  (:locals ($header (ref $obj)) ($kind i32) ($x f64) ($y f64))
  #@(block $real
    (br_if $real (i32.eqz (ref.test (ref $obj) (local.get $arg))))
    (local.set $header (ref.cast (ref $obj) (local.get $arg)))
    (br_if $real (i32.ne ,(wat-header-kind '(local.get $header)) (i32.const 5)))
    (block $miss
      (br_if $miss (ref.test (ref $fixnum) (local.get $header)))
      (call $native-real-scalar (struct.get $obj $a (local.get $header)))
      (local.set $kind) (local.set $x)
      (br_if $miss (i32.lt_u (local.get $kind) (i32.const 3)))
      (call $native-real-scalar (struct.get $obj $b (local.get $header)))
      (br_if $miss (i32.ne (local.get $kind))) (local.set $y)
      (return (local.get $x) (local.get $y) (local.get $kind) (i32.const 1)))
    (return (f64.const 0) (f64.const 0) (i32.const 0) (i32.const 0)))
  #@(call $native-real-scalar (local.get $arg))
  #@(local.set $kind) #@(local.set $x)
  #@(local.get $x)
  #@(select (f64.const 0) (f64.copysign (f64.const 0) (local.get $x)) (i32.eq (local.get $kind) (i32.const 1)))
  #@(local.get $kind) #@(i32.const 0))

;; A zero status leaves the original operand for full dispatch. Mode 1
;; preserves the physical integer tier, including a small boxed result.
;; In float modes bit 3 permits immediate conversion and exact widening
;; only with an actual witness of the selected precision. No call can
;; service or signal.
(define-runtime-function $native-float-source (($input externref) ($mode i32)) (i64 i32)
  (:export-raw "native-float-source")
  (:locals ($x f64) ($kind i32) ($precision i32) ($object (ref eq)))
  #@(block $miss
    (if (i32.eq (local.get $mode) (i32.const 1))
      (then
        (br_if $miss (i32.eqz (ref.test (ref eq) (any.convert_extern (local.get $input)))))
        (local.set $object (ref.cast (ref eq) (any.convert_extern (local.get $input))))
        (call $decode-scalar-integer (local.get $object))
        (br_if $miss)
        (return (select (i32.const 1) (i32.const 2) (ref.test (ref i31) (local.get $object))))))
    (local.set $precision (i32.and (local.get $mode) (i32.const -9)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $precision) (i32.const 3)) (i32.const 1)))
    (call $native-real-scalar (any.convert_extern (local.get $input)))
    (local.set $kind) (local.set $x)
    (if (i32.ne (local.get $kind) (local.get $precision))
      (then
        (br_if $miss (i32.eq (local.get $mode) (local.get $precision)))
        ;; The scalar reader returns 0, 1, 3 or 4. Reject 0 and wider values.
        (br_if $miss (i32.ge_u (i32.sub (local.get $kind) (i32.const 1)) (local.get $precision)))
        (local.set $x (call $checked-float (local.get $precision) (local.get $x)))))
    (return (i64.reinterpret_f64 (local.get $x)) (i32.const 1)))
  #@(i64.const 0) #@(i32.const 0))

;; The selected fixed operation has already consumed every operand.
;; Refuse service before committing so the ordinary call can still use
;; every original argument. Only the named IEEE checkpoint is prepaid.
(define-runtime-function $native-float-checkpoint (($code i32)) (i32)
  (:export-raw "native-float-checkpoint")
  (:locals ($name :nullable-object))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.and
      (i32.gt_u (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+)))) (i32.const 3))
      (i32.ne (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'abs))))))
    (local.set $name (array.get $objects (struct.get $symbol-index $dense
      (global.get $standard-function-bindings)) (i32.sub (local.get $code) (i32.const 1))))
    ,@(native-short-arithmetic-owner-wat '(local.get $name) :known-code t)
    ,(native-bounded-work-debit-wat '(i32.const 1))
    (call $clear-values)
    (return (i32.const 1)))
  #@(i32.const 0))

;; INDEX is the first non-scalar slot of a packet whose shape, arithmetic
;; code and owner have already been checked. The prefix before INDEX is
;; either an immediate integer or a rounded real in X. No service occurs
;; until ordinary ingress on a miss, so all borrowed slots are still live.
(define-runtime-function $native-ieee-complex-packet
    (($packet (ref $objects)) ($count i32) ($units i32) ($op i32) ($index i32) ($kind i32) ($x f64))
    (:nullable-object)
  (:locals ($other i32) ($y f64) ($xi f64) ($yi f64))
  #@(block $miss
    (if (local.get $index)
      (then
        (if (i32.ne (local.get $kind) (i32.const 1))
          (then (local.set $xi (f64.copysign (f64.const 0) (local.get $x))))))
      (else
        (call $native-number-scalar (array.get $objects (local.get $packet) (i32.const 0)))
        (br_if $miss (i32.eqz)) (local.set $kind) (local.set $xi) (local.set $x)
        (local.set $index (i32.const 1))))
    (if (i32.eq (local.get $count) (i32.const 1))
      (then
        (if (i32.eq (local.get $op) (i32.const 1))
          (then (local.set $x (f64.neg (local.get $x))) (local.set $xi (f64.neg (local.get $xi)))))
        (if (i32.eq (local.get $op) (i32.const 3))
          (then
            (call $complex-float-quotient (f64.const 1) (f64.const 0) (local.get $x) (local.get $xi))
            (br_if $miss (i32.eqz)) (local.set $xi) (local.set $x))))
      (else
        (loop $next
          ;; The first unrecognized slot must be complex for this probe
          ;; to succeed. Every later floating result remains complex.
          (call $native-number-scalar (array.get $objects (local.get $packet) (local.get $index)))
          (drop) (local.set $other) (local.set $yi) (local.set $y)
          ,(native-ieee-float-step-wat :complex)
          (br_if $next (i32.lt_u (local.tee $index (i32.add (local.get $index) (i32.const 1))) (local.get $count))))))
    ,(native-bounded-work-debit-wat '(local.get $units))
    (call $clear-values)
    (if (i32.gt_u (local.get $op) (i32.const 3))
      (then (return_call $float (local.get $kind) (call $hypotenuse (local.get $x) (local.get $xi)))))
    (return_call $box-float-complex (local.get $kind) (local.get $x) (local.get $xi)))
  #@(ref.null eq))

;; Only a raw packet of one through eight terms can be borrowed. Finish
;; every read before committing the named APPLY or computed CALL and APPLY.
;; A miss leaves all arguments, values and work credit for ordinary ingress.
(define-runtime-function $native-ieee-number-packet
    (($name :nullable-object) ($raw (ref null any)) ($code i32)) (:nullable-object)
  (:locals ($packet (ref $objects)) ($count i32) ($units i32) ($op i32)
           ($kind i32) ($other i32) ($x f64) ($y f64) ($index i32))
  #@(block $miss
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $raw))))
    (local.set $packet (ref.cast (ref $objects) (local.get $raw)))
    (local.set $count (array.len (local.get $packet)))
    (br_if $miss (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 7)))
    (local.set $units (i32.add (i32.const 1) (i32.eqz (local.get $code))))
    (if (i32.eqz (local.get $code))
      (then (local.set $code (call $native-function-header-code (local.get $name)))))
    (local.set $op (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+)))))
    (if (i32.gt_u (local.get $op) (i32.const 3))
      (then
        (br_if $miss (i32.ne (local.get $code) (i32.const ,(1+ (runtime-symbol-id 'abs)))))
        (br_if $miss (i32.ne (local.get $count) (i32.const 1)))))
    ,@(native-short-arithmetic-owner-wat '(local.get $name) :known-code t)
    (block $complex
      (call $native-real-scalar (array.get $objects (local.get $packet) (i32.const 0)))
      (local.set $kind) (local.set $x)
      (br_if $complex (i32.eqz (local.get $kind)))
      (if (i32.eq (local.get $count) (i32.const 1))
        (then
          (if (i32.eq (local.get $op) (i32.const 1))
            (then (local.set $x (f64.neg (local.get $x)))))
          (if (i32.gt_u (local.get $op) (i32.const 3))
            (then (local.set $x (f64.abs (local.get $x)))))
          (if (i32.eq (local.get $op) (i32.const 3))
            (then
              (br_if $miss (i32.eq (local.get $kind) (i32.const 1)))
              (local.set $x (call $float-binary (local.get $op) (local.get $kind) (f64.const 1) (local.get $x))))))
        (else
          (local.set $index (i32.const 1))
          (loop $next
            (call $native-real-scalar (array.get $objects (local.get $packet) (local.get $index)))
            (local.set $other) (local.set $y)
            ,(native-ieee-float-step-wat :packet)
            (br_if $next (i32.lt_u (local.tee $index (i32.add (local.get $index) (i32.const 1))) (local.get $count))))))
      ,(native-bounded-work-debit-wat '(local.get $units))
      (call $clear-values)
      ;; Only unary identity, negation or ABS of a signed i31 reaches INT.
      ;; Its magnitude fits i32 even when negation promotes out of i31.
      (if (i32.eq (local.get $kind) (i32.const 1))
        (then (return_call $int (i32.trunc_f64_s (local.get $x)))))
      (return_call $float (local.get $kind) (local.get $x)))
    (return_call $native-ieee-complex-packet (local.get $packet) (local.get $count) (local.get $units)
      (local.get $op) (local.get $index) (local.get $kind) (local.get $x)))
  #@(ref.null eq))

;; Bit 2 selects MULTIPLE-VALUE-CALL groups. Other calls supply an argument
;; packet. A fixed standard identity replaces only the dropped designator.
(define-runtime-function $native-ieee-call
    (($function externref) ($arguments externref) ($code i32) ($flags i32)) (externref)
  (:export-raw "native-ieee-call")
  (:locals ($name :nullable-object) ($args :nullable-object) ($result :nullable-object)
           ($packet (ref $objects)) ($count i32) ($i i32) ($head i64) ($terms i64))
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $flags) (i32.const 6))
    (i32.eq (local.get $flags) (i32.const 3))) :malformed-form)
  #@(local.set $name (call $native-checked-designator (local.get $function)))
  #@(local.set $result (block $ready (result (ref null eq))
    (if (local.get $code)
      (then (local.set $name (call $native-checked-designator
        (extern.convert_any (call $standard-function-code (local.get $code)))))))
    ;; Only non-tail named arithmetic skips the computed-call checkpoint
    ;; and has a contiguous, ungrouped argument packet. Borrow its slots
    ;; only before any service. On a miss, ordinary ingress takes a copy.
    (block $miss
      (br_if $miss (i32.gt_u (local.get $flags) (i32.const 1)))
      (br_if $miss (i32.gt_u (i32.sub (local.get $code) (i32.const ,(1+ (runtime-symbol-id '+))))
                            (i32.const 3)))
      (br_if $miss (i32.eqz (ref.test (ref $objects) (any.convert_extern (local.get $arguments)))))
      (local.set $packet (ref.cast (ref $objects) (any.convert_extern (local.get $arguments))))
      (local.set $count (array.len (local.get $packet)))
      (br_if $miss (i32.gt_u (i32.sub (local.get $count) (i32.const 3)) (i32.const 5)))
      ;; Check the two ends first. The sum of seven i31 terms fits in i64.
      ;; For * and / the scan just establishes that every slot is an i31.
      (drop (block $foreign (result (ref null eq))
        (local.set $head (i64.extend_i32_s (i31.get_s (br_on_cast_fail $foreign (ref null eq) (ref i31)
          (array.get $objects (local.get $packet) (i32.const 0))))))
        (local.set $i (i32.sub (local.get $count) (i32.const 1)))
        (loop $next
          (local.set $terms (i64.add (local.get $terms)
            (i64.extend_i32_s (i31.get_s (br_on_cast_fail $foreign (ref null eq) (ref i31)
              (array.get $objects (local.get $packet) (local.get $i)))))))
          (br_if $next (local.tee $i (i32.sub (local.get $i) (i32.const 1)))))
        (br_if $miss (global.get $debug-evaluating))
        ,@(native-short-arithmetic-owner-wat '(local.get $name) :known-code t)
        (if (i32.ge_u (local.get $code) (i32.const ,(1+ (runtime-symbol-id '*))))
          (then
            ;; AUX finishes reading the validated packet before the debit.
            (call $native-short-integer-aux (local.get $code) (local.get $count)
              (i32.const 1) (i32.const 1) (local.get $packet))
            (i32.eqz) (br_if $miss) (local.set $result))
          (else
            ,(native-bounded-work-debit-wat '(i32.const 1))
            (local.set $result ,(native-short-integer-sum-wat))))
        (if (i32.eqz (local.get $flags)) (then (call $clear-values)))
        (br $ready (local.get $result)))))
    (if (i32.le_u (local.get $flags) (i32.const 1))
      (then
        (br_on_non_null $ready (call $native-ieee-number-packet
          (local.get $name) (any.convert_extern (local.get $arguments)) (local.get $code)))
        (if (i32.eqz (local.get $code))
          (then (return_call $native-packet-value (local.get $name) (local.get $arguments)
            (i32.const 3) (local.get $flags))))))
    (local.set $args (if (result (ref null eq)) (i32.and (local.get $flags) (i32.const 4))
      (then (call $native-value-arguments (local.get $arguments)))
      (else ,(native-object '(call $native-ingress-arguments (local.get $arguments))))))
    ,(native-ieee-dispatch-wat '(local.get $code))))
  (native-ieee-result-wat))

(define-runtime-function $native-tail-multiple-value-call
    (($environment externref) ($function externref) ($groups externref)) (externref)
  (:export-raw "native-tail-multiple-value-call")
  #@(return_call $native-tail-call (local.get $function)
    (extern.convert_any (call $native-value-arguments (local.get $groups)))))

(define-runtime-function $native-shared-wide-packet
    (($packet (ref $objects)) ($function externref) ($usage i32)
     ($entry (ref $native-wide-entry))) (externref)
  ;; Each caller has checked exact length and every slot, and clamped
  ;; usage to supplied indices. Neither that transfer nor these reads poll or
  ;; invoke guest code. The function, mask, and entry still describe one owner.
  #@(return_call_ref $native-wide-entry (local.get $function)
    ,@(native-packet-slots-wat 16)
    (local.get $entry)))

;; Sources use the active length, destinations the entire dimension. A
;; forged rank-one header may have an invalid dimension or fill pointer.
(define-runtime-function $native-walk-length (($x :nullable-object) ($capacity i32)) (i64)
  (:locals ($length i32) ($dimension i32))
  #@(local.set $length (call $array-sequence-length (call $checked-vector-value (local.get $x))))
  #@(if (ref.test (ref $array) (local.get $x))
    (then
      (local.set $dimension (call $array-rank1-header-dimension (ref.cast (ref $array) (local.get $x))))
      ,(wat-fail-when #@(i32.or (i32.lt_s (local.get $dimension) (i32.const 0))
        (i32.gt_u (call $array-flags-kind (struct.get $obj $n (ref.cast (ref $array) (local.get $x))))
          (i32.const 38))) :malformed-form)
      (if (local.get $capacity) (then (local.set $length (local.get $dimension))))))
  #@(i64.extend_i32_u (local.get $length)))

(defun native-walk-invalid-wat ()
  (wat-fragment #@(i32.or (i32.gt_u (struct.get $walk $mode (local.get $walk)) (i32.const 4))
    (i32.or (i64.lt_s (struct.get $walk $limit (local.get $walk)) (i64.const 0))
      (i64.gt_u (struct.get $walk $index (local.get $walk))
        (struct.get $walk $limit (local.get $walk)))))))

(define-runtime-function $native-walk-state (($state externref)) ((ref $walk))
  (:locals ($walk (ref $walk)))
  (wat-fail-when #@(i32.eqz (ref.test (ref $walk) (any.convert_extern (local.get $state)))) :malformed-form)
  #@(local.set $walk (ref.cast (ref $walk) (any.convert_extern (local.get $state))))
  (wat-fail-when (native-walk-invalid-wat) :malformed-form)
  #@(local.get $walk))

;; Validate every source before allocating MAP's result. The ordinary
;; constructor owns sized and specialized types and any type expansion.
(define-runtime-function $native-walk-result
    (($type :nullable-object) ($limit i64)) ((ref $walk-output))
  (:locals ($result :nullable-object))
  #@(if (i32.eqz (ref.is_null (local.get $type)))
    (then
      (if (i32.or (ref.eq (local.get $type) (call $symbol (i32.const ,(runtime-symbol-id 'vector))))
                  (ref.eq (local.get $type) (call $symbol (i32.const ,(runtime-symbol-id 'simple-vector)))))
        (then
          ,(wat-fail-when #@(i64.gt_u (local.get $limit) (i64.const 536870910)) :allocation)
          (local.set $result (call $vector-allocate (i32.wrap_i64 (local.get $limit)))))
        (else
          (call $check-type-control-structure (local.get $type))
          (local.set $result (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'make-sequence)))
            (call $cons2 (local.get $type) (call $int64 (local.get $limit)) (ref.null eq))))
          (call $clear-values)))))
  #@(struct.new $walk-output (local.get $result) (local.get $result) (i64.const 0)))

;; A cursor is not a Lisp value. No callback receives it. An opening call
;; validates the input even when a previous cursor has zero remaining items.
;; The final cursor owns the shortest length and advances first. Every step
;; observes the current link or active storage after the preceding callback.
(define-runtime-function $native-walk-open
    (($source externref) ($mode i32) ($other externref)) (externref)
  (:export-raw "native-walk-open")
  (:locals ($x :nullable-object) ($size :nullable-object) ($limit i64) ($n i64)
           ($previous (ref $walk)) ($output (ref null $walk-output)))
  #@(local.set $x (call $native-checked-value (local.get $source)))
  #@(if (i32.eqz (ref.is_null (local.get $other)))
    (then
      (local.set $previous (call $native-walk-state (local.get $other)))
      ,(wat-fail-when #@(i64.ne (struct.get $walk $index (local.get $previous)) (i64.const 0)) :malformed-form)
      (local.set $n (struct.get $walk $limit (local.get $previous)))
      (local.set $output (struct.get $walk $output (local.get $previous)))
      ;; MAP attaches the output to the last input, whose cursor
      ;; already carries the shortest length across all inputs.
      (if (i32.eq (local.get $mode) (i32.const 5))
        (then
          ,(wat-fail-when #@(i32.or (i32.eqz (ref.is_null (local.get $output)))
            (i32.and (i32.ne (struct.get $walk $mode (local.get $previous)) (i32.const 0))
                     (i32.ne (struct.get $walk $mode (local.get $previous)) (i32.const 2)))) :malformed-form)
          (struct.set $walk $output (local.get $previous)
            (call $native-walk-result (local.get $x) (local.get $n)))
          (return (local.get $other))))
      ;; MAP-INTO opens the destination first. Without inputs it supplies
      ;; visits itself. A NIL destination ends the operation immediately.
      (if (i32.eqz (ref.is_null (local.get $output)))
        (then
          ,(wat-fail-when #@(i32.or (i32.ne (local.get $mode) (i32.const 2))
            (i64.ne (struct.get $walk-output $count (local.get $output)) (i64.const 0))) :malformed-form)
          (if (ref.is_null (struct.get $walk-output $target (local.get $output)))
            (then
              ,(wat-fail-when #@(i64.ne (local.get $n) (i64.const 0)) :malformed-form)
              (return (local.get $other))))))))
  #@(if (i32.eq (local.get $mode) (i32.const 4))
    (then
      ,(wat-fail-when #@(i32.eqz (ref.is_null (local.get $other))) :malformed-form)
      (local.set $output (struct.new $walk-output (local.get $x) (local.get $x) (i64.const 0)))))
  #@(if (i32.eq (local.get $mode) (i32.const 3))
    (then (drop (call $require-hash-table (local.get $x)))
          ,(wat-fail-when #@(i32.or (i32.eqz (ref.is_null (local.get $other)))
              (i32.lt_s (call $value-n (local.get $x)) (i32.const -2))) :malformed-form)
          (local.set $x (call $hash-snapshot (local.get $x))))
    (else
      ,(wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 4)) :malformed-form)
      (if (ref.test (ref null $cons) (local.get $x))
        (then
          (local.set $size (call $public-list-length (local.get $x)))
          (if (ref.is_null (local.get $size))
            (then (call $type-fail-detail (local.get $x) (call $symbol-value ,(clos-library-reference '%proper-list-type))
                    (i32.const ,(runtime-error-code :expected-designator)) ,(clos-library-reference :circular-list))))
          (local.set $limit (call $scalar-integer-value (local.get $size)))
          (if (i32.eq (local.get $mode) (i32.const 2)) (then (local.set $mode (i32.const 0)))))
        (else
          (if (i32.lt_u (local.get $mode) (i32.const 2))
            (then (call $list-type-error (local.get $x) (i32.const ,(runtime-symbol-id 'list)))))
          (local.set $limit (call $native-walk-length (local.get $x)
            (i32.eq (local.get $mode) (i32.const 4))))))
      (if (i32.and (i32.eqz (ref.is_null (local.get $other))) (i64.lt_u (local.get $n) (local.get $limit)))
        (then (local.set $limit (local.get $n))))))
  #@(extern.convert_any (struct.new $walk (local.get $x) (local.get $mode)
      (local.get $limit) (i64.const 0) (ref.null eq) (ref.null eq)
      (ref.null $cons) (ref.null $cons) (local.get $output))))

;; Return a non-NIL reference on success, never the element itself. NIL is
;; a valid element and the argument snapshots precede the callback poll.
(define-runtime-function $native-walk-next (($state externref)) (externref)
  ;; Distinct import names retain the lexical size decision until the final
  ;; loop pass. Both exports consume the very same checked cursor.
  (:export-raw "native-walk-next" "native-walk-compact")
  (:locals ($walk (ref $walk)) ($x :nullable-object) ($mode i32) ($index i64)
           ($first :nullable-object) ($second :nullable-object) ($present i32))
  #@(local.set $walk (call $native-walk-state (local.get $state)))
  #@(local.set $x (struct.get $walk $source (local.get $walk)))
  #@(local.set $mode (struct.get $walk $mode (local.get $walk)))
  #@(if (i32.eq (local.get $mode) (i32.const 3))
    (then
      (if (ref.is_null (local.get $x)) (then (return (ref.null extern))))
      ,(wat-fail-when #@(i32.eqz (i32.or (ref.test (ref $cons) (local.get $x))
                     (ref.test (ref $strong-hash-scan) (local.get $x)))) :malformed-form)
      (call $hash-snapshot-step (ref.as_non_null (local.get $x)))
      (local.set $present) (local.set $second) (local.set $first) (local.set $x)
      (struct.set $walk $source (local.get $walk) (local.get $x))
      (if (i32.eqz (local.get $present)) (then (return (ref.null extern))))
      (struct.set $walk $second (local.get $walk) (local.get $second)))
    (else
      (local.set $index (struct.get $walk $index (local.get $walk)))
      (if (i64.ge_u (local.get $index) (struct.get $walk $limit (local.get $walk)))
        (then (return (ref.null extern))))
      (if (i32.eq (local.get $mode) (i32.const 4))
        (then
          (struct.set $walk $index (local.get $walk) (i64.add (local.get $index) (i64.const 1)))
          (return (local.get $state))))
      (if (i32.eq (local.get $mode) (i32.const 2))
        (then
          ;; Even a matching foreign cursor cannot authorize truncated access.
          ,(wat-fail-when #@(i64.gt_u (local.get $index) (i64.const 536870910)) :malformed-form)
          (if (ref.test (ref $vector) (local.get $x))
            (then
              (local.set $first (call $vector-ref-constant (local.get $x) (i32.wrap_i64 (local.get $index)))))
            (else
              (if (i64.ge_u (local.get $index) (call $native-walk-length (local.get $x) (i32.const 0)))
                (then (return (ref.null extern))))
              (local.set $first (call $array-element (local.get $x) (call $int (i32.wrap_i64 (local.get $index)))
                (ref.null eq) (i32.const 0))))))
        (else
          (if (i64.ne (local.get $index) (i64.const 0))
            (then
              ,(wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $x))) :malformed-form)
              (local.set $x (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $x))))
              (struct.set $walk $source (local.get $walk) (local.get $x))))
          (if (ref.is_null (local.get $x)) (then (return (ref.null extern))))
          (if (i32.eqz (ref.test (ref $cons) (local.get $x)))
            (then (call $list-type-error (call $checked-vector-value (local.get $x)) (i32.const ,(runtime-symbol-id 'list)))))
          (local.set $first (if (result (ref null eq)) (local.get $mode)
            (then (local.get $x)) (else (struct.get $cons $car (ref.cast (ref $cons) (local.get $x))))))))
      (struct.set $walk $index (local.get $walk) (i64.add (local.get $index) (i64.const 1)))))
  #@(struct.set $walk $first (local.get $walk) (local.get $first))
  #@(local.get $state))

(define-runtime-function $native-walk-item (($state externref) ($index i32)) (externref)
  (:export-raw "native-walk-item")
  (:locals ($walk (ref $walk)))
  #@(local.set $walk (call $native-walk-state (local.get $state)))
  (wat-fail-when #@(i32.gt_u (local.get $index)
    (i32.eq (struct.get $walk $mode (local.get $walk)) (i32.const 3))) :malformed-form)
  #@(extern.convert_any (call $checked-vector-value (if (result (ref null eq)) (local.get $index)
    (then (struct.get $walk $second (local.get $walk)))
    (else (struct.get $walk $first (local.get $walk)))))))

(define-runtime-function $native-walk-append (($walk (ref $walk)) ($value :nullable-object)) ()
  (:locals ($last (ref null $cons)) ($new (ref $cons)))
  #@(local.set $new (ref.cast (ref $cons) (call $cons (local.get $value) (ref.null eq))))
  #@(local.set $last (struct.get $walk $last (local.get $walk)))
  (wat-fail-when #@(i32.ne (ref.is_null (local.get $last))
    (ref.is_null (struct.get $walk $result (local.get $walk)))) :malformed-form)
  #@(if (ref.is_null (local.get $last))
    (then (struct.set $walk $result (local.get $walk) (local.get $new)))
    (else
      ,(wat-fail-when #@(i32.eqz (ref.is_null (struct.get $cons $cdr
        (ref.as_non_null (local.get $last))))) :malformed-form)
      (struct.set $cons $cdr (ref.as_non_null (local.get $last)) (local.get $new))))
  #@(struct.set $walk $last (local.get $walk) (local.get $new)))

;; Count completed stores separately from advances. Another input can
;; stop a visit, and the callback can observe or alias the destination.
(define-runtime-function $native-walk-store
    (($output (ref $walk-output)) ($index i64) ($value :nullable-object)) ()
  (:locals ($target :nullable-object) ($tail :nullable-object) ($n i64))
  #@(local.set $n (struct.get $walk-output $count (local.get $output)))
  (wat-fail-when #@(i32.or (i64.eqz (local.get $index))
    (i64.ne (local.get $n) (i64.sub (local.get $index) (i64.const 1)))) :malformed-form)
  #@(local.set $target (struct.get $walk-output $target (local.get $output)))
  #@(block $done
    (br_if $done (ref.is_null (local.get $target)))
    (if (ref.test (ref $cons) (local.get $target))
      (then
        (local.set $tail (struct.get $walk-output $tail (local.get $output)))
        ,(wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $tail))) :malformed-form)
        (struct.set $cons $car (ref.cast (ref $cons) (local.get $tail)) (local.get $value))
        (struct.set $walk-output $tail (local.get $output)
          (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $tail))))
        (br $done)))
    ,(wat-fail-when #@(i64.gt_u (local.get $n) (i64.const 536870910)) :malformed-form)
    (if (ref.test (ref $vector) (local.get $target))
      (then (drop (call $vector-set-constant (local.get $target) (i32.wrap_i64 (local.get $n)) (local.get $value))))
      (else
        ;; Check the live vector header, then use full storage bounds.
        (drop (call $native-walk-length (local.get $target) (i32.const 1)))
        (drop (call $array-element (local.get $target) (call $int (i32.wrap_i64 (local.get $n)))
          (local.get $value) (i32.const 1))))))
  #@(struct.set $walk-output $count (local.get $output) (local.get $index)))

(define-runtime-function $native-walk-push (($state externref) ($value externref)) (externref)
  (:export-raw "native-walk-push")
  (:locals ($walk (ref $walk)) ($output (ref null $walk-output)))
  #@(local.set $walk (call $native-walk-state (local.get $state)))
  #@(local.set $output (struct.get $walk $output (local.get $walk)))
  #@(if (ref.is_null (local.get $output))
    (then (call $native-walk-append (local.get $walk) (call $native-checked-value (local.get $value))))
    (else (call $native-walk-store (ref.as_non_null (local.get $output))
      (struct.get $walk $index (local.get $walk)) (call $native-checked-value (local.get $value)))))
  #@(extern.convert_any (struct.get $walk $result (local.get $walk))))

;; Only normal completion changes a fill pointer, including after zero
;; visits. A foreign cursor cannot authorize an unchecked fill or result.
(define-runtime-function $native-walk-finish (($state externref)) (externref)
  (:export-raw "native-walk-finish")
  (:locals ($walk (ref $walk)) ($output (ref null $walk-output)) ($target :nullable-object) ($count i64))
  #@(local.set $walk (call $native-walk-state (local.get $state)))
  #@(local.set $output (struct.get $walk $output (local.get $walk)))
  (wat-fail-when #@(ref.is_null (local.get $output)) :malformed-form)
  #@(local.set $target (struct.get $walk-output $target (local.get $output)))
  #@(local.set $count (struct.get $walk-output $count (local.get $output)))
  (wat-fail-when #@(i64.gt_u (local.get $count) (struct.get $walk $index (local.get $walk))) :malformed-form)
  #@(if (i32.eqz (ref.test (ref null $cons) (local.get $target)))
    (then ,(wat-fail-when #@(i64.gt_u (local.get $count)
      (call $native-walk-length (local.get $target) (i32.const 1))) :malformed-form)))
  #@(if (ref.test (ref $array) (local.get $target))
    (then
      (if (i32.ge_s (struct.get $array $fill (ref.cast (ref $array) (local.get $target))) (i32.const 0))
        (then (struct.set $array $fill (ref.cast (ref $array) (local.get $target)) (i32.wrap_i64 (local.get $count)))))))
  ;; No cursor sharing this output can store or publish it again.
  #@(struct.set $walk-output $count (local.get $output) (i64.const -1))
  #@(extern.convert_any (local.get $target)))

;; Resolve the actual bank and live private operation. A matching name,
;; numeric code or canonical Wasm layout alone does not grant this path.
(define-runtime-function $native-hash-next-p (($owner externref) ($slot i32)) (i32)
  (:locals ($bank (ref null $vector-base)) ($size i32) ($name :nullable-object) ($fn :nullable-object))
  #@(block $miss
    (call $native-transfer-bank (local.get $owner)) (local.set $size) (local.set $bank)
    (br_if $miss (i32.ge_u (local.get $slot) (local.get $size)))
    (local.set $name (array.get $vector-base (local.get $bank) (local.get $slot)))
    (br_if $miss (i32.eqz (ref.test (ref $obj) (local.get $name))))
    (br_if $miss (i32.ne ,(wat-header-kind '(ref.cast (ref $obj) (local.get $name))) (i32.const 6)))
    (br_if $miss (i32.eqz (ref.eq (local.get $name) ,(clos-library-reference '%%hash-iterator-next))))
    (local.set $fn (call $symbol-index-get (global.get $function-bindings)
      (struct.get $obj $n (ref.cast (ref $obj) (local.get $name)))))
    (br_if $miss (ref.test (ref $native-function) (local.get $fn)))
    (return (i32.eq (call $native-function-header-code (local.get $fn))
      (i32.const ,(+ +clos-primitive-base+ (captured-iterator-op '%%hash-iterator-next '$hash-iterator-next))))))
  #@(i32.const 0))

;; A quantifier consumes only continuing visits. The checked scalar path
;; owns the decisive value (in particular SOME's actual primary) and any
;; uncertain visit. NEXT overwrites FIRST before the next possible ITEM.
;; ROUTE is one predicate byte from $native-predicate-prefix, lane zero.
(define-runtime-function $native-cursor-predicate
    (($walk (ref $walk)) ($route i32) ($item externref) ($grant i32)) (i32)
  (:locals ($source :nullable-object) ($index i64) ($left i64) ($n i32) ($op i32)
           ($data :nullable-object) ($start i32) ($kind i32) ($done i32)
           ($cell :nullable-object) ($x :nullable-object) ($needle i32)
           ($test-mask i32) ($test-low i32) ($test-size i32))
  #@(block $miss
    (local.set $index (struct.get $walk $index (local.get $walk)))
    (local.set $left (i64.sub (struct.get $walk $limit (local.get $walk)) (local.get $index)))
    (local.set $n (select (i32.wrap_i64 (local.get $left)) (local.get $grant)
      (i64.lt_u (local.get $left) (i64.extend_i32_u (local.get $grant)))))
    (br_if $miss (i32.eqz (local.get $n)))
    (local.set $source (struct.get $walk $source (local.get $walk)))
    (local.set $op (i32.shr_u (local.get $route) (i32.const 1)))
    (br_if $miss (i32.eqz (local.get $op)))
    (if (i32.eq (struct.get $walk $mode (local.get $walk)) (i32.const 2))
      (then
        ;; Resolve active length and every displacement anew for each grant.
        (br_if $miss (i64.gt_u (local.get $index) (i64.const 536870910)))
        (call $array-region (local.get $source) (i32.wrap_i64 (local.get $index)) (local.get $n) (i32.const 1))
        (local.set $kind) (local.set $start) (local.set $data)
        (br_if $miss (ref.is_null (local.get $data)))
        (call $native-predicate-prefix (ref.as_non_null (local.get $data))
          (local.get $start) (local.get $n) (i32.const 1) (local.get $kind) (i32.const 1)
          (local.get $route) (select (i32.const 9) (i32.const 11) (i32.le_u (local.get $op) (i32.const 5)))
          (i32.const 0) (local.get $item) (ref.null extern) (i32.const 0) (i32.const 0) (i32.const 0))
        (drop) (local.set $done) (drop)
        (br_if $miss (i32.gt_u (local.get $done) (local.get $n))))
      (else
        (br_if $miss (struct.get $walk $mode (local.get $walk)))
        (if (i32.le_u (local.get $op) (i32.const 5))
          (then
            (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $item)))))
            (local.set $needle (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $item)))))))
        (call $native-i31-filter (local.get $op) (local.get $needle))
        (local.set $test-size) (local.set $test-low) (local.set $test-mask)
        (local.set $cell (local.get $source))
        (if (i64.ne (local.get $index) (i64.const 0))
          (then
            (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $cell))))
            (local.set $cell (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $cell))))))
        (block $stop (loop $next
          (br_if $stop (i32.eqz (ref.test (ref $cons) (local.get $cell))))
          (local.set $x (struct.get $cons $car (ref.cast (ref $cons) (local.get $cell))))
          (br_if $stop (i32.eqz (ref.test (ref i31) (local.get $x))))
          (br_if $stop (i32.xor (i32.and (local.get $route) (i32.const 1))
            ,(wat-native-i31-test '(i31.get_s (ref.cast (ref i31) (local.get $x))))))
          (local.set $source (local.get $cell))
          (local.set $cell (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $cell))))
          (br_if $next (i32.lt_u (local.tee $done (i32.add (local.get $done) (i32.const 1))) (local.get $n)))))
        (struct.set $walk $source (local.get $walk) (local.get $source))))
    (struct.set $walk $index (local.get $walk) (i64.add (local.get $index) (i64.extend_i32_u (local.get $done))))
    (return (local.get $done)))
  #@(i32.const 0))

;; MODE packs (+ - reverse-minus *) below the projection. Projections are
;; first, second, CAR of either, CDR of either, invariant and accumulator.
;; A selected operand must be either an immediate or a physical cons
;; containing an immediate. The caller validates any unselected operands.
(define-runtime-section native-cursor-combine-wat ()
  #@(if (i32.lt_u (local.get $mode) (i32.const 24))
    (then
      (local.set $term (select (result (ref null eq)) (local.get $second) (local.get $first)
        (i32.and (local.get $mode) (i32.const 4))))
      (if (i32.ge_u (local.get $mode) (i32.const 8))
        (then
          (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $term))))
          (local.set $term (if (result (ref null eq)) (i32.and (local.get $mode) (i32.const 8))
            (then (struct.get $cons $car (ref.cast (ref $cons) (local.get $term))))
            (else (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $term))))))))
      (br_if $invalid (i32.eqz (ref.test (ref i31) (local.get $term))))
      (local.set $value (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $term))))))
    (else (if (i32.and (local.get $mode) (i32.const 4)) (then (local.set $value (local.get $sum))))))
  (native-cursor-accumulate-wat))

(define-runtime-section native-cursor-accumulate-wat ()
  #@(local.set $result (if (result i64) (i32.eqz (local.get $op))
    (then (i64.add (local.get $sum) (local.get $value)))
    (else (if (result i64) (i32.eq (local.get $op) (i32.const 3))
      (then (i64.mul (local.get $sum) (local.get $value)))
      (else (select (i64.sub (local.get $sum) (local.get $value))
                    (i64.sub (local.get $value) (local.get $sum))
                    (i32.eq (local.get $op) (i32.const 1))))))))
  #@(br_if $invalid (i64.gt_u (i64.add (local.get $result) (i64.const 1073741824)) (i64.const 2147483647)))
  #@(local.set $sum (local.get $result))
  #@(local.set $spent (i32.add (local.get $spent) (local.get $fee))))

;; READ-CHAR (-3) and READ-CHAR-NO-HANG (-4). Projection 0 is inline
;; CHAR-CODE, 1 and 2 are standard CHAR-INT and CHAR-CODE. Each successful
;; visit pays reader CALL and APPLY, binary CALL and latch. A standard
;; character projection pays CALL and APPLY too. Bit 5 selects a checked
;; captured location, which remains the result of the helper on both paths.
(define-runtime-function $native-input-fold
    (($literal i32) ($state externref) ($seed externref) ($mode i32) ($invariant externref) ($limit i32))
    (externref i32)
  (:locals ($stream (ref $obj)) ($position i32) ($end i32) ($text :nullable-object)
           ($blocks (ref $array-blocks)) ($code i32) ($done i32) ($count i32) ($lane i32)
           ($cell (ref null $vector)) ($item (ref null any)) ($sum i64) ($value i64)
           ($op i32) ($result i64) ($spent i32) ($fee i32))
  #@(block $miss
    (br_if $miss (i32.gt_u (local.get $mode) (i32.const 63)))
    (br_if $miss (i32.eqz (call $native-transfer-reader-p
      (select (i32.const ,(runtime-symbol-id 'read-char)) (i32.const ,(runtime-symbol-id 'read-char-no-hang))
        (i32.eq (local.get $literal) (i32.const -3))))))
    ,(flat-input-window-wat '(any.convert_extern (local.get $state)))
    (local.set $item (any.convert_extern (local.get $seed)))
    (if (i32.and (local.get $mode) (i32.const 32))
      (then
        (br_if $miss (i32.eqz (call $cell-p (local.get $item))))
        (local.set $cell (ref.cast (ref $vector) (local.get $item)))
        (local.set $item (array.get $vector (local.get $cell) (i32.const 1)))))
    (br_if $miss (i32.eqz (ref.test (ref i31) (local.get $item))))
    (local.set $sum (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $item)))))
    (local.set $lane (i32.and (i32.shr_u (local.get $mode) (i32.const 2)) (i32.const 7)))
    (local.set $op (i32.and (local.get $mode) (i32.const 3)))
    (local.set $fee (i32.const 4))
    (if (i32.eq (local.get $lane) (i32.const 6))
      (then
        (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $invariant)))))
        (local.set $value (i64.extend_i32_s (i31.get_s (ref.cast (ref i31)
          (any.convert_extern (local.get $invariant)))))))
      (else
        (br_if $miss (i32.eqz (ref.is_null (local.get $invariant))))
        (if (i32.eq (local.get $lane) (i32.const 7))
          (then (br_if $miss (i32.eqz (ref.is_null (local.get $cell)))))
          (else
            (br_if $miss (i32.gt_u (local.get $lane) (i32.const 2)))
            (if (local.get $lane)
              (then
                (br_if $miss (i32.eqz (call $native-transfer-reader-p
                  (select (i32.const ,(runtime-symbol-id 'char-int)) (i32.const ,(runtime-symbol-id 'char-code))
                    (i32.eq (local.get $lane) (i32.const 1))))))
                (local.set $fee (i32.const 6))))))))
    (local.set $count ,(wat-unsigned-min '(i32.div_u (local.get $limit) (local.get $fee))
                                         '(i32.sub (local.get $end) (local.get $position))))
    (br_if $miss (i32.eqz (local.get $count)))
    (local.set $blocks (call $packed-blocks (local.get $text)))
    (if (i32.and (i32.lt_u (local.get $lane) (i32.const 6)) (i32.ne (local.get $op) (i32.const 3)))
      (then
        ;; The reduction validates Unicode before summing unsigned lanes.
        (call $native-reduction-prefix (local.get $blocks) (local.get $position) (local.get $count)
          (i32.const 1) (i32.const ,(miricl-runtime::%array-upgrade-width-kind nil 32))
          (i32.wrap_i64 (local.get $sum)) (i32.shl (i32.const 1) (i32.shl (local.get $op) (i32.const 3)))
          (i32.const 0) (i32.const 1) (i32.const 0) (i32.const 0) (i32.const 0))
        (drop) (local.set $done) (local.set $sum (i64.extend_i32_s))
        (local.set $spent (i32.mul (local.get $done) (local.get $fee))))
      (else
        (block $invalid (loop $read
          (local.set $code (call $packed-word32-get (local.get $blocks)
            (i32.add (local.get $position) (local.get $done))))
          (br_if $invalid ,(wat-invalid-character-code '(local.get $code)))
          (if (i32.lt_u (local.get $lane) (i32.const 6))
            (then (local.set $value (i64.extend_i32_u (local.get $code)))))
          (if (i32.eq (local.get $lane) (i32.const 7)) (then (local.set $value (local.get $sum))))
          ,(native-cursor-accumulate-wat)
          (br_if $read (i32.lt_u (local.tee $done (i32.add (local.get $done) (i32.const 1)))
            (local.get $count)))))))
    (br_if $miss (i32.eqz (local.get $done)))
    ;; No callback or service separates admission, both writes and charge.
    (local.set $end (i32.add (local.get $position) (local.get $done)))
    (call $commit-input-position (local.get $stream) (local.get $end) (i32.sub (local.get $end) (i32.const 1)))
    (if (ref.is_null (local.get $cell))
      (then (local.set $seed (extern.convert_any (ref.i31 (i32.wrap_i64 (local.get $sum))))))
      (else (array.set $vector (local.get $cell) (i32.const 1) (ref.i31 (i32.wrap_i64 (local.get $sum))))))
    (call $native-work-complete (local.get $spent))
    (call $clear-values)
    (return (local.get $seed) (i32.const 0)))
  #@(local.get $seed) #@(i32.const 1))

;; Acquire a checked general-vector backing for this grant alone. Active
;; length bounds an input, physical capacity bounds MAP-INTO. In either
;; direction the original logical cursor survives a miss or a callback.
(define-runtime-function $native-walk-region
    (($array :nullable-object) ($extent i64) ($active i32)) ((ref null $vector) i32)
  (:locals ($data :nullable-object) ($start i32))
  #@(block $miss
    (br_if $miss (i64.gt_u (local.get $extent) (i64.const 536870910)))
    (if (ref.test (ref $array) (local.get $array))
      (then (br_if $miss (i32.ne (i32.const 1)
        (array.len (struct.get $array $shape (ref.cast (ref $array) (local.get $array))))))))
    (call $array-region (local.get $array) (i32.const 0) (i32.wrap_i64 (local.get $extent)) (local.get $active))
    (br_if $miss)
    (local.set $start) (local.set $data)
    (return (ref.cast (ref null $vector) (local.get $data)) (local.get $start)))
  #@(ref.null $vector) #@(i32.const 0))

;; A negative LITERAL designates a stream or a walk with one (-1) or two (-2) projections.
;; Otherwise it is a live function slot. Modes 32..55 collect the arithmetic
;; result with a fixed operand. Modes 64..127 select a predicate route with
;; bit 5 charging a fixed call. Each walk crosses the callback poll and latch,
;; each explicit iterator CALL, APPLY and latch. Charge the scan checks too.
;; The first unconsumed visit always runs in the original code.
(define-runtime-function $native-cursor-fold
    (($owner externref) ($marker i32) ($literal i32) ($state externref) ($seed externref)
     ($mode i32) ($invariant externref)) (externref i32)
  (:export-raw "native-cursor-fold")
  (:locals ($walk (ref null $walk)) ($source :nullable-object) ($kind i32) ($index i64) ($extent i64)
           ($scan (ref $strong-hash-scan)) ($table (ref $hash-table)) ($descriptor (ref $vector))
           ($pairs (ref $vector)) ($controls :nullable-object) ($packed (ref $packed-vector))
           ($blocks (ref $array-blocks)) ($next i32) ($slot i32) ($capacity i32) ($mask i64)
           ($live i32) ($lane i32) ($offset i32) ($empty i32) ($first :nullable-object)
           ($second :nullable-object) ($term :nullable-object) ($sum i64) ($value i64)
           ($result i64) ($op i32) ($highest i32) ($limit i32) ($spent i32) ($base i32) ($fee i32)
           ($collect i32) ($fixed i64) ($output (ref null $walk-output)) ($target :nullable-object)
           ($input (ref null $vector)) ($destination (ref null $vector)) ($from i32) ($to i32)
           ($list-output i32) ($last-source :nullable-object) ($last-first :nullable-object))
  #@(block $miss
    (br_if $miss (i32.or (i32.gt_u (local.get $mode) (i32.const 127))
      (i32.lt_s (local.get $literal) (i32.const -4))))
    (local.set $limit (call $native-loop-limit (i32.const 2147483647) (i32.const 1)))
    (br_if $miss (i32.lt_u (local.get $limit) (i32.const 2)))
    (br_if $miss (i32.eqz (ref.test (ref null $native-function) (any.convert_extern (local.get $owner)))))
    (local.set $highest (select (i32.sub (i32.const 0) (local.get $marker)) (local.get $marker)
      (i32.lt_s (local.get $marker) (i32.const 0))))
    (br_if $miss (i32.gt_u (local.get $highest) (i32.const 4096)))
    (if (local.get $highest) (then
      (br_if $miss (i32.eqz (call $native-sites-valid (local.get $owner) (local.get $highest))))))
    (if (i32.lt_s (local.get $literal) (i32.const -2))
      (then
        (br_if $miss (i32.le_s (local.get $marker) (i32.const 0)))
        (return_call $native-input-fold (local.get $literal) (local.get $state) (local.get $seed)
          (local.get $mode) (local.get $invariant) (local.get $limit))))
    (if (i32.ge_u (local.get $mode) (i32.const 32))
      (then (br_if $miss (i32.ne (local.get $literal) (i32.const -1)))))
    (block $invalid
      (if (i32.lt_s (local.get $literal) (i32.const 0))
        (then
          (br_if $miss (i32.eqz (ref.test (ref $walk) (any.convert_extern (local.get $state)))))
          (local.set $walk (ref.cast (ref $walk) (any.convert_extern (local.get $state))))
          (br_if $miss ,(native-walk-invalid-wat))
          (local.set $kind (struct.get $walk $mode (local.get $walk)))
          (br_if $miss (i32.eq (local.get $kind) (i32.const 4)))
          (br_if $miss (i32.ne (i32.eq (local.get $kind) (i32.const 3))
                               (i32.eq (local.get $literal) (i32.const -2))))
          (local.set $source (struct.get $walk $source (local.get $walk)))
          (local.set $base (i32.const 3)))
        (else
          (br_if $miss (i32.eqz (ref.test (ref $cons) (any.convert_extern (local.get $state)))))
          (br_if $miss (i32.eqz (call $native-hash-next-p (local.get $owner) (local.get $literal))))
          (local.set $source (struct.get $cons $car (ref.cast (ref $cons) (any.convert_extern (local.get $state)))))
          (local.set $kind (i32.const 3))
          (local.set $base (i32.const 4))))
      (if (i32.ge_u (local.get $mode) (i32.const 64))
        (then
          (local.set $fee (i32.add (i32.const 2) (i32.and (i32.shr_u (local.get $mode) (i32.const 5)) (i32.const 1))))
          (local.set $spent (i32.mul (local.get $fee) (call $native-cursor-predicate
            (ref.as_non_null (local.get $walk)) (i32.and (local.get $mode) (i32.const 31))
            (local.get $invariant) (i32.div_u (local.get $limit) (local.get $fee)))))
          (br $invalid)))
      (local.set $collect (i32.and (local.get $mode) (i32.const 32)))
      (if (local.get $collect)
        (then
          (br_if $miss (i32.ge_u (local.get $mode) (i32.const 56)))
          (local.set $mode (i32.sub (local.get $mode) (i32.const 32))))
        (else
          (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $seed)))))
          (local.set $sum (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (any.convert_extern (local.get $seed))))))))
      (local.set $op (i32.and (local.get $mode) (i32.const 3)))
      (if (i32.or (local.get $collect) (i32.eq (i32.shr_u (local.get $mode) (i32.const 2)) (i32.const 6)))
        (then
          (br_if $miss (i32.eqz (ref.test (ref i31) (any.convert_extern (local.get $invariant)))))
          (local.set $value (i64.extend_i32_s (i31.get_s (ref.cast (ref i31)
            (any.convert_extern (local.get $invariant))))))
          (if (local.get $collect) (then (local.set $sum (local.tee $fixed (local.get $value)))))))
      (local.set $fee (local.get $base))
      (if (i32.eq (local.get $kind) (i32.const 3))
        (then
          (br_if $miss (i32.eqz (ref.test (ref $strong-hash-scan) (local.get $source))))
          (local.set $scan (ref.cast (ref $strong-hash-scan) (local.get $source)))
          (local.set $table (struct.get $strong-hash-scan $owner (local.get $scan)))
          ,(strong-hash-cursor-select-wat)
          ;; Foreign descriptors must not move a scan checkpoint inside a block.
          (br_if $miss (i32.and (i32.xor (local.get $slot) (local.get $next)) (i32.const 15)))
          ;; No load or site probe here can run Lisp. Never keep a mask or
          ;; descriptor over service, a generation change or an ordinary step.
          (loop $block
            (if (i32.eqz (i32.and (local.get $next) (i32.const 31)))
              (then (local.set $fee (i32.add (local.get $fee) (i32.const 1)))))
            ,(strong-hash-cursor-mask-wat)
            (if (local.get $live)
              (then
                (local.set $empty (i32.const 0))
                (loop $entry
                  (br_if $invalid (i32.gt_u (i32.add (local.get $spent) (local.get $fee)) (local.get $limit)))
                  (local.set $lane (i32.ctz (local.get $live)))
                  (local.set $offset (i32.shl (i32.add (local.get $slot) (local.get $lane)) (i32.const 1)))
                  (local.set $first (array.get $vector (local.get $pairs) (local.get $offset)))
                  (local.set $second (array.get $vector (local.get $pairs) (i32.add (local.get $offset) (i32.const 1))))
                  (if (i32.eqz (i32.and (ref.test (ref null i31) (local.get $first))
                                       (ref.test (ref null i31) (local.get $second))))
                    (then (br_if $invalid (i32.eqz (i32.and (call $lisp-value-p (local.get $first))
                                                           (call $lisp-value-p (local.get $second)))))))
                  ,(native-cursor-combine-wat)
                  (struct.set $strong-hash-scan $next (local.get $scan)
                    (i32.add (i32.add (local.get $next) (local.get $lane)) (i32.const 1)))
                  (if (i32.eqz (ref.is_null (local.get $walk)))
                    (then
                      (struct.set $walk $first (local.get $walk) (local.get $first))
                      (struct.set $walk $second (local.get $walk) (local.get $second))))
                  (local.set $fee (local.get $base))
                  (local.set $live (i32.and (local.get $live) (i32.sub (local.get $live) (i32.const 1))))
                  (br_if $entry (local.get $live))))
              (else
                (local.set $empty (i32.add (local.get $empty) (i32.const 1)))
                (br_if $invalid (i32.ge_u (local.get $empty) (i32.const 4)))))
            (local.set $lane (i32.sub (i32.const 16) (i32.and (local.get $slot) (i32.const 15))))
            (local.set $slot (i32.add (local.get $slot) (local.get $lane)))
            (local.set $next (i32.add (local.get $next) (local.get $lane)))
            (br_if $block (i32.lt_u (local.get $slot) (local.get $capacity)))))
        (else
          (br_if $miss (i32.and (i32.lt_u (local.get $mode) (i32.const 24))
            (i32.ne (i32.and (local.get $mode) (i32.const 4)) (i32.const 0))))
          (local.set $index (struct.get $walk $index (local.get $walk)))
          (local.set $extent (struct.get $walk $limit (local.get $walk)))
          ;; Resolve both live regions before writing. Aliasing requires
          ;; reading and committing one element at a time, in source order.
          (if (local.get $collect)
            (then
              (local.set $output (struct.get $walk $output (local.get $walk)))
              (if (i32.eqz (ref.is_null (local.get $output)))
                (then
                  (br_if $miss (i64.ne (local.get $index) (struct.get $walk-output $count (local.get $output))))
                  (local.set $target (struct.get $walk-output $target (local.get $output)))
                  (if (ref.test (ref null $cons) (local.get $target))
                    (then (local.set $list-output (i32.eqz (ref.is_null (local.get $target)))))
                    (else
                      (call $native-walk-region (local.get $target) (local.get $extent) (i32.const 0))
                      (local.set $to) (local.set $destination)
                      (br_if $miss (ref.is_null (local.get $destination)))))))))
          (if (i32.eq (local.get $kind) (i32.const 2))
            (then
              (call $native-walk-region (local.get $source) (local.get $extent) (i32.const 1))
              (local.set $from) (local.set $input)
              (br_if $miss (ref.is_null (local.get $input)))))
          (loop $element
            (br_if $invalid (i64.ge_u (local.get $index) (local.get $extent)))
            (br_if $invalid (i32.gt_u (i32.add (local.get $spent) (local.get $fee)) (local.get $limit)))
            (if (i32.eq (local.get $kind) (i32.const 2))
              (then (local.set $first (array.get $vector (local.get $input)
                (i32.add (local.get $from) (i32.wrap_i64 (local.get $index))))))
              (else
                (if (i64.ne (local.get $index) (i64.const 0))
                  (then
                    (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $source))))
                    (local.set $source (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $source))))))
                (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $source))))
                (local.set $first (if (result (ref null eq)) (local.get $kind)
                  (then (local.get $source))
                  (else (struct.get $cons $car (ref.cast (ref $cons) (local.get $source))))))))
            (if (i32.and (i32.ge_u (local.get $mode) (i32.const 24))
                         (i32.eqz (ref.test (ref null i31) (local.get $first))))
              (then (br_if $invalid (i32.eqz (call $lisp-value-p (local.get $first))))))
            ;; Validate the next write before spending this visit. A failed
            ;; check resumes at the ordinary advance, with no pending result.
            (if (local.get $list-output)
              (then (br_if $invalid (i32.eqz (ref.test (ref $cons)
                (struct.get $walk-output $tail (local.get $output)))))))
            ,(native-cursor-combine-wat)
            (if (local.get $collect)
              (then
                (if (ref.is_null (local.get $destination))
                  (then
                    (if (ref.is_null (local.get $output))
                      (then (call $native-walk-append (ref.as_non_null (local.get $walk)) (ref.i31 (i32.wrap_i64 (local.get $sum)))))
                      (else (call $native-walk-store (ref.as_non_null (local.get $output))
                        (i64.add (local.get $index) (i64.const 1)) (ref.i31 (i32.wrap_i64 (local.get $sum)))))))
                  (else (array.set $vector (local.get $destination)
                    (i32.add (local.get $to) (i32.wrap_i64 (local.get $index)))
                    (ref.i31 (i32.wrap_i64 (local.get $sum))))))
                (local.set $sum (local.get $fixed))))
            (local.set $index (i64.add (local.get $index) (i64.const 1)))
            ;; Reading a failing visit can advance SOURCE or replace FIRST.
            ;; Save the last committed pair, including a possible NIL item.
            (local.set $last-source (local.get $source))
            (local.set $last-first (local.get $first))
            (br $element)))))
    (br_if $miss (i32.eqz (local.get $spent)))
    ;; No callback or service can inspect the cursor within the grant.
    ;; A completed list or vector visit always has a non-NIL source.
    (if (i32.eqz (ref.is_null (local.get $last-source)))
      (then
        (struct.set $walk $index (local.get $walk) (local.get $index))
        (struct.set $walk $source (local.get $walk) (local.get $last-source))
        (struct.set $walk $first (local.get $walk) (local.get $last-first))
        (if (i32.eqz (ref.is_null (local.get $destination)))
          (then (struct.set $walk-output $count (local.get $output) (local.get $index))))))
    (call $native-work-complete (local.get $spent))
    (if (ref.is_null (local.get $walk)) (then (call $clear-values)))
    ;; A rotated loop may have no site at its resume point. Publish its
    ;; final checked location before the next ordinary call in that case.
    (if (i32.lt_s (local.get $marker) (i32.const 0))
      (then (call $native-site (local.get $owner) (local.get $highest))))
    (if (local.get $collect)
      (then (return (extern.convert_any (struct.get $walk $result (local.get $walk))) (i32.const 0))))
    (return (extern.convert_any (ref.i31 (i32.wrap_i64 (local.get $sum)))) (i32.const 0)))
  #@(local.get $seed) #@(i32.const 1))


(define-runtime-section native-walk-wat ()
  ($native-loop-length) ($native-loop-read)
  #@(type $walk-output (struct (field $target (ref null eq)) (field $tail (mut (ref null eq)))
      (field $count (mut i64))))
  #@(type $walk (struct (field $source (mut (ref null eq))) (field $mode i32)
      (field $limit i64) (field $index (mut i64)) (field $first (mut (ref null eq)))
      (field $second (mut (ref null eq))) (field $result (mut (ref null $cons)))
      (field $last (mut (ref null $cons))) (field $output (mut (ref null $walk-output)))))
  ($native-walk-length) ($native-walk-state) ($native-hash-next-p) ($native-cursor-predicate)
  ($native-walk-region) ($native-input-fold) ($native-cursor-fold)
  ($native-walk-result) ($native-walk-open) ($native-walk-next) ($native-walk-item) ($native-walk-append)
  ($native-walk-store) ($native-walk-push) ($native-walk-finish))

(define-runtime-section native-code-runtime-wat ()
  ;; A non-final sibling of final $vector distinguishes these reference
  ;; arrays from Lisp vectors and from the unrelated final $objects ABI.
  #@(type $native-bank (sub $vector-base (array (mut (ref null eq)))))
  ($native-scan-call)
  #@(type $native-context (sub (struct (field $variables (ref null eq)) (field $packages (ref null eq))
    (field $targets (ref null eq)))))
  #@(type $bound-context (sub final $native-context (struct
    (field $variables (ref null eq)) (field $packages (ref null eq)) (field $targets (ref null eq))
    (field $id i32) (field $state (mut i32)) (field $value (mut (ref null eq))))))
  #@(global $native-environment-cache (mut (ref null $native-context)) (ref.null $native-context))
  #@(type $native-entry (func (param externref externref) (result externref)))
  #@(type $native-service (func (param externref externref externref) (result externref)))
  #@(type $native-direct-entry (func (param externref externref externref externref externref) (result externref)))
  #@(type $native-scalar-entry (func (param externref i32 externref externref externref externref externref) (result externref)))
  #@(type $native-wide-entry (func (param ,@(make-list 17 :initial-element 'externref)) (result externref)))
  #@(type $native-bytes (array (mut i8)))
  #@(type $native-direct-code (sub $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref func)) (field $call-proof i32))))
  #@(type $native-arity-code (sub final $native-direct-code (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref $native-direct-entry)) (field $call-proof i32) (field $usage i32))))
  #@(type $native-arity-service (func (param funcref funcref externref i32 i32) (result externref)))
  #@(table $native-arity-services (export "core-arity-services") 1 funcref)
  ;; A bounded, process-local identity authority. Eviction only loses a proof;
  ;; neither this registry nor its hints survive image serialization.
  #@(global $native-call-proofs (ref $objects) (array.new_default $objects (i32.const 16)))
  #@(global $native-call-proof-next (mut i32) (i32.const 0))
  #@(type $native-function (sub $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref $native-entry)) (field $code-size i32)
    (field $direct (mut (ref null $native-direct-code))))))
  #@(type $native-located-function (sub $native-function (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref $native-entry)) (field $code-size i32)
    (field $direct (mut (ref null $native-direct-code)))
    (field $debug-code (mut (ref null $obj))) (field $debug-id i32) (field $debug-map (mut (ref null $vector))))))
  #@(type $native-debug-function (sub final $native-located-function (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref $native-entry)) (field $code-size i32)
    (field $direct (mut (ref null $native-direct-code)))
    (field $debug-code (mut (ref null $obj))) (field $debug-id i32) (field $debug-map (mut (ref null $vector))))))
  #@(type $native-scalar-function (sub final $native-located-function (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $module (ref null $native-bytes)) (field $entry (ref $native-entry)) (field $code-size i32)
    (field $direct (mut (ref null $native-direct-code)))
    (field $debug-code (mut (ref null $obj))) (field $debug-id i32) (field $debug-map (mut (ref null $vector)))
    (field $worker (ref $native-scalar-entry)) (field $slot i32))))
  #@(global $native-scalar-owners (ref $objects) (array.new_default $objects (i32.const 64)))
  #@(global $native-scalar-next (mut i32) (i32.const 0))
  #@(type $native-scalar-service (func (param externref i32) (result i32)))
  #@(type $native-scalar-proof-service (func (param funcref funcref) (result i32)))
  #@(table $native-scalar-services (export "core-scalar-services") 2 funcref)
  #@(table $native-services (export "native-services") 2 funcref)
  #@(type $projection-service (func (param funcref i32) (result i32)))
  #@(table $projection-services (export "projection-services") 1 funcref)
  #@(global $native-permission-owners (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $native-permissions (ref $digits) (array.new_default $digits (i32.const 256)))
  #@(global $native-loop-owners (ref $objects) (array.new_default $objects (i32.const 256)))
  #@(global $native-loop-proofs (ref $objects) (array.new_default $objects (i32.const 256)))
  ($core-install-loop-worker) ($native-loop-worker)
  ($native-direct-permissions) ($native-leaf-ready-p) ($native-leaf-p) ($native-leaf-value-p) ($native-loop-leaf)
  ($native-direct-projection)
  ($compiler-image-function)
  ($native-literal-slot) ($native-capture-slot)
  ($native-install) ($native-function) ($native-function-with-code) ($native-capture-count) ($native-close-with-arity) ($native-close) ($native-close-fixed) ($native-close-cached) ($native-close-cached-entries) ($native-close-scalar) ($native-close-static) ($native-with-arity) ($native-code-size) ($native-capture-cell) ($native-capture) ($native-code-storage) ($native-code-entry) ($native-code-bytes) ($native-literal)
  ($native-attach-scalar-root) ($native-scalar-owner) ($runtime-owner-remember) ($runtime-owner-p) ($native-scalar-owner-p) ($native-scalar-ignores-first-p)
  ($native-scalar-apply-ready) ($native-scalar-full) ($native-direct-full) ($native-ordinary-full) ($native-ordinary-spread) ($native-scalar-spread) ($native-check-scalar-inputs) ($native-scalar-ingress)
  ($native-ordinary-primary) ($native-ordinary-primary2) ($native-admitted-primary)
  #@(global $native-debug-descriptor (mut (ref null eq)) (ref.null eq))
  #@(global $native-debug-code (mut (ref null $obj)) (ref.null $obj))
  #@(global $native-debug-data (mut (ref null $native-bytes)) (ref.null $native-bytes))
  #@(global $native-debug-module (mut (ref null $native-bytes)) (ref.null $native-bytes))
  ($native-location-code) ($native-debug-wrap) ($native-debug-attach) ($native-debug-close) ($native-location-map)
  ($native-site-slow) ($native-site) ($native-sites-valid) ($native-debug-info)
  ($native-required-arity) ($native-wide-call) ($native-make-arity-code) ($native-arity-code-for) ($core-intern-restored-arity) ($native-code-usage) ($native-narrow-entry) ($native-attach-code) ($native-attach-direct) ($native-attach-direct-root) ($core-attach-direct-root-usage) ($native-attach-certified-root) ($native-shared-argument) ($native-set-argument-usage) ($native-attach-direct-usage) ($native-ordinary-list) ($native-direct-apply-ready) ($native-shared-entry)
  #@(global $native-argument-empty (mut (ref null eq)) (ref.null eq))
  #@(global $native-ingress-transfer (mut (ref null $objects)) (ref.null $objects))
  #@(global $native-arity-transfer (mut (ref null $objects)) (ref.null $objects))
  #@(type $native-prepare-key (struct))
  #@(global $native-prepared-recheck (mut i32) (i32.const 0))
  #@(global $native-prepared-key (mut (ref null $native-prepare-key)) (ref.null $native-prepare-key))
  #@(global $native-prepared-packet (mut (ref null $objects)) (ref.null $objects))
  ($native-checked-object) ($native-checked-value) ($native-checked-designator) ($native-arguments)
  ($kernel-check1) ($kernel-check2) ($kernel-check3)
  ($native-args0) ($native-args1) ($native-args2) ($native-args3) ($native-args4) ($native-unpack4)
  ($native-close-owned) ($native-close1) ($native-close2) ($native-close3)
  ($native-args-prefix) ($native-argument-set) ($native-argument-fill4) ($native-valid-packet-p) ($native-validate-packet)
  ($native-vector-argument-count) ($native-ingress-arguments) ($native-prepend-argument) ($native-packet-tail)
  ($native-packet-length-cl) ($native-packet-ref-cl) ($native-arguments-list)
  ($native-positional-suffix) ($native-positional-list) ($native-argument-present) ($native-keyword-find-cl) ($native-check-keywords-cl)
  ($native-keyword-symbol-p) ($native-keyword-names-tail) ($native-short-keyword-names-p) ($native-short-keyword-pairs-p)
  ($native-keyword-shift) ($native-keyword-layout) ($native-keyword-lookup)
  ($native-scalar-match) ($native-scalar-key-lookup) ($native-scalar-literal-lookup) ($native-scalar-check-key)
  ($native-keyword-find) ($native-keyword-position) ($native-keyword-present) ($native-keyword-argument) ($native-check-keywords)
  ($native-two-arguments) ($native-packed-argument) ($native-list-tail-cl) ($native-list-tail) ($native-private-spine-count-cl) ($native-check-private-spine) ($native-argument-cl) ($native-argument) ($native-rest-argument-cl) ($native-rest-argument) ($native-prepare-dynamic-rest) ($native-dynamic-rest-length) ($native-check-arguments-cl) ($native-check-arguments) ($native-check-apply-arguments) ($native-check-apply-list) ($native-environment)
  ($native-restore-environment) ($native-bind)
  ($native-block-enter) ($native-block-environment) ($native-block-return) ($native-block-match) ($native-block-values)
  ($native-catch-enter) ($native-catch-leave) ($control-result) ($control-environment) ($control-restarts)
  ($native-control) ($native-restart-signal) ($native-throw)
  ($native-global-read) ($native-global-write) ($native-literal-symbol-read) ($native-literal-symbol-write)
  ($native-transfer-data) ($native-transfer-bank) ($native-loop-literals-p) ($packed-transfer-scalar) ($packed-transfer)
  ($native-projection-safe-p) ($native-i31-filter) ($native-reduction-prefix) ($native-transfer-reader-p)
  ($native-packed-predicate) ($native-predicate-prefix) ($native-conditional-strips)
  ($native-loop-slot) ($native-binding-id) ($native-special-id) ($native-special-input)
  ($native-bound-input) ($native-transfer-special) ($native-loop-binding) ($native-loop-reference) ($native-transfer-range)
  ($native-reference-span)
  ($native-packed-loop-limit) ($native-packed-loop-rows) ($native-packed-kind-layout) ($native-packed-loop-data) ($native-packed-loop-complete)
  ($native-function-reference) ($native-standard-function-reference) ($native-literal-function) ($native-literal-standard-function)
  ($native-entry-valid) ($native-module-error)
  ($native-cons) ($native-cons2) ($native-list2) ($native-cell) ($native-cell-read) ($native-primary) ($native-cell-write)
  ($native-call) ($native-primary-call) ($native-packet-value) ($native-packet-capture)
  ($native-compact-select) ($native-compact-worker) ($native-compact-worker-captured)
  ($native-compact-captured-result) ($native-miss-value) ($native-miss-captured) ($native-apply-packet-miss) ($native-packet-usage)
  ($native-generic-packet) ($native-generic-packet-tail)
  ($native-short-packet) ($native-packet-worker) ($native-packet-worker-value) ($native-packet-worker-captured)
  ($native-bulk-value) ($native-fill-bulk) ($native-args16) ($native-args32)
  ($native-forget-prepared) ($native-prepare32) ($native-take-prepared)
  ($native-prepared-call) ($native-prepared-captured)
  ($native-short-integer4) ($native-short-integer8) ($native-short-integer-aux)
  ($native-compact-call) ($native-compact-tail)
  ($native-compact-call-captured)
  ($native-value-arguments-cl) ($native-value-arguments) ($native-multiple-value-call) ($native-tail-multiple-value-call)
  ($native-multiple-value-call-mode) ($native-ieee-call) ($native-tail-dispatch-mode)
  ($native-ieee0) ($native-ieee1) ($native-ieee2) ($native-ieee3) ($native-ieee4) ($native-exact-ieee)
  ($native-ieee-captured) ($native-ieee-captured-miss) ($native-scalar-captured)
  ($native-ieee-apply) ($native-real-scalar) ($native-number-scalar) ($native-ieee-number-packet) ($native-ieee-complex-packet)
  ($native-float-source) ($native-float-checkpoint)
  ($native-return) ($native-return1) ($native-return2) ($native-return3)
  ($native-return-counted8) ($native-check-result-spine) ($native-captured-result-ref) ($native-captured-extra-list)
  ($native-int64) ($native-unbox-int64) ($native-check-int64) ($native-add-int64) ($native-sub-int64) ($native-mul-int64)
  ($native-add-integer) ($native-sub-integer) ($native-mul-integer)
  ($native-logand-int64) ($native-logior-int64) ($native-logxor-int64) ($native-ash-int64)
  ($native-add-int64-checked) ($native-sub-int64-checked) ($native-mul-int64-checked)
  ($native-integer-flow) ($native-integer-flow-box) ($native-integer-flow-object)
  ($native-lt-int64) ($native-gt-int64) ($native-le-int64) ($native-ge-int64) ($native-eq-int64) ($native-ne-int64)
  ($native-vector-ref) ($native-vector-ref-constant) ($native-vector-set) ($native-vector-set-constant)
  ($native-svref64) ($native-set-svref64) ($native-vector-ref64) ($native-vector-set64)
  ($native-direct-aref) ($native-aref-checked) ($native-set-aref-checked) ($native-packed-index-layout)
  ($simple-vector-slot-index) ($native-svref) ($native-set-svref) ($native-vector-value) ($native-boolean)
  ($native-eq-inline) ($native-eq-test) ($native-js-eq-test) ($native-eql-inline) ($native-eql-test) ($native-length-inline) ($native-list-length-inline)
  ($checked-vector-length) ($native-vector-length-inline)
  ($native-gethash-inline) ($checked-gethash-primary) ($native-gethash-primary-inline) ($native-puthash-inline)
  ($native-consp-inline) ($native-consp-test) ($native-simple-vector-p-inline) ($native-vector-p-inline)
  ($native-string-p-inline) ($native-integer-p-inline) ($native-character-p-inline)
  ($native-integer-length-inline) ($native-ash-general-inline) ($native-logand-general-inline)
  ($native-mod-general-inline) ($native-rounding-primary-inline) ($native-truncate-primary-inline)
  ($ordered-compare-native) ($native-ordered-compare-inline)
  ($native-zero-inline)
  ($native-cdr-inline-checked)
  ($native-car-list-inline) ($native-cdr-list-inline)
  ($packed-bit-ref) ($checked-sbit-ref) ($checked-sbit-raw) ($native-sbit-raw) ($native-sbit-ref-inline) ($native-row-major-ref-inline)
  ($checked-row-major-set) ($native-row-major-set-inline)
  ($native-character-ref-inline) ($native-character-code-inline) ($native-character-set-inline)
  ($native-simple-character-set-inline)
  ($native-character-set-code-inline)
  ($native-code-character-inline)
  ($native-make-character-vector-inline)
  ($native-make-string-inline)
  ($native-make-vector-inline)
  ($native-character-code-at-inline)
  ($native-character-code-at64-inline)
  ($native-character-code-at-unboxed-inline)
  ($native-character-code-at64-unboxed-inline)
  ($native-primary-apply) ($native-primary-apply-external) ($native-builtin-id) ($native-poll) ($native-apply-checkpoints) ($native-bit-checkpoints) ($fixed-call-checkpoints)
  ($native-frame-enter) ($native-frame-enter-ready) ($native-frame-leave) ($native-frame-captured)
  ($native-file-entry) ($native-file-call-miss) ($native-same-entry)
  ($native-tail-enter) ($native-tail-direct) ($native-tail-call) ($native-generic-tail-call)
  ($native-symbol-fixed-function) ($native-fixed-apply-ready) ($native-fixed-call)
  ($native-fixed-value-ready) ($native-fixed-capture-ready)
  ($native-ordinary-captured) ($native-fixed-captured-result)
  ($native-unary-captured) ($native-unary-primitive) ($native-call-values1-miss)
  ($native-call-values1-ready) ($native-capture-result) ($native-call-values1) ($native-call-captured1)
  ($native-call-captured) ($native-fixed-call-captured)
  ($bounded-structure-match) ($bound-structure-copy)
  ($bound-structure-sequence) ($bound-structure-predicate) ($structure-write-proven-p) ($bound-structure-access) ($native-direct-unary)
  ($fixed-structure-values) ($fixed-structure-apply) ($fixed-symbol-query) ($fixed-class-query)
  ($native-call1-leaf) ($native-call1-other) ($native-call1-fallback) ($fixed-input-character) ($fixed-character)
  ($native-small-binary) ($native-small-division) ($native-cons-store) ($fixed-cons-mutation) ($fixed-deposit-apply)
  ($native-call0) ($native-named0) ($native-call0-dispatch)
  ($accessor-binding) ($native-try-accessor)
  ($native-call1) ($native-named1) ($native-call1-dispatch) ($native-call1-ordinary) ($native-literal-call1-int64)
  ($native-call2) ($native-named2) ($native-call2-dispatch) ($native-call2-checked) ($native-call2-ready)
  ($native-call3) ($native-named3) ($native-call3-dispatch) ($native-call3-ready)
  ($native-call4) ($native-named4) ($native-call4-dispatch) ($native-call4-ready)
  ($native-ranked-coordinate-p) ($native-ranked-arguments-p) ($native-function-header-code)
  ($native-ranked-element) ($native-fixed-array-result) ($native-bit-header-result)
  ($native-standard-call0) ($native-standard-call1) ($native-standard-call2) ($native-typep-integer-range) ($native-standard-call3) ($native-standard-call4) ($native-i31-bit-mask) ($native-packed-map4)
  ($native-ieee-binary) ($native-ieee-binary-ready) ($native-ieee-float-pair) ($native-ieee-complex-pair)
  ($native-float-pair) ($native-float-flow) ($native-float-transport)
  ($native-float-combine) ($native-float-range)
  ($native-scalar-box)
  ($native-byte-literals) ($native-word-field)
  ($native-canonical-aref-p) ($native-check-aref-miss) ($native-primary-apply-ready)
  ($native-aref-low-word) ($native-aref-low-word64) ($native-aref-snapshot) ($native-aref-snapshot64)
  ($native-aref-snapshot-worker) ($native-aref-float-snapshot) ($native-set-aref-int64)
  ($native-packed-snapshot)
  ($native-aref-scalar-index) ($native-aref-scalar) ($native-aref-scalar-miss) ($native-aref-int64) ($native-aref-i31-index)
  ($short-primitive-apply) ($native-tail-dispatch) ($native-tail-arguments) ($native-fixed-tail-call)
  ($native-generic-fixed-tail-call)
  ($native-tail-call0) ($native-tail-call1) ($native-tail-call2) ($native-tail-call3) ($native-tail-call4)
  ($native-shared-wide-packet)
  (native-walk-wat))
