;;;; Core WasmGC object layout and error handling.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $error-code
    ()
    (i32)
  (:export "error-code")
  #@(global.get $error))

(define-runtime-function $vector-shape-length (($data (ref $vector))) (i32)
  (:locals ($length i32) ($word (ref null eq)))
  #@(local.set $length (i32.sub (array.len (local.get $data)) (i32.const 1)))
  #@(if (i32.gt_u (local.get $length) (i32.const 536870910))
    (then (return (i32.const -1))))
  #@(local.set $word (array.get $vector (local.get $data) (local.get $length)))
  #@(if (ref.is_null (local.get $word)) (then (return (local.get $length))))
  #@(if (ref.test (ref i31) (local.get $word))
    (then (if (i32.lt_u (i32.sub (i31.get_u (ref.cast (ref i31) (local.get $word))) (i32.const 1))
                          (i32.const 67108863))
      (then (return (local.get $length))))))
  #@(i32.const -1))

(define-runtime-function $vector-shape-p (($x (ref null any))) (i32)
  #@(block $miss (result (ref null any))
    (return (i32.ge_s
      (call $vector-shape-length (br_on_cast_fail $miss (ref null any) (ref $vector) (local.get $x)))
      (i32.const 0))))
  #@(drop)
  #@(i32.const 0))

(define-runtime-function $packed-kind (($x :nullable-object)) (i32)
  #@(struct.get $packed-vector $kind (ref.cast (ref $packed-vector) (local.get $x))))

(define-runtime-function $packed-length (($x :nullable-object)) (i32)
  #@(struct.get $packed-vector $dimension (ref.cast (ref $packed-vector) (local.get $x))))

(define-runtime-function $packed-valid-p (($x :nullable-object)) (i32)
  #@(i32.ge_s (call $packed-capacity (ref.cast (ref $packed-vector) (local.get $x)))
    (i32.const 0)))

(defun wat-header-kind (header)
  `(i32.and (struct.get $obj $tag ,header) (i32.const 63)))

(defun wat-ordinary-header-p (word)
  ;; I64.SHL uses only the low six bits, even for the full tag word.
  (let ((mask (miricl-compiler::native-special-header-mask)))
    ;; Designators, structure calls and checked hash-table accesses accept
    ;; these kinds directly. General arrays require a separate shape check.
    (assert (zerop (logand mask (logior (ash 1 6) (ash 1 8) (ash 1 23) (ash 1 29)))))
    (assert (logbitp 35 mask))
    `(i64.eqz (i64.and (i64.shl (i64.const 1) (i64.extend_i32_u ,word)) (i64.const ,mask)))))

(define-runtime-function $header-tag-valid-p (($x (ref $obj)) ($kind i32)) (i32)
  #@(if (i32.eq (local.get $kind) (i32.const 35)) (then (return (ref.test (ref $array) (local.get $x)))))
  (wat-string (wat-ordinary-header-p '(local.get $kind))))

(define-runtime-function $tag
    (($x :nullable-object))
    (i32)
  (:locals ($kind i32) ($object (ref $obj)))
  #@(if (ref.test (ref i31) (local.get $x)) (then (return (i32.const 1))))
  #@(if (ref.is_null (local.get $x)) (then (return (i32.const 0))))
  #@(if (ref.test (ref $cons) (local.get $x)) (then (return (i32.const 7))))
  ;; Only header objects enter this branch. A symbol or boxed number need
  ;; not run either of the independent array layout validators.
  #@(block $non-header (result (ref null eq))
    (local.set $object (br_on_cast_fail $non-header (ref null eq) (ref $obj) (local.get $x)))
    (local.set $kind ,(wat-header-kind '(local.get $object)))
    ,(wat-fail-when #@(i32.eqz (call $header-tag-valid-p (local.get $object) (local.get $kind))) :malformed-form)
    (return (local.get $kind)))
  #@(drop)
  #@(if (ref.test (ref $packed-vector) (local.get $x))
    (then
      ,(wat-fail-when #@(i32.eqz (call $packed-valid-p (local.get $x))) :malformed-form)
      (local.set $kind (call $packed-kind (local.get $x)))
      (if (i32.or (i32.eq (local.get $kind) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 3))) (then (return (i32.const 10))))
      (if (i32.eq (local.get $kind) (i32.const 2)) (then (return (i32.const 36))))
      (return (i32.const 35))))
  #@(if (call $vector-shape-p (local.get $x)) (then (return (i32.const 34))))
  (wat-fail :malformed-form)
  #@(unreachable))

(defun wat-admit-value (value fallback &key cons-first)
  ;; Retain the narrowed reference on success. List and packet scans favor
  ;; conses, while checked argument and result reads favor ordinary headers.
  ;; A reserved header falls through BR_IF to the same checks as a nonheader.
  (let ((pair '(br_on_cast $admitted (ref null any) (ref $cons))))
    #@(block $admitted (result (ref null eq))
      (block $other (result (ref null any))
        (br_on_cast $admitted (ref null any) (ref null i31) ,value)
        ,@(when cons-first (list pair))
        (local.set $header (br_on_cast_fail $other (ref null any) (ref $obj)))
        (br_if $admitted (local.get $header)
          ,(wat-ordinary-header-p '(struct.get $obj $tag (local.get $header)))))
      ,@(unless cons-first (list pair))
      ,fallback)))

(define-runtime-function $lisp-value-p (($x (ref null any))) (i32)
  (:locals ($header (ref $obj)))
  (wat-admit-value '(local.get $x) '(return_call $array-value-p) :cons-first t)
  #@(drop)
  #@(i32.const 1))

;; The scan already owns the element. Keep common cases in the loop
;; and retain the array checks for packed and ordinary vector layouts.
(defun wat-scan-value (value)
  (wat-fragment (wat-admit-value value
    (runtime-wat-sequence
      #@(br_if $invalid (i32.eqz (call $array-value-p)))
      #@(ref.null eq)))))

;; Only the three array layouts remain after direct admission.
(define-runtime-function $array-value-p (($x (ref null any))) (i32)
  #@(block $not-array (result (ref null any))
    (return (i32.eq ,(wat-header-kind '(br_on_cast_fail $not-array (ref null any) (ref $array) (local.get $x)))
      (i32.const 35))))
  #@(drop)
  #@(if (ref.test (ref $packed-vector) (local.get $x))
    (then (return (call $packed-valid-p (ref.cast (ref $packed-vector) (local.get $x))))))
  #@(call $vector-shape-p (local.get $x)))

(define-runtime-function $checked-consp (($x (ref null any))) (i32)
  #@(if (ref.test (ref $cons) (local.get $x)) (then (return (i32.const 1))))
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $x))) :malformed-form)
  #@(i32.const 0))

;; The N header field denotes sign for integers and metadata for heap objects.
;; Immediate integers have no header; obtain their sign with native comparisons.
(define-runtime-function $value-n (($x :nullable-object)) (i32)
  (:locals ($value i32))
  #@(if (ref.test (ref i31) (local.get $x))
    (then (local.set $value (i31.get_s (ref.cast (ref i31) (local.get $x))))
      (return (i32.sub (i32.gt_s (local.get $value) (i32.const 0))
                       (i32.lt_s (local.get $value) (i32.const 0))))))
  #@(if (ref.test (ref $vector) (local.get $x)) (then (return (i32.const 0))))
  #@(if (ref.test (ref $packed-vector) (local.get $x))
    (then
      (if (i32.eq (call $packed-kind (local.get $x)) (i32.const 2))
        (then (return_call $packed-length (local.get $x))))
      (if (i32.eq (call $packed-kind (local.get $x)) (i32.const 3)) (then (return (i32.const 1))))
      (if (i32.eq (call $packed-kind (local.get $x)) (i32.const 1)) (then (return (i32.const 0))))
      (return_call $array-kind-flags (call $packed-kind (local.get $x)))))
  ;; Generic dispatch can ask for numeric metadata before selecting a heap kind.
  #@(if (ref.test (ref $cons) (local.get $x)) (then (return (i32.const 0))))
  #@(struct.get $obj $n (ref.cast (ref $obj) (local.get $x))))

(define-runtime-function $allocate-object-tag (($tag i32)) (i32)
  ;; Reuse the tag word's spare bits for a stable identity hash. Wrapping can
  ;; create collisions, which the table handles; it never changes an existing ID.
  #@(global.set $object-serial (i32.add (global.get $object-serial) (i32.const 64)))
  #@(i32.or (local.get $tag) (global.get $object-serial)))

(define-runtime-function $node
    (($tag i32) ($n i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object))
    (:object)
  (:locals ($page (ref null $objects)) ($cached :nullable-object) ($character :object))
  ;; Character identities are canonical across readers, strings, CODE-CHAR and
  ;; compiled constants. Lazy pages avoid rooting an entire Unicode table.
  #@(if (i32.eq (local.get $tag) (i32.const 16))
    (then
      (local.set $page (array.get $object-pages (global.get $character-pages)
        (i32.shr_u (local.get $n) (i32.const 8))))
      (if (ref.is_null (local.get $page))
        (then
          (local.set $page (array.new_default $objects (i32.const 256)))
          (array.set $object-pages (global.get $character-pages)
            (i32.shr_u (local.get $n) (i32.const 8)) (local.get $page))))
      (local.set $cached (array.get $objects (ref.as_non_null (local.get $page))
        (i32.and (local.get $n) (i32.const 255))))
      (if (i32.eqz (ref.is_null (local.get $cached)))
        (then (return (ref.as_non_null (local.get $cached)))))
      (local.set $character ,(wat-new-object :character :n #@(local.get $n)))
      (array.set $objects (ref.as_non_null (local.get $page))
        (i32.and (local.get $n) (i32.const 255)) (local.get $character))
      (return (local.get $character))))
  (wat-new-object #@(local.get $tag)
                  :n #@(local.get $n)
                  :a #@(local.get $a)
                  :b #@(local.get $b)
                  :c #@(local.get $c)))

(defun wat-designator-header (value kind hit miss &key header-only)
  ;; Both designator kinds are ordinary on every physical $obj subtype.
  ;; A function is a frequent negative SYMBOLP test in call dispatch.
  ;; HEADER-ONLY predicates reject other physical shapes without inspecting
  ;; them. The general queries must still diagnose malformed nonheaders.
  (let ((other (ecase kind (6 8) (8 6))))
    (runtime-wat-sequence
      #@(block $non-header (result (ref null eq))
        (local.set $header (br_on_cast_fail $non-header (ref null eq) (ref $obj) (local.get ,value)))
        (if (i32.eq (local.tee $kind ,(wat-header-kind '(local.get $header))) (i32.const ,kind))
          (then (return ,(wat-fragment hit))))
        (if (i32.eq (local.get $kind) (i32.const ,other)) (then (return (i32.const ,miss))))
        ,(wat-fail-when #@(i32.eqz (call $header-tag-valid-p (local.get $header) (local.get $kind)))
          :malformed-form)
        (return (i32.const ,miss)))
      #@(drop)
      (if header-only "" #@(drop (call $tag (local.get ,value))))
      #@(i32.const ,miss))))

(define-runtime-function $header-symbol-p (($value :nullable-object)) (i32)
  (:locals ($header (ref $obj)) ($kind i32))
  (wat-designator-header '$value 6 #@(i32.const 1) 0 :header-only t))

(define-runtime-function $id
    (($x :nullable-object))
    (i32)
  (:locals ($header (ref $obj)) ($kind i32))
  #@(if (ref.is_null (local.get $x)) (then (return (i32.const 0))))
  (wat-designator-header '$x 6 #@(struct.get $obj $n (local.get $header)) -1))

(define-runtime-function $symbol
    (($id i32))
    (:object)
  #@(if (i32.lt_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
    (then (return (ref.as_non_null (array.get $objects (global.get $symbols) (local.get $id))))))
  #@(ref.as_non_null (array.get $objects
    (ref.as_non_null (array.get $object-pages (global.get $symbol-pages) (i32.shr_u (local.get $id) (i32.const 8))))
    (i32.and (local.get $id) (i32.const 255)))))

(define-runtime-function $bool
    (($x i32))
    (:nullable-object)
  #@(if (result (ref null eq)) (local.get $x)
      (then (call $symbol (i32.const 1))) (else (ref.null eq))))

;; Bootstrap identities are dense and hot. Later symbol IDs may be separated
;; by millions of ephemeral gensyms, so their bindings use lazy 256-cell pages.
(define-runtime-function $symbol-index-get (($index (ref $symbol-index)) ($id i32)) (:nullable-object)
  (:locals ($pages (ref $object-pages)) ($page (ref null $objects)))
  #@(if (i32.lt_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
    (then (return (array.get $objects (struct.get $symbol-index $dense (local.get $index)) (local.get $id)))))
  #@(local.set $pages (struct.get $symbol-index $pages (local.get $index)))
  #@(if (i32.ge_u (i32.shr_u (local.get $id) (i32.const 8)) (array.len (local.get $pages)))
    (then (return (ref.null eq))))
  #@(local.set $page (array.get $object-pages (local.get $pages) (i32.shr_u (local.get $id) (i32.const 8))))
  #@(if (ref.is_null (local.get $page)) (then (return (ref.null eq))))
  #@(array.get $objects (local.get $page) (i32.and (local.get $id) (i32.const 255))))

(define-runtime-function $symbol-index-set
    (($index (ref $symbol-index)) ($id i32) ($value :nullable-object)) ()
  (:locals ($pages (ref $object-pages)) ($new (ref $object-pages)) ($page (ref null $objects)) ($slot i32))
  #@(if (i32.lt_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
    (then (array.set $objects (struct.get $symbol-index $dense (local.get $index)) (local.get $id) (local.get $value))
      (return)))
  #@(local.set $pages (struct.get $symbol-index $pages (local.get $index)))
  #@(local.set $slot (i32.shr_u (local.get $id) (i32.const 8)))
  #@(if (i32.ge_u (local.get $slot) (array.len (local.get $pages)))
    (then
      (if (ref.is_null (local.get $value)) (then (return)))
      (local.set $new (array.new_default $object-pages (i32.mul (i32.add (local.get $slot) (i32.const 1)) (i32.const 2))))
      (array.copy $object-pages $object-pages (local.get $new) (i32.const 0) (local.get $pages) (i32.const 0)
        (array.len (local.get $pages)))
      (local.set $pages (local.get $new))
      (struct.set $symbol-index $pages (local.get $index) (local.get $pages))))
  #@(local.set $page (array.get $object-pages (local.get $pages) (local.get $slot)))
  #@(if (ref.is_null (local.get $page))
    (then
      (if (ref.is_null (local.get $value)) (then (return)))
      (local.set $page (array.new_default $objects (i32.const 256)))
      (array.set $object-pages (local.get $pages) (local.get $slot) (local.get $page))))
  #@(array.set $objects (local.get $page) (i32.and (local.get $id) (i32.const 255)) (local.get $value)))

(defun empty-symbol-index-wat ()
  (wat-fragment #@(struct.new $symbol-index
    (array.new_default $objects (i32.const ,(length *runtime-symbols*)))
    (array.new_default $object-pages (i32.const 0)))))

(defun cons-layout-fields ()
  (loop for (name type) in (miricl-compiler::native-cons-layout)
        collect `(field ,(ecase name (:hash '$hash) (:car '$car) (:cdr '$cdr))
                        (mut ,(ecase type (:i32 'i32) (:eq '(ref null eq)))))))

;; The JS adapter constructs simple strings using these same canonical
;; WasmGC types. Keep both declarations independent of larger rec groups.
(define-runtime-section packed-vector-types-wat ()
  #@(type $array-blocks (array (mut v128)))
  #@(type $packed-vector (struct (field $hash (mut i32)) (field $dimension i32)
    (field $kind i32) (field $blocks (ref $array-blocks)))))

(define-runtime-section object-runtime-wat (&key wasi)
  ;; Minimal recursive groups are part of the compiled-code ABI. A module
  ;; declaring DIGITS, OBJ and CONS shares these identities across modules.
  #@(type $digits (array (mut i32)))
  #@(rec (type $obj (sub (struct
                  (field $tag i32) (field $n (mut i32)) (field $f f64)
                  (field $digits (ref null $digits))
                  (field $a (mut (ref null eq)))
                  (field $b (mut (ref null eq)))
                  (field $c (mut (ref null eq)))))))
  #@(type $cons (sub (struct ,@(cons-layout-fields))))
  #@(type $compiled-form (sub final $cons (struct ,@(cons-layout-fields) (field $flags i32))))
  #@(type $objects (array (mut (ref null eq))))
  (packed-vector-types-wat)
  ;; Source lexical environments retain the actual name object. Transient
  ;; gensyms are deliberately absent from the global symbol-ID registry.
  #@(type $environment-binding (sub final $obj (struct
        (field $tag i32) (field $n (mut i32)) (field $f f64)
        (field $digits (ref null $digits))
        (field $a (mut (ref null eq))) (field $b (mut (ref null eq)))
        (field $c (mut (ref null eq))) (field $name (ref null eq)))))
  ;; Scalar payloads stay out of the common object layout. DIGITS is NIL;
  ;; only this subtype carries an i64, rather than a separately allocated array.
  #@(type $fixnum (sub final $obj (struct
        (field $tag i32) (field $n (mut i32)) (field $f f64)
        (field $digits (ref null $digits))
        (field $a (mut (ref null eq))) (field $b (mut (ref null eq)))
        (field $c (mut (ref null eq))) (field $value i64))))
  #@(type $source-entry (sub final $cons (struct ,@(cons-layout-fields)
        (field $dirty (mut i32)) (field $buffer (mut (ref null eq))) (field $modified (mut f64)))))
  #@(type $object-pages (array (mut (ref null $objects))))
  #@(type $symbol-index (struct (field $dense (ref $objects)) (field $pages (mut (ref $object-pages)))))
      ;; B stages restored weak entries; C owns the strong backing.
  #@(type $hash-table (sub final $obj (struct
        (field $tag i32) (field $n (mut i32)) (field $f f64)
        (field $digits (ref null $digits))
        (field $a (mut (ref null eq))) (field $b (mut (ref null eq)))
        (field $c (mut (ref null eq)))
        (field $size-hint (ref null eq)) (field $rehash-size (ref null eq))
        (field $rehash-threshold (ref null eq))
        (field $hash-version (mut i64)) (field $hash-epoch (mut (ref null eq)))
        (field $hash-layout-version (mut i64)) (field $hash-layout-epoch (mut (ref null eq)))
        (field $hash-test-kind (mut i32))
        (field $hash-predicate (mut (ref null eq)))
        (field $hash-function (mut (ref null eq)))
        (field $hash-source (mut (ref null eq)))
        (field $hash-source-slot (mut i32))
        (field $hash-destination-step (mut i32)))))
      ;; Only vectors carry a reference array; ordinary objects keep their layout.
  ;; The plain final $objects type remains the private packet ABI.
  #@(type $vector-base (sub (array (mut (ref null eq)))))
  #@(type $vector (sub final $vector-base (array (mut (ref null eq)))))
      ;; General arrays own mutable shape/view metadata, not extra fields in OBJ.
  #@(type $array (sub final $obj (struct
        (field $tag i32) (field $n (mut i32)) (field $f f64)
        (field $digits (ref null $digits))
        (field $a (mut (ref null eq))) (field $b (mut (ref null eq)))
        (field $c (mut (ref null eq)))
        (field $shape (mut (ref $digits))) (field $offset (mut i32)) (field $fill (mut i32)))))
  #@(type $text-stream (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64)
    (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $data (mut (ref $digits))) (field $length (mut i32)) (field $closed (mut i32)))))
  ;; Structure and metadata method wrappers retain their interpreted source
  ;; and environment, with direct call metadata confined to this subtype.
  #@(type $direct-function (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64)
    (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $owner (ref null eq)) (field $slot (ref null eq)) (field $mode i32))))
  #@(type $generic-discriminator (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64)
    (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $owner (ref null eq)))))
  ;; Class records own a transient cache of their latest instance layout.
  #@(type $class-storage (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $descriptor (mut (ref null $objects))))))
  ;; The wrapper's A is ordinary instance storage. Its B holds this
  ;; separate semantic store, with derived metadata in C.
  #@(type $generic-state (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64)
    (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq)))
    (field $owner (ref $obj)))))
  #@(memory (export "memory") 2)
  #@(global $object-serial (mut i32) (i32.const 0))
  #@(global $character-pages (ref $object-pages)
    (array.new_default $object-pages (i32.const 4352)))
  #@(global $error (export "error") (mut i32) (i32.const 0))
  #@(tag $transfer (export "native-transfer"))
  #@(func $trap
      ,(if wasi '(throw $guest-error) '(unreachable)))
  ($error-code)
  ($vector-shape-length) ($vector-shape-p) ($packed-kind) ($packed-length) ($packed-valid-p) ($header-tag-valid-p) ($tag)
  ($lisp-value-p) ($array-value-p) ($checked-consp)
  ($value-n)
  ($allocate-object-tag)
  ($node)
  ($header-symbol-p) ($id)
  ($symbol)
  ($symbol-index-get) ($symbol-index-set)
  ($bool))
