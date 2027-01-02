;;;; WasmGC accessors for persistent images, generated from the runtime layout.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defvar *core-types*)
(defvar *core-roots*)

;; Evaluation stacks, host handles, and scheduler state belong to the new
;; process. These roots are the mutable, persistent state of the Lisp system.
(defparameter *core-root-names*
  '($object-serial $character-pages $nil-package $nil-name $next-symbol $symbols $symbol-pages
    $package-indexes $mop-package $implementation-package $packages $package-local-names
    $cl-package $keyword-package $package-bound $current-package $next-package
    $value-bindings $function-bindings $setf-bindings $standard-function-bindings $standard-setf-bindings
    $canonical-builtin-functions $hash-test-registry
    $nil-plist $gentemp-counter $setf-functions $specials
    $derived-types $derived-type-first $condition-classes $condition-class-index $class-bindings $clos-library-symbols
    $macro-bindings $compiler-macros $setf-expanders $symbol-macros $loop-library-symbols
    $loop-expansions $loop-expansion-slot $source-files $source-directories $source-deleted
    $standard-dispatch-functions $character-alpha-table $character-names $character-name-index
    $two-over-pi $random-seeder))

(defun core-mut-p (type)
  (and (consp type) (string-equal (car type) 'mut)))

(defun core-unmut (type)
  (if (core-mut-p type) (second type) type))

(defun core-wat-declaration (form)
  (destructuring-bind (kind &rest args) form
    (cond ((string-equal kind 'rec) (mapc #'core-wat-declaration args))
          ((string-equal kind 'type)
           (destructuring-bind (name definition) args
             (let ((layout (if (string-equal (car definition) 'sub)
                               (car (last definition)) definition)))
               (when (member (car layout) '(struct array) :test #'string-equal)
                 (push (cons name layout) *core-types*)))))
          ((and (string-equal kind 'global) (member (first args) *core-root-names* :test #'string-equal))
           (destructuring-bind (name type initial) args
             (push (list name (core-unmut type)) *core-roots*)
             (return-from core-wat-declaration `(,kind ,name (mut ,(core-unmut type)) ,initial))))))
  form)

(defun core-field-code (type)
  (cond ((consp type) (if (member (car (last type)) '($native-entry $native-direct-entry func) :test #'string-equal) #\e #\r))
        ((member type '(i32 i8 f32) :test #'string-equal) #\i)
        ((or (string-equal type 'i64) (string-equal type 'f64)) #\l)
        (t (error "Unsupported core image field type ~S" type))))

(defun core-field-signature (types)
  (map 'string #'core-field-code types))

(defun core-external-type (type)
  (ecase (core-field-code type)
    (#\e 'funcref) (#\r 'externref) (#\i 'i32) (#\l 'i64)))

(defun core-field-read (type expression)
  (case (core-field-code type)
    (#\r `(extern.convert_any ,expression))
    (otherwise (cond ((and (symbolp type) (string-equal type 'f64)) `(i64.reinterpret_f64 ,expression))
                     ((and (symbolp type) (string-equal type 'f32)) `(i32.reinterpret_f32 ,expression))
                     (t expression)))))

(defun core-field-write (type expression)
  (case (core-field-code type)
    (#\e `(block (result ,type)
            ,(wat-fail-when
              (wat-fragment (wat-string
                (if (string-equal (second type) 'func)
                    `(i32.eqz (call $native-entry-valid ,expression (i32.const 3)))
                    `(i32.eqz (ref.test ,type ,expression))))) :malformed-form)
            (ref.cast ,type ,expression)))
    (#\r `(ref.cast ,type (any.convert_extern ,expression)))
    (otherwise (cond ((and (symbolp type) (string-equal type 'f64)) `(f64.reinterpret_i64 ,expression))
                     ((and (symbolp type) (string-equal type 'f32)) `(f32.reinterpret_i32 ,expression))
                     (t expression)))))

(defun core-field-default (type)
  (cond ((atom type) `(,(intern (format nil "~A.CONST" (string-upcase type)) :miricl) 0))
        ((string-equal (second type) 'null) `(ref.null ,(third type)))
        (t
         (let ((name (second type)))
           (assert (string-equal (second (assoc name *core-types* :test #'string-equal)) 'array))
           `(array.new_default ,name (i32.const 0))))))

(defun core-field-variable (index)
  (make-symbol (format nil "$value~D" index)))

(defun core-root-functions (layouts)
  (assert (= (length *core-root-names*) (length *core-roots*)))
  (let* ((roots (reverse *core-roots*))
         (types (mapcar #'second roots))
         (canonical (position '$canonical-builtin-functions roots :key #'first :test #'string-equal))
         (serial (position '$object-serial roots :key #'first :test #'string-equal))
         (next-symbol (position '$next-symbol roots :key #'first :test #'string-equal))
         (bank-sizes (mapcar #'length (list *runtime-symbols* *loop-library-symbols* *clos-library-symbols*)))
         (bindings (mapcar (lambda (name) (position name roots :key #'first :test #'string-equal))
                           '($function-bindings $setf-bindings
                             $standard-function-bindings $standard-setf-bindings)))
         (binding-layout (append
                           (mapcar (lambda (name) (position name layouts :key #'car :test #'string-equal))
                                   '($symbol-index $objects $object-pages))
                           bindings)))
    `((func $core-symbols-valid (param $slots (ref $objects)) (param $base i32) (param $size i32) (result i32)
        (local $index i32) (local $symbol (ref null eq)) (local $header (ref $obj))
        (if (i32.ne (array.len (local.get $slots)) (local.get $size)) (then (return (i32.const 0))))
        (if (i32.eqz (local.get $base))
          (then
            (if (i32.eqz (ref.is_null (array.get $objects (local.get $slots) (i32.const 0))))
              (then (return (i32.const 0))))
            (local.set $index (i32.const 1))))
        (block $done (loop $next
          (br_if $done (i32.eq (local.get $index) (local.get $size)))
          (local.set $symbol (array.get $objects (local.get $slots) (local.get $index)))
          (if (i32.eqz (ref.test (ref $obj) (local.get $symbol))) (then (return (i32.const 0))))
          (local.set $header (ref.cast (ref $obj) (local.get $symbol)))
          (if (i32.or (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 6))
                      (i32.ne (struct.get $obj $n (local.get $header)) (i32.add (local.get $base) (local.get $index))))
            (then (return (i32.const 0))))
          (local.set $index (i32.add (local.get $index) (i32.const 1)))
          (br $next)))
        (i32.const 1))
      (func $core-callable-slots-valid (param $slots (ref $objects)) (result i32)
        (local $index i32) (local $value (ref null eq))
        (block $done (loop $next
          (br_if $done (i32.eq (local.get $index) (array.len (local.get $slots))))
          (local.set $value (array.get $objects (local.get $slots) (local.get $index)))
          (if (i32.eqz (ref.is_null (local.get $value)))
            (then
              (if (i32.eqz (ref.test (ref $obj) (local.get $value)))
                (then (return (i32.const 0))))
              (if (i32.ne (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $value)))
                                    (i32.const 63)) (i32.const 8))
                (then (return (i32.const 0))))))
          (local.set $index (i32.add (local.get $index) (i32.const 1)))
          (br $next)))
        (i32.const 1))
      (func $core-canonical-slots-valid (param $slots (ref $objects)) (result i32)
        (local $index i32) (local $value (ref null eq)) (local $header (ref $obj))
        (local $code i32)
        (if (i32.ne (array.len (local.get $slots)) (i32.const ,(* 2 (length *runtime-symbols*))))
          (then (return (i32.const 0))))
        (block $done (loop $next
          (br_if $done (i32.eq (local.get $index) (array.len (local.get $slots))))
          (local.set $value (array.get $objects (local.get $slots) (local.get $index)))
          (if (i32.eqz (ref.is_null (local.get $value)))
            (then
              ;; APPLY honors a native entry before reading a builtin's code.
              (if (i32.or (ref.test (ref $native-function) (local.get $value))
                    (i32.eqz (ref.test (ref $obj) (local.get $value))))
                (then (return (i32.const 0))))
              (local.set $header (ref.cast (ref $obj) (local.get $value)))
              (local.set $code (i32.add (i32.shr_u (local.get $index) (i32.const 1)) (i32.const 1)))
              (if (i32.or (i32.ne (i32.and (struct.get $obj $tag (local.get $header)) (i32.const 63)) (i32.const 8))
                    (i32.ne (struct.get $obj $n (local.get $header))
                      (select (i32.sub (i32.const 0) (local.get $code)) (local.get $code)
                        (i32.and (local.get $index) (i32.const 1)))))
                (then (return (i32.const 0))))))
          (local.set $index (i32.add (local.get $index) (i32.const 1)))
          (br $next)))
        (i32.const 1))
      (func $core-function-index-valid (param $root (ref $symbol-index)) (result i32)
        (local $dense (ref $objects)) (local $pages (ref $object-pages))
        (local $page (ref null $objects)) (local $index i32)
        (local.set $dense (struct.get $symbol-index $dense (local.get $root)))
        (if (i32.ne (array.len (local.get $dense)) (i32.const ,(length *runtime-symbols*)))
          (then (return (i32.const 0))))
        (if (i32.eqz (call $core-callable-slots-valid (local.get $dense)))
          (then (return (i32.const 0))))
        (local.set $pages (struct.get $symbol-index $pages (local.get $root)))
        (block $done (loop $next
          (br_if $done (i32.eq (local.get $index) (array.len (local.get $pages))))
          (local.set $page (array.get $object-pages (local.get $pages) (local.get $index)))
          (if (i32.eqz (ref.is_null (local.get $page)))
            (then
              (if (i32.ne (array.len (local.get $page)) (i32.const 256))
                (then (return (i32.const 0))))
              (if (i32.eqz (call $core-callable-slots-valid (ref.as_non_null (local.get $page))))
                (then (return (i32.const 0))))))
          (local.set $index (i32.add (local.get $index) (i32.const 1)))
          (br $next)))
        (i32.const 1))
      (func (export "core-slot-symbol-roots") (result i32 i32)
        ,@(loop for name in '($symbols $clos-library-symbols)
                collect `(i32.const ,(position name roots :key #'first :test #'string-equal))))
      (func (export "core-function-binding-layout") (result ,@(mapcar (constantly 'i32) binding-layout))
        ,@(loop for index in binding-layout collect `(i32.const ,index)))
      (func (export ,(concatenate 'string "core-roots:" (core-field-signature types)))
        (result ,@(mapcar #'core-external-type types))
        ,@(loop for (name type) in roots collect (core-field-read type `(global.get ,name))))
      (func (export "core-set-roots")
        ,@(loop for type in types for index from 0
                collect `(param ,(core-field-variable index) ,(core-external-type type)))
        (result i32)
        ;; A nonzero result identifies the rejected root. All checks precede
        ;; publication, including when the core entry is called directly.
        ,@(loop for type in types for index from 0 when (eql #\r (core-field-code type))
                collect `(if (i32.eqz (ref.test ,type (any.convert_extern
                                           (local.get ,(core-field-variable index)))))
                           (then (return (i32.const ,(1+ index))))))
        ;; Object allocation ORs the tag into the low six bits. Identity
        ;; hashing also relies on aligned increments to skip serial zero.
        (if (i32.and (local.get ,(core-field-variable serial)) (i32.const 63))
          (then (return (i32.const ,(1+ serial)))))
        ;; The library reader resolves private operands by bank and offset.
        ;; Check their dense bootstrap IDs before publishing any root.
        ;; Uninterned operands need not have entries in the symbol pages.
        ;; INITIALIZE must already have installed this VM's prefix table.
        (if (i32.eqz (array.len (global.get $clos-library-symbols)))
          (then (return (i32.const ,(1+ (position '$clos-library-symbols roots :key #'first :test #'string-equal))))))
        (if (i32.lt_s (local.get ,(core-field-variable next-symbol)) (i32.const ,(reduce #'+ bank-sizes)))
          (then (return (i32.const ,(1+ next-symbol)))))
        ,@(loop with base = 0 for name in '($symbols $loop-library-symbols $clos-library-symbols)
                for size in bank-sizes for index = (position name roots :key #'first :test #'string-equal)
                collect `(if (i32.eqz (call $core-symbols-valid
                              ,(core-field-write '(ref $objects) `(local.get ,(core-field-variable index)))
                              (i32.const ,base) (i32.const ,size)))
                           (then (return (i32.const ,(1+ index)))))
                do (incf base size))
        (if (i32.eqz (call $core-canonical-slots-valid
                       ,(core-field-write '(ref $objects) `(local.get ,(core-field-variable canonical)))))
          (then (return (i32.const ,(1+ canonical)))))
        ,@(loop for index in bindings
                collect `(if (i32.eqz (call $core-function-index-valid
                              ,(core-field-write '(ref $symbol-index)
                                                 `(local.get ,(core-field-variable index)))))
                           (then (return (i32.const ,(1+ index))))))
        ,@(loop for (name type) in roots for index from 0
                collect `(global.set ,name ,(core-field-write type `(local.get ,(core-field-variable index)))))
        (call $initialize-standard-dispatch)
        ;; Restored protocol bindings must earn eligibility under the new epoch.
        (global.set $generic-protocol-dirty (i32.const 1))
        (global.set $generic-metadata-proof (ref.null eq))
        (global.set $generic-dispatch-version (call $cons (ref.null eq) (ref.null eq)))
        (global.set $slot-access-token (global.get $generic-dispatch-version))
        (call $clear-structure-indices)
        (i32.const 0)))))

;; The image wire stores each SIMD block as two little-endian i64 words.
;; v128 never crosses the JavaScript calling convention.
(defun core-block-array-functions (id)
  (let* ((blocks '(ref.cast (ref $array-blocks) (any.convert_extern (local.get $array))))
         (bound (wat-fail-when (wat-fragment (wat-string
                  `(i32.ge_u (i32.shr_u (local.get $index) (i32.const 1)) (array.len ,blocks))))
                  :malformed-form)))
    `((func (export "core-blocks-from-narrow") (param $ptr i32) (param $count i32) (result externref)
        (local $blocks (ref $array-blocks)) (local $block i32) (local $tail v128)
        (local.set $blocks (array.new_default $array-blocks
          (i32.shr_u (i32.add (local.get $count) (i32.const 3)) (i32.const 2))))
        ;; Each byte is the low byte of one i32 lane. The writer elides up
        ;; to three trailing zero lanes. Read only the supplied bytes.
        (block $done (loop $copy
          (br_if $done (i32.lt_u (local.get $count) (i32.const 4)))
          (array.set $array-blocks (local.get $blocks) (local.get $block)
            (i32x4.extend_low_i16x8_u
              (i16x8.extend_low_i8x16_u (i32x4.splat (i32.load align=1 (local.get $ptr))))))
          (local.set $block (i32.add (local.get $block) (i32.const 1)))
          (local.set $ptr (i32.add (local.get $ptr) (i32.const 4)))
          (local.set $count (i32.sub (local.get $count) (i32.const 4)))
          (br $copy)))
        (if (local.get $count) (then
          (local.set $tail (i32x4.replace_lane 0 (local.get $tail) (i32.load8_u (local.get $ptr))))
          (if (i32.gt_u (local.get $count) (i32.const 1)) (then
            (local.set $tail (i32x4.replace_lane 1 (local.get $tail) (i32.load8_u offset=1 (local.get $ptr))))
            (if (i32.eq (local.get $count) (i32.const 3)) (then
              (local.set $tail (i32x4.replace_lane 2 (local.get $tail) (i32.load8_u offset=2 (local.get $ptr))))))))
          (array.set $array-blocks (local.get $blocks) (local.get $block) (local.get $tail))))
        (extern.convert_any (local.get $blocks)))
      (func (export ,(format nil "core-array:~D:l" id))
        (param $array externref) (result i32)
        (i32.shl (array.len ,blocks) (i32.const 1)))
      (func (export ,(format nil "core-new:~D" id))
        (param $length i32) (result externref)
        ,(wat-fail-when #@(i32.or (i32.lt_s (local.get $length) (i32.const 0))
          (i32.and (local.get $length) (i32.const 1))) :malformed-form)
        (extern.convert_any (array.new_default $array-blocks
          (i32.shr_u (local.get $length) (i32.const 1)))))
      (func (export ,(format nil "core-read:~D" id))
        (param $array externref) (param $index i32) (result i64)
        ,bound (call $array-word-get ,blocks (local.get $index)))
      (func (export ,(format nil "core-set:~D" id))
        (param $array externref) (param $index i32) (param $element i64)
        ,bound (call $array-word-set ,blocks (local.get $index) (local.get $element))))))

(defun core-array-functions (name id type)
  (when (string-equal name '$array-blocks)
    (return-from core-array-functions (core-block-array-functions id)))
  (let ((value (if (string-equal name '$vector)
                   '(call $vector-data (any.convert_extern (local.get $array)))
                   `(ref.cast (ref ,name) (any.convert_extern (local.get $array)))))
        (packed (and (symbolp type) (string-equal type 'i8))))
    `((func (export ,(format nil "core-array:~D:~C" id (core-field-code type)))
        (param $array externref) (result i32) ,(if (string-equal name '$vector) `(call $vector-length ,value) `(array.len ,value)))
      (func (export ,(format nil "core-read:~D" id))
        (param $array externref) (param $index i32) (result ,(core-external-type type))
        ,@(when (string-equal name '$vector)
            (list (wat-fail-when (wat-fragment (wat-string
              `(i32.ge_u (local.get $index) (call $vector-length ,value)))) :malformed-form)))
        ,(core-field-read type `(,(if packed 'array.get_u 'array.get) ,name ,value (local.get $index))))
      (func (export ,(format nil "core-new:~D" id))
        (param $length i32) (result externref)
        (extern.convert_any ,(if (string-equal name '$vector) '(call $vector-allocate (local.get $length))
                                  `(array.new_default ,name (local.get $length)))))
      (func (export ,(format nil "core-set:~D" id))
        (param $array externref) (param $index i32) (param $element ,(core-external-type type))
        ,@(when (string-equal name '$vector)
            (list (wat-fail-when (wat-fragment (wat-string
              `(i32.ge_u (local.get $index) (call $vector-length ,value)))) :malformed-form)))
        ,@(when packed
            (list (wat-fail-when #@(i32.gt_u (local.get $element) (i32.const 255)) :malformed-form)))
        ;; Indexed property keys refer to the current bootstrap banks.
        ,@(when (string-equal name '$objects)
            `((if (i32.or (ref.eq ,value (global.get $symbols))
                          (i32.or (ref.eq ,value (global.get $clos-library-symbols))
                                  (ref.eq ,value (global.get $loop-library-symbols))))
                (then (call $clear-structure-indices)))))
        (array.set ,name ,value (local.get $index) ,(core-field-write type '(local.get $element)))))))

(defun core-struct-functions (name id fields)
  ;; The snapshot's presence and discovery masks each occupy one u32.
  (when (> (length fields) 32)
    (error "Cannot save ~S with ~D fields. Snapshot masks support at most 32." name (length fields)))
  (let* ((native (member name '($native-function $native-located-function $native-debug-function)
                         :test #'string-equal))
         ;; A descriptor is installed at construction. Only the runtime
         ;; can detach it, so it remains read-only in the image interface.
         (types (loop for field in fields for type = (car (last field))
                      collect (if (and native (string-equal (second field) '$debug-code))
                                  (core-unmut type) type)))
         ;; Executable proof hints are process-local. Immutable fields are
         ;; constructor arguments, so merely omitting CORE-SET is insufficient.
         (transient (loop for field in fields collect
                      (or (and (member name '($native-direct-code $native-arity-code) :test #'string-equal)
                               (string-equal (second field) '$call-proof))
                          (and (string-equal name '$class-storage)
                               (string-equal (second field) '$descriptor))
                          (and (string-equal name '$generic-state)
                               (string-equal (second field) '$c)))))
         (value `(ref.cast (ref ,name) (any.convert_extern (local.get $object))))
         ;; A read through the OBJ supertype also exports the underlying
         ;; list. Revoke its private projection before exporting or writing B.
         (expose (when (member name '($obj $class-storage) :test #'string-equal)
                   `((call $forget-structure-properties ,value))))
         (signature (map 'string (lambda (type)
                      (let ((code (core-field-code (core-unmut type))))
                        (if (core-mut-p type) (char-upcase code) code))) types)))
    `((func (export ,(format nil "core-read:~D:~A" id signature))
        (param $object externref) (result ,@(mapcar (lambda (type) (core-external-type (core-unmut type))) types))
        ,@expose
        ,@(loop for field in types for hidden in transient for index from 0
                collect (core-field-read (core-unmut field)
                          (if hidden (core-field-default (core-unmut field))
                              `(struct.get ,name ,index ,value)))))
      (func (export ,(format nil "core-new:~D" id))
        ,@(loop for field in types for index from 0 unless (core-mut-p field)
                collect `(param ,(core-field-variable index) ,(core-external-type field)))
        (result externref)
        ,@(when (string-equal name '$compiled-form)
            (list (wat-fail-when
                   #@(i32.gt_u (i32.sub (local.get ,(core-field-variable 3)) (i32.const 1)) (i32.const 1))
                   :malformed-form)))
        ;; Check the physical descriptor before the generated field cast.
        ;; Restore validates the directory and owner links on the full graph.
        ,@(loop for spec in fields for index from 0
                when (and native (string-equal (second spec) '$debug-code))
                collect (wat-fail-when #@(i32.eqz (ref.test (ref null $obj)
                  (any.convert_extern (local.get ,(core-field-variable index))))) :malformed-form))
        (extern.convert_any (struct.new ,name
          ,@(loop for field in types for hidden in transient for index from 0 collect
              (if (or hidden (core-mut-p field)) (core-field-default (core-unmut field))
                  (core-field-write field `(local.get ,(core-field-variable index))))))))
      (func (export ,(format nil "core-set:~D" id)) (param $object externref)
        ,@(loop for field in types for index from 0 when (core-mut-p field)
                collect `(param ,(core-field-variable index) ,(core-external-type (core-unmut field))))
        ;; Validate the external map before a write to another owner field.
        ,@(loop for spec in fields for index from 0
                when (and native (string-equal (second spec) '$debug-map))
                collect (wat-fail-when #@(i32.eqz (ref.test (ref null eq)
                  (any.convert_extern (local.get ,(core-field-variable index))))) :malformed-form))
        ,@expose
        ,@(loop for field in types for spec in fields for hidden in transient for index from 0
                when (core-mut-p field)
                collect (let ((new (if hidden (core-field-default (core-unmut field))
                                       (core-field-write (core-unmut field) `(local.get ,(core-field-variable index))))))
                          (cond ((and native (string-equal (second spec) '$direct))
                                 `(call $core-set-direct ,value ,new))
                                ((and native (string-equal (second spec) '$debug-map))
                                 `(call $core-set-map ,value
                                    (any.convert_extern (local.get ,(core-field-variable index)))))
                                (t `(struct.set ,name ,index ,value ,new)))))))))

(defun core-hir-location-check ()
  ;; Restoring the graph precedes publication of any Lisp roots. Walk only
  ;; instruction boundaries using the VM's shape inventory, without calling
  ;; the ordinary decoder's condition machinery or any application handlers.
  `(func (export "core-check-hir-locations") (param $text externref) (param $limit i32) (result i32)
     (local $code (ref $packed-vector)) (local $end i32) (local $pc i32) (local $opcode i32)
     (local $shape i32) (local $count i32) (local $rest i32) (local $variable i32)
     (local $b i32) (local $shift i32) (local $n i32)
     (local.set $code (ref.cast (ref $packed-vector) (any.convert_extern (local.get $text))))
     (local.set $end (call $packed-length (local.get $code)))
     (block $invalid (loop $next
       (if (i32.eq (local.get $pc) (local.get $end)) (then (return (i32.const 1))))
       (local.set $opcode (call $simple-string-code (local.get $code) (local.get $pc)))
       (br_if $invalid (i32.gt_u (local.get $opcode) (i32.const 255)))
       (local.set $pc (i32.add (local.get $pc) (i32.const 1)))
       (local.set $opcode (i32.and (local.get $opcode) (i32.const 63)))
       (br_if $invalid (i32.ge_u (local.get $opcode) (array.len (global.get $hir-operation-shapes))))
       (local.set $shape (array.get $digits (global.get $hir-operation-shapes) (local.get $opcode)))
       ;; Output register, inputs (possibly counted), attributes.
       (local.set $count (i32.and (local.get $shape) (i32.const 255)))
       (local.set $rest (i32.and (i32.shr_u (local.get $shape) (i32.const 9)) (i32.const 3)))
       (local.set $variable (i32.const 0))
       (if (i32.eq (local.get $count) (i32.const 255))
         (then (local.set $count (i32.const 1))
           (local.set $variable (i32.add (local.get $rest) (i32.const 1)))))
       (local.set $rest (i32.add (i32.add (local.get $count) (local.get $rest))
         (i32.and (i32.shr_u (local.get $shape) (i32.const 8)) (i32.const 1))))
       (loop $operand
         (br_if $next (i32.eqz (local.get $rest)))
         (local.set $n (i32.const 0)) (local.set $shift (i32.const 0))
         (loop $word
           (br_if $invalid (i32.ge_u (local.get $pc) (local.get $end)))
           (local.set $b (call $simple-string-code (local.get $code) (local.get $pc)))
           (br_if $invalid (i32.or (i32.gt_u (local.get $b) (i32.const 255))
             (i32.and (i32.eq (local.get $shift) (i32.const 28)) (i32.ge_u (local.get $b) (i32.const 8)))))
           (local.set $pc (i32.add (local.get $pc) (i32.const 1)))
           (local.set $n (i32.or (local.get $n)
             (i32.shl (i32.and (local.get $b) (i32.const 127)) (local.get $shift))))
           (local.set $shift (i32.add (local.get $shift) (i32.const 7)))
           (br_if $word (i32.ge_u (local.get $b) (i32.const 128))))
         (br_if $invalid (i32.and
           (i32.eq (local.get $opcode) (i32.const ,(position :location miricl-compiler::*hir-code-operations* :key #'car)))
           (i32.or (i32.eqz (local.get $limit)) (i32.gt_u (local.get $n) (local.get $limit)))))
         (if (i32.eq (local.get $rest) (local.get $variable)) (then
           (local.set $rest (i32.add (local.get $rest) (local.get $n)))
           (local.set $variable (i32.const 0))))
         (local.set $rest (i32.sub (local.get $rest) (i32.const 1)))
         (br $operand))))
     (i32.const 0)))

(defun core-image-runtime-wat ()
  (let ((types (remove-if (lambda (type)
                 ;; Runtime value carriers and executable grants belong to
                 ;; the process. Escaped values are ordinary Lisp data.
                 (member (car type) '($vector-base $bootstrap-bytes $bootstrap-names $native-prepare-key
                                      $hir-decoded-instruction $secondary-values $generic-fixed-plan $generic-variable-plan
                                      $generic-bank $generic-owner $generic-hit $generic-hits
                                      $dense-accessor $dense-accessors
                                      $slot-storage $structure-class-index $structure-slot-index-data
                                      $method-worker $method-binding $method-target $native-scalar-function $initialization-check $constructor-site $initialization-bundle)
                         :test #'string-equal)) *core-types*))
        (excluded '($green-thread $thread-context $thread-scratch-block $prompt-scope $javascript-value $diagnostic-input)))
    (runtime-wat-forms
      (append
        (core-root-functions types)
        `(,(core-hir-location-check)
          ;; Restore fills an empty slot. Replacing a live worker instead
          ;; invalidates its marker ordinals, even for the same module.
          ;; Never clear the descriptor shared by sibling functions.
          (func $core-set-direct (param $fn (ref $native-function)) (param $new (ref null $native-direct-code))
            (local $old (ref null $native-direct-code))
            (local.set $old (struct.get $native-function $direct (local.get $fn)))
            (if (ref.eq (local.get $old) (local.get $new)) (then (return)))
            (if (i32.and (i32.eqz (ref.is_null (local.get $old)))
                         (ref.test (ref $native-located-function) (local.get $fn)))
              (then
                (struct.set $native-located-function $debug-code
                  (ref.cast (ref $native-located-function) (local.get $fn)) (ref.null $obj))
                (struct.set $native-located-function $debug-map
                  (ref.cast (ref $native-located-function) (local.get $fn)) (ref.null $vector))))
            (struct.set $native-function $direct (local.get $fn) (local.get $new)))
          (func $core-set-map (param $fn (ref $native-located-function)) (param $raw (ref null any))
            ;; An earlier direct write in this setter may have detached both.
            (if (ref.is_null (struct.get $native-located-function $debug-code (local.get $fn)))
              (then (return)))
            (struct.set $native-located-function $debug-map (local.get $fn)
              (block $map (result (ref null $vector))
                (br_on_cast $map (ref null any) (ref null $vector) (local.get $raw))
                (drop)
                ;; A malformed replacement must still fail at the next marker.
                ;; Even an empty Lisp vector has a trailing identity word.
                (array.new_default $vector (i32.const 0)))))
          (global $core-vector-type i32 (i32.const ,(position '$vector types :key #'car :test #'string-equal)))
          (export "core-vector-type" (global $core-vector-type))
          (global $core-cons-type i32 (i32.const ,(position '$cons types :key #'car :test #'string-equal)))
          (export "core-cons-type" (global $core-cons-type))
          (func (export "core-vector-word") (param $data externref) (result i32)
            (local $vector (ref $vector)) (local $word (ref null eq))
            (local.set $vector (call $vector-data (any.convert_extern (local.get $data))))
            (local.set $word (array.get $vector (local.get $vector) (call $vector-length (local.get $vector))))
            (if (result i32) (ref.is_null (local.get $word)) (then (i32.const 0))
              (else (i31.get_u (ref.cast (ref i31) (local.get $word))))))
          (func (export "core-set-vector-word") (param $data externref) (param $word i32)
            (local $vector (ref $vector))
            ,(wat-fail-when #@(i32.gt_u (local.get $word) (i32.const 67108863)) :malformed-form)
            (local.set $vector (call $vector-data (any.convert_extern (local.get $data))))
            (array.set $vector (local.get $vector) (call $vector-length (local.get $vector))
              (if (result (ref null eq)) (local.get $word) (then (ref.i31 (local.get $word))) (else (ref.null eq)))))
          (func (export "core-instance-values") (param $instance externref) (result externref)
            (local $object (ref $obj)) (local $values (ref null $objects)) (local $i i32)
            ,(wat-fail-when #@(i32.eqz (ref.test (ref $obj) (any.convert_extern (local.get $instance)))) :malformed-form)
            (local.set $object (ref.cast (ref $obj) (any.convert_extern (local.get $instance))))
            ,(wat-fail-when #@(i32.ne (call $tag (local.get $object)) (i32.const 23)) :malformed-form)
            (local.set $values (call $dense-values (local.get $object)))
            (if (ref.is_null (local.get $values)) (then (return (ref.null extern))))
            ,(wat-fail-when #@(i32.ne (call $tag (struct.get $obj $a (local.get $object))) (i32.const 23)) :malformed-form)
            (local.set $i (i32.const 1))
            (block $done (loop $slot
              (br_if $done (i32.eq (local.get $i) (array.len (local.get $values))))
              ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (array.get $objects (local.get $values) (local.get $i))))
                :malformed-form)
              (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $slot)))
            (extern.convert_any (local.get $values)))
          (func (export "core-check-slot-layout")
              (param $descriptor externref) (param $owner externref)
              (param $symbols externref) (param $library externref) (result i32)
            (local $properties (ref null eq)) (local $count i64)
            (local $keys (ref $objects)) (local $library-keys (ref $objects))
            (if (i32.eqz (i32.and (ref.test (ref $objects) (any.convert_extern (local.get $descriptor)))
                  (i32.and (ref.test (ref $obj) (any.convert_extern (local.get $owner)))
                    (i32.and (ref.test (ref $objects) (any.convert_extern (local.get $symbols)))
                      (ref.test (ref $objects) (any.convert_extern (local.get $library)))))))
              (then (return (i32.const 0))))
            (local.set $keys (ref.cast (ref $objects) (any.convert_extern (local.get $symbols))))
            (local.set $library-keys (ref.cast (ref $objects) (any.convert_extern (local.get $library))))
            ,@(loop for key in '($keys $library-keys) for table in (list *runtime-symbols* *clos-library-symbols*)
                    for max = (loop for symbol in '(:class-metaobject :name :allocation :instance :class)
                                    for id = (position symbol table) when id maximize id)
                    collect `(if (i32.le_u (array.len (local.get ,key)) (i32.const ,max))
                               (then (return (i32.const 0)))))
            (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (any.convert_extern (local.get $owner)))))
            (local.set $count (call $checked-list-length (local.get $properties) (i32.const 1)))
            (if (i32.wrap_i64 (i64.and (local.get $count) (i64.const 1)))
              (then (return (i32.const 0))))
            ,@(flet ((key (symbol)
                       (let ((id (position symbol *runtime-symbols*)))
                         `(array.get $objects (local.get ,(if id '$keys '$library-keys))
                            (i32.const ,(or id (position symbol *clos-library-symbols*) (error "Missing ~S" symbol)))))))
                `((if (ref.is_null (call $car (call $property-cell (local.get $properties) ,(key :class-metaobject))))
                    (then (return (i32.const 0))))
                  (return_call $dense-layout-names-match
                    (ref.cast (ref $objects) (any.convert_extern (local.get $descriptor)))
                    ,@(mapcar #'key '(:name :allocation :instance :class))))))
          (global $core-array-type i32 (i32.const ,(position '$array types :key #'car :test #'string-equal)))
          (export "core-array-type" (global $core-array-type))
          (func (export "core-check-array") (param $external externref) (result i32)
            (local $header (ref $array)) (local $storage (ref null eq))
            (local.set $header (ref.cast (ref $array) (any.convert_extern (local.get $external))))
            ,(wat-fail-when #@(i32.ne (call $tag (local.get $header)) (i32.const 35)) :malformed-form)
            (local.set $storage (struct.get $obj $a (local.get $header)))
            (drop (call $array-check-header-layout (local.get $header) (local.get $storage)
              (call $array-kind (local.get $header))))
            (if (result i32) (i32.and (struct.get $obj $n (local.get $header)) (i32.const 8))
              (then (i32.const 2)) (else (ref.test (ref $packed-vector) (local.get $storage)))))
          (global $core-packed-type i32 (i32.const ,(position '$packed-vector types :key #'car :test #'string-equal)))
          (export "core-packed-type" (global $core-packed-type))
          (global $core-blocks-type i32 (i32.const ,(position '$array-blocks types :key #'car :test #'string-equal)))
          (export "core-blocks-type" (global $core-blocks-type))
          (func (export "core-check-packed") (param $external externref) (result i32)
            (local $packed (ref $packed-vector)) (local $kind i32) (local $i i32) (local $length i32)
            (local.set $packed (ref.cast (ref $packed-vector) (any.convert_extern (local.get $external))))
            (if (i32.eqz (call $packed-valid-p (local.get $packed))) (then (return (i32.const 0))))
            (local.set $kind (call $packed-kind (local.get $packed)))
            (if (i32.or (i32.eq (local.get $kind) (i32.const 1))
              (i32.or (i32.eq (local.get $kind) (i32.const 5)) (i32.eq (local.get $kind) (i32.const 7))))
              (then
                (local.set $length (call $packed-length (local.get $packed)))
                (block $done (loop $check (br_if $done (i32.eq (local.get $i) (local.get $length)))
                  (if (i32.eq (local.get $kind) (i32.const 1))
                    (then (drop (call $simple-string-code (local.get $packed) (local.get $i))))
                    (else (drop (call $array-numeric-get (local.get $kind) (local.get $packed) (local.get $i)))))
                  (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $check)))))
            (i32.const 1))
          (global $core-hash-table-type i32
            (i32.const ,(position '$hash-table types :key #'car :test #'string-equal)))
          (export "core-hash-table-type" (global $core-hash-table-type))
          (global $core-strong-hash-scan-type i32
            (i32.const ,(position '$strong-hash-scan types :key #'car :test #'string-equal)))
          (export "core-strong-hash-scan-type" (global $core-strong-hash-scan-type))
          (export "core-restart" (func $evaluate-source))
          (export "hash-validate-restored" (func $hash-validate-restored))
          (export "hash-restored-storage" (func $hash-restored-storage))
          (func (export "core-object-type") (param $object externref) (result i32)
            (local $value (ref null any))
            (local.set $value (any.convert_extern (local.get $object)))
            ,@(loop for (name) in types for id from 0 collect
                `(if (ref.test (ref ,name) (local.get $value))
                   (then
                     ;; Scalar worker grants are transient. Save just the
                     ;; packet entry, including its locations when present.
                     ,@(when (member name '($native-located-function $native-debug-function) :test #'string-equal)
                         `((if (ref.is_null (struct.get $native-located-function $debug-code
                                  (ref.cast (ref $native-located-function) (local.get $value))))
                             (then (return (i32.const ,(position '$native-function types
                                                           :key #'car :test #'string-equal)))))))
                     (return (i32.const ,(if (member name excluded :test #'string-equal) -1 id))))))
            (i32.const -1))
          (func (export "core-checkpoint-safe") (result i32)
            (i32.and (i32.and (ref.is_null (global.get $prompt-scope)) (i32.eqz (global.get $suspended-threads)))
              (i32.and (ref.is_null (call $cdr (global.get $threads))) (i32.eqz (call $loopback-active)))))
          ,@(loop for (array global type-export copy-export) in
                  '(($native-bytes $core-native-bytes-type "core-native-bytes-type" "core-native-code")
                    ($digits $core-digits-type "core-digits-type" "core-digits-from-bytes"))
                  for id = (position array types :key #'car :test #'string-equal)
                  append
                  `((global ,global i32 (i32.const ,id))
                    (export ,type-export (global ,global))
                    ;; Snapshots and small arrays pass null and a linear source address.
                    ;; For a staged chunk START is the destination offset. Consume the
                    ;; JavaScript buffer at CURSOR before any further runtime calls.
                    (func (export ,copy-export) (param $storage externref) (param $start i32) (param $size i32)
                      (result externref) (local $data (ref null ,array)) (local $index i32)
                      (local $source i32) (local $offset i32)
                      (local.set $source (select (local.get $start) (global.get $cursor)
                                           (ref.is_null (local.get $storage))))
                      ,(wat-fail-when #@(i64.gt_u
                        (i64.add (i64.extend_i32_u (local.get $source)) (i64.extend_i32_u (local.get $size)))
                        (i64.shl (i64.extend_i32_u (memory.size)) (i64.const 16))) :malformed-form)
                      (if (ref.is_null (local.get $storage))
                        (then (local.set $data (array.new_default ,array (local.get $size))))
                        (else
                          (if (i32.eqz (ref.test (ref ,array) (any.convert_extern (local.get $storage))))
                            (then ,(wat-fail :malformed-form)))
                          (local.set $data (ref.cast (ref ,array) (any.convert_extern (local.get $storage))))
                          (local.set $offset (local.get $start))
                          ,(wat-fail-when #@(i64.gt_u
                            (i64.add (i64.extend_i32_u (local.get $offset)) (i64.extend_i32_u (local.get $size)))
                            (i64.extend_i32_u (array.len (local.get $data)))) :malformed-form)))
                      (block $done (loop $copy
                        (br_if $done (i32.ge_u (local.get $index) (local.get $size)))
                        (array.set ,array (local.get $data) (i32.add (local.get $offset) (local.get $index))
                          (i32.load8_u (i32.add (local.get $source) (local.get $index))))
                        (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy)))
                      (extern.convert_any (local.get $data))))))
        (loop for (name kind . fields) in types for id from 0
              unless (member name excluded :test #'string-equal) append
                (if (string-equal kind 'array)
                    (core-array-functions name id (core-unmut (first fields)))
                    (core-struct-functions name id fields)))))))
