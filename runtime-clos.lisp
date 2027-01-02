;;;; WasmGC storage and entry points for the guest object system.
(in-package #:miricl)

(defparameter *clos-primitives*
  '(%%allocate %%raw-class %%raw-slots %%set-raw-class %%set-raw-slots
    %%make-generic %%generic-info %%tag %%condition-info %%apply %%eval %get %%put %cell %member %classp
    %%subtypep-integers %%derived-type %%default-print %%write-object %%string-stream %%input-position %%console-stream %%condition-init %%named-class %%set-named-class
    %%make-source-path %%make-hash-table %%source-file-p
    %%list-copy %%make-list %%pairlis %%nthcdr %%list-last %%list-butlast
    %%tail-difference %%list-length %%reverse-onto %%reverse-sequence
    %%count-sequence %%fresh-line %%oddp %%string-element %%list-set %%directory
    %%structure-access %%structure-copy %%structure-make %%sequence-construction
    %%incf-expander %%decf-expander %%when-expander %%unless-expander %%cond-expander
    %%remove-sequence %%find-sequence %%case-expander
    %%typecase-expander %%ecase-expander %%etypecase-expander %%ccase-expander %%ctypecase-expander
    %%psetf-expander %%rotatef-expander %%shiftf-expander %%multiple-value-setq-expander
    %%property-list-edit %%remf-expander %%pushnew-expander %%define-symbol-macro %%psetq-expander %%check-definition %%package-locked-p %%function-name-symbol %%function-documentation %%hash-iterator-state %%hash-iterator-next %%constant-macro-function %%package-iterator-state %%package-iterator-next %%formatter-function %%formatter-expander
    %%pretty-start %%pretty-event %%pretty-finish %%pretty-call %%pretty-reference %%object-identity %%format-logical-body %%pretty-next %%pretty-list-body %%print-structure
    %%reader-string %%reader-dispatch %%reader-quote %%reader-list %%reader-close %%reader-comma %%reader-comment %%reader-backquote %%reader-dispatch-sub
    %%setf-expander %%loop-expander %%logical-expander %%typed-structure-p %%structure-function
    %%package-symbol-list %check-keys %%storage-state %%package-documentation %%check-generic-arity
    %%generic-discriminator %ensure-layout %%property-method %%property-effective %%values-expander %%condition-method %%proclaim-variable
    %find-slot %%slot-operation %%builtin-macro %%define-constant %%define-package
    %invoke-method %invoke-method-without-next %%define-condition))

(setf *clos-primitives* (append *clos-primitives* '(%%open-file %%filesystem %%pathname-metadata %%pathname-match %%make-logical-path %%host-service %%calendar %%compile %%javascript %%thread)))

;; The remaining high function IDs are reserved for HIR code, formatters, complements, constant macro expanders,
;; generic functions, and condition readers in $APPLY1.
(setf *clos-primitives* (append *clos-primitives* '(%pop-arg %list-eq %%find-method %%dispatch-eql-key %nth %%debugger
                                                 %%class-subclass-p %%instance-type-p %%restore-saved-slots %%hir-function
                                                 %%hir-function-checked)))

(setf *clos-primitives* (append *clos-primitives*
  '(%make-argument-context %argument-context-p %context-argument %context-present %context-rest
    %context-keyword-present %context-keyword-argument
    %context-invoke-method %context-invoke-without-next %call-next %apply-effective)))
(setf *clos-primitives* (append *clos-primitives*
  '(miricl-runtime:packet-length miricl-runtime:packet-ref)))

(defparameter *native-clos-defaults*
  '((allocate-instance . %%standard-allocate-instance)
    (make-instance . %%standard-make-instance)
    (initialize-instance . %%standard-initialize-instance)
    (shared-initialize . %%standard-shared-initialize)
    (slot-value-using-class . %%standard-slot-value)
    ((setf slot-value-using-class) . %%standard-set-slot-value)
    (slot-boundp-using-class . %%standard-slot-boundp)
    (slot-makunbound-using-class . %%standard-slot-makunbound)
    (%default-initargs . %%standard-default-initargs)
    (%check-initargs . %%standard-check-initargs)))

;; Public library bindings are ordinary native primitive functions. CLOS
;; promotion captures these bodies, then installs the public generic function.
;; No hidden aliases or compiler are needed in the interpreter-only image.
(defparameter *native-javascript-functions*
  '((miricl-js:available-p %%js-available 0 0 0)
    (miricl-js:valuep %%js-valuep 1 1 1)
    (miricl-js:global %%js-global 2 0 1)
    (miricl-js:property %%js-property 3 2 2)
    ((setf miricl-js:property) %%js-set-property 4 3 3)
    (miricl-js:define-data-property %%js-define-data-property 35 3 3)
    (miricl-js:call %%js-call 5 1 nil)
    (miricl-js:call-with-this %%js-call-with-this 5 2 nil)
    (miricl-js-ffi:call %%js-ffi-call 40 2 nil)
    (miricl-js-ffi:ref %%js-ffi-ref 41 2 2)
    ((setf miricl-js-ffi:ref) %%js-ffi-set 42 3 3)
    (miricl-js-ffi:new %%js-ffi-new 43 1 nil)
    (miricl-js-ffi:start %%js-ffi-start 44 2 nil)
    (miricl-js:new %%js-new 7 1 nil)
    (miricl-js:to-js %%js-to-js 8 1 1)
    (miricl-js:from-js %%js-from-js 9 1 1)
    (miricl-js:typeof %%js-typeof 10 1 1)
    (miricl-js:strict-equal %%js-strict-equal 11 2 2)
    (miricl-js:array %%js-array 13 0 nil)))
(setf *clos-primitives* (append *clos-primitives*
  (mapcar #'cdr *native-clos-defaults*) (mapcar #'second *native-javascript-functions*)))
(setf *clos-primitives* (append *clos-primitives* '(%%invalidate-slot-access)))
(defparameter *native-mop-slot-functions*
  '((standard-instance-access . %%raw-instance-access)
    (funcallable-standard-instance-access . %%raw-instance-access)
    ((setf standard-instance-access) . %%set-raw-instance-access)
    ((setf funcallable-standard-instance-access) . %%set-raw-instance-access)))
(setf *clos-primitives* (append *clos-primitives* '(%%raw-instance-access %%set-raw-instance-access)))
(setf *clos-primitives* (append *clos-primitives*
  '(%%package-node-ref %%package-present-entry %%package-inherited-entry)))
(setf *clos-primitives* (append *clos-primitives* '(%%array-type-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%stream-sequence-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%clos-method-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%real-type-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%array-upgrade-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%clos-initarg-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%complex-type-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%generic-dispatch-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%compound-type-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%array-adjust-metadata)))
(setf *clos-primitives* (append *clos-primitives* '(%%output-string-expander)))
(setf *clos-primitives* (append *clos-primitives* '(%%input-string-expander)))
(setf *clos-primitives* (append *clos-primitives* '(%prog-expansion)))
(setf *clos-primitives* (append *clos-primitives* '(%%do-expander %%do*-expander)))
(setf *clos-primitives* (append *clos-primitives* '(%iteration-expansion)))
;; Later default bodies share promotion, with their own primitive interval.
(let ((entries '((class-slots . %%standard-class-slots)
                 (class-default-initargs . %%standard-class-default-initargs))))
  (setf *native-clos-defaults* (append *native-clos-defaults* entries)
        *clos-primitives* (append *clos-primitives* (mapcar #'cdr entries))))
;; These public functions only adapt arguments to checked native operations.
;; Install the saved native body during bootstrap, avoiding a Lisp argument
;; frame while leaving ordinary public function rebinding intact.
(defparameter *native-public-functions*
  '((host-kind . %%host-kind)
    (node-p . %%node-p)
    (browser-p . %%browser-p)
    (wasi-p . %%wasi-p)
    (nthcdr . %%nthcdr)
    (nth . %%nth)
    (list-length . %%list-length)
    (copy-list . %%copy-list)
    (copy-structure . %%structure-copy)
    (slot-value . %%slot-value)
    ((setf slot-value) . %%set-slot-value)
    (slot-boundp . %%slot-boundp)
    (slot-exists-p . %%slot-exists-p)
    (slot-makunbound . %%slot-makunbound)
    (%optimize-debug-level . %%optimize-debug-level)
    (miricl-compiler::compiler-list-length . %%compiler-list-length)
    (list* . list*)
    (make-list . make-list)
    (last . last)
    (butlast . butlast)
    (nbutlast . nbutlast)
    (close . close)
    (make-string-output-stream . make-string-output-stream)
    (get-output-stream-string . get-output-stream-string)
    (clear-output . clear-output)
    (finish-output . finish-output)
    (force-output . force-output)))
;; Keep new private IDs after every existing primitive interval.
(setf *clos-primitives* (append *clos-primitives* '(%%copy-list %%slot-value %%nth)))
(defparameter *native-clos-symbols* '(:unknown :node :browser :wasi))
;; The three predicate offsets are the values of $host-kind.
(setf *clos-primitives* (append *clos-primitives* '(%%host-kind %%node-p %%browser-p %%wasi-p)))
(setf *clos-primitives* (append *clos-primitives* '(%%allocate-method)))
(setf *clos-primitives* (append *clos-primitives* '(%%optimize-debug-level)))
(setf *clos-primitives* (append *clos-primitives* '(%%compiler-list-length)))

(setf *clos-primitives* (append *clos-primitives*
  '(%%hash-register-test %%hash-table-descriptor %%hash-table-load-shell %%hash-table-load-descriptor
    %%fasl-builtin-function-code %%fasl-builtin-function %%clos-list-snapshot)))

(setf *clos-primitives* (append *clos-primitives* '(%%standard-class-precedence-list)))
(setf *clos-primitives* (append *clos-primitives* '(%%argument-box %%pattern-arguments)))
(setf *clos-primitives* (append *clos-primitives* *loop-primitives* '(%%loopback)))
(setf *clos-primitives* (append *clos-primitives* '(%%javascript-pretty)))
(setf *clos-primitives* (append *clos-primitives*
                               '(%%set-slot-value %%slot-boundp %%slot-exists-p %%slot-makunbound)))
(setf *clos-primitives* (append *clos-primitives* '(%%simple-string-flags)))

(defun clos-primitive-op (name) (position name *clos-primitives*))

;; Use the same names as the dispatch invalidation guards. These operations
;; execute the library's original Lisp definitions. Keep their IDs out of
;; the private symbol bank and the fixed primitive workers.
(defvar *dispatch-protocol-binding-names*) ; runtime-generic-functions.lisp

(defun standard-dispatch-operation (name)
  (+ (length *clos-primitives*) (position name *dispatch-protocol-binding-names*)))

(defun standard-dispatch-definition-p (form)
  (and (consp form) (eq (car form) 'defun)
       (member (second form) *dispatch-protocol-binding-names*)))

(defun standard-dispatch-programs (library)
  ;; The same required parameters and implicit DEFUN block as $CLOSURE.
  ;; Keep the normal private calls, including native %COMPUTE-APPLICABLE
  ;; when the compiler payload has installed its shared runtime functions.
  (let ((forms (remove-if-not #'standard-dispatch-definition-p library)))
    (assert (equal (mapcar #'second forms) *dispatch-protocol-binding-names*))
    (assert (<= (+ (length *clos-primitives*) (length forms)) (- 2147483640 +clos-primitive-base+)))
    (loop for (nil name params . definition) in forms
          ;; The public generic function receives the docstring from
          ;; %INSTALL-EXTENSION-METADATA. Only pack the executable body here.
          for body = (miricl-compiler::compiler-declaration-body definition)
          do (assert (and (every #'symbolp params)
                          (not (intersection params lambda-list-keywords))
                          (not (and (consp (first body)) (eq (caar body) 'declare)))))
          collect (list params `(block ,name ,@body)))))

(defvar *standard-dispatch-bytes*)
(defvar *packed-standard-dispatch*)

(defvar *compile-evaluations-default* nil)

(defun standard-list-place-expanders ()
  "Choose standard list-place writers without fixing implementation SETF functions.
Generate only source forms here; the compiler-free guest needs no contract table."
  (let ((names (list* 'car 'cdr *list-accessors*)))
    (loop for name in names
          for path = (miricl-compiler::standard-function-list-path name)
          when path collect
      (let* ((prefix (butlast path))
             (getter (find prefix names :test #'equal
                           :key #'miricl-compiler::standard-function-list-path))
             ;; Every composite path prefix has an accessor, except the
             ;; longer ordinal CDR chains, for which NTHCDR shares traversal.
             (parent (cond ((null prefix) 'object)
                           (getter `(list ',getter object))
                           ((every (lambda (step) (eq step :cdr)) prefix)
                            `(list 'nthcdr ,(length prefix) object))
                           (t (error "No standard list path prefix for ~S." name))))
             (writer (if (eq (car (last path)) :car) 'rplaca 'rplacd)))
        `(defsetf ,name (object) (value)
           (list 'progn (list ',writer ,parent value) value))))))

(defparameter *compiler-shared-runtime-functions*
  ;; These runtime paths are shared with the compiler and ship in its block.
  '(%normalize-lambda-1 %normalize-lambda %body-declaration-environment %declaration-environment
    %around-plan %make-effective-function %invoke-effective
    %compute-applicable %applicable %specializer-matches %more-specific %insert-method
    %lambda-profile %dispatch-key %key-equal %required %instancep %subclassp %keyword find-class
    %slot-cell %cpl make-load-form-saving-slots))

(defparameter *runtime-image-functions*
  ;; In addition to the complete JavaScript and thread libraries, compile
  ;; these runtime paths as singleton modules with live calls between them.
  '(%qualified %primary %auxiliary %execute-standard %around
    %dispatch-cache-permitted-p %quote %coerce
    nreverse (setf cdr) replace %debug-form-p
    miricl-debugger::%origin miricl-debugger::%remember
    miricl-debugger::%location miricl-debugger::%steps
    ;; *PROMPT-SUSPEND* captures SUSPEND-TO-PROMPT during library load,
    ;; before the factories run. Keep that entry and its identity intact.
    call-with-continuation-prompt resume-continuation
    miricl-core::%prompt-enter miricl-core::%prompt-park
    miricl-core::%prompt-drive miricl-core::%prompt-retire
    miricl-core::%prompt-protect miricl-core::%prompt-bind))

(defun compiler-library-definition-p (form private)
  (when (and (consp form) (eq (car form) 'defun))
    (let* ((name (second form)) (symbol (if (consp name) (second name) name)))
      (or private (eq (symbol-package symbol) (find-package :miricl-compiler))
          (member name *compiler-shared-runtime-functions* :test #'equal)))))

(defun compiler-image-kernel-ranges (seeds groups)
  ;; Prioritize the frontend, its analyses and the emitter for self-compilation.
  ;; Mixed runtime files contribute only normalization and manifest writers.
  ;; Record intervals in the complete seed list so private and SETF names are
  ;; recovered from that same list in the guest.
  (let ((ranges nil))
    (dolist (selection '(("fasl-utilities.lisp")
                         ("clos-library.lisp" %keyword %required %normalize-lambda %normalize-lambda-1)
                         ("development-library.lisp")
                         ("compiler-input.lisp") ("compiler-statistics.lisp") ("standard-contracts.lisp")
                         ("hir-optimize.lisp") ("hir-types.lisp") ("hir.lisp")
                         ("wasm-compiler.lisp") ("wasm-optimizer.lisp")
                         ("file-compiler-library.lisp" %fasl-reference %fasl-hash-table-forms
                          %fasl-saved-slots %fasl-function-record %fasl-hir-initializer %fasl-dump)))
      (let ((group (cdr (assoc (car selection) groups :test #'equal))))
        (unless group (error "Missing compiler source group ~S." (car selection)))
        (dolist (name (or (cdr selection) group))
          (unless (member name group :test #'equal)
            (error "Missing compiler kernel ~S in ~S." name (car selection)))
          (let ((index (position name seeds :test #'equal)))
            (if (and ranges (= index (cdar ranges)))
                (incf (cdar ranges))
                (push (cons index (1+ index)) ranges))))))
    (nreverse ranges)))

(defun public-extension-name-p (name)
  (let* ((symbol (if (consp name) (second name) name))
         (package (symbol-package symbol)))
    (or (member symbol *mop-symbols*)
        (member symbol *extension-symbols*)
        (and package
             (member (package-name package)
                     '("MIRICL-JS" "MIRICL-JS-FFI" "MIRICL-THREADS" "MIRICL-DEBUGGER" "MIRICL-CORE"
                       "MIRICL-BUNDLE" "MIRICL-COMPILER" "MIRICL-NET") :test #'equal)
             (eq (nth-value 1 (find-symbol (symbol-name symbol) package)) :external)))))

(defun extension-lambda-lists (form)
  (when (consp form)
    (case (car form)
      ((defun defmacro)
       (when (public-extension-name-p (second form))
         (multiple-value-bind (body doc) (miricl-compiler::compiler-declaration-body (cdddr form))
           (when (plusp (miricl-compiler::native-debug-level body 1))
             (list (list (second form) (third form) doc))))))
      ((defstruct miricl-compiler::define-hir-record)
       ;; The bundled records use the default reader and predicate names.
       ;; Only include exported, installed entries. The signatures match the
       ;; accessors generated by %DEFINE-STRUCTURE-1 in CLOS-LIBRARY.
       (let* ((spec (second form)) (type (if (consp spec) (car spec) spec))
              (options (when (consp spec) (remove-if-not #'consp (cdr spec)))))
         (flet ((public (suffix)
                  (let ((name (find-symbol (concatenate 'string (symbol-name type) "-" suffix)
                                           (symbol-package type))))
                    (and name (public-extension-name-p name) name))))
           (append
             (let ((predicate (public "P")))
               (when (and predicate (not (assoc :predicate options)))
                 (list (list predicate '(object)))))
             (unless (assoc :conc-name options)
               (loop for slot in (cddr form)
                     for name = (public (symbol-name (if (consp slot) (car slot) slot)))
                     when name append (list (list name '(object))
                                            (list (list 'setf name) '(value object))))))))))))

(defun extension-definitions (form file text from end)
  ;; These trusted library forms are read before any guest has a reader.
  ;; Record the written syntax and character positions, even for bindings
  ;; subsequently replaced by a native primitive or compiler factory.
  (let ((bindings (extension-lambda-lists form)))
    (when bindings
      (let* ((start (loop for i from from below end
                          when (char= (char text i) #\;) do
                            (setf i (position #\Newline text :start i :end end))
                          else when (char= (char text i) #\() return i))
             (line (1+ (count #\Newline text :end start)))
             (column (- start (or (position #\Newline text :end start :from-end t) -1)))
             (site (vector 9 file nil start end line column nil nil nil nil nil))
             (position (car (miricl-compiler::location-anchor site))))
        (loop for (name parameters doc) in bindings
              collect (list* name parameters position (when doc (list doc))))))))

(defun boot-library-generic-p (name library)
  ;; The two fresh standard generics have no options and specialize only
  ;; their first parameter. Keep the ordinary protocol for a redefinition,
  ;; qualifier, unknown class, duplicate signature or different tail.
  (let* ((definitions (loop for form in library
                        when (and (consp form) (member (car form) '(defun defmacro defgeneric defmethod))
                                  (eq (second form) name))
                          collect form))
         (declaration (pop definitions))
         (parameters (third declaration))
         (classes nil))
    (and (eq (car declaration) 'defgeneric) (null (cdddr declaration))
         (equal parameters (if (eq name 'make-load-form) '(object &optional environment) '(object stream)))
         (loop for method in definitions for ll = (third method)
               always (and (eq (first method) 'defmethod)
                           (consp ll) (equal (cdr ll) (cdr parameters))
                           (consp (car ll)) (= (length (car ll)) 2)
                           (member (cadar ll) '(t standard-object structure-object condition class miricl-js:value))
                           (not (member (cadar ll) classes))
                           (push (cadar ll) classes))))))

(defun boot-record-form (form)
  ;; Keep DEFINE-HIR-RECORD visible through signature and package collection.
  ;; Only the library's fixed, named vectors have a positional constructor
  ;; whose defaults can be inserted literally.
  (destructuring-bind (op name . slots) form
    (declare (ignore op))
    (miricl-compiler::compiler-lambda-list (cons '&optional slots))
    (assert (every (lambda (slot)
                     (or (symbolp slot) (and (= (length slot) 2)
                                             (or (integerp (second slot)) (member (second slot) '(nil t))))))
                   slots))
    (destructuring-bind (predicate copier maker test . accessors)
        (runtime-library-structure-symbols (list form))
      (assert (= (length slots) (length (remove-duplicates accessors))))
      ;; The package preamble imports these generated names. The positional
      ;; macro alone must be interned at the original guest definition site.
      `(progn
         (%boot-record ',name ',slots ',accessors ',maker ',copier ',predicate ',test
           (intern ,(concatenate 'string "MAKE-" (symbol-name name) "-RECORD") (symbol-package ',name)))
         (deftype ,name nil '(satisfies ,predicate))))))

(defun prepare-library-definitions (library)
  ;; These transformations apply only to the initial packed library. User
  ;; definitions still run the public macros and the live CLOS protocols.
  (let ((generics (loop for name in '(make-load-form describe-object)
                        when (boot-library-generic-p name library) collect name)))
    (loop for form in library for op = (and (consp form) (car form)) collect
      (cond
        ((or (member op '(define-condition defstruct %boot-class))
             (and (eq op 'defmethod) (member (second form) generics)))
         `(let ((%booting t)) ,form))
        ((and (eq op 'defgeneric) (member (second form) generics))
         `(%boot-generic ',(second form) ',(third form)))
        ((eq op 'miricl-compiler::define-hir-record) (boot-record-form form))
        ;; All installed documentation methods share the original writer.
        ;; Preserve evaluation order and handle only literal assignments.
        ((and (eq op 'setf) (cdr form)
              (loop for (place doc) on (cdr form) by #'cddr always
                (and (consp place) (eq (car place) 'documentation) (= (length place) 3)
                     (every (lambda (x) (and (consp x) (eq (car x) 'quote) (= (length x) 2))) (cdr place))
                     (stringp doc))))
         `(progn ,@(loop for (place doc) on (cdr form) by #'cddr
                         collect `(funcall %raw-set-documentation ,doc ,@(cdr place)))))
        (t form)))))

;; Ask the target normalizer for both the source and executable syntax of
;; each lambda-list shape. Give it placeholders so a default expression,
;; declaration or implicit BLOCK occurs just once in the packed library.
;; Negative integers in the template index the corresponding objects. The
;; normalizer itself emits only nonnegative counts.
(defun library-lambda-template (name parameters body normalizer)
  (let ((inputs nil) (actions nil) (slots nil) (params nil))
    (labels ((record (symbol)
               (let ((index (lognot (length slots))))
                 (push (cons symbol index) slots)
                 index))
             (input (value)
               (let ((symbol (make-symbol (if (symbolp value) (symbol-name value) ""))))
                 (push value inputs)
                 (record symbol)
                 symbol))
             (parameter (p)
               (cond ((member p lambda-list-keywords) p)
                     ((symbolp p) (input p))
                     (t (cons (if (consp (car p)) (mapcar #'input (car p)) (input (car p)))
                              (mapcar #'input (cdr p))))))
             (keyword-variable (key)
               ;; The normalizer makes implicit keyword names explicit in
               ;; PARAMS. Resolve them at the definition site in the live
               ;; guest package from the corresponding variable's name.
               (let ((spec (find-if (lambda (p)
                                      (and (consp p) (consp (car p)) (eq (caar p) key)))
                                    params)))
                 (lognot (cdr (assoc (cadar spec) slots)))))
             (template (x)
               (cond ((consp x)
                      (if (eq (car x) 'declare) (template (second x))
                          (cons (template (car x)) (template (cdr x)))))
                     ((and (symbolp x) (or (not (symbol-package x)) (keywordp x)))
                      (or (cdr (assoc x slots))
                          (progn
                            ;; Other new symbols are the normalizer's GENSYMs.
                            (push (when (keywordp x) (keyword-variable x)) actions)
                            (record x))))
                     (t (assert (or (symbolp x) (typep x '(integer 0 *)))) x))))
      (setq params (mapcar #'parameter parameters))
      (let* ((forms (miricl-runtime:function-block-forms (if (consp name) (second name) name) body))
             (forms (loop for f in forms collect
                      (if (eq (car f) 'declare) (list 'declare (input f)) (input f))))
             (normalized (funcall normalizer params forms t))
             (pattern (template (list* (cons params forms) (first normalized) (second normalized)))))
        (values (cons (nreverse actions) pattern) (nreverse inputs))))))

(defun prepare-library-functions (library)
  ;; Run after factory selection. Only top-level DEFUNs in this trusted
  ;; stream may refer to a template. Nested and user definitions still
  ;; enter the checked source evaluator.
  (miricl-cross::prepare-bootstrap-source-adapters)
  (let ((normalizer (fdefinition '%normalize-lambda))
        (indices (make-hash-table :test 'equal)) (templates nil))
    (labels ((index (template)
               (or (gethash template indices)
                   (progn
                     (push template templates)
                     (setf (gethash template indices) (hash-table-count indices)))))
             (prepare (form)
               (unless (and (consp form) (eq (first form) 'defun)) (return-from prepare form))
               (destructuring-bind (op name parameters . definition) form
                 (miricl-compiler::compiler-function-name name "library function")
                 (miricl-compiler::compiler-lambda-list parameters)
                 (unless (intersection parameters '(&optional &key &aux)) (return-from prepare form))
                 (multiple-value-bind (body doc) (miricl-compiler::compiler-declaration-body definition)
                   (multiple-value-bind (template inputs)
                       (library-lambda-template name parameters body normalizer)
                     (list* op name (index template) doc inputs))))))
      (let ((forms (mapcar #'prepare library)))
        (cons (nreverse templates) forms)))))

(defun read-clos-library (&optional (compiler t))
  ;; Share one uninterned symbol per library for closed HIR macro bodies.
  ;; Keep other symbols fresh and their names independent of ASDF activity.
  ;; The shared HIR frontend also serves the compiler-free image, where
  ;; diagnostic forms must lower away with their omitted statistics library.
  (let ((*gensym-counter* 0) (*runtime-library-compiler-statistics* compiler)
        (miricl-compiler::*hir-library-temporary* (make-symbol "%HIR-LOCAL"))
        (extension-signatures nil)
        (compiler-names nil) (private-names nil) (runtime-names nil) (groups nil))
  (loop for file in '("clos-library.lisp" "method-combination-library.lisp" "development-library.lisp" "pathname-library.lisp"
                                  "logical-pathname-library.lisp" "filesystem-library.lisp" "time-library.lisp" "compiler-library.lisp" "file-compiler-library.lisp" "environment-library.lisp" "pretty-library.lisp" "javascript-library.lisp" "thread-library.lisp" "loopback-library.lisp" "diagnostics-library.lisp" "compiler-notes.lisp" "debugger-library.lisp" "bundle-library.lisp" "core-library.lisp" "prompt-library.lisp" "fasl-utilities.lisp" "hir-code.lisp" "fasl-format.lisp" "whole-program.lisp" "compiler-input.lisp" "hir.lisp" "hir-interpreter.lisp" "hir-reconstruction.lisp" "compiler-statistics.lisp" "standard-contracts.lisp" "hir-types.lisp" "hir-optimize.lisp" "wasm-compiler.lisp" "wasm-optimizer.lisp" "wasm-disassembly.lisp" "evaluation-library.lisp" "interpreter-library.lisp")
    unless (and (not compiler)
               (member file '("whole-program.lisp" "hir-reconstruction.lisp" "compiler-statistics.lisp" "standard-contracts.lisp" "hir-types.lisp" "hir-optimize.lisp" "wasm-compiler.lisp"
                              "wasm-optimizer.lisp" "wasm-disassembly.lisp") :test #'equal)) append
    (let ((text (uiop:read-file-string (asdf:system-relative-pathname :miricl file)))
          (definitions nil))
    (with-input-from-string (in text)
      (let* ((*package* (find-package :miricl))
             (*runtime-library-compiler-statistics*
               (if (and compiler (equal file "clos-library.lisp")) :bootstrap compiler))
             (forms (loop for from = (file-position in)
                          for form = (read-preserving-whitespace in nil :eof) until (eq form :eof)
                      if (and (consp form) (eq (car form) 'in-package))
                        do (setf *package* (find-package (second form)))
                      else collect
                        (let ((native (and (consp form) (eq (car form) 'defun)
                                       (or (cdr (assoc (second form) *native-mop-slot-functions* :test #'equal))
                                           (cdr (assoc (second form) *native-clos-defaults* :test #'equal))
                                           (cdr (assoc (second form) *native-public-functions* :test #'equal))
                                           (second (assoc (second form) *native-javascript-functions* :test #'equal))))))
                          (dolist (entry (extension-definitions form file text from (file-position in)))
                            (push entry definitions))
                          (lower-runtime-library
                            (if native `(setf (fdefinition ',(second form)) (function ,native)) form))))))
        (when definitions (push (cons file (nreverse definitions)) extension-signatures))
        (when (and (not compiler) (equal file "hir.lisp"))
          ;; Lexical inlining also consults the collection flag directly.
          (push '(defvar miricl-compiler::*compilation-statistics* nil) forms))
        (when (equal file "development-library.lisp")
          ;; Standardized places have fixed semantics, while an explicitly
          ;; invoked implementation setter keeps its ordinary live binding.
          (setf forms (append forms
                        (mapcar #'lower-runtime-library (standard-list-place-expanders)))))
        (when (equal file "hir-code.lisp")
          ;; Host Common Lisp needs portable fallbacks. Both guest images
          ;; always have the shared Wasm readers; do not ship duplicate parsers.
          (setf forms
            (loop for form in forms
              unless (member (second form) '(miricl-compiler::read-hir-code-instruction-lisp
                                            miricl-compiler::unpack-hir-blocks-lisp))
              collect
                (let ((mode (cond ((eq (second form) 'miricl-compiler::read-hir-code-instruction) 45)
                                  ((eq (second form) 'miricl-compiler::unpack-hir-blocks) 46))))
                  (if mode
                      (lower-runtime-library
                        `(defun ,(second form) ,(third form) (%%compile ,mode ,@(third form))))
                      form)))))
        (when (equal file "wasm-optimizer.lisp")
          ;; Every compiler-bearing guest installs both kernels, including
          ;; guests that cannot instantiate new native modules.
          (setf forms
            (loop for form in forms
              unless (member (second form)
                        '(miricl-compiler::native-op-liveness-lisp
                          miricl-compiler::native-simplify-ops-lisp
                          miricl-compiler::native-i32 miricl-compiler::native-fold-i32))
              collect
                (case (second form)
                  (miricl-compiler::native-op-liveness
                   (lower-runtime-library
                     '(defun miricl-compiler::native-op-liveness (ops total exceptions &optional blocks)
                        (declare (type simple-vector ops) (type (unsigned-byte 32) total)
                                 (type (or null simple-vector) blocks))
                        (setq blocks (or blocks (miricl-compiler::native-liveness-blocks ops)))
                        (%%compile 41 ops (vector blocks exceptions) total)
                        blocks)))
                  (miricl-compiler::native-simplify-ops
                   (lower-runtime-library
                     '(defun miricl-compiler::native-simplify-ops (ops bytes &optional (clean-scopes t))
                        (declare (type simple-vector ops) (type vector bytes))
                        (let ((status (%%compile 42 ops bytes)))
                          (when (and (logbitp 2 status) (or clean-scopes (logbitp 1 status)))
                            (miricl-compiler::native-clean-scopes ops bytes))
                          (remove-if-not (lambda (op) (miricl-compiler::native-op-code op)) ops)))))
                  (otherwise form)))))
        (when (equal file "fasl-format.lisp")
          ;; Every guest image has the native record codec. Keep the portable
          ;; descriptions codec on the host without shipping duplicate parsers
          ;; and writers in the interpreted compiler or scripting image.
          (setf forms
            (loop for form in forms
              unless (member (second form)
                        '(miricl-compiler::*binary-strings* miricl-compiler::*binary-last-string*
                          miricl-compiler::*binary-prefixes* miricl-compiler::*binary-limit*
                          miricl-compiler::binary-byte miricl-compiler::binary-uleb
                          miricl-compiler::uleb-size miricl-compiler::encode-value
                          miricl-compiler::decode-value miricl-compiler::decode-sequence-value
                          miricl-compiler::compact-cons-record-p miricl-compiler::record-edge-delta
                          miricl-compiler::encode-record-edge miricl-compiler::decode-record-edge
                          miricl-compiler::encode-record-block miricl-compiler::list-run-parameters
                          miricl-compiler::decode-record-block))
              collect
                (case (second form)
                  (miricl-compiler::write-binary-chunk
                   (lower-runtime-library
                     '(defun miricl-compiler::write-binary-chunk (value stream &optional record-base)
                        (let ((bytes (%%compile 15 value record-base)))
                          (write-sequence bytes stream) (length bytes)))))
                  (miricl-compiler::read-binary-chunk
                   (lower-runtime-library
                     '(defun miricl-compiler::read-binary-chunk (stream start end)
                        (%%compile 16 stream start end))))
                  (otherwise form)))))
        ;; Collect the definitions the guest actually sees after native aliases
        ;; and the host-only fallback bodies have been removed. Keep private
        ;; symbols themselves so the packed source and factories share identity.
        (when compiler
          (let ((private (member file '("compiler-library.lisp" "file-compiler-library.lisp"
                                        "evaluation-library.lisp" "interpreter-library.lisp") :test #'equal))
                (runtime (member file '("javascript-library.lisp" "thread-library.lisp") :test #'equal))
                (group nil))
            (dolist (form forms)
              (cond ((and runtime (consp form) (eq (car form) 'defun))
                     (push (second form) runtime-names))
                    ((compiler-library-definition-p form private)
                     (push (second form) group)
                     (if private (push (second form) private-names)
                         (push (second form) compiler-names)))))
            (when group (push (cons file (nreverse group)) groups))))
        ;; Establish the native package and symbol identities before DEFSTRUCT
        ;; generates accessors. Public exports are declared in PACKAGE.LISP.
        (when (member file '("thread-library.lisp" "loopback-library.lisp" "diagnostics-library.lisp" "compiler-notes.lisp" "debugger-library.lisp" "bundle-library.lisp" "core-library.lisp" "prompt-library.lisp" "whole-program.lisp" "compiler-input.lisp" "hir.lisp" "hir-interpreter.lisp" "hir-reconstruction.lisp" "compiler-statistics.lisp" "standard-contracts.lisp" "hir-types.lisp" "hir-optimize.lisp" "wasm-compiler.lisp" "wasm-optimizer.lisp" "wasm-disassembly.lisp" "fasl-utilities.lisp" "hir-code.lisp" "fasl-format.lisp") :test #'equal)
          (let* ((package (find-package (cond ((equal file "thread-library.lisp") :miricl-threads)
                                            ((equal file "loopback-library.lisp") :miricl-net)
                                            ((member file '("diagnostics-library.lisp" "compiler-notes.lisp" "debugger-library.lisp") :test #'equal) :miricl-debugger)
                                            ((equal file "bundle-library.lisp") :miricl-bundle)
                                            ((member file '("core-library.lisp" "prompt-library.lisp") :test #'equal) :miricl-core)
                                            (t :miricl-compiler))))
                 (exports (sort (loop for symbol being the external-symbols of package collect symbol)
                                #'string< :key #'symbol-name))
                 (symbols (union (runtime-library-structure-symbols forms)
                                 (union exports (runtime-library-symbols forms)))))
            ;; Establish the package before lowering any of the file's forms.
            ;; A runtime LET around a form is too late: DEFSTRUCT and other
            ;; macros use the current package while the HIR frontend expands
            ;; them. Separate evaluations also preserve preceding DEFMACROs.
            (setf forms (append
              (list (lower-runtime-library
                `(setq *package* (find-package ,(package-name package)))))
              forms
              (list (lower-runtime-library
                '(setq *package* (find-package "COMMON-LISP-USER"))))))
            (push (lower-runtime-library
              `(let ((package (or (find-package ,(package-name package))
                                  (make-package ,(package-name package) :use '("CL")))))
                 (shadowing-import ',(remove-if-not
                   (lambda (symbol) (eq (symbol-package symbol) package)) symbols) package)
                 (export ',exports package))) forms)))
        forms))) into library
    finally (setf library (nconc (prepare-library-definitions library)
                      (list (lower-runtime-library
                              `(miricl-debugger::%install-extension-metadata ',extension-signatures)))))
            (return
              (if compiler
                  (let* ((private (nreverse private-names))
                         (seeds (append (nreverse compiler-names) private))
                         (runtime (append *runtime-image-functions* (nreverse runtime-names))))
                    (values
                      (append library
                        (list (lower-runtime-library
                                `(setq miricl-compiler::*native-compiler-seeds* ',seeds
                                       miricl-compiler::*native-runtime-image-functions* ',runtime))))
                      (compiler-image-kernel-ranges seeds groups)
                      private))
                  library)))))
(defvar *compiler-image-kernel-ranges*)
(defvar *compiler-image-private-names*)
(defparameter *clos-library*
  (multiple-value-bind (library ranges private) (read-clos-library)
    (setq *compiler-image-kernel-ranges* ranges *compiler-image-private-names* private)
    library))
(defparameter *interpreter-library* (read-clos-library nil))
(defun clos-library-symbols (forms)
  ;; UNION may share its tail with the primitive list, whose order defines IDs.
  (stable-sort (copy-list (remove-if #'loop-library-binding-p
                            (union *native-clos-symbols*
                              (union *clos-primitives* (runtime-library-symbols forms)))))
               #'string< :key #'symbol-name))
(defparameter *clos-library-symbols* (clos-library-symbols *clos-library*))

(setf *runtime-library-symbol-codes*
  (runtime-library-symbol-codes
    (list (list *loop-library* *loop-library-symbols* 25)
          (list *clos-library* *clos-library-symbols* 24 *loop-library-symbols*))))

(defun clos-library-reference (symbol)
  (let ((id (position symbol *runtime-symbols*)))
    (cond (id `(call $symbol-object (i32.const ,id)))
          ((loop-library-binding-p symbol) (loop-library-reference symbol))
          (t `(array.get $objects (global.get $clos-library-symbols)
                      (i32.const ,(or (position symbol *clos-library-symbols*)
                                     (error "Unknown object library symbol ~S" symbol))))))))

(defvar *clos-library-bytes*)

(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $check-structure-representation (($representation :nullable-object)) ()
  #@(if (i32.ne (call $id (local.get $representation)) (i32.const ,(runtime-symbol-id 'list)))
    (then (call $arity (local.get $representation) (i32.const 2) (i32.const 2))
      ,(wat-fail-when #@(i32.ne (call $id (call $car (local.get $representation)))
        (i32.const ,(runtime-symbol-id 'vector))) :malformed-form))))

(define-runtime-function $structure-access-metadata
    (($class :nullable-object) ($slot :nullable-object)) (:nullable-object :nullable-object)
  (:locals ($storage :nullable-object) ($layout :nullable-object) ($representation :nullable-object)
           ($cell :nullable-object) ($key :nullable-object))
  ;; Both the wrapper factory and the descriptor-based primitive accept Lisp
  ;; arguments. Validate the descriptors before decoding their physical fields.
  (wat-fail-when #@(i32.ne (call $tag (local.get $class)) (i32.const 23)) :malformed-form)
  (wat-fail-when #@(i32.ne (call $tag (local.get $slot)) (i32.const 23)) :malformed-form)
  #@(local.set $storage (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))))
  #@(local.set $layout (call $car (call $checked-property-cell (local.get $storage) ,(clos-library-reference :slots))))
  #@(call $check-apply-list (local.get $layout))
  (wat-fail-when #@(i32.eqz (call $member-eq (local.get $slot) (local.get $layout))) :malformed-form)
  #@(if (call $value-n (local.get $class))
    (then (local.set $representation (call $car (call $property-cell (local.get $storage)
      ,(clos-library-reference :representation))))
      (call $check-structure-representation (local.get $representation))))
  #@(local.set $storage (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot))))
  #@(local.set $cell (call $checked-property-cell (local.get $storage)
    (if (result (ref null eq)) (ref.is_null (local.get $representation))
      (then ,(clos-library-reference :name)) (else ,(clos-library-reference :location)))))
  (wat-fail-when #@(ref.is_null (local.get $cell)) :malformed-form)
  #@(local.set $key (call $car (local.get $cell)))
  #@(if (ref.is_null (local.get $representation))
    (then ,(wat-fail-when #@(i32.eqz (call $symbolp (local.get $key))) :malformed-form)
      ;; This is an offset hint. A child can order its effective slots
      ;; differently, and re-finalization can replace the layout.
      (local.set $representation (call $car (call $property-cell
        (local.get $storage) ,(clos-library-reference :location))))
      ,(wat-fail-when #@(i32.eqz (ref.test (ref i31) (local.get $representation))) :malformed-form))
    (else (drop (call $natural-count (local.get $key)))))
  #@(local.get $key) #@(local.get $representation))

(define-runtime-function $direct-function
    (($function :nullable-object) ($class :nullable-object) ($slot :nullable-object) ($mode i32)) (:object)
  (:locals ($key :nullable-object) ($representation :nullable-object) ($program (ref $direct-function)))
  (wat-fail-when #@(i32.gt_u (local.get $mode) (i32.const 27)) :malformed-form)
  (wat-fail-when #@(i32.ne (call $tag (local.get $function)) (i32.const 8)) :malformed-form)
  #@(if (i32.eq (local.get $mode) (i32.const 27))
    (then (call $install-structure-properties (local.get $class) (local.get $slot))
      (return (ref.as_non_null (local.get $function)))))
  #@(if (i32.ge_u (local.get $mode) (i32.const 25))
    (then
      (if (i32.eq (local.get $mode) (i32.const 25))
        (then (local.set $slot (call $method-program-snapshot (local.get $slot) (i32.const 0))))
        (else (local.set $class (call $method-program-snapshot (local.get $class) (i32.const 1)))))
      (local.set $program (struct.new $direct-function (call $allocate-object-tag (i32.const 8))
        (i32.const 0) (f64.const 1) (ref.null $digits) (local.get $function) (ref.null eq) (ref.null eq)
        (local.get $class) (local.get $slot) (local.get $mode)))
      (drop (call $method-program-data (local.get $program)))
      (return (local.get $program))))
  #@(if (i32.le_u (i32.sub (local.get $mode) (i32.const 22)) (i32.const 1))
    (then
      (if (ref.is_null (local.get $slot))
        (then
          ,(wat-fail-when #@(i32.ne (call $tag (local.get $class)) (i32.const 23)) :malformed-form)
          ,(wat-fail-when #@(i32.or (call $value-n (local.get $class))
            (i32.eqz (ref.eq (call $dispatch-class (local.get $class))
              (call $named-class ,(clos-library-reference 'structure-class))))) :malformed-form))
        (else
          ,(wat-fail-when #@(i32.ne (local.get $mode) (i32.const 22)) :malformed-form)
          ;; Capture only the checked name and index. The receiver supplies
          ;; its current marker on every call, including after displacement.
          (call $typed-predicate-metadata (local.get $class))
          ,(wat-fail-when #@(i32.eqz (ref.eq (local.get $slot))) :malformed-form)
          (local.set $representation) (local.set $key)))))
  #@(if (i32.eq (local.get $mode) (i32.const 20))
    (then (call $boa-plan-data (local.get $class) (local.get $slot) (ref.null eq) (i32.const 1))
      (local.set $representation) (drop) (local.set $key) (drop) (drop) (drop)))
  #@(if (i32.and (i32.ge_u (local.get $mode) (i32.const 17))
                (i32.le_u (local.get $mode) (i32.const 19)))
    (then
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $slot)) (i32.const 8)) :malformed-form)
      ;; Keep the actual HIR/native worker. Method adapters retain their
      ;; public closure in OWNER; generated effectives keep their contract there.
      (return (struct.new $direct-function (call $allocate-object-tag (i32.const 8))
        (i32.const 0) (f64.const 1) (ref.null $digits)
        (ref.null eq) (ref.null eq) (ref.null eq)
        (select (result (ref null eq)) (local.get $class) (local.get $function)
          (i32.eq (local.get $mode) (i32.const 19))) (local.get $slot) (local.get $mode)))))
  #@(if (i32.le_u (local.get $mode) (i32.const 1))
    (then (call $structure-access-metadata (local.get $class) (local.get $slot))
      (local.set $representation) (local.set $key)))
  ;; Keep the callable itself: HIR and native functions do not share the
  ;; parameter/body/environment layout of an interpreted source closure.
  #@(struct.new $direct-function (call $allocate-object-tag (i32.const 8)) (i32.const 0)
    (struct.get $obj $f (ref.cast (ref $obj) (local.get $function))) (ref.null $digits)
    (local.get $function) (local.get $key) (local.get $representation)
    (local.get $class) (local.get $slot) (local.get $mode)))

(define-runtime-function $direct-function-call
    (($function (ref $direct-function)) ($args :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($object :nullable-object) ($value :nullable-object) ($mode i32))
  #@(local.set $class (struct.get $direct-function $owner (local.get $function)))
  #@(local.set $mode (struct.get $direct-function $mode (local.get $function)))
  #@(if (i32.eq (local.get $mode) (i32.const 26))
    (then (return_call $method-bound-public (local.get $function) (local.get $args))))
  #@(if (i32.eq (local.get $mode) (i32.const 25))
    (then ,(wat-arity 1)
      (return_call $effective-apply (local.get $function) (call $car (local.get $args)))))
  ;; A terminal CALL-METHOD distinguishes an explicit empty next list from
  ;; an omitted list. Only the latter forbids CALL-NEXT-METHOD itself.
  #@(if (i32.or (i32.eq (local.get $mode) (i32.const 8)) (i32.eq (local.get $mode) (i32.const 24)))
    (then ,(wat-arity 1)
      (return_call $invoke-method (local.get $class)
        (struct.get $direct-function $slot (local.get $function)) (ref.null eq)
        (call $car (local.get $args)) (ref.null eq) (i32.eq (local.get $mode) (i32.const 24)))))
  #@(if (i32.eq (local.get $mode) (i32.const 23))
    (then ,(wat-arity 1)
      (return_call $copy-structure-instance (call $car (local.get $args)) (local.get $class))))
  #@(if (i32.eq (local.get $mode) (i32.const 22))
    (then ,(wat-arity 1)
      (return_call $structure-predicate-call (local.get $function) (call $car (local.get $args)))))
  #@(if (i32.eq (local.get $mode) (i32.const 20))
    (then (return_call $boa-constructor-call (local.get $function) (local.get $args)
      (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(if (i32.eq (local.get $mode) (i32.const 21))
    (then ,(wat-arity 1)
      (return_call $keyword-effective-call (local.get $function) (call $car (local.get $args)))))
  #@(if (i32.or (i32.eq (local.get $mode) (i32.const 9)) (i32.eq (local.get $mode) (i32.const 19)))
    (then ,(wat-arity 1)
      (return_call $effective-apply (local.get $function) (call $car (local.get $args)))))
  #@(if (i32.eq (local.get $mode) (i32.const 18))
    (then (return_call $apply (local.get $class) (local.get $args))))
  ;; The externally visible method-function protocol remains two arguments.
  ;; Ordinary method invocation bypasses this adapter below $INVOKE-METHOD.
  #@(if (i32.eq (local.get $mode) (i32.const 17))
    (then ,(wat-arity 2)
      (return_call $apply (struct.get $direct-function $slot (local.get $function))
        (call $car (local.get $args)))))
  #@(if (i32.ge_u (local.get $mode) (i32.const 15))
    (then (return_call $specialized-slot-call (local.get $function) (local.get $args))))
  ;; Standard DEFCLASS accessors use the same slot protocol as SLOT-VALUE.
  ;; Modes 11/12 are method functions; 13/14 are cached effective functions
  ;; for a lone primary and accept the generic's arguments directly.
  #@(if (i32.ge_u (local.get $mode) (i32.const 11))
    (then
      (if (i32.le_u (local.get $mode) (i32.const 12))
        (then ,(wat-arity 2) (local.set $args (call $car (local.get $args))))
        (else ,(wat-arity 1) (local.set $args (call $car (local.get $args)))))
      (local.set $mode (i32.and (i32.add (local.get $mode) (i32.const 1)) (i32.const 1)))
      (call $arity (local.get $args) (i32.add (local.get $mode) (i32.const 1))
        (i32.add (local.get $mode) (i32.const 1)))
      (if (local.get $mode)
        (then (local.set $value (call $car (local.get $args)))
          (local.set $args (call $cdr (local.get $args)))))
      (return_call $instance-slot-operation (local.get $mode) (call $car (local.get $args))
        (struct.get $direct-function $slot (local.get $function)) (local.get $value))))
  ;; A standard method receives (arguments next-methods), whereas its native
  ;; implementation receives the original arguments. Keep this adapter in
  ;; Wasm too, including for standard methods with optional/rest arguments.
  #@(if (i32.eq (local.get $mode) (i32.const 10))
    (then ,(wat-arity 2)
      (return_call $apply (struct.get $direct-function $slot (local.get $function))
        (call $car (local.get $args)))))
  ;; Native core forms expose their original macro expansion function.
  #@(if (i32.eq (local.get $mode) (i32.const 7))
    (then (return_call $apply
      (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) (local.get $args))))
  #@(if (i32.ge_u (local.get $mode) (i32.const 5))
    (then ,(wat-arity 2)
      (local.set $args (call $car (local.get $args)))
      (call $arity (local.get $args) (i32.sub (local.get $mode) (i32.const 4))
        (i32.sub (local.get $mode) (i32.const 4)))
      (if (i32.eq (local.get $mode) (i32.const 6))
        (then (local.set $value (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))))
      (return (call $condition-access (call $car (local.get $args)) (local.get $class)
        (struct.get $direct-function $slot (local.get $function)) (local.get $value)
        (i32.eq (local.get $mode) (i32.const 6))))))
  #@(if (i32.ge_u (local.get $mode) (i32.const 3))
    (then (call $arity (local.get $args)
        (select (i32.const 2) (i32.const 1) (i32.eq (local.get $mode) (i32.const 3)))
        (select (i32.const 2) (i32.const 1) (i32.eq (local.get $mode) (i32.const 3))))
      (local.set $args (call $car (local.get $args)))
      (call $arity (local.get $args) (i32.const 1) (i32.const 1))
      (return_call $method-property-read (local.get $function) (call $car (local.get $args)))))
  #@(if (i32.eq (local.get $mode) (i32.const 2))
    (then (return_call $structure-keywords (local.get $class) (ref.null eq) (local.get $args) (i32.const 1)
      (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(if (local.get $mode)
    (then ,(wat-arity 2)
      (local.set $value (call $car (local.get $args)))
      (local.set $object (call $car (call $cdr (local.get $args)))))
    (else ,(wat-arity 1)
      (local.set $object (call $car (local.get $args)))))
  #@(return_call $structure-accessor-call (local.get $function) (local.get $object) (local.get $value)))

(define-runtime-function $method-property-read
    (($function (ref $direct-function)) ($object :nullable-object)) (:nullable-object)
  #@(if (i32.eq (call $tag (local.get $object)) (i32.const 8))
    (then (return_call $generic-property (local.get $object)
      (struct.get $direct-function $slot (local.get $function)))))
  (wat-fail-when #@(i32.ne (call $tag (local.get $object)) (i32.const 23)) :expected-designator)
  #@(call $car (call $method-property-cell (ref.cast (ref $obj) (local.get $object))
    (struct.get $direct-function $slot (local.get $function)))))

(define-runtime-function $structure-accessor-call
    (($function (ref $direct-function)) ($object :nullable-object) ($value :nullable-object)) (:nullable-object)
  #@(return_call $structure-access-resolved (local.get $object)
    (struct.get $direct-function $owner (local.get $function)) (struct.get $direct-function $slot (local.get $function))
    (struct.get $obj $b (local.get $function)) (struct.get $obj $c (local.get $function))
    (local.get $value) (struct.get $direct-function $mode (local.get $function))))

(define-runtime-function $boa-binding-position (($binding :nullable-object) ($count i32)) (i32)
  (:locals ($position i32) ($tag i32))
  #@(local.set $tag (call $tag (local.get $binding)))
  #@(if (i32.eq (local.get $tag) (i32.const 1))
    (then (local.set $position (call $natural-count (local.get $binding)))
      ,(wat-fail-when #@(i32.ge_u (local.get $position) (local.get $count)) :malformed-form)
      (return (local.get $position))))
  (wat-fail-when #@(i32.and (i32.ne (local.get $tag) (i32.const 8))
    (i32.eqz (ref.is_null (local.get $binding)))) :malformed-form)
  #@(i32.const -1))

(define-runtime-function $boa-plan-data
    (($class :nullable-object) ($plan :nullable-object) ($installed-slots :nullable-object) ($install i32))
    ((ref null $vector) i32 i32 :nullable-object (ref $vector) :nullable-object)
  (:locals ($data (ref $vector)) ($bindings (ref $vector)) ($names (ref null $vector)) ($layout :nullable-object)
           ($arity :nullable-object) ($defaults (ref null $vector)) ($minimum i32)
           ($slots :nullable-object) ($cursor :nullable-object) ($slot :nullable-object) ($count i32) ($index i32))
  (wat-fail-when #@(ref.is_null (call $instance-header (local.get $class))) :malformed-form)
  ;; For a checked instance, DISPATCH-CLASS reads A directly and cannot
  ;; perform lazy condition class creation. A class name can be rebound.
  ;; Typed BOA constructors retain the general compiler's representation path.
  (wat-fail-when #@(i32.or (struct.get $obj $n (ref.cast (ref $obj) (local.get $class)))
    (i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $class)))
      (call $named-class ,(clos-library-reference 'structure-class))))) :malformed-form)
  #@(local.set $data (call $vector-data (local.get $plan)))
  (wat-fail-when #@(i32.ne (call $vector-length (local.get $data)) (i32.const 3)) :malformed-form)
  ;; Exact count or (maximum . vector-of-optional-initfunctions).
  #@(local.set $arity (array.get $vector (local.get $data) (i32.const 0)))
  #@(if (ref.test (ref $cons) (local.get $arity))
    (then
      (local.set $defaults (call $vector-data (call $cdr (local.get $arity))))
      (local.set $arity (call $car (local.get $arity)))))
  #@(local.set $count (call $natural-count (local.get $arity)))
  (wat-fail-when #@(i32.gt_u (local.get $count) (i32.const 536870910)) :malformed-form)
  #@(local.set $minimum (local.get $count))
  #@(if (i32.eqz (ref.is_null (local.get $defaults)))
    (then
      (local.set $minimum (i32.sub (local.get $count) (call $vector-length (ref.as_non_null (local.get $defaults)))))
      ,(wat-fail-when #@(i32.lt_s (local.get $minimum) (i32.const 0)) :malformed-form)
      (if (local.get $install)
        (then
          (block $done (loop $next
            (br_if $done (i32.eq (local.get $index) (i32.sub (local.get $count) (local.get $minimum))))
            (if (i32.eqz (i32.and (local.get $index) (i32.const 63))) (then (call $thread-checkpoint)))
            (drop (call $boa-binding-position (array.get $vector (local.get $defaults) (local.get $index)) (i32.const 0)))
            (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
          (local.set $index (i32.const 0))))))
  #@(local.set $slots (array.get $vector (local.get $data) (i32.const 1)))
  #@(local.set $bindings (call $vector-data (array.get $vector (local.get $data) (i32.const 2))))
  (wat-fail-when #@(i32.ne (call $vector-length (local.get $bindings))
    (call $checked-apply-count (local.get $slots))) :malformed-form)
  ;; A checked lookup reads the live layout while validating the entire
  ;; class plist. Only the installer may use that layout as the binding order.
  #@(call $checked-structure-class (local.get $class))
  #@(drop) #@(local.set $layout)
  #@(if (local.get $install) (then (local.set $installed-slots (local.get $layout))))
  (wat-fail-when #@(i32.eqz (ref.eq (local.get $slots) (local.get $installed-slots))) :malformed-form)
  ;; Reject malformed installers before publishing the entry. Invocation validates
  ;; the mutable slot and binding components again at their use sites.
  #@(if (local.get $install)
    (then
      (local.set $names (call $vector-allocate (call $vector-length (local.get $bindings))))
      (local.set $cursor (local.get $slots))
      (block $done (loop $next
        (br_if $done (i32.eq (local.get $index) (call $vector-length (local.get $bindings))))
        (local.set $slot (call $car (local.get $cursor)))
        ,(wat-fail-when #@(i32.ne (call $tag (local.get $slot)) (i32.const 23)) :malformed-form)
        (array.set $vector (local.get $names) (local.get $index) (call $car (call $checked-property-cell
          (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot))) ,(clos-library-reference :name))))
        (drop (call $boa-binding-position (array.get $vector (local.get $bindings) (local.get $index)) (local.get $count)))
        (local.set $cursor (call $cdr (local.get $cursor)))
        (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
      ,(wat-fail-when #@(i32.eqz (ref.is_null (local.get $cursor))) :malformed-form)))
  #@(local.get $defaults) #@(local.get $minimum) #@(local.get $count)
  #@(local.get $slots) #@(local.get $bindings)
  ;; Installation captures names. Invocation borrows the live layout
  ;; only until the first callback or possibly servicing checkpoint.
  #@(select (result (ref null eq)) (local.get $names) (local.get $layout) (local.get $install)))

(define-runtime-function $boa-constructor-call
    (($function (ref $direct-function)) ($args :nullable-object) ($actual i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($bindings (ref $vector)) ($arguments (ref $objects)) ($prepared (ref $objects))
           ($slots :nullable-object) ($binding :nullable-object) ($value :nullable-object)
           ($defaults (ref null $vector)) ($minimum i32) ($packet (ref null $objects)) ($names :nullable-object)
           ($count i32) ($index i32) ($position i32) ($cell (ref $cons))
           ($size i32) ($checked i32) ($layout :nullable-object))
  #@(local.set $class (struct.get $direct-function $owner (local.get $function)))
  #@(local.set $names (struct.get $obj $c (local.get $function)))
  #@(call $boa-plan-data (local.get $class) (struct.get $direct-function $slot (local.get $function))
    (struct.get $obj $b (local.get $function)) (i32.const 0))
  #@(local.set $layout) #@(local.set $bindings) #@(local.set $slots) #@(local.set $count)
  #@(local.set $minimum) #@(local.set $defaults)
  ;; Fixed calls supply 0..4 actuals and no spine. An empty list call
  ;; uses the same zero-argument case. Recheck borrowed data after plan
  ;; validation, which can run Lisp for a heap count.
  #@(if (i32.eqz (ref.is_null (local.get $args)))
    (then
      (if (ref.test (ref $objects) (local.get $args))
        (then (local.set $packet (ref.cast (ref $objects) (local.get $args)))
          (call $native-validate-packet (ref.as_non_null (local.get $packet)))
          (local.set $actual (array.len (local.get $packet))))
        (else (local.set $actual (call $checked-apply-count (local.get $args)))))))
  #@(call $arity-count (local.get $actual) (local.get $minimum) (local.get $count))
  ;; Private banks reserve word zero for a dense descriptor. Both logical
  ;; lengths are bounded by 536870910. Snapshot lists and packets into the
  ;; new storage before the first default, retaining only payload identities.
  #@(local.set $arguments (array.new_default $objects (i32.add (local.get $count) (i32.const 1))))
  ;; A supplied NIL still suppresses its initializer.
  #@(block $done
    (if (ref.is_null (local.get $args))
      (then
        ,@(loop for arg in '($a $b $c $d) for i from 0 append
            `((br_if $done (i32.eq (local.get $actual) (i32.const ,i)))
              (array.set $objects (local.get $arguments) (i32.const ,(1+ i)) (local.get ,arg))))
        (br $done)))
    (if (i32.eqz (ref.is_null (local.get $packet)))
      (then (array.copy $objects $objects (local.get $arguments) (i32.const 1)
              (local.get $packet) (i32.const 0) (local.get $actual))
        (br $done)))
    (loop $copy
      (br_if $done (i32.eq (local.get $index) (local.get $actual)))
      (local.set $cell (ref.cast (ref $cons) (local.get $args)))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (array.set $objects (local.get $arguments) (local.get $index) (struct.get $cons $car (local.get $cell)))
      (local.set $args (struct.get $cons $cdr (local.get $cell))) (br $copy)))
  ;; Each following loop observes at most 1 + floor(length / 64) times.
  ;; The limit excludes service without reserving or debiting any credit.
  ;; Keep the actual observations and discard validation before callbacks.
  #@(local.set $size (call $vector-length (local.get $bindings)))
  #@(local.set $checked (select (local.get $size) (i32.const -1)
    (call $native-loop-limit (i32.const 1)
      (i32.add (i32.const 2) (i32.shr_u (i32.add (local.get $count) (local.get $size)) (i32.const 6))))))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $actual) (local.get $count)))
    (if (i32.eqz (i32.and (local.get $actual) (i32.const 63))) (then (call $thread-checkpoint)))
    (local.set $binding (array.get $vector (local.get $defaults) (i32.sub (local.get $actual) (local.get $minimum))))
    (if (i32.eqz (ref.is_null (local.get $binding)))
      (then (local.set $checked (i32.const -1))
        (drop (call $boa-binding-position (local.get $binding) (i32.const 0)))
        (array.set $objects (local.get $arguments) (i32.add (local.get $actual) (i32.const 1))
          (call $callback0 (local.get $binding)))))
    (local.set $actual (i32.add (local.get $actual) (i32.const 1))) (br $next)))
  ;; Reuse ARGUMENTS while each slot names its own position. At the first
  ;; mismatch copy the already bound prefix exactly once. Never revisit
  ;; an earlier binding after a checkpoint or run a default speculatively.
  #@(local.set $prepared (if (result (ref $objects)) (i32.eq (local.get $size) (local.get $count))
    (then (local.get $arguments)) (else (array.new_default $objects (i32.add (local.get $size) (i32.const 1))))))
  #@(local.set $index (i32.const 0))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $index) (local.get $size)))
    (if (i32.eqz (i32.and (local.get $index) (i32.const 63))) (then (call $thread-checkpoint)))
    (local.set $binding (array.get $vector (local.get $bindings) (local.get $index)))
    (block $bound
      (if (ref.eq (local.get $prepared) (local.get $arguments))
        (then
          (br_if $bound (ref.eq (local.get $binding) (ref.i31 (local.get $index))))
          (local.set $prepared (array.new_default $objects (i32.add (local.get $size) (i32.const 1))))
          (array.copy $objects $objects (local.get $prepared) (i32.const 1)
            (local.get $arguments) (i32.const 1) (local.get $index))))
      ;; NIL and valid immediate permutations cannot reenter Lisp.
      ;; The general position decoder may do so for heap integers.
      (br_if $bound (ref.is_null (local.get $binding)))
      (local.set $value (block $value-ready (result (ref null eq))
        (block $position-ready
          (if (ref.test (ref i31) (local.get $binding))
            (then
              (local.set $position (i31.get_s (ref.cast (ref i31) (local.get $binding))))
              (br_if $position-ready (i32.lt_u (local.get $position) (local.get $count)))))
          (local.set $checked (i32.const -1))
          (local.set $position (call $boa-binding-position (local.get $binding) (local.get $count)))
          (if (i32.lt_s (local.get $position) (i32.const 0))
            (then (br $value-ready (call $callback0 (local.get $binding))))))
        (array.get $objects (local.get $arguments) (i32.add (local.get $position) (i32.const 1)))))
      (array.set $objects (local.get $prepared) (i32.add (local.get $index) (i32.const 1)) (local.get $value)))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(return_call $structure-build (local.get $class) (local.get $slots) (ref.null eq)
    (local.get $prepared) (local.get $names) (local.get $checked) (local.get $layout)
    (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))

(define-runtime-function $structure-sequence-element
    (($object :nullable-object) ($index :nullable-object) ($value :nullable-object) ($write i32) ($list i32)) (:nullable-object)
  #@(if (local.get $list)
    (then
      (call $require-list (local.get $object))
      (local.set $object (call $nthcdr-native (local.get $index) (local.get $object)))
      (if (local.get $write)
        (then
          (if (i32.ne (call $tag (local.get $object)) (i32.const 7))
            (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'cons)))))
          (struct.set $cons $car (ref.cast (ref $cons) (local.get $object)) (local.get $value)) (return (local.get $value))))
      (return (call $checked-vector-value (call $car (local.get $object))))))
  #@(if (i32.eqz (call $vectorp-native (local.get $object)))
    (then (call $list-type-error (local.get $object) (i32.const ,(runtime-symbol-id 'vector)))))
  #@(call $array-element (local.get $object) (local.get $index) (local.get $value) (local.get $write)))

(define-runtime-function $typed-predicate-metadata (($descriptor :nullable-object))
    (:nullable-object :nullable-object :nullable-object)
  (:locals ($index :nullable-object) ($size :nullable-object) ($name :nullable-object)
           ($representation :nullable-object) ($plist :nullable-object))
  (wat-fail-when #@(i32.ne (call $tag (local.get $descriptor)) (i32.const 23)) :malformed-form)
  (wat-fail-when #@(i32.or (i32.ne (call $value-n (local.get $descriptor)) (i32.const 1))
    (i32.eqz (ref.eq (call $dispatch-class (local.get $descriptor))
      (call $named-class ,(clos-library-reference 'standard-object))))) :malformed-form)
  #@(local.set $plist (struct.get $obj $b (ref.cast (ref $obj) (local.get $descriptor))))
  (wat-fail-when #@(i32.and (i32.wrap_i64 (call $checked-spine-count (local.get $plist) (i32.const 1)))
    (i32.const 1)) :malformed-form)
  #@(local.set $name (call $property-cell (local.get $plist) ,(clos-library-reference :name)))
  (wat-fail-when #@(ref.is_null (local.get $name)) :malformed-form)
  #@(local.set $name (call $car (local.get $name)))
  #@(call $require-symbol (local.get $name))
  #@(local.set $index (call $car (call $property-cell (local.get $plist) ,(clos-library-reference :marker-index))))
  #@(local.set $size (call $car (call $property-cell (local.get $plist) ,(clos-library-reference :size))))
  (wat-fail-when #@(i32.or (i32.ne (call $tag (local.get $index)) (i32.const 1))
    (i32.ne (call $tag (local.get $size)) (i32.const 1))) :malformed-form)
  (wat-fail-when #@(i32.or (i32.lt_s (call $value-n (local.get $index)) (i32.const 0))
    (i32.ge_s (call $compare (ref.as_non_null (local.get $index)) (ref.as_non_null (local.get $size)))
      (i32.const 0))) :malformed-form)
  #@(local.set $representation (call $car (call $property-cell (local.get $plist) ,(clos-library-reference :representation))))
  #@(call $check-structure-representation (local.get $representation))
  #@(local.get $name) #@(local.get $index) #@(local.get $representation))

(define-runtime-function $typed-structure-p (($object :nullable-object) ($descriptor :nullable-object)) (:nullable-object)
  #@(local.get $object)
  #@(call $typed-predicate-metadata (local.get $descriptor))
  #@(return_call $typed-structure-marker-p))

(define-runtime-function $structure-class-matches (($actual :nullable-object) ($class :nullable-object)) (i32)
  (wat-fail-when #@(i32.ne (call $tag (local.get $actual)) (i32.const 23)) :malformed-form)
  #@(if (ref.eq (local.get $actual) (local.get $class)) (then (return (i32.const 1))))
  #@(return_call $class-subclassp (local.get $actual) (local.get $class)))

(define-runtime-function $structure-predicate-call
    (($function (ref $direct-function)) ($object :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($actual :nullable-object) ($result i32))
  #@(if (i32.eqz (ref.is_null (struct.get $direct-function $slot (local.get $function))))
    (then (return_call $typed-structure-marker-p (local.get $object)
      (struct.get $obj $b (local.get $function)) (struct.get $obj $c (local.get $function))
      (struct.get $direct-function $slot (local.get $function)))))
  #@(local.set $class (struct.get $direct-function $owner (local.get $function)))
  #@(local.set $actual (call $dispatch-class (local.get $object)))
  #@(local.set $result (call $structure-class-matches (local.get $actual) (local.get $class)))
  #@(call $clear-values)
  #@(call $bool (local.get $result)))

(define-runtime-function $typed-structure-marker-p
    (($object :nullable-object) ($name :nullable-object) ($index :nullable-object) ($representation :nullable-object))
    (:nullable-object)
  (:locals ($n i32) ($remainder :nullable-object))
  #@(call $clear-values)
  #@(local.set $n (call $natural-count (local.get $index)))
  #@(if (i32.eq (call $id (local.get $representation)) (i32.const ,(runtime-symbol-id 'list)))
    (then
      (block $found (loop $chunk
        ;; A circular list can reach even a bignum marker offset. Consume
        ;; full bounded chunks while retaining the exact remaining count.
        (if (i32.eq (local.get $n) (i32.const 2147483647))
          (then (if (i32.gt_u (call $bitlength (ref.as_non_null (local.get $index))) (i32.const 31))
            (then (local.set $remainder (call $isub (ref.as_non_null (local.get $index))
              (call $int (i32.const 2147483647))))))))
        (block $end (loop $next
          (if (i32.ne (call $tag (local.get $object)) (i32.const 7)) (then (return (ref.null eq))))
          (br_if $end (i32.eqz (local.get $n)))
          (if (i32.eqz (i32.and (local.get $n) (i32.const 255)))
            (then (call $thread-checkpoint) (call $clear-values)))
          (local.set $object (call $cdr (local.get $object)))
          (local.set $n (i32.sub (local.get $n) (i32.const 1))) (br $next)))
        (br_if $found (ref.is_null (local.get $remainder)))
        (local.set $index (local.get $remainder)) (local.set $remainder (ref.null eq))
        (local.set $n (call $natural-count (local.get $index))) (br $chunk)))
      ;; As with the general-vector read below, validate the selected value
      ;; before comparing it. A cons can contain a private GC reference.
      (return (call $bool (ref.eq (call $checked-vector-value (call $car (local.get $object)))
        (local.get $name))))))
  #@(drop (call $tag (local.get $object)))
  #@(if (i32.eqz (call $vectorp-native (local.get $object))) (then (return (ref.null eq))))
  ;; A named vector must be able to hold arbitrary symbols, hence its
  ;; upgraded storage kind is the general object kind.
  #@(if (call $array-kind (local.get $object)) (then (return (ref.null eq))))
  #@(if (i32.ge_u (local.get $n) (call $array-sequence-length (local.get $object)))
    (then (return (ref.null eq))))
  #@(call $bool (ref.eq (call $array-raw-element (local.get $object) (local.get $n) (ref.null eq) (i32.const 0))
    (local.get $name))))

(define-runtime-function $structure-access
    (($object :nullable-object) ($class :nullable-object) ($slot :nullable-object)
     ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($key :nullable-object) ($representation :nullable-object))
  #@(call $structure-access-metadata (local.get $class) (local.get $slot))
  #@(local.set $representation) #@(local.set $key)
  #@(return_call $structure-access-resolved (local.get $object) (local.get $class) (local.get $slot)
    (local.get $key) (local.get $representation) (local.get $value) (local.get $write)))

(define-runtime-function $check-included-structure-write
    (($instance (ref $obj)) ($owner :nullable-object) ($name :nullable-object) ($value :nullable-object)) ()
  (:locals ($class (ref null $obj)) ($slots :nullable-object) ($slot (ref null $obj))
           ($type :nullable-object) ($checked-type :nullable-object) ($checked i32))
  #@(loop $resolve
    (local.set $class (call $instance-header (struct.get $obj $a (local.get $instance))))
    ,(wat-fail-when #@(ref.is_null (local.get $class)) :malformed-form)
    (if (i32.eqz (call $class-subclassp (local.get $class) (local.get $owner)))
      (then (call $type-fail (local.get $instance) (local.get $owner)
        (i32.const ,(runtime-error-code :expected-designator)))))
    ;; Finalization can run user methods before producing the effective slots.
    (br_if $resolve (i32.eqz (ref.eq (local.get $class) (struct.get $obj $a (local.get $instance)))))
    (local.set $slots (call $car (call $property-cell
      (struct.get $obj $b (local.get $class)) ,(clos-library-reference :slots))))
    (call $check-apply-list (local.get $slots))
    (block $found (loop $next
      ,(wat-fail-when #@(ref.is_null (local.get $slots)) :malformed-form)
      (local.set $slot (call $instance-header (call $car (local.get $slots))))
      ,(wat-fail-when #@(ref.is_null (local.get $slot)) :malformed-form)
      (call $checked-structure-slot (ref.as_non_null (local.get $slot)) (i32.const 0))
      (drop) (drop)
      (local.set $type) (br_if $found (ref.eq (local.get $name)))
      (local.set $slots (call $cdr (local.get $slots))) (br $next)))
    ;; A declared NIL type differs from a missing declaration.
    (if (ref.is_null (local.get $type))
      (then ,(wat-fail-when #@(ref.is_null (call $property-cell
        (struct.get $obj $b (local.get $slot)) ,(clos-library-reference :type))) :malformed-form)))
    ;; A positive primitive check cannot call Lisp or poll. The child's
    ;; live type still applies and the caller will resolve storage anew.
    ;; Even T needs a physical Lisp value at this boundary.
    (if (call $lisp-value-p (local.get $value))
      (then (if (call $initialization-value-proven-p (local.get $value) (local.get $type))
        (then (return)))))
    ;; A SATISFIES predicate can replace a slot's entire plist without
    ;; changing the layout. Resolve anew and check each changed type.
    (if (i32.and (local.get $checked) (ref.eq (local.get $checked-type) (local.get $type))) (then (return)))
    (call $check-type (local.get $value) (local.get $type))
    (local.set $checked-type (local.get $type))
    (local.set $checked (i32.const 1))
    (br $resolve)))

(define-runtime-function $instance-header (($object :nullable-object)) ((ref null $obj))
  (:locals ($instance (ref $obj)))
  ;; As in $tag, kind 23 needs no further representation check.
  #@(block $other (result (ref null eq))
    (local.set $instance (br_on_cast_fail $other (ref null eq) (ref $obj) (local.get $object)))
    (br_if $other (local.get $instance)
      (i32.ne ,(wat-header-kind '(local.get $instance)) (i32.const 23)))
    (return (local.get $instance)))
  #@(drop)
  #@(ref.null $obj))

(define-runtime-function $structure-slot-index
    (($descriptor (ref $objects)) ($name :nullable-object) ($hint :nullable-object) ($scan i32)) (i32)
  (:locals ($index i32))
  #@(if (ref.test (ref i31) (local.get $hint))
    (then (local.set $index (i32.add (i32.const 1) (i31.get_u (ref.cast (ref i31) (local.get $hint)))))
      (if (i32.lt_u (local.get $index) (array.len (local.get $descriptor)))
        (then (if (ref.eq (local.get $name) (array.get $objects (local.get $descriptor) (local.get $index)))
          (then (return (local.get $index))))))))
  #@(if (i32.eqz (local.get $scan)) (then (return (i32.const 0))))
  #@(return_call $dense-slot-index (local.get $descriptor) (local.get $name)))

(define-runtime-function $structure-access-resolved
    (($object :nullable-object) ($class :nullable-object) ($slot :nullable-object) ($name :nullable-object)
     ($representation :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  (:locals ($cell :nullable-object) ($instance (ref $obj)) ($actual-class :nullable-object)
           ($slot-header (ref null $obj))
           ($values (ref null $objects)) ($index i32))
  ;; A generated accessor retains its slot, but the property list can
  ;; change after installation. Even a failed :TYPE search must terminate.
  #@(if (local.get $write)
    (then
      (local.set $slot-header (call $instance-header (local.get $slot)))
      ,(wat-fail-when #@(ref.is_null (local.get $slot-header)) :malformed-form)))
  #@(if (i32.eqz (ref.test (ref null i31) (local.get $representation)))
    (then
      (if (local.get $write)
        (then (call $check-type (local.get $value)
          (call $car (call $checked-property-cell (struct.get $obj $b (local.get $slot-header))
            ,(clos-library-reference :type))))))
      (local.set $value (call $structure-sequence-element (local.get $object)
        (local.get $name)
        (local.get $value) (local.get $write)
        (i32.eq (call $id (local.get $representation)) (i32.const ,(runtime-symbol-id 'list)))))
      (call $clear-values) (return (local.get $value))))
  ;; Included structures share their inherited slots. Read the same storage
  ;; directly; writes use the child's effective slot type when it is refined.
  #@(local.set $instance (block $instance-ready (result (ref $obj))
    (br_on_non_null $instance-ready (call $instance-header (local.get $object)))
    ;; Distinguish an invalid representation from an ordinary type error.
    (drop (call $tag (local.get $object)))
    (call $type-fail (local.get $object) (local.get $class)
      (i32.const ,(runtime-error-code :expected-designator)))
    (unreachable)))
  #@(local.set $actual-class (struct.get $obj $a (local.get $instance)))
  #@(if (local.get $write)
    (then
      (if (ref.eq (local.get $actual-class) (local.get $class))
        (then (call $check-type (local.get $value) (call $car (call $checked-property-cell
          (struct.get $obj $b (local.get $slot-header)) ,(clos-library-reference :type)))))
        (else (call $check-included-structure-write (local.get $instance) (local.get $class)
          (local.get $name) (local.get $value))))
      ;; Type predicates can call Lisp. Resolve the current storage after checking.
      (local.set $values (call $dense-values (local.get $instance)))
      (if (i32.eqz (ref.is_null (local.get $values)))
        (then
          (local.set $index (call $structure-slot-index
            (ref.cast (ref $objects) (struct.get $obj $b (local.get $instance))) (local.get $name) (local.get $representation) (i32.const 1)))
          (if (local.get $index)
            (then (array.set $objects (local.get $values) (local.get $index) (call $checked-vector-value (local.get $value)))
              (call $clear-values) (return (local.get $value))))
          (drop (call $materialize-instance-slots (local.get $instance)))))
      ;; Borrowed plist storage can change during the type check. Validate
      ;; the live spine, including the cell being replaced, before storing.
      (call $forget-structure-properties (local.get $instance))
      (local.set $cell (call $checked-property-cell (struct.get $obj $b (local.get $instance)) (local.get $name)))
      ;; A BOA &AUX variable without an initializer leaves its slot unbound.
      ;; Its first assignment creates the cell, just as SLOT-VALUE does.
      (if (ref.is_null (local.get $cell))
        (then (struct.set $obj $b (local.get $instance)
          (call $cons (local.get $name) (call $cons (local.get $value) (struct.get $obj $b (local.get $instance))))))
        (else (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $value))))
      (call $clear-values)
      (return (local.get $value))))
  #@(if (i32.eqz (ref.eq (local.get $actual-class) (local.get $class)))
    (then
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $actual-class)) (i32.const 23)) :malformed-form)
      (if (i32.eqz (call $class-subclassp (local.get $actual-class) (local.get $class)))
        (then (call $type-fail (local.get $object) (local.get $class)
          (i32.const ,(runtime-error-code :expected-designator)))))
      (local.set $actual-class (struct.get $obj $a (local.get $instance)))))
  #@(local.set $values (call $dense-values (local.get $instance)))
  #@(if (ref.is_null (local.get $values))
    (then (local.set $cell (call $checked-property-cell (struct.get $obj $b (local.get $instance)) (local.get $name)))
      (if (ref.is_null (local.get $cell))
        (then (local.set $value ,(clos-library-reference '%slot-unbound-marker)))
        (else (local.set $value (call $car (local.get $cell))))))
    (else (local.set $index (call $structure-slot-index
      (ref.cast (ref $objects) (struct.get $obj $b (local.get $instance))) (local.get $name) (local.get $representation) (i32.const 1)))
      (if (local.get $index)
        (then (local.set $value (call $checked-vector-value (array.get $objects (local.get $values) (local.get $index)))))
        (else (local.set $value ,(clos-library-reference '%slot-unbound-marker))))))
  #@(if (ref.eq (local.get $value) ,(clos-library-reference '%slot-unbound-marker))
    (then (return (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'slot-unbound)))
      (call $cons (local.get $actual-class) (call $cons (local.get $object) (call $cons (local.get $name) (ref.null eq))))))))
  #@(call $clear-values)
  #@(local.get $value))

(define-runtime-function $print-structure-default (($object :nullable-object) ($stream :nullable-object)) (:nullable-object)
  (:locals ($class :nullable-object) ($slots :nullable-object) ($slot :nullable-object) ($name :nullable-object)
           ($text :nullable-object) ($value :nullable-object) ($start i32) ($left i32) ($depth i32))
  #@(local.set $depth (global.get $method-print-depth))
  #@(local.set $class (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
  #@(if (ref.is_null (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :struct-reader-constructor))))
    (then (call $require-printable-readably (local.get $object))))
  #@(local.set $slots (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :slots))))
  #@(local.set $left (call $print-limit (i32.const ,(runtime-symbol-id '*print-length*))))
  #@(local.set $start (global.get $cursor))
  (wat-string (emit-text "#S("))
  #@(call $print-symbol (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
    (call $symbol (i32.const ,(runtime-symbol-id :name))))))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $slots)))
    (call $emit-char (i32.const 32))
    (if (i32.eqz (local.get $left)) (then ,(emit-text "...") (br $done)))
    (local.set $left (i32.sub (local.get $left) (i32.const 1)))
    (local.set $slot (call $car (local.get $slots)))
    (local.set $name (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot))) ,(clos-library-reference :name))))
    (call $print-symbol (call $intern (call $symbol-name (local.get $name)) (global.get $keyword-package)))
    (call $emit-char (i32.const 32))
    (local.set $value (call $structure-access-resolved (local.get $object) (local.get $class) (local.get $slot)
      (local.get $name) (ref.null eq) (ref.null eq) (i32.const 0)))
    (if (i32.or
        (i32.eqz (ref.is_null (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*print-escape*))))))
        (i32.eqz (ref.is_null (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*print-readably*)))))))
      (then (call $print-object (local.get $value) (i32.add (local.get $depth) (i32.const 1))))
      (else (call $print-aesthetic-depth (local.get $value) (i32.add (local.get $depth) (i32.const 1)))))
    (local.set $slots (call $cdr (local.get $slots))) (br $next)))
  #@(call $emit-char (i32.const 41))
  #@(local.set $text (call $decode-text (local.get $start) (i32.sub (global.get $cursor) (local.get $start))))
  #@(global.set $cursor (local.get $start))
  #@(call $write-destination (local.get $stream) (local.get $text))
  #@(call $clear-values) #@(local.get $object))

;; The dense loop tests the incremented index, including the descriptor
;; at zero. A speculative copy must stop before the first such checkpoint.
(defun dense-copy-checkpoint-wat (index &key length)
  (let ((mask '(i32.const 255)))
    (if length
        `(i32.gt_u ,index ,mask)
        `(i32.eqz (i32.and ,index ,mask)))))

(define-runtime-function $copy-structure-instance (($object :nullable-object) ($class :nullable-object)) (:nullable-object)
  (:locals ($actual :nullable-object) ($source :nullable-object) ($anchor :nullable-object)
           ($head :nullable-object) ($tail (ref null $cons)) ($cell (ref $cons))
           ($item :nullable-object) ($count i64) ($instance (ref $obj))
           ($cells (ref null $objects)) ($copied (ref $objects)) ($i i32))
  #@(if (i32.ne (call $tag (local.get $object)) (i32.const 23))
    (then (call $type-fail (local.get $object) (local.get $class)
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(loop $resolve
    (local.set $actual (struct.get $obj $a (ref.cast (ref $obj) (local.get $object))))
    (if (i32.eqz (call $structure-class-matches (local.get $actual) (local.get $class)))
      (then (call $type-fail (local.get $object) (local.get $class)
        (i32.const ,(runtime-error-code :expected-designator)))))
    ;; Finalization can call Lisp before the actual class and its storage are copied.
    (br_if $resolve (i32.eqz (ref.eq (local.get $actual)
      (struct.get $obj $a (ref.cast (ref $obj) (local.get $object)))))))
  #@(local.set $instance (ref.cast (ref $obj) (local.get $object)))
  #@(local.set $cells (call $dense-values (local.get $instance)))
  #@(if (i32.eqz (ref.is_null (local.get $cells)))
    (then
      (local.set $copied (array.new_default $objects (array.len (local.get $cells))))
      ;; Snapshot before polling. Hooks can expose the source's backing plist
      ;; or replace its storage while the copied elements are being checked.
      (array.copy $objects $objects (local.get $copied) (i32.const 0)
        (local.get $cells) (i32.const 0) (array.len (local.get $cells)))
      (local.set $i (i32.const 1))
      (block $done (loop $next
        (br_if $done (i32.ge_u (local.get $i) (array.len (local.get $cells))))
        (drop (call $checked-vector-value (array.get $objects (local.get $copied) (local.get $i))))
        (local.set $i (i32.add (local.get $i) (i32.const 1)))
        (if ,(dense-copy-checkpoint-wat '(local.get $i)) (then (call $thread-checkpoint)))
        (br $next)))
      (call $clear-values)
      (return (call $node (i32.const 23) (i32.const 0) (local.get $actual)
        (array.get $objects (local.get $copied) (i32.const 0)) (local.get $copied)))))
  #@(local.set $source (struct.get $obj $b (local.get $instance)))
  #@(local.set $anchor (local.get $source))
  ;; Copy the live binding spine, including sparse and inherited bindings.
  ;; Keeping a cycle-detection anchor at powers of two avoids following an
  ;; unchecked second cursor after a scheduling checkpoint.
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $source)))
    ,(wat-fail-when #@(i32.eqz (ref.test (ref $cons) (local.get $source))) :malformed-form)
    (local.set $cell (ref.cast (ref $cons) (local.get $source)))
    (local.set $item (struct.get $cons $car (local.get $cell)))
    ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $item))) :malformed-form)
    (local.set $source (struct.get $cons $cdr (local.get $cell)))
    (local.set $cell (ref.cast (ref $cons) (call $cons (local.get $item) (ref.null eq))))
    (if (ref.is_null (local.get $tail))
      (then (local.set $head (local.get $cell)))
      (else (struct.set $cons $cdr (local.get $tail) (local.get $cell))))
    (local.set $tail (local.get $cell))
    ,(wat-fail-when #@(ref.eq (local.get $source) (local.get $anchor)) :malformed-form)
    (local.set $count (i64.add (local.get $count) (i64.const 1)))
    (if (i64.eqz (i64.and (local.get $count) (i64.sub (local.get $count) (i64.const 1))))
      (then (local.set $anchor (local.get $source))))
    (if (i64.eqz (i64.and (local.get $count) (i64.const 255))) (then (call $thread-checkpoint)))
    (br $next)))
  (wat-fail-when #@(i32.wrap_i64 (i64.and (local.get $count) (i64.const 1))) :malformed-form)
  #@(call $clear-values)
  #@(call $node (i32.const 23) (i32.const 0) (local.get $actual) (local.get $head) (ref.null eq)))

(define-runtime-function $structure-copy (($object :nullable-object)) (:nullable-object)
  #@(return_call $copy-structure-instance (local.get $object)
    (call $named-class ,(clos-library-reference 'structure-object))))

(define-runtime-function $structure-make
    (($class :nullable-object) ($slots :nullable-object) ($args :nullable-object)) (:nullable-object)
  ;; The general BOA binder may omit slots, even all of them, via &AUX.
  #@(return_call $structure-keywords (local.get $class) (local.get $slots) (local.get $args) (i32.const 0)
    (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq)))

(define-runtime-function $structure-keywords
    (($class :nullable-object) ($slots :nullable-object) ($args :nullable-object) ($all i32)
     ($fixed i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object))
    (:nullable-object)
  (:locals ($layout :nullable-object) ($allowed :nullable-object))
  (wat-fail-when #@(ref.is_null (call $instance-header (local.get $class))) :malformed-form)
  ;; Check the whole live class plist before any lookup can walk an
  ;; invalid tail. Successful keyword validation neither polls nor calls
  ;; Lisp and also checks both the argument and allowed-name spines.
  #@(call $checked-structure-class (local.get $class))
  #@(local.set $allowed) #@(local.set $layout)
  ;; Fixed operands are already checked and owned by this invocation.
  ;; A pair needing :ALLOW-OTHER-KEYS from its neighbor takes the full
  ;; binder, which also owns diagnostics for invalid or unknown names.
  #@(block $validated
    (if (local.get $fixed)
      (then
        (call $check-apply-list (local.get $allowed))
        (if (call $keyword-single-pair-valid-p (local.get $a) (local.get $allowed) (i32.const 0))
          (then
            (br_if $validated (i32.eq (local.get $fixed) (i32.const 2)))
            (br_if $validated (call $keyword-single-pair-valid-p (local.get $c) (local.get $allowed) (i32.const 0)))))
        (local.set $args (call $native-tail-arguments (local.get $fixed)
          (local.get $a) (local.get $b) (local.get $c) (local.get $d)))
        (local.set $fixed (i32.const 0))))
    (drop (call $check-keywords-native (local.get $args) (local.get $allowed) (i32.const 0))))
  #@(if (local.get $all) (then (local.set $slots (local.get $layout))))
  #@(return_call $structure-build (local.get $class) (local.get $slots) (local.get $args)
    (ref.null $objects) (ref.null eq) (i32.const -1) (local.get $layout)
    (local.get $fixed) (local.get $a) (local.get $b) (local.get $c) (local.get $d)))

(define-runtime-function $structure-descriptor (($class :nullable-object) ($slots :nullable-object)) ((ref $objects))
  (:locals ($layout :nullable-object) ($desc (ref null $objects)) ($count i32) ($i i32)
           ($slot :nullable-object) ($name :nullable-object) ($cell :nullable-object))
  #@(local.set $layout (local.get $slots))
  #@(if (ref.is_null (local.get $layout))
    (then (local.set $layout (call $car (call $property-cell
      (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :empty-layout))))))
  ;; Standard classes can have an identically shaped cache. The constructor
  ;; still requires a structure class on every path from its Lisp boundary.
  (wat-fail-when #@(i32.eqz (ref.eq (struct.get $obj $a (ref.cast (ref $obj) (local.get $class)))
    (call $named-class ,(clos-library-reference 'structure-class)))) :malformed-form)
  #@(local.set $desc (call $dense-descriptor (local.get $class) (local.get $layout)))
  #@(if (i32.eqz (ref.is_null (local.get $desc))) (then (return (ref.as_non_null (local.get $desc)))))
  #@(call $require-cpl-class (local.get $class))
  #@(local.set $count (call $checked-apply-count (local.get $slots)))
  (wat-fail-when #@(i32.ge_u (local.get $count) (i32.const 2147483647)) :malformed-form)
  #@(local.set $desc (array.new_default $objects (i32.add (local.get $count) (i32.const 1))))
  #@(array.set $objects (local.get $desc) (i32.const 0) (local.get $layout))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $i) (local.get $count)))
    (local.set $slot (call $car (local.get $slots)))
    ,(wat-fail-when #@(i32.ne (call $tag (local.get $slot)) (i32.const 23)) :malformed-form)
    (local.set $cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot))))
    (local.set $cell (call $checked-property-cell (local.get $cell) ,(clos-library-reference :name)))
    ,(wat-fail-when #@(ref.is_null (local.get $cell)) :malformed-form)
    (local.set $name (call $car (local.get $cell)))
    (call $require-symbol (local.get $name))
    (local.set $i (i32.add (local.get $i) (i32.const 1)))
    (array.set $objects (local.get $desc) (local.get $i) (local.get $name))
    (local.set $slots (call $cdr (local.get $slots))) (br $next)))
  (wat-fail-when #@(i32.eqz (ref.is_null (local.get $slots))) :malformed-form)
  (wat-fail-when #@(i32.eqz (call $dense-layout-names-match (ref.as_non_null (local.get $desc))
    ,(clos-library-reference :name) ,(clos-library-reference :allocation)
    ,(clos-library-reference :instance) ,(clos-library-reference :class))) :malformed-form)
  #@(return_call $publish-dense-descriptor (local.get $class) (ref.as_non_null (local.get $desc))))

;; Keep the first value cons for each key, even if its CAR is NIL. Only a
;; complete, short symbol-keyed plist can succeed here. A speculative
;; ancestry check requires both non-NIL results and must never signal.
;; Other callers restart the checked lookup at the root on a miss.
(define-runtime-function $checked-structure-properties
    (($root :nullable-object) ($first-key :nullable-object) ($second-key :nullable-object) ($probe i32))
    (:nullable-object :nullable-object)
  (:locals ($scan :nullable-object) ($link (ref $cons)) ($key (ref $obj))
           ($header (ref $obj)) ($count i32) ($first (ref null $cons)) ($second (ref null $cons)))
  #@(local.set $scan (local.get $root))
  #@(local.set $count (i32.const 32))
  #@(block $ordinary
    (block $end (result (ref null eq))
      (loop $pair
        (local.set $link (br_on_cast_fail $end (ref null eq) (ref $cons) (local.get $scan)))
        (local.set $key (br_on_cast_fail $end (ref null eq) (ref $obj)
          (struct.get $cons $car (local.get $link))))
        (br_if $ordinary (i32.ne ,(wat-header-kind '(local.get $key)) (i32.const 6)))
        (local.set $link (br_on_cast_fail $end (ref null eq) (ref $cons)
          (struct.get $cons $cdr (local.get $link))))
        ;; Most metadata values are lists or NIL. Admit both in one cast.
        (drop (block $value (result (ref null eq))
          (br_on_cast $value (ref null eq) (ref null $cons) (struct.get $cons $car (local.get $link)))
          (br_on_cast $value (ref null eq) (ref i31))
          (local.set $header (br_on_cast_fail $end (ref null eq) (ref $obj)))
          (br_if $ordinary (i32.eqz ,(wat-ordinary-header-p '(struct.get $obj $tag (local.get $header)))))
          (local.get $header)))
        (if (ref.eq (local.get $key) (local.get $first-key))
          (then (if (ref.is_null (local.get $first)) (then (local.set $first (local.get $link))))))
        (if (ref.eq (local.get $key) (local.get $second-key))
          (then (if (ref.is_null (local.get $second)) (then (local.set $second (local.get $link))))))
        (local.set $scan (struct.get $cons $cdr (local.get $link)))
        (br_if $pair (local.tee $count (i32.sub (local.get $count) (i32.const 1)))))
      (local.get $scan))
    ;; A failed key or value cast can itself leave NIL. Only SCAN,
    ;; advanced after a complete pair, proves end of the property list.
    (drop)
    (br_if $ordinary (i32.eqz (ref.is_null (local.get $scan))))
    ,@(loop for cell in '($first $second) collect
        `(if (result (ref null eq)) (ref.is_null (local.get ,cell))
           (then (ref.null eq)) (else (struct.get $cons $car (local.get ,cell)))))
    (return))
  #@(if (local.get $probe) (then (return (ref.null eq) (ref.null eq))))
  #@(call $car (call $checked-property-cell (local.get $root) (local.get $first-key)))
  #@(call $car (call $property-cell (local.get $root) (local.get $second-key))))

;; DEFSTRUCT can publish a fresh private property spine. Constructors
;; may also index borrowed lists, but those records never have an owner.
;; Collisions take the complete walk and speculative access never allocates.
(defparameter *dense-accessor-owner-count* 1024)

(defun structure-property-specs (type)
  (ecase type
    ($structure-class-index
     '((:struct-functions :list) (:struct-accessors :list) (:struct-initargs :list $allowed)
       (:struct-reader-constructor :value) (:read-only-slots :list) (:documentation :value)
       (:empty-layout :value) (:default-initargs :list) (:slots :list $slots) (:cpl :list $cpl)
       (:finalizing :null) (:name :value) (:class-metaobject :true) (:direct-superclasses :list)
       (:direct-slots :list) (:finalized :true) (:prototype :null) (:direct-default-initargs :list)))
    ($structure-slot-index-data
     '((:location :index) (:initform :value) (:initfunction :value $function)
       (:writers :list) (:readers :list) (:initargs :list $keys) (:owner :value)
       (:name :value $name) (:allocation :instance) (:type :value $type)))))

(defun structure-property-index-type (type)
  #@(type ,type (struct
    ,@(loop repeat (length (structure-property-specs type))
            append '((field (ref $cons)) (field (ref $cons)) (field (ref null eq))))
    (field $owner (mut (ref null $obj))))))

(defun structure-property-pattern (specs &optional remember)
  (loop for (key shape variable) in specs
        for value = '(struct.get $cons $car (local.get $link))
        for check = (ecase shape
                      (:list `(ref.test (ref null $cons) ,value))
                      (:null `(ref.is_null ,value))
                      (:true `(ref.eq ,value (call $symbol (i32.const 1))))
                      (:instance `(ref.eq ,value ,(clos-library-reference :instance)))
                      (:index `(ref.test (ref i31) ,value))
                      (:value `(call $lisp-value-p ,value)))
        append
        `((local.set $link (br_on_cast_fail $bad (ref null eq) (ref $cons) (local.get $scan)))
          (br_if $ordinary (i32.eqz (ref.eq ,value ,(clos-library-reference key))))
          ,@(when remember '((local.get $link)))
          (local.set $link (br_on_cast_fail $bad (ref null eq) (ref $cons)
            (struct.get $cons $cdr (local.get $link))))
          (br_if $ordinary (i32.eqz ,check))
          ;; The header tag is immutable. General and packed vectors
          ;; also require a valid mutable identity word at each read.
          ,@(when (and remember (eq shape :value))
              `((local.set $skip (i32.or (local.get $skip)
                  (i32.or (ref.test (ref $vector) ,value) (ref.test (ref $packed-vector) ,value))))))
          ,@(when remember `((local.get $link) ,value))
          ,@(when variable `((local.set ,variable ,value)))
          (local.set $scan (struct.get $cons $cdr (local.get $link))))))

(defun structure-property-bucket-wat (metadata)
  `(i32.and (i32.shr_u (struct.get $obj $tag (local.get ,metadata)) (i32.const 6))
     (i32.const ,(1- *dense-accessor-owner-count*))))

(defun structure-property-candidate-p-wat (metadata type)
  `(ref.test (ref ,type)
     (array.get $objects (global.get $structure-indices) ,(structure-property-bucket-wat metadata))))

;; Only definition mode (-2) requests new storage. Copy no more than the
;; canonical record, including the optional class prefix. The checked
;; walk below indexes the copy and publishes it only on a complete match.
(defun structure-property-root-wat (type mode)
  (let ((size (* 2 (length (structure-property-specs type)))))
    `((local.set $root (struct.get $obj $b (local.get $metadata)))
      (if (i32.eq (local.get ,mode) (i32.const -2))
        (then
          (local.set $length (call $checked-list-length (local.get $root) (i32.const 1)))
          (if (i32.or (i64.lt_s (local.get $length) (i64.const 0))
                      (i32.and (i32.wrap_i64 (local.get $length)) (i32.const 1)))
            (then ,(wat-invalid-spine '(local.get $root))))
          (br_if $ordinary (i64.gt_u (local.get $length)
            (i64.const ,(if (eq type '$structure-class-index) (+ size 2) size))))
          (local.set $root (call $copy-checked-spine (local.get $root)))
          (local.set $owner (local.get $metadata))))
      (local.set $scan (local.get $root)))))

;; For a private row only the owner and live root are needed. The values
;; themselves remain shared. Exposure clears the owner, leaving the typed
;; addresses available for independent checks of every CAR and CDR.
(defun indexed-structure-properties (type)
  (let ((specs (structure-property-specs type)))
    (flet ((field (i) `(struct.get ,type ,i (local.get $index))))
      `((local.set $bucket ,(structure-property-bucket-wat '$metadata))
        (block $ready
          (block $walk
            (local.set $entry (array.get $objects (global.get $structure-indices) (local.get $bucket)))
            (br_if $walk (i32.eqz (ref.test (ref ,type) (local.get $entry))))
            (local.set $index (ref.cast (ref ,type) (local.get $entry)))
            (br_if $walk (i32.eqz (ref.eq (local.get $scan) ,(field 0))))
            (block $checked
              (br_if $checked (ref.eq (local.get $metadata) (struct.get ,type $owner (local.get $index))))
              ,@(loop for ((key shape) . more) on specs for i from 0 by 3
                    for indicator = (field i) for cell = (field (1+ i))
                    for value = (field (+ i 2))
                    for next = (if more (field (+ i 3)) '(ref.null eq))
                    for expected = (case shape
                                     (:true '(call $symbol (i32.const 1)))
                                     (:instance (clos-library-reference :instance))
                                     (:null '(ref.null eq))
                                     (otherwise value))
                    append
                    `((br_if $walk (i32.eqz (ref.eq (struct.get $cons $car ,indicator) ,(clos-library-reference key))))
                      (br_if $walk (i32.eqz (ref.eq (struct.get $cons $cdr ,indicator) ,cell)))
                      (br_if $walk (i32.eqz (ref.eq (struct.get $cons $car ,cell) ,expected)))
                      (br_if $walk (i32.eqz (ref.eq (struct.get $cons $cdr ,cell) ,next))))))
            ,@(loop for (nil nil variable) in specs for i from 2 by 3
                    when variable collect `(local.set ,variable ,(field i)))
            (br $ready))
          ,@(structure-property-pattern specs t)
          (br_if $ordinary (i32.eqz (ref.is_null (local.get $scan))))
          (br_if $ready (local.get $skip))
          (local.set $index (struct.new ,type (local.get $owner)))
          (if (i32.eqz (ref.is_null (local.get $owner)))
            (then (struct.set $obj $b (local.get $metadata) (local.get $root))))
          (array.set $objects (global.get $structure-indices) (local.get $bucket) (local.get $index)))))))

(define-runtime-function $structure-class-data (($metadata (ref $obj)) ($mode i32))
    (:nullable-object :nullable-object :nullable-object)
  (:locals ($scan :nullable-object) ($link (ref $cons)) ($slots :nullable-object)
           ($allowed :nullable-object) ($cpl :nullable-object)
           ($bucket i32) ($entry :nullable-object) ($index (ref $structure-class-index))
           ($root :nullable-object) ($owner (ref null $obj)) ($length i64) ($skip i32))
  #@(local.set $skip (i32.gt_s (local.get $mode) (i32.const 0)))
  #@(block $ordinary
    ,@(structure-property-root-wat '$structure-class-index '$mode)
    (drop (block $bad (result (ref null eq))
      ;; ADD-DIRECT-SUBCLASS can prepend :DIRECT-SUBCLASSES.
      (local.set $link (br_on_cast_fail $bad (ref null eq) (ref $cons) (local.get $scan)))
      (if (ref.eq (struct.get $cons $car (local.get $link)) ,(clos-library-reference :direct-subclasses))
        (then ,@(structure-property-pattern '((:direct-subclasses :list)))))
      ,@(indexed-structure-properties '$structure-class-index)
      (return (local.get $slots) (local.get $allowed) (local.get $cpl)))))
  #@(ref.null eq) #@(ref.null eq) #@(ref.null eq))

(define-runtime-function $checked-structure-class (($class :nullable-object))
    (:nullable-object :nullable-object)
  (:locals ($root :nullable-object))
  ;; Both constructor entries have already checked the instance header.
  #@(local.set $root (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))))
  #@(block $ordinary
    (call $structure-class-data (ref.cast (ref $obj) (local.get $class)) (i32.const 0))
    (br_if $ordinary (ref.is_null))
    (return))
  #@(return_call $checked-structure-properties (local.get $root)
    ,(clos-library-reference :slots) ,(clos-library-reference :struct-initargs) (i32.const 0)))

(define-runtime-function $checked-structure-slot (($metadata (ref $obj)) ($keywords i32))
    (:nullable-object :nullable-object :nullable-object :nullable-object)
  (:locals ($root :nullable-object) ($scan :nullable-object) ($link (ref $cons)) ($name :nullable-object)
           ($bucket i32) ($entry :nullable-object) ($index (ref $structure-slot-index-data)) ($skip i32)
           ($type :nullable-object) ($keys :nullable-object) ($function :nullable-object)
           ($owner (ref null $obj)) ($length i64))
  #@(local.set $skip (i32.eq (local.get $keywords) (i32.const -1)))
  #@(block $ordinary
    ,@(structure-property-root-wat '$structure-slot-index-data '$keywords)
    (drop (block $bad (result (ref null eq))
      ,@(indexed-structure-properties '$structure-slot-index-data)
      (return (local.get $name) (local.get $type) (local.get $keys) (local.get $function)))))
  ;; A speculative write cannot signal. A NIL type always
  ;; rejects this probe, including when a slot is itself named NIL.
  #@(if (i32.lt_s (local.get $keywords) (i32.const 0))
    (then (return (ref.null eq) (ref.null eq) (ref.null eq) (ref.null eq))))
  #@(call $checked-structure-properties (local.get $root)
    ,(clos-library-reference :name) ,(clos-library-reference :type) (i32.const 0))
  #@(if (result (ref null eq) (ref null eq)) (local.get $keywords)
    (then (call $car (call $property-cell (local.get $root) ,(clos-library-reference :initargs)))
      (call $car (call $property-cell (local.get $root) ,(clos-library-reference :initfunction))))
    (else (ref.null eq) (ref.null eq))))

;; The Lisp caller can request a copy but supplies no facts about the
;; record. Each index covers just one physical object's own properties,
;; never the membership of a slot in a class or the contents of a CPL.
(define-runtime-function $install-structure-properties (($class :nullable-object) ($slot :nullable-object)) ()
  (:locals ($metadata (ref $obj)) ($meta :nullable-object))
  (wat-fail-when #@(ref.is_null (call $instance-header (local.get $class))) :malformed-form)
  #@(if (i32.eqz (ref.is_null (local.get $slot)))
    (then ,(wat-fail-when #@(ref.is_null (call $instance-header (local.get $slot))) :malformed-form)))
  #@(block $done
    (br_if $done (i32.eqz (ref.test (ref $class-storage) (local.get $class))))
    (local.set $metadata (ref.cast (ref $obj) (local.get $class)))
    (br_if $done (struct.get $obj $n (local.get $metadata)))
    (local.set $meta (call $named-class ,(clos-library-reference 'structure-class)))
    (br_if $done (ref.is_null (call $instance-header (local.get $meta))))
    (br_if $done (i32.eqz (ref.eq (local.get $meta) (struct.get $obj $a (local.get $metadata)))))
    (if (ref.is_null (local.get $slot))
      (then (call $structure-class-data (local.get $metadata) (i32.const -2))
        (drop) (drop) (drop) (return)))
    (br_if $done (i32.eqz (ref.test (ref $slot-storage) (local.get $slot))))
    (local.set $metadata (ref.cast (ref $obj) (local.get $slot)))
    (local.set $meta (call $named-class ,(clos-library-reference 'standard-effective-slot-definition)))
    (br_if $done (ref.is_null (call $instance-header (local.get $meta))))
    (br_if $done (i32.eqz (ref.eq (local.get $meta) (struct.get $obj $a (local.get $metadata)))))
    (call $checked-structure-slot (local.get $metadata) (i32.const -2))
    (drop) (drop) (drop) (drop)))

(define-runtime-function $forget-structure-properties (($metadata (ref $obj))) ()
  (:locals ($entry :nullable-object))
  #@(local.set $entry (array.get $objects (global.get $structure-indices)
    ,(structure-property-bucket-wat '$metadata)))
  #@(block $done
    ,@(loop for type in '($structure-class-index $structure-slot-index-data)
            for index = `(ref.cast (ref ,type) (local.get $entry))
            collect `(if (ref.test (ref ,type) (local.get $entry))
              (then
                (br_if $done (i32.eqz (ref.eq (local.get $metadata) (struct.get ,type $owner ,index))))
                (struct.set ,type $owner ,index (ref.null $obj)))))))

(define-runtime-function $clear-structure-indices () ()
  #@(array.fill $objects (global.get $structure-indices) (i32.const 0) (ref.null eq)
    (array.len (global.get $structure-indices))))

;; Inherited readers require only membership. Writers also need the
;; child's current declaration, even when the offset is unchanged. Read
;; the effective slots and finalized CPL together. No callback or service
;; can intervene between the caller's storage check and the final store.
(define-runtime-function $included-structure-access-proven-p
    (($actual :nullable-object) ($name (ref $direct-function)) ($value :nullable-object)
     ($write i32) ($size i32)) (i32)
  (:locals ($class (ref $obj)) ($owner :nullable-object) ($slots :nullable-object)
           ($cpl :nullable-object) ($cell (ref $cons)) ($slot (ref $obj))
           ($type :nullable-object) ($key :nullable-object) ($found i32))
  #@(block $miss
    (local.set $class (br_on_null $miss (call $instance-header (local.get $actual))))
    (local.set $owner (struct.get $direct-function $owner (local.get $name)))
    (br_if $miss (ref.is_null (call $instance-header (local.get $owner))))
    (call $structure-class-data (local.get $class) (i32.const 1))
    (local.set $cpl) (drop) (local.set $slots)
    (if (ref.is_null (local.get $cpl))
      (then
        (br_if $miss (local.get $write))
        (return (i32.eq (call $bounded-class-match (local.get $class) (local.get $owner)) (i32.const 1)))))
    (br_if $miss (i32.ne (call $bounded-cpl-match (local.get $class) (local.get $owner) (local.get $cpl))
      (i32.const 1)))
    (if (i32.eqz (local.get $write)) (then (return (i32.const 1))))
    ;; Reuse the short descriptor scan bound, including its layout word.
    ;; Validate the complete spine even after the first matching slot.
    (br_if $miss (i32.gt_u (local.get $size) (i32.const 33)))
    (block $done (loop $next
      (br_if $done (ref.is_null (local.get $slots)))
      (br_if $miss (i32.le_u (local.get $size) (i32.const 1)))
      (local.set $size (i32.sub (local.get $size) (i32.const 1)))
      (br_if $miss (i32.eqz (ref.test (ref $cons) (local.get $slots))))
      (local.set $cell (ref.cast (ref $cons) (local.get $slots)))
      (local.set $slot (br_on_null $miss (call $instance-header (struct.get $cons $car (local.get $cell)))))
      (if (i32.eqz (local.get $found))
        (then
          (call $checked-structure-slot (local.get $slot) (i32.const -1))
          (drop) (drop) (local.set $type) (local.set $key)
          (br_if $miss (ref.is_null (local.get $type)))
          (local.set $found (ref.eq (local.get $key) (struct.get $obj $b (local.get $name))))))
      (local.set $slots (struct.get $cons $cdr (local.get $cell))) (br $next)))
    (br_if $miss (i32.eqz (local.get $found)))
    (return_call $initialization-value-proven-p (local.get $value) (local.get $type)))
  #@(i32.const 0))

;; Fixed calls with supplied values need neither a binding bank nor an
;; APPLY frame if the whole constructor can finish without service. The
;; caller admits all four scalar operands, including the unused ones.
;; A miss leaves the original binder and all its observations intact.
(define-runtime-function $fixed-structure-constructor
    (($function (ref $direct-function)) ($count i32) ($a :nullable-object) ($b :nullable-object)
     ($c :nullable-object) ($d :nullable-object) ($units i32)) (:nullable-object)
  (:locals ($class (ref $class-storage)) ($desc (ref $objects)) ($size i32) ($boa i32)
           ($slots :nullable-object) ($allowed :nullable-object) ($layout :nullable-object)
           ($plan (ref $vector)) ($arity :nullable-object) ($defaults (ref $vector))
           ($bindings (ref null $vector)) ($binding :nullable-object) ($position i32)
           ($cells (ref $objects)) ($index i32) ($link (ref $cons)) ($slot (ref $obj))
           ($name :nullable-object) ($type :nullable-object) ($keys :nullable-object)
           ($init :nullable-object) ($value :nullable-object))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $class (br_on_cast_fail $other (ref null eq) (ref $class-storage)
        (struct.get $direct-function $owner (local.get $function))))
      ;; Inspect the cached length first. Leave likely keyword defaults
      ;; to the binder before walking any class or slot metadata.
      (local.set $desc (br_on_null $miss (struct.get $class-storage $descriptor (local.get $class))))
      (local.set $size (i32.sub (array.len (local.get $desc)) (i32.const 1)))
      (local.set $boa (i32.eq (struct.get $direct-function $mode (local.get $function)) (i32.const 20)))
      (br_if $miss (i32.gt_u (local.get $size)
        (select (i32.const 32) (i32.shr_u (local.get $count) (i32.const 1)) (local.get $boa))))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $class)) (i32.const 23)))
      (br_if $miss (struct.get $obj $n (local.get $class)))
      (br_if $miss (ref.is_null (call $instance-header (struct.get $obj $a (local.get $class)))))
      (br_if $miss (i32.eqz (ref.eq (struct.get $obj $a (local.get $class))
        (call $named-class ,(clos-library-reference 'structure-class)))))
      (call $structure-class-data (local.get $class) (i32.const 1))
      (br_if $miss (ref.is_null))
      (local.set $allowed) (local.set $slots)
      (local.set $layout (local.get $slots))
      (if (ref.is_null (local.get $layout))
        (then
          (local.set $layout (call $car (call $property-cell
            (struct.get $obj $b (local.get $class)) ,(clos-library-reference :empty-layout))))
          (br_if $miss (i32.eqz (call $header-symbol-p (local.get $layout))))
          (br_if $miss (i32.eqz (ref.is_null
            (struct.get $obj $b (ref.cast (ref $obj) (local.get $layout))))))))
      (br_if $miss (i32.eqz (ref.eq (local.get $layout)
        (array.get $objects (local.get $desc) (i32.const 0)))))
      (if (local.get $boa)
        (then
          ;; The plan and its children remain caller-owned. Require the
          ;; installed order and the actual, current vector shapes.
          (local.set $plan (br_on_cast_fail $other (ref null eq) (ref $vector)
            (struct.get $direct-function $slot (local.get $function))))
          (br_if $miss (i32.ne (call $vector-shape-length (local.get $plan)) (i32.const 3)))
          (br_if $miss (i32.eqz (ref.eq (local.get $slots) (struct.get $obj $b (local.get $function)))))
          (br_if $miss (i32.eqz (ref.eq (local.get $slots) (array.get $vector (local.get $plan) (i32.const 1)))))
          (local.set $arity (array.get $vector (local.get $plan) (i32.const 0)))
          (if (ref.test (ref $cons) (local.get $arity))
            (then
              (local.set $defaults (br_on_cast_fail $other (ref null eq) (ref $vector) (call $cdr (local.get $arity))))
              (br_if $miss (i32.gt_u (call $vector-shape-length (local.get $defaults)) (local.get $count)))
              (local.set $arity (call $car (local.get $arity)))))
          (br_if $miss (i32.eqz (ref.eq (local.get $arity) (ref.i31 (local.get $count)))))
          (local.set $bindings (br_on_cast_fail $other (ref null eq) (ref $vector)
            (array.get $vector (local.get $plan) (i32.const 2))))
          (br_if $miss (i32.ne (call $vector-shape-length (ref.as_non_null (local.get $bindings))) (local.get $size)))
          ;; With all arguments supplied the defaults loop is empty. The
          ;; short binding loop observes at index zero if it runs at all.
          (if (local.get $size) (then (local.set $units (i32.add (local.get $units) (i32.const 1))))))
        (else
          (br_if $miss (i32.lt_s (call $call-next-small-list-count (local.get $allowed)) (i32.const 0)))
          (if (local.get $count)
            (then (br_if $miss (i32.eqz (call $keyword-single-pair-valid-p
              (local.get $a) (local.get $allowed) (i32.const 0))))))
          (if (i32.eq (local.get $count) (i32.const 4))
            (then (br_if $miss (i32.eqz (call $keyword-single-pair-valid-p
              (local.get $c) (local.get $allowed) (i32.const 0))))))))
      ;; Only a fresh bank is writable here. Walk the live slot spine
      ;; through terminal NIL and verify every name in descriptor order.
      (local.set $cells (array.new_default $objects (array.len (local.get $desc))))
      (block $done (loop $next
        (br_if $done (i32.eq (local.get $index) (local.get $size)))
        (local.set $link (br_on_cast_fail $other (ref null eq) (ref $cons) (local.get $slots)))
        (local.set $slot (br_on_null $miss (call $instance-header (struct.get $cons $car (local.get $link)))))
        (local.set $slots (struct.get $cons $cdr (local.get $link)))
        (call $checked-structure-slot (local.get $slot) (i32.const -1))
        (local.set $init) (local.set $keys) (local.set $type) (local.set $name)
        (br_if $miss (ref.is_null (local.get $type)))
        (br_if $miss (i32.eqz (call $symbolp (local.get $name))))
        (block $checked
          (if (local.get $boa)
            (then
              (local.set $binding (array.get $vector (local.get $bindings) (local.get $index)))
              (local.set $value (ref.null eq))
              (if (i32.eqz (ref.is_null (local.get $binding)))
                (then
                  (local.set $position (i31.get_u (br_on_cast_fail $other (ref null eq) (ref i31) (local.get $binding))))
                  (br_if $miss (i32.ge_u (local.get $position) (local.get $count)))
                  (local.set $value (select (result (ref null eq))
                    (select (result (ref null eq)) (local.get $a) (local.get $b) (i32.eqz (local.get $position)))
                    (select (result (ref null eq)) (local.get $c) (local.get $d) (i32.eq (local.get $position) (i32.const 2)))
                    (i32.lt_u (local.get $position) (i32.const 2)))))))
            (else
              (br_if $miss (i32.lt_s (call $call-next-small-list-count (local.get $keys)) (i32.const 0)))
              (block $supplied
                (if (call $member-eq (local.get $a) (local.get $keys))
                  (then (local.set $value (local.get $b)) (br $supplied)))
                (if (i32.eq (local.get $count) (i32.const 4))
                  (then (if (call $member-eq (local.get $c) (local.get $keys))
                    (then (local.set $value (local.get $d)) (br $supplied)))))
                (br_if $miss (i32.eqz (ref.is_null (local.get $init))))
                (local.set $value ,(clos-library-reference '%slot-unbound-marker))
                (br $checked))))
          (br_if $checked (ref.eq (local.get $type) (call $symbol (i32.const 1))))
          (br_if $miss (i32.eqz (call $initialization-value-proven-p (local.get $value) (local.get $type)))))
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (br_if $miss (i32.eqz (ref.eq (local.get $name)
          (array.get $objects (local.get $desc) (local.get $index)))))
        (array.set $objects (local.get $cells) (local.get $index) (local.get $value))
        (br $next)))
      (br_if $miss (i32.eqz (ref.is_null (local.get $slots))))
      (if (local.get $units) (then ,(native-bounded-work-debit-wat '(local.get $units))))
      (call $clear-values)
      (return_call $dense-instance (local.get $class) (local.get $desc) (local.get $cells)))
    (ref.null eq)))
  #@(ref.null eq))

;; A borrowed APPLY spine may be mutated by an initializer or predicate.
;; Preserve its argument identities once, only if later slots still need
;; arguments. Up to the first such call the keyword check is current.
(defun snapshot-structure-arguments-wat ()
  (wat-fragment
    #@(if (i32.eqz (i32.or (local.get $snapshot)
                 (i32.or (ref.is_null (local.get $args)) (ref.is_null (local.get $slots)))))
      (then (local.set $args (call $copy-checked-spine (local.get $args)))
        (local.set $snapshot (i32.const 1))))))

(define-runtime-function $structure-build
    (($class :nullable-object) ($slots :nullable-object) ($args :nullable-object)
     ($prepared (ref null $objects)) ($installed-names :nullable-object) ($remaining i32)
     ($layout :nullable-object) ($fixed i32)
     ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($d :nullable-object)) (:nullable-object)
  (:locals ($scan :nullable-object) ($slot (ref null $obj)) ($type :nullable-object)
           ($name :nullable-object) ($keys :nullable-object) ($cell :nullable-object)
           ($value :nullable-object) ($function :nullable-object) ($prepared-size i32) ($snapshot i32)
           ($desc (ref null $objects)) ($cells (ref null $objects)) ($ordinal i32)
           ($bound i32) ($index i32)
           ($representation :nullable-object) ($size :nullable-object) ($markers :nullable-object)
           ($sequence :nullable-object) ($sequence-tail :nullable-object) ($location :nullable-object)
           ($kind i32) ($position i32) ($target i32) ($names (ref null $vector)))
  #@(if (i32.eqz (ref.is_null (local.get $prepared)))
    (then (local.set $prepared-size (i32.sub (array.len (local.get $prepared)) (i32.const 1)))))
  ;; A checked BOA count includes zero. A negative count asks for a fresh
  ;; spine check. Only prepared BOA arguments can have run callbacks or
  ;; serviced checkpoints since reading the layout.
  #@(if (i32.lt_s (local.get $remaining) (i32.const 0))
    (then
      (local.set $remaining (call $checked-apply-count (local.get $slots)))
      (if (i32.eqz (ref.is_null (local.get $prepared)))
        (then (call $checked-structure-class (local.get $class))
          (drop) (local.set $layout)))))
  #@(if (call $value-n (local.get $class))
    (then (local.set $representation (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
      ,(clos-library-reference :representation))))
      (call $check-structure-representation (local.get $representation))))
  #@(if (ref.is_null (local.get $representation))
    (then
      ;; Re-finalization can replace every effective descriptor, including
      ;; while evaluating a default. Keep the captured binding order and
      ;; check each value against the new descriptor for its slot name.
      (if (i32.and (i32.eqz (ref.is_null (local.get $prepared)))
                   (i32.eqz (ref.eq (local.get $slots) (local.get $layout))))
        (then
          (local.set $names (call $vector-data (local.get $installed-names)))
          ,(wat-fail-when #@(i32.ne (call $vector-length (ref.as_non_null (local.get $names)))
            (local.get $prepared-size)) :malformed-form)
          ,(wat-fail-when #@(i32.ne (call $checked-apply-count (local.get $layout))
            (local.get $prepared-size)) :malformed-form)))
      (local.set $desc (call $structure-descriptor (local.get $class) (local.get $layout)))
      ;; CELLS stays null while the private bank has the right shape and
      ;; every checked value already occupies its final position.
      (if (i32.or (ref.is_null (local.get $prepared))
            (i32.ne (i32.add (local.get $prepared-size) (i32.const 1)) (array.len (local.get $desc))))
        (then (local.set $cells (array.new $objects ,(clos-library-reference '%slot-unbound-marker)
          (array.len (local.get $desc)))))))
    (else
      ,(snapshot-structure-arguments-wat)
      (local.set $size (call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
        ,(clos-library-reference :size))))
      (if (i32.eq (call $id (local.get $representation)) (i32.const ,(runtime-symbol-id 'list)))
        (then (local.set $kind (i32.const 1))
          (local.set $sequence (call $make-list-native (local.get $size) (ref.null eq))))
        (else (local.set $kind (i32.const 2))
          (local.set $value (call $car (call $cdr (local.get $representation))))
          (local.set $sequence (call $make-array-native (local.get $size)
            (call $upgraded-array-kind (local.get $value)) (ref.null eq) (ref.null eq)
            (i32.const 0) (i32.const 0) (ref.null eq) (ref.null eq) (ref.null eq) (local.get $value)))))
      (local.set $sequence-tail (local.get $sequence))
      ;; Representation and size processing can run Lisp. Validate the new
      ;; root and keep a private paired spine across marker index conversion.
      (local.set $markers (call $car (call $checked-property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $class)))
        ,(clos-library-reference :markers))))
      ,(wat-fail-when #@(i32.and (call $checked-apply-count (local.get $markers)) (i32.const 1)) :malformed-form)
      (local.set $markers (call $copy-checked-spine (local.get $markers)))
      (block $marked (loop $mark (br_if $marked (ref.is_null (local.get $markers)))
        (drop (call $structure-sequence-element (local.get $sequence) (call $car (local.get $markers))
          (call $car (call $cdr (local.get $markers))) (i32.const 1) (i32.eq (local.get $kind) (i32.const 1))))
        (local.set $markers (call $cdr (call $cdr (local.get $markers)))) (br $mark)))))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $slots)))
    ,(wat-fail-when #@(i32.eqz (local.get $remaining)) :malformed-form)
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (local.set $slot (call $instance-header (call $car (local.get $slots))))
    (local.set $slots (call $cdr (local.get $slots)))
    ,(wat-fail-when #@(ref.is_null (local.get $slot)) :malformed-form)
    (if (i32.eqz (ref.is_null (local.get $prepared)))
      (then
        ;; A default or earlier slot type predicate can alter caller-owned metadata.
        ,(wat-fail-when #@(i32.ge_u (local.get $index) (local.get $prepared-size)) :malformed-form)))
    (call $checked-structure-slot (ref.as_non_null (local.get $slot)) (ref.is_null (local.get $prepared)))
    (local.set $function) (local.set $keys) (local.set $type) (local.set $name)
    (if (i32.eqz (ref.is_null (local.get $names)))
      (then
        ,(wat-fail-when #@(i32.eqz (ref.eq (local.get $name)
          (array.get $vector (local.get $names) (local.get $index)))) :malformed-form)
        (local.set $scan (local.get $layout))
        (local.set $position (i32.const 0))
        (block $found (loop $find
          ,(wat-fail-when #@(i32.ge_u (local.get $position) (local.get $prepared-size)) :malformed-form)
          (local.set $slot (call $instance-header (call $car (local.get $scan))))
          ,(wat-fail-when #@(ref.is_null (local.get $slot)) :malformed-form)
          ;; Use the type from the matching effective slot in the new layout.
          (call $checked-structure-slot (ref.as_non_null (local.get $slot)) (i32.const 0))
          (drop) (drop)
          (local.set $type) (br_if $found (ref.eq (local.get $name)))
          (local.set $scan (call $cdr (local.get $scan)))
          (local.set $position (i32.add (local.get $position) (i32.const 1)))
          (br $find)))))
    (local.set $bound (i32.const 1))
    (if (ref.is_null (local.get $prepared))
      (then
        (call $check-apply-list (local.get $keys))
        (block $supplied
          ;; Match in argument order, including when two aliases reach one
          ;; slot. NIL is a supplied value. Locals survive callbacks without
          ;; a snapshot, but KEYS must still be read from each live slot.
          (if (local.get $fixed)
            (then
              (if (call $member-eq (local.get $a) (local.get $keys))
                (then (local.set $value (local.get $b)) (br $supplied)))
              (if (i32.eq (local.get $fixed) (i32.const 4))
                (then (if (call $member-eq (local.get $c) (local.get $keys))
                  (then (local.set $value (local.get $d)) (br $supplied))))))
            (else
              (local.set $cell (ref.null eq))
              (if (ref.is_null (call $cdr (local.get $keys)))
                (then (if (i32.eqz (ref.is_null (local.get $keys)))
                  (then (local.set $cell (call $property-cell (local.get $args) (call $car (local.get $keys)))))))
                (else
                  (local.set $scan (local.get $args))
                  (block $found (loop $key (br_if $found (ref.is_null (local.get $scan)))
                    (if (call $member-eq (call $car (local.get $scan)) (local.get $keys))
                      (then (local.set $cell (call $cdr (local.get $scan))) (br $found)))
                    (local.set $scan (call $cdr (call $cdr (local.get $scan)))) (br $key)))))
              (if (i32.eqz (ref.is_null (local.get $cell)))
                (then (local.set $value (call $car (local.get $cell))) (br $supplied)))))
          (if (ref.is_null (local.get $function))
            (then (local.set $bound (i32.const 0))
              (local.set $value ,(clos-library-reference '%slot-unbound-marker)))
            (else ,(snapshot-structure-arguments-wat)
              (local.set $value (call $callback0 (local.get $function)))
              ;; The initializer can replace or mutate this slot's plist.
              (call $checked-structure-slot (ref.as_non_null (local.get $slot)) (i32.const 0))
              (drop) (drop) (local.set $type) (drop)))))
      (else
        (local.set $index (i32.add (local.get $index) (i32.const 1)))
        (local.set $value (array.get $objects (local.get $prepared) (local.get $index)))))
    ;; For T the dense store below already admits the value's physical shape.
    ;; Use the same positive proofs as a slot write for other dense types.
    (block $checked
      (br_if $checked (i32.eqz (local.get $bound)))
      (if (i32.eqz (local.get $kind))
        (then
          (br_if $checked (ref.eq (local.get $type) (call $symbol (i32.const 1))))
          (if (call $lisp-value-p (local.get $value))
            (then (br_if $checked (call $initialization-value-proven-p (local.get $value) (local.get $type)))))))
      ,(snapshot-structure-arguments-wat)
      (call $check-type (local.get $value) (local.get $type)))
    (if (i32.eqz (local.get $kind))
      (then
        (local.set $ordinal (i32.add (local.get $ordinal) (i32.const 1)))
        (local.set $target (local.get $ordinal))
        (block $located
          (if (i32.lt_u (local.get $target) (array.len (local.get $desc)))
            (then (br_if $located (ref.eq (local.get $name)
              (array.get $objects (local.get $desc) (local.get $target))))))
          ;; Complex BOA lambda lists may omit individual initialized positions.
          (local.set $target (call $dense-slot-index (ref.as_non_null (local.get $desc)) (local.get $name)))
          ,(wat-fail-when #@(i32.eqz (local.get $target)) :malformed-form)
          ;; On relocation copy exactly the validated prefix. Keep all later
          ;; inputs intact without repeating a predicate or initializer.
          (if (ref.is_null (local.get $cells))
            (then
              (local.set $cells (array.new $objects ,(clos-library-reference '%slot-unbound-marker)
                (array.len (local.get $desc))))
              (array.copy $objects $objects (local.get $cells) (i32.const 1)
                (local.get $prepared) (i32.const 1) (i32.sub (local.get $ordinal) (i32.const 1))))))
        (drop (call $checked-vector-value (local.get $value)))
        (if (i32.eqz (ref.is_null (local.get $cells)))
          (then (array.set $objects (local.get $cells) (local.get $target) (local.get $value)))))
      (else (if (local.get $bound)
        (then
          ;; A type predicate can run Lisp before the sequence write.
          (local.set $location (call $car (call $checked-property-cell (struct.get $obj $b (local.get $slot))
            ,(clos-library-reference :location))))
          (local.set $target (call $natural-count (local.get $location)))
          (if (i32.eq (local.get $kind) (i32.const 1))
            (then
              (block $at-slot (loop $advance
                ,(wat-fail-when #@(ref.is_null (local.get $sequence-tail)) :malformed-form)
                (br_if $at-slot (i32.ge_u (local.get $position) (local.get $target)))
                (local.set $sequence-tail (call $cdr (local.get $sequence-tail)))
                (local.set $position (i32.add (local.get $position) (i32.const 1))) (br $advance)))
              (struct.set $cons $car (ref.cast (ref $cons) (local.get $sequence-tail)) (local.get $value)))
            (else (drop (call $array-raw-element (local.get $sequence) (local.get $target) (local.get $value) (i32.const 1)))))))))
    (br $next)))
  #@(if (i32.eqz (ref.is_null (local.get $prepared)))
    (then ,(wat-fail-when #@(i32.ne (local.get $index) (local.get $prepared-size)) :malformed-form)))
  #@(call $clear-values)
  #@(if (local.get $kind) (then (return (local.get $sequence))))
  #@(if (ref.is_null (local.get $cells)) (then (local.set $cells (local.get $prepared))))
  #@(return_call $dense-instance (local.get $class) (ref.as_non_null (local.get $desc))
    (ref.as_non_null (local.get $cells))))

;; Canonical properties have a fixed key inventory. The private store is
;; never passed to CLOS slot operations or instance-layout helpers.
(define-runtime-function $store-funcallable-property
    (($state (ref $generic-state)) ($key :nullable-object) ($value :nullable-object)) ()
  (:locals ($root :nullable-object) ($cell :nullable-object) ($cursor :nullable-object)
           ($pair :nullable-object) ($remaining i32) ($cache (ref null $objects)) ($index i32))
  (wat-fail-when #@(i32.or (ref.is_null (local.get $key))
    (i32.eqz (call $symbolp (local.get $key)))) :malformed-form)
  #@(local.set $root (struct.get $obj $b (local.get $state)))
  #@(local.set $cursor (local.get $root))
  #@(local.set $remaining (i32.const 32))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $cursor)))
    (if (i32.or (i32.eqz (local.get $remaining))
          (i32.eqz (ref.test (ref $cons) (local.get $cursor))))
      (then ,(wat-fail :malformed-form)))
    (local.set $pair (call $cdr (local.get $cursor)))
    (if (i32.eqz (ref.test (ref $cons) (local.get $pair)))
      (then ,(wat-fail :malformed-form)))
    (if (ref.eq (local.get $key) (call $car (local.get $cursor)))
      (then (local.set $cell (local.get $pair))))
    (local.set $cursor (call $cdr (local.get $pair)))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (br $next)))
  #@(if (ref.is_null (local.get $cell))
    (then
      (if (i32.eqz (local.get $remaining)) (then ,(wat-fail :malformed-form)))
      (local.set $cell (call $cons (local.get $value) (local.get $root)))
      (struct.set $obj $b (local.get $state) (call $cons (local.get $key) (local.get $cell)))
      (local.set $cache (call $generic-checked-metadata-cache (local.get $state)))
      (if (i32.eqz (ref.is_null (local.get $cache)))
        (then (local.set $index (call $generic-property-index (local.get $key)))
          (if (local.get $index) (then
            (array.set $objects (local.get $cache) (local.get $index) (local.get $cell)))))))
    (else (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $value))))
  ;; Includes bare history resets and the renewal at each semantic write.
  #@(if (ref.eq (local.get $key) ,(clos-library-reference :cache-token))
    (then (call $clear-constructor-plans (struct.get $generic-state $owner (local.get $state))))))

(define-runtime-function $clear-generic-index (($state (ref $generic-state))) ()
  (:locals ($cache (ref null $objects)))
  #@(local.set $cache (call $generic-checked-metadata-cache (local.get $state)))
  #@(if (i32.eqz (ref.is_null (local.get $cache)))
    (then
      (array.set $objects (local.get $cache) (i32.const ,*generic-plan-index*) (ref.null eq))
      (call $generic-drop-bank (ref.as_non_null (local.get $cache)))
      (array.set $objects (local.get $cache) (i32.const ,*generic-history-index*) (ref.null eq)))))

(define-runtime-function $clear-funcallable-history (($state (ref $generic-state))) ()
  #@(call $clear-generic-index (local.get $state))
  (runtime-wat-forms
    (loop for key in '(:cache :applicable-cache :dispatch-profile :eql-dispatch-profile)
          collect `(call $store-funcallable-property (local.get $state)
            ,(clos-library-reference key) (ref.null eq))))
  #@(call $store-funcallable-property (local.get $state) ,(clos-library-reference :cache-token)
    (call $cons (ref.null eq) (ref.null eq))))

(define-runtime-function $put-funcallable-property
    (($state (ref $generic-state)) ($owner :nullable-object) ($key :nullable-object) ($value :nullable-object))
    (:nullable-object)
  #@(block $ordinary
    ,@(loop for key in '(:methods :lambda-list :argument-precedence-order :method-combination-name
                        :method-combination :method-class :discriminating-function)
            collect `(br_if $ordinary (ref.eq (local.get $key) ,(clos-library-reference key))))
    (if (ref.eq (local.get $key) ,(clos-library-reference :cache))
      (then (call $clear-generic-index (local.get $state))))
    (call $store-funcallable-property (local.get $state) (local.get $key) (local.get $value))
    (return (local.get $value)))
  ;; Clear the dependent history at the actual semantic write. This path
  ;; has no checkpoint, even when inserting the first cell for a property.
  #@(call $clear-funcallable-history (local.get $state))
  #@(call $store-funcallable-property (local.get $state) (local.get $key) (local.get $value))
  #@(call $clos-protocol-owner-changed (ref.cast (ref $obj) (local.get $owner)))
  #@(local.get $value))

(define-runtime-function $distinct-slot-ids
    (($ids (ref $digits)) ($start i32) ($end i32) ($bit i32)) (i32)
  (:locals ($split i32) ($index i32) ($id i32))
  ;; Partition symbol IDs one bit at a time. Neither a sparse ID nor a
  ;; very wide user-defined class requires a table indexed by symbol ID.
  #@(loop $partition
    (if (i32.le_u (i32.sub (local.get $end) (local.get $start)) (i32.const 1))
      (then (return (i32.const 1))))
    (if (i32.eqz (local.get $bit)) (then (return (i32.const 0))))
    (local.set $split (local.get $start))
    (local.set $index (local.get $start))
    (block $done (loop $next
      (br_if $done (i32.eq (local.get $index) (local.get $end)))
      (local.set $id (array.get $digits (local.get $ids) (local.get $index)))
      (if (i32.and (local.get $id) (local.get $bit))
        (then
          (array.set $digits (local.get $ids) (local.get $index)
            (array.get $digits (local.get $ids) (local.get $split)))
          (array.set $digits (local.get $ids) (local.get $split) (local.get $id))
          (local.set $split (i32.add (local.get $split) (i32.const 1)))))
      (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
    (local.set $bit (i32.shl (local.get $bit) (i32.const 1)))
    (if (i32.eqz (call $distinct-slot-ids (local.get $ids) (local.get $start) (local.get $split) (local.get $bit)))
      (then (return (i32.const 0))))
    (local.set $start (local.get $split)) (br $partition))
  #@(unreachable))

(define-runtime-function $dense-layout-names-match
    (($descriptor (ref $objects)) ($name-key :nullable-object) ($allocation-key :nullable-object)
     ($instance-symbol :nullable-object) ($class-symbol :nullable-object)) (i32)
  (:locals ($slots :nullable-object) ($slot :nullable-object) ($properties :nullable-object)
           ($key :nullable-object) ($cell :nullable-object) ($name-cell :nullable-object)
           ($name :nullable-object) ($allocation-cell :nullable-object) ($allocation :nullable-object)
           ($length i64) ($i i32) ($ids (ref $digits)) ($n i32))
  ;; Read only the historical effective slot list. Each slot's allocation
  ;; determines whether it contributes a word to the per-instance storage.
  #@(block $invalid
    (br_if $invalid (i32.eqz (array.len (local.get $descriptor))))
    (local.set $slots (array.get $objects (local.get $descriptor) (i32.const 0)))
    (local.set $i (i32.const 1))
    ;; Finalization installs a fresh uninterned token for each empty layout.
    ;; During initialization, the empty token can still be NIL.
    (if (call $symbolp (local.get $slots))
      (then
        (br_if $invalid (i32.ne (array.len (local.get $descriptor)) (local.get $i)))
        (if (ref.is_null (local.get $slots)) (then (return (i32.const 1))))
        (return (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $slots)))))))
    (local.set $length (call $checked-list-length (local.get $slots) (i32.const 1)))
    (br_if $invalid (i64.gt_u (local.get $length) (i64.const 2147483647)))
    (local.set $ids (array.new_default $digits (i32.wrap_i64 (local.get $length))))
    (block $done (loop $next
      (br_if $done (ref.is_null (local.get $slots)))
      (local.set $slot (call $car (local.get $slots)))
      (br_if $invalid (i32.ne (call $tag (local.get $slot)) (i32.const 23)))
      (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $slot))))
      (local.set $length (call $checked-list-length (local.get $properties) (i32.const 1)))
      (br_if $invalid (i32.wrap_i64 (i64.and (local.get $length) (i64.const 1))))
      ;; No callback or poll may invalidate the checked spines before use.
      ;; As with GETF, keep the first cell for each property.
      (local.set $name-cell (ref.null eq))
      (local.set $allocation-cell (ref.null eq))
      (block $read (loop $property
        (br_if $read (ref.is_null (local.get $properties)))
        (local.set $key (call $car (local.get $properties)))
        (local.set $cell (call $cdr (local.get $properties)))
        (if (i32.and (ref.is_null (local.get $name-cell)) (ref.eq (local.get $key) (local.get $name-key)))
          (then (local.set $name-cell (local.get $cell))))
        (if (i32.and (ref.is_null (local.get $allocation-cell)) (ref.eq (local.get $key) (local.get $allocation-key)))
          (then (local.set $allocation-cell (local.get $cell))))
        (local.set $properties (call $cdr (local.get $cell))) (br $property)))
      (br_if $invalid (ref.is_null (local.get $name-cell)))
      (local.set $name (call $car (local.get $name-cell)))
      (br_if $invalid (i32.eqz (call $symbolp (local.get $name))))
      (array.set $digits (local.get $ids) (local.get $n) (call $id (local.get $name)))
      (local.set $n (i32.add (local.get $n) (i32.const 1)))
      (br_if $invalid (ref.is_null (local.get $allocation-cell)))
      (local.set $allocation (call $car (local.get $allocation-cell)))
      (if (ref.eq (local.get $allocation) (local.get $instance-symbol))
        (then
          (br_if $invalid (i32.ge_u (local.get $i) (array.len (local.get $descriptor))))
          (br_if $invalid (i32.eqz (ref.eq (local.get $name)
            (array.get $objects (local.get $descriptor) (local.get $i)))))
          (local.set $i (i32.add (local.get $i) (i32.const 1))))
        (else (br_if $invalid (i32.eqz (ref.eq (local.get $allocation) (local.get $class-symbol))))))
      (local.set $slots (call $cdr (local.get $slots))) (br $next)))
    (br_if $invalid (i32.ne (array.len (local.get $descriptor)) (local.get $i)))
    (return_call $distinct-slot-ids (local.get $ids) (i32.const 0) (local.get $n) (i32.const 1)))
  #@(i32.const 0))

;; The first word of the shared descriptor identifies the historical effective
;; layout. The remaining words are the instance-allocated names in value order.
;; A class's process-local descriptor cache is independent of its own slots.
(define-runtime-function $dense-descriptor (($class :nullable-object) ($layout :nullable-object)) ((ref null $objects))
  (:locals ($cache (ref null $objects)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $class-storage) (local.get $class))))
    (local.set $cache (struct.get $class-storage $descriptor (ref.cast (ref $class-storage) (local.get $class))))
    (br_if $miss (ref.is_null (local.get $cache)))
    (br_if $miss (i32.eqz (array.len (local.get $cache))))
    (if (ref.eq (local.get $layout) (array.get $objects (local.get $cache) (i32.const 0)))
      (then (return (local.get $cache)))))
  #@(ref.null $objects))

(define-runtime-function $publish-dense-descriptor
    (($class :nullable-object) ($candidate (ref $objects))) ((ref $objects))
  (:locals ($cached (ref null $objects)) ($i i32) ($name :nullable-object))
  (wat-fail-when #@(i32.eqz (array.len (local.get $candidate))) :malformed-form)
  #@(local.set $cached (call $dense-descriptor (local.get $class) (array.get $objects (local.get $candidate) (i32.const 0))))
  #@(if (i32.eqz (ref.is_null (local.get $cached)))
    (then (if (i32.ne (array.len (local.get $candidate)) (array.len (local.get $cached)))
      (then (local.set $cached (ref.null $objects))))))
  #@(local.set $i (i32.const 1))
  #@(block $done (loop $names
    (br_if $done (i32.eq (local.get $i) (array.len (local.get $candidate))))
    (local.set $name (array.get $objects (local.get $candidate) (local.get $i)))
    (call $require-symbol (local.get $name))
    (if (i32.eqz (ref.is_null (local.get $cached)))
      (then (if (i32.eqz (ref.eq (local.get $name) (array.get $objects (local.get $cached) (local.get $i))))
        (then (local.set $cached (ref.null $objects))))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $names)))
  #@(if (i32.eqz (ref.is_null (local.get $cached))) (then (return (ref.as_non_null (local.get $cached)))))
  #@(if (ref.test (ref $class-storage) (local.get $class))
    (then (struct.set $class-storage $descriptor (ref.cast (ref $class-storage) (local.get $class)) (local.get $candidate))))
  #@(local.get $candidate))

(define-runtime-function $dense-instance
    (($class :nullable-object) ($descriptor (ref $objects)) ($values (ref $objects))) ((ref $obj))
  #@(array.set $objects (local.get $values) (i32.const 0) (local.get $descriptor))
  #@(ref.cast (ref $obj) (call $node (i32.const 23) (i32.const 0)
    (local.get $class) (local.get $descriptor) (local.get $values))))

(define-runtime-function $new-dense-instance
    (($class :nullable-object) ($descriptor (ref $objects))) ((ref $obj))
  #@(return_call $dense-instance (local.get $class) (local.get $descriptor)
    (array.new $objects ,(clos-library-reference '%slot-unbound-marker) (array.len (local.get $descriptor)))))

;; Accessors created while specializing a family of related classes can
;; collide repeatedly. Keep four identities per bucket, newest first.
(defun dense-accessor-owner-index-wat (function)
  `(i32.and (i32.shr_u (struct.get $obj $tag (local.get ,function)) (i32.const 6))
     (i32.const ,(- *dense-accessor-owner-count* 4))))

(define-runtime-function $dense-storage-values
    (($descriptor (ref $objects)) ($storage :nullable-object)) ((ref null $objects))
  (:locals ($values (ref $objects)))
  #@(block $miss
    (br_if $miss (i32.eqz (ref.test (ref $objects) (local.get $storage))))
    (local.set $values (ref.cast (ref $objects) (local.get $storage)))
    (br_if $miss (i32.eqz (array.len (local.get $values))))
    (br_if $miss (i32.ne (array.len (local.get $values)) (array.len (local.get $descriptor))))
    (br_if $miss (i32.eqz (ref.eq (array.get $objects (local.get $values) (i32.const 0))
      (local.get $descriptor))))
    (return (local.get $values)))
  #@(ref.null $objects))

(define-runtime-function $dense-values (($object (ref $obj))) ((ref null $objects))
  (:locals ($values (ref null $objects)))
  #@(if (i32.eqz (ref.test (ref $objects) (struct.get $obj $b (local.get $object))))
    (then (return (ref.null $objects))))
  #@(local.set $values (call $dense-storage-values
    (ref.cast (ref $objects) (struct.get $obj $b (local.get $object))) (struct.get $obj $c (local.get $object))))
  (wat-fail-when #@(ref.is_null (local.get $values)) :malformed-form)
  #@(local.get $values))

(define-runtime-function $dense-slot-index (($descriptor (ref $objects)) ($name :nullable-object)) (i32)
  (:locals ($index i32))
  #@(local.set $index (i32.const 1))
  #@(block $absent (loop $next
    (br_if $absent (i32.ge_u (local.get $index) (array.len (local.get $descriptor))))
    (if (ref.eq (local.get $name) (array.get $objects (local.get $descriptor) (local.get $index)))
      (then (return (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $next)))
  #@(i32.const 0))

(define-runtime-function $instance-property-value
    (($object (ref $obj)) ($name :nullable-object) ($default :nullable-object)) (:nullable-object)
  (:locals ($values (ref null $objects)) ($descriptor (ref $objects)) ($index i32))
  #@(local.set $values (call $dense-values (local.get $object)))
  #@(if (ref.is_null (local.get $values))
    (then
      (if (ref.eq (local.get $name) ,(clos-library-reference :function))
        (then (block $ordinary (return (struct.get $cons $car
          (br_on_null $ordinary (call $method-execution-cell (local.get $object))))))))
      (return_call $property-value (struct.get $obj $b (local.get $object)) (local.get $name) (local.get $default))))
  #@(local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (local.get $object))))
  #@(if (ref.eq (local.get $name) ,(clos-library-reference '%layout))
    (then (return (array.get $objects (local.get $descriptor) (i32.const 0)))))
  #@(local.set $index (call $dense-slot-index (local.get $descriptor) (local.get $name)))
  #@(if (i32.eqz (local.get $index)) (then (return (local.get $default))))
  #@(array.get $objects (local.get $values) (local.get $index)))

(define-runtime-function $materialize-instance-slots (($object (ref $obj))) (:nullable-object)
  (:locals ($values (ref null $objects)) ($descriptor (ref $objects)) ($i i32) ($plist :nullable-object)
           ($cell (ref $cons)))
  #@(call $forget-structure-properties (local.get $object))
  ;; A raw borrower can edit every link. Move the execution value into
  ;; the ordinary list before publication and abandon the separate slot.
  #@(block $ordinary
    (br_if $ordinary (i32.eqz (ref.test (ref $executable-method) (local.get $object))))
    (local.set $cell (br_on_null $ordinary (call $method-execution-cell (local.get $object))))
    (local.set $plist (call $cons ,(clos-library-reference :function)
      (call $cons (struct.get $cons $car (local.get $cell)) (struct.get $obj $b (local.get $object)))))
    (struct.set $obj $b (local.get $object) (local.get $plist))
    (struct.set $executable-method $execution (ref.cast (ref $executable-method) (local.get $object)) (ref.null eq))
    (return (local.get $plist)))
  #@(local.set $values (call $dense-values (local.get $object)))
  #@(if (ref.is_null (local.get $values)) (then (return (struct.get $obj $b (local.get $object)))))
  #@(local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (local.get $object))))
  #@(local.set $i (array.len (local.get $descriptor)))
  #@(block $done (loop $slot
    (local.set $i (i32.sub (local.get $i) (i32.const 1))) (br_if $done (i32.eqz (local.get $i)))
    (local.set $plist (call $cons (array.get $objects (local.get $descriptor) (local.get $i))
      (call $cons (array.get $objects (local.get $values) (local.get $i)) (local.get $plist))))
    (br $slot)))
  #@(local.set $plist (call $cons ,(clos-library-reference '%layout)
    (call $cons (array.get $objects (local.get $descriptor) (i32.const 0)) (local.get $plist))))
  #@(struct.set $obj $b (local.get $object) (local.get $plist))
  #@(struct.set $obj $c (local.get $object) (ref.null eq))
  #@(local.get $plist))

(define-runtime-function $class-metaobject-flag (($object :nullable-object)) (:nullable-object)
  ;; During bootstrap the class marker exists before the metaclass does.
  #@(if (i32.ne (call $tag (local.get $object)) (i32.const 23)) (then (return (ref.null eq))))
  #@(if (ref.test (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $object))))
    (then (return (ref.null eq))))
  #@(call $car (call $property-cell (struct.get $obj $b (ref.cast (ref $obj) (local.get $object)))
    ,(clos-library-reference :class-metaobject))))

(define-runtime-function $require-cpl-class (($object :nullable-object)) ()
  #@(if (ref.is_null (call $class-metaobject-flag (local.get $object)))
    (then (call $type-fail (local.get $object) ,(clos-library-reference 'class)
      (i32.const ,(runtime-error-code :expected-designator))))))

(define-runtime-function $clos-primitive (($op i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($cell :nullable-object) ($value :nullable-object)
           ($start i32) ($column i32) ($owner :nullable-object) ($dense (ref null $objects)) ($index i32))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%array-adjust-metadata)))
    (then (return_call $array-adjust-metadata-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%compound-type-metadata)))
    (then (return_call $compound-type-metadata-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%generic-dispatch-metadata)))
    (then (return_call $generic-dispatch-metadata-call (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%complex-type-metadata)))
    (then (return_call $complex-type-metadata-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%clos-initarg-metadata)))
    (then (return_call $clos-initarg-metadata-call (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%array-upgrade-metadata)))
    (then (return_call $array-upgrade-metadata-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%real-type-metadata)))
    (then (return_call $real-type-metadata-call (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%clos-method-metadata)))
    (then (return_call $clos-method-metadata-call (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%stream-sequence-metadata)))
    (then (return_call $stream-sequence-metadata-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%array-type-metadata)))
    (then (return_call $array-type-metadata-primitive (local.get $op) (local.get $args))))
  ;; Each family owns a bounded interval. Later private primitives must reach
  ;; their own dispatcher instead of being mistaken for package/JS/MOP calls.
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%package-node-ref)))
        (i32.const ,(- (clos-primitive-op '%%package-inherited-entry) (clos-primitive-op '%%package-node-ref))))
    (then (return_call $package-entry-primitive (local.get $op) (local.get $args))))
  #@(if (i32.or (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%raw-instance-access)))
                (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-raw-instance-access))))
    (then (return_call $raw-instance-access (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%invalidate-slot-access)))
    (then ,(wat-arity 0 1)
      (if (ref.is_null (local.get $args)) (then (return (global.get $slot-access-token))))
      (call $invalidate-slot-access (call $car (local.get $args)))
      (call $clear-values) (return (ref.null eq))))
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%host-kind))) (i32.const 3))
    (then ,(wat-arity 0)
      (call $clear-values)
      (if (i32.ne (local.get $op) (i32.const ,(clos-primitive-op '%%host-kind)))
        (then (return (call $bool (i32.eq (global.get $host-kind)
          (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%host-kind))))))))
      (if (i32.eq (global.get $host-kind) (i32.const 1)) (then (return ,(clos-library-reference :node))))
      (if (i32.eq (global.get $host-kind) (i32.const 2)) (then (return ,(clos-library-reference :browser))))
      (if (i32.eq (global.get $host-kind) (i32.const 3)) (then (return ,(clos-library-reference :wasi))))
      (return ,(clos-library-reference :unknown))))
  #@(if (i32.le_u (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%js-available)))
        (i32.const ,(- (clos-primitive-op (second (car (last *native-javascript-functions*))))
                      (clos-primitive-op '%%js-available))))
    (then (return_call $javascript-library-call (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%standard-class-precedence-list)))
    (then ,(wat-arity 1 1 #@(call $checked-apply-count (local.get $args)))
      (local.set $a (call $car (local.get $args)))
      (call $require-cpl-class (local.get $a))
      (local.set $a (call $clos-class-precedence-cl (local.get $a) (call $clos-method-metadata-function)))
      (call $clear-values) (return (local.get $a))))
  #@(if (i32.or
        (i32.le_u (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%standard-allocate-instance)))
          (i32.const ,(- (clos-primitive-op '%%standard-check-initargs)
                        (clos-primitive-op '%%standard-allocate-instance))))
        (i32.le_u (i32.sub (local.get $op) (i32.const ,(clos-primitive-op '%%standard-class-slots)))
          (i32.const ,(- (clos-primitive-op '%%standard-class-default-initargs)
                        (clos-primitive-op '%%standard-class-slots)))))
    (then (return_call $standard-clos-call (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%compile)))
    (then (return (call $compile-primitive (local.get $args)))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%hir-function)))
    (then (return_call $hir-load (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%hir-function-checked)))
    (then (return_call $hir-load-checked (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%debugger)))
    (then (return (call $debug-operation (local.get $args)))))
  #@(if (i32.or
      (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%class-subclass-p)))
      (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%instance-type-p))))
    (then ,(wat-arity 2)
      (local.set $a (call $car (local.get $args)))
      (local.set $b (call $car (call $cdr (local.get $args))))
      (local.set $start (if (result i32)
        (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%class-subclass-p)))
        (then (call $class-subclassp (local.get $a) (local.get $b)))
        (else (call $clos-typep (local.get $a) (local.get $b)))))
      (call $clear-values) (return (call $bool (local.get $start)))))
  ;; APPLY already owns the checkpoint, dynamic boundary and frame. No
  ;; field of the supplied builtin provides a body or lexical environment.
  #@(if (i32.lt_u (local.tee $index (i32.sub (local.get $op) (i32.const ,(length *clos-primitives*))))
                  (i32.const ,(length *dispatch-protocol-binding-names*)))
    (then
      (local.set $a (array.get $objects (global.get $standard-dispatch-programs) (local.get $index)))
      ,(wat-fail-when #@(ref.is_null (local.get $a)) :malformed-form)
      ,(if *source-bootstrap-p*
           '(return_call $apply-source (local.get $a) (local.get $args))
           (wat-fail :malformed-form))))
  #@(if (i32.ge_u (local.get $op) (i32.const ,(clos-primitive-op '%%list-copy)))
    (then (return (call $list-primitive (local.get $op) (local.get $args)))))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $b (call $car (call $cdr (local.get $args))))
  ;; The original bootstrap primitives below the list-operation interval
  ;; share its fixed worker wherever their entire call has an operand recipe.
  (wat-integer-branch '(local.get $op)
    (loop for (name) in (list-primitive-entries) for op = (clos-primitive-op name)
          when (< op (clos-primitive-op '%%list-copy)) collect op)
    (wat-fragment #@(return_call $list-primitive (local.get $op) (local.get $args))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%source-file-p)))
    (then ,(wat-arity 1)
      (return (call $bool (call $source-file-p (local.get $a))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%make-source-path)))
    (then ,(wat-arity 1)
      (return (call $node (i32.const 28) (i32.const 0) (call $string-contents (local.get $a))
        (ref.null eq) (ref.null eq)))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-named-class)))
    (then ,(wat-arity 2) (call $set-named-class (local.get $a) (local.get $b)) (return (local.get $b))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%condition-init)))
    (then ,(wat-arity 2)
      (if (i32.eq (call $tag (local.get $b)) (i32.const 7))
        (then (if (ref.eq (call $car (local.get $b)) ,(clos-library-reference '%compiled-condition-init))
          (then (return (call $car (call $cdr (call $cdr (local.get $b)))))))))
      (return (call $closure (ref.null eq) (call $cons (local.get $b) (ref.null eq))
        (call $car (struct.get $obj $c (ref.cast (ref $obj) (local.get $a))))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%default-print)))
    (then ,(wat-arity 2)
      (local.set $start (global.get $cursor))
      (local.set $column (global.get $format-column))
      (block $printed
        (if (i32.and (i32.eq (call $tag (local.get $a)) (i32.const 17))
              (ref.is_null (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*print-escape*))))))
          (then (call $require-printable-readably (local.get $a))
            (call $print-condition (local.get $a)) (br $printed)))
      (if (i32.and (i32.eqz (global.get $circle-phase))
            (i32.eqz (ref.is_null (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*print-circle*)))))))
        (then (call $circle-root (local.get $a) (i32.const 0) (i32.const 0) (i32.const 1) (local.get $b)))
        (else (call $print-default-object (local.get $a) (i32.const 0)))))
      (local.set $value (call $decode-text (local.get $start) (i32.sub (global.get $cursor) (local.get $start))))
      (global.set $cursor (local.get $start)) (global.set $format-column (local.get $column))
      (call $write-destination (local.get $b) (local.get $value)) (return (local.get $a))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%console-stream)))
    (then ,(wat-arity 0 1)
      (if (ref.is_null (local.get $args))
        (then (local.set $value (call $report-stream))
          (struct.set $obj $c (ref.cast (ref $obj) (local.get $value)) (call $symbol (i32.const 1))) (return (local.get $value))))
      (return (call $bool (call $console-stream-p (local.get $a))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%input-position)))
    (then ,(wat-arity 1)
      (return (call $int (call $value-n (call $input-stream-designator (local.get $a)))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%member)))
    (then ,(wat-arity 2)
      (block $done (loop $next (br_if $done (ref.is_null (local.get $b)))
        (if (ref.eq (local.get $a) (call $car (local.get $b))) (then (return (local.get $b))))
        (local.set $b (call $cdr (local.get $b))) (br $next))) (return (ref.null eq))))
  #@(if (i32.or (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%get))) (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%put))))
    (then
      (if (i32.eq (call $tag (local.get $a)) (i32.const 8))
        (then
          (if (i32.eq (call $value-n (local.get $a)) (i32.const 2147483645))
            (then
              (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%get)))
                (then ,(wat-arity 2) (return (call $generic-property (local.get $a) (local.get $b)))))
              (local.set $owner (local.get $a))
              (local.set $a (call $funcallable-state (local.get $a))))
            (else (local.set $a (struct.get $obj $a (ref.cast (ref $obj) (local.get $a))))))))
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $a)) (i32.const 23)) :expected-designator)
      (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%get)))
        (then ,(wat-arity 2) (return_call $instance-property-value (ref.cast (ref $obj) (local.get $a))
          (local.get $b) (ref.null eq))))
      ,(wat-arity 3)
      (local.set $value (call $car (call $cdr (call $cdr (local.get $args)))))
      (local.set $dense (call $dense-values (ref.cast (ref $obj) (local.get $a))))
      (if (i32.eqz (ref.is_null (local.get $dense)))
        (then
          (local.set $index (call $dense-slot-index
            (ref.cast (ref $objects) (struct.get $obj $b (ref.cast (ref $obj) (local.get $a)))) (local.get $b)))
          (if (local.get $index)
            (then ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $value))) :malformed-form)
              (array.set $objects (local.get $dense) (local.get $index) (local.get $value))
              (return (local.get $value))))
          (drop (call $materialize-instance-slots (ref.cast (ref $obj) (local.get $a))))))
      ;; A saved graph can contain the private state as a separate reference.
      ;; All writes, including those through an alias, use its current owner.
      (if (ref.test (ref $generic-state) (local.get $a))
        (then
          (local.set $owner (struct.get $generic-state $owner (ref.cast (ref $generic-state) (local.get $a))))
          ,(wat-fail-when #@(i32.eqz (ref.eq (local.get $a) (call $funcallable-state (local.get $owner)))) :malformed-form)))
      (if (i32.eqz (ref.is_null (local.get $owner)))
        (then (return_call $put-funcallable-property (ref.cast (ref $generic-state) (local.get $a))
          (local.get $owner) (local.get $b) (local.get $value))))
      (local.set $cell (call $method-property-cell (ref.cast (ref $obj) (local.get $a)) (local.get $b)))
      ;; Only a new or leading subclass pair is outside the indexed suffix.
      ;; Check its position even if two keys in a symbol bank now alias.
      (block $keep
        (if (i32.and (ref.test (ref $class-storage) (local.get $a))
                     (ref.eq (local.get $b) ,(clos-library-reference :direct-subclasses)))
          (then
            (br_if $keep (ref.is_null (local.get $cell)))
            (br_if $keep (ref.eq (local.get $cell)
              (call $cdr (struct.get $obj $b (ref.cast (ref $obj) (local.get $a))))))))
        (call $forget-structure-properties (ref.cast (ref $obj) (local.get $a))))
      (if (ref.eq (local.get $b) ,(clos-library-reference :lambda-list))
        (then
          (if (ref.test (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a))))
            (then (struct.set $method-initarg-profile $proof
              (ref.cast (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a))))
              (ref.null eq))))))
      (if (ref.is_null (local.get $cell))
        (then
          (struct.set $obj $b (ref.cast (ref $obj) (local.get $a))
            (call $cons (local.get $b) (call $cons (local.get $value) (struct.get $obj $b (ref.cast (ref $obj) (local.get $a)))))))
        (else (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $value))))
      (return (local.get $value))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%allocate)))
    (then ,(wat-arity 2 3)
      ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $b))) :malformed-form)
      ;; Bootstrap and ENSURE-CLASS initially allocate (:name name :class-metaobject t ...).
      ;; Other callers can pass an arbitrary spine, including an incomplete one.
      (block $ordinary-record
        (br_if $ordinary-record (i32.eqz (ref.test (ref $cons) (local.get $b))))
        (br_if $ordinary-record (i32.eqz (ref.eq (call $car (local.get $b)) ,(clos-library-reference :name))))
        (local.set $cell (call $cdr (local.get $b)))
        (br_if $ordinary-record (i32.eqz (ref.test (ref $cons) (local.get $cell))))
        (local.set $cell (call $cdr (local.get $cell)))
        (br_if $ordinary-record (i32.eqz (ref.test (ref $cons) (local.get $cell))))
        (br_if $ordinary-record (i32.eqz (ref.eq (call $car (local.get $cell)) ,(clos-library-reference :class-metaobject))))
        (br_if $ordinary-record (i32.eqz (ref.is_null (call $cdr (call $cdr (local.get $args))))))
        (return (struct.new $class-storage
          (call $allocate-object-tag (i32.const 23)) (i32.const 0) (f64.const 0)
          (ref.null $digits) (local.get $a) (local.get $b) (ref.null eq) (ref.null $objects))))
      (if (i32.and (ref.is_null (call $cdr (call $cdr (local.get $args))))
                    (ref.eq (local.get $a) (call $named-class ,(clos-library-reference 'standard-effective-slot-definition))))
        (then (return (struct.new $slot-storage
          (call $allocate-object-tag (i32.const 23)) (i32.const 0) (f64.const 0)
          (ref.null $digits) (local.get $a) (local.get $b)
          (if (result (ref null eq)) (ref.is_null (local.get $b))
            (then (call $symbol (i32.const 1))) (else (ref.null eq)))))))
      ;; A private descriptor uses N=1 while retaining a valid Lisp class.
      ;; Ordinary instances and class metaobjects keep their existing N=0.
      (return (call $node (i32.const 23)
        (i32.eqz (ref.is_null (call $car (call $cdr (call $cdr (local.get $args))))))
        (local.get $a) (local.get $b)
        (if (result (ref null eq)) (ref.is_null (local.get $b))
          (then (call $symbol (i32.const 1))) (else (ref.null eq)))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%tag)))
    (then ,(wat-arity 1) (return (call $int (call $tag (local.get $a))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%make-generic)))
    (then ,(wat-arity 1)
      ,(wat-fail-when #@(i32.ne (call $tag (local.get $a)) (i32.const 23)) :expected-designator)
      (return (call $make-funcallable (ref.cast (ref $obj) (local.get $a))))))
  (wat-fail-when #@(i32.and (i32.and (i32.ne (call $tag (local.get $a)) (i32.const 28))
                                    (i32.ne (call $tag (local.get $a)) (i32.const 29)))
    (i32.and (i32.ne (call $tag (local.get $a)) (i32.const 23))
    (i32.and (i32.ne (call $tag (local.get $a)) (i32.const 17))
             (i32.ne (call $tag (local.get $a)) (i32.const 18))))) :expected-designator)
  ;; Raw instance slots cannot expose or replace the canonical metadata spine.
  (wat-fail-when #@(ref.test (ref $generic-state) (local.get $a)) :malformed-form)
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%raw-class)))
    (then ,(wat-arity 1) (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $a))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%raw-slots)))
    (then ,(wat-arity 1)
      (if (i32.eq (call $tag (local.get $a)) (i32.const 23))
        (then (drop (call $materialize-instance-slots (ref.cast (ref $obj) (local.get $a))))))
      ;; Borrowed storage can subsequently be modified through ordinary cons
      ;; operations. Only exclusively owned storage admits fixed slot offsets.
      (if (i32.eq (call $tag (local.get $a)) (i32.const 23))
        (then
          (if (ref.test (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a))))
            (then (struct.set $method-initarg-profile $proof
              (ref.cast (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a)))) (ref.null eq)))
            (else (struct.set $obj $c (ref.cast (ref $obj) (local.get $a)) (ref.null eq))))))
      (return (struct.get $obj $b (ref.cast (ref $obj) (local.get $a))))))
  (wat-arity 2)
  (wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $b))) :malformed-form)
  #@(call $forget-structure-properties (ref.cast (ref $obj) (local.get $a)))
  #@(if (i32.eq (call $tag (local.get $a)) (i32.const 23))
    (then (if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-raw-class)))
      (then (drop (call $materialize-instance-slots (ref.cast (ref $obj) (local.get $a))))))))
  #@(if (i32.eq (call $tag (local.get $a)) (i32.const 23))
    (then
      (if (i32.and (ref.test (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a))))
            (i32.ne (local.get $op) (i32.const ,(clos-primitive-op '%%set-raw-class))))
        (then (struct.set $method-initarg-profile $proof
          (ref.cast (ref $method-initarg-profile) (struct.get $obj $c (ref.cast (ref $obj) (local.get $a)))) (ref.null eq)))
        (else (struct.set $obj $c (ref.cast (ref $obj) (local.get $a)) (ref.null eq))))))
  #@(if (i32.eq (local.get $op) (i32.const ,(clos-primitive-op '%%set-raw-class)))
    (then (struct.set $obj $a (ref.cast (ref $obj) (local.get $a)) (local.get $b)))
    (else
      (if (ref.test (ref $executable-method) (local.get $a))
        (then (struct.set $executable-method $execution (ref.cast (ref $executable-method) (local.get $a)) (ref.null eq))))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $a)) (local.get $b))))
  #@(local.get $b))

;; REQUIRE-SYMBOL checks the immutable tag and physical header for non-NIL
;; names. Read the actual ID here, after any type-name checks, even for
;; symbols loaded from the bootstrap table.
(defun checked-class-name-id-wat ()
  (wat-fragment #@(if (result i32) (ref.is_null (local.get $name))
    (then (i32.const 0))
    (else (struct.get $obj $n (ref.cast (ref $obj) (local.get $name)))))))

(define-runtime-function $named-class (($name :nullable-object)) (:nullable-object)
  #@(call $require-symbol (local.get $name))
  #@(call $symbol-index-get (global.get $class-bindings) ,(checked-class-name-id-wat)))

(define-runtime-function $set-named-class (($name :nullable-object) ($class :nullable-object)) ()
  #@(call $require-symbol (local.get $name))
  #@(if (i32.eqz (ref.is_null (local.get $class))) (then (call $check-type-name (local.get $name))))
  #@(call $symbol-index-set (global.get $class-bindings) ,(checked-class-name-id-wat) (local.get $class)))

(define-runtime-function $clos-find-class (($id i32)) (:nullable-object)
  (wat-symbol-case #@(local.get $id)
    ((number integer rational real float single-float double-float short-float long-float
      fixnum bignum ratio complex symbol package string base-string simple-string boolean
      null character keyword function cons restart)
     #@(return (ref.null eq))))
  #@(return_call $symbol-index-get (global.get $class-bindings) (local.get $id)))

(define-runtime-function $class-subclassp (($class :nullable-object) ($superclass :nullable-object)) (i32)
  (:locals ($match i32) ($cpl :nullable-object))
  #@(local.set $match (call $bounded-class-match (local.get $class) (local.get $superclass)))
  #@(if (i32.ge_s (local.get $match) (i32.const 0)) (then (return (local.get $match))))
  ;; A miss can be an unfinished class, a long list or a broken spine.
  ;; Finalization can invoke the MOP and replace the entire property list.
  (wat-fail-when #@(ref.is_null (call $instance-header (local.get $class))) :malformed-form)
  #@(if (ref.is_null (call $car (call $checked-property-cell
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :finalized))))
    (then (drop (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'finalize-inheritance)))
      (call $cons (local.get $class) (ref.null eq))))))
  #@(local.set $cpl (call $car (call $checked-property-cell
    (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))) ,(clos-library-reference :cpl))))
  #@(call $check-apply-list (local.get $cpl))
  #@(return_call $member-eq (local.get $superclass) (local.get $cpl)))

(define-runtime-function $clos-typep (($x :nullable-object) ($class :nullable-object)) (i32)
  #@(call $class-subclassp (call $dispatch-class (local.get $x)) (local.get $class)))

(define-runtime-function $read-library-byte () (i32)
  (:locals ($position i32))
  #@(local.set $position (global.get $cursor))
  (wat-fail-when #@(i32.ge_u (local.get $position) (global.get $limit)) :malformed-form)
  #@(global.set $cursor (i32.add (local.get $position) (i32.const 1)))
  #@(i32.load8_u (local.get $position)))

(define-runtime-function $read-library-code
    (($bytes (ref $bootstrap-bytes)) ($model (ref $digits)) ($context i32)
     ($range i32) ($code i32) ($input i32)) (i32 i32 i32 i32)
  (:locals ($node i32) ($index i32) ($probability i32) ($bound i32) ($bit i32)
           ($literal i32) ($shift i32) ($shared-index i32) ($shared i32) ($zeros i32))
  #@(local.set $literal (i32.ge_u (local.get $context) (i32.const ,+library-literal-context+)))
  #@(local.set $shift (select (i32.const 6) (i32.const 4)
    (i32.lt_u (local.get $context) (i32.const ,+library-token-context+))))
  #@(local.set $node (i32.const 1))
  #@(loop $bits
    (local.set $index (i32.add (i32.shl (local.get $context) (i32.const 8)) (local.get $node)))
    (local.set $probability (array.get $digits (local.get $model) (local.get $index)))
    ;; The two literal counts total at most 1550. Each step retains
    ;; 7/8 of their sum plus at most 14/8 from rounding, then adds 192.
    ;; Neither lane overflows or borrows. The shared prior stays in
    ;; [40,2003], so the remaining weight >= 498 gives either bit at
    ;; least 8/2048, enough for single-byte range normalization.
    (local.set $bound (i32.mul (i32.shr_u (local.get $range) (i32.const 11))
      (if (result i32) (local.get $literal)
        (then
          (local.set $shared-index (i32.add (i32.const ,(* 256 +library-shared-literal-context+)) (local.get $node)))
          (local.set $shared (array.get $digits (local.get $model) (local.get $shared-index)))
          (local.set $zeros (i32.and (local.get $probability) (i32.const 4095)))
          (i32.add (local.get $zeros) (i32.shr_u
            (i32.mul (local.get $shared)
              (i32.sub (i32.sub (i32.const 2048) (local.get $zeros))
                (i32.shr_u (local.get $probability) (i32.const 12))))
            (i32.const 11))))
        (else (local.get $probability)))))
    (local.set $bit (i32.ge_u (local.get $code) (local.get $bound)))
    (local.set $code (i32.sub (local.get $code)
      (select (local.get $bound) (i32.const 0) (local.get $bit))))
    (local.set $range (select (i32.sub (local.get $range) (local.get $bound))
      (local.get $bound) (local.get $bit)))
    (if (local.get $literal)
      (then
        (array.set $digits (local.get $model) (local.get $shared-index)
          (i32.add (i32.sub (local.get $shared) (i32.shr_u (local.get $shared) (i32.const 2)))
            (select (i32.const 10) (i32.const 500) (local.get $bit))))
        (array.set $digits (local.get $model) (local.get $index)
          (i32.add (i32.sub (local.get $probability)
            (i32.and (i32.shr_u (local.get $probability) (i32.const 3)) (i32.const ,+library-count-mask+)))
            (select (i32.const ,(ash +library-count-step+ 12)) (i32.const ,+library-count-step+) (local.get $bit)))))
      (else
        (array.set $digits (local.get $model) (local.get $index)
          (select
            (i32.sub (local.get $probability) (i32.shr_u (local.get $probability) (local.get $shift)))
            (i32.add (local.get $probability)
              (i32.shr_u (i32.sub (i32.const 2048) (local.get $probability)) (local.get $shift)))
            (local.get $bit)))))
    (if (i32.lt_u (local.get $range) (i32.const 16777216)) (then
      ,(wat-fail-when #@(i32.ge_u (local.get $input) (array.len (local.get $bytes))) :malformed-form)
      (local.set $code (i32.or (i32.shl (local.get $code) (i32.const 8))
        (array.get_u $bootstrap-bytes (local.get $bytes) (local.get $input))))
      (local.set $input (i32.add (local.get $input) (i32.const 1)))
      (local.set $range (i32.shl (local.get $range) (i32.const 8)))))
    (local.set $node (i32.add (i32.shl (local.get $node) (i32.const 1)) (local.get $bit)))
    (br_if $bits (i32.lt_u (local.get $node) (i32.const 256))))
  #@(i32.sub (local.get $node) (i32.const 256))
  #@(local.get $range) #@(local.get $code) #@(local.get $input))

(defun read-library-code-wat (context)
  ;; Return the byte and retain the interval and position for the next symbol.
  (wat-fragment #@(block (result i32)
    (call $read-library-code (local.get $bytes) (local.get $model) ,(wat-fragment context)
      (local.get $range) (local.get $code) (local.get $input))
    (local.set $input) (local.set $code) (local.set $range))))

(define-runtime-function $unpack-bytes
    (($bytes (ref $bootstrap-bytes)) ($length i32)) ((ref $bootstrap-names))
  (:locals ($data (ref $bootstrap-names)) ($model (ref $digits)) ($range i32) ($code i32) ($input i32)
           ($output i32) ($end i32) ($token i32) ($count i32) ($previous i32)
           ($distance i32) ($wide i32))
  ;; Reconstruct the complete checked byte stream before reading Lisp objects.
  ;; The header holds the exact 24-bit output length and a 32-bit range code.
  (wat-fail-when #@(i32.or (i32.gt_u (local.get $length) (i32.const 16777215))
    (i32.lt_u (array.len (local.get $bytes)) (i32.const 7))) :malformed-form)
  (wat-fail-when #@(i32.ne (local.get $length) (i32.or
    (i32.shl (array.get_u $bootstrap-bytes (local.get $bytes) (i32.const 0)) (i32.const 16))
    (i32.or (i32.shl (array.get_u $bootstrap-bytes (local.get $bytes) (i32.const 1)) (i32.const 8))
            (array.get_u $bootstrap-bytes (local.get $bytes) (i32.const 2))))) :malformed-form)
  #@(local.set $input (i32.const 3))
  #@(loop $header
    (local.set $code (i32.or (i32.shl (local.get $code) (i32.const 8))
      (array.get_u $bootstrap-bytes (local.get $bytes) (local.get $input))))
    (local.set $input (i32.add (local.get $input) (i32.const 1)))
    (br_if $header (i32.lt_u (local.get $input) (i32.const 7))))
  #@(local.set $range (i32.const -1))
  (wat-fail-when #@(i32.eq (local.get $code) (local.get $range)) :malformed-form)
  #@(local.set $model (array.new_default $digits (i32.const ,(library-model-size))))
  #@(array.fill $digits (local.get $model) (i32.const 0) (i32.const 1024)
    (i32.const ,(* 256 +library-literal-context+)))
  #@(local.set $data (array.new_default $bootstrap-names (local.get $length)))
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $output) (local.get $length)))
    (local.set $token ,(read-library-code-wat #@(i32.add (i32.const ,+library-token-context+)
      (i32.ge_u (local.get $token) (i32.const 64)))))
    (local.set $wide (i32.ge_u (local.get $token) (i32.const 128)))
    (local.set $count (if (result i32) (i32.lt_u (local.get $token) (i32.const 64))
      (then (i32.add (local.get $token) (i32.const 1)))
      (else (i32.sub (local.get $token) (select (i32.const 124) (i32.const 60) (local.get $wide))))))
    ,(wat-fail-when #@(i32.gt_u (local.get $count)
      (i32.sub (local.get $length) (local.get $output))) :malformed-form)
    (local.set $end (i32.add (local.get $output) (local.get $count)))
    (if (i32.lt_u (local.get $token) (i32.const 64))
      (then
        (loop $literal
          (local.set $previous ,(read-library-code-wat #@(i32.add (i32.const ,+library-literal-context+)
            (select (local.get $previous)
              (i32.add (i32.const ,+library-group-offset+) (i32.shr_u (local.get $previous) (i32.const 3)))
              (i32.lt_u (local.get $previous) (i32.const ,+library-literal-split+))))))
          (array.set $bootstrap-names (local.get $data) (local.get $output) (local.get $previous))
          (local.set $output (i32.add (local.get $output) (i32.const 1)))
          (br_if $literal (i32.lt_u (local.get $output) (local.get $end)))))
      (else
        (local.set $distance ,(read-library-code-wat #@(local.get $wide)))
        (if (local.get $wide) (then
          (local.set $distance (i32.or (local.get $distance) (i32.shl
            ,(read-library-code-wat #@(i32.const ,+library-high-distance-context+)) (i32.const 8))))))
        ,(wat-fail-when #@(i32.or (i32.eqz (local.get $distance))
          (i32.gt_u (local.get $distance) (local.get $output))) :malformed-form)
        ;; Forward byte copies intentionally expand overlapping matches.
        (loop $match
          (local.set $previous (array.get_u $bootstrap-names (local.get $data)
            (i32.sub (local.get $output) (local.get $distance))))
          (array.set $bootstrap-names (local.get $data) (local.get $output) (local.get $previous))
          (local.set $output (i32.add (local.get $output) (i32.const 1)))
          (br_if $match (i32.lt_u (local.get $output) (local.get $end))))))
    (br $next)))
  (wat-fail-when #@(i32.or (local.get $code)
    (i32.ne (local.get $input) (array.len (local.get $bytes)))) :malformed-form)
  #@(local.get $data))

(define-runtime-function $copy-to-cursor
    (($data (ref $bootstrap-names)) ($start i32) ($length i32)) ()
  (:locals ($destination i32) ($index i32))
  ;; Only the printer advances the cursor. Library readers consume from zero.
  #@(call $reserve (local.get $length))
  #@(local.set $destination (global.get $cursor))
  #@(block $done (loop $copy
    (br_if $done (i32.eq (local.get $index) (local.get $length)))
    (i32.store8 (i32.add (local.get $destination) (local.get $index))
      (array.get_u $bootstrap-names (local.get $data) (i32.add (local.get $start) (local.get $index))))
    (local.set $index (i32.add (local.get $index) (i32.const 1))) (br $copy))))

(define-runtime-function $unpack-library-bytes
    (($bytes (ref $bootstrap-bytes)) ($length i32)) ()
  #@(global.set $cursor (i32.const 0))
  #@(call $copy-to-cursor (call $unpack-bytes (local.get $bytes) (local.get $length))
    (i32.const 0) (local.get $length)))

(defun bootstrap-symbol-bank-wat (bank)
  ;; Both initialization and CORE-PRESET need the same records in slot order.
  ;; Supply the count independently of the compressed data.
  (multiple-value-bind (segment symbols bytes)
      (ecase bank
        (0 (values '$bootstrap-name-data *runtime-symbols* (bootstrap-public-symbol-bytes)))
        (1 (values '$loop-name-data *loop-library-symbols* (bootstrap-loop-symbol-bytes)))
        (2 (values '$clos-name-data *clos-library-symbols*
                   (bootstrap-private-symbol-bytes *clos-library-symbols* *clos-primitives*))))
    (values
      `(call $decode-symbol-names
         (call $unpack-bytes
           (array.new_data $bootstrap-bytes ,segment (i32.const 0)
             (i32.const ,(length (compress-runtime-library-bytes bytes))))
           (i32.const ,(length bytes)))
         (i32.const ,(length symbols)) (i32.const ,bank))
      (length bytes))))

(define-runtime-function $decode-symbol-names
    (($data (ref $bootstrap-names)) ($count i32) ($bank i32)) ((ref $bootstrap-names))
  (:locals ($records (ref $bootstrap-names)) ($size i32) ($index i32) ($pair i32)
           ($text i32) ($out i32) ($kind i32) ($previous i32) ($prefix i32) ($end i32) ($byte i32))
  ;; The entire bank is checked before it can create symbols. OUT never
  ;; exceeds TEXT, since the remaining headers precede the unread suffixes.
  #@(block $invalid
    (local.set $size (array.len (local.get $data)))
    (br_if $invalid (i32.gt_u (local.get $count) (i32.div_u (local.get $size) (i32.const 3))))
    (local.set $records (array.new_default $bootstrap-names (local.get $size)))
    (local.set $text (i32.mul (local.get $count) (i32.const 3)))
    (local.set $pair (local.get $count))
    (block $done (loop $next
      (br_if $done (i32.eq (local.get $index) (local.get $count)))
      (local.set $kind (array.get_u $bootstrap-names (local.get $data) (local.get $index)))
      (local.set $prefix (array.get_u $bootstrap-names (local.get $data) (local.get $pair)))
      (local.set $byte (array.get_u $bootstrap-names (local.get $data)
        (i32.add (local.get $pair) (i32.const 1))))
      ;; The public bank carries package and operator flags. Private banks
      ;; share the primitive ordinals but install disjoint sets of bindings.
      (if (local.get $bank)
        (then
          (br_if $invalid (i32.gt_u (local.get $kind) (i32.const ,(1+ (length *clos-primitives*)))))
          (br_if $invalid (i32.and (i32.ge_u (local.get $kind) (i32.const 2))
            (i32.ne (i32.eq (local.get $bank) (i32.const 1))
              ,(reduce (lambda (a b) `(i32.or ,a ,b)) *loop-primitives*
                 :key (lambda (symbol)
                        `(i32.eq (local.get $kind) (i32.const ,(+ 2 (position symbol *clos-primitives*))))))))))
        (else
          (br_if $invalid (i32.and (i32.gt_u (local.get $kind) (i32.const 7))
            (i32.ne (i32.and (local.get $kind) (i32.const -5)) (i32.const 11))))))
      (br_if $invalid (i32.gt_u (local.get $prefix) (local.get $previous)))
      (local.set $previous (i32.add (local.get $prefix) (local.get $byte)))
      (br_if $invalid (i32.gt_u (local.get $previous) (i32.const 255)))
      (local.set $end (i32.add (local.get $text) (local.get $byte)))
      (br_if $invalid (i32.gt_u (local.get $end) (local.get $size)))
      (array.set $bootstrap-names (local.get $records) (local.get $out) (local.get $kind))
      (array.copy $bootstrap-names $bootstrap-names
        (local.get $records) (i32.add (local.get $out) (i32.const 1))
        (local.get $data) (local.get $pair) (i32.const 2))
      (local.set $out (i32.add (local.get $out) (i32.const 3)))
      (block $copied (loop $copy
        (br_if $copied (i32.eq (local.get $text) (local.get $end)))
        (local.set $byte (array.get_u $bootstrap-names (local.get $data) (local.get $text)))
        (br_if $invalid (i32.ge_u (local.get $byte) (i32.const 128)))
        (array.set $bootstrap-names (local.get $records) (local.get $out) (local.get $byte))
        (local.set $out (i32.add (local.get $out) (i32.const 1)))
        (local.set $text (i32.add (local.get $text) (i32.const 1)))
        (br $copy)))
      (local.set $pair (i32.add (local.get $pair) (i32.const 2)))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (br $next)))
    (br_if $invalid (i32.ne (local.get $text) (local.get $size)))
    (return (local.get $records)))
  (wat-fail :malformed-form)
  #@(unreachable))

(define-runtime-function $read-library-unsigned () (i32)
  (:locals ($position i32) ($value i32) ($shift i32) ($byte i32))
  #@(local.set $position (global.get $cursor))
  #@(block $done (loop $next
    ,(wat-fail-when #@(i32.ge_u (local.get $position) (global.get $limit)) :malformed-form)
    (local.set $byte (i32.load8_u (local.get $position)))
    (local.set $position (i32.add (local.get $position) (i32.const 1)))
    ,(wat-fail-when #@(i32.and (i32.eq (local.get $shift) (i32.const 28))
      (i32.ne (i32.and (local.get $byte) (i32.const 240)) (i32.const 0))) :malformed-form)
    (local.set $value (i32.or (local.get $value)
      (i32.shl (i32.and (local.get $byte) (i32.const 127)) (local.get $shift))))
    (br_if $done (i32.eqz (i32.and (local.get $byte) (i32.const 128))))
    (local.set $shift (i32.add (local.get $shift) (i32.const 7))) (br $next)))
  #@(global.set $cursor (local.get $position))
  #@(local.get $value))

(define-runtime-function $library-slot (($slots (ref $objects)) ($index i32)) (:nullable-object)
  (wat-fail-when #@(i32.ge_u (local.get $index) (array.len (local.get $slots))) :malformed-form)
  #@(array.get $objects (local.get $slots) (local.get $index)))

(define-runtime-function $library-symbol (($code i32)) (:nullable-object)
  #@(if (result (ref null eq)) (i32.and (local.get $code) (i32.const 3221225472))
    (then (call $library-slot
      (if (result (ref $objects)) (i32.and (local.get $code) (i32.const 1073741824))
        (then (global.get $clos-library-symbols)) (else (global.get $loop-library-symbols)))
      (i32.shr_u (i32.and (local.get $code) (i32.const 1073741823)) (i32.const 3))))
    (else (call $symbol-object (i32.shr_u (local.get $code) (i32.const 3))))))

(define-runtime-function $read-library-integer () (:object)
  (:locals ($bits i64) ($shift i64) ($byte i32))
  #@(block $done (loop $next
    (local.set $byte (call $read-library-byte))
    ,(wat-fail-when #@(i32.and (i64.eq (local.get $shift) (i64.const 63))
      (i32.gt_u (local.get $byte) (i32.const 1))) :malformed-form)
    (local.set $bits (i64.or (local.get $bits)
      (i64.shl (i64.extend_i32_u (i32.and (local.get $byte) (i32.const 127))) (local.get $shift))))
    (br_if $done (i32.eqz (i32.and (local.get $byte) (i32.const 128))))
    (local.set $shift (i64.add (local.get $shift) (i64.const 7))) (br $next)))
  #@(call $int64 (i64.xor (i64.shr_u (local.get $bits) (i64.const 1))
    (i64.sub (i64.const 0) (i64.and (local.get $bits) (i64.const 1))))))

(define-runtime-function $reset-library-reader () ()
  #@(global.set $library-string-count (i32.const 0))
  #@(global.set $library-string-offsets (array.new_default $digits (i32.const 0)))
  #@(global.set $library-subform-offsets (array.new_default $digits (i32.const 0)))
  #@(global.set $library-subform-count (i32.const 0))
  #@(global.set $library-replaying (i32.const 0))
  #@(global.set $library-reference-count (i32.const 0))
  #@(global.set $library-read-budget (i32.const 0)))

(define-runtime-function $prepare-library-reader () ()
  #@(call $reset-library-reader)
  ;; Every replay is a completed raw subtree of at most 128 encoded bytes.
  ;; It cannot contain another replay or introduce string-table entries.
  ;; Completed offsets validate references without retaining decoded objects.
  (wat-fail-when #@(i32.gt_u (global.get $limit) (i32.const 16777215)) :malformed-form)
  #@(global.set $library-read-budget (i32.shl (global.get $limit) (i32.const 7))))

(define-runtime-function $read-library-string () (:object)
  (:locals ($n i32) ($i i32) ($text :object) ($byte-mode i32))
  #@(local.set $n (call $read-library-unsigned))
  #@(local.set $byte-mode (i32.lt_s (local.get $n) (i32.const 0)))
  #@(local.set $n (i32.and (local.get $n) (i32.const 2147483647)))
  (wat-fail-when #@(i32.gt_u (local.get $n) (i32.sub (global.get $limit) (global.get $cursor))) :malformed-form)
  #@(local.set $text (call $simple-string-new (local.get $n) (i32.const 0) (i32.const 0)))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $n)))
    (call $simple-string-set-code (local.get $text) (local.get $i)
      (if (result i32) (local.get $byte-mode)
        (then (call $read-library-byte)) (else (call $read-library-unsigned))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $text))

(define-runtime-function $read-library-literal () (:nullable-object)
  (:locals ($tag i32) ($n i32) ($dotted i32) ($prefix i32)
           ($position i32) ($start i32) ($strings i32) ($references i32)
           ($a :nullable-object) ($head :nullable-object) ($tail :nullable-object))
  (wat-fail-when #@(i32.eqz (global.get $library-read-budget)) :malformed-form)
  #@(global.set $library-read-budget (i32.sub (global.get $library-read-budget) (i32.const 1)))
  #@(local.set $start (global.get $cursor))
  #@(local.set $strings (global.get $library-string-count))
  #@(local.set $references (global.get $library-reference-count))
  #@(local.set $tag (call $read-library-byte))
  #@(if (i32.eqz (local.get $tag)) (then (return (ref.null eq))))
  #@(if (i32.eq (local.get $tag) (i32.const 63))
    (then
      (global.set $library-reference-count (i32.add (global.get $library-reference-count) (i32.const 1)))
      (local.set $n (call $read-library-unsigned))
      ,(wat-fail-when #@(i32.or (global.get $library-replaying)
        (i32.ge_u (local.get $n) (global.get $library-subform-count))) :malformed-form)
      ;; Re-decode instead of sharing source conses or mutable strings.
      (local.set $position (global.get $cursor))
      (global.set $cursor (array.get $digits (global.get $library-subform-offsets) (local.get $n)))
      (global.set $library-replaying (i32.const 1))
      (local.set $a (call $read-library-literal))
      (global.set $library-replaying (i32.const 0))
      (global.set $cursor (local.get $position))
      (return (local.get $a))))
  #@(if (i32.eq (local.get $tag) (i32.const 127))
    (then
      (local.set $n (call $read-library-unsigned))
      ,(wat-fail-when #@(i32.ge_u (local.get $n) (global.get $library-string-count)) :malformed-form)
      ;; Re-read the earlier bytes, rather than sharing a mutable string object.
      ;; Library evaluation starts only after this entire byte stream is read.
      (local.set $position (global.get $cursor))
      (global.set $cursor (array.get $digits (global.get $library-string-offsets) (local.get $n)))
      (local.set $a (call $read-library-string))
      (global.set $cursor (local.get $position))
      (return (local.get $a))))
  #@(if (i32.ge_u (local.get $tag) (i32.const 128))
    (then (return (call $library-symbol
      (array.get $digits (global.get $library-prefixes) (local.get $tag))))))
  #@(if (i32.lt_u (local.tee $n (i32.sub (local.get $tag) (i32.const ,+library-clos-first-tag+)))
                  (i32.const ,+library-clos-tag-count+))
    (then (return_call $library-slot (global.get $clos-library-symbols)
      (i32.or (i32.shl (local.get $n) (i32.const 8)) (call $read-library-byte)))))
  #@(if (i32.eq (local.get $tag) (i32.const 1))
    (then (return (call $read-library-integer))))
  #@(if (i32.or (i32.eq (local.get $tag) (i32.const 3)) (i32.eq (local.get $tag) (i32.const 4)))
    (then (local.set $n (global.get $cursor)) (drop (call $read32)) (drop (call $read32))
      (return (call $float (local.get $tag) (f64.load (local.get $n))))))
  #@(if (i32.eq (local.get $tag) (i32.const 16))
    (then (return (call $node (i32.const 16) (call $read-library-unsigned) (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(if (i32.eq (local.get $tag) (i32.const 6)) (then (return (call $symbol-object (call $read-library-unsigned)))))
  #@(if (i32.eq (local.get $tag) (i32.const 24))
    (then (return_call $library-slot (global.get $clos-library-symbols) (call $read-library-unsigned))))
  #@(if (i32.eq (local.get $tag) (i32.const 25))
    (then (return_call $library-slot (global.get $loop-library-symbols) (call $read-library-unsigned))))
  #@(if (i32.or (i32.lt_u (local.get $tag) (i32.const 32)) (i32.ge_u (local.get $tag) (i32.const 64)))
    (then (local.set $prefix (array.get $digits (global.get $library-prefixes)
      (local.get $tag)))))
  ;; Zero-length entries use the remaining bits for a ZigZag integer plus one.
  #@(if (i32.and (i32.ne (local.get $prefix) (i32.const 0))
                (i32.eqz (i32.and (local.get $prefix) (i32.const 7))))
    (then
      (local.set $n (i32.sub (i32.shr_u (local.get $prefix) (i32.const 3)) (i32.const 1)))
      (return (call $int (i32.xor (i32.shr_u (local.get $n) (i32.const 1))
        (i32.sub (i32.const 0) (i32.and (local.get $n) (i32.const 1))))))))
  #@(if (i32.or (local.get $prefix)
        (i32.or (i32.eq (local.get $tag) (i32.const 7))
                (i32.ge_u (local.get $tag) (i32.const 32))))
    (then
      (if (local.get $prefix)
        (then
          (local.set $a (call $library-symbol (local.get $prefix)))
          (local.set $head (call $cons
            (local.get $a) (ref.null eq)))
          (local.set $tail (local.get $head))
          (local.set $n (i32.sub (i32.and (local.get $prefix) (i32.const 7)) (i32.const 1))))
        (else
          (if (i32.eq (local.get $tag) (i32.const 7))
            (then (local.set $n (call $read-library-unsigned))
              (local.set $dotted (i32.and (local.get $n) (i32.const 1)))
              (local.set $n (i32.shr_u (local.get $n) (i32.const 1)))
              ,(wat-fail-when #@(i32.and (local.get $dotted) (i32.eqz (local.get $n))) :malformed-form))
            (else (local.set $n (i32.sub (local.get $tag) (i32.const 31)))))))
      ;; Host character repertoires can produce very long bootstrap lists.
      ;; Recurse only into CARs, keeping the list spine off the WASM stack.
      (block $elements (br_if $elements (i32.eqz (local.get $n))) (loop $list
        (local.set $a (call $cons (call $read-library-literal) (ref.null eq)))
        (if (ref.is_null (local.get $head)) (then (local.set $head (local.get $a)))
          (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (local.get $a))))
        (local.set $tail (local.get $a))
        (local.set $n (i32.sub (local.get $n) (i32.const 1)))
        (br_if $list (local.get $n))))
      (if (local.get $dotted)
        (then (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $tail)) (call $read-library-literal))))
      (if (i32.and (i32.eqz (global.get $library-replaying))
            (i32.and (i32.eq (local.get $strings) (global.get $library-string-count))
              (i32.and (i32.eq (local.get $references) (global.get $library-reference-count))
                (i32.and (i32.le_u (i32.sub (global.get $cursor) (local.get $start)) (i32.const 128))
                  (i32.gt_u (i32.sub (global.get $cursor) (local.get $start))
                    (i32.add (i32.const 1) (call $fasl-uleb-size (global.get $library-subform-count))))))))
        (then
          (if (i32.eq (global.get $library-subform-count) (array.len (global.get $library-subform-offsets)))
            (then (global.set $library-subform-offsets (call $grow-reader-buffer (global.get $library-subform-offsets)))))
          (array.set $digits (global.get $library-subform-offsets) (global.get $library-subform-count) (local.get $start))
          (global.set $library-subform-count (i32.add (global.get $library-subform-count) (i32.const 1)))))
      (return (local.get $head))))
  #@(if (i32.eq (global.get $library-string-count) (array.len (global.get $library-string-offsets)))
    (then
      (global.set $library-string-offsets (call $grow-reader-buffer (global.get $library-string-offsets)))))
  #@(array.set $digits (global.get $library-string-offsets) (global.get $library-string-count) (global.get $cursor))
  #@(global.set $library-string-count (i32.add (global.get $library-string-count) (i32.const 1)))
  #@(return_call $read-library-string))

(define-runtime-function $initialize-clos-symbols () ()
  (:locals ($names (ref $bootstrap-names)))
  #@(if (array.len (global.get $clos-library-symbols)) (then (return)))
  #@(local.set $names ,(bootstrap-symbol-bank-wat 2))
  #@(data.drop $clos-name-data)
  #@(global.set $clos-library-symbols (call $bootstrap-private-symbols
    (local.get $names) (i32.const ,(length *clos-library-symbols*)))))

(define-runtime-function $initialize-standard-dispatch () ()
  (:locals ($index i32) ($program :nullable-object) ($cursor i32) ($limit i32) ($saved (ref $bootstrap-names)))
  ;; Decode only at startup or when a validated core replaces the symbol
  ;; roots. This segment survives every save. The closures are never roots.
  #@(local.set $cursor (global.get $cursor))
  #@(local.set $limit (global.get $limit))
  #@(global.set $limit (i32.const ,(length *standard-dispatch-bytes*)))
  ;; A direct core reinstallation may still have live request bytes.
  #@(global.set $cursor (i32.const 0))
  #@(call $reserve (global.get $limit))
  #@(local.set $saved (array.new_default $bootstrap-names (global.get $limit)))
  #@(loop $save
    (array.set $bootstrap-names (local.get $saved) (local.get $index) (i32.load8_u (local.get $index)))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (br_if $save (i32.lt_u (local.get $index) (global.get $limit))))
  #@(local.set $index (i32.const 0))
  #@(call $unpack-library-bytes
    (array.new_data $bootstrap-bytes $standard-dispatch-data (i32.const 0)
      (i32.const ,(length *packed-standard-dispatch*)))
    (global.get $limit))
  #@(call $prepare-library-reader)
  #@(loop $next
    (local.set $program (call $read-library-literal))
    (array.set $objects (global.get $standard-dispatch-programs) (local.get $index)
      (call $node (i32.const 8) (i32.const 0)
        (call $car (local.get $program)) (call $cdr (local.get $program)) (ref.null eq)))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (br_if $next (i32.lt_u (local.get $index) (i32.const ,(length *dispatch-protocol-binding-names*)))))
  (wat-fail-when #@(i32.ne (global.get $cursor) (global.get $limit)) :malformed-form)
  #@(call $reset-library-reader)
  #@(global.set $cursor (i32.const 0))
  #@(call $copy-to-cursor (local.get $saved) (i32.const 0) (global.get $limit))
  #@(global.set $cursor (local.get $cursor))
  #@(global.set $limit (local.get $limit)))

;; Templates contain negative indices for slots and nonnegative constants
;; emitted by the ordinary target normalization. They never contain source
;; operands, so recursion is bounded by the builder's lambda-list shape.
(define-runtime-function $library-lambda-form
    (($template :nullable-object) ($slots (ref $objects))) (:nullable-object)
  (:locals ($index i32))
  #@(if (ref.test (ref $cons) (local.get $template))
    (then (return (call $cons
      (call $library-lambda-form (call $car (local.get $template)) (local.get $slots))
      (call $library-lambda-form (call $cdr (local.get $template)) (local.get $slots))))))
  #@(if (ref.test (ref i31) (local.get $template))
    (then
      (local.set $index (i31.get_s (ref.cast (ref i31) (local.get $template))))
      (if (i32.lt_s (local.get $index) (i32.const 0))
        (then (return (call $library-slot (local.get $slots)
          (i32.xor (local.get $index) (i32.const -1))))))))
  #@(local.get $template))

(define-runtime-function $bootstrap-defun (($form :nullable-object) ($templates :nullable-object)) ()
  (:locals ($name :nullable-object) ($index :nullable-object) ($doc :nullable-object)
           ($template :nullable-object) ($actions :nullable-object) ($action :nullable-object)
           ($slots (ref $objects)) ($i i32) ($parts :nullable-object) ($env :nullable-object))
  #@(local.set $name (call $car (local.get $form)))
  #@(local.set $form (call $cdr (local.get $form)))
  #@(local.set $index (call $car (local.get $form)))
  #@(local.set $form (call $cdr (local.get $form)))
  #@(local.set $doc (call $car (local.get $form)))
  #@(local.set $form (call $cdr (local.get $form)))
  #@(local.set $template (call $car (call $nthcdr-native (local.get $index) (local.get $templates))))
  (wat-fail-when #@(ref.is_null (local.get $template)) :malformed-form)
  #@(local.set $actions (call $car (local.get $template)))
  #@(local.set $slots (array.new_default $objects
    (i32.add (call $checked-apply-count (local.get $form)) (call $checked-apply-count (local.get $actions)))))
  (wat-list-loop ($form)
    #@(array.set $objects (local.get $slots) (local.get $i) (call $car (local.get $form)))
    #@(local.set $i (i32.add (local.get $i) (i32.const 1))))
  (wat-list-loop ($actions)
    #@(local.set $action (call $car (local.get $actions)))
    #@(array.set $objects (local.get $slots) (local.get $i)
      (if (result (ref null eq)) (ref.is_null (local.get $action))
        (then (call $new-symbol ,(wat-text-literal "G") (ref.null eq)))
        (else (call $intern
          (call $symbol-name (call $library-slot (local.get $slots) (call $natural-count (local.get $action))))
          (global.get $keyword-package)))))
    #@(local.set $i (i32.add (local.get $i) (i32.const 1))))
  #@(local.set $parts (call $library-lambda-form (call $cdr (local.get $template)) (local.get $slots)))
  #@(local.set $env (call $cons (call $node (i32.const 9) (i32.const -1)
    (local.get $doc) (ref.null eq) (call $car (local.get $parts))) (call $source-default-environment (ref.null eq))))
  #@(local.set $parts (call $cdr (local.get $parts)))
  #@(drop (call $set-fdefinition (local.get $name)
    (call $closure (call $car (local.get $parts)) (call $cdr (local.get $parts)) (local.get $env)))))

(define-runtime-function $initialize-clos () ()
  (:locals ($forms :nullable-object) ($scan :nullable-object) ($templates :nullable-object) ($form :nullable-object))
  #@(call $initialize-clos-symbols)
  #@(call $initialize-standard-dispatch)
  ;; %PROMOTE captures the ordinary binding before installing each GF.
  (runtime-wat-forms
    (loop for name in *dispatch-protocol-binding-names* collect
      `(drop (call $set-fdefinition ,(clos-library-reference name)
        (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (standard-dispatch-operation name)))
          (ref.null eq) (ref.null eq) (ref.null eq))))))
  #@(call $reset-library-reader)
  #@(global.set $cursor (i32.const 0))
  #@(global.set $limit (i32.const ,(length *clos-library-bytes*)))
  #@(call $unpack-library-bytes
    (array.new_data $bootstrap-bytes $cold-library-data (i32.const ,(1+ (length *packed-loop-library*)))
      (i32.const ,(length *packed-clos-library*)))
    (global.get $limit))
  #@(call $prepare-library-reader)
  ;; Decode before evaluating: library forms may use the printer's scratch memory.
  #@(block $done (loop $next
    (br_if $done (i32.ge_u (global.get $cursor) (global.get $limit)))
    (local.set $forms (call $cons (call $read-library-literal) (local.get $forms))) (br $next)))
  #@(call $reset-library-reader)
  #@(local.set $scan (call $reverse-onto (local.get $forms) (ref.null eq) (i32.const 0)))
  #@(local.set $templates (call $car (local.get $scan)))
  #@(local.set $scan (call $cdr (local.get $scan)))
  (wat-list-loop ($scan)
    #@(local.set $form (call $car (local.get $scan)))
    #@(if (if (result i32) (i32.eq (call $operator (local.get $form)) (i32.const ,(runtime-symbol-id 'defun)))
            (then (ref.test (ref i31) (call $car (call $cdr (call $cdr (local.get $form))))))
            (else (i32.const 0)))
      (then (call $bootstrap-defun (call $cdr (local.get $form)) (local.get $templates)))
      (else (drop (call $evaluate-in-environment (local.get $form) (ref.null eq))))))
  #@(global.set $debug-ready (i32.const 1))
  #@(drop (call $set-symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*gensym-counter*)))
    (call $int (i32.const 0))))
  #@(call $clear-values))

(define-runtime-section clos-runtime-wat ()
  #@(data $standard-dispatch-data ,(runtime-library-data *packed-standard-dispatch*))
  #@(global $standard-dispatch-programs (ref $objects)
    (array.new_default $objects (i32.const ,(length *dispatch-protocol-binding-names*))))
  ($initialize-standard-dispatch)
  #@(global $library-string-offsets (mut (ref $digits)) (array.new_default $digits (i32.const 0)))
  #@(global $library-string-count (mut i32) (i32.const 0))
  #@(global $library-subform-offsets (mut (ref $digits)) (array.new_default $digits (i32.const 0)))
  #@(global $library-subform-count (mut i32) (i32.const 0))
  #@(global $library-replaying (mut i32) (i32.const 0))
  #@(global $library-reference-count (mut i32) (i32.const 0))
  #@(global $library-read-budget (mut i32) (i32.const 0))
  #@(data $clos-name-data ,(runtime-library-data (compress-runtime-library-bytes
    (bootstrap-private-symbol-bytes *clos-library-symbols* *clos-primitives*))))
  (runtime-word-table '$library-prefixes
    (append (loop for tag below 128
                  for entry = (assoc tag *runtime-library-prefixes*)
                  collect (runtime-library-prefix-value entry))
            (loop for index below 128 for entry = (nth index *runtime-library-symbol-codes*)
                  collect (runtime-library-prefix-value (and entry (cons 0 entry))))))
  #@(global $class-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  #@(global $clos-library-symbols (mut (ref $objects)) (array.new_default $objects (i32.const 0)))
  ;; A final subtype excludes objects with a second use for B. It confers
  ;; no ownership and serializes as its ordinary OBJ representation.
  #@(type $slot-storage (sub final $obj (struct
    (field $tag i32) (field $n (mut i32)) (field $f f64) (field $digits (ref null $digits))
    (field $a (mut (ref null eq))) (field $b (mut (ref null eq))) (field $c (mut (ref null eq))))))
  (structure-property-index-type '$structure-class-index)
  (structure-property-index-type '$structure-slot-index-data)
  #@(global $structure-indices (ref $objects)
    (array.new_default $objects (i32.const ,*dense-accessor-owner-count*)))
  ($direct-function) ($direct-function-call) ($method-property-read) ($boa-binding-position) ($boa-plan-data) ($boa-constructor-call)
  ($structure-sequence-element) ($check-structure-representation) ($typed-predicate-metadata) ($typed-structure-p)
  ($typed-structure-marker-p) ($structure-class-matches) ($structure-predicate-call)
  ($bounded-cpl-match) ($structure-class-data) ($included-structure-access-proven-p) ($fixed-structure-constructor)
  ($install-structure-properties) ($forget-structure-properties) ($clear-structure-indices)
  ($structure-access-metadata) ($check-included-structure-write) ($structure-accessor-call) ($instance-header) ($structure-slot-index) ($structure-access-resolved) ($structure-access) ($print-structure-default) ($copy-structure-instance) ($structure-copy) ($structure-make) ($structure-keywords) ($structure-descriptor) ($checked-structure-properties) ($checked-structure-class) ($checked-structure-slot) ($structure-build)
  ($distinct-slot-ids) ($dense-layout-names-match) ($dense-descriptor) ($publish-dense-descriptor) ($dense-instance) ($new-dense-instance) ($dense-storage-values) ($dense-values) ($dense-slot-index)
  ($instance-property-value) ($materialize-instance-slots)
  ($put-funcallable-property) ($store-funcallable-property) ($clear-generic-index) ($clear-funcallable-history)
  ($named-class) ($set-named-class) ($class-metaobject-flag) ($require-cpl-class) ($clos-primitive) ($clos-find-class) ($class-subclassp) ($clos-typep)
  ($read-library-byte) ($read-library-code) ($unpack-bytes) ($copy-to-cursor) ($unpack-library-bytes) ($read-library-unsigned) ($read-library-integer) ($reset-library-reader) ($prepare-library-reader) ($read-library-string)
  ($library-slot) ($library-symbol) ($read-library-literal) ($decode-symbol-names) ($initialize-clos-symbols)
  ($library-lambda-form) ($bootstrap-defun) ($initialize-clos))
