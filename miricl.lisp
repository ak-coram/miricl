;;;; Host bootstrap: object transport, resource lifetime, and a terminal REPL.
(in-package #:miricl)

(define-condition interpreter-error (error)
  ((code :initarg :code :reader interpreter-error-code)
   (message :initarg :message :reader interpreter-error-message)
   (diagnostic :initarg :diagnostic :initform nil :reader interpreter-error-diagnostic)
   (backtrace :initarg :backtrace :initform "" :reader interpreter-error-backtrace))
  (:report (lambda (condition stream)
             (write-string (interpreter-error-message condition) stream)
             (unless (equal "" (interpreter-error-backtrace condition))
               (terpri stream)
               (write-string (interpreter-error-backtrace condition) stream)))))

(define-condition interpreter-package-error (interpreter-error) ())
(define-condition interpreter-unbound-variable (interpreter-error unbound-variable) ())
(define-condition interpreter-quit (error)
  ((status :initarg :status :reader interpreter-quit-status))
  (:report (lambda (condition stream)
             (format stream "Guest requested exit with status ~D." (interpreter-quit-status condition)))))
(define-condition interpreter-warning (warning)
  ((message :initarg :message :reader interpreter-warning-message)
   (diagnostic :initarg :diagnostic :initform nil :reader interpreter-warning-diagnostic))
  (:report (lambda (condition stream) (write-string (interpreter-warning-message condition) stream))))

(defstruct (guest-function (:constructor %guest-function (owner id))) owner id)
(defmethod print-object ((object guest-function) stream)
  (print-unreadable-object (object stream :type t :identity t)))

(defstruct (guest-instance (:constructor %guest-instance (owner id))) owner id)
(defstruct (guest-opaque-object (:constructor %guest-opaque-object (owner id tag))) owner id tag)

(defstruct (guest-condition (:constructor %guest-condition (owner id))) owner id)
(defstruct (guest-restart (:constructor %guest-restart (owner id))) owner id)

(defstruct (guest-package (:constructor %guest-package (owner id name))) owner id name)
(defstruct (guest-symbol (:constructor %guest-symbol (owner id-slot name package))) owner id-slot name package)
(defmethod print-object ((object guest-package) stream)
  (print-unreadable-object (object stream :type t)
    (write-string (or (guest-package-name object) "deleted") stream)))
(defmethod print-object ((object guest-symbol) stream)
  (let ((*print-gensym* nil) (*print-readably* nil))
    (let ((package (guest-symbol-package object)))
      (cond ((null package) (write-string "#:" stream))
          ((equal (guest-package-name package) "KEYWORD") (write-char #\: stream))
          (t (prin1 (make-symbol (or (guest-package-name package) "deleted")) stream)
             (write-string "::" stream)))
      (prin1 (make-symbol (guest-symbol-name object)) stream))))

(defclass interpreter ()
  ((engine :initform nil :accessor interpreter-engine)
   (store :initform nil :accessor interpreter-store)
   (context :initform nil :accessor interpreter-context)
   (module :initform nil :accessor interpreter-module)
   (instance :initform nil :accessor interpreter-instance)
   (fuel :initarg :fuel :reader interpreter-fuel)
   (symbols :initform (make-hash-table :test 'eq) :reader interpreter-symbols)
   (symbol-names :initform (make-hash-table) :reader interpreter-symbol-names)
   (functions :initform (make-hash-table) :reader interpreter-function-objects)
   (packages :initform (make-hash-table) :reader interpreter-packages)
   (native-modules :initform (make-hash-table :test 'equalp) :reader interpreter-native-modules)
   (native-service-instance :initform nil :accessor interpreter-native-service-instance)
   (readtable :initform nil :accessor interpreter-readtable)))

(cffi:defcallback interpreter-host-service :pointer
    ((env :pointer) (caller :pointer) (args wt::p-wasmtime-val) (nargs wt::size)
     (results wt::p-wasmtime-val) (nresults wt::size))
  (declare (ignore env caller nargs nresults))
  (wt:write-value results 3
    (handler-case
        (let ((operation (wt:read-value args))
              (argument (wt:read-value (cffi:mem-aptr args '(:struct wt::wasmtime-val) 1))))
          (coerce (case operation
                    (0 (get-universal-time))
                    (1 (* (get-internal-real-time) (/ 1000 internal-time-units-per-second)))
                    (2 (* (get-internal-run-time) (/ 1000 internal-time-units-per-second)))
                    (3 (sleep (/ argument 1000)) 0)
                    (otherwise -1)) 'double-float))
      (error () -1d0)))
  (cffi:null-pointer))

(defun install-interpreter-host-services (interpreter)
  (let ((context (interpreter-context interpreter)))
    (wt:with-callback-func (function context (cffi:callback interpreter-host-service)
                                    :parameters '(:i32 :f64) :results '(:f64))
      (wt:with-export (table context (interpreter-instance interpreter) "host-services" 2)
        (cffi:with-foreign-object (value '(:struct wt::wasmtime-val))
          (setf (cffi:foreign-slot-value value '(:struct wt::wasmtime-val) 'wt::kind) 5)
          (wt::copy-struct
            (cffi:foreign-slot-pointer
              (cffi:foreign-slot-pointer value '(:struct wt::wasmtime-val) 'wt::of)
              '(:union wt::wasmtime-valunion) 'wt::funcref)
            function '(:struct wt::wasmtime-func))
          (wt:check-error (wt::wasmtime-table-set context (wt:extern-payload table 'wt::table) 0 value)))))))

(defun wasm-without-debug-names (bytes)
  "Remove only the optional name section, retaining all executable bytes."
  (let ((position 8) (size (length bytes)) (kept (list (cons 0 8))) (total 8))
    (when (< size 8) (error "Truncated WASM header."))
    (labels ((u32 (limit)
               (let ((result 0))
                 (loop for shift from 0 below 35 by 7 do
                   (when (>= position limit) (error "Truncated WASM section length."))
                   (let ((byte (aref bytes position)))
                     (incf position)
                     (setf result (logior result (ash (logand byte 127) shift)))
                     (when (< byte 128)
                       (unless (typep result '(unsigned-byte 32)) (error "Invalid WASM section length."))
                       (return-from u32 result))))
                 (error "Invalid WASM section length."))))
      (loop while (< position size) do
        (let* ((start position) (id (aref bytes position))
               (end (progn (incf position) (+ (u32 size) position)))
               (debug-name-p nil))
          (when (> end size) (error "Truncated WASM section."))
          (when (zerop id)
            (let ((length (u32 end)))
              (when (> (+ position length) end) (error "Truncated WASM custom section name."))
              (setf debug-name-p (and (= length 4)
                (loop for code across #(110 97 109 101) for i from position
                      always (= code (aref bytes i)))))))
          (unless debug-name-p (push (cons start end) kept) (incf total (- end start)))
          (setf position end))))
    (let ((result (make-array total :element-type '(unsigned-byte 8))) (to 0))
      (dolist (span (nreverse kept) result)
        (replace result bytes :start1 to :start2 (car span) :end2 (cdr span))
        (incf to (- (cdr span) (car span)))))))

(defparameter *interpreter-wasm* nil)
(defparameter *interpreter-wasm-compact* nil)
(defparameter *interpreter-native-compiler-wasm* nil)
(defparameter *interpreter-only-wasm* nil)
(defun compact-runtime-code (engine bytes first-helper &key compact-storage-p policies runtime-environment-p
                             &aux (eligible-p
                                    (when policies
                                      (lambda (index &optional size)
                                        (declare (ignore size))
                                        (miricl-compiler::module-packaging-policy policies index)))))
  (labels ((admit (candidate)
             (unless (eq candidate bytes)
               (handler-case
                   (progn (native-link-validate engine candidate) (setf bytes candidate))
                 (miricl-compiler::compiler-input-error () nil))))
           (rewrite (pass &optional guard)
             (admit (miricl-compiler::rewrite-linked-wasm-control bytes pass guard)))
           (outline (&optional call-policies structured-p)
             (multiple-value-bind (candidate first-new)
                 (miricl-compiler::module-outline-linked-sites bytes eligible-p call-policies structured-p)
               (when (admit candidate)
                 (setf first-helper (or first-helper first-new)))))
           (retain ()
             (rewrite #'miricl-compiler::module-retain-local-values eligible-p))
           (forward-copies ()
             (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                      #'miricl-compiler::module-forward-local-copies)))
           (share-exits ()
             (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                      #'miricl-compiler::module-share-terminal-tails)))
           (control ()
             ;; Validate fallthrough with its frames still in place. Removing
             ;; them first can admit a different result on the operand stack.
             (rewrite #'miricl-compiler::module-terminal-branches)
             (rewrite #'miricl-compiler::module-untargeted-scopes)
             (rewrite #'miricl-compiler::module-fold-result-blocks)
             (rewrite #'miricl-compiler::module-remove-loop-traps)
             (admit (miricl-compiler::module-reconstruct-linked-ifs bytes policies :mode :two-arm))
             (rewrite #'miricl-compiler::module-invert-ifs)
             (rewrite #'miricl-compiler::module-null-branches eligible-p)))
    (when (and compact-storage-p policies)
      (retain)
      (admit (miricl-compiler::module-pool-constants bytes eligible-p))
      ;; Expose common operands before matching repeated expressions.
      (forward-copies)
      ;; Merge exits within their function before introducing helper calls.
      (share-exits)
      ;; Share complete expressions before replacing their operands by
      ;; private helper calls. Later control cleanup exposes more joins.
      (outline policies t)
      (outline)
      (outline policies)
      (when runtime-environment-p
        (admit (miricl-compiler::module-remove-redundant-restores bytes policies)))
      ;; Capture joins before fallthrough simplification removes explicit exits.
      (admit (miricl-compiler::module-reconstruct-linked-ifs bytes policies :mode :two-arm)))
    ;; New conditionals and shorter local lifetimes expose further matches.
    ;; Allow one more round in eligible images, before function index layout.
    (loop repeat (if (and compact-storage-p policies) 2 1)
          for before = bytes do
      (control)
      (when compact-storage-p
        (retain)
        ;; Recompute liveness and interference after moving local reads.
        (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                 #'miricl-compiler::module-reorder-local-operands))
        (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                 #'miricl-compiler::module-remove-dead-tees)))
      (when (eq before bytes) (return)))
    (when compact-storage-p
      (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
               #'miricl-compiler::module-common-if-prefixes))
      ;; Joined stores can hide explicit null clears behind a result block.
      ;; Retain their values on the stack but never remove these assignments.
      (rewrite #'miricl-compiler::module-merge-local-sets eligible-p)
      (rewrite #'miricl-compiler::module-thread-states eligible-p)
      (rewrite #'miricl-compiler::module-loop-stores eligible-p)
      ;; Only carry values across conditional transfers after simplifying
      ;; terminal branches. The extra operands can prevent fallthrough.
      (when policies
        (rewrite (lambda (body signature types functions)
                   (miricl-compiler::module-retain-local-values body signature types functions t))
                 eligible-p))
      (rewrite #'miricl-compiler::module-compact-locals)
      ;; Newly adjacent operands can share another call suffix. The original
      ;; policy vector excludes appended helpers as both callers and targets.
      (when policies
        (outline policies)
        (admit (miricl-compiler::module-reconstruct-linked-ifs bytes policies :mode :single-arm))
        (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                 #'miricl-compiler::module-move-terminal-tails))
        (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
                 #'miricl-compiler::module-non-null-branches))
        (outline policies t)
        ;; Keep short arms available for sharing before nesting the remaining
        ;; exits inside result conditionals.
        (share-exits)
        (admit (miricl-compiler::module-reconstruct-linked-ifs bytes policies)))
      ;; Joins, slot sharing and disjoint copy chains expose new copies.
      (forward-copies)
      ;; Keep complete field reads and call suffixes available for outlining
      ;; before sharing the remaining checks within each body.
      (admit (miricl-compiler::module-rewrite-policy-bodies bytes policies
               #'miricl-compiler::module-reuse-local-casts)))
    (multiple-value-bind (compact ordinary)
        (miricl-compiler::compact-linked-wasm-code bytes first-helper
          :layout-globals compact-storage-p :policies policies)
      (unless (admit compact)
        (when ordinary (admit ordinary))))
    bytes))

(defun compact-packaged-runtime-code (engine raw first-helper &key (space 3) runtime-environment-p)
  (let ((storage-p (= space 3)))
    (compact-runtime-code engine (wasm-without-debug-names raw) first-helper
                          :compact-storage-p storage-p
                          :runtime-environment-p runtime-environment-p
                          :policies (when storage-p
                                      (miricl-compiler::linked-module-function-policies raw)))))

(defun compact-outlined-runtime-code (engine outlined first-helper &optional runtime-environment-p)
  ;; Recompute liveness once after all the helpers, branch rewrites and
  ;; relocations. This also covers new local uses in the final call sites.
  (let* ((compact (compact-packaged-runtime-code engine outlined first-helper
                                                :runtime-environment-p runtime-environment-p))
         (miricl-compiler::*native-outlining-budget* 0))
    (handler-case
        (let ((optimized (miricl-compiler::optimize-wasm-module compact)))
          (if (< (length optimized) (length compact))
              (let ((candidate (coerce optimized '(simple-array (unsigned-byte 8) (*)))))
                (native-link-validate engine candidate)
                candidate)
              compact))
      (miricl-compiler::compiler-input-error () compact))))

(defun optimize-runtime-wat (wat &key layout-functions runtime-call-pairs runtime-environment-p)
  (let ((bytes (wt:wat-to-wasm (runtime-prune-wat wat :layout-functions layout-functions))))
    (if runtime-call-pairs
        (wt:with-engine (engine)
          ;; This is the host-owned, fully linked runtime and compiler. Check
          ;; the original module before deriving its call and stack facts.
          (native-link-validate engine bytes)
          (multiple-value-bind (optimized changed unsupported first-helper)
              (miricl-compiler::optimize-wasm-module bytes
                :default-outline-policy 25 :runtime-call-pairs t)
            (declare (ignore changed unsupported))
            (let ((raw (coerce optimized '(simple-array (unsigned-byte 8) (*)))))
              (native-link-validate engine raw)
              (if layout-functions
                  (values raw (compact-outlined-runtime-code engine raw first-helper runtime-environment-p))
                  raw))))
        (miricl-compiler::optimize-wasm-module bytes :default-outline-policy 25))))

(defun package-import-free-runtime (wat)
  ;; Cover the full linked core, including compiler bodies near the end.
  ;; These budgets are host-only and do not affect interactive compilation.
  (let ((miricl-compiler::*native-outlining-budget* 2000000)
        (miricl-compiler::*native-outlining-minimum-saving* 16)
        (miricl-compiler::*native-outlining-helper-limit* 512))
    ;; Only INTERPRETER-WAT supplies the runtime's actual context helpers.
    (optimize-runtime-wat wat :layout-functions t :runtime-call-pairs t :runtime-environment-p t)))

(defun interpreter-wasm (&key wasi native-compiler debug-names (compiler t))
  "Return the interpreter binary. NATIVE-COMPILER includes the bootstrapped
compiler. COMPILER NIL keeps minimal HIR compilation without the Wasm backend.
DEBUG-NAMES retains native debugging names."
  (when (and (not compiler) (or wasi native-compiler))
    (error "COMPILER NIL requires an import-free image without NATIVE-COMPILER."))
  (cond
    ((not compiler)
      (unless *interpreter-only-wasm*
        (setf *interpreter-only-wasm*
              (multiple-value-list (package-import-free-runtime (interpreter-wat :compiler nil)))))
      (copy-seq (if debug-names (first *interpreter-only-wasm*) (second *interpreter-only-wasm*))))
    (wasi
      (let* ((image (ensure-native-compiler-image))
             (*native-compiler-image* image)
             (bytes (optimize-runtime-wat (interpreter-wat :wasi wasi))))
        (if debug-names bytes (wasm-without-debug-names bytes))))
    (native-compiler
      (let ((image (ensure-native-compiler-image)))
        ;; The standalone image and the Node core embedded in the REPL share
        ;; these bytes. Invalidate the cache when the bootstrap image changes.
        (unless (eq image (car *interpreter-native-compiler-wasm*))
          (let ((*native-compiler-image* image))
            (multiple-value-bind (raw compact) (package-import-free-runtime (interpreter-wat))
              (setf *interpreter-native-compiler-wasm* (list image raw compact)))))
        (copy-seq (if debug-names (second *interpreter-native-compiler-wasm*)
                                (third *interpreter-native-compiler-wasm*)))))
    (t
      (unless (and *interpreter-wasm* (eq *interpreter-wasm* (car *interpreter-wasm-compact*)))
        (let ((*native-compiler-image* nil))
          (multiple-value-bind (raw compact) (package-import-free-runtime (interpreter-wat))
            (setf *interpreter-wasm* raw *interpreter-wasm-compact* (cons raw compact)))))
      (copy-seq (if debug-names *interpreter-wasm* (cdr *interpreter-wasm-compact*))))))
(defun write-interpreter-wasm (pathname &key wasi native-compiler debug-names (compiler t))
  "Write a standalone interpreter image or the WASI 0.3 terminal command.
NATIVE-COMPILER includes the bootstrapped compiler in the import-free image.
COMPILER NIL writes the smaller interpreter-only image."
  ;; Complete compilation before opening the destination: a build failure must
  ;; not truncate an existing working image.
  (let ((bytes (if wasi
                   (wasm-with-custom-section
                     (wasm-with-custom-section
                       (repl-command-wasm (interpreter-wasm :wasi t :debug-names debug-names :compiler compiler))
                       "miricl.node-compiler"
                       (image-with-javascript-adapter
                         (interpreter-wasm :native-compiler t :debug-names debug-names)))
                     "miricl.repl-bridge" (repl-bridge-core-wasm))
                   (image-with-javascript-adapter
                     (interpreter-wasm :native-compiler native-compiler :debug-names debug-names :compiler compiler)))))
    (with-open-file (stream pathname :direction :output :if-exists :supersede
                                    :element-type '(unsigned-byte 8))
      (write-sequence bytes stream)))
  pathname)

(defun close-interpreter (interpreter)
  "Release all Wasmtime resources. It is safe to close an interpreter twice."
  (when (fboundp 'close-interpreter-native-services)
    (close-interpreter-native-services interpreter))
  (when (interpreter-instance interpreter)
    (cffi:foreign-free (interpreter-instance interpreter))
    (setf (interpreter-instance interpreter) nil))
  (when (interpreter-store interpreter)
    (wt::wasmtime-store-delete (interpreter-store interpreter))
    (setf (interpreter-store interpreter) nil (interpreter-context interpreter) nil))
  (when (interpreter-module interpreter)
    (wt::wasmtime-module-delete (interpreter-module interpreter))
    (setf (interpreter-module interpreter) nil))
  (when (interpreter-engine interpreter)
    (wt::wasm-engine-delete (interpreter-engine interpreter))
    (setf (interpreter-engine interpreter) nil))
  (values))

(defun make-interpreter (&key (fuel 500000000) parallel-compilation image native-service)
  "Create an isolated guest with FUEL instructions available per evaluation."
  (check-type fuel (unsigned-byte 64))
  (let ((interpreter (make-instance 'interpreter :fuel fuel)))
    (handler-case
        (progn
          (let ((config (wt::wasm-config-new)))
            (wt::wasmtime-config-wasm-gc-set config t)
            (wt::wasmtime-config-wasm-exceptions-set config t)
            (wt::wasmtime-config-signals-based-traps-set config nil)
            (wt::wasmtime-config-consume-fuel-set config t)
            ;; Avoid retaining large compiler-worker allocator arenas per engine.
            (wt::wasmtime-config-parallel-compilation-set config parallel-compilation)
            (setf (interpreter-engine interpreter) (wt::wasm-engine-new-with-config config)))
          (when (cffi:null-pointer-p (interpreter-engine interpreter)) (error "Cannot create Wasmtime engine."))
          (setf (interpreter-store interpreter)
                (wt::wasmtime-store-new (interpreter-engine interpreter) (cffi:null-pointer) (cffi:null-pointer)))
          (setf (interpreter-context interpreter) (wt::wasmtime-store-context (interpreter-store interpreter)))
          ;; Bootstrap loads the shared runtime libraries before per-request fuel applies.
          (wt:check-error (wt:wasmtime-context-set-fuel (interpreter-context interpreter) (max fuel 3000000000)))
          (setf (interpreter-module interpreter)
                (wt:compile-module (interpreter-engine interpreter)
                                   (or image (interpreter-wasm :debug-names t))))
          (setf (interpreter-instance interpreter) (cffi:foreign-alloc '(:struct wt::wasmtime-instance)))
          (wt:instantiate (interpreter-context interpreter) (interpreter-module interpreter) (interpreter-instance interpreter))
          (install-interpreter-host-services interpreter)
          (when native-service
            (unless (fboundp 'install-interpreter-native-services)
              (error "Load MIRICL/WASMTIME-NATIVE before requesting its native service."))
            (install-interpreter-native-services interpreter))
          (loop for symbol in *runtime-symbols* for id from 0 do
            (setf (gethash symbol (interpreter-symbols interpreter)) id
                  (gethash id (interpreter-symbol-names interpreter)) symbol))
          (wt:instance-call (interpreter-context interpreter) (interpreter-instance interpreter) "initialize" 0)
          (let ((seed (make-random-state t)))
            (apply #'wt:instance-call (interpreter-context interpreter) (interpreter-instance interpreter) "seed-random"
              (loop repeat 4 for word = (random #x100000000 seed)
                    collect (if (logbitp 31 word) (- word #x100000000) word))))
          interpreter)
      (error (condition) (close-interpreter interpreter) (error condition)))))

(defmacro with-interpreter ((name &rest options) &body body)
  `(let ((,name (make-interpreter ,@options)))
     (unwind-protect (progn ,@body) (close-interpreter ,name))))

(defun guest-symbol-id (interpreter symbol)
  (multiple-value-bind (id found) (gethash symbol (interpreter-symbols interpreter))
    (if found id
        (let* ((guest (guest-request interpreter "resolve-symbol"
                                    (list (symbol-name symbol) (when (keywordp symbol) "KEYWORD"))
                                    (if (symbol-package symbol) 0 2)))
               (id (cond ((null guest) 0) ((guest-symbol-p guest) (guest-symbol-id-slot guest))
                         (t (gethash guest (interpreter-symbols interpreter))))))
          (setf (gethash symbol (interpreter-symbols interpreter)) id
                (gethash id (interpreter-symbol-names interpreter)) symbol)
          id))))


(defun wire-array-element-type (kind)
  ;; Host FIXNUM need not cover the target's full signed 64-bit interval.
  (case kind
    (0 t) (1 'character) (2 'bit) (3 nil) (5 'double-float) (7 'single-float)
    (otherwise
     (let ((width (miricl-runtime::array-integer-kind-width kind)))
       (cond ((zerop width) '(mod 1))
             ((minusp width) (list 'signed-byte (- width)))
             (t (list 'unsigned-byte width)))))))

(defun wire-array-kind (type)
  ;; This is the actual element type of a host array being transferred.
  ;; Compare its extent with the target's registered fixed points.
  (cond ((null type) 3) ((subtypep type 'character) 1)
        ((subtypep type 'double-float) 5) ((subtypep type 'single-float) 7)
        ((subtypep type 'integer)
         (let ((unsigned (subtypep type '(integer 0 *))) (best 0) (best-width 129))
           (loop for kind below 39 for width = (miricl-runtime::array-integer-kind-width kind)
                 when (and width (if unsigned (not (minusp width)) (minusp width)) (< (abs width) best-width)
                           (subtypep type (wire-array-element-type kind)))
                   do (setf best kind best-width (abs width)))
           best))
        (t 0)))

(defun encode-form (interpreter form)
  (let ((bytes (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (active (make-hash-table :test 'eq)))
    (labels ((u32 (word) (dotimes (i 4) (vector-push-extend (ldb (byte 8 (* i 8)) word) bytes)))
             (encode (value)
               (typecase value
                 (null (u32 0))
                 (integer
                  (u32 1) (u32 (signum value))
                  (let* ((magnitude (abs value)) (n (max 1 (ceiling (integer-length magnitude) 15))))
                    (u32 n) (dotimes (i n) (u32 (ldb (byte 15 (* 15 i)) magnitude)))))
                 (ratio (u32 2) (encode (numerator value)) (encode (denominator value)))
                 (float
                  (u32 (if (typep value 'single-float) 3 4))
                  (cffi:with-foreign-object (raw :double)
                    (setf (cffi:mem-ref raw :double) (coerce value 'double-float))
                    (let ((bits (cffi:mem-ref raw :uint64)))
                      (u32 (ldb (byte 32 0) bits)) (u32 (ldb (byte 32 32) bits)))))
                 (complex (u32 5) (encode (realpart value)) (encode (imagpart value)))
                 (character (u32 16) (u32 (char-code value)))
                 (guest-function
                  (unless (eq interpreter (guest-function-owner value)) (error "Function belongs to a different interpreter."))
                  (u32 8) (u32 (guest-function-id value)))
                 (guest-instance
                  (unless (eq interpreter (guest-instance-owner value)) (error "Instance belongs to a different interpreter."))
                  (u32 23) (u32 (guest-instance-id value)))
                 (guest-opaque-object
                  (unless (eq interpreter (guest-opaque-object-owner value)) (error "Object belongs to a different interpreter."))
                  (u32 (guest-opaque-object-tag value)) (u32 (guest-opaque-object-id value)))
                 (guest-condition
                  (unless (eq interpreter (guest-condition-owner value)) (error "Condition belongs to a different interpreter."))
                  (u32 17) (u32 (guest-condition-id value)))
                 (guest-restart
                  (unless (eq interpreter (guest-restart-owner value)) (error "Restart belongs to a different interpreter."))
                  (u32 19) (u32 (guest-restart-id value)))
                 (guest-symbol
                  (unless (eq interpreter (guest-symbol-owner value)) (error "Symbol belongs to a different interpreter."))
                  (u32 6) (u32 (guest-symbol-id-slot value)))
                 (guest-package
                  (unless (eq interpreter (guest-package-owner value)) (error "Package belongs to a different interpreter."))
                  (u32 12) (u32 (guest-package-id value)))
                 (symbol (u32 6) (u32 (guest-symbol-id interpreter value)))
                 (cons
                  (let ((tail value) (count 0))
                    (unwind-protect
                      (progn
                        (loop while (consp tail) do
                          (when (gethash tail active) (error "Circular forms are not supported."))
                          (setf (gethash tail active) t)
                          (incf count)
                          (u32 7) (encode (car tail)) (setf tail (cdr tail)))
                        (encode tail))
                      (loop repeat count for cell = value then (cdr cell)
                            do (remhash cell active)))))
                 (simple-string (u32 10) (u32 (if (null (array-element-type value)) 1 0)) (u32 (length value))
                         (loop for char across value do (u32 (char-code char))))
                 (simple-vector
                  (when (gethash value active) (error "Circular forms are not supported."))
                  (setf (gethash value active) t)
                  (unwind-protect
                    (progn (u32 34) (u32 (length value)) (map nil #'encode value))
                    (remhash value active)))
                 (simple-bit-vector
                  (u32 36) (u32 (length value))
                  (loop for first from 0 below (length value) by 32 do
                    (u32 (loop for j below (min 32 (- (length value) first))
                               sum (ash (bit value (+ first j)) j)))))
                 (array
                  (when (gethash value active) (error "Circular forms are not supported."))
                  (setf (gethash value active) t)
                  (unwind-protect
                    (let ((kind (wire-array-kind (array-element-type value))))
                      (u32 35) (u32 (logior (logand kind 3) (ash (logandc2 kind 3) 2)
                                           (if (adjustable-array-p value) 4 0)))
                      (u32 (array-rank value)) (mapc #'u32 (array-dimensions value))
                      (u32 (if (array-has-fill-pointer-p value) (fill-pointer value) #xffffffff))
                      (unless (= kind 3)
                        (dotimes (i (array-total-size value)) (encode (row-major-aref value i)))))
                    (remhash value active)))
                 (t (error "Cannot transfer ~S to the interpreter." value)))))
      (encode form)) bytes))

(defun decode-result (interpreter bytes)
  (let ((position 0))
    (labels ((u32 (&optional peek)
               (when (> (+ position 4) (length bytes)) (error "Truncated guest result."))
               (prog1 (loop for i below 4 sum (ash (aref bytes (+ position i)) (* 8 i)))
                 (unless peek (incf position 4))))
             (decode ()
               (case (u32)
                 (0 nil)
                 (1 (let* ((sign (u32)) (length (u32))
                           (magnitude (loop for i below length sum (ash (u32) (* 15 i)))))
                      ;; ECL multiplication by -1 can leave the minimum fixnum
                      ;; boxed as an unnormalized bignum, breaking EQL and =.
                      (if (= sign #xffffffff) (- magnitude) (* sign magnitude))))
                 (2 (/ (decode) (decode)))
                 ((3 4)
                  (let ((tag (aref bytes (- position 4))))
                    (cffi:with-foreign-object (raw :uint64)
                      (let* ((lo (u32)) (hi (u32)))
                        (setf (cffi:mem-ref raw :uint64) (logior lo (ash hi 32))))
                      (coerce (cffi:mem-ref raw :double) (if (= tag 3) 'single-float 'double-float)))))
                 (5 (complex (decode) (decode)))
                 (34 (let ((result (make-array (u32))))
                       (dotimes (i (length result) result) (setf (aref result i) (decode)))))
                 (36 (let* ((length (u32)) (result (make-array length :element-type 'bit)))
                       (loop for first from 0 below length by 32 for word = (u32) do
                         (dotimes (j (min 32 (- length first)))
                           (setf (bit result (+ first j)) (ldb (byte 1 j) word)))) result))
                 (35 (let* ((flags (u32)) (rank (u32))
                            (kind (logior (logand flags 3) (logandc2 (ash flags -2) 3)))
                            (valid (unless (and (not (logbitp 3 flags)) (<= kind 38) (< rank 256))
                                     (error "Invalid guest array flags or rank.")))
                            (dimensions (loop repeat rank collect (u32))) (fill (u32))
                            (valid-dimensions
                              (unless (every (lambda (dimension) (<= dimension #x1ffffffe)) dimensions)
                                (error "Invalid guest array dimension.")))
                            (size (if (member 0 dimensions) 0 (reduce #'* dimensions :initial-value 1)))
                            (valid-allocation
                              (unless (and (<= size #x1ffffffe)
                                           (or (= fill #xffffffff) (and (= rank 1) (<= fill size)))
                                           (or (= kind 3) (<= size (floor (- (length bytes) position) 4))))
                                (error "Invalid or truncated guest array storage.")))
                            (options (append (list :element-type (wire-array-element-type kind)
                                                   :adjustable (logbitp 2 flags))
                                             (unless (= fill #xffffffff) (list :fill-pointer fill))))
                            (result (apply #'make-array dimensions options)))
                       (declare (ignore valid valid-dimensions valid-allocation))
                       (unless (= kind 3)
                         (dotimes (i (array-total-size result)) (setf (row-major-aref result i) (decode)))) result))
                 (6 (let* ((id (u32)) (name (decode)) (package (decode)))
                      (multiple-value-bind (symbol found) (gethash id (interpreter-symbol-names interpreter))
                        (cond ((and found (guest-symbol-p symbol))
                               (setf (guest-symbol-name symbol) name (guest-symbol-package symbol) package) symbol)
                              (found symbol)
                              (t (setf (gethash id (interpreter-symbol-names interpreter))
                                       (%guest-symbol interpreter id name package)))))))
                 (8 (let ((id (u32)))
                      (or (gethash id (interpreter-function-objects interpreter))
                          (setf (gethash id (interpreter-function-objects interpreter)) (%guest-function interpreter id)))))
                 ((17 19 22 23 28 29 37 38 39 40 41 42 43 44 45 46 47) (let ((tag (aref bytes (- position 4))) (id (u32)))
                            (or (gethash id (interpreter-function-objects interpreter))
                                (setf (gethash id (interpreter-function-objects interpreter))
                                      (case tag (17 (%guest-condition interpreter id)) (19 (%guest-restart interpreter id))
                                        (23 (%guest-instance interpreter id))
                                        (otherwise (%guest-opaque-object interpreter id tag)))))))
                 (12 (let* ((id (u32)) (name (decode))
                            (package (or (gethash id (interpreter-packages interpreter))
                                         (setf (gethash id (interpreter-packages interpreter))
                                               (%guest-package interpreter id name)))))
                       (setf (guest-package-name package) name) package))
                 (16 (code-char (u32)))
                 (7 (let* ((head (cons (decode) nil)) (tail head))
                      (loop while (= (u32 t) 7) do
                        (u32)
                        (setf (cdr tail) (cons (decode) nil) tail (cdr tail)))
                      (setf (cdr tail) (decode)) head))
                 (10 (let ((nil-kind (u32)) (length (u32)))
                       (unless (and (<= nil-kind 1) (or (zerop nil-kind) (zerop length))
                                    (<= length (floor (- (length bytes) position) 4)))
                         (error "Invalid guest string layout."))
                       (let ((result (make-array length :element-type (if (zerop nil-kind) 'character nil))))
                         (dotimes (index length result)
                           (let ((code (u32)))
                             (unless (and (<= code #x10ffff) (not (<= #xd800 code #xdfff)))
                               (error "Invalid guest character code ~S." code))
                             (setf (aref result index)
                                   (or (code-char code) (error "Host cannot represent character ~S." code))))))))
                 (otherwise (error "Invalid guest result tag.")))))
      (unless (= 14 (u32)) (error "Missing guest values packet."))
      (let ((values (decode)))
        (unless (= position (length bytes)) (error "Trailing guest result bytes."))
        (values-list values)))))

(defun guest-status (interpreter &optional (value nil supplied-p))
  (wt:with-export (export (interpreter-context interpreter) (interpreter-instance interpreter) "error" 1)
    (cffi:with-foreign-object (raw '(:struct wt::wasmtime-val))
      (let ((global (wt:extern-payload export 'wt::global)))
        (if supplied-p
            (progn (wt:write-value raw 0 value)
                   (wt:check-error (wt::wasmtime-global-set (interpreter-context interpreter) global raw)))
            (progn (wt::wasmtime-global-get (interpreter-context interpreter) global raw)
                   (wt:read-value raw)))))))

(defun host-diagnostic (value)
  ;; Decode only the bounded record supplied by the guest. Map known keys
  ;; without interning arbitrary user names or retaining guest handles.
  (cond ((consp value) (mapcar #'host-diagnostic value))
        ((guest-symbol-p value)
         (let* ((name (guest-symbol-name value))
                (package (guest-symbol-package value))
                (owner (and package (guest-package-name package))))
           (or (and (equal owner "KEYWORD") (find-symbol name :keyword))
               (and (equal owner "COMMON-LISP") (equal name "T") t) name)))
        (t value)))

(defun guest-request (interpreter operation form &rest arguments)
  (unless (interpreter-context interpreter) (error "Interpreter is closed."))
  (let ((context (interpreter-context interpreter)) (instance (interpreter-instance interpreter))
        (input (encode-form interpreter form)))
    (guest-status interpreter 0)
    (wt:check-error (wt:wasmtime-context-set-fuel context (interpreter-fuel interpreter)))
    (wt:with-export (export context instance "memory" 3)
      (let* ((memory (wt:extern-payload export 'wt::memory))
             (size (wt:wasmtime-memory-data-size context memory)))
        (when (> (length input) size)
          (cffi:with-foreign-object (previous :uint64)
            (wt:check-error (wt::wasmtime-memory-grow context memory (ceiling (- (length input) size) 65536) previous))))
        (let ((data (wt:wasmtime-memory-data context memory)))
          (dotimes (i (length input)) (setf (cffi:mem-aref data :uint8 i) (aref input i))))
        (let ((length
                (handler-case (apply #'wt:instance-call context instance operation (length input) arguments)
                  (wt:wasm-trap (condition)
                    (let* ((code (guest-status interpreter))
                           (backtrace "")
                           (diagnostic nil)
                           (message (if (and (< 0 code) (< code (length *guest-errors*)))
                                        (aref *guest-errors* code) (princ-to-string condition))))
                      ;; Wasm traps bypass guest returns; unwind all dynamic bindings.
                      (wt:check-error (wt:wasmtime-context-set-fuel context 1000000))
                      (wt:instance-call context instance "unwind")
                      (when (plusp code)
                        (setf message (or (ignore-errors
                          (let ((size (wt:instance-call context instance "format-error")))
                            (cffi:foreign-string-to-lisp (wt:wasmtime-memory-data context memory)
                              :count size :encoding :utf-8))) message))
                        (setf backtrace (or (ignore-errors
                          (let ((size (wt:instance-call context instance "format-backtrace")))
                            (cffi:foreign-string-to-lisp (wt:wasmtime-memory-data context memory)
                              :count size :encoding :utf-8))) "")))
                      (when (and (plusp code) (equal operation "evaluate"))
                        (setf diagnostic (ignore-errors
                           (host-diagnostic (guest-request interpreter "condition-diagnostic" nil)))))
                      (when (= code (runtime-error-code :unbound-variable))
                        (let ((id (wt:instance-call context instance "unbound-symbol")))
                          (error 'interpreter-unbound-variable :code code :message message :backtrace backtrace
                            :diagnostic diagnostic
                            :name (or (gethash id (interpreter-symbol-names interpreter))
                                      (guest-request interpreter "unbound-variable-name" nil)))))
                      (error (if (member code '(12 13)) 'interpreter-package-error 'interpreter-error)
                        :code code :message message :backtrace backtrace :diagnostic diagnostic))))))
          (when (and (equal operation "evaluate") (minusp length))
            (error 'interpreter-quit :status (- -1 length)))
          ;; Guest serialization can grow memory; reacquire its base pointer.
          (let ((output (make-array length :element-type '(unsigned-byte 8)))
                (data (wt:wasmtime-memory-data context memory)))
            (dotimes (i length) (setf (aref output i) (cffi:mem-aref data :uint8 i)))
            (decode-result interpreter output)))))))

(defun evaluate (interpreter form)
  "Evaluate FORM in Wasm and return its multiple values as host representations.
An explicit guest exit signals INTERPRETER-QUIT and leaves INTERPRETER open."
  (unwind-protect (guest-request interpreter "evaluate" form)
    (write-string (guest-request interpreter "output" nil))
    (dolist (warning (guest-request interpreter "warnings" nil))
      (warn 'interpreter-warning :message (car warning) :diagnostic (host-diagnostic (cdr warning))))))

(defun repl (&key (input *standard-input*) (output *standard-output*) interpreter)
  "Read guest forms until EOF, MIRICL:EXIT or MIRICL:QUIT.
Return the requested status for an explicit exit and NIL at EOF."
  (labels ((run (vm)
             (let ((eof (gensym)) (*read-eval* nil) (*standard-output* output))
               (loop (write-string "miricl> " output) (finish-output output)
                     (handler-case
                         (let ((form (read-form vm input nil eof)))
                           (when (eq form eof) (return))
                           (dolist (value (multiple-value-list (evaluate vm form)))
                             (prin1 value output) (terpri output)))
                       (interpreter-quit (condition) (return (interpreter-quit-status condition)))
                       (error (condition) (format output "~A~%" condition)))))))
    (if interpreter (run interpreter) (with-interpreter (vm) (run vm)))))
