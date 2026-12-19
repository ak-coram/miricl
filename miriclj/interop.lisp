;;;; ClojureScript host forms use MIRICL's JavaScript service in the current realm.
(in-package :miriclj)

(defun javascript-exception (cause)
  (make-condition 'clj-error :category :javascript :message "JavaScript operation failed" :cause cause))

(defun raise-foreign-error (condition)
  (cond ((typep condition 'js:javascript-unavailable)
         (raise-clj :javascript-unavailable "This host does not provide JavaScript"))
        ((typep condition 'js:decoding-error)
         (error 'clj-error :category :javascript :message (princ-to-string condition)
                :cause (js:javascript-error-value condition)))
        (t (error (javascript-exception (js:javascript-error-value condition))))))

(defmacro with-foreign-errors (&body body)
  `(handler-case (progn ,@body)
     ((or js:javascript-unavailable js:javascript-error) (condition)
       (raise-foreign-error condition))))

(defun foreign-value-p (value)
  ;; The host cross-compiler also loads the frontend for portable core checks.
  #+sbcl (and (fboundp 'js:valuep) (js:valuep value))
  #-sbcl (js:valuep value))

(defun foreign-function-p (value)
  (and (foreign-value-p value) (eq :function (js-ffi:typeof value))))

(defun foreign-identical-p (a b)
  (and (foreign-value-p a) (foreign-value-p b) (js-ffi:strict-equal a b)))

(defun foreign-instance-p (constructor value)
  ;; Test references in the current realm without converting a Clojure
  ;; collection, callback or exception into a different JavaScript value.
  (when (foreign-value-p value)
    (with-foreign-errors
      (let* ((key (js:property (js:global "Symbol") "hasInstance"))
             (hook (js:property constructor key))
             (test (if (member (js:from-js hook) (list js:+null+ js:+undefined+))
                       (js:property (js:property (js:global "Function") "prototype") key)
                       hook)))
        (js:from-js (js:call (js:global "Boolean") (js-ffi:call test constructor value)))))))

(defun foreign-throw (value)
  (when (and (foreign-value-p value)
             (foreign-instance-p (foreign-root "Error") value))
    (javascript-exception value)))

(defun foreign-catch-p (condition constructor)
  ;; Resolve only a JavaScript catch type, and only while matching a
  ;; JavaScript failure. An ex-info with a foreign cause stays an ex-info.
  (and (typep condition 'clj-error) (eq :javascript (clj-error-category condition))
       (foreign-value-p (clj-error-cause condition))
       (let ((class (funcall constructor)))
         (and (foreign-function-p class) (foreign-instance-p class (clj-error-cause condition))))))

(defun foreign-number (value)
  ;; JS Number loses the distinction between 7 and 7.0. Prefer integer
  ;; keys within the safe range, but preserve the sign of negative zero.
  (cond ((float-special value) value)
        ((zerop value) (if (minusp (float-sign value)) value 0))
        ((< -9007199254740992d0 value 9007199254740992d0)
         (let ((integer (truncate value)))
           (if (= integer value) integer value)))
        (t value)))

(defun temporal-instant-constructor ()
  (let* ((temporal (js:from-js (js:global "Temporal")))
         (instant (and (foreign-value-p temporal) (js:property temporal "Instant"))))
    (and (foreign-function-p instant) instant)))

(defun from-foreign-object (value)
  ;; Only the current realm's Instant getter can validate the receiver.
  ;; Ignore JS failures during this optional probe, preserving Lisp exits.
  (handler-case
      (let ((instant (temporal-instant-constructor)))
        (when (and instant (js:from-js (js:invoke instant (js:property (js:global "Symbol") "hasInstance") value)))
          (let ((nanos (js:invoke (js:global "Reflect") "get" (js:property instant "prototype")
                                  "epochNanoseconds" value)))
            (when (eq :bigint (js-ffi:typeof nanos))
              (let ((n (js-ffi:unbox :bigint nanos)))
                (when (instant-nanos-p n) (return-from from-foreign-object (make-clj-instant n))))))))
    (js:javascript-error () nil))
  value)

(defun from-foreign (wrapped)
  (case (js-ffi:typeof wrapped)
    (:undefined :js-undefined)
    (:boolean (or (js-ffi:unbox :boolean wrapped) :false))
    (:number (foreign-number (js-ffi:unbox :number wrapped)))
    (:bigint (make-bigint (js-ffi:unbox :bigint wrapped)))
    (:string (js-ffi:unbox :string wrapped))
    (:object (unless (js-ffi:strict-equal wrapped js:+null+) (from-foreign-object wrapped)))
    (otherwise wrapped)))

(defvar *foreign-callbacks* nil)
(defvar *pending-receiver* nil)

(defun take-javascript-receiver ()
  ;; Consumed once in the function prologue, before any user expression.
  ;; Ordinary recursive calls do not inherit their caller's receiver.
  (if *pending-receiver*
      (from-foreign (prog1 *pending-receiver* (setf *pending-receiver* nil)))
      :js-undefined))

(defun invoke-callback (callable self wrapped)
  (let* ((target (if (clj-var-p callable) (var-value callable) callable))
         (arities (and (clj-function-p target) (clj-function-receiver-arities target))))
    ;; Borrowed JS methods need their original receiver and arguments.
    (when (and (not (clj-function-p target)) (foreign-function-p target))
      (return-from invoke-callback
        (with-foreign-errors (apply #'js-ffi:call target self wrapped))))
    (let ((args (mapcar #'from-foreign wrapped)))
      (foreign-operand
        (if arities
            (let* ((n (length args))
                   (arity (cond ((assoc n (clj-function-fixed target)) n)
                                ((>= n (clj-function-limit target)) :variadic)))
                   (*pending-receiver* (and (member arity arities) self)))
              (invoke-clj-function target args))
            (apply #'invoke-value target args))))))

(defun callback-adapter (callable)
  ;; The host already caches JS functions by Lisp closure identity. Memoize
  ;; just the adapting Lisp closure so listener removal sees the same function.
  (unless *foreign-callbacks*
    (setq *foreign-callbacks* (js:make-weak-hash-table :test 'eq :weakness :key)))
  (or (gethash callable *foreign-callbacks*)
      (setf (gethash callable *foreign-callbacks*)
            (lambda (self &rest wrapped)
              (with-clojure-diagnostics (nil :callback)
                (invoke-callback callable self wrapped))))))

(defun foreign-callback (callable)
  (js-ffi:callback (callback-adapter callable)))

(defun checked-callback-adapter (callable)
  (unless (truthy-p (funcall (core-function "ifn?") callable))
    (raise-clj :type "Expected a callable value for a JavaScript callback"))
  (callback-adapter callable))

(install-var "miriclj" "js-subclass"
  (lambda (&rest args)
    (unless (and args (evenp (length (rest args))))
      (raise-clj :arity "js-subclass expects a constructor and pairs of method names and callbacks"))
    (with-foreign-errors
      (unless (foreign-function-p (first args))
        (raise-clj :type "js-subclass expects a JavaScript constructor"))
      (let ((methods
              (loop for (name function) on (rest args) by #'cddr do
                (unless (stringp name) (raise-clj :type "Expected a JavaScript method name string"))
                append (list name (checked-callback-adapter function)))))
        (handler-case (apply #'js:subclass (first args) methods)
          (simple-error (condition) (raise-clj :argument "~A" condition)))))))

(defun foreign-instant (value)
  (let ((instant (temporal-instant-constructor)))
    (unless instant
      (raise-clj :javascript-unavailable "This host does not provide Temporal.Instant"))
    (js:invoke instant "fromEpochNanoseconds" (js-ffi:box :bigint (clj-instant-nanos value)))))

(defun to-foreign (value)
  (cond ((or (stringp value) (foreign-value-p value) (realp value) (eq value t)) value)
        ((null value) js:+null+)
        ((eq value :false) nil)
        ((eq value :js-undefined) js:+undefined+)
        ((clj-bigint-p value) (js-ffi:box :bigint (clj-bigint-integer value)))
        ((clj-uuid-p value) (clj-uuid-text value))
        ((clj-instant-p value) (foreign-instant value))
        ((characterp value) (string value))
        ((or (clj-function-p value) (clj-multifn-p value) (functionp value)) (foreign-callback value))
        (t (raise-clj :type "Value requires explicit conversion before passing to JavaScript"))))

(defun foreign-operand (value)
  ;; TO-FOREIGN also supplies portable literals to the compiler. Allocate
  ;; wrappers only where a raw JS operation or callback needs an operand.
  (let ((x (if (or (eq value js:+null+) (eq value js:+undefined+)) value (to-foreign value))))
    (cond ((or (eq x t) (null x)) (js-ffi:box :boolean x))
          ((stringp x) (js-ffi:box :string x))
          ((integerp x) (js-ffi:box (if (< -9007199254740992 x 9007199254740992) :number :bigint) x))
          ((realp x) (js-ffi:box :number (float x 1d0)))
          (t x))))

(defun foreign-root (name)
  (with-foreign-errors
    (let ((value (from-foreign (js:global name))))
      (when (and (eq value :js-undefined)
                 (null (js:from-js (js:invoke (js:global "Reflect") "has" (js:global) name))))
        (raise-clj :javascript "Undefined JavaScript global ~A" name))
      value)))

(defun javascript-modules (source file)
  ;; The launcher supplies decoded source, never forms to evaluate. Read
  ;; successive top-level forms so comments, discards and reader conditionals
  ;; have the same meaning as in the compiler. Keep aliases local to the scan
  ;; for ::alias/key in the rest of the file. No application macros or tag
  ;; handlers run, and the registry need not exist yet.
  (unless (and (stringp source) (stringp file))
    (raise-clj :argument "Expected Clojure source and a filename"))
  (when (and (>= (length source) 2) (string= "#!" source :end2 2))
    (setf source (copy-seq source) (char source 0) #\;))
  (let ((reader (make-source-reader source file :syntax))
        (*current-namespace* "user")
        (*namespace-aliases* (make-hash-table :test 'equal))
        (*namespace-refers* (make-hash-table :test 'equal))
        (names nil))
    (with-clojure-diagnostics (reader :read-source)
      (labels ((visit (form)
                 (let ((op (operator-name form)))
                   (cond ((equal op "do") (mapc #'visit (rest (form-value form))))
                         ((member op '("ns" "clojure.core/ns") :test #'equal)
                          (multiple-value-bind (namespace aliases refers meta modules)
                              (parse-namespace form (rest (form-value form)))
                            (declare (ignore refers meta))
                            (setf *current-namespace* namespace)
                            (dolist (pair aliases)
                              (setf (gethash (qualified-name namespace (car pair)) *namespace-aliases*)
                                    (cdr pair)))
                            (dolist (entry modules) (pushnew (cdr entry) names :test #'equal))))))))
        (loop for form = (read-form reader) while form do (visit form))))
    (apply #'js:array (nreverse names))))

(install-var "miriclj.internal" "javascript-modules" #'javascript-modules)

(defmacro with-module-errors (&body body)
  `(with-foreign-errors
     (handler-case (progn ,@body)
       ((or file-error simple-error) (condition)
         (raise-clj (if (typep condition 'file-error) :io :resolution) "~A" condition)))))

(defun check-module-requires (modules refers runtime)
  (with-module-errors
    (dolist (entry modules)
      (if runtime (js:require-module (cdr entry)) (js:module (cdr entry))))
    (dolist (entry refers)
      (let* ((name (cdr entry))
             (slash (position #\/ name)) (key (subseq name (1+ slash)))
             (module (cdr (assoc (subseq name 0 slash) modules :test #'equal))))
        (when (and module (not (js:describe-export module key)))
          (raise-clj :resolution "JavaScript module ~S has no export ~S" module key))))))

(defun foreign-module-value (module key)
  ;; Never retain a JS value in a Var, a HIR constant or a direct link.
  ;; Function position still uses the usual detached foreign call.
  (with-module-errors
    (if key (from-foreign (js:module-export module key)) (js:module module))))

(defun lower-module-value (name)
  (multiple-value-bind (module key) (module-binding name)
    (when module
      (named-hir 'foreign-module-value (constant-hir module) (constant-hir key)))))

(defmacro define-module-query (name parameters &body body)
  `(install-var "miriclj" ,name
     (lambda (&rest args)
       (unless (= (length args) ,(length parameters))
         (raise-clj :arity "~A expects ~D string argument~:P" ,name ,(length parameters)))
       (unless (every #'stringp args) (raise-clj :argument "~A expects strings" ,name))
       (with-module-errors (apply (lambda ,parameters ,@body) args)))))

(define-module-query "js-module" (module) (js:module module))
(define-module-query "js-export" (module name) (from-foreign (js:module-export module name)))
(define-module-query "js-modules" () (make-data :vector (js:modules)))
(define-module-query "js-available-modules" () (make-data :vector (js:available-modules)))
(define-module-query "js-bundle-modules" (path) (make-data :vector (js:bundle-modules path)))
(define-module-query "load-js-bundle" (path) (make-data :vector (js:load-module-bundle path)))
(define-module-query "load-js-module" (specifier path) (js:load-module specifier path))
(define-module-query "js-exports" (module) (make-data :vector (js:exports module)))
(define-module-query "js-describe-export" (module name)
  (let ((info (js:describe-export module name)))
    (when info
      (make-data :map (loop for (key value) on info by #'cddr
                            when value append (list (keyword-value (string-downcase (symbol-name key))) value))))))

(defun foreign-get (receiver key)
  (with-foreign-errors
    (from-foreign (js-ffi:ref (foreign-operand receiver) (foreign-operand key)))))

(defun foreign-set (receiver key value)
  (with-foreign-errors
    (setf (js-ffi:ref (foreign-operand receiver) (foreign-operand key)) (foreign-operand value))
    value))

(defun foreign-call-list (callee receiver args)
  (with-foreign-errors
    (from-foreign (apply #'js-ffi:call (foreign-operand callee) (foreign-operand receiver)
                         (mapcar #'foreign-operand args)))))

(defun foreign-call (callee receiver &rest args)
  (foreign-call-list callee receiver args))

;; Capture the Lisp arguments directly. Sending them to JS and back would
;; lose opaque Clojure values and force conversion before the body runs.
(defun async-worker (worker)
  (lambda (&rest arguments)
    (let ((receiver *pending-receiver*) (bindings *var-bindings*)
          (namespace *current-namespace*) (mode *evaluation-mode*))
      (setq *pending-receiver* nil)
      (flet ((run (this)
               (declare (ignore this))
               (let ((*pending-receiver* receiver)
                     (*var-bindings* bindings) (*conveyed-bindings* bindings)
                     (*current-namespace* namespace) (*evaluation-mode* mode))
                 (handler-case (foreign-operand (apply worker arguments))
                   (clj-error (condition)
                     ;; Forward an uncaught JS rejection unchanged.
                     (if (eq :javascript (clj-error-category condition))
                         (error 'js:javascript-error :value (clj-error-cause condition))
                         (error condition)))))))
        (with-foreign-errors
          (js-ffi:start (js-ffi:callback #'run :async :immediate) js:+undefined+))))))

;; For immediate calls inside await, observe the result before converting
;; it to a Clojure value or giving another thread a chance to run.
(defun start-foreign-call (callee receiver &rest args)
  (with-foreign-errors
    (apply #'js-ffi:start (foreign-operand callee) (foreign-operand receiver)
           (mapcar #'foreign-operand args))))

(defun invoke-for-await (callee &rest args)
  (if (foreign-value-p callee)
      (apply #'start-foreign-call callee :js-undefined args)
      (apply #'invoke-value callee args)))

(defun await-javascript (value)
  (unless (and (javascript-available-p) (js-ffi:can-await-p))
    (raise-clj :javascript-unavailable "await requires a suspendable JavaScript host"))
  (with-foreign-errors
    (from-foreign (js-ffi:await (foreign-operand value)))))

(defcore "js-await" (1 1) (value) (await-javascript value))

(defun interop-new (constructor &rest args)
  (let ((type (gethash constructor *concrete-types*)))
    (cond (type (construct-type constructor type args))
          ((eq constructor :object-class)
           (when args (raise-clj :arity "Object requires no arguments"))
           (make-clj-object))
          ((member constructor '(:exception-class :runtime-exception-class))
           (when (cddr args) (raise-clj :arity "Exception accepts at most a message and a cause"))
           (destructuring-bind (&optional message cause) args
             (unless (and (or (null message) (stringp message)
                              (and (null (cdr args)) (typep message 'clj-error)))
                          (or (null cause) (typep cause 'clj-error)))
               (raise-clj :type "Expected an exception message and optional cause"))
             (make-condition 'clj-error :category (if (eq constructor :exception-class) :exception :runtime)
                             :message (if (typep message 'clj-error) (princ-to-string message) message)
                             :cause (if (typep message 'clj-error) message cause))))
          (t (with-foreign-errors
               (from-foreign (apply #'js-ffi:new (foreign-operand constructor) (mapcar #'foreign-operand args))))))))

(defun foreign-array (&rest elements)
  (with-foreign-errors (apply #'js:array (mapcar #'to-foreign elements))))

(defun foreign-object ()
  (with-foreign-errors (js:object)))

(defun foreign-constant-object (fields)
  ;; Only the scalar operands are shared. Construction and each own
  ;; property definition can enter JavaScript, even for a quoted object.
  (with-foreign-errors
    (let ((object (js:object)))
      (loop for i from 0 below (length fields) by 2 do
        (js:define-data-property object (svref fields i) (svref fields (1+ i))))
      object)))

(defun foreign-literal-prototype (object value)
  (with-foreign-errors
    (let ((constructor (js:global "Object")) (converted (to-foreign value)))
      (when (or (eq converted js:+null+)
                (member (js:typeof converted) '("object" "function") :test #'equal))
        (js:invoke constructor "setPrototypeOf" object converted)))))

(defun foreign-literal-property (object key value)
  (with-foreign-errors
    (let ((converted (to-foreign value)))
      (js:define-data-property object (if (stringp key) key (to-foreign key)) converted))))

(defun javascript-available-p ()
  (and (fboundp 'js:available-p) (js:available-p)))

(defcore "js-available?" (0 0) () (clj-bool (javascript-available-p)))

(defun js-print-options (options)
  ;; Normalize both calling conventions before converting even the root.
  ;; Never intern an arbitrary argument as a Common Lisp keyword.
  (let ((plist nil))
    (flet ((add (key value)
             (unless (and (named-value-p key) (eq :keyword (named-value-kind key)))
               (raise-clj :argument "js-pp expects keyword/value pairs or a single map"))
             (let* ((name (named-value-text key))
                    (option (cdr (assoc name '(("level" . :level) ("length" . :length)
                                               ("start" . :start) ("string-length" . :string-length)
                                               ("width" . :width) ("hidden" . :hidden)
                                               ("prototype" . :prototype) ("full" . :full))
                                        :test #'equal))))
               (unless option (raise-clj :argument "Unknown js-pp option :~A" name))
               (push option plist)
               (push (case option
                       ((:hidden :prototype :full)
                        (unless (member value '(t :false))
                          (raise-clj :argument "js-pp :~A requires true or false" name))
                        (eq value t))
                       (t
                        (let ((minimum (if (eq option :width) 1 0)))
                          (unless (and (clj-integer-p value)
                                       (<= minimum (integer-magnitude value) 9007199254740991))
                            (raise-clj :argument "js-pp :~A requires an integer from ~D to 9007199254740991"
                                       name minimum))
                          (integer-magnitude value))))
                     plist))))
      (if (and (null (cdr options)) (map-value-p (car options)))
          (loop for cursor = (seq-value (car options)) then (seq-next cursor)
                while cursor for entry = (seq-first cursor)
                do (add (value-get entry 0) (value-get entry 1)))
          (loop for tail on options by #'cddr do
            (unless (cdr tail) (raise-clj :argument "Missing js-pp option value"))
            (add (car tail) (cadr tail)))))
    (nreverse plist)))

(defcore "js-pretty-print" (1 nil) (value &rest options)
  (let ((plist (js-print-options options)) (out (clj-output-stream)))
    (with-foreign-errors
      (js::%pretty-print (js:to-js (to-foreign value)) out plist t)))
  nil)

(let ((printer (core-function "js-pretty-print"))
      (meta (assoc-pair nil (keyword-value "doc")
               "Print a JavaScript value to *out* and return nil. Pass keyword/value pairs or one map with :level, :length, :start, :string-length, :width, :hidden, :prototype or :full.")))
  (setf (gethash "js-pp" *core-functions*) printer)
  (dolist (name '("js-pretty-print" "js-pp"))
    (install-core-function (qualified-name "clojure.core" name) meta printer)))

(defun foreign-random-uuid ()
  (when (javascript-available-p)
    (with-foreign-errors
      (let* ((crypto (js:from-js (js:global "crypto")))
             (generator (and (foreign-value-p crypto) (js:property crypto "randomUUID"))))
        (when (foreign-function-p generator)
          (let ((text (js:from-js (js:call-with-this generator crypto))))
            (or (and (stringp text) (parse-uuid-value text))
                (raise-clj :javascript "crypto.randomUUID() returned an invalid UUID"))))))))

(defcore "undefined?" (1 1) (value) (clj-bool (eq value :js-undefined)))

(defun js-name-p (name)
  (and (stringp name) (> (length name) 3) (string= name "js/" :end1 3)))

(defun js-path (form name)
  (loop for start = 3 then (1+ dot)
        for dot = (position #\. name :start start)
        for part = (subseq name start dot)
        do (when (zerop (length part)) (compile-error-at form "Empty JavaScript path component"))
        collect part while dot))

(defun lower-foreign-path (path)
  (reduce (lambda (owner member) (named-hir 'foreign-get owner (constant-hir member)))
          (rest path) :initial-value (named-hir 'foreign-root (constant-hir (first path)))))

(defun lower-foreign-invocation (callee receiver args environment awaited)
  (apply #'named-hir (if awaited 'start-foreign-call 'foreign-call)
         callee receiver (exprs args environment)))

(defun lower-foreign-global-call (form name args environment awaited)
  (let ((path (js-path form name)))
    (if (rest path)
        (let* ((receiver (lower-foreign-path (butlast path)))
               (callee (named-hir 'foreign-get receiver (constant-hir (car (last path))))))
          (lower-foreign-invocation callee receiver args environment awaited))
        (lower-foreign-invocation (lower-foreign-path path) (constant-hir :js-undefined) args environment awaited))))

(defun dot-name-p (name)
  (and (stringp name) (plusp (length name)) (char= (char name 0) #\.)))

(defun dot-parts (form)
  ;; (. receiver member args...), (. receiver (member args...)), (.member receiver args...)
  (let* ((name (operator-name form)) (args (cdr (form-value form)))
         (long (equal name ".")) (receiver (first args))
         (member-form (and long (second args))) (arguments (if long (cddr args) (rest args))))
    (unless (and receiver (or (not long) member-form)) (compile-error-at form "Missing member or receiver"))
    (when (and long (eq :list (form-kind member-form)))
      (when arguments (compile-error-at form "Unexpected operands after method list"))
      (setf arguments (cdr (form-value member-form)) member-form (car (form-value member-form))))
    (when (and long (not (and member-form (eq :symbol (form-kind member-form)))))
      (compile-error-at form "Expected a member name"))
    (let* ((member (if long (form-value member-form) (subseq name 1)))
           (field (and (plusp (length member)) (char= (char member 0) #\-)))
           (key (if field (subseq member 1) member)))
      (when (or (zerop (length key)) (find #\/ key) (and field arguments))
        (compile-error-at form "Invalid member access ~A" member))
      (values receiver key field arguments))))

(defun lower-dot (form environment awaited)
  (multiple-value-bind (target key field args) (dot-parts form)
    (when (and (not field) (null args) (equal key "getTime"))
      (return-from lower-dot (named-hir 'interop-get-time (lower-expression target environment nil))))
    (when (and (not field) (null args) (equal key "close"))
      (return-from lower-dot (named-hir 'close-resource (lower-expression target environment nil))))
    (let ((object (lower-expression target environment nil)))
      (if field
          (named-hir 'interop-field object (constant-hir key))
          (let* ((receiver (named-hir 'method-receiver object))
                 (method (named-hir 'interop-method receiver (constant-hir key))))
            (apply #'named-hir 'invoke-member method receiver (constant-hir awaited)
                   (exprs args environment)))))))

(defun method-receiver (object)
  ;; Look up the method and bind its this value on the same JS object.
  (if (or (foreign-value-p object) (receiver-type object)) object
      (with-foreign-errors (foreign-operand object))))

(defun interop-method (receiver key)
  ;; A JS getter runs before the arguments. Guest methods are selected
  ;; from the receiver's declared interfaces by name and arity.
  (if (foreign-value-p receiver) (foreign-get receiver key) key))

(defun invoke-member (method receiver awaited &rest args)
  (when (foreign-value-p receiver)
    (return-from invoke-member
      (if awaited (apply #'start-foreign-call method receiver args)
          (foreign-call-list method receiver args))))
  (let ((arity (1+ (length args))))
    (dolist (owner (concrete-type-owners (receiver-type receiver)))
      (let ((descriptor (find-protocol-method owner method)))
        (when (and descriptor (member arity (protocol-method-arities descriptor)))
          (return-from invoke-member (dispatch-protocol owner descriptor (cons receiver args)))))))
  (raise-clj :protocol "Unknown method ~A with ~D argument~:P" method (length args)))

(defun interop-get-time (receiver)
  (cond ((clj-instant-p receiver) (clj-instant-millis receiver))
        ((receiver-type receiver) (invoke-member "getTime" receiver nil))
        (t (foreign-call (foreign-get receiver "getTime") receiver))))

(defun interop-field (receiver key)
  (if (gethash (class-of receiver) *concrete-types*)
      (type-field receiver key)
      (foreign-get receiver key)))

(defun lower-foreign-set (form args environment)
  (check-arity form args 2 3)
  (let* ((place (first args))
         (result-form (car (last args))))
    (multiple-value-bind (receiver key)
        (cond ((third args)
               (let ((member (second args)))
                 (unless (and (eq (form-kind member) :symbol) (> (length (form-value member)) 1)
                              (char= (char (form-value member) 0) #\-))
                   (compile-error-at member "Expected -property in set!"))
                 (values (lower-expression place environment nil) (subseq (form-value member) 1))))
              ((dot-name-p (operator-name place))
               (multiple-value-bind (target member field) (dot-parts place)
                 (unless field (compile-error-at place "set! requires a property"))
                 (values (lower-expression target environment nil) member)))
              ((and (eq (form-kind place) :symbol) (js-name-p (form-value place)))
               (let ((path (js-path place (form-value place))))
                 (values (if (rest path) (lower-foreign-path (butlast path))
                             (named-hir 'foreign-realm))
                         (car (last path)))))
              (t (compile-error-at place "set! requires a writable property")))
      (named-hir 'foreign-set receiver (constant-hir key) (lower-expression result-form environment nil)))))

(defun foreign-realm () (with-foreign-errors (js:global)))

(defun constructor-name-p (name)
  (and (stringp name) (> (length name) 1) (char= (char name (1- (length name))) #\.)))

(defun lower-construction (form args environment)
  (let* ((op (operator-name form))
         (constructor (if (equal op "new")
                          (progn (check-arity form args 1 nil) (pop args))
                          (derived-form form :symbol (subseq op 0 (1- (length op)))))))
    (apply #'named-hir 'interop-new (lower-expression constructor environment nil) (exprs args environment))))

(defun js-object-key-error (pairs)
  (when (oddp (length pairs))
    (return-from js-object-key-error "JavaScript object literal requires key/value pairs"))
  (let ((seen (empty-set-storage)) (prototype-seen nil))
    (loop for (key) on pairs by #'cddr
             for spelling = (form-value key) do
         (unless (or (and (eq (form-kind key) :literal) (stringp spelling))
                     (and (eq (form-kind key) :keyword) (not (namespace-separator spelling))))
           (return "JavaScript literal keys must be strings or unqualified keywords"))
         (let ((original (quoted-value key)))
           (when (or (fset2:contains? seen original) (and prototype-seen (equal spelling "__proto__")))
             (return (format nil "Duplicate JavaScript literal key ~A" (pr-value original))))
           (setq seen (fset2:with seen original)))
         (when (equal spelling "__proto__") (setq prototype-seen t)))))

(defun read-js-literal (reader origin body)
  (case (form-kind body)
    (:vector (derived-form origin :js-array (form-value body)))
    (:map
     (let ((issue (js-object-key-error (form-value body))))
       (when issue (reader-issue reader :reader "~A" issue)))
     (derived-form origin :js-object (form-value body)))
    (otherwise (reader-issue reader :reader "JavaScript literal requires a vector or map"))))

(defun lower-js-literal (form environment quoted)
  (flet ((element (item)
           (if quoted (lower-quotation item environment) (lower-expression item environment nil))))
    (case (form-kind form)
      (:js-array (apply #'named-hir 'foreign-array (mapcar #'element (form-value form))))
      (:js-object
       ;; Keep interleaved evaluation and writes unless every conversion
       ;; is inert. The portable host may lack the bridge's sentinels.
       (let ((pairs (form-value form)))
         (when (and pairs (not *debug-region*) (not *native-disassembly*) (not *expand-hook*)
                    (< *expansion-depth* 128) (boundp 'js:+null+) (boundp 'js:+undefined+)
                    (loop for (key item) on pairs by #'cddr
                          for name = (form-value key) for value = (form-value item)
                          always (and (stringp name) (not (equal name "__proto__"))
                                      (eq (form-kind item) :literal) (null (form-meta item))
                                      (or (stringp value) (realp value)
                                          (member value '(t nil :false :js-undefined))))))
           (return-from lower-js-literal
             (named-hir 'foreign-constant-object
               (constant-hir (map 'simple-vector (lambda (item) (to-foreign (form-value item))) pairs))))))
       (let ((object (named-hir 'foreign-object)))
         (loop for (key value) on (form-value form) by #'cddr do
           (let ((name (form-value key)))
             (if (equal name "__proto__")
                 (named-hir 'foreign-literal-prototype object (element value))
                 (named-hir 'foreign-literal-property object (constant-hir name) (element value)))))
         object)))))

(defun contains-js-literal-p (form)
  (case (form-kind form)
    ((:js-array :js-object) t)
    ((:list :map :vector :set) (some #'contains-js-literal-p (form-value form)))))

(defun lower-quotation (form environment)
  (cond ((not (contains-js-literal-p form)) (constant-hir (quoted-value form)))
        ((member (form-kind form) '(:js-array :js-object)) (lower-js-literal form environment t))
        (t (let ((value (emit-data (form-kind form)
                          (mapcar (lambda (item) (lower-quotation item environment)) (form-value form)))))
             (if (form-meta form) (named-hir 'with-value-meta value (constant-hir (form-meta form))) value)))))

(defun direct-index-chain-p (op args environment)
  ;; For simple and first-class calls the ordinary Var entry already suffices.
  (and (stringp op) (third args) (not (lexical-binding op environment))
       (let ((slash (position #\/ op)))
         (member (if slash (subseq op (1+ slash)) op) '("aget" "aset") :test #'equal))
       (member (resolve-qualified op) '("clojure.core/aget" "clojure.core/aset") :test #'equal)))

(defun foreign-index-chain-p (key callable object)
  (and (original-core-function-p callable key) (foreign-value-p object)))

(defun foreign-index-step (active object key)
  (when active (foreign-get object key)))

(defun finish-index-chain (active name callable target key value &rest original)
  (cond ((not active) (apply #'invoke-value callable original))
        ((equal name "aset") (indexed-set target key value))
        (t (indexed-get target key))))

(defun lower-index-chain (form op args environment)
  ;; Only the original array functions on foreign receivers interleave
  ;; getters and index expressions. Evaluate each source operand once.
  (multiple-value-bind (slot index direct worker canonical)
      (named-call-target op environment (length args))
    (declare (ignore direct worker))
    (let* ((qualified (resolve-qualified op))
           (name (subseq qualified (1+ (position #\/ qualified))))
           (writep (equal name "aset"))
           (callable (lower-named-operator (car (form-value form)) environment slot index))
           (receiver (lower-expression (first args) environment nil))
           (active (if (and slot canonical) (named-hir 'foreign-value-p receiver)
                       (named-hir 'foreign-index-chain-p (constant-hir (symbol-key qualified))
                                  callable receiver)))
           (original (list receiver)) (target receiver) (key nil) (value nil))
      (loop for rest on (cdr args)
            for item = (lower-expression (car rest) environment nil) do
        (push item original)
        (cond ((and writep (null (cdr rest))) (setq value item))
              ((if writep (null (cddr rest)) (null (cdr rest))) (setq key item))
              (t (setq target (named-hir 'foreign-index-step active target item)))))
      (apply #'named-hir 'finish-index-chain active (constant-hir name) callable target key
             (or value (constant-hir nil)) (nreverse original)))))
