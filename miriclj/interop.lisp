;;;; ClojureScript host forms use MIRICL's JavaScript service in the current realm.
(in-package :miriclj)

(defmacro with-foreign-errors (&body body)
  `(handler-case (progn ,@body)
     (js:javascript-unavailable ()
       (raise-clj :javascript-unavailable "This host does not provide JavaScript"))
     (js:javascript-error (condition)
       (error 'clj-error :category :javascript :message "JavaScript operation failed"
              :cause (js:javascript-error-value condition)))))

(defun foreign-value-p (value)
  ;; The host cross-compiler also loads the frontend for portable core checks.
  (and (fboundp 'js:valuep) (js:valuep value)))

(defun foreign-function-p (value)
  (and (foreign-value-p value) (string= "function" (js:typeof value))))

(defun foreign-identical-p (a b)
  (and (foreign-value-p a) (foreign-value-p b) (js:strict-equal a b)))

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
  (handler-case
      (let ((instant (temporal-instant-constructor)))
        ;; Use the current realm's instanceof hook. A matching prototype
        ;; alone can be forged, so use Temporal's own getter for the value.
        (when (and instant (js:from-js (js:invoke instant (js:property (js:global "Symbol") "hasInstance")
                                                  value)))
          (let ((nanos (js:from-js (js:invoke (js:global "Reflect") "get"
                                              (js:property instant "prototype")
                                              "epochNanoseconds" value))))
            (when (instant-nanos-p nanos) (return-from from-foreign-object (make-clj-instant nanos)))))
        value)
    (js:javascript-error () value)))

(defun from-foreign (wrapped)
  (let ((value (js:from-js wrapped)))
    (cond ((null value) :false)
          ((eq value js:+null+) nil)
          ((eq value js:+undefined+) :js-undefined)
          ;; The Lisp bridge returns a double for Number and an integer for
          ;; BigInt. Preserve even small BigInts through callbacks.
          ((floatp value) (foreign-number value))
          ((integerp value) (make-bigint value))
          ((and (foreign-value-p value) (string= "string" (js:typeof value)))
           (let* ((size (truncate (js:from-js (js:property value "length"))))
                  (units (make-array size)))
             (dotimes (i size)
               (setf (aref units i) (truncate (js:from-js (js:invoke value "charCodeAt" i)))))
             (text-from-units units)))
          ((and (foreign-value-p value) (string= "object" (js:typeof value)))
           (from-foreign-object value))
          (t value))))

(defvar *foreign-callbacks* nil)

(defun foreign-callback (callable)
  ;; The host already caches JS functions by Lisp closure identity. Memoize
  ;; just the adapting Lisp closure so listener removal sees the same function.
  (unless *foreign-callbacks*
    (setq *foreign-callbacks* (js:make-weak-hash-table :test 'eq :weakness :key)))
  (js:callback
   (or (gethash callable *foreign-callbacks*)
       (setf (gethash callable *foreign-callbacks*)
             (lambda (&rest wrapped)
               (with-clojure-diagnostics (nil :callback)
                 (to-foreign (apply #'invoke-value callable (mapcar #'from-foreign wrapped)))))))))

(defun foreign-unit-string (units)
  ;; JS strings can contain unmatched surrogates. Pass bounded groups of UTF-16
  ;; units, even for long strings whose length exceeds the host argument limit.
  (let ((parts (js:array)) (constructor (js:global "String")))
    (loop for start from 0 below (length units) by 256 do
      (js:invoke parts "push"
        (apply #'js:invoke constructor "fromCharCode"
               (coerce (subseq units start (min (+ start 256) (length units))) 'list))))
    (js:invoke parts "join" "")))

(defgeneric to-foreign (value))

(defmethod to-foreign ((value clj-uuid))
  (clj-uuid-text value))

(defmethod to-foreign ((value clj-instant))
  (let ((instant (temporal-instant-constructor)))
    (unless instant
      (raise-clj :javascript-unavailable "This host does not provide Temporal.Instant"))
    (js:invoke instant "fromEpochNanoseconds"
               (js:call (js:global "BigInt") (clj-instant-nanos value)))))

(defmethod to-foreign (value)
  (cond ((null value) js:+null+)
        ((eq value :false) nil)
        ((eq value :js-undefined) js:+undefined+)
        ((clj-bigint-p value) (js:call (js:global "BigInt") (clj-bigint-integer value)))
        ((unit-string-p value) (foreign-unit-string (unit-string-units value)))
        ((clj-character-p value) (to-foreign (scalar-text-value value)))
        ((or (clj-function-p value) (clj-multifn-p value) (functionp value)) (foreign-callback value))
        ((or (eq value t) (realp value) (stringp value) (foreign-value-p value)) value)
        (t (raise-clj :type "Value requires explicit conversion before passing to JavaScript"))))

(defun foreign-root (name)
  (with-foreign-errors
    (let ((value (from-foreign (js:global name))))
      (when (and (eq value :js-undefined)
                 (null (js:from-js (js:invoke (js:global "Reflect") "has" (js:global) name))))
        (raise-clj :javascript "Undefined JavaScript global ~A" name))
      value)))

(defun foreign-get (receiver key)
  (with-foreign-errors
    (from-foreign (js:property (to-foreign receiver) (to-foreign key)))))

(defun foreign-set (receiver key value)
  (with-foreign-errors
    (setf (js:property (to-foreign receiver) (to-foreign key)) (to-foreign value))
    value))

(defun foreign-call (callee receiver &rest args)
  (with-foreign-errors
    (from-foreign (apply #'js:call-with-this (to-foreign callee) (to-foreign receiver)
                         (mapcar #'to-foreign args)))))

(defun interop-new (constructor &rest args)
  (let ((type (gethash constructor *concrete-types*)))
    (cond (type (construct-type constructor type args))
          ((eq constructor :object-class)
           (when args (raise-clj :arity "Object requires no arguments"))
           (make-clj-object))
          ((member constructor '(:exception-class :runtime-exception-class))
           (when (cddr args) (raise-clj :arity "Exception accepts at most a message and a cause"))
           (destructuring-bind (&optional message cause) args
             (unless (and (or (null message) (clj-string-p message)
                              (and (null (cdr args)) (typep message 'clj-error)))
                          (or (null cause) (typep cause 'clj-error)))
               (raise-clj :type "Expected an exception message and optional cause"))
             (make-condition 'clj-error :category (if (eq constructor :exception-class) :exception :runtime)
                             :message (if (typep message 'clj-error) (princ-to-string message) message)
                             :cause (if (typep message 'clj-error) message cause))))
          (t (with-foreign-errors
               (from-foreign (apply #'js:new (to-foreign constructor) (mapcar #'to-foreign args))))))))

(defun foreign-array (&rest elements)
  (with-foreign-errors (apply #'js:array (mapcar #'to-foreign elements))))

(defun foreign-object ()
  (with-foreign-errors (js:new (js:global "Object"))))

(defun foreign-literal-property (object key value)
  (with-foreign-errors
    (let ((constructor (js:global "Object")) (converted (to-foreign value)))
      (cond ((equal key "__proto__")
             (when (or (eq converted js:+null+)
                       (member (js:typeof converted) '("object" "function") :test #'equal))
               (js:invoke constructor "setPrototypeOf" object converted)))
            (t
             ;; A null-prototype descriptor also avoids inherited accessors for
             ;; the descriptor fields when user code extends Object.prototype.
             (let ((descriptor (js:invoke constructor "create" js:+null+)))
               (setf (js:property descriptor "value") converted)
               (dolist (field '("enumerable" "writable" "configurable"))
                 (setf (js:property descriptor field) t))
               (js:invoke constructor "defineProperty" object (to-foreign key) descriptor)))))
    object))

(defun javascript-available-p ()
  (and (fboundp 'js:available-p) (js:available-p)))

(defcore "js-available?" (0 0) () (clj-bool (javascript-available-p)))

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

(defun lower-foreign-invocation (callee receiver args environment)
  (apply #'named-hir 'foreign-call callee receiver (exprs args environment)))

(defun lower-foreign-global-call (form name args environment)
  (let ((path (js-path form name)))
    (if (rest path)
        (let* ((receiver (lower-foreign-path (butlast path)))
               (callee (named-hir 'foreign-get receiver (constant-hir (car (last path))))))
          (lower-foreign-invocation callee receiver args environment))
        (lower-foreign-invocation (lower-foreign-path path) (constant-hir :js-undefined) args environment))))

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

(defun lower-dot (form environment)
  (multiple-value-bind (target key field args) (dot-parts form)
    (when (and (not field) (null args) (equal key "getTime"))
      (return-from lower-dot (named-hir 'interop-get-time (lower-expression target environment nil))))
    (when (and (not field) (null args) (equal key "close"))
      (return-from lower-dot (named-hir 'close-resource (lower-expression target environment nil))))
    (let* ((object (lower-expression target environment nil))
           (receiver (if field object (named-hir 'foreign-method-receiver object)))
           (value (named-hir 'interop-member receiver (constant-hir key) (constant-hir field))))
      (if field value (lower-foreign-invocation value receiver args environment)))))

(defun foreign-method-receiver (object)
  ;; Look up the method and bind its this value on the same JS object.
  (with-foreign-errors (js:to-js (to-foreign object))))

(defun interop-get-time (receiver)
  (if (clj-instant-p receiver) (clj-instant-millis receiver)
      (foreign-call (foreign-get receiver "getTime") receiver)))

(defun interop-member (receiver key field)
  (if (and field (gethash (class-of receiver) *concrete-types*))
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
         (unless (or (and (eq (form-kind key) :literal) (clj-string-p spelling))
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
       (let ((object (named-hir 'foreign-object)))
         (loop for (key value) on (form-value form) by #'cddr do
           (named-hir 'foreign-literal-property object (constant-hir (form-value key)) (element value)))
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
