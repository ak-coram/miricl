;;;; JavaScript values remain opaque until explicitly converted.
(in-package #:miricl-js)

(defconstant +null+ '%null)
(defconstant +undefined+ '%undefined)

(define-condition javascript-error (error)
  ((value :initarg :value :reader javascript-error-value))
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "JavaScript operation failed." stream))))
(define-condition decoding-error (javascript-error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "JavaScript string contains an unpaired surrogate." stream))))
(define-condition javascript-unavailable (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "This host does not provide JavaScript." stream))))
(define-condition cannot-await (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "Cannot await JavaScript in this synchronous context." stream))))
(defun %cannot-await () (error 'cannot-await))
(defun %raise-error (value) (error 'javascript-error :value value))
(defun %decoding-error (value) (error 'decoding-error :value value))
(defun %unavailable () (error 'javascript-unavailable))

(defun available-p () (miricl::%%javascript 0 nil nil nil))
(defun valuep (object) (miricl::%%javascript 1 object nil nil))
(defun global (&optional name) (miricl::%%javascript 2 name nil nil))
(defun property (object name) (miricl::%%javascript 3 object name nil))
(defun (setf property) (value object name) (miricl::%%javascript 4 object name value))
(defmacro ref (object name &rest path)
  "Read successive properties or use the final property as a SETF place."
  (dolist (key (cons name path) object)
    (setq object (list 'property object key))))
(defun define-data-property (object name value)
  "Define an enumerable, writable, configurable own data property and return OBJECT."
  (miricl::%%javascript 35 object name value))
(defun call (function &rest arguments) (miricl::%%javascript 5 function +undefined+ arguments))
(defun call-with-this (function receiver &rest arguments)
  (miricl::%%javascript 5 function receiver arguments))
(defun new (constructor &rest arguments) (miricl::%%javascript 7 constructor nil arguments))
(defun to-js (object) (miricl::%%javascript 8 object nil nil))
(defun from-js (object) (miricl::%%javascript 9 object nil nil))
(defun typeof (object) (miricl::%%javascript 10 object nil nil))
(defun strict-equal (a b) (miricl::%%javascript 11 a b nil))
(defun callback (function &key pass-this async)
  "Wrap FUNCTION for JavaScript. With PASS-THIS, pass the caller's JavaScript
receiver first. With ASYNC, queue a Lisp thread and return a JS promise."
  (check-type function function)
  (miricl::%%javascript 12 function pass-this (when async 1)))
(defun can-await-p () (miricl::%%javascript 37 nil nil nil))
(defun %check-await ()
  (unless (can-await-p) (if (available-p) (%cannot-await) (%unavailable))))
(defun await (value)
  (miricl::%%javascript 38 (to-js value) nil nil))
(defun start-call (function &rest arguments)
  (miricl::%%javascript 39 function +undefined+ arguments))
(defun await-call (function &rest arguments)
  (%check-await)
  (await (miricl::%%javascript 39 function +undefined+ arguments)))
;; Save the receiver before evaluating the key. A getter can throw, mutate
;; the receiver or reenter Lisp before any argument expression is evaluated.
(defun %method-form (object name arguments mode)
  (let* ((receiver (gensym))
         (target (list 'property receiver name))
         (call (if (eq mode :call)
                   (list* 'call-with-this target receiver arguments)
                   (list 'miricl::%%javascript 39 target receiver (cons 'list arguments)))))
    (list 'let (list (list receiver object))
          (if (eq mode :await)
              (list 'progn (list '%check-await) (list 'await call))
              call))))
(defmacro invoke (object name &rest arguments)
  (%method-form object name arguments :call))
(defmacro start-invoke (object name &rest arguments)
  (%method-form object name arguments :start))
(defmacro await-invoke (object name &rest arguments)
  (%method-form object name arguments :await))
(defun subclass (base &rest methods)
  "Extend BASE with alternating JS names and Lisp functions taking THIS first.
The optional constructor method initializes the instance after super(...args)."
  (let ((seen (make-hash-table :test #'equal)) (pairs nil))
    (loop for (name function) on methods by #'cddr
          do (unless (and (stringp name) (functionp function))
               (error "Expected a JavaScript method name and function, got ~S and ~S."
                      name function))
             (when (gethash name seen)
               (error "Duplicate JavaScript method ~S." name))
             (setf (gethash name seen) t)
             (push name pairs)
             (push (callback function :pass-this t) pairs))
    (miricl::%%javascript 34 base (nreverse pairs) nil)))
(defun array (&rest elements) (miricl::%%javascript 13 elements nil nil))

(defun object (&rest pairs)
  "Create an ordinary JS object with alternating keys and values as own data properties."
  (unless (evenp (length pairs)) (error "Expected JavaScript property key/value pairs."))
  (let ((object (new (global "Object"))))
    (loop for (key value) on pairs by #'cddr do (define-data-property object key value))
    object))

;; The ordinary CL printer calls the same summary service directly. A page
;; holds (header rows more count), each row (key label preview child kind).
;; Even null and undefined have wrappers. NIL means no selectable child.
(defun %summary (object clj) (miricl::%%javascript 49 object clj nil))
(defun %page (object start length)
  (check-type object value)
  (check-type start (integer 0 9007199254740991))
  (check-type length (integer 1 4096))
  (miricl::%%javascript 54 object start length))

(defun %pretty-print (object stream options clj &optional inline)
  (check-type object value)
  (let ((size (list-length options)))
    (unless (and size (evenp size))
      (error "Expected JavaScript printing options in keyword/value pairs.")))
  (loop for (key option) on options by #'cddr do
    (unless (case key
              ((:level :length :string-length :start) (typep option '(integer 0 9007199254740991)))
              (:width (typep option '(integer 1 9007199254740991)))
              ((:hidden :prototype :full) (or (null option) (eq option t)))
              (:stream (not clj))
              (otherwise (error "Unknown JavaScript printing option ~S." key)))
      (error "Invalid JavaScript printing option ~S for ~S." option key)))
  (setq stream (getf options :stream stream))
  (setq stream (if (eq stream t) *terminal-io* (or stream *standard-output*)))
  (unless (miricl::%output-stream-p stream)
    (error 'type-error :datum stream :expected-type '(satisfies miricl::%output-stream-p)))
  ;; Only omitted limits inherit printer controls. FULL leaves the preferred
  ;; width intact and uses NIL for each unspecified, unbounded limit. Lisp
  ;; controls can exceed the range of exact JS indices.
  (let* ((full (getf options :full))
         (settings
           (list (getf options :level (unless full (min 9007199254740991 (or (and (not clj) *print-level*) 3))))
                 (getf options :length (unless full (min 9007199254740991 (or (and (not clj) *print-length*) 20))))
                 (getf options :start 0)
                 (getf options :string-length (unless full 128))
                 (getf options :width (min 9007199254740991 (or (and (not clj) *print-right-margin*) 80)))
                 (getf options :hidden) (getf options :prototype) full clj))
         (defer (and (functionp inline) (not full)))
         (result (if defer (miricl::%%javascript 50 object settings nil)
                     (miricl::%%javascript-pretty object settings stream full))))
    (cond
      ((null result)) ; Discarded circularity pass.
      ;; The streaming layout needs the flat width before it knows the
      ;; starting column. Reuse the same measured graph when it does.
      (defer (funcall inline (cons (length result)
                               (lambda (column) (miricl::%%javascript 58 result column 0)))))
      (full
        (unwind-protect
            (loop for text = (miricl::%%javascript 52 result nil nil)
                  while text do (write-string text stream))
          (miricl::%%javascript 53 result nil nil)))
      (t (write-string result stream)))
    (unless inline (terpri stream)))
  (values))

;; Lisp dispatch owns the surrounding whitespace and the nesting depth.
;; Only the remaining levels are available to the bounded JS traversal.
(defun %pprint-value (stream object)
  (when *print-readably* (error 'print-not-readable :object object))
  (let ((*print-level* (and *print-level* (max 0 (- *print-level* miricl::%structure-print-depth)))))
    (cond ((not miricl::*cl-pprint-expand-js*) (print-object object stream))
          ((eql *print-level* 0) (write-char #\# stream))
          (t (%pretty-print object stream nil nil t)))))

(defun pprint (object &rest options)
  "Write a wrapped JavaScript graph to :STREAM (default *STANDARD-OUTPUT*).
:LEVEL, :LENGTH, :START, :STRING-LENGTH and :WIDTH control the display.
:FULL removes implicit truncation. :HIDDEN includes non-enumerable properties
and :PROTOTYPE shows the prototype. Never invoke getters. Return no values."
  (%pretty-print object *standard-output* options nil))

;; Keep CHECK-TYPE and its correction restarts off the native lookup path.
(defun %module-string (value)
  (check-type value string)
  value)

(defvar *default-system* nil)
;; Mirror ASDF:COERCE-NAME even when a deployed application omits ASDF.
(defun %system-name (system)
  (typecase system
    (null nil)
    (string system)
    (symbol (string-downcase system))
    (t (let ((package (find-package "ASDF")))
         (if package (funcall (find-symbol "COERCE-NAME" package) system)
             (error 'type-error :datum system :expected-type '(or symbol string)))))))

;; The host returns +UNDEFINED+ for an absent module, NIL for an absent
;; export, and a wrapped value (even for JS undefined) for a live binding.
(defun %module-query (operation module name name-p system)
  (unless (stringp module) (setq module (%module-string module)))
  (when name-p
    (unless (stringp name) (setq name (%module-string name))))
  (setq system (%system-name system))
  (let ((answer (miricl::%%javascript operation module name system)))
    (when (stringp answer) (error "~A" answer))
    (when (eq answer +undefined+)
      (error "Missing JavaScript module ~S~@[ for system ~S~]. Run --prepare-deps and restart." module system))
    answer))
(defun module (specifier &key (system *default-system*)) (%module-query 25 specifier nil nil system))
(defun require-module (specifier)
  (check-type specifier string)
  (unless (available-p)
    (error "Cannot require module ~S. JavaScript is unavailable on this host." specifier))
  (let ((result (miricl::%%javascript 32 specifier nil nil)))
    (when (stringp result) (error "Cannot require JavaScript module ~S. ~A" specifier result))
    result))
(defun modules (&key system)
  (setq system (%system-name system))
  (miricl::%%javascript 26 nil nil system))
(defun available-modules () (when (available-p) (miricl::%%javascript 33 nil nil nil)))
(defun %bundle (op path &optional specifier)
  (unless (available-p) (%unavailable))
  (let ((answer (miricl::%%filesystem op (miricl::%source-path path) specifier)))
    (cond ((stringp answer) (error "JavaScript bundle ~S failed. ~A" path answer))
          ((null answer) (error "Cannot read JavaScript bundle ~S on this host." path))
          (t answer))))
(defun bundle-modules (path)
  "List the module names in a prepared file without executing JavaScript."
  (%bundle 9 path))
(defun load-module-bundle (path)
  "Initialize a trusted, prepared file and return its module names."
  (%bundle 10 path))
(defun load-module (specifier path)
  "Import a self-contained JavaScript module from PATH under SPECIFIER."
  (check-type specifier string)
  (%bundle 10 path specifier)
  (module specifier :system nil))
(defun exports (specifier &key (system *default-system*)) (%module-query 27 specifier nil nil system))
(defun %description (specifier name info)
  (when info
    (list :module specifier :name name :kind (first info)
          :signature (second info) :documentation (third info) :source (fourth info))))
(defun describe-export (specifier name &key (system *default-system*))
  (%description specifier name (%module-query 28 specifier name t system)))
(defun module-export (specifier name &key (system *default-system*))
  (or (%module-query 29 specifier name t system)
      (error "JavaScript module ~S has no export ~S." specifier name)))

;; For editor queries, follow data properties only. NIL starts at globalThis,
;; a string at a registered module, and a JS value at an explicit receiver.
(defun %path-query (operation root path)
  (check-type root (or null string value))
  (let ((system *default-system*))
    (when (and (cdr path) (eq :system (car (last path 2))))
      (setq system (car (last path)) path (butlast path 2)))
    (setq system (%system-name system))
    (dolist (name path) (check-type name string))
    (let ((answer (miricl::%%javascript operation root path system)))
      (when (stringp answer) (error "~A" answer))
      (values answer (car (last path))))))
(defun members (root &rest path) (values (%path-query 30 root path)))
(defun describe-path (root name &rest path)
  (check-type name string)
  (multiple-value-bind (info key) (%path-query 31 root (cons name path))
    (%description (and (stringp root) root) key info)))

(defun make-weak-hash-table (&rest arguments &key weakness &allow-other-keys)
  "Make a JavaScript-hosted weak hash table, using the ordinary CL hash API.
WEAKNESS is :KEY or :VALUE. NIL makes an ordinary hash table."
  (unless (member weakness '(nil :key :value))
    (error "Unsupported weak hash table weakness: ~S." weakness))
  (let ((options (copy-list arguments)))
    (loop while (remf options :weakness))
    (let ((table (apply #'make-hash-table options)))
      (when weakness
        (when (nth-value 2 (miricl::%%hash-table-descriptor table))
          (error "Weak hash tables require a standard test with its default hash function."))
        (miricl::%%javascript 15 table weakness nil))
      table)))
(defun hash-table-weakness (table)
  (check-type table hash-table)
  (case (miricl::%%javascript 16 table nil nil) (1 :key) (2 :value)))

;; These literal descriptors survive COMPILE/COMPILE-FILE. Only module
;; imports capture *DEFAULT-SYSTEM*. Host services have a separate namespace.
(defun %import-type-p (type resultp)
  (or (member type '(:value :string :boolean :number :bigint :i32 :u32 :i64 :f32 :f64))
      (and resultp (member type '(:void :promise)))))
(defmacro define-import (name binding parameter-types result-type
                         &key module (system *default-system* system-p))
  "Import a typed host function. :MODULE T or an explicit :SYSTEM selects a live module export."
  (unless (and (symbolp name) name (not (keywordp name))
               (listp binding) (eql (list-length binding) 2) (every #'stringp binding)
               (listp parameter-types) (list-length parameter-types)
               (every (lambda (type) (%import-type-p type nil)) parameter-types)
               (%import-type-p result-type t))
    (error 'program-error))
  (let ((parameters (mapcar (lambda (type) (declare (ignore type)) (gensym)) parameter-types)))
    (list 'defun name parameters
      (list 'miricl::%%javascript 14
        (list 'quote (list (first binding) (second binding) parameter-types result-type))
        (cons 'list parameters) (if (or module system-p) (%system-name system) t)))))

;; Public symbols have distinct host identities while the packed bootstrap
;; initially creates private, uninterned guest symbols. Import those identities
;; only after the library is defined, just as other private bootstrap libraries.
(let ((package (make-package "MIRICL-JS" :nicknames '("JS") :use '("CL")))
      (symbols '(available-p value valuep global property ref define-data-property call call-with-this invoke new
                 to-js from-js typeof strict-equal callback array object +null+ +undefined+
                 await start-call start-invoke await-call await-invoke can-await-p cannot-await
                 subclass pprint
                 *default-system* module require-module module-export modules available-modules
                 bundle-modules load-module-bundle load-module
                 exports describe-export members describe-path
                 javascript-error javascript-error-value javascript-unavailable decoding-error define-import
                 make-weak-hash-table hash-table-weakness)))
  (shadowing-import '(%system-name %check-await %summary %pretty-print %page) package)
  (shadowing-import symbols package)
  (export symbols package))
(miricl::%boot-class 'value (list (find-class t)) (find-class 'built-in-class))
(defmethod describe-object ((object value) stream)
  (miricl::%describe-js-page (%page object 0 20) stream))

(in-package #:miricl-js-ffi)

(defun global () (miricl-js:global))
(defun valuep (x)
  (or (eq x +undefined+) (eq x +null+) (miricl-js:valuep x)))
(defun typeof (x)
  (case (miricl::%%javascript 47 x nil nil)
    (0 :undefined) (1 :object) (2 :boolean) (3 :number)
    (4 :bigint) (5 :string) (6 :symbol) (7 :function)))
(defun strict-equal (a b)
  (miricl::%%javascript 48 a b nil))
(defun %conversion (kind)
  (ecase kind (:boolean 0) (:number 1) (:bigint 2) (:string 3)))
(defun box (kind x)
  (miricl::%%javascript 45 (%conversion kind) x nil))
(defun unbox (kind x)
  (miricl::%%javascript 46 (%conversion kind) x nil))
(defun call (function receiver &rest arguments)
  (miricl::%%javascript 40 function receiver arguments))
(defun ref (object key) (miricl::%%javascript 41 object key nil))
(defun (setf ref) (value object key) (miricl::%%javascript 42 object key value))
(defun new (constructor &rest arguments)
  (miricl::%%javascript 43 constructor nil arguments))
(defun start (function receiver &rest arguments)
  (miricl::%%javascript 44 function receiver arguments))
(defun await (value) (miricl::%%javascript 38 value nil nil))
(defun callback (function &key async)
  "Pass the receiver first. ASYNC T queues a new thread. ASYNC :IMMEDIATE
starts that thread now and returns a promise at the first suspension or exit."
  (check-type function function)
  (miricl::%%javascript 12 function t (cond ((eq async :immediate) 7) (async 3) (t 2))))

(let ((package (make-package "MIRICL-JS-FFI" :nicknames '("JS-FFI") :use '("CL")))
      (symbols '(available-p value valuep +null+ +undefined+ global typeof strict-equal
                 box unbox ref call new callback start await can-await-p cannot-await
                 javascript-error javascript-error-value javascript-unavailable decoding-error)))
  (shadowing-import symbols package)
  (export symbols package))
