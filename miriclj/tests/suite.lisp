(in-package :miriclj)

(defvar *suite-tests* nil)
(defvar *suite-fixtures* nil)
(defvar *suite-test-name* nil)
(defvar *suite-dependency* nil)
(defvar *suite-host-class-sites* nil)

;; The driver receives events while a test is running, including before a timeout.
(js:define-import publish-suite-event ("miricljSuite" "event") (:value) :void)
(defvar *suite-live-events* nil)
(defvar *suite-next-temp-file* 0)
(defun suite-event (&rest fields)
  (when *suite-dependency* (setf fields (list* "dependency" *suite-dependency* fields)))
  (if *suite-live-events*
      (publish-suite-event (apply #'js:array fields))
      (format t "~&~S~%" fields)))

(defun suite-form (at kind value)
  (make-form :kind kind :value value :file (form-file at)
             :line (form-line at) :column (form-column at)))

(defun suite-call (at operator &rest args)
  (suite-form at :list (cons (suite-form at :symbol operator) args)))

(defun suite-replace (tree bindings)
  (case (form-kind tree)
    (:symbol (or (cdr (assoc (form-value tree) bindings :test #'string=)) tree))
    ((:list :map :vector :set)
     (suite-form tree (form-kind tree)
                 (mapcar (lambda (x) (suite-replace x bindings)) (form-value tree))))
    (otherwise tree)))

(defun suite-are (at arguments)
  (destructuring-bind (params template &rest rows) arguments
    (let ((names (mapcar #'form-value (form-value params))) (forms nil))
      (unless (and names (zerop (mod (length rows) (length names))))
        (error "Malformed are at line ~A" (form-line at)))
      (loop while rows do
        (let ((row (first rows))
              (bindings (loop for name in names collect (cons name (pop rows)))))
          (push (suite-call row "clojure.test/is" (suite-replace template bindings)) forms)))
      (apply #'suite-call at "do" (nreverse forms)))))

(defun suite-thrown (form type body)
  (suite-call form "try"
              (apply #'suite-call form "do" (append body (list (suite-form form :literal :false))))
              (suite-call form "catch" type (suite-form form :symbol "exception") (suite-form form :literal t))))

(defun suite-expand (form env)
  (declare (ignore env))
  (let* ((items (and (eq (form-kind form) :list) (form-value form)))
         (op (and items (eq (form-kind (first items)) :symbol) (form-value (first items))))
         (qualified (and op (resolve-qualified op)))
         (args (rest items)))
    (cond
      ((null op) form)
      ((equal qualified "clojure.core-test.portability/when-var-exists")
       (let* ((name (form-value (first args)))
              (resolved (resolve-qualified name))
              (exists (find-var resolved)))
         (suite-event "guard" (form-line form) (form-column form) name resolved
                      (if exists "supported" "missing"))
         (if exists (apply #'suite-call form "do" (rest args)) (suite-form form :literal nil))))
      ((equal qualified "clojure.test/deftest")
       (let ((name (first args)))
         ;; A test is a namespace Var. Macros in its body may resolve that
         ;; very Var, so execute its declaration before expanding the body.
         (suite-call form "do"
           (suite-call form "def" name)
           (suite-call form "miriclj.test/register" (suite-form form :literal (form-value name))
                       (suite-form form :literal (form-line form)) (suite-form form :literal (form-column form))
                       (suite-call form "def" name (apply #'suite-call form "clojure.core/fn"
                                                         (suite-form form :vector nil) (rest args)))))))
      ((equal qualified "clojure.test/testing") (apply #'suite-call form "do" (rest args)))
      ((equal qualified "clojure.test/is")
       (let* ((position (list (form-file form) (form-line form) (form-column form)))
              (arguments (mapcar (lambda (value) (suite-form form :literal value)) position)))
         (if (and (member position *suite-host-class-sites* :test #'equal)
                  (equal (operator-name (first args)) "instance?")
                  (= (length (form-value (first args))) 2))
             (apply #'suite-call form "miriclj.test/host-class"
                    (suite-call form "fn" (suite-form form :vector nil) (second (form-value (first args))))
                    arguments)
             ;; Upstream registers ASSERT-EXPR against the literal symbol
             ;; p/thrown?, even in namespaces which do not give that alias to
             ;; the portability namespace (e.g. core_test/next.cljc).
             (let* ((assertion (first args))
                    (body (cond ((equal (operator-name assertion) "p/thrown?")
                                 (suite-thrown assertion (suite-form assertion :symbol "Throwable")
                                               (cdr (form-value assertion))))
                                ((equal (operator-name assertion) "thrown?")
                                 (suite-thrown assertion (second (form-value assertion))
                                               (cddr (form-value assertion))))
                                (t assertion))))
               (apply #'suite-call form "miriclj.test/check"
                      (suite-call form "fn" (suite-form form :vector nil) body) arguments)))))
      ((equal qualified "clojure.test/are") (suite-are form args))
      ((equal qualified "clojure.core-test.portability/with-temp-file")
       (let* ((bindings (first args))
              (symbol (and (eq (form-kind bindings) :vector)
                           (= (length (form-value bindings)) 1) (first (form-value bindings)))))
         (unless (and symbol (eq :symbol (form-kind symbol)))
           (compile-error-at form "with-temp-file requires a single binding"))
         (suite-call form "let*"
           (suite-form form :vector (list symbol (suite-call form "clojure.core-test.portability/temp-filename")))
           (apply #'suite-call form "try"
                  (append (rest args)
                          (list (suite-call form "finally"
                                  (suite-call form "clojure.core-test.portability/delete-file" symbol))))))))
      ((equal qualified "clojure.core-test.portability/thrown?")
       (suite-thrown form (suite-form form :symbol "Throwable") args))
      (t form))))

(defun suite-register (name line column var)
  (suite-event "registered" line column name)
  (when (assoc name *suite-tests* :test #'equal) (error "Duplicate test ~A" name))
  (let ((test (var-value var)) (state (clj-var-state var)))
    (setf (reference-state-meta state) (assoc-pair (reference-state-meta state) (keyword-value "test") test))
    (push (list name line column test) *suite-tests*))
  var)

(defun suite-condition-category (condition)
  (when (typep condition 'clj-error) (symbol-name (clj-error-category condition))))

(defun suite-assertion-error (file line column condition)
  (suite-event "assertion-error" line column *suite-test-name* file (princ-to-string condition)
               (suite-condition-category condition)))

(defun suite-host-class (subject file line column)
  (handler-case (progn (invoke-value subject)
                       (suite-event "host-class" line column *suite-test-name* file))
    (error (condition)
      (suite-event "asserting" line column *suite-test-name* file)
      (suite-assertion-error file line column condition)))
  nil)

(defun suite-check (thunk file line column)
  (suite-event "asserting" line column *suite-test-name* file)
  (handler-case
      (let ((value (invoke-value thunk)))
        (if (truthy-p value)
            (suite-event "pass" line column *suite-test-name* file)
            (suite-event "failure" line column *suite-test-name* file (pr-value value)))
        value)
    (error (condition)
      (suite-assertion-error file line column condition)
      nil)))

(defun suite-use-fixtures (scope &rest fixtures)
  (let ((key (cond ((value-equal scope (keyword-value "once")) :once)
                   ((value-equal scope (keyword-value "each")) :each)
                   (t (error "Unknown fixture scope ~A" (pr-value scope))))))
    (setf (getf *suite-fixtures* key) fixtures))
  nil)

(defun call-suite-fixtures (fixtures thunk)
  (if fixtures
      (invoke-value (first fixtures) (lambda () (call-suite-fixtures (rest fixtures) thunk)))
      (funcall thunk)))

(defun run-suite-test (entry)
  (destructuring-bind (*suite-test-name* line column thunk) entry
    (handler-case
          (call-suite-fixtures (getf *suite-fixtures* :each)
            (lambda ()
              (suite-event "executed" line column *suite-test-name*)
              (invoke-value thunk)))
        (error (condition)
          (suite-event "test-error" line column *suite-test-name* (princ-to-string condition)
                       (suite-condition-category condition))))
      (suite-event "completed" line column *suite-test-name*)))

(defun suite-lazy-seq-p (value)
  (clj-bool (and (kindp value :seq) (deferred-sequence-p (collection-storage value)))))

(defun suite-big-int-p (value)
  (clj-bool (clj-bigint-p value)))

(defun suite-temp-filename ()
  (loop for name = (format nil "/clojure-test-suite-~D.tmp" (incf *suite-next-temp-file*))
        when (with-open-file (stream name :direction :output :if-exists nil :if-does-not-exist :create)
               (not (null stream)))
          return name))

(defun suite-delete-file (name)
  (handler-case (clj-bool (delete-file name)) (file-error () :false)))

(defun install-suite-adapter ()
  ;; SUITE-EXPAND implements these two portability macros. Declare their
  ;; Vars so an explicit :refer resolves before expanding the test forms.
  (intern-var "clojure.core-test.portability/when-var-exists")
  (intern-var "clojure.core-test.portability/with-temp-file")
  (install-var "miriclj.test" "register" #'suite-register)
  (install-var "miriclj.test" "check" #'suite-check)
  (install-var "miriclj.test" "host-class" #'suite-host-class)
  (install-var "clojure.test" "use-fixtures" #'suite-use-fixtures)
  (install-var "clojure.core-test.portability" "lazy-seq?" #'suite-lazy-seq-p)
  (install-var "clojure.core-test.portability" "big-int?" #'suite-big-int-p)
  ;; Upstream SUBS offers only UTF-8 byte or UTF-16 indices. All its
  ;; fixtures use BMP characters, so the latter have the scalar offsets
  ;; they exercise. CHECK-LANGUAGE also tests supplementary characters.
  (install-var "clojure.core-test.portability" "string-encoding" (lambda () (keyword-value "utf16")))
  (install-var "clojure.core-test.portability" "sleep" (lambda (ms) (sleep (/ ms 1000)) nil))
  (install-var "clojure.core-test.portability" "temp-filename" #'suite-temp-filename)
  (install-var "clojure.core-test.portability" "delete-file" #'suite-delete-file)
  (install-var "clojure.core-test.portability" "string-reader" #'make-string-input-stream)
  :suite-ready)

(defun suite-load (file mode)
  (with-open-file (stream file)
    (let ((text (make-string (file-length stream))))
      (let ((end (read-sequence text stream)))
        (eval-source (if (= end (length text)) text (subseq text 0 end)) :file file :mode mode)))))

(defun suite-recovery (mode)
  (handler-case
      (unless (eql 3 (eval-source "(+ 1 2)" :mode mode))
        (error "Expected 3 after failed input"))
    (error (condition) (suite-event "recovery-error" (princ-to-string condition)))))

(defun run-suite-file (file mode dependencies definitions reference-sites)
  (let ((*expand-hook* #'suite-expand) (*suite-tests* nil) (*suite-fixtures* nil)
        (*current-namespace* "user"))
    (dolist (dependency dependencies)
      (handler-case (let ((*suite-dependency* dependency) (*suite-tests* nil) (*suite-fixtures* nil)
                          (*current-namespace* "user"))
                      (suite-load dependency mode))
        (error (condition)
          (suite-event "dependency-error" dependency (princ-to-string condition))
          (suite-recovery mode))))
    (handler-case (progn
                    (let ((*reader-feature-predicate*
                            (when reference-sites
                              (lambda (origin name ordinary)
                                (let ((site (and (equal file (form-file origin))
                                                 (assoc (list (form-line origin) (form-column origin))
                                                        reference-sites :test #'equal))))
                                  (cond ((null site) ordinary)
                                        ((equal (second site) name)
                                         (suite-event "reference-site" (form-line origin) (form-column origin) file name)
                                         t)))))))
                      (suite-load file mode))
                    (dolist (name definitions)
                      (let ((var (find-var (qualified-name *current-namespace* name))))
                        (suite-event "definition" name
                                    (cond ((null var) "missing") ((unbound-root-p (clj-var-root var)) "unbound")
                                          (t "bound")))))
                    (suite-event "loaded"))
      (error (condition)
        (suite-event "load-error" (princ-to-string condition) (suite-condition-category condition))
        (suite-recovery mode)))
    ;; A partial load may have registered valid tests before the failing form.
    (handler-case (call-suite-fixtures (getf *suite-fixtures* :once)
                    (lambda () (mapc #'run-suite-test (reverse *suite-tests*))))
      (error (condition)
        (suite-event "fixture-error" (princ-to-string condition))
        (suite-recovery mode)))
    :suite-completed))

(defun suite-copy-table (table)
  (let ((copy (make-hash-table :test (hash-table-test table))))
    (maphash (lambda (k v) (setf (gethash k copy) v)) table)
    copy))

(defun suite-worker-bindings (bindings)
  ;; MAKE-THREAD evaluates the initialization forms in the new thread.
  ;; Install the same registry objects there, including for its own children.
  (acons 'miricl-threads:*default-special-bindings*
         (list 'suite-worker-bindings (list 'quote bindings))
         bindings))

(defun run-suite (file mode &optional dependencies definitions host-class-sites reference-sites)
  ;; Keep the identity of existing Vars throughout the file. Even a partial
  ;; load can replace an existing root or macro before a later form signals.
  (let* ((*suite-host-class-sites* host-class-sites)
        (*evaluation-mode* mode)
        (*vars* (suite-copy-table *vars*))
        (*namespaces* (suite-copy-table *namespaces*))
        (*namespace-aliases* (suite-copy-table *namespace-aliases*))
        (*namespace-refers* (suite-copy-table *namespace-refers*))
        (*concrete-types* (suite-copy-table *concrete-types*))
        (*generated-class-names* (suite-copy-table *generated-class-names*))
        (miricl-threads:*default-special-bindings*
          (suite-worker-bindings
           (append (loop for symbol in '(*vars* *namespaces* *namespace-aliases* *namespace-refers*
                                         *concrete-types* *generated-class-names*)
                         collect (cons symbol (list 'quote (symbol-value symbol))))
                   miricl-threads:*default-special-bindings*)))
        (saved nil))
    (maphash (lambda (key var)
               (when (symbolp key)
                 (push (list var (clj-var-root var) (clj-var-macro-p var) (clj-var-dynamic-p var)
                             (reference-state-meta (clj-var-state var)) (clj-var-inline-arities var)) saved)))
             *vars*)
    (unwind-protect (run-suite-file file mode dependencies definitions reference-sites)
      (dolist (entry saved)
        (setf (clj-var-root (first entry)) (second entry)
              (clj-var-macro-p (first entry)) (third entry)
              (clj-var-dynamic-p (first entry)) (fourth entry)
              (clj-var-inline-arities (first entry)) (sixth entry)
              (reference-state-meta (clj-var-state (first entry))) (fifth entry))))))
