;;;; Run loaded clojure.test Vars in the requesting nREPL session.
(in-package #:miriclj.nrepl)

(defun test-query (job)
  ;; CIDER sends either a nested Var query or the short form used by
  ;; cider/test and cider/test-all. Never read a selector as Clojure code.
  (let* ((query (field job "var-query" (dict)))
         (ns (field job "ns"))
         (tests (query-strings job "tests")))
    (unless (and (hash-table-p query) (or (null ns) (stringp ns)))
      (error "Expected a var-query dictionary and a namespace string."))
    (let ((nq (gethash "ns-query" query (dict))))
      (unless (hash-table-p nq) (error "Expected an ns-query dictionary."))
      (values (or (query-strings nq "exactly") (when ns (list ns)))
              (or (query-strings query "exactly")
                  (when tests
                    (unless ns (error "A list of tests requires a namespace."))
                    (loop for name in tests collect (miriclj::qualified-name ns name))))
              (or (query-strings query "include-meta-key") (query-strings job "include"))
              (or (query-strings query "exclude-meta-key") (query-strings job "exclude"))
              (mapcar #'miriclj::compile-pattern (query-strings nq "include-regexps"))
              (mapcar #'miriclj::compile-pattern (query-strings nq "exclude-regexps"))))))

(defun selected-tests (job)
  (multiple-value-bind (namespaces names include exclude allow deny) (test-query job)
    (let* ((retry (equal (field job "op") "cider/retest"))
           (failed (when retry (car (session-test-results (request-session job)))))
           (groups (dict)))
      (dolist (ns namespaces)
        (unless (gethash ns miriclj::*namespaces*)
          (return-from selected-tests (values nil :missing))))
      (dolist (var (registry-vars))
        (let* ((q (miriclj::clj-var-qualified-name var))
               (ns (subseq q 0 (position #\/ q))))
          (when (and (or (not retry) (and failed (gethash q failed)))
                     (or (not namespaces) (member ns namespaces :test #'equal))
                     (or (not names) (member q names :test #'equal))
                     (or (not allow) (some (lambda (p) (matches-pattern p ns)) allow))
                     (not (some (lambda (p) (matches-pattern p ns)) deny)))
            (let ((meta (stored-var-meta var)))
              (flet ((marked (key) (miriclj::truthy-p (gethash key meta))))
                (when (and (marked "test") (or (not include) (some #'marked include))
                           (not (some #'marked exclude)))
                  (push var (gethash ns groups))))))))
      (values (sort (loop for ns being the hash-keys of groups using (hash-value vars)
                          collect (cons ns (sort vars #'string< :key #'miriclj::clj-var-qualified-name)))
                    #'string< :key #'car)
              (when (or retry names include exclude) :picked)))))

(defun test-elapsed (start)
  (dict "ms" (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))

(defun test-location (fields)
  (let ((site (dict)) (file (gethash "file" fields)))
    (when (stringp file) (setf (gethash "file" site) file))
    (dolist (key '("line" "column"))
      (let ((value (gethash key fields)))
        (when (typep value '(integer 1 2147483647)) (setf (gethash key site) value))))
    site))

(defun test-causes (condition ns location)
  ;; clojure.test catches the exception. Capture the original frames here,
  ;; while the catch binding is live, instead of consulting the REPL's *e.
  (let* ((frames (cdr (assoc condition miriclj::*caught-throws*)))
         (site (or (getf (first frames) :site)
                   (list :source (gethash "file" location) :line (gethash "line" location))))
         (record (list :frames frames :primary site :phase :execution))
         (clj (typep condition 'miriclj:clj-error)))
    (when (and clj (miriclj::clj-error-data condition))
      (setf (getf record :data) (miriclj::diagnostic-value (miriclj::clj-error-data condition))))
    (loop for item in (cons record (when clj (miriclj::exception-causes condition)))
          for cause = condition then (and (typep cause 'miriclj:clj-error) (miriclj::clj-error-cause cause))
          while cause collect (cider-cause cause item ns))))

(defun test-stacktrace (job)
  (let ((ns (field job "ns")) (var (field job "var")) (index (field job "index"))
        (traces (cdr (session-test-results (request-session job)))))
    (unless (and (stringp ns) (stringp var) (typep index '(integer 0 *)))
      (error "Expected a namespace, a test name and a nonnegative assertion index."))
    (let ((causes (and traces (gethash (list ns var index) traces))))
      (if causes
          (dolist (cause causes)
            ;; REPLY adds request fields. Keep the cached trace independent
            ;; of this request, including when a later request omits its ID.
            (let ((message (dict)))
              (maphash (lambda (k v) (setf (gethash k message) v)) cause)
              (reply job message)))
          (dict "status" '("no-error"))))))

(defun test-print (value)
  ;; Predicate failures contain a cons of already evaluated arguments.
  ;; Show those values without forcing a pending lazy tail. CIDER inserts
  ;; expected and actual as separate rectangles ending in a newline.
  (let ((stream (make-instance 'reply-stream :request t :limit nil :quota 8192)))
    (handler-case
        (let ((short (catch stream
                       (cider-print-plain value stream t '(:length 64 :level 12 :realize nil))
                       nil)))
          (format nil "~A~A~%" (get-output-stream-string (output-buffer stream)) (if short "…" "")))
      (error () (miriclj::diagnostic-value value)))))

(defun test-assertion (fields ns name index location traces)
  (let* ((type (wire-name (gethash "type" fields)))
         (result (test-location fields))
         (message (gethash "message" fields))
         (actual (gethash "actual" fields))
         (context (miriclj::invoke-value-0 (miriclj::read-var "clojure.test/testing-contexts-str"))))
    (setf (gethash "type" result) type (gethash "ns" result) ns
          (gethash "var" result) name (gethash "index" result) index)
    (when (plusp (length context)) (setf (gethash "context" result) context))
    (when message
      (setf (gethash "message" result)
            (if (stringp message) message (miriclj::diagnostic-value message))))
    (unless (equal type "pass")
      (when (nth-value 1 (gethash "expected" fields))
        (setf (gethash "expected" result) (test-print (gethash "expected" fields))))
      (if (equal type "fail")
          (setf (gethash "actual" result) (test-print actual))
          (let ((causes (test-causes actual ns location)))
            (setf (gethash (list ns name index) traces) causes
                  (gethash "error" result) (gethash "message" (first causes)))
            (unless (gethash "line" result)
              (let ((line (or (gethash "line" (first causes)) (gethash "line" location))))
                (when line (setf (gethash "line" result) line)))))))
    result))

(defun run-test-namespace (job ns vars picked report failed traces)
  (let* ((start (get-internal-real-time))
         (summary (gethash "summary" report))
         (results (dict)) (locations (dict)) (times (dict))
         (stream (query-flag (field job "stream")))
         (fast (query-flag (field job "fail-fast")))
         (depth 0) (name nil) (began nil) (index 0)
         (hook (unless picked (miriclj::find-var (miriclj::qualified-name ns "test-ns-hook")))))
    (labels ((emit (type &rest fields)
               (when stream
                 (respond job "test-event" (apply #'dict "type" type "ns" ns fields))))
             (begin (var)
               (let ((meta (when var (var-display-fields var))))
                 (setq name (if meta (gethash "name" meta) "<fixture>")
                       began (get-internal-real-time) index (length (gethash name results)))
                 (incf (gethash "var" summary))
                 (when meta (setf (gethash name locations) (test-location meta)))))
             (assertion (kind fields)
               (unless name (begin hook))
               (let ((result (test-assertion fields ns name index (gethash name locations (dict)) traces)))
                 (incf index)
                 (incf (gethash "test" summary))
                 (incf (gethash kind summary))
                 (unless (equal kind "pass")
                   (setf (gethash (miriclj::qualified-name ns name) failed) t))
                 (push result (gethash name results))))
             (finish ()
               (setf (gethash name times) (dict "elapsed-time" (test-elapsed began)))
               (when stream
                 (emit "end-var" "var" name "summary" summary
                       "results" (reverse (remove "pass" (gethash name results)
                                                  :key (lambda (r) (gethash "type" r)) :test #'equal))))
               (setq name nil))
             (record-event (event)
               (let* ((fields (stored-meta-fields event)) (kind (wire-name (gethash "type" fields))))
                 (cond ((equal kind "begin-test-var")
                        (when (zerop depth) (begin (gethash "var" fields)))
                        (incf depth))
                       ((equal kind "end-test-var")
                        (when (zerop (decf depth)) (finish)))
                       ((member kind '("pass" "fail" "error") :test #'equal)
                        (assertion kind fields))))
               nil)
             (fixtures (key)
               (let ((meta (miriclj::clj-namespace-meta (gethash ns miriclj::*namespaces*))))
                 (miriclj::invoke-value-1 (miriclj::read-var "clojure.test/join-fixtures")
                                          (miriclj::value-get meta (miriclj::keyword-value key)))))
             (run-var (var each)
               (miriclj::invoke-value-1 each
                 (lambda () (miriclj::invoke-value-1 (miriclj::read-var "clojure.test/test-var") var))))
             (run-vars (each)
               ;; Stop between tests so both fixtures get to run their
               ;; teardown code after calling the test function.
               (dolist (var vars)
                 (miriclj::cache-failure (lambda () (run-var var each)) #'fixture-error)
                 (when (and fast (plusp (hash-table-count failed))) (return))))
             (run ()
               (if hook (miriclj::invoke-value-0 hook)
                   (let ((once (fixtures "clojure.test/once-fixtures"))
                         (each (fixtures "clojure.test/each-fixtures")))
                     (miriclj::invoke-value-1 once (lambda () (run-vars each))))))
             (fixture-error (condition trace)
               (dolist (var vars) (setf (gethash (miriclj::clj-var-qualified-name var) failed) t))
               (miriclj::with-caught-throw condition trace
                 (lambda ()
                   (assertion "error" (dict "type" "error" "actual" condition
                                            "message" "Uncaught exception outside a test"))
                   (finish)))))
      (incf (gethash "ns" summary))
      (setf (gethash ns (gethash "results" report)) results
            (gethash ns (gethash "locations" report)) locations
            (gethash ns (gethash "var-elapsed-time" report)) times)
      (emit "begin-ns")
      ;; Bind the reporter per invocation. A future can convey its binding
      ;; past the run, so detach the request and its report on every exit.
      (let ((sink #'record-event))
        (unwind-protect
             (miriclj::call-with-var-bindings
               (list (cons (miriclj::var-at "clojure.test/report")
                           (lambda (event) (when sink (funcall sink event)))))
               (lambda () (miriclj::cache-failure #'run #'fixture-error)))
          (setf sink nil)))
      (when name (finish))
      (maphash (lambda (key entries) (setf (gethash key results) (nreverse entries))) results)
      (let ((elapsed (test-elapsed start)))
        (setf (gethash ns (gethash "ns-elapsed-time" report)) elapsed)
        (emit "end-ns" "elapsed-time" elapsed)))))

(defun run-tests (job)
  (multiple-value-bind (groups picked) (selected-tests job)
    (when (eq picked :missing) (return-from run-tests (dict "status" '("namespace-not-found"))))
    (let* ((start (get-internal-real-time)) (failed (dict)) (traces (dict))
           (report (dict "summary" (dict "ns" 0 "var" 0 "test" 0 "pass" 0 "fail" 0 "error" 0)
                         "results" (dict) "locations" (dict) "ns-elapsed-time" (dict) "var-elapsed-time" (dict))))
      (with-session job
        (lambda ()
          (miriclj::with-clojure-diagnostics (nil :eval)
            (loop for (ns . vars) in groups do
              (run-test-namespace job ns vars picked report failed traces)
              (when (and (query-flag (field job "fail-fast")) (plusp (hash-table-count failed))) (return))))))
      (setf (session-test-results (request-session job)) (cons failed traces)
            (gethash "elapsed-time" report) (test-elapsed start))
      report)))

(defun queue-test (job) (queue-job job #'run-tests))
(defun queue-test-stacktrace (job) (queue-job job #'test-stacktrace t))

(dolist (op '("cider/test" "cider/test-all" "cider/test-var-query" "cider/retest"))
  (register op 'queue-test "Run selected clojure.test Vars, or rerun the previous failures in this session."
            (dict) (dict "ns" "Loaded namespace." "tests" "Test names." "var-query" "Var and namespace filters."
                         "include" "Include metadata keys." "exclude" "Exclude metadata keys."
                         "fail-fast" "Stop after a failing test." "stream" "Send progress events.")
            (dict "summary" "Test counts." "results" "Assertions by namespace and Var."
                  "locations" "Test definition locations." "test-event" "Progress update.")))

(register "cider/test-stacktrace" 'queue-test-stacktrace "Show the causes of a test error in this session."
          (dict "ns" "Namespace." "var" "Test name." "index" "Zero-based assertion index.")
          (dict) (dict "class" "Exception type." "message" "Condition report." "stacktrace" "Clojure frames."))
