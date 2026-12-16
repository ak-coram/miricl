;;;; Clojure source diagnostics. Keep live syntax and values on the dynamic
;;;; path only. The debugger and request boundary receive detached descriptions.
(in-package :miriclj)

(defvar *diagnostic-reader* nil)
(defvar *diagnostic-operation* :eval)
(defvar *diagnostic-phase* :execution)
(defvar *diagnostic-form* nil)
(defvar *diagnostic-kind* nil)
(defvar *diagnostic-message* nil)
(defvar *diagnostic-help* nil)
(defvar *diagnostic-related* nil)
(defvar *diagnostic-steps* nil)
(defvar *diagnostic-name* nil)
(defvar *diagnostic-arity* nil)
(defvar *diagnostic-role* :toplevel)
(defvar *diagnostic-excerpt-budget* nil)
(defvar *binding-origins* nil)
(defvar *caught-throws* nil)

(defun clojure-frame-role (symbol)
  ;; Classify only the exact internal entry, before the runtime reduces
  ;; function identities to printed names. Unknown and interop frames stay.
  (case symbol
    (eval-source :clojure-evaluator)
    (submit-repl-source :clojure-submission)
    ((invoke-value invoke-value-0 invoke-value-1 invoke-value-2 invoke-value-3
      invoke-value-4 invoke-value-5 invoke-value-6 invoke-value-7 invoke-value-8
      invoke-clj-function invoke-clj-variadic invoke-other-value apply-values
      signal-condition-value throw-value invoke-protected-signaller
      invoke-condition-clauses raise-clj dispatch-protocol wrong-function-arity
      submit-repl-line wasi-repl-line wasi-read-input terminal-attempt
      with-caught-throw cache-failure eval-form eval-expanded-form process-top-level)
     :helper)))

(defun clojure-frames (frames)
  ;; RESTART-CASE and UNWIND-PROTECT can insert anonymous CL frames between
  ;; the host wrapper and its call to EVAL-SOURCE. Require both exact
  ;; endpoints and a matching owner source before folding any of them.
  (let ((between nil))
    (loop for rest on frames for frame = (car rest) do
      (case (getf frame :role)
        (:clojure-evaluator
         (setf (getf frame :role) :helper between (cdr rest)))
        (:clojure-submission
         (let ((source (getf (getf frame :site) :source)))
           (when (and source between)
             (loop for tail on between until (eq tail rest)
                   for middle = (car tail)
                   when (and (eq (getf middle :language) :common-lisp)
                             (eq (getf middle :role) :expression)
                             (equal source (getf (getf middle :site) :source)))
                     do (setf (getf middle :role) :helper))))
         (setf (getf frame :role) :helper between nil))))
    frames))

(defmacro with-clojure-diagnostics ((reader operation) &body body)
  `(let* ((miricl-debugger:*diagnostic-provider* #'clojure-diagnostic)
          (miricl-debugger::*frame-role* #'clojure-frame-role)
          (*diagnostic-reader* ,reader) (*diagnostic-operation* ,operation)
          (miricl-compiler::*hir-request-key* (when *diagnostic-reader* (vector)))
          ;; A single request can generate many top-level payloads. Stop
          ;; collecting excerpts before giving up operation coordinates.
          (*diagnostic-excerpt-budget* 16384)
          (miricl-compiler::*hir-location-budget* 65536)
          (*diagnostic-phase* :execution) (*diagnostic-form* nil)
          (*diagnostic-kind* nil) (*diagnostic-message* nil)
          (*diagnostic-related* nil) (*diagnostic-help* nil)
          (*diagnostic-name* nil) (*diagnostic-arity* nil) (*diagnostic-role* :toplevel)
          (*diagnostic-steps* nil))
     ,@body))

(defun diagnostic-text (text &optional (limit 192))
  (unless (stringp text) (return-from diagnostic-text "…"))
  (if (> (length text) limit)
      (concatenate 'string (subseq text 0 limit) "…")
      (copy-seq text)))

(defun diagnostic-value (value)
  ;; This path never requests the contents of a lazy sequence, a record's
  ;; user-defined methods, a foreign object or an arbitrary Lisp printer.
  (handler-case
      (diagnostic-text
        (with-output-to-string (s) (write-clj-value value s t (cons 24 nil))))
    (error () "#<value>")))

(defun form-preview (form)
  ;; Do not reconstruct a Clojure collection to get its text. Apart from
  ;; allocation, that can run hashing/comparison or change map order.
  (let ((left 24))
    (diagnostic-text
      (with-output-to-string (s)
        (labels ((show (node depth)
                   (decf left)
                   (cond
                     ((or (not (form-p node)) (> depth 4)) (write-string "…" s))
                     ((member (form-kind node) '(:symbol :keyword))
                      (when (eq :keyword (form-kind node)) (write-char #\: s))
                      (write-string (diagnostic-text (form-value node) 64) s))
                     ((eq (form-kind node) :literal)
                      (write-string (diagnostic-value (form-value node)) s))
                     (t
                      (let ((kind (form-kind node)))
                        (write-string (case kind (:vector "[") (:set "#{") (:map "{")
                                        (:js-array "#js [") (:js-object "#js {") (t "(")) s)
                        (loop for children = (form-value node) then (cdr children)
                              while (consp children) for index from 0 do
                          (when (plusp index) (write-char #\Space s))
                          (unless (plusp left) (write-string "…" s) (return))
                          (show (car children) (1+ depth)))
                        (write-char (case kind ((:vector :js-array) #\])
                                      ((:map :set :js-object) #\}) (t #\))) s))))))
          (show form 0))))))

(defun source-excerpt (text base start &optional marked-end)
  ;; The same file can appear in more than one submission. Use offsets
  ;; relative to this particular reader and cap the search in both directions.
  (let* ((position (- start base))
         (lo (if marked-end position (max 0 (- position 80))))
         (hi (min (length text) (+ position 160)
                  (if marked-end (- marked-end base) (length text)))))
    (when (and miricl-debugger:*diagnostic-excerpts* (<= 0 lo position hi))
      (loop while (and (< lo position)
                       (not (member (char text (1- position)) '(#\Return #\Newline))))
            do (decf position))
      (loop for i from (- start base) below hi
            when (member (char text i) '(#\Return #\Newline)) do (setf hi i) (return))
      (when (< position hi)
        (list :excerpt (subseq text position hi) :excerpt-start (+ base position))))))

(defun form-location (form &optional role (excerpt t))
  (let* ((reader *diagnostic-reader*)
         (cursor (and reader (not form) (eq *diagnostic-phase* :read-source)))
         (same (and reader form (eq (source-reader-stamp reader) (form-stamp form))))
         (file (if form (form-file form) (and reader (source-reader-file reader))))
         (base (when (or same cursor) (source-reader-base reader)))
         (start (if cursor (+ base (source-reader-index reader)) (and same (form-start form))))
         (end (when start
                (or (and cursor start) (form-end form)
                    (if (eq role :opener) (1+ start)
                        (+ base (source-reader-index reader))))))
         (revision (and (or same cursor) (source-reader-revision reader))))
    (when (and (stringp file) (or same (not form) (form-start form)))
      (append (list :source (diagnostic-text file 512)
                    :line (if form (form-line form) (source-reader-line reader))
                    :column (if form (form-column form) (source-reader-column reader)))
              (when role (list :role role))
              (when revision (list :revision (if (stringp revision) (diagnostic-text revision) revision)))
              (when (and start (<= base start end (+ base (length (source-reader-text reader)))))
                (list* :start start :end end
                       (when excerpt (source-excerpt (source-reader-text reader) base start))))))))

(defun current-operation-location (site)
  ;; A source name and even a caller-supplied revision can be reused. Only
  ;; the key for the active compilation permits a lookup.
  ;; Copy into the outgoing record, never into a site or retained code.
  (when (getf site :source)
    (let ((reader *diagnostic-reader*) (start (getf site :start)))
      (if (and (getf site :current-source) reader start (not (getf site :excerpt)))
          (append (source-excerpt (source-reader-text reader) (source-reader-base reader) start) site)
          site))))

;; Hold the pending step only while invoking the real expander and consuming
;; its result. A lexical miss, a sibling expression and a nested macroexpand
;; query restore their own parent chain.
(defstruct (expansion-step (:constructor expansion-step (operator source kind)))
  operator source kind (status :failed) output)

(defun written-form ()
  ;; A custom hook can construct nodes without positions. Fall back only
  ;; to the actual invocation in this reader, never a similar printed form.
  (flet ((current (form)
           (and form (form-start form) *diagnostic-reader*
                (eq (source-reader-stamp *diagnostic-reader*) (form-stamp form)))))
    (or (when (current *diagnostic-form*) *diagnostic-form*)
        (loop for step in *diagnostic-steps* for form = (expansion-step-source step)
              when (current form) return form)
        *diagnostic-form*)))

(defun expansion-records ()
  (loop with result = nil for step in *diagnostic-steps* for index below 12
        for input = (expansion-step-source step)
        for output = (expansion-step-output step)
        for site = (and input (form-location input :invocation nil))
        do (push (append (list :operator (diagnostic-text (expansion-step-operator step) 96)
                               :status (expansion-step-status step) :kind (expansion-step-kind step))
                         (when site (list :site site))
                         (when (and (< index 4) miricl-debugger:*diagnostic-values*)
                           (append (when input (list :input (form-preview input)))
                                   (when output (list :output (form-preview output))))))
                 result)
        finally (return result)))

(defun one-edit-p (a b)
  ;; Restrict a suggestion to a single insertion, deletion, substitution
  ;; or adjacent transposition. Both inputs are short, already-visible names.
  (let* ((n (length a)) (m (length b)) (i (mismatch a b)))
    (and i
         (cond ((= n m)
                (or (string= a b :start1 (1+ i) :start2 (1+ i))
                    (and (< (1+ i) n) (char= (char a i) (char b (1+ i)))
                         (char= (char b i) (char a (1+ i)))
                         (string= a b :start1 (+ i 2) :start2 (+ i 2)))))
               ((= n (1+ m)) (string= a b :start1 (1+ i) :start2 i))
               ((= m (1+ n)) (string= a b :start1 i :start2 (1+ i)))))))

(defun nearby-local (spelling environment)
  (when (and (<= 3 (length spelling) 64) (not (find #\/ spelling)))
    (let ((answer nil))
      (loop for pair in environment repeat 64 for candidate = (symbol-name (car pair))
            when (and *binding-origins* (gethash (cdr pair) *binding-origins*)
                      (<= 3 (length candidate) 64)
                      (not (find #\/ candidate)) (one-edit-p candidate spelling)) do
              (cond ((null answer) (setf answer pair))
                    ((not (eq (car answer) (car pair))) (return-from nearby-local nil))))
      answer)))

(defun bind-local (name value environment source)
  (let ((environment (miriclj.hir::bind-value name value environment)))
    (when (and source (form-start source) (not (form-generated-p source)))
      (unless *binding-origins* (setf *binding-origins* (make-hash-table :test 'eq)))
      (when (< (hash-table-count *binding-origins*) 1024)
        (setf (gethash (cdar environment) *binding-origins*) source)))
    environment))

(defun resolution-error (form environment)
  (let* ((name (form-value form))
         (slash (and (> (length name) 1) (position #\/ name)))
         (owner (and slash (subseq name 0 slash)))
         (near (nearby-local name environment))
         (site (and near *binding-origins* (gethash (cdr near) *binding-origins*)))
         (*diagnostic-help* (when near
                              (list (format nil "Did you mean the local ~A?" (symbol-name (car near))))))
         (*diagnostic-related* (when site (list (form-location site :binding))))
         (*diagnostic-kind* :resolution))
    (when (and owner (not (gethash owner *namespaces*))
               (not (gethash (qualified-name *current-namespace* owner) *namespace-aliases*)))
      (syntax-error-at :namespace-alias form "Cannot resolve ~A. No namespace or alias ~A in ~A"
                       name owner *current-namespace*))
    (compile-error-at form "Unable to resolve ~A in ~A" name *current-namespace*)))

(defun clojure-call-p (frame)
  (and (eq (getf frame :language) :clojure)
       (not (eq (getf frame :role) :helper))
       (getf frame :site)))

(defun captured-calls ()
  ;; Only Clojure coordinates and names survive a delay or a future.
  ;; Do not render anything or retain the live stack or source text.
  (handler-case
      (loop with count = 0 for frame in (miricl-debugger::%frames)
            for site = (clojure-call-p frame)
            when site collect frame and do
              (remf site :current-source)
              (remf site :excerpt)
              (remf site :excerpt-start)
              (setf (getf frame :site) site)
              (incf count)
            end until (= count 8))
    (error () nil)))

(defun copy-calls (item)
  ;; The bounded list contains only frame/position records generated here.
  (cond ((consp item) (mapcar #'copy-calls item))
        ((stringp item) (copy-seq item))
        (t item)))

(defun caught-calls (condition)
  (when (typep condition 'clj-error)
    (or (cdr (assoc condition *caught-throws*)) (captured-calls))))

(defun with-caught-throw (condition trace thunk)
  ;; A caught occurrence belongs to the handler (or a cached failure).
  ;; Throwing the same object independently later starts a fresh occurrence.
  (let ((*caught-throws* (if (and trace (< (length *caught-throws*) 16))
                             (acons condition trace *caught-throws*) *caught-throws*)))
    (funcall thunk)))

(defun cache-failure (thunk on-error)
  (let ((seen nil) (trace nil))
    (handler-case
        (handler-bind ((clj-error (lambda (c) (setf seen c trace (caught-calls c)))))
          (funcall thunk))
      (error (condition) (funcall on-error condition (and (eq seen condition) trace))))))

(defun exception-causes (condition)
  (loop for current = (clj-error-cause condition) then (clj-error-cause current)
        while current repeat 4
        for exception = (typep current 'clj-error)
        for message = (and exception (clj-error-message current))
        for data = (and exception (clj-error-data current))
        for frames = (cdr (assoc current *caught-throws*))
        collect (append (list :kind (if exception (clj-error-category current) :cause)
                              :message (cond ((stringp message) (diagnostic-text message))
                                             (exception (diagnostic-value message))
                                             (t "Foreign exception")))
                        (when (and data miricl-debugger:*diagnostic-values*)
                          (list :data (diagnostic-value data)))
                        (when frames (list :frames (copy-calls frames))))
        while exception))

(defun clojure-diagnostic (condition base)
  (let* ((exception (typep condition 'clj-error))
         (category (and exception (clj-error-category condition)))
         (kind (or *diagnostic-kind* category (and (typep condition 'file-error) :io) (getf base :kind)))
         (phase (if (and (eq *diagnostic-phase* :macroexpansion)
                         (member category '(:arity :argument :ex-info)))
                    :macro-syntax-check *diagnostic-phase*))
         (frames (clojure-frames (getf base :frames)))
         (active (find-if #'clojure-call-p frames))
         (executing (member phase '(:execution :print-eval-result)))
         (site (and executing (getf active :site)))
         (written (written-form))
         (primary (or (current-operation-location site)
                      (when (and *diagnostic-reader* (null written) (eq kind :io) (eq phase :read-source))
                        (list :source (diagnostic-text (source-reader-file *diagnostic-reader*) 512)))
                      (form-location written
                        (cond ((eq category :incomplete) (if written :opener :end-of-input))
                              ((member phase '(:macroexpansion :macro-syntax-check)) :invocation)
                              ((and written (form-generated-p written)) :invocation)
                              (executing :invocation)))))
         (steps (if site (getf site :expansion) (expansion-records)))
         (previous (and exception (second (assoc condition *caught-throws*))))
         (related (append (when previous
                            (let ((site (copy-calls (getf previous :site))))
                              (setf (getf site :role) :original-throw)
                              (list (list* :label "original throw" site))))
                          (when (and (not executing) (getf (getf active :site) :source))
                            (list (list* :label (if (eq phase :read-source) "read from" "called from")
                                         (getf active :site))))
                          *diagnostic-related*))
         (data (and exception (clj-error-data condition)))
         (causes (when exception (exception-causes condition))))
    ;; The base record can describe the CL submission wrapper. Keep the
    ;; original class, severity, report, event identity and full raw trace.
    (dolist (field '(:primary :related :expansion :definition :help :notes :argument :form :form-number))
      (remf base field))
    (setf (getf base :language) :clojure
          (getf base :namespace) (diagnostic-text *current-namespace*)
          (getf base :kind) kind
          (getf base :phase) phase
          (getf base :operation) *diagnostic-operation*)
    (when *diagnostic-message* (setf (getf base :message) (diagnostic-text *diagnostic-message* 512)))
    (when primary (setf (getf base :primary) primary))
    (when steps
      (when (and (eq phase :compile-syntax-check) written (form-generated-p written))
        (let ((last (car (last steps))))
          (setf (getf last :status) :invalid-result)
          (when miricl-debugger:*diagnostic-values*
            (setf (getf last :output) (form-preview written)))))
      (setf (getf base :expansion) steps))
    (when (or (nthcdr 12 *diagnostic-steps*)
              (and *diagnostic-excerpt-budget*
                   (or (not (plusp *diagnostic-excerpt-budget*))
                       (not (plusp miricl-compiler::*hir-location-budget*)))))
      (setf (getf base :truncated) t))
    (when *diagnostic-help* (setf (getf base :help) *diagnostic-help*))
    (when related (setf (getf base :related) related))
    (when (and data miricl-debugger:*diagnostic-values*) (setf (getf base :data) (diagnostic-value data)))
    (when causes (setf (getf base :causes) causes))
    (when (and executing active) (setf (getf base :definition) (getf active :name)))
    base))
