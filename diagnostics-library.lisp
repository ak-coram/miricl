;;;; Short-lived source provenance and detached condition descriptions.
(in-package #:miricl-debugger)

(defvar *diagnostic-context* nil
  "Property list mapping a compiled :PATH back to :SOURCE and :TEXT.
Supply :REVISION, :START, :LINE and :COLUMN for a region of a larger buffer.")
(defvar *diagnostic-observer* nil
  "Function called with a copy of each diagnostic and its condition.")
(defvar *diagnostic-provider* nil
  "Function of a condition and a diagnostic that can supply a replacement diagnostic.")
(defvar *diagnostic-excerpts* t
  "When true, include source excerpts in diagnostics when available.")
(defvar *diagnostic-values* t
  "When true, allow diagnostics to include previews of Lisp values.")
(defvar *frame-role* nil)
(defvar *origin* nil)
(defvar *definition* nil)
(defvar *related-binding* nil)
(defvar *rejected-cell* nil)
(defvar *operation* nil)
(defvar *phase* nil)
(defvar *artifact* nil)
(defvar *section-start* nil)
(defvar *reporting* nil)
(defvar *report-hook* nil)
(defvar *diagnostic-cancellation* nil)
(defvar *block-origins* nil)

;; The service handling a request can name its cancellation condition.
;; Errors in secondary descriptions and observers are local to the report.
;; Cancellation still leaves through the enclosing request handler.
(defun %secondary-error (condition fallback)
  (when (and *diagnostic-cancellation* (typep condition *diagnostic-cancellation*))
    (error condition))
  fallback)

(defun %input-info (source &key text revision (start 0) (line 1) (column 1) operation)
  (check-type source string)
  (check-type text (or null string))
  (check-type revision (or null string (unsigned-byte 30)))
  (when (and (stringp revision) (> (length revision) 128))
    (error "Source revision exceeds 128 characters."))
  (check-type start (integer 0 *))
  (check-type line (integer 1 *))
  (check-type column (integer 1 *))
  (vector source operation text (if (stringp revision) (copy-seq revision) revision)
          start line column nil nil nil nil))

(defun %call-with-input (stream function &key (source "<stream>") text revision
                                           (start 0) (line 1) (column 1) operation)
  (let* ((outer *diagnostic-context*)
         (remap (and (eq operation :compile-file) (equal (getf outer :path) source)))
         (*diagnostic-context* nil)
         (*origin* nil) (*phase* nil) (*definition* nil) (*operation* operation) (*artifact* nil)
         (info (if remap
                   (%input-info (getf outer :source) :operation operation
                     :revision (getf outer :revision) :text (getf outer :text)
                     :start (or (getf outer :start) 0) :line (or (getf outer :line) 1)
                     :column (or (getf outer :column) 1))
                   (%input-info source :operation operation :text text :revision revision
                     :start start :line line :column column))))
    (miricl::%%debugger 14 stream info)
    (unwind-protect (funcall function) (miricl::%%debugger 15))))

(defmacro with-diagnostic-input ((stream &rest options) &body body)
  "Track source locations read from STREAM while running BODY. OPTIONS can supply
:SOURCE, :TEXT, :REVISION, :START, :LINE, :COLUMN and :OPERATION."
  (list* '%call-with-input stream (list 'function (list* 'lambda nil body)) options))

(defun %computed-origin (operation form)
  ;; A boundary that accepts an object has no textual spelling for it.
  ;; The invoking form can still be described independently.
  (vector (vector nil operation nil nil 0 1 1 nil nil
                  (or *origin* (miricl::%%debugger 16)) nil)
          form nil nil nil nil nil nil (and (consp form) (car form))))

;; An occurrence is #(input object start end parent cell steps truncated
;; original-operator). Step payloads are transient. Do not copy any of
;; these references to the public record or a compiled function.
(defun %origin (form parent &optional cell)
  (let* ((pending (miricl::%%debugger 18))
         (result (and pending (eq form (svref pending 1))
                      (or (eq parent (svref pending 4)) (not parent)
                          (eq (svref parent 1) (svref (svref pending 4) 1)))
                      pending))
         (found (or (and (or cell (consp form)) (miricl::%%debugger 17 form cell))
                    (and *block-origins* (or (and cell (gethash cell *block-origins*))
                                            (and (consp form) (gethash form *block-origins*)))))))
    (cond
      ((and found (eq (svref found 1) form)
            (or (not cell) (not (svref found 5)) (eq cell (svref found 5)) (consp form))
            (or (atom form) (eq (car form) (svref found 8))))
       ;; A directly returned operand carries the actual forwarding step.
       ;; A separately written child recovered under a generated wrapper
       ;; has its own occurrence. In particular DEFUN did not generate the
       ;; macro calls in a written body. Copies fall back to the invocation.
       (or result found))
      (result result)
      (t parent))))

(defun %remember (form origin &optional cell)
  ;; Prepared file code has a new spine. Keep its known correspondence,
  ;; including a queued block whose source reader has moved to another file.
  ;; Atoms are identified by their rewritten operand cell. Never index a
  ;; variable, literal or repeated argument by the value itself.
  (when (and origin (or (consp form) cell))
    (let* ((cell (and (atom form) cell)) (key (or cell form)) (mark (copy-seq origin)))
      (setf (svref mark 1) form (svref mark 5) cell (svref mark 8) (and (consp form) (car form)))
      (when (and *block-origins* (< (hash-table-count *block-origins*) 8192))
        (setf (gethash key *block-origins*) mark))
      (unless (miricl::%%debugger 17 form cell) (miricl::%%debugger 19 key mark))))
  form)

(defun %defer-source (form)
  ;; The reader's index will be reused on the next READ. Save only known
  ;; occurrences, without re-reading or traversing arbitrary macro results.
  (when (and *block-origins* (consp form))
    (dolist (mark (miricl::%%debugger 26))
      (when (>= (hash-table-count *block-origins*) 8192) (return))
      (let ((object (svref mark 1)) (cell (svref mark 5)))
        (when (and (consp object) (eq mark (miricl::%%debugger 17 object)))
          (setf (gethash object *block-origins*) mark))
        (when (and cell (not (consp object)))
          (setf (gethash cell *block-origins*) mark))))))

(defun %short (text &optional (limit 192))
  (if (> (length text) limit)
      (concatenate 'string (subseq text 0 (- limit 3)) "...") (copy-seq text)))

(defun %name (symbol &optional qualified)
  (cond ((symbolp symbol)
         (let* ((package (symbol-package symbol))
                (name (%short (symbol-name symbol) 128)))
           (if (and qualified package (package-name package))
               (concatenate 'string (%short (package-name package) 128)
                 (if (eq (nth-value 1 (find-symbol (symbol-name symbol) package)) :external) ":" "::") name)
               name)))
        ((and (consp symbol) (eq (car symbol) 'setf) (consp (cdr symbol)) (symbolp (cadr symbol)))
         (concatenate 'string "(SETF " (%name (cadr symbol) qualified) ")"))
        (t "<anonymous>")))

(defun %small-real-p (value)
  (or (floatp value)
      (and (rationalp value) (<= (integer-length (numerator value)) 128)
           (<= (integer-length (denominator value)) 128))))

(defun %preview (datum)
  ;; Summarize before invoking the ordinary printer. Do not dispatch on
  ;; arbitrary user values or traverse an unbounded spine, array or bignum.
  (handler-case
      (let ((*print-pretty* nil) (*print-level* 5) (*print-length* 8)
            (*print-base* 10) (*print-radix* nil) (*print-readably* nil)
            (*print-case* :upcase) (*print-circle* nil))
        (%short (prin1-to-string
                  (if (or (and (typep datum 'ratio) (%small-real-p datum))
                          (and (complexp datum) (%small-real-p (realpart datum))
                               (%small-real-p (imagpart datum))))
                      datum (miricl-compiler::compiler-input-summary datum)))))
    (error (c) (%secondary-error c "<unavailable>"))))

(defun %steps (origin detail)
  (let ((steps nil) (count 0))
    (when origin
      (dolist (step (svref origin 6))
        (when (> (incf count) 16) (return))
        (let ((name (%name (svref step 0))) (done (svref step 4)))
          (push (if detail
                    (append (list :operator name
                                  :kind (if (consp (svref step 1)) :macro :symbol-macro)
                                  :status (if done :expanded :failed))
                      (when (svref step 3) (list :hook t))
                      (when (and *diagnostic-values* (<= count 4))
                        (append (list :input (%preview (svref step 1)))
                          (when done (list :output (%preview (svref step 2)))))))
                    name)
            steps))))
    steps))

(defun %line-end-p (character)
  (or (char= character #\Newline) (char= character #\Return)))

(defun %location (origin level &optional definition leaf)
  ;; Only a live report (LEVEL = NIL) needs the external plist. Compiled
  ;; sites receive the same coordinates directly. A retained excerpt stops
  ;; at the marked leaf, even when other forms share its line.
  (when origin
    (let* ((info (svref origin 0)) (source (or (svref info 0) "<repl>"))
           (text (svref info 2)) (revision (svref info 3))
           (base (or (svref info 4) 0))
           (line (or (svref info 5) 1)) (column (or (svref info 6) 1))
           (start (svref origin 2)) (end (svref origin 3))
           (role (if (svref origin 6) :invocation :expression))
           (where (unless level (append (list :source (%short source 1024) :role role)
                                  (when revision (list :revision (if (stringp revision)
                                                                  (copy-seq revision) revision)))))))
      (unless (and text start (<= 0 start (length text)))
        (return-from %location (and (svref info 0) where)))
      (setq end (min (length text) (max start (or end (1+ start)))))
      (let* ((position (miricl::%%debugger 27 info start))
             (left (cdr position)) (excerpt nil))
        (unless (and position (<= left start))
          (setf (svref info 8) t)
          (return-from %location where))
        (incf line (car position))
        (when (plusp left) (setq column 1))
        (incf column (- start left))
        (when (and *diagnostic-excerpts* (or (not level) (eql level 0) leaf))
          (setq left (if leaf start (max left (- start 80))))
          (let* ((limit (min (+ left 200) (if leaf end (length text))))
                 (right (or (position-if #'%line-end-p text :start start :end limit) limit)))
            (when (< left right) (setq excerpt (subseq text left right)))))
        (if level
            (miricl-compiler::make-hir-location level :common-lisp role
              (if definition :definition :operation) source revision
              (+ base start) (+ base end) line column nil nil excerpt
              (and excerpt (+ base left)) (%steps origin nil))
            (append where (list :start (+ base start) :end (+ base end) :line line :column column)
              (when excerpt (list :excerpt excerpt :excerpt-start (+ base left)))))))))

(defun %slot (condition name) (miricl::%%debugger 21 condition name))

(defun %detail-value-p (detail)
  (and *diagnostic-values*
       (or (cdr detail) (member (car detail)
         '(:unknown-keyword :odd-keywords :invalid-keyword :inactive-block :inactive-restart
           :unmatched-throw :element-type :function-designator
           :loop-variable :loop-driver :loop-clause :loop-using :missing-class
           :structure-form :structure-slot-value :structure-constructor)))))

(defun %array-problem-p (detail)
  (and (consp detail) (member (car detail) '(:array-contents :array-subscript :index-bounds))
       (consp (cdr detail)) (consp (cddr detail)) (consp (cdddr detail))
       (if (second detail)
           (and (not (eq (car detail) :index-bounds)) (typep (second detail) '(integer 0 255)))
           (not (eq (car detail) :array-contents)))
       (or (typep (fourth detail) '(integer 0 2147483647))
           (and (eq (car detail) :array-subscript) (second detail) (null (fourth detail))))))

(defun %arity-range (condition)
  ;; A supplied initarg need not be the triple from the runtime checker.
  (let ((range (car (%slot condition :arity))))
    (and (consp range) (consp (cdr range)) (consp (cddr range)) (null (cdddr range))
         (typep (first range) '(integer 0 2147483647))
         (typep (second range) '(integer 0 2147483647))
         (typep (third range) '(integer 0 2147483647))
         (<= (second range) (third range)) range)))

(defun %package-problem-p (detail)
  (and (consp detail) (member (car detail) '(:nonexternal-symbol :inaccessible-symbol :symbol-conflict :locked-package))
       (consp (cdr detail)) (stringp (cadr detail)) (packagep (cddr detail))))

(defun %rule-message (detail &optional expected)
  ;; The producing check selects the rule. A translated condition report
  ;; or a shared compatibility code supplies no evidence about the cause.
  (when (%array-problem-p detail)
    (let ((axis (second detail)) (actual (third detail)) (bound (fourth detail)))
      (return-from %rule-message
        (format nil "~A~A."
          (cond ((eq (car detail) :index-bounds) (format nil "Expected an index from 0 below ~D" bound))
                ((null axis) (format nil "Expected ~D array subscripts" bound))
                ((eq (car detail) :array-contents)
                 (format nil "Expected ~D elements along axis ~D" bound axis))
                (bound (format nil "Expected an index from 0 below ~D for axis ~D" bound axis))
                (t (format nil "Expected an integer index for axis ~D" axis)))
          (if *diagnostic-values* (format nil ", got ~A" (%preview actual)) "")))))
  (when (and (eq (car detail) :missing-slot)
             (consp (cdr detail)) (consp (cddr detail)) (consp (cdddr detail)))
    (return-from %rule-message
      (format nil "~A: the class ~A has no slot named ~A."
              (%name (fourth detail)) (%name (third detail)) (%name (second detail)))))
  (when (%package-problem-p detail)
    (return-from %rule-message
      (format nil (case (car detail)
                    (:nonexternal-symbol "~A is not external in package ~A.")
                    (:inaccessible-symbol "~A is not accessible in package ~A.")
                    (:locked-package "Cannot change ~A in locked package ~A.")
                    (t "Conflicting symbols named ~A in package ~A."))
              (%short (cadr detail)) (%short (or (package-name (cddr detail)) "<deleted>")))))
  (let ((reason
          (case (car detail)
            (:unmatched-close "Unexpected closing parenthesis")
            (:leading-dot "A dot in a list needs a preceding element")
            (:empty-pattern "An empty destructuring pattern requires NIL")
            (:dotted-tail "Only one object may follow a dot in a list")
            (:dot-token "A token made entirely of dots must be escaped")
            (:misplaced-comma "A comma requires an enclosing backquote")
            (:unknown-dispatch "Unknown dispatch macro character")
            (:source-position "Expected a nonnegative offset and positive line and column numbers")
            (:source-revision "Expected a revision string up to 128 characters or an unsigned 30-bit integer")
            (:external-format "Expected :DEFAULT or UTF-8 for a character file")
            (:dispatch-prefix "This dispatch character does not take a numeric prefix")
            (:read-eval-disabled "Read-time evaluation is disabled by *READ-EVAL*")
            (:reader-depth "Reader nesting exceeds 512 levels")
            (:empty-token "Expected a token")
            (:invalid-token "Invalid unescaped character in token")
            (:character-name "Unknown character name")
            (:radix "The #R radix must be an integer from 2 through 36")
            (:radix-digits "Expected an integer or ratio in the indicated radix")
            (:number-exponent "Decimal exponent magnitude exceeds 10000")
            (:ratio-zero "A ratio cannot have a zero denominator")
            (:complex-components "A complex number requires two real components")
            (:bit-syntax "A bit vector accepts only zero and one")
            (:vector-syntax "Expected a proper list of vector elements")
            (:vector-length "Elements do not match the specified vector length")
            (:array-rank "The #A rank must be an integer from 0 through 255")
            (:array-shape "Expected nested sequences matching the array dimensions")
            (:structure-form "#S requires a structure name followed by slot names and values in a proper list")
            (:structure-constructor "No default #S constructor is available for this structure name")
            (:structure-slot-value "Expected a value after the #S slot name")
            (:feature-form "Expected a feature name or an AND, OR or NOT feature expression")
            (:feature-not "NOT requires exactly one feature expression")
            (:missing-label "No preceding definition for reader label")
            (:duplicate-label "Duplicate reader label")
            (:label-number "A reader label requires a number")
            (:self-label "A reader label cannot refer directly to itself")
            (:colon-syntax "Invalid package marker in symbol name")
            (:unknown-package "Unknown package")
            (:package-names "The requested package names conflict")
            (:package-name-taken "Another package already uses this name")
            (:package-in-use "Other packages still use this package")
            (:loop-end "Expected another form or clause in LOOP")
            (:loop-variable "Expected a variable name in LOOP")
            (:loop-duplicate "Duplicate LOOP variable")
            (:loop-body "Expected a compound form in the LOOP body")
            (:loop-pattern "Expected a LOOP variable or destructuring pattern")
            (:loop-repeated "Repeated LOOP iteration clause")
            (:loop-direction "Conflicting LOOP iteration directions")
            (:loop-start "A descending LOOP needs an initial value")
            (:loop-driver "Expected an iteration clause after the LOOP variable")
            (:loop-each "Expected EACH or THE after BEING in LOOP")
            (:loop-table "Expected IN or OF and a hash table in LOOP")
            (:loop-iterator "Expected a hash table or package iterator in LOOP")
            (:loop-using "Expected a matching hash key or value binding after USING in LOOP")
            (:loop-combination "Incompatible LOOP result clauses")
            (:loop-clause "Unrecognized LOOP clause")
            (:missing-class "No class with the requested name")
            (:no-applicable-method "No applicable method for the generic function")
            (:no-next-method "No next method for the generic function")
            (:no-primary-method "No primary method for the generic function")
            (:method-qualifiers "Invalid qualifiers for the method combination")
            (:function-designator "Expected a function or a symbol naming a function")
            (:dotted-list "Expected a proper list, found a non-list tail")
            (:circular-list "Expected a proper list, found a cycle")
            (:if-form "IF requires a test, a consequent and an optional alternative")
            (:quote-form "QUOTE requires exactly one object")
            (:function-form "FUNCTION requires exactly one name or lambda expression")
            (:function-name "Expected a function name or lambda expression")
            (:operator-name "Expected an operator name or lambda expression")
            (:setq-pair "SETQ requires a value form after each variable")
            (:setf-pair "SETF requires a value form after each place")
            (:the-form "THE requires a type and a value form")
            (:odd-keywords "Expected a value after the final keyword")
            (:odd-keyword-count "Expected pairs of keyword arguments")
            (:arity-range "Invalid argument count or arity range")
            (:invalid-keyword "Expected a symbol as a keyword argument")
            (:unknown-keyword "Unrecognized keyword argument")
            (:conflicting-tests "Cannot supply both :TEST and :TEST-NOT")
            (:apply-tail "The last argument to APPLY must be a proper list")
            (:array-options "Incompatible array initialization or displacement options")
            (:element-type (if expected
                               (format nil "Array element must have type ~A" (%preview (car expected)))
                               "Invalid array element"))
            (:empty-vector "Cannot pop a vector with a zero fill pointer")
            (:not-adjustable "Cannot extend a non-adjustable vector")
            (:inactive-restart "No active restart matches the requested designator")
            (:abort-returned "The ABORT restart returned instead of transferring control")
            (:missing-tag "No enclosing TAGBODY defines this GO tag")
            (:expired-tag "The target TAGBODY has already exited")
            (:inactive-block "No active enclosing BLOCK has this name")
            (:expired-target "The target of the transfer has already exited")
            (:invalid-transfer "Invalid control transfer target")
            (:unmatched-throw "No active CATCH matches the THROW tag")
            (:expired-frame "The debugger frame is no longer active"))))
    (when reason
      (if (%detail-value-p detail)
          (format nil (case (car detail)
                        ((:element-type :function-designator :function-name :operator-name)
                         "~A, got ~A.")
                        ((:if-form :quote-form :function-form :the-form)
                         "~A. Subforms supplied: ~A.")
                        (t "~A (~A).")) reason (%preview (cdr detail)))
          (concatenate 'string reason ".")))))

(defun %numeric-argument (condition)
  (let ((pair (car (%slot condition :numeric-argument))))
    (and (consp pair) (member (car pair) '(+ - * / 1+ 1- = /= < > <= >= min max
                                          zerop plusp minusp abs sqrt signum expt
                                          complex realpart imagpart rational float))
         (typep (cdr pair) '(integer 1 2147483647)) pair)))

(defun %basic-message (condition)
  ;; This is also the fallback for PRINC. No presentation context, handlers
  ;; or restart discovery belongs here. Explicit user reports run first.
  (let ((name (%slot condition :name))
        (detail (car (%slot condition :diagnostic-rule))))
    (cond
      ((consp detail) (%rule-message detail (%slot condition :expected-type)))
      ((and name (typep condition 'unbound-variable))
       (format nil "~A has no value." (%name (car name))))
      ((and name (typep condition 'undefined-function))
       (format nil "Undefined function: ~A." (%name (car name))))
      ((and name (typep condition 'unbound-slot))
       (format nil "The slot ~A is unbound." (%name (car name))))
      ((typep condition 'type-error)
       (let ((expected (%slot condition :expected-type)) (datum (%slot condition :datum))
             (argument (%numeric-argument condition)))
         (cond ((and argument expected)
                (format nil "~A expected ~A for argument ~D~A."
                  (%name (car argument)) (%preview (car expected)) (cdr argument)
                  (if (and datum *diagnostic-values*) (format nil ", got ~A" (%preview (car datum))) "")))
               ((and datum expected *diagnostic-values*)
                (format nil "Expected ~A, got ~A." (%preview (car expected)) (%preview (car datum))))
               (expected (format nil "Expected ~A." (%preview (car expected)))))))
      ((typep condition 'arithmetic-error)
       (let ((op (%slot condition :operation)) (operands (%slot condition :operands)))
         (when op
           (format nil "~A in ~A~A."
             (if (typep condition 'division-by-zero) "Division by zero" "Arithmetic error")
             (%name (car op)) (if (and operands *diagnostic-values*)
                                  (format nil " with operands ~A" (%preview (car operands))) "")))))
      ((typep condition 'file-error)
       (let ((path (car (%slot condition :pathname))))
         (if path (format nil "~A ~A." (case (car (%slot condition :operation))
                                         (:load "Cannot load") (:open "Cannot open") (t "File error for"))
                           (cond ((pathnamep path) (%short (namestring path) 512))
                                 ((stringp path) (%short path 512))
                                 (t (%preview path)))) "File error.")))
      ((typep condition 'package-error)
       (let ((package (car (%slot condition :package))))
         (when package
           (format nil "Package error for ~A."
                   (if (packagep package) (%short (or (package-name package) "<deleted>"))
                       (%preview package))))))
      ((typep condition 'end-of-file) "End of file.")
      ((typep condition 'program-error)
       (let ((arity (%arity-range condition)))
         (when arity
           (let ((n (first arity)) (min (second arity)) (max (third arity)))
             (format nil "Wrong number of arguments. Expected ~A, got ~D."
                     (cond ((= min max) min) ((= max 2147483647) (format nil "at least ~D" min))
                           (t (format nil "~D to ~D" min max))) n))))))))

(defun %class (condition) (miricl::%%debugger 22 condition))

(defun %kind (condition)
  (typecase condition
    (unbound-variable :unbound-variable) (undefined-function :undefined-function)
    (unbound-slot :unbound-slot) (type-error :type-error)
    (division-by-zero :division-by-zero) (arithmetic-error :arithmetic-error)
    (end-of-file :end-of-file) (reader-error :reader-error) (parse-error :parse-error)
    (file-error :file-error) (stream-error :stream-error) (package-error :package-error)
    (print-not-readable :print-not-readable) (control-error :control-error)
    (miricl-js:javascript-error :javascript-error)
    (miricl-js:javascript-unavailable :javascript-unavailable)
    (miricl-threads:abnormal-exit :abnormal-exit) (miricl-threads:thread-error :thread-error)
    (miricl-threads:timeout :timeout)
    (miricl-compiler::compiler-input-error :compiler-input-error)
    (miricl-compiler::hir-code-input-error :hir-code-input-error)
    (program-error (if (%arity-range condition) :arity :program-error))
    (style-warning :style-warning) (warning :warning)
    (simple-error :simple-error) (error :error) (t :condition)))

(defun %report (condition)
  (let ((name (%name (%class condition))))
    (if *reporting* name
        ;; A circle detection pass can invoke an arbitrary :REPORT twice.
        (let ((*reporting* t) (*print-readably* nil) (*print-pretty* nil)
              (*print-length* 12) (*print-level* 6) (*print-circle* nil)
              (*break-on-signals* nil) (*debugger-hook* nil))
          (handler-case (%short (let ((*macroexpand-hook* (or *report-hook* *macroexpand-hook*)))
                                   (princ-to-string condition)) 2048)
            (error (c) (%secondary-error c (concatenate 'string name " (condition report failed)"))))))))

(defun %frames (&optional saved)
  ;; The runtime supplies the original indices and owner at capture. Names
  ;; alone do not prove a site, a language or an inspectable frame.
  (let ((frames nil) (id 0))
    (dolist (pair (miricl::%%debugger 23 (not saved)))
      (let* ((name (car pair))
             (site (and (cdr pair) (miricl-compiler::frame-location-plist (cdr pair))))
             (role (or (and (not saved)
                            (member name '(miricl::%%debugger %frames %describe %diagnostic condition-diagnostic %event))
                            :helper)
                       (and *frame-role* name (symbolp name) (funcall *frame-role* name))
                       (getf site :role) (and (not name) :helper)))
             (label (or (getf site :name) (and name (%name name t)) "<anonymous>")))
        (unless *diagnostic-excerpts* (remf site :excerpt) (remf site :excerpt-start))
        (push (append (list :id id :name label)
                (when role (list :role role))
                (when site (list :site site :language (or (getf site :language) :common-lisp)))) frames)
        (incf id)))
    (when (and saved (> (miricl::%%debugger 8) id))
      (push (list :name "older calls omitted" :role :omitted) frames))
    (nreverse frames)))

(defun %unfinished (reason)
  (case reason
    (40 "list") (34 "string") (39 "quote") (96 "backquote") (44 "comma")
    (35 "dispatch") (256 "block comment") (otherwise "token")))

(defun %pattern-location (condition)
  ;; Paths run from the failing subpattern outwards. A default, keyword
  ;; or &WHOLE binding need not have an operand in the written invocation.
  ;; Treat condition initargs as arbitrary objects, including circular lists.
  (let ((parts (car (%slot condition :pattern-path))) (route nil))
    (loop repeat 16 while (consp parts) do (push (pop parts) route))
    (when (and route (null parts))
      (let ((first (car route)) (labels nil))
        (dolist (part route)
          (push (cond ((typep part '(integer 1 2147483647))
                       (format nil (if labels "element ~D" "argument ~D") part))
                      ((typep part '(integer -2147483647 -1))
                       (format nil "optional parameter ~D" (- part)))
                      ((member part '(&whole &aux &rest)) (%name part))
                      ((and (consp part) (symbolp (car part)) (null (cdr part)))
                       (format nil "keyword ~A" (%name (car part))))
                      (t (return-from %pattern-location nil))) labels))
        (append (list :path (format nil "Destructuring ~{~A~^ / ~}" (nreverse labels)))
                (when (and (integerp first) (plusp first)) (list :argument first)))))))

(defun %syntax-path (origin datum)
  ;; On rejection of computed syntax, look for the actual rejected cell
  ;; (or list), never an EQ name or literal. Give up on a second route,
  ;; a cycle or incomplete search. Do not descend into quoted data.
  (when (and origin (not (svref origin 2)) (or *rejected-cell* (consp datum)))
    (let ((fuel 512) (found nil))
      (labels ((walk (form route depth)
                 (when (> depth 16) (return-from %syntax-path nil))
                 (when (and (consp form) (not (eq (car form) 'quote)))
                   (loop for cell = form then (cdr cell) for index from 0
                         while (consp cell) do
                     (when (minusp (decf fuel)) (return-from %syntax-path nil))
                     (when (if *rejected-cell* (eq cell *rejected-cell*) (eq (car cell) datum))
                       (when found (return-from %syntax-path nil))
                       (setq found (cons (cons (car form) index) route)))
                     (when (consp (car cell))
                       (walk (car cell) (cons (cons (car form) index) route) (1+ depth)))))))
        (walk (svref origin 1) nil 0))
      (let ((route (nreverse found)) (parts nil))
        (loop while route for step = (pop route) for op = (car step) for n = (cdr step) do
          (let ((group (case op
                         ((let let*) (when (= n 1) "binding"))
                         ((lambda multiple-value-bind) (when (= n 1) "parameter"))
                         ((defun defmacro) (when (= n 2) "parameter"))
                         ((flet labels macrolet) (when (= n 1) "definition")))))
            (cond ((and group route)
                   (push (format nil "~A ~A ~D" op group (1+ (cdr (pop route)))) parts)
                   (when (and route (zerop (cdar route))) (pop route)))
                  ((and (eq op 'lambda) (>= n 2)) (push (format nil "LAMBDA body ~D" (1- n)) parts))
                  ((and (eq op 'setq) (oddp n)) (push (format nil "SETQ variable ~D" (ceiling n 2)) parts))
                  ((and (symbolp op) (plusp n)) (push (format nil "~A operand ~D" (%name op) n) parts))
                  (t (push (format nil "element ~D" (1+ n)) parts)))))
        (when parts (list :path (%short (format nil "~{~A~^ / ~}" (nreverse parts)) 512)))))))

(defun %input-error (condition)
  (when (and condition (typep condition 'miricl-compiler::compiler-input-error))
    (let ((context (miricl-compiler::compiler-error-context condition))
          (reason (miricl-compiler::compiler-error-reason condition)))
      (when (and (stringp context) (stringp reason))
        (append (list :context (%short context) :reason (%short reason))
          (%syntax-path *origin* (miricl-compiler::compiler-error-datum condition))
          (when *diagnostic-values* (list :actual (%preview (miricl-compiler::compiler-error-datum condition)))))))))

(defun %metadata (condition kind)
  (let ((detail (car (%slot condition :diagnostic-rule))))
    (when (%package-problem-p detail)
      (return-from %metadata
        (list :rule (car detail) :name (%short (cadr detail))
              :package (%short (or (package-name (cddr detail)) "<deleted>")))))
    (when (%array-problem-p detail)
      (let ((expected (%slot condition :expected-type)))
        (return-from %metadata
          (append (list :rule (car detail))
                  (when (second detail) (list :axis (second detail)))
                  (when *diagnostic-values* (list :actual (%preview (third detail))))
                  (when (fourth detail) (list :limit (fourth detail)))
                  (when expected (list :expected (%preview (car expected))))))))
    (when (and (consp detail) (keywordp (car detail)))
      (return-from %metadata
        (append (list :rule (car detail))
                (when (%detail-value-p detail) (list :actual (%preview (cdr detail))))
                (let ((expected (%slot condition :expected-type)))
                  (when expected (list :expected (%preview (car expected)))))))))
  (case kind
    (:type-error
     (let ((expected (%slot condition :expected-type)) (actual (%slot condition :datum))
           (argument (%numeric-argument condition)))
       (append (when argument (list :operator (%name (car argument)) :argument (cdr argument)))
               (when expected (list :expected (%preview (car expected))))
               (when (and actual *diagnostic-values*) (list :actual (%preview (car actual)))))))
    (:arity
     (let ((range (%arity-range condition)))
       (when range
         (list :actual (car range) :minimum (second range) :maximum (third range)))))
    ((:undefined-function :unbound-variable :unbound-slot)
     (let ((name (%slot condition :name))) (when name (list :name (%name (car name) t)))))
    ((:arithmetic-error :division-by-zero)
     (let ((op (%slot condition :operation)) (operands (%slot condition :operands)))
       (append (when op (list :operator (%name (car op))))
         (when (and operands *diagnostic-values*) (list :actual (%preview (car operands)))))))
    (:file-error
     (let ((path (car (%slot condition :pathname))))
       (when (or (stringp path) (pathnamep path))
         (list :path (%short (if (stringp path) path (namestring path)) 512)))))
    (:compiler-input-error (%input-error condition))
    (:hir-code-input-error
     (let ((reason (miricl-compiler::hir-code-error-reason condition)))
       (when (stringp reason)
         (append (list :reason (%short reason))
                 (when *diagnostic-values*
                   (list :actual (%preview (miricl-compiler::hir-code-error-datum condition))))))))))

(defun %same-source (a b)
  (and a b (equal (getf a :source) (getf b :source))
       (equal (getf a :revision) (getf b :revision))
       (eql (getf a :start) (getf b :start)) (eql (getf a :end) (getf b :end))))

(defun %operand-site (pair origin here site)
  ;; A runtime ordinal need not be a source operand. Require an unexpanded
  ;; direct call at this very occurrence and no intervening execution in
  ;; its arguments. Look up the exact reader cell, never the failing value.
  (when (and pair origin (getf here :start) (not (svref origin 6))
             (or (not site) (%same-source site here))
             (eq (svref origin 8) (car pair)) (consp (svref origin 1))
             (eq (car (svref origin 1)) (car pair)))
    (let ((tail (cdr (svref origin 1))) (target nil))
      (loop for index from 1 to 64 while (consp tail) do
        (let ((item (car tail)))
          (when (or (consp item) (and (symbolp item) item (not (eq item t)) (not (keywordp item))))
            (return-from %operand-site nil))
          (when (= index (cdr pair)) (setq target tail))
          (setq tail (cdr tail))))
      (when (and (not tail) target)
        (let* ((child (%origin (car target) nil target)) (where (%location child nil)))
          (when (and child (eq (svref child 0) (svref origin 0))
                     (eq target (svref child 5)) (getf where :start)
                     (<= (getf here :start) (getf where :start) (getf where :end) (getf here :end)))
            where))))))

(defun %containing-invocation (origin)
  ;; A uniquely forwarded argument may have its own range. Do not lose
  ;; the written outer call that selected the argument in that case.
  (when (and origin (svref origin 6) (svref origin 2))
    (loop for i below 16 for child = origin then parent
          for parent = (svref child 4)
          while (and parent (eq (svref parent 0) (svref origin 0)))
          when (and (svref parent 2) (svref parent 3)
                    (< (svref parent 2) (svref origin 2))
                    (<= (svref origin 3) (svref parent 3)))
            return (%location parent nil)
          unless (svref parent 6) return nil)))

(defun %reader-origin (state condition)
  ;; In the completeness pass there is no occurrence table. The position
  ;; before the current token is still known. A rejected delimiter may be
  ;; after the last accepted object, as in (A . B C).
  (let* ((open (svref state 3)) (pos (svref state 5))
         (detail (and condition (car (%slot condition :diagnostic-rule))))
         (rule (and (consp detail) (car detail)))
         (point (case rule (:leading-dot pos) (:dotted-tail (max 0 (1- pos)))))
         (start (or point (and open (svref open 2)) (svref state 7))))
    (cond
      ((and open (not point) (svref open 3)) open)
      ((or open rule)
       (vector (svref state 6) nil start (max (1+ start) pos) open nil nil nil nil)))))

(defun %describe (condition severity phase operation provisional saved)
  (let* ((state (miricl::%%debugger 20)) (mode (and state (svref state 1)))
         (reading (eql mode 1)) (reason (and reading (svref state 2)))
         (root (and state (svref state 0))) (active (and state (svref state 4)))
         (input (and state (svref state 6)))
         (computed (and *origin* (not (svref *origin* 2))
                        (member (svref (svref *origin* 0) 1) '(:eval :compile))))
         ;; A LOAD from an EVAL-WHEN body can enter the reader directly
         ;; during compilation, before the next Lisp evaluation binding.
         (child (and input (eq (svref input 1) :load) *origin*
                     (not (eq input (svref *origin* 0)))))
         (origin (cond (reading (or (%reader-origin state condition) root))
                       (child (or active root))
                       ((and *origin* (typep condition 'miricl-compiler::compiler-input-error)) *origin*)
                       ((and computed (not (and active (svref active 6)))) *origin*)
                       ((and active (or (eq input (svref active 0))
                                        (and *origin* (eq (svref *origin* 0) (svref active 0))))
                             (or (null *phase*) (eq *phase* :compile-time) (svref active 6))) active)
                       (*origin* *origin*) (t root)))
         (info (if origin (svref origin 0) input))
         (steps (%steps origin t)) (pending (eq (getf (car (last steps)) :status) :failed))
         (kind (if condition (%kind condition) :end-of-file))
         (eof (and reading (eq kind :end-of-file)))
         (artifact (and *artifact* (not reading) (not child)
                        (member *phase* '(:decode :validate :link :initialize :encode)) *artifact*))
         (op (or operation (and (eq kind :file-error)
                                (let ((action (car (%slot condition :operation))))
                                  (and (keywordp action) action)))
                 (and artifact *operation*) (and info (svref info 1)) *operation* :eval))
         (phase (or phase (cond (pending :expand) (reading :read) ((eql mode 3) :print)
                                (child :eval)
                                (*phase* *phase*) ((eq kind :compiler-input-error) :compile)
                                ((eq kind :hir-code-input-error) :validate)
                                (t :eval))))
         (frames (when (and condition (not (eq severity :warning))) (%frames saved)))
         (here (or (%location origin nil)
                   (and reading info (svref info 0) (list :source (%short (svref info 0) 512)))))
         (frame (and (not computed) (not child) (eq phase :eval)
                     (find-if (lambda (item) (getf (getf item :site) :source)) frames)))
         (site (getf frame :site))
         (operand (and (eq phase :eval) (eq kind :type-error)
                       (%operand-site (%numeric-argument condition) origin here site)))
         ;; A byte offset in the container does not establish a location
         ;; in the source it claims to represent.
         (primary (cond (artifact (list :source (%short artifact 512) :role :artifact))
                        (t (or operand site here))))
         (outer (and info (svref info 9)))
         (related (or (and (or site artifact) (not operand) (not (%same-source primary here)) here)
                      (and outer (%location outer nil))))
         (label (and reading (svref state 3) (svref (svref state 3) 5)))
         (first (cond ((and (simple-vector-p label) (= 9 (length label))) (%location label nil))
                      ((eq kind :compiler-input-error) (%location *related-binding* nil))))
         (invocation (and (not site) (%containing-invocation origin)))
         (message (cond (eof (format nil "Reached the end of ~A~A."
                               (or (getf here :source) "<input>")
                               (if (and reason (plusp reason))
                                   (format nil " inside a ~A" (%unfinished reason)) "")))
                        ((not condition) "Incomplete input.")
                        (provisional (%name (%class condition)))
                        (t (%report condition))))
         (class (if condition (%class condition) 'end-of-file)))
    (when (and site (getf site :expansion) (not (and steps (%same-source site here))))
      (setq steps (getf site :expansion)))
    (when (and pending (eq severity :warning))
      (setf (getf (car (last steps)) :status) :expanding))
    (append (list :language :common-lisp :severity severity :phase phase
                  :kind (if (and pending (eq severity :error)) :macro-error kind)
                  :condition (%name class t) :message message :operation op :id (miricl::%%debugger 25))
      (when (and *definition* (not child)) (list :definition (%name *definition* t)))
      (unless *diagnostic-excerpts* (list :hide-excerpts t))
      (unless *diagnostic-values* (list :hide-values t))
      (when (and *diagnostic-values* origin (not (svref origin 2)) (svref origin 1))
        (list :form (%preview (svref origin 1))))
      (when primary (list :primary primary))
      (when artifact
        (append (list :artifact (%short artifact 512))
                (when *section-start*
                  (list :section-start *section-start*
                        :notes (list (format nil "Compiled section at byte ~D" *section-start*))))))
      (when (or related first invocation)
        (list :related (append
          (when first (list (list* :label (if label "first definition" "first binding") first)))
          (when invocation (list (list* :label "expanded from" invocation)))
          (when related (list (list* :label (if (or site artifact computed) "called from" "included from") related))))))
      (when steps (list :expansion steps))
      (when frames (list :frames frames))
      (when (and info (svref info 7)) (list :form-number (svref info 7)))
      (when (or (and origin (svref origin 7)) (and info (svref info 8))) (list :truncated t))
      (when (and eof reason (plusp reason)) (list :notes (list (format nil "~A opened here" (%unfinished reason)))))
      (when (member kind '(:arity :type-error :program-error)) (%pattern-location condition))
      (when condition (%metadata condition kind)))))

(defun %record-p (record kind)
  ;; Called only on an acyclic, bounded copy. Validate the parts that can
  ;; drive indexing, rendering and selection before any consumer sees them.
  (and (consp record) (evenp (length record))
       (loop for rest on record by #'cddr for key = (car rest) for value = (cadr rest) always
         ;; A duplicate key would select different values in GETF and JS.
         (and (keywordp key) (eq rest (getf (cddr rest) key rest))
              (case key
                ((:language :severity :phase :kind :operation :role :rule :status) (keywordp value))
                ((:message :condition :source :label :name :definition :namespace :package :excerpt :text
                  :operator :input :output :reason :context :path :data :form) (stringp value))
                (:argument (and (integerp value) (plusp value)))
                ((:start :end :excerpt-start :id :form-number :minimum :maximum :axis :limit) (integerp value))
                ((:revision :expected :actual) (or (stringp value) (integerp value)))
                ((:hide-excerpts :hide-values :hook :truncated) (or (null value) (eq value t)))
                ((:line :column) (and (integerp value) (plusp value)))
                ((:primary :site) (%record-p value :site))
                ((:related :inline :expansion :frames :causes)
                 (and (listp value) (every (lambda (item) (%record-p item key)) value)))
                ((:notes :help) (or (stringp value) (and (listp value) (every #'stringp value))))
                (otherwise (atom value)))))
       (case kind
         (:report (and (getf record :language) (getf record :phase)
                       (getf record :severity) (getf record :kind) (getf record :message)))
         ((:site :related)
          (let ((start (getf record :start)) (end (getf record :end))
                (base (getf record :excerpt-start)))
            (and (or (getf record :source) (getf record :site) (getf record :role))
                 (eq (null (getf record :line)) (null (getf record :column)))
                 (or (and (not start) (not end)) (and start end (<= start end)))
                 (or (and (not base) (not (getf record :excerpt)))
                     (and base start (<= base start) (getf record :line) (getf record :excerpt))))))
         ((:expansion :inline) (getf record :operator))
         (:frames (getf record :name))
         (:causes (getf record :message)))))

(defun %hide-details (record excerpts values)
  ;; Work only on the validated private copy. Suppression follows the
  ;; report into nested frames, rethrows and language-provider additions.
  (when excerpts (remf record :excerpt) (remf record :excerpt-start))
  (when values
    (dolist (field '(:form :input :output :data :actual)) (remf record field)))
  (remf record :text)
  (loop for cell on record by #'cddr do
    (case (car cell)
      ((:site :primary) (setf (cadr cell) (%hide-details (cadr cell) excerpts values)))
      ((:related :inline :expansion :frames :causes)
       (loop for item on (cadr cell) do
         (setf (car item) (%hide-details (car item) excerpts values))))))
  record)

(defun copy-diagnostic (record &optional (character-limit 32768))
  "Copy a bounded diagnostic tree, rejecting cycles and live objects."
  (unless (integerp character-limit) (return-from copy-diagnostic nil))
  (let ((nodes 8192) (characters (min 65536 (max 0 character-limit))) (cut nil))
    (labels ((walk (value depth)
               (when (or (minusp (decf nodes)) (> depth 12))
                 (return-from copy-diagnostic nil))
               (cond
                 ((or (null value) (eq value t) (and (keywordp value) (<= (length (symbol-name value)) 128))
                      (typep value '(integer 0 9007199254740991))) value)
                 ((stringp value)
                  (let ((n (min characters (length value))))
                    (when (< n (length value)) (setq cut t))
                    (decf characters n) (subseq value 0 n)))
                 ((consp value)
                  (let ((items nil))
                    (loop for count from 0 while (consp value) do
                      (when (>= count 256) (return-from copy-diagnostic nil))
                      (push (walk (car value) (1+ depth)) items)
                      (setq value (cdr value)))
                    (when value (return-from copy-diagnostic nil))
                    (nreverse items)))
                 (t (return-from copy-diagnostic nil)))))
      (let ((result (walk record 0)))
        (when (%record-p result :report)
          (let ((excerpts (or (not *diagnostic-excerpts*) (getf result :hide-excerpts)))
                (values (or (not *diagnostic-values*) (getf result :hide-values))))
            (when (or excerpts values)
              (setq result (%hide-details result excerpts values))
              (when excerpts (setf (getf result :hide-excerpts) t))
              (when values (setf (getf result :hide-values) t))))
          (when cut (setf (getf result :truncated) t))
          result)))))

(defun complete-diagnostic (record condition)
  "Fill in a provisional record after the matching condition has escaped."
  (let* ((copy (copy-diagnostic record))
         (*diagnostic-values* (and *diagnostic-values* (not (getf copy :hide-values)))))
    ;; A language provider may already have supplied the specific message.
    (when (and copy (equal (getf copy :message) (%name (%class condition))))
      (setf (getf copy :message) (%report condition)))
    copy))

(defun condition-diagnostic (condition &key severity phase operation provisional saved)
  "Describe this occurrence while its source context is still active.
PROVISIONAL defers the user report until COMPLETE-DIAGNOSTIC."
  (values (%diagnostic condition severity phase operation provisional saved)))

(defun %diagnostic (condition severity phase operation provisional saved)
  (let* ((severity (or severity (if (typep condition 'warning) :warning :error)))
         (provider *diagnostic-provider*) (*diagnostic-provider* nil)
         (record (%describe condition severity phase operation provisional saved)))
    (values
      (or (and provider
               (handler-case
                   (let* ((input (copy-diagnostic record))
                          (reply (let ((*macroexpand-hook* (or *report-hook* *macroexpand-hook*)))
                                   (funcall provider condition input)))
                          (replacement (copy-diagnostic reply)))
                     ;; Render only after the provider has finished editing.
                     (remf replacement :text)
                     replacement)
                 (error (c) (%secondary-error c nil))))
          record)
      ;; The provider may reorder or omit frames in its detached copy.
      ;; Keep the original indices for the runtime's raw backtrace.
      (getf record :frames))))

(defun %escape-character-p (character)
  ;; Match the terminal and browser renderers for controls, line separators
  ;; and directional overrides. Only diagnostic text is escaped.
  (let ((n (char-code character)))
    (or (< n 32) (<= 127 n 159) (= n #x61c) (<= #x200e n #x200f)
        (<= #x2028 n #x202e) (<= #x2066 n #x2069))))

(defun %plain (text)
  (if (find-if #'%escape-character-p text)
      (with-output-to-string (out)
        (loop for ch across text do
          (if (%escape-character-p ch) (format out "\\u~4,'0X" (char-code ch)) (write-char ch out))))
      text))

(defun %show-site (site out excerpt)
  (when (getf site :source)
    (write-string (%plain (getf site :source)) out)
    (when (getf site :line) (format out ":~D:~D" (getf site :line) (getf site :column))))
  (let ((text (getf site :excerpt)) (base (getf site :excerpt-start)))
    (when (and excerpt text base)
      (let* ((left (- (getf site :start) base))
             (n (min (length text) (- (getf site :end) base))))
        (format out "~%~D | ~A" (getf site :line) (%plain text))
        (when (and (<= 0 left) (< left n)
                   (loop for i below n always (<= 32 (char-code (char text i)) 126)))
          (format out "~%~A | ~A~A"
            (make-string (length (format nil "~D" (getf site :line))) :initial-element #\Space)
            (make-string left :initial-element #\Space)
            (make-string (- n left) :initial-element #\^)))))))

(defun %format-diagnostic (record details)
  (let ((site (getf record :primary)) (steps (getf record :expansion))
        (*print-pretty* nil) (*print-readably* nil) (*print-base* 10) (*print-radix* nil))
    (with-output-to-string (out)
      (format out "~A [~A]  ~A" (%plain (string-downcase (getf record :severity)))
              (%plain (string-downcase (getf record :kind))) (%plain (getf record :message)))
      (when site (write-string "
  --> " out) (%show-site site out nil))
      (format out "  (~A" (%plain (string-downcase (getf record :phase))))
      (dolist (field '(:operation :namespace :definition))
        (let ((value (getf record field)))
          (when (and value (not (eq value (getf record :phase))))
            (format out " ~A" (%plain (string value))))))
      (write-char #\) out)
      (when site (%show-site (list* :source nil site) out t))
      (when (and (getf record :form) (not (getf record :hide-values)))
        (format out "~%  = form  ~A" (%plain (getf record :form))))
      (when (and (getf record :path) (not (eq (getf record :kind) :file-error)))
        (format out "~%  = ~A" (%plain (getf record :path))))
      (when steps
        (format out "~%  = expanding ~{~A~^ -> ~}"
          (mapcar (lambda (step) (%plain (getf step :operator))) steps))
        (dolist (step (if details steps (last steps)))
          (let ((text (or (getf step :output) (getf step :input))))
            (when text (format out "~%  = ~A ~A ~A" (%plain (getf step :operator))
                         (if (getf step :output) "produced" "expanding") (%plain text))))))
      (dolist (other (getf record :related))
        (format out "~%  = ~A " (%plain (or (getf other :label) "related")))
        (%show-site (or (getf other :site) other) out nil))
      (dolist (field '(:notes :help))
        (let ((notes (getf record field)))
          (dolist (note (if (stringp notes) (list notes) notes)) (format out "~%  = ~A" (%plain note)))))
      (let ((shown 0))
        (dolist (frame (getf record :frames))
          (let ((location (getf frame :site)) (role (getf frame :role)))
            (when (or details (and (< shown 2) (not (eq role :helper))
                                   (or (and location (not (equal (getf frame :name) "<anonymous>")))
                                       (eq role :user))))
              (format out "~%  ~A ~A" (if details (or (getf frame :id) "...") "in")
                      (%plain (getf frame :name)))
              (when location (write-char #\Space out) (%show-site location out nil))
              (dolist (call (getf location :inline))
                (format out " (inlined ~A)" (%plain (getf call :operator))))
              (incf shown)))))
      (when (getf record :truncated) (format out "~%  ... diagnostic truncated")))))

(defun format-diagnostic (record &optional details)
  "Return a plain, self-contained report, optionally with the available trace."
  (let ((copy (copy-diagnostic record)))
    (if copy (%format-diagnostic copy details) "Invalid diagnostic.")))

(defun %backtrace-locations (frames)
  ;; Only pre-rendered coordinates cross into the fallback printer. Its
  ;; output must remain one line per frame regardless of the source name.
  (when (some (lambda (frame) (getf (getf frame :site) :source)) frames)
    (let ((*print-pretty* nil) (*print-readably* nil) (*print-base* 10) (*print-radix* nil))
      (loop for frame in frames for site = (getf frame :site)
            collect (when (getf site :source)
                      (coerce (with-output-to-string (out)
                                (write-string "  " out)
                                (%show-site site out nil))
                              'simple-string))))))

(defun %event (condition mode)
  ;; Called only at a presentation boundary, never by ordinary SIGNAL.
  ;; The same text is used for the stop, the host and the terminal.
  ;; Expanding the implementation's reporting code must not re-enter an
  ;; arbitrary failing user macroexpansion hook.
  (let* ((*report-hook* *macroexpand-hook*) (*macroexpand-hook* #'funcall)
         (pending (= mode 2)) (warning (= mode 1))
         (observer *diagnostic-observer*) (*diagnostic-observer* nil) (frames nil)
         (record (handler-case
                   (multiple-value-bind (report stack)
                       (%diagnostic condition (cond (pending :pending) (warning :warning) (t :error))
                                    nil nil nil (zerop mode))
                     (setq frames stack)
                     report)
                   (error (c) (%secondary-error c nil)))))
    (when record
      (when (and observer (not pending))
        (handler-case (let ((copy (copy-diagnostic record)))
                        (when copy
                          (let ((*macroexpand-hook* *report-hook*)) (funcall observer copy condition))))
          (error (c) (%secondary-error c nil))))
      (let ((event (list* :text (handler-case (%format-diagnostic record nil)
                                  (error (c) (%secondary-error c (getf record :message))))
                          record)))
        (if (zerop mode)
            (cons event (handler-case (%backtrace-locations frames)
                          (error (c) (%secondary-error c nil))))
            event)))))
