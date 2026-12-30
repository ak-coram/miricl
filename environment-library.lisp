;;;; Interactive facilities share the portable stream and filesystem APIs.
(defun host-kind ()
  "Return :NODE, :BROWSER, :WASI or :UNKNOWN for the current VM."
  (%%host-kind))
(defun node-p () "Return true on a Node-compatible host." (%%node-p))
(defun browser-p () "Return true in a browser window or worker." (%%browser-p))
(defun wasi-p () "Return true when running through the WASI adapter." (%%wasi-p))

;; The launcher sets this before reading project sources. Do not derive it
;; from the build machine or from features belonging to the host Lisp.
(defvar %build-target :portable)

(defun build-target ()
  "Return the build target or a fresh list for a subset of hosts."
  (if (consp %build-target) (copy-list %build-target) %build-target))

(defun select-build-target (target)
  "Select source for subsequent compilation. Existing code is unchanged."
  (setq %build-target
    (cond ((member target '(:node :browser :wasi :portable :all)) target)
          ((consp target)
           (%proper-list-length target "build target list")
           (let ((hosts (remove-if-not (lambda (item) (member item target)) '(:browser :node :wasi))))
             (unless (= (length hosts) (length target))
               (error "Expected distinct :BROWSER, :NODE or :WASI targets, got ~S." target))
             (cond ((null (cdr hosts)) (car hosts))
                   ((cddr hosts) :all)
                   (t hosts))))
          (t (error "Invalid build target ~S." target))))
  (values))

(defmacro target-case (&rest clauses)
  "Expand the selected body, or dispatch on the cached host in a multi-host build."
  (%proper-list-length clauses "target clause list")
  (let ((target (build-target)) (seen nil) (selected nil) (fallback nil))
    (dolist (clause clauses)
      (unless (and (consp clause) (%proper-list-length clause "target clause")
                   (member (car clause) '(:node :browser :wasi :portable t otherwise))
                   (not (member (car clause) seen)) (not fallback))
        (error "Invalid target clause ~S." clause))
      (push (car clause) seen)
      (cond ((member (car clause) '(t otherwise)) (setq fallback clause))
            ((or (eq (car clause) target)
                 (and (eq target :all) (not (eq (car clause) :portable)))
                 (and (consp target) (member (car clause) target)))
             (push clause selected))))
    (if (or (eq target :all) (consp target))
        (list* 'case '(host-kind)
               (nreverse (cons (or fallback '(otherwise (error "No clause for this host."))) selected)))
        (cons 'progn (cdr (or (first selected) fallback
                              (error "No clause for build target ~S." target)))))))

;; These functions are defined by the runtime before this library loads.
(setf (documentation 'register-source-file 'function)
      "Register or replace the text of a virtual source file and return its canonical path."
      (documentation 'unicode-char-upcase 'function)
      "Return the simple Unicode uppercase mapping of a character."
      (documentation 'unicode-char-downcase 'function)
      "Return the simple Unicode lowercase mapping of a character."
      (documentation 'readtable-macro-characters 'function)
      "List the macro characters of a readtable. With a dispatch character, list its subcharacters."
      (documentation 'float-bits 'function)
      "Return the unsigned 32-bit or 64-bit IEEE representation of a float."
      (documentation 'bits-float 'function)
      "Interpret an unsigned bit pattern as a float of the same format as the prototype."
      (documentation 'exit 'function)
      "End the session after unwinding. The optional exit status is an integer from 0 to 255, defaulting to zero."
      (documentation 'quit 'function)
      "End the session like EXIT, with an optional exit status from 0 to 255.")

(defun %query-boolean (long control arguments)
  (when control (fresh-line *query-io*) (apply 'format *query-io* control arguments))
  (loop
    (write-string (if long " (Yes or No) " " (Y or N) ") *query-io*)
    (force-output *query-io*)
    (let ((answer (string-trim '(#\Space #\Tab #\Return) (read-line *query-io*))))
      (cond ((if long (string-equal answer "yes")
                    (and (plusp (length answer)) (char-equal (char answer 0) #\y))) (return t))
            ((if long (string-equal answer "no")
                    (and (plusp (length answer)) (char-equal (char answer 0) #\n))) (return nil))
            (t (write-string (if long "Please answer Yes or No." "Please answer Y or N.") *query-io*))))))
(defun y-or-n-p (&optional control &rest arguments) (%query-boolean nil control arguments))
(defun yes-or-no-p (&optional control &rest arguments) (%query-boolean t control arguments))

(defun %assert-prompt (place values)
  (when (y-or-n-p "The value of ~S is ~S. Supply a new value?" place
          (if (cdr values) values (car values)))
    (format *query-io* "~&New value form for ~S: " place)
    (force-output *query-io*)
    (values (multiple-value-list (eval (read *query-io*))) t)))

(defun %read-store-value ()
  (format *query-io* "~&New value form: ")
  (force-output *query-io*)
  (list (eval (read *query-io*))))

;; The standard explicitly permits normal execution as the minimal stepper.
(defmacro step (form)
  (list 'locally '(declare (optimize (debug 3)))
    (list 'unwind-protect (list 'progn '(%%debugger 4 0) form) '(%%debugger 4 nil))))

(defvar %dribble-state nil)
(defun dribble (&optional (pathname nil suppliedp))
  (when %dribble-state
    (setq *standard-input* (cadr %dribble-state) *standard-output* (caddr %dribble-state))
    (close (car %dribble-state)) (setq %dribble-state nil))
  (when suppliedp
    (let* ((stream (open pathname :direction :output :if-exists :append :if-does-not-exist :create))
           (input (make-echo-stream *standard-input* stream))
           (output (make-broadcast-stream *standard-output* stream)))
      (setq %dribble-state (list stream *standard-input* *standard-output*)
            *standard-input* input *standard-output* output)))
  nil)

(defvar *editor-function* nil
  "Function called by ED with the object to edit, or NIL if no editor is installed.")
(defun ed (&optional object)
  (unless (or (null object) (symbolp object) (pathnamep object) (stringp object)
              (and (consp object) (eq (car object) 'setf) (= (length object) 2) (symbolp (cadr object))))
    (error 'type-error :datum object :expected-type '(or null symbol pathname string cons)))
  (if *editor-function* (funcall *editor-function* object)
      (error "No resident editor is installed. Set MIRICL:*EDITOR-FUNCTION* to an editor callback.")))

(defvar %initial-query-io *query-io*)
(defvar *inspected* nil
  "Dynamically bound to the object currently being examined by INSPECT.")

;; A row holds the key, display label, preview and retained child. Wrap a
;; Lisp child in a list so even NIL is selectable. JS children already have
;; wrappers. An absent child denotes e.g. an unbound slot or an accessor.
(defun %inspect-preview (value)
  (cond ((js:valuep value) (miricl-debugger::%text value))
        ((or (symbolp value) (numberp value) (characterp value) (stringp value)
             (consp value) (simple-vector-p value))
         (miricl-debugger::%preview value))
        (t (format nil "#<~A>" (miricl-debugger::%preview (type-of value))))))

(defun %inspect-lisp-page (object start size)
  (let ((header (miricl-debugger::%preview (type-of object))) (rows nil) (more nil))
    (flet ((row (key label value)
             (push (list key label (%inspect-preview value) (list value)) rows)))
      (cond
        ((consp object)
         ;; A long spine has an explicit rest link. Classify just this
         ;; bounded prefix, including dotted tails and cycles within it.
         (let ((tail object) (seen nil))
           (dotimes (n size)
             (unless (and (consp tail) (not (member tail seen :test #'eq))) (return))
             (push tail seen)
             (setq tail (cdr tail)))
           (if (and tail (or (atom tail) (member tail seen :test #'eq)))
               (progn (row :car "CAR" (car object)) (row :cdr "CDR" (cdr object)))
               (progn
                 (setq header (if tail "List" (format nil "A proper list of length ~D" (length seen))))
                 (dolist (cell (nreverse seen)) (row (when (eq cell object) :car) "" (car cell)))
                 (when tail (row nil "Rest" tail))))))
        ((arrayp object)
         (let ((total (array-total-size object)))
           (loop for index from start below (min total (+ start size))
                 do (row index (format nil "[~D]" index) (row-major-aref object index)))
           (setq more (< (+ start size) total))))
        ((or (typep object 'standard-object) (typep object 'structure-object))
         (let ((slots (nthcdr start (class-slots (class-of object)))))
           (dotimes (n size)
             (unless slots (return))
             (let* ((name (slot-definition-name (pop slots))) (label (%inspect-preview name)))
               (handler-case
                   (if (slot-boundp object name)
                       (row name label (slot-value object name))
                       (push (list name label "#<unbound>" nil) rows))
                 (error () (push (list name label "#<inaccessible>" nil) rows)))))
           (setq more (not (null slots)))))
        (t (setq header (format nil "~A  ~A" header (%inspect-preview object)))
           (when (symbolp object)
             (when (boundp object) (row nil "Value" (symbol-value object)))
             (when (fboundp object) (row nil "Function" (fdefinition object)))))))
    (list header (nreverse rows) more)))

(defun %show-inspect-page (page stream numbered)
  (fresh-line stream)
  (write-line (first page) stream)
  (loop for row in (second page) for n from 0
        do (write-string "  " stream)
           (when numbered (format stream "~D. " n))
           (when (plusp (length (second row)))
             (write-string (second row) stream)
             (write-string "  " stream))
           (write-line (third row) stream))
  (when (third page) (write-line "  ..." stream)))

(defun %describe-js-page (page stream) (%show-inspect-page page stream nil))

;; Only follow handles from the displayed page. A fresh property lookup
;; could execute a getter or select a replacement installed since display.
(defun %inspect-part (object page action part &optional (value nil suppliedp))
  (unless suppliedp
    (let* ((rows (second page))
           (row (if (eq action :get)
                    (and part (assoc part rows :test #'equal))
                    (and (integerp part) (<= 0 part) (< part (length rows)) (nth part rows)))))
      (when row
        (return-from %inspect-part
          (cond ((eq action :key)
                 (if (js:valuep (first row)) (first row) (error "Select a symbol or map key.")))
                ((not (fourth row)) (error "This entry has no readable value."))
                ((js:valuep object) (fourth row))
                (t (car (fourth row))))))))
  (cond ((js:valuep object)
         (if suppliedp (error "JavaScript inspection is read-only.")
             (error "No such JavaScript entry on this page.")))
        ((member action '(:row :key)) (error "No such row on this page."))
        ((consp object)
         (case part
           (:car (if suppliedp (setf (car object) value) (car object)))
           (:cdr (if suppliedp (setf (cdr object) value) (cdr object)))
           (otherwise (error "Use :CAR or :CDR for a cons."))))
        ((arrayp object)
         (if suppliedp (setf (row-major-aref object part) value) (row-major-aref object part)))
        ((typep object 'standard-object)
         (if suppliedp (setf (slot-value object part) value) (slot-value object part)))
        (t (error "This object has no inspectable parts."))))

;; Respect explicit *QUERY-IO* bindings even in an interactive host. T
;; denotes the WASI terminal. A JS host owns only presentation and input,
;; never the inspected object or the actual children behind its buttons.
(defun %inspect-host-p ()
  (when (eq *query-io* %initial-query-io)
    (or (when (js:can-await-p) (%%javascript 55 nil nil nil)) (%%debugger 30))))

(defun %inspect-host-close (host)
  (unless (eq host t) (%%javascript 57 host nil nil)))

(defun %inspect-prompt (stream page display message)
  (when display (%show-inspect-page page stream t))
  (fresh-line stream)
  (write-string message stream)
  (write-string "> " stream))

(defun %inspect-host-read (host page start parents display message)
  (cond ((null host)
         (%inspect-prompt *query-io* page display message)
         (force-output *query-io*))
        ((eq host t)
         (%%debugger 12 (with-output-to-string (out) (%inspect-prompt out page display message))))
        (t
         (let ((rows (mapcar (lambda (row)
                               (js:array (second row) (third row) (not (null (fourth row)))
                                         (js:valuep (first row)))) (second page))))
           (js:from-js (js:await (%%javascript 56 host
             (js:array (first page) (apply #'js:array rows) start (not (null (third page)))
                       (not (null parents)) message display) nil)))))))

(defun %inspect-read (host page start parents display message)
  (loop
    ;; A failed host request must leave the inspector and release the UI.
    ;; A malformed command just needs a diagnostic and another prompt.
    (let ((line (%inspect-host-read host page start parents display message)))
      (handler-case
          (return (cond ((not host) (read *query-io* nil :quit))
                        ((stringp line) (read-from-string line nil :refresh))
                        (t :quit)))
        (error (condition)
          (unless host (read-line *query-io* nil nil))
          (setq display nil message (format nil "~A~%" (miricl-debugger::%text condition t))))))))

(defun %inspect-help (object)
  (concatenate 'string
    "Enter a number to inspect a row. U goes up or exits at the root.
R redisplays. Q or E quits. ?, H or HELP displays this help.
Use :NEXT and :PREV to change pages. Rows start at 0 on each page.
Other forms are evaluated with MIRICL:*INSPECTED* bound to the current object.
"
    (if (js:valuep object)
        "Read-only. Use (:GET \"name\") or (:GET index), (:ROW n) for the value
or (:KEY n) for a symbol or map key. :REFRESH reads the page again.
"
        "Use (:GET part) or (:SET part value) with :CAR/:CDR for conses, a row-major
array index or a slot name. SET values are read literally.
")))

(defun %inspect-loop (object host)
  (let ((parents nil) (page nil) (start 0) (size 20) (display t) (message "")
        (*print-circle* t) (*print-readably* nil) (*print-level* 4) (*print-length* 20))
    (loop
      (let ((*inspected* object))
        (unless page
          (setq display t page (if (js:valuep object) (js::%page object start size)
                                   (%inspect-lisp-page object start size))))
        (let* ((command (%inspect-read host page start parents display message))
               (name (and (symbolp command) (string-upcase (symbol-name command)))))
          (setq display nil message "")
          (handler-case
            (cond ((member name '("Q" "E" "QUIT") :test #'equal) (return (values)))
                  ((member name '("U" "UP") :test #'equal)
                   (unless parents (return (values)))
                   (let ((parent (pop parents)))
                     (setq object (first parent) page (second parent) start (third parent) display t)))
                  ((member name '("?" "H" "HELP") :test #'equal) (setq message (%inspect-help object)))
                  ((member name '("R" "REFRESH") :test #'equal) (setq page nil))
                  ((eq command :next)
                   (if (third page) (setq start (+ start size) page nil) (error "No next page.")))
                  ((eq command :prev)
                   (if (plusp start) (setq start (- start size) page nil) (error "No previous page.")))
                  ((or (integerp command) (and (consp command) (member (car command) '(:get :key :row))))
                   (when (integerp command) (setq command (list :row command)))
                   (unless (eql (list-length command) 2) (error "Expected a single selector."))
                   (let ((next (%inspect-part object page (car command) (cadr command))))
                     (push (list object page start) parents)
                     (setq object next page nil start 0)))
                  ((and (consp command) (eq (car command) :set))
                   (unless (eql (list-length command) 3) (error "Expected a selector and a value."))
                   (%inspect-part object page :set (cadr command) (caddr command))
                   (setq page nil))
                  (t (setq message
                       (with-output-to-string (out)
                         (let ((*standard-output* out))
                           (dolist (value (multiple-value-list (eval command)))
                             (write-line (miricl-debugger::%text value) out)))))))
            (error (condition)
              (setq message (format nil "~A~%" (miricl-debugger::%text condition t))))))))))

(defun inspect (object)
  (let ((host (%inspect-host-p)))
    (unwind-protect (%inspect-loop object host)
      (when host (%inspect-host-close host)))))
