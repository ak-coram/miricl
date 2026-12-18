;;;; Live interpreter frames; source forms are the interpreter's executable code.
(in-package #:miricl-debugger)

(defconstant %policy-name 'miricl::%debug-level)
(defvar *invoke-debugger-hook* nil
  "Dynamic debugger entry after CL:*DEBUGGER-HOOK*, including calls from BREAK.")
(defvar *stopped-stack* nil)
(defun %invoke-debugger (condition)
  ;; A nested stop may replace the saved backtrace while the outer owner
  ;; is still waiting for commands. Save the pairs before calling any hook.
  (let ((hook *invoke-debugger-hook*) (*invoke-debugger-hook* nil) (*debugger-hook* nil)
        (*stopped-stack* (cons (miricl::%%debugger 8) (miricl::%%debugger 23 nil))))
    (funcall hook condition hook)))
(defun %active-stack () (miricl::%%debugger 23 t))

(defvar *step-hook* nil)
(defvar %breakpoints nil)
(defvar %session-counter 0)
(defvar %stop-counter 0)
(defvar %active-session nil)
(defvar %debugger-level 0)
(defvar %terminal-lock nil)
;; A language frontend can recognize its own source sites. It returns a
;; command handler for those frames and NIL for ordinary Common Lisp frames.
(defvar *frame-frontend* nil)

;; The function owns its written lambda list and source anchor. In particular
;; there is no name-to-last-definition table retaining obsolete functions.
;; Keep only small, printable data from defaults. Arbitrary constants, cyclic
;; literals and closures must neither run user code nor retain a source graph.
(defun %copy-signature (parameters &optional capture)
  (declare (optimize (safety 3)))
  (let ((remaining 4096) (characters 4096))
    (labels ((invalid (object)
               (if capture (return-from %copy-signature :unknown)
                   (miricl-compiler::hir-code-error object "invalid or oversized function signature")))
             (walk (item depth)
               (when (or (minusp (decf remaining)) (> depth 32)) (invalid item))
               (cond
                 ((consp item)
                  (let ((head nil))
                    (loop while (consp item) do
                      (when (minusp (decf remaining)) (invalid item))
                      (push (walk (pop item) (1+ depth)) head))
                    (nreconc head (and item (walk item (1+ depth))))))
                 ((or (symbolp item) (characterp item) (floatp item)
                      (and (integerp item) (<= (integer-length item) 256))) item)
                 ((and (stringp item) (not (minusp (decf characters (length item))))) (copy-seq item))
                 (capture '|...|)
                 (t (invalid item)))))
      (walk parameters 0))))

(defun %copy-definition (data)
  (declare (optimize (safety 3)))
  (when data
    (unless (consp data) (miricl-compiler::hir-code-error data "invalid definition metadata"))
    (let ((params (%copy-signature (car data))))
      (unless (eq params :unknown) (miricl-compiler::compiler-macro-parameters params))
      (cons params (miricl-compiler::copy-location-anchor (cdr data))))))

(defun %anchor ()
  ;; Definitions have an independent, stable location, even when the
  ;; optimizer discards every expression from the body.
  (let ((miricl-compiler::*hir-location-budget* 64)
        (miricl-compiler::*hir-function* nil)
        (miricl-compiler::*hir-inlining* nil))
    (miricl-compiler::location-anchor (cddr (%location *origin* 1 t)))))

;; The image builder captures these before replacing selected public
;; definitions with primitive or compiled functions. Run once, after those
;; replacements. All definitions in a source file share their descriptor.
(defun %install-extension-metadata (groups)
  (dolist (group groups)
    (let ((source (vector 9 (car group) nil)))
      (dolist (entry (cdr group))
        (destructuring-bind (name parameters position &optional doc) entry
          (let ((fn (%function-object name)) (anchor (cons position source)))
            (when fn
              (if (eq fn (miricl::%%generic-info fn))
                  (progn
                    (miricl::%%debugger 29 fn (cons parameters anchor))
                    (when doc (miricl::%%function-documentation fn doc t)))
                  (setf (miricl::%get fn '%source) anchor)))))))))

(defun %definition-debug-level (body)
  ;; A defining macro can be expanded during file preparation or directly
  ;; by HIR. Each walker owns the declarations of the enclosing lexical scope.
  (miricl::%body-debug-level body
    (or (and (boundp 'miricl-compiler::*hir-function*) miricl-compiler::*hir-function*
             miricl-compiler::*hir-debug-level*)
        miricl::%lexical-debug
        (miricl::%body-debug-level miricl::%file-top-declarations miricl::%debug-default-level))))

(defun %retain-definition-p (body)
  (plusp (%definition-debug-level body)))

(defun %definition-data (parameters body)
  (when (%retain-definition-p body)
    (cons (%copy-signature parameters t) (%anchor))))

(defun %record-object (object site)
  (let ((owned (miricl-compiler::copy-location-anchor site)))
    (if (symbolp object) (setf (get object '%source) owned)
        (setf (miricl::%get object '%source) owned)))
  object)

(defun %object-form (form &optional body)
  (list '%record-object form (list 'quote (when (%retain-definition-p body) (%anchor)))))

(defun %inherit-definition (from to)
  (unless (eq from to)
    (miricl::%%debugger 29 to (miricl::%%debugger 28 from))
    (miricl::%%function-documentation to (miricl::%%function-documentation from nil nil) t))
  to)

(defun %function-object (name)
  (if (functionp name) name
      (progn
        (miricl::%%function-name-symbol name)
        (when (fboundp name)
          (let ((fn (fdefinition name))) (when (functionp fn) fn))))))

(defun function-signature (name)
  "Return the written lambda list and a second value indicating availability."
  (declare (optimize (safety 3)))
  (let* ((method (typep name 'method))
         (fn (unless method (%function-object name)))
         (parameters
           (cond (method (%copy-signature (miricl::method-lambda-list name) t))
                 ((null fn) :unknown)
                 ((not (eq fn (miricl::%%generic-info fn)))
                  (%copy-signature (miricl::generic-function-lambda-list fn) t))
                 (t (let ((data (%copy-definition (miricl::%%debugger 28 fn))))
                      (if data (car data) :unknown))))))
    (if (eq parameters :unknown) (values nil nil) (values parameters t))))

(defun definition-source (name &optional (kind :function))
  "Return detached definition coordinates for a name, function, class or method."
  (declare (optimize (safety 3)))
  (miricl-compiler::location-anchor-plist
    (cond ((eq kind :variable) (get name '%source))
          ((eq kind :class) (let ((class (find-class name nil))) (when class (miricl::%get class '%source))))
          ((or (typep name 'method) (typep name 'class)) (miricl::%get name '%source))
          ((eq kind :function)
           (let ((fn (%function-object name)))
             (when fn
               (if (eq fn (miricl::%%generic-info fn))
                   (cdr (%copy-definition (miricl::%%debugger 28 fn)))
                   (miricl::%get fn '%source)))))
          (t (error 'type-error :datum kind :expected-type '(member :function :variable :class))))))
(js:define-import %host-stop ("miriclDebugger" "stop") (:value :value) :void)
(js:define-import %host-close ("miriclDebugger" "close") (:number) :void)

(defun frames () (miricl::%%debugger 0))
(defun %check-frame (frame)
  (unless (member frame (frames) :test #'eq) (error 'control-error)) frame)
(defun frame-name (frame) (svref (%check-frame frame) 0))
(defun frame-form (frame) (svref (%check-frame frame) 1))
(defun frame-locals (frame) (miricl::%%debugger 2 (%check-frame frame)))
(defun eval-in-frame (form frame) (miricl::%%debugger 1 (%check-frame frame) form))
(defun set-breakpoint (name) (pushnew name %breakpoints :test #'equal) name)
(defun remove-breakpoint (name) (setq %breakpoints (remove name %breakpoints :test #'equal)) name)
(defun clear-breakpoints () (setq %breakpoints nil))

(define-condition step-condition (condition) ()
  (:report (lambda (condition stream) (declare (ignore condition))
             (write-string "Interpreter stopped before evaluating the current form." stream))))

(defun %before-form (frame entryp)
  (when *step-hook*
    (let ((hook *step-hook*) (*step-hook* nil)) (funcall hook frame)))
  (when (or (and entryp (member (frame-name frame) %breakpoints :test #'equal))
            (miricl::%%debugger 5))
    (miricl::%%debugger 4 nil)
    (restart-case (invoke-debugger (make-condition 'step-condition))
      (continue () :report "Resume evaluating this form." nil))))

(defun %step (operation frame)
  (%check-frame frame)
  (miricl::%%debugger 4
    (ecase operation
      (:into 0)
      (:over (+ 2 (miricl::%%debugger 6)))
      (:out (1+ (svref frame 3))))))

(defun %text (object &optional display)
  (handler-case
      (let ((*print-circle* t) (*print-level* 4) (*print-length* 12)
            (*print-pretty* t) (*print-right-margin* 76) (*print-readably* nil))
        (if display (princ-to-string object) (prin1-to-string object)))
    (error () "#<unprintable>")))

(defun %restart-arguments (arguments)
  (unless (handler-case (list-length arguments) (type-error () nil))
    (error "Restart arguments must evaluate to a proper list, got ~A. For one argument, use (list value)."
           (%text arguments)))
  arguments)

(defun %frame-details (frame)
  (let ((handler (and *frame-frontend* (funcall *frame-frontend* frame))))
    (if handler (funcall handler :describe frame nil)
        (values (%text (frame-name frame)) (%text (frame-form frame))
                (mapcar (lambda (binding) (cons (%text (car binding)) (%text (cdr binding))))
                        (frame-locals frame))
                nil))))

(defun %frame-input (frame source operation)
  (let ((handler (and frame *frame-frontend* (funcall *frame-frontend* frame))))
    (if handler (funcall handler operation frame source)
        (with-input-from-string (stream source)
          (with-diagnostic-input (stream :source "<debugger>" :text source :operation operation)
            (let* ((form (read stream)) (*origin* (miricl::%%debugger 16)))
              (ecase operation
                (:eval (mapcar #'%text (multiple-value-list (eval-in-frame form frame))))
                (:restart (%restart-arguments (if frame (eval-in-frame form frame) (eval form)))))))))))

(defun %frame-description (frame depth)
  (multiple-value-bind (name form bindings language) (%frame-details frame)
    (js:array (- depth (svref frame 5)) name form
      (apply #'js:array (mapcar (lambda (pair) (js:array (car pair) (cdr pair))) bindings)) language)))

(defun %terminal (condition hook)
  (declare (ignore hook))
  (let* ((%debugger-level (1+ %debugger-level))
         (thread (miricl::%%debugger 9))
         (stack (miricl::%%debugger 3)) (depth (miricl::%%debugger 8))
         (event (miricl::%%debugger 24))
         (restarts (compute-restarts condition)) (selected (first (frames)))
         (message (format nil "~%Debugger: thread #~D, level ~D~%~A~%"
                    thread %debugger-level (or (getf event :text) (%text condition t)))))
    (miricl-threads::%critical
      (unless %terminal-lock (setq %terminal-lock (miricl-threads:make-recursive-lock :name "Debugger terminal"))))
    ;; Like a terminal's foreground session, only one stopped thread reads
    ;; input at a time. The lock is recursive for nested debugger entries.
    (miricl-threads:with-recursive-lock-held (%terminal-lock)
      (let ((previous (miricl::%%debugger 13 thread)))
        (unwind-protect
          (loop
            (let* ((line (miricl::%%debugger 12
                     (concatenate 'string message
                       (format nil "debug[~D:~D]> " thread %debugger-level))))
                   (command nil))
              (setq message "")
              (miricl::%%debugger 10 nil)
              (handler-case
                (progn
                  (setq command (read-from-string (concatenate 'string "(" line ")")))
                  (when command
                    (let* ((head (car command))
                           (name (and (symbolp head) (string-upcase (symbol-name head))))
                           (index (if (integerp head) head (second command))))
                      (cond
                        ((member name '("HELP" "?") :test #'equal)
                         (setq message "bt | frame N | locals | eval FORM | restarts | restart N [LIST-FORM] | into | next | out | resume | abort
Other threads may wait for terminal input; resolve this session to give them the foreground.
"))
                        ((equal name "BT")
                         (setq message (if (getf event :frames)
                                           (format nil "~A~%" (format-diagnostic event t)) stack)))
                        ((equal name "FRAME")
                         (setq selected (find index (frames) :key (lambda (frame) (- depth (svref frame 5)))))
                         (unless selected (error 'control-error))
                         (setq message (with-output-to-string (out)
                           (format out "  ~2D: ~A~%      ~A~%" index (%text (frame-name selected)) (%text (frame-form selected)))
                           (let ((site (getf (find index (getf event :frames)
                                               :key (lambda (item) (getf item :id))) :site)))
                             (when site (%show-site site out t) (terpri out))))))
                        ((equal name "LOCALS")
                         (unless selected (error 'control-error))
                         (setq message (with-output-to-string (out)
                           (dolist (binding (frame-locals selected))
                             (format out "      ~A = ~A~%" (%text (car binding)) (%text (cdr binding)))))))
                        ((equal name "RESTARTS")
                         (setq message (with-output-to-string (out)
                           (loop for restart in restarts for number from 0 do
                             (format out "  ~2D: ~A — ~A~%" number (%text (restart-name restart)) (%text restart t))))))
                        ((or (integerp head) (equal name "RESTART"))
                         (unless (and (integerp index) (<= 0 index) (< index (length restarts))) (error 'control-error))
                         (apply #'invoke-restart (nth index restarts)
                           (%restart-arguments
                             (when (third command) (if selected (eval-in-frame (third command) selected) (eval (third command)))))))
                        ((equal name "ABORT") (miricl::%%debugger 4 nil) (return nil))
                        ((member name '("INTO" "STEP" "NEXT" "OVER" "OUT" "RESUME") :test #'equal)
                         (unless (typep condition 'step-condition) (error 'control-error))
                         (miricl::%%debugger 4
                           (cond ((member name '("INTO" "STEP") :test #'equal) 0)
                                 ((member name '("NEXT" "OVER") :test #'equal) (+ 2 (miricl::%%debugger 6)))
                                 ((equal name "OUT") (and selected (1+ (svref selected 3))))))
                         (invoke-restart 'continue))
                        (t
                         (unless selected (error 'control-error))
                         (setq message (with-output-to-string (out)
                           (let ((*standard-output* out))
                             (dolist (value (multiple-value-list
                                 (eval-in-frame (if (equal name "EVAL") (second command) (read-from-string line)) selected)))
                               (format out "~A~%" (%text value)))))))))))
                (error (error) (setq message (format nil "Error: ~A~%" (%text error t)))))
              (miricl::%%debugger 10 t)))
          (miricl::%%debugger 13 previous))))))

(defun %interactive (condition hook)
  (declare (ignore hook))
  (let* ((%debugger-level (1+ %debugger-level))
         (session (miricl-threads::%critical (incf %session-counter)))
         (parent %active-session) (%active-session session)
         (thread (miricl-threads::%thread 0))
         (public-thread (miricl-threads::%thread 3 thread))
         (thread-name (if public-thread (miricl-threads:thread-name public-thread) "Main thread"))
         (pending (list nil))
         (stack (miricl::%%debugger 3)) (stack-depth (miricl::%%debugger 8))
         (message (or (getf (miricl::%%debugger 24) :message) (%text condition t)))
         (restarts (compute-restarts condition))
         (has-result nil) (result-values nil) (result-output "") (result-error nil))
    ;; Commands execute on the application's stopped thread. Nested sessions
    ;; have distinct IDs and retain their parent's pending command.
    (unwind-protect
      (loop
        (%host-stop
          (js:array session (miricl-threads::%critical (incf %stop-counter))
            (miricl::%%debugger 9) thread-name %debugger-level parent (%text (type-of condition)) message stack
            (apply #'js:array (mapcar (lambda (frame) (%frame-description frame stack-depth)) (frames)))
            (apply #'js:array (mapcar (lambda (restart)
              (js:array (%text (restart-name restart)) (%text restart t))) restarts))
            (not (null (typep condition 'step-condition)))
            has-result (apply #'js:array result-values) result-output (or result-error ""))
          (js:callback (lambda (text)
            (setf (car pending) (js:from-js text))
            (miricl-threads::%thread 6 thread (cdr pending)) js:+undefined+)))
        ;; A host reply can arrive at any scheduler yield. Keep the pending
        ;; check and park together so a reply cannot wake us before we park.
        (miricl-threads::%critical
          (loop until (car pending) do
            (miricl-threads::%thread 5 nil (setf (cdr pending) (list nil)))))
        (let ((text (car pending)))
          (setf (car pending) nil)
          (miricl::%%debugger 10 nil)
          (setq has-result t result-values nil result-output "" result-error nil)
          (handler-case
              (let* ((command (read-from-string text)) (op (first command))
                     (index (second command)) (source (third command))
                     (frame (and (integerp index) (<= 0 index) (nth index (frames)))))
                (case op
                  (:abort (miricl::%%debugger 4 nil) (return nil))
                  (:eval
                   (unless frame (error 'control-error))
                   (setq result-output
                     (with-output-to-string (*standard-output*)
                       (setq result-values (%frame-input frame source :eval)))))
                  (:restart
                   (unless (and (integerp index) (<= 0 index) (< index (length restarts))) (error 'control-error))
                   (let* ((selection (fourth command))
                          (selected (if selection
                                        (or (and (typep selection 'unsigned-byte) (nth selection (frames)))
                                            (error 'control-error))
                                        (first (frames))))
                          (arguments (when (and source (plusp (length source)))
                                       (%frame-input selected source :restart))))
                     (apply #'invoke-restart (nth index restarts) arguments)))
                  ((:into :over :out :resume)
                   (unless (typep condition 'step-condition) (error 'control-error))
                   (miricl::%%debugger 4
                     (case op (:into 0) (:over (+ 2 (miricl::%%debugger 6)))
                       (:out (and (frames) (1+ (svref (first (frames)) 3))))))
                   (invoke-restart 'continue))
                  (otherwise (error 'program-error))))
            (error (error) (setq result-error (%text error t))))
          (miricl::%%debugger 10 t)))
      (%host-close session))))
