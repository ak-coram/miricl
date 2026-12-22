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

(defvar *step-hook* nil
  "Function called with each stepped frame. The hook is disabled during the call.")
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
  (miricl-compiler::compiler-list-length groups "extension files")
  (dolist (group groups)
    (miricl-compiler::compiler-list-length group "extension file")
    (unless (stringp (car group))
      (miricl-compiler::hir-code-error group "missing extension source name"))
    (let ((source (vector 9 (car group) nil)))
      (dolist (entry (cdr group))
        ;; The source evaluator would expand DESTRUCTURING-BIND for every
        ;; entry. Check the builder's fixed record shape before reading it.
        (unless (<= 3 (miricl-compiler::compiler-list-length entry "extension metadata") 4)
          (miricl-compiler::hir-code-error entry "expected name, parameters, position and optional documentation"))
        (let ((fn (%function-object (car entry))) (parameters (cadr entry))
              (position (caddr entry)) (doc (cadddr entry)))
          (unless (and (stringp position) (or (null doc) (stringp doc)))
            (miricl-compiler::hir-code-error entry "invalid extension metadata"))
          (when fn
            (let ((anchor (cons position source)))
              (if (eq fn (miricl::%%generic-info fn))
                  (miricl::%%debugger 29 fn (cons parameters anchor))
                  (setf (miricl::%get fn '%source) anchor))
              ;; At bootstrap the FUNCTION/T method writes through this
              ;; helper for both ordinary and generic functions.
              (when doc (miricl::%function-documentation fn doc t)))))))))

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

(defun frames ()
  "Return the available debugger frames for the current stop."
  (miricl::%%debugger 0))
(defun %check-frame (frame)
  (unless (member frame (frames) :test #'eq) (error 'control-error)) frame)
(defun frame-name (frame)
  "Return the name recorded for FRAME at the current debugger stop."
  (svref (%check-frame frame) 0))
(defun frame-form (frame)
  "Return the source form associated with FRAME, when available."
  (svref (%check-frame frame) 1))
(defun frame-locals (frame)
  "Return the local bindings available for inspection in the live FRAME."
  (miricl::%%debugger 2 (%check-frame frame)))
(defun eval-in-frame (form frame)
  "Evaluate FORM in the lexical environment of a live debugger FRAME."
  (miricl::%%debugger 1 (%check-frame frame) form))
(defun set-breakpoint (name)
  "Request a debugger stop on entry to the function named NAME."
  (pushnew name %breakpoints :test #'equal) name)
(defun remove-breakpoint (name)
  "Remove the function entry breakpoint for NAME."
  (setq %breakpoints (remove name %breakpoints :test #'equal)) name)
(defun clear-breakpoints ()
  "Remove all function entry breakpoints."
  (setq %breakpoints nil))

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
            (*print-pretty* t) (*print-right-margin* 76) (*print-readably* nil)
            (*print-pprint-dispatch* (copy-pprint-dispatch)))
        ;; Paused locals are summaries. Only inspect a JS graph on request.
        (set-pprint-dispatch 'miricl-js:value nil)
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
        (let ((locals (frame-locals frame)))
          (values (%text (frame-name frame)) (%text (frame-form frame))
                  (mapcar (lambda (binding) (cons (%text (car binding)) (%text (cdr binding)))) locals)
                  nil locals)))))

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
  (multiple-value-bind (name form bindings language locals) (%frame-details frame)
    ;; Keep the displayed bindings on the paused thread. The UI can select
    ;; one by position even if two bindings have the same printed name.
    (cons (js:array (- depth (svref frame 5)) name form
            (apply #'js:array (mapcar (lambda (pair) (js:array (car pair) (cdr pair))) bindings)) language)
          locals)))

;; Parse only command words here. A frame's reader consumes an expression
;; exactly once, including reader macros and restart argument forms.
(defun %terminal-split (line)
  (let* ((space '(#\Space #\Tab #\Return #\Newline))
         (text (string-trim space line))
         (i (position-if (lambda (ch) (member ch space)) text))
         (word (string-upcase (subseq text 0 i)))
         (colon (position #\: word :from-end t)))
    (values (if (and colon (< (1+ colon) (length word))
                     (loop for j below colon for ch = (char word j)
                           always (or (alphanumericp ch) (find ch "._-:"))))
                (subseq word (1+ colon)) word)
            (if i (string-left-trim space (subseq text i)) ""))))

(defun %terminal-number (text)
  (and (plusp (length text)) (every #'digit-char-p text)
       (if (> (length text) 16) (error "Number too large.") (parse-integer text))))

(defun %terminal-lookup (word restarts &optional restart-only)
  (let ((number (%terminal-number word)) (exact nil) (partial nil))
    (when number
      (return-from %terminal-lookup
        (or (and (< number (length restarts)) (nth number restarts))
            (error "No restart with that number."))))
    (flet ((prefix (name)
             (and (<= (length word) (length name))
                  (string= word name :end2 (length word)))))
      (unless restart-only
        (let ((alias (assoc word '(("?" . :help) ("H" . :help) ("U" . :up) ("D" . :down)
                                    ("B" . :bottom) ("F" . :frame) ("P" . :print) ("E" . :error)
                                    ("S" . :step) ("N" . :next) ("O" . :out)
                                    ("BT" . :details) ("DETAILS" . :details)
                                    ("L" . :list-locals) ("LOCALS" . :list-locals)
                                    ("INTO" . :step) ("OVER" . :next) ("RESUME" . :stop))
                            :test #'equal)))
          (when alias (return-from %terminal-lookup (cdr alias))))
        (dolist (command '(:help :up :down :bottom :frame :backtrace :print :source
                           :list-locals :eval :error :restart :restarts :step :next :out
                           :stop :toplevel :top :abort))
          (let ((name (symbol-name command)))
            (when (equal word name) (return-from %terminal-lookup command))
            (when (prefix name) (push command partial)))))
      (dolist (restart restarts)
        (let ((symbol (restart-name restart)))
          (when symbol
            (let ((name (string-upcase (symbol-name symbol)))
                  (full (string-upcase (%text symbol))))
              (cond ((or (equal word name) (equal word full)) (push restart exact))
                    ((or (prefix name) (prefix full)) (push restart partial))))))))
    (let ((matches (or exact partial)))
      (cond ((cdr matches) (error "Ambiguous command or restart. Use a longer name or a restart number."))
            ((and restart-only (null matches)) (error "No restart with that name."))
            (t (first matches))))))

(defun %terminal (condition hook)
  (declare (ignore hook))
  (let* ((%debugger-level (1+ %debugger-level))
         (thread (miricl::%%debugger 9))
         (stack (miricl::%%debugger 3)) (depth (miricl::%%debugger 8))
         (event (miricl::%%debugger 24)) (calls (getf event :frames))
         (restarts (compute-restarts condition)) (live (frames)) (selected (first live)))
    (miricl-threads::%critical
      (unless %terminal-lock (setq %terminal-lock (miricl-threads:make-recursive-lock :name "Debugger terminal"))))
    ;; Like a terminal's foreground session, only one stopped thread reads
    ;; input at a time. The lock is recursive for nested debugger entries.
    (miricl-threads:with-recursive-lock-held (%terminal-lock)
      (labels ((id (frame) (- depth (svref frame 5)))
               (show-error (out &optional restarts-only)
                 (unless restarts-only
                   (write-line (or (getf event :text) (%plain (%text condition t))) out))
                 (write-line (if restarts "restarts (invokable by number or by name):"
                                 "No restarts are available.") out)
                 (loop for restart in restarts for number from 0 do
                   (format out "  ~2D: [~A] ~A~%" number (%plain (%text (restart-name restart)))
                           (%plain (%text restart t)))))
               (show-frame (out &optional source-only)
                 (let* ((index (id selected))
                        (site (getf (find index calls :key (lambda (item) (getf item :id))) :site)))
                   (unless source-only
                     (format out "  ~2D: ~A~%" index (%plain (%text (frame-name selected)))))
                   (format out "      source: ~A~%" (%plain (%text (frame-form selected))))
                   (when site (%show-site site out t) (terpri out))))
               (show-stack (out arg full)
                 (cond ((and full (zerop (length arg)))
                        (if calls (write-line (format-diagnostic event t) out) (write-string stack out)))
                       (t
                        (let* ((n (if (zerop (length arg)) depth
                                      (or (%terminal-number arg)
                                          (error "Use BACKTRACE [n] with a nonnegative frame count."))))
                               (from (id selected))
                               (tail (member from calls :key (lambda (item) (getf item :id)))))
                          (if tail
                              (loop for frame in tail repeat n do
                                (format out "  ~2D: ~A" (getf frame :id) (%plain (getf frame :name)))
                                (when (getf frame :site)
                                  (write-char #\Space out) (%show-site (getf frame :site) out nil))
                                (terpri out))
                              (with-input-from-string (input stack)
                                (loop for line = (read-line input nil) for i from -1
                                      while (and line (< i (+ from n)))
                                      when (>= i from) do (write-line line out))))))))
               (execute (line out)
                 (multiple-value-bind (word arg) (%terminal-split line)
                   (when (plusp (length word))
                     (let ((command (%terminal-lookup word restarts)))
                       (when (and (eq command :restart) (plusp (length arg)))
                         (multiple-value-setq (word arg) (%terminal-split arg))
                         (setq command (%terminal-lookup word restarts t)))
                       (case command
                         (:help
                          (write-line "Commands can be abbreviated. Other input is evaluated in the selected frame.
  UP, DOWN, BOTTOM (U, D, B) | FRAME n | BACKTRACE [n] | BT
  PRINT (P) | SOURCE | LIST-LOCALS (L) | EVAL form | ERROR (E) | RESTARTS
  RESTART name/number [list-form] | STEP, NEXT, OUT (S, N, O) | STOP | TOPLEVEL (TOP) | ABORT
Other threads waiting for terminal input resume when this session exits." out))
                         ((:error :restart :restarts) (show-error out (not (eq command :error))))
                         ((:backtrace :details) (show-stack out arg (eq command :details)))
                         ((:frame :up :down :bottom)
                          (when (and (eq command :frame) (zerop (length arg)))
                            (setq arg (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                   (miricl::%%debugger 12 "Frame number: "))))
                          (let* ((pos (position selected live :test #'eq))
                                 (frame (case command
                                          (:frame (find (%terminal-number arg) live :key #'id))
                                          (:up (and (plusp pos) (nth (1- pos) live)))
                                          (:down (nth (1+ pos) live))
                                          (:bottom (car (last live))))))
                            (unless frame (error "Choose an inspectable frame from the backtrace."))
                            (setq selected frame)
                            (show-frame out)))
                         ((:print :source) (show-frame out (eq command :source)))
                         (:list-locals
                          (dolist (binding (frame-locals selected))
                            (format out "      ~A = ~A~%" (%plain (%text (car binding))) (%plain (%text (cdr binding))))))
                         ((:abort :toplevel :top) (miricl::%%debugger 4 nil) (return-from %terminal nil))
                         ((:step :next :out :stop)
                          (unless (typep condition 'step-condition) (error 'control-error))
                          (miricl::%%debugger 4
                            (case command (:step 0) (:next (+ 2 (miricl::%%debugger 6)))
                                          (:out (1+ (svref selected 3)))))
                          (invoke-restart 'continue))
                         ((nil :eval)
                          (let ((*standard-output* out))
                            (dolist (value (%frame-input selected (if command arg line) :eval))
                              (write-line (%plain value) out))))
                         (otherwise
                          (apply #'invoke-restart command
                            (when (plusp (length arg)) (%frame-input selected arg :restart))))))))))
        (let ((previous (miricl::%%debugger 13 thread)))
          (unwind-protect
            (let ((message (with-output-to-string (out)
                             (format out "~%debugger invoked on ~A in thread #~D, level ~D~%"
                                     (%plain (%text (type-of condition))) thread %debugger-level)
                             (show-error out)
                             (write-line "Type HELP for debugger help, or TOPLEVEL to return to the REPL." out)
                             (show-frame out))))
              (loop
                (let* ((prompt (if (> %debugger-level 1)
                                   (format nil "~D[~D] " (id selected) %debugger-level)
                                   (format nil "~D] " (id selected))))
                       (line (miricl::%%debugger 12 (concatenate 'string message prompt))))
                  (miricl::%%debugger 10 nil)
                  (setq message (handler-case (with-output-to-string (out) (execute line out))
                                  (error (c) (format nil "Error: ~A~%" (%plain (%text c t))))))
                  (miricl::%%debugger 10 t))))
            (miricl::%%debugger 13 previous)))))))

(defun %interactive (condition hook)
  (declare (ignore hook))
  (let* ((%debugger-level (1+ %debugger-level))
         (session (miricl-threads::%critical (incf %session-counter)))
         (parent %active-session) (%active-session session)
         (thread (miricl-threads::%thread 0))
         (public-thread (miricl-threads::%thread 3 thread))
         (thread-name (if public-thread (miricl-threads:thread-name public-thread) "Main thread"))
         (pending (list nil))
         (descriptions nil)
         (stack (miricl::%%debugger 3)) (stack-depth (miricl::%%debugger 8))
         (message (or (getf (miricl::%%debugger 24) :message) (%text condition t)))
         (restarts (compute-restarts condition))
         (has-result nil) (result-values nil) (result-output "") (result-error nil))
    ;; Commands execute on the application's stopped thread. Nested sessions
    ;; have distinct IDs and retain their parent's pending command.
    (unwind-protect
      (loop
        (setq descriptions (mapcar (lambda (frame) (%frame-description frame stack-depth)) (frames)))
        (%host-stop
          (js:array session (miricl-threads::%critical (incf %stop-counter))
            (miricl::%%debugger 9) thread-name %debugger-level parent (%text (type-of condition)) message stack
            (apply #'js:array (mapcar #'car descriptions))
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
                  (:inspect
                   (let ((binding (and frame (typep source 'unsigned-byte)
                                       (nth source (cdr (nth index descriptions))))))
                     (unless binding (error 'control-error))
                     (inspect (cdr binding))))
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
