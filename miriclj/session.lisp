(in-package :miriclj)

(js:define-import take-repl-input ("miriclj" "input") () :string)
(js:define-import publish-repl-value ("miriclj" "value") (:string) :void)
(js:define-import publish-repl-namespace ("miriclj" "namespace") (:string) :void)
(js:define-import publish-function-lookup ("miriclj" "lookup") (:value) :void)
(js:define-import pending-line ("miriclj" "pending") () :string)
(js:define-import publish-pending-line ("miriclj" "savePending") (:string) :void)
(js:define-import previous-trace ("miriclj" "trace") (:boolean) :string)
(js:define-import publish-trace ("miriclj" "saveTrace") (:string :string) :void)

(defun lookup-clojure-function (name)
  ;; Wrap the Var so installed listeners follow subsequent definitions.
  (let* ((qualified (js:from-js name))
         (var (and (stringp qualified) (find-var qualified)))
         (root (and var (var-value var))))
    (cond ((null var) js:+undefined+)
          ((or (clj-function-p root) (clj-multifn-p root) (functionp root)
               (foreign-function-p root))
           (foreign-callback var))
          (t js:+null+))))

(defun initialize-session ()
  (setf *terminal-trace-reader* #'previous-trace *terminal-trace-writer* #'publish-trace)
  (reset-terminal-input)
  (publish-repl-namespace *current-namespace*)
  (publish-function-lookup (js:callback #'lookup-clojure-function))
  (values))

(defun debug-value-text (value &optional realize-sequences)
  (handler-case
      (with-output-to-string (stream)
        (write-clj-value value stream t (cons 64 realize-sequences)))
    (error () "#<unprintable>")))

(defun eval-debug-expression (source locals)
  ;; Pass the stopped thread's objects directly. Reading their printed previews
  ;; would lose identity and cannot reproduce closures, atoms or lazy sequences.
  (let ((reader (make-source-reader source "<debugger>")) (*evaluation-mode* :hir))
    (with-clojure-diagnostics (reader :debugger-eval)
      (let ((*diagnostic-form* (read-form reader)))
        (unless (and *diagnostic-form* (null (read-form reader)))
          (reader-issue reader :reader "Expected one Clojure expression"))
        (multiple-value-bind (wire declarations) (form-payload *diagnostic-form* nil nil (mapcar #'car locals))
          (let ((function (miricl-compiler:load-hir-code wire)))
            (mapc #'intern-var declarations)
            (if locals (funcall function (map 'vector #'cdr locals))
                (funcall function))))))))

(defun clojure-frame-locals (frame)
  (remove-if-not
    (lambda (binding) (eq (symbol-package (car binding)) (find-package :miriclj.user)))
    (miricl-debugger:frame-locals frame)))

(defun clojure-frame-command (operation frame source)
  (let* ((site (miricl-debugger:frame-form frame))
         (*current-namespace* (second site))
         (locals (clojure-frame-locals frame)))
    (ecase operation
      (:describe
       (values (fourth site) (third site)
               (mapcar (lambda (pair) (cons (symbol-name (car pair)) (debug-value-text (cdr pair)))) locals)
               "clojure"))
      (:eval (list (debug-value-text (eval-debug-expression source locals) t)))
      (:restart
       (let ((arguments (eval-debug-expression source locals)))
         (unless (kindp arguments :vector)
           (raise-clj :argument "Restart arguments must be a Clojure vector. For one argument, use [value]."))
         (data-items arguments))))))

(defun clojure-frame-frontend (frame)
  (let ((site (miricl-debugger:frame-form frame)))
    (when (and (consp site) (eq (car site) 'debug-site)
               (consp (cdr site)) (stringp (second site))
               (consp (cddr site)) (stringp (third site))
               (consp (cdddr site)) (stringp (fourth site)) (null (cddddr site)))
      #'clojure-frame-command)))

(setf miricl-debugger::*frame-frontend* #'clojure-frame-frontend)

(defun submit-repl-source (mode file step revision start line column)
  (declare (optimize (debug 3)))
  (unwind-protect
       (progn
         (when step (miricl-debugger:set-breakpoint 'submission))
         (restart-case
             (publish-repl-value (eval-source (take-repl-input) :mode mode :file file :print-result t
                                              :consume #'repl-evaluate :interactive t
                                              :revision revision :start start :line line :column column))
           (abort () :report "Return to the Clojure REPL." nil)))
    (when step (miricl-debugger:remove-breakpoint 'submission))
    (publish-repl-namespace *current-namespace*))
  (values))

(defun submit-repl-line (operation)
  ;; An incomplete submission is live input for this terminal. Keep it
  ;; available to the next line without rooting it in a saved image.
  (let ((*wasi-pending* (if (member operation '(:start :first)) "" (pending-line))))
    (unwind-protect
         (ecase operation
           (:start (wasi-repl-start))
           (:end (wasi-repl-eof))
           ((:first :line)
            (when (eq operation :first) (reset-terminal-input))
            (wasi-repl-line (take-repl-input) 1048576)))
      (publish-pending-line *wasi-pending*)
      (publish-repl-namespace *current-namespace*)))
  (values))
