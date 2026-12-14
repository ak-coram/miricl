(in-package :miriclj)

(js:define-import publish-repl-value ("miriclj" "value") (:string) :void)
(js:define-import publish-repl-namespace ("miriclj" "namespace") (:string) :void)
(js:define-import publish-function-lookup ("miriclj" "lookup") (:value) :void)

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
  (let* ((reader (make-source-reader source "<debugger>"))
         (form (read-form reader))
         (*evaluation-mode* :hir))
    (unless (and form (null (read-form reader)))
      (raise-clj :reader "Expected one Clojure expression"))
    (multiple-value-bind (wire declarations) (form-payload form nil nil (mapcar #'car locals))
      (let ((function (miricl-compiler:load-hir-code wire)))
        (mapc #'intern-var declarations)
        (if locals (funcall function (map 'vector #'cdr locals))
            (funcall function))))))

(defun clojure-frame-command (operation frame source)
  (let* ((site (miricl-debugger:frame-form frame))
         (*current-namespace* (second site))
         (locals (remove-if-not
                   (lambda (binding) (eq (symbol-package (car binding)) (find-package :miriclj.user)))
                   (miricl-debugger:frame-locals frame))))
    (ecase operation
      (:describe
       (let ((name (miricl-debugger:frame-name frame)))
         (values (qualified-name *current-namespace*
                   (if (and name (symbolp name)) (symbol-name name) "<fn>"))
                 (third site)
                 (mapcar (lambda (pair) (cons (symbol-name (car pair)) (debug-value-text (cdr pair)))) locals)
                 "clojure")))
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
               (consp (cddr site)) (stringp (third site)) (null (cdddr site)))
      #'clojure-frame-command)))

(setf miricl-debugger::*frame-frontend* #'clojure-frame-frontend)

(defun submit-repl-source (source mode file step)
  (declare (optimize (debug 3)))
  (unwind-protect
       (progn
         (when step (miricl-debugger:set-breakpoint 'submission))
         (restart-case
             (publish-repl-value (pr-value (eval-source source :mode mode :file file)))
           (abort () :report "Return to the Clojure REPL." nil)))
    (when step (miricl-debugger:remove-breakpoint 'submission))
    (publish-repl-namespace *current-namespace*))
  (values))

(defun submit-repl-line (line first)
  (when first (reset-terminal-input))
  (wasi-repl-line line 1048576)
  (publish-repl-namespace *current-namespace*)
  (values))
