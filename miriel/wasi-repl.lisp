;;;; The standalone terminal receives decoded lines from the WASI component.
(in-package #:miriel)

(defvar *wasi-pending* nil)
(defvar *wasi-line* 1)
(defvar *wasi-start* 0)

(defun wasi-prompt ()
  (write-string (if *wasi-pending* "  ...> " "ELISP> "))
  (values))

(defun wasi-register-library-entry (key lexical shorthands entry)
  ;; The static linker can resolve a function only while loading its unit.
  ;; Save the callable itself, including for a library first used later.
  (unless *el-native-libraries*
    (setq *el-native-libraries* (make-hash-table :test 'equal)))
  (let ((library (or (gethash key *el-native-libraries*)
                     (setf (gethash key *el-native-libraries*) (list lexical shorthands)))))
    (push entry (cddr library))))

(defun wasi-repl-start ()
  (miricl:select-build-target :wasi)
  (setq miricl-compiler:*compile-evaluations* nil)
  (maphash (lambda (key library)
             (declare (ignore key))
             (setf (cddr library) (nreverse (cddr library))))
           *el-native-libraries*)
  (let ((*el-boot-libraries* *el-native-libraries*)
        (*el-evaluation-mode* :native) (*el-allow-compilation* nil))
    (el-bootstrap-runtime))
  (reset-terminal-history)
  (setq *wasi-pending* nil *wasi-line* 1 *wasi-start* 0)
  (wasi-prompt))

(defun wasi-submit (source eof)
  (setq *wasi-pending* nil)
  (handler-case
      (ecase (check-input source eof)
        (:empty nil)
        (:incomplete (setq *wasi-pending* (concatenate 'string source (string #\Newline))))
        (:ready
         (let ((miricl-compiler::*hir-request-key* (vector)))
           ;; WASI lacks weak tables. Retain pcase expansions only for
           ;; this input and the libraries that it loads.
           (progv (list (el-intern "pcase--memoize")) (list (make-hash-table :test 'eq))
             (run-submission
              t nil
              (lambda ()
                (eval-source source :mode :hir :file "<stdin>"
                             :lexical (source-lexical-p source t)
                             :start *wasi-start* :line *wasi-line*))
              #'write-line)))))
    (error (c) (format t "*** Eval error ***  ~A~%" c)))
  (unless *wasi-pending*
    (incf *wasi-start* (1+ (length source)))
    (incf *wasi-line* (1+ (count #\Newline source))))
  (values))

(defun wasi-repl-line (line)
  (wasi-submit (if *wasi-pending* (concatenate 'string *wasi-pending* line) line) nil)
  (wasi-prompt))

(defun wasi-repl-eof ()
  (when *wasi-pending* (wasi-submit *wasi-pending* t))
  (values))
