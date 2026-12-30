(in-package :miriclj)

(defvar *wasi-pending* "")
(defvar *wasi-line* 1)
(defvar *wasi-column* 1)
(defvar *wasi-next-line* 1)
(defvar *wasi-base* 0)
(defvar *wasi-next-base* 0)
(defvar *last-terminal-trace* nil)
(defvar *terminal-trace-reader* nil)
(defvar *terminal-trace-writer* nil)

;; Only interactive submissions advance the history. Bind the actual
;; values so PP sees the original object, even across submissions.
(defvar *repl-history*
  (mapcar (lambda (name) (list (mark-var-bound (var-at name))))
          '("clojure.core/*1" "clojure.core/*2" "clojure.core/*3")))

(defun repl-evaluate (form evaluate)
  (declare (ignore form))
  (let ((*var-bindings* (acons (mark-var-bound (var-at "clojure.core/*repl*")) t
                               (append *repl-history* *var-bindings*))))
    (unwind-protect
         (with-binding-scope
           (let ((value (funcall evaluate)))
             (shift-repl-history value)
             value))
      ;; A nested binding could have removed the enclosing namespace.
      ;; Restore a live selection before reading the next form or prompting.
      (let ((cell (assoc (var-at "clojure.core/*ns*") *var-bindings*)))
        (setf *repl-namespace* (live-repl-namespace (cdr cell))
              (cdr cell) *repl-namespace*)))))

(defun wasi-prompt ()
  (if (plusp (length *wasi-pending*))
      (write-string "... ")
      (format t "~A=> " *current-namespace*)))

(defun terminal-stack (report)
  ;; Only the most recent terminal error, with labels and positions.
  ;; Do not keep the condition, excerpts, expansion previews or input.
  (let ((frames (loop for frame in (getf report :frames) repeat 64
                      for site = (getf frame :site)
                      collect
                        (append (list :id (getf frame :id) :name (getf frame :name))
                                (when (getf frame :role) (list :role (getf frame :role)))
                                (when (and (getf site :source) (getf site :line))
                                  (list :site (list :source (getf site :source)
                                                    :line (getf site :line)
                                                    :column (getf site :column))))))))
    (miricl-debugger:copy-diagnostic
      (list :language :clojure :kind (getf report :kind) :severity :error
            :phase (getf report :phase) :message "Last terminal failure"
            :frames frames :truncated (if (nthcdr 64 (getf report :frames)) t nil)))))

(defun terminal-trace-text (report detail)
  (if report
      (let ((trace (copy-list report)))
        (unless detail
          (setf (getf trace :frames)
                (remove-if (lambda (frame) (eq :helper (getf frame :role))) (getf trace :frames))))
        (miricl-debugger:format-diagnostic trace t))
      ""))

(defun remember-terminal-trace (trace)
  ;; The standalone prompt lives only as long as its command. A saveable
  ;; session delegates the last two display choices to its host instance.
  (if *terminal-trace-writer*
      (funcall *terminal-trace-writer* (terminal-trace-text trace nil) (terminal-trace-text trace t))
      (setf *last-terminal-trace* trace)))

(defun reset-terminal-input ()
  (setf *wasi-pending* "" *wasi-line* 1 *wasi-column* 1 *wasi-next-line* 1
        *wasi-base* 0 *wasi-next-base* 0)
  (remember-terminal-trace nil))

(defun wasi-repl-start ()
  ;; The JavaScript terminal calls this entry too. Keep explicit build
  ;; targets intact when a saved application runs on a different host.
  (when (and (miricl:wasi-p) (eq :portable (miricl:build-target)))
    (miricl:select-build-target :wasi))
  (reset-terminal-input)
  (wasi-prompt)
  (values))

(defun print-terminal-trace (&optional detail)
  (unless (or (null detail) (eq detail (keyword-value "all")))
    (raise-clj :argument "Use (miriclj.repl/trace) or (miriclj.repl/trace :all)"))
  (let ((text (if *terminal-trace-reader*
                  (funcall *terminal-trace-reader* (and detail t))
                  (terminal-trace-text *last-terminal-trace* detail))))
    (when (plusp (length text)) (write-line text)))
  nil)

(install-extension "miriclj.repl/trace" '(() (detail))
  "Print the most recent terminal error trace. Pass :all to include internal frames."
  #'print-terminal-trace)

(defun terminal-attempt (function &optional allow-pending)
  ;; HANDLER-CASE alone runs too late to locate the active Clojure calls.
  ;; A completed or handled operation never publishes a speculative report.
  (let ((failed nil) (report nil))
    (flet ((pending-p (condition)
             (and allow-pending (typep condition 'clj-error)
                  (eq (clj-error-category condition) :incomplete))))
      (handler-case
          (handler-bind ((error (lambda (condition)
                                  (unless (pending-p condition)
                                    (setf failed condition
                                          report
                                          (handler-case
                                              (miricl-debugger:condition-diagnostic condition :provisional t)
                                            (error () nil)))))))
            (funcall function))
        (error (condition)
          (cond ((pending-p condition) :pending)
                (t (let ((record (and report (eq failed condition)
                                      (miricl-debugger:complete-diagnostic report condition))))
                     (remember-terminal-trace (and record (terminal-stack record)))
                     (write-line (if record (miricl-debugger:format-diagnostic record)
                                     "Clojure error. Diagnostic unavailable."))
                     nil))))))))

(defun wasi-read-input (text eof)
  (let ((reader (make-source-reader text "<stdin>")) (*var-bindings* (submission-bindings t)))
    (setf (source-reader-line reader) *wasi-line* (source-reader-base reader) *wasi-base*
          (source-reader-column reader) *wasi-column* *wasi-pending* "")
    (with-clojure-diagnostics (reader :eval)
      (loop
        (skip-space reader)
        (let* ((start (source-reader-index reader)) (line (source-reader-line reader))
               (column (source-reader-column reader))
               (form (terminal-attempt (lambda () (read-form reader)) (not eof))))
          (unless form (return))
          (when (eq form :pending)
            (setf *wasi-pending* (subseq text start) *wasi-line* line *wasi-column* column
                  *wasi-base* (+ (source-reader-base reader) start))
            (return))
          ;; Commit complete forms once, even when the next one is pending.
          (let ((*diagnostic-form* form))
            (terminal-attempt
              (lambda ()
                (let* ((value (repl-evaluate form (lambda () (eval-form form (default-evaluation-mode)))))
                       (*diagnostic-phase* :print-eval-result))
                  (write-line (pr-value value)))))))))))

(defun wasi-repl-line (line &optional limit)
  (when (and limit (> (+ (length *wasi-pending*) (length line) 1) limit))
    (reset-terminal-input)
    (write-line "Error: REPL input exceeds the character limit.")
    (wasi-prompt)
    (return-from wasi-repl-line (values)))
  (when (zerop (length *wasi-pending*))
    (setf *wasi-line* *wasi-next-line* *wasi-column* 1 *wasi-base* *wasi-next-base*))
  ;; A host can provide more than one line in a single chunk. Count the
  ;; appended newline, combining it with a final CR like the reader does.
  (incf *wasi-next-line* (1+ (count #\Newline line)))
  (loop for i = (position #\Return line) then (position #\Return line :start (1+ i))
        while i
        when (and (< (1+ i) (length line)) (char/= #\Newline (char line (1+ i))))
          do (incf *wasi-next-line*))
  (incf *wasi-next-base* (1+ (length line)))
  (wasi-read-input (concatenate 'string *wasi-pending* line (string #\Newline)) nil)
  (wasi-prompt)
  (values))

(defun wasi-repl-eof ()
  (when (plusp (length *wasi-pending*))
    (wasi-read-input *wasi-pending* t))
  (values))
