(in-package :miriclj)

(defvar *wasi-pending* "")
(defvar *wasi-line* 1)
(defvar *wasi-column* 1)
(defvar *wasi-next-line* 1)

(defun wasi-prompt ()
  (if (plusp (length *wasi-pending*))
      (write-string "... ")
      (format t "~A=> " *current-namespace*)))

(defun reset-terminal-input ()
  (setf *wasi-pending* "" *wasi-line* 1 *wasi-column* 1 *wasi-next-line* 1))

(defun wasi-repl-start ()
  (reset-terminal-input)
  (wasi-prompt)
  (values))

(defun wasi-read-input (text eof)
  (let ((reader (make-source-reader text "<stdin>")))
    (setf (source-reader-line reader) *wasi-line*
          (source-reader-column reader) *wasi-column*
          *wasi-pending* "")
    (loop
      (skip-space reader)
      (let* ((start (source-reader-index reader)) (line (source-reader-line reader))
             (column (source-reader-column reader))
             (form (handler-case (read-form reader)
                     (clj-error (e)
                       (if (and (eq (clj-error-category e) :incomplete) (not eof))
                           (setf *wasi-pending* (subseq text start)
                                 *wasi-line* line *wasi-column* column)
                           (format t "Error: ~A~%" e))
                       nil))))
        (unless form (return))
        ;; Commit complete forms once, even when the next form needs more input.
        (handler-case (write-line (pr-value (eval-form form (default-evaluation-mode))))
          (error (condition) (format t "Error: ~A~%" condition)))))))

(defun wasi-repl-line (line &optional limit)
  (when (and limit (> (+ (length *wasi-pending*) (length line) 1) limit))
    (reset-terminal-input)
    (write-line "Error: REPL input exceeds the character limit.")
    (wasi-prompt)
    (return-from wasi-repl-line (values)))
  (when (zerop (length *wasi-pending*))
    (setf *wasi-line* *wasi-next-line* *wasi-column* 1))
  (incf *wasi-next-line*)
  (wasi-read-input (concatenate 'string *wasi-pending* line (string #\Newline)) nil)
  (wasi-prompt)
  (values))

(defun wasi-repl-eof ()
  (when (plusp (length *wasi-pending*))
    (wasi-read-input *wasi-pending* t))
  (values))
