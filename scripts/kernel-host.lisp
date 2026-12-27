;;;; After the session kind and private directory, the parent sends each
;;;; request ID and its optional source pathname on separate lines.
(in-package #:cl-user)

(let ((host (string= (read-line) "host")) (directory (pathname (read-line)))
      (- nil) (+ nil) (++ nil) (+++ nil) (* nil) (** nil) (*** nil) (/ nil) (// nil) (/// nil))
  (labels ((file (id type)
             (make-pathname :name id :type type :defaults directory))
           (publish (id writer)
             (let ((temp (file id "tmp")))
               (with-open-file (out temp :direction :output :if-exists :error :external-format :utf-8)
                 (funcall writer out))
               ;; Both streams are closed before the parent sees the result.
               (rename-file temp (file id "out"))))
           ;; LOAD :PRINT can echo forms or omit secondary values. Plain
           ;; sessions use a REPL loop and retain the current package.
           (repl (input origin)
             (with-open-file (source input :external-format :utf-8)
               (let* ((*load-pathname* (unless (zerop (length origin)) (pathname origin)))
                      (*load-truename* (and *load-pathname* (probe-file *load-pathname*)))
                      (eof (gensym)))
                 (loop for form = (read source nil eof) until (eq form eof) do
                   (setf - form)
                   (let ((results (multiple-value-list (eval form))))
                     (shiftf +++ ++ + form)
                     (shiftf *** ** * (first results))
                     (shiftf /// // / results)
                     (dolist (value results)
                       (fresh-line)
                       (prin1 value)
                       (terpri)))))))
           (evaluate (id origin out)
             (let* ((*standard-input* (make-string-input-stream ""))
                    (*standard-output* out) (*error-output* out) (*trace-output* out)
                    (*terminal-io* (make-two-way-stream *standard-input* out))
                    (*query-io* *terminal-io*) (*debug-io* *terminal-io*)
                    (*print-circle* t))
               (handler-case
                   (if host
                       (load (file id "lisp") :verbose nil :print t :external-format :utf-8)
                       (repl (file id "lisp") origin))
                 (error (condition)
                   (with-open-file (message (file id "error") :direction :output
                                            :if-exists :error :external-format :utf-8)
                     (handler-case (princ condition message)
                       (error () (write-string "Could not print Lisp error" message)))))))))
    (publish "server" (lambda (out)
                        (write-line (lisp-implementation-type) out)
                        (write-line (lisp-implementation-version) out)))
    (loop for id = (read-line *standard-input* nil) while id do
      (let ((origin (read-line)))
        (publish id (lambda (out) (evaluate id origin out)))))))
