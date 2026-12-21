;;;; Both servers use the same binary socket and checked editor protocol.
;;;; Each bundle supplies its own RPC package and reader condition.
#+miricl-slynk-build
(defpackage #:slynk-rpc
  (:use #:cl)
  (:export #:read-packet #:read-message #:write-message
           #:slynk-reader-error #:slynk-reader-error.packet #:slynk-reader-error.cause))

(in-package #+miricl-swank-build #:swank/rpc
            #+miricl-slynk-build #:slynk-rpc)

(define-condition #+miricl-swank-build swank-reader-error
                  #+miricl-slynk-build slynk-reader-error (reader-error)
  ((packet :initarg :packet :reader #+miricl-swank-build swank-reader-error.packet
                                    #+miricl-slynk-build slynk-reader-error.packet)
   (cause :initarg :cause :reader #+miricl-swank-build swank-reader-error.cause
                                  #+miricl-slynk-build slynk-reader-error.cause)))

(defun read-chunk (stream size)
  (let* ((bytes (make-array size :element-type '(unsigned-byte 8)))
         (count (read-sequence bytes stream)))
    (unless (= count size)
      (when (zerop count) (error 'end-of-file :stream stream))
      (error "Truncated editor packet. Read ~D of ~D bytes." count size))
    bytes))

(defun read-packet (stream)
  ;; The same length check applies to the optional initial secret.
  (let ((size (miricl-editor:packet-length (read-chunk stream 6))))
    (miricl-utf8:decode (read-chunk stream size))))

(defun read-message (stream package)
  (let ((packet (read-packet stream)))
    (handler-case
        (miricl-editor:read-envelope packet package #+miricl-slynk-build t #+miricl-swank-build nil)
      (reader-error (condition)
        ;; The server formats the original condition with its debugger printer.
        (error #+miricl-swank-build 'swank-reader-error
               #+miricl-slynk-build 'slynk-reader-error
               :packet packet :cause condition)))))

(defun write-message (message package stream)
  (with-standard-io-syntax
    (let* ((*package* package) (*print-case* :downcase)
           (*print-pretty* nil) (*print-readably* nil)
           (*read-default-float-format* 'double-float)
           (form (miricl-editor:wire-form message))
           (text (prin1-to-string form)))
      (miricl-editor:write-packet stream
        (handler-case (miricl-utf8:encode text)
          (error ()
            ;; Avoid echoing invalid scalar values in the error report.
            (miricl-utf8:encode
             (prin1-to-string
              (if (and (consp form) (eq (car form) :return))
                  (list :return '(:abort "Invalid UTF-8 in editor reply.") (third form))
                  '(:reader-error "" "Invalid UTF-8 in editor reply."))))))))))
