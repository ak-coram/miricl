(in-package :cl-user)

(defparameter *thread-list-eq*
  (symbol-function (miricl-compiler::compiler-primitive 10 1 "%LIST-EQ")))
(defparameter *thread-list-left* (list :head :middle :left-before))
(defparameter *thread-list-right* (list :head :middle :right-before))
(defparameter *thread-list-mutated* nil)
(defparameter *thread-list-measuring* t)
(defparameter *thread-list-prefix-services* 0)

(defun thread-list-interrupt ()
  (cond (*thread-list-measuring* (incf *thread-list-prefix-services*))
        ((plusp *thread-list-prefix-services*) (decf *thread-list-prefix-services*))
        (t
         ;; Replaying the second pair or rereading its CDR would now fail.
         ;; The third pair can only match if its CARs are read after service.
         (setf (caddr *thread-list-left*) :after (caddr *thread-list-right*) :after
               (cadr *thread-list-left*) :replayed (cddr *thread-list-left*) :stale
               *thread-list-mutated* t)
         (return-from thread-list-interrupt (values :callback :noise))))
  (miricl-threads:interrupt-thread (miricl-threads:current-thread) #'thread-list-interrupt))

(defun arm-thread-list-interrupt ()
  (funcall *thread-apply-queue* 16 nil nil)
  (miricl-threads:interrupt-thread (miricl-threads:current-thread) #'thread-list-interrupt)
  (funcall *thread-apply-queue* 13 0 nil)
  (values))

(defun check-thread-list-comparison ()
  (and *thread-list-mutated*
       (handler-case (progn (funcall *thread-list-eq* '(:same . :left) '(:same . :right)) nil)
         (type-error (condition) (eq (type-error-datum condition) :left)))
       (handler-case (progn (funcall *thread-list-eq* '(:same :next) '(:same . :right)) nil)
         (type-error (condition) (eq (type-error-datum condition) :right)))
       (equal (multiple-value-list (funcall *thread-list-eq* '(:same :after) '(:same :after))) '(t))))
