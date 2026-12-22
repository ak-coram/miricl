(in-package :cl-user)

;; At high DEBUG the file scanner also sees the original backquote. A
;; binding name in the generated code can be an arbitrary unquoted form.
(defun soundness-template (name value body)
  (declare (optimize (debug 3)))
  `(let ((,name ,value)) ,@body))
(let* ((seen nil)
       (miricl-debugger:*step-hook*
         (lambda (frame)
           (when (assoc 'body (miricl-debugger:frame-locals frame)) (setq seen t)))))
  (assert (equal (soundness-template 'x 41 '((1+ x))) '(let ((x 41)) (1+ x))))
  (assert seen))

(defparameter *soundness-graph* '#1=("λ𝄞" #2=(:shared) #2# . #1#))

;; Each LOAD must construct the graph before the recipe captures it.
(defparameter *soundness-recipes* 0)
(defun soundness-reader ()
  (load-time-value
    (let ((graph *soundness-graph*))
      (incf *soundness-recipes*)
      (lambda () graph))))
(let ((reader (soundness-reader)))
  (assert (and (eq (funcall reader) *soundness-graph*)
               (eq reader (soundness-reader))
               (= *soundness-recipes* 1))))

;; The compiler cannot infer the truth or type of a deferred value from
;; the object it uses to represent a pending load-time computation.
(defvar *soundness-load-input* nil)
(defun soundness-deferred ()
  (let ((value (load-time-value (values *soundness-load-input* :ignored))))
    (list (if value :yes :no) (symbolp value))))
(assert (equal (soundness-deferred)
               (list (if *soundness-load-input* :yes :no) (symbolp *soundness-load-input*))))

;; Only the active elements of a literal vector belong in the file. The
;; displaced view shares a string with the outer graph and points to itself.
(let* ((graph '#.(let* ((word (make-array 8 :element-type 'character
                                          :initial-contents "example!" :fill-pointer 7 :adjustable t))
                        (storage (vector nil word nil :unused))
                        (view (make-array 3 :displaced-to storage :displaced-index-offset 1
                                          :fill-pointer 2)))
                   (setf (aref view 1) view)
                   (list word view (make-array 5 :fill-pointer 0 :element-type 'bit))))
       (view (second graph)))
  (assert (and (string= (first graph) "example")
               (= (length view) 2)
               (eq (first graph) (aref view 0))
               (eq view (aref view 1))
               (typep (third graph) 'bit-vector)
               (zerop (length (third graph))))))

;; The first element is also an interior tail. Following the CDRs must
;; preserve that pending reference, the back edge and the dotted end.
(defparameter *soundness-fork* '#1=(#2=(:shared . :end) #1# . #2#))
(assert (and (eq (car *soundness-fork*) (cddr *soundness-fork*))
             (eq (second *soundness-fork*) *soundness-fork*)
             (equal (car *soundness-fork*) '(:shared . :end))))

(defparameter *soundness-functions*
  '#.(funcall (miricl-compiler:compile-hir
               '(lambda (initial)
                  (let ((n initial) (object (list :kept)))
                    (labels ((sum (x) (if (zerop x) n (+ x (sum (1- x))))))
                      (vector #'sum #'sum (lambda (delta) (incf n delta))
                              object (constantly object))))))
              40))
