;;;; Individual submissions and files used by diagnostics.mjs. Several
;;;; examples must reach the guest reader unbalanced or with read-time effects.

;;; @definitions
(defvar *diag-expansions* 0)
(defvar *diag-reads* 0)
(defvar *diag-reports* 0)
(defmacro inner (x) (incf *diag-expansions*) (error "Expected a literal quantity, got ~S" x))
(defmacro outer (x) (list 'inner x))
(defmacro bad (x) (list 'if x))
(defmacro pass-through (x) x)
(defmacro mutate (x) (let ((form (list 'if x))) (setf (cdr form) form) form))
(defmacro wrap-level (n) (if (zerop n) '(bad qty) (list 'wrap-level (1- n))))
(defmacro diag-warning () (warn "warning during compilation") 42)
(defmacro diag-style () (warn 'style-warning) 42)
(define-condition diag-error (error) ()
  (:report (lambda (c s) (declare (ignore c)) (incf *diag-reports*) (write-string "original report" s))))
(define-condition diag-broken (error) ()
  (:report (lambda (c s) (declare (ignore c s)) (error "broken reporter"))))
(defparameter *diag-error* (make-condition 'diag-error))
;;; @file
(in-package :cl-user)
(defun invoice (qty)
  (outer qty))
;;; @unfinished
(in-package :cl-user)
(defun invoice (qty)
  (+ qty 5)
;;; @compile
(compile-file "/batch.lisp")
;;; @load
(load "/batch.lisp")
;;; @compile-time
(eval-when (:compile-toplevel) (error "compile-time failure"))
;;; @load-time
(eval-when (:load-toplevel) (error "initializer failure"))
;;; @load-artifact
(load "/batch.wasm")
;;; @absent
(load "/not-here.lisp" :if-does-not-exist nil)
;;; @cannot-open
(open "/not-here.lisp" :direction :input)
;;; @outer
(outer qty)
;;; @bad
(let ((qty 1))
  (if qty (bad qty)))
;;; @forward
(pass-through (bad qty))
;;; @duplicate
(let ((cost 1) (cost 2)) cost)
;;; @parameters
(defun charge (price &key ((:discount price) 0)) price)
;;; @rest
(defun charge (price &rest) price)
;;; @quality
(defun charge (price) (declare (optimize (debug 4))) price)
;;; @foreign
(js:define-import diag-external ("diagnostics" "fail") () :void)
(diag-external)
;;; @computed
(eval (list 'if 42))
;;; @cyclic
(mutate qty)
;;; @deep
(wrap-level 22)
;;; @set-hook
(defvar *diag-hook* *macroexpand-hook*)
(defvar *diag-hook-count* 0)
(setq *macroexpand-hook*
      (lambda (fn form env)
        (if (and (consp form) (eq (car form) 'outer))
            (progn (incf *diag-hook-count*) (error "Hook called"))
            (funcall *diag-hook* fn form env))))
;;; @reset-hook
(progn (setq *macroexpand-hook* *diag-hook*) *diag-hook-count*)
;;; @shadow
(macrolet ((outer (x) (error "local ~A" x)))
  (outer local-value))
;;; @counts
(list *diag-reads* *diag-expansions* *diag-reports*)
;;; @type
(+ 1 "two")
;;; @explicit
(error 'type-error :datum nil :expected-type 'number)
;;; @unknown
price
;;; @missing-fn
(missing-price)
;;; @not-function
(funcall "bogus")
;;; @misspelled-clause
(loop for i from 1 to 3 dozz (print i))
;;; @method
(defgeneric item-price (item))
(item-price 42)
;;; @class
(make-instance 'class-missing)
;;; @slot
(defclass line-item () ())
(slot-value (make-instance 'line-item) 'cost)
;;; @dot-list
(length '(1 . 2))
;;; @cycle-list
(let ((items (list 'a 'b))) (rplacd (cdr items) items) (length items))
;;; @subscript
(aref (make-array '(2 3)) 0 4)
;;; @rank
(aref (make-array '(2 3)) 0)
;;; @contents
(make-array '(2 2) :initial-contents '((1 2) (3)))
;;; @index
(elt "text" 5)
;;; @empty
(vector-pop (make-array 2 :fill-pointer 0))
;;; @growth
(vector-push-extend 42 (make-array 1 :fill-pointer 1))
;;; @element
(setf (aref (make-array 1 :element-type '(unsigned-byte 8)) 0) 300)
;;; @div
(/ 2 0)
;;; @inactive
(invoke-restart 'no-restart)
;;; @throw
(throw 'no-matching-catch 17)
;;; @missing
(load "/not-here.lisp")
;;; @arity
(funcall #'car)
;;; @ordered
(progn (write-string "before-") (warn "one") (write-string "-between-") (warn "two") (write-string "-after") 42)
;;; @redirect
(with-output-to-string (*error-output*) (warn "redirected"))
;;; @handled
(let ((seen nil))
  (handler-case
      (handler-bind ((diag-error (lambda (c)
                                  (setf seen (miricl-debugger:condition-diagnostic c :provisional t)))))
        (error *diag-error*))
    (diag-error (c) (and (eq c *diag-error*) (getf seen :primary)
                         (zerop *diag-reports*)))))
;;; @same
(error *diag-error*)
;;; @partial
(progn (write-string "first") (error 'diag-broken))
;;; @controls
(error "x~Cy~Cz" (code-char 27) (code-char #x202e))
;;; @silent
(handler-bind ((warning #'muffle-warning)) (warn "silent") (signal *diag-error*) 42)
;;; @suppressed
(let ((miricl-debugger:*diagnostic-values* nil)
      (miricl-debugger:*diagnostic-excerpts* nil))
  (error 'type-error :datum "private" :expected-type 'integer))
;;; @broken-provider
(let ((miricl-debugger:*diagnostic-provider*
        (lambda (condition record)
          (declare (ignore condition)) (setf (getf record :primary) 100) record))
      (miricl-debugger:*diagnostic-observer*
        (lambda (record condition) (declare (ignore record condition)) (error "observer failed"))))
  (error "preserved"))
;;; @many-warnings
(dotimes (i 48) (warn "warning ~D" i))
;;; @warning-macro
(diag-warning)
;;; @flag-style
(handler-bind ((warning #'muffle-warning))
  (multiple-value-bind (fn warnings failure) (compile nil '(lambda () (diag-style)))
    (and warnings (not failure) (= 42 (funcall fn)))))
;;; @flag-warning
(handler-bind ((warning #'muffle-warning))
  (multiple-value-bind (fn warnings failure) (compile nil '(lambda () (diag-warning)))
    (and warnings failure (= 42 (funcall fn)))))
;;; @flag-file
(handler-bind ((warning #'muffle-warning))
  (multiple-value-bind (path warnings failure) (compile-file "/flag.lisp")
    (list (not (null path)) (not (null warnings)) (not (null failure)))))
;;; @style-file
(defun flagged () (diag-style))
;;; @warning-file
(defun flagged () (diag-warning))
;;; @unfinished-input
(incf *diag-reads*)
(+ 1
;;; @read
#.(progn (incf *diag-reads*) 1)
#+(or) (outer not-read)
#| a comment |# (outer qty)
;;; @read-effect
(let ((*read-eval* nil)) (read-from-string "#.(error 'diag-broken)"))
;;; @reader
(let ((*readtable* (copy-readtable)))
  (set-macro-character #\! (lambda (s c) (declare (ignore s c)) (incf *diag-reads*) (values)))
  (read-from-string "(! 42)"))
;;; @stream
(let ((stream (make-concatenated-stream (make-string-input-stream "42
(2") (make-string-input-stream " . 3 4)"))))
  (miricl-debugger:with-diagnostic-input (stream :source "parts" :operation :read)
    (read stream)
    (read stream)))
;;; @reader-failure
(let ((*readtable* (copy-readtable)))
  (set-macro-character #\! (lambda (s c) (declare (ignore s c)) (incf *diag-reads*) (error "bad bang")))
  (with-input-from-string (stream "(hello ! goodbye)")
    (miricl-debugger:with-diagnostic-input (stream :source "reader" :operation :read)
      (read stream))))
;;; @unexpected
(+ 1 2))
;;; @invalid-dot
(1 . 2 3)
;;; @bad-radix
#99r123
;;; @bad-package
not-a-package::thing
;;; @bad-external
cl:dont-intern-me
;;; @package-conflict
(make-package "COMMON-LISP")
;;; @bad-label
(#2#)
;;; @same-label
(#1=foo #1=bar)
;;; @unknown-dispatch
#?abc
;;; @bad-vector
#1(1 2)
;;; @bad-structure
#s(no-such-structure :key 3)
;;; @feature
#+(bogus 1) 23
;;; @feature-not
#-(not x y) 23
;;; @feature-skip
#+(or) #s(no-such-structure :key 3) 42
;;; @unfinished-string
(+ 42 "a
;;; @unfinished-comment
#| foo
;;; @region
; 🧪
	(outer qty)
;;; @malformed
(let ((circular (list :bad)))
  (setf (cdr circular) circular)
  (and (null (miricl-debugger:copy-diagnostic circular))
       (null (miricl-debugger:copy-diagnostic
              '(:language :common-lisp :severity :error :phase :eval :kind :error :message "a" :primary 100)))
       (null (miricl-debugger:copy-diagnostic
              '(:language :common-lisp :severity :error :phase :eval :kind :error :message "a" :message "b")))
       (null (miricl-debugger:copy-diagnostic
              '(:language :common-lisp :severity :error :phase :eval :kind :error :message "a"
                :primary (:source "x" :start 4 :end 2))))
       (null (miricl-debugger:copy-diagnostic
              (list :language :common-lisp :severity :error :phase :eval :kind :error :message "a" :frames (list #'identity))))))
;;; @privacy
(let* ((miricl-debugger:*diagnostic-excerpts* nil)
       (miricl-debugger:*diagnostic-values* nil)
       (copy (miricl-debugger:copy-diagnostic
               '(:language :common-lisp :severity :error :phase :eval :kind :error :message "a"
                 :frames ((:name "callee" :site (:source "x" :start 0 :end 2 :line 1 :column 1
                                                 :excerpt "secret" :excerpt-start 0)))
                 :actual "secret" :expansion ((:operator "test" :input "secret"))))))
  (and (getf copy :hide-excerpts) (getf copy :hide-values)
       (not (search "secret" (prin1-to-string copy)))))
;;; @hir
(setf miricl-compiler:*compile-evaluations* :interpreted)
;;; @ok
(+ 20 22)
