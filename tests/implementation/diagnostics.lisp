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
(defmacro diag-pairs ((a b) (c d)) (list '+ a b c d))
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
;;; @computed-binding
(eval (list 'let (list (list 'x 1) (list 'x 2)) 'x))
;;; @computed-shared
(let ((form (list 'let (list (list 'x 1) (list 'x 2)) 'x)))
  (compile nil (list 'lambda nil form form)))
;;; @short-pair
(diag-pairs (1 2) (3))
;;; @dotted-pair
(diag-pairs (1 . 2) (3 4))
;;; @nested-pair
(destructuring-bind ((a (b c))) '((1 (2))) (list a b c))
;;; @default-pair
(let ((n 0))
  (destructuring-bind (&optional ((&whole w a) (progn (incf n) (list n)))) '()
    (list w a n)))
;;; @empty-pattern
(destructuring-bind (a ()) '(1 (2)) a)
;;; @pairs
(diag-pairs (10 11) (12 9))
;;; @macro-parameters
(defmacro diag-repeat ((price tax) price) (list price tax))
;;; @macro-rest
(defmacro diag-no-rest (a (&rest)) (list a))
;;; @macro-cycle
(defmacro diag-cycle (#1=(x . #1#)) 1)
;;; @macro-tree-cycle
(destructuring-bind (#1=(#1#)) nil 1)
;;; @dotted-pattern
(destructuring-bind ((a . b)) '((20 . 22)) (+ a b))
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
;;; @optional-body
(funcall #'(lambda (&optional (x price)) (declare (ignore x)) price) 1)
;;; @roundtrip-body
(funcall (eval (list 'function (function-lambda-expression #'(lambda (x) price)))) 1)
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
;;; @vector-index
(aref #(8 9) 4)
;;; @vector-set
(setf (svref (vector 8 9) 4) 0)
;;; @bit-index
(sbit #*11 4)
;;; @linear-index
(row-major-aref #2a((8 9)) 4)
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
;;; @notes-file
(defun diag-totals (total unused other)
  (declare (ignore other))
  (let ((amount 7)) (+ totla amount other (diag-later total))))
(defun diag-charge (n)
  (flet ((invoice (a b) (+ a b))) (invoice n)))
;;; @notes-later
(defun diag-later (count) (+ 1 count))
;;; @notes-unit
(let* ((reports nil) (runs 0)
       (miricl-debugger:*compiler-notes* t)
       (miricl-debugger:*diagnostic-observer*
         (lambda (item condition)
           (when (and (not condition) (eq :note (getf item :severity))) (push item reports)))))
  (flet ((build (path)
           (multiple-value-bind (file warnings failure) (compile-file path :print nil :verbose nil)
             (assert (and file (not warnings) (not failure))))))
    (assert (equal '(1 2)
              (multiple-value-list
                (with-compilation-unit ()
                  (build "/notes.lisp")
                  (with-compilation-unit (:override (progn (incf runs) nil)) (build "/later.lisp"))
                  (assert (null reports))
                  (values 1 2)))))
    (assert (and (= runs 1) (= 4 (length reports))))
    (let ((missing (find :unresolved-reference reports :key (lambda (r) (getf r :kind)))))
      (assert (equal "TOTLA" (getf missing :name)))
      (assert (search "TOTAL" (first (getf missing :help))))
      (assert (equal "/notes.lisp" (getf (getf missing :primary) :source)))
      (assert (= 3 (getf (getf missing :primary) :line))))
    (dolist (kind '(:ignored-variable :unused-variable :suspect-arity))
      (assert (find kind reports :key (lambda (r) (getf r :kind)))))
    (setq reports nil)
    (with-compilation-unit ()
      (with-compilation-unit (:override t) (build "/notes.lisp"))
      (assert (= 5 (length reports)))
      (build "/later.lisp"))
    (= 5 (length reports))))
;;; @notes-lexical
(let* ((reports nil)
       (miricl-debugger:*diagnostic-observer* (lambda (r c) (declare (ignore c)) (push r reports))))
  (flet ((build (source)
           (multiple-value-bind (fn warnings failure) (compile nil source)
             (assert (and fn (not warnings) (not failure))))))
    (build '(lambda (unused) 42))
    (assert (null reports))
    (let ((miricl-debugger:*compiler-notes* t))
      (build '(lambda (x &optional (y x)) (function (lambda () y))))
      (build '(lambda (x) (declare (ignorable x)) (let ((x 2)) x)))
      (build '(lambda (fn) (funcall fn 42)))
      (assert (null reports))
      (build '(lambda (x) (let ((x 2)) x)))
      (assert (and (= (length reports) 1) (eq (getf (first reports) :kind) :unused-variable)))
      (build '(lambda (cat bet) (list cat bet bat)))
      (assert (null (getf (first reports) :help)))
      (build '(lambda (total) (ttoal total)))
      (assert (null (getf (first reports) :help)))
      (build '(lambda (x) (flet ((invoice (a) a)) (invoiec x))))
      (assert (search "INVOICE" (first (getf (first reports) :help))))
      (catch 'leave
        (with-compilation-unit () (build '(lambda (lost) 0)) (throw 'leave nil)))
      (= (length reports) 4))))
;;; @notes-types
(let* ((reports nil) (miricl-debugger:*compiler-notes* t)
       (miricl-debugger:*diagnostic-observer* (lambda (r c) (declare (ignore c)) (push r reports))))
  (compile nil '(lambda (x) (declare (type integer x) (type string x)) x))
  (compile nil '(lambda (x) (declare (type string x)) (+ 10 x)))
  (compile nil '(lambda (x) (car x 1)))
  (and (equal (mapcar (lambda (r) (getf r :kind)) reports)
              '(:suspect-arity :type-mismatch :inconsistent-declarations))
       (= 2 (getf (second reports) :argument))
       (equal "NUMBER" (getf (second reports) :expected))))
;;; @notes-private
(let* ((reports nil) (miricl-debugger:*compiler-notes* t)
       (miricl-debugger:*diagnostic-values* nil)
       (miricl-debugger:*diagnostic-excerpts* nil)
       (miricl-debugger:*diagnostic-observer* (lambda (r c) (declare (ignore c)) (push r reports))))
  (compile nil '(lambda () (car 9876543)))
  (compile nil '(lambda (x) (declare (type (integer 9876543 9876543) x) (type string x)) x))
  (let ((call (find :type-mismatch reports :key (lambda (r) (getf r :kind)))))
    (and call (equal "LIST" (getf call :expected))
         (find :inconsistent-declarations reports :key (lambda (r) (getf r :kind)))
         (not (search "9876543" (prin1-to-string reports))))))
;;; @notes-plain
(with-output-to-string (*error-output*)
  (let ((miricl-debugger:*compiler-notes* t))
    (compile nil '(lambda (invoice-qty) 42))))
;;; @hir
(setf miricl-compiler:*compile-evaluations* :interpreted)
;;; @exit-keywords
:quit
:exit
(list ** * (eval :quit))
;;; @exit-invalid
(every (lambda (value)
         (handler-case (funcall #'miricl:exit value)
           (type-error () t)))
       '(nil -1 256 #x10000000000000000 1.5))
;;; @exit-cancel
(catch :cancel (unwind-protect (miricl:quit 1) (throw :cancel :still-here)))
;;; @exit-cleanup
(catch 'miricl:quit
  (unwind-protect (funcall #'miricl:exit (+ 20 3)) (write-line "clean")))
(error "Continued after exit")
;;; @exit-replace
(unwind-protect (miricl:exit 1) (miricl:quit))
;;; @ok
(+ 20 22)
