;;;; Conditions, dispatch and tags.
(cond ((ready)) (cl:t 1) ((later) 2)) ;; unreachable-clause ((later) 2)
(cond (t 0) (first-test 1) (second-test 2)) ;; unreachable-clause (first-test 1)
(cond (nil 'no) (t 'yes)) ;; unreachable-clause nil
(cond (:always-true) (otherwise :no)) ;; unreachable-clause (otherwise :no)
(cond ('(item)) (fallback)) ;; unreachable-clause (fallback)
(cond () (ready)) ;; invalid-clause ()
(case tag broken) ;; invalid-clause broken
(case tag (nil :none) (otherwise :other)) ;; unreachable-clause nil
(ccase tag (() :none)) ;; unreachable-clause ()
(case tag (cl:otherwise 1) (:specific 2)) ;; invalid-clause cl:otherwise
(typecase obj (cl:t 1) (integer 2)) ;; invalid-clause cl:t
(etypecase obj (t 1) (symbol 2)) ;; unreachable-clause (symbol 2)
(ctypecase obj (cl:nil 1)) ;; unreachable-clause cl:nil
(case x ((:new-option :second) "🎵") (:NEW-OPTION 1)) ;; duplicate-case-key :NEW-OPTION
(ecase x ((a b) 1) ((c |B|) 2)) ;; duplicate-case-key |B|
(case x ((1 2 +01) 0)) ;; duplicate-case-key +01
(ccase x ((nil) 1) ((()) 2)) ;; duplicate-case-key ()
(case x (#\A 1) ((#\a #\A) 2)) ;; duplicate-case-key #\A
(ecase x (otherwise 1) ((cl:otherwise) 2)) ;; duplicate-case-key cl:otherwise
(tagbody label (print x) LABEL) ;; duplicate-tag LABEL
(dotimes (i 3) 2 (print i) 02) ;; duplicate-tag 02

;;;; Binding positions and assignments.
(let ((a 1) (A 2)) a) ;; duplicate-binding A
(multiple-value-bind (x y |X|) (values 1 2 3) (+ x y)) ;; duplicate-binding |X|
(do ((i 0 (1+ i)) I) ((plusp i) i)) ;; duplicate-binding I
(flet ((aux (x) x) (AUX () 3)) (aux)) ;; duplicate-binding AUX
(symbol-macrolet ((name (car x)) (NAME (cadr x))) name) ;; duplicate-binding NAME
(with-slots (x (X other)) object x) ;; duplicate-binding X
(with-accessors ((get read-1) (GET read-2)) object get) ;; duplicate-binding GET
(with-slots ((alias slot extra)) object alias) ;; invalid-binding (alias slot extra)
(with-accessors (bare) object) ;; invalid-binding bare
(with-accessors (()) object) ;; invalid-binding ()
(with-accessors ((name (wrong name))) object) ;; invalid-binding (wrong name)
(with-slots ((:alias slot)) object) ;; constant-variable :alias
(with-accessors ((cl:t read-slot)) object) ;; constant-variable cl:t
(defun repeated (x X) x) ;; duplicate-parameter X
(labels ((fun (x &optional (y 1 |X|)) (+ x y))) (fun 2)) ;; duplicate-parameter |X|
(lambda (arg &rest ARG) arg) ;; duplicate-parameter ARG
(function (lambda (k &key ((:name |K|) nil)) k)) ;; duplicate-parameter |K|
(list #'(lambda (&key (flag nil FLAG)) flag)) ;; duplicate-parameter FLAG
(let ((x 1 2)) x) ;; invalid-binding (x 1 2)
(let* not-a-list 3) ;; invalid-binding not-a-list
(multiple-value-bind ((a b)) (values 1) (+ a b)) ;; invalid-binding (a b)
(dolist (item) (print item)) ;; invalid-binding (item)
(do () nil (return)) ;; invalid-clause nil
(let ((cl:t 3)) 42) ;; constant-variable cl:t
(dotimes (:times 3)) ;; constant-variable :times
(setq cl:nil 42) ;; constant-variable cl:nil
(psetq x nil :new-name 1) ;; constant-variable :new-name
(setf cl:pi 0) ;; constant-variable cl:pi
(multiple-value-setq (x t) (values 1 2)) ;; constant-variable t
(setq (car item) 42) ;; invalid-assignment (car item)
(psetf (car x) 2 (cdr x)) ;; invalid-assignment (cdr x)
(setq x 0 y) ;; invalid-assignment y
(if) ;; invalid-form if
(cl:if x y z extra) ;; invalid-form cl:if
(return-from block-name 1 2) ;; invalid-form return-from
(throw tag) ;; invalid-form throw
(the integer) ;; invalid-form the

;;;; Possible program values, legal rebinding and uncertain reader forms.
(cond)
(cond (otherwise) ((predicate)) (t))
(case tag ((nil) 1) ((t otherwise) 2) (otherwise 3))
(ecase tag (t 1) (otherwise 2) (:otherwise 3))
(ccase (car pair) (otherwise 1) (t 2))
(typecase x (integer 1) (real 2) (t 3))
(etypecase x ((satisfies check) 1) ((satisfies check) 2))
(case tag ((1 |1| .25 |.25|) 1) ((#\a #\A) 2))
(case x ((#:tag #:tag) 1) (("same" "same") 2) (((a) (a)) 3))
(case x ((a . (b)) 1) (b 2))
(tagbody start (tagbody start (go end)) end)
(let* ((x 1) (x (1+ x))) x)
(let ((x 1) (|x| 2)) (+ x |x|))
(let nil 1)
(let ((a . (1))) a)
(do* ((x 1) (x (1+ x))) (t x))
(flet ((f (x) x) ((setf f) (new x) (setf (car x) new))) (f 1))
(with-slots (x (same x) (|x| y)) obj (list x same |x|))
(with-accessors ((a read) (b read) (c (setf getter))) obj (list a b c))
(with-slots ((name . (slot))) obj name)
(lambda (x &optional (y x yp) &key ((x z) y zp) &aux (x z) (x (1+ x))) (list yp zp x))
(defmacro template ((u v) &body body) (list u v body))
(defmethod process ((a cons) (b cons)) (cons a b))
(psetq x 1 x 2)
(setf (values x y) (values 1 2))
(setq x 1 . (y 2))
(if x . (y z))
(if #.(error "Never evaluate this"))
'(if nil)
(macrolet ((hide (form) (list 'quote form))) (hide (if)))
(defpackage #:structure-shadow (:use #:cl) (:shadow #:if #:case #:otherwise #:t))
(in-package #:structure-shadow)
(if)
(case x ((a a) 1))
(cl:case x (otherwise 1) (t 2) (cl:t 3))
(cl:cond (t 1) (cl:t 2))
(cl:let ((t 42)) (cl:setq t 1) t)
