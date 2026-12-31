;; Change policy inside a native caller, leaving the test driver in its
;; original mode. Macro expansion and LOAD-TIME-VALUE can both call EVAL
;; while the outer form is still being prepared.
(let ((invoke
        (compile-native
          '(lambda (mode macro-name maker)
             (let ((*compile-evaluations* mode))
               (declare (special *compile-evaluations*))
               (eval (list 'defmacro macro-name nil
                           (list 'list ''quote
                                 (list 'eval ''(function (lambda (x) (values (1+ x) :nested)))))))
               (let ((fn (eval (list macro-name))))
                 (assert (equal (multiple-value-list (funcall fn 41)) '(42 :nested)))
                 (when (eq mode t) (assert (compiler-primitive 26 fn))))
               (eval (list 'defun maker nil
                           '(load-time-value (function (lambda (x) (values x :loaded))))))
               (let ((fn (funcall maker)))
                 (assert (eq fn (funcall maker)))
                 (assert (equal (multiple-value-list (funcall fn 42)) '(42 :loaded)))
                 (when (eq mode t) (assert (compiler-primitive 26 fn))))
               (multiple-value-bind (fn warnings failure)
                   (compile nil '(lambda (x) (declare (optimize (debug 3))) (values x :debug)))
                 (assert (not (or warnings failure)))
                 (assert (equal (multiple-value-list (funcall fn 42)) '(42 :debug))))))))
      (macro-name (gensym)) (maker (gensym)))
  (unwind-protect
      (dolist (mode '(nil :interpreted t)) (funcall invoke mode macro-name maker))
    (when (fboundp maker) (fmakunbound maker))
    (when (macro-function macro-name) (fmakunbound macro-name)))
  ;; A nested EVAL observes the real state throughout explicit COMPILE.
  (funcall
    (compile-native
      '(lambda ()
         (let ((*compile-evaluations* t) (*compiler-state* :cold))
           (declare (special *compile-evaluations* *compiler-state*))
           (let ((fn (compile nil '(lambda ()
                                     (values (load-time-value (list *compiler-state* (+ 40 2))) :cold)))))
             (assert (compiler-primitive 26 fn))
             (assert (equal (multiple-value-list (funcall fn)) '((:cold 42) :cold)))
             (eq *compiler-state* :cold)))))))
