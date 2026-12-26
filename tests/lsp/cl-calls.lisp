;;;; Keyword arguments begin after every positional parameter, even with &REST.
(defun dispatch-job (job &optional channel &rest opts &key ((:run execute) t given) |Quiet|)
  (list job channel opts execute given |Quiet|))
(dispatch-job 1)
(dispatch-job 1 :run)
(dispatch-job 1 nil :run t :|Quiet| nil :run nil)
(dispatch-job 1 nil :execute t) ;; unknown-keyword :execute
(dispatch-job 1 nil :quiet nil) ;; unknown-keyword :quiet
(dispatch-job 1 nil :run t :|Quiet|) ;; odd-keyword-arguments :|Quiet|
(dispatch-job 1 nil "run" t) ;; invalid-keyword "run"
(dispatch-job 1 nil :allow-other-keys nil)
(dispatch-job 1 nil :other 1 :allow-other-keys t :allow-other-keys nil)
(dispatch-job 1 nil :other 1 :allow-other-keys nil :allow-other-keys t) ;; unknown-keyword :other
(dispatch-job 1 nil :other 1 :allow-other-keys computed)
(dispatch-job 1 nil :other 1 dynamic-key 4)
(dispatch-job 1 nil dynamic-key t :allow-other-keys nil :other 1)
(dispatch-job 1 nil :allow-other-keys () dynamic-key t :other 1) ;; unknown-keyword :other
(dispatch-job 1 nil :other 1 :allow-other-keys 'nil) ;; unknown-keyword :other
(dispatch-job 1 nil :other 1 :allow-other-keys (quote nil)) ;; unknown-keyword :other

;;;; Explicit keyword parameter names may be symbols outside KEYWORD.
(flet ((encode (&key ((public local)) &aux (copy local)) copy)
       (flags (&key) nil)
       (open-ended (&key value &allow-other-keys) value)
       (variadic (arg &rest tail) (cons arg tail)))
  (encode 'public 1)
  (encode (quote public) 1)
  (encode :public 1) ;; unknown-keyword :public
  (encode 'private 1) ;; unknown-keyword 'private
  (flags :unknown 1) ;; unknown-keyword :unknown
  (open-ended :unrelated t)
  (funcall #'open-ended :other 1 :allow-other-keys nil)
  (apply #'open-ended :other '(1 :allow-other-keys nil))
  (variadic 1 :x :y :z))
(labels ((recur (x &key limit)
           (if x (recur nil :max limit) limit))) ;; unknown-keyword :max
  (recur t :limit 2))
((lambda (x &key limit) (list x limit)) 1 :unknown t) ;; unknown-keyword :unknown
((lambda (x) x)) ;; invalid-arity lambda

;;;; Standard contracts carry optional parameters and implementation extensions.
(find x items :start 0 :test #'equal)
(cl:find x items :starts 0) ;; unknown-keyword :starts
(find-if #'numberp items :test #'eq) ;; unknown-keyword :test
(read-from-string "x" nil nil :start 0)
(read-from-string "x" :start 0)
(read-from-string "x" nil nil :start) ;; odd-keyword-arguments :start
(make-array 3 :initial-value 0) ;; unknown-keyword :initial-value
(make-array 3 :allow-other-keys t :anything t)
(write-line "abc" nil :end 2)
(write-line "abc" nil :ends 2) ;; unknown-keyword :ends
(compile-file "demo" :block-compile t)
(compile-file-pathname "demo" :block-compile t)
(make-instance 'example :custom 1)
(make-hash-table :hash-function #'sxhash)
(directory "*" :implementation-keyword t)

;;;; FUNCTION observes lexical bindings, quoted symbols the global definition.
(flet ((dispatch-job () nil))
  (funcall #'dispatch-job)
  (funcall (function dispatch-job) 1) ;; invalid-arity dispatch-job
  (funcall 'dispatch-job 1 nil :run t)
  (funcall 'dispatch-job)) ;; invalid-arity dispatch-job
(funcall #'cons 1) ;; invalid-arity cons
(funcall (function car) 19) ;; type-mismatch 19
(funcall #'1+ "bad") ;; type-mismatch "bad"
(funcall #'+ 1 (car 42)) ;; type-mismatch 42
(funcall #'format nil "~A") ;; format-arguments ~A
(funcall #'(lambda (x) x)) ;; invalid-arity lambda
(funcall (lambda (&key x) x) :y 1) ;; unknown-keyword :y
(1+ (funcall #'make-string 4)) ;; type-mismatch (funcall #'make-string 4)
(apply #'cons '(1)) ;; invalid-arity cons
(apply #'car (list 42)) ;; type-mismatch 42
(apply #'+ 1 '(2 "bad")) ;; type-mismatch "bad"
(apply '1+ '(abc)) ;; type-mismatch abc
(apply #'find 3 '((1 2 3) :stat 1)) ;; unknown-keyword :stat
(apply #'dispatch-job 1 nil :run (list t :bad nil)) ;; unknown-keyword :bad
(apply #'dispatch-job 1 nil :bad '(1 :allow-other-keys t))
(apply #'dispatch-job 1 nil :bad '(1 :allow-other-keys nil :allow-other-keys t)) ;; unknown-keyword :bad
(apply #'dispatch-job 1 nil :bad (list 1 computed-key t))
(funcall #'dispatch-job 1 nil :bad 1 :allow-other-keys 'true)
(apply #'compile-file "demo" '(:block-compile t))
(apply #'dispatch-job 1 nil :run (quote (t)))
(apply #'car '((car 42)))
(apply #'cons 1 2 nil)
(apply #'cons 1 '()) ;; invalid-arity cons
(apply #'cons 1 trailing)
(apply #'cons (list* 1 trailing))
(apply #'cons `(,x ,y))
(funcall dynamic-operator 1 2)
(macrolet ((dispatch-job (&rest args) (declare (ignore args)) 1))
  (dispatch-job 1 nil :bad t))
(flet ((malformed (x &key ((:broken))) x))
  (malformed 1 :bad t))
'(funcall #'car 1)
'(apply #'cons '(1))
