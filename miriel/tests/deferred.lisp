;;;; Deferred definitions compiled by the image builder.
(in-package #:miriel)

;; Check the restored frontend before defining any new functions. A
;; native Elisp result alone cannot show whether its compiler is native.
(dolist (name '(submit eval-source el-lower-call el-value el-function el-string-match))
  (let ((fn (symbol-function name)))
    (unless (and (miricl-compiler::compiler-primitive 26 fn)
                 (null (miricl-compiler::compiler-primitive 44 fn)))
      (error "Expected native Wasm code without retained HIR for ~A" name))))

;; The build queue is LIFO. Expanding one body calls an earlier prepared
;; wrapper, pushes a new definition via eval, then reaches a malformed macro
;; after another successful expansion. Retry must not replay that expansion.
(eval-source
 "(setq deferred-test-count 0 deferred-test-blocked t)
  (defmacro deferred-test-number () (setq deferred-test-count (1+ deferred-test-count)) deferred-test-count)
  (defmacro deferred-test-kick ()
    (eval '(defun deferred-test-pushed () 37) t)
    (deferred-test-staged))
  (defmacro deferred-test-break () (if deferred-test-blocked '(if) 33))
  (defmacro deferred-test-loop () (if deferred-test-blocked (deferred-test-recursive) 42))"
 :mode :native :lexical t)
(let ((*el-evaluation-mode* :hir) (*el-deferred-functions* (list nil)))
  (eval-source
   "(defun deferred-test-retry () (deferred-test-break))
    (defun deferred-test-prepared () (deferred-test-number))
    (defun deferred-test-trigger () (deferred-test-kick))
    (defun deferred-test-staged () (deferred-test-number))"
   :mode :native :file "batch.el" :lexical t)
  (assert (null (el-compiled-body (el-function (el-intern "deferred-test-staged")))))
  (assert (handler-case (progn (el-finish-definitions) nil)
            (elisp-error (c) (eq (el-error-symbol c) (el-intern "wrong-number-of-arguments")))))
  (assert (= 2 (el-value (el-intern "deferred-test-count"))))
  (el-set (el-intern "deferred-test-blocked") nil)
  (el-finish-definitions)
  (dolist (name '("deferred-test-pushed" "deferred-test-staged" "deferred-test-trigger" "deferred-test-prepared" "deferred-test-retry"))
    (let ((body (el-compiled-body (el-function (el-intern name)))))
      (assert (and body (miricl-compiler::compiler-primitive 26 body)
                   (not (miricl-compiler::compiler-primitive 44 body))))))
  (assert (equal '(1 1 2 33 37 2)
                 (eval-source "(list (deferred-test-staged) (deferred-test-trigger) (deferred-test-prepared)
                                    (deferred-test-retry) (deferred-test-pushed) deferred-test-count)")))
  (el-set (el-intern "deferred-test-blocked") t)
  (eval-source "(defun deferred-test-recursive () (deferred-test-loop))" :mode :native :file "cycle.el")
  (assert (handler-case (progn (el-finish-definitions) nil)
            (elisp-error (c) (eq (el-error-symbol c) (el-intern "error")))))
  (el-set (el-intern "deferred-test-blocked") nil)
  (el-finish-definitions)
  (assert (= 42 (el-funcall (el-intern "deferred-test-recursive")))))

;; Distinct factories with similar code must retain separate literal pools.
;; Saved function objects and symbolic aliases diverge on a redefinition.
(let ((*el-deferred-functions* (list nil)))
  (eval-source
   "(defun deferred-test-dynamic (deferred-test-x)
      (let ((fn (lambda () deferred-test-x))) (let ((deferred-test-x 19)) (funcall fn))))
    (defun deferred-test-read () deferred-test-special)"
   :mode :native :file "dynamic.el")
  (eval-source "(defun deferred-test-hir (n) (1+ n))" :mode :hir :file "other.el")
  (eval-source
   ";;; -*- lexical-binding: t; -*-
    (defvar deferred-test-special 7)
    (fset 'deferred-test-op (symbol-function 'if))
    (fset 'deferred-test-op-alias 'deferred-test-op)
    (defmacro deferred-test-choose (&rest forms)
      (cons (symbol-function 'deferred-test-op) forms))
    (defun deferred-test-choice (flag)
      (list (deferred-test-choose flag 41 42)
            (deferred-test-op-alias flag 43 44)))
    (defun deferred-test-first (x &optional y &rest z) (list 1 x y z))
    (fset 'deferred-test-frozen (symbol-function 'deferred-test-first))
    (fset 'deferred-test-live 'deferred-test-first)
    (defun deferred-test-first (x &optional y &rest z) (list 2 x y z))
    (setq deferred-test-saved (symbol-function 'deferred-test-first))
    (defun deferred-test-third (x &optional y &rest z) (list 3 x y z))
    (defun deferred-test-caller (x) (deferred-test-first x))
    (defun deferred-test-pair (deferred-test-x)
      (let ((deferred-test-special 18))
        (list (deferred-test-read) (lambda (n) (setq deferred-test-x (+ deferred-test-x n))) (lambda () deferred-test-x))))
    (setq deferred-test-anon #'(lambda (x) (list 4 x)))
    (defun deferred-test-early (x) (1+ x))
    (deferred-test-early 4)"
   :mode :native :file "lexical.el")
  (assert (el-compiled-body (el-function (el-intern "deferred-test-early"))))
  (assert (null (el-compiled-body (el-function (el-intern "deferred-test-frozen")))))
  (el-finish-definitions)
  (let* ((fn (el-function (el-intern "deferred-test-hir")))
         (body (el-compiled-body fn)))
    (assert (not (el-funcall (el-intern "native-comp-function-p") fn)))
    (assert (and body (miricl-compiler::compiler-primitive 44 body))))
  (assert (eq (el-value (el-intern "deferred-test-saved")) (el-function (el-intern "deferred-test-first"))))
  (assert (equal '(2 5 nil nil) (el-funcall (el-intern "deferred-test-caller") 5))))
(assert (equal '(18 12 12 19 7 6)
               (eval-source
                "(setq deferred-test-cells (deferred-test-pair 10))
                 (fset 'deferred-test-first (symbol-function 'deferred-test-third))
                 (list (car deferred-test-cells) (funcall (nth 1 deferred-test-cells) 2)
                       (funcall (nth 2 deferred-test-cells)) (deferred-test-dynamic 10) deferred-test-special (deferred-test-hir 5))")))

;; The outer operator is resolved before its deferred operand. A missing
;; operator leaves nothing queued and a replacement affects the next call.
(dolist (lexical '(nil t))
  (let ((*el-compiling-library* t) (*el-deferred-functions* (list nil))
        (source "(deferred-test-outer (deferred-test-inner #'(lambda () 42)) 7)"))
    (flet ((run (text) (eval-source text :mode :native :file "calls.el" :lexical lexical)))
      (run "(fmakunbound 'deferred-test-outer)
            (defun deferred-test-inner (fn) (fset 'deferred-test-outer #'cons) fn)
            (setq deferred-test-expansions 0)
            (defmacro deferred-test-once ()
              (setq deferred-test-expansions (1+ deferred-test-expansions))
              '(function (lambda () 42)))")
      (el-finish-definitions)
      (let ((missing "(list (deferred-test-outer #'(lambda () 42)))") report)
        (assert (handler-case
                    (handler-bind ((elisp-error
                                     (lambda (c)
                                       (setq report (miricl-debugger:condition-diagnostic c :provisional t)))))
                      (run missing) nil)
                  (elisp-error (c) (eq (el-error-symbol c) (el-intern "void-function")))))
        (assert (loop for frame in (getf report :frames) for site = (getf frame :site)
                      thereis (and (eq (getf site :language) :elisp) (equal (getf site :source) "calls.el")
                                   (= (getf site :start) (search "(deferred-test-outer" missing))
                                   (= (getf site :end) (1- (length missing)))))))
      (assert (null (car *el-deferred-functions*)))
      (run "(fset 'deferred-test-outer #'list)")
      (let* ((first (run source)) (next (run source))
             ;; A second computed operand needs ordinary compilation.
             (pair (run "(list (deferred-test-once) (1+ 26))")))
        (assert (and (equal '(7) (cdr first)) (eql 7 (cdr next))
                     (equal '(27) (cdr pair)) (= 1 (el-value (el-intern "deferred-test-expansions")))))
        (el-finish-definitions)
        (let ((*el-allow-compilation* nil))
          (dolist (fn (list (car first) (car next) (car pair)))
            (assert (and (el-native-entry-p (el-compiled-body fn)) (= 42 (el-funcall fn))))))))))

;; Save both a deferred command and a command with a captured binding.
;; The first interactive call happens only after restoring the image.
(let ((*el-compiling-library* t) (*el-deferred-functions* (list nil)))
  (eval-source
   "(defun deferred-test-read-arg () deferred-test-arg)
    (defun deferred-test-dynamic-command (n)
      (interactive (list (let ((deferred-test-arg (1+ deferred-test-arg)))
                           (deferred-test-read-arg))))
      n)"
   :mode :native :file "dynamic-command.el")
  (eval-source
   "(let ((deferred-test-arg 10))
      (defun deferred-test-lexical-command (n)
        (interactive (list (setq deferred-test-arg (1+ deferred-test-arg))))
        (list n deferred-test-arg)))"
   :mode :native :file "lexical-command.el" :lexical t)
  (let ((fn (el-function (el-intern "deferred-test-dynamic-command")))
        (capturing (el-function (el-intern "deferred-test-lexical-command")))
        (native (el-intern "native-comp-function-p")))
    ;; Observing a pending body must not force its compilation.
    (assert (not (el-funcall native fn)))
    (assert (not (el-compiled-body fn)))
    (el-finish-definitions)
    (assert (el-funcall native fn))
    (assert (equal (el-funcall (el-intern "subr-arity") fn) '(1 . 1)))
    (assert (el-funcall native capturing))
    (assert (el-funcall (el-intern "closurep") capturing))
    (assert (el-closure-ref capturing 1))))

;; An edited body supplied to make-interpreted-closure is new input.
;; Even a structurally equal replacement for a quoted object must retain
;; its own identity. The unedited site still accepts new slot pairs.
(let* ((*el-evaluation-mode* :native)
       (fn (let ((*el-compiling-library* t))
             (eval-source
              "(let ((shared 1))
                 (let ((slot 2))
                   (lambda (n) (:documentation 'prototype)
                     (list (setq slot (+ slot n)) (setq shared (1+ shared)) '(value)))))"
              :mode :native :lexical t)))
       (args (el-closure-ref fn 0)) (body (el-closure-ref fn 1)) (env (el-closure-ref fn 2))
       (cells (acons (caar env) 40 (cdr env)))
       (quote-form (fourth (first body))) (old (second quote-form)) (new (copy-list old)))
  (flet ((make-copy (env)
           (el-funcall (el-intern "make-interpreted-closure") args body env)))
    (unwind-protect
         (progn
           (setf (second quote-form) new)
           (assert (eq new (third (el-funcall (make-copy cells) 0)))))
      (setf (second quote-form) old))
    (let ((*el-allow-compilation* nil))
      (assert (handler-case (progn (make-copy (cons 0 (cdr cells))) nil)
                (elisp-error (c) (eq (el-error-symbol c) (el-intern "wrong-type-argument")))))
      (let ((cycle (list (car cells))))
        (setf (cdr cycle) cycle)
        (assert (handler-case (progn (make-copy cycle) nil)
                  (elisp-error (c) (eq (el-error-symbol c) (el-intern "circular-list"))))))
      (let ((copy (make-copy cells)))
        (assert (equal (list 42 3 old) (el-funcall copy 2)))
        (assert (equal (list 4 4 old) (el-funcall fn 2)))
        (assert (= 42 (cdar cells)))
        (assert (handler-case (progn (el-funcall copy) nil)
                  (elisp-error (c) (eq (el-error-symbol c) (el-intern "wrong-number-of-arguments")))))
        (assert (eq old (third (el-funcall copy 0))))))))

;; Reject a retained form made circular after it was read, then retry.
(let* ((*el-evaluation-mode* :native)
       (*el-deferred-functions* (list nil))
       ;; Use an ordinary eval datum and retain its original body spine.
       (body (list 42))
       (expr (list (el-intern "function") (list* (el-intern "lambda") nil body)))
       (fn (eval-form expr t)))
  (assert (null (el-compiled-body fn)))
  (assert (eq body (getf (el-lambda-info fn) :body)))
  (unwind-protect
       (progn
         (setf (cdr body) body)
         (assert (handler-case (progn (el-finish-definitions) nil)
                   (elisp-error (c) (eq (el-error-symbol c) (el-intern "circular-list"))))))
    (setf (cdr body) nil))
  (el-finish-definitions)
  (assert (= 42 (el-funcall fn))))

;; The macro loads a real nested .el through the existing library adapter.
;; Its fresh definitions must stay on the queue ahead of the older tail.
(let* ((*el-evaluation-mode* :native)
       (*el-deferred-functions* (list nil))
       (*el-library-root* "/deferred/")
       (*el-native-libraries* nil)
       (*el-library-files* (make-hash-table :test 'equal))
       (*el-library-reader*
         (lambda (path)
           (assert (equal path "/deferred/lib.el"))
           ";;; -*- lexical-binding: t; -*-
            (defun deferred-test-nested () (deferred-test-observe 2))
            (provide 'deferred-test-lib)")))
  (setf (gethash "/deferred/lib.el" *el-library-files*) :external)
  (eval-source
   "(setq deferred-test-order nil)
    (defmacro deferred-test-observe (n) (setq deferred-test-order (cons n deferred-test-order)) n)
    (defmacro deferred-test-load () (require 'deferred-test-lib \"/deferred/lib.el\") 0)
    (defun deferred-test-last () (deferred-test-observe 3))
    (defun deferred-test-middle () (deferred-test-load))
    (defun deferred-test-before () (deferred-test-observe 1))"
   :mode :native :file "nested.el" :lexical t)
  (el-finish-definitions)
  (assert (equal '(3 2 1) (el-value (el-intern "deferred-test-order"))))
  (assert (= 2 (el-funcall (el-intern "deferred-test-nested")))))
(in-package #:cl-user)
(values)
