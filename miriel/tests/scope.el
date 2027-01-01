;;; Deliberately omit the binding declaration to test the file default.
;; A declaration in a call argument reaches later bindings in this scope.
;; Skipped forms and earlier lexical scopes must not affect those bindings.
(let ((dynamic (not lexical-binding)))
  (if nil (progn (defvar miriel-scope-local nil)))
  (or t (progn (defvar miriel-scope-local)))
  (let ((miriel-scope-local 'before))
    (unless (eq dynamic (boundp 'miriel-scope-local))
      (error "Skipped declaration affected a binding")))
  (ignore (progn (defvar miriel-scope-local) t))
  (let ((miriel-scope-local 'inside))
    (unless (and (not (special-variable-p 'miriel-scope-local))
                 (eq (symbol-value 'miriel-scope-local) 'inside))
      (error "PROGN lost a local declaration"))))
(let ((miriel-scope-local 'after))
  (unless (eq (not lexical-binding) (boundp 'miriel-scope-local))
    (error "Local declaration escaped its scope")))

(defmacro miriel-scope-dialect () (list 'quote lexical-binding))
(let ((form '(list (miriel-scope-dialect) lexical-binding
                   (macroexpand '(miriel-scope-dialect))))
      (ambient (list lexical-binding (list 'quote lexical-binding))))
  (unless (and (equal (eval form nil) (cons nil ambient))
               (equal (eval form t) (cons t ambient))
               (equal (eval form '((unused . 1))) (cons t ambient)))
    (error "EVAL exposed the wrong dialect during or after macro expansion")))

(let ((miriel-test-x 10))
  (let ((bump (lambda () (setq miriel-test-x (1+ miriel-test-x)))))
    (list (let ((miriel-test-x 20)) (funcall bump)) miriel-test-x)))
