;;; Generic functions backed by the miricl MOP.  -*- lexical-binding: t; -*-

(defmacro cl-defgeneric (name args &rest definitions)
  "Define generic NAME, with optional methods and a default implementation."
  (let ((doc (and (stringp (car definitions)) (pop definitions)))
        order methods)
    (while (memq (car-safe (car definitions))
                 '(:documentation :argument-precedence-order :method declare))
      (let ((item (pop definitions)))
        (cond
         ((eq (car item) :documentation) (setq doc (cadr item)))
         ((eq (car item) :argument-precedence-order) (setq order (cdr item)))
         ((eq (car item) :method)
          (push (cons 'cl-defmethod (cons name (cdr item))) methods)))))
    `(progn
       (miriel--generic ',name ',args ',doc ',order)
       ,@(nreverse methods)
       ,@(and definitions (list `(cl-defmethod ,name ,args ,@definitions)))
       ',name)))

(defmacro cl-defmethod (name &rest definition)
  "Install a method on NAME.  Dispatch on all required arguments."
  (let* ((qualifier (when (keywordp (car definition)) (pop definition)))
         (args (if definition (pop definition) (error "Missing argument list")))
         (params (mapcar (lambda (item) (if (consp item) (car item) item)) args))
         types)
    (while (and args (not (memq (car args) '(&optional &rest))))
      (let* ((item (pop args))
             (type (if (consp item)
                       (if (= (length item) 2) (cadr item)
                         (error "Invalid method argument %S" item))
                     t)))
        ;; A symbol here names the object itself, as in (eql list).
        (push (if (and (eq (car-safe type) 'eql)
                       (= (length type) 2) (consp (cadr type)))
                  `(list 'eql ,(cadr type))
                (list 'quote type))
              types)))
    `(miriel--method ',name ',qualifier ',params (list ,@(nreverse types))
                     (lambda ,params ,@definition))))

(defalias 'cl-call-next-method #'miriel--call-next-method)
(defalias 'cl-next-method-p #'miriel--next-method-p)
(defalias 'cl-typep #'miriel--typep)
(provide 'cl-generic)
