;;; Core macros and portable extensions for miriel  -*- lexical-binding: t; -*-

(defalias 'string-equal #'string=)
(defalias 'string-lessp #'string<)
(defalias 'string-greaterp #'string>)
(defalias 'any #'member-if)
(defalias 'int-to-string #'number-to-string)
(defalias 'sxhash #'sxhash-equal)

(defun car-less-than-car (a b) (< (car a) (car b)))

(defmacro declare-function (_function _file &rest _args) nil)
(defmacro with-no-warnings (&rest body) (cons 'progn body))
(defmacro with-suppressed-warnings (_warnings &rest body) (cons 'progn body))
(defun macroexp-warn-and-return (_message form &rest _args) form)

(defun make-obsolete (symbol replacement when)
  (put symbol 'byte-obsolete-info (list replacement nil when))
  symbol)
(defun make-obsolete-variable (symbol replacement when &optional access)
  (put symbol 'byte-obsolete-variable (list replacement access when))
  symbol)

(defun miriel--alist-put (key alist value default remove test)
  (let ((pair (assoc key alist (or test #'eq))))
    (cond
     ((and remove (eql value default))
      (cond ((null pair) alist)
            ((eq pair (car alist)) (cdr alist))
            (t (let ((tail alist))
                 (while (not (eq (cadr tail) pair)) (setq tail (cdr tail)))
                 (setcdr tail (cddr tail)))
               alist)))
     (pair (setcdr pair value) alist)
     (t (cons (cons key value) alist)))))

;; Inserting a new association may replace the whole list.  Expand its
;; enclosing place recursively so nested updates preserve the new head.
(defun miriel--update-map (place updater parents)
  (let* ((alist (eq (car place) 'alist-get))
         (container (if alist (caddr place) (cadr place)))
         (key-form (if alist (cadr place) (caddr place)))
         (key (make-symbol "key")) (map (make-symbol "map"))
         (value (make-symbol "value")) (result (make-symbol "result"))
         (args (cdddr place))
         (vars (mapcar (lambda (_) (make-symbol "arg")) args))
         (body
          (miriel--update-place
           container
           (lambda (getter setter)
             (let* ((read (append (if alist (list 'alist-get key map) (list 'map-elt map key)) vars))
                    (write
                     (lambda (v)
                       `(let ((,value ,v))
                          ,(if alist
                               `(let ((,result (miriel--alist-put ,key ,map ,value
                                                                ,(car vars) ,(cadr vars) ,(caddr vars))))
                                  (unless (eq ,map ,result) ,(funcall setter result)))
                             `(condition-case nil (map-put! ,map ,key ,value ,(cadr vars))
                                (map-not-inplace ,(funcall setter `(map-insert ,map ,key ,value)))))
                          ,value))))
               `(let ((,map ,getter) ,@(unless alist (list (list key key-form)))
                      ,@(cl-mapcar #'list vars args))
                  ,(funcall updater read write))))
           (cons place parents))))
    (if alist `(let ((,key ,key-form)) ,body) body)))

;; Expand the place arguments into bindings once.  The updater receives
;; a read form and a setter, so side effects need not be duplicated.
(defun miriel--update-place (place updater &optional parents)
  (when (consp place)
    (when (memq place parents) (signal 'circular-list (list place)))
    (let ((op (car place)) (n (length (cdr place))))
      (unless (cond ((memq op '(caar cadr cdar cddr)) (= n 1))
                    ((memq op '(nth nthcdr elt)) (= n 2))
                    ((memq op '(cl-get cl-getf gethash)) (memq n '(2 3)))
                    ((eq op 'map-elt) (<= 2 n 4))
                    ((eq op 'alist-get) (<= 2 n 5))
                    (t t))
        (signal 'wrong-number-of-arguments (list op n)))))
  (when (eq (car-safe place) 'oref)
    (setq place (list 'slot-value (cadr place) (list 'quote (caddr place)))))
  (when (eq (car-safe place) 'oref-default)
    (setq place (list 'eieio-oref-default (cadr place) (list 'quote (caddr place)))))
  (cond
   ((symbolp place) (funcall updater place (lambda (value) (list 'setq place value))))
   ((memq (car place) '(alist-get map-elt)) (miriel--update-map place updater parents))
   ((eq (car place) 'nthcdr)
    ;; Updating the whole tail replaces its enclosing place.
    (let ((i (make-symbol "index")))
      `(let ((,i ,(cadr place)))
         ,(miriel--update-place
           (caddr place)
           (lambda (get put)
             (funcall updater `(nthcdr ,i ,get)
                      (lambda (v)
                        `(if (<= ,i 0) ,(funcall put v)
                           (setcdr (nthcdr (1- ,i) ,get) ,v)))))
           (cons place parents)))))
   ((eq (car place) 'cl-getf)
    ;; Evaluate place arguments once, but read the current plist on write.
    (let ((key (make-symbol "key")) (default (make-symbol "default"))
          (value (make-symbol "value")))
      (miriel--update-place
       (cadr place)
       (lambda (get put)
         `(let ((,key ,(caddr place)) (,default ,(cadddr place)))
            ,(funcall updater
                      `(cl-getf ,get ,key ,default)
                      (lambda (form)
                        `(let ((,value ,form))
                           ,(funcall put `(cl--set-getf ,get ,key ,value))
                           ,value)))))
       (cons place parents))))
   (t
    (let* ((op (car place))
           (args (cdr place))
           (vars (mapcar (lambda (_) (make-symbol "arg")) args))
           (bindings (cl-mapcar #'list vars args))
           (getter (cons op vars))
           (setter
            (cond
             ((eq op 'car) (lambda (v) (list 'setcar (car vars) v)))
             ((eq op 'cdr) (lambda (v) (list 'setcdr (car vars) v)))
             ((eq op 'caar) (lambda (v) (list 'setcar (list 'car (car vars)) v)))
             ((eq op 'cadr) (lambda (v) (list 'setcar (list 'cdr (car vars)) v)))
             ((eq op 'cdar) (lambda (v) (list 'setcdr (list 'car (car vars)) v)))
             ((eq op 'cddr) (lambda (v) (list 'setcdr (list 'cdr (car vars)) v)))
             ((eq op 'nth) (lambda (v) (list 'setcar (cons 'nthcdr vars) v)))
             ((eq op 'aref) (lambda (v) (append (cons 'aset vars) (list v))))
             ((eq op 'elt)
              (lambda (v)
                (let ((seq (car vars)) (i (cadr vars)))
                  `(if (listp ,seq) (setcar (nthcdr ,i ,seq) ,v) (aset ,seq ,i ,v)))))
             ((eq op 'get) (lambda (v) (append (cons 'put vars) (list v))))
             ((eq op 'cl-get) (lambda (v) (list 'put (car vars) (cadr vars) v)))
             ((eq op 'symbol-plist) (lambda (v) (append (cons 'setplist vars) (list v))))
             ((eq op 'gethash) (lambda (v) (list 'puthash (car vars) v (cadr vars))))
             ((eq op 'symbol-value) (lambda (v) (list 'set (car vars) v)))
             ((eq op 'symbol-function) (lambda (v) (list 'fset (car vars) v)))
             ((eq op 'slot-value) (lambda (v) (append (cons 'eieio-oset vars) (list v))))
             ((eq op 'cl-struct-slot-value)
              (lambda (v) (append (cons 'miriel--struct-set vars) (list v))))
             ((eq op 'eieio-oref-default)
              (lambda (v) (append (cons 'eieio-oset-default vars) (list v))))
             ((and (symbolp op) (get op 'miriel--generic-setter))
              (lambda (v)
                `(funcall (get ',op 'miriel--generic-setter) ,v ,@vars)))
             ((and (symbolp op) (= (length args) 1))
              (lambda (v) (list 'miriel--set-accessor (list 'quote op) (car vars) v)))
             (t (error "Unknown place %S" place)))))
      (list 'let bindings (funcall updater getter setter))))))

(defmacro setf (&rest args)
  "Assign each PLACE its VALUE in order."
  (let (forms)
    (while args
      (unless (cdr args) (error "Missing value in setf"))
      (let ((value (cadr args)))
        (setq forms (cons (miriel--update-place
                           (car args) (lambda (_get put) (funcall put value)))
                          forms)))
      (setq args (cddr args)))
    (cons 'progn (nreverse forms))))

(defmacro incf (place &optional delta)
  (miriel--update-place place
    (lambda (get put) (funcall put (list '+ get (or delta 1))))))

(defmacro decf (place &optional delta)
  (miriel--update-place place
    (lambda (get put) (funcall put (list '- get (or delta 1))))))

(defmacro push (newelt place)
  "Insert NEWELT at the head of the list in PLACE."
  (miriel--update-place place
    (lambda (get put) (funcall put (list 'cons newelt get)))))

(defmacro pop (place)
  "Remove and return the first element in PLACE."
  (miriel--update-place place
    (lambda (get put)
      (let ((tmp (make-symbol "list")))
        `(let ((,tmp ,get))
           (prog1 (car ,tmp) ,(funcall put (list 'cdr tmp))))))))

(defmacro cl-pushnew (x place &rest keys)
  (miriel--update-place place
    (lambda (get put) (funcall put `(cl-adjoin ,x ,get ,@keys)))))

(defmacro cl-multiple-value-bind (vars value &rest body)
  (let ((values (make-symbol "values")) (i 0))
    `(let ((,values ,value))
       (let ,(mapcar (lambda (var) (prog1 (list var (list 'nth i values))
                                     (setq i (1+ i))))
                     vars)
         ,@body))))

(defmacro cl-check-type (place type &optional _string)
  (let ((pred (intern (concat (symbol-name type) "p"))))
    `(unless (,pred ,place) (signal 'wrong-type-argument (list ',pred ,place)))))

(defmacro cl-psetq (&rest forms)
  (let (bindings sets)
    (while forms
      (unless (cdr forms) (error "Missing value in cl-psetq"))
      (let ((temp (make-symbol "value")))
        (push (list temp (cadr forms)) bindings)
        (push (list 'setq (car forms) temp) sets))
      (setq forms (cddr forms)))
    `(let ,(nreverse bindings) ,@(nreverse sets) nil)))

(defmacro cl-callf (function place &rest args)
  (miriel--update-place place
    (lambda (get put) (funcall put (cons function (cons get args))))))

(provide 'cl-lib)
(provide 'miriel)
