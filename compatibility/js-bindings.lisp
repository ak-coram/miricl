;;;; Optional package generator. The expanded file uses only CL and JS, so
;;;; loading the resulting application FASL does not require ASDF.
(in-package #:miricl-js)

(defun %kebab-name (key)
  (with-output-to-string (out)
    (loop for index from 0 below (length key)
          for char = (char key index)
          for previous = (and (plusp index) (char key (1- index)))
          do (when (and previous (upper-case-p char)
                        (or (lower-case-p previous) (digit-char-p previous)
                            (and (upper-case-p previous) (< (1+ index) (length key))
                                 (lower-case-p (char key (1+ index))))))
               (write-char #\- out))
             (write-char (if (char= char #\_) #\- (char-upcase char)) out))))

(defun %module-bindings (module naming rename on-collision system)
  (unless (member naming '(:kebab :exact))
    (error "Expected :KEBAB or :EXACT for :NAMING."))
  (unless (member on-collision '(:error :skip))
    (error "Expected :ERROR or :SKIP for :ON-COLLISION."))
  (let ((keys (exports module :system system)) (bindings nil))
    (unless (and (listp rename) (list-length rename)
                 (every (lambda (pair)
                          (and (consp pair) (consp (cdr pair)) (null (cddr pair))
                               (member (first pair) keys :test #'equal)
                               (stringp (second pair)))) rename))
      (error "Expected (export-name symbol-name) strings in :RENAME for ~S." module))
    (loop for tail on rename
          when (assoc (caar tail) (cdr tail) :test #'equal)
            do (error "Duplicate export ~S in :RENAME for ~S." (caar tail) module))
    (dolist (key keys)
      (let* ((name (or (second (assoc key rename :test #'equal))
                       (if (eq naming :exact) key (%kebab-name key))))
             (duplicate (assoc name bindings :test #'equal)))
        (cond ((null duplicate) (push (list name key) bindings))
              ((eq on-collision :error)
               (error "~S exports ~S and ~S both map to ~S. Use :RENAME."
                      module (second duplicate) key name)))))
    (nreverse bindings)))

(defmacro define-module (module &key package (naming :kebab) rename (on-collision :error)
                                     (system *default-system*))
  "Export live symbol macros and detached call wrappers in a dedicated package."
  (check-type module string)
  (setq system (%system-name system))
  (let ((name (if package (string package) (string-upcase module)))
        (bindings (%module-bindings module naming rename on-collision system)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       ;; A compiled file can meet a different namespace on load. Validate
       ;; every export before creating a package or interning any symbols.
       (let* ((bindings
                (mapcar (lambda (pair)
                          (let ((key (second pair)))
                            (list (first pair) key
                                  (or (describe-export ,module key :system ,system)
                                      (error "Missing JavaScript export ~S in ~S." key ,module)))))
                        ',bindings))
              (target (or (find-package ,name) (make-package ,name :use nil))))
         ;; Check all conflicts first and allow repeated loads of the same
         ;; mapping. Never overwrite an unrelated package's definitions.
         (when (member target (list (find-package "COMMON-LISP") (find-package "KEYWORD")
                                    (find-package "MIRICL-JS") (find-package "MIRICL-JS-FFI")))
           (error "JavaScript bindings require a separate package, not ~S." ,name))
         (dolist (pair bindings)
           (multiple-value-bind (symbol status) (find-symbol (first pair) target)
             (when (and status
                        (or (not (eq (symbol-package symbol) target))
                            (not (equal (get symbol 'module-export) (list ,module (second pair) ,system)))))
               (error "JavaScript binding conflicts with ~S in ~S." symbol ,name))))
         (dolist (pair bindings)
           (let* ((key (second pair))
                  (symbol (intern (first pair) target))
                  (info (third pair)))
             (export symbol target)
             (setf (get symbol 'module-export) (list ,module key ,system))
             (eval (list 'define-symbol-macro symbol (list 'module-export ,module key :system ,system)))
             ;; Even an accessor of unknown kind can return a function. Do
             ;; not read it until a live value or call has been requested.
             (setf (symbol-function symbol)
                   (lambda (&rest arguments)
                     (apply #'call (module-export ,module key :system ,system) arguments)))
             (let ((text (format nil "JavaScript export ~A.~A~@[ ~A~]~@[~%~A~]~@[~%~A~]"
                                 ,module key (getf info :signature)
                                 (getf info :documentation) (getf info :source))))
               (setf (documentation symbol 'function) text
                     (documentation symbol 'variable) text))))
         (values)))))

(export 'define-module)
