;;;; Build-only check against both the live guest and the compiler's
;;;; inventory. The renderer never needs the host's FBOUNDP or arglists.
(in-package #:miricl-editor-docs)

(let ((unknown nil) (missing nil) (documented 0) (operators 0))
  (do-external-symbols (name :cl)
    (let ((standard (miricl-compiler::standard-function-name-p name))
          (operator (or (macro-function name) (special-operator-p name)))
          (setter (list 'setf name)))
      (cond (operator
             (unless (assoc name *operator-lists*) (push name missing))
             (incf operators))
            ((or standard (fboundp name))
             (unless (entry name) (push name missing))
             (when (fboundp name) (incf documented))))
      (when (and (or (miricl-compiler::standard-function-name-p setter)
                     (miricl-compiler::standard-function-property name :setf-place)
                     (fboundp setter))
                 (not (entry setter)))
        (push setter missing))))
  (maphash
    (lambda (name entry)
      (unless (or (miricl-compiler::standard-function-name-p name)
                  (and (setter-name-p name)
                       (or (miricl-compiler::standard-function-property (second name) :setf-place)
                           ;; Generalized places with dedicated expanders.
                           (member (second name) '(getf ldb mask-field values)))))
        (push name unknown))
      (when (fboundp name)
        (let ((fn (fdefinition name)))
          (unless (equal (signature fn) (cddr entry))
            (error "Check the signature of ~S." name))))
      (let ((arity (miricl-compiler::standard-function-property name :arity))
            (args (cddr entry)))
        (when arity
          (let ((required (or (position-if (lambda (arg) (member arg '(&optional &rest &key)))
                                           args)
                              (length args)))
                (maximum (unless (or (member '&rest args) (member '&key args))
                           (count-if-not (lambda (x) (eq x '&optional)) args))))
            (unless (equal arity (cons required maximum))
              (error "Check the arity of ~S. Expected ~S, got ~S." name arity args))))))
    *dictionary*)
  (unless (and (null unknown) (null missing) (plusp documented))
    (error "Check the editor dictionary. Missing ~S, unknown ~S, covered ~D."
           missing unknown documented))
  (format t "~&MetaSpec covers ~D live CL functions. Templates cover ~D operators.~%"
          documented operators))
