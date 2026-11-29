(progn

(defvar *custom-hash-external-input*)
(defvar *custom-hash-external-result*)

(let ()
  (setf *custom-hash-external-input*
        (funcall (miricl-compiler:compile-hir
                  '(lambda ()
                     (let* ((table nil)
                            (predicate (lambda (left right)
                                         (cond ((eq left :self) (eq right table))
                                               ((eq right :self) (eq left table))
                                               (t (eql left right)))))
                            (hash (lambda (key)
                                    (if (or (eq key table) (eq key :self)) 0 key))))
                       (miricl-core:define-hash-table-test 'custom-fasl-name predicate hash)
                       (setf table (make-hash-table :test 'custom-fasl-name))
                       (setf (gethash table table) :captured
                             (gethash 12 table) predicate)
                       (vector predicate hash table #'identity))))))
  (let* ((output "/hash-custom-fasl-test.wasm")
         (file (compile-file "/hash-custom-fasl-input.lisp" :output-file output)))
    (miricl-core:define-hash-table-test 'custom-fasl-name 'eql 'identity)
    (unwind-protect
        (progn
          (load file)
          (destructuring-bind (restored-test restored-hash restored-table identity)
              (coerce *custom-hash-external-result* 'list)
            (assert (eq (hash-table-test restored-table) 'custom-fasl-name))
            (assert (eq (gethash :self restored-table) :captured))
            (assert (eq (gethash 12 restored-table) restored-test))
            (assert (eql (funcall restored-hash :self) 0))
            (assert (funcall restored-test :self restored-table))
            (assert (eq identity #'identity))))
      (delete-file file))))

:hash-custom-fasl-ok)
