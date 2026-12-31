;;;; Run in the WASI-targeted build VM. The command can instantiate only
;;;; statically linked modules, so emit its library closures as FASL roots.
(load "/miriel/frontend.wasm")
(in-package #:miriel)

(defun wasi-library-unit (key lexical shorthands form)
  (let* ((*el-current-range* (el-form-range form))
         (expanded (el-macroexpand form nil t)))
    (el-hir-unit nil
      (lambda ()
        (el-hir-call 'wasi-register-library-entry
          (el-hir-constant key) (el-hir-constant lexical) (el-hir-constant shorthands)
          (el-hir-closure nil nil
            (lambda ()
              (let ((*el-library-initializer* miricl-compiler::*hir-function*))
                (el-hir-at-source expanded nil (lambda () (el-lower-expanded expanded nil))))))))
      nil)))

(let ((records (make-array 32 :adjustable t :fill-pointer 0))
      (batch (list nil (make-hash-table) (make-hash-table :test 'eq)))
      (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
      (*el-evaluation-mode* :native) (*el-compiling-library* t)
      (*el-deferred-functions* nil) roots)
  (flet ((file-symbol (name) (miricl-compiler::compiler-primitive 10 1 name)))
    (let ((dump (file-symbol "%FASL-DUMP")))
      (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"
                                     "%FILE-NATIVE" "%FILE-LOAD-ROOTS"))
          (list records (make-hash-table :test 'eq) nil batch (list records))
        (labels ((compile-library (key file source include)
                   (let ((lexical (source-lexical-p source)) (shorthands (el-file-shorthands source)))
                     (flet ((compile-entry (form)
                              (when (or (not include) (funcall include form))
                                (let* ((unit (wasi-library-unit key lexical shorthands form))
                                       (entry (miricl-compiler::queue-native-file-entry batch unit nil nil)))
                                  (unless entry (error "Cannot compile native initializer for ~A" file))
                                  ;; Freeze literals before running macro definitions and
                                  ;; nested loads in this disposable compiler environment.
                                  (push (funcall dump entry) roots)
                                  (funcall
                                   (let ((*el-native-libraries* (make-hash-table :test 'equal)))
                                     (funcall (miricl-compiler::native-initializer-function unit))
                                     (third (gethash key *el-native-libraries*))))))
                              nil))
                       (eval-source source :file file :mode :native :lexical lexical :include #'compile-entry)))))
          (let ((*el-library-compiler* #'compile-library))
            (el-bootstrap-runtime)
            (el-require (el-intern "eieio"))))
        (setq roots (nreverse roots))
        (miricl-compiler::emit-native-file-entries batch roots)
        (with-open-file (out "/miriel/frontend.wasm" :direction :output
                             :element-type '(unsigned-byte 8) :if-exists :append)
          (miricl-compiler::write-indexed-unit out roots (coerce records 'simple-vector)))))))
(in-package #:cl-user)
(values)
