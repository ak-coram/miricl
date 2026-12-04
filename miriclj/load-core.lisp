;;;; Guest build tooling for the Clojure standard library.
(in-package :miriclj)

(defmethod make-load-form ((value named-value) &optional environment)
  (if (eq (named-value-kind value) :keyword)
      `(keyword-value ,(named-value-text value) ,(named-value-separator value))
      (make-load-form-saving-slots value :environment environment)))

(defmethod make-load-form ((value collection) &optional environment)
  (if (eq value *empty-list*)
      '*empty-list*
      (make-load-form-saving-slots value :environment environment)))

(defun compile-core-library (source portable native)
  ;; The file compiler owns these uninterned bootstrap identities. Resolve
  ;; them in this image as the guest compiler-image writer does.
  (flet ((file-symbol (name) (miricl-compiler::compiler-primitive 10 1 name)))
    (let ((records (make-array 32 :adjustable t :fill-pointer 0))
          (dump (file-symbol "%FASL-DUMP"))
          (execute (file-symbol "%EXECUTE-FASL-INITIALIZER"))
          (initializer-for (file-symbol "%FASL-HIR-INITIALIZER"))
          (roots nil))
      (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"))
             (list records (make-hash-table :test 'eq) nil)
        (flet ((emit (initializer)
                 (push (funcall dump initializer) roots)
                 ;; Subsequent forms see namespace changes, declarations and
                 ;; macro definitions exactly as they do during an interactive LOAD.
                 (funcall execute initializer)))
          ;; Lowering normally installs primitive Vars on first name resolution.
          ;; A runtime loading precompiled code goes straight to the Var reads.
          (emit (funcall initializer-for
                  '(progn
                     (maphash (lambda (name function) (declare (ignore function))
                                (core-var name))
                              *core-functions*)
                     (install-var "miriclj.internal" "lazy-sequence" #'lazy-sequence)
                     (install-var "miriclj.internal" "invoke-with-bindings" #'invoke-with-bindings)
                     (install-var "miriclj.internal" "var-has-root?"
                                  (lambda (var) (clj-bool (not (unbound-root-p (clj-var-root (require-var var)))))))
                     (install-var "miriclj.internal" "assertion-failed" #'assertion-failed)
                     (install-var "miriclj.internal" "with-decimal-context" #'with-decimal-context))))
          (with-open-file (stream source)
            (let* ((text (make-string (file-length stream)))
                   (end (read-sequence text stream))
                   (reader (make-source-reader (subseq text 0 end) (file-namestring source))))
              (loop for form = (read-form reader) while form do
                ;; Level 2 retains function names and allows native bundle lowering.
                ;; Interactive submissions retain their level 3 lexical step sites.
                (process-top-level form
                  (lambda (original expanded)
                    (multiple-value-bind (wire declarations) (form-payload original expanded nil)
                      (when declarations
                        (emit (funcall initializer-for
                                `(mapc #'intern-var ',declarations))))
                      (emit (vector :hir wire))))))))
          (funcall (file-symbol "%FASL-WRITE") portable (nreverse roots) records)))))
  (miricl-compiler:compile-native-bundle portable native))
