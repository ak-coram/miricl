;;;; Compile ordered Clojure sources with the MIRICL file compiler.
(in-package :miriclj)

(defmethod make-load-form ((value clj-var) &optional environment)
  (declare (ignore environment))
  `(var-at ,(clj-var-qualified-name value)))

(defmethod make-load-form ((value named-value) &optional environment)
  (if (eq (named-value-kind value) :keyword)
      `(keyword-value ,(named-value-text value) ,(named-value-separator value))
      (make-load-form-saving-slots value :environment environment)))

(defmethod make-load-form ((value collection) &optional environment)
  (if (eq value *empty-list*)
      '*empty-list*
      (make-load-form-saving-slots value :environment environment)))

(defmethod make-load-form ((value vector-tree) &optional environment)
  (make-load-form-saving-slots value :environment environment))

(defun compile-library (sources portable &key native (direct-linking :core))
  "Compile SOURCES in order into a portable FASL and optionally a native FASL.
Top-level forms execute in the build image. DIRECT-LINKING accepts :CORE, T or NIL."
  (unless (member direct-linking '(:core t nil))
    (error "Expected :CORE, T or NIL for :DIRECT-LINKING."))
  (unless (and (or (stringp portable) (pathnamep portable))
               (or (null native) (stringp native) (pathnamep native)))
    (error "Expected a pathname for each Clojure library output."))
  (unless (listp sources) (setf sources (list sources)))
  (unless (and (plusp (miricl-compiler::compiler-list-length sources "Clojure source files"))
               (every (lambda (path) (or (stringp path) (pathnamep path))) sources))
    (error "Expected one or more Clojure source pathnames."))
  ;; The file compiler owns these uninterned bootstrap identities. Resolve
  ;; them in this image as the guest compiler-image writer does.
  (flet ((file-symbol (name) (miricl-compiler::compiler-primitive 10 1 name)))
    (let ((records (make-array 32 :adjustable t :fill-pointer 0))
          (dump (file-symbol "%FASL-DUMP"))
          (execute (file-symbol "%EXECUTE-FASL-INITIALIZER"))
          (initializer-for (file-symbol "%FASL-HIR-INITIALIZER"))
          (*default-direct-linking* direct-linking)
          (*library-direct-links* (make-hash-table :test 'eq))
          ;; Each top-level form lowers separately. Intern equal source
          ;; descriptions across the whole library, just as COMPILE-FILE does.
          (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
          (roots nil))
      (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"))
             (list records (make-hash-table :test 'eq) nil)
        (labels ((emit (initializer &optional serialized)
                 (push (funcall dump (or serialized initializer)) roots)
                 ;; Subsequent forms see namespace changes, declarations and
                 ;; macro definitions exactly as they do during an interactive LOAD.
                 (funcall execute initializer))
                 (compile-source-form (original expanded)
                   (let ((debug (effective-debug-region original)))
                     (multiple-value-bind (wire declarations) (form-payload original expanded debug)
                       (when declarations
                         (emit (funcall initializer-for `(mapc #'intern-var ',declarations))))
                       ;; Execute while this reader is live. Strip one-shot
                       ;; sites and request tokens from every serialized
                       ;; unit, including the packaged core.
                       (let ((*diagnostic-phase* :execution))
                         (emit (vector :hir wire)
                               (vector :hir (miricl-compiler::strip-transient-locations wire))))))))
          ;; Lowering normally installs primitive Vars on first name resolution.
          ;; A runtime loading precompiled code goes straight to the Var reads.
          (when *building-core-library*
            (emit (funcall initializer-for
                    '(progn
                     (maphash (lambda (name function)
                                (core-var name)
                                (register-core-link (symbol-key (qualified-name "clojure.core" name)) function))
                              *core-functions*)
                     (install-var "miriclj.internal" "lazy-sequence" #'lazy-sequence)
                     (install-var "miriclj.internal" "mapped-chunk" #'mapped-chunk)
                     (install-var "miriclj.internal" "invoke-with-bindings" #'invoke-with-bindings)
                     (install-var "miriclj.internal" "var-has-root?"
                                  (lambda (var) (clj-bool (not (unbound-root-p (clj-var-root (require-var var)))))))
                     (install-var "miriclj.internal" "assertion-failed" #'assertion-failed)
                     (install-var "miriclj.internal" "with-decimal-context" #'with-decimal-context)))))
          (unless *building-core-library*
            (let ((bundle (probe-file "deps/@entries-modules.js.gz")))
              (when bundle (emit (miricl-bundle::resource-initializer "deps/@entries-modules.js.gz" bundle t)))))
          (dolist (source sources)
            (let ((reader (make-source-reader "" (namestring source)))
                  (*debug-region* :namespace) (*native-disassembly* :namespace))
              (with-clojure-diagnostics (reader :compile-file)
                (let ((*diagnostic-phase* :read-source))
                  (with-open-file (stream source)
                    (let ((text (make-string (file-length stream))))
                      (setf (source-reader-text reader) (subseq text 0 (read-sequence text stream))))))
                (loop for form = (read-form reader) while form do
                  (process-top-level form #'compile-source-form)))))
          (miricl-compiler::write-compact-file portable (nreverse roots) (coerce records 'simple-vector))))))
  (values (pathname portable) (when native (miricl-compiler:compile-native-bundle portable native))))

(export 'compile-library)
