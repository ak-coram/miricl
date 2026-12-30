;;;; Compile ordered Clojure sources with the MIRICL file compiler.
(in-package :miriclj)

(defvar *required-declarations* nil)

(defmethod make-load-form ((value clj-var) &optional environment)
  (declare (ignore environment))
  ;; A bundled dependency can be skipped entirely. Reconstruct the
  ;; shared Var identity without publishing its name until REQUIRE.
  (let ((pending (and *required-declarations* (gethash value *required-declarations*))))
    `(,(if pending 'prepare-var 'var-at) ,(clj-var-qualified-name value))))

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

(defmethod make-load-form ((value source-batch) &optional environment)
  (declare (ignore value environment))
  '(make-source-batch))

(defun compile-library (sources portable &key native (direct-linking :core)
                                          &aux (*required-declarations* (make-hash-table :test 'eq)))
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
          (batch (make-source-batch :building t))
          (*library-direct-links* (make-hash-table :test 'eq))
          ;; Each top-level form lowers separately. Intern equal source
          ;; descriptions across the whole library, just as COMPILE-FILE does.
          (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
          (roots nil) (incomplete-file nil))
      (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"))
             (list records (make-hash-table :test 'eq) nil)
        (labels ((emit (initializer &optional (record (funcall dump initializer)))
                   ;; Freeze before running top-level code. The enclosing
                   ;; form may catch an error from a dependency initializer.
                   ;; In that case the throwing form must also be replayed.
                   (unwind-protect (funcall execute initializer)
                     (push record roots)))
                 (compile-source (file &optional text)
                   (let ((reader (make-source-reader (or text "") file))
                         (required (and text (first *loading-namespaces*)))
                         (replayable nil)
                         (*debug-region* :namespace) (*native-disassembly* :namespace))
                     (with-clojure-diagnostics (reader :compile-file)
                       (unless text
                         (let ((*diagnostic-phase* :read-source))
                           (setf (source-reader-text reader)
                                 (or (clojure-source-text file) (raise-clj :io "Cannot read ~A" file)))))
                       (flet ((submit (original expanded)
                                (multiple-value-bind (initializer record)
                                    (prepare-source-form original expanded (unless *building-core-library* file) required)
                                  (let ((*diagnostic-phase* :execution))
                                    (setf replayable t)
                                    (emit initializer record)
                                    (setf replayable nil)))))
                         ;; An error caught by the caller can be replayed only
                         ;; if it came from an executable form. A reader or
                         ;; lowering error would leave a successful prefix.
                         (unwind-protect
                              (loop for form = (read-form reader) while form
                                    do (process-top-level form #'submit)
                                    finally (setf replayable t))
                           (when (and required (not replayable) (not incomplete-file))
                             (setf incomplete-file file)))))))
                 (compile-required (text file)
                   ;; REQUIRE skips a dependency already present in the
                   ;; receiving image. Keep its direct links private so that
                   ;; callers outside the file always use the installed Vars.
                   (let ((*library-direct-links* (make-hash-table :test 'eq)))
                     (call-with-source-bindings file *current-namespace*
                       (lambda () (compile-source file text)))))
                 (prepare-source-form (original expanded file required)
                   (let ((debug (effective-debug-region original)))
                     (multiple-value-bind (wire declarations) (form-payload original expanded debug nil file required batch)
                       (when declarations
                         (emit
                          (funcall initializer-for
                            (if required
                                (let ((vars (mapcar #'intern-var declarations)))
                                  (dolist (var vars) (setf (gethash var *required-declarations*) t))
                                  `(execute-source-initializer ',batch ,file ,required
                                     (lambda () (mapc #'declare-required-var ',vars))))
                                `(mapc #'intern-var ',declarations)))))
                       ;; Execute while this reader is live. Strip one-shot
                       ;; sites and request tokens from every serialized
                       ;; unit, including the packaged core.
                       (values (vector :hir wire)
                               (funcall dump (vector :hir (miricl-compiler::strip-transient-locations wire))))))))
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
                     (install-var "miriclj.internal" "chunk-items" #'chunk-items)
                     (install-var "miriclj.internal" "chunk-tail" #'chunk-tail)
                     (install-var "miriclj.internal" "chunk-sequence" #'chunk-sequence)
                     (install-var "miriclj.internal" "sorted-slice" #'sorted-slice)
                     (install-var "miriclj.internal" "collection-hash" #'collection-hash)
                     (install-var "miriclj.internal" "mix-collection-hash" #'mix-collection-hash)
                     (install-var "miriclj.internal" "invoke-with-bindings" #'invoke-with-bindings)
                     (install-var "miriclj.internal" "local-var" (lambda () (new-var "unnamed" t)))
                     (install-var "miriclj.internal" "var-has-root?"
                                  (lambda (var) (clj-bool (not (unbound-root-p (clj-var-root (require-var var)))))))
                     (install-var "miriclj.internal" "assertion-failed" #'assertion-failed)
                     (install-var "miriclj.internal" "with-decimal-context" #'with-decimal-context)))))
          (unless *building-core-library*
            (let* ((target (miricl:build-target))
                   (path (if (eq target :portable) "deps/@entries-modules.js.gz"
                             (format nil "deps/@entries~~~{~A~^+~}-modules.js.gz"
                                     (mapcar #'string-downcase (if (listp target) target (list target))))))
                   (bundle (probe-file path)))
              (when bundle (emit (miricl-bundle::resource-initializer path bundle t)))))
          (let ((*compile-required-source* #'compile-required))
            (dolist (source sources)
              (let ((file (namestring source)))
                (if *building-core-library*
                    (compile-source file)
                    (call-with-source-bindings file nil (lambda () (compile-source file)))))))
          (when incomplete-file
            (raise-clj :compile "Cannot bundle ~A after a caught dependency read or compilation error" incomplete-file))
          (miricl-compiler::write-compact-file portable (nreverse roots) (coerce records 'simple-vector))))))
  (values (pathname portable) (when native (miricl-compiler:compile-native-bundle portable native))))

(export 'compile-library)
