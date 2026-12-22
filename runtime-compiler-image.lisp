;;;; Build the compiler with itself, then link its code into the runtime.
(in-package #:miricl)

(defun passive-compiler-image-p (records)
  (every (lambda (record) (<= 0 (first record) 6)) records))

(defun compiler-image-bank-symbol (name bank)
  ;; Check every raw slot before filtering. Even two occurrences of the same
  ;; host symbol can allocate distinct uninterned symbols in the guest.
  (when (= 1 (count name bank :test #'string= :key #'symbol-name))
    (find name bank :test #'string= :key #'symbol-name)))

(defun compiler-image-private-seed (name namespace imports)
  (let* ((bank (case namespace (1 *clos-library-symbols*) (2 *loop-library-symbols*)))
         (symbol (compiler-image-bank-symbol name bank)))
    ;; The producing bootstrap saw an uninterned symbol. Restrict reuse to
    ;; implementation symbols outside package preambles and the JS libraries'
    ;; explicit imports. The quoted seed must also encode the requested bank
    ;; in RUNTIME-LIBRARY-BYTES, which routes shared references through LOOP.
    (and symbol (eq (symbol-package symbol) (find-package :miricl))
         (loop for imported being the hash-values of imports never (member symbol imported))
         (not (member symbol *runtime-symbols*))
         (= namespace (if (member symbol *shared-loop-symbols*) 2 1))
         symbol)))

(defun compiler-image-symbol-seeds (records imports)
  ;; Active records can change package contents during reconstruction. For
  ;; passive graphs reuse only the exact symbols installed before the factory.
  (when (passive-compiler-image-p records)
    (let ((symbols (make-hash-table :test 'equal)))
      (flet ((record (package symbol)
               (setf (gethash (cons package (symbol-name symbol)) symbols) symbol)))
        ;; RUNTIME-BOOTSTRAP installs every standard CL symbol. Other public
        ;; entries can have different host and target home packages.
        (dolist (symbol *standard-common-lisp-symbols*) (record "COMMON-LISP" symbol))
        (dolist (symbol *runtime-symbols*)
          (when (keywordp symbol) (record "KEYWORD" symbol)))
        (dolist (symbol *loop-library-symbols*)
          (when (loop-library-keyword-p symbol) (record "KEYWORD" symbol)))
        (dolist (symbol *clos-library-symbols*)
          (when (and (keywordp symbol) (not (member symbol *clos-primitives*)))
            (record "KEYWORD" symbol)))
        ;; These symbols already occur quoted in the same library stream.
        (maphash (lambda (package imported)
                   (dolist (symbol imported) (record package symbol)))
                 imports))
      (let ((seeds (loop for (kind name package namespace) in records collect
                     (when (= kind 4)
                       (if (zerop namespace)
                           (and package (gethash (cons package name) symbols))
                           (and (null package) (compiler-image-private-seed name namespace imports)))))))
        (when (some #'identity seeds) seeds)))))

(defun compiler-image-records-string (records seeds)
  ;; Reuse the current FASL record codec. Only the descriptions are packed;
  ;; their IDs still reconstruct the same literal graph during startup.
  (uiop:with-temporary-file (:stream out :pathname file :type "fasl"
                                   :element-type '(unsigned-byte 8))
    ;; Preserve every ordinal in a fresh vector, leaving the validated graph
    ;; intact. Completed slots never consult their one-byte NIL descriptions.
    (let ((graph (coerce records 'vector)))
      (loop for symbol in seeds for i from 0 when symbol do (setf (aref graph i) '(0)))
      (miricl-compiler::write-binary-chunk graph out 0))
    (finish-output out)
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence bytes in)
        (map 'string #'code-char bytes)))))

(defun compiler-image-library-forms (imports)
  (if (null *native-compiler-image*)
      (append *clos-library*
        (when *include-compiler*
          (list (lower-runtime-library
                  `(setq miricl-compiler::*image-kernel-ranges* ',*compiler-image-kernel-ranges*))))
        ;; Cold compiler images exercise the HIR interpreter. Lightweight
        ;; scripting keeps source evaluation; explicit :INTERPRETED remains
        ;; available without making every definition pay frontend costs.
        (list (lower-runtime-library
                `(setq miricl-compiler:*compile-evaluations* ,(when *include-compiler* :interpreted)))))
      (destructuring-bind (wat names roots records policies bootstrap-ownership-p) *native-compiler-image*
        (declare (ignore wat policies))
        ;; Factories run between roots. An unrelated factory could change
        ;; package bindings even when the literal records are all passive.
        (let* ((seeds (and bootstrap-ownership-p roots (compiler-image-symbol-seeds records imports)))
               (packed (compiler-image-records-string records seeds))
               (compiler-package (find-package :miricl-compiler)))
          (labels ((extension-metadata-p (form)
                     (and (consp form) (eq (car form) 'miricl-debugger::%install-extension-metadata)))
                   (defun-name (form)
                     (when (and (consp form) (eq (car form) 'defun)) (second form)))
                   (filter-form (form &optional top-level)
                     (let ((name (defun-name form)))
                       (cond
                         ((atom form) form)
                         ((and top-level (extension-metadata-p form)) nil)
                         ((and (member name names :test #'equal)
                               (or (eq (symbol-package (if (consp name) (second name) name)) compiler-package)
                                   ;; A plain private DEFUN installs only its
                                   ;; function and optional documentation.
                                   (and top-level (not (stringp (fourth form)))
                                        (= 1 (count name *clos-library* :key #'defun-name :test #'equal))))) nil)
                         ((eq (car form) 'let)
                          (list* 'let (second form) (remove nil (mapcar #'filter-form (cddr form)))))
                         (t form)))))
            (append (loop for form in *clos-library* for retained = (filter-form form t)
                          when retained collect retained)
              (list (lower-runtime-library
                `(let ((%fasl-records (%%compile 16 ,packed 0 ,(length packed)))
                       ;; COERCE copies both quoted spines into fresh vectors.
                       ;; State 4 denotes a fully reconstructed object.
                       (%fasl-values ,(if seeds `(coerce ',seeds 'vector) `(make-array ,(length records))))
                       (%fasl-states ,(if seeds
                                         `(coerce ',(mapcar (lambda (symbol) (if symbol 4 0)) seeds) 'vector)
                                         `(make-array ,(length records) :initial-element 0)))
                       (%fasl-readtable (copy-readtable nil)) (%fasl-pending nil))
                   ,@(loop for root in roots for index from 0 collect
                     `(let ((%fasl-work (%fasl-object ,root)))
                        (dolist (entry (funcall (%%compile 20 ,index (cadr %fasl-work) nil)))
                          (setf (fdefinition (car entry)) (cdr entry)
                                (gethash (car entry) miricl-compiler::*native-compiler-functions*) t))))
                   (%invalidate-all-dispatch)
                   (setq miricl-compiler::*compiler-state* :ready
                         miricl-compiler::*compiler-origin* :image
                         miricl-compiler:*compile-evaluations* ,*compile-evaluations-default*))))
              ;; Attach to the actual compiled entry, after the last factory.
              (remove-if-not #'extension-metadata-p *clos-library*)))))))

(defun compiler-image-private-functions (names)
  ;; Only the compiler's own private libraries run after installation.
  ;; Shared runtime definitions can already be in use during CLOS startup.
  ;; Retain the source evaluator's backquote hook and the passive record
  ;; reader, including %FASL-OBJECT-SLOW for numeric literals.
  (loop for symbol in *compiler-image-private-names*
        for name = (and symbol (symbolp symbol) (symbol-name symbol))
        when (and name (not (member symbol '(%expand-backquote %fasl-object %fasl-object-slow)))
                  (member (list nil name 1) names :test #'equal)
                  (eq symbol (compiler-image-bank-symbol name *clos-library-symbols*)))
          collect symbol))

(defun native-compiler-image-from-manifest (manifest &key bootstrap-ownership-p)
  ;; Treat the current build manifest as untrusted serialized compiler data.
  ;; Validate list spines before iteration and executable modules before the
  ;; private policy reader; reuse the ordinary FASL graph validator.
  (unless (= 4 (miricl-compiler::compiler-list-length manifest "native compiler manifest"))
    (native-link-fail manifest "expected names, modules, roots and records"))
  (destructuring-bind (names codes roots records) manifest
    (miricl-compiler::compiler-list-length names "native compiler names")
    (miricl-compiler::compiler-list-length codes "native compiler modules")
    (miricl-compiler::compiler-list-length roots "native compiler roots")
    (miricl-compiler::compiler-list-length records "native compiler records")
    (dolist (name names)
      (unless (and (= 3 (miricl-compiler::compiler-list-length name "native compiler name"))
                   (let ((key (second name)))
                     (or (stringp key)
                         (and (consp key) (= 2 (miricl-compiler::compiler-list-length key "native compiler setter"))
                              (eq (first key) :setf) (stringp (second key)))))
                   (typep (third name) '(integer 0 2))
                   (or (null (first name)) (and (stringp (first name)) (zerop (third name)))))
        (native-link-fail name "expected a package, symbol name or (:SETF name), and symbol namespace")))
    (unless (= (length codes) (length roots))
      (native-link-fail manifest "module and literal-root counts differ"))
    (let ((graph (coerce records 'vector)))
      (miricl-compiler::validate-fasl-graph roots graph)
      ;; Current compiler factories take one general literal vector. Verify
      ;; the (:MODULE vector) wrapper before startup follows its CADR and
      ;; passes that pool into unchecked compiler-generated entry points.
      (labels ((symbol-record-p (record name package)
                 (and (= 4 (first record)) (string= name (second record))
                      (equal package (third record)) (zerop (fourth record)))))
        (dolist (root roots)
          (let ((head (aref graph root)))
            (unless (= 5 (first head)) (native-link-fail root "expected a module literal wrapper"))
            (let ((marker (aref graph (second head))) (tail (aref graph (third head))))
              (unless (and (symbol-record-p marker "MODULE" "KEYWORD") (= 5 (first tail)))
                (native-link-fail root "expected (:MODULE literal-vector)"))
              (let ((pool (aref graph (second tail))) (end (aref graph (third tail))))
                (unless (and (= 0 (first end)) (= 6 (first pool)) (= 1 (length (second pool)))
                             (symbol-record-p (aref graph (third pool)) "T" "COMMON-LISP"))
                  (native-link-fail root "expected one simple general literal vector"))))))))
    (let* ((bytes (mapcar #'native-link-octets codes))
           (wat (link-native-modules bytes))
           (policies
             (loop for code in bytes for i from 0 append
               (handler-case (miricl-compiler::native-module-outline-policies code i)
                   (error (condition) (native-link-fail code "malformed compilation policies: ~A" condition)))))
           (compiler-package (find-package :miricl-compiler)))
      (list wat
            (append (loop for (package name) in names
                          for setter = (consp name)
                          for symbol = (when (equal package "MIRICL-COMPILER")
                                         (find-symbol (if setter (second name) name) compiler-package))
                          when (and symbol (eq (symbol-package symbol) compiler-package))
                            collect (if setter (list 'setf symbol) symbol))
                    ;; Only the local producer has checked its instantiated
                    ;; factory entries. Graphs with active records may run
                    ;; code before the factory has installed those entries.
                    (when (and bootstrap-ownership-p roots (passive-compiler-image-p records))
                      (compiler-image-private-functions names)))
            roots records policies bootstrap-ownership-p))))

(defun ensure-native-compiler-image ()
  (unless *native-compiler-image*
    (uiop:with-temporary-file (:stream out :pathname bootstrap :type "wasm"
                                     :element-type '(unsigned-byte 8))
      ;; The temporary seed contains the interpreted compiler. It is never
      ;; distributed: Node uses it to produce the self-compiled native image.
      (write-sequence (wasm-without-debug-names (wt:wat-to-wasm (interpreter-wat))) out)
      (finish-output out)
      (let ((manifest (make-pathname :type "lisp" :defaults bootstrap)))
        (unwind-protect
            (progn
              (uiop:run-program
                (list (or (uiop:getenv "NODE") "node")
                      (namestring (asdf:system-relative-pathname :miricl "scripts/prepare-compiler-image.mjs"))
                      (namestring bootstrap)
                      (namestring (make-pathname :type nil :defaults bootstrap)))
                :output *standard-output* :error-output *error-output*)
              (with-open-file (in manifest)
                (with-standard-io-syntax
                  (let ((*read-eval* nil))
                    (let ((image (native-compiler-image-from-manifest (read in) :bootstrap-ownership-p t))
                          (eof (gensym)))
                      (unless (eq eof (read in nil eof))
                        (native-link-fail manifest "trailing compiler manifest data"))
                      ;; Bootstrap runs reuse these linker names. Each name has
                      ;; one policy supplied by the current validated manifest.
                      (dolist (entry (fifth image))
                        (setf (gethash (car entry) miricl-compiler::*wasm-outline-policies*) (cdr entry)))
                      (setf *native-compiler-image* image))))))
          (uiop:delete-file-if-exists manifest)))))
  *native-compiler-image*)
