;;;; Included in the optional ASDF library, after the Quicklisp client.
(defpackage #:miricl-asdf
  (:use #:cl)
  (:export #:system #:npm-depends-on #:js-build-tools #:js-dependencies
           #:load-js-op #:prepare-deps-op #:update-deps-op #:bundle-op
           #:prepare-deps #:update-deps #:bundle-files))
(in-package #:miricl-asdf)

(asdf:register-preloaded-system "miricl-asdf")

;; Target selection can change both ASDF dependencies and compiled code
;; without touching the sources. Keep the canonical order from BUILD-TARGET.
(defun target-name ()
  (let ((target (miricl:build-target)))
    (unless (eq target :portable)
      (format nil "~{~A~^+~}" (mapcar #'string-downcase (if (listp target) target (list target)))))))

(defun output-under (file directory)
  (make-pathname :defaults file
                 :directory (append (pathname-directory file) (list directory))))

(defun target-output (path)
  ;; Apply the project's translation first, including any overrides from
  ;; systems.lisp. Leave the default portable target's paths unchanged.
  (let ((file (asdf/output-translations:apply-output-translations path))
        (target (target-name)))
    (if target (output-under file (concatenate 'string "miricl-" target)) file)))

(setf uiop/pathname:*output-translation-function* 'target-output)

(defclass system (asdf:system)
  ((npm-depends-on :initarg :npm-depends-on :initform nil :reader npm-depends-on)
   (js-build-tools :initarg :js-build-tools :initform nil :reader js-build-tools))
  (:documentation "ASDF system with npm dependencies and build tools prepared by the launcher."))

(setf (documentation 'npm-depends-on 'function)
      "Return the npm module declarations for this system."
      (documentation 'js-build-tools 'function)
      "Return the npm packages used only while building this system.")

(defun declarations (system kind)
  (let* ((name (asdf:component-name system))
         (tools (eq kind :js-build-tools))
         (items (if tools (js-build-tools system) (npm-depends-on system))))
    (unless (and (listp items) (list-length items))
      (error "Malformed ~S for ~A." kind name))
    (loop for item in items
          collect
          (let* ((parts (if (stringp item) (list item) item))
                 (version (and (consp parts) (consp (cdr parts)) (stringp (second parts))
                               (second parts)))
                 (options (when (consp parts) (if version (cddr parts) (cdr parts)))))
            (unless (and (consp parts) (stringp (first parts)) (plusp (length (first parts)))
                         (or (not version) (plusp (length version)))
                         (if tools (and version (null options))
                             (or (null options) (equal options '(:private t))
                                 (equal options '(:private nil)))))
              (error "Invalid ~S declaration in system ~A." kind name))
            (append (list (first parts) (or version "") name (if tools "tool" "module"))
                    (when (second options) (list "private")))))))

;; A secondary system belongs to its own tree even when it shares an ASD
;; file. Escape literal @ and ~ as well as unsafe pathname characters.
(defun js-project-key (system)
  (with-output-to-string (stream)
    (loop for ch across (asdf:coerce-name system)
          do (cond ((char= ch #\/) (write-char #\@ stream))
                   ((or (char<= #\a ch #\z) (char<= #\0 ch #\9)
                        (find ch "-_+.")) (write-char ch stream))
                   (t (format stream "~~~D~~" (char-code ch)))))))

(defun prepared-key (system)
  ;; Keep the actual ASDF identity in the manifest. A literal tilde in
  ;; the name is escaped above, so a target suffix cannot alias a system.
  (let ((key (js-project-key system)) (target (target-name)))
    (if target (concatenate 'string key "~" target) key)))

(defun bundle-name (system)
  (format nil "deps/~A-modules.js.gz" (prepared-key system)))

(defun bundle-files (designator)
  "Collect the application's JS and selected static resources with their virtual names."
  (let* ((root (asdf:find-system designator))
         (base (asdf:component-pathname root))
         (name (bundle-name root))
         (bundle (and (typep root 'system) (probe-file name))))
    (append (when bundle (list (list name bundle t)))
            (loop for file in (asdf:required-components root :keep-component 'asdf:static-file)
                  for path = (asdf:component-pathname file)
                  for relative = (uiop:subpathp path base)
                  unless relative do (error "Static file ~A is outside ~A." path base)
                  collect (list (uiop:unix-namestring relative) path)))))

(defclass bundle-op (asdf:non-propagating-operation) ()
  (:documentation "Package compiled Lisp, prepared JavaScript and selected static resources together."))

(defmethod asdf:component-depends-on ((op bundle-op) (root asdf:system))
  (append (when (typep root 'system) (list (list 'load-js-op root)))
          (list (list 'asdf:monolithic-compile-bundle-op root))
          (call-next-method)))

(defmethod asdf:input-files ((op bundle-op) (root asdf:system))
  (append (asdf:output-files 'asdf:monolithic-compile-bundle-op root)
          (mapcar #'second (bundle-files root))))

(defmethod asdf:output-files ((op bundle-op) (root asdf:system))
  (let ((file (first (asdf:output-files 'asdf:monolithic-compile-bundle-op root))))
    (if file
        (values (list (make-pathname :name (concatenate 'string (pathname-name file) "-app")
                                     :defaults file)) t)
        (list (asdf:system-relative-pathname root (format nil "~A-app.wasm" (js-project-key root)))))))

(defmethod asdf:perform ((op bundle-op) (root asdf:system))
  (miricl-bundle:package-files (when (asdf:output-files 'asdf:monolithic-compile-bundle-op root)
                                 (first (asdf:input-files op root)))
                               (asdf:output-file op root) (bundle-files root)))

(defun portable-bundle (component)
  ;; DUMP-SYSTEM and the whole-program linker require portable units.
  ;; Keep their cached inputs separate from ordinary native LOAD-SYSTEM
  ;; results, including when both operations run in the same process.
  (let* ((translate uiop/pathname:*output-translation-function*)
         (uiop/pathname:*output-translation-function*
           (lambda (path) (output-under (funcall translate path) "portable")))
         (operation (asdf:make-operation
                     (if (bundle-files component) 'bundle-op 'asdf:monolithic-compile-bundle-op))))
    (asdf/session:with-asdf-session (:override t :override-cache t)
      (asdf:operate operation component)
      (first (asdf:output-files operation component)))))

;; IMAGE-OP and PROGRAM-OP snapshot a live VM. Its JavaScript has already
;; been loaded by the normal ASDF actions, but static files have no LOAD-OP.
(defmethod asdf:perform :before ((op asdf:image-op) (root system))
  (loop for (name source javascript) in (bundle-files root)
        unless javascript do
          (miricl-bundle:install-resource name (miricl-bundle::resource-bytes source) nil)))

;; One graph per top-level application, including its transitive systems.
(defvar *application* nil)
(defvar *preparing* nil)
(defvar *loaded-js-files* nil)

(defmethod asdf:operate :around ((op asdf:operation) (root system) &rest keys &key &allow-other-keys)
  (declare (ignore keys))
  (if (typep op '(or asdf:load-op asdf:compile-op asdf:load-source-op asdf:build-op bundle-op
                     asdf:test-op asdf:basic-compile-bundle-op asdf:load-bundle-op asdf:image-op))
      (let ((*application* root)
            (js:*default-system* (asdf:component-name root)))
        (call-next-method))
      (call-next-method)))

;; Both ordinary compilation and source loading need the same action before
;; any child is processed. Explicit preparation is the only network operation.
(defclass load-js-op (asdf:non-propagating-operation) ()
  (:documentation "Load the prepared JavaScript modules before compiling or loading a system."))

(defmethod asdf:component-depends-on ((op asdf:prepare-op) (root system))
  (cons (list 'load-js-op root) (call-next-method)))

(defmethod asdf:component-depends-on ((op asdf:prepare-source-op) (root system))
  (cons (list 'load-js-op root) (call-next-method)))

(defmethod asdf:input-files ((op load-js-op) (root system))
  (let ((file (probe-file (bundle-name (or *application* root)))))
    (when file (list file))))

(defmethod asdf:perform ((op load-js-op) (root system))
  (let* ((application (or *application* root))
         (name (asdf:component-name application))
         (path (first (asdf:input-files op root))))
    (when (and path (or (not *preparing*)
                        (and (member name (cdr *preparing*) :test #'equal)
                             (not (js:modules :system name))))
               (not (member path *loaded-js-files* :test #'equal)))
      (miricl-bundle:load-js-file (bundle-name application) path)
      (push path *loaded-js-files*))
    (dolist (row (declarations root :npm-depends-on))
      (let ((module (first row)))
        (when (and *preparing* (not (member module (js:modules :system name) :test #'equal)))
          (throw 'js-definition-dependency (cons application module)))
        (js:module module :system name))))
  (values))

(defun install-js-project-dependency (name)
  ;; ASDF's ordinary search, including local projects and installed releases,
  ;; has already failed. Install only the requested release. ASDF will select
  ;; its actual dependencies, including feature tests, from the definition.
  (unless (ql-dist:all-dists)
    (ql-dist:install-dist ql:*initial-dist-url* :prompt nil))
  (let ((system (ql-dist:find-system name)))
    (unless system (error 'ql:system-not-found :name name))
    (ql-dist:ensure-installed system)))

(defun call-with-project-system (name function)
  ;; Retry inside the same ASDF resolution, including :DEFSYSTEM-DEPENDS-ON.
  ;; A missing file component or a version conflict is not an install request.
  (let ((attempted nil))
    (handler-bind
        ((asdf:missing-dependency
           (lambda (condition)
             (let ((missing (asdf/find-component:missing-requires condition))
                   (retry (find-restart 'asdf:retry condition)))
               (when (and retry
                          (not (typep condition 'asdf:missing-dependency-of-version))
                          (typep (asdf/find-component:missing-required-by condition) '(or null asdf:system))
                          (stringp missing)
                          (not (member missing attempted :test #'equal)))
                 (push missing attempted)
                 (install-js-project-dependency missing)
                 (invoke-restart retry))))))
      (let ((root (or (asdf:find-system name nil)
                      (progn (install-js-project-dependency name) (asdf:find-system name)))))
        (funcall function root)))))

(defun js-dependencies (designator)
  "Select the runtime graph using ASDF's actual feature and dependency rules."
  (call-with-project-system (asdf:coerce-name designator)
    (lambda (root)
      (loop for component in (adjoin root (asdf:required-components root :other-systems t
                                            :keep-component 'system))
            when (typep component 'system)
              append (append (declarations component :npm-depends-on)
                             (declarations component :js-build-tools))))))

(defclass prepare-deps-op (asdf:non-propagating-operation) ()
  (:documentation "Install missing project dependencies and prepare the JavaScript bundle."))
(defclass update-deps-op (prepare-deps-op) ()
  (:documentation "Refresh distributions and update project dependencies within their declared ranges."))
(defmethod asdf:operation-done-p ((op prepare-deps-op) (root asdf:system)) nil)

(js:define-import dependency-mode ("miriclCommand" "dependencyMode") () :string)
(js:define-import prepare-project ("miriclCommand" "prepareProject")
  (:value :string :boolean :string :string) :promise)

(defun preparation-mode ()
  (unless (js:can-await-p) (error 'js:cannot-await))
  (or (and (js:available-p)
           (handler-case (dependency-mode) (js:javascript-error () nil)))
      (error "Dependency preparation requires the Node launcher. Run miricl --prepare-deps SYSTEM.")))

(defun submit-dependencies (root update &optional (definition ""))
  (let ((rows (js:array)))
    (dolist (entry (js-dependencies root))
      (js:invoke rows "push" (apply #'js:array entry)))
    (handler-case
        (js:await (prepare-project rows definition update (prepared-key root) (asdf:component-name root)))
      (js:javascript-error (condition)
        (let ((reason (js:javascript-error-value condition)))
          (error "Dependency preparation failed: ~A"
                 (js:from-js (js:call (js:global "String") reason))))))))

(defmethod asdf:perform :before ((operation update-deps-op) (root asdf:system))
  ;; UPDATE-DEPS refreshes earlier so definition-time prerequisites see
  ;; the update. A direct ASDF:OPERATE must also refresh distributions.
  (unless *preparing*
    (preparation-mode)
    (ql:update-all-dists :prompt nil)))

(defmethod asdf:perform ((operation prepare-deps-op) (root asdf:system))
  (preparation-mode)
  (submit-dependencies root (typep operation 'update-deps-op)))

(defun prepare-deps (system &key update)
  "Prepare the selected system in the Node launcher's project directory."
  (preparation-mode)
  (let ((attempted nil))
    (when update (ql:update-all-dists :prompt nil))
    (loop
      (let ((missing
              (catch 'js-definition-dependency
                (let ((*preparing* (cons t attempted)))
                  (when (probe-file "systems.lisp") (load "systems.lisp"))
                  (call-with-project-system (asdf:coerce-name system)
                    (lambda (root)
                      (asdf:operate (if update 'update-deps-op 'prepare-deps-op) root))))
                nil)))
        (unless missing (return t))
        ;; A definition-time helper has its own graph, available before ASDF
        ;; can even resolve the application. Retry once per missing helper.
        (let ((name (asdf:component-name (car missing))))
          (when (member name attempted :test #'equal)
            (error "Could not satisfy JavaScript definition dependency ~A." name))
          (push name attempted)
          (submit-dependencies (car missing) update (cdr missing)))))))

(defun update-deps (system)
  "Refresh subscribed project Quicklisp distributions and resolve npm ranges again."
  (prepare-deps system :update t))
