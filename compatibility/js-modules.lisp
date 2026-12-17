;;;; Included in the optional ASDF library, after the Quicklisp client.
(in-package #:asdf/interface)

;; Loading an application uses only the synchronously available registry.
;; A prepared bundle is the common input stamp, including for package
;; subpaths, transitive JavaScript imports and local entries.
(defun prepared-js-input-files ()
  (let ((bundle (probe-file "node_modules/.miricl/miricl.js.gz")))
    (when bundle (list bundle))))

(defmethod input-files ((operation compile-op) (component npm-module))
  (prepared-js-input-files))

;; LOAD-OP inherits COMPILE-OP's inputs. LOAD-SOURCE-OP skips compilation.
(defmethod input-files ((operation load-source-op) (component npm-module))
  (prepared-js-input-files))

;; ASDF loads :DEFSYSTEM-DEPENDS-ON systems before the dependent definition
;; is available. Only launcher discovery can suspend at this boundary.
(defvar *preparing-js-dependencies* nil)

(defun load-npm-module (component)
  (when (and *preparing-js-dependencies*
             (not (member (component-name component) (js:modules) :test #'equal)))
    (throw 'js-definition-dependency component))
  (js:module (component-name component))
  (values))

(defmethod perform ((operation load-op) (component npm-module))
  (load-npm-module component))

(defmethod perform ((operation load-source-op) (component npm-module))
  (load-npm-module component))

(defun install-js-project-dependency (name)
  ;; ASDF's ordinary search, including local projects and installed releases,
  ;; has already failed. Install only the requested release. ASDF will select
  ;; its actual dependencies, including feature tests, from the definition.
  (unless (ql-dist:all-dists)
    (ql-dist:install-dist ql:*initial-dist-url* :prompt nil))
  (let ((system (ql-dist:find-system name)))
    (unless system (error 'ql:system-not-found :name name))
    (ql-dist:ensure-installed system)))

(defun selected-js-components (root)
  ;; REQUIRED-COMPONENTS traverses dependency actions in a new session
  ;; even when LOAD-SYSTEM would skip already satisfied actions. Also visit
  ;; systems ASDF recorded as prerequisites while reading the definitions.
  (let ((pending (list root)) (seen (make-hash-table)) (components nil))
    (loop while pending do
      (let ((system (pop pending)))
        (unless (gethash system seen)
          (dolist (component (adjoin system (required-components system :other-systems t
                                               :keep-component '(or system npm-module))))
            (unless (gethash component seen)
              (setf (gethash component seen) t)
              (push component components)
              (when (typep component 'system)
                (dolist (action (asdf/system:definition-dependency-list component))
                  (when (typep (cdr action) 'system)
                    (push (cdr action) pending)))))))))
    (nreverse components)))

(defun js-project-components (name)
  ;; Retry inside the same ASDF resolution, including :DEFSYSTEM-DEPENDS-ON.
  ;; A missing file component or a version conflict is not an install request.
  (let ((attempted nil))
    (handler-bind
        ((missing-dependency
           (lambda (condition)
             (let ((missing (missing-requires condition))
                   (retry (find-restart 'retry condition)))
               (when (and retry
                          (not (typep condition 'missing-dependency-of-version))
                          (typep (missing-required-by condition) '(or null system))
                          (stringp missing)
                          (not (member missing attempted :test #'equal)))
                 (push missing attempted)
                 (install-js-project-dependency missing)
                 (invoke-restart retry))))))
      (let ((root (or (find-system name nil)
                      (progn (install-js-project-dependency name) (find-system name)))))
        (selected-js-components root)))))

(defun js-dependencies (system)
  "Select JS requirements without performing the application's load actions.
Each entry names the specifier, npm version range (or empty string), ASDF
system and requirement kind."
  (let ((requirements nil))
    (dolist (component (js-project-components (coerce-name system)))
      (let ((origin (component-name (component-system component))))
        (etypecase component
          (npm-module
            (push (list (component-name component) (or (component-version component) "")
                        origin "module") requirements))
          (system
            (let ((tools (asdf/system::system-js-build-tools component)))
              (unless (and (listp tools) (list-length tools))
                (error "Malformed :JS-BUILD-TOOLS for ~A." origin))
              (dolist (tool tools)
                (unless (and (consp tool) (consp (cdr tool)) (null (cddr tool))
                             (every #'stringp tool) (plusp (length (second tool))))
                  (error "Invalid JavaScript build tool for ~A. Expected (name version)." origin))
                (push (list (first tool) (second tool) origin "tool") requirements)))))))
    (nreverse requirements)))

(js:define-import report-js-dependency ("miriclCommand" "dependency")
  (:string :string :string :string) :void)

(defun report-js-dependencies (system)
  (let* ((result (catch 'js-definition-dependency
                   (let ((*preparing-js-dependencies* t))
                     (when (probe-file "systems.lisp") (load "systems.lisp"))
                     (js-dependencies system))))
         (prerequisite (when (typep result 'npm-module) (component-system result))))
    (dolist (entry (if prerequisite (js-dependencies prerequisite) result))
      (apply #'report-js-dependency entry))
    (when prerequisite
      (report-js-dependency (component-name result) "" (component-name prerequisite) "definition")))
  (values))
