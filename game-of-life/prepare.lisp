;; Install sources without trying to compile the upstream implementations
;; of locks or readtable iteration. Both builds use the same local ports.
(defun ensure-source (designator)
  (let ((name (asdf:coerce-name designator)))
    (or (asdf:find-system name nil)
        (progn
          (unless (ql-dist:all-dists)
            (ql-dist:install-dist ql:*initial-dist-url* :prompt nil))
          (ql-dist:ensure-installed
           (or (ql-dist:find-system name)
               (error "Quicklisp has no system named ~A." name)))
          (asdf:find-system name)))))

;; FSet declares both keyword names and a versioned dependency. Leave the
;; version check to ASDF when it resolves the complete system below.
(dolist (dependency (asdf:system-depends-on (ensure-source "fset")))
  (ensure-source (if (and (consp dependency) (eq :version (first dependency)))
                     (second dependency) dependency)))

(defun port (system file)
  (let* ((source (uiop:subpathp (asdf:system-source-directory system)
                                (truename *default-pathname-defaults*)))
         (target (format nil "deps/ports/~A/" system)))
    (unless source (error "Expected a project-local source for ~A." system))
    (js:invoke (js:require-module "node:fs") "cpSync"
               (uiop:unix-namestring source) target (js:object "recursive" t))
    (with-open-file (out (merge-pathnames file target)
                         :direction :output :if-exists :append :if-does-not-exist :error)
      (terpri out)
      (write-string (uiop:read-file-string (format nil "ports/~A.lisp" system)) out))
    (asdf:clear-system system)))

(port "fset" "Code/port.lisp")
(port "named-readtables" "src/cruft.lisp")
(load "ports/named-readtables-system.lisp")
(miricl-asdf:prepare-deps "game-of-life")

(with-open-file (out "deps/LICENSES.txt" :direction :output :if-exists :supersede)
  (dolist (system (asdf:required-components "game-of-life" :other-systems t
                                          :keep-component 'asdf:system))
    (let ((name (asdf:component-name system)))
      (unless (member name '("game-of-life" "asdf" "uiop") :test #'equal)
        (let* ((files (if (equal name "mt19937") '("README") '("LICENSE" "LICENCE" "LICENSE.md")))
               (notice (loop for file in files
                             thereis (probe-file (merge-pathnames file (asdf:system-source-directory system))))))
          (unless notice (error "Missing license for ~A." name))
          (format out "~A~%~A~%~%" name (uiop:read-file-string notice)))))))
