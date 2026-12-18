;; The snapshot was built at /. Recompute the paths captured when ASDF
;; and Quicklisp loaded, now that the terminal has mounted the project.
(let ((root (truename *default-pathname-defaults*)))
  (setf asdf:*central-registry* (list root)
        ql:*quicklisp-home* (merge-pathnames "deps/quicklisp/" root)
        ql:*local-project-directories* (list (ql-setup:qmerge "local-projects/")))
  (uiop/configuration::compute-user-cache))
(values)
