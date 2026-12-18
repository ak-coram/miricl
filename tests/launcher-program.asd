;; Restoring the terminal image must relocate the project-specific paths.
(let ((root (truename *default-pathname-defaults*)))
  (assert (equal ql:*quicklisp-home* (merge-pathnames "deps/quicklisp/" root)))
  (assert (member (merge-pathnames "deps/quicklisp/local-projects/" root)
                  ql:*local-project-directories* :test #'equal))
  (assert (uiop:subpathp asdf:*user-cache* (merge-pathnames ".cache/" root))))

(asdf:defsystem "launcher-program"
  :build-operation "program-op"
  :entry-point "cl-user::launcher-main"
  :components ((:file "launcher-program")))
