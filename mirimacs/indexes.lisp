;;;; Generate GNU's package and Custom indexes in a disposable editor.
(in-package #:miriel)

(let* ((*el-evaluation-mode* :hir)
       ;; Match SUBDIRS_ALMOST and SUBDIRS_FINDER in lisp/Makefile.in.
       (subdirs (loop for dir in *editor-directories*
                      unless (member dir '("obsolete" "term") :test #'equal) collect dir))
       (directories (cons "." (sort subdirs #'string<)))
       (finder-directories (remove-if (lambda (dir) (eql 0 (search "leim" dir))) directories))
       ;; cus-dep compares paths without the .el suffix. Its directory
       ;; arguments and the checkpoint's load history are both absolute.
       (preloaded (loop for (path) in (editor-variable "load-history")
                        when (eq :external (gethash path *el-library-files*))
                          collect (el-funcall (el-intern "file-name-sans-extension") path))))
  ;; Finder optionally loads a previous index. Neither output exists yet
  ;; in the source archive, though both are registered in the saved image.
  (dolist (name '("finder-inf.el" "cus-load.el"))
    (remhash (editor-expand name *editor-root*) *el-library-files*))
  (flet ((paths (dirs) (mapcar (lambda (dir) (editor-expand dir *editor-root*)) dirs)))
    (progv (mapcar #'el-intern '("noninteractive" "save-buffer-coding-system"
                                 "user-full-name" "user-mail-address"))
        (list t (el-intern "utf-8-unix") "" "")
      (el-funcall (el-intern "mirimacs--initialize-paths"))
      (el-require (el-intern "finder"))
      (el-require (el-intern "cus-dep"))
      (progv (mapcar #'el-intern '("generated-finder-keywords-file" "generated-custom-dependencies-file"
                                   "preloaded-file-list" "command-line-args-left"))
          (list "/mirimacs/finder-inf.el" "/mirimacs/cus-load.el" preloaded (paths directories))
        ;; The restored VM has no staging files. Create the shared output
        ;; directory before basic-save-buffer can prompt for it.
        (ensure-directories-exist (editor-variable "generated-finder-keywords-file"))
        (format t "Generating finder-inf.el~%")
        (apply #'el-funcall (el-intern "finder-compile-keywords") (paths finder-directories))
        (format t "Generating cus-load.el~%")
        (el-funcall (el-intern "custom-make-dependencies"))))))

(in-package #:cl-user)
(values)
