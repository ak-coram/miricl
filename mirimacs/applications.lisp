;;;; Install applications in the detached editor. Keep their buffers,
;;;; processes and input histories out of the saved image.
(in-package #:miriel)
(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  (progv (mapcar #'el-intern '("dump-mode" "noninteractive")) (list "pbootstrap" t)
    (flet ((install (library)
             (format t "Compiling ~A~%" library)
             (el-require (el-intern library))
             (el-finish-definitions)))
      (dolist (library '("cl-extra" "time-date" "dired" "dunnet" "ielm" "eshell" "esh-mode" "image"))
        (install library))
      ;; The text frame skips the graphical startup in loadup.el. Some
      ;; Eshell modules load libraries which need the image search path.
      (unless (el-default-boundp (el-intern "image-load-path"))
        (el-funcall (el-intern "custom-reevaluate-setting") (el-intern "image-load-path")))
      (dolist (module (editor-variable "eshell-modules-list"))
        (install (el-funcall (el-intern "eshell-module--feature-name") module))))))
(miricl:target-case
  (:node
   (let ((*el-evaluation-mode* :native))
     (el-load "/mirimacs/command-line.el")
     (delete-file "/mirimacs/command-line.el")))
  (:browser nil))
;; Publish the package autoloads only after bootstrap. During loadup cl-lib
;; uses its own fallback until the build has generated cl-loaddefs.el.
(editor-enable-libraries)
(in-package #:cl-user)
(values)
