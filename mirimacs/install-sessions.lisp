;;;; Install session providers after the native library bundles are available.
(in-package #:miriel)
;; Sesman requires VC. Loading vc.el from source during preload would
;; execute its compile-time Dired dependency in the saved editor.
(let ((*el-evaluation-mode* :native))
  ;; Keep Custom's per-file group bookkeeping out of the dump, as in loadup.el.
  (progv (list (el-intern "custom-current-group-alist")) (list nil)
    (let ((*el-allow-compilation* nil))
      (el-require (el-intern "sesman"))
      (el-require (el-intern "sesman-browser")))
    (let ((*el-compiling-library* t))
      (el-load "/mirimacs/sessions.el")
      (delete-file "/mirimacs/sessions.el"))))
(in-package #:cl-user)
(values)
