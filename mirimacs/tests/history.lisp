;;;; Complete loads only. Partial definition selection leaves no file entry.
(in-package #:miriel)
(dolist (entry (editor-variable "load-history"))
  (let ((path (car entry)))
    (when (and (stringp path) (el-private-library-p path))
      (write-line path))))
(in-package #:cl-user)
(values)
