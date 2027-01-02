;;;; Register the compiled files in the image's private filesystem.
(in-package #:miriel)
(let ((callbacks (editor-preloaded-callbacks t))
      (libraries (make-hash-table :test 'equal))
      (boot (editor-expand "ldefs-boot.el" *editor-root*))
      (main (editor-expand "loaddefs.el" *editor-root*)))
  (with-open-file (in "/mirimacs/install")
    (loop for file = (read-line in nil) while file
          for path = (editor-expand (read-line in) *editor-root*) do
      (unless (and (member (gethash path *el-library-files*) '(:external :embedded))
                   (not (gethash path libraries)))
        (error "Unexpected native library ~A" path))
      (setf (gethash path libraries) (editor-native-loader path file callbacks))))
  (delete-file "/mirimacs/install")
  ;; GNU loadup uses the pinned bootstrap catalog. Publish the same
  ;; loader under its installed name for library discovery.
  (unless (and (gethash boot libraries) (not (gethash main *el-library-files*))
               (not (gethash main libraries)))
    (error "Missing or duplicate main autoload catalog ~A" main))
  (setf (gethash main *el-library-files*) :external
        (gethash main libraries) (gethash boot libraries)
        *el-native-libraries* libraries)
  (values))
(in-package #:cl-user)
(values)
