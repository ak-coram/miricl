;;;; Run after the loadup prefix. Process every Lisp library, including
;;;; those whose names do not match the features they provide. The same
;;;; catalog also indexes etc/ files for file access.
(in-package #:miriel)
(let* ((*el-evaluation-mode* :native)
       (driver (editor-expand "loadup.el" *editor-root*))
       ;; Obsolete compatibility libraries can advise common macros such
       ;; as dolist. Install those global changes after current callers.
       (obsolete (editor-expand "obsolete/" *editor-root*))
       (files (stable-sort (sort (loop for path being the hash-keys of *el-library-files*
                                       when (and (eq (gethash path *el-library-files*) :external)
                                                 (not (equal path driver)))
                                         collect path)
                                 #'string<)
                           #'< :key (lambda (path) (if (eql (search obsolete path) 0) 1 0))))
       (failures nil))
  (progv (list (el-intern "noninteractive")) (list t)
    (loop for path in files for index from 1
          unless (assoc path (editor-variable "load-history") :test #'equal) do
      (format t "Loading ~D/~D ~A~%" index (length files) path)
      ;; A failed require normally restores the function and feature
      ;; cells. A build also has to discard its nested load-history entries.
      ;; Other top-level effects may remain, so never publish this VM if
      ;; any library failed.
      (let ((*el-deferred-functions* (list nil))
            (history (editor-variable "load-history")))
        (handler-case
            (el-transactional-load path #'el-finish-definitions)
          (error (condition)
            (editor-set "load-history" history)
            (push path failures)
            (format t "Failed ~A ~A~%" path condition))))))
  (let ((missing (remove-if (lambda (path) (assoc path (editor-variable "load-history") :test #'equal))
                            files)))
    (format t "~D complete library loads, ~D absent, ~D failures~%"
            (- (length files) (length missing)) (length missing) (length failures))
    (when (or missing failures)
      ;; A rejected submission may discard pending stdout in the host.
      ;; Include the final counts in the condition as well.
      (error "Incomplete corpus. ~D of ~D loaded, ~D absent, ~D failures. First unresolved library ~A"
             (- (length files) (length missing)) (length files) (length missing)
             (length failures) (or (car missing) (car failures))))))
(in-package #:cl-user)
(values)
