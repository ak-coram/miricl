;;;; Loading a file from a JS callback uses the restored editor's mode.
(let ((path "/mirimacs/tests/ert-mode"))
  (when (probe-file path)
    (with-open-file (in path)
      (let ((mode (read-line in)))
        (setf miriel::*el-evaluation-mode*
              (cond ((equal mode "hir") :hir)
                    ((equal mode "native") :native)
                    (t (error "Unknown ERT mode ~S" mode))))))
    (delete-file path))
  miriel::*el-evaluation-mode*)
