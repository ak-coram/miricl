;;; Loaded in LEM-CORE in place of the desktop Git subprocess.
(defun get-git-hash ()
  "Return the pinned browser source revision."
  (with-open-file (input "/lem/revision.txt")
    (values (read-line input))))
