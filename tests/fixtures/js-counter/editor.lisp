;; The generated package and wrappers come from the compiled application.
;; Ask each editor backend exactly as the frontends would.
(dolist (server '(:swank :slynk))
  (progv (list (find-symbol "*BUFFER-PACKAGE*" server)
               (find-symbol "*BUFFER-READTABLE*" server))
         (list *package* *readtable*)
    (let ((matches (funcall (find-symbol "SIMPLE-COMPLETIONS" server) "react:use-" "CL-USER"))
          (doc (funcall (find-symbol "DOCUMENTATION-SYMBOL" server) "react:use-state")))
      (assert (member "react:use-state"
                      (if (eq server :swank) (mapcar #'first matches) (first matches))
                      :test #'equal))
      (assert (search "react.useState" doc)))))
(values)
