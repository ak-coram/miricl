;; Save the enclosing reader state and any preexisting diagnostic names before
;; JS:DEFINE-IMPORT installs its ordinary global function definitions.
(locally (declare (optimize (debug 3)))
  (defparameter cl-user::*acl2-probe-package* *package*)
  (defparameter cl-user::*acl2-probe-readtable* *readtable*)
  (defparameter cl-user::*acl2-probe-functions*
    (mapcar (lambda (name)
              (when (macro-function name)
                (error "ACL2 diagnostic ~S already names a macro." name))
              (cons name (and (fboundp name) (symbol-function name))))
            '(cl-user::acl2-probe-file cl-user::acl2-probe-definition)))
  (values))
