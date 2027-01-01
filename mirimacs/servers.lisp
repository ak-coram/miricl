;;;; Node startup grants only the loopback listeners requested by the caller.
(in-package #:miriel)

(def-el "mirimacs--start-server" (server port)
  (let ((kind (el-string server)))
    (unless (or (and (equal kind "lsp") (or (null port) (typep port '(integer 1 65535))))
                (and (member kind '("swank" "slynk") :test #'equal)
                     (typep port '(integer 0 65535))))
      (el-error "Invalid server or port: ~A ~S" kind port))
    (handler-case
        (cond ((equal kind "swank") (swank:create-server :port port :style :spawn :dont-close t))
              ((equal kind "slynk") (slynk:create-server :port port :style :spawn :dont-close t))
              (port (miricl-lsp:start-server :port port))
              (t (miricl-lsp:serve-stdio)))
      (error (condition) (el-error "Cannot start ~A: ~A" kind (princ-to-string condition))))))
