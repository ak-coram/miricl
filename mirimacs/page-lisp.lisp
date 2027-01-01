;;;; Page sessions share the VM that receives interactive definitions.
(in-package #:miriel)

;; Opening the connection starts a dispatcher thread. Enter the scheduler
;; before calling CONNECT, then use its synchronous peer to enqueue messages.
(defun page-connect-lsp (language send)
  (cond ((equal language "elisp") (miriel-lsp:connect send))
        ((equal language "common-lisp") (miricl-lsp:connect send))
        (t (el-error "Unknown page language: ~S" language))))

(def-el "mirimacs--page-lsp" ()
  (el-js-callback #'page-connect-lsp t))

;; Only the host can grant a loopback listener. Binding may suspend.
(defun page-start-server (kind port)
  (unless (member kind '("swank" "slynk") :test #'equal)
    (el-error "Unknown page server: ~S" kind))
  (el-funcall (el-intern "mirimacs--start-server") kind port))

(def-el "mirimacs--page-server" ()
  (el-js-callback #'page-start-server t))
