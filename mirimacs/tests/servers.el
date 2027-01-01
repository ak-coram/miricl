;;; Confirm invalid startup options are rejected before binding any port.
(dolist (entry '(("1 to 65535" "--swank-port=0")
                 ("1 to 65535" "--lsp-port=65536")
                 ("1 to 65535" "--slynk-port" "40x0")
                 ("only one" "--swank" "--swank-port" "4006")
                 ("only one" "--slynk-port=4005" "--slynk")
                 ("distinct ports" "--swank-port" "4006" "--lsp-port=4006")
                 ("Use --lsp" "--lsp" "--batch")
                 ("Use --lsp" "--slynk" "--lsp")
                 ("Use --lsp" "--stdio")
                 ("positive" "--lsp" "--clientProcessId=0")))
  (let ((reason (condition-case err
                    (mirimacs--startup (cdr entry) t nil nil)
                  (error (error-message-string err)))))
    (unless (and (stringp reason) (string-match-p (car entry) reason))
      (error "Expected %s for %S, got %S" (car entry) (cdr entry) reason))))

;; Keep the actual editor command pending while the clients run.
(unless (equal (read-string "servers ready> ") "done")
  (error "Unexpected end of server test"))
