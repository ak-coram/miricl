;;; miriclj-cider.el --- Connect CIDER to a running miriclj application -*- lexical-binding: t; -*-

(require 'cider)
(require 'cider-apropos)

;;;###autoload
(defun miriclj-cider-connect (port)
  "Connect CIDER to a local miriclj listener on PORT for this project."
  (interactive (list (read-number "miriclj port: " 7888)))
  ;; CIDER's default init form references the JVM clojure.core/require.
  (let ((cider-repl-init-code nil))
    (cider-nrepl-connect
     (list :host "127.0.0.1" :port port :repl-type 'clj
           :project-dir default-directory
           :repl-init-function
           (lambda ()
             (when (and cider-redirect-server-output-to-repl
                        (cider-nrepl-op-supported-p "cider/out-subscribe"))
               (cider--subscribe-repl-to-server-out)))))))

;;;###autoload
(defun miriclj-cider-apropos (query &optional ns docs private case-sensitive)
  "Search miriclj Vars for QUERY.  With a prefix, prompt for search options."
  (interactive (cider-apropos--read-args))
  ;; CIDER gates its regular apropos command on the JVM runtime version.
  ;; Keep its normal query options and browser without changing other REPLs.
  (let* ((result (cider-nrepl-sync-request
                  `("op" "cider/apropos"
                    "query" ,(replace-regexp-in-string "[ \t]+" ".+" query)
                    "exclude-regexps" ,cider-filtered-namespaces-regexps
                    ,@(when ns `("search-ns" ,ns))
                    ,@(when docs '("docs?" "t"))
                    ,@(when private '("privates?" "t"))
                    ,@(when case-sensitive '("case-sensitive?" "t")))))
         (matches (nrepl-dict-get result "apropos-matches")))
    (cond ((member "error" (nrepl-dict-get result "status"))
           (user-error "%s" (or (nrepl-dict-get result "error-msg") (nrepl-dict-get result "message"))))
          (matches (cider-show-apropos (cider-apropos-summary query ns docs private case-sensitive)
                                       matches query docs))
          (t (message "No apropos matches for %S" query)))))

(provide 'miriclj-cider)
;;; miriclj-cider.el ends here
