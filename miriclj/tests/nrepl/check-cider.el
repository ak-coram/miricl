;;; check-cider.el --- Optional live miriclj client check -*- lexical-binding: t; -*-

;; Run from the repository root against an expendable guest with nREPL.
(require 'package)
(package-initialize)
(load-file (expand-file-name "miriclj/miriclj-cider.el"))
(require 'cider-stacktrace)
(require 'cider-inspector)

(let* ((port (string-to-number (or (getenv "MIRICLJ_NREPL_PORT") "7888")))
       (file (expand-file-name "miriclj/tests/nrepl/cider-stacktrace.clj"))
       (code (with-temp-buffer (insert-file-contents file) (buffer-string)))
       (nrepl-sync-request-timeout 10)
       (cider-show-error-buffer nil)
       (conn (miriclj-cider-connect port))
       causes)
  (unwind-protect
      (with-current-buffer conn
        (cl-assert (cider-nrepl-op-supported-p "cider/analyze-last-stacktrace"))
        (let ((result (nrepl-sync-request (list "op" "load-file" "file-path" file "file" code) conn)))
          (cl-assert (member "eval-error" (nrepl-dict-get result "status"))))
        (cl-assert (member "cider.diagnostic" (cider-sync-request:ns-list)))
        (cl-assert (equal file (nrepl-dict-get (cider-var-info "cider.diagnostic/caller") "file")))
        (cl-assert (equal '(("x")) (nrepl-dict-get (cider-eldoc-request :sym "cider.diagnostic/caller") "eldoc")))
        (cl-assert (equal '(("x")) (nrepl-dict-get-in cider-repl-ns-cache
                                                       '("cider.diagnostic" "interns" "caller" "arglists"))))
        (save-window-excursion
          (miriclj-cider-apropos "caller" "cider.diagnostic")
          (with-current-buffer cider-apropos-buffer
            (cl-assert (string-match-p "cider.diagnostic/caller" (buffer-string)))))
        (cider--analyze-last-stacktrace (lambda (rows _phase) (setq causes rows)))
        (let ((deadline (+ (float-time) 10)))
          (while (and (not causes) (< (float-time) deadline)) (accept-process-output nil 0.1)))
        (cl-assert (= 2 (length causes)))
        (let ((view (cider-nrepl-sync-request '("op" "cider/inspect-last-exception" "index" 0))))
          (with-temp-buffer
            (cider-inspector-render (current-buffer) (nrepl-dict-get view "value"))
            (cl-assert (text-property-not-all (point-min) (point-max) 'cider-value-idx nil))))
        (with-temp-buffer
          (cider-stacktrace-mode)
          (let ((inhibit-read-only t))
            (cider-stacktrace-render-cause (current-buffer) (car causes) 2 "Unhandled"))
          (goto-char (point-min))
          (search-forward "cider.diagnostic/caller")
          (button-activate (button-at (1- (point))))
          (with-current-buffer (get-file-buffer file)
            (cl-assert (= 5 (line-number-at-pos)))))
        (message "CIDER verified discovery, queries, namespace state, inspector and caller navigation."))
    (cider--close-connection conn)))
