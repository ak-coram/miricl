;;; check-cider.el --- Optional live miriclj client check -*- lexical-binding: t; -*-

;; Run from the repository root against an expendable guest with nREPL.
(require 'package)
(package-initialize)
(require 'cider)
(require 'cider-apropos)
(require 'cider-stacktrace)
(require 'cider-inspector)

(defun miriclj-test-wait (predicate)
  (let ((deadline (+ (float-time) 12)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (cl-assert (funcall predicate))))

(defun miriclj-test-output (conn)
  (dolist (section '("deferred" "release"))
    (let ((code (with-temp-buffer
                  (insert-file-contents (expand-file-name "miriclj/tests/nrepl/cider-inspect.clj"))
                  (search-forward (concat ";; " section "\n"))
                  (buffer-substring (point) (progn (search-forward "\n;; ") (match-beginning 0))))))
      (nrepl-sync-request (list "op" "eval" "code" code) conn)))
  (miriclj-test-wait (lambda () (string-match-p "background Ω" (buffer-string)))))

(defun miriclj-test-debugger (conn)
  (let* ((file (expand-file-name "miriclj/tests/nrepl/cider-debug-demo.clj"))
         (source (find-file-noselect file))
         (code (with-current-buffer source (buffer-string)))
         done result)
    (unwind-protect
        (save-window-excursion
          (pop-to-buffer source)
          (let ((loaded (nrepl-sync-request (list "op" "load-file" "file-path" file "file" code) conn)))
            (cl-assert (equal "#'cider.demo/item" (nrepl-dict-get loaded "value"))))
          ;; Exercise CIDER's synthetic #dbg prefix and a breakpoint in a
          ;; multi-form file. Trigger calls asynchronously so the real
          ;; debugger handler can enter its minor mode outside recursive-edit.
          (goto-char (point-min))
          (search-forward "defn plus-fee")
          (cider-debug-defun-at-point)
          (let ((defs (nrepl-sync-request '("op" "cider/debug-instrumented-defs") conn)))
            (cl-assert (member "plus-fee" (assoc "cider.demo" (nrepl-dict-get defs "list")))))
          (dolist (entry '(("(cider.demo/plus-fee 40)" "(+ amount" "40")
                           ("(cider.demo/item 40)" "(inc amount)" "41")))
            (setq done nil result nil)
            (let ((expected (save-excursion (goto-char (point-min)) (search-forward (nth 1 entry)))))
              (nrepl-send-request
               (list "op" "eval" "code" (car entry))
               (lambda (packet)
                 (when-let* ((value (nrepl-dict-get packet "value"))) (setq result value))
                 (when (member "done" (nrepl-dict-get packet "status")) (setq done t)))
               conn)
              (miriclj-test-wait (lambda () (or done (buffer-local-value 'cider--debug-mode source))))
              (cl-assert (and (not done) (eq (window-buffer) source)))
              (with-current-buffer source
                (cl-assert (= (point) expected))
                (cl-assert (equal (nth 2 entry) (nrepl-dict-get cider--debug-mode-response "debug-value")))
                (cl-assert (member '("amount" "40") (nrepl-dict-get cider--debug-mode-response "locals")))
                (cider-debug-mode-send-reply "{:response :inject, :code (inc amount)}"))
              (miriclj-test-wait (lambda () (or done (buffer-local-value 'cider--debug-mode source))))
              (unless done
                (with-current-buffer source (cider-debug-mode-send-reply ":continue")))
              (miriclj-test-wait (lambda () done))
              (cl-assert (equal result (if (equal (nth 2 entry) "40") "43" "42")))))
          (message "CIDER verified source stops, live locals and value injection."))
      (kill-buffer source))))

(let* ((port (string-to-number (or (getenv "MIRICLJ_NREPL_PORT") "7888")))
       (file (expand-file-name "miriclj/tests/nrepl/cider-stacktrace.clj"))
       (code (with-temp-buffer (insert-file-contents file) (buffer-string)))
       (nrepl-sync-request-timeout 10)
       (cider-show-error-buffer nil)
       (cider-redirect-server-output-to-repl t)
       init-errors subscriptions
       (nrepl-response-handler-functions
        (list (lambda (reply)
                (when (member "eval-error" (nrepl-dict-get reply "status"))
                  (push reply init-errors))
                (when (nrepl-dict-get reply "out-subscribe") (push reply subscriptions)))))
       (conn (cider-connect-clj (list :host "127.0.0.1" :port port :project-dir default-directory)))
       causes)
  (unwind-protect
      (with-current-buffer conn
        (miriclj-test-wait (lambda () subscriptions))
        (cl-assert (null init-errors))
        (cl-assert (= (length subscriptions) 1))
        (cl-assert (cider-runtime-clojure-p))
        (message "Stock CIDER connection:\n%s" (buffer-string))
        (cl-assert (cider-nrepl-op-supported-p "cider/init-debugger"))
        (miriclj-test-output conn)
        (miriclj-test-debugger conn)
        (cl-assert (cider-nrepl-op-supported-p "cider/analyze-last-stacktrace"))
        (let ((result (nrepl-sync-request (list "op" "load-file" "file-path" file "file" code) conn)))
          (cl-assert (member "eval-error" (nrepl-dict-get result "status"))))
        (cl-assert (member "cider.diagnostic" (cider-sync-request:ns-list)))
        (cl-assert (equal file (nrepl-dict-get (cider-var-info "cider.diagnostic/caller") "file")))
        (cl-assert (equal '(("x")) (nrepl-dict-get (cider-eldoc-request :sym "cider.diagnostic/caller") "eldoc")))
        (cl-assert (equal '(("x")) (nrepl-dict-get-in cider-repl-ns-cache
                                                       '("cider.diagnostic" "interns" "caller" "arglists"))))
        (save-window-excursion
          (cider-apropos "caller" "cider.diagnostic")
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
