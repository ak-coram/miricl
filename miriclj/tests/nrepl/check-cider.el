;;; check-cider.el --- Optional live miriclj client check -*- lexical-binding: t; -*-

;; Run from the repository root against an expendable guest with nREPL.
(require 'package)
;; Activate CIDER and its dependencies. Unrelated packages such as
;; clj-refactor can install their own connection hooks at activation.
(package-initialize t)
(package-activate 'cider)
(require 'cider)
(require 'cider-apropos)
(require 'cider-stacktrace)
(require 'cider-inspector)
(require 'cider-ns)
(require 'cider-xref)
(require 'cider-xref-tree)

(defun miriclj-test-wait (predicate)
  (let ((deadline (+ (float-time) 12)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (cl-assert (funcall predicate))))

(defun miriclj-test-section (file section)
  (with-temp-buffer
    (insert-file-contents (expand-file-name file (file-name-directory load-file-name)))
    (search-forward (concat ";; " section "\n"))
    (buffer-substring (point) (if (search-forward "\n;; " nil t) (match-beginning 0) (point-max)))))

(defun miriclj-test-file-location (file)
  ;; Let stock CIDER supply both filenames and the position of the form.
  (erase-buffer)
  (insert "(ns acme.order-item)\n\n(defn item-id [order] (:id order))\n")
  (save-buffer)
  (cl-flet ((check-location (line)
              (let ((info (cider-var-info "acme.order-item/item-id")))
                (cl-assert (and (equal file (nrepl-dict-get info "file"))
                                (equal line (nrepl-dict-get info "line")))
                           nil "Expected %s at line %d, received %S" file line info))))
    (let* (loaded (cider-file-loaded-hook
                   (cons (lambda () (setq loaded t)) cider-file-loaded-hook)))
      (cider-load-buffer)
      (miriclj-test-wait (lambda () loaded)))
    (check-location 3)
    ;; Move the same Var without saving so stale load-file metadata fails.
    (goto-char (point-min))
    (forward-line 2)
    (insert "\n\n")
    (search-forward "item-id")
    (let* (evaluated (cider-after-eval-done-hook
                      (cons (lambda () (setq evaluated t)) cider-after-eval-done-hook)))
      (cider-eval-defun-at-point)
      (miriclj-test-wait (lambda () evaluated)))
    (check-location 5))
  (message "CIDER preserved the absolute filename and updated the definition line."))

(defun miriclj-test-namespace (conn)
  (let* ((project (make-temp-file (expand-file-name ".miriclj-cider-") t))
         (file (expand-file-name "src/clj/acme/order_item.clj" project))
         source classpath-reply
         (nrepl-response-handler-functions
          (cons (lambda (reply)
                  (when (member "classpath" (nrepl-dict-keys reply))
                    (setq classpath-reply reply)))
                nrepl-response-handler-functions)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file (expand-file-name "deps.edn" project) (insert "{}"))
          (with-temp-file file (insert "(inc 41)\n"))
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (unless cider-mode (cider-mode 1))
            (cl-assert (and (cider-connected-p) (eq conn (cider-current-repl))
                            (cider-runtime-clojure-p)))
            ;; Disconnected CIDER can infer the same name locally. Observe
            ;; the response during inference to prove it queried this guest.
            (setq classpath-reply nil)
            (cl-assert (equal "acme.order-item" (funcall clojure-expected-ns-function)))
            (cl-assert classpath-reply)
            (cl-assert (equal "42" (nrepl-dict-get (cider-nrepl-sync-request:eval (buffer-string)) "value")))
            (message "CIDER verified namespace inference from a connected file buffer.")
            (miriclj-test-file-location file)
            (let ((cider-ns-edit-actions nil))
              (nrepl-sync-request
               (list "op" "eval" "code" (miriclj-test-section "cider-queries.clj" "definitions")) conn)
              (erase-buffer)
              (insert (miriclj-test-section "cider-queries.clj" "missing-buffer"))
              (cider-ns-add-missing "bill/unpack")
              (cider-ns-add-missing "twice")
              (cl-assert (string-match-p ":as bill" (buffer-string)))
              (cl-assert (string-match-p ":refer \\[twice\\]" (buffer-string)))
              (let ((result (nrepl-sync-request
                             (list "op" "load-file" "file-path" file "file" (buffer-string)) conn)))
                (cl-assert (equal "42" (nrepl-dict-get result "value")) nil
                           "Unexpected result loading edited file %S" result))
              (message "CIDER added an alias and a referral and evaluated the edited buffer."))))
      (when source (kill-buffer source))
      (delete-directory project t))))

(defun miriclj-test-output (conn)
  (dolist (section '("deferred" "release"))
    (let ((code (miriclj-test-section "cider-inspect.clj" section)))
      (nrepl-sync-request (list "op" "eval" "code" code) conn)))
  (miriclj-test-wait (lambda () (string-match-p "background Ω" (buffer-string)))))

(defun miriclj-test-xref (conn)
  (let* ((file (expand-file-name "miriclj/tests/nrepl/cider-xref.clj"))
         ;; Keep the section heading so the guest sees the file's line numbers.
         (code (with-temp-buffer
                 (insert-file-contents file)
                 (search-forward ";; consumer")
                 (buffer-substring (point-min) (line-beginning-position))))
         (callee "cider.xref-shapes/bump")
         (caller "cider.xref-shapes/local-bump")
         (shape "cider.xref-shapes/Shape")
         (square "cider.xref_shapes.Square"))
    (nrepl-sync-request (list "op" "load-file" "file-path" file "file" code) conn)
    (dolist (entry `((,shape ,square "(defrecord Square")
                     ("cider.xref-shapes/draw" ":square" "(defmethod draw :square")))
      (save-window-excursion
        (cider-who-implements (car entry))
        (with-current-buffer "*cider-who-implements*"
          (goto-char (point-min))
          (search-forward (nth 1 entry))
          (cider-tree-view-visit))
        (cl-assert (equal (buffer-file-name (window-buffer)) file))
        (with-current-buffer (window-buffer)
          (cl-assert (looking-at (regexp-quote (nth 2 entry)))))))
    (save-window-excursion
      (cider-type-protocols square)
      (with-current-buffer "*cider-protocols*"
        (cl-assert (string-match-p (regexp-quote shape) (buffer-string))))
      (cider-protocols-with-method "s/surface")
      (with-current-buffer "*cider-protocols*"
        (cl-assert (string-match-p (regexp-quote shape) (buffer-string)))))
    (message "CIDER verified protocol trees and jumped to a record and a multimethod implementation.")
    (save-window-excursion
      (cider-xref-fn-refs "cider.xref-shapes" "bump")
      (with-current-buffer cider-xref-buffer
        (goto-char (point-min))
        (search-forward caller)))
    (dolist (entry `((cider-who-calls "*cider-who-calls*" ,callee ,caller)
                     (cider-who-is-called "*cider-who-is-called*" ,caller ,callee)))
      (pcase-let ((`(,command ,buffer ,root ,child) entry))
        (save-window-excursion
          (funcall command root)
          (with-current-buffer buffer
            (goto-char (point-min))
            (search-forward root)
            (cider-tree-view-toggle)
            (search-forward child)
            (cider-tree-view-visit))
          (cl-assert (equal (buffer-file-name (window-buffer)) file))
          (with-current-buffer (window-buffer)
            (beginning-of-line)
            (cl-assert (looking-at (concat "(defn \\(?:\\^:private \\)?"
                                           (regexp-quote (cadr (split-string child "/")))
                                           " ")))))))
    (message "CIDER expanded callers and callees and visited both definitions.")))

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
          (dolist (entry `(("(cider.demo/plus-fee 40)" "(+ amount" "40" "43")
                           ("(cider.demo/item 40)" "(inc amount)" "41" "42")
                           (,(miriclj-test-section "cider-debug.clj" "inline-calls")
                            "(+ amount" "40" "[41 43]" inline)))
            (when (eq (nth 4 entry) 'inline)
              ;; Stock C-u C-u C-M-x inserts the tag and condition. The
              ;; first call must finish before the second call stops.
              (pop-to-buffer source)
              (goto-char (point-min))
              (search-forward "(+ amount")
              (goto-char (match-beginning 0))
              (cider-eval-defun-at-point '(16))
              (cl-assert (string-match-p ":break/when" (buffer-string))))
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
              (cl-assert (equal result (nth 3 entry)))))
          (message "CIDER verified source stops, inline conditions, live locals and value injection."))
      (with-current-buffer source (set-buffer-modified-p nil))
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
        (miriclj-test-namespace conn)
        (miriclj-test-xref conn)
        (cl-assert (null init-errors))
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
