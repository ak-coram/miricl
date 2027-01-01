;;; Exercise the embedded language server's binary pipe without Eglot.
(let* ((process (mirimacs--elisp-lsp-process))
       (output (unibyte-string))
       ended replies
       (frame (lambda (request)
                (let ((json (json-serialize request)))
                  (concat "Content-Length: " (number-to-string (string-bytes json))
                          "\r\n\r\n" json))))
       (init (funcall frame '(:jsonrpc "2.0" :id "λ😀" :method "initialize"
                             :params (:capabilities (:textDocument (:diagnostic nil)))))))
  (unwind-protect
      (progn
        (unless (and (process-live-p process) (eq (process-type process) 'pipe)
                     (not (process-id process)) (not (process-command process)))
          (error "Expected an in-memory LSP pipe"))
        (set-process-coding-system process 'binary 'binary)
        (set-process-filter process (lambda (_ bytes) (setq output (concat output bytes))))
        (set-process-sentinel process (lambda (p _) (setq ended (process-status p))))
        ;; Hover can read an installed docstring without evaluating a
        ;; function-documentation property in the editor's live image.
        (defalias 'mirimacs-test-lsp-live #'identity "Installed docstring")
        (put 'mirimacs-test-lsp-live 'function-documentation
             '(progn (put 'mirimacs-test-lsp-live 'ran t) "Evaluated docstring"))
        (dolist (bad '("Content-Length: -1\r\n\r\n"
                       "Content-Length: 999999999999999999999999999999\r\n\r\n"
                       "Content-Length: 2\r\nContent-Length: 3\r\n\r\n"
                       "Content-Type: application/json; charset=utf-16\r\n\r\n"
                       "Content-Length: 1\n\n"))
          (unless (condition-case nil (progn (process-send-string process bad) nil) (error t))
            (error "Accepted malformed LSP header %S" bad)))
        ;; Split the header, CRLF and non-ASCII request ID at every byte.
        (dotimes (index (length init))
          (process-send-string process (substring init index (1+ index))))
        ;; A bad body has a known end. Continue with the following frames.
        (process-send-string
         process
         (concat (funcall frame '(:jsonrpc "2.0" :method "initialized" :params nil))
                 "Content-Length: 1\r\n\r\n{"
                 (funcall frame '(:jsonrpc "2.0" :method "textDocument/didOpen"
                                  :params (:textDocument (:uri "file:///probe.el" :languageId "elisp"
                                                          :version 1 :text "(mirimacs-test-lsp-live 1)"))))
                 (funcall frame '(:jsonrpc "2.0" :id 1 :method "textDocument/hover"
                                  :params (:textDocument (:uri "file:///probe.el")
                                           :position (:line 0 :character 2))))
                 (funcall frame '(:jsonrpc "2.0" :id 2 :method "shutdown"))
                 (funcall frame '(:jsonrpc "2.0" :method "exit"))))
        (when (or ended (> (length output) 0)) (error "Process filter re-entered the sender"))
        (while (and (process-live-p process) (accept-process-output process 5)))
        (unless (and (eq ended 'closed) (not (multibyte-string-p output)))
          (error "Missing binary replies or EOF from the Elisp language server"))
        (while (> (length output) 0)
          (unless (eq 0 (string-match "Content-Length: \\([0-9]+\\)\r\n\r\n" output))
            (error "Broken LSP response framing"))
          (let* ((start (match-end 0))
                 (end (+ start (string-to-number (match-string 1 output)))))
            (push (json-parse-string (substring output start end) :object-type 'plist) replies)
            (setq output (substring output end))))
        (setq replies (nreverse replies))
        (when (get 'mirimacs-test-lsp-live 'ran)
          (error "LSP hover evaluated a documentation form"))
        (unless (and (equal (plist-get (car replies) :id) "λ😀")
                     (plist-get (plist-get (car replies) :result) :capabilities)
                     (equal (plist-get (plist-get (cadr replies) :error) :code) -32700)
                     (string-match-p "Installed docstring"
                                     (or (plist-get (plist-get (plist-get (nth 2 replies) :result)
                                                              :contents) :value) ""))
                     (equal (plist-get (car (last replies)) :id) 2)
                     (eq (plist-get (car (last replies)) :result) :null))
          (error "Unexpected embedded Elisp LSP replies %S" replies)))
    (when (process-live-p process) (delete-process process))
    (fmakunbound 'mirimacs-test-lsp-live)
    (setplist 'mirimacs-test-lsp-live nil)))
'lsp-ok
