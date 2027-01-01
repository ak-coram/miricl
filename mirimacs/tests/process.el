;;; Editor destinations and upstream process-file dispatch.
;; Split "node" so only the dynamically bound default suffixes find it.
(let ((exec-suffixes (mapcar (lambda (suffix) (concat "e" suffix)) exec-suffixes)))
  (with-temp-buffer
    (setq-local exec-suffixes '(".remote"))
    (unless (zerop (call-process "nod" nil nil nil "--version"))
      (error "Subprocess did not use the default executable suffixes"))
    (setq-local exec-path nil)
    (unless (condition-case nil (progn (call-process "nod" nil nil nil "--version") nil)
              (file-missing t))
      (error "Subprocess ignored the buffer-local search path"))))
(with-temp-buffer
  (let ((default-directory (file-name-quote "/work/")))
    (unless (and (zerop (call-process "node" nil t nil "child.mjs" "0" "/:literal"))
                 (equal (buffer-string) "out\nerr\n/:literal")
                 (equal default-directory "/:/work/"))
      (error "Quoted process directory or literal argument mishandled")))
  (let ((default-directory "/virtual/")
        (file-name-handler-alist
         (list (cons "\\`/virtual/"
                     (lambda (op &rest args)
                       (if (eq op 'unhandled-file-name-directory)
                           "/work/"
                         (let (file-name-handler-alist) (apply op args))))))))
    (unless (zerop (call-process "node" nil nil nil "child.mjs" "0" "local"))
      (error "Process ignored the local directory supplied by a file handler"))))
(with-temp-buffer
  (unless (equal default-directory "/work/") (error "Expected the visited directory"))
  (insert "[]")
  (goto-char 2)
  (unless (and (eq (call-process "node" nil t nil "child.mjs" "4" "😀") 4)
               (equal (buffer-string) "[out\nerr\n😀]")
               (= (point) (1- (point-max))))
    (error "Current buffer insertion failed"))
  (let ((origin (current-buffer))
        (name " *mirimacs-process-test*"))
    (unwind-protect
        (progn
          (unless (eq (process-file "node" nil (list name nil) nil "child.mjs" "0" "α") 0)
            (error "Named destination process failed"))
          (let ((buffer (get-buffer name)))
            (with-current-buffer buffer
              (setq default-directory "/missing/")
              (goto-char 1))
            (unless (and (eq (call-process "node" nil buffer nil "child.mjs" "0" "β") 0)
                         (eq origin (current-buffer))
                         (with-current-buffer buffer (equal (buffer-string) "out\nerr\nβout\nα")))
              (error "Output buffer or working directory mismatch"))))
      (when (get-buffer name) (kill-buffer name))))
  (let ((file-name-handler-alist (list (cons "/work/" (lambda (&rest args) args)))))
    (unless (equal (process-file "unused" nil t nil "literal")
                   '(process-file "unused" nil t nil "literal"))
      (error "process-file did not call the selected handler"))))
(with-temp-buffer
  (insert "[λ😀\000]")
  (goto-char 5)
  (let ((marker (copy-marker 2)))
    (unless (and (condition-case nil (progn (call-process-region 0 marker "node" t) nil)
                   (args-out-of-range t))
                 (condition-case nil (progn (call-process-region marker 'bad "node" t) nil)
                   (wrong-type-argument t))
                 (condition-case nil (progn (call-process-region (make-marker) 2 "node" t) nil)
                   (error t))
                 (equal (buffer-string) "[λ😀\000]")
                 (eq (call-process-region (point) marker "node" t '(t nil) nil
                                          "child.mjs" "stdin") 0)
                 (equal (buffer-string) "[out\nλ😀\000]"))
      (error "Region validation, deletion or replacement failed"))
    (let ((scratch (generate-new-buffer " *region output*")))
      (unwind-protect
          (unless (and (eq (call-process-region marker (point) "node" t scratch nil
                                                "child.mjs" "stdin") 0)
                       (equal (buffer-string) "[]")
                       (with-current-buffer scratch (equal (buffer-string) "out\nerr\nout\nλ😀\000"))
                       (eq (call-process-region marker (point) "node" t nil nil
                                                "child.mjs" "stdin" "") 0))
            (error "Marker input or scratch buffer output failed"))
        (kill-buffer scratch))))
  (narrow-to-region 1 2)
  (unless (and (eq (call-process-region nil :ignored "node" nil nil nil "child.mjs" "stdin" "[]") 0)
               (buffer-narrowed-p)
               (condition-case nil (progn (call-process-region nil nil "miriel-nonexistent-program" t) nil)
                 (file-missing t))
               (not (buffer-narrowed-p))
               (zerop (buffer-size)))
    (error "Whole-buffer input or deletion before program lookup failed")))
(with-temp-buffer
  (setq default-directory (file-name-quote "/work/"))
  (setq-local exec-suffixes '(".remote"))
  (insert "input")
  (let ((child (make-process :name "mirimacs-test" :buffer (current-buffer)
                             :command '("node" "child.mjs" "stdin" "input")
                             :connection-type 'pipe :sentinel #'ignore :noquery t)))
    (unwind-protect
        (progn
          (goto-char 1)
          (process-send-region child (point-min) (point-max))
          (process-send-eof child)
          (while (accept-process-output child 5))
          (unless (and (eq (process-status child) 'exit) (zerop (process-exit-status child))
                       (= (point) 1) (= (process-mark child) (point-max))
                       (string-prefix-p "input" (buffer-string))
                       (string-match-p "out\n" (buffer-string))
                       (string-match-p "err\n" (buffer-string))
                       (string-match-p "input" (buffer-string) 5))
            (error "Unexpected asynchronous process insertion %S" (buffer-string))))
      (when (process-live-p child) (delete-process child)))))
(with-temp-buffer
  (unless (zerop (call-process-region "λ" nil "node" nil '((:file "/:/work/source") nil)
                                     nil "child.mjs" "stdin"))
    (error "Failed to write a quoted output file"))
  (let ((default-directory "/virtual/")
        (file-name-handler-alist
         (list (cons "\\`/virtual/"
                     (lambda (op &rest args)
                       (if (eq op 'unhandled-file-name-directory)
                           "/work/"
                         (let (file-name-handler-alist) (apply op args))))))))
    (unless (and (zerop (call-process "node" "source" '(t "/:/work/stderr") nil "child.mjs" "stdin"))
                 (equal (buffer-string) "out\nout\nλ"))
      (error "Failed to resolve process input against the local directory")))
  (unless (zerop (call-process "node" "/:/work/stderr" nil nil "child.mjs" "stdin" "err\n"))
    (error "Failed to read the redirected stderr file")))
'editor-process-ok
