;;; Minibuffer reads with queued events. Also run under GNU Emacs -Q -nw.
(defun mirimacs-test-read (keys reader)
  ;; A final C-g prevents waiting for terminal input if a command
  ;; unexpectedly asks for another argument.
  (let ((unread-command-events (append keys '(7))))
    (prog1 (funcall reader)
      (unless (equal unread-command-events '(7))
        (error "Reader left unexpected events %S" unread-command-events)))))

(defvar mirimacs-test-input-history nil)
(let ((origin (current-buffer)) (window (selected-window))
      (keys (this-command-keys-vector))
      (mirimacs-test-input-history nil)
      observed)
  (let ((minibuffer-setup-hook
         (cons (lambda ()
                 (setq observed
                       (list (minibufferp nil t) (minibuffer-depth)
                             (eq (selected-window) (active-minibuffer-window))
                             (eq (minibuffer-selected-window) window)
                             (minibuffer-contents-no-properties) (minibuffer-prompt)
                             (- (point) (minibuffer-prompt-end))
                             minibuffer-history-variable minibuffer-history-position)))
               minibuffer-setup-hook)))
    (unless (and (equal (mirimacs-test-read
                         "x\r" (lambda () (read-from-minibuffer "Edit: " '("ab" . 2) nil nil
                                                              'mirimacs-test-input-history)))
                        "axb")
                 (equal observed '(t 1 t t "ab" "Edit: " 1 mirimacs-test-input-history 0)))
      (error "Minibuffer setup or insertion point failed %S" observed)))
  (unless (and (equal (mirimacs-test-read
                       "\ep\r" (lambda () (read-string "Again: " nil 'mirimacs-test-input-history)))
                      "axb")
               (equal mirimacs-test-input-history '("axb")))
    (error "Minibuffer history failed"))
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map "!" #'exit-minibuffer)
    (unless (equal (mirimacs-test-read "xy!" (lambda () (read-from-minibuffer "Test: " nil map))) "xy")
      (error "Local minibuffer keymap ignored")))
  (unless (and (condition-case nil (read-from-minibuffer 7) (wrong-type-argument t))
               (condition-case nil (read-from-minibuffer "Text: " '("t" . bad)) (wrong-type-argument t))
               (condition-case nil (mirimacs-test-read "1 2\r" (lambda () (read-minibuffer "Form: ")))
                 (invalid-read-syntax t))
               (condition-case nil (mirimacs-test-read "\C-g" (lambda () (read-string "Quit: ")))
                 (minibuffer-quit t))
               (condition-case nil
                   (let ((minibuffer-setup-hook (list (lambda () (read-string "Nested: ")))))
                     (mirimacs-test-read "\r" (lambda () (read-string "Outer: "))))
                 (user-error t))
               (= 42 (mirimacs-test-read "42\r" (lambda () (read-number "Recover: "))))
               (eq window (selected-window)) (eq origin (current-buffer))
               (equal keys (this-command-keys-vector)) (zerop (minibuffer-depth))
               (zerop (recursion-depth))
               (not (active-minibuffer-window)))
    (error "Minibuffer error or quit left the command loop in a bad state")))

;; A recursive read interrupts the outer command without sharing its
;; buffer, input or local keymap. Quitting the inner read restores them too.
(let* ((enable-recursive-minibuffers t) (map (make-sparse-keymap))
       (resize-mini-windows nil) (mini (minibuffer-window)) (height (window-body-height mini))
       (minibuffer-setup-hook (cons (lambda () (window-resize mini 2)) minibuffer-setup-hook))
       (start (selected-window)) outer inner seen)
  (set-keymap-parent map minibuffer-local-map)
  (define-key map "!"
    (lambda ()
      (interactive)
      (setq outer (current-buffer))
      (let ((minibuffer-setup-hook
             (list (lambda ()
                     (setq inner (current-buffer))
                     (window-resize mini 1)
                     (push (list (minibuffer-depth) (minibufferp outer t)
                                 (innermost-minibuffer-p outer)
                                 (eq start (minibuffer-selected-window))
                                 (= (window-body-height mini) (+ height 3))) seen)))))
        (condition-case nil (push (read-string "Inner: " nil t) seen)
          (minibuffer-quit (push 'quit seen))))
      (push (list (minibuffer-depth) (eq outer (current-buffer))
                  (minibufferp inner t) (minibuffer-contents-no-properties)
                  (= (window-body-height mini) (+ height 2))) seen)))
  (unless (and (equal (mirimacs-test-read "a!x\r!\C-gb\r"
                                          (lambda () (read-from-minibuffer "Outer: " nil map nil t)))
                      "ab")
               (equal (nreverse seen) '((2 t nil t t) "x" (1 t nil "a" t)
                                        (2 t nil t t) quit (1 t nil "a" t)))
               (= height (window-body-height mini))
               (minibufferp inner) (zerop (minibuffer-depth)) (eq start (selected-window)))
    (error "Recursive minibuffer read failed")))

;; Window restoration also covers a nonlocal exit from a setup hook.
;; When disabled, explicitly sized windows keep their dimensions.
(dolist (restore '(t nil))
  (save-window-excursion
    (let* ((read-minibuffer-restore-windows restore) (resize-mini-windows nil)
           (mini (minibuffer-window)) (height (window-body-height mini))
           (below (split-window-below)) (windows (list (selected-window) below mini))
           (edges (mapcar #'window-edges windows))
           (minibuffer-setup-hook
            (list (lambda ()
                    (window-resize mini 2)
                    (delete-window below)
                    (throw 'leave 'done)))))
      (unless (and (eq (catch 'leave (mirimacs-test-read "" (lambda () (read-string "Resize: ")))) 'done)
                   (if restore
                       (and (window-live-p below) (equal edges (mapcar #'window-edges windows)))
                     (and (not (window-live-p below)) (= (window-body-height mini) (+ height 2)))))
        (error "Minibuffer window restoration failed with %S" restore)))))

;; An explicit recursive edit in a minibuffer doesn't start another
;; minibuffer. Only the original command loop can exit using RET.
(let ((map (make-sparse-keymap)) observed)
  (set-keymap-parent map minibuffer-local-map)
  (define-key map "!" #'recursive-edit)
  (define-key map "." #'exit-recursive-edit)
  (define-key map "?" (lambda () (interactive)
                        (push (list (recursion-depth) (minibuffer-depth)
                                    (minibuffer-innermost-command-loop-p)) observed)))
  (unless (and (equal (mirimacs-test-read
                       "x?!?.?." (lambda () (read-from-minibuffer "Edit: " nil map)))
                      "x")
               (equal observed '((1 1 t) (2 1 nil) (1 1 t)))
               (zerop (recursion-depth)))
    (error "Nested minibuffer command loop failed %S" observed)))

(let ((overriding-terminal-local-map (make-sparse-keymap))
      (unread-command-events nil)
      observed)
  (define-key overriding-terminal-local-map "n"
              (lambda () (interactive)
                (let ((executing-kbd-macro executing-kbd-macro)) (recursive-edit))))
  (define-key overriding-terminal-local-map "a" #'abort-recursive-edit)
  (define-key overriding-terminal-local-map "e" #'exit-recursive-edit)
  (define-key overriding-terminal-local-map "s"
              (lambda () (interactive) (throw 'exit "stop")))
  (define-key overriding-terminal-local-map "f"
              (lambda () (interactive)
                (throw 'exit (lambda () (push (recursion-depth) observed)
                               (exit-recursive-edit)))))
  (with-temp-buffer
    (let ((origin (current-buffer)))
      (unless (and (null (mirimacs-test-read "nf" #'recursive-edit))
                   (equal observed '(2)) (eq origin (current-buffer))
                   (condition-case nil (mirimacs-test-read "a" #'recursive-edit) (quit t))
                   (eq origin (current-buffer))
                   (condition-case err (mirimacs-test-read "s" #'recursive-edit)
                     (error (equal err '(error "stop"))))
                   (eq origin (current-buffer))
                   (zerop (recursion-depth))
                   (condition-case nil (exit-recursive-edit) (user-error t))
                   (condition-case nil (abort-recursive-edit) (user-error t)))
        (error "Recursive edit failed to restore depth or buffer %S" observed))))
  ;; C-g quits the current command. The handler sees the stopped macro
  ;; and can arrange to exit the still active command loop afterwards.
  (let ((command-error-function
         (lambda (data _context caller)
           (setq observed (list data (recursion-depth) executing-kbd-macro caller)
                 unread-command-events '(?e)))))
    (execute-kbd-macro "n\C-g")
    (unless (and (equal observed '((quit) 1 nil nil)) (zerop (recursion-depth)))
      (error "Recursive command error escaped the loop %S" observed))))

(defcustom mirimacs-test-option nil "An option for interactive argument tests." :type 'boolean)
(defun mirimacs-test-arguments (&rest args)
  (interactive "sWord: \nSSymbol: \nnNumber: \nXEval: \nxRead: \naFunction: \nCCommand: \nvVariable: \nMText: \nNPrefix: ")
  args)
(let ((current-prefix-arg 3) (command-history nil))
  (unless (equal (mirimacs-test-read
                  "x\rfoo\r42\r(+ 1 1)\r(* 6 7)\rcar\rforward-char\rmirimacs-test-option\rabc\r"
                  (lambda () (call-interactively 'mirimacs-test-arguments)))
                 '("x" foo 42 2 (* 6 7) car forward-char mirimacs-test-option "abc" 3))
    (error "Incorrect interactive arguments")))

(with-temp-buffer
  (insert "x")
  (goto-char (point-min))
  (let ((current-prefix-arg 3) (command-history nil) (minibuffer-history nil))
    (dolist (entry '((search-forward "MSearch: " 2)
                     (search-backward "MSearch backward: " 1)
                     (re-search-forward "sRE search: " 2)
                     (re-search-backward "sRE search backward: " 1)
                     (posix-search-forward "sPosix search: " 2)
                     (posix-search-backward "sPosix search backward: " 1)))
      (let* ((fn (symbol-function (car entry))) (spec (cadr entry))
             seen (minibuffer-setup-hook (list (lambda () (setq seen (minibuffer-prompt))))))
        (unless (and (commandp fn t)
                     (equal (interactive-form fn) (list 'interactive spec))
                     (= (mirimacs-test-read "x\r" (lambda () (call-interactively (car entry))))
                        (nth 2 entry) (point))
                     (equal seen (substring spec 1)))
          (error "Interactive search failed for %S with prompt %S" (car entry) seen))))))

(let ((use-short-answers nil) (yes-or-no-prompt "Confirm? ") (noninteractive nil)
      (yes-or-no-p-history nil) prompt)
  (let ((minibuffer-setup-hook (list (lambda () (setq prompt (minibuffer-prompt))))))
    (unless (and (mirimacs-test-read "YS\C-be\r" (lambda () (yes-or-no-p "Save?")))
                 (equal prompt "Save? Confirm? ")
                 (not (mirimacs-test-read "nO\r" (lambda () (yes-or-no-p "Save?\u2009"))))
                 (equal prompt "Save?\u2009Confirm? ")
                 (condition-case nil (yes-or-no-p 17) (wrong-type-argument t))
                 (let ((use-short-answers t))
                   (and (mirimacs-test-read "Y" (lambda () (yes-or-no-p "Save?")))
                        (not (mirimacs-test-read "n" (lambda () (yes-or-no-p "Save?"))))))
                 (zerop (minibuffer-depth)))
      (error "Long or short confirmation prompt failed"))))

(let ((coding-system-history nil))
  (unless (and (eq (mirimacs-test-read "\r" (lambda () (read-coding-system "Coding: " 'utf-8))) 'utf-8)
               (null (mirimacs-test-read "\r" (lambda () (read-coding-system "Coding: "))))
               (eq (mirimacs-test-read "\rutf-8-unix\r"
                                       (lambda () (read-non-nil-coding-system "Coding: ")))
                   'utf-8-unix)
               (null (call-interactively (lambda (name) (interactive "ZCoding: ") name)))
               (eq (mirimacs-test-read "utf-8-dos\r"
                                       (lambda ()
                                         (call-interactively (lambda (name) (interactive "zCoding: ") name))))
                   'utf-8-dos))
    (error "Reading a coding system or processing a coding-system argument failed")))
(unless (equal (mirimacs-test-read
                "x\r" (lambda () (read-string (make-string 4 ??) (make-string 2 ?a t))))
               "aax")
  (error "Minibuffer rejected generated strings"))

'minibuffer-ok
