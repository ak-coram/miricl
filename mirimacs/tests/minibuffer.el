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
               (not (active-minibuffer-window)))
    (error "Minibuffer error or quit left the command loop in a bad state")))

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
