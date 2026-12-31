;;; Editor source evaluation in GNU Emacs 31.1 and mirimacs. -*- lexical-binding: t; -*-

(defun mirimacs-evaluation-check (ok name)
  (if (not ok) (error "Evaluation test failed: %s" name)))

(defvar mirimacs-eval-result nil)

;; A bare defvar is local to the source file under lexical binding.
;; Info-menu uses this pattern to pass the active buffer to completion.
(defvar mirimacs-eval-menu)
(defun mirimacs-eval-candidates () mirimacs-eval-menu)
(defun mirimacs-eval-command (answer)
  (interactive (list (let ((mirimacs-eval-menu :local)) (mirimacs-eval-candidates))))
  answer)
(defalias 'mirimacs-eval-alias #'mirimacs-eval-command)
(unless (and (eq (call-interactively 'mirimacs-eval-alias) :local)
             (not (boundp 'mirimacs-eval-menu)))
  (error "Lost the interactive form's local declaration"))
(let ((fn (eval '(lambda (x)
                   (interactive (list (let ((mirimacs-dynamic-arg :dynamic))
                                        (symbol-value 'mirimacs-dynamic-arg))))
                   x)
                nil)))
  (unless (eq (call-interactively fn) :dynamic)
    (error "Interactive form lost dynamic binding")))
(let* ((env (list (cons 'position 14) t))
       (fn (make-interpreted-closure '(n) '((list n position)) env nil
                                     '(interactive (list (setq position (1+ position)))))))
  (unless (and (equal (call-interactively fn) '(15 15))
               (equal (cdar env) 15))
    (error "Interactive form lost its explicit lexical environment")))

;; GNU's eval-and-compile expands via eval in the current lexical scope.
;; A declaration without an initializer must survive that round trip.
(defvar mirimacs-eval-local)
(defun mirimacs-read-local () mirimacs-eval-local)
(eval-and-compile
  (defun mirimacs-bind-local ()
    (let ((mirimacs-eval-local 8)) (mirimacs-read-local))))
(mirimacs-evaluation-check
 (and (= (mirimacs-bind-local) 8)
      (not (boundp 'mirimacs-eval-local))
      (not (special-variable-p 'mirimacs-eval-local))
      (not (eval '(let ((mirimacs-eval-local 9)) (boundp 'mirimacs-eval-local)) t)))
 'local-special)

(let ((standard-input "42"))
  (mirimacs-evaluation-check (= (read) (read nil) 42) 'string-input))

(with-temp-buffer
  (insert " (λ 2) 3 ) 4 (5)")
  (goto-char 1)
  (let ((standard-input (current-buffer))
        (cursor (point-marker)))
    (mirimacs-evaluation-check
     (and (equal (read) '(λ 2)) (= (point) 7)
          (= (read (current-buffer)) 3) (= (point) 9)
          (condition-case nil (read) (invalid-read-syntax t))
          (= (point) 11) (= (read) 4))
     'buffer-input)
    (narrow-to-region (point) (1- (point-max)))
    (mirimacs-evaluation-check
     (and (equal (read cursor) '(λ 2)) (= (marker-position cursor) 7)
          (= (point) (point-min))
          (condition-case err (read) (end-of-file (eq (cadr err) (current-buffer))))
          (= (point) (point-max)))
     'marker-and-restriction)
    (widen)
    (mirimacs-evaluation-check
     (and (= (read cursor) 3) (= (marker-position cursor) 9))
     'resume-reading)))

(with-temp-buffer
  ;; An unmarked file is dynamic even if its caller is lexical.
  (setq buffer-file-name "/mirimacs-unmarked.el")
  (insert "(let ((mirimacs-inner 17))"
          " (setq mirimacs-eval-result (list lexical-binding (boundp 'mirimacs-inner))))")
  (goto-char 4)
  (let ((warning-inhibit-types '((files missing-lexbind-cookie))))
    (mirimacs-evaluation-check
     (and (not (eval-buffer)) (= (point) 4)
          (equal mirimacs-eval-result '(nil t))) 'unmarked)))

(with-temp-buffer
  (insert ";; -*- lexical-binding: t; -*-\n"
          "(defun mirimacs-eval-function (x) (lambda () (+ x 2)))\n"
          "(setq mirimacs-eval-result"
          " (list lexical-binding (funcall (mirimacs-eval-function 40))"
          " (point) (car (last current-load-list)) (eq standard-input (current-buffer))))")
  (goto-char 2)
  (let ((path "/mirimacs-lexical.el"))
    (mirimacs-evaluation-check
     (and (not (eval-buffer (buffer-name) nil path)) (= (point) 2)
          (equal mirimacs-eval-result (list t 42 (point-max) path t))
          (member '(defun . mirimacs-eval-function) (cdr (assoc path load-history))))
     'cookie)))

(with-temp-buffer
  (setq-local lexical-binding t)
  (insert "λ🙂\nnot code: ")
  (let ((start (point)))
    (insert "(setq mirimacs-eval-result (let ((x 12)) (lambda () x)))")
    (let ((end (point-marker)))
      (insert " )")
      (goto-char 3)
      (mirimacs-evaluation-check
       (and (not (eval-region start end)) (= (point) 3)
            (= (funcall mirimacs-eval-result) 12)) 'region)
      (mirimacs-evaluation-check
       (condition-case nil (eval-region 1 (1+ (point-max))) (args-out-of-range t))
       'invalid-end))))

(with-temp-buffer
  (insert "(+ 1 1) (* 2 3)")
  (let ((out nil))
    (eval-region 1 (point-max) (lambda (code) (setq out (cons code out))))
    (mirimacs-evaluation-check
     (and (equal (reverse out) '(10 50 10 10 54 10))
          (equal (list (car values) (cadr values)) '(6 2))) 'stream)))

(defun mirimacs-eval-reader (input)
  (unless (and (eq input standard-input) (eq input (car eval-buffer-list))
               (memq (char-after) '(?4 ?2)))
    (error "Reader called on the wrong input or between forms"))
  `(push (list ,(read) (point) (point-max) lexical-binding) mirimacs-eval-result))

(with-temp-buffer
  (setq-local lexical-binding t)
  (insert "ignored\n")
  (let ((start (point)) (load-read-function #'read) (mirimacs-eval-result nil))
    (insert "(setq load-read-function #'mirimacs-eval-reader)\n; skip\n40 2 ; end")
    (narrow-to-region start (point))
    (goto-char start)
    (eval-buffer)
    (mirimacs-evaluation-check
     (and (= (point) start) (equal (mapcar #'car mirimacs-eval-result) '(2 40))
          (nth 3 (car mirimacs-eval-result))) 'reader-change)))

(with-temp-buffer
  (setq-local lexical-binding nil)
  (insert "; skip\n40 2 ; end\n")
  (let ((end (point)) (mirimacs-eval-result nil)
        (load-read-function (lambda (_) (error "Reader failed"))))
    (insert ")")
    (goto-char 2)
    (mirimacs-evaluation-check
     (and (condition-case nil (eval-region 1 end) (error t))
          (= (point) 2) (> (point-max) end)
          (not (eval-region 1 end nil #'mirimacs-eval-reader))
          (equal mirimacs-eval-result `((2 2 ,(point-max) nil) (40 2 ,(point-max) nil))))
     'reader-recovery)))

(with-temp-buffer
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result (current-buffer))")
  (let ((source (current-buffer)))
    (with-temp-buffer
      (insert "caller")
      (eval-buffer source)
      (mirimacs-evaluation-check
       (and (eq mirimacs-eval-result (current-buffer)) (= (point) 7)) 'source-buffer))))

(with-temp-buffer
  (insert ";; -*- lexical-binding: t; -*-\n(+ 1 4)\n(")
  (goto-char 2)
  (mirimacs-evaluation-check
   (and (condition-case nil (eval-buffer) (end-of-file t)) (= (point) 2)) 'incomplete)
  (erase-buffer)
  (insert ";; -*- lexical-binding: t; -*-\n(princ \"abc\")")
  (let ((source (current-buffer)))
    (with-temp-buffer
      (eval-buffer source (current-buffer))
      (mirimacs-evaluation-check
       (equal (buffer-string) "abc\n\"abc\"\n") 'stream-buffer))))

(with-temp-buffer
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result 'before-error) (error \"stop\")"
          "(setq mirimacs-eval-result 'after-error)")
  (goto-char 2)
  (mirimacs-evaluation-check
   (and (condition-case nil (eval-buffer) (error t))
        (= (point) 2) (eq mirimacs-eval-result 'before-error)) 'failure)
  (erase-buffer)
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result 'recovered)")
  (eval-buffer)
  (mirimacs-evaluation-check (eq mirimacs-eval-result 'recovered) 'recovery))

(with-temp-buffer
  (insert "(error \"earlier form\")\n;; comment\n(+ 41 (length \")\"))")
  (let ((end (point)))
    (mirimacs-evaluation-check
     (and (= (eval-last-sexp '(4)) 42)
          (equal (buffer-substring end (point)) "42")) 'last-form)))

(defun mirimacs-test-stack-inner (item)
  (let ((fn (lambda (evaluated name args flags)
              (throw 'first (list evaluated name args flags)))))
    (unless (and (equal (backtrace-frame 0 'mirimacs-test-stack-alias)
                        (list t 'mirimacs-test-stack-inner item))
                 (equal (backtrace-frame 0 '(1 . mirimacs-test-stack-inner))
                        '(t mirimacs-test-stack-outer))
                 (equal (catch 'first (mapbacktrace fn 'mirimacs-test-stack-inner))
                        (list t 'mirimacs-test-stack-inner (list item) nil))
                 (condition-case err (backtrace-frame -1)
                   (wrong-type-argument (eq (cadr err) 'wholenump))))
      (error "Backtrace aliases or frame offsets differed"))))
(defalias 'mirimacs-test-stack-alias 'mirimacs-test-stack-inner)
(defun mirimacs-test-stack-outer () (mirimacs-test-stack-inner 7))
(mirimacs-test-stack-outer)

(defun mirimacs-test-declared-modes ()
  (declare (modes dired-mode)) (interactive))
(defun mirimacs-test-extended-modes (&optional arg)
  (interactive "P" dired-mode text-mode) arg)
(let ((alias (make-symbol "modes"))
      (auto (make-symbol "auto"))
      (void (make-symbol "missing")))
  (fset alias 'mirimacs-test-extended-modes)
  (autoload auto "missing" nil '(foo-mode))
  (put void 'command-modes '(invalid))
  (unless (and (equal (command-modes 'mirimacs-test-declared-modes) '(dired-mode))
               (equal (command-modes alias) '(dired-mode text-mode))
               (equal (interactive-form alias) '(interactive "P"))
               (equal (command-modes auto) '(foo-mode))
               (autoloadp (symbol-function auto))
               (not (command-modes void))
               (not (command-modes 'car)))
    (error "Lost command mode metadata or loaded an autoload"))
  (put alias 'command-modes '(org-mode))
  (unless (equal (command-modes alias) '(org-mode))
    (error "Alias command modes did not take precedence")))

(define-minor-mode mirimacs-test-minor-mode "Exercise command filtering.")
(defun mirimacs-test-minor-command () (interactive nil mirimacs-test-minor-mode))
(with-temp-buffer
  (unless (and (local-variable-p 'local-minor-modes)
               (not (command-completion-using-modes-p 'mirimacs-test-minor-command
                                                       (current-buffer))))
    (error "Unexpected minor modes in new buffer"))
  (mirimacs-test-minor-mode 1)
  (unless (command-completion-using-modes-p 'mirimacs-test-minor-command (current-buffer))
    (error "Missing active minor-mode command"))
  (with-temp-buffer
    (when (command-completion-using-modes-p 'mirimacs-test-minor-command (current-buffer))
      (error "Minor mode escaped its buffer")))
  (mirimacs-test-minor-mode -1)
  (when (command-completion-using-modes-p 'mirimacs-test-minor-command (current-buffer))
    (error "Inactive minor-mode command still offered")))

(defvar mirimacs-eval-wide nil)
(with-temp-buffer
  (let ((text (string #xfffd #x110000 #x200000 #x3fff80 #x3fffff ?λ)))
    (insert "\"")
    (insert text)
    (insert "\"")
    (goto-char 1)
    (unless (and (equal text (read (current-buffer))) (= (point) (point-max)))
      (error "Reading extended text from a buffer failed"))
    (goto-char 1)
    (insert "(setq mirimacs-eval-wide ")
    (goto-char (point-max))
    (insert ")")
    (eval-region (point-min) (point-max))
    (unless (equal mirimacs-eval-wide text)
      (error "Evaluating extended text from a buffer failed"))))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 34 192 128 193 191 34))
  (goto-char 1)
  (unless (equal (read (current-buffer)) (unibyte-string 192 128 193 191))
    (error "Reading a raw byte literal changed high bytes")))

(let* ((name (make-string 11 ?k t))
       (file (make-string 8 ?f))
       (load-history nil))
  (with-current-buffer (get-buffer-create name)
    (unwind-protect
        (progn
          (insert ";;; -*- lexical-binding: t; -*-\n(defun mirimacs-eval-generated () 42)")
          (eval-buffer name nil file)
          (unless (and (= 42 (mirimacs-eval-generated))
                       (assoc "ffffffff" load-history))
            (error "Generated name missing from eval-buffer history")))
      (fmakunbound 'mirimacs-eval-generated)
      (kill-buffer (current-buffer)))))

'evaluation-ok
