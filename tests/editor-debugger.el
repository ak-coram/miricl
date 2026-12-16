;;; editor-debugger.el --- Exercise live SLDB and SLY-DB sessions -*- lexical-binding: t; -*-

(unless (fboundp 'miricl-compile-defun) (load-file "tests/editor-compilation.el"))
(unless (fboundp 'miricl-inspector-render) (load-file "tests/editor-inspector.el"))

(defvar miricl-stop-count 0)
(defconst miricl-debug-prefix (if miricl-slime "slime-editor-" "sly-editor-"))

(defun miricl-count-stop ()
  (setq miricl-stop-count (1+ miricl-stop-count)))

(defun miricl-break-level ()
  (if miricl-slime sldb-level sly-db-level))

(defun miricl-await-stop (condition &optional level previous)
  (miricl-wait
   (lambda ()
     (when-let* ((buffer (miricl-debugger)))
       (with-current-buffer buffer
         (and (or (not previous) (> miricl-stop-count previous))
              (eql (miricl-break-level) (or level 1))
              (string-match-p condition (buffer-string))))))
   condition)
  (switch-to-buffer (miricl-debugger)))

(defun miricl-debug-command (mode)
  (miricl-submit (format "(%sprobe :%s 79)" miricl-debug-prefix mode)))

(defun miricl-debug-frame ()
  (goto-char (point-min))
  (let ((case-fold-search t))
    (search-forward "Backtrace:")
    (search-forward (concat miricl-debug-prefix "probe")))
  (backward-char)
  (if miricl-slime (sldb-frame-number-at-point)
    (sly-db-frame-number-at-point)))

(defun miricl-debug-compile (source prefix)
  (switch-to-buffer source)
  (goto-char (point-min))
  (search-forward "(defun ")
  (let ((result (miricl-compile-defun prefix)))
    (unless (nth 2 result) (error "Could not compile debugger fixture %s" result))))

(defun miricl-debug-continue ()
  (if miricl-slime (sldb-continue) (sly-db-continue)))

(defun miricl-debug-result (start &rest expected)
  ;; MREPL has a working prompt at each debugger level. Wait for the
  ;; top-level prompt as well as the debugger buffer to go away.
  (miricl-wait
   (lambda ()
     (and (not (miricl-debugger))
          (when-let* ((prompt (miricl-prompt)))
            (and (> prompt start)
                 (or miricl-slime
                     (/= (with-current-buffer miricl-repl (char-after prompt)) ?\[))))))
   "the top-level prompt after continuing")
  (apply #'miricl-check-output start expected))

(defun miricl-debug-inspect (command value)
  (let ((miricl-inspector-owner (miricl-debugger)))
    (miricl-inspector-render command value)
    (miricl-inspector-close)
    (switch-to-buffer miricl-inspector-owner)))

(defun miricl-default-debugger (source)
  (let ((old miricl-stop-count))
    (miricl-check-output (miricl-debug-command "handled") ":HANDLED")
    (cl-assert (= old miricl-stop-count)))
  (let ((start (miricl-debug-command "ask")))
    (miricl-await-stop "Need a replacement")
    (let* ((frame (miricl-debug-frame))
           (location (if miricl-slime
                         (slime-eval `(swank:frame-source-location ,frame))
                       (sly-eval `(slynk:frame-source-location ,frame)))))
      (unless (and (equal (nth 1 location) (list :buffer (buffer-name source)))
                   (with-current-buffer source
                     (save-excursion
                       (if miricl-slime (slime-location-offset location)
                         (sly-location-offset location))
                       (unless (looking-at "(defun ") (beginning-of-defun))
                       (looking-at (concat "(defun " miricl-debug-prefix "probe")))))
        (error "No source for debugger fixture frame %s, got %S" frame location)))
    (let ((name (concat "cl-user::" miricl-debug-prefix "probe")))
      (save-window-excursion
        (if miricl-slime (slime-edit-definition name) (sly-edit-definition name))
        (unless (and (eq (current-buffer) source)
                     (looking-at (concat "(defun " miricl-debug-prefix "probe")))
          (error "M-. did not reach %s from the debugger" name))))
    (miricl-debug-inspect (if miricl-slime #'sldb-inspect-condition #'sly-db-inspect-condition)
                          "SIMPLE-ERROR")
    (let ((restart (cl-position-if
                    (lambda (item) (string-match-p "SUPPLY-VALUE" (car item)))
                    (if miricl-slime sldb-restarts sly-db-restarts))))
      (unless restart (error "Missing SUPPLY-VALUE restart"))
      ;; The stock minibuffer reads the replacement from Emacs's stdin.
      (if miricl-slime (sldb-invoke-restart restart) (sly-db-invoke-restart restart)))
    (miricl-debug-result start "173"))
  (let ((start (miricl-debug-command "break")))
    (miricl-await-stop "Continue this break")
    (miricl-debug-continue)
    (miricl-debug-result start ":CONTINUED"))
  (let ((start (miricl-debug-command "break")))
    (miricl-await-stop "Continue this break")
    (if miricl-slime (sldb-abort) (sly-db-abort))
    (miricl-debug-result start))
  (miricl-check-output
   (miricl-submit (format "(when (= 4 *%scleanups*) :cleaned)" miricl-debug-prefix))
   ":CLEANED"))

(defun miricl-debug-locals ()
  (if miricl-slime
      ;; SLDB's final window adjustment asserts pixel visibility, which
      ;; Emacs -batch cannot supply. Use the same fetch and render functions.
      (cl-destructuring-bind (_start _end frame locals _catches) (sldb-frame-details)
        (with-temp-buffer
          (sldb-insert-locals locals "" frame)
          (buffer-string)))
    (sly-db-show-frame-details (sly-db-frame-button-near-point))
    (buffer-string)))

(defun miricl-live-debugger ()
  (let ((start (miricl-debug-command "scope")))
    (miricl-await-stop "Inspect the captured score")
    (let ((frame (miricl-debug-frame)))
      (if miricl-slime
          (let ((call (slime-eval `(swank/backend::frame-call ,frame))))
            (unless (string-match-p ":SCOPE 79" (upcase call))
              (error "Incomplete SLDB call %S" call)))
        (cl-assert (equal (sly-eval `(cl:multiple-value-list
                                      (slynk-backend:frame-arguments ,frame)))
                          '(:scope 79))))
      (dolist (failure
               (if miricl-slime
                   (list (slime-eval `(swank:restart-frame ,frame))
                         (slime-eval `(swank:sldb-return-from-frame ,frame "0")))
                 (list (sly-eval `(slynk:restart-frame ,frame))
                       (sly-eval `(slynk:sly-db-return-from-frame ,frame "0")))))
        (unless (string-match-p "Choose an active restart" failure)
          (error "Missing frame transfer diagnostic, got %S" failure)))
      (let ((locals (miricl-debug-locals)))
        (unless (string-match-p "SCORE.*79" (upcase locals))
          (error "Live SCORE binding missing from %s" locals)))
      (miricl-debug-frame)
      (miricl-debug-inspect
       (lambda () (if miricl-slime (sldb-inspect-in-frame "score")
                    (sly-db-inspect-in-frame frame "score")))
       "Value: 79")
      (let ((form "(progn (setf score 314) (break \"Nested editor break\") score)"))
        (if miricl-slime (sldb-eval-in-frame frame form "CL-USER")
          (sly-db-eval-in-frame frame form "CL-USER")))
      (miricl-await-stop "Nested editor break" 2)
      (miricl-debug-continue)
      (miricl-await-stop "Inspect the captured score")
      (miricl-debug-frame)
      (miricl-debug-inspect
       (lambda () (if miricl-slime (sldb-inspect-in-frame "score")
                    (sly-db-inspect-in-frame frame "score")))
       "Value: 314")
      (miricl-debug-continue)
      (miricl-debug-result start "314")
      (miricl-check-output
       (miricl-submit
        (format "(handler-case (%s:frame-source-location %d) (control-error () :expired))"
                (if miricl-slime "swank" "slynk") frame))
       ":EXPIRED"))))

(defun miricl-debug-step ()
  (let ((name (concat "cl-user::" miricl-debug-prefix "probe")))
    (if miricl-slime (slime-eval `(swank:sldb-break ,name))
      (sly-eval `(slynk:sly-db-break ,name)))
    (let ((start (miricl-debug-command "handled")))
      (miricl-await-stop "Interpreter stopped")
      (miricl-debug-frame)
      (miricl-debug-continue)
      (miricl-debug-result start ":HANDLED"))
    (miricl-check-output
     (miricl-submit (format "(miricl-debugger:remove-breakpoint '%s)" name))))
  (let ((start (miricl-debug-command "step")))
    (miricl-await-stop "Start stepping")
    (dolist (operation '(into over out))
      (let ((old miricl-stop-count)
            (frame (miricl-debug-frame)))
        (pcase operation
          ('into (if miricl-slime (sldb-step) (sly-db-step frame)))
          ('over (if miricl-slime (sldb-next) (sly-db-next frame)))
          ('out (if miricl-slime (sldb-out) (sly-db-out frame))))
        (miricl-await-stop "Interpreter stopped" 1 old)))
    (miricl-debug-continue)
    (miricl-debug-result start "92")))

(defun miricl-check-debugger ()
  (let ((source (generate-new-buffer "live debugger δ.lisp"))
        (hook (if miricl-slime 'sldb-hook 'sly-db-hook)))
    (add-hook hook #'miricl-count-stop)
    (unwind-protect
        (save-window-excursion
          (miricl-check-output
           (miricl-submit (format "(defparameter *%scleanups* 0)" miricl-debug-prefix)))
          (switch-to-buffer source)
          (lisp-mode)
          (if miricl-slime (slime-mode 1) (sly-mode 1))
          (insert-file-contents "tests/fixtures/editor-debugger.lisp")
          (goto-char (point-min))
          (while (search-forward "editor-" nil t) (replace-match miricl-debug-prefix t t))
          (unless miricl-slime
            (goto-char (point-min))
            (search-forward "swank::")
            (replace-match "slynk::" t t))
          (miricl-debug-compile source nil)
          (miricl-default-debugger source)
          (miricl-debug-compile source '(4))
          (miricl-live-debugger)
          (miricl-debug-step)
          (miricl-debug-compile source nil))
      (remove-hook hook #'miricl-count-stop)
      (kill-buffer source)))
  (switch-to-buffer miricl-repl)
  (message "Live debugger continuation, restarts, stepping and lexical mutation passed."))
