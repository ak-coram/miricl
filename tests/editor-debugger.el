;;; editor-debugger.el --- Exercise live SLDB and SLY-DB sessions -*- lexical-binding: t; -*-

(unless (fboundp 'miricl-compile-defun) (load-file "tests/editor-compilation.el"))
(unless (fboundp 'miricl-inspector-render) (load-file "tests/editor-inspector.el"))
(unless (fboundp 'miricl-help-command) (load-file "tests/editor-help.el"))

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

(defun miricl-debug-frame (&optional occurrence)
  (goto-char (point-min))
  (let ((case-fold-search t))
    (search-forward "Backtrace:")
    (search-forward (concat miricl-debug-prefix "probe") nil nil (or occurrence 1)))
  (backward-char)
  (if miricl-slime (sldb-frame-number-at-point)
    (sly-db-frame-number-at-point)))

(defun miricl-debug-restartable-p (frame)
  (if miricl-slime
      (sldb-frame-restartable-p (car (slime-eval `(swank:backtrace ,frame ,(1+ frame)))))
    (sly-db-frame-restartable-p (car (sly-eval `(slynk:backtrace ,frame ,(1+ frame)))))))

(defun miricl-debug-compile (source prefix &optional suffix)
  (switch-to-buffer source)
  (goto-char (point-min))
  (search-forward (concat "(defun " miricl-debug-prefix "probe" suffix " "))
  (let ((result (miricl-compile-defun prefix)))
    (unless (nth 2 result) (error "Could not compile debugger fixture %s" result))))

(defun miricl-debug-continue ()
  (if miricl-slime (sldb-continue) (sly-db-continue)))

(defun miricl-debug-source-extra ()
  (assq :show-frame-source (nth 2 (if miricl-slime sldb-condition sly-db-condition))))

(defun miricl-debug-location (frame)
  (if miricl-slime (slime-eval `(swank:frame-source-location ,frame))
    (sly-eval `(slynk:frame-source-location ,frame))))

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
    (cl-assert (not (miricl-debug-source-extra)))
    (let* ((frame (miricl-debug-frame))
           (location (miricl-debug-location frame)))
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
    (cl-assert (not (miricl-debug-source-extra)))
    ;; An optimized frame without a landing must remain stopped. The
    ;; cleanup counter below also proves the return expression never ran.
    (let ((frame (miricl-debug-frame))
          (form (format "(incf *%scleanups*)" miricl-debug-prefix)))
      (cl-assert (not (miricl-debug-restartable-p frame)))
      (dolist (failure
               (if miricl-slime
                   (list (slime-eval `(swank:restart-frame ,frame))
                         (slime-eval `(swank:sldb-return-from-frame ,frame ,form)))
                 (list (sly-eval `(slynk:restart-frame ,frame))
                       (sly-eval `(slynk:sly-db-return-from-frame ,frame ,form)))))
        (unless (string-match-p "Choose an active restart" failure)
          (error "Missing frame transfer diagnostic, got %S" failure))))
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

(defun miricl-debug-tags (&optional occurrence)
  (miricl-debug-frame occurrence)
  (mapcar
   #'upcase
   (if miricl-slime
       (nth 4 (sldb-frame-details))
     (let ((button (sly-db-frame-button-near-point)))
       (sly-db-show-frame-details button)
       (unwind-protect
           (cl-destructuring-bind (beg end) (sly-db-frame-details-region button)
             (cl-loop for pos = beg then (next-single-property-change pos 'catch-tag nil end)
                      while (< pos end)
                      when (get-text-property pos 'catch-tag) collect it))
         (sly-db-hide-frame-details button))))))

(defun miricl-debug-catches (source)
  (miricl-debug-compile source nil "-tags")
  (let ((start (miricl-submit (format "(%sprobe-tags 4)" miricl-debug-prefix))))
    (miricl-await-stop "Compare catch tags")
    ;; Optimized calls can own catches even without live lexical handles.
    (cl-assert (not (miricl-debug-restartable-p (miricl-debug-frame))))
    (let ((inner (miricl-debug-tags)) (outer (miricl-debug-tags 4)))
      (cl-assert (and (member ":INSIDE" inner) (not (member ":OUTSIDE" inner))))
      (cl-assert (and (member ":OUTSIDE" outer) (not (member ":INSIDE" outer)))))
    (cl-assert (member "NIL" (miricl-debug-tags 2)))
    (cl-assert (cl-some (lambda (tag) (string-match-p ":RING" tag)) (miricl-debug-tags 3)))
    (cl-assert (null (miricl-debug-tags 5)))
    (miricl-debug-continue)
    (miricl-debug-result start "(42 :CAUGHT)")))

(defun miricl-debug-setter (source)
  (let ((home (upcase (concat miricl-debug-prefix "place"))))
    (switch-to-buffer source)
    (goto-char (point-min))
    (search-forward "(defpackage ")
    (cl-assert (nth 2 (miricl-compile-defun nil)))
    (search-forward "(defun (setf ")
    (cl-assert (nth 2 (miricl-compile-defun '(4))))
    (let ((start (miricl-submit
                  (format "(let ((box (list 7)))
                             (funcall #'(setf %s::%sprobe-slot) 11 box)
                             (car box))" home miricl-debug-prefix))))
      (miricl-await-stop "Edit the setter")
      (let* ((frame (miricl-debug-frame))
             (package (if miricl-slime (slime-eval `(swank:frame-package-name ,frame))
                        (sly-eval `(slynk:frame-package-name ,frame))))
             (form "(catch :temporary (incf setter-total 5) (break \"Setter evaluation\"))"))
        (cl-assert (string-match-p "SETF" (upcase (thing-at-point 'line t))))
        (cl-assert (equal package home))
        (cl-assert (member ":SETTING" (miricl-debug-tags)))
        (if miricl-slime (sldb-eval-in-frame frame form package)
          (sly-db-eval-in-frame frame form package))
        (miricl-await-stop "Setter evaluation" 2)
        (miricl-debug-continue)
        (miricl-await-stop "Edit the setter")
        (let ((tags (miricl-debug-tags)))
          (cl-assert (and (member ":SETTING" tags) (not (member ":TEMPORARY" tags)))))
        (save-window-excursion
          (miricl-help-command :description
                               (if miricl-slime #'sldb-pprint-eval-in-frame
                                 #'sly-db-pprint-eval-in-frame)
                               (list frame "(list :total setter-total)" package) ":TOTAL" "23")))
      (miricl-debug-continue)
      (miricl-debug-result start "23"))))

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
      (cl-assert (miricl-debug-restartable-p frame))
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

(defun miricl-debug-transfers (source)
  (miricl-debug-compile source '(4) "-return")
  (let* ((log (concat "*" miricl-debug-prefix "cleanups*"))
         (start (miricl-submit
                 (format "(let ((%s nil)) (list (multiple-value-list (%sprobe-return 1)) %s))"
                         log miricl-debug-prefix log))))
    (miricl-await-stop "Choose the caller")
    (let ((frame (miricl-debug-frame 2))
          (form (format "(progn (push :evaluated %s) (break \"Resume the return\")
                               (values (+ local 1) :returned nil :end))" log)))
      (cl-assert (miricl-debug-restartable-p frame))
      (if miricl-slime (sldb-return-from-frame form) (sly-db-return-from-frame frame form)))
    (miricl-await-stop "Resume the return" 2)
    (miricl-debug-continue)
    (miricl-debug-result start "((42 :RETURNED NIL :END) (1 0 :EVALUATED))"))
  (miricl-debug-compile source '(4) "-retry")
  (let* ((log (concat "*" miricl-debug-prefix "cleanups*"))
         (start (miricl-submit
                 (format "(let ((%s (list 0)) (calls 0) (object (list :unique)))
                           (multiple-value-bind (result entry previous)
                               (%sprobe-retry (progn (incf calls) object))
                             (list (eq result object) calls entry previous %s)))"
                         log miricl-debug-prefix log))))
    (miricl-await-stop "Retry this call")
    (cl-assert (member ":INITIAL" (miricl-debug-tags)))
    (let ((frame (miricl-debug-frame)))
      (cl-assert (miricl-debug-restartable-p frame))
      (if miricl-slime (sldb-restart-frame) (sly-db-restart-frame frame)))
    (miricl-await-stop "Inspect the retry")
    (let ((tags (miricl-debug-tags)))
      (cl-assert (and (member ":RETRIED" tags) (not (member ":INITIAL" tags)))))
    (miricl-debug-continue)
    (miricl-debug-result start "(T 1 2 1 (2 2 1))")))

(defun miricl-debug-step ()
  (let ((name (concat "cl-user::" miricl-debug-prefix "probe")))
    (if miricl-slime (slime-eval `(swank:sldb-break ,name))
      (sly-eval `(slynk:sly-db-break ,name)))
    (let ((start (miricl-debug-command "handled")))
      (miricl-await-stop "Interpreter stopped")
      ;; A retry reaches the armed entry breakpoint as a fresh call.
      (let ((old miricl-stop-count) (frame (miricl-debug-frame)))
        (if miricl-slime (sldb-restart-frame) (sly-db-restart-frame frame))
        (miricl-await-stop "Interpreter stopped" 1 old)
        (cl-assert (= frame (miricl-debug-frame))))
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

(defun miricl-await-source (source text)
  ;; Both debuggers request the source asynchronously. Check the actual
  ;; window before advancing, without invoking the show-source command.
  (miricl-wait
   (lambda ()
     (when-let* ((window (get-buffer-window source)))
       (with-current-buffer source
         (save-excursion
           (goto-char (window-point window))
           (looking-at (regexp-quote text))))))
   (format "the debugger to show %s in %s" text (buffer-name source))))

(defun miricl-debug-source (source)
  (let* ((name (concat miricl-debug-prefix "probe-calls"))
         (filename (expand-file-name (concat name ".lisp"))))
    (switch-to-buffer source)
    (goto-char (point-min))
    (search-forward name)
    (let ((buffer-file-name filename))
      (cl-assert (nth 2 (miricl-compile-defun '(4)))))
    (goto-char (point-min))
    (switch-to-buffer miricl-repl)
    (delete-other-windows)
    (if miricl-slime (slime-eval `(swank:sldb-break ,name))
      (sly-eval `(slynk:sly-db-break ,name)))
    (let ((start (miricl-submit (format "(%s -12)" name))))
      (miricl-await-stop "Interpreter stopped")
      (miricl-await-source source (concat "(defun " name))
      (dolist (call '("(1+ " "(abs "))
        (let ((frame (miricl-debug-frame)) (old miricl-stop-count))
          (if miricl-slime (sldb-step) (sly-db-step frame))
          (miricl-await-stop "Interpreter stopped" 1 old)
          (miricl-await-source source call)))
      ;; Expire this revision while stopped. A later source request and
      ;; a new breakpoint must both respect the first-change notification.
      (if miricl-slime (slime-eval `(swank:buffer-first-change ,filename))
        (sly-eval `(slynk:buffer-first-change ,filename)))
      (cl-assert (eq :error (car (miricl-debug-location (miricl-debug-frame)))))
      (miricl-debug-continue)
      (miricl-debug-result start "13"))
    (let ((start (miricl-submit (format "(%s -14)" name))))
      (miricl-await-stop "Interpreter stopped")
      (cl-assert (not (miricl-debug-source-extra)))
      (miricl-debug-continue)
      (miricl-debug-result start "15"))
    (miricl-check-output
     (miricl-submit (format "(miricl-debugger:remove-breakpoint '%s)" name)))))

(defun miricl-check-debugger ()
  (let ((source (generate-new-buffer (concat miricl-debug-prefix "debugger δ.lisp")))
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
          (miricl-debug-catches source)
          (miricl-debug-setter source)
          (miricl-debug-transfers source)
          (miricl-debug-step)
          (miricl-debug-source source)
          (miricl-debug-compile source nil))
      (remove-hook hook #'miricl-count-stop)
      (kill-buffer source)))
  (switch-to-buffer miricl-repl)
  (message "Live debugger continuation, restarts, frame return and retry, stepping and lexical mutation passed."))
