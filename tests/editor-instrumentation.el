;;; editor-instrumentation.el --- Exercise stock instrumentation commands -*- lexical-binding: t; -*-

(defun miricl-tools-eval (form)
  (if miricl-slime (slime-eval form) (sly-eval form)))

(defun miricl-tools-wait (predicate description)
  (miricl-wait
   (lambda ()
     (when-let* ((debugger (miricl-debugger)))
       (error "%s raised %s" description (with-current-buffer debugger (buffer-string))))
     (funcall predicate))
   description))

(defun miricl-tools-popup (name action pattern)
  (let* ((old (get-buffer name))
         (tick (and old (buffer-chars-modified-tick old))))
    (funcall action)
    (miricl-tools-wait
     (lambda ()
       (when-let* ((buffer (get-buffer name)))
         (and (or (not (eq buffer old)) (/= tick (buffer-chars-modified-tick buffer)))
              (with-current-buffer buffer (string-match-p pattern (buffer-string))))))
     (format "%s displayed in %s" pattern name))
    (get-buffer name)))

(defun miricl-tools-meet (stage)
  (miricl-check-output
   (miricl-submit
    (format "(editor-instrumentation:meet :%s :%s %s)"
            (if miricl-slime "swank" "slynk") stage
            (if (equal (getenv "MIRICL_EDITOR_PAIRED") "true") "t" "nil")))
   ":SYNCHRONIZED"))

(defun miricl-dialog-toggle (name)
  (with-current-buffer miricl-repl
    (goto-char (point-max))
    (let ((start (point)))
      (unwind-protect
          (progn
            (insert name)
            (if miricl-slime (slime-trace-dialog-toggle-trace)
              (sly-trace-dialog-toggle-trace)))
        (delete-region start (point-max))))))

(defun miricl-tools-trace ()
  (dolist (name '("editor-instrumentation:calculate" "editor-instrumentation:delegate"))
    (miricl-dialog-toggle name))
  (miricl-tools-meet "installed")
  (miricl-check-output (miricl-submit "(editor-instrumentation:exercise 73)") ":VALUES-PRESERVED")
  (save-window-excursion
    (let ((dialog
           (miricl-tools-popup
            (if miricl-slime (slime-trace-dialog--buffer-name) (sly-trace-dialog--buffer-name))
            (lambda () (if miricl-slime (slime-trace-dialog t) (sly-trace-dialog t)))
            "2073")))
      (with-current-buffer dialog
        (dolist (text '("delegate" "calculate" "exited-non-locally"))
          (unless (string-match-p text (buffer-string))
            (error "Trace dialog lacks %s in %s" text (buffer-string))))
        (let ((traces (hash-table-values (if miricl-slime slime-trace-dialog--traces
                                           sly-trace-dialog--traces))))
          (unless (cl-some (if miricl-slime #'slime-trace-dialog--trace-parent
                             #'sly-trace-dialog--trace-parent) traces)
            (error "Expected a nested trace in %s" (buffer-string)))))))
  (switch-to-buffer miricl-repl)
  ;; The clients may have subscribed in either order. Removing one
  ;; subscription must leave the other operable.
  (when miricl-slime (slime-eval '(swank-trace-dialog:dialog-untrace-all)))
  (miricl-tools-meet "slime-removed")
  (unless miricl-slime
    (let ((count (sly-eval '(slynk-trace-dialog:report-total))))
      (miricl-check-output (miricl-submit "(editor-instrumentation:delegate 81)") "2081")
      (unless (> (sly-eval '(slynk-trace-dialog:report-total)) count)
        (error "Removing a SLIME trace disabled the SLY trace")))
    (sly-eval '(slynk-trace-dialog:dialog-untrace-all)))
  (miricl-tools-meet "removed")
  (miricl-tools-eval (if miricl-slime '(swank-trace-dialog:clear-trace-tree)
                       '(slynk-trace-dialog:clear-trace-tree)))
  (unless (zerop (miricl-tools-eval (if miricl-slime '(swank-trace-dialog:report-total)
                                      '(slynk-trace-dialog:report-total))))
    (error "Trace tree survived clearing"))
  (message "Trace dialog passed."))

(defun miricl-tools-profile ()
  (let ((name "editor-profile:profile-target"))
    (cl-labels
        ((ready (pattern)
           (miricl-tools-wait
            (lambda () (string-match-p pattern (format "%S" (slime-eval '(swank:profiled-functions)))))
            (concat "profiling " pattern)))
         (report (calls)
           (let ((start (with-current-buffer miricl-repl (point-max))))
             (slime-profile-report)
             (miricl-tools-wait
              (lambda ()
                (string-match-p (format "profile-target +%d calls +%s ticks" calls
                                        (if (zerop calls) "0" "[1-9][0-9]*"))
                                (miricl-output start)))
              "profile counters and elapsed guest ticks")
             (miricl-output start))))
      (slime-toggle-profile-fdefinition name)
      (ready "profile-target")
      (miricl-check-output (miricl-submit "(editor-profile:profile-driver 792)") "793" "791")
      (report 1)
      (slime-profile-reset)
      (report 0)
      (slime-toggle-profile-fdefinition name)
      (ready "^nil$")
      (slime-profile-by-substring "profile-target" "EDITOR-PROFILE")
      (ready "profile-target")
      (slime-profile-package "EDITOR-PROFILE" t nil)
      (ready "profile-driver")
      (miricl-check-output (miricl-submit "(editor-profile:profile-driver 201)") "202" "200")
      (unless (string-match-p "profiled caller .*profile-driver" (report 1))
        (error "Missing profile caller attribution"))
      (slime-unprofile-all)
      (ready "^nil$")))
  (message "Guest profiling passed."))

(defun miricl-tools-edit (server)
  (let* ((variable (format "editor-instrumentation:%s-value" server))
         (name (format "editor-instrumentation:%s-test" server))
         (package (upcase (concat server "-edit-test"))))
    (save-window-excursion
      (switch-to-buffer
       (miricl-tools-popup
        (format "*Edit %s*" variable)
        (lambda () (if miricl-slime (slime-edit-value variable) (sly-edit-value variable)))
        ":initial"))
      (erase-buffer)
      (insert "(:edited 1783)")
      (if miricl-slime (slime-edit-value-commit) (sly-edit-value-commit))
      (miricl-tools-wait (lambda () (not (get-buffer (format "*Edit %s*" variable))))
                         "edited value commit"))
    (switch-to-buffer miricl-repl)
    (miricl-check-output (miricl-submit variable) ":EDITED" "1783")
    (if miricl-slime (slime-toggle-trace-fdefinition name) (sly-toggle-trace-fdefinition name))
    (miricl-check-output (miricl-submit (format "(%s)" name)) "Enter" "Return" ":BEFORE")
    (miricl-check-output (miricl-submit (format "(defun %s () :after)" name)) (upcase server))
    (if miricl-slime (slime-untrace-all) (sly-untrace-all))
    (miricl-check-output (miricl-submit (format "(%s)" name)) ":AFTER")
    (if miricl-slime (slime-undefine-function name) (sly-undefine-function name))
    (miricl-tools-wait (lambda () (not (miricl-tools-eval `(cl:fboundp ',(intern name)))))
                       "undefining the edited function")
    (miricl-check-output (miricl-submit (format "(defpackage :%s (:export #:obsolete))" package))
                         package)
    (if miricl-slime (slime-unintern-symbol "OBSOLETE" package)
      (sly-unintern-symbol "OBSOLETE" package))
    (miricl-tools-wait (lambda () (not (miricl-tools-eval `(cl:find-symbol "OBSOLETE" ,package))))
                       "uninterning an exported symbol")
    (if miricl-slime (slime-delete-package package) (sly-delete-package package))
    (miricl-tools-wait (lambda () (miricl-tools-eval `(cl:null (cl:find-package ,package))))
                       "package deletion"))
  (unless miricl-slime
    ;; Pass back the exact specializers offered to the method picker.
    ;; Losing the colon would change the identity of the EQL object.
    (let* ((generic "editor-instrumentation:choose")
           (methods (sly-eval `(slynk:generic-method-specs ,generic))))
      (dolist (example '((":express" ":PRIORITY" ":express") ("1" ":INTEGER" "integer")))
        (let* ((call (format "(%s %s)" generic (car example)))
               (method (cl-find-if (lambda (spec)
                                     (string-match-p (nth 2 example) (downcase (caadr spec))))
                                   methods)))
          (cl-assert method)
          (miricl-check-output (miricl-submit call) (nth 1 example))
          (apply #'sly-remove-method generic method)
          (miricl-check-output (miricl-submit call) ":ORDINARY")))))
  (save-window-excursion
    (let ((buffer
           (miricl-tools-popup
            (if miricl-slime slime-threads-buffer-name (sly-buffer-name :threads :connection t))
            (if miricl-slime #'slime-list-threads #'sly-list-threads)
            "control")))
      (with-current-buffer buffer
        (unless (text-property-not-all (point-min) (point-max) 'thread-id nil)
          (error "No selectable thread in %s" (buffer-string))))))
  (switch-to-buffer miricl-repl)
  (message "Editing, redefinition and thread listing passed."))

(defun miricl-tools-disassemble (server)
  (save-window-excursion
    (dotimes (level 4)
      (let* ((name (format "%s-doubler" server))
             (filename (format "/%s-level-%d.lisp" server level))
             (result (miricl-tools-eval
                      `(,(if miricl-slime 'swank:compile-string-for-emacs 'slynk:compile-string-for-emacs)
                        ,(format "(defun %s (x) (* x 2))" name)
                        "disassembly" '((:position 1) (:line 1 1)) ,filename '((cl:debug . ,level))))))
        (unless (nth 2 result) (error "DEBUG %d compile failed %S" level result))
        (with-current-buffer
            (miricl-tools-popup
             (if miricl-slime (slime-buffer-name :description) (sly-buffer-name :description))
             (lambda () (if miricl-slime (slime-disassemble-symbol name) (sly-disassemble-symbol name)))
             "bytes")
          (unless (eq (> level 0) (and (string-match-p (regexp-quote filename) (buffer-string)) t))
            (error "Unexpected DEBUG %d locations in %s" level (buffer-string)))))))
  (message "Disassembly across DEBUG policies passed."))

(defun miricl-tools-stickers ()
  (save-window-excursion
    (with-temp-buffer
      (lisp-mode)
      (sly-mode 1)
      (switch-to-buffer (current-buffer))
      (insert "(defun cl-user::sticker-test (x) (values (+ x 9) (list :recorded x)))")
      (goto-char (point-min))
      (search-forward "(values")
      (goto-char (match-beginning 0))
      (sly-stickers-dwim 1)
      (let ((sticker (car (sly-stickers--stickers-at (point)))) recording)
        (unless sticker (error "SLY did not place a sticker"))
        (sly-stickers--compile-region-aware-of-stickers-1
         (point-min) (point-max)
         (lambda (_stickers result)
           (unless (cadr result) (error "Sticker compilation failed %S" result)))
         :sync t)
        (miricl-check-output (miricl-submit "(sticker-test 310)") "319" ":RECORDED")
        (sly-stickers-fetch)
        (miricl-tools-wait
         (lambda () (setq recording (button-get sticker 'sly-stickers--last-known-recording)))
         "sticker recording")
        (let ((values (sly-stickers--recording-value-descriptions recording)))
          (unless (and (= 2 (length values)) (equal "319" (car values))
                       (string-match-p ":recorded +310" (cadr values)))
            (error "Wrong sticker values in %S" recording)))
        (save-window-excursion
          (let ((buffer (miricl-tools-popup
                         (sly-buffer-name :inspector :connection t)
                         (lambda () (sly-stickers--inspect-recording
                                     (sly-stickers--sticker-id sticker) recording 1))
                         ":recorded")))
            (with-current-buffer buffer (sly-inspector-quit t))))
        (sly-stickers-clear-buffer-stickers)
        (sly-stickers-forget)
        (miricl-check-output (miricl-submit "(sticker-test 81)") "90" "81")
        (when (or (sly-eval '(slynk-stickers:fetch nil))
                  (not (zerop (sly-eval '(slynk-stickers:total-recordings)))))
          (error "Removed sticker still recording")))))
  (switch-to-buffer miricl-repl)
  (message "SLY sticker placement, compilation, recording, inspection and removal passed."))

(defun miricl-check-instrumentation ()
  (let ((server (if miricl-slime "swank" "slynk")))
    (miricl-tools-trace)
    (miricl-tools-edit server)
    (miricl-tools-disassemble server)
    (if miricl-slime (miricl-tools-profile) (miricl-tools-stickers))
    ;; The harness checks through the terminal that disconnect restores it.
    (miricl-dialog-toggle "editor-instrumentation:disconnect-target")))
