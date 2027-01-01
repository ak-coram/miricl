;;; Use GNU Inferior Lisp with the running miricl VM.  -*- lexical-binding: t; -*-

;; Reserve a selector distinct from the external "miricl" executable.
;; Leave an existing program choice alone when inf-lisp loads.
(defvar inferior-lisp-program ":miricl")
(defvar inferior-lisp-buffer)
(defvar mirimacs--lisp-process nil)
(defvar-local mirimacs--previous-lisp-target nil)

(defun mirimacs--restore-lisp-target (repl)
  (when mirimacs--previous-lisp-target
    (when (eq inferior-lisp-buffer repl)
      (if (car mirimacs--previous-lisp-target)
          (setq inferior-lisp-buffer (cdr mirimacs--previous-lisp-target))
        (kill-local-variable 'inferior-lisp-buffer)))
    (kill-local-variable 'mirimacs--previous-lisp-target)))

(defun mirimacs--lisp-sentinel (process _event)
  (when (and (eq process mirimacs--lisp-process) (not (process-live-p process)))
    (setq mirimacs--lisp-process nil)
    (let ((repl (process-buffer process)))
      (when (eq (default-value 'inferior-lisp-buffer) repl)
        (setq-default inferior-lisp-buffer nil))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer (mirimacs--restore-lisp-target repl))))))

(defun mirimacs--start-lisp ()
  ;; comint-exec would start an external program or socket. Attach the
  ;; existing in-memory process to the ordinary Comint filter instead.
  (with-current-buffer (generate-new-buffer "*miricl*")
    (let (process)
      (unwind-protect
          (progn
            (inferior-lisp-mode)
            (setq-local inferior-lisp-buffer (current-buffer))
            (setq-local comint-ptyp nil)
            (setq process (mirimacs--inferior-lisp-process))
            (set-process-buffer process (current-buffer))
            (set-process-filter process #'comint-output-filter)
            (set-process-sentinel process #'mirimacs--lisp-sentinel)
            (run-hooks 'comint-exec-hook)
            (setq mirimacs--lisp-process process))
        (unless (and process (eq process mirimacs--lisp-process))
          (kill-buffer (current-buffer)))))))

(defun mirimacs--lisp-buffer ()
  "Return the inferior buffer for the editor VM, starting it on demand."
  (require 'inf-lisp)
  (unless (process-live-p mirimacs--lisp-process) (mirimacs--start-lisp))
  (process-buffer mirimacs--lisp-process))

(defun miricl ()
  "Open an inferior Common Lisp REPL in the running editor VM.
Evaluations have the editor's privileges.  From a Lisp source buffer
use C-M-x for a definition, C-x C-e for the last expression or C-c C-r
for a region.  If using an external Lisp, select miricl only for this
source buffer until the REPL closes."
  (interactive)
  (let ((repl (mirimacs--lisp-buffer)))
    (cond ((eq inferior-lisp-buffer repl))
          ((and (equal inferior-lisp-program ":miricl")
                (not (local-variable-p 'inferior-lisp-buffer))
                (not (comint-check-proc inferior-lisp-buffer)))
           (setq-default inferior-lisp-buffer repl))
          ((derived-mode-p 'lisp-mode)
           (setq mirimacs--previous-lisp-target
                 (cons (local-variable-p 'inferior-lisp-buffer) inferior-lisp-buffer))
           (setq-local inferior-lisp-buffer repl)))
    (pop-to-buffer repl '(nil (category . comint)))))

(defun mirimacs--run-lisp (original command)
  (if (and (equal command ":miricl") (not (comint-check-proc "*inferior-lisp*")))
      (miricl)
    (when (process-live-p mirimacs--lisp-process)
      (mirimacs--restore-lisp-target (process-buffer mirimacs--lisp-process)))
    (funcall original command)))

(with-eval-after-load 'inf-lisp
  (advice-add 'inferior-lisp :around #'mirimacs--run-lisp))
