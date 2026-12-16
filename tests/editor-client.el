;;; editor-client.el --- Drive the pinned stock client -*- lexical-binding: t; -*-
;; Emacs -Q --batch -L vendor/slime -l slime -l tests/editor-client.el
;; Set HOME to a temporary directory to keep the REPL histories private.
(load-file "tests/editor-emacs.el")

(defun miricl-interaction ()
  ;; Use the client's asynchronous continuation and the actual REPL input
  ;; command. The first result cannot be obtained by echoing back the text.
  (let (reply)
    (if miricl-slime
        (slime-eval-async '(swank:ping 113) (lambda (x) (setq reply x)))
      (sly-eval-async '(slynk:ping 113) (lambda (x) (setq reply x))))
    (miricl-wait (lambda () (equal reply 113)) "asynchronous ping"))
  (when (getenv "MIRICL_EDITOR_PAIRED")
    (miricl-check-output
     (miricl-submit (format "(cl-user::editor-arrive :%s %s)"
                            (if miricl-slime "swank" "slynk")
                            (if (equal (getenv "MIRICL_EDITOR_PAIRED") "true") "t" "nil")))
     ":EDITOR-ATTACHED"))
  (let ((start (miricl-submit "(values (* 37 37) (+ 987 67))")))
    (miricl-check-output start "1369" "1054")
    (if miricl-slime
        (with-current-buffer miricl-repl
          (save-excursion
            (goto-char start)
            (search-forward "1369")
            (unless (slime-presentation-around-point (1- (point)))
              (error "The REPL value is missing its SLIME presentation"))))
      (let ((miricl-repl (sly-mrepl-new miricl-connection "second")))
        (miricl-wait #'miricl-prompt "second MREPL")
        (miricl-check-output (miricl-submit "(list * (package-name *package*))") "NIL" "COMMON-LISP-USER")
        (miricl-check-output (miricl-submit "(* 9 11)") "99")
        (kill-buffer miricl-repl))
      (switch-to-buffer miricl-repl)))
  (miricl-check-output (miricl-submit "(+ * (second /))") "2423")
  (miricl-check-output
   (miricl-submit "(progn (write-string (make-string 8192 :initial-element (code-char 955))) (terpri) (+ 21 21))")
   (make-string 8192 ?λ) "42")
  (miricl-submit "(format nil \"Received ~A\" (read-line))")
  (miricl-wait (lambda () (with-current-buffer miricl-repl
                          (if miricl-slime slime-repl-read-mode sly-mrepl--read-mark)))
               "the interactive read request")
  (miricl-check-output (miricl-submit "árvíz") "Received árvíz")
  (dolist (suite (split-string (or (getenv "MIRICL_EDITOR_CHECK") "") "," t))
    (unless (string-match-p "\\`[a-z-]+\\'" suite) (error "Invalid test name"))
    (load-file (concat "tests/editor-" suite ".el"))
    (with-current-buffer miricl-repl (funcall (intern (concat "miricl-check-" suite)))))
  (let ((package (if miricl-slime "MIRICL-SLIME-TEST" "MIRICL-SLY-TEST")))
    (miricl-check-output (miricl-submit (format "(defpackage :%s (:use :cl))" package)))
    (miricl-check-output (miricl-submit (format "(in-package :%s)" package)) package)
    (miricl-check-output (miricl-submit "(package-name *package*)") package))
  (let ((start (miricl-submit "(progn (format t \"Run~A~%\" 'ning) (finish-output) (loop))")))
    (miricl-wait (lambda () (string-match-p "RunNING" (miricl-output start))) "the busy loop")
    (with-current-buffer miricl-repl (if miricl-slime (slime-interrupt) (sly-interrupt)))
    (miricl-wait #'miricl-debugger "an interrupt stop")
    (with-current-buffer (miricl-debugger) (if miricl-slime (sldb-abort) (sly-db-abort)))
    (miricl-check-output start))
  (miricl-check-output (miricl-submit "(* 77 13)") "1001"))

(if miricl-slime (slime-setup) (sly-setup))
(add-hook (if miricl-slime 'slime-connected-hook 'sly-connected-hook) #'miricl-ready t)
(miricl-attach)
(miricl-interaction)
(miricl-disconnect)
(miricl-attach)
(miricl-check-output (miricl-submit "(+ 8 9)") "17")
(miricl-disconnect)
(message "Guest editor interaction passed.")
