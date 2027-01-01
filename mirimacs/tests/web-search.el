;;; Keep the GNU Isearch state stack while Chromium owns the matches.  -*- lexical-binding: t; -*-

(defvar mirimacs-test-find-requests)
(defvar mirimacs-test-find-index)
(defvar mirimacs-test-find-stop)
(let ((mirimacs-test-find-requests nil)
      (mirimacs-test-find-index 0)
      (mirimacs-test-find-stop nil)
      (search-ring nil)
      (search-upper-case t)
      (case-fold-search t))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "https://example.org/")
      (goto-char (point-min))
      (setq-local mirimacs-web--view
                  (js-object
                   "beginFind" #'ignore
                   "find"
                   (lambda (text backward exact)
                     (push (list text backward exact) mirimacs-test-find-requests)
                     (setq mirimacs-test-find-index
                           (cond ((equal text "az") 0)
                                 ((equal mirimacs-test-find-index 0) 1)
                                 (t (- 3 mirimacs-test-find-index))))
                     (js-object "canceled" nil
                                "numberOfMatches" (if (zerop mirimacs-test-find-index) 0 2)
                                "activeMatchOrdinal" mirimacs-test-find-index))
                   "stopFinding" (lambda (action) (setq mirimacs-test-find-stop action))))
      (mirimacs-web--isearch-setup)
      (unwind-protect
          (progn
            (isearch-mode t)
            (isearch-process-search-string "a" "a")
            (unless (and isearch-success (equal isearch-message-suffix-add " [1/2]"))
              (error "First guest match lost"))
            (isearch-repeat-forward)
            (unless (equal isearch-message-suffix-add " [2/2]") (error "Guest did not advance"))
            (isearch-repeat-backward)
            (unless (and (equal (car mirimacs-test-find-requests) '("a" t nil))
                         (equal isearch-message-suffix-add " [1/2]"))
              (error "Guest did not reverse"))
            (isearch-process-search-string "z" "z")
            (when isearch-success (error "Missing text matched in the page"))
            (isearch-abort)
            (unless (and isearch-success (equal isearch-string "a")
                         (equal isearch-message-suffix-add " [1/2]"))
              (error "C-g did not restore the last successful search"))
            (isearch-exit)
            (unless (and (equal (car search-ring) "a") (equal mirimacs-test-find-stop "keep"))
              (error "Lost search history or selection"))
            (isearch-mode nil)
            (isearch-process-search-string "A" "A")
            (unless (equal (car mirimacs-test-find-requests) '("A" t t))
              (error "Case-sensitive search did not reach Chromium"))
            (condition-case nil (isearch-abort) (quit nil))
            (unless (equal mirimacs-test-find-stop "clear") (error "C-g did not clear the page"))
            ;; Renderer exit can race an Isearch command.
            (isearch-mode t)
            (setq mirimacs-web--view nil)
            (isearch-process-search-string "lost" "lost")
            (when isearch-success (error "Dead guest matched")))
        (when isearch-mode (isearch-done t))))))
'web-search-ok
