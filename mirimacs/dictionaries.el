;;; Generate Quail libraries from GNU Emacs's pinned dictionary sources.  -*- lexical-binding: t; -*-

(load "international/titdic-cnv" nil t)

(defun mirimacs--quail-source (name encoding source)
  ;; tit-dic-convert and tit-miscdic-convert normally visit files using
  ;; the host Emacs's coding systems.  Supply the decoded buffer instead.
  (with-temp-buffer
    (insert source)
    (let ((dictionary (current-buffer)))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (if (string-match-p "\\.tit\\'" name)
              (let ((tit-encode encoding))
                (with-current-buffer dictionary
                  (goto-char (point-min))
                  (search-forward "\nBEGIN")
                  (forward-line 1)
                  (narrow-to-region (point-min) (point))
                  (tit-process-header name)
                  (widen)
                  (tit-process-body)
                  (generate-lisp-file-trailer name :inhibit-provide t :compile t :coding nil)))
            (let* ((slot (car (seq-filter (lambda (item) (equal (nth 2 item) name))
                                          tit-quail-misc-package-ext-info)))
                   (method (car slot)) (title (nth 1 slot)) (file (nth 4 slot)))
              (unless (eq (nth 3 slot) 'cn-gb-2312)
                (error "Unknown dictionary encoding in %s" name))
              (generate-lisp-file-heading file 'tit-miscdic-convert)
              (insert (format-message ";; Quail package `%s'\n" method)
                      ";;   Source dictionary file: " name "\n"
                      ";;   Copyright notice of the source file\n"
                      ";;------------------------------------------------------\n"
                      (nth 6 slot) "\n"
                      ";;------------------------------------------------------\n\n"
                      ";;; Code:\n\n(require 'quail)\n"
                      "(quail-define-package \"" method "\" \"Chinese-GB\" \"" title "\" t\n")
              (funcall (nth 5 slot) dictionary)
              (generate-lisp-file-trailer file :inhibit-provide t :compile t :coding nil))))
        (buffer-string)))))
