;;; On-demand keyword highlighting for single-line Lisp forms.  -*- lexical-binding: t; -*-
(mirimacs--load-highlighting)

;; The interactive image has no major-mode setup yet. Let the original
;; font-lock compiler and search loop handle this small set of rules.
(defvar mirimacs-highlight-keywords
  '(("\\(;[^\n]*\\)\\|\\(\"\\(?:[^\"\\\n]\\|\\\\.\\)*\"\\)"
     (1 font-lock-comment-face nil t)
     (2 font-lock-string-face nil t))
    ("(\\(defun\\|defmacro\\|defsubst\\)[ \t]+\\([^ \t()\n]+\\)"
     (1 font-lock-keyword-face)
     (2 font-lock-function-name-face))
    ("(\\(defvar\\|defconst\\|defcustom\\)[ \t]+\\([^ \t()\n]+\\)"
     (1 font-lock-keyword-face)
     (2 font-lock-variable-name-face))
    ("(\\(if\\|let\\*?\\|lambda\\|setq\\|progn\\|when\\|unless\\|cond\\|and\\|or\\|while\\|dolist\\)[ \t\n]"
     (1 font-lock-keyword-face))
    ("\\b[0-9]+\\b" (0 font-lock-number-face))))


(defvar font-lock-ignore)
(defvar syntax-begin-function)
(defvar-local mirimacs--compiled-keywords nil)
(defvar-local mirimacs--faces nil)

(defun mirimacs--keyword (spec)
  ;; Font Lock evaluates its face expressions for every match. Use
  ;; quoted one-element face lists. Their identities let us remove just
  ;; our own colors, even when the user applied the very same face.
  (cons (car spec)
        (mapcar (lambda (item)
                  (let ((face (list (cadr item))))
                    (push face mirimacs--faces)
                    (cons (car item) (cons (list 'quote face) (cddr item)))))
                (cdr spec))))

(defun mirimacs--clear-colors (start end)
  (while (< start end)
    (let ((next (next-single-property-change start 'face nil end)))
      (when (memq (get-text-property start 'face) mirimacs--faces)
        (remove-list-of-text-properties start next '(face)))
      (setq start next))))

(defun mirimacs--highlight-range (start end)
  (save-match-data
    (save-excursion
      (with-silent-modifications
        (mirimacs--clear-colors start end)
        (when mirimacs--compiled-keywords
          (let ((font-lock-keywords mirimacs--compiled-keywords)
                (font-lock-keywords-case-fold-search nil)
                (font-lock-multiline nil))
            (font-lock-fontify-keywords-region start end)))))))

(define-minor-mode mirimacs-highlight-mode
  "Toggle viewport highlighting for Lisp in the current buffer."
  :init-value nil
  (setq mirimacs--compiled-keywords
        (when mirimacs-highlight-mode
          (let ((font-lock-set-defaults t)
                (font-lock-ignore nil)
                (syntax-begin-function nil))
            (font-lock-compile-keywords (mapcar #'mirimacs--keyword mirimacs-highlight-keywords)))))
  (unless mirimacs-highlight-mode
    (mirimacs--highlight-range (point-min) (point-max))
    (setq mirimacs--faces nil))
  (mirimacs--invalidate))
