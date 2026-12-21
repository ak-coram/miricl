;;; editor-contrib.el --- Stock completion and editing commands -*- lexical-binding: t; -*-

(defun miricl-contrib-completion (name)
  (let ((pattern (if miricl-slime "slmprcttl" "slyprcttl")))
    (erase-buffer)
    (insert pattern)
    (if miricl-slime
        (let ((target (current-buffer)))
          (slime-fuzzy-complete-symbol)
          (with-current-buffer (slime-get-fuzzy-buffer)
            (let ((first (get-text-property (point) 'completion)))
              (cl-assert (equal (car first) name))
              (cl-assert (string-match-p "f" (cadr first)))
              (cl-assert (eq (get-text-property (point) 'face) 'bold)))
            (slime-fuzzy-next)
            (cl-assert (equal (car (get-text-property (point) 'completion)) (concat name "-extra")))
            (slime-fuzzy-prev)
            (slime-fuzzy-select))
          (switch-to-buffer target)
          (cl-assert (equal (buffer-string) name)))
      (let* ((capf (sly-complete-symbol))
             (choices (all-completions pattern (nth 2 capf)))
             (kind (plist-get (nthcdr 3 capf) :company-kind)))
        (cl-assert (equal (car choices) name))
        (cl-assert (equal (cadr choices) (concat name "-extra")))
        (cl-assert (eq 'function (funcall kind (car choices))))
        (cl-assert (> (get-text-property 0 'sly--score (car choices))
                      (get-text-property 0 'sly--score (cadr choices))))
        (cl-assert (cdr (get-text-property 0 'sly-completion-chunks (car choices))))))
    (when miricl-slime
      (erase-buffer)
      (insert "m-v-b")
      (cl-assert (member "multiple-value-bind" (nth 2 (slime-complete-symbol*))))
      (erase-buffer)
      (insert "(" name " 10 :un")
      (cl-assert (equal (nth 2 (slime-complete-symbol*)) '(":units")))
      (erase-buffer)
      (insert "(" name " ")
      (slime-complete-form)
      (cl-assert (equal (buffer-string) (format "(%s price :units count)" name))))))

(defun miricl-contrib-exports (prefix)
  (let* ((package (concat prefix "-inventory"))
         (alias (concat prefix "-stock"))
         (complete (if miricl-slime #'slime-simple-completions #'sly-simple-completions))
         (part (concat alias ":active-ca")))
    (miricl-check-output
     (miricl-submit (format "(defpackage :%s (:nicknames :%s) (:use :cl))" package alias))
     (upcase package))
    (miricl-check-output
     (miricl-submit (format "(defun %s::active-cart () 42)" package)) "ACTIVE-CART")
    (cl-assert (funcall (if miricl-slime #'slime-package-equal #'sly-package-equal) package alias))
    (cl-assert (null (car (funcall complete part))))
    (funcall (if miricl-slime #'slime-export-symbol #'sly-export-symbol) "active-cart" package)
    (cl-assert (member (concat alias ":active-cart") (car (funcall complete part))))
    (unless miricl-slime
      ;; Match across the nickname boundary, with and without a typed
      ;; colon. The matched chunks must refer to the displayed candidate.
      (let ((qualified (concat alias ":active-cart")))
        (dolist (pattern (list (concat alias ":actcrt") (concat alias "actcrt")))
          (let* ((choices (car (sly-flex-completions pattern)))
                 (item (car (member qualified choices))))
            (cl-assert item)
            (cl-assert
             (equal pattern
                    (mapconcat (lambda (range) (substring item (car range) (cdr range)))
                               (get-text-property 0 'sly-completion-chunks item) "")))))))
    (miricl-check-output (miricl-submit (format "(%s:active-cart)" alias)) "42")
    (funcall (if miricl-slime #'slime-unexport-symbol #'sly-unexport-symbol) "active-cart" alias)
    (cl-assert (null (car (funcall complete part))))
    (unless miricl-slime
      (cl-assert (member (concat alias "::active-cart")
                         (car (sly-flex-completions (concat alias "::actcrt"))))))
    (miricl-check-output (miricl-submit (format "(%s::active-cart)" package)) "42")))

(defun miricl-contrib-indent (name count)
  (let ((lookup (if miricl-slime #'common-lisp-get-indentation
                  #'sly--lisp-indent-get-indentation)))
    (miricl-wait (lambda ()
                   (equal (cl-position '&body (funcall lookup (intern name))) count))
                 (format "%s body indentation at argument %S" name count))
    (erase-buffer)
    (insert "(" name " t\n(+ 1 2)\n(print 42))")
    (goto-char (point-min))
    (indent-sexp)
    (forward-line 1)
    (cl-assert (= (current-indentation)
                  (cond ((null count) (+ 2 (length name)))
                        ((= count 1) 2) (t 4))))
    (forward-line 1)
    (cl-assert (= (current-indentation) (if count 2 (+ 2 (length name)))))))

(defun miricl-contrib-expand (source command expected)
  (erase-buffer)
  (insert source)
  (goto-char (point-min))
  (funcall command)
  (miricl-wait (lambda () (not (equal (buffer-string) source))) (symbol-name command))
  (unless (string-match-p (regexp-quote expected) (downcase (buffer-string)))
    (error "Unexpected expansion of %s by %s. Received %s" source command (buffer-string))))

(defun miricl-contrib-macrostep (name function)
  (let ((source (format "(%s t (%s 7 :units 6))" name function))
        (case-fold-search t))
    (erase-buffer)
    (insert source)
    (goto-char (point-min))
    (macrostep-expand)
    (cl-assert (and macrostep-mode buffer-read-only))
    (dolist (entry `(("when" macrostep-macro-face) (,function macrostep-compiler-macro-face)))
      (goto-char (point-min))
      (search-forward (concat "(" (car entry)))
      (goto-char (match-beginning 0))
      (cl-assert (get-text-property (point) 'macrostep-macro-start))
      (cl-assert (eq (get-text-property (1+ (point)) 'font-lock-face) (cadr entry))))
    (macrostep-expand)
    (cl-assert (string-match-p (regexp-quote "(* 7 6)") (buffer-string)))
    (macrostep-collapse-all)
    (cl-assert (and (not buffer-read-only) (equal (buffer-string) source)))
    (erase-buffer)
    (insert "(macrolet ((extra (n) (list '+ n 1))) (extra 41))")
    (search-backward "(extra 41)")
    (macrostep-expand)
    (cl-assert (looking-at-p (regexp-quote "(+ 41 1)")))
    (macrostep-collapse-all)))

(defun miricl-check-contrib ()
  ;; Paired clients define different symbols in the same live package.
  (let* ((prefix (if miricl-slime "slime" "sly"))
         (price (concat prefix "-price-total"))
         (macro (concat prefix "-items")))
    (miricl-check-output
     (miricl-submit
      (format "(defun %s (price &key ((:units count) 1)) (* price count))" price))
     (upcase price))
    (miricl-check-output (miricl-submit (format "(defun %s-extra () 1)" price))
                         (upcase (concat price "-extra")))
    (miricl-check-output
     (miricl-submit
      (format "(define-compiler-macro %s (price &key ((:units count) 1)) (list '* price count))"
              price))
     (upcase price))
    (miricl-check-output
     (miricl-submit
      (format "(defmacro %s (test &body forms) (list 'progn (list* 'when test forms)))" macro))
     (upcase macro))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (lisp-mode)
        (if miricl-slime (slime-mode 1) (sly-mode 1))
        (miricl-contrib-indent macro 1)
        (miricl-contrib-completion price)
        (miricl-contrib-expand (format "(%s t 42)" macro)
                               (if miricl-slime #'slime-macroexpand-1-inplace
                                 #'sly-macroexpand-1-inplace)
                               "(when t 42)")
        (miricl-contrib-expand (format "(%s t 42)" macro)
                               (if miricl-slime #'slime-macroexpand-all-inplace
                                 #'sly-macroexpand-all-inplace)
                               "(if t (progn 42)")
        (miricl-contrib-expand (format "(%s 7 :units 6)" price)
                               (if miricl-slime #'slime-compiler-macroexpand-1-inplace
                                 #'sly-compiler-macroexpand-1-inplace)
                               "(* 7 6)")
        (when miricl-slime (miricl-contrib-macrostep macro price))
        (miricl-check-output
         (miricl-submit
          (format "(defmacro %s (test quantity &body forms) (list* 'when test quantity forms))" macro))
         (upcase macro))
        (miricl-contrib-indent macro 2)
        ;; A full refresh can also happen automatically when another
        ;; client creates a package. It must retract a stale &body hint.
        (miricl-check-output
         (miricl-submit
          (format "(prog1 (defmacro %s (&rest forms) (cons 'progn forms))
                    (%s:update-indentation-information))"
                  macro (if miricl-slime "swank" "slynk")))
         (upcase macro))
        (miricl-contrib-indent macro nil)))
    (miricl-contrib-exports prefix)
    (message "Completion, indentation, macroexpansion and package updates passed.")))
