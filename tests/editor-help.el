;;; editor-help.el --- Exercise the clients' actual help and autodoc commands -*- lexical-binding: t; -*-

(defun miricl-help-expect (text snippets)
  (let ((case-fold-search t))
    (dolist (part snippets)
      (unless (and (stringp text) (string-match-p (regexp-quote part) text))
        (error "Expected %S in help text %S" part text)))))

(defun miricl-help-command (kind command args &rest snippets)
  ;; A prior description can contain the same text. Await a new buffer
  ;; or a fresh rendering before checking the visible result.
  (let* ((name (cond (miricl-slime (slime-buffer-name kind))
                     ((eq kind :description) (sly-buffer-name kind))
                     (t (sly-buffer-name kind :connection t))))
         (old (get-buffer name))
         (tick (and old (buffer-chars-modified-tick old))))
    (apply command args)
    (miricl-wait
     (lambda ()
       (when-let* ((buffer (get-buffer name)))
         (and (or (not (eq buffer old))
                  (/= tick (buffer-chars-modified-tick buffer)))
              (> (buffer-size buffer) 0))))
     (format "%s from %s" name command))
    (with-current-buffer name
      (miricl-help-expect (buffer-string) snippets)
      (current-buffer))))

(defun miricl-check-autodoc (source &rest snippets)
  (with-current-buffer miricl-repl
    (goto-char (point-max))
    (let ((start (point)) doc)
      (unwind-protect
          (progn
            (insert source)
            (if miricl-slime
                (let ((context (slime-autodoc--parse-context)))
                  (unless context (error "SLIME could not parse %s" source))
                  (slime-autodoc t)
                  (miricl-wait (lambda () (slime-autodoc--cache-get context))
                               (concat "SLIME autodoc for " source))
                  (setq doc (slime-autodoc t)))
              (let ((result (sly-autodoc t (lambda (value) (setq doc (or value :missing))))))
                (when (stringp result) (setq doc result))
                (miricl-wait (lambda () doc) (concat "SLY autodoc for " source))))
            (miricl-help-expect doc snippets)
            (unless (text-property-any 0 (length doc) 'face 'eldoc-highlight-function-argument doc)
              (error "Missing argument highlight for %s in %S" source doc)))
        (delete-region start (point-max))))))

(defun miricl-check-help ()
  ;; The clients may be driving the very same guest concurrently.
  (let ((name (if miricl-slime "slime-line-total" "sly-line-total"))
        (docs (if miricl-slime #'slime-documentation #'sly-documentation)))
    (miricl-check-output
     (miricl-submit (format "(defun %s (price &key ((:units quantity) 1)) \"Line total in €.\" (* price quantity))" name))
     (upcase name))
    (miricl-check-autodoc "(mapcar " "mapcar" "function" "list")
    (miricl-check-autodoc (format "(%s " name) "price" "units")
    (save-window-excursion
      (miricl-help-command :description docs '("cl:mapcar")
                           "successive elements" "Exceptional Situations")
      (miricl-help-command :description docs '("js:make-weak-hash-table") "weak hash table")
      (miricl-help-command :description docs (list name) "Line total in €.")
      (miricl-help-command :description (if miricl-slime #'slime-describe-function #'sly-describe-function)
                           '("cl:mapcan") "mapcan function" "successive elements")
      (miricl-help-command :description (if miricl-slime #'slime-describe-symbol #'sly-describe-symbol)
                           '("cl:call-next-method") "call-next-method" "Arguments and Values")
      (miricl-help-command :apropos (if miricl-slime #'slime-apropos #'sly-apropos)
                           '("mapcar" t "COMMON-LISP") "mapcar function")
      (let ((buffer
             (miricl-help-command :inspector (if miricl-slime #'slime-inspect #'sly-inspect)
                                  '("#'mapcar") "successive elements")))
        (with-current-buffer buffer
          (miricl-help-command :description
                               (if miricl-slime #'slime-inspector-describe
                                 #'sly-inspector-describe-inspectee)
                               nil "successive elements")
          (if miricl-slime (slime-inspector-quit) (sly-inspector-quit t)))))
    (switch-to-buffer miricl-repl)
    (miricl-check-output (miricl-submit (format "(setf (documentation '%s 'function) nil)" name)) "NIL")
    (save-window-excursion
      (miricl-help-command :description docs (list name) "Not documented"))
    (message "Live help and autodoc passed.")))
