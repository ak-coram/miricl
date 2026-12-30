;;; Load the generated CEDET libraries after restore.  -*- lexical-binding: t; -*-

(dolist (name '("semantic/bovine/c-by" "semantic/bovine/make-by" "semantic/bovine/scm-by"
                "semantic/grammar-wy" "semantic/wisent/js-wy" "semantic/wisent/javat-wy"
                "semantic/wisent/python-wy" "srecode/srt-wy"))
  (unless (locate-library name) (error "Missing generated library %s" name)))

;; Install a Bovine grammar and run a Wisent parser. Bovine's matching
;; loop expects its actions to be byte-compiled, as in GNU's .elc files.
(require 'semantic/bovine/scm)
(require 'scheme)
(require 'srecode/srt-mode)
(let ((semantic-default-submodes nil)
      (semantic-new-buffer-setup-functions nil))
  (with-temp-buffer
    (insert "(define (twice n) (+ n n))\n(define answer 42)\n")
    (goto-char (point-min))
    (scheme-mode)
    (mode-local-post-major-mode-change)
    (semantic-default-scheme-setup)
    (semantic-new-buffer-fcn)
    (unless (and (semantic-active-p)
                 (eq (semantic-lex-keyword-p "define") 'DEFINE)
                 (equal (mapcar #'semantic-lex-token-class (semantic-lex (point-min) (point-max)))
                        '(semantic-list semantic-list)))
      (error "Scheme lexer or keyword table failed")))
  (with-temp-buffer
    (insert "set mode \"default\"\ncontext file\ntemplate msg\n----\nHello\n----\n")
    (goto-char (point-min))
    (srecode-template-mode)
    (mode-local-post-major-mode-change)
    (srecode-template-setup-parser)
    (semantic-new-buffer-fcn)
    (let ((tags (mapcar (lambda (tag) (cons (semantic-tag-name tag) (semantic-tag-class tag)))
                        (semantic-fetch-tags))))
      (unless (equal tags '(("mode" . variable) ("file" . context) ("msg" . function)))
        (error "Unexpected SRecode tags %S" tags)))))
'grammars-ok
