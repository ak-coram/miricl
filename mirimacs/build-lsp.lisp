;;;; Keep the Emacs Lisp server separate from the installed Common Lisp server.
(in-package #:cl-user)
(let ((*features* (cons :mirimacs-elisp-lsp *features*)))
  (build-editor-unit
   (with-open-file (in "/mirimacs/lsp-sources")
     (loop for file = (read-line in nil) while file collect (concatenate 'string "/" file)))))
(delete-file "/mirimacs/lsp-sources")
(values)
