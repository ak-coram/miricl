(in-package #:cl-user)
(build-editor-unit '("/mirimacs/buffer.lisp"
                     "/mirimacs/properties.lisp" "/mirimacs/overlay.lisp"
                     "/mirimacs/characters.lisp"
                     "/mirimacs/charset-map.lisp" "/mirimacs/keymap.lisp"
                     "/mirimacs/regexp.lisp" "/mirimacs/threads.lisp"
                     "/mirimacs/motion.lisp" "/mirimacs/syntax.lisp" "/mirimacs/parse.lisp"
                     "/mirimacs/comments.lisp" "/mirimacs/scan.lisp"
                     "/mirimacs/platform.lisp" "/mirimacs/window.lisp"
                     "/mirimacs/configuration.lisp" "/mirimacs/bidi.lisp" "/mirimacs/files.lisp"
                     "/mirimacs/elw.lisp"
                     "/mirimacs/process.lisp" "/mirimacs/pipe.lisp"
                     "/mirimacs/evaluation.lisp"
                     "/mirimacs/faces.lisp" "/mirimacs/commands.lisp"))
;; Load the same native libraries as the Common Lisp launcher. Both
;; language servers have their own parser, analysis and session state.
(dolist (file '("/miricl-swank.wasm" "/miricl-slynk.wasm" "/miricl-lsp.wasm"))
  (unless (load file) (error "Failed to install ~A" file))
  (delete-file file))
(let ((*features* (cons :mirimacs-elisp-lsp *features*)))
  (build-editor-unit
   (with-open-file (in "/mirimacs/lsp-sources")
     (loop for file = (read-line in nil) while file collect (concatenate 'string "/" file)))))
(delete-file "/mirimacs/lsp-sources")
(build-editor-unit '("/mirimacs/inferior-lisp.lisp"))
(miricl:target-case
  (:node (build-editor-unit '("/mirimacs/servers.lisp")))
  (:browser nil))
(setq miriel::*editor-elw-abi* (with-open-file (in "/mirimacs/elw-abi") (read-line in)))
(delete-file "/mirimacs/elw-abi")
(values)
