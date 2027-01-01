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
(setq miriel::*editor-elw-abi* (with-open-file (in "/mirimacs/elw-abi") (read-line in)))
(delete-file "/mirimacs/elw-abi")
(values)
