;;;; Check the installed guest functions on the restored target, including
;;;; a library initialized by autoload and a user-defined command.
(in-package #:miriel)
(dolist (symbol '(submit eval-source el-key-binding el-viewport el-edit el-self-insert el-map-charset el-skip
                  el-thread-run el-condition-change el-key-character-event el-key-parser-state-p
                  editor-dispatch editor-visit editor-save editor-call))
  (test-mirimacs-native symbol (symbol-function symbol)))
(dolist (entry '(("backquote" "emacs-lisp/backquote.el") ("key-parse" "keymap.el")
                 ("key-valid-p" "keymap.el")
                 ("version-to-list" "subr.el") ("emacs-version" "version.el") ("left-char" "bindings.el")
                 ("command-execute" "simple.el") ("find-file" "files.el")
                 ("insert-tab" "indent.el") ("delete-horizontal-space" "simple.el")
                 ("back-to-indentation" "simple.el")
                 ("switch-to-buffer" "window.el") ("radix-tree-lookup" "emacs-lisp/radix-tree.el")
                 ("icalendar-errors-p" "calendar/icalendar.el")
                 ("rx" "emacs-lisp/rx.el") ("regexp-opt" "emacs-lisp/regexp-opt.el")
                 ("cua-mode" "emulation/cua-base.el") ("cua-paste" "emulation/cua-base.el")
                 ("font-lock-fontify-keywords-region" "font-lock.el")
                 ("delete-selection-mode" "delsel.el")
                 ("mirimacs-test-command" nil)))
  (apply #'test-mirimacs-definition entry))
;; Exercise both the character path and each captured native GNU body.
(let ((*el-evaluation-mode* :native) (*el-allow-compilation* nil) (*el-match-data* nil) (*el-match-buffer* nil))
  (dolist (key '("C-@" "C-x C-s"))
    (assert (el-funcall (el-intern "key-valid-p") key))
    (assert (equalp (if (equal key "C-@") #(0) #(24 19)) (el-funcall (el-intern "key-parse") key)))))
(in-package #:cl-user)
(values)
