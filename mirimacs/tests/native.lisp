;;;; Check the installed guest functions on the restored target, including
;;;; a library initialized by autoload and a user-defined command.
(in-package #:miriel)
(dolist (symbol '(submit eval-source el-key-binding el-viewport el-edit el-self-insert el-map-charset el-skip
                  el-thread-run el-condition-change el-key-character-event el-key-character-sequence
                  el-key-parser-state-p
                  editor-dispatch editor-visit editor-save editor-call
                  editor-load-user-library editor-read-elw editor-write-elw editor-register-library-entries
                  editor-window-event editor-drag-edge editor-window-click editor-window-indicators
                  editor-help-echo editor-display-patch el-map-display-runs el-overlay-display-runs
                  el-local-pipe el-read-process-output editor-lsp-writer editor-lsp-frame editor-connect-lsp
                  miricl-lsp::connect-dispatcher miricl-lsp::process-jobs miricl-lsp::query
                  miricl-lsp::diagnostics miriel-lsp::connect-dispatcher
                  miriel-lsp::process-jobs miriel-lsp::query miriel-lsp::diagnostics
                  swank:create-server slynk:create-server editor-lisp-repl editor-connect-lisp
                  el-native-choice-value))
  (test-mirimacs-native symbol (symbol-function symbol)))
(dolist (entry '(("backquote" "emacs-lisp/backquote.el") ("key-parse" "keymap.el")
                 ("key-valid-p" "keymap.el")
                 ("version-to-list" "subr.el") ("emacs-version" "version.el") ("left-char" "bindings.el")
                 ("command-execute" "simple.el") ("find-file" "files.el")
                 ("insert-tab" "indent.el") ("delete-horizontal-space" "simple.el")
                 ("back-to-indentation" "simple.el")
                 ("switch-to-buffer" "window.el") ("adjust-window-trailing-edge" "window.el")
                 ("radix-tree-lookup" "emacs-lisp/radix-tree.el")
                 ("icalendar-errors-p" "calendar/icalendar.el")
                 ("rx" "emacs-lisp/rx.el") ("regexp-opt" "emacs-lisp/regexp-opt.el")
                 ("cua-mode" "emulation/cua-base.el") ("cua-paste" "emulation/cua-base.el")
                 ("font-lock-fontify-keywords-region" "font-lock.el")
                 ("delete-selection-mode" "delsel.el")
                 ("mirimacs--attach-canvas") ("mirimacs--display-colors")
                 ("mirimacs--eglot-ensure") ("mirimacs--eglot-project")
                 ("sesman-register" "sesman.el") ("sesman-link-with-buffer" "sesman.el")
                 ("sesman-browser" "sesman-browser.el") ("mirimacs--session-setup")
                 ("mirimacs--session-sync") ("mirimacs--register-page-session")
                 ("mirimacs--start-page-repl") ("mirimacs-web-start-server")
                 ("mirimacs-web-el-repl") ("mirimacs-web-cl-repl") ("mirimacs-web-clj-repl")
                 ("mirimacs--initialize-scratch") ("miricl") ("mirimacs--run-lisp")
                 ("mirimacs--web-connect") ("mirimacs-web-browse-url")
                 ("mirimacs-web--search") ("mirimacs-web--save-search")
                 ("mirimacs-web--isearch-setup") ("mirimacs-web-devtools")
                 ("mirimacs-web--finish") ("mirimacs-web--render")
                 ("mirimacs-web--document") ("mirimacs-web-stop")
                 ("mirimacs-test-command" nil)))
  (apply #'test-mirimacs-definition entry))
;; The named final stroke needs each captured native GNU body.
(let ((*el-evaluation-mode* :native) (*el-allow-compilation* nil) (*el-match-data* nil) (*el-match-buffer* nil))
  (flet ((check (key expected)
           (assert (el-funcall (el-intern "key-valid-p") key))
           (assert (equalp expected (el-funcall (el-intern "key-parse") key)))))
    (check "C-@" #(0))
    (check "C-x C-s" #(24 19))
    (check "C-x <f6>" (vector 24 (el-intern "f6")))))
(in-package #:cl-user)
(values)
