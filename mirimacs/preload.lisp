;;;; Continue the real loadup.el in one detached build VM. Finish each
;;;; phase after the macros used by its function bodies are available.
(in-package #:miriel)
(let* ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil))
       ;; Save the resumable prompts and display commands for the
       ;; display. Keep the upstream definitions in their function cells.
       (display
         (loop for name in '("execute-extended-command" "eval-expression" "eval-last-sexp"
                             "isearch-forward" "isearch-backward" "save-buffers-kill-terminal"
                             "keyboard-quit" "next-line" "previous-line" "undo" "write-file"
                             "save-buffer" "find-file" "kill-line" "delete-backward-char"
                             "backward-delete-char-untabify" "set-mark-command")
               for symbol = (el-intern name)
               collect (cons symbol (el-function symbol)))))
  (progv (mapcar #'el-intern '("dump-mode" "noninteractive")) (list "pbootstrap" t)
    (editor-preload "case-table" "window")
    (el-finish-definitions)
    (editor-preload "minibuffer" "case-table")
    (el-finish-definitions)
    ;; international/characters.el has finished the standard case table.
    ;; Refresh the derived slots and select it for the initial buffer too.
    (el-select-cases (el-cases-down (el-default-cases)))
    ;; Casing text must also work in a standalone browser image.
    (dolist (name '("titlecase" "special-uppercase" "special-lowercase" "special-titlecase"))
      (el-funcall (el-intern "unicode-property-table-internal") (el-intern name)))
    (editor-preload "rfn-eshadow" "minibuffer")
    (el-finish-definitions)
    (editor-preload "uniquify" "rfn-eshadow")
    (el-finish-definitions)
    (editor-preload "emacs-lisp/cconv" "uniquify")
    (el-finish-definitions)
    (editor-preload "emacs-lisp/rmc" "emacs-lisp/cconv")
    (el-finish-definitions))
  (dolist (library '("cl-lib" "map" "warnings"))
    (el-require (el-intern library))
    (el-finish-definitions))
  (el-funcall (el-intern "tty-register-default-colors"))
  (editor-enable-file-visits)
  (setq *editor-display-commands* (make-hash-table :test 'eq))
  ;; These prompts use Mule's input methods.
  (dolist (name '("set-input-method" "toggle-input-method"))
    (push (cons (el-intern name)
                (el-function (el-intern (concatenate 'string "mirimacs--" name))))
          display))
  (dolist (entry display)
    (let ((fn (el-function (car entry))) (adapter (cdr entry)))
      (unless (eq fn adapter)
        (setf (gethash fn *editor-display-commands*) adapter))))
  ;; The host owns the file visit and this display uses logical lines.
  (el-funcall (el-intern "remove-hook") (el-intern "find-file-hook") (el-intern "vc-refresh-state"))
  (editor-set "line-move-visual" nil)
  (editor-set "line-move-ignore-invisible" nil))
;; Parse the built-in Font Lock patterns once, before saving the image.
;; Keep only private copies as keys, never mutable user-supplied patterns.
(let ((keywords (editor-variable "lisp-el-font-lock-keywords-2"))
      (programs (make-hash-table :test 'equal)))
  (el-list-length keywords)
  (progv (list (el-intern "search-spaces-regexp")) (list nil)
    (dolist (spec keywords)
      (when (and (consp spec) (stringp (car spec)))
        (let ((key (copy-seq (car spec))))
          (multiple-value-bind (program groups) (el-regexp-parse key)
            (setf (gethash key programs) (cons program groups)))))))
  (setq *el-regexp-programs* programs))
(in-package #:cl-user)
(values)
