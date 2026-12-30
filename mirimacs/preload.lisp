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
    ;; The Emacs build stores these in compressed sub-char-tables. Build
    ;; the same decoded cells directly in our sparse tables before dumping.
    (let* ((purpose (el-intern "char-code-property-table"))
           (pairs (el-make-char-table purpose))
           (types (el-make-char-table purpose))
           (pair (el-char-table-extras pairs))
           (kind (el-char-table-extras types)))
      (setf (aref pair 0) (el-intern "paired-bracket") (aref pair 2) 0
            (aref kind 0) (el-intern "bracket-type") (aref kind 1) 0 (aref kind 2) 1
            (aref kind 4) (vector nil (el-intern "n") (el-intern "o") (el-intern "c")))
      (el-set-char-range types t 1)
      (el-set-char-range types nil 1)
      (with-open-file (in "/mirimacs/BidiBrackets.txt")
        (loop for line = (read-line in nil) while line
              for end = (or (position #\# line) (length line))
              for first = (position #\; line :end end)
              for last = (position #\; line :end end :from-end t)
              when (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Return))) line :end end)
              do (unless (and first last (< first last)) (error "Malformed BidiBrackets entry ~S" line))
                 (let ((code (parse-integer line :end first :radix 16))
                       (other (parse-integer line :start (1+ first) :end last :radix 16))
                       (type (string-trim '(#\Space #\Tab #\Return) (subseq line (1+ last) end))))
                   (el-char-set pairs code (el-check-char-code other))
                   (el-char-set types code (cond ((equal type "o") 2) ((equal type "c") 3)
                                                 (t (error "Invalid bracket type ~S" type)))))))
      (el-funcall (el-intern "define-char-code-property") (aref pair 0) pairs)
      (el-funcall (el-intern "define-char-code-property") (aref kind 0) types))
    (delete-file "/mirimacs/BidiBrackets.txt")
    (editor-preload "minibuffer" "case-table")
    (el-finish-definitions)
    (editor-preload "rfn-eshadow" "minibuffer")
    (el-finish-definitions)
    (editor-preload "uniquify" "rfn-eshadow")
    (el-finish-definitions)
    (editor-preload "emacs-lisp/cconv" "uniquify")
    (el-finish-definitions)
    ;; cus-start validates built-in variables which this text editor
    ;; does not yet implement. The following loads are independent.
    (dolist (library '("tooltip" "international/iso-transl" "emacs-lisp/rmc"))
      (el-load library))
    (el-finish-definitions))
  (dolist (library '("cl-lib" "map" "warnings"))
    (el-require (el-intern library))
    (el-finish-definitions))
  (el-funcall (el-intern "tty-register-default-colors"))
  (editor-enable-file-visits)
  (setq *editor-display-commands* (make-hash-table :test 'eq))
  (dolist (entry display)
    (let ((fn (el-function (car entry))) (adapter (cdr entry)))
      (unless (eq fn adapter)
        (setf (gethash fn *editor-display-commands*) adapter))))
  ;; The host owns the file visit and this display uses logical lines.
  (el-funcall (el-intern "remove-hook") (el-intern "find-file-hook") (el-intern "vc-refresh-state"))
  (editor-set "line-move-visual" nil)
  (editor-set "line-move-ignore-invisible" nil)
  (editor-set "buffer-undo-list" nil))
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
