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
    ;; These subr functions need the connection-local macros in files-x.
    ;; Their autoloads can run only after files.el defines ignored-local-variables.
    (el-library-definitions (editor-expand "subr.el" *editor-root*)
                            '("start-file-process-shell-command" "process-file-shell-command"
                              "multiple-command-partition-arguments"))
    ;; Callers can bind these controls before the first byte-compile
    ;; autoload. Native CLOS dispatch doesn't load the byte compiler.
    (el-library-definitions (editor-expand "emacs-lisp/bytecomp.el" *editor-root*)
                            '("byte-compile-debug" "byte-compile-error-on-warn")
                            '("defcustom"))
    (el-finish-definitions)
    ;; Run GNU's macro declarations to install the Edebug specs before
    ;; replacing both expanders with miriel's CLOS versions. The method
    ;; name builder uses cl--generic-split-args, defined inside the
    ;; eval-and-compile form. Include the Help hook and the find-func
    ;; registrations for generic declarations and individual methods.
    ;; Leave GNU's dispatch machinery unloaded.
    (let ((file (editor-expand "emacs-lisp/cl-generic.el" *editor-root*)))
      (el-library-section file nil
        (lambda (form) (el-guest-form-p form "cl-defstruct")))
      (el-library-definitions
       file '("cl-generic-define-generalizer" "cl--generic-t-generalizer"
              "cl--generic-eql-used" "cl--generic-eql-generalizer"
              "cl-generic-define-context-rewriter" "major-mode"
              "cl--generic" "cl-generic-p" "cl-generic-ensure-function"
              "cl-defgeneric" "cl-defmethod" "cl--defmethod-doc-pos"
              "cl--generic-edebug-name" "cl--generic-edebug-remember-name"
              "cl--generic-edebug-make-name" "cl-generic--method-qualifier-p" "cl--generic-split-args"
              "cl-generic-function-options" "cl--generic-member-method"
              "cl--generic-load-hist-format" "cl-method-qualifiers" "cl-find-method"
              "cl--generic-nnm" "cl--generic-isnot-nnm-p" "cl-generic-call-method"
              "cl--generic-search-method" "cl--generic-search-method-make-form-matcher"
              "cl--generic-find-defgeneric-regexp" "find-func"
              "cl--generic-method-files" "cl--generic-method-info" "cl--generic-upcase-formal-args"
              "help-fns-describe-function-functions"
              "cl--generic-describe" "cl--map-methods-documentation"
              "cl--generic-specializers-apply-to-type-p" "cl-generic-all-functions"
              "cl--generic-method-documentation" "cl-no-method" "cl-no-next-method"
              "cl-no-primary-method" "cl-no-applicable-method")
       '("cl-generic-define-generalizer" "cl-generic-define-context-rewriter"
         "eval-and-compile" "oclosure-define" "add-hook" "with-eval-after-load")))
    (let ((file (editor-expand "emacs-lisp/eieio-core.el" *editor-root*)))
      (el-bootstrap-eieio-slots file)
      ;; The editor uses GNU cl-typep. Standalone miriel recognizes
      ;; list-of directly in el-typep.
      (el-library-definitions file '("list-of" "eieio--class-constructor" "eieio--class-print-name")
                              '("cl-deftype")))
    (dolist (path '("/miriel/cl-generic.el" "/miriel/eieio.el"))
      (el-load path)
      (delete-file path))
    ;; These names also designate the conditions declared above. Install
    ;; GNU's default error methods using the CLOS-backed cl-defgeneric.
    (let* ((names '("cl-no-next-method" "cl-no-primary-method" "cl-no-applicable-method"))
           (hooks (mapcar #'el-intern names)))
      (el-library-section (editor-expand "emacs-lisp/cl-generic.el" *editor-root*) names
        (lambda (form)
          (and (el-guest-form-p form "cl-defgeneric") (member (second form) hooks)))))
    (let ((file (editor-expand "emacs-lisp/eieio.el" *editor-root*)))
      (el-library-definitions
       file '("with-slots" "eieio" "object-assoc-list" "object-assoc-list-safe"
              "object-add-to-list" "object-remove-from-list" "eieio--class-slot-initarg"
              "eieio-print-depth" "eieio-print-indentation" "eieio-print-object-name"
              "object-write" "eieio-override-prin1" "eieio-list-prin1")
       '("pcase-defmacro" "cl-defgeneric"))
      ;; The persistent writer in eieio-base calls this superclass method.
      ;; Select it separately since it shares the generic's name.
      (el-library-definitions file '("object-write") '("cl-defmethod")))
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

;; A generated closure can use the native constructor only with the
;; original LAMBDA macro from subr.el and its two list constructors.
(setq *el-constructor-lambda* (list (el-macro (el-intern "lambda"))
                                   (el-function (el-intern "list"))
                                   (el-function (el-intern "cons"))))

;; Keep the consumer identities from the clean checkpoint. Both the
;; detached compiler and the target may subsequently rebind these names.
;; Each entry gives the argument kind, position and accepted arity.
(setq *el-command-consumers* (make-hash-table :test 'eq))
(dolist (spec '(("easy-menu-do-define" :menu 4 4 4)
                ("easy-menu-create-menu" :items 2 2 2)
                ("easy-menu-change" :items 3 3 5)
                ("easy-menu-add-item" :item 3 3 4)
                ("easy-menu-convert-item" :item 1 1 1)
                ("easy-menu-convert-item-1" :item 1 1 1)
                ("easy-menu-make-symbol" :callback 1 1 2)))
  (let ((name (el-intern (first spec))))
    (setf (gethash (el-function name) *el-command-consumers*) (cons name (cdr spec)))))
(in-package #:cl-user)
(values)
