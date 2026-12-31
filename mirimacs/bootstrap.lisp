;;;; Load complete upstream sources in the order specified by loadup.el.
(in-package #:miriel)
(setq *el-compiling-library* t)
(editor-initialize)
(editor-enable-data)
(editor-enable-libraries)

(defun editor-loadup (include)
  (let ((path (editor-expand "loadup.el" *editor-root*)))
    (progv (mapcar #'el-intern '("load-file-name" "load-in-progress")) (list path t)
      (eval-source (el-read-library path) :file path :mode *el-evaluation-mode* :include include))))

(defun editor-preload (through &optional after)
  (let ((active (null after)) last)
    (block preload
      (editor-loadup
       (lambda (form)
         (when (equal last through) (return-from preload))
         (when (equal last after) (setq active t))
         (when (el-guest-form-p form "load")
           (setq last (second form))
           (when active (format t "Loading ~A~%" last)))
         active)))
    (unless (and active (equal last through)) (error "Missing loadup.el milestone ~A" through))))

(defun editor-bindings (library)
  ;; Until the display, minibuffer and file libraries load in full, select
  ;; complete global bindings for the available interactive commands.
  (let ((file (editor-expand library *editor-root*))
        (maps (mapcar #'el-intern '("global-map" "ctl-x-map" "esc-map"))))
    (eval-source (el-read-library file) :file file :mode *el-evaluation-mode*
                 :include
                 (lambda (form)
                   (and (el-guest-form-p form "define-key") (member (second form) maps)
                        (or (el-guest-form-p (fourth form) "quote")
                            (el-guest-form-p (fourth form) "function"))
                        (editor-command-p (second (fourth form)) t))))))

(defun editor-autoloads ()
  ;; Predeclare macros so lowering knows which calls must expand before
  ;; evaluating arguments. Keep the matching regexp utilities available
  ;; to those macros. Leave the full command catalog for later startup.
  (let ((file (editor-expand "ldefs-boot.el" *editor-root*)))
    (eval-source (el-read-library file) :file file :mode :native
                 :include
                 (lambda (form)
                   (and (el-guest-form-p form "autoload")
                        (or (eq (sixth form) t)
                            (equal (sixth form) (el-quote (el-intern "macro")))
                            (member (third form) '("rx" "regexp-opt" "quail" "quail/hangul"
                                                   "quail/uni-input") :test #'equal)))))))

(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  ;; subr.el's cancel-change-group must bind this dynamically for undo-more.
  ;; Its defvar in simple.el runs later in loadup.
  (el-mark-special (el-intern "pending-undo-list"))
  ;; GNU backquote-process uses push. Compiling push also expands a
  ;; backquote in its generalized-place branch. Compile that branch with
  ;; miriel's bootstrap backquote, then finish GNU backquote before subr
  ;; replaces these early definitions.
  (el-library-definitions (editor-expand "emacs-lisp/macroexp.el" *editor-root*)
                          '("macroexp-progn" "macroexp-let2"))
  (el-library-definitions (editor-expand "emacs-lisp/gv.el" *editor-root*) '("gv-letplace"))
  (el-library-definitions (editor-expand "subr.el" *editor-root*) '("push" "when" "unless"))
  (el-finish-definitions)
  (editor-preload "emacs-lisp/backquote")
  (el-finish-definitions)
  (editor-preload "window" "emacs-lisp/backquote")
  ;; loadup.el inserts its bootstrap directories ahead of the catalog.
  ;; Keep that precedence without probing the same directory twice.
  (editor-set "load-path" (remove-duplicates (editor-variable "load-path")
                                             :from-end t :test #'equal))
  (el-load "emacs-lisp/easy-mmode")
  (el-load "emacs-lisp/macroexp")
  (el-load "emacs-lisp/pcase")
  (el-load "emacs-lisp/gv")
  ;; Loading subr.el calls these before gv defines setf and bindings.el
  ;; defines bound-and-true-p. Recompile for nonzero hook depths and
  ;; warnings about obsolete files.
  (el-library-definitions (editor-expand "subr.el" *editor-root*)
                          '("add-hook" "do-after-load-evaluation"))
  ;; Mule's XML coding detectors need this macro before autoloads.
  (el-library-definitions (editor-expand "international/mule-util.el" *editor-root*)
                          '("with-coding-priority"))
  ;; bindings.el already called define-keymap before pcase was loaded.
  ;; Compile it again with both macros used by its keyword and menu branches.
  (el-library-definitions (editor-expand "emacs-lisp/easymenu.el" *editor-root*) '("easy-menu-define"))
  (el-library-definitions (editor-expand "keymap.el" *editor-root*) '("define-keymap"))
  (el-library-definitions (editor-expand "simple.el" *editor-root*)
                          '("command-execute" "backward-word" "back-to-indentation"
                            "forward-to-indentation" "backward-to-indentation" "delete-horizontal-space"
                            "delete-all-space" "delete-space--internal" "just-one-space"
                            "process-file" "process-file-side-effects" "file-user-uid" "file-group-gid"))
  (el-library-definitions (editor-expand "indent.el" *editor-root*) '("insert-tab"))
  (el-library-definitions (editor-expand "files.el" *editor-root*)
                          '("locate-file" "find-file" "file-local-copy" "exec-path" "parse-colon-path"
                            "files--ensure-directory" "make-directory"))
  (dolist (path '("/miriel/target.el" "/miriel/interop.el" "/mirimacs/editor.el"))
    (el-load path)
    (delete-file path))
  (editor-register-commands)
  (dolist (source '("files.el" "isearch.el"))
    (editor-bindings source))
  (format t "Compiling deferred Elisp definitions~%")
  (el-finish-definitions)
  (editor-autoloads))

(el-funcall (el-intern "make-local-variable") (el-intern "lexical-binding"))
(editor-set "lexical-binding" t)
(editor-set "dump-mode" nil)
(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  (format t "Compiling editor modes and their upstream dependencies~%")
  (dolist (library '("regexp-opt" "rx" "cl-lib"))
    (el-require (el-intern library)))
  (let ((path "/mirimacs/cua.el"))
    (el-load path)
    (delete-file path))
  (el-finish-definitions))
(editor-set "noninteractive" nil)
(in-package #:cl-user)
(values)
