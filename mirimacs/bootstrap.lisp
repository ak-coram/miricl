;;;; Load complete upstream sources in the order specified by loadup.el.
(in-package #:miriel)
(editor-initialize)
(editor-enable-libraries)

(defun editor-preload (through &optional after)
  (let* ((path (editor-expand "loadup.el" *editor-root*))
         (source (el-read-library path)) (active (null after)) last)
    (progv (mapcar #'el-intern '("load-file-name" "load-in-progress")) (list path t)
      (block preload
        (eval-source source :file path :mode *el-evaluation-mode*
                     :include
                     (lambda (form)
                       (when (equal last through) (return-from preload))
                       (when (equal last after) (setq active t))
                       (when (el-guest-form-p form "load")
                         (setq last (second form))
                         (when active (format t "Loading ~A~%" last)))
                       active))))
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
                            (member (third form) '("rx" "regexp-opt") :test #'equal)))))))

(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  (editor-preload "window")
  ;; loadup.el inserts its bootstrap directories ahead of the catalog.
  ;; Keep that precedence without probing the same directory twice.
  (editor-set "load-path" (remove-duplicates (editor-variable "load-path")
                                             :from-end t :test #'equal))
  (el-load "emacs-lisp/easy-mmode")
  (el-load "emacs-lisp/macroexp")
  (el-load "emacs-lisp/pcase")
  (el-load "emacs-lisp/gv")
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

(editor-set "buffer-undo-list" nil)
(el-funcall (el-intern "make-local-variable") (el-intern "lexical-binding"))
(editor-set "lexical-binding" t)
(editor-set "load-prefer-newer" (editor-variable "load--prefer-newer"))
(editor-set "dump-mode" nil)
(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  (format t "Compiling editor modes and their upstream dependencies~%")
  (dolist (library '("regexp-opt" "rx" "cl-lib"))
    (el-require (el-intern library)))
  (dolist (path '("/mirimacs/cua.el" "/mirimacs/highlight.el"))
    (el-load path)
    (delete-file path))
  (el-finish-definitions))
;; Parse the built-in Font Lock patterns once, before saving the image.
;; Keep only private copies as keys, never mutable user-supplied patterns.
(let ((keywords (editor-variable "mirimacs-highlight-keywords"))
      (programs (make-hash-table :test 'equal)))
  (el-list-length keywords)
  (progv (list (el-intern "search-spaces-regexp")) (list nil)
    (dolist (spec keywords)
      (when (and (consp spec) (stringp (car spec)))
        (let ((key (copy-seq (car spec))))
          (multiple-value-bind (program groups) (el-regexp-parse key)
            (setf (gethash key programs) (cons program groups)))))))
  (setq *editor-regexp-programs* programs))
(editor-set "noninteractive" nil)
(in-package #:cl-user)
(values)
