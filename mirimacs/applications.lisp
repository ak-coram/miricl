;;;; Install applications in the detached editor. Keep their buffers,
;;;; processes and input histories out of the saved image.
(in-package #:miriel)
;; Mule resets this default during preload. Both hosts write new
;; buffers as UTF-8. Set it in the image so user overrides persist.
(el-funcall (el-intern "set-default") (el-intern "buffer-file-coding-system") (el-intern "utf-8-unix"))
(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil)))
  (progv (mapcar #'el-intern '("dump-mode" "noninteractive")) (list "pbootstrap" t)
    (flet ((install (library)
             (format t "Compiling ~A~%" library)
             (el-require (el-intern library))
             (el-finish-definitions)))
      (dolist (library '("cl-extra" "time-date" "ls-lisp" "dunnet" "ielm" "eshell" "esh-mode" "image"
                         "sesman" "sesman-browser"))
        (install library))
      ;; Both displays list the mounted filesystem via directory-files-and-attributes.
      (editor-set "ls-lisp-use-insert-directory-program" nil)
      ;; Keep GNU's autoloads until first use of the native library.
      (el-funcall (el-intern "eval-after-load") (el-intern "dired") #'editor-install-dired-commands)
      ;; The text frame skips the graphical startup in loadup.el. Some
      ;; Eshell modules load libraries which need the image search path.
      (unless (el-default-boundp (el-intern "image-load-path"))
        (el-funcall (el-intern "custom-reevaluate-setting") (el-intern "image-load-path")))
      (dolist (module (editor-variable "eshell-modules-list"))
        (install (el-funcall (el-intern "eshell-module--feature-name") module))))))
(let ((*el-evaluation-mode* :native))
  (dolist (path '("/mirimacs/graphical.el" "/mirimacs/web.el"
                  "/mirimacs/web-search.el" "/mirimacs/web-input.el" "/mirimacs/eglot.el"
                  "/mirimacs/inferior-lisp.el" "/mirimacs/sessions.el"))
    (el-load path)
    (delete-file path)))
(miricl:target-case
  (:node
   (delete-file "/mirimacs/leim-list.el")
   ;; The Node launcher loads user files from an asynchronous callback
   ;; outside editor-dispatch. Persist its default in the Node image.
   (setq *el-evaluation-mode* :native)
   (el-load "/mirimacs/command-line.el")
   (delete-file "/mirimacs/command-line.el"))
  (:browser nil))
;; Register input method names now. Quail initializers run on activation.
(let ((*el-evaluation-mode* :native))
  (editor-preload "leim/leim-list.el" "emacs-lisp/rmc"))
;; Publish the package autoloads only after bootstrap. During loadup cl-lib
;; uses its own fallback until the build has generated cl-loaddefs.el.
(editor-enable-libraries)
;; As in doc.c, scan the installed DOC once and retain only offsets
;; for symbols already present in the image. An alias must never
;; redirect a primitive's entry to an unrelated function.
(el-defvar (el-intern "internal-doc-file-name") "DOC")
(el-defvar (el-intern "build-files") nil)
(setq *editor-doc-path* (concatenate 'string (editor-variable "doc-directory") "DOC"))
(with-open-file (in *editor-doc-path* :element-type '(unsigned-byte 8))
  (let* ((size (file-length in))
         (bytes (make-array size :element-type '(unsigned-byte 8)))
         (property (el-intern "variable-documentation"))
         (objects nil))
    (unless (= (read-sequence bytes in) size) (error "Incomplete DOC"))
    (loop for i = 0 then end while (< i size)
          for end = (or (position 31 bytes :start (1+ i)) size)
          for line = (position 10 bytes :start i :end end) do
            (unless (and (= (aref bytes i) 31) line (> line (+ i 2)))
              (error "Invalid DOC header at byte ~D" i))
            (let* ((kind (code-char (aref bytes (1+ i))))
                   (name (miricl-utf8:decode bytes :start (+ i 2) :end line))
                   (sym (el-find-symbol name *el-standard-obarray*))
                   (start (1+ line)))
              (unless (member kind '(#\S #\F #\V)) (error "Invalid DOC entry ~S" name))
              ;; packageDoc writes one section per selected GNU object.
              ;; help-C-file-name checks this list before accepting a match.
              (when (char= kind #\S) (push name objects))
              (when (and sym (< start end)
                         (not (equalp (subseq bytes start (min end (+ start 4))) #(83 75 73 80))))
                (case kind
                  (#\V
                   (when (el-default-boundp sym)
                     (el-put sym property start)
                     (setf (gethash start *editor-doc-ends*) end)))
                  (#\F
                   (let ((fn (el-symbol-function sym)))
                     (when (eq (car (gethash fn *el-primitives*)) sym)
                       (remhash sym *el-documents*)
                       (setf (gethash fn *el-documents*) start
                             (gethash start *editor-doc-ends*) end))))))))
    (editor-set "build-files" (nreverse objects)))
  (setq *el-documentation-reader* #'editor-documentation-at))
;; Resume after GNU's site initialization and DOC scan. Stop when undo
;; recording resumes, before the executable and native module dump code.
(let ((*el-evaluation-mode* :native) active done)
  (block cleanup
    (editor-loadup
     (lambda (form)
       (when done (return-from cleanup))
       (when (and (el-guest-form-p form "setq") (eq (second form) (el-intern "current-load-list")))
         (setq active t))
       (when (and active (el-guest-form-p form "buffer-enable-undo")) (setq done t))
       active)))
  (unless done (error "Missing loadup.el cleanup")))
(setq *el-compiling-library* nil)
;; Start with an empty cache in both editor images. Reuse a pattern's
;; parse only while the editor still holds the string that requested it.
(setq *el-regexp-programs* (miricl-js:make-weak-hash-table :test 'eq :weakness :key))
(in-package #:cl-user)
(values)
