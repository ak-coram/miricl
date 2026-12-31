;;;; Platform state normally supplied by emacs.c and the operating system.
(in-package #:miriel)

(defvar *editor-target* (miricl:target-case (:node "node") (:browser "browser")))
(defvar *editor-home* "/")
(defvar *editor-windows-root* nil)
(defvar *editor-root* "/.mirimacs/31.1/lisp")
(defvar *editor-data-directories* (make-hash-table :test 'equal))
(defvar *editor-directories*
  '("emacs-lisp" "progmodes" "language" "international" "textmodes" "vc"))

(defun editor-variable (name) (el-value (el-intern name)))
(defun editor-set (name value) (el-set (el-intern name) value))

;; These are the Lisp-visible settings for the text frame. Host-managed
;; facilities (collection, cursor shapes, alerts) can ignore display hints.
(defun editor-initialize-options ()
  (dolist (name '("garbage-collection-messages" "word-wrap-by-category"
                  "kill-buffer-delete-auto-save-files"
                  "inverse-video" "visible-bell" "no-redraw-on-reenter"
                  "mouse-prefer-closest-glyph" "debug-on-quit" "debug-on-signal"
                  "debugger-stack-frame-as-list" "auto-save-visited-file-name"
                  "use-file-dialog" "focus-follows-mouse" "resize-mini-frames"
                  "menu-bar-mode" "frame-resize-pixelwise" "alter-fullscreen-frames"
                  "tooltip-reuse-hidden-frame" "auto-save-no-message"
                  "multiple-terminals-merge-keyboards" "minibuffer-auto-raise"
                  "words-include-escapes" "temp-buffer-show-function"
                  "fast-but-imprecise-scrolling" "mode-line-compact"
                  "line-number-display-limit" "unibyte-display-via-language-environment"
                  "blink-cursor-alist" "mouse-autoselect-window" "display-raw-bytes-as-hex"
                  "composition-break-at-point" "scalable-fonts-allowed"))
    (el-defvar (el-intern name) nil))
  (dolist (name '("delete-auto-save-files" "mouse-highlight" "make-pointer-invisible"
                  "use-system-tooltips" "menu-prompting" "minibuffer-follows-selected-frame"
                  "open-paren-in-column-0-is-defun-start"
                  "visible-cursor" "make-cursor-line-fully-visible"
                  "mode-line-in-non-selected-windows" "auto-hscroll-mode"
                  "display-hourglass" "display-line-numbers-current-absolute"))
    (el-defvar (el-intern name) t))
  (dolist (name '("word-wrap" "indicate-empty-lines" "indicate-buffer-boundaries"
                  "fringe-indicator-alist" "fringe-cursor-alist"
                  "scroll-up-aggressively" "scroll-down-aggressively" "line-spacing"
                  "display-line-numbers-width" "display-line-numbers-widen"
                  "display-fill-column-indicator" "display-fill-column-indicator-character"))
    (el-defvar (el-intern name) nil)
    (el-make-variable-buffer-local (el-intern name)))
  (dolist (name '("cursor-type" "selective-display-ellipses" "cursor-in-non-selected-windows"
                  "display-fill-column-indicator-column"))
    (el-defvar (el-intern name) t)
    (el-make-variable-buffer-local (el-intern name)))
  (el-defvar (el-intern "charset-map-path")
             (list (concatenate 'string (editor-variable "data-directory") "charsets")))
  (el-defvar (el-intern "report-emacs-bug-address") "bug-gnu-emacs@gnu.org")
  (el-defvar (el-intern "max-mini-window-height") 0.25d0)
  (el-defvar (el-intern "frame-inhibit-implied-resize") (list (el-intern "tab-bar-lines")))
  (el-defvar (el-intern "iconify-child-frame") (el-intern "iconify-top-level"))
  (el-defvar (el-intern "delete-frame-choose-selected") (el-intern "mru"))
  (el-defvar (el-intern "auto-save-interval") 0)
  (el-defvar (el-intern "polling-period") 2d0)
  (el-defvar (el-intern "double-click-time") 500)
  (el-defvar (el-intern "double-click-fuzz") 3)
  (el-defvar (el-intern "debug-on-event") (el-intern "sigusr2"))
  (el-defvar (el-intern "undo-limit") 160000)
  (el-defvar (el-intern "undo-strong-limit") 240000)
  (el-defvar (el-intern "undo-outer-limit") 24000000)
  (el-defvar (el-intern "recenter-redisplay") (el-intern "tty"))
  (el-defvar (el-intern "hscroll-margin") 5)
  (el-defvar (el-intern "hscroll-step") 0)
  (el-defvar (el-intern "line-number-display-limit-width") 200)
  (el-defvar (el-intern "overline-margin") 2)
  (el-defvar (el-intern "underline-minimum-offset") 1)
  (el-defvar (el-intern "void-text-area-pointer") (el-intern "arrow"))
  (el-defvar (el-intern "hourglass-delay") 1)
  (el-defvar (el-intern "display-line-numbers-major-tick") 0)
  (el-defvar (el-intern "display-line-numbers-minor-tick") 0))

(defun editor-initialize ()
  (install-host-queries)
  (install-interop)
  (dolist (name '("load-prefer-newer" "after-load-functions"
                  "disabled-command-function" "prefix-arg" "current-prefix-arg"
                  "this-command" "this-original-command" "real-this-command" "real-last-command"
                  "last-input-event" "use-dialog-box" "tab-bar-mode"
                  "history-delete-duplicates" "pre-command-hook" "post-command-hook" "command-history"
                  "delayed-warnings-list" "memory-full"
                  "window-system" "initial-window-system" "standard-display-table"
                  "source-directory" "installation-directory" "before-init-time" "after-init-time"
                  "command-line-default-directory" "after-load-alist" "executing-kbd-macro"
                  ;; A text frame with integral rows and explicit paste.
                  "auto-window-vscroll" "highlight-nonselected-windows"
                  "select-active-regions" "interprogram-cut-function" "interprogram-paste-function"))
    (el-defvar (el-intern name) nil))
  ;; Mirimacs has no GNU configure arguments or HAVE_* feature list.
  ;; Libraries use these strings for searches even in text mode.
  (el-defvar (el-intern "system-configuration-options") "")
  (el-defvar (el-intern "system-configuration-features") "")
  (el-defvar (el-intern "inhibit-point-motion-hooks") t)
  (el-defvar (el-intern "command-line-args") (list "mirimacs" "-Q" "--batch"))
  (el-defvar (el-intern "invocation-name") "mirimacs")
  (el-defvar (el-intern "invocation-directory") nil)
  (el-defvar (el-intern "user-emacs-directory") "/.emacs.d/")
  (el-defvar (el-intern "temporary-file-directory") "/tmp/")
  (el-defvar (el-intern "small-temporary-file-directory") nil)
  (el-defvar (el-intern "data-directory") "/.mirimacs/31.1/etc/")
  (editor-initialize-options)
  (el-defvar (el-intern "configure-info-directory") "/.mirimacs/31.1/info")
  (el-defvar (el-intern "doc-directory") (editor-variable "data-directory"))
  ;; GNU's 32-bit interactive defaults. Libraries can bind and restore
  ;; these hints, but the host controls collection of WasmGC objects.
  (el-defvar (el-intern "gc-cons-threshold") 400000)
  (el-defvar (el-intern "gc-cons-percentage") 0.1d0)
  ;; Count editor collections only. The Wasm host does not expose
  ;; its own collection count or elapsed times to the editor.
  (el-defvar (el-intern "gcs-done") 0)
  (el-defvar (el-intern "gc-elapsed") 0d0)
  (editor-set "exec-directory" "/.mirimacs/31.1/libexec/")
  ;; In-memory pipes do not provide asynchronous child processes.
  (el-defvar (el-intern "eshell-supports-asynchronous-processes") nil)
  ;; The browser has an in-memory home at /. Only its private filesystem
  ;; belongs to the snapshot. Node resolves the user's home at connection.
  (miricl:target-case
    (:browser
     (ensure-directories-exist (editor-variable "temporary-file-directory"))
     (ensure-directories-exist (editor-variable "user-emacs-directory")))
    (:node nil))
  (el-defvar (el-intern "dump-mode") "pbootstrap")
  (el-defvar (el-intern "max-lisp-eval-depth") 1600)
  (el-defvar (el-intern "noninteractive") t)
  ;; Neither display adapter exposes a serial port speed. Use the same
  ;; estimate as GNU Emacs's text console in term.c.
  (el-defvar (el-intern "baud-rate") 19200)
  (el-defvar (el-intern "purify-flag") nil)
  (el-defvar (el-intern "mirimacs--batch-output") nil)
  (editor-set "system-type" (el-intern "mirimacs"))
  (el-defvar (el-intern "history-length") 100)
  (editor-set "default-directory" "/")
  (editor-set "load-path" (list *editor-root*))
  (setq *el-library-root* "/.mirimacs/"
        *el-library-files* (make-hash-table :test 'equal))
  (dolist (pair '(("string-equal" . "string=") ("string-lessp" . "string<")
                  ("string-greaterp" . "string>")))
    (el-fset (el-intern (car pair)) (el-indirect (el-intern (cdr pair)))))
  (values))

(defun editor-slashes (name)
  ;; The file name component functions operate on strings. Validation
  ;; for filesystem access happens when expanding a guest path.
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  (setq name (el-string name))
  (if (and *editor-windows-root* (find #\\ name)) (substitute #\/ #\\ name) name))

(defun editor-drive-p (path &optional (start 0))
  (and *editor-windows-root* (>= (length path) (+ start 2)) (char= (char path (1+ start)) #\:)
       (char<= #\A (char-upcase (char path start)) #\Z)))

(defun editor-guest-name (name &optional probe)
  ;; The standalone launcher mounts the current volume at /. Never
  ;; redirect a path on another drive or share into this one. File
  ;; predicates and path searches can skip inaccessible volumes.
  (let ((path (editor-slashes (editor-filename-string name))))
    (if (and *editor-windows-root*
             (or (editor-drive-p path) (and (>= (length path) 2) (string= path "//" :end1 2))))
        (let ((end (1- (length *editor-windows-root*))))
          (unless (and (>= (length path) end)
                       (string-equal path *editor-windows-root* :end1 end :end2 end)
                       (or (editor-drive-p path) (= end (length path)) (char= #\/ (char path end))))
            (when probe (return-from editor-guest-name nil))
            (el-signal "file-error" (list "Path outside the mounted Windows volume" name)))
          (if (and (= end (length path)) (not (editor-drive-p path))) "/" (subseq path end)))
        path)))

(defun editor-directory (name)
  (setq name (editor-slashes name))
  (let ((slash (position #\/ name :from-end t)))
    (when slash (subseq name 0 (1+ slash)))))

(defun editor-basename (name)
  (setq name (editor-slashes name))
  (subseq name (1+ (or (position #\/ name :from-end t) -1))))

(defun editor-directory-spelling (name)
  (let ((path (editor-slashes name)))
    (if (and (editor-drive-p path) (upper-case-p (char path 0)))
        (string-downcase path :end 1) path)))

(defun editor-as-directory (name)
  (setq name (editor-directory-spelling name))
  (cond ((equal name "") "./")
        ((char= (char name (1- (length name))) #\/) name)
        (t (concatenate 'string name "/"))))

(defun editor-absolute-p (name)
  (setq name (editor-slashes name))
  (or (eql (position #\/ name) 0)
      (and (editor-drive-p name) (> (length name) 2) (char= #\/ (char name 2)))))

(defun editor-home-prefix (name)
  ;; There is one account in the mounted environment. An unrecognized
  ;; ~name is a relative file name, not a reference to the current user.
  (when (and (plusp (length name)) (char= #\~ (char name 0)))
    (let ((end (or (position #\/ name) (length name)))
          (login (editor-variable "user-login-name")))
      (when (or (= end 1)
                (and (el-string-p login) (string= name (el-string login) :start1 1 :end1 end)))
        end))))

(defun editor-expand-home (prefix)
  ;; A bare ~ follows process-environment. A named account uses its
  ;; mounted home even while HOME has a different dynamic binding.
  (let* ((value (when (= prefix 1)
                  (el-environment-entry "HOME" (editor-variable "process-environment"))))
         (home (if (el-string-p value) (editor-guest-name value) *editor-home*)))
    (unless (editor-absolute-p home)
      (let ((cwd (el-cell (el-intern "command-line-default-directory"))))
        (setq home (concatenate 'string (if (el-string-p cwd) (editor-as-directory (editor-guest-name cwd)) "/")
                                home))))
    (editor-directory-file home)))

(defun editor-expand (name &optional directory probe)
  (let* ((name (editor-guest-name name probe))
         (dir (editor-guest-name (or directory (editor-variable "default-directory") "/") probe))
         (home (and name (editor-home-prefix name)))
         (path (cond ((not (and name dir)) (return-from editor-expand nil))
                     ((editor-absolute-p name) name)
                     (home (let ((dir (editor-expand-home home)))
                             (if (= home (length name)) dir
                                 (concatenate 'string (editor-as-directory dir) (subseq name (1+ home))))))
                     (t (concatenate 'string (editor-as-directory dir) name))))
         (parts nil))
    (loop for a = 0 then (1+ b)
          for b = (position #\/ path :start a) for part = (subseq path a b)
          do (cond ((equal part "..") (pop parts))
                   ((not (member part '("" ".") :test #'equal)) (push part parts)))
          while b)
    (with-output-to-string (out)
      (dolist (part (reverse parts)) (write-char #\/ out) (write-string part out))
      (when (or (not parts) (and (plusp (length path)) (char= (char path (1- (length path))) #\/)))
        (write-char #\/ out)))))

(defun editor-private-path-p (path)
  ;; The catalog owns its top-level directory even without a trailing slash.
  (el-private-library-p (editor-as-directory path)))

;; Elisp passes literal names to file operations. CL pathname operations
;; interpret '*' even inside a component. Resolve the VM's private file
;; services at compile time so the editor can use their exact storage keys.
(defmacro editor-file-service (name &rest args)
  (cons (miricl-compiler::compiler-primitive 10 1 (symbol-name name)) args))

(defun editor-file-key (path)
  ;; A file name handler may have returned a noncanonical path. Keep
  ;; volume checks and component normalization in the editor expander.
  (string-trim "/" (editor-expand path "/")))

(defun editor-file-kind (path)
  (let ((key (editor-file-key path)))
    (cond ((editor-file-service %%filesystem 4 key nil) :directory)
          ((editor-file-service %%source-file-p key) :file))))

(defun editor-directory-p (path)
  (if (editor-private-path-p path)
      (let ((dir (string-right-trim "/" path)) (n (length *editor-root*)))
        (or (gethash dir *editor-data-directories*)
            (equal dir *editor-root*)
            (and (< (length dir) n) (char= (char *editor-root* (length dir)) #\/)
                 (string= dir *editor-root* :end2 (length dir)))
            (and (> (length dir) n) (char= (char dir n) #\/)
                 (string= dir *editor-root* :end1 n)
                 (not (null (member (subseq dir (1+ n)) *editor-directories* :test #'equal))))))
      (handler-case
          (eq (editor-file-kind path) :directory)
        (file-error () nil))))

(def-el "internal--define-uninitialized-variable" (symbol &optional doc)
  (el-mark-special symbol)
  (when doc (el-put symbol (el-intern "variable-documentation") doc))
  symbol)

(defun editor-name-operation (filename operation local &optional allow-nil)
  ;; File name handlers receive the name exactly as supplied. A local
  ;; path enters the component functions without prior expansion.
  (let* ((op (el-intern operation)) (handler (editor-file-handler filename op)))
    (if handler
        (let ((value (el-funcall handler op filename)))
          (cond ((el-string-p value) value)
                (allow-nil nil)
                (t (el-error "Invalid handler in `file-name-handler-alist'"))))
        (funcall local filename))))

(def-el "file-name-as-directory" (name)
  (editor-name-operation name "file-name-as-directory" #'editor-as-directory))
(def-el "file-name-directory" (name)
  (editor-name-operation name "file-name-directory" #'editor-directory t))
(def-el "file-name-nondirectory" (name)
  (editor-name-operation name "file-name-nondirectory" #'editor-basename))

(defun editor-locate-base (filename dir expand)
  ;; GNU openp starts with the name itself for an empty search path.
  ;; A handler may return a relative name. Try default-directory once
  ;; and skip the directory if the result is still relative.
  (when (and dir (not (el-string-p dir))) (el-wrong-type "stringp" dir))
  (let ((base (if expand (editor-expand-file-name filename dir t) filename)))
    (when (and base (not (editor-absolute-p base)))
      (setq base (editor-expand-file-name base (editor-variable "default-directory") t)))
    (when base
      (setq base (editor-filename-string base))
      (when (editor-absolute-p base)
        ;; Copy the handler's result before running predicates. Drop the
        ;; quoting prefix used by executable-find for default-directory.
        (subseq base (if (and (> (length base) 2) (string= base "/:" :end1 2)) 2 0))))))

(defun editor-locate-candidate-p (file predicate)
  ;; GNU openp uses the file-exists-p handler to decide whether the
  ;; default readability test needs dispatch. Access masks are local.
  (let ((mask (and (integerp predicate) (not (minusp predicate)) predicate)))
    (cond ((and predicate (not (eq predicate t)) (not mask))
           (let ((result (el-funcall predicate file)))
             (and result (or (eq result (el-intern "dir-ok"))
                             (not (el-funcall (el-intern "file-directory-p") file))))))
          ((and (not mask) (editor-file-handler file (el-intern "file-exists-p")))
           (el-funcall (el-intern "file-readable-p") file))
          ;; A suffix or handler may introduce directory components.
          ;; Use the canonical name for the catalog and local mode table.
          (t (let ((path (editor-expand file "/" t)))
               (and path (editor-file-access-p path (or mask 4) t)))))))

(def-el "locate-file-internal" (filename path &optional suffixes predicate)
  (setq filename (editor-filename-string filename))
  (el-list-length path)
  (el-list-length suffixes)
  (let ((dirs (if (or (null path) (editor-absolute-p filename)) (list (car path)) (copy-list path)))
        (tails (or (mapcar #'editor-filename-string suffixes) (list ""))))
    (block found
      (dolist (dir dirs)
        (let ((base (editor-locate-base filename dir path)))
          (when base
            (dolist (suffix tails)
              ;; Check the actual candidate after callbacks that may
              ;; have changed a suffix, including the mounted volume.
              (let ((file (editor-guest-name (concatenate 'string base suffix) t)))
                (when (and file (editor-locate-candidate-p file predicate))
                  (return-from found file))))))))))

(def-el "file-name-absolute-p" (name)
  (or (editor-absolute-p name) (not (null (editor-home-prefix (editor-slashes name))))))
(def-el "directory-name-p" (name)
  (let ((path (editor-slashes name)))
    (and (plusp (length path)) (char= (char path (1- (length path))) #\/))))
(defun editor-directory-file (name)
  (let* ((path (editor-directory-spelling name))
         (end (length path))
         (root (if (editor-drive-p path) 3 1)))
    ;; Preserve / and //, collapse longer runs of root slashes to /.
    (unless (equal path "//")
      (loop while (and (> end root) (char= #\/ (char path (1- end)))) do (decf end)))
    (subseq path 0 end)))
(def-el "directory-file-name" (name)
  (editor-name-operation name "directory-file-name" #'editor-directory-file))
(def-el "invocation-name" () (editor-variable "invocation-name"))
(def-el "invocation-directory" () (editor-variable "invocation-directory"))
(def-el "mirimacs--runtime-version" () (or (lisp-implementation-version) "development"))
;; Select GNU's Lisp parsers on both hosts.
(def-el "libxml-available-p" () nil)
(def-el "treesit-available-p" () nil)

;; The host owns the WasmGC heap. It exposes neither a portable explicit
;; collection request nor per-Emacs-object free lists to report.
(def-el "garbage-collect" () nil)

;; Only registered library names can cross this boundary. A private path
;; missing from the image never falls back to a file in the user's tree.
(js:define-import editor-library-source ("mirimacs" "source") (:string) :promise)
(defun editor-read-library (path)
  (handler-case
      (let ((data (js:from-js (js:await (editor-library-source (subseq path (1+ (length *editor-root*))))))))
        (if (stringp data) data
            (let* ((source (el-from-js (js:property data "text")))
                   (codes (js:property data "codes"))
                   (size (el-from-js (js:property codes "length")))
                   (table (make-hash-table :test 'eql)))
              (unless (and (stringp source) (typep size '(integer 0 *)) (evenp size))
                (el-signal "file-error" (list "Invalid utf-8-emacs source" path)))
              (loop with previous = -1 for i from 0 below size by 2
                    for offset = (el-from-js (js:property codes i))
                    for code = (el-from-js (js:property codes (1+ i)))
                    do (unless (and (integerp offset) (< previous offset (length source))
                                    (= (char-code (char source offset)) #xfffd)
                                    (typep code '(integer #x110000 #x3fffff)))
                         (el-signal "file-error" (list "Invalid utf-8-emacs code" offset code path)))
                       (setf (gethash offset table) code previous offset))
              (values source table))))
    (js:javascript-error (c)
      (el-signal "file-error" (list (js:from-js (js:property (js:javascript-error-value c) "message"))
                                    path)))))

(defun editor-enable-data ()
  ;; Register the embedded files alongside external sources without
  ;; adding data directories to load-path or probing the host mount.
  (let ((root (editor-variable "data-directory")))
    (with-open-file (in "/mirimacs/data")
      (loop for name = (read-line in nil) while name
            for path = (concatenate 'string root name)
            do (setf (gethash path *el-library-files*) :data)
               (loop for end = (position #\/ path :from-end t)
                       then (position #\/ path :from-end t :end end)
                     while (and end (>= end (1- (length root))))
                     do (let ((key (subseq path 0 end)))
                          (when (gethash key *editor-data-directories*) (return))
                          (setf (gethash key *editor-data-directories*) t))))))
  (delete-file "/mirimacs/data"))

(defun editor-enable-libraries ()
  (with-open-file (in "/mirimacs/libraries")
    (loop for name = (read-line in nil) while name
          for directory = (editor-directory name)
          for path = (editor-expand name *editor-root*)
          do (setf (gethash path *el-library-files*) :external)
             (when directory
               (pushnew (string-right-trim "/" directory) *editor-directories* :test #'equal))))
  (delete-file "/mirimacs/libraries")
  (let ((paths (editor-variable "load-path")))
    (dolist (dir (sort (copy-list *editor-directories*) #'string<))
      (let ((path (editor-expand dir *editor-root*)))
        (unless (member path paths :test #'equal)
          (setq paths (append paths (list path))))))
    (editor-set "load-path" paths))
  (setq *el-library-reader* #'editor-read-library))

;; Buffer hashing uses the accessible region and the visiting buffer's
;; coding system. Ordinary strings and MD5 are handled by miriel.
(el-defvar (el-intern "coding-system-for-write") nil)
(defun editor-digest-buffer (object start end)
  (unless (el-buffer-p object) (el-wrong-type "string-or-buffer-p" object))
  (el-with-thread-buffer (object)
    (values (el-buffer-value (or start (el-point-min)) (or end (el-point-max)))
            (or (editor-variable "coding-system-for-write") (editor-file-coding)))))

(setq *el-digest-buffer* #'editor-digest-buffer)

;; files.el asks which digests it can use for file-name transforms. Query
;; the running host, since the image may have been built on another one.
(defun editor-digest-methods ()
  (miricl:target-case
    (:node
     (let ((api (js:invoke (js:global "process") "getBuiltinModule" "node:crypto")))
       (unless (js:strict-equal api js:+undefined+)
         (let ((hashes (js:invoke api "getHashes")))
           (values (loop for name in '("sha1" "sha224" "sha256" "sha384" "sha512"
                                       "sha3-224" "sha3-256" "sha3-384" "sha3-512")
                         when (js:from-js (js:invoke hashes "includes" name))
                           collect (cons (el-intern name) name))
                   api)))))
    (:browser
     (let ((crypto (js:global "crypto")))
       (unless (js:strict-equal crypto js:+undefined+)
         (let ((api (js:property crypto "subtle")))
           (unless (js:strict-equal api js:+undefined+)
             (values (loop for (name id) in '(("sha1" "SHA-1") ("sha256" "SHA-256")
                                              ("sha384" "SHA-384") ("sha512" "SHA-512"))
                           collect (cons (el-intern name) id))
                     api))))))))

(def-el "secure-hash-algorithms" ()
  (cons (el-intern "md5") (mapcar #'car (editor-digest-methods))))

(defun editor-buffer-bytes (buffer)
  ;; Hash the entire text, including inaccessible portions, without moving
  ;; the gap or decoding a full buffer string. WebCrypto needs one array.
  (let* ((text (el-buffer-text buffer))
         (multi (gethash (el-intern "enable-multibyte-characters") (el-buffer-locals buffer)))
         (n (if multi (el-text-bytes text) (el-text-size text)))
         (array (js:new (js:global "Uint8Array") n)))
    (if multi
        (let ((data (el-text-data text)) (gap (el-text-byte-gap text))
              (skip (el-space-at-gap text)))
          (dotimes (i n)
            (setf (js:property array i) (aref data (if (< i gap) i (+ i skip))))))
        (let ((byte 0))
          (dotimes (i n)
            (multiple-value-bind (code next) (el-scan-code text byte nil)
              (setf (js:property array i) (logand code 255) byte next)))))
    array))

(defun editor-random-bytes (size)
  (unless (and (typep size 'fixnum) (>= size 0))
    (el-signal "error" (list "Expected a nonnegative fixnum length for iv-auto" size)))
  (handler-case
      (let ((bytes (js:new (js:global "Uint8Array") size))
            (crypto (js:global "crypto"))
            (quota 65536)) ; Web Crypto's byte limit per getRandomValues call.
        (loop for start from 0 below size by quota do
          (js:invoke crypto "getRandomValues" (js:invoke bytes "subarray" start (+ start quota))))
        bytes)
    (js:javascript-error () (el-error "Cannot generate ~D random bytes" size))))

(defun editor-digest-octets (array)
  (let* ((count (el-from-js (js:property array "length")))
         (data (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count data) (setf (aref data i) (el-from-js (js:property array i))))))

(defun editor-host-digest (algorithm content)
  (multiple-value-bind (methods api) (editor-digest-methods)
    (let* ((name (or (cdr (assoc algorithm methods))
                     (el-error "Unavailable hash algorithm ~A" (print-elisp algorithm))))
           (bytes (cond ((el-buffer-p content) (editor-buffer-bytes content))
                        ((js:valuep content) content)
                        ((stringp content)
                         (js:invoke (js:new (js:global "TextEncoder")) "encode" content))
                        (t
                         (let ((array (js:new (js:global "Uint8Array") (length content))))
                           (dotimes (i (length content) array)
                             (setf (js:property array i) (aref content i))))))))
      (editor-digest-octets
       (miricl:target-case
         (:node (js:invoke api "hash" name bytes "buffer"))
         (:browser (js:new (js:global "Uint8Array") (js:await-invoke api "digest" name bytes))))))))

(def-el "buffer-hash" (&optional buffer-or-name)
  (el-hash-hex
   (editor-host-digest (el-intern "sha1")
                       (if buffer-or-name (el-live-buffer buffer-or-name) *el-buffer*))))

(def-el "secure-hash" (algorithm object &optional start end binary)
  (let* ((algorithm (el-check-symbol algorithm))
         (md5 (eq algorithm (el-intern "md5")))
         (content (cond ((eq object (el-intern "iv-auto")) (editor-random-bytes start))
                        ;; Use the host's UTF-8 conversion for complete Unicode strings.
                        ((and (not md5) (stringp object) (not start) (not end)) object)
                        ((or (el-string-p object) (el-buffer-p object))
                         (el-digest-input object start end))
                        (t (el-signal "error" (list "Invalid object argument" (or object "nil"))))))
         (data (if md5
                   (el-md5-bytes (if (js:valuep content) (editor-digest-octets content) content))
                   (editor-host-digest algorithm content))))
    (if binary data (el-hash-hex data))))
