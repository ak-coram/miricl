;;;; Platform state normally supplied by emacs.c and the operating system.
(in-package #:miriel)

(defvar *editor-target* (miricl:target-case (:node "node") (:browser "browser")))
(defvar *editor-home* "/")
(defvar *editor-account* nil)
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
                  "open-paren-in-column-0-is-defun-start" "auto-resize-tab-bars"
                  "visible-cursor" "make-cursor-line-fully-visible"
                  "mode-line-in-non-selected-windows" "auto-hscroll-mode"
                  "display-hourglass" "display-line-numbers-current-absolute"))
    (el-defvar (el-intern name) t))
  (dolist (name '("word-wrap" "line-prefix" "wrap-prefix"
                  "indicate-empty-lines" "indicate-buffer-boundaries"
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
  ;; tab-bar.el builds icon specifications before selecting text buttons.
  (el-defvar (el-intern "tab-bar-button-margin") 1)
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
                  "kill-emacs-hook" "delayed-warnings-list" "memory-full"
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
  (el-defvar (el-intern "profiler-max-stack-depth") 16)
  (el-defvar (el-intern "profiler-log-size") 10000)
  ;; Count editor collections only. The Wasm host does not expose
  ;; its own collection count or elapsed times to the editor.
  (el-defvar (el-intern "gcs-done") 0)
  (el-defvar (el-intern "gc-elapsed") 0d0)
  (editor-set "exec-directory" "/.mirimacs/31.1/libexec/")
  ;; The browser has an in-memory home at /. Only its private filesystem
  ;; belongs to the snapshot. Node resolves the user's home at connection.
  (miricl:target-case
    (:browser
     ;; Only Node can use Eshell's make-process path. The browser
     ;; defines make-process for in-memory pipes.
     (el-defvar (el-intern "eshell-supports-asynchronous-processes") nil)
     (ensure-directories-exist (editor-variable "temporary-file-directory"))
     (ensure-directories-exist (editor-variable "user-emacs-directory")))
    (:node nil))
  (el-defvar (el-intern "dump-mode") "pbootstrap")
  (el-defvar (el-intern "max-lisp-eval-depth") 1600)
  (el-defvar (el-intern "noninteractive") t)
  ;; Node emits terminal escapes directly and the browser draws on a
  ;; canvas. Neither adapter consults a terminfo database.
  (el-defvar (el-intern "system-uses-terminfo") nil)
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

(defun editor-host-account ()
  ;; os.homedir follows HOME. Only userInfo supplies the login and
  ;; home from the same account record, independent of the environment.
  (miricl:target-case
    (:node
     (handler-case
         (let* ((os (js:invoke (js:global "process") "getBuiltinModule" "node:os"))
                (user (js:invoke os "userInfo"))
                (login (js:from-js (js:property user "username")))
                (home (js:from-js (js:property user "homedir"))))
           (when (and (stringp login) (stringp home) (editor-absolute-p home))
             (cons login home)))
       ;; A container can run under a UID without an account entry.
       (js:javascript-error () nil)))
    (:browser nil)))

(defun editor-home-prefix (name)
  ;; There is one account in the mounted environment. An unrecognized
  ;; ~name is a relative file name, not a reference to the current user.
  (when (and (plusp (length name)) (char= #\~ (char name 0)))
    (let ((end (or (position #\/ name) (length name)))
          (login (or (car *editor-account*) (editor-variable "user-login-name"))))
      (when (or (= end 1)
                (and (el-string-p login) (string= name (el-string login) :start1 1 :end1 end)))
        end))))

(defun editor-expand-home (prefix)
  ;; A bare ~ follows process-environment. A named account uses its
  ;; mounted home even while HOME has a different dynamic binding.
  (let* ((value (if (= prefix 1)
                    (el-environment-entry "HOME" (editor-variable "process-environment"))
                    (cdr *editor-account*)))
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

(defun editor-stored-file-kind (path)
  (let ((key (editor-file-key path)))
    (cond ((editor-file-service %%filesystem 4 key nil) :directory)
          ((editor-file-service %%source-file-p key) :file))))

(miricl:target-case
  (:node nil)
  (:browser
   ;; A regular file has one backing name in the VM. Extra names and
   ;; symbolic links are directory entries in the editor's filesystem.
   (defstruct editor-link names target)
   (defvar *editor-virtual-links* (make-hash-table :test 'equal))

   (defun editor-virtual-kind (name)
     ;; Entry operations, including replacement, see dangling links.
     (if (gethash name *editor-virtual-links*) :file (editor-stored-file-kind name)))

   (defun editor-virtual-path (path &optional nofollow probe)
     ;; Expand link targets component by component. In a relative target
     ;; a ".." after another link refers to the resolved parent. A cycle
     ;; is a second visit while expanding the same link, not a second
     ;; occurrence later in the path (as in self/self/file for self -> .).
     (when (or (and (zerop (hash-table-count *editor-virtual-links*))
                    (or (zerop (length path)) (char/= #\/ (char path (1- (length path))))))
               (editor-private-path-p path))
       (return-from editor-virtual-path path))
     (let ((text (editor-expand path "/")) (start 1) (dir "/") stack)
       (flet ((fail (message &optional missing)
                ;; Only a missing target lets file-writable-p fall back
                ;; to the permissions of the link's parent directory.
                (when probe (return-from editor-virtual-path (values nil missing)))
                (el-signal "file-error" (list message path))))
         (loop
           (let* ((end (position #\/ text :start start))
                  (part (subseq text start end))
                  (name (cond ((or (equal part "") (equal part ".")) (editor-directory-file dir))
                              ((equal part "..")
                               (editor-directory-file (editor-directory (editor-directory-file dir))))
                              (t (concatenate 'string dir part))))
                  (expanding stack)
                  (link (gethash name *editor-virtual-links*))
                  (target (and link (editor-link-target link))))
             (when (editor-private-path-p name) (fail "Reserved editor library"))
             (cond
               ((and target (or end stack (not nofollow)))
                (when (assoc name stack :test #'equal) (fail "Symbolic link loop"))
                (push (list name text end) stack)
                (setq text target start 0)
                (when (editor-absolute-p target) (setq dir "/" start 1)))
               (t
                (loop while (and (null end) stack)
                      do (destructuring-bind (previous source next) (pop stack)
                           (declare (ignore previous))
                           (setq text source end next)))
                (unless end
                  (return (if (and link (not nofollow)) (car (editor-link-names link)) name)))
                ;; A slash after the target, including a final slash in
                ;; the original name, requires an actual directory.
                (when (or expanding link (= (1+ end) (length text)))
                  (case (editor-virtual-kind name)
                    (:directory)
                    (:file (fail "Not a directory"))
                    (otherwise (fail "No such directory" t))))
                (setq dir (editor-as-directory name) start (1+ end)))))))))))

(defun editor-file-kind (path)
  (miricl:target-case
    (:node (editor-stored-file-kind path))
    (:browser
     (let ((resolved (editor-virtual-path path nil t)))
       (when resolved (editor-stored-file-kind resolved))))))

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

;; Consecutive searches of the read-only library tree can repeat for
;; every symbol in the editor. Remember only an ordinary, successful
;; search. Never memoize a host lookup, a handler or a predicate call.
(defvar *editor-last-library-search* nil)
(defvar *editor-catalog-search* nil)

(defun editor-search-patterns (probe)
  ;; File handlers see each expansion and candidate. Only reuse a miss
  ;; when each regexp and its applicable operations are unchanged. A
  ;; positive minimum excludes syntax, case and category dependent tests.
  (let ((handlers (el-value (el-intern-literal "file-name-handler-alist"))))
    (when (or (el-value (el-intern-literal "inhibit-file-name-operation"))
              (and handlers (el-value (el-intern-literal "search-spaces-regexp"))))
      (return-from editor-search-patterns :unsafe))
    (el-list-length handlers)
    (loop for pair in handlers
          for pattern = (and (consp pair) (el-string-data (car pair)))
          for handler = (and (consp pair) (cdr pair))
          for ops = (and (symbolp handler) (el-get handler (el-intern-literal "operations")))
          unless (and (stringp pattern) (plusp (nth-value 3 (el-regexp-parse pattern)))
                      (or (null ops) (handler-case (el-list-length ops) (elisp-error () nil))))
            do (return :unsafe)
          collect (list (if probe pattern (copy-seq pattern))
                        (or (null ops) (not (null (member (el-intern-literal "expand-file-name") ops))))
                        (or (null ops) (not (null (member (el-intern-literal "file-exists-p") ops))))))))

(defun editor-library-search-key (filename dirs tails &optional probe)
  ;; Exclude paths affected by HOME, default-directory or a drive.
  ;; Compare live spellings only for an immediate probe. Copy every
  ;; spelling in the retained key because Lisp may mutate inputs in place.
  (when (and *el-library-reader* *el-library-root* (not *editor-windows-root*)
             (plusp (length filename)) (not (char= (char filename 0) #\~))
             (every (lambda (dir)
                      (and (stringp dir) (eq dir (el-string-data dir))
                           (plusp (length dir)) (char= (char dir 0) #\/))) dirs))
    (let ((patterns (editor-search-patterns probe)))
      (unless (eq patterns :unsafe)
        (list (if probe filename (copy-seq filename))
              (if probe dirs (mapcar #'copy-seq dirs))
              (if probe tails (mapcar #'copy-seq tails))
              patterns *el-library-files* (hash-table-count *el-library-files*)
              (if probe *el-library-root* (copy-seq *el-library-root*)))))))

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
               ;; Removing /: may expose a new HOME-relative spelling.
               (when (and *editor-catalog-search*
                          (not (and path (editor-absolute-p file) (el-private-library-p path))))
                 (setq *editor-catalog-search* nil))
               (and path (editor-file-access-p path (or mask 4) t)))))))

(def-el "locate-file-internal" (filename path &optional suffixes predicate)
  (setq filename (editor-filename-string filename))
  (el-list-length path)
  (el-list-length suffixes)
  (let ((dirs (if (or (null path) (editor-absolute-p filename)) (list (car path)) (copy-list path)))
        (tails (or (mapcar #'editor-filename-string suffixes) (list "")))
        (*editor-catalog-search* (not predicate))
        (last *editor-last-library-search*))
    (block found
      (when (and *editor-catalog-search* last (equal filename (caar last))
                 (equal (car last) (editor-library-search-key filename dirs tails t)))
        (return-from found (copy-seq (cdr last))))
      (dolist (dir dirs)
        (let ((base (editor-locate-base filename dir path)))
          (when base
            (dolist (suffix tails)
              ;; Check the actual candidate after callbacks that may
              ;; have changed a suffix, including the mounted volume.
              (let ((file (editor-guest-name (concatenate 'string base suffix) t)))
                (when (and file (editor-locate-candidate-p file predicate))
                  (when *editor-catalog-search*
                    (let ((key (editor-library-search-key filename dirs tails)))
                      (when key
                        (setq *editor-last-library-search* (cons key (copy-seq file))))))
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

;; Keep a stopped log until it is read or profiling resumes. Freeze the
;; dimensions when each log is opened, as in GNU profiler.c.
(defstruct editor-memory-log table depth capacity (discarded 0))
(defvar *editor-memory-log* nil)

(defun editor-open-memory-log ()
  (let ((depth (editor-variable "profiler-max-stack-depth"))
        (capacity (editor-variable "profiler-log-size")))
    (unless (and (integerp depth) (< 0 depth array-dimension-limit))
      (el-signal "args-out-of-range" (list (el-intern "profiler-max-stack-depth") depth)))
    (unless (and (integerp capacity) (plusp capacity))
      (el-signal "args-out-of-range" (list (el-intern "profiler-log-size") capacity)))
    (make-editor-memory-log :depth depth :capacity capacity
                            :table (el-make-hash-table (el-intern ":test") (el-intern "equal")))))

(defun editor-trim-memory-log (log)
  ;; Free the least-used half. Preserve their weight in the report.
  (let ((table (editor-memory-log-table log)) entries)
    (el-maphash (lambda (k v) (push (cons k v) entries)) table)
    (loop for (trace . bytes) in (sort entries #'< :key #'cdr)
          repeat (ceiling (editor-memory-log-capacity log) 2)
          do (incf (editor-memory-log-discarded log) bytes)
             (el-remhash trace table))))

(defun editor-record-allocation (name sequence)
  ;; Count logical payload bytes. References use the editor's 32-bit
  ;; model. Object headers, host padding and transient copies are unknown.
  (let* ((n (length sequence))
         (bytes (cond ((el-byte-string-p sequence) n)
                      ((bit-vector-p sequence) (ceiling n 8))
                      ((listp sequence) (* 8 n))
                      (t (* 4 n)))))
    (when (plusp bytes)
      (miricl-threads:without-interrupts
        ;; A different green thread may have stopped and drained the log
        ;; since the allocating caller read its observer.
        (unless *el-allocation-observer* (return-from editor-record-allocation nil))
        (let* ((log *editor-memory-log*)
               (table (editor-memory-log-table log))
               (trace (make-array (editor-memory-log-depth log) :initial-element nil))
               (stack (if name (el-primitive-frames (list t (el-intern name))) *el-frames*)))
          (loop for frame in stack for i below (length trace)
                do (setf (aref trace i) (second frame)))
          (let ((count (el-gethash trace table)))
            (when (and (null count) (>= (el-hash-count table) (editor-memory-log-capacity log)))
              (editor-trim-memory-log log))
            (el-puthash trace (min most-positive-fixnum (+ (or count 0) bytes)) table)))))))

(def-el "profiler-memory-running-p" () (not (null *el-allocation-observer*)))
(def-el "profiler-memory-start" ()
  (miricl-threads:without-interrupts
    (when *el-allocation-observer* (el-error "Memory profiler is already running"))
    (unless *editor-memory-log* (setq *editor-memory-log* (editor-open-memory-log)))
    (setq *el-allocation-observer* #'editor-record-allocation)
    t))
(def-el "profiler-memory-stop" ()
  (miricl-threads:without-interrupts
    (prog1 (not (null *el-allocation-observer*)) (setq *el-allocation-observer* nil))))
(def-el "profiler-memory-log" ()
  (miricl-threads:without-interrupts
    (when *editor-memory-log*
      (let* ((log *editor-memory-log*) (table (editor-memory-log-table log))
             (discarded (editor-memory-log-discarded log)))
        (setq *editor-memory-log* (and *el-allocation-observer* (editor-open-memory-log)))
        (when (plusp discarded)
          (el-puthash (vector (el-intern "Discarded Samples") nil) (min most-positive-fixnum discarded) table))
        table))))

;; The GNU report combines closures from a common definition. Distinct
;; opaque functions have no source slot to compare.
(def-el "function-equal" (f1 f2)
  (or (el-eq f1 f2)
      (and (el-closure-p f1) (el-closure-p f2)
           (let ((body (getf (el-lambda-info f1) :source-body)))
             (and body (eq body (getf (el-lambda-info f2) :source-body)))))))

;; The host owns the WasmGC heap. Browsers cannot force collection.
(def-el "garbage-collect" ()
  (miricl:target-case
    (:node
     ;; WeakRef targets stay alive through the current JavaScript job.
     ;; Request collection in the next turn using a local inspector session.
     (let* ((process (js:global "process"))
            (api (js:invoke process "getBuiltinModule" "node:inspector/promises")))
       (unless (js:strict-equal api js:+undefined+)
         (js:await-invoke (js:invoke process "getBuiltinModule" "node:timers/promises") "setImmediate")
         (let ((session (js:new (js:property api "Session"))))
           (js:invoke session "connect")
           (unwind-protect (js:await-invoke session "post" "HeapProfiler.collectGarbage")
             (js:invoke session "disconnect"))))))
    (:browser nil))
  ;; The host does not expose Emacs's per-type heap statistics.
  nil)

;; Only registered library names can cross this boundary. A private path
;; missing from the image never falls back to a file in the user's tree.
(js:define-import editor-library-source ("mirimacs" "source") (:string) :promise)
(defun editor-read-library (path)
  (handler-case
      (let* ((name (subseq path (1+ (length *editor-root*))))
             ;; Only the main catalog shares its source with ldefs-boot.
             (source (if (equal name "loaddefs.el") "ldefs-boot.el" name))
             (data (js:from-js (js:await (editor-library-source source)))))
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
            do (setf (gethash path *el-library-files*)
                     (if (and (el-completion-prefix-p "themes/" name)
                              (string= ".el" name :start2 (- (length name) 3)))
                         :embedded :data))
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
      ;; Match GNU's SUBDIRS_SUBDIRS and update-subdirs. Keep the full
      ;; catalog, but resolve CEDET and LEIM children by qualified names
      ;; so e.g. srecode/dictionary cannot shadow net/dictionary.
      (unless (or (equal dir "term") (el-completion-prefix-p "cedet/" dir)
                  (el-completion-prefix-p "leim/" dir))
        (let ((path (editor-expand dir *editor-root*)))
          (unless (member path paths :test #'equal)
            (setq paths (append paths (list path)))))))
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

;; Web Crypto omits SHA-224 and SHA-3. Process encoded octets a block
;; at a time, keeping only the working state and synthesizing padding.
(miricl:target-case
  (:node nil)
  (:browser
   ;; FIPS 180-4, sections 4.1.2, 4.2.2, 5 and 6.2–6.3.
   (defun editor-sha224 (bytes)
     (let* ((k #(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
                  #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
                  #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
                  #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
                  #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
                  #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
                  #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
                  #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))
            (state (vector #xc1059ed8 #x367cd507 #x3070dd17 #xf70e5939
                           #xffc00b31 #x68581511 #x64f98fa7 #xbefa4fa4))
            (size (length bytes)) (end (* 64 (ceiling (+ size 9) 64)))
            (w (make-array 64)) (result (make-array 28 :element-type '(unsigned-byte 8))))
       (flet ((octet (i)
                (cond ((< i size) (aref bytes i)) ((= i size) #x80) ((< i (- end 8)) 0)
                      (t (ldb (byte 8 (* 8 (- end i 1))) (* size 8)))))
              (u32 (x) (logand #xffffffff x))
              (rotr (x n) (logior (ash x (- n)) (logand #xffffffff (ash x (- 32 n))))))
         (loop for start from 0 below end by 64 do
           (dotimes (i 16)
             (let ((p (+ start (* i 4))))
               (setf (aref w i) (logior (ash (octet p) 24) (ash (octet (+ p 1)) 16)
                                        (ash (octet (+ p 2)) 8) (octet (+ p 3))))))
           (loop for i from 16 below 64
                 for x = (aref w (- i 15)) for y = (aref w (- i 2))
                 do (setf (aref w i)
                          (u32 (+ (aref w (- i 16)) (logxor (rotr x 7) (rotr x 18) (ash x -3))
                                  (aref w (- i 7)) (logxor (rotr y 17) (rotr y 19) (ash y -10))))))
           (let ((a (aref state 0)) (b (aref state 1)) (c (aref state 2)) (d (aref state 3))
                 (e (aref state 4)) (f (aref state 5)) (g (aref state 6)) (h (aref state 7)))
             (dotimes (i 64)
               (let ((t1 (+ h (logxor (rotr e 6) (rotr e 11) (rotr e 25))
                            (logxor (logand e f) (logandc2 g e)) (aref k i) (aref w i)))
                     (t2 (+ (logxor (rotr a 2) (rotr a 13) (rotr a 22))
                            (logxor (logand a b) (logand a c) (logand b c)))))
                 (setq h g g f f e e (u32 (+ d t1)) d c c b b a a (u32 (+ t1 t2)))))
             (loop for word in (list a b c d e f g h) for i from 0
                   do (setf (aref state i) (u32 (+ word (aref state i))))))))
       ;; SHA-224 emits the first seven state words in big-endian order.
       (dotimes (i 28 result)
         (setf (aref result i) (ldb (byte 8 (* 8 (- 3 (mod i 4)))) (aref state (floor i 4)))))))

   ;; FIPS 202, section 3. Keccak-f[1600] stores lane (x,y) at x + 5y.
   (defun editor-keccak-f (a b c)
     (let ((rho #(0 1 62 28 27 36 44 6 55 20 3 10 43 25 39 41 45 15 21 8 18 2 61 56 14))
           (rc #(#x0000000000000001 #x0000000000008082 #x800000000000808a #x8000000080008000
                 #x000000000000808b #x0000000080000001 #x8000000080008081 #x8000000000008009
                 #x000000000000008a #x0000000000000088 #x0000000080008009 #x000000008000000a
                 #x000000008000808b #x800000000000008b #x8000000000008089 #x8000000000008003
                 #x8000000000008002 #x8000000000000080 #x000000000000800a #x800000008000000a
                 #x8000000080008081 #x8000000000008080 #x0000000080000001 #x8000000080008008)))
       (flet ((rotl (x n) (logior (logand #xffffffffffffffff (ash x n)) (ash x (- n 64)))))
         (loop for constant across rc do
           ;; Theta uses the column parities of the previous state.
           (dotimes (x 5)
             (setf (aref c x) (logxor (aref a x) (aref a (+ x 5)) (aref a (+ x 10))
                                      (aref a (+ x 15)) (aref a (+ x 20)))))
           (dotimes (x 5)
             (let ((d (logxor (aref c (mod (1- x) 5)) (rotl (aref c (mod (1+ x) 5)) 1))))
               ;; Rho and pi rotate each updated lane into its new position.
               (dotimes (y 5)
                 (let ((i (+ x (* 5 y))) (j (+ y (* 5 (mod (+ (* 2 x) (* 3 y)) 5)))))
                   (setf (aref b j) (rotl (logxor (aref a i) d) (aref rho i)))))))
           ;; Chi mixes each row, then iota adds the round constant.
           (loop for row from 0 below 25 by 5 do
             (dotimes (x 5)
               (setf (aref a (+ row x))
                     (logxor (aref b (+ row x))
                             (logandc2 (aref b (+ row (mod (+ x 2) 5)))
                                       (aref b (+ row (mod (1+ x) 5))))))))
           (setf (aref a 0) (logxor (aref a 0) constant))))))

   ;; FIPS 202, sections 5 and 6.1. All four outputs fit in one rate block.
   (defun editor-sha3 (bytes count)
     (let ((rate (- 200 (* 2 count))) (size (length bytes))
           (state (make-array 25 :initial-element 0)) (b (make-array 25)) (c (make-array 5))
           (result (make-array count :element-type '(unsigned-byte 8))))
       (flet ((absorb (i octet)
                (let ((j (floor i 8)))
                  (setf (aref state j) (logxor (aref state j) (ash octet (* 8 (mod i 8))))))))
         (loop for start from 0 to size by rate for n = (min rate (- size start)) do
           (dotimes (i n) (absorb i (aref bytes (+ start i))))
           (when (< n rate)
             ;; SHA-3 suffix and pad10*1 may share the same final byte.
             (absorb n #x06)
             (absorb (1- rate) #x80))
           (editor-keccak-f state b c)))
       (dotimes (i count result)
         (setf (aref result i) (ldb (byte 8 (* 8 (mod i 8))) (aref state (floor i 8)))))))))

(defun editor-byte-digests ()
  (cons (cons (el-intern "md5") #'el-md5-bytes)
        (miricl:target-case
          (:node nil)
          (:browser
           (list (cons (el-intern "sha224") #'editor-sha224)
                 (cons (el-intern "sha3-224") (lambda (bytes) (editor-sha3 bytes 28)))
                 (cons (el-intern "sha3-256") (lambda (bytes) (editor-sha3 bytes 32)))
                 (cons (el-intern "sha3-384") (lambda (bytes) (editor-sha3 bytes 48)))
                 (cons (el-intern "sha3-512") (lambda (bytes) (editor-sha3 bytes 64))))))))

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
  (append (mapcar #'car (editor-byte-digests)) (mapcar #'car (editor-digest-methods))))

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

(defun editor-js-octets (array)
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
      (editor-js-octets
       (miricl:target-case
         (:node (js:invoke api "hash" name bytes "buffer"))
         (:browser (js:new (js:global "Uint8Array") (js:await-invoke api "digest" name bytes))))))))

(def-el "buffer-hash" (&optional buffer-or-name)
  (el-hash-hex
   (editor-host-digest (el-intern "sha1")
                       (if buffer-or-name (el-live-buffer buffer-or-name) *el-buffer*))))

(def-el "secure-hash" (algorithm object &optional start end binary)
  (let* ((algorithm (el-check-symbol algorithm))
         (digest (cdr (assoc algorithm (editor-byte-digests))))
         (content (cond ((eq object (el-intern "iv-auto")) (editor-random-bytes start))
                        ;; Use the host's UTF-8 conversion for complete Unicode strings.
                        ((and (not digest) (stringp object) (not start) (not end)) object)
                        ((or (el-string-p object) (el-buffer-p object))
                         (el-digest-input object start end))
                        (t (el-signal "error" (list "Invalid object argument" (or object "nil"))))))
         (data (if digest
                   (funcall digest (if (js:valuep content) (editor-js-octets content) content))
                   (editor-host-digest algorithm content))))
    (if binary data (el-hash-hex data))))
