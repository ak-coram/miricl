;;;; Platform state normally supplied by emacs.c and the operating system.
(in-package #:miriel)

(defvar *editor-target* (miricl:target-case (:node "node") (:browser "browser")))
(defvar *editor-home* "/")
(defvar *editor-root* "/.mirimacs/31.1/lisp")
(defvar *editor-directories*
  '("emacs-lisp" "progmodes" "language" "international" "textmodes" "vc"))

(defun editor-variable (name) (el-value (el-intern name)))
(defun editor-set (name value) (el-set (el-intern name) value))

(defun editor-initialize ()
  (install-host-queries)
  (install-interop)
  (dolist (name '("load-prefer-newer" "after-load-functions"
                  "disabled-command-function" "prefix-arg" "current-prefix-arg"
                  "this-command" "this-original-command" "last-input-event" "overwrite-mode"
                  "history-delete-duplicates" "pre-command-hook" "post-command-hook" "command-history"
                  "delayed-warnings-list"
                  "system-configuration-options" "system-configuration-features"
                  "window-system" "initial-window-system" "standard-display-table"
                  "source-directory" "before-init-time" "after-init-time"
                  "after-load-alist" "executing-kbd-macro" "timer-list" "timer-idle-list"
                  ;; A single text window with integral rows and explicit paste.
                  "auto-window-vscroll" "highlight-nonselected-windows"
                  "select-active-regions" "interprogram-cut-function" "interprogram-paste-function"))
    (el-defvar (el-intern name) nil))
  (el-defvar (el-intern "inhibit-point-motion-hooks") t)
  (el-defvar (el-intern "command-line-args") (list "mirimacs" "-Q" "--batch"))
  (el-defvar (el-intern "invocation-name") "mirimacs")
  (el-defvar (el-intern "invocation-directory") nil)
  (el-defvar (el-intern "user-emacs-directory") "/.emacs.d/")
  (el-defvar (el-intern "temporary-file-directory") "/tmp/")
  (el-defvar (el-intern "small-temporary-file-directory") nil)
  (el-defvar (el-intern "data-directory") "/.mirimacs/31.1/etc/")
  ;; GNU's 32-bit interactive defaults. Libraries can bind and restore
  ;; these hints, but the host controls collection of WasmGC objects.
  (el-defvar (el-intern "gc-cons-threshold") 400000)
  (el-defvar (el-intern "gc-cons-percentage") 0.1d0)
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
  (el-defvar (el-intern "purify-flag") nil)
  (el-defvar (el-intern "mirimacs--batch-output") nil)
  (el-defvar (el-intern "system-type") (el-intern "mirimacs"))
  (el-defvar (el-intern "system-configuration") (concatenate 'string "wasm-miricl-" *editor-target*))
  (el-defvar (el-intern "emacs-version") "31.1")
  (el-defvar (el-intern "history-length") 100)
  (editor-set "default-directory" "/")
  (editor-set "load-path" (list *editor-root*))
  (setq *el-library-root* "/.mirimacs/"
        *el-library-files* (make-hash-table :test 'equal))
  (dolist (pair '(("string-equal" . "string=") ("string-lessp" . "string<")
                  ("string-greaterp" . "string>") ("format-message" . "format")))
    (el-fset (el-intern (car pair)) (el-indirect (el-intern (cdr pair)))))
  (values))

(defun editor-directory (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (let ((slash (position #\/ name :from-end t)))
    (when slash (subseq name 0 (1+ slash)))))

(defun editor-basename (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (subseq name (1+ (or (position #\/ name :from-end t) -1))))

(defun editor-as-directory (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (cond ((equal name "") "./")
        ((char= (char name (1- (length name))) #\/) name)
        (t (concatenate 'string name "/"))))

(defun editor-absolute-p (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (and (plusp (length name)) (char= (char name 0) #\/)))

(defun editor-expand (name &optional directory)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (when (find (code-char 0) name) (el-error "File name contains NUL"))
  (let* ((dir (or directory (editor-variable "default-directory") "/"))
         (path (cond ((editor-absolute-p name) name)
                     ((equal name "~") *editor-home*)
                     ((and (>= (length name) 2) (string= name "~/" :end1 2))
                      (concatenate 'string (editor-as-directory *editor-home*) (subseq name 2)))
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

(defun editor-directory-p (path)
  (if (editor-private-path-p path)
      (let ((dir (string-right-trim "/" path)) (n (length *editor-root*)))
        (or (equal dir *editor-root*)
            (and (< (length dir) n) (char= (char *editor-root* (length dir)) #\/)
                 (string= dir *editor-root* :end2 (length dir)))
            (and (> (length dir) n) (char= (char dir n) #\/)
                 (string= dir *editor-root* :end1 n)
                 (not (null (member (subseq dir (1+ n)) *editor-directories* :test #'equal))))))
      (handler-case
          (let ((found (probe-file path))) (and found (null (pathname-name found))))
        (file-error () nil))))

(def-el "internal--define-uninitialized-variable" (symbol &optional doc)
  (el-mark-special symbol)
  (when doc (el-put symbol (el-intern "variable-documentation") doc))
  symbol)

(el-primitives
 ("file-name-as-directory" (name) editor-as-directory)
 ("file-name-directory" (name) editor-directory)
 ("file-name-nondirectory" (name) editor-basename))

(def-el "file-exists-p" (name)
  (let ((path (editor-expand name)))
    (if (editor-private-path-p path)
        (or (editor-directory-p path) (not (null (gethash path *el-library-files*))))
        (not (null (probe-file path))))))
(def-el "file-readable-p" (name)
  (let ((path (editor-expand name)))
    (if (editor-private-path-p path)
        (or (not (null (gethash path *el-library-files*))) (editor-directory-p path))
        (handler-case
            (or (editor-directory-p path)
                (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                  (not (null in))))
          (file-error () nil)))))

(def-el "locate-file-internal" (filename path &optional suffixes predicate)
  (unless (stringp filename) (el-wrong-type "stringp" filename))
  (el-list-length path)
  (el-list-length suffixes)
  (let ((dirs (if (editor-absolute-p filename) (list nil) (copy-list path)))
        (tails (or (copy-list suffixes) (list "")))
        (check (or predicate (el-intern "file-readable-p"))))
    (block found
      (dolist (dir dirs)
        (let ((base (editor-expand filename (and dir (editor-expand dir)))))
          (dolist (suffix tails)
            (unless (stringp suffix) (el-wrong-type "stringp" suffix))
            (let* ((file (concatenate 'string base suffix))
                   ;; Access masks bypass file name handlers, unlike a
                   ;; caller-supplied predicate, which may accept a directory.
                   (result (if (and (integerp check) (not (minusp check)))
                               (editor-file-access-p file check)
                               (el-funcall check file))))
              (when (and result (or (eq result (el-intern "dir-ok")) (not (editor-directory-p file))))
                (return-from found file)))))))))
(def-el "file-name-absolute-p" (name) (or (editor-absolute-p name) (eql (position #\~ name) 0)))
(def-el "directory-file-name" (name)
  (if (equal name "/") name (string-right-trim "/" name)))
(def-el "system-name" () *editor-target*)
(def-el "daemonp" () nil)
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

;; files.el asks which digests it can use for file-name transforms. Use
;; the same Web Crypto operation on both targets and only advertise the
;; algorithms the host API implements.
(defvar *editor-digests*
  (mapcar (lambda (entry) (cons (el-intern (first entry)) (second entry)))
          '(("sha1" "SHA-1") ("sha256" "SHA-256") ("sha384" "SHA-384") ("sha512" "SHA-512"))))

(defun editor-subtle ()
  (miricl:target-case
    (:wasi nil)
    (otherwise
     (let ((crypto (js:global "crypto")))
       (unless (js:strict-equal crypto js:+undefined+)
         (let ((api (js:property crypto "subtle")))
           (unless (js:strict-equal api js:+undefined+) api)))))))

(def-el "secure-hash-algorithms" ()
  (when (editor-subtle) (mapcar #'car *editor-digests*)))

(def-el "secure-hash" (algorithm object &optional start end binary)
  (let* ((api (editor-subtle)) (name (cdr (assoc algorithm *editor-digests*)))
         (content
           (cond ((el-buffer-p object)
                  (el-buffer-substring (or start 1) (or end (1+ (el-text-size (el-buffer-text object))))
                                       (el-check-buffer object)))
                 ((el-string-p object) (if (or start end) (el-subseq object start end) object))
                 (t (el-wrong-type "string-or-buffer-p" object)))))
    (unless (and api name) (el-error "Unavailable hash algorithm ~A" (print-elisp algorithm)))
    (let* ((bytes (if (stringp content)
                      (js:invoke (js:new (js:global "TextEncoder")) "encode" content)
                      (let ((array (js:new (js:global "Uint8Array") (length content))))
                        (dotimes (i (length content) array)
                          (setf (js:property array i) (aref content i))))))
           (digest (js:new (js:global "Uint8Array") (js:await-invoke api "digest" name bytes)))
           (count (el-from-js (js:property digest "length")))
           (data (make-array count :element-type '(unsigned-byte 8))))
      (dotimes (i count) (setf (aref data i) (el-from-js (js:property digest i))))
      (if binary data
          (string-downcase (with-output-to-string (out)
                             (loop for byte across data do (format out "~2,'0X" byte))))))))
