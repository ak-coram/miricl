;;;; UTF-8 visits and saves for the one-window editor and files.el's find-file.
(in-package #:miriel)

(el-defvar (el-intern "buffer-file-coding-system") (el-intern "utf-8-unix"))
(el-make-variable-buffer-local (el-intern "buffer-file-coding-system"))
(el-defvar (el-intern "buffer-auto-save-file-name") nil)
(el-make-variable-buffer-local (el-intern "buffer-auto-save-file-name"))
;; No idle auto-save timer and no user init file in the -Q editor.
(el-defvar (el-intern "auto-save-timeout") nil)
(el-defvar (el-intern "user-init-file") nil)
;; No automatic saves have been made by the one-window editor.
(def-el "recent-auto-save-p" () nil)
(dolist (name '("file-name-handler-alist" "inhibit-file-name-handlers" "inhibit-file-name-operation"
                "save-buffer-coding-system" "last-coding-system-used"
                "find-file-hook" "before-save-hook" "after-save-hook" "after-insert-file-functions"))
  (el-defvar (el-intern name) nil))

(defun editor-file-handler (filename operation)
  (unless (el-string-p filename) (el-wrong-type "stringp" filename))
  ;; The latest match start wins. Keep the first handler on ties, and
  ;; search case-sensitively without updating the caller's match data.
  (let ((handlers (editor-variable "file-name-handler-alist"))
        (inhibited (and (eq operation (editor-variable "inhibit-file-name-operation"))
                        (editor-variable "inhibit-file-name-handlers")))
        (path (el-string filename)) (best -1) result)
    (unless handlers (return-from editor-file-handler nil))
    (el-list-length handlers)
    (el-list-length inhibited)
    (progv (list (el-intern "case-fold-search")) (list nil)
      (dolist (entry handlers result)
        (when (and (consp entry) (el-string-p (car entry)))
          (let* ((handler (cdr entry))
                 (ops (and (symbolp handler) (el-get handler (el-intern "operations"))))
                 (position (first (el-match-string-indices (car entry) path 0))))
            (when (and position (> position best) (not (member handler inhibited))
                       (or (null ops) (progn (el-list-length ops) (member operation ops))))
              (setq result handler best position))))))))

(defun editor-filename-string (name)
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  (let ((text (el-string name)))
    (when (find (code-char 0) text) (el-wrong-type "filenamep" name))
    text))

(defun editor-expand-file-name (name &optional directory)
  ;; A handler may recognize the original name, the directory, or only
  ;; the expanded name. Keep internal catalog lookups on editor-expand.
  (let ((input (editor-filename-string name)) (op (el-intern "expand-file-name")))
    (flet ((handle (candidate file dir)
             (let ((fn (editor-file-handler candidate op)))
               (when fn
                 (let ((result (el-funcall fn op file dir)))
                   (unless (el-string-p result) (el-error "Invalid handler in `file-name-handler-alist'"))
                   (return-from editor-expand-file-name result))))))
      (handle name name directory)
      (let* ((dir (or directory (editor-variable "default-directory")))
             (base (if (el-string-p dir) (editor-filename-string dir) "/")))
        (handle base name base)
        (unless (editor-absolute-p base)
          (setq base (editor-expand base (unless directory "/")))
          (handle base name base))
        (let ((path (editor-expand (if (equal input "") "." input) base)))
          (handle path path base)
          path)))))

(el-primitives
 ("find-file-name-handler" (filename operation) editor-file-handler)
 ("expand-file-name" (name &optional directory) editor-expand-file-name))

(def-el "file-name-concat" (directory &rest components)
  ;; Preserve leading slashes, dots and tildes verbatim. Only nonempty
  ;; components participate in choosing the separators.
  (let (parts slash)
    (dolist (part (cons directory components))
      (when part
        (unless (el-string-p part) (el-wrong-type "stringp" part))
        (when (plusp (length part))
          (when slash (push "/" parts))
          (push part parts)
          (setq slash (/= (el-string-code part (1- (length part))) (char-code #\/))))))
    (apply #'el-concat (nreverse parts))))

(miricl:target-case
  (:node
   (js:define-import editor-host-case-insensitive-p ("mirimacs" "caseInsensitive") (:string) :boolean)
   (js:define-import editor-host-access-p ("mirimacs" "access") (:string :i32) :boolean)
   (js:define-import editor-host-regular-p ("mirimacs" "regular") (:string) :boolean)
   (js:define-import editor-host-symlink ("mirimacs" "symlink") (:string) :value)
   (js:define-import editor-host-attributes ("mirimacs" "attributes") (:string) :value)
   (js:define-import editor-host-accessible-directory-p ("mirimacs" "accessibleDirectory") (:string) :boolean))
  (:browser nil))

(defun editor-file-predicate (filename operation local)
  (let* ((path (editor-expand-file-name filename))
         (op (el-intern operation))
         (handler (editor-file-handler path op)))
    (if handler (el-funcall handler op path)
        (funcall local (editor-filename-string path)))))

(def-el "file-directory-p" (filename)
  (editor-file-predicate filename "file-directory-p" #'editor-directory-p))

(def-el "file-symlink-p" (filename)
  (editor-file-predicate
   filename "file-symlink-p"
   (lambda (path)
     (unless (editor-private-path-p path)
       (miricl:target-case
         (:node (let ((target (js:from-js (editor-host-symlink path))))
                  (when (stringp target) target)))
         (:browser nil))))))

(def-el "file-regular-p" (filename)
  (editor-file-predicate
   filename "file-regular-p"
   (lambda (path)
     (if (editor-private-path-p path)
         (not (null (gethash path *el-library-files*)))
         (miricl:target-case
           (:node (editor-host-regular-p path))
           (:browser (let ((file (probe-file path))) (and file (not (null (pathname-name file)))))))))))

(defun editor-file-access-p (path mode)
  ;; files.el combines executable, writable and readable into bits 0..2.
  ;; The packaged libraries are read-only. Only directories can be
  ;; traversed as executables in the browser's in-memory filesystem.
  (and (typep mode '(integer 0 7))
       (if (editor-private-path-p path)
           (and (not (logbitp 1 mode))
                (or (editor-directory-p path)
                    (and (not (logbitp 0 mode)) (not (null (gethash path *el-library-files*))))))
           (miricl:target-case
             (:node (editor-host-access-p path mode))
             (:browser (if (logbitp 0 mode) (editor-directory-p path)
                           (not (null (probe-file path)))))))))

(def-el "file-executable-p" (filename)
  (editor-file-predicate filename "file-executable-p" (lambda (path) (editor-file-access-p path 1))))

(def-el "file-name-case-insensitive-p" (filename)
  (editor-file-predicate
   filename "file-name-case-insensitive-p"
   (lambda (path)
     ;; The catalog and the browser's in-memory filesystem use exact names.
     (declare (ignorable path))
     (miricl:target-case
       (:node (and (not (editor-private-path-p path)) (editor-host-case-insensitive-p path)))
       (:browser nil)))))

(def-el "file-accessible-directory-p" (filename)
  (editor-file-predicate
   filename "file-accessible-directory-p"
   (lambda (path)
     (miricl:target-case
       (:node (if (editor-private-path-p path) (editor-directory-p path)
                  (editor-host-accessible-directory-p path)))
       (:browser (editor-directory-p path))))))

(defun editor-coding-receiver (buffer result)
  (unless (el-buffer-p buffer) (el-wrong-type "bufferp" buffer))
  (el-with-thread-buffer ((el-live-buffer buffer))
    (let ((point (el-point)))
      (el-insert result)
      (el-goto point)))
  (length result))

(setq *el-coding-receiver* #'editor-coding-receiver)

(defun editor-decode-text (string)
  (let* ((signature (and (plusp (length string)) (= #xfeff (char-code (char string 0)))))
         (text (if signature (subseq string 1) string))
         (base (el-intern (if signature "utf-8-with-signature" "utf-8")))
         (eol (or (el-detect-eol text) 0)))
    (values (el-convert-eol text eol nil) (aref (el-coding-eol (el-coding base)) eol))))

(defun editor-encode-text (text coding)
  (let* ((spec (el-coding coding))
         (base (el-coding-base spec))
         (signature (eq base (el-intern "utf-8-with-signature"))))
    (unless (or signature (eq base (el-intern "utf-8")))
      (el-error "Unsupported file coding system ~A" (el-symbol-name coding)))
    (let ((body (el-convert-eol text (el-coding-eol spec) t)))
      (if signature (concatenate 'string (string (code-char #xfeff)) body) body))))

(defun editor-file-coding ()
  (or (editor-variable "save-buffer-coding-system")
      (editor-variable "buffer-file-coding-system") (el-intern "utf-8-unix")))

(defun editor-export-text ()
  (editor-encode-text (el-buffer-string) (editor-file-coding)))

(defun editor-file-error (path message)
  (el-signal "file-error" (list message path)))

(dolist (name '("file-already-exists" "permission-denied"))
  (let ((sym (el-intern name)))
    (el-put sym (el-intern "error-conditions") (list sym (el-intern "file-error") (el-intern "error")))))

;; The default belongs to this editor. Never change a shared host's umask
;; or capture the machine building the image's permissions in a snapshot.
(defvar *editor-file-modes* nil)

(miricl:target-case
  (:node
   (js:define-import editor-host-file-modes ("mirimacs" "defaultFileModes") () :i32)
   (js:define-import editor-host-mkdir ("mirimacs" "makeDirectory") (:string :i32) :promise))
  (:browser nil))

(defun editor-file-modes ()
  (or *editor-file-modes* (miricl:target-case (:node (editor-host-file-modes)) (:browser #o755))))

(def-el "default-file-modes" () (editor-file-modes))
(def-el "set-default-file-modes" (mode)
  (unless (typep mode 'fixnum) (el-wrong-type "fixnump" mode))
  (setq *editor-file-modes* (logand mode #o777))
  nil)

(defun editor-directory-error (path code message)
  (if (equal code "EEXIST")
      (el-signal "file-already-exists" (list message path))
      (el-signal (cond ((equal code "ENOENT") "file-missing")
                       ((equal code "EACCES") "permission-denied")
                       (t "file-error"))
                 (list "Creating directory" message path))))

(def-el "make-directory-internal" (directory)
  ;; files.el handles file name handlers, existing directories and PARENTS.
  ;; This primitive must create exactly one new directory or signal an error.
  (let ((path (editor-expand (editor-filename-string (editor-expand-file-name directory)))))
    (when (editor-private-path-p path)
      (editor-file-error path "Reserved editor library"))
    (when (equal path "/") (editor-directory-error path "EEXIST" "File exists"))
    (miricl:target-case
      (:node
       (unless (js:can-await-p) (editor-file-error path "Creating a directory requires an asynchronous callback"))
       (handler-case (js:await (editor-host-mkdir path (editor-file-modes)))
         (js:javascript-error (c)
           (let ((error (js:javascript-error-value c)))
             (editor-directory-error path (js:from-js (js:property error "code"))
                                     (js:from-js (js:property error "message")))))))
      (:browser
       (handler-case
           (let* ((name (string-right-trim "/" path)) (parent (editor-directory name)))
             (when (probe-file name) (editor-directory-error path "EEXIST" "File exists"))
             (unless (editor-directory-p parent)
               (if (probe-file parent)
                   (editor-file-error path "Not a directory")
                   (editor-directory-error path "ENOENT" "No such file or directory")))
             (unless (nth-value 1 (ensure-directories-exist (editor-as-directory name)))
               (editor-directory-error path "EEXIST" "File exists")))
         (file-error () (editor-file-error path "Cannot create directory")))))
    nil))

(defun editor-file-path (name)
  (let ((path (editor-expand name)))
    (when (editor-private-path-p path)
      (editor-file-error path "Reserved editor library"))
    (when (equal (editor-basename path) "")
      (editor-file-error path "Expected a file name"))
    path))

(defun editor-read-file (path &optional start end)
  ;; A missing file and a file of length zero are distinct. Decode before
  ;; creating a buffer, so an invalid file cannot leave a partial visit.
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
        (when in
          (let* ((size (file-length in))
                 (from (min (or start 0) size))
                 (to (min (or end size) size))
                 (bytes (make-array (max 0 (- to from)) :element-type '(unsigned-byte 8))))
            (when (plusp from) (file-position in from))
            (unless (= (read-sequence bytes in) (length bytes))
              (editor-file-error path "Incomplete file read"))
            (handler-case (miricl-utf8:decode bytes)
              (error (c) (editor-file-error path (princ-to-string c)))))))
    (file-error () (editor-file-error path "Cannot read file"))))

(defun editor-visiting (path)
  (find path *el-buffers* :key #'el-buffer-file :test #'equal))

(defun editor-file-date (path)
  ;; A failed metadata lookup after a successful read or write leaves the
  ;; date unknown. Save conflict checks still compare the visited contents.
  (handler-case (file-write-date path) (file-error () nil)))

(miricl:target-case
  (:node
   (defun editor-node-attributes (path id-format)
     (let ((info (js:from-js (editor-host-attributes path))))
       (unless (eq info js:+null+)
         (flet ((field (key) (el-from-js (js:property info key))))
           (let* ((mode (field "mode")) (uid (field "uid"))
                  (type (case (ash mode -12)
                          (#o4 t)
                          (#o12 (let ((target (js:from-js (editor-host-symlink path))))
                                  (unless (stringp target) (return-from editor-node-attributes nil))
                                  target)))))
             ;; Use the integer nanosecond fields, including before 1970.
             (flet ((stamp (key) (el-time-convert (cons (field key) 1000000000) nil)))
               (list type (field "nlink")
                     (or (and (eq id-format (el-intern "string"))
                              (el-funcall (el-intern "user-login-name") uid)) uid)
                     (field "gid") (stamp "atimeNs") (stamp "mtimeNs") (stamp "ctimeNs")
                     (field "size") (el-funcall (el-intern "file-modes-number-to-symbolic") mode)
                     nil (field "ino") (field "dev")))))))))
  (:browser nil))

;; The private catalog and the browser filesystem have no hard links.
;; Give each expanded path a stable identifier for this editor session.
(defvar *editor-file-ids* (make-hash-table :test 'equal))
(defun editor-virtual-attributes (path library)
  (let* ((dir (editor-directory-p path))
         (name (if dir (editor-as-directory path) path))
         (size (cond (dir 0)
                     (library
                      (when (gethash path *el-library-files*)
                        (multiple-value-bind (text codes) (el-read-library path)
                          ;; Each out-of-Unicode code replaces a three-byte U+FFFD.
                          (+ (el-string-bytes text)
                             (if codes (loop for code being the hash-values of codes
                                             sum (- (el-char-bytes code) 3)) 0)))))
                     (t (with-open-file (in path :element-type '(unsigned-byte 8)
                                                 :if-does-not-exist nil)
                          (when in (file-length in)))))))
    (when size
      (let* ((date (unless (or library dir) (editor-file-date path)))
             (stamp (el-time-convert (if date (- date 2208988800) 0) nil))
             (id (or (gethash name *editor-file-ids*)
                     (setf (gethash (copy-seq name) *editor-file-ids*)
                           (1+ (hash-table-count *editor-file-ids*))))))
        (list dir 1 0 0 stamp stamp stamp size
              (if library (if dir "dr-xr-xr-x" "-r--r--r--")
                  (if dir "drwxr-xr-x" "-rw-r--r--"))
              nil id -1)))))

(def-el "file-attributes" (filename &optional id-format)
  (let* ((path (editor-expand-file-name filename))
         (op (el-intern "file-attributes"))
         (handler (editor-file-handler path op)))
    (cond (handler (if id-format (el-funcall handler op path id-format)
                       (el-funcall handler op path)))
          ((editor-private-path-p path) (editor-virtual-attributes path t))
          (t (miricl:target-case
               (:node (editor-node-attributes path id-format))
               (:browser (editor-virtual-attributes path nil)))))))

(defun editor-insert-file (filename &optional visit beg end replace)
  (let* ((path (editor-expand-file-name filename))
         (operation (el-intern "insert-file-contents"))
         (handler (editor-file-handler path operation)))
    (when handler
      (return-from editor-insert-file (el-funcall handler operation path visit beg end replace)))
    (when (and visit (or beg end)) (el-error "Cannot visit part of a file"))
    (dolist (offset (list beg end))
      (when (and offset (not (typep offset '(integer 0 *)))) (el-wrong-type "natnump" offset)))
    (when (and beg end (> beg end)) (el-signal "args-out-of-range" (list beg end)))
    (let ((source
            (if (editor-private-path-p path)
                (when (gethash path *el-library-files*)
                  (when (or visit beg end) (editor-file-error path "Expected a complete library"))
                  (multiple-value-bind (text codes) (el-read-library path)
                    (when codes (editor-file-error path "Expected Unicode buffer text"))
                    text))
                (editor-read-file path beg end))))
      (unless source (el-signal "file-missing" (list "Opening input file" path)))
      (multiple-value-bind (text coding) (editor-decode-text source)
        (let ((start (if replace (el-point-min) (el-point))) (count (length text)))
          (when replace (el-delete-region start (el-point-max)))
          (el-goto start)
          (el-insert text)
          (el-goto start)
          (editor-set "last-coding-system-used" coding)
          (when visit
            (setf (el-buffer-file *el-buffer*) path
                  (el-buffer-visited-text *el-buffer*) source
                  (el-buffer-visited-date *el-buffer*) (editor-file-date path)
                  (el-buffer-modified *el-buffer*) nil)
            (editor-set "buffer-file-coding-system" coding))
          (let ((hooks (editor-variable "after-insert-file-functions")))
            (el-list-length hooks)
            (dolist (fn (copy-list hooks))
              (let ((result (el-funcall fn count)))
                (when (integerp result) (setq count result)))))
          (list path count))))))

(el-primitives ("insert-file-contents" (filename &optional visit beg end replace) editor-insert-file))

(defun el-visited-file-modtime (buffer)
  (let ((date (el-buffer-visited-date buffer)))
    (cond ((null date) 0)
          ((eq date :missing) -1)
          ;; FILE-WRITE-DATE counts from 1900. Lisp timestamps count from 1970.
          (t (el-time-convert (- date 2208988800) nil)))))

(def-el "visited-file-modtime" () (el-visited-file-modtime *el-buffer*))
;; Neither editor backend acquires lock files.
(def-el "unlock-buffer" () nil)

(defun editor-file-buffer (path original &optional imported)
  (multiple-value-bind (text coding) (editor-decode-text (or original ""))
    (let ((shorthands (when (and (>= (length path) 3) (string= ".el" path :start2 (- (length path) 3)))
                        (el-file-shorthands text)))
          (date (if (and original (not imported)) (editor-file-date path) :missing))
          (buffer (el-create-buffer (el-unique-buffer-name (editor-basename path)))))
      (el-with-thread-buffer (buffer)
        (el-buffer-reset text path)
        (setf (el-buffer-visited-text buffer) (unless imported original)
              (el-buffer-visited-date buffer) date)
        (editor-set "default-directory" (editor-directory path))
        (editor-set "buffer-file-coding-system" coding)
        (editor-set "last-coding-system-used" coding)
        (when shorthands
          (setf (gethash (el-intern "read-symbol-shorthands") *el-locals*) shorthands))
        (el-run-hook (el-intern "find-file-hook") nil)
        (el-live-buffer buffer)))))

(defun editor-visit (name)
  (el-buffer-file (el-funcall (el-intern "find-file") name)))

(defun editor-import (text name)
  ;; Import never replaces an existing visit or a previously saved VM file.
  (unless (stringp text) (el-wrong-type "stringp" text))
  (let ((base (editor-file-path name)))
    (loop for n from 1
          for path = (if (= n 1) base (format nil "~A<~D>" base n))
          unless (or (editor-visiting path) (probe-file path)) do
            (el-funcall (el-intern "pop-to-buffer-same-window") (editor-file-buffer path text t))
            (return path))))

(miricl:target-case
  (:node
   (js:define-import editor-host-save ("mirimacs" "save") (:string :string :value :i32) :promise)
   (defun editor-write-file (path text previous)
     (unless (js:can-await-p) (editor-file-error path "Saving requires an asynchronous callback"))
     (handler-case (js:await (editor-host-save path text (js:to-js previous) (editor-file-modes)))
       (js:javascript-error (c)
         (editor-file-error path (js:from-js (js:property (js:javascript-error-value c) "message")))))))
  (:browser
   (defun editor-write-file (path text previous)
     (handler-case
         (let ((bytes (miricl-utf8:encode text)))
           (when (and previous (not (equal previous (editor-read-file path))))
             (editor-file-error path "File changed since visited"))
           (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                    :if-exists (if previous :supersede :error))
             (write-sequence bytes out)))
       (file-error () (editor-file-error path "Cannot write file"))))))

(defun editor-save (&optional name)
  (let ((buffer (or (el-buffer-base *el-buffer*) *el-buffer*)))
    (el-with-thread-buffer (buffer)
      (editor-save-current buffer name))))

(defun editor-save-current (buffer name)
  (let* ((file (el-buffer-file buffer))
         (path (editor-file-path
                (cond ((and name (equal "" (editor-basename name)))
                       (concatenate 'string name (editor-basename (or file (el-buffer-name buffer)))))
                      (name name) (file file) (t (el-error "Buffer is not visiting a file")))))
         (same (equal file path))
         (previous (and same (el-buffer-visited-text buffer))))
    (when (and (not same) (editor-visiting path))
      (editor-file-error path "Another buffer is visiting this file"))
    (when (or name (null previous) (el-buffer-modified buffer))
      (el-run-hook (el-intern "before-save-hook") nil)
      (el-set-buffer buffer)
      (let* ((text (editor-export-text))
             (date (progn (editor-write-file path text previous) (editor-file-date path))))
        ;; Commit the new file identity only after a successful close.
        (unless same
          (setf (el-buffer-name buffer)
                (el-unique-buffer-name (editor-basename path) (el-buffer-name buffer))
                (el-buffer-file buffer) path)
          (editor-set "default-directory" (editor-directory path)))
        (setf (el-buffer-visited-text buffer) text
              (el-buffer-visited-date buffer) date
              (el-buffer-modified buffer) nil)
        (editor-set "last-coding-system-used" (editor-file-coding))
        (el-run-hook (el-intern "after-save-hook") nil)))
    path))

(def-el "get-file-buffer" (filename) (editor-visiting (editor-expand filename)))
(defun editor-enable-file-visits ()
  ;; Install the host visit operation after files.el. Both Lisp callers
  ;; and the display use GNU find-file for buffer selection. The host
  ;; retains the original contents and coding for save conflict checks.
  (def-el "find-file-noselect" (filename &optional nowarn rawfile wildcards)
    (declare (ignore nowarn wildcards))
    (when rawfile (el-error "Literal file visits are unavailable"))
    (let ((path (editor-file-path filename)))
      (or (editor-visiting path) (editor-file-buffer path (editor-read-file path))))))

(def-el "save-buffer" (&optional arg)
  (declare (ignore arg))
  (when (or (el-buffer-file *el-buffer*) (el-buffer-modified *el-buffer*))
    (editor-save))
  nil)
(def-el "write-file" (filename &optional confirm)
  (declare (ignore confirm))
  (editor-save filename)
  nil)
