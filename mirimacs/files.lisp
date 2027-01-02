;;;; File visits and saves for files.el's find-file.
(in-package #:miriel)

(el-defvar (el-intern "eol-mnemonic-unix") ":")
(el-defvar (el-intern "eol-mnemonic-dos") "(DOS)")
(el-defvar (el-intern "eol-mnemonic-mac") "(Mac)")
(el-defvar (el-intern "eol-mnemonic-undecided") ":")
(el-defvar (el-intern "buffer-file-coding-system") (el-intern "utf-8-unix"))
(el-defvar (el-intern "default-file-name-coding-system") (el-intern "utf-8-unix"))
(el-defvar (el-intern "file-name-coding-system") nil)
(el-make-variable-buffer-local (el-intern "buffer-file-coding-system"))
(el-defvar (el-intern "auto-save-include-big-deletions") nil)
;; No idle auto-save timer and no user init file in the -Q editor.
(el-defvar (el-intern "auto-save-timeout") nil)
(el-defvar (el-intern "user-init-file") nil)
(el-defvar (el-intern "write-region-inhibit-fsync") t)
(dolist (name '("file-name-handler-alist" "inhibit-file-name-handlers" "inhibit-file-name-operation"
                "file-coding-system-alist" "process-coding-system-alist" "network-coding-system-alist"
                "set-auto-coding-function" "select-safe-coding-system-function"
                "save-buffer-coding-system" "last-coding-system-used" "delete-by-moving-to-trash"
                "write-region-annotate-functions" "write-region-post-annotation-function"
                "write-region-annotations-so-far"
                "find-file-hook" "before-save-hook" "after-save-hook" "after-insert-file-functions"))
  (el-defvar (el-intern name) nil))

(defun editor-handler-excludes-p (operations operation)
  ;; Only a proper, nonempty list can rule out this operation. Defer
  ;; malformed-list errors until the handler would actually be selected.
  ;; Check for cycles as we search, advancing SLOW every other step.
  (and (consp operations)
       (loop with slow = operations with advance = nil
             while (consp operations)
             when (eql (pop operations) operation) return nil
             do (when advance
                  (setq slow (cdr slow))
                  (when (eq slow operations) (return nil)))
                (setq advance (not advance))
             finally (return (null operations)))))

(defun editor-handler-position (pattern path ops operation)
  ;; GNU fast_string_match validates even excluded patterns. A positive
  ;; minimum rules out syntax, category and case lookups in the matcher
  ;; when the fold table is explicitly NIL.
  (multiple-value-bind (program groups syntax minimum leading) (el-regexp-parse pattern)
    (when (plusp minimum)
      (when (editor-handler-excludes-p ops operation)
        (return-from editor-handler-position nil))
      ;; Check the fixed prefix before scanning for a required delimiter.
      ;; A bare final literal is mandatory even after alternatives.
      (when (eq (car program) :start)
        (let ((tail (cdr program)) (i 0))
          (loop while (integerp (car tail))
                do (unless (and (< i (length path)) (= (pop tail) (char-code (char path i))))
                     (return-from editor-handler-position nil))
                   (incf i))
          (unless tail (return-from editor-handler-position 0))
          (let ((code (car (last tail))))
            (when (and (integerp code) (not (el-nonscalar-p code))
                       (not (position (code-char code) path :start i)))
              (return-from editor-handler-position nil))))))
    (first (el-match-regexp-program program groups syntax minimum leading nil
                                    path 0 nil 0 (length path) nil nil nil))))

(defun editor-file-handler (filename operation)
  (unless (el-string-p filename) (el-wrong-type "stringp" filename))
  ;; The latest match start wins. Keep the first handler on ties, and
  ;; search case-sensitively without updating the caller's match data.
  (let ((handlers (el-value (el-intern-literal "file-name-handler-alist")))
        (inhibited (and (eq operation (el-value (el-intern-literal "inhibit-file-name-operation")))
                        (el-value (el-intern-literal "inhibit-file-name-handlers"))))
        (path (el-string filename)) (best -1) result)
    (unless handlers (return-from editor-file-handler nil))
    (el-list-length handlers)
    (when inhibited (el-list-length inhibited))
    (dolist (entry handlers result)
      (when (and (consp entry) (el-string-p (car entry)))
        (let* ((handler (cdr entry))
               (ops (and (symbolp handler) (el-get handler (el-intern-literal "operations"))))
               (position (editor-handler-position (car entry) path ops operation)))
          (when (and position (> position best) (not (member handler inhibited))
                     (or (null ops) (progn (el-list-length ops) (member operation ops))))
            (when *editor-catalog-search* (setq *editor-catalog-search* nil))
            (setq result handler best position)))))))

(defun editor-filename-string (name)
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  (let ((text (el-string name)))
    (when (find (code-char 0) text) (el-wrong-type "filenamep" name))
    text))

(defun editor-expand-file-name (name &optional directory probe)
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
          (setq base (editor-expand base (unless directory "/") probe))
          (unless base (return-from editor-expand-file-name nil))
          (handle base name base))
        (let ((path (editor-expand (if (equal input "") "." input) base probe)))
          (when path (handle path path base))
          path)))))

(el-primitives
 ("find-file-name-handler" (filename operation) editor-file-handler)
 ("expand-file-name" (name &optional directory) editor-expand-file-name))

(defun editor-substitute-path (filename handlers)
  ;; A slash followed by an absolute name starts a new path. Before
  ;; expansion each such name gets a fresh handler lookup (e.g. /:).
  (unless (el-string-p filename) (el-wrong-type "stringp" filename))
  (let ((op (el-intern "substitute-in-file-name")) (start 0))
    (flet ((dispatch (name)
             (let ((handler (and handlers (editor-file-handler name op))))
               (when handler
                 (let ((result (el-funcall handler op name)))
                   (unless (el-string-p result) (el-error "Invalid handler in `file-name-handler-alist'"))
                   (return-from editor-substitute-path (values result t)))))))
      (dispatch filename)
      (let ((path (el-string filename)))
        (when (and *editor-windows-root* (find #\\ path))
          (setq path (substitute #\/ #\\ path) filename path))
        (loop for i from 1 below (length path)
              when (and (char= #\/ (char path (1- i)))
                        (or (char= #\/ (char path i))
                            (and (char= #\~ (char path i))
                                 (or (= (1+ i) (length path)) (char= #\/ (char path (1+ i)))))
                            (and (editor-drive-p path i) (< (+ i 2) (length path))
                                 (char= #\/ (char path (+ i 2))))))
              do (setq start i)
                 (when (and handlers (editor-variable "file-name-handler-alist"))
                   (dispatch (subseq filename start))))
        (if (zerop start) filename (subseq filename start))))))

(def-el "substitute-in-file-name" (filename)
  ;; Upstream env.el handles quoting, undefined names and process-environment.
  ;; Repeating that step would reinterpret dollar signs in variable values.
  (multiple-value-bind (name handled) (editor-substitute-path filename t)
    (let ((expand (el-intern "substitute-env-in-file-name")))
      (if (or handled (not (el-symbol-function expand))) name
          (let ((result (el-funcall expand name)))
            (if (eq result name) name (editor-substitute-path result nil)))))))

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
   (js:define-import editor-host-attributes ("mirimacs" "attributes") (:string :i32) :value)
   (js:define-import editor-host-set-modes ("mirimacs" "setFileModes") (:string :i32 :i32) :promise)
   (js:define-import editor-host-set-times ("mirimacs" "setFileTimes") (:string :number :i32) :promise)
   (js:define-import editor-host-file-system-info ("mirimacs" "fileSystemInfo") (:string) :value)
   (js:define-import editor-host-list-directory ("mirimacs" "listDirectory") (:string) :promise)
   (js:define-import editor-host-read-device ("mirimacs" "readDevice") (:string :number) :promise)
   (js:define-import editor-host-accessible-directory-p ("mirimacs" "accessibleDirectory") (:string) :boolean))
  (:browser nil))

(defun editor-file-predicate (filename operation local &optional strip-directory)
  (let ((path (editor-expand-file-name filename nil t)))
    (when path
      ;; GNU fileio.c strips the final separator before dispatch for
      ;; stat predicates. Access checks and readlink keep it.
      (when (and strip-directory (> (length path) 1)
                 (= (el-string-code path (1- (length path))) (char-code #\/)))
        (setq path (el-funcall (el-intern "directory-file-name") path)))
      (let* ((op (el-intern operation))
             (handler (editor-file-handler path op)))
        (if handler (el-funcall handler op path)
            (funcall local (editor-filename-string path)))))))

(def-el "file-exists-p" (filename)
  (editor-file-predicate filename "file-exists-p"
                         (lambda (path) (editor-file-access-p path 0))))

(def-el "file-directory-p" (filename)
  (editor-file-predicate filename "file-directory-p" #'editor-directory-p t))

(def-el "file-symlink-p" (filename)
  (editor-file-predicate
   filename "file-symlink-p"
   (lambda (path)
     (unless (editor-private-path-p path)
       (miricl:target-case
         (:node (let ((target (js:from-js (editor-host-symlink path))))
                  (when (stringp target) target)))
         (:browser
          (let* ((name (editor-virtual-path path t t))
                 (link (and name (gethash name *editor-virtual-links*))))
            (when link (copy-seq (editor-link-target link))))))))))

(def-el "file-regular-p" (filename)
  (editor-file-predicate
   filename "file-regular-p"
   (lambda (path)
     (if (editor-private-path-p path)
         (not (null (gethash path *el-library-files*)))
         (miricl:target-case
           (:node (editor-host-regular-p path))
           (:browser (eq (editor-file-kind path) :file)))))
   t))

;; The VM records file writes but has no directory clock or set-file-times.
;; Keep directory and explicit timestamps with the inode and mode.
(defvar *editor-virtual-files* (make-hash-table :test 'equal))
(defvar *editor-next-file-id* 0)
(defstruct editor-entry id modes stamp)
(defun editor-virtual-entry (path dir library &optional modes)
  (let ((key (if dir (editor-as-directory path) path)))
    (or (gethash key *editor-virtual-files*)
        (setf (gethash (copy-seq key) *editor-virtual-files*)
              (make-editor-entry :id (incf *editor-next-file-id*)
                                 :modes (or modes (if library (if dir #o555 #o444)
                                                      (if dir #o755 #o644))))))))

(defun editor-file-access-p (path mode &optional skip-directories)
  ;; files.el combines executable, writable and readable into bits 0..2.
  ;; The packaged libraries are read-only. The browser has one owner.
  ;; A locate-file search only needs the file table in the private tree.
  (and (typep mode '(integer 0 7))
       (if (editor-private-path-p path)
           (and (not (logbitp 1 mode))
                (or (and (not skip-directories) (editor-directory-p path))
                    (and (not (logbitp 0 mode)) (not (null (gethash path *el-library-files*))))))
           (miricl:target-case
             (:node (and (editor-host-access-p path mode)
                         (or (not skip-directories) (not (editor-directory-p path)))))
             (:browser
              (let* ((path (editor-virtual-path path nil t))
                     (kind (and path (editor-stored-file-kind path))))
                (when (and kind (or (not skip-directories) (eq kind :file)))
                  (let ((entry (editor-virtual-entry path (eq kind :directory) nil)))
                    (= mode (logand mode (ash (editor-entry-modes entry) -6)))))))))))

(defun editor-require-file-access (path mode)
  (unless (editor-file-access-p path mode)
    (el-signal "permission-denied" (list "Permission denied" path))))

(defun editor-require-output (path existing)
  (if existing (editor-require-file-access path 2)
      (editor-require-file-access (editor-directory path) 3)))

(def-el "file-readable-p" (filename)
  (editor-file-predicate filename "file-readable-p" (lambda (path) (editor-file-access-p path 4))))

(def-el "access-file" (filename message)
  (let* ((path (editor-expand-file-name filename)) (op (el-intern "access-file")))
    (unless (el-string-p message) (el-wrong-type "stringp" message))
    (let ((handler (editor-file-handler path op)))
      (cond (handler (el-funcall handler op path message))
            ((editor-file-access-p path 4) nil)
            ((editor-file-access-p path 0)
             (el-signal "permission-denied" (list message "Permission denied" filename)))
            (t (el-signal "file-missing" (list message "No such file or directory" filename)))))))

(def-el "unhandled-file-name-directory" (filename)
  ;; A handler may decline to provide any usable local directory.
  (editor-name-operation filename "unhandled-file-name-directory"
                         (lambda (name) (el-funcall (el-intern "file-name-as-directory") name)) t))

(def-el "file-executable-p" (filename)
  (editor-file-predicate filename "file-executable-p" (lambda (path) (editor-file-access-p path 1))))

(defun editor-file-creatable-p (path)
  (let ((dir (editor-directory path)))
    (and dir (editor-directory-p dir)
         (miricl:target-case
           (:node
            ;; An inaccessible file or dangling link still occupies the
            ;; name.  Check the entry without following the last link.
            (and (eq (js:from-js (editor-host-attributes path 0)) js:+null+)
                 (if *editor-windows-root* t (editor-file-access-p dir 3))))
           (:browser
            (multiple-value-bind (name missing) (editor-virtual-path path nil t)
              (and (or missing (and name (not (editor-stored-file-kind name))))
                   (editor-file-access-p dir 3))))))))

(def-el "file-writable-p" (filename)
  (editor-file-predicate
   filename "file-writable-p"
   (lambda (path)
     (and (not (editor-private-path-p path))
          (or (editor-file-access-p path 2) (editor-file-creatable-p path))))))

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
       (:browser (and (editor-directory-p path) (editor-file-access-p path 5)))))))

(dolist (entry '(("insert-file-contents" . 0) ("write-region" . 2) ("call-process" . 0)
                 ("call-process-region" . 2) ("start-process" . 2) ("open-network-stream" . 3)))
  (el-put (el-intern (car entry)) (el-intern "target-idx") (cdr entry)))

(defun editor-coding-association (target alist)
  ;; GNU fast_string_match is case sensitive and leaves match data alone.
  ;; Restore case-fold-search before invoking a coding function.
  (let ((fold (el-intern "case-fold-search")))
    (progv (list fold) (list (el-binding-value fold nil))
      (car (el-matching-tail
            alist
            (lambda (entry)
              (and (consp entry)
                   (if (el-string-p target)
                       (and (el-string-p (car entry))
                            (el-match-string-indices (car entry) target 0 nil 0 (length target)
                                                     nil nil nil))
                       (and (typep target 'fixnum) (eql target (car entry))))))
            t)))))

(defun editor-coding-pair (value)
  (cond ((consp value) value)
        ((and (el-symbol-p value) (or (null value) (gethash (el-remove-pos value) *el-codings*)))
         (cons value value))))

(def-el "find-operation-coding-system" (operation &rest arguments)
  (unless arguments (el-error "Too few arguments"))
  (let ((index (and (el-symbol-p operation) (el-get operation (el-intern "target-idx")))))
    (unless (and (typep index 'fixnum) (not (minusp index))) (el-error "Invalid first argument"))
    (when (>= index (length arguments))
      (el-error "Too few arguments for operation `~A'" (el-symbol-name (el-remove-pos operation))))
    (let* ((insertp (el-eq operation (el-intern "insert-file-contents")))
           (networkp (el-eq operation (el-intern "open-network-stream")))
           (target (nth index arguments)))
      ;; Match the file name only. The callback also needs the undecoded buffer.
      (cond ((el-string-p target))
            ((and insertp (consp target) (el-string-p (car target)) (el-buffer-p (cdr target)))
             (setq target (car target)))
            ((and networkp (or (typep target 'fixnum) (eq target t))))
            (t (el-error "Invalid argument ~D of operation `~A'"
                         (1+ index) (el-symbol-name (el-remove-pos operation)))))
      (let* ((alist (editor-variable
                     (cond ((or insertp (el-eq operation (el-intern "write-region")))
                            "file-coding-system-alist")
                           (networkp "network-coding-system-alist")
                           (t "process-coding-system-alist"))))
             (entry (editor-coding-association target alist)))
        (when entry
          (let ((value (cdr entry)))
            (or (editor-coding-pair value)
                (and (el-symbol-p value) (el-fboundp value)
                     (editor-coding-pair
                      (el-funcall value (cons operation (copy-list arguments))))))))))))

(defun editor-coded-text (result)
  ;; In a unibyte destination the decoder inserts the bytes of a
  ;; character, whereas ordinary insertion would keep only its low byte.
  (if (or (el-value (el-intern "enable-multibyte-characters")) (el-byte-string-p result))
      result
      (el-utf8-encode result t)))

(defun editor-call-coding-function (hook &rest arguments)
  ;; Explicit conversion uses safe_calln in coding.c. A failed post-read
  ;; callback still has to pass the check for a nonnegative length.
  (let ((fn (el-function hook)) (inhibit (el-intern "inhibit-redisplay")))
    (progv (list inhibit) (list (el-binding-value inhibit t))
      (handler-case (apply fn arguments) (elisp-error () nil)))))

(defun editor-post-read-conversion (hook start count &optional file)
  (unless hook (return-from editor-post-read-conversion count))
  (let* ((buffer *el-buffer*) (text (el-current-text)) (size (el-text-size text))
         (point (el-point)) (undo (el-intern "buffer-undo-list"))
         (result (el-with-thread-buffer (buffer)
                   (el-goto start)
                   (progv (list undo) (list (el-binding-value undo t))
                     (if file (el-funcall hook count) (editor-call-coding-function hook count))))))
    (unless (and (typep result 'fixnum) (not (minusp result))) (el-wrong-type "wholenump" result))
    (unless (and (eq *el-buffer* buffer) (eq text (el-current-text)))
      (el-error "Post-read conversion replaced its buffer"))
    ;; Like decode_coding_object, measure the change in the destination
    ;; itself. A nested decoder can insert several bytes per character.
    (let ((delta (- (el-text-size text) size)))
      (unless (<= 0 (+ count delta) (el-text-size text))
        (el-error "Post-read conversion changed text outside its region"))
      (el-goto (if (> point start) (+ point delta) point))
      (+ count delta))))

(defun editor-coding-filter (hook string encode)
  (let ((work (el-create-buffer (el-unique-buffer-name " *code-converting-work*") t)))
    (unwind-protect
         (el-with-thread-buffer (work)
           (setf (gethash (el-intern "inhibit-modification-hooks") *el-locals*) t
                 (gethash (el-intern "enable-multibyte-characters") *el-locals*)
                 (if encode (< (length string) (el-string-bytes string))
                     (el-multibyte-string-p string)))
           (el-insert string)
           (if encode
               ;; A pre-write function may leave a new buffer current.
               ;; Consume its entire contents and release it after use.
               (let ((existing (copy-list *el-buffers*)))
                 (unwind-protect
                      (progn
                        (editor-call-coding-function hook (el-point-min) (el-point-max))
                        (el-buffer-string))
                   (unless (member *el-buffer* existing) (el-kill-buffer *el-buffer*))))
               (progn
                 (editor-post-read-conversion hook (el-point-min) (length string))
                 (el-copy-buffer-substring (el-point-min) (el-point-max)))))
      (el-kill-buffer work))))

(setq *el-coding-filter* #'editor-coding-filter)

(defun editor-convert-for-buffer (buffer string coding encode)
  ;; Charset annotations need the destination representation during
  ;; decoding.  The returned length still counts decoded characters.
  (let ((unibyte (not (gethash (el-intern "enable-multibyte-characters")
                               (el-buffer-locals buffer)))))
    (multiple-value-bind (result used count post)
        (el-convert-string string coding encode (if unibyte :unibyte :buffer))
      (values result used (or count (length result)) post))))

(defun editor-coding-receiver (buffer string coding encode)
  (unless (el-buffer-p buffer)
    (el-check-string string) (el-coding coding) (el-wrong-type "bufferp" buffer))
  (multiple-value-bind (result used count post) (editor-convert-for-buffer buffer string coding encode)
    (el-with-thread-buffer ((el-live-buffer buffer))
      ;; coding.c inserts at the point left by before-change-functions.
      ;; Report produced characters, even when a unibyte buffer stores
      ;; several bytes per character. Hooks also run for empty output.
      (let* ((hooks (el-before-change (el-point) (el-point)))
             (start (el-point))
             (text (el-insertion-text (editor-coded-text result))))
        (miricl-threads:without-interrupts
          (el-check-text-change start start)
          (unless (zerop (length text))
            (el-commit-edit start start text nil nil)
            (setf (el-buffer-point *el-buffer*) start)))
        (el-after-change hooks start (+ start count) 0)
        (values (editor-post-read-conversion post start count) used)))))

(setq *el-coding-receiver* #'editor-coding-receiver)

(defun editor-coding-input (start end output-coding)
  ;; G0 designations can distinguish two spellings of the same
  ;; character. Retain the charset property for this encoder.
  (if (and output-coding
           (eq (el-coding-category (el-coding output-coding)) (el-intern "coding-category-iso-7")))
      (el-copy-buffer-substring start end)
      (el-buffer-value start end)))

(defun editor-convert-in-place (from to coding encode)
  ;; Read after the before-change hook, since it can relocate the region.
  (multiple-value-bind (hooks start end) (el-before-change from to t)
    (let* ((text (el-current-text)) (tick (el-text-tick text)))
      (el-region-bounds start end)
      (el-check-text-change start end)
      (multiple-value-bind (result used count post)
          (editor-convert-for-buffer *el-buffer* (editor-coding-input start end (and encode coding))
                                     coding encode)
        (let ((new (el-insertion-text (editor-coded-text result))))
          (miricl-threads:without-interrupts
            (unless (and (eq text (el-current-text)) (= tick (el-text-tick text)))
              (el-error "Buffer modified during coding conversion"))
            (el-region-bounds start end)
            (el-check-text-change start end)
            (el-check-property-edit text start end new)
            ;; coding.c deletes first. Point inside the region moves to
            ;; its start, while advancing markers move to its new end.
            (let ((point (el-point)) inside)
              (el-do-text-markers (m text)
                (when (and (el-marker-advance m) (< start (el-marker-position m) end))
                  (push m inside)))
              (el-commit-replacement start end new nil)
              (dolist (m inside)
                (when (el-marker-buffer m) (setf (el-marker-position m) (+ start (length new)))))
              (when (and (<= start point) (< point end))
                (setf (el-buffer-point *el-buffer*) start)))))
        (el-after-change hooks start (+ start count) (- end start))
        (values (editor-post-read-conversion post start count) used)))))

(defun editor-code-region (beg end coding destination encode)
  (setq coding (or coding (el-intern "no-conversion")))
  (el-coding coding)
  (unless (or (null destination) (eq destination t) (el-buffer-p destination))
    (el-wrong-type "bufferp" destination))
  (multiple-value-bind (a b) (el-region-bounds beg end)
    (multiple-value-bind (answer used)
        (cond ((or (null destination) (eq destination *el-buffer*))
               (editor-convert-in-place a b coding encode))
              (t (let ((input (editor-coding-input a b (and encode coding))))
                   (if (eq destination t) (el-convert-string input coding encode t)
                       (editor-coding-receiver destination input coding encode)))))
      (editor-set "last-coding-system-used" used)
      answer)))

(def-el "encode-coding-region" (beg end coding &optional destination)
  (editor-code-region beg end coding destination t))
(def-el "decode-coding-region" (beg end coding &optional destination)
  (editor-code-region beg end coding destination nil))

(def-el "detect-coding-region" (beg end &optional highest)
  (el-detect-coding-string (el-buffer-value beg end) highest))

(defun editor-decode-text (string &optional codes literal)
  (let* ((signature (and (not literal) (plusp (length string)) (= #xfeff (char-code (char string 0)))))
         (text (if signature (subseq string 1) string))
         (base (el-intern (cond (codes "utf-8-emacs") (signature "utf-8-with-signature") (t "utf-8"))))
         (eol (unless (or literal (editor-variable "inhibit-eol-conversion")) (or (el-detect-eol text) 0)))
         (body (el-convert-eol text eol nil)))
    (when codes
      ;; The source archive stores extended characters at scalar offsets
      ;; before BOM and CRLF conversion. Preserve genuine U+FFFD as well.
      (setq body (map '(vector (unsigned-byte 32)) #'char-code body))
      (loop with offset = (if signature 1 0) for i below (length body) do
        (when (and (eql eol 1) (= 10 (aref body i))) (incf offset))
        (when (= #xfffd (aref body i)) (setf (aref body i) (gethash offset codes #xfffd)))
        (incf offset)))
    ;; A literal archive read needs the original utf-8-emacs bytes.
    (if literal (values (el-utf8-encode body t) (el-intern "no-conversion"))
        (values body (if eol (aref (el-coding-eol (el-coding base)) eol) base)))))

(defun editor-encode-text (text coding)
  (let* ((spec (el-coding coding))
         (base (el-coding-base spec))
         (signature (eq base (el-intern "utf-8-with-signature"))))
    ;; For Unicode text these all have the same bytes before EOL conversion.
    (unless (or signature (eq (el-coding-category spec) (el-intern "coding-category-undecided"))
                (eq base (el-intern "utf-8"))
                (eq base (el-intern "utf-8-emacs")) (eq base (el-intern "no-conversion"))
                (eq base (el-intern "no-conversion-multibyte")) (eq base (el-intern "raw-text")))
      (el-error "Unsupported file coding system ~A" (el-symbol-name coding)))
    (let ((body (if (editor-variable "inhibit-eol-conversion")
                    text (el-convert-eol text (el-coding-eol spec) t))))
      (if signature (concatenate 'string (string (code-char #xfeff)) body) body))))

(defun editor-file-coding ()
  (or (editor-variable "save-buffer-coding-system")
      (editor-variable "buffer-file-coding-system") (el-intern "utf-8-unix")))

(defun editor-export-text ()
  (editor-encode-text (editor-output-string (el-buffer-string)) (editor-file-coding)))

(defun editor-file-error (path message)
  (el-signal "file-error" (list message path)))

(defun editor-require-directory (path &optional completion)
  (unless (editor-directory-p path)
    ;; locate-dominating-file callers such as project-try-vc retry missing
    ;; directories, but surface a regular file in place of a directory.
    ;; The file services return no entry for either kind of missing child.
    (let* ((file (editor-directory-file path))
           (name (if completion path file)))
      (loop for prefix = file then (editor-directory-file parent)
            for parent = (editor-directory prefix)
            when (editor-file-access-p prefix 0)
              do (unless (editor-directory-p prefix)
                   (el-signal "file-error" (list "Opening directory" "Not a directory" name)))
                 (unless (editor-file-access-p prefix 1)
                   (el-signal "permission-denied" (list "Opening directory" "Permission denied" name)))
                 (return)
            while (and parent (< (length parent) (length prefix))))
      (el-signal "file-missing" (list "Opening directory" "No such file or directory" name)))))

(defun editor-local-directory-names (dir subdirectories)
  (let* ((key (editor-file-key dir)) (star (position #\* key)))
    (when star
      (miricl:target-case
        (:node
         ;; A host glob in the parent would descend into unrelated
         ;; directories. Ask the same mounted provider for just this one.
         (unless (js:can-await-p) (editor-file-error dir "Listing requires an asynchronous callback"))
         (return-from editor-local-directory-names
           (handler-case
               (let ((entries (js:from-js (js:await (editor-host-list-directory key)))))
                 (when (eq entries js:+null+) (editor-file-error dir "Cannot list directory"))
                 (loop for i below (el-from-js (js:property entries "length"))
                       for pair = (js:property entries i)
                       for name = (el-from-js (js:property pair 0))
                       when (and subdirectories (el-from-js (js:property pair 1)))
                         do (setf (gethash name subdirectories) t)
                       collect name))
             (js:javascript-error () (editor-file-error dir "Cannot list directory")))))
        (:browser
         ;; The VM scans its in-memory entries. Match one level per
         ;; component, even for '**', then check the canonical parent.
         (setq dir (concatenate 'string "/" key "/"))
         (let ((start (1+ (or (position #\/ key :end star :from-end t) -1))))
           (setq key (with-output-to-string (out)
                       (write-string key out :end start)
                       (loop repeat (count #\/ key :start start) do (write-string "*/" out))
                       (write-char #\* out)))))))
    (let ((pattern (if (equal key "") "*.*" (concatenate 'string key "/*.*"))))
      (loop for file in (editor-file-service %%directory pattern nil)
            for path = (namestring file)
            for bare = (string-right-trim "/" path)
            for name = (editor-basename bare)
            when (or (not star) (equal dir (editor-directory bare)))
              collect (progn
                        (when (and subdirectories (< (length bare) (length path)))
                          (setf (gethash name subdirectories) t))
                        name)))))

(defun editor-directory-names (dir &optional subdirectories)
  (miricl:target-case
    (:node nil)
    (:browser
     (setq dir (editor-as-directory (editor-virtual-path dir)))
     (editor-require-file-access dir 5)))
  ;; Preserve directory types when requested by completion. Both file
  ;; services supply them in the listing, avoiding a stat for each name.
  (if (editor-private-path-p dir)
      ;; Include immediate subdirectories just once. Names handed to
      ;; Lisp must not share storage with keys in the private catalog.
      (let ((names (make-hash-table :test 'equal)) (n (length dir)))
        (maphash (lambda (path type)
                   (declare (ignore type))
                   (when (and (> (length path) n) (string= dir path :end2 n))
                     (let* ((end (position #\/ path :start n)) (name (subseq path n end)))
                       (setf (gethash name names) t)
                       (when (and end subdirectories)
                         (setf (gethash name subdirectories) t)))))
                 *el-library-files*)
        (loop for name being the hash-keys of names collect name))
      (handler-case
          (let ((names (editor-local-directory-names dir subdirectories)))
            (miricl:target-case
              (:node nil)
              (:browser
               (maphash
                (lambda (path link)
                  (when (and (or (editor-link-target link)
                                 (not (equal path (car (editor-link-names link)))))
                             (equal dir (editor-directory path)))
                    (let ((name (editor-basename path)))
                      (when (and subdirectories (editor-directory-p path))
                        (setf (gethash name subdirectories) t))
                      (push name names))))
                *editor-virtual-links*)))
            names)
        (file-error () (editor-file-error dir "Cannot list directory")))))

(def-el "file-attributes-lessp" (f1 f2)
  "Compare the file names at the heads of F1 and F2 in case-sensitive order."
  (el-string-less (car f1) (car f2)))

(defun editor-directory-files (directory full match nosort count attributes id-format)
  (let* ((path (editor-expand-file-name directory))
         (op (el-intern (if attributes "directory-files-and-attributes" "directory-files")))
         (handler (editor-file-handler path op))
         (dir (editor-as-directory path)))
    (cond (handler
           (if attributes (el-funcall handler op path full match nosort id-format count)
               (el-funcall handler op path full match nosort count)))
          (t
           (when (and count (not (and (typep count 'fixnum) (>= count 0))))
             (el-wrong-type "wholenump" count))
           (when (and match (not (el-string-p match))) (el-wrong-type "stringp" match))
           (editor-require-directory path)
           (let (files)
             (progv (list (el-intern "case-fold-search"))
                    (list (and match (el-funcall (el-intern "file-name-case-insensitive-p") path)))
               (dolist (name (list* "." ".." (editor-directory-names dir)))
                 (when (eql count 0) (return))
                 (when (or (null match) (el-string-match match name nil t nil))
                   (let* ((absolute (when (or full attributes) (concatenate 'string dir name)))
                          (key (if full absolute (copy-seq name)))
                          (attrs (and attributes (el-funcall (el-intern "file-attributes") absolute id-format))))
                     (when (or (null attributes) attrs)
                       (push (if attributes (cons key attrs) key) files)
                       (when count (decf count)))))))
             (cond ((or nosort (null (cdr files))) files)
                   (attributes (stable-sort (nreverse files)
                                            (el-function (el-intern "file-attributes-lessp"))))
                   (t (sort files #'string<))))))))

(def-el "directory-files" (directory &optional full match nosort count)
  (editor-directory-files directory full match nosort count nil nil))
(def-el "directory-files-and-attributes" (directory &optional full match nosort id-format count)
  (editor-directory-files directory full match nosort count t id-format))

(el-defvar (el-intern "completion-ignored-extensions") nil)

(defun editor-ignored-completion-p (name input directoryp extensions fold)
  ;; A directory suffix includes its slash.  An exact name remains
  ;; eligible even when its extension is normally ignored.
  (or (member name '("./" "../") :test #'equal)
      (and (> (length name) (+ (length input) (if directoryp 1 0)))
           (some (lambda (item)
                   (when (el-string-p item)
                     (let* ((suffix (el-string item)) (start (- (length name) (length suffix))))
                       (and (>= start 0)
                            (or (not directoryp) (> (length suffix) 1))
                            (if fold (string-equal name suffix :start1 start)
                                (string= name suffix :start1 start))))))
                 extensions))))

(defun editor-file-completion (file directory predicate all)
  (let* ((path (editor-expand-file-name directory))
         (op (el-intern (if all "file-name-all-completions" "file-name-completion")))
         (handler (or (editor-file-handler path op) (editor-file-handler file op))))
    (when handler
      (return-from editor-file-completion
        (if all (el-funcall handler op file path) (el-funcall handler op file path predicate))))
    (let* ((input (editor-filename-string file))
           (dir (editor-as-directory path))
           (extensions (unless all (editor-variable "completion-ignored-extensions")))
           (subdirectories (make-hash-table :test 'equal))
           (fold (editor-variable "completion-ignore-case"))
           (default (el-intern "default-directory"))
           (include-all t) matches)
      (el-list-length extensions)
      (setq extensions (copy-list extensions))
      (editor-require-directory path t)
      ;; Match completion-regexp-list on bare names before appending
      ;; directory separators.  Like dired.c, call the predicate with the
      ;; relative completion and the directory dynamically bound.
      (progv (list default) (list (el-binding-value default path))
        (dolist (entry (el-complete input (list* "." ".." (editor-directory-names dir subdirectories)) nil t))
          (let* ((directoryp (or (member entry '("." "..") :test #'equal)
                                 (gethash entry subdirectories)))
                 (name (if directoryp (editor-as-directory entry) entry))
                 (ignored (and (not all)
                               (editor-ignored-completion-p name input directoryp extensions fold))))
            (when (and include-all (not ignored))
              (setq matches nil include-all nil))
            (when (and (or include-all (not ignored))
                       (or (not predicate) (el-funcall predicate name)))
              (push name matches)))))
      (if all matches
          (progv (list (el-intern "completion-regexp-list")) (list nil)
            (el-complete input matches nil nil))))))

(def-el "file-name-completion" (file directory &optional predicate)
  (editor-file-completion file directory predicate nil))
(def-el "file-name-all-completions" (file directory)
  (editor-file-completion file directory nil t))

;; Neither text display has a native file dialog.
(def-el "next-read-file-uses-dialog-p" () nil)

(dolist (name '("file-already-exists" "file-date-error" "permission-denied"))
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

(miricl:target-case
  (:node
   (defun editor-node-file-error (condition operation path &optional destination)
     (let* ((error (js:javascript-error-value condition))
            (code (js:from-js (js:property error "code")))
            (message (js:from-js (js:property error "message"))))
       (cond ((and (eq operation :delete) (equal code "ENOENT")) nil)
             ((equal code "FILEDATE") (el-signal "file-date-error" (list message destination)))
             ((equal code "EEXIST")
              (el-signal "file-already-exists" (list message (or destination path))))
             (t (el-signal (cond ((equal code "ENOENT") "file-missing")
                                 ((equal code "EACCES") "permission-denied")
                                 (t "file-error"))
                           (list* (ecase operation
                                    (:mkdir "Creating directory") (:save "Writing to file") (:read "Read error")
                                    (:delete "Removing old name") (:rename "Renaming")
                                    (:rmdir "Removing directory") (:copy "Copying file")
                                    (:chmod "Doing chmod") (:utimes "Setting file times")
                                    (:link "Adding new name") (:symlink "Making symbolic link"))
                                  message path (when destination (list destination)))))))))
  (:browser
   (defun editor-touch-virtual-directory (directory)
     ;; Dired compares timestamps for equality. Distinguish changes in
     ;; one clock tick, but replace a future time set by set-file-times.
     (let* ((entry (editor-virtual-entry directory t nil))
            (old (editor-entry-stamp entry)))
       (multiple-value-bind (ticks hz) (el-clock)
         (setf (editor-entry-stamp entry)
               (if (and old (= ticks (floor (* old hz) 1000000000)))
                   (1+ old)
                   (floor (* ticks 1000000000) hz))))))))

(defun editor-make-directory (directory)
  ;; files.el handles file name handlers, existing directories and PARENTS.
  ;; This primitive must create exactly one new directory or signal an error.
  (let ((path (editor-expand (editor-filename-string (editor-expand-file-name directory)))))
    (when (editor-private-path-p path)
      (editor-file-error path "Reserved editor library"))
    (when (equal path "/") (el-signal "file-already-exists" (list "File exists" path)))
    (miricl:target-case
      (:node
       (unless (js:can-await-p) (editor-file-error path "Creating a directory requires an asynchronous callback"))
       (handler-case (js:await (editor-host-mkdir path (editor-file-modes)))
         (js:javascript-error (c) (editor-node-file-error c :mkdir path))))
      (:browser
       (handler-case
           (let* ((name (editor-virtual-path (string-right-trim "/" path) t))
                  (parent (editor-directory name)))
             (when (editor-virtual-kind name)
               (el-signal "file-already-exists" (list "File exists" path)))
             (unless (editor-directory-p parent)
               (if (editor-file-kind parent)
                   (editor-file-error path "Not a directory")
                   (el-signal "file-missing" (list "Creating directory" "No such file or directory" path))))
             (editor-require-file-access parent 3)
             (unless (editor-file-service %%filesystem 5 (editor-file-key name) nil)
               (el-signal "file-already-exists" (list "File exists" path)))
             (setf (editor-entry-stamp (editor-virtual-entry name t nil (editor-file-modes)))
                   (editor-touch-virtual-directory parent)))
         (file-error () (editor-file-error path "Cannot create directory")))))
    nil))

(el-primitives ("make-directory-internal" (directory) editor-make-directory))

(defun editor-file-path (name &optional visit directory)
  (let ((path (editor-expand name)))
    (when (and (editor-private-path-p path)
               (not (and visit (gethash path *el-library-files*))))
      (editor-file-error path "Reserved editor library"))
    (when (and (equal (editor-basename path) "") (or (not directory) (equal path "/")))
      (editor-file-error path "Expected a file name"))
    path))

(defun editor-visit-path (name &optional visit)
  ;; Plain visits bypass insert-file-contents and the plain display save
  ;; bypasses write-region. Like file-name-non-special, unquote for I/O
  ;; and keep the expanded, quoted name in the buffer. Check the actual
  ;; mounted path against the private catalog before any read or write.
  (let* ((file (editor-expand name))
         (op (el-intern (if visit "insert-file-contents" "write-region")))
         (handler (editor-file-handler file op))
         (quoted (eq handler (el-intern "file-name-non-special")))
         (path (editor-file-path (if quoted (el-funcall (el-intern "file-name-unquote") file t) file)
                                 visit)))
    (values (if quoted (el-funcall (el-intern "file-name-quote") path t) path)
            path (unless quoted handler))))

;; As in filesystem-library.lisp, open a binary stream on the mounted
;; filesystem. An absent input returns NIL. Output creates a new file
;; exclusively unless a checked replacement was requested.
(defun editor-open-input (path)
  (miricl:target-case (:node nil) (:browser (setq path (editor-virtual-path path))))
  (editor-file-service %%open-file (editor-file-key path) (editor-file-service %%make-source-path (el-string path))
                       1 1 0 '(unsigned-byte 8) 1 nil))

(defun editor-file-bytes (contents)
  (if (stringp contents) (miricl-utf8:encode contents) contents))

(defun editor-file-text (path bytes)
  (handler-case (miricl-utf8:decode bytes)
    (error (c) (editor-file-error path (princ-to-string c)))))

(miricl:target-case
  (:node nil)
  (:browser
   (defun editor-open-output (path replace)
     (or (editor-file-service %%open-file (editor-file-key path) (editor-file-service %%make-source-path path)
                              2 (if replace 4 0) 2 '(unsigned-byte 8) 1 nil)
         (el-signal "file-already-exists" (list "File already exists" path))))))

(defun editor-read-octets (in path &optional start end)
  (let* ((size (file-length in))
         (from (min (or start 0) size))
         (to (min (or end size) size))
         (bytes (make-array (max 0 (- to from)) :element-type '(unsigned-byte 8))))
    (when (plusp from) (file-position in from))
    (unless (= (read-sequence bytes in) (length bytes))
      (editor-file-error path "Incomplete file read"))
    bytes))

(defun editor-read-file (path &optional start end octets)
  ;; A missing file and a file of length zero are distinct. Decode before
  ;; creating a buffer, so an invalid file cannot leave a partial visit.
  (miricl:target-case
    (:node nil)
    (:browser (when (editor-file-kind path) (editor-require-file-access path 4))))
  (handler-case
      (with-open-stream (in (or (editor-open-input path) (return-from editor-read-file nil)))
        (let ((bytes (editor-read-octets in path start end)))
          (if octets bytes (editor-file-text path bytes))))
    (file-error ()
      (when (editor-file-access-p path 0) (editor-require-file-access path 4))
      (editor-file-error path "Cannot read file"))))

;; The source mount also contains files supplied by the build and by
;; tests. They are accessible even before a Node filesystem is attached.
(defun editor-source-file-p (path)
  (eq (editor-file-kind path) :file))

;; DOC offsets are byte positions verified when the image is built.
;; Do not treat user properties as file names or arbitrary read ranges.
(defvar *editor-doc-path* nil)
(defvar *editor-doc-ends* (make-hash-table :test 'eql))
(defun editor-documentation-at (offset)
  (let ((end (gethash offset *editor-doc-ends*)))
    (when end (editor-read-file *editor-doc-path* offset end))))

(defun editor-visiting (path)
  (find path *el-buffers* :key #'el-buffer-file :test #'equal))

(defun editor-visiting-path (path)
  ;; Import and Save As must also respect visits to unsaved files,
  ;; which have no file number for find-buffer-visiting to compare.
  (or (editor-visiting path)
      (let ((quoted (el-funcall (el-intern "file-name-quote") path t)))
        (and (eq (editor-file-handler quoted (el-intern "write-region"))
                 (el-intern "file-name-non-special"))
             (editor-visiting quoted)))))

(defun editor-file-date (path)
  ;; A failed metadata lookup after a successful read or write leaves the
  ;; date unknown. Save conflict checks still compare the visited contents.
  (handler-case
      (let ((date (editor-file-service %%filesystem 6 (editor-file-key path) nil)))
        (and date (values (floor date))))
    (file-error () nil)))

(miricl:target-case
  (:node
   (defun editor-node-attributes (path id-format)
     (let ((info (js:from-js (editor-host-attributes path 0))))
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

(defun editor-virtual-timestamp (path entry &optional fixed)
  (or (editor-entry-stamp entry)
      (let ((date (unless fixed (editor-file-date path))))
        (if date (* (- date 2208988800) 1000000000) 0))))

(defun editor-virtual-attributes (path library &optional source codes nofollow)
  (declare (ignorable nofollow))
  (let ((target nil) (links 1))
    (miricl:target-case
      (:node nil)
      (:browser
       (setq path (editor-virtual-path path nofollow t))
       (unless path (return-from editor-virtual-attributes nil))
       (let ((link (gethash path *editor-virtual-links*)))
         (when link
           (setq target (editor-link-target link)
                 links (length (editor-link-names link))
                 path (car (editor-link-names link)))))))
    (editor-entry-attributes path library source codes target links)))

(defun editor-entry-attributes (path library source codes target links)
  (let* ((dir (and (not target) (editor-directory-p path)))
         (kind (and library (gethash path *el-library-files*)))
         ;; Installed data and themes have a saved file and modification
         ;; time in the VM.  Only the external archive lacks a file date.
         (mounted (and (not dir) (or (not library) (member kind '(:data :embedded)))))
         (size (cond (target (el-string-bytes target))
                     (dir 0)
                     (mounted (let ((stream (editor-open-input path)))
                                (when stream (with-open-stream (in stream) (file-length in)))))
                     (kind
                      ;; A visit already has the source. Its size must describe
                      ;; the same read, even if the archive goes offline.
                      (multiple-value-bind (text codes)
                          (if source (values source codes) (el-read-library path))
                        ;; Each out-of-Unicode code replaces a three-byte U+FFFD.
                        (+ (el-string-bytes text)
                           (if codes (loop for code being the hash-values of codes
                                           sum (- (el-char-bytes code) 3)) 0)))))))
    (when size
      (let* ((entry (editor-virtual-entry path dir library))
             (stamp (el-time-convert (cons (editor-virtual-timestamp path entry (not mounted)) 1000000000) nil))
             (desc (if library (if dir "dr-xr-xr-x" "-r--r--r--")
                       (el-funcall (el-intern "file-modes-number-to-symbolic")
                                   (editor-entry-modes entry)
                                   (cond (target (char-code #\l)) (dir (char-code #\d)))))))
        ;; The browser has one owner. Use the same identity as user-uid
        ;; and group-gid when files.el checks a write or backup.
        (list (or (copy-seq target) dir) links (if library 0 *el-user-uid*) (if library 0 *el-group-gid*)
              stamp stamp stamp size desc nil (editor-entry-id entry) -1)))))

;; files.el consults both attributes before making a backup, then falls
;; back to file modes when no extended attributes could be restored.
;; Neither Node's fs API nor the browser filesystem exposes ACLs or
;; SELinux.  File handlers can still provide their own native support.
(defun editor-extended-attribute (name filename &optional (value nil setting))
  (let* ((op (el-intern name))
         (path (if setting
                   (editor-expand-file-name filename (editor-variable "default-directory"))
                   (el-funcall (el-intern "directory-file-name") (editor-expand-file-name filename))))
         (handler (editor-file-handler path op)))
    (cond (handler (if setting (el-funcall handler op path value) (el-funcall handler op path)))
          ((equal name "file-selinux-context") (list nil nil nil nil)))))

(def-el "file-acl" (filename) (editor-extended-attribute "file-acl" filename))
(def-el "set-file-acl" (filename acl) (editor-extended-attribute "set-file-acl" filename acl))
(def-el "file-selinux-context" (filename) (editor-extended-attribute "file-selinux-context" filename))
(def-el "set-file-selinux-context" (filename context)
  (editor-extended-attribute "set-file-selinux-context" filename context))

(def-el "file-modes" (filename &optional flag)
  (let* ((path (el-funcall (el-intern "directory-file-name") (editor-expand-file-name filename)))
         (op (el-intern "file-modes"))
         (handler (editor-file-handler path op))
         (library (editor-private-path-p path)))
    (flet ((virtual ()
             (let ((dir (editor-directory-p path)))
               (when (or dir (if library (gethash path *el-library-files*) (editor-file-kind path)))
                 (editor-entry-modes (editor-virtual-entry path dir library))))))
      (cond (handler (el-funcall handler op path flag))
            (library (virtual))
            (t (miricl:target-case
                 (:node
                  (let ((info (js:from-js (editor-host-attributes path (if flag 0 1)))))
                    (unless (eq info js:+null+)
                      (logand #o7777 (el-from-js (js:property info "mode"))))))
                 (:browser
                  (setq path (editor-virtual-path path flag t))
                  (when path
                    (if (and flag (gethash path *editor-virtual-links*))
                        (editor-entry-modes (editor-virtual-entry path nil nil))
                        (virtual))))))))))

(def-el "set-file-modes" (filename mode &optional flag)
  (unless (typep mode 'fixnum) (el-wrong-type "fixnump" mode))
  (let* ((path (editor-expand-file-name filename (editor-variable "default-directory")))
         (op (el-intern "set-file-modes"))
         (handler (editor-file-handler path op)))
    (if handler (el-funcall handler op path mode flag)
        (let ((file (editor-expand (editor-filename-string path))) (bits (logand mode #o7777)))
          (when (or (equal file "/") (editor-private-path-p file))
            (el-signal "permission-denied" (list "Cannot change permissions" file)))
          (miricl:target-case
            (:node
             (unless (js:can-await-p) (editor-file-error file "Changing permissions requires an asynchronous callback"))
             (handler-case (js:await (editor-host-set-modes file bits (if flag 1 0)))
               (js:javascript-error (c) (editor-node-file-error c :chmod file))))
            (:browser
             (setq file (editor-virtual-path file flag))
             (let ((existing (editor-virtual-kind file)))
               (when (equal file "/") (el-signal "permission-denied" (list "Cannot change permissions" file)))
               (unless existing (el-signal "file-missing" (list "Doing chmod" "No such file" file)))
               (setf (editor-entry-modes (editor-virtual-entry file (eq existing :directory) nil)) bits))))
          nil))))

(def-el "set-file-times" (filename &optional time flag)
  ;; GNU fileio.c validates the timespec before dispatching a handler.
  ;; Match the signed 64-bit time_t of the 31.1 reference build.
  (let* ((ticks (car (el-time-convert time 1000000000)))
         (seconds (floor ticks 1000000000)))
    (unless (typep seconds '(signed-byte 64)) (el-error "Specified time is not representable"))
    (let* ((path (editor-expand-file-name filename (editor-variable "default-directory")))
           (op (el-intern "set-file-times"))
           (handler (editor-file-handler path op)))
      (if handler (el-funcall handler op path time flag)
          (let ((file (editor-expand (editor-filename-string path))))
            (when (or (equal file "/") (editor-private-path-p file))
              (el-signal "permission-denied" (list "Cannot change file times" file)))
            (miricl:target-case
              (:node
               (unless (js:can-await-p) (editor-file-error file "Setting file times requires an asynchronous callback"))
               (let ((stamp (float (/ ticks 1000000000) 0d0)))
                 (handler-case (js:await (editor-host-set-times file stamp (if flag 1 0)))
                   (js:javascript-error (c) (editor-node-file-error c :utimes file)))))
              (:browser
               (setq file (editor-virtual-path file flag))
               (let ((existing (editor-virtual-kind file)))
                 (when (equal file "/") (el-signal "permission-denied" (list "Cannot change file times" file)))
                 (unless existing (el-signal "file-missing" (list "Setting file times" "No such file" file)))
                 (setf (editor-entry-stamp (editor-virtual-entry file (eq existing :directory) nil)) ticks))))
            t)))))

(def-el "file-attributes" (filename &optional id-format)
  (let* ((path (editor-expand-file-name filename))
         (op (el-intern "file-attributes"))
         (handler (editor-file-handler path op)))
    (cond (handler (if id-format (el-funcall handler op path id-format)
                       (el-funcall handler op path)))
          ((editor-private-path-p path) (editor-virtual-attributes path t))
          (t (miricl:target-case
               (:node (editor-node-attributes path id-format))
               (:browser (editor-virtual-attributes path nil nil nil t)))))))

(defun editor-visited-date (path &optional identity source codes)
  ;; For a regular visit follow the final symlink, unlike file-attributes.
  ;; Saving compares the original text even if a stat failed after I/O.
  (miricl:target-case
    (:node
     (unless (editor-private-path-p path)
       (let ((info (js:from-js (editor-host-attributes path 1))))
         (return-from editor-visited-date
           (unless (eq info js:+null+)
             (flet ((field (key) (el-from-js (js:property info key))))
               (values (cons (field "mtimeNs") (field "size"))
                       (and identity (list (field "ino") (field "dev"))))))))))
    (:browser nil))
  (let ((attrs (editor-virtual-attributes path (editor-private-path-p path) source codes)))
    (when attrs
      (values (cons (car (el-time-convert (sixth attrs) 1000000000)) (eighth attrs))
              (and identity (nthcdr 10 attrs))))))

(defun editor-visit-truename (path)
  (el-with-thread-buffer (*el-buffer*)
    (el-funcall (el-intern "abbreviate-file-name") (el-funcall (el-intern "file-truename") path))))

(defun editor-note-saved ()
  ;; GNU fileio.c records the entire buffer length, even when narrowed
  ;; or writing a different string through a file name handler.
  (setf (el-buffer-modified *el-buffer*) nil)
  (el-update-saved-size (el-text-size (el-current-text))))

(defun editor-record-visit (path true original &optional codes)
  ;; Only the high-level visit and save operations maintain these fields.
  ;; A new file has a canonical name before it has an inode.
  (multiple-value-bind (date number) (if original (editor-visited-date path t original codes) :missing)
    (setf (el-buffer-visited-text *el-buffer*) original
          (el-buffer-visited-date *el-buffer*) date)
    (editor-note-saved)
    (editor-set "buffer-file-truename" true)
    (editor-set "buffer-file-number" number)))

(def-el "file-newer-than-file-p" (file1 file2)
  (unless (el-string-p file1) (el-wrong-type "stringp" file1))
  (unless (el-string-p file2) (el-wrong-type "stringp" file2))
  (flet ((expand (file)
           (el-funcall (el-intern "directory-file-name") (editor-expand-file-name file))))
    (let* ((a (expand file1)) (b (expand file2))
           (op (el-intern "file-newer-than-file-p"))
           (handler (or (editor-file-handler a op) (editor-file-handler b op))))
      (if handler (el-funcall handler op a b)
          ;; Like a visit, compare the targets of symbolic links.
          (let ((left (editor-visited-date a)))
            (and left (let ((right (editor-visited-date b)))
                        (or (not right) (> (car left) (car right))))))))))

(def-el "file-system-info" (filename)
  (let* ((path (editor-expand-file-name filename))
         (op (el-intern "file-system-info"))
         (handler (editor-file-handler path op)))
    (cond (handler
           (let ((result (el-funcall handler op path)))
             (unless (listp result) (el-error "Invalid handler in `file-name-handler-alist'"))
             result))
          ;; The private archive and the browser VFS have no disk capacity report.
          ((not (editor-private-path-p path))
           (miricl:target-case
             (:browser nil)
             (:node
              (let ((info (js:from-js (editor-host-file-system-info path))))
                (unless (eq info js:+null+)
                  (let ((block (el-from-js (js:property info "bsize"))))
                    (mapcar (lambda (key) (* block (el-from-js (js:property info key))))
                            '("blocks" "bfree" "bavail")))))))))))

(defun editor-detect-file-coding (path bytes visit beg end replace)
  ;; Give Mule's cookie detector and file-name callbacks the undecoded
  ;; bytes at point, without exposing a partial insertion to the caller.
  (let ((work (el-create-buffer (el-unique-buffer-name " *code-converting-work*") t))
        (detect (editor-variable "set-auto-coding-function")))
    (unwind-protect
         (el-with-thread-buffer (work)
           (setf (gethash (el-intern "enable-multibyte-characters") *el-locals*) nil)
           ;; Devices have no seekable prefix to inspect for coding cookies.
           (when bytes (el-buffer-reset bytes))
           (or (and bytes detect (plusp (length bytes)) (el-funcall detect path (length bytes)))
               (car (el-funcall (el-intern "find-operation-coding-system")
                                (el-intern "insert-file-contents") path visit beg end replace))))
      (el-kill-buffer work))))

(defun editor-insert-coding (path bytes beg end replace
                            &optional (multibyte (editor-variable "enable-multibyte-characters")) visit)
  ;; In a unibyte buffer only the requested conversion of line endings applies.
  (let ((coding (or (editor-variable "coding-system-for-read")
                    (editor-detect-file-coding path bytes visit beg end replace))))
    (cond (multibyte (or coding (el-intern "undecided")))
          ((and coding (eq (el-coding-category (el-coding coding)) (el-intern "coding-category-raw-text"))) coding)
          (t (el-coding-ending (el-intern "raw-text") (and coding (el-coding-eol (el-coding coding))))))))

(defun editor-read-source (path &optional loading)
  (unless loading (return-from editor-read-source (editor-read-file path)))
  ;; A representation suffix can select an insertion handler even when
  ;; openp found an ordinary file. Like Mule's load-with-code-conversion,
  ;; let that handler decode the source in a separate multibyte buffer.
  (progv (list (el-intern "set-auto-coding-for-load") (el-intern "inhibit-file-name-operation"))
         (list t nil)
    (let ((op (el-intern "insert-file-contents")))
      (if (editor-file-handler path op)
          (let ((work (el-create-buffer (el-unique-buffer-name " *load*") t)))
            (unwind-protect
                 (el-with-thread-buffer (work)
                   (setf (gethash (el-intern "enable-multibyte-characters") *el-locals*) t)
                   (progv (mapcar #'el-intern '("load-in-progress" "load-file-name" "load-true-file-name"))
                          (list t path path)
                     (el-funcall op path))
                   (multiple-value-bind (text codes) (el-reader-source (el-buffer-string))
                     (values text (cdr codes))))
              (el-kill-buffer work)))
          (let ((input (editor-read-file path nil nil t)))
            (when input
              (el-decode-load-source input (editor-insert-coding path input nil nil nil t))))))))

(setq *el-source-file-p* #'editor-source-file-p
      *el-source-reader* #'editor-read-source)

(defun editor-file-offset (value)
  ;; fileio.c accepts integral floats representable as a file offset.
  (when value
    (let ((n (if (and (floatp value) (not (or (el-infinite-p value) (el-nan-p value)))
                      (= value (truncate value)))
                 (truncate value) value)))
      (unless (typep n '(unsigned-byte 63)) (el-wrong-type "file-offset" value))
      n)))

(defun editor-replace-file-text (text point)
  ;; Preserve the matching prefix and suffix. Like fileio.c, delete
  ;; before inserting, so markers in the changed part follow their
  ;; normal insertion types. Window points move proportionally instead.
  (let* ((base (el-point-min)) (old (el-buffer-value base (el-point-max)))
         (positions (cons (cons point (el-marker-position point))
                          (loop for win in (editor-windows nil t)
                                for m = (el-window-point win)
                                when (eq *el-buffer* (el-marker-buffer m))
                                  collect (cons m (el-marker-position m))))))
    (multiple-value-bind (a b c d)
        (el-trim-replacement old (el-buffer-input text) 0 (length old) 0 (length text))
      (let ((start (+ base a)) (end (+ base b)) (count (- d c)))
        (when (< start end) (el-delete-region start end))
        (when (plusp count)
          (el-goto start)
          (el-insert (el-subseq text c d))
          (el-goto start)
          (dolist (entry positions)
            (let ((p (cdr entry)) (marker (car entry)))
              (when (and (< start p) (<= p end) (eq *el-buffer* (el-marker-buffer marker)))
                (el-set-marker marker (+ start (floor (* count (- p start)) (- end start))))))))
        count))))

(defun editor-inserted-count-p (value)
  (and (typep value 'fixnum) (<= 0 value (- (el-point-max) (el-point)))))

(defun editor-inserted-count (value)
  (unless (editor-inserted-count-p value)
    (el-wrong-type "inserted-chars" value))
  value)

(defun editor-insert-file-text (text visit point)
  ;; A full revisit synchronizes the buffer with the file, so hide
  ;; its name from the first-edit check. A plain visit populates an
  ;; empty buffer before the ordinary change hooks become active.
  (cond ((and visit point (not (el-buffer-restriction *el-buffer*)))
         (let ((name (el-intern "buffer-file-name")))
           (progv (list name) (list (el-binding-value name nil))
             (editor-replace-file-text text point))))
        (point (editor-replace-file-text text point))
        (t (let* ((start (el-point)) (gap (el-current-text))
                  (next (1+ (el-text-tick gap)))
                  ;; Only refresh a previous search in this text. The
                  ;; decoder's private CL string also suits the Lisp reader.
                  (slice (and (not visit) (stringp text) (not (el-string-runs text))
                              (gethash gap *el-search-cache*))))
             (if visit
                 (let ((inhibit (el-intern "inhibit-modification-hooks")))
                   (progv (list inhibit) (list (el-binding-value inhibit t)) (el-insert text)))
                 (el-insert text))
             ;; Require a single edit filling the whole buffer. A hook
             ;; changing the representation can preserve the tick but
             ;; always discards the old slice.
             (when slice
               (miricl-threads:without-interrupts
                 (when (and (eq gap (el-current-text)) (= next (el-text-chars-tick gap))
                            (= (length text) (el-text-size gap))
                            (eq slice (gethash gap *el-search-cache*))
                            (el-value (el-intern "enable-multibyte-characters")))
                   (setf (gethash gap *el-search-cache*) (list next 0 text)))))
             (el-goto start)
             (length text)))))

(defun editor-record-read-coding (count visit)
  ;; Mule decides buffer-file-coding-system using the existing local
  ;; settings and last-coding-system-used. A visit also records an
  ;; explicit read coding for subsequent reverts.
  (let ((fn (el-intern "after-insert-file-set-coding")))
    (if (el-fboundp fn)
        (let ((result (el-funcall fn count visit)))
          (when result (setq count (editor-inserted-count result))))
        (when visit (editor-set "buffer-file-coding-system" (editor-variable "last-coding-system-used")))))
  count)

(defun editor-after-file-read (count visit replace)
  (setq count (editor-record-read-coding count visit))
  (let ((hooks (editor-variable "after-insert-file-functions")))
    (when (and (plusp count) hooks)
      (el-list-length hooks)
      (let ((names (mapcar #'el-intern '("inhibit-modification-hooks" "buffer-undo-list"))))
        (progv names (mapcar (lambda (name) (el-binding-value name t)) names)
          (dolist (fn (copy-list hooks))
            ;; A format hook sees all the accessible contents when
            ;; replacing, even if only a middle span needed updating.
            (let ((point (el-point)) (tick (el-text-chars-tick (el-current-text))))
              (when replace (el-goto (el-point-min)))
              (let ((result (el-funcall fn (if replace (- (el-point-max) (el-point-min)) count))))
                (when result
                  (editor-inserted-count result)
                  (if (and replace (= tick (el-text-chars-tick (el-current-text))))
                      (el-goto point)
                      (setq count result))))))))))
  count)

(defun editor-read-buffer-file (path visit &optional beg end replace (multibyte t))
  ;; A source read returns decoded text and optional Emacs character
  ;; codes. Never look for an unregistered private name on the host.
  (if (and (editor-private-path-p path) (not (member (gethash path *el-library-files*) '(:data :embedded))))
      (when (gethash path *el-library-files*)
        (when (or beg end) (editor-file-error path "Expected a complete library"))
        (el-read-library path))
      (let ((bytes (editor-read-file path beg end t)))
        (unless (and bytes visit) (return-from editor-read-buffer-file bytes))
        ;; Only a raw coding or Mule's binary detection can bypass strict
        ;; UTF-8 on visits. Keep the requested coding for buffer setup.
        (let* ((coding (editor-insert-coding path bytes beg end replace multibyte visit))
               (spec (el-coding coding))
               (category (el-coding-category spec)))
          (if (or (eq category (el-intern "coding-category-raw-text"))
                  (and (eq category (el-intern "coding-category-undecided"))
                       (find 0 bytes)
                       (eq (el-auto-decoder bytes (el-coding-base spec) nil nil)
                           (el-intern "no-conversion"))))
              (values bytes nil coding)
              (editor-file-text path bytes))))))

(defun editor-visit-representation (coding)
  ;; fileio.c checks :for-unibyte before automatic detection. A multibyte
  ;; buffer can also preserve each octet as an eight-bit character.
  (when (and coding (el-plist-get (el-coding-plist (el-coding coding)) (el-intern ":for-unibyte")))
    (el-funcall (el-intern "set-buffer-multibyte") nil)))

(miricl:target-case
  (:node
   (defun editor-read-device (path visit beg end replace)
     (unless (editor-private-path-p path)
       (let ((info (js:from-js (editor-host-attributes path 1))))
         (unless (eq info js:+null+)
           (let ((type (ash (el-from-js (js:property info "mode")) -12)))
             (unless (= type #o10)
               (when (or visit (and replace (not (eq replace (el-intern "if-regular")))))
                 (editor-file-error path "not a regular file"))
               (when beg
                 (editor-file-error path "can use a start position only in a regular file"))
               (unless (= type #o2) (editor-file-error path "Unsupported special file"))
               (when (and end (>= end array-dimension-limit))
                 (editor-file-error path "Device read exceeds the maximum byte vector length"))
               (unless (js:can-await-p) (editor-file-error path "Reading requires an asynchronous callback"))
               (handler-case
                   (editor-js-octets (js:await (editor-host-read-device path (or end -1))))
                 (js:javascript-error (c) (editor-node-file-error c :read path))))))))))
  (:browser nil))

(defun editor-insert-file (filename &optional visit beg end replace)
  (when (and visit (el-buffer-base *el-buffer*))
    (el-error "Cannot do file visiting in an indirect buffer"))
  (el-check-writable)
  (let* ((path (editor-expand-file-name filename))
         (operation (el-intern "insert-file-contents"))
         (handler (editor-file-handler path operation))
         (literal (eq (gethash (editor-variable "coding-system-for-read") *el-codings*)
                      (el-coding (el-intern "no-conversion")))))
    (when handler
      ;; A handler can report a byte count larger than the decoded text.
      ;; Keep its result, but only pass an accessible character count to
      ;; the hooks. Mule records the handler's coding even for zero.
      (let* ((result (el-funcall handler operation path visit beg end replace))
             (size (and (consp result) (consp (cdr result)) (second result))))
        (when visit (editor-note-saved))
        (let ((count (editor-after-file-read (if (editor-inserted-count-p size) size 0) visit replace)))
          (return-from editor-insert-file (or result (list path count))))))
    (when visit
      (when (or beg end) (el-error "Attempt to visit less than an entire file"))
      (when (and (not replace) (plusp (el-text-size (el-current-text))))
        (el-error "Cannot do file visiting in a non-empty buffer")))
    (setq beg (editor-file-offset beg) end (editor-file-offset end))
    (when (and beg end) (setq end (max beg end)))
    (when (editor-directory-p path)
      (el-signal "file-error" (list "Read error" "Is a directory" path)))
    (multiple-value-bind (regular codes selected)
        (editor-read-buffer-file path visit beg end replace (editor-variable "enable-multibyte-characters"))
      (let ((source (or regular (miricl:target-case
                                 (:node (editor-read-device path visit beg end replace))
                                 (:browser nil)))))
        (unless source
          ;; files.el catches this error and keeps the visit for a new file.
          (when visit
            (setf (el-buffer-file *el-buffer*) path
                  (el-buffer-visited-text *el-buffer*) nil
                  (el-buffer-visited-date *el-buffer*) :missing))
          (el-signal "file-missing" (list "Opening input file" path)))
        ;; For a device, 'if-regular erases the accessible portion instead
        ;; of matching common text and preserving markers across the read.
        (when (and replace (not regular))
          (el-delete-region (el-point-min) (el-point-max))
          (setq replace nil))
        (multiple-value-bind (body coding decoded post)
            (if (el-byte-string-p source)
                ;; On replacement compare the fully converted text to the
                ;; old contents. Otherwise run the hook in the destination.
                (el-convert-string source (or selected (editor-insert-coding path regular beg end replace))
                                   nil (if replace t :buffer))
                (editor-decode-text source codes literal))
          (unless replace (editor-visit-representation selected))
          (let ((text (editor-coded-text body))
                (point (when replace (el-copy-marker (el-point)))))
            (unwind-protect
                 (let ((count (editor-insert-file-text text visit point)))
                   (when post
                     (setq count (editor-post-read-conversion post (el-point) (or decoded count) t)))
                   (editor-set "last-coding-system-used" coding)
                   (when visit
                     (setf (el-buffer-file *el-buffer*) path
                           (el-buffer-visited-text *el-buffer*) source
                           (el-buffer-visited-date *el-buffer*) (editor-visited-date path nil source codes))
                     (editor-note-saved))
                   (list path (editor-after-file-read count visit replace)))
              (when point
                (when (eq *el-buffer* (el-marker-buffer point)) (el-goto point))
                (el-set-marker point nil)))))))))

(el-primitives ("insert-file-contents" (filename &optional visit beg end replace) editor-insert-file))

;; Unknown dates have no stamp, :missing denotes an absent visited file.
;; A supplied timestamp has no recorded size to compare with the current one.
(defun el-visited-file-modtime (buffer)
  (let ((date (el-buffer-visited-date buffer)))
    (cond ((null date) 0)
          ((eq date :missing) -1)
          (t (el-time-convert (cons (car date) 1000000000) nil)))))

(def-el "visited-file-modtime" () (el-visited-file-modtime *el-buffer*))
(def-el "set-visited-file-modtime" (&optional time)
  (cond ((typep time 'fixnum)
         (unless (<= -1 time 0) (el-signal "args-out-of-range" (list time -1 0)))
         (setf (el-buffer-visited-date *el-buffer*) (when (minusp time) :missing))
         nil)
        (time
         (setf (el-buffer-visited-date *el-buffer*) (list (car (el-time-convert time 1000000000))))
         nil)
        ((el-buffer-base *el-buffer*) (el-error "An indirect buffer does not have a visited file"))
        (t
         (let* ((path (editor-expand-file-name (editor-variable "buffer-file-name")))
                (op (el-intern "set-visited-file-modtime"))
                (handler (editor-file-handler path op)))
           (if handler (el-funcall handler op nil)
               (let ((date (editor-visited-date path)))
                 (when date (setf (el-buffer-visited-date *el-buffer*) date))
                 nil))))))

(def-el "verify-visited-file-modtime" (&optional buffer)
  (let* ((buf (el-check-buffer (or buffer *el-buffer*)))
         (path (let ((*el-locals* (el-buffer-locals buf))) (editor-variable "buffer-file-name")))
         (recorded (el-buffer-visited-date buf))
         (op (el-intern "verify-visited-file-modtime")))
    (or (not (el-string-p path)) (not recorded)
        (let ((handler (editor-file-handler path op)))
          (if handler (el-funcall handler op buffer)
              (let ((now (editor-visited-date path)))
                (if (eq recorded :missing) (not now)
                    (and now (= (car now) (car recorded))
                         (or (null (cdr recorded)) (eql (cdr now) (cdr recorded)))))))))))

(defun editor-file-buffer (file path original &optional imported codes selected)
  (multiple-value-bind (text coding)
      (if selected (el-convert-string original selected nil t)
          (editor-decode-text (or original "") codes))
    (let* ((true (editor-visit-truename file))
           (buffer (el-funcall (el-intern "create-file-buffer") file)))
      (el-with-thread-buffer (buffer)
        (editor-visit-representation selected)
        (el-buffer-reset (if selected (el-buffer-input text) text) file)
        (editor-record-visit path true (unless imported original) codes)
        (editor-set "default-directory" (editor-directory file))
        (editor-set "last-coding-system-used" coding)
        (if selected (editor-record-read-coding (length text) t)
            (editor-set "buffer-file-coding-system" coding))
        (when (editor-private-path-p path)
          ;; Use GNU format.el for the read-only distribution, including
          ;; text/enriched greetings. Never save decoded text over these files.
          (handler-case
              (progv (list (el-intern "buffer-undo-list")) (list t)
                (el-funcall (el-intern "format-decode-buffer")))
            (error (c) (el-kill-buffer buffer) (error c)))
          (editor-set "buffer-read-only" t))
        ;; Let files.el select the mode and process safe local variables
        ;; with the same precedence as an ordinary find-file visit.
        (handler-case (el-funcall (el-intern "normal-mode") t)
          (error (c) (el-kill-buffer buffer) (error c)))
        (el-run-hook (el-intern "find-file-hook") nil)
        (el-live-buffer buffer)))))

(defun editor-visit (name)
  (el-buffer-file (el-funcall (el-intern "find-file") name)))

(defun editor-import (text name)
  ;; Import never replaces an existing visit or a previously saved VM file.
  (unless (stringp text) (el-wrong-type "stringp" text))
  (let ((base (editor-expand name)))
    (loop for n from 1
          for candidate = (if (= n 1) base (format nil "~A<~D>" base n))
          do (multiple-value-bind (file path) (editor-visit-path candidate)
               (unless (or (editor-visiting-path path)
                           (miricl:target-case (:node (editor-file-kind path))
                             (:browser (editor-virtual-kind (editor-virtual-path path t)))))
                 (el-funcall (el-intern "pop-to-buffer-same-window") (editor-file-buffer file path text t))
                 (return file))))))

(defun editor-host-file-value (contents)
  (if (or (null contents) (stringp contents)) (js:to-js contents)
      (let ((bytes (js:new (js:global "Uint8Array") (length contents))))
        (dotimes (i (length contents) bytes)
          (setf (js:property bytes i) (aref contents i))))))

(miricl:target-case
  (:node
   (js:define-import editor-host-save ("mirimacs" "save") (:string :value :value :i32 :i32 :i32) :promise)
   (defun editor-write-file (path contents previous &optional operation)
     (unless (js:can-await-p) (editor-file-error path "Saving requires an asynchronous callback"))
     (handler-case (js:await (editor-host-save path (editor-host-file-value contents)
                                               (editor-host-file-value (unless (eq previous :write-only) previous))
                                               (editor-file-modes)
                                               (if (editor-variable "write-region-inhibit-fsync") 0 1)
                                               (cond ((eq operation :append) 1)
                                                     ((or (eq previous :write-only)
                                                          (and (eq operation :region) previous
                                                               (not (editor-file-access-p (editor-directory path) 3))))
                                                      2)
                                                     (t 0))))
       (js:javascript-error (c) (editor-node-file-error c :save path)))))
  (:browser
   (defun editor-write-file (path contents previous &optional operation)
     (handler-case
         (let ((bytes (editor-file-bytes contents)))
           (when (and (null previous) (not (member operation '(:region :append)))
                      (editor-virtual-kind (editor-virtual-path path t)))
             (el-signal "file-already-exists" (list "File already exists" path)))
           (setq path (editor-virtual-path path))
           (when (and previous (not (eq previous :write-only))
                      (not (equalp (editor-file-bytes previous) (editor-read-file path nil nil t))))
             (editor-file-error path "File changed since visited"))
           (editor-require-output path previous)
           (with-open-stream (out (editor-open-output path previous))
             (write-sequence bytes out))
           (unless previous (editor-touch-virtual-directory (editor-directory path)))
           (let ((entry (editor-virtual-entry path nil nil (logand #o666 (editor-file-modes)))))
             (setf (editor-entry-stamp entry) nil)))
       (file-error () (editor-file-error path "Cannot write file"))))))

(defun editor-temp-token ()
  ;; Draw fresh randomness after restoring an image.  fileio.c uses
  ;; six filename characters between the caller's prefix and suffix.
  (let* ((alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
         (part (make-string 6))
         (array (js:new (js:global "Uint8Array") (length part))))
    (js:invoke (js:global "crypto") "getRandomValues" array)
    (dotimes (i (length part) part)
      (setf (char part i) (char alphabet (mod (el-from-js (js:property array i)) (length alphabet)))))))

(defun editor-temp-file (prefix dir-flag suffix text)
  ;; files.el expands PREFIX and deals with magic file names.
  (let ((base (editor-filename-string prefix))
        (end (editor-filename-string suffix))
        (contents (if (and (not dir-flag) (el-string-p text)) (el-string text) ""))
        (*editor-file-modes* (if dir-flag #o700 #o600)))
    ;; Expanding a slash followed by ".." could discard the random part.
    (when (find #\/ (editor-slashes end))
      (editor-file-error suffix "Temporary file suffix contains a directory separator"))
    ;; Only the name-only operation may probe before creation. Otherwise
    ;; use the same exclusive create as new files and directories.
    (loop for name = (concatenate 'string base (editor-temp-token) end)
          for path = (editor-file-path name)
          do (handler-case
                 (cond ((eql dir-flag 0)
                        (unless (miricl:target-case (:node (editor-file-kind path))
                                  (:browser (editor-virtual-kind (editor-virtual-path path t))))
                          (return name)))
                       (dir-flag (editor-make-directory path) (return name))
                       (t (editor-write-file path contents nil) (return name)))
               (elisp-error (c)
                 (unless (eq (el-error-symbol c) (el-intern "file-already-exists")) (error c)))))))

(el-primitives ("make-temp-file-internal" (prefix dir-flag suffix text) editor-temp-file))
(def-el "make-temp-name" (prefix)
  (editor-temp-file prefix 0 "" nil))

(miricl:target-case
  (:node
   (js:define-import editor-host-delete ("mirimacs" "deleteFile") (:string :i32) :promise)
   (js:define-import editor-host-rename ("mirimacs" "renameFile") (:string :string :i32) :promise)
   (defun editor-change-entry (path &optional to replace)
     (unless (js:can-await-p) (editor-file-error path "Changing files requires an asynchronous callback"))
     (handler-case
         (js:await (if to (editor-host-rename path to (if replace 1 0)) (editor-host-delete path 0)))
       (js:javascript-error (c) (editor-node-file-error c (if to :rename :delete) path to)))
     nil))
  (:browser
   (defun editor-move-virtual-file (path to)
     ;; TO is vacant, or nil to unlink. Move the VM bytes only when
     ;; changing the backing name. Unlinking it promotes a surviving
     ;; hard link without copying the data or changing its timestamp.
     (let* ((link (gethash path *editor-virtual-links*))
            (names (and link (editor-link-names link)))
            (entry (gethash path *editor-virtual-files*))
            (new (and to (copy-seq to))))
       (when (or (not link) (and (not (editor-link-target link)) (equal path (car names))))
         (let ((dest (or new (second names))))
           (if dest
               (editor-file-service %%filesystem 2 (editor-file-key path) (editor-file-key dest))
               (editor-file-service %%filesystem 1 (editor-file-key path) nil))))
       (remhash path *editor-virtual-files*)
       (when (and new entry) (setf (gethash new *editor-virtual-files*) entry))
       (when link
         (remhash path *editor-virtual-links*)
         (if new
             (setf (car (member path names :test #'equal)) new
                   (gethash new *editor-virtual-links*) link)
             (let ((rest (delete path names :test #'equal)))
               (setf (editor-link-names link) rest)
               (when (and rest (not (cdr rest)) (not (editor-link-target link)))
                 (remhash (car rest) *editor-virtual-links*)))))))
   (defun editor-remove-virtual-file (path)
     (editor-move-virtual-file path nil))
   (defun editor-change-entry (path &optional to replace)
     (handler-case
         (miricl-threads:without-interrupts
           (setq path (editor-virtual-path path t) to (and to (editor-virtual-path to t)))
           (unless (editor-virtual-kind path)
             (when to (el-signal "file-missing" (list "Renaming" "No such file" path to)))
             (return-from editor-change-entry nil))
           (editor-require-file-access (editor-directory path) 3)
           (when (and to (editor-directory-p (editor-directory to)))
             (editor-require-file-access (editor-directory to) 3))
           (cond ((eq (editor-virtual-kind path) :directory) (editor-file-error path "Expected a regular file"))
                 ((null to) (editor-remove-virtual-file path))
                 ((not (editor-directory-p (editor-directory to)))
                  (el-signal "file-missing" (list "Renaming" "No such directory" path to)))
                 ((not (editor-virtual-kind to)) (editor-move-virtual-file path to))
                 ((not replace) (el-signal "file-already-exists" (list "File already exists" to)))
                 ((or (equal path to)
                      (and (gethash path *editor-virtual-links*)
                           (eq (gethash path *editor-virtual-links*) (gethash to *editor-virtual-links*))))
                  (return-from editor-change-entry nil))
                 ((eq (editor-virtual-kind to) :directory) (editor-file-error to "Expected a regular file"))
                 (t
                  ;; The VM's Common Lisp rename requires a vacant target.
                  ;; Retain the old entry in case the replacement fails.
                  (let ((backup (editor-temp-file (concatenate 'string to "-") 0 "" nil)) moved)
                    (editor-move-virtual-file to backup)
                    (unwind-protect
                         (progn (editor-move-virtual-file path to) (setq moved t))
                      (if moved (editor-remove-virtual-file backup) (editor-move-virtual-file backup to))))))
           (let ((parent (editor-directory path))
                 (dest (when to (editor-directory to))))
             (editor-touch-virtual-directory parent)
             (when (and dest (not (equal dest parent))) (editor-touch-virtual-directory dest))))
       (file-error () (editor-file-error path (if to "Cannot rename file" "Cannot delete file"))))
     nil)))

;; files.el implements delete-file, including magic filenames and trash.
(def-el "delete-file-internal" (filename)
  (editor-change-entry (editor-file-path (editor-expand-file-name filename))))

;; files.el handles recursion, trash and file name handlers. This primitive
;; only removes one empty directory and never follows a final symlink.
(def-el "delete-directory-internal" (directory)
  (let ((path (editor-file-path
               (el-funcall (el-intern "directory-file-name") (editor-expand-file-name directory)))))
    (miricl:target-case
      (:node
       (unless (js:can-await-p) (editor-file-error path "Changing directories requires an asynchronous callback"))
       (handler-case (js:await (editor-host-delete path 1))
         (js:javascript-error (c) (editor-node-file-error c :rmdir path))))
      (:browser
       (handler-case
           (miricl-threads:without-interrupts
             (setq path (editor-virtual-path path t))
             (unless (eq (editor-virtual-kind path) :directory)
               (if (editor-virtual-kind path) (editor-file-error path "Not a directory")
                   (el-signal "file-missing" (list "Removing directory" "No such directory" path))))
             (editor-require-file-access (editor-directory path) 3)
             (when (loop with dir = (editor-as-directory path)
                         for name being the hash-keys of *editor-virtual-links*
                         thereis (equal (editor-directory name) dir))
               (editor-file-error path "Directory not empty"))
             (editor-remove-virtual-file path)
             (remhash (editor-as-directory path) *editor-virtual-files*)
             (editor-touch-virtual-directory (editor-directory path)))
         (file-error () (editor-file-error path "Cannot remove directory")))))
    nil))

(defun editor-rename-target (from newname &optional rename)
  ;; Expanding an empty basename in a directory names that directory
  ;; itself, as when both arguments to make-symbolic-link end in /.
  ;; Only rename-file strips a directory's trailing separator before
  ;; resolving the destination. Its interactive prompt needs the same path.
  (when rename (setq from (el-funcall (el-intern "directory-file-name") from)))
  (if (el-funcall (el-intern "directory-name-p") newname)
      (editor-expand-file-name (el-funcall (el-intern "file-name-nondirectory") from) newname)
      (editor-expand-file-name newname)))

(defun editor-entry-exists-p (path)
  ;; A dangling symlink occupies the name even if its target is absent.
  (or (el-funcall (el-intern "file-symlink-p") path)
      (el-funcall (el-intern "file-exists-p") path)))

(defun editor-query-overwrite (path)
  (or (el-funcall (el-intern "y-or-n-p") (format nil "File ~A already exists, overwrite anyway? " path))
      (el-signal "file-already-exists" (list "File already exists" path))))

(defun editor-replace-entry-p (path ok)
  (if (typep ok 'fixnum)
      (and (editor-entry-exists-p path) (editor-query-overwrite path))
      ok))

(miricl:target-case
  (:node
   (js:define-import editor-host-link ("mirimacs" "linkFile") (:string :string :i32 :i32) :promise)
   (js:define-import editor-host-copy ("mirimacs" "copyFile") (:string :string :i32 :i32 :i32 :i32 :i32) :promise)
   (defun editor-copy-file (path dest replace keep-time ownership permissions)
     (unless (js:can-await-p) (editor-file-error path "Copying files requires an asynchronous callback"))
     (handler-case
         (js:await (editor-host-copy path dest (if replace 1 0) (if keep-time 1 0)
                                     (if ownership 1 0) (if permissions 1 0) (editor-file-modes)))
       (js:javascript-error (c) (editor-node-file-error c :copy path dest)))))
  (:browser
   (defun editor-link-file (source dest symbolic replace)
     (miricl-threads:without-interrupts
       (setq dest (editor-virtual-path dest t))
       (unless symbolic
         (setq source (editor-virtual-path source t))
         (case (editor-virtual-kind source)
           (:directory (editor-file-error source "Cannot link a directory"))
           ((nil) (el-signal "file-missing" (list "Adding new name" "No such file" source dest)))))
       (when (equal source "") (editor-file-error dest "Empty symbolic link target"))
       (let* ((dir (editor-directory dest))
              (existing (editor-virtual-kind dest))
              (group (unless symbolic (gethash source *editor-virtual-links*))))
         (unless (editor-directory-p dir)
           (el-signal "file-missing" (list "Creating link" "No such directory" dir)))
         (editor-require-file-access dir 3)
         (when existing
           (unless replace (el-signal "file-already-exists" (list "File already exists" dest)))
           (when (eq existing :directory) (editor-file-error dest "Is a directory"))
           (when (and (not symbolic)
                      (or (equal source dest) (and group (eq group (gethash dest *editor-virtual-links*)))))
             (return-from editor-link-file nil))
           (editor-remove-virtual-file dest))
         (let* ((name (copy-seq dest))
                (link (or group (make-editor-link :names (list (if symbolic name (copy-seq source)))
                                                 :target (and symbolic (copy-seq source)))))
                (stamp (editor-touch-virtual-directory dir)))
           (if symbolic
               (setf (editor-entry-stamp (editor-virtual-entry name nil nil #o777)) stamp)
               (let ((names (editor-link-names link)))
                 (setf (gethash (car names) *editor-virtual-links*) link
                       (gethash name *editor-virtual-files*) (editor-virtual-entry source nil nil))
                 (push name (cdr names))))
           (setf (gethash name *editor-virtual-links*) link))))
     nil)

   (defun editor-copy-file (path dest replace keep-time ownership permissions)
     ;; All writable VM files share one owner.
     (declare (ignore ownership))
     (setq path (editor-virtual-path path))
     (when (editor-directory-p path) (editor-file-error path "Not a regular file"))
     (handler-case
         (with-open-stream (in (or (editor-open-input path)
                                   (el-signal "file-missing" (list "Opening input file" "No such file" path))))
           (editor-require-file-access path 4)
           ;; Check the entry before following the final link. Replacement
           ;; must report link loops and never create a dangling link's target.
           (let* ((target (editor-virtual-path dest t))
                  (existing (editor-virtual-kind target)))
             (cond (existing
                    (unless replace (el-signal "file-already-exists" (list "File exists" dest)))
                    (setq target (editor-virtual-path target))
                    (case (editor-stored-file-kind target)
                      (:directory (editor-file-error dest "Not a regular file"))
                      ((nil) (el-signal "file-missing" (list "Opening output file" "No such file" dest))))
                    (when (equal path target) (editor-file-error path "Input and output files are the same")))
                   ((not (editor-directory-p (editor-directory target)))
                    (el-signal "file-missing" (list "Opening output file" "No such directory" dest))))
             (editor-require-output target existing)
             (with-open-stream (out (editor-open-output target replace))
               (loop with bytes = (make-array 65536 :element-type '(unsigned-byte 8))
                     for n = (read-sequence bytes in) while (plusp n)
                     do (write-sequence bytes out :end n)))
             (unless existing (editor-touch-virtual-directory (editor-directory target)))
             (let* ((from (editor-virtual-entry path nil nil))
                    (to (editor-virtual-entry target nil nil))
                    (mode (editor-entry-modes from)))
               (when (or permissions (not existing))
                 (setf (editor-entry-modes to) (if permissions mode (logand mode (editor-file-modes)))))
               (setf (editor-entry-stamp to) (and keep-time (editor-virtual-timestamp path from))))))
       (file-error () (editor-file-error path "Cannot copy file"))))))

(def-el "copy-file" (file newname &optional ok-if-already-exists keep-time preserve-uid-gid preserve-permissions)
  (let* ((from (editor-expand-file-name file))
         (to (editor-rename-target from newname))
         (op (el-intern "copy-file"))
         (handler (or (editor-file-handler from op) (editor-file-handler to op))))
    (if handler
        (el-funcall handler op from to ok-if-already-exists keep-time preserve-uid-gid preserve-permissions)
        (let* ((path (editor-file-path from)) (dest (editor-file-path to))
               (replace (editor-replace-entry-p dest ok-if-already-exists)))
          (editor-copy-file path dest replace keep-time preserve-uid-gid preserve-permissions)
          nil))))

(def-el "rename-file" (file newname &optional ok-if-already-exists)
  (let* ((from (editor-expand-file-name file))
         (to (editor-rename-target from newname t))
         (op (el-intern "rename-file"))
         (handler (or (editor-file-handler from op) (editor-file-handler to op))))
    (if handler
        (el-funcall handler op from to ok-if-already-exists)
        (let* ((path (editor-file-path from nil (miricl:target-case (:node t) (:browser nil))))
               (dest (editor-file-path to))
               (replace (or (and *editor-windows-root* (string-equal path dest))
                            (editor-replace-entry-p dest ok-if-already-exists))))
          (editor-change-entry path dest replace)))))

(defun editor-make-link (from newname ok symbolic)
  ;; A symbolic link stores its target text relative to the link's
  ;; directory. Only its new name can select a file name handler.
  (let* ((to (editor-rename-target from newname))
         (op (el-intern (if symbolic "make-symbolic-link" "add-name-to-file")))
         (handler (or (and (not symbolic) (editor-file-handler from op))
                      (editor-file-handler to op))))
    (if handler (el-funcall handler op from to ok)
        (let* ((source (if symbolic (editor-guest-name from) (editor-file-path from)))
               (dest (editor-file-path to))
               (replace (editor-replace-entry-p dest ok)))
          (miricl:target-case
            (:browser (editor-link-file source dest symbolic replace))
            (:node
             (unless (js:can-await-p) (editor-file-error dest "Creating a link requires an asynchronous callback"))
             (handler-case (js:await (editor-host-link source dest (if symbolic 1 0) (if replace 1 0)))
               (js:javascript-error (c) (editor-node-file-error c (if symbolic :symlink :link) source dest)))
             nil))))))

(def-el "add-name-to-file" (file newname &optional ok-if-already-exists)
  (editor-make-link (editor-expand-file-name file) newname ok-if-already-exists nil))

(def-el "make-symbolic-link" (target linkname &optional ok-if-already-exists)
  (let ((name (editor-filename-string target)))
    (when (typep ok-if-already-exists 'fixnum)
      (cond ((eql (position #\~ name) 0) (setq name (editor-expand-file-name name)))
            ((and (>= (length name) 2) (string= name "/:" :end1 2)) (setq name (subseq name 2)))))
    (editor-make-link name linkname ok-if-already-exists t)))

;; files.el supplies the lock name, including transforms. A lock belongs
;; to this session only while the entry we created still has its original
;; identity and contents. A PID alone can be shared by multiple VMs.
(el-defvar (el-intern "create-lockfiles") nil)
(defvar *editor-locks* (make-hash-table :test 'equal))

(defun editor-lock-path (file)
  (let* ((expanded (editor-expand-file-name file))
         (name (el-funcall (el-intern "make-lock-file-name") expanded)))
    (when name
      (let ((path (editor-expand (editor-filename-string name))))
        (unless (or (editor-private-path-p path) (equal path expanded))
          (editor-file-path path))))))

(miricl:target-case
  (:node
   (js:define-import editor-host-read-lock ("mirimacs" "readLock") (:string) :value)
   (js:define-import editor-host-remove-lock ("mirimacs" "removeLock") (:string :string :string) :void)
   (defun editor-lock-entry (path)
     (handler-case
         (let ((entry (js:from-js (editor-host-read-lock path))))
           (unless (eq entry js:+null+)
             (cons (js:from-js (js:property entry "id")) (js:from-js (js:property entry "data")))))
       (js:javascript-error () (editor-file-error path "Cannot read file lock"))))
   (defun editor-create-lock (path data)
     (unless (js:can-await-p) (editor-file-error path "Locking requires an asynchronous callback"))
     (handler-case (js:await (editor-host-link data path 1 0))
       (js:javascript-error (c)
         (let ((code (js:from-js (js:property (js:javascript-error-value c) "code"))))
           (if (member code '("ENOSYS" "ENAMETOOLONG" "EPERM") :test #'equal)
               (editor-write-file path data nil)
               (editor-node-file-error c :symlink data path))))))
   (defun editor-remove-lock (path entry)
     (handler-case (editor-host-remove-lock path (car entry) (cdr entry))
       (js:javascript-error () (editor-file-error path "Cannot remove file lock")))))
  (:browser
   (defun editor-lock-entry (path)
     (setq path (editor-virtual-path path t))
     (case (editor-virtual-kind path)
       (:directory (editor-file-error path "Is a directory"))
       (:file (let ((link (gethash path *editor-virtual-links*)))
                (cons (editor-entry-id (editor-virtual-entry path nil nil))
                      (or (and link (editor-link-target link)) (editor-read-file path)))))))
   (defun editor-create-lock (path data)
     (miricl-threads:without-interrupts (editor-write-file path data nil)))
   (defun editor-remove-lock (path entry)
     (miricl-threads:without-interrupts
       (when (equal entry (editor-lock-entry path)) (editor-change-entry path))))))

(defun editor-lock-text-p (data)
  ;; A symbolic lock target is a single component, never a path.
  (not (find-if (lambda (c) (or (< (char-code c) 32) (char= c #\/) (char= c #\\))) data)))

(defun editor-lock-data ()
  ;; Boot time is optional in the GNU protocol and unavailable in the VM.
  (let ((user (el-funcall (el-intern "user-login-name")))
        (host (el-funcall (el-intern "system-name")))
        (pid (el-funcall (el-intern "emacs-pid"))))
    (when (and (integerp pid) (plusp pid))
      (let ((data (format nil "~A@~A.~D" (if (el-string-p user) (el-string user) "")
                          (if (el-string-p host) (substitute #\- #\@ (el-string host)) "") pid)))
        (when (editor-lock-text-p data) data)))))

(defun editor-foreign-lock (path data)
  ;; In USER@HOST.PID[:BOOT] USER can contain '@', HOST can contain
  ;; dots, and CIFS can translate the colon to U+F022.
  (let* ((at (position #\@ data :from-end t))
         (dot (position #\. data :from-end t))
         (colon (or (and dot (position-if (lambda (c) (or (char= c #\:) (= (char-code c) #xf022)))
                                          data :start (1+ dot)))
                    (length data))))
    (flet ((decimal (start end)
             (when (and (< start end) (char= (char data start) #\-)) (incf start))
             (and (< start end) (loop for i from start below end always (char<= #\0 (char data i) #\9)))))
      (unless (and at dot (< at dot) (decimal (1+ dot) colon)
                   (or (= colon (length data)) (decimal (1+ colon) (length data)))
                   (editor-lock-text-p data))
        (editor-file-error path "Invalid file lock")))
    (values (subseq data 0 at)
            (format nil "~A (pid ~A)" (subseq data 0 dot) (subseq data (1+ dot) colon)))))

(defun editor-lock-owner (path &optional data)
  (let* ((created (and data (handler-case (progn (editor-create-lock path data) t)
                              (elisp-error (c)
                                (unless (el-condition-p (el-error-symbol c) (el-intern "file-error"))
                                  (error c))))))
         (entry (editor-lock-entry path)))
    (when (and created (equal data (cdr entry)))
      (setf (gethash (copy-seq path) *editor-locks*) entry))
    (cond ((and entry (equal entry (gethash path *editor-locks*))) (values t entry))
          (t (remhash path *editor-locks*)
             (when entry (editor-foreign-lock path (cdr entry)))))))

(defun editor-try-lock (path &optional data)
  ;; GNU filelock.c lets edits continue after file system failures.
  ;; A conflict signaled by userlock.el must still abort the change.
  (handler-case (editor-lock-owner path data)
    (elisp-error (c)
      (unless (el-condition-p (el-error-symbol c) (el-intern "file-error")) (error c)))))

(defun editor-lock-file (file)
  (let* ((buffer *el-buffer*) (op (el-intern "lock-file")) (handler (editor-file-handler file op)))
    (prog1
        (el-with-thread-buffer (buffer)
          (if handler (el-funcall handler op file)
              (let ((path (and (editor-variable "create-lockfiles") (editor-lock-path file)))
                    (owner (el-funcall (el-intern "get-truename-buffer") file)))
                ;; Check for supersession even with lock files disabled.
                (when (and owner (not (el-funcall (el-intern "verify-visited-file-modtime") owner))
                           (el-funcall (el-intern "file-exists-p") file)
                           (not (and path (eq t (editor-try-lock path)))))
                  (el-funcall (el-intern "userlock--ask-user-about-supersession-threat") file))
                (when path
                  (multiple-value-bind (user opponent) (editor-try-lock path (editor-lock-data))
                    (when (and (stringp user) (el-funcall (el-intern "ask-user-about-lock") file opponent))
                      ;; Neither host can safely replace another session's lock.
                      (el-signal "file-locked" (list file opponent "Cannot take over another lock")))))
                nil)))
      (unless (el-buffer-name buffer) (el-error "File check killed its buffer")))))

(defun editor-unlock-file (file)
  (let* ((op (el-intern "unlock-file")) (handler (editor-file-handler file op)))
    (el-with-thread-buffer (*el-buffer*)
      (cond (handler (el-funcall handler op file))
            ((or (editor-variable "create-lockfiles") (plusp (hash-table-count *editor-locks*)))
             (handler-case
                 (let ((path (editor-lock-path file)))
                   (when path
                     (multiple-value-bind (owner entry) (editor-lock-owner path)
                       (when (eq owner t)
                         (editor-remove-lock path entry)
                         (remhash path *editor-locks*)))))
               (elisp-error (c)
                 (unless (el-condition-p (el-error-symbol c) (el-intern "file-error")) (error c))
                 (el-funcall (el-intern "userlock--handle-unlock-error")
                             (list (el-intern "file-error") "Unlocking file" (car (el-error-data c)) file))))))))
  nil)

(el-primitives ("lock-file" (file) editor-lock-file)
               ("unlock-file" (file) editor-unlock-file))

(def-el "file-locked-p" (filename)
  (let* ((op (el-intern "file-locked-p")) (handler (editor-file-handler filename op)))
    (if handler (el-funcall handler op filename)
        (let ((path (editor-lock-path filename)))
          (when path
            (handler-case (values (editor-lock-owner path))
              (elisp-error (c)
                (unless (el-condition-p (el-error-symbol c) (el-intern "file-error")) (error c))
                (el-signal "file-error" (list "Testing file lock" (car (el-error-data c)) filename)))))))))

(def-el "lock-buffer" (&optional file)
  (when (and file (not (el-string-p file))) (el-wrong-type "stringp" file))
  (let ((target (or file (editor-variable "buffer-file-truename"))))
    (when (and target (el-buffer-modified *el-buffer*)) (editor-lock-file target)))
  nil)

(defun editor-unlock-buffer (buffer)
  (when (el-buffer-modified buffer)
    (let ((file (let ((*el-locals* (el-buffer-locals buffer))) (editor-variable "buffer-file-truename"))))
      (when (el-string-p file) (editor-unlock-file file)))))

(def-el "unlock-buffer" () (editor-unlock-buffer *el-buffer*))

(defun editor-output-string (value)
  ;; Preserve byte strings which contain UTF-8. Never pass an invalid
  ;; byte sequence through a host string and silently change its contents.
  (if (stringp value) value
      (handler-case (miricl-utf8:decode (el-utf8-encode value t))
        (error () (el-error "Cannot write non-UTF-8 data to a text file")))))

(defun editor-output-region (start end annotations coding)
  (if (null annotations) (editor-coding-input start end coding)
      ;; An annotation is inserted before its position. One at END
      ;; follows the last character written. Keep raw characters intact
      ;; until the coding system has been selected.
      (let ((at start) parts)
        (dolist (entry annotations)
          (let ((pos (car entry)))
            (when (<= at pos end)
              (push (editor-coding-input at pos coding) parts)
              (push (cdr entry) parts)
              (setq at pos))))
        (push (editor-coding-input at end coding) parts)
        (el-concat-characters (nreverse parts)))))

(defun editor-write-formats (auto-save)
  (let ((formats (if auto-save (editor-variable "buffer-auto-save-file-format") t)))
    (if (eq formats t) (editor-variable "buffer-file-format") formats)))

(defun editor-write-annotations (start end writer auto-save)
  (let* ((original *el-buffer*) (buffers (list original)) annotations
         (saved (el-funcall (el-intern "mirimacs--save-restriction"))))
    (labels ((annotate (fn &optional format count)
               (let* ((prior *el-buffer*)
                      (new (progv (list (el-intern "write-region-annotations-so-far")) (list annotations)
                             (if count (el-funcall fn format start end original count)
                                 (el-funcall fn start end)))))
                 (unless (eq prior *el-buffer*)
                   (push *el-buffer* buffers)
                   (setq start (el-point-min) end (el-point-max) annotations nil))
                 ;; The hook has access to both lists. Validate and copy
                 ;; their spines before traversing or sorting them.
                 (el-list-length annotations)
                 (el-list-length new)
                 (let ((all (append annotations (copy-list new))))
                   (dolist (entry all)
                     (unless (consp entry) (el-wrong-type "consp" entry))
                     (unless (integerp (car entry)) (el-wrong-type "integerp" (car entry)))
                     (unless (el-string-p (cdr entry)) (el-wrong-type "stringp" (cdr entry))))
                   (setq annotations (stable-sort all #'< :key #'car))))))
      (unwind-protect
           (el-with-thread-buffer (original)
             (unwind-protect
                  (progn
                    (el-clear-labels)
                    (unless start (el-widen))
                    (unless (el-string-p start)
                      (el-run-hook (el-intern "write-region-annotate-functions") nil nil #'annotate)
                      (let ((formats (editor-write-formats auto-save)))
                        (el-list-length formats)
                        (loop for fmt in (copy-list formats) for i from 0
                              do (annotate (el-intern "format-annotate-function") fmt i))))
                    (funcall writer start end annotations))
               (dolist (buffer buffers)
                 (when (el-buffer-name buffer)
                   (el-set-buffer buffer)
                   (let ((post (editor-variable "write-region-post-annotation-function")))
                     (when post (el-funcall post)))))))
        (el-funcall (el-intern "mirimacs--restore-restriction") saved)))))

(defun editor-write-at (path previous contents append)
  ;; A replacement can change the encoding. Keep the original bytes
  ;; for the conflict check and validate the resulting UTF-8 on edit.
  (if (null append) contents
      (let* ((bytes (editor-file-bytes (or previous "")))
             (replacement (editor-file-bytes contents))
             (offset (if (realp append) append (length bytes))))
        (unless (and (integerp offset) (<= 0 offset (length bytes)))
          (editor-file-error path "Invalid file offset"))
        (let ((out (make-array (max (length bytes) (+ offset (length replacement)))
                               :element-type '(unsigned-byte 8))))
          (replace out bytes)
          (replace out replacement :start1 offset)
          (if (stringp contents) (editor-file-text path out) out)))))

(defun editor-write-coding (start end file append visit lockname)
  ;; File output records a specific EOL variant. An explicit coding
  ;; without one uses the editor's system EOL (LF on both hosts).
  (let ((explicit (editor-variable "coding-system-for-write")))
    (when explicit (return-from editor-write-coding (el-coding-ending explicit 0))))
  (let* ((local (el-intern "buffer-file-coding-system"))
         (preferred (or (and (el-local-p local) (el-value local))
                        (cdr (el-funcall (el-intern "find-operation-coding-system")
                                         (el-intern "write-region") start end file append visit lockname))))
         (coding (or preferred (el-value local) (el-intern "utf-8-unix")))
         (category (el-coding-category (el-coding coding)))
         (select (editor-variable "select-safe-coding-system-function")))
    ;; Mule resolves undecided encodings using the coding cookie and
    ;; the text being written, and checks charset representability.
    (when (and (or (eq category (el-intern "coding-category-undecided"))
                   (eq category (el-intern "coding-category-iso-7"))
                   (eq category (el-intern "coding-category-charset")))
               select (el-fboundp select))
      (setq coding (or (el-funcall select start end coding nil file) coding)))
    ;; Like choose_write_coding_system, let a local or file-name
    ;; choice inherit an unspecified EOL from the global default.
    (let* ((parent (and preferred (vectorp (el-coding-eol (el-coding coding)))
                        (let ((*el-locals* nil)) (el-value local))))
           (eol (and parent (el-coding-eol (el-coding parent)))))
      (el-coding-ending coding (if (integerp eol) eol 0)))))

(defun editor-encode-output (text coding)
  (let* ((spec (el-coding coding)) (category (el-coding-category spec)))
    (if (or (eq category (el-intern "coding-category-raw-text"))
            (eq category (el-intern "coding-category-charset"))
            (eq category (el-intern "coding-category-emacs-mule"))
            (el-plist-get (el-coding-plist spec) (el-intern ":pre-write-conversion"))
            (eq (el-plist-get (el-coding-plist spec) (el-intern ":coding-type")) (el-intern "iso-2022"))
            ;; An automatically selected UTF-8 coding still writes a
            ;; unibyte string's original octets, including raw bytes.
            (and (el-byte-string-p text) (not (editor-variable "coding-system-for-write"))))
        ;; A failed file encoding must leave the original bytes intact.
        ;; ISO 2022 uses its substitution character only for explicit
        ;; string and region conversions.
        (el-convert-string text coding (if (eq category (el-intern "coding-category-iso-7")) :file t) t)
        (editor-encode-text (editor-output-string text) coding))))

(defvar *editor-auto-saving* nil)

(defun editor-write-region (start end filename &optional append visit lockname mustbenew)
  ;; A file name handler may delegate the same write back to write-region.
  (let ((auto-save (eq *editor-auto-saving* *el-buffer*))
        (visiting (or (eq visit t) (el-string-p visit)))
        (op (el-intern "write-region")))
    (when (and visiting (el-buffer-base *el-buffer*))
      (el-error "Cannot do file visiting in an indirect buffer"))
    (unless (or (null start) (el-string-p start))
      (multiple-value-setq (start end) (el-region-bounds start end)))
    (let* ((path (editor-expand-file-name filename))
           (target (if (el-string-p visit) (editor-expand-file-name visit) path))
           (handler (or (editor-file-handler path op)
                        (and (el-string-p visit) (editor-file-handler visit op)))))
      ;; An expand-file-name handler can leave a different buffer
      ;; current. Never write its contents to this recovery file.
      (when auto-save (el-set-buffer *editor-auto-saving*))
      (if handler
          (prog1 (el-funcall handler op start end path append visit (or lockname target) mustbenew)
            (when (and visiting (not auto-save))
              (setf (el-buffer-file *el-buffer*) target)
              (editor-note-saved)))
          (let* ((file (editor-file-path path))
                 (previous (cond ((eq mustbenew (el-intern "excl")) nil)
                                 ((and auto-save visiting) (el-buffer-visited-text *el-buffer*))
                                 ;; Truncating a writable file needs no read permission.
                                 ;; Keep a byte snapshot whenever a comparison is possible.
                                 ((and (null append) (editor-file-access-p file 2)
                                       (not (editor-file-access-p file 4))) :write-only)
                                 (t (editor-read-file file nil nil t))))
                 coding contents)
            (when (and mustbenew previous) (editor-query-overwrite file))
            (flet ((output (from to annotations)
                     (unless from (setq from (el-point-min) to (el-point-max)))
                     (setq coding (if (and auto-save (not visiting)) (el-intern "utf-8-emacs-unix")
                                      (editor-write-coding from to file append visit lockname)))
                     (editor-set "last-coding-system-used" coding)
                     (let* ((text (if (el-string-p from) from (editor-output-region from to annotations coding)))
                            (encoded (editor-encode-output text coding)))
                       (setq contents (editor-write-at file previous encoded append))
                       (editor-write-file file contents previous
                                          (cond ((eq mustbenew (el-intern "excl")) :exclusive)
                                                ((and append (not (realp append))) :append)
                                                (t :region))))))
              (cond ((or (null start) (editor-variable "write-region-post-annotation-function")
                         (and (not (el-string-p start))
                              (or (editor-write-formats auto-save)
                                  (editor-variable "write-region-annotate-functions"))))
                     (editor-write-annotations start end #'output auto-save))
                    (t (output start end nil))))
            (when (and visiting (or (not auto-save)
                                    (and (eq *editor-auto-saving* *el-buffer*)
                                         (equal target (el-buffer-file *el-buffer*)))))
              (setf (el-buffer-file *el-buffer*) target
                    (el-buffer-visited-text *el-buffer*) contents
                    (el-buffer-visited-date *el-buffer*) (editor-visited-date file))
              ;; An auto-save must check for edits made by post-write hooks.
              (unless auto-save (editor-note-saved)))
            (when (and (not auto-save) (or (null visit) visiting) (not (editor-variable "noninteractive")))
              (el-funcall (el-intern "message") "Wrote %s" target))
            nil)))))

(el-primitives ("write-region" (start end filename &optional append visit lockname mustbenew)
                editor-write-region))

(def-el "recent-auto-save-p" ()
  (not (null (el-buffer-auto-save-tick *el-buffer*))))

(defun editor-note-auto-save ()
  (let ((text (el-current-text)))
    (setf (el-buffer-auto-save-tick *el-buffer*)
          (and (el-text-modified text) (el-text-tick text)))
    (el-update-saved-size (el-text-size text)))
  nil)

(el-primitives ("set-buffer-auto-saved" () editor-note-auto-save))

(defun editor-query-delete-auto-save ()
  (let ((buffer *el-buffer*) (file (editor-variable "buffer-file-name"))
        (name (editor-variable "buffer-auto-save-file-name")))
    (when (and (editor-variable "kill-buffer-delete-auto-save-files")
               (editor-variable "delete-auto-save-files")
               (el-string-p file) (el-string-p name) (not (el-string-equal file name))
               (el-funcall (el-intern "file-exists-p") name)
               (el-funcall (el-intern "yes-or-no-p") "Delete auto-save file? ")
               (eq *el-buffer* buffer) (el-buffer-name buffer)
               (eq file (editor-variable "buffer-file-name"))
               (eq name (editor-variable "buffer-auto-save-file-name")))
      (el-funcall (el-intern "delete-auto-save-file-if-necessary")))))

(defun editor-auto-save-target (quiet)
  (let ((name (editor-variable "buffer-auto-save-file-name"))
        (size (editor-variable "buffer-saved-size")))
    (when (and (el-string-p name) (typep size 'fixnum) (not (minusp size)))
      ;; GNU 31.1 fileio.c pauses normal auto-saving after a large deletion.
      (if (and (not quiet) (not (editor-variable "auto-save-include-big-deletions"))
               (editor-variable "buffer-file-name") (> size 5000)
               (< (* 4 (el-text-size (el-current-text))) (* 3 size)))
          (progn
            (el-update-saved-size -1)
            (el-funcall (el-intern "message")
                        "Buffer %s has shrunk a lot; auto save disabled in that buffer until next real save"
                        (el-buffer-name *el-buffer*))
            nil)
          name))))

(defun editor-auto-save-warning (buffer condition)
  (unless (el-condition-p (el-error-symbol condition) (el-intern "error")) (error condition))
  (el-funcall (el-intern "display-warning") (el-intern "auto-save")
              (el-format-message "Auto-saving %s: %s" (el-buffer-name buffer)
                                 (el-error-message-string (el-error-descriptor condition)))
              (el-intern ":error")))

(defun editor-auto-save-buffer (buffer name)
  ;; simple.el chooses the destination when auto-save-mode is enabled.
  (let* ((file (editor-variable "buffer-file-name"))
         (visiting (and (el-string-p file) (el-string-equal file name)))
         (text (el-buffer-text buffer)) (tick (el-text-tick text)) (size (el-text-size text))
         written)
    ;; Even the file-modes handler can switch buffers or replace the visit.
    (flet ((reselect ()
             (when (and (el-buffer-name buffer) (eq text (el-buffer-text buffer)))
               (el-set-buffer buffer)
               (and (equal file (editor-variable "buffer-file-name"))
                    (eq name (editor-variable "buffer-auto-save-file-name"))))))
      (handler-case
          (let* ((mode (and file (el-funcall (el-intern "file-modes") file)))
                 (*editor-file-modes* (logand (editor-file-modes)
                                             (if (typep mode 'fixnum) (logior #o600 mode) #o666)))
                 (*editor-auto-saving* buffer))
            (when (and (reselect) (= tick (el-text-tick text)))
              (editor-write-region nil nil name nil (if visiting t (el-intern "lambda")))
              (setq written t)))
        (elisp-error (c) (editor-auto-save-warning buffer c)))
      ;; GNU fileio.c records the attempt even on a warning, so an unchanged
      ;; buffer won't warn repeatedly. Never clear edits made by a callback.
      (when (reselect)
        (cond ((= tick (el-text-tick text))
               (if (and written visiting) (editor-note-saved) (editor-note-auto-save)))
              ((and written (el-text-modified text) (not (el-buffer-auto-saved-p buffer)))
               (setf (el-buffer-auto-save-tick buffer) (unless visiting tick))
               (el-update-saved-size size)))))
    written))

(def-el "do-auto-save" (&optional no-message current-only)
  "Auto-save changed buffers.  NO-MESSAGE suppresses progress messages.
If CURRENT-ONLY is non-nil, save only the current buffer."
  (let ((current *el-buffer*)
        (quiet (or no-message (plusp (el-funcall (el-intern "minibuffer-depth")))))
        saved failed deferred)
    (el-with-thread-buffer (current)
      (handler-case (el-run-hook (el-intern "auto-save-hook") nil)
        (elisp-error (c) (editor-auto-save-warning current c))))
    ;; Save ordinary files before invoking potentially slow handlers.
    (labels ((save (buffer defer)
               (when (and (el-buffer-name buffer) (not (el-buffer-base buffer))
                          (el-buffer-modified buffer) (not (el-buffer-auto-saved-p buffer)))
                 (el-with-thread-buffer (buffer)
                   (let ((name (editor-auto-save-target quiet)))
                     (when name
                       (if (and defer (editor-file-handler name (el-intern "write-region")))
                           (push buffer deferred)
                           (progn
                             (unless (or quiet saved) (el-funcall (el-intern "message") "Auto-saving..."))
                             (setq saved t)
                             (unless (editor-auto-save-buffer buffer name) (setq failed t))))))))))
      (if current-only (save current nil)
          (dolist (buffer (copy-list *el-buffers*)) (save buffer t)))
      (dolist (buffer (nreverse deferred)) (save buffer nil)))
    (when (and saved (not failed) (not quiet)) (el-funcall (el-intern "message") "Auto-saving...done")))
  nil)

(defun editor-handler-file-bytes (path)
  ;; Representation handlers can use a temporary buffer for all I/O.
  ;; Compare the actual mounted file, never the transformed buffer.
  (when (and (not (editor-private-path-p path))
             (not (el-funcall (el-intern "file-remote-p") path))
             (miricl:target-case (:node (editor-host-regular-p path))
                                 (:browser (eq (editor-file-kind path) :file))))
    (editor-read-file path nil nil t)))

(defun editor-save-via-handler (buffer path true previous)
  (let ((current (editor-handler-file-bytes path)))
    (unless (if (or previous current)
                (equalp (editor-file-bytes previous) current)
                (el-funcall (el-intern "verify-visited-file-modtime")))
      (editor-file-error path "File changed on disk")))
  (editor-write-region nil nil path nil t true)
  (el-set-buffer buffer)
  (editor-handler-file-bytes path))

(defun editor-save (&optional name)
  (let ((buffer (or (el-buffer-base *el-buffer*) *el-buffer*)))
    (el-with-thread-buffer (buffer)
      (let* ((file (el-buffer-file buffer))
             (target (cond ((and name (equal "" (editor-basename name)))
                            (concatenate 'string name (editor-basename (or file (el-buffer-name buffer)))))
                           (name name) (file file) (t (el-error "Buffer is not visiting a file")))))
        (multiple-value-bind (path storage handler) (editor-visit-path target)
          (editor-save-current buffer path storage name handler))))))

(defun editor-save-needs-writer-p (buffer raw)
  (let ((original (el-buffer-visited-text buffer)))
    (if (or raw (el-byte-string-p original))
        ;; A binary buffer can contain a generated listing even when
        ;; save-buffer-coding-system requests text output.
        (or (editor-variable "write-contents-functions")
            (editor-variable "write-file-functions")
            (editor-variable "buffer-file-format"))
        ;; An extracted member can be ordinary text. Its local writer
        ;; owns a synthetic file name with no corresponding disk read.
        (and (null original) (el-buffer-file buffer)
             (el-local-p (el-intern "write-file-functions"))
             (editor-variable "write-file-functions")))))

(defun editor-save-current (buffer path storage name handler)
  (let* ((file (el-buffer-file buffer))
         (same (equal file path))
         (other (unless same (editor-visiting-path storage)))
         (previous (and (or same (eq other buffer)) (el-buffer-visited-text buffer))))
    (when (and other (not (eq other buffer)))
      (editor-file-error path "Another buffer is visiting this file"))
    (when (or name (null previous) (el-buffer-modified buffer))
      (el-run-hook (el-intern "before-save-hook") nil)
      (el-set-buffer buffer)
      (let* ((recent (and (el-buffer-auto-save-tick buffer)
                          (editor-variable "buffer-auto-save-file-name")))
             (true (editor-visit-truename path))
             (literal (editor-variable "find-file-literally"))
             (coding (editor-file-coding))
             (raw (eq (el-coding-category (el-coding coding)) (el-intern "coding-category-raw-text")))
             (handled (and handler same (not name) (not literal)
                           (editor-file-handler path (el-intern "insert-file-contents"))))
             (text (cond ((and (not literal) (editor-save-needs-writer-p buffer raw))
                          (el-error "Use Lisp save-buffer for this buffer's custom writer"))
                         (handled (editor-save-via-handler buffer path true previous))
                         ((or literal raw) (editor-encode-output (el-buffer-string) coding))
                         (t (editor-export-text)))))
        (unless handled (editor-write-file storage text previous))
        ;; Commit the new file identity only after a successful close.
        (unless same
          (setf (el-buffer-file buffer) path)
          (editor-set "default-directory" (editor-directory path)))
        (when text (editor-record-visit storage true text))
        (unless handled (editor-set "last-coding-system-used" (editor-file-coding)))
        ;; Like set-visited-file-name, let rename-buffer update the
        ;; other buffers that shared the old or new basename.
        (unless same
          (let ((base (editor-basename path)))
            (unless (el-string-equal base (el-buffer-name buffer))
              (el-funcall (el-intern "rename-buffer") base t)
              (el-set-buffer buffer))))
        (when (and recent (not (equal file recent))
                   (eq recent (editor-variable "buffer-auto-save-file-name")))
          (el-funcall (el-intern "delete-auto-save-file-if-necessary") t))
        (when (and (not same) (editor-variable "buffer-auto-save-file-name"))
          (el-funcall (el-intern "auto-save-mode") 1))
        (el-run-hook (el-intern "after-save-hook") nil)))
    path))

(def-el "get-file-buffer" (filename)
  (let* ((path (editor-expand-file-name filename))
         (op (el-intern "get-file-buffer"))
         (handler (editor-file-handler path op)))
    (if handler
        (let ((buffer (el-funcall handler op path)))
          (when (el-buffer-p buffer) buffer))
        (editor-visiting (editor-filename-string path)))))
(def-el "get-truename-buffer" (filename)
  ;; files.el supplies the abbreviated truename. Comparing it does not
  ;; invoke filename handlers or perform another filesystem operation.
  (loop for buf in *el-buffers*
        for true = (gethash (el-intern "buffer-file-truename") (el-buffer-locals buf))
        when (and (el-string-p true) (el-string-equal true filename)) return buf))

(defun editor-existing-visit (file path)
  ;; files.el asks the handler for the exact match first. A quoted
  ;; visit can also match by file number if the file still exists.
  (or (el-funcall (el-intern "get-file-buffer") file)
      (and (or (editor-variable "find-file-existing-other-name")
               (editor-variable "find-file-visit-truename"))
           (let* ((other (if (editor-private-path-p path)
                             ;; Catalog entries have no links. Probing their
                             ;; attributes would fetch the source before reading it.
                             (editor-visiting (el-funcall (el-intern "file-name-quote") path t))
                             (el-funcall (el-intern "find-buffer-visiting") file)))
                  (name (and other (el-buffer-file other))))
             (and name (el-funcall (el-intern "file-exists-p") name) other)))))

(defun editor-visit-wildcards (file)
  ;; files.el visits an unmatched pattern as one literal name. Keep the
  ;; expansion error handler outside the visits so file errors propagate.
  (let ((files (el-handle (lambda () (el-funcall (el-intern "file-expand-wildcards") file t))
                          nil (list (el-intern "error"))
                          (lambda (err) (declare (ignore err)) (list file))))
        (visit (el-intern "find-file-noselect")))
    (el-bind-variables (list (el-intern "find-file-wildcards")) '(nil)
      (lambda () (if files (el-map 'list visit files) (el-funcall visit file))) nil)))

(defun editor-visit-via-files-el (file path nowarn rawfile)
  ;; Let insert-file-contents dispatch to the file name handler before
  ;; decoding. For literal visits files.el inhibits format conversions.
  (let* ((true (editor-visit-truename file))
         (number (nth-value 1 (editor-visited-date path t)))
         (original (and (not rawfile) (editor-file-handler file (el-intern "write-region"))
                        (editor-handler-file-bytes path)))
         (buffer (el-funcall (el-intern "create-file-buffer") file)))
    (handler-case
        (progn
          (when original (setf (el-buffer-visited-text buffer) original))
          (el-funcall (el-intern "find-file-noselect-1") buffer file nowarn rawfile true number)
          (when (editor-private-path-p path)
            (el-with-thread-buffer (buffer) (editor-set "buffer-read-only" t)))
          (el-live-buffer buffer))
      (error (c) (when (el-buffer-name buffer) (el-kill-buffer buffer)) (error c)))))

(defun editor-enable-file-visits ()
  ;; Install the host visit operation after files.el. Both Lisp callers
  ;; and the display use GNU find-file for buffer selection. The host
  ;; retains the original contents and coding for save conflict checks.
  (let ((gnu-visit (el-function (el-intern "find-file-noselect"))))
    (def-el "find-file-noselect" (filename &optional nowarn rawfile wildcards)
      (let ((file (editor-expand-file-name filename)))
        (cond ((el-funcall (el-intern "file-directory-p") file)
               (let ((name (if (editor-variable "find-file-visit-truename")
                               (el-funcall (el-intern "file-truename") file) file)))
                 (or (and (editor-variable "find-file-run-dired")
                          (el-run-hook (el-intern "find-directory-functions")
                                       (list (el-funcall (el-intern "abbreviate-file-name") name)) :success))
                     (el-error "~A is a directory" file))))
              ((and wildcards (editor-variable "find-file-wildcards")
                    (not (el-funcall (el-intern "file-name-quoted-p") file))
                    (el-string-match "[[*?]" file nil nil nil))
               (editor-visit-wildcards file))
              (t
               (multiple-value-bind (name path handler) (editor-visit-path file t)
                 (let ((buffer (editor-existing-visit name path)))
                   (cond (buffer
                          ;; Let files.el ask before changing representation,
                          ;; including whether to save or discard pending edits.
                          (if (let ((*el-locals* (el-buffer-locals buffer)))
                                (eq (null rawfile) (null (editor-variable "find-file-literally"))))
                              buffer
                              (el-funcall gnu-visit name nowarn rawfile)))
                         ((or rawfile handler) (editor-visit-via-files-el name path nowarn rawfile))
                         (t (multiple-value-bind (source codes selected) (editor-read-buffer-file path t)
                              (editor-file-buffer name path source nil codes selected))))))))))))

(def-el "save-buffer" (&optional arg)
  (declare (ignore arg))
  (when (or (el-buffer-file *el-buffer*) (el-buffer-modified *el-buffer*))
    (editor-save))
  nil)
(def-el "write-file" (filename &optional confirm)
  (declare (ignore confirm))
  (editor-save filename)
  nil)
