;;;; Load native editor libraries and cache user files.
(in-package #:miriel)

;; Files can contain quoted functions from preloaded constants. Resolve
;; those paths against the original checkpoint, even if a user changes
;; the constant or one of its components before requesting the library.
(defvar *editor-loading-callbacks* nil)

(defun editor-callback-signature (fn)
  ;; Compare the recorded source and signature without interning names
  ;; used only to identify a function that already exists in the image.
  (let* ((info (el-lambda-info fn)) (name (getf info :name)) (args (getf info :args)))
    (el-list-length args)
    (flet ((spelling (item)
             (if (el-symbol-with-pos-p item)
                 (cons (el-symbol-name (el-remove-pos item)) (el-symbol-with-pos-pos item))
                 (el-symbol-name item))))
      (list* (getf info :file) (and name (spelling name)) (mapcar #'spelling args)))))

(defun editor-preloaded-callbacks (&optional by-path)
  ;; A macro can quote a function extracted from a preloaded constant.
  ;; Index the checkpoint before any compile-time forms change its bindings.
  ;; Each object needs just one path, including in shared and cyclic data.
  (let ((callbacks (make-hash-table :test (if by-path 'equal 'eq)))
        (seen (make-hash-table :test 'eq)) work)
    (maphash (lambda (name value)
               (let ((definition (gethash (cons :variable (el-symbol-name name)) *el-definitions*)))
                 (when (eq (getf definition :kind) :defconst)
                   (push (list value name) work))))
             *el-globals*)
    (loop while work for (value name . path) = (pop work)
          unless (or (symbolp value) (numberp value) (gethash value seen)) do
      (setf (gethash value seen) t)
      (cond ((functionp value)
             ;; A user can unintern the variable before the file is loaded.
             ;; Identify the original constant independently of the obarray.
             (let ((reference (cons (el-symbol-name name) (reverse path))))
               (if by-path (setf (gethash reference callbacks) value)
                   (setf (gethash value callbacks) reference))))
            ((consp value)
             (push (list* (car value) name :car path) work)
             (push (list* (cdr value) name :cdr path) work))
            ((or (simple-vector-p value) (el-record-object-p value))
             (loop for element across (if (vectorp value) value (el-record-components value))
                   for index from 0 do (push (list* element name index path) work)))))
    callbacks))

(defun editor-native-loader (path file callbacks)
  ;; Only REQUIRE caches features. An explicit LOAD must intern literals
  ;; against the current obarray and reconstruct fresh objects every time.
  (lambda ()
    (let ((entries (make-array 1 :adjustable t :fill-pointer 0))
          (*editor-loading-callbacks* callbacks))
      (progv '(*editor-library-entries*) (list entries)
        (load file :verbose nil :print nil))
      (destructuring-bind (actual lexical shorthands) (aref entries 0)
        (unless (equal actual path)
          (error "Expected native library ~A in ~A, found ~A" path file actual))
        (list* lexical shorthands
               (loop for i from 1 below (length entries) collect (aref entries i)))))))

;; Keep the editor's live bindings, closures and source reader out of
;; the saved object graph of a user file.
(defun editor-elw-symbol (name)
  (miricl-compiler::compiler-primitive 10 1 name))

(defun editor-elw-entry (expanded)
  ;; Preserve source closure metadata for equal, Edebug and subr-type in
  ;; cached user files. Let macros evaluate new source outside file compilation.
  (let* ((*el-file-expander*
           (lambda (form)
             (let ((*el-file-expander* nil))
               (el-macroexpand form nil t))))
         (unit (el-hir-unit nil
                 (lambda ()
                   (el-hir-at-source expanded nil (lambda () (el-lower-expanded expanded nil))))
                 nil)))
    ;; An explicit entry gives the module the same ABI as COMPILE-FILE.
    ;; Emit just once, for both this load and the file on disk.
    (multiple-value-bind (bytes pools debug)
        (miricl-compiler:emit-native-module unit :entries (list (first (miricl-compiler:hir-unit-functions unit))))
      (let ((code (map 'string #'code-char bytes)))
        (when debug (setf (svref debug 0) code))
        (miricl-compiler::native-file-entry code debug 0 (first pools))))))

(defun editor-elw-link (entry debug &optional (name 'submission))
  (multiple-value-bind (fn native)
      (miricl-compiler::compiler-primitive 17 (svref entry 1) (svref entry 2) name)
    (unless native (error "Cannot install native Elisp initializer."))
    (if debug (miricl-compiler::compiler-primitive 34 fn debug (svref entry 4)) fn)))

(defun editor-register-library-entries (entries)
  ;; A detached library links closed initializers here. They keep their
  ;; anonymous frames and run later, under the file's Elisp bindings.
  (unless (simple-vector-p entries) (error "Invalid native Elisp initializer vector."))
  (let ((check (editor-elw-symbol "%CHECK-NATIVE-INITIALIZER")))
    (loop for entry across entries do
      (let* ((miricl-debugger::*phase* :validate)
             (debug (funcall check entry)))
        (setq miricl-debugger::*phase* :link)
        (let ((fn (editor-elw-link entry debug nil)))
          (setq miricl-debugger::*phase* :initialize)
          (vector-push-extend fn (symbol-value '*editor-library-entries*)))))))

(defun editor-elw-dump (entry records seen)
  ;; Preserve shared and circular data, including text properties held in
  ;; the editor's weak table. Decline objects needing executable recipes
  ;; or live identities, before the FASL writer can invoke MAKE-LOAD-FORM.
  (let ((work (list entry)) (visited (make-hash-table :test 'eq)) properties)
    (loop while work for object = (pop work)
          unless (or (symbolp object) (integerp object) (characterp object)
                     (gethash object seen) (gethash object visited)) do
      (setf (gethash object visited) t)
      (cond ((consp object) (push (car object) work) (push (cdr object) work))
            ((el-string-p object)
             (unless (eq object (el-string-data object)) (return-from editor-elw-dump nil))
             (let ((runs (el-string-runs object)))
               (when runs
                 (push (cons object runs) properties)
                 (push runs work))))
            ((simple-vector-p object) (loop for element across object do (push element work)))
            ((or (bit-vector-p object)
                 (and (floatp object) (not (or (el-nan-p object) (el-infinite-p object))))))
            (t (return-from editor-elw-dump nil))))
    (progv (mapcar #'editor-elw-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-LOAD-VALUES"))
        (list records seen nil)
      (funcall (editor-elw-symbol "%FASL-DUMP") (cons entry properties)))))

(defun editor-elw-data-p (records &optional (start 0))
  ;; The file reader checks record shapes and edges. Restrict its general
  ;; reconstruction machinery to passive data. The numeric reader must not
  ;; see dispatch syntax, nor may an array type refer back into its array
  ;; or ask the type system to expand an arbitrary type.
  (flet ((vector-type-p (item)
           (or (equal item '(4 "T" "COMMON-LISP" 0))
               (equal item '(4 "BIT" "COMMON-LISP" 0))
               (and (= (first item) 5)
                    (equal (aref records (second item)) '(4 "UNSIGNED-BYTE" "COMMON-LISP" 0))
                    (let ((tail (aref records (third item))))
                      (and (= (first tail) 5)
                           (member (aref records (second tail)) '((1 "8") (1 "32")) :test #'equal)
                           (= (first (aref records (third tail))) 0)))))))
    (loop for i from start below (length records) for record = (aref records i) always
      (case (first record)
        ((0 2 3 4 5) t)
        (1 (every (lambda (c) (find c "0123456789.+-eEdDfF")) (second record)))
        (6 (and (= (length (second record)) 1) (vector-type-p (aref records (third record)))))))))

(defun editor-write-elw (file source path identity)
  (let ((records (make-array 32 :adjustable t :fill-pointer 0))
        (seen (make-hash-table :test 'eq)) roots)
    (flet ((emit (expanded)
             (let ((entry (editor-elw-entry expanded)))
               ;; Freeze each literal at first use, before user code is
               ;; allowed to mutate it. Never retry a failed initializer.
               (when records
                 (let ((root (ignore-errors (editor-elw-dump entry records seen))))
                   (if root (push root roots) (setq roots nil records nil seen nil))))
               (funcall (editor-elw-link entry (svref entry 3))))))
      (eval-source source :file file :mode :native
                   :include (lambda (form) (el-run-form form nil nil nil #'emit) nil)))
    (and records
         (ignore-errors
           (when (editor-elw-data-p records)
             (funcall (editor-elw-symbol "%FASL-WRITE") path (nreverse roots) records identity)
             t)))))

(defun editor-elw-restore (root)
  (let* ((data (miricl-compiler::compiler-primitive 27 root))
         (entry (car data))
         (debug (funcall (editor-elw-symbol "%CHECK-NATIVE-INITIALIZER") entry)))
    (miricl-compiler::compiler-list-length (cdr data) "Elisp string properties")
    (dolist (item (cdr data))
      (unless (and (consp item) (el-string-p (car item))
                   (plusp (miricl-compiler::compiler-list-length (cdr item) "Elisp string runs")))
        (error "Invalid Elisp string properties."))
      (let ((end (length (car item))))
        (dolist (run (cdr item))
          (unless (and (consp run) (integerp (car run)) (<= 0 (car run)) (< (car run) end)
                       (evenp (miricl-compiler::compiler-list-length (cdr run) "Elisp property list")))
            (error "Invalid Elisp string run."))
          (setq end (car run)))
        (unless (zerop end) (error "Missing first Elisp string run.")))
      (el-store-string-runs (car item) (cdr item) t))
    (editor-elw-link entry debug)))

(defun editor-read-elw (path identity)
  ;; Ordinary LOAD interleaves reconstruction and execution. Finish all
  ;; validation and linking before the caller starts the first initializer.
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (funcall (editor-elw-symbol "%FASL-READ-HEADER") stream)
    (let ((end (funcall (editor-elw-symbol "%FASL-SECTION-END") stream)))
      (unless (= end (file-length stream)) (error "Trailing Elisp cache data."))
      (destructuring-bind (roots records key)
          (miricl-compiler::read-unit-payload stream end :metadata t)
        (unless (equal key identity) (return-from editor-read-elw nil))
        (unless (editor-elw-data-p records) (error "Unsupported Elisp cache literal."))
        (let ((n (length records))
              (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal)))
          (progv (mapcar #'editor-elw-symbol '("%FASL-RECORDS" "%FASL-VALUES" "%FASL-STATES"
                                              "%FASL-READTABLE" "%FASL-DEBUG"))
              (list records (make-array n) (make-array n :initial-element 0) (copy-readtable nil) t)
            (unwind-protect (cons t (mapcar #'editor-elw-restore roots))
              (miricl-compiler::compiler-primitive 34 nil nil 0))))))))

;; The build stamps the compiler, target and editor identity into the image.
(defvar *editor-elw-abi* nil)

(defun editor-elw-identity (file source)
  ;; A macro can capture the spelling of load-file-name. Hash that exact
  ;; path and the decoded input the compiler sees, independent of mtimes.
  (flet ((digest (text) (el-hash-hex (editor-host-digest (el-intern "sha256") text))))
    (let* ((name (editor-basename file))
           (end (search ".el" name :from-end t)))
      (when (and end (member (subseq name end) '(".el" ".el.gz") :test #'equal))
        (let ((suffix (concatenate 'string (digest file) "-" (digest source) ".elw")))
          (concatenate 'string *editor-elw-abi* "/"
                       ;; Omit the decorative stem if the component would
                       ;; exceed NAME_MAX. Both hashes cover the full inputs.
                       (if (and (plusp end) (<= (+ end 1 (length suffix)) 255))
                           (concatenate 'string
                             (substitute-if-not #\_
                               (lambda (c) (and (< (char-code c) 128) (or (alphanumericp c) (char= c #\-))))
                               (subseq name 0 end)) "-")
                           "")
                       suffix))))))

(miricl:target-case
  (:node
   (defun editor-elw-attributes (path directory follow)
     ;; Never follow links within the cache. Only accept executable data
     ;; controlled by this user. Windows uses the user's directory ACL.
     (let ((info (js:from-js (editor-host-attributes path (if follow 1 0)))))
       (unless (eq info js:+null+)
         (let ((mode (el-from-js (js:property info "mode"))))
           (unless (and (= (ash mode -12) (if directory #o4 #o10))
                        (or (minusp *el-user-uid*)
                            (and (= *el-user-uid* (el-from-js (js:property info "uid")))
                                 (zerop (logand mode #o022)))))
             (error "Unsafe native Elisp cache path ~A" path)))
         t)))

   (defun editor-elw-directory (path home create)
     (unless (editor-elw-attributes path t home)
       (unless create (return-from editor-elw-directory nil))
       (let ((missing nil) (name path))
         (loop until (or (equal name "/") (editor-file-access-p name 0))
               do (push name missing) (setq name (editor-directory-file (editor-directory name))))
         (dolist (dir missing) (js:await (editor-host-mkdir dir #o700))))
       (unless (editor-elw-attributes path t home) (error "Missing cache directory ~A" path)))
     t)

   (defun editor-elw-store (home key &optional bytes)
     ;; Recheck on write, after arbitrary library initializers. The editor
     ;; save service publishes complete files and checks any replacement.
     (let* ((cache (editor-expand "elw-cache" home))
            (path (editor-expand key cache)))
       (when (and (editor-elw-directory home t bytes)
                  (editor-elw-directory cache nil bytes)
                  (editor-elw-directory (editor-directory-file (editor-directory path)) nil bytes))
         (let ((old (and (editor-elw-attributes path nil nil) (editor-read-file path nil nil t)))
               (*editor-file-modes* #o600))
           (if bytes (editor-write-file path bytes old) old))))))
  (:browser
   (defun editor-elw-store (home key &optional bytes)
     ;; Cache Storage keeps binary responses across Worker restarts. The
     ;; synthetic same-origin key is never fetched over the network.
     (let* ((store (js:await-invoke (js:global "caches") "open" "mirimacs-elw"))
            (uri (concatenate 'string (js:from-js (js:property (js:global "location") "origin"))
                              "/.mirimacs/elw-cache/"
                              (js:from-js (js:call (js:global "encodeURIComponent") home)) "/" key)))
       (if bytes
           (js:await-invoke store "put" uri (js:new (js:global "Response") (editor-host-file-value bytes)))
           (let ((hit (js:await-invoke store "match" uri)))
             (unless (js:strict-equal hit js:+undefined+)
               (editor-js-octets (js:new (js:global "Uint8Array") (js:await-invoke hit "arrayBuffer"))))))))))

;; During desktop startup this is t, or the enclosing compilation notice
;; while a file initializer loads another library.
(el-defvar (el-intern "mirimacs--compilation-progress") nil)

(defun editor-compile-user-file (file compile-file)
  (let* ((progress (el-intern "mirimacs--compilation-progress"))
         (outer (el-value progress)))
    (unless (and outer (eq *el-evaluation-mode* :native)
                 (not (or *editor-prompt* (editor-variable "noninteractive")
                          (editor-variable "inhibit-message"))))
      (return-from editor-compile-user-file (funcall compile-file)))
    (let* ((message (el-intern "message"))
           (current (el-intern "current-message"))
           (redisplay (el-intern "redisplay"))
           ;; A warning may already have replaced the enclosing notice.
           (previous (and (el-string-p outer) (el-funcall current)))
           (notice (el-funcall message "Compiling %s..." file))
           (done nil))
      (progv (list progress) (list notice)
        (unwind-protect
             (progn
               (el-funcall redisplay)
               (multiple-value-prog1 (funcall compile-file) (setq done t)))
          ;; Leave any newer message from the initializer or debugger alone.
          (when (el-equal notice (el-funcall current))
            (cond (previous
                   (progv (list (el-intern "message-log-max")) (list nil)
                     (el-funcall message "%s" previous)))
                  (done (el-funcall message "%sdone" notice))
                  (t (el-funcall message nil)))
            (el-funcall redisplay)))))))

(defun editor-load-user-library (key file source include)
  (declare (ignore key))
  (let* ((home (and *editor-elw-abi* (eq *el-evaluation-mode* :native)
                    (not (or include *el-compiling-library* *el-source-codes* (el-private-library-p file)))
                    (js:can-await-p)
                    (ignore-errors (editor-directory-file (editor-expand (editor-variable "user-emacs-directory"))))))
         (identity (and home (not (editor-private-path-p home))
                        (ignore-errors (editor-elw-identity file source)))))
    (unless identity
      (return-from editor-load-user-library
        (editor-compile-user-file file
          (lambda () (eval-source source :file file :mode *el-evaluation-mode* :include include)))))
    ;; The FASL reader and writer use a private virtual file. Do not retain
    ;; data in the VM between loads or expose partially written entries.
    (let ((temp (concatenate 'string "/.mirimacs/" (editor-temp-token) ".elw")))
      (unwind-protect
           (let ((hit (ignore-errors
                        (let ((bytes (editor-elw-store home identity)))
                          (when bytes
                            (with-open-file (out temp :direction :output :element-type '(unsigned-byte 8)
                                                 :if-exists :error)
                              (write-sequence bytes out))
                            (editor-read-elw temp identity))))))
             ;; Errors from user code must escape without a second attempt.
             (cond (hit
                    (el-initialize-library file
                      (list* (source-lexical-p source nil) (editor-variable "read-symbol-shorthands") (cdr hit))))
                   ((editor-compile-user-file file (lambda () (editor-write-elw file source temp identity)))
                    ;; This is a private compiler file. Its stream is local
                    ;; to the VM and has no user-facing buffer or modes.
                    (ignore-errors
                      (with-open-file (in temp :element-type '(unsigned-byte 8))
                        (editor-elw-store home identity (editor-read-octets in temp)))))))
        (ignore-errors (delete-file temp))))))

(in-package #:cl-user)
(values)
