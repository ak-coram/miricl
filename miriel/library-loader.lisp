;;;; Load compiled libraries and user source with the same Emacs load state.
(in-package #:miriel)

;; As in GNU fns.c, the core feature precedes any library loads and the
;; variable can be shadowed lexically without changing REQUIRE's state.
(let ((features (el-intern "features")))
  (unless (el-toplevel-boundp features)
    (el-set features (list (el-intern "emacs")))))
(el-defvar (el-intern "load-file-name") nil)
(el-defvar (el-intern "load-in-progress") nil)
(el-defvar (el-intern "force-load-messages") nil)
(el-defvar (el-intern "current-load-list") nil)
(el-defvar (el-intern "load-history") nil)
(el-defvar (el-intern "coding-system-for-read") nil)
(el-defvar (el-intern "debug-on-error") nil)
(el-defvar (el-intern "debugger") (el-intern "debug"))
(el-defvar (el-intern "load-path") (list "." "/miriel" "/miriel/upstream/lisp/emacs-lisp"))
;; The source loader does not interpret .elc bytecode.
(el-defvar (el-intern "load-suffixes") (list ".el"))
(el-defvar (el-intern "load-file-rep-suffixes") (list ""))

(def-el "miriel-build-target" ()
  "Return the build selection, independent of the host running this image."
  (flet ((guest-key (key)
           (el-intern (concatenate 'string ":" (string-downcase (symbol-name key))))))
    (let ((target (miricl:build-target)))
      (if (consp target) (mapcar #'guest-key target) (guest-key target)))))

(defun el-decode-load-source (bytes coding)
  ;; Decode before looking for the dialect cookie or reading the first
  ;; symbol. Keep exceptional Emacs character positions in decoded units.
  (multiple-value-bind (text used) (el-convert-string bytes coding nil t)
    (el-set (el-intern "last-coding-system-used") used)
    (multiple-value-bind (source codes) (el-reader-source text)
      (values source (cdr codes)))))

(defun el-source-text (file &optional loading)
  (with-open-file (stream file :direction :input :if-does-not-exist nil
                          :element-type (if loading '(unsigned-byte 8) 'character))
    (when stream
      (if loading
          (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
            (unless (= (read-sequence bytes stream) (length bytes))
              (el-signal "file-error" (list "Incomplete file read" file)))
            (el-decode-load-source bytes (or (el-value (el-intern "coding-system-for-read"))
                                             (el-intern "utf-8-auto"))))
          (with-output-to-string (out)
            (loop for ch = (read-char stream nil) while ch do (write-char ch out)))))))

;; A submission can have the same source name as a packaged library.
;; Only the actual LOAD frame can supply native replacements, once.
(defvar *el-cl-load-frame* nil)

(defun el-provide (feature &optional subfeatures)
  (el-check-symbol feature)
  (el-list-length subfeatures)
  (when (and *el-cl-load-frame* (eq *el-loading* *el-cl-load-frame*)
             (equal (car *el-loading*) (cdr (assoc feature *el-cl-library-files*))))
    (setq *el-cl-load-frame* nil)
    (el-install-cl-bodies feature (car *el-loading*)))
  (when *el-undo-load*
    (push (cons :features (el-value (el-intern "features"))) (car *el-undo-load*)))
  (when *el-loading* (el-note-load (cons (el-intern "provide") feature)))
  (unless (el-feature-p feature)
    (let ((sym (el-intern "features"))) (el-set sym (cons feature (el-value sym)))))
  (when subfeatures (el-put feature (el-intern "subfeatures") subfeatures))
  (let ((hooks (el-cell (el-intern "after-load-alist"))))
    (unless (eq hooks *el-void*)
      (el-list-length hooks)
      (let ((calls (cdr (assoc feature hooks :test #'el-eq))))
        (el-list-length calls)
        (dolist (fn (copy-list calls)) (el-funcall fn)))))
  feature)

(defun el-feature-p (feature &optional subfeature)
  (let ((features (el-value (el-intern "features"))) (name (el-check-symbol feature)))
    (el-list-length features)
    ;; Ordinary successful REQUIREs need only the bare identity lookup.
    (and (or (member name features)
             (and (el-positions-enabled-p) (member name features :key #'el-remove-pos)))
         (or (not subfeature)
             (let ((subs (el-get feature (el-intern "subfeatures"))))
               (el-list-length subs) (not (null (member subfeature subs :test #'el-equal))))))))

;; In a saved application an absent private library must never resolve to
;; the user's filesystem, even if a directory with that name exists there.
(defvar *el-library-root* nil)
(defvar *el-library-files* nil)
(defvar *el-library-reader* nil)
;; In the editor a source filename is a literal filesystem key. Both
;; lookup and reading must agree, including for names containing '*'.
(defvar *el-source-file-p* #'probe-file)
(defvar *el-source-reader* #'el-source-text)
;; Standalone images keep native units or loaders by absolute
;; source path. The editor reserves an entire private source directory.
(defvar *el-native-libraries* nil)
;; A static image starts with exactly the libraries from its build. User
;; mounts and load-path overrides take effect after this bootstrap.
(defvar *el-boot-libraries* nil)
;; In a static build, emit the same top-level forms the bootstrap selects,
;; in the same macro environment. Interactive loads use the ordinary reader.
(defvar *el-library-compiler* nil)
;; Share parsed patterns with nested loads and after-load hooks. Drop
;; them when the outer native load returns or unwinds.
(defvar *el-load-regexp-programs* nil)

(defun el-private-library-p (path)
  (and *el-library-root*
       (<= (length *el-library-root*) (length path))
       (string= *el-library-root* path :end2 (length *el-library-root*))))

(defun el-file-suffixes (nosuffix must-suffix)
  (let ((types (unless nosuffix (el-value (el-intern "load-suffixes"))))
        (reps (el-value (el-intern "load-file-rep-suffixes"))))
    (dolist (items (list types reps))
      (el-list-length items)
      (dolist (suffix items)
        (unless (el-string-p suffix) (el-wrong-type "stringp" suffix))))
    (append (loop for type in types append
              (loop for rep in reps collect (el-concat type rep)))
            (when (or nosuffix (not must-suffix)) (copy-list reps)))))

(def-el "get-load-suffixes" () (el-file-suffixes nil t))

(defun el-library-candidate (path)
  ;; Return the selected path and its native code together. A mounted
  ;; source can shadow a standalone library even at the same path.
  (cond (*el-boot-libraries*
         (let ((library (gethash path *el-boot-libraries*)))
           (when library (values path library))))
        ((el-private-library-p path)
         (let ((kind (gethash path *el-library-files*)))
           (when kind
             (values path
                     ;; The source location only affects explicit reads.
                     ;; LOAD requires installed code for either kind.
                     (when (and *el-native-libraries* (member kind '(:external :embedded)))
                       (or (gethash path *el-native-libraries*)
                           (el-error "Missing native library ~A" path)))))))
        ((funcall *el-source-file-p* path) path)
        ((and (not *el-library-root*) *el-native-libraries*)
         ;; PROBE-FILE has checked wildcards and traversal above the
         ;; mount root. Resolve the same aliases for a source-free entry.
         (let ((file (translate-logical-pathname (merge-pathnames path))) (dirs nil))
           (dolist (part (cdr (pathname-directory file)))
             (cond ((equal part "."))
                   ((or (eq part :up) (equal part "..")) (pop dirs))
                   (t (push part dirs))))
           (let* ((name (namestring (make-pathname :defaults file
                                                   :directory (cons :absolute (nreverse dirs)))))
                  (library (gethash name *el-native-libraries*)))
             (when library (values name library)))))))

(defun el-load-candidate (name file lookup)
  ;; As in openp, a handler for file-exists-p supplies the readability
  ;; check even when the file has no local backing.
  (when (and lookup (el-funcall lookup name (el-intern-literal "file-exists-p")))
    (unless (el-funcall (el-intern "file-readable-p") name)
      (return-from el-load-candidate nil))
    ;; A newly resolved name is independent of any inhibition of 'load
    ;; on the original name.
    (let ((handler (el-funcall lookup name (if (equal name file) (el-intern "load") t))))
      (when handler
        (return-from el-load-candidate (values name nil handler)))))
  (el-library-candidate name))

(defun el-locate-library (file nosuffix must-suffix lookup)
  (setq file (el-string file))
  (let ((suffixes (el-file-suffixes nosuffix must-suffix))
        (dirs (if (and (plusp (length file)) (char= (char file 0) #\/))
                  '(nil) (el-value (el-intern "load-path")))))
    (el-list-length dirs)
    (dolist (dir dirs)
      (when dir
        (unless (el-string-p dir) (el-wrong-type "stringp" dir))
        (setq dir (el-string dir)))
      (let ((path (if (or (not dir) (equal dir ".")) file
                      (concatenate 'string (string-right-trim "/" dir) "/" file))))
        (dolist (suffix suffixes)
          (multiple-value-bind (candidate library handler)
              (el-load-candidate (concatenate 'string path (el-string suffix)) file lookup)
            (when candidate
              (return-from el-locate-library (values candidate library handler)))))))))

(defun el-read-library (path &optional loading)
  ;; The optional second value preserves Emacs codes outside Unicode.
  (when path
    (if (and *el-library-reader* (el-private-library-p path)
             (eq (gethash path *el-library-files*) :external))
        (funcall *el-library-reader* path)
        ;; Packaged sources already have a fixed encoding. File visits
        ;; and metadata queries also need the original text and offsets.
        (funcall *el-source-reader* path
                 (and loading (not *el-compiling-library*) (not (el-private-library-p path)))))))

;; With buffers, use the parser in shorthands.el and files.el. Standalone
;; miriel has neither. Read just the literal shorthand list there, never
;; evaluating other file-local settings.
(defvar *el-shorthands-reader* nil)

(defun el-standalone-shorthands (source marker)
  (let* ((begin (1+ (or (position #\Newline source :end marker :from-end t) -1)))
         (prefix (subseq source begin marker))
         (end (position #\Newline source :start marker))
         (space '(#\Space #\Tab #\Return))
         (suffix (string-trim space (subseq source (+ marker (length "Local Variables:")) end)))
         (data (make-string-output-stream)))
    ;; Strip the same comment delimiters from every line before reading
    ;; values. A single alist can span several lines.
    (loop while end for start = (1+ end) do
      (setq end (position #\Newline source :start start))
      (let* ((line (string-right-trim space (subseq source start end)))
             (last (- (length line) (length suffix))))
        (unless (and (<= (length prefix) last)
                     (string= prefix line :end2 (length prefix))
                     (string= suffix line :start2 last))
          (el-error "Invalid Local Variables delimiters in ~S" line))
        (let ((body (subseq line (length prefix) last)))
          (when (string-equal "End:" (string-trim space body)) (return))
          (write-line body data)))
      finally (return-from el-standalone-shorthands nil))
    (let ((text (get-output-stream-string data)) (pos 0) result)
      (loop while (< pos (length text))
            for newline = (position #\Newline text :start pos)
            for colon = (position #\: text :start pos :end newline)
            do (unless colon (el-error "Malformed local variable ~S" (subseq text pos newline)))
               (multiple-value-bind (value next eof) (read-elisp text (1+ colon))
                 (when eof (el-end-of-input next))
                 (when (equal "read-symbol-shorthands" (string-trim space (subseq text pos colon)))
                   (el-list-length value)
                   (setq result (stable-sort value #'> :key (lambda (pair)
                     (if (and (consp pair) (el-string-p (car pair))) (length (car pair)) 0)))))
                 (setq pos (1+ (or (position #\Newline text :start next) (length text))))))
      result)))

(defun el-file-shorthands (source)
  ;; The Emacs "Specifying File Variables" syntax restricts the footer
  ;; to the last page and the final 3000 characters. Avoid creating a
  ;; temporary buffer for files with no shorthands.
  (let ((start (max 0 (- (length source) 3000))))
    (when (search "read-symbol-shorthands" source :start2 start)
      (let* ((page (position #\Page source :start start :from-end t))
             (marker (search "Local Variables:" source :start2 (or page start) :test #'char-equal)))
        (when marker
          (let ((key (el-intern "read-symbol-shorthands")) (*el-source-ranges* nil))
            (progv (list key) (list (el-binding-value key nil))
              (if *el-shorthands-reader*
                  (funcall *el-shorthands-reader* source)
                  (el-standalone-shorthands source marker)))))))))

(defun el-call-with-file-shorthands (source thunk)
  ;; Always bind, including for a nested load with no shorthands.
  (let ((key (el-intern "read-symbol-shorthands")))
    (progv (list key) (list (el-binding-value key (el-file-shorthands source)))
      (funcall thunk))))

;; GNU Emacs 31.1 counts active files (lread.c) and requested features
;; (fns.c) independently. A library may re-enter successfully after an
;; intervening provide, but a fifth active occurrence signals a cycle.
(defvar *el-requiring* nil)

(defun el-library-unit (library)
  ;; A native loader links the selected file on demand. No Lisp source is
  ;; read here. Keep this separate so the image audit can check every
  ;; initializer without executing the guest's top-level forms.
  (if (functionp library) (funcall library) library))

(defun el-initialize-library (path library)
  (destructuring-bind (lexical shorthands . entries) (el-library-unit library)
    ;; Entries already contain native code. An interactive hook evaluating
    ;; new forms during PROVIDE still needs the caller's evaluation mode.
    (let ((*el-lexical* lexical)
          (*el-source-file* path) (*el-current-range* nil)
          (*el-local-specials* nil) (*el-eval-bindings* nil)
          (binding (el-intern "lexical-binding"))
          (names (el-intern "read-symbol-shorthands")))
      (progv (list names binding)
          (list (el-binding-value names shorthands) (el-binding-value binding lexical))
        (mapc #'funcall entries)))))

(defun el-evaluate-library (file source &optional include (key file))
  (if *el-library-compiler*
      (funcall *el-library-compiler* key file source include)
      (eval-source source :file file :mode *el-evaluation-mode* :include include)))

(defun el-load (file &optional missing-ok nomessage nosuffix must-suffix)
  (unless (el-string-p file) (el-wrong-type "stringp" file))
  (multiple-value-bind (path library handler)
      (let* ((find (el-intern "find-file-name-handler"))
             (lookup (and (el-fboundp find) find))
             (op (el-intern "load"))
             (direct (and lookup (el-funcall lookup file op))))
        (when direct
          (return-from el-load (el-funcall direct op file missing-ok nomessage nosuffix must-suffix)))
        (el-locate-library file nosuffix must-suffix lookup))
    (when handler
      (return-from el-load (el-funcall handler (el-intern "load") path missing-ok nomessage t)))
    (let* ((*el-load-regexp-programs*
             (or *el-load-regexp-programs* (and library (make-hash-table :test 'equal))))
           (*el-source-codes* nil)
           (source (unless library
                     (multiple-value-bind (text codes) (el-read-library path t)
                       (when codes (setq *el-source-codes* (cons text codes)))
                       text)))
           (source-el (and source (>= (length path) 3)
                           (string= ".el" path :start2 (- (length path) 3))))
           (announce (or (not nomessage) (el-value (el-intern "force-load-messages")))))
      (unless (or library source)
        (if missing-ok (return-from el-load nil) (el-signal "file-missing" (list "Cannot open load file" file))))
      (when (> (count path *el-loading* :test #'equal) 3)
        (el-error "Recursive load of ~A" path))
      (let ((*el-loading* (cons path *el-loading*))
            (*el-cl-load-frame* nil)
            (unescaped (el-intern "lread--unescaped-character-literals")))
        ;; A message handler can load more files. Apply the recursion
        ;; guard before calling it, but reserve native installation for
        ;; the file's own initializer.
        (when announce
          (progv (list (el-intern "load-in-progress") (el-intern "current-load-list"))
                 (list (or (not library) (el-value (el-intern "load-in-progress"))) nil)
            (el-funcall (el-intern "message")
                        (if source-el "Loading %s (source)..." "Loading %s...")
                        (if source path file))))
        (when (and (el-private-library-p path) (rassoc path *el-cl-library-files* :test #'equal))
          (setq *el-cl-load-frame* *el-loading*))
        (progv (list (el-intern "load-file-name") (el-intern "load-in-progress")
                     (el-intern "current-load-list") unescaped)
               (list path t (list path) (el-binding-value unescaped nil))
          ;; Like lread.c, report deprecated literals once per file even
          ;; if loading aborts. The formatter is defined by byte-run.el.
          (unwind-protect
               (if library
                   (el-initialize-library path library)
                   (el-call-with-file-shorthands source
                     (lambda () (el-evaluate-library path source))))
            (when (el-cell unescaped)
              (let* ((fn (el-intern "byte-run--unescaped-character-literals-warning"))
                     (warning (and (el-symbol-function fn) (el-funcall fn))))
                (when warning (el-funcall (el-intern "message") "Loading `%s': %s" file warning)))))
          (let ((history (el-intern "load-history")))
            (el-list-length (el-value history))
            (el-list-length (el-value (el-intern "current-load-list")))
            (el-set history
                    (cons (reverse (el-value (el-intern "current-load-list")))
                          (remove path (el-value history) :key #'car :test #'equal))))))
      (when (el-symbol-function (el-intern "do-after-load-evaluation"))
        (el-funcall (el-intern "do-after-load-evaluation") path))
      (when (and (null (el-cell (el-intern "noninteractive")))
                 (if source announce (or (not nomessage) (el-value (el-intern "force-load-messages")))))
        (el-funcall (el-intern "message")
                    (if source-el "Loading %s (source)...done" "Loading %s...done")
                    (if source path file)))
      t)))

(defun el-undo-load ()
  ;; A completed nested require keeps its own definitions, including
  ;; hooks used by subsequent libraries. Undo only this load's entries
  ;; in reverse order, restoring features as of each provide.
  (dolist (entry (car *el-undo-load*))
    (if (eq (car entry) :features)
        (el-set (el-intern "features") (cdr entry))
        (destructuring-bind (sym fn doc args) entry
          ;; A plain fset in the library can change the alias chain.
          ;; Check it again before restoring the previous binding.
          (if (second args)
              (el-store-function sym fn nil doc (first args))
              (el-store-function sym fn nil doc))))))

(defun el-transactional-load (file verify &optional missing-ok must-suffix)
  (let ((*el-undo-load* (list nil)) (success nil))
    (unwind-protect
         (when (el-load file missing-ok t nil must-suffix)
           (funcall verify)
           (setf success t))
      (unless success (el-undo-load)))))

(defun el-require (feature &optional filename noerror)
  (el-check-symbol feature)
  (when *el-loading* (el-note-load (cons (el-intern "require") feature)))
  (when (el-feature-p feature) (return-from el-require feature))
  (let ((name (el-symbol-name (el-remove-pos feature)))
        (*el-requiring* (cons feature *el-requiring*)))
    (when (> (count feature (cdr *el-requiring*) :test #'el-eq) 3)
      (el-error "Recursive require for feature ~A" name))
    (when (el-transactional-load
           (or filename name)
           (lambda ()
             (unless (el-feature-p feature)
               (el-error "Loading ~A failed to provide feature ~A" filename name)))
           noerror (not filename))
      feature)))

(defun el-autoload-p (x)
  (and (consp x) (el-eq (car x) (el-intern "autoload"))))

(defun el-load-autoload (name definition)
  (el-list-length definition)
  (el-transactional-load
   (second definition)
   (lambda ()
     (when (el-autoload-p (el-indirect name))
       (el-error "Autoloading ~A failed to define ~A" (second definition) (el-symbol-name name))))))

(def-el "autoload-do-load" (autoload &optional name macro-only)
  (cond ((not (el-autoload-p autoload)) autoload)
        ((and (eq macro-only (el-intern "macro")) (not (el-macro-autoload-p autoload))) autoload)
        (t
         (el-list-length autoload)
         (let ((optional (and macro-only (not (el-macro-autoload-p autoload)))))
           (if (or optional (null name))
               (progn (el-transactional-load (second autoload) #'values optional) nil)
               (progn (el-load-autoload (el-check-symbol name) autoload)
                      (el-indirect name)))))))

(def-el "autoload" (function filename &optional docstring interactive type)
  (let ((fn (el-symbol-function function)))
    (when (or (null fn) (el-autoload-p fn))
      (el-fset function (list (el-intern "autoload") filename docstring interactive type)
               (when (el-string-p docstring) docstring)))))

(defun el-run-hook (hook args &optional stop (wrap-function nil wrapped-p))
  (labels ((invoke (fn)
             (let ((result (if wrapped-p
                               (apply #'el-funcall wrap-function fn args)
                               (apply #'el-funcall fn args))))
               (when (or (and (eq stop :failure) (null result))
                         (and (eq stop :success) result))
                 (return-from el-run-hook result))))
           (run (fns local)
             (cond ((or (null fns) (eq fns *el-void*)) nil)
                   ;; A wrapper may inspect a symbol without calling it.
                   ((or (atom fns) (el-function-p fns)) (invoke fns))
                   (t
                    (el-list-length fns)
                    ;; Copy the spine before invoking arbitrary functions. A
                    ;; callback may change the list or select another buffer.
                    (dolist (fn (copy-list fns))
                      (if (eq fn t)
                          (when local (run (let ((*el-locals* nil)) (el-cell hook)) nil))
                          (invoke fn)))))))
    (run (el-cell hook) (el-local-p (el-variable-target hook))))
  (eq stop :failure))

(def-el "run-hooks" (&rest hooks) (dolist (hook hooks) (el-run-hook hook nil)))
(def-el "run-hook-with-args" (hook &rest args) (el-run-hook hook args))
(def-el "run-hook-with-args-until-failure" (hook &rest args) (el-run-hook hook args :failure))
(def-el "run-hook-with-args-until-success" (hook &rest args) (el-run-hook hook args :success))
(def-el "run-hook-wrapped" (hook wrap-function &rest args)
  "Call WRAP-FUNCTION with each HOOK function and ARGS until it returns non-nil."
  (el-run-hook hook args :success wrap-function))

(el-primitives
 ("load" (file &optional missing-ok nomessage nosuffix must-suffix) el-load)
 ("require" (feature &optional filename noerror) el-require)
 ("provide" (feature &optional subfeatures) el-provide)
 ("featurep" (feature &optional subfeature) el-feature-p)
 ("autoloadp" (object) el-autoload-p))

(defun el-library-section (file names include)
  ;; Different bootstrap phases can select different definitions from
  ;; one file. Keep these separate from whole libraries found by LOAD.
  (let* ((key (cons file names))
         (library (and (not *el-library-root*) *el-native-libraries*
                       (gethash key *el-native-libraries*))))
    (cond (library (el-initialize-library file library))
          (*el-boot-libraries* (el-error "Missing native library section ~A in ~A" names file))
          (t (let ((*el-source-codes* nil))
               (multiple-value-bind (source codes) (el-read-library file)
                 (unless source (el-error "Missing library ~A" file))
                 (when codes (setq *el-source-codes* (cons source codes)))
                 (el-evaluate-library file source include key)))))
    library))

(defun el-library-definitions (file names &optional extra-kinds)
  ;; Select complete forms from mixed editor/language files by definition
  ;; name. Preserve source positions, docstrings, order and the file dialect.
  (let ((remaining (mapcar #'el-intern names))
        (kinds (mapcar #'el-intern (append extra-kinds
                                           '("defun" "defvar" "defconst" "defsubst" "defmacro"
                                             "defalias" "cl--defalias" "define-error")))))
    (flet ((include (form)
             (unless remaining (return-from el-library-definitions nil))
             (when (and (consp form) (member (car form) kinds))
               (let ((sym (if (consp (second form)) (second (second form)) (second form))))
                 (when (member sym remaining)
                   (setf remaining (remove sym remaining)) t)))))
      (unless (or (el-library-section file names #'include) (not remaining))
        (el-error "Missing definitions in ~A: ~A" file (print-elisp remaining))))))

(defun el-bootstrap-libraries ()
  (el-library-definitions
   "/miriel/upstream/lisp/subr.el"
   '("when" "unless" "static-if" "static-when" "static-unless" "xor" "dolist" "dotimes"
     "ignore-errors" "ignore-error" "ignore" "always" "apply-partially" "gensym" "with-mutex"
     "error" "user-error" "define-error" "error-type-p" "error--p" "error-type"
     "error-has-type-p" "error-slot-value" "last" "butlast" "nbutlast" "delete-dups"
     "add-to-list" "number-sequence" "string-to-list" "string-to-vector"
     "string-prefix-p" "string-suffix-p" "string-equal-ignore-case"
     "zerop" "plusp" "minusp" "oddp" "evenp" "fixnump" "bignump" "lsh"
     "caar" "cadr" "cdar" "cddr" "caaar" "caadr" "cadar" "caddr" "cdaar" "cdadr" "cddar" "cdddr"
     "caaaar" "caaadr" "caadar" "caaddr" "cadaar" "cadadr" "caddar" "cadddr"
     "cdaaar" "cdaadr" "cdadar" "cdaddr" "cddaar" "cddadr" "cdddar" "cddddr"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-lib.el"
   '("cl--defalias" "cl-values" "cl-values-list" "cl-multiple-value-list"
     "cl-multiple-value-apply" "cl-multiple-value-call" "cl-nth-value"
     "cl-incf" "cl-decf" "cl-plusp" "cl-minusp" "cl-evenp" "cl-oddp"
     "cl-copy-seq" "cl-svref" "cl-first" "cl-second" "cl-rest" "cl-third" "cl-fourth"
     "cl-fifth" "cl-sixth" "cl-seventh" "cl-eighth" "cl-ninth" "cl-tenth"
     "cl-caaar" "cl-caadr" "cl-cadar" "cl-caddr" "cl-cdaar" "cl-cdadr" "cl-cddar" "cl-cdddr"
     "cl-caaaar" "cl-caaadr" "cl-caadar" "cl-caaddr" "cl-cadaar" "cl-cadadr" "cl-caddar" "cl-cadddr"
     "cl-cdaaar" "cl-cdaadr" "cl-cdadar" "cl-cdaddr" "cl-cddaar" "cl-cddadr" "cl-cdddar" "cl-cddddr"
     "cl--block-throw" "cl--block-wrapper" "cl-digit-char-table" "cl-digit-char-p"
     "cl-list*" "cl-adjoin" "cl-subst" "cl--do-subst" "cl-acons" "cl-pairlis" "cl-constantly")))

(defun el-bootstrap-extensions ()
  ;; The generalized-place macros in boot.el are available at this stage.
  (el-library-definitions
   "/miriel/upstream/lisp/subr.el"
   '("subr-primitive-p" "primitive-function-p"
     "ensure-list" "handler-bind" "alist-get" "take-while" "drop-while" "drop" "copy-tree"
     "string-match-p" "split-string-default-separators" "split-string" "string-split"
     "string-replace" "string-trim-left" "string-trim-right" "string-trim" "string-lines"
     "assoc-default" "assoc-delete-all" "assq-delete-all" "rassq-delete-all" "member-ignore-case"
     "define-symbol-prop" "plistp" "process-lines" "process-lines-ignore-status"
     "start-process" "process-live-p" "process-get" "process-put"))
  ;; WASI compiles cl-mapcar eagerly. Its two-list loop needs push and pop
  ;; from boot.el before cl-seq uses it to expand generalized places.
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-lib.el"
   '("cl-mapcar" "cl-copy-list" "cl-ldiff" "cl--proclaims-deferred" "cl-proclaim" "cl-declaim"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/macroexp.el"
   '("macroexpand-all-environment" "macroexp-compiling-p" "macroexp-parse-body" "macroexp--fgrep"
     "macroexp-progn" "macroexp-unprogn" "macroexp-let*" "macroexp-if" "macroexp-let2"
     "macroexp--const-symbol-p" "macroexp-const-p" "macroexp-copyable-p" "macroexp-quote"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-extra.el"
   '("cl-coerce" "cl-equalp" "cl--mapcar-many" "cl-map" "cl-maplist" "cl-mapc" "cl-mapl"
     "cl-mapcan" "cl-mapcon" "cl-some" "cl-every" "cl-notany" "cl-notevery" "cl-gcd"
     "cl-lcm" "cl-isqrt" "cl-floor" "cl-ceiling" "cl-truncate" "cl-round" "cl-mod" "cl-rem"
     "cl-signum" "cl-concatenate" "cl-revappend" "cl-nreconc" "cl-list-length" "cl-tailp"
     "cl-get" "cl-getf" "cl--set-getf" "cl--do-remf" "cl-remprop"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-macs.el"
   '("cl--pop2" "cl--simple-funcs" "cl--safe-funcs" "cl--simple-expr-p" "cl--simple-exprs-p"
     "cl--safe-expr-p" "cl--const-expr-p" "cl--expr-contains" "cl-case" "cl-ecase" "cl-block"
     "cl-return" "cl-return-from" "cl--loop-set-iterator-function" "cl-loop" "cl--push-clause-loop-body"
     "cl--loop-args" "cl--loop-accum-var" "cl--loop-accum-vars" "cl--loop-bindings" "cl--loop-body"
     "cl--loop-conditions" "cl--loop-finally" "cl--loop-finish-flag" "cl--loop-first-flag"
     "cl--loop-initially" "cl--loop-iterator-function" "cl--loop-name" "cl--loop-result"
     "cl--loop-result-explicit" "cl--loop-result-var" "cl--loop-steps" "cl--loop-symbol-macs"
     "cl--parse-loop-clause" "cl--unused-var-p" "cl--loop-let" "cl--loop-handle-accum"
     "cl--loop-build-ands" "cl-do" "cl-do*" "cl--expand-do-loop" "cl-dolist" "cl-dotimes"
     "cl-assert" "cl-with-gensyms" "cl--gensym-counter" "cl-gensym" "cl-progv" "cl-the"
     "cl--find-class")))

(defun el-bootstrap-eieio-slots (file)
  ;; The class descriptor is inside a PROGN with two CL-DECLAIMs.
  ;; Miriel runs EVAL-WHEN-COMPILE during load. Confine both the editor's
  ;; compiler settings and the standalone library's deferred declarations.
  (let ((controls (mapcar #'el-intern '("cl--optimize-safety" "byte-compile-delete-errors"
                                        "cl--proclaim-history" "cl--proclaims-deferred"))))
    (progv controls (mapcar #'el-cell controls)
      (el-library-section file '("eieio--class")
        (lambda (form)
          (and (el-guest-form-p form "progn")
               (some (lambda (part)
                       (and (el-guest-form-p part "cl-defstruct")
                            (el-guest-form-p (second part) "eieio--class")))
                     (cdr form)))))))
  (el-library-definitions
   file '("eieio--known-slot-names" "eieio--known-class-slot-names"
          "eieio--known-slot-name-p" "eieio-declare-slots"
          "eieio-error-unsupported-class-tags" "eieio--class-option-assoc"
          "eieio--eval-default-p" "eieio--unbound" "eieio--unbound-form"
          "eieio-skip-typecheck" "eieio--class-object" "eieio--object-class-tag"
          "eieio--object-class" "eieio--class-option"
          "eieio--perform-slot-validation-for-default" "eieio--perform-slot-validation"
          "eieio--slot-override" "eieio--add-new-slot" "eieio-copy-parents-into-subclass")))

(defun el-bootstrap-collections ()
  (el-library-definitions "/miriel/upstream/lisp/emacs-lisp/cl-preloaded.el"
                          '("cl-assertion-failed" "cl--assertion-failed"))
  ;; Follow pcase.el's early bootstrap fallback.  We have no Emacs
  ;; built-in class hierarchy to optimize away disjoint predicate tests.
  (el-defconst (el-intern "pcase--subtype-bitsets") (make-hash-table))
  ;; WASI has no weak references. Its terminal scopes this cache to a
  ;; submission so the table never keeps old source forms alive.
  (when (miricl:target-case (:wasi t) (t nil))
    (el-defconst (el-intern "pcase--memoize") (make-hash-table :test 'eq)))
  (let* ((file "/miriel/upstream/lisp/emacs-lisp/pcase.el")
         (omit (mapcar #'el-intern '("pcase--edebug-match-pat-args" "pcase--make-docstring"
                                      "pcase--find-macro-def-regexp" "pcase--subtype-bitsets")))
         (forms (mapcar #'el-intern '("defconst" "defvar" "defmacro" "defun" "defsubst"
                                       "pcase-defmacro" "provide"))))
    (when (miricl:target-case (:wasi t) (t nil)) (push (el-intern "pcase--memoize") omit))
    (el-library-section file nil
      (lambda (form)
        (and (member (first form) forms) (not (member (second form) omit))))))
  (el-require (el-intern "seq"))
  ;; The standalone runtime has no obsolete alias declaration macro.
  (el-library-section "/miriel/upstream/lisp/emacs-lisp/map.el" nil
    (lambda (form)
      (not (el-guest-form-p form "define-obsolete-function-alias")))))

(defun install-host-queries ()
  (let ((node (el-intern ":node")) (browser (el-intern ":browser"))
        (wasi (el-intern ":wasi")) (unknown (el-intern ":unknown")))
    (el-register "miriel-host-kind" nil
      (lambda () (case (miricl:host-kind)
                   (:node node) (:browser browser) (:wasi wasi) (otherwise unknown)))
      "Return :node, :browser, :wasi or :unknown for the current host."))
  (el-register "miriel-node-p" nil #'miricl:node-p "Return t for a Node-compatible host.")
  (el-register "miriel-browser-p" nil #'miricl:browser-p "Return t in browser windows and workers.")
  (el-register "miriel-wasi-p" nil #'miricl:wasi-p "Return t for a WASI host.")
  (el-register "js-available-p" nil #'js:available-p "Return t when JavaScript interop is available."))

(defun el-bootstrap-runtime (&optional interop)
  (install-host-queries)
  (install-standalone-codings)
  (install-standalone-processes)
  (el-bootstrap-libraries)
  (el-load "/miriel/target.el" nil t)
  (el-load "/miriel/boot.el" nil t)
  (when interop (el-load "/miriel/interop.el" nil t))
  (el-bootstrap-extensions)
  (el-require (el-intern "cl-seq"))
  (dolist (item (el-cl-library-files "/miriel/upstream/lisp/emacs-lisp/"))
    (el-install-cl-bodies (car item) (cdr item)))
  (el-require (el-intern "cl-generic"))
  (el-bootstrap-structures)
  ;; The editor already has these from GNU cl-preloaded and cl-extra.
  (el-library-section "/miriel/upstream/lisp/emacs-lisp/cl-preloaded.el"
                      '("cl-slot-descriptor" "cl--copy-slot-descriptor" "cl--class")
    (lambda (form)
      (or (and (el-guest-form-p form "cl-defstruct")
               (or (el-guest-form-p (second form) "cl-slot-descriptor")
                   (el-guest-form-p (second form) "cl--class")))
          (and (el-guest-form-p form "defun")
               (eq (second form) (el-intern "cl--copy-slot-descriptor"))))))
  (el-library-definitions "/miriel/upstream/lisp/emacs-lisp/cl-extra.el" '("cl-find-class"))
  (el-bootstrap-eieio-slots "/miriel/upstream/lisp/emacs-lisp/eieio-core.el")
  (el-bootstrap-collections))
