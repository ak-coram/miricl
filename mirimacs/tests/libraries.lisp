;;;; Audit the compiled files in a disposable restore of each shipping image.
(in-package #:miriel)

(defun test-mirimacs-callable-p (fn)
  (let ((fn (el-indirect fn)))
    (and (test-mirimacs-native-p fn)
         (test-mirimacs-native-p (el-compiled-body fn)))))

(defun test-mirimacs-native-arguments-p (info)
  ;; A replaced interactive spec takes the user evaluation path. The
  ;; original public declaration must still select its saved closure.
  (let ((spec (second (getf info :interactive))))
    (or (null spec) (el-string-p spec)
        (and (eq spec (getf info :interactive-spec))
             (test-mirimacs-native-p (getf info :interactive-entry))))))

;; The build supplies the actual input names, including generated files.
;; Load history only records initialization, so it cannot be the inventory.
(let ((*el-allow-compilation* nil) (files 0) (initializers 0) (gaps nil))
  ;; AOT code for a later library must not intern its private names
  ;; before the first load. This is also observable through completion.
  (let ((name "erc-pcomplete-mode"))
    (assert (and (not (el-funcall (el-intern "intern-soft") name))
                 (not (el-complete name *el-standard-obarray* nil (el-intern "lambda"))))))
  (let* ((main (editor-expand "loaddefs.el" *editor-root*))
         (boot (editor-expand "ldefs-boot.el" *editor-root*)))
    (unless (and (eq (gethash main *el-library-files*) :external)
                 (gethash boot *el-native-libraries*)
                 (eq (gethash main *el-native-libraries*) (gethash boot *el-native-libraries*)))
      (push "Missing native main autoload catalog" gaps)))
  (with-open-file (in "/mirimacs/tests/libraries")
    (loop for name = (read-line in nil) while name
          for path = (editor-expand name *editor-root*)
          for loader = (gethash path *el-native-libraries*)
          for unit = (and (test-mirimacs-native-p loader) (el-library-unit loader)) do
      (incf files)
      (unless (eq (if (editor-absolute-p name) :embedded :external)
                  (gethash path *el-library-files*))
        (push (format nil "Unregistered library ~A" path) gaps))
      ;; Link the actual file through its saved loader. Even a file
      ;; with no executable forms has a header.
      (if (and (consp unit) (consp (cdr unit)))
          (loop for init in (cddr unit) for index from 1 do
            (incf initializers)
            (unless (test-mirimacs-native-p init)
              (push (format nil "Non-native initializer ~D in ~A" index path) gaps)))
          (push (format nil "Missing native library ~A" path) gaps))))
  ;; Check the embedded catalog independently of the compiler's input
  ;; list, including support files that aren't themselves themes.
  (maphash
   (lambda (path kind)
     (when (eq kind :embedded)
       (let ((unit (gethash path *el-native-libraries*)))
         (unless (and unit (eq unit (nth-value 1 (el-library-candidate path))))
           (push (format nil "Missing embedded library ~A" path) gaps)))))
   *el-library-files*)
  ;; Check the callable behind each installed function, alias and macro.
  ;; A native frame wrapper alone could still enter HIR or force a body.
  (maphash
   (lambda (name cell)
     (let ((fn (el-indirect cell)))
       (when (el-guest-form-p fn "macro") (setq fn (el-indirect (cdr fn))))
       (cond
         ((functionp fn)
          (unless (test-mirimacs-callable-p fn)
            (push (format nil "Non-native function ~A" name) gaps))
          (unless (test-mirimacs-native-arguments-p (el-lambda-info fn))
            (push (format nil "Non-native interactive arguments for ~A" name) gaps))
          ;; The editor exposes GNU method records to Help and inspection.
          (let ((generic (el-get name (el-intern "cl--generic"))))
            (when generic
              (loop for method in (el-funcall (el-intern "cl--generic-method-table") generic)
                    for index from 1
                    for body = (el-funcall (el-intern "cl--generic-method-function") method)
                    unless (test-mirimacs-callable-p body) do
                      (push (format nil "Non-native method ~D of ~A" index name) gaps)))))
         ((el-guest-form-p fn "lambda")
          (push (format nil "Uncompiled lambda in ~A" name) gaps)))))
   *el-functions*)
  (maphash
   (lambda (fn generic)
     (let ((name (el-generic-name generic)) (gf (el-generic-function generic)))
       (unless (test-mirimacs-callable-p fn)
         (push (format nil "Non-native dispatcher for ~A" name) gaps))
       (dolist (method (miricl-mop:generic-function-methods gf))
         (unless (test-mirimacs-native-p (miricl-mop:method-function method))
           (push (format nil "Non-native CLOS method for ~A" name) gaps)))
       (dolist (method (el-generic-methods generic))
         (unless (test-mirimacs-callable-p (el-method-body method))
           (push (format nil "Non-native method body for ~A" name) gaps)))
       (loop for (source . kind) in (el-generic-keys generic)
             when (and (consp source) (not (eq kind :extra))
                       (not (test-mirimacs-callable-p (cdr source))))
               do (push (format nil "Non-native context for ~A" name) gaps))))
   *el-generics*)
  (maphash
   (lambda (fn info)
     (unless (test-mirimacs-native-arguments-p info)
       (push (format nil "Non-native command arguments for ~A"
                     (or (el-subr-name fn) (getf (el-lambda-info fn) :name) (getf info :interactive)))
             gaps)))
   *editor-commands*)
  (when gaps
    (error "Native coverage failed for ~D entries~%~{~A~%~}" (length gaps) (nreverse gaps)))
  (unless (and (plusp files) (plusp initializers)) (error "Empty library inventory"))
  (format t "Restored ~D native initializers for ~D libraries~%" initializers files))

;; The detached editor has no user theme directory yet. Search only
;; the built-in directory and load its settings without changing faces.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
      (theme (el-intern "wombat")))
  (progv (list (el-intern "custom-theme-load-path")) (list (list t))
    (assert (and (not (el-funcall (el-intern "custom-theme-p") theme))
                 (member theme (el-funcall (el-intern "custom-available-themes")))
                 (el-funcall (el-intern "load-theme") theme nil t)
                 (el-feature-p (el-intern "wombat-theme"))
                 (el-get theme (el-intern "theme-settings"))
                 (not (el-funcall (el-intern "custom-theme-enabled-p") theme))))))

;; A help-echo value can be a fresh expression over live bindings.
;; Both the direct choice and its use inside a call need native entries.
(let* ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
       (flag (make-symbol "flag")) (then (copy-seq "on")) (else (copy-seq "off"))
       (choice (list (el-intern "if") flag then else)))
  (dolist (lexical '(nil t))
    (dolist (value '(nil t))
      (progv (list flag) (list (el-binding-value flag value))
        (assert (eq (if value then else) (eval-form choice lexical)))
        (assert (el-equal (if value "on!" "off!")
                          (eval-form (list (el-intern "concat") choice "!") lexical)))))))

;; GNU advice starts with a saved open closure and copies it again when
;; inserting or removing an inner function. Exercise the real copiers and
;; the lookup of a redefined callback with compilation disabled.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
      (target (make-symbol "advised")) (filter (make-symbol "filter"))
      (how (el-intern ":filter-return")) (inner (el-intern "1-")))
  (flet ((check (fn)
           (assert (test-mirimacs-callable-p fn))
           (let* ((env (el-closure-ref fn 2))
                  (factory (car (gethash (last env) *el-open-factories*))))
             (test-mirimacs-native 'open-factory factory))))
    (dolist (entry (editor-variable "advice--how-alist")) (check (second entry)))
    (unwind-protect
         (progn
           (el-store-function target (el-intern "+"))
           (el-store-function filter (el-intern "1+"))
           (el-funcall (el-intern "advice-add") target how filter)
           (check (el-function target))
           (assert (= 42 (el-funcall target 40 1)))
           (el-funcall (el-intern "advice-add") target how inner (list (cons (el-intern "depth") 1)))
           (check (el-function target))
           (assert (= 41 (el-funcall target 40 1)))
           (el-funcall (el-intern "advice-remove") target inner)
           (check (el-function target))
           (el-store-function filter inner)
           (assert (= 40 (el-funcall target 40 1)))
           (el-funcall (el-intern "advice-remove") target filter)
           (assert (= 41 (el-funcall target 40 1))))
      (dolist (name (list filter target))
        (remhash name *el-functions*)
        (remhash name *el-plists*)))))

;; Generate commands through the installed Easy Menu helper and defun
;; macro. Their bodies must run without a compiler on first use too.
(let* ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
       (callback (make-symbol "callback")) (menu nil)
       (name (make-symbol "command")) (arg (make-symbol "argument"))
       (mode (make-symbol "mode")) (object (list 42))
       (prefix (el-intern "current-prefix-arg")) (invoke (el-intern "call-interactively")))
  (unwind-protect
       (progn
         (el-store-function callback (el-intern "list"))
         (setq menu (el-funcall (el-intern "easy-menu-make-symbol") (list callback (el-quote object))))
         (assert (test-mirimacs-callable-p menu))
         (let ((result (el-funcall invoke menu)))
           (assert (eq object (car result)))
           (setf (car result) nil)
           (assert (eq object (car (el-funcall invoke menu)))))
         (el-store-function callback (el-intern "identity"))
         (assert (eq object (el-funcall invoke menu)))
         (el-store-function callback (el-intern "list"))
         (dolist (lexical '(nil t))
           (el-funcall (el-intern "eval")
                       (list (el-intern "defun") name (list arg) "Generated command."
                             (list (el-intern "interactive") "p" mode)
                             (list callback arg prefix (el-quote object) t))
                       lexical)
           (assert (test-mirimacs-callable-p name))
           (assert (equal (list mode) (editor-interactive-form name t)))
           (assert (equal "Generated command." (el-documentation name t)))
           (assert (handler-case (progn (el-funcall name) nil)
                     (elisp-error (c) (eq (el-error-symbol c) (el-intern "wrong-number-of-arguments")))))
           (dolist (n '(3 5))
             (let ((raw (list n)))
               (progv (list prefix) (list (el-binding-value prefix raw))
                 (let ((result (el-funcall invoke name)))
                   (assert (equal (list n raw object t) result))
                   (assert (eq object (third result)))))))))
    (dolist (symbol (list callback menu name))
      (when symbol
        (dolist (table (list *el-functions* *el-plists* *el-parameters* *el-documents*))
          (remhash symbol table))))))

;; Commands made before the functions they refer to are installed.
;; Exercise a literal assignment, a forward call and a nested call.
(let* ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
       (make (el-intern "easy-menu-make-symbol")) (flag (make-symbol "flag"))
       (op (make-symbol "op")) (leaf (make-symbol "leaf")) (setter (make-symbol "setter"))
       assign forward nested)
  (unwind-protect
       (progv (list flag) (list nil)
         (el-store-function op (el-intern "list"))
         (el-store-function setter (el-intern "setq"))
         (setq assign (el-funcall make (list setter flag t))
               forward (el-funcall make (list leaf t))
               nested (el-funcall make (list op (list leaf))))
         (assert (every #'test-mirimacs-callable-p (list assign forward nested)))
         (assert (and (el-funcall assign) (el-value flag)))
         (el-store-function setter (el-intern "list"))
         (el-set flag nil)
         (assert (and (equal '(nil t) (el-funcall assign)) (not (el-value flag))))
         (assert (handler-case (progn (el-funcall forward) nil)
                   (elisp-error (c) (eq (el-error-symbol c) (el-intern "void-function")))))
         (let ((calls 0))
           (el-store-function leaf (cons (el-intern "macro")
                                         (lambda (item) (list (el-intern "identity")
                                                              (if item (incf calls) 0)))))
           (assert (= 1 (el-funcall forward)))
           (assert (= 2 (el-funcall forward))))
         (el-store-function leaf (el-intern "list"))
         (assert (equal '(t) (el-funcall forward)))
         (assert (equal '(nil) (el-funcall nested)))
         ;; A load hook redirects the original alias. Only the new
         ;; definition decides whether to evaluate the nested argument.
         (let* ((*el-boot-libraries* (make-hash-table :test 'equal))
                (file "/command-autoload.el") (id (el-intern "identity"))
                (macro (el-intern "macro")) (raw (cons macro (lambda (arg) (el-quote arg)))))
           (dolist (tag (list nil macro))
             (el-store-function op setter)
             (el-store-function setter (list (el-intern "autoload") file nil nil tag))
             (setf (gethash file *el-boot-libraries*)
                   (list t nil (lambda () (el-store-function setter (if tag raw id)))))
             (flet ((redirect (path)
                      (when (equal path file) (el-store-function op (if tag id raw)))))
               (progv (mapcar #'el-intern '("load-history" "after-load-alist" "after-load-functions"))
                   (list nil nil (list #'redirect))
                 (assert (equal (if tag nil (list leaf)) (el-funcall nested)))))))
         (let (visited)
           (el-store-function op (el-intern "cons"))
           (el-store-function leaf (lambda () (setq visited t)))
           (assert (handler-case (progn (el-funcall nested) nil)
                     (elisp-error (c)
                       (eq (el-error-symbol c) (el-intern "wrong-number-of-arguments")))))
           (assert (not visited)))
         (el-store-function op (el-intern "identity"))
         (el-store-function leaf (el-intern "vector"))
         (assert (equalp #() (el-funcall nested))))
    (dolist (symbol (list op leaf setter assign forward nested))
      (when symbol
        (dolist (table (list *el-functions* *el-plists* *el-parameters* *el-documents*))
          (remhash symbol table))))))

;; No compilation during first use, including callbacks, branches that
;; remove a mapping and the command's dynamic interactive argument form.
(let* ((*el-allow-compilation* nil)
       (*el-evaluation-mode* :native)
       (feature (el-intern "radix-tree"))
       (path (editor-expand "emacs-lisp/radix-tree.el" *editor-root*))
       (unit (gethash path *el-native-libraries*)))
  (when (or (el-feature-p feature) (assoc path (editor-variable "load-history") :test #'equal))
    (error "Premature initialization of ~A" path))
  ;; A broken installation must fail explicitly. Restore the registration
  ;; and retry the same require to check that no state was committed.
  (unwind-protect
       (progn
         (remhash path *el-native-libraries*)
         (handler-case
             (progn (el-require feature) (error "Loaded ~A without its native code" path))
           (elisp-error (c)
             (unless (and (search "Missing native library" (first (el-error-data c)))
                          (search path (first (el-error-data c))))
               (error c)))))
    (setf (gethash path *el-native-libraries*) unit))
  (assert (and (not (el-feature-p feature)) (eq feature (el-require feature))))
  (dolist (name '("radix-tree-count" "radix-tree-iter-mappings" "radix-tree-iter-subtrees"
                  "radix-tree-insert" "radix-tree--insert" "radix-tree--remove"))
    (test-mirimacs-definition name "emacs-lisp/radix-tree.el"))
  (let* ((insert (el-intern "radix-tree-insert"))
         (tree (el-funcall insert nil "tea" 1))
         (both (el-funcall insert tree "ten" 2)))
    (assert (= 2 (el-funcall (el-intern "radix-tree-count") both)))
    (assert (= 1 (el-funcall (el-intern "radix-tree-count") (el-funcall insert both "tea" nil)))))
  (let* ((name (el-intern "count-words")) (fn (el-function name)))
    (progv (list (el-intern "current-prefix-arg")) '(5)
      (assert (equal '(nil nil 5) (editor-eval-interactive fn (second (editor-interactive-form fn)))))
      ;; Advice inherits the argument reader either directly from a
      ;; symbol or via EVAL in the saved closure's lexical environment.
      (dolist (target (list name fn))
        (let ((wrapper (el-funcall (el-intern "advice--make") (el-intern ":override")
                                   (el-intern "list") target nil)))
          (assert (and (test-mirimacs-callable-p wrapper) (el-funcall (el-intern "commandp") wrapper)))
          (assert (equal '(nil nil 5) (el-funcall (el-intern "call-interactively") wrapper)))))))
  ;; The initial keymaps are built before pcase and Easy Menu are loaded.
  ;; Both branches must work in the restored editor without late expansion.
  (let ((map (el-funcall (el-intern "define-keymap") (el-intern ":name") "Example"
                         (el-intern ":menu") (list "Example"))))
    (assert (el-keymapp (el-lookup-key map (vector (el-intern "menu-bar") (el-intern "example"))))))
  (let ((fn (el-intern "map-elt")))
    (assert (= 3 (el-funcall fn #(2 3) 1)))
    (assert (= 42 (el-funcall fn '((10 . 42)) 10)))
    (assert (= 17 (el-funcall fn (make-hash-table) 0 17)))
    (assert (test-mirimacs-callable-p fn)))
  (let ((labels (el-intern "emoji-labels")))
    (assert (and (not (el-feature-p labels)) (eq labels (el-require labels))
                 (hash-table-p (editor-variable "emoji--names"))))))

;; Check the CCL definitions in obsolete/pgg-parse.el and term/android-win.el.
;; The latter's conversions are executable independently of its display.
(let ((*el-evaluation-mode* :native) (*el-allow-compilation* nil))
  (flet ((program (name)
           (let* ((entry (assoc (el-intern name) *el-native-ccl-programs*))
                  (code (second entry)))
             (unless entry (error "Missing native CCL program ~A" name))
             (test-mirimacs-native name (el-native-ccl-worker code))
             (copy-seq code))))
    (let ((crc (program "pgg-parse-crc24")))
      ;; Keep the groups declared by this load out of the startup state check.
      (progv (list (el-intern "custom-current-group-alist")) '(nil)
        (el-require (el-intern "pgg-parse")))
      (test-mirimacs-definition "pgg-parse-crc24-string" "obsolete/pgg-parse.el")
      (assert (equalp crc (editor-variable "pgg-parse-crc24")))
      (assert (el-string-equal (el-funcall (el-intern "pgg-parse-crc24-string") "foo")
                               (map 'string #'code-char '(#x4f #xc2 #x55)))))
    (let* ((run (el-intern "ccl-execute-on-string"))
           (text (coerce (list #\A (code-char 0) #\λ) 'string))
           (bytes (el-funcall run (program "android-encode-jni") (make-array 9 :initial-element nil)
                              text nil t)))
      (assert (equalp bytes #(65 192 128 206 187)))
      (assert (el-string-equal text (el-funcall run (program "android-decode-jni")
                                                (make-array 9 :initial-element nil) bytes))))))

;; Load the generated indexes without consulting the source archive or
;; compiling the Custom macro. Check package headers and a versioned option.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native))
  (dolist (name '("finder-inf" "cus-load"))
    (let ((feature (el-intern name)))
      (assert (and (not (el-feature-p feature)) (eq feature (el-require feature))))))
  (test-mirimacs-definition "custom-put-if-not" "cus-load.el")
  (assert (assoc (el-intern "ansi-color") (editor-variable "package--builtins")))
  (assert (member (el-intern "5x5") (el-gethash (el-intern "games") (editor-variable "finder-keywords-hash"))))
  (assert (member (el-intern "animate")
                  (cdr (assoc "29.1" (editor-variable "custom-versions-load-alist") :test #'equal)))))

;; Calendar and Todo map EVAL over the current date format. Check the
;; installed expressions and both branches of the optional weekday.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
      (key (el-intern "calendar-date-display-form")) (date (el-intern "calendar-date-string")))
  ;; The restored editor has no user home until it connects to its host.
  (progv (mapcar #'el-intern '("user-emacs-directory" "custom-current-group-alist")) (list "/" nil)
    (el-require (el-intern "calendar")))
  (test-mirimacs-definition "calendar-date-string" "calendar/calendar.el")
  (loop for (style full short) in '(("american" "Tuesday, February 3, 2026" "February 3, 2026")
                                    ("european" "Tuesday, 3 February 2026" "3 February 2026")
                                    ("iso" "2026-02-03" "2026-02-03"))
        for forms = (editor-variable (concatenate 'string "calendar-" style "-date-display-form")) do
    (dolist (form forms)
      (when (consp form) (test-mirimacs-native style (el-saved-form form *el-eval-entries*))))
    (progv (list key) (list (el-binding-value key forms))
      (assert (equal full (el-funcall date '(2 3 2026))))
      (assert (equal short (el-funcall date '(2 3 2026) nil t))))))

;; Grep passes explicit cells to EVAL. Font Lock evaluates a face
;; expression in lexical mode with match data from the current buffer.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native))
  (progv (mapcar #'el-intern '("user-emacs-directory" "custom-current-group-alist")) (list "/" nil)
    (el-require (el-intern "grep")))
  (test-mirimacs-definition "grep-expand-template" "progmodes/grep.el")
  (progv (mapcar #'el-intern '("case-fold-search" "grep-highlight-matches")) '(nil nil)
    (assert (equal "here|files|-n -v|topic|ignore"
                   (el-funcall (el-intern "grep-expand-template") "<D>|<F>|<C>|<R>|<X>"
                               "topic" "files" "here" "ignore" '("-n" "-v")))))
  (let* ((keywords (editor-variable "grep-expand-keywords"))
         (form (cdr (assoc "<D>" keywords :test #'equal)))
         (dir (el-intern "dir")) (slot (cons dir "first"))
         (env (list dir slot (cons dir "second"))))
    (dolist (item keywords)
      (when (consp (cdr item))
        (test-mirimacs-native (car item) (el-saved-form (cdr item) *el-eval-entries*))))
    (assert (equal "first" (eval-form form env)))
    (assert (handler-case (progn (eval-form form (list slot 7)) nil)
              (elisp-error (c) (eq (el-error-symbol c) (el-intern "wrong-type-argument")))))
    (rplacd slot nil)
    (assert (equal "." (eval-form form env))))
  (let ((home *el-buffer*) (buffer (el-create-buffer (el-unique-buffer-name " *grep-test*") t)))
    (unwind-protect
         (progn
           (el-set-buffer buffer)
           (el-funcall (el-intern "insert") "name" 0 "31-text" 10)
           (el-funcall (el-intern "grep-mode"))
           (el-funcall (el-intern "font-lock-mode") 1)
           (el-funcall (el-intern "font-lock-ensure"))
           (assert (el-equal "-" (el-funcall (el-intern "get-text-property") 5 (el-intern "display")))))
      (el-set-buffer home)
      (el-funcall (el-intern "kill-buffer") buffer))))

;; Diff builds its face expressions with backquote. The context rules
;; combine lexical LET bindings with a search that saves the match data.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
      (home *el-buffer*) (face (el-intern "face")))
  (progv (mapcar #'el-intern '("user-emacs-directory" "custom-current-group-alist")) (list "/" nil)
    (el-require (el-intern "diff-mode")))
  (test-mirimacs-definition "diff-mode" "vc/diff-mode.el")
  (dolist (changed '(nil t))
    (let ((buffer (el-create-buffer (el-unique-buffer-name " *diff-test*") t)))
      (unwind-protect
           (progn
             (el-set-buffer buffer)
             (el-funcall (el-intern "insert") "*** old
--- new
***************
*** 1 ****
! old
--- 1 ----
! new
")
             (progv (mapcar #'el-intern '("diff-use-changed-face" "diff-font-lock-syntax" "diff-refine"))
                 (list changed nil nil)
               (el-funcall (el-intern "diff-mode"))
               (el-funcall (el-intern "font-lock-mode") 1)
               (el-funcall (el-intern "font-lock-ensure"))
               (el-funcall (el-intern "goto-char") 1)
               (dolist (expected '("diff-removed" "diff-added"))
                 (let ((start (el-funcall (el-intern "search-forward") "! ")))
                   (assert (eq (el-funcall (el-intern "get-text-property") start face)
                               (el-intern (if changed "diff-changed-unspecified" expected))))))))
        (el-set-buffer home)
        (el-funcall (el-intern "kill-buffer") buffer)))))

;; The same datum can have separate compiled entries for the two
;; dialects. An explicit EVAL environment must bypass both.
(let* ((*el-evaluation-mode* :native) (*el-dynamic-eval-entries* nil) (*el-lexical-eval-entries* nil)
       (variable (make-symbol "slot")) (form (list (el-intern "identity") variable)))
  (el-register-closed-eval form t (constantly :lexical) nil nil)
  (assert (null (el-saved-closed-eval form nil)))
  (el-register-closed-eval form nil (constantly :dynamic) nil nil)
  (assert (eq :lexical (eval-form form t)))
  (assert (eq :dynamic (eval-form form)))
  (assert (eq :captured (eval-form form (list (cons variable :captured))))))

;; The operator and its macro expander can each be an alias. Replacing
;; either target must let EVAL see the new expansion.
(let* ((*el-evaluation-mode* :native) (*el-allow-compilation* nil)
       (*el-dynamic-eval-entries* nil) (*el-lexical-eval-entries* nil)
       (alias (make-symbol "alias")) (target (make-symbol "target"))
       (expander (make-symbol "expander")) (original (constantly 11))
       (macro (el-intern "macro")) (form (list (el-intern "progn") (list alias))))
  (unwind-protect
       (progn
         (el-store-function alias target)
         (dolist (lexical '(nil t))
           (el-store-function expander original)
           (el-store-function target (cons macro expander))
           (el-register-closed-eval form lexical (constantly 11) nil (list alias))
           (assert (el-saved-closed-eval form lexical))
           (el-store-function expander (constantly 12))
           (assert (= 12 (eval-form form lexical)))
           (el-store-function expander original)
           (assert (el-saved-closed-eval form lexical))
           (el-store-function target (cons macro (constantly 13)))
           (assert (= 13 (eval-form form lexical)))
           (el-store-function target (el-intern "and"))
           (el-register-closed-eval form lexical (constantly t) nil (list alias))
           (assert (el-saved-closed-eval form lexical))
           (el-store-function target (el-intern "list"))
           (assert (null (eval-form form lexical)))
           ;; A macro autoload has no expander to compare yet.
           (el-store-function target (list (el-intern "autoload") "missing" nil nil macro))
           (el-register-closed-eval form lexical (constantly 11) nil (list alias))
           (assert (null (el-saved-closed-eval form lexical)))))
    (dolist (name (list alias target expander)) (remhash name *el-functions*))))

;; CC Mode dynamically evaluates the same initializer for several modes.
;; Its C++ result calls a second, quoted syntax-table maker.
(let* ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
       (mode (el-intern "c-buffer-is-cc-mode")) (cpp (el-intern "c++-mode")))
  (progv (mapcar #'el-intern '("user-emacs-directory" "custom-current-group-alist")) (list "/" nil)
    (el-require (el-intern "cc-langs")))
  (test-mirimacs-definition "c-get-lang-constant" "progmodes/cc-defs.el")
  (let* ((name (el-intern "c-no-parens-syntax-table"))
         (form (second (assoc name (editor-variable "c-lang-variable-inits"))))
         (head (car form)) (args (cdr form)))
    (test-mirimacs-native name (el-saved-closed-eval form nil))
    (assert (null (el-saved-closed-eval form t)))
    (let* ((macro (el-intern "c-lang-const")) (original (gethash macro *el-functions*)))
      (unwind-protect
           (progn
             (setf (gethash macro *el-functions*) (cons (el-intern "macro") (constantly nil)))
             (assert (null (el-saved-closed-eval form nil))))
        (setf (gethash macro *el-functions*) original)))
    (progv (list mode) (list (el-binding-value mode (el-intern "c-mode")))
      (assert (null (eval-form form))))
    (progv (list mode) (list (el-binding-value mode cpp))
      (unwind-protect
           (progn
             (setf (car form) (el-intern "identity") (cdr form) (list 42))
             (assert (eql 42 (eval-form form))))
        (setf (car form) head (cdr form) args))
      (let* ((maker (el-funcall (el-intern "c-get-lang-constant")
                                (el-intern "c-make-no-parens-syntax-table")))
             (bad (copy-tree maker)) (bindings (second (third bad))))
        (setf (cdr bindings) bindings)
        (assert (handler-case (progn (eval-form bad) nil)
                  (elisp-error (c) (eq (el-error-symbol c) (el-intern "circular-list")))))
        (assert (test-mirimacs-callable-p (eval-form maker)))
        (let ((table (eval-form form)))
          (assert (and (el-syntax-table-p table)
                       (eql (el-syntax-class (el-char-ref table (char-code #\()))
                            (el-syntax-class-code #\.)))))))))

;; The first SRecode table for a mode generates an assignment and a
;; callback that must update buffers already visiting files in that mode.
(let* ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
       (mode (make-symbol "test-mode")) (slot (el-intern "srecode-table"))
       (tracker (el-intern "srecode-mode-table-list")))
  (progv (mapcar #'el-intern '("user-emacs-directory" "custom-current-group-alist")) (list "/" nil)
    (el-require (el-intern "srecode/table")))
  (test-mirimacs-definition "srecode-make-mode-table")
  (let* ((make (el-intern "srecode-make-mode-table"))
         (setter (el-intern "setq-mode-local")) (original (gethash setter *el-functions*))
         (home *el-buffer*) (buffer (el-create-buffer (el-unique-buffer-name " *srecode-test*") t)))
    (unwind-protect
         (progv (list tracker) (list (el-binding-value tracker nil))
           (el-set-buffer buffer)
           (editor-set "major-mode" mode)
           (editor-set "buffer-file-name" "/srecode-test")
           ;; A changed macro can return a cyclic binding list. Validate
           ;; the expansion before running either of its assignments.
           (setf (gethash setter *el-functions*)
                 (cons (el-intern "macro")
                       (lambda (&rest args)
                         (let* ((form (apply (cdr original) args)) (bindings (second form)))
                           (setf (cdr bindings) bindings)
                           form))))
           (progv (list tracker) (list (el-binding-value tracker nil))
             (assert (handler-case (progn (el-funcall make mode) nil)
                       (elisp-error (c) (eq (el-error-symbol c) (el-intern "circular-list"))))))
           (setf (gethash setter *el-functions*) original)
           (assert (null (el-funcall (el-intern "mode-local-value") mode slot)))
           (let ((table (el-funcall make mode)))
             (assert (and table (eq table (el-funcall (el-intern "mode-local-value") mode slot))
                          (el-funcall (el-intern "local-variable-p") slot)
                          (eq table (el-value slot))))))
      (setf (gethash setter *el-functions*) original)
      (el-set-buffer home)
      (el-kill-buffer buffer)
      (remhash mode *el-plists*))))

;; Nested native loads share parsed syntax across binding modes. The
;; load's keys must survive edits to the caller's pattern.
(let* ((*el-allow-compilation* nil)
       (*el-library-root* "/regexp-test/")
       (*el-library-files* (make-hash-table :test 'equal))
       (*el-native-libraries* (make-hash-table :test 'equal))
       (*el-match-data* nil) (*el-match-buffer* nil)
       (outer "/regexp-test/outer.el") (inner "/regexp-test/inner.el")
       (match (el-intern "string-match")) (fold (el-intern "case-fold-search"))
       (original "x \\(y\\)") (pattern (copy-seq original))
       (cache nil) (after nil))
  (flet ((install (path lexical init)
           (setf (gethash path *el-library-files*) :external
                 (gethash path *el-native-libraries*) (list lexical nil init))))
    (install outer t
      (lambda ()
        (setq cache *el-load-regexp-programs*)
        (assert (eql 0 (el-funcall match pattern "x y")))
        (el-load inner)))
    (install inner nil
      (lambda ()
        (assert (eq cache *el-load-regexp-programs*))
        (progv (list (el-intern "search-spaces-regexp")) '("_+")
          (assert (eql 0 (el-funcall match pattern "x___y")))
          (assert (equal '(0 5 4 5) *el-match-data*)))
        (el-funcall (el-intern "aset") pattern 0 (char-code #\z))
        (assert (gethash original cache))
        (assert (eql 1 (el-funcall match pattern " z y")))
        (dolist (ignore-case '(nil t))
          (progv (list fold) (list (el-binding-value fold ignore-case))
            (assert (eql (and ignore-case 0) (el-funcall match original "X Y")))))
        (assert (equal '(0 3 2 3) *el-match-data*)))))
  (progv (mapcar #'el-intern '("load-history" "after-load-alist" "after-load-functions"))
      (list nil nil (list (lambda (path)
                            (when (equal path outer) (setq after *el-load-regexp-programs*)))))
    (setf (char pattern 0) #\[)
    (assert (handler-case (progn (el-load outer) nil)
              (elisp-error (c) (eq (el-error-symbol c) (el-intern "invalid-regexp")))))
    (assert (and (null *el-load-regexp-programs*) (not (nth-value 1 (gethash pattern cache)))))
    (setf (char pattern 0) #\x)
    (assert (el-load outer))
    (assert (and (eq cache after) (null *el-load-regexp-programs*)))
    ;; Reuse the same object outside the load, then edit it again. A new
    ;; load must see the latest contents even when the object is still live.
    (assert (eql 0 (el-funcall match pattern "z y")))
    (setf (char pattern 0) #\x)
    (assert (el-load outer))))

;; GNU Help consults the restored build-files list for both kinds of
;; DOC entry. A symbol with no corresponding entry has no C source.
(let ((*el-allow-compilation* nil) (*el-evaluation-mode* :native)
      (lookup (el-intern "help-C-file-name")))
  (assert (el-equal "src/cmds.c" (el-funcall lookup (el-intern "forward-char") (el-intern "subr"))))
  (assert (el-equal "src/buffer.c" (el-funcall lookup (el-intern "default-directory") (el-intern "var"))))
  (assert (null (el-funcall lookup (make-symbol "no-such-primitive") (el-intern "subr")))))

(in-package #:cl-user)
(values)
