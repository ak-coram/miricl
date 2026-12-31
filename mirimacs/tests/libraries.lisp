;;;; Check each shipping image before running any test that loads a library.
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
  (with-open-file (in "/mirimacs/tests/libraries")
    (loop for name = (read-line in nil) while name
          for path = (editor-expand name *editor-root*)
          for unit = (gethash path *el-native-libraries*) do
      (incf files)
      (unless (eq :external (gethash path *el-library-files*))
        (push (format nil "Unregistered library ~A" path) gaps))
      ;; Even a file with no executable forms has a header.
      (if (and (consp unit) (consp (cdr unit)))
          (loop for init in (cddr unit) for index from 1 do
            (incf initializers)
            (unless (test-mirimacs-native-p init)
              (push (format nil "Non-native initializer ~D in ~A" index path) gaps)))
          (push (format nil "Missing native library ~A" path) gaps))))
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
  (let ((fn (el-function (el-intern "count-words"))))
    (progv (list (el-intern "current-prefix-arg")) '(5)
      (assert (equal '(nil nil 5) (editor-eval-interactive fn (second (editor-interactive-form fn)))))))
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

(in-package #:cl-user)
(values)
