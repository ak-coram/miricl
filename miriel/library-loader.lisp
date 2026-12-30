;;;; Load .el files as source in the same HIR environment as the REPL.
(in-package #:miriel)

(el-defvar (el-intern "features") nil)
(el-defvar (el-intern "load-file-name") nil)
(el-defvar (el-intern "load-in-progress") nil)
(el-defvar (el-intern "current-load-list") nil)
(el-defvar (el-intern "debug-on-error") nil)
(el-defvar (el-intern "load-path") (list "." "/miriel" "/miriel/upstream/lisp/emacs-lisp"))

(def-el "miriel-build-target" ()
  "Return the build selection, independent of the host running this image."
  (flet ((guest-key (key)
           (el-intern (concatenate 'string ":" (string-downcase (symbol-name key))))))
    (let ((target (miricl:build-target)))
      (if (consp target) (mapcar #'guest-key target) (guest-key target)))))

(defun el-source-text (file)
  (with-open-file (stream file :direction :input :if-does-not-exist nil)
    (when stream
      (with-output-to-string (out)
        (loop for ch = (read-char stream nil) while ch do (write-char ch out))))))

(defun el-provide (feature &optional subfeatures)
  (el-check-symbol feature)
  (el-list-length subfeatures)
  (unless (el-feature-p feature)
    (let ((sym (el-intern "features"))) (el-set sym (cons feature (el-value sym)))))
  (when subfeatures (el-put feature (el-intern "subfeatures") subfeatures))
  feature)

(defun el-feature-p (feature &optional subfeature)
  (let ((features (el-value (el-intern "features"))))
    (el-list-length features)
    (and (member (el-check-symbol feature) features)
         (or (not subfeature)
             (let ((subs (el-get feature (el-intern "subfeatures"))))
               (el-list-length subs) (not (null (member subfeature subs))))))))

(defun el-locate-library (file nosuffix must-suffix)
  (unless (stringp file) (el-wrong-type "stringp" file))
  (let ((dirs (if (and (plusp (length file)) (char= (char file 0) #\/))
                  '(nil) (el-value (el-intern "load-path")))))
    (el-list-length dirs)
    (dolist (dir dirs)
      (let ((path (if (or (not dir) (equal dir ".")) file
                      (concatenate 'string (string-right-trim "/" dir) "/" file))))
        (dolist (suffix (cond (nosuffix '("")) (must-suffix '(".el")) (t '(".el" ""))))
          (let ((candidate (concatenate 'string path suffix)))
            (when (probe-file candidate) (return-from el-locate-library candidate))))))))

(defun el-load (file &optional missing-ok nomessage nosuffix must-suffix)
  (declare (ignore nomessage))
  (let* ((path (el-locate-library file nosuffix must-suffix))
         (source (when path (el-source-text path))))
    (unless source
      (if missing-ok (return-from el-load nil) (el-signal "file-missing" (list "Cannot open load file" file))))
    (when (member path *el-loading* :test #'equal) (el-error "Recursive load of ~A" path))
    (let ((*el-loading* (cons path *el-loading*)))
      (progv (list (el-intern "load-file-name") (el-intern "load-in-progress")
                   (el-intern "current-load-list")) (list path t (list path))
        (eval-source source :file path :lexical (source-lexical-p source) :mode *el-evaluation-mode*)))
    t))

(defun el-transactional-load (file verify &optional missing-ok must-suffix)
  ;; Restore function definitions and provides after a failed autoload.
  (let* ((features (el-intern "features")) (before (el-value features))
         (outer *el-undo-load*) (*el-undo-load* (list nil))
         (success nil))
    (unwind-protect
         (when (el-load file missing-ok t nil must-suffix)
           (funcall verify)
           (setf success t))
      (if success
          (when outer (setf (car outer) (nconc (car *el-undo-load*) (car outer))))
          (progn
            (el-set features before)
            (dolist (entry (car *el-undo-load*))
              (destructuring-bind (sym fn doc args) entry
                (setf (gethash sym *el-functions*) fn (gethash sym *el-documents*) doc)
                (if (second args) (setf (gethash sym *el-parameters*) (first args))
                    (remhash sym *el-parameters*)))))))))

(defun el-require (feature &optional filename noerror)
  (when (or (el-feature-p feature)
            (el-transactional-load
             (or filename (el-symbol-name feature))
             (lambda ()
               (unless (el-feature-p feature)
                 (el-error "Loading ~A failed to provide feature ~A" filename (el-symbol-name feature))))
             noerror (not filename)))
    feature))

(defun el-autoload-p (x)
  (and (consp x) (eq (car x) (el-intern "autoload"))))

(defun el-load-autoload (name definition)
  (el-list-length definition)
  (el-transactional-load
   (second definition)
   (lambda ()
     (when (el-autoload-p (el-indirect name))
       (el-error "Autoloading ~A failed to define ~A" (second definition) (el-symbol-name name))))))

(def-el "autoload" (function filename &optional docstring interactive type)
  (let ((fn (el-symbol-function function)))
    (when (or (null fn) (el-autoload-p fn))
      (el-fset function (list (el-intern "autoload") filename docstring interactive type)
               (when (stringp docstring) docstring)))))

(def-el "run-hooks" (&rest hooks)
  (dolist (hook hooks)
    (when (el-default-boundp hook)
      (let ((fns (el-value hook)))
        (if (el-function-p fns) (el-funcall fns)
            (progn (el-list-length fns) (dolist (fn fns) (unless (eq fn t) (el-funcall fn))))))))
  nil)

(el-primitives
 ("load" (file &optional missing-ok nomessage nosuffix must-suffix) el-load)
 ("require" (feature &optional filename noerror) el-require)
 ("provide" (feature &optional subfeatures) el-provide)
 ("featurep" (feature &optional subfeature) el-feature-p)
 ("autoloadp" (object) el-autoload-p))

(defun el-library-definitions (file names)
  ;; Select complete forms from mixed editor/language files by definition
  ;; name. Preserve source positions, docstrings, order and the file dialect.
  (let* ((text (or (el-source-text file) (el-error "Missing library ~A" file)))
         (remaining (mapcar #'el-intern names))
         (kinds (mapcar #'el-intern '("defun" "defvar" "defconst" "defsubst" "defmacro"
                                      "defalias" "cl--defalias" "define-error"))))
    (eval-source text :file file :lexical (source-lexical-p text)
                 :include
                 (lambda (form)
                   (unless remaining (return-from el-library-definitions nil))
                   (when (and (consp form) (member (car form) kinds))
                     (let ((sym (if (consp (second form)) (second (second form)) (second form))))
                       (when (member sym remaining)
                         (setf remaining (remove sym remaining)) t)))))
    (when remaining (el-error "Missing definitions in ~A: ~A" file (print-elisp remaining)))))

(defun el-bootstrap-libraries ()
  (el-library-definitions
   "/miriel/upstream/lisp/subr.el"
   '("when" "unless" "static-if" "static-when" "static-unless" "xor" "dolist" "dotimes"
     "ignore-errors" "ignore-error" "ignore" "always" "apply-partially" "gensym"
     "error" "user-error" "define-error" "error-type-p" "error--p" "error-type"
     "error-has-type-p" "error-slot-value" "delete-dups"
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
   '("ensure-list" "handler-bind" "alist-get" "take-while" "drop-while" "drop" "copy-tree"
     "assoc-default" "assoc-delete-all" "assq-delete-all" "rassq-delete-all" "member-ignore-case"
     "define-symbol-prop" "plistp"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-lib.el" '("cl-copy-list" "cl-ldiff"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/macroexp.el"
   '("macroexpand-all-environment" "macroexp-compiling-p" "macroexp-parse-body" "macroexp--fgrep"
     "macroexp-progn" "macroexp-unprogn" "macroexp-let*" "macroexp-if" "macroexp-let2"
     "macroexp--const-symbol-p" "macroexp-const-p" "macroexp-copyable-p" "macroexp-quote"))
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-extra.el"
   '("cl-coerce" "cl-equalp" "cl--mapcar-many" "cl-map" "cl-maplist" "cl-mapc" "cl-mapl"
     "cl-mapcan" "cl-mapcon" "cl-some" "cl-every" "cl-notany" "cl-notevery" "cl-gcd"
     "cl-lcm" "cl-floor" "cl-ceiling" "cl-truncate" "cl-round" "cl-mod" "cl-rem"
     "cl-signum" "cl-revappend" "cl-nreconc" "cl-list-length" "cl-tailp" "cl-get" "cl-getf"))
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
     "cl-assert")))

(defun el-bootstrap-collections ()
  (el-library-definitions "/miriel/upstream/lisp/emacs-lisp/cl-preloaded.el"
                          '("cl-assertion-failed" "cl--assertion-failed"))
  ;; Follow pcase.el's early bootstrap fallback.  We have no Emacs
  ;; built-in class hierarchy to optimize away disjoint predicate tests.
  (el-defconst (el-intern "pcase--subtype-bitsets") (make-hash-table))
  ;; WASI has no weak references. Its terminal scopes this cache to a
  ;; submission so the table never keeps old source forms alive.
  (unless (js:available-p)
    (el-defconst (el-intern "pcase--memoize") (make-hash-table :test 'eq)))
  (let* ((file "/miriel/upstream/lisp/emacs-lisp/pcase.el")
         (text (el-source-text file))
         (omit (mapcar #'el-intern '("pcase--edebug-match-pat-args" "pcase--make-docstring"
                                      "pcase--find-macro-def-regexp" "pcase--subtype-bitsets")))
         (forms (mapcar #'el-intern '("defconst" "defvar" "defmacro" "defun" "defsubst"
                                       "pcase-defmacro" "provide"))))
    (unless (js:available-p) (push (el-intern "pcase--memoize") omit))
    (eval-source text :file file :lexical (source-lexical-p text)
                 :include (lambda (form)
                            (and (member (first form) forms) (not (member (second form) omit))))))
  (el-require (el-intern "seq"))
  (let* ((file "/miriel/upstream/lisp/emacs-lisp/map.el")
         (text (el-source-text file)))
    ;; Leave out the obsolete alias and the Emacs-only head specializer.
    ;; Its cons-dispatch equivalent lives in collections.el.
    (eval-source text :file file :lexical (source-lexical-p text)
                 :include (lambda (form)
                            (not (or (el-guest-form-p form "define-obsolete-function-alias")
                                     (and (el-guest-form-p form "cl-defmethod")
                                          (eq (second form) (el-intern "map-into"))
                                          (el-guest-form-p (second (second (third form))) "head")))))))
  (el-load "/miriel/collections.el"))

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
  (el-bootstrap-libraries)
  (el-load "/miriel/boot.el")
  (when interop (el-load "/miriel/interop.el"))
  (el-bootstrap-extensions)
  (el-require (el-intern "cl-seq"))
  (el-require (el-intern "cl-generic"))
  (el-bootstrap-structures)
  (el-bootstrap-collections))
