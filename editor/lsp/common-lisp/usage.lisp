;;;; Short-lived lexical bindings for the semantic walk. Reads in closures
;;;; and default expressions update the same records as the enclosing body.
;;;; Unknown syntax can supply implicit references to any visible binding.
(in-package #:miricl-lsp)

(defstruct usage owner name site function-p declaration read)
(defvar *uses* nil)
(defvar *usage-barrier* 0)
(defvar *usage-outer* nil)
(defvar *recursive-usage* nil)

(defmacro with-usage-scope (&body body)
  (let ((barrier (gensym)))
    `(let ((*usage-outer* *uses*) (*uses* *uses*)
           (,barrier *usage-barrier*))
       ,@body
       (finish-usage ,barrier))))

(defun uncertain-usage ()
  ;; Invalidate all active scopes in constant time. A later inner contour
  ;; can still establish its own facts, even inside a large function.
  (when *uses* (incf *usage-barrier*))
  nil)

(defun global-value-p (owner name)
  ;; A global SPECIAL proclamation need not give the variable a value.
  ;; An unsaved declaration with the same name is also reason to abstain,
  ;; even if the package's import relationships are incomplete.
  (or (not (null (gethash (cons :global-value name) *lint-index*)))
      (let* ((package (source-package owner))
             (symbol (and package (find-symbol name package))))
        (and symbol
             (or (boundp symbol)
                 (not (fboundp 'miricl-compiler::compiler-primitive))
                 (miricl-compiler::compiler-primitive 18 symbol))))))

(defun usage-entry (owner name function-p)
  (loop for use in *uses*
        when (and (eq function-p (usage-function-p use))
                  (equal name (usage-name use)) (equal owner (usage-owner use)))
          return use))

(defun bind-usage (site &optional function-p)
  (multiple-value-bind (owner name) (lint-symbol site)
    (unless (and owner name (plusp (length name))
                 (not (equal owner "KEYWORD")))
      (return-from bind-usage (uncertain-usage)))
    (push (make-usage :owner owner :name name :site site :function-p function-p
                      :declaration (when (or (equal owner "COMMON-LISP")
                                             (find (char name 0) "*_+&"))
                                     :skip))
          *uses*)))

(defun note-usage-declaration (kind sites)
  (when *uses*
    (dolist (site sites)
      (let* ((short (eq (node-kind site) :function))
             (fn (or short (eq (standard-token (first (parts site))) 'function)))
             (target (cond (short (first (parts site))) (fn (second (parts site))) (t site))))
        (multiple-value-bind (owner name) (lint-symbol target)
          (let ((use (usage-entry owner name fn)))
            (cond ((not owner) (uncertain-usage))
                  (use
                   ;; A free IGNORE in a nested LOCALLY doesn't apply to
                   ;; earlier or later references in the enclosing body.
                   (setf (usage-declaration use)
                         (if (and (eq kind 'ignore) (null (usage-read use))
                                  (null (usage-declaration use))
                                  (not (member use *usage-outer*)))
                             :ignore :skip))))))))))

(defun read-local-function (owner name site)
  (when *uses*
    (let ((use (usage-entry owner name t)))
      (when (and use (not (eq use *recursive-usage*))) (setf (usage-read use) site)))))

(defun read-variable (node)
  (when *uses*
    (let ((text (atom-text node)))
      (unless (or (eql (position #\: text) 0) (decimal-constant text))
        (multiple-value-bind (owner name) (lint-symbol node)
          (let ((use (usage-entry owner name nil)))
            (cond (use (setf (usage-read use) node))
                  ((not (member owner '("COMMON-LISP" "KEYWORD") :test #'equal))
                   ;; A free name can be a global symbol macro whose
                   ;; expansion refers to a local binding.
                   (uncertain-usage))))))))
  nil)

(defun finish-usage (barrier)
  (when (= barrier *usage-barrier*)
    (loop for tail on *uses*
          for use = (first tail)
          for site = (usage-site use) for read = (usage-read use)
          for fn = (usage-function-p use) for declaration = (usage-declaration use)
          until (eq tail *usage-outer*)
          when (and (if read (eq declaration :ignore) (null declaration))
                    (or fn (not (observed-value
                                 (list* :global-value (usage-owner use) (usage-name use)))))) do
      (lint-finding (or read site)
                    (if read (if fn "ignored-function" "ignored-variable")
                        (if fn "unused-local-function" "unused-variable"))
                    (format nil (if read "~A ~A is referenced despite its IGNORE declaration."
                                    "~A ~A is never referenced for its value.")
                            (if fn "Local function" "Variable") (atom-text site))
                    :severity (if read 2 4)))))
