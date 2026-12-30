;;;; Short-lived lexical bindings for the semantic walk. Reads in closures
;;;; and default expressions update the same records as the enclosing body.
;;;; Unknown syntax can supply implicit references to any visible binding.
(in-package #:miricl-lsp)

(defstruct usage owner name site function-p declaration read)
(defvar *uses* nil)
(defvar *usage-barrier* 0)
(defvar *usage-outer* nil)
(defvar *recursive-usage* nil)
(defvar *check-free-variables* t)
(defvar *reference-sites* nil)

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

(defun global-value-p (owner name &optional exact)
  ;; A global SPECIAL proclamation need not give the variable a value.
  ;; An unsaved declaration with the same name is also reason to abstain,
  ;; even if the package's import relationships are incomplete.
  (or (not (null (if exact (source-facts (cons owner name) :binding)
                     (gethash (cons :global-value name) *lint-index*))))
      (let ((package (source-package owner)))
        (multiple-value-bind (symbol status) (when package (find-symbol name package))
          ;; NIL itself is a bound symbol. For a live symbol macro, ask
          ;; only whether a binding exists. The inert hook prevents both
          ;; the expander and the application's expansion hook from running.
          (and status
               (or (boundp symbol)
                   (not (fboundp 'miricl-compiler::compiler-primitive))
                   (miricl-compiler::compiler-primitive 18 symbol)
                   (nth-value 1 (let ((*macroexpand-hook* (constantly nil)))
                                  (macroexpand-1 symbol)))))))))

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
          *uses*)
    (when *reference-sites*
      (record-site site (if (eq t function-p) :function (or function-p :value))
                   :declaration owner name (first *uses*)))))

(defun note-usage-declaration (kind sites)
  (when (or *uses* (eq kind 'special))
    (dolist (site sites)
      (let* ((short (eq (node-kind site) :function))
             (fn (or short (eq (standard-token (first (parts site))) 'function)))
             (target (cond (short (first (parts site))) (fn (second (parts site))) (t site))))
        (multiple-value-bind (owner name) (lint-symbol target)
          (let ((use (usage-entry owner name fn)))
            (cond ((not owner) (uncertain-usage))
                  ((and (eq kind 'special) (not fn)
                        (or (not use) (member use *usage-outer*)))
                   ;; A free SPECIAL declaration applies to references
                   ;; within this body. It can hide an outer lexical
                   ;; variable but does not introduce a new binding.
                   (push (make-usage :owner owner :name name :site site :declaration :free-special) *uses*))
                  ((and use (not (eq (usage-declaration use) :free-special)))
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

(defun potential-number-p (text)
  ;; CLHS 2.3.1.1 at base ten. Avoid converting even very large numbers.
  ;; Escapes and adjacent letters rule out a potential number.
  (and (plusp (length text))
       (or (digit-char-p (char text 0)) (find (char text 0) "+-.^_"))
       (not (find (char text (1- (length text))) "+-"))
       (loop with digit = nil with marker = nil for c across text do
         (cond ((digit-char-p c) (setf digit t marker nil))
               ((find c "+-/.^_") (setf marker nil))
               ((and (not marker) (alpha-char-p c)) (setf marker t))
               (t (return nil)))
         finally (return digit))))

(defun check-variable-reference (node)
  ;; Return the lexical binding separately so an ambiguous argument of
  ;; an unknown operator can be checked without counting it as a read.
  (let ((text (atom-text node)))
    (when (and text (not (eql 0 (position #\: text))) (not (potential-number-p text)))
      (multiple-value-bind (owner name) (lint-symbol node)
        (let ((use (usage-entry owner name nil)))
          (when (and *check-free-variables* (not use) owner (not (equal owner "KEYWORD"))
                     (lint-name-visible-p owner name)
                     (not (observed-value (list* :binding owner name))))
            (lint-finding node "undefined-variable"
              (format nil "Variable ~A has no known binding." text)))
          (values use (not (member owner '("COMMON-LISP" "KEYWORD") :test #'equal))))))))

(defun read-variable (node)
  (when (or *uses* *check-free-variables* *reference-sites*)
    (multiple-value-bind (use uncertain) (check-variable-reference node)
      (when *reference-sites* (reference-variable node :read))
      (cond (use (setf (usage-read use) node))
            ;; A free name can be a global symbol macro whose expansion
            ;; refers to a local binding.
            (uncertain (uncertain-usage)))))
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
