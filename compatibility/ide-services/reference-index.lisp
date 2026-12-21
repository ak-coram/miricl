;;;; Cross-references describe occurrences, not the conservative dependencies
;;;; needed for whole-program reachability. Keep detached records in the
;;;; optional library and match them against installed definition anchors.
(defpackage #:miricl-reference-index
  (:use #:cl)
  (:export #:call-with-references #:definition-index #:function-name-p #:methods #:method-description))
(in-package #:miricl-reference-index)

(defvar *xref-installed* nil)
(defvar *definitions* nil)
(defvar *edges* 0)
(defvar *forward* (make-hash-table :test 'equal))
(defvar *reverse* (make-hash-table :test 'equal))
(defvar *index-lock* (miricl-threads:make-lock :name "Editor cross-references"))

(unless *xref-installed*
  (defclass definition ()
    ((operator :initarg :operator :reader operator)
     (name :initarg :name :reader defined-name)
     (site :initarg :site :reader site)
     (references :initform nil :accessor references)))

  (defun function-name-p (name)
    "Test whether NAME is a symbol or a two-element list of SETF and a symbol."
    (or (symbolp name)
        (and (consp name) (eq (first name) 'setf)
             (consp (cdr name)) (symbolp (second name)) (null (cddr name)))))

  (defun methods (name)
    "Return the methods of the generic function named NAME, or NIL if there is no such generic function."
    (when (and (fboundp name) (typep (fdefinition name) 'generic-function))
      (miricl-mop:generic-function-methods (fdefinition name))))

  (defun method-description (method)
    "Return a DEFMETHOD heading with the generic function name, qualifiers and specializers of METHOD."
    (list* 'defmethod (miricl-mop:generic-function-name (miricl-mop:method-generic-function method))
           (append (method-qualifiers method)
                   (list (loop for specializer in (miricl-mop:method-specializers method)
                               collect (if (typep specializer 'class) (class-name specializer)
                                           (list 'eql (miricl-mop:eql-specializer-object specializer))))))))

  (defun same-definition-p (site installed)
    (and installed
         (eql (getf site :start) (getf installed :start))
         (equal (getf site :source) (getf installed :source))
         (equal (getf site :revision) (getf installed :revision))))

  (defun live-description (definition visible-p)
    ;; In particular, COMPILE-FILE may have produced a file the user never
    ;; loaded, or an earlier LOAD may have installed only part of a file.
    (let ((name (defined-name definition)) (op (operator definition)) (site (site definition)))
      (when (funcall visible-p site)
        (case op
          (defmethod
           (loop for method in (methods name)
                 when (same-definition-p site (miricl-debugger:definition-source method))
                   return (method-description method)))
          (otherwise
           (let ((kind (case op
                         ((defclass defstruct define-condition) :class)
                         ((defvar defparameter defconstant) :variable)
                         (otherwise :function))))
             (when (same-definition-p site (miricl-debugger:definition-source name kind))
               (list op name))))))))

  (defun drop-index-entry (key table value)
    (let ((left (delete value (gethash key table) :test #'eq)))
      (if left (setf (gethash key table) left) (remhash key table))))

  (defun retire-definition (definition)
    (drop-index-entry (defined-name definition) *forward* definition)
    (dolist (edge (references definition))
      (drop-index-entry (car edge) *reverse* definition)
      (decf *edges*)))

  (defun publish-definitions (definitions)
    (miricl-threads:with-lock-held (*index-lock*)
      (dolist (definition (reverse definitions))
        (push definition *definitions*)
        (push definition (gethash (defined-name definition) *forward*))
        (dolist (edge (references definition))
          (incf *edges*)
          (pushnew definition (gethash (car edge) *reverse*))))
      ;; Discard complete old definitions, including every reverse edge.
      ;; No object, readtable, environment or submitted string is retained.
      (let ((count (length *definitions*)) (oldest (nreverse *definitions*)))
        (loop while (or (> count 1024) (> *edges* 8192))
              do (retire-definition (pop oldest)) (decf count))
        (setf *definitions* (nreverse oldest)))))

  (defun definition-index (kind name visible-p)
    "Return live references to NAME of the given KIND that pass VISIBLE-P.
For :CALLEES, return the functions called by NAME and their call sites."
    (let ((forward (eq kind :callees)) (key (list kind name))
          (seen (make-hash-table :test 'equal)))
      ;; Work on a snapshot. Definition lookup can invoke MOP methods.
      (let ((definitions (miricl-threads:with-lock-held (*index-lock*)
                           (copy-list (if forward (gethash name *forward*)
                                          (gethash key *reverse*))))))
        ;; Compiling an unchanged Lem region reuses its buffer revision.
        ;; Keep one result per occurrence, including both targets of a
        ;; resolved FUNCALL and distinct calls to the same target.
        (loop for definition in definitions
              for description = (live-description definition visible-p)
              when description append
                (loop for (target . site) in (references definition)
                      for occurrence = (list (defined-name definition) target site)
                      when (and (if forward (eq (first target) :call) (equal target key))
                                (not (gethash occurrence seen)))
                        do (setf (gethash occurrence seen) t)
                        and collect (list (if forward (second target) description) site))))))

  (defun call-with-references (thunk)
    "Call THUNK and record source references from the definitions it processes for editor queries."
    (let ((definitions nil) (seen (make-hash-table :test 'equal))
          (budget 8192) (hook *macroexpand-hook*))
      (labels
          ((observe (kind value origin)
             (when (and (not (eq kind :form)) origin (svref origin 2) (plusp budget))
               (let* ((position (+ (svref (svref origin 0) 4) (svref origin 2)))
                      (source (svref (svref origin 0) 0))
                      (revision (svref (svref origin 0) 3))
                      (definition (car definitions))
                      (site (and definition (site definition))))
                 (when (and revision (eq kind :definition))
                   (let* ((op (car value)) (head (second value))
                          (name (if (and (eq op 'defstruct) (consp head)) (car head) head))
                          (miricl-debugger:*diagnostic-excerpts* nil)
                          (where (miricl-debugger::%location origin nil)))
                     (when (and (function-name-p name) (getf where :start))
                       (decf budget)
                       (push (make-instance 'definition :operator op :name name :site where) definitions)
                       (when (eq op 'defmethod)
                         (loop for item in (find-if #'listp (cddr value))
                               until (member item lambda-list-keywords)
                               when (and (consp item) (symbolp (second item))) do
                                 (observe :specialize (second item)
                                          (miricl-debugger::%origin (second item) origin (cdr item))))))))
                 (when (and site (not (eq kind :definition))
                            (function-name-p value)
                            (or (consp value) (and (symbol-package value) (not (keywordp value))))
                            (equal revision (getf site :revision)) (equal source (getf site :source))
                            (<= (getf site :start) position (1- (getf site :end)))
                            (or (eq kind :specialize) (> position (getf site :start))))
                   (let ((key (list kind value)))
                     (unless (gethash (list definition key position) seen)
                       (decf budget)
                       (setf (gethash (list definition key position) seen) t)
                       (push (cons key (list :source source :revision revision :start position))
                             (references definition))))))))
           (expand (function form environment)
             ;; Observe the expansion the compiler actually requested, and
             ;; delegate once to the user's hook. MACROLET shadows globals.
             (when (and (consp form) (symbolp (car form))
                        (eq function (macro-function (car form))))
               (observe :macro (car form) (miricl-debugger::%origin form nil)))
             (funcall hook function form environment)))
        (unwind-protect
             (let ((miricl-debugger::*reference-observer* #'observe) (*macroexpand-hook* #'expand))
               (funcall thunk))
          (when definitions (publish-definitions definitions))))))

  (setf *xref-installed* t))
