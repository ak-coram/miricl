;;;; Browser/Node evaluation policy; forms and literals stay in the local heap.
(defvar miricl-compiler::*compiling-evaluation* nil)

;; The same installer serves evaluation, ordinary files and delayed blocks.
;; Check the detached data before exposing the new binding. No lambda body
;; or source stream is reachable through the signature.
(defun %install-defun (function name metadata documentation)
  (declare (optimize (safety 3)))
  (%%check-definition name)
  (%%debugger 29 function (miricl-debugger::%copy-definition metadata))
  (%%function-documentation function documentation t)
  (setf (fdefinition name) function)
  name)

(defun %install-macro (function name metadata documentation)
  (declare (optimize (safety 3)))
  (check-type name symbol)
  (%%check-definition name)
  (%%debugger 29 function (miricl-debugger::%copy-definition metadata))
  (%%function-documentation function documentation t)
  (setf (macro-function name) function)
  name)

(defun %definition-form (operator function name parameters body)
  (multiple-value-bind (forms doc) (miricl-compiler::compiler-declaration-body body)
    (list operator function (list 'quote name)
      (list 'quote (miricl-debugger::%definition-data parameters forms)) doc)))

(defun %compile-evaluation (form name &optional named-definition retained-entry definitions)
  ;; Interpretation uses the same checked source lowering and compact HIR as
  ;; minimal COMPILE. The dynamic guard covers preparation, not user execution.
  ;; A retained entry requested by COMPILE can use an already ready compiler.
  (let* ((interpreted (or (not miricl-compiler:*compile-evaluations*)
                          miricl-compiler::*compiling-evaluation*
                          (eq miricl-compiler:*compile-evaluations* :interpreted)))
         (miricl-compiler::*compiling-evaluation* t)
         (miricl-compiler::*hir-transient-locations* (and (null name) (not retained-entry)))
         (miricl-debugger::*phase* :compile)
         (miricl-debugger::*definition* (or name miricl-debugger::*definition*)))
    (when (and retained-entry
               (or interpreted
                   (not (boundp 'miricl-compiler::*compiler-state*))
                   (not (eq miricl-compiler::*compiler-state* :ready))
                   (not (miricl-compiler::compiler-primitive 21 nil))))
      (return-from %compile-evaluation nil))
    (miricl-compiler::compiler-source-form form)
    (miricl-compiler::compiler-function-name name "function name")
    (if (or interpreted
            (not (fboundp 'miricl-compiler:compile-native))
            (%debug-form-p form)
            (= (or (%body-debug-level (cddr form) %debug-default-level) 1) 3))
        (unless retained-entry
          (let* ((miricl-compiler::*hir-debug-info-enabled* t)
                 (miricl-compiler::*hir-debug-write-types* t)
                 ;; Do not start the optimizing compiler for HIR execution.
                 (loops (and (eq miricl-compiler:*compile-evaluations* :interpreted)
                             (fboundp 'miricl-compiler::hir-self-tail-loops)
                             (fboundp 'miricl-compiler::native-tail-forward-p)))
                 (expanded (miricl-compiler::lower-source-to-hir form name nil nil
                             (and loops named-definition name (symbolp name) (list name))
                             nil (and loops :hir))))
            (values (miricl-compiler::hir-unit-function expanded))))
        (let ((miricl-compiler::*wasm-single-use-entry* (and (null name) (not retained-entry))))
          (miricl-compiler::compile-native-source form name named-definition definitions)))))

(defun %compiler-evaluate (form &optional definitions path)
  ;; Only the top-level LOAD continuation carries this invocation's table.
  ;; A nested LOAD owns another. COMPILE and EVAL start with none.
  ;; Keep the validated source route for bootstrap/compiler preparation and
  ;; when automatic compilation is disabled. Explicit :INTERPRETED and
  ;; definitions requesting locations still use the checked HIR interpreter.
  (let* ((outer (if path miricl-debugger::*origin* (%%debugger 16)))
         (miricl-debugger::*origin*
           (if (and (not path) outer (not (eq form (svref outer 1))))
               (miricl-debugger::%computed-origin :eval form)
               (miricl-debugger::%origin form outer)))
         (miricl-debugger::*phase* nil)
         (miricl-debugger::*definition* nil))
  (when miricl-compiler::*compiling-evaluation*
    (when definitions (setf (car definitions) nil))
    (return-from %compiler-evaluate (%%eval form)))
  ;; Preserve EVAL's ordinary-call argument boundary before the compiler's
  ;; source validator. Special operators and macros keep their source errors.
  (when (and (consp form) (symbolp (car form))
             (not (special-operator-p (car form))) (not (macro-function (car form)))
             (not (and (listp (cdr form)) (%proper-sequence-p (cdr form)))))
    (error 'type-error :datum (cdr form) :expected-type %proper-list-type))
  (when (not miricl-compiler:*compile-evaluations*)
    (when definitions (setf (car definitions) nil))
    (let ((miricl-compiler::*compiling-evaluation* t))
      (miricl-compiler::compiler-source-form form))
    ;; Preserve sequential top-level processing. Definitions requesting
    ;; retained locations need portable code even in a compiler-free image.
    (unless (and (consp form)
                 (or (member (car form) '(progn eval-when defmacro defvar defparameter defconstant
                                          defgeneric defmethod defclass))
                     (if (eq (car form) 'defun)
                         (or (plusp %debug-default-level) (%debug-form-p form 1))
                         ;; An enclosing LET or LOCALLY also controls the
                         ;; policy of definitions nested in its body.
                         (and miricl-debugger::*origin* (%debug-form-p form nil)))))
      (return-from %compiler-evaluate (%%eval form))))
  (when (or (atom form) (eq (car form) 'quote))
    (return-from %compiler-evaluate (%%eval form)))
  (let ((miricl-compiler::*compiling-evaluation* t))
    (miricl-compiler::compiler-source-form form))
  (when (member form path :test #'eq)
    (miricl-compiler::compiler-input-fail "source form" form "circular executable form"))
  ;; Process top-level effects in order at every policy. NIL disables native
  ;; compilation; execution still uses HIR, including compiler preparation.
  (let ((path (cons form path))
        (operator (and (consp form) (car form))))
    (case operator
      (progn
       (if (cdr form)
           (progn (dolist (child (butlast (cdr form))) (%compiler-evaluate child definitions path))
                  (%compiler-evaluate (car (last form)) definitions path)) nil))
      (eval-when
       (unless (cdr form) (error 'program-error))
       (if (intersection (second form) '(:execute eval))
           (%compiler-evaluate (cons 'progn (cddr form)) definitions path) nil))
      (defun
       (let* ((name (second form)) (body (cdddr form)) (prefix nil) (documentation nil))
         (%%check-definition name)
         (loop while (or (and (stringp (car body)) (cdr body) (not documentation))
                         (and (consp (car body)) (eq (caar body) 'declare))) do
           (let ((item (pop body)))
             (if (stringp item) (setq documentation item) (push item prefix))))
         (let ((forms (append (nreverse prefix)
                        (list (list* 'block (if (consp name) (second name) name) body)))))
           (multiple-value-bind (function template)
               (%compile-evaluation (list* 'lambda (third form) forms) name t nil definitions)
             (%install-defun function name
               (miricl-debugger::%definition-data (third form) forms) documentation)
             ;; Publish only successful direct installations. A later
             ;; ineligible definition also withdraws its predecessor.
             (when (and definitions (symbolp name))
               (cond (template
                      (when (or (null (car definitions)) (>= (hash-table-count (car definitions)) 256))
                        (setf (car definitions) (make-hash-table :test 'eq)))
                      (setf (gethash name (car definitions)) template))
                     ((car definitions) (remhash name (car definitions)))))
             name))))
      ;; Variable binding and package/declaration operations keep their native
      ;; evaluator entry points. Defining macros with executable bodies use
      ;; their ordinary expansions below, compiling methods, macro expanders
      ;; and class initfunctions in the same lexical context as the definition.
      ((defvar defparameter defconstant)
       (if (and (<= (if (eq operator 'defvar) 2 3) (length form) 4) (symbolp (second form)))
           (progn
             (%%check-definition (second form))
             (unless (eq operator 'defconstant) (proclaim (list 'special (second form))))
             (miricl-debugger::%record-object
               (if (and (cddr form) (or (not (eq operator 'defvar)) (not (boundp (second form)))))
                   (%%eval (list* operator (second form)
                           (list 'quote (%compiler-evaluate (third form) nil path)) (cdddr form)))
                   (%%eval form))
               (when (plusp %debug-default-level) (miricl-debugger::%anchor))))
           (%%eval form)))
      ((defpackage in-package declaim proclaim)
       (%%eval form))
      (otherwise
       (multiple-value-bind (expansion expanded)
           (let ((miricl-compiler::*compiling-evaluation* t)) (macroexpand-1 form))
         (if expanded (%compiler-evaluate expansion definitions path)
             (funcall (%compile-evaluation (list 'lambda nil form) nil nil nil definitions)))))))))
