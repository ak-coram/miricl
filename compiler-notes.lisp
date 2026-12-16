;;;; Opt-in observations from checked source lowering. No second macro
;;;; expansion, speculative TYPEP, warning signal or persistent HIR slots.
(in-package #:miricl-debugger)

(defvar *compiler-notes* nil
  "When true, report compiler notes at the end of the compilation unit.
The diagnostic observer receives the record and NIL. Without an observer
the plain report goes to *ERROR-OUTPUT*. Notes do not set warning flags.")
(defvar *compilation-unit* nil)
(defvar *analysis* nil)

;; Optional clients consume resolved source occurrences during compilation.
;; Do not attach this transient analysis to the file or a compiled function.
(defvar *reference-observer* nil)

(defun %new-compilation-unit ()
  ;; Remaining work, definitions, detached candidates, space, omissions.
  (vector 8192 nil nil 32 nil))

(defun %note-definition (name operator)
  (when (and *compilation-unit* (or *analysis* (svref *compilation-unit* 2)))
    (when (plusp (svref *compilation-unit* 0))
      (decf (svref *compilation-unit* 0))
      (push (cons name (if (member operator '(defvar defconstant defparameter)) :variable :function))
            (svref *compilation-unit* 1)))))

(defun %emit-note (kind message fields &optional pending)
  ;; Defer only names and checked copies. A compilation unit can outlive
  ;; the file, its reader, a macro environment and the complete HIR graph.
  (let ((unit *compilation-unit*))
    (cond
      ((zerop (svref unit 3)) (setf (svref unit 4) t))
      (t
       (let* ((site (%location *origin* nil))
              (steps (%steps *origin* t))
              (record (copy-diagnostic
                        (append (list :language :common-lisp :severity :note :phase :compile
                                      :operation *operation* :kind kind :message message)
                                fields
                                (when *definition* (list :definition (%name *definition* t)))
                                (when site (list :primary site))
                                (when steps (list :expansion steps))) 2048)))
         (when record
           (decf (svref unit 3))
           (push (cons pending record) (svref unit 2))))))))

(defun %finish-compilation-unit ()
  (unless (svref *compilation-unit* 2) (return-from %finish-compilation-unit nil))
  (let* ((unit *compilation-unit*) (*compilation-unit* nil) (*analysis* nil)
         (*compiler-notes* nil) (observer *diagnostic-observer*) (*diagnostic-observer* nil)
         (hook *macroexpand-hook*) (*macroexpand-hook* #'funcall)
         (incomplete (or (svref unit 4) (zerop (svref unit 0))))
         (reports nil))
    (dolist (entry (svref unit 2))
      (let* ((pending (car entry)) (name (car pending)))
        (unless (and pending
                     (or (zerop (svref unit 0)) (member pending (svref unit 1) :test #'equal)
                         (if (eq (cdr pending) :function) (fboundp name) (boundp name))))
          (push (cdr entry) reports))))
    (when (and incomplete reports) (setf (getf (car (last reports)) :truncated) t))
    (dolist (record reports)
      (handler-case
          (let ((copy (list* :id (miricl::%%debugger 25) record)))
            (if observer (let ((*macroexpand-hook* hook)) (funcall observer copy nil))
                (format *error-output* "~&~A~%" (format-diagnostic copy))))
        (error (c) (%secondary-error c nil))))))

(defun %one-edit-p (a b)
  ;; Restrict a suggestion to a single insertion, deletion, substitution
  ;; or adjacent transposition. Both inputs are short, already-visible names.
  (let* ((n (length a)) (m (length b)) (i (mismatch a b)))
    (and i
         (cond ((= n m)
                (or (string= a b :start1 (1+ i) :start2 (1+ i))
                    (and (< (1+ i) n) (char= (char a i) (char b (1+ i)))
                         (char= (char b i) (char a (1+ i)))
                         (string= a b :start1 (+ i 2) :start2 (+ i 2)))))
               ((= n (1+ m)) (string= a b :start1 (1+ i) :start2 i))
               ((= m (1+ n)) (string= a b :start1 i :start2 (1+ i)))))))

(defun %nearby-name (name environment)
  ;; Fail closed if there could be a second candidate beyond the budget.
  (let ((spelling (symbol-name name)) (answer nil))
    (when (and (<= 3 (length spelling) 64) (not (nthcdr 64 environment)))
      (dolist (entry environment)
        (let ((other (or (car (gethash (cdr entry) *analysis*)) (car entry))))
          (when (and (symbolp other) (eq (symbol-package name) (symbol-package other))
                     (<= 3 (length (symbol-name other)) 64)
                     (%one-edit-p spelling (symbol-name other)))
            (when (and answer (not (eq other answer))) (return-from %nearby-name nil))
            (setq answer other))))
      answer)))

(defun %unresolved (name role environment)
  (when (and (symbolp name) (symbol-package name)
             (if (eq role :function) (not (fboundp name))
                 (not (or (boundp name) (miricl-compiler::hir-special-p name nil)))))
    (let ((hint (%nearby-name name environment)))
      (%emit-note :unresolved-reference
        (format nil "No definition visible for ~A ~A."
          (if (eq role :function) "function" "variable") (%name name t))
        (append (list :name (%name name) :role role)
                (when hint (list :help (list (format nil "Did you mean ~A?" (%name hint))))))
        (cons name role)))))

(defun %binding-cells (operator parameters)
  ;; Match the reverse order of the actual environment, including supplied-p
  ;; variables. A renamed file parameter still has its written binding cell.
  (unless (nthcdr 256 parameters)
   (let ((cells nil))
    (loop for cell on parameters for item = (car cell) do
      (case operator
        (lambda
         (unless (member item lambda-list-keywords)
           (push (cond ((atom item) cell) ((consp (car item)) (cdar item)) (t item)) cells)
           (when (and (consp item) (third item)) (push (cddr item) cells))))
        (otherwise (push (if (consp item) item cell) cells))))
    cells)))

(defun %observe-bindings (form local)
  (let* ((parameters (second form)) (op (first form))
         (original (or (gethash parameters *analysis*) parameters))
         (cells (%binding-cells op original))
         (body (if (eq op 'multiple-value-bind) (cdddr form) (cddr form)))
         (ignore nil) (ignorable nil))
    (loop while (consp body) for head = (pop body) do
      (cond ((and (consp head) (eq (car head) 'declare))
             (loop for decl in (cdr head) do
               (when (or (zerop (svref *compilation-unit* 0))
                         (nthcdr 128 decl))
                 (return-from %observe-bindings nil))
               (decf (svref *compilation-unit* 0))
               (case (car decl)
                 (ignore (setq ignore (append (cdr decl) ignore)))
                 (ignorable (setq ignorable (append (cdr decl) ignorable))))))
            ((not (stringp head)) (return))))
    (dolist (cell cells)
      (let* ((name (car cell)) (entry (pop local)) (key (car entry)) (binding (cdr entry))
             (origin (%origin name nil cell)))
        (when (and *reference-observer* binding (miricl-compiler::hir-binding-special-p binding))
          (funcall *reference-observer* :bind name (or origin *origin*)))
        (when (and binding (symbolp name) (symbol-package name)
                   (not (miricl-compiler::hir-binding-special-p binding)))
          (let ((info (or (gethash binding *analysis*) (cons nil nil))))
            (setf (car info) name (gethash binding *analysis*) info)
            (when (and (not (member key ignorable))
                       (or origin (not *origin*) (not (svref *origin* 6))))
              (push (list info (member key ignore) (or origin *origin*))
                    (gethash :bindings *analysis*)))))))))

(defun %finish-bindings ()
  ;; Free reads in deferred functions and default initializers have now
  ;; visited the same binding identities as their enclosing contours.
  (dolist (item (gethash :bindings *analysis*))
    (let* ((name (caar item)) (read (cdar item)) (ignored (second item))
           (*origin* (third item)))
      (when (if ignored read (not read))
        (%emit-note (if ignored :ignored-variable :unused-variable)
          (format nil (if ignored "Variable ~A is read despite IGNORE." "No read of lexical variable ~A.")
            (%name name))
          (list :name (%name name) :role :variable)))))
  (clrhash *analysis*))

(defun %incompatible-types (left right)
  ;; The portable compiler has no optimizer. In its absence make no
  ;; type claim, including about host-specific numeric representations.
  (and (fboundp 'miricl-compiler::hir-type-proves-p)
       (not (or (eq left t) (eq right t) (eq right '*)))
       (or (miricl-compiler::hir-type-proves-p left (list 'not right))
           (multiple-value-bind (a b known) (miricl-compiler::hir-integer-bounds left)
             (and known
                  (multiple-value-bind (c d other) (miricl-compiler::hir-integer-bounds right)
                    (and other (or (< b c) (< d a)))))))))

(defun %check-declarations (variables types environment)
  ;; At the body boundary bound declarations can already have been
  ;; applied to later initializers. Compare the individual specifiers
  ;; before consulting the inherited intersection. Report once per name.
  (when (and (fboundp 'miricl-compiler::hir-type-proves-p) (not (nthcdr 64 types)))
    (let ((seen nil))
      (loop for tail on types for entry = (car tail) for variable = (car entry) do
        (unless (member variable seen)
          (push variable seen)
          (let* ((key (or (cdr (assoc variable variables)) variable))
                 (prior (assoc key environment)) (type (cdr entry))
                 (other (find-if (lambda (item)
                                   (and (eq (car item) variable) (%incompatible-types type (cdr item))))
                          (cdr tail))))
            (when (and (not other) prior (%incompatible-types type (cdr prior)))
              (setq other prior))
            (when other
              (let ((name (%name (or (car (gethash key *analysis*)) variable))))
                (%emit-note :inconsistent-declarations
                  (if *diagnostic-values*
                      (format nil "Declarations for ~A require incompatible types ~A and ~A."
                        name (%preview type) (%preview (cdr other)))
                      (format nil "Declarations for ~A require incompatible types." name))
                  (list :name name))))))))))

(defun %argument-type (form variables types)
  (cond ((and (symbolp form) form (not (eq form t)) (not (keywordp form)))
         (let ((entry (assoc (or (cdr (assoc form variables)) form) types)))
           (if entry (cdr entry) t)))
        ((atom form) (miricl-compiler::hir-constant-type form))
        ((and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form)))
         (miricl-compiler::hir-constant-type (second form)))
        (t t)))

(defun %local-arity (local)
  (let ((required 0) (optional nil) (limit 0)
        (parameters (second (miricl-compiler::hir-local-definition local))))
    (when (nthcdr 256 parameters) (return-from %local-arity nil))
    (loop for parameter in parameters do
      (case parameter
        (&optional (setq optional t))
        ((&key &rest) (return (cons required nil)))
        (&aux (return (cons required limit)))
        (otherwise (unless optional (incf required)) (incf limit)))
      finally (return (cons required limit)))))

(defun %check-call (form functions variables types)
  ;; This is a resolved operator. Never look through a computed callee,
  ;; APPLY tail or callback, or assume a mutable global still has a given
  ;; lambda list. A lexical function masks any global contract.
  (let* ((operator (first form)) (entry (assoc operator functions))
         (binding (cdr entry)) (local (and binding (miricl-compiler::hir-binding-local binding)))
         (standard (and (not entry) (fboundp 'miricl-compiler::standard-function-property)))
         (name (or (car (gethash binding *analysis*)) operator))
         (range (cond (local (%local-arity local))
                      (standard (miricl-compiler::standard-function-property operator :arity))))
         (args (cdr form)))
    (when (and range (null (nthcdr 256 args)))
      (let ((n (length args)) (low (car range)) (high (cdr range)))
        (when (or (< n low) (and high (> n high)))
          (%emit-note :suspect-arity
            (format nil "~A expects ~A ~A, got ~D." (%name name)
              (cond ((not high) (format nil "at least ~D" low))
                    ((= low high) low) (t (format nil "~D to ~D" low high)))
              (if (and (= low 1) (eql high 1)) "argument" "arguments") n)
            (append (list :operator (%name name) :actual n :minimum low)
                    (when high (list :maximum high))))
          (return-from %check-call nil))))
    (when standard
      (let ((positional (miricl-compiler::standard-function-property operator :argument-types))
            (rest (miricl-compiler::standard-function-property operator :rest-type)))
        (loop for cell on args for index from 1 repeat 32 while (or positional rest) do
          (let ((expected (if positional (pop positional) rest))
                (actual (%argument-type (first cell) variables types)))
            (when (%incompatible-types actual expected)
              ;; Singleton types can spell the entire argument. Suppress
              ;; them before formatting the independently readable message.
              (let ((*origin* (%origin (first cell) *origin* cell))
                    (required (%preview expected))
                    (observed (when *diagnostic-values* (%preview actual))))
                (%emit-note :type-mismatch
                  (format nil "Argument ~D of ~A requires ~A~A."
                    index (%name name) required
                    (if observed (format nil ", incompatible with ~A" observed) ""))
                  (append (list :operator (%name name) :argument index :expected required)
                          (when observed (list :actual observed))))))))))))

(defun %analyze (action &optional a b c d)
  ;; Only the current lowering owns this identity table. A failed
  ;; observation supplies no evidence for a later negative conclusion.
  (let ((*macroexpand-hook* #'funcall))
    (when (plusp (svref *compilation-unit* 0))
      (decf (svref *compilation-unit* 0))
      (handler-case
        (case action
          (:alias (setf (gethash a *analysis*) b))
          (:locals
           (loop for binding in b for definition in (or (gethash (second a) *analysis*) (second a))
                 repeat 256 do (setf (gethash binding *analysis*) (list (car definition)))))
          (:bindings (%observe-bindings a b))
          (:read
           (when (and *reference-observer* (or (not b) (miricl-compiler::hir-binding-special-p b)))
             (funcall *reference-observer* :read a *origin*))
           (cond (b (let ((info (gethash b *analysis*)))
                      (if info (setf (cdr info) t) (setf (gethash b *analysis*) (cons nil t)))))
                 ((not d) (%unresolved a :variable c))))
          (:function (%unresolved a :function b))
          (:call
           (when (and *reference-observer* (not (assoc (car a) b :test #'equal)))
             (funcall *reference-observer* :call (car a) *origin*))
           (%check-call a b c d))
          (:types (%check-declarations a b c))
          (:finish (%finish-bindings)))
        (error (condition)
          (setf (svref *compilation-unit* 0) 0)
          (%secondary-error condition nil))))))
