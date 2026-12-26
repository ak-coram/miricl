;;;; Check CL syntax at known expression positions. Literal keys, places,
;;;; parameter names and binding specifications are never evaluated.
(in-package #:miricl-lsp)

(defun structure-symbol (site)
  (multiple-value-bind (owner name) (lint-symbol site)
    (when (and owner name) (cons owner name))))

(defun repeated-name-p (id seen)
  (when (and id seen)
    (if (gethash id seen) t (progn (setf (gethash id seen) t) nil))))

(defun non-symbol-site-p (site)
  (case (node-kind site)
    (:atom (decimal-constant (atom-text site)))
    (:list (parts site))
    ((:string :vector :function) t)))

(defun invalid-function-name-p (site)
  ;; A generalized function name is (SETF symbol). Skip an uncertain
  ;; reader form or unresolved package spelling.
  (if (eq (node-kind site) :list)
      (let ((items (lint-list-items site)))
        (and items
             (or (not (second items)) (cddr items) (non-symbol-site-p (second items))
                 (and (structure-symbol (first items)) (not (eq 'setf (standard-token (first items))))))))
      (non-symbol-site-p site)))

(defun constant-name-p (id)
  ;; Only ask about standard symbols. A live user's constants may differ
  ;; from the source being edited, and a failed FIND-SYMBOL also returns NIL.
  (or (equal (car id) "KEYWORD")
      (and (equal (car id) "COMMON-LISP")
           (multiple-value-bind (symbol status) (find-symbol (cdr id) (symbol-package 'cons))
             (and (eq status :external) (constantp symbol))))))

(defun lint-variable-site (site mode &optional seen)
  (let* ((kind (node-kind site)) (id (structure-symbol site)))
    (cond
      ((or (and (eq kind :list) (null (parts site))) (constant-name-p id))
       (lint-finding site "constant-variable"
         (if (member mode '(:place :assignment))
             "A constant variable cannot be assigned." "A constant variable cannot be bound.")))
      ((or (member kind '(:string :vector)) (decimal-constant (atom-text site))
           (and (eq kind :list) (not (eq mode :place))))
       (if (member mode '(:assignment :place))
           (lint-finding site "invalid-assignment"
             (if (eq mode :place) "Expected a place to assign."
                 "Expected a variable name. Use SETF for generalized places."))
           (lint-finding site "invalid-binding" "Expected a variable name.")))
      ((repeated-name-p id seen)
       (if (eq mode :parameter)
           (lint-finding site "duplicate-parameter" "This parameter name already occurs in the lambda list.")
           (lint-finding site "duplicate-binding" "This variable already has a binding in the same list."))))))

(defun lint-parameter-bindings (items seen)
  ;; The ordinary grammar has already validated each group. In
  ;; a renamed keyword parameter only the second name binds a variable.
  (dolist (item items)
    (case (lint-parameter-kind item t)
      (&aux (setf seen nil)) ; sequential bindings can shadow
      (:variable (lint-variable-site item :parameter seen))
      (:group
       (let* ((group (parts item)) (var (first group)))
         (lint-variable-site (if (parts var) (second (parts var)) var) :parameter seen)
         (when (third group) (lint-variable-site (third group) :parameter seen)))))))

(defun lint-ordinary-bindings (parameters)
  (when (consp (lint-parameters parameters))
    (let ((items (parts parameters)))
      (lint-parameter-bindings items (and (cdr items) (make-hash-table :test 'equal))))
    t))

(defun invalid-list-p (site)
  ;; A dispatch form or a reader abbreviation can stand for a list. A
  ;; dotted list with a list tail can also be perfectly valid source.
  (or (member (node-kind site) '(:string :vector))
      (and (atom-text site)
           (multiple-value-bind (owner name) (lint-symbol site)
             (and owner (not (equal name "NIL")))))))

(defun lint-slot-binding (op binding spec seen)
  (let ((slot (eq op 'with-slots)))
    (cond
      ((and slot (atom-text binding)) (lint-variable-site binding :binding seen))
      ((or (invalid-list-p binding) (lint-empty-list-p binding)
           (and spec (or (not (second spec)) (cddr spec))))
       (lint-finding binding "invalid-binding"
         (if slot "Expected a slot name or (variable slot-name)." "Expected a variable and an accessor name.")))
      ((not spec) nil)
      ((if slot (non-symbol-site-p (second spec)) (invalid-function-name-p (second spec)))
       (lint-finding (second spec) "invalid-binding"
         (if slot "A slot name must be a symbol." "Expected an accessor function name.")))
      (t (lint-variable-site (first spec) :binding seen)))))

(defun lint-binding-list (op site)
  (when (invalid-list-p site)
    (lint-finding site "invalid-binding" "Expected a list of bindings."))
  (let* ((bindings (lint-list-items site))
         (seen (when (and (cdr bindings) (member op '(let do prog multiple-value-bind symbol-macrolet
                                                      with-slots with-accessors)))
                 (make-hash-table :test 'equal))))
    (loop for binding in bindings
          for spec = (lint-list-items binding) do
      (cond
        ((member op '(with-slots with-accessors)) (lint-slot-binding op binding spec seen))
        ((member op '(multiple-value-bind multiple-value-setq))
         (lint-variable-site binding (if (eq op 'multiple-value-setq) :assignment :binding) seen))
        ((member op '(flet labels macrolet symbol-macrolet))
         (when (or spec (invalid-list-p binding) (lint-empty-list-p binding))
           (cond ((eq op 'symbol-macrolet)
                  (if (and (second spec) (not (cddr spec)))
                      (lint-variable-site (first spec) :binding seen)
                      (lint-finding binding "invalid-binding" "Expected a symbol and its expansion.")))
                 ((or (null (second spec)) (invalid-list-p (second spec)))
                  (lint-finding binding "invalid-binding" "Expected a local name followed by a lambda list.")))))
        (spec
         (cond ((member op '(do do*))
                (if (cdddr spec)
                    (lint-finding binding "invalid-binding" "Expected a variable and optional initial and step forms.")
                    (lint-variable-site (first spec) :binding seen)))
               ((cddr spec)
                (lint-finding binding "invalid-binding" "Expected a variable and at most one initial value."))
               (t (lint-variable-site (first spec) :binding seen))))
        ((not (parts binding)) (lint-variable-site binding :binding seen))))))

(defun lint-assignments (op args)
  (let ((mode (if (member op '(setq psetq)) :assignment :place)))
    (loop for tail on args by #'cddr do
      (if (cdr tail)
          (lint-variable-site (first tail) mode)
          (lint-finding (first tail) "invalid-assignment" "Missing value for this assignment.")))))

(defun literal-key (doc site)
  ;; Use EQL identities only. For example, two strings with the same
  ;; contents need not denote the same object. Avoid conflating unparsed
  ;; numbers with escaped symbols that happen to spell those numbers.
  (case (node-kind site)
    (:atom
     (let ((text (node-text site)))
       (or (decimal-constant text)
           (unless (or (digit-char-p (char text 0))
                       (and (find (char text 0) "+-.") (find-if #'digit-char-p text)))
             (structure-symbol site)))))
    (:list (unless (parts site) '("COMMON-LISP" . "NIL")))
    (:opaque
     (let ((start (node-start site)) (text (document-text doc)))
       (when (and (= (- (node-end site) start) 3)
                  (string= "#\\" text :start2 start :end2 (+ start 2)))
         (char text (+ start 2)))))))

(defun cond-test-value (doc test)
  ;; Return :TRUE, :FALSE or NIL (unknown). A backquote is also scanned as
  ;; :QUOTED and can contain arbitrary computations.
  (let* ((quoted (and (eq (node-kind test) :quoted)
                      (char= (char (document-text doc) (node-start test)) #\')))
         (site (if quoted (first (parts test)) test))
         (key (literal-key doc site)))
    (cond ((equal key '("COMMON-LISP" . "NIL")) :false)
          ((or (equal key '("COMMON-LISP" . "T"))
               (and (consp key) (equal (car key) "KEYWORD"))
               (numberp key) (characterp key) (member (node-kind site) '(:string :vector))
               (and quoted (or key (eq (node-kind site) :list)))) :true))))

(defun lint-conditional-clauses (doc op clauses)
  (let* ((keys (member op '(case ecase ccase)))
         (seen (when keys (make-hash-table :test 'equal)))
         (always nil))
    (flet ((record-key (site id)
             (when (repeated-name-p id seen)
               (lint-finding site "duplicate-case-key" "This key already occurs earlier in the same dispatch."))))
      (loop for tail on clauses
            for clause = (first tail) for test = (first (lint-list-items clause)) do
        (cond
          ((not test)
           (when (or (invalid-list-p clause) (lint-empty-list-p clause))
             (lint-finding clause "invalid-clause" "Expected a nonempty clause.")))
          (always
           (lint-finding clause "unreachable-clause" "An earlier clause always matches.")
           (return))
          ((eq op 'cond)
           (case (cond-test-value doc test)
             (:true (setf always t))
             (:false (lint-finding test "unreachable-clause" "This COND test is always false."))))
          (t
           (let* ((id (literal-key doc test))
                  (universal (equal id '("COMMON-LISP" . "T"))))
             (cond
               ((equal id '("COMMON-LISP" . "NIL"))
                (lint-finding test "unreachable-clause"
                  (if keys "This key list is empty. Use (NIL) to match NIL." "No value has type NIL.")))
               ;; ECASE and CCASE treat both symbols as ordinary keys.
               ((and (member op '(case typecase))
                     (or universal (equal id '("COMMON-LISP" . "OTHERWISE"))))
                (when (cdr tail)
                  (lint-finding test "invalid-clause" "The default clause must come last.")))
               (keys
                (if (eq (node-kind test) :list)
                    (dolist (site (lint-list-items test)) (record-key site (literal-key doc site)))
                    (record-key test id)))
               (universal (setf always t))))))))))

(defun lint-tags (doc body)
  ;; TAGBODY identifies tags before macro expansion. A nested TAGBODY has
  ;; its own namespace, and GO can also refer to an outer tag.
  (let ((seen nil))
    (loop for site in body
          when (or (atom-text site) (and (eq (node-kind site) :list) (not (parts site)))) do
      (unless seen (setf seen (make-hash-table :test 'equal)))
      (when (repeated-name-p (literal-key doc site) seen)
        (lint-finding site "duplicate-tag" "This tag already occurs in the same body.")))))

(defun lint-structure (doc op args head)
  ;; The caller has resolved the operator and ruled out uncertain tails.
  ;; Test only the first few cells, even for very long bodies.
  (let ((error
          (case op
            (if (unless (and (second args) (not (cdddr args))) "a test, a consequent and an optional alternative"))
            ((quote function go multiple-value-list) (unless (and args (not (cdr args))) "exactly one argument"))
            ((throw nth-value multiple-value-setq the) (unless (and (second args) (not (cddr args))) "exactly two arguments"))
            (return (when (cdr args) "at most one result form"))
            (return-from (unless (and args (not (cddr args))) "a block name and an optional result form"))
            ((block catch unwind-protect when unless prog1 multiple-value-call multiple-value-prog1
              case ecase ccase typecase etypecase ctypecase)
             (unless args "at least one argument"))
            ((prog2 progv do do* multiple-value-bind destructuring-bind defun with-slots with-accessors)
             (unless (second args) "at least two arguments"))
            ((let let* prog prog* flet labels macrolet symbol-macrolet dolist dotimes lambda)
             (unless args "a binding list")))))
    (when error
      (lint-finding head "invalid-form" (format nil "~A expects ~A." (atom-text head) error))
      (return-from lint-structure)))
  (case op
    (defgeneric (lint-generic-definition args head))
    (defmethod (lint-method-definition args head))
    ((setq psetq setf psetf) (lint-assignments op args))
    ((let let* prog prog* do do* multiple-value-bind multiple-value-setq flet labels macrolet
      symbol-macrolet with-slots with-accessors)
     (lint-binding-list op (first args))
     (cond ((member op '(do do*))
            (when (or (invalid-list-p (second args)) (lint-empty-list-p (second args)))
              (lint-finding (second args) "invalid-clause" "Expected a termination clause with an end test."))
            (lint-tags doc (cddr args)))
           ((member op '(prog prog*)) (lint-tags doc (cdr args)))))
    ((dolist dotimes)
     (let* ((site (first args)) (spec (lint-list-items site)))
       (cond ((and (second spec) (null (cdddr spec))) (lint-variable-site (first spec) :binding))
             ((or spec (invalid-list-p site) (lint-empty-list-p site))
              (lint-finding site "invalid-binding" "Expected a variable, an iteration form and an optional result."))))
     (lint-tags doc (cdr args)))
    (tagbody (lint-tags doc args))
    (cond (lint-conditional-clauses doc op args))
    ((case ecase ccase typecase etypecase ctypecase) (lint-conditional-clauses doc op (cdr args)))))
