;;;; Checked compiler boundaries. These routines must not inherit the unsafe
;;;; policy used for compiler kernels operating on validated internal records.
(in-package :miricl-compiler)

(define-condition compiler-input-error (program-error)
  ((context :initarg :context :reader compiler-error-context)
   (datum :initarg :datum :reader compiler-error-datum)
   (reason :initarg :reason :reader compiler-error-reason))
  (:report (lambda (condition stream)
    (let ((*print-circle* t) (*print-level* 4) (*print-length* 8))
      (format stream "Invalid compiler ~A: ~A."
        (compiler-error-context condition) (compiler-error-reason condition))
      (when miricl-debugger:*diagnostic-values*
        (format stream " Input: ~S" (compiler-input-summary (compiler-error-datum condition))))))))

(defun compiler-input-summary (datum)
  (declare (optimize (safety 3)))
  ;; Printer depth/length alone do not bound strings or large integers, and
  ;; printing arbitrary user objects can invoke their PRINT-OBJECT methods.
  (let ((nodes 64) (characters 512))
    (labels ((text (string)
               (let ((size (min (length string) 80 (max 0 characters))))
                 (decf characters size)
                 (if (= size (length string)) string (concatenate 'string (subseq string 0 size) "..."))))
             (walk (object depth)
               (when (or (minusp (decf nodes)) (<= characters 0) (zerop depth))
                 (return-from walk "..."))
               (cond
                 ((null object) nil)
                 ((stringp object) (text object))
                 ((symbolp object)
                  (let ((size (+ (length (symbol-name object))
                                 (if (symbol-package object) (length (package-name (symbol-package object))) 0))))
                    (if (<= size (min 80 characters))
                        (progn (decf characters (+ size 3)) object) (text (symbol-name object)))))
                 ((integerp object)
                  (decf characters 40) (if (<= (integer-length object) 128) object "<large integer>"))
                 ((floatp object) (decf characters 32) object)
                 ((characterp object) (decf characters 16) object)
                 ((consp object)
                  (let ((items nil) (tail object))
                    (dotimes (i 8)
                      (unless (and (consp tail) (> nodes 0) (> characters 0)) (return))
                      (push (walk (car tail) (1- depth)) items) (setq tail (cdr tail)))
                    ;; Preserve a dotted tail. Turning it into the last
                    ;; element would display the very shape we rejected.
                    (nreconc items (cond ((null tail) nil)
                                         ((consp tail) (list "..."))
                                         (t (walk tail (1- depth)))))))
                 ((simple-vector-p object)
                  (coerce (loop for i below (min 8 (length object)) collect (walk (svref object i) (1- depth))) 'vector))
                 (t "<object>"))))
      (walk datum 4))))

(defun compiler-input-fail (context datum reason &optional cell earlier)
  (declare (optimize (safety 3)))
  ;; At a rejecting check the syntax is still in scope. Use the actual
  ;; operand cells for repeated names, even when both names are EQ.
  (let* ((miricl-debugger::*origin*
           (when miricl-debugger::*origin*
             (miricl-debugger::%origin datum miricl-debugger::*origin* cell)))
         (miricl-debugger::*rejected-cell* cell)
         (miricl-debugger::*related-binding*
           (and miricl-debugger::*origin* earlier (miricl-debugger::%origin (car earlier) nil earlier))))
    (error 'compiler-input-error :context context :datum datum :reason reason)))

(defun compiler-list-length (object context)
  (declare (optimize (safety 3)))
  ;; Empty operand and attribute lists are frequent at checked boundaries.
  ;; They need no native-service call or multiple-value result packet.
  (when (null object) (return-from compiler-list-length 0))
  (multiple-value-bind (count native) (compiler-primitive 40 object)
    (when native
      (case count
        (-1 (compiler-input-fail context object "expected a proper list; found a dotted tail"))
        (-2 (compiler-input-fail context object "circular list"))
        (otherwise (return-from compiler-list-length count)))))
  ;; Floyd's algorithm checks both dotted tails and cycles without recursion,
  ;; allocation or relying on a declared LIST type for caller-supplied data.
  (let ((fast object) (slow object) (size 0))
    (loop
      (when (null fast) (return size))
      (unless (consp fast) (compiler-input-fail context object "expected a proper list; found a dotted tail"))
      (setq fast (cdr fast)) (incf size)
      (when (null fast) (return size))
      (unless (consp fast) (compiler-input-fail context object "expected a proper list; found a dotted tail"))
      (setq fast (cdr fast) slow (cdr slow)) (incf size)
      (when (eq fast slow) (compiler-input-fail context object "circular list")))))

(defun compiler-type-specifier (type &optional checked)
  "Validate type structure consumed by inference, without running type expanders.
Objects inside MEMBER and EQL remain literal data, including cyclic objects."
  (declare (optimize (safety 3)))
  ;; Atomic types are opaque leaves; only compound structure needs a worklist.
  (when (eq type 'satisfies)
    (compiler-input-fail "SATISFIES type" type "expected a predicate name"))
  (unless (consp type) (return-from compiler-type-specifier type))
  (let ((seen (or checked (make-hash-table :test 'eq))) (work (list (cons type nil))))
    (loop while work do
      (let* ((job (pop work)) (item (car job)))
        (when (eq item 'satisfies)
          (compiler-input-fail "SATISFIES type" item "expected a predicate name"))
        (when (consp item)
          (cond
            ((cdr job) (setf (gethash item seen) :done))
            ((eq (gethash item seen) :active)
             (compiler-input-fail "type specifier" item "circular type expression"))
            ((not (gethash item seen))
             (let ((size (compiler-list-length item "type specifier")))
               (unless (symbolp (car item))
                 (compiler-input-fail "type specifier" item "expected a symbol naming the compound type"))
               (setf (gethash item seen) :active) (push (cons item t) work)
               (case (car item)
                 ((and or values)
                  (dolist (part (cdr item)) (push (cons part nil) work)))
                 ((not cons)
                  (unless (if (eq (car item) 'not) (= size 2) (<= 1 size 3))
                    (compiler-input-fail "type specifier" item "invalid type argument count"))
                  (dolist (part (cdr item)) (push (cons part nil) work)))
                 (complex
                  (unless (<= size 2)
                    (compiler-input-fail "COMPLEX type" item "expected at most one part type"))
                  (when (= size 2) (push (cons (second item) nil) work)))
                 (function
                  (unless (<= 1 size 3)
                    (compiler-input-fail "function type" item "invalid type argument count"))
                  (when (= size 3) (push (cons (third item) nil) work)))
                 (integer
                  (unless (<= 1 size 3)
                    (compiler-input-fail "integer type" item "expected at most two interval bounds"))
                  (dolist (bound (cdr item))
                    (unless (or (eq bound '*) (integerp bound)
                                (and (consp bound) (= (compiler-list-length bound "integer type bound") 1)
                                     (integerp (car bound))))
                      (compiler-input-fail "integer type bound" bound "expected an integer, *, or (integer)"))))
                 ((signed-byte unsigned-byte)
                  (unless (and (<= 1 size 2)
                               (or (= size 1) (eq (second item) '*)
                                   (and (integerp (second item))
                                        (>= (second item) (if (eq (car item) 'signed-byte) 1 0)))))
                    (compiler-input-fail "integer type" item "invalid byte width")))
                 (mod
                  (unless (and (= size 2) (integerp (second item)) (plusp (second item)))
                    (compiler-input-fail "MOD type" item "expected a positive integer modulus")))
                 (satisfies
                  (unless (and (= size 2) (symbolp (second item)))
                    (compiler-input-fail "SATISFIES type" item "expected a single symbol naming a predicate")))
                 ((array simple-array vector)
                  (unless (<= 1 size 3)
                    (compiler-input-fail "array type" item "expected element type and optional shape"))
                  (when (and (>= size 2) (not (eq (second item) '*)))
                    (push (cons (second item) nil) work))
                  (when (= size 3)
                    (let ((shape (third item)))
                      (unless (or (eq shape '*) (and (integerp shape) (<= 0 shape)))
                        (when (eq (car item) 'vector)
                          (compiler-input-fail "vector size" shape "expected a nonnegative size or *"))
                        (compiler-list-length shape "array dimensions")
                        (dolist (axis shape)
                          (unless (or (eq axis '*) (and (integerp axis) (<= 0 axis)))
                            (compiler-input-fail "array dimension" axis "expected a nonnegative dimension or *")))))))
                 ((simple-vector string simple-string base-string simple-base-string bit-vector simple-bit-vector)
                  (unless (and (<= 1 size 2)
                               (or (= size 1) (eq (second item) '*)
                                   (and (integerp (second item)) (<= 0 (second item)))))
                    (compiler-input-fail "vector type" item "expected a nonnegative size or *")))
                 (eql
                  (unless (= size 2) (compiler-input-fail "EQL type" item "expected exactly one object"))))))))))
    type))

(defun compiler-variable-name (name context &optional cell)
  (declare (optimize (safety 3)))
  (unless (and (symbolp name) name (not (constantp name)))
    (compiler-input-fail context name "expected a nonconstant variable name" cell))
  name)

(defun compiler-function-name (name context &optional cell)
  (declare (optimize (safety 3)))
  (unless (or (symbolp name)
              (and (consp name) (= (compiler-list-length name context) 2)
                   (eq (first name) 'setf) (symbolp (second name))))
    (compiler-input-fail context name "expected a symbol or (SETF symbol)" cell))
  name)

(defun compiler-parameters (parameters patterns path environment)
  (declare (optimize (safety 3)))
  ;; Ordinary and destructuring lists use the same positions and parameter
  ;; checks. Only the latter need a worklist. Each job remembers its ancestor
  ;; cells so a shared sublist is not mistaken for circular syntax.
  (let ((mode :required) (seen nil) (markers nil)
        (context (if patterns "macro lambda list" "lambda list"))
        (role (if patterns "macro parameter" "lambda parameter"))
        (first parameters))
    ;; Do not expand a generalized place here. The SETF expander can
    ;; itself use DESTRUCTURING-BIND while bootstrapping the validator.
    (labels ((enqueue (cell ancestors)
               (rplaca patterns (cons (cons cell ancestors) (car patterns))))
             (variable (cell &optional allow-pattern)
               (let ((name (first cell)))
                 (cond
                   ((and patterns allow-pattern (listp name))
                    (when name (enqueue cell path)))
                   (t
                    (compiler-variable-name name role cell)
                    (when (member name lambda-list-keywords)
                      (compiler-input-fail role name "lambda-list keyword is not a parameter name" cell))
                    ;; Auxiliary bindings are sequential and may shadow.
                    (unless (eq mode :aux)
                      (if patterns (enqueue cell nil)
                          (let ((earlier (assoc name seen)))
                            (when earlier (compiler-input-fail role name "duplicate parameter name" cell earlier))
                            (push cell seen))))))))
             (marker-variable (cell allow-pattern)
               (unless (consp parameters)
                 (compiler-input-fail context (car cell) "expected a parameter after this keyword" cell))
               (variable parameters allow-pattern)
               (pop parameters)))
      ;; The source evaluator runs this for each macro definition during
      ;; bootstrap. Keep the large body out of the LOOP syntax cache.
      (do (cell parameter) ((atom parameters))
        (setq cell parameters parameter (pop parameters))
        (when patterns
          (when (member cell path :test #'eq)
            (compiler-input-fail context first "circular destructuring syntax" cell))
          (push cell path))
        (cond
          ((member parameter lambda-list-keywords)
           (let ((earlier (assoc parameter markers)))
             (when earlier
               (compiler-input-fail context parameter "repeated lambda-list keyword" cell earlier)))
           (case parameter
             (&whole
              (unless (and patterns (eq first cell))
                (compiler-input-fail context parameter "&WHOLE must start a destructuring list" cell))
              (marker-variable cell t))
             (&environment
              (unless environment
                (compiler-input-fail context parameter "&ENVIRONMENT requires an outer macro lambda list" cell))
              (marker-variable cell nil))
             (&optional (unless (eq mode :required)
                          (compiler-input-fail context parameter "misplaced &OPTIONAL" cell))
                        (setq mode :optional))
             ((&rest &body)
              (unless (and (or patterns (eq parameter '&rest)) (member mode '(:required :optional)) (consp parameters))
                (compiler-input-fail context parameter "expected one rest parameter before &KEY or &AUX" cell))
              (marker-variable cell t) (setq mode :after-rest))
             (&key (unless (member mode '(:required :optional :after-rest))
                     (compiler-input-fail context parameter "misplaced &KEY" cell))
                   (setq mode :key))
             (&allow-other-keys (unless (eq mode :key)
                                  (compiler-input-fail context parameter "misplaced &ALLOW-OTHER-KEYS" cell))
                                (setq mode :after-keys))
             (&aux (setq mode :aux))
             (otherwise (compiler-input-fail context parameter "invalid lambda-list keyword" cell)))
           (push cell markers))
          ((member mode '(:after-rest :after-keys))
           (compiler-input-fail context parameter "unexpected parameter after &REST or &ALLOW-OTHER-KEYS" cell))
          ((or (symbolp parameter) (and patterns (eq mode :required)))
           (variable cell (eq mode :required)))
          (t
           (let ((size (compiler-list-length parameter role)))
             (unless (and (not (eq mode :required)) (<= 1 size (if (eq mode :aux) 2 3)))
               (compiler-input-fail role parameter "invalid parameter specification" cell))
             (let ((name (first parameter)))
               (if (and (eq mode :key) (consp name))
                   (progn
                     (unless (and (= (compiler-list-length name "keyword parameter") 2) (symbolp (first name)))
                       (compiler-input-fail "keyword parameter" name "expected (keyword-name variable)" parameter))
                     (variable (cdr name) t))
                   (variable parameter (not (eq mode :key)))))
             (when (= size 3) (variable (cddr parameter)))))))
      (when parameters
        (unless (and patterns (member mode '(:required :optional)) (symbolp parameters))
          (compiler-input-fail context parameters "invalid dotted rest parameter"))
        (variable (list parameters)))
      (when patterns
        (rplacd patterns (nreconc (car patterns) (cdr patterns)))
        (rplaca patterns nil)))
    t))

(defun compiler-lambda-list (parameters)
  (declare (optimize (safety 3)))
  (compiler-list-length parameters "lambda list")
  (compiler-parameters parameters nil nil nil))

(defun compiler-macro-parameters (parameters &optional (environment t))
  (declare (optimize (safety 3)))
  ;; Visit variable cells in written order, including across nested
  ;; patterns. Never descend into default forms or literal data here.
  (let ((patterns (list nil)) (seen nil))
    (compiler-parameters parameters patterns nil environment)
    (loop while (cdr patterns) do
      (let* ((job (second patterns)) (cell (car job)) (name (car cell)))
        (rplacd patterns (cddr patterns))
        (if (cdr job)
            (compiler-parameters name patterns (cdr job) nil)
            (let ((earlier (assoc name seen)))
              (when earlier (compiler-input-fail "macro parameter" name "duplicate parameter name" cell earlier))
              (push cell seen))))))
  parameters)

(defun compiler-declaration-body (body)
  ;; In a function body one string can separate leading declarations.
  ;; A final string is an expression. The caller has checked the spine.
  ;; Preserve the source and inspect only the head of each DECLARE here.
  (let ((tail body))
    (loop while (and (consp (car tail)) (eq (caar tail) 'declare)) do (pop tail))
    (if (and (cdr tail) (stringp (car tail)))
        (values (if (eq body tail) (cdr tail) (nconc (ldiff body tail) (cdr tail)))
                (car tail))
        body)))

(defun compiler-body (body &optional documented)
  (declare (optimize (safety 3)))
  (compiler-list-length body "body")
  (when documented (setq body (compiler-declaration-body body)))
  (loop while (and (consp (first body)) (eq (caar body) 'declare)) do
    (compiler-list-length (first body) "DECLARE form")
    (dolist (declaration (cdar body))
      (unless (consp declaration)
        (compiler-input-fail "declaration" declaration "expected (declaration-name ...) or (type-specifier variables...)"))
      (compiler-list-length declaration "declaration")
      ;; TYPE also permits the shorthand (typespec var*), including compound
      ;; types and class objects. Symbol declaration identifiers may be opaque
      ;; extensions, so inspect only unambiguous nonsymbol type specifiers here.
      (unless (symbolp (first declaration))
        (unless (or (consp (first declaration)) (typep (first declaration) 'class))
          (compiler-input-fail "declaration" declaration "expected a declaration name or type specifier"))
        (compiler-type-specifier (first declaration))
        (dolist (name (cdr declaration)) (compiler-variable-name name "TYPE declaration variable")))
      (case (first declaration)
        ((start-block end-block)
         (compiler-input-fail "block declaration" declaration "only valid as a global proclamation"))
        (special
         (dolist (name (cdr declaration)) (compiler-variable-name name "SPECIAL declaration")))
        (type
         (unless (cdr declaration) (compiler-input-fail "TYPE declaration" declaration "missing type specifier"))
         (compiler-type-specifier (second declaration))
         (dolist (name (cddr declaration)) (compiler-variable-name name "TYPE declaration variable")))
        ((inline notinline)
         (dolist (name (cdr declaration)) (compiler-function-name name "function declaration")))
        (dynamic-extent
         (dolist (name (cdr declaration))
           (if (consp name)
               (progn
                 (unless (and (= (compiler-list-length name "DYNAMIC-EXTENT function") 2)
                              (eq (first name) 'function))
                   (compiler-input-fail "DYNAMIC-EXTENT declaration" name
                     "expected a variable or (FUNCTION function-name)"))
                 (compiler-function-name (second name) "DYNAMIC-EXTENT function"))
               (compiler-variable-name name "DYNAMIC-EXTENT variable"))))
        (ftype
         (unless (cdr declaration) (compiler-input-fail "FTYPE declaration" declaration "missing function type"))
         (compiler-type-specifier (second declaration))
         (dolist (name (cddr declaration)) (compiler-function-name name "FTYPE declaration name"))))
      (when (eq (first declaration) 'optimize)
        (dolist (quality (cdr declaration))
          (unless (or (symbolp quality)
                      (and (consp quality) (= (compiler-list-length quality "optimization quality") 2)
                           (symbolp (first quality)) (typep (second quality) '(integer 0 3))))
            (compiler-input-fail "optimization quality" quality "expected a quality name or (name level), with level from 0 through 3")))))
    (setq body (cdr body)))
  ;; Any remaining string is executable, including a second string in
  ;; a function body. Reject a misplaced DECLARE before running callbacks.
  (when (and (stringp (car body)) (consp (cadr body)) (eq (caadr body) 'declare))
    (compiler-input-fail "body" (cadr body) "declaration after an executable string"))
  t)

(defun compiler-source-form (form)
  (declare (optimize (safety 3)))
  ;; Inspect only syntax consumed here. In particular, quoted objects and
  ;; macro arguments can contain arbitrary data, including dotted/cyclic data.
  (when (consp form)
    (let ((size (compiler-list-length form "source form")) (operator (first form)))
      (unless (or (symbolp operator) (consp operator))
        (compiler-input-fail "operator" operator "expected a function name or lambda expression"))
      (case operator
        (miricl::%%case-form
         (unless (>= size 3)
           (compiler-input-fail "CASE form" form "expected a mode and key form"))
         (unless (typep (second form) '(integer 0 5))
           (compiler-input-fail "CASE form" form "expected a mode from 0 through 5"))
         (dolist (clause (cdddr form))
           (when (zerop (compiler-list-length clause "CASE clause"))
             (compiler-input-fail "CASE clause" clause "expected a key and optional body"))
           ;; CASE, ECASE and CCASE allow a list of keys. Each key is data.
           (when (and (member (second form) '(0 2 4)) (consp (first clause)))
             (compiler-list-length (first clause) "CASE keys"))))
        ((quote go)
         (unless (= size 2) (compiler-input-fail "source form" form "expected exactly one argument")))
        (function
         (unless (= size 2)
           (compiler-input-fail "FUNCTION form" form "expected a function name or lambda expression"))
         (let ((name (second form)))
           (if (and (consp name) (eq (car name) 'lambda))
               (compiler-source-form name)
               (compiler-function-name name "FUNCTION name" (cdr form)))))
        (if (unless (<= 3 size 4)
              (compiler-input-fail "IF form" form
                (case size
                  (1 "missing test and consequent")
                  (2 "missing consequent after the test")
                  (t "expected a test, consequent and at most one alternative")))))
        (the (unless (= size 3) (compiler-input-fail "THE form" form "expected a type and a value form"))
             (compiler-type-specifier (second form)))
        (load-time-value
         (unless (and (<= 2 size 3) (member (third form) '(nil t)))
           (compiler-input-fail "LOAD-TIME-VALUE form" form "expected a form and optional boolean read-only flag")))
        (lambda
         (unless (>= size 2) (compiler-input-fail "lambda expression" form "missing lambda list"))
         (compiler-lambda-list (second form)) (compiler-body (cddr form) t))
        (defun
         (unless (>= size 3) (compiler-input-fail "DEFUN form" form "expected a name, lambda list and body"))
         (compiler-function-name (second form) "function name" (cdr form))
         (compiler-lambda-list (third form)) (compiler-body (cdddr form) t))
        ((let let*)
         (unless (>= size 2) (compiler-input-fail "binding form" form "missing binding list"))
         (compiler-list-length (second form) "binding list")
         (let ((names nil))
           (loop for tail on (second form) for binding = (car tail) do
             (let ((name binding))
               (when (consp binding)
                 (unless (<= 1 (compiler-list-length binding "binding") 2)
                   (compiler-input-fail "binding" binding "expected a variable and optional initializer"))
                 (setq name (first binding)))
               (compiler-variable-name name "binding" (if (consp binding) binding tail))
               (when (and (eq operator 'let) (member name names))
                 (let ((earlier (loop for prior on (second form) for item = (car prior)
                                      when (eq name (if (consp item) (car item) item))
                                        return (if (consp item) item prior))))
                   (compiler-input-fail "LET binding" name "duplicate variable name"
                                        (if (consp binding) binding tail) earlier)))
               (push name names))))
         (compiler-body (cddr form)))
        (multiple-value-bind
         (unless (>= size 3)
           (compiler-input-fail "MULTIPLE-VALUE-BIND form" form "expected variables and a value form"))
         (compiler-list-length (second form) "MULTIPLE-VALUE-BIND variables")
         (let ((names nil))
           (loop for cell on (second form) for name = (car cell) do
             (compiler-variable-name name "MULTIPLE-VALUE-BIND variable" cell)
             (let ((earlier (assoc name names)))
               (when earlier
                 (compiler-input-fail "MULTIPLE-VALUE-BIND variables" name "duplicate variable name" cell earlier)))
             (push cell names)))
         (compiler-body (cdddr form)))
        ((flet labels)
         (unless (>= size 2) (compiler-input-fail "local functions" form "missing definition list"))
         (compiler-list-length (second form) "local function definitions")
         (let ((names nil))
           (dolist (definition (second form))
             (unless (>= (compiler-list-length definition "local function definition") 2)
               (compiler-input-fail "local function definition" definition "expected a name, lambda list and body"))
             (compiler-function-name (first definition) "local function name" definition)
             (when (member (first definition) names :test #'equal)
               (compiler-input-fail "local function definition" definition "duplicate function name"))
             (push (first definition) names)
             (compiler-lambda-list (second definition)) (compiler-body (cddr definition) t)))
         (compiler-body (cddr form)))
        ((macrolet symbol-macrolet)
         (unless (>= size 2) (compiler-input-fail "local macro form" form "missing bindings"))
         (compiler-list-length (second form) "local macro bindings")
         (dolist (definition (second form))
           (let ((count (compiler-list-length definition "local macro definition")))
             (unless (and (if (eq operator 'macrolet) (>= count 2) (= count 2))
                          (symbolp (first definition)))
               (compiler-input-fail "local macro definition" definition "invalid definition")))
           (when (eq operator 'macrolet)
             (compiler-macro-parameters (second definition)) (compiler-body (cddr definition) t)))
         (compiler-body (cddr form)))
        (locally (compiler-body (cdr form)))
        (setq
         (unless (oddp size) (compiler-input-fail "SETQ form" form "expected variable/value pairs"))
         (loop for pairs on (cdr form) by #'cddr do (compiler-variable-name (first pairs) "SETQ variable" pairs)))
        (block
         (unless (and (>= size 2) (symbolp (second form)))
           (compiler-input-fail "BLOCK form" form "expected a block name followed by body forms")))
        (return-from
         (unless (and (<= 2 size 3) (symbolp (second form)))
           (compiler-input-fail "RETURN-FROM form" form "expected a block name and optional value")))
        ((catch unwind-protect multiple-value-prog1 multiple-value-call)
         (unless (>= size 2) (compiler-input-fail "source form" form "missing required argument")))
        ((throw progv)
         (unless (and (>= size 3) (or (eq operator 'progv) (= size 3)))
           (compiler-input-fail "source form" form "expected two arguments before any body forms"))))))
  form)
