;;;; Lexical scope and reusable region summaries for clj-kondo.
(in-package #:miricl-lsp)

(defparameter *kondo-check* (miriclj::read-var "miriclj.kondo.analysis/check"))

;; The hash table holds the innermost definition. A scope marker is a
;; tail of STACK, so restoring the previous bindings takes work linear
;; in the number introduced, even for long sequential binding vectors.
(defstruct lint-name name site rule owner parent source arities previous used index kind)
;; COUNT is the call arity, NIL for a callback of unknown arity, or
;; :VALUE for an ordinary reference. Only applications can depend on
;; how the operator's definition affects interpretation of OPERANDS.
(defstruct lint-lookup mode key node count operands)
(defstruct lint-scope session doc results stack pending definition directives origin reads signatures lookups
  navigation refer-all all-dependencies
  (providers (make-hash-table :test 'equal))
  (names (make-hash-table :test 'equal))
  (vars (make-hash-table :test 'equal))
  (excluded (make-hash-table :test 'equal))
  (requires (make-hash-table :test 'equal))
  (aliases (make-hash-table :test 'equal))
  (imports (make-hash-table :test 'equal))
  (namespace "user") ambiguous)

(defun lint-report (rule name &optional detail fixed minimum)
  (checkpoint)
  (let ((report (miriclj::invoke-value-1
                 *kondo-check* (miriclj::vector-value (list rule name detail fixed minimum)))))
    (when (and (miriclj::kindp report :vector) (= (miriclj::value-count report) 3))
      (miriclj::data-items report))))

(defun lint-check (scope site rule name &optional detail fixed minimum)
  (when (and (not (lint-scope-navigation scope)) site (not (node-lint-ignore site)))
    (let ((report (lint-report rule name detail fixed minimum)))
      (when report
        (push (list* (node-start site) (node-end site) report) (lint-scope-results scope))))))

(defun lint-unresolved (scope head rule)
  ;; The default rules report only the first occurrence. Defer that
  ;; decision until findings from all regions and ignores are merged.
  (push (list (node-start head) (node-end head) :unresolved rule (atom-text head))
        (lint-scope-results scope)))

(defun lint-unused (scope entry)
  (let ((name (lint-name-name entry)) (rule (lint-name-rule entry)))
    (when (and rule (not (lint-name-used entry))
               (not (and (member rule '("binding" "private") :test #'equal)
                         (eql 0 (position #\_ name)))))
      (lint-check scope (lint-name-site entry) rule name (lint-name-owner entry)))))

(defun lint-use (scope entry)
  (when (and entry (not (eq entry (lint-scope-definition scope)))
             (not (eq (lint-name-used entry) (or (lint-scope-origin scope) t))))
    (setf (lint-name-used entry) (or (lint-scope-origin scope) t))
    (when (lint-name-index entry)
      ;; Record the signature at entry to the region. Declarations in
      ;; this region acquire their signatures as we walk the forms.
      (let ((site (lint-name-site entry)))
        (push (cons (lint-name-index entry)
                    (unless (and site (eq (node-displacement site) (lint-scope-origin scope)))
                      (lint-name-arities entry)))
              (lint-scope-reads scope))))
    (when (lint-name-parent entry) (lint-use scope (lint-name-parent entry))))
  entry)

(defun record-lint-signature (scope entry signature)
  (setf (lint-name-arities entry) signature)
  (when (and signature (lint-name-index entry))
    (push (cons (lint-name-index entry) signature) (lint-scope-signatures scope))))

(defun lint-reference (scope name)
  (when (and name (plusp (length name)))
    (let ((slash (miriclj::namespace-separator name)))
      (cond
        ((eql (char name 0) #\:)
         ;; A single colon spells a literal namespace, even if an alias
         ;; of the same name exists.
         (when (and slash (> slash 2) (eql (char name 1) #\:))
           (lint-use scope (gethash (subseq name 2 slash) (lint-scope-aliases scope)))))
        (slash
         (let* ((prefix (subseq name 0 slash))
                (alias (gethash prefix (lint-scope-aliases scope))))
           (lint-use scope (or alias (gethash prefix (lint-scope-requires scope))
                               (gethash prefix (lint-scope-imports scope))))
           ;; A qualified Var bypasses lexical shadowing.
           (when (equal (if alias (atom-text (lint-name-site alias)) prefix) (lint-scope-namespace scope))
             (lint-use scope (gethash (subseq name (1+ slash)) (lint-scope-vars scope))))))
        (t
         (let ((entry (gethash name (lint-scope-names scope))))
           (unless entry
             (let ((class (if (char= (char name (1- (length name))) #\.)
                              (subseq name 0 (1- (length name))) name)))
               (lint-use scope (gethash class (lint-scope-imports scope)))))
           ;; A bare JS alias denotes the namespace object, including
           ;; when passed to a dynamic property or method lookup.
           (lint-use scope (or entry
                               (let ((alias (gethash name (lint-scope-aliases scope))))
                                 (when (and alias (not (atom-text (lint-name-site alias)))) alias))))))))))

(defun lint-references (scope node &optional quoted)
  ;; Unknown macros may introduce bindings and rearrange their arguments.
  ;; Count possible references without interpreting any list as a call.
  ;; Possible uses suppress lint warnings but are not navigation targets.
  (when (lint-scope-navigation scope) (return-from lint-references))
  (let ((name (atom-text node)))
    (when (and name (or (not quoted) (eql (char name 0) #\:)))
      (lint-reference scope name)))
  (dolist (meta (node-metadata node)) (lint-references scope meta))
  (let ((text (document-text (lint-scope-doc scope))) (start (node-start node)))
    (when (and (eq (node-kind node) :quoted) (char= (char text start) #\'))
      (setf quoted t))
    (when (and (eq (node-kind node) :opaque) (parts node)
               (<= (+ start 3) (node-end node))
               (string= "#::" text :start2 start :end2 (+ start 3)))
      (let ((end (node-start (first (parts node)))))
        (when (> end (+ start 3))
          (lint-use scope (gethash (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                 (subseq text (+ start 3) end))
                                   (lint-scope-aliases scope)))))))
  (dolist (child (parts node)) (lint-references scope child quoted)))

(defun lint-require (scope spec op)
  (multiple-value-bind (lib filters) (library-spec (lint-scope-doc scope) spec op)
    (unless lib (setf (lint-scope-ambiguous scope) t))
    (let* ((items (parts lib)) (head (or (first items) lib))
           (module (source-string head)) (name (or (atom-text head) module)))
      (when (and name (not (node-lint-ignore spec)) (not (node-lint-ignore head)))
        (let* ((required (lint-scope-requires scope))
               ;; A string module and a Clojure namespace with the same
               ;; spelling have independent exports and aliases.
               (lookup (if module (cons :module name) name))
               (previous (gethash lookup required))
               (entry (or previous (make-lint-name :name name :site head :rule "require")))
               (simple t))
          (if previous
              (lint-check scope head "duplicate" name (lint-name-name previous))
              (progn (push entry (lint-scope-pending scope)) (setf (gethash lookup required) entry)))
          (when (eq (first filters) :all)
            (pushnew (cons name filters) (lint-scope-refer-all scope) :test #'equal)
            (lint-use scope entry))
          (loop for (key value) on (rest items) by #'cddr
                for option = (atom-text key) for alias = (atom-text value) while value do
            (cond
              ((and alias (or (equal option ":as") (and (not module) (equal option ":as-alias"))))
               (let ((old (gethash alias (lint-scope-aliases scope))))
                 (when old (lint-check scope value "alias" alias name (lint-name-name old)))
                 (setf (gethash alias (lint-scope-aliases scope)) entry))
               (when (equal option ":as") (setf simple nil)))
              ((if filters (equal option ":only") (member option '(":refer" ":default") :test #'equal))
               (when (equal alias ":all")
                 (if module (setf (lint-scope-ambiguous scope) t)
                     (pushnew (list name) (lint-scope-refer-all scope) :test #'equal))
                 (lint-use scope entry))
               (let ((seen (make-hash-table :test 'equal)))
                 (dolist (site (if (equal option ":default") (list value) (parts value)))
                   (let* ((source (atom-text site)) (local (and source (import-local-name source filters)))
                          (old (gethash local seen)))
                     (cond
                       (old (lint-check scope site "duplicate-refer" local old))
                       (local
                        (let ((var (make-lint-name :name local :source source :site site :owner name :parent entry
                                                   :kind (when module :module)
                                                   :rule (unless (equal option ":default") "refer"))))
                          (setf simple nil (gethash local seen) local
                                (gethash local (lint-scope-names scope)) var)
                          (push var (lint-scope-pending scope)))))))))
              ;; Unsupported options can rename or implicitly use a Var.
              ((not filters) (setf (lint-scope-ambiguous scope) t))))
          (when (or simple (and (not module) (or (equal name "clojure.core") (equal name (lint-scope-namespace scope)))))
            (lint-use scope entry)))))))

(defun lint-import (scope spec)
  (unless (node-lint-ignore spec)
    (flet ((record (site name owner)
             (when (and owner name)
               (let ((entry (make-lint-name :name name :site site :owner owner :rule "import")))
                 (push entry (lint-scope-pending scope))
                 (setf (gethash name (lint-scope-imports scope)) entry)))))
      (let* ((name (atom-text spec)) (dot (and name (position #\. name :from-end t))))
        (if dot (record spec (subseq name (1+ dot)) (subseq name 0 dot))
            (dolist (site (cdr (parts spec)))
              (record site (atom-text site) (atom-text (first (parts spec))))))))))

(defun lint-bind (scope site name &optional arities silent)
  (when (and name (plusp (length name)) (not (char= #\: (char name 0)))
             (not (find #\/ name)) (not (equal name "&"))
             (not (digit-char-p (char name 0))))
    (let* ((table (lint-scope-names scope))
           (entry (make-lint-name :name name :site site :arities arities :kind :local
                                  :rule (unless silent "binding") :previous (gethash name table))))
      (setf (gethash name table) entry)
      (when (and site (lint-scope-navigation scope))
        (index-local scope site name))
      (push entry (lint-scope-stack scope)))))

(defun lint-unbind (scope marker)
  (loop until (eq marker (lint-scope-stack scope))
        do (let ((entry (pop (lint-scope-stack scope))))
             (setf (gethash (lint-name-name entry) (lint-scope-names scope)) (lint-name-previous entry))
             (lint-unused scope entry))))

(defun lint-pattern (scope pattern &optional arities parameters silent)
  ;; Reuse the editor's destructuring walk. Expressions in defaults
  ;; and map lookup keys can read bindings in the enclosing environment.
  (labels ((expression (node)
             (if (lint-scope-navigation scope) (lint-walk scope node) (lint-references scope node)))
           (uses (node)
             (dolist (meta (node-metadata node)) (lint-references scope meta))
             (case (node-kind node)
               (:vector (dolist (child (parts node)) (uses child)))
               (:map
                (loop for (key value) on (parts node) by #'cddr
                      for name = (atom-text key) while value do
                  (cond ((equal name ":or")
                         (loop for (_ default) on (parts value) by #'cddr while default
                               do (expression default)))
                        ((equal name ":as") (uses value))
                        ((and name (eql (char name 0) #\:))
                         (lint-reference scope name) (lint-references scope value t))
                        (t (uses key) (expression value))))))))
    (uses pattern))
  (destructuring-names
   pattern (lambda (site &optional spelling)
             (let ((name (atom-text site)))
               (when (and parameters name (not (find (char name 0) ":&")) (not (equal name "_")))
                 (let ((old (gethash name parameters)))
                   (when (and old (not silent) (not (node-lint-ignore pattern)))
                     (lint-check scope site "parameter" name old))
                   (setf (gethash name parameters) name)))
               (lint-bind scope site (or spelling name)
                          (and (eq site pattern) arities) (or silent (node-lint-ignore pattern)))))))

(defun lint-function-tail (args)
  (when (and args (eq :string (node-kind (car args)))) (pop args))
  (when (and args (eq :map (node-kind (car args)))) (pop args))
  args)

(defun lint-signature (scope tail)
  (let ((params (parameter-forms tail)) (minimum nil) (fixed nil))
    (dolist (vec params)
      (let* ((items (parts vec)) (amp (position "&" items :key #'atom-text :test #'equal))
             (n (length items)))
        (cond (amp
               (when (or minimum (/= n (+ 2 amp))) (return-from lint-signature nil))
               (setf minimum amp))
              ((member n fixed)
               (when scope (lint-check scope vec "overload" nil (miriclj::vector-value (cons n fixed))))
               (return-from lint-signature nil))
              (t (push n fixed)))))
    (when params (cons minimum fixed))))

(defun accepts-arity-p (signature count)
  (or (member count (cdr signature)) (and (car signature) (>= count (car signature)))))

(defun lint-call-arity (scope node name signature count &optional owner)
  (when (and signature (not (accepts-arity-p signature count)))
    (lint-check scope node "arity" (if owner (concatenate 'string owner "/" name) name)
                count (miriclj::vector-value (cdr signature)) (car signature))))

;; NIL means no enclosing function or loop. Leave the arity unknown for
;; macros which introduce their own recursion target.
(defvar *lint-recur-arity* nil)
(defvar *lint-anonymous* nil)

(defun lint-body (scope body &optional parent)
  (loop with size = (and parent (length body))
        for tail on body for i from 0 for node = (first tail) for s = (atom-text node) do
          (when (and parent (cdr tail)
                     (or (member (node-kind node) '(:string :quoted :vector :set :map))
                         (and s (or (eql (char s 0) #\:) (numeric-token-p s)
                                    (member s '("true" "false" "nil") :test #'equal)))))
            (lint-check scope node "unused" parent i size))
          (lint-walk scope node parent
                     (when parent (cond ((cdr tail) :non-tail) ((zerop i) :only) (t :last))))))

(defun lint-conditions (scope conditions)
  ;; A postcondition sees the function result under the implicit name %.
  ;; Other entries in a leading attributes map are not expressions.
  (loop for (key tests) on (parts conditions) by #'cddr
        for name = (atom-text key)
        when (and tests (member name '(":pre" ":post") :test #'equal)) do
          (let ((marker (lint-scope-stack scope)))
            (when (equal name ":post") (lint-bind scope nil "%" nil t))
            (lint-body scope (parts tests))
            (lint-unbind scope marker))))

(defun lint-function (scope tail &optional (op "fn"))
  (flet ((arm (items)
           (let ((params (first items)) (marker (lint-scope-stack scope)))
             (when (and params (eq :vector (node-kind params)))
               (dolist (meta (node-metadata params)) (lint-references scope meta))
               (let* ((names (make-hash-table :test 'equal))
                      (args (parts params))
                      (amp (position "&" args :key #'atom-text :test #'equal))
                      (*lint-recur-arity* (cond ((equal op "defmacro") :unknown)
                                                (amp (1+ amp)) (t (length args)))))
                 (when (equal op "defmacro")
                   (lint-bind scope nil "&env" nil t)
                   (lint-bind scope nil "&form" nil t))
                 (dolist (param args) (lint-pattern scope param nil names (node-lint-ignore params)))
                 (let ((body (rest items)))
                   (when (and (rest body) (eq :map (node-kind (first body))))
                     (lint-conditions scope (pop body)))
                   (lint-body scope body op)))
               (lint-unbind scope marker)))))
    (if (and tail (eq :vector (node-kind (car tail)))) (arm tail)
        (dolist (node tail)
          (if (and (not (lint-scope-navigation scope)) (node-lint-ignore node))
              (lint-references scope node) (arm (parts node)))))))

(defun lint-pairs (scope op vector)
  (let* ((pairs (parts vector)) (n (length pairs))
         (one (member op '("when-let" "if-let" "when-some" "if-some" "when-first") :test #'equal))
         (comprehension (member op '("for" "doseq") :test #'equal)))
    (cond ((if one (/= n 2) (oddp n))
           (lint-check scope vector (if one "pair" "pairs") op n)
           (lint-references scope vector))
          (t
           (loop for (pattern value) on pairs by #'cddr for name = (atom-text pattern) do
             (cond ((and comprehension (equal name ":let") (eq :vector (node-kind value)))
                    (lint-pairs scope "let" value))
                   ((and comprehension (member name '(":when" ":while") :test #'equal))
                    (lint-walk scope value))
                   (t (let ((sig (lint-walk scope value)))
                        (lint-pattern scope pattern (and (binding-keeps-signature-p op) sig))))))))))

(defun lint-let (scope op args)
  (let ((marker (lint-scope-stack scope)) (bindings (first args)) (body (cdr args)))
    (if (equal op "letfn")
        (progn
          (dolist (spec (parts bindings))
            (let* ((items (parts spec)) (site (first items)))
              (lint-bind scope site (atom-text site) (lint-signature scope (cdr items))
                         (node-lint-ignore spec))))
          (dolist (spec (parts bindings))
            (if (and (not (lint-scope-navigation scope)) (node-lint-ignore spec))
                (lint-references scope spec)
                (lint-function scope (cdr (parts spec))))))
        (lint-pairs scope op bindings))
    (if (member op '("if-let" "if-some") :test #'equal)
        (progn
          (when body (lint-walk scope (pop body)))
          (lint-unbind scope marker)
          (lint-body scope body))
        (let ((*lint-recur-arity*
                (cond ((member op '("loop" "loop*") :test #'equal)
                       (let ((size (length (parts bindings))))
                         (if (evenp size) (ash size -1) :unknown)))
                      ((member op '("for" "doseq" "dotimes") :test #'equal) :unknown)
                      (t *lint-recur-arity*))))
          (lint-body scope body op)
          (lint-unbind scope marker)))))

(defun lint-definition (scope op args)
  (let* ((site (car args)) (name (atom-text site))
         (entry (and name (gethash name (lint-scope-names scope))))
         (old (lint-scope-definition scope))
         (tail (cdr args)))
    (when site (dolist (meta (node-metadata site)) (lint-references scope meta)))
    (when (and entry (eq site (lint-name-site entry))) (setf (lint-scope-definition scope) entry))
    (if (member op '("defn" "defn-" "defmacro") :test #'equal)
        (let ((body (lint-function-tail tail)))
          (loop for items on tail until (eq items body) do (lint-references scope (car items)))
          (let ((sig (lint-signature scope body)))
            (when (and entry (eq site (lint-name-site entry)) (not (equal op "defmacro")))
              (record-lint-signature scope entry sig)))
          (lint-function scope body op))
        (progn
          (when (and (rest tail) (eq :string (node-kind (car tail)))) (pop tail))
          (if (and tail (null (rest tail)))
              (let ((sig (lint-walk scope (first tail))))
                (when (and entry (eq site (lint-name-site entry)) (equal op "def"))
                  (record-lint-signature scope entry sig)))
              (lint-body scope tail))))
    (setf (lint-scope-definition scope) old)))

(defun lint-anonymous-signature (node)
  ;; Follow anonymous-form in the miriclj reader. Invalid placeholders
  ;; (including indices outside 1..255) give us no callable signature.
  (let ((required 0) (rest nil))
    (labels ((visit (item)
               (let ((s (atom-text item)))
                 (when (and s (char= (char s 0) #\%))
                   (cond ((equal s "%&") (setf rest t))
                         ((equal s "%") (setf required (max required 1)))
                         (t
                          (let ((index 0))
                            (loop for i from 1 below (length s) for digit = (digit-char-p (char s i)) do
                              (unless (and digit (<= (setf index (+ (* 10 index) digit)) 255))
                                (return-from lint-anonymous-signature nil)))
                            (when (zerop index) (return-from lint-anonymous-signature nil))
                            (setf required (max required index)))))))
               (dolist (child (parts item)) (visit child))))
      (visit node))
    (if rest (list required) (list nil required))))

(defun function-value-signature (doc node)
  ;; Do not expand arbitrary initializers. Anonymous #() forms have
  ;; no parameter vector, so use the linter's placeholder check.
  (when (and node (eq (node-kind node) :list))
    (cond ((char= (char (document-text doc) (node-start node)) #\#)
           (lint-anonymous-signature node))
          ((member (operator-name node) '("fn" "fn*") :test #'equal)
           (let* ((args (rest (parts node)))
                  (tail (if (atom-text (first args)) (rest args) args)))
             (values (lint-signature nil tail) (parameter-forms tail)))))))

;; The callback position and argument count follow analyzer/analyze-hof.
;; map and mapcat can also create transducers, where input arity is open.
(defparameter *lint-callbacks*
  (let ((table (make-hash-table :test 'equal)))
    (flet ((register (index count names)
             (dolist (name names) (setf (gethash name table) (cons index count)))))
      (register 0 :collections '("map" "mapv" "mapcat"))
      (register 0 1 '("filter" "filterv" "remove" "every?" "not-every?" "some" "not-any?"
                      "iterate" "max-key" "min-key" "group-by" "partition-by" "keep"))
      (register 0 2 '("reduce" "map-indexed" "keep-indexed"))
      (register 1 :update '("swap!" "swap-vals!" "send" "send-off"))
      (register 2 :update '("update" "update-in" "send-via")))
    table))

(defun callback-arity (spec following)
  (case (cdr spec)
    (:collections (when following (length following)))
    (:update (1+ (length following)))
    (otherwise (cdr spec))))

(defun reference-site (node)
  ;; Values and callbacks point directly at the name. An application
  ;; keeps the enclosing list for the arity diagnostic.
  (if (eq (node-kind node) :list) (first (parts node)) node))

(defun anonymous-argument-p (name)
  (and *lint-anonymous* name (char= (char name 0) #\%)))

(defun record-name-use (scope node name entry count)
  ;; Retain facts to look up, never a transient negative result. Live
  ;; Vars can appear between pulls, and a declaration can move across an
  ;; unchanged region without changing the document-wide name inventory.
  (when (and name (< 0 (length name) 1024) (not (lint-scope-ambiguous scope))
             (not (node-lint-ignore (reference-site node)))
             (not (char= (char name 0) #\:))
             (not (anonymous-argument-p name))
             (not (or (numeric-token-p name) (miriclj::js-name-p name)
                      (miriclj::dot-name-p name) (miriclj::constructor-name-p name)
                      (member name '("nil" "true" "false") :test #'equal))))
    (let* ((slash (miriclj::namespace-separator name))
           (prefix (and slash (subseq name 0 slash)))
           (key (if slash (subseq name (1+ slash)) (or (and entry (lint-name-source entry)) name)))
           (requirement (if prefix (gethash prefix (lint-scope-aliases scope))
                            (and entry (lint-name-parent entry))))
           (owner (if requirement (atom-text (lint-name-site requirement)) prefix))
           (mode
             (cond
               ;; Check only direct exports. A :default local can have
               ;; an arbitrary name which need not be an export key.
               ((and requirement (not owner))
                (let ((module (lint-name-name requirement)))
                  (when (and (< 0 (length module) 1024) (plusp (length key))
                             (or prefix (equal (lint-name-rule entry) "refer")))
                    (cons :module module))))
               ((equal owner "clojure.core") :core)
               ((equal owner (lint-scope-namespace scope)) :current)
               (owner (unless (or (zerop (length key)) (gethash prefix (lint-scope-imports scope)))
                        owner))
               ((and entry (or (not (lint-name-owner entry)) (lint-name-arities entry)
                               (eq entry (lint-scope-definition scope)))) nil)
               ((or (gethash name (lint-scope-imports scope))
                    (gethash name (lint-scope-aliases scope))) nil)
               ((gethash name (lint-scope-excluded scope)) :excluded)
               (t :bare))))
      (when (and mode
                 (not (and (member mode '(:bare :core))
                           (or (gethash key *kondo-arities*) (miriclj::core-function key)
                               (miriclj::special-form-name-p key)
                               (member key '("ns" "require" "use" "import" "declare" "in-ns") :test #'equal)))))
        (let ((lookup (make-lint-lookup :mode mode :key key :node node :count count)))
          (push lookup (lint-scope-lookups scope))
          lookup)))))

(defun lint-operands (scope lookup args)
  ;; The same spelling can become a macro or an ordinary call after a
  ;; provider edit. Retain the decision for region reuse. Missing heads
  ;; still have independently checkable argument expressions.
  (if (and lookup args
           (eq (setf (lint-lookup-operands lookup) (operand-mode scope lookup)) :code))
      (lint-body scope args)
      (dolist (arg args) (lint-references scope arg))))

(defun lint-callback (scope spec args)
  (loop for tail on args for i from 0 for arg = (first tail)
        for count = (if (= i (car spec)) (callback-arity spec (cdr tail)) :value)
        for signature = (lint-walk scope arg nil nil count)
        when (integerp count) do
          (let* ((name (atom-text arg))
                 (entry (and name (gethash name (lint-scope-names scope)))))
            (cond (signature
                   (let ((fn (if (char= (char (document-text (lint-scope-doc scope)) (node-start arg)) #\#)
                                 "fn*" "fn")))
                     (lint-call-arity scope arg fn signature count)))
                  (entry
                   (lint-call-arity scope arg name (lint-name-arities entry) count (lint-name-owner entry)))
                  ((and name (not (gethash name (lint-scope-excluded scope))))
                   (lint-call-arity scope arg name (gethash name *kondo-arities*) count "clojure.core"))))))

(defun lint-literal-call (scope node head name args)
  ;; Only reader literals have a predictable invocation contract. A
  ;; symbol's value, a tagged literal or a macro result remains unknown.
  (let* ((kind (node-kind head))
         (quoted (when (and (eq kind :quoted)
                            (char= (char (document-text (lint-scope-doc scope)) (node-start head)) #\'))
                   (atom-text (first (parts head)))))
         (rule (case kind
                 (:vector "vector") (:map "map") (:set "set")
                 (:quoted
                  (when (and quoted (not (eql (char quoted 0) #\:)) (not (numeric-token-p quoted))
                             (not (member quoted '("true" "false" "nil") :test #'equal)))
                    "symbol"))))
         (type (cond ((eq :string kind) "string")
                     ((and name (member name '("true" "false") :test #'equal)) "boolean")
                     ((numeric-token-p name) "number"))))
    (cond (type (lint-check scope head "not-fn" type))
          (rule
           (let ((n (length args)))
             (unless (or (= n 1) (and (= n 2) (member rule '("map" "symbol") :test #'equal)))
               (lint-check scope node rule nil n)))
           (lint-walk scope head))
          ((and name (eql (char name 0) #\:))
           (unless (and args (null (cddr args)))
             (lint-call-arity scope node (concatenate 'string "keyword " name) '(nil 1 2) (length args))))
          (t (return-from lint-literal-call nil)))
    (lint-body scope args)
    t))

(defun lint-case (scope args)
  (when args
    (lint-walk scope (first args))
    (loop with seen = (make-hash-table :test 'equal)
          for (test branch) on (rest args) by #'cddr do
      (cond
        ((not branch) (lint-walk scope test))
        (t
         ;; A list of constants denotes alternatives. Neither the list
         ;; nor a bare test symbol is evaluated as an expression.
         (lint-references scope test t)
         (unless (node-lint-ignore test)
           (dolist (item (if (eq (node-kind test) :list) (parts test) (list test)))
             (let* ((name (node-text item)) (old (and name (gethash name seen))))
               (cond
                 ((and (eq (node-kind item) :quoted)
                       (char= (char (document-text (lint-scope-doc scope)) (node-start item)) #\'))
                  (lint-check scope item "case-quote" nil))
                 (old (lint-check scope item "case-duplicate" name old))
                 (name (setf (gethash name seen) name))))))
         (lint-walk scope branch))))))

(defun lint-list (scope node parent position)
  (let* ((items (parts node)) (head (first items)) (args (cdr items))
         (navigation (lint-scope-navigation scope))
         (name (atom-text head)) (slash (and name (miriclj::namespace-separator name)))
         (entry (and name (not navigation) (lint-reference scope name)))
         (referred (and entry (lint-name-parent entry)))
         (op (cond
               (navigation (index-operator scope node head name args))
               (slash
                (let* ((prefix (subseq name 0 slash))
                       (alias (gethash prefix (lint-scope-aliases scope))))
                  (when (equal (if alias (atom-text (lint-name-site alias)) prefix) "clojure.core")
                    (subseq name (1+ slash)))))
               ((and referred (equal (atom-text (lint-name-site referred)) "clojure.core"))
                (or (lint-name-source entry) name))
               ((and (not entry) (not (gethash name (lint-scope-excluded scope)))) name)))
         (core (and op (or slash (not (lint-scope-ambiguous scope)))))
         (signature (and core (gethash op *kondo-arities*)))
         (lookup (when (and (not navigation) name (not signature))
                   (record-name-use scope node name entry (length args)))))
    (when (and core (cdr args) (null (cddr args))
               (member op '("if" "if-let" "if-some" "if-not") :test #'equal))
      (lint-check scope node "else" op 3))
    (when (and core args (null (cdr args))
               (member op '("=" "not=" "==" "<" "<=" ">" ">=" "and" "or") :test #'equal))
      (lint-check scope node "unary" op))
    (when (and (not navigation) core (equal op "cond"))
      (setf (lint-scope-results scope)
            (lint-cond (lint-scope-doc scope) (lint-scope-results scope) node args)))
    (when signature (lint-call-arity scope node op signature (length args) "clojure.core"))
    (when core
      (cond
        ((and (equal op "if") (not (<= 2 (length args) 3)))
         (lint-check scope node "if" nil (length args)))
        ((and (equal op "do") (or parent (null (rest args))))
         (lint-check scope node "do" parent (length items)))
        ((and (equal op "let") args (eq (node-kind (first args)) :vector)
              (or (null (parts (first args))) (and (equal parent "let") (eq position :only))))
         (lint-check scope node "let" (and (equal parent "let") (eq position :only))
                     (length (parts (first args)))))
        ((and (equal op "recur") (not (eq *lint-recur-arity* :unknown))
              (or (eq position :non-tail) (not (eql *lint-recur-arity* (length args)))))
         (lint-check scope node "recur" nil (length items)
                     (if (eq position :non-tail) "non-tail" *lint-recur-arity*)))))
    (cond
      ((eq op :opaque))
      ((eq op :application) (lint-body scope args))
      ((and head (lint-literal-call scope node head name args)))
      ;; JS calls, constructors and #() parameters evaluate arguments.
      ((or (miriclj::js-name-p name) (anonymous-argument-p name)
           (and (miriclj::dot-name-p name) (not (equal name ".")))
           (miriclj::constructor-name-p name)
           (and lookup (consp (lint-lookup-mode lookup))))
       (lint-body scope args))
      ((and (equal name ".") (second args))
       ;; The member itself is literal in both (. obj name arg) and
       ;; (. obj (name arg)). The receiver and arguments are expressions.
       (lint-walk scope (first args))
       (lint-body scope (if (eq :list (node-kind (second args)))
                            (rest (parts (second args))) (cddr args))))
      ((and entry (not op))
       (let ((signature (lint-name-arities entry)))
         (when signature
           (lint-call-arity scope node (lint-name-name entry) signature (length args) (lint-name-owner entry)))
         (cond ((or signature (member (lint-name-kind entry) '(:local :module))
                    (and (lint-name-site entry) (member (lint-name-kind entry) '(:function :variable))))
                (lint-body scope args))
               ((lint-name-kind entry) (dolist (arg args) (lint-references scope arg)))
               (t (lint-operands scope lookup args)))))
      ((member op '("ns" "require" "use" "import" "in-ns" "declare") :test #'equal))
      ((equal op "quote") (dolist (arg args) (lint-references scope arg t)))
      ((member op '("def" "defonce" "defn" "defn-" "defmacro") :test #'equal)
       (lint-definition scope op args))
      ((and core (member op '("fn" "fn*" "bound-fn") :test #'equal))
       (let* ((marker (lint-scope-stack scope))
              (local (and (atom-text (first args)) (pop args)))
              (signature (lint-signature scope args)))
         (when local (lint-bind scope local (atom-text local) signature t))
         (lint-function scope args op)
         (lint-unbind scope marker)
         (return-from lint-list signature)))
      ((and core args (binding-vector-op-p op))
       (if (eq :vector (node-kind (first args)))
           (lint-let scope op args)
           (progn
             (lint-check scope (first args) "binding-kind" op
                         (string-downcase (symbol-name (node-kind (first args)))))
             (dolist (arg args) (lint-references scope arg)))))
      ((and core (equal op "catch") (second args))
       (let ((marker (lint-scope-stack scope)))
         (lint-references scope (first args))
         (lint-pattern scope (second args))
         (lint-body scope (cddr args) op)
         (lint-unbind scope marker)))
      ((and core (equal op "case")) (lint-case scope args))
      ((and core (member op '("when" "when-not") :test #'equal))
       (unless (cdr args) (lint-check scope node "when" op))
       (when args (lint-walk scope (car args)))
       (lint-body scope (cdr args) op))
      ((and core (equal op "try"))
       (unless (some (lambda (item) (member (operator-name item) '("catch" "finally") :test #'equal)) args)
         (lint-check scope node "try" op))
       (lint-body scope args))
      ((and core (equal op "do")) (lint-body scope args op))
      ((and core (member op '("lazy-seq" "future" "delay") :test #'equal))
       (let ((*lint-recur-arity* :unknown)) (lint-body scope args)))
      ((and core (gethash op *lint-callbacks*))
       (lint-callback scope (gethash op *lint-callbacks*) args))
      ((and head (eq :list (node-kind head)))
       (let ((sig (lint-walk scope head)))
         (when sig (lint-call-arity scope node "fn" sig (length args)))
         (lint-body scope args)))
      ((and core (or signature (miriclj::core-function op)
                     (member op '("if" "cond" "and" "or" "if-not" "finally" "throw" "recur" "assert" "new")
                             :test #'equal)))
       (lint-body scope args))
      (t (unless name (when head (lint-references scope head)))
         (lint-operands scope lookup args)))
    nil))

(defun lint-walk (scope node &optional parent position (count :value))
  (when (lint-scope-navigation scope) (checkpoint))
  (when (and (not (lint-scope-navigation scope)) (node-lint-ignore node))
    (lint-references scope node)
    (return-from lint-walk nil))
  ;; Type hints can occur on a call or literal as well as a symbol.
  (dolist (meta (node-metadata node)) (lint-references scope meta))
  (case (node-kind node)
    (:atom
     (let ((name (atom-text node)))
       (if (lint-scope-navigation scope)
           (index-reference scope node :read)
           (record-name-use scope node name (lint-reference scope name) count)))
     nil)
    (:function
     (if (lint-scope-navigation scope)
         (index-reference scope (first (parts node)) :var)
         (lint-references scope node))
     nil)
    (:list
     (if (char= (char (document-text (lint-scope-doc scope)) (node-start node)) #\#)
         (let ((*lint-recur-arity* :unknown) (*lint-anonymous* t))
           (lint-list scope node "fn*" :only)
           (lint-anonymous-signature node))
         (lint-list scope node parent position)))
    ((:vector :map :set :prefix) (lint-body scope (parts node)))
    (otherwise (lint-references scope node) nil)))

(defun lint-declarations (scope doc)
  (let ((ns nil))
    (dolist (form (document-forms doc))
      (let ((op (operator-name form)) (args (cdr (parts form))))
        (when (member op '("ns" "require" "import" "declare" "in-ns" "refer" "use") :test #'equal)
          (push (cons (node-lint-ignore form)
                      (subseq (document-text doc) (node-start form) (node-end form)))
                (lint-scope-directives scope)))
        (cond
          ((node-lint-ignore form))
          ((equal op "ns")
           (when ns (setf (lint-scope-ambiguous scope) t))
           (setf ns (or (atom-text (first args)) "user") (lint-scope-namespace scope) ns)
           (dolist (clause (cdr args))
             (unless (node-lint-ignore clause)
               (let ((option (operator-name clause)) (specs (cdr (parts clause))))
                 (cond ((member option '(":require" ":use") :test #'equal)
                        (dolist (spec specs) (lint-require scope spec option)))
                       ((equal option ":import") (dolist (spec specs) (lint-import scope spec)))
                       ((equal option ":refer-clojure")
                        (multiple-value-bind (sites known) (excluded-core-sites specs)
                          (if known
                              (dolist (site sites)
                                (setf (gethash (atom-text site) (lint-scope-excluded scope)) t))
                              (setf (lint-scope-ambiguous scope) t)))))))))
          ((member op '("require" "use") :test #'equal)
           (dolist (spec args) (lint-require scope spec op)))
          ((equal op "import") (dolist (spec args) (lint-import scope (unquote-node spec))))
          ((equal op "declare")
           (dolist (site args)
             (when (atom-text site) (setf (gethash (atom-text site) (lint-scope-excluded scope)) t))))
          ((member op '("in-ns" "refer") :test #'equal) (setf (lint-scope-ambiguous scope) t)))))
    (when (lint-scope-refer-all scope)
      (lint-refer-all scope))
    (unless (lint-scope-ambiguous scope)
      (dolist (binding (document-definitions doc))
        (when (member (binding-kind binding) '(:function :variable :macro))
          (let* ((name (binding-name binding)) (names (lint-scope-names scope))
                 (old (gethash name names))
                 (entry (make-lint-name :name name :kind (binding-kind binding)
                                        :site (unless (or old (node-lint-ignore (binding-form binding)))
                                                (binding-site binding))
                                        :rule (when (binding-private binding) "private")
                                        :owner (binding-owner binding))))
            ;; Repeated definitions do not have a single known signature.
            (when old (lint-use scope old))
            (setf (gethash name names) entry (gethash name (lint-scope-vars scope)) entry)
            (push entry (lint-scope-pending scope))))))))

;; A layout describes all document-wide bindings, including declarations
;; after the cursor that can shadow an earlier core call. Results depend
;; on this layout and on the signatures actually read from other regions.
(defstruct lint-summary layout reads signatures lookups results start)

(defun lint-layout (scope names)
  (let* ((doc (lint-scope-doc scope)) (old (document-lint-layout doc))
         (layout (cons (lint-scope-directives scope)
                       (loop for entry across names for i from 0
                             do (setf (lint-name-index entry) i)
                             collect (list (lint-name-name entry) (lint-name-owner entry) (lint-name-source entry)
                                           (lint-name-rule entry) (lint-name-kind entry)
                                           (null (lint-name-site entry)))))))
    (if (equal layout old) old (setf (document-lint-layout doc) layout))))

(defun lint-region (scope region names layout)
  (let* ((saved (region-lint region)) (doc (lint-scope-doc scope)))
    (when (and saved (eq layout (lint-summary-layout saved))
               (loop for (index . signature) in (lint-summary-reads saved)
                     always (equal signature (lint-name-arities (aref names index))))
               (loop for lookup in (lint-summary-lookups saved)
                     for mode = (lint-lookup-operands lookup)
                     always (or (not mode) (eq mode (operand-mode scope lookup)))))
      (dolist (read (lint-summary-reads saved))
        (setf (lint-name-used (aref names (car read))) t))
      (dolist (definition (lint-summary-signatures saved))
        (setf (lint-name-arities (aref names (car definition))) (cdr definition)))
      (return-from lint-region saved))
    (setf (lint-scope-origin scope) (region-displacement region) (lint-scope-lookups scope) nil
          (lint-scope-reads scope) nil (lint-scope-signatures scope) nil)
    (let* ((work (lint-work doc (region-forms region)))
           (keys (when (consp work) (handler-case (lint-reports doc work) (error () nil)))))
      (when (eq work :invalid) (return-from lint-region nil))
      (setf (lint-scope-results scope) (collect-lint-reports doc nil keys))
      (dolist (node (region-forms region)) (checkpoint) (lint-walk scope node))
      (let ((summary (make-lint-summary :layout layout :reads (lint-scope-reads scope)
                       :signatures (lint-scope-signatures scope) :start (region-start region)
                       :lookups (lint-scope-lookups scope) :results (lint-scope-results scope))))
        (setf (region-lint region) (when (or (not work) keys) summary))
        summary))))

(defun emit-lint-findings (session doc entries results)
  ;; Intervals can nest. Process them in source order along with the
  ;; findings, including deferred checks on earlier declarations.
  (let* ((hints (loop for region in (document-regions doc) append (region-ignores region)))
         (pending (sort hints #'< :key (lambda (item) (node-start (car item)))))
         (active nil) (reported (make-hash-table :test 'equal)))
    (dolist (entry (stable-sort entries #'< :key #'first))
      (checkpoint)
      (loop while (and pending (<= (node-start (caar pending)) (first entry)))
            do (push (pop pending) active))
      (setf active (delete-if (lambda (item) (<= (node-end (car item)) (first entry))) active))
      (unless (loop for (node . rules) in active
                    thereis (and (<= (second entry) (node-end node))
                                 (or (eq rules t) (member (fourth entry) rules :test #'equal))))
        (when (eq (third entry) :unresolved)
          (let ((name (fifth entry)))
            (setf entry
                  (unless (gethash name reported)
                    (setf (gethash name reported) t)
                    (let ((report (lint-report (fourth entry) name)))
                      (when report (list* (first entry) (second entry) report)))))))
        (when entry
          (let ((finding (kondo-diagnostic session doc entry)))
            (when finding (js:invoke results "push" finding))))))))
