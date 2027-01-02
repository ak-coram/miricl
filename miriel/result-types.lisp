;;;; Return types for Elisp reflection. Analyze the private, freshly emitted
;;;; HIR before serialization, including the values forwarded by its joins.
;;;; A description is (guards . type). NIL means unknown, while a present
;;;; description with type NIL means no normal return. Guards are checked
;;;; again when SUBR-TYPE is called. No inference here authorizes changing
;;;; the behavior of an invocation or removing runtime checks.
(in-package #:miriel)

;; Identify the installed primitives by their wrappers. A symbol can be
;; rebound or another symbol can hold the same primitive.
(defvar *el-result-operators*
  (loop for op in '(integerp stringp eq eql + - 1+ 1- < <= > >= = list cons null not consp
                    natnump floatp functionp equal record signal memq type-of aset identity)
        for fn = (gethash (el-intern (string-downcase (symbol-name op))) *el-functions*)
        when fn collect (cons fn op)))

(defun el-declared-result-operator (name)
  ;; GNU FTYPE puts this signature on the symbol. Even advice must
  ;; preserve its declared type. Recheck the mutable property whenever
  ;; we reflect a caller and never retain guest type lists in guards.
  (let ((spec (el-get name (el-intern "function-type"))))
    (when (and (consp spec) (eq (car spec) (el-intern "function"))
               (consp (cdr spec)) (consp (cddr spec)) (null (cdddr spec)))
      (let ((args (second spec)) (type (third spec)))
        ;; Only the argument spine matters here. Do not expand any
        ;; argument types or follow cycles in compound type specifiers.
        (loop repeat (el-list-length args t) do (setq args (cdr args)))
        (unless args
          (cond ((null type) :nonreturning)
                ((eq type (el-intern "fixnum")) :fixnum)
                ((eq type (el-intern "cons")) :cons)
                ((eq type (el-intern "boolean")) :boolean)))))))

(defun el-result-primitive (name &optional (fn (gethash name *el-functions*)))
  ;; CL-BLOCK can pass its result through an alias of IDENTITY.
  (cdr (assoc (if (and (symbolp fn) fn) (gethash fn *el-functions*) fn)
              *el-result-operators*)))

(defun el-result-class (name)
  ;; GNU cl-preloaded.el's current descriptor. Requesting a CLOS class
  ;; can create one and cache a stale parent relation.
  (let ((desc (and name (symbolp name) (el-get name (el-intern "cl--class")))))
    (and (typep desc 'el-record-instance) (> (el-record-length desc) 10)
         (eq (el-record-type desc) (el-intern "cl-structure-class"))
         (eq (el-record-aref desc 1) name) (eq (el-record-aref desc 6) name)
         (null (el-record-aref desc 7)) desc)))

(defun el-result-includes-p (type supers)
  ;; GNU CL structure inheritance is single. Verify the live class of
  ;; every parent and stop at malformed, replaced or circular metadata.
  (let ((desc (el-result-class type)) seen found)
    (loop while (and (typep desc 'el-record-instance) (> (el-record-length desc) 3)) do
      (let ((name (el-record-aref desc 1)) (parents (el-record-aref desc 3)))
        (unless (and (eq (el-result-class name) desc) (not (member desc seen))) (return nil))
        (push desc seen)
        (when (member name supers) (setq found t))
        (when (eq name (el-intern "cl-structure-object")) (return found))
        (setq desc (and (consp parents) (null (cdr parents)) (car parents)))))))

(defun el-result-predicate-class (name tags)
  ;; Find the structure whose registered predicate tests the emitted
  ;; tag variable. A name or cl-deftype-satisfies property alone is
  ;; insufficient. Both the tag list and descriptors are mutable.
  (destructuring-bind (variable member-name type-name) tags
    (when (and (eq 'memq (el-result-primitive member-name))
               (eq 'type-of (el-result-primitive type-name)))
      (let* ((values (el-cell variable)) (tail values) kind)
        (loop repeat (el-list-length values t) do
          (let* ((tag (pop tail)) (desc (el-result-class tag)))
            (unless desc (return-from el-result-predicate-class nil))
            (when (and (eq (el-record-aref desc 10) variable)
                       (eq (el-get tag (el-intern "cl-deftype-satisfies")) name))
              (setq kind tag))))
        (and kind (null tail)
             (every (lambda (tag) (el-result-includes-p tag (list kind))) values)
             (cons :predicate kind))))))

(defun el-result-operator (name)
  (let ((fn (gethash name *el-functions*)))
    (or (el-result-primitive name fn)
        (let* ((info (el-native-function-info fn))
               (result (getf info :result-description))
               (tags (getf info :record-tags)))
          (and info
               (or (el-declared-result-operator name)
                   (and result (null (car result)) (eq (cdr result) (el-intern "boolean"))
                        (or (and tags (el-result-predicate-class name tags)) :boolean))
                   ;; Restrict transitive checks to primitive guards.
                   ;; Caller metadata can never recurse through itself.
                   (and (find 'record (car result) :key #'cdr)
                        (el-result-class (cdr result))
                        (every (lambda (g) (eq (el-result-primitive (car g)) (cdr g)))
                               (car result))
                        (cons :constructor (cdr result)))))))))

(defun el-call-result-description (name count)
  (let* ((op (and name (symbolp name) (el-result-operator name)))
         (type (case op
                 (list (el-intern (if (zerop count) "null" "cons")))
                 (cons (when (= count 2) (el-intern "cons")))
                 ((eq eql equal) (when (= count 2) (el-intern "boolean")))
                 ((integerp stringp null not consp natnump floatp functionp) (when (= count 1) (el-intern "boolean")))
                 (:boolean (el-intern "boolean"))
                 (:cons (el-intern "cons"))
                 (:fixnum (list (el-intern "integer") most-negative-fixnum most-positive-fixnum))
                 (otherwise
                  (when (consp op)
                    (case (car op)
                      (:constructor (cdr op))
                      (:predicate (when (= count 1) (el-intern "boolean")))))))))
    (when (or type (member op '(:nonreturning signal))) (cons (list (cons name op)) type))))

(defun el-result-pending-call-p (site)
  ;; EL-LATE-CALL retains both a mutable guest form and, after its
  ;; first expansion, a private entry. Unbinding a macro afterwards
  ;; does not undo that expansion or its access to live lexical cells.
  (let* ((form (second site)) (name (and (consp form) (car form))))
    (and (null (car site)) name (symbolp name) (null (gethash name *el-functions*)))))

(defun el-reflected-result-type (description)
  (unless description (return-from el-reflected-result-type t))
  (let ((type (cdr description)) records)
    (loop for (target . op) in (car description) do
      (unless (if (eq op :pending)
                  (el-result-pending-call-p target)
                  (and (equal (el-result-operator target) op)
                       (or (not (eq op 'record)) (el-result-class type))))
        (return-from el-reflected-result-type t))
      (when (consp op) (setq records t)))
    ;; Recheck :include here, after the last possible class change.
    (when (and records (consp type) (eq (car type) (el-intern "or")))
      (let ((joined (loop for sub in (cdr type)
                          unless (and (symbolp sub) (el-result-includes-p sub (remove sub (cdr type))))
                            collect sub)))
        (setq type (if (cdr joined) (cons (car type) joined) (car joined)))))
    (copy-tree type)))

(defun el-literal-result-type (literals)
  ;; Sort integers so adjacent singletons share a range without filling holes.
  (unless literals (return-from el-literal-result-type t))
  (let (numbers symbols nullp types)
    (dolist (item literals)
      (cond ((null item) (setq nullp t))
            ((integerp item) (push item numbers))
            (t (pushnew item symbols))))
    (dolist (n (sort numbers #'>))
      (if (and types (>= (1+ n) (second (car types))))
          (setf (second (car types)) n)
          (push (list (el-intern "integer") n n) types)))
    (when nullp
      (if (member t symbols)
          (progn (setq symbols (remove t symbols)) (push (el-intern "boolean") types))
          (push (el-intern "null") types)))
    (when symbols (push (cons (el-intern "member") symbols) types))
    (if (cdr types) (cons (el-intern "or") types) (car types))))

(defun el-constructor-result-description (pattern slots)
  ;; Follow the result positions emitted by EL-HIR-CONSTRUCTOR. Only
  ;; the checked private captures supply values, never the source form.
  (let (literals)
    (labels ((visit (node data)
               (cond
                 ((and (eq node :literal) (or (integerp data) (symbolp data)))
                  (push data literals))
                 ((consp node)
                  (let ((children (cddr node)))
                    (flet ((tail-value (forms)
                             (if forms
                                 (visit (car (last forms)) (svref data (1- (length data))))
                                 (push nil literals))))
                      (case (second node)
                        (:if (visit (second children) (svref data 2))
                             (tail-value (cddr children)))
                        (:progn (tail-value children))
                        ((:let :let*) (tail-value (cdr children)))
                        ((:and :or)
                         (if children
                             (loop for child in children for i from 1
                                   do (visit child (svref data i)))
                             (push (eq (second node) :and) literals)))
                        (otherwise (return-from el-constructor-result-description nil))))))
                 (t (return-from el-constructor-result-description nil)))))
      (visit pattern slots)
      (cons nil (el-literal-result-type literals)))))

(defun el-hir-origin (value opcode)
  (let ((op (and value (miricl-compiler::hir-value-producer value))))
    (and (miricl-compiler::%hir-instruction-p op)
         (eq opcode (miricl-compiler::hir-instruction-opcode op)) op)))

(defun el-hir-operation (op)
  (when op
    (let ((code (miricl-compiler::hir-instruction-opcode op)))
      (if (eq code :call)
          (let ((ref (el-hir-origin (second (miricl-compiler::hir-instruction-inputs op))
                                    :function-reference)))
            (when ref (first (miricl-compiler::hir-instruction-attributes ref))))
          code))))

(defun el-hir-local-sources (function)
  ;; Share the store history across successors. A store is (key rhs . older),
  ;; a join (nil left . right). Each read saves (key . history) for lookup
  ;; only if it contributes to the result. A missing edge loses all facts.
  (let ((map (make-hash-table :test 'eq)))
    (labels ((input (value opcode)
               (let ((op (el-hir-origin value opcode)))
                 (and op (first (miricl-compiler::hir-instruction-inputs op)))))
             (local (cell)
               (let ((binding (and cell (miricl-compiler::hir-lexical-identity cell))))
                 (and binding (not (miricl-compiler::hir-binding-captured-p binding)) cell)))
             (frame (cell)
               ;; An inspected lexical binding holds a fresh cons. Key
               ;; its cdr by the constructor result, distinct from CELL.
               (let* ((init (input cell :cell-new))
                      (call (el-hir-origin (input init :primary) :call)))
                 (when (and (eq (el-hir-operation call) 'el-frame-binding)
                            (not (miricl-compiler::hir-binding-assigned-p
                                  (miricl-compiler::hir-lexical-identity cell))))
                   (values init (fourth (miricl-compiler::hir-instruction-inputs call))))))
             (incoming (pred)
               (let ((state (gethash (car pred) map)))
                 (dolist (p (cdr pred) state)
                   (let ((other (gethash p map)))
                     (unless (and state other) (return nil))
                     (unless (eq state other) (setq state (list* nil state other))))))))
      (dolist (block (nth-value 1 (miricl-compiler::hir-forward-blocks function)))
        (let ((state (incoming (miricl-compiler::hir-block-predecessors block))))
          (dolist (op (miricl-compiler::hir-block-instructions block))
            (let ((args (miricl-compiler::hir-instruction-inputs op))
                  (value (miricl-compiler::hir-instruction-output op)))
              (flet ((store (key rhs) (when key (setq state (list* key rhs state))))
                     (lookup (key)
                       (when (and key state) (setf (gethash value map) (cons key state)))))
                (case (el-hir-operation op)
                  ((:constant :function-reference :primary :values :copy :environment-restore
                    el-enter-form el-frame-binding cons) nil)
                  (:dynamic-bind
                   (unless (eq '*el-frames* (first (miricl-compiler::hir-instruction-attributes op)))
                     (setq state nil)))
                  (:cell-new
                   (let ((cell (local value)))
                     (multiple-value-bind (key initial) (frame cell)
                       (if key (store key initial) (store cell (first args))))))
                  (:cell-read (lookup (local (first args))))
                  (:cell-write (store (local (first args)) (second args)))
                  ((el-write-eval-cell el-read-eval-cell)
                   (let ((key (frame (local (input (third args) :cell-read)))))
                     (cond ((null key) (setq state nil)) ; possible accessor callback
                           ((fourth args) (store key (fourth args)))
                           (t (lookup key)))))
                  (otherwise (setq state nil))))))
          (when state (setf (gethash block map) state)))))
    map))

(defun el-hir-invocation (invoke)
  ;; EL-LOWER-CALL puts the resolver result in the callee slot or
  ;; passes it as the first argument of EL-INVOKE-IN-FRAME.
  (when invoke
    (let* ((inputs (cdr (miricl-compiler::hir-instruction-inputs invoke)))
           (args (if (eq (el-hir-operation invoke) 'el-invoke-in-frame) (cdr inputs) inputs))
           (primary (el-hir-origin (car args) :primary))
           (resolver (and primary (el-hir-origin (first (miricl-compiler::hir-instruction-inputs primary))
                                                  :call))))
      (when (case (el-hir-operation resolver)
              (el-unary-function (= (length args) 2))
              (el-binary-function (= (length args) 3))
              (el-function t))
        (let ((params (cddr (miricl-compiler::hir-instruction-inputs resolver))))
          (when (= (length params) 1)
            (let ((name (miricl-compiler::hir-primary-constant (car params))))
              (when (and name (symbolp name)) (values name (cdr args) resolver)))))))))

(defun el-hir-incoming-branch (block)
  (let ((ps (miricl-compiler::hir-block-predecessors block)))
    (when (and ps (not (cdr ps)))
      (let ((end (miricl-compiler::hir-block-terminator (car ps))))
        (and (eq :branch (miricl-compiler::hir-instruction-opcode end)) end)))))

(defun el-hir-forwarded-test (block &optional boolean)
  ;; AND forwards the false input, OR the true one. For a boolean test
  ;; an IF can also supply the corresponding literal on that arm.
  (let* ((branch (el-hir-incoming-branch block))
         (arms (and branch (miricl-compiler::hir-instruction-attributes branch)))
         (end (miricl-compiler::hir-block-terminator block)))
    (when (and (member block arms) (not (eq (second arms) (first arms)))
               (eq :jump (miricl-compiler::hir-instruction-opcode end)))
      (let ((value (el-hir-input (miricl-compiler::hir-forwarded-result end) :values))
            (positive (eq block (first arms)))
            (test (first (miricl-compiler::hir-instruction-inputs branch))))
        (when (or (eq test value)
                  (and boolean (el-hir-origin value :constant)
                       (eq positive (miricl-compiler::hir-primary-constant value))))
          (values test positive))))))

(defun el-hir-false-input (block)
  (multiple-value-bind (test positive) (el-hir-forwarded-test block)
    (unless positive test)))

(defun el-hir-input (value opcode)
  (let ((op (el-hir-origin value opcode)))
    (and op (first (miricl-compiler::hir-instruction-inputs op)))))

(defun el-hir-call-origin (value)
  (el-hir-origin (el-hir-input value :primary) :call))

(defun el-hir-call-args (invoke)
  (and invoke (cddr (miricl-compiler::hir-instruction-inputs invoke))))

(defun el-hir-frame-read (read &optional capture)
  (when (eq (el-hir-operation read) 'el-read-eval-cell)
    (let* ((cell (el-hir-input (first (el-hir-call-args read)) :cell-read))
           (binding (and cell (miricl-compiler::hir-lexical-identity cell)))
           (init (and binding (el-hir-input (miricl-compiler::hir-binding-cell binding) :cell-new)))
           (frame (el-hir-call-origin init)))
      (when (and (eq (el-hir-operation frame) 'el-frame-binding)
                 (or capture (not (miricl-compiler::hir-binding-captured-p binding))))
        (values cell (second (el-hir-call-args frame)))))))

(defun el-hir-clean-return-p (function allowed &optional capture)
  (dolist (block (miricl-compiler::hir-function-blocks function) t)
    (dolist (op (miricl-compiler::hir-block-instructions block))
      (unless (case (el-hir-operation op)
                ((:check-arguments :argument :argument-present :rest-argument
                  :constant :function-reference :primary :values :cell-new :cell-read
                  :environment-restore el-enter-form el-frame-binding cons el-arity-error) t)
                (:dynamic-bind (eq '*el-frames* (first (miricl-compiler::hir-instruction-attributes op))))
                (:capture capture)
                (t (or (if (hash-table-p allowed) (gethash op allowed) (member op allowed))
                       (el-hir-frame-read op capture))))
        (return-from el-hir-clean-return-p nil)))))

(defun el-hir-record-result (value)
  ;; A CL-BLOCK can forward a CATCH thunk through IDENTITY. Follow a
  ;; single straight-line thunk only when it has no other guest calls.
  (let ((invoke (el-hir-call-origin value)) guards body)
    (multiple-value-bind (name inputs) (el-hir-invocation invoke)
      (when (and name (eq (el-result-primitive name) 'identity) (= (length inputs) 1))
        (let* ((catch (el-hir-call-origin (car inputs)))
               (closure (and (eq (el-hir-operation catch) 'el-catch)
                             (el-hir-origin (second (el-hir-call-args catch)) :closure))))
          (when closure
            (setq body (first (miricl-compiler::hir-instruction-attributes closure)))
            (let* ((blocks (miricl-compiler::hir-function-blocks body))
                   (end (miricl-compiler::hir-block-terminator (first blocks))))
              (when (or (cdr blocks) (not (eq (miricl-compiler::hir-instruction-opcode end) :return)))
                (return-from el-hir-record-result nil))
              (push (cons name 'identity) guards)
              (setq invoke (el-hir-call-origin
                            (el-hir-input (first (miricl-compiler::hir-instruction-inputs end)) :values))))))))
    (multiple-value-bind (name inputs resolver) (el-hir-invocation invoke)
      (when (and name (eq (el-result-primitive name) 'record) inputs)
        (let ((tag (miricl-compiler::hir-primary-constant (car inputs))))
          (when (and tag (symbolp tag) (not (eq tag t))
                     (or (not body) (el-hir-clean-return-p body (list invoke resolver) t)))
            (cons (acons name 'record guards) tag)))))))

(defun el-hir-record-tags (value)
  ;; GNU tests (type-of ARG) against a dynamically read list of
  ;; structure tags. Remember the emitted read, never the source form.
  (let* ((arg (el-hir-input value :primary))
         (join (and arg (miricl-compiler::hir-value-producer arg)))
         (blocks (and (miricl-compiler::%hir-block-p join)
                      (miricl-compiler::hir-block-predecessors join))))
    (when (= (length blocks) 2)
      (let* ((test (some #'el-hir-false-input blocks))
             (mem (el-hir-call-origin test)))
        (multiple-value-bind (name args resolver) (el-hir-invocation mem)
          (when (and name (eq 'memq (el-result-primitive name)) (= (length args) 2))
            (let* ((kind (el-hir-call-origin (first args)))
                   (tags (el-hir-call-origin (second args)))
                   (var (and (eq (el-hir-operation tags) 'el-value)
                             (miricl-compiler::hir-primary-constant (first (el-hir-call-args tags))))))
              (multiple-value-bind (op params lookup) (el-hir-invocation kind)
                (when (and var (symbolp var) op (eq 'type-of (el-result-primitive op))
                           (= (length params) 1))
                  (let* ((v (first params)) (read (el-hir-call-origin v))
                         (input (if read (nth-value 1 (el-hir-frame-read read))
                                    (el-hir-input (el-hir-input v :cell-read) :cell-new)))
                         (param (el-hir-origin input :argument)))
                    (and param (eql 0 (first (miricl-compiler::hir-instruction-attributes param)))
                         (el-hir-clean-return-p (miricl-compiler::hir-value-owner value)
                                                (list mem resolver kind lookup read tags))
                         (list var name op))))))))))))

(defun el-hir-simple-result (value)
  ;; Only fresh miriel HIR, after predecessor refresh. Collect literal
  ;; alternatives together and guard every call contributing a type.
  (let ((pending (list value)) seen sources literals guards types)
    (loop while pending for item = (pop pending)
          unless (and seen (gethash item seen)) do
      (unless item (return-from el-hir-simple-result nil))
      (when (or seen pending)
        (unless seen (setq seen (make-hash-table :test 'eq)))
        (setf (gethash item seen) t))
      (let ((op (unless (consp item) (miricl-compiler::hir-value-producer item))))
        (cond
          ((consp item)
           ;; Find the latest store on every path. Mark shared history for
           ;; this key until all its paths have been visited. A different
           ;; key can reuse those marks when processing a later read.
           (let ((key (car item)) (paths (list (cdr item))))
             (loop while paths for node = (pop paths) do
               (loop
                 (unless node (return-from el-hir-simple-result nil))
                 (when (eq key (gethash node sources)) (return))
                 (setf (gethash node sources) key)
                 (cond ((eq key (car node))
                        ;; These private records feed one union. Queue an
                        ;; RHS only once, even if another key reused its mark.
                        (when (second node)
                          (push (second node) pending)
                          (setf (second node) nil))
                        (return))
                       ((null (car node)) (push (second node) paths)))
                 (setq node (cddr node))))))
          ((miricl-compiler::%hir-instruction-p op)
           (let ((args (miricl-compiler::hir-instruction-inputs op)))
             (case (el-hir-operation op)
               (:constant
                (let ((literal (first (miricl-compiler::hir-instruction-attributes op))))
                  (unless (or (integerp literal) (symbolp literal))
                    (return-from el-hir-simple-result nil))
                  (push literal literals)))
               ((:primary :values :copy) (push (first args) pending))
               (:cell-write (push (second args) pending))
               (el-write-eval-cell (push (fourth args) pending))
               ((:cell-read el-read-eval-cell)
                (unless sources
                  (setq sources (el-hir-local-sources (miricl-compiler::hir-value-owner item))))
                (push (gethash item sources) pending))
               (otherwise
                (multiple-value-bind (name operands) (el-hir-invocation (el-hir-origin item :call))
                  (let ((desc (el-call-result-description name (length operands))))
                    (unless desc (return-from el-hir-simple-result nil))
                    (push (caar desc) guards)
                    (when (cdr desc) (pushnew (cdr desc) types))))))))
          ((and (miricl-compiler::%hir-block-p op)
                (eq item (first (miricl-compiler::hir-block-parameters op)))
                (null (rest (miricl-compiler::hir-block-parameters op)))
                (miricl-compiler::hir-block-predecessors op))
           (dolist (block (miricl-compiler::hir-block-predecessors op))
             (let ((end (miricl-compiler::hir-block-terminator block)))
               (unless (eq (miricl-compiler::hir-instruction-opcode end) :jump)
                 (return-from el-hir-simple-result nil))
               (if (el-hir-false-input block)
                   (push nil literals)
                   (push (miricl-compiler::hir-forwarded-result end) pending)))))
          (t (return-from el-hir-simple-result nil)))))
    (when literals (pushnew (el-literal-result-type literals) types))
    (when (or types guards)
      (cons guards (if (cdr types) (cons (el-intern "or") types) (car types))))))

(defun el-range-transfer (op operands tests)
  (let ((bounds (make-hash-table :test 'eq)) (floatp nil) edges)
    (labels ((constrain (cell n smaller strict)
               (when (and (not (numberp cell)) (integerp n))
                 (let ((r (or (gethash cell bounds)
                              (setf (gethash cell bounds) (cons nil nil)))))
                   (if smaller
                       (let ((hi (if strict (1- n) n)))
                         (when (or (null (cdr r)) (< hi (cdr r))) (setf (cdr r) hi)))
                       (let ((lo (if strict (1+ n) n)))
                         (when (or (null (car r)) (> lo (car r))) (setf (car r) lo)))))))
             (ordered (a b strict)
               (unless (or (numberp a) (numberp b)) (push (cons a b) edges))
               (constrain a b t strict)
               (constrain b a nil strict))
             (interval (item)
               (if (integerp item) (cons item item)
                   (progn (setq floatp t) (gethash item bounds))))
             (combine (x y sub)
               (and x y (if sub (- x y) (+ x y)))))
      (dolist (test tests)
        (loop for (x y) on (cdr test) while y do
          (case (car test)
            ((< <=) (ordered x y (eq (car test) '<)))
            ((> >=) (ordered y x (eq (car test) '>)))
            (= (ordered x y nil) (ordered y x nil)))))
      ;; Transfer existing bounds along a <= b. A float intermediate
      ;; need not use the next integer, so don't shift strict edges.
      ;; A simple path visits each endpoint at most once.
      (loop repeat (length edges) do
        (let ((changed nil))
          (loop for (a . b) in edges do
            (when (constrain a (cdr (gethash b bounds)) t nil) (setq changed t))
            (when (constrain b (car (gethash a bounds)) nil nil) (setq changed t)))
          (unless changed (return))))
      (let* ((sub (member op '(- 1-)))
             (args (cond ((member op '(1+ 1-)) (list (car operands) 1))
                         ((and sub (null (cdr operands))) (cons 0 operands))
                         (t operands)))
             (initial (interval (if args (car args) 0)))
             (lo (car initial)) (hi (cdr initial)))
        (dolist (arg (cdr args))
          (let ((r (interval arg)))
            (setq lo (combine lo (if sub (cdr r) (car r)) sub)
                  hi (combine hi (if sub (car r) (cdr r)) sub))))
        (unless (and lo hi (> lo hi))
          (values (cons lo hi) floatp))))))

(defun el-range-result (expr alternatives fallback &optional unreachable)
  ;; GNU reflects the integer projection of a bounded comparison even
  ;; when returning the input itself. A marker can still be returned
  ;; unchanged. Never use this estimate to specialize an invocation.
  (let ((direct (eq (car expr) :input)) (input (second expr))
        (integer (el-intern "integer")) (star (el-intern "*"))
        ranges merged floats marker)
    (dolist (tests alternatives)
      (when (and direct (not (some (lambda (test) (member input (cdr test))) tests)))
        (return-from el-range-result nil))
      (multiple-value-bind (range floatp) (el-range-transfer (car expr) (cdr expr) tests)
        (unless range (return-from el-range-result nil))
        (when (and direct (null (car range)) (null (cdr range))) (setq marker t))
        (when floatp (setq floats t))
        (push range ranges)))
    ;; Merge overlapping or adjacent ranges. NIL denotes an open end.
    (dolist (r (sort ranges (lambda (a b) (and (car a) (or (null (car b)) (> (car a) (car b)))))))
      (let ((next (car merged)))
        (if (and next (or (null (cdr r)) (null (car next)) (>= (1+ (cdr r)) (car next))))
            (setf (car next) (car r)
                  (cdr next) (and (cdr next) (cdr r) (max (cdr next) (cdr r))))
            (push r merged))))
    (let ((types
            (if marker (list (el-intern "number-or-marker"))
                (append (when floats (list (el-intern "float")))
                        (loop for (lo . hi) in merged
                              collect (if (or lo hi) (list integer (or lo star) (or hi star)) integer))))))
      (unless unreachable (push (el-literal-result-type (list fallback)) types))
      (if (cdr types) (cons (el-intern "or") types) (car types)))))

(defun el-numeric-equality-result (n)
  ;; GNU relaxes numeric equality across integer and binary64 values.
  ;; Outside the exact integer range don't assume a unique conversion.
  (when (and (realp n) (not (el-nan-p n)) (not (el-infinite-p n))
             (< (abs n) (ash 1 53)))
    (let ((floats (if (zerop n) (list (el-intern "member") -0d0 0d0)
                      (list (el-intern "member") (float n 0d0)))))
      (multiple-value-bind (integer fraction) (truncate n)
        (if (zerop fraction)
            (list (el-intern "or") floats (list (el-intern "integer") integer integer))
            floats)))))

;; SUBR-TYPE describes the normal return of the emitted body. These are
;; estimates for Elisp reflection, never proofs for code generation.
(defun el-predicate-result (op positive literal fallback)
  (let ((type (case op
                ((eq eql)
                 (when (and (integerp literal) (or positive (eq op 'eql) (typep literal 'fixnum)))
                   (el-literal-result-type (list literal))))
                (integerp (el-intern "integer"))
                (stringp (el-intern "string")))))
    (when type
      (let ((matches (case op
                       (integerp (integerp fallback))
                       (stringp (el-string-p fallback))
                       (t (eql literal fallback)))))
        (cond ((not positive) (unless matches (list (el-intern "not") type)))
              (literal (el-literal-result-type (list literal fallback)))
              (matches type)
              (t (list (el-intern "or") type (el-literal-result-type (list fallback)))))))))

(defun el-restricted-input (id paths positive)
  ;; A surviving path has no literal fallback. Reflect singleton
  ;; alternatives together, preserving holes in integer sets.
  (let (literals)
    (dolist (path paths)
      (let* ((test (first path)) (op (car test)) (args (cdr test))
             (other (if (eq id (car args)) (second args) (car args))))
        (unless (and (null (cdr path)) (member id args)
                     (member op '(eq eql equal)) (= (length args) 2)
                     (or (integerp other) (and positive (symbolp other)))
                     (or positive (not (eq op 'eq)) (typep other 'fixnum)))
          (setq literals nil)
          (return))
        (push other literals)))
    (when (and literals (or positive (null (cdr paths))))
      (let ((type (el-literal-result-type literals)))
        (return-from el-restricted-input
          (if positive type (list (el-intern "not") type))))))
  (when (null (cdr paths))
    (let ((tests (car paths)) unary)
      (dolist (test tests)
        (let ((op (car test)) (args (cdr test)))
          (when (member id args)
            (cond
              ((null (cdr args))
               (setq unary (case op
                             (functionp (el-intern "function"))
                             (stringp (el-intern "string"))
                             (integerp (el-intern "integer"))
                             (floatp (el-intern "float"))
                             (natnump (list (el-intern "integer") 0 (el-intern "*")))
                             (otherwise
                              (and positive (consp op) (eq (car op) :predicate) (cdr op))))))
              ((and positive (= (length args) 2))
               (let ((other (if (eq id (car args)) (second args) (car args))))
                 (case op
                   ((eq eql equal)
                    (when (or (consp other) (floatp other))
                      (return-from el-restricted-input (el-intern (if (consp other) "cons" "float")))))
                   (=
                    (when (realp other)
                      (return-from el-restricted-input (el-numeric-equality-result other)))
                    (when (and (or (member (list 'integerp id) tests :test #'equal)
                                   (member (list 'floatp id) tests :test #'equal))
                               (or (member (list 'integerp other) tests :test #'equal)
                                   (member (list 'floatp other) tests :test #'equal)))
                      (return-from el-restricted-input
                        (list (el-intern "or") (el-intern "float") (el-intern "integer"))))))))))))
      (when unary
        (return-from el-restricted-input
          (if positive unary (list (el-intern "not") unary))))))
  (when (and positive
             (every (lambda (path) (every (lambda (test) (member (car test) '(< <= > >= =))) path))
                    paths))
    (el-range-result (list :input id) paths nil t)))

(defun el-hir-branch-result (function result)
  ;; Follow a two-way join back to its condition. An operand is either
  ;; a literal or the SSA identity of a lexical parameter cell.
  (let (allowed guards)
    (labels ((unknown () (return-from el-hir-branch-result nil))
             (accept (op)
               (unless allowed (setq allowed (make-hash-table :test 'eq)))
               (setf (gethash op allowed) t))
             (binding (v)
               (let ((read (el-hir-call-origin v)))
                 (if read (el-hir-frame-read read)
                     (let* ((cell (el-hir-input v :cell-read))
                            (binding (and cell (miricl-compiler::hir-lexical-identity cell))))
                       (when (and binding (not (miricl-compiler::hir-binding-captured-p binding)))
                         (values cell (el-hir-input cell :cell-new)))))))
             (cell (v &optional literalp)
               (multiple-value-bind (id init) (binding v)
                 (when id
                   (cond ((el-hir-origin init :argument) id)
                         (literalp
                          (let ((n (miricl-compiler::hir-primary-constant init)))
                            (and (realp n) n)))))))
             (operand (v equality)
               (multiple-value-bind (n literal) (miricl-compiler::hir-primary-constant v)
                 (cond ((realp n) n)
                       ((and equality literal (or (symbolp n) (consp n))) n)
                       (t (or (cell v t) (unknown))))))
             (nonreturning (v)
               (let ((invoke (el-hir-call-origin v)))
                 (multiple-value-bind (name inputs resolver) (el-hir-invocation invoke)
                   (declare (ignore inputs))
                   (let ((op (and name (el-result-operator name))))
                     (when (member op '(signal :nonreturning))
                       (accept invoke)
                       (accept resolver)
                       (push (cons name op) guards)
                       t)))))
             (decode (v)
               (let ((invoke (el-hir-call-origin v)))
                 (multiple-value-bind (name inputs resolver) (el-hir-invocation invoke)
                   (let ((op (or (and name (el-result-operator name)) (unknown))))
                     (accept invoke)
                     (accept resolver)
                     (push (cons name op) guards)
                     (cons op (loop for arg in inputs collect (operand arg (member op '(eq eql equal)))))))))
             (parents (v)
               (let* ((arg (el-hir-input v :primary))
                      (b (and arg (miricl-compiler::hir-value-producer arg))))
                 (when (and (miricl-compiler::%hir-block-p b)
                            (equal (list arg) (miricl-compiler::hir-block-parameters b)))
                   (let ((ps (miricl-compiler::hir-block-predecessors b)))
                     (and (= (length ps) 2) ps)))))
             (arm (b)
               (let ((end (miricl-compiler::hir-block-terminator b)))
                 (and (eq (miricl-compiler::hir-instruction-opcode end) :jump)
                      (el-hir-input (miricl-compiler::hir-forwarded-result end) :values))))
             (comparison (test restricted)
               (unless (case (car test)
                         ((< <= > >= =) (cddr test))
                         ((eq eql equal) (and restricted (= (length test) 3)))
                         ((integerp stringp natnump floatp functionp) (and restricted (= (length test) 2)))
                         (otherwise (and restricted (= (length test) 2) (consp (car test))
                                         (eq (caar test) :predicate))))
                 (unknown))
               test)
             (pending-call (v)
               (let ((invoke (el-hir-call-origin v)))
                 (when (eq (el-hir-operation invoke) 'el-late-call)
                   (let ((site (miricl-compiler::hir-primary-constant (first (el-hir-call-args invoke)))))
                     (when (el-result-pending-call-p site)
                       (accept invoke)
                       (push (cons site :pending) guards))))))
             (connective (ps)
               (dolist (b ps (unknown))
                 (multiple-value-bind (test positive) (el-hir-forwarded-test b)
                   (when test
                     (return (values test
                                     (arm (if (eq b (car ps)) (second ps) (car ps)))
                                     (if positive :or :and)))))))
             (alternatives (v first &optional restricted)
               ;; Partition a homogeneous short-circuit chain into
               ;; alternatives. No distribution of nested AND over OR.
               (let (kind tests)
                 (loop for ps = (parents v) while ps do
                   (multiple-value-bind (test more op) (connective ps)
                     (when (and kind (not (eq kind op))) (unknown))
                     ;; A true AND must pass the remaining tests. A
                     ;; pending call contributes no predicate and no
                     ;; earlier fact about the input crosses that call.
                     (if (and (eq restricted :input) (eq op :and) (pending-call test))
                         (setq tests nil)
                         (push (comparison (decode test) restricted) tests))
                     (setq kind op v more)))
                 (push (comparison (or first (decode v)) restricted) tests)
                 (if (eq kind :or) (mapcar #'list tests) (list tests))))
             (restricted (test id positive)
               (when (and (not positive) (parents test)) (unknown))
               (el-restricted-input id (alternatives test nil :input) positive))
             (predicate (test id positive other)
               (when (nonreturning other) (return-from predicate (restricted test id positive)))
               (unless (el-hir-origin other :constant) (unknown))
               (let* ((fallback (miricl-compiler::hir-primary-constant other))
                      (predicate (unless (parents test) (decode test)))
                      (args (cdr predicate))
                      (literal (if (eq id (car args)) (second args) (first args))))
                 (cond ((and (or (integerp fallback) (symbolp fallback)) (member id args)
                             (case (car predicate)
                               ((integerp stringp) (null (cdr args)))
                               ((eq eql) (and (= (length args) 2) (integerp literal)))))
                        (el-predicate-result (car predicate) positive literal fallback))
                       ((and positive (symbolp fallback))
                        (el-range-result (list :input id) (alternatives test predicate) fallback)))))
             (arithmetic (test yes no)
               (unless (and (el-hir-origin no :constant)
                            (null (miricl-compiler::hir-primary-constant no))) (unknown))
               (let* ((expr (decode yes)) (op (car expr)))
                 (unless (case op ((+ -) t) ((1+ 1-) (= (length expr) 2))) (unknown))
                 (when (some #'floatp (cdr expr)) (unknown))
                 (el-range-result expr (alternatives test nil) nil)))
             (surviving-arithmetic (test value)
               (let ((expr (decode value)))
                 (unless (case (car expr) ((+ -) t) ((1+ 1-) (= (length expr) 2))) (unknown))
                 (alternatives test nil t)
                 (el-intern "number")))
             (join (pending)
               ;; Join calls and guarded reads even when an arm contains
               ;; another IF. A returned input needs its own incoming test.
               (let (types)
                 (loop while pending for block = (pop pending) for v = (arm block)
                       for ps = (parents v) for id = (cell v) do
                   (cond
                     (ps (setq pending (append ps pending)))
                     ((el-hir-origin v :constant)
                      (let ((n (miricl-compiler::hir-primary-constant v)))
                        (unless (or (integerp n) (symbolp n)) (unknown))
                        (pushnew (el-literal-result-type (list n)) types :test #'equal)))
                     (id
                      (let* ((edge (or (el-hir-incoming-branch block) (unknown)))
                             (test (first (miricl-compiler::hir-instruction-inputs edge)))
                             (positive (eq block (first (miricl-compiler::hir-instruction-attributes edge))))
                             (type (or (restricted test id positive) (unknown))))
                        (if (and (consp type) (eq (car type) (el-intern "or")))
                            (dolist (item (cdr type)) (pushnew item types :test #'equal))
                            (pushnew type types :test #'equal))))
                     (t
                      (let ((invoke (el-hir-call-origin v)))
                        (multiple-value-bind (name inputs resolver) (el-hir-invocation invoke)
                          (let ((desc (or (el-call-result-description name (length inputs)) (unknown))))
                            (accept invoke)
                            (accept resolver)
                            (push (caar desc) guards)
                            (when (cdr desc) (pushnew (cdr desc) types :test #'equal))))))))
                 (if (cdr types) (cons (el-intern "or") types) (car types))))
             (branch (ps &optional id)
               (let* ((end (and ps (el-hir-incoming-branch (first ps)))))
                 (unless (and end (eq end (el-hir-incoming-branch (second ps))))
                   (if id (unknown) (return-from branch (join ps))))
                 (let* ((arms (miricl-compiler::hir-instruction-attributes end))
                        (yes (arm (first arms))) (no (arm (second arms)))
                        (test (first (miricl-compiler::hir-instruction-inputs end)))
                        (left (cell yes)) (right (cell no)))
                   (cond (id (cond ((nonreturning no) (restricted test id t))
                                   ((nonreturning yes) (restricted test id nil))))
                         ((and (or left right)
                               (not (el-hir-origin (if left no yes) :constant)))
                          (join ps))
                         (left (predicate test left t no))
                         (right (predicate test right nil yes))
                         ((nonreturning yes) (surviving-arithmetic test no))
                         ((nonreturning no) (surviving-arithmetic test yes))
                         (t (arithmetic test yes no))))))
             (guarded-read (id)
               ;; WHEN/UNLESS followed by a read in the join block.
               ;; Traverse successive guards back to the earliest test,
               ;; retaining the closest applicable refinement.
               (let ((block (find-if (lambda (b)
                                       (member (miricl-compiler::hir-value-producer result)
                                               (miricl-compiler::hir-block-instructions b)))
                                     (miricl-compiler::hir-function-blocks function)))
                     seen type)
                 (loop while block for ps = (miricl-compiler::hir-block-predecessors block)
                       while (and (= (length ps) 2) (el-hir-incoming-branch (first ps))) do
                   (when (member block seen) (unknown))
                   (push block seen)
                   (let ((fact (branch ps id)))
                     (setq type (or type fact)))
                   (setq block (first (miricl-compiler::hir-block-predecessors (first ps)))))
                 type)))
      (let* ((ps (parents result))
             (id (unless ps (cell result)))
             (type (cond (ps (branch ps)) (id (guarded-read id)))))
          (unless type (unknown))
          ;; The checked accessor builds signal data with LIST and stores
          ;; through ASET. Index zero could change the tag itself.
          (when (some (lambda (g) (and (consp (cdr g)) (eq (cadr g) :predicate))) guards)
            (dolist (block (miricl-compiler::hir-function-blocks function))
              (dolist (op (miricl-compiler::hir-block-instructions block))
                (when (eq (miricl-compiler::hir-instruction-opcode op) :call)
                  (multiple-value-bind (name args resolver) (el-hir-invocation op)
                    (let ((kind (and name (el-result-primitive name))))
                      (when (or (eq kind 'list)
                                (and id (eq kind 'aset) (= (length args) 3)
                                     ;; SETF may bind its target to a fresh temporary.
                                     (or (eq (cell (first args)) id)
                                         (eq (cell (nth-value 1 (binding (first args)))) id))
                                     (typep (miricl-compiler::hir-primary-constant (second args))
                                            '(integer 1 *))))
                        (push (cons name kind) guards)
                        (accept op)
                        (accept resolver))))))))
          (unless (el-hir-clean-return-p function allowed) (unknown))
          (cons guards type)))))

(defun el-hir-result-description (value)
  (or (el-hir-simple-result value)
      (el-hir-record-result value)
      (and *el-lexical* (el-hir-branch-result (miricl-compiler::hir-value-owner value) value))))
