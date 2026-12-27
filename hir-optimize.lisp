;;;; Small semantic HIR passes. Facts belong to this invocation, never the IR.
(in-package :miricl-compiler)


(defun hir-forward-blocks (function &optional roots)
  "Return a topological order or NIL on a cycle, reverse postorder and the
visited set. ROOTS adds exceptional entries to the ordinary entry."
  (declare (type simple-vector function) (type list roots))
  ;; Each block schedules one finish marker and at most two edges. Only an
  ;; edge to an unfinished ancestor closes a cycle. The second value also
  ;; puts ordinary nested arms before their join in cyclic functions.
  (let ((seen (make-array (hir-function-block-count function) :initial-element nil))
        (work (cons (hir-function-entry function) roots)) (order nil) (cyclic nil))
    (declare (type simple-vector seen) (type list work order))
    (loop while work do
      (let* ((start (pop work)) (block (or start (pop work))) (id (hir-block-id block)))
        (declare (type simple-vector block) (type (unsigned-byte 32) id))
        (cond ((null start) (setf (svref seen id) t) (push block order))
              ((eq (svref seen id) :active) (setq cyclic t))
              ((null (svref seen id))
               (setf (svref seen id) :active)
               (push block work) (push nil work)
               (dolist (target (hir-instruction-attributes (hir-block-terminator block)))
                 (push target work))))))
    (values (unless cyclic order) order seen)))

(defun hir-optimization-barriers (unit &optional fuel)
  ;; Structural captures are barriers independently of client flags. Include
  ;; every registered landing too, even when its last closure disappeared.
  (let ((barriers (make-hash-table :test 'eq)))
    (dolist (function (hir-unit-functions unit))
      (when (and fuel (minusp (decf fuel (1+ (hir-function-block-count function)))))
        (return-from hir-optimization-barriers nil))
      (dolist (identity (hir-function-captures function))
        (when (and fuel (minusp (decf fuel))) (return-from hir-optimization-barriers nil))
        (if (%hir-binding-p identity)
            (setf (gethash (hir-binding-cell identity) barriers) t)
            (setf (gethash (hir-target-owner identity) barriers) t)))
      (dolist (block (hir-function-blocks function))
        (dolist (instruction (hir-block-instructions block))
          (when (and fuel (minusp (decf fuel))) (return-from hir-optimization-barriers nil))
          (case (hir-instruction-opcode instruction)
            (:block-enter
             (when (hir-target-captured-p (first (hir-instruction-attributes instruction)))
               (setf (gethash function barriers) t)))
            (:capture
             (let ((identity (second (hir-instruction-attributes instruction))))
               (if (%hir-binding-p identity)
                   (setf (gethash (hir-binding-cell identity) barriers) t)
                   (setf (gethash (hir-target-owner identity) barriers) t))))))))
    barriers))

(defun hir-private-cells (function barriers)
  (let ((cells (make-hash-table :test 'eq)))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (hir-block-instructions block))
        (when (and (eq (hir-instruction-opcode instruction) :cell-new)
                   (eq (hir-value-kind (first (hir-instruction-inputs instruction))) :single)
                   (not (gethash (hir-instruction-output instruction) barriers)))
          (setf (gethash (hir-instruction-output instruction) cells) t))))
    (when (zerop (hash-table-count cells)) (return-from hir-private-cells cells))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (loop for input in (hir-instruction-inputs instruction) for position from 0 do
          (unless (and (zerop position)
                       (member (hir-instruction-opcode instruction) '(:cell-read :cell-write))
                       (hir-instruction-output instruction)
                       (eq (hir-value-kind (hir-instruction-output instruction)) :single)
                       (or (eq (hir-instruction-opcode instruction) :cell-read)
                           (eq (hir-value-kind (second (hir-instruction-inputs instruction))) :single)))
            (remhash input cells)))))
    cells))

(defun hir-tail-reference-p (value function binding sources)
  ;; A code fact alone cannot distinguish two instances of a closure.
  ;; Require the very cell captured from the defining LABELS contour.
  (let ((source (hir-value-producer value)))
    (and (eq (hir-value-owner value) function) (%hir-instruction-p source)
         (if binding
             (and (eq :cell-read (hir-instruction-opcode source))
                  (eq (hir-binding-owner binding) (hir-function-parent function))
                  (eq (hir-local-function (hir-binding-local binding)) function)
                  (let* ((init (first (gethash value sources)))
                         (closure (and init (hir-value-producer init))))
                    (and (%hir-instruction-p closure) (eq :closure (hir-instruction-opcode closure))
                         (eq function (first (hir-instruction-attributes closure)))))
                  (let ((capture (hir-value-producer (first (hir-instruction-inputs source)))))
                    (and (%hir-instruction-p capture) (eq :capture (hir-instruction-opcode capture))
                         (destructuring-bind (index identity) (hir-instruction-attributes capture)
                           (and (eq identity binding) (< index 512)
                                (eq binding (nth index (hir-function-captures function))))))))
             (and (null (hir-function-parent function))
                  (eq :function-reference (hir-instruction-opcode source))
                  (eq (first (hir-instruction-attributes source)) (hir-function-name function))
                  (not (eq (second (hir-instruction-attributes source)) 'notinline)))))))

(defun hir-tail-context-p (function block call arity index fuel)
  ;; Full-value forwarding can pass through the implicit BLOCK.
  (let* ((inputs (hir-instruction-inputs call))
         (end (hir-block-terminator block)) (kind (hir-instruction-opcode end))
         (next (first (hir-instruction-attributes end))))
    (and (= (length (cddr inputs)) arity)
         (hir-only-use-p index (hir-instruction-output call) end (if (eq kind :block-return) 2 0))
         (native-tail-environment-p (first inputs) function 32)
         (or (eq kind :return)
             (and next (member kind '(:jump :block-return))
                  (native-tail-forward-p next block t nil fuel))))))

(defun hir-self-tail-plan (candidate barriers sources fuel)
  (destructuring-bind (function binding definition blocks) candidate
    (let ((parameters (hir-function-parameters function))
          (*hir-inline-growth-policy* (hir-function-optimization-policy function)))
      (when (or (gethash function barriers) (>= (hir-function-debug-level function) 2)
                (>= (ash *hir-inline-growth-policy* -4) 3)
                (> (hir-function-value-count function) 512) (> (hir-function-block-count function) 128)
                (nthcdr 16 parameters) (intersection parameters lambda-list-keywords))
        (return-from hir-self-tail-plan nil))
      (let* ((entry (hir-function-entry function)) (body (hir-block-instructions entry))
             (arity (length parameters)) (check (pop body))
             (index (hir-instruction-use-index function fuel))
             (environment (hir-function-environment function)) (cells nil) (sites nil)
             (growth (- (hir-inline-limit :growth) 24)))
        (unless (and index (eq entry (first (hir-function-blocks function)))
                     (null (hir-block-predecessors entry)) check
                     (eq (hir-instruction-opcode check) :check-arguments)
                     (equal (hir-instruction-attributes check) (list arity arity)))
          (return-from hir-self-tail-plan nil))
        (let ((private (hir-private-cells function barriers)))
          ;; Only the original entry checks arity and allocates these cells.
          ;; Per-activation inner bindings and scoped checks stay in the loop.
          (dotimes (i arity)
            (let ((arg (pop body)) (cell (pop body)))
              (unless (and arg cell (eq :argument (hir-instruction-opcode arg))
                           (eql i (first (hir-instruction-attributes arg)))
                           (eq :cell-new (hir-instruction-opcode cell))
                           (hir-only-use-p index (hir-instruction-output arg) cell 0)
                           (gethash (hir-instruction-output cell) private))
                (return-from hir-self-tail-plan nil))
              (push (hir-instruction-output cell) cells)))
          ;; An uncaptured implicit block has no runtime extent.
          (when (and (second body) (eq :block-enter (hir-instruction-opcode (first body)))
                     (eq :block-environment (hir-instruction-opcode (second body)))
                     (not (hir-target-captured-p (first (hir-instruction-attributes (first body))))))
            (setq environment (hir-instruction-output (second body)) body (cddr body)))
          (dolist (block blocks)
            (let* ((call (car (last (hir-block-instructions block))))
                   (ref (second (hir-instruction-inputs call))))
              (when (and (eq call (gethash ref (cdr definition)))
                         (hir-only-use-p index ref call 1)
                         (hir-tail-reference-p ref function binding sources)
                         (hir-tail-context-p function block call arity index fuel))
                (push (cons block call) sites))))
          ;; Charge each inserted write and its fresh register, plus
          ;; control and polling. No callee body is copied.
          (when (and sites (not (minusp (decf (car fuel) (* (length sites) (+ 2 (* 2 arity))))))
                     (<= (* (length sites) 6 (1+ arity)) growth))
            (list function definition environment body (nreverse cells) sites)))))))

(defun hir-install-self-tail (plan mode)
  (destructuring-bind (*hir-function* definition environment body cells sites) plan
    (let* ((entry (hir-function-entry *hir-function*))
           (header (make-hir-block-record 1 nil body (hir-block-terminator entry) nil environment))
           (removed (make-hash-table :test 'eq)) (values (hir-function-values *hir-function*)))
      (setf (hir-block-instructions entry) (ldiff (hir-block-instructions entry) body)
            (hir-block-terminator entry) (make-hir-instruction-record :jump nil nil (list header) nil :control)
            (cdr (hir-function-blocks *hir-function*)) (cons header (cdr (hir-function-blocks *hir-function*))))
      (incf (hir-function-block-count *hir-function*))
      (dolist (cell cells)
        (setf (hir-binding-assigned-p (first (hir-instruction-attributes (hir-value-producer cell)))) t))
      (dolist (site sites)
        (let ((call (cdr site)) (ref (second (hir-instruction-inputs (cdr site)))))
          (remhash ref (cdr definition))
          (setf (gethash ref removed) t (gethash (hir-instruction-output call) removed) t)))
      (when (zerop (hash-table-count (cdr definition))) (setf (cdr definition) nil))
      (loop for block in (hir-function-blocks *hir-function*) for id from 0 do
        (setf (hir-block-id block) id
              (hir-block-instructions block)
              (delete-if (lambda (op) (gethash (hir-instruction-output op) removed))
                         (hir-block-instructions block))))
      (dolist (site sites)
        (let* ((block (if (eq (car site) entry) header (car site))) (call (cdr site))
               (*hir-origin* (hir-instruction-origin call)) (*hir-safety-level* (hir-instruction-safety-level call))
               (*hir-block* (make-hir-block-record)))
          ;; Snapshot every operand before rebinding. Native backedges to a
          ;; retained header supply the checkpoint after private local writes.
          ;; HIR jumps do not poll, and an empty header can be forwarded.
          (when (or (not (eq mode :native)) (null (hir-block-instructions header)))
            (hir-emit :poll nil nil nil :control))
          (loop for cell in cells for value in (cddr (hir-instruction-inputs call)) do
            (hir-emit :cell-write (list cell value) :single nil :write))
          (hir-terminate :jump nil (list header))
          (setf (hir-block-instructions block)
                  (nconc (hir-block-instructions block) (nreverse (hir-block-instructions *hir-block*)))
                (hir-block-terminator block) (hir-block-terminator *hir-block*))
          (compiler-statistic :optimization/hir-self-tail)))
      ;; File call references still use value identity at this point.
      ;; Renumber before publishing any registers or deriving new facts.
      (setf (hir-function-values *hir-function*)
        (delete-if (lambda (v) (gethash v removed))
                   (nconc values (nreverse (ldiff (hir-function-values *hir-function*) values)))))
      (loop with id = 0 for value in (hir-function-values *hir-function*)
            do (setf (hir-value-id value) id) (incf id)
            finally (setf (hir-function-value-count *hir-function*) id))
      (hir-refresh-predecessors *hir-function*))))

(defun hir-closure-owners (unit fuel)
  ;; A movable callback has one closure site and no descendants.
  (let ((owners (make-hash-table :test 'eq)))
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf (car fuel) (1+ (hir-function-block-count function))))
        (return-from hir-closure-owners nil))
      (setf (gethash (hir-function-parent function) owners) :parent)
      (dolist (block (hir-function-blocks function))
        (dolist (ins (hir-block-instructions block))
          (when (minusp (decf (car fuel))) (return-from hir-closure-owners nil))
          (when (eq :closure (hir-instruction-opcode ins))
            (let ((child (first (hir-instruction-attributes ins))))
              (setf (gethash child owners) (if (gethash child owners) :shared ins)))))))
    owners))

(defun hir-moved-location (origin operators)
  ;; Preserve coordinates, macro expansions, nested inline names and
  ;; miriclj request identity. CL chains keep their twelve innermost names.
  (let ((entry (cddr origin)))
    (unless (logbitp 2 (svref entry 0))
      (if (= (length entry) 12)
          (setq entry (concatenate 'simple-vector entry (vector operators)))
          (let ((names (concatenate 'simple-vector operators (svref entry 12))))
            (setq entry (copy-seq entry))
            (setf (svref entry 12) (subseq names (max 0 (- (length names) 12)))))))
    (list* 'hir-location *hir-function* entry)))

(defun hir-self-tail-loops (unit candidates mode)
  ;; Only fresh source lowering has the transient direct-call tables. Resolve
  ;; all lexical targets on the unchanged graph before installing any loops.
  (let ((barriers (hir-optimization-barriers unit 65536)) (remaining 65536) (plans nil))
    (when barriers
      ;; The exact capture load must refer to a cell initialized directly by
      ;; the child closure. Spend the general primary-flow and forwarding
      ;; budgets on that full alias audit and independent function plans.
      (let ((sources (when (some #'second candidates) (make-hash-table :test 'eq))))
        (when sources (hir-local-callee-flow unit barriers sources nil 196608))
        (dolist (candidate candidates)
          (when (minusp (decf remaining)) (return))
          (let* ((allowance (min 4096 remaining)) (fuel (list allowance))
                 (plan (hir-self-tail-plan candidate barriers sources fuel)))
            (decf remaining (- allowance (max 0 (car fuel))))
            ;; Later exhaustion cannot invalidate a complete plan.
            (when (and plan (not (minusp (car fuel)))) (push plan plans))))
        (dolist (plan plans) (hir-install-self-tail plan mode))))))

(defun hir-copy-instruction (instruction value)
  (declare (type simple-vector instruction value))
  ;; Keep the result identity and its scoped assertion. Moving its declaration
  ;; onto VALUE would incorrectly extend that declaration's lexical scope.
  (compiler-statistic :optimization/hir-copy (hir-instruction-opcode instruction))
  (setf (hir-instruction-opcode instruction) :copy
        (hir-instruction-inputs instruction) (list value)
        (hir-instruction-attributes instruction) nil
        (hir-instruction-effect instruction) :pure))

(defun hir-forward-private-cells (function cells)
  (declare (type simple-vector function) (type hash-table cells))
  (when (zerop (hash-table-count cells)) (return-from hir-forward-private-cells nil))
  ;; Promote reaching definitions to SSA values. A join needs no phi when
  ;; every predecessor supplies the identical value. Differing definitions
  ;; and unvisited loop backedges retain their cells.
  ;; KILLS has disjoint keys. A written cell loses its initializer fact,
  ;; and a landing block loses all incoming mutable facts.
  (let ((out (make-hash-table :test 'eq)) (immutable (make-hash-table :test 'eq))
        (kills (make-hash-table :test 'eq)) (reads (make-hash-table :test 'eq))
        (blocks (hir-function-blocks function))
        (fuel (min 65536 (* 8 (the (unsigned-byte 32) (hir-function-value-count function))))))
    (declare (type (integer 0 65536) fuel) (type list blocks))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (case (hir-instruction-opcode instruction)
          (:cell-write
           (setf (gethash (first (hir-instruction-inputs instruction)) kills) t))
          ;; Dominance includes a landing edge from each lexical entry.
          ;; Terminator predecessors alone cannot justify a copy there.
          (:block-enter
           (setf (gethash (hir-target-block (first (hir-instruction-attributes instruction))) kills) t)))))
    (maphash (lambda (cell private)
               (declare (ignore private))
               (unless (gethash cell kills)
                 (setf (gethash cell immutable)
                   (first (hir-instruction-inputs (hir-value-producer cell)))))) cells)
    (when (and (cdr blocks) (< (hash-table-count immutable) (hash-table-count cells)))
      (multiple-value-bind (forward order seen) (hir-forward-blocks function)
        (declare (ignore forward) (type simple-vector seen) (type list order))
        ;; Reads in the rest of the inventory still count for dead stores.
        (let ((rest nil))
          (dolist (block blocks)
            (unless (svref seen (the (unsigned-byte 32) (hir-block-id block))) (push block rest)))
          (setq blocks (nconc order rest)))))
    (dolist (block blocks)
      (let* ((predecessors (unless (gethash block kills) (hir-block-predecessors block)))
             (state (car (gethash (first predecessors) out))))
        (when (cdr predecessors)
          (let ((incoming state))
            (setq state nil)
            (dolist (entry incoming)
              (when (zerop fuel) (return))
              (let ((same t))
                (dolist (previous (cdr predecessors))
                  (when (zerop fuel) (setq same nil) (return))
                  (decf fuel)
                  (let ((record (gethash previous out)))
                    (unless (and record (eq (cdr entry) (gethash (car entry) (cdr record))))
                      (setq same nil) (return))))
                (when same (push entry state))))))
        (dolist (instruction (hir-block-instructions block))
          (let* ((inputs (hir-instruction-inputs instruction))
                 (cell (first inputs)))
            (case (hir-instruction-opcode instruction)
              (:cell-new
               ;; Read-only initializers are already known in IMMUTABLE.
               ;; Only assigned cells need per-edge reaching definitions.
               (when (and (gethash (hir-instruction-output instruction) cells)
                          (gethash (hir-instruction-output instruction) kills))
                 (push (cons (hir-instruction-output instruction) cell) state)))
              (:cell-write
               (when (gethash cell cells)
                 ;; Never mutate an inherited alist entry shared with a sibling.
                 (push (cons cell (second inputs)) state)))
              (:cell-read
               (when (gethash cell cells)
                 (let ((value (or (cdr (assoc cell state)) (gethash cell immutable))))
                   (if value (hir-copy-instruction instruction value)
                       (progn
                         (setf (gethash cell reads) t)
                         ;; An observed load is a reaching definition until a
                         ;; write. Private cells cannot change through aliases.
                         (push (cons cell (hir-instruction-output instruction)) state)))))))))
        ;; Terminal blocks cannot supply a successor's reaching definitions.
        (when (and state (hir-instruction-attributes (hir-block-terminator block)))
          (let ((seen (make-hash-table :test 'eq)) (definitions nil))
            (dolist (entry state)
              (unless (gethash (car entry) seen)
                (setf (gethash (car entry) seen) (cdr entry)) (push entry definitions)))
            ;; Keep only the last definition. Empty and unknown predecessors
            ;; both supply no facts; the table makes join lookups constant-time.
            (setf (gethash block out) (cons definitions seen))))))
    ;; A private cell with no remaining reads has no observable stores.
    ;; Keep the stored expression and SETQ's primary result, in their order.
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (hir-block-instructions block))
        (when (and (eq (hir-instruction-opcode instruction) :cell-write)
                   (gethash (first (hir-instruction-inputs instruction)) cells)
                   (not (gethash (first (hir-instruction-inputs instruction)) reads)))
          (hir-copy-instruction instruction (second (hir-instruction-inputs instruction))))))))

(defun hir-constant-fact (instruction facts)
  (declare (type simple-vector instruction facts))
  ;; NIL is bottom (not evaluated yet), :UNKNOWN is top, and a cons contains
  ;; the known primary value, including NIL. Multiple-value cardinality is
  ;; deliberately not represented by this lattice.
  (let ((inputs (hir-instruction-inputs instruction)))
    (case (hir-instruction-opcode instruction)
      (:constant (hir-instruction-attributes instruction))
      ((:copy :primary) (svref facts (the (unsigned-byte 32) (hir-value-id (first inputs)))))
      (:cell-write (svref facts (the (unsigned-byte 32) (hir-value-id (second inputs)))))
      (:values (if inputs (svref facts (the (unsigned-byte 32) (hir-value-id (first inputs)))) (list nil)))
      (:truth
       (let ((fact (svref facts (the (unsigned-byte 32) (hir-value-id (first inputs))))))
         (if (consp fact) (list (not (null (car fact)))) fact)))
      (:value-ref
       (let* ((producer (hir-value-producer (first inputs)))
              (index (first (hir-instruction-attributes instruction))))
         (cond ((and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :values))
                (let ((value (nth index (hir-instruction-inputs producer))))
                  (if value (svref facts (the (unsigned-byte 32) (hir-value-id value))) (list nil))))
               ((zerop index) (svref facts (the (unsigned-byte 32) (hir-value-id (first inputs)))))
               (t :unknown))))
      (otherwise :unknown))))

(defun hir-constant-join (left right)
  ;; EQ preserves object identity. Numbers and characters may be coalesced as
  ;; file constants, but this pass needs no such permission or host arithmetic.
  (cond ((null left) right) ((null right) left)
        ((and (consp left) (consp right) (eq (car left) (car right))) left)
        (t :unknown)))

(defun hir-update-constant (value fact facts)
  (declare (type simple-vector value facts))
  (let* ((id (hir-value-id value)) (old (svref facts id)) (new (hir-constant-join old fact)))
    (declare (type (unsigned-byte 32) id))
    (unless (or (eq old new) (and (consp old) (consp new) (eq (car old) (car new))))
      (setf (svref facts id) new) t)))

(defun hir-constant-edge (block successor edges live)
  (declare (type simple-vector block successor edges live))
  (let ((id (hir-block-id block)))
    (declare (type (unsigned-byte 32) id))
    (unless (member successor (svref edges id) :test #'eq)
      (push successor (svref edges id))
      (setf (svref live (the (unsigned-byte 32) (hir-block-id successor))) t) t)))

(defun hir-propagate-constants (function)
  (declare (type simple-vector function))
  (multiple-value-bind (forward order)
      (let ((blocks (hir-function-blocks function)))
        (if (and (null (cdr blocks))
                 (null (hir-instruction-attributes (hir-block-terminator (first blocks)))))
            (values blocks blocks) (hir-forward-blocks function)))
   (let ((facts (make-array (hir-function-value-count function) :initial-element nil))
        (live (make-array (hir-function-block-count function) :initial-element nil))
        (edges (make-array (hir-function-block-count function) :initial-element nil)) (changed t)
        (fuel (min 65536 (* 8 (the (unsigned-byte 32) (hir-function-value-count function))))))
    (declare (type (integer -1 65536) fuel) (type simple-vector facts live edges))
    (setf (svref live (the (unsigned-byte 32) (hir-block-id (hir-function-entry function)))) t)
    ;; Bounded fixed point. If incomplete, apply none of its provisional facts.
      (loop while changed do
        (setq changed nil)
        (dolist (block order)
          (when (svref live (the (unsigned-byte 32) (hir-block-id block)))
            (when (minusp (decf fuel))
              (compiler-statistic :decision-coverage/constant-branch :analysis-budget)
              (return-from hir-propagate-constants nil))
            (when (hir-block-parameters block)
              (let ((fact nil))
                (dolist (predecessor (hir-block-predecessors block))
                  (when (member block (svref edges (the (unsigned-byte 32) (hir-block-id predecessor))) :test #'eq)
                    (let* ((end (hir-block-terminator predecessor))
                           (inputs (hir-instruction-inputs end)))
                      (setq fact (hir-constant-join fact
                        (if (member (hir-instruction-opcode end) '(:jump :block-return))
                            (let ((value (car (last inputs))))
                              (if value (svref facts (the (unsigned-byte 32) (hir-value-id value))) :unknown)) :unknown))))))
                (when (hir-update-constant (first (hir-block-parameters block)) fact facts)
                  (setq changed t))))
            (dolist (instruction (hir-block-instructions block))
              (when (minusp (decf fuel))
                (compiler-statistic :decision-coverage/constant-branch :analysis-budget)
                (return-from hir-propagate-constants nil))
              (when (and (hir-instruction-output instruction)
                         (not (eq (svref facts (the (unsigned-byte 32) (hir-value-id (hir-instruction-output instruction)))) :unknown)))
                (when (hir-update-constant (hir-instruction-output instruction)
                        (hir-constant-fact instruction facts) facts)
                  (setq changed t))))
            (let* ((end (hir-block-terminator block))
                   (successors (hir-instruction-attributes end)))
              (if (eq (hir-instruction-opcode end) :branch)
                  (let ((fact (svref facts (the (unsigned-byte 32) (hir-value-id (first (hir-instruction-inputs end)))))))
                    (dolist (successor (cond ((eq fact :unknown) successors)
                                            ((consp fact) (list (if (car fact) (first successors) (second successors))))))
                      (when (hir-constant-edge block successor edges live) (setq changed t))))
                  (dolist (successor successors)
                    (when (hir-constant-edge block successor edges live) (setq changed t)))))))
        ;; In a DAG, every executable predecessor and dominating definition
        ;; was solved before its consumer. No provisional fact needs a sweep.
        (when forward (setq changed nil)))
      (dolist (block (hir-function-blocks function))
        (when (svref live (the (unsigned-byte 32) (hir-block-id block)))
          (dolist (instruction (hir-block-instructions block))
            (let* ((output (hir-instruction-output instruction))
                   (fact (and output (svref facts (the (unsigned-byte 32) (hir-value-id output))))))
              (when (and (consp fact) (eq (hir-value-kind output) :single)
                         (member (hir-instruction-opcode instruction) '(:copy :primary :truth :value-ref)))
                (compiler-statistic :optimization/hir-constant)
                (setf (hir-instruction-opcode instruction) :constant
                      (hir-instruction-inputs instruction) nil
                      (hir-instruction-attributes instruction) (list (car fact))
                      (hir-instruction-effect instruction) :pure))))
          (let ((end (hir-block-terminator block)))
            (when (eq (hir-instruction-opcode end) :branch)
              (let ((fact (svref facts (the (unsigned-byte 32) (hir-value-id (first (hir-instruction-inputs end)))))))
                (if (consp fact)
                    (progn
                      (compiler-statistic :optimization/hir-constant-branch)
                      (setf (hir-instruction-attributes end)
                              (list (if (car fact) (first (hir-instruction-attributes end))
                                        (second (hir-instruction-attributes end))))
                            (hir-instruction-opcode end) :jump
                            (hir-instruction-inputs end) nil)
                      (compiler-statistic :decision/constant-branch :applied))
                    (compiler-statistic :decision/constant-branch
                      (if (eq fact :unknown) :unknown-test :unresolved-test))))))))
    (compiler-statistic :decision-coverage/constant-branch :measured)
    t)))

(defun hir-simplify-cfg (function)
  (declare (type simple-vector function))
  ;; Forward empty blocks without crossing dynamic environments. Retain block
  ;; identities and metadata; native reachability omits unused code later.
  (let ((fuel (min 65536 (* 4 (the (unsigned-byte 32) (hir-function-block-count function))))))
   (declare (type (integer 0 65536) fuel))
  (dolist (block (hir-function-blocks function))
    (let ((end (hir-block-terminator block)))
      (setf (hir-instruction-attributes end)
        (mapcar (lambda (target)
          (let ((next target))
            (loop while (and (plusp fuel) (null (hir-block-parameters next))
                             (null (hir-block-instructions next))
                             (eq (hir-block-environment next) (hir-block-environment target))
                             (eq (hir-instruction-opcode (hir-block-terminator next)) :jump)
                             (null (hir-instruction-inputs (hir-block-terminator next)))) do
              (decf fuel)
              (setq next (first (hir-instruction-attributes (hir-block-terminator next)))))
            (if (plusp fuel) next target))) (hir-instruction-attributes end)))
      ;; Forwarding can make both arms identical. Preserve the test's effects
      ;; but remove the conditional edge; its fallthrough needs no label.
      (when (and (eq (hir-instruction-opcode end) :branch)
                 (eq (first (hir-instruction-attributes end)) (second (hir-instruction-attributes end))))
        (compiler-statistic :optimization/hir-identical-arms)
        (setf (hir-instruction-opcode end) :jump
              (hir-instruction-inputs end) nil
              (hir-instruction-attributes end) (list (first (hir-instruction-attributes end))))))))
  function)

(defun hir-tail-pair-p (left right)
  ;; Literal and declaration identities are intentional: EQUAL could merge
  ;; distinct quoted objects, or traverse arbitrarily large client metadata.
  (declare (type simple-vector left right))
  (let ((a (hir-instruction-output left)) (b (hir-instruction-output right)))
    (and (eq (hir-instruction-opcode left) (hir-instruction-opcode right))
         ;; A direct recursive reference and a live FUNCTION designator may
         ;; have identical HIR attributes. Preserve their source distinctions.
         (or (not (eq (hir-instruction-opcode left) :function-reference))
             (let ((references (cdr *hir-named-definition*)))
               (or (null references)
                   (eq (null (gethash a references)) (null (gethash b references))))))
         (eq (hir-instruction-effect left) (hir-instruction-effect right))
         (= (hir-instruction-safety-level left) (hir-instruction-safety-level right))
         (= (length (hir-instruction-attributes left)) (length (hir-instruction-attributes right)))
         (every #'eq (hir-instruction-attributes left) (hir-instruction-attributes right))
         (null (nthcdr 16 (hir-instruction-inputs left)))
         (null (nthcdr 16 (hir-instruction-inputs right)))
         (= (length (hir-instruction-inputs left)) (length (hir-instruction-inputs right)))
         (if a (and b (eq (hir-value-kind a) (hir-value-kind b))
                      (eq (hir-value-type a) (hir-value-type b))) (null b)))))

(defun hir-share-branch-tails (function)
  "Sink a bounded common suffix of exclusive sibling arms to their join."
  (declare (type simple-vector function))
  ;; Start with reachable acyclic blocks. In particular, the ordinary SSA
  ;; dominance contract then rules out sibling definitions in shared operands.
  ;; Leave loops and their scheduling edges alone.
  (when (> (hir-function-block-count function) 4096)
    (return-from hir-share-branch-tails function))
  (let ((order (hir-forward-blocks function)) (fuel 4096))
    (declare (type (integer 0 4096) fuel))
    (dolist (block order)
      (when (zerop fuel) (return))
      (decf fuel)
      (let* ((end (hir-block-terminator block))
             (left (first (hir-instruction-attributes end)))
             (right (second (hir-instruction-attributes end))))
        (when (and (eq (hir-instruction-opcode end) :branch) (not (eq left right))
                   (null (hir-block-parameters left)) (null (hir-block-parameters right))
                   (equal (hir-block-predecessors left) (list block))
                   (equal (hir-block-predecessors right) (list block))
                   (< (hir-block-id block) (hir-block-id left))
                   (< (hir-block-id block) (hir-block-id right))
                   (eq (hir-block-environment block) (hir-block-environment left))
                   (eq (hir-block-environment left) (hir-block-environment right))
                   (null (nthcdr 64 (hir-block-instructions left)))
                   (null (nthcdr 64 (hir-block-instructions right))))
          (let* ((a (hir-block-terminator left)) (b (hir-block-terminator right))
                 (target (first (hir-instruction-attributes a)))
                 (later (if (> (hir-block-id left) (hir-block-id right)) left right))
                 (n (length (hir-block-instructions left)))
                 (m (length (hir-block-instructions right))))
            (when (and (<= (+ n m (hir-function-block-count function)) fuel)
                       (member (hir-instruction-opcode a) '(:return :jump))
                       (hir-tail-pair-p a b)
                       (or (null target) (> (hir-block-id target) (hir-block-id later)))
                       ;; Moving calls is safe; changing the active environment,
                       ;; lexical identities or captured landing sites is not.
                       (every (lambda (instruction)
                                (member (hir-instruction-opcode instruction)
                                  '(:constant :file-literal :copy :primary :truth :values :values-list :value-ref
                                    :list :function-reference :cell-read :cell-write
                                    :global-read :global-write :call :multiple-value-call
                                    :check-apply-list :check-apply-arguments)))
                         (append (hir-block-instructions left) (hir-block-instructions right))))
              (decf fuel (+ n m))
              (let ((as (reverse (hir-block-instructions left)))
                    (bs (reverse (hir-block-instructions right))) (pairs nil))
                (loop repeat 12 while (and as bs (hir-tail-pair-p (car as) (car bs))) do
                  (push (cons (pop as) (pop bs)) pairs))
                ;; A match needs all operands either shared before the branch,
                ;; or defined by corresponding operations inside this suffix.
                (loop while pairs do
                  (let ((map (mapcar (lambda (pair)
                                       (cons (hir-instruction-output (cdr pair))
                                             (hir-instruction-output (car pair)))) pairs)))
                    (when (every (lambda (pair)
                                   (every (lambda (x y) (or (eq x y) (eq x (cdr (assoc y map)))))
                                     (hir-instruction-inputs (car pair))
                                     (hir-instruction-inputs (cdr pair))))
                            (cons (cons a b) pairs))
                      (return)))
                  (pop pairs))
                (when (and pairs (<= (hir-function-block-count function) fuel))
                  (decf fuel (hir-function-block-count function))
                  (let* ((count (length pairs))
                         (join (make-hir-block-record 0 nil (nthcdr (- n count) (hir-block-instructions left))
                                 a nil (hir-block-environment left)))
                         ;; Retain the losing definitions in unreachable inventory.
                         ;; Public HIR and round trips require real producers for
                         ;; every register, including unused registers.
                         ;; No reachable external use can require a losing
                         ;; definition: its arm cannot dominate the common exit.
                         (unused (make-hir-block-record 0 nil (nthcdr (- m count) (hir-block-instructions right))
                                   b nil (hir-block-environment right)))
                         (blocks nil))
                    (setf (hir-block-instructions left) (subseq (hir-block-instructions left) 0 (- n count))
                          (hir-block-instructions right) (subseq (hir-block-instructions right) 0 (- m count)))
                    (dolist (arm (list left right))
                      (setf (hir-block-terminator arm)
                        (make-hir-instruction-record :jump nil nil (list join) nil :control
                          (hir-instruction-safety-level (hir-block-terminator arm)))))
                    ;; Keep every surviving edge's forward/backward direction.
                    (dolist (item (hir-function-blocks function))
                      (push item blocks) (when (eq item later) (push join blocks)))
                    (setf (hir-function-blocks function) (nconc (nreverse blocks) (list unused)))
                    (incf (hir-function-block-count function) 2)
                    (loop for item in (hir-function-blocks function) for id from 0 do
                      (setf (hir-block-id item) id))
                    (hir-refresh-predecessors function)
                    (compiler-statistic :optimization/hir-branch-tail))))))))))
  function)

(defun hir-split-value-call-groups (unit)
  ;; Gather sites before changing the graph. Use the same executable counts
  ;; as native result storage, including zero, closed calls and uniform joins.
  (when (some (lambda (f) (>= (hir-function-debug-level f) 2)) (hir-unit-functions unit))
    (return-from hir-split-value-call-groups nil))
  (let ((counts nil) (sites nil) (fuel 4096))
    (dolist (function (hir-unit-functions unit))
      (let ((pending nil))
        (dolist (block (hir-function-blocks function))
          (loop for cell on (hir-block-instructions block) for instruction = (car cell) do
            (when (minusp (decf fuel)) (return-from hir-split-value-call-groups nil))
            (when (eq (hir-instruction-opcode instruction) :multiple-value-call)
              (let ((groups (cddr (hir-instruction-inputs instruction))))
                (when (and groups (null (nthcdr 16 groups)))
                  (unless counts (setq counts (hir-result-arities-checked unit)))
                  (let ((widths (mapcar (lambda (group) (gethash group counts)) groups)))
                    (when (and (every #'integerp widths) (some (lambda (w) (/= w 1)) widths)
                               (<= (reduce #'+ widths) 16))
                      (push (cons cell widths) pending))))))))
        (when pending (push (cons function pending) sites))))
    (dolist (entry sites)
      (let* ((*hir-function* (car entry)) (values (hir-function-values *hir-function*))
             (*hir-block* (make-hir-block-record 0 nil nil nil nil nil)))
        (dolist (site (cdr entry))
          (let* ((cell (car site)) (instruction (car cell))
                   (inputs (hir-instruction-inputs instruction))
                   (*hir-origin* (hir-instruction-origin instruction))
                   (*hir-safety-level* (hir-instruction-safety-level instruction))
                   (components nil))
              (loop for group in (cddr inputs) for width in (cdr site) do
                (if (= width 1) (push group components)
                    (dotimes (index width)
                      (push (hir-multiple (hir-nth-value group index)) components))))
              (setf (hir-instruction-inputs instruction) (list* (first inputs) (second inputs) (nreverse components)))
              (when (hir-block-instructions *hir-block*)
                (let ((prefix (nreverse (hir-block-instructions *hir-block*))))
                  (setf (cdr cell) (nconc (cdr prefix) (cons instruction (cdr cell)))
                        (car cell) (car prefix)
                        (hir-block-instructions *hir-block*) nil)))))
        ;; HIR-NEW-VALUE pushes in construction order. File references index
        ;; this inventory by ID, including values present before this pass.
        (setf (hir-function-values *hir-function*)
              (nconc values (nreverse (ldiff (hir-function-values *hir-function*) values))))))))

(defun optimize-hir-checked (unit)
  (declare (type hir-unit unit))
  (let ((barriers (hir-optimization-barriers unit)))
      (dolist (function (hir-unit-functions unit))
        (cond ((>= (hir-function-debug-level function) 2)
               (compiler-statistic :decision-coverage/constant-branch :debug))
              ((gethash function barriers)
               (compiler-statistic :decision-coverage/constant-branch :optimization-barrier))
              (t
               (hir-forward-private-cells function (hir-private-cells function barriers))
               (hir-propagate-constants function)
               (hir-simplify-cfg function)
               (hir-refresh-predecessors function)
               (hir-share-branch-tails function)))))
  (hir-split-value-call-groups unit)
  unit)

(defun optimize-hir (unit)
  "Destructively simplify validated HIR, preserving value and literal identities."
  (declare (optimize (safety 3)))
  (verify-hir unit)
  (verify-hir-code-operands unit)
  (verify-hir-code-dominance unit)
  (optimize-hir-checked unit))

;; Discover one-use mapping closures on the completed graph. A declaration
;; on the reference takes precedence over a later global proclamation.
(defun hir-note-native-walk (call)
  (let* ((inputs (hir-instruction-inputs call))
         (ref (hir-value-producer (second inputs)))
         (name (and (%hir-instruction-p ref) (eq :function-reference (hir-instruction-opcode ref))
                    (first (hir-instruction-attributes ref)))))
    (when (and (member name '(mapc mapl mapcar maplist mapcan mapcon map map-into some every notany notevery maphash))
               (standard-function-name-p name) (not (nthcdr 8 inputs))
               (eq name (native-scalar-call-name inputs))
               (every (lambda (value) (eq :single (hir-value-kind value))) (cdr inputs)))
      (let* ((op (if (eq name 'map)
                     (let ((type (and (third inputs) (hir-value-producer (third inputs)))))
                       (if (and (%hir-instruction-p type) (eq :constant (hir-instruction-opcode type)))
                           (case (car (hir-instruction-attributes type)) ((nil) :discard) (list :list) (t name))
                           name))
                     name))
             (args (if (member name '(map map-into)) (cdddr inputs) (cddr inputs)))
             (closure (and (first args) (hir-value-producer (first args))))
             (child (and (%hir-instruction-p closure) (eq :closure (hir-instruction-opcode closure))
                         (first (hir-instruction-attributes closure))))
             (count (length (cdr args))) (arity (if (eq name 'maphash) 2 count)))
        (when (and child (<= (if (eq name 'map-into) 0 1) count 4) (or (not (eq name 'maphash)) (= 1 count))
                   (eq (hir-function-parent child) *hir-function*) (null (hir-function-name child))
                   (< (hir-function-debug-level child) 2) (<= (hir-function-block-count child) 12)
                   (< (hir-function-value-count child) 64)
                   (not (nthcdr 4 (hir-function-parameters child)))
                   (= (length (hir-function-parameters child)) arity)
                   (not (intersection (hir-function-parameters child) lambda-list-keywords)))
          (let ((speed (plusp (hir-inline-limit :priority))) (limit (hir-inline-limit :work)))
            (when (<= (incf *hir-inline-work* (+ 8 (hir-function-value-count child))) limit)
              (push (list call op ref closure child (cdr args) (if speed :next :compact)
                          (hir-inline-limit (if speed :speed-growth :growth)) limit)
                    *hir-owner-walks*))))))))

(defun hir-walk-flow (child flatten barriers fuel &optional template catchp)
  ;; Audit the actual worker after tail formation. Move normal acyclic
  ;; control with one return. Branch-local dynamic bindings would require
  ;; tracking each edge's current environment and restoration obligations.
  (when (or (>= (hir-function-debug-level child) 2)
            (> (hir-function-block-count child) (if template 24 12))
            (>= (hir-function-value-count child) (if template 128 64)))
    (return-from hir-walk-flow nil))
  (let* ((entry (hir-function-entry child)) (check (first (hir-block-instructions entry)))
         (blocks (hir-function-blocks child))
         (order (if (cdr blocks) (hir-forward-blocks child) blocks)) (end nil) (keys nil))
    (unless (and (= (length order) (hir-function-block-count child))
                 (eq (first order) entry) (null (hir-block-parameters entry))
                 check (eq :check-arguments (hir-instruction-opcode check))
                 (or template (let ((arity (length (hir-function-parameters child))))
                                (equal (hir-instruction-attributes check) (list arity arity)))))
      (return-from hir-walk-flow nil))
    (dolist (block order)
      (let ((exit (hir-block-terminator block)) (body (hir-block-instructions block)))
        (when (minusp (decf (car fuel) 3)) (return-from hir-walk-flow nil))
        (when (eq block entry) (pop body))
        (dolist (ins body)
          (when (minusp (decf (car fuel))) (return-from hir-walk-flow nil))
          (dolist (input (hir-instruction-inputs ins))
            (declare (ignore input))
            (when (minusp (decf (car fuel))) (return-from hir-walk-flow nil)))
          (unless (case (hir-instruction-opcode ins)
                    ((:argument :cell-new :cell-read :cell-write :function-reference
                      :constant :copy :primary :truth :values :values-list :value-ref :list
                      :call :global-read :global-write :poll) t)
                    (:capture (not template))
                    ((:dynamic-bind :environment-restore) (and (not template) (null (cdr blocks))))
                    ;; No closure, dynamic bindings or exceptional landing
                    ;; paths can observe the token of an uncaptured BLOCK.
                    ((:block-enter :block-environment)
                     (and template (not (hir-target-captured-p (first (hir-instruction-attributes ins))))))
                    ((:argument-present :keyword-present :keyword-argument :rest-argument
                      :dynamic-rest-argument :multiple-value-call) template)
                    (:check-keywords (and template (not keys) (setq keys (hir-instruction-attributes ins)))))
            (return-from hir-walk-flow nil)))
        (unless (and (null end) (case (hir-instruction-opcode exit)
                                  ((:branch :jump) t)
                                  (:block-return (and template (hir-instruction-attributes exit)))
                                  (:throw (and catchp (setq end exit)))
                                  (:return (setq end exit))))
          (return-from hir-walk-flow nil))))
    (when end
      (unless flatten (return-from hir-walk-flow (values (list order) keys)))
      (let* ((index (hir-instruction-use-index child fuel))
             (pieces (hir-private-result-spines end index barriers fuel)))
        (dolist (piece pieces)
          (dolist (link (third piece))
            ;; The semantic proof is independent of permission to replace
            ;; a constructor. Decline an asserted link or an out-of-line
            ;; producer. Normal liveness owns elimination of dead results.
            (let ((source (hir-value-producer link)))
              (when (or (minusp (decf (car fuel))) (hir-value-declaration link)
                        (and (eq (hir-instruction-opcode source) :call)
                             (not (native-scalar-call-name (hir-instruction-inputs source)))))
                (return-from hir-walk-flow nil)))))
        (when pieces (cons order pieces))))))

(defun hir-native-walk-plan (group owners fuel barriers)
  ;; Budget a function's sites together. A partial replacement can retain
  ;; a shared closure adapter and every captured cell. Resolve all use and
  ;; ownership claims against the graph *after* source tail-loop formation.
  (destructuring-bind (owner growth work sites) group
    (when (or (>= (hir-function-debug-level owner) 2) (nthcdr 8 sites))
      (return-from hir-native-walk-plan nil))
    (let ((pending (make-hash-table :test 'eq)) (moving (make-hash-table :test 'eq))
          (captured (make-hash-table :test 'eq)) (arities nil) (plan nil)
          (allowance 65536) (effort (car fuel)) (adapter nil) (shared nil))
      (dolist (site sites) (setq effort (min effort (- (ninth site) work))))
      (unless (plusp effort) (return-from hir-native-walk-plan nil))
      (let* ((remaining (list effort)) (index (hir-instruction-use-index owner remaining)))
        ;; Bound the index, plan and per-splice traversals of this owner.
        (when (or (minusp (decf (car fuel) (* (+ 2 (length sites)) (- effort (car remaining)))))
                  (null index)) (return-from hir-native-walk-plan nil))
        (setf (car remaining) (min (car remaining) (car fuel)))
        (dolist (site sites)
          (destructuring-bind (call op ref closure child sources mode budget limit) site
            (declare (ignore sources limit))
            (let* ((arity (length (hir-function-parameters child)))
                   (name (if (member op '(:list :discard)) 'map op))
                   (output (member op '(map map-into)))
                   (inputs (hir-instruction-inputs call))
                   (before (car remaining))
                   (flow (and (eq closure (gethash child owners))
                              (eq :call (hir-instruction-opcode call))
                              (eq name (native-scalar-call-name inputs))
                              (eql (standard-function-result-count name (length (cddr inputs))) 1)
                              (= (length (hir-instruction-inputs closure)) (length (hir-function-captures child)))
                              (hir-only-use-p index (hir-instruction-output ref) call 1)
                              (hir-only-use-p index (hir-instruction-output closure) call
                                              (if (member name '(map map-into)) 3 2))
                              (hir-walk-flow child (member op '(mapcan mapcon)) barriers remaining))))
              (decf (car fuel) (- before (car remaining)))
              (when (minusp (car remaining)) (return-from hir-native-walk-plan nil))
              (when flow
                ;; Dropping a destructive collection needs the same proof:
                ;; an escaped piece can reveal its final CDR even then.
                (let ((pushes (cond ((null (gethash (hir-instruction-output call) (car index))) 0)
                                    ((cdr flow) (loop for piece in (cdr flow) sum (length (second piece))))
                                    ((member op '(mapcar maplist :list)) 1) (t 0))))
                  ;; Charge imports, control, polls and extra arguments.
                  ;; Additional pushes each replace a constructor link.
                  ;; A preallocated destination shares OPEN and PUSH, with
                  ;; no loop-carried accumulator. FINISH also handles zero trips.
                  (incf growth (+ 96 (* 24 (max 0 (1- arity)))
                                  (cond (output 32) ((plusp pushes) (+ 24 (* 4 pushes)))
                                        ((member op '(some every notany notevery)) 16) (t 0))
                                  (if (eq mode :next) 192 0)))
                  (setq allowance (min allowance budget))
                  (when (> growth allowance) (return-from hir-native-walk-plan nil))
                  (push arity arities)
                  (setf (gethash call pending) (list* flow (plusp pushes) site) (gethash child moving) t)
                  (dolist (binding (hir-function-captures child)) (setf (gethash binding captured) t)))))))
        (unless arities (return-from hir-native-walk-plan nil))
        (dolist (block (hir-function-blocks owner))
          (dolist (ins (hir-block-instructions block))
            (when (eq :closure (hir-instruction-opcode ins))
              (let ((other (first (hir-instruction-attributes ins))))
                (unless (gethash other moving)
                  (when (and (not (nthcdr 4 (hir-function-parameters other)))
                             (member (length (hir-function-parameters other)) arities))
                    (setq adapter t))
                  (dolist (binding (hir-function-captures other))
                    (when (gethash binding captured) (setq shared t))))))
            ;; Last site first leaves earlier calls in their original block.
            (let ((move (gethash ins pending)))
              (when move (push (cons block move) plan))))))
      (when (and (= (length plan) (length arities))
                 (<= (+ growth (if adapter 64 0) (if shared 24 0)) allowance))
        plan))))

(defun hir-walk-callback (child captures actuals flow project &optional plan)
  ;; Move each callback block once, or copy a reusable definition with
  ;; PLAN. Parameter assertions apply to fresh argument snapshots. Keep
  ;; CELL-NEW in the body so each visit sees a new mutable parameter.
  (let* ((entry (hir-function-entry child)) (order (first flow))
         (bindings (list (cons (hir-function-environment child) *hir-dynamic*)))
         (dynamic nil) (operators nil))
    (labels ((resolve (value) (or (cdr (assoc value bindings)) (error "Missing inlined callback value.")))
             (location (ins)
               (let ((origin (hir-instruction-origin ins)))
                 (cond ((not (hir-location-p origin)) origin)
                       ((not plan) (list* 'hir-location *hir-function* (cddr origin)))
                       (t (or (gethash origin plan)
                              (setf (gethash origin plan)
                                (hir-moved-location origin (or operators (setq operators (hir-inline-operators)))))))))))
      (push (cons entry *hir-block*) bindings)
      (dolist (old (cdr order))
        (let* ((param (first (hir-block-parameters old)))
               (pred (and plan (gethash old plan)))
               (merge (and pred (not (eq pred t))))
               (new (if merge (resolve pred) (hir-new-block (and param :multiple)))))
          (push (cons old new) bindings)
          (when (and param (not merge))
            (let ((copy (first (hir-block-parameters new))))
              (setf (hir-value-type copy) (hir-value-type param)
                    (hir-value-declaration copy) (hir-value-declaration param))
              (push (cons param copy) bindings)))))
      (hir-emit :poll nil nil nil :control)
      (dolist (old order)
        (setq *hir-block* (resolve old))
        (dolist (ins (if (eq old entry) (cdr (hir-block-instructions old)) (hir-block-instructions old)))
          (let* ((opcode (hir-instruction-opcode ins)) (attrs (hir-instruction-attributes ins))
                 (original (hir-instruction-output ins)) (*hir-origin* (location ins))
                 (*hir-safety-level* (hir-instruction-safety-level ins))
                 (replacement (and plan (gethash ins plan)))
                 (result
                   (case opcode
                     (:capture (nth (first attrs) captures))
                     ((:block-enter :block-environment) *hir-dynamic*)
                     (:check-keywords nil)
                     ((:argument-present :keyword-present) (hir-constant replacement))
                     ((:argument :keyword-argument)
                      (let ((value (if plan replacement (nth (first attrs) actuals))))
                        (if value (hir-emit :copy (list value) :single) (hir-constant nil))))
                     ((:rest-argument :dynamic-rest-argument)
                      (if replacement (hir-emit :list replacement :single nil :allocation)
                          (hir-constant nil)))
                     (otherwise
                      (when (eq opcode :dynamic-bind) (setq dynamic t))
                      (when (and plan (eq opcode :cell-new))
                        ;; A template may be used again. The old cell and
                        ;; binding both stay private to the definition.
                        (let ((binding (first attrs)))
                          (setq attrs (list (make-hir-binding-record (hir-binding-name binding)
                                              *hir-function* nil nil nil (hir-binding-assigned-p binding))))))
                      (hir-emit opcode (mapcar #'resolve (hir-instruction-inputs ins))
                        (and original (hir-value-kind original)) attrs (hir-instruction-effect ins))))))
            (when original
              (unless (or (eq opcode :capture) (eq result *hir-dynamic*))
                (setf (hir-value-type result) (hir-value-type original)
                      (hir-value-declaration result) (hir-value-declaration original)))
              (when (eq opcode :cell-new)
                (let ((binding (car attrs)))
                  (setf (hir-binding-owner binding) *hir-function* (hir-binding-cell binding) result)
                  (push binding (hir-function-bindings *hir-function*))))
              (push (cons original result) bindings))))
        (when dynamic (hir-emit :environment-restore (list *hir-dynamic*) nil nil :control))
        (let* ((end (hir-block-terminator old)) (op (hir-instruction-opcode end))
               (target (and plan (gethash end plan)))
               (piece (assoc end (cdr flow)))
               (inputs (if piece (list (funcall project (mapcar #'resolve (second piece))))
                           (mapcar #'resolve (hir-instruction-inputs end)))))
          (when (eq op :return) (return (first inputs)))
          (when (eq op :throw) (return (values (third inputs) (second inputs))))
          (let* ((*hir-origin* (location end)) (*hir-safety-level* (hir-instruction-safety-level end))
                 (next (or target (first (hir-instruction-attributes end)))))
            (cond ((and plan (eq old (gethash next plan)))
                   ;; Forward the entire packet, including zero values.
                   ;; HIR-NTH-VALUE can now see an immediate VALUES producer.
                   (when (hir-block-parameters next)
                     (push (cons (first (hir-block-parameters next))
                                 (if (eq op :block-return) (third inputs) (first inputs))) bindings)))
                  (target (hir-terminate :jump nil (list (resolve target))))
                  ((eq op :block-return)
                   (hir-terminate :jump (cddr inputs) (mapcar #'resolve (hir-instruction-attributes end))))
                  (t (hir-terminate op inputs (mapcar #'resolve (hir-instruction-attributes end))))))
          ;; Completed traversal owners already have instructions in order.
          ;; Fresh source lowering reverses every block once at HIR-LAMBDA.
          (unless plan
            (setf (hir-block-instructions *hir-block*) (nreverse (hir-block-instructions *hir-block*)))))))))

(defun hir-load-template (unit)
  ;; Only the native source evaluator receives this second result. Keep
  ;; the resolved, source-cleared definition, without replaying macros,
  ;; declarations, key interning or load-time evaluation at later sites.
  (let* ((functions (hir-unit-functions unit)) (child (first functions)) (fuel (list 512)))
    (when (and (null (rest functions)) (null (hir-function-captures child)))
      (multiple-value-bind (flow keys) (hir-walk-flow child nil nil fuel t)
        (when flow (list child (first flow) keys (- 512 (car fuel))))))))

(defun hir-load-keys (description actuals)
  ;; Keys are evaluated SSA primaries. A supplied NIL still has its
  ;; own SSA value. Only a known symbol can match a definition-time name.
  (when description
    (destructuring-bind (start names allow) description
      (let ((keys nil) (unknown nil))
        (loop for (key value) on (nthcdr start actuals) by #'cddr do
          (multiple-value-bind (name known) (hir-primary-constant key)
            (unless (and value known (symbolp name)) (return-from hir-load-keys :invalid))
            (unless (assoc name keys)
              (push (cons name value) keys)
              (unless (or allow (eq name :allow-other-keys) (member name names)) (setq unknown t)))))
        (if (and unknown (not (hir-primary-constant (cdr (assoc :allow-other-keys keys)))))
            :invalid keys)))))

(defun hir-load-call-cost (inputs plan)
  ;; The reference and each operand are charged separately. Reserve a
  ;; small residual operation for scalar tests and likely projections.
  ;; A rest list still pays for every element, even if the native
  ;; publication audit later eliminates the whole allocation.
  (let* ((name (hir-standard-operation-leaf (second inputs)))
         (arity (length (cddr inputs)))
         (path (and (= arity 1) (standard-function-list-path name))))
    (+ (* 2 arity)
       (cond ((null name) 26)
             ((not (eq name (native-scalar-call-name inputs))) 10)
             ((and (= arity 1) (member name '(identity list*))) 4)
             ((and path (null (cdr path))
                   (or (eq (gethash (third inputs) plan) :no)
                       (let ((source (hir-value-producer (hir-copy-source (third inputs)))))
                         (and (%hir-instruction-p source)
                              (member (hir-instruction-opcode source)
                                      '(:rest-argument :dynamic-rest-argument :list)))))) 4)
             ((native-compact-predicate-p name arity) 4)
             (t 10)))))

(defun hir-load-plan (order actuals keys)
  ;; Specialize the actual binder and price only live arms. The private
  ;; table maps instructions to replacements, values to known truth and
  ;; blocks to reachability. Truth never substitutes for the value itself.
  ;; Reserve the entry checkpoint and its source sites even for a
  ;; projection. Literal objects are shared but still need bank slots.
  (let ((plan (make-hash-table :test 'eq)) (live nil) (cost 22))
    (setf (gethash (first order) plan) t)
    (dolist (block order)
      (when (gethash block plan)
        (push block live)
        (dolist (ins (hir-block-instructions block))
          (let* ((op (hir-instruction-opcode ins)) (inputs (hir-instruction-inputs ins))
                 (attrs (hir-instruction-attributes ins)) (out (hir-instruction-output ins)))
            (case op
              ((:argument :argument-present :keyword-argument :keyword-present
                :rest-argument :dynamic-rest-argument)
               (let* ((suffix (nthcdr (first attrs) actuals))
                      (rest (member op '(:rest-argument :dynamic-rest-argument)))
                      (present (member op '(:keyword-present :argument-present)))
                      (value (cond (rest suffix)
                                   ((member op '(:keyword-present :keyword-argument))
                                    (cdr (assoc (second attrs) keys)))
                                   (t (first suffix)))))
                 (setf (gethash ins plan) (if present (not (null value)) value))
                 (when rest (incf cost (* 6 (length suffix))))
                 (cond ((null value) (setf (gethash out plan) :no))
                       ((or rest present) (setf (gethash out plan) :yes))
                       (t (multiple-value-bind (literal known) (hir-primary-constant value)
                            (when known (setf (gethash out plan) (if literal :yes :no))))))))
              ((:copy :primary :truth :values)
               (when (and (eq op :values) (rest inputs)) (incf cost (+ 4 (* 3 (length inputs)))))
               (setf (gethash out plan) (if inputs (gethash (first inputs) plan) :no)))
              (:constant
               (incf cost (if (member (first attrs) '(t nil)) 2 12))
               (setf (gethash out plan) (if (first attrs) :yes :no)))
              ((:block-enter :block-environment :check-arguments :check-keywords :cell-new))
              (:function-reference (incf cost (if (hir-standard-operation-leaf out) 4 12)))
              (:call (incf cost (hir-load-call-cost inputs plan)))
              (:list (incf cost (* 6 (length inputs))))
              (:multiple-value-call (incf cost (+ 32 (* 4 (length inputs)))))
              (otherwise (incf cost 12)))))
        (let* ((end (hir-block-terminator block)) (edges (hir-instruction-attributes end))
               (branch (eq (hir-instruction-opcode end) :branch))
               (test (and branch (gethash (first (hir-instruction-inputs end)) plan))))
          (when test
            (let ((target (if (eq test :yes) (first edges) (second edges))))
              (setf (gethash end plan) target edges (list target))))
          (when (and branch (not test)) (incf cost 8))
          ;; Merge a forced jump with a unique live successor entry.
          ;; Never alias a block parameter carrying its own assertion.
          (dolist (target edges)
            (let ((param (first (hir-block-parameters target))))
              (setf (gethash target plan)
                (if (or (gethash target plan) (cdr edges)
                        (and param (or (hir-value-declaration param)
                                       (not (eq t (hir-value-type param)))))) t block)))))))
    (values (list (nreverse live)) plan cost)))

(defun hir-inline-load-call (template function actuals)
  ;; This is the unique operator occurrence of a direct source call.
  ;; Declines leave the ordinary lookup, argument effects and binder intact.
  (let* ((ref (hir-value-producer function)) (attrs (hir-instruction-attributes ref))
         (policy (second attrs)) (argc (length actuals)))
    (destructuring-bind (child order description work) template
      (unless (and (< *hir-debug-level* 2) (< (hir-function-debug-level *hir-function*) 2)
                   (eq (hir-instruction-opcode ref) :function-reference)
                   (eq (first attrs) (hir-function-name child)) (not (eq policy 'notinline))
                   (<= argc 32)
                   (<= (incf *hir-inline-work* (+ work argc)) (hir-inline-limit :work)))
        (return-from hir-inline-load-call nil))
      (destructuring-bind (minimum maximum)
          (hir-instruction-attributes (first (hir-block-instructions (first order))))
        (unless (and (<= minimum argc) (or (minusp maximum) (<= argc maximum)))
          (return-from hir-inline-load-call nil)))
      (let ((keys (hir-load-keys description actuals)))
        (when (eq keys :invalid) (return-from hir-inline-load-call nil))
        (multiple-value-bind (flow plan cost) (hir-load-plan order actuals keys)
          ;; Credit the removed global lookup, named call, argument traffic
          ;; and wide packet. The original definition still exists in full.
          (let* ((growth (max 1 (- cost 32 (* 3 argc) (if (> argc 4) 24 0))))
                 (speed (plusp (hir-inline-limit :priority)))
                 (inline (eq 'inline (or policy
                                         (and (boundp 'miricl::%global-inline-policy) miricl::%global-inline-policy
                                              (gethash (first attrs) miricl::%global-inline-policy))))))
            (when (and (<= growth (hir-inline-limit (cond (inline t) (speed :speed-site))))
                       (<= (+ growth *hir-inline-budget*) (hir-inline-limit (if speed :speed-growth :growth))))
              (incf *hir-inline-budget* growth)
              (let* ((*hir-origin* (or *hir-location* *hir-origin*)) (*hir-location* nil)
                     (*hir-inline-policy* nil) (*hir-size-policy* (hir-function-optimization-policy child))
                     (*hir-inlining* (cons (make-hir-binding-record (first attrs)) *hir-inlining*)))
                (hir-note-optimization-policy)
                (setf (hir-function-debug-level *hir-function*)
                        (max (hir-function-debug-level *hir-function*) (hir-function-debug-level child))
                      (hir-instruction-opcode ref) :constant (hir-instruction-attributes ref) '(nil)
                      (hir-instruction-effect ref) :pure (hir-value-type function) t
                      (hir-value-declaration function) nil)
                (compiler-statistic :optimization/load-inline)
                (hir-walk-callback child nil actuals flow nil plan)))))))))

(defun hir-install-native-walk (move block *hir-function*)
  (destructuring-bind (flow collect call op ref closure child sources step budget effort) move
    (declare (ignore budget effort))
    (let* ((*hir-origin* (hir-instruction-origin call)) (*hir-safety-level* (hir-instruction-safety-level call))
           (*hir-dynamic* (first (hir-instruction-inputs call)))
           (*hir-block* (make-hir-block-record))
           (values (hir-function-values *hir-function*)) (blocks (hir-function-blocks *hir-function*))
           (after (member call (hir-block-instructions block)))
           (entry (ldiff (hir-block-instructions block) after)) (end (hir-block-terminator block))
           (hash (eq op 'maphash))
           (predicate (member op '(some every notany notevery)))
           (output (and (member op '(map map-into)) (third (hir-instruction-inputs call))))
           (destination nil)
           (mode (cond (hash 3) ((or output predicate (member op '(:list :discard))) 2)
                       ((member op '(mapl maplist mapcon)) 1) (t 0)))
           (captures (hir-instruction-inputs closure)) (cursors nil) (header nil) (finish nil) (actuals nil) (result nil) (binding nil))
      (labels ((walk (cursor mode &optional value)
                 (hir-emit :walk (if value (list cursor value) (list cursor)) :single (list mode) :call))
               (seal () (setf (hir-block-instructions *hir-block*) (nreverse (hir-block-instructions *hir-block*))))
               (go-to (target) (hir-terminate :jump nil (list target)) (seal))
               (project (heads)
                 ;; Only this edge sees its payloads. Forward the current
                 ;; accumulator for an empty piece and share the backedge.
                 (let ((out nil))
                   (when result
                     (dolist (head heads) (setq out (walk (first cursors) :push head))))
                   (hir-multiple (or out (if result (hir-emit :cell-read (list result) :single nil :read)
                                             (hir-constant nil)))))))
        (let ((*hir-size-policy* (hir-function-optimization-policy child)))
          (hir-note-optimization-policy))
        ;; The moved sites keep their lexical DEBUG levels. Admit the
        ;; callback's retained sites even in an otherwise unmarked owner.
        (setf (hir-function-debug-level *hir-function*)
              (max (hir-function-debug-level *hir-function*) (hir-function-debug-level child)))
        ;; Remove both singleton values. The object cannot escape its sole
        ;; argument use, and its own capture operands are already snapshots.
        (dolist (old (list ref closure))
          (setf (hir-instruction-opcode old) :constant (hir-instruction-inputs old) nil
                (hir-instruction-effect old) :pure (hir-instruction-attributes old) '(nil)
                (hir-value-type (hir-instruction-output old)) t
                (hir-value-declaration (hir-instruction-output old)) nil))
        ;; Check every input, including those after an empty sequence.
        ;; The final cursor owns the minimum bound and advances first.
        (hir-emit :poll nil nil nil :control)
        ;; MAP-INTO uses the destination capacity even without any sources.
        ;; MAP creates its result only after establishing the minimum length.
        (when (eq op 'map-into) (setq destination (walk output 4)))
        (dolist (source sources) (push (walk source mode (or (first cursors) destination)) cursors))
        (when destination (unless cursors (push destination cursors)))
        (when (eq op 'map) (setf (first cursors) (walk output 5 (first cursors))))
        (when (or collect predicate)
          (setq binding (make-hir-binding-record (gensym "WALK") *hir-function* nil nil nil t))
          (push binding (hir-function-bindings *hir-function*))
          (setq result (hir-emit :cell-new (list (hir-constant (if (member op '(every notany)) t nil)))
                         :single (list binding) :allocation))
          (setf (hir-binding-cell binding) result))
        (setq header (hir-new-block))
        (go-to header)
        (setf (hir-block-instructions block) (nconc entry (hir-block-instructions *hir-block*))
              (hir-block-terminator block) (hir-block-terminator *hir-block*))
        (setq *hir-block* header)
        (let ((steps nil))
          (dolist (cursor cursors)
            (let ((next (hir-new-block)))
              (push (hir-terminate :branch (list (walk cursor step)) (list next nil)) steps)
              (seal) (setq *hir-block* next)))
          ;; Restore source order before polling or entering the callback.
          (when sources (dolist (cursor cursors) (push (walk cursor :first) actuals)))
          (when hash (setq actuals (list (first actuals) (walk (first cursors) :second))))
          (let* ((group (hir-walk-callback child captures actuals flow #'project))
                 (primary (and (or output collect predicate) (hir-single group))))
            ;; Stores, element checks and callback effects survive dead results.
            (when output (walk (first cursors) :push primary))
            (when collect
              (hir-emit :cell-write
                        (list result (if (cdr flow) primary (walk (first cursors) :push primary)))
                        :single nil :write))
            (if predicate
                (let* ((matched (hir-new-block)) (positive (member op '(some notany))))
                  (hir-terminate :branch (list primary) (if positive (list matched header) (list header matched)))
                  (seal) (setq *hir-block* matched)
                  (hir-emit :cell-write (list result (if (eq op 'some) primary (hir-constant (eq op 'notevery))))
                            :single nil :write)
                  (setq finish (hir-new-block)) (go-to finish))
                (progn (go-to header) (setq finish (hir-new-block))))
            (dolist (branch steps) (setf (second (hir-instruction-attributes branch)) finish))))
        (setq *hir-block* finish)
        (setf (hir-instruction-opcode call) :values (hir-instruction-attributes call) nil
              (hir-instruction-effect call) :pure
              (hir-instruction-inputs call)
                (list (cond (output (walk (first cursors) :finish))
                            (result (hir-emit :cell-read (list result) :single nil :read))
                            ((member op '(mapc mapl)) (first sources)) (t (hir-constant nil)))))
        (seal)
        (setf (hir-block-instructions finish) (nconc (hir-block-instructions finish) after)
              (hir-block-terminator finish) end)
        (let ((added (nreverse (ldiff (hir-function-blocks *hir-function*) blocks))))
          (setf (hir-function-blocks *hir-function*) blocks)
          (let ((tail (member block blocks))) (setf (cdr tail) (nconc added (cdr tail)))))
        (setf (hir-function-values *hir-function*)
              (nconc values (nreverse (ldiff (hir-function-values *hir-function*) values))))
        (loop for item in (hir-function-blocks *hir-function*) for id from 0 do (setf (hir-block-id item) id))
        (hir-refresh-predecessors *hir-function*)))))

(defun hir-refresh-captures (unit removed)
  ;; A surviving closure or an intervening parent can still need the same
  ;; lexical location. Only a complete post-splice audit can release it.
  (let ((barriers (hir-optimization-barriers unit 65536)))
    (when barriers
      (dolist (captures removed)
        (dolist (binding captures)
          (when (and (%hir-binding-p binding) (not (gethash (hir-binding-cell binding) barriers)))
            (setf (hir-binding-captured-p binding) nil)))))
    barriers))

(defun hir-walk-groups (unit)
  ;; Use the same retained policy and bounded work per function for fresh
  ;; and reconstructed HIR. No source reconstruction or macro replay.
  (let ((groups nil) (*hir-inline-growth-policy* nil))
    (when (some (lambda (f) (and (hir-function-parent f) (not (hir-function-name f))))
                (hir-unit-functions unit))
      (dolist (function (hir-unit-functions unit))
        (when (< (hir-function-debug-level function) 2)
          (let ((*hir-function* function) (*hir-size-policy* (hir-function-optimization-policy function))
                (*hir-inline-work* 0) (*hir-owner-walks* nil))
            (dolist (block (hir-function-blocks function))
              (dolist (ins (hir-block-instructions block))
                (when (eq :call (hir-instruction-opcode ins)) (hir-note-native-walk ins))))
            (when *hir-owner-walks*
              (push (list function 0 *hir-inline-work* *hir-owner-walks*) groups))))))
    groups))

(defun hir-native-walks (unit groups entries)
  (let* ((fuel (list 65536)) (owners (hir-closure-owners unit fuel))
         (removed (make-hash-table :test 'eq)) (candidates nil) (plans nil) (barriers nil))
    ;; Reject any child with descendants or more than one closure site.
    ;; Finish the bounded audit on the original graph before splicing.
    (unless owners (return-from hir-native-walks nil))
    (dolist (entry (or entries (list (first (hir-unit-functions unit)))))
      (setf (gethash entry owners) :entry))
    (dolist (group groups)
      (when (minusp (decf (car fuel))) (return-from hir-native-walks nil))
      (when (and (not barriers) (some (lambda (site) (member (second site) '(mapcan mapcon))) (fourth group)))
        (unless (setq barriers (hir-optimization-barriers unit 65536))
          (return-from hir-native-walks nil)))
      (let ((plan (hir-native-walk-plan group owners fuel barriers)))
        (when plan (push (cons (first group) plan) plans))))
    (when (and plans (not (minusp (car fuel))))
      (dolist (plan plans)
        (dolist (entry (cdr plan))
          (let* ((site (cdr entry)) (child (seventh site)))
            (setf (gethash child removed) t)
            (push (hir-function-captures child) candidates)
            (hir-install-native-walk site (car entry) (car plan)))))
      (setf (hir-unit-functions unit) (remove-if (lambda (f) (gethash f removed)) (hir-unit-functions unit)))
      (let ((barriers (hir-refresh-captures unit candidates)))
        (when barriers
          (dolist (plan plans)
            (let ((owner (car plan)))
              (unless (gethash owner barriers)
                (hir-forward-private-cells owner (hir-private-cells owner barriers)))))))
      t)))

(defun hir-prepare-walks (unit entries sealed ownership)
  ;; Splice only on a private graph. The public emitter borrows its input,
  ;; the sealed module returns its HIR, and an eager initializer is reused.
  ;; Snapshot just these cases when they actually contain candidates.
  ;; Final file factories keep the identities in their literal and call maps.
  (let ((groups (hir-walk-groups unit)) (original unit) (roots entries) (authority sealed))
    (when groups
      (when (or (not ownership) (eq sealed unit))
        (let* ((*location-dictionary* nil)
               ;; Some verified graphs have no compact encoding, for
               ;; example a discarded constant with no output register.
               (copy (handler-case
                         (hir-code-to-unit-checked
                           (validate-hir-code (emit-hir-code-checked unit nil nil nil)) nil)
                       (hir-code-input-error () (return-from hir-prepare-walks (values unit entries sealed)))))
               (index (make-hash-table :test 'eq)))
          (loop for f in (hir-unit-functions unit) for g in (hir-unit-functions copy)
                do (setf (gethash f index) g))
          (setq entries (mapcar (lambda (entry) (gethash entry index)) entries)
                sealed (when (eq sealed unit) copy) unit copy groups (hir-walk-groups copy))))
      (let ((*hir-location* nil) (*hir-inline-policy* nil) (*hir-named-definition* nil))
        (when (hir-native-walks unit groups entries)
          (return-from hir-prepare-walks (values unit entries sealed)))))
    (values original roots authority)))
