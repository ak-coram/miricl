;;;; Small semantic HIR passes. Facts belong to this invocation, never the IR.
(in-package :miricl-compiler)


(defun hir-forward-blocks (function)
  "A topological order of reachable blocks, or NIL for a cyclic graph."
  (declare (type simple-vector function))
  (let ((seen (make-array (hir-function-block-count function) :initial-element nil))
        (incoming (make-array (hir-function-block-count function) :initial-element 0))
        (work (list (hir-function-entry function))) (count 0) (order nil))
    (declare (type simple-vector seen incoming) (type list work order) (type (unsigned-byte 32) count))
    (loop while work do
      (let* ((block (pop work)) (id (hir-block-id block)))
        (declare (type simple-vector block) (type (unsigned-byte 32) id))
        (unless (svref seen id)
          (setf (svref seen id) t) (incf count)
          (dolist (successor (hir-instruction-attributes (hir-block-terminator block)))
            (let* ((next (hir-block-id successor)) (n (svref incoming next)))
              ;; Verified HIR has at most two outgoing edges per block.
              (declare (type (unsigned-byte 32) next) (type (unsigned-byte 33) n))
              (setf (svref incoming next) (1+ n)))
            (push successor work)))))
    (setq work (when (zerop (the (unsigned-byte 33)
                            (svref incoming (the (unsigned-byte 32) (hir-block-id (hir-function-entry function))))))
                 (list (hir-function-entry function))))
    (loop while work do
      (let ((block (pop work)))
        (declare (type simple-vector block))
        (push block order)
        (dolist (successor (reverse (hir-instruction-attributes (hir-block-terminator block))))
          (let* ((id (hir-block-id successor)) (n (svref incoming id)))
            (declare (type (unsigned-byte 32) id) (type (unsigned-byte 33) n))
            (let ((next (1- n)))
              (declare (type (unsigned-byte 33) next))
              (setf (svref incoming id) next)
              (when (zerop next) (push successor work)))))))
    (when (= (length order) count) (nreverse order))))

(defun hir-optimization-barriers (unit &optional fuel)
  ;; Derive capture/landing facts from the graph, not client-maintained flags.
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
          (when (eq (hir-instruction-opcode instruction) :capture)
            (let ((identity (second (hir-instruction-attributes instruction))))
              (if (%hir-binding-p identity)
                  (setf (gethash (hir-binding-cell identity) barriers) t)
                  (setf (gethash (hir-target-owner identity) barriers) t)))))))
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

(defun hir-self-reference-p (value function binding sources)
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
        (flet ((unique (value instruction position)
                 (let ((use (gethash value (car index))))
                   (and (consp use) (eq (car use) instruction) (eql (cdr use) position)))))
          ;; Only the original entry checks arity and allocates these cells.
          ;; Per-activation inner bindings and scoped checks stay in the loop.
          (let ((private (hir-private-cells function barriers)))
            (dotimes (i arity)
              (let ((arg (pop body)) (cell (pop body)))
                (unless (and arg cell (eq :argument (hir-instruction-opcode arg))
                             (eql i (first (hir-instruction-attributes arg)))
                             (eq :cell-new (hir-instruction-opcode cell))
                             (unique (hir-instruction-output arg) cell 0)
                             (gethash (hir-instruction-output cell) private))
                  (return-from hir-self-tail-plan nil))
                (push (hir-instruction-output cell) cells))))
          ;; An uncaptured implicit block has no runtime extent.
          (when (and (second body) (eq :block-enter (hir-instruction-opcode (first body)))
                     (eq :block-environment (hir-instruction-opcode (second body)))
                     (not (hir-target-captured-p (first (hir-instruction-attributes (first body))))))
            (setq environment (hir-instruction-output (second body)) body (cddr body)))
          (dolist (block blocks)
            (let* ((call (car (last (hir-block-instructions block))))
                   (inputs (hir-instruction-inputs call)) (ref (second inputs))
                   (end (hir-block-terminator block)) (kind (hir-instruction-opcode end))
                   (target (first (hir-instruction-attributes end))))
              (when (and (eq call (gethash ref (cdr definition)))
                         (= (length (cddr inputs)) arity)
                         (unique ref call 1)
                         (unique (hir-instruction-output call) end (if (eq kind :block-return) 2 0))
                         (hir-self-reference-p ref function binding sources)
                         (native-tail-environment-p (first inputs) function 32)
                         (or (eq kind :return)
                             (and target (member kind '(:jump :block-return))
                                  (native-tail-forward-p target block t nil fuel))))
                ;; Charge each inserted write and its fresh register, plus
                ;; control and polling. No callee body is copied.
                (when (or (minusp (decf (car fuel) (+ 2 (* 2 arity))))
                          (minusp (decf growth (* 6 (1+ arity)))))
                  (return-from hir-self-tail-plan nil))
                (push (cons block call) sites)))))
        (when sites (list function definition environment body (nreverse cells) sites))))))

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
      (loop for value in (hir-function-values *hir-function*) for id from 0
            do (setf (hir-value-id value) id)
            finally (setf (hir-function-value-count *hir-function*) id))
      (hir-refresh-predecessors *hir-function*))))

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
            ;; Later exhaustion cannot invalidate a complete sibling plan.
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
    ;; Nested arms can be allocated after their join. Visit in reverse
    ;; postorder without changing block layout. Each block schedules one
    ;; finish marker and at most two edges, even in cyclic graphs.
    (when (and (cdr blocks) (< (hash-table-count immutable) (hash-table-count cells)))
      (let ((seen (make-array (hir-function-block-count function) :initial-element nil))
            (work (list (hir-function-entry function))) (order nil) (rest nil))
        (declare (type simple-vector seen) (type list work order rest))
        (loop while work do
          (let ((block (pop work)))
            (if block
                (let ((id (hir-block-id block)))
                  (declare (type (unsigned-byte 32) id))
                  (unless (svref seen id)
                    (setf (svref seen id) t)
                    (push block work) (push nil work)
                    (dolist (target (hir-instruction-attributes (hir-block-terminator block)))
                      (push target work))))
                (push (pop work) order))))
        ;; Reads in the rest of the inventory still count for dead stores.
        (dolist (block blocks)
          (unless (svref seen (the (unsigned-byte 32) (hir-block-id block))) (push block rest)))
        (setq blocks (nconc order rest))))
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
  (let* ((blocks (hir-function-blocks function))
         (forward (if (and (null (cdr blocks))
                           (null (hir-instruction-attributes (hir-block-terminator (first blocks)))))
                      blocks (hir-forward-blocks function)))
         (order (or forward blocks))
         (facts (make-array (hir-function-value-count function) :initial-element nil))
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
    t))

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
                                  '(:constant :copy :primary :truth :values :values-list :value-ref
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

;; One-use mapping closures. Only COMPILE-NATIVE-SOURCE owns the whole
;; lowered graph. Retain the lexical growth decision with the completed
;; call, before leaving its declaration contour. Use the original binder
;; and actual capture locations, including lexical function bindings.
(defun hir-note-native-walk (call)
  (let* ((inputs (hir-instruction-inputs call))
         (ref (hir-value-producer (second inputs)))
         (name (and (%hir-instruction-p ref) (eq :function-reference (hir-instruction-opcode ref))
                    (first (hir-instruction-attributes ref)))))
    (when (and (member name '(mapc mapl mapcar maplist map some every notany notevery maphash))
               (standard-function-name-p name) (not (nthcdr 8 inputs))
               (< *hir-debug-level* 2) (not (eq (hir-reference-policy name) 'notinline))
               (not (eq (second (hir-instruction-attributes ref)) 'notinline)))
      (let* ((op (if (eq name 'map)
                     (let ((type (and (third inputs) (hir-value-producer (third inputs)))))
                       (when (and (%hir-instruction-p type) (eq :constant (hir-instruction-opcode type)))
                         (case (car (hir-instruction-attributes type)) ((nil) :discard) (list :list))))
                     name))
             (args (if (eq name 'map) (cdddr inputs) (cddr inputs)))
             (closure (and (first args) (hir-value-producer (first args))))
             (child (and (%hir-instruction-p closure) (eq :closure (hir-instruction-opcode closure))
                         (first (hir-instruction-attributes closure))))
             (count (length (cdr args))) (arity (if (eq name 'maphash) 2 count)))
        (when (and op child (<= 1 count 4) (or (not (eq name 'maphash)) (= 1 count))
                   (eq (hir-function-parent child) *hir-function*) (null (hir-function-name child))
                   (< (hir-function-debug-level child) 2) (= 1 (hir-function-block-count child))
                   (< (hir-function-value-count child) 64)
                   (not (nthcdr 4 (hir-function-parameters child)))
                   (= (length (hir-function-parameters child)) arity)
                   (not (intersection (hir-function-parameters child) lambda-list-keywords)))
          (let* ((speed (plusp (hir-inline-limit :priority)))
                 (entry (hir-function-entry child)) (body (hir-block-instructions entry))
                 (check (first body)) (limit (hir-inline-limit :work)))
            (when (and check (eq :check-arguments (hir-instruction-opcode check))
                       (equal (hir-instruction-attributes check) (list arity arity))
                       (eq :return (hir-instruction-opcode (hir-block-terminator entry)))
                       (<= (incf *hir-inline-work* (+ 8 (hir-function-value-count child))) limit)
                       (not (nthcdr 96 body))
                       (every (lambda (item)
                                (member (hir-instruction-opcode item)
                                  '(:argument :capture :cell-new :cell-read :cell-write :function-reference
                                    :constant :copy :primary :truth :values :values-list :value-ref :list
                                    :call :global-read :global-write :poll :dynamic-bind :environment-restore)))
                              (cdr body)))
              (push (list call op ref closure child (cdr args) (if speed :next :compact)
                          (hir-inline-limit (if speed :speed-growth :growth)) limit)
                    *hir-owner-walks*))))))))

(defun hir-native-walk-plan (group owners fuel)
  ;; Budget a function's sites together. A partial replacement can retain
  ;; a shared closure adapter and every captured cell. Resolve all use and
  ;; ownership claims against the graph *after* source tail-loop formation.
  (destructuring-bind (owner growth work sites) group
    (when (or (>= (hir-function-debug-level owner) 2) (nthcdr 8 sites))
      (return-from hir-native-walk-plan nil))
    (let ((pending (make-hash-table :test 'eq)) (moving (make-hash-table :test 'eq))
          (captured (make-hash-table :test 'eq)) (arities nil) (plan nil)
          (allowance 65536) (effort (car fuel)) (adapter nil) (shared nil))
      (dolist (site sites)
        (destructuring-bind (call op ref closure child sources mode budget limit) site
          (declare (ignore sources))
          (let* ((arity (length (hir-function-parameters child)))
                 (attributes (hir-instruction-attributes ref)))
            (unless (and (eq closure (gethash child owners))
                         (eq :call (hir-instruction-opcode call))
                         (not (eq (hir-reference-policy (first attributes) (second attributes)) 'notinline))
                         (= (length (hir-instruction-inputs closure)) (length (hir-function-captures child))))
              (return-from hir-native-walk-plan nil))
            ;; The sole worker moves intact. Charge imports, the extra
            ;; control edges, entry and callback polls, additional arguments,
            ;; collection and guarded arithmetic on speed-oriented sites.
            (incf growth (+ 96 (* 24 (1- arity))
                            (cond ((member op '(mapcar maplist :list)) 28)
                                  ((member op '(some every notany notevery)) 16) (t 0))
                            (if (eq mode :next) 192 0)))
            (setq allowance (min allowance budget) effort (min effort (- limit work)))
            (when (or (> growth allowance) (minusp effort)) (return-from hir-native-walk-plan nil))
            (push arity arities)
            (setf (gethash call pending) site (gethash child moving) t)
            (dolist (binding (hir-function-captures child)) (setf (gethash binding captured) t)))))
      (let* ((remaining (list effort)) (index (hir-instruction-use-index owner remaining)))
        ;; Bound the index, plan and per-splice traversals of this owner.
        (when (or (minusp (decf (car fuel) (* (+ 2 (length sites)) (- effort (car remaining)))))
                  (null index)) (return-from hir-native-walk-plan nil))
        (flet ((only (producer call position)
                 (let ((use (gethash (hir-instruction-output producer) (car index))))
                   (and (consp use) (eq (car use) call) (eql (cdr use) position)))))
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
              (let ((site (gethash ins pending)))
                (when site
                  (unless (and (only (third site) ins 1)
                               (only (fourth site) ins (if (member (second site) '(:list :discard)) 3 2)))
                    (return-from hir-native-walk-plan nil))
                  ;; Last site first leaves earlier calls in their original block.
                  (push (cons block site) plan)))))))
      (when (and (= (length plan) (length sites))
                 (<= (+ growth (if adapter 64 0) (if shared 24 0)) allowance))
        plan))))

(defun hir-walk-callback (child captures actuals)
  ;; Move this single basic block into the owner's loop. Copy argument
  ;; snapshots so type declarations cannot refine their sources. A mutable
  ;; parameter's CELL-NEW stays inside the loop, hence fresh on each visit.
  (let* ((entry (hir-function-entry child)) (contents (cdr (hir-block-instructions entry)))
         (bindings (list (cons (hir-function-environment child) *hir-dynamic*)))
         (dynamic nil))
    (labels ((resolve (value) (or (cdr (assoc value bindings)) (error "Missing inlined callback value."))))
      (hir-emit :poll nil nil nil :control)
      (dolist (ins contents)
        (let* ((opcode (hir-instruction-opcode ins)) (attrs (hir-instruction-attributes ins))
               (original (hir-instruction-output ins)) (origin (hir-instruction-origin ins))
               ;; The callback's activation no longer exists. Keep the
               ;; source of the moved operation under its surviving owner.
               (*hir-origin* (if (hir-location-p origin)
                                 (list* 'hir-location *hir-function* (cddr origin)) origin))
               (*hir-safety-level* (hir-instruction-safety-level ins))
               (result
                 (case opcode
                   (:capture (nth (first attrs) captures))
                   (:argument (hir-emit :copy (list (nth (first attrs) actuals)) :single))
                   (otherwise
                    (when (eq opcode :dynamic-bind) (setq dynamic t))
                    (hir-emit opcode (mapcar #'resolve (hir-instruction-inputs ins))
                      (and original (hir-value-kind original)) attrs (hir-instruction-effect ins))))))
          (when original
            (unless (eq opcode :capture)
              (setf (hir-value-type result) (hir-value-type original)
                    (hir-value-declaration result) (hir-value-declaration original)))
            (when (eq opcode :cell-new)
              (let ((binding (car attrs)))
                (setf (hir-binding-owner binding) *hir-function* (hir-binding-cell binding) result)
                (push binding (hir-function-bindings *hir-function*))))
            (push (cons original result) bindings))))
      (let ((value (resolve (first (hir-instruction-inputs (hir-block-terminator entry))))))
        (when dynamic (hir-emit :environment-restore (list *hir-dynamic*) nil nil :control))
        value))))

(defun hir-install-native-walk (site block *hir-function*)
  (destructuring-bind (call op ref closure child sources step budget effort) site
    (declare (ignore budget effort))
    (let* ((*hir-origin* (hir-instruction-origin call)) (*hir-safety-level* (hir-instruction-safety-level call))
           (*hir-dynamic* (first (hir-instruction-inputs call)))
           (*hir-block* (make-hir-block-record))
           (values (hir-function-values *hir-function*)) (blocks (hir-function-blocks *hir-function*))
           (after (member call (hir-block-instructions block)))
           (entry (ldiff (hir-block-instructions block) after)) (end (hir-block-terminator block))
           (hash (eq op 'maphash)) (collect (member op '(mapcar maplist :list)))
           (predicate (member op '(some every notany notevery)))
           (mode (cond (hash 3) ((or predicate (member op '(:list :discard))) 2)
                       ((member op '(mapl maplist)) 1) (t 0)))
           (captures (hir-instruction-inputs closure)) (cursors nil) (header nil) (finish nil) (actuals nil) (result nil) (binding nil))
      (labels ((walk (cursor mode &optional value)
                 (hir-emit :walk (if value (list cursor value) (list cursor)) :single (list mode) :call))
               (seal () (setf (hir-block-instructions *hir-block*) (nreverse (hir-block-instructions *hir-block*))))
               (go-to (target) (hir-terminate :jump nil (list target)) (seal)))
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
        (dolist (source sources) (push (walk source mode (first cursors)) cursors))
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
          (dolist (cursor cursors) (push (walk cursor :first) actuals))
          (when hash (setq actuals (list (first actuals) (walk (first cursors) :second))))
          (let* ((group (hir-walk-callback child captures actuals))
                 (primary (and (or collect predicate) (hir-single group))))
            (when collect
              (hir-emit :cell-write (list result (walk (first cursors) :push primary)) :single nil :write))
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
                (list (cond (result (hir-emit :cell-read (list result) :single nil :read))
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

(defun hir-native-walks (unit groups)
  (let ((owners (make-hash-table :test 'eq)) (removed (make-hash-table :test 'eq))
        (fuel (list 65536)) (candidates nil) (plans nil))
    ;; Reject any child with descendants or more than one closure site.
    ;; Finish the bounded audit on the original graph before splicing.
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf (car fuel) (1+ (hir-function-block-count function))))
        (return-from hir-native-walks nil))
      (setf (gethash (hir-function-parent function) owners) :parent)
      (dolist (block (hir-function-blocks function))
        (dolist (ins (hir-block-instructions block))
          (when (minusp (decf (car fuel))) (return-from hir-native-walks nil))
          (when (eq :closure (hir-instruction-opcode ins))
            (let ((child (first (hir-instruction-attributes ins))))
              (setf (gethash child owners) (if (gethash child owners) :shared ins)))))))
    (dolist (group groups)
      (when (minusp (decf (car fuel))) (return-from hir-native-walks nil))
      (let ((plan (hir-native-walk-plan group owners fuel)))
        (when plan (push (cons (first group) plan) plans))))
    (when (and plans (not (minusp (car fuel))))
      (dolist (plan plans)
        (dolist (entry (cdr plan))
          (let* ((site (cdr entry)) (child (fifth site)))
            (setf (gethash child removed) t)
            (dolist (binding (hir-function-captures child))
              (when (%hir-binding-p binding) (push binding candidates)))
            (hir-install-native-walk site (car entry) (car plan)))))
      (setf (hir-unit-functions unit) (remove-if (lambda (f) (gethash f removed)) (hir-unit-functions unit)))
      ;; A surviving sibling keeps its actual shared location. Refresh only
      ;; the captures we removed, and only on a complete post-splice audit.
      (let ((barriers (hir-optimization-barriers unit 65536)))
        (when barriers
          (dolist (binding candidates)
            (unless (gethash (hir-binding-cell binding) barriers)
              (setf (hir-binding-captured-p binding) nil))))))))
