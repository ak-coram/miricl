;;;; Reconstruct semantic HIR for the optimizing Wasm compiler.
(in-package :miricl-compiler)

(defun hir-code-to-unit (payload)
  "Reconstruct semantic HIR for native compilation of a compact-code FASL."
  (declare (optimize (safety 3)))
  (hir-code-to-unit-checked (validate-hir-code payload)))

(defun hir-code-to-unit-checked (payload &optional (optimize-p t))
  ;; PAYLOAD is the private decoded snapshot obtained at wire ingestion.
  (let* ((literals (svref payload 0))
         (descriptors (svref payload 1)) (count (length descriptors))
         (functions (make-array count)) (values (make-array count))
         (blocks (make-array count)) (captures (make-array count))
         (closures nil) (fixups nil) (captured nil))
    ;; Reserve canonical identities before connecting code and capture edges.
    (dotimes (fi count)
      (let* ((d (svref descriptors fi))
             (value-count (+ (svref d 1) (svref d 11)))
             (f (make-hir-function-record (svref d 0) nil (svref d 10)
                  nil nil nil nil nil nil value-count))
             (vs (make-array value-count)) (bs (make-array (length (svref d 5)))))
        (setf (svref functions fi) f (svref values fi) vs (svref blocks fi) bs
              (svref captures fi) (make-array (svref d 4) :initial-element nil))
        (dotimes (i (length vs)) (setf (svref vs i) (make-hir-value-record i :single f nil)))
        (loop for i from 0 below (length (svref d 9)) by 2 do
          (let* ((register (svref (svref d 9) i))
                 (type (svref (svref d 9) (1+ i)))
                 (value (svref vs (if (minusp register) (lognot register) register))))
            (if (minusp register)
                (setf (hir-value-declaration value) 'fixnum)
                (progn
                  (compiler-type-specifier type)
                  (setf (hir-value-type value) type)))))
        (dotimes (i (length bs))
          (setf (svref bs i) (make-hir-block-record i)))
        (setf (hir-function-values f) (coerce vs 'list)
              (hir-function-debug-level f) (svref d 12)
              (hir-function-optimization-policy f) (svref d 13)
              (hir-function-blocks f) (coerce bs 'list)
              (hir-function-block-count f) (length bs)
              (hir-function-environment f) (svref vs (svref d 2))
              (hir-function-entry f) (svref bs (svref d 3)))
        (setf (hir-value-kind (hir-function-environment f)) :dynamic
              (hir-value-producer (hir-function-environment f)) f)
        (dotimes (bi (length bs))
          (let* ((bd (svref (svref d 5) bi)) (block (svref bs bi)) (parameter (svref bd 0)))
            (when (plusp parameter)
              (let ((value (svref vs (1- parameter))))
                (when (hir-value-producer value) (hir-code-error parameter "register has multiple definitions"))
                (setf (hir-block-parameters block) (list value)
                      (hir-value-producer value) block (hir-value-kind value) :multiple)))
            (when (plusp (svref bd 1))
              (setf (hir-block-environment block) (svref vs (1- (svref bd 1)))))))))
    (dotimes (fi count)
      (let* ((d (svref descriptors fi)) (f (svref functions fi))
             (locations (hir-code-location-map (svref d 6)))
             (origins (when locations
                        (map 'vector (lambda (entry) (when entry (list* 'hir-location f entry)))
                             (unpack-location-map locations t))))
             (vs (svref values fi)) (bs (svref blocks fi)) (next-group (svref d 1)))
        (let ((scratch (make-array (+ 6 (svref d 7)) :initial-element 0)))
          (dotimes (bi (length bs))
            (let* ((block (svref bs bi)) (code (svref (svref (svref d 5) bi) 2))
                   (pc 0) (body nil) (origin nil))
              (loop while (< pc (length code)) do
                (setq pc (read-hir-code-instruction code pc scratch))
                (let* ((number (svref scratch 0)) (spec (svref *hir-code-operations* number))
                       (opcode (cond ((<= 35 number 36) :function-reference)
                                     ((eq (first spec) :checked-jump) :jump) (t (first spec))))
                       (out (svref scratch 2)) (n (svref scratch 3))
                       (inputs (loop for i below n collect (svref vs (svref scratch (+ i 6)))))
                       (a (when (plusp (fourth spec)) (svref scratch 4)))
                       (b (when (> (fourth spec) 1) (svref scratch 5)))
                       (output (when (plusp out) (svref vs (1- out))))
                       (instruction (make-hir-instruction-record opcode inputs output nil origin
                                      (case opcode
                                        ((:argument-present :keyword-present :keyword-argument) :read)
                                        (:check-keywords :check) (otherwise :control))
                                      (svref scratch 1))))
                  ;; A marker refers to the following instructions in this
                  ;; block. It is not a step or an operation in semantic HIR.
                  (when (eq opcode :location)
                    (setq origin (when (plusp a) (svref origins (1- a)))))
                  (when (or (eq opcode :call-primary)
                            (and (member opcode '(:control-call :restart-signal)) (>= a 8)))
                    ;; Reconstruct ordinary semantic HIR. The shared native
                    ;; liveness pass can scalarize this pair again; consumers
                    ;; need no second set of call/type/control-flow rules.
                    (let* ((group (svref vs next-group))
                           (ordinary (eq opcode :call-primary))
                           (call (make-hir-instruction-record (if ordinary :call opcode) inputs group
                                    (if ordinary (when (seventh spec) (list (seventh spec))) (list (- a 8)))
                                    origin :call (svref scratch 1))))
                      (incf next-group)
                      (setf (hir-value-kind group) :multiple (hir-value-producer group) call
                            (hir-instruction-opcode instruction) :primary
                            (hir-instruction-inputs instruction) (list group))
                      (setq opcode :primary)
                      (push call body)))
                  (when output
                    (when (hir-value-producer output) (hir-code-error out "register has multiple definitions"))
                    (setf (hir-value-producer output) instruction
                          (hir-value-kind output)
                          (case opcode
                            ((:values :call :multiple-value-call :control-call :restart-signal) :multiple)
                            ((:dynamic-bind :block-enter :block-environment) :dynamic)
                            (otherwise :single))))
                  (setf (hir-instruction-attributes instruction)
                    (case opcode
                      (:call (when (seventh spec) (list (seventh spec))))
                      ((:constant :global-read :global-write :dynamic-bind)
                       (list (svref literals a)))
                      (:function-reference
                       (case number (35 (list (svref literals a) 'inline))
                         (36 (list (svref literals a) 'notinline)) (otherwise (list (svref literals a)))))
                      ((:argument :argument-present :rest-argument :dynamic-rest-argument :value-ref :control-call :restart-signal
                        :check-apply-arguments :checked-argument) (list a))
                      (:check-arguments (list a (1- b)))
                      ((:keyword-present :keyword-argument) (list a (svref literals b)))
                      (:check-keywords
                       (let ((descriptor (copy-hir-keyword-check (svref literals b))))
                         (list a (first descriptor) (second descriptor))))
                      ;; Only these two operands can need a lexical identity
                      ;; that will be known after resolving the closure graph.
                      (:capture (push (cons fi instruction) fixups) (list a nil))
                      (:block-environment (push (cons fi instruction) fixups) nil)
                      (:closure
                       (let ((child (svref functions a)))
                         (when (and (hir-function-parent child) (not (eq (hir-function-parent child) f)))
                           (hir-code-error a "function has multiple lexical parents"))
                         (setf (hir-function-parent child) f)
                         (push (list fi a inputs) closures) (list child)))
                      (:cell-new
                       (let ((binding (make-hir-binding-record (gensym "HIR-LOCAL-") f output nil nil t)))
                         (push binding (hir-function-bindings f)) (list binding)))
                      (:block-enter (list (make-hir-target-record nil f (svref bs a) output)))
                      (:branch (list (svref bs a) (svref bs b)))
                      (:jump (list (svref bs a)))
                      (:block-return (when (plusp a) (list (svref bs (1- a)))))))
                  (when (eq opcode :checked-argument)
                    ;; The source frontend normally dominates this private
                    ;; access with an APPLY check. Reestablish that boundary
                    ;; for serialized IR before native list traversal.
                    (push (make-hir-instruction-record :check-apply-list inputs nil nil origin :check) body))
                  (unless (member opcode '(:location :debug-step :debug-resume))
                    (if (sixth spec) (setf (hir-block-terminator block) instruction)
                        (push instruction body)))))
              (setf (hir-block-instructions block) (nreverse body)))))))
    ;; Captures use binding identities, including captures forwarded through
    ;; intermediate closures. Resolve those edges with a bounded worklist.
    (labels ((capture-identity (fi value)
               (let ((producer (hir-value-producer value)))
                 (when (%hir-instruction-p producer)
                   (case (hir-instruction-opcode producer)
                     ((:cell-new :block-enter) (first (hir-instruction-attributes producer)))
                     (:capture (svref (svref captures fi) (first (hir-instruction-attributes producer)))))))))
      (loop with pending = closures while pending do
        (let ((next nil) (progress nil))
          (dolist (closure pending)
            (let ((fi (first closure)) (child (second closure)) (complete t))
              (loop for input in (third closure) for i from 0 do
                (let ((id (capture-identity fi input)) (previous (svref (svref captures child) i)))
                  (unless id (setq complete nil))
                  (when (and id previous (not (eq id previous)))
                    (hir-code-error child "inconsistent lexical capture identity"))
                  (when (and id (null previous))
                    (setf (svref (svref captures child) i) id) (setq progress t))))
              (unless complete (push closure next))))
          (when (and next (not progress)) (hir-code-error payload "unresolved or circular lexical captures"))
          (setq pending next)))
      (dotimes (fi count)
        (let ((f (svref functions fi)))
          (setf (hir-function-captures f) (coerce (svref captures fi) 'list))
          (dolist (id (hir-function-captures f))
            (cond ((%hir-binding-p id)
                   ;; Resolve each slot to its allocation before selecting
                   ;; storage. A visible frame at any hop keeps the cell.
                   (unless (hir-binding-captured-p id)
                     (setf (hir-binding-captured-p id) t
                           (hir-binding-assigned-p id)
                           (>= (hir-function-debug-level (hir-binding-owner id)) 2))
                     (setq captured t))
                   (when (>= (hir-function-debug-level f) 2)
                     (setf (hir-binding-assigned-p id) t)))
                  ((%hir-target-p id) (setf (hir-target-captured-p id) t))
                  (t (hir-code-error fi "function has no lexical capture source"))))))
      (dolist (entry fixups)
        (let ((fi (car entry)) (instruction (cdr entry)))
          (case (hir-instruction-opcode instruction)
            (:capture
             (let ((id (svref (svref captures fi) (first (hir-instruction-attributes instruction)))))
               (setf (second (hir-instruction-attributes instruction)) id)
               (when (%hir-target-p id) (setf (hir-value-kind (hir-instruction-output instruction)) :dynamic))))
            (:block-environment
             (let ((id (capture-identity fi (first (hir-instruction-inputs instruction)))))
               (unless (%hir-target-p id) (hir-code-error payload "block environment has no lexical target"))
               (setf (hir-instruction-attributes instruction) (list id))))))))
    (let ((unit (make-hir-unit :functions (coerce functions 'list))))
      (dolist (function (hir-unit-functions unit)) (hir-refresh-predecessors function))
      ;; These are admission checks for the untrusted stored program, not
      ;; integrity checks on the reconstruction algorithm.
      (verify-hir-code-operands unit captured)
      (verify-hir-code-dominance unit)
      ;; A private copy for emission has already passed through the source
      ;; pipeline. Still validate the snapshot, without replaying decisions.
      (when optimize-p (optimize-hir-checked unit))
      unit)))

(defun verify-hir-code-operands (unit &optional reconstruct-captures)
  ;; A wire-level register is not a proof of an internal representation. The
  ;; native ABI uses unchecked context/cell accesses, unlike the guarded VM.
  (declare (optimize (safety 3)))
  (let ((parents (make-hash-table :test 'eq)))
   (labels ((context-p (value)
             (or (eq value (hir-function-environment (hir-value-owner value)))
                 (let ((producer (hir-value-producer value)))
                   (and (%hir-instruction-p producer)
                        (member (hir-instruction-opcode producer) '(:dynamic-bind :block-environment))))))
           (group (value)
             (unless (eq (hir-value-kind value) :multiple)
               (hir-code-error (hir-value-id value) "expected a multiple-value register"))))
    (dolist (function (hir-unit-functions unit))
      ;; Wire closure indices determine parent edges; constructing fresh
      ;; records does not establish that these external edges are acyclic.
      (let ((parent function) (path nil))
        (loop while (and parent (not (eq (gethash parent parents) :done))) do
          (when (gethash parent parents)
            (hir-code-error (hir-function-name function) "circular function-parent chain"))
          (setf (gethash parent parents) :visiting)
          (push parent path)
          (setq parent (hir-function-parent parent)))
        (dolist (parent path) (setf (gethash parent parents) :done)))
      ;; Register counts come from the wire, including registers never used
      ;; by an instruction. Every one must still have a real definition.
      (dolist (value (hir-function-values function))
        (unless (hir-value-producer value)
          (hir-code-error (hir-value-id value) "register has no definition")))
      (dolist (block (hir-function-blocks function))
        (when (and (hir-block-environment block) (not (context-p (hir-block-environment block))))
          (hir-code-error (hir-block-id block) "block has no dynamic environment"))
        (loop for body = (hir-block-instructions block) then (cdr body)
              for instruction = (if body (car body) (hir-block-terminator block)) do
          (let ((opcode (hir-instruction-opcode instruction)) (inputs (hir-instruction-inputs instruction)))
            (loop for input in inputs for index from 0 do
              ;; Only the private reconstruction pass infers storage. A
              ;; read or the resolved closure edge keeps the cell private.
              ;; Any other use, including a write or raw alias, vetoes it.
              (when (and reconstruct-captures (not (member opcode '(:cell-read :closure))))
                (let ((id (hir-lexical-identity input)))
                  (when (%hir-binding-p id) (setf (hir-binding-assigned-p id) t))))
              (when (and (context-p input)
                         (not (and (zerop index)
                           (member opcode '(:dynamic-bind :environment-restore :global-read :global-write :block-enter
                                            :call :control-call :restart-signal :multiple-value-call :block-return :throw)))))
                (hir-code-error opcode "private environment used as Lisp data")))
            (when (member opcode '(:dynamic-bind :environment-restore :global-read :global-write :block-enter
                                  :call :control-call :restart-signal :multiple-value-call :block-return :throw))
              (unless (context-p (first inputs)) (hir-code-error opcode "operand is not a dynamic environment")))
            (when (member opcode '(:cell-read :cell-write))
              (unless (%hir-binding-p (hir-lexical-identity (first inputs)))
                (hir-code-error opcode "operand is not a lexical cell")))
            (when (eq opcode :block-return)
              (unless (%hir-target-p (hir-lexical-identity (second inputs)))
                (hir-code-error opcode "operand is not a lexical control target"))
              (cond ((third inputs) (group (third inputs)))
                    ((hir-instruction-attributes instruction)
                     (hir-code-error opcode "local block return requires a multiple-value group"))))
            (case opcode
              ((:cell-new :cell-write)
               (let ((value (if (eq opcode :cell-new) (first inputs) (second inputs))))
                 (unless (eq (hir-value-kind value) :single)
                   (hir-code-error (hir-value-id value) "lexical cell requires a single value"))))
              (:function-reference
               (compiler-function-name (first (hir-instruction-attributes instruction)) "HIR function name"))
              (:block-enter
               (let ((target (first (hir-instruction-attributes instruction))))
                 (unless (and (%hir-target-p target)
                              (eq (hir-target-owner target) function)
                              (hir-instruction-output instruction)
                              (eq (hir-target-token target) (hir-instruction-output instruction)))
                   (hir-code-error opcode "lexical target owner or token does not match its block entry"))
                 (when (and (hir-target-captured-p target)
                            (not (hir-block-environment (hir-target-block target))))
                   (hir-code-error opcode "captured landing requires a dynamic environment"))))
              (:values
               (unless (every (lambda (input) (eq (hir-value-kind input) :single)) inputs)
                 (hir-code-error opcode "VALUES operands must be single values")))
              (:branch
               (unless (and (eq (hir-value-kind (first inputs)) :single)
                            (every (lambda (target) (null (hir-block-parameters target)))
                              (hir-instruction-attributes instruction)))
                 (hir-code-error opcode "invalid HIR conditional")))
              (:copy
               (unless (and (eq (hir-value-kind (first inputs)) :single)
                            (hir-instruction-output instruction)
                            (eq (hir-value-kind (hir-instruction-output instruction)) :single))
                 (hir-code-error opcode "copy requires single-value operands")))
              ((:primary :value-ref :values-list :return) (group (first inputs)))
              (:jump (when inputs (group (first inputs))))
              (:throw (group (third inputs)))
              (:multiple-value-call (mapc #'group (cddr inputs))))
            (when (member opcode '(:jump :block-return))
              (let ((successors (hir-instruction-attributes instruction)))
                (when successors
                  (unless (if (and (eq opcode :jump) (null inputs))
                              (null (hir-block-parameters (first successors)))
                              (and (= (length (hir-block-parameters (first successors))) 1)
                                   (eq (hir-value-kind (first (hir-block-parameters (first successors)))) :multiple)))
                    (hir-code-error opcode "successor parameters and incoming values must be multiple-value groups"))))))
          (unless body (return))))))
  t))

(defun verify-hir-code-dominance (unit)
  ;; Immediate dominators use linear storage. Include lexical exception landing
  ;; edges: a captured RETURN-FROM/GO can reach its owner's target block.
  (declare (optimize (safety 3)))
  (dolist (function (hir-unit-functions unit))
    (let* ((blocks (coerce (hir-function-blocks function) 'vector)) (n (length blocks))
           (successors (make-array n :initial-element nil)) (predecessors (make-array n :initial-element nil))
           (seen (make-array n :initial-element nil)) (rank (make-array n :initial-element -1))
           (dom (make-array n :initial-element -1)) (order nil)
           (entry (hir-block-id (hir-function-entry function)))
           (definition (make-array (hir-function-value-count function) :initial-element -1))
           (position (make-array (hir-function-value-count function) :initial-element -1)))
      (setf (svref definition (hir-value-id (hir-function-environment function))) -2)
      (dotimes (i n)
        (let ((block (svref blocks i)))
          (dolist (target (hir-instruction-attributes (hir-block-terminator block)))
            (pushnew (hir-block-id target) (svref successors i)))
          (dolist (value (hir-block-parameters block))
            (setf (svref definition (hir-value-id value)) i (svref position (hir-value-id value)) -2))
          (loop for instruction in (hir-block-instructions block) for p from 0 do
            (when (eq (hir-instruction-opcode instruction) :block-enter)
              (pushnew (hir-block-id (hir-target-block (first (hir-instruction-attributes instruction))))
                       (svref successors i)))
            (let ((output (hir-instruction-output instruction)))
              (when output (setf (svref definition (hir-value-id output)) i
                                (svref position (hir-value-id output)) p))))
          ;; SUCCESSORS has already removed duplicate edges from this block.
          ;; Each source index is visited once, so predecessor insertion needs
          ;; no search through a potentially large join's incoming edges.
          (dolist (target (svref successors i)) (push i (svref predecessors target)))))
      (let ((work (list (cons entry nil))))
        (loop while work do
          (let* ((item (pop work)) (i (car item)))
            (cond ((cdr item) (push i order))
                  ((not (svref seen i))
                   (setf (svref seen i) t) (push (cons i t) work)
                   (dolist (target (svref successors i))
                     (unless (svref seen target) (push (cons target nil) work))))))))
      (loop for i in order for r from 0 do (setf (svref rank i) r))
      (setf (svref dom entry) entry)
      (labels ((intersect-paths (a b)
                 (loop until (= a b) do
                   (loop while (> (svref rank a) (svref rank b)) do (setq a (svref dom a)))
                   (loop while (> (svref rank b) (svref rank a)) do (setq b (svref dom b)))) a)
               (use (value block p)
                 (when (svref seen block)
                   (let* ((id (hir-value-id value)) (d (svref definition id)) (walk block))
                     (unless (= d -2)
                       (when (or (minusp d) (not (svref seen d)))
                         (hir-code-error id "register definition does not reach its use"))
                       (if (= d block)
                           (unless (< (svref position id) p)
                             (hir-code-error id "register used before its definition"))
                           (progn
                             (loop while (> (svref rank walk) (svref rank d)) do (setq walk (svref dom walk)))
                             (unless (= walk d) (hir-code-error id "register definition does not dominate its use")))))))))
        (loop with changed = t while changed do
          (setq changed nil)
          (dolist (i (cdr order))
            (let ((parent -1))
              (dolist (pred (svref predecessors i))
                (when (not (minusp (svref dom pred)))
                  (setq parent (if (minusp parent) pred (intersect-paths parent pred)))))
              (unless (= parent (svref dom i)) (setf (svref dom i) parent) (setq changed t)))))
        (dotimes (i n)
          (let ((block (svref blocks i)))
            (when (hir-block-environment block) (use (hir-block-environment block) i -1))
            (loop for body = (hir-block-instructions block) then (cdr body)
                  for instruction = (if body (car body) (hir-block-terminator block))
                  for p from 0 do
              (dolist (value (hir-instruction-inputs instruction)) (use value i p))
              (unless body (return))))))))
  t)
