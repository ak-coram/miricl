;;;; Object-level control/data flow, separate from the definition linker IR.
(in-package :miricl-compiler)

;; Frontend preparation can create lexical helper functions before the
;; remaining compiler library has loaded.
(defvar *compiling-evaluation* nil)

(defvar *hir-load-time-recipes* nil)
(defvar *hir-load-time-evaluator* nil)
(defvar *hir-file-values* nil)
(defvar *hir-file-owner* nil)
(defvar *hir-source-environments* nil)

;; Share the layout check across the private predicates. Longer records are
;; valid. Guard slot zero even on a direct call with an invalid minimum.
(defun hir-record-p (object tag minimum)
  (and (simple-vector-p object) (integerp minimum) (plusp minimum)
       (>= (length object) minimum)
       (eq (svref (the simple-vector object) 0) tag)))

;; The private field and predicate macros all take one operand. Share their
;; expander instead of building a general macro lambda list for every slot.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun install-hir-record-macro (name index tag)
    (setf (get name 'miricl::runtime-inline-macro) t
          (macro-function name)
          (lambda (form environment)
            (declare (ignore environment))
            (unless (and (consp form) (consp (cdr form)) (null (cddr form)))
              (compiler-input-fail "record access" form "expected one argument"))
            (if tag
                (list 'hir-record-p (second form) (list 'quote tag) index)
                (list 'svref (list 'the 'simple-vector (second form)) index))))))

;; Internal records have fixed, named vector layouts on both hosts. Keep the
;; ordinary constructor, copier and predicate functions available, while hot
;; field references (including SETF places) expand to a single indexed access.
(defmacro define-hir-record (name &rest slots)
  (let* ((package (symbol-package name))
         (predicate (intern (concatenate 'string (symbol-name name) "-P") package))
         (constructor (intern (concatenate 'string "MAKE-" (symbol-name name) "-RECORD") package))
         (installations nil)
         (forms (list (list* 'defstruct (list name '(:type vector) :named) slots))))
    ;; Hot compiler paths know their record layout. Expand positional creation
    ;; to VECTOR, avoiding interpreted DEFSTRUCT construction and keyword/slot
    ;; lookup for every SSA value and instruction. Ordinary constructors remain
    ;; available for callers using the named keyword interface.
    (push (list 'defmacro constructor (cons '&optional slots)
            (list* 'list ''vector (list 'list ''quote (list 'quote name))
              (mapcar (lambda (slot) (if (consp slot) (car slot) slot)) slots))) forms)
    (push (list 'deftype name nil (list 'quote (list 'satisfies predicate))) forms)
    (loop for slot in slots for index from 1 do
      (let ((accessor (intern (concatenate 'string (symbol-name name) "-"
                               (symbol-name (if (consp slot) (car slot) slot))) package)))
        (push (list 'install-hir-record-macro (list 'quote accessor) index nil) installations)))
    (let ((test (intern (concatenate 'string "%" (symbol-name predicate)) package)))
      (push (list 'install-hir-record-macro (list 'quote test)
              (1+ (length slots)) (list 'quote name)) installations))
    ;; Make the definitions available both during compilation and when
    ;; loading a cached host FASL.
    (push (list* 'eval-when '(:compile-toplevel :load-toplevel :execute)
            (list 'setf (list 'get (list 'quote constructor) (list 'quote 'miricl::runtime-inline-macro)) t)
            (nreverse installations)) forms)
    (cons 'progn (nreverse forms))))

(define-hir-record hir-unit functions)
(setf (documentation 'hir-unit 'type)
      "A compilation unit containing functions in high-level intermediate representation."
      (documentation 'hir-unit-functions 'function)
      "Return the functions in a high-level intermediate representation unit."
      (documentation '(setf hir-unit-functions) 'function)
      "Replace the functions in a high-level intermediate representation unit.")
;; The packed default has COMPILATION-SPEED 1, SPACE 2 and SPEED 1.
(define-hir-record hir-function name parent parameters environment entry blocks captures bindings values
  (value-count 0) (block-count 0) (debug-level 1) (optimization-policy 25))
(define-hir-record hir-block id parameters instructions terminator predecessors environment)
(define-hir-record hir-value id kind owner producer (type t) declaration)
(define-hir-record hir-instruction opcode inputs output attributes origin effect (safety-level 1))
(define-hir-record hir-binding name owner cell special-p captured-p assigned-p local)
(define-hir-record hir-local definition variables functions targets types policy debug-level used-p function (safety-level 1) macro-context (size-policy 25))
(define-hir-record hir-target name owner block token captured-p)
(define-hir-record hir-debug-site kind operator value variables functions targets types parent owner form macros)
(defvar *hir-unit*)
(defvar *hir-function*)
(defvar *hir-block*)
(defvar *hir-dynamic*)
(defvar *hir-origin*)
(defvar *hir-location* nil)
(defvar *hir-location-budget* 65536)
(defvar *hir-transient-locations* nil)
(defvar *hir-omit-entry-locations* nil)
(defvar *hir-specials*)
(defvar *hir-types* nil)
(defvar *hir-inline-policy* nil)
(defvar *hir-file-operator-references* nil)
(defvar *hir-load-definitions* nil)
(defvar *hir-named-definition* nil)
(defvar *hir-named-unit* nil)
(defvar *hir-self-calls* nil)
(defvar miricl::%global-inline-policy nil)
(defvar *hir-function-index* nil)
(defvar *hir-inlining* nil)
(defvar *hir-inline-small-functions* :automatic)
(defvar *hir-inline-file-block* nil)
(defvar *hir-inline-file-bindings* nil)
;; The bootstrap selects its own definitions list without affecting reentrant calls.
(defvar *hir-grouped-module-definitions* nil)
(defvar *hir-inline-budget* 0)
(defvar *hir-inline-work* 0)
(defvar *hir-inline-growth-policy* nil)
(defvar *hir-native-walks* nil)
(defvar *hir-owner-walks* nil)
(defvar *hir-debug-level* 1)
(defvar *hir-safety-level* 1)
(defvar *hir-default-size-policy* 25)
(defvar *hir-size-policy* 25)
(defvar *hir-source-path* nil)
(defvar *hir-debug-sites* nil)
(defvar *hir-macro-context* nil)
(defvar *hir-debug-write-types* nil)
(defvar *hir-file-write-checks* nil)
;; Keep marker generation disabled until both executable HIR and native
;; lowering support the debugger operations. Compact HIR execution enables
;; these markers; native lowering keeps its own DEBUG policy.
(defvar *hir-debug-info-enabled* nil)

;; Location records are independent of debugger evaluation. Placing one in
;; the existing instruction origin lets copies, projections and synthetic
;; checks carry it without retaining the reader occurrence, source or scope.
;; Its owner is a compilation-local identity. Only the detached record gets
;; a small index in the executable, and only if an instruction survives.
(defun hir-location-p (origin)
  (and (consp origin) (eq (car origin) 'hir-location) (consp (cdr origin))
       (simple-vector-p (cddr origin))))

(defun hir-inline-operators ()
  ;; Inlining is suppressed by the existing DEBUG 2 policy. A one-use
  ;; entry may still inline a DEBUG 1 local, including nested expansions.
  ;; Preserve the chain as names, never as lexical binding records.
  (let ((names nil))
    (loop repeat 12 for binding in *hir-inlining* do
      (let* ((name (hir-binding-name binding)) (symbol (if (consp name) (second name) name))
             (text (symbol-name symbol)))
        (when (> (length text) 120) (setq text (subseq text 0 120)))
        (push (if (consp name) (concatenate 'string "(SETF " text ")") text) names)))
    (coerce names 'simple-vector)))

(defun make-hir-location (level language role kind source revision start end line column
                           name arity excerpt base expansion)
  (declare (optimize (safety 3)))
  (when (and (member level '(0 1 2 3)) (plusp *hir-location-budget*))
    (flet ((text (value limit)
               (and (stringp value) (<= (length value) limit) (coerce value 'simple-string)))
             (position-p (n) (typep n '(unsigned-byte 30))))
      (let* ((name (text name 256))
             (source (and (position-p start) (position-p end) (<= start end)
                          (position-p line) (plusp line) (position-p column) (plusp column)
                          (text source 1024)))
             (revision (and source revision))
             ;; Guest frontends only retain excerpts under explicit DEBUG 3.
             (guest (case language (:clojure 4) (:elisp 132) (otherwise 0)))
             (excerpt (and source (or (= level 3) (and (zerop level) (zerop guest)))
                           (position-p base) (<= base start)
                           (text excerpt 240)))
             (flags (+ level guest
                       (if (eq kind :definition) 8 0)
                       (* 16 (or (position role
                                   '(:expression :invocation :user :toplevel :helper :definition)) 0))))
             (expansion (loop repeat 12 while (consp expansion)
                              for step = (pop expansion)
                              for operator = (text step 128)
                              when operator collect operator)))
        (when (and excerpt (> start (+ base (length excerpt)))) (setq excerpt nil))
        (when (or source name)
          (decf *hir-location-budget* (+ 16 (length excerpt) (length expansion)))
          (when (minusp *hir-location-budget*) (setq excerpt nil))
          (let ((entry (vector flags source (if (position-p revision) revision (text revision 128))
                               (and source start) (and source end) (and source line) (and source column)
                               excerpt (and excerpt base) name (text arity 32)
                               (when expansion (coerce expansion 'simple-vector)))))
            ;; The optional language-specific slot is an empty identity
            ;; token for guest frontends, or outer-to-inner inlined CL names.
            (list* 'hir-location *hir-function*
              (cond ((plusp guest)
                     (if *hir-request-key* (concatenate 'simple-vector entry (vector *hir-request-key*)) entry))
                    (*hir-inlining* (concatenate 'simple-vector entry (vector (hir-inline-operators))))
                    (t entry)))))))))

(defun hir-leaf-expression-p (form)
  ;; A macro can mutate its input. Do not follow an unchecked or cyclic
  ;; invocation spine looking for an excuse to retain a broad excerpt.
  (or (atom form)
      (loop repeat 64 do
        (unless (consp form) (return (null form)))
        (when (consp (pop form)) (return nil)))))

(defun hir-source-location (form &optional definition)
  ;; A one-use evaluation may carry its own sites through execution. A
  ;; closure escaping from it obeys its own lexical retention policy.
  (let* ((root (null (hir-function-parent *hir-function*)))
         (transient (and root *hir-transient-locations*)))
    (when (and miricl-debugger::*origin* (plusp *hir-location-budget*)
               (not (and root *hir-omit-entry-locations*))
               (or transient (plusp *hir-debug-level*)))
      (let* ((origin miricl-debugger::*origin*) (source (svref origin 1))
             (steps (svref origin 6)) (level (if transient 0 *hir-debug-level*))
             (definition (or definition
                             (and (not steps) (not (eq form source))
                                  (consp source) (member (first source) '(lambda defun)))))
             ;; An enclosing form could span a nested declaration opting out
             ;; of retention. Only copy text for known leaf expressions.
             (leaf (and (= level 3) (not definition)
                        (if steps
                            (hir-leaf-expression-p (svref (car (last steps)) 1))
                            (and (eq form source) (hir-leaf-expression-p form))))))
        (miricl-debugger::%location origin level definition leaf)))))

(defun adjacent-location-p (left right)
  ;; Repeated synthetic operands can have different construction identities
  ;; yet denote the same invocation. Compare strings case-sensitively.
  (and (= (length left) (length right))
       (loop for i below 11 always (equal (svref left i) (svref right i)))
       (let ((a (svref left 11)) (b (svref right 11)))
         (or (eq a b) (and a b (= (length a) (length b)) (every #'equal a b))))
       (or (= (length left) 12) (eq (svref left 12) (svref right 12)))))

(defun location-number (builder instruction function)
  (let ((origin (hir-instruction-origin instruction)))
    (unless (hir-location-p origin) (return-from location-number 0))
    (unless (eq function (second origin))
      (hir-code-error nil "source location belongs to another function"))
    (unless (car builder)
      (setf (car builder) (make-hash-table :test 'eq)
            (cdr builder) (make-array 8 :adjustable t :fill-pointer 0)))
    (or (gethash origin (car builder))
        (let* ((entries (cdr builder)) (count (length entries)) (entry (cddr origin)))
          (setf (gethash origin (car builder))
                (cond ((and (plusp count) (adjacent-location-p (aref entries (1- count)) entry)) count)
                      ((>= count 4096) 0)
                      (t (1+ (vector-push-extend entry entries)))))))))

(defun finish-location-map (builder owner &optional dictionary live)
  (when (and builder (car builder))
    (let* ((entries (cdr builder))
           ;; Derive the highest referenced marker from the final worker.
           ;; A rewrite can leave unused entries at the end of the builder.
           (count (if live (1+ (position t live :from-end t)) (length entries))))
      (pack-location-map owner entries count live dictionary))))

(defun hir-debug-origin (form variables functions targets)
  (unless (and *hir-debug-info-enabled* (= *hir-debug-level* 3))
    (return-from hir-debug-origin form))
  (unless *hir-debug-sites* (setq *hir-debug-sites* (make-hash-table :test 'eq)))
  ;; Debugger evaluation may name any visible binding, including one that the
  ;; program itself never reads. Capture those cells without retaining source.
  (dolist (entry (append variables functions targets))
    (let ((identity (cdr entry)))
      (when (and (%hir-binding-p identity) (not (hir-binding-special-p identity)))
        (setf (hir-binding-assigned-p identity) t)
        (when (hir-binding-local identity)
          (setf (hir-local-used-p (hir-binding-local identity)) t)))
      (when (%hir-target-p identity) (setf (hir-target-captured-p identity) t))
      (when (or (and (%hir-binding-p identity) (not (hir-binding-special-p identity))
                     (not (eq (hir-binding-owner identity) *hir-function*)))
                (and (%hir-target-p identity) (not (eq (hir-target-owner identity) *hir-function*))))
        (if (%hir-binding-p identity)
            (setf (hir-binding-captured-p identity) t (hir-binding-assigned-p identity) t)
            (setf (hir-target-captured-p identity) t))
        (unless (member identity (hir-function-captures *hir-function*))
          (setf (hir-function-captures *hir-function*)
            (append (hir-function-captures *hir-function*) (list identity)))))))
  (let* ((parent (and (gethash *hir-origin* *hir-debug-sites*)
                      (eq (hir-debug-site-owner *hir-origin*) *hir-function*) *hir-origin*))
         (kind (cond ((consp form) 2)
                     ((and (symbolp form) form (not (eq form t)) (not (keywordp form))) 1)
                     (t 0)))
         (site (make-hir-debug-site-record kind
                 (case kind (1 form) (2 (if (symbolp (car form)) (car form) 'funcall)))
                 nil variables functions targets *hir-types* parent *hir-function* form
                 (hir-visible-macros variables functions))))
    (setf (gethash site *hir-debug-sites*) t)
    site))

(defun native-optimization-level (body quality-name inherited)
  (declare (type list body) (type symbol quality-name) (type (integer 0 3) inherited))
  (loop while (and (consp (car body)) (eq (caar body) 'declare)) do
    (dolist (spec (cdar body))
      (when (eq (car spec) 'optimize)
        (dolist (quality (cdr spec))
          (let ((name (if (consp quality) (car quality) quality))
                (level (if (consp quality) (second quality) 3)))
            (unless (and (symbolp name) (integerp level) (<= 0 level 3)
                         (or (atom quality) (= (length quality) 2)))
              (error 'program-error))
            (when (eq name quality-name) (setq inherited level))))))
    (setq body (cdr body)))
  inherited)

(defun native-size-policy (body inherited)
  ;; Two bits each for SPEED, SPACE and COMPILATION-SPEED. Partial declarations
  ;; inherit; compile effort does not change run-time safety or debug contracts.
  (declare (type list body) (type (integer 0 63) inherited))
  (+ (* 16 (native-optimization-level body 'compilation-speed (ash inherited -4)))
     (* 4 (native-optimization-level body 'space (logand 3 (ash inherited -2))))
     (native-optimization-level body 'speed (logand inherited 3))))

(defun hir-note-optimization-policy (&optional form)
  ;; Whole-function machine passes must respect every lexical source scope.
  ;; A speed-oriented inner scope can conservatively veto outlining its owner.
  ;; LOCALLY enters its declared policy before any governed operation.
  (let ((old (hir-function-optimization-policy *hir-function*))
        (new (if (and (consp form) (eq (car form) 'locally))
                 (native-size-policy (cdr form) *hir-size-policy*)
                 *hir-size-policy*)))
    (unless (= old new)
      (setf (hir-function-optimization-policy *hir-function*)
        (+ (max (logand old 3) (logand new 3))
           (* 4 (min (logand 3 (ash old -2)) (logand 3 (ash new -2))))
           (* 16 (max (ash old -4) (ash new -4))))))))

(defun native-debug-level (body inherited)
  (native-optimization-level body 'debug inherited))

(defun native-safety-level (body inherited)
  (native-optimization-level body 'safety inherited))

(defun hir-new-value (kind producer)
  (declare (type symbol kind) (type simple-vector *hir-function*))
  (let ((value (make-hir-value-record (hir-function-value-count *hir-function*)
                 kind *hir-function* producer)))
    (incf (hir-function-value-count *hir-function*))
    (push value (hir-function-values *hir-function*)) value))

(defun hir-new-block (&optional parameter-kind)
  (declare (type symbol parameter-kind) (type simple-vector *hir-function*))
  (let ((block (make-hir-block-record (hir-function-block-count *hir-function*) nil nil nil nil
                 (when (and (boundp '*hir-dynamic*)
                            (eq (hir-value-owner *hir-dynamic*) *hir-function*)) *hir-dynamic*))))
    (incf (hir-function-block-count *hir-function*))
    (when parameter-kind
      (setf (hir-block-parameters block) (list (hir-new-value parameter-kind block))))
    (push block (hir-function-blocks *hir-function*)) block))

(defun hir-emit (opcode inputs kind &optional attributes (effect :pure))
  (declare (type symbol opcode kind effect) (type list inputs attributes)
           (type simple-vector *hir-block*))
  (when (hir-block-terminator *hir-block*) (error "HIR instruction after a terminator."))
  (let* ((instruction (make-hir-instruction-record opcode inputs nil attributes (or *hir-location* *hir-origin*) effect
                        *hir-safety-level*))
         (output (and kind (hir-new-value kind instruction))))
    (setf (hir-instruction-output instruction) output)
    (when (and *hir-inline-policy* output (eq opcode :call) (not (eq (hir-value-type (second inputs)) t)))
      (setf (hir-value-type output) (hir-function-result-type (hir-value-type (second inputs)))))
    (when (and (eq opcode :call) (cdr *hir-named-definition*))
      (let ((references (cdr *hir-named-definition*)) (reference (second inputs)))
        (when (eq (gethash reference references) :pending)
          (setf (gethash reference references) instruction))))
    (push instruction (hir-block-instructions *hir-block*)) output))

(defun hir-terminate (opcode inputs attributes)
  (declare (type symbol opcode) (type list inputs attributes)
           (type simple-vector *hir-block*))
  (when (hir-block-terminator *hir-block*) (error "Duplicate HIR terminator."))
  (setf (hir-block-terminator *hir-block*)
    (make-hir-instruction-record opcode inputs nil attributes (or *hir-location* *hir-origin*) :control *hir-safety-level*)))

(defun hir-single (value)
  (declare (type simple-vector value))
  (if (eq (hir-value-kind value) :multiple)
      (hir-emit :primary (list value) :single) value))

(defun hir-multiple (value)
  (declare (type simple-vector value))
  (if (eq (hir-value-kind value) :multiple) value
      (hir-emit :values (list value) :multiple)))

(defun hir-result-demand (live primary)
  ;; NIL retains the whole group. Neither reduced demand proves a count.
  (if live (when primary :primary) :discard))

(defun hir-forwarded-result (end)
  ;; The result forwarded by this edge, independent of any restoration,
  ;; token, entry or polling obligations on the way to its destination.
  (declare (type simple-vector end))
  (case (hir-instruction-opcode end)
    ((:jump :return) (first (hir-instruction-inputs end)))
    (:block-return (third (hir-instruction-inputs end)))))

(defun hir-nth-value (value index)
  (declare (type simple-vector value) (type (unsigned-byte 32) index))
  (if (eq (hir-value-kind value) :multiple)
      (let ((producer (hir-value-producer value)))
        (cond ((and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :values))
               (or (nth index (hir-instruction-inputs producer)) (hir-constant nil)))
              ((zerop index) (hir-single value))
              (t (hir-emit :value-ref (list value) :single (list index)))))
      (if (zerop index) value (hir-constant nil))))

(defun hir-file-constant-p (value)
  ;; A recipe key says nothing about the loaded value, even its truth.
  ;; Keep small literal trees (notably type specifiers and function names)
  ;; transparent only when every part survives externalization. Bound the
  ;; walk for cyclic or shared data. Vectors with fill pointers can change
  ;; dimensions and MAKE-LOAD-FORM can run arbitrary creation code.
  (let ((pending nil) (fuel 32))
    (loop
      (cond ((gethash value *hir-file-values*) (return nil))
            ((consp value)
             (when (minusp (decf fuel 2)) (return nil))
             (push (cdr value) pending) (push (car value) pending))
            ((simple-vector-p value)
             (when (minusp (decf fuel (length value))) (return nil))
             (loop for element across value do (push element pending)))
            ((not (or (symbolp value) (numberp value) (characterp value)
                      (simple-string-p value) (simple-bit-vector-p value))) (return nil)))
      (unless pending (return t))
      (setq value (pop pending)))))

(defun hir-literal-value-index (form)
  ;; Recognize only exact NTH-VALUE syntax. A macro can produce malformed
  ;; syntax here, and a quoted object can have arbitrary structure.
  (when (and (consp (cdr form)) (consp (cddr form)) (null (cdddr form)))
    (let ((index (second form)))
      (when (and (consp index) (eq (car index) 'quote)
                 (consp (cdr index)) (null (cddr index)))
        (setq index (second index)))
      ;; The generic packet path encodes the index as a signed i32 immediate.
      (and (typep index '(unsigned-byte 31))
           (not (and *hir-file-values* (gethash index *hir-file-values*))) index))))

(defun hir-constant (value)
  ;; Only the file frontend produces :FILE-LITERAL. Keep it out of the
  ;; public opcode grammar and analyses that inspect :CONSTANT.
  (hir-emit (if (and *hir-file-owner* (eq *hir-unit* *hir-file-owner*)
                     (not (hir-file-constant-p value))) :file-literal :constant)
            nil :single (list value)))

(defun hir-capture (identity kind)
  (declare (type simple-vector identity *hir-function*) (type symbol kind))
  (when (%hir-target-p identity) (setf (hir-target-captured-p identity) t))
  (unless (member identity (hir-function-captures *hir-function*))
    (setf (hir-function-captures *hir-function*)
      (append (hir-function-captures *hir-function*) (list identity))))
  (hir-emit :capture nil kind (list (position identity (hir-function-captures *hir-function*)) identity)))

(defun hir-cell-for-binding (binding)
  (declare (type simple-vector binding))
  (if (eq (hir-binding-owner binding) *hir-function*) (hir-binding-cell binding)
      (progn (setf (hir-binding-captured-p binding) t) (hir-capture binding :single))))

(defun hir-special-p (name declarations)
  (declare (type symbol name) (type list declarations))
  (or (member name declarations) (member name *hir-specials*)
      (multiple-value-bind (special native) (compiler-primitive 18 name) (and native special))))

(defun hir-code-name (name)
  ;; SETF names can originate in caller-owned source syntax. Snapshot them
  ;; when retained by lowering, before later macroexpansion callbacks.
  (if (consp name) (list 'setf (second name)) name))

(defun hir-declarations (body &optional documentation)
  (declare (type list body))
  (let ((specials nil) (types nil) (policy nil) (custom nil) (extent nil))
    (loop while body do
      (cond
        ((and documentation (stringp (first body)) (cdr body))
         (setq documentation nil) (pop body))
        ((and (consp (first body)) (eq (caar body) 'declare))
         (dolist (declaration (cdar body))
           (case (car declaration)
             (special (setq specials (append (cdr declaration) specials)))
             (type
              (let ((type (copy-hir-debug-type (second declaration))))
                (dolist (name (cddr declaration)) (push (cons name type) types))))
             ((inline notinline)
              (dolist (name (cdr declaration)) (push (cons (hir-code-name name) (car declaration)) policy)))
             (ftype
              (let ((type (copy-hir-debug-type (second declaration))))
                (dolist (name (cddr declaration))
                  (push (cons (list :ftype (hir-code-name name)) type) policy))))
             (dynamic-extent
              (dolist (name (cdr declaration))
                (push (if (consp name) (list 'function (hir-code-name (second name))) name) extent)))
             ((optimize ignore ignorable declaration miricl::%prepared-destructure))
             (otherwise
              ;; Proclaimed declaration names are not shorthand type names.
              ;; Share the runtime's metadata without consulting host types.
              (if (and (symbolp (car declaration))
                       (multiple-value-bind (key native)
                           (compiler-primitive 10 1 "%DECLARATION-NAME")
                         (and native key (get (car declaration) key))))
                  (push declaration custom)
                  (let ((type (copy-hir-debug-type (car declaration))))
                    (dolist (name (cdr declaration)) (push (cons name type) types)))))))
         (pop body))
        (t (return))))
    ;; Retain opaque free declarations until the actual body contour begins.
    ;; Analysis-only callers of this splitter never execute extension handlers.
    (values (if custom (cons (cons 'declare (nreverse custom)) (copy-list body)) body)
      specials (nreverse types) (nreverse policy) (nreverse extent))))

(defun hir-intersect-types (left right)
  (cond ((eq left t) right) ((eq right t) left) ((equal left right) left)
        (t (list 'and left right))))

(defun hir-type-environment (variables types)
  (declare (type list variables types))
  ;; Key facts by binding identity, not name: rebinding a variable must not
  ;; inherit a free declaration on an outer binding. Keep free declarations
  ;; lexical even when their binding is captured or subsequently assigned.
  (let ((environment *hir-types*))
    (when (and types miricl-debugger::*analysis*)
      (miricl-debugger::%analyze :types variables types *hir-types*))
    (dolist (entry types environment)
      (let* ((key (or (cdr (assoc (car entry) variables)) (car entry)))
             (previous (assoc key environment)))
        (push (cons key (hir-intersect-types (if previous (cdr previous) t) (cdr entry))) environment)))))

(defun hir-lexical-function-entry (name functions)
  (declare (type list functions))
  ;; Lexical environment spines are compiler-owned and extended by consing.
  ;; Keep only the most recently queried index for this lowering invocation.
  ;; Short environments and structural SETF names retain the ordinary lookup.
  (if (or (not (symbolp name)) (null (cdddr functions)))
      (assoc name functions :test #'equal)
      (progn
        (unless (and *hir-function-index* (eq functions (car *hir-function-index*)))
          (let ((index (make-hash-table :test 'eq)))
            (dolist (entry functions)
              ;; Keep the original association entry, preserving presence even
              ;; when its binding is NIL. ASSOC ignores NIL entries.
              (when (and entry (symbolp (car entry)) (not (gethash (car entry) index)))
                (setf (gethash (car entry) index) entry)))
            (setq *hir-function-index* (cons functions index))))
        (values (gethash name (cdr *hir-function-index*))))))

(defun hir-inline-environment (functions policy)
  (declare (type list functions policy))
  (let ((environment *hir-inline-policy*))
    (dolist (entry policy environment)
      (let* ((ftype (and (consp (car entry)) (eq (caar entry) :ftype)))
             (name (if ftype (second (car entry)) (car entry)))
             (binding (or (cdr (hir-lexical-function-entry name functions)) name))
             (key (if ftype (list :ftype binding) binding))
             (previous (and ftype (assoc key environment :test #'equal))))
        (push (cons key (if previous (hir-intersect-types (cdr previous) (cdr entry)) (cdr entry))) environment)))))

(defun hir-bound-type-environment (name variables types)
  (declare (type symbol name) (type list variables types))
  ;; Bound declarations follow the binding into later LET* and lambda-list
  ;; initializers. Free declarations still start at the body's boundary.
  (let ((environment *hir-types*))
    (dolist (entry types environment)
      (when (eq (car entry) name)
        (let* ((key (or (cdr (assoc name variables)) name))
               (previous (assoc key environment)))
          (push (cons key (hir-intersect-types (if previous (cdr previous) t) (cdr entry)))
                environment))))))

(defun hir-declared-argument-types (function variables types)
  "Retain bounded integer entry contracts on immutable argument values.
Use binding identities at the body boundary, excluding shadowed parameters
and outer free declarations. Arithmetic still needs its own overflow proof."
  (declare (type simple-vector function) (type list variables types))
  ;; The same frontend serves the compiler-free HIR interpreter. Entry
  ;; enrichment is optional there; keep the proof engine out of that image.
  (when (and (zerop *hir-safety-level*) (fboundp 'hir-integer-bounds))
    (dolist (binding (hir-function-bindings function))
      (let* ((entry (assoc binding types)) (cell (hir-binding-cell binding))
             (producer (and cell (hir-value-producer cell)))
             (initial (and producer (eq (hir-instruction-opcode producer) :cell-new)
                           (first (hir-instruction-inputs producer))))
             (argument (and initial (hir-value-producer initial))))
        (when (and entry (eq (hir-binding-owner binding) function)
                   (eq (cdr (assoc (hir-binding-name binding) variables)) binding)
                   (%hir-instruction-p argument) (eq (hir-instruction-opcode argument) :argument)
                   (nth-value 2 (hir-integer-bounds (cdr entry))))
          (compiler-statistic :inference/declared-argument)
          (setf (hir-value-type initial) (hir-intersect-types (hir-value-type initial) (cdr entry))))))))

(defun hir-function-result-type (type)
  (cond ((and (consp type) (eq (car type) 'function)) (if (cddr type) (third type) t))
        ((and (consp type) (eq (car type) 'and))
         (let ((result t))
           (dolist (part (cdr type) result)
             (setq result (hir-intersect-types result (hir-function-result-type part))))))
        (t t)))

(defun hir-inline-size (forms limit)
  (declare (type fixnum limit))
  ;; Bound original syntax, including declarations and dead arms. Declaration
  ;; data (such as a SETF function name) is never an executable call. The
  ;; ordinary declaration splitter still determines the callee's environment.
  (let ((size 0) (plain (null *hir-macro-context*)) (prefix t) (documentation t))
    (declare (type fixnum size))
    (loop for tail on forms for form = (car tail) do
      (let* ((data (and prefix
                        (cond ((and documentation (stringp form) (cdr tail))
                               (setq documentation nil) t)
                              ((and (consp form) (eq (car form) 'declare)) t))))
             (work (list form)))
        (unless data (setq prefix nil))
        (loop while work for next = (pop work) do
          (incf size) (incf *hir-inline-work*)
          (when (or (> size limit) (> *hir-inline-work* (hir-inline-limit :work)))
            (return-from hir-inline-size nil))
          (when (consp next)
            (let ((operator (car next)))
              (unless (or data (member operator '(quote if progn the values))
                          (and (eq operator 'block) (consp (cdr next)) (symbolp (second next)))
                          (and (symbolp operator) (<= (length (symbol-name operator)) 64)
                               (not (special-operator-p operator))
                               (or (not (macro-function operator))
                                   (eql (compiler-primitive 8 next) 1))))
                (setq plain nil))
              (when (or data (not (eq operator 'quote)))
                (loop for rest = next then (cdr rest) while (consp rest) do
                  ;; Charge allocation/traversal before queuing a wide form.
                  (when (or (> (incf size) limit)
                            (> (incf *hir-inline-work*) (hir-inline-limit :work)))
                    (return-from hir-inline-size nil))
                  (push (car rest) work)
                  finally (when (and rest (not data)) (setq plain nil)))))))))
    (values size plain)))

(defun hir-inline-cost (form constants depth &optional forwarding-info specials)
  ;; Approximate emitted bytes, not source nodes. Reserve space at each call
  ;; for import/helper/literal indices and adapters; assume its out-of-line
  ;; body remains. No speculative emission, expansion, or user computation.
  (declare (type fixnum depth))
  (when (or (zerop depth) (> (incf *hir-inline-work*) (hir-inline-limit :work)))
    (throw 'hir-inline-cost :analysis-budget))
  (when (and (consp form)
             (not (or (member (car form) '(quote if progn the values))
                      (and (symbolp (car form)) (not (special-operator-p (car form)))
                           (or (not (macro-function (car form)))
                               (eql (compiler-primitive 8 form) 1))))))
    (throw 'hir-inline-cost :unsupported-syntax))
  (cond
    ((atom form)
     (cond ((assoc form constants) 3)
           ((and (symbolp form) form (not (eq form t)) (not (keywordp form))) 6)
           ((or (null form) (eq form t) (and (integerp form) (<= -64 form 63))) 3)
           ((or (and (symbolp form) (<= (length (symbol-name form)) 64))
                (and (stringp form) (<= (length form) 64)))
            (+ 12 (if (stringp form) (length form) 0)))
           ((or (characterp form) (and (integerp form) (<= (- (ash 1 28)) form (ash 1 28)))) 8)
           (t (throw 'hir-inline-cost :unsupported-syntax))))
    ((eq (car form) 'quote)
     ;; A literal pool entry may survive even when its code is shared. Do not
     ;; count its arbitrary object graph as executable syntax or assume free
     ;; serialization. Repeated literals receive this charge at every site.
     (let ((literal (second form)))
       (cond ((member literal '(nil t)) 3)
             ((and (symbolp literal) (<= (length (symbol-name literal)) 64)) 16)
             ((and (stringp literal) (<= (length literal) 64)) (+ 16 (length literal)))
             ((or (characterp literal)
                  (and (integerp literal) (<= (- (ash 1 28)) literal (ash 1 28)))) 8)
             (t (throw 'hir-inline-cost :unsupported-syntax)))))
    ((eq (car form) 'if)
     (let* ((test (second form))
            (fact (cond ((and (symbolp test) (assoc test constants)))
                        ((and (consp test) (eq (car test) 'quote)) (cons nil (second test)))
                        ((or (null test) (eq test t) (keywordp test) (numberp test)
                             (characterp test) (stringp test)) (cons nil test)))))
       (if (and fact (or (not *hir-file-values*) (hir-file-constant-p (cdr fact))))
           (hir-inline-cost (if (cdr fact) (third form) (fourth form)) constants (1- depth))
           (+ 8 (hir-inline-cost test constants (1- depth))
              (hir-inline-cost (third form) constants (1- depth))
              (hir-inline-cost (fourth form) constants (1- depth))))))
    ((eq (car form) 'the)
     (+ 8 (hir-inline-cost (third form) constants (1- depth))))
    (t
     (let* ((operator (car form))
            ;; An ordinary FUNCALL takes its operator from the first operand.
            ;; There is no global function lookup or argument slot for it.
            (designator (and forwarding-info (eq operator 'funcall) (cdr form)
                             (not (hir-lexical-function-entry operator (hir-local-functions forwarding-info)))))
            (cost (if designator 12 (case operator (progn 0) (values 3) (otherwise 18)))))
       (dolist (child (cdr form) cost)
         (let ((local (and forwarding-info (symbolp child)
                           (or (member child (second (hir-local-definition forwarding-info)))
                               (let ((binding (cdr (assoc child (hir-local-variables forwarding-info)))))
                                 (and binding (eq (hir-binding-owner binding) *hir-function*)
                                      (not (hir-binding-assigned-p binding))
                                      (not (hir-binding-special-p binding)))))
                           (not (hir-special-p child specials)))))
           ;; Forwarding an existing lexical value costs a local load. This is
           ;; a size estimate only; the operand has no known constant value.
           (incf cost (+ (if (or designator (eq operator 'progn)) 0 2)
                         (if local 3 (hir-inline-cost child constants (1- depth)))))
           (setq designator nil)))))))

(defun hir-inline-limit (kind)
  ;; Growth is an emitted-cost estimate. Syntax and analysis effort have their
  ;; own caps; COMPILATION-SPEED never changes the caller's growth policy.
  (let* ((policy (or *hir-inline-growth-policy* *hir-size-policy*))
         (space (logand 3 (ash policy -2))) (speed (logand policy 3)))
    (case kind
      (:work (ash 1024 (* 2 (- 3 (ash *hir-size-policy* -4)))))
      (:priority (- speed space))
      (:speed-site (+ 48 (* 40 (max 0 (- speed space)))))
      (:speed-growth (ash 384 (* 2 (max 0 (- speed space)))))
      (:growth (cond ((> space speed) 128) ((= space speed) 192) (t 384)))
      (otherwise
       (cond ((> space speed) (if kind (- 224 (* 32 space)) (- 28 (* 4 space))))
             ((= space speed) (if kind 160 24))
             (t (if kind 192 (+ 24 (* 8 (- speed space))))))))))

(defun hir-inline-forwarding-call (forms)
  ;; Reject ordinary non-forwarding definitions before scanning their trees
  ;; or parsing declarations at each call site. Look through the small
  ;; declaration prefix and explicit block of a prepared definition.
  (let ((documentation t))
    (loop repeat 16 while forms for form = (pop forms) do
      (cond ((and documentation (stringp form) forms) (setq documentation nil))
            ((and (consp form) (eq (car form) 'declare)))
            (t
             (when forms (return nil))
             (when (and (consp form) (eq (car form) 'block)
                        (consp (cdr form)) (consp (cddr form)) (null (cdddr form)))
               (setq form (third form)))
             (return
               (and (consp form) (symbolp (car form)) (not (special-operator-p (car form)))
                    (let ((operands (cdr form)))
                      ;; The call form itself has yet to reach source validation.
                      (loop repeat 16 while (and (consp operands) (atom (car operands)))
                            do (pop operands))
                      (and (null operands) form)))))))))

(defun hir-inline-candidate (name arguments functions)
  (declare (type list arguments functions))
  ;; Return a binding to expand, or an observed decline reason for a call
  ;; that reaches the argument continuation.
  ;; Local declarations use binding records even when names are shadowed.
  (when (and (>= *hir-debug-level* 2) (not *compilation-statistics*))
    (return-from hir-inline-candidate nil))
  (let* ((binding (cdr (hir-lexical-function-entry name functions)))
         (info (and binding (hir-binding-local binding)))
         (definition (and info (hir-local-definition info))))
    (when definition
      (let* ((parameters (second definition))
             (policy (cdr (assoc binding *hir-inline-policy*)))
             (automatic (or (eq *hir-inline-small-functions* t)
                            (member binding *hir-inline-file-bindings*)))
             (local-inline (and (null policy) (not automatic)
                                (eq *hir-inline-small-functions* :automatic)))
             (speed-inline (and local-inline (plusp (hir-inline-limit :priority))))
             (rest-position nil) (forwarder nil)
             (reason
               (block decline
                 (when (or (>= *hir-debug-level* 2) (>= (hir-local-debug-level info) 2))
                   (return-from decline :debug-policy))
                 (when (eq policy 'notinline) (return-from decline :notinline))
                 (unless (or (eq policy 'inline) automatic local-inline)
                   (return-from decline :disabled-policy))
                 (setq forwarder (hir-inline-forwarding-call (cddr definition)))
                 (when (and local-inline (not speed-inline) (not forwarder))
                   (return-from decline :disabled-policy))
                 (when (or (nthcdr 24 *hir-inlining*) (nthcdr 24 *hir-source-path*))
                   (return-from decline :expansion-depth))
                 (when (member binding *hir-inlining*) (return-from decline :recursive-expansion))
                 ;; The FLET/LABELS source boundary validated the ordinary
                 ;; lambda list. Expand only required parameters and a final
                 ;; rest binding, when the actual count satisfies that shape.
                 (unless (and (null (nthcdr 16 parameters)) (null (nthcdr 16 arguments))
                              (progn (setq rest-position (position '&rest parameters))
                                     (if rest-position
                                         (and (= (+ rest-position 2) (length parameters))
                                              (>= (length arguments) rest-position))
                                         (= (length arguments) (length parameters))))
                              (every (lambda (parameter)
                                       (or (eq parameter '&rest) (not (member parameter lambda-list-keywords))))
                                parameters))
                   (return-from decline :unsupported-signature))
                 (let ((*hir-macro-context* (hir-local-macro-context info)))
                   (when *hir-macro-context* (return-from decline :unsupported-syntax))
                   (multiple-value-bind (size plain)
                       (hir-inline-size (cddr definition) (if (eq policy 'inline) 2048 512))
                     (unless size (return-from decline :analysis-budget))
                     (unless plain (return-from decline :unsupported-syntax)))
                   ;; Shared definition conses and recursive lowering must not look like
                   ;; a structural source cycle to HIR-FORM. Scan only capped syntax.
                   (when (loop for form in (cddr definition) thereis
                           (member form *hir-source-path* :test #'eq))
                     (return-from decline :recursive-expansion))
                   (multiple-value-bind (body specials) (hir-declarations (cddr definition) t)
                     ;; Opaque declarations can change the macro environment
                     ;; when the callee body is lowered. Its residual code is
                     ;; unknown until the declaration handler has run.
                     (when (and (consp (car body)) (eq (caar body) 'declare))
                       (return-from decline :unsupported-syntax))
                     ;; The syntactic scan excludes transfers from the named
                     ;; block. Estimate its fallthrough body, but lower the
                     ;; original explicit block in HIR-INLINE-BODY.
                     (when (and (null (cdr body)) (consp (car body)) (eq (caar body) 'block))
                       (setq body (cddar body)))
                     (let ((constants nil) (binding-cost 0))
                       (loop for parameter in parameters for actual in arguments
                             until (eq parameter '&rest) do
                         (if (hir-special-p parameter specials)
                             ;; Binding and restoration remain observable even when
                             ;; the parameter's result is unused or constant.
                             (incf binding-cost 24)
                             (cond ((and (consp actual) (eq (car actual) 'quote))
                                    (push (cons parameter (second actual)) constants))
                                   ((or (null actual) (eq actual t) (keywordp actual) (numberp actual)
                                        (characterp actual) (stringp actual))
                                    (push (cons parameter actual) constants)))))
                       (when rest-position
                         (let ((name (nth (1+ rest-position) parameters))
                               (count (- (length arguments) rest-position)))
                           (cond ((hir-special-p name specials) (incf binding-cost 24))
                                 ((zerop count) (push (cons name nil) constants)))
                           ;; Each remaining value needs a cons, even when
                           ;; constant. Do not count the rest list as a literal.
                           (incf binding-cost (* 6 count))))
                       (let ((cost (catch 'hir-inline-cost
                                     (if forwarder (hir-inline-cost forwarder constants 24 info specials)
                                         (hir-inline-cost (cons 'progn body) constants 24)))))
                         (when (keywordp cost) (return-from decline cost))
                         ;; Only the removed call and argument/result transfer get
                         ;; credit. The callee, helpers and adapters may remain.
                         ;; A forwarding body substitutes one call for another.
                         ;; Credit their common dispatch and result traffic;
                         ;; charge the residual operand loads and rest spine.
                         (let ((growth (max 0 (- (+ cost 8 binding-cost
                                                  (* 2 (if rest-position (1+ rest-position) (length parameters))))
                                                (+ (if forwarder 26 12) (* 2 (length arguments)))))))
                           (when (> growth (hir-inline-limit
                                             (if speed-inline :speed-site (eq policy 'inline))))
                             (return-from decline :site-growth-budget))
                           (when (> (+ growth *hir-inline-budget*)
                                    (hir-inline-limit (if speed-inline :speed-growth :growth)))
                             (return-from decline :function-growth-budget))
                           (incf *hir-inline-budget* growth)
                           (return-from hir-inline-candidate binding)))))))))
        (when *compilation-statistics* reason)))))

(defun hir-inline-prepared-body-p (forms variables)
  ;; A fully resolved expression cannot acquire a nonlocal transfer during
  ;; lowering. Inspect executable syntax only, and exclude free symbol
  ;; references which could still expand as symbol macros.
  (let ((work forms) (fuel 512))
    (loop while work for form = (pop work) do
      (when (minusp (decf fuel)) (return-from hir-inline-prepared-body-p nil))
      (cond ((consp form)
             (let ((arguments
                     (cond ((eql (compiler-primitive 8 form) 1) (cdr form))
                           ((eq (car form) 'quote) nil)
                           ((eq (car form) 'the) (list (third form)))
                           ((member (car form) '(if progn values)) (cdr form))
                           (t (return-from hir-inline-prepared-body-p nil)))))
               (dolist (argument arguments)
                 (when (minusp (decf fuel)) (return-from hir-inline-prepared-body-p nil))
                 (push argument work))))
            ((and (symbolp form) form (not (eq form t)) (not (keywordp form))
                  (not (assoc form variables)))
             (return-from hir-inline-prepared-body-p nil))))
    t))

(defun hir-inline-body (binding arguments destination)
  (declare (type simple-vector binding) (type list arguments)
           (type fixnum *hir-inline-budget*))
  ;; Arguments have already been evaluated in the caller. Lower the body in
  ;; its definition's lexical environment so caller shadowing cannot capture
  ;; free variables, functions, blocks, or declaration facts.
  (let* ((automatic (and (eq *hir-inline-small-functions* :automatic)
                         (not (member binding *hir-inline-file-bindings*))
                         (not (eq (cdr (assoc binding *hir-inline-policy*)) 'inline))))
         (info (hir-binding-local binding)) (definition (hir-local-definition info))
         (*hir-inline-growth-policy* (or *hir-inline-growth-policy* *hir-size-policy*))
         (variables (hir-local-variables info)) (functions (hir-local-functions info))
         (targets (hir-local-targets info)) (*hir-types* (hir-local-types info))
         (*hir-inline-policy* (hir-local-policy info))
         (*hir-macro-context* (hir-local-macro-context info))
         (*hir-debug-level* (hir-local-debug-level info))
         (*hir-safety-level* (hir-local-safety-level info))
         (*hir-size-policy* (native-size-policy (compiler-declaration-body (cddr definition))
                             (hir-local-size-policy info)))
         (*hir-inlining* (cons binding *hir-inlining*))
         (*hir-dynamic* *hir-dynamic*) (entry *hir-dynamic*))
    (when (and *compilation-statistics* (hir-inline-forwarding-call (cddr definition)))
      (compiler-statistic :optimization/lexical-forwarder-inline
        (if (member '&rest (second definition)) :rest :fixed)))
    ;; Preserve the call's entry observation after argument evaluation and
    ;; before establishing callee bindings. INLINE and growth policy govern
    ;; expansion, independently of the scheduler's pending work.
    (hir-emit :poll nil nil nil :control)
    (multiple-value-bind (body specials types policy) (hir-declarations (cddr definition) t)
      (loop for parameters on (second definition) for name = (car parameters) do
        (when (eq name '&rest)
          (setq variables (hir-bind-value (second parameters)
                            (if arguments (hir-emit :list arguments :single nil :allocation)
                                (hir-constant nil))
                            variables specials))
          (return))
        (setq variables (hir-bind-value name (pop arguments) variables specials)))
      (setq *hir-macro-context* (hir-body-declaration-base body variables functions))
      (setq variables (hir-shadow-specials variables specials))
      (let* ((*hir-types* (hir-type-environment variables types))
             (*hir-inline-policy* (hir-inline-environment functions policy))
             (name (first definition))
             (fallthrough (if (and (null (cdr body)) (consp (car body)) (eq (caar body) 'block))
                              (cddar body) body))
             (value (if (and automatic (not *hir-macro-context*)
                             (hir-inline-prepared-body-p fallthrough variables))
                        ;; Preserve the primary or multiple result in its
                        ;; original SSA value for the caller's numeric uses.
                        (hir-body fallthrough variables functions targets
                          (unless (and (consp destination) (not (eq entry *hir-dynamic*))) destination))
                        (hir-block-form (list* 'block (if (consp name) (second name) name) body)
                          variables functions targets))))
        (when (and (not (eq entry *hir-dynamic*)) (not (hir-block-terminator *hir-block*)))
          (hir-emit :environment-restore (list entry) nil nil :control))
        value))))

(defun hir-shadow-specials (variables specials)
  (declare (type list variables specials))
  (dolist (name specials variables)
    (push (cons name (make-hir-binding-record name *hir-function* nil t)) variables)))

(defun hir-bind-value (name value environment specials)
  (declare (type simple-vector value) (type list environment specials))
  (when (or (not (symbolp name)) (member name '(nil t)) (keywordp name))
    (error "Invalid HIR binding name ~S." name))
  (let* ((special (hir-special-p name specials))
         (binding (make-hir-binding-record name *hir-function* nil special)))
    (if special
        (setq *hir-dynamic* (hir-emit :dynamic-bind (list *hir-dynamic* value) :dynamic
                             (list name) :allocation))
        (setf (hir-binding-cell binding) (hir-emit :cell-new (list value) :single (list binding) :allocation)))
    (push binding (hir-function-bindings *hir-function*))
    (acons name binding environment)))

(defun hir-read-variable (name environment)
  (declare (type symbol name) (type list environment))
  ;; The target type library supplies the same bounds on the host and in Wasm.
  ;; The compiler-free frontend has no target type library.
  (when (and (or (eq name 'most-positive-fixnum) (eq name 'most-negative-fixnum))
             (not (assoc name environment))
             (fboundp 'hir-integer-bounds))
    (multiple-value-bind (low high) (hir-integer-bounds 'fixnum)
      (return-from hir-read-variable
        (hir-constant (if (eq name 'most-positive-fixnum) high low)))))
  (let* ((binding (cdr (assoc name environment)))
         (value (if (and binding (not (hir-binding-special-p binding)))
                    (hir-emit :cell-read (list (hir-cell-for-binding binding)) :single nil :read)
                    (hir-emit :global-read (list *hir-dynamic*) :single (list name) :read)))
         (type (assoc (or binding name) *hir-types*)))
    (when miricl-debugger::*analysis*
      (miricl-debugger::%analyze :read name binding environment type))
    (when type
      (setf (hir-value-type value) (cdr type))
      (when (and (plusp *hir-safety-level*)
                 (eq (hir-instruction-opcode (hir-value-producer value)) :cell-read)
                 (or (eq (cdr type) 'fixnum)
                     (and (fboundp 'hir-type-proves-p)
                          (hir-type-proves-p (cdr type) 'fixnum))))
        (setf (hir-value-declaration value) 'fixnum)))
    value))

(defun hir-write-variable (name value environment)
  (declare (type symbol name) (type simple-vector value) (type list environment))
  (let* ((binding (cdr (assoc name environment)))
         (type (and *hir-debug-write-types* (assoc (or binding name) *hir-types*))))
    ;; Check before the cell write, including writes in escaping frame closures.
    (when (and type (not (eq (cdr type) t)))
      (setq value (hir-single
                    (hir-emit :call (list *hir-dynamic* (hir-function-reference 'hir-debug-check-write nil)
                                         value (hir-constant (cdr type))) :multiple nil :call)))
      (when (and (eq (car *hir-file-write-checks*) *hir-unit*)
                 (zerop *hir-safety-level*) (zerop *hir-debug-level*) (null *hir-inlining*)
                 binding (eq (hir-binding-owner binding) *hir-function*)
                 (not (hir-binding-special-p binding)))
        (let ((checks (or (cdr *hir-file-write-checks*)
                          (setf (cdr *hir-file-write-checks*) (make-hash-table :test 'eq)))))
          (push (cons binding value) (gethash *hir-function* checks)))))
    (when (or (member name '(nil t)) (keywordp name)) (error "Assignment to constant ~S." name))
    (if (and binding (not (hir-binding-special-p binding)))
        (progn (setf (hir-binding-assigned-p binding) t)
          (hir-emit :cell-write (list (hir-cell-for-binding binding) value) :single nil :write))
        (hir-emit :global-write (list *hir-dynamic* value) :single (list name) :write))))

(defun hir-body-declaration-base (forms variables functions)
  ;; Preserve the incoming contour before free SPECIAL declarations add names.
  ;; Existing deferred tasks already retain this complete macro context.
  (if (and (consp (car forms)) (eq (caar forms) 'declare))
      (list (hir-macro-environment variables functions) variables functions
        (fourth *hir-macro-context*) t)
      *hir-macro-context*))

(defun hir-body-macro-context (specifiers variables functions)
  (let* ((captured (fifth *hir-macro-context*))
         (environment (if captured (first *hir-macro-context*)
                          (hir-macro-environment variables functions)))
         (augmented (compiler-primitive 55 specifiers environment)))
    (if augmented
        (list augmented (if captured (second *hir-macro-context*) variables)
          (if captured (third *hir-macro-context*) functions) (fourth *hir-macro-context*))
        *hir-macro-context*)))

(defun hir-body (forms variables functions targets &optional destination)
  (declare (type list forms variables functions targets))
  (let ((*hir-macro-context* (if (and (consp (car forms)) (eq (caar forms) 'declare))
                                (hir-body-macro-context (cdr (pop forms)) variables functions)
                                *hir-macro-context*)))
    ;; An escape already unwinds to the enclosing arm boundary. A completed
    ;; test may also end the current block, but resumes its consumer normally.
    (if forms
        (loop for cell on forms
              for value = (hir-form (car cell) variables functions targets
                            (if (cdr cell) :discard destination) cell)
              finally (return value))
        (unless (eq destination :discard) (hir-constant nil)))))

(defun hir-reference-policy (name &optional (local (cdr (assoc name *hir-inline-policy* :test #'equal))))
  ;; Save a source prohibition in portable HIR. When lowering an existing
  ;; reference its saved directive overrides a later proclamation.
  (or local
      (and (boundp 'miricl::%global-inline-policy) miricl::%global-inline-policy
           (eq (gethash name miricl::%global-inline-policy) 'notinline)
           'notinline)))

(defun hir-function-reference (name functions)
  (declare (type list functions))
  (setq name (hir-code-name name))
  (let ((binding (cdr (hir-lexical-function-entry name functions))))
    (when (and binding (hir-binding-local binding))
      (setf (hir-local-used-p (hir-binding-local binding)) t))
    (let ((value (if binding (hir-emit :cell-read (list (hir-cell-for-binding binding)) :single nil :read)
                     (hir-emit :function-reference nil :single
                       (let ((policy (hir-reference-policy name)))
                         (if (member policy '(inline notinline)) (list name policy) (list name))) :read)))
          (type (and *hir-inline-policy* (assoc (list :ftype (or binding name)) *hir-inline-policy* :test #'equal))))
      (when (and miricl-debugger::*analysis* (not binding) (not type))
        (miricl-debugger::%analyze :function name functions))
      (when type (setf (hir-value-type value) (cdr type)))
      value)))

(defun hir-direct-function-reference (name functions)
  (let ((value (hir-function-reference name functions)))
    (when (and *hir-named-definition* (eq *hir-unit* *hir-named-unit*) (null *hir-inlining*))
      ;; A lexical body owns its exact LABELS binding.
      (let* ((producer (hir-value-producer value)) (owner (car *hir-named-definition*))
             (opcode (hir-instruction-opcode producer)))
        (when (if (hir-function-parent *hir-function*)
                  (and (eq :cell-read opcode)
                       (eq owner (hir-lexical-identity (first (hir-instruction-inputs producer))))
                       (not (eq (cdr (assoc owner *hir-inline-policy*)) 'notinline)))
                  (and (eq name owner) (eq :function-reference opcode)
                       (not (eq (second (hir-instruction-attributes producer)) 'notinline))))
          (let ((refs (or (cdr *hir-named-definition*)
                          (setf (cdr *hir-named-definition*) (make-hash-table :test 'eq)))))
            ;; HIR-EMIT binds this reference to the completed call.
            (setf (gethash value refs) :pending)))))
    value))

(defun hir-close (lambda variables functions targets &optional implicit-block)
  (declare (type list lambda variables functions targets implicit-block))
  (let* ((child (hir-lambda lambda *hir-function* variables functions targets nil implicit-block))
         (captures (mapcar (lambda (capture)
                    ;; Bootstrap records already have their checked vector
                    ;; layouts before source replay installs their DEFTYPEs.
                    ;; Captures are precisely lexical cells or control tokens.
                    (cond
                      ((%hir-binding-p capture) (hir-cell-for-binding capture))
                      ((%hir-target-p capture)
                       (if (eq (hir-target-owner capture) *hir-function*)
                           (hir-target-token capture) (hir-capture capture :dynamic)))
                      (t (compiler-input-fail "closure capture" capture
                           "expected a lexical binding or control target"))))
                   (hir-function-captures child))))
    (hir-emit :closure captures :single (list child) :allocation)))

(defun hir-join (destination)
  ;; A test lends its two forward labels directly to all normal exits.
  ;; A discarded result needs a successor but no block argument.
  (if (consp destination) destination (list (hir-new-block (unless destination :multiple)))))

(defun hir-end-arm (join value)
  (unless (hir-block-terminator *hir-block*)
    (if (cdr join)
        (hir-terminate :branch (list (hir-single value)) join)
        (hir-terminate :jump (when (hir-block-parameters (car join)) (list (hir-multiple value))) join))))

(defun hir-finish-join (join)
  (unless (cdr join)
    (setq *hir-block* (first join))
    (first (hir-block-parameters *hir-block*))))

(defun hir-test-blocks (test value)
  ;; Complete every branch before exposing the graph. The labels follow
  ;; the entire test so no arm acquires a spurious backedge.
  (hir-end-arm test value)
  (values (setf (first test) (hir-new-block)) (setf (second test) (hir-new-block))))

(defun hir-small-membership (item elements &optional destination)
  (declare (type simple-vector item) (type list elements))
  ;; The literal tails are shared with the original quoted list. MEMBER must
  ;; return the first matching tail, not a newly allocated list or a boolean.
  (let ((join (hir-join destination)) (eql (and elements (hir-function-reference 'eql nil))))
    (loop for tail on elements do
      (let* ((key (hir-constant (car tail)))
             (test (hir-single (hir-emit :call (list *hir-dynamic* eql item key) :multiple nil :call)))
             (yes (hir-new-block)) (no (hir-new-block)))
        (hir-terminate :branch (list test) (list yes no))
        (setq *hir-block* yes)
        (hir-end-arm join (unless (eq destination :discard) (hir-constant tail)))
        (setq *hir-block* no)))
    (hir-end-arm join (unless (eq destination :discard) (hir-constant nil)))
    (hir-finish-join join)))

(defun hir-membership-branches (item elements)
  (declare (type simple-vector item) (type list elements))
  ;; A truth-only consumer needs no matching list tail or value-producing
  ;; joins. Keep first-match order and one EQL lookup for this key group.
  (let ((eql (and elements (hir-function-reference 'eql nil))) (branches nil))
    (dolist (element elements)
      (let ((test (hir-single (hir-emit :call
                    (list *hir-dynamic* eql item (hir-constant element)) :multiple nil :call)))
            (next (hir-new-block)))
        ;; Allocate the shared true block after the test chain, so its edges
        ;; stay forward. Complete these private edges before exposing the HIR.
        (push (hir-terminate :branch (list test) (list nil next)) branches)
        (setq *hir-block* next)))
    (let ((yes (hir-new-block)))
      (dolist (branch branches) (setf (first (hir-instruction-attributes branch)) yes))
      (values yes *hir-block*))))

(defun hir-call-arguments (function arguments variables functions targets)
  (declare (type simple-vector function) (type list arguments variables functions targets))
  (let ((values nil))
    (loop for cell on arguments do
      (push (hir-single (hir-form (car cell) variables functions targets nil cell)) values))
    (hir-emit :call (list* *hir-dynamic* function (nreverse values)) :multiple nil :call)))

(defun hir-literal-apply-form (form functions)
  ;; A literal lambda cannot observe its function object here. Inline its
  ;; parameter bindings after checking the final APPLY argument. A sole &REST
  ;; parameter may share that list (CLHS APPLY). Bound required-parameter growth
  ;; and leave optional/keyword and mixed required/rest lists alone.
  (when (and (= (length form) 3) (not (hir-lexical-function-entry 'apply functions)))
    ;; This expansion runs before the designator's own lowering task.
    ;; Validate its wrapper, parameter list and body before scanning them.
    (let* ((designator (second form))
           (lambda-form (if (and (consp designator) (eq (car designator) 'function))
                            (second (compiler-source-form designator)) designator))
           (parameters (when (and (consp lambda-form) (eq (car lambda-form) 'lambda))
                         (second (compiler-source-form lambda-form))))
           (rest-name (and (consp parameters) (eq (car parameters) '&rest)
                           (= (length parameters) 2) (second parameters)))
           (names (if rest-name (list rest-name) parameters)))
      (when (and (consp lambda-form) (eq (car lambda-form) 'lambda)
                 (listp names) (<= (length names) 4)
                 (every (lambda (name) (and (symbolp name) name (not (eq name t))
                                           (not (keywordp name)) (not (member name lambda-list-keywords))))
                        names)
                 (= (length (remove-duplicates names)) (length names)))
        (let ((arguments (gensym)) (body (compiler-declaration-body (cddr lambda-form)))
              (bindings nil) (index 0))
          (if rest-name (push (list rest-name arguments) bindings)
              (dolist (name names)
                (push (list name (list 'miricl::%%checked-argument arguments index)) bindings)
                (incf index)))
          (list 'let (list (list arguments (third form)))
            (if rest-name (list 'miricl::%%check-apply-list arguments)
                (list 'miricl::%%check-apply-arguments arguments (length names)))
            (cons 'let (cons (nreverse bindings) body))))))))

(defun hir-case-form (form variables functions targets destination)
  (let ((key (hir-single (hir-form (second form) variables functions targets)))
        (join (hir-join destination)) (default nil) (expected nil)
        (typed (member (car form) '(typecase etypecase))))
    (loop for clauses on (cddr form) for clause = (car clauses) do
      (unless (consp clause) (error "Malformed CASE clause ~S." clause))
      (let* ((head (car clause))
             (otherwise (and (member (car form) '(case typecase)) (member head '(t otherwise))))
             (keys (if (and (not typed) (listp head)) head (list head))) (next nil))
        (when default
          (if typed (return) (error "CASE default must be last.")))
        (unless otherwise
          (dolist (item keys) (push item expected))
          (multiple-value-bind (yes no)
              (if typed
                  (let ((test (hir-single (hir-emit :call
                                (list *hir-dynamic* (hir-function-reference 'typep nil)
                                      key (hir-constant head)) :multiple nil :call)))
                        (yes (hir-new-block)) (no (hir-new-block)))
                    (hir-terminate :branch (list test) (list yes no))
                    (values yes no))
                  (hir-membership-branches key keys))
            (setq *hir-block* yes next no)))
        (hir-end-arm join (catch 'hir-path-ended (hir-body (cdr clause) variables functions targets destination)))
        (if next (setq *hir-block* next) (setq default t))))
    (unless default
      (if (member (car form) '(ecase etypecase))
          (progn
            (hir-emit :call
              (list *hir-dynamic* (hir-function-reference 'error nil) (hir-constant 'type-error)
                (hir-constant :datum) key (hir-constant :expected-type)
                (hir-constant (cons (if typed 'or 'member) (nreverse expected)))) :multiple nil :call)
            (hir-terminate :unreachable nil nil))
          (hir-end-arm join (unless (eq destination :discard) (hir-constant nil)))))
    (hir-finish-join join)))

(defun hir-visible-macros (variables functions)
  ;; A new lexical binding shadows macros from an enclosing scope. Compare
  ;; binding identities, since a macro can itself shadow an older lexical name.
  (let ((seen-variables nil) (seen-functions nil) (result nil))
    (dolist (entry (fourth *hir-macro-context*) (nreverse result))
      (let* ((symbol-macro (= (first entry) 9)) (name (second entry))
             (seen (if symbol-macro seen-variables seen-functions)))
        (unless (member name seen)
          (if symbol-macro (push name seen-variables) (push name seen-functions))
          (when (eq (cdr (assoc name (if symbol-macro variables functions) :test #'equal)) (fourth entry))
            (push entry result)))))))

(defun hir-macro-environment (variables functions)
  (let ((environment (first *hir-macro-context*)))
    (dolist (entry (reverse variables))
      (unless (and *hir-macro-context*
                   (eq (cdr entry) (cdr (assoc (car entry) (second *hir-macro-context*)))))
        (setq environment (compiler-primitive (if (hir-binding-special-p (cdr entry)) 11 3)
                            environment (car entry)))))
    (dolist (entry (reverse functions))
      (unless (and *hir-macro-context*
                   (eq (cdr entry) (cdr (assoc (car entry) (third *hir-macro-context*) :test #'equal))))
        (setq environment (compiler-primitive 4 environment (car entry) nil))))
    environment))

(defun hir-import-macro-context (environment variables functions)
  ;; A file block can contain forms prepared in distinct top-level lexical
  ;; environments. Retain their actual expanders while sharing the block's
  ;; lexical function bindings and the ordinary checked environment boundary.
  (when environment
    (let* ((packet (compiler-primitive 48 environment))
           (scope (svref packet 0)) (macros nil))
      (loop for i from 0 below (length scope) by 4 do
        (let* ((kind (svref scope i)) (name (svref scope (+ i 2))))
          (when (member kind '(9 10))
            (push (list kind name (svref scope (+ i 3))
                        (cdr (assoc name (if (= kind 9) variables functions) :test #'equal))) macros))))
      (list environment variables functions (nreverse macros)))))

(defun hir-local-macros-form (form variables functions targets destination)
  ;; Preserve the actual expander and its definition environment. Expanding
  ;; the whole body in the source compiler loses lexical debugger metadata.
  (let* ((environment (hir-macro-environment variables functions))
         (local environment) (entries (fourth *hir-macro-context*)))
    (compiler-list-length (second form) "local macro bindings")
    (dolist (definition (second form))
      (let ((size (compiler-list-length definition "local macro definition")))
        (unless (if (eq (car form) 'symbol-macrolet) (= size 2) (>= size 2))
          (compiler-input-fail "local macro definition" definition "invalid definition length")))
      (unless (symbolp (first definition))
        (compiler-input-fail "local macro name" (first definition) "expected a symbol"))
      (let* ((name (first definition)) (symbol-macro (eq (car form) 'symbol-macrolet))
             (value (if symbol-macro (second definition)
                        (compiler-primitive 7 environment
                          (apply #'miricl::%macro-lambda name (second definition) (cddr definition))))))
        (setq local (compiler-primitive (if symbol-macro 6 5) local name value))
        (push (list (if symbol-macro 9 10) name value
                    (cdr (assoc name (if symbol-macro variables functions)))) entries)))
    (let ((*hir-macro-context* (list local variables functions entries)))
      (hir-form (cons 'locally (cddr form)) variables functions targets destination))))

(defun hir-expand-parallel-places (form variables functions)
  ;; Runtime fast macro expanders encode simple places compactly. For native
  ;; compilation use their saved standard expansions, preserving evaluation
  ;; order and the lexical SETF environment instead of interpreting places.
  (let ((mode (second form)))
    (unless (and (integerp mode) (<= 0 mode 5)) (error 'program-error))
    (funcall (symbol-value (nth mode '(miricl::%general-psetf miricl::%general-rotatef
                 miricl::%general-shiftf miricl::%general-multiple-value-setq
                 miricl::%general-remf miricl::%general-pushnew)))
      (cons (nth mode '(psetf rotatef shiftf multiple-value-setq remf pushnew)) (cddr form))
      (hir-macro-environment variables functions))))

(defun hir-expand-arithmetic-step (form discard-result)
  (unless (= (length form) 6) (error 'program-error))
  (let ((flags (fifth form)) (step (gensym)) (limit (gensym)) (next (gensym)))
    (unless (and (integerp flags) (<= 0 flags 3)) (error 'program-error))
    (list 'let* (list (list step (list 'the 'real (third form)))
                      (list limit (list 'the 'real (fourth form)))
                      (list next (list (if (logbitp 0 flags) '- '+)
                                       (list 'the 'real (second form)) step)))
      ;; Leave the iteration variable at its last in-range value. In
      ;; particular, the final step must not violate a declared FIXNUM type.
      (list 'if (list (if (logbitp 0 flags) (if (logbitp 1 flags) '<= '<)
                         (if (logbitp 1 flags) '>= '>)) next limit)
        (list 'return-from (or (compiler-primitive 10 2 "%FINISH") 'miricl::%finish) nil)
        (let ((write (list 'setq (second form) (list 'the (or (sixth form) t) next))))
          ;; The loop body discards this result. Keep the assignment out of
          ;; the join's value so a scalar cell write needs no boxed copy.
          (if discard-result (list 'progn write nil) write))))))

(defun hir-assert-form (form variables functions)
  (unless (cdr form) (error 'program-error))
  (let ((bindings nil) (updates nil)
        (prompt (or (compiler-primitive 10 1 "%ASSERT-PROMPT") 'miricl::%assert-prompt)))
    (dolist (place (third form))
      (multiple-value-bind (temps values stores writer reader)
          (get-setf-expansion place (hir-macro-environment variables functions))
        (setq bindings (append bindings (mapcar #'list temps values)))
        (let ((new (gensym)) (supplied (gensym)))
          (push (list 'multiple-value-bind (list new supplied)
                  (list prompt (list 'quote place) (list 'multiple-value-list reader))
                  (list 'when supplied
                    (list 'multiple-value-bind stores (list 'values-list new) writer))) updates))))
    ;; Place subforms and error arguments stay on the failure path. Each place
    ;; is selected once per failed test; its writer accepts the full value group.
    (list 'loop (list 'if (second form) '(return nil))
      (list* 'let* bindings
        (list* 'cerror "Retry assertion."
          (or (cdddr form) (list "Assertion ~S failed." (list 'quote (second form)))))
        (nreverse updates)))))

(defun hir-restart-options (options casep variables functions targets)
  (let ((values nil))
    (loop while options do
      (let ((key (pop options)))
        (unless options (error 'program-error))
        (let ((value (pop options)))
          (when casep
            (setq key (case key (:report :report-function) (:interactive :interactive-function)
                              (:test :test-function) (otherwise (error 'program-error))))
            (unless (and (eq key :report-function) (stringp value))
              (unless (and (consp value) (eq (car value) 'function))
                (setq value (list 'function value)))))
          (unless (member key '(:report-function :interactive-function :test-function)) (error 'program-error))
          (push (hir-constant key) values)
          (push (hir-single (hir-form value variables functions targets)) values))))
    (hir-emit :list (nreverse values) :single nil :allocation)))

(defun hir-correctable-place-form (form variables functions)
  (let* ((checkp (eq (car form) 'check-type)) (typed (or checkp (eq (car form) 'ctypecase)))
         (key (gensym)) (new (gensym)) (done (gensym)) (description (gensym))
         (expected nil) (clauses nil)
         (interactive (or (compiler-primitive 10 1 "%READ-STORE-VALUE") 'miricl::%read-store-value)))
    (unless (and (cdr form) (or (not checkp) (<= 3 (length form) 4))) (error 'program-error))
    (multiple-value-bind (temps values stores writer reader)
        (get-setf-expansion (second form) (hir-macro-environment variables functions))
      (if checkp
          (setq expected (third form)
                clauses (list (list (list 'typep key (list 'quote expected)) (list 'return-from done nil))))
          (dolist (clause (cddr form))
            (unless (consp clause) (error 'program-error))
            (let* ((head (car clause)) (keys (if (and (not typed) (listp head)) head (list head))))
              (setq expected (append expected keys))
              (push (list (if typed (list 'typep key (list 'quote head))
                              (list 'member key (list 'quote keys)))
                      (list 'return-from done (cons 'progn (cdr clause)))) clauses))))
      (unless checkp (setq clauses (nreverse clauses) expected (cons (if typed 'or 'member) expected)))
      (let ((error-form (list 'error (list 'quote (if (and checkp (cdddr form)) 'simple-type-error 'type-error))
                         :datum key :expected-type (list 'quote expected))))
        (when (and checkp (cdddr form))
          (setq error-form (append error-form (list :format-control "The value ~S is not ~A."
                             :format-arguments (list 'list key description)))))
        (list 'let* (append (mapcar #'list temps values) (list (list key reader))
                      (when (and checkp (cdddr form)) (list (list description (fourth form)))))
          (list 'block done
            (list 'loop (cons 'cond clauses)
              (list 'restart-case error-form
                (list 'store-value (list new) :report "Supply a new value." :interactive interactive
                  (list 'multiple-value-bind stores (list 'values new) writer)
                  (list 'setq key new))))))))))

(defun hir-condition-initializer (form variables functions targets)
  (hir-emit :list (list (hir-constant 'miricl::%compiled-condition-init) (hir-constant form)
                       (hir-close (list 'lambda nil form) variables functions targets)) :single nil :allocation))

(defun hir-define-condition (form variables functions targets)
  (unless (<= 4 (length form)) (error 'program-error))
  (let ((slots nil) (arguments nil))
    (dolist (slot (fourth form))
      (if (symbolp slot) (push (hir-constant slot) slots)
          (let ((options (cdr slot)) (values (list (hir-constant (car slot)))))
            (loop while options do
              (let ((key (pop options)))
                (unless options (error 'program-error))
                (push (hir-constant key) values)
                (let ((value (pop options)))
                  (push (if (eq key :initform) (hir-condition-initializer value variables functions targets)
                            (hir-constant value)) values))))
            (push (hir-emit :list (nreverse values) :single nil :allocation) slots))))
    (push (hir-constant (second form)) arguments) (push (hir-constant (third form)) arguments)
    (push (hir-emit :list (nreverse slots) :single nil :allocation) arguments)
    (dolist (option (cddddr form))
      (unless (consp option) (error 'program-error))
      (let ((values (list (hir-constant (car option)))))
        (case (car option)
          (:report
           (unless (= (length option) 2) (error 'program-error))
           (push (if (stringp (second option)) (hir-constant (second option))
                     (hir-single (hir-form
                       (if (and (consp (second option)) (eq (car (second option)) 'function)) (second option)
                           (list 'function (second option))) variables functions targets))) values))
          (:default-initargs
           (let ((defaults (cdr option)))
             (loop while defaults do
               (push (hir-constant (pop defaults)) values)
               (unless defaults (error 'program-error))
               (push (hir-condition-initializer (pop defaults) variables functions targets) values))))
          (otherwise (dolist (value (cdr option)) (push (hir-constant value) values))))
        (push (hir-emit :list (nreverse values) :single nil :allocation) arguments)))
    (hir-emit :call (list *hir-dynamic*
                     (hir-function-reference (or (compiler-primitive 10 1 "%%DEFINE-CONDITION") 'miricl::%%define-condition) nil)
                     (hir-emit :list (nreverse arguments) :single nil :allocation)) :multiple nil :call)))

(defun hir-restart-expression (form restarts variables functions)
  (let* ((expanded (macroexpand form (hir-macro-environment variables functions)))
         (operator (and (consp expanded) (car expanded)))
         (mode (and (not (assoc operator functions)) (position operator '(signal error warn cerror)))))
    ;; Preserve ordinary arity errors at an actual invocation, including
    ;; calls inside unreachable arms. Only build well-formed private forms.
    (when mode (compiler-source-form expanded))
    (if (and mode (cdr expanded) (or (/= mode 3) (cddr expanded)))
        (list* 'miricl::%%native-restart-signal mode restarts (cdr expanded)) expanded)))

(defun hir-control-form (form variables functions targets destination)
  (let ((operator (car form)) (bindings nil) (no-error (hir-constant nil)) (payload nil)
        (body nil) (mode nil) (parameters nil))
    (case operator
      (catch
       (unless (cdr form) (error 'program-error))
       (setq payload (hir-single (hir-form (second form) variables functions targets)) body (cddr form) mode 0)
       (unless body (return-from hir-control-form (hir-constant nil))))
      (handler-bind
       (unless (cdr form) (error 'program-error))
       (unless (second form) (return-from hir-control-form (hir-body (cddr form) variables functions targets destination)))
       (dolist (binding (second form))
         (unless (= (length binding) 2) (error 'program-error))
         (push (hir-constant (first binding)) bindings)
         (push (hir-single (hir-form (second binding) variables functions targets)) bindings))
       (setq body (cddr form) mode 1))
      (handler-case
       (unless (cdr form) (error 'program-error))
       (unless (cddr form) (return-from hir-control-form (hir-form (second form) variables functions targets destination)))
       (setq body (list (second form)) mode 2)
       (dolist (clause (cddr form))
         (unless (and (consp clause) (cdr clause)) (error 'program-error))
         (if (eq (first clause) :no-error)
             (setq no-error (hir-close (cons 'lambda (cdr clause)) variables functions targets))
             (let* ((parameters (second clause)) (ignored (unless parameters (gensym))))
               (unless (and (listp parameters) (<= (length parameters) 1)) (error 'program-error))
               (push (hir-constant (first clause)) bindings)
               (push (hir-close (list* 'lambda (or parameters (list ignored))
                                  (if ignored (cons (list 'declare (list 'ignore ignored)) (cddr clause))
                                      (cddr clause))) variables functions targets) bindings)))))
      (unwind-protect
       (unless (cdr form) (error 'program-error))
       (let ((cleanup (remove nil (cddr form))))
         (unless cleanup (return-from hir-control-form (hir-form (second form) variables functions targets destination)))
         (setq payload (hir-close (list* 'lambda nil cleanup) variables functions targets)
               body (list (second form)) mode 3)))
      ((restart-bind restart-case)
       (unless (cdr form) (error 'program-error))
       (let ((casep (eq operator 'restart-case)))
         (setq mode (if casep 5 4))
         (dolist (clause (if casep (cddr form) (second form)))
           (unless (and (consp clause) (symbolp (car clause)) (cdr clause)) (error 'program-error))
           (let ((options (cddr clause)) (function nil))
             (if casep
                 (let ((pairs nil))
                   (loop while (member (car options) '(:report :interactive :test)) do
                     (push (pop options) pairs)
                     (unless options (error 'program-error))
                     (push (pop options) pairs))
                   (setq function (hir-close (list* 'lambda (second clause) options) variables functions targets)
                         options (nreverse pairs)))
                 (setq function (hir-single (hir-form (second clause) variables functions targets))))
             (push (hir-constant (car clause)) bindings) (push function bindings)
             (push (hir-restart-options options casep variables functions targets) bindings)))
         (if casep
             (let ((restarts (gensym)))
               (setq parameters (list restarts)
                     body (list (hir-restart-expression (second form) restarts variables functions))))
             (setq body (cddr form)))))
      ((with-condition-restarts progv)
       (unless (cddr form) (error 'program-error))
       (push (hir-single (hir-form (second form) variables functions targets)) bindings)
       (push (hir-single (hir-form (third form) variables functions targets)) bindings)
       (setq body (cdddr form) mode (if (eq operator 'progv) 7 6))))
    (let ((function (hir-close (list* 'lambda parameters body) variables functions targets)))
      ;; Move a single-entry, single-exit thunk into a private native
      ;; region. A transfer can skip any suffix, so no lexical stores or
      ;; bindings may reach the continuation. Only CATCH-RESULT escapes.
      (when (and (eql mode 0) (eq *hir-unit* (car *hir-native-walks*))
                 (null *hir-inlining*) (< *hir-debug-level* 2)
                 (< (hir-function-debug-level *hir-function*) 2))
        (let* ((closure (hir-value-producer function))
               (child (first (hir-instruction-attributes closure)))
               (captures (hir-instruction-inputs closure))
               (flow (and (eq child (car (hir-unit-functions *hir-unit*)))
                          (= 1 (hir-function-block-count child))
                          (hir-walk-flow child nil nil (list 256) nil t))))
          (when (and flow
                     (not (some (lambda (ins)
                                  (member (hir-instruction-opcode ins)
                                          '(:cell-write :dynamic-bind :environment-restore)))
                                (hir-block-instructions (hir-function-entry child)))))
            (setf (hir-unit-functions *hir-unit*) (cdr (hir-unit-functions *hir-unit*)))
            (when captures (push (hir-function-captures child) (cdr *hir-native-walks*)))
            (setf (hir-instruction-opcode closure) :catch-enter
                  (hir-instruction-inputs closure) (list *hir-dynamic* payload)
                  (hir-instruction-attributes closure) nil
                  (hir-instruction-effect closure) :control)
            ;; The moved instructions carry their own locations. Restore
            ;; the enclosing CATCH site for the result and transfer check.
            (multiple-value-bind (group tag)
                (let ((*hir-location* nil)) (hir-walk-callback child captures nil flow nil))
              (return-from hir-control-form
                (hir-emit :catch-result
                  (if tag (list function group tag payload *hir-dynamic*) (list function group))
                  :multiple nil :call))))))
      (hir-emit :control-call
        (list* *hir-dynamic* function no-error (or payload (hir-constant nil)) (nreverse bindings))
        :multiple (list mode) :call))))

(defun hir-tagbody-form (form variables functions targets)
  (let ((local targets) (tags nil) (exit (hir-new-block)) (*hir-dynamic* *hir-dynamic*))
    ;; Classify tags before macro expansion. An atomic macro expansion
    ;; remains a statement, and tag names have their own namespace.
    (dolist (item (cdr form))
      (when (atom item)
        (unless (or (symbolp item) (integerp item)) (error "Invalid TAGBODY tag ~S." item))
        (when (assoc item tags :test #'eql) (error "Duplicate TAGBODY tag ~S." item))
        (let ((target (make-hir-target-record item *hir-function* (hir-new-block))))
          (push (cons item target) tags) (push (cons (list :tag item) target) local))))
    ;; Captured tags share TAGBODY's dynamic extent. Only the tags
    ;; actually captured allocate runtime tokens in the emitter.
    (dolist (entry (reverse tags))
      (let* ((target (cdr entry))
             (token (hir-emit :block-enter (list *hir-dynamic*) :dynamic (list target) :control)))
        (setf (hir-target-token target) token)
        (setq *hir-dynamic* (hir-emit :block-environment (list token) :dynamic (list target) :control))))
    (dolist (entry tags) (setf (hir-block-environment (hir-target-block (cdr entry))) *hir-dynamic*))
    (dolist (item (cdr form))
      (if (atom item)
          (let ((block (hir-target-block (cdr (assoc item tags :test #'eql)))))
            (unless (hir-block-terminator *hir-block*) (hir-terminate :jump nil (list block)))
            (setq *hir-block* block))
          (unless (hir-block-terminator *hir-block*)
            (catch 'hir-path-ended (hir-form item variables functions local :discard)))))
    (unless (hir-block-terminator *hir-block*) (hir-terminate :jump nil (list exit)))
    (setq *hir-block* exit) (hir-constant nil)))

(defun hir-setq-form (form variables functions targets)
  (unless (oddp (length form)) (error "Malformed SETQ."))
  (let ((pairs (cdr form)) (result nil) (parent miricl-debugger::*origin*))
    (loop while pairs do
      (let* ((cell pairs) (name (pop pairs)) (value-form (pop pairs))
             (miricl-debugger::*origin* (when parent (miricl-debugger::%origin name parent cell))))
        (unless (symbolp name) (error "Invalid SETQ variable ~S." name))
        (multiple-value-bind (expansion expanded)
            (when (or *hir-macro-context* (not (assoc name variables)))
              (macroexpand-1 name (when *hir-macro-context* (hir-macro-environment variables functions))))
          (if expanded
              (progn
                ;; Consume the symbol macro result before constructing SETF.
                ;; Its place identifies the written variable, even when the
                ;; expander returns an object from the original definition.
                (when miricl-debugger::*origin*
                  (setq miricl-debugger::*origin*
                        (miricl-debugger::%origin expansion miricl-debugger::*origin*)))
                (setq result (hir-single (hir-form (list 'setf expansion value-form) variables functions targets))))
              (progn
                (when (and miricl-debugger::*reference-observer*
                           (let ((binding (cdr (assoc name variables))))
                             (or (not binding) (hir-binding-special-p binding))))
                  (funcall miricl-debugger::*reference-observer* :set name miricl-debugger::*origin*))
                (setq miricl-debugger::*origin* parent)
                (setq result (hir-write-variable name
                               (hir-single (hir-form value-form variables functions targets nil (cdr cell)))
                               variables)))))))
    (or result (hir-constant nil))))

(defun hir-local-functions-form (form variables functions targets destination)
  (let ((local functions) (bindings nil) (uninitialized (make-hash-table :test 'eq))
        (definitions (mapcar (lambda (definition)
                              (cons (hir-code-name (first definition)) (cdr definition))) (second form))))
    (loop for definition in definitions for source in (second form) do
      (let ((binding (make-hir-binding-record (first definition) *hir-function*)))
        (setf (hir-binding-cell binding) (hir-emit :cell-new (list (hir-constant nil)) :single
                                         (list binding) :allocation))
        ;; The non-NIL original also identifies the written FLET/LABELS
        ;; definition after lowering has rebuilt its name and lambda spine.
        (setf (gethash binding uninitialized) source)
        (push binding bindings) (push binding (hir-function-bindings *hir-function*))
        (push (cons (first definition) binding) local)))
    (setq bindings (nreverse bindings))
    (when miricl-debugger::*analysis*
      (miricl-debugger::%analyze :locals form bindings))
    (loop for definition in definitions for binding in bindings do
      (let ((body (compiler-declaration-body (cddr definition))))
        (setf (hir-binding-local binding)
          (make-hir-local-record definition variables
            (if (eq (car form) 'labels) local functions) targets
            *hir-types* *hir-inline-policy*
            (native-debug-level body *hir-debug-level*) nil nil
            (native-safety-level body *hir-safety-level*) *hir-macro-context* *hir-size-policy*))))
    (multiple-value-bind (body specials types policy) (hir-declarations (cddr form))
      (let* ((*hir-macro-context* (hir-body-declaration-base body variables local))
             (variables (hir-shadow-specials variables specials))
             (*hir-debug-level* (native-debug-level (cddr form) *hir-debug-level*))
             (*hir-safety-level* (native-safety-level (cddr form) *hir-safety-level*))
             (*hir-size-policy* (native-size-policy (cddr form) *hir-size-policy*))
             (*hir-types* (hir-type-environment variables types))
             (*hir-inline-policy* (hir-inline-environment local policy))
             (*hir-inline-file-bindings* (if (eq form *hir-inline-file-block*) bindings
                                            *hir-inline-file-bindings*))
             (entry *hir-block*) (prefix (hir-block-instructions entry))
             (environment *hir-dynamic*) (compiled nil))
        (when (eq (car form) 'labels)
          (dolist (binding bindings)
            (setf (hir-local-policy (hir-binding-local binding)) *hir-inline-policy*)))
        (let* ((result (catch 'hir-path-ended (list (hir-body body variables local targets destination))))
               (instructions (hir-block-instructions entry)) (terminator (hir-block-terminator entry)))
        ;; Only materialize function objects which survive inlining. Discover
        ;; references transitively while compiling their bodies, then insert
        ;; their initialization before the already lowered enclosing body.
        (let ((*hir-block* entry) (*hir-dynamic* environment))
          (setf (hir-block-instructions entry) prefix (hir-block-terminator entry) nil)
          (loop
            (let ((pending (remove-if-not
                    (lambda (binding) (and (hir-local-used-p (hir-binding-local binding))
                                           (not (member binding compiled)))) bindings)))
              (unless pending (return))
              (dolist (binding pending)
                (push binding compiled)
                (let* ((info (hir-binding-local binding)) (definition (hir-local-definition info))
                       (*hir-types* (hir-local-types info)) (*hir-inline-policy* (hir-local-policy info))
                       (*hir-macro-context* (hir-local-macro-context info))
                       (*hir-debug-level* (hir-local-debug-level info))
                       (*hir-safety-level* (hir-local-safety-level info))
                       (*hir-size-policy* (hir-local-size-policy info))
                       (miricl-debugger::*origin*
                         (when miricl-debugger::*origin*
                           (miricl-debugger::%origin (gethash binding uninitialized) miricl-debugger::*origin*)))
                       (function (hir-close (cons 'lambda (cdr definition)) (hir-local-variables info)
                                   (hir-local-functions info) (hir-local-targets info)
                                   (list (if (consp (first definition)) (second (first definition)) (first definition))
                                         (when (eq (car form) 'labels) binding)))))
                  (setf (hir-local-function info) (first (hir-instruction-attributes (hir-value-producer function))))
                  ;; A lexical function binding has no user assignment. Only
                  ;; an earlier closure capture (including self-reference)
                  ;; needs its cell before the function value is available.
                  ;; Keep such cells mutable, and preserve debugger writes.
                  (dolist (capture (hir-function-captures (hir-local-function info)))
                    (when (gethash capture uninitialized)
                      (setf (hir-binding-assigned-p capture) t)))
                  (setf (gethash binding uninitialized) nil)
                  (if (hir-binding-assigned-p binding)
                      (hir-emit :cell-write (list (hir-cell-for-binding binding) function) :single nil :write)
                      (let* ((cell (hir-value-producer (hir-binding-cell binding)))
                             (tail (hir-block-instructions entry)))
                        ;; Enclosing local-function forms retain instruction
                        ;; list tails as insertion boundaries. Unlink only this
                        ;; node: REMOVE may copy and lose those shared tails.
                        (if (eq (car tail) cell)
                            (setf (hir-block-instructions entry) (cdr tail))
                            (progn
                              (loop while (and (cdr tail) (not (eq (cadr tail) cell)))
                                    do (setq tail (cdr tail)))
                              (unless (cdr tail) (error "Local function cell has no instruction."))
                              (setf (cdr tail) (cddr tail))))
                        (setf (hir-instruction-inputs cell) (list function))
                        (push cell (hir-block-instructions entry))))))))
          (setf (hir-block-instructions entry)
                  (append (ldiff instructions prefix) (hir-block-instructions entry))
                (hir-block-terminator entry) terminator))
        (unless result (throw 'hir-path-ended nil))
        (first result))))))

(defun hir-multiple-value-bind-form (form variables functions targets destination)
  ;; Keep the binding in this function. Expanding it to a call of an
  ;; optional/rest lambda needlessly captures every outer place
  ;; temporary in SETF and allocates a closure on each loop iteration.
  (let ((value (hir-form (third form) variables functions targets)))
    (multiple-value-bind (body specials types policy) (hir-declarations (cdddr form))
      (let ((*hir-dynamic* *hir-dynamic*) (entry *hir-dynamic*) (local variables) (index 0)
            (*hir-macro-context* *hir-macro-context*))
        (dolist (name (second form))
          (setq local (hir-bind-value name (hir-nth-value value index) local specials))
          (incf index))
        (when miricl-debugger::*analysis*
          (miricl-debugger::%analyze :bindings form local))
        (setq *hir-macro-context* (hir-body-declaration-base body local functions))
        (setq local (hir-shadow-specials local specials))
        (let ((result (let ((*hir-debug-level* (native-debug-level (cdddr form) *hir-debug-level*))
                           (*hir-safety-level* (native-safety-level (cdddr form) *hir-safety-level*))
                           (*hir-size-policy* (native-size-policy (cdddr form) *hir-size-policy*))
                           (*hir-types* (hir-type-environment local types))
                           (*hir-inline-policy* (hir-inline-environment functions policy)))
                        (hir-body body local functions targets
                          (unless (and (consp destination) (not (eq entry *hir-dynamic*))) destination)))))
          (when (and (not (eq entry *hir-dynamic*)) (not (hir-block-terminator *hir-block*)))
            (hir-emit :environment-restore (list entry) nil nil :control))
          result)))))

(defun hir-block-form (form variables functions targets)
  (let* ((join (hir-new-block :multiple))
         (target (make-hir-target-record (second form) *hir-function* join))
         (token (hir-emit :block-enter (list *hir-dynamic*) :dynamic (list target) :control)))
    (setf (hir-target-token target) token)
    (let ((*hir-dynamic* (hir-emit :block-environment (list token) :dynamic (list target) :control)))
      (let ((value (catch 'hir-path-ended
                     (hir-body (cddr form) variables functions (acons (second form) target targets)))))
        (unless (hir-block-terminator *hir-block*)
          (hir-terminate :block-return (list *hir-dynamic* token (hir-multiple value)) (list join)))))
    (setq *hir-block* join) (first (hir-block-parameters join))))

(defun hir-simple-restart-form (form variables functions targets)
  (let* ((specification (second form)) (control (gensym)) (arguments (gensym)) (stream (gensym)))
    (unless (and (consp specification) (cdr specification)) (error 'program-error))
    (hir-form
      (list 'let (list (list control (second specification))
                      (list arguments (cons 'list (cddr specification))))
        (list 'restart-case (cons 'progn (cddr form))
          (list (first specification) nil :report
            (list 'lambda (list stream) (list 'apply '(function format) stream control arguments))
            '(values nil t)))) variables functions targets)))

(defun hir-restart-signal-form (form variables functions targets)
  (unless (hir-control-shape-p :restart-signal (second form) (1- (length form)))
    (compiler-input-fail "restart operation" form "invalid mode or operands"))
  (let ((restarts (hir-single (hir-form (third form) variables functions targets))) (arguments nil))
    (dolist (argument (cdddr form))
      (push (hir-single (hir-form argument variables functions targets)) arguments))
    (hir-emit :restart-signal (list* *hir-dynamic* restarts (nreverse arguments)) :multiple
      (list (second form)) :call)))

(defun hir-symbol-iterate-form (form variables functions targets)
  ;; The public macro already establishes the iteration variable,
  ;; declarations, implicit block, tags and final NIL binding. Keep
  ;; its symbol snapshot private, evaluating it just once; assigning
  ;; the user's iteration variable must not change the traversal.
  (let ((state (gensym)))
    (hir-form
      (list 'let (list (list state (third form)))
        (list* 'miricl::%%while state
          (append (list (list 'setq (second form) (list 'car state)))
            (cdddr form) (list (list 'setq state (list 'cdr state))))))
      variables functions targets)))

(defun hir-while-form (form variables functions targets)
  (let ((header (hir-new-block)) (test (list nil nil)))
    (hir-terminate :jump nil (list header)) (setq *hir-block* header)
    (multiple-value-bind (body exit)
        (hir-test-blocks test (hir-form (second form) variables functions targets test))
      (setq *hir-block* body)
      (catch 'hir-path-ended (hir-body (cddr form) variables functions targets :discard))
      (unless (hir-block-terminator *hir-block*) (hir-terminate :jump nil (list header)))
      (setq *hir-block* exit) (hir-constant nil))))

(defun hir-multiple-value-call-form (form variables functions targets destination)
  ;; Reuse literal APPLY inlining after exposing the complete value
  ;; group as its argument list. SETF and MULTIPLE-VALUE-BIND expansions
  ;; commonly introduce these immediately invoked closures.
  (when (= (length form) 3)
    (let ((expanded (hir-literal-apply-form
                     (list 'apply (second form)
                       (list 'miricl::%%native-value-list (third form))) nil)))
      (when expanded
        (return-from hir-multiple-value-call-form (hir-form expanded variables functions targets destination)))))
  (let ((function (hir-single (hir-form (second form) variables functions targets))) (groups nil))
    (dolist (child (cddr form)) (push (hir-multiple (hir-form child variables functions targets)) groups))
    (hir-emit :multiple-value-call (list* *hir-dynamic* function (nreverse groups)) :multiple nil :call)))

(defun hir-return-from-form (form variables functions targets)
  (let ((target (cdr (assoc (second form) targets))))
    (unless target (error "No lexical block named ~S." (second form)))
    (let* ((value (hir-multiple (hir-form (third form) variables functions targets)))
           (local (eq (hir-target-owner target) *hir-function*))
           (token (if local (hir-target-token target) (hir-capture target :dynamic))))
      (hir-terminate :block-return (list *hir-dynamic* token value)
        (when local (list (hir-target-block target))))
      (throw 'hir-path-ended nil))))

(defun hir-stable-list-loop (operation item source body)
  ;; SOURCE owns a finite, proper spine. BODY receives an element, never a
  ;; cursor. Test ENDP on entry (including NIL) and retain the loop backedge.
  (let ((cursor (gensym)) (result (gensym)) (value (gensym))
        (next (gensym)) (done (gensym)))
    (list 'let* (list (list cursor source)
                      (list result (case operation
                                     ((every notany) t) (mapc cursor))))
      (list 'tagbody next (list 'if (list 'endp cursor) (list 'go done))
        (list 'let (list (list item (list 'car cursor)))
          (case operation
            (some (list 'let (list (list value body))
                    (list 'if value (list 'progn (list 'setq result value) (list 'go done)))))
            ((every notevery notany)
             (list 'if (if (eq operation 'notany) body (list 'not body))
                   (list 'progn (list 'setq result (eq operation 'notevery)) (list 'go done))))
            ((mapcar mapcan) (list 'setq result (list 'cons body result)))
            (otherwise body)))
        (list 'setq cursor (list 'cdr cursor)) (list 'go next) done)
      (case operation
        (mapcar (list 'nreverse result))
        (mapcan (list 'apply '(function nconc) (list 'nreverse result)))
        (otherwise result)))))

(defun hir-owned-list-call (form variables functions discarded)
  ;; A direct LIST creates a fresh outer spine even when its operands are
  ;; shared. A callback receiving a tail (MAPL, MAPLIST, MAPCON) can publish
  ;; that spine. Leave those, unknown callables and general sequences checked.
  (let* ((operator (car form))
         (map-p (eq operator 'map))
         (operation (if map-p
                        (cond ((equal (second form) '(quote list)) 'mapcar)
                              ((member (second form) '(nil (quote nil)) :test #'equal) :discard))
                        operator))
         (args (if map-p (cddr form) (cdr form)))
         (callback (first args)) (source (second args)))
    (when (and operation (consp callback) (member (car callback) '(function lambda))
               (consp source) (eq (car source) 'list) (null (cddr args))
               (< *hir-debug-level* 2)
               (not (hir-lexical-function-entry operator functions))
               (not (hir-lexical-function-entry 'list functions))
               (not (eq (hir-reference-policy operator) 'notinline))
               (or (eql (compiler-primitive 8 source) 1)
                   (not (macro-function 'list (when *hir-macro-context*
                                                (hir-macro-environment variables functions))))))
      (let ((function (gensym)) (item (gensym)))
        (list 'let (list (list function callback))
              (hir-stable-list-loop
                ;; MAPCAN still joins the returned lists destructively.
                (if (and discarded (member operation '(mapc mapcar))) :discard operation)
                item source (list 'funcall function item)))))))

(defun hir-literal-membership (form functions)
  (declare (type list functions))
  (when (and (consp form) (eq (car form) 'member) (< *hir-debug-level* 2)
             (not (eq (hir-reference-policy 'member) 'notinline))
             (not (hir-lexical-function-entry 'member functions))
             (or (eql (compiler-primitive 8 form) 1) (not (macro-function 'member))))
    ;; IF may recognize this call before its normal lowering task. Validate
    ;; syntax before inspecting it; quoted data can still be dotted or cyclic.
    (compiler-source-form form)
    (when (and (= (length form) 3) (consp (third form)) (eq (car (third form)) 'quote))
      (compiler-source-form (third form))
      (let* ((elements (second (third form)))
             (size (and (listp elements) (or (not *hir-file-values*) (hir-file-constant-p elements))
                        (ignore-errors (list-length elements)))))
        (when (and size (<= size 8)) (cons (second form) elements))))))

(defun hir-application-form (form variables functions targets destination)
  (when (and (symbolp (car form)) (or *hir-macro-context* (not (hir-lexical-function-entry (car form) functions))))
    (multiple-value-bind (expansion expanded) (macroexpand-1 form (when *hir-macro-context* (hir-macro-environment variables functions)))
      (when expanded (return-from hir-application-form (hir-form expansion variables functions targets destination)))))
  (when (and (symbolp (car form))
             (or (special-operator-p (car form))
                 (member (car form) '(miricl::%%condition-form miricl::%%case-form
                   miricl::%%parallel-place-form miricl::%%list-test miricl::%%list-accumulate
                   miricl::%%numeric-collect miricl::%%arithmetic-step miricl::%%symbol-iterate
                   miricl::quasiquote miricl::unquote miricl::unquote-splicing))))
    (error "HIR lowering is not implemented for ~S." (car form)))
  (let ((membership (hir-literal-membership form functions)))
    (when membership
      (return-from hir-application-form
        (hir-small-membership (hir-single (hir-form (car membership) variables functions targets))
          (cdr membership) destination))))
  (hir-call-arguments
    (if (symbolp (car form))
        (if (and *hir-named-definition*
                 (or (hir-function-parent *hir-function*) (eq (car form) (car *hir-named-definition*))))
            (hir-direct-function-reference (car form) functions)
            (hir-function-reference (car form) functions))
        (hir-single (hir-form (car form) variables functions targets)))
    (cdr form) variables functions targets))

(defun hir-form (form variables functions targets &optional destination cell)
  ;; Each invocation owns the dynamic bindings used by the lowering loop.
  ;; REQUEST is the next form to dispatch in the current context. WORK
  ;; holds suspended continuations with their own saved contexts. Only
  ;; *HIR-BLOCK* follows control flow across tasks.
  (let ((work nil) (result nil) (request nil) (buffer nil)
        (*hir-origin* *hir-origin*) (*hir-debug-level* *hir-debug-level*)
        (*hir-dynamic* *hir-dynamic*) (*hir-source-path* *hir-source-path*)
        (miricl-debugger::*origin* miricl-debugger::*origin*) (*hir-location* *hir-location*)
        (*hir-types* *hir-types*) (*hir-inline-policy* *hir-inline-policy*)
        (*hir-inlining* *hir-inlining*) (*hir-macro-context* *hir-macro-context*)
        (*hir-safety-level* *hir-safety-level*) (*hir-size-policy* *hir-size-policy*))
    (declare (type list variables functions targets)
             (type (integer 0 3) *hir-safety-level*) (type (integer 0 63) *hir-size-policy*))
    (labels
        ((defer (action &optional forms variables functions targets destination)
           ;; Slots 0-2 link the task, select an action and mark arm boundaries.
           ;; Slots 3-14 restore the dynamic context. FORMS in slot 15 is
           ;; either a cursor or the single operand of a pending action.
           ;; Descending into children also needs the lexical context and
           ;; destination in 16-19. Arguments use 20-23 for the callee,
           ;; VALUES flag, inline decision and reversed results. IF uses
           ;; 20-21 for membership and test, then the false block and join.
           (let ((task (make-array 24)))
             (declare (type simple-vector task))
             (setf (svref task 0) work (svref task 1) action (svref task 2) nil
                   (svref task 3) *hir-origin* (svref task 4) *hir-debug-level*
                   (svref task 5) *hir-dynamic* (svref task 6) *hir-source-path*
                   (svref task 7) miricl-debugger::*origin* (svref task 8) *hir-location*
                   (svref task 9) *hir-types* (svref task 10) *hir-inline-policy*
                   (svref task 11) *hir-inlining* (svref task 12) *hir-macro-context*
                   (svref task 13) *hir-safety-level* (svref task 14) *hir-size-policy*
                   (svref task 15) forms (svref task 16) variables (svref task 17) functions
                   (svref task 18) targets (svref task 19) destination)
             (setq work task)))
         (lower (form variables functions targets &optional destination cell)
           ;; LOWER must finish its caller's task. Save all later work
           ;; before calling it so the next dispatch can inherit these
           ;; bindings directly, even across a declaration or macro scope.
           (setq miricl-debugger::*origin*
                 (when miricl-debugger::*origin*
                   (miricl-debugger::%origin form miricl-debugger::*origin* cell)))
           (compiler-source-form form)
           (when (and (consp form) (member form *hir-source-path* :test #'eq))
             (compiler-input-fail "source form" form "circular executable form"))
           (setq *hir-location* (when miricl-debugger::*origin* (hir-source-location form)))
           (when *hir-source-environments*
             (let ((environment (gethash form *hir-source-environments*)))
               (when environment
                 (setq *hir-macro-context* (hir-import-macro-context environment variables functions)))))
           (setq *hir-origin* (if *hir-debug-info-enabled*
                                 (hir-debug-origin form variables functions targets)
                                 form))
           (let ((site (when (and *hir-debug-info-enabled* (= *hir-debug-level* 3)) *hir-origin*))
                 (projection (and (consp form) (eq (car form) 'nth-value)
                                  (< *hir-debug-level* 2) (hir-literal-value-index form))))
             (when (consp form) (push form *hir-source-path*))
             (hir-note-optimization-policy form)
             (when site
               (hir-emit :debug-step nil nil (list site) :debug)
               (defer :debug site))
             (when (> *hir-debug-level* (hir-function-debug-level *hir-function*))
               (setf (hir-function-debug-level *hir-function*) *hir-debug-level*))
             ;; Constants and resolved variables have their full emission
             ;; context here. Leave possible symbol macros to the loop.
             (when (atom form)
               (unless (and (symbolp form) form (not (eq form t)) (not (keywordp form)))
                 (return-from lower (setq result (hir-constant form))))
               (when (and (not *hir-macro-context*) (assoc form variables))
                 (return-from lower (setq result (hir-read-variable form variables)))))
             ;; One lazy buffer per invocation also handles macro expansions.
             ;; Every submission overwrites all six fields.
             (let ((task (or buffer (setq buffer (make-array 6)))))
               (declare (type simple-vector task))
               (setf (svref task 0) form (svref task 1) variables
                     (svref task 2) functions (svref task 3) targets
                     ;; A pending debug resume observes this result, even if a
                     ;; nested LOCALLY subsequently lowers the DEBUG quality.
                     (svref task 4) (and (< *hir-debug-level* 2) destination)
                     (svref task 5) projection)
               (setq request task)))))
      (lower form variables functions targets destination cell)
      ;; Terminal roots without a debug resume need no other workers.
      (when (or request work)
        (labels
            ((body (forms variables functions targets destination)
               (when (and (consp (car forms)) (eq (caar forms) 'declare))
                 (setq *hir-macro-context* (hir-body-macro-context (cdr (pop forms)) variables functions))
                 (return-from body (body forms variables functions targets destination)))
               (if (null forms) (setq result (unless (eq destination :discard) (hir-constant nil)))
                   (progn
                     (when (cdr forms)
                       (defer :body forms variables functions targets destination))
                     (lower (car forms) variables functions targets (if (cdr forms) :discard destination) forms))))
             (arguments (forms values function variables functions targets &optional valuesp inline-decision destination)
               (if (null forms)
                   (setq result
                     (cond ((and inline-decision (null function))
                            (compiler-statistic :decision/lexical-inline :applied)
                            (hir-inline-body inline-decision (nreverse values) destination))
                           ((and valuesp destination)
                            ;; Operands have already run in order, even when
                            ;; their primary values are unused.
                            (unless (eq destination :discard) (or (car (last values)) (hir-constant nil))))
                           (valuesp (hir-emit :values (nreverse values) :multiple))
                           (t
                            ;; Argument evaluation can terminate this path before
                            ;; either an inlined body or an out-of-line call exists.
                            (when (keywordp inline-decision)
                              (compiler-statistic :decision/lexical-inline inline-decision))
                            (let ((actuals (nreverse values)))
                              (or (and (consp inline-decision)
                                       (hir-inline-load-call inline-decision function actuals))
                                  (hir-emit :call (list* *hir-dynamic* function actuals)
                                    :multiple nil :call))))))
                   (let ((task (defer :arguments forms variables functions targets destination)))
                     (declare (type simple-vector task))
                     (setf (svref task 20) function (svref task 21) valuesp
                           (svref task 22) inline-decision (svref task 23) nil)
                     (lower (car forms) variables functions targets nil forms))))
             (direct-call (form variables functions targets prepared destination)
               (when miricl-debugger::*analysis*
                 (miricl-debugger::%analyze :call form functions variables *hir-types*))
               (let* ((name (car form))
                      (traversal
                        (and (member name '(some every notany notevery mapcar mapc mapcan map))
                             (hir-owned-list-call form variables functions (eq destination :discard))))
                      (decision (and (not traversal)
                                     functions
                                     (or (eq *hir-inline-small-functions* t) *hir-inline-file-bindings*
                                         *hir-inline-policy* *compilation-statistics*
                                         (and (eq *hir-inline-small-functions* :automatic)
                                              (< *hir-debug-level* 2)))
                                     (hir-inline-candidate name (cdr form) functions)))
                      ;; Keep the real reference until all argument expressions
                      ;; have reached the continuation, including on a decline.
                      (template (and *hir-load-definitions* (not (or traversal decision prepared))
                                     (eq *hir-unit* (car *hir-native-walks*))
                                     (not (eq name (car *hir-named-definition*)))
                                     (not (hir-lexical-function-entry name functions))
                                     (gethash name *hir-load-definitions*))))
                 (if traversal (lower traversal variables functions targets destination)
                     (arguments (cdr form) nil
                       (unless (and decision (not (keywordp decision)))
                         ;; File preparation resolves macro expansion. A LABELS call
                         ;; still resolves against its lexical binding and directives.
                         ;; Prepared global operators carry no recursive authority.
                         (let* ((value (if (and *hir-named-definition*
                                                 (or (hir-function-parent *hir-function*)
                                                     (and (not prepared) (eq name (car *hir-named-definition*)))))
                                           (hir-direct-function-reference name functions)
                                           (hir-function-reference name functions)))
                                (origin (hir-value-producer value)))
                           (when (and *hir-file-operator-references*
                                      (eq (hir-instruction-opcode origin) :function-reference)
                                      (not (eq (second (hir-instruction-attributes origin)) 'notinline)))
                             (funcall *hir-file-operator-references* value name))
                           value))
                       variables functions targets nil (or decision template) destination))))
             (intrinsic (form variables functions targets destination)
               ;; Prepared and ordinary calls share the same operand tasks.
               (case (car form)
                 (funcall
                  (if (or (hir-lexical-function-entry 'funcall functions)
                          (eq (hir-reference-policy 'funcall) 'notinline))
                      (arguments (cdr form) nil (hir-function-reference 'funcall functions) variables functions targets)
                      (progn
                        (when (null (cdr form)) (error 'program-error))
                        (defer :function (cdr form) variables functions targets)
                        (lower (second form) variables functions targets nil (cdr form)))))
                 (values
                  (let ((call (or (hir-lexical-function-entry 'values functions)
                                  (eq (hir-reference-policy 'values) 'notinline))))
                    (arguments (cdr form) nil (and call (hir-function-reference 'values functions))
                      variables functions targets (not call) nil destination)))
                 (apply
                  (let ((expanded (unless (eq (hir-reference-policy 'apply) 'notinline)
                                    (hir-literal-apply-form form functions))))
                    (if expanded (lower expanded variables functions targets destination)
                        (arguments (cdr form) nil (hir-function-reference 'apply functions)
                          variables functions targets))))))
             (bindings (remaining local pending sequential specials types policy forms entry
                        functions targets debug-level safety-level size-policy destination)
               (if remaining
                   (let* ((binding (car remaining))
                          (name (if (consp binding) (first binding) binding)))
                     ;; A sequential binding can change the next initializer's
                     ;; environment. Save it afresh before each LOWER.
                     (defer (lambda ()
                              (let ((value (hir-single result)))
                                (when sequential
                                  (setq local (hir-bind-value name value local specials))
                                  (when types (setq *hir-types* (hir-bound-type-environment name local types))))
                                (bindings (cdr remaining)
                                  local
                                  (if sequential pending (cons (cons name value) pending))
                                  sequential specials types policy forms entry functions targets
                                  debug-level safety-level size-policy destination))))
                     (lower (if (consp binding) (second binding) nil) local functions targets nil
                            (when (consp binding) (cdr binding))))
                   (progn
                     (dolist (binding (nreverse pending))
                       (setq local (hir-bind-value (car binding) (cdr binding) local specials)))
                     (when miricl-debugger::*analysis*
                       (miricl-debugger::%analyze :bindings (car *hir-source-path*) local))
                     (unless (eq entry *hir-dynamic*)
                       (defer :restore entry))
                     (setq *hir-macro-context* (hir-body-declaration-base forms local functions)
                           local (hir-shadow-specials local specials))
                     (let ((new-types (hir-type-environment local types))
                           (new-policy (hir-inline-environment functions policy)))
                       (setq *hir-debug-level* debug-level *hir-safety-level* safety-level
                             *hir-size-policy* size-policy *hir-types* new-types *hir-inline-policy* new-policy)
                       (body forms local functions targets
                         (unless (and (consp destination) (not (eq entry *hir-dynamic*))) destination)))))))
          ;; Drain the current path under one catch. On a nonlocal exit,
          ;; discard its unfinished work up to the next branch boundary.
          (loop while (or request work) do
            (unless
                (catch 'hir-path-ended
                  (loop while (or request work) do
                    (if request
                        ;; Snapshot all operands before a child replaces REQUEST.
                        (let* ((task request)
                               (form (svref task 0)) (variables (svref task 1))
                               (functions (svref task 2)) (targets (svref task 3))
                               (destination (svref task 4)) (projection (svref task 5)))
                          (declare (type simple-vector task))
                          (setq request nil)
                          (cond
                            ;; File preparation freezes macro expansion. Preserve the
                            ;; same intrinsic lowering as for ordinary source calls.
                            ((and (consp form) (eql (compiler-primitive 8 form) 1))
                             (if (member (car form) '(funcall values apply))
                                 (intrinsic form variables functions targets destination)
                                 (let ((membership (hir-literal-membership form functions)))
                                   (if membership
                                       (progn
                                         (defer :member membership variables functions targets destination)
                                         (lower (car membership) variables functions targets))
                                       (direct-call form variables functions targets t destination)))))
                            ((and projection (not (hir-lexical-function-entry 'nth-value functions))
                                  (or (not *hir-macro-context*)
                                      (eq (macro-function 'nth-value (hir-macro-environment variables functions))
                                          (macro-function 'nth-value))))
                             (defer :projection projection)
                             (lower (third form) variables functions targets nil (cddr form)))
                            ((and *hir-macro-context* (consp form) (symbolp (car form))
                                  (let ((macro (macro-function (car form) (hir-macro-environment variables functions))))
                                    (and macro (or (not (eq (car form) 'multiple-value-bind))
                                                   (not (eq macro (macro-function 'multiple-value-bind)))))))
                             (lower (macroexpand-1 form (hir-macro-environment variables functions))
                               variables functions targets destination))
                            ((atom form)
                             (multiple-value-bind (expansion expanded)
                                 (macroexpand-1 form
                                   (when *hir-macro-context* (hir-macro-environment variables functions)))
                               (if expanded (lower expansion variables functions targets destination)
                                   (setq result (hir-read-variable form variables)))))
                            ((eq (car form) 'if)
                             (unless (<= 3 (length form) 4) (error "Malformed IF."))
                             (let* ((membership (hir-literal-membership (second form) functions))
                                    (test (unless membership (list nil nil)))
                                    (task (defer :if form variables functions targets destination)))
                               (declare (type simple-vector task))
                               (setf (svref task 20) membership (svref task 21) test)
                               (lower (if membership (car membership) (second form)) variables functions targets test
                                      (unless membership (cdr form)))))
                            ((eq (car form) 'progn) (body (cdr form) variables functions targets destination))
                            ((eq (car form) 'locally)
                             (let ((debug (native-debug-level (cdr form) *hir-debug-level*))
                                   (safety (native-safety-level (cdr form) *hir-safety-level*))
                                   (size (native-size-policy (cdr form) *hir-size-policy*)))
                               (setq *hir-debug-level* debug *hir-safety-level* safety *hir-size-policy* size)
                               (multiple-value-bind (forms specials types policy) (hir-declarations (cdr form))
                                 (setq *hir-macro-context* (hir-body-declaration-base forms variables functions))
                                 (let ((variables (hir-shadow-specials variables specials)))
                                   (setq *hir-types* (hir-type-environment variables types)
                                         *hir-inline-policy* (hir-inline-environment functions policy))
                                   (body forms variables functions targets destination)))))
                            ((member (car form) '(let let*))
                             (multiple-value-bind (forms specials types policy) (hir-declarations (cddr form))
                               (bindings (second form) variables nil (eq (car form) 'let*) specials types policy forms
                                 *hir-dynamic* functions targets (native-debug-level (cddr form) *hir-debug-level*)
                                 (native-safety-level (cddr form) *hir-safety-level*)
                                 (native-size-policy (cddr form) *hir-size-policy*) destination)))
                            ((eq (car form) 'the)
                             (unless (= (length form) 3) (error "Malformed THE."))
                             (defer :type (copy-hir-debug-type (second form)))
                             (lower (third form) variables functions targets nil (cddr form)))
                            ((member (car form) '(funcall values apply))
                             (intrinsic form variables functions targets destination))
                            ;; Keep the specialized special-operator and MEMBER lowering.
                            ;; Their expression children re-enter this worklist frontend.
                            ((or (and (symbolp (car form)) (special-operator-p (car form)))
                                 (member (car form) '(lambda case ecase typecase etypecase member
                                   define-condition with-simple-restart ignore-errors assert check-type
                                   handler-bind handler-case restart-bind restart-case with-condition-restarts
                                   multiple-value-bind
                                   miricl::%%condition-form miricl::%%case-form miricl::%%parallel-place-form
                                   miricl::%%list-test miricl::%%list-accumulate miricl::%%numeric-collect
                                   miricl::%%arithmetic-step miricl::%%symbol-iterate miricl::%%while
                                   miricl::%%native-restart-signal miricl::%%native-value-list
                                   miricl::%%check-apply-list miricl::%%check-apply-arguments miricl::%%checked-argument
                                   miricl::quasiquote miricl::unquote miricl::unquote-splicing)))
                             (setq result (hir-recursive-form form variables functions targets destination)))
                            (t
                             (multiple-value-bind (expansion expanded)
                                 (if (and (symbolp (car form))
                                          (or *hir-macro-context*
                                              (not (hir-lexical-function-entry (car form) functions))))
                                     (macroexpand-1 form
                                       (when *hir-macro-context* (hir-macro-environment variables functions)))
                                     (values form nil))
                               (cond
                                 (expanded (lower expansion variables functions targets destination))
                                 ((symbolp (car form))
                                  (direct-call form variables functions targets nil destination))
                                 (t
                                  (defer :function form variables functions targets)
                                  (lower (car form) variables functions targets nil form)))))))
                        ;; Pop before resuming. Only argument and IF actions
                        ;; put the same task back, after advancing its state.
                        (let ((task work))
                          (declare (type simple-vector task))
                          (setq work (svref task 0)
                                *hir-origin* (svref task 3) *hir-debug-level* (svref task 4)
                                *hir-dynamic* (svref task 5) *hir-source-path* (svref task 6)
                                miricl-debugger::*origin* (svref task 7) *hir-location* (svref task 8)
                                *hir-types* (svref task 9) *hir-inline-policy* (svref task 10)
                                *hir-inlining* (svref task 11) *hir-macro-context* (svref task 12)
                                *hir-safety-level* (svref task 13) *hir-size-policy* (svref task 14))
                          (let ((action (svref task 1)) (forms (svref task 15)) (variables (svref task 16))
                                (functions (svref task 17)) (targets (svref task 18)) (destination (svref task 19)))
                            (case action
                              (:debug
                               (setf (hir-debug-site-value forms) result)
                               (unless (hir-block-terminator *hir-block*)
                                 (hir-emit :debug-resume nil nil (list (hir-debug-site-parent forms)) :debug)))
                              (:restore
                               (unless (hir-block-terminator *hir-block*)
                                 (hir-emit :environment-restore (list forms) nil nil :control)))
                              (:member
                               (setq result (hir-small-membership (hir-single result) (cdr forms) destination)))
                              (:projection (setq result (hir-nth-value result forms)))
                              (:type
                               (setf (hir-value-type result) (hir-intersect-types (hir-value-type result) forms)))
                              (:body (body (cdr forms) variables functions targets destination))
                              (:function
                               (arguments (cdr forms) nil (hir-single result) variables functions targets))
                              (:arguments
                               ;; The saved parent stays the same for every operand.
                               (let ((rest (cdr forms)) (values (cons (hir-single result) (svref task 23))))
                                 (if rest
                                     (progn
                                       (setf (svref task 15) rest (svref task 23) values)
                                       (setq work task)
                                       (lower (car rest) variables functions targets nil rest))
                                     (arguments nil values (svref task 20) variables functions targets
                                       (svref task 21) (svref task 22) destination))))
                              (:if
                               (let ((membership (svref task 20)))
                                 (multiple-value-bind (yes no)
                                     (if membership (hir-membership-branches (hir-single result) (cdr membership))
                                         (hir-test-blocks (svref task 21) result))
                                   ;; Only the arms, never the test, catch HIR-PATH-ENDED.
                                   (setf (svref task 20) no (svref task 21) (hir-join destination)
                                         (svref task 1) :then (svref task 2) t)
                                   (setq *hir-block* yes work task)
                                   (lower (third forms) variables functions targets destination (cddr forms)))))
                              (:then
                               (hir-end-arm (svref task 21) result)
                               (setq *hir-block* (svref task 20))
                               (setf (svref task 1) :else)
                               (setq work task)
                               (lower (fourth forms) variables functions targets destination (cdddr forms)))
                              (:else
                               (hir-end-arm (svref task 21) result)
                               (setq result (hir-finish-join (svref task 21))))
                              (otherwise (funcall action)))))))
                  t)
              (setq request nil)
              (loop while (and work (not (svref (the simple-vector work) 2)))
                    do (setq work (svref (the simple-vector work) 0)))
              (unless work (throw 'hir-path-ended nil))))))
      result)))

(defun hir-recursive-form (form variables functions targets destination)
  (let ((*hir-origin* (if (and *hir-debug-sites* (gethash *hir-origin* *hir-debug-sites*))
                          *hir-origin* form)))
    (hir-note-optimization-policy form)
    (when (> *hir-debug-level* (hir-function-debug-level *hir-function*))
      (setf (hir-function-debug-level *hir-function*) *hir-debug-level*))
    (cond
      ((atom form) (hir-form form variables functions targets destination))
      (t
       (case (car form)
         (quote (unless (= (length form) 2) (error "Malformed QUOTE.")) (hir-constant (second form)))
         (load-time-value
          (unless (and (<= 2 (length form) 3) (member (third form) '(nil t)))
            (error 'program-error))
          ;; COMPILE evaluates this form in the null lexical environment and
          ;; retains only its primary value. Bundle emission can also retain
          ;; factories introduced by macros during HIR lowering.
          (let ((value (if *hir-load-time-evaluator*
                           (funcall *hir-load-time-evaluator* (second form))
                           (eval (second form)))))
            (when (and *hir-load-time-recipes*
                       (not (or (numberp value) (characterp value)
                                (and (symbolp value) (symbol-package value)))))
              (setf (gethash value *hir-load-time-recipes*) (second form)))
            (hir-constant value)))
         ;; HIR-FORM owns these common forms. Normal lowering handles them
         ;; before entering this fallback; retain one implementation here too.
         ((if progn the let let* values funcall apply locally)
          (hir-form form variables functions targets destination))
         ((catch handler-bind handler-case unwind-protect restart-bind restart-case with-condition-restarts progv)
          (hir-control-form form variables functions targets destination))
         (miricl::%%condition-form
          (unless (member (second form) '(catch throw handler-bind handler-case unwind-protect
                                          restart-bind restart-case with-condition-restarts with-simple-restart
                                          block return-from return tagbody go ignore-errors assert check-type define-condition))
            (error "Native condition lowering is not implemented for ~S." (second form)))
          ;; The macro expander already selected this builtin operation.
          ;; Re-entering macro lookup here would expand the same operation
          ;; again in a lexical macro context instead of lowering it.
          (compiler-source-form (cdr form))
          (hir-recursive-form (cdr form) variables functions targets destination))
         (define-condition (hir-define-condition form variables functions targets))
         (miricl::%%native-restart-signal (hir-restart-signal-form form variables functions targets))
         (with-simple-restart (hir-simple-restart-form form variables functions targets))
         (ignore-errors
          (let ((condition (gensym)))
            (hir-form (list 'handler-case (cons 'progn (cdr form))
                        (list 'error (list condition) (list 'values nil condition))) variables functions targets destination)))
         (assert
          (hir-form (hir-assert-form form variables functions) variables functions targets destination))
         (check-type
          (hir-form (hir-correctable-place-form form variables functions) variables functions targets destination))
         (throw
          (unless (= (length form) 3) (error 'program-error))
          (let* ((tag (hir-single (hir-form (second form) variables functions targets)))
                 (values (hir-multiple (hir-form (third form) variables functions targets))))
            (hir-terminate :throw (list *hir-dynamic* tag values) nil)
            (throw 'hir-path-ended nil)))
         (miricl::quasiquote
          (unless (= (length form) 2) (error 'program-error))
          (unless (fboundp 'miricl::%expand-backquote) (error "Missing backquote expansion adapter."))
          (hir-form (miricl::%expand-backquote (second form)) variables functions targets destination))
         (miricl::%%parallel-place-form
          (hir-form (hir-expand-parallel-places form variables functions) variables functions targets destination))
         (miricl::%%arithmetic-step
          (hir-form (hir-expand-arithmetic-step form (eq destination :discard)) variables functions targets destination))
         ((case ecase typecase etypecase)
          (if (hir-lexical-function-entry (car form) functions)
              (hir-call-arguments (hir-function-reference (car form) functions) (cdr form) variables functions targets)
              (hir-case-form form variables functions targets destination)))
         (miricl::%%case-form
          (unless (and (integerp (second form)) (<= 0 (second form) 5)) (error 'program-error))
          (let ((expanded (cons (nth (second form) '(case typecase ecase etypecase ccase ctypecase)) (cddr form))))
            (if (< (second form) 4)
                (hir-case-form expanded variables functions targets destination)
                (hir-form (hir-correctable-place-form expanded variables functions) variables functions targets destination))))
         (eval-when
          (if (intersection (second form) '(:execute eval))
              (hir-body (cddr form) variables functions targets destination) (hir-constant nil)))
         ((macrolet symbol-macrolet)
          (when (eq (car form) 'symbol-macrolet)
            (multiple-value-bind (body specials) (hir-declarations (cddr form))
              (declare (ignore body))
              (dolist (binding (second form))
                (let ((name (first binding)))
                  (unless (and (= (length binding) 2) (symbolp name)
                               (not (constantp name)) (not (hir-special-p name specials)))
                    (error 'program-error))))))
          (hir-local-macros-form form variables functions targets destination))
         (miricl::%%symbol-iterate (hir-symbol-iterate-form form variables functions targets))
         (miricl::%%while (hir-while-form form variables functions targets))
         (tagbody (hir-tagbody-form form variables functions targets))
         (go
          (unless (= (length form) 2) (error "Malformed GO."))
          (let ((target (cdr (assoc (list :tag (second form)) targets :test #'equal))))
            (unless target (error "No lexical tag named ~S." (second form)))
            (if (eq (hir-target-owner target) *hir-function*)
                (hir-terminate :jump nil (list (hir-target-block target)))
                (hir-terminate :block-return
                  (list *hir-dynamic* (hir-capture target :dynamic) (hir-multiple (hir-constant nil))) nil))
            (throw 'hir-path-ended nil)))
         (setq (hir-setq-form form variables functions targets))
         (function
          (unless (= (length form) 2) (error "Malformed FUNCTION."))
          (if (and (consp (second form)) (eq (caadr form) 'lambda))
              (hir-close (second form) variables functions targets)
              (hir-function-reference (second form) functions)))
         (lambda (hir-close form variables functions targets))
         ((flet labels) (hir-local-functions-form form variables functions targets destination))
         (multiple-value-call (hir-multiple-value-call-form form variables functions targets destination))
         (miricl::%%native-value-list
          (hir-emit :values-list (list (hir-multiple (hir-form (second form) variables functions targets)))
            :single))
         (multiple-value-bind
          (if (hir-lexical-function-entry (car form) functions)
              (hir-call-arguments (hir-function-reference (car form) functions) (cdr form) variables functions targets)
              (hir-multiple-value-bind-form form variables functions targets destination)))
         (miricl::%%check-apply-list
          (hir-emit :check-apply-list
            (list (hir-single (hir-form (second form) variables functions targets))) nil nil :check)
          (unless (eq destination :discard) (hir-constant nil)))
         (miricl::%%check-apply-arguments
          (hir-emit :check-apply-arguments
            (list (hir-single (hir-form (second form) variables functions targets)))
            nil (list (third form)) :check)
          (unless (eq destination :discard) (hir-constant nil)))
         (miricl::%%checked-argument
          (hir-emit :checked-argument
            (list (hir-single (hir-form (second form) variables functions targets)))
            :single (list (third form)) :read))
         (multiple-value-prog1
          (let ((value (hir-form (second form) variables functions targets
                         (if (cddr form) (and (eq destination :discard) :discard) destination))))
            (when (cddr form) (hir-body (cddr form) variables functions targets :discard))
            value))
         (block (hir-block-form form variables functions targets))
         (return-from (hir-return-from-form form variables functions targets))
         (otherwise (hir-application-form form variables functions targets destination)))))))

(defun hir-lambda (form parent variables functions targets name &optional implicit-block)
  (declare (type (or null simple-vector) parent)
           (type list variables functions targets implicit-block))
  (compiler-source-form form)
  (setq name (hir-code-name name))
  (unless (and (consp form) (eq (first form) 'lambda))
    (compiler-input-fail "lambda expression" form "expected (LAMBDA lambda-list body...)"))
  (let* ((declarations (compiler-declaration-body (cddr form)))
         (*hir-debug-level* (native-debug-level declarations *hir-debug-level*))
         (*hir-safety-level* (native-safety-level declarations *hir-safety-level*))
         (*hir-types* *hir-types*) (*hir-macro-context* *hir-macro-context*)
         (*hir-function* (make-hir-function-record name parent (second form)
                           nil nil nil nil nil nil 0 0 *hir-debug-level*
                           (native-size-policy declarations *hir-size-policy*)))
         ;; A nested lambda cannot inherit its caller's recursive authority.
         ;; Only a LABELS body supplies a binding alongside its implicit block.
         (*hir-named-definition*
           (if parent
               (and (second implicit-block) (eq *hir-unit* *hir-named-unit*)
                    (list (second implicit-block)))
               *hir-named-definition*))
         (miricl-debugger::*origin* (if (and parent miricl-debugger::*origin*)
                                        (miricl-debugger::%origin form miricl-debugger::*origin*)
                                        miricl-debugger::*origin*))
         (*hir-location* (when miricl-debugger::*origin* (hir-source-location form t)))
         (*hir-origin* form) (*hir-block* (hir-new-block)) (*hir-inline-budget* 0)
         (*hir-inline-work* 0) (*hir-inline-growth-policy* nil)
         (*hir-dynamic* (hir-new-value :dynamic *hir-function*)))
    (setf (hir-function-entry *hir-function*) *hir-block*)
    (setf (hir-block-environment *hir-block*) *hir-dynamic*)
    (setf (hir-function-environment *hir-function*) *hir-dynamic*)
    (push *hir-function* (hir-unit-functions *hir-unit*))
    (multiple-value-bind (body specials types policy extent)
        (hir-declarations declarations)
      (let* ((local variables) (index 0) (parameters (second form)) (mode :required)
             (required (or (position-if (lambda (p) (member p lambda-list-keywords)) parameters) (length parameters)))
             (end (or (position-if (lambda (p) (member p '(&rest &key &aux))) parameters) (length parameters)))
             (maximum (if (or (member '&rest parameters) (member '&key parameters))
                          -1 (- end (if (member '&optional parameters) 1 0))))
             (names nil) (key-start nil) (keys nil) (allow nil))
        (catch 'hir-path-ended
        (hir-emit :check-arguments nil nil (list required maximum) :check)
        (loop while parameters do
          (let ((parameter (pop parameters)))
            (cond
              ((eq parameter '&optional)
               (unless (eq mode :required) (error "Misplaced &OPTIONAL.")) (setq mode :optional))
              ((eq parameter '&rest)
               (unless (and (member mode '(:required :optional)) parameters) (error "Misplaced &REST."))
               (setq parameter (pop parameters))
               (when (member parameter names) (error "Duplicate parameter ~S." parameter))
               (push parameter names)
               (setq local (hir-bind-value parameter
                             (hir-emit (if (and (member parameter extent)
                                                (not (hir-special-p parameter specials)))
                                           :dynamic-rest-argument :rest-argument)
                               nil :single (list index)) local specials)
                     mode :after-rest)
               (when types (setq *hir-types* (hir-bound-type-environment parameter local types))))
              ((eq parameter '&aux)
               (when (eq mode :aux) (error "Duplicate &AUX.")) (setq mode :aux))
              ((eq parameter '&key)
               (unless (member mode '(:required :optional :after-rest)) (error "Misplaced &KEY."))
               (setq mode :key key-start index))
              ((eq parameter '&allow-other-keys)
               (unless (eq mode :key) (error "Misplaced &ALLOW-OTHER-KEYS."))
               (setq allow t))
              ((member parameter lambda-list-keywords)
               (error "HIR parameter lowering is not implemented for ~S." parameter))
              (t
               (when (eq mode :after-rest) (error "Unexpected parameter after &REST."))
               (let* ((spec (if (consp parameter) parameter (list parameter)))
                      (variable (first spec)) (supplied (and (member mode '(:optional :key)) (third spec)))
                      (present nil) (value nil) (key nil))
                 (unless (and (<= 1 (length spec) (case mode (:required 1) ((:optional :key) 3) (otherwise 2)))
                              (or (not (eq mode :required)) (symbolp parameter)))
                   (error "Malformed parameter ~S." parameter))
                 (when (eq mode :key)
                   (if (consp variable)
                       (setq key (first variable) variable (second variable))
                       (setq key (intern (symbol-name variable) "KEYWORD")))
                   (push key keys))
                 (when (and (not (eq mode :aux))
                            (or (member variable names) (and supplied (or (eq variable supplied) (member supplied names)))))
                   (error "Duplicate parameter ~S." parameter))
                 (case mode
                   (:required (setq value (hir-emit :argument nil :single (list index))))
                   ;; Function-body optimization declarations do not license
                   ;; eliding assignment checks in lambda-list initializers.
                   (:aux (let ((*hir-file-write-checks* nil))
                           (setq value (hir-single (hir-form (second spec) local functions targets)))))
                   ((:optional :key)
                    (if (and (null supplied) (null (second spec))
                             (or (eq mode :key)
                                 (not (and *hir-debug-info-enabled* (= *hir-debug-level* 3)))))
                        ;; Missing and supplied NIL have the same value when
                        ;; no supplied-p binding observes their distinction.
                        ;; At DEBUG 3 keep the optional initializer's step.
                        ;; Keep the final keyword check after all initializers.
                        (setq value (if (eq mode :key)
                                        (hir-emit :keyword-argument nil :single (list key-start key) :read)
                                        (hir-emit :argument nil :single (list index))))
                        (progn
                          ;; Keep the packet private to this activation. Presence
                          ;; is independent of the supplied argument's truth value.
                          (setq present (if (eq mode :key)
                                            (hir-emit :keyword-present nil :single (list key-start key) :read)
                                            (hir-emit :argument-present nil :single (list index) :read)))
                          (let ((yes (hir-new-block)) (no (hir-new-block)) (join (hir-new-block :multiple)))
                            (hir-terminate :branch (list present) (list yes no))
                            (setq *hir-block* yes)
                            (hir-terminate :jump
                              (list (hir-multiple
                                (if (eq mode :key)
                                    (hir-emit :keyword-argument nil :single (list key-start key) :read)
                                    (hir-emit :argument nil :single (list index))))) (list join))
                            (setq *hir-block* no)
                            (let* ((*hir-file-write-checks* nil)
                                   (default (catch 'hir-path-ended (hir-single (hir-form (second spec) local functions targets)))))
                              (unless (hir-block-terminator *hir-block*)
                                (hir-terminate :jump (list (hir-multiple default)) (list join))))
                            (setq *hir-block* join value (hir-single (first (hir-block-parameters join)))))))))
                 (setq local (hir-bind-value variable value local specials)) (push variable names)
                 (when types (setq *hir-types* (hir-bound-type-environment variable local types)))
                 (when supplied
                   ;; Both presence operations already produce T or NIL.
                   (setq local (hir-bind-value supplied present local specials))
                   (when types (setq *hir-types* (hir-bound-type-environment supplied local types)))
                   (push supplied names))
                 (when (member mode '(:required :optional)) (incf index)))))))
        ;; Match the existing source binder's detection point: initializers,
        ;; including AUX forms, precede keyword validation and the body.
        (when key-start (hir-emit :check-keywords nil nil (list key-start (nreverse keys) allow) :check))
        (when miricl-debugger::*analysis*
          (miricl-debugger::%analyze :bindings form local))
        (setq *hir-macro-context* (hir-body-declaration-base body local functions))
        (when implicit-block (setq body (list (list* 'block (first implicit-block) body))))
        (setq local (hir-shadow-specials local specials))
        (let* ((*hir-types* (hir-type-environment local types))
               (*hir-inline-policy* (hir-inline-environment functions policy))
               (*hir-size-policy* (native-size-policy declarations *hir-size-policy*))
               (value (progn (hir-declared-argument-types *hir-function* local *hir-types*)
                             (hir-body body local functions targets))))
          (unless (hir-block-terminator *hir-block*)
            (hir-terminate :return (list (hir-multiple value)) nil))))))
    (let ((references (cdr *hir-named-definition*)) (tails nil))
      (dolist (block (hir-function-blocks *hir-function*))
        (let ((last (first (hir-block-instructions block))))
          (when (and references last (eq (hir-instruction-opcode last) :call)
                     (eq last (gethash (second (hir-instruction-inputs last)) references)))
            (push block tails)))
        (setf (hir-block-instructions block) (nreverse (hir-block-instructions block))))
      (when (and tails (eq *hir-unit* *hir-named-unit*))
        (push (list *hir-function* (second implicit-block) *hir-named-definition* tails) *hir-self-calls*)))
    (setf (hir-function-blocks *hir-function*) (nreverse (hir-function-blocks *hir-function*))
          (hir-function-values *hir-function*) (nreverse (hir-function-values *hir-function*)))
    *hir-function*))

(defun hir-clear-source (unit)
  ;; Inlining needs source while lowering. Finished HIR owns semantic code;
  ;; retaining expansion environments, default forms and origin subtrees
  ;; would keep another executable AST alive behind that code.
  (dolist (function (hir-unit-functions unit))
    (setf (hir-function-parameters function)
      (mapcar (lambda (parameter)
                (if (consp parameter)
                    (if (consp (first parameter)) (list (first parameter)) (first parameter))
                    parameter))
        (hir-function-parameters function)))
    (dolist (binding (hir-function-bindings function))
      (let ((local (hir-binding-local binding)))
        (when local
          (setf (hir-local-definition local) nil (hir-local-variables local) nil
                (hir-local-functions local) nil (hir-local-targets local) nil
                (hir-local-types local) nil (hir-local-policy local) nil (hir-local-macro-context local) nil))))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (let ((origin (hir-instruction-origin instruction)))
          (setf (hir-instruction-origin instruction)
            (cond ((hir-location-p origin) origin)
                  ((and *hir-debug-sites* (gethash origin *hir-debug-sites*)) origin)
                  ((consp origin) (if (symbolp (car origin)) (car origin) 'funcall))
                  ((symbolp origin) origin) (t :literal)))))))
  unit)

(defun compile-to-hir (lambda-expression &key name global-specials)
  "Lower a lambda to object-level control/data flow without executing its body.
Unsupported special operators and parameter syntax signal an error."
  (compile-source-hir lambda-expression name global-specials nil))

(defun compile-source-hir (lambda-expression name global-specials named-definition &optional file-source-p native-only definitions)
  (declare (optimize (safety 3)))
  (let ((*compiling-evaluation* t))
    (compiler-source-form lambda-expression)
    (compiler-function-name name "function name")
    (compiler-list-length global-specials "global special variables")
    (dolist (variable global-specials) (compiler-variable-name variable "global special variable"))
    (if (fboundp 'ensure-compiler)
        (progn (ensure-compiler)
          (let* ((unit (lower-source-to-hir lambda-expression name global-specials nil named-definition
                         file-source-p (if native-only :native :hir) definitions))
                 (*hir-named-definition* named-definition))
            (optimize-hir-checked unit)))
        (lower-source-to-hir lambda-expression name global-specials nil named-definition file-source-p))))

(defun hir-refresh-predecessors (function)
  ;; Construct analysis metadata for compiler-owned or validated blocks.
  ;; This is graph maintenance, not an input-validation boundary.
  (declare (type simple-vector function))
  (dolist (block (hir-function-blocks function))
    (setf (hir-block-predecessors block) nil))
  (dolist (block (hir-function-blocks function))
    (let ((previous nil))
      (dolist (successor (hir-instruction-attributes (hir-block-terminator block)))
        (unless (eq successor previous)
          (push block (hir-block-predecessors successor)) (setq previous successor)))))
  function)

(defun hir-prune-file-write-checks (checks)
  ;; All descendants have been lowered, including deferred local functions.
  ;; A fresh source variable cell has only reads and writes unless lowering
  ;; captures it. A same-function debug site can also expose a private cell.
  (maphash
    (lambda (function candidates)
      (when (and (zerop (hir-function-debug-level function))
                 (notany (lambda (block)
                           (some (lambda (instruction)
                                   (member (hir-instruction-opcode instruction) '(:debug-step :debug-resume)))
                                 (hir-block-instructions block)))
                         (hir-function-blocks function)))
        (let ((removed (make-hash-table :test 'eq)))
          (dolist (candidate candidates)
            (let* ((binding (car candidate)) (cell (hir-binding-cell binding))
                   (producer (and cell (hir-value-producer cell))))
              (when (and (not (hir-binding-captured-p binding))
                         (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :cell-new)
                         (eq (first (hir-instruction-attributes producer)) binding))
                (let* ((primary (hir-value-producer (cdr candidate)))
                       (group (first (hir-instruction-inputs primary)))
                       (call (hir-value-producer group)))
                  (destructuring-bind (environment reference value type) (hir-instruction-inputs call)
                    (declare (ignore environment))
                    (dolist (unused (list reference type))
                      (setf (gethash unused removed) t (gethash (hir-value-producer unused) removed) t))
                    (setf (gethash group removed) t
                          ;; Keep the old call-entry observation after the RHS
                          ;; and before the cell changes. The check took one primary.
                          (hir-instruction-opcode call) :poll (hir-instruction-inputs call) nil
                          (hir-instruction-output call) nil (hir-instruction-effect call) :control
                          (hir-instruction-opcode primary) :copy (hir-instruction-inputs primary) (list value)))))))
          (when (plusp (hash-table-count removed))
            (flet ((removed-p (item) (gethash item removed)))
              (dolist (block (hir-function-blocks function))
                (setf (hir-block-instructions block) (delete-if #'removed-p (hir-block-instructions block))))
              (setf (hir-function-values function) (delete-if #'removed-p (hir-function-values function))))
            (loop with id = 0 for value in (hir-function-values function)
                  do (setf (hir-value-id value) id) (incf id)
                  finally (setf (hir-function-value-count function) id))))))
    checks))

(defun lower-source-to-hir (lambda-expression &optional name global-specials environment named-definition file-source-p tail-mode
                                                      *hir-load-definitions*)
  ;; Internal lowering stage for validated source. The full compiler follows
  ;; it with optimization; the small image emits executable HIR directly.
  ;; Bind the LOAD table afresh even for independent, reentrant lowerings.
  (let* ((*hir-unit* (make-hir-unit-record)) (*hir-specials* global-specials)
        ;; CATCH regions and LOAD templates need a private source contour.
        ;; Mapping callbacks are discovered later on verified native input.
        (*hir-native-walks*
          (when (and (eq tail-mode :native) (not file-source-p)
                     *hir-inline-small-functions* (not *hir-debug-info-enabled*))
            (list *hir-unit*)))
        (*hir-debug-level* (or (compiler-primitive 33 nil) 1)) (*hir-types* nil)
        (*hir-safety-level* (or (compiler-primitive 36 nil) 1))
        (*hir-size-policy* (or (compiler-primitive 52 nil) *hir-default-size-policy*))
        (*hir-inline-policy* nil) (*hir-inlining* nil) (*hir-function-index* nil)
        ;; This invocation owns the reference table. Reentrant source
        ;; compilation establishes its own contour before emitting HIR.
        (*hir-named-definition* named-definition)
        (*hir-named-unit* (and (or named-definition tail-mode) *hir-unit*))
        (*hir-self-calls* nil)
        ;; A reentrant COMPILE or EVAL owns no file recipes. Preserve the
        ;; cross compiler's independent target evaluation adapter.
        (*hir-load-time-evaluator*
          (and (or file-source-p (not *hir-file-values*)) *hir-load-time-evaluator*))
        (*hir-file-values* (and file-source-p *hir-file-values*))
        (*hir-file-owner* (and *hir-file-values* *hir-unit*))
        (*hir-file-write-checks* (when file-source-p (list *hir-unit*)))
        (*hir-source-path* (and (consp lambda-expression) (list lambda-expression)))
        (*hir-debug-sites* nil) (*hir-location* nil) (*hir-location-budget* 65536)
        (*hir-macro-context* (hir-import-macro-context environment nil nil)))
    (hir-lambda lambda-expression nil nil nil nil name)
    (when miricl-debugger::*analysis* (miricl-debugger::%analyze :finish))
    (setf (hir-unit-functions *hir-unit*) (nreverse (hir-unit-functions *hir-unit*)))
    (when (cdr *hir-file-write-checks*) (hir-prune-file-write-checks (cdr *hir-file-write-checks*)))
    (hir-clear-source *hir-unit*)
    (dolist (function (hir-unit-functions *hir-unit*))
      (hir-refresh-predecessors function))
    (when (and tail-mode *hir-self-calls*) (hir-self-tail-loops *hir-unit* *hir-self-calls* tail-mode))
    (when (cdr *hir-native-walks*) (hir-refresh-captures *hir-unit* (cdr *hir-native-walks*)))
    (compiler-statistic :decision-coverage/lexical-inline :measured)
    *hir-unit*))

(defun compile-module-to-hir (definitions &key (entry-points nil entriesp) (inline t) global-specials)
  "Lower a sealed group of DEFUN forms. Only ENTRY-POINTS escape the module.
The module factory returns an alist of names and functions, without installing
global definitions. Internal calls refer to this group's lexical definitions."
  (declare (optimize (safety 3)))
  (compiler-list-length definitions "module definitions")
  (when entriesp (compiler-list-length entry-points "module entry points"))
  (let ((names nil) (local nil) (*hir-inline-small-functions* (when inline t)))
    (dolist (definition definitions)
      (unless (>= (compiler-list-length definition "module definition") 3)
        (compiler-input-fail "module definition" definition "expected (DEFUN name lambda-list body...)"))
      (compiler-function-name (second definition) "module function name")
      (compiler-lambda-list (third definition)) (compiler-body (cdddr definition) t)
      (unless (and (eq (first definition) 'defun) (not (member (second definition) names :test #'equal)))
        (compiler-input-fail "module definition" definition "expected distinct DEFUN definitions"))
      (push (second definition) names) (push (cdr definition) local))
    (unless entriesp (setq entry-points (nreverse (copy-list names))))
    (dolist (name entry-points)
      (compiler-function-name name "module entry point")
      (unless (member name names :test #'equal) (error "Unknown module entry point ~S." name)))
    (let* ((grouped (and definitions (eq definitions *hir-grouped-module-definitions*)))
           (closure-list
             (cons 'list
               (mapcar (if grouped
                           (lambda (name) (list 'function name))
                           (lambda (name) (list 'cons (list 'quote name) (list 'function name))))
                       entry-points)))
           ;; Keep the scaffolding's inline declarations out of the supplied bodies.
           (body (list 'labels (nreverse local)
                   (list 'locally (if grouped '(declare (inline list)) '(declare (inline cons list)))
                     closure-list))))
      (compile-to-hir
        (list 'lambda nil
          (if grouped
              ;; Pair entry names with closures outside their lexical definitions.
              (list 'map '(quote list) '(function cons)
                    (list 'quote (coerce entry-points 'simple-vector)) body)
              body))
        :global-specials global-specials))))

(defparameter *hir-instruction-shapes*
  ;; Validation consults this fixed opcode grammar for every instruction.
  ;; Build its index once; graph-dependent validation tables remain fresh.
  (let ((table (make-hash-table :test 'eq)))
    (dolist (shape '((:constant 0 0 1 1) (:argument 0 0 1 1) (:rest-argument 0 0 1 1)
                      (:dynamic-rest-argument 0 0 1 1)
                      (:argument-present 0 0 1 1) (:keyword-present 0 0 2 2)
                      (:keyword-argument 0 0 2 2) (:check-keywords 0 0 3 3)
                      (:check-arguments 0 0 2 2) (:check-apply-arguments 1 1 1 1)
                      (:check-apply-list 1 1 0 0) (:checked-argument 1 1 1 1)
                      (:truth 1 1 0 0) (:function-reference 0 0 1 2)
                      (:block-enter 1 1 1 1) (:block-environment 1 1 1 1)
                      (:global-read 1 1 1 1) (:global-write 2 2 1 1) (:dynamic-bind 2 2 1 1)
                      (:environment-restore 1 1 0 0) (:poll 0 0 0 0) (:values 0 nil 0 0) (:values-list 1 1 0 0)
                      (:list 0 nil 0 0) (:value-ref 1 1 1 1) (:cell-new 1 1 1 1)
                      (:cell-read 1 1 0 0) (:cell-write 2 2 0 0) (:primary 1 1 0 0) (:copy 1 1 0 0)
                      (:call 2 nil 0 1) (:control-call 4 nil 1 1) (:restart-signal 2 nil 1 1)
                      (:multiple-value-call 2 nil 0 0) (:capture 0 0 2 2) (:closure 0 nil 1 1)
                      (:branch 1 1 2 2) (:jump 0 1 1 1) (:return 1 1 0 0)
                      (:block-return 2 3 0 1) (:throw 3 3 0 0) (:unreachable 0 0 0 0)
                      (:debug-step 0 0 1 1) (:debug-resume 0 0 1 1)))
      (setf (gethash (first shape) table) shape))
    table))

(defun validate-hir-shapes (unit)
  (declare (optimize (safety 3)))
  (unless (%hir-unit-p unit) (compiler-input-fail "HIR unit" unit "expected an HIR-UNIT"))
  (let* ((functions (hir-unit-functions unit))
         (count (compiler-list-length functions "HIR function list"))
         (owners (make-hash-table :test 'eq)) (producers (make-hash-table :test 'eq))
         (value-owners (make-hash-table :test 'eq)) (block-owners (make-hash-table :test 'eq))
         (types-checked (make-hash-table :test 'eq)) (debug-sites (make-hash-table :test 'eq))
         (locations nil)
         (shapes *hir-instruction-shapes*))
    (declare (type hash-table shapes))
    (dolist (function functions)
      (unless (%hir-function-p function)
        (compiler-input-fail "HIR function" function "invalid function record"))
      (when (gethash function owners)
        (compiler-input-fail "HIR function list" function "duplicate function"))
      (setf (gethash function owners) t (gethash function producers) function))
    (dolist (function functions)
      (let ((values (compiler-list-length (hir-function-values function) "HIR values"))
            (blocks (compiler-list-length (hir-function-blocks function) "HIR blocks")))
        (unless (and (typep (hir-function-value-count function) '(unsigned-byte 32))
                     (= (hir-function-value-count function) values)
                     (typep (hir-function-block-count function) '(unsigned-byte 32))
                     (= (hir-function-block-count function) blocks)
                     (typep (hir-function-debug-level function) '(integer 0 3))
                     (typep (hir-function-optimization-policy function) '(integer 0 63)))
          (compiler-input-fail "HIR function" function "invalid counts, debug level or optimization policy")))
      (dolist (item (hir-function-values function))
        (unless (%hir-value-p item) (compiler-input-fail "HIR value" item "invalid value record"))
        (when (gethash item value-owners) (compiler-input-fail "HIR value" item "duplicate value"))
        (unless (and (eq (hir-value-owner item) function)
                     (typep (hir-value-id item) '(unsigned-byte 32))
                     (member (hir-value-kind item) '(:single :multiple :dynamic)))
          (compiler-input-fail "HIR value" item "invalid value record, owner, ID or kind"))
        (setf (gethash item value-owners) function))
      (dolist (block (hir-function-blocks function))
        (unless (%hir-block-p block) (compiler-input-fail "HIR block" block "invalid block record"))
        (when (gethash block block-owners) (compiler-input-fail "HIR block" block "duplicate block"))
        (setf (gethash block block-owners) function)))
    (labels
        ((value (object)
           ;; Registration checked each canonical record once. Repeated
           ;; operands need only prove membership in this validation's table;
           ;; no certificate survives the call or a later client mutation.
           (unless (gethash object value-owners)
             (compiler-input-fail "HIR value" object "invalid value record, owner, ID or kind")))
         (binding (object)
           (unless (and (%hir-binding-p object) (gethash (hir-binding-owner object) owners))
             (compiler-input-fail "HIR binding" object "invalid binding record or owner"))
           (when (hir-binding-cell object) (value (hir-binding-cell object)))
           (when (and (hir-binding-cell object)
                      (not (eq (hir-value-owner (hir-binding-cell object)) (hir-binding-owner object))))
             (compiler-input-fail "HIR binding" object "cell belongs to another function"))
           (unless (or (hir-binding-special-p object) (hir-binding-cell object))
             (compiler-input-fail "HIR binding" object "lexical binding has no cell"))
           (when (hir-binding-local object)
             (unless (%hir-local-p (hir-binding-local object))
               (compiler-input-fail "HIR local function" (hir-binding-local object) "invalid local-function record"))
             (let ((function (hir-local-function (hir-binding-local object))))
               (when (and function (not (gethash function owners)))
                 (compiler-input-fail "HIR local function" function "function does not belong to this unit")))))
         (target (object)
           (unless (and (%hir-target-p object) (gethash (hir-target-owner object) owners)
                        (eq (gethash (hir-target-block object) block-owners) (hir-target-owner object)))
             (compiler-input-fail "HIR target" object "invalid target record, owner or block"))
           (value (hir-target-token object))
           (unless (eq (hir-value-owner (hir-target-token object)) (hir-target-owner object))
             (compiler-input-fail "HIR target" object "token belongs to another function")))
         (capture-identity (object)
           (cond ((%hir-binding-p object)
                  (binding object)
                  (unless (hir-binding-captured-p object)
                    (compiler-input-fail "HIR capture" object "captured binding is not marked captured")))
                 ((%hir-target-p object) (target object))
                 (t (compiler-input-fail "HIR capture" object "expected a binding or control target"))))
         (debug-site (site)
           (unless (and (%hir-debug-site-p site) (gethash (hir-debug-site-owner site) owners)
                        (typep (hir-debug-site-kind site) '(integer 0 2))
                        (symbolp (hir-debug-site-operator site)))
             (compiler-input-fail "HIR debug site" site "invalid site record or owner"))
           (unless (gethash site debug-sites)
             (setf (gethash site debug-sites) t)
             (when (hir-debug-site-value site)
               (value (hir-debug-site-value site))
               (unless (eq (hir-value-owner (hir-debug-site-value site)) (hir-debug-site-owner site))
                 (compiler-input-fail "HIR debug site" site "value belongs to another function")))
             (dolist (environment (list (hir-debug-site-variables site) (hir-debug-site-functions site)
                                      (hir-debug-site-targets site) (hir-debug-site-types site)))
               (compiler-list-length environment "HIR debug environment")
               (dolist (entry environment)
                 (unless (consp entry) (compiler-input-fail "HIR debug environment" entry "expected an environment entry"))))
             (dolist (entry (hir-debug-site-variables site))
               (compiler-variable-name (car entry) "HIR debug variable") (binding (cdr entry)))
             (dolist (entry (hir-debug-site-functions site))
               (compiler-function-name (car entry) "HIR debug function") (binding (cdr entry)))
             (dolist (entry (hir-debug-site-targets site)) (target (cdr entry)))
             (compiler-list-length (hir-debug-site-macros site) "HIR debug macros")
             (dolist (entry (hir-debug-site-macros site))
               (unless (and (= (compiler-list-length entry "HIR debug macro") 4)
                            (member (first entry) '(9 10)) (symbolp (second entry))
                            (or (= (first entry) 9) (functionp (third entry))))
                 (compiler-input-fail "HIR debug macro" entry "invalid macro binding")))
             (dolist (entry (hir-debug-site-types site))
               (unless (symbolp (car entry)) (binding (car entry)))
               (compiler-type-specifier (cdr entry) types-checked))))
         (instruction (object function)
           (unless (%hir-instruction-p object)
             (compiler-input-fail "HIR instruction" object "invalid instruction record"))
           (when (gethash object producers)
             (compiler-input-fail "HIR instruction" object "duplicate instruction placement"))
           (setf (gethash object producers) function)
           (let ((origin (hir-instruction-origin object)))
             (when (and (consp origin) (eq (car origin) 'hir-location))
               (unless (and (hir-location-p origin) (eq (second origin) function))
                 (compiler-input-fail "HIR source location" origin "invalid record or owner"))
               (unless locations (setq locations (make-hash-table :test 'eq)))
               (unless (gethash origin locations)
                 (let* ((entry (cddr origin))
                        (flags (and (plusp (length entry)) (svref entry 0)))
                        (level (and (integerp flags) (logand flags 3))))
                   (copy-location-entry entry (eql level 0))
                   (when (> level (hir-function-debug-level function))
                     (compiler-input-fail "HIR source location" origin "exceeds function debug level"))
                   (setf (gethash origin locations) t)))))
           (let* ((opcode (hir-instruction-opcode object))
                  (inputs (hir-instruction-inputs object)) (attributes (hir-instruction-attributes object))
                  (n (compiler-list-length inputs "HIR instruction operands"))
                  (a (compiler-list-length attributes "HIR instruction attributes"))
                  (shape (gethash opcode shapes)))
             (unless (and shape (>= n (second shape)) (or (null (third shape)) (<= n (third shape)))
                          (<= (fourth shape) a (fifth shape))
                          (typep (hir-instruction-safety-level object) '(integer 0 3)))
               (compiler-input-fail "HIR instruction" (list opcode (hir-instruction-origin object))
                 "unknown opcode or invalid operand/attribute count or safety level"))
             (dolist (input inputs) (value input))
             (when (hir-instruction-output object)
               (let ((output (hir-instruction-output object)))
                 (value output)
                 (unless (and (eq (hir-value-owner output) function) (eq (hir-value-producer output) object))
                   (compiler-input-fail "HIR instruction output" output "output has the wrong owner or producer"))))
             ;; Value-group representation is an executable IR contract, not
             ;; a client assertion usable as a cardinality certificate.
             (when (member opcode '(:values :call :multiple-value-call :control-call :restart-signal))
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (hir-instruction-output object)) :multiple))
                 (compiler-input-fail "HIR value group" opcode "instruction must produce a multiple-value group")))
             (when (eq opcode :values)
               (unless (every (lambda (input) (eq (hir-value-kind input) :single)) inputs)
                 (compiler-input-fail "HIR value group" opcode "VALUES operands must be single values")))
             (when (member opcode '(:primary :value-ref))
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (hir-instruction-output object)) :single)
                            (eq (hir-value-kind (first inputs)) :multiple))
                 (compiler-input-fail "HIR value group" opcode "extraction requires a multiple-value input and single-value output")))
             (when (eq opcode :return)
               (unless (eq (hir-value-kind (first inputs)) :multiple)
                 (compiler-input-fail "HIR value group" opcode "return requires a multiple-value group")))
             (when (eq opcode :poll)
               (unless (and (null (hir-instruction-output object)) (eq (hir-instruction-effect object) :control))
                 (compiler-input-fail "HIR poll" object "poll requires a control effect and no output")))
             (when (eq opcode :copy)
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (first inputs)) :single)
                            (eq (hir-value-kind (hir-instruction-output object)) :single))
                 (compiler-input-fail "HIR copy" object "copy requires single-value operands")))
             (when (eq opcode :dynamic-rest-argument)
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (hir-instruction-output object)) :single))
                 (compiler-input-fail "HIR dynamic rest" object "requires a single-value output")))
             (when (member opcode '(:dynamic-bind :block-enter :block-environment))
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (hir-instruction-output object)) :dynamic))
                 (compiler-input-fail "HIR environment" opcode "instruction must produce a dynamic environment or control token")))
             (case opcode
               (:call
                (unless (or (null attributes) (equal attributes '(:speed)))
                  (compiler-input-fail "HIR call policy" attributes "invalid policy for these call operands")))
               ((:argument :rest-argument :dynamic-rest-argument :argument-present :check-apply-arguments :checked-argument :value-ref :capture)
                (unless (typep (first attributes) '(unsigned-byte 31))
                  (compiler-input-fail "HIR index" attributes "expected a nonnegative 31-bit index")))
               ((:keyword-present :keyword-argument :check-keywords)
                (unless (typep (first attributes) '(unsigned-byte 31))
                  (compiler-input-fail "HIR keyword start" attributes "expected a nonnegative 31-bit index"))
                (if (eq opcode :check-keywords)
                    (progn
                      (compiler-list-length (second attributes) "HIR allowed keywords")
                      (unless (and (every #'symbolp (second attributes))
                                   (member (third attributes) '(nil t)))
                        (compiler-input-fail "HIR keyword check" attributes "expected symbol keys and a boolean allowance")))
                    (unless (symbolp (second attributes))
                      (compiler-input-fail "HIR keyword name" attributes "expected a symbol"))))
               (:check-arguments
                (when (hir-instruction-output object)
                  (compiler-input-fail "HIR arity" object "argument count check must have no output"))
                (unless (and (typep (first attributes) '(unsigned-byte 31))
                             (integerp (second attributes))
                             (or (= (second attributes) -1) (<= (first attributes) (second attributes) #x7fffffff)))
                  (compiler-input-fail "HIR arity" attributes "invalid argument count limits")))
               (:function-reference (compiler-function-name (first attributes) "HIR function name"))
               ((:global-read :global-write :dynamic-bind)
                (unless (symbolp (first attributes))
                  (compiler-input-fail "HIR variable" attributes "expected a symbol")))
               (:cell-new (binding (first attributes)))
               ((:block-enter :block-environment) (target (first attributes)))
               (:closure
                (unless (gethash (first attributes) owners)
                  (compiler-input-fail "HIR closure" attributes "function does not belong to this unit"))
                (unless (= n (compiler-list-length (hir-function-captures (first attributes)) "HIR captures"))
                  (compiler-input-fail "HIR closure" object "operand count does not match the function's captures")))
               (:debug-step (debug-site (first attributes)))
               (:debug-resume (when (first attributes) (debug-site (first attributes))))
               ((:control-call :restart-signal)
                (unless (hir-control-shape-p opcode (first attributes) n)
                  (compiler-input-fail "HIR control operation" attributes "invalid mode or operands"))))
             (when (member opcode '(:argument-present :keyword-present :keyword-argument :check-keywords))
               (unless (if (eq opcode :check-keywords)
                           (and (null (hir-instruction-output object))
                                (eq (hir-instruction-effect object) :check))
                           (and (hir-instruction-output object)
                                (eq (hir-value-kind (hir-instruction-output object)) :single)
                                (eq (hir-instruction-effect object) :read)))
                 (compiler-input-fail "HIR argument operation" object "invalid output kind or effect")))
             (when (eq opcode :capture)
               (capture-identity (second attributes))
               (unless (and (hir-instruction-output object)
                            (eq (hir-value-kind (hir-instruction-output object))
                                (if (%hir-binding-p (second attributes)) :single :dynamic)))
                 (compiler-input-fail "HIR capture" object "capture must produce a single value or control token"))
               (unless (and (< (first attributes) (length (hir-function-captures function)))
                            (eq (second attributes) (nth (first attributes) (hir-function-captures function))))
                 (compiler-input-fail "HIR capture" object "index and identity do not match the function's captures")))
             (when (member opcode '(:branch :jump :block-return))
               (dolist (block attributes)
                 (unless (%hir-block-p block)
                   (compiler-input-fail "HIR successor" block "invalid block record")))))))
      (dolist (function functions)
        (compiler-list-length (hir-function-bindings function) "HIR bindings")
        (compiler-list-length (hir-function-captures function) "HIR captures")
        (compiler-lambda-list (hir-function-parameters function))
        (let ((parent function) (depth 0))
          (loop while parent do
            (unless (gethash parent owners)
              (compiler-input-fail "HIR parent" parent "parent does not belong to this unit"))
            (when (> (incf depth) count)
              (compiler-input-fail "HIR parent" function "circular function-parent chain"))
            (setq parent (hir-function-parent parent))))
        (dolist (item (hir-function-values function))
          (value item)
          (unless (eq (hir-value-type item) t)
            (compiler-type-specifier (hir-value-type item) types-checked))
          (unless (member (hir-value-declaration item) '(nil fixnum))
            (compiler-input-fail "HIR declaration" (hir-value-declaration item) "invalid declared snapshot hint"))
          (unless (or (%hir-instruction-p (hir-value-producer item))
                      (%hir-block-p (hir-value-producer item))
                      (gethash (hir-value-producer item) owners))
            (compiler-input-fail "HIR producer" (hir-value-producer item) "invalid value producer")))
        (let ((environment (hir-function-environment function)))
          (value environment)
          (unless (and (eq (hir-value-owner environment) function)
                       (eq (hir-value-producer environment) function)
                       (eq (hir-value-kind environment) :dynamic))
            (compiler-input-fail "HIR environment" environment "expected this function's incoming environment")))
        (dolist (item (hir-function-bindings function)) (binding item))
        (dolist (item (hir-function-captures function)) (capture-identity item))
        (unless (member (hir-function-entry function) (hir-function-blocks function) :test #'eq)
          (compiler-input-fail "HIR entry block" function "entry does not belong to this function"))
        (dolist (block (hir-function-blocks function))
          (unless (and (%hir-block-p block) (typep (hir-block-id block) '(unsigned-byte 32)))
            (compiler-input-fail "HIR block" block "invalid block record or ID"))
          (compiler-list-length (hir-block-parameters block) "HIR block parameters")
          (compiler-list-length (hir-block-instructions block) "HIR block instructions")
          (dolist (parameter (hir-block-parameters block))
            (value parameter)
            (when (gethash parameter producers)
              (compiler-input-fail "HIR block parameter" parameter "duplicate block parameter"))
            (setf (gethash parameter producers) block)
            (unless (and (eq (hir-value-owner parameter) function) (eq (hir-value-producer parameter) block))
              (compiler-input-fail "HIR block parameter" parameter "parameter has the wrong owner or producer")))
          (when (hir-block-environment block)
            (value (hir-block-environment block))
            (unless (eq (hir-value-owner (hir-block-environment block)) function)
              (compiler-input-fail "HIR block environment" block "environment belongs to another function")))
          (setf (gethash block producers) function)
          (dolist (op (hir-block-instructions block)) (instruction op function))
          (instruction (hir-block-terminator block) function))))
    (maphash (lambda (site present)
               (declare (ignore present))
               (loop with owner = (hir-debug-site-owner site)
                     for parent = site then (hir-debug-site-parent parent)
                     for depth from 0 while parent do
                 (unless (and (gethash parent debug-sites) (eq (hir-debug-site-owner parent) owner)
                              (< depth (hash-table-count debug-sites)))
                   (compiler-input-fail "HIR debug ancestry" site "invalid or circular parent chain")))) debug-sites)
    (dolist (function functions)
      (dolist (item (hir-function-values function))
        (let ((producer (hir-value-producer item)))
          (unless (and (eq (gethash producer producers) (hir-value-owner item))
                       (cond ((%hir-instruction-p producer) (eq (hir-instruction-output producer) item))
                             ((%hir-block-p producer) (eq (gethash item producers) producer))
                             (t (eq item (hir-function-environment function)))))
            (compiler-input-fail "HIR producer" producer "producer is detached from the unit or does not produce this value"))))))
  t)

(defun verify-hir (unit)
  "Validate the structure and control flow of UNIT, refresh predecessors and return T."
  (declare (optimize (safety 3)))
  (validate-hir-shapes unit)
  (verify-hir-contents unit)
  (dolist (function (hir-unit-functions unit)) (hir-refresh-predecessors function))
  t)

(defun hir-lexical-identity (value)
  (let ((producer (hir-value-producer value)))
    (when (%hir-instruction-p producer)
      (case (hir-instruction-opcode producer)
        ((:cell-new :block-enter) (first (hir-instruction-attributes producer)))
        (:capture (second (hir-instruction-attributes producer)))))))

(defun hir-binding-allocation (binding)
  ;; Inference follows the descriptor to its defining cell even when a
  ;; closure supplies another compatible binding for that slot.
  (let* ((cell (hir-binding-cell binding)) (producer (and cell (hir-value-producer cell))))
    (unless (and (%hir-instruction-p producer) (eq :cell-new (hir-instruction-opcode producer))
                 (eq (hir-value-kind cell) :single) (eq binding (first (hir-instruction-attributes producer))))
      (compiler-input-fail "HIR binding" binding "invalid lexical cell allocation"))
    producer))

(defun verify-hir-contents (unit)
  ;; Only VERIFY-HIR calls this kernel, after validating every record shape,
  ;; list spine, ownership field and allocation count. Keep the semantic
  ;; checks below, including checking IDs before indexing the value vector.
  (declare (type hir-unit unit))
  (dolist (function (hir-unit-functions unit))
    (let ((blocks (hir-function-blocks function)) (index (make-hash-table :test 'eq)) (id 0)
          (values (make-array (hir-function-value-count function) :initial-element nil)) (count 0))
      (declare (type simple-vector function values) (type hash-table index)
               (type fixnum id count) (type list blocks))
      ;; Indexed analyses require unique dense IDs owned by this function.
      ;; Check the canonical value identity as well as its numeric index.
      (dolist (value (hir-function-values function))
        (unless (and (%hir-value-p value) (eq (hir-value-owner value) function)
                     (integerp (hir-value-id value)) (<= 0 (hir-value-id value))
                     (< (hir-value-id value) (length values))
                     (null (aref values (hir-value-id value))))
          (error "HIR value IDs must be unique, dense and owned by their function."))
        (setf (aref values (hir-value-id value)) value) (incf count))
      (unless (= count (length values)) (error "HIR value count does not match its values."))
      ;; Bindings and blocks have disjoint record keys. Check both directions
      ;; of the allocation map before a backend indexes locals by value ID.
      (dolist (binding (hir-function-bindings function))
        (when (hir-binding-cell binding)
          (unless (eq (hir-binding-owner binding) function)
            (compiler-input-fail "HIR binding" binding "listed in the wrong function"))
          (setf (gethash binding index) (hir-binding-allocation binding))))
      (dolist (slot (hir-function-captures function))
        (when (%hir-binding-p slot) (hir-binding-allocation slot)))
      (dolist (block blocks)
        (unless (= (hir-block-id block) id)
          (compiler-input-fail "HIR block ID" block "block IDs must be dense and ordered"))
        (incf id) (setf (gethash block index) t))
      (dolist (block blocks)
        (unless (hir-block-terminator block) (error "Unterminated HIR block."))
        (dolist (instruction (append (hir-block-instructions block) (list (hir-block-terminator block))))
          (case (hir-instruction-opcode instruction)
            (:cell-new
             (unless (eq instruction (gethash (first (hir-instruction-attributes instruction)) index))
               (compiler-input-fail "HIR cell" instruction "allocation does not match its binding")))
            (:cell-write
             (let ((binding (hir-lexical-identity (first (hir-instruction-inputs instruction)))))
               (unless (and (%hir-binding-p binding) (hir-binding-assigned-p binding))
                 (compiler-input-fail "HIR cell write" instruction "requires a binding marked assigned"))))
            (:closure
             ;; Check every forwarding hop. Mutable captures share a cell,
             ;; immutable captures can carry the value directly. A control
             ;; token denotes the specific landing block used by inference.
             (loop for slot in (hir-function-captures (first (hir-instruction-attributes instruction)))
                   for input in (hir-instruction-inputs instruction)
                   for actual = (hir-lexical-identity input) do
               (unless (if (%hir-binding-p slot)
                           (and (%hir-binding-p actual) (hir-binding-captured-p actual)
                                (eq (null (hir-binding-assigned-p actual)) (null (hir-binding-assigned-p slot))))
                           (and (eq actual slot) (hir-target-captured-p slot)))
                 (compiler-input-fail "HIR closure" input "incompatible capture storage")))))
          (dolist (input (if (hir-instruction-output instruction)
                            (cons (hir-instruction-output instruction) (hir-instruction-inputs instruction))
                            (hir-instruction-inputs instruction)))
            (unless (and (%hir-value-p input) (eq (hir-value-owner input) function)
                         (integerp (hir-value-id input)) (<= 0 (hir-value-id input))
                         (< (hir-value-id input) (length values))
                         (eq input (aref values (hir-value-id input))))
              (error "HIR operand crosses function boundaries without a capture."))))
        (let* ((terminator (hir-block-terminator block)) (opcode (hir-instruction-opcode terminator))
               (successors (hir-instruction-attributes terminator)))
          (unless (member opcode '(:branch :jump :return :block-return :throw :unreachable)) (error "Invalid HIR terminator."))
          (dolist (successor successors)
            (unless (gethash successor index) (error "HIR edge crosses function boundaries.")))
          (case opcode
            (:branch (unless (and (= (length successors) 2)
                                  (every (lambda (target) (null (hir-block-parameters target))) successors)
                                  (eq (hir-value-kind (first (hir-instruction-inputs terminator))) :single))
                       (error "Invalid HIR conditional.")))
            ((:jump :block-return)
             (when successors
               ;; The second BLOCK-RETURN input is the token. Only the third
               ;; can supply the value group to the local successor.
               (let* ((inputs (hir-instruction-inputs terminator))
                      (incoming (if (eq opcode :jump) (first inputs) (third inputs)))
                      (parameters (hir-block-parameters (first successors))))
                 (unless (and (= (length successors) 1)
                              (if (and (eq opcode :jump) (null inputs))
                                  (null parameters)
                                  (and incoming (= (length parameters) 1)
                                       (eq (hir-value-kind (first parameters)) :multiple)
                                       (eq (hir-value-kind incoming) :multiple))))
                   (compiler-input-fail "HIR block arguments" opcode
                     "successor parameters and incoming values must be multiple-value groups"))))))))))
  t)
