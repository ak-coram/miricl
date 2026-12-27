;;;; Scoped, one-shot continuations at explicit sites in a direct producer.
(in-package #:miricl-core)

;; The runtime issues fresh, empty objects and checks their identity against
;; the innermost scope of the running thread. Copies have no authority.
(defstruct prompt)
(defstruct continuation)
(defparameter *prompt-template* (make-prompt))
(defparameter *continuation-template* (make-continuation))
(defstruct prompt-frame body handler receiver request cleanups)
(defvar *prompt-frame* nil)
(defvar *prompt-bindings* nil)
(defvar *prompt-rejection-hook* nil)

(define-condition prompt-control-error (control-error) ()
  (:report (lambda (c stream)
             (declare (ignore c))
             (write-string "Inactive prompt, blocked suspension or unavailable resumption." stream))))

(defun %prompt-reject (&optional datum expected)
  ;; Language adapters can translate misuse at its origin. Keep their hook
  ;; out of user code, where the same conditions can arise independently.
  (when *prompt-rejection-hook*
    (funcall *prompt-rejection-hook* (if expected :type :control)))
  (if expected
      (error 'type-error :datum datum :expected-type expected)
      (error 'prompt-control-error)))

(defun %prompt-protect (thunk cleanup)
  ;; Only tail regions participate. Their cleanup belongs to the prompt
  ;; until the last receiver completes or a handler abandons the segment.
  (if *prompt-frame*
      (let ((bindings *prompt-bindings*))
        (push (if bindings (lambda () (funcall bindings cleanup)) cleanup)
              (prompt-frame-cleanups *prompt-frame*))
        (funcall thunk))
      (unwind-protect (funcall thunk) (funcall cleanup))))

(defun %prompt-retire (frame)
  (let ((*prompt-frame* nil) (*prompt-rejection-hook* nil)
        (cleanups (prompt-frame-cleanups frame)))
    (when cleanups
      (setf (prompt-frame-cleanups frame) (cdr cleanups))
      (unwind-protect (funcall (car cleanups))
        (%prompt-retire frame)))))

(defun %prompt-drive (frame function input)
  (let* ((*prompt-rejection-hook* nil) (*prompt-bindings* nil)
         (results (multiple-value-list (funcall function input))))
    (if (prompt-frame-receiver frame)
        (miricl-threads::%thread 21
          (lambda (handle)
            (funcall (prompt-frame-handler frame) handle (prompt-frame-request frame)))
          (cons frame *continuation-template*))
        (values-list results))))

(defun miricl::call-with-continuation-prompt (body handler)
  "Call BODY with a fresh prompt. HANDLER receives each one-shot handle and
request. Return all values of the body or of the handler that replaces it."
  (unless (functionp body) (%prompt-reject body 'function))
  (unless (functionp handler) (%prompt-reject handler 'function))
  (let ((frame (make-prompt-frame :body body :handler handler)))
    (miricl-threads::%thread 20
      (lambda (prompt)
        (let ((*prompt-frame* frame))
          (unwind-protect (%prompt-drive frame body prompt)
            (%prompt-retire frame))))
      (cons frame *prompt-template*))))

(defun miricl::resume-continuation (handle &rest values)
  "Consume HANDLE in its handler on the owning thread. Supply exactly VALUES
to the suspended call and return all results of the resumed computation."
  (unless (continuation-p handle) (%prompt-reject handle 'continuation))
  (let ((frame *prompt-frame*) (receiver nil) (input (copy-list values)))
    ;; Establish cleanup first. Validate before the runtime consumes the
    ;; handle and move the receiver before restoring the interrupt mask.
    (unwind-protect
         (progn
           (miricl-threads:without-interrupts
             (when (and (prompt-frame-p frame)
                        (functionp (prompt-frame-receiver frame))
                        (miricl-threads::%thread 23 handle frame))
               (setf receiver (prompt-frame-receiver frame)
                     (prompt-frame-receiver frame) nil
                     (prompt-frame-request frame) nil)))
           (unless receiver (%prompt-reject))
           (%prompt-drive frame receiver input))
      (when receiver (%prompt-retire frame)))))

(defun miricl::suspend-to-prompt (prompt request)
  "Offer REQUEST to the handler at a participating PROMPT-BODY site.
Suspension through an unsupported caller signals CONTROL-ERROR."
  ;; Only the lowered call has a receiver. A dynamic binding must never
  ;; turn an ordinary caller into a participating suspension site.
  (declare (ignore request))
  (unless (prompt-p prompt) (%prompt-reject prompt 'prompt))
  (%prompt-reject))

(defparameter *prompt-suspend* #'miricl::suspend-to-prompt)

(defun %prompt-park (prompt request receiver &optional (entry #'miricl::suspend-to-prompt))
  ;; A shadowing or replacement function gets an ordinary call. Evaluate
  ;; all user operands before making the private receiver available.
  (unless (eq entry *prompt-suspend*)
    (return-from %prompt-park
      (funcall receiver (multiple-value-list (funcall entry prompt request)))))
  (let* ((frame *prompt-frame*) (bindings *prompt-bindings*)
         (next (if bindings
                   (lambda (input)
                     (let ((*prompt-bindings* bindings))
                       (funcall bindings (lambda () (funcall receiver input)))))
                   receiver)))
    (unless (miricl-threads:without-interrupts
              (when (and (miricl-threads::%thread 22 prompt frame)
                         (null (prompt-frame-body frame))
                         (null (prompt-frame-receiver frame)))
                (setf (prompt-frame-request frame) request
                      (prompt-frame-receiver frame) next)))
      (funcall entry prompt request))))

(defun %prompt-enter (body prompt)
  ;; A wrapper or a recursive invocation of the same closure cannot
  ;; represent the caller's continuation. Admit only the direct call.
  (miricl-threads:without-interrupts
    (when (and (miricl-threads::%thread 22 prompt *prompt-frame*)
               (eq body (prompt-frame-body *prompt-frame*)))
      (setf (prompt-frame-body *prompt-frame*) nil)
      *prompt-frame*)))

(defun %prompt-bind (binding thunk)
  (let* ((outer *prompt-bindings*)
         (*prompt-bindings* (if outer
                                (lambda (fn) (funcall outer (lambda () (funcall binding fn))))
                                binding)))
    (funcall binding thunk)))

(defmacro miricl::with-prompt-binding ((name initial) &body body)
  "Bind NAME specially to INITIAL and carry its value across suspension.
SETQ updates survive reentry. The binding must remain bound."
  (miricl-compiler::compiler-variable-name name "WITH-PROMPT-BINDING")
  (let ((cell (gensym)) (thunk (gensym))
        (special (list 'declare (list 'special name))))
    (list 'let (list (list cell initial))
      (list '%prompt-bind
        (list 'lambda (list thunk)
          (list 'let (list (list name cell)) special
            (list 'unwind-protect (list 'funcall thunk) (list 'setq cell name))))
        (list* 'lambda nil special body)))))

(defparameter *prompt-binding-macro* (macro-function 'miricl::with-prompt-binding))

(defun %prompt-site-p (form)
  (when (consp form)
    (let ((args (cond ((eq (car form) 'miricl::suspend-to-prompt) (cdr form))
                      ((and (eq (car form) 'funcall) (consp (cdr form))
                            (equal (second form) '(function miricl::suspend-to-prompt)))
                       (cddr form)))))
      (and (consp args) (consp (cdr args)) (null (cddr args))))))

(defun %prompt-binding (form)
  ;; A dynamic LET would exit before the receiver runs. Declarations may
  ;; introduce one, so only split declaration-free lexical bindings.
  (let ((bindings (second form)))
    (when (and (consp bindings) (null (cdr bindings)))
      (let ((binding (car bindings)))
        (and (consp binding) (consp (cdr binding))
             (null (cddr binding)) (%prompt-site-p (second binding))
             ;; A handler may abandon the receiver before LET runs.
             (miricl-compiler::compiler-variable-name (first binding) "PROMPT-BODY LET" binding)
             (not (miricl-compiler::compiler-primitive 18 (first binding)))
             (not (and (consp (third form)) (eq (car (third form)) 'declare)))
             binding)))))

(defun %prompt-call (site receiver)
  (if (eq (car site) 'funcall)
      ;; FUNCALL evaluates the function expression before its operands.
      (let ((entry (gensym)))
        (list 'let (list (list entry (second site)))
          (list '%prompt-park (third site) (fourth site) receiver entry)))
      (list '%prompt-park (second site) (third site) receiver
            '(function miricl::suspend-to-prompt))))

(defun %prompt-lower (forms binding-p)
  ;; Follow only the tail path. Build receivers from inside out so long
  ;; sequences of suspension sites need no recursion or repeated scans.
  (let ((seen (make-hash-table :test 'eq)) (path nil) (body nil))
    (loop
      (miricl-compiler::compiler-list-length forms "PROMPT-BODY")
      (loop while (cdr forms) do
        (let ((form (pop forms)))
          (push (cons (if (%prompt-site-p form) :discard :ordinary) form) path)))
      (let* ((form (car forms)) (operator (and (consp form) (car form))))
        (when (consp form)
          (when (gethash form seen)
            (miricl-compiler::compiler-input-fail "PROMPT-BODY" form "circular body syntax"))
          (setf (gethash form seen) t)
          (miricl-compiler::compiler-list-length form "PROMPT-BODY expression"))
        (let ((binding (and (eq operator 'let) (%prompt-binding form))))
          (cond
            (binding (push (cons :let binding) path) (setq forms (cddr form)))
            ((eq operator 'progn) (setq forms (cdr form)))
            ((and (eq operator 'unwind-protect) (cdr form))
             (push (cons :protect (cddr form)) path) (setq forms (list (second form))))
            ((and binding-p (eq operator 'miricl::with-prompt-binding) (cdr form))
             (push (cons :bind (second form)) path) (setq forms (cddr form)))
            (t (setq body (list (if (%prompt-site-p form)
                                    (%prompt-call form '(function values-list))
                                    form)))
               (return))))))
    (dolist (step path (cons 'progn body))
      (let ((part (cdr step)))
        (case (car step)
          (:ordinary (push part body))
          (:protect (setq body (list (list '%prompt-protect (list* 'lambda nil body)
                                       (list* 'lambda nil part)))))
          (:bind (setq body (list (list* 'miricl::with-prompt-binding part body))))
          (otherwise
           (let* ((input (gensym)) (binding (eq (car step) :let))
                  (receiver
                    (if binding
                        (list 'lambda (list input)
                          (list* 'let (list (list (first part) (list 'car input))) body))
                        (list* 'lambda (list input) (list 'declare (list 'ignore input)) body))))
             (setq body (list (%prompt-call (if binding (second part) part) receiver))))))))))

(defmacro miricl::prompt-body ((prompt) &body forms &environment environment)
  "Make a direct producer function. A literal SUSPEND-TO-PROMPT or
FUNCALL of #'SUSPEND-TO-PROMPT can be discarded, returned or used as the
sole lexical initializer of a tail LET without declarations. Tail PROGN,
UNWIND-PROTECT and WITH-PROMPT-BINDING can nest. Other calls are barriers."
  (miricl-compiler::compiler-variable-name prompt "PROMPT-BODY")
  (when (member prompt lambda-list-keywords)
    (miricl-compiler::compiler-input-fail "PROMPT-BODY" prompt "expected a variable"))
  (if (or (macro-function 'miricl::suspend-to-prompt environment)
          (miricl-compiler::compiler-primitive 18 prompt)
          (and (consp (car forms)) (eq (caar forms) 'declare)))
      (list* 'lambda (list prompt) forms)
      (let ((self (gensym))
            (binding-p (eq (macro-function 'miricl::with-prompt-binding environment)
                           *prompt-binding-macro*)))
        (list 'let (list (list self nil))
          (list 'setq self
            (list 'lambda (list prompt)
              (list 'let (list (list '*prompt-frame* (list '%prompt-enter self prompt)))
                (%prompt-lower forms binding-p))))))))
