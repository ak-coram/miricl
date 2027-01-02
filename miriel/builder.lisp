;;;; Emit ordinary miricl HIR. A guest expression always supplies one value.
(in-package #:miriel)

(defvar *el-source-file* nil)
(defvar *el-source-revision* nil)
(defvar *el-source-base* 0)
(defvar *el-source-line* 1)
(defvar *el-source-column* 1)
(defvar *el-source-lines* nil)
(defvar *el-current-range* nil)
(defvar *el-current-function* nil)

(defun el-source-line-starts (source)
  (coerce (cons 0 (loop for index below (length source)
                        when (char= (char source index) #\Newline)
                          collect (1+ index)))
          'simple-vector))

(defun el-source-position (range)
  ;; Looking up a subform during expansion need not be monotonic.
  (when range
    (let ((start (car range)) (low 0) (high (length *el-source-lines*)))
      (loop while (> (- high low) 1) do
        (let ((mid (ash (+ low high) -1)))
          (if (<= (svref *el-source-lines* mid) start)
              (setq low mid) (setq high mid))))
      (values (+ *el-source-base* start) (+ *el-source-base* (cdr range))
              (+ *el-source-line* low)
              (+ (if (zerop low) *el-source-column* 1)
                 (- start (svref *el-source-lines* low)))))))

(defun el-hir-location (kind)
  (when *el-current-range*
    (multiple-value-bind (start end line column) (el-source-position *el-current-range*)
      (miricl-compiler::make-hir-location
       miricl-compiler::*hir-debug-level* :elisp
       (if *el-current-function* :user :toplevel) kind
       *el-source-file* *el-source-revision* start end line column
       (if *el-current-function* (el-symbol-name *el-current-function*) "top level")
       nil nil nil nil))))

(defun el-hir-constant (value) (miricl-compiler::hir-constant value))

(defun el-hir-function (parent name parameters emitter &optional guest)
  ;; PARAMETERS has already been checked and its two lambda-list markers
  ;; translated. Missing positional arguments read as nil in both backends.
  (let* ((miricl-compiler::*hir-function*
           (miricl-compiler::make-hir-function-record
            name parent parameters nil nil nil nil nil nil 0 0
            miricl-compiler::*hir-debug-level* miricl-compiler::*hir-size-policy*))
         (function miricl-compiler::*hir-function*)
         (miricl-compiler::*hir-origin* nil)
         (miricl-compiler::*hir-location* (el-hir-location :definition))
         (miricl-compiler::*hir-block* (miricl-compiler::hir-new-block))
         (miricl-compiler::*hir-dynamic* (miricl-compiler::hir-new-value :dynamic function))
         (rest (position '&rest parameters))
         (optional (position '&optional parameters))
         (length (length parameters))
         (minimum (or optional rest length))
         (maximum (if rest -1 (if optional (1- length) length))))
    (setf (miricl-compiler::hir-function-entry function) miricl-compiler::*hir-block*
          (miricl-compiler::hir-block-environment miricl-compiler::*hir-block*)
          miricl-compiler::*hir-dynamic*
          (miricl-compiler::hir-function-environment function) miricl-compiler::*hir-dynamic*)
    (push function (miricl-compiler::hir-unit-functions miricl-compiler::*hir-unit*))
    (miricl-compiler::hir-emit :check-arguments nil nil
                              (if guest '(0 -1) (list minimum maximum)) :check)
    ;; A dynamically scoped lambda passes its guest names. Its HIR
    ;; parameter list can contain private names for repeated slots.
    (when guest (el-hir-arity-check name minimum maximum (when (consp guest) guest)))
    (let ((value (funcall emitter)))
      (miricl-compiler::hir-terminate :return (list (miricl-compiler::hir-multiple value)) nil))
    (dolist (block (miricl-compiler::hir-function-blocks function))
      (setf (miricl-compiler::hir-block-instructions block)
            (nreverse (miricl-compiler::hir-block-instructions block))))
    (setf (miricl-compiler::hir-function-blocks function)
          (nreverse (miricl-compiler::hir-function-blocks function))
          (miricl-compiler::hir-function-values function)
          (nreverse (miricl-compiler::hir-function-values function)))
    (miricl-compiler::hir-refresh-predecessors function)
    function))

(defvar *el-allow-compilation* t)
(defvar *el-predicate-captures* nil)

(defun el-hir-unit (parameters emitter debug)
  (unless *el-allow-compilation*
    (error "Unexpected Elisp compilation while loading ~A" *el-source-file*))
  (let ((*el-predicate-captures* nil)
        (miricl-compiler::*hir-unit* (miricl-compiler::make-hir-unit-record))
        (miricl-compiler::*hir-specials* nil)
        (miricl-compiler::*hir-location-budget* miricl-compiler::*hir-location-budget*)
        (miricl-compiler::*hir-debug-info-enabled* debug)
        (miricl-compiler::*hir-debug-level* (if debug 3 (or (miricl-compiler::compiler-primitive 33 nil) 1)))
        (miricl-compiler::*hir-size-policy* (or (miricl-compiler::compiler-primitive 52 nil)
                                               miricl-compiler::*hir-default-size-policy*))
        (miricl-compiler::*hir-safety-level* (or (miricl-compiler::compiler-primitive 36 nil) 1))
        (miricl-compiler::*hir-debug-sites* nil)
        (miricl-compiler::*hir-types* nil)
        (miricl-compiler::*hir-macro-context* nil)
        (miricl-compiler::*hir-named-definition* nil)
        (miricl-compiler::*hir-inline-policy* nil))
    (el-hir-function nil 'submission parameters emitter)
    ;; A later SETQ, sibling closure or generated accessor can write the
    ;; same cell. Withhold its value from the constructor in that case.
    (dolist (entry *el-predicate-captures*)
      (destructuring-bind (binding operand absent) entry
        (when (miricl-compiler::hir-binding-assigned-p binding)
          (setf (car operand) absent))))
    (setf (miricl-compiler::hir-unit-functions miricl-compiler::*hir-unit*)
          (nreverse (miricl-compiler::hir-unit-functions miricl-compiler::*hir-unit*)))
    miricl-compiler::*hir-unit*))

(defun el-hir-payload (parameters emitter debug)
  (miricl-compiler:emit-hir-code (el-hir-unit parameters emitter debug)))

(defun el-hir-closure (name parameters emitter &optional guest)
  (let* ((*el-current-function* (or name *el-current-function*))
         (function (el-hir-function miricl-compiler::*hir-function* name parameters emitter guest)))
    (miricl-compiler::hir-emit
     :closure (mapcar #'miricl-compiler::hir-cell-for-binding
                      (miricl-compiler::hir-function-captures function))
     :single (list function) :allocation)))

(defun el-hir-argument (index &optional rest)
  (miricl-compiler::hir-emit (if rest :rest-argument :argument) nil :single (list index)))

(defun el-hir-invoke (callee args)
  (miricl-compiler::hir-single
   (miricl-compiler::hir-emit :call (list* miricl-compiler::*hir-dynamic* callee args)
                              :multiple nil :call)))

(defun el-hir-call (name &rest args)
  (el-hir-invoke (miricl-compiler::hir-function-reference name nil) args))

(defun el-arity-error (name args &optional dynamic)
  ;; GNU binds the available parameters before discovering a missing
  ;; required argument or an excess argument. Watchers see that prefix.
  (flet ((fail () (el-signal "wrong-number-of-arguments" (list name (length args)))))
    (if dynamic
        (el-bind-variables (subseq dynamic 0 (min (length args) (length dynamic))) args #'fail t)
        (fail))))

(defun el-hir-arity-check (name minimum maximum dynamic)
  ;; A Common Lisp argument-count failure would cross condition-case as
  ;; PROGRAM-ERROR. Check guest lambda counts here, including funcall,
  ;; apply and JS callbacks. Materialize the argument list only on error.
  (when (or (plusp minimum) (not (minusp maximum)))
    (let ((fail (miricl-compiler::hir-new-block)))
      (flet ((check (index required)
               (let ((ok (miricl-compiler::hir-new-block))
                     (present (miricl-compiler::hir-emit :argument-present nil :single (list index) :read)))
                 (miricl-compiler::hir-terminate :branch (list present)
                                                (if required (list ok fail) (list fail ok)))
                 (setq miricl-compiler::*hir-block* ok))))
        (when (plusp minimum) (check (1- minimum) t))
        (unless (minusp maximum) (check maximum nil)))
      (let* ((miricl-compiler::*hir-block* fail)
             (error (apply #'el-hir-call 'el-arity-error
                           (el-hir-constant (or name (el-intern "lambda")))
                           (el-hir-argument 0 t)
                           (when dynamic (list (el-hir-constant dynamic))))))
        (miricl-compiler::hir-terminate :return (list (miricl-compiler::hir-multiple error)) nil)))))

(defun el-hir-branch (test yes no)
  (let ((then-block (miricl-compiler::hir-new-block))
        (else-block (miricl-compiler::hir-new-block))
        (join (miricl-compiler::hir-new-block :multiple)))
    (miricl-compiler::hir-terminate :branch (list test) (list then-block else-block))
    (flet ((arm (block emit)
             (setq miricl-compiler::*hir-block* block)
             (miricl-compiler::hir-terminate
              :jump (list (miricl-compiler::hir-multiple (funcall emit))) (list join))))
      (arm then-block yes)
      (arm else-block no))
    (setq miricl-compiler::*hir-block* join)
    (miricl-compiler::hir-single (car (miricl-compiler::hir-block-parameters join)))))

(defun el-hir-while (test body)
  (let ((header (miricl-compiler::hir-new-block))
        (loop-body (miricl-compiler::hir-new-block))
        (exit (miricl-compiler::hir-new-block)))
    (miricl-compiler::hir-terminate :jump nil (list header))
    (setq miricl-compiler::*hir-block* header)
    (miricl-compiler::hir-emit :poll nil nil nil :control)
    (miricl-compiler::hir-terminate :branch (list (funcall test)) (list loop-body exit))
    (setq miricl-compiler::*hir-block* loop-body)
    (funcall body)
    (miricl-compiler::hir-terminate :jump nil (list header))
    (setq miricl-compiler::*hir-block* exit)
    (el-hir-constant nil)))

(defun el-hir-with-bindings (emit)
  (let ((saved miricl-compiler::*hir-dynamic*))
    (prog1 (funcall emit)
      (unless (eq saved miricl-compiler::*hir-dynamic*)
        (miricl-compiler::hir-emit :environment-restore (list saved) nil nil :control)
        (setq miricl-compiler::*hir-dynamic* saved)))))

(defun el-hir-at-source (form env emit)
  (let* ((outer miricl-compiler::*hir-origin*)
         (miricl-compiler::*hir-location* (el-hir-location :operation))
         (miricl-compiler::*hir-origin*
           (when miricl-compiler::*hir-debug-info-enabled*
             (miricl-compiler::hir-debug-origin
              (list 'el-debug-site
                    (if *el-current-function* (el-symbol-name *el-current-function*) "top level")
                    (print-elisp form))
              env nil nil))))
    (when miricl-compiler::*hir-origin*
      (miricl-compiler::hir-emit :debug-step nil nil (list miricl-compiler::*hir-origin*) :debug))
    (let ((value (funcall emit)))
      (when miricl-compiler::*hir-origin*
        (setf (miricl-compiler::hir-debug-site-value miricl-compiler::*hir-origin*) value)
        (miricl-compiler::hir-emit :debug-resume nil nil (list outer) :debug))
      value)))
