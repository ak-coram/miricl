;;;; Object HIR construction shared by the reader frontend and the standalone probe.
(in-package :miriclj.hir)

(defvar *inactive-site* nil)
(defvar *ordinary-debug-level* 1)
(defvar *private-capture-reads* nil)

(defun function-body (parent name parameters emitter)
  (let* ((*hir-function* (miricl-compiler::make-hir-function-record
                           name parent parameters nil nil nil nil nil nil 0 0 *hir-debug-level*
                           miricl-compiler::*hir-size-policy*))
         (*hir-origin* nil) (*inactive-site* nil) (*private-capture-reads* nil)
         (miricl-compiler::*hir-location* (miriclj::clojure-location :definition (null name)))
         (*hir-block* (hir-new-block))
         (*hir-dynamic* (hir-new-value :dynamic *hir-function*)))
    (setf (hir-function-entry *hir-function*) *hir-block*
          (hir-block-environment *hir-block*) *hir-dynamic*
          (hir-function-environment *hir-function*) *hir-dynamic*)
    (push *hir-function* (hir-unit-functions *hir-unit*))
    (let ((rest (position '&rest parameters)))
      (hir-emit :check-arguments nil nil (list (or rest (length parameters))
                                               (if rest -1 (length parameters))) :check))
    (let ((value (funcall emitter)))
      (unless (hir-block-terminator *hir-block*)
        (hir-terminate :return (list (hir-multiple value)) nil)))
    (dolist (block (hir-function-blocks *hir-function*))
      (setf (hir-block-instructions block) (nreverse (hir-block-instructions block))))
    (setf (hir-function-blocks *hir-function*) (nreverse (hir-function-blocks *hir-function*))
          (hir-function-values *hir-function*) (nreverse (hir-function-values *hir-function*)))
    (hir-refresh-predecessors *hir-function*)
    *hir-function*))

(defun payload (name parameters emitter &optional debug)
  (let* ((*ordinary-debug-level* (or (miricl-compiler::compiler-primitive 33 nil) 1))
         ;; A file can contain many independent payloads. Charge each
         ;; lowering unit as the CL frontend does, so a large early form
         ;; cannot strip positions from every later definition.
         (miricl-compiler::*hir-location-budget* 65536)
         (*hir-unit* (miricl-compiler::make-hir-unit-record)) (*hir-specials* nil)
         (*hir-debug-sites* nil) (*hir-debug-info-enabled* debug)
         (*hir-debug-level* (if debug 3 *ordinary-debug-level*))
         (miricl-compiler::*hir-size-policy* (or (miricl-compiler::compiler-primitive 52 nil)
                                                miricl-compiler::*hir-default-size-policy*))
         (miricl-compiler::*hir-safety-level* (or (miricl-compiler::compiler-primitive 36 nil) 1))
         (miricl-compiler::*hir-types* nil) (miricl-compiler::*hir-macro-context* nil)
         (miricl-compiler::*hir-named-definition* nil) (miricl-compiler::*hir-inline-policy* nil))
    (function-body nil name parameters emitter)
    (setf (hir-unit-functions *hir-unit*) (nreverse (hir-unit-functions *hir-unit*)))
    (let ((miriclj::*diagnostic-phase* :compilation))
      (miricl-compiler:emit-hir-code *hir-unit*))))

(defun closure (name parameters emitter)
  (let ((function (function-body *hir-function* name parameters emitter)))
    (hir-emit :closure (mapcar #'hir-cell-for-binding (hir-function-captures function))
              :single (list function) :allocation)))

(defun invoke (operator arguments)
  (hir-single (hir-emit :call (list* *hir-dynamic* operator arguments) :multiple nil :call)))

(defun call-named (name arguments)
  (invoke (hir-function-reference name nil) arguments))

(defun read-private-capture (scope)
  ;; Only the call binders' private cells, initialized once before the
  ;; closure escapes. Keep the first read at its original use site.
  (or (cdr (assoc scope *private-capture-reads*))
      (let ((value (hir-read-variable (caar scope) scope)))
        (push (cons scope value) *private-capture-reads*)
        value)))

(defun conditional (test then else)
  (let ((yes (hir-new-block)) (no (hir-new-block)) (join (hir-new-block :multiple))
        (reachable nil))
    (hir-terminate :branch (list test) (list yes no))
    (flet ((arm (block emitter)
             (setq *hir-block* block)
             ;; Only incoming reads dominate both arms and the join.
             (let* ((*private-capture-reads* *private-capture-reads*)
                    (result (funcall emitter)))
               (unless (hir-block-terminator *hir-block*)
                 (setq reachable t)
                 (hir-terminate :jump (list (hir-multiple result)) (list join))))))
      (arm yes then)
      (arm no else))
    (setq *hir-block* join)
    (if reachable (hir-single (car (hir-block-parameters join)))
        (progn (hir-terminate :unreachable nil nil) nil))))

(defun argument (index) (hir-emit :argument nil :single (list index)))
(defun bind-value (name value environment) (hir-bind-value name value environment nil))

(defun resume-site (site)
  ;; A zero site index only restores the HIR interpreter's stepping depth.
  ;; Install an empty scope when control leaves a marked expression, so the
  ;; next error cannot expose locals or source from a completed expression.
  (let ((site (or site *inactive-site*
                  (let ((*hir-origin* nil) (*hir-debug-level* 3) (*hir-debug-info-enabled* t))
                    (setf *inactive-site* (hir-debug-origin nil nil nil nil))))))
    (hir-emit :debug-resume nil nil (list site) :debug)))

(defun at-origin (description environment emitter native-disassembly)
  (let* ((outer *hir-origin*)
         ;; A location is independent of lexical inspection and stepping.
         (miricl-compiler::*hir-location* (miriclj::clojure-location :operation))
         (*hir-debug-info-enabled* (and description t))
         (*hir-debug-level* (cond (description 3)
                                  (native-disassembly (max 2 *ordinary-debug-level*))
                                  (t *ordinary-debug-level*)))
         (*hir-origin* (when description (hir-debug-origin description environment nil nil))))
    (setf (miricl-compiler::hir-function-debug-level *hir-function*)
          (max *hir-debug-level* (miricl-compiler::hir-function-debug-level *hir-function*)))
    (cond (description
           (hir-emit :debug-step nil nil (list *hir-origin*) :debug))
          (outer (resume-site nil)))
    (let ((result (funcall emitter)))
      (when description (setf (hir-debug-site-value *hir-origin*) result))
      (when (and (or outer description) (not (hir-block-terminator *hir-block*)))
        (resume-site outer))
      result)))

(defun control (mode body payload bindings)
  (hir-single (hir-emit :control-call
                (list* *hir-dynamic* body (hir-constant nil) (or payload (hir-constant nil)) bindings)
                :multiple (list mode) :call)))
