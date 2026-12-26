;;;; Instrument written Clojure expressions in HIR. An installed function
;;;; shares one detached source string between all its sites and never holds
;;;; a reader, request, session or transport.
(in-package #:miriclj.nrepl)

(defun debug-definition (var)
  (miricl-threads:without-interrupts
    (let ((root (miriclj::clj-var-root var)))
      (when (miriclj::clj-function-p root)
        (setf (gethash var *instrumented-vars*) root))))
  var)

(defun list-instrumented (request)
  (declare (ignore request))
  (let ((groups (dict)))
    (dolist (name (instrumented-vars))
      (let ((slash (position #\/ name)))
        (push (subseq name (1+ slash)) (gethash (subseq name 0 slash) groups))))
    (dict "list" (loop for ns being the hash-keys of groups using (hash-value names)
                       collect (cons ns names)))))

(defun queue-instrumented (request)
  (queue-job request #'list-instrumented t))

(register "cider/debug-instrumented-defs" 'queue-instrumented
          "List live instrumented definitions by namespace." (dict) (dict)
          (dict "list" "Lists of namespace followed by Var names."))

(defun read-debug-tag (reader name body)
  (let ((mode (cond ((equal name "dbg") :dbg)
                    ((equal name "break") :break)
                    ((member name '("dbg!" "dbgexn") :test #'equal) :dbg-exception)
                    ((member name '("break!" "exn") :test #'equal) :exception)
                    ((equal name "light") :light))))
    (when (and mode *debug-run* (eq (miriclj::source-reader-text reader) (debug-run-text *debug-run*)))
      (unless (debug-run-tags *debug-run*)
        (setf (debug-run-tags *debug-run*) (make-hash-table :test 'eq)))
      (setf (gethash body (debug-run-tags *debug-run*)) mode))))

(defun source-sites (form tags default)
  ;; Coordinates address the reader tree before macro expansion. Macro
  ;; arguments can come back as fresh nodes with the same source identity
  ;; and range. Generated operations sharing that range are not extra stops.
  (let ((sites (make-hash-table)) (remaining 65536))
    (labels ((visit (node path mode operator)
               (when (minusp (decf remaining))
                 (miriclj::compile-error-at form "Too many forms to instrument"))
               (let* ((tag (and tags (gethash node tags)))
                      (kind (miriclj::form-kind node))
                      (children (miriclj::form-value node))
                      (recursive (if (member tag '(:dbg :dbg-exception :light)) tag mode)))
                 (when (and (not (miriclj::form-generated-p node)) (miriclj::form-start node)
                            (or (member tag '(:break :exception))
                                (and recursive (not operator)
                                     (member kind '(:symbol :list :vector :map :js-array :js-object)))))
                   (setf (gethash (miriclj::form-start node) sites)
                         (list (miriclj::form-end node) (reverse path) (or tag recursive))))
                 (when (and (member kind '(:list :map :vector :js-array :js-object))
                            (not (equal (miriclj::operator-name node) "quote")))
                   (loop for item in children for i from 0 do
                     (visit item (cons i path) recursive
                            (and (eq kind :list) (zerop i) (eq (miriclj::form-kind item) :symbol))))))))
      (visit form nil default nil))
    sites))

(defun debug-source (job reader form)
  (let ((base (miriclj::source-reader-base reader)) (id (field job "id"))
        (start (miriclj::form-start form)) (end (miriclj::form-end form)))
    (unless (and (<= (- end start) 131072) (<= (length (miriclj::form-file form)) 4096)
                 (or (null id) (integerp id) (and (stringp id) (<= (length id) 1024))))
      (miriclj::compile-error-at form "Debugger form, filename or request ID exceeds retention limit"))
    (list (subseq (miriclj::source-reader-text reader) (- start base) (- end base))
          miriclj::*current-namespace* (miriclj::form-file form)
          (miriclj::form-line form) (miriclj::form-column form) id)))

(defun eligible-debug-site (form expanded sites stamp)
  (let ((entry (and (not (miriclj::form-generated-p form)) (eq stamp (miriclj::form-stamp form))
                    (gethash (miriclj::form-start form) sites))))
    (when (and entry (eql (first entry) (miriclj::form-end form))
               (or (eq (third entry) :break)
                   (not (member (miriclj::operator-name expanded)
                                '("fn*" "quote" "var" "miriclj.internal/ns"
                                  "miriclj.internal/defrecord" "miriclj.internal/deftype"
                                  "miriclj.internal/reify" "miriclj.internal/defprotocol")
                                :test #'equal))))
      entry)))

(defun child-break-scope (scope owner op)
  ;; TRY and exception probes use anonymous helper thunks. A direct
  ;; restart clause also runs within this visit, but uses LOWER-FN for
  ;; its arguments. Other named entries, even anonymous Clojure fns,
  ;; can run later in a different subscription. Stop at their boundary.
  (loop for fn = miriclj.hir::*hir-function* then (miricl-compiler::hir-function-parent fn)
        while fn
        when (eq fn owner) return scope
        when (and (miricl-compiler::hir-function-name fn)
                  (not (member op '("try" "miriclj.internal/restart-case") :test #'equal)))
          return nil))

(defun break-test (node)
  (let ((meta (miriclj::form-meta node)))
    (when meta (miriclj::value-lookup meta (miriclj::keyword-value "break/when")))))

(defun break-condition (node environment outer)
  (multiple-value-bind (test present) (break-test node)
    (when present
      ;; Read the live lexical bindings once, before the form. Never
      ;; run condition code in a suppressed or unsubscribed evaluation.
      (flet ((check ()
               (miriclj.hir::conditional (miriclj::named-hir 'current-debug-run)
                 (lambda ()
                   (let ((miriclj::*debug-expression-hook* nil))
                     (miriclj::lower-if-test (miriclj::value-form test node) environment)))
                 (lambda () (miriclj::constant-hir nil)))))
        (if outer (miriclj.hir::conditional outer #'check (lambda () outer)) (check))))))

(defun instrument-form (job form sites)
  (let ((source (debug-source job miriclj::*diagnostic-reader* form))
        (stamp (miriclj::form-stamp form)) (count 0))
    (labels ((site (node entry)
               (when (> (incf count) 4096)
                 (miriclj::compile-error-at node "Too many debugger sites"))
               ;; Successive top-level DO children can change namespaces.
               (unless (equal (second source) miriclj::*current-namespace*)
                 (setf source (list* (first source) miriclj::*current-namespace* (cddr source))))
               (miriclj::constant-hir
                 (list source (second entry) (third entry) (miriclj::form-preview node))))
             (visit-sequence (node expanded children)
               ;; Top-level children run in separate submissions. Evaluate
               ;; the condition once in the current namespace, then skip
               ;; nested conditions during a suppressed visit. As in HIR,
               ;; a new function boundary ends the enclosing guard.
               (multiple-value-bind (test present)
                   (when (and (eq miriclj::*debug-region* t)
                              (eq :dbg (third (eligible-debug-site node expanded sites stamp))))
                     (break-test node))
                 (if (or (not present)
                         (and (current-debug-run)
                              (let ((miriclj::*debug-expression-hook* nil))
                                (miriclj::truthy-p (miriclj::eval-code-value test nil nil)))))
                     (funcall children #'visit-sequence)
                     (let ((miriclj::*debug-expression-hook*
                             (lambda (form expanded env body restarts)
                               (emit form expanded env body restarts :skip))))
                       (funcall children nil)))))
             (emit (node expanded environment emitter restarts &optional scope)
               (let* ((op (miriclj::operator-name expanded))
                      (definition (member op
                                           '("def" "miriclj.internal/defn") :test #'equal))
                      (before count)
                      (entry (unless (or definition (eq scope :skip))
                               (eligible-debug-site node expanded sites stamp)))
                      (mode (third entry))
                      (outer (and mode scope (miriclj.hir::hir-read-variable (caar scope) scope)))
                      (test (when (member mode '(:dbg :break)) (break-condition node environment outer)))
                      (guard (or test outer))
                      ;; #dbg covers the subtree. Only observations branch
                      ;; on the test. Emit the body once in its original
                      ;; tail position and keep the private binding out of
                      ;; source locals and macro environments.
                      (children (if (and test (eq mode :dbg))
                                    (miriclj.hir::bind-value (gensym) test nil) scope))
                      (miriclj::*debug-expression-hook*
                        (if children
                            (let ((owner miriclj.hir::*hir-function*))
                              (lambda (form expanded env emit-body restarts)
                                (emit form expanded env emit-body restarts
                                      (child-break-scope children owner op))))
                            #'emit))
                      (result
                        (if (member mode '(:exception :dbg-exception))
                            ;; Do not introduce a closure across a RECUR
                            ;; edge or an existing restart association.
                            ;; Recursive tags still visit their operands.
                            (if (or restarts
                                    (and miriclj::*recurrence*
                                         (member op '("if" "let*" "letfn*" "do" "recur"
                                                      "miriclj.internal/last-storage-or"
                                                      "miriclj.internal/lazy-walk-or"
                                                      "miriclj.internal/reduce-storage-or"
                                                      "miriclj.internal/mapped-sequence-or")
                                                 :test #'equal)))
                                (funcall emitter)
                                (let* ((miriclj::*recurrence* nil)
                                       (thunk (miriclj.hir::closure nil nil emitter)))
                                  (flet ((protect ()
                                           (miriclj::named-hir 'debug-protected (site node entry) thunk)))
                                    (if guard
                                        (miriclj.hir::conditional guard #'protect
                                          (lambda () (miriclj.hir::invoke thunk nil)))
                                        (protect)))))
                            (funcall emitter))))
                 (cond
                   ;; RECUR jumps to the enclosing loop. There is no value
                   ;; to observe on that edge and no fallthrough block.
                   ((or (not result) (miriclj.hir::hir-block-terminator miriclj.hir::*hir-block*)) result)
                   (definition (if (> count before) (miriclj::named-hir 'debug-definition result) result))
                   ((member mode '(:dbg :break :light))
                    (flet ((observe () (miriclj::named-hir 'debug-result (site node entry) result)))
                      (if guard (miriclj.hir::conditional guard #'observe (lambda () result))
                          (observe))))
                   (t result)))))
      (let ((miriclj::*debug-expression-hook* #'emit))
        ;; Live debug sites select HIR themselves. Let a definition that
        ;; opts out, and any nested EVAL, retain the guest's normal mode.
        (miriclj::eval-form form (miriclj::default-evaluation-mode) t :namespace #'visit-sequence)))))

(defun eval-debug-form (form evaluate)
  (let* ((run *debug-run*) (job (when run (debug-run-job run)))
         (tags (when run (prog1 (debug-run-tags run) (setf (debug-run-tags run) nil))))
         (default (when (and job (query-flag (field job "enlighten"))) :light))
         (sites (when (or tags default) (source-sites form tags default)))
         (miriclj::*code-tag-hook* nil))
    (if (and sites (plusp (hash-table-count sites)))
        (instrument-form job form sites)
        (funcall evaluate))))
