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
                                '("fn*" "quote" "var" "recur" "miriclj.internal/ns"
                                  "miriclj.internal/defrecord" "miriclj.internal/deftype"
                                  "miriclj.internal/reify" "miriclj.internal/defprotocol")
                                :test #'equal))))
      entry)))

(defun break-condition (node environment)
  (let ((meta (miriclj::form-meta node)))
    (when meta
      (multiple-value-bind (test present) (miriclj::value-lookup meta (miriclj::keyword-value "break/when"))
        (when present
          ;; Read the live lexical bindings once, before evaluating the
          ;; form. No condition code runs outside a subscribed evaluation.
          (miriclj.hir::conditional (miriclj::named-hir 'current-debug-run)
            (lambda ()
              (let ((miriclj::*debug-expression-hook* nil))
                (miriclj::lower-if-test (miriclj::value-form test node) environment)))
            (lambda () (miriclj::constant-hir nil))))))))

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
             (emit (node expanded environment emitter restarts)
               (let* ((op (miriclj::operator-name expanded))
                      (definition (member op
                                           '("def" "miriclj.internal/defn") :test #'equal))
                      (before count)
                      (entry (unless definition (eligible-debug-site node expanded sites stamp)))
                      (mode (third entry))
                      (guard (when (eq mode :break) (break-condition node environment)))
                      (result
                        (if (member mode '(:exception :dbg-exception))
                            ;; Do not introduce a closure across a RECUR
                            ;; edge or an existing restart association.
                            ;; Recursive tags still visit their operands.
                            (if (or restarts
                                    (and miriclj::*recurrence*
                                         (member op '("if" "let*" "letfn*" "do" "recur"
                                                      "miriclj.internal/reduce-storage-or"
                                                      "miriclj.internal/mapped-sequence-or")
                                                 :test #'equal)))
                                (funcall emitter)
                                (let ((miriclj::*recurrence* nil))
                                  (miriclj::named-hir 'debug-protected (site node entry)
                                    (miriclj.hir::closure nil nil emitter))))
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
        (miriclj::eval-form form (miriclj::default-evaluation-mode) t)))))

(defun eval-debug-form (form evaluate)
  (let* ((run *debug-run*) (job (when run (debug-run-job run)))
         (tags (when run (prog1 (debug-run-tags run) (setf (debug-run-tags run) nil))))
         (default (when (and job (query-flag (field job "enlighten"))) :light))
         (sites (when (or tags default) (source-sites form tags default)))
         (miriclj::*code-tag-hook* nil))
    (if (and sites (plusp (hash-table-count sites)))
        (instrument-form job form sites)
        (funcall evaluate))))
