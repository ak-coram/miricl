;;;; Local requests use the same editor commands and Micros data structures
;;;; as the desktop UI. Only explicit operations run on the Lisp worker.
(in-package #:lem-lisp-mode/connection)

(setf miricl-ide-services:*call-with-references* #'miricl-reference-index:call-with-references)

(defun local-site-buffer (site)
  ;; Resolve only a still-live, unchanged region. Never open a file from
  ;; source metadata. Lem's :offset counts characters, including Unicode.
  (let ((revision (getf site :revision)) (start (getf site :start)))
    (when (and revision (typep start '(integer 0 *)))
      (find-if (lambda (buffer)
                 (and (eql revision (lem:buffer-value buffer 'source-revision))
                      (equal (region-name buffer) (getf site :source))
                      ;; MOVE-TO-POSITION silently leaves the old point on
                      ;; an invalid offset. Do not offer it as a result.
                      (< start (lem:position-at-point (lem:buffer-end-point buffer)))))
               (lem:buffer-list)))))

(defun local-site-location (site)
  (let ((buffer (local-site-buffer site)))
    (when buffer
      (list :location (list :buffer (lem:buffer-name buffer))
            (list :offset (getf site :start) 0) nil))))

(defun local-definitions (name)
  (let ((result nil))
    (flet ((record (kind site)
             (when site (push (list (format nil "~A ~A" kind name) site) result))))
      (record "Function" (miricl-debugger:definition-source name))
      (record "Variable" (miricl-debugger:definition-source name :variable))
      (record "Class" (miricl-debugger:definition-source name :class))
      (dolist (method (miricl-reference-index:methods name))
        (record "Method" (miricl-debugger:definition-source method))))
    (nreverse result)))

(defun local-references (name)
  (loop for (label kind) in '((:calls :call) (:macroexpands :macro) (:binds :bind)
                              (:references :read) (:sets :set) (:specializes :specialize))
        for entries = (miricl-reference-index:definition-index kind name (constantly t))
        when entries collect
          (cons label (loop for (description site) in entries
                            collect (list (miricl-ide-services::describe-safely description) site)))))

(defun resolve-local-sites (entries)
  (loop for (description site) in entries
        for location = (local-site-location site)
        when location collect (list description location)))

(defun local-tool-answer (operator data)
  ;; Only the editor thread may consult live buffers, after the query.
  (case operator
    (micros:find-definitions-for-emacs (resolve-local-sites data))
    (micros:xrefs
     (loop for (kind . entries) in data for locations = (resolve-local-sites entries)
           when locations collect (cons kind locations)))
    (micros:find-source-location-for-emacs
     (or (local-site-location data) '(:error "No current buffer for this definition.")))
    (otherwise data)))

(defun local-inspector-part (index)
  ;; A missing part and an actual NIL part share the same primary value.
  (unless micros::*istate* (error "No active inspector."))
  (multiple-value-bind (object present) (micros:inspector-nth-part index)
    (unless present (error "Unknown inspector part ~D." index))
    object))

(defun local-tool-query (session operator args)
  (let ((micros::*buffer-package* *package*) (micros::*buffer-readtable* *readtable*))
    (case operator
      ((micros:inspect-nth-part micros:pprint-inspector-part)
       (local-inspector-part (first args)))
      (micros::inspector-call-nth-action
       (unless (and micros::*istate*
                    (< (first args) (length (micros::istate.actions micros::*istate*))))
         (error "Unknown inspector action ~D." (first args)))))
    (case operator
      ((micros/lsp-api:hover-symbol micros/lsp-api:completions)
       ;; Micros also renders symbol property values, which may be circular.
       (let ((*print-circle* t) (*print-level* 8) (*print-length* 64))
         (apply operator args)))
      (micros/pretty-eval:inspect-evaluation-value
       ;; Lem's inline overlays carry local service IDs. Use their retained
       ;; values, preserving object identity without re-evaluating the form.
       (let ((result (miricl-ide-services:result session (first args))))
         (unless (and result (eq :eval (miricl-ide-services:request-operation result))
                      (eq :ok (miricl-ide-services:request-state result)))
           (error "Evaluation result ~D is unavailable." (first args)))
         (let ((values (miricl-ide-services:request-values result)))
           (micros::reset-inspector)
           (micros::inspect-object (if (cdr values) (copy-list values) (first values))))))
      (micros:find-definitions-for-emacs
       (local-definitions (micros::parse-symbol-or-lose (first args))))
      (micros:xrefs (local-references (micros::parse-symbol-or-lose (second args))))
      (micros:find-source-location-for-emacs
       (destructuring-bind (quote (kind index)) (first args)
         (unless (and (eq quote 'quote) (eq kind :inspector) (typep index '(integer 0 *)))
           (error "Expected an inspector part."))
         (let ((object (local-inspector-part index)))
           (miricl-debugger:definition-source
             (if (or (functionp object) (symbolp object) (typep object 'class) (typep object 'method))
                 object (class-of object))))))
      (otherwise (apply operator args)))))

(defun valid-tool-query-p (operator args)
  (let ((n (bounded-form-size args)))
    (unless n (return-from valid-tool-query-p nil))
    (case operator
      ((micros:find-definitions-for-emacs micros/lsp-api:hover-symbol
        micros:init-inspector micros:inspector-eval)
       (and (= n 1) (stringp (first args))))
      (micros/lsp-api:completions (and (= n 2) (every #'stringp args)))
      (micros/pretty-eval:inspect-evaluation-value
       (and (= n 1) (typep (first args) '(integer 1 *))))
      (micros:xrefs (and (= n 2) (stringp (second args))
                         (equal (first args) ''(:calls :macroexpands :binds :references :sets :specializes))))
      (micros:find-source-location-for-emacs
       (and (= n 1) (eql 2 (bounded-form-size (first args))) (eq 'quote (caar args))
            (eql 2 (bounded-form-size (second (first args))))
            (eq :inspector (first (second (first args))))
            (typep (second (second (first args))) '(integer 0 *))))
      ((micros:inspect-nth-part micros::inspector-call-nth-action micros:pprint-inspector-part)
       (and (= n 1) (typep (first args) '(integer 0 *))))
      (micros:inspector-range
       (and (= n 2) (every #'integerp args) (<= 0 (first args) (second args) most-positive-fixnum)))
      ((micros:inspector-pop micros:inspector-next micros:quit-inspector
        micros:describe-inspectee micros:inspector-history micros:inspector-reinspect
        micros:inspector-toggle-verbose) (zerop n)))))

(defun submit-tool-query (connection operator arguments package request-id continuation)
  (unless (valid-tool-query-p operator arguments)
    (unsupported-operation "unknown or malformed editor query"))
  ;; A synchronous query cannot run behind a paused evaluation on this worker.
  (when (some (lambda (request)
                (let ((service (local-request-service request)))
                  (and service (miricl-ide-services:request-debugger service))))
              (connection-requests connection))
    (lem:editor-error "Finish the debug request before querying this Lisp session."))
  ;; The caller can reuse or mutate its form once we enqueue the query.
  ;; Only the two validated quoted selectors contain nested lists.
  (let ((args (mapcar (lambda (arg) (if (stringp arg) (copy-seq arg) (copy-tree arg))) arguments))
        (session (connection-session connection))
        (state (or (connection-value connection :inspector)
                   (setf (connection-value connection :inspector) (cons nil nil)))))
    (submit-local-source
     connection :query "" :kind :query :package package :request-id request-id
     :query (lambda ()
              (let ((micros::*istate* (car state)) (micros::*inspector-history* (cdr state)))
                (prog1 (local-tool-query session operator args)
                  (setf (car state) micros::*istate* (cdr state) micros::*inspector-history*))))
     :continuation
     (when continuation
       (lambda (outcome)
         (funcall continuation
           (if (eq :ok (car outcome))
               (list :ok (local-tool-answer operator (second outcome)))
               outcome)))))))

(in-package #:lem-lisp-mode/internal)

(defun local-completion (point then)
  (check-connection)
  (let ((string (symbol-string-at-point point))
        (buffer (point-buffer point)) (position (position-at-point point))
        (tick (buffer-modified-tick (point-buffer point))))
    (if (not string)
        (funcall then nil)
        (lisp-eval-async (list 'micros/lsp-api:completions string (current-package))
          (lambda (items)
            (when (and (eq buffer (window-buffer (current-window)))
                       (= tick (buffer-modified-tick buffer))
                       (= position (position-at-point (buffer-point buffer))))
              (with-point ((start (buffer-point buffer)) (end (buffer-point buffer)))
                (skip-symbol-backward start)
                (skip-symbol-forward end)
                (funcall then (lem-lisp-mode/completion:make-completion-items items start end)))))))))
