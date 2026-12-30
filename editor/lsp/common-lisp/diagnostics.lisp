;;;; Only the facts consulted while walking a form can invalidate its
;;;; findings. The same spelling can resolve differently across packages,
;;;; including through a local nickname. A failed lookup is also a fact.
(in-package #:miricl-lsp)

(defstruct observation key value plain mark)
(defstruct summary package observations findings)
(defvar *facts* nil)
(defvar *observations* nil)
(defvar *mark* nil)
(defvar *findings* nil)

(defun read-observation (key plain)
  (let ((*mark* nil))
    (cond (plain
           (let ((home (symbol-home (car key) plain)))
             (values (when home (cons home plain)) plain)))
          ((eq (car key) :call) (values (global-signature (second key) (cddr key))))
          ((eq (car key) :visible)
           (known-name-context-p (second key) (third key) (cdddr key)))
          ((eq (car key) :standard-definition)
           (standard-definition-name (second key) (cddr key)))
          ((eq (car key) :exports) (project-export-state (second key) (third key) (fourth key)))
          ((eq (car key) :global-value) (values (global-value-p (second key) (cddr key))))
          ((eq (car key) :binding) (values (global-value-p (second key) (cddr key) t)))
          ((eq (car key) :package-target)
           (let ((p (source-package (cdr key)))) (when p (package-name p))))
          (t (resolve-token (car key) (cdr key))))))

(defun observe (key &optional plain)
  (or (gethash key *facts*)
      (multiple-value-bind (value name) (read-observation key plain)
        (setf (gethash key *facts*) (make-observation :key key :value value :plain name)))))

(defun observed-value (key)
  (let ((fact (observe key)))
    (unless (eq *mark* (observation-mark fact))
      (setf (observation-mark fact) *mark*)
      (push fact *observations*))
    (observation-value fact)))

(defun lint-symbol (site)
  (let ((text (atom-text site)))
    (when text
      (let ((id (if *mark* (observed-value (cons *lint-package* text))
                    (resolve-token *lint-package* text))))
        (values (car id) (cdr id))))))

(defun lint-global (owner name)
  (if (equal owner "COMMON-LISP")
      (let* ((symbol (find-symbol name (symbol-package 'cons)))
             (call (standard-call symbol)))
        (values symbol
                (cond ((car call))
                      ((or (special-operator-p symbol) (macro-function symbol)) :macro)
                      ((fboundp symbol) :function))
                (cdr call)))
      (let ((value (observed-value (list* :call owner name))))
        (if (and (consp value) (eq (car value) :declared))
            (values nil (second value) (cddr value))
            (if (eq value :missing) (values nil nil nil t) (values nil value))))))

(defun lint-finding (node code message &key (severity 2)
                                        (start (node-start node)) (end (node-end node)))
  (let ((base (region-start (node-region node))))
    (push (list (- start base) (- end base) code message severity) *findings*)))

(defun lint-arity (node signature count)
  (let ((low (car signature)) (high (when (integerp (cdr signature)) (cdr signature))))
    (when (or (< count low) (and high (> count high)))
      (lint-finding node "invalid-arity"
        (format nil "~A expects ~A ~A, got ~D." (atom-text node)
                (cond ((not high) (format nil "at least ~D" low))
                      ((= low high) low) (t (format nil "~D to ~D" low high)))
                (if (and (= low 1) (or (not high) (eql high 1))) "argument" "arguments") count))
      t)))

(defun lint-top-level (doc form)
  (when (and (or (not (document-barrier doc)) (< (node-start form) (document-barrier doc)))
             (member (node-kind form) '(:list :atom :function)))
    (let* ((*lint-package* (context-namespace (context-at doc (node-start form))))
           (op (operator-name form)))
      (cond ((and (member op '("progn" "eval-when") :test #'equal)
                  (member (lint-operator (first (parts form)) nil) '(progn eval-when)))
             (when *reference-sites* (reference-function (first (parts form)) :call))
             (dolist (child (if (equal op "progn") (rest (parts form)) (cddr (parts form))))
               (lint-top-level doc child)))
            ((and op (search "defsystem" op) (system-form-p doc form)) (lint-system doc form))
            (t (lint-form doc form nil t))))))

(defun observations-current-p (observations)
  (loop for old in observations
        always (equal (observation-value old)
                      (observation-value (observe (observation-key old) (observation-plain old))))))

(defun lint-region (doc r)
  (let* ((start (region-start r)) (end (+ start (region-width r)))
         (context (context-at doc start)) (package (context-namespace context))
         (saved (region-lint r))
         ;; Regions with a package transition or a reader change are rare.
         ;; Recompute these rather than storing partial environments.
         (stable (and (or (not (document-barrier doc)) (<= end (document-barrier doc)))
                      (eq context (context-at doc end)))))
    (when (and stable saved (equal (summary-package saved) package)
               (observations-current-p (summary-observations saved)))
      (return-from lint-region (summary-findings saved)))
    (let ((*mark* (list nil)) (*observations* nil) (*findings* nil)
          (*usage-barrier* 0))
      (dolist (form (region-forms r)) (lint-top-level doc form))
      (let ((findings (stable-sort (nreverse *findings*) #'< :key #'first)))
        (setf (region-lint r)
              (when stable (make-summary :package package :observations *observations* :findings findings)))
        findings))))

(defun dependencies-current-p (doc)
  ;; A completed document has one entry per distinct lookup. No new
  ;; observation table or duplicate elimination is needed to validate it.
  (loop for fact being the hash-values of (document-dependencies doc)
        always (equal (observation-value fact)
                      (read-observation (observation-key fact) (observation-plain fact)))))

(defun diagnostics (session doc)
  (check-features session)
  (ensure-analyzed doc)
  (let ((results (js:array)))
    (when (document-problems doc)
      (loop for (start end message severity) in (document-problems doc) do
        (js:invoke results "push"
                   (js:object "range" (span session doc start end) "severity" severity
                              "source" "miricl" "message" message)))
      (return-from diagnostics results))
    (let ((*lint-session* session) (*lint-index* (ensure-index session))
          (*source-probes* nil) (*project-probes* nil)
          (*facts* (make-hash-table :test 'equal)))
      (when (and (document-lint doc) (dependencies-current-p doc))
        (return-from diagnostics (document-lint doc)))
      (loop for r across (document-regions doc) for base = (region-start r)
            while (or (not (document-barrier doc)) (< base (document-barrier doc))) do
        (checkpoint)
        (loop for (start end code message severity) in (lint-region doc r) do
          (js:invoke results "push"
                     (js:object "range" (span session doc (+ base start) (+ base end))
                                "source" "miricl" "code" code "severity" severity "message" message))))
      (setf (document-dependencies doc) *facts* (document-lint doc) results))))

(defun refresh-callers (session)
  (unless (session-pull session)
    (setf (session-changed session) nil)
    (check-features session)
    (let ((*lint-session* session) (*lint-index* (ensure-index session))
          (*source-probes* nil) (*project-probes* nil)
          (*facts* (make-hash-table :test 'equal)))
      (loop for doc being the hash-values of (session-documents session)
            when (and (document-lint doc) (not (document-due doc))
                      (not (dependencies-current-p doc))) do
              (schedule session doc)))))
