;;;; Cross-file checks use declarations only. Never lint or evaluate a
;;;; dependency recursively, even when two namespaces require each other.
(in-package #:miricl-lsp)

(defun open-namespaces (session)
  (or (session-open-namespaces session)
      (let ((table (make-hash-table :test 'equal)))
        (maphash
         (lambda (uri doc)
           (declare (ignore uri))
           (ensure-analyzed doc)
           (dolist (ns (document-provides doc))
             (setf (gethash ns table) (if (gethash ns table) :ambiguous doc))))
         (session-documents session))
        (setf (session-open-namespaces session) table))))

(defun exported-signature (binding)
  (let* ((form (binding-form binding)) (op (operator-name form))
         (tail (lint-function-tail (cddr (parts form)))))
    (cond ((member op '("defn" "defn-") :test #'equal) (lint-signature nil tail))
          ((and (equal op "def") (null (cdr tail))
                (member (operator-name (car tail)) '("fn" "fn*") :test #'equal))
           (let ((args (cdr (parts (car tail)))))
             (lint-signature nil (if (atom-text (first args)) (rest args) args)))))))

(defun namespace-exports (doc ns)
  ;; A table, even an empty one, takes precedence over the live registry.
  ;; Retain no document, source text or nodes in the exported facts.
  (let ((table (make-hash-table :test 'equal)))
    (unless (document-problems doc)
      (dolist (item (document-definitions doc))
        (when (and (equal ns (binding-owner item))
                   (member (binding-kind item) '(:function :variable :macro)))
          (let ((name (binding-name item)))
            (setf (gethash name table)
                  (unless (nth-value 1 (gethash name table))
                    (cons (binding-private item) (exported-signature item))))))))
    table))

(defun open-exports (doc ns)
  (let ((exports (or (document-exports doc)
                     (setf (document-exports doc) (make-hash-table :test 'equal)))))
    (or (gethash ns exports)
        (setf (gethash ns exports) (namespace-exports doc ns)))))

(defun guest-source-path-p (file)
  ;; Use only an existing registry path. Never construct one from an
  ;; editor URI or libspec, or traverse parent/wildcard components.
  (and (stringp file) (<= 5 (length file) 1024)
       (not (find-if (lambda (c) (or (< (char-code c) 32) (find c ":*?[]\\"))) file))
       (not (search "/../" file)) (not (eql 0 (search "../" file)))
       (or (string= file ".clj" :start1 (- (length file) 4))
           (string= file ".cljc" :start1 (- (length file) 5)))))

(defun scan-namespace-source (path ns)
  (with-open-file (stream path :if-does-not-exist nil)
    (when stream
      (let ((size (file-length stream)))
        (when (and size (<= 0 size +document-limit+))
          (let* ((text (make-string size)) (end (read-sequence text stream))
                 (doc (snapshot path 0 (if (= size end) text (subseq text 0 end)))))
            (analyze-document doc)
            (when (and (null (document-problems doc))
                       (equal (document-provides doc) (list ns)))
              (values (namespace-exports doc ns) end))))))))

(defstruct indexed-source path var stamp exports (size 0))

(defun clear-source-cache (session)
  (clrhash (session-sources session))
  (setf (session-source-size session) 0))

(defun loaded-exports (session ns name)
  (when (gethash ns miriclj::*namespaces*)
    (let* ((cache (session-sources session)) (old (gethash ns cache))
           (hint (or (and old (indexed-source-var old))
                     (miriclj::find-var (miriclj::qualified-name ns name)))))
      ;; Try the same supplying Var first. Missing metadata on built-ins
      ;; must not cause a full registry walk on every diagnostic request.
      (multiple-value-bind (file var)
          (miriclj.editor:namespace-source ns hint (or (not old) (indexed-source-path old)))
        (let* ((path (and (guest-source-path-p file) file))
               (stamp (and path (ignore-errors (file-write-date path)))))
          (when (and path (gethash (concatenate 'string "file://" path) (session-documents session)))
            (return-from loaded-exports nil))
          (unless (and old (eq path (indexed-source-path old)) (eql stamp (indexed-source-stamp old)))
            (multiple-value-bind (exports size)
                (when path (ignore-errors (scan-namespace-source path ns)))
              ;; Charge the original source length even though only its
              ;; signatures survive. A cache eviction loses no diagnostics.
              (when old (decf (session-source-size session) (indexed-source-size old)))
              (when (> (+ (session-source-size session) (or size 0)) +session-limit+)
                (clear-source-cache session))
              (incf (session-source-size session) (or size 0))
              (setf old (make-indexed-source :path path :var var :stamp stamp
                                             :exports exports :size (or size 0))
                    (gethash ns cache) old)))
          (or (indexed-source-exports old) :live))))))

(defun required-exports (session ns name)
  (let ((doc (gethash ns (open-namespaces session))))
    (cond ((eq doc :ambiguous) nil)
          (doc (open-exports doc ns))
          (t (loaded-exports session ns name)))))

(defun required-facts (exports ns name)
  (cond ((eq exports :live)
         ;; A compiled library may have no readable source. Never invoke
         ;; a Var, a user metadata protocol, or a lazy :arglists sequence.
         (let* ((var (miriclj::find-var (miriclj::qualified-name ns name)))
                (root (and var (miriclj::clj-var-root var))))
           (when var
             (cons (miriclj::truthy-p (gethash "private" (miriclj.editor:stored-var-meta var 1024)))
                   (when (and (miriclj::clj-function-p root) (not (miriclj::clj-var-macro-p var)))
                     (cons (and (miriclj::clj-function-variadic root) (miriclj::clj-function-limit root))
                           (mapcar #'car (miriclj::clj-function-fixed root))))))))
        (exports (gethash name exports))))

(defun dependencies-changed-p (session doc &optional (affected :all))
  ;; Compare only the facts read by this caller, including negative
  ;; lookups. A change to a callee's body alone needs no new publication.
  (when (document-dependencies doc)
    (loop for ns being the hash-keys of (document-dependencies doc) using (hash-value names)
          thereis (and (or (eq affected :all) (gethash ns affected))
                       (let ((exports (required-exports session ns (caar names))))
                         (loop for (name . old) in names
                               thereis (not (equal old (required-facts exports ns name)))))))))

(defun affected-namespaces (session uri doc)
  ;; Compare with the last publication, even after several coalesced edits
  ;; or a namespace rename. Keep no old syntax trees alive.
  (let* ((published (session-published-namespaces session))
         (old (gethash uri published)) (new (and doc (document-provides doc)))
         (affected (make-hash-table :test 'equal)))
    (dolist (ns old) (setf (gethash ns affected) t))
    (dolist (ns new) (setf (gethash ns affected) t))
    (when (or (not old) (not doc))
      (loop for ns being the hash-keys of (session-sources session) using (hash-value entry)
            for path = (indexed-source-path entry)
            when (and path (equal uri (concatenate 'string "file://" path)))
              do (setf (gethash ns affected) t)))
    (if doc (setf (gethash uri published) new) (remhash uri published))
    affected))

(defun check-required-calls (session scope groups)
  (let ((dependencies (make-hash-table :test 'equal)))
    (maphash
     (lambda (ns calls)
       (checkpoint)
       (let ((exports (required-exports session ns (loop for key being the hash-keys of calls return key))))
         (loop for name being the hash-keys of calls using (hash-value sites)
               for facts = (required-facts exports ns name) do
           (push (cons name facts) (gethash ns dependencies))
           (when facts
             (loop for (node . count) in sites do
               (when (car facts)
                 (lint-check scope node "private-call" (miriclj::qualified-name ns name)
                             (lint-scope-namespace scope) ns))
               (lint-call-arity scope node name (cdr facts) count ns))))))
     groups)
    dependencies))

(defun analyze-clojure-lints (session doc)
  (let ((scope (make-lint-scope :doc doc)) (results (js:array))
        (groups (make-hash-table :test 'equal)))
    (lint-declarations scope doc)
    (let* ((findings (lint-scope-results scope))
           (names (coerce (lint-scope-pending scope) 'vector))
           (layout (lint-layout scope names)))
      (dolist (region (document-regions doc))
        (checkpoint)
        (let* ((summary (or (lint-region scope region names layout)
                            (return-from analyze-clojure-lints results)))
               (shift (- (region-start region) (lint-summary-start summary))))
          (loop for (ns name node count) in (lint-summary-calls summary)
                for calls = (or (gethash ns groups)
                                (setf (gethash ns groups) (make-hash-table :test 'equal)))
                do (push (cons node count) (gethash name calls)))
          (dolist (item (lint-summary-results summary))
            (push (if (zerop shift) item
                      (list* (+ shift (first item)) (+ shift (second item)) (cddr item)))
                  findings))))
      ;; Unused namespace and private Var checks combine uses from every
      ;; region, including those after the declaration. Always redo them.
      (setf (lint-scope-results scope) findings)
      (unless (lint-scope-ambiguous scope)
        (loop for entry across names do (lint-unused scope entry)))
      (let ((dependencies (when (plusp (hash-table-count groups))
                            (check-required-calls session scope groups))))
        (emit-lint-findings session doc (lint-scope-results scope) results)
        (setf (document-dependencies doc) dependencies)))
    results))
