;;;; Track the CIDER connection's view of live namespace mappings.
(in-package #:miriclj.nrepl)

(defvar *instrumented-vars* (make-hash-table :test 'eq))

(defun instrumented-vars ()
  (miricl-threads:without-interrupts
    (loop for var being the hash-keys of *instrumented-vars* using (hash-value root)
          for name = (miriclj::clj-var-qualified-name var)
          if (and (eq var (miriclj::find-var name))
                  (or (eq root (miriclj::clj-var-root var)) (eq root (cdr (active-var-trace var)))))
            collect name
          else do (remhash var *instrumented-vars*))))

(defun namespace-snapshot ()
  ;; Snapshot identities while iterating the tables. Do the metadata walk
  ;; and all serialization outside this critical section.
  (let ((snapshot (dict)))
    (flet ((record (kind name value)
             (let ((slash (position #\/ name)))
               (push (list kind (subseq name (1+ slash)) value)
                     (gethash (subseq name 0 slash) snapshot)))))
      (miricl-threads:without-interrupts
        (maphash (lambda (ns object) (declare (ignore object)) (setf (gethash ns snapshot) nil))
                 miriclj::*namespaces*)
        (maphash (lambda (key var)
                   (when (symbolp key)
                     (record :intern (symbol-name key)
                             (cons (miriclj::clj-var-macro-p var)
                                   (miriclj::reference-state-meta (miriclj::clj-var-state var))))))
                 miriclj::*vars*)
        (maphash (lambda (key ns) (record :alias key ns)) miriclj::*namespace-aliases*)
        (maphash (lambda (key name) (when (stringp name) (record :refer key name)))
                 miriclj::*namespace-refers*)))
    snapshot))

(defun state-metadata (entry)
  (let* ((meta (stored-meta-fields (cdr entry))) (args (gethash "arglists" meta)) (result (dict)))
    (when (car entry) (setf (gethash "macro" result) "true"))
    (dolist (key '("private" "dynamic" "deprecated" "test" "protocol" "const"))
      (when (miriclj::truthy-p (gethash key meta)) (setf (gethash key result) "true")))
    (when (or (miriclj::kindp args :list) (miriclj::kindp args :vector))
      (let ((wire (ignore-errors (wire-value args))))
        (when wire (setf (gethash "arglists" result) wire))))
    result))

(defun namespace-state (entries)
  (let ((interns (dict)) (aliases (dict)) (refers (dict)))
    (loop for (kind name value) in entries do
      (case kind
        (:intern (setf (gethash name interns) (state-metadata value)))
        (:alias (setf (gethash name aliases) (display-owner value)))
        ;; cider-resolve--var parses the namespace before the slash literally.
        (:refer
         (let* ((slash (position #\/ value))
                (owner (subseq value 0 slash)))
           (setf (gethash name refers) (concatenate 'string (display-owner owner) (subseq value slash)))))))
    (dict "interns" interns "aliases" aliases "refers" refers)))

(defun send-cider-state (request full)
  (let* ((session (request-session request)) (previous (session-cider-state session))
         (snapshot (namespace-snapshot)) (changed (dict)))
    (maphash (lambda (ns entries)
               (unless (and (not full) (hash-table-p previous)
                            (equal entries (gethash ns previous :missing)))
                 (setf (gethash ns changed) (namespace-state entries))))
             snapshot)
    ;; CIDER merges these entries into its cache even for cider/get-state.
    ;; An empty bencode list decodes to nil, clearing the cached namespace.
    ;; A namespace with no mappings still needs its ordinary dictionary.
    (when (hash-table-p previous)
      (loop for ns being the hash-keys of previous
            unless (nth-value 1 (gethash ns snapshot)) do (setf (gethash ns changed) nil)))
    (when (or full (plusp (hash-table-count changed)))
      (respond request "status" '("state") "repl-type" "clj" "changed-namespaces" changed))
    (setf (session-cider-state session) snapshot)
    nil))

(defun notify-cider-state (request)
  ;; Release displaced traced and instrumented functions even if this
  ;; session skips metadata or never opens the list of instrumented Vars.
  (when (plusp (hash-table-count *traced-vars*)) (traced-vars))
  (when *traced-namespaces* (traced-namespaces))
  (when (plusp (hash-table-count *instrumented-vars*)) (instrumented-vars))
  ;; A failed optional snapshot (e.g. excessive metadata) must not turn a
  ;; successful evaluation into an error. Retry on the next update.
  (when (session-cider-state (request-session request))
    (ignore-errors (send-cider-state request nil)))
  nil)

(defun undefine-mappings (ns sym)
  (unless (and (stringp ns) (gethash ns miriclj::*namespaces*))
    (error "Unknown namespace ~S." ns))
  (when (member ns '("clojure.core" "nrepl.server" "nrepl.version" "nrepl.middleware.print"
                     "nrepl.middleware.caught" "nrepl.middleware.lookup" "nrepl.middleware.completion")
                :test #'equal)
    (error "Cannot unmap runtime namespace ~A." ns))
  (let* ((prefix (concatenate 'string ns "/"))
         (target (when sym
                   (unless (and (stringp sym) (plusp (length sym))) (error "Invalid symbol ~S." sym))
                   (cond ((starts-with sym prefix) sym)
                         ((miriclj::namespace-separator sym) (error "Expected a symbol in ~A." ns))
                         (t (concatenate 'string prefix sym))))))
    (flet ((matches (key)
             (and (stringp key) (if target (equal key target) (starts-with key prefix)))))
      ;; Unmapping preserves existing Var objects held by compiled code.
      ;; A later definition must intern a fresh Var under the same key.
      (miricl-threads:without-interrupts
        (dolist (key (loop for key being the hash-keys of miriclj::*vars*
                           when (matches key) collect key))
          (forget-var-trace (miriclj::find-var key))
          (remhash (gethash key miriclj::*vars*) miriclj::*vars*)
          (remhash key miriclj::*vars*))
        (dolist (table (list miriclj::*namespace-refers* miriclj::*namespace-aliases*))
          (maphash (lambda (key value) (declare (ignore value))
                     (when (matches key) (remhash key table))) table))
        (unless sym
          (setf *traced-namespaces* (remove (gethash ns miriclj::*namespaces*) *traced-namespaces*)))))))

(defun state-operation (job)
  (if (equal (field job "op") "cider/get-state")
      (send-cider-state job t)
      (let ((all (equal (field job "op") "cider/undef-all")))
        (undefine-mappings (field job "ns") (unless all (or (field job "sym") (error "Missing sym."))))
        (notify-cider-state job)
        (dict "value" "nil"))))

(defun queue-state (request) (queue-job request #'state-operation))

(register "cider/get-state" 'queue-state "Report namespace mappings and subscribe to changes."
          (dict) (dict) (dict "changed-namespaces" "Interns, aliases and referrals by namespace."))
(register "cider/undef" 'queue-state "Remove one mapping from a namespace."
          (dict "ns" "Namespace." "sym" "Symbol to unmap.") (dict) (dict))
(register "cider/undef-all" 'queue-state "Remove the namespace's definitions, referrals and aliases."
          (dict "ns" "Namespace.") (dict) (dict))
