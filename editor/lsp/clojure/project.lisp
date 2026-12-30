;;;; Follow literal requires from open buffers, without executing the
;;;; application. Only the dispatcher updates a connection's declarations.
(in-package #:miricl-lsp)

(defstruct project dirty incomplete (spellings (make-hash-table :test 'equal)))

(defun project-incomplete-p (session)
  (let ((project (session-project session)))
    (and project (project-incomplete project))))

(defun invalidate-project (session)
  (when (session-project session) (setf (project-dirty (session-project session)) t)))

(defun project-open (session uri)
  (let* ((project (session-project session)) (key (and project (project-key session uri))))
    (when key
      ;; Retain the editor's spelling even when escapes or case differ.
      (let ((old (gethash key (project-spellings project))))
        (when (and old (not (equal uri old))) (set-document session old nil)))
      (setf (gethash key (project-spellings project)) uri))))

(defun project-text (provider file)
  (let ((text (js:from-js (js:await-invoke provider "text" file))))
    (when (stringp text) text)))

(defun refresh-requires (session &optional inbox)
  (let* ((project (session-project session)) (provider (session-provider session))
         (docs (session-documents session)) (spellings (project-spellings project))
         (seen (make-hash-table :test 'equal)) (saved (make-hash-table :test 'equal))
         (pending nil) (incomplete nil) (paths nil))
    (labels ((check-request ()
               ;; An idle refresh has no request ID to cancel. Let queued
               ;; edits take precedence and retry from the new snapshots.
               (when (and inbox (or (inbox-jobs inbox) (inbox-closed inbox)))
                 (return-from refresh-requires))
               (checkpoint))
             (enqueue (doc)
               (dolist (name (document-requires doc))
                 (unless (gethash name seen)
                   (setf (gethash name seen) t)
                   (push name pending))))
             (probe (name file)
               (check-request)
               (let* ((path (js:from-js (js:invoke provider "sourceUri" file)))
                      (key (project-key session path))
                      (uri (or (gethash key spellings) path))
                      (old (gethash uri docs)))
                 (cond ((null key) nil)
                       ;; Even an empty buffer hides the saved declaration.
                       ((and old (document-version old)) t)
                       (t
                        (let ((text (project-text provider file)))
                          (when text
                            (let ((doc (if (and old (equal text (document-text old))) old
                                           (let ((new (snapshot uri nil text)))
                                             (index-closed-document new)
                                             new))))
                              (if (member name (document-provides doc) :test #'equal)
                                  (progn (setf (gethash uri saved) doc) (enqueue doc))
                                  (setf incomplete t)))
                            ;; An existing file with the wrong namespace is
                            ;; an error, never a reason to try another root.
                            t)))))))
      (maphash (lambda (uri doc)
                 (declare (ignore uri))
                 (when (document-version doc)
                   (check-request)
                   (ensure-analyzed doc)
                   (enqueue doc)))
               docs)
      (when pending
        (handler-case
            (multiple-value-setq (paths incomplete)
              (miriclj::project-classpath (project-text provider "deps.edn")
                 (lambda () (check-request) (project-text provider "deps/@classpath.edn")) t))
          (error () (setf incomplete t))))
      (loop while (and pending paths) for name = (pop pending) do
        (check-request)
        (handler-case
            (miriclj::find-namespace-source name paths (lambda (file) (probe name file)))
          (error () (setf incomplete t))))
      ;; Cancellation leaves the previous complete set in place. Never
      ;; publish a half-updated dependency chain.
      (check-request)
      (let ((*job* nil) (changed (not (eq incomplete (project-incomplete project)))))
        (maphash (lambda (uri doc)
                   (unless (or (document-version doc) (gethash uri saved))
                     (set-document session uri nil)
                     (setf changed t)))
                 docs)
        (maphash (lambda (uri doc)
                   (unless (eq doc (gethash uri docs))
                     (set-document session uri doc)
                     (setf (gethash (project-key session uri) spellings) uri changed t)))
                 saved)
        (maphash (lambda (key uri) (unless (gethash uri docs) (remhash key spellings))) spellings)
        (setf (project-incomplete project) incomplete (project-dirty project) nil)
        (when changed
          (clear-source-cache session)
          (refresh-callers session))))))

(defun scan-idle (session inbox)
  (let ((project (session-project session)))
    (when (and project (project-dirty project) (eq (session-state session) :ready)
               (not (inbox-jobs inbox)) (not (inbox-closed inbox)))
      (refresh-requires session inbox))))

(defun reconcile (session method)
  (when (and (session-project session)
             (member method '("workspace/symbol" "textDocument/definition"
                              "textDocument/references" "textDocument/hover"
                              "textDocument/signatureHelp" "textDocument/diagnostic"
                              "textDocument/completion" "textDocument/documentHighlight")
                     :test #'equal))
    ;; Recheck contents on demand even without a watcher or mtime change.
    (refresh-requires session)))
