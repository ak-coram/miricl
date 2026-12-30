;;;; LSP 3.18. One serialized dispatcher owns the entire session, including
;;;; incremental edits, query snapshots, and all writes to the stream.
(in-package #:miricl-lsp)

(js:define-import watch-client ("miriclLsp" "watch") (:i32) :void)

(defun choose-encoding (capabilities)
  (let ((offered (field (field capabilities "general") "positionEncodings")))
    (or (when (json-array-p offered)
          (find-if (lambda (item) (member item '("utf-16" "utf-8" "utf-32") :test #'equal))
                   (elements offered)))
        "utf-16")))

(defun initialize (session params)
  (unless (eq (session-state session) :new) (fail -32600 "Already initialized"))
  (let* ((caps (field params "capabilities"))
         (text (field caps "textDocument"))
         (pid (field params "processId"))
         (pull (json-object-p (field text "diagnostic"))))
    (unless (and (json-object-p caps)
                 (or (eq pid js:+null+) (eq pid js:+undefined+) (integer-value pid 0)))
      (invalid))
    (when (and (session-stdio session) (integer-value pid 1))
      (watch-client (truncate pid)))
    (let ((reply (js:object
                  "positionEncoding" (choose-encoding caps)
                  "textDocumentSync" (js:object "openClose" t "change" 2 "save" t)
                  "completionProvider" (js:object "triggerCharacters" (js:array "/" ":" "\""))
                  "hoverProvider" t
                  "signatureHelpProvider" (js:object "triggerCharacters" (js:array "(" " "))
                  "foldingRangeProvider" t "selectionRangeProvider" t
                  "documentFormattingProvider" t
                  "documentRangeFormattingProvider" (js:object "rangesSupport" t)
                  "documentOnTypeFormattingProvider" (js:object "firstTriggerCharacter" (string #\Newline))
                  "referencesProvider" t "documentHighlightProvider" t "workspaceSymbolProvider" t
                  "definitionProvider" t "documentSymbolProvider" t)))
      (initialize-folding session text)
      (when (initialize-provider session) (setf (session-project session) (make-project)))
      (when pull
        (js:define-data-property reply "diagnosticProvider"
          (js:object "interFileDependencies" t "workspaceDiagnostics" nil)))
      (setf (session-encoding session) (field reply "positionEncoding")
            (session-pull session) pull
            (session-publish-version session)
            (eq t (field (field text "publishDiagnostics") "versionSupport"))
            (session-hierarchy session)
            (eq t (field (field text "documentSymbol") "hierarchicalDocumentSymbolSupport"))
            (session-state session) :starting)
      (js:object "capabilities" reply "serverInfo" (js:object "name" "miriclj")))))

(defun forget-publication (session uri)
  (setf (session-pending-diagnostics session)
        (delete uri (session-pending-diagnostics session) :key #'car :test #'equal)))

(defun queue-publication (session uri)
  ;; Changes to one file must not postpone diagnostics in another.
  ;; Keep deadlines in insertion order. Never queue a document.
  (let ((deadline (+ (get-internal-real-time) (ceiling internal-time-units-per-second 8))))
    (setf (session-pending-diagnostics session)
          (nconc (session-pending-diagnostics session) (list (cons uri deadline))))))

(defun refresh-callers (session &optional provider (affected :all))
  (unless (session-pull session)
    (maphash
     (lambda (uri doc)
       (when (and (document-version doc) (not (eq provider doc)) (document-lint doc)
                  (dependencies-changed-p session doc affected))
         (setf (document-lint doc) nil (document-dependencies doc) nil)
         (queue-publication session uri)))
     (session-documents session))))

(defun publish (session uri doc &optional changed)
  (unless (session-pull session)
    (forget-publication session uri)
    (when changed
      (queue-publication session uri)
      (return-from publish))
    (let ((params (js:object "uri" uri "diagnostics"
                             (if doc (diagnostics session doc) (js:array)))))
      (when (and doc (session-publish-version session))
        (js:define-data-property params "version" (document-version doc)))
      (send-message session (js:object "jsonrpc" "2.0"
                                      "method" "textDocument/publishDiagnostics"
                                      "params" params)))
    (refresh-callers session doc (affected-namespaces session uri doc))))

(defun synchronize (session method params)
  (let* ((uri (document-uri-of params))
         (item (field params "textDocument"))
         (old (gethash uri (session-documents session))))
    (if (equal method "textDocument/didClose")
        (progn (set-document session uri nil) (invalidate-project session) (publish session uri nil))
        (let ((open (equal method "textDocument/didOpen"))
              (version (or (integer-value (field item "version")) (invalid))))
          (when (or open (and old (document-version old) (> version (document-version old))))
            (when open (project-open session uri))
            (let ((committed nil))
              (unwind-protect
                   (let ((doc (if open (snapshot uri version (text-field item "text"))
                                  (apply-edits session old uri version (field params "contentChanges")))))
                     (set-document session uri doc)
                     (setf committed t)
                     (unless (session-pull session) (invalidate-project session))
                     (publish session uri doc (not open)))
                ;; A missing edit makes subsequent offsets meaningless. Keep
                ;; just a version marker until a full replacement or reopen.
                (unless committed
                  (set-document session uri (make-document :uri uri :version version))
                  (publish session uri nil)))))))))

(defun notification (session method params)
  (cond ((equal method "exit")
         (setf (session-state session)
               (if (eq (session-state session) :shutdown) :exited :aborted)))
        ((and (eq (session-state session) :starting) (equal method "initialized"))
         (setf (session-state session) :ready))
        ((and (eq (session-state session) :ready) (equal method "workspace/didChangeWatchedFiles"))
         (invalidate-project session))
        ((and (eq (session-state session) :ready) (equal method "textDocument/didSave"))
         ;; A save can update a guest file within the same timestamp tick.
         (invalidate-project session)
         (clear-source-cache session)
         (refresh-callers session))
        ((and (eq (session-state session) :ready)
              (member method '("textDocument/didOpen" "textDocument/didChange"
                               "textDocument/didClose") :test #'equal))
         (synchronize session method params))))

(defun request (session method params)
  (cond ((equal method "initialize") (initialize session params))
        ((eq (session-state session) :new) (fail -32002 "Server not initialized"))
        ((eq (session-state session) :shutdown) (fail -32600 "Server shut down"))
        ((equal method "shutdown") (setf (session-state session) :shutdown) js:+null+)
        ((not (eq (session-state session) :ready)) (fail -32002 "Expected initialized"))
        (t (checkpoint) (reconcile session method) (query session method params))))

(defun message-id (message)
  (let ((id (field message "id")))
    (cond ((eq id js:+undefined+) id) ((stringp id) id)
          (t (integer-value id)))))

(defun decode-job (message size)
  (handler-case
      (let ((method (and (json-object-p message) (equal "2.0" (field message "jsonrpc"))
                         (field message "method"))))
        (make-job :message message :method (when (stringp method) method)
                  :id (message-id message) :size size))
    (js:decoding-error () (make-job :size size))))

(defun dispatch (session job)
  (let* ((*job* job) (message (job-message job)) (id (job-id job)) (method (job-method job))
         (result nil)
         (failure
           (catch 'failure
             (handler-case
                 (progn
                   (when (eq message :parse-error) (fail -32700 "Parse error"))
                   (unless (and id method) (fail -32600 "Invalid request"))
                   (let ((params (field message "params")))
                     (when (eq id js:+undefined+)
                       (notification session method params)
                       (return-from dispatch))
                     (setf result (request session method params)))
                   nil)
               (miricl-net:socket-error (condition) (error condition))
               (js:decoding-error () (invalid))
               (error () (fail -32603 "Internal error"))))))
    (unless (and (eq id js:+undefined+) method)
      (send-message session
        (js:object "jsonrpc" "2.0" "id" (if (or (null id) (eq id js:+undefined+)) js:+null+ id)
                   (if failure "error" "result") (or failure result))))))
