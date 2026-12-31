;;;; One serialized dispatcher per stdio connection. The host frames lines
;;;; and performs the platform operations behind the tools.
(defpackage #:miricl-mcp (:use #:cl))
(in-package #:miricl-mcp)

(defvar *state* :new)
(defvar *request-id*)
(defparameter *versions* '("2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"))

(defun fail (code message)
  (throw 'failure
    (js:object "jsonrpc" "2.0" "id" *request-id*
               "error" (js:object "code" code "message" message))))

(defun object-p (value)
  (and (js:valuep value) (equal (js:typeof value) "object")
       (not (js:strict-equal value js:+null+))
       (not (js:from-js (js:invoke (js:global "Array") "isArray" value)))))

(defun present-p (object key)
  (js:from-js (js:invoke (js:global "Object") "hasOwn" object key)))

(defun field (object key &optional (default js:+undefined+))
  (if (present-p object key) (js:from-js (js:property object key)) default))

(defun elements (array)
  (loop for i below (truncate (field array "length")) collect (field array i)))

(defun safe-integer-p (value)
  (js:from-js (js:invoke (js:global "Number") "isSafeInteger" value)))

(defun tool (name description required properties &key read-only alternatives)
  (let ((schema (js:object "type" "object" "properties" properties
                           "required" (apply #'js:array required) "additionalProperties" nil)))
    (when alternatives
      (setf (js:property schema "oneOf")
            (apply #'js:array (loop for key in alternatives
                                   collect (js:object "required" (js:array key))))))
    (js:object "name" name "description" description "inputSchema" schema
               "annotations" (js:object "readOnlyHint" read-only))))

(defun page-options (properties)
  (js:invoke (js:global "Object") "assign" properties
             (js:object
              "field" (js:object "type" "string" "enum" (js:array "output" "backtrace" "value" "error")
                                 "description" "Read one text field, default output when paging.")
              "contains" (js:object "type" "string" "description" "Keep lines containing this literal text.")
              "offset" (js:object "type" "integer" "minimum" 0 "description" "Skip this many matching lines.")
              "limit" (js:object "type" "integer" "minimum" 0 "description" "Return at most this many matching lines. Full output is retained."))))

(defparameter *tools*
  (let ((text (js:object "type" "string"))
        (kind (js:object "type" "string" "enum" (js:property (js:module "miricl-mcp") "kinds")
                         "description" (js:property (js:module "miricl-mcp") "kindDescription")))
        (image (js:object "type" "string" "description"
                          "Project-relative executable snapshot (.wasm or .wasm.gz) for non-host kinds only. Use only trusted images."))
        (port (js:object "type" "integer" "minimum" 1 "maximum" 65535))
        (page-id (js:object "type" "string" "description" "Require the live browser connection reported by repl_sessions. Changes on reload."))
        (wait (js:object "type" "integer" "minimum" 0 "description"
                         "Milliseconds to wait. Defaults to 5000 for start and eval, 0 for result. Timing out does not cancel the request.")))
    (list
     (tool "repl_sessions" "Find live REPLs, versions, changed inputs, current and last request IDs. Reuse an existing session when appropriate."
           nil (js:object "name" text) :read-only t)
     (tool "repl_start"
           "Start a local process. Use lowercase a-z, digits and hyphens for the name. Startup can execute project code. If pending, poll repl_result with the returned id. Use a new name after rebuilding to pick up changed inputs."
           (if (present-p (js:module "miricl-mcp") "defaultKind") '("name") '("name" "kind"))
           (js:object "name" text "kind" kind "image" image "waitMs" wait))
     (tool "dev_start"
           "Serve a trusted project directory on loopback. Returns a URL and a session named after the directory by default. Uses dev.html or index.html. An app using the local miricl-loader.mjs with development enabled connects automatically. See repl_sessions for browser state."
           '("directory") (js:object "directory" text "name" text "page" text
                                     "httpPort" port "websocketPort" port "waitMs" wait
                                     "browser" (js:object "type" "string" "enum" (js:array "manual" "headless")
                                                          "description" "Open the URL yourself (default) or launch an isolated headless Chromium.")))
     (tool "dev_reload"
           "Reload the specified live page, discarding unsaved changes in that page. Returns the new connection ID when the replacement VM connects. Poll repl_result if pending."
           '("name" "instance" "browserId") (js:object "name" text "instance" text "browserId" page-id "waitMs" wait))
     (tool "repl_eval"
           "Execute arbitrary local code in a named REPL. This can change session state and files. Supply code or a project-relative file. Pass instance to require a specific session. If pending, use the returned id with repl_result."
           '("name") (page-options
                      (js:object "name" text "code" text "file" text "waitMs" wait "instance" text "browserId" page-id
                                 "key" (js:object "type" "string" "description"
                                                  "Requires instance. Retrying the same input with this key retrieves the original result.")))
           :alternatives '("code" "file"))
     (tool "repl_compare"
           "Execute the same code or file in distinct sessions of one language in order. Review each result independently. If one is pending, the remaining targets are listed in notStarted."
           '("names") (page-options
                       (js:object "names" (js:object "type" "array" "items" text "minItems" 2 "uniqueItems" t)
                                  "code" text "file" text "waitMs" wait))
           :alternatives '("code" "file"))
     (tool "repl_inspect"
           "Inspect the installed function in a miricl compiler session. Request a summary or disassemble the actual entry or worker without recompiling. Pass the package and symbol separately."
           '("name" "symbol") (page-options
                               (js:object "name" text "instance" text "package" text "symbol" text
                                          "view" (js:object "type" "string" "enum" (js:array "summary" "entry" "worker"))
                                          "waitMs" wait)))
     (tool "repl_result" "Retrieve a startup or evaluation by id, including after reconnecting. Use field and limit to page through saved output."
           '("name" "id") (page-options (js:object "name" text "id" text "waitMs" wait)) :read-only t)
     (tool "repl_stop" "Drain accepted requests and close an MCP-started REPL matching the instance token. This discards live state."
           '("name" "instance") (js:object "name" text "instance" text "waitMs" wait))
     (tool "image_size"
           "Measure raw, download and section byte counts of a project-relative .wasm or .wasm.gz image and optionally compare it with a baseline image."
           '("file") (js:object "file" text "baseline" text) :read-only t))))

;; Validate the same small schema vocabulary advertised by tools/list.
(defun argument-error (schema args)
  (dolist (key (elements (field schema "required")))
    (unless (present-p args key)
      (return-from argument-error (format nil "Missing required argument ~A" key))))
  (let ((properties (field schema "properties"))
        (keys (js:invoke (js:global "Object") "keys" args)))
    (loop for i below (truncate (field keys "length"))
          for key = (field keys i) for spec = (field properties key) do
      (when (eq spec js:+undefined+)
        (return-from argument-error (format nil "Unknown argument ~A" key)))
      (let ((value (field args key)))
        (cond ((equal (field spec "type") "array")
               (unless (and (js:from-js (js:invoke (js:global "Array") "isArray" value))
                            (>= (field value "length") (field spec "minItems"))
                            (let ((seen (make-hash-table :test 'equal)))
                              (loop for item in (elements value)
                                    always (and (stringp item) (not (gethash item seen))
                                                (setf (gethash item seen) t)))))
                 (return-from argument-error "Supply at least two distinct session names")))
              ((equal (field spec "type") "integer")
               (unless (and (safe-integer-p value) (>= value (field spec "minimum"))
                            (or (not (present-p spec "maximum")) (<= value (field spec "maximum"))))
                 (return-from argument-error (format nil "~A must be ~A" key
                    (if (present-p spec "maximum") "a port from 1 to 65535" "a nonnegative safe integer")))))
              ((not (stringp value))
               (return-from argument-error (format nil "~A must be a string" key)))
              ((and (present-p spec "enum")
                    (not (js:from-js (js:invoke (field spec "enum") "includes" value))))
               (return-from argument-error (format nil "Unsupported ~A" key)))))))
  (when (present-p schema "oneOf")
    (let ((choices (loop for option in (elements (field schema "oneOf"))
                         collect (field (field option "required") 0))))
      (unless (= 1 (loop for key in choices count (present-p args key)))
        (format nil "Supply exactly one of ~{~A~^, ~}" choices)))))

(defun call-tool (params)
  (when (present-p params "task") (fail -32602 "Task execution is unsupported"))
  (let* ((name (field params "name"))
         (tool (find name *tools* :test #'equal :key (lambda (item) (field item "name"))))
         (args (field params "arguments" (js:object))))
    (unless tool (fail -32602 "Unknown or missing tool name"))
    (unless (object-p args) (fail -32602 "Tool arguments must be an object"))
    (let* ((problem (argument-error (field tool "inputSchema") args))
           (data (if problem (js:object "error" problem)
                     (js:await-invoke (js:module "miricl-mcp") "run" name args)))
           (text (js:invoke (js:global "JSON") "stringify" data)))
      (js:object "content" (js:array (js:object "type" "text" "text" text))
                 "structuredContent" data "isError" (present-p data "error")))))

(defun initialize (params)
  (unless (eq *state* :new) (fail -32600 "Already initialized"))
  (let ((version (field params "protocolVersion")) (client (field params "clientInfo")))
    (unless (and (stringp version) (object-p (field params "capabilities"))
                 (object-p client) (stringp (field client "name")) (stringp (field client "version")))
      (fail -32602 "Expected protocolVersion, capabilities and clientInfo with name and version"))
    (setf *state* :starting)
    (js:object "protocolVersion" (or (find version *versions* :test #'equal) (first *versions*))
               "capabilities" (js:object "tools" (js:object))
               "serverInfo" (js:object "name" "miricl-mcp"
                                       "version" (js:property (js:module "miricl-mcp") "version")))))

(defun request (method params)
  (unless (object-p params) (fail -32602 "Expected a params object"))
  (cond ((equal method "ping") (js:object))
        ((equal method "initialize") (initialize params))
        ((not (eq *state* :ready)) (fail -32002 "Server not initialized"))
        ((equal method "tools/list")
         (when (present-p params "cursor") (fail -32602 "Invalid cursor"))
         (js:object "tools" (apply #'js:array *tools*)))
        ((equal method "tools/call") (call-tool params))
        (t (fail -32601 "Method not found"))))

(defun dispatch (line)
  (let ((*request-id* js:+null+))
    (catch 'failure
      (handler-case
          (let* ((message (handler-case (js:invoke (js:global "JSON") "parse" line)
                            (js:javascript-error () (fail -32700 "Parse error"))))
                 (method (and (object-p message) (js:strict-equal (js:property message "jsonrpc") "2.0")
                              (js:property message "method"))))
            (unless (and method (equal (js:typeof method) "string")
                         (not (present-p message "result")) (not (present-p message "error")))
              (fail -32600 "Invalid request"))
            (unless (present-p message "id")
              (when (and (eq *state* :starting) (js:strict-equal method "notifications/initialized")
                         (or (not (present-p message "params")) (object-p (js:property message "params"))))
                (setf *state* :ready))
              (return-from dispatch js:+undefined+))
            ;; Echo the original JS value. Reject numbers JSON.parse may have rounded.
            (let ((id (js:property message "id")))
              (unless (or (equal (js:typeof id) "string") (safe-integer-p id))
                (fail -32600 "Expected a string or safe integer request id"))
              (setf *request-id* id))
            (js:object "jsonrpc" "2.0" "id" *request-id*
                       "result" (request (js:from-js method) (field message "params" (js:object)))))
        (js:decoding-error () (fail -32602 "Invalid Unicode string"))
        (error () (fail -32603 "Internal error"))))))

(js:invoke (js:module "miricl-mcp") "listen" (js:callback #'dispatch :async t))
