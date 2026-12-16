;;;; Print directly to a quota-aware character stream so even a lazy
;;;; unbounded sequence can be truncated without first realizing it.
(in-package #:miriclj.nrepl)

(session-option "nrepl.middleware.print/*print-fn*")
(session-option "nrepl.middleware.print/*stream?*" :false)
(session-option "nrepl.middleware.print/*buffer-size*" 1024)
(session-option "nrepl.middleware.print/*quota*")
(session-option "nrepl.middleware.caught/*caught-fn*")

(defvar *print-function* nil)
(defvar *caught-function* nil)

(defun resolve-hook (request key error-key)
  (let* ((name (field request key)) (var (qualified-var name)))
    ;; CIDER sends these wrapper names even when cider-nrepl is absent.
    ;; An actual guest Var with the requested name always has priority.
    (when (and (not var) (equal key "nrepl.middleware.print/print"))
      (cond ((equal name "cider.nrepl.pprint/pr") (setf var :cider-pr))
            ((member name '("cider.nrepl.pprint/clojure-pprint" "cider.nrepl.pprint/pprint")
                     :test #'equal)
             (setf var :cider-pprint))))
    (when (and name (not var))
      (respond request "status" (list error-key)
               error-key (format nil "Couldn't resolve var ~A" name)))
    var))

(defun print-setting (request key)
  (let ((prefix "nrepl.middleware.print/"))
    (field request (concatenate 'string prefix key)
           (miriclj::read-var (concatenate 'string prefix "*" key "*")))))

(defun request-printer (request)
  (resolve-hook request "nrepl.middleware.print/print" "nrepl.middleware.print/error"))

(defun cider-print (request value stream pretty)
  ;; Keep lazy collections on the quota-aware stream. A soft margin breaks
  ;; at element boundaries without looking ahead or printing elements twice.
  (let* ((options (field request "nrepl.middleware.print/options"))
         (options (if (or (null options) (hash-table-p options)) options
                      (error "Expected a CIDER print options map.")))
         (limit (and options (gethash "length" options)))
         (level (and options (gethash "level" options)))
         (margin (and pretty (or (and options (gethash "right-margin" options)) 72)))
         (readably (miriclj::print-readably-p)))
    (unless (and (or (null limit) (typep limit '(integer 0 *)))
                 (or (null level) (typep level '(integer 0 *)))
                 (or (null margin) (typep margin '(integer 1 *))))
      (error "Invalid CIDER print length, level or right margin."))
    (unless (or limit level margin)
      (return-from cider-print (miriclj::write-clj-value value stream readably)))
    (when margin (setf (output-column stream) 0))
    (labels ((separate (depth)
               (if (and margin (>= (output-column stream) (1- margin)))
                   (progn (terpri stream)
                          (loop repeat (min depth (floor margin 2)) do (write-char #\Space stream)))
                   (write-char #\Space stream)))
             (emit (item depth)
               (cond
                 ((not (or (miriclj::collection-p item) (miriclj::record-value-p item)))
                  (miriclj::write-clj-value item stream readably))
                 ((and level (>= depth level)) (write-char #\# stream))
                 ((>= depth 128) (error "CIDER print nesting limit exceeded."))
                 (t
                  (let* ((record (miriclj::record-value-p item))
                         (kind (if record :map (miriclj::collection-kind item))))
                    (when record (format stream "#~A" (miriclj::language-class-name (class-of item))))
                    (write-string (case kind (:map "{") (:set "#{") (:vector "[") (t "(")) stream)
                    (loop for cursor = (miriclj::seq-value item) then (miriclj::seq-next cursor)
                          while cursor for index from 0 do
                      (when (plusp index) (separate (1+ depth)))
                      (when (and limit (>= index limit)) (write-string "..." stream) (return))
                      (let ((child (miriclj::seq-first cursor)))
                        (if (eq kind :map)
                            (progn (emit (miriclj::value-get child 0) (1+ depth))
                                   (separate (1+ depth))
                                   (emit (miriclj::value-get child 1) (1+ depth)))
                            (emit child (1+ depth)))))
                    (write-char (case kind ((:map :set) #\}) (:vector #\]) (t #\))) stream))))))
      (emit value 0))))

(defun print-to-stream (request value stream)
  (let ((default (miriclj::read-var "nrepl.middleware.print/*print-fn*")))
    (cond ((member *print-function* '(:cider-pr :cider-pprint))
           (cider-print request value stream (eq *print-function* :cider-pprint)))
          (*print-function*
           (let ((options (field request "nrepl.middleware.print/options")))
             (miriclj::invoke-value-3 *print-function* value stream (and options (option-value options)))))
          (default (miriclj::invoke-value-2 default value stream))
          (t (miriclj::write-clj-value value stream (miriclj::print-readably-p))))))

(defun print-field (request response key)
  (let* ((streaming (miriclj::truthy-p (print-setting request "stream?")))
         (limit (and streaming (print-setting request "buffer-size")))
         (quota (print-setting request "quota"))
         (truncated "nrepl.middleware.print/truncated"))
    (unless (and (or (not streaming) (typep limit '(integer 1 1048576)))
                 (or (null quota) (typep quota '(integer 0 *))))
      (error "Invalid nREPL print quota or buffer size."))
    (let* ((stream (make-instance 'reply-stream :request request :key key :limit limit
                                  :quota (if streaming quota (min (or quota *frame-limit*) 2097152))))
           (short
             (unwind-protect
                  (catch stream
                    (print-to-stream request (gethash key response) stream)
                    nil)
               (unwind-protect (miricl-gray:stream-finish-output stream)
                 (setf (stream-request stream) nil)))))
      (cond (streaming
             (remhash key response)
             (when short (respond request "status" (list truncated))))
            (t
             (setf (gethash key response) (get-output-stream-string (output-buffer stream)))
             (when short
               (pushnew truncated (gethash "status" response) :test #'equal)
               (push key (gethash "nrepl.middleware.print/truncated-keys" response))))))))

(defun print-response (request response key)
  (let ((keys (field request "nrepl.middleware.print/keys" (list key))))
    (unless (and (listp keys) (every #'stringp keys)) (error "Expected a list of print keys."))
    (unless (member key keys :test #'equal)
      (setf (gethash key response) (wire-value (gethash key response))))
    (dolist (name (loop for field being the hash-keys of response collect field))
      (when (member name keys :test #'equal)
        (print-field request response name)))
    (flush-output)
    (reply request response)))

(defun eval-options (&rest options)
  (apply #'dict
         "nrepl.middleware.print/print" "Qualified function of value, writer and options."
         "nrepl.middleware.print/options" "Options passed to the printer."
         "nrepl.middleware.print/keys" "Response fields to print."
         "nrepl.middleware.print/stream?" "Send printed values in chunks."
         "nrepl.middleware.print/buffer-size" "Chunk size in bytes."
         "nrepl.middleware.print/quota" "Maximum UTF-8 bytes for each printed field."
         "nrepl.middleware.caught/caught" "Qualified function of an exception."
         "nrepl.middleware.caught/print?" "Return the printed exception."
         "out-limit" "Maximum bytes in a buffered output chunk."
         options))
