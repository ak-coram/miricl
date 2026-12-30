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

(defun cider-print-options (options pretty)
  ;; Bencode has no boolean type. Decode only the options this printer
  ;; understands, then use the same validation as the Clojure entry points.
  (unless (or (null options) (hash-table-p options))
    (error "Expected a CIDER print options map."))
  (let ((args nil))
    (when options
      (dolist (name (if pretty '("right-margin" "width" "length" "level" "js" "realize" "full")
                        '("length" "level")))
        (multiple-value-bind (value found) (gethash name options)
          (when found
            (when (member name '("js" "realize" "full") :test #'equal)
              (setf value (cond ((query-flag value) t)
                                ((member value '(nil "nil" "false" "0" 0) :test #'equal) :false)
                                (t (error "Expected a boolean for ~A." name)))))
            (push (miriclj::keyword-value name) args)
            (push value args)))))
    (miriclj::pprint-options (nreverse args) nil)))

;; A logical block normally buffers the entire value. On nREPL we can
;; decide a fill break after one element, and a linear break as soon as the
;; map overflows. Keep only the undecided part of the current line. Replay
;; characters and measured JS fragments, never the objects being printed.
(defun cider-layout (stream)
  ;; Each block remembers its indent and whether the whole block or just
  ;; the preceding element contains a newline.
  (let ((blocks nil) (pending nil) (depth 0) (width 0) (linear nil))
    (labels ((broken ()
               (when blocks (setf (second (car blocks)) t (third (car blocks)) t)))
             (newline ()
               (terpri stream)
               (loop repeat (caar blocks) do (write-char #\Space stream))
               (setf (second (car blocks)) t (third (car blocks)) nil))
             (flush-line (wrap)
               (let ((events (cdr (nreverse pending))))
                 (setq pending nil depth 0 width 0)
                 (if wrap (newline) (write-char #\Space stream))
                 ;; When the whole section fits, all of its nested breaks
                 ;; fit too. Avoid measuring a wide map once per entry.
                 (dolist (event events)
                   (emit (if (and (not wrap) (member event '(:linear :fill))) #\Space event)))))
             (emit (event)
               (cond
                 (pending
                  (cond
                    ((and (zerop depth) (or (eq event :close) (and (not linear) (eq event :fill))))
                     (flush-line nil)
                     (emit event))
                    (t
                     (push event pending)
                     (case event
                       (:open (incf depth))
                       (:close (decf depth))
                       (t (incf width (if (consp event) (car event) 1))))
                     ;; Either a separator or the closing delimiter follows.
                     (cond ((or (eql event #\Newline)
                                (> (+ (output-column stream) width 1) *print-right-margin*))
                            (flush-line t))
                           ((and (output-remaining stream) (> width (output-remaining stream)))
                            (flush-line nil))))))
                 ((eq event :open) (push (list (output-column stream) nil nil) blocks))
                 ((eq event :close) (when (second (pop blocks)) (broken)))
                 ((member event '(:linear :fill))
                  (setq linear (eq event :linear))
                  (cond ((if linear (second (car blocks)) (third (car blocks))) (newline))
                        ((eql 0 (output-remaining stream)) (write-char #\Space stream))
                        (t (setq pending (list :break) width 1))))
                 ((consp event)
                  (let ((text (funcall (cdr event) (output-column stream))))
                    (when (find #\Newline text) (broken))
                    (write-string text stream)))
                 (t
                  (when (eql event #\Newline) (broken))
                  (write-char event stream)))))
      ;; Unbounded JS writes chunks while the surrounding logical block is
      ;; still being measured. Give it the same flat column as PPRINT.
      (let ((column (output-column stream)))
        (lambda (event)
          (if (eq event :column)
              column
              (progn
                (case event
                  ((:open :close))
                  (#\Newline (setq column 0))
                  (t (incf column (if (consp event) (car event) 1))))
                (emit event))))))))

(defun cider-print-plain (value stream readably settings)
  (let ((depth 0))
    (flet ((plain (event)
             (case event
               (:open (when (> (incf depth) 128) (error "CIDER print nesting limit exceeded.")))
               (:close (decf depth))
               (t (write-char #\Space stream)))))
      (miriclj::write-clj-value value stream readably nil 0 (list* nil :events #'plain settings)))))

(defun print-session-value (value stream &optional cider settings)
  ;; Request-local options override the session's defaults. Diagnostic
  ;; previews still use their own bounded, non-dispatching traversal.
  (let* ((dup (miriclj::print-dup-p)) (readably (or dup (miriclj::print-readably-p)))
         (layout (miriclj::print-layout readably dup)))
    (if cider
        (cider-print-plain value stream readably (append settings (cdr layout)))
        (miriclj::write-clj-value value stream readably nil 0 layout))))

(defun cider-print (request value stream pretty)
  (let ((settings (cider-print-options (field request "nrepl.middleware.print/options") pretty)))
    (if pretty
        (let ((events (cider-layout stream)))
          (miriclj::write-pprint value (make-instance 'layout-stream :events events) settings events))
        (print-session-value value stream t settings))))

(defun print-to-stream (request value stream)
  (let ((default (miriclj::read-var "nrepl.middleware.print/*print-fn*")))
    (cond ((member *print-function* '(:cider-pr :cider-pprint))
           (cider-print request value stream (eq *print-function* :cider-pprint)))
          (*print-function*
           (let ((options (field request "nrepl.middleware.print/options")))
             (miriclj::invoke-value-3 *print-function* value stream (and options (option-value options)))))
          (default (miriclj::invoke-value-2 default value stream))
          (t (print-session-value value stream)))))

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
