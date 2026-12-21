;;;; CIDER consumes one message per cause, then a separate terminal status.
;;;; Use the captured sites, never the current definition of a redefined Var.
(in-package #:miriclj.nrepl)

(defun cider-frame (name namespace site)
  (let* ((slash (miriclj::namespace-separator name))
         ;; CIDER locates the ns/fn suffix by searching after the final
         ;; space. Synthetic names such as "top level" need one token.
         (label (substitute #\- #\Space (if slash (subseq name (1+ slash)) name)))
         (source (getf site :source))
         (file (and (stringp source) (plusp (length source)) (char/= #\< (char source 0)) source))
         (frame (dict "name" name "ns" (if slash (subseq name 0 slash) namespace)
                      "fn" label
                      "file" (or file "NO_SOURCE_FILE")
                      "flags" (if file '("clj" "project") '("clj" "repl")))))
    (when slash (setf (gethash "var" frame) name))
    ;; CIDER accepts both absolute and project-relative filenames here.
    (when file (setf (gethash "file-url" frame) file))
    (when (getf site :line) (setf (gethash "line" frame) (getf site :line)))
    frame))

(defun cider-cause (condition record namespace)
  (let* ((site (getf record :primary))
         (frames (loop for frame in (getf record :frames)
                       when (miriclj::clojure-call-p frame)
                         collect (cider-frame (getf frame :name) namespace (getf frame :site))))
         (result (dict "class" (exception-name condition)
                       "message" (or (getf record :message) (princ-to-string condition))
                       "stacktrace" (or frames (when site (list (cider-frame "<toplevel>" namespace site)))))))
    (when (getf record :phase)
      (setf (gethash "phase" result) (string-downcase (symbol-name (getf record :phase)))))
    (when (getf record :data) (setf (gethash "data" result) (getf record :data)))
    (when (getf site :source) (setf (gethash "file" result) (getf site :source)))
    (when (getf site :line) (setf (gethash "line" result) (getf site :line)))
    (when (getf site :column) (setf (gethash "column" result) (getf site :column)))
    result))

(defun analyze-stacktrace (job)
  (let* ((session (request-session job))
         (condition (cdr (assoc (dynamic-var "*e") (session-bindings session))))
         (saved (session-diagnostic session))
         (report (and (eq (car saved) condition) (cdr saved)))
         (namespace (or (getf report :namespace) (session-name session))))
    (unless (typep condition 'condition)
      (return-from analyze-stacktrace (dict "status" '("no-error"))))
    (loop for record in (cons report (getf report :causes))
          while condition do
            (reply job (cider-cause condition record namespace))
            (setf condition (and (typep condition 'miriclj:clj-error)
                                 (miriclj:clj-error-cause condition))))
    nil))

(defun queue-stacktrace (request)
  (queue-job request #'analyze-stacktrace t))

(register "cider/analyze-last-stacktrace" 'queue-stacktrace
          "Show the last exception in the session with its Clojure call sites."
          (dict) (dict "session" "Evaluation session.")
          (dict "class" "Exception type." "message" "Condition report."
                "stacktrace" "Frames from the active expression outwards."))
