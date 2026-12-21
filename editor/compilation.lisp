(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defun miricl-location (site)
  (let ((buffer (miricl-editor::source-buffer site)) (start (getf site :start)))
    (if (and buffer start)
        ;; SLIME interprets :POSITION as a byte offset, SLY as characters.
        ;; Both interpret :OFFSET in characters relative to a buffer point.
        (make-location buffer (list :offset 1 start))
        (make-error-location "No source location is available."))))

(defimplementation buffer-first-change (filename)
  (miricl-editor::forget-buffer filename)
  nil)

(defun miricl-note (record condition)
  (let* ((site (getf record :primary))
         (steps (getf record :expansion))
         (severity (cond ((typep condition 'style-warning) :style-warning)
                         ((eq (getf record :phase) :read) :read-error)
                         (t (getf record :severity)))))
    (signal 'compiler-condition :original-condition condition
            :severity severity :message (getf record :message)
            :location (miricl-location site)
            :source-context (if steps
                                (miricl-debugger:format-diagnostic record)
                                (getf site :excerpt)))))

(defimplementation call-with-compilation-hooks (func)
  (let ((miricl-debugger:*compiler-notes* t)
        (miricl-debugger:*diagnostic-observer* #'miricl-note))
    (funcall func)))

(defun miricl-compile (policy thunk)
  ;; A handled error or returning SIGNAL must never fail a compilation.
  ;; Capture an escaping compiler condition while the reader's occurrence
  ;; and the macroexpansion stack are still live.
  (let ((tag (list nil)))
    (catch tag
      (let ((*debugger-hook*
              (lambda (condition hook)
                (declare (ignore hook))
                (miricl-note (miricl-debugger:condition-diagnostic condition) condition)
                (throw tag (values nil t t)))))
        (with-compilation-hooks ()
          (miricl-editor::call-with-policy policy thunk))))))

(defimplementation #+miricl-swank-build swank-compile-string
                   #+miricl-slynk-build slynk-compile-string
    (string &key buffer position filename line column policy)
  (values (miricl-compile policy
            (lambda () (miricl-editor::compile-region string buffer position filename line column)))))

(defimplementation #+miricl-swank-build swank-compile-file
                   #+miricl-slynk-build slynk-compile-file
    (input-file output-file load-p external-format &key policy)
  (miricl-compile policy
    (lambda ()
      (multiple-value-bind (file warnings failure)
          ;; The client can request a separate LOAD after examining warnings.
          ;; Distinguish that file from earlier builds at identical offsets.
          (let* ((path (namestring (truename input-file)))
                 (miricl-debugger:*diagnostic-context*
                   (list :path path :source path :revision (miricl-editor::source-revision))))
            (compile-file input-file :output-file (or output-file (compile-file-pathname input-file))
                         :external-format (or external-format :default)))
        (values file warnings (or failure (and load-p (not (and file (load file))))))))))
