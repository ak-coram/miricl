;;;; Time independent compilation phases on the same upstream Clojure source.
(in-package :miriclj)

(defun benchmark-read-source (text)
  (let* ((*debug-source-text* text)
         (*debug-source-ranges* (make-hash-table :test 'eq))
         (reader (make-source-reader text "baseline.clj"))
         (form (read-form reader)))
    (assert (and form (null (read-form reader))))
    (values form *debug-source-ranges*)))

(defun benchmark-lower-form (form text ranges)
  ;; These ordinary submissions request neither debugger regions nor listings.
  (let ((*debug-source-text* text) (*debug-source-ranges* ranges)
        (*evaluation-mode* :native) (*debug-region* nil) (*native-disassembly* nil))
    (process-top-level form
      (lambda (original expanded) (form-payload original expanded nil)))))

(defun benchmark-emit-module (wire)
  ;; The checked backend path from COMPILE-NATIVE-HIR, up to installation.
  (let ((unit (miricl-compiler::hir-code-to-unit wire)))
    (setf (miricl-compiler::hir-function-name (first (miricl-compiler::hir-unit-functions unit)))
          'submission)
    (miricl-compiler::emit-native-module-checked unit nil t nil nil t t)))

(defun benchmark-portable-value (value)
  ;; Include literal spellings and packed binary HIR without printer-specific escapes.
  (typecase value
    (null nil)
    (symbol (list :symbol (when (symbol-package value) (package-name (symbol-package value)))
                  (symbol-name value)))
    (string (cons :string (map 'list #'char-code value)))
    (vector (cons :vector (map 'list #'benchmark-portable-value value)))
    (cons (cons (benchmark-portable-value (car value)) (benchmark-portable-value (cdr value))))
    (t value)))

(defun benchmark-compiler-case (root name)
  (let ((text (with-open-file (stream (concatenate 'string root name ".clj"))
                (let ((buffer (make-string (file-length stream))))
                  (subseq buffer 0 (read-sequence buffer stream))))))
    (multiple-value-bind (form ranges) (benchmark-read-source text)
      (let ((wire (benchmark-lower-form form text ranges)))
        (multiple-value-bind (bytes literals) (benchmark-emit-module wire)
          (format t "~&HIR ~A ~S~%LITERALS ~A ~S~%WASM ~A ~S~%" name (benchmark-portable-value wire)
                  name (benchmark-portable-value literals) name (coerce bytes 'list))
          (list name text form ranges wire bytes))))))

(defun benchmark-compiler-sample (phase case count)
  (destructuring-bind (name text form ranges wire bytes) case
    (declare (ignore name))
    (let ((result nil) (start (get-internal-real-time)))
      (ecase phase
        (:read (dotimes (i count) (setf result (benchmark-read-source text))))
        (:lower (dotimes (i count) (setf result (benchmark-lower-form form text ranges))))
        (:emit (dotimes (i count) (setf result (benchmark-emit-module wire)))))
      (let ((ticks (- (get-internal-real-time) start)))
        (assert (ecase phase
                  (:read (eq (form-kind result) :list))
                  (:lower (= (length (aref result 1)) (length (aref wire 1))))
                  (:emit (equalp result bytes))))
        ticks))))

(defun run-miriclj-compiler (root target-ms rounds)
  (let* ((*package* (find-package :miriclj)) (*current-namespace* "user")
         (*print-pretty* nil) (*print-level* nil) (*print-length* nil)
         (threshold (max 1 (ceiling (* internal-time-units-per-second target-ms) 1000)))
         (cases (loop for name in '("loop-recur" "reduce" "persistent-map")
                      collect (benchmark-compiler-case root name)))
         (jobs (loop for case in cases append
                 (loop for phase in '(:read :lower :emit) collect
                   (loop for count = 1 then (* 2 count)
                         when (>= (benchmark-compiler-sample phase case count) threshold)
                           return (list phase case count))))))
    (dotimes (i 2)
      (dolist (job jobs) (apply #'benchmark-compiler-sample job)))
    (format t "~&CLOCK ~D~%" internal-time-units-per-second)
    (dotimes (round rounds)
      (dolist (job (if (evenp round) jobs (reverse jobs)))
        (destructuring-bind (phase case count) job
          (format t "~&SAMPLE ~A ~A ~D ~D ~D~%" (first case) phase round count
                  (benchmark-compiler-sample phase case count)))))
    t))
