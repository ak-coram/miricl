;;; Interpreted reference for exactly the selected workloads  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)

(defun miriel-time-batch (fn expected calls)
  (let ((start (current-time)) value)
    (dotimes (_ calls) (setq value (funcall fn)))
    (let ((ms (* 1000.0 (float-time (time-since start)))))
      (unless (equal value expected) (error "%s returned %S instead of %S" fn value expected))
      ms)))

(defun miriel-measure (name expected check-only)
  (let ((fn (intern (concat "miriel-bench-" (symbol-name name))))
        (calls 1) samples)
    (miriel-time-batch fn expected 1)
    (if check-only (list :expected expected)
      (miriel-time-batch fn expected 5)
      (while (< (miriel-time-batch fn expected calls) 20)
        (setq calls (* calls 2)))
      (dotimes (_ 5) (push (miriel-time-batch fn expected calls) samples))
      (list :expected expected :calls calls :samplesMs (vconcat (reverse samples))
            :medianUs (/ (* 1000.0 (nth 2 (sort samples #'<))) calls)))))

(let* ((file (pop command-line-args-left))
       (cases (json-parse-string (pop command-line-args-left) :object-type 'alist))
       (check-only (pop command-line-args-left))
       (start (current-time)))
  (load file nil t t)
  (princ (json-serialize
          (list :version emacs-version :preparationMs (* 1000.0 (float-time (time-since start)))
                :cases (mapcar (lambda (pair)
                                 (cons (car pair) (miriel-measure (car pair) (cdr pair) check-only)))
                               cases)))))
