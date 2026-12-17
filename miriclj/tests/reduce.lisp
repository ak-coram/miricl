(in-package :miriclj)

(defun read-sequence-definition (source name)
  (let ((reader (make-source-reader source "core.clj")))
    (loop for form = (read-form reader) while form
          when (and (equal (operator-name form) "defn")
                    (token-is (second (form-value form)) :symbol name))
            return form
          finally (error "Missing clojure.core/~A in core.clj" name))))

(defun check-reduce-linking (mode)
  (let* ((*current-namespace* "clojure.core")
         (source (with-open-file (stream "/test-core.clj")
                   (let ((text (make-string (file-length stream))))
                     (subseq text 0 (read-sequence text stream)))))
         (form (read-sequence-definition source "reduce"))
         (public (var-at "clojure.core/reduce"))
         (original (var-value public))
         (metadata (reference-state-meta (clj-var-state public)))
         (xs (vector-value '(4 8))))
    (labels ((build (policy &optional debug)
               (let ((*default-direct-linking* policy))
                 (var-value (eval-form form mode debug))))
             (observe-next (reducer expected)
               (let* ((var (var-at "clojure.core/next")) (next (var-value var)) (seen nil))
                 (unwind-protect
                      (invoke-value reducer
                        (lambda (acc x)
                          (push x seen)
                          (bind-var-root var (constantly nil) nil)
                          (+ acc x))
                        0 xs)
                   (bind-var-root var next nil))
                 (assert (equal (reverse seen) expected)))))
      (unwind-protect
           (progn
             ;; Compile the definition itself under each policy. An ordinary
             ;; caller's policy only controls its call to the public Var.
             (observe-next (build :core) '(4 8))
             (observe-next (build nil) '(4))
             (let ((reducer (build :core t)))
               (assert (= 12 (invoke-value reducer
                               (lambda (acc x)
                                 (assert
                                   (some (lambda (frame)
                                           (let ((site (miricl-debugger:frame-form frame))
                                                 (locals (miricl-debugger:frame-locals frame)))
                                             (and (consp site) (eq (car site) 'debug-site)
                                                  (search "core.clj" (third site))
                                                  (eql acc (cdr (assoc 'miriclj.user::|result| locals)))
                                                  (assoc 'miriclj.user::|s| locals))))
                                         (miricl-debugger:frames)))
                                 (+ acc x))
                               0 xs))))
             ;; An interactive linked definition can capture a replacement in
             ;; a private slot. It must still invoke that captured callable.
             (let* ((var (var-at "clojure.core/deref"))
                    (deref (var-value var)) (called nil)
                    (reducer (unwind-protect
                                 (progn
                                   (bind-var-root var (lambda (x)
                                                        (setf called t)
                                                        (funcall deref x)) nil)
                                   (build t))
                               (bind-var-root var deref nil))))
               (setf called nil)
               (assert (= 4 (invoke-value reducer
                              (lambda (acc x) (declare (ignore acc)) (make-reduced x))
                              0 xs)))
               (assert called))
             ;; A non-core namespace may shadow any one of the source
             ;; operators. Even with direct linking, its callback must run.
             (dolist (name '("seq" "first" "reduced?" "deref" "next"))
               (let* ((*current-namespace* (symbol-name (gensym "reduce.shadow.")))
                      (primitive (core-function name))
                      (calls 0))
                 (define-var (qualified-name *current-namespace* name) nil
                   (lambda (x) (incf calls) (funcall primitive x)))
                 (let ((reducer (build t)))
                   (assert (= 12 (invoke-value reducer
                                   (lambda (acc x)
                                     (if (= x 8) (make-reduced (+ acc x)) (+ acc x)))
                                   0 xs)))
                   (assert (plusp calls))))))
        (define-var "clojure.core/reduce" metadata original)))
    ;; Recompile MAP with live linking. Replacing REST after constructing
    ;; the mapped value must affect the still-pending traversal.
    (let* ((definition (read-sequence-definition source "map"))
           (*current-namespace* (symbol-name (gensym "map.shadow.")))
           (*default-direct-linking* nil)
           (var (define-var (qualified-name *current-namespace* "rest") nil (core-function "rest")))
           (mapper (var-value (eval-form definition mode nil)))
           (mapped (invoke-value mapper #'identity xs))
           (called nil))
      (bind-var-root var (lambda (x) (declare (ignore x)) (setf called t) nil) nil)
      (assert (equal '(4) (data-items mapped)))
      (assert called))
    :reduce-linking-passed))
