;; Queue interrupts during a two-symbol IMPORT. Only change the exporting
;; package once the first import is visible and the second is still pending.
;; Vary delivery time without assuming which lookup will service the queue.
(let ((observations 0)
      (worker (miricl-compiler:compile-native
                '(lambda (items package arm)
                   (labels ((last-arg (callback p) (funcall callback) p))
                     (declare (notinline last-arg))
                     (import items (last-arg arm package)))))))
  (loop for trigger from 1 to 12 do
    (let* ((a (make-package (format nil "THREAD-IMPORT-A-~D" trigger) :use nil))
           (b (make-package (format nil "THREAD-IMPORT-B-~D" trigger) :use nil))
           (p (make-package (format nil "THREAD-IMPORT-RECEIVER-~D" trigger) :use (list a b)))
           (donor (first (package-use-list p)))
           (later (second (package-use-list p)))
           (marker (make-symbol "MARK"))
           (target (make-symbol "A"))
           (other (intern "A" donor))
           (seen 0) (fired nil) (armed t) (conflict nil))
      ;; Keep another package in the lookup even when the first one has
      ;; already been visited by the interrupted operation.
      (intern "a" later)
      (handler-case
          (funcall worker (list marker target) p
            (lambda ()
              (miricl-threads:without-interrupts
                (dotimes (i 48)
                  (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                    (lambda ()
                      (when (and armed (not fired) (eq marker (find-symbol "MARK" p))
                                 (null (nth-value 1 (find-symbol "A" p)))
                                 (= (incf seen) trigger))
                        (export other donor)
                        (setq fired (equal (multiple-value-list (find-symbol "A" p))
                                           (list other :inherited))))))))))
        (package-error () (setq conflict t)))
      (setq armed nil)
      (when fired
        (incf observations)
        (unless (and conflict
                     (equal (multiple-value-list (find-symbol "A" p)) (list other :inherited))
                     (null (symbol-package target)))
          (error "IMPORT ignored a new export at delivery ~D, status ~S, conflict ~S"
                 trigger (nth-value 1 (find-symbol "A" p)) conflict)))
      (delete-package p)
      (delete-package a)
      (delete-package b)))
  (assert (plusp observations))
  t)
