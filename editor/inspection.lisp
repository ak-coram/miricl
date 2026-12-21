;;;; Server-specific inspector state is kept on the owning connection.
(in-package #+miricl-swank-build #:swank
            #+miricl-slynk-build #:slynk)

(defconstant +inspector-depth+ 32)

#+miricl-swank-build
(defun inspector-nth-part-or-lose (index)
  (multiple-value-bind (part found) (inspector-nth-part index)
    (unless found (error "Unknown inspector part ~S." index))
    part))

#+miricl-swank-build
(defun remember-inspection (state)
  ;; Truncate the actual back/forward chain as well as the object index.
  ;; Repeated visits to the same object still consume a history entry.
  (let ((objects nil))
    (loop for element = state then (istate.previous element)
          for n from 1 while element
          do (pushnew (istate.object element) objects)
             (when (= n +inspector-depth+) (setf (istate.previous element) nil)))
    (setf *inspector-history* (coerce objects 'vector))))

#+miricl-slynk-build
(defun remember-inspection (inspector state)
  ;; Copy just the active prefix. The old vector may contain abandoned
  ;; forward history beyond its fill pointer.
  (let* ((old (inspector-%history inspector))
         (start (max 0 (- (1+ (length old)) +inspector-depth+)))
         (history (make-array +inspector-depth+ :adjustable t :fill-pointer 0
                                                :initial-element nil)))
    (loop for i from start below (length old) do (vector-push (aref old i) history))
    (vector-push state history)
    (setf (inspector-%history inspector) history)))

(defun inspector-part-text (object)
  (let ((*print-readably* nil) (*print-circle* t) (*print-level* 6) (*print-length* 24)
        (*print-pretty* nil))
    (without-printing-errors (:object object)
      (with-string-stream (stream :length 512)
        (prin1 object stream)))))

;; Count whole entries in the client's range. A memoizing LCONS would
;; retain every previously visited child even after its handle expires.
;; The ordinary :VALUE path owns all selections, including map keys.
(defmethod emacs-inspect ((object js:value))
  (lambda (start end)
    (if (= start end)
        (values nil start)
        (destructuring-bind (header rows more count) (js::%page object start (- end start))
          (values
           (append (when (zerop start) (list header '(:newline)))
                   (loop for (key label preview child) in rows
                         append (list (if (js:valuep key) (list :value key label) label)
                                      "  " (if child (list :value child preview) preview)
                                      '(:newline))))
           (or count (if more (1+ end) (+ start (length rows)))))))))

#+miricl-slynk-build
(defun list-through-first-cycle (list)
  ;; The back edge need not point at the first cons.
  (loop with seen = (make-hash-table :test 'eq)
        for node = list then (cdr node) while (consp node)
        until (gethash node seen)
        do (setf (gethash node seen) t)
        collect (car node)))

(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defmethod print-object ((display catch-display) stream)
  (when *print-readably* (error 'print-not-readable :object display))
  (write-string (#+miricl-swank-build swank::inspector-part-text
                 #+miricl-slynk-build slynk::inspector-part-text
                 (catch-display-tag display))
                stream)
  display)
