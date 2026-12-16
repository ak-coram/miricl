;;;; Opaque editor IDs are never array offsets or reusable thread slots.
;;;; Collections retain only a bounded window even on hosts without weak
;;;; references. A stale ID must not resolve to a new object after eviction.
(in-package #:miricl-editor)

(defvar *object-lock* (miricl-threads:make-lock :name "Editor object IDs"))
(defvar *next-id* 0)
(defvar *objects-installed* nil)

(unless *objects-installed*
  (defstruct handles
    (table (make-hash-table :test 'eql))
    (ids (make-array 8 :fill-pointer 0 :adjustable t))
    (limit 2048) (cursor 0)
    reverse counter)

  (defun next-id ()
    (miricl-threads:with-lock-held (*object-lock*) (incf *next-id*)))

  (defun clear-handles (store)
    (miricl-threads:with-lock-held (*object-lock*)
      (clrhash (handles-table store))
      (when (handles-reverse store) (clrhash (handles-reverse store)))
      (setf (fill-pointer (handles-ids store)) 0 (handles-cursor store) 0)))

  (defun remember (store object)
    (miricl-threads:without-interrupts
      (miricl-threads:with-lock-held (*object-lock*)
        (let* ((table (handles-table store))
               (reverse (handles-reverse store))
               (ids (handles-ids store))
               (limit (handles-limit store)))
          (or (and reverse (gethash object reverse))
              (let ((id (if (handles-counter store)
                            ;; SLY #v history is numbered within a listener.
                            (prog1 (handles-counter store) (incf (handles-counter store)))
                            (incf *next-id*))))
                (if (< (length ids) limit)
                    (vector-push-extend id ids)
                    (let* ((cursor (handles-cursor store)) (old (aref ids cursor)))
                      (when reverse (remhash (gethash old table) reverse))
                      (remhash old table)
                      (setf (aref ids cursor) id
                            (handles-cursor store) (mod (1+ cursor) limit))))
                (setf (gethash id table) object)
                (when reverse (setf (gethash object reverse) id))
                id))))))

  (defun recall (store id)
    (when (and store (typep id '(integer 0 *)))
      (miricl-threads:with-lock-held (*object-lock*)
        (gethash id (handles-table store)))))

  (defun require-handle (store id)
    (multiple-value-bind (object present) (recall store id)
      (unless present (error "Editor handle ~S is unknown or expired." id))
      object))

  (defun new-presentations ()
    (make-handles :limit 256 :reverse (make-hash-table :test 'eq)))

  (defun new-repl-history ()
    (make-handles :limit 256 :counter 0))

  (setf *objects-installed* t))
