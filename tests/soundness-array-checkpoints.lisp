;; Arm an interrupt just before an array observation. The callback changes the
;; offset or stride and displaced storage. Observe delivery across the access.
(loop for rank in '(1 2 3) always
  (loop for operation in (if (= rank 1) '(:control :read :write)
                             '(:control :read :write :index :bounds)) always
    (let* ((shape (ecase rank (1 '(2)) (2 '(2 3)) (3 '(2 3 4))))
           (next-shape (ecase rank (1 '(3)) (2 '(2 4)) (3 '(2 4 3))))
           (subscripts (make-list rank :initial-element 1))
           (old-index (ecase rank (1 1) (2 4) (3 17)))
           (next-index (ecase rank (1 2) (2 5) (3 16)))
           (old (make-array 32 :initial-element :old))
           (next (make-array 32 :initial-element :next))
           (array (make-array shape :adjustable t :displaced-to old))
           (worker (compile-native
                    `(lambda (a arm)
                       (declare (ignorable a) (optimize (safety 1) (debug 0)))
                       (let ((fired nil))
                         (funcall arm (lambda () (setq fired t)))
                         (let* ((before fired)
                                (result ,(ecase operation
                                           (:control :control)
                                           (:read `(aref a ,@subscripts))
                                           (:write `(setf (aref a ,@subscripts) :stored))
                                           (:index `(array-row-major-index a ,@subscripts))
                                           (:bounds (if (= rank 2)
                                                        '(array-in-bounds-p a 0 3)
                                                        '(array-in-bounds-p a 0 3 0))))))
                           (values before result fired))))))
           (armed 0) (delivered 0))
      ;; Distinguish the live offset from both the old backing and the old index.
      (setf (aref next next-index) nil)
      (multiple-value-bind (before result after)
          (funcall worker array
                   (lambda (mark)
                     (incf armed)
                     (miricl-threads:without-interrupts
                       (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                         (lambda ()
                           (incf delivered)
                           (adjust-array array next-shape :displaced-to next
                                         :displaced-index-offset (if (= rank 1) 1 0))
                           (funcall mark))))))
        (miricl-threads:thread-yield)
        (and (= armed delivered 1) (not before)
             (eq after (not (eq operation :control)))
             (ecase operation
               (:control (eq result :control))
               (:read (null result))
               (:write (and (eq result :stored) (eq :stored (aref next next-index))
                            (eq :old (aref old old-index)) (eq :next (aref next old-index))))
               (:index (= result next-index))
               (:bounds result)))))))
