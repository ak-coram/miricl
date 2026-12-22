;; Each column reads the previous column's stores through an overlapping
;; view. The short target fails at index 12, after stores at 2 and 7.
(let* ((worker
         (compile-native
           '(lambda (source target n width)
              (declare (type (array single-float (*)) source target) (fixnum n width))
              (do ((j 0 (1+ j))) ((>= j width) (values j :done))
                (do ((i j (+ i width))) ((>= i n))
                  (setf (aref target i) (+ 1f0 (aref source i))))))))
       (old (make-array 15 :element-type 'single-float :initial-element 0f0))
       (next (make-array 15 :element-type 'single-float :initial-element 0f0))
       (source (make-array 14 :element-type 'single-float :adjustable t :displaced-to old))
       (target (make-array 12 :element-type 'single-float :adjustable t :displaced-to old
                              :displaced-index-offset 1 :fill-pointer 0))
       (owner (miricl-threads:current-thread))
       (retries 2048))
  (assert (handler-case (progn (funcall worker source target 14 5) nil) (error () t)))
  (assert (equalp old #(0 1 2 3 0 0 1 2 3 0 0 1 2 0 0)))
  ;; Wait for an observable partial write, then move both views and
  ;; extend the target. Avoid assuming how many checkpoints preceded it.
  (fill old 0f0)
  (labels ((relocate ()
             (when (minusp (decf retries))
               (error "The interrupted array loop never reached its second column."))
             (if (zerop (aref old 2))
                 (miricl-threads:interrupt-thread owner #'relocate)
                 (progn
                   (replace next old)
                   (adjust-array source 14 :displaced-to next)
                   (adjust-array target 14 :displaced-to next :displaced-index-offset 1)))))
    (miricl-threads:without-interrupts
      (miricl-threads:interrupt-thread owner #'relocate))
    (assert (equal (multiple-value-list (funcall worker source target 14 5)) '(5 :done))))
  (assert (eq (array-displacement target) next))
  (assert (and (= (aref old 2) 2) (zerop (aref old 13))))
  (assert (equalp next #(0 1 2 3 4 5 1 2 3 4 5 1 2 3 4)))
  (values))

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
