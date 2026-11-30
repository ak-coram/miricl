;; Checked word computations retain exact results and the order of packed
;; reads, writes and pending interrupt delivery.
(let* ((worker
         (miricl-compiler:compile-native
           '(lambda (input output index arm)
              (declare (type (vector (unsigned-byte 32)) input)
                       (optimize (space 2) (speed 1) (safety 1) (debug 1)))
              (flet ((next-index () (funcall arm) index))
                (declare (notinline next-index))
                (let ((first (aref input 0)))
                  (setf (aref output 0) (ldb (byte 32 0) (+ first #xffffffff)))
                  (let* ((second (aref input (next-index)))
                         (sum (+ first second)))
                    (setf (aref output 1)
                          (ldb (byte 32 0) (logxor sum (ash second -3) #x80)))
                    (values sum (aref output 1) :done)))))))
       (kind '(unsigned-byte 32))
       (owner (make-array 4 :element-type kind :initial-contents '(17 #x80000000 31 29)))
       (input (make-array 2 :element-type kind :displaced-to owner :displaced-index-offset 1
                           :adjustable t :fill-pointer 0))
       (output (make-array 2 :element-type kind :displaced-to owner :displaced-index-offset 2)))
  (dolist (bad-index '(2 :invalid))
    (let ((called nil))
      (setf (aref output 0) 31 (aref output 1) 29)
      (assert (handler-case
                  (progn (funcall worker input output bad-index (lambda () (setq called t))) nil)
                (type-error (condition) (eql bad-index (type-error-datum condition)))))
      (assert called)
      (assert (equalp owner #(17 #x80000000 #x7fffffff 29)))))
  ;; The second read aliases the earlier write and lies above the fill pointer.
  (setf (aref output 0) 31)
  (assert (equal (multiple-value-list (funcall worker input output 1 (lambda () nil)))
                 '(#xffffffff #xf0000080 :done)))
  (let* ((replacement (make-array 4 :element-type kind :initial-contents '(41 17 #xffffffff 43)))
         (middle (make-array 4 :element-type kind :displaced-to replacement))
         (observed nil))
    (setf (aref output 0) 31)
    (assert (equal
              (multiple-value-list
                (funcall worker input output 1
                  (lambda ()
                    (miricl-threads:without-interrupts
                      (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                        (lambda ()
                          (setq observed (aref output 0))
                          (adjust-array input 2 :displaced-to middle
                                                :displaced-index-offset 1 :fill-pointer 0)))))))
              '(#x17fffffff #x60000080 :done)))
    (assert (eql observed #x7fffffff))
    (assert (eq middle (array-displacement input)))
    (assert (equalp owner #(17 #x80000000 #x7fffffff #x60000080)))
    (assert (equalp replacement #(41 17 #xffffffff 43))))
  t)
