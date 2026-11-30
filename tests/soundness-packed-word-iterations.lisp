;; Repeated packed updates must retain their original array after an
;; ordinary trip, even when a different packed vector remains live.
(let* ((word-type '(unsigned-byte 32))
       (add (miricl-compiler:compile-native
              '(lambda (left right)
                 (declare (type (unsigned-byte 32) left right))
                 (ldb (byte 32 0) (+ left right)))))
       (rotate (miricl-compiler:compile-native
                 '(lambda (word count)
                    (declare (type (unsigned-byte 32) word)
                             (type (integer 0 31) count))
                    (logior (ldb (byte 32 0) (ash word count))
                            (ash word (- count 32))))))
       (steps
         (loop for i below 4 for j = (+ i 4) append
           `((setf (aref scratch ,i)
                   (soundness-word-add (aref scratch ,i) (aref scratch ,j)))
             (setf (aref scratch ,j)
                   (soundness-word-rotate
                    (logxor (aref scratch ,j) (aref scratch ,i)) 13)))))
       (trips 96)
       (input (make-array 16 :element-type word-type
                 :initial-contents (loop for i below 16 collect (- #xffffffff (* i 42949673)))))
       (decoy (make-array 16 :element-type word-type :initial-element #xface7ac0))
       (expected (copy-seq input))
       (observations 0)
       (replacements 0))
  (dotimes (trip trips)
    (dotimes (i 4)
      (let ((j (+ i 4)))
        (setf (aref expected i) (ldb (byte 32 0) (+ (aref expected i) (aref expected j))))
        (let ((word (logxor (aref expected j) (aref expected i))))
          (setf (aref expected j) (ldb (byte 32 0) (logior (ash word 13) (ash word -19))))))))
  (unwind-protect
      (progn
        (setf (fdefinition 'soundness-word-add) add
              (fdefinition 'soundness-word-rotate) rotate)
        (let ((worker
                (miricl-compiler:compile-native
                  `(lambda (input decoy trips observe)
                     (declare (optimize (space 2) (speed 1) (safety 1)))
                     (let ((scratch (make-array 16 :element-type '(unsigned-byte 32)
                                                 :initial-contents input))
                           (last-observed nil))
                       (dotimes (trip trips)
                         ,@steps
                         (setf last-observed (funcall observe decoy)))
                       (values scratch last-observed))))))
          (flet ((check ()
                   (setq observations 0)
                   (multiple-value-bind (result last)
                       (funcall worker input decoy trips (lambda (array) (incf observations) array))
                     (assert (= observations trips))
                     (assert (eq last decoy))
                     (assert (equalp result expected))
                     (assert (every (lambda (word) (= word #xface7ac0)) decoy)))))
            (check)
            (setf (fdefinition 'soundness-word-rotate)
                  (lambda (word count) (incf replacements) (funcall rotate word count)))
            (check)
            (assert (= replacements (* 4 trips))))))
    (fmakunbound 'soundness-word-add)
    (fmakunbound 'soundness-word-rotate))
  t)
