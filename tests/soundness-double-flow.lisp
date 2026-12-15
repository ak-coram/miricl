;; A long displaced reduction rounds after each addition and rereads the
;; live backing after ADJUST-ARRAY, including after a boxed fallback.
(let* ((sum (miricl-compiler:compile-native
             '(lambda (a)
                (let ((s 0.0f0))
                  (dotimes (i (length a) (values s i)) (incf s (aref a i)))))))
       (n 1025)
       (a (make-array (+ n 2) :element-type 'single-float :initial-element 0.0f0))
       (view (make-array n :element-type 'single-float :adjustable t
                           :displaced-to a :displaced-index-offset 2))
       (b (make-array n :element-type 'single-float :initial-element 1.0f0)))
  (setf (aref a 3) 16777216.0f0 (aref a 4) 1.0f0
        (aref a 5) -16777216.0f0 (aref a (1+ n)) 5.0f0)
  (assert (equal (multiple-value-list (funcall sum view)) '(5.0f0 1025)))
  (assert (handler-case (progn (funcall sum (vector 1.0f0 nil 2.0f0)) nil)
            (type-error () t)))
  (adjust-array view n :displaced-to b :displaced-index-offset 0)
  (assert (equal (multiple-value-list (funcall sum view)) '(1025.0f0 1025)))
  (values))

;; Exact floating-point snapshots and the ordinary boxed continuation.
(loop for precision in '(single-float double-float) always
  (let* ((zero (coerce 0 precision))
         (negative-zero (- zero))
         (one (coerce 1 precision))
         (large (coerce (expt 2 (float-digits one)) precision)))
    (loop for (speed space) in '((1 2) (3 1)) always
      (let* ((sum
               (miricl-compiler:compile-native
                `(lambda (array count seed observe)
                   (declare (vector array) (type (integer 0 8) count) (type ,precision seed)
                            (optimize (speed ,speed) (space ,space) (safety 1) (debug 0)))
                   (let ((total seed))
                     (declare (type ,precision total))
                     (dotimes (i count (values total :done))
                       (setq total
                             (+ total (the ,precision
                                           (let ((element (aref array i)))
                                             (funcall observe i)
                                             element)))))))))
             (difference
               (miricl-compiler:compile-native
                `(lambda (array count seed)
                   (declare (vector array) (type (integer 0 8) count) (type ,precision seed)
                            (optimize (speed ,speed) (space ,space) (safety 1) (debug 0)))
                   (let ((total seed))
                     (declare (type ,precision total))
                     (do ((i count (1- i))) ((zerop i) total)
                       (setq total (- total (the ,precision (aref array (1- i))))))))))
             (store
               (miricl-compiler:compile-native
                `(lambda (source subtractors destination seen)
                   (declare (optimize (speed ,speed) (space ,space) (safety 1) (debug 0)))
                   (dotimes (i (length seen) :done)
                     (setf (aref destination i)
                           (- (+ (aref source i) ,one) (aref subtractors i)))
                     (setf (row-major-aref seen i) (+ (aref destination i) ,one))
                     (setf (svref seen i) (+ (aref seen i) ,one))))))
             (source (make-array 3 :element-type precision :initial-element large))
             (destination (make-array 2 :element-type precision :displaced-to source
                                        :displaced-index-offset 1))
             (seen (vector nil nil))
             (owned (make-array 3 :element-type precision :initial-contents (list one negative-zero (+ one one))))
             (other (make-array 4 :element-type precision
                      :initial-contents (mapcar (lambda (x) (coerce x precision)) '(0 30 40 50))))
             (view (make-array 3 :element-type precision :adjustable t :displaced-to owned))
             (events nil)
             (observe (lambda (i) (push i events) (values :ignored :extra)))
             (change (lambda (i)
                       (funcall observe i)
                       (when (zerop i)
                         (adjust-array view 3 :displaced-to other :displaced-index-offset 1)))))
        (and (equal (multiple-value-list (funcall sum view 2 zero change)) (list (coerce 41 precision) :done))
             (equal events '(1 0))
             (minusp (float-sign (funcall sum (vector negative-zero) 1 negative-zero observe)))
             (minusp (float-sign (funcall sum owned 0 negative-zero observe)))
             ;; A zero-trip loop preserves the infinity and NaN bits supplied by BITS-FLOAT.
             (loop for bits in (if (eq precision 'single-float)
                                   '(#x7f800000 #x7fc00042)
                                   '(#x7ff0000000000000 #x7ff8000000000042))
                   for seed = (miricl:bits-float bits zero)
                   always (= bits (miricl:float-bits (funcall sum owned 0 seed observe))))
             (loop for input in (list (vector one (- large))
                                     (make-array 2 :element-type precision
                                       :initial-contents (list one (- large))))
                   always (eql (funcall sum input 2 large observe) zero))
             (eql (funcall difference view 2 zero) (coerce -70 precision))
             (handler-case (progn (funcall difference view 4 zero) nil) (error () t))
             (eql (funcall difference owned 2 (coerce 8 precision)) (coerce 7 precision))
             ;; The inner sum rounds before subtraction. The first store also
             ;; overwrites the next source element through the displaced view.
             (handler-case (progn (funcall store source (vector large nil) destination seen) nil)
               (type-error () t))
             (eql (aref source 1) zero) (eql (aref source 2) large)
             (eql (svref seen 0) (+ one one)) (null (svref seen 1))
             (eq (funcall store source (vector large (- (coerce 3 precision))) destination seen) :done)
             (eql (aref source 2) (coerce 4 precision))
             (eql (svref seen 1) (coerce 6 precision)))))))
