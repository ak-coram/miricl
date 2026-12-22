;; Each read belongs to its own operand. Reuse the saved float through
;; negation and division, then observe an intervening replacement.
(let* ((fold (miricl-compiler:compile-native
              '(lambda (a count observe)
                 (let ((x 0f0))
                   (dotimes (i count (values x :done))
                     (let ((old (- (aref a 0))))
                       (setq x (+ x (/ old 2) (funcall observe i) (abs (aref a 0))))))))))
       (a (vector -2f0))
       (seen nil)
       (observe (lambda (i)
                  (push i seen)
                  (decf (aref a 0) 2f0)
                  (values (if (zerop i) 3f0 3d0) nil :extra))))
  (assert (equal (multiple-value-list (funcall fold a 2 observe)) '(19d0 :done)))
  (assert (equal seen '(1 0)))
  (assert (eql (aref a 0) -6f0))
  (values))

;; AREF may read beyond the fill pointer. Compare the displaced recurrence
;; to a list traversal with separate rounding and reversed subtraction.
(let* ((fold (miricl-compiler:compile-native
              '(lambda (a n)
                 (declare (type (vector single-float) a))
                 (let ((s 0f0))
                   (dotimes (i n (values s i))
                     (setq s (- (- 1f0 (* 0.5f0 (aref a i))) s)))))))
       (items '(-2f0 -8f0 -4f0 -33554432f0 0f0 33554432f0 -6f0 22f0
                4f0 14f0 0f0 18f0 2f0 -4f0 0f0 20f0 24f0))
       (n (length items))
       (storage (make-array (+ n 2) :element-type 'single-float
                                    :initial-contents (append '(71f0) items '(-83f0))))
       (view (make-array n :element-type 'single-float :fill-pointer 1
                           :displaced-to storage :displaced-index-offset 1))
       (expected 0f0))
  (dolist (x items) (setq expected (- (- 1f0 (* 0.5f0 x)) expected)))
  (assert (equal (multiple-value-list (funcall fold view n)) (list expected n)))
  (values))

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

;; The next read observes the preceding store through a different view.
;; A late error commits exactly the valid prefix, even across a work limit.
(let* ((move (miricl-compiler:compile-native
              '(lambda (a b k n)
                 (declare (type (array single-float (*)) a b))
                 (let ((last nil))
                   (dotimes (i n (values last i))
                     (setq last (setf (aref b i) (* k (aref a i)))))))))
       (n 1031)
       (a (make-array (1+ n) :element-type 'single-float :initial-element 7f0))
       (b (make-array n :element-type 'single-float :fill-pointer 1
                        :displaced-to a :displaced-index-offset 1)))
  (assert (equal (multiple-value-list (funcall move a b -1f0 0)) '(nil 0)))
  (assert (handler-case (progn (funcall move a b -1f0 (1+ n)) nil)
            (error () t)))
  (dotimes (i (1+ n))
    (assert (eql (aref a i) (if (evenp i) 7f0 -7f0))))
  (assert (equal (multiple-value-list (funcall move a b 1f0 n)) (list 7f0 n)))
  (assert (eql (aref a n) 7f0))
  (values))

;; A late bounds error must leave the first store visible. After adjustment
;; that store changes the next read, while the saved value remains live.
(let* ((move (miricl-compiler:compile-native
              '(lambda (source target i j)
                 (declare (type (array single-float (*)) source target))
                 (let ((x (aref source i)) (before (aref source j)))
                   (setf (aref target i) x)
                   (let ((after (aref source j)))
                     (setf (aref target j) before)
                     (values before after))))))
       (data (make-array 3 :element-type 'single-float :initial-contents '(-0f0 5f0 9f0)))
       (view (make-array 1 :element-type 'single-float :adjustable t :fill-pointer 0
                           :displaced-to data :displaced-index-offset 2)))
  (assert (handler-case (progn (funcall move data view 0 1) nil) (error () t)))
  (assert (equal (coerce data 'list) '(-0f0 5f0 -0f0)))
  (adjust-array view 2 :displaced-to data :displaced-index-offset 1)
  (assert (equal (multiple-value-list (funcall move data view 0 1)) '(5f0 -0f0)))
  (assert (equal (coerce data 'list) '(-0f0 -0f0 5f0)))
  (values))

;; A parallel step needs the previous value even when only the exit reads it.
;; Test the sign of a copied zero and a run spanning multiple work grants.
(let ((advance
        (miricl-compiler:compile-native
          '(lambda (n seed)
             (declare (double-float seed))
             (do ((i 0 (1+ i)) (x seed (+ x 1d0)) (old 0d0 x))
                 ((>= i n) (values i x old)))))))
  (assert (minusp (float-sign (nth-value 2 (funcall advance 1 -0d0)))))
  (assert (equal (multiple-value-list (funcall advance 4099 2d0)) '(4099 4101d0 4100d0)))
  (values))

;; The same invariant participates in both a comparison and the update.
;; Compare before rounding to single precision, and keep a double operand
;; at its own precision if the single-float path cannot continue.
(let ((step (miricl-compiler:compile-native
              '(lambda (seed bound n)
                 (declare (single-float seed))
                 (do ((i 0 (1+ i)) (x seed (- bound x)) (old -0f0 x))
                     ((or (>= i n) (>= x bound)) (values i x old)))))))
  (assert (equal (multiple-value-list (funcall step 16777216f0 16777217 5))
                 '(5 0f0 16777216f0)))
  (assert (equal (multiple-value-list (funcall step 16777216f0 16777216.5d0 1))
                 '(1 0.5d0 16777216f0)))
  (values))

;; Compare the single to the exact bound before rounding the next update.
(let ((advance
        (miricl-compiler:compile-native
          '(lambda (n seed bound)
             (declare (single-float seed))
             (do ((i 0 (1+ i)) (x seed (+ x 2f0)) (old 0f0 x))
                 ((or (>= i n) (>= x bound)) (values i x old)))))))
  (dolist (bound '(16777217 16777217d0))
    (assert (equal (multiple-value-list (funcall advance 10 16777216f0 bound))
                   '(1 16777218f0 16777216f0))))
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
