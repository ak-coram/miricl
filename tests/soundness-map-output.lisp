;; Each displaced write supplies the next read, even when the arithmetic
;; switches to bignums. The destination starts empty but has spare capacity.
(let* ((move (miricl-compiler:compile-native
               '(lambda (dst src delta)
                  (map-into dst (lambda (x) (+ x delta)) src))))
       (start (- most-positive-fixnum 2))
       (backing (make-array 8 :initial-element :unchanged))
       (src (make-array 5 :displaced-to backing))
       (dst (make-array 6 :displaced-to backing :displaced-index-offset 1 :fill-pointer 0)))
  (setf (aref backing 0) start)
  (assert (eq dst (funcall move dst src 1)))
  (assert (= (length dst) (length src)))
  (dotimes (i (length dst)) (assert (= (aref dst i) (+ start i 1))))
  (assert (eq (aref backing 6) :unchanged))
  (assert (eq dst (funcall move dst #() 1)))
  (assert (zerop (length dst)))
  (values))

;; Dynamic result types can alternate between collecting and discarding.
;; A zero-value callback supplies NIL to the result sequence.
(let ((collect (miricl-compiler:compile-native
                 '(lambda (type src visit)
                    (map type (lambda (x) (funcall visit x)) src))))
      (seen nil))
  (assert (equalp (funcall collect 'vector '(1 2)
                    (lambda (x) (if (oddp x) (values) (values x :ignored))))
                  #(nil 2)))
  (funcall collect nil #(1 2) (lambda (x) (push x seen)))
  (and (equal seen '(2 1))
       (handler-case (progn (funcall collect 'integer '(1 2) #'identity) nil)
         (type-error () t))
       (equal (funcall collect 'bit-vector '(1 0) #'identity) #*10)))
