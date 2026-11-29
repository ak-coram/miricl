(in-package #:cl-user)

(defun packed-integer-case (family width)
  (let* ((signed (eq family 'signed-byte))
         (type (list family width))
         (limit (ash 1 (if signed (1- width) width)))
         (low (if signed (- limit) 0))
         (high (1- limit))
         (slots (floor 128 (ash 1 (integer-length (1- width)))))
         (array (make-array (+ slots 2) :element-type type :initial-element low)))
    (assert (equal (upgraded-array-element-type type) (array-element-type array)))
    (assert (typep array (list 'simple-array type '(*))))
    (assert (or (equal (array-element-type array) type)
                (and signed (= width 64) (eq (array-element-type array) 'fixnum))
                (and (not signed) (= width 1) (eq (array-element-type array) 'bit))))
    (assert (= high (setf (aref array slots) high)))
    (assert (= low (aref array (1- slots)) (aref array (1+ slots))))
    (dolist (invalid (list (1- low) (1+ high)))
      (assert (handler-case (progn (setf (aref array slots) invalid) nil)
                (type-error () (= high (aref array slots))))))
    (list array slots high low)))

(defparameter *packed-integer-cases*
  (loop for family in '(unsigned-byte signed-byte) append
    (loop for width in (if (eq family 'signed-byte)
                           '(1 2 3 4 7 8 15 16 31 32 63 64 127 128)
                           '(1 2 4 8 16 32 64 128))
          collect (packed-integer-case family width))))

(defparameter *packed-characters*
  (make-array 7 :element-type 'base-char :initial-element (code-char #x1f642)))
(defparameter *packed-bits* (read-from-string "#130*01"))
(defparameter *packed-identities* (make-hash-table :test 'eq))

(defun packed-adjustment-case (type slots low high)
  (let* ((boundary (* 2 slots))
         (size (+ boundary 3))
         (large (+ size (* 3 slots) 2))
         (owner (make-array size :element-type type :adjustable t
                            :fill-pointer 1 :initial-element low))
         (middle (make-array 4 :element-type type :adjustable t
                             :displaced-to owner :displaced-index-offset (- boundary 2)))
         (view (make-array 2 :element-type type
                           :displaced-to middle :displaced-index-offset 1))
         (other (make-array size :element-type type :adjustable t :initial-element low)))
    (setf (gethash owner *packed-identities*) view
          (aref view 1) high)
    (assert (eq owner (adjust-array owner large :initial-element high)))
    (assert (and (eq view (gethash owner *packed-identities*))
                 (= (fill-pointer owner) 1)
                 (eql (aref view 0) low)
                 (eql (aref view 1) high)
                 (eql (aref owner (1- size)) low)))
    (loop for i from size below large do (assert (eql (aref owner i) high)))
    (adjust-array owner size)
    (adjust-array owner large :initial-element low)
    (loop for i from size below large do (assert (eql (aref owner i) low)))
    (setf (fill-pointer owner) large)
    (assert (= large (vector-push-extend high owner 3)))
    (assert (and (>= (array-dimension owner 0) (+ large 3))
                 (= (fill-pointer owner) (1+ large))
                 (eql (aref owner large) high)))
    (assert (eq middle (adjust-array middle 4 :displaced-to other
                                         :displaced-index-offset (1- boundary))))
    (assert (eql (aref view 1) low))
    (list owner middle view other boundary large low high)))

(defparameter *packed-adjustment-cases*
  (append
   (loop for (array slots high low) in *packed-integer-cases*
         collect (packed-adjustment-case (array-element-type array) slots low high))
   (loop for (type slots low high) in
         (list (list 'bit 128 0 1)
               (list 'fixnum 2 most-negative-fixnum most-positive-fixnum)
               (list 'base-char 4 #\A (code-char #x1f642))
               (list 'character 4 #\Z (code-char #x3bb))
               (list 'single-float 4 -3.25f0 1.5f0)
               (list 'double-float 2 -3.25d0 1.5d0))
         collect (packed-adjustment-case type slots low high))))

(defun check-packed-adjustment (entry)
  (destructuring-bind (owner middle view other boundary large low high) entry
    (multiple-value-bind (target offset) (array-displacement view)
      (assert (and (eq target middle) (= offset 1))))
    (multiple-value-bind (target offset) (array-displacement middle)
      (assert (and (eq target other) (= offset (1- boundary)))))
    (assert (and (eq view (gethash owner *packed-identities*))
                 (= (fill-pointer owner) (1+ large))
                 (eql (aref owner boundary) high)
                 (eql (aref owner large) high)))
    (setf (aref view 0) high)
    (assert (eql (aref other boundary) high))
    (setf (aref other boundary) low)
    (and (eql (aref view 0) low) (eql (aref owner boundary) high))))

;; Keep the installed workers reachable across the same image save as the arrays.
(defun packed-native-accessors (operator)
  (list (miricl-compiler:compile-native
         `(lambda (array index) (,operator array index)))
        (miricl-compiler:compile-native
         `(lambda (array index value) (setf (,operator array index) value)))))

(defparameter *packed-aref-accessors* (packed-native-accessors 'aref))
(defparameter *packed-bit-accessors* (packed-native-accessors 'bit))
(defparameter *packed-sbit-accessors* (packed-native-accessors 'sbit))
(defparameter *packed-char-accessors* (packed-native-accessors 'char))
(defparameter *packed-schar-accessors* (packed-native-accessors 'schar))

(defun check-packed-accessors (accessors array index before after observer observed-index)
  (destructuring-bind (reader writer) accessors
    (assert (eql before (funcall reader array index)))
    (assert (eql after (funcall writer array index after)))
    (assert (eql after (aref observer observed-index)))
    (setf (aref observer observed-index) before)
    (assert (eql before (funcall reader array index)))))

(defparameter *packed-simple-cases*
  (append *packed-integer-cases*
          (loop for (type index high low) in
                (list (list 'fixnum 2 most-positive-fixnum most-negative-fixnum)
                      (list 'short-float 4 1.25f0 -0.0f0)
                      (list 'long-float 2 1.25d0 -0.0d0)
                      (list 'base-char 4 (code-char #x1f642) #\A)
                      (list 'character 4 (code-char #x3bb) #\Z))
                collect (let ((array (make-array (+ index 2) :element-type type
                                                 :initial-element low)))
                          (assert (equal (upgraded-array-element-type type)
                                         (array-element-type array)))
                          (setf (aref array index) high)
                          (list array index high low)))))

;; Distinct nonzero halves and adjacent elements distinguish lane swaps and
;; truncation from sign-extension mistakes on either side of 2^64.
(defparameter *packed-wide-cases*
  (loop for type in '((unsigned-byte 128) (signed-byte 127) (signed-byte 128))
        for magnitude = #x123456789abcdef00fedcba987654321
        for values = (list (if (eq (car type) 'signed-byte) (- magnitude) magnitude)
                           (1- (ash 1 64)) (ash 1 64) (1+ (ash 1 64)))
        collect (list (make-array 4 :element-type type :initial-contents values) values)))

(defun check-packed-native-access ()
  (dolist (entry *packed-simple-cases*)
    (destructuring-bind (array index high low) entry
      (check-packed-accessors *packed-aref-accessors* array index high low array index)
      (cond ((simple-bit-vector-p array)
             (check-packed-accessors *packed-sbit-accessors* array index high low array index))
            ((stringp array)
             (check-packed-accessors *packed-schar-accessors* array index high low array index))
            ((floatp low)
             (assert (minusp (float-sign
                              (funcall (first *packed-aref-accessors*) array (1- index)))))))
      (assert (and (eql low (aref array (1- index)))
                   (eql low (aref array (1+ index)))))))
  (dolist (entry *packed-adjustment-cases*)
    (destructuring-bind (owner middle view other boundary large low high) entry
      (declare (ignore middle))
      (check-packed-accessors *packed-aref-accessors* owner large high low owner large)
      (check-packed-accessors *packed-aref-accessors* view 0 low high other boundary)
      (cond ((bit-vector-p view)
             (check-packed-accessors *packed-bit-accessors* view 0 low high other boundary))
            ((stringp view)
             (check-packed-accessors *packed-char-accessors* view 0 low high other boundary)))
      (assert (and (eql low (aref other (1- boundary))) (eql low (aref view 1))))))
  (dolist (entry *packed-wide-cases*)
    (destructuring-bind (array values) entry
      (loop for value in values for index from 0 do
        (check-packed-accessors *packed-aref-accessors* array index value 0 array index)
        (setf (aref array index) 0)
        (assert (= value (funcall (second *packed-aref-accessors*) array index value)))
        (assert (= value (aref array index))))))
  t)

(defun check-packed-round-trip ()
  (and (check-packed-native-access)
       (every (lambda (entry)
                (destructuring-bind (array index high low) entry
                  (and (= (aref array index) high)
                       (= (aref array (1+ index)) (aref array (1- index)) low))))
              *packed-integer-cases*)
       (every #'check-packed-adjustment *packed-adjustment-cases*)
       (stringp *packed-characters*) (simple-bit-vector-p *packed-bits*)
       (eq (gethash *packed-bits* *packed-identities*) *packed-characters*)
       (= (char-code (schar *packed-characters* 4)) #x1f642)
       (= (bit *packed-bits* 127) 1) (= (sbit *packed-bits* 128) 0)
       (= (sbit *packed-bits* 129) 1)))

(setf (gethash *packed-bits* *packed-identities*) *packed-characters*
      (sbit *packed-bits* 128) 0)
(let* ((owner (make-array 6 :element-type '(unsigned-byte 8) :adjustable t
                          :initial-contents '(1 2 3 4 5 6)))
       (view (make-array 4 :element-type '(unsigned-byte 8) :displaced-to owner
                         :displaced-index-offset 2)))
  (assert (eq owner (adjust-array owner 4 :initial-contents view)))
  (assert (equalp owner #(3 4 5 6))))
(let* ((bits (make-array 140 :element-type 'bit :initial-element 0 :adjustable t))
       (middle (make-array 5 :element-type 'bit :adjustable t
                           :displaced-to bits :displaced-index-offset 126))
       (child (make-array 3 :element-type 'bit :displaced-to middle :displaced-index-offset 1)))
  (setf (bit bits 127) 1 (bit bits 129) 1)
  (adjust-array middle 8 :initial-element 1)
  (assert (null (array-displacement middle)))
  (assert (and (= 1 (bit child 0) (bit child 2)) (zerop (bit child 1))))
  (setf (bit child 1) 1)
  (assert (and (= 1 (bit middle 2) (bit middle 7)) (zerop (bit bits 128))))
  ;; A stale view cannot expose a retained block past its target's new extent.
  (adjust-array middle 2)
  (assert (handler-case (progn (aref child 1) nil) (error () t)))
  (assert (= 1 (aref child 0))))
(defvar *packed-adjust-expansion* nil)
(deftype packed-adjust-octet ()
  (when *packed-adjust-expansion* (funcall *packed-adjust-expansion*))
  '(unsigned-byte 8))

(let* ((owner (make-array 3 :element-type '(unsigned-byte 8) :adjustable t
                          :fill-pointer 0 :initial-element 1))
       (source (make-array 3 :element-type '(unsigned-byte 8) :initial-element 7))
       (called nil)
       (*packed-adjust-expansion*
         (lambda ()
           (unless called
             (setf called t)
             (adjust-array owner 3 :displaced-to source :fill-pointer 2)))))
  (adjust-array owner 5 :element-type 'packed-adjust-octet :initial-element 9)
  (assert (and called (null (array-displacement owner)) (= 2 (fill-pointer owner))
               (= 7 (aref owner 0) (aref owner 2)) (= 9 (aref owner 3) (aref owner 4)))))
(assert (check-packed-round-trip))
