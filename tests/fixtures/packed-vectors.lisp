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

(defun check-packed-bulk-sequences ()
  (let* ((kind '(unsigned-byte 8))
         (contents (loop for i below 84 collect (+ 1 (mod (* i i 3) 251))))
         (storage (make-array '(3 28) :element-type kind))
         (view (make-array 80 :element-type kind :displaced-to storage
                          :displaced-index-offset 1 :fill-pointer 73))
         (expected (make-array 84 :initial-contents contents)))
    ;; Cover both overlap directions with matching and different phases.
    ;; Compare against the original values and inspect inactive storage too.
    (loop for (from to) in '((2 17) (17 2) (2 18) (18 2)) do
      (loop for value in contents for i from 0 do
        (setf (row-major-aref storage i) value (aref expected i) value))
      (loop for i below 49 do
        (setf (aref expected (+ 1 to i)) (nth (+ 1 from i) contents)))
      (assert (equal (multiple-value-list
                      (replace view view :start1 to :start2 from :end2 (+ from 49)))
                     (list view)))
      (loop for i below (array-total-size storage) do
        (assert (= (row-major-aref storage i) (aref expected i)))))
    (assert (equal (multiple-value-list (fill view 255 :start 2 :end 52)) (list view)))
    (loop for i below (array-total-size storage) do
      (assert (= (row-major-aref storage i) (if (<= 3 i 52) 255 (aref expected i)))))
    (let* ((source (make-array 51 :element-type kind :initial-element 111))
           (part (subseq view 15 68))
           (copy (copy-seq view))
           (joined (concatenate '(vector (unsigned-byte 8))
                                (make-array 16 :element-type kind :initial-element 19) part '(23))))
      (assert (equal (multiple-value-list (setf (subseq view 15 70) source)) (list source)))
      (assert (= (length copy) 73))
      (assert (and (typep copy '(simple-array (unsigned-byte 8) (*)))
                   (typep part '(simple-array (unsigned-byte 8) (*)))
                   (typep joined '(simple-array (unsigned-byte 8) (*)))))
      (loop for i below 53 for original = (if (< i 37) 255 (aref expected (+ i 16))) do
        (assert (= original (aref part i) (aref joined (+ i 16)) (aref copy (+ i 15))))
        (assert (= (aref view (+ i 15)) (if (< i 51) 111 original))))
      (assert (= (aref joined 0) (aref joined 15) 19))
      (assert (= 23 (aref joined 69)))))
  (let* ((kind '(unsigned-byte 8))
         (owner (make-array 86 :element-type kind :initial-element 42 :adjustable t
                           :fill-pointer 3))
         (view (make-array 70 :element-type kind :displaced-to owner
                          :displaced-index-offset 16 :fill-pointer 46)))
    (assert (handler-case (progn (fill view 256) nil)
              (type-error () (= 42 (aref owner 16) (aref owner 61)))))
    (assert (eq view (fill view 55)))
    (assert (= 3 (length owner)))
    (assert (every (lambda (value) (= value 55)) (subseq view 0 46)))
    (assert (= 42 (aref owner 15) (aref owner 62) (aref owner 85)))
    (assert (eq view (fill view 99 :start 46 :end 46)))
    (assert (= 42 (aref owner 62)))
    ;; A stale view must reject a read beyond its target's current extent,
    ;; even when that storage was present at the time of displacement.
    (setf (fill-pointer view) 70)
    (adjust-array owner 64)
    (assert (handler-case (progn (subseq view 0 49) nil) (error () t))))
  (let* ((owner (make-array 283 :element-type 'bit :initial-element 1))
         (view (make-array 279 :element-type 'bit :displaced-to owner :displaced-index-offset 1
                          :fill-pointer 276)))
    (assert (eq view (fill view 0 :start 31 :end 265)))
    (loop for i below (array-total-size owner) do
      (assert (= (bit owner i) (if (<= 32 i 265) 0 1))))
    (let ((copy (subseq view 127 274)))
      (assert (simple-bit-vector-p copy))
      (loop for i below (length copy) do
        (assert (= (sbit copy i) (if (< i 138) 0 1))))))
  (dolist (entry *packed-wide-cases*)
    (destructuring-bind (array values) entry
      (let* ((kind (array-element-type array))
             (source (make-array 20 :element-type kind
                                 :initial-contents (loop repeat 5 append (copy-list values))))
             (target (make-array 21 :element-type kind :initial-element 7)))
        (assert (eq (replace target source) target))
        (loop for i below 20 do (assert (= (aref target i) (nth (mod i 4) values))))
        (assert (= 7 (aref target 20))))))
  (dolist (entry '((single-float -0.0f0 1.0f0) (double-float -0.0d0 1.0d0)))
    (destructuring-bind (kind negative-zero positive) entry
      (let* ((array (make-array 20 :element-type kind :initial-element positive))
             (copy (progn (fill array negative-zero :start 1 :end 19) (copy-seq array))))
        (assert (eq kind (array-element-type copy)))
        (assert (and (eql positive (aref copy 0)) (eql positive (aref copy 19))))
        (loop for i from 1 below 19 do (assert (minusp (float-sign (aref copy i))))))))
  (let* ((character (code-char #x1f642))
         (string (make-string 21 :initial-element #\A)))
    (fill string character :start 1 :end 20)
    (let ((copy (subseq string 4)))
      (assert (= 17 (length copy)))
      (loop for i below 16 do (assert (char= character (char copy i))))
      (assert (char= #\A (char copy 16)))))
  t)

(defun check-packed-bit-array-logic ()
  (labels ((patterned-bits (size salt)
             (let ((bits (make-array size :element-type 'bit)))
               (dotimes (i size bits)
                 (setf (bit bits i)
                       (ldb (byte 1 (mod i 11))
                            (+ (* (+ i salt) (+ i 315)) (* i salt salt)))))))
           (check-operation (operator reference a b &optional (target nil target-p))
             (let* ((expected (loop for i below (array-total-size a)
                                    for x = (row-major-aref a i)
                                    collect (logand 1 (if b
                                                          (funcall reference x (row-major-aref b i))
                                                          (funcall reference x)))))
                    (arguments (append (if b (list a b) (list a))
                                       (when target-p (list target))))
                    (values (multiple-value-list (apply operator arguments)))
                    (result (first values)))
               (assert (null (rest values)))
               (assert (eq 'bit (array-element-type result)))
               (assert (equal (array-dimensions result) (array-dimensions a)))
               (cond ((eq target t) (assert (eq result a)))
                     (target (assert (eq result target)))
                     (t (assert (and (not (eq result a)) (not (eq result b))))))
               (loop for bit in expected for i from 0 do
                 (assert (= bit (row-major-aref result i))))))
           (check-outside (storage before offset count)
             (let ((end (+ offset count)))
               (loop for original across before for i from 0
                     unless (and (<= offset i) (< i end)) do
                       (assert (= original (bit storage i)))))))
    ;; Check each Boolean operation across a common nonzero phase, with
    ;; a multidimensional destination and live neighbors in both fringes.
    (let* ((shape '(7 61))
           (count (reduce #'* shape))
           (left-storage (patterned-bits (+ count 32) 3))
           (right-storage (patterned-bits (+ count 160) 5))
           (left-before (map 'vector #'identity left-storage))
           (right-before (map 'vector #'identity right-storage))
           (a (make-array shape :element-type 'bit :displaced-to left-storage
                          :displaced-index-offset 29))
           (b (make-array shape :element-type 'bit :displaced-to right-storage
                          :displaced-index-offset 157))
           (storage (patterned-bits (+ count 288) 7))
           (before (map 'vector #'identity storage))
           (target (make-array shape :element-type 'bit :displaced-to storage
                               :displaced-index-offset 285)))
      (dolist (pair '((bit-and logand) (bit-andc1 logandc1) (bit-andc2 logandc2)
                      (bit-eqv logeqv) (bit-ior logior) (bit-nand lognand) (bit-nor lognor)
                      (bit-orc1 logorc1) (bit-orc2 logorc2) (bit-xor logxor)))
        (check-operation (first pair) (second pair) a b target)
        (check-outside storage before 285 count))
      (check-operation 'bit-not 'lognot a nil target)
      (check-outside storage before 285 count)
      (check-operation 'bit-xor 'logxor a b)
      (check-operation 'bit-andc1 'logandc1 a b nil)
      (assert (handler-case (progn (bit-xor a b (make-array (reverse shape) :element-type 'bit)) nil)
                (error () t)))
      (check-operation 'bit-xor 'logxor a b target)
      (check-outside left-storage left-before 0 0)
      (check-outside right-storage right-before 0 0))
    ;; Capture both shifted sources before the first store, whether the
    ;; original phases match, differ, or one source begins at the result.
    (loop for (left right destination) in '((29 285 157) (13 247 128) (29 158 29)) do
      (let* ((count 395)
             (storage (patterned-bits (+ count (max left right destination) 3) 11))
             (before (map 'vector #'identity storage))
             (a (make-array count :element-type 'bit :displaced-to storage
                            :displaced-index-offset left))
             (b (make-array count :element-type 'bit :displaced-to storage
                            :displaced-index-offset right))
             (target (make-array count :element-type 'bit :displaced-to storage
                                 :displaced-index-offset destination)))
        (check-operation 'bit-xor 'logxor a b target)
        (check-outside storage before destination count)
        (check-operation 'bit-not 'lognot a nil target)
        (check-outside storage before destination count)))
    ;; A bit array's dimensions define the range, even when its active
    ;; sequence length is smaller than a single block.
    (let* ((length 301)
           (storage (patterned-bits 334 13))
           (before (map 'vector #'identity storage))
           (a (make-array length :element-type 'bit :displaced-to storage
                          :displaced-index-offset 29 :fill-pointer 5))
           (b (make-array length :element-type 'bit :displaced-to (patterned-bits 332 17)
                          :displaced-index-offset 29 :fill-pointer 2)))
      (check-operation 'bit-orc2 'logorc2 a b t)
      (check-operation 'bit-not 'lognot a nil t)
      (assert (= 5 (fill-pointer a)))
      (assert (= 2 (fill-pointer b)))
      (check-outside storage before 29 length)))
  t)

(defun check-packed-scans-and-comparisons ()
  ;; Out-of-range needles must stay absent even when their low bits
  ;; equal a stored element. Hit sentinels flank the selected interval.
  (dolist (entry '((bit 128 0 1 2)
                   ((signed-byte 1) 128 0 -1 1)
                   ((signed-byte 3) 32 1 -2 6)
                   ((signed-byte 7) 16 1 -2 126)
                   ((unsigned-byte 16) 8 1 65535 65536)
                   ((signed-byte 31) 4 1 -1073741824 1073741824)
                   ((unsigned-byte 64) 2 1 #xfedcba9876543210 #x1fedcba9876543210)
                   ((unsigned-byte 128) 1 1 #xfedcba98765432100123456789abcdef
                                             #x1fedcba98765432100123456789abcdef)))
    (destructuring-bind (kind slots other item absent) entry
      (let* ((middle (+ slots 3))
             (last (+ (* 2 slots) 5))
             (active (+ last 3))
             (storage (make-array (+ active 7) :element-type kind :initial-element other))
             (view (make-array (+ active 3) :element-type kind :displaced-to storage
                               :displaced-index-offset 3 :fill-pointer active)))
        (dolist (index (list 1 3 middle last active))
          (setf (aref view index) item))
        (assert (equal (multiple-value-list (count item view :start 2)) '(3)))
        (assert (= 2 (count item view :start 2 :end last :from-end t)))
        (assert (= 3 (position item view :start 2)))
        (assert (= last (position item view :start 2 :from-end t :test 'eql)))
        (assert (eql item (find item view :start 2 :from-end t)))
        (assert (eql other (find item view :start 2 :test-not #'eql)))
        (assert (= (- active 5) (count item view :start 2 :test-not #'eql)))
        (assert (= 0 (count absent view)))
        (assert (null (position absent view)))
        (assert (= (1- active) (position absent view :test-not #'eql :from-end t)))
        (assert (null (position item view :start active))))))
  (let ((zeros (make-array 132 :element-type '(mod 1) :initial-element 0)))
    (assert (= 130 (count 0 zeros :start 1 :end 131)))
    (assert (null (find 1 zeros))))
  (dolist (entry '((single-float -0.0f0 0.0f0 0.1f0)
                   (double-float -0.0d0 0.0d0 0.1d0)))
    (destructuring-bind (kind negative-zero positive-zero fraction) entry
      (let ((a (make-array 18 :element-type kind :initial-element fraction))
            (b (make-array 18 :element-type kind :initial-element fraction)))
        (setf (aref a 3) positive-zero (aref a 8) negative-zero
              (aref b 3) negative-zero (aref b 8) negative-zero)
        (assert (= 1 (count negative-zero a)))
        (assert (= 2 (count negative-zero a :test #'=)))
        (assert (= 16 (count fraction a)))
        (assert (= 3 (position positive-zero a)))
        (assert (minusp (float-sign (find negative-zero a))))
        (assert (= 3 (mismatch a b)))
        (assert (equalp a b)))))
  (let* ((kind '(unsigned-byte 8))
         (a (make-array 60 :element-type kind :displaced-index-offset 1
                        :displaced-to (make-array 63 :element-type kind :initial-element 7)
                        :fill-pointer 56))
         (b (make-array 61 :element-type kind :displaced-index-offset 4
                        :displaced-to (make-array 67 :element-type kind :initial-element 7)
                        :fill-pointer 57)))
    (loop for index below 49 for value = (+ 9 (mod (* index 19) 223)) do
      (setf (aref a (+ index 4)) value (aref b (+ index 6)) value))
    (setf (aref a 53) 1 (aref b 55) 2)
    (assert (null (mismatch a b :start1 4 :end1 53 :start2 6 :end2 55)))
    (assert (= 4 (mismatch a b :from-end t :start1 2 :end1 53 :start2 6 :end2 55)))
    (assert (= 53 (mismatch a b :start1 4 :end1 53 :start2 6 :end2 56)))
    (setf (aref b 22) 0 (aref b 40) 0)
    (assert (= 53 (mismatch a b :start1 2 :end1 53 :start2 6 :end2 55 :from-end t :test-not #'eql)))
    (assert (= 20 (mismatch a b :start1 4 :end1 53 :start2 6 :end2 55)))
    (assert (= 39 (mismatch a b :start1 2 :end1 53 :start2 6 :end2 55 :from-end t)))
    (let ((calls 0))
      (assert (null (mismatch a b :start1 4 :end1 53 :start2 6 :end2 55
                              :test (lambda (x y) (incf calls) (or (zerop y) (= x y))))))
      (assert (plusp calls)))
    (let ((seen nil))
      (assert (= 0 (count :missing a :start 17 :end 21 :from-end t
                          :key (lambda (value) (push value seen) value))))
      (assert (equal seen (loop for i from 17 below 21 collect (aref a i)))))
    (let ((pattern (make-array 3 :element-type kind :initial-contents '(0 247 0))))
      (setf (aref a 1) 247 (aref a 16) 247 (aref a 47) 247 (aref a 56) 247)
      (assert (= 16 (search pattern a :start1 1 :end1 2 :start2 3)))
      (assert (= 47 (search pattern a :start1 1 :end1 2 :start2 3 :from-end t)))
      (assert (null (search pattern a :start1 1 :end1 2 :start2 48)))))
  (let* ((upper (code-char #x39b))
         (lower (code-char #x3bb))
         (a (make-string 37 :initial-element #\A))
         (b (make-string 39 :initial-element #\A)))
    (setf (char a 13) upper (char b 15) lower)
    (assert (= 13 (position upper a :test #'char= :start 2 :end 32)))
    (assert (null (position lower a)))
    (assert (eql upper (find lower a :test #'char-equal)))
    (assert (= 13 (search (string lower) a :start2 2 :test #'char-equal)))
    (assert (null (search (string lower) a :start2 2)))
    (assert (= 13 (search (string upper) a :start2 2 :from-end t)))
    (assert (string-equal a b :start1 2 :end1 35 :start2 4 :end2 37))
    (assert (= 13 (string/= a b :start1 2 :end1 35 :start2 4 :end2 37)))
    (assert (eql (and (char< upper lower) 13)
                 (string< a b :start1 2 :end1 35 :start2 4 :end2 37)))
    (setf (char b 15) upper)
    (assert (string= a b :start1 2 :end1 35 :start2 4 :end2 37))
    (assert (= 35 (string<= a b :start1 2 :end1 35 :start2 4 :end2 37)))
    (let ((copy (subseq b 2)))
      (assert (equal a copy))
      (setf (char copy 13) lower)
      (assert (equalp a copy))
      (assert (not (equal a copy)))))
  (let* ((storage (make-array 275 :element-type 'bit :initial-element 1))
         (a (make-array 260 :element-type 'bit :displaced-to storage :displaced-index-offset 3
                        :fill-pointer 255))
         (b (make-array 255 :element-type 'bit :initial-element 1)))
    (dolist (index '(0 60 61 124 125 188 189 254))
      (setf (bit a index) 0 (bit b index) 0))
    (assert (= 6 (count 0 a :start 1 :end 254)))
    (assert (= 60 (position 0 a :start 1 :end 254)))
    (assert (= 189 (position 0 a :start 1 :end 254 :from-end t)))
    (assert (equal a b))
    (setf (bit b 188) 1)
    (assert (not (equal a b)))
    (assert (= 189 (mismatch a b :from-end t))))
  (let* ((kind '(signed-byte 7))
         (a (make-array '(3 9) :element-type kind
                        :displaced-to (make-array 30 :element-type kind :initial-element -5)
                        :displaced-index-offset 3))
         (b (make-array '(3 9) :element-type kind :initial-element -5))
         (c (make-array '(3 9) :element-type 'single-float :initial-element -5.0f0)))
    (assert (equalp a b))
    (assert (equalp a c))
    (setf (aref b 2 8) -4 (aref c 2 8) -4.0f0)
    (assert (not (equalp a b)))
    (assert (not (equalp a c)))
    (assert (equalp b c)))
  t)

(assert (check-packed-bulk-sequences))
(assert (check-packed-bit-array-logic))
(assert (check-packed-scans-and-comparisons))
(assert (check-packed-round-trip))
