;;;; Clojure arrays use mutable Common Lisp vectors; primitive element types
;;;; survive saving an image and cloning an array.
;;;; Character arrays store scalar codes in unsigned 32-bit slots so their
;;;; mutable array type stays distinct from a string and a signed int array.
(in-package :miriclj)

(defun array-language-value (array index)
  (let ((value (aref array index)))
    (cond ((bit-vector-p array) (clj-bool (= value 1)))
          ((equal (array-element-type array) '(unsigned-byte 32)) (checked-code-char value))
          (t value))))

(defun array-language-seq (array index)
  (when (< index (length array))
    (let ((remaining (- (length array) index)))
      (sequence-position remaining
        (array-language-value array index)
        (array-language-seq array (1+ index))
        :index index :stride 1
        ;; REST can observe a different length on an adjustable array
        ;; or a vector with a fill pointer, including through a held seq.
        :fixed-extent (typep array 'simple-array)))))

(defun array-long-value (value)
  (checked-number value)
  (cond ((floatp value)
         (case (float-special value)
           (:nan 0) (:positive-infinity #x7fffffffffffffff) (:negative-infinity (- (ash 1 63)))
           (t (min #x7fffffffffffffff (max (- (ash 1 63)) (truncate value))))))
        ((clj-decimal-p value)
         (let ((scale (clj-decimal-scale value)))
           (if (or (<= scale -64) (>= scale (length (integer-digits (clj-decimal-unscaled value)))))
               0 (signed-long-bits (truncate (decimal-rational value))))))
        (t (signed-long-bits (truncate (integer-magnitude value))))))

(defun primitive-array-value (type value)
  (cond ((eq type t) value)
        ((eq type 'bit)
         (cond ((eq value t) 1) ((eq value :false) 0) (t (raise-clj :type "Expected a boolean array element"))))
        ((equal type '(unsigned-byte 32))
         (unless (characterp value) (raise-clj :type "Expected a character array element"))
         (char-code value))
        ((eq type 'double-float) (number-double-value value))
        ((eq type 'single-float)
         (let ((d (number-double-value value)))
           (cond ((float-special d) (special-float (float-special d) 0f0))
                 ((>= (abs d) (- (expt 2 128) (expt 2 103)))
                  (special-float (if (minusp d) :negative-infinity :positive-infinity) 0f0))
                 (t (float d 0f0)))))
        ((or (eq type 'fixnum) (equal type '(signed-byte 64))) (array-long-value value))
        (t (let* ((width (second type)) (n (number-int-value value))
                  (half (ash 1 (1- width))))
             (- (mod (+ n half) (* 2 half)) half)))))

(defun make-primitive-array (type size-or-seq init supplied)
  (let* ((sequence-input (and (not supplied) (not (clj-number-p size-or-seq))))
         (items (when sequence-input (seq-value size-or-seq)))
         (size (cond (sequence-input (value-count items)) (supplied (checked-int-argument size-or-seq))
                     (t (number-int-value size-or-seq))))
         (fill (and supplied (cond ((eq type 'bit) (or (eq init :false) (eq init t)))
                                   ((equal type '(unsigned-byte 32)) (characterp init))
                                   (t (clj-number-p init))))))
    (unless (<= 0 size (1- array-dimension-limit)) (raise-clj :bounds "Invalid array size ~D" size))
    (let ((array (make-array size :element-type type
                             :initial-element (cond (fill (primitive-array-value type init))
                                                    ((eq type 'double-float) 0d0)
                                                    ((eq type 'single-float) 0f0)
                                                    (t 0)))))
      (when (and supplied (not fill)) (setf items (seq-value init)))
      (loop for i below size while items do
        (setf (aref array i) (primitive-array-value type (seq-first items)))
        (when (< (1+ i) size) (setf items (seq-next items))))
      array)))

(defmacro define-primitive-array (name type)
  `(defcore ,name (1 2) (size-or-seq &optional (init nil supplied))
     (make-primitive-array ',type size-or-seq init supplied)))

(define-primitive-array "byte-array" (signed-byte 8))
(define-primitive-array "short-array" (signed-byte 16))
(define-primitive-array "int-array" (signed-byte 32))
(define-primitive-array "long-array" (signed-byte 64))
(define-primitive-array "float-array" single-float)
(define-primitive-array "double-array" double-float)
(define-primitive-array "char-array" (unsigned-byte 32))
(define-primitive-array "boolean-array" bit)

(defcore "bytes" (1 1) (value)
  (cond ((clj-nil-p value) nil)
        ((and (vectorp value) (equal (array-element-type value) '(signed-byte 8))) value)
        (t (raise-clj :type "Expected a byte array"))))

(defparameter *primitive-component-types*
  '((:primitive-boolean . bit) (:primitive-char . (unsigned-byte 32))
    (:primitive-byte . (signed-byte 8)) (:primitive-short . (signed-byte 16))
    (:primitive-int . (signed-byte 32)) (:primitive-long . (signed-byte 64))
    (:primitive-float . single-float) (:primitive-double . double-float)))

;; Nested arrays retain the component type even for an empty row. A row
;; can be replaced by another array of a different length, but its element
;; class must still be compatible. Primitive arrays are invariant.
(defun array-component-class (array)
  (cond ((reference-array-p array) (reference-array-component array))
        ((and (vectorp array) (not (stringp array)))
         (let ((type (array-element-type array)))
           (cond ((eq type t) :object-class)
                 ((eq type 'fixnum) :primitive-long)
                 (t (car (rassoc type *primitive-component-types* :test #'equal))))))))

(defun compatible-component-p (actual expected)
  (cond ((consp expected)
         (and (consp actual) (compatible-component-p (cdr actual) (cdr expected))))
        ((assoc actual *primitive-component-types*) (eq actual expected))
        ((consp actual) (eq expected :object-class))
        (t (nominal-subclass-p actual expected))))

(defun checked-reference-element (component value)
  (unless (or (clj-nil-p value)
              (if (consp component)
                  (compatible-component-p (array-component-class value) (cdr component))
                  (builtin-instance-p component value)))
    (raise-clj :type "Array element is incompatible with ~A" component))
  value)

(defcore "make-array" (2 nil) (component size &rest more)
  (unless (language-class-p component) (raise-clj :type "Expected an array component class"))
  (when (>= (length more) 255) (raise-clj :bounds "Too many array dimensions"))
  (let ((dimensions (mapcar #'checked-int-argument (cons size more)))
        (primitive (cdr (assoc component *primitive-component-types*)))
        (element component))
    ;; Check every dimension before allocating, including those after a zero.
    (loop for n in dimensions for width = n then (* width n) sum width into total
          unless (and (<= 0 n) (< n array-dimension-limit) (< total array-total-size-limit))
            do (raise-clj :bounds "Invalid array dimensions ~A" dimensions))
    (loop repeat (length more) do (setf element (cons :array element)))
    (labels ((allocate (type dims)
               (let ((n (car dims)))
                 (if (and primitive (null (cdr dims)))
                     (make-primitive-array primitive n nil nil)
                     (let ((storage (make-array n :initial-element nil)))
                       (when (cdr dims)
                         (dotimes (i n)
                           (setf (aref storage i) (allocate (cdr type) (cdr dims)))))
                       (if (eq type :object-class) storage (make-reference-array type storage)))))))
      (allocate element dimensions))))

(defun into-primitive-element (type value)
  (cond ((or (equal type '(signed-byte 64)) (eq type 'double-float))
         ;; Reflective stores into long[] and double[] permit unboxing and widening.
         (when (characterp value) (setf value (char-code value)))
         (unless (or (integerp value) (and (eq type 'double-float) (floatp value)))
           (raise-clj :type "Incompatible primitive array element"))
         (primitive-array-value type value))
        ((and (consp type) (eq (car type) 'signed-byte))
         (let ((bound (ash 1 (1- (second type)))))
           (checked-fixed-integer value (- bound) (1- bound) t)))
        ((equal type '(unsigned-byte 32))
         (char-code (funcall (core-function "char") value)))
        ((eq type 'single-float) (funcall (core-function "float") value))
        (t (primitive-array-value type value))))

(defcore "into-array" (1 2) (type-or-seq &optional (source nil supplied))
  (let* ((items (data-items (if supplied source type-or-seq)))
         (component (if supplied type-or-seq (or (language-class (first items)) :object-class)))
         (primitive (cdr (assoc component *primitive-component-types*))))
    (cond (primitive
           (make-array (length items) :element-type primitive :initial-contents
                       (mapcar (lambda (item) (into-primitive-element primitive item)) items)))
          ((eq component :object-class) (coerce items 'simple-vector))
          ((language-class-p component)
           (dolist (item items) (checked-reference-element component item))
           (make-reference-array component (coerce items 'simple-vector)))
          (t (raise-clj :type "Expected an array component class")))))

(defun require-language-array (object)
  (setf object (array-elements object))
  (unless (and (vectorp object) (not (stringp object)))
    (raise-clj :type "Expected an array"))
  object)

(defun checked-array-index (array index)
  (let ((n (checked-int-argument index)))
    (unless (< -1 n (length array)) (raise-clj :bounds "Invalid array index ~D" n))
    n))

(defun indexed-get (object index)
  (if (and (js:available-p) (js:valuep object)) (foreign-get object index)
      (let ((array (require-language-array object)))
        (array-language-value array (checked-array-index array index)))))

(defun indexed-set (object index value)
  (if (and (js:available-p) (js:valuep object)) (foreign-set object index value)
      (let* ((array (require-language-array object)) (i (checked-array-index array index)))
        (setf (aref array i)
              (if (reference-array-p object) (checked-reference-element (reference-array-component object) value)
                  (primitive-array-value (array-element-type array) value)))
        value)))

(defcore "aget" (2 nil) (array index &rest indices)
  (reduce #'indexed-get indices :initial-value (indexed-get array index)))

(defcore "aset" (3 nil) (array index &rest path-and-value)
  (loop while (rest path-and-value) do
    (setf array (indexed-get array index) index (pop path-and-value)))
  (indexed-set array index (first path-and-value)))

(defcore "alength" (1 1) (array)
  (if (and (js:available-p) (js:valuep array)) (foreign-get array "length")
      (length (require-language-array array))))

(defcore "aclone" (1 1) (array)
  (let ((copy (copy-seq (require-language-array array))))
    (if (reference-array-p array) (make-reference-array (reference-array-component array) copy) copy)))
