(in-package #:cl-user)

;; Exercise every byte position alone and in combination. Include negative
;; zero and NaN payloads, whose bits numeric equality cannot check.
(defparameter *image-wide-bits*
  (append (loop for index below 8 collect (ash #xa5 (* 8 index)))
          '(0 #x0000003200000017 #x0000321000007654 #x0056341200bc9a78
            #xfedcba9876543210 #x8000000000000000 #x7ff8abcd12345678
            #x00ff00ff00ff00ff #xff00ff00ff00ff00 #xfff8000000000042)))

(defparameter *image-wide-floats*
  (map 'vector (lambda (bits) (miricl:bits-float bits 0d0)) *image-wide-bits*))

(defparameter *image-wide-array*
  (make-array (length *image-wide-bits*) :element-type '(unsigned-byte 64)
              :initial-contents *image-wide-bits*))

;; Four 32-bit elements fit each physical block. Include all tail lengths,
;; zero storage, and a longer array with nonzero bytes in both word halves.
(defun image-narrow-values (length)
  (loop for index below length collect (1+ (mod (* 37 index) 255))))

(defun image-narrow-lengths () '(0 1 2 3 4 44 45 47 48 49 4099))

(defparameter *image-narrow-arrays*
  (loop for length in (image-narrow-lengths)
        collect (make-array length :element-type '(unsigned-byte 32)
                            :initial-contents (image-narrow-values length))))

;; Keep partial and exact prefixes, wide storage and long literals together.
;; Repeating the two padded 33-byte rows exercises both short prefix limits.
(defparameter *image-prefix-values*
  (let* ((low (make-list 33 :initial-element 11))
         (high (list* 11 255 (cddr low))))
    (list '(11 12 13 14 15 16 17 18) '(11 12 13 14 15 16 27 28)
          '(65536 257 4096 258) (image-narrow-values 80)
          '(11 12 13 14 15 16 27 28) '(11 12 13 14 15 16 27 28)
          low high (image-narrow-values 80) low high)))

(defparameter *image-prefix-arrays*
  (map 'vector (lambda (values)
                 (make-array (length values) :element-type '(unsigned-byte 32)
                             :initial-contents values))
       *image-prefix-values*))

(defun check-image-prefix-values ()
  (and (equal *image-prefix-values*
              (map 'list (lambda (array) (coerce array 'list)) *image-prefix-arrays*))
       (let ((first (svref *image-prefix-arrays* 4))
             (second (svref *image-prefix-arrays* 5)))
         (unwind-protect
              (progn (setf (aref first 0) 99) (= (aref second 0) 11))
           (setf (aref first 0) 11)))))

(defparameter *image-short-strings*
  (let ((first (copy-seq "MULTIPLE-VALUE-BIND"))
        (buffer (make-array 13 :element-type 'character :initial-contents "ABCDEFGHIJKLM"
                              :adjustable t :fill-pointer 2)))
    ;; The view reaches past the fill pointer. Shrinking leaves spare storage.
    (adjust-array buffer 5)
    (vector first (copy-seq first) first (copy-seq "MULTIPLE-VALUE-BIN!")
            (concatenate 'string "CAR" (string (code-char 0)))
            (make-string 0) (map 'string #'code-char '(256 955 128512 0 65536))
            buffer (make-array 2 :element-type 'character :displaced-to buffer
                                 :displaced-index-offset 3))))

(defun check-image-short-strings ()
  (let* ((strings *image-short-strings*) (first (svref strings 0))
         (buffer (svref strings 7)) (view (svref strings 8)))
    (and (string= first "MULTIPLE-VALUE-BIND")
         (string= (svref strings 1) first)
         (string= (svref strings 3) "MULTIPLE-VALUE-BIN!")
         (equal '(67 65 82 0) (map 'list #'char-code (svref strings 4)))
         (string= (svref strings 5) "")
         (equal '(256 955 128512 0 65536) (map 'list #'char-code (svref strings 6)))
         (adjustable-array-p buffer) (= (array-dimension buffer 0) 5)
         (string= buffer "AB") (string= view "DE")
         (unwind-protect
              (progn (setf (char first 0) #\! (char view 1) #\!)
                     (and (char= (aref buffer 4) #\!)
                          (char= (char (svref strings 1) 0) #\M)
                          (char= (char (svref strings 2) 0) #\!)))
           (setf (char first 0) #\M (char view 1) #\E)))))

(assert (check-image-short-strings))

;; Readable random states expose each physical 32-bit word, including its
;; high bit. Keep byte-sized, slowly varying and high-entropy states together.
(defparameter *image-word-states*
  (list #S(random-state 0 1 254 255)
        #S(random-state 255 256 257 258)
        #S(random-state #x80000000 #x3456789a #xfedcba98 #x7fffffff)
        #S(random-state #xffffffff #x12345678 #x80000001 #x76543210)))

(defparameter *image-word-state-text*
  (mapcar #'prin1-to-string *image-word-states*))

(defun check-image-wide-values ()
  (and (equal *image-wide-bits* (map 'list #'miricl:float-bits *image-wide-floats*))
       (check-image-prefix-values)
       (equal *image-wide-bits* (coerce *image-wide-array* 'list))
       (equal (mapcar #'image-narrow-values (image-narrow-lengths))
              (mapcar (lambda (array) (coerce array 'list)) *image-narrow-arrays*))
       (equal *image-word-state-text* (mapcar #'prin1-to-string *image-word-states*))))

;; Interleave equal-looking conses and shared references in a wide array.
;; The backedges let the fixture check the identities from either direction.
(defparameter *image-reference-graph*
  (let* ((count 270)
         (array (make-array (* count 5))))
    (dotimes (index count)
      (let ((pair (cons :original array)))
        (dotimes (part 5)
          (setf (svref array (+ index (* count part))) pair))))
    array))

(defun check-image-reference-graph ()
  (let* ((array *image-reference-graph*)
         (count (/ (length array) 5)))
    (dotimes (index count)
      (let ((pair (svref array index)))
        (unless (and (eq (car pair) :original) (eq (cdr pair) array))
          (return-from check-image-reference-graph nil))
        (setf (car pair) index)))
    (unwind-protect
         (loop for index below (length array)
               for slot = (mod index count)
               for pair = (svref array index)
               always (and (eq pair (svref array slot)) (= (car pair) slot)))
      (dotimes (index count) (setf (car (svref array index)) :original)))))

(assert (check-image-reference-graph))

;; Independent vectors with mostly identical contents carry cycles, shared
;; and newly discovered conses, NIL and immediate zero.
(defparameter *image-reference-rows*
  (let ((rows (make-array 24))
        (shared (list :shared)))
    (dotimes (index (length rows) rows)
      (let ((row (make-array 41 :initial-element shared)))
        (setf (svref rows index) row
              (svref row 0) nil
              (svref row 1) 0
              (svref row 2) row
              (svref row 3) (cons index row))))))

(defun check-image-reference-rows ()
  (let* ((rows *image-reference-rows*)
         (first (svref rows 0))
         (shared (svref first 4)))
    (and (eq (car shared) :shared)
         (loop for index below (length rows)
               for row = (svref rows index)
               always (and (null (svref row 0)) (eql (svref row 1) 0)
                           (eq (svref row 2) row)
                           (eql (car (svref row 3)) index)
                           (eq (cdr (svref row 3)) row)
                           (loop for j from 4 below (length row)
                                 always (eq (svref row j) shared))))
         (unwind-protect
              (progn (setf (svref first 4) nil)
                     (eq (svref (svref rows 1) 4) shared))
           (setf (svref first 4) shared)))))

(assert (check-image-reference-rows))
(assert (check-image-wide-values))
(values)
