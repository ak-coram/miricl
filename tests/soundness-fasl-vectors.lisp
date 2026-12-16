;;;; Exercise the same record grammar through the host and guest chunk codecs.
(in-package :miricl-compiler)

(defun check-indexed-fasl-records (path)
  ;; A cons run crosses into a partial final block and links back to its start.
  (let* ((tail (1+ +fasl-block-size+))
         (records (make-array (1+ tail))))
    (setf (aref records 0) '(0))
    (loop for i from 1 to tail do
      (setf (aref records i) (list 5 tail (if (= i tail) 1 (1+ i)) 0)))
    (call-with-program-output path
      (lambda (out) (write-indexed-unit out '(1) records :definitions '("fixture.lisp" nil))))
    (let* ((unit (first (read-units path :records nil)))
           (start (ir-unit-payload-start unit))
           (entries (with-open-file (in path :element-type '(unsigned-byte 8))
                      (nth-value 1 (read-indexed-directory in start (ir-unit-payload-end unit)))))
           (index (position 4 entries :key #'first)))
      (assert (equalp records (read-unit-records unit)))
      ;; Locate the explicit definition directory by kind. Only its key changes.
      (assert index)
      (flet ((write-key (key)
               (with-open-file (out path :element-type '(unsigned-byte 8)
                                         :direction :output :if-exists :overwrite)
                 (file-position out (+ start 20 (* 16 index) 4))
                 (write-u32 key out))))
        (write-key 1)
        (assert (handler-case (progn (read-units path :records nil) nil)
                  (error (condition) (plusp (length (princ-to-string condition))))))
        (write-key 0)
        (assert (equalp records (ir-unit-records (first (read-units path)))))))))

(defun check-fasl-vector-records (path)
  (check-indexed-fasl-records path)
  (labels ((read-chunk ()
             (with-open-file (in path :element-type '(unsigned-byte 8))
               (read-binary-chunk in 0 (file-length in))))
           (decode (octets)
             (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
               (write-sequence octets out))
             (read-chunk))
           (round-trip (records base)
             (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
               (write-binary-chunk records out base))
             (equalp records (read-chunk))))
    ;; Repeated, self, forward and cross-block IDs keep their order and type.
    ;; Both a scalar and a multidimensional array use the general record form.
    (let ((records #((6 (1) 0 (0)) (6 (2) 0 (0 1)) (6 (0) 300 ())
                     (6 (5) 300 (300 4 3 300 0)) (6 () 0 (0)) (6 (1 1) 0 (0)))))
      (assert (round-trip records 0))
      (assert (round-trip #((6 (4) 268435455 (1073741823 1 257 256))
                            (6 (2) 0 (1073741824 2147483646))) 256))
      (assert (equalp (decode '(10 0 1 15 3 1 4 1 4)) #((6 (3) 1 (2 0 2)))))
      ;; The second-slot copy uses the decoded IDs, including the relative
      ;; first edge. Mutating a decoded description cannot alter another ID.
      (let ((decoded (decode '(10 0 5 15 3 0 5 4 2 15 0 1 236 235 1))))
        (assert (equalp decoded #((6 (3) 0 (1 2 1)) (6 (0) 1 ())
                                  (6 (3) 0 (1 2 1)) (6 (3) 0 (1 2 1)) (0))))
        (setf (car (fourth (aref decoded 2))) 0)
        (assert (= 1 (car (fourth (aref decoded 0))) (car (fourth (aref decoded 3))))))
      (assert (round-trip #((6 (0) 0 ()) (6 (0) 0 ()) (6 (0) 1 ())
                            (6 (3) 0 (7 7 7)) (6 (3) 1 (7 7 7)) (6 (3) 0 (7 7 7))) 0))
      (assert (round-trip (make-array 12 :initial-element '(6 (3) 0 (300 4 300))) 0))
      (let ((graph #((0) (4 "T" "COMMON-LISP" 0)
                     (6 (3) 1 (2 3 2)) (6 (3) 1 (2 3 2)) (6 (3) 1 (2 3 2)))))
        (assert (round-trip graph 0))
        (when (nth-value 1 (compiler-primitive 10 1 "%FASL-RECORDS"))
          (progv (mapcar (lambda (name) (compiler-primitive 10 1 name))
                         '("%FASL-RECORDS" "%FASL-VALUES" "%FASL-STATES"))
                 (list (read-chunk) (make-array (length graph)) (make-array (length graph) :initial-element 0))
            (let ((a (compiler-primitive 27 2)) (b (compiler-primitive 27 3)) (c (compiler-primitive 27 4)))
              (assert (and (eq (aref a 0) a) (eq (aref b 1) b) (eq (aref c 0) a)))
              (setf (aref c 0) nil)
              (assert (and (eq (aref a 0) a) (eq (aref b 0) a)))))))
      (dolist (broken '((10 0 1 14 0 0 0) (10 0 1 14 2 0 0)
                        (10 2 1 14 1 0 1) (10 0 1 14 1 0 1)
                        (10 0 1 14 1 1 0) (10 0 1 14 1 0)
                        (10 0 2 14 2 0 0 14 1 0 0)
                        (10 0 1 14 128 128 128 128 8 0 0)
                        (10 0 1 15 255 255 255 255 7 0) ; insufficient bytes for the size
                        (10 0 1 15 1 0 128)             ; truncated element
                        (10 0 1 15 1 0 3)               ; relative edge below zero
                        (10 254 255 255 255 7 1 15 1 0 9) ; relative edge above signed 31 bits
                        (10 0 1 15 0 128 128 128 128 8) ; oversized type ID
                        (10 0 1 235) (10 0 2 15 0 0 236) (10 0 2 14 1 0 0 235)
                        (10 0 6 15 1 0 0 235 235 235 235 235))) ; copies cannot earn more credit
        (assert (handler-case (progn (decode broken) nil)
                  (error (condition) (plusp (length (princ-to-string condition))))))
        (assert (round-trip records 0)))
      ;; The graph validator applies unit-wide bounds after decoding all blocks.
      (dolist (broken '((10 0 1 15 0 1) (10 0 1 15 1 0 2)))
        (let ((decoded (decode broken)))
          (assert (handler-case (progn (validate-fasl-graph '(0) decoded) nil)
                    (program-error (condition) (plusp (length (princ-to-string condition))))))))
      t)))
