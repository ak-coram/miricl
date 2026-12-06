;;;; Exercise the same record grammar through the host and guest chunk codecs.
(in-package :miricl-compiler)

(defun check-fasl-vector-records (path)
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
      (dolist (broken '((10 0 1 14 0 0 0) (10 0 1 14 2 0 0)
                        (10 2 1 14 1 0 1) (10 0 1 14 1 0 1)
                        (10 0 1 14 1 1 0) (10 0 1 14 1 0)
                        (10 0 2 14 2 0 0 14 1 0 0)
                        (10 0 1 14 128 128 128 128 8 0 0)
                        (10 0 1 15 255 255 255 255 7 0) ; insufficient bytes for the size
                        (10 0 1 15 1 0 128)             ; truncated element
                        (10 0 1 15 1 0 3)               ; relative edge below zero
                        (10 254 255 255 255 7 1 15 1 0 9) ; relative edge above signed 31 bits
                        (10 0 1 15 0 128 128 128 128 8))) ; oversized type ID
        (assert (handler-case (progn (decode broken) nil)
                  (error (condition) (plusp (length (princ-to-string condition))))))
        (assert (round-trip records 0)))
      ;; The graph validator applies unit-wide bounds after decoding all blocks.
      (dolist (broken '((10 0 1 15 0 1) (10 0 1 15 1 0 2)))
        (let ((decoded (decode broken)))
          (assert (handler-case (progn (validate-fasl-graph '(0) decoded) nil)
                    (program-error (condition) (plusp (length (princ-to-string condition))))))))
      t)))
