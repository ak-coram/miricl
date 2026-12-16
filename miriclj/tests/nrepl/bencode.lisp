;;;; Check every byte boundary without depending on TCP packet coalescing.
(in-package #:miriclj.nrepl)

(defun check-reader (bytes split)
  (let* ((index 0)
         (reader (message-reader
           (lambda (buffer)
             (let* ((end (min (if (< index split) split (length bytes))
                              (+ index (length buffer))))
                    (count (- end index)))
               (replace buffer bytes :start2 index :end2 end)
               (setf index end)
               count)))))
    (let ((request (funcall reader)))
      (assert (equal (gethash "op" request) "eval"))
      (assert (equal (gethash "code" request) "Ω😀"))
      (assert (equal (gethash "id" request) -75))
      (assert (equal (gethash "x" (gethash "options" request)) '("α" 0 nil)))
      (assert (equal (miricl-utf8:decode (encode-message request))
                     "d4:code6:Ω😀2:idi-75e2:op4:eval7:optionsd1:xl2:αi0eleeee")))
    (assert (equal (gethash "op" (funcall reader)) "clone"))))

(let ((bytes (miricl-utf8:encode
  "d4:code6:Ω😀2:idi-75e2:op4:eval7:optionsd1:xl2:αi0eleeeed2:op5:clonee")))
  (dotimes (index (1+ (length bytes))) (check-reader bytes index)))

(defun read-fixture (bytes)
  (funcall (message-reader
            (lambda (buffer)
              (replace buffer bytes)
              (prog1 (length bytes) (setf bytes #()))))))

(let* ((octets (miricl-utf8:encode "d4:code1:x10:-unencodedl4:codeee")))
  (setf (aref octets 9) 255)
  (assert (equalp (gethash "code" (read-fixture octets)) #(255))))

(dolist (frame '("d1:xi9223372036854775808ee" "d1:xi-9223372036854775809ee"
                 "d1:xi-0ee" "d1:xi01ee" "d1:xiee" "d1:x01:ae"
                 "d1:xle1:xlee" "d1:xi1e" "d1:x1:" "d1:xe" "d1:x999999999:"
                 "d10:-unencoded1:xe"))
  (assert (handler-case (progn (read-fixture (miricl-utf8:encode frame)) nil)
            (error () t))))
(assert (= -9223372036854775808
           (gethash "x" (read-fixture (miricl-utf8:encode "d1:xi-9223372036854775808ee")))))
