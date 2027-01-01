;;;; Strict UTF-8 for applications and editor libraries.
(defpackage #:miricl-utf8
  (:use #:cl)
  (:export #:width #:encode #:decode))
(in-package #:miricl-utf8)

;; A second optional bundle may carry this same unit.
(defvar *installed* nil)
(unless *installed*
  (defun width (character)
    "Return the UTF-8 byte count for CHARACTER. Signal an error for an invalid scalar."
    (let ((code (char-code character)))
      (cond ((< code #x80) 1)
            ((< code #x800) 2)
            ((or (<= #xd800 code #xdfff) (> code #x10ffff))
             (error "Invalid UTF-8 scalar U+~X." code))
            ((< code #x10000) 3)
            (t 4))))

  (defun checked-end (sequence start end)
    (let ((end (or end (length sequence))))
      (unless (and (integerp start) (integerp end) (<= 0 start end (length sequence)))
        (error "Invalid UTF-8 range ~S to ~S for length ~D." start end (length sequence)))
      end))

  ;; OUT and LIMIT delimit unpublished space. Return the next byte
  ;; position, or NIL if the caller needs to retry with more space.
  (defun encode-into (text start end bytes out limit)
    (loop for i from start below end
          for c = (char text i) for code = (char-code c) do
            (cond ((< code #x80)
                   (when (>= out limit) (return nil))
                   (setf (aref bytes out) code)
                   (incf out))
                  (t
                   (let ((extra (1- (width c))))
                     (when (>= (+ out extra) limit) (return nil))
                     (setf (aref bytes out) (logior (aref #(0 #xc0 #xe0 #xf0) extra)
                                                   (ash code (* -6 extra))))
                     (incf out)
                     (loop for shift from (* -6 (1- extra)) to 0 by 6 do
                       (setf (aref bytes out) (logior #x80 (logand #x3f (ash code shift))))
                       (incf out)))))
          finally (return out)))

  (defun encode (text &key (start 0) end)
    "Encode the characters from START up to END in TEXT as UTF-8 octets."
    (check-type text string)
    (let* ((end (checked-end text start end))
           (size (loop for i from start below end sum (width (char text i))))
           (bytes (make-array size :element-type '(unsigned-byte 8))))
      (unless (eql size (encode-into text start end bytes 0 size))
        (error "Text changed during UTF-8 encoding."))
      bytes))

  (defun decode (octets &key (start 0) end invalid-byte-offset)
    "Decode UTF-8 bytes from START to END. By default signal an error for
malformed input. If INVALID-BYTE-OFFSET is supplied, preserve malformed bytes
as that offset plus the byte, returning a vector of character codes when needed."
    (check-type octets vector)
    (when invalid-byte-offset
      (check-type invalid-byte-offset (integer 0 #xffffff00)))
    (let* ((end (checked-end octets start end))
           (size (- end start))
           (text (make-string size))
           (index start) (out 0) (codes nil))
      (loop while (< index end) do
        (let* ((byte (aref octets index))
               (extra (cond ((not (typep byte '(unsigned-byte 8)))
                             (error "Invalid octet at UTF-8 byte ~D." index))
                            ((< byte #x80) 0) ((<= #xc2 byte #xdf) 1)
                            ((<= #xe0 byte #xef) 2) ((<= #xf0 byte #xf4) 3)))
               (valid (and extra (< (+ index extra) end)))
               (code (when valid (logand byte (aref #(#x7f #x1f #x0f #x07) extra)))))
          (when valid
            (dotimes (i extra)
              (let ((next (aref octets (+ index 1 i))))
                (unless (typep next '(integer #x80 #xbf))
                  (setf valid nil)
                  (return))
                (setf code (+ (ash code 6) (logand next #x3f)))))
            (unless (and (<= (aref #(0 #x80 #x800 #x10000) extra) code #x10ffff)
                         (not (<= #xd800 code #xdfff)))
              (setf valid nil)))
          (unless valid
            (unless invalid-byte-offset (error "Invalid UTF-8 at byte ~D." index))
            ;; Consume only the lead byte. A non-continuation byte can
            ;; begin the next valid sequence.
            (unless codes
              (setf codes (make-array size :element-type '(unsigned-byte 32)))
              (dotimes (i out) (setf (aref codes i) (char-code (char text i)))))
            (setf extra 0 code (+ invalid-byte-offset byte)))
          (if codes (setf (aref codes out) code)
              (setf (char text out) (or (code-char code) (error "Unsupported character ~D." code))))
          (incf index (1+ extra))
          (incf out)))
      (let ((result (or codes text)))
        (if (= out size) result (subseq result 0 out)))))
  (setf *installed* t))
