;;;; Byte-addressable storage for the QVM's classical memory on WasmGC.
;;;; QVM supplies the memory layout, alignment, region bounds and bit access.

(defpackage #:quil.octets
  (:use #:cl)
  (:export #:storage #:allocate #:advance #:ref #:register-finalizer))

(in-package #:quil.octets)

(deftype storage () '(vector (unsigned-byte 8)))

(defun allocate (&optional (size 0))
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defun advance (storage offset)
  ;; A displaced array keeps its backing storage alive and shares updates.
  (make-array (- (length storage) offset) :element-type '(unsigned-byte 8)
              :displaced-to storage :displaced-index-offset offset))

(defun register-finalizer (state finalizer)
  ;; Lisp-allocated state has no external resources to reclaim.
  (unless (eq finalizer #'qvm::dummy-finalizer)
    (error "A QVM allocation requires a foreign resource finalizer."))
  state)

(defun word-offset (storage index)
  (unless (and (integerp index) (<= 0 index) (< index (floor (length storage) 8)))
    (error "Word index ~S is outside a ~D-byte allocation." index (length storage)))
  (* 8 index))

(defun ref (storage type index)
  (if (eq type :uint8)
      (aref storage index)
      (let ((offset (word-offset storage index))
            (bits 0))
        (dotimes (i 8)
          (setf (ldb (byte 8 (* i 8)) bits) (aref storage (+ offset i))))
        (ecase type
          (:int64 (if (logbitp 63 bits) (- bits (ash 1 64)) bits))
          (:double (miricl:bits-float bits 0d0))))))

(defun (setf ref) (value storage type index)
  (if (eq type :uint8)
      (setf (aref storage index) value)
      (let ((offset (word-offset storage index))
            (bits (ecase type
                    (:int64 (check-type value (signed-byte 64)) value)
                    (:double (check-type value double-float) (miricl:float-bits value)))))
        (dotimes (i 8)
          (setf (aref storage (+ offset i)) (ldb (byte 8 (* i 8)) bits)))))
  value)
