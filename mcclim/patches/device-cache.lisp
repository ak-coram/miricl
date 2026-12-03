;; Medium clip and transformation changes invalidate derived device values.
;; Canvas drawing normally uses native coordinates, so most sheets have no
;; device value to clear. Retire a generation without walking the sheet tree.
(defvar *device-cache-generation* nil)

(defmacro cached-device-value (sheet slot)
  `(let* ((generation (or *device-cache-generation*
                          (setf *device-cache-generation* (list nil))))
          (entry (slot-value ,sheet ',slot)))
     (if (and (eq (car entry) generation) (cdr entry))
         (cdr entry)
         ;; Install the cell before computing. Geometry invalidation can clear
         ;; the slot during CALL-NEXT-METHOD without a stale write restoring it.
         (let ((cell (cons generation nil)))
           (setf (slot-value ,sheet ',slot) cell)
           (setf (cdr cell) (call-next-method))))))
