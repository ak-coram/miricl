;; ACL2 raw arithmetic requires a finite result even when the host uses
;; nontrapping IEEE arithmetic. Check the exponent without comparing NaNs.
(defmacro df-signal? (form op)
  (let ((value (gensym)) (mask (gensym)))
    `(let* ((,value ,form)
            (,mask (if (typep ,value 'double-float) #x7ff0000000000000 #x7f800000)))
       (when (= (logand (miricl:float-bits ,value) ,mask) ,mask)
         (error "Nonfinite floating-point result for ~S." ',op))
       ,value)))
