;;; miriel JavaScript interoperation  -*- lexical-binding: t; -*-

(defmacro js-invoke (receiver key &rest args)
  "Call RECEIVER's method KEY.  Evaluate the property before its arguments."
  (let ((target (make-symbol "receiver")))
    `(let ((,target ,receiver))
       (js-call-with-this (js-get ,target ,key) ,target ,@args))))

(provide 'miriel-js)
