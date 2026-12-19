;;;; Retain both native methods at each level. The around method's dynamic
;;;; binding must survive the primary's recursive call and its multiple values.
(in-package #:cl-user)

(defvar *around-level* nil)

(defgeneric around-walk (node remaining token seed))

(defmethod around-walk :around (node remaining token seed)
  (let ((*around-level* remaining))
    (call-next-method)))

(defmethod around-walk ((node cons) remaining token seed)
  (if (zerop remaining)
      (values seed token nil *around-level* node)
      (multiple-value-bind (sum marker gap bottom original)
          (around-walk node (1- remaining) token seed)
        (values (+ sum *around-level*) marker gap bottom original))))

(defun check-around-recursion ()
  (let ((depth 320) (node (list :root)) (token (list :token)))
    (and (equal (multiple-value-list (around-walk node depth token 7))
                (list (+ 7 (truncate (* depth (1+ depth)) 2)) token nil 0 node))
         (null *around-level*))))
