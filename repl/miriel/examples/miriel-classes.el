;;; -*- lexical-binding: t; -*-
(require 'eieio)

(defclass parcel ()
  ((weight :initarg :weight :type integer :reader parcel-weight)))

(defclass express-parcel (parcel)
  ((fee :initarg :fee :initform 5)))

(cl-defgeneric postage (item)
  "Calculate the postage for ITEM in credits.")

(cl-defmethod postage ((item parcel))
  (* 2 (parcel-weight item)))

(cl-defmethod postage ((item express-parcel))
  (+ (cl-call-next-method) (oref item fee)))

(mapcar #'postage
        (list (parcel :weight 3)
              (express-parcel :weight 3)
              (express-parcel :weight 3 :fee 9)))
