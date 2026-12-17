(in-package #:cl-user)

(eval-when (:compile-toplevel)
  (incf *js-compiles*))

(assert (js:module "widget/client"))
(assert (js:module "./widget.mjs"))
(incf *js-loads*)
