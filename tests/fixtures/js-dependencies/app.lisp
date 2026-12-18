(in-package #:cl-user)

(eval-when (:compile-toplevel)
  (assert (equal js:*default-system* "js-study"))
  (incf *js-compiles*))

(assert (equal js:*default-system* "js-study"))
(assert (js:module "widget/client"))
(assert (js:module "./widget.mjs"))
(incf *js-loads*)
