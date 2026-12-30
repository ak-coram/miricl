;;; Project dependency discovery  -*- lexical-binding: t; -*-

;; (js-module "./comment.mjs")
(defvar sample-data '((js-module "./quoted.mjs")))
(defvar sample-vector [(js-module "./literal.mjs")])
(defvar sample-text "(js-module \"./string.mjs\")")

(defun project-answer ()
  (let ((js-module "./binding.mjs"))
    (miriel-target-case
      (:node (js-invoke (js-module "./node.mjs") "answer"))
      (:browser (js-invoke (js-module "./web.mjs") "answer"))
      (:wasi (js-invoke (js-module "./absent.mjs") "answer"))
      (t nil))))
