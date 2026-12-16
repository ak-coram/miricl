;; Compile a shipping calculator without running it.
;; Which parameter is unused? Which name has no definition?
(let ((miricl-debugger:*compiler-notes* t))
  (multiple-value-bind (calculator warnings failure)
      (compile nil '(lambda (weight rate) (* wieght rate)))
    (list (functionp calculator) warnings failure)))
