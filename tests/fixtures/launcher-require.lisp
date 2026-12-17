(let ((module (js:require-module "./launcher-require.cjs")))
  (assert (js:strict-equal module (js:module "./launcher-require.cjs")))
  (assert (js:strict-equal 42 (js:property module "answer"))))
(write-line "Project directory resolved.")
