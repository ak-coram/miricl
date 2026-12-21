;; Publish the benchmark sources, runtime and precompiled library together.
(let* ((project (asdf:find-system "ironclad-page"))
       (files (mapcar #'asdf:component-name (asdf:component-children project))))
  (handler-case
      (js:await-invoke (js:require-module "./package.mjs") "build" (apply #'js:array files))
    (js:javascript-error (condition)
      (error "Page build failed. ~A"
             (js:from-js (js:property (js:javascript-error-value condition) "message"))))))
(format t "Wrote build/site/index.html~%")
