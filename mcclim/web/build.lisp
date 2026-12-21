;; The image already contains the application. Publish the ASDF static files
;; together so the browser uses the same version of every asset.
(let* ((project (asdf:find-system "mcclim-page"))
       (files (mapcar #'asdf:component-name (asdf:component-children project))))
  (handler-case
      (js:await-invoke (js:require-module "./support/version-assets.mjs")
                       "stageAssets" "." "build/site" (apply #'js:array files))
    (js:javascript-error (condition)
      (error "Page build failed. ~A"
             (js:from-js (js:property (js:javascript-error-value condition) "message"))))))
(format t "Wrote build/site/index.html~%")
