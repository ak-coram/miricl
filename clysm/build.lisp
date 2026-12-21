;; Bootstrap sources stay as data until the user starts Clysm in the browser.
(let ((page (asdf:find-system "clysm-page")))
  (dolist (asset (asdf:component-children page))
    (unless (probe-file (asdf:component-pathname asset))
      (error "Missing Clysm page asset ~A." (asdf:component-name asset))))
  (handler-case
      (js:await-invoke (js:require-module "./package.mjs") "build")
    (js:javascript-error (condition)
      (error "Page build failed. ~A"
             (js:from-js (js:property (js:javascript-error-value condition) "message"))))))
