;; The page runs the source in the compiler-free interpreter. Use ASDF's
;; component order, leaving initialization of the DOM to the browser.
(let* ((system (asdf:find-system "todo"))
       (scripts (loop for component in (asdf:component-children system)
                      when (typep component 'asdf:cl-source-file)
                        collect (uiop:read-file-string (asdf:component-pathname component)))))
  (js:invoke (js:require-module "./package.mjs") "build" (apply #'js:array scripts)))
