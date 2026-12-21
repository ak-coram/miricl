;; Run in the application directory, next to its ASDF system.
(destructuring-bind (system &optional option) (uiop:command-line-arguments)
  (unless (and (uiop:string-suffix-p system "-repl")
               (or (null option) (equal option "--download")))
    (error "Usage: miricl --script support/build.lisp APP-repl [--download]"))
  (asdf:load-system system)
  (let* ((files (mapcar #'asdf:component-name
                        (asdf:component-children (asdf:find-system system))))
         (packager (js:require-module "./support/package.mjs")))
    (handler-case
        (js:await-invoke packager "build" (subseq system 0 (- (length system) 5))
                         (apply #'js:array files) (not (null option)))
      (js:javascript-error (condition)
        (error "Cannot package ~A. ~A" system
               (js:from-js (js:property (js:javascript-error-value condition) "message")))))))
