;; Keep the combined target's JavaScript in one standalone local entry.
(macrolet ((project (components &optional module)
             `(progn
                (asdf:defsystem "target-cache"
                  :components ((:file "provider")
                               ,@(loop for file in components collect (list :file file))))
                (asdf:defsystem "target-cache/app"
                  :class "miricl-asdf:system"
                  :depends-on ("target-cache")
                  :npm-depends-on ,(when module (list module))
                  :components ((:file "application"))))))
  (let ((target (miricl:build-target)))
    (cond ((eq target :node) (project ("node-only") "./node.mjs"))
          ((eq target :browser) (project ("browser-only") "./browser.mjs"))
          ((equal target '(:browser :node)) (project ("browser-only" "node-only") "./pair.mjs"))
          ((eq target :all) (project ("browser-only" "node-only")))
          (t (project ())))))
