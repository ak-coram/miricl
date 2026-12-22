(asdf:defsystem #:cl-permutation
  ;; The upstream group and permutation components used by cl-quil. Later
  ;; optional search algorithms depend on packages outside the browser build.
  :depends-on (#:alexandria #:cl-algebraic-data-type #:closer-mop #:uiop)
  :pathname "cl-permutation/src/"
  :serial t
  :components ((:file "package") (:file "utilities") (:file "permutation")
               (:file "bruhat") (:file "permutation-generation")
               (:file "group") (:file "free-group")
               (:file "straight-line-program") (:file "permutation-group")))
