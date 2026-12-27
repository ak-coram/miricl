;; The revision is NIL for development images. Never infer it from the checkout.
(cl:progn
  (cl:when (cl:lisp-implementation-version)
    (cl:write-string (cl:lisp-implementation-version)))
  (cl:values))
