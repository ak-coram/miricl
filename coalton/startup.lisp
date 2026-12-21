;; The browser session owns its printer settings. Lisp inputs can change them.
(cl:progn (cl:setf cl:*print-pretty* cl:t) (cl:values))
