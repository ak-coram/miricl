;;;; Compile in the launcher's image. The host modules and callbacks only
;;;; exist when a controller or an inspection session loads its library.
(in-package #:cl-user)

(let ((miricl-compiler:*compile-fasl-initializers* t))
  (flet ((build (source target)
           (multiple-value-bind (path warnings failure)
               (compile-file source :output-file target :compact t)
             (declare (ignore warnings))
             (unless (and path (not failure))
               (error "MCP compilation failed for ~A." source)))))
    (build "/mcp/protocol.lisp" "/mcp/protocol.wasm")
    (when (probe-file "/mcp/inspect.lisp")
      (build "/mcp/inspect.lisp" "/mcp/inspect.wasm"))))
