;;;; Check what the restored image actually runs, before it sees a program.
(in-package #:cl-user)
(assert (not miricl-compiler:*compile-fasl-initializers*))
(flet ((native (function)
         (unless (plusp (or (miricl-compiler::compiler-primitive 26 function) 0))
           (error "Expected a native Wasm entry for ~S." function))))
  (map nil #'native
       (list #'quil::handle-request #'quil:execute #'cl-quil:parse-quil
             #'cl-quil:compiler-hook #'cl-quil::compute-applicable-compilers
             #'cl-quil::compute-applicable-reducers #'qvm:run-program))
  (native (miricl-mop:method-function
           (find-method #'qvm:run nil (list (find-class 'qvm::classical-memory-mixin))))))
(values)
