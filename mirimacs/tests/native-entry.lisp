;;;; Check the installed callable itself on a restored VM.
(in-package #:miriel)
(defun test-mirimacs-native (name function)
  (unless (and (functionp function)
               (miricl-compiler::compiler-primitive 26 function)
               (not (miricl-compiler::compiler-primitive 44 function)))
    (error "Expected native Wasm code without retained HIR for ~A" name)))
(in-package #:cl-user)
(values)
