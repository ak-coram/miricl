(js:define-import cl-user::acl2-native-progress ("acl2Build" "progress") (:string :i32) :void)

(defun cl-user::emit-acl2-bundle (eager-load)
  (miricl-compiler:compile-native-bundle "/acl2-output.wasm" "/acl2-output.wasm"
    :load eager-load
    :progress (lambda (file count)
                (cl-user::acl2-native-progress
                 (if file (princ-to-string file) "<opaque unit>") count)))
  (values))
