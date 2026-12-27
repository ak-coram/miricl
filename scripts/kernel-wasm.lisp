;;;; Keep the source compiler live, even when the boot image has one.
(progn
  (setq miricl-compiler:*compile-evaluations* nil
        miricl-compiler::*compiler-state* :interpreted)
  (fboundp 'miricl-compiler:emit-native-module))
