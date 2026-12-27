(unless (eq miricl-compiler::*compiler-state* :ready)
  (error "Native queue requires a precompiled compiler image."))
(values)
