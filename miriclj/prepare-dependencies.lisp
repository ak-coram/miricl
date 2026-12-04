;;;; Run in the matching native compiler before building the frontend.
(in-package :cl-user)

;; Custom FSet collections resolve live comparison and hash functions by name.
;; Compact all definitions and initializers, including those reached by lookup.
(miricl-compiler:shake-file "/dependencies.wasm" "/dependencies-portable.wasm" :strip nil)
(load "/dependencies-portable.wasm")
(miricl-compiler:compile-native-bundle "/dependencies-portable.wasm" "/dependencies-native.wasm")
