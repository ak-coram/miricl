;;;; Each bundle compiles this source against its own backend interfaces.
;;;; Only the active package is needed at compile time or load time.
(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defimplementation preferred-communication-style () :spawn)
(defimplementation getpid () nil)
(defimplementation find-external-format (coding-system)
  (when (member coding-system '("utf-8-unix" "utf-8" "utf8") :test #'string-equal)
    :utf-8))
