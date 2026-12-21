;; Run with the public miricl launcher from the application directory.
(let ((system (first (uiop:command-line-arguments))))
  (unless (member system '("worksheet" "miricl-repl" "miriclj-repl") :test #'equal)
    (error "Usage: miricl --script build.lisp worksheet|miricl-repl|miriclj-repl"))
  (asdf:load-system system)
  (uiop:symbol-call :worksheet :build system))
