;; Exercise the normal Lisp command against the same live definitions.
(dolist (name '(mcp-adjust miricl-threads:join-thread))
  (let ((function (symbol-function name)))
    (assert (null (disassemble name)))
    (assert (eq function (symbol-function name)))))
(assert (= 42 (mcp-adjust 41)))
