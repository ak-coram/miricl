;; Leave the first namespace's path only on its Var. The second has
;; only the ns form recorded by nREPL. Neither path names the input
;; evaluated here, so using live Vars alone would give different results.
(let ((miriclj::*current-namespace* "user"))
  (flet ((source (file)
           (with-open-file (stream file) (miriclj::input-contents stream))))
    (miriclj:eval-source (source "/loaded.clj") :file "/provider.clj")
    (miriclj:eval-source (source "/recorded.clj") :file "/recorded.cljc"
      :consume (lambda (form eval)
                 (prog1 (funcall eval) (miriclj.editor:record-namespace-source form))))
    (miriclj:eval-source (source "/unreadable.clj") :file "/missing.clj")))
(values)
