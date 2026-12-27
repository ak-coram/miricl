(defvar *mcp-counter* 30)
(format t "~&αβγ λ version=[~A]~%" (or (lisp-implementation-version) ""))
(format t "row.λ one~%rowXλ ignored~%row.λ two~%row.λ three~%")
(values (incf *mcp-counter*) (1+ *mcp-counter*))
