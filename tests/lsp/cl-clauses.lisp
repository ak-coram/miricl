;;;; Each marked line names the diagnostic and the text it should select.
(loop for i upfrom 0 above 10 collect i) ;; loop-range above
(loop :for i :below 5 :to 10 :collect i) ;; loop-range :to
(loop as i downto 0 do (print i)) ;; loop-range downto
(loop for x in xs when x collect x else count t) ;; loop-result count
(loop for x in xs sum x into total collect x into TOTAL) ;; loop-result collect
(loop always t collecting nil) ;; loop-result collecting
(loop for x across) ;; loop-clause across
(loop for x in xs when x (print x)) ;; loop-clause (print x)
(loop for x in xs collect x into) ;; loop-clause into
(loop for x in xs if x collect x else) ;; loop-clause else
(loop for x in xs when x do (format t "~S")) ;; format-arguments ~S
(cl:format nil "🎵 \"quoted\" ~a ~v,'0d" x 3) ;; format-arguments ~v,'0d
(format nil "~{~A~^, ~} ~D" items) ;; format-arguments ~D
(format nil "~?" control) ;; format-arguments ~?
(format nil "~D ~:*~A ~C" x) ;; format-arguments ~C
(format nil "~:P") ;; format-arguments ~:P
(format nil "~:@(~{~A~]~)" items) ;; format-control ~]
(format nil "~~ ~@[choice") ;; format-control ~@[
(format nil "dangling ~") ;; format-control ~
(format nil "bad ~;") ;; format-control ~;
(format nil "~+A" x) ;; format-control ~+A
(formatter "~[abc~}") ;; format-control ~}

;;;; Legal syntax and uncertain inputs should stay quiet.
(loop (when (finished) (return)))
(loop for collect in names collect collect)
(loop for (key . vals) in entries and i fixnum by 2 below 10 from 0 collect key append vals)
(loop for k being each hash-key of table using (hash-value v) collect (cons k v))
(loop for x in xs if x collect it into yes and count x into n else append nil into yes end never (bad x))
(loop for xs on items by #'cddr do (print xs) (print (cdr xs)))
(loop for x of-type fixnum = 1 then (+ x 2) repeat 4 sum x into n finally (return n))
(loop for x being each custom-path of table do (format t "~D"))
(loop for i from 0 below n when (foo i) if (bar i) collect i else append nil end else collect 0)
(format nil "~3,'~D ~~ ~V,vD ~3% ~& ~T" 1 4 #\0 42)
(format nil "~D entr~:@P ~:*~@(~S~) ~@*~A" 2)
(format nil "~{~S~^, ~} ~:<~W~:>" items args)
(format nil "~@[~D~] ~:[~A~;~*~]" nil t nil)
(format nil "~#[none~;~A~:;~@{~A~^, ~}~]")
(format nil "done~^ ~S")
(format nil "~@? ~S" "plain" 1)
(format nil "~1{~:}" control args)
(format nil "~10<~@(~A~)~;~A~>" a b)
(format nil "~v/name~{with~]tildes/ ~?" 3 x control args)
(format nil "~\A" x)
(format nil "extra arguments are fine" x)
(format nil control)
(formatter "~S~10A ~{~A~}")
'(loop for x in)
(macrolet ((template (x) (list 'quote x))) (template (format t "~A")))
(progn (list '#1=in) (loop for x #1# xs collect x))
