;;;; Mark each expected diagnostic with its target and, for rules other
;;;; than type-mismatch, its diagnostic code.
(declaim (special n items foo var))
(+ 1 "bad") ; "bad"
(car 42) ; 42
(char-code 10) ; 10
(aref "abc" #\Q) ; #\Q
(aref "abc" -1) ; -1
(aref "abc" 0)
(digit-char 1 37) ; 37
(+ 1 (make-string 4)) ; (make-string 4)
(char-code (the integer n)) ; (the integer n)
(defun typed (x)
  (declare (type string x))
  (1+ x) ; x
  (let ((x 10)) (1+ x))
  (let* ((x 10) (a (1+ x))) a)
  (symbol-macrolet ((x 42)) (1+ x))
  (loop for x in items sum (1+ x))
  (locally (1+ x))) ; x
(let ((c #\a)) (declare (character c)) (car c)) ; c
(declaim (ftype (function (string &optional (integer 1 4)) character) parse-tag))
(defun parse-tag (s &optional (i 1)) (char s i))
(parse-tag 7) ; 7
(parse-tag "abc" 8) ; 8
(parse-tag "abc" 2)
(+ 1 (parse-tag "abc")) ; (parse-tag "abc")
(flet ((parse-tag (x) x)) (parse-tag 1))
(flet ((decode (x) x))
  (declare (ftype (function (integer) integer) decode))
  (decode "test")) ; "test"
(locally (declare (ftype (function (string &rest integer) t) f))
  (f "x" 2 "y")) ; "y"
(declaim (ftype (function ((or integer string)) t) union-arg))
(union-arg #\C) ; #\C
(union-arg "yes")
(union-arg 4)
(unknown-project-macro (1+ "opaque")) ; unknown-project-macro ; undefined-function
(macrolet ((as-data (form) (list 'quote form))) (as-data (1+ "opaque")))
(let ((x 1))
  (locally (declare (type (satisfies custom-p) x)) (1+ x))
  (locally (declare (type user-type x)) (1+ x)))
(declaim (ftype (function ((satisfies error)) t) custom))
(custom 2)
(1+ (the user-type n))
(1+ (the (values &optional string) foo))
(car nil)
(1+ var)
'(car 2)
