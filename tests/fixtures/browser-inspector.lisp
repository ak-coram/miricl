;;; inspect
(let* ((reads 0)
       (names (js:new (js:global "Array") 1000))
       (value (js:object "names" names (js:call (js:global "Symbol") "badge") 42))
       (parent (list value :untouched)))
  (js:invoke names "fill" "later")
  (setf (js:ref names 0) "<em>first</em>")
  (js:invoke (js:global "Object") "defineProperty" value "email"
             (js:object "get" (js:callback (lambda () (incf reads))) "enumerable" t))
  (assert (null (multiple-value-list (inspect parent))))
  (assert (zerop reads))
  (assert (eq value (first parent)))
  (assert (eq :edited (second parent)))
  :inspection-finished)

;;; accessor
(:get "email")

;;; missing
(:get "missing")

;;; replace
(progn
  (setf (js:ref miricl:*inspected* "names") (js:array "replacement"))
  :replaced)

;;; nested
(inspect (js:to-js "nested inspection"))

;;; edit
(:set :cdr (:edited))

;;; after
(+ 20 22)

;;; bare
obj

;;; pretty
(js:pprint obj)

;;; still-live
(when (js:valuep obj) :still-live)
