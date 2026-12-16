;; Follow the two macro calls to the incomplete if they produce.
;; A scan should return :enter for a valid pass and :wait otherwise.
(defmacro check-pass [valid?]
  (list 'if valid?))

(defmacro scan [pass]
  (list 'check-pass pass))

(scan true)
