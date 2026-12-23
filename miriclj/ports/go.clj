;; The suspended stack belongs to the green thread. Reuse the same
;; channel operations as blocking callers without an IOC transformation.
(defmacro go [& body]
  `(thread-call (fn [] (binding [*go-thread* (threads/current-thread)] ~@body))))

(defn <! [port]
  (check-go "<!")
  (<!! port))

(defn >! [port val]
  (check-go ">!")
  (>!! port val))

(defn alts! [ports & opts]
  (check-go "alts!")
  (apply alts!! ports opts))
