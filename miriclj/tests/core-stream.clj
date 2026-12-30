(ns core-stream-check)

;; Stop at a form boundary. Peeking at the delimiter must leave it in
;; the same stream for the next operation, including read-line.
(with-in-str "  ; hi\n, 123,[1\n2]#_x :kw \n nil  "
  (assert (= [123 "; hi\n, 123"] (read+string)))
  (assert (= [[1 2] ",[1\n2]"] (read+string *in*)))
  (assert (= [:kw "#_x :kw"] (read+string *in* true nil)))
  (assert (= [nil "nil"] (read+string {:eof :done} *in*)))
  (assert (= [:done ""] (read+string *in* false :done false))))
(with-in-str "234 rest\nabc\ndef"
  (assert (= 234 (read)))
  (assert (= " rest" (read-line)))
  (assert (= ['abc "abc"] (read+string)))
  (assert (= "" (read-line)))
  (assert (= 'def (read *in*)))
  (assert (= :empty (read *in* false :empty)))
  (assert (nil? (read {:eof nil} *in*)))
  (assert (try (read) false (catch Exception _ true))))
(with-in-str "#?(:demo :ok :default :wrong)[\"a\\nb\" \\space]{}"
  (assert (= :ok (read {:read-cond :allow :features #{:demo}} *in*)))
  (assert (= ["a\nb" \space] (read *in* true nil false)))
  (assert (= {} (read))))
(let [s (apply str (repeat 512 "λ"))]
  (assert (= s (with-in-str (pr-str s) (read)))))
(with-in-str "] 42"
  (assert (try (read) false (catch Exception _ true)))
  (assert (= 42 (read))))
(assert (try (with-in-str "[1" (read *in* false :eof)) false (catch Exception _ true)))
(assert (try (read 123) false (catch Exception _ true)))
(assert (try (load-reader nil) false (catch Exception _ true)))
(assert (= 42 (with-in-str "(ns stream.temp) (def x 41) (inc x)" (load-reader *in*))))
(assert (= 'core-stream-check (ns-name *ns*)))
:stream-passed
