(ns core-printers-check)

(assert (false? *print-dup*))
(assert (false? *print-namespace-maps*))
(assert (= "{:p/x 1}" (pr-str {:p/x 1})))
(binding [*print-namespace-maps* true]
  (assert (= "#:p{:x 1 y #:q{:z 2}}" (pr-str '{:p/x 1 p/y {:q/z 2}})))
  (assert (= "#:p{:x a}" (print-str {:p/x "a"})))
  (doseq [m [{} {:p/x 1 :y 2} {:p/x 1 :q/y 2} {:p/x 1 "y" 2}
             {:nil/key true} '{p/nil false} '{p/#foo 1} {:p/:foo 1}]]
    (assert (= (binding [*print-namespace-maps* false] (pr-str m)) (pr-str m))))
  (let [m '{:p/x [1 2] p/y {:q/z 4}}]
    (assert (= m (read-string (pr-str m))))
    (assert (= "#:p{:x [1 ...] ...}" (binding [*print-length* 1] (pr-str m))))))

;; Duplicating literal data retains metadata and escaping even under
;; display-oriented bindings. An opaque value needs an explicit method.
(let [v (with-meta ["ab" [1 2 3] \space] {:source "λ"})]
  (binding [*print-length* 1 *print-level* 1 *print-readably* false *print-dup* true]
    (let [text (pr-str v) copy (read-string text)]
      (assert (= v copy))
      (assert (= (meta v) (meta copy)))
      (assert (= text (print-str v) (with-out-str (print-dup v *out*))))))
  (assert (= "[\"ab\" [1 2 3] \\space]" (pr-str v))))
(assert (try (binding [*print-dup* true] (pr-str [identity])) false (catch Exception _ true)))
(assert (try (binding [*print-dup* true] (pr-str (symbol "two words"))) false (catch Exception _ true)))
(assert (= "42" (pr-str 42)))
(assert (= "plain" (with-out-str (assert (nil? (print-simple "plain" *out*))))))
(assert (try (print-simple "a" 0) false (catch Exception _ true)))
(assert (try (print-method :x 0) false (catch Exception _ true)))

(defmethod print-method ::box [x writer]
  (print-simple "<" writer)
  (print-method (:text x) writer)
  (print-simple ">" writer))

(defrecord Label [text])
(defmethod print-method Label [x writer] (print-simple (:text x) writer))
(defmethod print-dup Label [x writer] (print-dup [:label (:text x)] writer))
(try
  (let [box (with-meta {:text "λ"} {:type ::box})
        label (->Label "tagged")]
    (assert (= "<\"λ\">" (pr-str box) (with-out-str (print-method box *out*))))
    (assert (= "[<λ> tagged]" (print-str [box label])))
    (assert (= "[<\"λ\"> tagged]\n" (prn-str [box label])))
    (assert (= "[<\"λ\"> #]" (binding [*print-level* 1] (pr-str [box [:deeper]]))))
    (assert (= "[:label \"tagged\"]" (with-out-str (print-dup label *out*))))
    (assert (= "[[:label \"tagged\"]]" (binding [*print-dup* true] (pr-str [label]))))
    (assert (= (meta box) (meta (read-string (binding [*print-dup* true] (pr-str box))))))
    ;; Write through the argument even when *out* is a different stream.
    (assert (= "<\"λ\">" (with-out-str
                           (let [target *out*]
                             (assert (= "" (with-out-str (print-method box target)))))))))
  (finally
    (remove-method print-method ::box)
    (remove-method print-method Label)
    (remove-method print-dup Label)))
(assert (= "{:text \"λ\"}" (pr-str (with-meta {:text "λ"} {:type ::box}))))
:printers-passed
