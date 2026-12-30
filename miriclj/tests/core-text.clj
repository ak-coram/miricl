(ns core-text-check
  (:require [clojure.string :as s]
            [clojure.edn :as edn]))

;; Signature help and hover can use the metadata on each public string Var.
(let [public (ns-publics 'clojure.string)
      signatures '{blank? ([s]) capitalize ([s]) ends-with? ([s substr])
                   escape ([s cmap]) includes? ([s substr])
                   index-of ([s value] [s value from-index])
                   join ([coll] [separator coll])
                   last-index-of ([s value] [s value from-index])
                   lower-case ([s]) re-quote-replacement ([replacement])
                   replace ([s match replacement]) replace-first ([s match replacement])
                   reverse ([s]) split ([s re] [s re limit]) split-lines ([s])
                   starts-with? ([s substr]) trim ([s]) trim-newline ([s])
                   triml ([s]) trimr ([s]) upper-case ([s])}]
  (doseq [[name expected] signatures]
    (let [info (meta (get public name))]
      (assert (= expected (:arglists info)))
      (assert (and (string? (:doc info)) (not (s/blank? (:doc info))))))))

;; from-index bounds the first character of the match in both directions.
(assert (= 0 (s/index-of "aaaa" "aa" -1)))
(assert (= 1 (s/index-of "aaaa" "aa" 1)))
(assert (= 2 (s/last-index-of "aaaa" "aa" 9)))
(assert (= 1 (s/last-index-of "aaaa" "aa" 1)))
(assert (nil? (s/last-index-of "a" \a -1)))
(assert (nil? (s/index-of "a" \a 1)))
(assert (nil? (s/index-of "short" "longer")))
(assert (nil? (s/last-index-of "abc" "x")))
(assert (= 0 (s/index-of "" "") (s/last-index-of "" "")))
(assert (= 3 (s/index-of "abc" "" 20) (s/last-index-of "abc" "")))
(assert (= 1 (s/last-index-of "abc" "" 1)))
(let [text "😀a😀a" offset (count "😀")]
  (assert (= offset (s/index-of text \a)))
  (assert (= (inc offset) (s/index-of text "😀" 1)))
  (assert (= (dec (count text)) (s/last-index-of text "a")))
  (assert (= offset (s/last-index-of text "a" (inc offset)))))

(let [s "\u2003\t x \r\u3000"]
  (assert (= "x \r\u3000" (s/triml s)))
  (assert (= "\u2003\t x" (s/trimr s))))
(assert (= "" (s/triml "\t \n") (s/trimr "\t \n") (s/trim-newline "\r\n\n")))
(assert (= "\u00a0" (s/triml "\u00a0") (s/trimr "\u00a0")))
(assert (= "a\r\nb " (s/trim-newline "a\r\nb \n\r\n")))
(assert (= "a\r\n\t" (s/trim-newline "a\r\n\t")))

(assert (= "x-a" (s/replace-first "a-a" \a \x)))
(assert (= "xx-a" (s/replace-first "a-a" \a "xx")))
(assert (= "$1.a" (s/replace-first ".a.a" ".a" "$1")))
(assert (= "+ab" (s/replace-first "ab" "" "+")))
(assert (= "a+b" (s/replace-first "ab" #"(?=b)" "+")))
(let [calls (atom [])
      callback (fn [match] (swap! calls conj match) "$1\\")]
  (assert (= "$1\\-a" (s/replace-first "a-a" #"(a)" callback)))
  (assert (= "$1\\-a" (s/replace-first "a-a" #"a" callback)))
  (assert (= "abc" (s/replace-first "abc" #"z" callback)))
  (assert (= [["a" "a"] "a"] @calls)))

;; Bindings must reach direct calls and restore the original printer.
(assert (= :probe (binding [pr identity] (pr :probe))))
(assert (= ":probe" (with-out-str (pr :probe))))
(assert (= "x" (binding [*print-readably* false] (pr-str "x"))))
(assert (= "[1 2 ...]" (binding [*print-length* 2] (pr-str [1 2 3 4]))))
(assert (= "[] [...]" (binding [*print-length* 0] (pr-str [] [1]))))
(assert (= "[1 # #]" (binding [*print-level* 1] (pr-str [1 [2] [3 [4]]]))))
(assert (= "[[0 ...] ...]" (binding [*print-level* 2 *print-length* 1]
                              (pr-str [[0 1] [2 3]]))))
(let [v (with-meta [1] {:visible true})]
  (assert (= "^{:visible true} [1]" (binding [*print-meta* true] (pr-str v))))
  (assert (= "[1]" (pr-str v) (binding [*print-meta* true] (print-str v)))))
(assert (= "a=0042" (with-out-str (assert (nil? (printf "%s=%04d" "a" 42))))))
(with-in-str "outer"
  (assert (try (with-in-str "inner" (throw (ex-info (read-line) {})))
               false (catch Exception _ true)))
  (assert (= "outer" (read-line))))

;; Loading alternates reading and evaluation. Plain reading returns data
;; from just the first form, including explicit nil and EOF sentinels.
(assert (= 42 (load-string "(defn text-double [x] (+ x x)) (text-double 21)")))
(assert (= '(+ 1 2) (read-string "(+ 1 2) :ignored")))
(assert (identical? #'clojure.core/unquote (resolve 'unquote)))
(assert (identical? #'clojure.core/unquote-splicing (resolve 'unquote-splicing)))
(assert (not (bound? #'unquote)))
(assert (not (bound? #'unquote-splicing)))
(assert (= '(clojure.core/unquote x) (read-string "~x")))
(assert (= '(clojure.core/unquote-splicing more) (read-string "~@more")))
(assert (try (edn/read-string "~x") false (catch Exception _ true)))
(assert (try (read-string "`~@more") false (catch Exception _ true)))
(assert (try (eval (read-string "~1")) false (catch Exception _ true)))
(let [x 1 more [2 3]]
  (assert (= [1 2 3] `[~x ~@more]
             `[(clojure.core/unquote x) (clojure.core/unquote-splicing more)])))
(assert (nil? (read-string {:eof :done} "nil")))
(assert (= :done (read-string {:eof :done} "#_1")))
(assert (try (read-string "") false (catch Exception _ true)))
(assert (try (read-string "#demo/missing 1") false (catch Exception _ true)))
(binding [*data-readers* {'demo/upper s/upper-case}
          *default-data-reader-fn* vector]
  (assert (= "YES" (read-string "#demo/upper \"yes\"")))
  (assert (= "OK" (load-string "#demo/upper \"ok\"")))
  (assert (= ['demo/missing [1 2]] (read-string "#demo/missing [1 2]")))
  (assert (uuid? (read-string "#uuid \"00000000-0000-0000-0000-000000000000\"")))
  ;; EDN uses only its per-reader options and built-in readers.
  (assert (try (edn/read-string "#demo/upper \"yes\"") false (catch Exception _ true)))
  (assert (= "yes" (edn/read-string {:readers {'demo/upper s/lower-case}} "#demo/upper \"YES\"")))
  (assert (= ['demo/tag :ok] (edn/read-string {:default vector} "#demo/tag :ok"))))
(assert (try (read-string "#demo/upper \"x\"") false (catch Exception _ true)))

;; Built-in readers are callable Vars. Dynamic code readers can override
;; the defaults without changing EDN or the public map.
(let [uuid "00000000-0000-0000-0000-000000000000"
      read-uuid (default-data-readers 'uuid)
      read-inst (default-data-readers 'inst)]
  (assert (and (var? read-uuid) (var? read-inst)))
  (assert (= (parse-uuid uuid) (read-uuid uuid)))
  (assert (= 0 (inst-ms (read-inst "1970-01-01T00:00:00Z"))))
  (assert (try (read-uuid "bad") false (catch Exception _ true)))
  (assert (try (read-inst 42) false (catch Exception _ true)))
  (binding [*data-readers* {'uuid identity}]
    (assert (= "bad" (read-string "#uuid \"bad\"")))
    (assert (try (edn/read-string "#uuid \"bad\"") false (catch Exception _ true))))
  (assert (uuid? (read-uuid uuid))))

(assert (= {\space "space" \newline "newline" \return "return" \tab "tab"
            \backspace "backspace" \formfeed "formfeed"} char-name-string))
(assert (= {\newline "\\n" \return "\\r" \tab "\\t" \backspace "\\b"
            \formfeed "\\f" \" "\\\"" \\ "\\\\"} char-escape-string))
(assert (nil? (char-name-string \x)))
(assert (nil? (char-escape-string \space)))

(let [item (tagged-literal 'demo/item [1 "x"])
      text "#demo/item [1 \"x\"]"
      other (edn/read-string {:default tagged-literal} text)]
  (assert (tagged-literal? item))
  (assert (not (reader-conditional? item)))
  (assert (= 'demo/item (:tag item)))
  (assert (= [1 "x"] (:form item)))
  (assert (= :absent (get item :splicing? :absent)))
  (assert (nil? (get (tagged-literal 'demo/item nil) :form :absent)))
  (assert (= text (pr-str item)))
  (assert (= item other (binding [*default-data-reader-fn* tagged-literal] (read-string text))))
  (assert (= (hash item) (hash other)))
  (assert (= :found (get {item :found} other)))
  (assert (not= item (tagged-literal 'demo/other (:form item)))))
(assert (try (tagged-literal :keyword 1) false (catch Exception _ true)))
(assert (try (reader-conditional '(:demo 1) :yes) false (catch Exception _ true)))

(assert (try (read-string "#?(:default 1)") false (catch Exception _ true)))
(assert (try (edn/read-string "#?(:default 1)") false (catch Exception _ true)))
(let [options {:read-cond :allow :features #{:demo}}]
  (assert (= 1 (read-string options "#?(:demo 1 :default 2)")))
  (assert (= 2 (read-string options "#?(:other #demo/missing 1 :default 2)")))
  (assert (= [1 2 3] (read-string options "[1 #?@(:demo [2 3]) #?(:other 4)]")))
  (assert (try (read-string options "#?(:demo)") false (catch Exception _ true)))
  (assert (try (read-string options "#?@(:demo [1])") false (catch Exception _ true))))
(let [calls (atom [])
      source "#?(:demo  #demo/log 1, :default 2)"]
  (binding [*data-readers* {'demo/log (fn [v] (swap! calls conj v) v)}]
    (doseq [invalid ["#?(:demo #demo/log)" "#?(:demo #demo/log [1)" "#?(:demo #demo/log {:key})"]]
      (assert (try (read-string {:read-cond :preserve} invalid) false (catch Exception _ true))))
    (let [preserved (read-string {:read-cond :preserve} source)
          form (list :demo (tagged-literal 'demo/log 1) :default 2)
          rebuilt (reader-conditional form false)]
      (assert (reader-conditional? preserved))
      (assert (not (tagged-literal? preserved)))
      (assert (= form (:form preserved)))
      (assert (false? (:splicing? preserved)))
      (assert (= preserved rebuilt))
      (assert (= (hash preserved) (hash rebuilt)))
      (assert (not= rebuilt (reader-conditional form true)))
      (assert (= "#?(:demo #demo/log 1 :default 2)" (pr-str rebuilt)))
      (assert (= source (pr-str preserved))))
    (assert (= 2 (read-string {:read-cond :allow} source)))
    (assert (empty? @calls))
    (assert (= 1 (read-string {:read-cond :allow :features #{:demo}} source)))
    (assert (= [1] @calls))))
(let [text "[#?@(:demo [1 2])]"
      values (read-string {:read-cond :preserve} text)]
  (assert (= text (pr-str values)))
  (assert (true? (:splicing? (first values))))
  (assert (= text (pr-str [(reader-conditional '(:demo [1 2]) true)])))
  (assert (= values [(reader-conditional '(:demo [1 2]) true)])))
(assert (not (reader-conditional? (read-string ":ok"))))
:text-passed
