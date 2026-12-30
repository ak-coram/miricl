(in-package :miriclj)

(defun test-interrupt-submission (&optional terminal)
  ;; The host session supplies an ABORT restart. The line-oriented prompt
  ;; has its own declining handler and returns a report before reading on.
  (miricl-threads:interrupt-thread (miricl-threads:current-thread)
    (lambda ()
      (if terminal (raise-clj :interrupted "Test interrupt delivered")
          (invoke-restart 'abort))))
  (miricl-threads:thread-yield)
  (error "Submission did not unwind"))

(install-var "miriclj.test" "interrupt" #'test-interrupt-submission)

(defun check-language-diagnostics (mode)
  (let* ((file "hook.clj")
         (text (format nil "; λ😀~C~C42~%  [1] '#?(:miriclj x :default y)" #\Return #\Newline))
         (reader (make-source-reader text file)))
    (dolist (spelling '("42" "[1]" "'#?(:miriclj x :default y)"))
      (let ((range (form-range (read-form reader))))
        (assert (and (equal (getf range :source) file)
                     (equal (subseq text (getf range :start) (getf range :end)) spelling)))))
    (labels ((evaluate (source) (eval-source source :file file :mode mode))
             (capture (source)
               (let ((seen nil) (event nil))
                 (handler-case
                     (handler-bind
                         ((clj-error (lambda (c)
                                       (setf seen c event (miricl-debugger:condition-diagnostic c)))))
                       (evaluate source) (error "Expected a Clojure error for ~A" source))
                   (clj-error (condition) (assert (eq condition seen))))
                 (assert (and event (eq :clojure (getf event :language))))
                 event)))
      (let* ((calls 0)
             (*expand-hook*
               (lambda (form locals)
                 (declare (ignore locals))
                 (cond
                   ((equal (operator-name form) "observe-hook")
                    (incf calls)
                    (macro-call form "if" (second (form-value form))))
                   ((equal (operator-name form) "signal-hook")
                    (incf calls) (raise-clj :argument "Rejected by the hook"))
                   ((equal (operator-name form) "key-hook")
                    (derived-form form :keyword "price"))
                   ((equal (operator-name form) "past-end-hook")
                    (incf calls) (incf (form-end form)) form)
                   ((equal (operator-name form) "cycle-hook")
                    (incf calls)
                    (let ((cycle (derived-form form :list nil)))
                      (setf (form-value cycle) (list cycle)) cycle))
                   ((equal (operator-name form) "mutate-hook")
                    (incf calls)
                    (setf (form-value form) (list form))
                    form)
                   (t form)))))
        (assert (= 42 (evaluate "(let [observe-hook inc] (observe-hook 41))")))
        (assert (zerop calls))
        (let* ((event (capture "(observe-hook 42)")) (step (car (last (getf event :expansion)))))
          (assert (and (eq (getf event :phase) :compile-syntax-check)
                       (eq (getf step :kind) :hook) (equal (getf step :output) "(if 42)"))))
        (let ((step (first (getf (capture "(signal-hook)") :expansion))))
          (assert (and (eq (getf step :kind) :hook) (eq (getf step :status) :failed))))
        (assert (eq :macro-result (getf (capture "(cycle-hook)") :kind)))
        (assert (eq :macro-result (getf (capture "(mutate-hook)") :kind)))
        (assert (eq :macro-result (getf (capture "(past-end-hook)") :kind)))
        (assert (= 5 calls))
        (assert (= 42 (evaluate "((key-hook) {:price 42} 0)")))
        (assert (= 42 (evaluate "(inc 41)"))))
      (let ((miricl-debugger:*diagnostic-values* nil)
            (miricl-debugger:*diagnostic-excerpts* nil))
        (let ((event (capture "(let [a 1] misspelled)")))
          (assert (not (getf (getf event :primary) :excerpt)))
          (assert (not (getf (first (getf event :expansion)) :input)))))
      (let ((events nil))
        (let ((miricl-debugger:*diagnostic-observer* (lambda (record condition)
                                                       (declare (ignore condition)) (push record events))))
          (assert (= 42 (evaluate "(try (throw (ex-info \"caught\" {})) (catch Exception e 42))"))))
        (assert (null events))))))

(defun check-disassembly (mode)
  (flet ((evaluate (source) (eval-source source :mode mode :file "disassembly-check"))
         (listing (worker)
           (string-trim '(#\Newline #\Return)
                        (with-output-to-string (*standard-output*) (cl:disassemble worker)))))
    (let* ((var (evaluate "(def ^{:dynamic true :miriclj/native-disassembly true} *inspect-fn*
                             (let [v 41] (fn ([x] v) ([x & xs] xs))))"))
           (function (var-value var))
           (fixed (listing (cdr (assoc 1 (clj-function-fixed function)))))
           (variadic (listing (clj-function-variadic function)))
           (all (evaluate "(with-out-str (disassemble #'*inspect-fn*))"))
           (one (evaluate "(with-out-str (clojure.core/disassemble *inspect-fn* 1))"))
           (many (evaluate "(with-out-str (disassemble #'*inspect-fn* 8))")))
      (assert (null (evaluate "(resolve 'miriclj.repl/disassemble)")))
      (assert (and (plusp (length fixed)) (plusp (length variadic)) (not (equal fixed variadic))))
      (assert (and (search fixed all) (search variadic all)))
      (assert (and (search fixed one) (not (search variadic one))))
      (assert (and (search variadic many) (not (search fixed many))))
      (when (eq mode :native)
        (assert (search "Wasm instructions" one))
        (assert (search "Wasm instructions" many)))
      (let ((builtin (listing (evaluate "newline"))))
        (assert (and (plusp (length builtin))
                     (search builtin (evaluate "(with-out-str (disassemble #'newline))")))))
      (assert (eq t (evaluate "(binding [*inspect-fn* (fn [] 0)]
                                (let [result (atom :pending)
                                      text (with-out-str
                                             (reset! result (disassemble #'*inspect-fn* 0)))]
                                  (and (nil? @result) (pos? (count text)))))")))
      (dolist (source '("(disassemble *inspect-fn* 0)"
                        "(disassemble *inspect-fn* -1)"
                        "(disassemble *inspect-fn* nil)"
                        "(disassemble :k)"
                        "(disassemble newline 0)"
                        "(disassemble)"
                        "(disassemble *inspect-fn* 1 2)"))
        (assert (handler-case (progn (evaluate source) nil) (clj-error () t))))
      (assert (= 41 (evaluate "(*inspect-fn* 1)"))))))

(defun check-language (mode)
  (labels ((evaluate (source) (eval-source source :mode mode :file "language-check"))
           (check (source expected)
             (let ((actual (pr-value (evaluate source))))
               (unless (string= actual expected)
                 (error "~A ~A expected ~S, got ~S" mode source expected actual))))
           (reject (source)
             (unless (handler-case (progn (evaluate source) nil) (error () t))
               (error "~A accepted ~A" mode source))
             (check "(inc 2)" "3")))
    (check-disassembly mode)
    (check-language-diagnostics mode)
    (let ((revision (lisp-implementation-version)))
      (check "(let [v clojure.core/*clojure-version*]
                [(:major v) (:minor v) (:incremental v) (:qualifier v :missing)])"
             (format nil "[0 0 0 ~A]" (pr-value revision)))
      (check "(binding [*clojure-version* {:major 2 :minor 3 :qualifier \"\"}] (clojure-version))"
             "\"2.3\"")
      (check "(binding [*clojure-version* {:major 2 :minor 3 :incremental 0 :qualifier \"RC\" :interim true}]
                (clojure-version))"
             "\"2.3.0-RC-SNAPSHOT\"")
      (check "(clojure-version)" (pr-value (format nil "0.0.0~@[-~A~]" revision))))
    (check "(if false 1 (if nil 2 (if [] 3 4)))" "3")
    (check "(let [a 2 f (fn [x] (+ a x)) a 10] (f 3))" "5")
    (check "((fn [x x] (if (zero? x) x (recur 42 (dec x)))) 10 2)" "0")
    (check "(let [forms '[k :k {x k :as m :pkg/syms [s] :or {x (:fallback m)}} {:fallback 9 'pkg/s 4}
                           [head & tail :as all] [1 2 3]]]
              (eval (list 'let* (destructure forms) '[x s head tail all])))"
           "[9 4 1 (2 3) [1 2 3]]")
    (check "((fn [{x k :or {x 42}} k [k]] [x k]) {:key nil} :key [7])" "[nil 7]")
    (check "(= {:a 3 :b 4} ((fn [& {:as opts}] opts) :a 1 :a 2 {:a 3 :b 4}))" "true")
    (check "(let [f (fn [& {:keys [a] :or {a :missing} :as opts}] [a (:b opts)])]
              [(f :a false :b 1 :a nil) (apply f (list :b 2))])"
           "[[nil 1] [:missing 2]]")
    ;; SEQ? can replace the converter before destructuring reads it.
    ;; Defaults run even when the map contains the requested key.
    (check "(let [calls (atom 0)
                  f (fn [& {:keys [a] :or {a (swap! calls inc)}}] a)
                  convert #'clojure.core/seq-to-map-for-destructuring]
              [(f)
               (with-redefs [clojure.core/seq? (fn [xs]
                              (alter-var-root convert (fn [_] (fn [ys] {:a (identical? xs ys)})))
                              :yes)
                             clojure.core/seq-to-map-for-destructuring (constantly {:a :stale})]
                 (f :a :original))
               (f :a nil) @calls])"
           "[1 true nil 3]")
    (reject "((fn [& {:as opts}] opts) :a 1 :bad)")
    ;; A loop can retain a variadic worker. Changing the selected
    ;; function in an operand affects the next call, including its
    ;; required prefix. A fixed tie still wins on the first iteration.
    (evaluate "(defn ^:dynamic *emit-rest* [x & xs] [:old x xs])
               (defn drive-rest [arg]
                 (loop [i 0 out []]
                   (if (= i 3) out
                     (recur (inc i) (conj out (*emit-rest* i (arg i) false))))))")
    (check "(binding [*emit-rest* *emit-rest*]
              (drive-rest (fn [i]
                            (when (= i 1) (var-set #'*emit-rest* (fn [x y & xs] [:new x y xs])))
                            nil)))"
           "[[:old 0 (nil false)] [:old 1 (nil false)] [:new 2 nil (false)]]")
    (check "(binding [*emit-rest* (fn ([x y z] x) ([x y z & xs] xs))]
              (drive-rest identity))" "[0 1 2]")
    (check "(do (defmacro top-level-value [] 17) (top-level-value))" "17")
    (evaluate "(defn f [x] (inc x)) (def old f) (defn caller [] (f 2))")
    (check "(caller)" "3")
    (evaluate "(def linked-caller
                 (binding [*compiler-options* {:direct-linking true}]
                   (eval '(fn [] (f 2)))))")
    (evaluate "(defn f [x] x)")
    (check "[(caller) (old 2) (linked-caller)
             (binding [*compiler-options* {:direct-linking true}] (eval '(f 2)))]"
           "[2 3 3 2]")
    (evaluate "(defn ^:dynamic *adjust* [x] (inc x))
               (defn ^:redef adjust [x] (inc x))
               (def call-adjust
                 (binding [*compiler-options* {:direct-linking true}]
                   (eval '(fn [x] [(*adjust* x) (adjust x)]))))")
    (check "(binding [*adjust* dec]
              (with-redefs [adjust vector] (call-adjust 4)))" "[3 [4]]")
    (let ((*current-namespace* *current-namespace*))
      (evaluate "(ns linking.prices)
                 (defn fee [x] (+ x 2))
                 (defn ^:dynamic *rate* [x] x)
                 (defn ^:redef adjust [x] x)")
      (evaluate "(ns clojure.core)
                 (defmacro linking-inc [x] `(inc ~x))
                 (defn linking-price [x] [(linking.prices/fee x) (inc x)])
                 (def linking-live-fee (binding [*compiler-options* {:direct-linking false}]
                                         (eval '(fn [x] (linking.prices/fee x)))))")
      (evaluate "(ns linking.prices)
                 (defn macro-increment [x] (clojure.core/linking-inc x))")
      (check "(with-redefs [fee vector clojure.core/inc vector]
                [(clojure.core/linking-price 4) (clojure.core/linking-live-fee 4) (macro-increment 4)])"
             "[[6 5] [4] 5]")
      (evaluate "(ns ^:miriclj/direct-linking linking.on (:require [linking.prices :as p]))
                 (defn price [x] [(p/fee x) (inc x) (p/*rate* x) (p/adjust x)])
                 (def live-price (binding [*compiler-options* {:direct-linking false}]
                                   (eval '(fn [x] [(p/fee x) (inc x)]))))")
      (evaluate "(ns linking.off {:miriclj/direct-linking false} (:require [linking.prices :as p]))
                 (defn price [x] [(p/fee x) (inc x)])
                 (def linked-price (binding [*compiler-options* {:direct-linking true}]
                                     (eval '(fn [x] [(p/fee x) (inc x)]))))")
      (evaluate "(ns linking.on)
                 (defn later-price [x] (p/fee x))
                 (defn recursive-price [_] :old)
                 (defn recursive-price [n]
                   (if (zero? n) 17 (recursive-price (dec n))))")
      (check "(binding [p/*rate* vector]
                (with-redefs [p/fee vector p/adjust dec clojure.core/inc vector]
                  [(price 4) (live-price 4) (linking.off/price 4) (linking.off/linked-price 4)
                   (later-price 4) (recursive-price 2)]))"
             "[[6 5 [4] 3] [[4] 5] [[4] 5] [6 5] 6 17]")
      ;; Linked edits and captured callbacks keep their entry. An explicit
      ;; Var reads its replacement even when passed to a reduction.
      (check "(defn append-one [x] (conj [] x))
              (let [held conj]
                (with-redefs [clojure.core/conj (fn [_ x] [:other x])]
                  [(append-one nil) (reduce held [] [false]) (reduce #'clojure.core/conj [] [1])]))"
             "[[nil] [false] [:other 1]]")
      (reject "(ns ^{:miriclj/direct-linking :invalid} linking.invalid)"))
    (check "(let [xs [false nil] m (apply assoc [nil 0 false 1 nil]) s #{0 1} ks [0 1]]
              (and (= xs (persistent! (reduce conj! (transient []) xs)))
                   (= m (reduce-kv assoc {} xs) (persistent! (reduce-kv assoc! (transient {}) xs)))
                   (= {} (reduce dissoc m ks) (persistent! (reduce dissoc! (transient m) ks)))
                   (= #{} (reduce disj s ks) (persistent! (reduce disj! (transient s) ks)))))"
           "true")
    (check "(def current-op inc)
            (current-op (do (def current-op dec) 4))" "5")
    (check "(def current-op inc)
            (#'current-op (do (def current-op dec) 4))" "3")
    ;; Resolve the operator before its arguments. The next invocation
    ;; observes the new root, including for transient update workers.
    (check "(with-redefs [clojure.core/assoc assoc clojure.core/assoc! vector
                          clojure.core/conj! vector clojure.core/dissoc! vector
                          clojure.core/disj! vector]
              [(assoc (do (alter-var-root #'clojure.core/assoc (constantly vector)) {}) :k 17)
               (assoc {} :k 17) (assoc! 1 2 3) (conj! 1 2) (dissoc! 1 2) (disj! 1 2)])"
           "[{:k 17} [{} :k 17] [1 2 3] [1 2] [1 2] [1 2]]")
    ;; Two closures from the same definition. The first recursive call
    ;; keeps its operator across the change. The second sees the new one.
    (check "(defn publish-step [tag]
              (defn ^{:dynamic true :miriclj/debug false} *step* [change]
                (if change [(*step* (do (change) nil)) (*step* nil)] tag))
              *step*)
            (let [a (publish-step :a) b (publish-step :b) calls (atom 0)
                  switch (fn [f] (fn [] (swap! calls inc) (var-set #'*step* f)))]
              [(binding [*step* a] (a (switch b)))
               (binding [*step* b] (a (switch a))) @calls])"
           "[[:a :b] [:b :a] 2]")
    ;; The variadic arity calls the fixed arity with the same prefix.
    (check "^{:miriclj/debug false}
            (let [make (fn [tag]
                         (fn step
                           ([n & xs] (if xs [(step n) (vec xs)] :rest))
                           ([n] (if (zero? n) step (step (dec n) false tag)))))
                  a (make :a) b (make :b) [sa xa] (a 1) [sb xb] (b 1)]
              [(identical? a sa) xa (identical? b sb) xb])"
           "[true [false :a] true [false :b]]")
    (check "^{:miriclj/debug false}
            (let [f (fn ([x] x) ([x y] [x y]) ([x y z] [x y z]))
                  call (fn ([x] (f x)) ([x y] (f x y)) ([x y z] (f x y z)))]
              [(call nil) (call false 2) (call 1 2 3)])"
           "[nil [false 2] [1 2 3]]")
    ;; Reuse the same operator twice, then change its root during the
    ;; operand. The next call sees another capture, then a map, then the original.
    (check "(let [capture (fn [tag] (fn [x] [tag x]))
                  a (capture :a) roots [a (capture :b) {4 :map} a a] calls (atom 0)]
              (def current-op a)
              (loop [i 0 out []]
                (if (= i 5) out
                  (let [v (current-op (do (def current-op (roots i)) (swap! calls inc)))]
                    (recur (inc i) (conj out v))))))"
           "[[:a 1] [:a 2] [:b 3] :map [:a 5]]")
    ;; Start with a core function that has a positional entry. Replacing
    ;; its Var inside an argument affects only the next invocation.
    (check "(def current-op first)
            (let [roots [first (fn [_] :other) {[3] :map} first first]]
              (loop [i 0 out []]
                (if (= i 5) out
                  (let [v (current-op (do (def current-op (roots i)) [i]))]
                    (recur (inc i) (conj out v))))))"
           "[0 1 :other :map 4]")
    (dolist (source '("(loop [] (first))" "(loop [] (assoc {} :key))"
                      "(loop [] (assoc {} :a 1 :b))" "(loop [] (conj! (transient []) 1 2))"
                      "(reduce deref (volatile! :before) [0])"
                      "(apply = [])" "(apply bit-xor [7])" "(apply range [0 1 1 1])"
                      "(:price)" "(:price {} :default :extra)"))
      (assert (handler-case (progn (evaluate source) nil)
                (clj-error (c) (eq :arity (clj-error-category c))))))
    (check "[(apply = [nil]) (apply bit-xor 7 [3]) (vec (apply range [0 5 2]))
             (apply conj []) (apply conj [nil])]"
           "[true 4 [0 2 4] [] nil]")
    (check "(with-redefs [clojure.core/get (fn [& _] :wrong)]
              (let [events (atom [])
                    hit (:price (do (swap! events conj :target) {:price false})
                                (do (swap! events conj :default) :missing))]
                [hit @events (:price {} :missing) (:price nil) (:price {:price nil} :missing)]))"
           "[false [:target :default] :missing nil nil]")
    ;; An ordinary read compiled before a Var becomes dynamic keeps reading
    ;; its root. Newly compiled code and deref observe the active binding.
    (check "(def raw 1)
            (defn fetch-raw [] raw)
            (defn ^{:miriclj/debug false} loop-raw []
              (loop [again true x nil] (if again (recur false raw) x)))
            (def ^:dynamic raw 2)
            (binding [raw 3] [(fetch-raw) (loop-raw) raw @#'raw])" "[2 2 3 3]")
    ;; Repeated linked reads can share a location. Each read must
    ;; observe changes made between uses and across the backedge.
    (check "(def slot :initial)
            (defn ^{:miriclj/debug false} read-twice [change]
              (loop [prior nil]
                (let [row [slot (change prior) slot]]
                  (if prior [prior row] (recur row)))))
            (read-twice (fn [prior] (alter-var-root #'slot (constantly (when prior false)))))"
           "[[:initial nil nil] [nil false false]]")
    (let ((*current-namespace* (symbol-name (gensym "rejected."))))
      (reject "(if false (do (def pending 1) missing-name) nil)")
      (check "(resolve 'pending)" "nil"))
    (let* ((make-reader (evaluate "^{:miriclj/debug false}
                                  (let [_ (def location-probe 12)]
                                    (fn [x] (fn [read] (if read location-probe x))))"))
           (pending (invoke-value-1 make-reader 7))
           (original (evaluate "#'location-probe"))
           (locate (evaluate "(fn [] #'location-probe)"))
           (fetch (evaluate "(fn [] location-probe)"))
           (read-loop (evaluate "^{:miriclj/debug false}
                                 (fn [] (loop [again true x nil]
                                          (if again (recur false location-probe) x)))")))
      (assert (eq original (invoke-value locate)))
      (let ((*vars* (make-hash-table :test (hash-table-test *vars*))))
        (assert (handler-case (progn (invoke-value read-loop) nil)
                  (clj-error (err) (eq :resolution (clj-error-category err)))))
        (let ((replacement (install-qualified-var (clj-var-qualified-name original) 34)))
          (assert (eq replacement (invoke-value locate)))
          (assert (= 34 (invoke-value fetch) (invoke-value read-loop)))
          (let ((*var-bindings* (acons replacement nil *var-bindings*)))
            (assert (null (invoke-value fetch)))
            (assert (null (invoke-value read-loop))))))
      (assert (= 12 (invoke-value fetch) (invoke-value read-loop) (invoke-value-1 pending t)))
      ;; Removing and re-interning in the same registry affects pending
      ;; reads. Previously linked code keeps the original Var.
      (let* ((name (clj-var-qualified-name original)) (key (gethash name *vars*)))
        (unwind-protect
            (progn
              (remhash key *vars*)
              (remhash name *vars*)
              (let ((late (invoke-value-1 make-reader 8)))
                (assert (null (find-var name)))
                (assert (= 8 (invoke-value-1 late nil)))
                (assert (handler-case (progn (invoke-value-1 pending t) nil)
                          (clj-error (e) (eq :resolution (clj-error-category e)))))
                (install-qualified-var name 56)
                (assert (= 12 (invoke-value read-loop)))
                (assert (= 56 (invoke-value-1 pending t) (invoke-value-1 late t)))))
          (setf (gethash name *vars*) key (gethash key *vars*) original))))
    (check "(let [f (fn ([x] :fixed) ([x & xs] [x (first xs)]))]
              [(f 9) (apply f [9]) (apply f 9 (range)) (apply f (range))])"
           "[:fixed :fixed [9 0] [0 1]]")
    (check "(let [s (with-meta (list nil :tail) {:tag :saved})
                  f (fn ([a b] :fixed) ([a b & xs] xs))]
              [(apply f :a (list nil)) (identical? s (apply f :a :b s))
               (vec (apply f :a s)) (vec (apply f :a :b :extra s)) (vec s)])"
           "[:fixed true [:tail] [:extra nil :tail] [nil :tail]]")
    (reject "(apply (fn [x] x) (list nil false))")
    (check "(let [s (list :head nil false)]
              [(nth s 1 :missing) (nth s 2) (nth s -1 :missing)
               (nth s 2147483647 :missing) (nth (conj s :front) 1)
               (try (nth s 3) (catch IndexOutOfBoundsException e :bounds))])"
           "[nil false :missing :missing :head :bounds]")
    (check "(let [a (object-array [0 1 2 3 4])
                  v (subvec (subvec (vec a) 1 5) 1 3)
                  before (nth v 0)
                  x (nth v 0 (do (aset a 2 nil) 79))
                  y (get v 0 (do (aset a 2 false) 81))
                  [p q r] v]
              [before x y p q r (count v) (get v 2 :miss)])"
           "[2 nil false false 3 nil 2 :miss]")
    (check "(let [v [nil false 63] held nth]
              [(get v 1.0 :miss) (nth v 1.0) (get v 4294967298 :miss) (v 4294967298N)
               (contains? v 0) (= [4294967296 nil] (find v 4294967296))
               (held v 0 :miss) (apply held [v 3 :miss])
               (try (nth v 4294967298 :miss) (catch ArithmeticException e :overflow))])"
           "[:miss false 63 63 true true nil :miss :overflow]")
    (check "(let [box (atom nil) seen (atom nil)
                  f (fn ([k ref old value] (reset! seen [k (identical? ref box) old value]))
                        ([a b c d & more] more))]
              (add-watch box :changed f)
              (reset! box false)
              [@seen (f :direct box false 7) (vec (f 1 2 3 4 5 nil false 8))])"
           "[[:changed true nil false] [:direct true false 7] [5 nil false 8]]")
    (check "(apply (fn [& [x & xs]] [x (first xs)]) (range))" "[0 1]")
    (check "(apply (fn [& xs] (first xs)) 7 (lazy-seq (throw (ex-info \"late\" {}))))" "7")
    (check "(apply (fn [x & xs] (nil? xs)) [1])" "true")
    (reject "(apply (fn [x] x) (range))")
    (evaluate "(defn applied [x] x) (def held-applied #'applied) (defn applied [& xs] (first xs))")
    (check "(apply held-applied (range))" "0")
    (check "(let [r (range -9223372036854775808 9223372036854775807 9223372036854775807)
                  tail (next (with-meta r {}))]
              [(count r) (identical? tail (next r)) (vec tail)])"
           "[3 true [-1 9223372036854775806]]")
    (check "(let [r (range 2147483648) tail (next r)]
              [(counted? r) (when (counted? tail) (count tail)) (first tail)])"
           "[false 2147483647 1]")
    (evaluate "(def ^:dynamic *live* :root) (def ^:dynamic *op* inc)
               (def watched-live (fn [] *live*))
               (def held-op #'*op*)")
    ;; APPLY with three leading arguments selects the Var before pulling
    ;; the lazy tail. With four, SPREAD pulls it before selection.
    (check "(let [old (fn [a b c d & xs] [:old d xs])
                  changed (fn [a b c d & xs] [:new d xs])
                  tail (fn [] (lazy-seq (var-set held-op changed) (list false nil)))]
              (= [[[:old false [nil]] true] [[:new 4 [false nil]] true]]
                 [(binding [*op* old] [(apply held-op 1 2 3 (tail)) (identical? changed *op*)])
                  (binding [*op* old] [(apply held-op 1 2 3 4 (tail)) (identical? changed *op*)])]))"
           "true")
    ;; The forward reference must see the initialized sibling. The held
    ;; Var observes the operand's change and the saved function stays put.
    (check "^{:miriclj/debug false}
            (binding [*op* inc]
              (let [held #'*op* saved *op*]
                (letfn [(call [x] [(held (change x)) (saved x) (let [saved vector] (saved x))])
                        (change [x] (var-set #'*op* dec) x)]
                  (call 4))))"
           "[3 5 [4]]")
    (check "(let [saved (binding [*live* :saved] (bound-fn [] (watched-live)))]
              (binding [*live* nil *op* dec]
                [(watched-live) (held-op 4) (apply held-op [4]) (@held-op 4)
                 (saved) (set! *live* :changed) (var-get #'*live*)
                 (get (get-thread-bindings) #'*live*)]))"
           "[nil 3 3 3 :saved :changed :changed :changed]")
    (check "(binding [*live* :bound]
              (with-redefs [*live* :temporary]
                [(watched-live) (alter-var-root #'*live* identity)]))" "[:bound :temporary]")
    (check "(try (binding [*live* :inside] (throw (ex-info \"unwind\" {})))
              (catch Exception e *live*))" ":root")
    (check "(let [events (atom []) problem (ex-info \"price\" {})]
              [(try
                 (+ 1 (try (try (throw problem) (finally (swap! events conj :inner)))
                           (restart :price/use [v] (swap! events conj :restart) v)))
                 (handle ArithmeticException e (throw e))
                 (handle ExceptionInfo e (swap! events conj (identical? problem e)))
                 (handle Exception e (invoke-restart :price/use 41))
                 (catch Exception e :caught)
                 (finally (swap! events conj :outer)))
               @events])" "[42 [true :inner :restart :outer]]")
    (check "(let [events (atom [])]
              (try (try (throw (ex-info \"fall through\" {}))
                        (finally (swap! events conj :cleanup)))
                   (handle :default e (swap! events conj :live))
                   (catch ExceptionInfo e (swap! events conj :caught))
                   (handle :default e (swap! events conj :late)))
              @events)" "[:live :cleanup :caught]")
    (check "(let [handler (fn [e] (clojure.core/invoke-restart :use-value 20 21))]
              (clojure.core/handler-bind [ExceptionInfo handler]
                (restart-case (+ 1 (clojure.core/restart-case (throw (ex-info \"inner\" {}))
                                     (:use-value [x & xs] (+ x (first xs)))))
                  (:use-value [a b] :outer))))" "42")
    (check "(try (throw (ex-info \"same try\" {}))
                 (restart :answer [x] x)
                 (handle Exception e (invoke-restart :answer 17)))" "17")
    (check "(try (invoke-restart :absent)
                 (catch Exception e :missing))" ":missing")
    (check "(let [f (fn [e] (throw (ex-info \"second\" {:second true})))]
              (try (handler-bind [ExceptionInfo f]
                     (throw (ex-info \"first\" {})))
                   (catch ExceptionInfo e (:second (ex-data e)))))" "true")
    (check "(try (try (throw (ex-info \"unwind\" {}))
                      (restart :local [] :still-active))
                 (catch Exception e
                   (try (invoke-restart :local) (catch Exception e :gone))))" ":gone")
    (assert (eql 42 (restart-case (evaluate "(invoke-restart :use-value 41)")
                      (use-value (value) (1+ value)))))
    (assert (eql 42 (handler-bind ((clj-error (lambda (e) (invoke-restart (find-restart 'use-value e) 41))))
                      (evaluate "(try (throw (ex-info \"choose from CL\" {}))
                                      (restart :use-value [x] (inc x)))"))))
    (let ((notice (make-condition 'simple-warning :format-control "Price changed")))
      (assert (equal "[nil [:observed]]"
                     (pr-value
                       (invoke-value
                         (evaluate "(fn [notice]
                                      (let [seen (atom [])]
                                        [(try (handler-bind [cl/error (fn [_] (swap! seen conj :error))
                                                             cl/warning (fn [c] (when (identical? c notice)
                                                                                  (swap! seen conj :observed)))]
                                                (signal notice))
                                              (catch :default e :caught))
                                         @seen]))")
                         notice)))))
    (evaluate "(def lookup-price
                 (binding [*compiler-options* {:direct-linking true}]
                   (eval '(fn []
                            (restart-case (error (ex-info \"Missing price\" {}))
                              (:price/use [replacement] replacement))))))")
    (check "(let [choose (fn [problem]
                           (let [offer (find-restart :price/use problem)]
                             (when (and (some #(identical? % offer) (compute-restarts problem))
                                        (nil? (find-restart :price/use (ex-info \"Unrelated\" {}))))
                               (restart-case (invoke-restart offer 7)
                                 (:price/use [v] 0)))))]
              (with-redefs [clojure.core/error dec]
                (handler-bind [ExceptionInfo choose] (* 6 (lookup-price)))))" "42")
    (check "(let [expired (restart-case (find-restart :price/use) (:price/use [] nil))]
              [(restart-name expired) (find-restart expired)
               (restart-case
                 (handler-bind [cl/control-error (fn [_] (invoke-restart :inactive))]
                   (invoke-restart expired))
                 (:price/use [] :wrong-restart)
                 (:inactive [] :inactive))])" "[:price/use nil :inactive]")
    (check "(let [notice (ex-info \"Stock updated\" {})]
              [(signal notice)
               (try (signal notice) (catch ExceptionInfo e (identical? e notice)))
               (try (error notice) :continued (catch ExceptionInfo e (identical? e notice)))])"
           "[nil true true]")
    (check "[(let [signal inc] (restart-case (signal 2) (:unused [] nil)))
             (with-redefs [clojure.core/error dec]
               (restart-case (clojure.core/error 2) (:unused [] nil)))]" "[3 1]")
    (reject "(signal 17)")
    (reject "(find-restart :use-value 17)")
    (reject "(handler-bind [cl/vector identity] 1)")
    (reject "(try 1 (handle Exception))")
    (reject "(try 1 (handle [] e e))")
    (reject "(try 1 (restart named [x] x))")
    (reject "(try 1 (restart :named x x))")
    (reject "(handler-bind [Exception] 1)")
    (reject "(binding [watched-live nil] 0)")
    (reject "(fn [] (binding [] (recur)))")
    (reject "(var-set #'*live* :no-thread-binding)")
    (check "(loop [i 10000 a 1 b 2] (if (= i 0) [a b] (recur (dec i) b a)))" "[1 2]")
    (check "((fn [i] (if (= i 0) i (recur (dec i)))) 10000)" "0")
    ;; Evaluate RECUR operands in order against the old bindings. Closures
    ;; escaping through an operand must keep their iteration's values.
    (check "(let [events (atom [])]
              (loop [i 0 a 1 b 2 f (fn [] [])]
                (if (< i 3)
                  (recur (inc i) (do (swap! events conj b) b)
                         (do (swap! events conj a) a) (fn [] (conj (f) [i a b])))
                  [a b (f) @events])))"
           "[2 1 [[0 1 2] [1 2 1] [2 1 2]] [2 1 1 2 2 1]]")
    (check "((fn [n [x y] f]
               (if (zero? n) [(f) x y] (recur (dec n) [y x] (fn [] [n x y]))))
             3 [:a :b] nil)" "[[1 :a :b] :b :a]")
    (check "(let [n (atom 3)] (loop [] (if (pos? (swap! n dec)) (recur) @n)))" "0")
    (check "[(if (< ##NaN 1) 1 0) (if (< 1.5 2) 1 0) (if (= [:k] [:k]) 1 0)
             (if (nil? false) 1 0) (if (boolean 0) 1 0) (if (identical? :a :b) 1 0)
             (if (reduced? 42) 1 0) (if (reduced? (reduced 42)) 1 0)
             (let [< (fn [_ _] false)] (if (< 1 2) 1 0))
             (let [< (fn [_ _] :yes)] (if (< 2 1) 1 0))
             (< 2 1) (zero? 0) (nil? false) (identical? :a :a)]"
           "[0 1 1 0 1 0 0 1 0 1 false true false true]")
    (check "(let [m {[1 2] nil}] [(get m '(1 2) :absent) (get m [] :absent)])" "[nil :absent]")
    (check "(let [m {{:a 1 :b 2} :yes}] (get m {:b 2 :a 1}))" ":yes")
    (evaluate "(defmacro twice [x] `(let [y# ~x] (+ y# y#)))")
    (check "(let [y 5] (twice (inc y)))" "12")
    (evaluate "(def eval-name :global)
               (defmacro expansion-a [x] (list 'expansion-b x))
               (defmacro expansion-b [x] (list 'quote x))")
    (check "(let [eval-name :local sub '(expansion-a (inc 2)) ordinary '(inc 1)]
              [(eval 'eval-name) (eval sub) (macroexpand-1 sub) (macroexpand sub)
               (identical? ordinary (macroexpand ordinary))
               (identical? sub (first (macroexpand [sub])))])"
           "[:global (inc 2) (expansion-b (inc 2)) (quote (inc 2)) true true]")
    (check "(eval '(do (defmacro nested-eval-macro [] :nested) (nested-eval-macro)))" ":nested")
    (let* ((closure (evaluate "(eval '(fn [x] (inc x)))"))
           (worker (cdr (assoc 1 (clj-function-fixed closure)))))
      (assert (eql 42 (invoke-value closure 41)))
      (assert (eq (eq mode :native) (plusp (or (miricl-compiler::compiler-primitive 26 worker) 0)))))
    (check "(let [x 8 s (range)]
              [(eval `(+ ~x 3)) (identical? s (eval (list 'quote s)))
               (= (eval (first '[`(+ 4 5)])) '(clojure.core/+ 4 5))])"
           "[11 true true]")
    (check "(let [v #'eval-name ns (:ns (meta v))]
              [(identical? v (resolve 'eval-name))
               (nil? (resolve {'eval-name nil} 'eval-name))
               (identical? ns (find-ns (ns-name ns)))
               (identical? v (ns-resolve ns 'eval-name)) (:name (meta v))
               (:macro (meta #'expansion-a))])" "[true true true true eval-name true]")
    (check "(let [outer *ns* inner (create-ns 'language.resolve-inner)
                  v (intern inner 'only-in-inner 73)]
              [(binding [*ns* inner]
                 [(identical? inner *ns*) (identical? v (resolve 'only-in-inner))
                  (eval 'only-in-inner)])
               (identical? outer *ns*) (nil? (resolve 'only-in-inner))])"
           "[[true true 73] true true]")
    (check "(let [f (fn [x & xs] [x (first xs)]) g (with-meta f {:tag :test})]
              [(nil? (meta f)) (:tag (meta g)) (apply g (range)) (fn? g)
               ((with-meta inc {}) 2)])" "[true :test [0 1] true 3]")
    (check "(let [visits (atom 0)
                  v (defn sample {:label (do (swap! visits inc) :first)
                                  :test (fn [] (swap! visits inc))}
                      [x] x)]
              [(:label (meta v)) @visits (test v) @visits
               (= '([x]) (:arglists (meta v))) (test #'inc)])"
           "[:first 1 :ok 2 true :no-test]")
    (reject "(eval '(let [42 1] 0))")
    (reject "(let [only-local 1] (eval 'only-local))")
    (evaluate "(defmacro stable-expansion [] '(stable-expansion))
               (defmacro expand-forever [] (list 'expand-forever))")
    (check "(macroexpand '(stable-expansion))" "(stable-expansion)")
    (reject "(macroexpand '(expand-forever))")
    (evaluate "(defmacro bound-local? [x] (contains? &env x))")
    (check "(let [n 1] (let [n 2 m 3] [(bound-local? n) (bound-local? m) (bound-local? z) n]))"
           "[true true false 2]")
    (let ((*current-namespace* *current-namespace*))
      (check "(ns language.libspec (:require clojure.core [clojure.core :as c])) (c/inc 2)" "3")
      (reject "(ns invalid (:require :clojure.core))"))
    (check "(when true 1 2)" "2")
    (check "(when-not true (throw (ex-info \"unreachable\" {})))" "nil")
    (let ((target (miricl:build-target)))
      (unwind-protect
           (progn
             (miricl:select-build-target :portable)
             (check "(miriclj/target-case :node (unresolved) :default nil)" "nil")
             (reject "(miriclj/target-case :node 1)")
             (reject "(miriclj/target-case :default 1 :node)")
             (reject "(miriclj/target-case :default 1 :node 2 :node 3)")
             (reject "(miriclj/target-case :default 1 :unknown 2)")
             (miricl:select-build-target :browser)
             (check "(miriclj/target-case :default (unresolved) :browser false)" "false")
             (check "(macroexpand-1 '(miriclj/target-case :browser (web) :node (other)))" "(web)")
             (let ((*current-namespace* *current-namespace*))
               (check "(ns language.single-alias
                         (:require (miriclj/target-case :browser [clojure.core :as lib]
                                                        :node [clojure.string :as lib])))
                       (lib/inc 41)" "42"))
             (miricl:select-build-target '(:browser :node))
             (reject "(ns language.duplicate-alias
                       (:require (miriclj/target-case :browser [clojure.core :as lib]
                                                      :node [clojure.string :as lib])))")
             (check "(= '(clojure.core/case (miriclj/host-kind) :node (n) :browser (b) nil)
                        (macroexpand-1 '(miriclj/target-case :node (n) :wasi (w) :default nil :browser (b))))"
                    "true")
             (check "((miriclj/target-case :node inc :browser inc :wasi (unresolved)) 41)" "42"))
        (miricl:select-build-target target)))
    (check "[#?(:other #foreign/tag #?(:default #cpp {:x 2}))
             #?@(:other [#js []] :default [nil #?@(:miriclj [false 3])])
             #_#_4 5 #?(:default :first :miriclj #js {})]"
           "[nil false 3 :first]")
    (check "[#?(:other #\"[\\d\\\"]+\" :default 1) #_#?@(:default [2 3]) 4]" "[1 3 4]")
    (check "(let [p #\"a|ab\"] [(identical? p (re-pattern p)) (re-matches p \"ab\")
               (vec (re-seq #\"\" \"😀\")) (re-matches #\".\" \"😀\")])"
           "[true \"ab\" [\"\" \"\"] \"😀\"]")
    (check "(clojure.string/replace \"😀\" #\"(.)\"
              (clojure.string/re-quote-replacement \"$1\"))" "\"$1\"")
    (check "(let [p #\"([A-Z]+)-([0-9]+)\" s \"xAB-12 ZZ-3!\" m (re-matcher p s)]
              [(re-find m) (re-find m) (re-find m) (re-matches p \"xAB-12\")
               (clojure.string/split s p) (clojure.string/replace s p \"$2:$1\")])"
           "[[\"AB-12\" \"AB\" \"12\"] [\"ZZ-3\" \"ZZ\" \"3\"] nil nil [\"x\" \" \" \"!\"] \"x12:AB 3:ZZ!\"]")
    (check "(let [s \"äÄaA\"]
              [(vec (re-seq #\"(?i)ä|a\" s)) (re-matches #\"(a|ab)(b?)\" \"ab\")
               (re-matches #\"(a|ab)\" \"ab\") (re-matches #\"[0-9]{2,3}?\" \"123\")])"
           "[[\"ä\" \"a\" \"A\"] [\"ab\" \"a\" \"b\"] [\"ab\" \"ab\"] \"123\"]")
    (reject "(re-find #\"(\" \"x\")")
    (reject "(re-pattern \"[z-a]\")")
    (reject "(re-find #\"a*a*a*a*a*a*a*b\" \"aaaaaaaaaaaaaaaaaaaa\")")
    (reject "(clojure.string/replace \"a\" #\"a\" \"$9\")")
    (reject "[#?(:other 1 :default #unknown/tag {})]")
    (reject "[#_#unknown/tag {} 2]")
    (reject "[#?(:default 1 :other #js {:a})]")
    (reject "#?@(:default [])")
    (reject "#?(:miriclj)")
    (reject "#?(:none true :default 1)")
    (check "[#?(:default :selected (unused) (tail) (extra)) 42]" "[:selected 42]")
    (reject "#?((invalid-feature) 1 :default 2)")
    (evaluate "(def err (ex-info \"fruit\" {:fruit :pear})) (def cleaned 0)")
    (check "(try (throw err) (catch Exception e (ex-data e)) (finally (def cleaned (inc cleaned))))" "{:fruit :pear}")
    (check "cleaned" "1")
    (check "(try (try (throw err) (catch Exception e (throw e))) (catch Exception e (identical? err e)))" "true")
    (check "(try (try 42 (finally (throw err))) (catch Exception e (identical? e err)))" "true")
    (check "[('a {'a 3}) (apply 'b [{} :missing]) (#{:a} :a)]" "[3 :missing :a]")
    (reject "(#{:a} :b :fallback)")
    (check "(inc 9223372036854775807)" "9223372036854775808N")
    (reject "{:unterminated 2")
    (reject "(let [x] x)")
    (reject "(loop [i 0] (inc (recur i)))")
    (reject "(loop [i 0] (recur))")
    (reject "(f 1 2)")
    (check "(let [s \"x😁y\" c (nth s 1)]
              [(count s) (char? c) (int c) (= c \\😁 (char 128513)) (= s (str \"x\" c \"y\"))
               (clojure.string/escape s {c \"face\"})
               (clojure.string/starts-with? \"😁\" (str c))
               (clojure.string/ends-with? \"😁\" (str c))
               (= \"😁\" \"\\ud83d\\ude01\" (subs s 1 2) (re-find #\"\\ud83d\\ude01\" s))])"
           "[3 true 128513 true true \"xfacey\" true true true]")
    (check "(let [s \"😁a\" a (char-array s) b (aclone a)]
              (aset a 1 (char 128575))
              [(alength a) (string? a) (int (aget a 0)) (int (aget a 1))
               (= s (apply str b)) (= s (apply str (seq s)))])"
           "[2 false 128513 128575 true true]")
    (check "[(int (char 1114111)) (int (char 0)) (subs \"😁a\" 1)
             (pos? (compare \"😁\" \"\\ue000\")) (clojure.string/reverse \"a😁b\")]"
           "[1114111 0 \"a\" true \"b😁a\"]")
    (dolist (source '( "\"\\ud800\"" "\"\\udfff\"" "\"\\ud83dx\"" "\"\\ud83d\\u0061\""
                       "\\ud800" "#\"\\udc00\"" "#\"\\ud800\\u0041\""
                       "(char 55296)" "(char 57343)" "(char 1114112)" "(char -1)"
                       "(char 18446744073709551616N)" "(subs \"😁\" 0 2)"))
      (reject source))
    (check "(let [whole (keyword nil \"a/b\") qualified (keyword \"a/b\")]
              [(name whole) (namespace whole) (name qualified) (namespace qualified)
               (= whole qualified) (get {whole 1 qualified 2} whole)
               (identical? :a/b qualified) (identical? :a/b ':a/b)
               (eval (list whole {whole 1 :a/b 2}))])"
           "[\"a/b\" nil \"b\" \"a\" false 1 true true 1]")
    (check "[(clojure.string/upper-case \"Straße\") (clojure.string/lower-case \"ΟΣ\")
             (clojure.string/capitalize \"𐐨Y\") (clojure.string/blank? false)]"
           "[\"STRASSE\" \"ος\" \"𐐀y\" true]")
    (check "(let [s \"😁x😿y\" part (subs s 1 3)]
              [(count s) (int (first s)) (int (nth s 2)) (int (get s 3)) (nth s 4 :missing)
               (int (first part)) (int (nth part 1)) (contains? part 2)
               (int (get s 4294967296))
               (try (nth s 4294967296 :missing) (catch ArithmeticException e :overflow))])"
           "[4 128513 128575 121 :missing 120 128575 false 128513 :overflow]")
    (check "(let [face (subs \"😁\" 0 1)]
              (= face (with-out-str
                (let [outer *out*]
                  (with-out-str (binding [*out* outer] (print face)))))))" "true")
    (check "(binding [*print-readably* false] (pr-str [\"a\"]))" "\"[a]\"")
    (check "(format \"%2$s %1$04d %% %<x\" 31 \"pear\")" "\"pear 0031 % 1f\"")
    (reject "(format \"%2$d\" 7)")
    (check "(let [s (with-out-str (print \"a\") (print (with-out-str (print \"b\"))))]
              (= s \"ab\"))" "true")
    (check "(let [calls (atom 0) answer (atom nil)
                  text (with-out-str
                         (reset! answer (time (swap! calls inc))))]
              [@calls @answer
               (clojure.string/starts-with? text \"\\\"Elapsed time: \")
               (clojure.string/ends-with? text \" msecs\\\"\\n\")])"
           "[1 1 true true]")
    (check "(with-out-str
              (try (clojure.core/time (throw err))
                   (catch Exception e (print (identical? err e)))))" "\"true\"")
    (reject "(time)")
    (reject "(time 1 2)")
    :language-passed))
