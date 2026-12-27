(in-package :miriclj)

(defun check-types (mode)
  (labels ((evaluate (text) (eval-source text :mode mode :file "types.clj"))
           (check (text expected)
             (let ((actual (pr-value (evaluate text))))
               (unless (equal actual expected) (error "~A returned ~A, expected ~A" text actual expected))))
           (reject (text)
             (unless (handler-case (progn (evaluate text) nil) (clj-error () t))
               (error "~A should signal a miriclj condition" text))))
    (evaluate "(def b (->Box 42)) (def holder b)")
    (check "[(type 42) (type 3.14) (type 42N) (type 1/2) (type 1.25M)]"
           "[clojure.lang.Long clojure.lang.Double clojure.lang.BigInt clojure.lang.Ratio clojure.lang.BigDecimal]")
    (check "(let [n 9223372036854775807] [(type n) (type (inc n))])"
           "[clojure.lang.Long clojure.lang.BigInt]")
    (check "[(type \"hello\") (type \\a) (type false) (type nil) (type :k) (type 'sym)]"
           "[clojure.lang.String clojure.lang.Character clojure.lang.Boolean nil clojure.lang.Keyword clojure.lang.Symbol]")
    (check "[(type (subs \"😀\" 0 1)) (type (first \"😀\"))]"
           "[clojure.lang.String clojure.lang.Character]")
    (check "[(type []) (class {}) (type #{}) (type (atom 1)) (type inc)]"
           "[clojure.lang.PersistentVector clojure.lang.PersistentArrayMap clojure.lang.PersistentHashSet clojure.lang.Atom clojure.lang.Function]")
    (check "[(type (seq [1])) (class (promise)) (type (future 42))]"
           "[clojure.lang.Seq clojure.lang.Promise clojure.lang.FutureTask]")
    (check "[(instance? clojure.lang.ISeq (seq [1]))
             (instance? clojure.lang.Future (future 42))
             (isa? clojure.lang.FutureTask clojure.lang.Future)
             (= clojure.lang.Future java.util.concurrent.Future)]"
           "[true true true true]")
    (check "[(type (hash-map :a 1)) (type (sorted-map)) (type (sorted-set))]"
           "[clojure.lang.PersistentHashMap clojure.lang.PersistentTreeMap clojure.lang.PersistentTreeSet]")
    (check "[(type (subvec [1 2] 1)) (type (find {:k 1} :k))]"
           "[clojure.lang.APersistentVector$SubVector clojure.lang.MapEntry]")
    (check "[(type '(1)) (type (lazy-seq (throw (ex-info \"forced\" {}))))]"
           "[clojure.lang.PersistentList clojure.lang.LazySeq]")
    (check "(let [v (with-meta [] {:type :coordinates})]
              [(type v) (class v) (= (type 42) Long) (str String)])"
           "[:coordinates clojure.lang.PersistentVector true \"clojure.lang.String\"]")
    (check "[(type b) Box user.Labelled]" "[user.Box user.Box user.Labelled]")
    (check "[(type #inst \"1970-01-01\") (class #uuid \"abcdef01-2345-4678-9abc-def012345678\")
             java.util.Date java.util.UUID java.lang.Long/TYPE]"
           "[clojure.lang.Instant clojure.lang.UUID clojure.lang.Instant clojure.lang.UUID clojure.lang.Long/TYPE]")
    (reject "#inst \"+275760-09-13T00:00:00.000000001Z\"")
    (reject "#inst \"1970-01-01T00:00:00.1234567891Z\"")
    (check "(pr-str #inst \"1970-01-01T00:00:00.000000001Z\")"
           "\"#inst \\\"1970-01-01T00:00:00.000000001-00:00\\\"\"")
    (check "[(identical? Long java.lang.Long) (= clojure.lang.Long (class 42))
             (= java.math.BigDecimal clojure.lang.BigDecimal (type 1M))
             (= java.lang.Long/TYPE Long/TYPE clojure.lang.Long/TYPE)
             (instance? java.lang.Number 1) (instance? clojure.lang.Number 1)
             (isa? java.lang.String clojure.lang.Comparable)]"
           "[true true true true true true true]")
    (check "[(try (throw (java.lang.Exception. \"old\")) (catch clojure.lang.Throwable e (class e)))
             (try (throw (clojure.lang.RuntimeException. \"new\")) (catch java.lang.Exception e (class e)))]"
           "[clojure.lang.Exception clojure.lang.RuntimeException]")
    (check "(deftype Tagged [^clojure.lang.String name ^java.lang.Object data]
              java.lang.Object (toString [_] name))
            (str (->Tagged \"ok\" nil))" "\"ok\"")
    (check "(let [seen (atom [])
                  piece (fn [id text] (reify Object (toString [_] (swap! seen conj id) text)))
                  face (piece :face (subs \"😀x\" 0 1))
                  suffix (piece :suffix (subs \"😀x\" 1))]
              [(try (str (piece :bad 17) suffix) (catch Exception _ :rejected))
               (str -42 face nil suffix \"/\" 1/2) @seen])"
           "[:rejected \"-42😀x/1/2\" [:bad :face :suffix]]")
    (check "(let [seen (atom false)
                  r (reify clojure.lang.Closeable (close [_] (reset! seen true)))]
              (.close r) [(instance? java.io.Closeable r) @seen])" "[true true]")
    (reject "(reify java.io.Closeable clojure.lang.Closeable (close [_] nil))")
    (check "(let [cmp (reify java.util.Comparator (compare [_ a b] (compare b a)))
                  s (sorted-set-by cmp 1 4 2)]
              [(instance? clojure.lang.Comparator cmp) (vec s) (vec (sort cmp [1 2 4]))])"
           "[true [4 2 1] [4 2 1]]")
    (evaluate "(deftype Ranked [n] Comparable (compareTo [_ other] (compare n (.-n other))))")
    (check "(let [a (->Ranked 1) b (->Ranked 2)]
              [(instance? Comparable a) (neg? (compare a b))
               (identical? b (first (rseq (sorted-set a b))))])"
           "[true true true]")
    (check "[(holder :value) (apply #'holder [:value]) (ifn? holder) (fn? holder)]" "[42 42 true false]")
    ;; Key comparison can force lazy data. The parent method is replaced
    ;; before the matching derivation is installed, so its original body
    ;; cannot be selected in either state.
    (check "(def method-graph (atom (make-hierarchy)))
            (def method-events (atom []))
            (defmulti classify-item (fn [x] (swap! method-events conj :dispatch) x)
              :hierarchy method-graph)
            (defmethod classify-item [[1] :parent] [_] :unreachable)
            (defmethod classify-item :default [_] :before)
            (let [part (lazy-seq
                         (defmethod classify-item [[1] :parent] [_] :after)
                         (swap! method-graph derive :child :parent)
                         (swap! method-events conj :published)
                         (list 1))
                  arg [part :child]
                  pending (not (realized? part))
                  choice (classify-item arg)]
              [pending @method-events (contains? #{:before :after} choice)
               ((get-method classify-item arg) arg) (classify-item arg)])"
           "[true [:dispatch :published] true :after :after]")
    ;; Replacing a method during dispatch affects that call, even when
    ;; the loop holds the original multimethod across a Var redefinition.
    (check "(defmulti visit-item (fn [publish i] (publish i) :item))
            (defmethod visit-item :item [_ i] [:old i])
            (defn ^{:miriclj/debug false} visit-items [held publish]
              (loop [i 0 out []]
                (if (= i 3) out
                  (recur (inc i) (conj out (held publish i))))))
            (let [held visit-item seen (atom [])
                  publish (fn [i]
                            (swap! seen conj i)
                            (when (= i 1) (defmethod held :item [_ x] [:new x])))]
              (with-redefs [visit-item (constantly :replaced)]
                [(visit-items held publish) @seen]))"
           "[[[:old 0] [:new 1] [:new 2]] [0 1 2]]")
    (evaluate "(deftype DistinctLookup [v] clojure.lang.ILookup (valAt [_ k] [:two k v]) (valAt [_ k d] [:three k d v]))")
    (check "(let [x (->DistinctLookup 7)] [(get x :k) (get x :k nil) (:k x) (:k x nil) ('k x)])"
           "[[:two :k 7] [:three :k nil 7] [:two :k 7] [:three :k nil 7] [:two k 7]]")
    (evaluate "(defprotocol Measure (measure [x] [x factor]))")
    (evaluate "(deftype Amount [n] Measure (measure [_] n) (measure [_ factor] (* n factor)))")
    (check "(let [a (->Amount 5) captured (with-meta measure {:unit :m})]
              [(measure a) (measure a 3) (apply captured a (list 4))
               (vec (map captured [a (->Amount 6)])) (:unit (meta captured))])"
           "[5 15 20 [5 6] :m]")
    (check "(def held-amount (->Amount 7))
            (def old-factory ->Amount)
            (deftype Amount [x y] Measure (measure [_] y))
            [(measure held-amount) (measure (old-factory 8)) (measure (->Amount 1 9))]"
           "[7 8 9]")
    ;; Exercise lexical capture without the debugger retaining every field.
    (check "(defmacro measured-field [] (if (contains? &env 'unused) 'amount :missing))
            ^{:miriclj/debug false}
            (deftype Reading [unused factor amount] Measure
              (measure [_ factor] (fn [] [Reading (measured-field) factor])))
            (def old-reading (->Reading nil :field 17))
            (deftype Reading [])
            (let [[kind value arg] ((measure old-reading :argument))]
              [(identical? kind (class old-reading)) (identical? kind Reading) value arg])"
           "[true false 17 :argument]")
    (check "(deftype Packed [] clojure.lang.IFn
              (invoke [this a b c d e f g h i j k l m n o p q r s t tail]
                [(first tail) (count tail)]))
            ((->Packed) 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22)"
           "[21 2]")
    (reject "(deftype Broken [x x])")
    (reject "(deftype Broken [x] Measure (unknown-method [_] x))")
    (reject "(measure held-amount 1 2)")
    (reject "(b 1 2)")
    (check "[(label b) (b :value)]" "[:box 42]")
    (evaluate "(defprotocol Inspectable :extend-via-metadata true (inspect-item [x]))
               (defrecord Parcel [x]) (def saved-parcel (->Parcel nil))
               (extend-type Parcel Inspectable (inspect-item [_] :old))
               (def retained-inspect inspect-item)")
    (check "(let [copy (with-meta (map->Parcel {}) {`inspect-item (fn [_] :per-value)})
                  index (hash-map saved-parcel :found)]
              [(inspect-item saved-parcel) (inspect-item copy) (get index copy)
               (contains? copy :x) (val (find copy :x)) (count (conj #{} copy saved-parcel))])"
           "[:old :per-value :found true nil 1]")
    (evaluate "(extend-type Parcel Inspectable (inspect-item [_] :new))")
    (reject "(extend Parcel Inspectable {:inspect-item 42})")
    (check "[(retained-inspect saved-parcel) (inspect-item saved-parcel) (satisfies? Inspectable saved-parcel)]"
           "[:old :new true]")
    (evaluate "(def make-inspector (fn [value] (reify Inspectable (inspect-item [_] value))))")
    (check "(let [a (make-inspector :a) b (make-inspector :b)]
              [(inspect-item a) (inspect-item b) (inspect-item (with-meta a {:copy true}))])"
           "[:a :b :a]")
    ;; Reenter the same protocol from two throwable proxies at one site.
    ;; Each method must see its own capture and the original condition.
    (check "(let [wrap (fn [item] (proxy [RuntimeException Inspectable] [\"box\"]
                                    (inspect-item [] [this (inspect-item item)])))
                  a (wrap (make-inspector :first))
                  b (wrap (reify Inspectable (inspect-item [_] :second)))
                  [x v] (inspect-item a)
                  [y w] (try (throw b) (catch RuntimeException e (inspect-item e)))]
              [(identical? a x) v (identical? b y) w])"
           "[true :first true :second]")
    (evaluate "(defrecord Parcel [x])")
    (check "[(type saved-parcel) Parcel saved-parcel]" "[user.Parcel user.Parcel #user.Parcel{:x nil}]")
    (check "[(instance? Parcel saved-parcel) (= saved-parcel (->Parcel nil)) (inspect-item saved-parcel)]"
           "[false false :new]")
    (evaluate "(defprotocol Probe :extend-via-metadata true (probe-value [x] [x k]))
               (def old-probe probe-value) (def OriginalProbe Probe)
               (def original-interface user.Probe)
               (defn make-probe [v] (reify Probe (probe-value [_] v)))
               (def first-probe (with-meta (make-probe :first)
                                  {`probe-value (fn [& _] :meta)}))")
    (evaluate "(extend-type Object Probe (probe-value ([_] :external) ([_ k] k)))")
    (check "[(probe-value first-probe) (probe-value (make-probe :second))
             (old-probe first-probe) (probe-value 17)
             (probe-value (with-meta {} {`probe-value (fn [_] :meta)}))]"
           "[:first :second :first :external :meta]")
    (reject "(probe-value first-probe :missing)")
    (reject "(probe-value)")
    (reject "(deftype Twice [] Probe (probe-value [_] :x) OriginalProbe (probe-value [_] :y))")
    (check "(deftype Single [] OriginalProbe (probe-value [_ k] k)
              Object (toString [_] \"single\") clojure.lang.ILookup (valAt [_ k] k))
            (def single (->Single))
            [(probe-value single :key) (old-probe single false) (str single) (get single :key)
             (with-redefs [probe-value (constantly :replaced)] (probe-value single :key))]"
           "[:key false \"single\" :key :replaced]")
    (reject "(get single :key :missing)")
    (reject "(probe-value single)")
    (check "(defprotocol Probe (probe-value [x]))
            [(probe-value first-probe) (old-probe first-probe) (probe-value (make-probe :new))]"
           "[:external :first :new]")
    (check "(let [fresh (make-probe :new)]
              [(instance? original-interface first-probe) (instance? user.Probe first-probe)
               (instance? original-interface fresh) (instance? user.Probe fresh)
               (extends? OriginalProbe Single) (extends? Probe Single)
               (contains? (parents Single) original-interface)])"
           "[true false false true true false true]")
    (evaluate "(defprotocol SideA (side [x])) (def side-a side)
               (defprotocol SideB (side [x])) (def side-b side)
               (def XSide SideA) (def YSide SideB)")
    (evaluate "(defn make-sides [] (reify XSide (side [_] :x) YSide (side [_] :y)))
               (def before-swap (make-sides))")
    (check "(let [swapped (with-redefs [XSide SideB YSide SideA] (make-sides))]
              [(side-a before-swap) (side-b before-swap) (side-a swapped) (side-b swapped)])"
           "[:x :y :y :x]")
    (reject "(with-redefs [YSide SideA] (make-sides))")
    (check "(side-b (make-sides))" ":y")
    :types-passed))
