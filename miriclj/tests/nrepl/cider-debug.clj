;; definitions
(ns cider.debugger)
(def calls (atom 0))
(defn charge [amount]
  (let [amount (inc amount)
        unused (atom 11)
        pending (lazy-seq (swap! calls inc) (list 99))]
    (+ #break (do (swap! calls inc) amount)
       #break 2)))

;; call
(cider.debugger/charge 39)

;; observe
@cider.debugger/calls

;; outside
@(future (cider.debugger/charge 39))

;; evaluate
{:response :eval, :code [amount @unused (str (ns-name *ns*)) @calls]}

;; replace
{:response :inject, :code (inc amount)}

;; syntax-quote
{:response :eval :code `(+ 1 2)}

;; metadata
(:label (meta #break [:value]))

;; inject-with-meta
{:code ^{:label :preserved} [2] :response :inject}

;; inspect
[amount @unused]

;; invalid
{:response :next, :code (swap! calls inc)}

;; fail
{:response :eval, :code (throw (ex-info "debug expression" {}))}

;; instrument
#dbg
(defn double-charge [x] (+ x (inc x)))

;; twice
[(double-charge 20) (double-charge 21)]

;; redefine
(defn double-charge [x] (* 2 x))

;; simple
(+ 40 2)

;; plain
(double-charge 21)

;; nested
(+ (+ #break 1 #break 2) #break 3 #break 4)

;; out
{:response :out, :force? true}

;; here
{:response :here, :coord (3) :force? false}

;; bad-coordinate
{:response :here, :coord [-1]}

;; predicate
(if #break true :yes :no)

;; inject-false
{:response :inject, :code false}

;; inject-nil
{:response :inject, :code nil}

;; nil-result
#break :replace

;; loop
(loop [n 3] (if (zero? n) n (recur #break (dec n))))

;; quit
(try #break :waiting (finally (swap! cider.debugger/calls inc)))
(swap! cider.debugger/calls inc)

;; skipped
["#dbg (inc 2)" '#break (hello x) #_#break :discarded
 #?(:clj #break :ignored :miriclj :selected) #js []]

;; opt-out
#dbg (defn ^{:miriclj/debug false} hidden [x] (inc x))
(hidden 41)

;; light
#light (+ 40 2)

;; conditional
(defn invoice [n] #break ^{:break/when (= n 41)} (inc n))
[(invoice 40) (invoice 41)]

;; guarded
(def guard-log (atom []))
(defn record-charge [value] (swap! guard-log conj :body) value)
(defn watched-charge [amount]
  (let [amount (inc amount)]
    (+ #dbg ^{:break/when (do (swap! guard-log conj amount) (= amount 41))}
       (record-charge #dbg ^{:break/when (do (swap! guard-log conj :inner) true)}
                      (inc amount))
       #break 1)))

;; guarded-visits
[(watched-charge 39) (watched-charge 40) @guard-log]

;; guarded-repeat
(reset! guard-log [])
[(watched-charge 40) (watched-charge 40) @guard-log]

;; guarded-recur
(let [visits (atom [])]
  [(loop [n 2]
     (if (zero? n) n
         #dbg ^{:break/when (do (swap! visits conj n) (= n 1))}
         (recur (dec n))))
   @visits])

;; guarded-branch
(loop [n nil]
  #dbg ^{:break/when n}
  (if n
    (+ #dbg ^{:break/when nil} (+ #break n #light (inc n)) 1)
    (recur 20)))

;; guarded-helpers
(defn watched-arg [x] #break x)
(defn watched-factory [amount]
  #dbg ^{:break/when (zero? amount)}
  (try (watched-arg (inc amount))
       #break! (throw (ex-info "declined" {}))
       (catch Exception e (fn [fee] (+ amount fee)))
       (finally (swap! guard-log conj :finally))))
(def watched-total (watched-factory 39))
(last @guard-log)

;; guarded-later
(watched-total 3)

;; guarded-restart
(let [amount 41]
  #dbg ^{:break/when (zero? amount)}
  (try (throw (ex-info "offer" {}))
       (restart :answer [x] (inc x))
       (handle Exception e (invoke-restart (find-restart :answer e) amount))))

;; guarded-top
(def group-log (atom []))
#dbg ^{:break/when (do (swap! group-log conj :test) false)}
(do (inc 0)
    #dbg ^{:break/when (do (swap! group-log conj :nested) true)}
    (do (defn group-fee [n] (inc n))
        (swap! group-log conj :body)
        #break (inc 1)))
[(group-fee 41) @group-log]

;; guarded-top-live
#dbg ^{:break/when (do (swap! group-log conj :active) true)}
(do (defmacro ^{:miriclj/debug false} group-add [n] (list 'inc n))
    #break (group-add 41))
@group-log

;; exception
(defn failure [] (throw (ex-info "declined" {:item "cable"})))
(let [price 41]
  (try #break! (failure) (catch Exception e :caught)))

;; recover
{:response :inject :code (inc price)}

;; nested-exception
#dbg! (defn checked [n] (if n (+ 1 (failure)) 42))
(checked false)
(checked true)

;; restarts
#dbg! (try (throw (ex-info "offer" {}))
        (restart :answer [x] (inc x))
        (handle Exception e
          (when (nil? (find-restart :answer (ex-info "unrelated" {})))
            (invoke-restart (find-restart :answer e) 41))))

;; closure
(do (ns cider.capture)
    (defn add-to [x] (fn [y] #break (+ x y))))
(ns user)
((cider.capture/add-to 20) 22)

;; captured
{:response :eval :code [x y (str (ns-name *ns*))]}

;; nested-query
(defn waiting-lookup [ns sym] (read-line) {})
#break :waiting

;; read
(read-line)

;; normal
#exn (+ 40 2)

;; js
(let [obj #js [20 22]]
  #break obj)

;; js-identity
{:response :eval, :code (identical? obj obj)}

;; history
[*1 *2]

;; sentinel
:prior

;; inline-condition
(= amount 40)

;; inline-calls
[(cider.demo/plus-fee 39) (cider.demo/plus-fee 40)]
