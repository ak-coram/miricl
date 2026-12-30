;; load
(miriclj/load-library "/miriclj-nrepl.wasm")

;; stop
(nrepl.server/stop-server editor)

;; multi
(ns live.editor)
(defn charge "Return charge and note." ([x] (inc x)) ([x note] [(inc x) note]))
(println "pricing λ 😀")
(binding [*out* *err*] (println "notice"))
(charge 41)

;; fresh
[(str (ns-name *ns*)) *1 *2 *3 *e]

;; history
[(str (ns-name *ns*)) *1 *2 *3]

;; relative
(def entry 1)

;; flags
[*repl* *compile-files*]

;; basename
*source-path*

;; move-existing
(ns transient.editor)

;; remove-existing
(ns-name (remove-ns 'transient.editor))

;; after-remove
[(ns-name *ns*) (find-ns 'transient.editor)]

;; replacement
(defn charge "Charge two." [x] (+ x 2))

;; disable
(def ^:private charge-secret true)

;; alias
(ns consumer (:require [live.editor :as price :refer [charge]]))
(price/charge 40)

;; file
(ns from.editor)
(defn load-result [] [(live.editor/charge 40) *file*])
(load-result)

;; fail-load
(ns partial.editor)
(def done 7)
(throw (ex-info "file stopped" {}))
(def forbidden 8)

;; check-load
[partial.editor/done (resolve 'partial.editor/forbidden) (str (ns-name *ns*))]

;; after-issue
5 (throw (ex-info "bad charge" {})) 6 [(ex-message *e) *1 *2]

;; read-issue
5 (missing ] (def never-reached true)

;; print-issue
(lazy-seq (throw (ex-info "cannot print" {}))) 77

;; conditionals
#?(:miriclj (+ 7 3) :default (+ 2 3))

;; hooks
(ns editor.tools)
(defn lookup [ns sym] {:where (str ns "/" sym)})
(defn complete [prefix ns options]
  [{:candidate prefix :ns (str ns) :extra (if (contains? (:extra-metadata options) :docs) 1 0)}])
(defn evaluate [form] (inc (eval form)))
(defn print-number [value target options] (binding [*out* target] (print (:label options) value)))
(defn print-default [value target] (binding [*out* target] (print "value" value)))
(defn catch-problem [failure] (binding [*out* *err*] (println "Caught" (ex-message failure))))
(ns user)

;; dynamic-hooks
(set! nrepl.middleware.completion/*complete-fn* editor.tools/complete)
(set! nrepl.middleware.lookup/*lookup-fn* editor.tools/lookup)
(set! nrepl.middleware.caught/*caught-fn* editor.tools/catch-problem)
(set! nrepl.middleware.print/*print-fn* editor.tools/print-default)

;; conveyed
(deref (future (binding [*out* *err*] (println "future Ω")) [(str (ns-name *ns*)) *file*]))

;; interrupt
(do (println "loop entered") (loop [n 0] (recur (inc n))))

;; asynchronous
(def release-print (promise))
(def late-message (future (deref release-print) (println "late Ω")))
:scheduled

;; release
(deliver release-print :done) (deref late-message) (println "now")

;; malformed-effect
(def should-never-run 123)
