(ns miriclj.kondo.utils)

(ns miriclj.kondo.config
  (:require [miriclj.kondo.utils :as utils :refer [map-vals]]))

;; Only the bundled, validated default config is admitted. No external
;; configuration symbols need to be parsed or checked for qualification.
(defn- skip-args [config linter] (get-in config [:linters linter :skip-args]))

(ns clj-kondo.impl.namespace
  (:require [clj-kondo.impl.findings :as findings]
            [clj-kondo.impl.utils :refer [node->line]]
            [miriclj.kondo.utils :refer [export-ns-sym]]))

(ns miriclj.kondo.analysis
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clj-kondo.impl.analyzer :as analyzer]
            [clj-kondo.impl.config :refer [default-config]]
            [clj-kondo.impl.findings :as findings]
            [clj-kondo.impl.linters :as rules]
            [clj-kondo.impl.namespace :as namespace]
            [clj-kondo.impl.utils :refer [node->line]]
            [miriclj.kondo.utils :as utils :refer [assoc-some export-ns-sym linter-disabled? one-of]]
            [miriclj.kondo.config :as config]))

;; The scanner passes the original node kind to assert-vector.
(defn- tag [node] (:tag node))

;; Pinned rules

;; Scope analysis keeps source locations and binding identity in the LSP.
;; Only cross the language boundary for a candidate. The namespace rules
;; receive the subset of facts relevant to the particular occurrence.
(defn- with-ns [ctx owner data]
  (assoc ctx :namespaces
         (atom {:clj {:clj {owner (assoc data :name owner :lang :clj :base-lang :clj)}}})))

(defn check [[rule spelling detail fixed minimum]]
  (let [ctx {:lang :clj :base-lang :clj :config default-config
             :findings (atom []) :ignores (atom {})}]
    (case rule
      "binding"
      (lint-unused-bindings! ctx {:bindings #{{:name spelling}} :used-bindings #{}}
                             (config/unused-binding-excluded-config default-config))
      "require"
      (reg-unused-namespaces! ctx [(symbol spelling)]
                              (config/unused-namespace-excluded-config default-config))
      "refer"
      (let [s (symbol spelling)]
        (reg-unused-referred-vars! ctx {s {:name s :ns (symbol detail) :config default-config}} #{} #{}))
      "import"
      (lint-unused-imports! (with-ns ctx nil {:imports {(symbol spelling) detail} :used-imports #{}}))
      "private"
      (lint-unused-private-vars! (with-ns ctx detail {:vars {spelling {:name spelling :private true}}}))
      "private-call"
      (reg-private-call! ctx ctx {:private true} detail fixed spelling nil nil nil nil nil)
      "unresolved-symbol"
      (lint-unresolved-symbols! (with-ns ctx nil {:unresolved-symbols {spelling [{:name spelling}]}}))
      "unresolved-var"
      (lint-unresolved-vars! (with-ns ctx nil {:unresolved-vars {spelling [{:expr spelling}]}}))
      "duplicate"
      (namespace/lint-duplicate-requires! ctx #{(symbol detail)} [(symbol spelling)])
      "duplicate-refer"
      (lint-duplicate-refers! ctx [{:value detail} {:value spelling}])
      "alias"
      (namespace/lint-conflicting-aliases! ctx [{:ns fixed :as spelling} {:ns detail :as spelling}])
      "arity"
      (let [sizes (set fixed)]
        (when-not (analyzer/arity-match? sizes minimum detail)
          (findings/reg-finding! ctx {:type :invalid-arity
                                      :message (rules/arity-error nil spelling detail sizes minimum)})))
      "overload"
      (extract-arity-info ctx (map (fn [n] {:fixed-arity n}) detail))
      "parameter"
      (let [sym (symbol spelling) fn-dupes (atom #{(symbol detail)}) expr nil]
        ;; Parameter check
        )
      "case-quote"
      (let [dupe {:tag :quote}]
        ;; Quoted test
        )
      "case-duplicate"
      (let [s-dupe spelling seen-local #{detail} dupe nil]
        ;; Duplicate test
        )
      "if"
      (let [args (range detail) expr nil]
        ;; If argument count
        )
      "when"
      (let [expr nil]
        ;; Missing body
        )
      "try"
      (let [expr nil has-catch-or-finally? detail]
        ;; Missing clause
        )
      "let"
      (let [filename nil expr nil current-let '[clojure.core let]
            valid-bv-node {:children (range detail)}
            parent-let (when spelling current-let) let-parent parent-let]
        ;; Let check
        )
      "do"
      (let [filename nil expr {:children (range detail)}
            callstack ['[clojure.core do] (when spelling ['clojure.core (symbol spelling)])]]
        ;; Do check
        )
      "recur"
      (let [expr {:children (range detail)}
            ctx (assoc ctx :recur-arity (cond (= fixed "non-tail") {}
                                              fixed {:fixed-arity fixed}))]
        ;; Recur check
        )
      "unused"
      (lint-unused-value (assoc ctx :idx detail :len fixed :callstack [['clojure.core (symbol spelling)]]) nil)
      "not-fn" (reg-not-a-function! ctx nil spelling)
      "map" (lint-map-call! ctx detail nil)
      "set" (lint-set-call! ctx detail nil)
      "vector" (lint-vector-call! ctx detail nil)
      "symbol" (lint-symbol-call! ctx nil detail nil)
      "unary"
      (let [call {:resolved-ns 'clojure.core :name (symbol spelling) :arity 1}]
        (when-let [warning (or (lint-single-operand-comparison call) (lint-single-logical-operand call))]
          (findings/reg-finding! ctx warning)))
      "else" (rules/lint-missing-else-branch ctx {:children (range detail)})
      "binding-kind" (assert-vector ctx spelling {:tag (keyword detail)})
      "pair" (lint-two-forms-binding-vector! ctx spelling {:children (range detail)})
      "pairs" (lint-even-forms-bindings! ctx spelling {:children (range detail)}))
    (when-let [{:keys [level type message]} (first @(:findings ctx))]
      [(name level) (name type) message])))
