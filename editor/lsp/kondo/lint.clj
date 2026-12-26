;; Check candidates from the existing editor tree. Keep findings in
;; clj-kondo's coordinates until the LSP converts them for this client.
(ns miriclj.kondo
  (:require [clj-kondo.impl.config :as config]
            [clj-kondo.impl.findings :as findings]
            [clj-kondo.impl.linters :as rules]
            [clj-kondo.impl.linters.keys :as keys]
            [clj-kondo.impl.parser :as parser]
            [clj-kondo.impl.rewrite-clj.reader :as reader]
            [clj-kondo.impl.rewrite-clj.node.seq :as node]))

;; Use the bundled core's actual signatures. Many primitives have no
;; :arglists. Leave those unknown instead of guessing from a JVM cache.
(defn- signature [args]
  (let [fixed (take-while #(not= '& %) args)]
    [(count fixed) (boolean (seq (drop (count fixed) args)))]))

;; Only inspect metadata in the build image. A running REPL can supply
;; arbitrary metadata, including lazy sequences and custom lookup methods.
(defmacro bundled-arities []
  (list 'quote
        (reduce-kv
         (fn [m sym v]
           (let [{:keys [arglists macro]} (meta v)]
             (if (or macro (empty? arglists))
               m
               (let [arities (map signature arglists)]
                 (assoc m sym [(set (map first (remove second arities)))
                               (some (fn [[n more?]] (when more? n)) arities)])))))
         {} (ns-publics 'clojure.core))))

(def core-arities (bundled-arities))

;; Only the selected key or condition needs a rewrite-clj node. The
;; editor supplies its original location, including multi-line spans.
(defn- located [[row col end-row end-col text]]
  (let [n (if text (first (:children (parser/parse-string text))) (node/list-node []))]
    (with-meta n {:row row :col col :end-row end-row :end-col end-col})))

(defn- check [ctx [kind site data]]
  (case kind
    ":map" (keys/lint-map-keys ctx (node/map-node
                                   (mapv #(when % (located %)) data)))
    ":set" (keys/lint-set ctx (node/set-node (mapv located data)))
    ":cond" (rules/lint-cond ctx
             (assoc (located site) :children (cons nil (mapv #(when % (located %)) data))))
    nil))

(defn lint-candidates [filename work]
  (let [ctx {:lang :clj :base-lang :clj :filename filename
             :findings (atom []) :ignores (atom {}) :config config/default-config}]
    (binding [reader/*reader-exceptions* (atom [])]
      (doseq [item work] (check ctx item))
      (when (empty? @reader/*reader-exceptions*)
        (mapv (fn [{:keys [row col end-row end-col level type message]}]
                [row col end-row end-col (name level) (name type) message])
              (sort-by (juxt :row :col) @(:findings ctx)))))))
