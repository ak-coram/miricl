(ns clj-kondo.impl.utils
  (:require [clojure.set :as set] [clj-kondo.impl.rewrite-clj.parser :as p]
            [clj-kondo.impl.rewrite-clj.node.protocols :as node]
            [clj-kondo.impl.rewrite-clj.node.seq :as seq]
            [clj-kondo.impl.rewrite-clj.node.token :as token]))
(def parse-string p/parse-string)
(def sexpr node/sexpr)
(def list-node seq/list-node)
(def vector-node seq/vector-node)
(def token-node token/token-node)
