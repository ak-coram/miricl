(ns clj-kondo.impl.linters
  (:require [clojure.string :as str]
            [clj-kondo.impl.findings :as findings]
            [clj-kondo.impl.utils :refer [constant? node->line]]))
