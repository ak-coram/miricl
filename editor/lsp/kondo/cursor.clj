(ns clj-kondo.impl.toolsreader.v1v2v2.clojure.tools.reader.reader-types
  (:require [clojure.string :as str]))

(defn input [text]
  (string-cursor (-> text (str/replace "\r\n" "\n") (str/replace "\r" "\n"))))
