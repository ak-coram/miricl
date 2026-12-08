;; java -cp CLJ_CLASSPATH clojure.main miriclj-jvm.clj CASE.clj BATCH.clj
(load-file (first *command-line-args*))
(println "COLD" (bench-check (bench-run)))
(flush)

(defn bench-clock [] (System/nanoTime))
(load-file (second *command-line-args*))
(println "READY" (bench-resolution) (clojure-version) (System/getProperty "java.version"))
(flush)

(loop []
  (when-let [line (read-line)]
    (println "BATCH" (bench-sample (Long/parseLong line)))
    (flush)
    (recur)))
