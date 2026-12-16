;; See client.org for the offline stock client and the three transport checks.
(require '[nrepl.core :as repl]
         '[nrepl.transport :as transport])

(defn receive [socket id]
  (let [reply (transport/recv socket 15000)]
    (assert reply (str "Timed out waiting for " id))
    (assert (= (:id reply) id) (str "Wrong response id in " reply))
    reply))

(defn complete [socket id]
  (loop [messages []]
    (let [reply (receive socket id)
          replies (conj messages reply)]
      (if (some #{"done"} (:status reply)) replies (recur replies)))))

(defn send-req [socket id message]
  (transport/send socket (assoc message :id id))
  (complete socket id))

(defn values-in [replies]
  (vec (keep :value replies)))

(with-open [socket (repl/connect :host "127.0.0.1" :port (Integer/parseInt (first *command-line-args*)))]
  (let [description (first (send-req socket "hello" {:op "describe"}))
        a (:new-session (first (send-req socket "a" {:op "clone"})))
        b (:new-session (first (send-req socket "b" {:op "clone"})))]
    (assert (contains? (:ops description) :eval) (str description))
    (assert (and (string? a) (string? b) (not= a b)))
    (try
      (assert (= ["40" "42"] (values-in (send-req socket "multiple" {:op "eval" :session a :code "40 (+ *1 2)"}))))
      (assert (= ["nil"] (values-in (send-req socket "isolated" {:op "eval" :session b :code "*1"}))))
      (assert (= ["42"] (values-in (send-req socket "file" {:op "load-file" :session b
                                                            :file-path "stock-client.clj" :file-name "stock-client.clj"
                                                            :file "(ns stock-check) (defn answer [] 42) (answer)"}))))
      (assert (= ["42"] (values-in (send-req socket "shared" {:op "eval" :session a :code "(stock-check/answer)"}))))
      (transport/send socket {:id "input" :op "eval" :session a :code "(read-line)"})
      (assert (some #{"need-input"} (:status (receive socket "input"))))
      (transport/send socket {:id "supply" :op "stdin" :session a :stdin "λ 😀\n"})
      ;; The acknowledgement and result have separate IDs, and may interleave.
      (let [replies (loop [done #{} messages []]
                      (if (= #{"input" "supply"} done)
                        messages
                        (let [r (transport/recv socket 15000)]
                          (assert (#{"input" "supply"} (:id r)) (str r))
                          (recur (if (some #{"done"} (:status r)) (conj done (:id r)) done)
                                 (conj messages r)))))]
        (assert (= ["\"λ 😀\""] (values-in replies))))
      (transport/send socket {:id "busy" :op "eval" :session a
                              :code "(do (println \"started\") (loop [] (recur)))"})
      (assert (re-find #"started" (:out (receive socket "busy"))))
      (transport/send socket {:id "stop" :op "interrupt" :session a :interrupt-id "busy"})
      (assert (some #{"interrupted"} (:status (last (complete socket "busy")))))
      (complete socket "stop")
      (assert (= ["42"] (values-in (send-req socket "ready" {:op "eval" :session a :code "(+ 20 22)"}))))
      (finally
        (doseq [id [a b]]
          (assert (some #{"session-closed"}
                        (:status (first (send-req socket "close" {:op "close" :session id}))))))))))
(println "Stock nREPL client verified evaluation, sessions, load-file, input and interrupt.")
(shutdown-agents)
