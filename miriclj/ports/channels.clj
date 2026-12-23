;; A handler shared by several alts operations must win at most once.
;; The channel lock protects the queues, not a choice on another channel.
(defn- commit! [handler]
  (.lock handler)
  (try
    (when (impl/active? handler) (impl/commit handler))
    (finally (.unlock handler))))

(defn- commit-pair! [handler other]
  (let [a (impl/lock-id handler) b (impl/lock-id other)
        [left right] (if (< a b) [handler other] [other handler])]
    ;; Never satisfy a choice with another arm of that same choice.
    (when-not (and (pos? a) (= a b))
      (.lock left)
      (try
        (.lock right)
        (try
          (when (and (impl/active? handler) (impl/active? other))
            (impl/commit handler)
            (impl/commit other))
          (finally (.unlock right)))
        (finally (.unlock left))))))

;; Each entry is [handler value], with nil for a take. Discard cancelled
;; choices at the front and compact the whole queue before enforcing its
;; bound. Ordinary puts never scan the queue of other writers.
(defn- pending [q]
  (loop []
    (when-let [entry (peek @q)]
      (if (impl/active? (first entry))
        entry
        (do (vreset! q (pop @q)) (recur))))))

(defn- park! [q handler val]
  (when (and (impl/blockable? handler) (impl/active? handler))
    (pending q)
    (when (>= (count @q) impl/MAX-QUEUE-SIZE)
      (vreset! q (into #queue [] (filter #(impl/active? (first %))) @q))
      (assert (< (count @q) impl/MAX-QUEUE-SIZE)
              (str "No more than " impl/MAX-QUEUE-SIZE " pending "
                   (if (nil? val) "takes" "puts") " are allowed on a single channel.")))
    (vreset! q (conj @q [handler val])))
  nil)

(defn- claim! [q handler]
  (loop []
    (when-let [[other val] (pending q)]
      (if-let [cb (if handler (commit-pair! handler other) (commit! other))]
        (do (vreset! q (pop @q)) [cb val])
        (when-not (impl/active? other) (recur))))))

;; A JS timer can interrupt a green thread and reenter its recursive lock.
;; Keep matching and parking atomic, then dispatch outside both scopes.
(defmacro with-channel [mutex callbacks & body]
  `(let [~callbacks (volatile! [])
         result# (threads/with-recursive-lock-held [~mutex]
                   (threads/without-interrupts ~@body))]
     (doseq [f# (deref ~callbacks)] (dispatch/run f#))
     result#))

(defn- notify! [callbacks cb val]
  (vreset! callbacks (conj @callbacks (appm cb val))))

(defn- serve! [takes buf callbacks closing?]
  (loop []
    (let [available (and buf (pos? (count buf)))]
      (when (or available closing?)
        (when-let [[cb] (claim! takes nil)]
          (notify! callbacks cb (when available (impl/remove! buf)))
          (recur))))))

(defn- finish! [closed takes buf add! callbacks]
  (vreset! closed :closed)
  (when buf (add! buf))
  (serve! takes buf callbacks true)
  (when buf (impl/close-buf! buf)))

(defn- accept! [val puts takes buf closed add! callbacks]
  (if (reduced? (add! buf val))
    (do
      ;; A terminating transducer releases already parked putters.
      (loop []
        (when-let [[cb] (claim! puts nil)]
          (notify! callbacks cb true)
          (recur)))
      (finish! closed takes buf add! callbacks))
    (serve! takes buf callbacks false)))

(deftype ManyToManyChannel [takes puts buf closed mutex add!]
  impl/WritePort
  (put! [_ val handler]
    (when (nil? val)
      (throw (ex-info "Can't put nil on channel" {})))
    (with-channel mutex callbacks
      (cond
        @closed (when (commit! handler) (box false))
        buf (if (impl/full? buf)
              (park! puts handler val)
              (when (commit! handler)
                (accept! val puts takes buf closed add! callbacks)
                (box true)))
        :else (if-let [[cb] (claim! takes handler)]
                (do (notify! callbacks cb val) (box true))
                (park! puts handler val)))))

  impl/ReadPort
  (take! [_ handler]
    (with-channel mutex callbacks
      (cond
        (and buf (pos? (count buf)))
        (when (commit! handler)
          (let [val (impl/remove! buf)]
            ;; Filtering may free several writers, and expansion may
            ;; fill the buffer with more than its nominal capacity.
            (loop []
              (when-not (impl/full? buf)
                (when-let [[cb item] (claim! puts nil)]
                  (notify! callbacks cb true)
                  (accept! item puts takes buf closed add! callbacks)
                  (recur))))
            (when (and (= :closing @closed) (not (pending puts)))
              (finish! closed takes buf add! callbacks))
            (box val)))
        :else
        (if-let [[cb item] (claim! puts handler)]
          (do (notify! callbacks cb true) (box item))
          (if @closed
            (when (commit! handler) (box nil))
            (park! takes handler nil))))))

  impl/Channel
  (closed? [_] (boolean @closed))
  (close! [_]
    (with-channel mutex callbacks
      (when-not @closed
        ;; A close preserves pending puts. Complete the transducer once,
        ;; after the last of those inputs has reached the buffer.
        (if (and buf (pending puts))
          (vreset! closed :closing)
          (finish! closed takes buf add! callbacks)))
      nil)))

(defn- make-channel [buf add!]
  (ManyToManyChannel. (volatile! #queue []) (volatile! #queue []) buf
                      (volatile! nil) (threads/make-recursive-lock) add!))
