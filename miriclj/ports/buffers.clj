;; The channel owns the buffer and holds its lock while updating it.
(defmacro dequeue! [buf]
  `(let [q# ~buf]
     (when (empty? q#) (throw (ex-info "Cannot remove from an empty buffer" {})))
     (set! ~buf (pop q#))
     (peek q#)))

(defmacro enqueue! [buf item]
  `(set! ~buf (conj ~buf ~item)))
