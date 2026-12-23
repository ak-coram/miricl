(ns miriclj.threads)

(defmacro without-interrupts [& body]
  `(miriclj.internal/call-without-interrupts (fn [] ~@body)))

(defn make-lock [& {:keys [name]}]
  (miriclj.internal/make-lock false name))

(defn make-recursive-lock [& {:keys [name]}]
  (miriclj.internal/make-lock true name))

(defn acquire-lock
  ([lock] (miriclj.internal/acquire-lock false lock true nil))
  ([lock & {:keys [wait timeout] :or {wait true}}]
   (miriclj.internal/acquire-lock false lock wait timeout)))

(defn acquire-recursive-lock
  ([lock] (miriclj.internal/acquire-lock true lock true nil))
  ([lock & {:keys [wait timeout] :or {wait true}}]
   (miriclj.internal/acquire-lock true lock wait timeout)))

(defn release-lock [lock] (miriclj.internal/release-lock false lock))
(defn release-recursive-lock [lock] (miriclj.internal/release-lock true lock))

(defmacro with-lock-held [[lock & opts] & body]
  `(let [l# ~lock]
     (when (acquire-lock l# ~@opts)
       (try ~@body (finally (release-lock l#))))))

(defmacro with-recursive-lock-held [[lock & opts] & body]
  `(let [l# ~lock]
     (when (acquire-recursive-lock l# ~@opts)
       (try ~@body (finally (release-recursive-lock l#))))))
