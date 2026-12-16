(ns saved.quiet)
(defn hidden "Raise the supplied problem." [message]
  (throw (ex-info message {}))) ; hidden-source-marker
(defn ^:miriclj/native-disassembly listed [] 42)
(defn ^:miriclj/debug inspected [] 42)
