(ns saved.locations)

(defmacro discard-input [_] 42)
(defn redacted [] (discard-input "discarded-source-marker"))

;; Count positions in decoded characters, including the supplementary one.
(def label "😀") (defn multi "Pick the first value." ([x] x) ([x y] x))

(defn ordinary []
  (throw (ex-info "Ordinary" {}))) ; ordinary-source-marker

(defn ^:miriclj/debug inspected []
  (throw (ex-info "Inspected" {}))) ; inspected-source-marker

(defn ^:miriclj/native-disassembly listed []
  (throw (ex-info "Listed" {}))) ; listed-source-marker

(defn local []
  ^:miriclj/debug (throw (ex-info "Local" {}))) ; local-source-marker

(defmacro emit-throw []
  (list 'if true (list 'throw (list 'ex-info "Generated" {})) nil))
(defn ^:miriclj/debug emitted [] (emit-throw))

(ns ^:miriclj/debug saved.locations)
(defn inherited []
  (throw (ex-info "Inherited" {}))) ; inherited-source-marker

(defn ^{:miriclj/debug false} cleared []
  (throw (ex-info "Cleared" {}))) ; cleared-source-marker

(defn mixed [flag]
  (if flag (throw (ex-info "Enabled" {})) ^{:miriclj/debug false} (throw (ex-info "Disabled" {}))))

(ns ^{:miriclj/debug false} saved.locations)
