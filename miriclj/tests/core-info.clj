(ns core-info-check (:require [clojure.string :as s]))

;; The editor gets signatures and hover text from public Vars.
(let [public (ns-publics 'clojure.core)
      reader-args '([] [stream] [stream eof-error? eof-value]
                    [stream eof-error? eof-value recursive?] [opts stream])
      primitive-args '([size-or-seq] [size init-val-or-seq])
      signatures '{make-array ([type len] [type dim & more-dims])
                   into-array ([aseq] [type aseq])
                   aget ([array idx] [array idx & idxs])
                   aset ([array idx val] [array idx idx2 & idxv])
                   aset-int ([array idx val] [array idx idx2 & idxv])
                   read-line ([]) read-string ([s] [opts s])
                   load-file ([name]) load-reader ([rdr]) load-string ([s])
                   pr ([] [x] [x & more]) print ([& more]) printf ([fmt & args])
                   slurp ([f & opts]) spit ([f content & options])
                   require ([libspec & libspecs]) loaded-libs ([]) requiring-resolve ([sym])
                   alias ([alias namespace-sym]) find-keyword ([name] [ns name])
                   ns-map ([ns]) ns-unmap ([ns sym]) refer ([ns-sym & filters])
                   ns-resolve ([ns sym] [ns env sym]) intern ([ns name] [ns name val])}]
  (doseq [[name args] (merge signatures {'read reader-args 'read+string reader-args}
                             (zipmap '[boolean-array byte-array char-array short-array
                                       int-array long-array float-array double-array]
                                     (repeat primitive-args)))]
    (let [v (get public name) info (meta v)]
      (assert (and (var? v) (bound? v)) name)
      (assert (= args (:arglists info)) name)
      (assert (and (string? (:doc info)) (not (s/blank? (:doc info)))) name))))

;; Adding metadata must preserve the dynamic binding of pr.
(assert (:dynamic (meta #'pr)))

:info-passed
