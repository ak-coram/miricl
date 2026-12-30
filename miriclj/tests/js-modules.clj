;; discovery
#!/usr/bin/env miriclj
; (ns skipped (:require ["comment"]))
(ns first.file
  (:require [clojure.string :as text]
            #_["discarded"]
            ["react" :as r]
            #?@(:other [["another-runtime"]] :miriclj [["react-dom/client" :as dom]])))
::text/keyword
(throw (ex-info "Preparation must not evaluate application code" {}))
'(ns data (:require ["quoted"]))
"(ns data (:require [\"string\"]))"
#unknown/tag (ns data (:require ["tagged"]))
(do (clojure.core/ns second.file (:require "./local.mjs" ["react"])))
(require '["node:path" :as path])

;; malformed
(ns bad (:require ["@sample/tools/client" :refer ["wrong"]]))

;; empty-module
(ns bad (:require [""]))

;; reserved
(ns bad (:require ["@sample/tools/client" :as js]))

;; qualified
(ns bad (:require ["@sample/tools/client" :refer [bad/name]]))

;; incomplete
(ns bad (:require ["@sample/tools/client" :as]))

;; duplicate
(ns bad (:require ["@sample/tools/client" :as r :as s]))

;; async-arg-vector
(defn invalid-async ^:async [x] x)

;; async-mixed-arities
(fn ([] 0) (^:async [x] x))

;; async-list
^:async (fn [x] x)

;; async-await-arity
(^:async fn [x] (await x x))

;; await-outside
(await (.resolve js/Promise 42))

;; js-await-core
(let [wait js-await
      p (js/Promise.resolve 42)]
  [(js-await p) (clojure.core/js-await p) (wait p)
   (let [js-await dec] (js-await 3))
   (try (js-await) false (catch :default _ true))
   (try (js-await p p) false (catch :default _ true))])

;; js-await-repl
(js-await (sample.logic/plus-two 40))

;; invalid-arguments
[(try (miriclj/js-exports :wrong) false (catch :default _ true))
 (try (miriclj/js-module) false (catch :default _ true))
 (try (miriclj/js-bundle-modules "/missing.js.gz") false (catch :default _ true))]

;; missing-module
(ns missing (:require ["@sample/tools/absent" :as r]))

;; missing-refer
(ns missing (:require ["@sample/tools/client" :refer [absent]]))

;; missing-export
r/absent

;; definitions
(ns ^:miriclj/direct-linking sample.logic
  (:require [clojure.string :as text :refer [upper-case]]
            ["@sample/tools/client" :as r :refer [useState inc costly Problem] :default greeting]))

(defn values-now [n]
  [(r/useState n) (useState n) (inc n) r/number])

(defn active-receiver [event]
  (this-as self (if (undefined? self) event (.-id self))))

(defmacro use-it [x] `(r/useState ~x))

(ns sample.consumer (:require [sample.logic :refer [use-it]]))
(defn via-macro [n] (use-it n))

(ns sample.logic)

;; async-definitions
(defn ^:async plus-two [n]
  (+ 2 (await (.resolve js/Promise n))))

(defn ^:async add-offset [p]
  (this-as self
    (let [n (await p)]
      (+ n (.-offset self)))))

(defn ^:async plus-many
  ([] 42)
  ([n] (await (plus-two n)))
  ([x y & more] (+ (await x) (await y) (reduce + 0 more))))

(defn ^:async reject-with [reason]
  (await (.reject js/Promise reason)))

(defn ^:async pass-through [p]
  (try p (catch :default e 0)))

(defn ^:async mark-start [observer p]
  (observer "start")
  (let [n (await p)]
    (observer "finish")
    n))

(defn ^:async ordered-call [obj]
  (await (.add (.-target obj) (await (.argument obj)))))

;; async-text
(let [f (^:async fn [n]
          (try
            (await (r/slice n))
            (catch js/TypeError e "invalid")))]
  [(js-await (f 1)) (js-await (f 2)) (count "😀") (int (first "😀"))])

;; promise-chain
;; The scheduler can yield between method calls. Arm the whole chain
;; before starting it so its intentional rejection always has a handler.
(let [start (atom nil)
      finished (atom false)
      p (-> (js/Promise. (fn [resolve _] (reset! start resolve)))
            (.then plus-two)
            (.then (fn [x] (js/Promise.reject x)))
            (.catch (fn [x] (+ x 1)))
            (.finally (fn [] (reset! finished true))))]
  (@start 40)
  [(js-await p) @finished])

;; async-interop
(let [p (.resolve js/Promise 40)
      host #js {:offset 3 :add add-offset}
      f (^:async fn [x] (+ 4 (await x)))
      named (fn ^:async compute [x] (+ 5 (await x)))
      outer (^:async fn [x]
              (let [inner (^:async fn [y] (+ (await y) (await x)))]
                (await (inner 6))))]
  [(js-await p)
   (js-await (plus-two p))
   (js-await (.add host p))
   (js-await (f p))
   (js-await (named p))
   (js-await (outer p))
   (js-await (plus-many))
   (js-await (plus-many 41))
   (js-await (plus-many p 1 2 3))
   (js-await (r/notify plus-two))
   (js-await (.then p plus-two))])

;; async-errors
(let [events (atom [])
      reason (js/Error. "expected")
      guarded (^:async fn []
                (try
                  (await (.reject js/Promise reason))
                  (catch js/Error e
                    (swap! events conj (identical? e reason))
                    (await (plus-two 40)))
                  (finally
                    (swap! events conj (await (.resolve js/Promise "clean"))))))
      cause (^:async fn []
              (try (await (reject-with reason))
                   (catch :default e (identical? reason (ex-cause e)))))]
  [(js-await (guarded)) @events
   (js-await (cause))
   (js-await (plus-two 41))])

;; async-scope
(let [a (agent 40)
      f (^:async fn []
          (send a clojure.core/inc)
          (when (nil? (clojure.core/await a))
            (send a clojure.core/inc)
            (when (nil? ((fn [] (await a))))
              (+ (await (.resolve js/Promise @a))
                 (let [await dec] (await 1))))))
      shadow (^:async fn [await] (await 40))]
  [(js-await (f))
   (js-await (shadow clojure.core/inc))
   (do (send a clojure.core/inc) (await a) @a)])

;; interop
[(= 1 (let [useState dec] (useState 2)))
 (= 3 (let [inc clojure.core/inc] (inc 2)))
 (= "ORANGES" (upper-case (text/trim " oranges ")))
 (undefined? r/missingValue)
 (= "export" r/default greeting)
 (= "A" r/Case)
 (= "b" r/case)
 (= 7 (.-number (r/Box. 7)))
 (= 8 (.-number (new r/Box 8)))
 (= 10 (r/notify (fn [n] (+ n 2))))
 (= "detached" (r/method))
 (= "receiver" (.method r))
 (try (r/fail) false (catch :default _ true))
 (identical? r (miriclj/js-module "@sample/tools/client"))
 (= "export" (miriclj/js-export "@sample/tools/client" "default"))
 (= "spaced" (miriclj/js-export "@sample/tools/client" "two words"))
 (= ["@sample/tools/client"] (miriclj/js-modules))
 (some? (some #{"useState"} (miriclj/js-exports "@sample/tools/client")))
 (= "undefined" (:kind (miriclj/js-describe-export "@sample/tools/client" "missingValue")))
 (nil? (miriclj/js-describe-export "@sample/tools/client" "absent"))]

;; observe
[(values-now 3) (sample.consumer/via-macro 3)]

;; getter
costly

;; explicit
(require '["@sample/tools/client" :as again :refer [notify] :default greet])
[(identical? r again) (= "export" greet) (= 9 (notify clojure.core/inc))]

;; subclass
(let [add (fn [n] (this-as self (+ (.-value self) n)))
      obj #js {:value 40 :add add}
      Base r/Box
      Derived (miriclj/js-subclass Base
                "constructor" (fn [n] (this-as self (set! (.-offset self) (+ n 2))))
                "sum" (fn [k] (this-as self (+ (.readValue self) (.-offset self) k))))
      box (new Derived 3)
      Scores (miriclj/js-subclass js/Map
               "constructor" (fn [] (this-as self (.set self "start" 40)))
               "read" js/Map.prototype.get
               "add" (fn [n] (this-as self (+ (.get self "start") n))))]
  [(identical? (.-add obj) (.-add #js {:add add}))
   (= 42 (.add obj 2) (.add (new Scores) 2))
   (= 40 (.read (new Scores) "start"))
   (instance? Derived box)
   (instance? r/Box box)
   (not (instance? Derived (new r/Box 3)))
   (= 3 (.readValue box))
   (= 10 (.sum box 2))
   (= 6 (.sum (new Derived 1) 2))])

;; receivers
(let [current (fn [] (this-as self self))
      detached (fn [] (undefined? (current)))
      nested (fn [other]
               (this-as outer
                 (and (identical? other (.current other))
                      (this-as inner (identical? outer inner))
                      (detached))))
      capture (fn [] (this-as self (fn [] (.-id self))))
      repeated (fn [n] (if (pos? n) (recur (dec n)) (this-as self (.-id self))))
      guarded (fn [] (try (this-as self (.-id self)) (catch :default _ false)))
      ;; The fixed arity wins the tie. Only the variadic body requests a receiver.
      multiple (fn ([x & more] (this-as self (+ (.-id self) x (count more))))
                   ([] (detached))
                   ([x] (and (detached) (clojure.core/inc x))))
      broken (fn [] (this-as self (throw (js/Error. (.-id self)))))
      host #js {:id 40 :current current :nested nested :capture capture
                :again repeated :guarded guarded :multiple multiple :broken broken}
      other #js {:id 2 :current current}]
  [(identical? host (.current host))
   (undefined? ((.-current other)))
   (undefined? (current))
   (.nested host other)
   (= 40 ((.capture host)) (.again host 2) (.guarded host))
   (.multiple host)
   (= 42 (.multiple host 41) (.multiple host 1 7))
   (try (.broken host) false (catch :default _ (detached)))
   (undefined? (this-as self self))])

;; exceptions
(def UserProblem (miriclj/js-subclass js/Error))
(let [problem (r/Problem. "test")
      LocalProblem UserProblem
      local (LocalProblem. "local")]
  [(try (throw problem) false (catch r/Problem e (identical? e problem)))
   (try (throw problem) false (catch Problem e (instance? Problem e)))
   (try (throw problem) false (catch :default e (identical? (ex-cause e) problem)))
   (try (throw problem) false (catch js/TypeError e false)
        (catch js/Error e (= "test" (.-message e))))
   (try (throw local) false (catch UserProblem e (identical? local e)))
   (try (throw local) false (catch r/Problem e false) (catch LocalProblem e (identical? local e)))
   (let [ExceptionInfo js/Error]
     (try (throw (ex-info "original" {})) false
          (catch ExceptionInfo e (= "original" (ex-message e)))))
   (try js/miricljMissingGlobal false (catch r/costly e false)
        (catch :default e (nil? (ex-cause e))))
   (try (throw (ex-info "Clojure failure" {})) false
        (catch r/costly e false) (catch js/Error e false)
        (catch ExceptionInfo e (= "Clojure failure" (ex-message e))))
   (try (r/fail) false (catch js/Error e (= "module failure" (.-message e))))])

;; release-class
(def UserProblem nil)

;; malformed-subclass
[(try (miriclj/js-subclass 1) false (catch :default _ true))
 (try (miriclj/js-subclass r/Box "add") false (catch :default _ true))
 (try (miriclj/js-subclass r/Box :add identity) false (catch :default _ true))
 (try (miriclj/js-subclass r/Box "add" 42) false (catch :default _ true))
 (try (miriclj/js-subclass r/Box "add" identity "add" identity) false (catch :default _ true))]

;; unavailable
(require '["node:miriclj-missing" :as path])

;; malformed-default
(require '["node:path" :default "spelling"])

;; host
[(miriclj/host-kind) (miriclj/node?) (miriclj/browser?) (miriclj/wasi?)]

;; node
(require '["node:path" :as path :refer [basename] :default paths])
[(= "demo.clj" (path/basename "app/demo.clj") (basename "app/demo.clj")
               (.basename paths "app/demo.clj"))
 (identical? path (miriclj/js-module "node:path"))]

;; available
[(some? (some #{"node:path"} (miriclj/js-available-modules)))
 (some? (some #{"node:path"} (miriclj/js-modules)))]

;; required
(require '["__prefix__" :as path])

;; static
(ns example (:require ["__prefix__" :as path]))

;; installed
(require '["@sample/local" :as installed])
[(installed/default 41) installed/reads]

;; alias-method
(__prefix__ r 10)

;; hidden-alias
(let [{:keys [r]} (r/costly)] (__prefix__ r))

;; alias-accessor
(__prefix__ r/costly)

;; constructor
(__prefix__ (r/Box. (r/costly)))

;; local-constructor
(let [Box r/Box] (__prefix__ (new Box (r/costly))))

;; hidden-constructor
(let [Box r/Box] (fn [Box] (__prefix__ (Box.))))

;; global
(__prefix__ js/miricljExample)

;; root
(def sample-receiver js/miricljExample)

;; release
(def sample-receiver nil)

;; stored
(__prefix__ sample-receiver)

;; shadowed
(fn [sample-receiver] (__prefix__ sample-receiver))

;; destructured
(clojure.core/let [[{:keys [sample-receiver] :or {sample-receiver (r/costly)}}] []]
  (__prefix__ sample-receiver))

;; multi-arity
(defn foo ([] nil) ([sample-receiver] (__prefix__ sample-receiver)))

;; local-function
(letfn [(f [] (__prefix__ sample-receiver)) (sample-receiver [] (r/costly))] (f))

;; if-shadowed
(if-let [sample-receiver (r/costly)] (__prefix__ sample-receiver) nil)

;; if-outer
(if-let [sample-receiver (r/costly)] nil (__prefix__ sample-receiver))

;; hidden-this
(fn [] (this-as sample-receiver (__prefix__ sample-receiver)))

;; hidden-exception
(try (r/costly) (catch :default sample-receiver (__prefix__ sample-receiver)))

;; loop-local
(loop [sample-receiver js/miricljExample]
  (if (r/costly) (recur nil) (__prefix__ sample-receiver)))

;; chained
(let [obj js/miricljExample field (.-data obj)] (__prefix__ field))

;; hint
(fn [^js/String name] (__prefix__ name))

;; field
(__prefix__ (.-data js/miricljExample))

;; side-effect
(__prefix__ (do (r/notify js/miricljExample.call) js/Math))

;; malicious
(__prefix__ #=(r/notify js/miricljExample.call))

;; malformed-context
(__prefix__ (js/URL.

;; wasi
(when (empty? (miriclj/js-available-modules)) (try (require '["node:path"]) :unexpected-js-result (catch :default e :no-javascript-modules)))

;; wasi-await
(try (js-await 42) :unexpected-js-result (catch :default _ :no-js-await))

;; wasi-pp
(try (js-pprint 42) :unexpected-js-result (catch :default _ :no-js-printer))

;; inspect
[(miriclj/js-bundle-modules "/test.js.gz")
 (some? (some #{"./test.mjs"} (miriclj/js-modules)))]

;; install
(miriclj/load-js-bundle "/test.js.gz")

;; answer
(require '["./test.mjs" :refer [answer]])
(answer)

;; load-module
(let [tool (miriclj/load-js-module "tool" "/test.mjs")]
  (identical? tool (miriclj/js-module "tool")))

;; use-module
(require '["tool" :as tool])
[(tool/compute 2) (do (tool/change 4) (tool/compute 2))]

;; start
(miriclj/load-library "/nrepl.wasm")
(def editor (nrepl.server/start-server :port @PORT@))

;; stop
(nrepl.server/stop-server editor)
