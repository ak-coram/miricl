(ns project-check
  (:require [lib-one.best-name :as b :refer [choice]]
            [lib-one.priority :as p]))

(assert (= :clj p/choice))
(assert (= [:shared :exact] choice))
(assert (= 42 (b/replace 41)))
(assert (= "shared/lib-one/best-name.clj" b/file))
(assert (= 'project-check (ns-name *ns*)))
(assert (= (find-ns 'lib-one.best-name) (get (ns-aliases *ns*) 'b)))
(assert (= (find-var 'lib-one.best-name/choice) (get (ns-refers *ns*) 'choice)))
(assert (= (find-var 'lib-one.best-name/choice) (get (ns-map *ns*) 'choice)))
(assert (contains? (loaded-libs) 'lib-one.fallback-name))
(assert (not (contains? (ns-publics 'lib-one.best-name) 'hidden)))
(assert (= :example/item (find-keyword "example" "item")))

(alias 'again 'lib-one.best-name)
(assert (= 4 (again/replace 3)))
(ns-unalias *ns* 'again)
(assert (not (contains? (ns-aliases *ns*) 'again)))
(ns-unmap *ns* 'choice)
(assert (not (contains? (ns-refers *ns*) 'choice)))
(assert (= 42 (deref (requiring-resolve 'other.unique/target))))
(assert (try (require 'other.does-not-exist) false (catch Exception _ true)))
(assert (try (require '[lib-one.best-name :as missing :refer [oops]]) false (catch Exception _ true)))
(assert (not (contains? (ns-aliases *ns*) 'missing)))
(assert (try (require '[lib-one.best-name :refer [hidden]]) false (catch Exception _ true)))
(assert (try (require 'other.loop) false (catch Exception _ true)))
(assert (try (require 'other.missing) false (catch Exception _ true)))
(assert (not (contains? (loaded-libs) 'other.missing)))
(assert (try (requiring-resolve 'other.retry/answer) false (catch Exception _ true)))
(assert (not (contains? (loaded-libs) 'other.retry)))
(assert (= 2 (deref (requiring-resolve 'other.retry/answer))))
(assert (= 2 (deref (requiring-resolve 'other.retry/answer))))
(assert (= :done (load-string "(ns another.ns) :done")))
(assert (= 'project-check (ns-name *ns*)))

;; A literal :use and a runtime use both require the namespace and
;; refer public Vars while preserving the original Var identity.
(ns project-use
  (:use [helpers.public :as h :only [advance twice spare]
         :exclude [spare] :rename {advance successor}]))
(assert (contains? (loaded-libs) 'helpers.public))
(assert (= 42 (successor 41) (h/advance 41) (twice 21)))
(assert (identical? #'successor #'h/advance))
(assert (= nil (resolve 'advance) (resolve 'spare) (resolve 'secret)))
(assert (nil? (use 'helpers.public
                   '[lib-one.best-name :as best :only [replace choice]
                     :exclude [choice] :rename {replace step}])))
(assert (= 42 (advance 41) (step 41) (best/replace 41)))
(assert (= :spare spare))
(assert (= nil (resolve 'secret) (resolve 'choice)))
(doseq [spec ['[lib-one.best-name :as bad :only [choice hidden]]
              '[lib-one.priority :only [missing]]
              '[lib-one.priority :only [choice] :only [choice]]
              '[lib-one.priority :rename {choice other/ns}]
              '["not-a-clojure-namespace"]]]
  (assert (try (use spec) false (catch Exception _ true))))
(assert (try (use '[lib-one.priority :only [choice]]
                  '[lib-one.best-name :only [choice]])
             false (catch Exception _ true)))
(assert (nil? (resolve 'choice)))
(assert (not (contains? (ns-aliases *ns*) 'bad)))
(use '[lib-one.priority :only [choice]])
(assert (= :clj choice))

;; A relative load starts in the current namespace's directory. The
;; leading slash starts at a classpath root. Explicit loads run again.
(ns project-check.resources)
(def events (atom []))
(assert (nil? (load)))
(binding [*file* "caller.clj"]
  (assert (nil? (load "record-item" "/helpers/record" "record-item")))
  (assert (= "caller.clj" *file*)))
(assert (= 'project-check.resources (ns-name *ns*)))
(assert (= [["src/project_check/record-item.cljc" 'project-check.resources]
            ["shared/helpers/record.cljs" 'helpers.record]
            ["src/project_check/record-item.cljc" 'project-check.resources]]
           @events))
(doseq [path [nil 42 "" "/" "//helpers/record" "../other/unique"
              "foo/../record-item" "x\\y" "foo*" "missing" "cycle"]]
  (assert (try (load path) false (catch Exception _ true))))
(assert (nil? (load "record-item")))
(assert (= 4 (count @events)))
(assert (= 5 (count (load-file "src/project_check/record-item.cljc"))))
(assert (= 'project-check.resources (ns-name *ns*)))
(ns project-check)
:project-passed
