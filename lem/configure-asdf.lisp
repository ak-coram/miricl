;;; Configure the guest registry once the ASDF installer has loaded.
(asdf:initialize-source-registry
 '(:source-registry
   (:tree "/deps/") (:tree "/lem/")
   (:tree "/lem-browser-frontend/") (:tree "/lem-browser-lisp-mode/")
   :ignore-inherited-configuration))
(asdf:initialize-output-translations
 '(:output-translations (t "/cache/") :ignore-inherited-configuration))

(dolist (file '("/deps/anaphora/anaphora.asd"
                "/deps/bt-semaphore/bt-semaphore.asd"
                "/deps/inquisitor/inquisitor.asd"
                "/deps/micros/micros.asd"
                "/deps/queues/queues.asd"
                "/deps/queues/queues.simple-queue.asd"
                "/deps/queues/queues.simple-cqueue.asd"
                "/deps/split-sequence/split-sequence.asd"
                "/deps/trivial-types/trivial-types.asd"
                "/deps/yason/yason.asd"
                "/deps/cl-ppcre/cl-ppcre-unicode.asd"
                "/deps/closer-mop/closer-mop.asd"
                "/deps/miricl-environment/miricl-environment.asd"
                "/deps/trivial-cltl2/trivial-cltl2.asd"
                "/deps/miricl-gray/miricl-gray.asd"
                "/deps/miricl-ide-mop/miricl-ide-mop.asd"
                "/deps/miricl-ide-services/miricl-ide-services.asd"
                "/lem/lem-browser.asd"
                "/lem-browser-frontend/lem-browser-frontend.asd"
                "/lem-browser-lisp-mode/lem-browser-lisp-mode.asd"))
  (asdf:load-asd file))
(values)
