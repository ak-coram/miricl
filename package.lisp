;;;; package.lisp
(defpackage #:miricl-cross
  (:use #:cl)
  (:export #:compile-lambda #:compile-module #:runtime-kernel-wat))

(defpackage #:miricl-runtime
  (:use #:cl)
  (:export #:property-cell #:member-eq))

(defpackage #:miricl-debugger
  (:use #:cl)
  (:export #:frames #:frame-name #:frame-form #:frame-locals #:eval-in-frame
           #:definition-source #:function-signature
           #:condition-diagnostic #:complete-diagnostic #:format-diagnostic #:copy-diagnostic
           #:with-diagnostic-input #:*diagnostic-context* #:*diagnostic-observer*
           #:*diagnostic-provider* #:*diagnostic-excerpts* #:*diagnostic-values* #:*compiler-notes*
           #:*invoke-debugger-hook* #:*step-hook* #:set-breakpoint #:remove-breakpoint #:clear-breakpoints))

;; The host lowers forms without a guest reader or a live source request.
(defvar miricl-debugger::*origin* nil)
(defvar miricl-debugger::*phase* nil)
(defvar miricl-debugger::*related-binding* nil)
(defvar miricl-debugger::*rejected-cell* nil)
(defvar miricl-debugger::*analysis* nil)
(defvar miricl-debugger::*reference-observer* nil)
(defun miricl-debugger::%analyze (&rest arguments)
  (declare (ignore arguments)) nil)
(defvar miricl-debugger:*diagnostic-values* t)
(defun miricl-debugger::%origin (form parent &optional cell)
  (declare (ignore form cell)) parent)
(defun miricl-debugger::%location (origin level &optional definition leaf)
  (declare (ignore origin level definition leaf)) nil)

(defpackage #:miricl-js
  (:use #:cl)
  (:shadow #:array #:pprint)
  (:nicknames #:js)
  (:export #:available-p #:value #:valuep #:global #:property #:define-data-property #:call #:call-with-this
           #:ref #:invoke #:new #:to-js #:from-js #:typeof #:strict-equal #:callback #:array #:object
           #:start-call #:start-invoke #:await-call #:await-invoke #:await #:can-await-p #:cannot-await
           #:subclass #:pprint
           #:+null+ #:+undefined+ #:javascript-error #:javascript-error-value
           #:javascript-unavailable #:decoding-error #:define-import
           #:*default-system* #:module #:require-module #:module-export #:modules #:available-modules
           #:bundle-modules #:load-module-bundle #:load-module
           #:exports #:describe-export #:members #:describe-path
           #:make-weak-hash-table #:hash-table-weakness))

(defpackage #:miricl-js-ffi
  (:nicknames #:js-ffi)
  (:use #:cl)
  (:import-from #:miricl-js #:available-p #:value #:+null+ #:+undefined+
                #:javascript-error #:javascript-error-value #:javascript-unavailable #:decoding-error
                #:can-await-p #:cannot-await)
  (:export #:available-p #:value #:valuep #:+null+ #:+undefined+ #:global
           #:typeof #:strict-equal #:box #:unbox #:ref #:call #:new #:callback
           #:start #:await #:can-await-p #:cannot-await
           #:javascript-error #:javascript-error-value #:javascript-unavailable #:decoding-error))

(defpackage #:miricl-threads
  (:use #:cl)
  (:export #:thread #:threadp #:thread-name #:current-thread #:all-threads
           #:make-thread #:join-thread #:thread-alive-p #:thread-yield
           #:interrupt-thread #:destroy-thread #:start-multiprocessing
           #:without-interrupts #:with-interrupts
           #:+supports-threads-p+ #:*standard-io-bindings* #:*default-special-bindings*
           #:thread-error #:abnormal-exit #:abnormal-exit-condition #:abnormal-exit-thread
           #:lock #:lockp #:lock-name #:make-lock #:acquire-lock #:release-lock #:with-lock-held
           #:recursive-lock #:recursive-lock-p #:make-recursive-lock
           #:acquire-recursive-lock #:release-recursive-lock #:with-recursive-lock-held
           #:condition-variable #:condition-variable-p #:make-condition-variable
           #:condition-wait #:condition-notify #:condition-broadcast
           #:semaphore #:semaphorep #:semaphore-name #:semaphore-count
           #:make-semaphore #:signal-semaphore #:wait-on-semaphore
           #:atomic-integer #:atomic-integer-p #:make-atomic-integer
           #:atomic-integer-value #:atomic-integer-compare-and-swap
           #:atomic-integer-incf #:atomic-integer-decf #:timeout #:with-timeout))

(defpackage #:miricl-net
  (:use #:cl)
  (:export #:listen-loopback #:local-port #:accept #:read-octets #:write-octets
           #:ready-p #:close-socket #:socket-error #:https-get))

(defpackage #:miricl-bundle
  (:use #:cl)
  (:export #:initialize #:dump-system #:package-files #:load-js-file #:install-resource))

(defpackage #:miricl-core
  (:use #:cl)
  (:export #:save-image #:define-hash-table-test))

(defpackage #:miricl-compiler
  (:use #:cl)
  (:export #:analyze-file #:shake-file #:optimize-system
           #:*block-compile-default* #:start-block #:end-block
           #:*compile-evaluations* #:*compile-fasl-initializers*
           #:with-compilation-statistics #:compilation-statistics-report
           #:compile-to-hir #:verify-hir #:infer-hir-types #:hir-unit #:hir-unit-functions
           #:emit-native-module #:compile-native #:compile-native-bundle
           #:compile-module-to-hir #:compile-native-module
           #:compile-hir #:emit-hir-code #:load-hir-code
           #:ir-program #:ir-program-nodes #:ir-program-units
           #:ir-node #:ir-node-kind #:ir-node-name #:ir-node-source
           #:ir-node-references #:ir-node-reason #:ir-node-retained-p))

(defpackage #:wasmtime
  (:use #:cl)
  (:export #:with-engine #:with-store #:with-byte-vec #:with-module
           #:wat-to-wasm #:compile-module #:with-instance #:instantiate
           #:callback-func #:with-callback-func #:func-instance #:instance-call
           #:with-export #:extern-payload #:read-value #:write-value
           #:wasmtime-error #:wasm-trap #:wasmtime-error-message-text
           #:check-error #:wasmtime-context-set-fuel
           #:wasmtime-memory-data #:wasmtime-memory-data-size))

(defpackage #:miricl
  (:use #:cl)
  (:local-nicknames (#:wt #:wasmtime))
  (:export #:wat-string #:wat-fragment
           #:make-interpreter #:close-interpreter #:with-interpreter
           #:evaluate #:evaluate-string #:load-source #:read-form #:repl
           #:interpreter-wasm #:write-interpreter-wasm
           #:interpreter-error #:interpreter-package-error #:interpreter-unbound-variable
           #:interpreter-error-backtrace #:interpreter-error-diagnostic
           #:interpreter-warning #:interpreter-warning-diagnostic
           #:interpreter-quit #:interpreter-quit-status
           #:guest-function-p #:guest-instance-p
           #:guest-opaque-object-p
           #:guest-condition-p #:guest-restart-p
           #:guest-symbol-p #:guest-symbol-name #:guest-symbol-package
           #:guest-package-p #:guest-package-name))
