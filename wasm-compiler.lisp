;;;; Native Wasm backend with immediate integer values and scalar arithmetic;
;;;; runtime primitives handle generic Common Lisp operations and overflow.
(in-package :miricl-compiler)

;; Shared instruction records must be known while the host compiles this
;; emitter, not only when it subsequently loads the bytecode optimizer.
(defmacro native-op-code (op) (list 'svref (list 'the 'simple-vector op) 0))
(defmacro native-op-argument (op) (list 'svref (list 'the 'simple-vector op) 1))
(defmacro native-op-start (op) (list 'svref (list 'the 'simple-vector op) 2))
(defmacro native-op-end (op) (list 'svref (list 'the 'simple-vector op) 3))
(defmacro native-op-successors (op) (list 'svref (list 'the 'simple-vector op) 4))
(defmacro native-op-live-in (op) (list 'svref (list 'the 'simple-vector op) 5))
(defmacro native-op-live-out (op) (list 'svref (list 'the 'simple-vector op) 6))
(defmacro native-op-uses (op) (list 'svref (list 'the 'simple-vector op) 7))
(defmacro native-op-definitions (op) (list 'svref (list 'the 'simple-vector op) 8))

(defvar *compile-evaluations* nil
  "When true, EVAL, source loading and local REPL input use the native compiler.
Bind to NIL to interpret forms, including forms without native lowering.")
(defvar *compiling-evaluation* nil)

(defvar *wasm-bytes*)
(defvar *wasm-literals*)
(defvar *wasm-literal-index*)
(defvar *wasm-literal-locals* nil)
(defvar *wasm-literal-groups* nil)
(defvar *native-functions*)
(defvar *wasm-debug* nil)
(defvar *wasm-location-builders* nil)
(defvar *wasm-location-builder* nil)
(defvar *wasm-active-location* nil)
(defvar *wasm-range-sites* nil) ; guard operand position and highest skipped marker
(defvar *wasm-debug-closures* nil)
(defvar *native-function-indices*)
(defvar *wasm-function-relocations* nil)
(defvar *wasm-current-function*)
(defvar *wasm-owned-graph-spines* nil)
(defvar *wasm-static-closures*)
(defvar *wasm-label-depths*)
(defvar *wasm-next-blocks*)
(defvar *wasm-body-keys*)
(defvar *wasm-function-plans* nil)
(defvar *wasm-direct-workers* nil)
(defvar *wasm-scalar-entries* nil) ; packet function -> scalar worker
(defvar *wasm-scalar-origins* nil) ; scalar worker -> packet function
(defvar *wasm-scalar-locals* nil) ; first temporary parameter number during emission
(defconstant +native-scalar-width+ 5)
(defvar *wasm-local-call-functions* nil)
(defvar *wasm-reference-enabled* t)
(defvar *wasm-reference-image-unit* nil)
(defvar *wasm-reference-candidates* nil)
(defvar *wasm-file-reference-targets* nil)
(defvar *wasm-reference-sites* nil)
(defvar *wasm-reference-sources* nil)
(defvar *wasm-reference-workers* nil)
(defvar *wasm-scoped-call-functions* nil)
(defvar *wasm-named-recursion* nil)
(defvar *wasm-named-single-result* nil)
(defvar *wasm-resume-worker* nil)
(defvar *wasm-resume-sites* nil)
(defvar *wasm-named-call-plan* nil)
(defvar *wasm-call-frame-locals* nil)
;; Host runtime linkage may erase call-only references to verified closed
;; workers. Ordinary guest/application emission never enables this contract.
(defvar *wasm-closed-worker-functions* nil)
;; Host runtime adapters may lower a proved immutable fixed callback. Ordinary
;; guest emission leaves this NIL; declarations never establish its identity.
(defvar *wasm-fixed-call-emitter* nil)
(defvar *native-call-stack-effects* nil)
(defvar *native-scalar-stack-effects* nil)
(defvar *wasm-worker-origins* nil)
(defvar *wasm-snapshot-mask-functions* nil)
(defvar *wasm-direct-raw-bodies* nil)
(defvar *wasm-shared-entries* nil)
(defvar *wasm-inline-constants* nil)
(defvar *wasm-last-local* nil)
(defvar *wasm-last-restore* nil)
(defvar *wasm-single-use-entry* nil)
(defvar *compiler-bootstrapping* nil)
(defvar *outlining-compiler-payload* nil)
(defvar *native-outlining-budget* 1000000)
(defvar *native-outlining-minimum-saving* 128)
(defvar *wasm-bootstrap-direct-workers* nil)
(defvar *wasm-import-counts* nil)
(defvar *wasm-range-planning* nil)
(defvar *wasm-loop-call-vetoes* nil)
(defvar *wasm-prefer-float-loops* nil)
(defvar *wasm-loop-aref-hints* nil)
(defvar *native-import-layout* nil)
(defvar *wasm-referenced-functions*)
(defvar *wasm-local-cells*)
(defvar *wasm-live-values*)
(defvar *wasm-locals*)
(defvar *wasm-single-calls*)
(defvar *wasm-scalar-groups*)
(defvar *wasm-full-groups*)
(defvar *wasm-return-edges* nil)
(defvar *wasm-object-types*)
(defvar *wasm-dispatch-depth*)
(defvar *wasm-dispatch-indices*)
(defvar *wasm-dynamic-bindings*) ; NIL or (required block restores . known exit environments)
(defvar *wasm-entry-environment*)
(defvar *wasm-exceptions*)
(defvar *wasm-tail-calls* nil)
(defvar *wasm-forwarded-arguments* nil)
(defvar *wasm-keyword-start* nil)
(defvar *wasm-keyword-layout* nil)
(defvar *wasm-supplied-sites* nil)
(defvar *wasm-keyword-position* nil)
(defvar *wasm-integer-widths* nil)
(defvar *wasm-inferred-types* nil)
(defvar *wasm-type-guards* nil)
(defvar *wasm-inline-vector-calls* nil)
(defvar *wasm-inline-simple-calls* nil)
(defvar *wasm-dynamic-rests* nil)
(defvar *wasm-proven-integer-arithmetic* nil)
(defvar *native-integer-arithmetic-emissions* nil)
(defvar *native-tail-decisions* nil)
(defvar *wasm-proven-cell-types* nil)
(defvar *wasm-proven-integer-operands* nil)
(defvar *wasm-inline-references* nil)
(defvar *wasm-branch-tests* nil)
(defvar *wasm-reused-values* nil)
(defvar *wasm-checked-integer-copies* nil)
(defvar *wasm-checked-integer-consumers* nil)
(defvar *wasm-checked-integer-activity* nil)
(defvar *wasm-declared-integer-guards* t)
(defvar *wasm-cons-forward-blocks* nil)
(defvar *wasm-unboxed-values* nil)
(defvar *wasm-vector-snapshot-prefixes* nil)
(defvar *wasm-vector-snapshot-operations* nil)
(defvar *wasm-low-field* nil)

(defvar *wasm-literal-byte-extract-owners* nil)

(defvar *wasm-tiered-values* nil)
(defvar *wasm-tiered-comparisons* nil)
(defvar *wasm-loop-comparison-cache* nil)
(defvar *wasm-hoisted-values* nil)
(defvar *wasm-loop-hoists* nil)
(defvar *wasm-structured-labels*)
(defvar *wasm-loop-regions*)
(defvar *wasm-control-depth*)
(defvar *wasm-optimization-barriers* nil)
(defvar *wasm-local-result-arities* nil)
(defvar *wasm-result-arities* nil)
(defvar *wasm-result-callees* nil)
(defvar *wasm-lexical-call-sources* nil)
(defvar *wasm-multiple-result-functions* nil)
(defvar *wasm-frameless-multiple-functions* nil)
(defvar *wasm-boxed-result-workers* nil)
(defvar *wasm-multiple-result-locals* nil)
(defvar *wasm-multiple-result-count* nil)
(defvar *wasm-captured-result-locals* nil)
(defvar *wasm-extra-i32-locals-p* nil)
;; The result analysis leaves the interpreted-to-native bootstrap and host
;; linker on the ordinary ABI. These switches permit matched comparisons of
;; independently compiled producers and consumers in the dynamic compiler.
(defvar *wasm-counted-result-producer* t)
(defvar *wasm-counted-result-consumer* t)
(defvar *wasm-native-multiple-results* t)
(defvar *wasm-argument-usages* nil)
(defvar *wasm-primary-functions* nil)

;; READ-CLOS-LIBRARY supplies one private symbol for these generated LETs.
;; Both operands are outside its scope. Same-file macroexpansion needs the
;; ordinary NIL default too.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *hir-library-temporary* nil))

;; IDs are dense within one function. Slot zero represents the NIL key used
;; by instructions without outputs; value zero starts at slot one. Keeping
;; this as a generalized place also supports SETF, PUSH and INCF directly.
(defmacro native-value-slot (table value)
  (let ((entry (or *hir-library-temporary* (gensym "HIR-VALUE"))))
    (list 'svref (list 'the 'simple-vector table)
      (list 'the 'fixnum
        (list 'let (list (list entry value))
          (list 'if entry (list '1+ (list 'hir-value-id entry)) 0))))))

(defmacro native-value-table (function &optional initial)
  (list 'the 'simple-vector
    (list 'make-array (list '1+ (list 'hir-function-value-count function))
          :initial-element initial)))

(setf (get 'native-value-slot 'miricl::runtime-inline-macro) t
      (get 'native-value-table 'miricl::runtime-inline-macro) t)

;; Keep common entry, call and value helpers first so their operands stay
;; stable across modules that prune different specialized imports.
(defparameter *native-imports*
  '(("native-literal" (:object :i32) :object)
    ("native-literal-function" (:object :i32) :object)
    ("native-literal-symbol-read" (:object :i32) :object)
    ("native-call1" (:object :object) :object)
    ("native-shared-entry" (:object :object) :object)
    ("native-standard-call1" (:i32 :object) :object)
    ("native-return1" (:object) :object)
    ("native-close-fixed" (:function :object :object :i32) :object)
    ("native-tail-call2" (:object :object :object) :object)
    ("native-boolean" (:i32) :object)
    ("native-cons" (:object :object) :object)
    ("native-attach-direct" (:object :function) :object)
    ("native-literal-symbol-write" (:object :i32 :object) :object)
    ("native-literal-standard-function" (:object :i32) :object)
    ("native-standard-call2" (:i32 :object :object) :object)
    ("native-call2" (:object :object :object) :object)
    ("native-primary" (:object) :object)
    ("native-poll" nil nil)
    ("native-list2" (:object :object) :object)
    ("native-cdr-inline-checked" (:object) :object)
    ("native-tail-call1" (:object :object) :object)
    ("native-call3" (:object :object :object :object) :object)
    ("native-attach-direct-usage" (:object :function :i32) :object)
    ("native-close-cached" (:function :object :object :i32 :i32) :object)
    ("native-cell" (:object) :object)
    ("native-cell-read" (:object) :object)
    ("native-capture-cell" (:object :i32) :object)
    ("native-scalar-ingress" (:i32 :object :object :object :object :object :i32)
     (:i32 :object :object :object :object :object))
    ("native-close-scalar" (:function :function :object :object :i32) :object)
    ("native-check-arguments" (:object :i32 :i32) nil)
    ("native-arity-count" (:i32 :i32 :i32) nil)
    ("native-argument" (:object :i32) :object)
    ("native-rest-argument" (:object :i32) :object)
    ("native-args1" (:object) :object)
    ("native-compact-call" (:object :object :object :object :object :object :object :object :object :i32) :object)
    ("native-cons2" (:object :object :object) :object)
    ("native-standard-call3" (:i32 :object :object :object) :object)
    ("native-capture" (:object :i32) :object)
    ("native-call4" (:object :object :object :object :object) :object)
    ("native-tail-call3" (:object :object :object :object) :object)

    ("native-literal-call1-int64" (:object :i32 :i64) :object)
    ("native-tail-call" (:object :object) :object)
    ("native-tail-direct" (:object) :i32)
    ("native-tail-enter" (:object) :object)
    ("native-tail-multiple-value-call" (:object :object :object) :object)
    ("native-int64" (:i64) :object)
    ("native-unbox-int64" (:object) :i64)
    ("native-float-pair" (:i32 :i32 :i32 :i64 :object :object) (:i64 :i32 :object))

    ("native-scalar-box" (:i64 :i32 :object :i32) :object)
    ("native-aref-checked" (:object :object) :object)
    ("native-set-aref-checked" (:object :object :object :object) :object)
    ("native-svref" (:object :object) :object)
    ("native-set-svref" (:object :object :object) :object)
    ("native-vector-ref" (:object :object) :object)
    ("native-vector-ref-constant" (:object :i32) :object)
    ("native-vector-set" (:object :object :object) :object)
    ("native-vector-set-constant" (:object :i32 :object) :object)
    ("native-svref64" (:object :i64) :object)
    ("native-set-svref64" (:object :object :i64) :object)
    ("native-vector-ref64" (:object :i64) :object)
    ("native-vector-set64" (:object :i64 :object) :object)
    ("native-vector-value" (:object) :object)
    ("native-sbit-raw" (:object :object) :i64)
    ("native-sbit-ref-inline" (:object :object) :object)
    ("native-row-major-ref-inline" (:object :object) :object)
    ("native-row-major-set-inline" (:object :object :object) :object)
    ("native-character-ref-inline" (:object :object) :object)
    ("native-character-set-inline" (:object :object :object) :object)
    ("native-character-set-code-inline" (:i32 :object :object) nil)
    ("native-simple-character-set-inline" (:object :object :i64) :object)
    ("native-code-character-inline" (:object) :object)
    ("native-make-character-vector-inline" (:object) :object)
    ("native-make-string-inline" (:object) :object)
    ("native-make-vector-inline" (:object :object) :object)
    ("native-ordered-compare-inline" (:object :object :i32) :object)
    ("native-zero-inline" (:object) :object)
    ("native-character-code-inline" (:object) :object)
    ("native-character-code-at-inline" (:object :object) :object)
    ("native-character-code-at64-inline" (:object :i64) :object)
    ("native-character-code-at-unboxed-inline" (:object :object) :i64)
    ("native-character-code-at64-unboxed-inline" (:object :i64) :i64)
    ("native-list-path" (:object :i32) :object)
    ("native-set-list-path" (:object :object :i32) :object)
    ("native-car-list-inline" (:object) :object)
    ("native-cdr-list-inline" (:object) :object)
    ("native-eq-inline" (:object :object) :object)
    ("native-eql-inline" (:object :object) :object)
    ("native-eql-test" (:object :object) :i32)
    ("native-length-inline" (:object) :object)
    ("native-list-length-inline" (:object) :object)
    ("native-vector-length-inline" (:object) :object)
    ("native-gethash-inline" (:object :object :object :i32) :object)
    ("native-gethash-primary-inline" (:object :object) :object)
    ("native-puthash-inline" (:object :object :object) :object)
    ("native-consp-inline" (:object) :object)
    ("native-simple-vector-p-inline" (:object) :object)
    ("native-vector-p-inline" (:object) :object)
    ("native-string-p-inline" (:object) :object)
    ("native-integer-p-inline" (:object) :object)
    ("native-character-p-inline" (:object) :object)
    ("native-integer-length-inline" (:object) :object)
    ("native-ash-general-inline" (:object :object) :object)
    ("native-logand-general-inline" (:object :object) :object)
    ("native-mod-general-inline" (:object :object) :object)
    ("native-truncate-primary-inline" (:object :object) :object)
    ("native-arguments" (:i32) :object)
    ("native-argument-set" (:object :i32 :object) :object)
    ("native-ingress-arguments" (:object) :object)
    ("native-argument-present" (:object :i32) :object)
    ("native-scalar-key-lookup" (:object :object :object :i32 :i32) :object)
    ("native-scalar-literal-lookup" (:object :i32 :object :object :i32 :i32) :object)
    ("native-scalar-check-key" (:object :i32 :i32 :object :object) nil)
    ("native-keyword-present" (:object :i32 :object) :object)
    ("native-keyword-argument" (:object :i32 :object) :object)
    ("native-check-keywords" (:object :i32 :object :i32) nil)
    ("native-prepare-dynamic-rest" (:object :i32) :object)
    ("native-dynamic-rest-length" (:object :i32) :object)
    ("native-check-apply-arguments" (:object :i32) nil)
    ("native-check-apply-list" (:object) nil)
    ("native-environment" nil :object)
    ("native-global-read" (:object) :object)
    ("native-global-write" (:object :object) :object)
    ("native-function-reference" (:object) :object)
    ("native-standard-function-reference" (:object) :object)
    ("native-cell-write" (:object :object) :object)
    ("native-call" (:object :object :object) :object)
    ("native-primary-call" (:object :object :object) :object)
    ("native-return" (:object) :object)
    ("native-close" (:function :object :object) :object)
    ("native-debug-close" (:object :object :i32) :object)
    ("native-site" (:object :i32) nil)
    ("native-sites-valid" (:object :i32) :i32)
    ("native-multiple-value-call" (:object :object :object) :object)
    ("native-fixed-call" (:object :object :object :object :object :i32) :object)
    ("native-fixed-call-captured" (:object :object :object :object :object :i32)
     (:object :object :object :object :i32))
    ("native-call0" (:object) :object)
    ("native-call-values1" (:object :object) (:object :object :object :object :i32))
    ("native-call-captured1" (:object :object) (:object :object :object :object :i32))
    ("native-apply-list" (:object :object :i32) :object)
    ("native-apply-captured-list" (:object :object) (:object :object :object :object :i32))
    ("native-captured-result-ref" (:object :i32 :i32) :object)
    ("native-captured-extra-list" (:object :i32) :object)
    ("native-return-counted8" (:object :object :object :object :object :object :object :object :i32) :object)
    ("native-named0" (:object :i32) :object)
    ("native-named1" (:object :i32 :object) :object)
    ("native-named2" (:object :i32 :object :object) :object)
    ("native-named3" (:object :i32 :object :object :object) :object)
    ("native-named4" (:object :i32 :object :object :object :object) :object)
    ("native-standard-call0" (:i32) :object)
    ("native-typep-integer-range" (:i32 :object :object :i64 :i64) :object)
    ("native-standard-call4" (:i32 :object :object :object :object) :object)

    ("native-check-int64" (:object) :object)
    ("native-add-integer" (:object :object) :object)
    ("native-sub-integer" (:object :object) :object)
    ("native-mul-integer" (:object :object) :object)
    ("native-add-int64" (:i64 :i64) :object)
    ("native-sub-int64" (:i64 :i64) :object)
    ("native-mul-int64" (:i64 :i64) :object)
    ("native-logand-int64" (:i64 :i64) :object)
    ("native-logior-int64" (:i64 :i64) :object)
    ("native-logxor-int64" (:i64 :i64) :object)
    ("native-ash-int64" (:i64 :i64) :object)
    ("native-add-int64-checked" (:i64 :i64) :object)
    ("native-sub-int64-checked" (:i64 :i64) :object)
    ("native-mul-int64-checked" (:i64 :i64) :object)
    ("native-lt-int64" (:i64 :i64) :object)
    ("native-gt-int64" (:i64 :i64) :object)
    ("native-le-int64" (:i64 :i64) :object)
    ("native-ge-int64" (:i64 :i64) :object)
    ("native-eq-int64" (:i64 :i64) :object)
    ("native-ne-int64" (:i64 :i64) :object)
    ("native-aref-int64" (:object :i64) :object)
    ("native-aref-i31-index" (:object :i32) :object)
    ("native-packed-index-layout" (:object) (:i32 :i32 :i32 :i32))
    ("native-packed-loop-limit" (:i64 :i32 :object :object :object :object :i32 :i32 :i32)
                                (:i32 :i32 :i32))
    ("native-packed-loop-data" (:object :i32 :object :object) (:object :i32 :i32 :i32 :i32 :i32 :i32))
    ("native-packed-loop-complete" (:i32) nil)
    ("native-aref-low-word" (:object :object) (:i64 :i32 :object))
    ("native-aref-low-word64" (:object :i64) (:i64 :i32 :object))
    ("native-aref-snapshot" (:object :object) (:i64 :i32 :object))
    ("native-aref-snapshot64" (:object :i64) (:i64 :i32 :object))

    ("native-integer-flow" (:i32 :i64 :i32 :object :i64 :i32 :object) (:i64 :i32 :object))
    ("native-transfer-range" (:i64 :i32 :object :i64 :i32 :object :object :i32 :i32 :i32 :i32
                              :object :object :object :i32 :i32 :i32) (:i32 :i32 :i32))
    ("native-i31-range" (:i64 :i32 :object :i64 :i32 :object :object :i32 :i32 :i32 :i32)
                        (:i32 :i32 :i32))
    ("native-float-flow" (:i32 :i32 :i64 :i32 :object :i64 :i32 :object) (:i64 :i32 :object))
    ("native-float-source" (:object :i32) (:i64 :i32))
    ("native-float-checkpoint" (:i32) :i32)
    ("native-float-range" (:i32 :i32 :object :i64 :i32 :object :object :i32 :i64 :i64)
                          (:i64 :i32 :object))
    ("native-aref-float-snapshot" (:object :object :i64 :i32 :i32) (:i64 :i32 :object))
    ("native-integer-flow-box" (:i64 :i32 :object) :object)
    ("native-set-aref-int64" (:object :i64 :object :object) nil)
    ("native-packed-map4" (:object :object :object :object) :object)
    ("native-search-list" (:object :object :i32) :object)
    ("native-apply-checkpoints" nil nil)
    ("native-bit-checkpoints" nil nil)
    ("native-frame-enter" (:object) (:i32 :object))
    ("native-frame-enter-ready" (:object) (:i32 :object))
    ("native-file-entry" (:object :i32) :function)
    ("native-same-entry" (:function :function) :i32)
    ("native-file-call-miss" (:object :object) :object)
    ("native-frame-leave" (:object :i32 :object :i32) :object)
    ("native-return2" (:object :object) :object)
    ("native-return3" (:object :object :object) :object)
    ("native-bind" (:object :object :object) :object)
    ("native-restore-environment" (:object) nil)
    ("native-control" (:object :i32 :object :object :object) :object)
    ("native-throw" (:object :object :object) nil)
    ("native-block-enter" (:object) :object)
    ("native-block-environment" (:object) :object)
    ("native-block-return" (:object :object) nil)
    ("native-block-match" (:object) :i32)
    ("native-block-values" nil :object)
    ("native-restart-signal" (:object :i32 :object :object) :object)
    ("native-eq-test" (:object :object) :i32)
    ("native-consp-test" (:object) :i32)
    ("native-tail-call0" (:object) :object)
    ("native-tail-call4" (:object :object :object :object :object) :object)
    ("native-wide-call" (:object :object :object :object :object :object :object :object :object
                         :object :object :object :object :object :object :object :object :i32) :object)
    ("native-poll-token" nil :i64)

    ("native-literal-byte-extract" (:i32 :i32 :object) :object)
    ("native-call-captured" (:object :object :object) (:object :object :object :object :i32))
    ("native-argument-fill4" (:object :i32 :object :object :object :object) :object)
    ("native-scan-call" (:object :i32 :object :object :i32 :i32 :i32) :i32)
    ("native-i31-bit-mask" (:object :i32 :i32) (:object :i32))
    ("native-args-prefix" (:i32 :object :object :object :object :object :object :object :object) :object)
    ("native-byte-literals" (:i32 :i32) :object)
    ("native-word-field" (:i32 :object :object) :object)
    ("native-keyword-layout" (:object :i32) :i32)
    ("native-keyword-position" (:object :i32 :object) :i32)
    ("native-keyword-lookup" (:object :i32 :object :i32 :i32) :object)
    ("native-compact-call-captured" (:object :object :object :object :object :object :object :object :object :i32)
                                    (:object :object :object :object :i32))
    ("native-compact-tail" (:object :object :object :object :object :object :object :object :object :i32) :object)
    ("native-ieee-call" (:object :object :i32 :i32) :object)
    ("native-ieee-binary" (:i32 :object :object) :object)
    ("native-args0" nil :object)
    ("native-args2" (:object :object) :object)
    ("native-args3" (:object :object :object) :object)
    ("native-args4" (:object :object :object :object) :object)
    ("native-ieee0" (:object :i32) :object)
    ("native-ieee1" (:object :object :i32) :object)
    ("native-ieee2" (:object :object :object :i32) :object)
    ("native-ieee3" (:object :object :object :object :i32) :object)
    ("native-ieee4" (:object :object :object :object :object :i32) :object)
    ("native-ieee-captured" (:object :object :object :object :object :i32)
     (:object :object :object :object :i32))
    ("native-unpack4" (:object :i32) (:object :object :object :object))
    ("native-ieee-apply" (:object :object :object :object :i32) :object)
    ("native-walk-open" (:object :i32 :object) :object)
    ("native-walk-next" (:object) :object)
    ("native-walk-compact" (:object) :object)
    ("native-walk-item" (:object :i32) :object)
    ("native-walk-push" (:object :object) :object)
    ("native-work-complete" (:i32) nil)
    ("native-frame-captured" (:object :i32 :object) (:object :object :object :object :i32))
    ))

;; Only this quoted ABI is shared across emissions. Reloading the source
;; gives the new ABI its own cache, including in the packed guest compiler.
(defparameter *native-default-import-layout* (list *native-imports*))

(defun wasm-byte (byte)
  (declare (type (unsigned-byte 8) byte))
  ;; VECTOR-PUSH-EXTEND returns exactly one index. Keep the byte writer on
  ;; the scalar call path even when its caller could observe multiple values.
  (values (vector-push-extend byte *wasm-bytes*)))
(defun wasm-append-range (bytes start end)
  (declare (type vector bytes))
  ;; AREF also sees inactive elements. Check even empty slices before changing
  ;; the fresh WITH-WASM-BYTES buffer. A self-copy can only read its old prefix.
  (unless (and (integerp start) (integerp end) (<= 0 start) (<= start end) (<= end (length bytes)))
    (compiler-input-fail "Wasm byte range" (list start end (length bytes)) "expected active source bounds"))
  (let* ((output *wasm-bytes*) (first start) (last end) (count (- last first)))
    (declare (type vector output) (type (unsigned-byte 32) first last count))
    ;; For short instruction spans (up to 16 bytes), pushes avoid REPLACE's
    ;; keyword binder. Grow once and copy in bulk for longer runs.
    (when (<= count 16)
      (do ((i first (1+ i))) ((>= i last) (return-from wasm-append-range output))
        (declare (type (unsigned-byte 32) i))
        (vector-push-extend (aref bytes i) output)))
    (let* ((position (length output)) (size (+ position count)) (capacity (array-total-size output)))
      (declare (type (unsigned-byte 32) position size capacity))
      (when (> size capacity)
        (setq output (adjust-array output (max size (* 2 capacity))) *wasm-bytes* output))
      (setf (fill-pointer output) size)
      (replace output bytes :start1 position :start2 start :end2 end))))
(defun wasm-append (bytes &optional (start 0) (end (length bytes)))
  (wasm-append-range bytes start end))
(defun wasm-u32 (number)
  (declare (type (unsigned-byte 32) number))
  ;; Five bytes cover every valid operand. An internal negative branch depth
  ;; must signal a compiler condition instead of growing the byte buffer forever.
  (loop repeat 5 do
    (wasm-byte (logior (logand number 127) (if (> number 127) 128 0)))
    (setq number (ash number -7)) (when (zerop number) (return-from wasm-u32 nil)))
  (compiler-input-fail "Wasm unsigned operand" number "operand did not terminate within five bytes"))
(defun wasm-u32-width (number)
  ;; Callers establish the unsigned format range before pricing. Four shifts
  ;; suffice even when bit 31 is set; no host fixnum representation is assumed.
  (declare (type (unsigned-byte 32) number))
  (let ((width 1))
    (declare (type (integer 1 5) width))
    (tagbody next
       (if (< number 128) (go done))
       (setq number (ash number -7)
             width (the (integer 1 5) (1+ width)))
       (go next)
     done)
    width))
(defun wasm-s32 (number)
  (declare (type (signed-byte 32) number))
  (loop
    (let ((byte (logand number 127)))
      (declare (type (unsigned-byte 7) byte))
      (setq number (ash number -7))
      (let ((done (or (and (= number 0) (< byte 64)) (and (= number -1) (>= byte 64)))))
        (wasm-byte (logior byte (if done 0 128))) (when done (return))))))
(defun wasm-name (name)
  (let ((bytes (utf8-bytes name))) (wasm-u32 (length bytes))
    (wasm-append bytes)))
(defun wasm-type (type)
  (ecase type (:object (wasm-byte #x6f)) (:eqref (wasm-byte #x6d)) (:i32 (wasm-byte #x7f))
    (:i64 (wasm-byte #x7e)) (:v128 (wasm-byte #x7b)) (:i31 (wasm-byte #x6c)) (:function (wasm-byte #x70))))
(defun wasm-section (kind bytes)
  (wasm-byte kind) (wasm-u32 (length bytes)) (wasm-append bytes))
(defmacro with-wasm-bytes (&body body)
  (list* 'let (list (list '*wasm-bytes*
    '(make-array 128 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (append body (list '*wasm-bytes*))))
(defun native-signature-stack-effect (signature)
  ;; The kernel's compact effect keeps its scalar ABI. Multi-result signatures
  ;; use the general pair, including mixed reference/integer result tuples.
  (let* ((result (second signature)) (count (if (listp result) (length result) 1))
         (arguments (length (first signature))))
    (if (<= count 1) (+ (* 2 arguments) count) (cons arguments count))))

(defun native-import-signature-count (imports)
  (length (remove-duplicates (mapcar #'cdr imports) :test #'equal)))

(defun native-import-layout ()
  ;; Publish the completed default layout at once. A dynamically supplied
  ;; list may change between compilations, so its layout belongs to one unit.
  (let* ((imports *native-imports*) (cache *native-default-import-layout*)
         (default (eq imports (car cache))))
    (or (and default (cdr cache))
        (let* ((rows (coerce imports 'simple-vector))
               (indices (make-hash-table :test 'equal))
               (effects (make-array (length rows)))
               (value-effects (and default (make-array (length rows) :initial-element nil))))
          (loop for import across rows for index from 0 do
            (unless (gethash (first import) indices)
              (setf (gethash (first import) indices) index))
            (setf (svref effects index) (native-signature-stack-effect (cdr import))))
          ;; Result state on normal return, independent of stack effects.
          ;; T preserves a count of one with all secondary slots empty.
          ;; 1 establishes that state even from an arbitrary incoming group.
          ;; A returning poll restores every slot. Unbound symbol restarts
          ;; and the SVREF slow primary path clear them before returning.
          (when value-effects
            (dolist (name '("native-literal" "native-literal-symbol-read" "native-global-read"
                            "native-function-reference" "native-standard-function-reference"
                            "native-literal-function" "native-literal-standard-function"
                            "native-capture" "native-capture-cell" "native-cell"
                            "native-cell-read" "native-cell-write" "native-primary"
                            "native-cons" "native-cons2" "native-list2"
                            "native-cdr-inline-checked" "native-car-list-inline" "native-cdr-list-inline"
                            "native-boolean" "native-eq-inline" "native-eq-test"
                            "native-eql-inline" "native-eql-test" "native-consp-test" "native-consp-inline"
                            "native-simple-vector-p-inline" "native-vector-p-inline" "native-string-p-inline"
                            "native-integer-p-inline" "native-character-p-inline"
                            "native-length-inline" "native-list-length-inline" "native-vector-length-inline"
                            "native-svref" "native-set-svref" "native-svref64" "native-set-svref64"
                            "native-vector-ref" "native-vector-ref-constant" "native-vector-ref64"
                            "native-vector-set" "native-vector-set-constant" "native-vector-set64"
                            "native-vector-value" "native-make-vector-inline"
                            "native-character-code-inline" "native-code-character-inline"
                            "native-int64" "native-unbox-int64" "native-check-int64" "native-integer-flow-box"
                            "native-add-int64" "native-sub-int64" "native-mul-int64"
                            "native-lt-int64" "native-gt-int64" "native-le-int64"
                            "native-ge-int64" "native-eq-int64" "native-ne-int64"
                            "native-arguments" "native-argument-set" "native-argument-fill4"
                            "native-args0" "native-args1" "native-args2" "native-args3" "native-args4"
                            "native-args-prefix" "native-poll" "native-poll-token"))
              (let ((index (gethash name indices)))
                (when index (setf (svref value-effects index) t))))
            (dolist (name '("native-return1" "native-apply-checkpoints" "native-bit-checkpoints"
                            "native-logand-int64" "native-logior-int64" "native-logxor-int64"
                            "native-list-path" "native-set-list-path"
                            "native-call" "native-call-captured" "native-frame-captured" "native-ieee-captured"
                            "native-primary-call" "native-restart-signal"))
              (let ((index (gethash name indices)))
                (when index (setf (svref value-effects index) 1)))))
          (let ((layout (vector rows indices effects
                                (and default (native-import-signature-count imports)) value-effects)))
            (when default (setf (cdr cache) layout))
            layout)))))

(defun native-import-position (name)
  (if *native-import-layout*
      (gethash name (svref *native-import-layout* 1))
      (position name *native-imports* :test #'equal :key #'first)))

(defun native-import-at (index)
  ;; Local function indices share the same operand space as imports.
  (if *native-import-layout*
      (let ((rows (svref *native-import-layout* 0)))
        (and (< index (length rows)) (svref rows index)))
      (nth index *native-imports*)))

(defun native-import-count ()
  (length (if *native-import-layout* (svref *native-import-layout* 0) *native-imports*)))

(defun wasm-call (name)
  (declare (type string name))
  ;; Counts guide import ordering and shared-helper fusion. Reachability is
  ;; derived from decoded bodies rather than a separately retained use list.
  (when *wasm-import-counts*
    (incf (gethash name *wasm-import-counts* 0)))
  (let ((index (native-import-position name)))
    (unless index (error "Unknown native ABI operation ~S." name))
    (wasm-byte #x10) (wasm-u32 index)))

(defun wasm-remember-local (index start kind)
  (declare (type (unsigned-byte 32) index start) (type (unsigned-byte 8) kind))
  ;; A function owns one mutable lookbehind record. Recording each local
  ;; access used to allocate a fresh five-cons list in this emission loop.
  (let ((previous (or *wasm-last-local* (setq *wasm-last-local* (make-array 5)))))
    (declare (type simple-vector previous))
    (setf (svref previous 0) *wasm-bytes* (svref previous 1) (length *wasm-bytes*)
          (svref previous 2) index (svref previous 3) start (svref previous 4) kind)))

(defun wasm-get (value)
  (declare (type simple-vector value *wasm-locals*) (type (or null simple-vector) *wasm-last-local*))
  (let ((captured (and *wasm-captured-result-locals*
                       (native-value-slot *wasm-captured-result-locals* value))))
    (when captured
      (emit-native-captured-list captured)
      (return-from wasm-get nil)))
  (let ((locals (and *wasm-multiple-result-locals*
                     (native-value-slot *wasm-multiple-result-locals* value))))
    (when locals
      ;; A packet is needed only at an ordinary full-value boundary.
      (dolist (local locals) (wasm-local local))
      (wasm-null)
      (dotimes (i (length locals)) (wasm-call "native-cons"))
      (return-from wasm-get nil)))
  (when *wasm-reused-values*
    (setq value (or (native-value-slot *wasm-reused-values* value) value)))
  (let ((tiered (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* value))))
    (when tiered (emit-native-tiered-materialize tiered) (return-from wasm-get nil)))
  (let ((raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))))

    (when (and raw (eq (svref raw 4) :result))

      (if (> (svref raw 5) 1)
          (let ((*wasm-unboxed-values* nil))
            ;; Boxed aliases keep their own ordinary local lifetimes. The
            ;; producer's reference slot may have been reused after a COPY.
            (wasm-get value))
          (progn (compiler-statistic :optimization/unboxed-result-box)
                 (wasm-local (svref raw 0)) (emit-native-raw-result-box raw)))
      (return-from wasm-get nil)))
  (cond
    ((and *wasm-inline-constants* (native-value-slot *wasm-inline-constants* value))
     ;; An admitted span may encode a single-use float as an immediate.
     ;; Materialize that same constant on the ordinary path, so neither
     ;; path depends on a different or unchecked literal bank.
     (let ((literal (native-value-slot *wasm-inline-constants* value)))
       (if (consp literal)
           (progn (wasm-byte #x42) (wasm-s64 (second literal))
                  (wasm-integer (third literal)) (wasm-null) (wasm-integer (third literal))
                  (wasm-call "native-scalar-box"))
           (wasm-literal (first (hir-instruction-attributes (hir-value-producer value)))))))
    ((and *wasm-last-local* (eq (svref *wasm-last-local* 0) *wasm-bytes*)
          (= (svref *wasm-last-local* 1) (length *wasm-bytes*))
          (= (svref *wasm-last-local* 4) #x21)
          (eql (svref *wasm-last-local* 2) (native-value-slot *wasm-locals* value)))
     ;; LOCAL.SET followed immediately by LOCAL.GET is one LOCAL.TEE.
     (setf (aref *wasm-bytes* (svref *wasm-last-local* 3)) #x22
           (svref *wasm-last-local* 4) 0))
    (t (wasm-local (or (native-value-slot *wasm-locals* value) (error "Missing native operand local."))))))
(defun wasm-set (value)
  (declare (type (or null simple-vector) value *wasm-last-local*) (type simple-vector *wasm-locals*))
  (let ((captured (and *wasm-captured-result-locals*
                       (native-value-slot *wasm-captured-result-locals* value))))
    (when captured
      (dolist (local (reverse captured)) (wasm-byte #x21) (wasm-u32 local))
      (return-from wasm-set nil)))
  (let ((locals (and *wasm-multiple-result-locals*
                     (native-value-slot *wasm-multiple-result-locals* value))))
    (when locals
      (dolist (local (reverse locals)) (wasm-byte #x21) (wasm-u32 local))
      (return-from wasm-set nil)))
  (let ((local (native-value-slot *wasm-locals* value)))
    (if local
        (if (and *wasm-last-local* (eq (svref *wasm-last-local* 0) *wasm-bytes*)
                 (= (svref *wasm-last-local* 1) (length *wasm-bytes*))
                 (= (svref *wasm-last-local* 4) #x20) (= (svref *wasm-last-local* 2) local))
            ;; A value's last use can share the result's local. Copying that
            ;; local to itself has no effect on either the stack or the local.
            (setf (fill-pointer *wasm-bytes*) (svref *wasm-last-local* 3)
                  (svref *wasm-last-local* 4) 0)
            (let ((start (length *wasm-bytes*)))
              (wasm-byte #x21) (wasm-u32 local)
              (wasm-remember-local local start #x21)))
        (wasm-byte #x1a))))

(defun emit-native-restore (environment)
  (declare (type simple-vector environment))
  ;; Keep the first checked restore, including its possible trap. Only an
  ;; adjacent restore of the same unchanged raw local can repeat its writes.
  ;; The local lookbehind also excludes constants, boxing and SET-to-TEE edits.
  (let ((start (length *wasm-bytes*)))
    (declare (type (unsigned-byte 32) start))
    (wasm-get environment)
    (let* ((local *wasm-last-local*)
           (exact (and local (eq (svref local 0) *wasm-bytes*)
                       (= (svref local 1) (length *wasm-bytes*))
                       (= (svref local 3) start) (= (svref local 4) #x20)))
           (previous *wasm-last-restore*))
      (declare (type (or null simple-vector) local previous))
      (when (and exact previous (eq (svref previous 0) *wasm-bytes*)
                 (= (svref previous 1) start) (= (svref previous 2) (svref local 2)))
        (setf (fill-pointer *wasm-bytes*) start)
        (setf (svref local 4) 0)
        (return-from emit-native-restore nil))
      (wasm-call "native-restore-environment")
      (if exact
          (let ((record (or previous (make-array 3))))
            (setf (svref record 0) *wasm-bytes* (svref record 1) (length *wasm-bytes*)
                  (svref record 2) (svref local 2))
            (setq *wasm-last-restore* record))
          (setq *wasm-last-restore* nil)))))

(defun wasm-integer (value)
  (declare (type (signed-byte 32) value))
  (wasm-byte #x41) (wasm-s32 value))
(defun wasm-local (index)
  (declare (type (unsigned-byte 32) index))
  (let ((start (length *wasm-bytes*)))
    (wasm-byte #x20) (wasm-u32 index)
    (wasm-remember-local index start #x20)))
(defun wasm-null () (wasm-byte #xd0) (wasm-byte #x6f))
(defun wasm-gc (opcode &rest immediates)
  (declare (type (unsigned-byte 32) opcode) (type list immediates))
  (wasm-byte #xfb) (wasm-u32 opcode) (dolist (immediate immediates) (wasm-u32 immediate)))
(defun wasm-as-object (value)
  (declare (type simple-vector value))
  (wasm-get value) (wasm-gc #x1a) (wasm-gc #x17 1))

(defun emit-native-tag-test (value tag &optional invariant nullp compactp boxedp)
  (declare (type simple-vector value))
  (when (and compactp (= tag 7))
    (if invariant (emit-native-invariant-value value) (wasm-get value))
    ;; Select the consumer's Boolean representation without a round trip.
    (wasm-call (if boxedp "native-consp-inline" "native-consp-test"))
    (return-from emit-native-tag-test nil))
  (setq *wasm-object-types* t)
  (when (= tag 7)
    (if invariant (emit-native-invariant-value value) (wasm-get value))
    (wasm-gc #x1a) (wasm-gc (if nullp #x15 #x14) 2)
    (when boxedp (wasm-call "native-boolean"))
    (return-from emit-native-tag-test nil))
  (if invariant (emit-native-invariant-value value) (wasm-get value))
  (wasm-gc #x1a) (wasm-gc #x14 1)
  (wasm-byte #x04) (wasm-type :i32)
    (if invariant (emit-native-invariant-value value) (wasm-get value))
    (wasm-gc #x1a) (wasm-gc #x16 1) (wasm-gc 2 1 0)
    (wasm-integer 63) (wasm-byte #x71) (wasm-integer tag) (wasm-byte #x46)
  (wasm-byte #x05)
    (if nullp
        (progn (if invariant (emit-native-invariant-value value) (wasm-get value))
               (wasm-byte #xd1))
        (wasm-integer 0))
  (wasm-byte #x0b)
  (when boxedp (wasm-call "native-boolean")))

(defun native-canonical-builtin-code (name)
  ;; Match the function object's N field, independently of its current binding.
  ;; Ordinary builtins use ID+1; SETF functions use -ID-1. Zero denotes a closure.
  (multiple-value-bind (code native) (compiler-primitive 37 name)
    (if native code
        (if (fboundp 'miricl::runtime-symbol-id)
            (if (consp name) (- -1 (miricl::runtime-symbol-id (second name)))
                (1+ (miricl::runtime-symbol-id name))) 0))))

(defun native-standard-function-name-p (name)
  ;; Method-local names have no fixed global entry. SETF place metadata alone
  ;; likewise does not establish a standardized SETF function definition.
  (and (standard-function-name-p name)
       (not (eq (standard-function-property name :kind) :local-function))))

(defun native-standard-operation (value)
  ;; Semantic provenance never permits removing the computed designator or
  ;; expanding its call. Its producer and ordinary value consumers stay live.
  (or (and *hir-standard-operations* (gethash value *hir-standard-operations*))
      (hir-standard-operation-leaf value)))

(defun native-packed-map-p (inputs)
  ;; Quoted data can have circular or dotted tails. Inspect only the bounded
  ;; constructor syntax implemented by the checked entry.
  (when (and (= (length inputs) 6) (eq (native-scalar-call-name inputs) 'map))
    (let ((type (hir-primary-constant (third inputs)))
          (callback (fourth inputs)))
      (when (and (consp type) (member (car type) '(vector array simple-array))
                 (consp (cdr type)))
        (let ((element (cadr type)) (tail (cddr type)))
          (when (and (consp element) (member (car element) '(signed-byte unsigned-byte))
                     (consp (cdr element)) (null (cddr element))
                     (typep (cadr element) '(integer 1 128))
                     (or (and (eq (car type) 'vector) (null tail))
                         (and (consp tail) (null (cdr tail))
                              (let ((extent (if (eq (car type) 'vector) (car tail)
                                                (cond ((eql (car tail) 1) '*)
                                                      ((and (consp (car tail)) (null (cdar tail)))
                                                       (caar tail))))))
                                (or (eq extent '*) (typep extent '(integer 0 536870910)))))))
            (dotimes (depth 32)
              (let ((source (hir-value-producer callback)))
                (unless (%hir-instruction-p source) (return nil))
                (case (hir-instruction-opcode source)
                  ((:copy :primary :values)
                   (unless (setf callback (first (hir-instruction-inputs source))) (return nil)))
                  (:function-reference
                   (let ((name (native-scalar-call-name (list nil callback))))
                     (return (or (member name '(logand logior logxor logandc1 logandc2))
                                 (and (eq (car element) 'signed-byte)
                                      (member name '(logeqv lognand lognor logorc1 logorc2)))))))
                  (otherwise (return nil)))))))))))

(defun native-search-list-code (name inputs)
  "Select a shared checked EQ/EQL search from statically known controls."
  (unless (and (member name '(member assoc)) (>= (length inputs) 4)
               (evenp (length inputs)))
    (return-from native-search-list-code nil))
  (labels ((test-name (value)
             (or (native-standard-operation value)
                 (multiple-value-bind (literal known) (hir-primary-constant value)
                   (and known (member literal '(eq eql)) literal)))))
    (let ((test 'eql) (seen nil) (negate nil))
      (loop for (key value) on (nthcdr 4 inputs) by #'cddr do
        (multiple-value-bind (keyword known) (hir-primary-constant key)
          (unless (and known (member keyword '(:key :test :test-not :allow-other-keys)))
            (return-from native-search-list-code nil))
          (unless (member keyword seen)
            (push keyword seen)
            (case keyword
              (:key
               (multiple-value-bind (key known) (hir-primary-constant value)
                 (unless (and known (null key)) (return-from native-search-list-code nil))))
              ((:test :test-not)
               (setq test (test-name value) negate (eq keyword :test-not))
               (unless (member test '(eq eql)) (return-from native-search-list-code nil)))))))
      ;; Supplying both is an error even when either value is NIL.
      (unless (and (member :test seen) (member :test-not seen))
        (+ (if (eq name 'assoc) 2 0) (if (eq test 'eql) 1 0) (if negate 4 0))))))

(defun native-list-path-code (name)
  ;; The semantic contract supplies steps in evaluation order. Its bounded
  ;; paths become the shared runtime worker's low-bit-first encoding.
  (let ((code 0) (bit 1))
    (dolist (step (standard-function-list-path name))
      (when (eq step :cdr) (incf code bit))
      (setq bit (* bit 2)))
    (+ code bit)))

(defun native-standard-effect-free-p (name arity)
  ;; All four negative facts and the accepted arity must be explicit. ANSI
  ;; inventory membership by itself supplies none of these guarantees.
  (let ((limits (standard-function-property name :arity)))
    (and limits (>= arity (car limits))
         (or (null (cdr limits)) (<= arity (cdr limits)))
         (every (lambda (property)
                  (multiple-value-bind (value known) (standard-function-property name property)
                    (and known (null value))))
                '(:reads :writes :callbacks :may-signal)))))

(defun native-special-header-mask ()
  ;; The runtime checks the separate array representation for kind 35.
  ;; The other reserved kinds have no ordinary object-header representation.
  (logior (ash 1 7) (ash 1 10) (ash 1 34) (ash 1 35) (ash 1 36)))

(defun native-cons-layout ()
  '((:hash :i32) (:car :eq) (:cdr :eq)))

(defun emit-native-object-types (&optional packed)
  ;; DIGITS and OBJ have independent canonical groups. The nonfinal pair
  ;; follows both, using the same fields as the runtime declaration.
  (dolist (byte '(#x5e #x7f 1
                 #x4e 1 #x50 0 #x5f 7
                 #x7f 0 #x7f 1 #x7c 0 #x63 0 0
                 #x6d 1 #x6d 1 #x6d 1))
    (wasm-byte byte))
  (let ((fields (native-cons-layout)))
    (dolist (byte '(#x50 0 #x5f)) (wasm-byte byte))
    (wasm-u32 (length fields))
    (dolist (field fields)
      (wasm-byte (ecase (second field) (:i32 #x7f) (:eq #x6d)))
      (wasm-byte 1)))
  ;; A nonfinal root distinguishes the public subtype from private final arrays.
  (dolist (byte '(#x50 0 #x5e #x6d 1 #x4f 1 3 #x5e #x6d 1))
    (wasm-byte byte))
  (when packed
    ;; ARRAY-BLOCKS and PACKED-VECTOR are independent final canonical types.
    (dolist (byte '(#x5e #x7b 1 #x5f 4 #x7f 1 #x7f 0 #x7f 0 #x64 5 0))
      (wasm-byte byte))))
(defun wasm-literal-operands (value)
  (wasm-local 0)
  (wasm-integer
    (or (gethash value *wasm-literal-index*)
        (setf (gethash value *wasm-literal-index*) (vector-push-extend value *wasm-literals*)))))

(defun wasm-literal (value)
  (cond ((null value) (wasm-null))
    ((and (integerp value) (<= -1073741824 value 1073741823))
     ;; Fresh literals retain immediate storage independently of the presence
     ;; of the computed-i64 boxing import.
     (wasm-integer value) (wasm-gc #x1c) (wasm-gc #x1b))
    ((and *wasm-literal-locals* (gethash value *wasm-literal-locals*))
     (wasm-local (gethash value *wasm-literal-locals*)))
    ((eq value t) (wasm-integer 1) (wasm-call "native-boolean"))
    (t (wasm-literal-operands value) (wasm-call "native-literal"))))
(defun wasm-list (values tailp)
  (declare (type list values))
  (dolist (value values) (wasm-get value))
  ;; Operands are already evaluated left to right. Build the same fresh
  ;; spine from its tail, sharing pairs of allocations across call packets,
  ;; value groups and canonical inline LIST/LIST* calls. LIST* leaves its
  ;; final operand as the shared tail instead of adding an empty tail.
  (let ((count (length values)))
    (cond (tailp (decf count))
          ((>= count 2) (wasm-call "native-list2") (decf count 2))
          (t (wasm-null)))
    (dotimes (i (ash count -1)) (wasm-call "native-cons2"))
    (when (oddp count) (wasm-call "native-cons"))))

(defun wasm-arguments (values &optional usage)
  ;; Operand effects already ran left to right. Materialize used values in
  ;; the same order, even when one checked call builds the entire packet.
  (declare (type list values))
  (let ((count (length values)) (cursor values))
    (labels ((operand (index)
               (let ((value (pop cursor)))
                 (if (or (null usage) (logbitp index usage)) (wasm-get value) (wasm-null)))))
      (cond ((or *wasm-closed-worker-functions* *wasm-fixed-call-emitter*)
             ;; Kernel workers translate only the incremental packet ABI.
             (wasm-integer count)
             (wasm-call "native-arguments")
             (dotimes (index count)
               (wasm-integer index) (operand index) (wasm-call "native-argument-set")))
            ((<= count 4)
             (dotimes (index count) (operand index))
             (wasm-call (nth count '("native-args0" "native-args1" "native-args2"
                                     "native-args3" "native-args4"))))
            (t
             ;; Leave only complete groups of four for the checked fill.
             (let ((prefix (+ 5 (rem (- count 5) 4))))
               (wasm-integer count)
               (dotimes (index prefix) (operand index))
               (dotimes (index (- 8 prefix)) (wasm-null))
               (wasm-call "native-args-prefix")
               (loop for index from prefix below count by 4 do
                 (wasm-integer index)
                 (dotimes (offset 4) (operand (+ index offset)))
                 (wasm-call "native-argument-fill4"))))))))

(defun native-call-usage (inputs)
  ;; Cached before final liveness; never recursively plan a callee here.
  (let ((target (and *wasm-argument-usages* (native-known-callee (second inputs)))))
    (when (and target (gethash target *wasm-direct-workers*)
               (eql (length (cddr inputs)) (native-fixed-arity target)))
      (gethash target *wasm-argument-usages*))))

(defun emit-native-packet-operands (inputs)
  ;; Packet helpers use the active dynamic state. Keep the ABI slot.
  (wasm-null) (wasm-get (second inputs))
  (wasm-arguments (cddr inputs) (native-call-usage inputs)))

(defun emit-native-call-operands (inputs)
  (wasm-get (second inputs))
  (let ((usage (native-call-usage inputs)))
    (loop for input in (cddr inputs) for index from 0 do
      (if (or (null usage) (logbitp index usage)) (wasm-get input) (wasm-null)))))

(defun native-inline-binary-bit-p (instruction kind)
  ;; A declaration-only opcode or identity still owns the original call's
  ;; effects when its result is dead or the calculation is loop-invariant.
  (and (not *wasm-fixed-call-emitter*)
       (case kind
         ((#x83 #x84) t)
         (#x85 (= (length (hir-instruction-inputs instruction)) 4))
         ((:left :right) (member (hir-inline-primitive instruction) '(logand logior logxor))))))

(defun native-removable-p (instruction)
  (declare (type simple-vector instruction))
  ;; Only the producer of a planned operation needs to consult its table.
  ;; A checked lexical snapshot still performs the assertion at the read.
  (case (hir-instruction-opcode instruction)
    ((:copy :cell-read)
     (not (and *wasm-checked-integer-copies*
               (gethash (hir-instruction-output instruction) *wasm-checked-integer-copies*))))
    (:function-reference
     (and *wasm-inline-references*
          (gethash (hir-instruction-output instruction) *wasm-inline-references*)))
    (:call
     (let ((kind (and *wasm-inline-simple-calls* (gethash instruction *wasm-inline-simple-calls*))))
       ;; Preserve the call's checkpoint or executable check even when its
       ;; arithmetic result, predicate or forwarded value has no consumers.
       (unless (or (and *wasm-proven-integer-arithmetic*
                        (let ((proof (gethash instruction *wasm-proven-integer-arithmetic*)))
                          (and proof (svref proof 3))))
                   (and kind
                        (or (native-inline-binary-bit-p instruction kind)
                            (member kind '(:checked-endp :endp-list :typep-cons :checked-number-predicate))
                            (and (consp kind) (plusp (cdr kind))))))
         ;; A compound LDB covers its BYTE. Forwarded field accesses have
         ;; proven fresh cons operands. Other plans name canonical operations
         ;; whose valid arguments cannot signal. Removing an unused allocation
         ;; does not give permission to hoist or share it.
         (or (and *wasm-low-field* (eq instruction (second *wasm-low-field*)))
             (and *wasm-reused-values*
                  (native-value-slot *wasm-reused-values* (hir-instruction-output instruction)))
             (and kind (not (eq kind :standard-call))
                  (or (integerp kind) (consp kind)
                      (member kind '(:true :false :left :right :cons :list :list-star
                                     :car :cdr :car-cons :cdr-cons :vector-length :evenp :oddp))
                      (native-standard-effect-free-p (hir-inline-primitive instruction)
                        (- (length (hir-instruction-inputs instruction)) 2))))))))
    ;; Entry checks are independent of parameter reads. Initializer calls
    ;; and global lookups remain live even when their results are dead.
    ((:constant :primary :truth :value-ref :values :list :capture
      :argument :argument-present :keyword-present :keyword-argument :rest-argument :dynamic-rest-argument
      :closure :cell-new :block-enter :block-environment) t)))

(defmacro native-low-field-inputs (instruction)
  (list 'and '*wasm-low-field* (list 'eq instruction '(first *wasm-low-field*))
        '(nthcdr 4 *wasm-low-field*)))

(defun native-live-inputs (instruction)
  (declare (type simple-vector instruction))
  (let ((opcode (hir-instruction-opcode instruction))
        (inputs (hir-instruction-inputs instruction))
        (selected nil))
    (case opcode
      ((:call :primary :copy :capture)
       (when (eq opcode :call)
         (let ((plan (and *wasm-reference-sites* (gethash instruction *wasm-reference-sites*))))
           (when plan
             ;; A guarded miss needs every actual and the original callee.
             (when (fifth plan) (return-from native-live-inputs (cdr inputs)))
             (let ((actuals (mapcar (lambda (index) (nth (+ 2 index) inputs)) (second plan))))
               (return-from native-live-inputs
                 (if (fourth plan) (cons (second inputs) actuals) actuals)))))
         (let ((operands (native-low-field-inputs instruction)))
           (when operands (return-from native-live-inputs operands))))
       ;; Even a capture with no explicit operands can reuse an earlier read.
       (let ((reused (and *wasm-reused-values*
                          (native-value-slot *wasm-reused-values* (hir-instruction-output instruction)))))
         (when reused (return-from native-live-inputs (list reused))))
       (unless (or (eq opcode :call) (eq opcode :capture))
         (return-from native-live-inputs inputs))
       (let ((hoisted (and *wasm-hoisted-values*
                           (native-value-slot *wasm-hoisted-values* (hir-instruction-output instruction)))))
         (when hoisted (return-from native-live-inputs (svref hoisted 5))))
       (unless (eq opcode :call) (return-from native-live-inputs inputs))
       (let ((usage (native-call-usage inputs)))
         (if usage
             ;; A zero mask still needs the callee, even with no actuals.
             (setq selected (cons (second inputs)
                              (loop for input in (cddr inputs) for index from 0
                                    when (logbitp index usage) collect input)))
             (let ((kind (and *wasm-inline-simple-calls* (gethash instruction *wasm-inline-simple-calls*))))
               (when (or kind (and *wasm-inline-vector-calls* (gethash instruction *wasm-inline-vector-calls*)))
                 ;; Inline primitives need neither the callee nor the dynamic
                 ;; environment. Effectful operands remain independent roots.
                 (return-from native-live-inputs
                   (cond
                     ((or (member kind '(:true :false))
                          (and (consp kind) (member (car kind) '(:true :false)))) nil)
                     ((or (eq kind :typep-cons)
                          (and (member kind '(#x86 #x87))
                               (or (and *wasm-proven-integer-arithmetic*
                                        (gethash instruction *wasm-proven-integer-arithmetic*))
                                   (multiple-value-bind (low high known)
                                       (hir-integer-bounds
                                         (if *wasm-inferred-types* (gethash (fourth inputs) *wasm-inferred-types* t)
                                             (hir-value-type (fourth inputs))))
                                     (and known (= low high))))))
                      (list (third inputs)))
                     (t (cddr inputs)))))))))
      (:values
       (return-from native-live-inputs
         (if (and inputs (native-value-slot *wasm-scalar-groups* (hir-instruction-output instruction)))
             (list (first inputs)) inputs)))
      (:branch
       (let ((test (native-active-branch-test instruction)))
         (return-from native-live-inputs
           (cond
             ((second test)
              (let ((record (and *wasm-hoisted-values*
                                 (native-value-slot *wasm-hoisted-values* (hir-instruction-output (second test))))))
                (if (and record (svref record 6)) (svref record 5)
                    (cddr (hir-instruction-inputs (second test))))))
             (test (list (first test)))
             ((or (eq (first (hir-instruction-attributes instruction)) (second (hir-instruction-attributes instruction)))
                  (nth-value 1 (native-proven-truth (first inputs) (hir-instruction-safety-level instruction)))) nil)
             (t inputs)))))
      (:closure
       (return-from native-live-inputs
         (unless (and *wasm-closed-worker-functions*
                      (gethash (first (hir-instruction-attributes instruction)) *wasm-closed-worker-functions*))
           inputs)))
      (:block-return
       ;; Only the incoming value crosses an uncaptured lexical exit.
       (when (hir-instruction-attributes instruction)
         (return-from native-live-inputs (list (third inputs)))))
      ((:global-read :global-write :multiple-value-call))
      (otherwise (return-from native-live-inputs inputs)))
    ;; Globals and calls can use active state. A nonlocal exit needs the
    ;; token and any values. Keep independent restore edges unchanged.
    (cond
      ((or (and (eq opcode :call)
                (or (native-value-slot *wasm-single-calls* (hir-instruction-output instruction))
                    (member instruction *wasm-tail-calls* :test #'eq)))
           (native-tail-environment-p (first inputs) (hir-value-owner (first inputs)) 32))
       (or selected (cdr inputs)))
      (selected (cons (first inputs) selected))
      (t inputs))))

(defun native-direct-cells (function)
  (declare (type simple-vector function))
  ;; Uncaptured bindings use mutable Wasm locals. Unassigned captured
  ;; bindings carry their value directly through closure environments, since
  ;; the private binding cell has no observable identity. Mutation of the
  ;; value itself remains visible through the same object reference.
  (let ((cells (native-value-table function)))
    (dolist (binding (hir-function-bindings function))
      (when (and (hir-binding-cell binding)
                 (or (not (hir-binding-captured-p binding))
                     (not (hir-binding-assigned-p binding))))
        (setf (native-value-slot cells (hir-binding-cell binding)) t)))
    (dolist (value (hir-function-values function))
      (let ((producer (hir-value-producer value)))
        (when (and (%hir-instruction-p producer)
                   (eq (hir-instruction-opcode producer) :capture))
          (let ((binding (second (hir-instruction-attributes producer))))
            (when (and (%hir-binding-p binding) (not (hir-binding-assigned-p binding)))
              (setf (native-value-slot cells value) t))))))
    cells))

(defun native-reachable-blocks (function)
  ;; A captured exit can enter a block unreachable by ordinary branches.
  ;; Such landings need dispatch even when the ordinary graph is acyclic.
  (let ((targets (native-block-targets function)))
    (multiple-value-bind (forward order)
        (hir-forward-blocks function (mapcar (lambda (target) (hir-target-block target)) targets))
      (values targets (unless targets forward) order))))

(defun native-loop-region-order (function blocks region regions)
  (declare (type simple-vector function) (type list blocks regions)
           (type (or null simple-vector) region))
  ;; Collapse immediate child loops. Ignore this region's return edges and
  ;; exits; its parent's ordering accounts for those exits. Remaining cycles
  ;; reject the whole structured layout.
  (let* ((members (and region (svref region 1))) (header (and region (svref region 0)))
         (nodes (make-array (hir-function-block-count function) :initial-element nil))
         (edges (make-array (hir-function-block-count function) :initial-element nil))
         (incoming (make-array (hir-function-block-count function) :initial-element 0))
         (entry (or header (hir-function-entry function))) (count 0) (order nil) (work nil))
    (declare (type simple-vector nodes edges incoming entry) (type list order work)
             (type (unsigned-byte 32) count))
    (dolist (child regions)
      (when (eq (svref child 2) region)
        (dolist (block blocks)
          (let ((id (hir-block-id block)))
            (declare (type (unsigned-byte 32) id))
            (when (svref (the simple-vector (svref child 1)) id)
              (setf (svref nodes id) (svref child 0)))))))
    (dolist (block blocks)
      (let ((id (hir-block-id block)))
        (declare (type (unsigned-byte 32) id))
        (when (or (null members) (svref (the simple-vector members) id))
          (let ((from (or (svref nodes id) block)))
            (when (eq from block) (incf count))
            (dolist (target (hir-instruction-attributes (hir-block-terminator block)))
              (let* ((next (hir-block-id target)) (to (or (svref nodes next) target)))
                (declare (type (unsigned-byte 32) next))
                (when (and (or (null members) (svref (the simple-vector members) next))
                           (not (eq target header))
                           (not (and (svref nodes id) (eq from to))))
                  (push to (svref edges (the (unsigned-byte 32) (hir-block-id from))))
                  (incf (svref incoming (the (unsigned-byte 32) (hir-block-id to)))))))))))
    (when (and (or (null (svref nodes (the (unsigned-byte 32) (hir-block-id entry))))
                   (eq entry (svref nodes (the (unsigned-byte 32) (hir-block-id entry)))))
               (zerop (the (unsigned-byte 33) (svref incoming (the (unsigned-byte 32) (hir-block-id entry))))))
      (push entry work))
    (loop while work do
      (let ((block (pop work)))
        (push block order)
        (dolist (target (svref edges (the (unsigned-byte 32) (hir-block-id block))))
          (let* ((id (hir-block-id target)) (n (svref incoming id)))
            (declare (type (unsigned-byte 32) id) (type (unsigned-byte 33) n))
            (let ((next (1- n)))
              (declare (type (unsigned-byte 33) next))
              (setf (svref incoming id) next) (when (zerop next) (push target work)))))))
    (when (= count (length order)) (nreverse order))))

(defun native-loop-plan (function blocks)
  (declare (type simple-vector function) (type list blocks))
  ;; In reverse postorder, an edge to an already visited block closes a
  ;; cycle. Group these edges by header, then check dominance while building
  ;; each natural loop. Irreducible control keeps the dispatcher.
  (when (or (>= (hir-function-debug-level function) 2)
            (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*))
            (> (hir-function-block-count function) 16384))
    (return-from native-loop-plan nil))
  (let ((alive (make-array (hir-function-block-count function) :initial-element nil))
        (candidates (make-array (hir-function-block-count function) :initial-element nil))
        (work nil) (groups nil) (regions nil) (fuel 65536))
    (declare (type simple-vector alive candidates) (type list work groups regions)
             (type (integer -1 65536) fuel))
    (dolist (block blocks)
      (setf (svref alive (the (unsigned-byte 32) (hir-block-id block))) t)
      (dolist (target (hir-instruction-attributes (hir-block-terminator block)))
        (let ((id (hir-block-id target)))
          (declare (type (unsigned-byte 32) id))
          (when (svref alive id)
            ;; Structured polling recognizes latches by their original IDs.
            (when (> id (hir-block-id block)) (return-from native-loop-plan nil))
            (unless (svref candidates id)
              (push (setf (svref candidates id) (list target)) groups))
            (push block (cdr (svref candidates id)))))))
    ;; Bound region storage, pair comparisons, ordering work and recursion.
    (when (or (null groups) (> (length groups) 16)
              (> (* (1+ (length groups)) (length blocks)) 32768))
      (return-from native-loop-plan nil))
    (dolist (group groups)
      (let ((header (car group))
            (members (make-array (hir-function-block-count function) :initial-element nil)))
        (declare (type simple-vector members header))
        (setq work (cdr group))
        (loop while work do
          (when (minusp (decf fuel)) (return-from native-loop-plan nil))
          (let* ((block (pop work)) (id (hir-block-id block)))
            (declare (type simple-vector block) (type (unsigned-byte 32) id))
            (unless (svref members id)
              (setf (svref members id) t)
              (unless (eq block header)
                ;; A path from entry to a latch which avoids the header
                ;; disproves dominance. Predecessors were rebuilt from the
                ;; checked terminators. Only reachable ones participate.
                (when (eq block (hir-function-entry function)) (return-from native-loop-plan nil))
                (dolist (previous (hir-block-predecessors block))
                  (when (svref alive (the (unsigned-byte 32) (hir-block-id previous))) (push previous work)))))))
        ;; Header, membership, parent, ordered immediate body nodes.
        (push (vector header members nil nil) regions)))
    (dolist (region regions)
      (dolist (other regions)
        (unless (eq region other)
          (let ((overlap nil) (only-region nil) (only-other nil))
            (dolist (block blocks)
              (when (minusp (decf fuel)) (return-from native-loop-plan nil))
              (let* ((id (hir-block-id block))
                     (left (svref (the simple-vector (svref region 1)) id))
                     (right (svref (the simple-vector (svref other 1)) id)))
                (declare (type (unsigned-byte 32) id))
                (cond ((and left right) (setq overlap t))
                      (left (setq only-region t)) (right (setq only-other t)))))
            (when overlap
              (when (or (and only-region only-other) (not (or only-region only-other)))
                (return-from native-loop-plan nil))
              (cond
                ((not only-region)
                 (when (svref (the simple-vector (svref region 1))
                              (the (unsigned-byte 32) (hir-block-id (svref other 0))))
                   (return-from native-loop-plan nil))
                 (let ((parent (svref region 2)))
                   (when (or (null parent)
                             (svref (the simple-vector (svref parent 1))
                                    (the (unsigned-byte 32) (hir-block-id (svref other 0)))))
                     (setf (svref region 2) other))))
                ((svref (the simple-vector (svref other 1))
                        (the (unsigned-byte 32) (hir-block-id (svref region 0))))
                 (return-from native-loop-plan nil))))))))
    (let ((outer (native-loop-region-order function blocks nil regions))
          (by-header (make-array (hir-function-block-count function) :initial-element nil)))
      (declare (type simple-vector by-header))
      (unless outer (return-from native-loop-plan nil))
      (dolist (region regions)
        (let ((order (native-loop-region-order function blocks region regions)))
          (unless order (return-from native-loop-plan nil))
          (setf (svref region 3) order
                (svref by-header (the (unsigned-byte 32) (hir-block-id (svref region 0)))) region)))
      ;; Keep the one complete reachability set for later predecessor audits.
      ;; Drop the individual loop membership sets and parent links.
      (dolist (region regions) (setf (svref region 1) alive (svref region 2) nil))
      (cons outer by-header))))

(defun native-live-values (function &optional dynamic-bindings blocks)
  (declare (type simple-vector function) (type list blocks))
  ;; Drain dependencies as each root is visited. A demanded output already
  ;; accounts for its producer's inputs, even if the producer has effects.
  ;; Until a slot is popped it links the next pending value. T ends the
  ;; chain and also denotes a completed value. No links escape the pass.
  (let ((live (native-value-table function)) (work t))
    (dolist (block (or blocks (hir-function-blocks function)))
      (let ((environment (and dynamic-bindings (hir-block-environment block)))
            (instruction (hir-block-terminator block))
            (remaining (hir-block-instructions block)))
        (when (and environment (not (native-value-slot live environment)))
          (setf (native-value-slot live environment) work)
          (setq work environment))
        ;; Terminators are unconditional roots. After the worklist drains,
        ;; continue the block scan without allocating a list of roots.
        (loop
          (when instruction
            (dolist (input (native-live-inputs instruction))
              (unless (native-value-slot live input)
                (setf (native-value-slot live input) work)
                (setq work input))))
          (cond
            ((not (eq work t))
             (let* ((value work) (producer (hir-value-producer value)))
               (setq work (native-value-slot live value))
               (setf (native-value-slot live value) t)
               (setq instruction (and (%hir-instruction-p producer) producer))))
            (remaining
             (setq instruction (pop remaining))
             (when (or (native-value-slot live (hir-instruction-output instruction))
                       (native-removable-p instruction))
               (setq instruction nil)))
            (t (return))))))
    live))

(defun native-local-layout (function blocks offset)
  (declare (type simple-vector function) (type list blocks) (type (unsigned-byte 32) offset))
  ;; Reuse temporary locals whose entire lifetime is inside one basic block.
  ;; Bindings, dynamic scopes, block arguments and cross-block values keep
  ;; dedicated locals, so loops and nonlocal exits need no interval heuristics.
  ;; Compounded LDB reads the original arithmetic operands at its own position.
  (let ((owners (native-value-table function)) (last-use (native-value-table function))
        (locals (native-value-table function)) (aliases (native-value-table function)) (count 0))
    (declare (type simple-vector owners last-use locals aliases) (type (unsigned-byte 32) count))
    (dolist (block blocks)
      (let ((position 0))
        (declare (type (unsigned-byte 32) position))
        (dolist (instruction (append (hir-block-instructions block) (list (hir-block-terminator block))))
          (let* ((reused (and *wasm-reused-values*
                              (native-value-slot *wasm-reused-values* (hir-instruction-output instruction))))
                 (inputs (unless reused
                           (or (native-low-field-inputs instruction)
                               (hir-instruction-inputs instruction)))))
          (dolist (original (cons (unless reused (hir-instruction-output instruction)) inputs))
            (let ((value (if (and original *wasm-reused-values*)
                             (or (native-value-slot *wasm-reused-values* original) original) original)))
            (when value
              (let ((owner (native-value-slot owners value)))
                  (setf (native-value-slot owners value) (if (or (null owner) (eq owner block)) block :shared))))))
          (dolist (input inputs)
            (let ((value (if *wasm-reused-values* (or (native-value-slot *wasm-reused-values* input) input) input)))
              (setf (native-value-slot last-use value) position))))
          (incf position))))
    (dolist (value (hir-function-values function))
      (when (and (native-value-slot *wasm-live-values* value) (not (native-value-slot *wasm-inline-constants* value))
                 (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))))
        (let* ((producer (hir-value-producer value))
               (alias (and (%hir-instruction-p producer)
                        (member (hir-instruction-opcode producer) '(:block-enter :block-environment))
                        (not (hir-target-captured-p (first (hir-instruction-attributes producer))))
                        (first (hir-instruction-inputs producer)))))
          (cond (alias (setf (native-value-slot aliases value) alias))
                ((or (member (hir-value-kind value) '(:dynamic :cell)) (native-value-slot *wasm-local-cells* value) (%hir-block-p producer)
                     (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value))
                     (eq value (hir-function-environment function))
                     (eq (native-value-slot owners value) :shared))
                 (setf (native-value-slot locals value) (+ offset count)) (incf count))))))
    (let ((pinned count))
      (declare (type (unsigned-byte 32) pinned))
      (dolist (block blocks)
        (let* ((instructions (append (hir-block-instructions block) (list (hir-block-terminator block))))
               (even (make-array (1+ (length instructions)) :initial-element nil))
               (odd (make-array (1+ (length instructions)) :initial-element nil))
               (free (loop for i from pinned below count collect (+ offset i))) (position 0))
          (declare (type simple-vector even odd) (type (unsigned-byte 32) position)
                   (type list instructions free))
          (dolist (instruction instructions)
            ;; The old active-list scan reversed survivors each instruction.
            ;; Birth-parity buckets reproduce its exact free-list order while
            ;; touching only locals that expire here, not all survivors.
            (setq free (if (evenp position)
                           (nconc (aref even position) (nreconc (aref odd position) free))
                           (nconc (aref odd position) (nreconc (aref even position) free))))
            (setf (aref even position) nil (aref odd position) nil)
            (let ((output (hir-instruction-output instruction)))
              (when (and output (native-value-slot *wasm-live-values* output)
                         (not (native-value-slot *wasm-inline-constants* output))
                         (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output)))
                         (not (native-value-slot locals output)) (not (native-value-slot aliases output)))
                (let ((index (if free (pop free) (prog1 (+ offset count) (incf count)))))
                  (setf (native-value-slot locals output) index)
                  ;; Inputs expire before this instruction stores its result.
                  ;; An unused result cannot expire before its own creation.
                  (push index (aref (if (evenp position) even odd)
                               (max (1+ position) (or (native-value-slot last-use output) position)))))))
            (incf position)))))
    (dolist (value (hir-function-values function))
      (let* ((alias (native-value-slot aliases value))
             (local (when alias (native-value-slot locals alias))))
        (when alias
          (if local
            (setf (native-value-slot locals value) local)
            (progn
              ;; HIR IDs need not follow definition order. Resolve the complete
              ;; environment-alias chain before assigning a local, then compress
              ;; that path so later resolutions do not repeat the traversal.
              (loop repeat (length aliases)
                    for next = (native-value-slot aliases alias)
                    while next do (setq alias next)
                    finally (when next (error "Circular native local aliases.")))
              (loop for current = value then next
                    for next = (native-value-slot aliases current)
                    while next do
                      (setf (native-value-slot aliases current) alias
                            (native-value-slot locals current) (native-value-slot locals alias))))))))
    (values locals count)))

(defun native-inline-constants (function blocks)
  (declare (type simple-vector function) (type list blocks))
  ;; Literal lookup is pure and always returns the same object. A single use
  ;; needs no temporary local; NIL is cheaper to recreate at any number of uses.
  (let ((uses (native-value-table function 0)) (constants (native-value-table function))
        (cell-write-p nil))
    (dolist (block blocks)
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        ;; Direct cell writes can read their value twice in the emitter.
        (let ((weight (if (eq (hir-instruction-opcode instruction) :cell-write)
                          (progn (setq cell-write-p t) 2)
                          1)))
          (dolist (input (hir-instruction-inputs instruction))
            (incf (native-value-slot uses input) weight)))))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (and (eq (hir-instruction-opcode instruction) :constant)
                   (or (null (first (hir-instruction-attributes instruction)))
                       (= (native-value-slot uses (hir-instruction-output instruction)) 1)))
          (setf (native-value-slot constants (hir-instruction-output instruction)) t))))
    (values constants cell-write-p)))

(defun native-single-calls (function scalar)
  (declare (type simple-vector function scalar))
  ;; Multiple-value packets are only needed when a consumer observes the
  ;; group. Do not allocate a packet merely to extract its primary value.
  ;; Keep this representation choice local to emission: HIR remains reusable.
  (let ((calls (native-value-table function)))
    (dolist (value (hir-function-values function))
      (let ((producer (hir-value-producer value)))
        (when (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :call)
                   (<= (length (hir-instruction-inputs producer)) 18) (native-value-slot scalar value))
          (setf (native-value-slot calls value) t))))
    calls))

(defun native-active-branch-test (end &optional consumed)
  ;; Liveness and emission agree when the terminator evaluates its test.
  ;; Check exact consumed identity before spending a proof query per instruction.
  (let ((test (and end *wasm-branch-tests*
                   (eq (hir-instruction-opcode end) :branch)
                   (gethash end *wasm-branch-tests*))))
    (when (and test (or (null consumed) (member consumed (fifth test) :test #'eq))
               (not (eq (first (hir-instruction-attributes end))
                        (second (hir-instruction-attributes end))))
               (not (nth-value 1
                      (native-proven-truth (first (hir-instruction-inputs end))
                                           (hir-instruction-safety-level end)))))
      test)))

(defun native-branch-polls-p (block end regions)
  ;; A low block number can also denote a forward lexical exit. Direct
  ;; acyclic code never polls here. Structured code tests loop headers,
  ;; and the dispatcher still polls before any numerically backward edge.
  (and (not (eq regions :forward))
       (some (lambda (target)
               (and (<= (hir-block-id target) (hir-block-id block))
                    (or (not regions) (svref regions (hir-block-id target)))))
             (hir-instruction-attributes end))))

(defun native-plan-branch-tests (function blocks regions)
  (declare (type simple-vector function) (type list blocks))
  ;; The bounded suffix belongs to this block, and every erased result has
  ;; exactly one use. NOT/NULL are the canonical total :NULL inline plan.
  (when (or (>= (hir-function-debug-level function) 2)
            (not (some (lambda (block)
                         (eq (hir-instruction-opcode (hir-block-terminator block)) :branch)) blocks)))
    (return-from native-plan-branch-tests nil))
  (let ((uses (native-value-table function 0)) (tests (make-hash-table :test 'eq)))
    (declare (type simple-vector uses) (type hash-table tests))
    (dolist (block blocks)
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (dolist (input (hir-instruction-inputs instruction))
          (incf (native-value-slot uses input)))))
    (dolist (block blocks)
      (let ((end (hir-block-terminator block)))
        (when (and (eq (hir-instruction-opcode end) :branch)
                   (not (eq (first (hir-instruction-attributes end))
                            (second (hir-instruction-attributes end))))
                   (not (nth-value 1
                          (native-proven-truth (first (hir-instruction-inputs end))
                                               (hir-instruction-safety-level end)))))
          (let* ((original (first (hir-instruction-inputs end))) (value original)
                 (call nil) (kind nil) (inverted nil) (consumed nil) (fuel 32))
            (dolist (instruction (reverse (hir-block-instructions block)))
              (when (zerop fuel) (return))
              (decf fuel)
              (unless (and (eq (hir-instruction-output instruction) value)
                           (= (native-value-slot uses value) 1)
                           (not (and *wasm-checked-integer-copies*
                                     (gethash value *wasm-checked-integer-copies*))))
                (return))
              (let ((opcode (hir-instruction-opcode instruction))
                    (inputs (hir-instruction-inputs instruction)))
                (cond
                  ((or (member opcode '(:copy :truth))
                       (and (eq opcode :primary)
                            (or (native-value-slot *wasm-scalar-groups* (first inputs))
                                (native-value-slot *wasm-single-calls* (first inputs)))))
                   (setq value (first inputs)))
                  ((and (eq opcode :call)
                        (eq (gethash instruction *wasm-inline-simple-calls*) :null)
                        (= (length inputs) 3))
                   (push instruction consumed)
                   (setq inverted (not inverted) value (third inputs)))
                  ((and (eq opcode :call)
                        (let ((plan (gethash instruction *wasm-inline-simple-calls*)))
                          (when (or (and (integerp plan) (< plan #x60))
                                    (member plan '(:true :false :evenp :oddp :eq :eql :consp :symbolp
                                                   :checked-endp :endp-list))
                                    ;; A backward branch can poll before the
                                    ;; terminator tests the result. Keep a
                                    ;; checked test on its original side.
                                    (and (or (and (member plan '(:atom :listp))
                                                  (native-stable-predicate-p plan))
                                             (consp plan)
                                             (member plan '(:checked-number-predicate :less-real :greater-real :not-greater-real :not-less-real
                                                       :proven-less-int64 :proven-greater-int64
                                                       :proven-not-greater-int64 :proven-not-less-int64)))
                                         (not (native-branch-polls-p block end regions))))
                            (setq call instruction kind plan)
                            (push instruction consumed))))
                   (return))
                  (t (return)))))
            (when (or call (not (eq value original)))
              ;; A backward edge may poll before evaluating its branch. Keep
              ;; the checked operation at its original call on those edges.
              (when (and (eq kind :checked-endp)
                         (not (native-branch-polls-p block end regions)))
                (setq kind :checked-endp-edge))
              (setf (gethash end tests) (list value call kind inverted consumed)))))))
    tests))

(defun native-stable-predicate-p (kind)
  ;; These canonical plans inspect immutable values or object identity/tags.
  ;; Mutable contents, allocation, general calls and checked accesses are out.
  (or (and (integerp kind) (<= #x50 kind #x59))
      ;; Integer-only parity plans carry their own checked type proof.
      (member kind '(:evenp :oddp))
      (let* ((entry (assoc kind '((:eq eq 2) (:eql eql 2) (:null null 1)
                                  (:consp consp 1) (:atom atom 1) (:listp listp 1)
                                  (:functionp functionp 1) (:simple-vector-p simple-vector-p 1)
                                  (:vectorp vectorp 1) (:stringp stringp 1) (:symbolp symbolp 1)
                                  (:integerp integerp 1) (:characterp characterp 1))))
             (name (second entry)))
        (and entry (standard-function-property name :truth-result)
             (native-standard-effect-free-p name (third entry))))))

(defun native-predicate-source (value reused &optional retain-checks)
  (declare (type simple-vector value) (type (or null simple-vector) reused))
  (loop repeat 32 do
    (when (and retain-checks *wasm-checked-integer-copies*
               (gethash value *wasm-checked-integer-copies*))
      (return))
    (let* ((previous (and reused (native-value-slot reused value)))
           (producer (hir-value-producer value)))
      (cond (previous (setq value previous))
            ((and (%hir-instruction-p producer)
                  (or (eq (hir-instruction-opcode producer) :copy)
                      (and (eq (hir-instruction-opcode producer) :primary)
                           (native-value-slot *wasm-scalar-groups* (first (hir-instruction-inputs producer))))))
             (setq value (first (hir-instruction-inputs producer))))
            (t (return)))))
  value)

(defun native-predicate-key (scope instruction constants reused)
  (declare (type simple-vector instruction) (type hash-table constants))
  (when (eq (hir-instruction-opcode instruction) :capture)
    (return-from native-predicate-key (list* scope :capture (hir-instruction-attributes instruction))))
  (let ((key (list scope (gethash instruction *wasm-inline-simple-calls*))))
    (dolist (input (cddr (hir-instruction-inputs instruction)))
      (let* ((source (native-predicate-source input reused)) (producer (hir-value-producer source))
             (id (hir-value-id source)))
        (when (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant))
          ;; EQ keys preserve literal identity without traversing mutable or
          ;; cyclic quoted objects. Their canonical value ID is function-local.
          (let ((literal (first (hir-instruction-attributes producer))))
            (setq id (or (gethash literal constants) (setf (gethash literal constants) id)))))
        (push id key)))
    key))

(defun native-plan-cons-forwarding (function blocks)
  "Forward fields of fresh conses within a block, before any possible mutation.
Only canonical INLINE allocations and accesses participate. Unknown effects
discard the field facts; transparent SSA copies preserve their observations.
Liveness can then remove an allocation whose identity is never observed."
  (declare (type simple-vector function) (type list blocks))
  (unless (and *wasm-cons-forward-blocks* (plusp (hash-table-count *wasm-cons-forward-blocks*)))
    (return-from native-plan-cons-forwarding nil))
  (let ((reused nil) (fuel 4096))
    (declare (type (or null simple-vector) reused) (type (integer -1 4096) fuel))
    (dolist (block blocks)
      (when (gethash block *wasm-cons-forward-blocks*)
      (let ((origins nil))
        (declare (type (or null hash-table) origins))
        (dolist (instruction (hir-block-instructions block))
          (when (minusp (decf fuel)) (return-from native-plan-cons-forwarding reused))
          (let* ((opcode (hir-instruction-opcode instruction)) (inputs (hir-instruction-inputs instruction))
                 (output (hir-instruction-output instruction))
                 (kind (and (eq opcode :call) (gethash instruction *wasm-inline-simple-calls*)))
                 (origin (and origins
                           (gethash (if (eq opcode :call) (third inputs) (first inputs)) origins))))
            (cond
              ((eq kind :cons)
               (unless origins (setq origins (make-hash-table :test 'eq)))
               (setf (gethash output origins) (cddr inputs)))
              ((and origin (member opcode '(:primary :copy)))
               (setf (gethash output origins) origin))
              ((and origin (member kind '(:car :cdr :car-cons :cdr-cons :checked-car :checked-cdr)))
               (let ((value (if (member kind '(:car :car-cons :checked-car)) (first origin) (second origin))))
                 (unless reused (setq reused (native-value-table function)))
                 ;; Reuse tables have direct targets. If a long chain exceeds
                 ;; this bound, leave the ordinary access in place.
                 (loop repeat 32 for previous = (native-value-slot reused value)
                       while previous do (setq value previous))
                 (unless (native-value-slot reused value)
                   (compiler-statistic :planning/cons-field-forward kind)
                   (setf (native-value-slot reused output) value)
                   (let ((nested (gethash value origins)))
                     (when nested (setf (gethash output origins) nested))))))
              ((and origins (not (native-removable-p instruction)))
               (clrhash origins))))))))
    reused))

(defun native-plan-predicate-reuse (function blocks)
  (declare (type simple-vector function) (type list blocks))
  (when (or (>= (hir-function-debug-level function) 2)
            (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*)))
    (return-from native-plan-predicate-reuse nil))
  (let ((seen nil) (constants nil) (reused (native-plan-cons-forwarding function blocks)) (fuel 4096))
    (declare (type (or null hash-table) seen constants) (type (or null simple-vector) reused)
             (type (integer 0 4096) fuel))
    (dolist (block blocks)
      (let ((first nil) (first-epoch 0) (started nil) (epoch 0))
        (declare (type (integer 0 4096) epoch first-epoch))
        (dolist (instruction (hir-block-instructions block))
          ;; Cheap tag tests are rematerialized across effectful operations:
          ;; keeping their result alive can cost more code than recomputing it.
          (unless (native-removable-p instruction)
            (when (= epoch 4096) (return-from native-plan-predicate-reuse reused))
            (incf epoch))
          (let* ((output (hir-instruction-output instruction))
                 (capture (and output (eq (hir-instruction-opcode instruction) :capture)
                               (eq (hir-value-type output) t)
                               (not (eq (hir-value-kind output) :multiple))))
                 (kind (if capture :capture
                           (and (eq (hir-instruction-opcode instruction) :call)
                                (gethash instruction *wasm-inline-simple-calls*)))))
            ;; A closure's binding slots are immutable; a captured cell's
            ;; contents are not. Reuse only the slot read, leaving every cell
            ;; read/write and its ordering intact. Public HIR validation keeps
            ;; capture indices out of the private child-cache slot.
            (when (and kind (or capture (native-stable-predicate-p kind))
                       (native-value-slot *wasm-live-values* (hir-instruction-output instruction))
                       (or capture (native-value-slot *wasm-scalar-groups* (hir-instruction-output instruction))))
              (when (zerop fuel) (return-from native-plan-predicate-reuse reused))
              (decf fuel)
              (if (null first)
                  (setq first instruction first-epoch epoch)
                  (progn
                    ;; Most blocks have at most one live predicate. Allocate no
                    ;; keys/table until a second candidate makes reuse possible.
                    (unless started
                      (unless seen (setq seen (make-hash-table :test 'equal)
                                         constants (make-hash-table :test 'eq)))
                      (let ((scope (if (member (gethash first *wasm-inline-simple-calls*)
                                                '(:null :consp :simple-vector-p :vectorp :stringp :symbolp :integerp :characterp))
                                       (cons (hir-block-id block) first-epoch) (hir-block-id block))))
                        (setf (gethash (native-predicate-key scope first constants reused) seen)
                              (hir-instruction-output first)))
                      (setq started t))
                    (let* ((scope (if (member kind '(:null :consp :simple-vector-p :vectorp :stringp :symbolp :integerp :characterp))
                                      (cons (hir-block-id block) epoch) (hir-block-id block)))
                           (key (native-predicate-key scope instruction constants reused))
                           (previous (gethash key seen)))
                      (if previous
                          (progn
                            (compiler-statistic :planning/predicate-reuse kind)
                            (unless reused (setq reused (native-value-table function)))
                            (setf (native-value-slot reused (hir-instruction-output instruction)) previous))
                          (setf (gethash key seen) (hir-instruction-output instruction)))))))))))
    reused))

(defun native-predicate-aliases (function blocks reused)
  (declare (type simple-vector function reused) (type list blocks))
  ;; Flatten transparent copies of reused boolean results to the original
  ;; scalar value. Keep aliases within its block: their execution counts and
  ;; definition order then agree, including when the block is in a loop. All
  ;; targets remain original scalar results, so alias lookups are one-hop.
  (let ((roots (make-hash-table :test 'eq)))
    (dolist (value (hir-function-values function))
      (let ((previous (native-value-slot reused value)))
        (when previous (setf (gethash previous roots) t))))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (let ((output (hir-instruction-output instruction)) (inputs (hir-instruction-inputs instruction)))
          (when (gethash output roots) (setf (gethash output roots) block))
          (when (and (native-value-slot *wasm-live-values* output)
                     (not (and *wasm-checked-integer-copies*
                               (gethash output *wasm-checked-integer-copies*)))
                     (or (eq (hir-instruction-opcode instruction) :copy)
                         (and (eq (hir-instruction-opcode instruction) :primary)
                              (native-value-slot *wasm-scalar-groups* (first inputs)))))
            (let ((source (native-predicate-source (first inputs) reused)))
              (when (eq block (gethash source roots))
                (setf (native-value-slot reused output) source)))))))
    reused))

(defun native-secondary-uses (function)
  ;; Audit raw operands, including terminators and unreachable blocks. An
  ;; incomplete audit cannot establish absence of use. Copied workers share
  ;; their original blocks, values and capture/landing barriers.
  (let ((owner (or (and *wasm-worker-origins* (gethash function *wasm-worker-origins*))
                   function))
        (fuel (- 4096 (hir-function-value-count function))))
    (when (or (minusp fuel) *compiler-bootstrapping* *wasm-debug*
              (>= (hir-function-debug-level function) 2)
              *wasm-fixed-call-emitter* *wasm-closed-worker-functions*
              (null *wasm-optimization-barriers*)
              (gethash owner *wasm-optimization-barriers*))
      (return-from native-secondary-uses nil))
    (let ((uses (native-value-table function)))
      (dolist (block (hir-function-blocks function))
        (when (minusp (decf fuel)) (return-from native-secondary-uses nil))
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (when (or (minusp (decf fuel))
                    (member (hir-instruction-opcode instruction) '(:debug-step :debug-resume)))
            (return-from native-secondary-uses nil))
          (dolist (input (hir-instruction-inputs instruction))
            (when (minusp (decf fuel)) (return-from native-secondary-uses nil))
            (setf (native-value-slot uses input)
              (if (native-value-slot uses input) t instruction)))))
      uses)))

(defun native-full-groups (function &optional omit-dead-secondaries)
  (declare (type simple-vector function))
  ;; Propagate multiple-value demand backwards through joins. An IF used in
  ;; a single-value context must not force each arm through the full protocol.
  (let ((full (native-value-table function)) (sources (native-value-table function))
        (work nil) (uses (and omit-dead-secondaries :pending)))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (let* ((opcode (hir-instruction-opcode instruction))
               (target (and (member opcode '(:jump :block-return))
                            (first (hir-instruction-attributes instruction))))
               (parameter (and target (first (hir-block-parameters target)))))
          (cond
            (parameter
             (push (if (eq opcode :jump) (first (hir-instruction-inputs instruction))
                       (third (hir-instruction-inputs instruction))) (native-value-slot sources parameter)))
            ((not (or (eq opcode :primary)
                      ;; A secondary extraction and its sole unread lexical
                      ;; initializer cell can both disappear in emission.
                      (and uses (eq opcode :value-ref)
                           (plusp (first (hir-instruction-attributes instruction)))
                           (progn
                             (when (eq uses :pending) (setq uses (native-secondary-uses function)))
                             uses)
                           (let* ((value (hir-instruction-output instruction))
                                  (use (native-value-slot uses value)))
                             (and (not (gethash value *wasm-optimization-barriers*))
                                  (or (null use)
                                      (and (not (eq use t))
                                           (eq (hir-instruction-opcode use) :cell-new)
                                           (let ((cell (hir-instruction-output use))
                                                 (binding (first (hir-instruction-attributes use))))
                                             (and (eq cell (hir-binding-cell binding))
                                                  (not (hir-binding-special-p binding))
                                                  (not (hir-binding-captured-p binding))
                                                  (not (gethash cell *wasm-optimization-barriers*))
                                                  (not (native-value-slot uses cell)))))))))
                      (and (eq opcode :return) *wasm-primary-functions*
                           (gethash function *wasm-primary-functions*))))
             (dolist (input (hir-instruction-inputs instruction))
               (when (eq (hir-value-kind input) :multiple) (push input work))))))))
    (loop while work do
      (let ((value (pop work)))
        (unless (native-value-slot full value)
          (setf (native-value-slot full value) t)
          (dolist (source (native-value-slot sources value)) (push source work)))))
    full))

(defun native-proven-truth (value safety)
  "Return primary truth and a proof flag, without evaluating user code."
  (declare (type simple-vector value) (type (integer 0 3) safety))
  ;; Declarations can justify removing this test only under its safety
  ;; contract. The inferred facts already account for writes, escaping
  ;; functions and closed calls; opaque types supply no proof.
  (when (and (zerop safety) *wasm-inferred-types*)
    (let ((type (gethash value *wasm-inferred-types* t)))
      (unless (eq type t)
        (cond ((hir-type-proves-p type '(not null)) (return-from native-proven-truth (values t t)))
              ((hir-type-proves-p type 'null) (return-from native-proven-truth (values nil t)))))))
  (loop repeat 32 do
    ;; These premises come from an executed branch, independently of any
    ;; unchecked declaration. Private-cell writes, capture and joins already
    ;; limit their extent in HIR-TYPE-BRANCH-GUARDS. They are usable at every
    ;; safety level; an ordinary replaceable predicate supplies no premise.
    (dolist (premise (and *wasm-type-guards* (gethash value *wasm-type-guards*)))
      (let ((restriction (cdr premise)))
        (cond ((eq restriction t) (return-from native-proven-truth (values t t)))
              ((null restriction) (return-from native-proven-truth (values nil t)))
              ((and (symbolp restriction) (hir-type-proves-p restriction '(not null)))
               (return-from native-proven-truth (values t t))))))
    (let ((producer (hir-value-producer value)))
      (unless (%hir-instruction-p producer) (return))
      (case (hir-instruction-opcode producer)
        (:constant (return (values (not (null (first (hir-instruction-attributes producer)))) t)))
        ((:primary :copy :truth) (setq value (first (hir-instruction-inputs producer))))
        (:call
         (let ((kind (gethash producer *wasm-inline-simple-calls*)))
           (when (consp kind) (setq kind (car kind)))
           (return (values (eq kind :true) (and (member kind '(:true :false)) t) producer))))
        (otherwise (return))))))

(defun native-proof-reachable-blocks (function)
  "Reachability under this emission's canonical INLINE proofs, or NIL if unknown.
Keep HIR and ordinary CFG layout unchanged. Only value-count joins consume this
view; operand effects remain in their original blocks. Captured entries and
exhausted work budgets keep every incoming value group."
  (declare (type simple-vector function))
  (when (or (>= (hir-function-debug-level function) 2)
            (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*)))
    (return-from native-proof-reachable-blocks nil))
  ;; Most functions have no constant predicate plan. Avoid allocating and
  ;; traversing another CFG when there is no edge this query can remove.
  (unless (some (lambda (block)
                  (let ((end (hir-block-terminator block)))
                    (and (eq (hir-instruction-opcode end) :branch)
                         (nth-value 1 (native-proven-truth (first (hir-instruction-inputs end))
                                                          (hir-instruction-safety-level end))))))
                (hir-function-blocks function))
    (return-from native-proof-reachable-blocks nil))
  (let ((alive (make-array (hir-function-block-count function) :initial-element nil))
        (pending (list (hir-function-entry function))) (fuel 65536))
    (declare (type simple-vector alive) (type list pending) (type (integer -1 65536) fuel))
    (loop while pending do
      (when (minusp (decf fuel)) (return-from native-proof-reachable-blocks nil))
      (let* ((block (pop pending)) (id (hir-block-id block)))
        (declare (type (unsigned-byte 32) id))
        (unless (svref alive id)
          (setf (svref alive id) t)
          (let* ((end (hir-block-terminator block)) (arms (hir-instruction-attributes end)))
            (if (eq (hir-instruction-opcode end) :branch)
                (multiple-value-bind (truth known)
                    (native-proven-truth (first (hir-instruction-inputs end)) (hir-instruction-safety-level end))
                  (if known
                      (progn (compiler-statistic :proof/branch-reachability truth)
                             (push (if truth (first arms) (second arms)) pending))
                      (dolist (arm arms) (push arm pending))))
                (dolist (arm arms) (push arm pending)))))))
    alive))

(defun native-scalar-groups (function full)
  (declare (type simple-vector function))
  ;; Value cardinality is independent of object type. Carry groups known to
  ;; contain exactly one value as the value itself, including through joins.
  (let ((scalar (native-value-table function)) (incoming (make-hash-table :test 'eq)) (changed t)
        (alive (native-proof-reachable-blocks function)))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (hir-block-instructions block))
        (when (or (and (eq (hir-instruction-opcode instruction) :values)
                       (= (length (hir-instruction-inputs instruction)) 1))
                  (and (eq (hir-instruction-opcode instruction) :call)
                       (or (native-named-single-call-p instruction function)
                           (eql (standard-function-result-count (hir-inline-primitive instruction)
                                   (- (length (hir-instruction-inputs instruction)) 2)) 1)
                           ;; Current executable callee facts also describe
                           ;; exact cardinality across retained out-of-line
                           ;; calls. Primary demand is not this proof.
                           (and *wasm-result-arities*
                                (let* ((inputs (hir-instruction-inputs instruction))
                                       (target (hir-result-callee (second inputs) *wasm-result-callees*)))
                                  (and target
                                       (eql (- (length inputs) 2) (native-fixed-arity target))
                                       (eql (gethash target *wasm-result-arities*) 1))))
                           (gethash instruction *wasm-inline-vector-calls*)
                           (let ((kind (gethash instruction *wasm-inline-simple-calls*)))
                             ;; Canonical inline operations have known value
                             ;; counts even in a full multiple-value context.
                             ;; GETHASH retains its two-value representation.
                             (or (integerp kind) (consp kind)
                                 (member kind '(:eq :eql :consp :simple-vector-p :vectorp :stringp :symbolp :integerp :characterp :null :true :false
                                                :left :right :cons :list :list-star :car :cdr :car-cons :cdr-cons
                                                :checked-car :checked-cdr :guarded-car :guarded-cdr :rplaca-cons :rplacd-cons :length :list-length :vector-length :checked-vector-length
                                                :evenp :oddp :puthash :character-ref :character-set :simple-character-set :code-character :make-character-vector :make-string :make-simple-vector :character-code :character-code-at
                                                :integer-length :ash-general :logand-general :mod-general :truncate-primary
                                                :sbit-ref :row-major-ref :row-major-set :svref :set-svref
                                                :less-real :greater-real :not-greater-real :not-less-real :zero-number :checked-number-predicate
                                                :proven-less-int64 :proven-greater-int64
                                                :proven-not-greater-int64 :proven-not-less-int64)))))))
          (setf (native-value-slot scalar (hir-instruction-output instruction)) t)))
      (let* ((terminator (hir-block-terminator block)) (opcode (hir-instruction-opcode terminator))
             (target (first (hir-instruction-attributes terminator))))
        (when (and (member opcode '(:jump :block-return)) target (hir-block-parameters target)
                   (or (null alive) (svref alive (the (unsigned-byte 32) (hir-block-id block)))))
          (push (if (eq opcode :jump) (first (hir-instruction-inputs terminator))
                    (third (hir-instruction-inputs terminator)))
                (gethash target incoming)))))
    ;; A captured block also has incoming value groups from other functions.
    (dolist (target (native-block-targets function))
      (push nil (gethash (hir-target-block target) incoming)))
    (loop while changed do
      (setq changed nil)
      (dolist (block (hir-function-blocks function))
        (let ((parameter (first (hir-block-parameters block))) (values (gethash block incoming)))
          (when (and parameter values (not (native-value-slot scalar parameter))
                     (every (lambda (value) (native-value-slot scalar value)) values))
            (compiler-statistic :optimization/single-value-join)
            (setf (native-value-slot scalar parameter) t) (setq changed t)))))
    (dolist (value (hir-function-values function))
      (when (and (eq (hir-value-kind value) :multiple) (not (native-value-slot full value)))
        (setf (native-value-slot scalar value) t)))
    scalar))

(defun native-named-call-p (inputs function)
  (when (and *wasm-named-recursion* (eq function (car *wasm-named-recursion*)))
    (let* ((reference (second inputs))
           (call (gethash reference (cdr *wasm-named-recursion*))))
      (and (%hir-instruction-p call) (eq (hir-instruction-opcode call) :call)
           (eq inputs (hir-instruction-inputs call))
           (let ((producer (hir-value-producer reference)))
             (and (%hir-instruction-p producer)
                  (eq (hir-instruction-opcode producer) :function-reference)
                  (eq (first (hir-instruction-attributes producer)) (hir-function-name function))))))))

(defun native-named-call-mode (call plan)
  ;; A singleton proof may change the result transport on a replan.
  ;; Permission to call the executing definition is independent of demand.
  (if (member call (svref plan 13) :test #'eq) :tail :scoped))

(defun native-named-single-call-p (call function)
  (and *wasm-named-single-result* (eq function (car *wasm-named-recursion*))
       (eq call (car (gethash (second (hir-instruction-inputs call)) *wasm-named-single-result*)))))

(defun native-plan-named-call-sites (function plan)
  ;; Only surviving calls authorize erasing their exact function lookup.
  ;; The scoped-body pass already checked all uses of these references.
  (when (and *wasm-scoped-call-functions* (eq function (car *wasm-named-recursion*)))
    (let ((arity (gethash function *wasm-scoped-call-functions*)) (sites nil))
      (when arity
        (dolist (block (svref plan 17))
          (dolist (call (hir-block-instructions block))
            (when (eq (hir-instruction-opcode call) :call)
              (let ((inputs (hir-instruction-inputs call)))
                (when (and (eql (- (length inputs) 2) arity) (native-named-call-p inputs function))
                  (unless sites (setq sites (make-hash-table :test 'eq)))
                  (setf (gethash (second inputs) sites) (cons call (native-named-call-mode call plan)))))))))
      (when *wasm-named-single-result*
        (unless (and sites (= (hash-table-count sites) (hash-table-count *wasm-named-single-result*)))
          (throw 'native-multiple-result-fallback :retry-named-recursion))
        (maphash (lambda (reference site)
                   (unless (equal site (gethash reference sites))
                     (throw 'native-multiple-result-fallback :retry-named-recursion)))
                 *wasm-named-single-result*))
      sites)))

(defun native-named-single-result-p (function sites)
  ;; Close the exact-one query over all forwarding sources. An admitted
  ;; self-call returns through this same equation. A finite normal return
  ;; must reach a concrete producer. Unknown joins and sources decline it.
  (let ((incoming (native-value-table function)) (visited (native-value-table function))
        (pending nil) (seed nil) (fuel 2048))
    (dolist (block (hir-function-blocks function))
      (when (minusp (decf fuel)) (return-from native-named-single-result-p nil))
      (let* ((end (hir-block-terminator block))
             (opcode (hir-instruction-opcode end))
             (inputs (hir-instruction-inputs end))
             (target (first (hir-instruction-attributes end))))
        (case opcode
          (:return (push (first inputs) pending))
          ((:jump :block-return)
           (when (and target (hir-block-parameters target))
             (push (if (eq opcode :jump) (first inputs) (third inputs))
                   (native-value-slot incoming (first (hir-block-parameters target)))))))))
    (loop while pending do
      (when (minusp (decf fuel)) (return-from native-named-single-result-p nil))
      (let ((value (pop pending)))
        (unless (native-value-slot visited value)
          (setf (native-value-slot visited value) t)
          (let ((producer (hir-value-producer value)))
            (cond ((or (eq (hir-value-kind value) :single)
                       (eql (native-result-arity value *wasm-result-arities*) 1))
                   (setq seed t))
                  ((not (%hir-instruction-p producer))
                   (let ((sources (native-value-slot incoming value)))
                     (unless sources (return-from native-named-single-result-p nil))
                     (dolist (source sources) (push source pending))))
                  (t
                   (let ((inputs (hir-instruction-inputs producer)))
                     (case (hir-instruction-opcode producer)
                       (:copy (push (first inputs) pending))
                       (:call
                        (unless (eq producer (car (gethash (second inputs) sites)))
                          (return-from native-named-single-result-p nil)))
                       (otherwise (return-from native-named-single-result-p nil))))))))))
    seed))

(defun native-simple-body-p (function &optional multiple-callees scalar-callees scoped-callees)
  ;; Bound tuple body lowering independently of permission to omit a frame.
  ;; These bodies neither establish dynamic scope nor use scalar tail paths.
  (let ((budget 2048) (scalar nil))
    (dolist (block (hir-function-blocks function) t)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf budget)) (return-from native-simple-body-p nil))
        (case (hir-instruction-opcode instruction)
          ((:constant :copy :argument :checked-argument :check-arguments :truth
            :function-reference :global-read :values :values-list :list :value-ref
            :cell-new :cell-read :cell-write :primary :capture :closure))
          ((:block-enter :block-environment)
           (when (hir-target-captured-p (first (hir-instruction-attributes instruction)))
             (return-from native-simple-body-p nil)))
          (:call
           ;; Canonical inline primitives lower before tail-call setup. An
           ;; arbitrary call could replace the caller's backtrace frame with
           ;; NATIVE-TAIL-ENTER when this callee's own frame was omitted. A
           ;; certified tuple call lowers before that tail-frame setup.
           (let ((kind (gethash instruction *wasm-inline-simple-calls*))
                 (inputs (hir-instruction-inputs instruction)))
             (unless (or (gethash instruction *wasm-inline-vector-calls*)
                         (integerp kind)
                         (and (consp kind) (zerop (cdr kind)))
                         (member kind '(:eq :eql :consp :simple-vector-p :vectorp :stringp :symbolp :integerp :null :true :false
                                        :left :right :cons :list :list-star :car :cdr :car-cons :cdr-cons
                                        :checked-car :checked-cdr :guarded-car :guarded-cdr :length :vector-length :checked-vector-length :evenp :oddp))
                         ;; These checked operations lower before tail-frame
                         ;; setup. They need an owned frame, not dynamic-root
                         ;; snapshots. Their arithmetic/value checks stay live.
                         (and scoped-callees
                              (case (- (length inputs) 2)
                                (1 (or (member kind '(:zero-number :checked-number-predicate))
                                       (and (eq kind :standard-call)
                                            (member (native-standard-operation (second inputs)) '(1+ 1-)))))
                                (2 (or (member kind '(:less-real :greater-real :not-greater-real :not-less-real
                                                      :proven-less-int64 :proven-greater-int64
                                                      :proven-not-greater-int64 :proven-not-less-int64))
                                       (and (eq kind :standard-call)
                                            (member (native-standard-operation (second inputs)) '(+ - *)))))))
                         (and scoped-callees (native-named-call-p inputs function)
                              (eql (length (cddr inputs)) (gethash function scoped-callees))
                              ;; Preserve the first plan for the independent
                              ;; singleton proof after closing the graph.
                              (or (gethash function *wasm-function-plans*)
                                  (setf (gethash function *wasm-function-plans*)
                                        (native-function-plan function))))
                         (let* ((target (and (or multiple-callees scalar-callees scoped-callees)
                                             (hir-result-callee (second inputs) *wasm-result-callees*)))
                                (tuple (and target multiple-callees (gethash target multiple-callees)))
                                (mode (and target scalar-callees (gethash target scalar-callees))))
                           (and target (or tuple (member mode '(:single :primary))
                                           (and scoped-callees (gethash target scoped-callees)))
                                ;; A frameless body must not reach a framed
                                ;; scalar tail adapter. DEBUG 1 dependencies
                                ;; need call-site permission and an owned frame.
                                (or scoped-callees (zerop (hir-function-debug-level target)))
                                ;; Check certificate membership before scanning
                                ;; the target's entry, and bound a wide proper
                                ;; call before forcing any caller lowering plan.
                                (null (nthcdr 16 (cddr inputs)))
                                (eql (length (cddr inputs))
                                     (if scoped-callees (gethash target scoped-callees)
                                         (native-fixed-arity target)))
                                (or tuple
                                    ;; Framed recursion can collect a complete
                                    ;; group without omitting a callee frame.
                                    (and scoped-callees (eq target function))
                                    ;; Only primary/discard uses take the fixed
                                    ;; scalar path before tail setup. :PRIMARY
                                    ;; supplies no complete return-count proof.
                                    (native-value-slot
                                      (or scalar
                                        (setq scalar
                                          (svref (or (gethash function *wasm-function-plans*)
                                                     (setf (gethash function *wasm-function-plans*)
                                                       (native-function-plan function))) 7)))
                                      (hir-instruction-output instruction))))))
               (return-from native-simple-body-p nil))))
          (otherwise (return-from native-simple-body-p nil))))
      (let* ((end (hir-block-terminator block)) (opcode (hir-instruction-opcode end)))
        (unless (or (member opcode '(:return :jump :branch))
                    (and (eq opcode :block-return) (hir-instruction-attributes end)))
          (return-from native-simple-body-p nil))))))

(defun native-simple-callee-p (function &optional multiple-callees scalar-callees)
  ;; This certifies the body, not permission to omit its frame at every call.
  (and (< (hir-function-debug-level function) 2)
       (native-simple-body-p function multiple-callees scalar-callees)))

(defun native-multiple-result-functions (unit used)
  ;; Grow tuple body certificates from leaves. Only previously proved DEBUG 0
  ;; tuple callees can discharge an ordinary CALL, so recursive components
  ;; cannot seed a proof. DEBUG 1 bodies additionally need site permission.
  (let ((functions (make-hash-table :test 'eq)) (pending nil) (fuel 65536))
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf fuel)) (return-from native-multiple-result-functions functions))
      (let ((count (gethash function *wasm-result-arities*)))
        (when (and count (gethash function used) (<= 2 count 4)
                   (gethash function *wasm-direct-workers*)
                   (not (and *wasm-primary-functions* (gethash function *wasm-primary-functions*))))
          (push function pending))))
    (loop while pending do
      (let ((next nil) (changed nil))
        (dolist (function pending)
          ;; Charge every repeated body scan, including failed candidates.
          (when (minusp (decf fuel)) (return-from native-multiple-result-functions functions))
          (dolist (block (hir-function-blocks function))
            (when (minusp (decf fuel)) (return-from native-multiple-result-functions functions))
            (dolist (instruction (hir-block-instructions block))
              (declare (ignore instruction))
              (when (minusp (decf fuel)) (return-from native-multiple-result-functions functions))))
          (if (native-simple-callee-p function functions)
              (setf (gethash function functions) (gethash function *wasm-result-arities*) changed t)
              (push function next)))
        (unless changed (return))
        (setq pending next)))
    functions))

(defun native-multiple-result-bodies (unit frameless)
  ;; Ordinary runtime entry retains the Lisp frame while its scalar adapter
  ;; calls the tuple body. Only the separate FRAMELESS map licenses bypassing
  ;; that entry at a permitted call site. New bodies may call its DEBUG 0
  ;; certified subset only.
  (let ((functions (make-hash-table :test 'eq)) (fuel 65536))
    (maphash (lambda (function count) (setf (gethash function functions) count)) frameless)
    (dolist (function (hir-unit-functions unit) functions)
      (when (minusp (decf fuel)) (return-from native-multiple-result-bodies functions))
      (let ((count (gethash function *wasm-result-arities*)))
        (when (and count (<= 2 count 3)
                   (gethash function *wasm-direct-workers*)
                   (not (gethash function functions))
                   (not (and *wasm-primary-functions* (gethash function *wasm-primary-functions*))))
          (dolist (block (hir-function-blocks function))
            (when (minusp (decf fuel)) (return-from native-multiple-result-bodies functions))
            (dolist (instruction (hir-block-instructions block))
              (declare (ignore instruction))
              (when (minusp (decf fuel)) (return-from native-multiple-result-bodies functions))))
          (when (native-simple-body-p function frameless)
            (setf (gethash function functions) count)))))))

(defun native-local-call-functions (unit)
  (unless *wasm-debug*
    (let ((functions nil) (pending nil) (fuel 65536))
      (labels ((record (function)
                 (unless functions (setq functions (make-hash-table :test 'eq)))
                 (setf (gethash function functions)
                   (or (and *wasm-frameless-multiple-functions* (gethash function *wasm-frameless-multiple-functions*))
                       (let* ((plan (or (gethash function *wasm-function-plans*)
                                      (setf (gethash function *wasm-function-plans*) (native-function-plan function))))
                              (scalar (svref plan 7)))
                         (if (every (lambda (block)
                               (let ((end (hir-block-terminator block)))
                                 (or (not (eq (hir-instruction-opcode end) :return))
                                     (native-value-slot scalar (first (hir-instruction-inputs end))))))
                               (hir-function-blocks function)) :single :primary))))))
        (dolist (function (hir-unit-functions unit))
          (when (minusp (decf fuel)) (return-from native-local-call-functions functions))
          (when (gethash function *wasm-direct-workers*)
            (cond ((or (and *wasm-closed-worker-functions* (gethash function *wasm-closed-worker-functions*))
                       (and *wasm-frameless-multiple-functions* (gethash function *wasm-frameless-multiple-functions*)))
                   ;; Existing trusted host/tuple seeds retain their contract.
                   ;; The work budget below bounds new scalar proof propagation.
                   (record function))
                  ((and (not (and *wasm-multiple-result-functions* (gethash function *wasm-multiple-result-functions*)))
                        (zerop (hir-function-debug-level function)))
                   (push function pending)))))
        (loop while pending do
          (let ((next nil) (changed nil))
            (dolist (function pending)
              ;; Validated counts price dense tables before a lowering plan is
              ;; forced. Charge descriptors absent from instruction operands too.
              (when (minusp (decf fuel (+ 1 (hir-function-value-count function)
                                           (hir-function-block-count function))))
                (return-from native-local-call-functions functions))
              (dolist (binding (hir-function-bindings function))
                (declare (ignore binding))
                (when (minusp (decf fuel)) (return-from native-local-call-functions functions)))
              (dolist (capture (hir-function-captures function))
                (declare (ignore capture))
                (when (minusp (decf fuel)) (return-from native-local-call-functions functions)))
              ;; Repeated failed scans consume the same aggregate budget as
              ;; successful ones; recursive dependencies cannot seed a proof.
              (dolist (block (hir-function-blocks function))
                (when (minusp (decf fuel)) (return-from native-local-call-functions functions))
                (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
                  (when (minusp (decf fuel)) (return-from native-local-call-functions functions))
                  ;; A single valid VALUES/LIST/CALL can have a wide operand
                  ;; spine. Charge it before forcing the caller's scalar plan.
                  (dolist (input (hir-instruction-inputs instruction))
                    (declare (ignore input))
                    (when (minusp (decf fuel)) (return-from native-local-call-functions functions)))))
              (if (native-simple-callee-p function nil
                    (unless (or *wasm-fixed-call-emitter* *wasm-closed-worker-functions*) functions))
                  (progn (record function) (setq changed t))
                  (push function next)))
            (unless changed (return))
            (setq pending next)))
        functions))))

(defun native-scoped-call-functions (unit)
  ;; This proves only absence of changes to this activation's dynamic roots.
  ;; It never licenses frame omission, result-count claims or unchecked values.
  ;; Start with a closed candidate graph and remove invalid dependencies to a
  ;; completed fixed point. Exhausting aggregate work supplies no certificate.
  (unless (or *wasm-debug* *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
    (let ((functions (make-hash-table :test 'eq)) (fuel 65536) (changed t))
      (dolist (function (hir-unit-functions unit))
        (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil))
        (when (and (gethash function *wasm-direct-workers*)
                   (< (hir-function-debug-level function) 2)
                   (not (gethash function *wasm-multiple-result-functions*))
                   (not (gethash function *wasm-optimization-barriers*)))
          ;; Cache entry arity once. Public HIR need not put its argument
          ;; check first; charge that scan instead of repeating it at callers.
          (dolist (instruction (hir-block-instructions (hir-function-entry function)))
            (declare (ignore instruction))
            (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil)))
          (setf (gethash function functions) (native-fixed-arity function))))
      (loop while changed do
        (setq changed nil)
        (dolist (function (hir-unit-functions unit))
          (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil))
          (when (gethash function functions)
            (when (minusp (decf fuel (+ (hir-function-value-count function)
                                       (hir-function-block-count function))))
              (return-from native-scoped-call-functions nil))
            (dolist (binding (hir-function-bindings function))
              (declare (ignore binding))
              (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil)))
            (dolist (capture (hir-function-captures function))
              (declare (ignore capture))
              (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil)))
            (let ((named (and *wasm-named-recursion* (eq function (car *wasm-named-recursion*))
                              (cdr *wasm-named-recursion*)))
                  (valid t))
              (dolist (block (hir-function-blocks function))
                (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
                  (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil))
                  (loop for input in (hir-instruction-inputs instruction) for index from 0 do
                    (when (minusp (decf fuel)) (return-from native-scoped-call-functions nil))
                    (when named
                      (let ((original-call (gethash input named)))
                        (when (and original-call
                                   (not (and (= index 1) (eq instruction original-call)
                                             (eq (hir-instruction-opcode instruction) :call))))
                          (setq valid nil)))))))
              (unless (and valid (native-simple-body-p function nil nil functions))
                (remhash function functions) (setq changed t))))))
      functions)))

(defun native-result-signature (function)
  (when (and *wasm-scalar-origins* (gethash function *wasm-scalar-origins*))
    (return-from native-result-signature
      '((:object :i32 :object :object :object :object :object) :object)))
  (let ((plan (and *wasm-reference-workers* (gethash function *wasm-reference-workers*))))
    (when (and plan (eq (first plan) function))
      (return-from native-result-signature
        (list (make-list (length (second plan)) :initial-element :eqref) :eqref)))
    (when (and plan (eq (fourth plan) function))
      (return-from native-result-signature
        (list (cons :object (make-list (length (second plan)) :initial-element :eqref)) :object))))
  (let* ((source (and *wasm-worker-origins* (gethash function *wasm-worker-origins*)))
         (count (and source (eq function (gethash source *wasm-direct-workers*))
                     *wasm-multiple-result-functions* (gethash source *wasm-multiple-result-functions*))))
    (list (cond (source (make-list (1+ (native-worker-width (native-fixed-arity source))) :initial-element :object))
                (t '(:object :object)))
          (cond (count (make-list count :initial-element :object))
                (t :object)))))

(defun native-no-prefix-apply-p (inputs function)
  (and (= (length inputs) 4)
       (< (hir-function-debug-level function) 2)
       (null *wasm-fixed-call-emitter*)
       (eq (native-standard-operation (second inputs)) 'apply)
       (eq (native-scalar-call-name inputs) 'apply)))

(defun native-ieee-operations ()
  ;; Shared with the fixed source and portable HIR dispatchers. APPLY and
  ;; FUNCALL can select an arithmetic builtin after evaluating the arguments.
  '(+ - * / mod rem floor ceiling truncate round ffloor fceiling ftruncate fround
    abs sqrt signum scale-float sin cos tan cis exp sinh cosh tanh
    asin acos atan asinh acosh atanh log expt float coerce complex phase funcall apply))

(defun native-ieee-call-p (instruction)
  ;; A computed designator can resolve to a builtin, including via APPLY.
  ;; A named nonstandard function or known lexical callee owns its body.
  (and (< (hir-instruction-safety-level instruction) 3)
       (null *wasm-fixed-call-emitter*)
       (let* ((reference (second (hir-instruction-inputs instruction)))
              (name (native-standard-operation reference)))
         (if name
             (member name (native-ieee-operations))
             (let ((producer (hir-value-producer reference)))
               (not (or (and (%hir-instruction-p producer)
                             (eq (hir-instruction-opcode producer) :function-reference))
                        (hir-result-callee reference *wasm-result-callees*)
                        (and *wasm-lexical-call-sources*
                             (let ((source (first (gethash reference *wasm-lexical-call-sources*))))
                               (and source (hir-result-callee source)))))))))))

(defun native-captured-call-kind (instruction)
  ;; Match every earlier :CALL lowering before allocating heterogeneous locals.
  ;; The existing result-analysis switch excludes bootstrap, host closed-worker
  ;; linkage and high DEBUG policies; no frame-omission certificate is needed.
  (when (member (hir-instruction-opcode instruction) '(:call :multiple-value-call))
    (let* ((output (hir-instruction-output instruction))
           (inputs (hir-instruction-inputs instruction))
           (input-count (length inputs))
           (groups (eq (hir-instruction-opcode instruction) :multiple-value-call))
           (ieee (native-ieee-call-p instruction))
           (ordinary (not (or ieee groups)))
           (kind (cond ((and ordinary (= input-count 3)) :unary)
                       ((and ordinary *wasm-counted-result-consumer* (= input-count 4)
                             (native-no-prefix-apply-p inputs *wasm-current-function*))
                        :apply)
                       ((and ordinary *wasm-counted-result-consumer* (>= input-count 7)) :packet)
                       ;; Route *all* exact IEEE widths through the bounded
                       ;; projection audit, including unary computed calls.
                       ((and *wasm-counted-result-consumer*
                             (< (hir-function-debug-level *wasm-current-function*) 2)
                             (if ieee
                                 (and (native-value-slot *wasm-live-values* output)
                                      (native-scalar-arguments-p (cddr inputs) groups 4))
                                 (and ordinary (member input-count '(2 4 5 6))))
                             (not (and *wasm-float-pairs* (gethash instruction *wasm-float-pairs*)))
                             (not (and *wasm-tiered-comparisons*
                                       (gethash instruction *wasm-tiered-comparisons*)))
                             (not (and *wasm-tiered-values*
                                       (native-value-slot *wasm-tiered-values* output)))
                             (not (and *wasm-unboxed-values*
                                       (or (native-value-slot *wasm-unboxed-values* output)
                                           (native-raw-array-store instruction *wasm-unboxed-values*)))))
                        :fixed))))
      (when (and kind
                 (not (native-value-slot *wasm-scalar-groups* output))
                 (not (native-value-slot *wasm-single-calls* output))
                 (not (gethash instruction *wasm-inline-simple-calls*))
                 (not (gethash instruction *wasm-inline-vector-calls*))
                 (not (native-multiple-call-count inputs instruction))
                 (not (member instruction *wasm-tail-calls* :test #'eq))
                 ;; A scoped capture always uses counted overflow. A unary
                 ;; list-only consumer takes the complete list path instead.
                 (or *wasm-counted-result-consumer* (not (native-scoped-call-target inputs))))
        kind))))

(defun native-fixed-capture-projections (function fixed)
  ;; Check every operand, including join and return terminators. Only the
  ;; fixed extension requires projection-only use. A partial audit proves
  ;; nothing about materialization.
  (let ((fuel 4096))
    (dolist (block (hir-function-blocks function))
      (when (minusp (decf fuel)) (return-from native-fixed-capture-projections nil))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (when (minusp (decf fuel)) (return-from native-fixed-capture-projections nil))
        (unless (member (hir-instruction-opcode instruction) '(:primary :value-ref))
          (dolist (input (hir-instruction-inputs instruction))
            (when (minusp (decf fuel)) (return-from native-fixed-capture-projections nil))
            (remhash input fixed)))))
    t))

(defun native-captured-result-groups (function blocks)
  ;; Direct MVB/SETQ projections need no new value-count or effect inference.
  ;; Current valid HIR COPY operands are single values. Local joins, landing
  ;; pads and all other producers retain their existing packet representation.
  (when (or (null *wasm-result-arities*) *wasm-fixed-call-emitter*
            *wasm-closed-worker-functions*)
    (return-from native-captured-result-groups nil))
  (let ((groups (native-value-table function)) (fuel 4096) (found nil) (fixed nil))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel)) (return-from native-captured-result-groups nil))
        (when (and (member (hir-instruction-opcode instruction) '(:primary :value-ref))
                   (native-value-slot *wasm-live-values* (hir-instruction-output instruction)))
          (let* ((value (first (hir-instruction-inputs instruction)))
                 (origin (hir-value-producer value)))
            (when (%hir-instruction-p origin)
              (case (native-captured-call-kind origin)
                (:fixed
                 (unless fixed (setq fixed (make-hash-table :test 'eq)))
                 (setf (gethash value fixed) t))
                ((:unary :apply :packet)
                 (setf (native-value-slot groups value) t found t))))))))
    (when (and fixed (native-fixed-capture-projections function fixed))
      (maphash (lambda (value unused)
                 (declare (ignore unused))
                 (setf (native-value-slot groups value) t found t))
               fixed))
    (and found groups)))

(defun emit-native-captured-test (locals index)
  (wasm-local (fifth locals))
  ;; Public HIR component indices are u32; I32.CONST uses signed LEB spelling.
  (wasm-integer (if (> index #x7fffffff) (- index #x100000000) index))
  (wasm-byte #x4b)) ; I32.GT_U: component is present independently of its value

(defun emit-native-captured-list (locals)
  ;; Materialize only at an ordinary full-group boundary. The count, rather
  ;; than NIL components, distinguishes no values from one or more NIL values.
  (emit-native-captured-test locals 0)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (first locals))
  (emit-native-captured-test locals 3)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (fourth locals))
  (when *wasm-counted-result-consumer*
    (wasm-local (fifth locals)) (wasm-call "native-captured-extra-list"))
  (wasm-byte #x05)
  (emit-native-captured-test locals 1)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (second locals))
  (emit-native-captured-test locals 2)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (third locals)) (wasm-null) (wasm-call "native-cons")
  (wasm-byte #x05) (wasm-null) (wasm-byte #x0b)
  (wasm-call "native-cons")
  (wasm-byte #x05) (wasm-null) (wasm-byte #x0b)
  (wasm-byte #x0b)
  (wasm-call "native-cons")
  (wasm-byte #x05) (wasm-null) (wasm-byte #x0b))

(defun emit-native-result (value index)
  (let ((captured (and *wasm-captured-result-locals*
                       (native-value-slot *wasm-captured-result-locals* value))))
    (when captured
      (emit-native-captured-test captured index)
      (wasm-byte #x04) (wasm-type :object)
      (cond ((< index 3) (wasm-local (nth index captured)))
            (*wasm-counted-result-consumer*
             (wasm-local (fourth captured))
             (wasm-integer (if (> index #x7fffffff) (- index #x100000000) index))
             (wasm-local (fifth captured))
             (wasm-call "native-captured-result-ref"))
            (t (wasm-local (fourth captured))
               (wasm-integer (if (> index #x80000000) (- index #x100000001) (1- index)))
               (wasm-call "native-argument")))
      (wasm-byte #x05) (wasm-null) (wasm-byte #x0b)
      (return-from emit-native-result nil)))
  (let ((locals (and *wasm-multiple-result-locals*
                     (native-value-slot *wasm-multiple-result-locals* value))))
    (cond (locals (if (< index (length locals)) (wasm-local (nth index locals)) (wasm-null)))
          ((native-value-slot *wasm-scalar-groups* value) (if (zerop index) (wasm-get value) (wasm-null)))
          (t (wasm-get value) (wasm-integer index) (wasm-call "native-argument")))))

(defun emit-native-results (value count)
  (dotimes (index count) (emit-native-result value index)))

(defun native-result-arity (value facts)
  ;; The bounded unit solver can stop before visiting this function. At a
  ;; local use, validated VALUES operands still certify every supported tuple
  ;; width, including zero. Leave joins and calls to the unit solver.
  (or (gethash value facts)
      (let ((origin (hir-value-producer value)))
        (when (and (%hir-instruction-p origin) (eq :values (hir-instruction-opcode origin)))
          (let ((inputs (hir-instruction-inputs origin)))
            (unless (nthcdr 8 inputs) (length inputs)))))))

(defun native-counted-result-return-p (value)
  ;; Share the exact-count proof used for ordinary local tuple joins. In a
  ;; named function even a single VALUES body ends at its implicit BLOCK join.
  (when (and *wasm-counted-result-producer* *wasm-result-arities*
             (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*))
    (let ((arity (native-result-arity value *wasm-result-arities*)))
      (and arity (<= 4 arity 8)))))

(defun native-return-edges (blocks forward structured)
  ;; A mixed-arity join has no common tuple representation. Select individual
  ;; incoming groups whose entire continuation is just a full-value return.
  (when (and *wasm-result-arities* (not *wasm-dynamic-bindings*)
             (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*))
    (let ((edges nil) (fuel (list 4096)))
      (dolist (block blocks)
        (when (minusp (decf (car fuel))) (return))
        (let* ((end (hir-block-terminator block)) (opcode (hir-instruction-opcode end))
               (target (and (member opcode '(:jump :block-return)) (first (hir-instruction-attributes end))))
               (parameter (and target (first (hir-block-parameters target))))
               (value (and parameter (if (eq opcode :jump) (first (hir-instruction-inputs end))
                                         (third (hir-instruction-inputs end)))))
               (arity (and value (native-result-arity value *wasm-result-arities*))))
          (when (and arity (native-value-slot *wasm-full-groups* value)
                     ;; A uniform join already carries its components. Zero
                     ;; values already travel in a single NIL packet.
                     (not (eql arity (gethash parameter *wasm-result-arities*)))
                     (or (and (= arity 1) (native-value-slot *wasm-scalar-groups* value))
                         (<= 2 arity (if *wasm-counted-result-producer* 8 3)))
                     (native-tail-forward-p target block forward (cdr structured) fuel))
            (unless edges (setq edges (make-hash-table :test 'eq)))
            (setf (gethash block edges)
                  (make-hir-instruction-record :return (list value) nil nil
                    (hir-instruction-origin end) :control (hir-instruction-safety-level end))))))
      edges)))

(defun native-emitted-terminator (block &optional planning)
  (let* ((end (and *wasm-return-edges* (gethash block *wasm-return-edges*)))
         (value (and end (first (hir-instruction-inputs end)))))
    ;; Counts select candidates; the final lowering must actually supply
    ;; scalar or component locals. A boxed call can have a proven count.
    (if (and value (or planning (native-value-slot *wasm-scalar-groups* value)
                        (native-value-slot *wasm-multiple-result-locals* value)))
        end (hir-block-terminator block))))

(defun native-local-result-groups (function blocks)
  ;; An immediate component consumer also benefits from tuple storage when
  ;; there is no private multiple-result worker. Follow its local joins back
  ;; to VALUES, keeping unknown calls and captured landing pads on the ordinary
  ;; packet path. Exact counts come from the shared, validated HIR analysis.
  (declare (type simple-vector function) (type list blocks))
  (unless *wasm-local-result-arities* (return-from native-local-result-groups nil))
  (let ((work nil) (fuel 4096))
    (declare (type list work) (type (integer -1 4096) fuel))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel)) (return-from native-local-result-groups nil))
        (when (and (member (hir-instruction-opcode instruction) '(:primary :value-ref))
                   (native-value-slot *wasm-live-values* (hir-instruction-output instruction)))
          (let* ((value (first (hir-instruction-inputs instruction)))
                 (arity (gethash value *wasm-local-result-arities*)))
            (when (and arity (<= 2 arity 8) (%hir-block-p (hir-value-producer value))
                       (not (native-value-slot *wasm-scalar-groups* value)))
              (push value work)))))
      (let ((end (native-emitted-terminator block t)))
        (when (and (eq (hir-instruction-opcode end) :return)
                   (let ((value (first (hir-instruction-inputs end))))
                     (or (native-counted-result-return-p value)
                         (and *wasm-result-arities* (not *wasm-fixed-call-emitter*)
                              (member (native-result-arity value *wasm-result-arities*) '(2 3))))))
          (when (minusp (decf fuel)) (return-from native-local-result-groups nil))
          (push (first (hir-instruction-inputs end)) work))))
    (unless work (return-from native-local-result-groups nil))
    (let ((sources (native-value-table function)) (groups (native-value-table function)))
      (declare (type simple-vector sources groups))
      (dolist (block blocks)
        (when (minusp (decf fuel)) (return-from native-local-result-groups nil))
        (let* ((end (hir-block-terminator block)) (opcode (hir-instruction-opcode end))
               (target (and (member opcode '(:jump :block-return)) (first (hir-instruction-attributes end))))
               (parameter (and target (first (hir-block-parameters target)))))
          (when parameter
            (push (if (eq opcode :jump) (first (hir-instruction-inputs end))
                      (third (hir-instruction-inputs end))) (native-value-slot sources parameter)))))
      (loop while work do
        (when (minusp (decf fuel)) (return-from native-local-result-groups nil))
        (let* ((value (pop work)) (arity (native-result-arity value *wasm-local-result-arities*))
               (origin (hir-value-producer value)))
          (when (and arity (<= 2 arity 8) (not (native-value-slot groups value))
                     (not (native-value-slot *wasm-scalar-groups* value))
                     (or (%hir-block-p origin)
                         (and (%hir-instruction-p origin) (eq (hir-instruction-opcode origin) :values))))
            (setf (native-value-slot groups value) t)
            (dolist (source (native-value-slot sources value)) (push source work)))))
      groups)))

(defun native-call-frame-elidable-p (target instruction)
  ;; DEBUG 0 permits ordinary frame omission. At DEBUG 1 only a proven tail
  ;; site may reuse the caller's frame. A worker callable without its own frame
  ;; must retain the framed adapter: replacing its inherited slot would erase
  ;; the actual live non-tail owner, and omitting setup would lose the callee's
  ;; checked-error frame. Body certificates alone supply neither permission.
  (or (zerop (hir-function-debug-level target))
      (and (= (hir-function-debug-level target) 1)
           instruction (member instruction *wasm-tail-calls* :test #'eq)
           (not *wasm-fixed-call-emitter*)
           (not (and *wasm-local-call-functions*
                     (gethash *wasm-current-function* *wasm-local-call-functions*))))))

(defun native-multiple-call-count (inputs &optional instruction)
  ;; Match the actual call lowering, not just the target body's signature.
  (let* ((target (hir-result-callee (second inputs) *wasm-result-callees*))
         (count (and target *wasm-frameless-multiple-functions*
                     (gethash target *wasm-frameless-multiple-functions*))))
    (and count *wasm-local-call-functions* (gethash target *wasm-local-call-functions*)
         (native-call-frame-elidable-p target instruction)
         (eql (length (cddr inputs)) (native-fixed-arity target)) count)))

(defun emit-native-multiple-call (inputs output instruction)
  (let* ((target (hir-result-callee (second inputs) *wasm-result-callees*))
         (count (native-multiple-call-count inputs instruction))
         (worker (and count (gethash target *wasm-direct-workers*)))
         (arity (length (cddr inputs))))
    (when (and worker (= arity (native-fixed-arity target)))
      (compiler-statistic :optimization/native-multiple-results count)
      (if (zerop (hir-function-debug-level target))
          (wasm-call "native-poll")
          ;; The site proof establishes that this is our own tail frame.
          ;; Reuse the existing checkpoint/frame/value protocol before entry.
          ;; As in the scalar lexical tail path, HIR operand effects precede
          ;; setup and operand materialization follows it. The repeated function
          ;; read is a local or a pure literal lookup, preserving closure context.
          (progn (wasm-get (second inputs)) (wasm-call "native-tail-enter") (wasm-byte #x1a)))
      (emit-native-call-operands inputs)
      (dotimes (i (- (native-worker-width arity) arity)) (wasm-null))
      (pushnew worker *wasm-referenced-functions*)
      (wasm-byte #x10)
      (push (list (length *wasm-bytes*) worker)
            (gethash *wasm-current-function* *wasm-function-relocations*))
      (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
      (cond ((native-value-slot *wasm-scalar-groups* output)
             (dotimes (i (1- count)) (wasm-byte #x1a))
             (wasm-call "native-return1"))
            ((not (and *wasm-multiple-result-locals*
                       (native-value-slot *wasm-multiple-result-locals* output)))
             (wasm-null) (dotimes (i count) (wasm-call "native-cons"))))
      t)))

(defun emit-native-local-call (inputs)
  (let* ((target (and *wasm-local-call-functions* (native-known-callee (second inputs))))
         (mode (and target (gethash target *wasm-local-call-functions*)))
         (worker (and mode (gethash target *wasm-direct-workers*)))
         (arity (length (cddr inputs))))
    (when (and worker (not (integerp mode)) (= arity (native-fixed-arity target)))
      (compiler-statistic :optimization/direct-private-call mode)
      ;; Every admitted operation reads explicit HIR operands, not ambient
      ;; multiple-value state. A single-valued return already clears that state;
      ;; primary-only callers clear it here after other value counts. DEBUG 0
      ;; permits frame omission, and the body needs no dynamic-scope cleanup.
      (wasm-call "native-poll")
      (emit-native-call-operands inputs)
      (dotimes (i (- (native-worker-width arity) arity)) (wasm-null))
      (pushnew worker *wasm-referenced-functions*)
      (wasm-byte #x10)
      (push (list (length *wasm-bytes*) worker)
        (gethash *wasm-current-function* *wasm-function-relocations*))
      (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
      (unless (eq mode :single) (wasm-call "native-return1"))
      t)))

(defun native-scoped-call-target (inputs)
  (let ((target (and *wasm-scoped-call-functions*
                     (if (native-named-call-p inputs *wasm-current-function*) *wasm-current-function*
                         (native-known-callee (second inputs))))))
    (and target (gethash target *wasm-scoped-call-functions*)
         ;; Keep the compact default selective: recursive sites repay this
         ;; retained-frame envelope without cloning workers or growing leaves.
         (eq target *wasm-current-function*)
         (not (and *wasm-local-call-functions*
                   (member (gethash target *wasm-local-call-functions*) '(:single :primary))))
         (eql (length (cddr inputs)) (gethash target *wasm-scoped-call-functions*)) target)))

(defmacro native-graph-traversal (operation (item source) body)
  ;; Only freshly built compiler graphs retain exclusive ownership across
  ;; poll points. Public HIR emission uses the ordinary validated traversal.
  (let ((predicate (gensym)) (spine (gensym)))
    (list 'flet (list (list predicate (list item) body))
      (list 'let (list (list spine source))
        (list 'if '*wasm-owned-graph-spines*
          (hir-stable-list-loop operation item spine (list predicate item))
          (list operation (list 'function predicate) spine))))))
(setf (get 'native-graph-traversal 'miricl::runtime-inline-macro) t)

(defun native-scoped-call-sites-p (function plan)
  (native-graph-traversal some (block (hir-function-blocks function))
    (native-graph-traversal some (instruction (hir-block-instructions block))
      (and (eq (hir-instruction-opcode instruction) :call)
           (not (member instruction (svref plan 13) :test #'eq))
           (native-scoped-call-target (hir-instruction-inputs instruction))))))

(defun native-transfer-catch-p (body op)
  ;; The private decoder retains the instruction span, not the catches.
  ;; Only the emitter's single catch of tag zero at enclosing depth zero
  ;; admits a precise edge or verifies a named worker's frame protocol.
  (let ((start (native-op-start op)) (end (native-op-end op)))
    (and (eql (native-op-code op) #x1f) (= (- end start) 6)
         (<= end (length body))
         (loop for byte in '(#x1f #x40 1 0 0 0) for i from start
               always (eql byte (aref body i))))))

(defun emit-native-call-frame-enter (inputs type &optional ready)
  ;; Enter owns the checkpoint; a transfer before its push needs no cleanup.
  (if inputs (wasm-get (second inputs)) (wasm-local 0))
  (wasm-call (if ready "native-frame-enter-ready" "native-frame-enter"))
  (wasm-byte #x21) (wasm-u32 (second *wasm-call-frame-locals*))
  (wasm-byte #x21) (wasm-u32 (first *wasm-call-frame-locals*))
  (setq *wasm-exceptions* t)
  (wasm-byte #x02) (if type (wasm-type type) (wasm-byte #x40))
  (wasm-byte #x02) (wasm-byte #x40)
  (dolist (byte '(#x1f #x40 1 0 0 0)) (wasm-byte byte)))

(defun emit-native-call-frame-leave (captured &optional (mode 1))
  ;; Keep all potentially transferring checks in the owned scope. Only
  ;; infallible local stores can follow successful capture before BR.
  (wasm-local (first *wasm-call-frame-locals*))
  (wasm-local (second *wasm-call-frame-locals*))
  (if captured
      (progn (wasm-call "native-frame-captured") (wasm-set captured))
      (progn (wasm-integer mode) (wasm-call "native-frame-leave")))
  (wasm-byte #x0c) (wasm-u32 2)
  (wasm-byte #x0b) (wasm-byte #x0b)
  (wasm-null)
  (wasm-local (first *wasm-call-frame-locals*))
  (wasm-local (second *wasm-call-frame-locals*))
  (wasm-integer 0) (wasm-call "native-frame-leave") (wasm-byte #x1a)
  (wasm-byte #x08) (wasm-u32 0)
  (wasm-byte #x0b))

(defun emit-native-scoped-call (inputs output)
  (let* ((target (native-scoped-call-target inputs))
         (worker (and target (gethash target *wasm-direct-workers*)))
         (captured (and worker (native-value-slot *wasm-captured-result-locals* output))))
    (when worker
      (compiler-statistic :optimization/direct-scoped-call)
      (emit-native-call-frame-enter inputs (unless captured :object))
      (emit-native-call-operands inputs)
      (let ((arity (length (cddr inputs))))
        (dotimes (i (- (native-worker-width arity) arity)) (wasm-null)))
      (pushnew worker *wasm-referenced-functions*)
      (wasm-byte #x10)
      (push (list (length *wasm-bytes*) worker)
        (gethash *wasm-current-function* *wasm-function-relocations*))
      (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
      (emit-native-call-frame-leave (and captured output)
        (if (native-value-slot *wasm-single-calls* output) 1 2))
      (unless captured (wasm-set output))
      t)))

(defun emit-native-wide-tail-call (inputs)
  (let* ((arity (length (cddr inputs)))
         (compact (and (<= arity 8) (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*))))
    (emit-native-call-operands inputs)
    (dotimes (i (- (if compact 8 16) arity)) (wasm-null))
    (wasm-integer (if compact arity (logior arity 64)))
    (let ((start (length *wasm-bytes*)))
      (wasm-call (if compact "native-compact-tail" "native-wide-call"))
      (setf (aref *wasm-bytes* start) #x12))))

(defun emit-native-compact-call (inputs arity disposition)
  (when (and (<= 5 arity 8) (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*))
    (emit-native-call-operands inputs)
    (dotimes (index (- 8 arity)) (wasm-null))
    (wasm-integer (logior arity (if (eq disposition :primary) 32 0)))
    (wasm-call (if (eq disposition :capture) "native-compact-call-captured" "native-compact-call"))
    t))

(defun emit-native-fixed-value-call (inputs output)
  (let ((arity (length (cddr inputs))))
    (when (and (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*) (<= arity 8))
      (let ((primary (or (native-value-slot *wasm-scalar-groups* output)
                         (not (native-value-slot *wasm-live-values* output)))))
        (compiler-statistic :optimization/fixed-value-transport
          (if primary :primary :full))
        (unless (emit-native-compact-call inputs arity (if primary :primary :full))
          (emit-native-call-operands inputs)
          (dotimes (i (- 4 arity)) (wasm-null))
          (wasm-integer (logior arity (if primary 8 0)))
          (wasm-call "native-fixed-call"))
        t))))

(defun emit-native-fixed-call (inputs &optional instruction)
  (when (and *wasm-fixed-call-emitter* (funcall *wasm-fixed-call-emitter* inputs))
    (return-from emit-native-fixed-call nil))
  (when (and instruction *wasm-reference-candidates*
             (or (not *wasm-reference-image-unit*)
                 (and (plusp (car *wasm-reference-candidates*))
                      (<= (hir-function-value-count *wasm-current-function*) 512)
                      (progn (decf (car *wasm-reference-candidates*)) t))))
    (push (cons instruction *wasm-current-function*) (cdr *wasm-reference-candidates*)))
  (when (emit-native-local-call inputs)
    (return-from emit-native-fixed-call nil))
  (compiler-statistic :lowering/ordinary-call (length (cddr inputs)))
  (let ((arity (length (cddr inputs))))
    (cond ((and instruction (oddp arity) (<= arity 16)
                (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*)
                (not *wasm-debug*)
                (not (native-value-slot *wasm-full-groups* (hir-instruction-output instruction)))
                (eq (native-scalar-call-name inputs) 'cl:make-instance))
           ;; Arity delimits the evaluated operands, including NIL keys
           ;; and values. The runtime compares every key with its live plan.
           (dolist (input (cdr inputs)) (wasm-get input))
           (dotimes (i (- (native-worker-width arity) arity)) (wasm-null))
           (wasm-integer (logior arity 128 (if (<= arity 4) 8 32)))
           (wasm-call (if (<= arity 4) "native-fixed-call" "native-wide-call")))
          ((<= arity 4)
           (emit-native-call-operands inputs)
           (wasm-call
             (if (and (= arity 3) (not *wasm-closed-worker-functions*)
                      (not *wasm-fixed-call-emitter*)
                      (equal (native-scalar-call-name inputs) '(setf aref)))
                 "native-set-aref-checked"
                 (nth arity '("native-call0" "native-call1" "native-call2" "native-call3" "native-call4")))))
          ((emit-native-compact-call inputs arity :primary))
          (t (emit-native-packet-operands inputs)
             (wasm-call "native-primary-call")))))

(defun native-type-integer-width (type)
  ;; One target CL type domain drives declarations, module summaries and
  ;; representation selection. Never ask the host about target FIXNUMs.
  (if (and (consp type) (eq (car type) 'values))
      (unless (member (second type) lambda-list-keywords)
        (native-type-integer-width (second type)))
      (multiple-value-bind (low high bounded) (hir-integer-bounds type)
        (when bounded (1+ (max (integer-length low) (integer-length high)))))))

(defun native-compute-integer-width (value)
  "A proven signed integer width of at most 64, or NIL when unknown."
  (declare (type simple-vector value))
  (let* ((producer (hir-value-producer value))
         (type (if *wasm-inferred-types* (gethash value *wasm-inferred-types* t) (hir-value-type value)))
         (width (unless (eq type t) (native-type-integer-width type))))
    (or (and width (<= 1 width 64) width)
        (and (%hir-instruction-p producer)
          (case (hir-instruction-opcode producer)
            (:constant (let ((literal (first (hir-instruction-attributes producer))))
                         (and (integerp literal) (<= -9223372036854775808 literal 9223372036854775807)
                              (1+ (integer-length literal)))))
            (:primary (native-integer-width (first (hir-instruction-inputs producer)))))))))

(defun native-integer-width (value)
  (declare (type simple-vector value))
  ;; Cache unknown widths as well as known ones within an emission, without
  ;; retaining facts between emissions
  ;; of an HIR graph which a client may have subsequently rewritten.
  (if *wasm-integer-widths*
      (let ((width (native-value-slot *wasm-integer-widths* value)))
        (if (eq width :unknown)
            (setf (native-value-slot *wasm-integer-widths* value) (native-compute-integer-width value)) width))
      (native-compute-integer-width value)))

(defun native-observe-raw-integer-operand (outcome)
  (native-decision-statistic :decision-coverage/raw-integer-operand :measured)
  (native-decision-statistic :decision/raw-integer-operand outcome))

(defun emit-native-unboxed-integer (operand end)
  ;; Only unconditional scalar reads pass their block's terminator. A
  ;; folded operand may leave an entry candidate pending. A later branch,
  ;; loop copy or conditional helper arm cannot initialize it for other uses.
  (declare (type simple-vector operand) (type (or null simple-vector) end))
  (let* ((cached (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* operand)))
         (producer (hir-value-producer operand))
         (literal (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant)
                       (first (hir-instruction-attributes producer)))))
    (cond
          ((and cached (or (eq (svref cached 4) :result) (svref cached 3)))
           (when *native-decision-statistics*
             (native-observe-raw-integer-operand
               (if (eq (svref cached 4) :result) :applied/cached-result :applied/cached-argument)))
           (compiler-statistic (if (eq (svref cached 4) :result)
                                   :optimization/unboxed-result-read :optimization/unboxed-argument-read))
           (wasm-local (svref cached 0)))
          ((and (integerp literal) (<= -2147483648 literal 2147483647))
           ;; Signed LEB32 is also the canonical LEB64 encoding for this range.
           (wasm-byte #x42) (wasm-s32 literal))
          (t
           (let ((initialize (and cached (eq (svref cached 4) :argument) end
                                  (eq end (hir-block-terminator (hir-function-entry *wasm-current-function*))))))
             (when (and *native-decision-statistics* (not (integerp literal)))
               (native-observe-raw-integer-operand
                 (if initialize :applied/initialize-argument :object-extraction)))
             (wasm-get operand)
             ;; Logical ranges and checked producer origins permit scalar
             ;; extraction, but do not distinguish immediate from boxed i64.
             (wasm-call "native-unbox-int64")
             (when initialize
               (compiler-statistic :optimization/unboxed-argument-initialize)
               (wasm-byte #x22) (wasm-u32 (svref cached 0))
               (setf (svref cached 3) t)))))))

(defun native-integer-result-fits-p (name inputs)
  (declare (type symbol name) (type list inputs))
  ;; Derive this from operand types, rather than treating a result assertion
  ;; as evidence that the arithmetic itself cannot overflow.
  (let ((result (hir-inline-result-type name
                  (mapcar (lambda (value)
                    (if *wasm-inferred-types* (gethash value *wasm-inferred-types* t)
                        (hir-value-type value))) (cddr inputs)))))
    (multiple-value-bind (low high bounded) (hir-integer-bounds result)
      (and bounded (<= -9223372036854775808 low high 9223372036854775807)))))

(defun native-inline-shift-opcode (inputs)
  (let* ((left (third inputs)) (count (fourth inputs))
         (width (native-integer-width left))
         (type (if *wasm-inferred-types* (gethash count *wasm-inferred-types* t) (hir-value-type count))))
    (multiple-value-bind (low high known) (hir-integer-bounds type)
      (when (and width known)
        (cond ((or (and (= low high) (minusp low)) (<= -63 low high 0))
               (compiler-statistic :proof/integer-shift-range :right) #x87)
              ((and (<= 0 low high 63) (native-integer-result-fits-p 'ash inputs))
               (compiler-statistic :proof/integer-shift-range :left) #x86))))))

(defun native-inline-nonnegative-division-opcode (name inputs)
  "Prove integer division cannot trap, overflow, or require a floor adjustment."
  (when (and (= (length inputs) 4) (member name '(mod truncate)))
    (multiple-value-bind (a b left)
        (hir-integer-bounds (if *wasm-inferred-types*
          (gethash (third inputs) *wasm-inferred-types* t) (hir-value-type (third inputs))))
      (multiple-value-bind (c d right)
          (hir-integer-bounds (if *wasm-inferred-types*
            (gethash (fourth inputs) *wasm-inferred-types* t) (hir-value-type (fourth inputs))))
        (and left right (<= 0 a b 9223372036854775807) (<= 1 c d 9223372036854775807)
             (if (eq name 'mod) #x82 #x80))))))

(defun native-inline-integer-opcode (name inputs)
  (declare (type symbol name) (type list inputs))
  ;; Ordered comparisons relate adjacent operands. All argument expressions
  ;; have already run in source order before this HIR call; every scalar proof
  ;; is required, even if an earlier comparison would be false. Bound expansion
  ;; so a large rest call keeps the compact shared implementation.
  (when (and (<= 5 (length inputs) 10) (member name '(< > <= >=))
             (every #'native-integer-width (cddr inputs)))
    (return-from native-inline-integer-opcode
      (case name (< #x53) (> #x55) (<= #x57) (>= #x59))))
  (when (and (eq name 'lognot) (= (length inputs) 3))
    (return-from native-inline-integer-opcode (and (native-integer-width (third inputs)) #x85)))
  (when (and (= (length inputs) 3) (member name '(zerop minusp plusp evenp oddp)))
    (let* ((value (third inputs))
           (type (if *wasm-inferred-types* (gethash value *wasm-inferred-types* t) (hir-value-type value)))
           (result (hir-integer-predicate-type name type)))
      (return-from native-inline-integer-opcode
        (cond ((equal result '(eql t)) :true) ((eq result 'null) :false)
              ((native-integer-width value)
               (case name (zerop #x50) (minusp #x53) (plusp #x55) (evenp :evenp) (oddp :oddp)))))))
  (when (and (= (length inputs) 3) (member name '(1+ 1-)))
    (let ((width (native-integer-width (third inputs))))
      (return-from native-inline-integer-opcode
        (and width (or (<= width 63) (native-integer-result-fits-p name inputs))
             (if (eq name '1+) #x7c #x7d)))))
  (when (= (length inputs) 4)
    (let ((identity (hir-integer-identity name
                      (if *wasm-inferred-types* (gethash (third inputs) *wasm-inferred-types* t)
                          (hir-value-type (third inputs)))
                      (if *wasm-inferred-types* (gethash (fourth inputs) *wasm-inferred-types* t)
                          (hir-value-type (fourth inputs))))))
      (when identity (return-from native-inline-integer-opcode identity)))
    (when (eq name 'ash)
      (return-from native-inline-integer-opcode (native-inline-shift-opcode inputs)))
    (let ((left (native-integer-width (third inputs)))
          (right (native-integer-width (fourth inputs))))
      (when (and left right)
        (locally (declare (type (integer 1 64) left right))
          (case name
            (+ (and (or (and (<= left 63) (<= right 63))
                        (native-integer-result-fits-p name inputs)) #x7c))
            (- (and (or (and (<= left 63) (<= right 63))
                        (native-integer-result-fits-p name inputs)) #x7d))
            (* (and (or (<= (+ left right) 64)
                        (native-integer-result-fits-p name inputs)) #x7e))
            (logand #x83) (logior #x84) (logxor #x85)
            ((= eql) #x51) (/= #x52) (< #x53) (> #x55) (<= #x57) (>= #x59)))))))

(defun emit-native-integer-chain (arguments end opcode &optional invariant)
  (declare (type list arguments) (type (unsigned-byte 8) opcode))
  (labels ((operand (value)
             (if invariant
                 (let* ((producer (hir-value-producer value))
                        (literal (and (%hir-instruction-p producer)
                                      (eq (hir-instruction-opcode producer) :constant)
                                      (first (hir-instruction-attributes producer)))))
                   (if (integerp literal)
                       (progn (wasm-byte #x42) (wasm-s64 literal))
                       (progn (wasm-get value)
                         (wasm-call "native-unbox-int64"))))
                 (emit-native-unboxed-integer value end))))
    (loop for tail on arguments while (cdr tail)
          for first = t then nil do
      (operand (first tail))
      (operand (second tail))
      (wasm-byte opcode)
      (unless first (wasm-byte #x71)))))

(defun emit-native-inline-integer (inputs opcode end &optional raw)
  (declare (type list inputs) (type (unsigned-byte 8) opcode))
  ;; Planning proved scalar operands and, for arithmetic, absence of overflow.
  ;; INLINE selects the canonical definition at compilation. Values remain
  ;; boxed at generic HIR boundaries and retain the ordinary value count.
  (when (and (> (length inputs) 4) (member opcode '(#x53 #x55 #x57 #x59)))
    (emit-native-integer-chain (cddr inputs) end opcode)
    (unless raw (wasm-call "native-boolean"))
    (return-from emit-native-inline-integer nil))
  (if (member opcode '(#x86 #x87))
      (let* ((count (fourth inputs))
             (type (if *wasm-inferred-types* (gethash count *wasm-inferred-types* t) (hir-value-type count))))
        (multiple-value-bind (low high known) (hir-integer-bounds type)
          (unless (and known
                       (if (= opcode #x87)
                           (or (and (= low high) (minusp low)) (<= -63 low high 0))
                           (<= 0 low high 63)))
            (error "A native shift lost its count range proof."))
          (compiler-statistic :optimization/inline-shift (if (= opcode #x87) :right :left))
          (emit-native-unboxed-integer (third inputs) end)
          ;; Wasm masks the shift count. Arithmetic right shifts of signed
          ;; i64 by 63 or more instead saturate to the sign bit, as CL requires.
          (if (= low high)
              (progn (wasm-byte #x42) (wasm-s32 (if (= opcode #x87) (min 63 (- low)) low)))
              (progn
                (when (= opcode #x87) (wasm-byte #x42) (wasm-s32 0))
                (emit-native-unboxed-integer count end)
                (when (= opcode #x87) (wasm-byte #x7d))))))
      (dolist (operand (cddr inputs))
        (emit-native-unboxed-integer operand end)))
  (when (and (= (length inputs) 3) (/= opcode #x50))
    (wasm-byte #x42) (wasm-s32 (cond ((member opcode '(#x7c #x7d)) 1) ((= opcode #x85) -1) (t 0))))
  (wasm-byte opcode)
  (unless raw
    (if (< opcode #x60) (wasm-call "native-boolean")
        (emit-native-canonical-integer-box 64))))

(defun native-i31-literal (value)
  ;; A literal is emitted in the target's immediate representation. Types
  ;; and primary facts about a multiple-value group do not prove this.
  (let* ((producer (hir-value-producer value))
         (literal (and (eq (hir-value-kind value) :single)
                       (%hir-instruction-p producer)
                       (eq (hir-instruction-opcode producer) :constant)
                       (first (hir-instruction-attributes producer)))))
    (and (typep literal '(signed-byte 31)) literal)))

(defun emit-native-i31-operand (value &optional testp)
  (let ((literal (native-i31-literal value)))
    (if literal
        (wasm-integer (if testp 1 literal))
        (progn
          (wasm-get value) (wasm-gc #x1a)
          (if testp (wasm-gc #x14 #x6c)
              (progn (wasm-gc #x16 #x6c) (wasm-gc #x1d)))))))

(defun native-binary-bit-name-p (name)
  (member name '(logand logior logxor logeqv lognand lognor logandc1 logandc2 logorc1 logorc2)))

(defun hir-scalar-typep-bound (bound)
  ;; Saturate open endpoints before the shared interval rule takes 1+ or 1-.
  ;; One integer beyond either scalar extreme preserves membership at the edge.
  (if (consp bound)
      (list (max (1- -9223372036854775808) (min (1+ 9223372036854775807) (car bound))))
      bound))

(defun hir-scalar-typep-interval (type)
  "Return the exact intersection with signed i64, or no proof.
An inverted endpoint pair denotes an empty intersection."
  (let ((head (if (consp type) (car type) type)))
    (when (and (member head '(integer fixnum bignum bit mod signed-byte unsigned-byte eql))
               (hir-symbolic-target-type-p type))
      (when (eq type 'bignum)
        (return-from hir-scalar-typep-interval (values 1 0 t)))
      (when (consp type)
        (case head
          (integer (setq type (list 'integer (hir-scalar-typep-bound (second type))
                                            (hir-scalar-typep-bound (third type)))))
          (mod (setq type (if (> (second type) 9223372036854775807) 'unsigned-byte type)))))
      ;; HIR-INTEGER-INTERVAL widens byte widths over 64. Its enclosure is
      ;; exact on the scalar domain for these families, even at enormous widths.
      (multiple-value-bind (low high known) (hir-integer-interval type)
        (when known
          (values (max -9223372036854775808 (or low -9223372036854775808))
                  (min 9223372036854775807 (or high 9223372036854775807)) t))))))

(defun native-integer-typep-interval (inputs)
  ;; Called only for a standard one-value TYPEP. Recheck expansion permission
  ;; separately: the ordinary checked standard entry also supports NOTINLINE.
  (when (and (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*)
             (eq (native-scalar-call-name inputs) 'typep)
             (case (length inputs)
               (4 t)
               (5 (multiple-value-bind (env known) (hir-primary-constant (fifth inputs))
                    (and known (null env))))))
    (multiple-value-bind (type constant) (hir-primary-constant (fourth inputs))
      (when constant (hir-scalar-typep-interval type)))))

(defun emit-native-integer-typep (inputs)
  (multiple-value-bind (low high known) (native-integer-typep-interval inputs)
    (when known
      (let* ((empty (> low high))
             (span (if empty 0 (- high low)))
             ;; A full interval is independent of its starting point.
             (base (if (or empty (and (= low -9223372036854775808) (= high 9223372036854775807))) 0 low)))
        (wasm-integer (+ (if (fifth inputs) 3 2) (if empty 4 0)))
        (wasm-get (third inputs))
        (wasm-get (fourth inputs))
        (wasm-byte #x42) (wasm-s64 base)
        (wasm-byte #x42)
        (wasm-s64 (if (logbitp 63 span) (logior span (ash -1 64)) span))
        (wasm-call "native-typep-integer-range")
        (compiler-statistic :optimization/typep-integer-range)
        t))))

(defun emit-native-byte-field (name inputs)
  (when (and (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
             (= (length inputs) 4) (member name '(byte ldb ldb-test mask-field))
             (eq name (native-scalar-call-name inputs)))
    (let ((width (and (eq name 'byte) (native-i31-literal (third inputs))))
          (position (and (eq name 'byte) (native-i31-literal (fourth inputs)))))
      (cond ((and width position (not (minusp width)) (not (minusp position)))
             (wasm-integer width) (wasm-integer position)
             (wasm-call "native-byte-literals"))
            (t
             (wasm-integer (native-canonical-builtin-code name))
             (wasm-get (third inputs)) (wasm-get (fourth inputs))
             (wasm-call "native-word-field")))
      t)))

(defun emit-native-literal-bit (name inputs)
  (when (and (null *wasm-fixed-call-emitter*) (= (length inputs) 4)
             (native-binary-bit-name-p name)
             (eq name (native-scalar-call-name inputs))
             (eq (hir-value-kind (third inputs)) :single)
             (eq (hir-value-kind (fourth inputs)) :single))
    (let* ((fixed-left (native-i31-literal (third inputs)))
           (literal (or fixed-left (native-i31-literal (fourth inputs)))))
      (when literal
        ;; Each result bit is a unary truth function of the corresponding
        ;; unknown bit. Its outputs at zero and one determine the masks.
        (let* ((zero (if fixed-left (funcall name literal 0) (funcall name 0 literal)))
               (ones (if fixed-left (funcall name literal -1) (funcall name -1 literal))))
          (wasm-byte #x02) (wasm-type :object)
          (wasm-get (if fixed-left (fourth inputs) (third inputs)))
          (wasm-integer (logxor zero ones)) (wasm-integer zero)
          (wasm-call "native-i31-bit-mask")
          (wasm-byte #x0d) (wasm-u32 0) (wasm-byte #x1a)
          (wasm-integer (native-canonical-builtin-code name))
          (dolist (operand (cddr inputs)) (wasm-get operand))
          (wasm-call "native-standard-call2") (wasm-byte #x0b)
          t)))))

(defun emit-native-i31-step (inputs &optional binary-integer-p)
  "Inline immediate successor/predecessor; retain the original fallback."
  ;; The shared scalar entries already handle actual i31 inputs. Duplicate
  ;; their representation/endpoint checks only when the caller favors speed.
  (let ((policy (hir-function-optimization-policy *wasm-current-function*)))
    (when (> (logand policy 3) (logand 3 (ash policy -2)))
      (emit-native-i31-step-worker inputs binary-integer-p))))

(defun emit-native-i31-step-worker (inputs binary-integer-p)
  (let* ((name (native-scalar-call-name inputs)) (value (third inputs))
         (literal-producer (and binary-integer-p (= (length inputs) 4)
                                (hir-value-producer (fourth inputs)))))
    ;; Binary admission comes only from the existing boxed integer arm,
    ;; after its width checks and exclusion of reusable raw SSA results.
    (unless (if binary-integer-p
                (and (= (length inputs) 4) (member name '(+ -))
                     (%hir-instruction-p literal-producer)
                     (eq (hir-instruction-opcode literal-producer) :constant)
                     (eql (first (hir-instruction-attributes literal-producer)) 1))
                (and (= (length inputs) 3) (member name '(1+ 1-))))
      (return-from emit-native-i31-step-worker nil))
    ;; Only actual i31 values enter the cast. The directional endpoint
    ;; keeps the original worker so promotion never wraps the immediate.
    (emit-native-i31-operand value t)
    (wasm-byte #x04) (wasm-type :i32)
    (emit-native-i31-operand value)
    (wasm-integer (if (member name '(1+ +)) 1073741823 -1073741824))
    (wasm-byte #x46) (wasm-byte #x45)
    (wasm-byte #x05) (wasm-integer 0) (wasm-byte #x0b)
    (wasm-byte #x04) (wasm-type :object)
    ;; The binary integer entry has neither a poll nor a values reset.
    ;; The unary standard entry polls, and its inline arm must do so too.
    (unless binary-integer-p (wasm-call "native-poll"))
    (emit-native-i31-operand value) (wasm-integer 1)
    (wasm-byte (if (member name '(1+ +)) #x6a #x6b))
    (wasm-gc #x1c) (wasm-gc #x1b)
    (wasm-byte #x05)
    (if binary-integer-p
        (progn
          (dolist (operand (cddr inputs)) (wasm-get operand))
          (wasm-call (if (eq name '+) "native-add-integer" "native-sub-integer")))
        (progn
          (wasm-integer (native-canonical-builtin-code name)) (wasm-get value)
          (wasm-call "native-standard-call1")))
    (wasm-byte #x0b)
    (compiler-statistic :optimization/i31-step name)
    t))

(defun emit-native-i31-comparison (inputs kind &optional raw)
  ;; The guard supplies an executable representation fact even for a mutable
  ;; counter or an outside caller. Every non-i31 value keeps the real-number
  ;; comparison, including boxed i64, bignums, numeric contagion and errors.
  (let ((policy (hir-function-optimization-policy *wasm-current-function*)))
    (unless (> (logand policy 3) (logand 3 (ash policy -2)))
      (wasm-get (third inputs)) (wasm-get (fourth inputs))
      (wasm-integer (position kind '(:less-real :greater-real :not-greater-real :not-less-real)))
      (wasm-call "native-ordered-compare-inline")
      (when raw (wasm-byte #xd1) (wasm-byte #x45))
      (return-from emit-native-i31-comparison nil)))
  (emit-native-i31-comparison-worker inputs kind raw))

(defun emit-native-i31-comparison-worker (inputs kind raw)
  (emit-native-i31-operand (third inputs) t)
  (emit-native-i31-operand (fourth inputs) t) (wasm-byte #x71)
  (wasm-byte #x04) (wasm-type (if raw :i32 :object))
  (emit-native-i31-operand (third inputs))
  (emit-native-i31-operand (fourth inputs))
  (wasm-byte (ecase kind (:less-real #x48) (:greater-real #x4a)
                         (:not-greater-real #x4c) (:not-less-real #x4e)))
  (unless raw (wasm-call "native-boolean"))
  (wasm-byte #x05)
  (wasm-get (third inputs)) (wasm-get (fourth inputs))
  (wasm-integer (position kind '(:less-real :greater-real :not-greater-real :not-less-real)))
  (wasm-call "native-ordered-compare-inline")
  (when raw (wasm-byte #xd1) (wasm-byte #x45))
  (wasm-byte #x0b))

(defun native-boxed-integer-operand-p (operand)
  ;; Match WASM-GET's reuse and boxing rules. A raw SSA value with
  ;; no saved reference stays on the raw ABI.
  (and (not (and *wasm-multiple-result-locals*
                 (native-value-slot *wasm-multiple-result-locals* operand)))
       (let* ((value (or (and *wasm-reused-values* (native-value-slot *wasm-reused-values* operand)) operand))
              (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))))
         (not (and raw (eq (svref raw 4) :result) (<= (svref raw 5) 1))))))

(defun emit-native-integer-call (inputs &optional output (safety 1))
  (declare (type list inputs) (type (or null simple-vector) output)
           (type (integer 0 3) safety))
  ;; Proven i64 operands use scalar entries. Narrow ranges need no overflow
  ;; test; wider arithmetic uses checked entries which promote to bignums.
  ;; Exact standard names below are stable; ordinary user functions and
  ;; dynamic function values do not enter this path.
  (unless (= (length inputs) 4) (return-from emit-native-integer-call nil))
  (let* ((name (native-scalar-call-name inputs))
         (opcode (cdr (assoc name '((+ . "native-add-int64") (- . "native-sub-int64") (* . "native-mul-int64")
                                   (logand . "native-logand-int64") (logior . "native-logior-int64")
                                   (logxor . "native-logxor-int64") (ash . "native-ash-int64")
                                   (< . "native-lt-int64") (> . "native-gt-int64")
                                   (<= . "native-le-int64") (>= . "native-ge-int64")
                                   (= . "native-eq-int64") (/= . "native-ne-int64")))))
         (arithmetic (member name '(+ - *)))
         (widths (and opcode (mapcar #'native-integer-width (cddr inputs)))))
    (when (member name '(svref aref row-major-aref))
      (return-from emit-native-integer-call (emit-native-vector-call inputs safety)))
    (unless (and opcode (every #'identity widths))
      (return-from emit-native-integer-call nil))
    (when (and arithmetic (every #'native-boxed-integer-operand-p (cddr inputs)))
      (unless (emit-native-i31-step inputs t)
        (dolist (operand (cddr inputs)) (wasm-get operand))
        (wasm-call (ecase name (+ "native-add-integer") (- "native-sub-integer") (* "native-mul-integer"))))
      (return-from emit-native-integer-call t))
    (when (and arithmetic
               (not (if (eq name '*) (<= (+ (first widths) (second widths)) 64)
                        (<= (max (first widths) (second widths)) 63)))
               (not (native-integer-result-fits-p name inputs))
               (not (and (zerop safety) output
                         (let ((result-width (native-type-integer-width (hir-value-type output))))
                           (and result-width (<= result-width 64))))))
      (setq opcode (concatenate 'string opcode "-checked")))
    (dolist (operand (cddr inputs)) (emit-native-unboxed-integer operand nil))
    (wasm-call opcode)
    t))

(defun native-simple-vector-value-p (value &optional (required 'simple-vector))
  (declare (type simple-vector value))
  (let ((type (if *wasm-inferred-types* (gethash value *wasm-inferred-types* t) (hir-value-type value)))
        (producer (hir-value-producer value)))
    (or (hir-type-proves-p type required)
        (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :primary)
             (native-simple-vector-value-p (first (hir-instruction-inputs producer)) required)))))

(defun native-vector-call-width (inputs safety)
  (declare (type list inputs) (type (integer 0 3) safety))
  (unless (= (length inputs) 4) (return-from native-vector-call-width nil))
  (let* ((name (native-scalar-call-name inputs))
         (width (and (member name '(svref aref row-major-aref))
                     (native-simple-vector-value-p (third inputs)) (native-integer-width (fourth inputs)))))
    (when (and width (<= width (if (zerop safety) 64 31))) width)))

(defun emit-native-vector-access (vector index &optional value)
  ;; Keep the original Lisp subscript for the checked dynamic path. The
  ;; shared helpers access the slot only after validating the logical extent.
  (let* ((literal (hir-primary-constant index))
         (constant (typep literal '(integer 0 536870909))))
    (wasm-get vector)
    (if constant (wasm-integer literal) (wasm-get index))
    (when value (wasm-get value))
    (wasm-call (cond (value (if constant "native-vector-set-constant" "native-vector-set"))
                     (constant "native-vector-ref-constant")
                     (t "native-vector-ref")))))

(defun emit-native-vector-call (inputs &optional (safety 1))
  (when (native-vector-call-width inputs safety)
    (emit-native-vector-access (third inputs) (fourth inputs))
    t))

(defun native-list-value-p (value)
  (declare (type simple-vector value))
  (let ((type (if *wasm-inferred-types* (gethash value *wasm-inferred-types* t) (hir-value-type value))))
    (hir-type-proves-p type 'list)))

(defun emit-native-character-call (inputs)
  ;; Exact standard calls share the checked character implementation.
  (declare (type list inputs))
  (let* ((name (native-scalar-call-name inputs))
         (target (cond ((and (= (length inputs) 3) (eq name 'char-code)) "native-character-code-inline")
                       ((and (= (length inputs) 4) (eq name 'char)) "native-character-ref-inline"))))
    (when target
      ;; Retain the function-reference producer's ordinary evaluation while
      ;; sharing the checked worker without an unused function operand.
      (dolist (value (cddr inputs)) (wasm-get value))
      (wasm-call target)
      t)))

(defun emit-native-list-call (inputs safety)
  (declare (type list inputs) (type (integer 0 3) safety))
  (unless (= (length inputs) 3) (return-from emit-native-list-call nil))
  (let* ((name (native-scalar-call-name inputs))
         (listp (native-list-value-p (third inputs))))
    ;; LIST includes NIL and arbitrary conses, including dotted lists. These
    ;; declarations justify removing the generic argument tag dispatch.
    (when (member name '(car first cdr rest))
      ;; These exact standard entries ignore the captured function object.
      ;; Its producer retains normal evaluation; only the unused ABI operand
      ;; disappears. Reuse the same single-argument helpers as inline plans.
      (wasm-get (third inputs))
      (wasm-call (if (and (zerop safety) listp)
                    (if (member name '(car first)) "native-car-list-inline" "native-cdr-list-inline")
                    (if (member name '(car first)) "native-primary" "native-cdr-inline-checked")))
      t)))

(defun native-plan-dynamic-rests (unit)
  ;; Audit every use before changing a binder. A private scalar rest needs
  ;; only its truth value and any observed elements. Keep the independent
  ;; DX packet optimization exclusive to LENGTH-only observations.
  (let ((plans (make-hash-table :test 'eq)) (fuel 8192))
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
      (when (and (< (hir-function-debug-level function) 2)
                 (< (ash (hir-function-optimization-policy function) -4) 3)
                 (not (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*))))
        (let ((uses (make-hash-table :test 'eq)) (candidates nil)
              (scalar (and *wasm-optimization-barriers* *wasm-scalar-entries*
                           (gethash function *wasm-scalar-entries*))))
          (dolist (block (hir-function-blocks function))
            (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
            (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
              (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
              (dolist (input (hir-instruction-inputs instruction))
                (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
                (push instruction (gethash input uses)))
              (case (hir-instruction-opcode instruction)
                ((:debug-step :debug-resume) (setq scalar nil))
                (:dynamic-rest-argument (push instruction candidates))
                (:rest-argument (when scalar (push instruction candidates))))))
          (dolist (producer candidates)
            (let* ((root (hir-instruction-output producer)) (work (list (cons root nil)))
                   (seen (make-hash-table :test 'eq)) (cell nil) (calls nil) (valid t)
                   (project scalar) (presence nil) (elements nil))
              (loop while (and work valid) do
                (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
                (let* ((entry (pop work)) (value (car entry)) (cellp (cdr entry)))
                  (unless (gethash value seen)
                    (setf (gethash value seen) t)
                    (unless (and value (eq (hir-value-kind value) :single) (eq (hir-value-type value) t))
                      (setq valid nil))
                    (when (and project value (or (hir-value-declaration value)
                                                 (gethash value *wasm-optimization-barriers*)))
                      (setq project nil))
                    (dolist (use (gethash value uses))
                      (when (minusp (decf fuel)) (return-from native-plan-dynamic-rests nil))
                      (let* ((opcode (hir-instruction-opcode use)) (inputs (hir-instruction-inputs use))
                             (output (hir-instruction-output use)))
                        (cond
                          ((and cellp (eq opcode :cell-read) (eq (first inputs) value))
                           (push (cons output nil) work))
                          ((and (not cellp) (eq opcode :copy) (eq (first inputs) value))
                           (push (cons output nil) work))
                          ((and (not cellp) (eq value root) (eq opcode :cell-new) (null cell)
                                (let ((binding (first (hir-instruction-attributes use))))
                                  (when (or (hir-binding-special-p binding) (hir-binding-captured-p binding)
                                            (hir-binding-assigned-p binding))
                                    (setq project nil))
                                  (and (eq (hir-binding-owner binding) function)
                                       (eq (hir-binding-cell binding) output)
                                       ;; Exactly the existing direct-cell admission.
                                       (or (not (hir-binding-captured-p binding))
                                           (not (hir-binding-assigned-p binding))))))
                           (setq cell output) (push (cons output t) work))
                          ((and (not cellp) (member opcode '(:branch :truth)))
                           (setq presence t))
                          ((and (not cellp) (eq opcode :call) (null (cdddr inputs))
                                (eq (third inputs) value) (not (eq value (first inputs)))
                                (not (eq value (second inputs))))
                           (case (gethash use *wasm-inline-simple-calls*)
                             (:length (push use calls))
                             ;; Both value and fused :ENDP-LIST keep their
                             ;; checkpoints and only test nullness. :CHECKED-ENDP
                             ;; also examines physical list shape.
                             ((:null :endp-list) (setq presence t))
                             ((:checked-car :car :guarded-car :car-cons :list-path)
                              ;; :LIST-PATH also implements out-of-line calls.
                              ;; Admit only inline CDR* followed by one CAR.
                              (let ((path (standard-function-list-path (native-scalar-call-name inputs))))
                                (if (and (eq (car (last path)) :car)
                                         (every (lambda (step) (eq step :cdr)) (butlast path)))
                                    (push (cons use (1- (length path))) elements)
                                    (setq valid nil))))
                             (otherwise (setq valid nil))))
                          (t (setq valid nil))))))))
              (when valid
                (let ((index (first (hir-instruction-attributes producer))))
                  (cond
                    ((and project (null calls) (or presence elements))
                     (setf (gethash producer plans) (cons (if presence :presence :elements) cell))
                     (dolist (read elements)
                       (setf (gethash (car read) plans) (cons (+ index (cdr read)) cell))))
                    ((and calls (not presence) (null elements)
                          (eq (hir-instruction-opcode producer) :dynamic-rest-argument))
                     (setf (gethash function plans) t (gethash producer plans) (cons index cell))
                     (dolist (call calls) (setf (gethash call plans) index)))))))))))
    plans))

(defun native-forward-return-source (function &optional allow-block-return)
  ;; Bound the audit to two physical blocks, including any unreachable ones.
  ;; Validated HIR supplies the edge arity and multiple-value operand kinds.
  (let ((blocks (hir-function-blocks function)))
    (when (and (cdr blocks) (null (cddr blocks)))
      (let* ((entry (hir-function-entry function))
             (end (hir-block-terminator entry))
             (opcode (hir-instruction-opcode end))
             (target (first (hir-instruction-attributes end))))
        (when (and (or (eq opcode :jump) (and allow-block-return (eq opcode :block-return)))
                   (not (eq entry target))
                   (eq target (if (eq entry (first blocks)) (second blocks) (first blocks)))
                   (null (hir-block-instructions target)))
          (let ((return (hir-block-terminator target))
                (parameter (first (hir-block-parameters target))))
            (when (and parameter (eq (hir-instruction-opcode return) :return)
                       (eq (first (hir-instruction-inputs return)) parameter))
              (values (if (eq opcode :jump) (first (hir-instruction-inputs end))
                          (third (hir-instruction-inputs end))) end))))))))

(defun native-plan-inline-simple (unit &optional sealed-entries certificates)
  (declare (type hir-unit unit))
  ;; Match exact standard operations and the reserved LOOP primitive by
  ;; symbol identity. NOTINLINE vetoes expansion. Never select by builtin ID.
  (let ((arithmetic nil) (list-accesses nil) (observations nil) (integer-operands nil) (predicates nil)
        (fuel 4096)
        (arithmetic-functions 0))
    (declare (type (integer -1 4096) fuel))
    (dolist (function (hir-unit-functions unit))
      ;; Only inline TRUNCATE needs full multiple-value demand here. Compute
      ;; it on first use, then share the table within this function's plan.
      (let ((full nil)
            (arithmeticp (and *wasm-proven-integer-arithmetic*
                              (< (hir-function-debug-level function) 2)
                              (< (ash (hir-function-optimization-policy function) -4) 3)
                              (not (and *wasm-optimization-barriers*
                                        (gethash function *wasm-optimization-barriers*))))))
      (when *native-decision-statistics*
        (if arithmeticp
            (incf arithmetic-functions)
            (native-decision-statistic :decision-coverage/checked-integer-arithmetic
              (cond ((null *wasm-proven-integer-arithmetic*) :planner-unavailable)
                    ((>= (hir-function-debug-level function) 2) :debug)
                    ((>= (ash (hir-function-optimization-policy function) -4) 3) :compilation-speed)
                    (t :optimization-barrier)))))
      (dolist (block (hir-function-blocks function))
        (let ((allocated nil) (fields nil))
        (dolist (instruction (hir-block-instructions block))
          ;; Share the ordinary traversal, including the old selection budget
          ;; for instructions in eligible functions. Exhaustion discards the
          ;; executable-fact candidates; ordinary and comparison plans continue.
          (when (and arithmeticp (not (minusp fuel)) (minusp (decf fuel)))
            (setq arithmetic nil list-accesses nil integer-operands nil predicates nil))
          (when (eq (hir-instruction-opcode instruction) :call)
            (let* ((inputs (hir-instruction-inputs instruction)) (reference (second inputs))
                   (producer (hir-value-producer reference))
                   (attributes (and (%hir-instruction-p producer)
                     (eq (hir-instruction-opcode producer) :function-reference)
                     (hir-instruction-attributes producer)))
                   (standard-name (native-standard-operation reference))
                   (name (and attributes
                              (not (eq (hir-reference-policy (first attributes) (second attributes)) 'notinline))
                              (first attributes)))
                   (kind (case name
                     ((1+ 1- + - * logand logior logxor lognot ash < > <= >= = /= zerop minusp plusp evenp oddp)
                      (or (and (zerop (hir-instruction-safety-level instruction))
                               (native-inline-integer-opcode name inputs))
                          ;; Canonical exact primitives can bypass function
                          ;; dispatch without claiming finite scalar operands.
                          ;; Their shared implementations retain every check
                          ;; and arbitrary-precision operation at all safeties.
                          (and (= (length inputs) 4)
                               (case name (ash :ash-general) (logand :logand-general)
                                 (< :less-real) (> :greater-real)
                                 (<= :not-greater-real) (>= :not-less-real)))
                          (and (= (length inputs) 3)
                               (member name '(zerop minusp plusp evenp oddp))
                               (if (or *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
                                   (and (eq name 'zerop) :zero-number)
                                   :checked-number-predicate))))
                     (integer-length (and (= (length inputs) 3) :integer-length))
                     (characterp (and (= (length inputs) 3) :characterp))
                     (mod (and (= (length inputs) 4)
                       (or (and (zerop (hir-instruction-safety-level instruction))
                                (native-inline-nonnegative-division-opcode name inputs))
                           (and (or (= (hir-instruction-safety-level instruction) 3)
                                    (every #'native-integer-width (cddr inputs))) :mod-general))))
                     (truncate
                      (and (= (length inputs) 4)
                           (not (native-value-slot
                                  (or full (setq full (native-full-groups function)))
                                  (hir-instruction-output instruction)))
                           (or (and (zerop (hir-instruction-safety-level instruction))
                                    (native-inline-nonnegative-division-opcode name inputs))
                               (and (or (= (hir-instruction-safety-level instruction) 3)
                                        (every #'native-integer-width (cddr inputs))) :truncate-primary))))
                     (endp (and (null *wasm-fixed-call-emitter*) (= (length inputs) 3) :checked-endp))
                     ((car first cdr rest)
                      (and (= (length inputs) 3)
                           (if (and (zerop (hir-instruction-safety-level instruction))
                                    (native-list-value-p (third inputs)))
                               (if (hir-type-proves-p
                                     (if *wasm-inferred-types*
                                         (gethash (third inputs) *wasm-inferred-types* t)
                                         (hir-value-type (third inputs))) 'cons)
                                   (if (member name '(car first)) :car-cons :cdr-cons)
                                   (if (member name '(car first)) :car :cdr))
                               (if (member name '(car first)) :checked-car :checked-cdr))))
                     ((rplaca rplacd)
                      (and (= (length inputs) 4)
                           (zerop (hir-instruction-safety-level instruction))
                           (hir-type-proves-p
                             (if *wasm-inferred-types*
                                 (gethash (third inputs) *wasm-inferred-types* t)
                                 (hir-value-type (third inputs))) 'cons)
                           (if (eq name 'rplaca) :rplaca-cons :rplacd-cons)))
                     (eq (and (= (length inputs) 4) :eq))
                     (eql (and (= (length inputs) 4)
                       ;; Proven scalar integers have the same EQL identity
                       ;; exactly when their mathematical integer values agree.
                       (or (and (zerop (hir-instruction-safety-level instruction))
                                (native-inline-integer-opcode name inputs))
                       ;; EQL differs from EQ only for numbers and characters.
                       ;; A nonnumeric, noncharacter literal proves identity
                       ;; comparison sufficient, even when the other type is T.
                       (if (some (lambda (input)
                             (let ((producer (hir-value-producer input)))
                               (or (and (%hir-instruction-p producer)
                                    (eq (hir-instruction-opcode producer) :constant)
                                    (let ((literal (first (hir-instruction-attributes producer))))
                                      (not (or (numberp literal) (characterp literal)))))
                                   (and (zerop (hir-instruction-safety-level instruction))
                                        *wasm-inferred-types*
                                        (hir-type-proves-p (gethash input *wasm-inferred-types* t)
                                          '(not (or number character))))))) (cddr inputs))
                           :eq :eql))))
                     (cons (and (= (length inputs) 4) :cons))
                     ;; Canonical LIST needs only its fresh result spine.
                     ;; Large ordinary calls already emit that same spine as
                     ;; argument transport, so this never expands their code.
                     ;; HIR operands preserve source evaluation order.
                     (list :list)
                     ;; Reuse the transport spine emitter with the final
                     ;; operand as its tail. This allocates fewer conses than
                     ;; an ordinary call packet at every supported arity.
                     ;; Binary LIST* is CONS, including its field proofs.
                     (list* (and (cddr inputs)
                                 (case (length inputs)
                                   (3 :left) (4 :cons) (otherwise :list-star))))
                     (consp (and (= (length inputs) 3) :consp))
                     (typep
                      ;; The bare standard type only tests the object's cons
                      ;; shape. Leave compound and environment-dependent
                      ;; specifiers to the checked ordinary entry.
                      (and (eq standard-name 'typep)
                           (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*)
                           (case (length inputs)
                             (4 t)
                             (5 (multiple-value-bind (environment known)
                                    (hir-primary-constant (fifth inputs))
                                  (and known (null environment)))))
                           (eq (hir-primary-constant (fourth inputs)) 'cons)
                           :typep-cons))
                     (atom (and (= (length inputs) 3) :atom))
                     (listp (and (= (length inputs) 3) :listp))
                     (functionp (and (= (length inputs) 3) :functionp))
                     (identity (and (= (length inputs) 3) :left))
                     (simple-vector-p (and (= (length inputs) 3) :simple-vector-p))
                     (vectorp (and (= (length inputs) 3) :vectorp))
                     (stringp (and (= (length inputs) 3) :stringp))
                     (symbolp (and (= (length inputs) 3) :symbolp))
                     (integerp (and (= (length inputs) 3) :integerp))
                     (char (and (= (length inputs) 4) :character-ref))
                     (char-code (and (= (length inputs) 3) :character-code))
                     (code-char (and (= (length inputs) 3) :code-character))
                     (make-string
                      (and (= (length inputs) 3) (native-integer-width (third inputs))
                           :make-string))
                     (list-length (and (= (length inputs) 3) :list-length))
                     (make-array
                      (and (member (length inputs) '(3 5))
                           (native-integer-width (third inputs))
                        (cond
                          ((= (length inputs) 3) :make-simple-vector)
                          ((= (length inputs) 5)
                           (let* ((key (hir-value-producer (fourth inputs)))
                                  (initial (hir-value-producer (fifth inputs))))
                             (when (and (%hir-instruction-p key)
                                        (eq (hir-instruction-opcode key) :constant))
                               (case (first (hir-instruction-attributes key))
                                 (:initial-element :make-simple-vector)
                                 (:element-type
                                  (and (%hir-instruction-p initial)
                                       (eq (hir-instruction-opcode initial) :constant)
                                       (eq (first (hir-instruction-attributes initial)) 'character)
                                       :make-character-vector)))))))))
                     ;; Checked shared array reads retain general element kinds
                     ;; and physical capacity. Only one-subscript SBIT has the
                     ;; rank-one contract used by this compact entry.
                     (sbit (and (= (length inputs) 4) :sbit-ref))
                     (row-major-aref (and (= (length inputs) 4) :row-major-ref))
                     (gethash (and (member (length inputs) '(4 5)) :gethash))
                     ;; ACROSS must reject nonvectors even for a dead count.
                     (miricl::%%vector-length (and (= (length inputs) 3) :checked-vector-length))
                     (length (and (= (length inputs) 3)
                       (cond ((and (zerop (hir-instruction-safety-level instruction))
                                   (native-simple-vector-value-p (third inputs))) :vector-length)
                             ((native-simple-vector-value-p (third inputs) 'vector) :checked-vector-length)
                             (t :length))))
                     ((null not) (and (= (length inputs) 3) :null))
                     (otherwise (and (equal name '(setf gethash))
                                     (member (length inputs) '(5 6)) :puthash)))))
              (when (and (eq name 'map) (eq standard-name 'map)
                         (null *wasm-fixed-call-emitter*)
                         (native-packed-map-p inputs))
                (setq kind :packed-map4))
              ;; These are compact checked calls, including under NOTINLINE.
              ;; The shared worker preserves NIL and checks each intermediate
              ;; CAR/CDR rather than expanding every composite path in callers.
              (when (and (null kind) (null *wasm-fixed-call-emitter*) (= (length inputs) 3)
                         (standard-function-list-path standard-name))
                (setq kind :list-path))
              (when (and (null kind) (null *wasm-fixed-call-emitter*)
                         (native-search-list-code standard-name inputs))
                (setq kind :search-list))
              ;; The out-of-line APPLY entry owns both checkpoints and
              ;; arbitrary result groups. Only replace a direct global
              ;; reference. Computed designators keep the object selected
              ;; before argument evaluation, even on a speculative miss.
              (when (and attributes (eq standard-name 'apply)
                         (<= 4 (length inputs) 6) (null *wasm-closed-worker-functions*)
                         (native-ieee-call-p instruction))
                (setq kind :ieee-apply))
              ;; Exact one-value standard operations can use a checked fixed
              ;; entry without carrying a global function lookup. No purity,
              ;; valid-argument or fixed-method claim follows from this plan.
              (when (and (null kind) (null *wasm-fixed-call-emitter*) (<= 2 (length inputs) 6)
                         (native-standard-function-name-p standard-name)
                         (eql (standard-function-result-count standard-name (- (length inputs) 2)) 1))
                (setq kind :standard-call))
              ;; SVREF and its installed setter require a simple vector. The
              ;; ordinary checked imports own their poll and framed miss.
              ;; Sealed substrate calls retain their own checkpoint convention.
              (when (and (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
                         (not (gethash instruction *wasm-inline-vector-calls*))
                         (or (and (eq name 'svref) (= (length inputs) 4))
                             (and (equal name '(setf svref)) (= (length inputs) 5))))
                (setq kind (if (eq name 'svref) :svref :set-svref)))
              (when (and (equal name '(setf char)) (= (length inputs) 5))
                (setq kind
                  (if (and (zerop (hir-instruction-safety-level instruction))
                           (native-integer-width (fifth inputs))
                           (hir-type-proves-p
                             (if *wasm-inferred-types* (gethash (fourth inputs) *wasm-inferred-types* t)
                                 (hir-value-type (fourth inputs))) 'simple-string)
                           (hir-type-proves-p
                             (if *wasm-inferred-types* (gethash (third inputs) *wasm-inferred-types* t)
                                 (hir-value-type (third inputs))) 'character))
                      :simple-character-set :character-set)))
              ;; Keep the existing proven simple-vector store when available.
              ;; All other canonical ROW-MAJOR-AREF stores use the checked
              ;; physical array operation, including at nonzero SAFETY.
              (when (and (equal name '(setf row-major-aref)) (= (length inputs) 5)
                         (not (gethash instruction *wasm-inline-vector-calls*)))
                (setq kind :row-major-set))
              (when (and *wasm-inferred-types* (zerop (hir-instruction-safety-level instruction))
                         (member name '(consp atom listp functionp simple-vector-p vectorp stringp symbolp integerp characterp null not eq eql = /= < <= > >=)))
                (let ((type (gethash (hir-instruction-output instruction) *wasm-inferred-types* t)))
                  (cond ((equal type '(eql t)) (setq kind :true))
                        ((eq type 'null) (setq kind :false)))))
              (when kind
                    (when (and arithmeticp (not (minusp fuel))
                               (plusp (hir-instruction-safety-level instruction))
                               (or (and (eq kind :standard-call)
                                        (or (and (= (length inputs) 4) (member name '(+ - * logior logxor)))
                                            (and (= (length inputs) 3)
                                                 (or (member name '(1+ 1-))
                                                     (and (eq name 'lognot)
                                                          (null *wasm-closed-worker-functions*))))))
                                   (and (eq kind :logand-general) (eq name 'logand))
                                   (and (eq kind :ash-general) (eq standard-name 'ash))))
                      ;; NAME already requires a direct canonical reference
                      ;; with expansion permission, including NOTINLINE.
                      (push (cons instruction name) arithmetic))
                    (when (and arithmeticp (not (minusp fuel)) *wasm-inferred-types*
                               (case kind
                                 ((:checked-car :checked-cdr :checked-endp)
                                  (hir-type-proves-p (gethash (third inputs) *wasm-inferred-types* t) 'list))
                                 (:standard-call
                                  (and (null *wasm-closed-worker-functions*)
                                       (case name
                                         ((rplaca rplacd)
                                          (and (= (length inputs) 4)
                                               (hir-type-proves-p
                                                 (gethash (third inputs) *wasm-inferred-types* t) 'cons))))))))
                      ;; Mixed facts only select roots. The shared executable
                      ;; query below independently certifies every operand.
                      (push (cons instruction name) list-accesses))
                    (when (and arithmeticp (not (minusp fuel))
                               name (eq name standard-name)
                               (not (member kind '(:true :false :evenp :oddp)))
                               (not (integerp kind))
                               (case (length inputs)
                                 (3 (or (standard-function-predicate-type name)
                                        (member name '(zerop minusp plusp evenp oddp))))
                                 (4 (member name '(eq eql = /= < <= > >=))))
                               (or (not (eq kind :standard-call))
                                   (and (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*))))
                      (push (cons instruction name) predicates))
                    (when (and arithmeticp (not (minusp fuel))
                               (or (eq kind :integer-length)
                                   (and (eq kind :standard-call) (eq name 'logcount)
                                        (= (length inputs) 3)))
                               (not (zerop (hir-instruction-safety-level instruction)))
                               (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*)
                               (let ((policy (hir-function-optimization-policy function)))
                                 (> (logand policy 3) (logand 3 (ash policy -2)))))
                      (push (third inputs) integer-operands))
                    (when (and arithmeticp (not (minusp fuel))
                               (or (member kind '(:checked-car :checked-cdr :checked-endp))
                                   (and (eq kind :standard-call) (member name '(rplaca rplacd))
                                        (= (length inputs) 4)
                                        (not *wasm-closed-worker-functions*)
                                        (not *wasm-fixed-call-emitter*))))
                      (push (cons instruction name) fields))
                    (when (member kind '(:cons :list :list-star)) (setq allocated t))
                    (when (and allocated *wasm-cons-forward-blocks*
                               (member kind '(:car :cdr :car-cons :cdr-cons :checked-car :checked-cdr)))
                      (setf (gethash block *wasm-cons-forward-blocks*) t))
                    (compiler-statistic :planning/inline-primitive kind)
                    (setf (gethash instruction *wasm-inline-simple-calls*) kind)

                    (when (and *wasm-snapshot-mask-functions* (eq kind :logand-general))
                      ;; Direct entries can copy the function record. The
                      ;; copies still share the same HIR entry block.
                      (setf (gethash (hir-function-entry function) *wasm-snapshot-mask-functions*) t))
                    (when (and (eq kind :standard-call) (eq standard-name 'ldb)
                               (cdddr inputs) (null (cddddr inputs))
                               *wasm-optimization-barriers* (not *wasm-closed-worker-functions*))

                      (when (null (cdr (hir-function-blocks function)))
                        (unless *wasm-literal-byte-extract-owners*
                          (setq *wasm-literal-byte-extract-owners* (make-hash-table :test 'eq)))
                        (setf (gethash function *wasm-literal-byte-extract-owners*) t))
                      )
                    ;; Only an immediate canonical reference can disappear.
                    ;; Computed designators retain their evaluation and identity.
                    (when attributes
                      (setf (gethash reference *wasm-inline-references*) t))))))
          (when (cdr fields) (push (nreverse fields) observations))))))
    (when (and *native-decision-statistics* (plusp arithmetic-functions))
      (native-decision-statistic :decision-coverage/checked-integer-arithmetic
        (if (minusp fuel) :selection-budget :measured) arithmetic-functions))
    (native-plan-proven-integers unit arithmetic list-accesses sealed-entries certificates integer-operands predicates)
    (unless (minusp fuel) (native-plan-cons-observations observations))
  (native-plan-character-code-fusion unit)
  *wasm-inline-simple-calls*))

(defun native-store-snapshot-local (value)
  ;; A resident boxed reference survives callbacks in this invocation's local.
  ;; WASM-GET can also construct packets or box results on demand.
  (unless (or (and *wasm-captured-result-locals* (native-value-slot *wasm-captured-result-locals* value))
              (and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* value)))
    (when *wasm-reused-values*
      (setq value (or (native-value-slot *wasm-reused-values* value) value)))
    (unless (or (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* value))
                (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))
                (and *wasm-inline-constants* (native-value-slot *wasm-inline-constants* value)))
      (native-value-slot *wasm-locals* value))))

(defun emit-native-store-local-check (local)
  (wasm-byte #x02) (wasm-byte #x40)
  (wasm-local local) (wasm-gc #x1a) (wasm-gc #x15 #x6c) ; NIL or i31
  (wasm-byte #x0d) (wasm-u32 0)
  (wasm-local local) (wasm-gc #x1a) (wasm-gc #x14 2) ; cons
  (wasm-byte #x0d) (wasm-u32 0)
  (wasm-local local) (wasm-gc #x1a) (wasm-gc #x14 1) ; object header
  (wasm-byte #x04) (wasm-byte #x40)
  (wasm-byte #x42) (wasm-s64 1)
  (wasm-local local) (wasm-gc #x1a) (wasm-gc #x16 1) (wasm-gc 2 1 0)
  ;; I64.SHL uses the low six bits of the immutable header word.
  (wasm-byte #xad) (wasm-byte #x86)
  (wasm-byte #x42) (wasm-s64 (native-special-header-mask))
  (wasm-byte #x83) (wasm-byte #x50) (wasm-byte #x0d) (wasm-u32 1)
  (wasm-byte #x0b)
  (wasm-local local) (wasm-call "native-vector-value") (wasm-byte #x1a)
  (wasm-byte #x0b))

(defun native-store-value-admitted-p (value)
  ;; A field of a checked cons can still need admission. Follow the actual
  ;; scalar producer. BOOLE-I31, INT64 and the checked BOOLE-NATIVE
  ;; fallback all construct Lisp integers for these binary bit operators.
  (let* ((source (native-predicate-source value *wasm-reused-values*))
         (producer (hir-value-producer source))
         (kind (gethash producer *wasm-inline-simple-calls*)))
    (or (native-reference-value-p value) (native-i31-literal source)
        (and (%hir-instruction-p producer)
             (case (hir-instruction-opcode producer)
               (:constant (member (first (hir-instruction-attributes producer)) '(nil t)))
               (:call
                (or (integerp kind) (member kind '(:true :false :cons :list))
                    (and (member kind '(:standard-call :logand-general))
                         (let ((inputs (hir-instruction-inputs producer)))
                           (and (= (length inputs) 4)
                                (native-binary-bit-name-p (native-scalar-call-name inputs))))))))))))

(defun native-plan-cons-observations (blocks)
  ;; Each list is one basic block in execution order. SSA copies retain the
  ;; identical input object across calls and mutation. A cell reread or an
  ;; accessor result is a different value. No facts cross a landing or join.
  (dolist (calls blocks)
    (let ((seen (make-hash-table :test 'eq)))
      (dolist (entry calls)
        (let* ((call (car entry)) (name (cdr entry))
               (operand (third (hir-instruction-inputs call)))
               (source (hir-copy-source operand))
               (first (gethash source seen))
               (seed (and first (gethash first *wasm-inline-simple-calls*)))
               (mutation (member name '(rplaca rplacd)))
               (cons-p (and first
                         (or (member seed '(:standard-call :checked-rplaca-cons :checked-rplacd-cons
                                            :car-cons :cdr-cons :guarded-car :guarded-cdr))
                             (native-proven-truth operand 1)
                             (native-proven-truth (third (hir-instruction-inputs first)) 1)))))
          (when first
            ;; On normal return a checked accessor or ENDP admitted LIST.
            ;; A returning checked mutation admitted CONS even without a test.
            (when (or cons-p (not mutation))
              (when (and cons-p (member seed '(:checked-car :checked-cdr)))
                (setf (gethash first *wasm-inline-simple-calls*)
                      (if (eq seed :checked-car) :guarded-car :guarded-cdr)))
              (setf (gethash call *wasm-inline-simple-calls*)
                (case name
                  ((car first) (if cons-p :car-cons :car))
                  ((cdr rest) (if cons-p :cdr-cons :cdr))
                  (endp :endp-list)
                  (rplaca :checked-rplaca-cons)
                  (rplacd :checked-rplacd-cons)))))
          (when (or (null first) mutation)
            (setf (gethash source seen) call)))))))

(defun native-cell-storage-roots (unit)
  "Bound the executable query for checked private integer storage."
  (let ((cells (make-hash-table :test 'eq)) (roots nil) (fuel 4096))
    ;; Count operands as well as instructions before the second graph scan.
    ;; Exhaustion supplies no storage roots, including partially found cells.
    (dolist (function (hir-unit-functions unit))
      (dolist (block (hir-function-blocks function))
        (when (minusp (decf fuel)) (return-from native-cell-storage-roots nil))
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (when (minusp (decf fuel)) (return-from native-cell-storage-roots nil))
          (dolist (input (hir-instruction-inputs instruction))
            (declare (ignore input))
            (when (minusp (decf fuel)) (return-from native-cell-storage-roots nil)))
          (when (and (eq (hir-instruction-opcode instruction) :cell-new)
                     (plusp (hir-instruction-safety-level instruction))
                     (< (hir-function-debug-level function) 2)
                     *wasm-optimization-barriers*
                     (not (gethash function *wasm-optimization-barriers*))
                     (not (gethash (hir-instruction-output instruction) *wasm-optimization-barriers*))
                     (native-compute-integer-width (first (hir-instruction-inputs instruction))))
            ;; Mixed facts only select roots. The query proves each value anew.
            (setf (gethash (hir-instruction-output instruction) cells) t)
            (push (first (hir-instruction-inputs instruction)) roots)))))
    (when (zerop (hash-table-count cells)) (return-from native-cell-storage-roots nil))
    (dolist (function (hir-unit-functions unit))
      (dolist (block (hir-function-blocks function))
        (dolist (instruction (hir-block-instructions block))
          (when (and (eq (hir-instruction-opcode instruction) :cell-write)
                     (gethash (first (hir-instruction-inputs instruction)) cells))
            ;; Include every actual store, even when its mixed type is unknown.
            (push (second (hir-instruction-inputs instruction)) roots)))))
    roots))

(defun native-plan-checked-integer-copies (required baseline)
  "Offer exact lexical snapshots that the executable proof query visited."
  (let ((candidates (make-hash-table :test 'eq))
        (copies (make-hash-table :test 'eq))
        (fuel 4096))
    (maphash
     (lambda (value needed)
       (declare (ignore needed))
       (when (%hir-value-p value)
         (let ((producer (hir-value-producer value))
               (function (hir-value-owner value)))
           (when (and (eq (hir-value-declaration value) 'fixnum) (%hir-instruction-p producer)
                      (eq (hir-value-kind value) :single)
                      (plusp (hir-instruction-safety-level producer))
                      (< (hir-function-debug-level function) 2)
                      (not (gethash function *wasm-optimization-barriers*))
                      (case (hir-instruction-opcode producer)
                        (:copy (eq (hir-value-kind (first (hir-instruction-inputs producer))) :single))
                        (:cell-read
                         (let* ((cell (first (hir-instruction-inputs producer)))
                                (origin (hir-value-producer cell)))
                           (and (%hir-instruction-p origin)
                                (eq (hir-instruction-opcode origin) :cell-new)
                                (not (gethash cell *wasm-optimization-barriers*))))))
                      (not (hir-type-proves-p (gethash value baseline t) 'fixnum)))
             (setf (gethash value candidates) t (gethash function copies) nil)))))
     required)
    (maphash
     (lambda (function groups)
       (block function
         (dolist (block (hir-function-blocks function))
           (let ((observations nil))
             (dolist (instruction (hir-block-instructions block))
               (when (minusp (decf fuel)) (return-from native-plan-checked-integer-copies nil))
               (let ((value (hir-instruction-output instruction)))
                 (when (gethash value candidates)
                   ;; A promoted read observes the same immutable SSA object
                   ;; as an earlier copy from this root. Begin at a real
                   ;; declared observation and never move it across a block.
                   (let* ((source (and (eq (hir-instruction-opcode instruction) :copy)
                                       (hir-copy-source value)))
                          (previous (and source (cdr (assoc source observations)))))
                     (if previous
                         (push value (cdr previous))
                         (let ((group (list value)))
                           (when (nthcdr 7 groups)
                             (setf (gethash function copies) :exhausted)
                             (return-from function nil))
                           (when source (push (cons source group) observations))
                           (push group groups)))))))))
         (setf (gethash function copies) groups)))
     copies)
    (when (plusp (hash-table-count copies)) copies)))

(defun native-checked-integer-plans (proven arithmetic comparisons predicates)
  (native-plan-proven-integer-arithmetic arithmetic proven)
  (native-plan-proven-integer-comparisons comparisons proven)
  (dolist (entry predicates)
    (native-plan-proven-predicate (car entry) (cdr entry) proven)))

(defun native-checked-integer-live-uses (function)
  (let* ((reachable (native-proof-reachable-blocks function))
         (blocks (remove-if (lambda (block)
                              (and reachable (not (svref reachable (hir-block-id block)))))
                   (nth-value 1 (hir-forward-blocks function))))
         (*wasm-scalar-groups* (native-value-table function))
         (*wasm-single-calls* (native-value-table function))
         (live (native-live-values function nil blocks)))
    (dolist (block blocks)
      (let* ((end (hir-block-terminator block)) (successors (hir-instruction-attributes end)))
        (when (and (eq (hir-instruction-opcode end) :branch)
                   (not (eq (first successors) (second successors))))
          (multiple-value-bind (truth known producer)
              (native-proven-truth (first (hir-instruction-inputs end)) (hir-instruction-safety-level end))
            (declare (ignore truth))
            ;; Constant condition lowering consumes this proof without
            ;; materializing the original call's output.
            (when (and known producer)
              (setf (native-value-slot live (hir-instruction-output producer)) t))))))
    live))

(defun native-plan-declared-integer-guards
    (unit roots entries certificates baseline copies arithmetic comparisons predicates ordinary)
  ;; Reuse the baseline at cross-function edges, so one trial can remove
  ;; one check per function independently. Keep the ordinary plans installed
  ;; until all ablations finish.
  (let ((baseline-kinds *wasm-inline-simple-calls*)
        (baseline-arithmetic *wasm-proven-integer-arithmetic*)
        (trial-kinds (make-hash-table :test 'eq))
        (checks (make-hash-table :test 'eq))
        (admitted (make-hash-table :test 'eq))
        (schedule (make-array 8 :initial-element nil)))
    (maphash (lambda (instruction kind) (setf (gethash instruction trial-kinds) kind)) baseline-kinds)
    (maphash (lambda (owner values)
               (unless (eq values :exhausted)
                 (loop for group in values for index from 0 do
                   (push (cons owner group) (svref schedule index))
                   (setf (gethash (first group) checks) group))))
             copies)
    (labels ((plans ()
               (let ((results (make-hash-table :test 'eq))
                     (guards (make-hash-table :test 'eq))
                     (live (make-hash-table :test 'eq))
                     (*wasm-inline-simple-calls* trial-kinds)
                     (*wasm-proven-integer-arithmetic* (make-hash-table :test 'eq))
                     (*compilation-statistics* nil)
                     (*native-decision-statistics* nil))
                 (maphash (lambda (value premises) (setf (gethash value guards) premises)) *wasm-type-guards*)
                 (maphash (lambda (checked group)
                            (dolist (value group)
                              (push (cons checked 'fixnum) (gethash value guards)))) checks)
                 (dolist (entry ordinary)
                   (setf (gethash (car entry) trial-kinds) (cdr entry)))
                 (native-checked-integer-plans
                   (infer-hir-types-checked unit roots t entries t
                     *wasm-result-callees* *hir-standard-operations* guards certificates
                     *wasm-optimization-barriers* baseline) arithmetic comparisons predicates)
                 (loop for entry in ordinary for instruction = (car entry)
                       for kind = (gethash instruction trial-kinds)
                       for proof = (gethash instruction *wasm-proven-integer-arithmetic*)
                       for output = (hir-instruction-output instruction)
                       for owner = (hir-value-owner output)
                       when (and (consp (gethash owner copies))
                                 (plusp (hir-instruction-safety-level instruction))
                                 (or (not (equal kind (gethash instruction baseline-kinds)))
                                     (not (equalp proof (gethash instruction baseline-arithmetic))))
                                 (native-value-slot
                                   (or (gethash owner live)
                                       (setf (gethash owner live)
                                         (native-checked-integer-live-uses owner)))
                                   output))
                       do (push (list instruction kind proof) (gethash owner results)))
                 results))
             (same-plan (left right)
               (and (eq (first left) (first right))
                    (equal (second left) (second right))
                    (equalp (third left) (third right)))))
      (when (plusp (hash-table-count checks))
        (let ((selected (plans)))
          (loop for batch across schedule do
            (dolist (entry batch) (remhash (second entry) checks))
            (when (some (lambda (entry) (gethash (car entry) selected)) batch)
              (let ((alternate (plans)))
                (dolist (entry batch)
                  (let* ((owner (car entry)) (value (second entry))
                         (dependent (set-difference (gethash owner selected)
                                      (gethash owner alternate) :test #'same-plan)))
                    (when dependent
                      (setf (gethash value checks) (cdr entry))
                      (dolist (plan dependent)
                        (push value (gethash (first plan) admitted)))))))))
          (when (plusp (hash-table-count checks))
            (setq *wasm-checked-integer-copies* checks
                  *wasm-checked-integer-consumers* admitted)
            (compiler-statistic :proof/declared-integer-guard :admitted (hash-table-count checks))
            (maphash (lambda (owner plans)
                       (declare (ignore owner))
                       (dolist (plan plans)
                         (destructuring-bind (instruction kind proof) plan
                           (setf (gethash instruction baseline-kinds) kind)
                           (when proof (setf (gethash instruction baseline-arithmetic) proof)))))
                     selected)))))))

(defun native-exact-shift-count (type)
  (multiple-value-bind (low high known) (hir-integer-bounds type)
    ;; These bounds select the runtime's bounded scalar route. A larger
    ;; positive count aliases a different count in a Wasm shift instruction.
    (when (and known (= low high) (<= -9223372036854775808 low 63))
      (max -63 low))))

(defun native-plan-proven-integers (unit candidates &optional list-accesses sealed-entries certificates integer-operands predicates)
  "Share one executable-fact query between integer and list-access plans."
  (let* ((cell-roots (native-cell-storage-roots unit))
         (arithmetic nil) (comparisons nil) (roots cell-roots))
    (dolist (entry (nreverse candidates))
      (let* ((instruction (car entry)) (name (cdr entry))
             (operands (cddr (hir-instruction-inputs instruction)))
             (types (and *wasm-inferred-types*
                         (mapcar (lambda (operand) (gethash operand *wasm-inferred-types* t)) operands))))
        ;; Mixed facts only reject candidates. Reject unknown operand widths
        ;; before deriving a result, so untyped calls need no interval work.
        (cond ((null types)
               (native-decision-statistic :decision/checked-integer-arithmetic :missing-mixed-facts))
              ((not (every (lambda (type)
                             (let ((width (native-type-integer-width type)))
                               (and width (<= width 64)))) types))
               (native-decision-statistic :decision/checked-integer-arithmetic :mixed-operand-width))
              ((and (eq name 'ash) (null (native-exact-shift-count (second types))))
               (native-decision-statistic :decision/checked-integer-arithmetic :mixed-shift-count))
              ((let ((width (native-type-integer-width (hir-inline-result-type name types))))
                 (not (and width (<= width 64))))
               (native-decision-statistic :decision/checked-integer-arithmetic :mixed-result-width))
              (t
               (push entry arithmetic)
               (dolist (operand operands) (push operand roots))))))
    (dolist (entry predicates)
      (let ((instruction (car entry)))
        (when (member (gethash instruction *wasm-inline-simple-calls*)
                      '(:less-real :greater-real :not-greater-real :not-less-real))
          (push instruction comparisons))
        (dolist (operand (cddr (hir-instruction-inputs instruction))) (push operand roots))))
    (dolist (entry list-accesses)
      (dolist (operand (cddr (hir-instruction-inputs (car entry)))) (push operand roots)))
    (setq roots (nconc integer-operands roots))
    (when roots
      ;; These maps describe the current owned HIR, independently of inferred
      ;; types and declarations. Only a bounded audit of source-owned sealed
      ;; closures can narrow executable ingress. Facts stay in this emission.
      (let* ((entries (or sealed-entries (hir-unit-functions unit)))
             (analysis (multiple-value-list
                         (infer-hir-types-checked unit roots t entries t
                           *wasm-result-callees* *hir-standard-operations* *wasm-type-guards* certificates
                           *wasm-optimization-barriers*)))
             (proven (first analysis))
             (copies (and *wasm-declared-integer-guards*
                          (not *wasm-closed-worker-functions*)
                          (native-plan-checked-integer-copies (fourth analysis) proven)))
             (ordinary (when copies
                         (mapcar (lambda (instruction)
                                   (cons instruction (gethash instruction *wasm-inline-simple-calls*)))
                           (remove-duplicates (append (mapcar #'car arithmetic) comparisons
                                                      (mapcar #'car predicates)) :test #'eq)))))
        (setq *wasm-proven-cell-types* (and cell-roots proven)
              *wasm-proven-integer-operands* (and integer-operands proven))
        (native-checked-integer-plans proven arithmetic comparisons predicates)
        (when ordinary
          (native-plan-declared-integer-guards
            unit roots entries certificates proven copies arithmetic comparisons predicates ordinary))
        (dolist (entry list-accesses)
          (let* ((instruction (car entry)) (name (cdr entry))
                 (type (gethash (third (hir-instruction-inputs instruction)) proven t)))
            (when (and (hir-standard-property-negative-p name
                         (cddr (hir-instruction-inputs instruction)) :may-signal proven)
                       ;; ENDP's discarded body is removable only when the
                       ;; independent effect/allocation obligations hold too.
                       (or (not (eq name 'endp))
                           (every (lambda (property)
                                    (hir-standard-property-negative-p name
                                      (cddr (hir-instruction-inputs instruction)) property proven))
                             '(:reads :writes :callbacks :allocation))))
              (compiler-statistic :proof/list-access name)
              (setf (gethash instruction *wasm-inline-simple-calls*)
                (cond ((eq name 'endp) :endp-list)
                      ((eq name 'rplaca) :checked-rplaca-cons)
                      ((eq name 'rplacd) :checked-rplacd-cons)
                      ((hir-type-proves-p type 'cons)
                       (if (member name '(car first)) :car-cons :cdr-cons))
                      (t (if (member name '(car first)) :car :cdr)))))))))))

(defun native-plan-proven-predicate (instruction name proven)
  (let* ((operands (cddr (hir-instruction-inputs instruction)))
         (types (mapcar (lambda (operand) (gethash operand proven t)) operands))
         (kind (gethash instruction *wasm-inline-simple-calls*)))
    (unless (and (some (lambda (type) (not (eq type t))) types)
                 (eql (standard-function-result-count name (length operands)) 1)
                 (every (lambda (property)
                          (hir-standard-property-negative-p name operands property proven))
                        '(:may-signal :reads :writes :callbacks :allocation)))
      (return-from native-plan-proven-predicate nil))
    (let* ((result (hir-inline-result-type name types))
           (opcode (cond ((eq result 'null) :false)
                         ((member result '((not null) (eql t)) :test #'equal) :true)
                         ((and (eq name 'eql) (eq kind :eql)
                               (some (lambda (type) (hir-type-proves-p type '(not (or number character)))) types))
                          :eq)
                         ((every (lambda (type)
                                   (let ((width (native-type-integer-width type)))
                                     (and width (<= width 64)))) types)
                          (case name (zerop #x50) (minusp #x53) (plusp #x55)
                                     (evenp :evenp) (oddp :oddp)
                                     ((eql =) #x51) (/= #x52)))))
           ;; The dotted plan stores the predicate body and the effects of
           ;; the selected ordinary route. APPLY owns a debugger-aware second
           ;; checkpoint. The standard NUMBERP adapter instead clears values
           ;; directly after its one checkpoint.
           (residual (if (member kind '(:standard-call :checked-number-predicate))
                         (case name
                           (zerop 0)
                           ((evenp oddp complexp floatp rationalp realp) 1)
                           ((plusp minusp arrayp bit-vector-p compiled-function-p hash-table-p
                             packagep random-state-p readtablep simple-bit-vector-p simple-string-p) 2)
                           (numberp 3)
                           ((= /=) (if (every #'native-integer-width operands) 0 1)))
                         0)))
      (when (and opcode residual)
        (compiler-statistic :proof/predicate name)
        (setf (gethash instruction *wasm-inline-simple-calls*)
              (if (and (zerop residual) (member opcode '(:eq :true :false))) opcode
                  (cons opcode residual)))))))

(defun emit-native-proven-predicate (inputs opcode &optional end)
  (if (member opcode '(:true :false))
      (wasm-integer (if (eq opcode :true) 1 0))
      (progn
        (if end (emit-native-unboxed-integer (third inputs) end)
            (emit-native-proven-integer-operand (third inputs)))
        (case opcode
          ((:evenp :oddp)
           (wasm-byte #x42) (wasm-s32 1) (wasm-byte #x83)
           (wasm-byte (if (eq opcode :evenp) #x50 #xa7)))
          (otherwise
           (cond ((fourth inputs) (emit-native-proven-integer-operand (fourth inputs)))
                 ((/= opcode #x50) (wasm-byte #x42) (wasm-s32 0)))
           (wasm-byte opcode))))))

(defun emit-native-checked-number-predicate (inputs raw)
  (let ((value (third inputs))
        (name (native-standard-operation (second inputs))))
    ;; The physical test admits an arbitrary reference before any checkpoint.
    ;; Only the miss enters the original checked operation.
    (emit-native-i31-operand value t)
    (wasm-byte #x04) (wasm-type (if raw :i32 :object))
    (case name
      ((minusp plusp) (wasm-call "native-apply-checkpoints"))
      ((oddp evenp) (wasm-call "native-poll")))
    (emit-native-i31-operand value)
    (ecase name
      (zerop (wasm-byte #x45))
      ((minusp plusp) (wasm-integer 0) (wasm-byte (if (eq name 'minusp) #x48 #x4a)))
      ((oddp evenp) (wasm-integer 1) (wasm-byte #x71)
       (when (eq name 'evenp) (wasm-byte #x45))))
    (unless raw (wasm-call "native-boolean"))
    (wasm-byte #x05)
    (if (eq name 'zerop)
        (progn (wasm-get value) (wasm-call "native-vector-value") (wasm-call "native-zero-inline"))
        (progn (wasm-integer (native-canonical-builtin-code name))
               (wasm-get value) (wasm-call "native-standard-call1")))
    (when raw (wasm-byte #xd1) (wasm-byte #x45))
    (wasm-byte #x0b)))

(defun emit-native-endp-miss (value)
  (wasm-integer (native-canonical-builtin-code 'endp))
  (wasm-get value) (wasm-call "native-standard-call1") (wasm-byte #x1a))

(defun emit-native-endp-effects (kind value)
  ;; NIL or an actual cons establishes valid ingress and the LIST domain.
  ;; The slow entry admits the raw reference before polling and signals the
  ;; ordinary list condition for other Lisp values after the checkpoints.
  (when (eq kind :checked-endp)
    (emit-native-tag-test value 7 nil t)
    (wasm-byte #x04) (wasm-byte #x40))
  (wasm-call "native-apply-checkpoints")
  (when (eq kind :checked-endp)
    (wasm-byte #x05)
    (emit-native-endp-miss value)
    (wasm-byte #x0b)))

(defun emit-native-proven-predicate-effects (kind)
  ;; Keep these effects at the original HIR observation even when the
  ;; bounded branch suffix consumes the result without a Lisp boolean.
  (case (cdr kind)
    ((1 3) (wasm-call "native-poll"))
    (2 (wasm-call "native-apply-checkpoints")))
  (when (= (cdr kind) 3)
    (wasm-null) (wasm-call "native-return1") (wasm-byte #x1a)))

(defun native-plan-proven-integer-arithmetic (pending proven)
  "Choose exact scalar arithmetic from executable operand facts."
  ;; Apply the same mixed operand-width classification as the ordinary
  ;; integer call emitter. A caller's function-local width cache is unrelated.
  (let ((*wasm-integer-widths* nil))
    (dolist (entry pending)
      (let* ((instruction (car entry)) (name (cdr entry))
             (operands (cddr (hir-instruction-inputs instruction)))
             (types (mapcar (lambda (operand) (gethash operand proven t)) operands))
             (widths (mapcar #'native-type-integer-width types))
             (shift (and (eq name 'ash) (native-exact-shift-count (second types))))
             ;; A result assertion is never evidence of nonoverflow.
             (width (native-type-integer-width (hir-inline-result-type name types))))
        (cond
          ((not (every (lambda (size) (and size (<= size 64))) widths))
           (native-decision-statistic :decision/checked-integer-arithmetic :executable-operand-width))
          ((and (eq name 'ash) (null shift))
           (native-decision-statistic :decision/checked-integer-arithmetic :executable-shift-count))
          ((not (and width (<= width 64)))
           (native-decision-statistic :decision/checked-integer-arithmetic :executable-result-width))
          ((not (eql (standard-function-result-count name (length operands)) 1))
           (native-decision-statistic :decision/checked-integer-arithmetic :result-count))
          (t
           (let* ((opcode (ecase name ((+ 1+) #x7c) ((- 1-) #x7d) (* #x7e)
                                      (logand #x83) (logior #x84) ((logxor lognot) #x85)
                                      (ash (if (minusp shift) #x87 #x86))))
                  (narrow (and (member name '(+ - 1+ 1-)) (<= width 32)
                               (every (lambda (size) (<= size 32)) widths)))
                  ;; Binary bitwise effects stay at the original call, including dead results.
                  ;; Keep the existing SAFETY 1 add/subtract observation.
                  (poll (case name
                          ((ash logand logior logxor) nil)
                          ((+ - *) (or (and (member name '(+ -))
                                            (= (hir-instruction-safety-level instruction) 1))
                                       (not (every #'native-integer-width operands))))
                          (lognot :apply)
                          (t t))))
             (compiler-statistic (if narrow :proof/integer-arithmetic-i32 :proof/integer-arithmetic-i64) name)
             (setf (gethash instruction *wasm-proven-integer-arithmetic*)
                   (if shift (vector (list (first widths)) width name poll narrow shift)
                       (vector widths width name poll narrow))
                   (gethash instruction *wasm-inline-simple-calls*) opcode))))))))

(defun emit-native-proven-integer-arithmetic (inputs opcode proof end &optional raw)
  (let ((narrow (svref proof 4))
        (shift (and (> (length proof) 5) (svref proof 5))))
    (compiler-statistic (if narrow :optimization/integer-arithmetic-i32
                            :optimization/integer-arithmetic-i64) (svref proof 2))
    ;; Operand and result intervals independently prove the operation exact.
    ;; Keep the narrow operation for i32 proofs and use the existing raw i64
    ;; snapshot ABI for wider proofs. The scheduling point remains in place.
    (case (svref proof 3)
      (:apply (wasm-call "native-apply-checkpoints"))
      ((t) (wasm-call "native-poll")))
    (loop for operand in (cddr inputs) repeat (length (svref proof 0)) do
      (let* ((producer (hir-value-producer operand))
             (literal (and (%hir-instruction-p producer)
                           (eq (hir-instruction-opcode producer) :constant)
                           (first (hir-instruction-attributes producer)))))
        (cond ((integerp literal)
               (if narrow (wasm-integer literal)
                   (progn (wasm-byte #x42) (wasm-s64 literal))))
              (t (emit-native-unboxed-integer operand end)
                 (when narrow (wasm-byte #xa7))))))
    (when shift
      ;; The plan has proved the count and tracked its source independently
      ;; of the operand read above. Signed right shifts saturate at bit 63.
      (wasm-byte #x42) (wasm-s32 (abs shift)))
    (when (= (length inputs) 3)
      (if narrow (wasm-integer 1)
          (progn (wasm-byte #x42) (wasm-s32 (if (= opcode #x85) -1 1)))))
    (wasm-byte (if narrow (if (= opcode #x7c) #x6a #x6b) opcode))
    (when narrow (wasm-byte #xac))
    (unless raw (emit-native-canonical-integer-box (svref proof 1)))
    ;; One proof belongs to one HIR call, even when worker construction
    ;; emits the arithmetic in more than one body.
    (when *native-integer-arithmetic-emissions*
      (setf (gethash proof *native-integer-arithmetic-emissions*)
            (if narrow :applied/i32 :applied/i64)))))

(defun native-plan-proven-integer-comparisons (pending proven)
  ;; Only exact binary ordered comparisons enter
  ;; this path; the ordinary planner already honored NOTINLINE. Declarations
  ;; alone cannot justify either operand's extraction.
  (dolist (instruction pending)
    ;; Executed checks and flow establish logical scalar integers. Declared
    ;; ranges and a producer's historical opcode alone supply no authority.
    (when (and (hir-standard-property-negative-p (hir-inline-primitive instruction)
                  (cddr (hir-instruction-inputs instruction)) :may-signal proven)
                (every (lambda (operand)
                         (multiple-value-bind (low high bounded)
                             (hir-integer-bounds (gethash operand proven t))
                           (and bounded (<= -9223372036854775808 low high 9223372036854775807))))
                  (cddr (hir-instruction-inputs instruction))))
      (let ((kind (case (gethash instruction *wasm-inline-simple-calls*)
                    (:less-real :proven-less-int64) (:greater-real :proven-greater-int64)
                    (:not-greater-real :proven-not-greater-int64)
                    (:not-less-real :proven-not-less-int64))))
        (compiler-statistic :proof/integer-comparison-checked-origin kind)
        (setf (gethash instruction *wasm-inline-simple-calls*) kind)))))

(defun emit-native-proven-integer-operand (operand)
  ;; Read accepted raw SSA snapshots directly. Other operands retain the full
  ;; scalar extractor: a range alone never licenses an i31 representation cast.
  ;; Producers have already run in source order, including all their checks.
  (let ((record (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* operand))))
    (if (and record (eq (svref record 4) :checked-copy))
        (progn
          (when *native-decision-statistics*
            (native-observe-raw-integer-operand :applied/checked-copy))
          (wasm-local (svref record 0)))
        (multiple-value-bind (literal known) (hir-primary-constant operand)
          (if (and known (integerp literal) (<= -9223372036854775808 literal 9223372036854775807))
              (progn (wasm-byte #x42) (wasm-s64 literal))
              (emit-native-unboxed-integer operand nil))))))

(defun emit-native-proven-integer-comparison (inputs kind &optional raw)
  (dolist (operand (cddr inputs)) (emit-native-proven-integer-operand operand))
  (wasm-byte (case kind (:proven-less-int64 #x53) (:proven-greater-int64 #x55)
                       (:proven-not-greater-int64 #x57) (:proven-not-less-int64 #x59)))
  (unless raw (wasm-call "native-boolean")))

(defun native-plan-character-code-fusion (unit)
  "Eliminate an unobserved canonical CHAR object without moving its checked read."
  (declare (type hir-unit unit))
  (dolist (function (hir-unit-functions unit))
    ;; Debugger-visible lexical values keep their source representation.
    (when (and (< (hir-function-debug-level function) 2)
               (some (lambda (block)
                       (some (lambda (instruction)
                               (eq (gethash instruction *wasm-inline-simple-calls*) :character-code))
                             (hir-block-instructions block)))
                     (hir-function-blocks function)))
      (let ((uses (native-value-table function 0)) (owners (make-hash-table :test 'eq)))
        (dolist (block (hir-function-blocks function))
          (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
            (setf (gethash instruction owners) block)
            (dolist (input (hir-instruction-inputs instruction))
              (incf (native-value-slot uses input)))))
        (dolist (block (hir-function-blocks function))
          (dolist (consumer (hir-block-instructions block))
            (when (eq (gethash consumer *wasm-inline-simple-calls*) :character-code)
              (let ((value (third (hir-instruction-inputs consumer))))
                ;; Use counts cover every instruction, terminator and capture.
                ;; Restrict aliases to one basic block and bound planner work.
                (loop repeat 32 do
                  (unless (= (native-value-slot uses value) 1) (return))
                  (let ((producer (hir-value-producer value)))
                    (unless (and (%hir-instruction-p producer) (eq (gethash producer owners) block))
                      (return))
                    (cond
                      ((and (member (hir-instruction-opcode producer) '(:copy :primary))
                            (= (length (hir-instruction-inputs producer)) 1))
                       (setq value (first (hir-instruction-inputs producer))))
                      ((eq (gethash producer *wasm-inline-simple-calls*) :character-ref)
                       ;; The CHAR read, checks and errors stay at their original
                       ;; instruction. Only its unobserved character allocation
                       ;; disappears; CHAR-CODE later forwards the saved code.
                       (setf (gethash producer *wasm-inline-simple-calls*) :character-code-at
                             (gethash consumer *wasm-inline-simple-calls*) :left)
                       (compiler-statistic :optimization/character-code-fusion)
                       (return))
                      (t (return)))))))))))))

(defun native-keep-shared-references (unit)
  (declare (type hir-unit unit))
  ;; An INLINE call can share its function-valued operand with an ordinary
  ;; call or a value consumer in client-supplied HIR. Keep that lookup alive.
  (dolist (function (hir-unit-functions unit))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (loop for input in (hir-instruction-inputs instruction) for index from 0 do
          (when (and (gethash input *wasm-inline-references*)
                     (not (and (= index 1) (eq (hir-instruction-opcode instruction) :call)
                               (or (gethash instruction *wasm-inline-vector-calls*)
                                   (gethash instruction *wasm-inline-simple-calls*)))))
            (remhash input *wasm-inline-references*)))))))

(defun native-plan-inline-vectors (unit)
  (declare (type hir-unit unit))
    (dolist (function (hir-unit-functions unit))
      (dolist (block (hir-function-blocks function))
        (dolist (instruction (hir-block-instructions block))
          (when (and (eq (hir-instruction-opcode instruction) :call)
                     (zerop (hir-instruction-safety-level instruction)))
            (let* ((inputs (hir-instruction-inputs instruction)) (reference (second inputs))
                   (name (native-scalar-call-name inputs))
                   (setter (and (consp name) (eq (car name) 'setf) (= (length name) 2)))
                   (operator (if setter (second name) name))
                   (operands (if setter (cdddr inputs) (cddr inputs))))
              (when (and (zerop (hir-instruction-safety-level instruction))
                         (= (length inputs) (if setter 5 4))
                         (member operator '(svref aref row-major-aref))
                         (native-simple-vector-value-p (first operands))
                         (native-integer-width (second operands)))
                    (compiler-statistic :planning/inline-vector operator)
                    (setf (gethash instruction *wasm-inline-vector-calls*) t
                          (gethash reference *wasm-inline-references*) t)))))))
    *wasm-inline-vector-calls*)

(defun emit-native-inline-vector (inputs)
  (declare (type list inputs))
  (compiler-statistic :optimization/inline-vector (if (= (length inputs) 5) :write :read))
  (let* ((setter (= (length inputs) 5))
         (operands (if setter (cdddr inputs) (cddr inputs))))
    (emit-native-vector-access (first operands) (second operands) (and setter (third inputs)))))

(defun native-tail-forward-p (block &optional from forward regions fuel)
  (declare (type simple-vector block))
  ;; Follow value-preserving, effect-free joins to a full multiple-value return.
  (let ((seen nil))
    (loop for depth from 0 do
      (when (or (and fuel (or (>= depth 32) (minusp (decf (car fuel))))) (hir-block-instructions block)
                (member block seen :test #'eq)
                ;; A structured header can run hoisted work and poll. The
                ;; dispatcher polls every decreasing edge, even lexical exits.
                (and from (if regions (svref regions (hir-block-id block))
                              (and (not forward) (<= (hir-block-id block) (hir-block-id from))))))
        (return nil))
      (push block seen)
      (let* ((parameter (first (hir-block-parameters block)))
             (terminator (hir-block-terminator block)))
        (unless (and parameter (eq parameter
                   (if (eq (hir-instruction-opcode terminator) :block-return)
                       (third (hir-instruction-inputs terminator))
                       (first (hir-instruction-inputs terminator))))) (return nil))
        (case (hir-instruction-opcode terminator)
          (:return (return t))
          ((:jump :block-return)
           (unless (hir-instruction-attributes terminator) (return nil))
           (when from (setq from block))
           (setq block (first (hir-instruction-attributes terminator))))
          (otherwise (return nil)))))))

(defun native-environment-root (environment function fuel)
  (declare (type simple-vector function))
  ;; Only the incoming environment and dedicated context-producing locals
  ;; can name a stable context. Uncaptured BLOCKs alias their input.
  ;; Tail planning also visits unreachable blocks where dominance does
  ;; not preclude cycles. The value count covers any acyclic chain.
  (loop repeat fuel do
    (unless environment (return nil))
    (when (eq environment (hir-function-environment function)) (return environment))
    (let ((producer (hir-value-producer environment)))
      (unless (%hir-instruction-p producer) (return nil))
      (case (hir-instruction-opcode producer)
        (:dynamic-bind (return environment))
        (:block-environment
         (when (hir-target-captured-p (first (hir-instruction-attributes producer)))
           (return environment)))
        (otherwise (return nil)))
      (let ((token (hir-value-producer (first (hir-instruction-inputs producer)))))
        (unless (and (%hir-instruction-p token) (eq (hir-instruction-opcode token) :block-enter)
                     (eq (first (hir-instruction-attributes token))
                         (first (hir-instruction-attributes producer))))
          (return nil))
        (setq environment (first (hir-instruction-inputs token)))))))

(defun native-tail-environment-p (environment function fuel)
  (declare (type simple-vector environment function))
  (eq (native-environment-root environment function fuel) (hir-function-environment function)))

(defun native-block-environments (function blocks targets forward)
  ;; Every emitted block starts with its required roots, either by a checked
  ;; restore or because every incoming edge already provides them. This is
  ;; a local invariant even for loops. Include the implicit entry and all
  ;; exceptional edges, independently of the ordinary predecessor lists.
  (let* ((count (hir-function-block-count function))
         (restore (make-array count :initial-element nil))
         (exit (make-array count :initial-element nil))
         (entry (hir-function-entry function))
         (initial (hir-function-environment function)))
    (unless (or forward (eq initial (hir-block-environment entry)))
      (setf (svref restore (hir-block-id entry)) t))
    (dolist (target targets)
      (setf (svref restore (hir-block-id (hir-target-block target))) t))
    (dolist (block blocks)
      (let ((active (if (and forward (eq block entry)) initial
                        (native-environment-root (hir-block-environment block) function 32))))
        ;; Normal Lisp calls and polls return in the caller's dynamic
        ;; extent. Binding cells can change and the cache can be invalidated.
        ;; A captured token changes the target stack, and reconstructing its
        ;; context can overwrite a pinned local on a loop iteration.
        (dolist (op (hir-block-instructions block))
          (case (hir-instruction-opcode op)
            (:dynamic-bind (setq active (hir-instruction-output op)))
            (:environment-restore
             (setq active (native-environment-root (first (hir-instruction-inputs op)) function 32)))
            ((:block-enter :block-environment)
             (when (hir-target-captured-p (first (hir-instruction-attributes op))) (setq active nil)))
            ((:control-call :restart-signal) (setq active nil))))
        (setf (svref exit (hir-block-id block)) active)
        (dolist (next (hir-instruction-attributes (hir-block-terminator block)))
          (unless (and active (eq active (native-environment-root (hir-block-environment next) function 32)))
            (setf (svref restore (hir-block-id next)) t)))))
    (cons restore exit)))

(defun emit-native-exit-restore (block environment)
  (when *wasm-dynamic-bindings*
    (let ((active (svref (cdr *wasm-dynamic-bindings*) (hir-block-id block))))
      (unless (and active (eq active (native-environment-root environment *wasm-current-function* 32)))
        (emit-native-restore environment)))))

(defun native-tail-calls (function)
  (declare (type simple-vector function))
  (let ((calls nil))
    (when (< (hir-function-debug-level function) 2)
      (dolist (block (hir-function-blocks function))
        (let* ((instruction (car (last (hir-block-instructions block))))
               (terminator (hir-block-terminator block))
               (output (and instruction (hir-instruction-output instruction))))
          (when (and instruction (not (gethash instruction *wasm-inline-vector-calls*))
                  (member (hir-instruction-opcode instruction) '(:call :multiple-value-call))
                  (native-tail-environment-p (first (hir-instruction-inputs instruction)) function
                                             (hir-function-value-count function))
                  (or (not (native-value-slot *wasm-single-calls* output))
                      ;; Wide scalar sites previously used ordinary tail
                      ;; dispatch. The fixed primary convention must not
                      ;; take those calls out of tail position.
                      (nthcdr 6 (hir-instruction-inputs instruction))
                      (native-named-single-call-p instruction function))
                  (eq output (if (eq (hir-instruction-opcode terminator) :block-return)
                                 (third (hir-instruction-inputs terminator))
                                 (first (hir-instruction-inputs terminator))))
                  (case (hir-instruction-opcode terminator)
                    (:return t)
                    ((:jump :block-return)
                     (and (hir-instruction-attributes terminator)
                          (native-tail-forward-p (first (hir-instruction-attributes terminator)))))))
            (push instruction calls)))))
    calls))

(defun native-observe-tail-candidates (function blocks)
  (setf (gethash function *native-tail-decisions*) :function)
  (dolist (block blocks)
    (let* ((site (car (last (hir-block-instructions block))))
           (end (hir-block-terminator block))
           (opcode (hir-instruction-opcode end)))
      (when (and site (member (hir-instruction-opcode site) '(:call :multiple-value-call))
                 (member opcode '(:return :jump :block-return))
                 (eq (hir-instruction-output site)
                     (if (eq opcode :block-return) (third (hir-instruction-inputs end))
                         (first (hir-instruction-inputs end)))))
        ;; Initialize each reachable site once per body emission. A retry of
        ;; the checked entry replaces its observations, as does actual lowering.
        (setf (gethash site *native-tail-decisions*)
              (cond ((member site *wasm-tail-calls* :test #'eq) :other-lowering)
                    ((>= (hir-function-debug-level function) 2) :debug-policy)
                    ((gethash site *wasm-inline-vector-calls*) :inline-vector-call)
                    ((not (native-tail-environment-p (first (hir-instruction-inputs site)) function
                                                    (hir-function-value-count function)))
                     :dynamic-environment)
                    ((and (native-value-slot *wasm-single-calls* (hir-instruction-output site))
                          (not (native-named-single-call-p site function))) :single-call-convention)
                    (t :continuation)))))))

(defun native-known-callee (value)
  (declare (type simple-vector value))
  (hir-result-callee value *wasm-result-callees*))

(defun emit-native-tail-builtin (inputs safety instruction)
  ;; These exact standard functions return one value. Preserve the tail-call
  ;; checkpoint, frame setup and value cleanup without a generic second arm.
  (let* ((function (second inputs)) (producer (hir-value-producer function))
           (name (and (%hir-instruction-p producer)
                      (eq (hir-instruction-opcode producer) :function-reference)
                      (first (hir-instruction-attributes producer))))
           (arity (- (length inputs) 2))
           (eligible (eql (standard-function-result-count name arity) 1)))
      (when eligible
        (wasm-get function) (wasm-call "native-tail-enter") (wasm-byte #x1a)
        (unless (or (emit-native-integer-call inputs nil safety) (emit-native-list-call inputs safety))
          (cond ((<= arity 4) (emit-native-fixed-call inputs))
                ((and (not (member instruction (cdr *wasm-forwarded-arguments*) :test #'eq))
                      (emit-native-compact-call inputs arity :primary)))
                (t (wasm-null) (wasm-get function) (emit-native-tail-arguments instruction (cddr inputs))
                   (wasm-call "native-primary-call"))))
        (wasm-call "native-return1") (wasm-byte #x0f)
        t)))

(defun native-forwarded-argument-p (function value index)
  ;; The caller consumes a scalar, not the primary value of a group. Cross
  ;; group edges only between an explicit projection and a VALUES producer.
  (loop with kind = :single repeat 16
        while (and value (eq function (hir-value-owner value)) (eq kind (hir-value-kind value)))
        do (let ((origin (hir-value-producer value)))
             (when (%hir-instruction-p origin)
               (case (hir-instruction-opcode origin)
                 (:argument (return (and (eq kind :single)
                                         (eql index (first (hir-instruction-attributes origin))))))
                 (:primary (setq kind :multiple))
                 (:values (setq kind :single))
                 (:cell-read (unless (eq kind :single) (return nil))))))
           (let ((sources (and *wasm-reference-sources* (gethash value *wasm-reference-sources*))))
             (unless (and sources (null (cdr sources))) (return nil))
             (setq value (first sources)))))

(defun native-forwarded-argument-sites (function)
  (when *wasm-tail-calls*
    (let* ((check (first (hir-block-instructions (hir-function-entry function))))
           (limits (and check (eq :check-arguments (hir-instruction-opcode check))
                        (hir-instruction-attributes check)))
           (count (first limits)) (budget 4096))
      ;; The exact check executes before every admitted site, including
      ;; entries invoked directly from outside this module.
      (when (and count (<= 17 count budget) (eql count (second limits)))
        (loop for site in *wasm-tail-calls*
              for actuals = (cddr (hir-instruction-inputs site))
              while (not (minusp (decf budget (1+ count))))
              when (and (eq :call (hir-instruction-opcode site))
                        (let ((last (nthcdr (1- count) actuals)))
                          (and last (null (cdr last))))
                        (loop for actual in actuals for i from 0
                              always (native-forwarded-argument-p function actual i)))
                collect site)))))

(defun emit-native-tail-arguments (instruction actuals)
  (if (member instruction (cdr *wasm-forwarded-arguments*) :test #'eq)
      (progn
        ;; Ingress returns public Lisp spines/vectors unchanged and produces
        ;; a fresh checked snapshot for a raw packet. Compare only after
        ;; ingress succeeds. On a shared container, use the bound values.
        (dolist (local (list (car *wasm-forwarded-arguments*) 1))
          (wasm-local local) (wasm-gc #x1a) (wasm-gc #x17 #x6d))
        (wasm-byte #xd3)
        (wasm-byte #x04) (wasm-type :object)
        (wasm-arguments actuals)
        (wasm-byte #x05) (wasm-local 1) (wasm-byte #x0b))
      (wasm-arguments actuals)))

(defun emit-native-tail-call (inputs safety instruction)
  (when (emit-native-tail-builtin inputs safety instruction)
    (when *native-tail-decisions*
      (setf (gethash instruction *native-tail-decisions*) :builtin-return))
    (return-from emit-native-tail-call nil))
  (let* ((named (and *wasm-named-call-plan* (gethash (second inputs) *wasm-named-call-plan*)))
         (target (if named *wasm-current-function* (native-known-callee (second inputs)))))
    (when (and target (< (hir-function-debug-level target) 2))
      ;; Lexical function bindings are immutable. Their known entry can be a
      ;; direct RETURN_CALL while retaining the actual closure as its context.
      ;; Debugger evaluation keeps the runtime dispatch path.
      (when *wasm-debug*
        (wasm-get (second inputs)) (wasm-call "native-tail-direct")
        (wasm-byte #x04) (wasm-byte #x40))
      (wasm-get (second inputs))
      ;; A module with no debug descriptor never wraps its lexical closures
      ;; as debug entries. Their context can pass straight through setup.
      (unless *wasm-debug* (wasm-call "native-tail-enter"))
      (let* ((worker (gethash target *wasm-direct-workers*))
             (direct (and worker (= (length (cddr inputs)) (native-fixed-arity target))))
             (entry (if direct (or (gethash target *wasm-boxed-result-workers*) worker) target)))
        ;; Immutable lexical bindings and the verified fixed arity establish
        ;; the worker's calling contract without a list or checked adapter.
        (if direct
            (let ((usage (native-call-usage inputs)))
              (dotimes (i (native-worker-width (native-fixed-arity target)))
                (if (and (< i (length (cddr inputs))) (or (null usage) (logbitp i usage)))
                    (wasm-get (nth (+ i 2) inputs)) (wasm-null))))
            (emit-native-tail-arguments instruction (cddr inputs)))
        (wasm-byte #x12)
        (when *wasm-function-relocations*
          (push (list (length *wasm-bytes*) entry)
                (gethash *wasm-current-function* *wasm-function-relocations*)))
        (wasm-u32 (+ (native-import-count) (gethash entry *native-function-indices*))))
      (when *native-tail-decisions*
        (setf (gethash instruction *native-tail-decisions*)
              (cond (*wasm-debug* :applied/guarded-direct) (named :applied/named-direct) (t :applied/direct))))
      (if *wasm-debug* (wasm-byte #x0b) (return-from emit-native-tail-call nil))))
  (emit-native-tail-dispatch inputs instruction))

(defun emit-native-tail-dispatch (inputs instruction)
  ;; Fixed calls share guarded runtime helpers. The ordinary adapter only
  ;; allocates a packet when the selected target cannot use its fixed worker.
  (let ((count (length (cddr inputs))))
    (when (<= 5 count 16)
      (emit-native-wide-tail-call inputs)
      (when (and *native-tail-decisions*
                 (not (eq (gethash instruction *native-tail-decisions*) :applied/guarded-direct)))
        (setf (gethash instruction *native-tail-decisions*) :applied/guarded-dispatch))
      (return-from emit-native-tail-dispatch nil))
    (if (<= count 4)
        (emit-native-call-operands inputs)
        (progn (wasm-get (second inputs)) (emit-native-tail-arguments instruction (cddr inputs))))
    (let ((start (length *wasm-bytes*)))
      (wasm-call (if (<= count 4) (format nil "native-tail-call~D" count) "native-tail-call"))
      (setf (aref *wasm-bytes* start) #x12))
    (when (and *native-tail-decisions*
               (not (eq (gethash instruction *native-tail-decisions*) :applied/guarded-direct)))
      (setf (gethash instruction *native-tail-decisions*)
            (if (<= count 4) :applied/guarded-dispatch :applied/generic-dispatch)))))

(defun native-fixed-arity (function)
  (dolist (instruction (hir-block-instructions (hir-function-entry function)))
    (when (eq (hir-instruction-opcode instruction) :check-arguments)
      (let ((limits (hir-instruction-attributes instruction)))
        (return-from native-fixed-arity
          (and (= (first limits) (second limits)) (<= 0 (first limits) 16) (first limits)))))))

(defun native-scalar-key-start (function)
  ;; Arbitrary validated HIR can contain several binder observations. One
  ;; checked suffix serves all observations only when their starts agree.
  (let ((start nil))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (hir-block-instructions block))
        (when (member (hir-instruction-opcode instruction)
                      '(:keyword-present :keyword-argument :check-keywords))
          (let ((index (first (hir-instruction-attributes instruction))))
            (when (and start (/= start index)) (return-from native-scalar-key-start :mixed))
            (setq start index)))))
    start))

(defun native-scalar-slot (index)
  (if (< index +native-scalar-width+) (wasm-local (+ *wasm-scalar-locals* 1 index))
      (wasm-null)))

(defun native-scalar-present (index minimum maximum)
  (cond ((< index minimum) (wasm-integer 1))
        ((>= index maximum) (wasm-integer 0))
        (t (wasm-local *wasm-scalar-locals*) (wasm-integer index) (wasm-byte #x4a))))

(defun emit-native-scalar-read (index minimum maximum paired)
  ;; Valid padding need not be NIL. A paired test only establishes
  ;; presence for its corresponding read, never for the test itself.
  (cond ((>= index maximum) (wasm-null))
        ((or paired (< index minimum)) (native-scalar-slot index))
        (t (native-scalar-present index minimum maximum) (wasm-byte #x04) (wasm-type :object)
           (native-scalar-slot index) (wasm-byte #x05) (wasm-null) (wasm-byte #x0b))))

(defun native-scalar-rest-plan (instruction)
  ;; A missing direct cell vetoes the producer and every dependent read.
  (let ((plan (and *wasm-scalar-locals* (not *wasm-dynamic-bindings*)
                   *wasm-dynamic-rests* (gethash instruction *wasm-dynamic-rests*))))
    (and (consp plan) (or (null (cdr plan)) (native-value-slot *wasm-local-cells* (cdr plan)))
         (car plan))))

(defun emit-native-scalar-rest (index minimum maximum)
  ;; A rest binding can escape. Construct the supplied suffix at its
  ;; original observation, independently of any later rest or keyword read.
  (if (>= index maximum) (wasm-null)
      (progn
        (when (>= index minimum)
          (native-scalar-present index minimum maximum) (wasm-byte #x04) (wasm-type :object))
        (native-scalar-slot index) (emit-native-scalar-rest (1+ index) minimum maximum) (wasm-call "native-cons")
        (when (>= index minimum) (wasm-byte #x05) (wasm-null) (wasm-byte #x0b)))))

(defun native-supplied-sites (function blocks)
  ;; VERIFY-HIR reconstructs predecessors from every terminator. Captured
  ;; nonlocal entries and block-entry environment restores require live reads.
  (unless (or *wasm-dynamic-bindings* (>= (hir-function-debug-level function) 2) *wasm-fixed-call-emitter*)
    (let* ((scalar (and *wasm-scalar-entries* (gethash function *wasm-scalar-entries*)))
           (keys (member '&key (hir-function-parameters function)))
           (sites nil) (position-p nil) (fuel 4096))
      (unless (or keys (and scalar (member '&optional (hir-function-parameters function))))
        (return-from native-supplied-sites nil))
      (dolist (block blocks (when sites (cons sites position-p)))
        (when (minusp (decf fuel)) (return-from native-supplied-sites nil))
        (let* ((read (first (hir-block-instructions block))) (incoming (hir-block-predecessors block))
               (probe (and read (case (hir-instruction-opcode read)
                                  (:keyword-argument (and keys :keyword-present))
                                  (:argument (and scalar :argument-present)))))
               (pred (first incoming)) (end (and pred (hir-block-terminator pred))))
          (when (and probe
                     pred (null (rest incoming)) (not (eq block (hir-function-entry function)))
                     (eq (hir-instruction-opcode end) :branch))
            (let* ((targets (hir-instruction-attributes end)) (test (first (hir-instruction-inputs end)))
                   (presence (hir-value-producer test)))
              ;; Both arms must be forward: even a backward false edge can
              ;; insert a servicing poll BEFORE the actual branch. The sole
              ;; incoming edge also rules out loop headers and their hoists.
              (when (and (eq (first targets) block) (not (eq block (second targets)))
                         (< (hir-block-id pred) (hir-block-id block))
                         (< (hir-block-id pred) (hir-block-id (second targets)))
                         (%hir-instruction-p presence)
                         (eq (hir-instruction-opcode presence) probe)
                         (equal (hir-instruction-attributes read) (hir-instruction-attributes presence))
                         (not (nth-value 1 (native-proven-truth test (hir-instruction-safety-level end))))
                         (not (native-active-branch-test end))
                         (loop for tail on (hir-block-instructions pred) do
                           (when (minusp (decf fuel)) (return-from native-supplied-sites nil))
                           when (eq (car tail) presence) return (null (cdr tail))))
                (unless sites (setq sites (make-hash-table :test 'eq)))
                (when (eq probe :keyword-present) (setq position-p t))
                (setf (gethash presence sites) t (gethash read sites) t)))))))))

(defun emit-native-packet-key-read (index name present paired)
  (when (and paired (not present))
    ;; A positive slot belongs to the ingress snapshot. A shared lookup can
    ;; service callbacks, so re-resolve its literal and search at this read.
    (wasm-local *wasm-keyword-position*) (wasm-integer 0) (wasm-byte #x4a)
    (wasm-byte #x04) (wasm-type :object)
    (wasm-local 1) (wasm-local *wasm-keyword-position*) (wasm-call "native-argument")
    (wasm-byte #x05))
  (wasm-local 1) (wasm-integer index) (wasm-literal name)
  (cond ((and paired present)
         (wasm-call "native-keyword-position")
         (wasm-byte #x22) (wasm-u32 *wasm-keyword-position*) (wasm-call "native-boolean"))
        ((and (not paired) (eql index *wasm-keyword-start*))
         (wasm-local *wasm-keyword-layout*) (wasm-integer (if present 1 0))
         (wasm-call "native-keyword-lookup"))
        (t (wasm-call (if present "native-keyword-present" "native-keyword-argument"))))
  (when (and paired (not present)) (wasm-byte #x0b)))

(defun emit-native-binding (instruction)
  (let* ((attributes (hir-instruction-attributes instruction))
         (index (first attributes)) (op (hir-instruction-opcode instruction))
         (paired (and *wasm-supplied-sites* (gethash instruction *wasm-supplied-sites*)))
         ;; A binding observes the current literal bank, even if ordinary
         ;; uses of the same symbol were cached for a loop in the body.
         (*wasm-literal-locals* nil))
    (when *wasm-scalar-locals*
      ;; Ingress validates count and all slots. Only the scalar arm has
      ;; an immutable count in [0,width]. Tighten it after the leading
      ;; executable check, excluding possible nonlocal resumption. Never
      ;; use this bound for live reads of shared packet containers.
      ;; The opcode performs the check even when compact HIR reconstructs
      ;; its effect as :CONTROL.
      (let* ((check (first (hir-block-instructions (hir-function-entry *wasm-current-function*))))
             (limits (and (not *wasm-dynamic-bindings*) check (not (eq instruction check))
                          (eq (hir-instruction-opcode check) :check-arguments)
                          (null (hir-instruction-output check))
                          (hir-instruction-attributes check)))
             (minimum (or (first limits) 0))
             (maximum (if (and limits (not (minusp (second limits))))
                          (min +native-scalar-width+ (second limits)) +native-scalar-width+)))
        (wasm-local *wasm-scalar-locals*) (wasm-integer 0) (wasm-byte #x4e)
        (wasm-byte #x04)
        (if (member op '(:check-arguments :check-keywords)) (wasm-byte #x40) (wasm-type :object))
        (case op
          (:argument (emit-native-scalar-read index minimum maximum paired))
          (:argument-present (native-scalar-present index minimum maximum) (wasm-call "native-boolean"))
          ((:rest-argument :dynamic-rest-argument)
           (case (native-scalar-rest-plan instruction)
             (:presence (native-scalar-present index minimum maximum) (wasm-call "native-boolean"))
             (:elements (wasm-null))
             (otherwise (emit-native-scalar-rest index minimum maximum))))
          ((:keyword-argument :keyword-present)
           (if (and paired (eq op :keyword-argument))
               (native-scalar-slot (1+ index))
               (let* ((name (second attributes)) (bank (not (member name '(nil t)))))
                 (if bank (wasm-literal-operands name) (wasm-literal name))
                 (native-scalar-slot index) (native-scalar-slot (1+ index))
                 (native-scalar-present index minimum maximum) (wasm-integer (if (eq op :keyword-present) 1 0))
                 (wasm-call (if bank "native-scalar-literal-lookup" "native-scalar-key-lookup")))))
          (:check-keywords
           (wasm-literal (second attributes)) (wasm-integer (if (third attributes) 1 0))
           (native-scalar-present index minimum maximum) (native-scalar-slot index) (native-scalar-slot (1+ index))
           (wasm-call "native-scalar-check-key"))
          (:check-arguments
           (let ((upper (and (not (minusp (second attributes))) (< (second attributes) maximum))))
             (when (or upper (> index minimum))
               (wasm-local *wasm-scalar-locals*) (wasm-integer index)
               (if upper
                   (progn (wasm-byte #x6b) (wasm-integer (- (second attributes) index)) (wasm-byte #x4b))
                   (wasm-byte #x49))
               (wasm-byte #x04) (wasm-byte #x40)
               ;; The scalar arm holds a validated count, not a packet.
               (wasm-local *wasm-scalar-locals*) (wasm-integer index)
               (wasm-integer (if (minusp (second attributes)) 2147483647 (second attributes)))
               (wasm-call "native-arity-count")
               (wasm-byte #x0b)))))
        (wasm-byte #x05)))
    (case op
      ((:argument :rest-argument :dynamic-rest-argument :argument-present)
       (wasm-local 1) (wasm-integer (first attributes))
       (wasm-call (case (hir-instruction-opcode instruction)
                    (:argument "native-argument") (:argument-present "native-argument-present")
                    (:dynamic-rest-argument
                     (let ((plan (and *wasm-dynamic-rests* (gethash instruction *wasm-dynamic-rests*))))
                       (if (and plan (integerp (car plan))
                                (or (null (cdr plan)) (native-value-slot *wasm-local-cells* (cdr plan))))
                           "native-prepare-dynamic-rest" "native-rest-argument")))
                    (otherwise "native-rest-argument")))
       )
      ((:keyword-present :keyword-argument)
       (emit-native-packet-key-read index (second attributes) (eq op :keyword-present) paired))
      (:check-keywords
       (wasm-local 1) (wasm-integer (first attributes)) (wasm-literal (second attributes))
       (wasm-integer (if (third attributes) 1 0)) (wasm-call "native-check-keywords"))
      (:check-arguments
       (wasm-local 1) (wasm-integer (first attributes)) (wasm-integer (second attributes))
       (wasm-call "native-check-arguments")))
    (when *wasm-scalar-locals* (wasm-byte #x0b))))

(defun native-unobserved-first-scalar-p (function)
  ;; The scalar ABI overloads slot zero with the packet on the -1 entry.
  ;; Look for each binder that can inspect its VALUE. Presence observes count.
  (let ((fuel 4096))
    (and (not *wasm-forwarded-arguments*)
         (loop for block in (hir-function-blocks function)
               always (and (plusp (decf fuel))
                 (loop for instruction in (hir-block-instructions block)
                       always (and (plusp (decf fuel))
                         (or (not (member (hir-instruction-opcode instruction)
                                     '(:argument :rest-argument :dynamic-rest-argument
                                       :keyword-argument :keyword-present :check-keywords)))
                             (plusp (first (hir-instruction-attributes instruction)))
                             (let ((output (hir-instruction-output instruction)))
                               (and (not (and output (native-value-slot *wasm-live-values* output)))
                                    (native-removable-p instruction)))))))))))

(defun emit-native-scalar-ingress (function)
  (let* ((start (min (or (native-scalar-key-start function) +native-scalar-width+)
                     +native-scalar-width+))
         (limits (hir-instruction-attributes
                   (first (hir-block-instructions (hir-function-entry function)))))
         (counts (if (native-unobserved-first-scalar-p function)
                     (loop for count from (max 1 (first limits)) to +native-scalar-width+
                           when (and (or (minusp (second limits)) (<= count (second limits)))
                                     (or (<= count start) (= count (+ 2 start))))
                             sum (ash 1 count))
                     0)))
    (wasm-local *wasm-scalar-locals*)
    (dotimes (index +native-scalar-width+) (native-scalar-slot index))
    ;; Bit 9 is above every discard count. A nonzero mask already
    ;; retains packet ingress and must keep its loader-recognized mode.
    (wasm-integer (logior start (ash counts 3)
                    (if (and (zerop counts) *wasm-dynamic-rests*
                             (gethash function *wasm-dynamic-rests*)) 512 0)))
    ;; Ingress replaces A first, then B..E and the count. The worker
    ;; rewrite maps packet local 1 and scalar A to the same parameter.
    (wasm-call "native-scalar-ingress") (wasm-byte #x21) (wasm-u32 1)
    (loop for index from 2 to +native-scalar-width+ do
      (wasm-byte #x21) (wasm-u32 (+ *wasm-scalar-locals* index)))
    (wasm-byte #x21) (wasm-u32 *wasm-scalar-locals*)))

(defun native-worker-width (arity)
  (if (<= arity 4) 4 16))

(defun native-proven-shift-result-p (record)
  (let ((proof (and *wasm-proven-integer-arithmetic*
                    (gethash (hir-value-producer (svref record 1)) *wasm-proven-integer-arithmetic*))))
    (and proof (eq (svref proof 2) 'ash))))

(defun native-immediate-integer-result-p (record)
  (or (and (> (length record) 7) (eq (svref record 4) :result)
           (eq (first (svref record 7)) :bit-measure))
      (and (<= (svref record 2) 31) (native-proven-shift-result-p record))
      (member (gethash (hir-value-producer (svref record 1)) *wasm-inline-simple-calls*)
              '(:character-code-at :character-code))))

(defun native-canonical-integer-result-p (record)
  (and (> (length record) 7) (eq (svref record 4) :result)
       (eq (first (svref record 7)) :canonical)))

(defun native-raw-aref-index (instruction inputs kind table &optional immediate)
  ;; Match the boxed-use scan and emitter. The raw call can reconstruct an
  ;; arithmetic or cell snapshot using its i64 box on a miss.
  (when (and table (eq kind :standard-call) (= (length inputs) 4))
    (let ((record (native-value-slot table (fourth inputs))))
      (when (and record (eq (svref record 4) :result)
                 (eq (native-scalar-call-name inputs) 'aref)
                 (not (native-canonical-integer-result-p record))
                 (or immediate (not (native-immediate-integer-result-p record)))
                 (not (native-vector-call-width inputs (hir-instruction-safety-level instruction))))
        record))))

(defun native-scalar-call-name (inputs)
  (let ((reference (hir-value-producer (second inputs))))
    (when (and (%hir-instruction-p reference)
               (eq (hir-instruction-opcode reference) :function-reference))
      (let* ((attributes (hir-instruction-attributes reference))
             (name (first attributes)))
        (unless (eq (hir-reference-policy name (second attributes)) 'notinline)
          name)))))

(defun native-raw-array-store-p (instruction)
  ;; This is a transport change to the existing fixed primary call. Keep
  ;; the captured setter, including when the live binding is a user function.
  (when (and (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
             (eq (hir-instruction-opcode instruction) :call))
    (let ((inputs (hir-instruction-inputs instruction))
          (output (hir-instruction-output instruction)))
      (and (= (length inputs) 5)
           (not (native-value-slot *wasm-live-values* output))
           (native-value-slot *wasm-single-calls* output)
           (not (member instruction *wasm-tail-calls* :test #'eq))
           (not (gethash instruction *wasm-inline-simple-calls*))
           (not (gethash instruction *wasm-inline-vector-calls*))
           (equal (native-scalar-call-name inputs) '(setf aref))))))

(defun native-raw-array-store (instruction table)
  (when (and table (native-raw-array-store-p instruction))
    (let ((record (native-value-slot table (third (hir-instruction-inputs instruction)))))
      (when (and record (eq (svref record 4) :result)
                 (not (native-canonical-integer-result-p record)))
        record))))

(defun emit-native-snapshot-arithmetic (plan)
  (destructuring-bind (opcode poll shift sources) plan
    (case poll
      (:bit (wasm-call "native-bit-checkpoints"))
      (:apply (wasm-call "native-apply-checkpoints"))
      ((t) (wasm-call "native-poll")))
    (loop for source in sources for firstp = t then nil do
      (if (integerp source)
          (progn (wasm-byte #x42) (wasm-s64 source))
          (wasm-local (svref source 0)))
      (unless (or firstp shift) (wasm-byte opcode)))
    (when shift (wasm-byte #x42) (wasm-s32 shift) (wasm-byte opcode))))

(defun emit-native-snapshot-literal-field (plan)
  (destructuring-bind (mask source) plan
    ;; BYTE has already run. The private literal byte-specifier and
    ;; exact integer snapshot discharge both LDB argument checks.
    (wasm-call "native-apply-checkpoints")
    (emit-native-snapshot-arithmetic (list #x83 nil nil (list source mask)))))

(defun emit-native-snapshot-mask (inputs plan)
  (let ((snapshot (first plan)) (mask (second plan)))
    (when snapshot
      (wasm-local (svref snapshot 6))
      (wasm-byte #x04) (wasm-type :i64)
      (wasm-call "native-bit-checkpoints")
      (wasm-local (svref snapshot 0))
      (wasm-byte #x42) (wasm-s64 mask) (wasm-byte #x83)
      (wasm-byte #x05))
    ;; The boxed arm includes NIL and arbitrary precision integers. The
    ;; ordinary operation checks the original operands in their original order.
    (dolist (input (cddr inputs)) (wasm-get input))
    (wasm-call "native-logand-general-inline")
    (wasm-call "native-unbox-int64")
    (when snapshot (wasm-byte #x0b))))

(defun emit-native-snapshot-bit-measure (inputs raw plan)
  (destructuring-bind (name sign source) plan
    (compiler-statistic :optimization/raw-integer-bit-measure name)
    (if (eq name 'logcount)
        ;; Fixed CALL1 and APPLY0 each poll, then APPLY clears the values.
        (wasm-call "native-apply-checkpoints")
        (progn (wasm-byte #x42) (wasm-s32 64)))
    (cond ((vectorp source) (wasm-local (svref source 0)))
          ((integerp source) (wasm-byte #x42) (wasm-s64 source))
          (t (emit-native-unboxed-integer (third inputs) nil)))
    (case sign
      (:negative (wasm-byte #x42) (wasm-s32 -1) (wasm-byte #x85))
      (:mixed
       ;; XOR with the sign mask complements exactly the negative inputs.
       ;; The result slot can hold the operand until its last use.
       (unless (vectorp source) (wasm-byte #x22) (wasm-u32 (svref raw 0)))
       (wasm-local (svref (if (vectorp source) source raw) 0))
       (wasm-byte #x42) (wasm-s32 63) (wasm-byte #x87) (wasm-byte #x85)))
    (if (eq name 'logcount)
        (wasm-byte #x7b)
        (progn (wasm-byte #x79) (wasm-byte #x7d)))))

(defvar *wasm-float-pairs* nil)

(defun native-scalar-arguments-p (arguments groups limit)
  ;; Kernel workers use incremental packets. For MULTIPLE-VALUE-CALL,
  ;; scalar storage alone also admits a primary NIL from zero values.
  (and (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
       (null (nthcdr limit arguments))
       (or (not groups) (null arguments)
           (and *wasm-result-arities*
                (every (lambda (group)
                         (and (native-value-slot *wasm-scalar-groups* group)
                              (eql (native-result-arity group *wasm-result-arities*) 1)))
                       arguments)))))

(defun emit-native-ieee-call (instruction inputs output &optional standard spread)
  ;; A standard-call plan has dropped the designator and expects a scalar.
  ;; Otherwise preserve the ordinary value group, primary or tail ABI.
  (let* ((tail (and (null standard) (member instruction *wasm-tail-calls* :test #'eq)))
         (arguments (cddr inputs))
         (groups (eq (hir-instruction-opcode instruction) :multiple-value-call))
         (exact (and (null standard) (native-scalar-arguments-p arguments groups 4))))
    (unless spread (if standard (wasm-null) (wasm-get (second inputs))))
    ;; Only the runtime can select the live descriptor and its usage mask.
    (cond (exact (dolist (argument arguments) (wasm-get argument)))
          (groups
           (dolist (group arguments)
             (wasm-get group)
             (when (native-value-slot *wasm-scalar-groups* group) (wasm-null) (wasm-call "native-cons")))
           (wasm-null) (dotimes (i (length arguments)) (wasm-call "native-cons")))
          (tail (emit-native-tail-arguments instruction arguments))
          (t (wasm-arguments arguments)))
    (when (and exact (not spread) (not tail) *wasm-captured-result-locals*
               (native-value-slot *wasm-captured-result-locals* output))
      (dotimes (index (- 4 (length arguments))) (wasm-null))
      (wasm-integer (length arguments))
      (wasm-call "native-ieee-captured")
      (wasm-set output)
      (return-from emit-native-ieee-call nil))
    (unless exact (wasm-integer (if standard (native-canonical-builtin-code standard) 0)))
    (when spread (dotimes (index (- 4 (length arguments))) (wasm-null)))
    (wasm-integer (+ (cond (spread (* 4 (length arguments))) ((and groups (not exact)) 4) (t 0))
                     (cond (tail 2)
                           ((or standard (native-value-slot *wasm-scalar-groups* output)
                                (not (native-value-slot *wasm-live-values* output))) 1)
                           (t 0))))
    (let ((start (length *wasm-bytes*)))
      (wasm-call (cond (spread "native-ieee-apply")
                       (exact (nth (length arguments) '("native-ieee0" "native-ieee1" "native-ieee2"
                                                       "native-ieee3" "native-ieee4")))
                       (t "native-ieee-call")))
      (cond (tail
             (setf (aref *wasm-bytes* start) #x12)
             (when *native-tail-decisions*
               (setf (gethash instruction *native-tail-decisions*) :applied/generic-dispatch)))
            ((null standard) (wasm-set output))))))

(defun native-flow-opcode (instruction op)
  ;; Bit 2 selects the lexical IEEE mode, including on a speculative miss.
  (+ op (if (and (< op 3) (< (hir-instruction-safety-level instruction) 3)) 4 0)))

(defun emit-native-scalar-pair (instruction inputs output record)
  (let* ((producer (eq output (svref record 1))) (kind (svref record 2)))
           (wasm-integer (native-flow-opcode instruction (native-float-call-op instruction)))
           (wasm-integer kind)
           (if producer
               (progn (wasm-integer 0) (wasm-byte #x42) (wasm-s64 0))
               (progn (wasm-integer 2) (wasm-local (svref record 6)) (wasm-byte #x6b)
                      (wasm-local (svref record 0))))
           (wasm-get (third inputs))
           (if (fourth inputs) (wasm-get (fourth inputs)) (wasm-null))
           (wasm-call "native-float-pair")
    (wasm-set output)
    (cond (producer (wasm-byte #x21) (wasm-u32 (svref record 6))
                    (wasm-byte #x21) (wasm-u32 (svref record 0)))
          (t (wasm-byte #x1a) (wasm-byte #x1a)))))

(defun emit-native-aref-snapshot (instruction inputs &optional precision low-word)
  (wasm-get (third inputs))
  (let ((index (native-raw-aref-index instruction inputs :standard-call *wasm-unboxed-values*)))
    (cond (precision
           (if index (wasm-null) (wasm-get (fourth inputs)))
           (if index (wasm-local (svref index 0)) (progn (wasm-byte #x42) (wasm-s32 0)))
           (wasm-integer (if index 1 0))
           (wasm-integer precision)
           (wasm-call "native-aref-float-snapshot"))
          (low-word
           (cond (index (wasm-local (svref index 0)) (wasm-call "native-aref-low-word64"))
                 (t (wasm-get (fourth inputs))
                    (wasm-call "native-aref-low-word"))))

          (index (wasm-local (svref index 0)) (wasm-call "native-aref-snapshot64"))
          (t (wasm-get (fourth inputs)) (wasm-call "native-aref-snapshot")))))

(defun emit-native-scalar-snapshot (instruction inputs output raw)
  (cond

    ((and raw (eq (svref raw 4) :array-snapshot))
     (emit-native-aref-snapshot instruction inputs nil (and (> (length raw) 7) (svref raw 7)))
     (wasm-set output)
     (wasm-byte #x21) (wasm-u32 (svref raw 6))
     (wasm-byte #x21) (wasm-u32 (svref raw 0))
     t)
    ((and raw (eq output (svref raw 1)) (> (length raw) 7) )
     (let ((plan (svref raw 7)))
       (case (first plan)
         (:mask (emit-native-snapshot-mask inputs (cdr plan)))
         (:bit-measure (emit-native-snapshot-bit-measure inputs raw (cdr plan)))
         (:literal-field (emit-native-snapshot-literal-field (cdr plan)))
         (otherwise (emit-native-snapshot-arithmetic plan))))
     (emit-native-raw-result-store raw output)
     t)
    (t
     (let ((value (native-raw-array-store instruction *wasm-unboxed-values*)))
       (when value

         (wasm-get (second inputs))
         (wasm-local (svref value 0))
         (wasm-get (fourth inputs)) (wasm-get (fifth inputs))
         (wasm-call "native-set-aref-int64")

         t)))))

(defun emit-native-character-code-at (inputs unboxed)
  ;; STRING is already on the stack. Only reuse an already computed scalar or
  ;; a literal index; a merely declared argument still uses the checked object
  ;; path before any unboxing. Both result ABIs share those checked reads.
  (declare (type list inputs))
  (let* ((index (fourth inputs))
         (cached (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* index)))
         (producer (hir-value-producer index))
         (literal (and (%hir-instruction-p producer)
                       (eq (hir-instruction-opcode producer) :constant)
                       (first (hir-instruction-attributes producer))))
         (raw (or (and cached (or (eq (svref cached 4) :result) (svref cached 3)))
                  (and (integerp literal) (<= -9223372036854775808 literal 9223372036854775807)))))
    (if raw
        (progn (emit-native-unboxed-integer index nil)
               (wasm-call (if unboxed "native-character-code-at64-unboxed-inline"
                              "native-character-code-at64-inline")))
        (progn (wasm-get index)
               (wasm-call (if unboxed "native-character-code-at-unboxed-inline"
                              "native-character-code-at-inline"))))))

(defun emit-native-raw-result-store (raw output)
  (declare (type simple-vector raw output))
  (if (> (svref raw 5) 1)
      (progn (wasm-byte #x22) (wasm-u32 (svref raw 0))
        (compiler-statistic :optimization/unboxed-result-box)
        (emit-native-raw-result-box raw) (wasm-set output))
      (progn (wasm-byte #x21) (wasm-u32 (svref raw 0)))))

(defun emit-native-canonical-integer-box (width)
  (if (<= width 31)
      (progn (wasm-byte #xa7) (wasm-gc #x1c) (wasm-gc #x1b))
      ;; The shared scalar transport's status 1 materializes a canonical
      ;; integer, including an immediate when the particular value fits.
      (progn (wasm-integer 1) (wasm-null) (wasm-call "native-integer-flow-box"))))

(defun emit-native-raw-result-box (raw)
  ;; The raw local holds the integer bits themselves. Its signed result
  ;; width can justify constructing an immediate, even when the operation
  ;; originally read boxed operands. Wide results use a checked conversion.
  (declare (type simple-vector raw))
  (emit-native-canonical-integer-box (svref raw 2)))

(defun emit-native-unused-context (value)
  ;; Globals use active state. Entry and uncaptured aliases need no load.
  ;; Preserve any other materialization in WASM-GET.
  (declare (type simple-vector value))
  (let* ((source (or (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value)) value))
         (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* source))))
    (when (or (and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* value))
              (and raw (eq (svref raw 4) :result))
              (and *wasm-inline-constants* (native-value-slot *wasm-inline-constants* source)))
      (wasm-get value) (wasm-byte #x1a))))

(defun native-aref-layout-hint (value)
  ;; A hint chooses the checked fast arm. Follow only bounded SSA copies;
  ;; the prefix establishes the actual storage layout independently.
  (flet ((hint (type)
           (let ((name (if (consp type) (first type) type)))
             (cond ((eq name 'simple-vector) :boxed)
                   ((member name '(bit-vector simple-bit-vector)) 0)
                   ((and (consp type) (consp (cdr type)) (member name '(array simple-array vector)))
                    (if (eq (second type) t) :boxed
                        (multiple-value-bind (low high known) (hir-integer-bounds (second type))
                          (when (and known (<= -1073741824 low high 1073741823))
                            (let ((bits (if (minusp low) (1+ (max (integer-length low) (integer-length high)))
                                            (integer-length high))))
                              (integer-length (max 0 (1- bits))))))))))))
    (loop repeat 8 do
      (let ((hint (or (hint (hir-value-type value))
                      (and *wasm-inferred-types* (hint (gethash value *wasm-inferred-types*))))))
        (when hint (return hint)))
      (let ((producer (hir-value-producer value)))
        (unless (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :copy))
          (return))
        (setq value (first (hir-instruction-inputs producer)))))))

(defun native-merge-aref-hints (left right)
  (cond ((or (null left) (eql left right)) right)
        ((or (eq left :generic) (eq right :generic) (eq left :boxed) (eq right :boxed)) :generic)
        (t :packed)))

(defun emit-native-checked-aref-call (value raw)
  (when *wasm-loop-aref-hints*
    (let ((old (gethash *wasm-current-function* *wasm-loop-aref-hints*)))
      (unless (eq old :generic)
        (setf (gethash *wasm-current-function* *wasm-loop-aref-hints*)
              (native-merge-aref-hints old (or (native-aref-layout-hint value) :generic))))))
  (wasm-call (if raw "native-aref-i31-index" "native-aref-checked")))

(defun emit-native-vector-snapshot-operation (record instruction inputs)
  (unless (svref record 7) (emit-native-vector-snapshot-mode record :object))
  (cond ((eq instruction (svref record 3))
         (compiler-statistic :optimization/vector-snapshot :step)
         ;; All admitted standard step calls poll on immediate operands.
         (wasm-call "native-poll")
         (wasm-local (svref record 6)) (wasm-integer (if (svref record 9) -1 1)) (wasm-byte #x6a)
         (when (svref record 8)
           ;; The strict continuing edge bounds the step. Keep the
           ;; old index instead when a later AREF still observes it.
           (wasm-byte #x22) (wasm-u32 (svref record 6)))
         (if (eq (svref record 7) :i32)
             (progn
               (wasm-integer 1073741823) (wasm-byte #x4d)
               (wasm-byte #x04) (wasm-type :object)
               (wasm-local (svref record 6)) (wasm-gc #x1c) (wasm-gc #x1b)
               (wasm-byte #x05)
               (wasm-local (svref record 6)) (wasm-byte #xac)
               (emit-native-canonical-integer-box 32) (wasm-byte #x0b))
             (progn (wasm-gc #x1c) (wasm-gc #x1b))))
        (t
         (compiler-statistic :optimization/vector-snapshot :aref)
         ;; Array and original index have executed. Only the proven
         ;; current snapshot changes transport. The worker resolves and
         ;; checks the array at the existing operation entry.
         (wasm-get (third inputs)) (wasm-local (svref record 6))
         (emit-native-checked-aref-call (third inputs) t)))
  (unless (svref record 7) (wasm-byte #x05))
  (svref record 7))

(defun native-record-checked-integer-use (instruction)
  (when *wasm-checked-integer-consumers*
    (dolist (value (gethash instruction *wasm-checked-integer-consumers*))
      (setf (gethash value *wasm-checked-integer-activity*)
            (logior 2 (gethash value *wasm-checked-integer-activity* 0))))))

(defun emit-native-location (instruction)
  ;; A marker is an ordinary effectful call. The actual surviving call and
  ;; its immediate in the final body are the listing's instruction boundary.
  ;; Block entry has unknown state, and zero explicitly leaves a marked span.
  (let ((number (location-number *wasm-location-builder* instruction *wasm-current-function*)))
    (unless (eql number *wasm-active-location*)
      (when (and *wasm-named-single-result* (eq *wasm-current-function* (car *wasm-named-recursion*)))
        (push (cons instruction number) *wasm-resume-sites*))
      (wasm-local 0)
      (wasm-integer number)
      (wasm-call "native-site")
      (when *wasm-range-sites*
        (setf (cdr *wasm-range-sites*) (max (cdr *wasm-range-sites*) number)))
      (setq *wasm-active-location* number))))

(defun native-location-local-p (value)
  ;; WASM-GET normally reads an ordinary local. Materializing a packet,
  ;; unboxing a checked copy or loading an inline literal can instead
  ;; reach a helper. Keep the site for all such paths.
  (not (or (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))
           (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* value))
           (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))
           (and *wasm-captured-result-locals* (native-value-slot *wasm-captured-result-locals* value))
           (and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* value))
           (and *wasm-inline-constants* (native-value-slot *wasm-inline-constants* value)))))

(defun emit-native-instruction (instruction &optional end)
  (declare (type simple-vector instruction) (type (or null simple-vector) end))
  ;; Suppress only exact calls consumed by the active branch plan. In
  ;; particular, checked comparisons remain globally nonremovable.
  (when (and (eq (hir-instruction-opcode instruction) :call) *wasm-inline-simple-calls*
             (native-inline-binary-bit-p instruction (gethash instruction *wasm-inline-simple-calls*)))
    (when *wasm-location-builder* (emit-native-location instruction))
    (wasm-call "native-bit-checkpoints"))
  (let ((test (native-active-branch-test end instruction)))
    (when test
      (when (eq instruction (second test))
        (when *wasm-location-builder* (emit-native-location instruction))
        (let ((kind (third test)))
          (cond ((consp kind) (emit-native-proven-predicate-effects kind))
                ((member kind '(:checked-endp :endp-list))
                 (emit-native-endp-effects kind (third (hir-instruction-inputs instruction)))))))
      (return-from emit-native-instruction nil)))
  (let ((inputs (hir-instruction-inputs instruction)) (attributes (hir-instruction-attributes instruction))
        (output (hir-instruction-output instruction)) (live nil))
    ;; This executable assertion belongs exactly here, even if later value
    ;; forwarding or dead-result elimination no longer needs its reference.
    (when (and *wasm-checked-integer-copies* (gethash output *wasm-checked-integer-copies*))
      (when *wasm-location-builder* (emit-native-location instruction))
      (setf (gethash output *wasm-checked-integer-activity*)
            (logior 1 (gethash output *wasm-checked-integer-activity* 0)))
      (wasm-get (first inputs))
      (when (and (eq (hir-instruction-opcode instruction) :cell-read)
                 (not (native-value-slot *wasm-local-cells* (first inputs))))
        (wasm-call "native-cell-read"))
      (wasm-call "native-check-int64") (wasm-set output)
      (let ((record (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* output))))
        (when (and record (eq (svref record 4) :checked-copy))
          ;; The check returned this same object after admitting i31 or
          ;; the immutable wide integer layout. Keep its ordinary box.
          (wasm-get output) (wasm-call "native-unbox-int64")
          (wasm-byte #x21) (wasm-u32 (svref record 0))))
      (return-from emit-native-instruction nil))
    (when (native-value-slot *wasm-inline-constants* output)
      (return-from emit-native-instruction nil))
    (let ((raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* output))))
      (when (and raw (eq (svref raw 4) :result) (<= (svref raw 5) 1)
                 (not (and *wasm-checked-integer-copies*
                           (gethash output *wasm-checked-integer-copies*)))
                 (not (eq output (svref raw 1)))
                 (or (member (hir-instruction-opcode instruction) '(:copy :primary))
                     (and (eq (hir-instruction-opcode instruction) :call)
                          (eq (gethash instruction *wasm-inline-simple-calls*) :left))))
        ;; These values name the same scalar observation. Integer uses can
        ;; materialize it, and the raw-only character path admits CHAR-CODE.
        (return-from emit-native-instruction nil)))
    ;; Demand is fixed for this emission. Keep independent checks and
    ;; consumed branch effects above, even when the result is dead.
    (setq live (and output (native-value-slot *wasm-live-values* output)))
    (when (and (not live) (native-removable-p instruction))
      (return-from emit-native-instruction nil))
    (let ((reused (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output))))
      (when reused
        (compiler-statistic :optimization/value-forward
          (or (gethash instruction *wasm-inline-simple-calls*) (hir-instruction-opcode instruction)))
        (return-from emit-native-instruction nil)))
    (when (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output))
      (return-from emit-native-instruction nil))
    (when (and (member (hir-instruction-opcode instruction) '(:block-enter :block-environment))
               (not (hir-target-captured-p (first attributes))))
      ;; Uncaptured blocks introduce no runtime scope or value copy.
      (return-from emit-native-instruction nil))
    (when *wasm-location-builder*
      (let ((op (hir-instruction-opcode instruction)))
        ;; Checked copies already emitted their own marker. A lexical cell
        ;; represented by plain locals needs no site between observations.
        (unless (or (member op '(:constant :copy :primary :truth :values :value-ref))
                    (and (member op '(:cell-new :cell-read :cell-write))
                         (< (hir-function-debug-level *wasm-current-function*) 2)
                         (native-value-slot *wasm-local-cells* (if (eq op :cell-new) output (first inputs)))
                         (native-location-local-p output)
                         (every #'native-location-local-p inputs)))
          (emit-native-location instruction))))
    (when (emit-native-tiered-instruction instruction) (return-from emit-native-instruction nil))
    (case (hir-instruction-opcode instruction)
      (:constant (wasm-literal (first attributes)))
      (:copy
       (let ((locals (and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* output))))
         (if locals (emit-native-results (first inputs) (length locals)) (wasm-get (first inputs)))))
      ((:argument :rest-argument :dynamic-rest-argument :argument-present
        :keyword-argument :keyword-present :check-keywords :check-arguments)
       (emit-native-binding instruction))
      (:poll (wasm-call "native-poll"))
      (:walk
       ;; Only a private source unit can contain a walk. OPEN validates a
       ;; list, suffix list, sequence or table (0..3), in operand order.
       (wasm-get (first inputs))
       (ecase (first attributes)
         ((0 1 2 3)
          (wasm-integer (first attributes))
          (if (second inputs) (wasm-get (second inputs)) (wasm-null))
          (wasm-call "native-walk-open"))
         (:next (wasm-call "native-walk-next"))
         (:compact (wasm-call "native-walk-compact"))
         ((:first :second)
          (wasm-integer (if (eq (first attributes) :first) 0 1))
          (wasm-call "native-walk-item"))
         (:push (wasm-get (second inputs)) (wasm-call "native-walk-push"))))
      (:check-apply-arguments
       (wasm-get (first inputs)) (wasm-integer (first attributes))
       (wasm-call "native-check-apply-arguments"))
      (:check-apply-list
       (wasm-get (first inputs)) (wasm-call "native-check-apply-list"))
      (:checked-argument
       (wasm-get (first inputs)) (wasm-integer (first attributes)) (wasm-call "native-argument"))
      (:truth
       (wasm-get (first inputs)) (wasm-byte #xd1)
       (wasm-byte #x04) (wasm-type :object) (wasm-null)
       (wasm-byte #x05) (wasm-literal t) (wasm-byte #x0b))
      (:block-enter
       (wasm-get (first inputs))
       (when (hir-target-captured-p (first attributes)) (wasm-call "native-block-enter")))
      (:block-environment
       (wasm-get (first inputs))
       (when (hir-target-captured-p (first attributes)) (wasm-call "native-block-environment")))
      (:function-reference
       (if (and *wasm-named-call-plan* (gethash output *wasm-named-call-plan*))
           ;; Pass the actual executing closure and its literal bank.
           ;; This exact surviving CALL must take its admitted lowering.
           (wasm-local 0)
           (progn
             (wasm-literal (first attributes))
             ;; Shared bodies may execute with different literal banks. A veto
             ;; for this slot in any bank preserves all out-of-line uses.
             (when (and *wasm-loop-call-vetoes*
                        (eq (hir-reference-policy (first attributes) (second attributes)) 'notinline))
               (setf (gethash (gethash (first attributes) *wasm-literal-index*)
                              *wasm-loop-call-vetoes*) t))
             ;; Host kernel adapters own early-bootstrap reference resolution.
             (wasm-call (if (and (null *wasm-fixed-call-emitter*)
                                 (native-standard-function-name-p (first attributes)))
                            "native-standard-function-reference" "native-function-reference")))))
      (:global-read
       (emit-native-unused-context (first inputs))
       (wasm-literal (first attributes)) (wasm-call "native-global-read"))
      (:global-write
       (emit-native-unused-context (first inputs))
       (wasm-literal (first attributes)) (wasm-get (second inputs))
       (wasm-call "native-global-write"))
      (:dynamic-bind
       (wasm-get (first inputs)) (wasm-literal (first attributes)) (wasm-get (second inputs))
       (wasm-call "native-bind"))
      (:environment-restore
       (emit-native-restore (first inputs)))
      (:values (cond ((and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* output))
                      (dolist (input inputs) (wasm-get input)))
                     ((native-value-slot *wasm-scalar-groups* output)
                      (if inputs (wasm-get (first inputs)) (wasm-null)))
                     (t (wasm-list inputs nil))))
      (:values-list
       (wasm-get (first inputs))
       (when (native-value-slot *wasm-scalar-groups* (first inputs)) (wasm-null) (wasm-call "native-cons")))
      (:list (wasm-list inputs nil))
      (:value-ref
       (emit-native-result (first inputs) (first attributes)))
      ((:cell-new :cell-read :cell-write :primary)
       (let* ((opcode (hir-instruction-opcode instruction))
              (cell (and *wasm-unboxed-values*
                        (native-value-slot *wasm-unboxed-values*
                          (if (eq opcode :cell-new) output (first inputs))))))
         (when (and cell (eq (svref cell 4) :cell))
           (compiler-statistic :optimization/unboxed-cell opcode)
           (when (and (svref cell 6) *wasm-checked-integer-copies*
                      (member opcode '(:cell-new :cell-write)))
             (let ((source (native-tiered-source (if (eq opcode :cell-new) (first inputs) (second inputs)))))
               (when (and source (gethash source *wasm-checked-integer-copies*))
                 (setf (gethash source *wasm-checked-integer-activity*)
                       (logior 2 (gethash source *wasm-checked-integer-activity* 0))))))
           (case opcode
             (:cell-new
              (emit-native-unboxed-integer (first inputs) end)
              (wasm-byte #x21) (wasm-u32 (svref cell 0)))
             (:cell-read
              (wasm-local (svref cell 0))
              (emit-native-raw-result-store (native-value-slot *wasm-unboxed-values* output) output))
             (:cell-write
              (emit-native-unboxed-integer (second inputs) end)
              (wasm-byte #x21) (wasm-u32 (svref cell 0))
              (when live
                (wasm-local (svref cell 0))
                (emit-native-raw-result-store (native-value-slot *wasm-unboxed-values* output) output))))
           (return-from emit-native-instruction nil)))
       (cond
         ((and (eq (hir-instruction-opcode instruction) :primary)
               (or (and *wasm-captured-result-locals*
                        (native-value-slot *wasm-captured-result-locals* (first inputs)))
                   (and *wasm-multiple-result-locals*
                        (native-value-slot *wasm-multiple-result-locals* (first inputs)))))
          (emit-native-result (first inputs) 0))
         ((and (eq (hir-instruction-opcode instruction) :primary)
               (or (native-value-slot *wasm-single-calls* (first inputs))
                   (native-value-slot *wasm-scalar-groups* (first inputs))))
          (wasm-get (first inputs)))
         ((and (eq (hir-instruction-opcode instruction) :cell-new) (native-value-slot *wasm-local-cells* output))
          (wasm-get (first inputs)))
         ((and (eq (hir-instruction-opcode instruction) :cell-read) (native-value-slot *wasm-local-cells* (first inputs)))
          (wasm-get (first inputs)))
         ((and (eq (hir-instruction-opcode instruction) :cell-write) (native-value-slot *wasm-local-cells* (first inputs)))
          (wasm-get (second inputs)) (wasm-set (first inputs)) (wasm-get (second inputs)))
         (t
          (dolist (input inputs) (wasm-get input))
          (wasm-call (ecase (hir-instruction-opcode instruction)
                    (:cell-new "native-cell") (:cell-read "native-cell-read")
                    (:cell-write "native-cell-write") (:primary "native-primary"))))))
      (:call
       (let ((plan (and *wasm-reference-sites* (gethash instruction *wasm-reference-sites*))))
         (when plan
           ;; Only an observed primary-demand fixed call is replaced. Its
           ;; enclosing public return still publishes the proper value group.
           (unless (and (native-value-slot *wasm-single-calls* output)
                        (not (member instruction *wasm-tail-calls* :test #'eq)))
             (throw 'native-multiple-result-fallback :retry-reference))
           (if (fifth plan)
               (progn
                 (wasm-get (second inputs)) (wasm-integer (length (cddr inputs)))
                 (wasm-call "native-file-entry")
                 (emit-native-reference-edge (fifth plan) t)
                 (wasm-call "native-same-entry")
                 (wasm-byte #x04) (wasm-type :object))
               (unless (fourth plan) (wasm-call "native-poll")))
           (when (fourth plan) (wasm-get (second inputs)))
           (dolist (index (second plan))
             (let ((actual (nth (+ 2 index) inputs)))
               (wasm-get actual)
               (unless (native-reference-value-p actual) (wasm-call "native-vector-value"))
               (wasm-gc #x1a) (wasm-gc #x17 #x6d)))
           (emit-native-reference-edge (or (fourth plan) (first plan)))
           (unless (fourth plan) (wasm-gc #x1b))
           (when (fifth plan)
             (wasm-byte #x05)
             (wasm-get (second inputs)) (wasm-arguments (cddr inputs))
             (wasm-call "native-file-call-miss")
             (wasm-byte #x0b))
           (wasm-set output)
           (compiler-statistic :optimization/private-reference-call)
           (return-from emit-native-instruction nil)))
       (when *wasm-float-pairs*
         (let ((record (gethash instruction *wasm-float-pairs*)))
           (when record
             (emit-native-scalar-pair instruction inputs output record)
             (return-from emit-native-instruction nil))))
       (let ((site (and *wasm-named-call-plan* (gethash (second inputs) *wasm-named-call-plan*))))
         (when (and site (eq instruction (car site)) (eq (cdr site) :tail))
           (compiler-statistic :optimization/direct-named-tail)
           (emit-native-tail-call inputs (hir-instruction-safety-level instruction) instruction)
           (return-from emit-native-instruction nil))
         (when (and *wasm-call-frame-locals*
                    (not (member instruction *wasm-tail-calls* :test #'eq))
                    (emit-native-scoped-call inputs output))
           (return-from emit-native-instruction nil))
         (when site (throw 'native-multiple-result-fallback :retry-named-recursion)))
       (when (emit-native-tiered-comparison instruction)
         (unless (native-value-slot *wasm-scalar-groups* output) (wasm-null) (wasm-call "native-cons"))
         (wasm-set output) (return-from emit-native-instruction nil))
       ;; The host closed-worker linker supports primary calls and direct
       ;; tail propagation. A full-value consumer needs a packet collector;
       ;; reject it before erasing the lexical function object.
       (when (and *wasm-closed-worker-functions*
                  (gethash (native-known-callee (second inputs)) *wasm-closed-worker-functions*)
                  (not (native-value-slot *wasm-single-calls* output))
                  (not (member instruction *wasm-tail-calls* :test #'eq)))
         (compiler-input-fail "closed worker call" :multiple-values
           "a non-tail full-value consumer requires the ordinary closure ABI"))
       (let ((kind (gethash instruction *wasm-inline-simple-calls*))
             (element nil)
             (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* output))))
         (when (eq kind :ieee-apply)
           (emit-native-ieee-call instruction inputs output nil t)
           (return-from emit-native-instruction nil))
         (when (and *wasm-unboxed-values*
                    (or raw (and (null kind) (fifth inputs)))
                    (emit-native-scalar-snapshot instruction inputs output raw))
           (return-from emit-native-instruction nil))
         (when kind
           (when live (native-record-checked-integer-use instruction))
           (compiler-statistic :optimization/inline-primitive (if (consp kind) :proven-predicate kind))

           (when (and raw (eq (svref raw 4) :result)
                      (eq output (svref raw 1))
                      (or (and (integerp kind) (>= kind #x60)) (eq kind :character-code-at)))
             (compiler-statistic :optimization/unboxed-result kind)
             (if (eq kind :character-code-at)
                 (progn (wasm-get (third inputs))
                        (emit-native-character-code-at inputs t))
                 (let ((proof (and *wasm-proven-integer-arithmetic*
                                   (gethash instruction *wasm-proven-integer-arithmetic*))))
                   (if proof (emit-native-proven-integer-arithmetic inputs kind proof end t)
                       (emit-native-inline-integer inputs kind end t))))
             (emit-native-raw-result-store raw output)
             (return-from emit-native-instruction nil))
           (cond
             ((consp kind)
              ;; Keep original call effects at the HIR instruction, including
              ;; when a known branch or other consumer drops the result.
              (emit-native-proven-predicate-effects kind)
              (unless live (return-from emit-native-instruction nil))
              (emit-native-proven-predicate inputs (car kind))
              (wasm-call "native-boolean"))
             ((integerp kind)
              (let ((proof (and *wasm-proven-integer-arithmetic*
                                (gethash instruction *wasm-proven-integer-arithmetic*))))
                (if proof (emit-native-proven-integer-arithmetic inputs kind proof end)
                    (emit-native-inline-integer inputs kind end))))
             ((member kind '(:proven-less-int64 :proven-greater-int64
                             :proven-not-greater-int64 :proven-not-less-int64))
              (emit-native-proven-integer-comparison inputs kind))
             ((member kind '(:less-real :greater-real :not-greater-real :not-less-real))
              (emit-native-i31-comparison inputs kind))
             ((eq kind :checked-number-predicate) (emit-native-checked-number-predicate inputs nil))
             ((eq kind :true) (wasm-literal t))
             ((eq kind :false) (wasm-null))
             ((eq kind :left) (wasm-get (third inputs)))
             ((eq kind :right) (wasm-get (fourth inputs)))
             ((member kind '(:checked-endp :endp-list))
              (emit-native-endp-effects kind (third inputs))
              (unless live (return-from emit-native-instruction nil))
              (wasm-get (third inputs)) (wasm-byte #xd1) (wasm-call "native-boolean"))
             ((eq kind :typep-cons)
              ;; Fixed TYPEP validates its operands before the CALL and APPLY
              ;; checkpoints. Keep the checked shape test even for a dead
              ;; result. Its immutable truth value can cross both checkpoints.
              (wasm-get (third inputs))
              (wasm-call "native-consp-test")
              (wasm-call "native-apply-checkpoints")
              (unless live
                (wasm-byte #x1a)
                (return-from emit-native-instruction nil))
              (wasm-call "native-boolean"))
             ((eq kind :list) (wasm-list (cddr inputs) nil))
             ((eq kind :list-star) (wasm-list (cddr inputs) t))
             ((eq kind :consp)
              (emit-native-tag-test (third inputs) 7 nil nil (null (hir-instruction-attributes instruction)) t))
             ((eq kind :atom)
              (emit-native-tag-test (third inputs) 7 nil nil t)
              (wasm-byte #x45) (wasm-call "native-boolean"))
             ((eq kind :listp)
              (emit-native-tag-test (third inputs) 7 nil t)
              (wasm-call "native-boolean"))
             ((eq kind :functionp)
              (emit-native-tag-test (third inputs) 8)
              (wasm-call "native-boolean"))
             ((eq kind :symbolp)
              (emit-native-tag-test (third inputs) 6 nil t) (wasm-call "native-boolean"))
             ((and *wasm-low-field* (eq instruction (first *wasm-low-field*))
                   (eq kind :standard-call))
              (wasm-integer (third *wasm-low-field*))
              (wasm-integer (fourth *wasm-low-field*))
              (dolist (operand (native-low-field-inputs instruction)) (wasm-get operand))
              (wasm-call "native-literal-byte-extract")
              (compiler-statistic :optimization/literal-byte-extract))
             ((and (eq kind :logand-general) (emit-native-literal-bit 'logand inputs)))
             ((eq kind :standard-call)
              (let ((snapshot (and *wasm-vector-snapshot-operations*
                                   (gethash instruction *wasm-vector-snapshot-operations*))))
                (unless (and snapshot (emit-native-vector-snapshot-operation snapshot instruction inputs))
                  ;; Retain proven typed workers before the general checked
                  ;; linkage. Their ABI no longer transports a function object.
                  (let ((raw (native-raw-aref-index instruction inputs kind *wasm-unboxed-values* t))
                        (name (native-standard-operation (second inputs))))
                    ;; Both fixed binary entries can serve NOTINLINE and
                    ;; computed standard designators. Preserve their out-of-line
                    ;; calls before choosing IEEE or checked dispatch.
                    (when (and *wasm-loop-call-vetoes* (= (length inputs) 4)
                               (member name '(+ - *))
                               (not (eq name (native-scalar-call-name inputs))))
                      (pushnew name (gethash (hir-function-entry *wasm-current-function*)
                                             *wasm-loop-call-vetoes*)))
                    (cond (raw
                           (wasm-get (third inputs)) (wasm-local (svref raw 0))
                           (compiler-statistic :optimization/raw-aref-index)
                           (if (native-immediate-integer-result-p raw)
                               (progn (wasm-byte #xa7) (emit-native-checked-aref-call (third inputs) t))
                               (wasm-call "native-aref-int64")))
                          ((or (emit-native-integer-call inputs output (hir-instruction-safety-level instruction))
                               (emit-native-i31-step inputs)))
                          ((native-ieee-call-p instruction)
                           (if (and (= (length inputs) 4) (member name '(+ - * /)))
                               (progn
                                 (wasm-integer (native-canonical-builtin-code name))
                                 (wasm-get (third inputs)) (wasm-get (fourth inputs))
                                 (wasm-call "native-ieee-binary"))
                               (emit-native-ieee-call instruction inputs output name)))
                          ((and (= (length inputs) 4) (not *wasm-closed-worker-functions*)
                                (eq (native-scalar-call-name inputs) 'aref))
                           (wasm-get (third inputs)) (wasm-get (fourth inputs))
                           (emit-native-checked-aref-call (third inputs) nil))
                          (t
                           (unless (or (and (eq name 'typep) (emit-native-integer-typep inputs))
                                       (emit-native-literal-bit name inputs)
                                       (emit-native-byte-field name inputs))
                             (wasm-integer (native-canonical-builtin-code name))
                             (dolist (input (cddr inputs)) (wasm-get input))
                             (wasm-call (nth (- (length inputs) 2)
                               '("native-standard-call0" "native-standard-call1" "native-standard-call2"
                                 "native-standard-call3" "native-standard-call4")))))))
                  (when snapshot (wasm-byte #x0b)))))
             ((member kind '(:checked-rplaca-cons :checked-rplacd-cons :rplaca-cons :rplacd-cons))
              (let* ((checked (member kind '(:checked-rplaca-cons :checked-rplacd-cons)))
                     (admit (and checked (not (native-store-value-admitted-p (fourth inputs)))))
                     (local (and admit (native-store-snapshot-local (fourth inputs)))))
                (when local (emit-native-store-local-check local))
                (when (and checked (or local (not admit))) (wasm-call "native-apply-checkpoints"))
                (setq *wasm-object-types* t)
                (wasm-get (third inputs)) (wasm-gc #x1a) (wasm-gc #x16 2)
                (if local (wasm-local local) (wasm-get (fourth inputs)))
                ;; Keep a rematerialized replacement on the stack across both
                ;; checkpoints. The resident case uses its original local.
                (when (and admit (not local)) (wasm-call "native-vector-value") (wasm-call "native-apply-checkpoints"))
                (wasm-gc #x1a) (wasm-gc #x17 #x6d)
                (wasm-gc 5 2 (if (member kind '(:rplaca-cons :checked-rplaca-cons)) 1 2))
                (wasm-get (third inputs))))
             ((eq kind :packed-map4)
              (dolist (input (cddr inputs)) (wasm-get input))
              (wasm-call "native-packed-map4"))
             ((eq kind :search-list)
              (wasm-get (third inputs)) (wasm-get (fourth inputs))
              (wasm-integer (native-search-list-code
                (native-standard-operation (second inputs)) inputs))
              (wasm-call "native-search-list"))
             ((member kind '(:evenp :oddp))
              (emit-native-proven-predicate inputs kind end)
              (wasm-call "native-boolean"))
             (t
              (when (and *wasm-scalar-locals* (setq element (native-scalar-rest-plan instruction)))
                (wasm-local *wasm-scalar-locals*) (wasm-integer 0) (wasm-byte #x4e)
                (wasm-byte #x04) (wasm-type :object)
                (when (eq kind :list-path)
                  ;; NIL takes all the same checked accessor steps. Retain the
                  ;; entry checkpoint, traversal polls and values cleanup.
                  (wasm-null) (wasm-integer (native-list-path-code (native-standard-operation (second inputs))))
                  (wasm-call "native-list-path") (wasm-byte #x1a))
                (emit-native-scalar-read element 0 +native-scalar-width+ nil)
                (wasm-byte #x05))
              (wasm-get (third inputs))
              (case kind
                (:car (wasm-call "native-car-list-inline"))
                (:cdr (wasm-call "native-cdr-list-inline"))
                ((:guarded-car :guarded-cdr :car-cons :cdr-cons)
                 (let ((guarded (member kind '(:guarded-car :guarded-cdr)))
                       (carp (member kind '(:car-cons :guarded-car))))
                   (when guarded
                     (wasm-gc #x1a) (wasm-gc #x14 2)
                     (wasm-byte #x04) (wasm-type :object)
                     (wasm-get (third inputs)))
                   (setq *wasm-object-types* t)
                   (wasm-gc #x1a) (wasm-gc #x16 2)
                   (wasm-gc 2 2 (if carp 1 2)) (wasm-gc #x1b)
                   (when guarded
                     (wasm-byte #x05) (wasm-get (third inputs))
                     (wasm-call "native-vector-value")
                     (wasm-call (if carp "native-primary" "native-cdr-inline-checked"))
                     (wasm-byte #x0b))))
                (:checked-car (wasm-call "native-primary"))
                (:checked-cdr (wasm-call "native-cdr-inline-checked"))
                (:list-path
                 (wasm-integer (native-list-path-code
                   (native-standard-operation (second inputs))))
                 (wasm-call "native-list-path"))
                (:eq
                 (if (and (native-reference-value-p (third inputs))
                          (native-reference-value-p (fourth inputs)))
                     (progn (wasm-gc #x1a) (wasm-gc #x17 #x6d)
                            (wasm-get (fourth inputs)) (wasm-gc #x1a) (wasm-gc #x17 #x6d)
                            (wasm-byte #xd3) (wasm-call "native-boolean"))
                     (progn (wasm-get (fourth inputs)) (wasm-call "native-eq-inline"))))
                (:eql (wasm-get (fourth inputs)) (wasm-call "native-eql-inline"))
                (:cons (wasm-get (fourth inputs)) (wasm-call "native-cons"))
                (:simple-vector-p (wasm-call "native-simple-vector-p-inline"))
                (:vectorp (wasm-call "native-vector-p-inline"))
                (:stringp (wasm-call "native-string-p-inline"))
                (:integerp (wasm-call "native-integer-p-inline"))
                (:characterp (wasm-call "native-character-p-inline"))
                (:integer-length (wasm-call "native-integer-length-inline"))
                (:zero-number (wasm-call "native-zero-inline"))
                (:ash-general (wasm-get (fourth inputs)) (wasm-call "native-ash-general-inline"))
                (:logand-general (wasm-get (fourth inputs)) (wasm-call "native-logand-general-inline"))
                (:mod-general (wasm-get (fourth inputs)) (wasm-call "native-mod-general-inline"))
                (:truncate-primary (wasm-get (fourth inputs)) (wasm-call "native-truncate-primary-inline"))
                ((:less-real :greater-real :not-greater-real :not-less-real)
                 (wasm-get (fourth inputs))
                 (wasm-integer (position kind '(:less-real :greater-real :not-greater-real :not-less-real)))
                 (wasm-call "native-ordered-compare-inline"))
                (:length
                 (let ((index (and *wasm-dynamic-rests* (gethash instruction *wasm-dynamic-rests*))))
                   (if index (progn (wasm-integer index) (wasm-call "native-dynamic-rest-length"))
                       (wasm-call "native-length-inline"))))
                (:list-length (wasm-call "native-list-length-inline"))
                ((:vector-length :checked-vector-length) (wasm-call "native-vector-length-inline"))
                (:character-ref
                 (wasm-get (fourth inputs)) (wasm-call "native-character-ref-inline"))
                (:character-set
                 (wasm-get (fourth inputs)) (wasm-get (fifth inputs))
                 (wasm-call "native-character-set-inline"))
                (:simple-character-set
                 (wasm-get (fourth inputs))
                 (emit-native-unboxed-integer (fifth inputs) nil)
                 (wasm-call "native-simple-character-set-inline"))
                (:sbit-ref
                 (wasm-get (fourth inputs)) (wasm-call "native-sbit-ref-inline"))
                (:svref (wasm-get (fourth inputs)) (wasm-call "native-svref"))
                (:set-svref
                 (wasm-get (fourth inputs)) (wasm-get (fifth inputs)) (wasm-call "native-set-svref"))
                (:row-major-ref
                 (wasm-get (fourth inputs)) (wasm-call "native-row-major-ref-inline"))
                (:row-major-set
                 (wasm-get (fourth inputs)) (wasm-get (fifth inputs))
                 (wasm-call "native-row-major-set-inline"))
                (:character-code-at
                 (emit-native-character-code-at inputs nil))
                (:character-code (wasm-call "native-character-code-inline"))
                (:code-character (wasm-call "native-code-character-inline"))
                (:make-string (wasm-call "native-make-string-inline"))
                (:make-simple-vector
                 (if (= (length inputs) 5) (wasm-get (fifth inputs)) (wasm-null))
                 (wasm-call "native-make-vector-inline"))
                (:make-character-vector (wasm-call "native-make-character-vector-inline"))
                (:gethash
                 (wasm-get (fourth inputs))
                 (if (and (= (length inputs) 4) (native-value-slot *wasm-scalar-groups* output))
                     (wasm-call "native-gethash-primary-inline")
                     (progn
                       (if (fifth inputs) (wasm-get (fifth inputs)) (wasm-null))
                       (wasm-integer (if (native-value-slot *wasm-scalar-groups* output) 0 1))
                       (wasm-call "native-gethash-inline"))))
                (:puthash
                 (wasm-get (fourth inputs)) (wasm-get (fifth inputs))
                 (wasm-call "native-puthash-inline"))
                (:null (wasm-byte #xd1) (wasm-call "native-boolean")))
              (when element (wasm-byte #x0b))))
           (unless (or (eq kind :gethash) (native-value-slot *wasm-scalar-groups* output))
             (wasm-null) (wasm-call "native-cons"))
           (wasm-set output)
           (return-from emit-native-instruction nil)))
       (when (gethash instruction *wasm-inline-vector-calls*)
         (emit-native-inline-vector inputs)
         (unless (native-value-slot *wasm-scalar-groups* output)
           (wasm-null) (wasm-call "native-cons"))
         (wasm-set output)
         (return-from emit-native-instruction nil))

       (when (emit-native-multiple-call inputs output instruction)
         (wasm-set output)
         (return-from emit-native-instruction nil))
       (when (native-ieee-call-p instruction)
         (emit-native-ieee-call instruction inputs output)
         (return-from emit-native-instruction nil))
       (when (and *wasm-captured-result-locals*
                  (native-value-slot *wasm-captured-result-locals* output))
         (ecase (native-captured-call-kind instruction)
           (:unary
            (wasm-get (second inputs)) (wasm-get (third inputs))
            (wasm-call (if *wasm-counted-result-consumer* "native-call-captured1" "native-call-values1")))
           (:apply
            (wasm-get (third inputs)) (wasm-get (fourth inputs))
            (wasm-call "native-apply-captured-list"))
           (:fixed
            (let ((arity (length (cddr inputs))))
              (emit-native-call-operands inputs)
              (dotimes (index (- 4 arity)) (wasm-null))
              (wasm-integer arity)
              (wasm-call "native-fixed-call-captured")))
           (:packet
            (unless (emit-native-compact-call inputs (length (cddr inputs)) :capture)
              (emit-native-packet-operands inputs)
              (wasm-call "native-call-captured"))))
         (wasm-set output)
         (return-from emit-native-instruction nil))
       (when (member instruction *wasm-tail-calls* :test #'eq)
         (emit-native-tail-call inputs (hir-instruction-safety-level instruction) instruction)
         (return-from emit-native-instruction nil))
       (when (native-no-prefix-apply-p inputs *wasm-current-function*)
         ;; Demand and the original transport ABI are independent: discarded
         ;; generic calls still snapshot the public list before callee entry.
         (wasm-get (third inputs)) (wasm-get (fourth inputs))
         (wasm-integer (+ (if (or (not live) (native-value-slot *wasm-scalar-groups* output)) 1 0)
                           (if (native-value-slot *wasm-single-calls* output) 2 0)))
         (wasm-call "native-apply-list")
         (wasm-set output)
         (return-from emit-native-instruction nil))
       (when (and (not (native-value-slot *wasm-single-calls* output))
                  (emit-native-fixed-value-call inputs output))
         (wasm-set output)
         (return-from emit-native-instruction nil))
       (if (native-value-slot *wasm-single-calls* output)
           ;; Keep argument checks in shared native primitives rather than
           ;; repeating CAR/CDR type dispatch at every call.
           (unless (or (emit-native-character-call inputs)
                       (emit-native-integer-call inputs output (hir-instruction-safety-level instruction))
                       (emit-native-list-call inputs (hir-instruction-safety-level instruction)))
             (emit-native-fixed-call inputs instruction))
           (let ((primary (or (not live) (native-value-slot *wasm-scalar-groups* output))))
             ;; Primary-only and discarded results need no value list,
             ;; even when the resolved callee's value count is unknown.
             (emit-native-packet-operands inputs)
             (wasm-call (if primary "native-primary-call" "native-call")))))
      (:control-call
       (wasm-get (first inputs)) (wasm-integer (first attributes)) (wasm-get (second inputs))
       (if (member (first attributes) '(1 2 4 5 6 7)) (wasm-list (nthcdr 4 inputs) nil) (wasm-get (fourth inputs)))
       (wasm-get (third inputs)) (wasm-call "native-control")
       (when (native-value-slot *wasm-scalar-groups* output) (wasm-call "native-primary")))
      (:restart-signal
       (wasm-get (first inputs)) (wasm-integer (first attributes))
       (wasm-list (cddr inputs) nil) (wasm-get (second inputs)) (wasm-call "native-restart-signal")
       (when (native-value-slot *wasm-scalar-groups* output) (wasm-call "native-primary")))
      (:multiple-value-call
       (when (native-ieee-call-p instruction)
         (emit-native-ieee-call instruction inputs output)
         (return-from emit-native-instruction nil))
       (when (native-scalar-arguments-p (cddr inputs) t 16)
         (cond ((member instruction *wasm-tail-calls* :test #'eq)
                (emit-native-tail-dispatch inputs instruction))
               ((emit-native-fixed-value-call inputs output) (wasm-set output))
               (t (emit-native-packet-operands inputs)
                  (wasm-call (if (or (not live) (native-value-slot *wasm-scalar-groups* output))
                                 "native-primary-call" "native-call"))
                  (wasm-set output)))
         (return-from emit-native-instruction nil))
       (wasm-null) (wasm-get (second inputs))
       (dolist (group (cddr inputs))
         (wasm-get group)
         (when (native-value-slot *wasm-scalar-groups* group) (wasm-null) (wasm-call "native-cons")))
       (wasm-null) (dotimes (i (length (cddr inputs))) (wasm-call "native-cons"))
       (if (member instruction *wasm-tail-calls* :test #'eq)
           (let ((start (length *wasm-bytes*)))
             (wasm-call "native-tail-multiple-value-call")
             (setf (aref *wasm-bytes* start) #x12)
             (when *native-tail-decisions*
               (setf (gethash instruction *native-tail-decisions*) :applied/multiple-value-dispatch))
             (return-from emit-native-instruction nil))
           (wasm-call "native-multiple-value-call"))
       (when (native-value-slot *wasm-scalar-groups* output) (wasm-call "native-primary")))
      (:capture
       (wasm-local 0) (wasm-integer (first attributes)) (wasm-call "native-capture"))
      (:closure
       (when (and *wasm-closed-worker-functions*
                  (gethash (first attributes) *wasm-closed-worker-functions*))
         ;; The adapter has proved all uses are calls of this closed target.
         ;; Its context is unused, and no function identity can escape.
         (wasm-null)
         (wasm-set output)
         (return-from emit-native-instruction nil))
       (pushnew (first attributes) *wasm-referenced-functions*)
       (wasm-byte #xd2)
       (when *wasm-function-relocations*
         (push (list (length *wasm-bytes*) (first attributes))
               (gethash *wasm-current-function* *wasm-function-relocations*)))
       (wasm-u32 (+ (native-import-count) (gethash (first attributes) *native-function-indices*)))
       (let* ((target (first attributes))
              (scalar (and *wasm-scalar-entries* (gethash target *wasm-scalar-entries*)))
              (arity (native-fixed-arity target))
              (cached (and *wasm-static-closures*
                           (every (lambda (input)
                                    (let ((producer (hir-value-producer input)))
                                      (and (%hir-instruction-p producer)
                                           (eq (hir-instruction-opcode producer) :capture)))) inputs)))
              (slot (and cached (or (gethash target *wasm-static-closures*)
                                    (setf (gethash target *wasm-static-closures*)
                                          (hash-table-count *wasm-static-closures*))))))
         (when scalar (emit-native-reference-edge scalar t))
         (wasm-local 0)
         ;; Preserve every binding. Kernel lowering and captures beyond the
         ;; argument packet limit retain the list convention.
         (if (and inputs (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*)
                  (< (length inputs) 65536))
             (wasm-arguments inputs)
             (wasm-list inputs nil))
         (cond (scalar (wasm-integer (or slot -1)) (wasm-call "native-close-scalar"))
               (cached (wasm-integer (or arity -1)) (wasm-integer slot) (wasm-call "native-close-cached"))
               (arity (wasm-integer arity) (wasm-call "native-close-fixed"))
               (t (wasm-call "native-close"))))
       (let ((worker (and *wasm-direct-workers*
                          (or (gethash (first attributes) *wasm-boxed-result-workers*)
                              (gethash (first attributes) *wasm-direct-workers*)))))
         (when worker
           (pushnew worker *wasm-referenced-functions*)
           (wasm-byte #xd2)
           (push (list (length *wasm-bytes*) worker) (gethash *wasm-current-function* *wasm-function-relocations*))
           (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
           (let ((usage (native-argument-usage (first attributes))))
             (cond (usage (wasm-integer usage) (wasm-call "native-attach-direct-usage"))
                   (t (wasm-call "native-attach-direct"))))))
       (when *wasm-debug-closures*
         (wasm-local 0)
         ;; This stable HIR ordinal is resolved through the retained map after
         ;; body sharing, function ordering and module pruning have finished.
         (wasm-integer (position (first attributes) *native-functions* :test #'eq))
         (wasm-call "native-debug-close")))
      (otherwise (error "Native lowering is not implemented for ~S." (hir-instruction-opcode instruction))))
    (when output (wasm-set output))))

(defun native-transfer-location-p (block end regions)
  ;; Keep each listing, transfer, checked operand and scheduling point.
  ;; A forward branch with a consumed call must leave the call's site
  ;; selected for any checks moved into EMIT-NATIVE-CONDITION.
  (let ((op (hir-instruction-opcode end)) (value (first (hir-instruction-inputs end))))
    (cond ((member op '(:block-return :throw)) t)
          ((not (member op '(:branch :jump))) nil)
          ((or (>= (hir-function-debug-level *wasm-current-function*) 2)
               (native-branch-polls-p block end regions)) t)
          ((second (native-active-branch-test end)) nil)
          (*wasm-dynamic-bindings* t)
          ((not value) nil)
          ((not (native-location-local-p value)) t)
          ((eq op :jump)
           (let ((parameter (first (hir-block-parameters (first (hir-instruction-attributes end))))))
             (or (not (native-location-local-p parameter))
                 (and (native-value-slot *wasm-scalar-groups* value)
                      (not (native-value-slot *wasm-scalar-groups* parameter)))))))))

(defun emit-native-block-operations (block regions)
  (let ((end (hir-block-terminator block)))
    (when (and *wasm-dynamic-bindings* (svref (car *wasm-dynamic-bindings*) (hir-block-id block)))
      (emit-native-restore (hir-block-environment block)))
    (when *wasm-location-builder* (setq *wasm-active-location* nil))
    (dolist (instruction (hir-block-instructions block))
      (emit-native-instruction instruction end))
    (let ((terminator (native-emitted-terminator block)))
      (when (and *wasm-location-builder* (native-transfer-location-p block terminator regions))
        (emit-native-location terminator))
      terminator)))

(defun emit-native-jump-value (block value)
  (when value
    (let* ((parameter (first (hir-block-parameters block)))
           (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* parameter)))
           (locals (and *wasm-multiple-result-locals*
                        (native-value-slot *wasm-multiple-result-locals* parameter))))
      (let ((packet (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* parameter))))
        (when (and packet (> (length packet) 4) (eq (svref packet 4) :join))
          (emit-native-integer-flow-operand value (svref packet 5))
          (emit-native-integer-flow-store packet)
          (return-from emit-native-jump-value nil)))
      (when (and raw (eq (svref raw 1) parameter)
                 (member (svref raw 4) '(:result :array-snapshot)))
        (let ((source (native-value-slot *wasm-unboxed-values* value)))
          (if (eq (svref raw 4) :result)
              (progn
                (wasm-local (svref source 0))
                (emit-native-raw-result-store raw parameter))
              (let ((exact (native-unboxed-join-input-p source)))
                (if exact
                    (progn
                      (wasm-local (svref source 0))
                      (wasm-byte #x21) (wasm-u32 (svref raw 0))
                      (wasm-null))
                    (wasm-get value))
                (wasm-set parameter)
                (wasm-integer (if exact 1 0))
                (wasm-byte #x21) (wasm-u32 (svref raw 6)))))
        (return-from emit-native-jump-value nil))
      (when locals
        (emit-native-results value (length locals))
        (wasm-set (first (hir-block-parameters block)))
        (return-from emit-native-jump-value nil)))
    (wasm-get value)
    (when (and (native-value-slot *wasm-scalar-groups* value)
               (not (native-value-slot *wasm-scalar-groups* (first (hir-block-parameters block)))))
      (wasm-null) (wasm-call "native-cons"))
    (wasm-set (first (hir-block-parameters block)))))

(defun native-dispatch-targets (function targets blocks)
  (declare (type simple-vector function) (type list targets blocks))
  ;; Only entry, landings and edges to already placed blocks need dispatch.
  ;; Label depths follow emission order. HIR IDs still govern polling.
  (let* ((indices (make-array (hir-function-block-count function) :initial-element nil))
         (depths nil) (count 0))
    (declare (type simple-vector indices) (type (unsigned-byte 32) count))
    (setf (svref indices (hir-block-id (hir-function-entry function))) t)
    (dolist (target targets) (setf (svref indices (hir-block-id (hir-target-block target))) t))
    (dolist (block blocks)
      (unless (svref indices (hir-block-id block))
        (setf (svref indices (hir-block-id block)) :placed))
      (dolist (successor (hir-instruction-attributes (hir-block-terminator block)))
        (when (svref indices (hir-block-id successor))
          (setf (svref indices (hir-block-id successor)) t))))
    (dotimes (id (length indices))
      (when (eq t (svref indices id))
        (setf (svref indices id) count) (incf count) (push id depths)))
    (cons indices (nreverse depths))))

(defun native-block-label-depths (function blocks dispatch)
  (declare (type simple-vector function) (type list blocks dispatch))
  ;; Fallthrough needs no label. Count only labels that an explicit edge or
  ;; the dispatcher can name; the prefix counts also give branch depths.
  ;; An acyclic ordering can omit unreachable blocks without renumbering IDs.
  (let ((depths (make-array (length (hir-function-blocks function)) :initial-element 0)) (count 0))
    (declare (type simple-vector depths) (type (unsigned-byte 32) count))
    (dolist (id dispatch) (setf (svref depths id) 1))
    (loop for tail on blocks for block = (car tail) for next = (cadr tail) do
      (dolist (successor (hir-instruction-attributes (hir-block-terminator block)))
        (unless (eq successor next)
          (setf (svref depths (hir-block-id successor)) 1))))
    (dolist (block blocks)
      (incf count (svref depths (hir-block-id block)))
      (setf (svref depths (hir-block-id block)) count))
    depths))

(defun emit-native-dispatch-target (block from)
  (declare (type simple-vector block from *wasm-next-blocks*))
  ;; The dispatcher's remaining nested labels already name every forward
  ;; block. Only backward edges need to reload the program counter.
  (unless (eq block (svref *wasm-next-blocks* (the (unsigned-byte 32) (hir-block-id from))))
    (let ((distance (- (svref *wasm-label-depths* (hir-block-id block))
                       (svref *wasm-label-depths* (hir-block-id from)))))
      (if (plusp distance)
          (progn (wasm-byte #x0c) (wasm-u32 (1- distance)))
          (progn
            (wasm-integer (svref *wasm-dispatch-indices* (hir-block-id block)))
            (wasm-byte #x21) (wasm-u32 2)
            (wasm-byte #x0c) (wasm-u32 *wasm-dispatch-depth*))))))

(defun emit-native-jump (block value from)
  (emit-native-jump-value block value)
  ;; Every cycle has a backward/self edge under this total block ordering.
  ;; Inlining all calls in a loop must not remove its scheduling safepoint.
  (when (<= (hir-block-id block) (hir-block-id from))
    ;; Restore before yielding on a backedge. Forward transfers arrive at
    ;; the target's restore without an intervening call or scheduling point.
    (emit-native-exit-restore from (hir-block-environment block))
    (wasm-call "native-poll"))
  (emit-native-dispatch-target block from))

(defun emit-native-endp-edge (value nil-target-p depth)
  ;; Only erased, single-use predicate projections separate this checked
  ;; call from the branch. No pre-branch poll intervenes.
  ;; Test the physical cons first to expose its type on the continuing
  ;; edge. Each field access still reads the object at its own observation.
  (when nil-target-p (wasm-byte #x02) (wasm-byte #x40))
  (emit-native-tag-test value 7)
  (if nil-target-p
      (progn (wasm-byte #x0d) (wasm-u32 0))
      (progn
        (wasm-byte #x04) (wasm-byte #x40)
        (wasm-call "native-apply-checkpoints")
        (wasm-byte #x0c) (wasm-u32 (1+ depth))
        (wasm-byte #x0b)))
  (wasm-get value) (wasm-byte #xd1) (wasm-byte #x45)
  (wasm-byte #x04) (wasm-byte #x40)
  ;; Raw ingress errors precede polling. Other atoms signal in ENDP.
  ;; Handlers can transfer but cannot resume this failed call.
  (emit-native-endp-miss value)
  (wasm-byte #x00) (wasm-byte #x0b)
  (wasm-call "native-apply-checkpoints")
  (when nil-target-p
    (wasm-byte #x0c) (wasm-u32 (1+ depth))
    (wasm-byte #x0b)
    (wasm-call "native-apply-checkpoints")))

(defun emit-native-condition (end truep &optional depth)
  (declare (type simple-vector end))
  (multiple-value-bind (truth known producer)
      (native-proven-truth (first (hir-instruction-inputs end)) (hir-instruction-safety-level end))
    (when known
      (native-record-checked-integer-use producer)
      (compiler-statistic :optimization/proven-condition (hir-instruction-safety-level end))
      (wasm-integer (if (eq truth truep) 1 0))
      (when depth (wasm-byte #x0d) (wasm-u32 depth))
      (return-from emit-native-condition nil)))
  (let* ((test (native-active-branch-test end))
         (call (second test)) (kind (third test))
         (value (if test (first test) (first (hir-instruction-inputs end))))
         (raw (and (null call) *wasm-unboxed-values*
                   (native-value-slot *wasm-unboxed-values* value))))
    (when (fourth test) (setq truep (not truep)))
    (when (eq kind :checked-endp-edge)
      (native-record-checked-integer-use call)
      (compiler-statistic :optimization/raw-predicate-branch :checked-endp)
      (emit-native-endp-edge (third (hir-instruction-inputs call)) truep depth)
      (return-from emit-native-condition nil))

    (if call
        (let ((record (and *wasm-hoisted-values*
                           (native-value-slot *wasm-hoisted-values* (hir-instruction-output call)))))
          (native-record-checked-integer-use call)
          (compiler-statistic :optimization/raw-predicate-branch (if (consp kind) :proven-predicate kind))
          (if (and record (svref record 6))
              (progn (wasm-local (svref record 6)) (unless truep (wasm-byte #x45)))
        (let ((inputs (hir-instruction-inputs call)))
          (cond
            ((and *wasm-vector-snapshot-operations*
                  (emit-native-vector-snapshot-comparison call inputs kind)))
            ((emit-native-tiered-comparison call t))
            ((consp kind) (emit-native-proven-predicate inputs (car kind)))
            ((integerp kind) (emit-native-inline-integer inputs kind end t))
            ((eq kind :checked-number-predicate) (emit-native-checked-number-predicate inputs t))
            ((member kind '(:less-real :greater-real :not-greater-real :not-less-real))
             (emit-native-i31-comparison inputs kind t))
            ((member kind '(:proven-less-int64 :proven-greater-int64
                            :proven-not-greater-int64 :proven-not-less-int64))
             (emit-native-proven-integer-comparison inputs kind t))
            ((member kind '(:true :false)) (wasm-integer (if (eq kind :true) 1 0)))
            ((member kind '(:null :checked-endp :endp-list))
             (wasm-get (third inputs)) (wasm-byte #xd1))
            ((eq kind :eq)
             ;; A call's :SPEED preference supplies no representation proof.
             (if (and (native-reference-value-p (third inputs))
                      (native-reference-value-p (fourth inputs)))
                 (progn (wasm-get (third inputs)) (wasm-gc #x1a) (wasm-gc #x17 #x6d)
                   (wasm-get (fourth inputs)) (wasm-gc #x1a) (wasm-gc #x17 #x6d) (wasm-byte #xd3))
                 (progn (wasm-get (third inputs)) (wasm-get (fourth inputs))
                   (wasm-call "native-eq-test"))))
            ((eq kind :eql)
             (wasm-get (third inputs)) (wasm-get (fourth inputs)) (wasm-call "native-eql-test"))
            ((member kind '(:consp :atom))
             (emit-native-tag-test (third inputs) 7 nil nil
               (or (eq kind :atom) (null (hir-instruction-attributes call))))
             (when (eq kind :atom) (setq truep (not truep))))
            ((eq kind :listp) (emit-native-tag-test (third inputs) 7 nil t))
            ((eq kind :symbolp) (emit-native-tag-test (third inputs) 6 nil t))
            ((member kind '(:evenp :oddp))
             (emit-native-proven-predicate inputs kind end)))
          (unless truep (wasm-byte #x45)))))
        (progn
          (wasm-get value)
          (wasm-byte #xd1)
          (when truep (wasm-byte #x45)))))
  (when depth (wasm-byte #x0d) (wasm-u32 depth)))

(defun emit-native-branch (end block next)
  (declare (type simple-vector end block) (type (or null simple-vector) next))
  (let* ((successors (hir-instruction-attributes end))
         (yes (first successors)) (no (second successors))
         (depth (svref *wasm-label-depths* (the (unsigned-byte 32) (hir-block-id block)))))
    (when (eq yes no)
      (emit-native-jump yes nil block) (return-from emit-native-branch nil))
    (when (native-branch-polls-p block end nil)
      (wasm-call "native-poll"))
    (cond
      ((or (eq yes next) (eq no next))
       (let ((target (if (eq yes next) no yes)))
         (if (> (svref *wasm-label-depths* (hir-block-id target)) depth)
             (emit-native-condition end (eq target yes)
               (- (svref *wasm-label-depths* (hir-block-id target)) depth 1))
             (progn
               (emit-native-condition end (eq target yes))
               ;; A backward target needs the dispatcher, while NEXT falls
               ;; through. Account for this IF's extra control scope.
               (wasm-byte #x04) (wasm-byte #x40)
               (let ((*wasm-dispatch-depth* (1+ *wasm-dispatch-depth*)))
                 (emit-native-dispatch-target target block))
               (wasm-byte #x0b)))))
      (t
       (let ((target (cond ((> (svref *wasm-label-depths* (hir-block-id no)) depth) no)
                           ((> (svref *wasm-label-depths* (hir-block-id yes)) depth) yes))))
         (if target
             (progn
               (emit-native-condition end (eq target yes)
                 (- (svref *wasm-label-depths* (hir-block-id target)) depth 1))
               (emit-native-dispatch-target (if (eq target yes) no yes) block))
             (progn
               (emit-native-condition end nil)
               (wasm-byte #x04) (wasm-byte #x7f)
               (wasm-integer (svref *wasm-dispatch-indices* (hir-block-id no))) (wasm-byte #x05)
               (wasm-integer (svref *wasm-dispatch-indices* (hir-block-id yes))) (wasm-byte #x0b)
               (wasm-byte #x21) (wasm-u32 2)
               (wasm-byte #x0c) (wasm-u32 *wasm-dispatch-depth*))))))))

(defun emit-native-return (value block)
  (emit-native-exit-restore block *wasm-entry-environment*)
  (let ((locals (and *wasm-multiple-result-locals*
                     (native-value-slot *wasm-multiple-result-locals* value))))
    (cond (*wasm-multiple-result-count*
           (emit-native-results value *wasm-multiple-result-count*))
          ((and locals (<= 2 (length locals) 3))
           (dolist (local locals) (wasm-local local))
           (wasm-call (if (= (length locals) 2) "native-return2" "native-return3")))
          ((and locals (native-counted-result-return-p value))
           (dolist (local locals) (wasm-local local))
           (dotimes (padding (- 8 (length locals))) (wasm-null))
           (wasm-integer (length locals))
           (wasm-call "native-return-counted8"))
          (t (wasm-get value)
             (wasm-call (if (native-value-slot *wasm-scalar-groups* value) "native-return1" "native-return"))))))

(defun emit-native-throw (inputs)
  (dolist (input inputs) (wasm-get input))
  (when (native-value-slot *wasm-scalar-groups* (third inputs)) (wasm-null) (wasm-call "native-cons"))
  (wasm-call "native-throw") (wasm-byte #x00))

(defun native-block-targets (function)
  (let ((targets nil))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (hir-block-instructions block))
        (when (and (eq (hir-instruction-opcode instruction) :block-enter)
                   (hir-target-captured-p (first (hir-instruction-attributes instruction))))
          (push (first (hir-instruction-attributes instruction)) targets))))
    (nreverse targets)))

(defun emit-native-block-return (inputs)
  (wasm-get (second inputs))
  ;; A nonlocal exit can omit the group to transfer zero values. A scalar
  ;; group still needs a cons, even when its one value is NIL.
  (let ((group (third inputs)))
    (if group
        (progn
          (wasm-get group)
          (when (native-value-slot *wasm-scalar-groups* group) (wasm-null) (wasm-call "native-cons")))
        (wasm-null)))
  (wasm-call "native-block-return") (wasm-byte #x00))

(defun emit-native-forward (blocks)
  (declare (type list blocks))
  (let ((depth 0))
    (declare (type (unsigned-byte 32) depth))
    ;; The innermost label names the next block, the next label the one after
    ;; it, and so on. Close a label just before emitting its block.
    (dotimes (i (svref *wasm-label-depths* (hir-block-id (car (last blocks)))))
      (wasm-byte #x02) (wasm-byte #x40))
    (loop for tail on blocks for block = (car tail) for next = (cadr tail) do
      (let ((current (svref *wasm-label-depths* (hir-block-id block))))
        (unless (= current depth) (wasm-byte #x0b) (setq depth current)))
      (let* ((terminator (emit-native-block-operations block :forward)) (inputs (hir-instruction-inputs terminator))
             (successors (hir-instruction-attributes terminator)) (target (first successors)))
        (ecase (hir-instruction-opcode terminator)
          (:unreachable (wasm-byte #x00))
          (:throw (emit-native-throw inputs))
          (:return
           (emit-native-return (first inputs) block)
           (when next (wasm-byte #x0f)))
          ((:jump :block-return)
           (if (and (eq (hir-instruction-opcode terminator) :block-return) (not target))
               (emit-native-block-return inputs)
               (progn
                 (emit-native-jump-value target (if (eq (hir-instruction-opcode terminator) :jump)
                                                    (first inputs) (third inputs)))
                 (unless (eq target next)
                   (wasm-byte #x0c)
                   (wasm-u32 (- (svref *wasm-label-depths* (hir-block-id target)) depth 1))))))
          (:branch
           (let ((no (second successors)))
             (if (eq target no)
                 (unless (eq target next)
                   (wasm-byte #x0c)
                   (wasm-u32 (- (svref *wasm-label-depths* (hir-block-id target)) depth 1)))
                 (progn
                   (emit-native-condition terminator (eq no next)
                     (- (svref *wasm-label-depths* (hir-block-id (if (eq no next) target no))) depth 1))
                   (unless (or (eq target next) (eq no next))
                     (wasm-byte #x0c)
                     (wasm-u32 (- (svref *wasm-label-depths* (hir-block-id target)) depth 1))))))))))
    (wasm-byte #x0b)))

(defun native-structured-target-depth (target)
  (declare (type simple-vector target *wasm-structured-labels*)
           (type (unsigned-byte 32) *wasm-control-depth*))
  (- *wasm-control-depth*
     (the (unsigned-byte 32) (svref *wasm-structured-labels*
                                (the (unsigned-byte 32) (hir-block-id target)))) 1))

(defun native-single-return-target-p (block)
  ;; Bypass joins which only project and rewrap the one returned value.
  ;; A full value group, assertion, dynamic restore or other effect keeps the
  ;; ordinary edge. Bound work even for hostile or cyclic public HIR.
  (loop repeat 32 do
    (let ((value (first (hir-block-parameters block))))
      (unless (and value (native-value-slot *wasm-scalar-groups* value)) (return nil))
      (dolist (instruction (hir-block-instructions block))
        (unless (and (member (hir-instruction-opcode instruction) '(:copy :primary :values))
                     (eq (hir-instruction-effect instruction) :pure)
                     (null (cdr (hir-instruction-inputs instruction)))
                     (eq value (first (hir-instruction-inputs instruction)))
                     (hir-instruction-output instruction)
                     (eq (hir-value-type (hir-instruction-output instruction)) t))
          (return-from native-single-return-target-p nil))
        (setq value (hir-instruction-output instruction)))
      (let* ((end (hir-block-terminator block)) (opcode (hir-instruction-opcode end))
             (returned (if (eq opcode :block-return)
                           (third (hir-instruction-inputs end)) (first (hir-instruction-inputs end)))))
        (unless (eq value returned) (return nil))
        (case opcode
          (:return (return (and (native-value-slot *wasm-scalar-groups* value) t)))
          ((:jump :block-return)
           (unless (hir-instruction-attributes end) (return nil))
           (setq block (first (hir-instruction-attributes end))))
          (otherwise (return nil)))))))

(defun emit-native-structured-jump (target value from next)
  (declare (type simple-vector target from))
  (when (and value (not *wasm-debug*) (native-value-slot *wasm-scalar-groups* value)
             (native-single-return-target-p target))
    (emit-native-return value from) (wasm-byte #x0f)
    (return-from emit-native-structured-jump nil))
  (emit-native-jump-value target value)
  ;; The structured plan proves which targets are natural-loop headers.
  ;; Low numeric IDs also name ordinary lexical exits, which cannot cycle.
  (when (and (<= (hir-block-id target) (hir-block-id from))
             (svref *wasm-loop-regions* (hir-block-id target)))
    (emit-native-exit-restore from (hir-block-environment target))
    (wasm-call "native-poll"))
  (unless (eq target next) (wasm-byte #x0c) (wasm-u32 (native-structured-target-depth target))))

(defun native-loop-comparison-caches (region)
  ;; A comparison with a scalar packet may share an immutable operand's
  ;; physical i31 test, extracted bits and untouched fallback object.
  (when (and *wasm-tiered-comparisons* (plusp (hash-table-count *wasm-tiered-comparisons*))
             (not *wasm-dynamic-bindings*) (not *wasm-debug*))
    (let ((entry (hir-function-entry *wasm-current-function*)) (definitions nil)
          (cache nil) (bindings nil) (fuel 512))
      (labels ((charge () (when (minusp (decf fuel)) (return-from native-loop-comparison-caches)))
               (root (value)
                 (loop repeat 16 do
                   (charge)
                   (let ((literal (native-i31-literal value)) (producer (hir-value-producer value)))
                     (when literal (return literal))
                     (unless (and (%hir-instruction-p producer)
                                  (native-ordinary-snapshot-p value *wasm-unboxed-values* *wasm-tiered-values*))
                       (return))
                     (unless definitions
                       (setq definitions (make-hash-table :test 'eq))
                       (dolist (ins (hir-block-instructions entry))
                         (charge) (setf (gethash ins definitions) t)))
                     (when (and (gethash producer definitions)
                                (member (hir-instruction-opcode producer) '(:argument :copy :primary :cell-read))
                                (native-value-slot *wasm-live-values* value)
                                (native-value-slot *wasm-locals* value)
                                (not (native-value-slot *wasm-local-cells* value)))
                       (return value))
                     (unless (or (eq (hir-instruction-opcode producer) :copy)
                                 (and (eq (hir-instruction-opcode producer) :primary)
                                      (native-value-slot *wasm-scalar-groups* (first (hir-instruction-inputs producer)))))
                       (return))
                     (setq value (first (hir-instruction-inputs producer)))))))
        (unless (or (eq entry (svref region 0)) (hir-block-predecessors entry))
          (dolist (block (svref region 3))
            (charge)
            (dolist (ins (hir-block-instructions block))
              (charge)
              (let ((plan (gethash ins *wasm-tiered-comparisons*)))
                (when plan
                  (dotimes (index 2)
                    (when (and (svref plan (+ 2 index)) (> (length (svref plan (- 1 index))) 4))
                      (let ((source (root (nth (+ 2 index) (hir-instruction-inputs ins))))
                            (record (svref plan index)))
                        (when source
                          (let ((binding (or (assoc source bindings)
                                             (car (push (cons source record) bindings)))))
                            (push (cons record binding) cache)))))))))))
        (values cache bindings)))))

(defun emit-native-comparison-cache (binding)
  (let ((value (car binding)) (record (cdr binding)))
    (unless (integerp value)
      (wasm-get value) (wasm-byte #x22) (wasm-u32 (svref record 3))
      (wasm-gc #x1a) (wasm-gc #x14 #x6c)
      (wasm-byte #x22) (wasm-u32 (svref record 0)) (wasm-byte #x04) (wasm-byte #x40)
      (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x16 #x6c)
      (wasm-gc #x1d) (wasm-byte #xac) (wasm-byte #x21) (wasm-u32 (svref record 2))
      (wasm-byte #x0b))))

(defun emit-native-i31-loop (region record budget)
  ;; The induction audit admits a single entry, a strict continuation and a
  ;; private counter. Test the invariant bound once. Neither the original
  ;; box nor any mutable operands are assumed dead by this transformation.
  (when (and budget (plusp (car budget)) (null (svref record 7)))
    (let* ((header (svref record 0)) (fast (copy-seq record))
           (start (length *wasm-bytes*)) (counts (make-hash-table :test 'equal))
           (edges (gethash *wasm-current-function* *wasm-function-relocations*)))
      ;; The audited region has no child loop. Its private labels will be
      ;; assigned again for the ordinary copy. Keep one logical reference
      ;; candidate per HIR call and retain both copies' actual relocations.
      (let ((*wasm-control-depth* (+ 2 *wasm-control-depth*))
            (*wasm-vector-snapshot-operations* (make-hash-table :test 'eq))
            (*wasm-reference-candidates* nil) (*wasm-import-counts* counts)
            (*wasm-checked-integer-activity*
              (when *wasm-checked-integer-activity* (make-hash-table :test 'eq)))
            (*compilation-statistics* nil) (*native-decision-statistics* nil)
            (*wasm-last-local* nil) (*wasm-last-restore* nil))
        (setf (svref fast 7) :i31
              (gethash (svref fast 2) *wasm-vector-snapshot-operations*) fast
              (gethash (svref fast 3) *wasm-vector-snapshot-operations*) fast)
        (dolist (access (svref fast 4))
          (setf (gethash access *wasm-vector-snapshot-operations*) fast))
        (emit-native-i31-operand (svref fast 1) t)
        (wasm-byte #x04) (wasm-byte #x40)
        (emit-native-vector-snapshot-prefix fast)
        (setf (svref *wasm-structured-labels* (hir-block-id header)) (1- *wasm-control-depth*))
        (wasm-byte #x03) (wasm-byte #x40)
        (emit-native-structured-region (svref region 3) header)
        (wasm-byte #x0b) (wasm-byte #x00) (wasm-byte #x0b))
      ;; Price actual bytes before local simplification. The ordinary copy
      ;; loses at least 48 bytes of prefix, guarded comparison and step.
      ;; Its step already had a poll. Reserve growth for new loop rewrites
      ;; even when their other preconditions have not yet been established.
      (let ((cost (+ (- (length *wasm-bytes*) start 48)
                     (* 24 (max 0 (1- (gethash "native-poll" counts 0)))))))
        (when *wasm-loop-call-vetoes*
          (dolist (name '("native-aref-i31-index" "native-aref-checked" "native-svref"
                          "native-set-svref" "native-standard-call2" "native-ieee-binary"
                          "native-integer-flow" "native-float-flow"))
            (incf cost (* 128 (gethash name counts 0))))
          (incf cost (* 32 (gethash "native-apply-checkpoints" counts 0))))
        (if (> cost (car budget))
            (progn
              (setf (fill-pointer *wasm-bytes*) start
                    (gethash *wasm-current-function* *wasm-function-relocations*) edges)
              nil)
            (progn
              (decf (car budget) cost)
              (maphash (lambda (name n) (incf (gethash name *wasm-import-counts* 0) n)) counts)
              t))))))

(defun emit-native-range-input (storage)
  (cond ((null storage) (wasm-byte #x42) (wasm-s32 0) (wasm-integer 1) (wasm-null))
        ((integerp storage) (wasm-byte #x42) (wasm-s32 0) (wasm-integer 0) (wasm-local storage))
        ((eq (svref storage 4) :cell) (wasm-local (svref storage 0)) (wasm-integer 1) (wasm-null))
        (t (emit-native-integer-flow-get storage))))

(defun emit-native-range-store (storage)
  (cond ((null storage) (wasm-byte #x1a))
        ((integerp storage)
         (wasm-gc #x1c) (wasm-gc #x1b) (wasm-byte #x21) (wasm-u32 storage))
        ((eq (svref storage 4) :cell)
         (wasm-byte #xac) (wasm-byte #x21) (wasm-u32 (svref storage 0)))
        (t (wasm-byte #xac) (wasm-integer 1) (wasm-null) (emit-native-integer-flow-store storage))))

(defun emit-native-float-sign (negate)
  ;; Both packet formats hold f64 bits. Change only the sign, including
  ;; signed zero, after the source has rounded to its actual precision.
  (wasm-byte #x42) (wasm-s64 (if negate -9223372036854775808 #x7fffffffffffffff))
  (wasm-byte (if negate #x85 #x83)))

(defun emit-native-float-argument (opcode single combine last)
  ;; Consume the next i64 packet above the running prefix. FLOAT-BINARY
  ;; divides at the actual precision. Other single operations round the
  ;; f64 result after each step. The final result is again an i64 packet.
  (wasm-byte #xbf)
  (if (and single (= opcode 3))
      (progn
        (wasm-byte #xb6)
        (when combine (wasm-byte #x95))
        (when last (wasm-byte #xbb)))
      (when combine
        (wasm-byte (+ #xa0 opcode))
        (when single (wasm-byte #xb6) (wasm-byte #xbb))))
  (when last (wasm-byte #xbd)))

(defun emit-native-span-grant (index bound step comparison cost refs slots marker &optional keep-last integer)
  ;; The same grant checks the branch, post-latch endpoint, live sites,
  ;; and total nonservicing work for integer and packed array spans.
  (flet ((boxed (x)
           (if (integerp x) (wasm-local x)
               (progn (wasm-integer (second x)) (wasm-gc #x1c) (wasm-gc #x1b)))))
    (let ((negate (and (consp step) (eq (first step) :negate))))
      (emit-native-range-input index)
      (boxed bound) (boxed (if negate (second step) step))
      (wasm-local 0)
      (if *wasm-location-builder*
          (progn (wasm-byte #x41) (setf (car marker) (wasm-byte #x80)) (wasm-byte 0))
          (wasm-integer -1))
      (wasm-integer slots)
      (wasm-integer (+ cost (if (member comparison '(> >=)) 256 0)
                       (if (member comparison '(<= >=)) 512 0)
                       (if negate 1024 0) (if keep-last 2048 0) (if refs (if integer 8192 4096) 0)))
      (wasm-call "native-packed-loop-limit"))))

(defun native-span-sums (outputs counter update steps)
  ;; A carried sum changes by one checked i31 term each iteration.
  ;; Distinguish S - term from term - S, which can oscillate.
  (let ((sums nil))
    (dolist (output outputs sums)
      (let ((x (car output)) (op (cdr output)))
        (when (and (member op steps) (member (first op) '(+ -)))
          (let ((term (cond ((eq x (second op)) (third op))
                            ((and (eq (first op) '+) (eq x (third op))) (second op)))))
            (when (or (integerp term) (eq term counter) (eq term update))
              (push (list op x term) sums))))))))

(defun emit-native-integer-span (details base record marker literals)
  ;; Speculate only on fresh private integer locals. A failed operation
  ;; commits the earlier complete iterations, then the untouched ordinary
  ;; header and body handle the first out-of-domain input or promotion.
  (destructuring-bind (kind index bound step comparison cost refs counter update
                       inputs steps outputs guards safe clear keep-last wide) details
    (declare (ignore kind))
    (let* ((cursor base) (stride (+ base 1)) (remaining (+ base 2)) (initial (+ base 3))
           (after (+ base 4)) (cleared (+ base 5))
           (size (+ (length inputs) (length steps)))
           (start (if wide (+ base 6 size) (+ base 5))) (scratch (+ start size))
           (conditional (and (not clear) (loop for pair in wide when (eq (cdr pair) :ieee)
                                              append (rest (car pair)))))
           (slots (list (cons counter cursor) (cons update after)))
           (sums (and wide (native-span-sums outputs counter update steps)))
           (checked (remove-if (lambda (item)
                                 (or (not (member (first item) '(+ - * ash)))
                                     (member item safe) (assoc item sums))) steps))
           (indexed (or (some (lambda (op) (or (member counter op) (member update op))) steps)
                        (some (lambda (out) (or (eq (cdr out) counter) (eq (cdr out) update))) outputs))))
      (loop for item in (append (mapcar #'car inputs) steps) for slot from start
            do (push (cons item slot) slots))
      (labels ((put (i) (wasm-byte #x21) (wasm-u32 i))
               (tee (i) (wasm-byte #x22) (wasm-u32 i))
               (miss (&optional (level 0)) (wasm-byte #x0d) (wasm-u32 level))
               (slot (x) (cdr (assoc x slots)))
               (bits (x) (wasm-byte #x42) (wasm-s64 x))
               (get-int (x)
                 (if (integerp x)
                     (if wide (bits x) (wasm-integer x))
                     (progn (wasm-local (slot x))
                            (when (and wide (< (slot x) start)) (wasm-byte #xac)))))
               (tier (x)
                 ;; Each bit is 1 for an immediate, 0 for a wide integer.
                 ;; The checked cursor and integer literals are immediate.
                 (and (not (integerp x)) (>= (slot x) start) (- (slot x) size)))
               (in-range (var)
                 (wasm-local var) (bits 1073741824) (wasm-byte #x7c)
                 (bits 2147483647) (wasm-byte #x58))
               (join-tiers (args)
                 (dolist (x args)
                   (when (tier x) (wasm-local (tier x)) (wasm-byte #x71))))
               (decode (source var tag level)
                 (wasm-local source) (wasm-integer 1) (wasm-call "native-float-source")
                 (tee tag) (wasm-byte #x45) (miss level) (put var)
                 (wasm-local tag) (wasm-integer 1) (wasm-byte #x46) (put tag))
               (load-wide (storage var tag)
                 (cond
                   ((integerp storage) (decode storage var tag 0))
                   ((eq (svref storage 4) :cell)
                    (wasm-local (svref storage 0)) (put var) (in-range var) (put tag))
                   (t
                    (wasm-local (svref storage 0)) (wasm-byte #x04) (wasm-byte #x40)
                    (wasm-local (svref storage 0)) (wasm-integer 2) (wasm-byte #x4b) (miss 1)
                    (wasm-local (svref storage 3)) (wasm-byte #xd1) (wasm-byte #x45) (miss 1)
                    (wasm-local (svref storage 2)) (put var)
                    (wasm-local (svref storage 0)) (wasm-integer 1) (wasm-byte #x46)
                    (in-range var) (wasm-byte #x71) (put tag)
                    (wasm-byte #x05) (decode (svref storage 3) var tag 1) (wasm-byte #x0b))))
               (store-wide (storage tag)
                 (if (and (not (integerp storage)) (eq (svref storage 4) :cell))
                     (put (svref storage 0))
                     (progn
                       (wasm-integer 2) (wasm-local tag) (wasm-byte #x6b) (wasm-null)
                       (if (integerp storage)
                           (progn (wasm-call "native-integer-flow-box") (put storage))
                           (emit-native-integer-flow-store storage)))))
               (magnitude (x)
                 (get-int x) (get-int x) (bits 63) (wasm-byte #x87) (wasm-byte #x85)
                 (get-int x) (bits 63) (wasm-byte #x87) (wasm-byte #x7d))
               (wide-step (item a b name target check)
                 (get-int b) (wasm-byte (ecase name (+ #x7c) (- #x7d) (* #x7e)))
                 (put target)
                 (when check
                   (if (eq name '*)
                       ;; Unsigned magnitudes include ABS(MIN-I64). Only
                       ;; negative products may reach that magnitude.
                       (progn
                         (get-int b) (wasm-byte #x50) (wasm-byte #x45) (wasm-byte #x04) (wasm-byte #x40)
                         (magnitude a) (bits 9223372036854775807)
                         (get-int a) (get-int b) (wasm-byte #x85) (bits 63) (wasm-byte #x87) (wasm-byte #x7d)
                         (magnitude b) (wasm-byte #x80) (wasm-byte #x56) (miss 2) (wasm-byte #x0b))
                       (progn
                         ;; An overflowing sum differs in sign from both
                         ;; operands. A difference also needs opposite signs.
                         (get-int a) (wasm-local target) (wasm-byte #x85)
                         (get-int b) (if (eq name '+) (wasm-local target) (get-int a)) (wasm-byte #x85)
                         (wasm-byte #x83) (bits 0) (wasm-byte #x53) (miss 1))))
                 (let ((mode (cdr (assoc item wide))))
                   (if (eq mode :boxed)
                       (wasm-integer 0)
                       (progn (in-range target)
                              (unless (eq mode :canonical) (join-tiers (cdr item)))))
                   (put (tier item))))
               (debit (reset)
                 (wasm-local initial) (wasm-integer cost) (wasm-byte #x6c)
                 (wasm-call (if reset "native-packed-loop-complete" "native-work-complete")))
               (invert () (wasm-integer -1) (wasm-byte #x73))
               (unbox (i level)
                 (wasm-local i) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (miss level)
                 (wasm-local i) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d))
               (narrow (i level)
                 (in-range i) (wasm-byte #x45) (miss level)
                 (wasm-local i) (wasm-byte #xa7)))
        (wasm-byte #x02) (wasm-byte #x40)
        ;; A wide or mixed state can persist for many iterations. Decline
        ;; cheaply before asking the scheduler, and retry after demotion.
        (dolist (item inputs)
          (let ((storage (cdr item)) (var (slot (car item))) (type (cdr (assoc (car item) guards))))
            (cond (wide (load-wide storage var (tier (car item))))
                  ((integerp storage) (unbox storage 0))
                  ((eq (svref storage 4) :cell) (narrow (svref storage 0) 0))
                  (t
                   (wasm-local (svref storage 0)) (wasm-byte #x04) (wasm-byte #x7f)
                   (wasm-local (svref storage 0)) (wasm-integer 1) (wasm-byte #x47) (miss 1)
                   (wasm-local (svref storage 3)) (wasm-byte #xd1) (wasm-byte #x45) (miss 1)
                   (narrow (svref storage 2) 1) (wasm-byte #x05)
                   (unbox (svref storage 3) 1) (wasm-byte #x0b)))
            (unless wide (put var))
            (when type
              (wasm-local var)
              (unless (zerop (second type)) (wasm-integer (second type)) (wasm-byte #x6b))
              (wasm-integer (- (third type) (second type))) (wasm-byte #x4b) (miss))))
        (emit-native-span-grant index bound step comparison cost refs literals marker keep-last t)
        (tee remaining) (wasm-byte #x45) (miss) (put stride) (put cursor)
        (wasm-local remaining) (put initial)
        ;; The distance to the closer i64 endpoint is MAX minus S
        ;; (or minus its complement for S < 0). The positive grant
        ;; count times 2^30 bounds every partial displacement, so a
        ;; negative sum here indicates insufficient headroom.
        (dolist (sum sums)
          (unless (member (first sum) safe)
            (get-int (second sum)) (get-int (second sum)) (bits 63) (wasm-byte #x87) (wasm-byte #x85)
            (wasm-local initial) (wasm-byte #xad) (bits 30) (wasm-byte #x86) (wasm-byte #x7c)
            (bits 0) (wasm-byte #x53) (miss)))
        (when conditional (wasm-integer 1) (put cleared))
        (when checked (wasm-byte #x02) (wasm-byte #x40))
        (wasm-byte #x03) (wasm-byte #x40)
        (when indexed (wasm-local cursor) (wasm-local stride) (wasm-byte #x6a) (put after))
        (dolist (item steps)
          (destructuring-bind (name a &optional b) item
            (let ((checked (member item checked)) (target (slot item)))
              (get-int a)
              (if wide
                  (wide-step item a b name target checked)
                  (progn
                    (case name
                      ((+ -)
                       (get-int b) (wasm-byte (if (eq name '+) #x6a #x6b))
                       ;; The sum or difference of two signed i31s fits i32.
                       (when checked
                         (tee target) (wasm-integer 1073741824) (wasm-byte #x6a)
                         (wasm-integer 0) (wasm-byte #x48) (miss 1) (wasm-local target)))
                      ((* ash)
                       (cond ((and (eq name '*) (not checked))
                              (get-int b) (wasm-byte #x6c))
                             (t
                              (wasm-byte #xac)
                              (if (eq name '*)
                                  (progn (get-int b) (wasm-byte #xac) (wasm-byte #x7e))
                                  (progn (wasm-byte #x42) (wasm-s64 (abs b))
                                         (wasm-byte (if (minusp b) #x87 #x86))))
                              (if checked (progn (put scratch) (narrow scratch 1)) (wasm-byte #xa7)))))
                      (lognot (invert))
                      (t
                       ;; All sign-extended bitwise results are again signed i31.
                       (when (member name '(logandc1 logior lognor logorc2)) (invert))
                       (get-int b)
                       (when (member name '(logandc2 logior lognor logorc1)) (invert))
                       (wasm-byte (ecase name
                                    ((logand lognand logandc1 logandc2) #x71)
                                    ((logior lognor logorc1 logorc2) #x71)
                                    ((logxor logeqv) #x73)))
                       (when (member name '(lognand logior logorc1 logorc2 logeqv)) (invert))))
                    (put target))))))
        ;; Every read has already been resolved to its source-order SSA
        ;; observation. Snapshot all right-hand sides before any write.
        (when conditional (wasm-local cleared) (join-tiers conditional) (put cleared))
        (dolist (output outputs)
          (get-int (cdr output))
          (when wide
            (let ((from (tier (cdr output))))
              (if from (wasm-local from) (wasm-integer 1)))))
        (dolist (output (reverse outputs))
          (when wide (put (tier (car output))))
          (put (slot (car output))))
        (when indexed (wasm-local after) (put cursor))
        (wasm-local remaining) (wasm-integer 1) (wasm-byte #x6b) (tee remaining)
        (miss) (wasm-byte #x0b)
        (when checked
          (wasm-byte #x0b)
          (wasm-local initial) (wasm-local remaining) (wasm-byte #x6b)
          (tee initial) (wasm-byte #x45) (miss))
        (if conditional
            (progn (wasm-local cleared) (wasm-byte #x04) (wasm-byte #x40)
                   (debit nil) (wasm-byte #x05) (debit t) (wasm-byte #x0b))
            (debit clear))
        (dolist (output outputs)
          (let ((storage (cdr (assoc (car output) inputs))))
            (get-int (car output))
            (if wide (store-wide storage (tier (car output))) (emit-native-range-store storage))))
        (wasm-local cursor)
        ;; The grant proves both endpoints signed i31, so their difference
        ;; also fits i32. A dead cursor needs only this final advancement.
        (unless indexed (wasm-local initial) (wasm-local stride) (wasm-byte #x6c) (wasm-byte #x6a))
        (when (and record (svref record 8)) (tee (svref record 6)))
        (emit-native-range-store index)
        ;; Only a nonempty prefix reaches this point. A full grant can
        ;; retry directly. A partial grant must resume the failing step.
        (if checked (progn (wasm-local remaining) (wasm-byte #x45) (miss 1))
            (progn (wasm-byte #x0c) (wasm-u32 1)))
        (wasm-byte #x0b)
        (list (list (- (if wide start scratch) base) #x7f) (list (if wide size 1) #x7e))))))

;; Plan only compiler-owned, source-ordered spans. Bind private locals after
;; the ordinary packets have their final indices. An integer can decline
;; before the first store of an iteration. No operation in the inner loop
;; can signal, allocate or call back into the runtime.
(defun emit-native-lane-span (details base record slots marker &optional scalar-only)
  (destructuring-bind (precision index bound step comparison cost refs arrays offsets operands steps outputs
                       guarded clear) details
    (let ((addresses nil) (single (= precision 3)) (integer (= precision 2)))
      (dolist (op steps)
        (when (member (first op) '(:read :write))
          (pushnew (cons (second op) (third op)) addresses :test #'equal)))
      (let* ((cursor (if integer (1+ base) base)) (stride (+ cursor 1))
             (remaining (+ cursor 2)) (units (+ cursor 3)) (last (+ cursor 4))
             (extent (+ cursor 5)) (displacement (+ cursor 6))
             (factors (+ cursor 7)) (delta (+ factors (length arrays))) (positions (+ delta (length offsets)))
             (shifts (+ positions (length addresses))) (layouts (+ shifts (length addresses)))
             (bits (if integer (+ layouts (* 4 (length arrays))) shifts)) (next (+ bits (length operands)))
             (blocks (+ next (count-if-not (lambda (op) (member (first op) '(:write < > <= >= = /=))) steps)))
             (identity (+ blocks (length arrays)))
             (scratch (1+ identity)) (masks (+ 2 identity))
             (stores (and integer (member :write steps :key #'first)))
             (saved nil)
             (down (member comparison '(> >=)))
             (vectorize (and integer (not scalar-only)
                             (not (assoc '* steps))
                             (notany (lambda (line) (< (1+ (third line)) (second line))) arrays)
                             (or (not (and (consp step) (eq (first step) :constant)))
                                 (= (second step) (if down -1 1)))))
             (registers (+ masks (length addresses)))
             (extra (if vectorize (+ (length operands) (length steps)) 0)))
        (labels ((put (i) (wasm-byte #x21) (wasm-u32 i))
                 (tee (i) (wasm-byte #x22) (wasm-u32 i))
                 (miss () (wasm-byte #x0d) (wasm-u32 0))
                 (decline () (wasm-byte #x0d) (wasm-u32 1))
                 (wide (n) (wasm-byte #x42) (wasm-s64 n))
                 (layout (a) (+ layouts (* 4 a)))
                 (i31 (source)
                   (wasm-local source) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (miss)
                   (wasm-local source) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d))
                 (logical (i j)
                   (wasm-local i)
                   (unless (equal (nth j offsets) '(:constant 0))
                     (wasm-local (+ delta j)) (wasm-byte #x6a)))
                 (simd (code &optional lane)
                   (wasm-byte #xfd) (wasm-u32 code) (when lane (wasm-byte lane)))
                 (address (a k)
                   (wasm-local (+ blocks a)) (wasm-local (+ positions k))
                   (if integer
                       (progn (wasm-integer 7) (wasm-local (layout a)) (wasm-byte #x6b))
                       (wasm-integer (if single 2 1)))
                   (wasm-byte #x76))
                 (permute (k) (wasm-local (+ masks k)) (simd #x0e))
                 (lane (a k) (address a k) (wasm-gc #x0b 5) (permute k))
                 (number (x) (wasm-local (+ bits x)) (wasm-byte #xbf))
                 (strided (line) (< (1+ (third line)) (second line)))
                 (fixed (source)
                   (cond ((null source) (wasm-null))
                         ((integerp source) (wasm-local source))
                         (t (wasm-integer (second source)) (wasm-gc #x1c) (wasm-gc #x1b))))
                 (backing (line a)
                   (wasm-local (first line))
                   (wasm-integer (+ precision (* 8 (second line)) (* 32 (third line))))
                   (fixed (fourth line)) (fixed (fifth line)) (wasm-call "native-packed-loop-data")
                   (if integer
                       (let ((slot (layout a)))
                         (put (+ slot 2)) (put (1+ slot)) (put slot)
                         ;; Replace padding bits as well as payload on every store.
                         (when (find a stores :key #'second)
                           (wasm-integer -1) (wasm-integer 32)
                           (wasm-integer 1) (wasm-local slot) (wasm-byte #x74)
                           (wasm-byte #x6b) (wasm-byte #x76) (put (+ slot 3))))
                       (dotimes (i 3) (wasm-byte #x1a)))
                   (tee extent) (wasm-byte #x45) (miss)
                   (if (strided line) (put (+ factors a)) (wasm-byte #x1a))
                   (put displacement)
                   (wasm-gc #x1a) (wasm-gc #x16 5) (put (+ blocks a)))
                 (integer-result (name a b)
                   ;; Both operands fit i31. Even their product is exact
                   ;; in i64. Bail before using a wider intermediate.
                   (if b
                       (progn
                         (wasm-local (+ bits a)) (wasm-local (+ bits b))
                         (wasm-byte (ecase name (+ #x7c) (- #x7d) (* #x7e))))
                       (if (eq name 'abs)
                           (progn
                             (wasm-local (+ bits a)) (wasm-local (+ bits a)) (wide 63)
                             (wasm-byte #x87) (tee next) (wasm-byte #x85)
                             (wasm-local next) (wasm-byte #x7d))
                           (progn (wide 0) (wasm-local (+ bits a)) (wasm-byte #x7d))))
                   (tee next) (wide 1073741824) (wasm-byte #x7c)
                   (wide 2147483647) (wasm-byte #x56) (decline)
                   (wasm-local next))
                 (integer-write (a k x)
                   ;; Check the whole write suffix, then commit in source
                   ;; order. Re-read the block for every aliased store.
                   (dolist (store stores)
                     (let ((slot (layout (second store))))
                       (wasm-local (+ bits (fourth store))) (wasm-byte #xa7)
                       (wasm-local (+ slot 2)) (wasm-byte #x6a)
                       (wasm-local (1+ slot)) (wasm-byte #x4b) (decline)))
                   (setq stores nil)
                   (address a k) (lane a k) (tee scratch)
                   ;; OLD xor ((OLD xor NEW) and MASK) preserves neighbors.
                   (wasm-local scratch) (simd #x1b 0) (tee extent) (wasm-local extent)
                   (wasm-local (+ bits x)) (wasm-byte #xa7)
                   (wasm-local (+ shifts k)) (wasm-byte #x74) (wasm-byte #x73)
                   (wasm-local (+ (layout a) 3)) (wasm-local (+ shifts k)) (wasm-byte #x74)
                   (wasm-byte #x71) (wasm-byte #x73)
                   (simd #x1c 0) (permute k) (wasm-gc #x0e 5)))
          (wasm-byte #x02) (wasm-byte #x40)
          (when integer (wasm-local base) (miss))
          (emit-native-span-grant index bound step comparison cost refs slots marker)
          (tee remaining) (wasm-byte #x45) (miss) (put stride) (put cursor)
          (wasm-local remaining) (wasm-integer cost) (wasm-byte #x6c) (put units)
          ;; The validated initial and post-latch counters are both i31.
          ;; Hence the difference fits signed i32 even for a negative step.
          (wasm-local cursor) (wasm-local remaining) (wasm-integer 1) (wasm-byte #x6b)
          (wasm-local stride) (wasm-byte #x6c) (wasm-byte #x6a) (put last)
          (loop for x in offsets for i from delta do
            (unless (equal x '(:constant 0))
              (if (and (consp x) (eq (first x) :constant))
                  (wasm-integer (second x))
                  (let ((source (if (consp x) (second x) x)))
                    (when (consp x) (wasm-integer 0))
                    (i31 source)
                    (when (consp x) (wasm-byte #x6b))))
              (put i)))
          ;; Each line can have a different rank, origin and physical stride,
          ;; even through the same owner. Both logical endpoints must fit
          ;; their axis before flattening. An i31 +/- one i31 cannot wrap.
          ;; A failed structural probe can suppress this entry only.
          (when integer (wasm-integer 1) (put base))
          (loop for line in arrays for a from 0 for factor from factors do
            (backing line a)
            (loop for pair in addresses for pos from positions when (= (car pair) a) do
              (logical last (cdr pair)) (wasm-local extent) (wasm-byte #x4f) (miss)
              (logical cursor (cdr pair)) (tee pos) (wasm-local extent) (wasm-byte #x4f) (miss)
              (wasm-local pos)
              (when (strided line) (wasm-local factor) (wasm-byte #x6c))
              (wasm-local displacement) (wasm-byte #x6a) (put pos))
            ;; Used strides are differences of two valid physical positions.
            ;; A singleton span never dereferences its post-latch position.
            (when (strided line)
              (wasm-local factor) (wasm-local stride) (wasm-byte #x6c) (put factor)))
          (when integer (wasm-integer 0) (put base))
          (loop for source in operands for target from bits do
            ;; Packets are compiler-owned. Require the exact status and
            ;; null boxed arm of a raw snapshot before selecting its bits.
            (when (simple-vector-p source)
              (wasm-local (svref source 0)) (wasm-integer 1) (wasm-byte #x4b) (miss)
              (wasm-local (svref source 0)) (wasm-local (svref source 3))
              (wasm-byte #xd1) (wasm-byte #x45) (wasm-byte #x71) (miss))
            (cond (integer
                   (if (consp source) (wide (second source)) (progn (i31 source) (wasm-byte #xac))))
                  ((and (consp source) (eq (first source) :i31))
                   (wasm-integer (second source))
                   (if (= (third source) 3)
                       (progn (wasm-byte #xb2) (wasm-byte #xbb))
                       (wasm-byte #xb7))
                   (wasm-byte #xbd))
                  ((and (consp source) (eq (first source) :object))
                   (emit-native-float-bits source (third source) nil))
                  (t
                   (emit-native-float-bits
                     (cond ((integerp source) (list :object source))
                           ((consp source) (second source))
                           (t (list :packet (svref source 2) (svref source 0) (svref source 3))))
                     precision t t)))
            (when (and single (simple-vector-p source))
              (wasm-byte #xbf) (wasm-byte #xb6) (wasm-byte #xbb) (wasm-byte #xbd))
            (put target))
          ;; XOR byte numbers 0..15 with the byte offset of the slot.
          ;; The resulting permutation is its own inverse, exchanging the
          ;; selected lane with lane zero without disturbing its neighbors.
          (when arrays
            (wasm-integer #x03020100) (simd #x11)
            (loop for lane from 1 to 3 do
              (wasm-integer (+ #x03020100 (* lane #x04040404))) (simd #x1c lane))
            (put identity))
          (when (or integer guarded) (wasm-byte #x02) (wasm-byte #x40))
          (wasm-byte #x03) (wasm-byte #x40)
          (when vectorize
            ;; Unit progress, identical slot size and a block boundary on
            ;; every line imply equal or disjoint physical blocks. Thus no
            ;; store aliases a DIFFERENT iteration of this block. Even for
            ;; overlap beyond it we reread every input at the next block.
            ;; A failed speculative slice transfers to the ordered scalar
            ;; loop with the current iteration still entirely untouched.
            (wasm-byte #x02) (wasm-byte #x40)
            (unless (and (consp step) (eq (first step) :constant))
              (wasm-local stride) (wasm-integer (if down -1 1)) (wasm-byte #x47) (miss))
            (loop for a from 1 below (length arrays) do
              (wasm-local (layout a)) (wasm-local layouts) (wasm-byte #x47) (miss))
            ;; DISPLACEMENT and EXTENT are now scratch for the block size
            ;; and shift. FACTORS is unused for contiguous accesses.
            (wasm-local remaining) (wasm-integer 128) (wasm-local layouts) (wasm-byte #x76)
            (tee displacement) (wasm-byte #x49) (miss)
            (wasm-local displacement) (wasm-integer 1) (wasm-byte #x6b) (put factors)
            (loop for pos from positions repeat (length addresses) do
              (wasm-local pos)
              (when down (wasm-integer -1) (wasm-byte #x73))
              (wasm-local factors) (wasm-byte #x71) (miss))
            (wasm-integer 1) (wasm-local layouts) (wasm-byte #x74) (put factors)
            (loop for source from bits for dst from registers repeat (length operands) do
              (wasm-local source) (wasm-byte #xa7) (simd #x11) (put dst))
            (loop for (name a b) in steps for dst from (+ registers (length operands)) do
              (case name
                (:read (address a (position (cons a b) addresses :test #'equal)) (wasm-gc #x0b 5)
                       (put (+ masks (position (cons a b) addresses :test #'equal))))
                (:write (wasm-integer 0) (simd #x11) (put dst))))
            ;; Four i32 lanes hold one subword each, ordered by bit offset
            ;; within their words. Read padding is masked and all destination
            ;; padding is replaced. No store can precede a later decline.
            (wasm-integer (if down 32 0)) (put extent)
            (wasm-byte #x03) (wasm-byte #x40)
            (when down (wasm-local extent) (wasm-local factors) (wasm-byte #x6b) (put extent))
            (labels ((reg (x) (wasm-local (+ registers x)))
                   (splat (a n) (wasm-local (+ (layout a) n)) (simd #x11))
                   (invert () (wasm-integer -1) (simd #x11) (simd #x51))
                   (masked (a)
                     ;; X and Y = (X or Y) xor (X xor Y).
                     (tee scratch) (splat a 1) (simd #x50)
                     (wasm-local scratch) (splat a 1) (simd #x51) (simd #x51))
                   (check ()
                     (put scratch)
                     (dotimes (k 4) (wasm-local scratch) (simd #x1b k) (decline))))
              (loop for tail on steps for dst from (+ registers (length operands)) do
                (destructuring-bind (op a &optional b x) (car tail)
                  (case op
                    (:read
                     (wasm-local (+ masks (position (cons a b) addresses :test #'equal)))
                     (wasm-local extent) (simd #xad) (masked a)
                     (splat a 2) (simd #x51)
                     (wasm-integer 0) (wasm-local (+ (layout a) 2)) (wasm-byte #x6b)
                     (simd #x11) (simd #xae) (put dst))
                    (:write
                     (reg x) (splat a 2) (simd #xae) (splat a 1) (simd #x50) (splat a 1) (simd #x51) (check)
                     (wasm-local dst) (reg x) (masked a)
                     (wasm-local extent) (simd #xab) (simd #x50) (put dst))
                    (t
                     ;; Sums and differences of i31s fit i32.
                     (reg a)
                     (ecase op
                       (+ (reg b) (simd #xae))
                       (- (reg b) (invert) (simd #xae)
                          (wasm-integer 1) (simd #x11) (simd #xae))
                       (:negate (invert) (wasm-integer 1) (simd #x11) (simd #xae))
                       (abs
                        (reg a) (wasm-integer 31) (simd #xad) (tee scratch)
                        (invert) (wasm-integer 1) (simd #x11) (simd #xae)
                        (simd #x51) (wasm-local scratch) (simd #xae)))
                     (put dst)
                     ;; A direct store checks a stronger range. All other
                     ;; intermediate results must fit before the next use.
                     (unless (and (eq (first (second tail)) :write) (= (fourth (second tail)) (- dst registers)))
                       (wasm-local dst) (wasm-integer 1073741824) (simd #x11)
                       (simd #xae) (wasm-integer 31) (simd #xad) (check)))))))
            (if down
                (wasm-local extent)
                (progn (wasm-local extent) (wasm-local factors) (wasm-byte #x6a)
                       (tee extent) (wasm-integer 32) (wasm-byte #x49)))
            (wasm-byte #x0d) (wasm-u32 0) (wasm-byte #x0b)
            (loop for (op a b) in steps for dst from (+ registers (length operands))
                  when (eq op :write) do
              (address a (position (cons a b) addresses :test #'equal))
              (wasm-local dst) (wasm-gc #x0e 5))
            (dolist (entry outputs)
              (when (eq (second entry) :integer)
                (wasm-local (+ registers (third entry))) (simd #x1b (if down 0 3))
                (emit-native-range-store (first entry))))
            (loop for pos from positions repeat (length addresses) do
              (wasm-local pos) (wasm-local displacement) (wasm-byte (if down #x6b #x6a)) (put pos))
            (wasm-local remaining) (wasm-local displacement) (wasm-byte #x6b) (tee remaining)
            (wasm-byte #x0d) (wasm-u32 1)
            (wasm-byte #x0c) (wasm-u32 2) (wasm-byte #x0b))
          (dotimes (k (length addresses))
            (wasm-local identity) (wasm-local (+ positions k))
            (when integer
              ;; Only the low seven bits are needed. Wasm masks the
              ;; subword shifts to five bits automatically.
              (wasm-local (layout (car (nth k addresses)))) (wasm-byte #x74)
              (tee (+ shifts k)) (wasm-integer 5) (wasm-byte #x76))
            (wasm-integer (if (or single integer) 3 1)) (wasm-byte #x71)
            (wasm-integer (if (or single integer) #x04040404 #x08080808)) (wasm-byte #x6c)
            (simd #x11) (simd #x51) (put (+ masks k)))
          (dolist (op steps)
            (destructuring-bind (name a &optional b x) op
              (case name
                ((:read :write)
                 (let* ((k (position (cons a b) addresses :test #'equal))
                        (earlier (assoc k saved)))
                   (cond
                     ((and integer (eq name :write)) (integer-write a k x))
                     ((eq name :write)
                      ;; Distinct headers, views and subscripts may alias.
                      ;; Reload even for a read-modify-write of the same block.
                      (setq saved nil)
                      (address a k) (lane a k)
                      (if single
                          (progn (number x) (wasm-byte #xb6) (wasm-byte #xbc))
                          (progn (wasm-local (+ bits x)) (wasm-byte #xa7)))
                      (simd #x1c 0)
                      (unless single
                        (wasm-local (+ bits x)) (wasm-byte #x42) (wasm-s64 32) (wasm-byte #x87)
                        (wasm-byte #xa7) (simd #x1c 1))
                      (permute k) (wasm-gc #x0e 5))
                     (earlier (wasm-local (cdr earlier)))
                     (integer
                      (push (cons k next) saved)
                      (lane a k) (simd #x1b 0) (wasm-local (+ shifts k)) (wasm-byte #x76)
                      (let ((slot (layout a)))
                        (wasm-local (1+ slot)) (wasm-byte #x71)
                        (wasm-local (+ slot 2)) (wasm-byte #x73)
                        (wasm-local (+ slot 2)) (wasm-byte #x6b) (wasm-byte #xac)))
                     (t
                      (push (cons k next) saved)
                      (lane a k)
                      (unless single (tee scratch))
                      (simd #x1b 0)
                      (if single
                          (progn (wasm-byte #xbe) (wasm-byte #xbb) (wasm-byte #xbd))
                          (progn
                            (wasm-byte #xad) (wasm-local scratch) (simd #x1b 1) (wasm-byte #xad)
                            (wasm-byte #x42) (wasm-s64 32) (wasm-byte #x86) (wasm-byte #x84)))))))
                ((< > <= >= = /=)
                 ;; COMPARE-REALS-TAGGED returns GT minus LT. Inclusive
                 ;; comparisons complement strict ones even for unordered
                 ;; values. Numeric equality instead uses IEEE equality.
                 (number a) (number b)
                 (wasm-byte (ecase name ((< >=) #x63) ((> <=) #x64) ((= /=) #x61)))
                 (when (member name '(< > =)) (wasm-byte #x45))
                 (decline))
                ((:negate abs)
                 (if integer (integer-result name a b)
                     (progn (wasm-local (+ bits a)) (emit-native-float-sign (eq name :negate)))))
                (otherwise
                 (if integer (integer-result name a b)
                   (let ((opcode (if (eq name :reciprocal) 3 (position name '(+ - * /)))))
                   (if b
                       (progn (wasm-local (+ bits a)) (emit-native-float-argument opcode single nil nil))
                       (progn (wasm-integer 1) (wasm-byte (if single #xb2 #xb7))))
                   (wasm-local (+ bits (or b a)))
                   (emit-native-float-argument opcode single t t)))))
              (unless (member name '(:write < > <= >= = /=)) (put next) (incf next))))
          ;; Snapshot all RHS values before publishing any backedge move.
          ;; A failed guard has changed only speculative temporaries.
          (dolist (entry outputs) (when (fourth entry) (wasm-local (+ bits (third entry)))))
          (dolist (entry (reverse outputs)) (when (fourth entry) (put (+ bits (fourth entry)))))
          ;; Publish only a completed iteration, never a speculative read.
          (when integer
            (dolist (entry outputs)
              (when (eq (second entry) :integer)
                (wasm-local (+ bits (third entry))) (wasm-byte #xa7)
                (emit-native-range-store (first entry)))))
          (loop for pair in addresses for pos from positions for a = (car pair) do
            (wasm-local pos) (wasm-local (if (strided (nth a arrays)) (+ factors a) stride))
            (wasm-byte #x6a) (put pos))
          (wasm-local remaining) (wasm-integer 1) (wasm-byte #x6b) (tee remaining)
          (wasm-byte #x0d) (wasm-u32 0) (wasm-byte #x0b)
          (when (or integer guarded)
            (wasm-byte #x0b)
            ;; Exclude every uncommitted iteration from the exact debit
            ;; and post-latch cursor. A zero prefix leaves all state alone.
            (wasm-local units) (wasm-local remaining) (wasm-integer cost) (wasm-byte #x6c)
            (wasm-byte #x6b) (tee units) (wasm-byte #x45) (miss)
            (wasm-local last) (wasm-local remaining) (wasm-local stride) (wasm-byte #x6c)
            (wasm-byte #x6b) (put last))
          ;; There is no service between the grant and its exact debit.
          ;; Publish the final body's cells and post-latch cursor. The
          ;; ordinary header then selects its own site, branch and exit.
          (wasm-local units) (wasm-call (if clear "native-packed-loop-complete" "native-work-complete"))
          (dolist (output outputs)
            (destructuring-bind (storage kind id state) output
              (ecase kind
                (:index (logical last id) (emit-native-range-store storage))
                (:integer)
                (:float
                 (wasm-local (+ bits (or state id)))
                 (if (integerp storage)
                     (progn (wasm-integer precision) (wasm-null) (wasm-integer precision)
                            (wasm-call "native-scalar-box") (put storage))
                     (progn (wasm-integer 1) (wasm-null) (emit-native-integer-flow-store storage)))))))
          (wasm-local last) (wasm-local stride) (wasm-byte #x6a)
          (when (and record (svref record 8)) (tee (svref record 6)))
          (emit-native-range-store index)
          (wasm-byte #x0b)
          (list* (list (- bits base) #x7f) (list (- blocks bits) #x7e)
                 (when arrays (list (list (length arrays) #x63 5)
                                    (list (+ 2 (length addresses) extra) #x7b)))))))))

(defun native-range-literal-slots (names)
  ;; Reserve one-based bytes in the actual EQ bank, including duplicate
  ;; references. Publish new names only if the entire trial is accepted.
  (let ((slots 0) (pending nil) (next (length *wasm-literals*)))
    (dolist (name names)
      (let ((slot (or (gethash name *wasm-literal-index*) (cdr (assoc name pending))
                      (progn (push (cons name next) pending) (prog1 next (incf next))))))
        (when (>= slot 255) (return-from native-range-literal-slots nil))
        (setq slots (+ (ash slots 8) slot 1))))
    (values (if (logbitp 31 slots) (- slots #x100000000) slots) (nreverse pending))))

(defun commit-native-range-literals (pending)
  (dolist (entry pending)
    (let ((name (car entry)))
      (setf (gethash name *wasm-literal-index*) (vector-push-extend name *wasm-literals*)))))

(defun native-lane-locals (ranges base)
  ;; Price the emitted bytes before coloring and import pruning. Reserve
  ;; room for the packed type prefix, the five possible imports with
  ;; signatures and the local declarations. The fallback keeps its shared
  ;; numeric entries instead of cloning their scalar expansions as well.
  (let* ((policy (hir-function-optimization-policy *wasm-current-function*))
         (speed (logand policy 3)) (space (logand 3 (ash policy -2)))
         (budget (if (> speed space) 2560 1408)) (locals nil))
    (dolist (entry ranges)
      (when (eq (second entry) :lanes)
        (let* ((details (third entry)) (refs (seventh details))
               (record (and *wasm-vector-snapshot-prefixes*
                            (gethash (first entry) *wasm-vector-snapshot-prefixes*))))
          (setf (cdr entry) nil)
          (when (and (>= budget 256) (<= base (- #xffffffff 256)) (<= (length refs) 4))
            (multiple-value-bind (slots pending) (native-range-literal-slots refs)
              (when slots
                (let* ((marker (list nil)) (groups nil) (counts (make-hash-table :test 'equal))
                       (body (let ((*wasm-import-counts* counts) (*wasm-last-local* nil))
                               (with-wasm-bytes
                                 (setq groups (if (eq (first details) :integer)
                                                  (emit-native-integer-span details base record marker slots)
                                                  (emit-native-lane-span details base record slots marker))))))
                       (price (+ 256 (length body))))
                  ;; A vector trial never costs the scalar loop its place.
                  (when (and (> price budget) (eql (first details) 2))
                    (clrhash counts)
                    (let ((*wasm-import-counts* counts) (*wasm-last-local* nil))
                      (setq body (with-wasm-bytes
                                   (setq groups (emit-native-lane-span details base record slots marker t)))
                            price (+ 256 (length body)))))
                  (when (<= price budget)
                    (decf budget price)
                    (commit-native-range-literals pending)
                    (maphash (lambda (name n) (incf (gethash name *wasm-import-counts* 0) n)) counts)
                    (unless (eq (first details) :integer)
                      (when (eighth details) (setq *wasm-object-types* t))
                      ;; Function plans can be reused after a failed emission.
                      ;; Publish raw literal operands only in this attempt.
                      (let ((copied nil))
                        (dolist (operand (tenth details))
                          (when (and (consp operand) (eq (first operand) :bits))
                            (unless copied
                              (setq *wasm-inline-constants* (copy-seq *wasm-inline-constants*) copied t))
                            (setf (native-value-slot *wasm-inline-constants* (fourth operand)) operand)))))
                    (setf (cdr entry) (list :lanes body (car marker) (and (eql (first details) 2) base)))
                    (dolist (group groups) (incf base (first group)) (push group locals))))))))))
    (values (nreverse locals) base)))

(defun emit-native-range (plan record declined)
  (when (eq (first plan) :lanes)
    (when *wasm-range-sites*
      (setf (car *wasm-range-sites*) (+ (length *wasm-bytes*) (third plan))))
    (wasm-append (second plan))
    (return-from emit-native-range nil))
  (destructuring-bind (index bound total step shift bias mode &optional transfer exits) plan
    (wasm-byte #x02) (wasm-byte #x40)
    (wasm-local declined) (wasm-byte #x0d) (wasm-u32 0)
    ;; Recheck the live owner before committing any grouped work. Reserve
    ;; two signed LEB bytes for the highest marker in the ordinary loop.
    (when *wasm-range-sites*
      (when exits (setf (fourth exits) *wasm-range-sites*))
      (wasm-local 0) (wasm-byte #x41)
      (setf (car *wasm-range-sites*) (wasm-byte #x80)) (wasm-byte 0)
      (wasm-call "native-sites-valid")
      (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0))
    (emit-native-range-input index)
    (emit-native-range-input total)
    (if (integerp bound)
        (progn (wasm-integer bound) (wasm-gc #x1c) (wasm-gc #x1b))
        (wasm-local (native-value-slot *wasm-locals* bound)))
    (if (integerp step)
        (progn (wasm-integer step) (wasm-integer shift))
        (destructuring-bind (source negate positive advance) step
          (flet ((delta ()
                   (when negate (wasm-integer 0))
                   (wasm-local source) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)
                   (when negate (wasm-byte #x6b))))
            (wasm-local source) (wasm-gc #x1a) (wasm-gc #x14 #x6c)
            (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0)
            (delta) (wasm-integer 0) (wasm-byte (if positive #x4c #x4e)) (wasm-byte #x0d) (wasm-u32 0)
            (delta) (wasm-integer shift)
            (when advance (delta) (wasm-byte #x6a))
            (when (eq bias :step) (delta)))))
    (unless (eq bias :step) (wasm-integer bias))
    (wasm-integer mode)
    (if transfer
        (destructuring-bind (array axes refs routes weights delta) transfer
          (wasm-local array)
          (flet ((coordinate (axis)
                   (cond ((null axis) (wasm-null)) ((consp axis) (wasm-literal (first axis))) (t (wasm-local axis)))))
            (coordinate (first axes))
            (if refs (wasm-local 0) (coordinate (second axes))))
          (multiple-value-bind (slots pending) (native-range-literal-slots refs)
            (commit-native-range-literals pending)
            (wasm-integer (if refs (or slots 0) delta)))
          (wasm-integer (if (logbitp 31 routes) (- routes #x100000000) routes))
          (wasm-integer weights)
          (wasm-call "native-transfer-range"))
        (wasm-call "native-i31-range"))
    ;; Retry a denied grant (0) after ordinary execution. A representation
    ;; miss (2) disables the prefix until fresh entry. Only 1 commits.
    (wasm-byte #x22) (wasm-u32 declined)
    (wasm-integer 1) (wasm-byte #x47) (wasm-byte #x0d) (wasm-u32 0)
    (emit-native-range-store total)
    (when (and record (svref record 8)) (wasm-byte #x22) (wasm-u32 (svref record 6)))
    (emit-native-range-store index)
    (wasm-integer 0) (wasm-byte #x21) (wasm-u32 declined)
    (wasm-byte #x0b)))

(defun patch-native-range-sites (sites &optional exits)
  ;; A final transfer takes the header exit instead of the second exit.
  ;; Equal detached source descriptions can have different marker numbers.
  ;; Wait for ordinary allocation. Only enable the prefix when both exits
  ;; actually got the same number. Guard it too, so a failed exit marker
  ;; sees the preceding test of its original path.
  (let ((guard (car sites)) (highest (cdr sites)))
    (when exits
      (let* ((ids (car *wasm-location-builder*)) (a (and ids (gethash (first exits) ids))))
        (when (and a (eql a (gethash (second exits) ids)))
          (setf (aref *wasm-bytes* (third exits)) 0)
          (setq highest (max highest a)))))
    ;; LOCATION-NUMBER caps the operand at 4096. Patch in place
    ;; to preserve every call relocation and branch.
    (setf (aref *wasm-bytes* guard) (logior #x80 (logand 127 highest))
          (aref *wasm-bytes* (1+ guard)) (ash highest -7))))

(defun emit-native-structured-region (blocks header &optional budget ranges declined)
  (declare (type list blocks) (type (or null simple-vector) header)
           (type simple-vector *wasm-structured-labels* *wasm-loop-regions*)
           (type (unsigned-byte 32) *wasm-control-depth*))
  ;; Outer labels stay open around the loop, so an exit branches directly to
  ;; its ordinary successor. Inside, HEADER names LOOP rather than BLOCK.
  (when (and (null header) *wasm-vector-snapshot-prefixes*
             *wasm-function-relocations* *wasm-import-counts*
             (not (or *wasm-debug* *wasm-dynamic-bindings* *compiler-bootstrapping*
                      *wasm-closed-worker-functions* *wasm-named-call-plan* *wasm-float-pairs*)))
    (let* ((policy (hir-function-optimization-policy *wasm-current-function*))
           (speed (logand policy 3)) (space (logand 3 (ash policy -2))))
      (when (and (plusp speed) (< space 3) (< (ash policy -4) 3))
        (setq budget (list (if (> speed space) 384 144))))))
  (dolist (block (reverse blocks))
    (unless (eq block header)
      (setf (svref *wasm-structured-labels* (the (unsigned-byte 32) (hir-block-id block))) *wasm-control-depth*)
      (wasm-byte #x02) (wasm-byte #x40) (incf *wasm-control-depth*)))
  (loop for tail on blocks for block = (car tail) for next = (cadr tail) do
    (unless (eq block header) (wasm-byte #x0b) (decf *wasm-control-depth*))
    (let ((region (svref *wasm-loop-regions* (the (unsigned-byte 32) (hir-block-id block)))))
     (if (and region (not (eq block header)))
        (multiple-value-bind (*wasm-loop-comparison-cache* bindings) (native-loop-comparison-caches region)
          (when *wasm-loop-hoists*
            (dolist (record (svref *wasm-loop-hoists* (the (unsigned-byte 32) (hir-block-id block))))
              (emit-native-hoisted-primitive record)))
          (dolist (binding bindings) (emit-native-comparison-cache binding))
          (let* ((record (and *wasm-vector-snapshot-prefixes*
                              (gethash block *wasm-vector-snapshot-prefixes*)))
                 (plan (cdr (assoc block ranges)))
                 (split (and record (not plan) (emit-native-i31-loop region record budget)))
                 (*wasm-range-sites* (and plan *wasm-location-builder* (cons nil 0)))
                 (*wasm-vector-snapshot-operations* (unless split *wasm-vector-snapshot-operations*)))
            (when (and record (not split)) (emit-native-vector-snapshot-prefix record))
            (when (and (eq (first plan) :lanes) (fourth plan))
              ;; Retry a declined layout on every new loop entry.
              (wasm-integer 0) (wasm-byte #x21) (wasm-u32 (fourth plan)))
            (when (and plan (not (eq (first plan) :lanes)))
              ;; Start declined pending the final marker check.
              (let ((exits (ninth plan)))
                (wasm-byte #x41)
                (if exits (setf (third exits) (wasm-byte 1)) (wasm-byte 0)))
              (wasm-byte #x21) (wasm-u32 declined))
            (setf (svref *wasm-structured-labels* (the (unsigned-byte 32) (hir-block-id block))) *wasm-control-depth*)
            (wasm-byte #x03) (wasm-byte #x40) (incf *wasm-control-depth*)
            (when plan (emit-native-range plan record declined))
            (emit-native-structured-region (svref region 3) block budget ranges declined)
            ;; An admitted path has no child loop. Even on exit the first
            ;; consumed test selects its site before any observation.
            (when (and *wasm-range-sites* (not (ninth plan)))
              (patch-native-range-sites *wasm-range-sites*)))
          (wasm-byte #x0b) (decf *wasm-control-depth*)
          ;; Every reachable path returned, exited, trapped or took a
          ;; backedge; there is no ordinary fallthrough from this region.
          (wasm-byte #x00))
        (progn
          (let* ((end (emit-native-block-operations block *wasm-loop-regions*)) (inputs (hir-instruction-inputs end))
                 (successors (hir-instruction-attributes end)) (target (first successors)))
            (ecase (hir-instruction-opcode end)
              (:unreachable (wasm-byte #x00))
              (:return (emit-native-return (first inputs) block) (when (or next header) (wasm-byte #x0f)))
              (:throw (emit-native-throw inputs))
              ((:jump :block-return)
               (if (and (eq (hir-instruction-opcode end) :block-return) (null target))
                   (emit-native-block-return inputs)
                   (emit-native-structured-jump target
                     (if (eq (hir-instruction-opcode end) :jump) (first inputs) (third inputs)) block next)))
              (:branch
               (let ((no (second successors)))
                 (if (eq target no)
                     (emit-native-structured-jump target nil block next)
                     (progn
                       (when (native-branch-polls-p block end *wasm-loop-regions*)
                         (wasm-call "native-poll"))
                       (emit-native-condition end (not (eq target next))
                         (native-structured-target-depth (if (eq target next) no target)))
                       (unless (or (eq target next) (eq no next))
                         (wasm-byte #x0c) (wasm-u32 (native-structured-target-depth no)))))))))))))
  (unless header
    (dolist (entry ranges)
      (let ((exits (ninth (cdr entry))))
        (when (and exits (fourth exits))
          (patch-native-range-sites (fourth exits) exits))))))

(defun native-optimize-packet-body (body mode)
  (ecase mode
    (:typed (native-optimize-typed-body body 2))
    (:ordinary (native-optimize-body body))))

(defun emit-native-function (function defer-optimization)
  (let ((*wasm-current-function* function) (*wasm-extra-i32-locals-p* nil)
        (*wasm-active-location* nil)
        (*wasm-location-builder*
          (when (and *wasm-location-builders* (gethash function *wasm-location-builders*))
            (setf (gethash function *wasm-location-builders*) (cons nil nil))))
        (*wasm-call-frame-locals* nil))
    (let* ((body (emit-native-function-body function))
           (plan (and *wasm-function-plans* (gethash function *wasm-function-plans*)))
           ;; Capture the local layout while this emission's bindings are live.
           ;; Disposable kernels and acyclic single-use entries can keep their
           ;; original bytes. Mixed local types require typed allocation.
           (mode (cond ((eq *compiler-bootstrapping* :image-kernels) nil)
                       ((or *wasm-extra-i32-locals-p* *wasm-call-frame-locals*
                            (and plan (or (plusp (svref plan 26)) (svref plan 27)))) :typed)
                       ((not (and *wasm-single-use-entry* (eq function (first *native-functions*))
                                  plan (svref plan 1))) :ordinary))))
      (when *wasm-direct-raw-bodies* (setf (gethash function *wasm-direct-raw-bodies*) body))
      (cond ((null mode) body)
            (defer-optimization mode)
            (t (native-optimize-packet-body body mode))))))

(defun native-loop-literals (blocks forward &optional (local-start 0) checked-entry)
  ;; Literal identity is stable for the lifetime of this function object.
  ;; Cache repeated operands and global *names*, never their live bindings.
  ;; Acyclic bodies must recover the prologue and local costs in static bytes;
  ;; loops also benefit from avoiding a lookup on every iteration.
  ;; All caches occupy frame slots from ENTRY, even before their first use.
  ;; Do not grow frames retained across potentially reentrant calls: caching
  ;; names used only after recursion still reduces the available stack depth.
  (unless (and (integerp local-start) (<= 0 local-start #xffffffff))
    (return-from native-loop-literals nil))
  (let ((seen (make-hash-table :test 'eq)) (literals nil))
    (dolist (block blocks)
      (let ((end (hir-block-terminator block)))
        (unless (or (member (hir-instruction-opcode end) '(:branch :jump :return :unreachable))
                    (and (eq (hir-instruction-opcode end) :block-return)
                         (hir-instruction-attributes end)))
          (return-from native-loop-literals nil)))
      (loop for instruction in (hir-block-instructions block)
            for opcode = (hir-instruction-opcode instruction)
            for removable = (native-removable-p instruction) do
        ;; Signaling helpers can reenter through Lisp condition handlers too.
        ;; Use the existing non-signaling proof and private packet operations;
        ;; a live global function/variable lookup supplies no such proof.
        (unless (or (and removable
                         (or (not (eq opcode :function-reference))
                             (not (native-value-slot *wasm-live-values*
                                    (hir-instruction-output instruction)))))
                    (member opcode '(:rest-argument :dynamic-rest-argument :values-list :cell-write :environment-restore))
                    (member instruction *wasm-tail-calls* :test #'eq)
                    ;; Direct workers strip this check; ordinary entries must
                    ;; retain their small checked wrapper outside the worker.
                    (and checked-entry (eq opcode :check-arguments)))
          (return-from native-loop-literals nil))
        (when (and (member opcode '(:constant :function-reference :global-read :global-write :dynamic-bind))
                   (or (not removable) (native-value-slot *wasm-live-values* (hir-instruction-output instruction))))
          (let ((value (first (hir-instruction-attributes instruction))))
            ;; Immediate literals bypass the cache in WASM-LITERAL. Giving
            ;; them cache slots adds unused prologue work and locals.
            (when (and value (not (and (integerp value) (<= -1073741824 value 1073741823))))
              (unless (gethash value seen) (push value literals))
              (incf (gethash value seen 0)))))))
    ;; Leaf/tail-only functions cannot accumulate these roots recursively.
    ;; Still bound the extra frame pressure to eight references, sharing a
    ;; 32-slot working allowance with the already planned locals. Rematerialize
    ;; cheap operands when that allowance is exhausted, including inside loops.
    (let* ((budget (min 8 (max 0 (- 32 local-start))))
           (limit (+ local-start (min budget (length literals)))))
      ;; A projected local index need not fit just because both addends do.
      ;; Unknown/out-of-format costs keep the ordinary uncached lowering.
      (when (> limit #xffffffff)
        (return-from native-loop-literals nil))
      (let* ((local-cost (1+ (wasm-u32-width limit)))
             (profitable (remove-if
               (lambda (literal)
                 (let* ((uses (gethash literal seen))
                        ;; Lower bounds include one-byte import/literal indices.
                        ;; T uses NATIVE-BOOLEAN rather than the literal bank.
                        (load-cost (if (eq literal t) 4 6))
                        (keep (if forward
                                  (> (* uses (- load-cost local-cost))
                                     (+ load-cost local-cost 2))
                                  (>= uses 2))))
                   ;; Price indices at the maximum possible cache/local slot,
                   ;; since coloring may reorder slots. Reserve two bytes.
                   (not keep)))
               (nreverse literals))))
        ;; Use the limited roots where they avoid the most rematerialization;
        ;; stable ordering gives equal-benefit literals their source order.
        (setq profitable (stable-sort profitable #'> :key
          (lambda (literal)
            (let ((load-cost (if (eq literal t) 4 6)))
              (- (* (gethash literal seen) (- load-cost local-cost))
                 load-cost local-cost 2)))))
        (subseq profitable 0 (min budget (length profitable)))))))

(defun native-loop-dominates-p (definition header query)
  (declare (type simple-vector definition header query))
  (when (eq definition header) (return-from native-loop-dominates-p nil))
  (when (eq definition (svref query 0)) (return-from native-loop-dominates-p t))
  (let* ((key (cons (hir-block-id definition) (hir-block-id header)))
         (cache (svref query 2)) (seen (svref query 3)))
    (declare (type hash-table cache) (type simple-vector seen))
    (multiple-value-bind (proof found) (gethash key cache)
      (when found (return-from native-loop-dominates-p proof)))
    (let ((epoch (incf (svref query 4))) (work (list (svref query 0))) (proof t))
      (declare (type (unsigned-byte 32) epoch) (type list work))
      (loop while work do
        (when (zerop (the (integer 0 65536) (svref query 5))) (setq proof nil) (return))
        (decf (svref query 5))
        (let* ((block (pop work)) (id (hir-block-id block)))
          (declare (type simple-vector block) (type (unsigned-byte 32) id))
          (unless (or (eq block definition) (= (the (unsigned-byte 32) (svref seen id)) epoch))
            (when (eq block header) (setq proof nil) (return))
            (setf (svref seen id) epoch)
            (dolist (target (hir-instruction-attributes (hir-block-terminator block))) (push target work)))))
      ;; Exhaustion supplies no proof; it does not establish non-dominance.
      (setf (gethash key cache) proof))))

(defun native-hoist-source (value header query)
  (declare (type simple-vector value header query))
  ;; A dominating definition has executed before this loop's prefix. Stop
  ;; there, preserving its established assertion; a body-only assertion
  ;; supplies no evidence for speculation before its own execution.
  (loop repeat 32 do
    (when (zerop (the (integer 0 65536) (svref query 5))) (return-from native-hoist-source nil))
    (decf (svref query 5))
    (let ((alias (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))))
      (when alias (setq value alias)))
    (let* ((producer (hir-value-producer value))
           (definition (native-value-slot (the simple-vector (svref query 1)) value)))
      (when (or (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant))
                (and definition (native-loop-dominates-p definition header query)))
        (return-from native-hoist-source value))
      (unless (and (%hir-instruction-p producer)
                   (or (eq (hir-instruction-opcode producer) :copy)
                       (and (eq (hir-instruction-opcode producer) :primary)
                            (native-value-slot *wasm-scalar-groups* (first (hir-instruction-inputs producer))))))
        (return-from native-hoist-source nil))
      (setq value (first (hir-instruction-inputs producer)))))
  nil)

(defun native-hoist-width (value)
  (declare (type simple-vector value))
  (let ((producer (hir-value-producer value)))
    (if (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant))
        (let ((literal (first (hir-instruction-attributes producer))))
          ;; A literal's actual target value supplies the proof, rather than
          ;; a potentially narrower assertion scoped to its original use.
          (and (integerp literal) (<= -9223372036854775808 literal 9223372036854775807)
               (1+ (integer-length literal))))
        (let ((width (native-type-integer-width (gethash value *wasm-inferred-types* t))))
          (and width (<= 1 width 64) width)))))

(defun native-hoist-type (value)
  (declare (type simple-vector value))
  (let ((producer (hir-value-producer value)))
    (if (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant))
        (hir-constant-type (first (hir-instruction-attributes producer)))
        (let ((type (gethash value *wasm-inferred-types* t)))
          (if (and (consp type) (eq (car type) 'values))
              (if (member (second type) lambda-list-keywords) t (second type)) type)))))

(defun native-hoist-immediate-result-p (instruction arguments)
  (declare (type simple-vector instruction) (type list arguments))
  (let* ((reference (hir-value-producer (second (hir-instruction-inputs instruction))))
         (name (and (%hir-instruction-p reference) (eq (hir-instruction-opcode reference) :function-reference)
                    (first (hir-instruction-attributes reference))))
         (type (and name (hir-inline-result-type name (mapcar #'native-hoist-type arguments))))
         (width (and type (native-type-integer-width type))))
    ;; This target representation is immediate and allocates no number object.
    ;; The result proof also excludes intermediate i64 overflow for these ops.
    (and width (<= 1 width 31))))

(defun native-plan-loop-hoists (function blocks structured)
  (declare (type simple-vector function) (type list blocks))
  (unless structured (return-from native-plan-loop-hoists nil))
  (let* ((regions (cdr structured)) (entry (hir-function-entry function))
         (owners (make-array (hir-function-block-count function) :initial-element nil))
         (parents (make-array (hir-function-block-count function) :initial-element nil))
         (definitions (native-value-table function))
         (query (vector entry definitions (make-hash-table :test 'equal)
                        (make-array (hir-function-block-count function) :initial-element 0) 0 65536))
         (fused (make-hash-table :test 'eq)) (hoists nil) (fuel 4096))
    (declare (type simple-vector regions owners parents definitions entry)
             (type (or null simple-vector) hoists) (type (integer 0 4096) fuel))
    (dotimes (id (length regions))
      (let ((region (svref regions id)))
        (when region
          (dolist (block (svref region 3))
            (let* ((next (hir-block-id block)) (child (svref regions next)))
              (declare (type (unsigned-byte 32) next))
              (if (and child (not (eq child region)))
                  (setf (svref parents next) (svref region 0))
                  (setf (svref owners next) (svref region 0))))))))
    (dolist (block blocks)
      (dolist (value (hir-block-parameters block)) (setf (native-value-slot definitions value) block))
      (dolist (instruction (hir-block-instructions block))
        (when (hir-instruction-output instruction)
          (setf (native-value-slot definitions (hir-instruction-output instruction)) block))))
    (when *wasm-branch-tests*
      (maphash (lambda (end test)
        (when (and (second test)
                   (not (eq (first (hir-instruction-attributes end)) (second (hir-instruction-attributes end)))))
          (setf (gethash (second test) fused) t))) *wasm-branch-tests*))
    (dolist (block blocks)
      (let ((header (svref owners (the (unsigned-byte 32) (hir-block-id block)))))
        (when header
          (dolist (instruction (hir-block-instructions block))
            (let* ((output (hir-instruction-output instruction))
                   (capture (and (eq (hir-instruction-opcode instruction) :capture)
                                 (< (hir-function-debug-level function) 2)
                                 (eq (hir-value-type output) t)
                                 (not (eq (hir-value-kind output) :multiple))))
                   (kind (if capture :capture
                             (and (eq (hir-instruction-opcode instruction) :call)
                                  (gethash instruction *wasm-inline-simple-calls*)))))
              (when (and kind
                         (not (and *wasm-proven-integer-arithmetic*
                                   (gethash instruction *wasm-proven-integer-arithmetic*)))
                         (or (and (integerp kind) (or (<= #x50 kind #x59) (member kind '(#x7c #x7d #x7e #x83 #x84 #x85))))
                                  (member kind '(:eq :null :consp :simple-vector-p :vectorp :stringp :symbolp :integerp :characterp :evenp :oddp :capture)))
                         (or capture (native-value-slot *wasm-scalar-groups* output))
                         (or (native-value-slot *wasm-live-values* output) (gethash instruction fused))
                         (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output))))
                ;; Try each containing loop from inside outward. A failed outer
                ;; proof keeps the already established inner placement.
                (loop repeat 16 for target = header then (svref parents (the (unsigned-byte 32) (hir-block-id target)))
                      while (and target (not (eq target entry))) do
                  (when (zerop fuel) (return-from native-plan-loop-hoists hoists))
                  (decf fuel)
                  (let ((arguments nil) (widths nil) (valid t)
                        (numeric (or (integerp kind) (member kind '(:evenp :oddp)))))
                    (dolist (input (cddr (hir-instruction-inputs instruction)))
                      (let ((operand (native-hoist-source input target query)))
                        (unless operand (setq valid nil) (return))
                        (push operand arguments)
                        (when numeric
                          (let ((width (native-hoist-width operand)))
                            (unless width (setq valid nil) (return)) (push width widths)))))
                    (when (and valid (integerp kind) (>= kind #x60))
                      (unless (native-hoist-immediate-result-p instruction (reverse arguments)) (setq valid nil)))
                    (unless valid (return))
                    (unless hoists (setq hoists (native-value-table function)))
                    ;; Original instruction, canonical plan, available operands,
                    ;; independently proven widths, and destination loop header.
                    (setf (native-value-slot hoists output)
                      (let ((operands (nreverse arguments)))
                        (vector instruction kind operands (nreverse widths) target
                          (remove-if (lambda (value)
                            (let ((producer (hir-value-producer value)))
                              (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant)))) operands)
                          ;; Fused tests have a proven single-use suffix. Keep
                          ;; their cached condition raw when no Lisp value is live.
                          (and (gethash instruction fused)
                               (not (native-value-slot *wasm-live-values* output))))))))))))))
    hoists))

(defun native-finalize-loop-hoists (function blocks hoists)
  (declare (type simple-vector function hoists) (type list blocks))
  (let ((prefixes (make-array (hir-function-block-count function) :initial-element nil)))
    (declare (type simple-vector prefixes))
    ;; Preserve source instruction order within each prefix. All selected
    ;; operations are independent, total and nonallocating; no body type
    ;; assertion or runtime function lookup is evaluated speculatively.
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (let* ((output (hir-instruction-output instruction)) (record (native-value-slot hoists output)))
          (when record
            (if (or (svref record 6) (native-value-slot *wasm-live-values* output))
                (push record (svref prefixes (the (unsigned-byte 32) (hir-block-id (svref record 4)))))
                (setf (native-value-slot hoists output) nil))))))
    (dotimes (id (length prefixes)) (setf (svref prefixes id) (nreverse (svref prefixes id))))
    prefixes))

(defun emit-native-invariant-value (value)
  (declare (type simple-vector value))
  (let ((producer (hir-value-producer value)))
    (if (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant))
        (wasm-literal (first (hir-instruction-attributes producer))) (wasm-get value))))

(defun wasm-s64 (number)
  (declare (type (signed-byte 64) number))
  (loop
    (let ((byte (logand number 127)))
      (declare (type (unsigned-byte 7) byte))
      (setq number (ash number -7))
      (let ((done (or (and (= number 0) (< byte 64)) (and (= number -1) (>= byte 64)))))
        (wasm-byte (logior byte (if done 0 128))) (when done (return))))))

(defun emit-native-hoisted-primitive (record)
  (declare (type simple-vector record))
  (compiler-statistic :optimization/loop-hoist (svref record 1))
  (let ((kind (svref record 1)) (arguments (svref record 2)))
    (cond
      ((and (member kind '(#x53 #x55 #x57 #x59)) (> (length arguments) 2))
       (emit-native-integer-chain arguments nil kind t)
       (unless (svref record 6) (wasm-call "native-boolean")))
      ((eq kind :capture)
       ;; Immutable capture slots hold either the binding's value or a
       ;; shared cell. Reads of a shared cell stay in the loop.
       (wasm-local 0)
       (wasm-integer (first (hir-instruction-attributes (svref record 0))))
       (wasm-call "native-capture"))
      ((or (integerp kind) (member kind '(:evenp :oddp)))
       (loop for input in arguments do
         (let* ((producer (hir-value-producer input))
                (literal (and (%hir-instruction-p producer) (eq (hir-instruction-opcode producer) :constant)
                              (first (hir-instruction-attributes producer)))))
           (if (integerp literal)
               (progn (wasm-byte #x42) (wasm-s64 literal))
               (progn (wasm-get input)
                 (wasm-call "native-unbox-int64")))))
       (cond ((member kind '(:evenp :oddp))
              (wasm-byte #x42) (wasm-s32 1) (wasm-byte #x83)
              (wasm-byte (if (eq kind :evenp) #x50 #xa7)))
             (t (when (and (null (cdr arguments)) (/= kind #x50))
                  (wasm-byte #x42) (wasm-s32 (cond ((member kind '(#x7c #x7d)) 1) ((= kind #x85) -1) (t 0))))
                (wasm-byte kind)))
       (unless (svref record 6)
         (if (and (integerp kind) (>= kind #x60))
             (emit-native-canonical-integer-box 64)
             (wasm-call "native-boolean"))))
      ((and (eq kind :eq) (every #'native-reference-value-p arguments))
       (dolist (input arguments)
         (emit-native-invariant-value input) (wasm-gc #x1a) (wasm-gc #x17 #x6d))
       (wasm-byte #xd3)
       (unless (svref record 6) (wasm-call "native-boolean")))
      ((eq kind :consp)
       (emit-native-tag-test (first arguments) 7 t nil (null (hir-instruction-attributes (svref record 0)))
         (not (svref record 6))))
      ((eq kind :symbolp)
       (emit-native-tag-test (first arguments) 6 t t)
       (unless (svref record 6) (wasm-call "native-boolean")))
      (t
       (dolist (input arguments) (emit-native-invariant-value input))
       (case kind (:eq (wasm-call (if (svref record 6) "native-eq-test" "native-eq-inline")))
                  (:simple-vector-p (wasm-call "native-simple-vector-p-inline"))
                  (:vectorp (wasm-call "native-vector-p-inline"))
                  (:stringp (wasm-call "native-string-p-inline"))
                  (:integerp (wasm-call "native-integer-p-inline"))
                  (:characterp (wasm-call "native-character-p-inline"))
                  (:null (wasm-byte #xd1) (unless (svref record 6) (wasm-call "native-boolean"))))))
    (if (svref record 6)
        (progn (wasm-byte #x21) (wasm-u32 (svref record 6)))
        (wasm-set (hir-instruction-output (svref record 0))))))

;; Emitter-owned physical storage. This is never a logical type proof.
(defvar *wasm-tiered-values* nil)
(defvar *wasm-tiered-comparisons* nil)

(defun native-tiered-unary (instruction)
  (when (and (eq (hir-instruction-opcode instruction) :call)
             (member (length (hir-instruction-inputs instruction)) '(3 4)))
    (let* ((inputs (hir-instruction-inputs instruction))
           (name (native-scalar-call-name inputs))
           (unary (= (length inputs) 3))
           (literal (and (not unary) (hir-value-producer (fourth inputs)))))
      (and (if unary (member name '(1+ 1-))
               (and (member name '(+ -)) (%hir-instruction-p literal)
                    (eq (hir-instruction-opcode literal) :constant)
                    (eql (first (hir-instruction-attributes literal)) 1)))
           ;; These checked binary calls poll just like unary stepping.
           ;; Existing raw integer plans keep their own checkpoint rules.
           (or (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call)
               (and unary *wasm-proven-integer-arithmetic*
                    (gethash instruction *wasm-proven-integer-arithmetic*)))
           (if (member name '(1+ +)) '1+ '1-)))))

(defun native-tiered-source (value)
  ;; Do not follow arbitrary PHIs or client capture metadata.
  (loop repeat 32 do
    (let ((producer (hir-value-producer value)))
      (unless (and (%hir-instruction-p producer)
                   (not (and *wasm-checked-integer-copies* (gethash value *wasm-checked-integer-copies*)))
                   (or (eq (hir-instruction-opcode producer) :copy)
                       (and (eq (hir-instruction-opcode producer) :values)
                            (null (rest (hir-instruction-inputs producer)))
                            (first (hir-instruction-inputs producer))
                            (native-value-slot *wasm-scalar-groups* value))
                       (and (eq (hir-instruction-opcode producer) :primary)
                            (native-value-slot *wasm-scalar-groups* (first (hir-instruction-inputs producer))))))
        (return-from native-tiered-source value))
      (setq value (first (hir-instruction-inputs producer)))))
  nil)

(defun native-tiered-float-update (value cell raw blocks &optional prior)
  ;; Walk only value-producing arithmetic and ordinary single-primary edges.
  ;; A hint chooses the packet format. Every ingress still checks its payload.
  (let ((precision nil) (operations nil) (fuel 32))
    (labels ((hint (kind)
               (when kind (setq precision (max (or precision kind) kind))))
             (visit (input)
               (when (minusp (decf fuel)) (return-from native-tiered-float-update nil))
               (hint (native-float-precision input))
               (let* ((source (native-tiered-source input))
                      (producer (and source (hir-value-producer source))))
                 (unless source (return-from native-tiered-float-update nil))
                 (hint (native-float-precision source))
                 (cond
                   ((and prior (native-value-slot prior source))
                    (let ((record (native-value-slot prior source)))
                      (when (> (length record) 4) (hint (svref record 5)))))
                   ((and cell (%hir-block-p producer))
                    (unless (and (eq source (first (hir-block-parameters producer)))
                                 (native-value-slot *wasm-scalar-groups* source)
                                 (hir-block-predecessors producer))
                      (return-from native-tiered-float-update nil))
                    (dolist (predecessor (hir-block-predecessors producer))
                      (let* ((end (hir-block-terminator predecessor))
                             (incoming (case (hir-instruction-opcode end)
                                         (:jump (first (hir-instruction-inputs end)))
                                         (:block-return (third (hir-instruction-inputs end))))))
                        (unless (and incoming (member predecessor blocks :test #'eq)
                                     (eq producer (first (hir-instruction-attributes end)))
                                     (native-value-slot *wasm-scalar-groups* incoming))
                          (return-from native-tiered-float-update nil))
                        (visit incoming)))
                    (push (cons source :join) operations))
                   ((%hir-instruction-p producer)
                    (let ((inputs (hir-instruction-inputs producer)))
                      (case (hir-instruction-opcode producer)
                        (:call
                         (when (and (eq (gethash producer *wasm-inline-simple-calls*) :standard-call)
                                    (native-value-slot *wasm-scalar-groups* source))
                           (let ((op (native-float-call-op producer t)))
                             (cond (op
                                    (push (cons source op) operations)
                                    (dolist (arg (cddr inputs)) (visit arg)))
                                   ((eq (native-snapshot-source producer) :load)
                                    (hint (native-float-array-precision (third inputs)))
                                    (push (cons source :load) operations)))))))))))))
      (when cell (hint (native-float-precision (first (hir-instruction-inputs (hir-value-producer cell))))))
      (visit value))
    (when (and precision
               (some (lambda (item) (integerp (cdr item))) operations))
      (dolist (item operations)
        (let ((source (car item)) (producer (hir-value-producer (car item))))
          (when (or (and raw (native-value-slot raw source))
                    (and *wasm-checked-integer-copies* (gethash source *wasm-checked-integer-copies*))
                    (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* source))
                    (and *wasm-reused-values* (native-value-slot *wasm-reused-values* source))
                    (and cell *wasm-float-pairs* (gethash producer *wasm-float-pairs*)
                         (not (and *wasm-prefer-float-loops* *wasm-loop-call-vetoes*
                                   (member precision '(3 4)) (member (cdr item) '(0 1 2 3)))))
                    (member producer *wasm-tail-calls* :test #'eq))
            (return-from native-tiered-float-update nil))))
      (when (and cell *wasm-prefer-float-loops* *wasm-float-pairs*)
        (dolist (item operations)
          (let ((producer (hir-value-producer (car item))))
            (when (gethash producer *wasm-float-pairs*)
              (setf (gethash producer *wasm-loop-call-vetoes*) :float-trial)))))
      (list :flow nil precision operations))))

(defun native-float-packet-gain-p (operations precision prior raw)
  ;; Count actual transport edges, including each use of a shared snapshot.
  ;; Replacing either end of an existing pair costs its raw left edge.
  (let ((edges 0) (seen nil))
    (dolist (item operations)
      (let* ((source (car item)) (producer (hir-value-producer source))
             (other (and *wasm-float-pairs* (gethash producer *wasm-float-pairs*)))
             (partner (and other (hir-instruction-output other))))
        (unless (member source seen :test #'eq)
          (when (and partner (not (member partner seen :test #'eq))
                     (not (and prior (native-value-slot prior partner)))
                     (not (and raw (native-value-slot raw partner))))
            (decf edges))
          (push source seen)
          (when (integerp (cdr item))
            (dolist (input (cddr (hir-instruction-inputs (hir-value-producer source))))
              (let* ((value (native-tiered-source input))
                     (record (and prior (native-value-slot prior value))))
                (when (or (assoc value operations)
                          (and (> (length record) 4) (eql (svref record 5) precision)))
                  (incf edges))))))))
    (plusp edges)))

(defun native-plan-float-expressions (function roots raw prior scalar fuel)
  ;; Store trees can share reads and arithmetic. A scalar tree can also
  ;; consume a previously admitted packet and leave a boxed result.
  (let ((table nil) (owners nil) (sinks nil))
    (dolist (entry roots)
      ;; Each expression walk visits at most 32 nodes, even on a miss.
      (when (minusp (decf (car fuel) 32)) (return-from native-plan-float-expressions prior))
      (let* ((instruction (car entry)) (block (cdr entry))
             (input (if scalar (hir-instruction-output instruction) (third (hir-instruction-inputs instruction))))
             (source (native-tiered-source input))
             (plan (and source (native-float-call-op (hir-value-producer source) t)
                        (native-tiered-float-update input nil raw nil (and scalar prior))))
             (ops (fourth plan)) (precision (third plan)))
        (when (and (assoc source ops)
                   (if scalar (native-float-packet-gain-p ops precision prior raw) (rassoc :load ops)))
          (unless table (setq table (native-value-table function)))
          (unless scalar (push instruction sinks))
          (dolist (item ops)
            (let* ((value (car item)) (record (native-value-slot table value)))
              (cond (record
                     (unless (and (eq (cdr (assoc record owners)) block)
                                  (eql (svref record 5) precision))
                       (return-from native-plan-float-expressions prior)))
                    (t
                     (when (>= (length owners) 32) (return-from native-plan-float-expressions prior))
                     (setq record (vector 0 0 0 0 (cdr item) precision))
                     (push (cons record block) owners)
                     (setf (native-value-slot table value) record))))))))
    (unless table (return-from native-plan-float-expressions prior))
    (dolist (value (hir-function-values function))
      (when (minusp (decf (car fuel))) (return-from native-plan-float-expressions prior))
      (let* ((source (native-tiered-source value))
             (record (and source (native-value-slot table source)))
             (reused (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))))
        (when (and reused (native-value-slot table (native-tiered-source reused)))
          (return-from native-plan-float-expressions prior))
        (when record
          (unless (and (or (eq (hir-value-kind value) :single)
                           (native-value-slot *wasm-scalar-groups* value))
                       (not reused)
                       (not (and raw (native-value-slot raw value)))
                       (not (and prior (native-value-slot prior value)))
                       (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value)))
                       (not (and *wasm-checked-integer-copies* (gethash value *wasm-checked-integer-copies*))))
            (return-from native-plan-float-expressions prior))
          (setf (native-value-slot table value) record))))
    (dolist (block (hir-function-blocks function))
      (dolist (ins (cons (hir-block-terminator block) (hir-block-instructions block)))
        (when (minusp (decf (car fuel))) (return-from native-plan-float-expressions prior))
        (let* ((opcode (hir-instruction-opcode ins)) (output (hir-instruction-output ins))
               (out (native-value-slot table output)))
          (when (and out (not (eq block (cdr (assoc out owners)))))
            (return-from native-plan-float-expressions prior))
          (loop for input in (hir-instruction-inputs ins) for pos from 0 do
            (when (minusp (decf (car fuel))) (return-from native-plan-float-expressions prior))
            (let ((record (native-value-slot table input)))
              (when record
                (unless (and (eq block (cdr (assoc record owners)))
                             (or (and out (eq opcode :call) (integerp (svref out 4)) (>= pos 2))
                                 (and (= pos 2) (member ins sinks :test #'eq))
                                 (and scalar
                                      (case opcode
                                        (:call (>= pos 2))
                                        ((:return :cell-new :values :list :value-ref :values-list :truth) t)
                                        (:global-write (= pos 1))
                                        ((:jump :block-return)
                                         (let* ((target (first (hir-instruction-attributes ins)))
                                                (param (and target (first (hir-block-parameters target)))))
                                           (and (= pos (if (eq opcode :jump) 0 2))
                                                (not (and raw (native-value-slot raw param))))))
                                        (:cell-write
                                         (let* ((cell (first (hir-instruction-inputs ins)))
                                                (storage (and prior (native-value-slot prior cell))))
                                           (and (= pos 1) (not (and raw (native-value-slot raw cell)))
                                                (or (null storage)
                                                    (and (> (length storage) 4) (svref storage 5))))))))
                                 (and (eq record out) (member opcode '(:primary :values :copy)))
                                 (and (eq opcode :cell-new)
                                      (not (native-value-slot *wasm-live-values* output))
                                      (native-removable-p ins))))
                  (return-from native-plan-float-expressions prior))))))))
    (when prior
      (let ((seen nil))
        (dotimes (index (length prior))
          (let ((record (svref prior index)))
            (when record (pushnew record seen :test #'eq) (setf (svref table index) record))))
        (when (> (+ (length seen) (length owners)) 32)
          (return-from native-plan-float-expressions prior))))
    table))

(defun native-plan-scalar-floats (function candidates raw prior)
  (let ((fuel (list 16384)))
    ;; Discovery pushed consumers after their operands, so the first walk
    ;; can admit both sides of a fan-in. Each rejected tree leaves PRIOR intact.
    (dolist (candidate candidates)
      (when (minusp (car fuel)) (return))
      (let* ((instruction (second candidate)) (result (hir-instruction-output instruction)))
        (when (and (native-value-slot *wasm-scalar-groups* result)
                   (native-value-slot *wasm-live-values* result)
                   (not (and prior (native-value-slot prior result))))
          (setq prior (native-plan-float-expressions
                       function (list (cons instruction (first candidate))) raw prior t fuel)))))
    prior))

(defun native-tiered-flow-update (function update cell raw)
  ;; Mixed inference guides admission. The runtime still establishes the
  ;; representation of each evaluated operand and checks arithmetic overflow.
  (declare (ignore function))
  (let* ((inputs (hir-instruction-inputs update))
         (name (and (not (and *wasm-float-pairs* (gethash update *wasm-float-pairs*)))
                    (eq (gethash update *wasm-inline-simple-calls*) :standard-call)
                    (fourth inputs) (null (cddddr inputs))
                    (native-scalar-call-name inputs))))
    (when (member name '(+ -))
      (let ((read nil) (load nil)
            (stride (or (native-i31-literal (third inputs)) (native-i31-literal (fourth inputs)))))
        (dolist (input (cddr inputs))
          (let* ((source (native-tiered-source input))
                 (producer (and source (hir-value-producer source)))
                 (scalarp (or (hir-type-proves-p (hir-value-type input) 'integer)
                               (and *wasm-inferred-types*
                                    (hir-type-proves-p (gethash input *wasm-inferred-types* t) 'integer)))))
            (cond ((and (%hir-instruction-p producer)
                        (eq (hir-instruction-opcode producer) :cell-read)
                        (eq (first (hir-instruction-inputs producer)) cell))
                   ;; An immediate stride also justifies trying integer flow
                   ;; for an unknown initial value. The packet preserves the
                   ;; original object and generic numeric operation on misses.
                   (when (or scalarp stride) (setq read t)))
                  ((and (%hir-instruction-p producer)
                        (eq (native-snapshot-source producer) :load)
                        (native-value-slot *wasm-scalar-groups* source)
                        (not (or (and raw (native-value-slot raw source))
                                 (and *wasm-reused-values* (native-value-slot *wasm-reused-values* source))
                                 (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* source)))))
                   (setq load producer))
                  ((not (or scalarp (native-compute-integer-width input)))
                   (return-from native-tiered-flow-update nil)))))
        (when read (list name load nil))))))

(defun native-plan-tiered-counters (function blocks raw structured)
  "Admit guarded updates after existing raw storage and executable facts."
  (let* ((policy (hir-function-optimization-policy function))
         (speed (> (logand policy 3) (logand 3 (ash policy -2))))
         (regions (and structured (not *wasm-dynamic-bindings*) (not *wasm-fixed-call-emitter*)
                       (not *wasm-closed-worker-functions*) (cdr structured)))
         (flows nil) (fuel 4096))
    (declare (type (or null simple-vector) regions raw) (type (integer -1 4096) fuel))
    (when (or (not (or speed regions))
              (>= (hir-function-debug-level function) 2)
              (hir-block-predecessors (hir-function-entry function))
              (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*)))
      (return-from native-plan-tiered-counters nil))
    ;; Discover binary updates in the loop body before the whole-function
    ;; ownership audit. The common compact function has no candidate cell.
    (when regions
      (block discover
        (loop for region across regions when region do
          (dolist (block (svref region 3))
            (dolist (instruction (hir-block-instructions block))
              (when (minusp (decf fuel))
                (setq flows nil)
                (return-from discover))
              (when (eq (hir-instruction-opcode instruction) :cell-write)
                (let* ((inputs (hir-instruction-inputs instruction))
                       (cell (first inputs)))
                  (when (and (native-value-slot *wasm-local-cells* cell)
                             (not (and raw (native-value-slot raw cell))))
                    (let* ((source (native-tiered-source (second inputs)))
                           (update (and source (hir-value-producer source)))
                           (plan (or (and (or (%hir-block-p update)
                                              (and (%hir-instruction-p update) (native-float-call-op update t)))
                                          (native-tiered-float-update source cell raw blocks))
                                     (and (%hir-instruction-p update)
                                          (native-tiered-flow-update function update cell raw)))))
                      (when plan
                        (unless flows (setq flows (make-hash-table :test 'eq)))
                        (setf (gethash cell flows)
                              (if (fourth plan) :float (gethash cell flows t))
                              (gethash instruction flows) (cons source plan))))))))))))
    (when (or speed flows)
      ;; A guarded unit counter can otherwise be claimed first by a
      ;; mixed object/i64 packet. Reserve only actual snapshot candidates,
      ;; including their policy checks. This confers no lowering permission.
      ;; Repeat the bounded audit after all other storage has been assigned.
      (when regions
        (dolist (cell (native-plan-vector-snapshots function structured raw nil nil 0 t))
          (unless flows (setq flows (make-hash-table :test 'eq)))
          (setf (gethash cell flows) :snapshot)))
      (native-compute-tiered-counters function blocks raw speed flows))))

(defun native-compute-tiered-counters (function blocks raw speed flows)
  (let ((cells (native-value-table function)) (table (native-value-table function))
        (chosen nil) (fuel 4096) (emitted (make-hash-table :test 'eq)))
    (flet ((claim (value kind precision)
             (let ((prior (native-value-slot table value)))
               (if prior
                   (unless (if kind
                               (and (= (length prior) 6)
                                    (eql kind (svref prior 4)) (eql precision (svref prior 5)))
                               (= (length prior) 4))
                     (return-from native-compute-tiered-counters nil))
                   (setf (native-value-slot table value)
                         (if kind (vector 0 0 0 0 kind precision) (make-array 4)))))))
    (dolist (block blocks) (setf (gethash block emitted) t))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
        (let ((cell (hir-instruction-output instruction)))
          (when (and (eq (hir-instruction-opcode instruction) :cell-new)
                     (or speed (gethash cell flows))
                     (not (and flows (eq (gethash cell flows) :snapshot)))
                     (native-value-slot *wasm-local-cells* cell)
                     (native-value-slot *wasm-live-values* cell)
                     *wasm-optimization-barriers*
                     (not (gethash cell *wasm-optimization-barriers*))
                     (not (and raw (native-value-slot raw cell)))
                     (eq (hir-value-kind (first (hir-instruction-inputs instruction))) :single))
            ;; Read count, write count, update instructions, validity, flow plan.
            (setf (native-value-slot cells cell) (vector 0 0 nil t nil))))))
    ;; Audit all actual operands, including unreachable/captured paths.
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
        (loop for input in (hir-instruction-inputs instruction) for index from 0 do
          (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
          (let ((record (native-value-slot cells input)))
            (when record
              (let ((opcode (hir-instruction-opcode instruction)))
                (cond
                  ((and (gethash block emitted) (zerop index) (eq opcode :cell-read)
                        (eq (hir-value-kind (hir-instruction-output instruction)) :single)
                        (not (and *wasm-checked-integer-copies*
                                  (gethash (hir-instruction-output instruction) *wasm-checked-integer-copies*)))
                        (not (and raw (native-value-slot raw (hir-instruction-output instruction)))))
                   (incf (svref record 0)))
                  ((and (gethash block emitted) (zerop index) (eq opcode :cell-write)
                        (eq (hir-value-kind (hir-instruction-output instruction)) :single)
                        (eq (hir-value-kind (second (hir-instruction-inputs instruction))) :single))
                   (let* ((candidate (and flows (gethash instruction flows)))
                          (source (if candidate (car candidate)
                                      (and speed (native-tiered-source (second (hir-instruction-inputs instruction))))))
                          (update (and source (hir-value-producer source)))
                          (flow (cdr candidate))
                          (name (and (not flow) speed (%hir-instruction-p update) (native-tiered-unary update)))
                          (argument (and name (native-tiered-source (third (hir-instruction-inputs update)))))
                          (read (and argument (hir-value-producer argument))))
                     (cond
                       ;; An audited ordinary single-value write can replace a
                       ;; float packet with its boxed object, including NIL.
                       ((and (null candidate) flows (eq (gethash input flows) :float)))
                       ((and (or (and flow (or (zerop (svref record 1))
                                               (and (fourth flow) (fourth (svref record 4))
                                                    (eql (third flow) (third (svref record 4))))))
                                  (and name (not (svref record 4)) (%hir-instruction-p read)
                                       (eq (hir-instruction-opcode read) :cell-read)
                                       (eq (first (hir-instruction-inputs read)) input)))
                              (native-value-slot *wasm-scalar-groups* source)
                              (not (and raw (native-value-slot raw source)))
                              (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* source)))
                              (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* source)))
                              (not (member update *wasm-tail-calls* :test #'eq)))
                        (incf (svref record 1))
                        (push (cons source flow) (svref record 2))
                        (when flow (setf (svref record 4) flow)))
                       (t (setf (svref record 3) nil)))))
                  (t (setf (svref record 3) nil)))))))))
    (dolist (value (hir-function-values function))
      (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
      (let ((record (native-value-slot cells value)))
        (when (and record (svref record 3) (plusp (svref record 0)) (plusp (svref record 1)))
          ;; Four indices are assigned only after ordinary body-local layout.
          (let ((flow (svref record 4)))
            (claim value (and flow :flow) (third flow))
            (push value chosen)
            (dolist (entry (svref record 2))
              (let ((plan (cdr entry)))
                (if (fourth plan)
                    (dolist (item (fourth plan))
                      (claim (car item) (cdr item) (third plan)))
                    (progn
                      (claim (car entry) (first plan) (third plan))
                      (when (second plan)
                        (claim (hir-instruction-output (second plan)) :load (third plan)))))))))))
    (when (or (null chosen) (> (length chosen) 4))
      (return-from native-compute-tiered-counters nil))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
        (let* ((opcode (hir-instruction-opcode instruction))
               (output (hir-instruction-output instruction))
               (cell (first (hir-instruction-inputs instruction)))
               (storage (and (member opcode '(:cell-read :cell-write))
                             (member cell chosen :test #'eq)
                             (native-value-slot table cell))))
          (when (and storage (native-value-slot *wasm-live-values* output))
            (if (> (length storage) 4)
                (claim output :flow (svref storage 5))
                (claim output nil nil))))))
    ;; Flatten accepted single-value aliases, independently of HIR ID order.
    (dolist (value (hir-function-values function))
      (when (minusp (decf fuel)) (return-from native-compute-tiered-counters nil))
      (let* ((source (native-tiered-source value))
             (record (and source (native-value-slot table source))))
        (when (and record (not (member source chosen :test #'eq))
                   (or (eq (hir-value-kind value) :single)
                       (native-value-slot *wasm-scalar-groups* value)))
          (let ((prior (native-value-slot table value)))
            (when (and prior (not (eq prior record)))
              (return-from native-compute-tiered-counters nil))
            (setf (native-value-slot table value) record)))))
    (let ((records nil))
      (loop for record across table when record do (pushnew record records :test #'eq))
      (when (> (length records) 32) (return-from native-compute-tiered-counters nil)))
    table)))

(defun native-plan-tiered-comparisons (blocks table)
  (when table
    (native-compute-tiered-comparisons blocks table)))

(defun native-compute-tiered-comparisons (blocks table)
  (let ((comparisons (make-hash-table :test 'eq)) (count 0))
      (dolist (block blocks)
        (dolist (instruction (hir-block-instructions block))
          (let* ((inputs (hir-instruction-inputs instruction))
                 (name (and (eq (hir-instruction-opcode instruction) :call)
                            (native-scalar-call-name inputs)))
                 (kind (gethash instruction *wasm-inline-simple-calls*)))
            ;; Proof plans own their operand demand and call residuals.
            ;; A tiered fallback would read discarded operands or poll again.
            (when (and (= (length inputs) 4) (member name '(< > <= >= = /=))
                       (not (and *wasm-checked-integer-consumers*
                                 (gethash instruction *wasm-checked-integer-consumers*)))
                       (member kind '(:standard-call :less-real :greater-real :not-greater-real :not-less-real)))
              (let ((left (native-value-slot table (third inputs)))
                    (right (native-value-slot table (fourth inputs))))
                (when (and (or left right)
                           (not (or (and (> (length left) 4) (svref left 5))
                                    (and (> (length right) 4) (svref right 5)))))
                  (when (> (incf count) 16) (return-from native-compute-tiered-comparisons :exhausted))
                  (setf (gethash instruction comparisons)
                        (vector (or left (make-array 4)) (or right (make-array 4))
                                (not left) (not right) name))))))))
    comparisons))

(defun native-assign-tiered-locals (table comparisons offset)
  (if (or table comparisons)
      (native-compute-tiered-locals table comparisons offset)
      0))

(defun native-compute-tiered-locals (table comparisons offset)
  (let ((records nil))
    (when table
      (loop for record across table when record do (pushnew record records :test #'eq)))
    (when comparisons
      (maphash (lambda (instruction plan)
                 (declare (ignore instruction))
                 (pushnew (svref plan 0) records :test #'eq)
                 (pushnew (svref plan 1) records :test #'eq)) comparisons))
    (let ((count (length records)))
      (loop for record in records for index from 0 do
        (dotimes (component 4) (setf (svref record component) (+ offset index (* component count)))))
      count)))

(defun emit-native-tiered-copy (source destination)
  (unless (eq source destination)
    (dotimes (i 4)
      (unless (and (= i 1) (> (length source) 4))
        (wasm-local (svref source i)) (wasm-byte #x21) (wasm-u32 (svref destination i))))))

(defun emit-native-tiered-small (record)
  (wasm-local (svref record 1)) (wasm-gc #x16 #x6c) (wasm-gc #x1d))

(defun emit-native-tiered-i64 (record)
  (when (> (length record) 4)
    (wasm-local (svref record 2))
    (return-from emit-native-tiered-i64 nil))
  (wasm-local (svref record 0)) (wasm-byte #x45)
  (wasm-byte #x04) (wasm-type :i64)
  (emit-native-tiered-small record) (wasm-byte #xac)
  (wasm-byte #x05) (wasm-local (svref record 2)) (wasm-byte #x0b))

(defun emit-native-tiered-materialize (record)
  (when (> (length record) 4)
    (if (svref record 5)
        (progn
          (wasm-local (svref record 2))
          (wasm-local (svref record 0)) (wasm-integer (svref record 5)) (wasm-byte #x6c)
          (wasm-local (svref record 3)) (wasm-integer (svref record 5))
          (wasm-call "native-scalar-box"))
        (progn
          ;; Only status 1 permits canonical i31 conversion. Check the full
          ;; signed value before wrapping, including on live array indices.
          (wasm-local (svref record 0)) (wasm-integer 1) (wasm-byte #x46)
          (wasm-local (svref record 2)) (wasm-byte #x42) (wasm-s64 1073741824) (wasm-byte #x7c)
          (wasm-byte #x42) (wasm-s64 2147483647) (wasm-byte #x58) (wasm-byte #x71)
          (wasm-byte #x04) (wasm-type :object)
          (wasm-local (svref record 2)) (wasm-byte #xa7) (wasm-gc #x1c) (wasm-gc #x1b)
          (wasm-byte #x05) (emit-native-integer-flow-get record) (wasm-call "native-integer-flow-box")
          (wasm-byte #x0b)))
    (return-from emit-native-tiered-materialize nil))
  ;; Keep an existing original scalar object until arithmetic changes it.
  ;; This also preserves zero-trip object identity without another local.
  (wasm-local (svref record 3)) (wasm-byte #xd1)
  (wasm-local (svref record 0)) (wasm-integer 2) (wasm-byte #x46) (wasm-byte #x45)
  (wasm-byte #x71) (wasm-byte #x45)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (svref record 3))
  (wasm-byte #x05)
  (wasm-local (svref record 0)) (wasm-byte #x45)
  (wasm-byte #x04) (wasm-type :object)
  (wasm-local (svref record 1)) (wasm-gc #x1b)
  (wasm-byte #x05) (wasm-local (svref record 2)) (wasm-call "native-int64")
  (wasm-byte #x0b) (wasm-byte #x0b))

(defun emit-native-tiered-classify (record)
  ;; The incoming externref is consumed once. Test actual GC representation
  ;; before OBJ fields or the scalar unbox operation. Never signal here.
  (setq *wasm-object-types* t)
  (wasm-byte #x21) (wasm-u32 (svref record 3))
  (wasm-byte #x02) (wasm-byte #x40)
  (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x14 #x6c)
  (wasm-byte #x04) (wasm-byte #x40)
  (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x16 #x6c)
  (wasm-byte #x21) (wasm-u32 (svref record 1))
  (wasm-integer 0) (wasm-byte #x21) (wasm-u32 (svref record 0))
  (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
  (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x14 1)
  (wasm-byte #x04) (wasm-byte #x40)
  (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x16 1) (wasm-gc 2 1 0)
  (wasm-integer 63) (wasm-byte #x71) (wasm-integer 1) (wasm-byte #x46)
  (wasm-local (svref record 3)) (wasm-gc #x1a) (wasm-gc #x16 1) (wasm-gc 2 1 3)
  (wasm-byte #xd1) (wasm-byte #x71)
  (wasm-byte #x04) (wasm-byte #x40)
  (wasm-local (svref record 3)) (wasm-call "native-unbox-int64")
  (wasm-byte #x21) (wasm-u32 (svref record 2))
  (wasm-local (svref record 2)) (wasm-byte #x42) (wasm-s32 -1073741824) (wasm-byte #x59)
  (wasm-local (svref record 2)) (wasm-byte #x42) (wasm-s32 1073741823) (wasm-byte #x57)
  (wasm-byte #x71) (wasm-byte #x04) (wasm-byte #x40)
  (wasm-local (svref record 2)) (wasm-byte #xa7) (wasm-gc #x1c)
  (wasm-byte #x21) (wasm-u32 (svref record 1))
  (wasm-integer 0) (wasm-byte #x21) (wasm-u32 (svref record 0))
  (wasm-byte #x05) (wasm-integer 1) (wasm-byte #x21) (wasm-u32 (svref record 0))
  (wasm-byte #x0b) (wasm-byte #x0c) (wasm-u32 2)
  (wasm-byte #x0b) (wasm-byte #x0b)
  (wasm-integer 2) (wasm-byte #x21) (wasm-u32 (svref record 0))
  (wasm-byte #x0b))

(defun emit-native-tiered-update (source destination name)
  (let ((step (if (eq name '1+) 1 -1)))
    (wasm-byte #x02) (wasm-byte #x40)
    (wasm-local (svref source 0)) (wasm-byte #x45)
    (wasm-byte #x04) (wasm-byte #x40)
    ;; Standard unary arithmetic polls once after evaluation. Generic fallback
    ;; below performs its own original poll, and is not speculatively invoked.
    (wasm-call "native-poll")
    (emit-native-tiered-small source)
    (wasm-integer (if (= step 1) 1073741823 -1073741824)) (wasm-byte #x46)
    (wasm-byte #x04) (wasm-byte #x40)
    (emit-native-tiered-small source) (wasm-byte #xac)
    (wasm-byte #x42) (wasm-s32 step) (wasm-byte #x7c)
    (wasm-byte #x21) (wasm-u32 (svref destination 2))
    (wasm-integer 1) (wasm-byte #x21) (wasm-u32 (svref destination 0))
    (wasm-byte #x05)
    (emit-native-tiered-small source) (wasm-integer step) (wasm-byte #x6a) (wasm-gc #x1c)
    (wasm-byte #x21) (wasm-u32 (svref destination 1))
    (wasm-integer 0) (wasm-byte #x21) (wasm-u32 (svref destination 0))
    (wasm-byte #x0b)
    (wasm-null) (wasm-byte #x21) (wasm-u32 (svref destination 3))
    (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
    (wasm-local (svref source 0)) (wasm-integer 1) (wasm-byte #x46)
    (wasm-byte #x04) (wasm-byte #x40)
    (wasm-call "native-poll")
    (wasm-local (svref source 2))
    (wasm-byte #x42) (wasm-s64 (if (= step 1) 9223372036854775807 -9223372036854775808))
    (wasm-byte #x51) (wasm-byte #x04) (wasm-byte #x40)
    (wasm-local (svref source 2)) (wasm-byte #x42) (wasm-s32 1)
    (wasm-call (if (= step 1) "native-add-int64-checked" "native-sub-int64-checked"))
    (emit-native-tiered-classify destination)
    (wasm-byte #x05)
    (wasm-local (svref source 2)) (wasm-byte #x42) (wasm-s32 step) (wasm-byte #x7c)
    (wasm-byte #x21) (wasm-u32 (svref destination 2))
    (wasm-integer 1) (wasm-byte #x21) (wasm-u32 (svref destination 0))
    (wasm-null) (wasm-byte #x21) (wasm-u32 (svref destination 3))
    (wasm-byte #x0b) (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
    (wasm-integer (native-canonical-builtin-code name))
    (wasm-local (svref source 3)) (wasm-call "native-standard-call1")
    (emit-native-tiered-classify destination)
    (wasm-byte #x0b)))

(defun emit-native-tiered-instruction (instruction)
  (when *wasm-tiered-values*
    (emit-native-tiered-instruction-worker instruction)))

(defun emit-native-integer-flow-get (record)
  (wasm-local (svref record 2))
  (wasm-local (svref record 0))
  (wasm-local (svref record 3)))

(defun emit-native-integer-flow-store (record)
  (wasm-byte #x21) (wasm-u32 (svref record 3))
  (wasm-byte #x21) (wasm-u32 (svref record 0))
  (wasm-byte #x21) (wasm-u32 (svref record 2)))

(defun native-float-literal-bits (value precision)
  ;; A hint cannot change the actual literal's format, even on a zero-trip
  ;; loop. A host without IEEE bit access keeps the original boxed literal.
  (let ((number (hir-primary-constant value)))
    (when (and (case precision (3 (typep number 'single-float)) (4 (typep number 'double-float)))
               (fboundp 'miricl::float-bits))
      (let* ((word (miricl::float-bits number))
             (mask (if (= precision 3) #x7f800000 #x7ff0000000000000)))
        (unless (= mask (logand mask word))
          (let ((bits (if (= precision 3) (miricl::float-bits (float number 0d0)) word)))
            (if (logbitp 63 bits) (- bits (ash 1 64)) bits)))))))

(defun native-wide-flow-operand-p (value)
  ;; A raw result can force a wide packet even when the value fits i31.
  (let ((raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))))
    (and raw (eq (svref raw 4) :result)
         (not (or (native-immediate-integer-result-p raw)
                  (native-canonical-integer-result-p raw))))))

(defun emit-native-integer-flow-operand (value precision)
  (let ((record (native-value-slot *wasm-tiered-values* value))
        (bits (and precision (native-float-literal-bits value precision)))
        (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value))))
    (cond (bits
           (wasm-byte #x42) (wasm-s64 bits) (wasm-integer 1) (wasm-null))
          ((and (not precision) (native-i31-literal value))
           (wasm-byte #x42) (wasm-s64 (native-i31-literal value)) (wasm-integer 1) (wasm-null))
          ((and record (> (length record) 4) (eql (svref record 5) precision))
           (emit-native-integer-flow-get record))
          ((and (not precision) (null record) raw (eq (svref raw 4) :result))
           (wasm-local (svref raw 0))
           (wasm-integer (if (native-wide-flow-operand-p value) 2 1))
           (wasm-null))
          (t
           (wasm-byte #x42) (wasm-s32 0)
           (wasm-integer 0) (wasm-get value)))))

(defun native-float-fold-operand (value precision)
  ;; Only read immutable scalars or actual evaluated locals on the trial.
  ;; Materialization, captures and deferred lookups belong to the fallback.
  (let ((record (native-value-slot *wasm-tiered-values* value))
        (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value)))
        (local (native-value-slot *wasm-locals* value))
        (bits (native-float-literal-bits value precision)))
    (cond (record (and (> (length record) 4) (eql (svref record 5) precision)
                       (list :packet (svref record 2) (svref record 0) (svref record 3))))
          (bits bits)
          ((native-i31-literal value) (list :i31 (native-i31-literal value)))
          ((and local (not raw)
                (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value)))
                (not (and *wasm-inline-constants* (native-value-slot *wasm-inline-constants* value)))
                (not (and *wasm-captured-result-locals* (native-value-slot *wasm-captured-result-locals* value)))
                (not (and *wasm-multiple-result-locals* (native-value-slot *wasm-multiple-result-locals* value))))
           (list :object local)))))

(defun native-float-witness (operands)
  ;; Conversion to a hinted precision is valid only after the actual
  ;; first pair contains a float. Prefer an already raw member.
  (let ((left (first operands)) (right (second operands)))
    (if (and right (consp left)
             (or (eq (first left) :i31)
                 (and (eq (first left) :object)
                      (or (integerp right) (eq (first right) :packet)))))
        1 0)))

(defun emit-native-float-bits (operand precision strict &optional retry)
  (cond ((integerp operand)
         (wasm-byte #x42) (wasm-s64 operand))
        ((and (eq (first operand) :packet) (not retry))
         (wasm-local (third operand)) (wasm-byte #x45)
         (wasm-byte #x0d) (wasm-u32 0)
         (wasm-local (second operand)))
        (t
         ;; A boxed seed or one missed fold leaves a valid object.
         ;; Retry its actual representation without changing the packet.
         (let ((boxed (eq (first operand) :packet)))
           (cond (boxed
                  (wasm-local (third operand)) (wasm-byte #x04) (wasm-type :i64)
                  (wasm-local (second operand)) (wasm-byte #x05) (wasm-local (fourth operand)))
                 ((eq (first operand) :i31)
                  (wasm-integer (second operand)) (wasm-gc #x1c) (wasm-gc #x1b))
                 (t (wasm-local (second operand))))
           (wasm-integer (+ precision (if strict 0 8)))
           (wasm-call "native-float-source")
           (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 (if boxed 1 0))
           (when boxed (wasm-byte #x0b))))))

(defun emit-native-float-fold (instruction inputs output record)
  (let* ((precision (svref record 5)) (name (native-scalar-call-name inputs))
         (opcode (- (svref record 4) 8)) (code (native-canonical-builtin-code name))
         (operands (loop for arg in (cddr inputs) collect (native-float-fold-operand arg precision)))
         (single (= precision 3))
         (reciprocal (and (eq name '/) (null (rest operands))))
         (trial (every #'identity operands))
         (witness (and trial (native-float-witness operands))))
    (when trial
      (wasm-byte #x02) (wasm-byte #x40) (wasm-byte #x02) (wasm-byte #x40)
      ;; Every step sees an already rounded prefix. Computation before
      ;; the checkpoint is inert, including division by floating zero.
      (when reciprocal (wasm-integer 1) (wasm-byte (if single #xb2 #xb7)))
      (loop for terms on operands for i from 0 do
        (emit-native-float-bits (first terms) precision (= i witness) t)
        (if (eq name 'abs) (emit-native-float-sign nil)
            (emit-native-float-argument opcode single (or reciprocal (plusp i)) (null (rest terms)))))
      (wasm-integer code) (wasm-call "native-float-checkpoint")
      (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0)
      (wasm-integer 1) (wasm-null)
      (emit-native-integer-flow-store record)
      (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b))
    ;; Preserve the original invocation, checkpoint and complete arguments.
    (wasm-byte #x42) (wasm-s32 0) (wasm-integer 0)
    (if (= (length inputs) 4)
        (progn (wasm-integer code) (wasm-get (third inputs)) (wasm-get (fourth inputs))
               (wasm-call "native-ieee-binary"))
        (emit-native-ieee-call instruction inputs output name))
    (emit-native-integer-flow-store record)
    (when trial (wasm-byte #x0b))))

(defun emit-native-tiered-instruction-worker (instruction)
  (when *wasm-tiered-values*
    (let* ((opcode (hir-instruction-opcode instruction))
           (inputs (hir-instruction-inputs instruction))
           (output (hir-instruction-output instruction))
           (record (native-value-slot *wasm-tiered-values* output)))
      (cond
        ((and record (member opcode '(:copy :primary :values))) t)
        ((and record (eq opcode :cell-new))
         (if (> (length record) 4)
             (progn (emit-native-integer-flow-operand (first inputs) (svref record 5))
                    (emit-native-integer-flow-store record))
             (progn (wasm-get (first inputs)) (emit-native-tiered-classify record)))
         t)
        ((and record (eq opcode :cell-read))
         (emit-native-tiered-copy (native-value-slot *wasm-tiered-values* (first inputs)) record) t)
        ((and (eq opcode :cell-write) (native-value-slot *wasm-tiered-values* (first inputs)))
         (let ((storage (native-value-slot *wasm-tiered-values* (first inputs))))
           (if (and (> (length storage) 4) (svref storage 5))
               (progn (emit-native-integer-flow-operand (second inputs) (svref storage 5))
                      (emit-native-integer-flow-store storage))
               (emit-native-tiered-copy (native-value-slot *wasm-tiered-values* (second inputs)) storage))
           (when record (emit-native-tiered-copy storage record))) t)
        ((and record (eq opcode :call))
         (cond ((= (length record) 4)
                (emit-native-tiered-update (native-value-slot *wasm-tiered-values* (third inputs))
                                          record (native-tiered-unary instruction)))
               ((and (svref record 5) (integerp (svref record 4)) (>= (svref record 4) 8))
                (emit-native-float-fold instruction inputs output record))
               (t
                (if (eq (svref record 4) :load)
                    (emit-native-aref-snapshot instruction inputs (svref record 5))
                    (progn
                      (wasm-integer (native-flow-opcode instruction
                                      (case (svref record 4) (+ 0) (- 1)
                                        (otherwise (svref record 4)))))
                      (when (svref record 5) (wasm-integer (svref record 5)))
                      (emit-native-integer-flow-operand (third inputs) (svref record 5))
                      (if (fourth inputs)
                          (emit-native-integer-flow-operand (fourth inputs) (svref record 5))
                          (progn (wasm-byte #x42) (wasm-s32 0) (wasm-integer 0) (wasm-null)))
                      (wasm-call (if (svref record 5) "native-float-flow" "native-integer-flow"))))
                (emit-native-integer-flow-store record)))
         t)))))

(defun emit-native-tiered-comparison (instruction &optional raw)
  (when *wasm-tiered-comparisons*
    (emit-native-tiered-comparison-worker instruction raw)))

(defun emit-native-tiered-comparison-worker (instruction raw)
  (let ((plan (and *wasm-tiered-comparisons* (gethash instruction *wasm-tiered-comparisons*))))
    (when plan
      (let* ((left (svref plan 0)) (right (svref plan 1)) (name (svref plan 4))
             (inputs (hir-instruction-inputs instruction))
             (flow (or (> (length left) 4) (> (length right) 4))))
        ;; A plain operand paired with an integer flow only needs an i31
        ;; shape test. Keep its evaluated object for the original miss.
        (loop for index from 0 below 2 for value in (cddr inputs) do
          (let* ((record (svref plan index)) (cached (cdr (assoc record *wasm-loop-comparison-cache*))))
            (cond (cached (if (integerp (car cached)) (wasm-integer 1) (wasm-local (svref (cdr cached) 0))))
                  ((and flow (svref plan (+ 2 index)))
                   (wasm-get value) (wasm-byte #x22) (wasm-u32 (svref record 3))
                   (wasm-gc #x1a) (wasm-gc #x14 #x6c))
                  ((> (length record) 4)
                   (wasm-local (svref record 0)) (wasm-integer 0) (wasm-byte #x47))
                  (t
                   (when (svref plan (+ 2 index))
                     (wasm-get value) (emit-native-tiered-classify record))
                   (wasm-local (svref record 0)) (wasm-integer 2) (wasm-byte #x47)))))
        (wasm-byte #x71)
        (wasm-byte #x04) (wasm-type :i32)
        ;; The ordinary ordered inline worker has no poll. Other canonical
        ;; comparison workers retain the checked standard call's checkpoint.
        (when (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call)
          (wasm-call "native-poll"))
        (unless flow
          (wasm-local (svref left 0)) (wasm-byte #x45)
          (wasm-local (svref right 0)) (wasm-byte #x45) (wasm-byte #x71)
          (wasm-byte #x04) (wasm-type :i32)
          (emit-native-tiered-small left) (emit-native-tiered-small right)
          (wasm-byte (ecase name (< #x48) (> #x4a) (<= #x4c) (>= #x4e) ((= /=) #x46)))
          (when (eq name '/=) (wasm-byte #x45))
          (wasm-byte #x05))
        (dotimes (index 2)
          (let* ((record (svref plan index)) (cached (cdr (assoc record *wasm-loop-comparison-cache*))))
            (cond (cached (if (integerp (car cached))
                              (progn (wasm-byte #x42) (wasm-s64 (car cached)))
                              (wasm-local (svref (cdr cached) 2))))
                  ((and flow (svref plan (+ 2 index)))
                   (wasm-local (svref record 3)) (wasm-gc #x1a)
                   (wasm-gc #x16 #x6c) (wasm-gc #x1d) (wasm-byte #xac))
                  (t (emit-native-tiered-i64 record)))))
        (wasm-byte (ecase name (< #x53) (> #x55) (<= #x57) (>= #x59) (= #x51) (/= #x52)))
        (unless flow (wasm-byte #x0b))
        (wasm-byte #x05)
        (let ((standard (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call)))
          (when standard (wasm-integer (native-canonical-builtin-code name)))
          (dotimes (index 2)
            (let* ((record (svref plan index)) (cached (cdr (assoc record *wasm-loop-comparison-cache*))))
              (cond (cached (if (integerp (car cached)) (wasm-literal (car cached))
                                (wasm-local (svref (cdr cached) 3))))
                    ((and flow (svref plan (+ 2 index))) (wasm-local (svref record 3)))
                    ((> (length record) 4)
                     (emit-native-integer-flow-get record) (wasm-call "native-integer-flow-box"))
                    (t (emit-native-tiered-materialize record)))))
          (unless standard (wasm-integer (position name '(< > <= >=))))
          (wasm-call (if standard "native-standard-call2" "native-ordered-compare-inline")))
        (wasm-byte #xd1) (wasm-byte #x45) (wasm-byte #x0b)
        (unless raw (wasm-call "native-boolean")))
      t)))

(defun native-plan-unboxed-arguments (function blocks offset)
  "Reserve i64 locals for repeated scalar reads of immutable arguments.
The emitter initializes a candidate only at a real entry read, preserving
earlier validation and effects. Captured landing entries and entry backedges
keep the ordinary representation. HIR and snapshots stay boxed."
  (declare (type simple-vector function) (type list blocks) (type (unsigned-byte 32) offset))
  (when (or (>= (hir-function-debug-level function) 2)
            (hir-block-predecessors (hir-function-entry function))
            (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*)))
    (return-from native-plan-unboxed-arguments (values nil 0)))
  ;; Without a scalar operation in the entry there can be no dominating
  ;; first read. Skip the whole-function scan for that common case.
  (unless (some (lambda (instruction)
                  (let ((kind (gethash instruction *wasm-inline-simple-calls*)))
                    (or (integerp kind) (member kind '(:evenp :oddp)))))
                (hir-block-instructions (hir-function-entry function)))
    (return-from native-plan-unboxed-arguments (values nil 0)))
  (let ((counts nil) (chosen nil) (table nil) (count 0) (fuel 4096))
    (declare (type (or null hash-table) counts chosen) (type (or null simple-vector) table)
             (type (unsigned-byte 32) count) (type (integer -1 4096) fuel))
    (labels ((observe (value entryp)
               (let* ((source (native-predicate-source value *wasm-reused-values*))
                      (producer (hir-value-producer source)))
                 (when (and (%hir-instruction-p producer)
                            (eq (hir-instruction-opcode producer) :argument)
                            (zerop (hir-instruction-safety-level producer)))
                   (let ((width (native-compute-integer-width value)))
                     (when width
                       (unless counts (setq counts (make-hash-table :test 'eq)))
                       (let ((record (or (gethash source counts)
                                         (setf (gethash source counts) (vector 0 nil width)))))
                         (incf (svref record 0))
                         (setf (svref record 2) (max width (svref record 2)))
                         (when entryp (setf (svref record 1) t)))))))))
      (dolist (block blocks)
        (let* ((entryp (eq block (hir-function-entry function)))
               (test (and *wasm-branch-tests* (gethash (hir-block-terminator block) *wasm-branch-tests*)))
               (fused (second test)))
          (dolist (instruction (hir-block-instructions block))
            (when (minusp (decf fuel)) (return-from native-plan-unboxed-arguments (values nil 0)))
            (let* ((output (hir-instruction-output instruction))
                   (inputs (hir-instruction-inputs instruction))
                   (kind (and (eq (hir-instruction-opcode instruction) :call)
                              (gethash instruction *wasm-inline-simple-calls*))))
              (when (and (or (integerp kind) (member kind '(:evenp :oddp)))
                         (or (eq instruction fused) (native-value-slot *wasm-live-values* output))
                         (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output)))
                         (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output))))
                ;; Vector accesses use boxed indices. Both shift emitters
                ;; can supply the count as a constant instead of reading it.
                (if (and (member kind '(#x86 #x87))
                         (or (and *wasm-proven-integer-arithmetic*
                                  (gethash instruction *wasm-proven-integer-arithmetic*))
                             (native-exact-shift-count
                               (if *wasm-inferred-types* (gethash (fourth inputs) *wasm-inferred-types* t)
                                   (hir-value-type (fourth inputs))))))
                    (observe (third inputs) entryp)
                    (dolist (input (cddr inputs)) (observe input entryp)))))))))
    (when counts
      (maphash (lambda (source record)
                 (when (and (>= (svref record 0) 2) (svref record 1))
                   (unless chosen (setq chosen (make-hash-table :test 'eq)
                                        table (native-value-table function)))
                   (compiler-statistic :planning/unboxed-argument (svref record 2))
                   (setf (gethash source chosen) (vector (+ offset count) source (svref record 2) nil :argument))
                   (incf count))) counts))
    (when chosen
      (dolist (value (hir-function-values function))
        (let ((record (gethash (native-predicate-source value *wasm-reused-values*) chosen)))
          (when record (setf (native-value-slot table value) record)))))
    (values table count)))

(defun native-cell-input-width (value table)
  ;; Follow single-value copies to their executable check or proved arithmetic
  ;; producer. A checked Lisp fixnum fits i64, including a boxed fixnum.
  (or (and *wasm-proven-cell-types*
           (native-type-integer-width (gethash value *wasm-proven-cell-types* t)))
      (let* ((source (native-tiered-source value))
             (literal (and source (native-i31-literal source)))
             (record (and source table (native-value-slot table source))))
        (cond (literal (1+ (integer-length literal)))
              ((and source *wasm-checked-integer-copies*
                    (gethash source *wasm-checked-integer-copies*)) 64)
              ((and record (eq (svref record 4) :result) (eq source (svref record 1))
                    *wasm-proven-integer-arithmetic*
                    (gethash (hir-value-producer source) *wasm-proven-integer-arithmetic*))
               (svref record 2))))))

(defun native-plan-unboxed-cell-values (function blocks table count offset structured)
  "Keep structurally private integer cells scalar across loop backedges.
All writes must fit i64; read results get separate SSA snapshots so a later
write cannot change an earlier observation. Positive SAFETY requires executable
initializer and store facts, independently of declarations. Unknown uses keep boxes."
  (declare (type simple-vector function) (type list blocks)
           (type (or null simple-vector) table) (type (unsigned-byte 32) count offset))
  (let ((cells nil) (fuel 4096) (chosen nil) (emitted (make-hash-table :test 'eq)))
    (declare (type (or null simple-vector) cells) (type (integer -1 4096) fuel))
    (dolist (block blocks)
      (when (minusp (decf fuel))
        (return-from native-plan-unboxed-cell-values (values table count)))
      (setf (gethash block emitted) t)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel))
          (return-from native-plan-unboxed-cell-values (values table count)))
        (let ((cell (hir-instruction-output instruction)))
          (when (and (eq (hir-instruction-opcode instruction) :cell-new)
                     (native-value-slot *wasm-local-cells* cell)
                     (native-value-slot *wasm-live-values* cell)
                     (or (zerop (hir-instruction-safety-level instruction))
                         (and (plusp (hir-instruction-safety-level instruction))
                              *wasm-optimization-barriers*
                              (not (gethash cell *wasm-optimization-barriers*))
                              (eq (hir-value-kind (first (hir-instruction-inputs instruction))) :single))))
            (let* ((provenp (plusp (hir-instruction-safety-level instruction)))
                   (width (if provenp
                              (native-cell-input-width (first (hir-instruction-inputs instruction)) table)
                              (native-compute-integer-width (first (hir-instruction-inputs instruction))))))
              (when (and width (<= width 64))
                (unless cells (setq cells (native-value-table function)))
                (setf (native-value-slot cells cell) (vector width 0 0 nil provenp nil))))))))
    (unless cells (return-from native-plan-unboxed-cell-values (values table count)))
    (dolist (plan (when (and structured table *wasm-checked-integer-copies* *wasm-branch-tests*)
                   (native-plan-checked-loop-cells function structured table)))
      (let ((record (native-value-slot cells (car plan))))
        (when (and record (svref record 4)) (setf (svref record 5) (cdr plan)))))
    ;; Inspect operands rather than trusting client-visible capture flags.
    (dolist (block (hir-function-blocks function))
      (when (minusp (decf fuel))
        (return-from native-plan-unboxed-cell-values (values table count)))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (when (minusp (decf fuel))
          (return-from native-plan-unboxed-cell-values (values table count)))
        (let* ((opcode (hir-instruction-opcode instruction)) (inputs (hir-instruction-inputs instruction))
               (kind (and (eq opcode :call) (gethash instruction *wasm-inline-simple-calls*))))
          (when (or (integerp kind) (member kind '(:evenp :oddp)))
            (dolist (input (cddr inputs))
              (when (minusp (decf fuel))
                (return-from native-plan-unboxed-cell-values (values table count)))
              (let* ((source (native-predicate-source input *wasm-reused-values*))
                     (producer (hir-value-producer source))
                     (cell (and (%hir-instruction-p producer)
                                (eq (hir-instruction-opcode producer) :cell-read)
                                (first (hir-instruction-inputs producer))))
                     (record (and cell (native-value-slot cells cell))))
                (when record (setf (svref record 3) t)))))
          (loop for input in inputs for index from 0 do
            (when (minusp (decf fuel))
              (return-from native-plan-unboxed-cell-values (values table count)))
            (let ((record (native-value-slot cells input)))
              (when record
                (cond
                  ((and (svref record 4)
                        (or (not (gethash block emitted))
                            (not (hir-instruction-output instruction))
                            (not (eq (hir-value-kind (hir-instruction-output instruction)) :single))))
                   (setf (native-value-slot cells input) nil))
                  ((and (eq opcode :cell-read) (zerop index))
                   (if (and *wasm-checked-integer-copies*
                            (gethash (hir-instruction-output instruction) *wasm-checked-integer-copies*))
                       (setf (native-value-slot cells input) nil)
                       (incf (svref record 1))))
                  ((and (eq opcode :cell-write) (zerop index)
                        (or (svref record 4) (zerop (hir-instruction-safety-level instruction))))
                   (let ((width (cond ((eq instruction (svref record 5)) 64)
                                      ((svref record 4)
                                       (and (eq (hir-value-kind (second inputs)) :single)
                                            (native-cell-input-width (second inputs) table)))
                                      (t (native-compute-integer-width (second inputs))))))
                     (if (and width (<= width 64))
                         (progn (setf (svref record 0) (max width (svref record 0)))
                                (incf (svref record 2)))
                         (setf (native-value-slot cells input) nil))))
                  (t (setf (native-value-slot cells input) nil)))))))))
    (dolist (value (hir-function-values function))
      (let ((record (native-value-slot cells value)))
        (when (and record (plusp (svref record 1)) (plusp (svref record 2)) (svref record 3))
          (unless table (setq table (native-value-table function)))
          (compiler-statistic :planning/unboxed-cell (svref record 0))
          (setq chosen t)
          (setf (native-value-slot table value)
            (vector (+ offset count) value (svref record 0) nil :cell 0
                    (svref record 4) (not (null (svref record 5)))))
          (incf count))))
    (unless chosen (return-from native-plan-unboxed-cell-values (values table count)))
    (when table
      (dolist (block blocks)
        (dolist (instruction (hir-block-instructions block))
          (let* ((opcode (hir-instruction-opcode instruction))
                 (output (hir-instruction-output instruction))
                 (cell (and (member opcode '(:cell-read :cell-write))
                            (native-value-slot table (first (hir-instruction-inputs instruction))))))
            (when (and cell (eq (svref cell 4) :cell)
                       (native-value-slot *wasm-live-values* output)
                       (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output)))
                       (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output))))
              (setf (native-value-slot table output)
                (if (svref cell 7)
                    (vector (+ offset count) output (svref cell 2) nil :result 0 'fixnum '(:canonical))
                    (vector (+ offset count) output (svref cell 2) nil :result 0)))
              (incf count))))))
    (values table count)))

(defun native-snapshot-source (instruction)
  (let ((inputs (hir-instruction-inputs instruction)))
    (when (and (eq (hir-instruction-opcode instruction) :call)
               (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call)
               (fourth inputs) (null (cddddr inputs))
               (eq (native-scalar-call-name inputs) 'aref)
               (not (native-vector-call-width inputs (hir-instruction-safety-level instruction))))
      :load)))

(defun native-snapshot-masks (function blocks &optional forward)
  ;; Admit only a single same-block path to the checked mask.
  ;; The ordinary reference locals carry the miss arm through SSA copies.
  (let ((masks nil) (uses nil) (fuel 4096))
    (dolist (block blocks)
      (dolist (instruction (hir-block-instructions block))
        (when (minusp (decf fuel)) (return-from native-snapshot-masks nil))
        (when (eq (gethash instruction *wasm-inline-simple-calls*) :logand-general)
          (push (cons block instruction) masks))))
    (unless masks (return-from native-snapshot-masks nil))
    (setq uses (native-value-table function))
    (let ((plans (make-hash-table :test 'eq)) (owners (make-hash-table :test 'eq)))
      (dolist (block (hir-function-blocks function))
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (when (minusp (decf fuel)) (return-from native-snapshot-masks nil))
          (setf (gethash instruction owners) block)
          (dolist (input (hir-instruction-inputs instruction))
            (when (minusp (decf fuel)) (return-from native-snapshot-masks nil))
            (setf (native-value-slot uses input)
                  (if (native-value-slot uses input) :shared instruction)))))
      (dolist (entry masks)
        (let* ((block (car entry)) (mask-call (cdr entry))
               (output (hir-instruction-output mask-call))
               (operands (cddr (hir-instruction-inputs mask-call))))
          (when (and (native-value-slot *wasm-live-values* output)
                     (native-value-slot *wasm-scalar-groups* output)
                     (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output)))
                     (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output))))
            (loop for (value mask-input) in (list operands (reverse operands))
                  for mask = (hir-primary-constant mask-input)
                  when (and (integerp mask) (<= 0 mask 9223372036854775807)) do
              (let ((consumer mask-call))
                (dotimes (depth 16)
                  (when (minusp (decf fuel)) (return-from native-snapshot-masks nil))
                  (let ((use (native-value-slot uses value))
                        (producer (hir-value-producer value)))
                    (unless (and (eq consumer use)
                                 (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value)))
                                 (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value)))
                                 (not (and *wasm-checked-integer-copies*
                                           (gethash value *wasm-checked-integer-copies*))))
                      (return))
                    (when (and forward (eq producer block))
                      (setf (gethash block plans) :join
                            (gethash mask-call plans) (cons value mask))
                      (return))
                    (unless (and (eq block (gethash producer owners)) (%hir-instruction-p producer))
                      (return))
                    (cond
                      ((or (eq (hir-instruction-opcode producer) :copy)
                           (and (eq (hir-instruction-opcode producer) :primary)
                                (native-value-slot *wasm-scalar-groups*
                                  (first (hir-instruction-inputs producer)))))
                       (setq consumer producer value (first (hir-instruction-inputs producer))))
                      (t
                       (let ((source (and (native-value-slot *wasm-scalar-groups* value)
                                          (native-snapshot-source producer))))
                         (when source
                           (setf (gethash producer plans) source
                                 (gethash mask-call plans) (cons value mask))))
                       (return))))))))))
      plans)))

(defun native-snapshot-operand (value table &optional guarded)
  (let* ((source (native-predicate-source value *wasm-reused-values* guarded))
         (producer (hir-value-producer source))
         (source (if (eq (gethash producer *wasm-inline-simple-calls*) :left)
                     (native-predicate-source (third (hir-instruction-inputs producer)) *wasm-reused-values* guarded)
                     source))
         (record (and table (native-value-slot table source))))
    (if (and record (eq (svref record 4) :result))
        (values record (if (> (length record) 6) (svref record 6)
                         (list 'signed-byte (svref record 2))))
        (let ((literal (hir-primary-constant value)))
          (when (and (integerp literal) (<= -9223372036854775808 literal 9223372036854775807))
            (values literal (hir-constant-type literal)))))))

(defun native-snapshot-bit-measure (instruction inputs kind table policy)
  (when (and (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*))
    (let ((name (native-scalar-call-name inputs)) (operand (third inputs)))
      (when (eq name (if (eq kind :integer-length) 'integer-length 'logcount))
        (multiple-value-bind (source source-type) (native-snapshot-operand operand table)
          ;; With boxed ingress the existing helper is usually smaller.
          ;; Speed-oriented callers can use the ordinary dual-tier extractor.
          (when (or source (> (logand policy 3) (logand 3 (ash policy -2))))
            (multiple-value-bind (type sign)
                (hir-integer-bit-measure-type
                  (or source-type
                      (cond ((zerop (hir-instruction-safety-level instruction))
                             (if *wasm-inferred-types* (native-hoist-type operand)
                                 (hir-value-type operand)))
                            (*wasm-proven-integer-operands*
                             ;; The executable fact covers the observed operand
                             ;; and supplies the sign used by the raw operation.
                             (gethash operand *wasm-proven-integer-operands* t)))))
              (when type
                (values (list :bit-measure name sign source)
                        type (native-type-integer-width type))))))))))

(defun native-snapshot-integer-operation (instruction inputs kind table)
  (when (and table (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
             (<= 3 (length inputs) 6) (member kind '(:logand-general :ash-general :standard-call)))
    (let* ((name (native-standard-operation (second inputs)))
           (operands (cddr inputs))
           (arity (length operands))
           (opcode (case name
                     ((logand logior logxor)
                      (when (<= 2 arity)
                        (case name (logand #x83) (logior #x84) (logxor #x85))))
                     ((+ - * ash) (when (= arity 2)
                                    (case name (+ #x7c) (- #x7d) (* #x7e) (ash #x86))))
                     (lognot (when (= arity 1) #x85)))))
      (when (and opcode (eq name (native-scalar-call-name inputs))
                 (eql (standard-function-result-count name arity) 1))
        (let ((sources nil) (types nil) (typed-source nil))
          (dolist (operand operands)
            (multiple-value-bind (source type) (native-snapshot-operand operand table t)
              (unless source (return-from native-snapshot-integer-operation nil))
              (push source sources)
              (push type types)
              (when (and (vectorp source) (> (length source) 6)) (setq typed-source t))))
          (when typed-source
            (setq sources (nreverse sources) types (nreverse types))
            (let* ((type (hir-inline-result-type name types))
                   (width (native-type-integer-width type))
                   (shift (and (eq name 'ash) (native-exact-shift-count (second types))))
                   (poll (cond ((and (member name '(logand logior logxor)) (<= 2 arity 3)) :bit)
                               ((eq kind :standard-call)
                                (cond ((or (= arity 4) (eq name 'lognot)) :apply)
                                      ((= arity 3) t)
                                      (t (not (every #'native-integer-width operands))))))))
              (when (and width (<= width 64)
                         (or (not (eq name 'ash))
                             shift))
                (values (list (if (and shift (minusp shift)) #x87 opcode)
                              poll (when shift (abs shift))
                              (cond (shift (list (first sources)))
                                    ((eq name 'lognot) (list (first sources) -1))
                                    (t sources)))
                        type width)))))))))

(defun native-snapshot-literal-field (instruction function table fuel indexes)
  (let ((inputs (hir-instruction-inputs instruction)))
    (when (and (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*)
               (eq (native-standard-operation (second inputs)) 'ldb)
               (plusp (car fuel)))
      (let ((source (native-snapshot-operand (fourth inputs) table t)))
        (when source
          (let ((type (hir-literal-byte-field-type instruction function *wasm-optimization-barriers* fuel nil indexes)))
            (when type
              (values (list :literal-field (third type) source)
                      type (native-type-integer-width type)))))))))

(defun native-unboxed-join-input-p (record)
  (and record (eq (svref record 4) :result)
       ;; This join's materializer handles the wide recipe.
       (not (native-canonical-integer-result-p record))
       (not (native-immediate-integer-result-p record))))

(defun native-plan-unboxed-join (block table offset status reachable)
  (let ((parameter (first (hir-block-parameters block)))
        (incoming (hir-block-predecessors block))
        (type nil) (width 0) (boxed nil))
    (when (and parameter (cdr incoming)
               (native-value-slot *wasm-live-values* parameter)
               (native-value-slot *wasm-scalar-groups* parameter))
      ;; The completed acyclic order makes the inputs available before the
      ;; join. Check every predecessor, including any statically dead edge.
      (loop for predecessor in incoming repeat 4
            for end = (hir-block-terminator predecessor)
            for value = (case (hir-instruction-opcode end)
                          (:jump (first (hir-instruction-inputs end)))
                          (:block-return (third (hir-instruction-inputs end))))
            for record = (and value (native-value-slot table (native-predicate-source value *wasm-reused-values*)))
            for rest on incoming do
        (unless (and value (native-value-slot *wasm-scalar-groups* value)
                     (gethash predecessor reachable)
                     (eq block (first (hir-instruction-attributes end))))
          (return-from native-plan-unboxed-join nil))
        (cond ((native-unboxed-join-input-p record)
               (setq width (max width (svref record 2))
                     type (hir-type-join type (if (> (length record) 6) (svref record 6)
                                                (list 'signed-byte (svref record 2))))))
              ((and status (not (and record (eq (svref record 4) :array-snapshot))))
               (setq boxed t))
              (t (return-from native-plan-unboxed-join nil)))
        (unless (cdr rest)
          (return (when (plusp width)
                    (if boxed (vector offset parameter width nil :array-snapshot 0 status)
                        (vector offset parameter width nil :result 0 type)))))))))

(defun native-plan-unboxed-single-edges (blocks table offset count fuel)
  (declare (type simple-vector table) (type list blocks)
           (type (unsigned-byte 32) offset count))
  (let ((inputs nil) (parameters nil))
    ;; Scan emitted predecessors so a recorded input names the edge that
    ;; will actually store the result. Structural extra edges still veto it.
    (dolist (predecessor blocks)
      (when (minusp (decf fuel))
        (return-from native-plan-unboxed-single-edges count))
      (let* ((end (hir-block-terminator predecessor))
             (value (case (hir-instruction-opcode end)
                      (:jump (first (hir-instruction-inputs end)))
                      (:block-return (third (hir-instruction-inputs end)))))
             (block (and value (first (hir-instruction-attributes end))))
             (parameter (and block (first (hir-block-parameters block))))
             (incoming (and parameter (hir-block-predecessors block))))
        (when (and parameter (eq predecessor (first incoming)) (null (cdr incoming))
                   (native-value-slot *wasm-live-values* parameter)
                   (native-value-slot *wasm-scalar-groups* parameter)
                   (native-value-slot *wasm-scalar-groups* value)
                   (not (native-value-slot table parameter)))
          (unless inputs (setq inputs (make-hash-table :test 'eq)))
          (setf (gethash parameter inputs) value)
          (push parameter parameters))))
    ;; Nested BLOCK exits need not follow block-ID order. Resolve each edge
    ;; from an already admitted raw result, without following checked copies
    ;; or sharing a mutable local across successive observations.
    (dolist (parameter parameters count)
      (let ((path nil) (value parameter))
        (loop
          (when (minusp (decf fuel))
            (return-from native-plan-unboxed-single-edges count))
          (let ((record (native-value-slot table value))
                (input (gethash value inputs)))
            (cond ((native-unboxed-join-input-p record)
                   (dolist (target path)
                     (setf (native-value-slot table target)
                           (vector (+ offset count) target (svref record 2) nil :result 0
                                   (if (> (length record) 6) (svref record 6)
                                       (list 'signed-byte (svref record 2)))))
                     (incf count))
                   (return))
                  (input
                   ;; A second visit with no result is a cycle or a path
                   ;; already found to have no exact producer.
                   (remhash value inputs)
                   (push value path)
                   (setq value input))
                  (t (return)))))))))

(defun native-float-call-op (instruction &optional flow)
  (when (and (%hir-instruction-p instruction)
             (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call))
    (let* ((inputs (hir-instruction-inputs instruction))
           (count (length inputs)) (name (native-scalar-call-name inputs)))
      ;; The fixed pair ABI takes two arguments or unary negation. A
      ;; tiered flow can instead retain every operand of a short named
      ;; IEEE call until the one checkpoint following evaluation.
      (or (case count
            (3 (when (eq name '-) 3))
            (4 (case name (+ 0) (- 1) (* 2))))
          ;; Skip named folds that cannot satisfy the first-pair witness
          ;; or would have to rebox an unsupported literal on every visit.
          (when (and flow (<= 3 count 6) (member name '(+ - * / abs))
                     (native-ieee-call-p instruction)
                     (let ((policy (hir-function-optimization-policy
                                    (hir-value-owner (hir-instruction-output instruction)))))
                       (and (plusp (logand policy 3)) (< (logand 3 (ash policy -2)) 3)
                            (< (ash policy -4) 3)))
                     (not (and (integerp (hir-primary-constant (third inputs)))
                               (or (= count 3) (integerp (hir-primary-constant (fourth inputs))))))
                     (loop for arg in (cddr inputs) always
                       (multiple-value-bind (literal known) (hir-primary-constant arg)
                         (or (not known) (typep literal '(or (signed-byte 31) float))))))
            (case name (+ 8) (- 9) (* 10) (/ 11) (abs (and (= count 3) 12))))))))

(defun native-float-type-precision (type)
  (case type ((single-float short-float) 3) ((double-float long-float) 4)))

(defun native-float-precision (value)
  (or (and *wasm-inferred-types* (native-float-type-precision (gethash value *wasm-inferred-types*)))
      (native-float-type-precision (hir-value-type value))
      (typecase (hir-primary-constant value) (single-float 3) (double-float 4))))

(defun native-float-array-precision (value)
  ;; AREF checks rank and actual storage at the observation. This hint only
  ;; chooses which payload the checked read will accept.
  (flet ((hint (type)
           (when (and (consp type) (consp (cdr type))
                      (member (first type) '(array simple-array vector)))
             (native-float-type-precision (second type)))))
    (or (hint (hir-value-type value))
        (and *wasm-inferred-types* (hint (gethash value *wasm-inferred-types*))))))

(defun native-scalar-pair-plans (function candidates)
  ;; A precision hint buys a guarded operation, never an unchecked extraction.
  ;; A hit may omit its box only when the complete use scan finds a single
  ;; same-block consumer through transparent one-value forwarding.
  (let ((fuel 4096) (uses (native-value-table function)) (owners (make-hash-table :test 'eq))
          (claimed (make-hash-table :test 'eq)) (plans nil))
    (dolist (block (hir-function-blocks function))
      (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
        (when (minusp (decf fuel)) (return-from native-scalar-pair-plans nil))
        (setf (gethash instruction owners) block)

        (dolist (value (hir-instruction-inputs instruction))
          (when (minusp (decf fuel)) (return-from native-scalar-pair-plans nil))
          ;; Predicate reuse can create additional users of a producer.
          (let ((value (or (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value)) value)))
            (setf (native-value-slot uses value)
                  (if (native-value-slot uses value) :shared instruction))))))
    (dolist (candidate candidates)
      (destructuring-bind (block producer kind) candidate
        (when (and kind (native-float-call-op producer) (not (gethash producer claimed)))
          (let ((value (hir-instruction-output producer)))
            (when (native-value-slot *wasm-scalar-groups* value)
              (dotimes (depth 16)
                (let ((use (native-value-slot uses value)))
                  (unless (and use (eq (gethash use owners) block)
                               (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value)))
                               (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))))
                    (return))
                  (case (hir-instruction-opcode use)
                    ((:primary :copy) (setq value (hir-instruction-output use)))
                    (:call
                     (when (and (native-float-call-op use) (not (gethash use claimed))
                                (eq (third (hir-instruction-inputs use)) value)
                                (native-value-slot *wasm-scalar-groups* (hir-instruction-output use)))
                       (setf (gethash use claimed) producer (gethash producer claimed) use)
                       (push (list producer kind use) plans))
                     (return))
                    (otherwise (return))))))))))
    (values plans claimed)))

(defun native-plan-unboxed-values (function blocks offset forward structured)
  "Choose transient i64 storage for proven bounded results and their aliases.
Arithmetic uses overflow-safe canonical plans. Fused character reads use the
shared target CHAR-CODE result rule while retaining the checked read. Generic
Lisp uses materialize the number; arithmetic consumers read it directly."
  (declare (type simple-vector function) (type list blocks) (type (unsigned-byte 32) offset))
  (when (or (>= (hir-function-debug-level function) 2)
            (hir-block-predecessors (hir-function-entry function))
            (and *wasm-optimization-barriers* (gethash function *wasm-optimization-barriers*)))
    (return-from native-plan-unboxed-values (values nil 0 0)))
  (multiple-value-bind (table count) (native-plan-unboxed-arguments function blocks offset)
    (declare (type (or null simple-vector) table) (type (unsigned-byte 32) count))
    (let* ((field-fuel (list 16384)) (field-indexes nil) (fuel 4096)
          (statuses 0) (typed-result-p nil) (reachable nil) (stores nil) (float-candidates nil) (array-hint nil)
          (policy (hir-function-optimization-policy function))

          (float-enabled (and (null *wasm-fixed-call-emitter*) (null *wasm-closed-worker-functions*)
                              (/= 3 (logand 3 (ash (hir-function-optimization-policy function) -2)))))
          (forward (and forward (not *wasm-dynamic-bindings*)))
          (masks (when (and *wasm-snapshot-mask-functions*
                            (gethash (hir-function-entry function) *wasm-snapshot-mask-functions*))
                   (native-snapshot-masks function blocks forward))))
      (declare (type (integer -5 16384) fuel))
      (dolist (block blocks)
        (when (and forward typed-result-p (cdr (hir-block-predecessors block)))
          (when (null reachable)
            (setq reachable (make-hash-table :test 'eq))
            (dolist (candidate blocks)
              (when (minusp (decf fuel))
                (return-from native-plan-unboxed-values (values nil 0 0)))
              (setf (gethash candidate reachable) t)))
          (when (minusp (decf fuel 5))
            (return-from native-plan-unboxed-values (values nil 0 0)))
          (let ((join (native-plan-unboxed-join block table (+ offset count)
                        (when (and masks (gethash block masks)) (+ offset statuses)) reachable)))
            (when join
              (incf count)
              (when (eq (svref join 4) :array-snapshot) (incf statuses))
              (setf (native-value-slot table (svref join 1)) join))))
        (dolist (instruction (hir-block-instructions block))
          ;; A partial plan has not classified aliases or reference uses.
          ;; Discard it rather than emit repeated boxes from incomplete facts.
          (when (minusp (decf fuel)) (return-from native-plan-unboxed-values (values nil 0 0)))
          (let* ((output (hir-instruction-output instruction))
                 (kind (and (eq (hir-instruction-opcode instruction) :call)
                            (gethash instruction *wasm-inline-simple-calls*)))
                 (snapshot (and masks (gethash instruction masks)))
                 (integer-op (and (integerp kind) (>= kind #x60)))
                 (character-code (eq kind :character-code-at))
                 (bit-measure (and (member kind '(:integer-length :standard-call))
                                   (third (hir-instruction-inputs instruction))
                                   (null (cdddr (hir-instruction-inputs instruction)))))
                 (integer-snapshot (and typed-result-p
                                        (member kind '(:logand-general :ash-general :standard-call))))
                 (literal-field
                   (and (eq kind :standard-call)
                        (eq (native-scalar-call-name (hir-instruction-inputs instruction)) 'ldb)
                        ;; Leave the smaller shared return-only fusion eligible.
                        (not (or (member output (hir-instruction-inputs (hir-block-terminator block)))
                                 (eq output (native-forward-return-source function))))))
                 )

            (when (and float-enabled (not *wasm-dynamic-bindings*) (eq (hir-instruction-opcode instruction) :call)
                       (if (member kind '(:row-major-set :set-svref))
                           (and (not (native-value-slot *wasm-live-values* output))
                                (native-value-slot *wasm-single-calls* output)
                                (not (member instruction *wasm-tail-calls* :test #'eq)))
                           (and (null kind) (native-raw-array-store-p instruction))))
              (push (cons instruction block) stores))
            (when (and float-enabled (eq kind :standard-call))
              (let ((inputs (hir-instruction-inputs instruction)))
                (cond ((native-float-call-op instruction t)
                       (push (list block instruction
                                   (or (native-float-precision output)
                                       (some #'native-float-precision (cddr inputs))))
                             float-candidates))
                      ((and (not array-hint) (eq (native-scalar-call-name inputs) 'aref)
                            (third inputs) (native-float-array-precision (third inputs)))
                       (setq array-hint t)))))
            (when (and (consp snapshot) (%hir-block-p (hir-value-producer (car snapshot)))
                       (not (and table (native-value-slot table (car snapshot)))))
              (setq snapshot nil))
            (when (and output (or snapshot integer-op character-code
                                  bit-measure integer-snapshot literal-field)
                       (native-value-slot *wasm-live-values* output)
                       (native-value-slot *wasm-scalar-groups* output)
                       (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output)))
                       (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output))))
              (multiple-value-bind (plan type bits)
                  (cond ((consp snapshot)
                         (let* ((source (native-value-slot table (car snapshot)))
                                (mask (cdr snapshot))
                                (mask-type (hir-inline-result-type 'logand (list t (hir-constant-type mask)))))
                           (values (if (and source (eq (svref source 4) :result))
                                       (list #x83 nil nil (list source mask))
                                       (list :mask source mask))
                                   mask-type (native-type-integer-width mask-type))))
                        (bit-measure
                         (native-snapshot-bit-measure instruction (hir-instruction-inputs instruction)
                           kind table policy))
                        (literal-field
                         (native-snapshot-literal-field instruction function table field-fuel
                           (or field-indexes (setq field-indexes (make-hash-table :test 'eq)))))
                        (integer-snapshot
                         (native-snapshot-integer-operation instruction (hir-instruction-inputs instruction)
                           kind table)))
                (let* ((character-type (when character-code
                                         (hir-inline-result-type 'char-code '(character))))
                       (proof (and integer-op *wasm-proven-integer-arithmetic*
                                   (gethash instruction *wasm-proven-integer-arithmetic*)))
                       (width (cond
                                    (proof (svref proof 1))
                                    (character-type (native-type-integer-width character-type))
                                    (t 64)))
                       (record
                        (cond ((eq snapshot :load)
                               (prog1 (vector (+ offset count) output 64 nil
                                              :array-snapshot
                                              0 (+ offset statuses) nil)
                                 (incf statuses)))

                              (plan (vector (+ offset count) output bits nil :result 0 type plan))
                              ((and width (<= width 64)
                                    (or integer-op character-type))
                               (if character-type
                                   (vector (+ offset count) output width nil :result 0
                                           character-type)
                                   (vector (+ offset count) output width nil :result 0))))))
                  (when record
                    ;; NATIVE-SNAPSHOT-MASKS proves the unique same-block use.
                    ;; Mark the read only when that exact consumer was admitted.
                    ;; Joined parameters have no AREF producer record.
                    (when (and (eq (first plan) :mask) (second plan)
                               (eq (svref (second plan) 4) :array-snapshot)
                               (> (length (second plan)) 7))
                      (setf (svref (second plan) 7) t))
                    ;; Snapshot arithmetic needs a previously admitted exact
                    ;; typed result. Initial argument records cannot seed it.
                    (when (or plan character-type )
                      (setq typed-result-p t))

                    (unless table (setq table (native-value-table function)))
                    (compiler-statistic :planning/unboxed-result kind)
                    (setf (native-value-slot table output) record)
                    (incf count))))))))
    (multiple-value-setq (table count)
      (native-plan-unboxed-cell-values function blocks table count offset structured))
    (when (and structured table (not *wasm-dynamic-bindings*))
      (setq count (native-plan-unboxed-single-edges blocks table offset count fuel)))
    (when table
      ;; The fusion planner leaves CHAR-CODE as a transparent :LEFT call.
      ;; Its CHAR producer still owns the checked read and its raw snapshot.
      ;; Only that proved one-value forwarding edge may share this storage.
      (dolist (block blocks)
        (dolist (instruction (hir-block-instructions block))
          (when (and (eq (hir-instruction-opcode instruction) :call)
                     (eq (gethash instruction *wasm-inline-simple-calls*) :left))
            (let* ((input (third (hir-instruction-inputs instruction)))
                   (source (native-predicate-source input *wasm-reused-values*))
                   (record (native-value-slot table source)))
              (when (and record (eq (svref record 4) :result)
                         )
                (setf (native-value-slot table (hir-instruction-output instruction)) record))))))
      (dolist (value (hir-function-values function))
        (let* ((source (native-predicate-source value *wasm-reused-values*))
               (record (native-value-slot table source)))
          (when (and record (eq (svref record 4) :result)

                     (or (not (native-canonical-integer-result-p record))
                         (eq source (native-ordinary-snapshot-source value nil nil))))
            (setf (native-value-slot table value) record))))
      ;; Count reference uses after flattening aliases. Keep one original
      ;; box when several consumers would otherwise allocate repeated copies.
      (dolist (block blocks)
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (let* ((opcode (hir-instruction-opcode instruction))
                 (inputs (hir-instruction-inputs instruction))
                 (kind (and (eq opcode :call) (gethash instruction *wasm-inline-simple-calls*)))
                 (output (hir-instruction-output instruction))
                 (alias (and output (native-value-slot table output)))
                 (edge (and (member opcode '(:jump :block-return))
                            (first (hir-instruction-attributes instruction))))
                 (parameter (and edge (first (hir-block-parameters edge))))
                 (join (and parameter (native-value-slot table parameter)))
                 (vectorp (and (eq opcode :call) (gethash instruction *wasm-inline-vector-calls*))))
            (unless (or (and (not (and output (native-value-slot *wasm-live-values* output)))
                             (native-removable-p instruction))
                        (and alias (eq (svref alias 4) :result)
                             (or (member opcode '(:copy :primary)) (eq kind :left))))
              (loop for input in inputs for index from 0 do
                (let ((record (native-value-slot table input)))

                  (when (and record (eq (svref record 4) :result)
                             ;; Canonical induction snapshots use cheap boxes
                             ;; at observations, including disjoint exits.
                             (not (native-canonical-integer-result-p record))
                             (not (and join (eq (svref join 1) parameter)
                                       (member (svref join 4) '(:result :array-snapshot))
                                       (= index (if (eq opcode :jump) 0 2))
                                       (native-unboxed-join-input-p record)))

                             (not (and (>= index 2)
                                       (or (integerp kind) (consp kind)
                                           (member kind '(:evenp :oddp :proven-less-int64 :proven-greater-int64
                                                          :proven-not-greater-int64 :proven-not-less-int64)))))
                             (not (and vectorp (= index (1- (length inputs)))))
                             (not (and (= index 3) (native-raw-aref-index instruction inputs kind table
                                                     (not (and alias (eq (svref alias 4) :array-snapshot))))))
                             (not (and (= index 2) (native-raw-array-store instruction table)))
                             (not (and (>= index 2) alias (eq (svref alias 4) :result) (> (length alias) 7)
                                       (let ((plan (svref alias 7)))
                                         (case (first plan)
                                           (:mask nil)
                                           (:bit-measure (and (= index 2) (eq output (svref alias 1))
                                                              (eq record (fourth plan))))
                                           (:literal-field (eq record (third plan)))
                                           (otherwise t)))))
                             (not (and (eq kind :character-code-at) (= index 3)))
                             (not (and (eq opcode :cell-write) (= index 1)
                               (let ((cell (native-value-slot table (first inputs))))
                                 (and cell (eq (svref cell 4) :cell))))))
                    (incf (svref record 5) (if (and (eq opcode :cell-write) (= index 1)) 2 1))))))))))
    (values table count statuses float-candidates stores array-hint))))

(defun native-allocate-float-pairs (function plans tiered table count statuses offset)
  ;; Competing pairs reserve storage only after the complete packet ownership audit.
  (let ((float-pairs nil))
    (dolist (plan plans)
      (destructuring-bind (producer kind consumer) plan
        (let ((output (hir-instruction-output producer)))
          (when (and *wasm-prefer-float-loops* *wasm-loop-call-vetoes* tiered
                     (or (eq (gethash producer *wasm-loop-call-vetoes*) :float-trial)
                         (eq (gethash consumer *wasm-loop-call-vetoes*) :float-trial))
                     (or (native-value-slot tiered output)
                         (native-value-slot tiered (hir-instruction-output consumer))))
            ;; Confirm every surviving flow call in this source's emitted
            ;; workers acquired a direct arm before displacing its local pair.
            (setf (gethash function *wasm-loop-call-vetoes*) :prefer-float
                  (gethash :prefer-float *wasm-loop-call-vetoes*) t))
          (unless (or (and table (or (native-value-slot table output)
                                     (native-value-slot table (hir-instruction-output consumer))))
                      (and tiered (or (native-value-slot tiered output)
                                      (native-value-slot tiered (hir-instruction-output consumer)))))
            (unless table (setq table (native-value-table function)))
            (unless float-pairs (setq float-pairs (make-hash-table :test 'eq)))
            (let ((record (vector (+ offset count) output kind nil :float-snapshot 0 (+ offset statuses))))
              (setf (native-value-slot table output) record
                    (gethash producer float-pairs) record)
              (setf (gethash consumer float-pairs) record))
            (incf count)
            (incf statuses)))))
    (values table count statuses float-pairs)))

(defun native-checked-integer-bound-root (value)
  ;; Only actual checked SSA copies confer authority. Predicate reuse
  ;; can erase the identity of the check and is not a provenance query.
  (dotimes (depth 16)
    (when (gethash value *wasm-checked-integer-copies*)
      (return value))
    (let ((producer (hir-value-producer value)))
      (unless (and (%hir-instruction-p producer)
                   (eq (hir-instruction-opcode producer) :copy))
        (return nil))
      (setq value (first (hir-instruction-inputs producer))))))

(defun native-plan-unboxed-checked-copies (function structured table count offset tiered)
  (unless (and structured *wasm-checked-integer-copies*
               (not (hir-block-predecessors (hir-function-entry function))))
    (return-from native-plan-unboxed-checked-copies (values table count)))
  (let ((fuel 8192) (candidates nil))
    (labels ((charge (n)
               (when (minusp (decf fuel n))
                 (return-from native-plan-unboxed-checked-copies (values table count)))))
      (loop for region across (cdr structured) do
        (charge 1)
        (when region
          (dolist (block (svref region 3))
            (charge 1)
            (let* ((end (hir-block-terminator block)) (branch (native-active-branch-test end)))
              (dolist (instruction (hir-block-instructions block))
                (charge 1)
                (let ((output (hir-instruction-output instruction))
                      (kind (gethash instruction *wasm-inline-simple-calls*)))
                  (when (and (or (and (consp kind) (not (member (car kind) '(:true :false))))
                                 (member kind '(:proven-less-int64 :proven-greater-int64
                                                :proven-not-greater-int64 :proven-not-less-int64)))
                             (or (eq instruction (second branch))
                                 (native-value-slot *wasm-live-values* output))
                             (not (and tiered (gethash instruction tiered)))
                             (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* output)))
                             (not (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* output))))
                    (dolist (operand (cddr (hir-instruction-inputs instruction)))
                      (unless (and table (native-value-slot table operand))
                        (charge 16)
                        (let ((root (native-checked-integer-bound-root operand)))
                          (when (and root (native-value-slot *wasm-live-values* root)
                                     (not (and table (native-value-slot table root)))
                                     (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* root))))
                            (push (cons operand root) candidates)))))))))))))
    ;; Verified SSA dominance covers the selected checked snapshots. Commit
    ;; after scanning so fuel exhaustion never leaves a half-built plan.
    (dolist (candidate candidates)
      (unless table (setq table (native-value-table function)))
      (let* ((root (cdr candidate))
             (record (or (native-value-slot table root)
                         (prog1 (setf (native-value-slot table root)
                                      (vector (+ offset count) root 64 nil :checked-copy))
                           (incf count)))))
        (setf (native-value-slot table (car candidate)) record))))
  (values table count))

(defun native-ordinary-snapshot-p (value raw tiered &optional cellp checkedp)
  ;; These observations keep their ordinary reference representation.
  (when value
    (let ((slot (1+ (hir-value-id value))))
      (and (not (or (and raw (svref raw slot))
                    (and tiered (svref tiered slot))
                    (and *wasm-optimization-barriers* (gethash value *wasm-optimization-barriers*))))
           (if cellp
               (and (svref *wasm-local-cells* slot) (svref *wasm-live-values* slot))
               (and (or (eq (hir-value-kind value) :single) (svref *wasm-scalar-groups* slot))
                    (not (or (and *wasm-reused-values* (svref *wasm-reused-values* slot))
                             (and *wasm-hoisted-values* (svref *wasm-hoisted-values* slot))
                             (and (not checkedp) *wasm-checked-integer-copies*
                                  (gethash value *wasm-checked-integer-copies*))))))))))

(defun native-ordinary-snapshot-source (value raw tiered &optional except)
  ;; Reference copies and scalar PRIMARY preserve identity. A checked copy,
  ;; independent read, or unknown path does not prove the same snapshot.
  (loop repeat 16 do
    (unless (native-ordinary-snapshot-p value (unless (eq value except) raw) tiered) (return nil))
    (let ((producer (hir-value-producer value)))
      (unless (and (%hir-instruction-p producer)
                   (case (hir-instruction-opcode producer)
                     (:copy t)
                     (:primary (native-value-slot *wasm-scalar-groups*
                                  (first (hir-instruction-inputs producer))))))
        (return value))
      (setq value (first (hir-instruction-inputs producer))))))

(defun native-checked-loop-call-p (instruction name arity kind)
  ;; Match the selected operation at every SAFETY. An unchecked integer
  ;; opcode selected from declarations cannot stand in for a checked call.
  (when (and (%hir-instruction-p instruction)
             (eq (hir-instruction-opcode instruction) :call)
             (eql (gethash instruction *wasm-inline-simple-calls*) kind))
    (let ((inputs (hir-instruction-inputs instruction)))
      (and (null (nthcdr (+ 2 arity) inputs)) (nth (1+ arity) inputs)
           (eq (native-scalar-call-name inputs) name)
           (not (member instruction *wasm-tail-calls*))
           (not (gethash instruction *wasm-inline-vector-calls*))
           (eql (standard-function-result-count name arity) 1)))))

(defun native-checked-loop-edges (nodes regions budget &optional allow-head-jump)
  ;; The structured order cuts exits, backedges and child loops. Audit the
  ;; original edges before using that order as a proof. An early departure
  ;; cannot reenter the interior without going through setup and header.
  (let* ((header (first nodes)) (body (second nodes))
         (alive (svref (svref regions (hir-block-id header)) 1))
        (order (make-hash-table :test 'eq)) (setup nil) (latch nil))
    (unless body (return-from native-checked-loop-edges))
    (flet ((charge ()
             (when (minusp (decf (car budget)))
               (return-from native-checked-loop-edges))))
      (loop for block in nodes for position from 0 do
        (charge)
        (when (or (and (eq block header) (hir-block-parameters block))
                  (and regions (not (eq block header)) (svref regions (hir-block-id block))))
          (return-from native-checked-loop-edges))
        (setf (gethash block order) position))
      (dolist (previous (hir-block-predecessors header))
        (charge)
        (let ((end (hir-block-terminator previous)))
          (unless (and (not (eq previous header)) (eq (hir-instruction-opcode end) :jump)
                       (eq (first (hir-instruction-attributes end)) header))
            (return-from native-checked-loop-edges))
          (if (gethash previous order)
              (if latch (return-from native-checked-loop-edges) (setq latch previous))
              (if setup (return-from native-checked-loop-edges) (setq setup previous)))))
      (let* ((end (hir-block-terminator header))
             (targets (hir-instruction-attributes end)))
        (charge) (charge)
        ;; Only a consumer auditing the entire path can defer the test to
        ;; a later block. A jumping header must lead directly to BODY.
        (unless (and setup latch
                     (case (hir-instruction-opcode end)
                       (:jump (and allow-head-jump (eq body (first targets)) (null (rest targets))))
                       (:branch (and (member body targets :test #'eq)
                                     (or (eq allow-head-jump :path)
                                         (not (gethash (if (eq (first targets) body)
                                                           (second targets) (first targets)) order)))))))
          (return-from native-checked-loop-edges)))
      (loop for block in (rest nodes) for position from 1 do
        (unless (hir-block-predecessors block) (return-from native-checked-loop-edges))
        (dolist (previous (hir-block-predecessors block))
          (charge)
          (let ((before (gethash previous order)))
            ;; Structured emission excludes captured landing targets.
            ;; Only the completed entry traversal can discard an edge.
            (unless (or (not (svref alive (hir-block-id previous)))
                        (and before (< before position)
                             (or (eq allow-head-jump :path) (not (eq previous header)) (eq block body))))
              (return-from native-checked-loop-edges))))
        (unless (eq block latch)
          (let* ((end (hir-block-terminator block))
                 (targets (hir-instruction-attributes end)))
            (unless (and targets (member (hir-instruction-opcode end) '(:jump :branch)))
              (return-from native-checked-loop-edges))
            (dolist (target targets)
              (charge)
              (let ((after (gethash target order)))
                (when (and after (<= after position))
                  (return-from native-checked-loop-edges)))))))
      (values setup latch body))))

(defun native-range-call (instruction test)
  ;; Budget the actual checked lowering on i31s. A proof or the binary
  ;; integer entries can omit the usual scalar poll. APPLY charges twice
  ;; and clears values. The shared helper declines debugger evaluation.
  (let* ((inputs (hir-instruction-inputs instruction))
         (output (hir-instruction-output instruction))
         (name (native-scalar-call-name inputs))
         (kind (gethash instruction *wasm-inline-simple-calls*))
         (unary (member name '(not null 1+ 1- plusp minusp zerop char-code char-int))))
    (when (and name kind (native-checked-loop-call-p instruction name (if unary 1 2) kind)
               (not (and *wasm-reference-sites* (gethash instruction *wasm-reference-sites*))))
      (case name
        ((char-code char-int)
         ;; A fused CHAR already supplies the code at the read. CHAR-INT
         ;; still goes through both standard CALL and APPLY observations.
         (when (and (native-value-slot *wasm-scalar-groups* output)
                    (not (native-value-slot *wasm-live-values* (second inputs))))
           (cond ((eq name 'char-int) (when (eq kind :standard-call) (values name 2)))
                 ((eq kind :character-code) (values name 0))
                 ((eq kind :left) (values :left 0)))))
        ((+ - 1+ 1-)
         (let ((flow (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* output)))
               (proof (and *wasm-proven-integer-arithmetic*
                           (gethash instruction *wasm-proven-integer-arithmetic*))))
           (when (native-value-slot *wasm-scalar-groups* output)
             (cond (flow
                    (when (and (> (length flow) 5) (eq name (svref flow 4)) (not (svref flow 5)))
                      (values name 1)))
                   ((eq kind :standard-call)
                    (values name (if (or unary (not (every #'native-integer-width (cddr inputs)))) 1 0)))
                   ((and proof (member kind '(#x7c #x7d)) (eq name (svref proof 2))
                         (member (svref proof 3) '(nil t)))
                    (values name (if (svref proof 3) 1 0)))))))
        ((not null) (when (and (eq kind :null) (member instruction (fifth test))) (values :not 0)))
        (otherwise
         (when (eq instruction (second test))
           (cond ((and (member name '(< > <= >=))
                       (member kind '(:less-real :greater-real :not-less-real :not-greater-real
                                      :proven-less-int64 :proven-greater-int64
                                      :proven-not-less-int64 :proven-not-greater-int64)))
                  (values name 0))
                 ((and (member name '(plusp minusp zerop)) (eq kind :checked-number-predicate))
                  (values name (if (eq name 'zerop) 0 2)))
                 ((and (member name '(plusp minusp zerop = /=)) (consp kind)
                       (member (car kind) '(#x50 #x51 #x52 #x53 #x55))
                       (member (cdr kind) '(0 1 2)))
                  (values name (cdr kind))))))))))

(defun native-range-capture-p (value)
  ;; A checked preheader load of an unassigned binding is already the
  ;; value. For a mutable capture the same load supplies only its cell.
  (let ((record (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value))))
    (and record (eq (svref record 1) :capture)
         (eq (svref record 0) (hir-value-producer value))
         (native-value-slot *wasm-local-cells* value))))

(defun native-range-external-p (value owners nodes)
  ;; Verified dominance covers definitions outside this complete region,
  ;; including inner loops using outer counters. Invariant capture loads
  ;; keep their HIR identity even when emitted in a surrounding prefix.
  (let ((owner (and (%hir-value-p value) (gethash (hir-value-producer value) owners))))
    (and owner (or (not (member owner nodes)) (native-range-capture-p value)))))

(defun native-range-barrier-p (value)
  (or (gethash value *wasm-optimization-barriers*)
      (and *wasm-reused-values* (native-value-slot *wasm-reused-values* value))
      (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* value)
           (not (native-range-capture-p value)))))

(defun native-range-local (value cellp &optional guarded-index)
  ;; Return the live storage itself. Never borrow the SSA temporary used
  ;; to initialize a variable. A checked bound retains its original box.
  (let ((raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* value)))
        (flow (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* value))))
    (when (and (native-value-slot *wasm-live-values* value) (not (native-range-barrier-p value)))
      (if cellp
          (when (native-value-slot *wasm-local-cells* value)
            (cond (flow (and (not raw) (> (length flow) 5) (not (svref flow 5)) flow))
                  ;; A checked i64 cell need not start at zero when the
                  ;; span tests its actual value and post-latch endpoint.
                  (raw (and (eq (svref raw 4) :cell) (svref raw 6) (or guarded-index (svref raw 7)) raw))
                  (t (native-value-slot *wasm-locals* value))))
          (and (not flow) (eq (hir-value-kind value) :single)
               (not (native-value-slot *wasm-inline-constants* value))
               (or (not raw) (and (eq (svref raw 4) :checked-copy) (eq value (svref raw 1))))
               (native-value-slot *wasm-locals* value))))))

(defun native-range-delta (expression base)
  ;; BASE - literal is a translation. Reversing these operands changes
  ;; the coefficient of BASE and can make the sequence oscillate. A
  ;; predicate may use any immediate. Bound EACH displacement here,
  ;; including when large opposite displacements would cancel.
  (when (consp expression)
    (let ((a (second expression)) (b (third expression)))
      (cond ((and (eq (first expression) '+) (eql b base) (typep a '(integer -65536 65536))) a)
            ((and (eql a base) (typep b '(integer -65536 65536)))
             (case (first expression) (+ b) (- (- b))))))))

;; A second continuing test may consume the final update when both
;; failure edges return the same single constant to the same block.
;; Repeating the header must be inert. Neither the private induction
;; cell nor SSA values from the body may be visible after either exit.
(defun native-transfer-final-p (nodes counter exits owners budget)
  (labels ((need (ok) (unless ok (return-from native-transfer-final-p nil)))
           (projection (block)
             (let* ((body (hir-block-instructions block))
                    (literal (first body)) (bundle (second body))
                    (end (hir-block-terminator block)) (args (hir-instruction-inputs end))
                    (targets (hir-instruction-attributes end)))
               (need (and bundle (not (cddr body)) (not (hir-block-parameters block))
                          (eq (hir-instruction-opcode literal) :constant)
                          (member (first (hir-instruction-attributes literal)) '(nil t))
                          (eq (hir-instruction-opcode bundle) :values)
                          (eq (first (hir-instruction-inputs bundle)) (hir-instruction-output literal))
                          (null (rest (hir-instruction-inputs bundle)))
                          (eq (hir-instruction-opcode end) :block-return)
                          (eq (third args) (hir-instruction-output bundle))
                          (first targets) (not (rest targets))
                          (not (native-branch-polls-p block end *wasm-loop-regions*))))
               ;; Both exits must actually emit their BLOCK-RETURN marker.
               (when *wasm-location-builder*
                 (need (eq end (native-emitted-terminator block t))))
               (list (first targets) (first args) (second args)
                     (first (hir-instruction-attributes literal))))))
    (let* ((head (first nodes)) (end (hir-block-terminator head))
           (test (native-active-branch-test end)) (after nil))
      (need (and (eq (hir-instruction-opcode end) :branch)
                 (every #'eq (projection (first exits)) (projection (second exits)))))
      (dolist (ins (hir-block-instructions head))
        (let ((op (hir-instruction-opcode ins)))
          (need (case op
                  ((:constant :cell-read :copy :primary) t)
                  (:function-reference (native-removable-p ins))
                  (:call (multiple-value-bind (name units) (native-range-call ins test)
                           (and (eql units 0) (member name '(:not < <= > >= /=)))))))))
      (dolist (block (rest nodes))
        (if after
            (dolist (ins (hir-block-instructions block))
              (need (case (hir-instruction-opcode ins)
                      ((:constant :copy :primary :values) t)
                      (:cell-write (eq counter (first (hir-instruction-inputs ins)))))))
            (when (eq (hir-instruction-opcode (hir-block-terminator block)) :branch)
              (setq after t))))
      (need after))
    ;; Distinct sources keep the ordinary last iteration. Two clears
    ;; agree immediately. For retained sites, record both origins plus
    ;; slots for the decline immediate and guard to check after emission.
    (let ((sites (if *wasm-location-builder*
                     (let ((a (hir-instruction-origin (hir-block-terminator (first exits))))
                           (b (hir-instruction-origin (hir-block-terminator (second exits)))))
                       (if (hir-location-p a)
                           (when (and (hir-location-p b)
                                      (or (eq a b) (adjacent-location-p (cddr a) (cddr b))))
                             (list a b nil nil))
                           (not (hir-location-p b))))
                     t)))
      (need sites)
      (dolist (block (hir-function-blocks *wasm-current-function*))
        (unless (member block nodes)
          (dolist (ins (cons (hir-block-terminator block) (hir-block-instructions block)))
            (need (plusp (decf (car budget))))
            (dolist (arg (hir-instruction-inputs ins))
              (need (and (plusp (decf (car budget))) (not (eq arg counter))
                         (not (member (gethash (hir-value-producer arg) owners) nodes))))))))
      sites)))

;; A transfer is a field mapping obtained by interpreting loads and
;; stores with the original values of this iteration's window as symbols.
;; Every later read sees its own predecessor. The optional projected sum
;; can use the saved loads as well as observations after a write.
(defun native-transfer-plan (events sum change math observed rank op array axes trailing refs cost extra clear finalp)
  (let ((lo nil) (hi nil) (latest nil) (held nil) (routes 0) (weights 0)
        (codes (or (> op 4) (some #'fourth events)))
        (seed nil) (seen nil) (active nil) (delta 0))
    (labels ((need (ok) (unless ok (return-from native-transfer-plan nil)))
             (weight (term minus)
               (cond
                 ((eq term sum) (need (not (or seed minus))) (setq seed t))
                 ((assoc term held)
                  (let ((bit (ash 1 (- (cdr (assoc term held)) lo))))
                    (need (zerop (logand weights (* bit 257))))
                    (incf weights (if minus (ash bit 8) bit))))
                 (t
                  (need (and (member term math) (not (member term seen))))
                  (push term seen) (push term observed)
                  (weight (second term) minus)
                  (weight (third term) (if (eq (first term) '-) (not minus) minus))))))
      (need (and (<= cost 255) (<= extra 15)))
      ;; Keep the observed character distinct from its projected integer.
      ;; Every read must have a checked projection and no write may occur.
      (when codes
        (need (and (member op '(0 3 4 5 6))
                   (every (lambda (item) (and (eq (first item) :load) (consp (fourth item)))) events))))
      (setq events (nreverse events))
      (dolist (event events)
        (let ((offset (second event)))
          (when (or (not lo) (< offset lo)) (setq lo offset))
          (when (or (not hi) (> offset hi)) (setq hi offset))
          (if (eq (car event) :load)
              (push (cons (if codes (fourth event) event) (or (cdr (assoc offset latest)) offset)) held)
              (let ((source (assoc (third event) held)))
                (need source)
                (push (cons offset (cdr source)) latest)))))
      (need (and (or latest sum) (< (- hi lo) 8)))
      (loop for lane from lo to hi for field = (assoc lane latest) when field do
        (incf routes (ash (1+ (- (cdr field) lo)) (* 4 (- lane lo)))))
      (cond
        ;; A read-only, one-lane reduction can stop at the first mixed
        ;; value. Recognize one translation of the element itself, and
        ;; keep the argument order of the scalar update.
        ((and (not latest) (not (rest events)))
         (need (member change math))
         (push change observed)
         (let* ((left (eq sum (second change)))
                (term (if left (third change) (second change)))
                (lane (caar held)))
           (need (or left (eq sum (third change))))
           (setq weights (cond ((eq (first change) '+) 1) (left 256) (t 65536)))
           (unless (eq lane term)
             (need (and (member term math) (setq delta (native-range-delta term lane))))
             (push term observed))))
        (sum (weight change nil) (need (and seed (plusp weights)))))
      (need (every (lambda (item) (member item observed)) math))
      (setq active (+ rank (* 4 (if (> op 4) 0 (min op 3))) (* 16 (- hi lo))
                      (if clear 128 0) (* cost 256) (* extra 65536)
                      (if finalp 1048576 0) (* trailing 2097152)
                      (if codes
                          (ash (+ (case op (5 2) (6 3) (t 1))
                                  (if (some (lambda (item) (eq (car (fourth item)) 'char-int)) events) 4 0)) 23)
                          0)))
      (list lo active (list array axes refs routes weights delta) (and (consp finalp) finalp)))))

;; A guard can leave by any edge, including one which rejoins the latch.
;; Select a single continuing path after auditing *all* entry edges. At
;; an internal fork prefer fall-through on a false condition. Only execute
;; that path under its exact predicate. A miss runs the whole original
;; iteration, including the other arm, its effects and any nonlocal exit.
(defun native-range-path (nodes &optional prefer-true)
  (let ((next (car nodes)) (path nil))
    (dolist (node nodes)
      (when (eq next node)
        (push node path)
        (let ((targets (hir-instruction-attributes (hir-block-terminator node))))
          (setq next (if (and (second targets) (member (second targets) nodes)
                              (not (and prefer-true (member (first targets) nodes))))
                         (second targets) (first targets))))))
    (when (eq next (first nodes)) (nreverse path))))

(defun native-range-predicate (ins args)
  ;; Only the selected, canonical lowering supplies a charge. An unfused
  ;; predicate may flow through a scalar jump before testing its value.
  (let* ((name (native-scalar-call-name args))
         (kind (gethash ins *wasm-inline-simple-calls*))
         (arity (if (member name '(eq eql < > <= >= = /=)) 2 1)))
    (when (and name kind (native-checked-loop-call-p ins name arity kind)
               (native-value-slot *wasm-scalar-groups* (hir-instruction-output ins))
               (not (native-value-slot *wasm-live-values* (second args)))
               (not (and *wasm-reference-sites* (gethash ins *wasm-reference-sites*))))
      (cond
        ((and (member kind '(:eq :eql :consp :atom :symbolp :listp :integerp :characterp
                             :functionp :simple-vector-p :vectorp :stringp))
              (eq name (native-standard-operation (second args)))
              (native-stable-predicate-p kind))
         (values (if (eq kind :eq) 'eq name) 0))
        ((and (member name '(= /=)) (eq kind :standard-call))
         (values name (if (and (not (and *wasm-tiered-comparisons* (gethash ins *wasm-tiered-comparisons*)))
                               (every #'native-integer-width (cddr args))) 0 1)))
        ((member name '(oddp evenp))
         (cond ((eq kind :checked-number-predicate) (values name 1))
               ((member kind '(:oddp :evenp)) (values name 0))
               ((and (consp kind) (member (car kind) '(:oddp :evenp)) (eql (cdr kind) 1))
                (values name 1))))
        ((and (eq name 'eql) (consp kind) (eql (car kind) #x51) (eql (cdr kind) 0))
         (values name 0))
        ((member name '(< > <= >= = /= zerop plusp minusp))
         (native-range-call ins (list nil ins)))))))

;; Read-only transfers carry up to four guards of one checked window.
;; A route byte gives the left lane, predicate and exit polarity. Each
;; source nibble denotes a literal slot, another lane, one of the free
;; coordinate arguments, NIL, zero or T. Literal slots use the live bank
;; just like held setters. A second private progression must stay i31.
(defun native-predicate-transfer (guards events sum change math observed rank op data axes trailing cost extra clear literals)
  (let ((lo nil) (hi nil) (refs nil) (routes 0) (sources 0) (delta 0) (seen nil))
    (labels ((need (ok) (unless ok (return-from native-predicate-transfer nil)))
             (lane (item)
               (need (member item events))
               (pushnew item seen)
               (- (second item) lo))
             (source (x)
               (cond
                 ((member x events) (1+ (lane x)))
                 ((eq x :nil) 11) ((eql x 0) 12) ((eq x t) 13)
                 ((and (member x literals) (eq (first x) :literal))
                  (pushnew x seen)
                  (push (second x) refs) 0)
                 (t
                  (when (member x literals) (pushnew x seen))
                  (let* ((value (if (integerp x) (list x) (second x)))
                         (slot (position value axes :test #'equal)))
                    (unless slot
                      (setq slot (length axes))
                      (need (< slot 2))
                      (setq axes (append axes (list value))))
                    (+ 9 slot))))))
      (need (and (<= cost 255) (<= extra 15) (not (fifth guards))))
      (dolist (e events)
        (need (and (eq (first e) :load) (not (fourth e))))
        (when (or (not lo) (< (second e) lo)) (setq lo (second e)))
        (when (or (not hi) (> (second e) hi)) (setq hi (second e))))
      (need (< (- hi lo) 8))
      (when sum
        (need (and (member change math) (setq delta (native-range-delta change sum))
                   (<= -32768 delta 32767)))
        (push change observed))
      (need (every (lambda (item) (member item observed)) math))
      (loop for guard in (reverse guards) for i from 0 do
        (destructuring-bind (test x y invert) guard
          (let* ((code (position test '(nil eql eq = < > consp symbolp listp oddp
                                        integerp characterp functionp simple-vector-p vectorp stringp)))
                 (route (+ (* 32 (lane x)) (* 2 code) (if invert 1 0))))
            (incf routes (ash route (* i 8)))
            (incf sources (ash (source y) (* i 4))))))
      (need (and (every (lambda (x) (member x seen)) events)
                 (every (lambda (x) (member x seen)) literals)
                 (not (and refs (second axes)))))
      (list lo (+ #x4000000 rank (* 4 (if (> op 4) 0 (min op 3))) (* 16 (- hi lo))
                  (if clear 128 0) (* cost 256) (* extra 65536) (* trailing 2097152)
                  (if (> op 4) (ash (- op 3) 23) 0))
            (list data axes refs routes (+ sources (ash delta 16)) 0)))))

(defun native-recurrence-call (ins test)
  ;; A standard numeric equality can still be an ordinary call feeding
  ;; the active branch suffix. Require its exact output, including NOT.
  ;; Checked fixed arithmetic on two physical i31 inputs owes one poll
  ;; unless the scalar integer entry was already selected. Binary-only
  ;; logical operations owe APPLY as well. Each bit operation clears values.
  (let* ((args (hir-instruction-inputs ins)) (out (hir-instruction-output ins))
         (kind (gethash ins *wasm-inline-simple-calls*))
         (name (native-scalar-call-name args))
         (proof (and *wasm-proven-integer-arithmetic* (gethash ins *wasm-proven-integer-arithmetic*))))

    (when (and (member name '(= /=)) (eq out (first test)) (not (second test)))
      (return-from native-recurrence-call (native-range-predicate ins args)))
    (when (and name kind (or (member name '(* lognot ash)) (native-binary-bit-name-p name))
               (native-checked-loop-call-p ins name (if (eq name 'lognot) 1 2) kind)
               (native-value-slot *wasm-scalar-groups* out)
               (not (native-value-slot *wasm-live-values* (second args)))
               (not (and *wasm-reference-sites* (gethash ins *wasm-reference-sites*)))
               (not (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* out))))
      (case name
        (* (cond ((eq kind :standard-call)
                  (values name (if (every #'native-integer-width (cddr args)) 0 1)))
                 ((and proof (eql kind #x7e) (eq name (svref proof 2)))
                  (values name (if (svref proof 3) 1 0)))))
        (ash (when (or (eq kind :ash-general)
                       (and proof (member kind '(#x86 #x87)) (eq name (svref proof 2))))
               (values name 0)))
        (lognot (when (or (eq kind :standard-call)
                          (and proof (eql kind #x85) (eq name (svref proof 2))
                               (eq (svref proof 3) :apply)))
                  (values name 2 t)))
        (t (when (or (member kind '(:standard-call :logand-general))
                     (and proof (member kind '(#x83 #x84 #x85)) (eq name (svref proof 2))))
             (values name (if (member name '(logand logior logxor logeqv)) 1 2) t)))))))

(defun native-recurrence-mode (ins)
  ;; The same fixed arithmetic can keep a wide representation after
  ;; cancellation, canonicalize its result, or always return a wide box.
  ;; Only the IEEE entry clears secondary values on a boxed pair.
  (let* ((args (cddr (hir-instruction-inputs ins))) (out (hir-instruction-output ins))
         (raw (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* out))))
    (cond
      ((and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* out))
       (if (some #'native-wide-flow-operand-p args) :boxed :sticky))
      ;; Raw snapshots use EMIT-NATIVE-RAW-RESULT-BOX even for a
      ;; :STANDARD-CALL lowered by EMIT-NATIVE-SCALAR-SNAPSHOT.
      ((or (integerp (gethash ins *wasm-inline-simple-calls*))
           (and raw (eq (svref raw 4) :result))) :canonical)
      ((null (rest args)) :sticky)
      ((every #'native-integer-width args)
       (if (every #'native-boxed-integer-operand-p args) :sticky :boxed))
      ((native-ieee-call-p ins) :ieee)
      (t :sticky))))

(defun native-recurrence-bounds (steps outputs &optional wide counter update)
  ;; Each successful step stays in the admitted integer domain. Ask the
  ;; target rules for tighter bounds. In an i31 span, check tighter cell
  ;; bounds on entry and forward them through parallel moves.
  (let ((guards nil) (safe nil) (types nil))
    (labels ((kind (x)
               (if (integerp x) (list 'integer x x)
                   (or (cdr (assoc x types)) (cdr (assoc x guards))
                       (if (and wide (not (or (eq x counter) (eq x update))))
                           '(signed-byte 64) '(signed-byte 31)))))
             (scan ()
               (setq types nil safe nil)
               (dolist (op steps)
                 (let ((type (hir-inline-result-type (first op) (mapcar #'kind (rest op)))))
                   (multiple-value-bind (low high known) (hir-integer-bounds type)
                     (when (and known (if wide (<= -9223372036854775808 low high 9223372036854775807)
                                          (<= -1073741824 low high 1073741823)))
                       (push op safe)
                       (when (or wide (< -1073741824 low) (< high 1073741823))
                         (push (cons op (list 'integer low high)) types))))))))
      (scan)
      ;; Wide inputs have no speculative tighter entry guards. The grant
      ;; bounds the cursor and its update throughout the complete span.
      (when wide (return-from native-recurrence-bounds (values nil safe)))
      ;; Each domain is justified by unconditional output bounds or an
      ;; earlier guarded domain copied as a whole. No cycle can seed itself.
      (dotimes (i (length outputs))
        (let ((changed nil))
          (dolist (entry outputs)
            (let ((cell (car entry)) (value (cdr entry)))
              (unless (assoc cell guards)
                (let ((source (or (assoc value types) (assoc value guards))))
                  (when source
                    (push (cons cell (cdr source)) guards)
                    (setq changed t))))))
          (unless changed (return))))
      (when guards (scan))
      (values guards safe))))

(defun native-recurrence-plan (counter bound op update writes reads math checks cost clear nodes owners keep-last
                               operations &optional refs)
  ;; Keep all arithmetic nodes, including dead results that may signal.
  ;; A reference leaf has to be a live private cell or an immutable SSA
  ;; input defined outside this complete continuing path.
  (let ((index (native-range-local counter t t)) (inputs nil) (outputs nil)
        (steps (reverse (remove update math))))
    (labels ((need (condition) (unless condition (return-from native-recurrence-plan nil)))
             (storage (x)
               (need (native-range-external-p x owners nodes))
               (let ((local (native-range-local x (member x reads) t)))
                 (need local) local))
             (fixed (x negate)
               (let ((source (if (typep x '(signed-byte 31)) (list :constant x)
                                 (let ((local (storage x)))
                                   (need (and (not (assoc x writes)) (integerp local)))
                                   local))))
                 (if negate (list :negate source) source)))
             (input (x)
               (unless (or (typep x '(signed-byte 31)) (eq x counter)
                           (member x math) (assoc x inputs))
                 (need (not (nthcdr 8 inputs)))
                 (push (cons x (storage x)) inputs))))
      (need (and index (member op '(< <= > >= /=)) (<= cost 255)
                 (every (lambda (x) (native-value-slot *wasm-local-cells* x)) reads)
                 (member update math) (member (first update) '(+ -))
                 ;; The grant proves both operands and the result fit i31.
                 ;; A raw ABI that forces a box would still change the tier
                 ;; of the update, possibly before another use in this step.
                 (not (eq (native-recurrence-mode (cdr (assoc update operations))) :boxed))))
      (let* ((subtract (eq (first update) '-))
             (step (if (eq counter (second update)) (third update)
                       (progn (need (and (not subtract) (eq counter (third update)))) (second update))))
             (delta (and (integerp step) (if subtract (- step) step))))
        ;; On /= a monotone strict prefix can reach or pass the bound.
        ;; A crossed bound resumes the original inequality at the header.
        (when (eq op '/=)
          (need delta)
          (setq op (if (minusp delta) '> '<)))
        (when delta (need (if (member op '(> >=)) (minusp delta) (plusp delta))))
        ;; The grant already validates the exact bound and stride as
        ;; physical i31 inputs. Their arithmetic uses still need locals.
        (dolist (check checks)
          (unless (or (eq check bound) (eq check step)) (input check)))
        (dolist (item steps)
          (when (eq (first item) 'ash) (need (typep (third item) '(integer -31 31))))
          (dolist (arg (rest item)) (input arg)))
        (dolist (write writes)
          (unless (eq (car write) counter)
            (input (car write)) (input (cdr write))
            (push write outputs)))
        (let ((wide (and (every (lambda (item) (member (first item) '(+ - *))) steps)
                         (loop for item in steps collect
                           (cons item (native-recurrence-mode (cdr (assoc item operations))))))))
          ;; A raw cell canonicalizes each read, including the result of a
          ;; write. Only forward an unchanged tier to later observations.
          (when wide
            (dolist (output outputs)
              (let ((target (cdr (assoc (car output) inputs))) (x (cdr output)))
                (when (and (vectorp target) (eq (svref target 4) :cell))
                  (need (or (integerp x) (eq x counter) (eq x update)
                            (eq (cdr (assoc x wide)) :canonical)
                            (let ((source (cdr (assoc x inputs))))
                              (and (vectorp source) (eq (svref source 4) :cell)))))))))
          (multiple-value-bind (guards safe) (native-recurrence-bounds steps outputs wide counter update)
            (list :lanes
                  (list :integer index (fixed bound nil) (fixed step subtract) op cost refs
                        counter update inputs steps outputs guards safe clear keep-last wide))))))))

(defun native-range-plan (nodes owners cells budget uses &optional lanes)
  ;; Audit one complete continuing path. The ordinary loop still executes
  ;; every exit, including a rejected final update. All its dominating SSA
  ;; temporaries are recomputed. Only direct private cells can carry state.
  (let* ((head (first nodes)) (fn *wasm-current-function*)
         (scalar (eq lanes :integer))
         (setup (native-checked-loop-edges nodes *wasm-loop-regions* budget (if lanes :path t)))
         (lanes (and (not scalar) lanes))
         (bindings (native-value-table fn)) (writes nil) (reads nil)
         (exits nil) (pending nil) (selectors nil) (events nil) (access nil) (rank nil)
         (array nil) (extra 0) (precision nil) (checks nil)
         (mirror (and *wasm-vector-snapshot-prefixes*
                      (gethash head *wasm-vector-snapshot-prefixes*)))
         (mirror-step nil) (recurrence nil) (fallback nil) (guards nil) (literals nil) (predicates nil)
         (path (and setup (native-range-path nodes (or scalar (eq lanes :first)))))
         (selected (and path (/= (length path) (length nodes))))
         (tests nil) (math nil) (operations nil) (observed nil) (clear nil) (boxed-binary nil) (cost 1)) ; one polling latch
    (labels ((need (condition)
               (unless condition (return-from native-range-plan (and fallback (plusp (car budget)) (funcall fallback)))))
             (value (v) (or (native-value-slot bindings v) v))
             (external (v) (native-range-external-p v owners nodes))
             (hoisted-check (ins out args)
               ;; COMPUTE records the exact operand for rechecking on each
               ;; grant. Require the same external SSA snapshot as the hoist.
               ;; Cells name locations and hoisted constants reload literals.
               (let ((record (and *wasm-hoisted-values* (native-value-slot *wasm-hoisted-values* out))))
                 (and record (eq ins (svref record 0)) (eq (svref record 1) :integerp)
                      (not (and *wasm-reused-values* (native-value-slot *wasm-reused-values* out)))
                      (let ((v (value (third args))))
                        (and (eq v (first (svref record 2))) (external v)
                             (not (native-value-slot *wasm-local-cells* v))
                             (not (member (hir-instruction-opcode (hir-value-producer v))
                                          '(:constant :capture :cell-new))))))))
             (small (v) (and (integerp v) (<= -65536 v 65536)))
             (held (v)
               (and (external v) (not (member v reads)) (native-range-local v nil)))
             (guard (cmp positive)
               (need (and tests (not lanes) (not (fourth guards))))
               (when (member cmp events)
                 (setq cmp (list 'eq cmp :nil) positive (not positive)))
               (let ((name (first cmp)) (a (second cmp)) (b (third cmp)))
                 (unless (member a events)
                   (let ((old a)) (setq a b b old))
                   (setq name (case name (< '>) (> '<) (<= '>=) (>= '<=) (otherwise name))))
                 (need (member a events))
                 (when (member name '(>= <= /= atom evenp))
                   (setq positive (not positive)
                         name (case name (>= '<) (<= '>) (/= '=) (atom 'consp) (evenp 'oddp))))
                 (unless (or (member b events) (member b literals) (typep b '(signed-byte 31)) (member b '(:nil t)))
                   (let ((local (held b))) (need (integerp local)) (setq b (list :local local))))
                 (push (list name a b positive) guards)))
             (format-hint (p)
               (when p
                 (need (and (member p '(3 4)) (or (not precision) (eql p precision))))
                 (setq precision p)))
             (lane-event (event &optional (units 1))
               (need (not (nthcdr 32 events)))
               (incf cost units)
               (first (push event events)))
             (lanes-plan (counter bound op update)
               ;; One checked header leaves all original exits in place.
               ;; Re-enter it with the post-latch index and the last write
               ;; to every other private cell. The remaining SSA temporaries
               ;; cannot dominate an exit without executing this header.
               (let ((arrays nil) (offsets nil) (inputs nil) (steps nil) (integer (not precision))
                     (results nil) (outputs nil) (index (native-range-local counter t t)))
                 (labels ((storage (v float)
                            (let* ((cell (member v reads))
                                   (flow (and float *wasm-tiered-values*
                                              (native-value-slot *wasm-tiered-values* v))))
                              (or (and flow (> (length flow) 5) (eql (svref flow 5) precision)
                                       (native-value-slot *wasm-live-values* v)
                                       (not (native-range-barrier-p v))
                                       (not (and *wasm-unboxed-values*
                                                 (native-value-slot *wasm-unboxed-values* v)))
                                       (if cell (native-value-slot *wasm-local-cells* v)
                                           (eq (hir-value-kind v) :single))
                                       flow)
                                  (let ((local (native-range-local v cell)))
                                    (and (integerp local) local)))))
                          (invariant (v &optional float)
                            (need (and (external v) (not (assoc v writes))))
                            (let ((local (storage v float))) (need local) local))
                          (scalar (v negate)
                            (when checks (pushnew v observed))
                            (if (small v)
                                (list :constant (if negate (- v) v))
                                (let ((local (invariant v)))
                                  (if negate (list :negate local) local))))
                          (delta (v)
                            (when (eq v counter) (return-from delta '(:constant 0)))
                            (need (and (member v math) (member (first v) '(+ -))))
                            (pushnew v observed)
                            (let ((a (second v)) (b (third v)))
                              (if (eq a counter)
                                  (scalar b (eq (first v) '-))
                                  (progn (need (and (eq (first v) '+) (eq b counter)))
                                         (scalar a nil)))))
                          (convert (v p)
                            ;; Only the partner of a strict floating witness
                            ;; may widen or round for arithmetic. Comparisons
                            ;; instead widen both values exactly, even when
                            ;; the recurrence itself uses single precision.
                            (cond ((typep v '(signed-byte 31)) (list :i31 v p))
                                  ((and (external v) (not (assoc v writes)))
                                   (let ((local (storage v t)))
                                     (if (integerp local) (list :object local p) v)))
                                  (t v)))
                          (source (v)
                            (unless (member v events)
                              (unless (assoc v inputs)
                                (need (not (nthcdr 8 inputs)))
                                (push (cons v
                                        (cond ((and (consp v) (member (car v) '(:bits :i31 :object))) v)
                                              ((and integer (typep v '(signed-byte 31)))
                                               (list :constant v))
                                              ((and (not integer) (assoc v writes))
                                               (need (and (external v) (not (eq v counter))))
                                               (let ((local (storage v t))) (need local) local))
                                              (t (invariant v (not integer))))) inputs))))
                          (operand (v)
                            (let ((slot (position v results)))
                              (need slot)
                              (- (length results) 1 slot))))
                   ;; Arithmetic on private floating cells needs no array.
                   ;; Guard failure must precede every observable store.
                   (need (and index
                              (or (assoc :write events)
                                  (and precision (cdr writes) (assoc :read events))
                                  (and precision (not (or (assoc :read events) (assoc :write events)))
                                       (some (lambda (item) (member (first item) '(+ - * / abs :negate :reciprocal))) events)))
                              (or (not guards) (and precision (not mirror)))
                              (member op '(< <= > >= /=))
                              (or (null mirror) (eq mirror-step update))
                              (<= cost 255)))
                   (let ((stride (delta update)) (limit (scalar bound nil)))
                     (when (eq op '/=)
                       (need (and (consp stride) (eq (car stride) :constant)))
                       (setq op (if (minusp (second stride)) '> '<)))
                     (when (and (consp stride) (eq (car stride) :constant))
                       (need (if (member op '(< <=)) (plusp (second stride)) (minusp (second stride)))))
                     ;; The entry guard proves all inputs and endpoints.
                     ;; Each actual memory operation stays in source order.
                     (setq events (nreverse events))
                     ;; A checked integer step can decline. Test every store
                     ;; before the first write of that iteration. Later reads
                     ;; would need forwarding through potentially aliased views.
                     (when integer
                       (need (and (every (lambda (item) (member (first item) '(:read :write + - * :negate abs))) events)
                                  (every (lambda (item) (eq (first item) :write))
                                         (member :write events :key #'first)))))
                     (dolist (event events)
                       (need (plusp (decf (car budget))))
                       (case (car event)
                         ((:read :write)
                          (when (eq (car event) :write)
                            (need (not (some (lambda (test) (member test (member event events))) guards))))
                          (let ((args (third event)) (fixed nil) (axis nil) (offset nil))
                            ;; Exactly one coordinate is the induction plus
                            ;; an invariant. All others must be invariant too.
                            (loop for v in (cdr args) for i from 0 do
                              (if (or (eq v counter) (member v math))
                                  (progn (need (null axis)) (setq axis i offset (delta v)))
                                  (push (scalar v nil) fixed)))
                            (need axis)
                            (let ((line (list* (invariant (second event)) (car args) axis (nreverse fixed))))
                              (pushnew line arrays :test #'equal)
                              (pushnew offset offsets :test #'equal)
                              (setf (second event) line (third event) offset)))
                          (when (eq (car event) :write) (source (fourth event))))
                         (t
                          (cond
                            ((member event guards)
                             (setf (second event) (convert (second event) 4)
                                   (third event) (convert (third event) 4)))
                            ((and precision (third event))
                             (let ((x (second event)) (y (third event)))
                               (if (or (integerp x)
                                       (and (not (integerp y)) (or (member y events) (assoc y writes))))
                                   (setf (second event) (convert x precision))
                                   (setf (third event) (convert y precision))))))
                          (dolist (v (cdr event)) (source v)))))
                     ;; A parallel step can publish the old counter even
                     ;; when every actual subscript is displaced from it.
                     ;; The grant itself proves this zero-offset result.
                     (when (rassoc counter writes) (pushnew '(:constant 0) offsets :test #'equal))
                     ;; CHECK-INT64 observes the exact object at its read.
                     ;; A hit proves that same scalar i31 or the checked
                     ;; induction, step or address result. No other check
                     ;; can disappear, even if its value is dead.
                     (need (and (not (fifth arrays)) (not (nthcdr 8 offsets))
                                (every (lambda (item) (or (eq item counter) (small item)
                                                         (member item observed))) checks)
                                (every (lambda (item) (member item observed)) math)))
                     ;; A rejected iteration can overwrite temporary results.
                     ;; Save guarded outputs and parallel copies of changing
                     ;; cells. A backedge overwrites the source of a copy
                     ;; even when the destination is only read at exit.
                     (when precision
                       (dolist (write writes)
                         (unless (eq (car write) counter)
                           (when (and (not (member (cdr write) math)) (not (eq (cdr write) counter)))
                             (source (cdr write))
                             (when (or guards (assoc (cdr write) writes)) (source (car write)))))))
                     (setq results (mapcar #'car inputs) inputs (nreverse inputs)
                           arrays (nreverse arrays) offsets (nreverse offsets))
                     (dolist (event events)
                       (destructuring-bind (name a &optional b x) event
                         (if (member name '(:read :write))
                             (let ((array (position a arrays :test #'equal)) (offset (position b offsets :test #'equal)))
                               (push (if x (list name array offset (operand x)) (list name array offset)) steps))
                             (push (cons name (mapcar #'operand (cdr event))) steps))
                         (unless (or (eq name :write) (member event guards)) (push event results))))
                     (dolist (write writes)
                       (unless (eq counter (car write))
                         (let* ((v (cdr write)) (float (member v results))
                                (slot (if float (operand v) (position (delta v) offsets :test #'equal)))
                                (local (storage (car write) (and float (not integer)))))
                           (need (and slot local))
                           (push (list local (if float (if integer :integer :float) :index) slot
                                       (when (and precision (assoc (car write) inputs))
                                         (need float) (operand (car write)))) outputs))))
                     (list :lanes (list (or precision 2) index limit stride op cost (nreverse selectors)
                                        arrays offsets (mapcar #'cdr inputs) (nreverse steps) outputs
                                        (not (null guards)) (or clear access (and precision boxed-binary))))))))
             (translation (v)
               ;; Peel constant displacements, including a subscript
               ;; relative to a newly stepped DO* index. MATH contains
               ;; at most twelve checked operations on the path. Every
               ;; intermediate stays within i31 for signed 30-bit roots.
               (let ((offset 0))
                 (loop while (member v math) do
                   (let* ((base (if (integerp (second v)) (third v) (second v)))
                          (delta (native-range-delta v base)))
                     (unless delta (return))
                     (need (plusp (decf (car budget))))
                     (pushnew v observed)
                     (incf offset delta)
                     (setq v base)))
                 (need (small offset))
                 (values v offset)))
             (field (ins args)
               (let* ((name (native-scalar-call-name args))
                      (out (hir-instruction-output ins))
                      (kind (gethash ins *wasm-inline-simple-calls*))
                      (setter (consp name))
                      (selector (if setter (second name) name))
                      (op (position selector '(aref bit sbit row-major-aref svref char schar)))
                      (inputs (if setter (cdddr args) (cddr args)))
                      (n (length (rest inputs)))
                      (source (value (first inputs)))
                      (ref (second args)))
                 (need (and op (if lanes (member op '(0 3)) (not (nthcdr 8 events)))
                            (member n '(1 2 3))
                            (or (and setter (/= op 3)) (not (native-value-slot *wasm-live-values* ref)))
                            (or (< op 3) (= n 1))
                            (not (and setter (or (>= op 4) (and (not lanes) (= n 3)))))
                            (not (and *wasm-reference-sites* (gethash ins *wasm-reference-sites*)))
                            (native-value-slot *wasm-scalar-groups* out)
                            (not (member ins *wasm-tail-calls*))
                            (not (gethash ins *wasm-inline-vector-calls*))))
                 (if setter
                     (progn
                       (need (and (eq (first name) 'setf) (null (cddr name))
                                  (or lanes (not (native-value-slot *wasm-live-values* out)))))
                       (if (= op 3)
                           (need (eq kind :row-major-set))
                           (progn
                             (need (and (null kind) (member ref pending) (not (fourth selectors))
                                        (native-value-slot *wasm-single-calls* out)))
                             (setq pending (remove ref pending))
                             (push name selectors))))
                     (need (native-checked-loop-call-p ins name (1+ n)
                             (cond ((= op 5) (if (eq kind :character-code-at) kind :character-ref))
                                   ((= op 4) :svref) ((= op 3) :row-major-ref) ((and (= op 2) (= n 1)) :sbit-ref)
                                   (t :standard-call)))))
                 (when lanes
                   (let ((flow (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* out))))
                     (need (and (not (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* out)))
                                (not (native-vector-call-width args (hir-instruction-safety-level ins)))))
                     (when flow
                       (need (and (> (length flow) 5) (eq (svref flow 4) :load) (svref flow 5)))
                       (format-hint (svref flow 5)))
                     (format-hint (native-float-array-precision (first inputs))))
                   ;; Ranked readers and the fixed setter owe CALL and APPLY.
                   ;; The five-argument compact setter instead owes APPLY and
                   ;; the ranked subscript check. Both setters use live slots.
                   (when (zerop op) (setq access t))
                   (let* ((x (and setter (value (third args))))
                          (subscript (cons (if (zerop op) n 0) (mapcar #'value (rest inputs))))
                          (event (lane-event (if setter (list :write source subscript x)
                                                 (list :read source subscript))
                                             (cond ((plusp op) 0) ((= n 1) 1) (t 2)))))
                     (return-from field (if setter x event))))
                 (when events
                   (need (and (= op access) (= rank n) (eq array source))))
                 (setq access op rank n array source)
                 ;; Ranked calls and SCHAR own both observations. CHAR,
                 ;; ROW-MAJOR-AREF and rank-one SBIT read inline.
                 ;; BIT calls and held bit setters also owe APPLY on
                 ;; a header. The runtime checks that on each grant.
                 (cond ((= op 6) (incf cost 2) (setq clear t))
                       ((= op 4) (incf cost))
                       ((member op '(3 5)))
                       ((> n 1) (incf cost 2) (setq clear t))
                       ((= op 0) (incf cost) (setq clear t))
                       (setter (incf cost) (incf extra))
                       ((= op 1) (incf cost) (incf extra) (setq clear t)))
                 (first (push (list (if setter :store :load) (mapcar #'value (rest inputs))
                                    (and setter (value (third args))) (and (eq kind :character-code-at) :left))
                              events))))
             (compute (ins test args)
               (when scalar
                 ;; The path may pass through a checked numeric arm and
                 ;; then a scalar join. Keep each guard's actual operand
                 ;; among the checked inputs, even when otherwise dead.
                 (let ((name (native-scalar-call-name args)) (out (hir-instruction-output ins)))
                   (case name
                     ((integerp typep)
                      (need (not (nthcdr 20 checks)))
                      (if (eq name 'integerp)
                          (need (and (eq (gethash ins *wasm-inline-simple-calls*) :integerp)
                                     (eq (native-range-predicate ins args) name)))
                          (multiple-value-bind (low high known) (native-integer-typep-interval args)
                            (need (and known (= low -9223372036854775808) (= high 9223372036854775807)
                                       (member (value (fourth args)) literals)
                                       (native-checked-loop-call-p ins name (if (fifth args) 3 2) :standard-call)
                                       (native-value-slot *wasm-scalar-groups* out)
                                       (not (native-value-slot *wasm-live-values* (second args)))
                                       (not (and *wasm-reference-sites* (gethash ins *wasm-reference-sites*)))))
                            (incf cost 2) (setq clear t)))
                      (push (value (third args)) checks)
                      (return-from compute :checked))
                     ((< > <= >= = /= zerop plusp minusp)
                      (multiple-value-bind (op units) (native-range-predicate ins args)
                        (need (and op (not (second predicates))))
                        (incf cost units)
                        (when (= units 2) (setq clear t))
                        (return-from compute
                          (first (push (list (case op (zerop '=) (plusp '>) (minusp '<) (t op))
                                             (value (third args)) (if (fourth args) (value (fourth args)) 0))
                                       predicates)))))
                     (t (need (member name '(not null + - 1+ 1- *)))))))
               (when (and events (not lanes) (third args)
                          (or (member (value (third args)) events)
                              (and (fourth args) (member (value (fourth args)) events))))
                 (multiple-value-bind (name units) (native-range-predicate ins args)
                   (when name
                     (need (not (fourth predicates)))
                     (incf cost units)
                     (when (= units 2) (setq clear t))
                     (let ((a (value (third args))))
                       (return-from compute
                         (first (push (case name
                                        ((zerop plusp minusp) (list (case name (zerop '=) (plusp '>) (minusp '<)) a 0))
                                        (otherwise (list name a (if (fourth args) (value (fourth args)) :nil))))
                                      predicates)))))))
               (when lanes
                 (let* ((code (native-float-call-op ins t)) (out (hir-instruction-output ins))
                        (actuals (cddr args))
                        (flow (and *wasm-tiered-values* (native-value-slot *wasm-tiered-values* out))))
                   (need (< (hir-instruction-safety-level ins) 3))
                   ;; OR and AND can feed an ordinary checked predicate to a
                   ;; scalar join. Track its exact value until the branch.
                   (when (member (gethash ins *wasm-inline-simple-calls*)
                                 '(:less-real :greater-real :not-less-real :not-greater-real
                                   :standard-call :checked-number-predicate))
                     (multiple-value-bind (name units) (native-range-predicate ins args)
                       (when (and (member name '(< > <= >= = /= zerop plusp minusp))
                                  (or (not (member name '(= /=))) (= units 1)))
                         (need (not (nthcdr 5 predicates)))
                         (incf cost units)
                         (when (= units 2) (setq clear t))
                         (return-from compute
                           (first (push (list (case name (zerop '=) (plusp '>) (minusp '<) (t name))
                                               (value (first actuals))
                                               (if (second actuals) (value (second actuals)) 0))
                                        predicates))))))
                   (when (and (member code '(0 1 2 3 8 9 10 11 12))
                              (or (and (> (length flow) 5) (svref flow 5))
                                  (some #'native-float-precision actuals)
                                  (some (lambda (arg) (member (value arg) events)) actuals)))
                     (let ((name (native-scalar-call-name args)) (a (value (first actuals))))
                       (need (and (native-checked-loop-call-p ins name (length actuals) :standard-call)
                                  (native-value-slot *wasm-scalar-groups* out)
                                  (not (native-value-slot *wasm-live-values* (second args)))
                                  (not (and *wasm-reference-sites* (gethash ins *wasm-reference-sites*)))
                                  (not (and *wasm-unboxed-values* (native-value-slot *wasm-unboxed-values* out)))
                                  (if flow
                                      (and (> (length flow) 5) (eql code (svref flow 4)) (svref flow 5)
                                           ;; A raw literal in a fold is available only
                                           ;; on the actual emitted trial arm.
                                           (or (< code 8)
                                               (every (lambda (arg) (native-float-fold-operand arg (svref flow 5)))
                                                      actuals)))
                                      (and (native-ieee-call-p ins)
                                           (or (/= (length actuals) 2)
                                               (not (every #'native-integer-width actuals)))))))
                       (format-hint (if flow (svref flow 5) (some #'native-float-precision actuals)))
                       ;; Unary and fold entries clear secondary values. Binary
                       ;; +, - and * preserve them on packet and i31 hits, but
                       ;; clear on a boxed float hit. A later hint can still
                       ;; select the floating path for this entire group.
                       (cond ((> code 2) (setq clear t))
                             ((null flow) (setq boxed-binary t)))
                       ;; Each source is checked at the same precision.
                       ;; Named IEEE calls and short folds own one debit,
                       ;; but unary FLOAT-FLOW pays both CALL and APPLY.
                       ;; Preserve left association and every rounding.
                       (return-from compute
                         (cond ((rest actuals)
                                (let ((units 1))
                                  (dolist (arg (rest actuals) a)
                                    (setq a (lane-event (list name a (value arg)) units) units 0))))
                               ((eq name '-) (lane-event (list :negate a) (if flow 2 1)))
                               ((eq name 'abs) (lane-event (list 'abs a)))
                               ((eq name '/) (lane-event (list :reciprocal a)))
                               (t (need (member a events)) (incf cost) a)))))))
               (multiple-value-bind (op units) (native-range-call ins test)
                 (unless op
                   (when (and (not lanes) (not events))
                     (multiple-value-bind (extra charges reset) (native-recurrence-call ins test)
                       (when extra
                         (setq recurrence t op extra units charges)
                         (when reset (setq clear t)))))
                   (unless op
                     (need (not (or scalar recurrence)))
                     (return-from compute (field ins args))))
                 (incf cost units)
                 (when (= units 2) (setq clear t))
                 (let ((a (value (third args))) (b (if (fourth args) (value (fourth args)) 1)))
                   (case op
                     ((char-code char-int :left)
                      (need (and (member a events) (eq (first a) :load)
                                 (eq (fourth a) (and (eq op :left) :left))))
                      (setf (fourth a) (list op)))
                     ((+ - 1+ 1- * ash logand logior logxor lognot logeqv lognand lognor
                       logandc1 logandc2 logorc1 logorc2)
                      (when (and lanes (member op '(1+ 1-)) (member a events))
                        (need (not precision))
                        (return-from compute (lane-event (list (if (eq op '1+) '+ '-) a 1) 0)))
                      (need (not (nthcdr 12 math)))
                      (push (if (eq op 'lognot) (list op a)
                                (list (case op (1+ '+) (1- '-) (t op)) a b)) math)
                      (unless lanes (push (cons (first math) ins) operations))
                      (when (and mirror (eq ins (svref mirror 3))) (setq mirror-step (first math)))
                      (first math))
                     (:not :predicate)
                     ((zerop plusp minusp) (list (case op (zerop '=) (plusp '>) (minusp '<)) a 0))
                     (t (list op a b)))))))
      (need (and path (not (and scalar mirror))))
      (loop for more on path for block = (first more) for next = (or (second more) head)
            for end = (hir-block-terminator block) for test = (native-active-branch-test end)
            for targets = (hir-instruction-attributes end) do
        (when scalar (need (eq end (native-emitted-terminator block))))
        (need (not (some (lambda (p) (and (native-value-slot *wasm-live-values* p)
                                          (not (native-value-slot bindings p))))
                         (hir-block-parameters block))))
        (dolist (ins (hir-block-instructions block))
          (let ((out (hir-instruction-output ins)) (op (hir-instruction-opcode ins))
                (args (hir-instruction-inputs ins)))
            (need (and (plusp (decf (car budget))) (or out (and scalar (eq op :poll) (not args)))
                       (not (nthcdr (if lanes 7 6) args))
                       (or (not (native-range-barrier-p out))
                           (and scalar (eq op :call) (not (gethash out *wasm-optimization-barriers*))
                                (hoisted-check ins out args)))))
            (setf (native-value-slot bindings out)
              (case op
                (:poll (need (and scalar (not args) (not out))) (incf cost) nil)
                ((:function-reference :cell-new)
                 (if (native-value-slot *wasm-live-values* out)
                     (let ((use (gethash out uses)))
                       (need (and (eq op :function-reference) (consp use) (= (cdr use) 1)
                                  (eq (hir-instruction-opcode (car use)) :call)
                                  (not (fourth pending))))
                       (push out pending))
                     (need (native-removable-p ins)))
                 :dead)
                (:constant
                 (let ((literal (first (hir-instruction-attributes ins))))
                   (cond
                     ((and lanes (floatp literal))
                      ;; Compare exact stored values even across precisions.
                      ;; Both paths will encode the same immutable immediate
                      ;; after acceptance, including the fallback arm.
                      (let* ((use (gethash out uses))
                             (call (and (consp use) (>= (cdr use) 2) (car use)))
                             (p (if (typep literal 'single-float) 3 4))
                             (bits (native-float-literal-bits out p)))
                        (need (and call (eq (hir-instruction-opcode call) :call)
                                   bits (native-value-slot *wasm-inline-constants* out)))
                        (unless (member (native-scalar-call-name (hir-instruction-inputs call))
                                        '(< > <= >= = /=))
                          (format-hint p))
                        (list :bits bits p out)))
                     ((typep literal '(signed-byte 31)) literal)
                     ((and scalar (consp literal))
                      ;; Validate each skipped live bank slot once per grant.
                      ;; A preloaded reference has a separate lifetime.
                      (need (not (gethash literal *wasm-literal-locals*)))
                      (or (find literal literals :key #'second)
                          (progn (need (not (fourth literals)))
                                 (first (push (list :literal literal) literals)))))
                     ((and (not (or scalar lanes)) (not (member literal '(nil t))))
                      (need (not (fourth literals)))
                      (let ((local (and *wasm-literal-locals* (gethash literal *wasm-literal-locals*))))
                        (first (push (if local (list :local local) (list :literal literal)) literals))))
                     (t (need (or (member literal '(nil t)) (small literal)))
                        (or literal :nil)))))
                (:capture
                 (need (and (native-range-capture-p out) (integerp (native-range-local out nil))))
                 out)
                ((:copy :primary :values)
                 (need (and args (null (rest args))
                            (case op
                              (:values (native-value-slot *wasm-scalar-groups* out))
                              (:primary (native-value-slot *wasm-scalar-groups* (first args)))
                              (t t))))
                 (value (first args)))
                ((:cell-read :cell-write)
                 ;; A read observes the latest write at that point. Copies
                 ;; retain the earlier observation across a parallel update.
                 (let* ((cell (first args)) (prior (assoc cell writes)))
                   (if (and (eq op :cell-read) (native-value-slot bindings cell)
                            (native-range-capture-p cell))
                       cell
                       (progn
                         (need (and (gethash cell cells) (external cell)))
                         (pushnew cell reads)
                         (need (if lanes (and (native-value-slot *wasm-local-cells* cell)
                                              (not (nthcdr 12 reads)))
                                   (or (not (fifth reads)) (and (not events) (not (nthcdr 12 reads))))))
                         (if (eq op :cell-read)
                             (if prior (cdr prior) cell)
                             (progn
                               (need (not prior))
                               (push (cons cell (value (second args))) writes)
                               (cdar writes)))))))
                (:call (compute ins test args))
                (t (return-from native-range-plan nil))))
            (when (and *wasm-checked-integer-copies* (gethash out *wasm-checked-integer-copies*))
              (need (and (or lanes (not events)) (member op '(:copy :cell-read)) (not (nthcdr 8 checks))))
              (unless lanes (setq recurrence t))
              (push (value out) checks))))
        (case (hir-instruction-opcode end)
          (:jump
           (when (and (or scalar guards lanes) (hir-block-parameters next))
             (let ((params (hir-block-parameters next)) (inputs (hir-instruction-inputs end)))
               (when (native-value-slot *wasm-live-values* (first params))
                 (need (and (null (rest params)) (first inputs) (null (rest inputs))
                            (native-value-slot *wasm-scalar-groups* (first params))
                            (native-value-slot *wasm-scalar-groups* (first inputs))
                            (not (native-range-barrier-p (first params)))))
                 (setf (native-value-slot bindings (first params)) (value (first inputs))))))
           (need (and (eq next (first targets))
                            (or (not (eq next head))
                                (and (null (hir-instruction-inputs end))
                                     (<= (hir-block-id head) (hir-block-id block)))))))
          (:branch
           (when lanes
             (need (or (null mirror)
                       (and (eq block head) (not (or math events writes pending))
                            (eq (second test) (svref mirror 2))))))
           (need (and (member next targets) (not (eq (first targets) (second targets)))
                      (not (member (if (eq next (first targets)) (second targets) (first targets)) path))
                      (not (native-branch-polls-p block end *wasm-loop-regions*))))
           (let* ((cmp (value (cond ((second test) (hir-instruction-output (second test)))
                                    (test (first test)) (t (first (hir-instruction-inputs end))))))
                  (positive (eq next (if (fourth test) (second targets) (first targets)))))
             (cond
               (scalar
                (multiple-value-bind (truth known)
                    (native-proven-truth (first (hir-instruction-inputs end))
                                         (hir-instruction-safety-level end))
                  (when known (need (eq next (if truth (first targets) (second targets))))))
                (if (eq cmp :checked)
                    (need positive)
                    (progn
                      (need (and (member cmp predicates) (not tests)))
                      (setq predicates (remove cmp predicates))
                      (let ((op (first cmp)))
                        (push (cons (if positive op (case op (< '>=) (> '<=) (<= '>) (>= '<) (= '/=) (/= '=)))
                                    (cdr cmp)) tests)))))
               ((and lanes (member cmp predicates))
                (need (and test (not (nthcdr 5 tests))))
                (setq predicates (remove cmp predicates))
                ;; Keep a comparison at the observation. Only the induction
                ;; test can move into the grant after all writes are known.
                (let* ((op (car cmp))
                       (test (cons (if positive op (case op (< '>=) (> '<=) (<= '>) (>= '<) (= '/=) (/= '=)))
                                   (cdr cmp))))
                  (push test tests)
                  (lane-event test 0)))
               ((or (member cmp predicates) (member cmp events))
                (setq predicates (remove cmp predicates)) (guard cmp positive))
               ((and guards (eq cmp :nil)) (need (not positive)))
               (t
                (need (and (not (second tests)) (or (second test) (and recurrence (first test))) (consp cmp)
                           (member (first cmp) '(< <= > >= = /=))))
                (push (if (eq next (first targets)) (second targets) (first targets)) exits)
                (let ((op (first cmp)))
                  (push (list (if positive op (case op (< '>=) (> '<=) (<= '>) (>= '<) (= '/=)))
                              (second cmp) (third cmp)) tests))))))
          (t (return-from native-range-plan nil))))
      (when lanes
        (let ((limit (find-if (lambda (test)
                                (or (member (cdr (assoc (second test) writes)) math)
                                    (member (cdr (assoc (third test) writes)) math))) tests)))
          (need limit)
          (setq guards (remove limit tests) tests (list limit) events (remove limit events))
          (need (every (lambda (test) (member test events)) guards))))
      (need (and tests writes (null pending) (not predicates)
                 (or scalar guards (not (or literals selected))) (not (nthcdr 5 writes))
                 (or lanes (not events) (and (not (fifth reads)) (not (third writes))))))
      (setq tests (nreverse tests))
      (let* ((check (first tests)) (swap (not (assoc (second check) writes)))
             (counter (if swap (third check) (second check)))
             (bound (if swap (second check) (third check)))
             (op (if swap (case (first check) (< '>) (> '<) (>= '<=) (<= '>=) (/= '/=)) (first check)))
             (update (cdr (assoc counter writes))) (step nil)
             (other (find-if (lambda (item) (not (eq counter (car item)))) writes))
             (sum (car other)) (change (cdr other))
             (offset 0) (bias 0) (flags (if clear 4 0)) (variable nil))
        (need (assoc counter writes))
        (when scalar
          (return-from native-range-plan
            (native-recurrence-plan counter bound op update writes reads math checks cost clear nodes owners nil operations
                                    (mapcar #'second literals))))
        (when lanes (return-from native-range-plan (lanes-plan counter bound op update)))
        (when (second tests)
          ;; The second test must observe this exact candidate before
          ;; continuing, with the original bound and orientation.
          (let ((test (second tests)))
            (need (and (eq (first test) (first check))
                       (eq update (if swap (third test) (second test)))
                       (eql bound (if swap (second test) (third test)))))))
        ;; Prefer the smaller closed form for an ordinary progression.
        ;; A matching second test keeps the last iteration ordinary.
        (when (and (not events) (not (or guards literals selected))
                   (eq :branch (hir-instruction-opcode (hir-block-terminator head)))
                   (or (not mirror)
                       (and (eq mirror-step update)
                            (eq (svref mirror 2) (second (native-active-branch-test (hir-block-terminator head)))))))
          (let ((limit bound))
            (setq fallback
                  (lambda ()
                    (native-recurrence-plan counter limit op update writes reads math checks cost clear
                                            nodes owners (second tests) operations)))))
        (need (and (not recurrence) (not (third writes)) (not (fifth reads))))
        (multiple-value-bind (base delta) (translation update)
          (when (eq base counter) (setq step delta)))
        ;; The same endpoint test admits a known stride and a stable
        ;; operand. For the latter, STEP records the required direction.
        ;; The emitter checks the actual delta before using it.
        (when (and (null step) (member update math) (member op '(< <= > >=)))
          (let* ((a (second update)) (b (third update))
                 (stride (cond ((eq a counter) b) ((and (eq (first update) '+) (eq b counter)) a)))
                 (source (held stride)))
            (need source)
            (push update observed)
            (setq step (if (member op '(< <=)) 1 -1)
                  variable (list source (eq (first update) '-) (plusp step)))))
        (need (and (small step) (not (zerop step))
                   (or (and (eq op '/=) (= 1 (abs step)))
                       (member op (if (plusp step) '(< <=) '(> >=))))))
        (multiple-value-setq (bound offset) (translation bound))
        (need (or (small bound) (held bound)))
        ;; Adjust the exclusive limit to an inclusive endpoint. Include
        ;; the step unless the final exit still needs ordinary execution.
        (let* ((index (native-range-local counter t)) (total (and sum (native-range-local sum t)))
               (finalp (and events (not guards) (second tests) (native-transfer-final-p nodes counter exits owners budget)))
               (advance (or (not (second tests)) finalp))
               (shift (+ offset (if (member op '(<= >=)) 0 (if (plusp step) -1 1))
                         (if (and advance (not variable)) step 0)))
               (stride (if variable (append variable (list advance)) step)))
          (need (and index (or (not sum) total)))
          (when events
            (let ((data (held array))
                  (axes nil) (trailing nil))
              (need data)
              (dolist (event events)
                (let ((fixed nil) (tail nil))
                  (loop for args on (second event) for item = (first args) do
                    (multiple-value-bind (base delta) (translation item)
                      (cond ((eq base counter)
                             (need (not tail))
                             (setq tail (length (rest args)))
                             (setf (second event) delta))
                            (t (push item fixed)))))
                  (need (and tail (or (zerop tail) (not (rest events)))))
                  (setq fixed (nreverse fixed))
                  (if trailing
                      (need (and (= tail trailing) (every #'eql fixed axes)))
                      (setq trailing tail axes fixed))))
              (need (every (lambda (item) (or (assoc item writes) (member item axes))) reads))
              (setq axes
                (mapcar (lambda (axis)
                          (if (small axis) (list axis)
                              (let ((row (and (external axis) (not (assoc axis writes))
                                              (native-range-local axis (member axis reads)))))
                                (need (integerp row))
                                row))) axes))
              ;; A read-only reduction commits only checked integer slots.
              ;; SVREF hits require physical i31s. AREF and ROW-MAJOR-AREF
              ;; can also hit on packed integers outside that interval.
              ;; Prove each continuing edge for this exact observed load.
              ;; Keep constant-delta counters on the predicate scan.
              (when (and guards sum (not (native-range-delta change sum))
                         (< access 5) (not literals)
                         (not (rest events)) (eq (caar events) :load) (not (fourth (car events)))
                         (let ((type (case access ((1 2) 'bit) (4 '(signed-byte 31)) (t 'integer))))
                           (every
                            (lambda (item)
                              (destructuring-bind (test x y positive) item
                                (and (eq x (car events))
                                     ;; A direct truth test uses EQ against NIL.
                                     ;; Only EQ/EQL also take a boolean as a second operand.
                                     (if (and (member test '(eq eql)) (member y '(:nil t)))
                                         (and (not positive) (hir-type-proves-p type '(not symbol)))
                                         (and (or (integerp y)
                                                  (and (eq y :nil) (standard-function-predicate-type test)))
                                              (hir-type-proves-p
                                               (hir-inline-result-type test
                                                 (cons type (when (integerp y) (list (list 'eql y)))))
                                               (if positive '(not null) 'null)))))))
                            guards)))
                (setq guards nil))
              (let* ((r (if (= access 3) 0 rank))
                     (transfer (if guards
                                   (native-predicate-transfer guards events sum change math observed
                                     r access data axes trailing cost extra clear literals)
                                   (native-transfer-plan events sum change math observed
                                     r access data axes trailing selectors cost extra clear finalp))))
                (return-from native-range-plan
                  (when transfer (list* index bound total stride shift transfer))))))
          (need (every (lambda (item) (assoc item writes)) reads))
          (if sum
              (progn
                (need (and (consp change) (member (first change) '(+ -))))
                (push change observed)
                (when (eq (first change) '-) (incf flags 2))
                (let ((term (cond ((eq sum (second change)) (third change))
                                  ((and (eq (first change) '+) (eq sum (third change))) (second change)))))
                  (cond ((eq term counter))
                        ;; A sequential DO* step reads the updated index.
                        ((and variable (eq term update)) (setq bias :step))
                        ((small term) (incf flags) (setq bias term))
                        (t (multiple-value-bind (base delta) (translation term)
                             (need (eq base counter)) (setq bias delta))))))
              (incf flags))
          ;; Extra arithmetic can signal even when its value is dead.
          (need (every (lambda (form) (member form observed)) math))
          (list index bound total stride shift bias (+ (* 8 cost) flags)))))))

(defun native-range-plans (structured function)
  (let ((policy (hir-function-optimization-policy function)) (fuel (list 1536)) (plans nil))
    (when (and structured *wasm-branch-tests* *wasm-range-planning* *wasm-import-counts*
               *wasm-inline-simple-calls* *wasm-inline-vector-calls*
               *wasm-optimization-barriers* (not (gethash function *wasm-optimization-barriers*))
               (plusp (logand policy 3)) (< (logand 3 (ash policy -2)) 3)
               (< (ash policy -4) 3) (< (hir-function-debug-level function) 2)
               (not (or *wasm-debug* *wasm-dynamic-bindings* *compiler-bootstrapping*
                        *wasm-fixed-call-emitter* *wasm-closed-worker-functions* *wasm-float-pairs*
                        *wasm-named-call-plan*))
               (not (hir-block-predecessors (hir-function-entry function)))
               (not (nthcdr 16 *wasm-tail-calls*)) (<= (length (cdr structured)) 256)
               (<= (hir-function-value-count function) 512))
      ;; The complete owner index bounds the private-cell scan too. No
      ;; partial traversal establishes nonescape or an immutable input.
      (let* ((*wasm-loop-regions* (cdr structured))
             (indexes (hir-instruction-use-index function fuel)) (owners (cdr indexes))
             (cells (and owners (hir-private-cells function *wasm-optimization-barriers*)))
             ;; Copy, fill and last-element loops need no arithmetic packet.
             ;; Both hint scans are bounded by the function value limit.
             (floats (or (and *wasm-tiered-values*
                              (some (lambda (flow) (and (> (length flow) 5) (svref flow 5))) *wasm-tiered-values*))
                         (some (lambda (v) (or (native-float-array-precision v) (native-float-precision v)))
                               (hir-function-values function))))
             (trial (and cells (plusp (hash-table-count cells))
                         (or floats
                             (some (lambda (v)
                                     (let ((p (hir-value-producer v)))
                                       (and (%hir-instruction-p p) (eq (hir-instruction-opcode p) :call)
                                            (member (native-scalar-call-name (hir-instruction-inputs p))
                                                    '((setf aref) (setf row-major-aref)) :test #'equal))))
                                   (hir-function-values function)))
                         (list 512))))
        (when cells
          (loop for region across *wasm-loop-regions* when (and region (plusp (car fuel))) do
            (let* ((nodes (svref region 3))
                   (plan (and (eq (first nodes) (svref region 0)) (not (nthcdr 8 nodes))
                              ;; The integer transfer cannot serve a
                              ;; packed floating-point array, even for
                              ;; simple copies within a single owner.
                              (let ((ordinary (native-range-plan nodes owners cells fuel (car indexes))))
                                (or (and trial (plusp (car trial)) (or (not ordinary) (and floats (eighth ordinary) (not (third ordinary))))
                                         (or (native-range-plan nodes owners cells trial (car indexes) t)
                                             (and (plusp (car trial)) floats
                                                  (not (equal (native-range-path nodes)
                                                              (native-range-path nodes t)))
                                                  (native-range-plan nodes owners cells trial (car indexes) :first))))
                                    ordinary)))))
              (when (and (not plan) (plusp (car fuel)) (eq (first nodes) (svref region 0))
                         (not (nthcdr 48 nodes)))
                (setq plan (native-range-plan nodes owners cells fuel (car indexes) :integer)))
              (when plan (push (cons (first nodes) plan) plans)))))))
    plans))

(defun native-unit-step-input (step down checkedp)
  ;; Normalize only an actual unit literal. In particular (- 1 I) is
  ;; not a predecessor. All operands and fallback calls stay in place.
  (when (and (%hir-instruction-p step) (eq (hir-instruction-opcode step) :call))
    (let* ((inputs (hir-instruction-inputs step)) (name (native-scalar-call-name inputs))
           (binary (member name '(+ -))) (delta (if down -1 1)))
      (when (and (or binary (eq name (if down '1- '1+)))
                 (native-checked-loop-call-p step name (if binary 2 1)
                   (if checkedp (if (member name '(1+ +)) #x7c #x7d) :standard-call))
                 ;; The mixed packet polls but the binary integer helper
                 ;; selected for two known widths has no checkpoint.
                 (not (and binary (not checkedp) (every #'native-integer-width (cddr inputs)))))
        (cond ((or (not binary) (eql (native-i31-literal (fourth inputs)) (if (eq name '+) delta (- delta))))
               (third inputs))
              ((and (eq name '+) (eql (native-i31-literal (third inputs)) delta))
               (fourth inputs)))))))

(defun native-checked-loop-induction (function nodes test raw tiered budget regions &optional checkedp)
  ;; Normalize the continuing edge to LOW < HIGH, preserving the original
  ;; ordered comparison on a miss. Count up from zero or down to zero.
  (flet ((charge (amount)
           (when (minusp (decf (car budget) amount))
             (return-from native-checked-loop-induction)))
         (first-input (instruction opcode)
           (when (and (%hir-instruction-p instruction)
                      (eq (hir-instruction-opcode instruction) opcode))
             (first (hir-instruction-inputs instruction))))
         (slot (table value) (native-value-slot table value)))
   (multiple-value-bind (setup latch body) (native-checked-loop-edges nodes regions budget)
    (let* ((header (first nodes))
           (successors (hir-instruction-attributes (hir-block-terminator header)))
           (kind (third test)) (compare (second test))
           (name (case kind
                   ((:less-real :proven-less-int64) '<) ((:not-less-real :proven-not-less-int64) '>=)
                   ((:greater-real :proven-greater-int64) '>) ((:not-greater-real :proven-not-greater-int64) '<=)))
           (entry (hir-function-entry function)))
    (unless (and setup *wasm-optimization-barriers* (null (hir-block-predecessors entry))
                 name
                 (eq (not (null (member name '(< >))))
                     (eq (if (fourth test) (second successors) (first successors)) body))
                 (native-checked-loop-call-p compare name 2 kind)
                 (not (and *wasm-hoisted-values*
                           (slot *wasm-hoisted-values* (hir-instruction-output compare)))))
      (return-from native-checked-loop-induction))
    ;; Check every operand path that can supply the same snapshot.
    ;; Each path is limited to 16 ordinary reference aliases.
    (charge 48)
    (let* ((inputs (hir-instruction-inputs compare))
           (reversep (member name '(> <=)))
           (low (if reversep (fourth inputs) (third inputs)))
           (high (if reversep (third inputs) (fourth inputs)))
           (down (and (not checkedp) (eql (native-i31-literal low) 0)))
           (current (native-ordinary-snapshot-source (if down high low) raw tiered))
           (read (and current (hir-value-producer current)))
           (cell (first-input read :cell-read))
           (new (and cell (hir-value-producer cell)))
           (initial (first-input new :cell-new))
           (bound (if down low high)) (bound-producer (hir-value-producer bound))
           ;; A value produced in entry or setup can be observed directly.
           ;; For a header copy, observe its already evaluated source.
           (root (first-input bound-producer :copy))
           (root-producer (and root (hir-value-producer root)))
           (write nil) (binding nil) (read-seen nil) (new-seen nil)
           (bound-block nil) (root-block nil))
      (unless (and (native-ordinary-snapshot-p cell raw tiered t)
                   (native-ordinary-snapshot-p initial raw tiered)
                   (or down (eql (native-i31-literal initial) 0))
                   (native-ordinary-snapshot-p bound raw tiered nil checkedp)
                   (slot *wasm-live-values* bound)
                   (%hir-instruction-p bound-producer))
        (return-from native-checked-loop-induction))
      (dolist (candidate (hir-function-bindings function))
        (charge 1)
        (when (eq (hir-binding-cell candidate) cell)
          (when (or binding (hir-binding-captured-p candidate))
            (return-from native-checked-loop-induction))
          (setq binding candidate)))
      ;; Include all validated blocks and operands, even when outside the
      ;; emitted region. Independent reads, including live-out reads, still
      ;; see the ordinary cell. There must be exactly one store.
      (dolist (block (hir-function-blocks function))
        (charge 1)
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (charge 1)
          (cond ((eq instruction new) (setq new-seen (eq block setup)))
                ((eq instruction bound-producer) (setq bound-block block))
                ((eq instruction root-producer) (setq root-block block))
                ((eq instruction read) (setq read-seen (eq block header))))
          (loop for operand in (hir-instruction-inputs instruction) for index from 0 do
            (charge 1)
            (when (eq operand cell)
              (cond ((and (zerop index) (eq (hir-instruction-opcode instruction) :cell-read)))
                    ((and (zerop index) (eq block latch) (null write)
                          (eq (hir-instruction-opcode instruction) :cell-write))
                     (setq write instruction))
                    (t (return-from native-checked-loop-induction)))))))
      ;; The direct cell has a dedicated local, unlike the initializer's
      ;; temporary. Test its stored object on every entrance to a countdown.
      (setq root (cond (down cell)
                       ((or (eq bound-block setup) (eq bound-block entry)) bound)
                       ((and (eq bound-block header)
                             (or (eq root-block setup) (eq root-block entry)))
                        root)))
      (unless (and binding read-seen new-seen write
                   (or down
                       (and (native-ordinary-snapshot-p root raw tiered nil checkedp)
                            (eq (hir-value-kind root) :single)
                            (slot *wasm-live-values* root)
                            (or (not checkedp) (eq (native-checked-integer-bound-root bound) root))
                            (not (slot *wasm-inline-constants* root)))))
        (return-from native-checked-loop-induction))
      (let* ((written (second (hir-instruction-inputs write)))
             (next (native-ordinary-snapshot-source written (unless checkedp raw) tiered))
             (step (and next (hir-value-producer next)))
             (step-input (native-unit-step-input step down checkedp))
             (source (and step-input (native-ordinary-snapshot-source step-input raw tiered))))
        (unless (and source
                     (slot *wasm-scalar-groups* next)
                     (native-ordinary-snapshot-p (hir-instruction-output write) raw tiered)
                     ;; A fresh direct read in the latch also sees the
                     ;; tested value. Its unique write uses this step, so
                     ;; SSA dominance places that write after the read.
                     (or (eq source current)
                         (and (eq (first-input (hir-value-producer source) :cell-read) cell)
                              (loop for instruction in (hir-block-instructions latch)
                                    do (charge 1) thereis (eq instruction (hir-value-producer source)))))
                     (loop for instruction in (hir-block-instructions latch)
                           do (charge 1) thereis (eq step instruction))
                     (or (not checkedp)
                         (let ((proof (gethash step *wasm-proven-integer-arithmetic*))
                               (result (slot raw next)))
                           (and proof (eq (svref proof 2) (native-scalar-call-name (hir-instruction-inputs step)))
                                result (eq (svref result 4) :result)
                                (eq (svref result 1) next)
                                (member root (gethash step *wasm-checked-integer-consumers*))
                                (eq next (native-ordinary-snapshot-source written raw tiered next))))))
          (return-from native-checked-loop-induction))
        ;; Checked storage keeps the admitted arithmetic plan including
        ;; its own poll. Otherwise the guarded operation uses a unit step.
        (unless checkedp
          (let ((facts (make-hash-table :test 'eq)))
            (setf (gethash low facts) 'integer (gethash high facts) 'integer)
            (unless (and (hir-standard-property-negative-p name (cddr inputs) :may-signal facts)
                         (hir-type-proves-p
                           (if down (hir-inline-result-type '1- '((integer 1 1073741823)))
                               (hir-inline-result-type '1+ '((integer 0 1073741822))))
                           '(integer 0 1073741823)))
              (return-from native-checked-loop-induction))))
        (values root current step cell write down)))))))

(defun native-plan-checked-loop-cells (function structured raw)
  (when (<= (length (cdr structured)) 4096)
    (let* ((regions (cdr structured)) (budget (list (- 4096 (length regions)))) (plans nil))
      (loop for region across regions when region do
        (let* ((nodes (svref region 3))
               (test (native-active-branch-test (hir-block-terminator (first nodes)))))
          (when (member (third test) '(:proven-less-int64 :proven-not-less-int64
                                       :proven-greater-int64 :proven-not-greater-int64))
            (multiple-value-bind (bound current step cell write)
                (native-checked-loop-induction function nodes test raw nil budget regions :checked)
              (declare (ignore current step))
              (when (minusp (car budget)) (return-from native-plan-checked-loop-cells))
              (when bound (push (cons cell write) plans))))))
      plans)))

(defun native-vector-snapshot-region (function nodes regions test raw tiered budget)
  (multiple-value-bind (bound current step cell write down)
      (native-checked-loop-induction function nodes test raw tiered budget regions)
    (declare (ignore write))
    (when bound
      (when (minusp (decf (car budget) 16)) (return-from native-vector-snapshot-region))
      (let* ((origin (native-ordinary-snapshot-source bound raw tiered))
             (producer (and origin (hir-value-producer origin)))
             (kind (gethash producer *wasm-inline-simple-calls*))
             ;; These executable entries establish the physical result as well
             ;; as its numeric width. General LENGTH can count a list in i64.
             (bounded (case kind ((:vector-length :checked-vector-length) :i31)
                                 (:character-code :i32)
                                 ;; A binary step on boxed i64 may take a
                                 ;; different dispatch and checkpoint path.
                                 (:integer-length (unless (fourth (hir-instruction-inputs step)) :i32))))
             (accesses nil) (after-step nil) (mirror t))
        (dolist (block (cdr nodes))
          (dolist (instruction (hir-block-instructions block))
            (when (minusp (decf (car budget)))
              (return-from native-vector-snapshot-region))
            ;; Every interior edge advances in the audited order. The only
            ;; step is in the latch. A later AREF in a parallel DO update
            ;; can still use the old SSA index. In the guarded i31 mode
            ;; snapshot that index at comparison instead of advancing it.
            ;; Bounded modes keep the mirror and use ordinary later reads.
            (when (eq instruction step)
              (when bounded (return))
              (setq after-step t))
            (when (native-checked-loop-call-p instruction 'aref 2 :standard-call)
              (when (minusp (decf (car budget) 16))
                (return-from native-vector-snapshot-region))
              (let ((index (fourth (hir-instruction-inputs instruction)))
                    (output (hir-instruction-output instruction)))
                (when (and (eq (native-ordinary-snapshot-source index raw tiered) current)
                           (native-ordinary-snapshot-p output raw tiered)
                           (native-value-slot *wasm-scalar-groups* output))
                  (push instruction accesses)
                  (when after-step (setq mirror nil)))))))
        ;; The same strict edge proves the immediate successor fits even
        ;; without array reads. At minimum SPEED or maximum SPACE keep the
        ;; shared comparison and step unless another consumer benefits.
        (when (or bounded accesses (eq kind :length)
                  (let ((policy (hir-function-optimization-policy function)))
                    (and (plusp (logand policy 3)) (< (logand 3 (ash policy -2)) 3))))
          (values (vector (first nodes) bound (second test) step accesses nil nil bounded mirror down)
                  cell))))))

(defun native-plan-vector-snapshots (function structured raw tiered tiered-comparisons offset &optional reserve)
  (declare (type simple-vector function) (type (unsigned-byte 32) offset))
  ;; Keep the common path native and enter the full audit only for an
  ;; active ordered comparison in a structured loop. Bound the tail-call
  ;; membership checks and sparse region traversal before visiting operands.
  (unless (and structured *wasm-branch-tests* *wasm-optimization-barriers* (not *wasm-fixed-call-emitter*)
               (null (hir-block-predecessors (hir-function-entry function)))
               (null (nthcdr 16 *wasm-tail-calls*))
               (<= (length (cdr structured)) 4096))
    (return-from native-plan-vector-snapshots (values nil nil 0)))
  (let ((regions (cdr structured)) (budget nil) (candidates nil))
    (declare (type simple-vector regions))
    (loop for region across regions when region do
      (let* ((header (svref region 0)) (nodes (svref region 3))
             (test (and (eq (first nodes) header) (second nodes)
                        (let ((end (hir-block-terminator header)))
                          (when (member (third (gethash end *wasm-branch-tests*))
                                        '(:less-real :not-less-real :greater-real :not-greater-real))
                            (native-active-branch-test end))))))
        (when (and test (not (and tiered-comparisons (gethash (second test) tiered-comparisons))))
          (unless budget (setq budget (list (- 4096 (length regions)))))
          (multiple-value-bind (record cell)
              (native-vector-snapshot-region function nodes regions test raw tiered budget)
            (when (minusp (car budget)) (return-from native-plan-vector-snapshots (values nil nil 0)))
            (when record (push (if reserve cell record) candidates))))))
    (when reserve (return-from native-plan-vector-snapshots candidates))
    (when candidates
      (let ((prefixes (make-hash-table :test 'eq)) (operations (make-hash-table :test 'eq))
            (count 0))
        (dolist (record (nreverse candidates))
          (setf (svref record 5) (+ offset count) (svref record 6) (+ offset count 1)
                (gethash (svref record 0) prefixes) record
                (gethash (svref record 2) operations) record
                (gethash (svref record 3) operations) record)
          (dolist (access (svref record 4))
            (setf (gethash access operations) record))
          (incf count 2)
          (compiler-statistic :planning/vector-snapshot
            (cond ((svref record 7) :bounded-counter) ((svref record 4) :raw-aref) (t :guarded-counter))))
        (return-from native-plan-vector-snapshots (values prefixes operations count))))
    (values nil nil 0)))

(defun emit-native-vector-snapshot-prefix (record)
  (let ((bound (svref record 1)))
    ;; Reinitialize the mirror on every fresh entry, including nested loops.
    (when (and (svref record 8) (not (svref record 9)))
      (wasm-integer 0) (wasm-byte #x21) (wasm-u32 (svref record 6)))
    (if (svref record 7)
        (if (eq (svref record 7) :i31) (emit-native-i31-operand bound)
            (progn (wasm-get bound) (wasm-call "native-unbox-int64") (wasm-byte #xa7)))
        (progn
          (emit-native-i31-operand bound t)
          (wasm-byte #x04) (wasm-type :i32)
          (emit-native-i31-operand bound)
          (wasm-byte #x05) (wasm-integer -2147483648)
          (wasm-byte #x0b)))
    (when (and (svref record 8) (svref record 9))
      (wasm-byte #x22) (wasm-u32 (svref record 6)))
    (wasm-byte #x21) (wasm-u32 (svref record 5))))

(defun emit-native-vector-snapshot-mode (record type)
  (wasm-local (svref record 5)) (wasm-integer -2147483648) (wasm-byte #x47)
  (wasm-byte #x04) (wasm-type type))

(defun emit-native-vector-snapshot-comparison (call inputs kind)
  (let ((record (and *wasm-vector-snapshot-operations* (gethash call *wasm-vector-snapshot-operations*))))
    (when record
      (compiler-statistic :optimization/vector-snapshot :comparison)
      (unless (svref record 7) (emit-native-vector-snapshot-mode record :i32))
      (let ((down (svref record 9)) (strict (member kind '(:less-real :greater-real))))
        (if (svref record 8) (wasm-local (svref record 6))
            (progn
              (emit-native-i31-operand
                (if (eq down (not (null (member kind '(:greater-real :not-greater-real)))))
                    (third inputs) (fourth inputs)))
              (wasm-byte #x22) (wasm-u32 (svref record 6))))
        (if down (wasm-integer 0) (wasm-local (svref record 5)))
        (wasm-byte (if down (if strict #x4a #x4c) (if strict #x48 #x4e))))
      (unless (svref record 7)
        (wasm-byte #x05)
        (emit-native-i31-comparison inputs kind t)
        (wasm-byte #x0b))
      t)))

(defun native-plan-low-field-chain (function ldb block raw tiered fuel)
  (multiple-value-bind (byte-uses width position)
        (hir-literal-byte-field-chain ldb function *wasm-optimization-barriers*
                                      fuel t 63)
      (unless byte-uses
        (return-from native-plan-low-field-chain nil))
      (let ((byte (hir-value-producer (caar byte-uses)))
            (uses (make-hash-table :test 'eq))
            (transparent nil) (roots nil) (remaining 0) (phase nil))
        (labels ((decline () (return-from native-plan-low-field-chain nil))
                 (charge () (when (minusp (decf (car fuel))) (decline)))
                 (snapshot (value)
                   (unless (native-ordinary-snapshot-p value raw tiered) (decline))
                   (hir-value-producer value))
                 (expect-use (value consumer position)
                   (when (gethash value uses) (decline))
                   (setf (gethash value uses) (cons consumer position))
                   (incf remaining))
                 (call-reference (call name mode)
                   (let* ((inputs (hir-instruction-inputs call))
                          (reference (second inputs))
                          (producer (snapshot reference))
                          (output (hir-instruction-output call)))
                     (unless (and (eq (gethash call *wasm-inline-simple-calls*) mode)
                                  (cdddr inputs) (null (cddddr inputs))
                                  (eq (native-scalar-call-name inputs) name)
                                  (eq (native-standard-operation reference) name)
                                  (eql (standard-function-result-count name 2) 1)
                                  (snapshot output)
                                  (native-value-slot *wasm-single-calls* output)
                                  (gethash reference *wasm-inline-references*)
                                  (not (or (gethash call *wasm-inline-vector-calls*)
                                           (gethash call *wasm-proven-integer-arithmetic*)

                                           (native-named-call-p inputs function)
                                           (member call *wasm-tail-calls* :test #'eq))))
                       (decline))
                     (expect-use reference call 1)
                     (push producer transparent)))
                 (forward-input (producer)
                   (let ((input (first (hir-instruction-inputs producer))))
                     (unless (case (hir-instruction-opcode producer)
                               (:copy t)
                               (:primary (native-value-slot *wasm-scalar-groups* input)))
                       (decline))
                     (push producer transparent)
                     input))
                 (chain-uses (chain origin position)
                   (loop for use in chain
                         for value = (car use) for consumer = (cdr use)
                         for producer = (snapshot value) do
                     (unless (eq producer origin) (forward-input producer))
                     (expect-use value consumer (if (eq consumer ldb) position 0))))
                 (argument-root (operand)
                   (loop repeat 32 for value = operand then (forward-input producer)
                         for producer = (snapshot value) do
                     (charge)
                     (unless (and (%hir-instruction-p producer) (eq (hir-value-kind value) :single))
                       (decline))
                     (case (hir-instruction-opcode producer)
                       (:argument (return-from argument-root producer))
                       (:copy)
                       (otherwise (decline))))
                   (decline))
                 (audit-inputs (instruction)
                   (loop for input in (hir-instruction-inputs instruction) for position from 0 do
                     (charge)
                     (let ((use (gethash input uses)))
                       (when use
                         (unless (and (eq instruction (car use)) (eql position (cdr use)))
                           (decline))
                         (setf (cdr use) nil)
                         (decf remaining))))))
          (call-reference ldb 'ldb :standard-call)
          (call-reference byte 'byte :standard-call)
          (chain-uses byte-uses byte 2)

          (dolist (value (cddr (hir-instruction-inputs byte)))
            (let ((producer (snapshot value)))
              (unless (and (%hir-instruction-p producer)
                           (eq (hir-instruction-opcode producer) :constant))
                (decline))))
          (let ((operands (list (fourth (hir-instruction-inputs ldb)))))
            (setq roots (mapcar #'argument-root operands))
            (dolist (instruction (hir-block-instructions block))
              (charge)
              (let ((opcode (hir-instruction-opcode instruction)))
                (when (member opcode '(:debug-step :debug-resume)) (decline))
                (cond ((eq instruction byte)
                       (when (or phase roots) (decline))
                       (setq phase byte))

                      ((eq instruction ldb)
                       (unless (eq phase byte) (decline))
                       (setq phase ldb))
                      ((null phase) (setq roots (remove instruction roots :test #'eq)))
                      ((eq phase ldb))
                      ((member instruction transparent :test #'eq))
                      ((and (eq opcode :constant) (snapshot (hir-instruction-output instruction))))
                      (t (decline))))
              (audit-inputs instruction))
            (charge)
            (audit-inputs (hir-block-terminator block))
            ;; Keep the LDB definition and all its suffix consumers. Use the
            ;; exact replacement inputs, including any copies still live there.
            (when (and (eq phase ldb) (zerop remaining))
              (list* ldb byte width position operands)))))))

(defun native-plan-literal-byte-extract (function block raw tiered)
  ;; Keep discovery and exact use audits in one bounded budget. This runs
  ;; after the arithmetic plans and cannot use their candidate discovery fuel.
  (let ((fuel (list 1024)))
    (dolist (instruction (hir-block-instructions block))
      (when (minusp (decf (car fuel)))
        (return-from native-plan-literal-byte-extract nil))
      (dolist (input (hir-instruction-inputs instruction))
        (declare (ignore input))
        (when (minusp (decf (car fuel)))
          (return-from native-plan-literal-byte-extract nil)))
      (when (and (eq (gethash instruction *wasm-inline-simple-calls*) :standard-call)
                 (eq (hir-standard-operation-leaf (second (hir-instruction-inputs instruction))) 'ldb))
        (let ((plan (native-plan-low-field-chain function instruction block raw tiered fuel)))
          (when plan (return-from native-plan-literal-byte-extract plan)))))))

(defun native-function-plan (function)
  (declare (type simple-vector function))
  ;; Cache the lowering facts separately from the emitted literals, closure
  ;; objects and relocation offsets.
  (multiple-value-bind (targets forward blocks) (native-reachable-blocks function)
   (let* ((structured (unless (or forward targets) (native-loop-plan function blocks)))
        (direct (or forward structured))
        (*wasm-inline-constants* nil)
        (cell-write-p (multiple-value-bind (constants writes) (native-inline-constants function blocks)
                        (setq *wasm-inline-constants* constants)
                        writes))
        (*wasm-local-cells* (native-direct-cells function))
        (*wasm-dynamic-bindings*
          (when (or targets
                    (some (lambda (block)
                            (some (lambda (instruction)
                                    (eq (hir-instruction-opcode instruction) :dynamic-bind))
                                  (hir-block-instructions block))) blocks))
            (native-block-environments function blocks targets forward)))
        (*wasm-entry-environment* (hir-function-environment function))
        ;; Keep early opcode selection and private callee admission conservative.
        ;; This audit changes only the caller's ordinary value transport.
        (*wasm-full-groups* (native-full-groups function (null targets)))
        (*wasm-scalar-groups* (native-scalar-groups function *wasm-full-groups*))
        ;; Planning a callee can run while its caller is being emitted.
        ;; Width caches use function-local IDs and cannot cross that boundary.
        (*wasm-integer-widths* nil)
        (*wasm-single-calls* (native-single-calls function *wasm-scalar-groups*))
        (*wasm-tail-calls* (native-tail-calls function))
        (*wasm-branch-tests* (native-plan-branch-tests function blocks (if forward :forward (cdr structured))))
        (*wasm-reused-values* nil)
        (*wasm-hoisted-values* nil)
        (*wasm-low-field* nil)
        (*wasm-live-values* (native-live-values function *wasm-dynamic-bindings* blocks))
        (reused (native-plan-predicate-reuse function blocks))
        (locals nil) (count 0) (literals nil) (prefixes nil) (raw-count 0) (unboxed nil) (wide-count 0)
        (tiered nil) (tiered-comparisons nil) (float-pairs nil)
        (snapshot-prefixes nil) (snapshot-operations nil)
        (literal-locals (make-hash-table :test 'eq))
        (dispatch (unless direct (native-dispatch-targets function targets blocks)))
        (next-blocks (make-array (hir-function-block-count function) :initial-element nil)))
    (declare (type (unsigned-byte 32) count) (type simple-vector next-blocks) (type list targets blocks literals)
             (type hash-table literal-locals) (type (or null simple-vector) locals))
    (when reused
      (native-predicate-aliases function blocks reused)
      (setq *wasm-reused-values* reused
            *wasm-live-values* (native-live-values function *wasm-dynamic-bindings* blocks)))
    (setq *wasm-hoisted-values* (native-plan-loop-hoists function blocks structured))
    (when *wasm-hoisted-values*
      ;; A formerly fused condition now reads its cached scalar result.
      (when *wasm-branch-tests*
        (maphash (lambda (end test)
          (let ((call (second test)))
            (when (and call (native-value-slot *wasm-hoisted-values* (hir-instruction-output call))
                       (not (svref (native-value-slot *wasm-hoisted-values* (hir-instruction-output call)) 6)))
              (setf (gethash end *wasm-branch-tests*) (list (first test) nil nil (fourth test)
                    (remove call (fifth test) :test #'eq)))))) *wasm-branch-tests*))
      (setq *wasm-live-values* (native-live-values function *wasm-dynamic-bindings* blocks)
            prefixes (native-finalize-loop-hoists function blocks *wasm-hoisted-values*)))
    ;; Keep i32 condition locals before object locals, like the existing
    ;; dispatcher local. Native bytecode decoding treats this prefix as pinned.
    (when prefixes
      (dotimes (id (length prefixes))
        (dolist (record (svref prefixes id))
          (when (svref record 6)
            (setf (svref record 6) (+ (if direct 2 3) raw-count)) (incf raw-count)))))
    (let ((statuses 0) (candidates nil) (stores nil) (array-hint nil) (hinted nil)
          (offset (+ (if direct 2 3) raw-count)))
      (multiple-value-setq (unboxed wide-count statuses candidates stores array-hint)
        (native-plan-unboxed-values function blocks offset forward structured))
      (setq hinted (some #'third candidates))
      (multiple-value-bind (pairs *wasm-float-pairs*)
          (when hinted (native-scalar-pair-plans function candidates))
        (when cell-write-p
          (setq tiered (native-plan-tiered-counters function blocks unboxed structured)))
        (when stores
          (setq tiered (native-plan-float-expressions function stores unboxed tiered nil (list 8192))))
        (when (and candidates (not *wasm-dynamic-bindings*)
                   (or hinted array-hint
                       (and tiered (some (lambda (r) (and (> (length r) 4) (svref r 5))) tiered))))
          (setq tiered (native-plan-scalar-floats function candidates unboxed tiered)))
        (setq tiered-comparisons (native-plan-tiered-comparisons blocks tiered))
        (when (eq tiered-comparisons :exhausted) (setq tiered nil tiered-comparisons nil))
        (when pairs
          (multiple-value-setq (unboxed wide-count statuses float-pairs)
            (native-allocate-float-pairs function pairs tiered unboxed wide-count statuses offset))))
      (when (plusp statuses)
        (let ((shifted (make-hash-table :test 'eq)))
          (loop for record across unboxed
                when (and record
                          (not (gethash record shifted))) do
            (setf (gethash record shifted) t)
            (incf (svref record 0) statuses)))
        (incf raw-count statuses)))
    (multiple-value-setq (unboxed wide-count)
      (native-plan-unboxed-checked-copies function structured unboxed wide-count
        (+ (if direct 2 3) raw-count) tiered-comparisons))
    (when structured
      (let ((snapshots 0))
        (multiple-value-setq (snapshot-prefixes snapshot-operations snapshots)
          (native-plan-vector-snapshots function structured unboxed tiered tiered-comparisons (+ 2 raw-count)))
        (let ((added snapshots))
          (when (plusp added)
            ;; Raw records can have multiple SSA aliases. Relocate each once.
            (when unboxed
              (let ((shifted (make-hash-table :test 'eq)))
                (loop for record across unboxed when (and record (not (gethash record shifted))) do
                  (setf (gethash record shifted) t) (incf (svref record 0) added))))
            (incf raw-count added)))))
    (when (and (null *wasm-dynamic-bindings*) (null *wasm-fixed-call-emitter*)
               (null *wasm-closed-worker-functions*)
               (< (hir-function-debug-level function) 2)
               *wasm-optimization-barriers* (not (gethash function *wasm-optimization-barriers*)))
      (when (and (null (cdr (hir-function-blocks function)))
                 *wasm-literal-byte-extract-owners*
                 (gethash function *wasm-literal-byte-extract-owners*))
        (setq *wasm-low-field* (native-plan-literal-byte-extract function
                                 (hir-function-entry function) unboxed tiered))
        (when *wasm-low-field*
          (setq *wasm-live-values* (native-live-values function nil blocks)))))
    ;; Preserve the shared active branch plan. Consumed comparisons emit a
    ;; raw predicate from tiered snapshots at EMIT-NATIVE-CONDITION; checked
    ;; comparisons on backward edges retain their original instruction position.
    (multiple-value-setq (locals count)
      (native-local-layout function blocks (+ (if direct 2 3) raw-count wide-count)))
    ;; Reuse the earlier CFG query; captured landing targets can force dispatch
    ;; even when the entry's graph is acyclic. Price caches after local layout
    ;; so their actual index widths enter the static size estimate.
    (setq literals (native-loop-literals blocks
                     (or forward (and targets (hir-forward-blocks function)))
                     (+ (if direct 2 3) raw-count wide-count count)
                     (and *wasm-direct-workers* (gethash function *wasm-direct-workers*))))
    (loop for tail on blocks do
      (setf (svref next-blocks (the (unsigned-byte 32) (hir-block-id (car tail)))) (cadr tail)))
    (dolist (literal literals)
      (setf (gethash literal literal-locals) (+ (if direct 2 3) raw-count wide-count count)) (incf count))
    (vector targets forward *wasm-inline-constants* *wasm-local-cells*
            *wasm-dynamic-bindings* *wasm-entry-environment* *wasm-live-values*
            *wasm-scalar-groups* *wasm-single-calls* locals count literal-locals literals
            *wasm-tail-calls* (native-value-table function :unknown)
            dispatch (native-block-label-depths function blocks (cdr dispatch)) blocks next-blocks *wasm-branch-tests* structured reused *wasm-hoisted-values* prefixes raw-count unboxed wide-count tiered tiered-comparisons
            snapshot-prefixes snapshot-operations *wasm-low-field* *wasm-full-groups* float-pairs))))

(defun emit-native-function-body (function)
  (let ((*wasm-checked-integer-activity*
          (when *wasm-checked-integer-copies* (make-hash-table :test 'eq))))
    (prog1 (emit-native-function-body-checked function)
      (when *wasm-checked-integer-activity*
        (maphash (lambda (value activity)
                   (declare (ignore value))
                   (unless (= activity 3)
                     (throw 'native-multiple-result-fallback :retry-declared-integer-guards)))
                 *wasm-checked-integer-activity*)))))

(defun emit-native-function-body-checked (function)
  (declare (type simple-vector function))
  ;; Boxed SSA values are externref locals. Acyclic and proven loop regions
  ;; use direct branches; arbitrary control-flow graphs retain the dispatcher.
  (let* ((*wasm-current-function* function)
         (*wasm-last-local* nil)
         (*wasm-last-restore* nil)
         ;; Unit initializers run once. Other stable closures may share
         ;; their function object, as permitted by CLHS FUNCTION.
         (*wasm-static-closures* (unless (and *wasm-literal-groups* (gethash function *wasm-literal-groups*))
                                  (make-hash-table :test 'eq)))
         (root (loop for root = function then (hir-function-parent root)
                    while (hir-function-parent root) finally (return root)))
        (group (and *wasm-literal-groups* (gethash root *wasm-literal-groups*)))
        (*wasm-literals* (if group (first group) *wasm-literals*))
        (*wasm-literal-index* (if group (second group) *wasm-literal-index*))
        (plan (or (and *wasm-function-plans* (gethash function *wasm-function-plans*))
                  (let ((plan (native-function-plan function)))
                    (when *wasm-function-plans* (setf (gethash function *wasm-function-plans*) plan))
                    plan)))
        (*wasm-named-call-plan* (native-plan-named-call-sites function plan))
        (targets (svref plan 0)) (forward (svref plan 1))
        (structured (svref plan 20)) (direct (or forward structured))
        (blocks (svref plan 17))
        (last-id (hir-block-id (car (last blocks))))
        (dispatch (svref plan 15))
        (*wasm-label-depths* (svref plan 16))
        (*wasm-next-blocks* (svref plan 18))
        (*wasm-branch-tests* (svref plan 19))
        (*wasm-reused-values* (svref plan 21))
        (*wasm-hoisted-values* (svref plan 22))
        (*wasm-loop-hoists* (svref plan 23))
        (raw-count (svref plan 24))
        (*wasm-unboxed-values* (svref plan 25))
        (wide-count (svref plan 26))
        (*wasm-tiered-values* (svref plan 27))
        (*wasm-tiered-comparisons* (svref plan 28))
        (*wasm-vector-snapshot-prefixes* (svref plan 29))
        (*wasm-vector-snapshot-operations* (svref plan 30))
        (*wasm-low-field* (svref plan 31))
        (*wasm-full-groups* (svref plan 32))
        (*wasm-float-pairs* (svref plan 33))

        (*wasm-dispatch-indices* (car dispatch))
        (*wasm-inline-constants* (svref plan 2)) (*wasm-local-cells* (svref plan 3))
        (*wasm-dynamic-bindings* (svref plan 4)) (*wasm-entry-environment* (svref plan 5))
        (*wasm-live-values* (svref plan 6)) (*wasm-scalar-groups* (svref plan 7))
        (*wasm-single-calls* (svref plan 8)) (*wasm-locals* (svref plan 9)) (count (svref plan 10))
        (*wasm-literal-locals* (svref plan 11))
        (*wasm-tail-calls* (svref plan 13)) (*wasm-integer-widths* (svref plan 14)))
   (declare (type simple-vector plan *wasm-integer-widths* *wasm-inline-constants*
                  *wasm-local-cells* *wasm-live-values* *wasm-scalar-groups* *wasm-full-groups*
                  *wasm-single-calls* *wasm-locals* *wasm-label-depths*)
            (type (unsigned-byte 32) count)
            (type hash-table *wasm-literal-locals*))
   (let* ((supplied (native-supplied-sites function blocks))
          (*wasm-supplied-sites* (car supplied))
          (*wasm-keyword-position* nil)
          (*wasm-keyword-start*
           ;; A second lookup can reuse the packet scan. Restrict start so
           ;; adding the bounded suffix offsets never wraps an i32.
           (when (member '&key (hir-function-parameters function))
             (let ((start nil))
               (loop for block in blocks thereis
                 (loop for instruction in (hir-block-instructions block)
                       when (and (member (hir-instruction-opcode instruction) '(:keyword-present :keyword-argument))
                                 (not (and *wasm-supplied-sites* (gethash instruction *wasm-supplied-sites*))))
                         do (let ((index (first (hir-instruction-attributes instruction))))
                              (when (<= index 16)
                                (if (eql index start) (return index) (setq start index)))))))))
         (*wasm-keyword-layout* nil)
         (*wasm-forwarded-arguments* (native-forwarded-argument-sites function))
         (*wasm-multiple-result-count* (and *wasm-multiple-result-functions*
                                          (gethash function *wasm-multiple-result-functions*)))
         (*wasm-multiple-result-locals* (native-value-table function))
         (*wasm-captured-result-locals* (native-value-table function))
         (*wasm-return-edges* (native-return-edges blocks forward structured))
         (captured-groups (native-captured-result-groups function blocks))
         (captured-count 0) (tiered-count 0)
         (ranges (native-range-plans structured function)) (declined nil)
         (scoped-calls
           (native-scoped-call-sites-p function plan)))
    ;; The primary and secondary results have ordinary reference locals, but
    ;; never an allocated Lisp packet. Dead component stores disappear during
    ;; the existing liveness/stack pass. Primary-only demand keeps its scalar
    ;; representation and does not allocate these locals at all.
    (let ((local-groups (native-local-result-groups function blocks))
          (worker-groups (or *wasm-multiple-result-count*
              (some (lambda (block)
                      (some (lambda (instruction)
                              (and (eq (hir-instruction-opcode instruction) :call)
                                   (native-multiple-call-count (hir-instruction-inputs instruction) instruction)))
                            (hir-block-instructions block))) blocks))))
     (when (or local-groups worker-groups)
      (dolist (value (hir-function-values function))
        (let* ((arity (and (eq (hir-value-kind value) :multiple)
                           (native-result-arity value *wasm-local-result-arities*)))
               (origin (hir-value-producer value)))
          (when (and arity (not (native-value-slot *wasm-scalar-groups* value))
                     (or (and local-groups (native-value-slot local-groups value))
                         (and worker-groups (<= 2 arity 4)))
                     (or (not (%hir-instruction-p origin))
                         (member (hir-instruction-opcode origin) '(:values :copy))
                         (and (eq (hir-instruction-opcode origin) :call)
                              (native-multiple-call-count (hir-instruction-inputs origin) origin))))
            (let ((locals nil))
              (dotimes (i arity)
                (push (+ (if direct 2 3) raw-count wide-count count) locals) (incf count))
              (setf (native-value-slot *wasm-multiple-result-locals* value) (nreverse locals))))))))
   (when *wasm-forwarded-arguments*
     (push (+ (if direct 2 3) raw-count wide-count count) *wasm-forwarded-arguments*)
     (incf count))
   (when scoped-calls
     (setq *wasm-call-frame-locals* (list nil (+ (if direct 2 3) raw-count wide-count count)))
     (incf count))
   ;; Keep all existing raw and reference indices stable. Captured counts have
   ;; their own trailing I32 local group and force typed register allocation.
   (when captured-groups
     (dolist (value (hir-function-values function))
       (when (native-value-slot captured-groups value)
         (let ((locals nil))
           (dotimes (i 4)
             (push (+ (if direct 2 3) raw-count wide-count count) locals) (incf count))
           (setf (native-value-slot *wasm-captured-result-locals* value)
                 (append (nreverse locals) (list captured-count)))
           (incf captured-count))))
     (dolist (value (hir-function-values function))
       (let ((locals (native-value-slot *wasm-captured-result-locals* value)))
         (when locals (incf (fifth locals) (+ (if direct 2 3) raw-count wide-count count))))))
   ;; All admitted edges end at the first read in the true block, so their
   ;; positions have disjoint live ranges in this activation.
   (when (cdr supplied)
     (setq *wasm-keyword-position* (+ (if direct 2 3) raw-count wide-count count captured-count))
     (incf captured-count))
   ;; Admitted regions have no child loops. Reuse one decline flag and
   ;; reset it on each ordinary entry, including enclosing loop iterations.
   (when (and ranges (some (lambda (entry) (not (eq (second entry) :lanes))) ranges))
     (setq declined (+ (if direct 2 3) raw-count wide-count count captured-count))
     (incf captured-count))
   (setq *wasm-extra-i32-locals-p* (or (plusp captured-count) *wasm-keyword-start*))
   (setq tiered-count (native-assign-tiered-locals *wasm-tiered-values* *wasm-tiered-comparisons*
                        (+ (if direct 2 3) raw-count wide-count count captured-count)))
   (when scoped-calls
     (setf (first *wasm-call-frame-locals*)
       (+ (if direct 2 3) raw-count wide-count count captured-count (* 4 tiered-count))))
   (when *wasm-function-relocations*
     (setf (gethash function *wasm-function-relocations*) nil))
   (compiler-statistic :lowering/function-control
     (cond (structured :structured) (forward :forward) (t :dispatcher)))
   (when *wasm-unboxed-values*
     (loop for record across *wasm-unboxed-values* when record do (setf (svref record 3) nil)))
   (when *native-tail-decisions* (native-observe-tail-candidates function blocks))
   (let ((base (+ (if direct 2 3) raw-count wide-count count captured-count (* 4 tiered-count)
                  (if scoped-calls 1 0) (if *wasm-keyword-start* 1 0)))
         (lane-groups nil) (*wasm-scalar-locals* nil))
    (when (and ranges (find :lanes ranges :key #'second))
      (multiple-value-setq (lane-groups base) (native-lane-locals ranges base))
      (when lane-groups (setq *wasm-extra-i32-locals-p* t)))
    (when (and *wasm-scalar-entries* (gethash function *wasm-scalar-entries*))
      (setq *wasm-scalar-locals* base))
   (with-wasm-bytes
    (wasm-u32 (+ (if (or (not direct) (plusp raw-count)) 2 1)
                 (if (plusp wide-count) 1 0) (if (plusp captured-count) 1 0)
                 (if (or scoped-calls *wasm-keyword-start*) 1 0)
                 (if (plusp tiered-count) 4 0) (length lane-groups)))
    (when (or (not direct) (plusp raw-count))
      (wasm-u32 (+ (if direct 0 1) raw-count)) (wasm-type :i32))
    (when (plusp wide-count) (wasm-u32 wide-count) (wasm-type :i64))
    (wasm-u32 count) (wasm-type :object)
    (when (plusp captured-count) (wasm-u32 captured-count) (wasm-type :i32))
    (when (plusp tiered-count)
      (dolist (type '(:i32 :i31 :i64 :object))
        (wasm-u32 tiered-count) (wasm-type type)))
    (when (or scoped-calls *wasm-keyword-start*)
      (when *wasm-keyword-start*
        (setq *wasm-keyword-layout*
              (+ (if direct 2 3) raw-count wide-count count captured-count
                 (* 4 tiered-count) (if scoped-calls 1 0))))
      (wasm-u32 (if (and scoped-calls *wasm-keyword-start*) 2 1)) (wasm-type :i32))
    (dolist (group lane-groups)
      (wasm-u32 (first group)) (dolist (byte (rest group)) (wasm-byte byte)))
    ;; This entry is callable directly through its module export. Snapshot raw
    ;; foreign slot storage before initializers, literal resolution or callbacks.
    ;; Internal fixed workers remove this prologue when replacing packet reads
    ;; with their already evaluated scalar Wasm parameters.
    (if *wasm-scalar-locals* (emit-native-scalar-ingress function)
        (progn
          (wasm-local 1)
          (when *wasm-forwarded-arguments*
            (wasm-byte #x22) (wasm-u32 (car *wasm-forwarded-arguments*)))
          (wasm-call "native-ingress-arguments") (wasm-byte #x21) (wasm-u32 1)))
    (when *wasm-keyword-start*
      (when *wasm-scalar-locals*
        (wasm-local *wasm-scalar-locals*) (wasm-integer 0) (wasm-byte #x48)
        (wasm-byte #x04) (wasm-byte #x40))
      (wasm-local 1) (wasm-integer *wasm-keyword-start*) (wasm-call "native-keyword-layout")
      (wasm-byte #x21) (wasm-u32 *wasm-keyword-layout*)
      (when *wasm-scalar-locals* (wasm-byte #x0b)))
    (dolist (literal (svref plan 12))
      (let ((*wasm-literal-locals* nil)) (wasm-literal literal))
      (wasm-byte #x21) (wasm-u32 (gethash literal *wasm-literal-locals*)))
    (when (native-value-slot *wasm-live-values* (hir-function-environment function))
      (wasm-call "native-environment") (wasm-set (hir-function-environment function)))
    (when forward
      (emit-native-forward blocks)
      (return-from emit-native-function-body-checked *wasm-bytes*))
    (when structured
      (let ((*wasm-structured-labels* (make-array (hir-function-block-count function) :initial-element nil))
            (*wasm-loop-regions* (cdr structured))
            (*wasm-control-depth* 0))
        (emit-native-structured-region (car structured) nil nil ranges declined))
      (wasm-byte #x0b)
      (return-from emit-native-function-body-checked *wasm-bytes*))
    ;; Fresh i32 locals already contain zero. No prologue work writes the
    ;; dispatcher local, so only a nonzero initial dispatch index needs a store.
    (let ((initial (svref *wasm-dispatch-indices* (hir-block-id (hir-function-entry function)))))
      (unless (zerop initial) (wasm-integer initial) (wasm-byte #x21) (wasm-u32 2)))
    (when targets
      (setq *wasm-exceptions* t)
      (wasm-byte #x03) (wasm-byte #x40) ; resume after a caught lexical exit
      (wasm-byte #x02) (wasm-byte #x40) ; exception landing pad
      ;; TRY_TABLE catches the existing payload-free runtime transfer tag.
      (dolist (byte '(#x1f #x40 1 0 0 0)) (wasm-byte byte)))
    (wasm-byte #x03) (wasm-byte #x40) ; dispatch loop
    (wasm-byte #x02) (wasm-byte #x40) ; invalid program counter
    (dotimes (i (svref *wasm-label-depths* last-id)) (wasm-byte #x02) (wasm-byte #x40))
    (wasm-local 2) (wasm-byte #x0e) (wasm-u32 (length (cdr dispatch)))
    (dolist (id (cdr dispatch)) (wasm-u32 (1- (svref *wasm-label-depths* id))))
    (wasm-u32 (svref *wasm-label-depths* last-id))
    ;; BR_TABLE selects a block in constant time. The earlier chain of IFs
    ;; rescanned every preceding block on each edge of a compiler's inner loop.
    (let ((*wasm-dispatch-depth* (1+ (svref *wasm-label-depths* last-id))) (depth 0))
     (loop for tail on blocks for block = (car tail) for next = (cadr tail) do
      (let ((current (svref *wasm-label-depths* (hir-block-id block))))
        (unless (= current depth)
          (wasm-byte #x0b) (decf *wasm-dispatch-depth*) (setq depth current)))
      (let* ((terminator (emit-native-block-operations block nil)) (inputs (hir-instruction-inputs terminator))
             (successors (hir-instruction-attributes terminator)))
        (ecase (hir-instruction-opcode terminator)
          (:unreachable (wasm-byte #x00))
          (:throw (emit-native-throw inputs))
          (:return (emit-native-return (first inputs) block) (wasm-byte #x0f))
          (:jump (emit-native-jump (first successors) (first inputs) block))
          (:block-return
           (if successors (emit-native-jump (first successors) (third inputs) block)
               (emit-native-block-return inputs)))
          (:branch (emit-native-branch terminator block next))))
      ))
    (wasm-byte #x0b) (wasm-byte #x00) ; invalid program counter traps
    (wasm-byte #x0b) (wasm-byte #x00)
    (when targets
      (wasm-byte #x0b) (wasm-byte #x0b) ; try and landing pad
      (dolist (target targets)
        (wasm-get (hir-target-token target)) (wasm-call "native-block-match")
        (wasm-byte #x04) (wasm-byte #x40)
        (wasm-call "native-block-values")
        (let ((parameter (first (hir-block-parameters (hir-target-block target)))))
          (if parameter
              (progn (when (native-value-slot *wasm-scalar-groups* parameter) (wasm-call "native-primary"))
                     (wasm-set parameter))
              (wasm-byte #x1a)))
        (wasm-integer (svref *wasm-dispatch-indices* (hir-block-id (hir-target-block target))))
        (wasm-byte #x21) (wasm-u32 2)
        (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b))
      (wasm-byte #x08) (wasm-u32 0) ; propagate foreign transfers unchanged
      (wasm-byte #x0b) (wasm-byte #x00))
    (wasm-byte #x0b))))))

(defun native-literal-groups (entries)
  (let ((groups (make-hash-table :test 'eq)))
    (dolist (entry entries)
      ;; Nested bare entries use the same bank as their lexical root and
      ;; siblings, exactly as EMIT-NATIVE-FUNCTION-BODY selects it.
      (let* ((root (loop for root = entry then (hir-function-parent root)
                         while (hir-function-parent root) finally (return root)))
             (group (or (gethash root groups)
                        (setf (gethash root groups)
                          (list (make-array 16 :adjustable t :fill-pointer 0) (make-hash-table :test 'eq))))))
        (setf (gethash entry groups) group)))
    groups))

(defun native-function-indices (functions)
  (declare (type list functions))
  (let ((indices (make-hash-table :test 'eq)) (index 0))
    (declare (type hash-table indices) (type (unsigned-byte 32) index))
    (dolist (function functions) (setf (gethash function indices) index) (incf index))
    indices))

(defun native-argument-usage (function)
  ;; Prove which operands a verified private worker reads. Captures by escaping
  ;; closures remain live; declarations alone never establish non-use.
  (when *wasm-argument-usages*
    (multiple-value-bind (usage found) (gethash function *wasm-argument-usages*)
      (when found (return-from native-argument-usage usage))))
  (let ((arity (native-fixed-arity function)))
    (when (and arity (< (hir-function-debug-level function) 2))
      (let* ((plan (or (gethash function *wasm-function-plans*)
                       (setf (gethash function *wasm-function-plans*) (native-function-plan function))))
             (live (svref plan 6)) (mask 0))
        (dolist (value (hir-function-values function))
          (let ((producer (hir-value-producer value)))
            (when (and (%hir-instruction-p producer)
                       (eq (hir-instruction-opcode producer) :argument)
                       (native-value-slot live value))
              (setq mask (logior mask (ash 1 (first (hir-instruction-attributes producer))))))))
        ;; An all-used mask supplies no useful optimization information.
        ;; This also avoids metadata for zero-argument initializers.
        (unless (= mask (1- (ash 1 arity))) mask)))))

(defun native-primary-functions (unit entries)
  ;; A code-origin fact is not an escape certificate. Audit every reference,
  ;; including dead instructions, before changing a private body's results.
  ;; Only direct calls, copies and completely unused lexical cells are admitted.
  (when (or *wasm-debug* *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
    (return-from native-primary-functions nil))
  (let ((candidates (make-hash-table :test 'eq)) (bad (make-hash-table :test 'eq))
        (used (make-hash-table :test 'eq)) (called (make-hash-table :test 'eq))
        (full (make-hash-table :test 'eq)) (fuel 65536))
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf fuel (+ 1 (hir-function-value-count function))))
        (return-from native-primary-functions nil))
      (dolist (block (hir-function-blocks function))
        (when (minusp (decf fuel)) (return-from native-primary-functions nil))
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (when (minusp (decf fuel)) (return-from native-primary-functions nil))
          (dolist (input (hir-instruction-inputs instruction))
            (when (minusp (decf fuel)) (return-from native-primary-functions nil))
            (setf (gethash input used) t)))))
    (dolist (function (hir-unit-functions unit))
      (when (and (gethash function *wasm-direct-workers*)
                 (null (hir-function-captures function))
                 (not (gethash function *wasm-optimization-barriers*))
                 (not (member function entries :test #'eq))
                 (some (lambda (block)
                         (some (lambda (instruction)
                                 (and (eq (hir-instruction-opcode instruction) :values)
                                      (cdr (hir-instruction-inputs instruction))))
                               (hir-block-instructions block)))
                       (hir-function-blocks function))
                 (zerop (hir-function-debug-level function))
                 (native-simple-callee-p function))
        (setf (gethash function candidates) t)))
    (when (zerop (hash-table-count candidates)) (return-from native-primary-functions nil))
    (dolist (function (hir-unit-functions unit))
      (dolist (block (hir-function-blocks function))
        (dolist (instruction (cons (hir-block-terminator block) (hir-block-instructions block)))
          (let ((opcode (hir-instruction-opcode instruction))
                (output (hir-instruction-output instruction)))
            (loop for input in (hir-instruction-inputs instruction) for index from 0 do
              (let ((target (native-known-callee input)))
                (when (gethash target candidates)
                  (cond
                    ((and (eq opcode :call) (= index 1)
                          (eql (length (cddr (hir-instruction-inputs instruction))) (native-fixed-arity target)))
                     (setf (gethash target called) t)
                     (let ((demand (or (gethash function full)
                                       (setf (gethash function full) (native-full-groups function)))))
                       (when (native-value-slot demand output) (setf (gethash target bad) t))))
                    ((and (eq opcode :copy) (eq target (native-known-callee output))))
                    ((and (eq opcode :cell-new) (not (gethash output used))
                          (not (gethash output *wasm-optimization-barriers*))
                          (not (hir-binding-captured-p (first (hir-instruction-attributes instruction))))))
                    (t (setf (gethash target bad) t))))))))))
    (maphash (lambda (function present)
               (declare (ignore present))
               (unless (and (gethash function called) (not (gethash function bad)))
                 (remhash function candidates))) candidates)
    candidates))

(defun native-plan-argument-usages (unit)
  ;; Only exact HIR calls can shed operand roots. Plan their targets once with
  ;; no recursive mask queries, then invalidate callers whose dependencies can
  ;; shrink. All other cached function plans remain reusable.
  (when (or *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
    (return-from native-plan-argument-usages nil))
  (let ((targets (make-hash-table :test 'eq)) (callers (make-hash-table :test 'eq))
        (pending (make-hash-table :test 'eq)) (fuel 65536))
    (dolist (function (hir-unit-functions unit))
      (when (minusp (decf fuel (+ 1 (hir-function-value-count function))))
        (return-from native-plan-argument-usages nil))
      (dolist (block (hir-function-blocks function))
        (when (minusp (decf fuel)) (return-from native-plan-argument-usages nil))
        (dolist (instruction (hir-block-instructions block))
          (when (minusp (decf fuel)) (return-from native-plan-argument-usages nil))
          (dolist (input (hir-instruction-inputs instruction))
            (declare (ignore input))
            (when (minusp (decf fuel)) (return-from native-plan-argument-usages nil)))
          (when (eq (hir-instruction-opcode instruction) :call)
            (let* ((inputs (hir-instruction-inputs instruction))
                   (target (native-known-callee (second inputs))))
              (when (and target (gethash target *wasm-direct-workers*)
                         (eql (length (cddr inputs)) (native-fixed-arity target)))
                (setf (gethash target targets) t)
                (push function (gethash target callers))))))))
    (let ((*wasm-argument-usages* nil))
      (maphash (lambda (target present)
                 (declare (ignore present))
                 (setf (gethash target pending) (native-argument-usage target))) targets))
    (setq *wasm-argument-usages* pending)
    (maphash (lambda (target usage)
               (when usage
                 (dolist (caller (gethash target callers)) (remhash caller *wasm-function-plans*)))) pending)))

(defun native-scalar-workers (functions)
  (let ((entries (make-hash-table :test 'eq)) (origins (make-hash-table :test 'eq)) (workers nil))
    (unless (or *compiler-bootstrapping* *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
      (dolist (function functions)
        (let ((check (first (hir-block-instructions (hir-function-entry function)))))
          (when (and (< (hir-function-debug-level function) 2)
                     check (eq :check-arguments (hir-instruction-opcode check))
                     (not (native-fixed-arity function))
                     (<= (first (hir-instruction-attributes check)) +native-scalar-width+)
                     (not (eq (native-scalar-key-start function) :mixed)))
            (let ((worker (copy-seq function)))
              (setf (gethash function entries) worker (gethash worker origins) function)
              (push worker workers))))))
    (values entries origins (nreverse workers))))

(defun native-scalar-worker-body (body)
  ;; HIR planning still numbers temporaries above the two packet parameters.
  ;; The binder uses six fresh indices beyond the last local. Install these
  ;; as Wasm parameters, with the packet (local 1) sharing scalar slot A.
  (multiple-value-bind (ops offset locals) (native-read-ops body)
    (let ((base (+ offset locals)) (cursor 0))
      (with-wasm-bytes
        (loop for op across ops for code = (native-op-code op)
              when (member code '(#x20 #x21 #x22)) do
          (let ((index (native-op-argument op)))
            (wasm-append-range body cursor (native-op-start op))
            (wasm-byte code)
            (wasm-u32 (cond ((>= index base) (+ 1 (- index base)))
                            ((zerop index) 0) ((= index 1) 2)
                            (t (+ index +native-scalar-width+))))
            (setq cursor (native-op-end op))))
        (wasm-append body cursor)))))

(defun native-scalar-wrapper (function worker)
  (with-wasm-bytes
    (wasm-u32 0) (wasm-local 0) (wasm-integer -1) (wasm-local 1)
    (dotimes (i (1- +native-scalar-width+)) (wasm-null))
    (wasm-byte #x12)
    (push (list (length *wasm-bytes*) worker) (gethash function *wasm-function-relocations*))
    (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
    (wasm-byte #x0b)))

(defun native-direct-workers (functions)
  ;; These entries are private to this module. Public entries and exported
  ;; function objects retain the checked two-argument convention.
  (let ((forward (make-hash-table :test 'eq)) (reverse (make-hash-table :test 'eq)) (workers nil))
    (when (or (not *compiler-bootstrapping*) *wasm-bootstrap-direct-workers*)
      (dolist (function functions)
        (when (and
                   ;; The linked image loader creates the root factory through
                   ;; its ordinary packet entry, without direct-entry metadata.
                   ;; Its children attach their workers in the factory itself.
                   (or (not *compiler-bootstrapping*) (hir-function-parent function))
                   (< (hir-function-debug-level function) 2)
                   (native-fixed-arity function))
          (let ((worker (copy-seq function)))
            (setf (gethash function forward) worker (gethash worker reverse) function)
            (push worker workers)))))
    (values forward reverse (nreverse workers))))

(defun native-direct-worker-body (function body)
  ;; Rewrite the compiler's own checked parameter reads into Wasm parameters.
  ;; Unknown shapes keep a general entry rather than guessing about stack use.
  (let* ((ops (native-read-ops body)) (arity (native-fixed-arity function))
         (argument (native-import-position "native-argument"))
         (check (native-import-position "native-check-arguments"))
         (ingress (native-import-position "native-ingress-arguments"))
         (size (length ops)) (parameters (1+ (native-worker-width arity)))
         (cursor (native-op-start (aref ops 0))))
    (labels ((op (index code &optional value (valuep nil))
               (and (< index size) (= (native-op-code (aref ops index)) code)
                    (or (not valuep) (eql (native-op-argument (aref ops index)) value)))))
      (with-wasm-bytes
        (wasm-append-range body 0 cursor)
        ;; This fixed body is also reachable through a raw exported entry.
        ;; Validate every actual before its caller can use a reference proof.
        (when (and *wasm-reference-sites* (gethash function *wasm-reference-sites*))
          (dotimes (index arity)
            (wasm-local (1+ index)) (wasm-call "native-vector-value") (wasm-byte #x1a)))
        ;; Only local operands change. Copy the intervening instructions together,
        ;; including canonical accesses to the unchanged closure parameter.
        (loop for i from 0 below size for record = (aref ops i) for code = (native-op-code record)
              when (member code '(#x20 #x21 #x22)) do
          (let ((index (native-op-argument record)) (start (native-op-start record)))
            (unless (and (zerop index) (= (native-op-end record) (+ start 2)))
              (when (< cursor start) (wasm-append-range body cursor start))
              (cond
                ((/= index 1)
                 (wasm-byte code)
                 (wasm-u32 (if (zerop index) 0 (+ index (- parameters 2)))))
                ((/= code #x20) (return-from native-direct-worker-body nil))
                ((and (zerop i) (op (1+ i) #x10 ingress t) (op (+ i 2) #x21 1 t))
                 (incf i 2))
                ((and (op (1+ i) #x41) (op (+ i 2) #x10 argument t)
                      (<= 0 (native-op-argument (aref ops (1+ i))))
                      (< (native-op-argument (aref ops (1+ i))) arity))
                 (wasm-local (1+ (native-op-argument (aref ops (1+ i)))))
                 (incf i 2))
                ((and (op (1+ i) #x41 arity t) (op (+ i 2) #x41 arity t)
                      (op (+ i 3) #x10 check t)) (incf i 3))
                (t (return-from native-direct-worker-body nil)))
              (setq cursor (native-op-end (aref ops i))))))
        (when (< cursor (length body)) (wasm-append body cursor))))))

(defun native-reference-value-p (value &optional (depth 4))
  ;; :ARGUMENT reads a validated packet or a fixed parameter checked on
  ;; entry. A private worker returns one checked reference. Follow only
  ;; copies and the primary projection of that known scalar group.
  (when (and *wasm-reference-sites* (gethash *wasm-current-function* *wasm-reference-sites*)
             (plusp depth))
    (let ((origin (hir-value-producer value)))
      (and (%hir-instruction-p origin)
           (or (gethash origin *wasm-reference-sites*)
               (case (hir-instruction-opcode origin)
                 (:argument t)
                 (:cell-read
                  (let ((sources (and *wasm-reference-sources* (gethash value *wasm-reference-sources*))))
                    (and sources (null (cdr sources))
                         (eq (hir-value-owner (first sources)) *wasm-current-function*)
                         (native-value-slot *wasm-local-cells* (first (hir-instruction-inputs origin)))
                         (native-reference-value-p (first sources) (1- depth)))))
                 (:copy (native-reference-value-p (first (hir-instruction-inputs origin)) (1- depth)))
                 (:primary (let ((group (first (hir-instruction-inputs origin))))
                             (and (native-value-slot *wasm-single-calls* group)
                                  (native-reference-value-p group (1- depth)))))))))))

(defun emit-native-reference-edge (worker &optional public-reference)
  (when public-reference (pushnew worker *wasm-referenced-functions*))
  (wasm-byte (if public-reference #xd2 #x10))
  (push (list (length *wasm-bytes*) worker) (gethash *wasm-current-function* *wasm-function-relocations*))
  (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*))))

(defun native-reference-expression (ops arity)
  ;; Encode the complete operand expression using symbolic import operands so
  ;; the final body can be checked again after import pruning and relocation.
  ;; Every exit must pass through the final RETURN1. A branch to the implicit
  ;; function label would bypass it, even in otherwise well-typed Wasm.
  (let ((depth 0) (arguments nil) (recipe nil) (binary-only nil) (count (length ops)))
    (unless (and (<= 3 count 40)
                 (= #x0b (native-op-code (aref ops (1- count))))
                 (let ((ret (aref ops (- count 2))))
                   (and (member (native-op-code ret) '(#x10 #x12))
                        (equal (first (native-import-at (native-op-argument ret))) "native-return1"))))
      (return-from native-reference-expression nil))
    (dotimes (i (- count 2))
      (let* ((op (aref ops i)) (code (native-op-code op)) (operand (native-op-argument op)))
        (case code
          (#x20 (unless (<= 1 operand arity)
                  (return-from native-reference-expression nil))
                (pushnew (1- operand) arguments)
                (when (> (length arguments) 2) (return-from native-reference-expression nil))
                (decf operand))
          (#x02 (unless (member operand '(#x40 #x6f)) (return-from native-reference-expression nil))
                (incf depth))
          (#x0b (when (minusp (decf depth)) (return-from native-reference-expression nil)))
          ((#x0c #x0d) (unless (< operand depth) (return-from native-reference-expression nil)))
          (#x10 (setq operand (first (native-import-at operand)))
                (when (member operand '("native-eq-inline" "native-eql-inline") :test #'equal)
                  (setq binary-only t))
                (unless (member operand '("native-ordered-compare-inline" "native-aref-i31-index"
                                          "native-primary" "native-cdr-inline-checked" "native-boolean"
                                          "native-eq-inline" "native-eql-inline"
                                          "native-simple-vector-p-inline" "native-integer-p-inline")
                                :test #'equal)
                  (return-from native-reference-expression nil)))
          (#xfb (unless (member operand '(#x1c #x1b)) (return-from native-reference-expression nil)))
          (#xd3 (setq binary-only t))
          ((#x41 #xd1))
          (otherwise (return-from native-reference-expression nil)))
        (push (cons code operand) recipe)))
    (when (and arguments (or (not binary-only) (cdr arguments)) (zerop depth))
      (values (nreverse recipe) (sort arguments #'<)))))

(defun native-reference-leaf (source body)
  ;; Match the complete executable, including its final result protocol.
  ;; Projections and bounded expressions read at most two fixed operands. Neither
  ;; can observe the closure context, restore dynamic state or invoke Lisp.
  (when (and body (<= (length body) 128))
    (let* ((*wasm-current-function* source)
           (arity (native-fixed-arity source)) (fixed (native-direct-worker-body source body))
           (*wasm-function-relocations* nil)
           (ops (and fixed (native-read-ops
                            (native-optimize-typed-body fixed (1+ (native-worker-width arity))))))
           (size (length ops)))
      (when (and (member size '(3 4))
                 (= (native-op-code (aref ops 0)) #x20)
                 (<= 1 (native-op-argument (aref ops 0)) arity)
                 (= (native-op-code (aref ops (1- size))) #x0b))
        (let* ((ret (aref ops (- size 2))) (extra (and (= size 4) (aref ops 1)))
               (helper (and extra (= (native-op-code extra) #x10)
                            (first (native-import-at (native-op-argument extra))))))
          (when (and (member (native-op-code ret) '(#x10 #x12))
                     (equal (first (native-import-at (native-op-argument ret))) "native-return1")
                     (or (null extra) (member helper '("native-primary" "native-cdr-inline-checked") :test #'equal)))
            (return-from native-reference-leaf
              (list (copy-seq source) (list (1- (native-op-argument (aref ops 0)))) helper)))))
      (multiple-value-bind (recipe arguments) (native-reference-expression ops arity)
        (when recipe (list (copy-seq source) arguments recipe))))))

(defun native-reference-policy-p (plan caller)
  ;; A second operand adds conversions to each caller and its public
  ;; adapter. Leave that growth to callers that explicitly favor speed.
  (or (null (cdr (second plan)))
      (let ((policy (hir-function-optimization-policy caller)))
        (> (logand policy 3) (logand 3 (ash policy -2))))))

(defun native-image-reference-targets (candidates)
  ;; Index the creators of each closure once. For one lexical cell every
  ;; alias must originate in its owner or in a function capturing its binding.
  ;; Include *every* creator of those capturing functions in the existing
  ;; executable alias/initialization audit, including non-lexical creators.
  ;; The other functions have no way to get this cell without an escaping
  ;; use inside that slice, which the ordinary audit rejects.
  (let ((sites (make-hash-table :test 'eq)) (leaves (make-hash-table :test 'eq))
        (cells (make-hash-table :test 'eq))
        (creators (make-hash-table :test 'eq)) (capturers (make-hash-table :test 'eq))
        (targets (make-hash-table :test 'eq)) (fuel 524288) (audit-fuel 2097152) (checks 32))
    (dolist (pair candidates)
      (let* ((value (second (hir-instruction-inputs (car pair))))
             (read (hir-value-producer value))
             (input (and (%hir-instruction-p read) (eq (hir-instruction-opcode read) :cell-read)
                         (hir-value-producer (first (hir-instruction-inputs read)))))
             (binding (and (%hir-instruction-p input)
                           (case (hir-instruction-opcode input)
                             (:capture (second (hir-instruction-attributes input)))
                             (:cell-new (first (hir-instruction-attributes input))))))
             (target (and (%hir-binding-p binding) (hir-binding-local binding)
                          (hir-local-function (hir-binding-local binding)))))
        (when (and target (gethash target *wasm-direct-workers*) (zerop (hir-function-debug-level target)))
          (multiple-value-bind (leaf present) (gethash target leaves)
            (unless present
              (setf leaf (native-reference-leaf target (gethash target *wasm-direct-raw-bodies*))
                    (gethash target leaves) leaf))
            (when (and leaf (native-reference-policy-p leaf (cdr pair)) (hir-binding-cell binding))
              (setf (gethash (hir-binding-cell binding) cells) t)
              (push value (gethash binding sites)))))))
    (when (zerop (hash-table-count sites)) (return-from native-image-reference-targets nil))
    (dolist (function (hir-unit-functions *wasm-reference-image-unit*))
      (when (minusp (decf fuel)) (return-from native-image-reference-targets nil))
      (dolist (capture (hir-function-captures function))
        (when (minusp (decf fuel)) (return-from native-image-reference-targets nil))
        (when (and (%hir-binding-p capture) (gethash (hir-binding-cell capture) cells))
          (push function (gethash (hir-binding-cell capture) capturers))))
      (dolist (block (hir-function-blocks function))
        (when (minusp (decf fuel)) (return-from native-image-reference-targets nil))
        (dolist (instruction (hir-block-instructions block))
          (when (minusp (decf fuel)) (return-from native-image-reference-targets nil))
          (when (eq (hir-instruction-opcode instruction) :closure)
            (push function (gethash (first (hir-instruction-attributes instruction)) creators))))))
    (maphash
      (lambda (binding values)
        (when (plusp checks)
          (decf checks)
          (let ((scope (list (hir-value-owner (hir-binding-cell binding))))
                (sources (make-hash-table :test 'eq)) (slice (make-hir-unit-record))
                (target (hir-local-function (hir-binding-local binding))))
            (dolist (reader (gethash (hir-binding-cell binding) capturers))
              (when (minusp (decf fuel (1+ (length scope)))) (return-from native-image-reference-targets targets))
              (pushnew reader scope :test #'eq)
              (dolist (creator (gethash reader creators))
                (when (minusp (decf fuel (1+ (length scope)))) (return-from native-image-reference-targets targets))
                (pushnew creator scope :test #'eq)))
            ;; Price only the union of owners relevant to this binding. Common
            ;; helpers can be captured by several large compiler functions.
            ;; The audit itself charges each actual instruction and operand.
            (let ((work (min 262144 (+ 4096 (loop for f in scope
                                              sum (* 12 (+ (hir-function-value-count f)
                                                           (hir-function-block-count f))))))))
              (when (<= work audit-fuel)
                (decf audit-fuel work)
                (setf (hir-unit-functions slice) scope)
                (hir-local-callee-flow slice *wasm-optimization-barriers* sources nil work)))
            (dolist (value values)
              (let ((origin (first (gethash value sources))))
                (when (and origin (eq target (hir-result-callee origin)))
                  (setf (gethash value targets) target)))))))
      sites)
    targets))

(defun native-plan-reference-calls (candidates)
  (let ((seen (make-hash-table :test 'eq)) (callers nil) (workers nil)
        (image-targets (and *wasm-reference-image-unit* (native-image-reference-targets candidates))))
    (dolist (pair candidates)
      (let* ((site (car pair)) (caller (cdr pair)) (inputs (hir-instruction-inputs site))
             (file (and *wasm-file-reference-targets* (gethash site *wasm-file-reference-targets*)))
             (target (or (native-known-callee (second inputs))
                         (and image-targets (gethash (second inputs) image-targets))
                         (and file (eq (car file) (second inputs)) (cdr file)))))
        (when (and target (gethash target *wasm-direct-workers*)
                   (eql (length (cddr inputs)) (native-fixed-arity target))
                   ;; The image path derives single return, frame omission and
                   ;; absence of dynamic cleanup directly from the complete
                   ;; DEBUG 0 executable matched below, independently of tuple
                   ;; and whole-unit HIR fixed points.
                   (or (and *wasm-reference-image-unit* (zerop (hir-function-debug-level target)))
                       (and *wasm-result-arities* (eql (gethash target *wasm-result-arities*) 1)
                            (or (and (zerop (hir-function-debug-level target)) *wasm-local-call-functions*
                                     (eq (gethash target *wasm-local-call-functions*) :single))
                                (and (= (hir-function-debug-level target) 1) *wasm-scoped-call-functions*
                                     (eql (length (cddr inputs)) (gethash target *wasm-scoped-call-functions*))))))
                   (not (gethash caller *wasm-optimization-barriers*))
                   (not (gethash target *wasm-optimization-barriers*)))
          (multiple-value-bind (plan present) (gethash target seen)
            (unless present
              (setq plan (native-reference-leaf target (gethash target *wasm-direct-raw-bodies*)))
              (when (and plan (= (hir-function-debug-level target) 1))
                (setq plan (append plan (list (copy-seq target)))))
              (when (and plan file (null (cdr (second plan))))
                (setq plan (list (first plan) (second plan) (third plan) (fourth plan)
                                 (gethash target *wasm-direct-workers*))))
              (setf (gethash target seen) plan))
            (when (and plan (or (null file) (fifth plan)) (native-reference-policy-p plan caller))
              (unless (gethash target *wasm-reference-workers*)
                (setf (gethash target *wasm-reference-workers*) plan)
                (dolist (worker (if (fourth plan) (list (first plan) (fourth plan)) (list (first plan))))
                  (setf (gethash worker *wasm-worker-origins*) target
                        (gethash worker *wasm-reference-workers*) plan)
                  (push worker workers)))
              (setf (gethash site *wasm-reference-sites*) plan
                    (gethash caller *wasm-reference-sites*) t)
              (pushnew caller callers :test #'eq))))))
    (when workers
      (setq *native-functions* (append *native-functions* workers)
            *native-function-indices* (native-function-indices *native-functions*)
            *native-call-stack-effects* (concatenate 'simple-vector *native-call-stack-effects*
              (mapcar (lambda (worker) (native-signature-stack-effect (native-result-signature worker))) workers))))
    callers))

(defun native-reference-body (plan source worker)
  (when (and (fourth plan) (eq worker (fourth plan)))
    ;; Both operands have been evaluated before the entry checkpoint.
    ;; One envelope per leaf serves every retained-frame site.
    (return-from native-reference-body
      (with-wasm-bytes
        (wasm-u32 2) (wasm-u32 1) (wasm-type :i32) (wasm-u32 1) (wasm-type :object)
        (let* ((count (length (second plan)))
               (*wasm-call-frame-locals* (list (1+ count) (+ 2 count))))
          (emit-native-call-frame-enter nil :object (fifth plan))
          (dotimes (i count) (wasm-local (1+ i)))
          (emit-native-reference-edge (first plan)) (wasm-gc #x1b)
          (emit-native-call-frame-leave nil))
        (wasm-byte #x0b))))
  (with-wasm-bytes
    (wasm-u32 0)
    (cond ((eq worker (first plan))
           (if (consp (third plan))
               (dolist (op (third plan))
                 (case (car op)
                   (#x20 (wasm-local (position (cdr op) (second plan))) (wasm-gc #x1b))
                   (#x10 (wasm-call (cdr op)))
                   (#x41 (wasm-integer (cdr op)))
                   (#xfb (wasm-gc (cdr op)))
                   ((#x02 #x0c #x0d) (wasm-byte (car op)) (wasm-u32 (cdr op)))
                   (otherwise (wasm-byte (car op)))))
               (progn (wasm-local 0)
                      (when (third plan) (wasm-gc #x1b) (wasm-call (third plan)))))
           (when (third plan)
             ;; The exposed cons layout can also be constructed by other
             ;; Wasm modules. Check its field before reusing Lisp provenance.
             (wasm-call "native-vector-value") (wasm-gc #x1a) (wasm-gc #x17 #x6d)))
          (t
           (dotimes (i (native-fixed-arity source))
             (wasm-local (1+ i)) (wasm-call "native-vector-value")
             (if (member i (second plan))
                 (progn (wasm-gc #x1a) (wasm-gc #x17 #x6d))
                 (wasm-byte #x1a)))
           (emit-native-reference-edge (first plan))
           (wasm-gc #x1b) (wasm-call "native-return1")))
    (wasm-byte #x0b)))

(defun native-typed-local-types (body parameters &optional integer-parameter)
  ;; Mixed scalar/reference locals need exact types during coloring. This
  ;; also supplies the direct worker's exact parameter signature.
  (let ((position 0) (groups nil) (locals nil) (count 0))
    (multiple-value-setq (groups position) (native-read-uleb body position))
    (dotimes (i groups)
      (let ((size nil))
        (multiple-value-setq (size position) (native-read-uleb body position))
        (let ((end (native-local-type-end body position)))
          (push (cons size (if (= end (1+ position)) (list (aref body position))
                               (coerce (subseq body position end) 'list))) locals)
          (incf count size) (setq position end))))
    (let ((types (make-array (+ parameters count) :initial-element '(#x6f))) (index parameters))
      (when integer-parameter (setf (aref types integer-parameter) '(#x7f)))
      (dolist (group (nreverse locals))
        (dotimes (i (car group)) (setf (aref types index) (cdr group)) (incf index)))
      types)))

(defun native-optimize-typed-body (body parameters &optional integer-parameter)
  (let ((types (native-typed-local-types body parameters integer-parameter)))
    (native-optimize-body body (native-read-ops body) parameters (- (length types) parameters) types)))

;; Build an acyclic instruction tree between self calls. A continuation
;; saves the SSA inputs still needed *after* the call, never closure slots.
(defun native-resume-uses (tree)
  (labels ((inputs (args) (remove-if-not #'integerp args)))
    (let ((args (inputs (fourth tree))))
      (case (car tree)
        (:choice (union args (union (native-resume-uses (fifth tree)) (native-resume-uses (sixth tree)))))
        (:self (union args (svref (fifth tree) 3)))
        ((:tail :return) args)
        (t (union args (remove (third tree) (native-resume-uses (fifth tree)))))))))

(defun native-resume-source (body worker named)
  ;; Pair ordinary marker instructions with their HIR observations, including
  ;; explicit clears. Use the fixed worker's own straight-line site filter.
  ;; Only the normal, checked operation entries may be replaced. The planner
  ;; also accounts for each of their checkpoints and the original frame ABI.
  (unless (native-named-worker-protocol-p body worker named)
    (return-from native-resume-source nil))
  (let ((ops (native-read-ops body)) (sites (make-hash-table :test 'eq))
        (site (native-import-position "native-site")) (pending (reverse *wasm-resume-sites*))
        (pairs nil) (effects nil))
    (loop for i below (length ops) for op = (aref ops i) for code = (native-op-code op)
          for target = (native-op-argument op) when (member code '(#x10 #x12 #xd2)) do
      (let ((name (first (native-import-at target))))
        (cond ((/= code #x10) (return-from native-resume-source nil))
              ((eql target site)
               (unless (and pending (eql (cdar pending) (native-location-immediate ops i site)))
                 (return-from native-resume-source nil))
               (push (cons op (pop pending)) pairs))
              ((or (= target worker)
                   (member name '("native-boolean" "native-frame-enter" "native-frame-leave"
                                  "native-vector-value" "native-unbox-int64" "native-integer-flow-box"
                                  "native-return1" "native-return") :test #'equal)))
              ((member name '("native-poll" "native-check-int64" "native-zero-inline"
                              "native-ordered-compare-inline" "native-standard-call1"
                              "native-ieee-binary") :test #'equal)
               (push name effects))
              (t (return-from native-resume-source nil)))))
    (unless pending
      (when pairs
        (native-drop-overwritten-sites ops site)
        (dolist (pair pairs)
          (when (native-op-code (car pair))
            (setf (gethash (cadr pair) sites) (cddr pair)))))
      (values sites effects))))

(defun native-resume-tree (fn body)
  (let* ((plan (gethash fn *wasm-function-plans*))
         (arity (and plan (native-fixed-arity fn)))
         (entry (hir-function-entry fn))
         (policy (hir-function-optimization-policy fn))
         (regions (and plan (if (svref plan 1) :forward (cdr (svref plan 20)))))
         (*wasm-integer-widths* (and plan (svref plan 14)))
         (*wasm-scalar-groups* (and plan (svref plan 7)))
         (maps nil) (effects nil) (seen nil) (active (list entry)) (head nil)
         (budget 128) (blocks (list entry)) (segments nil) (cells nil)
         (header nil) (slots arity) (top -1) (widest 0) (predicates nil)
         (initialized nil) (arguments nil) (looping nil)
         (named (and plan (native-plan-named-call-sites fn plan))))
    (labels
        ((check (x) (unless x (return-from native-resume-tree nil)) x)
         (new () (check (< slots 28)) (prog1 slots (incf slots)))
         (expect (name)
           (check (member name effects :test #'equal))
           (setq effects (remove name effects :test #'equal :count 1)))
         (walk (b is env prior)
           (check (plusp (decf budget)))
           (let* ((i (or (first is) (hir-block-terminator b)))
                  (args (hir-instruction-inputs i)) (op (hir-instruction-opcode i))
                  (out (hir-instruction-output i)) (attr (hir-instruction-attributes i))
                  (mark (gethash i maps)) (where (or mark prior)))
             (labels ((read-it (x)
                        ;; At a loop head the physical slots carry the current
                        ;; cell values, never an old preheader argument.
                        (when header (check (not (member x arguments))))
                        (check (cdr (assoc x env))))
                      (next (&optional v) (walk b (rest is) (if v (acons out v env) env) where))
                      (go-to (target &optional arg)
                        (let ((params (hir-block-parameters target)))
                          (check (and (not (member target blocks))
                                      (member target (svref plan 17))
                                      (= (length params) (if arg 1 0))))
                          (pushnew target active)
                          (push target blocks)
                          (prog1 (walk target (hir-block-instructions target)
                                       (if arg (acons (first params) arg env) env) where)
                            (pop blocks))))
                      (transfer (target value)
                        ;; Audit bypassed joins too. On the same edges as
                        ;; EMIT-NATIVE-STRUCTURED-JUMP, discard only their
                        ;; contribution to the live marker maximum.
                        (let* ((arg (and value (read-it value)))
                               (saved top) (path (go-to target arg)))
                          (if (and value (not (eq regions :forward))
                                   (native-value-slot *wasm-scalar-groups* value)
                                   (native-single-return-target-p target))
                              (progn (setq top saved) (list :return where nil (list arg)))
                              path)))
                      (operation (name operands)
                        (if (member name '(not null))
                            (check (member (first operands) predicates))
                            (check (not (intersection operands predicates))))
                        (let ((v (new)))
                          (when (member name '(not null < > <= >= zerop)) (push v predicates))
                          (list name where v operands (next v)))))
               (when (and (eq b entry)
                          (not (member op '(:argument :check-arguments :cell-new :block-enter :block-environment :jump))))
                 (setq initialized t))
               (when mark (setq top (max mark top)))
               (let ((node
               (case op
                 (:check-arguments
                  (check (and (eq b entry) (eq i (first (hir-block-instructions entry)))))
                  (next))
                 (:argument
                  (check (and (eq b entry) (not initialized)
                              (< -1 (first attr) arity)
                              (not (rassoc (first attr) env))))
                  (push out arguments)
                  (next (first attr)))
                 (:function-reference
                  (check (or (gethash out named) (native-standard-operation out)))
                  (next))
                 ((:block-enter :block-environment)
                  ;; A DEFUN may carry its implicit BLOCK. The ordinary
                  ;; emitter erases only local, uncaptured dynamic tokens.
                  (let ((target (first attr)))
                    (check (and (eq (hir-target-owner target) fn)
                                (not (hir-target-captured-p target))
                                (eq (hir-target-token target)
                                    (if (eq op :block-enter) out (first args)))))
                    (next)))
                 (:block-return
                  (check (and (= (length args) 3) (first attr)))
                  (let* ((producer (hir-value-producer (second args)))
                         (target (and (%hir-instruction-p producer)
                                      (eq (hir-instruction-opcode producer) :block-enter)
                                      (first (hir-instruction-attributes producer)))))
                    (check (and target (eq (hir-target-owner target) fn)
                                (not (hir-target-captured-p target))
                                (eq (hir-target-block target) (first attr))))
                    (transfer (first attr) (third args))))
                 (:constant (if (typep (first attr) '(signed-byte 31))
                                (next (list :literal (first attr))) (next)))
                 (:cell-new
                  (let ((v (read-it (first args))))
                    (check (and (eq b entry) (not initialized) (member (first args) arguments)
                                (integerp v) (< v arity)
                                (not (assoc v cells))
                                (native-value-slot (svref plan 3) out)))
                    (push (cons v out) cells)
                    (next v)))
                 ((:primary :copy :values :cell-read)
                  (check (= (length args) 1))
                  (when (eq op :cell-read) (check (rassoc (first args) cells)))
                  (if (and *wasm-checked-integer-copies*
                           (gethash out *wasm-checked-integer-copies*))
                      (progn (expect "native-check-int64") (operation :checked (list (read-it (first args)))))
                      (next (read-it (first args)))))
                 (:cell-write
                  (check (rassoc (first args) cells))
                  (let ((v (read-it (second args))))
                    (walk b (rest is) (acons (first args) v (acons out v env)) where)))
                 (:call
                  (let* ((actuals (mapcar #'read-it (cddr args)))
                         (kind (gethash i *wasm-inline-simple-calls*))
                         (name (native-standard-operation (second args))))
                    (cond
                      ((and (native-named-call-p args fn)
                            (eq i (car (gethash (second args) named)))
                            (eq :scoped (cdr (gethash (second args) named))))
                       (check (and (= arity (length actuals)) (not (intersection actuals predicates))
                                   (not (member i seen)) (< (length segments) 6)))
                       (push i seen)
                       (let* ((v (new)) (k (vector (1+ (length segments)) where v nil nil)))
                         (push k segments)
                         (setf (svref k 4) (next v)
                               (svref k 3) (remove v (native-resume-uses (svref k 4)))
                               widest (max widest (length (svref k 3))))
                         (check (not (intersection (svref k 3) predicates)))
                         (list :self where v actuals k)))
                      ((and name (eq name (native-scalar-call-name args))
                            (or (and (member name '(+ - *)) (eq kind :standard-call) (= (length actuals) 2)
                                     ;; Typed integer lowering can be checkpoint-free.
                                     ;; Only substitute the checked, charged IEEE entry.
                                     (native-ieee-call-p i)
                                     (not (every #'native-integer-width (cddr args))))
                                (and (member name '(1+ 1-)) (= (length actuals) 1)
                                     (or (eq kind :standard-call)
                                         ;; The same opcode without an executable
                                         ;; proof can be a poll-free SAFETY 0 step.
                                         (let ((proof (gethash i *wasm-proven-integer-arithmetic*)))
                                           (and proof (eq (svref proof 2) name)
                                                (eq (svref proof 3) t)
                                                (eql kind (if (eq name '1+) #x7c #x7d))))))
                                (and (member name '(< > <= >=))
                                     (member kind '(:less-real :greater-real :not-greater-real :not-less-real
                                                    :proven-less-int64 :proven-greater-int64
                                                    :proven-not-greater-int64 :proven-not-less-int64))
                                     (= (length actuals) 2))
                                (and (eq name 'zerop) (member kind '(:zero-number :checked-number-predicate))
                                     (= (length actuals) 1))
                                (and (member name '(not null)) (eq kind :null) (= (length actuals) 1))))
                       (case name
                         ((+ - *) (expect "native-ieee-binary"))
                         ((1+ 1-)
                          (when (eq kind :standard-call) (expect "native-standard-call1"))
                          (when (or (integerp kind) (> (logand policy 3) (logand 3 (ash policy -2))))
                            (expect "native-poll")))
                         (zerop (expect "native-zero-inline"))
                         ((< > <= >=)
                          (when (member kind '(:less-real :greater-real :not-greater-real :not-less-real))
                            (expect "native-ordered-compare-inline"))))
                       (operation name actuals))
                      (t (check nil)))))
                 (:branch
                  (check (and (= (length args) 1) (member (read-it (first args)) predicates)
                              (not (native-branch-polls-p b i regions))))
                  (list :choice where nil (list (read-it (first args)))
                        (go-to (first attr)) (go-to (second attr))))
                 (:jump
                  (let ((target (first attr)))
                    (cond ((and (eq b entry) (not initialized))
                           (check (null args)) (setq header target head (go-to target)))
                          ((eq target header)
                           (check (and (null args) (= arity (length cells))
                                       (native-branch-polls-p b i regions)))
                           (expect "native-poll")
                           (setq looping t)
                           (let ((inputs (loop for index below arity collect (read-it (cdr (assoc index cells))))))
                             (check (not (intersection inputs predicates)))
                             (list :tail where nil inputs)))
                          (t (check (<= (length args) 1)) (transfer target (first args))))))
                 (:return (check (and (= (length args) 1)
                                     (not (member (read-it (first args)) predicates))))
                          (list :return where nil (list (read-it (first args)))))
                 (otherwise (check nil)))))
                 (if (or mark (eq op :check-arguments)) (list :mark mark nil nil node) node))))))
      (check (and arity (<= 1 arity 4) named regions (not (svref plan 4))
                  (not (hir-function-captures fn)) (<= (length (svref plan 17)) budget)))
      (multiple-value-setq (maps effects)
        (native-resume-source body (+ (native-import-count)
          (gethash (gethash fn *wasm-direct-workers*) *native-function-indices*)) named))
      (check maps)
      (let ((tree (walk entry (hir-block-instructions entry) nil nil)))
        (check (and (null effects) segments (eq (first tree) :mark)
                    (= (length active) (length (svref plan 17)))
                    ;; Every marked restart selects its site before a possible
                    ;; observation. Tail latches skip only the entry marker.
                    (or (not looping) (and (eq head (fifth tree))
                                           (or (minusp top) (eq (first head) :mark))))
                    (or (minusp top)
                        (every (lambda (k) (eq (first (svref k 4)) :mark)) segments))
                    (= (length segments) (hash-table-count named))
                    (<= slots 28) (<= widest 8)))
        (list arity slots widest top tree (nreverse segments) looping)))))

(defun native-resume-signature (body)
  ;; Certify all bytes including the local declarations. Normalize the only
  ;; relocatable instruction, a direct call to a runtime import.
  (let ((start 0) (out nil))
    (loop for op across (native-read-ops body t) do
      (let ((row (native-import-at (native-op-argument op))))
        (unless (and (= #x10 (native-op-code op)) row)
          (return-from native-resume-signature nil))
        (push (subseq body start (native-op-start op)) out)
        (push (first row) out)
        (setq start (native-op-end op))))
    (cons (subseq body start) out)))

(defun emit-native-resume-worker (program)
  (destructuring-bind (arity slots width high start cases looping) program
    (let* ((base 5)
           (bank (+ base slots)) (sp bank) (budget (+ bank 1)) (initial (+ bank 2))
           (result (+ bank 3)) (pub (+ bank 4)) (pc (+ bank 5)) (depth (+ bank 6))
           (completed (+ bank 7)) (array (+ bank 8)) (prev (+ bank 9)) (wide (+ bank 10))
           (objects (+ bank 11)) (ret (+ objects slots)) (saved (+ ret 1))
           (n (length cases)) (stride (+ width (if (> n 1) 2 1))) (limit (* stride (if looping 256 64)))
           (scopes nil)
           (live (native-resume-uses start)))
      (dolist (k cases)
        (setq live (union live (native-resume-uses (svref k 4)))))
      (setq *wasm-object-types* t *wasm-exceptions* t)
      (labels
          ((put (i) (wasm-byte #x21) (wasm-u32 i))
           (tee (i) (wasm-byte #x22) (wasm-u32 i))
           (local (i) (wasm-local i))
           (inc-by (i n) (local i) (wasm-integer n) (wasm-byte #x6a) (put i))
           (assign (i n) (wasm-integer n) (put i))
           (open-scope (id &optional (kind #x02))
             (wasm-byte kind) (wasm-byte #x40) (push id scopes))
           (close-scope () (pop scopes) (wasm-byte #x0b))
           (jump (id &optional conditional)
             (wasm-byte (if conditional #x0d #x0c)) (wasm-u32 (position id scopes)))
           (miss () (jump :stop t))
           (read-v (x) (if (integerp x) (local (+ base x)) (wasm-integer (second x))))
           (read-o (x) (if (integerp x) (local (+ objects x)) (wasm-literal (second x))))
           (marker (id)
             (when id
               (local 0) (wasm-integer id) (wasm-call "native-site")))
           (load-index (offset &optional (index sp))
             (local array) (local index)
             (unless (zerop offset) (wasm-integer offset) (wasm-byte #x6a)))
           (load-word (offset &optional (index sp))
             (load-index offset index) (wasm-gc #x0b 4) (wasm-gc #x16 #x6c) (wasm-gc #x1d))
           (store-word (offset x)
             (load-index offset) (read-v x) (wasm-gc #x1c) (wasm-gc #x0e 4))
           (store-object (offset i &optional (index sp))
             (load-index offset index) (local i) (wasm-gc #x1a) (wasm-gc #x17 #x6d)
             (wasm-gc #x0e 4))
           (load-object (offset &optional (index sp))
             (load-index offset index) (wasm-gc #x0b 4) (wasm-gc #x1b))
           (pc-case (index fn)
             (when (> n 1)
               (dolist (k (reverse cases)) (open-scope k))
               (if index (load-word 0 index) (progn (local pc) (wasm-integer 1) (wasm-byte #x6b)))
               (wasm-byte #x0e) (wasm-u32 (1- n))
               (dotimes (i n) (wasm-u32 i)))
             (dolist (k cases)
               (when (> n 1) (close-scope))
               (funcall fn k)))
           (allocate-bank ()
             (local array) (put prev)
             (wasm-literal (1+ limit)) (wasm-null)
             (wasm-call "native-make-vector-inline") (wasm-gc #x1a) (wasm-gc #x16 4)
             (tee array) (wasm-integer limit) (local prev) (wasm-gc #x0e 4)
             (assign sp 0) (assign pub 0))
           (switch-parent ()
             ;; All older chunks have already published their frames.
             (local pub) (wasm-byte #x45) (open-scope :older #x04)
             (local array) (wasm-integer limit) (wasm-gc #x0b 4)
             (wasm-gc #x17 4) (tee prev)
             (wasm-byte #xd1) (jump :older t)
             (local prev) (put array) (assign sp limit) (assign pub limit)
             (close-scope))
           (charge (n)
             (when (plusp n)
               (local budget) (wasm-integer n) (wasm-byte #x49) (miss)
               (inc-by budget (- n))))
           (commit (&optional restart)
             (local initial) (local budget) (wasm-byte #x6b)
             (tee initial) (open-scope :debit #x04)
             (local initial) (wasm-call "native-work-complete")
             ;; Immediate arithmetic and loop latches preserve secondary
             ;; values. A virtual call that already returned cleared them.
             ;; Publication and real returns perform their own clearing.
             (when restart
               (local completed) (open-scope :cleared #x04)
               (wasm-null) (wasm-call "native-return1") (wasm-byte #x1a)
               (close-scope))
             (close-scope))
           (save (k raw)
             (when (> n 1) (store-word 0 (list :literal (1- (svref k 0)))))
             (loop for v in (svref k 3) for offset from (if (> n 1) 1 0)
                   do (if raw (store-word offset v) (store-object offset (+ objects v))))
             (inc-by sp stride))
           (restore (k raw)
             (loop for v in (svref k 3) for offset from (if (> n 1) 1 0)
                   do (if raw (load-word offset) (load-object offset))
                      (put (+ (if raw base objects) v)))
             (local (if raw result ret)) (put (+ (if raw base objects) (svref k 2))))
           (publish (ready)
             (local 0) (wasm-call (if ready "native-frame-enter-ready" "native-frame-enter"))
             (put saved) (put depth)
             (store-object (1- stride) saved pub)
             (inc-by pub stride))
           (flush-frames ()
             (open-scope :flushed)
             (open-scope :flush-loop #x03)
             (local sp) (local pub) (wasm-byte #x46) (jump :flushed t)
             (open-scope :marked)
             (pc-case pub (lambda (k) (marker (svref k 1)) (jump :marked)))
             (close-scope)
             (publish t)
             (jump :flush-loop)
             (close-scope) (close-scope))
           (pop-frame (normal)
             (if normal (local ret) (wasm-null))
             (local depth) (load-object -1 pub)
             (wasm-integer (if normal 1 0)) (wasm-call "native-frame-leave")
             (if normal (put ret) (wasm-byte #x1a))
             (inc-by pub (- stride)) (inc-by depth -1)
             (local pub) (put sp))
           (generate (tree cost last return-label)
             (let* ((name (first tree)) (where (second tree)) (dst (third tree))
                    (args (fourth tree)) (tail (fifth tree)))
               (case name
                 (:choice
                  (read-v (first args))
                  (open-scope :branch #x04)
                  (generate tail cost last return-label)
                  (wasm-byte #x05)
                  (generate (sixth tree) cost last return-label)
                  (close-scope))
                 (:mark (generate tail cost (or where last) return-label))
                 ((:self :tail)
                  (when (eq name :self)
                    (local sp) (wasm-integer limit) (wasm-byte #x4f) (miss))
                  (charge (1+ cost))
                  (when (eq name :self) (save tail t))
                  (dolist (v args) (read-v v))
                  (loop for i downfrom (1- arity) to 0 do (put (+ base i)))
                  (jump :entry))
                 (:return
                  (charge cost)
                  (read-v (first args)) (put result)
                  (local sp) (local pub) (wasm-byte #x47) (jump return-label t)
                  (commit)
                  (marker last)
                  (local result) (wasm-gc #x1c) (wasm-gc #x1b) (put ret)
                  (jump :returned))
                 (otherwise
                  (read-v (first args))
                  (case name
                    (:checked)
                    ((< > <= >=) (read-v (second args))
                     (wasm-byte (ecase name (< #x48) (> #x4a) (<= #x4c) (>= #x4e))))
                    ((zerop not null) (wasm-byte #x45))
                    ((1+ 1- + -)
                     (if (second args) (read-v (second args)) (wasm-integer 1))
                     (wasm-byte (if (member name '(1+ +)) #x6a #x6b))
                     (tee (+ base dst)) (wasm-integer 1073741824) (wasm-byte #x6a)
                     (wasm-integer 0) (wasm-byte #x48) (miss)
                     (local (+ base dst)) (incf cost))
                    (*
                     (wasm-byte #xac) (read-v (second args)) (wasm-byte #xac)
                     (wasm-byte #x7e) (tee wide)
                     (wasm-byte #x42) (wasm-s64 1073741824) (wasm-byte #x7c)
                     (wasm-byte #x42) (wasm-s64 2147483647) (wasm-byte #x56) (miss)
                     (local wide) (wasm-byte #xa7) (incf cost)))
                  (put (+ base dst))
                  (generate tail cost last return-label)))))
           (one (tree)
             ;; The checked residual consumes the first uncommitted segment,
             ;; including the exact checkpoint preceding frame ownership.
             (let* ((name (first tree)) (where (second tree)) (dst (third tree))
                    (args (fourth tree)) (tail (fifth tree)))
               (case name
                 (:choice
                  (read-o (first args)) (wasm-byte #xd1) (wasm-byte #x45)
                  (open-scope :branch #x04)
                  (one tail)
                  (wasm-byte #x05)
                  (one (sixth tree))
                  (close-scope))
                 (:mark (marker where) (one tail))
                 ((:self :tail)
                  (if (eq name :self)
                      (progn
                        (local sp) (wasm-integer limit) (wasm-byte #x46)
                        (open-scope :grow #x04) (allocate-bank) (close-scope)
                        (save tail nil) (publish nil)
                        (when looping (marker (second start))))
                      (wasm-call "native-poll"))
                  (dolist (v args) (read-o v))
                  (loop for i downfrom (1- arity) to 0 do (put (+ objects i)))
                  (assign pc 0)
                  (jump :outer))
                 (:return
                  (read-o (first args)) (put ret)
                  (jump :returned))
                 (otherwise
                  (case name
                    (:checked (read-o (first args)) (wasm-call "native-check-int64"))
                    ((< > <= >=)
                     (dolist (x args) (read-o x))
                     (wasm-integer (position name '(< > <= >=)))
                     (wasm-call "native-ordered-compare-inline"))
                    ((not null) (read-o (first args)) (wasm-byte #xd1) (wasm-call "native-boolean"))
                    (zerop (read-o (first args)) (wasm-call "native-vector-value") (wasm-call "native-zero-inline"))
                    ((1+ 1-)
                     (wasm-integer (native-canonical-builtin-code name))
                     (read-o (first args)) (wasm-call "native-standard-call1"))
                    ((+ - *)
                     (wasm-integer (native-canonical-builtin-code name))
                     (dolist (x args) (read-o x))
                     (wasm-call "native-ieee-binary")))
                  (put (+ objects dst))
                  (one tail)))))
           (grant (exit)
             (wasm-byte #x42) (wasm-s32 0) (wasm-integer 1) (wasm-null)
             (wasm-literal 2048) (wasm-literal 1)
             (local 0) (wasm-integer high)
             (wasm-integer 0) (wasm-integer 1)
             (wasm-call "native-packed-loop-limit")
             (tee initial) (tee budget) (wasm-byte #x45) (jump exit t)
             (wasm-byte #x1a) (wasm-byte #x1a))
           (unbox (i exit)
             (local i) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (jump exit t)
             (local i) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)))
        (with-wasm-bytes
          (wasm-u32 4)
          (wasm-u32 (+ slots 8)) (wasm-type :i32)
          (wasm-u32 2) (wasm-byte #x63) (wasm-byte 4)
          (wasm-u32 1) (wasm-type :i64)
          (wasm-u32 (+ 2 slots)) (wasm-type :object)
          ;; The fixed entry can be called without its checked packet wrapper.
          ;; Admit every actual before retaining or casting it in either path.
          (dotimes (i arity)
            (local (1+ i)) (wasm-call "native-vector-value") (put (+ objects i)))
          (when looping (marker (second start)))
          (allocate-bank)
          (open-scope :caught)
          (dolist (byte '(#x1f #x40 1 0 0 0)) (wasm-byte byte))
          (push :protected scopes)
          (open-scope :outer #x03)
          (open-scope :returned)
          (open-scope :generic)
          (local pc) (jump :generic t)
          (dotimes (i arity) (unbox (+ objects i) :generic) (put (+ base i)))
          (local 0) (wasm-gc #x1a) (wasm-gc #x14 1) (wasm-byte #x45) (jump :generic t)
          (local 0) (wasm-gc #x1a) (wasm-gc #x16 1) (wasm-gc 2 1 0)
          (wasm-integer 63) (wasm-byte #x71) (wasm-integer 8) (wasm-byte #x47) (jump :generic t)
          (grant :generic)
          (assign completed 0)
          (open-scope :stop)
          (open-scope :entry #x03)
          (assign pc 0)
          (open-scope :first-return)
          (generate (if looping (fifth start) start) 0 nil :first-return)
          (close-scope)
          (assign completed 1)
          (open-scope :next #x03)
          (inc-by sp (- stride))
          (pc-case sp (lambda (k)
                        (assign pc (svref k 0))
                        (restore k t)
                        (generate (svref k 4) 0 (svref k 1) :next)))
          (close-scope)
          (close-scope)
          (close-scope)
          (commit t)
          ;; No ordinary state is visible until every pending activation
          ;; and the current operation have been published on this thread.
          (dolist (i live)
            (local (+ base i)) (wasm-gc #x1c) (wasm-gc #x1b) (put (+ objects i)))
          (flush-frames)
          (close-scope)
          (local pc) (wasm-byte #x45)
          (open-scope :ordinary-head #x04)
          (one (if looping (fifth start) start))
          (close-scope)
          (pc-case nil (lambda (k) (one (svref k 4))))
          (close-scope)
          (switch-parent)
          (local pub) (wasm-byte #x45)
          (open-scope :finish #x04)
          (local ret) (wasm-call "native-return1") (wasm-byte #x0f)
          (close-scope)
          (pop-frame t)
          (open-scope :restored)
          (pc-case sp (lambda (k)
                        (assign pc (svref k 0))
                        (restore k nil)
                        (jump :restored)))
          (close-scope)
          ;; Only published slots can retain boxed arguments or displaced
          ;; wrappers. Clear them once before a shallower call reuses them.
          (loop for offset from (if (> n 1) 1 0) below stride do
            (load-index offset) (wasm-null) (wasm-gc #x1a) (wasm-gc #x17 #x6d)
            (wasm-gc #x0e 4))
          (jump :outer)
          (close-scope)
          (wasm-byte #x00)
          (close-scope) (close-scope)
          (open-scope :cleanup #x03)
          (switch-parent)
          (local pub) (open-scope :more #x04)
          (pop-frame nil)
          (jump :cleanup) (close-scope)
          (close-scope)
          (wasm-byte #x08) (wasm-u32 0)
          (wasm-byte #x0b))))))

(defun native-resume-worker (body source)
  ;; Named source compilation authenticates one root and its self edges.
  ;; The packet and the fixed ABI remain unchanged. Reject unprofitable
  ;; trials before committing any import counts or module requirements.
  (when (and *wasm-named-single-result* (eq source (car *wasm-named-recursion*))
             (not (or *wasm-debug* *compiler-bootstrapping* *wasm-fixed-call-emitter*
                      *wasm-closed-worker-functions*))
             (<= (length body) 1024))
    (let* ((policy (hir-function-optimization-policy source))
           (speed (logand policy 3)) (space (logand 3 (ash policy -2)))
           (growth (if (> speed space) 4096 2304))
           (plan (and (plusp speed) (< space 3) (< (ash policy -4) 3)
                      (native-resume-tree source body))))
      (when (and plan (or (> speed space) (seventh plan) (cdr (sixth plan))))
        (let* ((counts (make-hash-table :test 'equal))
               (candidate (let ((*wasm-import-counts* counts) (*wasm-last-local* nil)
                                (*wasm-object-types* nil) (*wasm-exceptions* nil))
                            (emit-native-resume-worker plan)))
               (cost (+ 96 (- (length candidate) (length body)))))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (unless (gethash k *wasm-import-counts*) (incf cost 22))) counts)
          (when (<= cost growth)
            (let ((signature (native-resume-signature candidate)))
              (when signature
                (maphash (lambda (k v) (incf (gethash k *wasm-import-counts* 0) v)) counts)
                (setq *wasm-object-types* t *wasm-exceptions* t
                      *wasm-resume-worker* (cons candidate signature))
                candidate))))))))

(defun native-loop-identity-body (body source)
  ;; Only an ordinary fixed worker has this unambiguous parameter layout.
  ;; Kernel adapters have their own representation rules. Keep the public
  ;; signature and all existing checks at calls, returns and storage reads.
  (let* ((policy (hir-function-optimization-policy source))
         (speed (logand policy 3)) (space (logand 3 (ash policy -2)))
         (plan (gethash source *wasm-function-plans*)))
    (unless (and plan (svref plan 20) (<= (length body) 4096)
                 (plusp speed) (< space 3) (< (ash policy -4) 3)
                 (not (or *compiler-bootstrapping* *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)))
      (return-from native-loop-identity-body body))
    (let* ((test (native-import-position "native-eq-test"))
           (boxed (native-import-position "native-eq-inline"))
           (ops (native-read-ops body)) (header (native-op-start (aref ops 0)))
           (arity (native-fixed-arity source)) (parameters (1+ (native-worker-width arity)))
           (types (native-typed-local-types body parameters)) (total (length types)))
      (unless (and (<= total 160)
                   (loop for op across ops thereis
                     (and (eql (native-op-code op) #x10)
                          (or (eql (native-op-argument op) test) (eql (native-op-argument op) boxed))))
                   (not (native-op-flow ops)))
        (return-from native-loop-identity-body body))
      ;; Work on private records. Before coloring, even the same temporary
      ;; can carry unrelated values. Forward exact copies and discard dead
      ;; tees before looking at producers. No exceptional edges are admitted.
      (let ((*compilation-statistics* nil)) (native-forward-locals ops total parameters types))
      (native-op-liveness ops total nil)
      (setq ops (remove-if (lambda (op)
                            (and (eql (native-op-code op) #x22)
                                 (not (logbitp (native-op-argument op) (native-op-live-out op))))) ops))
      ;; Remove only a dead copy with its own adjacent, pure producer. A
      ;; converted GET left feeding a dead SET would survive as a dead cast.
      (loop for i from 1 below (length ops)
            for get = (aref ops (1- i)) for set = (aref ops i)
            when (and (eql (native-op-code get) #x20) (eql (native-op-code set) #x21)
                      (not (logbitp (native-op-argument set) (native-op-live-out set))))
            do (setf (native-op-code get) nil (native-op-code set) nil))
      (setq ops (remove-if-not (lambda (op) (native-op-code op)) ops))
      (let* ((size (length ops)) (ends (native-control-matches ops)) (limit 0)
             (writers (make-array total :initial-element nil))
             (mapping (make-array total :initial-element nil))
             (sites (make-array size :initial-element nil))
             (checked (mapcar #'native-import-position
                              '("native-vector-value" "native-literal" "native-capture" "native-boolean")))
             (wanted 0) (fuel 4096) (count 0) (cost 0))
        (labels ((read-local (i)
                   (when (and (>= i 0) (eql (native-op-code (aref ops i)) #x20))
                     (native-op-argument (aref ops i))))
                 (origins (local)
                   ;; Include every writer, including later iterations. The
                   ;; initial value of each nonparameter externref is NIL.
                   (let ((work (list local)) (seen 0))
                     (loop while work for k = (pop work) do
                       (unless (and k (or (<= 1 k arity) (>= k parameters))
                                    (equal (aref types k) '(#x6f)))
                         (return-from origins nil))
                       (unless (logbitp k seen)
                         (setq seen (logior seen (ash 1 k)))
                         ;; Charge before enqueueing, even on a failed path.
                         (dolist (other (aref writers k))
                           (when (minusp (decf fuel)) (return-from native-loop-identity-body body))
                           (push other work))))
                     seen))
                 (typed-use (next)
                   (or (member (native-op-code next) '(#x1a #xd1))
                       (and (= (native-op-code next) #x21) (aref mapping (native-op-argument next)))))
                 (checked-store (i)
                   ;; All other admitted inputs are typed local copies or NIL.
                   (eql (native-op-code (aref ops (1- i))) #x10))
                 (emit-checked (k)
                   (wasm-local k) (wasm-call "native-vector-value") (wasm-gc #x1a) (wasm-gc #x17 #x6d))
                 (emit-operand (k)
                   ;; A changing operand still needs its own check here.
                   (if (aref mapping k) (wasm-local (aref mapping k)) (emit-checked k))))
          (loop for i from 0 for op across ops for code = (native-op-code op)
                when (member code '(#x21 #x22)) do
            (let ((prior (and (plusp i) (aref ops (1- i)))))
              ;; Fixed parameters are read-only here. Decline a write even
              ;; from a valid producer before retaining original ABI reads.
              (when (< (native-op-argument op) parameters) (return-from native-loop-identity-body body))
              (unless (and (= code #x21) prior
                           (or (= (native-op-code prior) #xd0)
                               (and (= (native-op-code prior) #x10)
                                    (member (native-op-argument prior) checked))))
                ;; NIL marks an unsupported source, including a live TEE.
                (push (and (= code #x21) (read-local (1- i))) (aref writers (native-op-argument op))))))
          (loop for i from 0 for op across ops for code = (native-op-code op)
                for arg = (native-op-argument op) do
            (cond ((= code #x03) (setq limit (max limit (aref ends i))))
                  ((and (< i limit) (= code #x10) (or (eql arg test) (eql arg boxed))
                        (read-local (- i 2)) (read-local (1- i)))
                   (let ((left (origins (read-local (- i 2)))) (right (origins (read-local (1- i)))))
                     (when (or left right)
                       (unless (and left right) (incf cost 8))
                       (setf (aref sites (- i 2)) t)
                       (setq wanted (logior wanted (or left 0) (or right 0))))))))
          (when (zerop wanted) (return-from native-loop-identity-body body))
          (dotimes (k total)
            (when (logbitp k wanted)
              (when (< k parameters) (incf cost 12))
              (setf (aref mapping k) (+ total count)) (incf count)))
          ;; Charge entry checks, conversions back to the public ABI, mixed
          ;; comparisons and casts after checked writes. The ordinary local
          ;; optimizer can remove further copies after the rewrite.
          (loop for i from 0 below size for op = (aref ops i)
                for code = (native-op-code op) for arg = (native-op-argument op) do
            (cond ((aref sites i) (incf i 2))
                  ((and (= code #x20) (aref mapping arg) (>= arg parameters)
                        (not (typed-use (aref ops (1+ i))))) (incf cost 2))
                  ((and (= code #x21) (aref mapping arg) (checked-store i)) (incf cost 5))))
          (when (> cost (if (> speed space) 192 80)) (return-from native-loop-identity-body body))
          (multiple-value-bind (groups start) (native-read-uleb body 0)
            (with-wasm-bytes
              (wasm-u32 (1+ groups)) (wasm-append-range body start header)
              (wasm-u32 count) (wasm-type :eqref)
              (loop for k from 1 to arity when (aref mapping k) do
                (emit-checked k)
                (wasm-byte #x21) (wasm-u32 (aref mapping k)))
              ;; Re-encode all local operands, including forwarded reads.
              (loop for i from 0 below size for op = (aref ops i)
                    for code = (native-op-code op) for arg = (native-op-argument op) do
                (cond
                  ((aref sites i)
                   (emit-operand arg) (emit-operand (read-local (1+ i))) (wasm-byte #xd3)
                   (incf i 2)
                   (when (eql (native-op-argument (aref ops i)) boxed) (wasm-call "native-boolean")))
                  ((and (= code #x20) (aref mapping arg))
                   (cond ((typed-use (aref ops (1+ i))) (wasm-local (aref mapping arg)))
                         ((< arg parameters) (wasm-local arg))
                         (t (wasm-local (aref mapping arg)) (wasm-gc #x1b))))
                  ((and (= code #xd0) (typed-use (aref ops (1+ i))))
                   (wasm-byte #xd0) (wasm-type :eqref))
                  ((member code '(#x20 #x21 #x22))
                   (when (and (aref mapping arg) (checked-store i))
                     (wasm-gc #x1a) (wasm-gc #x17 #x6d))
                   (wasm-byte code) (wasm-u32 (or (aref mapping arg) arg)))
                  (t (wasm-append-range body (native-op-start op) (native-op-end op))))))))))))

(defun native-packet-imports-p (arity)
  (if (<= arity 4)
      (assoc "native-unpack4" *native-imports* :test #'equal)
      (and (assoc "native-check-arguments" *native-imports* :test #'equal)
           (assoc "native-argument" *native-imports* :test #'equal))))

(defun native-direct-wrapper (function worker)
  (when (and *wasm-shared-entries*
             (not (and *wasm-reference-workers* (gethash function *wasm-reference-workers*)))
             (not (and *wasm-reference-sites* (gethash function *wasm-reference-sites*)))
             )
    (return-from native-direct-wrapper
      (with-wasm-bytes
        (wasm-u32 0) (wasm-local 0) (wasm-local 1)
        (let ((start (length *wasm-bytes*)))
          (wasm-call "native-shared-entry") (setf (aref *wasm-bytes* start) #x12))
        (wasm-byte #x0b))))
  (let ((arity (native-fixed-arity function)))
    (with-wasm-bytes
      (wasm-u32 0)
      (when (or (and *wasm-reference-workers* (gethash function *wasm-reference-workers*))
                (and *wasm-reference-sites* (gethash function *wasm-reference-sites*)))
        (wasm-local 1) (wasm-call "native-ingress-arguments") (wasm-byte #x21) (wasm-u32 1))
      (if (<= arity 4)
          (progn
            (wasm-local 0) (wasm-local 1) (wasm-integer arity) (wasm-call "native-unpack4"))
          (progn
            (wasm-local 1) (wasm-integer arity) (wasm-integer arity) (wasm-call "native-check-arguments")
            (wasm-local 0)
            (dotimes (i (native-worker-width arity))
              (if (< i arity) (progn (wasm-local 1) (wasm-integer i) (wasm-call "native-argument")) (wasm-null)))))
      ;; The adapter must itself be a tail call. Otherwise a recursive worker
      ;; accumulates an adapter frame even when its own call is RETURN_CALL.
      (wasm-byte #x12)
      (push (list (length *wasm-bytes*) worker) (gethash function *wasm-function-relocations*))
      (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
      (wasm-byte #x0b))))

(defun native-boxed-result-worker (function)
  "Preserve the ordinary direct ABI around one native multi-result body."
  (let ((worker (gethash function *wasm-direct-workers*))
        (count (gethash function *wasm-multiple-result-functions*)))
    (with-wasm-bytes
      (wasm-u32 0)
      (dotimes (i (1+ (native-worker-width (native-fixed-arity function)))) (wasm-local i))
      (wasm-byte #x10)
      (wasm-u32 (+ (native-import-count) (gethash worker *native-function-indices*)))
      (case count
        (2 (wasm-call "native-return2"))
        (3 (wasm-call "native-return3"))
        (otherwise (wasm-null) (dotimes (i count) (wasm-call "native-cons"))
                   (wasm-call "native-return")))
      (wasm-byte #x0b))))

(defun native-direct-fallback (function)
  ;; Some stack/local rewrites can obscure the parameter prologue. The direct
  ;; entry is still valid, but uses the ordinary implementation for that body.
  (with-wasm-bytes
    (wasm-u32 0) (wasm-local 0)
    (dotimes (i (native-fixed-arity function)) (wasm-local (1+ i)))
    (wasm-null)
    (dotimes (i (native-fixed-arity function)) (wasm-call "native-cons"))
    (wasm-byte #x12)
    (wasm-u32 (+ (native-import-count) (gethash function *native-function-indices*)))
    (wasm-byte #x0b)))

(defun native-direct-relocations (body functions)
  (declare (type vector body) (type simple-vector functions))
  ;; Parameter rewriting changes byte offsets. Rebuild references against the
  ;; original function numbering before sharing/pruning relocates the module.
  (let ((result nil) (imports (native-import-count)))
    (loop for op across (native-read-ops body t)
          when (and (member (native-op-code op) '(#x10 #x12 #xd2))
                    (>= (native-op-argument op) imports))
          do (push (list (1+ (native-op-start op)) (aref functions (- (native-op-argument op) imports))) result))
    result))

(defun native-coalesce-bodies (bodies signatures)
  (declare (type list bodies) (inline code-char))
  ;; Equal bodies may still have different literal values and captures: both
  ;; live in the function object passed through the boxed entry convention.
  ;; Narrow and wide workers can have identical instructions but their
  ;; parameter types differ. Share only within the same Wasm signature.
  (let ((seen (make-hash-table :test 'equal)) (indices (make-hash-table :test 'eq))
        (unique nil) (count 0) (changed nil))
    (declare (type hash-table seen indices) (type list unique) (type (unsigned-byte 32) count))
    (loop for function in *native-functions* for body in bodies for signature in signatures do
      (let ((key (cons signature
                       (or (gethash body *wasm-body-keys*)
                           (setf (gethash body *wasm-body-keys*)
                                 (map 'string #'code-char body))))))
       (multiple-value-bind (index found) (gethash key seen)
        (when found (compiler-statistic :optimization/shared-body))
        (unless found
          (setq index count) (incf count) (push body unique)
          (setf (gethash key seen) index))
        (unless (= index (gethash function *native-function-indices*)) (setq changed t))
        (setf (gethash function indices) index))))
    (values (nreverse unique) indices changed)))

(defun native-relocate-body (function body original-indices)
  (declare (type simple-vector function) (type vector body) (type hash-table original-indices))
  (let ((relocations (gethash function *wasm-function-relocations*)) (cursor 0))
    (declare (type list relocations) (type (unsigned-byte 32) cursor))
    (unless (some (lambda (entry)
              (/= (gethash (second entry) original-indices)
                  (gethash (second entry) *native-function-indices*))) relocations)
      (return-from native-relocate-body body))
    (with-wasm-bytes
      (dolist (entry (reverse relocations))
        (wasm-append-range body cursor (first entry))
        (setq cursor (first entry))
        ;; Skip the original unsigned LEB; its replacement may be shorter.
        (loop for byte = (aref body cursor) do (incf cursor) until (< byte 128))
        (wasm-u32 (+ (native-import-count) (gethash (second entry) *native-function-indices*))))
      (wasm-append body cursor))))

(defun emit-native-bodies (entries)
  (let* ((*wasm-direct-raw-bodies* (make-hash-table :test 'eq))
         ;; A single adapter costs more as an import. Sharing becomes useful
         ;; in groups, while debug entries retain their individual listings.
         (*wasm-shared-entries* (and (not *wasm-debug*) (> (hash-table-count *wasm-direct-workers*) 1)))
         (full (make-hash-table :test 'eq)) (workers (make-hash-table :test 'eq))
         ;; Initial indices follow this list, including multiple-result adapters.
         ;; Share their inverse while rewriting bodies, before any renumbering.
         (relocation-functions (and (or (plusp (hash-table-count *wasm-worker-origins*))
                                        (plusp (hash-table-count *wasm-scalar-origins*)))
                                   (coerce *native-functions* 'simple-vector)))
         (original
           (progn
             (dolist (function *native-functions*)
               (unless (or (gethash function *wasm-worker-origins*) (gethash function *wasm-scalar-origins*))
                 (setf (gethash function full)
                       (emit-native-function function (or (gethash function *wasm-direct-workers*)
                                                          (gethash function *wasm-scalar-entries*))))))
             (when *wasm-reference-candidates*
               (let* ((callers (native-plan-reference-calls (cdr *wasm-reference-candidates*)))
                      (*wasm-reference-candidates* nil))
                 (when callers
                   (setq relocation-functions (coerce *native-functions* 'simple-vector))
                   (dolist (caller callers)
                     (remhash caller *wasm-function-plans*)
                     (setf (gethash caller full)
                           (emit-native-function caller (or (gethash caller *wasm-direct-workers*)
                                                          (gethash caller *wasm-scalar-entries*))))))))
             (dolist (function *native-functions*)
               (let ((source (and *wasm-worker-origins* (gethash function *wasm-worker-origins*))))
                 (when source
                   (let* ((*wasm-current-function* function)
                          (reference (and *wasm-reference-workers* (gethash source *wasm-reference-workers*)))
                          (private-reference (and reference (or (eq function (first reference))
                                                                (eq function (fourth reference)))))
                          (adapter (eq function (gethash source *wasm-boxed-result-workers*)))
                          (body (cond (reference (native-reference-body reference source function))
                                      (adapter (native-boxed-result-worker source))
                                      (t (native-direct-worker-body source
                                           (gethash source *wasm-direct-raw-bodies*))))))
                     (when (and (null body) *wasm-reference-sites* (gethash source *wasm-reference-sites*))
                       (throw 'native-multiple-result-fallback :retry-reference))
                     (when (and (null body) (gethash source *wasm-multiple-result-functions*))
                       ;; Unsupported checked-entry shapes retain the ordinary
                       ;; ABI for this emission, including already emitted callers.
                       (throw 'native-multiple-result-fallback :retry))
                     (when (and (null body) *wasm-named-recursion* *wasm-scoped-call-functions*
                                (eq source (car *wasm-named-recursion*))
                                (gethash source *wasm-scoped-call-functions*))
                       ;; Retrying through a generic worker would invalidate
                       ;; the scoped body proof, even with the same arity.
                       (throw 'native-multiple-result-fallback :retry-named-recursion))
                     (unless body
                       ;; A failed rewrite retains the checked generic entry.
                       ;; Its argument error can invoke Lisp handlers, so it
                       ;; cannot retain speculative worker-only cache roots.
                       (let ((plan (gethash source *wasm-function-plans*)))
                         (when (svref plan 12)
                           (decf (svref plan 10) (length (svref plan 12)))
                           (clrhash (svref plan 11)) (setf (svref plan 12) nil)
                           (setf (gethash source full) (emit-native-function source nil)))))
                     ;; The selected raw body determines local targets. Typed
                     ;; emission carries their offsets into its output buffer.
                     (let* ((ordinary (and body (not (or reference adapter))))
                            (resumed (and ordinary (native-resume-worker body source)))
                            (raw (cond ((null body) (native-direct-fallback source))
                                       (resumed resumed)
                                       (ordinary (native-loop-identity-body body source))
                                       (t body))))
                       (setf (gethash function *wasm-function-relocations*)
                             (native-direct-relocations raw relocation-functions)
                             (gethash function workers)
                             (if (and ordinary (not resumed))
                                 (native-optimize-typed-body raw
                                   (1+ (native-worker-width (native-fixed-arity source))))
                                 raw)))
                     (when (and body (not adapter) (not private-reference))
                       (setf (gethash source *wasm-function-relocations*) nil
                             (gethash source full) (native-direct-wrapper source
                               (or (gethash source *wasm-boxed-result-workers*) function))))))))
             (maphash
               (lambda (source worker)
                 (let* ((*wasm-current-function* worker)
                        (raw (native-scalar-worker-body (gethash source *wasm-direct-raw-bodies*))))
                   (setf (gethash worker *wasm-function-relocations*)
                         (native-direct-relocations raw relocation-functions)
                         (gethash worker workers)
                         (native-optimize-typed-body raw (+ 2 +native-scalar-width+) 1)
                         (gethash source *wasm-function-relocations*) nil
                         (gethash source full) (native-scalar-wrapper source worker))))
               *wasm-scalar-entries*)
             (mapcar (lambda (function)
                       (or (gethash function workers)
                           (let ((packet (gethash function full)))
                             ;; A successful public wrapper replaced its pending mode.
                             ;; A surviving packet still owns the latest raw relocations.
                             (if (symbolp packet)
                                 (let ((*wasm-current-function* function))
                                   (native-optimize-packet-body
                                     (gethash function *wasm-direct-raw-bodies*) packet))
                                 packet))))
                     *native-functions*)))
        (signatures (mapcar #'native-result-signature *native-functions*))
        (original-indices *native-function-indices*)
        (*wasm-body-keys* (make-hash-table :test 'eq)))
    (loop
      (let ((bodies (mapcar (lambda (function body)
                             (native-relocate-body function body original-indices)) *native-functions* original)))
        (multiple-value-bind (unique indices changed) (native-coalesce-bodies bodies signatures)
          (setq *native-function-indices* indices)
          ;; Patch REF.FUNC operands when their targets merge. Literal layouts
          ;; stay unchanged; HIR and full bodies need to be emitted only once.
          (unless changed
            ;; A single-entry module keeps its factory at index zero. Shared
            ;; bodies still use each closure's own literals and captures.
            (return (if entries (native-order-bodies entries original original-indices unique) unique))))))))

(defun native-order-bodies (entries original original-indices unique)
  ;; Compact frequently referenced function indices after body sharing reaches
  ;; a fixed point. Relocate from the original bodies, whose offsets are known.
  (when (<= (+ (native-import-count) (length unique)) 128)
    (return-from native-order-bodies unique))
  (let* ((size (length unique)) (representatives (make-array size :initial-element nil))
         (counts (make-array size :initial-element 0))
         (order (loop for i below size collect i)) (mapping (make-array size)))
    (loop for function in *native-functions* for body in original do
      (let ((index (gethash function *native-function-indices*)))
        (unless (aref representatives index)
          (setf (aref representatives index) (cons function body)))))
    (loop for entry across representatives do
      (dolist (relocation (gethash (car entry) *wasm-function-relocations*))
        (incf (aref counts (gethash (second relocation) *native-function-indices*)))))
    (dolist (entry entries) (incf (aref counts (gethash entry *native-function-indices*))))
    (setq order (stable-sort order #'> :key (lambda (i) (aref counts i))))
    (loop for old in order for new from 0 do (setf (aref mapping old) new))
    (dolist (function *native-functions*)
      (setf (gethash function *native-function-indices*)
        (aref mapping (gethash function *native-function-indices*))))
    (mapcar (lambda (index)
              (let ((entry (aref representatives index)))
                (native-relocate-body (car entry) (cdr entry) original-indices))) order)))

(defun native-literal-unary-box-p (body lookup box call)
  ;; Between lookup and application, read an already computed i64 local and
  ;; materialize exactly the canonical status-1 representation.
  (let ((start (native-op-end lookup))
        (end (- (native-op-start box) 4)))
    (and (= (native-op-end box) (native-op-start call))
         (<= (+ start 2) end)
         (= (aref body start) #x20)
         (= (nth-value 1 (native-read-uleb body (1+ start))) end)
         (= (aref body end) #x41)
         (= (aref body (+ end 1)) 1)
         (= (aref body (+ end 2)) #xd0)
         (= (aref body (+ end 3)) #x6f))))

(defun native-pure-operands-p (body start end count)
  ;; The complete gap must push exactly COUNT values without observing
  ;; the earlier operand, signaling or changing state. EQREF locals and
  ;; immediate i31 constants can be externalized without a callback.
  (loop repeat count do
    (unless (< start end) (return-from native-pure-operands-p nil))
    (case (aref body start)
      (#x20 (setq start (nth-value 1 (native-read-uleb body (1+ start))))
            (when (and (<= (+ start 2) end) (= (aref body start) #xfb)
                       (= (aref body (1+ start)) #x1b))
              (incf start 2)))
      (#xd0 (unless (and (<= (+ start 2) end) (= (aref body (1+ start)) #x6f))
              (return-from native-pure-operands-p nil))
            (incf start 2))
      (#x41 (setq start (nth-value 1 (native-read-sleb body (1+ start))))
            (unless (and (<= (+ start 4) end)
                         (= (aref body start) #xfb) (= (aref body (1+ start)) #x1c)
                         (= (aref body (+ start 2)) #xfb) (= (aref body (+ start 3)) #x1b))
              (return-from native-pure-operands-p nil))
            (incf start 4))
      (otherwise (return-from native-pure-operands-p nil))))
  (= start end))

(defun native-fuse-runtime-calls (bodies decoded live functions used entries &optional (mode :all))
  ;; Work on emitted instructions after local optimization and liveness.
  ;; Host kernel linking translates the unfused application ABI itself.
  (let* ((imports (svref *native-import-layout* 0)) (size (length imports))
         (literal (unless (eq mode :capture) (native-import-position "native-literal")))
         (reference (native-import-position "native-function-reference"))
         (fused (and (member mode '(:all :previous :literal :literal-pair))
                     (native-import-position "native-literal-function")))
         (call1 (native-import-position "native-call1"))
         (box (native-import-position "native-integer-flow-box"))
         (application-abi (not (or *wasm-closed-worker-functions* *wasm-fixed-call-emitter*)))
         (unary (and application-abi (member mode '(:all :previous :literal)) call1 box (aref used call1) (aref used box)
                     (native-import-position "native-literal-call1-int64")))
         (capture (and application-abi (member mode '(:all :previous :capture)) (native-import-position "native-capture")))
         (read-cell (native-import-position "native-cell-read"))
         (capture-cell (and capture read-cell (aref used capture) (aref used read-cell)
                            (native-import-position "native-capture-cell")))
         (symbols (and application-abi literal (aref used literal)))
         (read (and symbols (member mode '(:all :symbols :variables :read)) (native-import-position "native-global-read")))
         (write (and symbols (member mode '(:all :symbols :variables :write)) (native-import-position "native-global-write")))
         (standard (and symbols (member mode '(:all :symbols :standard)) (native-import-position "native-standard-function-reference")))
         (symbol-read (and read (aref used read) (native-import-position "native-literal-symbol-read")))
         (symbol-write (and write (aref used write) (native-import-position "native-literal-symbol-write")))
         (standard-lookup (and standard (aref used standard) (native-import-position "native-literal-standard-function")))
         (actual (make-array size :initial-element 0))
         (replacements (make-hash-table :test 'eq)) (removed (make-hash-table :test 'eq))
         (pairs 0) (unaries 0) (captures 0) (reads 0) (writes 0) (standards 0) (named nil))
    ;; Relocated function offsets are assigned below LENGTH(FUNCTIONS) by the
    ;; module planner. Guard their sum with imports before unchecked u32 pricing.
    (when (> (+ size (length functions)) #x100000000)
      (return-from native-fuse-runtime-calls nil))
    (unless (or capture-cell symbol-read symbol-write standard-lookup
                (and fused (or (and literal reference (aref used literal) (aref used reference))
                               (and application-abi (aref used fused)))))
      (return-from native-fuse-runtime-calls nil))
    (flet ((calls (op target)
             (and op (eql (native-op-code op) #x10) (eql (native-op-argument op) target))))
      (loop for body in bodies for ops across decoded for i from 0 when (aref live i) do
        (loop for op across ops for position from 0 for index = (native-op-argument op) do
          (when (< index size) (incf (aref actual index)))
          (when (and capture-cell (calls op capture) (< (1+ position) (length ops)))
            (let ((read (aref ops (1+ position))))
              ;; Keep CALL or RETURN_CALL on the consumer. Even an intervening
              ;; local store or state check prevents the match.
              (when (and (eql (native-op-argument read) read-cell)
                         (member (native-op-code read) '(#x10 #x12))
                         (= (native-op-end op) (native-op-start read)))
                (setf (gethash op removed) 0 (gethash read replacements) capture-cell)
                (incf captures))))
          (when (or (calls op literal) (and application-abi (calls op fused)))
            (let* ((next (1+ position))
                   (reference-op (and (eql index literal) (< next (length ops)) (aref ops next)))
                   (consumer (and reference-op (member (native-op-code reference-op) '(#x10 #x12))
                                  (native-op-argument reference-op)))
                   (pair (and fused (calls reference-op reference)
                              (= (native-op-end op) (native-op-start reference-op))))
                   (lookup (if pair reference-op op))
                   (box-position (if pair (1+ next) next))
                   (call-position (1+ box-position)))
              ;; Record exact primary calls during the lookup pass. Moving
              ;; lookup into RETURN_CALL could escape a handler in this body.
              (when (and application-abi (or pair (eql index fused)) (< box-position (length ops)))
                (let* ((call (aref ops box-position))
                       (source (native-op-argument call))
                       (arity (and (eql (native-op-code call) #x10) (< source size)
                                   (position (first (aref imports source))
                                     '("native-call0" "native-call1" "native-call2" "native-call3" "native-call4")
                                     :test #'equal)))
                       (target (and arity (native-pure-operands-p body (native-op-end lookup)
                                                                    (native-op-start call) arity)
                                    (native-import-position (nth arity '("native-named0" "native-named1"
                                      "native-named2" "native-named3" "native-named4"))))))
                  (when target (push (list op (and pair reference-op) call target) named))))
              (cond ((and (or (and symbol-read (eql consumer read))
                              (and standard-lookup (eql consumer standard)))
                          (= (native-op-end op) (native-op-start reference-op)))
                     (setf (gethash op removed) 0
                           (gethash reference-op replacements)
                           (if (eql consumer read) (progn (incf reads) symbol-read)
                               (progn (incf standards) standard-lookup))))
                    ((and symbol-write (eql consumer write)
                          (native-pure-operands-p body (native-op-end op) (native-op-start reference-op) 1))
                     (setf (gethash op removed) 0 (gethash reference-op replacements) symbol-write)
                     (incf writes))
                    ((and unary (or pair (eql index fused)) (< call-position (length ops))
                          (calls (aref ops box-position) box)
                          (calls (aref ops call-position) call1)
                          (native-literal-unary-box-p body lookup
                            (aref ops box-position) (aref ops call-position)))
                     (setf (gethash op removed) 0
                           (gethash (aref ops box-position) removed) 4
                           (gethash (aref ops call-position) replacements) unary)
                     (when pair (setf (gethash reference-op removed) 0))
                     (incf unaries))
                    (pair
                     (setf (gethash op replacements) fused (gethash reference-op removed) 0)
                     (incf pairs))))))))
    ;; Charge named calls against the accepted lookup plan. Pricing consumes
    ;; its frequency array even on failure, so preserve the original counts
    ;; for an unfused pair when the lookup alone would grow the module.
    (let* ((prior (plusp (+ pairs unaries captures reads writes standards)))
           (counts (if (and prior named) (copy-seq actual) actual))
           (applied (and prior (native-apply-runtime-fusions bodies decoded live functions used entries counts
                                replacements removed
                                (append (when (plusp unaries) (list unary)) (when (plusp writes) (list symbol-write)))))))
      (when applied
        (when (plusp pairs) (compiler-statistic :optimization/literal-function-fusion nil pairs))
        (when (plusp unaries) (compiler-statistic :optimization/literal-unary-integer-call nil unaries))
        (when (plusp captures) (compiler-statistic :optimization/captured-cell-read nil captures))
        (when (plusp reads) (compiler-statistic :optimization/literal-symbol-read nil reads))
        (when (plusp writes) (compiler-statistic :optimization/literal-symbol-write nil writes))
        (when (plusp standards) (compiler-statistic :optimization/literal-standard-function nil standards)))
      (when named
        (clrhash replacements) (clrhash removed)
        (let ((targets nil))
          (dolist (site named)
            (setf (gethash (first site) removed) 0
                  (gethash (third site) replacements) (fourth site))
            (when (and (second site) (not applied)) (setf (gethash (second site) removed) 0))
            (pushnew (fourth site) targets))
          (when (native-apply-runtime-fusions bodies decoded live functions used entries
                  (if applied counts actual) replacements removed targets)
            (compiler-statistic :optimization/literal-primary-call nil (length named))
            (return-from native-fuse-runtime-calls t))))
      (when applied (return-from native-fuse-runtime-calls t)))
    (cond
          ((and (plusp (+ reads writes standards)) (plusp (+ captures pairs unaries)))
           (or (native-fuse-runtime-calls bodies decoded live functions used entries :previous)
               (native-fuse-runtime-calls bodies decoded live functions used entries :symbols)))
          ((and (plusp standards) (plusp (+ reads writes)))
           (or (native-fuse-runtime-calls bodies decoded live functions used entries :variables)
               (native-fuse-runtime-calls bodies decoded live functions used entries :standard)))
          ((and (plusp reads) (plusp writes))
           (or (native-fuse-runtime-calls bodies decoded live functions used entries :read)
               (native-fuse-runtime-calls bodies decoded live functions used entries :write)))
          ((and (plusp captures) (or (plusp pairs) (plusp unaries)))
           ;; A new import can outweigh savings in a small module.
           ;; Price the established literal choices independently
           ;; before trying the capture reads alone.
           (or (native-fuse-runtime-calls bodies decoded live functions used entries :literal)
               (native-fuse-runtime-calls bodies decoded live functions used entries :capture)))
          ((plusp unaries)
           (native-fuse-runtime-calls bodies decoded live functions used entries :literal-pair)))))

(defun native-apply-runtime-fusions (bodies decoded live functions used entries actual replacements removed signature-targets)
  (let* ((imports (svref *native-import-layout* 0)) (size (length imports))
         (counts (make-array size)) (eliminated 0))
    ;; Leave room for local signatures when pricing one-byte type indices.
    ;; Custom linker ABIs need this traversal only for actual fusion sites.
    (when (and (>= size 120)
               (>= (or (svref *native-import-layout* 3)
                       (native-import-signature-count *native-imports*)) 120))
      (return-from native-apply-runtime-fusions nil))
    (dotimes (i size) (setf (aref counts i) (gethash (first (aref imports i)) *wasm-import-counts* 0)))
    (let ((next-used (copy-seq used)) (next-counts (copy-seq counts)))
      (flet ((consume (op)
               (let ((index (native-op-argument op)))
                 (decf (aref actual index))
                 (decf (aref next-counts index)))))
        (maphash (lambda (op prefix) (incf eliminated (+ 2 prefix)) (consume op)) removed)
        (maphash (lambda (op target)
                   (consume op)
                   (incf (aref actual target))
                   (incf (aref next-counts target))) replacements))
      (dotimes (i size) (setf (aref next-used i) (plusp (aref actual i))))
      (labels ((layout (retained frequencies)
                 (let* ((order (stable-sort (loop for i below size when (aref retained i) collect i)
                                 #'> :key (lambda (i) (aref frequencies i))))
                        (mapping (make-array size)))
                   (loop for i in order for index from 0 do (setf (aref mapping i) index))
                   (values mapping (length order))))
               (declarations (retained)
                 (loop for i below size when (aref retained i)
                   ;; One-byte namespace/name/type lengths, namespace M, and
                   ;; the ABI's ASCII NATIVE- prefix omitted from each field.
                   sum (- (length (first (aref imports i))) 2)))
               (saving-proven-p (before after surplus)
                 ;; With one-byte import indices each removed call saves its
                 ;; opcode, index and absorbed prefix. Local references survive
                 ;; every fusion. In a bounded unit only index 128 can widen.
                 (when (and (<= (max before after) 128) (<= (length live) 8192))
                   (when (> after before)
                     ;; Each crossed ordinal can occur in the declarative
                     ;; segment once. Every entry (including aliases) can
                     ;; also emit its own index and one direct worker index.
                     (decf surplus (- after before))
                     (if entries
                         (loop for entry in entries for i from 0 do
                           (when (or (>= i 8192) (<= surplus 2)) (return-from saving-proven-p nil))
                           (decf surplus 2))
                         (decf surplus 2))
                     ;; Each growing reference costs one operand byte and at
                     ;; most one body-length prefix byte. Ignore all shrinkage.
                     (dotimes (i (length live))
                       (when (aref live i)
                         (let ((ordinal (aref functions i)))
                           (when (>= ordinal (- 128 before)) (return))
                           (when (>= ordinal (- 128 after))
                             (decf surplus (* 2 (aref live i))))))))
                   ;; Both compact layouts are no larger than their source
                   ;; bodies: local ordinals and the import base only compact,
                   ;; and every compact import operand occupies a single byte.
                   (and (plusp surplus) (every (lambda (b) (<= (length b) #xffffffff)) bodies))))
               (apply-plan ()
                 (maphash (lambda (op target) (setf (native-op-argument op) target)) replacements)
                 (maphash (lambda (op prefix)
                            (decf (native-op-start op) prefix)
                            (setf (native-op-code op) nil)) removed)
                 (replace used next-used)
                 (dotimes (i size)
                   (setf (gethash (first (aref imports i)) *wasm-import-counts*) (aref next-counts i)))
                 t))
        (multiple-value-bind (before before-count) (layout used counts)
          (multiple-value-bind (after after-count) (layout next-used next-counts)
            ;; Include every relocated call/REF.FUNC operand, body length and
            ;; import declaration. Function/data roots stay unchanged.
            (let* ((before-declarations (declarations used))
                   (after-declarations (declarations next-used))
                   (declaration-saving (- before-declarations after-declarations))
                   (saving declaration-saving)
                   (signature-bytes 0))
              ;; Charge each new signature once. An existing import of that
              ;; signature already accounts for it, even when its use moves.
              (let ((added nil))
                (dolist (target signature-targets)
                  (let ((signature (cdr (aref imports target))))
                    (unless (or (member signature added :test #'equal)
                                (loop for old across imports for i from 0
                                      thereis (and (aref used i) (equal (cdr old) signature))))
                      (push signature added)
                      ;; All candidates return one object with scalar arguments.
                      (incf signature-bytes (+ 4 (length (first signature))))))))
              ;; Eight bytes is the full pricer's largest section-prefix fee.
              (when (saving-proven-p before-count after-count
                      (- (+ declaration-saving eliminated) 8 signature-bytes))
                (return-from native-apply-runtime-fusions (apply-plan)))
              (loop for body in bodies for i from 0 when (aref live i) do
                (let ((old-size (length body)) (new-size (length body)))
                  (loop for op across (aref decoded i) for index = (native-op-argument op)
                        for original-size = (- (native-op-end op) (native-op-start op)) do
                    ;; Account for the original bytes once. Previously deleted
                    ;; ops, including their absorbed prefixes, emit zero bytes
                    ;; in both layouts.
                    (decf old-size original-size)
                    (decf new-size original-size)
                    (when (native-op-code op)
                      (incf old-size (1+ (wasm-u32-width
                        (if (< index size) (aref before index) (+ before-count (aref functions (- index size)))))))
                      (let ((prefix (gethash op removed)) (target (gethash op replacements)))
                        (if prefix (decf new-size prefix)
                            (incf new-size (1+ (wasm-u32-width
                              (cond (target (aref after target))
                                    ((< index size) (aref after index))
                                    (t (+ after-count (aref functions (- index size))))))))))))
                  ;; Relocation changes lengths mathematically. An oversized
                  ;; projected body supplies no size proof and is left alone.
                  (unless (and (<= 0 old-size #xffffffff) (<= 0 new-size #xffffffff))
                    (return-from native-apply-runtime-fusions nil))
                  (incf saving (+ (- old-size new-size)
                                  (- (wasm-u32-width old-size) (wasm-u32-width new-size))))))
              ;; Reserve section-prefix growth for new signatures. Otherwise,
              ;; when import count and code size do not grow, only a longer
              ;; field name could widen the import section's length prefix.
              ;; Its payload adds at most 5 count bytes, 23 bytes for the two
              ;; polling globals and 14 for the transfer tag. The type indices
              ;; are already bounded above. Root indices cannot grow either.
              (decf saving
                (cond ((plusp signature-bytes) (+ 8 signature-bytes))
                      ((and (<= after-count before-count) (>= saving declaration-saving)
                            (or (>= declaration-saving 0)
                                (and (<= 0 before-declarations after-declarations (- #xffffffff 42))
                                     (= (wasm-u32-width before-declarations)
                                        (wasm-u32-width (+ after-declarations 42)))))) 0)
                      (t 8)))
              ;; Export aliases may all name one shared adapter. Crossing an
              ;; import-index tier then changes every alias, not just its body.
              (let ((exported (if entries
                                  (mapcar (lambda (entry) (gethash entry *native-function-indices*)) entries)
                                  '(0))))
                (dolist (entry (or entries (list (first *native-functions*))))
                  (let* ((worker (or (gethash entry *wasm-boxed-result-workers*) (gethash entry *wasm-direct-workers*)))
                         (index (and worker (gethash worker *native-function-indices*))))
                    (when (and index (aref live index)) (push index exported))))
                (dolist (index exported)
                  (let ((offset (aref functions index)))
                    (incf saving (- (wasm-u32-width (+ before-count offset))
                                    (wasm-u32-width (+ after-count offset)))))))
              ;; Declarative element entries follow the same relocation, but
              ;; unlike exports the emitted segment deduplicates shared bodies.
              (dolist (index (remove-duplicates
                              (loop for function in *wasm-referenced-functions*
                                    for old = (gethash function *native-function-indices*)
                                    when (and old (aref live old)) collect (aref functions old))))
                (incf saving (- (wasm-u32-width (+ before-count index))
                                (wasm-u32-width (+ after-count index)))))
              (and (plusp saving) (apply-plan)))))))))

(defun native-fuse-vector-indices (bodies decoded live functions used entries)
  ;; Kernel linking has its own ABI. In application code, start from the
  ;; established fusions so their savings cannot pay for a new index import.
  (let* ((box (native-import-position "native-int64"))
         (canonical (native-import-position "native-integer-flow-box"))
         (size (length used)))
    (unless (and (or (and box (aref used box)) (and canonical (aref used canonical)))
                 (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*)
                 (<= (+ size (length functions)) #x100000000))
      (return-from native-fuse-vector-indices nil))
    (let ((targets
            (loop for (old new) in '(("native-svref" "native-svref64")
                                     ("native-set-svref" "native-set-svref64")
                                     ("native-vector-ref" "native-vector-ref64")
                                     ("native-vector-set" "native-vector-set64"))
                  for source = (native-import-position old)
                  for target = (and source (aref used source) (native-import-position new))
                  when target collect (cons source target))))
      (when targets
        (let ((write (native-import-position "native-vector-set"))
              (actual (make-array size :initial-element 0))
              (replacements (make-hash-table :test 'eq)) (removed (make-hash-table :test 'eq))
              (signatures nil))
          (loop for body in bodies for ops across decoded for i from 0
                for instructions = nil for cursor = 0 when (aref live i) do
            (loop for op across ops for position from 0 for code = (native-op-code op)
                  for index = (native-op-argument op) when code do
              (when (< index size) (incf (aref actual index)))
              (when (and (or (eql index box) (eql index canonical))
                         (eql code #x10) (< (1+ position) (length ops)))
                (let* ((consumer (aref ops (1+ position)))
                       (access (native-op-argument consumer)) (target (cdr (assoc access targets))))
                  ;; VECTOR-SET has the stored object last. An adjacent box
                  ;; there supplies the value. The other entries take index last.
                  (when (and target (member (native-op-code consumer) '(#x10 #x12))
                             (if (eql access write)
                                 (native-pure-operands-p body (native-op-end op) (native-op-start consumer) 1)
                                 (= (native-op-end op) (native-op-start consumer))))
                    ;; Only the canonical status-1 conversion can lose its
                    ;; extra operands. Decode their instruction boundaries
                    ;; once per candidate body, as the linker scan indexes
                    ;; references alone. Other statuses retain their checks.
                    (let ((prefix
                            (cond ((eql index box) 0)
                                  ((<= (length body) 8192)
                                   (unless instructions (setq instructions (native-read-ops body)))
                                   (loop while (< (native-op-start (aref instructions cursor))
                                                  (native-op-start op)) do (incf cursor))
                                   (when (>= cursor 2)
                                     (let ((status (aref instructions (- cursor 2)))
                                           (object (aref instructions (1- cursor))))
                                       (when (and (eql (native-op-code status) #x41) (eql (native-op-argument status) 1)
                                                  (eql (native-op-code object) #xd0) (eql (native-op-argument object) #x6f))
                                         (- (native-op-start op) (native-op-start status)))))))))
                      (when prefix
                        (setf (gethash op removed) prefix (gethash consumer replacements) target)
                        (pushnew target signatures))))))))
          (when (and signatures (native-apply-runtime-fusions bodies decoded live functions used entries actual
                                  replacements removed signatures))
            (compiler-statistic :optimization/raw-vector-index nil (hash-table-count removed))
            t))))))

(defun native-poll-private-p (code arg writes)
  ;; Only total scalar operations commute with a scheduler observation.
  ;; Exclude divisions, trapping casts, field reads and accesses to live globals.
  (or (member code '(#x01 #x1a #x20 #x41 #x42 #xa7 #xac #xad #xd0 #xd1 #xd2 #xd3))
      (<= #x45 code #x5a) (<= #x67 code #x6c)
      (<= #x71 code #x7e) (<= #x83 code #x8a)
      (and (= code #xfb) (member arg '(#x14 #x15 #x1a #x1b #x1c)))
      (and writes (member code '(#x21 #x22)))))

(defun native-sink-mask-checkpoints (body mask residuals)
  ;; Only the taken BR_IF consumes the status returned by the real mask
  ;; import. Its hit checked both activity flags and cleared all MV slots.
  ;; Follow one straight-line result block: any other incoming edge or
  ;; control instruction ends the proof. Calls on the miss may do anything.
  (let* ((ops (native-read-ops body))
         (handlers (loop for op across ops thereis (= #x1f (native-op-code op))))
         (state nil) (insertion 0) (result nil))
    (loop for op across ops for code = (native-op-code op)
          for arg = (native-op-argument op) do
      (cond
        ((= code #x02) (setq state (and (eql arg #x6f) :operand)))
        ((and (eq state :operand) (= code #x10) (eql arg mask)) (setq state :status))
        ((and (eq state :status) (= code #x0d) (eql arg 0)) (setq state :miss))
        ((and (eq state :miss) (= code #x0b))
         (setq insertion (native-op-start op) state :continuation))
        ((and (member state '(:operand :miss)) (= code #x10)) nil)
        ((and (eq state :continuation) (= code #x10) (member arg residuals))
         ;; A nullary, resultless checkpoint commutes with private local
         ;; and operand-stack moves. Keep every miss call in order. Never
         ;; move a local write over a transfer to an in-function handler.
         (unless result (setq result (copy-seq body)))
         (let ((start (native-op-start op)) (end (native-op-end op)))
           (replace result result :start1 (+ insertion (- end start))
                    :end1 end :start2 insertion :end2 start)
           (replace result body :start1 insertion :start2 start :end2 end)
           (incf insertion (- end start))))
        ((and (member state '(:operand :miss :continuation))
              (native-poll-private-p code arg (or (not handlers) (not (eq state :continuation))))) nil)
        (t (setq state nil))))
    (or result body)))

(defun native-mask-checkpoint-bodies (bodies)
  (unless (gethash "native-i31-bit-mask" *wasm-import-counts*)
    (return-from native-mask-checkpoint-bodies bodies))
  (let* ((mask (native-import-position "native-i31-bit-mask"))
         (signature (with-wasm-bytes (wasm-byte #x10) (wasm-u32 mask)))
         (residuals (loop for (name) in *native-imports* for i from 0
                          when (member name '("native-apply-checkpoints" "native-bit-checkpoints")
                                       :test #'equal) collect i)))
    ;; The cheap byte search only selects bodies to decode. Every decision
    ;; about control and import identity uses decoded instruction boundaries.
    (loop for body in bodies collect
      (if (and (<= (length body) 8192) (search signature body))
          (native-sink-mask-checkpoints body mask residuals)
          body))))

(defun emit-native-loop-vector-prefix (binding hint)
  ;; A zero extent forces the ordinary call for a wrong layout, an empty
  ;; vector and an oversized physical array. Entry into a zero-trip loop
  ;; can inspect shape but must neither signal nor consult mutable elements.
  (destructuring-bind (loop vector extent data &optional layout) binding
    (declare (ignore loop))
    (unless (and layout hint)
      (wasm-integer 0) (wasm-byte #x21) (wasm-u32 extent)
      (wasm-local vector) (wasm-gc #x1a) (wasm-gc #x14 4)
      (wasm-byte #x04) (wasm-byte #x40)
      (wasm-local vector) (wasm-gc #x1a) (wasm-gc #x16 4)
      (wasm-byte #x22) (wasm-u32 data) (wasm-gc #x0f) (wasm-integer 1) (wasm-byte #x6b)
      (wasm-byte #x22) (wasm-u32 extent) (wasm-integer 536870910) (wasm-byte #x4b)
      (wasm-byte #x04) (wasm-byte #x40)
      (wasm-integer 0) (wasm-byte #x21) (wasm-u32 extent)
      (wasm-byte #x0b))
    (when layout
      (unless hint
        (wasm-byte #x05)
        ;; This loop can be entered again with a different owner. A null boxed
        ;; reference and a positive extent together identify a packed hit.
        (wasm-byte #xd0) (wasm-u32 4) (wasm-byte #x21) (wasm-u32 data))
      (destructuring-bind (shift packed blocks) layout
        (wasm-local vector) (wasm-call "native-packed-index-layout")
        (loop for index downfrom (+ shift 2) to shift do (wasm-byte #x21) (wasm-u32 index))
        (when (integerp hint)
          ;; A scale mismatch sets the extent to zero. The mask and signed
          ;; bias always come from the actual layout, including padded lanes.
          (wasm-local shift) (wasm-integer hint) (wasm-byte #x46) (wasm-byte #x6c))
        (wasm-byte #x22) (wasm-u32 extent)
        ;; A positive capacity from the checked layout probe proves both the
        ;; physical owner type and the extent of its immutable backing array.
        (wasm-byte #x04) (wasm-byte #x40)
        (wasm-local vector) (wasm-gc #x1a) (wasm-gc #x16 6)
        (wasm-byte #x22) (wasm-u32 packed) (wasm-gc 2 6 3)
        (wasm-byte #x21) (wasm-u32 blocks) (wasm-byte #x0b)))
    (unless (and layout hint) (wasm-byte #x0b))))

(defun emit-native-packed-index (blocks raw layout scale)
  ;; Select the containing 32-bit word of the loaded 128-bit block. All
  ;; admitted slots are aligned powers of two no wider than that word.
  (wasm-local blocks)
  (wasm-local raw)
  (if scale (wasm-integer (- 7 scale))
      (progn (wasm-integer 7) (wasm-local layout) (wasm-byte #x6b)))
  (wasm-byte #x76) (wasm-gc #x0b 5)
  ;; Only the low seven bits of the bit offset matter inside the block.
  (wasm-local raw)
  (cond (scale
         ;; Start the swizzle at the selected slot's first byte. Sub-byte
         ;; slots need only that byte, wider ones gather consecutive bytes.
         (unless (= scale 3)
           (wasm-integer (abs (- scale 3))) (wasm-byte (if (< scale 3) #x76 #x74)))
         (wasm-integer 15))
        (t (wasm-local layout) (wasm-byte #x74) (wasm-byte #x22) (wasm-u32 raw)
           (wasm-integer 3) (wasm-byte #x76) (wasm-integer 12)))
  (wasm-byte #x71)
  (unless (and scale (<= scale 3))
    (wasm-integer #x01010101) (wasm-byte #x6c) (wasm-integer #x03020100) (wasm-byte #x6a))
  (dolist (byte '(#xfd #x11 #xfd #x0e #xfd #x1b 0)) (wasm-byte byte))
  ;; Apply the logical width, including padding and signed lanes.
  (cond ((null scale) (wasm-local raw) (wasm-byte #x76))
        ((< scale 3)
         (wasm-local raw)
         (unless (zerop scale) (wasm-integer scale) (wasm-byte #x74))
         (wasm-integer 7) (wasm-byte #x71) (wasm-byte #x76)))
  (wasm-local (1+ layout)) (wasm-byte #x71)
  (wasm-local (+ layout 2)) (wasm-byte #x73) (wasm-local (+ layout 2)) (wasm-byte #x6b)
  (wasm-gc #x1c) (wasm-gc #x1b))

(defun emit-native-flat-aref (binding index local raw-index call body hint)
  (destructuring-bind (loop owner extent data layout) binding
    (declare (ignore loop))
    (let ((raw (1+ local)) (element (+ local 2)) (depth (if hint 0 1)))
      (flet ((miss (depth) (wasm-byte #x0d) (wasm-u32 depth)))
        (setf (gethash "p.debug" *wasm-import-counts*) t)
        (wasm-byte #x02) (wasm-type :object) (wasm-byte #x02) (wasm-byte #x40)
        (wasm-byte #x23) (wasm-u32 2) (miss 0)
        ;; No callback can intervene between this paid entry and its read.
        ;; On a due observation the original helper services and resolves live.
        (wasm-byte #x23) (wasm-u32 1)
        (wasm-local local) (wasm-byte #x23) (wasm-u32 0) (wasm-byte #x57)
        (wasm-byte #x71) (miss 0)
        (unless raw-index
          (wasm-local index) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (miss 0))
        (wasm-local index)
        (unless raw-index (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d))
        (wasm-byte #x22) (wasm-u32 raw) (wasm-local extent) (wasm-byte #x4f) (miss 0)
        (unless hint (wasm-local data) (wasm-byte #xd1) (wasm-byte #x04) (wasm-type :object))
        (when layout
          (wasm-local (second layout)) (wasm-gc 2 6 0)
          (wasm-integer 67108863) (wasm-byte #x4b) (miss depth)
          (emit-native-packed-index (third layout) raw (first layout) (and (integerp hint) hint)))
        (unless hint (wasm-byte #x05))
        (when (or (null hint) (eq hint :boxed))
          ;; The extent is immutable, its identity trailer and element are live.
          (wasm-local data) (wasm-local extent) (wasm-gc #x0b 4) (wasm-gc #x1b)
          (wasm-byte #x22) (wasm-u32 element) (wasm-byte #xd1) (wasm-byte #x45)
          (wasm-byte #x04) (wasm-byte #x40)
          (wasm-local element) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (miss (1+ depth))
          (wasm-local element) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)
          (wasm-integer 1) (wasm-byte #x6b) (wasm-integer 67108863) (wasm-byte #x4f) (miss (1+ depth))
          (wasm-byte #x0b)
          (wasm-local data) (wasm-local raw) (wasm-gc #x0b 4) (wasm-gc #x1b)
          ;; Only a boxed slot can contain a foreign value.
          (wasm-byte #x22) (wasm-u32 element) (emit-native-store-local-check element))
        (unless hint (wasm-byte #x0b))
        (wasm-local local) (wasm-byte #x23) (wasm-u32 1) (wasm-byte #xad) (wasm-byte #x7d)
        (wasm-byte #x21) (wasm-u32 local)
        (wasm-call "native-return1")
        (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
        (wasm-local owner) (wasm-local index)
        (wasm-append-range body (native-op-start call) (native-op-end call))
        (wasm-byte #x0b)))))

(defun emit-native-loop-vector-access (binding index local write site body)
  ;; The two argument loads are replaced together with the call. A setter's
  ;; value is already on the stack, including effects of producing it.
  (let ((raw (+ local 1)) (element (+ local 2)) (vector (second binding))
        (extent (third binding)) (data (fourth binding)))
    (flet ((miss () (wasm-byte #x0d) (wasm-u32 0)))
      (when write (wasm-byte #x21) (wasm-u32 element))
      (wasm-byte #x02) (wasm-type :object)
      (wasm-byte #x02) (wasm-byte #x40)
      (wasm-byte #x23) (wasm-u32 1) (miss)
      (wasm-local index) (wasm-gc #x1a) (wasm-gc #x14 #x6c) (wasm-byte #x45) (miss)
      (wasm-local index) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)
      (wasm-byte #x22) (wasm-u32 raw) (wasm-local extent) (wasm-byte #x4f) (miss)
      ;; This range check proves the cached typed reference is nonnull.
      ;; Recheck mutable hash metadata even across calls on the same vector.
      (wasm-local data) (wasm-local extent) (wasm-gc #x0b 4) (wasm-byte #xd1) (wasm-byte #x45) (miss)
      (unless write
        (wasm-local data) (wasm-local raw) (wasm-gc #x0b 4) (wasm-gc #x1b)
        (wasm-byte #x21) (wasm-u32 element))
      (emit-native-store-local-check element)
      (when write
        (wasm-local data) (wasm-local raw) (wasm-local element) (wasm-gc #x1a)
        (wasm-gc #x17 #x6d) (wasm-gc #x0e 4))
      (wasm-local element) (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
      (when write (wasm-local element))
      (wasm-local vector) (wasm-local index)
      (wasm-append-range body (native-op-start site) (native-op-end site))
      (wasm-byte #x0b))))

(defun native-vector-map-prefix (ops begin)
  ;; Match the complete region, including exit, effects, overflow boxing and
  ;; backedge. A later loop elsewhere in this body can use different locals.
  (let ((i begin) (locals nil) (mode 1))
    (labels ((take (code &optional (expected nil supplied))
               (when (>= i (length ops)) (return-from native-vector-map-prefix nil))
               (let* ((op (aref ops i)) (arg (native-op-argument op)))
                 (incf i)
                 (unless (and (eql code (native-op-code op))
                              (or (not supplied) (eql expected arg)))
                   (return-from native-vector-map-prefix nil))
                 arg))
             (var (code name)
               (let* ((arg (take code)) (known (assoc name locals)))
                 (if known
                     (unless (eql arg (cdr known)) (return-from native-vector-map-prefix nil))
                     (progn
                       (when (rassoc arg locals) (return-from native-vector-map-prefix nil))
                       (push (cons name arg) locals)))))
             (call (name)
               (unless (equal (first (native-import-at (take #x10))) name)
                 (return-from native-vector-map-prefix nil))))
      (take #x03 #x40) (var #x20 :raw) (var #x20 :limit) (take #x4e) (take #x0d 1)
      (when (>= i (length ops)) (return-from native-vector-map-prefix nil))
      (let ((insert (aref ops i)))
        (var #x20 :source) (var #x20 :index) (call "native-svref") (var #x21 :receiver)
        (var #x20 :owner)
        (let ((literal (take #x41)))
          (unless (and (integerp literal) (<= 0 literal #x7fffffff))
            (return-from native-vector-map-prefix nil))
          (call "native-literal") (call "native-function-reference")
          (cond ((and (< i (length ops)) (eql (native-op-argument (aref ops i)) (cdr (assoc :index locals))))
                 (var #x20 :index) (var #x20 :receiver) (setq mode 3))
                (t
                 (var #x20 :receiver)
                 (when (and (< i (length ops)) (eql (native-op-code (aref ops i)) #x20))
                   (var #x20 :index) (setq mode 2))))
          (call (if (= mode 1) "native-call1" "native-call2"))
          (var #x20 :dest) (var #x20 :index) (call "native-set-svref") (take #x1a)
          (call "native-poll") (var #x20 :raw) (take #x41 1) (take #x6a) (var #x22 :raw)
          (take #x41 1073741823) (take #x4d) (take #x04 #x6f) (var #x20 :raw)
          (take #xfb #x1c) (take #xfb #x1b) (take #x05) (var #x20 :raw) (take #xac)
          (take #x41 1) (take #xd0 #x6f) (call "native-integer-flow-box") (take #x0b)
          (var #x21 :index) (call "native-poll") (take #x0c 0) (take #x0b)
          (unless (gethash literal *wasm-loop-call-vetoes*)
            (list insert literal mode locals)))))))

(defun emit-native-map-prefix (plan failed)
  (destructuring-bind (site literal mode locals) plan
    (declare (ignore site))
    (flet ((var (name) (cdr (assoc name locals))))
      ;; Always execute the last iteration as originally emitted, preserving
      ;; every live-out local, not only the raw and boxed induction variables.
      (wasm-byte #x02) (wasm-byte #x40)
      (wasm-local failed) (wasm-byte #x0d) (wasm-u32 0)
      (wasm-local (var :index)) (wasm-gc #x1a) (wasm-gc #x14 #x6c)
      (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0)
      (wasm-local (var :index)) (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)
      (wasm-local (var :raw)) (wasm-byte #x47) (wasm-byte #x0d) (wasm-u32 0)
      (wasm-local (var :raw))
      (wasm-local (var :owner)) (wasm-integer literal)
      (wasm-local (var :source)) (wasm-local (var :dest))
      (wasm-local (var :raw)) (wasm-local (var :limit)) (wasm-integer 1) (wasm-byte #x6b)
      (wasm-integer mode) (wasm-call "native-scan-call")
      (wasm-byte #x22) (wasm-u32 (var :raw)) (wasm-byte #x46)
      (wasm-byte #x22) (wasm-u32 failed) (wasm-byte #x0d) (wasm-u32 0)
      (wasm-local (var :raw)) (wasm-gc #x1c) (wasm-gc #x1b)
      (wasm-byte #x21) (wasm-u32 (var :index))
      (wasm-byte #x0b))))

(defun native-loop-consp-test (ops i scopes)
  ;; Match the machine Boolean in either polarity. Reuse only an actual
  ;; local load, never a computation which materializes the tested value.
  (when (and (plusp i) (< (1+ i) (length ops)))
    (let* ((input (aref ops (1- i))) (next (1+ i))
           (inverted (= #x45 (native-op-code (aref ops next))))
           (branch (+ next (if inverted 1 0))))
      (when (= #x20 (native-op-code input))
        (if (and (< branch (length ops)) (= #x0d (native-op-code (aref ops branch)))
                 ;; The extra empty block on an inverted edge cannot pass
                 ;; preexisting operands to a value-carrying outer label.
                 (or (not inverted)
                     (member (nth (native-op-argument (aref ops branch)) scopes) '(t #x40))))
            (list input :consp inverted (aref ops i) (aref ops branch))
            (list input :consp :value (aref ops i) (aref ops i)))))))

(defun emit-native-loop-consp-test (input mode call branch body)
  ;; A physical cons (including a subtype) proves both valid ingress and
  ;; the predicate. Every other shape still passes the original checked
  ;; predicate at this observation before control advances.
  (setq *wasm-object-types* t)
  (when (eq mode t) (wasm-byte #x02) (wasm-byte #x40))
  (wasm-local (native-op-argument input)) (wasm-gc #x1a) (wasm-gc #x14 2)
  (cond ((eq mode :value)
         (wasm-byte #x04) (wasm-type :i32) (wasm-integer 1) (wasm-byte #x05)
         (wasm-append-range body (native-op-start input) (native-op-end call)) (wasm-byte #x0b))
        (t
         (wasm-byte #x0d) (wasm-u32 (if mode 0 (native-op-argument branch)))
         (wasm-append-range body (native-op-start input) (native-op-end call)) (wasm-byte #x1a)
         (when mode
           (wasm-byte #x0c) (wasm-u32 (1+ (native-op-argument branch))) (wasm-byte #x0b)))))

(defun emit-native-prepaid-apply (local call body)
  ;; The runtime grants credit only for observations which cannot invoke
  ;; a callback or transfer. Paying both checks also makes the temporary
  ;; debugger binding around the second one unobservable. The ordinary
  ;; helper owns every miss, including a callback at the first check.
  (wasm-byte #x23) (wasm-u32 1)
  (wasm-local local) (wasm-byte #x42) (wasm-s32 1) (wasm-byte #x7d)
  (wasm-byte #x23) (wasm-u32 0) (wasm-byte #x55) (wasm-byte #x71)
  (wasm-byte #x04) (wasm-byte #x40)
  (wasm-local local) (wasm-byte #x42) (wasm-s32 2) (wasm-byte #x7d)
  (wasm-byte #x21) (wasm-u32 local)
  ;; RETURN1 clears the count and every physical secondary value slot.
  (wasm-null) (wasm-call "native-return1") (wasm-byte #x1a)
  (wasm-byte #x05) (wasm-append-range body (native-op-start call) (native-op-end call)) (wasm-byte #x0b))

(defun native-value-effect (index)
  ;; A local call or an import outside the default layout has no proof.
  (let ((effects (svref *native-import-layout* 4)))
    (and effects (< index (length effects)) (svref effects index))))

(defun native-elide-loop-value-clears (body clean)
  ;; The local starts unknown. Inspect the final instructions so even calls
  ;; introduced on a guarded fallback invalidate the proof. A returning
  ;; scheduler poll restores the count and all three physical payload slots.
  (unless clean (return-from native-elide-loop-value-clears body))
  (let* ((ops (native-read-ops body)) (events nil) (clears 0)
         (return1 (native-import-position "native-return1"))
         (first (position #x03 ops :key (lambda (op) (native-op-code op)))))
    ;; Even an outer TRY_TABLE opened before the loop could catch a transfer
    ;; that bypassed a returning call's state update.
    (unless (and first (not (find #x1f ops :key (lambda (op) (native-op-code op)))))
      (return-from native-elide-loop-value-clears body))
    (loop for i from (1+ first) below (1- (length ops)) for op = (aref ops i) do
      (case (native-op-code op)
        ((#x11 #x14 #x24) (return-from native-elide-loop-value-clears body))
        (#x10
         (let* ((effect (native-value-effect (native-op-argument op)))
                (next (aref ops (1+ i))) (previous (aref ops (1- i))))
           (cond ((and (eql (native-op-argument op) return1)
                       (= (native-op-code previous) #xd0)
                       (= (native-op-code next) #x1a))
                  (incf clears)
                  (push (list (native-op-start previous) (native-op-end next) :clear) events))
                 ((or (eq effect t) (member (native-op-code next) '(#x00 #x0f #x12))))
                 (t
                  (let ((end (native-op-end op)))
                    (push (list end end (or effect 0)) events))))))))
    ;; The caller bounds decoding by body size. Cap code growth at the sites.
    (when (or (zerop clears) (> (length events) 16))
      (return-from native-elide-loop-value-clears body))
    (with-wasm-bytes
      (let ((cursor (native-op-start (aref ops 0))))
        (multiple-value-bind (groups start) (native-read-uleb body 0)
          (wasm-u32 (1+ groups)) (wasm-append-range body start cursor))
        (wasm-u32 1) (wasm-type :i32)
        (dolist (event (nreverse events))
          (destructuring-bind (start end state) event
            (wasm-append-range body cursor start)
            (when (eq state :clear)
              (wasm-local clean) (wasm-byte #x45) (wasm-byte #x04) (wasm-byte #x40)
              (wasm-append-range body start end))
            (wasm-integer (if (eq state :clear) 1 state)) (wasm-byte #x21) (wasm-u32 clean)
            (when (eq state :clear) (wasm-byte #x0b))
            (setq cursor end)))
        (wasm-append body cursor)))))

(defun emit-native-epoch-poll (local &optional pair)
  ;; The private token starts at zero and stays nonnegative between
  ;; observations. A signed debit can therefore branch on remaining credit
  ;; even when the epoch is saturated. A paid poll preserves all values.
  (dolist (byte (if pair '(#x02 #x40 #x23 1 #x45 #x0d 0 #x20) '(#x23 1 #x04 #x40 #x20)))
    (wasm-byte byte))
  (wasm-u32 local)
  (wasm-byte #x42) (wasm-byte (if pair 2 1))
  (wasm-byte #x7d) (wasm-byte #x22) (wasm-u32 local)
  (dolist (byte '(#x23 0 #x59 #x0d 0)) (wasm-byte byte))
  (when pair
    ;; Restore just the second debit. Service the first if necessary,
    ;; then observe live scheduler state again for the second.
    (wasm-local local)
    (dolist (byte '(#x42 1 #x7c #x22)) (wasm-byte byte)) (wasm-u32 local)
    (dolist (byte '(#x23 0 #x53 #x04 #x40)) (wasm-byte byte)))
  (wasm-call "native-poll-token")
  (wasm-byte #x21) (wasm-u32 local)
  (when pair (wasm-byte #x0b) (emit-native-epoch-poll local))
  (wasm-byte #x0b))

(defun native-loop-arithmetic (ops i operations)
  ;; Fixed calls read two already evaluated operands. Match only unchanged
  ;; locals and the complete signed i31 literal conversion, in either order.
  (when (and operations (>= i 3))
    (let ((cursor i) (operands nil))
      (loop repeat 2 do
        (when (< cursor 2) (return-from native-loop-arithmetic nil))
        (let ((end (aref ops (decf cursor))))
          (cond ((= #x20 (native-op-code end)))
                ((and (>= cursor 3) (= #xfb (native-op-code end)) (eql #x1b (native-op-argument end))
                      (let ((box (aref ops (1- cursor))) (value (aref ops (- cursor 2))))
                        (and (= #xfb (native-op-code box)) (eql #x1c (native-op-argument box))
                             (= #x41 (native-op-code value))
                             (typep (native-op-argument value) '(signed-byte 31)))))
                 (decf cursor 2))
                (t (return-from native-loop-arithmetic nil))))
        (push (aref ops cursor) operands))
      (let* ((id (aref ops (1- cursor)))
             (op (and (= #x41 (native-op-code id)) (assoc (native-op-argument id) operations))))
        (when op (list id :arithmetic operands (third op) (aref ops i)))))))

(defun emit-native-loop-arithmetic (operands opcode credit result start call body)
  ;; Two signed i31s have an exact signed i32 sum or difference. Only their
  ;; product needs i64. On a range miss the ordinary call owns its checkpoint
  ;; and promotion. RESULT is a scratch local of the operation's width.
  (compiler-statistic :optimization/loop-arithmetic)
  (wasm-byte #x02) (wasm-type :object) (wasm-byte #x02) (wasm-byte #x40)
  (dolist (operand operands)
    (when (= #x20 (native-op-code operand))
      (wasm-local (native-op-argument operand)) (wasm-gc #x1a) (wasm-gc #x14 #x6c)
      (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0)))
  (let ((wide (= opcode #x7e)))
    (dolist (operand operands)
      (if (= #x41 (native-op-code operand))
          (wasm-integer (native-op-argument operand))
          (progn (wasm-local (native-op-argument operand))
                 (wasm-gc #x1a) (wasm-gc #x16 #x6c) (wasm-gc #x1d)))
      (when wide (wasm-byte #xac)))
    (wasm-byte opcode) (wasm-byte #x22) (wasm-u32 result)
    (cond (wide
           (wasm-byte #x42) (wasm-s64 1073741824) (wasm-byte #x7c)
           (wasm-byte #x42) (wasm-s64 2147483647) (wasm-byte #x56))
          (t
           ;; In biased i32 arithmetic, exactly the signed-i31 interval
           ;; maps to [0, 2^31-1], including both physical endpoints.
           (wasm-integer 1073741824) (wasm-byte #x6a) (wasm-integer 0) (wasm-byte #x48)))
    (wasm-byte #x0d) (wasm-u32 0)
    (emit-native-epoch-poll credit)
    (wasm-local result) (when wide (wasm-byte #xa7)) (wasm-gc #x1c) (wasm-gc #x1b))
  (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
  (wasm-append-range body (native-op-start start) (native-op-end call)) (wasm-byte #x0b))

(defun native-loop-flow-step (ops i &optional floatp)
  ;; Match both evaluated operands and the complete result packet.
  ;; Unary negation requires the exact unused right operand.
  (when (and (>= i (if floatp 8 7)) (< (+ i 3) (length ops)))
    (labels ((code (at) (native-op-code (aref ops (+ i at))))
             (arg (at) (native-op-argument (aref ops (+ i at))))
             (operand (at)
               (let ((status (1+ at)) (object (+ at 2)))
                 (cond ((and (= (code at) #x20) (= (code status) #x20) (= (code object) #x20))
                        (list :packet (arg at) (arg status) (arg object)))
                       ((and (= (code at) #x20) (= (code status) #x41)
                             (member (arg status) '(1 2)) (= (code object) #xd0) (= (arg object) #x6f))
                        (list :raw (arg at) (arg status)))
                       ((and (= (code at) #x42) (= (code status) #x41)
                             (= (arg status) 1) (= (code object) #xd0) (= (arg object) #x6f)
                             (or floatp (typep (arg at) '(signed-byte 31))))
                        (arg at))
                       ((and (= (code at) #x42) (zerop (arg at)) (= (code status) #x41)
                             (zerop (arg status)) (= (code object) #x20))
                        (list :object (arg object)))))))
      (let* ((left (operand -6)) (right (operand -3)) (id (if floatp -8 -7))
             (neg (and floatp (eql (arg id) 3)))
             (arguments (if neg (list left) (list left right))))
        (when (and left (= (code id) #x41)
                   (if neg
                       (and (= (code -3) #x42) (zerop (arg -3))
                            (= (code -2) #x41) (zerop (arg -2))
                            (= (code -1) #xd0) (= (arg -1) #x6f))
                       right)
                   (if floatp
                       (and (= (code -7) #x41) (member (arg -7) '(3 4)) (<= 0 (arg id) 6)
                            (every (lambda (item) (or (integerp item) (member (first item) '(:packet :object))))
                                   arguments))
                       (member (arg id) '(0 1 4 5)))
                   (= (code 1) #x21) (= (code 2) #x21) (= (code 3) #x21))
          (list (aref ops (+ i id)) (if floatp :float-step :flow-step) arguments
                (list (if floatp (arg id) (logand (arg id) 1))
                      (arg 1) (arg 2) (arg 3) (and floatp (arg -7))) (aref ops (+ i 3))))))))

(defun emit-native-flow-step (operands operation credit start end body)
  (destructuring-bind (opcode out-object out-status out-bits format) operation
    (declare (ignore format))
    (wasm-byte #x02) (wasm-byte #x40) (wasm-byte #x02) (wasm-byte #x40)
    ;; The selected integer worker samples DEBUG before servicing its entry.
    ;; Re-read it at each operation, including the first after a callback.
    (wasm-byte #x23) (wasm-u32 2) (wasm-byte #x0d) (wasm-u32 0)
    (dolist (operand operands)
      (unless (integerp operand)
        (let ((local (second operand)))
          (if (eq (first operand) :object)
              (progn (wasm-local local) (wasm-gc #x1a) (wasm-gc #x14 #x6c)
                     (wasm-byte #x45))
              (progn
                (when (eq (first operand) :packet)
                  (wasm-local (third operand)) (wasm-integer 1) (wasm-byte #x6b)
                  (wasm-integer 1) (wasm-byte #x4b) (wasm-byte #x0d) (wasm-u32 0)
                  (wasm-local (fourth operand)) (wasm-byte #xd1) (wasm-byte #x45)
                  (wasm-byte #x0d) (wasm-u32 0))
                ;; Sign-extending the low 31 bits must recover the full value.
                (wasm-local local) (wasm-byte #x42) (wasm-s32 33) (wasm-byte #x86)
                (wasm-byte #x42) (wasm-s32 33) (wasm-byte #x87)
                (wasm-local local) (wasm-byte #x52)))
          (wasm-byte #x0d) (wasm-u32 0))))
    (emit-native-epoch-poll credit)
    (dolist (operand operands)
      (cond ((integerp operand) (wasm-byte #x42) (wasm-s64 operand))
            ((eq (first operand) :object)
             (wasm-local (second operand)) (wasm-gc #x1a)
             (wasm-gc #x16 #x6c) (wasm-gc #x1d) (wasm-byte #xac))
            (t (wasm-local (second operand)))))
    (wasm-byte (if (zerop opcode) #x7c #x7d)) (wasm-byte #x21) (wasm-u32 out-bits)
    ;; Preserve the wide tier when any input already had an i64 box.
    (let ((statuses nil) (wide nil))
      (dolist (operand operands)
        (when (consp operand)
          (case (first operand)
            (:packet (push (third operand) statuses))
            (:raw (when (= (third operand) 2) (setq wide t))))))
      (cond (wide (wasm-integer 2))
            ((null statuses) (wasm-integer 1))
            ((null (cdr statuses)) (wasm-local (first statuses)))
            (t (wasm-local (first statuses)) (wasm-local (second statuses)) (wasm-byte #x6a)
               (wasm-integer 2) (wasm-byte #x4b) (wasm-integer 1) (wasm-byte #x6a))))
    (wasm-byte #x21) (wasm-u32 out-status)
    (wasm-null) (wasm-byte #x21) (wasm-u32 out-object)
    (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
    (wasm-append-range body (native-op-start start) (native-op-end end)) (wasm-byte #x0b)))

(defun emit-native-float-step (operands operation credit scratch start end body)
  (destructuring-bind (opcode object status bits precision) operation
    (wasm-byte #x02) (wasm-byte #x40) (wasm-byte #x02) (wasm-byte #x40)
    ;; No servicing call intervenes between the guard and commit. A miss
    ;; executes the original helper with the original operands and checkpoint.
    (dolist (byte '(#x23 2 #x0d 0 #x23 1)) (wasm-byte byte))
    (wasm-local credit)
    (when (= opcode 3)
      ;; FLOAT-FLOW charges two for unary minus, including APPLY.
      (wasm-byte #x42) (wasm-s32 1) (wasm-byte #x7d))
    (dolist (byte '(#x23 0 #x57 #x71 #x0d 0)) (wasm-byte byte))
    (cond ((= opcode 3)
           (emit-native-float-bits (first operands) precision t)
           (emit-native-float-sign t)
           (wasm-null) (wasm-call "native-return1") (wasm-byte #x1a))
          (t
           (loop with witness = (native-float-witness operands)
                 for terms on operands for i from 0 do
             (emit-native-float-bits (first terms) precision (= i witness))
             (emit-native-float-argument (logand opcode 3) (= precision 3) (plusp i) (null (rest terms))))))
    (when (< opcode 3)
      (wasm-byte #x22) (wasm-u32 scratch)
      ;; Extract the rounded exponent. Tiny sums and differences of two
      ;; same-format operands are exact. Tiny products need the runtime's
      ;; underflow decision, including when rounding produced signed zero.
      (let ((low (if (= opcode 2) (if (= precision 3) 897 1) 0)))
        ;; The mask drops the sign extension, so reuse the signed shift
        ;; already supported by the host and runtime optimizers.
        (wasm-byte #x42) (wasm-s64 52) (wasm-byte #x87) (wasm-byte #xa7)
        (wasm-integer 2047) (wasm-byte #x71)
        (when (plusp low) (wasm-integer low) (wasm-byte #x6b))
        (wasm-integer (- 2047 low)) (wasm-byte #x4f))
      (wasm-byte #x0d) (wasm-u32 0)
      (wasm-local scratch))
    (wasm-local credit)
    (when (= opcode 3)
      (dolist (byte '(#x23 1 #xad #x7d)) (wasm-byte byte)))
    (dolist (byte '(#x23 1 #xad #x7d #x21)) (wasm-byte byte)) (wasm-u32 credit)
    (wasm-byte #x21) (wasm-u32 bits)
    ;; A checked input packet already contains status 1 and a null object.
    (unless (find-if (lambda (arg) (and (consp arg) (eql status (third arg)))) operands)
      (wasm-integer 1) (wasm-byte #x21) (wasm-u32 status))
    (unless (find-if (lambda (arg) (and (consp arg) (eql object (fourth arg)))) operands)
      (wasm-null) (wasm-byte #x21) (wasm-u32 object))
    (wasm-byte #x0c) (wasm-u32 1) (wasm-byte #x0b)
    (wasm-append-range body (native-op-start start) (native-op-end end)) (wasm-byte #x0b)))

(defun native-loop-float-range (ops begin)
  ;; Audit the entire loop. Admit one accumulator and an unbranched
  ;; term, starting at an induction mirror or a checked array snapshot.
  ;; Up to two literal transforms feed the update in source order.
  (let ((i begin) index limit guarded mirror copies changed array packet snapshot
        precision source literals (mode 0) highest marked
        (marker (native-import-position "native-site")))
    (labels ((need (test) (unless test (return-from native-loop-float-range nil)))
             (peek (&optional (n 0))
               (need (< (+ i n) (length ops)))
               (native-op-code (aref ops (+ i n))))
             (take (code &optional (match nil supplied))
               (need (= (peek) code))
               (let ((x (native-op-argument (aref ops i))))
                 (incf i)
                 (when supplied (need (eql match x))) x))
             (call (name)
               (need (equal name (first (native-import-at (take #x10))))))
             (markers ()
               ;; Keep each original call. A bounded group can pass it only
               ;; after validating the live map for every skipped index.
               (loop for number = (and (< (+ i 2) (length ops))
                                       (native-location-immediate ops (+ i 2) marker))
                     while number do
                 (need (<= 0 number 4096))
                 (setq highest (max (or highest 0) number))
                 (incf i 3)))
             (fallback ()
               ;; The grant excludes the sentinel. Walk to the matching END
               ;; regardless of inlining in the unreachable ELSE arm.
               (take #x05)
               (let ((depth 1))
                 (dotimes (trial 48 (need nil))
                   (case (peek)
                     ((#x02 #x04) (incf depth))
                     ((#x03 #x1f) (need nil))
                     (#x0b (decf depth)))
                   (incf i)
                   (when (zerop depth) (return)))))
             (resolve (id) (or (cdr (assoc id copies)) id))
             (transfer ()
               (when (and (= #x20 (peek)) (= #x21 (peek 1)))
                 (let ((from (resolve (take #x20))) (to (take #x21)))
                   (push to changed) (push (cons to from) copies))))
             (only-source (id)
               (let ((original (resolve id)))
                 (need (or (null source) (eql source original)))
                 (setq source original)))
             (result (object status bits kind)
               (need (and (member kind '(3 4)) (or (null precision) (= precision kind))))
               (setq precision kind packet (list :packet bits status object))))
      (take #x03 #x40) (peek)
      (let ((site (aref ops i)))
        (markers) (transfer) (markers) (transfer) (markers)
        (setq index (take #x20))
        (cond ((= #x41 (peek))
               (setq guarded t limit index)
               (take #x41 -2147483648) (take #x47) (take #x04 #x7f)
               (setq index (take #x20)) (take #x20 limit) (take #x48)
               (fallback) (take #x45))
              (t (setq limit (take #x20)) (take #x4e)))
        (take #x0d 1)
        (markers)
        ;; The ordinary iteration after a grant must restore the site
        ;; before any signal or scheduler service. Zero clears a site.
        (setq marked highest)
        (when (= (peek) #x20)
          (setq array (take #x20))
          (only-source (take #x20)) (take #x42 0) (take #x41 0)
          (setq precision (take #x41))
          (call "native-aref-float-snapshot")
          (result (take #x21) (take #x21) (take #x21) precision)
          (setq snapshot (third packet))
          (markers))
        (loop for shift from 5 by 3 do
          (need (and (<= shift 11) (= (peek 8) #x10)
                     (equal (first (native-import-at (native-op-argument (aref ops (+ i 8)))))
                            "native-float-flow")))
          (let* ((flow (native-loop-flow-step ops (+ i 8) t))
                 (node (fourth flow)) (args (third flow)) (prior packet))
            (need (member (first node) '(4 5 6)))
            (when prior (setq changed (append (cdr prior) changed)))
            (incf i 12)
            (result (second node) (third node) (fourth node) (fifth node))
            (markers)
            (let* ((final (/= (peek) #x41))
                   (other-left (if final (equal (first args) packet) (integerp (first args))))
                   (other (if other-left (first args) (second args)))
                   (term (if other-left (second args) (first args)))
                   (reverse (if final (not other-left) other-left))
                   (code (if reverse (first node) (- (first node) 3))))
              (if prior (need (equal term prior))
                  (progn (need (and (consp term) (eq (first term) :object)))
                         (only-source (second term))))
              (cond (final
                     (need (equal other packet))
                     (incf mode (ash code 2)) (return))
                    (t (need (and (integerp other) (< shift 11)))
                       (incf mode (ash code shift)) (push other literals))))))
        (transfer) (markers)
        (when guarded
          (take #x20 limit) (take #x41 -2147483648) (take #x47) (take #x04 #x6f))
        (call "native-poll")
        (take #x20 index) (take #x41 1) (take #x6a) (take #x22 index)
        (take #xfb #x1c) (take #xfb #x1b)
        (when guarded (fallback))
        (setq mirror (take #x21))
        (markers)
        (call "native-poll") (take #x0c 0) (take #x0b)
        (need (eql mirror source))
        (let ((fixed (append (list index limit) (cdr packet) (and array (list array)))))
          ;; All markers read the same closure from local zero.
          (when highest (need marked) (push 0 fixed))
          (need (and (not (intersection fixed changed))
                     (= (length fixed) (length (remove-duplicates fixed)))
                     (not (member mirror fixed))))
          (dolist (entry copies)
            (need (or (eql (cdr entry) mirror) (not (member (cdr entry) changed))))))
        (incf mode (+ (if array 2 0) (- 4 precision)))
        (list site :float-range
              (list index limit mirror packet array mode (nreverse literals) snapshot highest))))))

(defun emit-native-float-range (range)
  (destructuring-bind (index limit mirror packet array mode literals snapshot highest) range
    ;; A prior miss is only a cost hint. The helper checks the current
    ;; storage independently even if another local reused this slot.
    (wasm-local limit) (wasm-local index) (wasm-byte #x6b)
    (wasm-integer 1) (wasm-byte #x4a)
    (when snapshot (wasm-local snapshot) (wasm-byte #x71))
    (wasm-byte #x04) (wasm-byte #x40)
    (when (and highest (plusp highest))
      (wasm-local 0) (wasm-integer highest) (wasm-call "native-sites-valid")
      (wasm-byte #x45) (wasm-byte #x0d) (wasm-u32 0))
    (wasm-local index) (wasm-local limit) (wasm-local mirror)
    (dolist (item (cdr packet)) (wasm-local item))
    (if array (wasm-local array) (wasm-null))
    (wasm-integer mode)
    (dotimes (i 2) (wasm-byte #x42) (wasm-s64 (or (nth i literals) 0)))
    (wasm-call "native-float-range")
    (dolist (item (list mirror index (second packet))) (wasm-byte #x21) (wasm-u32 item))
    (wasm-byte #x0b)))

(defun native-pair-loop-polls (ops events)
  ;; Only adjacent events with straight-line private work in between.
  ;; A leading poll in a THEN can also share the poll after its IF.
  ;; The ELSE must have one fallthrough, with its own poll after any
  ;; calls. No branch may jump to END. TRY_TABLE is excluded by caller.
  (let ((fuel 2))
    (loop for (first second) on events while (plusp fuel)
          when (and (eq (second first) :poll) (eq (second second) :poll)) do
      (let ((start (third first)) (other nil) (end nil))
        (when (and (<= (- (third second) start) 32)
                   (loop for i from (1+ start) below (third second)
                         for op = (aref ops i) for code = (native-op-code op)
                         always (or (native-poll-private-p code (native-op-argument op) t)
                                    (case code
                                      (#x05 (and (not other) (plusp start)
                                                 (= (native-op-code (aref ops (1- start))) #x04)
                                                 (setq other t)))
                                      (#x10 (and other (not end)))
                                      (#x0b (and other (not end) (setq end op))))))
                   (or (not other) end))
          (decf fuel)
          (setf (second first) :paired (second second) :covered (third second) end)))))
  events)

(defun native-private-loop (ops begin enclosing poll)
  ;; A completed iteration has a fixed poll count. The only exit precedes
  ;; all polls and always crosses a positive site, so even a bare frame
  ;; gains its wrapper before the next observer. After that exit test,
  ;; branches may skip private work inside blocks but no depth-zero polls.
  (let ((depth 0) (units 0) (highest 0) (current nil) (exit nil)
        (arm nil) (gate nil) (writes nil) (edits nil)
        (limit (min (+ begin 96) (length ops))) (marker (native-import-position "native-site")))
    (labels ((need (condition) (unless condition (return-from native-private-loop nil))))
      (need marker)
      (loop for i from (1+ begin) below limit
            for op = (aref ops i) for code = (native-op-code op)
            for arg = (native-op-argument op) do
        (case code
          (#x02 (need (not arm)) (incf depth))
          ;; Hoist an invariant decision from the emitted loop. On a
          ;; failed test the original loop executes in full. An admitted
          ;; THEN is straight-line, and no copied path writes the test.
          (#x04
           (need (and (not arm) (>= i (+ begin 4))
                      (= (native-op-code (aref ops (- i 3))) #x20)
                      (= (native-op-code (aref ops (- i 2))) #x41)
                      (= (native-op-code (aref ops (1- i))) #x47)))
           (let ((pair (list (native-op-argument (aref ops (- i 3)))
                             (native-op-argument (aref ops (- i 2))))))
             (need (or (not gate) (equal gate pair)))
             (setq gate pair arm t)
             (push (list (aref ops (- i 3)) op) edits)))
          (#x05
           (need arm)
           (loop do
             (incf i)
             (need (< i limit))
             (let ((code (native-op-code (aref ops i))))
               (when (= code #x0b) (return))
               (need (not (member code '(#x02 #x03 #x04 #x1f))))))
           (push (list op (aref ops i)) edits)
           (setq arm nil))
          (#x0b (need (and (not arm) (plusp depth))) (decf depth))
          ((#x0c #x0d)
           (need (not arm))
           (cond ((and (zerop depth) (= code #x0c) (zerop arg))
                  (need (and exit (not (member (first gate) writes)) (<= 1 units 8)
                             (< (1+ i) limit) (= (native-op-code (aref ops (1+ i))) #x0b)))
                  (return (list (aref ops (1+ begin)) :local-sites
                                (list op highest units (nreverse edits) gate))))
                 ((< arg depth) (need exit))
                 (t
                  (need (and (not exit) current (plusp current) (zerop units) (= code #x0d) (> arg depth)
                             (eql (nth (- arg depth 1) enclosing) #x40)))
                  (setq exit t)
                  (push (list op op current) edits))))
          (#x10
           (if (eql arg poll)
               (progn (need (and exit (zerop depth))) (incf units) (push (list op op) edits))
               (progn
                 (need (and (>= i (+ begin 3)) (setq current (native-location-immediate ops i marker))
                            (<= 0 current 4096)))
                 (setq highest (max highest current))
                 (push (list (aref ops (- i 2)) op) edits))))
          ((#x21 #x22) (need (plusp arg)) (push arg writes))
          ;; Do not duplicate a REF.FUNC edge into a private worker.
          (otherwise (need (and (/= code #xd2) (native-poll-private-p code arg nil)))))))))

(defun emit-native-private-loop (body start plan credit)
  ;; Reuse paid epochs only while all work is private. A shortage of
  ;; credit reenters the ordinary loop before its first marker. An exit
  ;; publishes the active expression, without charging the skipped latch.
  (destructuring-bind (last highest units edits gate) plan
    (wasm-byte #x02) (wasm-byte #x40)
    (when gate
      (wasm-local (first gate)) (wasm-integer (second gate))
      (dolist (byte '(#x46 #x0d 0)) (wasm-byte byte)))
    (wasm-local 0) (wasm-integer highest) (wasm-call "native-sites-valid")
    (dolist (byte '(#x45 #x0d 0 #x03 #x40 #x23 1 #x04 #x40)) (wasm-byte byte))
    (wasm-local credit) (wasm-byte #x42) (wasm-s64 units)
    (dolist (byte '(#x7d #x23 0 #x53 #x0d 2 #x0b)) (wasm-byte byte))
    (let ((cursor (native-op-start start)))
      (dolist (edit edits)
        (destructuring-bind (first end &optional location) edit
          (wasm-append-range body cursor (native-op-start first))
          (setq cursor (native-op-end end))
          (when location
            (wasm-byte #x04) (wasm-byte #x40)
            (wasm-local 0) (wasm-integer location) (wasm-call "native-site")
            (wasm-byte #x0c) (wasm-u32 (+ 3 (native-op-argument first))) (wasm-byte #x0b))))
      (wasm-append-range body cursor (native-op-start last)))
    (dolist (byte '(#x23 1 #x04 #x40)) (wasm-byte byte))
    (wasm-local credit) (wasm-byte #x42) (wasm-s64 units)
    (wasm-byte #x7d) (wasm-byte #x21) (wasm-u32 credit)
    (dolist (byte '(#x0b #x0c 0 #x0b #x0b)) (wasm-byte byte))))

(defun native-epoch-poll-body (body ops poll local read write operations hint vetoes site-fuel)
  ;; A loop-local snapshot may hoist only immutable shape and physical extent.
  ;; Record all local writes through the matching END, including nested arms.
  (when (> local (- #xffffffff 33)) (return-from native-epoch-poll-body body))
  (let ((scopes nil) (loops nil) (sites nil) (polls 0) (accesses 0) (bindings nil) (maps nil)
        (private nil) (ranges nil) (candidate nil) (flat 0) (no-ranges (member :ranges vetoes))
        (budget (and site-fuel (min (car site-fuel) (if (member :compact vetoes) 224 416))))
        (raw-read (native-import-position "native-aref-i31-index"))
        (checked-read (native-import-position "native-aref-checked"))
        (cons-test (native-import-position "native-consp-test"))
        (apply-checks (native-import-position "native-apply-checkpoints")) (predicates nil) (pairs nil)
        (standard (native-import-position "native-standard-call2")) (arithmetic nil)
        (compact (and operations (native-import-position "native-walk-compact")))
        (ieee (native-import-position "native-ieee-binary"))
        (flow (native-import-position "native-integer-flow")) (steps nil)
        (lane (native-import-position "native-packed-loop-limit")) (covered 0)
        (float-flow (native-import-position "native-float-flow")) (float-steps nil) (hits 0))
    (loop for op across ops for i from 0 for code = (native-op-code op) do
      (case code
        ;; A multi-byte type index can decode to the same number as #x40.
        ((#x02 #x04) (push (and (= (- (native-op-end op) (native-op-start op)) 2)
                                (native-op-argument op)) scopes))
        (#x03
         (unless (and (eql (native-op-argument op) #x40)
                      (= (- (native-op-end op) (native-op-start op)) 2))
           (return-from native-epoch-poll-body body))
         (when *wasm-loop-call-vetoes*
           (let ((plan (native-vector-map-prefix ops i)))
             (when plan (push plan maps)))
           (when (and budget (>= budget 96) (not no-ranges) (< (length private) 2))
             (let ((plan (native-private-loop ops i scopes poll)))
               (when plan (push plan private))))
           (unless no-ranges (setq candidate i)))
         (when loops (setf (third (car loops)) t))
         (push (list op nil nil nil) loops) (push t scopes))
        (#x0b (when (eq (pop scopes) t) (pop loops) (setq candidate nil)))
        ((#x21 #x22)
         ;; Charge write observations only to the innermost loop. Outer
         ;; snapshots spanning an inner loop are ineligible below.
         (when loops (pushnew (native-op-argument op) (second (car loops)))))
        (#x1f (return-from native-epoch-poll-body body))
        (#x10
         (when loops
           (let ((target (native-op-argument op)))
             (cond ((eql target poll) (push (list op nil i) sites) (incf polls))
                   ;; A committed span covers its entire ordinary body.
                   ;; Keep shared fallback calls and all servicing polls.
                   ((eql target lane) (setf (fourth (car loops)) :lanes) (setq candidate nil))
                   ((eq (fourth (car loops)) :lanes) (when (eql target float-flow) (incf covered)))
                   ;; Keep shared arithmetic only on the current compact
                   ;; cursor loop. Its call precedes the callback body.
                   ;; Mandatory NOTINLINE vetoes still apply to every loop.
                   ((eql target compact) (setf (fourth (car loops)) t))
                   ((and (eql target float-flow) (< hits 16))
                    (let ((event (native-loop-flow-step ops i t)))
                      (when event
                        (incf hits)
                        (let ((range (and candidate (< (length ranges) 2)
                                          (native-loop-float-range ops candidate))))
                          (setq candidate nil)
                          (when range (push range ranges))
                          ;; Keep the scalar packet path on an array miss.
                          ;; For a grouped induction term the original mixed
                          ;; call is smaller and runs only on the ordinary path.
                          (when (or (not range) (fifth (third range)))
                            (push event float-steps))))))
                   ((and (eql target flow) (< (length steps) 2))
                    (let ((event (native-loop-flow-step ops i))) (when event (push event steps))))
                   ;; Both entries have identical integer semantics. A miss
                   ;; replays the original call with its own float policy.
                   ((and (or (eql target standard) (eql target ieee)) (< (length arithmetic) 2)
                         (not (fourth (car loops))))
                    (let ((event (native-loop-arithmetic ops i operations)))
                      (when event (push event arithmetic))))
                   ((and (eql target cons-test) (< (length predicates) 4))
                    (let ((branch (native-loop-consp-test ops i scopes)))
                      (when branch (push branch predicates))))
                   ((and (eql target apply-checks) (< (length pairs) 4) (< (1+ i) (length ops)))
                    ;; An immediate exit is paid once per traversal. Keep
                    ;; the shared call there even when the hot arm is split.
                    (let ((next (aref ops (1+ i))))
                      (unless (or (member (native-op-code next) '(#x00 #x0f #x12))
                                  (and (= #x0c (native-op-code next))
                                       (> (native-op-argument next) (position t scopes))))
                        (push (list op :apply) pairs))))
                   ((and (< accesses 4) (or (eql target read) (eql target write)
                                            (eql target raw-read) (eql target checked-read))
                         (>= i 2) (eql (native-op-code (aref ops (- i 2))) #x20)
                         (eql (native-op-code (aref ops (1- i))) #x20))
                    (push (list op (car loops) (aref ops (- i 2)) (aref ops (1- i))) sites)
                    (incf accesses))))))))
    (unless (and (plusp polls) (null scopes)) (return-from native-epoch-poll-body body))
    (let ((cursor (native-op-start (aref ops 0))) (events (append ranges float-steps steps arithmetic predicates pairs)))
      (dolist (site sites)
        (destructuring-bind (op &optional loop vector index) site
          (cond ((null loop) (push (list op :poll vector) events))
                ((and (not (third loop)) (not (member (native-op-argument vector) (second loop))))
                 (let* ((source (native-op-argument vector))
                        (arefp (or (eql (native-op-argument op) raw-read)
                                   (eql (native-op-argument op) checked-read)))
                        (layout (and arefp (not (eq hint :boxed))))
                        (binding (find-if (lambda (item) (and (eq (first item) (first loop))
                                                              (eq (fifth item) layout)
                                                              (eql (second item) source))) bindings)))
                   (unless binding
                     (setq binding (list (first loop) source nil nil layout))
                     (when layout (incf flat))
                     (push binding bindings)
                     (push (list (first loop) :prefix binding) events))
                   (push (list vector (if arefp :aref :access) binding (native-op-argument index) op) events))))))
      ;; Insert before the scalar source read at the same byte offset.
      (dolist (plan maps) (push (list (first plan) :map plan) events))
      ;; Keep all other specializations, including any on a guard miss.
      ;; Price the emitted copy and allow for a new import and signature.
      ;; Declined trials must not affect import use counts or later budgets.
      (dolist (plan (nreverse private))
        (destructuring-bind (start kind details) plan
          (unless (or (< budget 96)
                      (some (lambda (item)
                              (and (not (eq (second item) :poll))
                                   (<= (native-op-start start) (native-op-start (first item))
                                       (native-op-start (first details))))) events))
            (let* ((counts (make-hash-table :test 'equal))
                   (bytes (let ((*wasm-import-counts* counts) (*wasm-last-local* nil))
                            (with-wasm-bytes (emit-native-private-loop body start details local))))
                   (price (+ 48 (length bytes))))
              (when (<= price budget)
                (decf budget price) (decf (car site-fuel) price)
                (maphash (lambda (name n) (incf (gethash name *wasm-import-counts* 0) n)) counts)
                (push (list start kind bytes) events))))))
      (compiler-statistic :optimization/epoch-poll nil polls)
      (decf (gethash "native-poll" *wasm-import-counts*) polls)
      (let* ((map-local (+ local (if bindings (+ 3 (* 2 (length bindings))) 1)))
             (first-result (+ map-local (if maps 1 0)))
             (narrow (find-if (lambda (event) (/= (fourth event) #x7e)) arithmetic))
             (wide (or float-steps (find #x7e arithmetic :key #'fourth)))
             ;; Flat and simple-vector accesses initialize their raw-index
             ;; temporary on each use. A narrow arithmetic result can share it.
             (extra-narrow (and narrow (null bindings)))
             (narrow-local (if bindings (1+ local) first-result))
             (wide-local (+ first-result (if extra-narrow 1 0)))
             (flat-base (+ wide-local (if wide 1 0))))
        (values (native-elide-loop-value-clears
         (with-wasm-bytes
           (multiple-value-bind (groups first) (native-read-uleb body 0)
             (wasm-u32 (+ groups (if bindings 5 1) (if maps 1 0) (if extra-narrow 1 0)
                          (if wide 1 0) (if (plusp flat) 3 0)))
             (wasm-append-range body first cursor))
           (wasm-u32 1) (wasm-type :i64)
           (when bindings
             (setq *wasm-object-types* t)
             (wasm-u32 1) (wasm-type :i32)
             (wasm-u32 1) (wasm-type :object)
             (wasm-u32 (length bindings)) (wasm-type :i32)
             (wasm-u32 (length bindings)) (wasm-byte #x63) (wasm-u32 4)
             (loop for binding in bindings for i from (+ local 3) do
               (setf (third binding) i (fourth binding) (+ i (length bindings)))))
           (when maps (wasm-u32 1) (wasm-type :i32))
           (when extra-narrow (wasm-u32 1) (wasm-type :i32))
           (when wide (wasm-u32 1) (wasm-type :i64))
           (when (plusp flat)
             (wasm-u32 (* 3 flat)) (wasm-type :i32)
             (wasm-u32 flat) (wasm-byte #x63) (wasm-u32 6)
             (wasm-u32 flat) (wasm-byte #x63) (wasm-u32 5)
             (let ((next flat-base) (packed (+ flat-base (* 3 flat))))
               (dolist (binding bindings)
                 (when (fifth binding)
                   (setf (fifth binding) (list next packed (+ packed flat)))
                   (incf next 3) (incf packed)))))
           (dolist (event (native-pair-loop-polls ops
                            (stable-sort events #'< :key (lambda (entry) (native-op-start (first entry))))))
             (destructuring-bind (site kind &optional binding index call) event
               (when (and (eq kind :covered) binding)
                 (wasm-append-range body cursor (native-op-start binding))
                 (emit-native-epoch-poll local)
                 (setq cursor (native-op-start binding)))
               (wasm-append-range body cursor (native-op-start site))
               (setq cursor (native-op-end site))
               (case kind
                 (:local-sites (wasm-append binding) (setq cursor (native-op-start site)))
                 (:float-range (emit-native-float-range binding) (setq cursor (native-op-start site)))
                 (:float-step
                  (setf (gethash "p.debug" *wasm-import-counts*) t)
                  (emit-native-float-step binding index local wide-local site call body)
                  (setq cursor (native-op-end call)))
                 (:flow-step
                  (setf (gethash "p.debug" *wasm-import-counts*) t)
                  (emit-native-flow-step binding index local site call body)
                  (setq cursor (native-op-end call)))
                 (:arithmetic
                  (emit-native-loop-arithmetic binding index local (if (= index #x7e) wide-local narrow-local)
                                                site call body)
                  (setq cursor (native-op-end call)))
                 (:consp (emit-native-loop-consp-test site binding index call body)
                         (setq cursor (native-op-end call)))
                 (:apply (emit-native-prepaid-apply local site body))
                 (:map (emit-native-map-prefix binding map-local)
                       (setq cursor (native-op-start site)))
                 (:prefix (emit-native-loop-vector-prefix binding hint) (setq cursor (native-op-start site)))
                 (:aref (emit-native-flat-aref binding index local (eql (native-op-argument call) raw-read) call body hint)
                        (setq cursor (native-op-end call)))
                 (:access (emit-native-loop-vector-access binding index local
                            (eql (native-op-argument call) write) call body)
                          (setq cursor (native-op-end call)))
                 (:paired (emit-native-epoch-poll local t))
                 (:poll (emit-native-epoch-poll local)))))
           (wasm-append body cursor))
         (and pairs (+ flat-base (* 5 flat))))
         (+ hits covered))))))

(defun native-epoch-poll-bodies (bodies epoch-polling)
  (when (or (not epoch-polling) *wasm-debug* *compiler-bootstrapping*
            *wasm-fixed-call-emitter* *wasm-closed-worker-functions*
            (not (gethash "native-poll" *wasm-import-counts*)))
    (when (and *wasm-loop-call-vetoes* (gethash :prefer-float *wasm-loop-call-vetoes*))
      (throw 'native-multiple-result-fallback :retry-float-pairs))
    (return-from native-epoch-poll-bodies bodies))
  (let ((candidates (make-array (length bodies) :initial-element nil))
        (vetoes (make-array (length bodies) :initial-element nil))
        (hints (make-array (length bodies) :initial-element nil))
        (required (and *wasm-loop-call-vetoes* (gethash :prefer-float *wasm-loop-call-vetoes*)
                       (make-array (length bodies) :initial-element nil)))
        (operations (and *wasm-loop-call-vetoes*
                         (or (gethash "native-standard-call2" *wasm-import-counts*)
                             (gethash "native-ieee-binary" *wasm-import-counts*))
                         (loop for name in '(+ - *) for opcode in '(#x6a #x6b #x7e)
                               collect (list (native-canonical-builtin-code name) name opcode))))
        (poll (native-import-position "native-poll"))
        (read (native-import-position "native-svref"))
        (write (native-import-position "native-set-svref"))
        (site-fuel (and *wasm-location-builders* (gethash "native-site" *wasm-import-counts*)
                        (native-import-position "native-sites-valid") (list 1024)))
        (fuel 8192))
    (dolist (function *native-functions*)
      (let* ((source (or (gethash function *wasm-worker-origins*) function))
             (plan (gethash source *wasm-function-plans*))
             (policy (hir-function-optimization-policy source))
             (speed (logand policy 3))
             (space (logand 3 (ash policy -2)))
             (index (gethash function *native-function-indices*))
             (parameters (and plan (svref plan 20) (not (svref plan 4))
                              (plusp speed) (< space 3)
                              (length (first (native-result-signature function))))))
        ;; Body sharing can make more than one source own this executable.
        ;; All sources must permit a fixed call to be expanded here.
        (when (>= (ash policy -4) 3) (pushnew :ranges (aref vetoes index)))
        (when (and site-fuel (<= speed space)) (pushnew :compact (aref vetoes index)))
        (when (and required (eq (gethash source *wasm-loop-call-vetoes*) :prefer-float))
          (setf (aref required index) t))
        (when operations
          (dolist (name (gethash (hir-function-entry source) *wasm-loop-call-vetoes*))
            (pushnew name (aref vetoes index))))
        (when *wasm-loop-aref-hints*
          (let ((hint (gethash source *wasm-loop-aref-hints*)))
            (when hint
              (setf (aref hints index) (native-merge-aref-hints (aref hints index) hint)))))
        (setf (aref candidates index)
              (if (and parameters (or (null (aref candidates index))
                                      (eql parameters (aref candidates index))))
                  parameters
                  :ordinary))))
    (loop for body in bodies for parameters across candidates for veto across vetoes for hint across hints
          for i from 0 for trial = (and required (aref required i))
          collect
            (cond ((and (integerp parameters) (<= (length body) 4096 fuel))
                   (decf fuel (length body))
                   (multiple-value-bind (ops offset locals) (native-read-ops body)
                     (multiple-value-bind (new hits)
                         (native-epoch-poll-body body ops poll (+ parameters (- offset 2) locals) read write
                           (if veto (remove-if (lambda (item) (member (second item) veto)) operations)
                               operations)
                           (unless (eq hint :generic) hint) veto site-fuel)
                       (when (and trial
                                  (/= (or hits 0)
                                      (count-if (lambda (op)
                                                  (and (= (native-op-code op) #x10)
                                                       (eql (native-op-argument op)
                                                            (native-import-position "native-float-flow"))))
                                                ops)))
                         (throw 'native-multiple-result-fallback :retry-float-pairs))
                       new)))
                  (trial (throw 'native-multiple-result-fallback :retry-float-pairs))
                  (t body)))))

(defun record-native-checked-call-sites (decoded live used)
  ;; Count static sites in the surviving bodies before outlining can share
  ;; their code. Reuse the pruner's decoded references and import numbering.
  (let ((counters nil))
    (dolist (spec '(("native-compact-call" :optimization/compact-call :ordinary)
                    ("native-compact-call-captured" :optimization/compact-call :captured)
                    ("native-compact-tail" :optimization/compact-call :tail)
                    ("native-scalar-ingress" :optimization/scalar-argument-entry :five-slots)
                    ("native-keyword-position" :optimization/keyword-position-reuse :packet)))
      (let ((index (native-import-position (first spec))))
        (when (and index (aref used index))
          (push (list index (second spec) (third spec) 0) counters))))
    (when counters
      (loop for ops across decoded for retained across live when retained do
        (loop for op across ops when (member (native-op-code op) '(#x10 #x12)) do
          (let ((counter (assoc (native-op-argument op) counters)))
            (when counter (incf (fourth counter)))))))
    (dolist (counter counters)
      (when (plusp (fourth counter))
        (native-decision-statistic (second counter) (third counter) (fourth counter))))))

(defun native-redundant-return1 (body ops return1)
  ;; The caller established one value with all payload slots empty. Check
  ;; every surviving call, including fusions. A caught transfer could leave
  ;; the slots dirty, so even a possible TRY_TABLE byte vetoes this proof.
  ;; Keep straight projections intact for the loader's independent check.
  (let ((last (1- (length ops))))
    (when (and (<= 1 last 16) (<= (length body) 256))
      (let ((ret (aref ops last)))
        (and (eql (native-op-code ret) #x10) (eql (native-op-argument ret) return1)
             (= (native-op-end ret) (1- (length body)))
             (loop for i below last for op = (aref ops i) always
               (or (null (native-op-code op))
                   (and (eql (native-op-code op) #x10)
                        (native-value-effect (native-op-argument op)))))
             (not (find #x1f body)) ret)))))

(defun native-prune-module (bodies entries &optional (prune-functions t))
  ;; RemoveUnusedModuleElements after branch/DCE cleanup. No calls or closure
  ;; entries are renumbered until body sharing and function layout are final.
  (let* ((old-count (native-import-count)) (used (make-array old-count :initial-element nil))
         (mapping (make-array old-count))
         (decoded (coerce (mapcar (lambda (body) (native-read-ops body t)) bodies) 'vector))
         (live (make-array (length bodies) :initial-element nil))
         (functions (make-array (length live) :initial-element 0)) (function-count 0)
         (count-references (<= (length live) 8192))
         (return1 (native-import-position "native-return1")) (returns 0) (fuel 65536)
         (packets (and return1 count-references *wasm-direct-workers*
                       (not *wasm-debug*) (not *wasm-fixed-call-emitter*)
                       (not *wasm-closed-worker-functions*) (svref *native-import-layout* 4)
                       (<= 1 (hash-table-count *wasm-direct-workers*) 8192)
                       (gethash "native-return1" *wasm-import-counts*)
                       (make-array (length live) :initial-element nil)))

         (work (if prune-functions
                   (append (if entries (mapcar (lambda (entry) (gethash entry *native-function-indices*)) entries) '(0))
                     (loop for entry in (or entries (list (first *native-functions*)))
                           for worker = (and *wasm-direct-workers*
                                             (or (gethash entry *wasm-boxed-result-workers*)
                                                 (gethash entry *wasm-direct-workers*)))
                           when worker collect (gethash worker *native-function-indices*)))
                   (loop for i below (length bodies) collect i)))
         (imports nil) (next 0) (fused-p nil))
    ;; Ordinary fixed calls, including the packet adapter's tail transfer,
    ;; enter with cleared values. A local call can skip that setup, even
    ;; when it targets an alias of the same executable. Check all incoming
    ;; calls after coalescing. A failed worker rewrite ends in a local tail
    ;; call and cannot match the terminal RETURN1 below.
    (when packets
      (maphash (lambda (source worker)
                 (unless (or (gethash source *wasm-multiple-result-functions*)
                             (and *wasm-reference-workers* (gethash source *wasm-reference-workers*)))
                   (setf (aref packets (gethash worker *native-function-indices*))
                         (gethash source *native-function-indices*))))
               *wasm-direct-workers*))
    ;; The independent raw entries have loader edges from the packets that
    ;; can own them. Wasm exports and executable references root other code.
    (loop while work for index = (pop work) do
      (unless (aref live index)
        (setf (aref live index) t)
        (when (and packets (minusp (decf fuel (length (aref decoded index)))))
          (setq packets nil))
        (loop for op across (aref decoded index) do
          (when (member (native-op-code op) '(#x10 #x12 #xd2))
            (let ((target (native-op-argument op)))
              (if (< target old-count)
                  (progn (setf (aref used target) t)
                         (when (eql target return1) (incf returns)))
                  (let ((local (- target old-count)))
                    ;; REF.FUNC only supplies an attachment or identity.
                    (when (and packets (/= (native-op-code op) #xd2)
                               (not (and (= (native-op-code op) #x12)
                                         (eql index (aref packets local)))))
                      (setf (aref packets local) nil))
                    (when count-references (incf (aref functions local)))
                    (push local work))))))))
    (dotimes (i (length bodies))
      ;; Reuse the two liveness arrays. A live slot carries the number of
      ;; incoming executable references (zero for a root-only function),
      ;; while its function slot becomes the final compact ordinal.
      (when (aref live i)
        (setf (aref live i) (aref functions i) (aref functions i) function-count)
        (incf function-count)))
    (setq fused-p (native-fuse-runtime-calls bodies decoded live functions used entries))
    (when (native-fuse-vector-indices bodies decoded live functions used entries) (setq fused-p t))
    (when (and packets (plusp returns))
      (loop for body in bodies for ops across decoded for i from 0
            when (and (aref live i) (aref packets i)) do
              (let ((ret (native-redundant-return1 body ops return1)))
                (when ret
                  (setf (native-op-code ret) nil fused-p t)
                  (when (zerop (decf returns)) (setf (aref used return1) nil))))))
    (when *native-decision-statistics*
      (record-native-checked-call-sites decoded live used))
    ;; Preserve ABI order across modules for compression when every surviving
    ;; import index fits in one byte. Fusion pricing only depends on widths.
    ;; Otherwise give the short indices to frequently called imports.
    (let ((order (loop for i below old-count when (aref used i) collect i))
          (all-imports (svref *native-import-layout* 0)))
      (when (> (length order) 128)
        (setq order (stable-sort order #'>
                      :key (lambda (i) (gethash (first (aref all-imports i)) *wasm-import-counts* 0)))))
      (dolist (i order)
        (setf (aref mapping i) next) (incf next) (push (aref all-imports i) imports)))
    (when (< next old-count)
      (compiler-statistic :optimization/removed-imports nil (- old-count next)))
    (when (< function-count (length bodies))
      (compiler-statistic :optimization/removed-functions nil (- (length bodies) function-count)))
    (when (and (not fused-p) (= next old-count) (= function-count (length bodies))
               (loop for i below old-count always (= i (aref mapping i))))
      (return-from native-prune-module bodies))
    ;; The final import list is small and may have a different order. Final
    ;; checks and wrappers resolve their names and indices against this list.
    (setq *native-imports* (nreverse imports) *native-import-layout* nil)
    (dolist (function *native-functions*)
      (let ((old (gethash function *native-function-indices*)))
        (setf (gethash function *native-function-indices*) (and (aref live old) (aref functions old)))))
    (setq *wasm-referenced-functions*
      (remove-if-not (lambda (function) (gethash function *native-function-indices*)) *wasm-referenced-functions*))
    (loop for body in bodies for old from 0 when (aref live old) collect
      (let ((ops (aref decoded old)))
              (with-wasm-bytes
                (let ((cursor 0))
                 (loop for op across ops for code = (native-op-code op) do
                      (wasm-append-range body cursor (native-op-start op))
                      (when code
                        (let ((index (native-op-argument op)))
                          (wasm-byte code)
                          (wasm-u32 (if (< index old-count) (aref mapping index)
                                        (+ next (aref functions (- index old-count)))))))
                      (setq cursor (native-op-end op)))
                 (wasm-append body cursor)))))))

(defun native-type-roots (unit)
  (declare (type hir-unit unit))
  ;; Request only facts consumed by current lowering rules. Type propagation
  ;; itself remains independent of the backend and can infer an entire unit.
  (let ((roots nil))
    (dolist (function (hir-unit-functions unit))
      (dolist (block (hir-function-blocks function))
        (let ((end (hir-block-terminator block)))
          (when (eq (hir-instruction-opcode end) :branch)
            (push (first (hir-instruction-inputs end)) roots)))
        (dolist (instruction (hir-block-instructions block))
          (when (eq (hir-instruction-opcode instruction) :call)
            (let* ((inputs (hir-instruction-inputs instruction))
                   (name (native-scalar-call-name inputs)))
              (when (and name
                         (or (member name
                           '(1+ 1- + - * logand logior logxor lognot ash < > <= >= = /= eq eql zerop minusp plusp evenp oddp car first cdr rest endp rplaca rplacd length svref aref row-major-aref make-array make-string
                             (setf svref) (setf aref) (setf row-major-aref) (setf char)) :test #'equal)
                             (and (zerop (hir-instruction-safety-level instruction))
                                  (member name
                                    '(consp atom listp functionp simple-vector-p vectorp stringp symbolp integerp characterp null not)))))
                (dolist (input (cddr inputs)) (push input roots))
                ;; Return-only arithmetic results also need range facts for
                ;; choosing their boxed representation, even without a later
                ;; numeric consumer to request those facts.
                (when (member name
                              '(consp atom listp functionp simple-vector-p vectorp stringp symbolp integerp characterp null not eq eql = /= < <= > >=
                                1+ 1- + - * logand logior logxor lognot ash))
                  (push (hir-instruction-output instruction) roots))))))))
    roots))

(defun emit-native-module (unit &key entries (entry-tables t))
  "Return Wasm bytes and literals, without running application code.
ENTRY-TABLES permits compact entry tables for explicit ENTRIES; NIL retains
the named-entry format for hosts that translate individual Wasm workers."
  (declare (optimize (safety 3)))
  (compiler-list-length entries "native entry points")
  (ensure-compiler)
  (verify-hir unit)
  (verify-hir-code-operands unit)
  (verify-hir-code-dominance unit)
  (dolist (entry (or entries (list (first (hir-unit-functions unit)))))
    (unless (member entry (hir-unit-functions unit) :test #'eq)
      (compiler-input-fail "native entry point" entry "entry does not belong to this HIR unit"))
    ;; Bare entry factories receive no closure environment. Captured functions
    ;; must be constructed by a checked :CLOSURE with its complete operands.
    (when (hir-function-captures entry)
      (compiler-input-fail "native entry point" entry "entry requires a closure environment")))
  ;; A callback during file compilation can request a mutable module.
  (let ((*location-dictionary* nil))
    (emit-native-module-checked unit entries entry-tables)))

(defun native-entry-sections (entries direct-exports argument-usages entry-tables imported-globals)
  ;; Physical entry layout never changes the definitions or their order.
  ;; Named factories and small bundles use the same current entry convention.
  (let* ((offset (native-import-count))
         ;; Only the declarative segment is a set. Deduplicate shared bodies
         ;; and sort their final indices for compression across modules.
         (references
           (sort (remove-duplicates
                   (mapcar (lambda (function) (+ offset (gethash function *native-function-indices*)))
                           *wasm-referenced-functions*))
                 #'<))
         (scalar (loop for entry in (or entries (list (first *native-functions*))) for i from 0
                       for worker = (and *wasm-scalar-entries* (gethash entry *wasm-scalar-entries*))
                       when worker collect (cons (if entries (format nil "scalar-entry~D" i) "scalar-entry")
                                                (+ offset (gethash worker *native-function-indices*)))))
         (named
           (with-wasm-bytes
             (when argument-usages
               (wasm-section 6 (with-wasm-bytes
                 (wasm-u32 (length argument-usages))
                 (dolist (usage argument-usages)
                   (wasm-type :i32) (wasm-byte 0) (wasm-integer (second usage)) (wasm-byte #x0b)))))
             (wasm-section 7 (with-wasm-bytes
               (wasm-u32 (+ (if entries (length entries) 1) (length direct-exports)
                            (length argument-usages) (length scalar)))
               (if entries
                   (loop for entry in entries for index from 0 do
                     (wasm-name (format nil "entry~D" index)) (wasm-byte 0)
                     (wasm-u32 (+ offset (gethash entry *native-function-indices*))))
                   (progn (wasm-name "entry") (wasm-byte 0) (wasm-u32 offset)))
               (dolist (entry scalar)
                 (wasm-name (car entry)) (wasm-byte 0) (wasm-u32 (cdr entry)))
               (dolist (entry direct-exports)
                 (wasm-name (first entry)) (wasm-byte 0)
                 (wasm-u32 (+ offset (gethash (second entry) *native-function-indices*))))
               (loop for usage in argument-usages for i from 0 do
                 (wasm-name (first usage)) (wasm-byte 3)
                 (wasm-u32 (+ imported-globals i)))))
             (when references
               (wasm-section 9 (with-wasm-bytes
                 (wasm-u32 1) (wasm-u32 3) (wasm-byte 0) (wasm-u32 (length references))
                 (dolist (index references) (wasm-u32 index))))))))
    (unless (and entries entry-tables) (return-from native-entry-sections (values nil named)))
    (let* ((count (length entries)) (size (+ count (length direct-exports)))
           (table (with-wasm-bytes
                    (wasm-section 4 (with-wasm-bytes
                      (wasm-u32 1) (wasm-type :function) (wasm-byte 1)
                      (wasm-u32 size) (wasm-u32 size)))))
           (compact
             (with-wasm-bytes
               (wasm-section 7 (with-wasm-bytes
                 (wasm-u32 (1+ (length scalar)))
                 (wasm-name "entries") (wasm-byte 1) (wasm-u32 0)
                 (dolist (entry scalar)
                   (wasm-name (car entry)) (wasm-byte 0) (wasm-u32 (cdr entry)))))
               (wasm-section 9 (with-wasm-bytes
                 (wasm-u32 (if references 2 1))
                 (wasm-u32 0) (wasm-byte #x41) (wasm-s32 0) (wasm-byte #x0b) (wasm-u32 size)
                 (dolist (entry entries) (wasm-u32 (+ offset (gethash entry *native-function-indices*))))
                 (dolist (entry direct-exports)
                   (wasm-u32 (+ offset (gethash (second entry) *native-function-indices*))))
                 (when references
                   (wasm-u32 3) (wasm-byte 0) (wasm-u32 (length references))
                   (dolist (index references) (wasm-u32 index)))))
               ;; Version 2: count, mode, then one unsigned LEB128 descriptor
               ;; per entry in mode 1. Zero means no direct worker; otherwise
               ;; low five bits are arity+1 and high bits are usage-mask+1.
               (wasm-section 0 (with-wasm-bytes
                 (wasm-name "miricl.entries") (wasm-u32 2) (wasm-u32 count)
                 (wasm-byte (if direct-exports 1 0))
                 (when direct-exports
                   (let ((descriptors (make-array count :initial-element 0)))
                     (dolist (entry direct-exports)
                       (setf (aref descriptors (fifth entry))
                             (+ (1+ (third entry)) (if (fourth entry) (ash (1+ (fourth entry)) 5) 0))))
                     (loop for descriptor across descriptors do (wasm-u32 descriptor)))))))))
      (if (< (+ (length table) (length compact)) (length named))
          (values table compact) (values nil named)))))

(defun emit-native-module-checked (unit entries &optional (entry-tables t) named-recursion sealed loop-planning owned-spines)
  ;; :RANGES uses bounded work grants in structured HIR loops. T also
  ;; enables the later epoch rewrite, its call vetoes and split pricing.
  (let* ((epoch-polling (eq loop-planning t))
         (*wasm-range-planning* loop-planning)
         (*wasm-owned-graph-spines* owned-spines)
         (*wasm-prefer-float-loops* (and epoch-polling (not *compiler-bootstrapping*)
                                        (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)))
         (*wasm-reference-enabled* *wasm-reference-enabled*)
         (*wasm-native-multiple-results* *wasm-native-multiple-results*)
         (*wasm-declared-integer-guards* *wasm-declared-integer-guards*))
    (loop
      (let ((result (catch 'native-multiple-result-fallback
                      (multiple-value-list
                        (emit-native-module-with-results unit entries entry-tables named-recursion sealed epoch-polling)))))
        (case (if (consp result) (car result) result)
          (:retry (setq *wasm-native-multiple-results* nil))
          (:retry-reference (setq *wasm-reference-enabled* nil))
          (:retry-float-pairs (setq *wasm-prefer-float-loops* nil))
          (:retry-named-recursion
           (compiler-statistic :planning/named-recursion-retry)
           (setq named-recursion nil))
          (:retry-declared-integer-guards
           (compiler-statistic :proof/declared-integer-guard :emission-retry)
           (setq *wasm-declared-integer-guards* nil))
          (otherwise (return (values-list result))))))))

(defun native-outline-bodies (bodies)
  ;; Final function/import numbers are stable here. Helpers stay private and
  ;; cannot alter a closure's literal bank, checked entry or tail-call ABI.
  ;; The runtime kernel adapter translates one worker at a time; its complete
  ;; linked image uses the same pass through OUTLINE-WASM-MODULE instead.
  (let* ((count (length bodies)) (body-signatures (make-array count :initial-element '((:object :object) :object)))
         (eligible (make-array count :initial-element nil)) (records nil)
         (full-search *outlining-compiler-payload*)
         ;; The compiler is outlined again after linking with the runtime.
         ;; Small local wins there can displace larger cross-module ones.
         (*native-outlining-minimum-saving*
           (if *outlining-compiler-payload* 512 *native-outlining-minimum-saving*)))
    (dolist (function *native-functions*)
      (let ((index (gethash function *native-function-indices*)))
        (when index
          (setf (aref body-signatures index) (native-result-signature function))
          ;; Coalesced bodies satisfy every caller's most restrictive policy.
          (let ((previous (aref eligible index))
                (policy (if (or (>= (hir-function-debug-level function) 2)

                                (and *wasm-named-recursion* *wasm-scoped-call-functions*
                                     (let ((source (car *wasm-named-recursion*)))
                                       (and (gethash source *wasm-scoped-call-functions*)
                                            (or (eq source function)
                                                (eq function (gethash source *wasm-direct-workers*)))))))
                            0
                            (hir-function-optimization-policy function))))
            (setf (aref eligible index)
              (if previous
                  (+ (max (logand previous 3) (logand policy 3))
                     (* 4 (min (logand 3 (ash previous -2)) (logand 3 (ash policy -2))))
                     (* 16 (max (ash previous -4) (ash policy -4))))
                  policy))))))
    ;; Small interactive modules rarely repay the search. At the default
    ;; policy, scan large modules once for long straight-line regions.
    ;; Record admission for the linker after combining every owner's veto.
    (dotimes (index count)
      (let* ((policy (or (aref eligible index) 0))
             (space (logand 3 (ash policy -2))))
        (setf (aref eligible index)
              (cond ((= space 3) (setq full-search t) policy)
                    ((or (and *outlining-compiler-payload* (plusp space)
                              (<= (logand policy 3) space))
                         (and (>= count 64) (= space 2) (< (logand policy 3) space)
                              (< (ash policy -4) 2)))
                     (logior policy 12))
                    (t 0)))))
    ;; These bodies and their permitted incoming edges are authenticated after
    ;; outlining. Do not move an ingress check or private call into a shared
    ;; helper, including when another source shares the same body index.
    (when (and *wasm-reference-workers* (plusp (hash-table-count *wasm-reference-workers*)))
      (dolist (function *native-functions*)
        (let ((index (gethash function *native-function-indices*))
              (origin (or (gethash function *wasm-worker-origins*) function)))
          (when (and index (or (gethash origin *wasm-reference-workers*)
                               (gethash origin *wasm-reference-sites*)))
            (setf (aref eligible index) 0)))))
    (when (or *wasm-debug* *wasm-closed-worker-functions*
              (not (plusp *native-outlining-budget*)) (< count 2)
              (not (some #'plusp eligible)))
      (return-from native-outline-bodies (values bodies nil eligible)))
    (labels ((raw (type) (list (ecase type (:object #x6f) (:eqref #x6d) (:i32 #x7f) (:i64 #x7e) (:i31 #x6c) (:function #x70))))
             (signature (signature)
               (list (mapcar #'raw (first signature))
                     (mapcar #'raw (if (listp (second signature)) (second signature) (list (second signature))))))
             (native-type (bytes) (ecase (first bytes) (#x6f :object) (#x6d :eqref) (#x7f :i32) (#x7e :i64) (#x6c :i31) (#x70 :function))))
      (loop for body in bodies for i from 0 do
        (let* ((parameters (first (aref body-signatures i))) (types (mapcar #'raw parameters))
               (position 0) (groups nil))
          (multiple-value-setq (groups position) (native-read-uleb body position))
          (dotimes (group groups)
            (multiple-value-bind (size next) (native-read-uleb body position)
              (setq position (native-local-type-end body next))
              ;; This application outliner exposes only scalar ABI types in
              ;; helper signatures. Typed GC snapshots stay in their owner.
              (when (> (- position next) 1) (setf (aref eligible i) 0))
              (setq types (append types (make-list size :initial-element (list (aref body next)))))))
          ;; The pass copies excluded bodies verbatim. Their signatures
          ;; still describe the stack effects of calls from eligible code.
          (push (if (zerop (aref eligible i)) (list body)
                    (list body (native-read-ops body) (coerce types 'vector) nil))
                records)))
      (multiple-value-bind (replacements helpers)
          (native-outline-code (coerce (nreverse records) 'vector)
            (map 'vector #'signature (append (mapcar #'cdr *native-imports*) (coerce body-signatures 'list))) eligible
            (if full-search *native-outlining-budget* (min 500000 *native-outlining-budget*))
            (when *wasm-location-builders*
              (remove nil (list (native-import-position "native-site")
                                (native-import-position "native-debug-close"))))
            (not full-search))
        (when helpers
          (compiler-statistic :optimization/outlined-region nil (length helpers)))
        (let ((output (append replacements (mapcar #'first helpers))))
          (when *native-decision-statistics*
            (let ((*compilation-statistics* *native-decision-statistics*))
              (compiler-size-statistic (:size-input/wasm-outlining :size-output/wasm-outlining :size-units/wasm-outlining)
                (reduce #'+ bodies :key #'length) (reduce #'+ output :key #'length))))
          (values output
                (mapcar (lambda (helper) (list (mapcar #'native-type (second helper)) (mapcar #'native-type (third helper)))) helpers)
                (concatenate 'vector eligible (make-array (length helpers) :initial-element 0))))))))

(defun native-reference-edges-valid-p (bodies direct-exports entries)
  ;; Coalescing can share identical private leaves and adapters. Audit using
  ;; final indices, including code introduced by the outliner. No first-class
  ;; entry or exported slot may expose the unboxed signature.
  (let ((private (make-hash-table :test 'eql)) (allowed (make-hash-table :test 'eql))
        (code (coerce bodies 'vector))
        (*wasm-current-function* nil) (*wasm-import-counts* nil) (*wasm-function-relocations* (make-hash-table :test 'eq)))
    (labels ((index (function) (gethash function *native-function-indices*))
             (check-wrapper (source)
               (let ((packet (index source)) (worker (or (gethash source *wasm-boxed-result-workers*)
                                                        (gethash source *wasm-direct-workers*))))
                 (when (and packet worker)
                   (unless (and (index worker)
                                (assoc "native-ingress-arguments" *native-imports* :test #'equal)
                                (native-packet-imports-p (native-fixed-arity source))
                                (equalp (aref code packet) (native-direct-wrapper source worker)))
                     (return-from native-reference-edges-valid-p nil))))))
      (maphash (lambda (source plan)
                 (when (eq source (gethash (first plan) *wasm-worker-origins*))
                   (let* ((leaf (first plan)) (frame (fourth plan)) (direct (gethash source *wasm-direct-workers*))
                          (leaf-index (index leaf)) (frame-index (index frame)) (adapter (index direct)))
                     (dolist (worker (list leaf frame direct))
                       (when (and worker (index worker))
                         (unless (equalp (aref code (index worker)) (native-reference-body plan source worker))
                           (return-from native-reference-edges-valid-p nil))))
                     (when leaf-index
                       (setf (gethash leaf-index private) t)
                       (when adapter (pushnew leaf-index (gethash adapter allowed))))
                     (when frame-index
                       (setf (gethash frame-index private) t)
                       (pushnew leaf-index (gethash frame-index allowed)))
                     (check-wrapper source))))
               *wasm-reference-workers*)
      (maphash (lambda (site plan)
                 (if (eq plan t) (check-wrapper site)
                     (let* ((owner (hir-value-owner (hir-instruction-output site)))
                            (target (index (or (fourth plan) (first plan)))))
                       (when target
                         (dolist (body (list owner (gethash owner *wasm-direct-workers*)))
                           (let ((caller (index body)))
                             (when caller (pushnew target (gethash caller allowed)))))))))
               *wasm-reference-sites*))
    (labels ((private-p (function)
               (gethash (gethash function *native-function-indices*) private)))
      (and (not (some #'private-p (or entries (list (first *native-functions*)))))
           (not (some (lambda (export) (private-p (second export))) direct-exports))
           (not (some #'private-p *wasm-referenced-functions*))
           (loop with imports = (native-import-count) for body across code for caller from 0 always
             (loop for op across (native-read-ops body t)
                   for target = (- (native-op-argument op) imports)
                   always (or (not (gethash target private))
                              (and (= (native-op-code op) #x10) (member target (gethash caller allowed))))))))))

(defun native-named-worker-protocol-p (body target sites)
  ;; Check the final lowering plan after any singleton replan. Primary
  ;; demand permits discarding secondary values only at that observation.
  (let ((tail 0) (scalar 0) (groups 0) (state nil) (nested 0) (saved nil) (depth nil)
        (ops (native-read-ops body)) (cursor 0)
        (single (svref (gethash (car *wasm-named-recursion*) *wasm-function-plans*) 8))
        (enter (native-import-position "native-frame-enter"))
        (leave (native-import-position "native-frame-leave"))
        (capture (native-import-position "native-frame-captured"))
        (replace-frame (native-import-position "native-tail-enter")))
    (maphash (lambda (reference site)
               (declare (ignore reference))
               (cond ((eq (cdr site) :tail) (incf tail))
                     ((native-value-slot single (hir-instruction-output (car site))) (incf scalar))
                     (t (incf groups)))) sites)
    (labels ((check (ok) (unless ok (return-from native-named-worker-protocol-p nil)))
             (next ()
               (check (< cursor (length ops)))
               (prog1 (aref ops cursor) (incf cursor)))
             (expect (code &optional (argument nil supplied))
               (let ((op (next)))
                 (check (and (= code (native-op-code op))
                             (or (not supplied) (eql argument (native-op-argument op)))))
                 (native-op-argument op))))
      (loop while (< cursor (length ops)) do
        (let* ((op (next)) (code (native-op-code op)) (arg (native-op-argument op)))
          (cond
            ((and (= code #x10) (eql arg enter))
             (check (null state))
             (setq saved (expect #x21) depth (expect #x21))
             (expect #x02) (expect #x02)
             (check (native-transfer-catch-p body (next)))
             (setq state :try))
            ((and (= code #x10) (eql arg target))
             ;; No observation between a direct call and its collector.
             ;; Both leaves use the same locals, and the normal branch must
             ;; skip the transfer handler without another possible transfer.
             (check (and (eq state :try) (zerop nested)))
             (expect #x20 depth) (expect #x20 saved)
             (let* ((result (next)) (mode (native-op-argument result)))
               (cond ((= (native-op-code result) #x41)
                      (case mode (1 (decf scalar)) (2 (decf groups)) (otherwise (check nil)))
                      (expect #x10 leave))
                     (t (check (and (= (native-op-code result) #x10) (eql mode capture)))
                        (decf groups)
                        (dotimes (i 5) (check (member (native-op-code (next)) '(#x21 #x1a)))))))
             (expect #x0c 2) (expect #x0b) (expect #x0b)
             (expect #xd0) (expect #x20 depth) (expect #x20 saved)
             (expect #x41 0) (expect #x10 leave) (expect #x1a) (expect #x08 0) (expect #x0b)
             (setq state nil))
            ((and (= code #x10) (eql arg replace-frame))
             (check (null state)) (setq state :tail))
            ((and (= code #x12) (eql arg target))
             (check (eq state :tail)) (decf tail) (setq state nil))
            ((or (member code '(#x1f #x08))
                 (and (= code #x10) (or (eql arg leave) (eql arg capture))))
             (check nil))
            ((eq state :try)
             (case code
               ((#x02 #x03 #x04) (incf nested))
               (#x0b (check (plusp nested)) (decf nested)))))))
      (and (null state) (zerop scalar) (zerop groups) (zerop tail)))))

(defun native-named-worker-edges-valid-p (bodies function direct-exports entries)
  ;; The named source path publishes one root with one literal bank. Check the
  ;; final generic adapter, direct descriptor, and all incoming references.
  (let ((sites (native-plan-named-call-sites function (gethash function *wasm-function-plans*))))
    (unless sites (return-from native-named-worker-edges-valid-p t))
    (let* ((worker (gethash function *wasm-direct-workers*))
           (index (gethash worker *native-function-indices*))
           (arity (gethash function *wasm-scoped-call-functions*))
           (descriptor (first direct-exports))
           (imports (native-import-count))
           (*wasm-shared-entries* (> (hash-table-count *wasm-direct-workers*) 1))
           (fuel 65536))
      (unless (and (null entries) (eq function (first *native-functions*))
                   (eql (gethash function *native-function-indices*) 0)
                   index (plusp index)
                   (null (cdr direct-exports)) (eq (second descriptor) worker)
                   (eql (third descriptor) arity) (eql (fifth descriptor) 0)
                   (equal (native-result-signature worker)
                          (list (make-list (1+ (native-worker-width arity)) :initial-element :object) :object))
                   (if *wasm-shared-entries*
                       (assoc "native-shared-entry" *native-imports* :test #'equal)
                       (native-packet-imports-p arity))
                   (let ((*wasm-import-counts* nil) (*wasm-function-relocations* (make-hash-table :test 'eq)))
                     (equalp (first bodies) (native-direct-wrapper function worker))))
        (return-from native-named-worker-edges-valid-p nil))
      (dolist (other *native-functions*)
        (unless (or (eq other function) (eq other worker))
          (when (member (gethash other *native-function-indices*) (list 0 index))
            (return-from native-named-worker-edges-valid-p nil))))
      (loop for body in (rest bodies) for i from 1 do
        (when (minusp (decf fuel (length body)))
          (return-from native-named-worker-edges-valid-p nil))
        (loop for op across (native-read-ops body t) for target = (native-op-argument op) do
          ;; A declarative element entry is harmless. An actual REF.FUNC
          ;; would let another code path choose the closure context.
          (when (or (= target imports)
                    (and (= target (+ imports index))
                         (or (/= i index) (= (native-op-code op) #xd2))))
            (return-from native-named-worker-edges-valid-p nil))))
      (if *wasm-resume-worker*
          (equalp (cdr *wasm-resume-worker*) (native-resume-signature (nth index bodies)))
          (native-named-worker-protocol-p (nth index bodies) (+ imports index) sites)))))

(defun native-location-builders (functions)
  ;; A site does not change DEBUG or any lowering policy.
  ;; In particular, keep the same tail decisions, workers and frame elision.
  (let ((table nil))
    (dolist (function functions table)
      (let ((check (first (hir-block-instructions (hir-function-entry function)))))
        (when (or (and check (hir-location-p (hir-instruction-origin check)))
                  (and (or *hir-transient-locations* (plusp (hir-function-debug-level function)))
                       (some (lambda (block)
                               (some (lambda (op) (hir-location-p (hir-instruction-origin op)))
                                     (hir-block-instructions block)))
                             (hir-function-blocks function))))
          (unless table (setq table (make-hash-table :test 'eq)))
          (setf (gethash function table) t))))))

(defun native-location-immediate (ops i site)
  ;; Check the actual relocated import and both operands. Every marked
  ;; packet and worker takes its owning closure in local zero.
  (when (and site (>= i 2) (= (native-op-code (aref ops i)) #x10)
             (eql (native-op-argument (aref ops i)) site)
             (= (native-op-code (aref ops (- i 2))) #x20)
             (eql (native-op-argument (aref ops (- i 2))) 0)
             (= (native-op-code (aref ops (1- i))) #x41))
    (native-op-argument (aref ops (1- i)))))

(defun native-body-locations (body site close owners)
  ;; Decode each final body once, including parents that retain no sites.
  ;; A discarded closure can still share a live packet or worker. Only
  ;; entries and surviving DEBUG-CLOSE calls own source ordinals.
  (let ((ops (native-read-ops body)) (markers nil))
    (loop for op across ops for i from 0
          when (member (native-op-code op) '(#x10 #x12)) do
      (let ((target (native-op-argument op)))
        (when (or (eql target site) (eql target close))
          (let ((id (native-location-immediate ops i target)))
            (unless (and id (<= 0 id))
              (hir-code-error i "native site lacks its owner or a constant marker"))
            (cond ((eql target close)
                   (unless (< id (length owners))
                     (hir-code-error id "native closure ordinal outside function table"))
                   (setf (svref owners id) t))
                  ((plusp id) (push id markers)))))))
    markers))

(defun native-final-location-map (function builder markers dictionary)
  ;; Parameter rewrites move the original operations into a private worker.
  ;; If a rewrite declines, the packet still owns the body. Coalesced bodies
  ;; keep a separate table per closure ordinal, like their literal banks.
  (when (and (consp builder) (car builder))
    (dolist (candidate (list (gethash function *wasm-direct-workers*)
                             (gethash function *wasm-scalar-entries*) function))
      (let ((index (and candidate (gethash candidate *native-function-indices*))))
        (when (and index (svref markers index))
          (let ((live (make-array (length (cdr builder)) :initial-element nil)))
            (dolist (number (svref markers index))
              (unless (<= number (length live))
                (hir-code-error number "native site outside final location map"))
              (setf (svref live (1- number)) t))
            ;; A worker receives the packet's closure as its first
            ;; operand. The installed entry owns the map, even when
            ;; its markers execute in that worker.
            (return (finish-location-map builder
                      (+ (native-import-count) (or (gethash function *native-function-indices*) index))
                      dictionary live))))))))

(defun native-debug-descriptor (bytes entries bodies)
  (when (or *wasm-debug* *wasm-location-builders*)
    (let* ((count (length *native-functions*))
           (indices (make-array count :initial-element nil))
           (site (and *wasm-location-builders* (native-import-position "native-site")))
           (maps (and site (make-array count :initial-element nil)))
           (dictionary (and site (or *location-dictionary* (make-hash-table :test 'equal))))
           (ordinals (map 'vector (lambda (entry) (position entry *native-functions* :test #'eq)) entries))
           (owners (make-array count :initial-element nil))
           (close (native-import-position "native-debug-close"))
           (markers (and (or site close)
                         (map 'simple-vector (lambda (body) (native-body-locations body site close owners)) bodies))))
      (if entries
          (loop for id across ordinals do (setf (svref owners id) t))
          (setf (svref owners 0) t))
      (loop for function in *native-functions* for i from 0
            for index = (gethash function *native-function-indices*)
            when (svref owners i) do
        (when (and index (>= (hir-function-debug-level function) 2))
          (setf (svref indices i) (+ (native-import-count) index)))
        (when maps
          (setf (svref maps i)
                (native-final-location-map function (gethash function *wasm-location-builders*)
                                           markers dictionary))))
      ;; Authenticate every map against executable bytes. Only a non-NIL
      ;; listing index permits DISASSEMBLE, independently of this check.
      (cond ((and maps (some #'identity maps))
             (vector bytes indices ordinals maps))
            (*wasm-debug* (vector bytes indices ordinals nil))))))

(defun emit-native-module-with-results (unit entries entry-tables named-recursion sealed-unit epoch-polling)
  "Emit a verified unit. Internal callers must retain ownership until emission."
  (declare (type hir-unit unit) (type list entries))
  (let* (;; Final worker validation can retry after planning and batching.
         (*native-decision-statistics*
           (and *compilation-statistics* (make-hash-table :test 'equal)))
         (*native-integer-arithmetic-emissions*
           (and *native-decision-statistics* (make-hash-table :test 'eq)))
         (*native-tail-decisions* (and *native-decision-statistics* (make-hash-table :test 'eq)))
         (*wasm-named-recursion* named-recursion)
         (*wasm-named-single-result* nil)
         (*wasm-resume-worker* nil)
         (*wasm-resume-sites* nil)
         (*wasm-named-call-plan* nil)
         (*wasm-literals* (make-array 16 :adjustable t :fill-pointer 0))
         (*wasm-literal-index* (make-hash-table :test 'eq))
         (*wasm-literal-groups* (and entries (native-literal-groups entries)))
         (*native-functions* (hir-unit-functions unit))
         (*wasm-optimization-barriers* (hir-optimization-barriers unit))
         (factory (first *native-functions*))
         (*wasm-debug* (some (lambda (function) (>= (hir-function-debug-level function) 2)) *native-functions*))
         (*wasm-location-builders* (native-location-builders *native-functions*))
         (*wasm-debug-closures*
           (or *wasm-debug*
               (and *wasm-location-builders*
                    (some (lambda (f) (gethash f *wasm-location-builders*)) (cdr *native-functions*)))))
         (sealed (and (eq sealed-unit unit) (not *wasm-debug*)
                      (or (not *compiler-bootstrapping*) (eq unit *wasm-reference-image-unit*))
                      (not *wasm-closed-worker-functions*) (not *wasm-fixed-call-emitter*)))
         (primary-flow (multiple-value-list
                         (hir-primary-result-sources unit *wasm-optimization-barriers* (and sealed factory))))
         ;; A large sealed unit may exceed the general forwarding budget.
         ;; Audit only executable lexical cell initializers in that case.
         ;; These edges justify ordinary call transport, never direct calls.
         (*wasm-lexical-call-sources*
           (when (and sealed (null (first primary-flow)))
             (let ((sources (make-hash-table :test 'eq)))
               (when (hir-local-callee-flow unit *wasm-optimization-barriers* sources factory 2097152)
                 sources))))
         (certificates (second primary-flow))
         (certificates (and certificates (plusp (hash-table-count certificates)) certificates))
         (analysis-entries (or entries (list factory)))
         (*wasm-result-callees* (hir-primary-result-facts unit (first primary-flow) #'hir-result-callee))
         (*hir-standard-operations* (hir-primary-result-facts unit (first primary-flow) #'hir-standard-operation-leaf))
         ;; These roots come directly from validated instruction operands.
         (type-analysis (multiple-value-list
                         (infer-hir-types-checked unit (native-type-roots unit) t analysis-entries nil
                           *wasm-result-callees* *hir-standard-operations* nil certificates
                           *wasm-optimization-barriers*)))
         (*wasm-inferred-types* (first type-analysis))
         (*wasm-type-guards* (second type-analysis))
         (*wasm-function-plans* (make-hash-table :test 'eq))
         (*wasm-argument-usages* (make-hash-table :test 'eq))
         (*wasm-primary-functions* nil)
         ;; The host runtime linker currently accepts only single-result
         ;; workers. Its explicit closed-worker contract retains that lowering.
         (*wasm-local-result-arities*
           (and *wasm-native-multiple-results* (not *wasm-closed-worker-functions*)
                (not *compiler-bootstrapping*)
                (hir-result-arities-checked unit *wasm-result-callees* *hir-standard-operations*
                                           *wasm-debug*)))
         ;; A debug module can transfer explicit VALUES through local joins.
         ;; Call capture, worker signatures and counted returns keep their own ABI.
         (*wasm-result-arities* (unless *wasm-debug* *wasm-local-result-arities*))
         (*wasm-multiple-result-functions* (make-hash-table :test 'eq))
         (*wasm-frameless-multiple-functions* (make-hash-table :test 'eq))
         (*wasm-boxed-result-workers* (make-hash-table :test 'eq))
         (*wasm-local-call-functions* nil)
         (*wasm-scoped-call-functions* nil)
         (scalar (multiple-value-list (native-scalar-workers *native-functions*)))
         (*wasm-scalar-entries* (first scalar)) (*wasm-scalar-origins* (second scalar))
         (direct (multiple-value-list (native-direct-workers *native-functions*)))
         (*wasm-direct-workers* (first direct)) (*wasm-worker-origins* (second direct))
         (*native-functions* (append *native-functions* (third direct) (third scalar)))
         (*native-function-indices* (native-function-indices *native-functions*))
         (*native-imports* *native-imports*)
         (*native-import-layout* (native-import-layout))
         (*native-call-stack-effects*
           (concatenate 'simple-vector
             (svref *native-import-layout* 2)
             (mapcar (lambda (function)
                       (let ((source (gethash function *wasm-worker-origins*)))
                         (cond (source (+ 3 (* 2 (native-worker-width (native-fixed-arity source)))))
                               ((gethash function *wasm-scalar-origins*) (+ 1 (* 2 (+ 2 +native-scalar-width+))))
                               (t 5))))
                     *native-functions*)))
         (*wasm-function-relocations* (make-hash-table :test 'eq))
         (*wasm-import-counts* (make-hash-table :test 'equal))
         (*native-scalar-stack-effects* nil)
         (*wasm-referenced-functions* nil)
         (*wasm-object-types* nil) (*wasm-exceptions* nil))
    (let ((*wasm-inline-vector-calls* (make-hash-table :test 'eq))

          (*wasm-literal-byte-extract-owners* nil)

          (*wasm-checked-integer-copies* nil)
          (*wasm-checked-integer-consumers* nil)
          (*wasm-inline-simple-calls* (make-hash-table :test 'eq))
          (*wasm-snapshot-mask-functions*
            (unless (or *wasm-fixed-call-emitter* *wasm-closed-worker-functions*)
              (make-hash-table :test 'eq)))
          (*wasm-dynamic-rests* nil)
          (*wasm-proven-integer-arithmetic* (make-hash-table :test 'eq))
          (*wasm-proven-cell-types* nil)
          (*wasm-proven-integer-operands* nil)
          (*wasm-cons-forward-blocks* (make-hash-table :test 'eq))
          (*wasm-inline-references* (make-hash-table :test 'eq)))
    (native-plan-inline-vectors unit)
    (native-plan-inline-simple unit (and certificates analysis-entries) certificates)
    (setq *wasm-dynamic-rests* (native-plan-dynamic-rests unit))
    (native-keep-shared-references unit)
    (setq *wasm-primary-functions* (native-primary-functions unit analysis-entries))
    (when *wasm-primary-functions*
      (maphash (lambda (function present)
                 (declare (ignore present))
                 (remhash function *wasm-function-plans*))
               *wasm-primary-functions*))
    (native-plan-argument-usages unit)
    (when *wasm-result-arities*
     (let ((used (make-hash-table :test 'eq)))
      (dolist (function (hir-unit-functions unit))
        (dolist (block (hir-function-blocks function))
          (dolist (instruction (hir-block-instructions block))
            (when (eq (hir-instruction-opcode instruction) :call)
              (let* ((inputs (hir-instruction-inputs instruction))
                     (target (hir-result-callee (second inputs) *wasm-result-callees*)))
                (when (and target (eql (- (length inputs) 2) (native-fixed-arity target)))
                  (setf (gethash target used) t)))))))
      (setq *wasm-frameless-multiple-functions* (native-multiple-result-functions unit used)
            *wasm-multiple-result-functions*
            (native-multiple-result-bodies unit *wasm-frameless-multiple-functions*))
      (dolist (function (hir-unit-functions unit))
        (let ((count (gethash function *wasm-multiple-result-functions*)))
          (when count
            (setf (svref *native-call-stack-effects*
                    (+ (native-import-count)
                       (gethash (gethash function *wasm-direct-workers*) *native-function-indices*)))
                  (cons (1+ (native-worker-width (native-fixed-arity function))) count))
            (let ((adapter (copy-seq function)))
              (setf (gethash function *wasm-boxed-result-workers*) adapter
                    (gethash adapter *wasm-worker-origins*) function)
              (setq *native-functions* (append *native-functions* (list adapter))
                    *native-call-stack-effects* (concatenate 'simple-vector *native-call-stack-effects*
                      (vector (native-signature-stack-effect (native-result-signature adapter))))))))))
      (setq *native-function-indices* (native-function-indices *native-functions*)))
    (setq *wasm-local-call-functions* (native-local-call-functions unit))
    (setq *wasm-scoped-call-functions* (native-scoped-call-functions unit))
    (when (and named-recursion *wasm-result-arities* *wasm-scoped-call-functions*)
      (let* ((function (car named-recursion))
             (plan (gethash function *wasm-function-plans*))
             (sites (and plan (native-plan-named-call-sites function plan))))
        (when (and sites (native-named-single-result-p function sites))
          (compiler-statistic :proof/named-single-result)
          ;; Replan cardinality and its dependent stores as one unit. The
          ;; worker-rewrite retry drops both the proof and call substitutions.
          (setq *wasm-named-single-result* sites)
          (remhash function *wasm-function-plans*))))
    ;; Local sizing, body sharing and import relocation operate on the first
    ;; emitted bodies. Discovering imports no longer requires a throwaway
    ;; emission of every instruction and literal in the application.
    (let* (;; Record only actually emitted primary calls. Keep speculative
         ;; planning bounded and independent of incompatible worker protocols.
         (*wasm-reference-candidates*
           (and *wasm-reference-enabled*
                (not *wasm-debug*)
                (not *wasm-fixed-call-emitter*) (not *wasm-closed-worker-functions*)
                (not named-recursion)
                (cond ((eq unit *wasm-reference-image-unit*) (list 4096))
                      ((and (not *compiler-bootstrapping*) *wasm-result-arities*
                            (or *wasm-local-call-functions* *wasm-scoped-call-functions*)
                            (<= (length *native-functions*) 512)
                            (<= (loop for f in (hir-unit-functions unit) sum (hir-function-value-count f)) 16384))
                       (list t)))))
         (*wasm-reference-sources* (first primary-flow))
         (*wasm-reference-sites* (and *wasm-reference-candidates* (make-hash-table :test 'eq)))
         (*wasm-reference-workers* (and *wasm-reference-candidates* (make-hash-table :test 'eq)))
         (*wasm-loop-call-vetoes* (and epoch-polling (not *compiler-bootstrapping*) (make-hash-table)))
         (*wasm-loop-aref-hints* (and *wasm-loop-call-vetoes* (make-hash-table :test 'eq)))
         (bodies (emit-native-bodies entries))
         (bodies (native-mask-checkpoint-bodies bodies))
         (bodies (native-prune-module (native-epoch-poll-bodies bodies epoch-polling) entries))
         (imported-globals (if (assoc "native-poll-token" *native-imports* :test #'equal)
                               (if (gethash "p.debug" *wasm-import-counts*) 3 2) 0))
         (outlining (multiple-value-list (native-outline-bodies bodies)))
         (outline-signatures (second outlining))
         (outline-policies (third outlining))
         (bodies (first outlining))
         (ordinary-body-count (length bodies))
         (direct-exports
           (loop for entry in (or entries (list (first *native-functions*))) for i from 0
                 for worker = (or (gethash entry *wasm-boxed-result-workers*) (gethash entry *wasm-direct-workers*))
                 when (and worker (gethash worker *native-function-indices*))
                 collect (list (format nil "direct-~A-~D" (if entries (format nil "entry~D" i) "entry")
                                      (native-fixed-arity entry)) worker (native-fixed-arity entry)
                               (native-argument-usage entry) i)))
         (argument-usages
           (loop for entry in direct-exports when (fourth entry)
                 collect (list (format nil "argument-usage-~A"
                                       (if entries (format nil "entry~D" (fifth entry)) "entry")) (fourth entry))))
         (entry-sections
           (progn
             (when (and named-recursion *wasm-scoped-call-functions*
                        (gethash (car named-recursion) *wasm-scoped-call-functions*)
                        (not (native-named-worker-edges-valid-p bodies (car named-recursion) direct-exports entries)))
               (throw 'native-multiple-result-fallback :retry-named-recursion))
             (when (and *wasm-reference-workers* (plusp (hash-table-count *wasm-reference-workers*))
                        (not (native-reference-edges-valid-p bodies direct-exports entries)))
               (throw 'native-multiple-result-fallback :retry-reference))

             (multiple-value-list
               (native-entry-sections entries direct-exports argument-usages entry-tables imported-globals))))
         (body-types (make-array (length bodies) :initial-element nil))
         (packed (or (assoc "native-packed-index-layout" *native-imports* :test #'equal)
                     (assoc "native-packed-loop-data" *native-imports* :test #'equal)))
         (type-prefix (if packed 7 (if *wasm-object-types* 5 0)))
         (signatures (remove-duplicates
                       (append (mapcar #'cdr *native-imports*) (list '((:object :object) :object))
                         (mapcar #'native-result-signature *native-functions*) outline-signatures
                         (when *wasm-exceptions* (list '(nil nil)))) :test #'equal))
         (bytes (progn
           (loop for signature in outline-signatures
                 for i from (- ordinary-body-count (length outline-signatures))
                 do (setf (aref body-types i) signature))
           (maphash (lambda (worker source) (declare (ignore source))
             (let ((index (gethash worker *native-function-indices*)))
               (when index (setf (aref body-types index) (native-result-signature worker))))) *wasm-worker-origins*)
           (maphash (lambda (worker source) (declare (ignore source))
             (let ((index (gethash worker *native-function-indices*)))
               (when index (setf (aref body-types index) (native-result-signature worker))))) *wasm-scalar-origins*)
           (with-wasm-bytes
           (dolist (byte '(0 97 115 109 1 0 0 0)) (wasm-byte byte))
           (wasm-section 1 (with-wasm-bytes
             (wasm-u32 (+ (length signatures) type-prefix))
             (when *wasm-object-types* (emit-native-object-types packed))
             (dolist (signature signatures)
               (wasm-byte #x60) (wasm-u32 (length (first signature)))
               (dolist (type (first signature)) (wasm-type type))
               (let ((results (second signature)))
                 (if (listp results)
                     (progn (wasm-u32 (length results)) (dolist (type results) (wasm-type type)))
                     (progn (wasm-u32 1) (wasm-type results)))))))
           (wasm-section 2 (with-wasm-bytes
             (wasm-u32 (+ (native-import-count) (if *wasm-exceptions* 1 0) imported-globals))
             (dolist (import *native-imports*)
               (wasm-name "m")
               ;; Runtime helper names have the ASCII prefix NATIVE-. Skip
               ;; its encoded bytes without allocating another Lisp string.
               (let ((name (utf8-bytes (first import))))
                 (wasm-u32 (- (length name) 7)) (wasm-append name 7))
               (wasm-byte 0)
               (wasm-u32 (+ type-prefix (position (cdr import) signatures :test #'equal))))
             (when (plusp imported-globals)
               ;; Canonical modules grant read-only access. The installer
               ;; checks these exact bytes before binding the live globals.
               (wasm-name "p") (wasm-name "epoch")
               (wasm-byte 3) (wasm-type :i64) (wasm-byte 0)
               (wasm-name "p") (wasm-name "active")
               (wasm-byte 3) (wasm-type :i32) (wasm-byte 0)
               (when (= imported-globals 3)
                 (wasm-name "p") (wasm-name "debug")
                 (wasm-byte 3) (wasm-type :i32) (wasm-byte 0)))
             (when *wasm-exceptions*
               (wasm-name "m") (wasm-name "transfer") (wasm-byte 4) (wasm-byte 0)
               (wasm-u32 (+ type-prefix (position '(nil nil) signatures :test #'equal))))))
           (wasm-section 3 (with-wasm-bytes
             (wasm-u32 (length bodies))
             (dotimes (i (length bodies))
               (wasm-u32 (+ type-prefix (position (or (aref body-types i)
                 '((:object :object) :object)) signatures :test #'equal))))))
           (when (first entry-sections) (wasm-append (first entry-sections)))
           (wasm-append (second entry-sections))

           ;; Current-version compilation policy survives FASLs, native bundle
           ;; linking and the final runtime-image pass without public exports.
           (wasm-section 0 (with-wasm-bytes
             (wasm-name "miricl.policy") (wasm-u32 (length outline-policies))
             (loop for policy across outline-policies do (wasm-byte (or policy 0)))))
           (wasm-section 10 (with-wasm-bytes
             (wasm-u32 (length bodies))
             (dolist (body bodies) (wasm-u32 (length body)) (wasm-append body))))))))
    (let ((literals (if entries
                        (mapcar (lambda (entry) (coerce (first (gethash entry *wasm-literal-groups*)) 'simple-vector)) entries)
                        (coerce *wasm-literals* 'simple-vector)))
          (debug (native-debug-descriptor bytes entries bodies)))
      (when *native-decision-statistics*
        (dolist (entry direct-exports)
          (let ((arity (third entry)))
            (when (<= 5 arity 16)
              (native-decision-statistic :optimization/wide-fixed-worker arity))))
        (maphash (lambda (site outcome)
                   (declare (ignore site))
                   (if (eq outcome :function)
                       (native-decision-statistic :decision-coverage/native-tail-call :measured)
                       (native-decision-statistic :decision/native-tail-call outcome)))
                 *native-tail-decisions*)
        (let* ((emitted (hash-table-count *native-integer-arithmetic-emissions*))
               (pending (- (hash-table-count *wasm-proven-integer-arithmetic*) emitted)))
          (maphash (lambda (proof outcome)
                     (declare (ignore proof))
                     (native-decision-statistic :decision/checked-integer-arithmetic outcome))
                   *native-integer-arithmetic-emissions*)
          (when (plusp pending)
            (native-decision-statistic :decision/checked-integer-arithmetic :not-emitted pending)))
        (publish-native-decision-statistics *native-decision-statistics*))
      (values bytes literals debug))))))

(defun compile-native-hir (payload &key name)
  "Compile stored HIR directly, without reconstructing or retaining source."
  (ensure-compiler)
  (let* ((unit (hir-code-to-unit payload)) (root (first (hir-unit-functions unit))))
    (when name (setf (hir-function-name root) name))
    (multiple-value-bind (bytes literals debug) (emit-native-module-checked unit nil t nil nil t t)
      (multiple-value-bind (function native) (compiler-primitive 17 bytes literals name)
        (unless native (error "This host cannot instantiate compiled Wasm modules."))
        (let ((arity (native-fixed-arity root)))
          (when arity (setq function (compiler-primitive 30 function arity))))
        (if debug (compiler-primitive 34 function debug 0) function)))))

(defun compile-native (lambda-expression &key name)
  "Compile a lambda to native Wasm using the current host's module loader."
  (compile-native-source lambda-expression name nil))

(defun compile-native-source (lambda-expression name named-definition)
  ;; Restrict the caller's one-use promise to this entry. Macroexpansion and
  ;; bootstrap may explicitly compile other, persistent functions.
  (let ((single-use *wasm-single-use-entry*) (*wasm-single-use-entry* nil))
   (ensure-compiler)
   (let* ((definition (and named-definition name (symbolp name) (list name)))
          (unit (compile-source-hir lambda-expression name nil definition nil t))
          (references (cdr definition)))
    (multiple-value-bind (bytes literals debug)
        ;; Lowering and emission retain exclusive ownership of this unit.
        (let ((*wasm-single-use-entry* single-use))
          (emit-native-module-checked unit nil t
            (when references (cons (first (hir-unit-functions unit)) references)) nil t t))
      (multiple-value-bind (function native) (compiler-primitive 17 bytes literals name)
        (unless native (error "This host cannot instantiate compiled Wasm modules."))
        (let ((arity (native-fixed-arity (first (hir-unit-functions unit)))))
          (when arity (setq function (compiler-primitive 30 function arity)))
          (if debug (values (compiler-primitive 34 function debug 0)) function)))))))

(defun compile-native-module (definitions &key (entry-points nil entriesp) (inline t))
  "Compile a sealed group of DEFUN forms to one Wasm module.
Return an alist of ENTRY-POINTS and their native functions, module bytes, and HIR.
Global function bindings are not changed. INLINE enables bounded small-function
inlining; explicit local INLINE and NOTINLINE declarations take precedence."
  (declare (optimize (safety 3)))
  (compiler-list-length definitions "module definitions")
  (unless entriesp
    (dolist (definition definitions)
      (unless (>= (compiler-list-length definition "module definition") 3)
        (compiler-input-fail "module definition" definition "expected (DEFUN name lambda-list body...)")))
    (setq entry-points (mapcar #'second definitions)))
  (let ((unit (compile-module-to-hir definitions :entry-points entry-points :inline inline)))
    (multiple-value-bind (bytes literals debug) (emit-native-module-checked unit nil t nil unit t t)
      (multiple-value-bind (factory native) (compiler-primitive 17 bytes literals nil)
        (unless native (error "This host cannot instantiate compiled Wasm modules."))
        (when debug (setq factory (compiler-primitive 34 factory debug 0)))
        (values (funcall factory) bytes unit)))))

(defparameter *native-runtime-image-functions*
  ;; Compile hot runtime paths for applications and the compiler as singleton
  ;; modules. Keep their guest declarations and live calls to other private
  ;; runtime functions, including the helpers used to track source locations.
  '(miricl::%qualified miricl::%primary miricl::%auxiliary
    miricl::%execute-standard miricl::%around
    miricl::%dispatch-cache-permitted-p miricl::%quote miricl::%coerce
    miricl-js::%module-query miricl-js:module-export
    nreverse (setf slot-value) (setf cdr) replace
    miricl::%debug-form-p
    miricl-debugger::%origin miricl-debugger::%remember
    miricl-debugger::%location miricl-debugger::%steps))

(defvar *native-compiler-seeds* nil
  "Ordered names of compiler definitions selected when packing the guest library.")
(defvar *image-kernel-ranges*)
(defvar *native-compiler-functions* (make-hash-table :test 'equal))
(defparameter *native-compiler-blocks*
  ;; Each block starts at its first seed. Only its own definitions are sealed;
  ;; calls into later bootstrap stages retain their global bindings. The
  ;; interpreter still installs and executes ordinary global definitions.
  '((hir-record-p)
    (wasm-byte wasm-append-range wasm-append wasm-u32 wasm-u32-width wasm-s32 wasm-s64 wasm-name wasm-type wasm-section
     native-import-position native-import-at native-import-count wasm-call)
    (hir-new-value hir-new-block hir-emit hir-terminate hir-single hir-multiple hir-nth-value hir-constant hir-clear-source)
    (hir-value-type-at hir-type-equal-p hir-integer-interval hir-integer-bounds hir-nominal-type-mask hir-disjoint-type-mask hir-type-proves-p hir-type-join hir-widen-integer-interval hir-type-restrict hir-constant-type hir-type-cell hir-literal-list-cells)
    (hir-forward-blocks hir-optimization-barriers hir-private-cells hir-copy-instruction hir-forward-private-cells)
    (miricl::%file-lexical-name miricl::%file-lexical-specials miricl::%file-lexical-bind
     miricl::%file-lexical-reference miricl::%file-code-cons miricl::%file-lexical-forms
     miricl::%file-lexical-function miricl::%file-lexical-call miricl::%file-lexical-form)))
(defvar *compiler-state* :cold)
(defvar *compiler-origin* :source)

(defun compiler-source-policy (source)
  "Compile shipped compiler kernels at SAFETY 0 and DEBUG 0, preserving user defaults."
  (declare (type list source))
  (let ((body (cddr source)) (documentation nil))
    (when (and (stringp (car body)) (cdr body)) (push (pop body) documentation))
    (list* (car source) (second source)
      (append documentation (list '(declare (optimize (safety 0) (debug 0))
        (inline svref aref row-major-aref (setf svref) (setf aref) (setf row-major-aref)
                length integer-length logand logior logxor lognot ash car first cdr rest eq eql null not cons list list*
                gethash (setf gethash) consp simple-vector-p zerop minusp plusp evenp oddp
                1+ 1- + - * < > <= >= = /=))) body))))

(defun ensure-compiler ()
  "Compile the compiler once on first use; startup only loads its packed source."
  (cond (*compiler-bootstrapping* t)
        ((eq *compiler-state* :ready) t)
        ((eq *compiler-state* :interpreted) nil)
        ((eq *compiler-state* :failed) (error "Compiler bootstrap previously failed."))
        ((eq *compiler-state* :compiling)
         (loop while (eq *compiler-state* :compiling) do (miricl-threads:thread-yield))
         (ensure-compiler))
        (t
         (if (compiler-primitive 21 nil)
             (let ((complete nil))
               (setq *compiler-state* :compiling)
               (unwind-protect
                   (multiple-value-bind (installed unsupported) (compile-compiler)
                     (declare (ignore installed))
                     (when unsupported (error "Compiler bootstrap failed: ~S" unsupported))
                     (setq complete t *compiler-state* :ready) t)
                 (unless complete (setq *compiler-state* :failed))))
             (progn (setq *compiler-state* :interpreted) nil)))))

(defun compiler-function-source (name)
  (function-lambda-expression (fdefinition name)))

(defun install-compiler-kernels (names)
  (let ((installed nil) (unsupported nil))
    (dolist (name names)
      (unless (gethash name *native-compiler-functions*)
        (handler-case
            (let* ((block (assoc name *native-compiler-blocks* :test #'equal))
                   ;; Packed HIR kernels need no retained source. Keep their
                   ;; existing individual bootstrap path when a source block
                   ;; cannot be reconstructed in its entirety.
                   (definitions (and block
                     (loop for member in block
                       for source = (and (not (gethash member *native-compiler-functions*))
                                     (compiler-function-source member))
                       unless source do (return nil)
                       collect (list* 'defun member (cdr (compiler-source-policy source)))))))
              (if definitions
                  (let ((functions (compile-native-module definitions :inline nil)))
                    ;; Publish the complete block only after compilation and
                    ;; factory invocation succeed.
                    (dolist (entry functions)
                      (setf (fdefinition (car entry)) (cdr entry)
                            (gethash (car entry) *native-compiler-functions*) t)))
                  (let* ((original (compiler-function-source name))
                         (source (and original (compiler-source-policy original)))
                         (code (unless source (compiler-primitive 43 (fdefinition name))))
                         (function (cond (code (compile-native-hir code :name name))
                                         (source (compile-native source :name name))
                                         (t (error "Missing compiler bootstrap code for ~S." name)))))
                    (setf (fdefinition name) function (gethash name *native-compiler-functions*) t))))
          (error (condition) (push (list name (princ-to-string condition)) unsupported))))
      (when (gethash name *native-compiler-functions*) (push name installed)))
    (values (nreverse installed) (nreverse unsupported))))

(defun compile-compiler ()
  "Bootstrap supported compiler kernels; return installed names and unsupported sources.
This does not change the policy for compiling application bodies."
  ;; The public first-use path installs all definitions. Start with the small
  ;; sealed blocks independently of the order of the library files.
  (let ((*compiler-bootstrapping* t))
    (multiple-value-bind (installed unsupported)
        (install-compiler-kernels
          (remove-duplicates (append (mapcar #'car *native-compiler-blocks*) *native-compiler-seeds*)
                             :from-end t :test #'equal))
      (unless unsupported
        (unless (eq *compiler-state* :ready)
          ;; Boot-time effective methods were built before native compilation
          ;; became available. Rebuild those plans through the ready compiler.
          (miricl::%invalidate-all-dispatch))
        (setq *compiler-state* :ready)
        (unless (eq *compiler-origin* :image) (setq *compiler-origin* :first-use)))
      (values installed unsupported))))

(defvar *native-linker* nil)
(defun compile-linker ()
  "Bootstrap the compiler's graph traversal kernels using its native backend."
  (ensure-compiler)
  (unless *native-linker*
    (let ((functions nil))
      (dolist (name '(record-edges compact-unit))
        (unless (gethash name *native-compiler-functions*)
          (let ((source (compiler-function-source name)))
            (unless source (error "Missing bootstrap source for ~S." name))
            (push (cons name (compile-native (compiler-source-policy source) :name name)) functions))))
      ;; Install only when all kernels compiled successfully.
      (dolist (entry functions) (setf (symbol-function (car entry)) (cdr entry)))
      (setq *native-linker* t)))
  t)
