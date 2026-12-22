;;;; Compose one WasmGC module from the runtime subsystems.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun compact-bootstrap-package-forms (forms imports)
  ;; READ-CLOS-LIBRARY establishes every file's private identities before its
  ;; macros run. Subsequent files often repeat those same imports and exports.
  ;; Keep each symbol's first installation, including generated record names;
  ;; neither the private symbol table nor its identities change. Match only
  ;; the generated preamble, not package operations in library source bodies.
  ;; Keep its exact imports for the compiler literal graph at the end.
  (let ((exports (make-hash-table :test 'equal)))
    (mapcar
      (lambda (form)
        (let* ((binding (and (consp form) (eq (car form) 'let)
                             (consp (second form)) (first (second form))))
               (name (and (consp binding) (consp (second binding))
                          (consp (second (second binding)))
                          (second (second (second binding)))))
               (import-call (and (consp form) (third form)))
               (export-call (and (consp form) (fourth form)))
               (imported (and (consp import-call) (eq (car import-call) 'shadowing-import)
                              (consp (second import-call)) (second (second import-call))))
               (exported (and (consp export-call) (eq (car export-call) 'export)
                              (consp (second export-call)) (second (second export-call)))))
          (if (and (stringp name)
                   (equal form
                     `(let ((package (or (find-package ,name)
                                         (make-package ,name :use '("CL")))))
                        (shadowing-import ',imported package)
                        (export ',exported package))))
              (let* ((old-imports (gethash name imports))
                     (old-exports (gethash name exports))
                     (new-imports (loop for symbol in imported
                                        unless (member symbol old-imports) collect symbol))
                     (new-exports (remove-if (lambda (symbol) (member symbol old-exports)) exported)))
                ;; Home-package names are distinct. Follow the symbol bank's
                ;; name order for packing, sorting only the fresh list spine.
                (setf new-imports (stable-sort new-imports #'string< :key #'symbol-name))
                (setf (gethash name imports) (union imported old-imports)
                      (gethash name exports) (union exported old-exports))
                `(let ,(second form)
                   ,@(when new-imports `((shadowing-import ',new-imports package)))
                   ,@(when new-exports `((export ',new-exports package)))))
              form)))
      forms)))

(defun core-preset-wat ()
  ;; The save-capable interpreter already contains all three passive segments.
  ;; Before INITIALIZE drops them the adapter queries the extents, preserves
  ;; that prefix of linear memory, copies each table, then restores the prefix.
  (flet ((accessor (index segment bytes)
           (let ((size (length bytes)))
             `(func (export ,(format nil "core-preset:~D" index)) (param $copy i32) (result i32)
                (local $saved-cursor i32)
                (if (i32.eqz (ref.is_null (global.get $cl-package)))
                    (then (return (i32.const 0))))
                (if (local.get $copy)
                    (then
                      (local.set $saved-cursor (global.get $cursor))
                      (call $unpack-library-bytes
                        (array.new_data $bootstrap-bytes ,segment (i32.const 0)
                          (i32.const ,(length (compress-runtime-library-bytes bytes))))
                        (i32.const ,size))
                      (global.set $cursor (local.get $saved-cursor))))
                (i32.const ,size)))))
    (runtime-wat-forms
      (list (accessor 0 '$bootstrap-name-data (bootstrap-public-symbol-bytes))
            (accessor 1 '$loop-name-data (bootstrap-loop-symbol-bytes))
            (accessor 2 '$clos-name-data
                      (bootstrap-private-symbol-bytes *clos-library-symbols* *clos-primitives*))))))

(defun build-revision (directory)
  ;; Pin .git so a source snapshot cannot inherit an enclosing checkout's revision.
  (flet ((git (&rest arguments)
           (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                                    "--git-dir=.git" "--work-tree=." arguments)
                             :output :string :error-output nil)))
    (ignore-errors
      (when (zerop (length (git "status" "--porcelain=v1" "--untracked-files=normal"
                                "--ignore-submodules=none")))
        (string-right-trim '(#\Return #\Newline) (git "rev-parse" "--verify" "HEAD"))))))

(define-runtime-function $fill-word-table
    (($data (ref $bootstrap-names)) ($offset i32) ($table :digits)) ()
  (:locals ($shift i32) ($index i32))
  ;; Each fresh array starts at zero. Merge one byte plane at a time,
  ;; preserving bit 31 for both signed case deltas and unsigned flags.
  #@(loop $plane
    (local.set $index (i32.const 0))
    (block $done (loop $word
      (br_if $done (i32.eq (local.get $index) (array.len (local.get $table))))
      (array.set $digits (local.get $table) (local.get $index)
        (i32.or (array.get $digits (local.get $table) (local.get $index))
          (i32.shl (array.get_u $bootstrap-names (local.get $data) (local.get $offset))
                   (local.get $shift))))
      (local.set $offset (i32.add (local.get $offset) (i32.const 1)))
      (local.set $index (i32.add (local.get $index) (i32.const 1)))
      (br $word)))
    (local.set $shift (i32.add (local.get $shift) (i32.const 8)))
    (br_if $plane (i32.lt_u (local.get $shift) (i32.const 32)))))

(defun runtime-word-data-wat ()
  (let* ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (calls
           (loop for (name . values) across *runtime-word-tables*
                 for offset = (length bytes) do
             (dotimes (plane 4)
               (map nil (lambda (value)
                          (vector-push-extend (ldb (byte 8 (* plane 8)) value) bytes))
                    values))
             collect `(call $fill-word-table (local.get $data) (i32.const ,offset) (global.get ,name))))
         (packed (compress-runtime-library-bytes bytes)))
    (runtime-wat-sequence
      #@(data $word-table-data ,(runtime-library-data packed))
      ($fill-word-table)
      (runtime-function-definition '$initialize-word-tables
        (wat-fragment
          #@(func $initialize-word-tables (local $data (ref $bootstrap-names))
            (local.set $data (call $unpack-bytes
              (array.new_data $bootstrap-bytes $word-table-data (i32.const 0) (i32.const ,(length packed)))
              (i32.const ,(length bytes))))
            (data.drop $word-table-data)
            ,@calls))))))

(defun runtime-output-data-wat ()
  ;; Append the error records after all static printer and string spans.
  (let ((start (length *runtime-output-bytes*)))
    (loop for message across *guest-errors*
          for prefix = (vector-push-extend 0 *runtime-output-bytes*)
          for size = (append-runtime-text message) do
      (assert (<= size 255) () "Guest error exceeds 255 UTF-8 bytes: ~S" message)
      (setf (aref *runtime-output-bytes* prefix) size))
    (let ((packed (compress-runtime-library-bytes *runtime-output-bytes*)))
      (runtime-wat-sequence
        #@(data $output-literal-data ,(runtime-library-data packed))
        #@(global $output-packed-length i32 (i32.const ,(length packed)))
        #@(global $output-literal-length i32 (i32.const ,(length *runtime-output-bytes*)))
        #@(global $guest-error-start i32 (i32.const ,start))))))

(defun interpreter-wat (&key wasi (compiler t))
  (let* ((*include-compiler* compiler) (*source-bootstrap-p* t)
         (*wasi-static-linking* wasi)
         (*native-compiler-image* (and compiler *native-compiler-image*))
         (imports (make-hash-table :test 'equal))
         (library (append (if compiler *clos-library* *interpreter-library*)
                          (list `(defun lisp-implementation-version ()
                                   ,(build-revision (asdf:system-source-directory :miricl))))))
         ;; Assign the original symbol IDs before reordering any imports.
         (*clos-library-symbols* (if compiler *clos-library-symbols* (clos-library-symbols library)))
         (*clos-library* (compact-bootstrap-package-forms library imports))
         ;; Pack the three protocol programs once, outside the cold tail.
         (programs (standard-dispatch-programs *clos-library*))
         (*clos-library* (remove-if #'standard-dispatch-definition-p *clos-library*))
         (*compile-evaluations-default* (and *native-compiler-image* (not wasi) t))
         (libraries (list (list *loop-library* *loop-library-symbols* 25 *loop-library-symbols*)
                          (list (prepare-library-functions (compiler-image-library-forms imports))
                                *clos-library-symbols* 24 *loop-library-symbols*)))
         (*runtime-library-prefixes* (if *runtime-library-optimize-prefixes*
                                        (runtime-library-prefixes libraries) *runtime-library-prefixes*))
         (*runtime-library-symbol-codes*
            (runtime-library-symbol-codes
              libraries))
         (*standard-dispatch-bytes*
           (runtime-library-bytes programs *clos-library-symbols* 24 *loop-library-symbols*))
         (*packed-standard-dispatch* (compress-runtime-library-bytes *standard-dispatch-bytes*))
         (*packed-loop-library* (compress-runtime-library-bytes (loop-library-bytes)))
         (*clos-library-bytes* (apply #'runtime-library-bytes (second libraries)))
         (*packed-clos-library* (compress-runtime-library-bytes *clos-library-bytes*))
         (*core-types* nil)
         (*core-roots* nil)
         (*wat-declaration-hook* (unless wasi #'core-wat-declaration))
         (*wat-global-set-hook* #'wat-dynamic-state-set)
        (*runtime-function-definitions*
          (make-array 0 :adjustable t :fill-pointer 0))
        (*runtime-word-tables* (make-array 0 :adjustable t :fill-pointer 0))
        (miricl-cross::*kernel-shared-workers*
          (when miricl-cross::*kernel-share-helpers* (make-hash-table :test 'equal)))
        (*runtime-output-literals* (make-hash-table :test 'equal))
        (*runtime-output-bytes* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (runtime-prune-wat #@(module
      ,@(when wasi (list (wasi-imports-wat)))
      ,(object-runtime-wat :wasi wasi)
      ,(vector-runtime-wat)
      ,(array-runtime-wat)
      ,(bit-array-runtime-wat)
      ,(array-adjust-runtime-wat)
      ,(readtable-runtime-wat)
      ,(pprint-runtime-wat)
      ,(print-circle-runtime-wat)
      ,(list-runtime-wat)
      ,(list-utilities-runtime-wat)
      ,(integer-runtime-wat)
      ,(rational-runtime-wat)
      ,(float-runtime-wat)
      ,(float-properties-runtime-wat)
      ,(numeric-runtime-wat)
      ,(transcendental-runtime-wat)
      ,(elementary-functions-runtime-wat)
      ,(inverse-functions-runtime-wat)
      ,(integer-bits-runtime-wat)
      ,(byte-fields-runtime-wat)
      ,(hash-runtime-wat)
      ,(hash-placement-runtime-wat)
      ,(strong-hash-storage-wat)
      ,(string-runtime-wat)
      ,(character-runtime-wat)
      ,(symbol-runtime-wat)
      ,(symbol-functions-runtime-wat)
      ,(equality-runtime-wat)
      ,(values-runtime-wat)
      ,(package-runtime-wat)
      ,(type-runtime-wat)
      ,(derived-type-runtime-wat)
      ,(integer-type-runtime-wat)
      ,(real-type-runtime-wat)
      ,(array-type-runtime-wat)
      ,(complex-type-runtime-wat)
      ,(environment-runtime-wat)
      ,(condition-runtime-wat)
      ,(backtrace-runtime-wat)
      ,(diagnostic-runtime-wat)
      ,(debugger-runtime-wat)
      ,(eval-runtime-wat)
      ,(loop-runtime-wat)
      ,(clos-runtime-wat)
      ,(generic-functions-runtime-wat)
      ,(clos-defaults-runtime-wat)
      ,(development-runtime-wat)
      ,(fasl-codec-runtime-wat)
      ,(native-code-runtime-wat)
      ,(generic-fixed-plan-type-wat)
      ,(hir-runtime-wat)
      ,(native-optimizer-runtime-wat)
      ,(sequence-runtime-wat)
      ,(list-operations-runtime-wat)
      ,(sequence-construction-runtime-wat)
      ,(sequence-removal-runtime-wat)
      ,(sequence-duplicates-runtime-wat)
      ,(sequence-search-runtime-wat)
      ,(sequence-comparison-runtime-wat)
      ,(sequence-ordering-runtime-wat)
      ,(rounding-runtime-wat)
      ,(random-runtime-wat)
      ,(sequence-binding-runtime-wat)
      ,(tree-operations-runtime-wat)
      ,(sequence-reduce-runtime-wat)
      ,(apply-runtime-wat)
      ,(io-runtime-wat)
      ,(text-runtime-wat)
      ,(format-runtime-wat)
      ,(reporting-runtime-wat)
      ,(input-stream-runtime-wat)
      ,(stream-sequence-runtime-wat)
      ,(constructed-stream-runtime-wat)
      ,(file-runtime-wat)
      ,(file-host-runtime-wat)
      ,(time-runtime-wat)
      ,(javascript-runtime-wat)
      ,(thread-runtime-wat)
      ,(loopback-runtime-wat)
      ,@(when wasi (list (wasi-repl-wat)))
      ,($evaluate)
      ,@(when wasi (list (thread-native-wat)))
      ,(runtime-word-data-wat)
      ,(runtime-output-data-wat)
      ;; Put common runtime functions before the snapshot accessors, so the
      ;; latter do not consume the short indices reserved by this layout.
      ,(runtime-function-layout *runtime-function-definitions*
                                :reserved-functions (if wasi 7 2)
                                :references (first *native-compiler-image*))
      ,@(unless wasi (list (core-image-runtime-wat)))
      ,(cached-dynamic-scope-wat)

      ,(wat-fragment (if *native-compiler-image* (first *native-compiler-image*) ""))
      ,@(unless wasi (list (core-preset-wat)))
      (tag $missing-image-graph (export "missing-image-graph"))
      (func $cold-library-size (export "core-cold-size") (result i32)
        (if (i32.eqz (ref.is_null (global.get $cl-package))) (then (return (i32.const -1))))
        (if (result i32)
          (array.get_u $bootstrap-bytes
            (array.new_data $bootstrap-bytes $cold-library-data (i32.const 0) (i32.const 1)) (i32.const 0))
          (then (i32.const ,(+ 1 (length *packed-loop-library*) (length *packed-clos-library*))))
          (else (i32.const 0))))
      ;; Keep this passive segment last. Its one-byte flag survives saving:
      ;; the adapter replaces the cold library bodies with a single zero.
      (data $cold-library-data ,(runtime-library-data #(1))
        ,(runtime-library-data *packed-loop-library*) ,(runtime-library-data *packed-clos-library*)))
      :audit-dynamic-roots t)))
