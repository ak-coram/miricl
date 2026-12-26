;;;; Exercise the production Common Lisp linker without a compiler bootstrap.
(let ((cyclic (list :setf "VALUE")))
  (setf (cddr cyclic) cyclic)
  (dolist (key (list '(:setf 42) '(:other "VALUE") '(:setf . "VALUE") cyclic))
    (let ((manifest (list (list (list "MIRICL-COMPILER" key 0)) nil nil nil)))
      (assert (handler-case
                  (progn (miricl::native-compiler-image-from-manifest manifest) nil)
                (miricl-compiler::compiler-input-error () t))))))

;; Outlining may expose the first operand of a marker as the single result
;; of a helper. Both the site and closure must still belong to the caller.
(let* ((markers 32)
       (wat (with-output-to-string (out)
              (write-string "(module
                  (import \"m\" \"site\" (func $site (param externref i32)))
                  (import \"m\" \"debug-close\" (func $debug (param externref externref i32) (result externref)))
                  (import \"m\" \"hook\" (func $hook (param externref i32)))
                  (func (param externref)" out)
              (dotimes (i markers)
                (dotimes (j 3) (format out " local.get 0 i32.const ~D call $hook" j))
                (format out " local.get 0 i32.const ~D call $site" (1+ i))
                (write-string " local.get 0" out)
                (dotimes (j 3) (format out " local.get 0 i32.const ~D call $hook" j))
                (format out " local.get 0 i32.const ~D call $debug drop" i))
              (write-string "))" out)))
       (bytes (wasmtime:wat-to-wasm wat))
       (miricl-compiler::*native-outlining-minimum-saving* 16)
       (shared (coerce (miricl-compiler::outline-wasm-module bytes 100000 29)
                       '(simple-array (unsigned-byte 8) (*))))
       (owners (make-array markers :initial-element nil))
       (body (miricl-compiler::native-disassembly-body shared 3)))
  (wasmtime:with-engine (engine) (miricl::native-link-validate engine shared))
  (assert (< (length shared) (length bytes)))
  (assert (equal (reverse (miricl-compiler::native-body-locations body 0 1 owners))
                 (loop for i from 1 to markers collect i)))
  (assert (every #'identity owners)))

;; Tail-call conversion inserts cell writes. File lowering can discard
;; write checks. Verify each result before a pass indexes facts by value.
(miricl-compiler:verify-hir
  (miricl-compiler::lower-source-to-hir
    '(lambda (n) (if (zerop n) n (host-tail-step (1- n))))
    'host-tail-step nil nil (list 'host-tail-step) nil :native))
(let ((miricl-compiler::*hir-debug-write-types* t))
  (miricl-compiler:verify-hir
    (miricl-compiler::lower-source-to-hir
      '(lambda (n) (declare (type integer n) (optimize (debug 0) (safety 0)))
        (setq n (1+ n)) n)
      nil nil nil nil t)))

;; A public HIR entry need not begin with its arity check. A long valid entry
;; must consume the scope proof budget before callers can repeatedly rescan it.
(let* ((unit (miricl-compiler:compile-to-hir '(lambda () nil)))
       (function (first (miricl-compiler::hir-unit-functions unit)))
       (entry (miricl-compiler::hir-function-entry function))
       (instructions (miricl-compiler::hir-block-instructions entry))
       (check (find :check-arguments instructions
                    :key (lambda (instruction) (miricl-compiler::hir-instruction-opcode instruction)))))
  (assert check)
  (setf (miricl-compiler::hir-block-instructions entry)
    (append (remove check instructions)
      (loop repeat 70000 collect
        (miricl-compiler::make-hir-instruction-record :constant nil nil '(nil) nil :pure 1))
      (list check)))
  (miricl-compiler:verify-hir unit)
  (let ((miricl-compiler::*wasm-debug* nil)
        (miricl-compiler::*wasm-fixed-call-emitter* nil)
        (miricl-compiler::*wasm-closed-worker-functions* nil)
        (miricl-compiler::*wasm-direct-workers*
          (miricl-compiler::native-direct-workers (miricl-compiler::hir-unit-functions unit)))
        (miricl-compiler::*wasm-multiple-result-functions* (make-hash-table :test 'eq))
        (miricl-compiler::*wasm-optimization-barriers* (make-hash-table :test 'eq)))
    (assert (null (miricl-compiler::native-scoped-call-functions unit)))))

;; Regroup interleaved local types around an unused slot. Both arms update
;; the same local, while parameters and default-initialized slots stay distinct.
(let* ((wat "(module (type $box (struct (field i32)))
               (func (export \"mixed\") (param $x i32) (param $y i32) (result i32 i64 i32 i32)
                 (local $zero i64) (local $value i32) (local f32) (local $saved i64)
                 (local $boxref (ref $box)) (local $copy i32) (local $empty (ref null $box))
                 local.get $y i64.extend_i32_s local.set $saved
                 local.get $x struct.new $box local.set $boxref
                 local.get $x local.tee $copy local.set $y
                 local.get $x if
                   local.get $copy i32.const 32 i32.add local.set $value
                 else
                   i32.const 34 local.tee $value local.set $x
                 end
                 local.get $value local.get $y i32.sub
                 local.get $saved local.get $zero i64.add
                 local.get $boxref struct.get $box 0 local.get $x i32.add
                 local.get $empty ref.is_null))")
       (bytes (miricl::wasm-without-debug-names (wasmtime:wat-to-wasm wat))))
  (wasmtime:with-engine (engine)
    (miricl::native-link-validate engine bytes)
    (let ((compact (miricl::compact-runtime-code engine bytes nil :compact-storage-p t)))
      (assert (< (length compact) (length bytes)))
      (wasmtime:with-store ((store context) engine)
        (let ((module (wasmtime:compile-module engine compact)))
          (unwind-protect
               (wasmtime:with-instance (instance context module)
                 (flet ((mixed (x y)
                          (multiple-value-list (wasmtime:instance-call context instance "mixed" x y))))
                   (assert (equal (mixed 3 -7) '(32 -7 6 1)))
                   (assert (equal (mixed 0 11) '(34 11 34 1)))))
            (wasmtime::wasmtime-module-delete module)))))))

;; Exercise direct and tail sites with and without index pressure. Pin the
;; target and wrappers so a short call cannot come from relocating a wrapper.
(dolist (padding '(0 128))
  (let* ((miricl-compiler::*wasm-outline-policies* (make-hash-table :test 'equal))
         (wat (format nil "(module
                  (tag $fail (param i32))
                  (global $n (mut i32) (i32.const 0))
                  (global funcref (ref.func $target))
                  (global funcref (ref.func $forward))
                  (global funcref (ref.func $tail))
                  (func (export \"run\") (param i32 i32) (result i32 i32 i32 i32 i32)
                    local.get 0 local.get 1 call $forward
                    local.get 0 local.get 1 call $swap
                    local.get 0 local.get 1 call $effect drop drop global.get $n)
                  (func (export \"caught\") (param i32) (result i32)
                    block $caught (result i32)
                      try_table (catch $fail $caught)
                        local.get 0 i32.const 0 call $forward drop drop
                      end
                      i32.const -1
                    end)
                  (func (export \"tail\") (param i32 i32) (result i32 i32)
                    local.get 0 local.get 1 return_call $tail)
                  (func $target (param i32 i32) (result i32 i32)
                    local.get 1 i32.eqz if local.get 0 throw $fail end
                    local.get 0 local.get 1)
                  ~{~A~}
                  (func $forward (param i32 i32) (result i32 i32)
                    local.get 0 local.get 1 call $target)
                  (func $tail (param i32 i32) (result i32 i32)
                    local.get 0 local.get 1 return_call $target)
                  (func $swap (param i32 i32) (result i32 i32)
                    local.get 1 local.get 0 call $target)
                  (func $effect (param i32 i32) (result i32 i32)
                    global.get $n i32.const 1 i32.add global.set $n
                    local.get 0 local.get 1 call $target)
                  (func $a call $b) (func $b return_call $a))"
                  (make-list padding :initial-element "(func)")))
         (named (wasmtime:wat-to-wasm wat))
         (bytes (miricl::wasm-without-debug-names named))
         (first-helper 3)
         (policies (miricl-compiler::linked-module-function-policies named)))
    (wasmtime:with-engine (engine)
      (miricl::native-link-validate engine bytes)
      (flet ((layout (table)
               (miricl-compiler::compact-linked-wasm-code bytes first-helper :policies table)))
        (let ((ordinary (layout nil))
              (compact (layout (subseq policies 0 first-helper))))
          (when (plusp padding) (assert (< (length compact) (length ordinary))))
          (assert (equalp compact (layout policies)))
          (dolist (policy '(0 25 31))
            (fill policies policy :end first-helper)
            (assert (equalp ordinary (layout policies)))
            (fill policies nil :end first-helper)
            (setf (aref policies first-helper) policy)
            (assert (equalp ordinary (layout policies)))
            (setf (aref policies first-helper) nil))
          (wasmtime:with-store ((store context) engine)
            (let ((module (wasmtime:compile-module engine compact)))
              (unwind-protect
                   (wasmtime:with-instance (instance context module)
                     (flet ((invoke (name &rest args)
                              (multiple-value-list
                                (apply #'wasmtime:instance-call context instance name args))))
                       (assert (equal (invoke "run" 3 7) '(3 7 7 3 1)))
                       (assert (equal (invoke "caught" 23) '(23)))
                       (assert (equal (invoke "tail" 9 2) '(9 2)))))
                (wasmtime::wasmtime-module-delete module)))))))))

(let* ((root (asdf:system-source-directory :miricl))
       (directory (merge-pathnames
                   (format nil "miricl-native-linker-~D-~D/" (get-universal-time)
                           (random most-positive-fixnum))
                   (uiop:temporary-directory)))
       (input (merge-pathnames "input.wasm" directory))
       (wasm (merge-pathnames "linked.wasm" directory))
       (script (merge-pathnames "tests/native-module-linker.mjs" root)))
  (labels ((bytes (file)
             (with-open-file (in file :element-type '(unsigned-byte 8))
               (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                 (read-sequence bytes in) bytes)))
           (write-wat (file wat)
             (with-open-file (out file :direction :output :if-exists :supersede
                                      :element-type '(unsigned-byte 8))
               (write-sequence (wasmtime:wat-to-wasm wat) out)))
           (rejected (code reason)
             (handler-case
                 (progn (miricl::link-native-modules (list code))
                        (error "Native linker accepted malformed fixture ~A." reason))
               (miricl-compiler::compiler-input-error (condition)
                 (assert (search reason (miricl-compiler::compiler-error-reason condition)
                                 :test #'char-equal))))))
    (ensure-directories-exist input)
    (uiop:run-program (list "node" (namestring script) "prepare" (namestring input))
                      :output *standard-output* :error-output *error-output*)
    (loop for suffix in '("foreign" "payload" "catch")
          for reason in '("exception tag" "no payload" "invalid compiler module") do
      (rejected (bytes (pathname (concatenate 'string (namestring input) "." suffix))) reason))
    ;; A typed helper is usable by a direct edge and stays outside the
    ;; exported restoration table. Reject attempts to take its address.
    (let* ((entry "(func (export \"entry\") (param externref externref) (result externref)
                      local.get 1 any.convert_extern ref.cast (ref null eq)
                      call $private extern.convert_any)")
           (private "(func $private (param eqref) (result eqref) local.get 0)"))
      (rejected (wasmtime:wat-to-wasm
                  (format nil "(module ~A ~A (elem declare func $private) (func ref.func $private drop))"
                          entry private)) "cannot be taken")
      (multiple-value-bind (wat entries declarations)
          (miricl::link-native-modules (list (wasmtime:wat-to-wasm (format nil "(module ~A ~A)" entry private))))
        (assert (equal entries declarations))
        (wasmtime:with-engine (engine)
          (miricl::native-link-validate engine (wasmtime:wat-to-wasm (format nil "(module ~A)" wat))))))
    (let ((code (bytes input)))
      (rejected (subseq code 0 (1- (length code))) "invalid compiler module")
      (rejected #(0 97 115 109 1 0 0) "bounds")
      (rejected '(0 97 115 109 1 0 0 0 256) "byte elements")
      (let ((cycle (list 0)))
        (setf (cdr cycle) cycle)
        (rejected cycle "circular"))
      ;; All malformed requests above leave the linker usable for the original.
      (multiple-value-bind (wat entries declarations) (miricl::link-native-modules (list code))
        (write-wat wasm
          (format nil "(module
            (type $native-entry (func (param externref externref) (result externref)))
            (type $native-direct-entry (func (param externref externref externref externref externref) (result externref)))
            (import \"m\" \"before\" (func $native-before (param externref) (result externref)))
            (import \"m\" \"transfer\" (tag $transfer))
            (import \"m\" \"after\" (func $native-after (param externref) (result externref)))
            ~A (export \"entry\" (func ~A)) ~{~A~})"
            wat (first entries)
            (loop for name in (cddr declarations) for i from 0 collect
              (format nil "(export ~S (func ~A))" (format nil "numeric-~D" i) name)))))
      (uiop:run-program (list "node" (namestring script) "verify" (namestring wasm))
                        :output *standard-output* :error-output *error-output*))
    (let* ((source (merge-pathnames "counters.wat" directory))
           (linked (merge-pathnames "counters-linked.wasm" directory)))
      (uiop:run-program (list "node" (namestring script) "prepare-counters" (namestring source))
                        :output *standard-output* :error-output *error-output*)
      (multiple-value-bind (wat entries)
          (miricl::link-native-modules (list (wasmtime:wat-to-wasm (uiop:read-file-string source))))
        (write-wat linked
          (format nil "(module
            (import \"m\" \"wide\" (func $native-wide (param i64) (result externref)))
            (import \"m\" \"step\" (func $native-step (param externref i32) (result externref)))
            ~A (export \"entry\" (func ~A)))" wat (first entries))))
      (uiop:run-program (list "node" (namestring script) "verify-counters" (namestring linked))
                        :output *standard-output* :error-output *error-output*)))
  (let ((source (merge-pathnames "optimizer.wat" directory))
        (original (merge-pathnames "original.wasm" directory))
        (optimized (merge-pathnames "optimized.wasm" directory)))
    (uiop:run-program (list "node" (namestring script)
                            "prepare-optimizer" (namestring source))
                      :output *standard-output* :error-output *error-output*)
    (let* ((bytes (wasmtime:wat-to-wasm (uiop:read-file-string source)))
           (result (miricl-compiler::optimize-wasm-module bytes)))
      (with-open-file (output original :direction :output :element-type '(unsigned-byte 8))
        (write-sequence bytes output))
      (with-open-file (output optimized :direction :output :element-type '(unsigned-byte 8))
        (write-sequence result output)))
    (uiop:run-program (list "node" (namestring script)
                            "verify-optimizer" (namestring original) (namestring optimized))
                      :output *standard-output* :error-output *error-output*))
  (dolist (fixture '("outlining" "outlining-loops"))
    (dolist (operands '(2 18 22))
      (let ((source (merge-pathnames (format nil "~A-~D.wat" fixture operands) directory))
            (original (merge-pathnames (format nil "~A-~D-original.wasm" fixture operands) directory))
            (plain (merge-pathnames (format nil "~A-~D-plain.wasm" fixture operands) directory))
            (shared (merge-pathnames (format nil "~A-~D-shared.wasm" fixture operands) directory)))
        (uiop:run-program (list "node" (namestring script)
                                (format nil "prepare-~A" fixture) (namestring source) (princ-to-string operands))
                          :output *standard-output* :error-output *error-output*)
        (let* ((bytes (wasmtime:wat-to-wasm (uiop:read-file-string source)))
               (simplified (let ((miricl-compiler::*native-outlining-budget* 0))
                             (miricl-compiler::optimize-wasm-module bytes)))
               (outlined (miricl-compiler::outline-wasm-module simplified)))
          (flet ((first-body (module)
                   (let ((input (miricl-compiler::wasm-input module 8)))
                     (loop for id = (miricl-compiler::module-byte input)
                           for payload = (miricl-compiler::module-span input (miricl-compiler::module-uleb input))
                           when (= id 10) return
                             (let ((code (miricl-compiler::wasm-input payload)))
                               (miricl-compiler::module-uleb code)
                               (miricl-compiler::module-span code (miricl-compiler::module-uleb code)))))))
            (assert (equalp (first-body simplified) (first-body outlined))))
          (loop for pathname in (list original plain shared)
                for contents in (list bytes simplified outlined) do
            (with-open-file (output pathname :direction :output
                                            :element-type '(unsigned-byte 8))
              (write-sequence contents output))))
        (uiop:run-program (list "node" (namestring script)
                                (format nil "verify-~A" fixture) (namestring original) (namestring plain)
                                (namestring shared) (princ-to-string operands))
                          :output *standard-output* :error-output *error-output*))))
  ;; In the unary fixture the 224 pairs alone save at most 448 bytes
  ;; before helper costs. Only sharing their consumer can clear that bar.
  (loop for (fixture minimum) in '(("call-pairs" 128) ("call-pairs-unary" 448)) do
    (let ((source (merge-pathnames (format nil "~A.wat" fixture) directory))
          (plain (merge-pathnames (format nil "~A-plain.wasm" fixture) directory))
          (shared (merge-pathnames (format nil "~A-shared.wasm" fixture) directory)))
      (uiop:run-program (list "node" (namestring script) (format nil "prepare-~A" fixture)
                              (namestring source))
                        :output *standard-output* :error-output *error-output*)
      (let ((wat (uiop:read-file-string source))
            (miricl-compiler::*native-outlining-minimum-saving* minimum)
            (miricl-compiler::*native-outlining-minimum-bytes* 65536))
        (loop for pathname in (list plain shared) for pairs in '(nil t) do
          (with-open-file (output pathname :direction :output :element-type '(unsigned-byte 8))
            (write-sequence (miricl::optimize-runtime-wat wat :runtime-call-pairs pairs) output))))
      (uiop:run-program (list "node" (namestring script) (format nil "verify-~A" fixture)
                              (namestring plain) (namestring shared))
                        :output *standard-output* :error-output *error-output*)))
  ;; A module can use the runtime export names with unrelated observable
  ;; behavior. Generic packaging must preserve both calls even with sharing.
  (let* ((wat "(module
                 (global $n (mut i32) (i32.const 0))
                 (func $capture (export \"native-environment\") (result externref) ref.null extern)
                 (func $restore (export \"native-restore-environment\") (param externref)
                   global.get $n i32.const 1 i32.add global.set $n)
                 (func (export \"count\") (result i32) (local externref)
                   call $capture local.set 0 local.get 0 call $restore
                   local.get 0 call $restore global.get $n))")
         (named (wasmtime:wat-to-wasm wat))
         (bytes (miricl::wasm-without-debug-names named)))
    (wasmtime:with-engine (engine)
      (miricl::native-link-validate engine bytes)
      (dolist (candidate
               (list (miricl::compact-runtime-code engine bytes nil :compact-storage-p t
                       :policies (miricl-compiler::linked-module-function-policies named))
                     (miricl::compact-packaged-runtime-code engine named nil)
                     (nth-value 1 (miricl::optimize-runtime-wat wat :layout-functions t :runtime-call-pairs t))))
        (wasmtime:with-store ((store context) engine)
          (let ((module (wasmtime:compile-module engine candidate)))
            (unwind-protect
                 (wasmtime:with-instance (instance context module)
                   (assert (= 2 (wasmtime:instance-call context instance "count"))))
              (wasmtime::wasmtime-module-delete module)))))))
  (dolist (fixture '("linked-control" "rejected-control" "linked-storage" "linked-restores"
                     "linked-constants" "linked-slots" "linked-gc-reads" "linked-gc-conversions"
                     "linked-call-suffixes" "linked-call-chains" "linked-structured"
                     "linked-table" "linked-ifs" "linked-loops" "linked-dispatch"
                     "linked-tails" "linked-exits" "linked-operands" "linked-copies"))
    (let ((source (merge-pathnames (format nil "~A.wat" fixture) directory))
          (original (merge-pathnames (format nil "~A-original.wasm" fixture) directory))
          (optimized (merge-pathnames (format nil "~A-optimized.wasm" fixture) directory)))
      (uiop:run-program (list "node" (namestring script) (format nil "prepare-~A" fixture)
                              (namestring source))
                        :output *standard-output* :error-output *error-output*)
      (let* ((named (wasmtime:wat-to-wasm (uiop:read-file-string source)))
             (bytes (miricl::wasm-without-debug-names named))
             (control-pass (cond ((string= fixture "rejected-control") #'miricl-compiler::module-terminal-branches)
                                 ((string= fixture "linked-loops") #'miricl-compiler::module-loop-stores)
                                 ((string= fixture "linked-dispatch") #'miricl-compiler::module-thread-states)
                                 ((string= fixture "linked-tails") #'miricl-compiler::module-move-terminal-tails)
                                 ((string= fixture "linked-exits") #'miricl-compiler::module-share-terminal-tails)
                                 ((string= fixture "linked-copies") #'miricl-compiler::module-forward-local-copies)
                                 ((string= fixture "linked-operands") #'miricl-compiler::module-reorder-local-operands)))
             (joins nil)
             (packaged nil)
             (result (wasmtime:with-engine (engine)
                       (miricl::native-link-validate engine bytes)
                       ;; Exercise repeated cleanup alongside the isolated control rewrites.
                       (when control-pass
                         (setf packaged (miricl::compact-packaged-runtime-code engine named nil)))
                       (when (string= fixture "linked-control")
                         (dolist (pass (list #'miricl-compiler::module-untargeted-scopes
                                             #'miricl-compiler::module-null-branches
                                             #'miricl-compiler::module-fold-result-blocks
                                             #'miricl-compiler::module-remove-loop-traps))
                           (let ((candidate (miricl-compiler::rewrite-linked-wasm-control bytes pass)))
                             (miricl::native-link-validate engine candidate)
                             (assert (< (length candidate) (length bytes))))))
                       ;; Each selected case must save space on its own. LANDING
                       ;; needs its write but can reuse a dead parameter slot.
                       (when (member fixture '("linked-restores" "linked-storage" "linked-tails"
                                               "linked-operands" "linked-ifs" "linked-copies" "linked-exits")
                                     :test #'string=)
                         (let ((restores (string= fixture "linked-restores"))
                               (ifs (string= fixture "linked-ifs"))
                               (exports (cdr (assoc 7 (miricl-compiler::module-linked-code-sections bytes))))
                               (only (miricl-compiler::linked-module-function-policies named)))
                           (when (member fixture '("linked-copies" "linked-exits") :test #'string=)
                             (assert (equalp bytes (miricl-compiler::module-rewrite-policy-bodies
                                                    bytes only control-pass 1)))
                             (assert (equalp bytes (miricl-compiler::module-rewrite-policy-bodies
                                                    bytes (fill only 0) control-pass))))
                           (dolist (names (cond (restores '(("native-restore-environment" "trySafe")
                                                            ("native-restore-environment" "native-environment" "capture")
                                                            ("native-restore-environment" "divide")))
                                                (ifs '(("joinTuple") ("joinRetained")))
                                                ((string= fixture "linked-exits")
                                                 '(("guards") ("tuple") ("cast") ("void") ("trap") ("rethrow")
                                                   ("direct") ("indirect") ("reference")))
                                                ((string= fixture "linked-copies") '(("stable") ("nullable") ("alias") ("pair")))
                                                ((string= fixture "linked-operands") '(("live") ("dead") ("transfer")))
                                                (control-pass '(("direct") ("conditional")))
                                                (t '(("deadSet") ("deadTee") ("landing")
                                                     ("saveResult") ("clear")))))
                             (fill only 0)
                             (miricl-compiler::module-map-function-exports exports
                               (lambda (name index)
                                 (when (member name names :test #'string=) (setf (aref only index) nil))))
                             (let ((candidate
                                     (cond (restores (miricl-compiler::module-remove-redundant-restores bytes only))
                                           (ifs (miricl-compiler::module-reconstruct-linked-ifs bytes only))
                                           (t (miricl-compiler::module-rewrite-policy-bodies
                                                bytes only (or control-pass #'miricl-compiler::module-remove-dead-tees))))))
                               (miricl::native-link-validate engine candidate)
                               (assert (< (length candidate) (length bytes)) ()
                                       "No saving with only ~S enabled." names)))))
                       (cond
                         ((string= fixture "linked-storage")
                          (assert (equalp bytes (miricl::compact-packaged-runtime-code engine bytes nil :space 2)))
                          (setf packaged (miricl::compact-packaged-runtime-code engine bytes nil :space 3))
                          (let ((result (miricl-compiler::rewrite-linked-wasm-control
                                          bytes #'miricl-compiler::module-remove-dead-tees)))
                            (dolist (candidate
                                     (list result
                                           (miricl-compiler::compact-linked-wasm-code bytes nil :layout-globals t)
                                           (miricl-compiler::rewrite-linked-wasm-control
                                             bytes #'miricl-compiler::module-merge-local-sets)
                                           (miricl-compiler::rewrite-linked-wasm-control
                                             bytes #'miricl-compiler::module-retain-local-values)))
                              (miricl::native-link-validate engine candidate)
                              (assert (< (length candidate) (length bytes))))
                            result))
                         ((string= fixture "linked-slots")
                          (let* ((exports (cdr (assoc 7 (miricl-compiler::module-linked-code-sections bytes))))
                                 (policies (miricl-compiler::linked-module-function-policies named))
                                 (ordinary (miricl-compiler::compact-linked-wasm-code bytes nil :layout-globals t)))
                            (labels ((enable (&rest names)
                                       (fill policies 0)
                                       (miricl-compiler::module-map-function-exports exports
                                         (lambda (name index)
                                           (when (member name names :test #'equal)
                                             (setf (aref policies index) nil))))
                                       policies)
                                     (layout (table &rest options)
                                       (apply #'miricl-compiler::compact-linked-wasm-code bytes nil
                                              :layout-globals t :policies table options)))
                              ;; Neither protected constants nor a net zero gain justify displacement.
                              (dolist (policy '(0 25 31))
                                (assert (equalp ordinary (layout (fill policies policy)))))
                              (assert (equalp ordinary (layout #())))
                              (assert (equalp ordinary (layout (enable "tie"))))
                              (assert (equalp ordinary (layout (enable "tie" "bounds"))))
                              (assert (equalp ordinary (layout (enable "small" "wide") :budget 1)))
                              (dolist (name '("small" "wide"))
                                (let ((candidate (layout (enable name))))
                                  (miricl::native-link-validate engine candidate)
                                  (assert (< (length candidate) (length ordinary)))))
                              (enable "small" "wide" "tie" "bounds")
                              (setf packaged (miricl::compact-runtime-code engine bytes nil
                                               :compact-storage-p t :policies policies))
                              (layout policies))))
                         ((string= fixture "linked-restores")
                          (let* ((policies (miricl-compiler::linked-module-function-policies named))
                                 (result (miricl-compiler::module-remove-redundant-restores bytes policies)))
                            (miricl::native-link-validate engine result)
                            (assert (< (length result) (length bytes)))
                            (setf packaged (miricl::compact-packaged-runtime-code
                                            engine named nil :runtime-environment-p t))
                            (assert (equalp bytes (miricl-compiler::module-remove-redundant-restores
                                                   bytes policies 1)))
                            ;; The fixture puts the restore helper at index zero.
                            (setf (aref policies 0) 0)
                            (assert (equalp bytes (miricl-compiler::module-remove-redundant-restores
                                                   bytes policies)))
                            (dolist (policy '(0 31))
                              (assert (equalp bytes (miricl-compiler::module-remove-redundant-restores
                                                     bytes (fill policies policy)))))
                            result))
                         (control-pass
                          (let ((candidate (miricl-compiler::rewrite-linked-wasm-control bytes control-pass)))
                            (miricl::native-link-validate engine candidate)
                            (assert (< (length candidate) (length bytes)))
                            ;; Packaging can discard the newly dead assignments.
                            (when (string= fixture "linked-operands")
                              (assert (< (length packaged) (length candidate))))
                            candidate))
                         ((string= fixture "linked-ifs")
                          (let* ((policies (miricl-compiler::linked-module-function-policies named))
                                 (single (miricl-compiler::module-reconstruct-linked-ifs
                                           bytes policies :mode :single-arm)))
                            (setf joins (miricl-compiler::module-reconstruct-linked-ifs bytes policies))
                            ;; Check prefix sharing, inversion and reconstruction independently.
                            (dolist (candidate
                                     (list single joins
                                           (miricl-compiler::module-reconstruct-linked-ifs bytes policies :mode :two-arm)
                                           (miricl-compiler::module-rewrite-policy-bodies
                                             bytes policies #'miricl-compiler::module-common-if-prefixes)
                                           (miricl-compiler::module-rewrite-policy-bodies
                                             bytes policies #'miricl-compiler::module-non-null-branches)
                                           (miricl-compiler::rewrite-linked-wasm-control
                                             bytes #'miricl-compiler::module-invert-ifs)))
                              (miricl::native-link-validate engine candidate)
                              (assert (< (length candidate) (length bytes))))
                            (dolist (mode '(:single-arm :two-arm :joins))
                              (assert (equalp bytes (miricl-compiler::module-reconstruct-linked-ifs
                                                     bytes policies :mode mode :budget 1))))
                            ;; Enable only oneArm, whose later exit still targets the new IF.
                            (fill policies 0 :start 1)
                            (assert (< (length (miricl-compiler::module-reconstruct-linked-ifs
                                                 bytes policies :mode :single-arm))
                                       (length bytes)))
                            (dolist (policy '(0 25 26 27 31))
                              (fill policies policy)
                              (dolist (mode '(:single-arm :two-arm :joins))
                                (assert (eq bytes (miricl-compiler::module-reconstruct-linked-ifs
                                                    bytes policies :mode mode)))))
                            (setf packaged (miricl::compact-packaged-runtime-code engine named nil))
                            single))
                         ((string= fixture "linked-structured")
                          (let* ((miricl-compiler::*wasm-outline-policies* (make-hash-table :test 'equal))
                                 (space-3 (miricl-compiler::native-size-policy '((declare (optimize (space 3)))) 25))
                                 (policies nil))
                            ;; Only the callers opt in. OBSERVE and RAISE have no policy.
                            (dolist (name '("select" "blocks" "caught" "leave" "tail"))
                              (setf (gethash name miricl-compiler::*wasm-outline-policies*) space-3))
                            (setf policies (miricl-compiler::linked-module-function-policies named))
                            (labels ((outline (&optional caller (table policies))
                                       (miricl-compiler::module-outline-linked-sites bytes
                                         (lambda (i) (or (null caller) (= i caller)))
                                         table t)))
                              (setf packaged (miricl::compact-packaged-runtime-code engine named nil))
                              (let ((candidate (outline)))
                                (miricl::native-link-validate engine candidate)
                                (assert (< (length candidate) (length bytes)))
                                (let ((miricl-compiler::*native-outlining-budget* 1))
                                  (assert (equalp bytes (outline))))
                                ;; Each region must pay for its helper independently.
                                (miricl-compiler::module-map-function-exports
                                  (cdr (assoc 7 (miricl-compiler::module-linked-code-sections bytes)))
                                  (lambda (name index)
                                    (when (member name '("select" "blocks" "caught") :test #'equal)
                                      (let ((only (outline index)) (implicit (copy-seq policies)))
                                        (miricl::native-link-validate engine only)
                                        (assert (< (length only) (length bytes)) () "No sharing in ~A" name)
                                        (setf (aref implicit index) nil)
                                        (assert (equalp bytes (outline index implicit)))))
                                    ;; A caller with only protected targets must retain its calls.
                                    (when (equal name "caught")
                                      (let ((protected (fill (copy-seq policies) 0)))
                                        (setf (aref protected index) space-3)
                                        (assert (equalp bytes (outline index protected)))))))
                                (dolist (policy '(nil 0 25 31))
                                  (fill policies policy)
                                  (assert (equalp bytes (outline))))
                                candidate))))
                         ((member fixture '("linked-call-suffixes" "linked-call-chains") :test #'string=)
                          (let ((miricl-compiler::*wasm-outline-policies* (make-hash-table :test 'equal)))
                            (labels ((pack () (miricl::compact-packaged-runtime-code engine named nil))
                                     (disabled ()
                                       (let ((miricl-compiler::*native-outlining-budget* 0)) (pack))))
                              (let ((enabled (pack)))
                                (assert (< (length enabled) (length (disabled))))
                                ;; Protect the inner call or the final target.
                                (if (string= fixture "linked-call-chains")
                                    (setf (gethash "next" miricl-compiler::*wasm-outline-policies*) 0)
                                    (progn
                                      ;; Mixed operands must still pay for their helper
                                      ;; without any constant-only suffixes to share.
                                      (setf (gethash "loop" miricl-compiler::*wasm-outline-policies*) 0)
                                      (assert (< (length (pack)) (length (disabled))))
                                      (setf (gethash "mix" miricl-compiler::*wasm-outline-policies*) 0)))
                                (assert (equalp (disabled) (pack)))
                                enabled))))
                         ((member fixture '("linked-constants" "linked-gc-reads"
                                            "linked-gc-conversions" "linked-table")
                                  :test #'string=)
                          (assert (equalp bytes (miricl::compact-packaged-runtime-code engine bytes nil :space 2)))
                          (setf packaged (miricl::compact-packaged-runtime-code engine bytes nil :space 3))
                          (if (member fixture '("linked-gc-reads" "linked-gc-conversions") :test #'string=)
                              ;; Isolate the cast rewrite from GC helper outlining.
                              (let ((candidate (miricl-compiler::module-rewrite-policy-bodies
                                                 bytes (miricl-compiler::linked-module-function-policies named)
                                                 #'miricl-compiler::module-reuse-local-casts)))
                                (miricl::native-link-validate engine candidate)
                                candidate)
                              packaged))
                         (t (miricl::compact-runtime-code engine bytes nil))))))
        (with-open-file (output original :direction :output :element-type '(unsigned-byte 8))
          (write-sequence bytes output))
        (dolist (candidate (remove-duplicates (remove nil (list result joins packaged)) :test #'equalp))
          (with-open-file (output optimized :direction :output :if-exists :supersede
                                           :element-type '(unsigned-byte 8))
            (write-sequence candidate output))
          (uiop:run-program (list "node" (namestring script) (format nil "verify-~A" fixture)
                                  (namestring original) (namestring optimized))
                            :output *standard-output* :error-output *error-output*)))))
  (let* ((raw (wasmtime:wat-to-wasm
                "(module (func $policy (param i32) (result i32 i32)
                   (local i32) local.get 0 local.set 1 local.get 1 local.get 1))"))
         (stripped (miricl::wasm-without-debug-names raw))
         (miricl-compiler::*wasm-outline-policies* (make-hash-table :test 'equal)))
    (wasmtime:with-engine (engine)
      (miricl::native-link-validate engine raw)
      (assert (eq raw (miricl-compiler::outline-wasm-module raw)))
      (loop for (space speed eligible-p) in '((2 1 nil) (3 3 nil) (3 1 t))
            for policy = `((declare (optimize (space ,space) (speed ,speed))))
            do (setf (gethash "policy" miricl-compiler::*wasm-outline-policies*)
                     (miricl-compiler::native-size-policy policy 25))
               (let ((candidate (miricl::compact-packaged-runtime-code engine raw nil)))
                 (if eligible-p
                     (assert (< (length candidate) (length stripped)))
                     (assert (equalp candidate stripped)))))))
  (let* ((miricl-compiler::*wasm-outline-policies* (make-hash-table :test 'equal))
         (original (merge-pathnames "helper-layout-original.wasm" directory))
         (compact (merge-pathnames "helper-layout-compact.wasm" directory))
         (combined (merge-pathnames "helper-layout-combined.wasm" directory))
         (first-helper 128)
         ;; Place the frequently called helper and the function used by
         ;; REF.FUNC beyond the short slots occupied by table entries.
         ;; A separate global initializer holds a function reference too.
         (padding (loop for i below (- first-helper 5) collect (format nil "$pad~D" i)))
         (explicit-entries (list* "$table-entry" "$call" "$tail" (rest padding)))
         (wat (with-output-to-string (out)
                (format out "(module
                  (table (export \"implicit\") 1 funcref)
                  (table $table (export \"table\") ~D funcref)
                  (elem (i32.const 0) func ~A)
                  (elem (table $table) (i32.const 0) func ~{~A~^ ~})
                  (global (export \"held\") funcref (ref.func $held))
                  ~{(global i32 (i32.const ~D))~%~}
                  (global $minimum (export \"minimum\") i64 (i64.const -9223372036854775808))
                  (func $table-entry (result i32) i32.const 77)
                  (func $held (result i32) i32.const 88)
                  (func $cold (export \"cold\") (result i32) i32.const 17)
                  (export \"minimumAlias\" (global $minimum))
                  (export \"coldAlias\" (func $cold))
                  (func $call (export \"call\") (param i32) (result i32)"
                  (length explicit-entries) (first padding) explicit-entries
                  ;; The aliases alone justify moving $minimum to a short slot.
                  (loop for i below (1- first-helper) collect i))
                (write-string " call $taken drop" out)
                (dotimes (i 8) (write-string " local.get 0 call $helper drop" out))
                ;; Both vectors carry opcode-looking bytes. Their shuffled
                ;; first lane contributes to the input of the relocated call.
                (write-string " local.get 0
                   v128.const i8x16 1 16 210 35 36 11 12 13 32 33 34 251 253 127 128 255
                   v128.const i8x16 11 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
                   i8x16.shuffle 16 13 12 11 10 9 8 7 6 5 4 3 2 1 0 31
                   i8x16.extract_lane_u 0 i32.add
                   call $helper call $cold i32.add)
                   (func $tail (export \"tail\") (param i32) (result i32) local.get 0 return_call $helper)" out)
                (dolist (name padding) (format out " (func ~A)" name))
                (write-string "
                  (func $helper (param i32) (result i32) local.get 0 i32.const 3 i32.add)
                  (func $taken (export \"taken\") (result i32) call $value)
                  (func $value (result i32) i32.const 99)
                  (func (export \"reference\") (result funcref) ref.func $taken)
                  (func $keep (param externref) (result externref) local.get 0)
                  (func (export \"nullGet\") (param $ref externref) (result i32 externref)
                    (local $kept externref)
                    block $exit (result i32)
                      block
                        i32.const 37
                        local.get $ref
                        ref.is_null
                        br_if $exit
                        local.get $ref
                        call $keep
                        local.set $kept
                        drop
                      end
                      i32.const 41
                    end
                    local.get $kept)
                  (func (export \"nullTee\") (param $ref externref) (param $old externref)
                    (result i32 externref externref)
                    (local $kept externref)
                    block $exit (result i32)
                      block
                        i32.const 43
                        local.get $ref
                        local.tee $old
                        ref.is_null
                        br_if $exit
                        local.get $old
                        call $keep
                        local.set $kept
                        drop
                      end
                      i32.const 47
                    end
                    call $helper
                    local.get $kept
                    local.get $old)
                  (func (export \"nullDifferent\") (param $tested externref) (param $selected externref)
                    (result i32 externref)
                    (local $kept externref)
                    block $exit (result i32)
                      i32.const 51
                      local.get $tested
                      ref.is_null
                      br_if $exit
                      local.get $selected
                      call $keep
                      local.set $kept
                      drop
                      i32.const 53
                    end
                    local.get $kept))" out)))
         (named (wasmtime:wat-to-wasm wat))
         (bytes (miricl::wasm-without-debug-names named)))
    (wasmtime:with-engine (engine)
      (miricl::native-link-validate engine bytes)
      (let* ((result (miricl::compact-runtime-code engine bytes first-helper :compact-storage-p t))
             (branches (miricl-compiler::compact-linked-wasm-code bytes nil))
             (layout (miricl-compiler::compact-linked-wasm-code bytes first-helper
                       :policies (miricl-compiler::linked-module-function-policies named)))
             (custom (coerce (miricl::wasm-with-custom-section bytes "unknown.fixture" #(0))
                             '(simple-array (unsigned-byte 8) (*)))))
        (miricl::native-link-validate engine result)
        (miricl::native-link-validate engine branches)
        (miricl::native-link-validate engine layout)
        (assert (< (length result) (length layout) (length branches) (length bytes)))
        (miricl::native-link-validate engine custom)
        (assert (equalp custom (miricl::compact-runtime-code engine custom first-helper)))
        (loop for file in (list original compact combined) for contents in (list bytes layout result) do
          (with-open-file (output file :direction :output :element-type '(unsigned-byte 8))
            (write-sequence contents output)))))
    (uiop:run-program (list "node" (namestring script)
                            "verify-helper-layout" (namestring original) (namestring compact) (namestring combined))
                      :output *standard-output* :error-output *error-output*)))
