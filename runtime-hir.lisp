;;;; Register execution for compact HIR. Code is validated and privately copied
;;;; before it becomes callable; representation-sensitive values are checked.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun hir-field (object index)
  `(array.get $vector (call $vector-data ,object) (i32.const ,index)))
(defun hir-input (index &optional raw)
  ;; Read the operand's register directly. Gathering all operands into a
  ;; second object array adds a copy to every instruction and retains values
  ;; unnecessarily across calls. The shared decoder supplies checked IDs.
  (let ((form `(array.get $objects (local.get $registers)
                 (array.get $digits (local.get $decoded)
                   ,(if (integerp index) `(i32.const ,index) index)))))
    (if raw form `(call $hir-lisp-value ,form))))
(defun hir-literal () '(array.get $vector (local.get $literals) (local.get $a)))
(defun hir-native (function &rest args)
  (native-object `(call ,function ,@(mapcar #'native-external args))))
(defun hir-context-input () `(extern.convert_any (call $hir-context ,(hir-input 0 t))))
(defun hir-list-inputs (start &optional groups)
  `(call $hir-input-list (local.get $registers) (local.get $decoded) (i32.const ,start) (local.get $count)
     (i32.const ,(if groups 1 0))))
(defun hir-ieee-mode ()
  ;; Both decoders retain the instruction's two high SAFETY bits.
  '(i32.lt_u (local.get $header) (i32.const 192)))

(defun hir-eval-apply-wat (name)
  `(call $eval-apply ,name ,(hir-list-inputs 2) ,(hir-ieee-mode)))

(defun hir-primary-call-wat (arity)
  ;; Reuse the native backend's checked, redefinition-aware small-call entries.
  ;; Only CALL-PRIMARY may discard additional values. Keep the actual callee
  ;; across the application checkpoint, including in an indirect call.
  (let* ((name '(local.get $value))
         (fallback (hir-eval-apply-wat name)))
    `(block $primary (result (ref null eq))
       (local.set $value ,(hir-input 1))
       ,@(when (or (null arity) (oddp arity))
           `((if (call $hir-constructor-p ,name (local.get $count) (local.get $link))
               (then (br $primary (call $hir-constructor ,name (local.get $registers)
                 (local.get $decoded) (local.get $count) ,(hir-ieee-mode)))))))
       ,(if arity
          `(if (result (ref null eq)) (i32.or (global.get $debug-evaluating)
                                        (call $ieee-dispatch-p ,name ,(hir-ieee-mode)))
             (then ,fallback)
             (else ,(apply #'hir-native (intern (format nil "$NATIVE-CALL~D" arity) :miricl)
               name (loop for i below arity collect (hir-input (+ 2 i))))))
          fallback))))
(defun hir-wat-sequence (&rest forms)
  (apply #'runtime-wat-sequence
    (mapcar (lambda (form) (if (consp form) (wat-string form) form)) (remove nil forms))))

(define-runtime-function $hir-invalid (($value :nullable-object) ($reason :nullable-object)) ()
  (:locals ($datum :nullable-object))
  ;; Private contexts are not Lisp objects and must never reach a Lisp printer.
  #@(if (call $lisp-value-p (local.get $value))
    (then (local.set $datum (local.get $value))))
  #@(drop (call $apply ,(clos-library-reference 'miricl-compiler::hir-code-error)
    (call $cons (local.get $datum) (call $cons (local.get $reason) (ref.null eq)))))
  #@(unreachable))

(define-runtime-function $hir-lisp-value (($value :nullable-object)) (:nullable-object)
  #@(if (i32.eqz (call $lisp-value-p (local.get $value)))
    (then (call $hir-invalid (local.get $value) ,(wat-text-literal "private context used as a Lisp value"))))
  #@(local.get $value))

(define-runtime-function $hir-context (($value :nullable-object)) ((ref $native-context))
  #@(if (i32.eqz (ref.test (ref $native-context) (local.get $value)))
    (then (call $hir-invalid (local.get $value) ,(wat-text-literal "expected a dynamic environment"))))
  #@(ref.cast (ref $native-context) (local.get $value)))

(define-runtime-function $hir-values (($value :nullable-object)) (:nullable-object)
  ;; Each caller has just admitted the root at HIR-INPUT.
  #@(call $check-apply-list (local.get $value))
  #@(local.get $value))

(define-runtime-function $hir-input-list
    (($registers (ref $objects)) ($decoded (ref $digits)) ($start i32) ($end i32) ($groups i32)) (:nullable-object)
  (:locals ($list :nullable-object) ($value :nullable-object))
  #@(block $done (loop $next (br_if $done (i32.le_u (local.get $end) (local.get $start)))
    (local.set $end (i32.sub (local.get $end) (i32.const 1)))
    (local.set $value ,(hir-input '(local.get $end)))
    (if (local.get $groups) (then (drop (call $hir-values (local.get $value)))))
    (local.set $list (call $cons (local.get $value) (local.get $list))) (br $next)))
  #@(local.get $list))

(define-runtime-function $hir-constructor-p
    (($name :nullable-object) ($count i32) ($link (ref null $debug-link))) (i32)
  ;; COUNT includes the environment and callee. Match the native constructor
  ;; ABI (one designator and up to seven key/value pairs). Other arities,
  ;; including an unpaired key, retain their ordinary application checks.
  #@(block $miss
    (br_if $miss (i32.ne (call $native-function-header-code (local.get $name)) (i32.const 2147483645)))
    (br_if $miss (i32.eqz (i32.and (local.get $count) (i32.const 1))))
    (br_if $miss (i32.gt_u (local.get $count) (i32.const 17)))
    (br_if $miss (global.get $debug-evaluating))
    (br_if $miss (i32.eqz (ref.is_null (local.get $link))))
    (br_if $miss (ref.is_null (global.get $constructor-plans)))
    (return (ref.eq (local.get $name) (call $function-binding ,(clos-library-reference 'make-instance)))))
  #@(i32.const 0))

(define-runtime-function $hir-constructor
    (($name :nullable-object) ($registers (ref $objects)) ($decoded (ref $digits)) ($count i32)
     ($ieee i32)) (:nullable-object)
  (:locals ($packet (ref $objects)) ($i i32) ($key :nullable-object) ($value :nullable-object))
  ;; Consume every checked input before service can reuse decoder scratch.
  ;; A three-argument hit compares its sole key directly, even with a packet.
  #@(local.set $count (i32.sub (local.get $count) (i32.const 2)))
  #@(local.set $packet (array.new_default $objects (local.get $count)))
  #@(local.set $i (local.get $count))
  #@(loop $next
    (local.set $i (i32.sub (local.get $i) (i32.const 1)))
    (array.set $objects (local.get $packet) (local.get $i) ,(hir-input '(i32.add (local.get $i) (i32.const 2))))
    (br_if $next (local.get $i)))
  #@(if (i32.eq (local.get $count) (i32.const 3))
    (then (local.set $key (array.get $objects (local.get $packet) (i32.const 1)))
          (local.set $value (array.get $objects (local.get $packet) (i32.const 2)))))
  #@(if (global.get $thread-active) (then (call $thread-checkpoint)))
  ;; Only the runtime's live owner and protocol checks authorize a hit.
  ;; A miss owes no further entry checkpoint and retains all arguments.
  #@(block $done (result (ref null eq))
    (br_on_non_null $done (call $constructor-site-call (local.get $name)
      (array.get $objects (local.get $packet) (i32.const 0)) (local.get $key) (local.get $value)
      (local.get $count) (local.get $packet)))
    (call $apply-ready-mode (local.get $name) (local.get $packet) (local.get $ieee))))

(define-runtime-function $hir-capture-vector
    (($registers (ref $objects)) ($decoded (ref $digits)) ($count i32)) (:nullable-object)
  (:locals ($data (ref $vector)) ($i i32))
  ;; Captures are already indexed operands. Construct their private vector
  ;; directly instead of allocating and then traversing a temporary list.
  #@(local.set $data (call $vector-allocate (local.get $count)))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
    (array.set $vector (local.get $data) (local.get $i) ,(hir-input '(local.get $i)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(local.get $data))

(define-runtime-function $hir-word (($bytes :nullable-object) ($pc i32)) (i32 i32)
  (:locals ($value i32) ($shift i32) ($byte i32))
  ;; Most compact register IDs and immediate operands occupy one byte. Keep
  ;; that checked path outside the shift/continuation loop; public readers
  ;; retain exactly the same bounds, byte and 31-bit overflow checks.
  #@(if (i32.ge_u (local.get $pc) (call $simple-string-length (local.get $bytes)))
    (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "truncated HIR operand"))))
  #@(local.set $byte (call $simple-string-code (local.get $bytes) (local.get $pc)))
  #@(local.set $pc (i32.add (local.get $pc) (i32.const 1)))
  #@(if (i32.lt_u (local.get $byte) (i32.const 128))
    (then (local.get $byte) (local.get $pc) (return)))
  #@(if (i32.gt_u (local.get $byte) (i32.const 255))
    (then (call $hir-invalid (call $int (local.get $byte)) ,(wat-text-literal "HIR operand exceeds 31 bits"))))
  #@(local.set $value (i32.and (local.get $byte) (i32.const 127)))
  #@(local.set $shift (i32.const 7))
  #@(loop $next
    (if (i32.ge_u (local.get $pc) (call $simple-string-length (local.get $bytes)))
      (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "truncated HIR operand"))))
    (local.set $byte (call $simple-string-code (local.get $bytes) (local.get $pc)))
    (if (i32.or (i32.gt_u (local.get $byte) (i32.const 255))
          (i32.and (i32.eq (local.get $shift) (i32.const 28)) (i32.ge_u (local.get $byte) (i32.const 8))))
      (then (call $hir-invalid (call $int (local.get $byte)) ,(wat-text-literal "HIR operand exceeds 31 bits"))))
    (local.set $pc (i32.add (local.get $pc) (i32.const 1)))
    (local.set $value (i32.or (local.get $value)
      (i32.shl (i32.and (local.get $byte) (i32.const 127)) (local.get $shift))))
    (local.set $shift (i32.add (local.get $shift) (i32.const 7)))
    (br_if $next (i32.ge_u (local.get $byte) (i32.const 128))))
  #@(local.get $value) #@(local.get $pc))

(define-runtime-function $hir-read-instruction
    (($bytes :nullable-object) ($pc i32) ($words (ref $digits))) (i32 i32 i32 i32 i32 i32)
  (:locals ($header i32) ($opcode i32) ($shape i32) ($output i32) ($count i32) ($i i32) ($word i32)
           ($a i32) ($b i32))
  #@(if (i32.ge_u (local.get $pc) (call $simple-string-length (local.get $bytes)))
    (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "invalid HIR decoder bounds"))))
  #@(local.set $header (call $simple-string-code (local.get $bytes) (local.get $pc)))
  #@(local.set $pc (i32.add (local.get $pc) (i32.const 1)))
  #@(local.set $opcode (i32.and (local.get $header) (i32.const 63)))
  #@(if (i32.or (i32.gt_u (local.get $header) (i32.const 255))
                (i32.ge_u (local.get $opcode) (array.len (global.get $hir-operation-shapes))))
    (then (call $hir-invalid (call $int (local.get $header)) ,(wat-text-literal "unknown HIR opcode"))))
  #@(local.set $shape (array.get $digits (global.get $hir-operation-shapes) (local.get $opcode)))
  #@(if (i32.and (local.get $shape) (i32.const 256))
    (then (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $output)
      (local.set $output (i32.add (local.get $output) (i32.const 1)))))
  #@(local.set $count (i32.and (local.get $shape) (i32.const 255)))
  ;; Fixed arities come from the operation table itself. Only encoded counts
  ;; need checking against the operation's input-count limits.
  #@(if (i32.eq (local.get $count) (i32.const 255))
    (then (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $count)
      (if (i32.or
          (i32.lt_u (local.get $count) (i32.and (i32.shr_u (local.get $shape) (i32.const 11)) (i32.const 15)))
          (i32.and (i32.ne (i32.shr_u (local.get $shape) (i32.const 15)) (i32.const 0))
            (i32.ge_u (local.get $count) (i32.shr_u (local.get $shape) (i32.const 15)))))
        (then (call $hir-invalid (call $int (local.get $count)) ,(wat-text-literal "invalid HIR operand count"))))))
  #@(if (i32.or (i32.gt_u (local.get $count) (array.len (local.get $words)))
                (i32.gt_u (local.get $count) (i32.sub (call $simple-string-length (local.get $bytes)) (local.get $pc))))
    (then (call $hir-invalid (call $int (local.get $count)) ,(wat-text-literal "truncated HIR inputs or insufficient decoder storage"))))
  #@(block $done (loop $inputs
    (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
    ;; The initial bounds check reserves one byte for every remaining input.
    ;; One-byte words preserve that invariant; after a longer word, check the
    ;; remaining reservation before the next direct byte read.
    (local.set $word (call $simple-string-code (local.get $bytes) (local.get $pc)))
    (if (i32.lt_u (local.get $word) (i32.const 128))
      (then (local.set $pc (i32.add (local.get $pc) (i32.const 1))))
      (else
        (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $word)
        (if (i32.gt_u (i32.sub (local.get $count) (i32.add (local.get $i) (i32.const 1)))
                     (i32.sub (call $simple-string-length (local.get $bytes)) (local.get $pc)))
          (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "truncated HIR operand"))))))
    (array.set $digits (local.get $words) (local.get $i) (local.get $word))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $inputs)))
  #@(if (i32.ge_u (i32.and (local.get $shape) (i32.const 1536)) (i32.const 512))
    (then (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $a)))
  #@(if (i32.ge_u (i32.and (local.get $shape) (i32.const 1536)) (i32.const 1024))
    (then (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $b)))
  ;; The execution loop consumes metadata directly. Only indexed operands
  ;; need scratch storage; the public reader still exposes its original API.
  #@(local.get $pc) #@(local.get $header) #@(local.get $output)
  #@(local.get $count) #@(local.get $a) #@(local.get $b))

(define-runtime-function $hir-cached-block
    (($key :nullable-object) ($slot i32) ($parameter i32) ($environment i32)
     ($bytes :nullable-object) ($words (ref $digits))) ((ref null $objects))
  (:locals ($map (ref $objects)) ($inputs (ref $digits))
           ($other i32) ($stamp i32) ($recent i32) ($bit i32) ($pc i32) ($start i32)
           ($header i32) ($output i32) ($count i32) ($a i32) ($b i32) ($marker i32))
  ;; Only small, revisited blocks enter the cache. Cold or larger blocks use
  ;; the ordinary checked reader; these are memory limits, not program limits.
  #@(if (i32.gt_u (call $simple-string-length (local.get $bytes)) (i32.const 1024))
    (then (return (ref.null $objects))))
  ;; First touches remember only two serials per set. A cold stream leaves
  ;; hot maps intact, while two alternating blocks can both qualify. A
  ;; serial collision can only trigger an earlier checked decode. Reusing
  ;; a decoded map always requires an exact descriptor match in HIR-EXECUTE.
  #@(local.set $stamp (call $vector-identity-word (ref.cast (ref $vector) (local.get $key))))
  #@(local.set $other (i32.add (local.get $slot) (i32.const 32)))
  #@(local.set $recent (array.get $digits (global.get $hir-cache-history) (local.get $slot)))
  #@(if (i32.and (i32.ne (local.get $recent) (local.get $stamp))
                 (i32.ne (array.get $digits (global.get $hir-cache-history) (local.get $other)) (local.get $stamp)))
    (then
      (array.set $digits (global.get $hir-cache-history) (local.get $other) (local.get $recent))
      (array.set $digits (global.get $hir-cache-history) (local.get $slot) (local.get $stamp))
      (return (ref.null $objects))))
  #@(local.set $map (array.new_default $objects (call $simple-string-length (local.get $bytes))))
  #@(block $done (loop $decode (br_if $done (i32.ge_u (local.get $pc) (call $simple-string-length (local.get $bytes))))
    (local.set $start (local.get $pc))
    ;; Block entries always start at PC zero. Keep a leading LOCATION on
    ;; its successor, indexed by the marker's PC. Encode index+1 so an
    ;; explicit clear survives. A second marker executes as an ordinary op.
    (local.set $marker (i32.const 0))
    (loop $read
      (call $hir-read-instruction (local.get $bytes) (local.get $pc) (local.get $words))
      (local.set $b) (local.set $a) (local.set $count)
      (local.set $output) (local.set $header) (local.set $pc)
      (if (i32.and (i32.eqz (local.get $marker)) (i32.eq (i32.and (local.get $header) (i32.const 63))
            (i32.const ,(position :location miricl-compiler::*hir-code-operations* :key #'first))))
        (then (local.set $marker (i32.add (local.get $a) (i32.const 1))) (br $read))))
    (local.set $inputs (if (result (ref $digits)) (local.get $count)
      (then (array.new_default $digits (local.get $count))) (else (global.get $hir-empty-inputs))))
    (array.copy $digits $digits (local.get $inputs) (i32.const 0) (local.get $words) (i32.const 0) (local.get $count))
    ;; The size limit and checked decoder bound PC and COUNT to 1024. Pack
    ;; their 11-bit fields with the 8-bit header and unsigned 32-bit output.
    (array.set $objects (local.get $map) (local.get $start)
      (struct.new $hir-decoded-instruction
        (i64.or (i64.extend_i32_u (local.get $header))
          (i64.or (i64.shl (i64.extend_i32_u (local.get $count)) (i64.const 8))
            (i64.or (i64.shl (i64.extend_i32_u (local.get $pc)) (i64.const 19))
              (i64.shl (i64.extend_i32_u (local.get $output)) (i64.const 30)))))
        (i64.or (i64.extend_i32_u (local.get $a))
          (i64.shl (i64.extend_i32_u (local.get $b)) (i64.const 32)))
        (local.get $inputs) (local.get $marker)))
    (br $decode)))
  ;; Construction neither calls Lisp nor yields. Publish only complete maps.
  ;; Successful admissions alternate destinations, including in a full set.
  #@(local.set $bit (i32.shl (i32.const 1) (local.get $slot)))
  #@(if (i32.and (global.get $hir-cache-victims) (local.get $bit))
    (then (local.set $slot (local.get $other))))
  #@(global.set $hir-cache-victims (i32.xor (global.get $hir-cache-victims) (local.get $bit)))
  #@(array.set $objects (global.get $hir-cache-keys) (local.get $slot) (local.get $key))
  #@(array.set $digits (global.get $hir-cache-registers) (local.get $slot) (local.get $parameter))
  #@(array.set $digits (global.get $hir-cache-registers) (i32.add (local.get $slot) (i32.const 64)) (local.get $environment))
  #@(array.set $objects (global.get $hir-cache-maps) (local.get $slot) (local.get $map))
  #@(local.get $map))

(define-runtime-function $hir-read-instruction-primitive (($args :nullable-object)) (:nullable-object)
  (:locals ($code :nullable-object) ($scratch :nullable-object) ($data (ref $vector))
           ($words (ref $digits)) ($pc i32) ($i i32) ($count i32)
           ($header i32) ($output i32) ($a i32) ($b i32))
  (wat-arity 3)
  #@(local.set $code (call $car (local.get $args)))
  #@(local.set $scratch (call $car (call $cdr (call $cdr (local.get $args)))))
  #@(if (i32.or (i32.ne (call $tag (local.get $code)) (i32.const ,(runtime-object-tag :string)))
                (i32.eqz (ref.test (ref $vector) (local.get $scratch))))
    (then (call $hir-invalid (local.get $code) ,(wat-text-literal "HIR decoder requires a byte string and scratch vector"))))
  #@(local.set $pc (call $natural-count (call $car (call $cdr (local.get $args)))))
  #@(local.set $data (call $vector-data (local.get $scratch)))
  #@(if (i32.lt_u (call $vector-length (local.get $data)) (i32.const 6))
    (then (call $hir-invalid (local.get $scratch) ,(wat-text-literal "invalid HIR decoder bounds"))))
  ;; Successful decoding cannot call Lisp or yield. A failed decode never
  ;; resumes, so nested debugger/compiler use cannot expose partial scratch.
  #@(local.set $words (ref.as_non_null (global.get $hir-decoder-words)))
  #@(if (i32.lt_u (array.len (local.get $words)) (i32.sub (call $vector-length (local.get $data)) (i32.const 6)))
    (then (local.set $words (array.new_default $digits (i32.sub (call $vector-length (local.get $data)) (i32.const 6))))
      (global.set $hir-decoder-words (local.get $words))))
  #@(call $hir-read-instruction
    (local.get $code) (local.get $pc) (local.get $words))
  #@(local.set $b) #@(local.set $a) #@(local.set $count)
  #@(local.set $output) #@(local.set $header) #@(local.set $pc)
  ;; The reusable native buffer can be larger than this caller's vector.
  ;; Check that vector before publishing any decoded fields into it.
  #@(if (i32.gt_u (local.get $count) (i32.sub (call $vector-length (local.get $data)) (i32.const 6)))
    (then (call $hir-invalid (local.get $scratch)
      ,(wat-text-literal "truncated HIR inputs or insufficient decoder storage"))))
  (runtime-wat-forms
    (loop for value in '((i32.and (local.get $header) (i32.const 63))
                        (i32.shr_u (local.get $header) (i32.const 6))
                        (local.get $output) (local.get $count) (local.get $a) (local.get $b))
          for index from 0 collect
      `(array.set $vector (local.get $data) (i32.const ,index)
        (call $int64 (i64.extend_i32_u ,value)))))
  #@(block $done (loop $copy (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
    (array.set $vector (local.get $data) (i32.add (local.get $i) (i32.const 6))
      (call $int64 (i64.extend_i32_u (array.get $digits (local.get $words) (local.get $i)))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $copy)))
  #@(call $int (local.get $pc)))

(define-runtime-function $hir-unpack-blocks (($code :nullable-object)) (:nullable-object)
  (:locals ($bytes :nullable-object) ($blocks (ref $vector))
           ($pc i32) ($count i32) ($i i32) ($parameter i32) ($environment i32) ($length i32))
  #@(if (i32.ne (call $tag (local.get $code)) (i32.const ,(runtime-object-tag :string)))
    (then (call $hir-invalid (local.get $code) ,(wat-text-literal "HIR block table must be a byte string"))))
  #@(local.set $bytes (local.get $code))
  #@(call $hir-word (local.get $bytes) (i32.const 0)) #@(local.set $pc) #@(local.set $count)
  #@(if (i32.gt_u (local.get $count) (i32.div_u
      (i32.sub (call $simple-string-length (local.get $bytes)) (local.get $pc)) (i32.const 3)))
    (then (call $hir-invalid (call $int (local.get $count)) ,(wat-text-literal "block count exceeds encoded HIR table"))))
  #@(local.set $blocks (call $vector-allocate (local.get $count)))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
    (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $parameter)
    (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $environment)
    (call $hir-word (local.get $bytes) (local.get $pc)) (local.set $pc) (local.set $length)
    (if (i32.gt_u (local.get $length) (i32.sub (call $simple-string-length (local.get $bytes)) (local.get $pc)))
      (then (call $hir-invalid (call $int (local.get $length)) ,(wat-text-literal "truncated HIR block code"))))
    (array.set $vector (local.get $blocks) (local.get $i)
      (array.new_fixed $vector 4 (call $int (local.get $parameter))
        (call $int (local.get $environment)) (call $simple-string-slice (local.get $bytes) (local.get $pc) (local.get $length)) (ref.null eq)))
    (local.set $pc (i32.add (local.get $pc) (local.get $length)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(if (i32.ne (local.get $pc) (call $simple-string-length (local.get $bytes)))
    (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "trailing HIR block table data"))))
  #@(local.get $blocks))

(define-runtime-function $hir-control-data
    (($registers (ref $objects)) ($decoded (ref $digits)) ($count i32) ($mode i32)) (:nullable-object)
  (:locals ($i i32) ($data :nullable-object))
  #@(if (i32.or (i32.eqz (local.get $mode)) (i32.eq (local.get $mode) (i32.const 3)))
    (then (return ,(hir-input 3))))
  #@(if (i32.and (i32.ge_u (local.get $mode) (i32.const 4)) (i32.le_u (local.get $mode) (i32.const 5)))
    (then
      (local.set $i (i32.const 6))
      (block $done (loop $options (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
        (drop (call $hir-values ,(hir-input '(local.get $i))))
        (local.set $i (i32.add (local.get $i) (i32.const 3))) (br $options)))))
  #@(if (i32.eq (local.get $mode) (i32.const 6))
    (then (drop (call $hir-values ,(hir-input 5)))))
  #@(call $hir-input-list (local.get $registers) (local.get $decoded)
    (i32.const 4) (local.get $count) (i32.const 0)))

(define-runtime-function $hir-function
    (($payload :nullable-object) ($index i32) ($captures :nullable-object)) (:nullable-object)
  ;; Only internal calls use this constructor. Public loading validates and
  ;; snapshots the wire; private compiler emission owns its executable payload.
  (wat-new-object #@(i32.const 8) :n #@(i32.const 2147483641)
    :f #@(f64.convert_i32_u (local.get $index)) :a #@(local.get $payload)
    :b #@(local.get $captures)
    :c (wat-fragment (wat-string (hir-field
         `(array.get $vector (call $vector-data ,(hir-field '(local.get $payload) 1)) (local.get $index)) 0)))))

(define-runtime-function $hir-function-recipe (($function :nullable-object)) (:nullable-object)
  (:locals ($code i32) ($mode i32) ($wire :nullable-object) ($doc :nullable-object)
           ($captures (ref $vector)) ($copy (ref $vector)))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8)) (then (return (ref.null eq))))
  #@(local.set $code (call $value-n (local.get $function)))
  #@(local.set $doc (call $function-documentation (local.get $function) (ref.null eq) (i32.const 0)))
  #@(if (i32.eq (local.get $code) (i32.const 2147483641))
    (then
      (local.set $wire (call $apply ,(clos-library-reference 'miricl-compiler::copy-hir-code)
        (call $cons (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) (ref.null eq))))
      (local.set $captures (call $vector-data (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))))
      (local.set $copy (call $vector-allocate (call $vector-length (local.get $captures))))
      (array.copy $vector $vector (local.get $copy) (i32.const 0) (local.get $captures) (i32.const 0)
        (call $vector-length (local.get $captures)))
      (return (array.new_fixed $vector 6 (call $int (i32.const 0)) (local.get $wire)
        (call $int (i32.trunc_f64_u (struct.get $obj $f (ref.cast (ref $obj) (local.get $function)))))
        (local.get $copy) (local.get $doc) (ref.null eq)))))
  #@(if (i32.eq (local.get $code) (i32.const 2147483644))
    (then
      (if (i32.eqz (ref.is_null (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))))
        (then (local.set $mode (call $natural-count (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))))))
      (return (array.new_fixed $vector 5 (call $int (i32.const 1))
        (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) (call $int (local.get $mode)) (local.get $doc) (ref.null eq)))))
  #@(ref.null eq))

(define-runtime-function $hir-function-restore
    (($operation i32) ($function :nullable-object) ($recipe :nullable-object)) (:nullable-object)
  (:locals ($checked :nullable-object) ($data (ref $vector)) ($kind i32) ($index i32)
           ($payload :nullable-object) ($descriptor (ref $vector)) ($doc :nullable-object))
  #@(if (i32.eqz (local.get $operation))
    (then
      (local.set $checked (call $apply ,(clos-library-reference 'miricl-compiler::validate-hir-function-recipe)
        (call $cons (local.get $function) (call $cons (call $symbol (i32.const 1)) (ref.null eq)))))
      (local.set $data (call $vector-data (local.get $checked)))
      (return ,(wat-new-object #@(i32.const 8) :n #@(i32.const 2147483640)
        :f #@(f64.convert_i32_u (call $natural-count (array.get $vector (local.get $data) (i32.const 1))))
        :a #@(array.get $vector (local.get $data) (i32.const 0))))))
  #@(if (i32.ne (local.get $operation) (i32.const 1))
    (then (call $hir-invalid (local.get $recipe) ,(wat-text-literal "invalid function restoration operation"))))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8))
    (then (call $hir-invalid (local.get $function) ,(wat-text-literal "invalid function restoration shell"))))
  #@(if (i32.ne (call $value-n (local.get $function)) (i32.const 2147483640))
    (then (call $hir-invalid (local.get $function) ,(wat-text-literal "function restoration shell is already initialized"))))
  #@(local.set $checked (call $apply ,(clos-library-reference 'miricl-compiler::validate-hir-function-recipe)
    (call $cons (local.get $recipe) (ref.null eq))))
  #@(local.set $data (call $vector-data (local.get $checked)))
  #@(local.set $kind (call $natural-count (array.get $vector (local.get $data) (i32.const 0))))
  #@(local.set $index (call $natural-count (array.get $vector (local.get $data) (i32.const 2))))
  #@(if (i32.or
      (i32.ne (local.get $kind) (call $natural-count (struct.get $obj $a (ref.cast (ref $obj) (local.get $function)))))
      (f64.ne (f64.convert_i32_u (local.get $index)) (struct.get $obj $f (ref.cast (ref $obj) (local.get $function)))))
    (then (call $hir-invalid (local.get $recipe) ,(wat-text-literal "function recipe disagrees with its shell"))))
  #@(if (i32.eqz (local.get $kind))
    (then
      (local.set $payload (array.get $vector (local.get $data) (i32.const 1)))
      (local.set $descriptor (call $vector-data (array.get $vector
        (call $vector-data ,(hir-field '(local.get $payload) 1)) (local.get $index))))
      (struct.set $obj $a (ref.cast (ref $obj) (local.get $function)) (local.get $payload))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $function)) (array.get $vector (local.get $data) (i32.const 3)))
      (struct.set $obj $c (ref.cast (ref $obj) (local.get $function)) (array.get $vector (local.get $descriptor) (i32.const 0)))
      (local.set $doc (array.get $vector (local.get $data) (i32.const 4)))
      (struct.set $obj $n (ref.cast (ref $obj) (local.get $function)) (i32.const 2147483641)))
    (else
      (struct.set $obj $a (ref.cast (ref $obj) (local.get $function)) (array.get $vector (local.get $data) (i32.const 1)))
      (struct.set $obj $b (ref.cast (ref $obj) (local.get $function))
        (if (result (ref null eq)) (local.get $index) (then (call $int (local.get $index))) (else (ref.null eq))))
      (local.set $doc (array.get $vector (local.get $data) (i32.const 3)))
      (struct.set $obj $n (ref.cast (ref $obj) (local.get $function)) (i32.const 2147483644))))
  #@(if (i32.eqz (ref.is_null (local.get $doc)))
    (then (drop (call $function-documentation (local.get $function) (local.get $doc) (i32.const 1)))))
  #@(call $clear-values)
  #@(local.get $function))

(define-runtime-function $hir-load (($args :nullable-object)) (:nullable-object)
  (:locals ($payload :nullable-object))
  (wat-arity 1)
  #@(local.set $payload (call $apply ,(clos-library-reference 'miricl-compiler::validate-hir-code)
    (local.get $args)))
  #@(call $hir-function (local.get $payload) (i32.const 0)
    (call $vector-allocate (i32.const 0))))

(define-runtime-function $hir-load-checked (($args :nullable-object)) (:nullable-object)
  ;; Private compiler kernel: HIR-UNIT-FUNCTION supplies freshly emitted
  ;; executable descriptors with exclusive ownership. Never route public
  ;; LOAD-HIR-CODE or caller-supplied wire payloads through this constructor.
  (wat-arity 1)
  #@(call $hir-function (call $car (local.get $args)) (i32.const 0)
    (call $vector-allocate (i32.const 0))))

(defun hir-read-word (local)
  (hir-wat-sequence
    #@(call $hir-word (ref.as_non_null (local.get $bytes)) (local.get $pc))
    #@(local.set $pc) `(local.set ,local)))

;; Session-only records are associated by exact map identity in a bounded
;; ring outside *CORE-ROOT-NAMES*. No key or pointer to the session is ever
;; stored in code. Lookup runs only on inspection, reconstruction and copy.
(define-runtime-function $transient-locations
    (($key :nullable-object) ($table :nullable-object)) (:nullable-object)
  (:locals ($token (ref $vector)) ($slot i32) ($count i32))
  #@(local.set $token (call $vector-data (local.get $key)))
  (wat-fail-when #@(i32.ne (call $vector-length (local.get $token)) (i32.const 4)) :malformed-form)
  #@(if (ref.is_null (local.get $table))
    (then
      (local.set $count (global.get $location-size))
      (block $done (loop $find
        (br_if $done (i32.eqz (local.get $count)))
        (local.set $count (i32.sub (local.get $count) (i32.const 1)))
        (local.set $slot (i32.and (i32.add (global.get $location-first) (local.get $count)) (i32.const 511)))
        (if (ref.eq (local.get $token) (array.get $objects (global.get $location-keys) (local.get $slot)))
          (then (return (array.get $objects (global.get $location-tables) (local.get $slot)))))
        (br $find)))
      (return (ref.null eq))))
  #@(local.set $count (call $vector-length (call $vector-data (local.get $table))))
  (wat-fail-when #@(i32.or (i32.ne (local.get $count)
      (call $natural-count (array.get $vector (local.get $token) (i32.const 3))))
    (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 4095))) :malformed-form)
  #@(block $room (loop $evict
    (br_if $room (i32.and (i32.lt_u (global.get $location-size) (i32.const 512))
      (i32.le_u (i32.add (global.get $location-weight) (local.get $count)) (i32.const 32768))))
    (local.set $slot (global.get $location-first))
    (global.set $location-weight (i32.sub (global.get $location-weight)
      (call $vector-length (call $vector-data (array.get $objects (global.get $location-tables) (local.get $slot))))))
    (array.set $objects (global.get $location-tables) (local.get $slot) (ref.null eq))
    (array.set $objects (global.get $location-keys) (local.get $slot) (ref.null eq))
    (global.set $location-first (i32.and (i32.add (local.get $slot) (i32.const 1)) (i32.const 511)))
    (global.set $location-size (i32.sub (global.get $location-size) (i32.const 1)))
    (br $evict)))
  #@(local.set $slot (i32.and (i32.add (global.get $location-first) (global.get $location-size)) (i32.const 511)))
  #@(array.set $objects (global.get $location-keys) (local.get $slot) (local.get $token))
  #@(array.set $objects (global.get $location-tables) (local.get $slot) (local.get $table))
  #@(global.set $location-size (i32.add (global.get $location-size) (i32.const 1)))
  #@(global.set $location-weight (i32.add (global.get $location-weight) (local.get $count)))
  #@(local.get $token))

;; Wrap only a marked activation. The ring already saves, replaces and
;; restores a complete slot on tail calls, thread switches, ordinary return
;; and unwinding, including an overwritten outer slot. A private sentinel
;; distinguishes this node from a symbol, closure or invalid designator.
(define-runtime-function $located-frame-p (($frame :nullable-object)) (i32)
  #@(if (ref.test (ref $obj) (local.get $frame))
    (then (return (ref.eq (struct.get $obj $c (ref.cast (ref $obj) (local.get $frame)))
                      (global.get $location-marker)))))
  #@(i32.const 0))

(define-runtime-function $frame-owner (($frame :nullable-object)) (:nullable-object)
  #@(if (call $located-frame-p (local.get $frame))
    (then (return (struct.get $obj $a (ref.cast (ref $obj) (local.get $frame))))))
  #@(local.get $frame))

(define-runtime-function $frame-location (($frame :nullable-object)) (:nullable-object)
  (:locals ($entry (ref $obj)) ($index i32))
  #@(if (call $located-frame-p (local.get $frame))
    (then
      (local.set $entry (ref.cast (ref $obj) (local.get $frame)))
      (local.set $index (struct.get $obj $n (local.get $entry)))
      (if (local.get $index)
        (then (return (call $cons (ref.i31 (local.get $index)) (struct.get $obj $b (local.get $entry))))))))
  #@(ref.null eq))

(define-runtime-function $set-frame-location
    (($function :nullable-object) ($descriptor (ref null $vector)) ($index i32)) ()
  (:locals ($map (ref null $vector)) ($frame :nullable-object) ($slot i32) ($count i32)
           ($raw :nullable-object) ($debug (ref $vector)) ($source (ref null $vector)))
  ;; A callback can replace the source map. Read both live links even
  ;; when repeating a site. Only the implicit block clear has no map.
  #@(if (i32.eqz (ref.is_null (local.get $descriptor)))
    (then
      (local.set $debug (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 6))))
      ,(wat-fail-when #@(i32.le_u (call $vector-length (local.get $debug)) (i32.const 3)) :malformed-form)
      (local.set $source (call $vector-data (array.get $vector (local.get $debug) (i32.const 3))))))
  (set-frame-location-wat '(local.get $source)))

(defun hir-publish-location-wat (index)
  `(call $set-frame-location (local.get $function) (local.get $descriptor)
     (local.tee $location ,index)))

(defun hir-tick-wat ()
  `(block
    (local.set $ticks (i32.add (local.get $ticks) (i32.const 1)))
    (if (i32.eqz (i32.and (local.get $ticks) (i32.const 255)))
      (then ,(interpreter-checkpoint-wat)))))

(defun hir-operation-wat (opcode &optional call-arity)
  (let ((result nil) (effects nil))
    (case opcode
      (:location (push (hir-publish-location-wat '(local.get $a)) effects))
      ((:debug-step :debug-resume)
       (push `(call $hir-debug-site (local.get $link)
         (if (result (ref null eq)) (local.get $a)
           (then (array.get $vector (call $vector-data ,(hir-field '(array.get $vector (local.get $descriptor) (i32.const 6)) 2))
             (i32.sub (local.get $a) (i32.const 1)))) (else (ref.null eq)))
         (local.get $registers) (local.get $captures) (i32.const ,(if (eq opcode :debug-step) 1 0))) effects))
      (:poll (push #@(call $native-poll) effects))
      (:constant (setf result (hir-literal)))
      ((:argument :argument-present :rest-argument :dynamic-rest-argument)
       (setf result (native-object `(call ,(case opcode
                                           (:argument '$native-argument)
                                           (:argument-present '$native-argument-present)
                                           (otherwise '$native-rest-argument))
         (extern.convert_any (local.get $args)) (local.get $a)))))
      (:check-arguments (push #@(call $native-check-arguments (extern.convert_any (local.get $args))
        (local.get $a) (i32.sub (local.get $b) (i32.const 1))) effects))
      ((:keyword-present :keyword-argument)
       (setf result (native-object `(call ,(if (eq opcode :keyword-present)
                                             '$native-keyword-present '$native-keyword-argument)
         (extern.convert_any (local.get $args)) (local.get $a)
         (extern.convert_any (array.get $vector (local.get $literals) (local.get $b)))))))
      (:check-keywords
       (let ((descriptor '(array.get $vector (local.get $literals) (local.get $b))))
         (push `(call $native-check-keywords (extern.convert_any (local.get $args)) (local.get $a)
           (extern.convert_any (call $car ,descriptor))
           (i32.eqz (ref.is_null (call $car (call $cdr ,descriptor))))) effects)))
      (:truth (setf result `(call $bool (i32.eqz (ref.is_null ,(hir-input 0))))))
      (:copy (setf result (hir-input 0)))
      ((:function-reference :function-reference-inline :function-reference-notinline)
       (setf result `(call $fdefinition ,(hir-literal))))
      (:global-read (setf result `(call $symbol-value ,(hir-literal))))
      (:global-write (setf result `(call $set-symbol-value ,(hir-literal) ,(hir-input 1))))
      (:dynamic-bind (setf result (native-object `(call $native-bind ,(hir-context-input)
        (extern.convert_any ,(hir-literal)) (extern.convert_any ,(hir-input 1))))))
      (:environment-restore (push `(call $native-restore-environment ,(hir-context-input)) effects))
      ((:values :list) (setf result (hir-list-inputs 0)))
      (:values-list (setf result (hir-input 0)))
      ((:value-ref :checked-argument) (setf result (native-object `(call $native-argument
        (extern.convert_any (call $hir-values ,(hir-input 0))) (local.get $a)))))
      (:cell-new (setf result `(call $make-cell (i32.const 0) ,(hir-input 0))))
      (:primary (setf result `(call $car ,(hir-input 0))))
      (:cell-read (setf result `(array.get $vector (call $require-cell ,(hir-input 0)) (i32.const 1))))
      (:cell-write
       (push `(array.set $vector (call $require-cell ,(hir-input 0)) (i32.const 1)
                (local.tee $value ,(hir-input 1))) effects)
       (setf result '(local.get $value)))
      (:call (setf result `(call $value-list ,(hir-eval-apply-wat (hir-input 1)))))
      (:call-primary (setf result (hir-primary-call-wat call-arity)))
      (:capture (setf result '(array.get $vector (local.get $captures) (local.get $a))))
      (:closure (setf result `(call $hir-function (local.get $payload) (local.get $a)
        (call $hir-capture-vector (local.get $registers) (local.get $decoded) (local.get $count)))))
      (:check-apply-list (push `(drop (call $checked-apply-tail ,(hir-input 0))) effects))
      (:check-apply-arguments (push `(drop (call $check-apply-arguments ,(hir-input 0) (local.get $a))) effects))
      (:block-enter (setf result (native-object `(call $native-block-enter ,(hir-context-input)))))
      (:block-environment
       (push `(local.set $value ,(hir-input 0)) effects)
       (push (wat-fail-when #@(i32.ne (call $tag (local.get $value)) (i32.const 21)) :malformed-form) effects)
       (setf result (hir-native '$native-block-environment '(local.get $value))))
      (:control-call
       (setf result (native-object `(call $native-control ,(hir-context-input) (local.get $a)
         (extern.convert_any ,(hir-input 1))
         (extern.convert_any (call $hir-control-data (local.get $registers) (local.get $decoded)
           (local.get $count) (i32.and (local.get $a) (i32.const 7))))
         (extern.convert_any ,(hir-input 2))))))
      (:restart-signal (setf result (native-object `(call $native-restart-signal ,(hir-context-input)
        (local.get $a) (extern.convert_any ,(hir-list-inputs 2)) (extern.convert_any ,(hir-input 1))))))
      (:multiple-value-call (setf result (native-object `(call $native-multiple-value-call-mode ,(hir-context-input)
        (extern.convert_any ,(hir-input 1)) (extern.convert_any ,(hir-list-inputs 2 t)) ,(hir-ieee-mode)))))
      (:branch
       (push `(local.set $block (select (local.get $a) (local.get $b)
         (i32.eqz (ref.is_null ,(hir-input 0))))) effects)
       (push '(local.set $enter (i32.const 1)) effects))
      ((:jump :checked-jump)
       (push '(local.set $block (local.get $a)) effects)
       (push `(local.set $incoming (if (result (ref null eq)) (local.get $count)
         (then ,(if (eq opcode :checked-jump) `(call $hir-values ,(hir-input 0)) (hir-input 0)))
         (else (ref.null eq)))) effects)
       (push '(local.set $enter (i32.const 1)) effects))
      ;; A validated register can still contain a caller-owned list.
      (:return (push `(return (call $snapshot-values (call $hir-values ,(hir-input 0)))) effects))
      (:block-return
       (push `(local.set $incoming (if (result (ref null eq)) (i32.eq (local.get $count) (i32.const 3))
         (then (call $hir-values ,(hir-input 2))) (else (ref.null eq)))) effects)
       (push `(local.set $value ,(hir-input 1)) effects)
       (push (wat-fail-when #@(i32.ne (call $tag (local.get $value)) (i32.const 21)) :malformed-form) effects)
       ;; A nonlocal exit can cross arbitrary cleanup code before its
       ;; receiver sees these values. Retain the checked elements by identity.
       (push `(if (i32.eqz (local.get $a))
         (then (call $native-block-return (extern.convert_any (local.get $value))
           (extern.convert_any (call $copy-checked-spine (local.get $incoming)))))
         (else (local.set $block (i32.sub (local.get $a) (i32.const 1)))
           (local.set $enter (i32.const 1)))) effects))
      (:throw (push `(call $native-throw ,(hir-context-input) (extern.convert_any ,(hir-input 1))
        (extern.convert_any (call $copy-checked-spine (call $hir-values ,(hir-input 2))))) effects))
      (:unreachable (push (wat-fail :control-error) effects)))
    (hir-wat-sequence (apply #'hir-wat-sequence (nreverse effects))
      (when result `(array.set $objects (local.get $registers)
        (local.get $output) ,result))
      ;; The dispatcher and nonlocal landing path establish one value. These
      ;; operations either leave that state alone or, for the shared control
      ;; helpers, already clear the ambient packet before returning.
      (unless (member opcode '(:location :constant :argument :argument-present :rest-argument :dynamic-rest-argument :check-arguments
                               :keyword-present :keyword-argument :check-keywords :truth
                               :values :values-list :list :value-ref :checked-argument
                               :cell-new :cell-read :cell-write :primary :copy :capture :closure
                               :control-call :restart-signal
                               :check-apply-list :check-apply-arguments :branch :jump :checked-jump :poll))
        #@(call $clear-values))
      #@(br $next))))

(defun hir-dispatch-wat ()
  ;; Named labels make dispatch independent of the nesting depth of each
  ;; operation. BR_TABLE avoids a linear opcode comparison chain.
  (let* ((names (loop for i below (length miricl-compiler::*hir-code-operations*)
                     collect (intern (format nil "$HIR-OP-~D" i) :miricl)))
         (body `(br_table ,@names $invalid (local.get $opcode))))
    (loop for spec across miricl-compiler::*hir-code-operations* for name in names do
      (setq body `(block (block ,name ,body)
        ,(hir-operation-wat (first spec)
          (when (and (eq (first spec) :call-primary) (eql (second spec) (third spec)))
            (- (second spec) 2))))))
    `(block $invalid ,body)))

(define-runtime-function $hir-execute
    (($function :nullable-object) ($args :nullable-object) ($descriptor (ref $vector)) ($link (ref null $debug-link))) (:nullable-object)
  (:locals ($payload :nullable-object) ($blocks (ref $vector))
           ($literals (ref $vector)) ($captures (ref $vector)) ($registers (ref $objects))
           ($decoded (ref $digits)) ($targets (ref $vector)) ($block-data (ref $vector))
           ($base i32) ($slot i32) ($key :nullable-object) ($parameter i32) ($environment i32)
           ($bytes :nullable-object) ($pc i32) ($block i32) ($enter i32) ($opcode i32) ($header i32)
           ($cache (ref null $objects)) ($instruction (ref $hir-decoded-instruction)) ($info i64) ($attributes i64)
           ($output i32) ($count i32) ($a i32) ($b i32) ($i i32) ($word i32)
           ($value :nullable-object) ($incoming :nullable-object) ($ticks i32) ($location i32))
  #@(local.set $payload (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))))
  #@(local.set $blocks (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 5))))
  ;; Consecutive blocks span distinct sets. A short loop and a short callee
  ;; can coexist even when their block tables map to the same base.
  #@(local.set $base (i32.shr_u (i32.mul (call $vector-identity-word (local.get $blocks))
    (i32.const 0x9e3779b9)) (i32.const 27)))
  #@(local.set $literals (call $vector-data ,(hir-field '(local.get $payload) 0)))
  #@(local.set $captures (call $vector-data (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))))
  #@(local.set $registers (array.new_default $objects
    (call $natural-count (array.get $vector (local.get $descriptor) (i32.const 1)))))
  ;; Gathering operands cannot yield or call Lisp. Every input is consumed
  ;; before invoking a callee or safepoint, and decoded metadata lives in
  ;; locals. Nested calls and other threads may therefore reuse this buffer;
  ;; the next instruction decodes it again before reading any operands.
  #@(local.set $decoded (ref.as_non_null (global.get $hir-decoder-words)))
  #@(local.set $word (call $natural-count (array.get $vector (local.get $descriptor) (i32.const 7))))
  #@(if (i32.lt_u (array.len (local.get $decoded)) (local.get $word))
    (then (local.set $decoded (array.new_default $digits (local.get $word)))
      (global.set $hir-decoder-words (local.get $decoded))))
  #@(local.set $targets (call $vector-data (array.get $vector (local.get $descriptor) (i32.const 8))))
  #@(array.set $objects (local.get $registers)
    (call $natural-count (array.get $vector (local.get $descriptor) (i32.const 2)))
    ,(native-object '(call $native-environment)))
  #@(local.set $block (call $natural-count (array.get $vector (local.get $descriptor) (i32.const 3))))
  #@(local.set $enter (i32.const 1))
  #@(loop $resume
    (block $failed
      (try_table (catch $transfer $failed)
        (loop $next
          ,(hir-tick-wat)
          (if (local.get $enter)
            (then
              ;; Every block starts a new run, including nonlocal landings.
              (if (local.get $location)
                (then (call $set-frame-location (local.get $function) (ref.null $vector) (i32.const 0))
                      (local.set $location (i32.const 0))))
              ;; Both the checked loader and the compiler own these private
              ;; descriptors. Match the exact descriptor before using its
              ;; decoded map and register IDs. Keep all live state in locals.
              (local.set $key (array.get $vector (local.get $blocks) (local.get $block)))
              (local.set $slot (i32.and (i32.add (local.get $base) (local.get $block)) (i32.const 31)))
              (block $ready
                (block $cold
                  (if (i32.eqz (ref.eq (array.get $objects (global.get $hir-cache-keys) (local.get $slot)) (local.get $key)))
                    (then
                      (local.set $slot (i32.add (local.get $slot) (i32.const 32)))
                      (br_if $cold (i32.eqz (ref.eq (array.get $objects (global.get $hir-cache-keys) (local.get $slot)) (local.get $key))))))
                  (local.set $cache (ref.cast (ref $objects)
                    (br_on_null $cold (array.get $objects (global.get $hir-cache-maps) (local.get $slot)))))
                  (local.set $parameter (array.get $digits (global.get $hir-cache-registers) (local.get $slot)))
                  (local.set $environment (array.get $digits (global.get $hir-cache-registers)
                    (i32.add (local.get $slot) (i32.const 64))))
                  (br $ready))
                (local.set $cache (ref.null $objects))
                (local.set $block-data (call $vector-data (local.get $key)))
                (local.set $parameter (call $natural-count (array.get $vector (local.get $block-data) (i32.const 0))))
                (local.set $environment (call $natural-count (array.get $vector (local.get $block-data) (i32.const 1))))
                (local.set $bytes (array.get $vector (local.get $block-data) (i32.const 2))))
              (if (local.get $parameter) (then (array.set $objects (local.get $registers)
                (i32.sub (local.get $parameter) (i32.const 1)) (local.get $incoming))))
              (if (local.get $environment) (then (call $native-restore-environment (extern.convert_any
                (call $hir-context (array.get $objects (local.get $registers) (i32.sub (local.get $environment) (i32.const 1))))))))
              (if (ref.is_null (local.get $cache))
                (then
                  (local.set $decoded (ref.as_non_null (global.get $hir-decoder-words)))
                  (local.set $cache (call $hir-cached-block (local.get $key) (i32.and (local.get $slot) (i32.const 31))
                    (local.get $parameter) (local.get $environment) (local.get $bytes) (local.get $decoded)))))
              (local.set $pc (i32.const 0)) (local.set $enter (i32.const 0))))
          (if (ref.is_null (local.get $cache))
            (then
              (call $hir-read-instruction (ref.as_non_null (local.get $bytes)) (local.get $pc) (local.get $decoded))
              (local.set $b) (local.set $a) (local.set $count)
              (local.set $output) (local.set $header) (local.set $pc))
            (else
              (if (i32.ge_u (local.get $pc) (array.len (local.get $cache)))
                (then (call $hir-invalid (call $int (local.get $pc)) ,(wat-text-literal "invalid HIR decoder bounds"))))
              (local.set $instruction (ref.cast (ref $hir-decoded-instruction)
                (array.get $objects (local.get $cache) (local.get $pc))))
              ;; Preserve both service points, including a possible stop
              ;; after the marker. Only the private instruction survives
              ;; across that stop, never shared decoder scratch.
              (if (local.tee $a (struct.get $hir-decoded-instruction $marker (local.get $instruction)))
                (then
                  ,(hir-publish-location-wat '(i32.sub (local.get $a) (i32.const 1)))
                  ,(hir-tick-wat)))
              (local.set $info (struct.get $hir-decoded-instruction $info (local.get $instruction)))
              (local.set $attributes (struct.get $hir-decoded-instruction $attributes (local.get $instruction)))
              (local.set $decoded (struct.get $hir-decoded-instruction $inputs (local.get $instruction)))
              (local.set $header (i32.and (i32.wrap_i64 (local.get $info)) (i32.const 255)))
              (local.set $count (i32.and (i32.wrap_i64 (i64.shr_u (local.get $info) (i64.const 8))) (i32.const 2047)))
              (local.set $pc (i32.and (i32.wrap_i64 (i64.shr_u (local.get $info) (i64.const 19))) (i32.const 2047)))
              (local.set $output (i32.wrap_i64 (i64.shr_u (local.get $info) (i64.const 30))))
              (local.set $a (i32.wrap_i64 (local.get $attributes)))
              (local.set $b (i32.wrap_i64 (i64.shr_u (local.get $attributes) (i64.const 32))))))
          (local.set $opcode (i32.and (local.get $header) (i32.const 63)))
          (local.set $output (i32.sub (local.get $output) (i32.const 1)))
          ,(hir-dispatch-wat)
          ,(wat-fail :malformed-form))))
    ;; Resume a lexical RETURN-FROM or GO invoked by a captured closure.
    (local.set $i (i32.const 0))
    (block $foreign (loop $landing (br_if $foreign (i32.ge_u (local.get $i) (call $vector-length (local.get $targets))))
      (local.set $word (call $natural-count (array.get $vector (local.get $targets) (local.get $i))))
      (if (call $native-block-match (extern.convert_any (array.get $objects (local.get $registers) (local.get $word))))
        (then
          (local.set $incoming ,(native-object '(call $native-block-values)))
          (local.set $block (call $natural-count (array.get $vector (local.get $targets)
            (i32.add (local.get $i) (i32.const 1)))))
          (local.set $enter (i32.const 1)) (br $resume)))
      (local.set $i (i32.add (local.get $i) (i32.const 2))) (br $landing)))
    (throw $transfer))
  #@(unreachable))

(define-runtime-function $hir-debug-snapshot
    (($scope (ref $vector)) ($registers (ref $objects)) ($captures (ref $vector))) (:nullable-object)
  (:locals ($copy (ref $vector)) ($cells (ref $vector)) ($i i32) ($kind i32) ($index i32)
           ($value :nullable-object) ($name :nullable-object) ($type :nullable-object))
  #@(local.set $copy (call $vector-allocate (call $vector-length (local.get $scope))))
  #@(array.copy $vector $vector (local.get $copy) (i32.const 0) (local.get $scope) (i32.const 0) (call $vector-length (local.get $scope)))
  #@(local.set $cells (call $vector-allocate (i32.div_u (call $vector-length (local.get $scope)) (i32.const 4))))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (call $vector-length (local.get $scope))))
    (local.set $kind (call $natural-count (array.get $vector (local.get $scope) (local.get $i))))
    (local.set $index (call $natural-count (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 1)))))
    (local.set $value (ref.null eq))
    (if (i32.and (i32.ne (local.get $kind) (i32.const 4)) (i32.lt_u (local.get $kind) (i32.const 9)))
      (then
        (local.set $value (call $hir-lisp-value
          (if (result (ref null eq))
            (i32.or (i32.or (i32.eq (local.get $kind) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 3)))
              (i32.or (i32.eq (local.get $kind) (i32.const 6)) (i32.eq (local.get $kind) (i32.const 8))))
            (then (array.get $vector (local.get $captures) (local.get $index)))
            (else (array.get $objects (local.get $registers) (local.get $index))))))))
    (array.set $vector (local.get $cells) (i32.div_u (local.get $i) (i32.const 4)) (local.get $value))
    (array.set $vector (local.get $copy) (local.get $i)
      (call $int (if (result i32) (i32.ge_u (local.get $kind) (i32.const 9))
        (then (local.get $kind))
        (else (if (result i32) (i32.lt_u (local.get $kind) (i32.const 4))
        (then (i32.and (local.get $kind) (i32.const 2)))
        (else (if (result i32) (i32.eq (local.get $kind) (i32.const 4)) (then (i32.const 4))
          (else (select (i32.const 5) (i32.const 7) (i32.lt_u (local.get $kind) (i32.const 7)))))))))))
    (array.set $vector (local.get $copy) (i32.add (local.get $i) (i32.const 1))
      (call $int (i32.div_u (local.get $i) (i32.const 4))))
    (local.set $name (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 2))))
    (if (i32.eq (call $tag (local.get $name)) (i32.const 7))
      (then (array.set $vector (local.get $copy) (i32.add (local.get $i) (i32.const 2))
        (call $copy-spine (local.get $name) (i32.const 0)))))
    (local.set $type (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 3))))
    (if (i32.and (i32.lt_u (local.get $kind) (i32.const 9)) (i32.eq (call $tag (local.get $type)) (i32.const 7)))
      (then (array.set $vector (local.get $copy) (i32.add (local.get $i) (i32.const 3))
        (call $apply ,(clos-library-reference 'miricl-compiler::copy-hir-debug-type)
          (call $cons (local.get $type) (ref.null eq))))))
    (local.set $i (i32.add (local.get $i) (i32.const 4))) (br $next)))
  #@(array.new_fixed $vector 4 (local.get $copy)
    (local.get $cells) (call $vector-allocate (i32.const 0)) (ref.null eq)))

(define-runtime-function $hir-debug-environment
    (($scope (ref $vector)) ($registers (ref $vector)) ($captures (ref $vector))) (:nullable-object)
  (:locals ($i i32) ($kind i32) ($index i32) ($name :nullable-object) ($cell :nullable-object)
           ($binding :nullable-object) ($env :nullable-object) ($type :nullable-object))
  #@(local.set $i (call $vector-length (local.get $scope)))
  #@(block $done (loop $next (br_if $done (i32.eqz (local.get $i)))
    (local.set $i (i32.sub (local.get $i) (i32.const 4)))
    (local.set $kind (call $natural-count (array.get $vector (local.get $scope) (local.get $i))))
    (if (i32.ge_u (local.get $kind) (i32.const 9))
      (then (br $next)))
    (local.set $index (call $natural-count (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 1)))))
    (local.set $name (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 2))))
    (local.set $type (array.get $vector (local.get $scope) (i32.add (local.get $i) (i32.const 3))))
    (local.set $cell (ref.null eq))
    (if (i32.ne (local.get $kind) (i32.const 4))
      (then (local.set $cell
        (if (result (ref null eq))
          (i32.or (i32.or (i32.eq (local.get $kind) (i32.const 1)) (i32.eq (local.get $kind) (i32.const 3)))
            (i32.or (i32.eq (local.get $kind) (i32.const 6)) (i32.eq (local.get $kind) (i32.const 8))))
          (then (array.get $vector (local.get $captures) (local.get $index)))
          (else (array.get $vector (local.get $registers) (local.get $index)))))))
    (drop (call $hir-lisp-value (local.get $cell)))
    (if (i32.gt_u (local.get $kind) (i32.const 4))
      (then ,(wat-fail-when #@(i32.ne (call $tag (local.get $cell)) (i32.const 21)) :malformed-form)))
    (if (i32.le_u (local.get $kind) (i32.const 3))
      (then (drop (call $require-cell (local.get $cell)))))
    (if (i32.le_u (local.get $kind) (i32.const 1))
      (then
        (local.set $binding (call $environment-binding (i32.const 9) (call $id (local.get $name))
          (local.get $cell) (local.get $type) (ref.null eq) (local.get $name))))
      (else (if (i32.le_u (local.get $kind) (i32.const 3))
        (then
          (local.set $binding (call $node
            (if (result i32) (call $symbolp (local.get $name)) (then (i32.const 30)) (else (i32.const 32)))
            (call $id (if (result (ref null eq)) (call $symbolp (local.get $name))
              (then (local.get $name)) (else (call $car (call $cdr (local.get $name))))))
            (call $cell-value (local.get $cell)) (ref.null eq) (ref.null eq))))
        (else (if (i32.eq (local.get $kind) (i32.const 4))
          (then (local.set $binding (call $node (i32.const 9) (call $id (local.get $name))
            (ref.null eq) (local.get $type) (call $symbol (i32.const 1)))))
          (else (if (i32.le_u (local.get $kind) (i32.const 6))
            (then (local.set $binding (call $node (i32.const 9)
              (i32.sub (i32.const -1) (call $id (local.get $name))) (local.get $cell) (ref.null eq) (ref.null eq))))
            (else (local.set $binding (call $node (i32.const 9) (i32.const -2147483648)
              (call $node (i32.const 21) (i32.const 0) (local.get $name) (ref.null eq) (local.get $cell))
              (ref.null eq) (ref.null eq)))))))))))
    (local.set $env (call $cons (local.get $binding) (local.get $env))) (br $next)))
  #@(call $bind (local.get $env) ,(clos-library-reference '%debug-level) (call $int (i32.const 3))))

(define-runtime-function $hir-debug-site
    (($link (ref null $debug-link)) ($site :nullable-object) ($registers (ref $objects)) ($captures (ref $vector))
     ($step i32)) ()
  (:locals ($frame :nullable-object) ($data (ref $vector)) ($live (ref $vector)) ($entry :nullable-object) ($form :nullable-object))
  #@(if (ref.is_null (local.get $link)) (then (return)))
  #@(local.set $frame (struct.get $debug-link $car (local.get $link)))
  #@(local.set $data (call $vector-data (local.get $frame)))
  #@(global.set $debug-depth (call $natural-count (array.get $vector (local.get $data) (i32.const 3))))
  ;; A mixed-policy function can leave its DEBUG 3 region and keep running.
  ;; Do not present the departed site's locals to a later debugger stop.
  #@(struct.set $debug-link $site (local.get $link) (ref.null eq))
  #@(if (ref.is_null (local.get $site))
    (then
      (array.set $vector (local.get $data) (i32.const 1) (ref.null eq))
      (array.set $vector (local.get $data) (i32.const 2) (ref.null eq))
      (array.set $vector (local.get $data) (i32.const 6) (ref.null eq))
      (return)))
  #@(global.set $debug-depth (i32.add (i32.add (global.get $debug-depth) (i32.const 1))
    (call $natural-count ,(hir-field '(local.get $site) 5))))
  #@(local.set $form ,(hir-field '(local.get $site) 6))
  #@(array.set $vector (local.get $data) (i32.const 1) (local.get $form))
  #@(local.set $live (call $vector-data (call $hir-debug-snapshot
    (call $vector-data ,(hir-field '(local.get $site) 4)) (local.get $registers) (local.get $captures))))
  #@(array.set $vector (local.get $data) (i32.const 6) (local.get $live))
  #@(array.set $vector (local.get $data) (i32.const 2)
    (call $hir-debug-environment (call $vector-data (array.get $vector (local.get $live) (i32.const 0)))
      (call $vector-data (array.get $vector (local.get $live) (i32.const 1)))
      (call $vector-data (array.get $vector (local.get $live) (i32.const 2)))))
  #@(struct.set $debug-link $site (local.get $link) (local.get $live))
  #@(if (local.get $step)
    (then
      (local.set $entry (call $bool (ref.is_null (array.get $vector (local.get $data) (i32.const 4)))))
      (array.set $vector (local.get $data) (i32.const 4) (call $symbol (i32.const 1)))
      (drop (call $apply ,(clos-library-reference 'miricl-debugger::%before-form)
        (call $cons (local.get $frame) (call $cons (local.get $entry) (ref.null eq)))))
      (call $clear-values))))

(define-runtime-function $hir-apply (($function :nullable-object) ($args :nullable-object)) (:nullable-object)
  (:locals ($descriptor (ref $vector)) ($frame :nullable-object) ($saved :nullable-object)
           ($link (ref null $debug-link)) ($exit (ref $debug-exit)) ($scope-snapshot (ref $objects))
           ($arguments :nullable-object) ($original :nullable-object) ($invalid i32)
           ($depth i32) ($enabled i32) ($result :nullable-object) ($thrown i32))
  #@(local.set $descriptor (call $vector-data (array.get $vector
    (call $vector-data ,(hir-field '(struct.get $obj $a (ref.cast (ref $obj) (local.get $function))) 1))
    (i32.trunc_f64_u (struct.get $obj $f (ref.cast (ref $obj) (local.get $function)))))))
  #@(local.set $saved (global.get $debug-frames))
  #@(local.set $depth (global.get $debug-depth))
  #@(local.set $enabled (global.get $debug-evaluating))
  #@(if (i32.eq (call $natural-count (array.get $vector (local.get $descriptor) (i32.const 12))) (i32.const 3))
    (then
      ;; Keep the supplied slots separate from both the debugger's display
      ;; and a possibly shared APPLY tail. Private dotted packets can still
      ;; execute normally, but cannot be replayed as argument lists.
      (local.set $arguments (call $native-arguments-list (local.get $args)))
      (call $clos-copy-spine (local.get $arguments))
      (local.set $invalid)
      (local.set $original)
      ;; Initializer closures can acquire their name at installation, after
      ;; their descriptor was emitted. Use the same name as the backtrace.
      (local.set $frame (array.new_fixed $vector 10
        (call $function-name-or-env (local.get $function)) (ref.null eq) (ref.null eq)
        (call $int (local.get $depth)) (ref.null eq) (call $int (global.get $backtrace-depth))
        (ref.null eq) (local.get $arguments) (local.get $function) (ref.null eq)))
      (local.set $link (struct.new $debug-link (i32.const 0) (local.get $frame) (local.get $saved)
        (global.get $backtrace-depth) (i32.eqz (local.get $invalid)) (ref.null eq)))
      (global.set $debug-frames (local.get $link))))
  #@(global.set $debug-evaluating (i32.const 0))
  ;; Restore the caller's dynamic bindings before any retry. The ordinary
  ;; apply frame still owns this backtrace row and the caller's cleanup.
  (wat-dynamic-call #@(call $hir-execute
    (local.get $function) (local.get $args) (local.get $descriptor) (local.get $link))
    :cleanup #@(block $ordinary
      (global.set $debug-frames (local.get $saved))
      (global.set $debug-depth (local.get $depth))
      (global.set $debug-evaluating (local.get $enabled))
      (br_if $ordinary (i32.eqz (local.get $thrown)))
      (br_if $ordinary (ref.is_null (local.get $link)))
      (br_if $ordinary (i32.eqz (ref.test (ref $debug-exit) (global.get $transfer-target))))
      (local.set $exit (ref.cast (ref $debug-exit) (global.get $transfer-target)))
      (br_if $ordinary (i32.eqz (ref.eq (local.get $link) (struct.get $debug-exit $link (local.get $exit)))))
      (global.set $transfer-target (ref.null eq))
      (global.set $transfer-values (ref.null eq))
      (global.set $transfer-function (ref.null eq))
      (global.set $error (i32.const 0))
      (global.set $debug-step-depth (i32.const -1))
      (call $clear-values)
      (if (struct.get $debug-exit $return (local.get $exit))
        (then (return_call $return-values (struct.get $debug-exit $values (local.get $exit)))))
      ;; Re-enter the actual closure, even if its name was rebound. Reuse
      ;; the row, discard its old source marker and allow a fresh entry stop.
      (call $replace-backtrace-frame ,(backtrace-slot-wat) (local.get $function))
      (if (global.get $thread-active) (then (call $thread-checkpoint)))
      (call $clear-values)
      (return_call $hir-apply (local.get $function) (local.get $original)))))

(define-runtime-section hir-runtime-wat ()
  #@(global $location-marker (ref $objects) (array.new_default $objects (i32.const 0)))
  #@(global $location-keys (ref $objects) (array.new_default $objects (i32.const 512)))
  #@(global $location-tables (ref $objects) (array.new_default $objects (i32.const 512)))
  #@(global $location-first (mut i32) (i32.const 0))
  #@(global $location-size (mut i32) (i32.const 0))
  #@(global $location-weight (mut i32) (i32.const 0))
  #@(type $hir-decoded-instruction (struct (field $info i64) (field $attributes i64)
    (field $inputs (ref $digits)) (field $marker i32)))
  #@(global $hir-empty-inputs (ref $digits) (array.new_default $digits (i32.const 0)))
  #@(global $hir-cache-keys (ref $objects) (array.new_default $objects (i32.const 64)))
  #@(global $hir-cache-maps (ref $objects) (array.new_default $objects (i32.const 64)))
  #@(global $hir-cache-history (ref $digits) (array.new_default $digits (i32.const 64)))
  #@(global $hir-cache-registers (ref $digits) (array.new_default $digits (i32.const 128)))
  #@(global $hir-cache-victims (mut i32) (i32.const 0))
  #@(global $hir-decoder-words (mut (ref null $digits)) (array.new_default $digits (i32.const 16)))
  (runtime-word-table '$hir-operation-shapes
    (loop for spec across miricl-compiler::*hir-code-operations* collect
      (+ (if (eql (second spec) (third spec)) (second spec) 255)
         (if (fifth spec) 256 0) (* 512 (fourth spec))
         (* 2048 (second spec)) (* 32768 (if (third spec) (1+ (third spec)) 0)))))
  ($hir-invalid) ($hir-lisp-value) ($hir-context) ($hir-values) ($hir-input-list)
  ($hir-constructor-p) ($hir-constructor) ($hir-capture-vector) ($hir-word)
  ($hir-read-instruction) ($hir-cached-block) ($hir-read-instruction-primitive)
  ($hir-unpack-blocks)
  ($hir-control-data)
  ($transient-locations) ($located-frame-p) ($frame-owner) ($frame-location) ($set-frame-location)
  ($hir-function) ($hir-function-recipe) ($hir-function-restore) ($hir-load) ($hir-load-checked) ($hir-debug-snapshot) ($hir-debug-environment) ($hir-debug-site) ($hir-execute) ($hir-apply))
