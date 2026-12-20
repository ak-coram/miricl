;;;; Stable bottom-up merging, with native traversal and standard predicates.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun $ordering-predicate ()
  (runtime-function-definition '$ordering-predicate
    (wat-fragment (miricl-cross:runtime-kernel-wat '$ordering-predicate 'miricl-runtime:ordering-predicate :result :truth))))

(define-runtime-function $ordering-less
    (($input (ref $vector)) ($right i32) ($left i32) ($cells i32)
     ($key :nullable-object) ($function :nullable-object)) (i32)
  (:locals ($a :nullable-object) ($b :nullable-object))
  #@(local.set $a (array.get $vector (local.get $input) (local.get $right)))
  #@(local.set $b (array.get $vector (local.get $input) (local.get $left)))
  #@(if (local.get $cells)
    (then (local.set $a (call $car (local.get $a))) (local.set $b (call $car (local.get $b)))))
  #@(call $ordering-predicate (local.get $a) (local.get $b) (local.get $key) (local.get $function)))

(defun $ordering-merge-runs-cl ()
  (runtime-function-definition '$ordering-merge-runs-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$ordering-merge-runs-cl 'miricl-runtime:merge-ordering-buffers))))

(define-runtime-function $ordering-merge-runs
    (($input (ref $vector)) ($output (ref $vector)) ($first i32) ($middle i32)
     ($stop i32) ($cells i32) ($key :nullable-object) ($function :nullable-object)
     ($options (ref $cons)) ($sorted-runs i32)) ()
  (:locals ($bounds (ref $cons)))
  ;; Compare the facing boundaries before the ordinary interleaved merge.
  ;; The reverse shortcut needs a strict comparison to keep equal keys stable.
  #@(block $ordinary
    (br_if $ordinary (i32.eqz (call $packed-bulk-inert-p)))
    (if (i32.or (i32.eq (local.get $first) (local.get $middle))
                  (i32.eq (local.get $middle) (local.get $stop)))
      (then (br_if $ordinary (i32.eqz (call $packed-bulk-inert-p)))
        (array.copy $vector $vector (local.get $output) (local.get $first)
        (local.get $input) (local.get $first) (i32.sub (local.get $stop) (local.get $first))) (return)))
    ;; The public MERGE probe calls PREDICATE on a left key then a right
    ;; key. A strict forward result admits left-then-right concatenation.
    (if (if (result i32) (local.get $sorted-runs)
          (then (i32.eqz (call $ordering-less (local.get $input) (local.get $middle)
            (i32.sub (local.get $middle) (i32.const 1)) (local.get $cells) (local.get $key) (local.get $function))))
          (else (call $ordering-less (local.get $input) (i32.sub (local.get $middle) (i32.const 1))
            (local.get $middle) (local.get $cells) (local.get $key) (local.get $function))))
      (then (br_if $ordinary (i32.eqz (call $packed-bulk-inert-p)))
        (array.copy $vector $vector (local.get $output) (local.get $first)
        (local.get $input) (local.get $first) (i32.sub (local.get $stop) (local.get $first))) (return)))
    ;; Only internal SORT runs have established order within each half.
    ;; Unsorted public MERGE inputs can hide a tie between these boundaries.
    (br_if $ordinary (i32.eqz (local.get $sorted-runs)))
    (if (if (result i32) (i32.eq (i32.sub (local.get $stop) (local.get $first)) (i32.const 2))
           (then (i32.const 1))
           (else (call $ordering-less (local.get $input) (i32.sub (local.get $stop) (i32.const 1))
             (local.get $first) (local.get $cells) (local.get $key) (local.get $function))))
      (then
        (br_if $ordinary (i32.eqz (call $packed-bulk-inert-p)))
        (array.copy $vector $vector (local.get $output) (local.get $first)
          (local.get $input) (local.get $middle) (i32.sub (local.get $stop) (local.get $middle)))
        (array.copy $vector $vector (local.get $output)
          (i32.add (local.get $first) (i32.sub (local.get $stop) (local.get $middle)))
          (local.get $input) (local.get $first) (i32.sub (local.get $middle) (local.get $first)))
        (return))))
  ;; This private list belongs to one ordering invocation, including during
  ;; recursive calls from KEY and PREDICATE. Its final three slots are fixed.
  #@(struct.set $cons $car (local.get $options) (call $int (local.get $first)))
  #@(local.set $bounds (ref.cast (ref $cons) (struct.get $cons $cdr (local.get $options))))
  #@(struct.set $cons $car (local.get $bounds) (call $int (local.get $middle)))
  #@(local.set $bounds (ref.cast (ref $cons) (struct.get $cons $cdr (local.get $bounds))))
  #@(struct.set $cons $car (local.get $bounds) (call $int (local.get $stop)))
  #@(drop (call $ordering-merge-runs-cl (local.get $input) (local.get $output) (local.get $options))))

(defun $ordering-read-cl ()
  (runtime-function-definition '$ordering-read-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$ordering-read-cl 'miricl-runtime:read-ordering-buffer))))

(define-runtime-function $ordering-read (($sequence :nullable-object) ($buffer (ref $vector)) ($offset i32) ($count i32) ($cells i32)) ()
  #@(if (i32.eqz (local.get $cells))
    (then
      ;; MERGE gathers elements into a private work vector. List SORT
      ;; needs the cons cells themselves and stays on the cell path.
      (if (ref.test (ref null $cons) (local.get $sequence))
        (then (return_call $copy-list-segment (local.get $buffer) (local.get $sequence)
          (local.get $offset) (local.get $count))))
      (if (call $try-array-copy-region (local.get $buffer) (local.get $sequence)
        (local.get $offset) (i32.const 0) (local.get $count) (i32.const 1)) (then (return)))))
  #@(drop (call $ordering-read-cl (local.get $sequence) (local.get $buffer)
    (call $cons (call $int (local.get $offset)) (call $cons (call $int (local.get $count)) (call $cons (call $bool (local.get $cells)) (ref.null eq)))))))

(defun $merge-list-runs ()
  (runtime-function-definition '$merge-list-runs
    (wat-fragment (miricl-cross:runtime-kernel-wat '$merge-list-runs 'miricl-runtime:merge-list-runs))))

(define-runtime-function $merge-lists-native
    (($a :nullable-object) ($b :nullable-object) ($key :nullable-object) ($function :nullable-object)) (:nullable-object)
  (:locals ($result :nullable-object))
  #@(local.set $result (call $merge-list-runs (local.get $a) (local.get $b) (local.get $key) (local.get $function)))
  #@(call $clear-values)
  #@(local.get $result))

(define-runtime-function $ordering-native
    (($sequence :nullable-object) ($other :nullable-object) ($type :nullable-object)
     ($key :nullable-object) ($function :nullable-object) ($merge i32)) (:nullable-object)
  (:locals ($length i32) ($count1 i32) ($count2 i32) ($cells i32) ($list i32) ($options (ref $cons))
           ($width i32) ($first i32) ($middle i32) ($stop i32) ($i i32) ($new-list i32)
           ($input (ref $vector)) ($output (ref $vector)) ($swap (ref $vector))
           ($result :nullable-object) ($scan :nullable-object) ($cell :nullable-object))
  #@(local.set $count1 (call $proper-sequence-length (local.get $sequence)))
  #@(local.set $length (local.get $count1))
  #@(local.set $list (i32.eqz (call $arrayp-native (local.get $sequence))))
  #@(if (local.get $merge)
    (then
      (local.set $count2 (call $proper-sequence-length (local.get $other)))
      ,(wat-fail-when #@(i32.gt_u (local.get $count2) (i32.sub (i32.const 536870910) (local.get $count1))) :allocation)
      (local.set $length (i32.add (local.get $count1) (local.get $count2)))
      (block $allocated
        (if (i32.eq (call $id (local.get $type)) (i32.const ,(runtime-symbol-id 'list)))
          (then
            (if (i32.and (local.get $list) (i32.eqz (call $arrayp-native (local.get $other))))
              (then
                ;; Proper lists overlap exactly when their last cons is shared.
                ;; Keep the buffered path for those inputs so no cycle is made.
                (if (i32.or (i32.eqz (local.get $count1)) (i32.eqz (local.get $count2)))
                  (then (return (call $merge-lists-native (local.get $sequence) (local.get $other)
                    (local.get $key) (local.get $function)))))
                (if (i32.eqz (ref.eq (call $last-native (local.get $sequence) (call $int (i32.const 1)))
                                     (call $last-native (local.get $other) (call $int (i32.const 1)))))
                  (then (return (call $merge-lists-native (local.get $sequence) (local.get $other)
                    (local.get $key) (local.get $function)))))))
            (local.set $new-list (i32.const 1)) (br $allocated)))
        (if (i32.eq (call $id (local.get $type)) (i32.const ,(runtime-symbol-id 'vector)))
          (then (local.set $result (call $vector-allocate (local.get $length))) (br $allocated)))
        (local.set $result (call $apply (call $symbol (i32.const ,(runtime-symbol-id 'make-sequence)))
          (call $cons (local.get $type) (call $cons (call $int (local.get $length)) (ref.null eq))))))
      (local.set $list (i32.eqz (call $arrayp-native (local.get $result)))))
    (else
      (if (i32.lt_u (local.get $length) (i32.const 2))
        (then (call $clear-values) (return (local.get $sequence))))
      (local.set $cells (local.get $list)) (local.set $result (local.get $sequence))))
  #@(local.set $options (ref.cast (ref $cons)
    (call $cons (ref.null eq) (call $cons (ref.null eq) (call $cons (ref.null eq)
      (call $cons (call $bool (local.get $cells)) (call $cons (local.get $key)
        (call $cons (local.get $function) (ref.null eq)))))))))
  #@(local.set $input (call $vector-allocate (local.get $length)))
  ;; A fresh general MERGE result is itself a private work buffer.
  #@(local.set $output (if (result (ref $vector)) (i32.and (local.get $merge)
      (ref.test (ref $vector) (local.get $result)))
    (then
      ,(wat-fail-when #@(i32.ne (call $vector-shape-length (ref.cast (ref $vector) (local.get $result)))
        (local.get $length)) :malformed-form)
      (ref.cast (ref $vector) (local.get $result)))
    (else (call $vector-allocate (local.get $length)))))
  #@(call $ordering-read (local.get $sequence) (local.get $input) (i32.const 0) (local.get $count1) (local.get $cells))
  #@(if (local.get $merge)
    (then
      (call $ordering-read (local.get $other) (local.get $input) (local.get $count1) (local.get $count2) (i32.const 0))
      (call $ordering-merge-runs (local.get $input) (local.get $output) (i32.const 0) (local.get $count1)
        (local.get $length) (i32.const 0) (local.get $key) (local.get $function) (local.get $options) (i32.const 0))
      (local.set $input (local.get $output)))
    (else
      (local.set $width (i32.const 1))
      (block $sorted (loop $pass (br_if $sorted (i32.ge_u (local.get $width) (local.get $length)))
        (local.set $first (i32.const 0))
        (block $done (loop $runs (br_if $done (i32.ge_u (local.get $first) (local.get $length)))
          (local.set $middle (i32.add (local.get $first) (local.get $width)))
          (local.set $middle (select (local.get $middle) (local.get $length) (i32.lt_u (local.get $middle) (local.get $length))))
          (local.set $stop (i32.add (local.get $middle) (local.get $width)))
          (local.set $stop (select (local.get $stop) (local.get $length) (i32.lt_u (local.get $stop) (local.get $length))))
          (call $ordering-merge-runs (local.get $input) (local.get $output) (local.get $first) (local.get $middle)
            (local.get $stop) (local.get $cells) (local.get $key) (local.get $function) (local.get $options) (i32.const 1))
          (local.set $first (local.get $stop)) (br $runs)))
        (local.set $swap (local.get $input)) (local.set $input (local.get $output)) (local.set $output (local.get $swap))
        (local.set $width (i32.shl (local.get $width) (i32.const 1))) (br $pass)))))
  #@(if (ref.eq (local.get $result) (local.get $input))
    (then (call $clear-values) (return (local.get $result))))
  #@(if (i32.eqz (local.get $list))
    (then (if (call $try-array-copy-region (local.get $result) (local.get $input)
      (i32.const 0) (i32.const 0) (local.get $length) (i32.const 1))
      (then (call $clear-values) (return (local.get $result))))))
  #@(local.set $scan (local.get $result))
  #@(block $done (loop $write (br_if $done (i32.eq (local.get $i) (local.get $length)))
    (local.set $cell (array.get $vector (local.get $input) (local.get $i)))
    (if (local.get $new-list)
      (then
        (local.set $cell (call $cons (local.get $cell) (ref.null eq)))
        (if (ref.is_null (local.get $scan)) (then (local.set $result (local.get $cell)))
          (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $scan)) (local.get $cell))))
        (local.set $scan (local.get $cell)))
      (else (if (local.get $cells)
      (then
        (if (i32.eqz (local.get $i)) (then (local.set $result (local.get $cell))))
        (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $cell))
          (if (result (ref null eq)) (i32.lt_u (i32.add (local.get $i) (i32.const 1)) (local.get $length))
            (then (array.get $vector (local.get $input) (i32.add (local.get $i) (i32.const 1))))
            (else (ref.null eq)))))
      (else
        (if (local.get $list)
          (then (struct.set $cons $car (ref.cast (ref $cons) (local.get $scan)) (local.get $cell)) (local.set $scan (call $cdr (local.get $scan))))
          (else (drop (call $array-raw-element (local.get $result) (local.get $i) (local.get $cell) (i32.const 1)))))))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $write)))
  #@(call $clear-values) #@(local.get $result))

(define-runtime-function $ordering-apply (($args :nullable-object) ($merge i32)) (:nullable-object)
  (:locals ($sequence :nullable-object) ($other :nullable-object) ($type :nullable-object)
           ($key :nullable-object) ($function :nullable-object) ($keyword :nullable-object) ($value :nullable-object)
           ($seen-key i32) ($seen-allow i32) ($allow i32) ($unknown i32) ($offender :nullable-object) ($id i32))
  #@(if (local.get $merge)
    (then ,(wat-arity 4 2147483647)
      (local.set $type (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
      (local.set $sequence (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
      (local.set $other (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args))))
    (else ,(wat-arity 2 2147483647)
      (local.set $sequence (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))))
  #@(local.set $function (call $car (local.get $args))) #@(local.set $args (call $cdr (local.get $args)))
  #@(block $bound (loop $keys (br_if $bound (ref.is_null (local.get $args)))
    (local.set $keyword (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
    ,(wat-fail-when #@(ref.is_null (local.get $args)) :wrong-arity :odd-keywords #@(local.get $keyword))
    (local.set $value (call $car (local.get $args))) (local.set $args (call $cdr (local.get $args)))
    (local.set $id (call $id (local.get $keyword)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :key)))
      (then (if (i32.eqz (local.get $seen-key))
        (then (local.set $key (local.get $value)) (local.set $seen-key (i32.const 1)))) (br $keys)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id :allow-other-keys)))
      (then (if (i32.eqz (local.get $seen-allow))
        (then (local.set $allow (i32.eqz (ref.is_null (local.get $value)))) (local.set $seen-allow (i32.const 1)))) (br $keys)))
    (local.set $offender (local.get $keyword)) (local.set $unknown (i32.const 1)) (br $keys)))
  #@(if (i32.and (local.get $unknown) (i32.eqz (local.get $allow)))
    (then (call $unknown-keyword (local.get $offender))))
  #@(local.set $function (call $callable (local.get $function)))
  #@(if (i32.eqz (ref.is_null (local.get $key))) (then (local.set $key (call $callable (local.get $key)))))
  #@(call $ordering-native (local.get $sequence) (local.get $other) (local.get $type)
    (local.get $key) (local.get $function) (local.get $merge)))

(define-runtime-section sequence-ordering-runtime-wat ()
  ($ordering-predicate) ($ordering-less) ($ordering-merge-runs-cl) ($ordering-merge-runs) ($ordering-read-cl) ($ordering-read) ($merge-list-runs) ($merge-lists-native) ($ordering-native) ($ordering-apply))
