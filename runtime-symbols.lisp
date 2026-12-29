;;;; Symbol identities and object equality.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $symbolp
    (($x :nullable-object))
    (i32)
  (:locals ($header (ref $obj)) ($kind i32))
  #@(if (ref.is_null (local.get $x)) (then (return (i32.const 1))))
  (wat-designator-header '$x 6 #@(i32.const 1) 0))

(define-runtime-function $symbol-name
    (($x :nullable-object))
    (:nullable-object)
  #@(if (ref.is_null (local.get $x)) (then (return (global.get $nil-name))))
  #@(call $require-symbol (local.get $x))
  #@(struct.get $obj $a (ref.cast (ref $obj) (local.get $x))))

(define-runtime-function $symbol-home
    (($x :nullable-object))
    (:nullable-object)
  #@(if (ref.is_null (local.get $x)) (then (return (global.get $nil-package))))
  #@(call $require-symbol (local.get $x))
  #@(struct.get $obj $b (ref.cast (ref $obj) (local.get $x))))

(define-runtime-function $set-home
    (($x :nullable-object) ($package :nullable-object))
    ()
  #@(if (ref.is_null (local.get $x)) (then (global.set $nil-package (local.get $package)))
      (else (struct.set $obj $b (ref.cast (ref $obj) (local.get $x)) (local.get $package)))))

(define-runtime-function $keywordp
    (($x :nullable-object))
    (i32)
  #@(if (result i32) (call $symbolp (local.get $x))
      (then (ref.eq (call $symbol-home (local.get $x)) (global.get $keyword-package))) (else (i32.const 0))))

(define-runtime-function $symbol-object
    (($id i32))
    (:nullable-object)
  #@(if (i32.eqz (local.get $id)) (then (return (ref.null eq))))
  (wat-fail-when #@(i32.ge_u (local.get $id) (global.get $next-symbol)) :malformed-form)
  #@(call $symbol (local.get $id)))

(define-runtime-function $register-symbol
    (($symbol :object))
    ()
  (:locals ($new (ref $object-pages)) ($page (ref null $objects)) ($index i32) ($id i32) ($old :nullable-object))
  #@(local.set $id (call $value-n (local.get $symbol)))
  #@(if (i32.lt_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
    (then
      (local.set $old (array.get $objects (global.get $symbols) (local.get $id)))
      (if (ref.eq (local.get $old) (local.get $symbol)) (then (return)))
      (if (i32.eqz (ref.is_null (local.get $old))) (then (call $clear-structure-indices)))
      (array.set $objects (global.get $symbols) (local.get $id) (local.get $symbol)) (return)))
  ;; Symbol IDs include transient gensyms. Only allocate pages containing an
  ;; identity that the host transport or unbound-variable protocol retains.
  #@(local.set $index (i32.shr_u (local.get $id) (i32.const 8)))
  #@(if (i32.ge_u (local.get $index) (array.len (global.get $symbol-pages)))
    (then (local.set $new (array.new_default $object-pages
      (i32.mul (i32.add (local.get $index) (i32.const 1)) (i32.const 2))))
      (array.copy $object-pages $object-pages (local.get $new) (i32.const 0)
        (global.get $symbol-pages) (i32.const 0) (array.len (global.get $symbol-pages)))
      (global.set $symbol-pages (local.get $new))))
  #@(local.set $page (array.get $object-pages (global.get $symbol-pages) (local.get $index)))
  #@(if (ref.is_null (local.get $page))
    (then (local.set $page (array.new_default $objects (i32.const 256)))
      (array.set $object-pages (global.get $symbol-pages) (local.get $index) (local.get $page))))
  #@(array.set $objects (local.get $page) (i32.and (local.get $id) (i32.const 255)) (local.get $symbol)))

(define-runtime-function $new-symbol
    (($name :nullable-object) ($package :nullable-object))
    (:object)
  (:locals ($symbol :object))
  #@(local.set $name (call $string-contents (local.get $name)))
  ;; Uninterned internal operators retain conservative EVAL scope boundaries.
  ;; Interned ordinary calls share APPLY's boundary instead.
  #@(local.set $symbol ,(wat-new-object :symbol :n #@(global.get $next-symbol)
    :a #@(local.get $name) :b #@(local.get $package)
    :f #@(f64.convert_i32_u (ref.is_null (local.get $package)))))
  #@(global.set $next-symbol (i32.add (global.get $next-symbol) (i32.const 1)))
  ;; Guest references own ordinary symbols. Register only bootstrap identities,
  ;; host-exported symbols, and names saved by the unbound-variable protocol;
  ;; retaining every internal gensym here pins entire macro expansions.
  #@(if (ref.eq (local.get $package) (global.get $keyword-package))
      (then (call $install-keyword (local.get $symbol))))
  #@(local.get $symbol))

(define-runtime-section symbol-runtime-wat ()
  #@(global $nil-package (mut (ref null eq)) (ref.null eq))
  #@(global $nil-name (mut (ref null eq)) (ref.null eq))
  #@(global $next-symbol (mut i32) (i32.const ,(length *runtime-symbols*)))
  #@(global $symbols (ref $objects) (array.new_default $objects (i32.const ,(length *runtime-symbols*))))
  #@(global $symbol-pages (mut (ref $object-pages)) (array.new_default $object-pages (i32.const 0)))
  ($symbolp)
  ($symbol-name)
  ($symbol-home)
  ($set-home)
  ($keywordp)
  ($symbol-object)
  ($register-symbol)
  ($new-symbol))

(defun wat-i31-pair-p (left right &optional external)
  ;; Each signed i31 integer has a single payload. The same Lisp integer
  ;; value can also have a boxed representation, so both tests are needed.
  (flet ((operand (name)
           (if external `(any.convert_extern (local.get ,name)) `(local.get ,name))))
    (wat-fragment #@(i32.and (ref.test (ref i31) ,(operand left))
                            (ref.test (ref i31) ,(operand right))))))

;; EQL is also used while native lookups hold an observation. Compare one
;; radix-2^15 digit of a rational cross product without a scheduler call.
;; The validated limb bound is floor((2^32-1)/15), so even a full diagonal
;; plus its incoming carry fits in i64.
(define-runtime-function $ratio-product-digit (($a :object) ($b :object) ($k i32) ($sum i64)) (i64)
  (:locals ($i i32) ($end i32) ($n i32))
  #@(local.set $n (call $integer-length (local.get $b)))
  #@(local.set $i (select (i32.sub (i32.add (local.get $k) (i32.const 1)) (local.get $n)) (i32.const 0)
    (i32.ge_u (local.get $k) (local.get $n))))
  #@(local.set $end ,(wat-unsigned-min '(i32.add (local.get $k) (i32.const 1)) '(call $integer-length (local.get $a))))
  #@(block $done (loop $term
    (br_if $done (i32.ge_u (local.get $i) (local.get $end)))
    (local.set $sum (i64.add (local.get $sum) (i64.extend_i32_u (i32.mul (call $digit (local.get $a) (local.get $i))
      (call $digit (local.get $b) (i32.sub (local.get $k) (local.get $i)))))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $term)))
  #@(local.get $sum))

(define-runtime-function $eql-ratio (($a (ref $obj)) ($b (ref $obj))) (i32)
  (:locals ($an :nullable-object) ($ad :nullable-object) ($bn :nullable-object) ($bd :nullable-object)
           ($left i64) ($right i64) ($i i32) ($stop i32))
  #@(local.set $an (struct.get $obj $a (local.get $a))) #@(local.set $ad (struct.get $obj $b (local.get $a)))
  #@(local.set $bn (struct.get $obj $a (local.get $b))) #@(local.set $bd (struct.get $obj $b (local.get $b)))
  (runtime-wat-forms
    (loop for component in '($an $ad $bn $bd) append
      (list `(call $validate-bit-integer-layout (local.get ,component))
            (wat-fail-when #@(i32.ne (call $tag (local.get ,component)) (i32.const 1)) :malformed-form))))
  (wat-fail-when #@(i32.or (i32.le_s (call $value-n (local.get $ad)) (i32.const 0))
                          (i32.le_s (call $value-n (local.get $bd)) (i32.const 0))) :malformed-form)
  #@(if (i32.ne (call $value-n (local.get $an)) (call $value-n (local.get $bn))) (then (return (i32.const 0))))
  #@(if (i32.eqz (call $cmpabs (ref.as_non_null (local.get $ad)) (ref.as_non_null (local.get $bd))))
    (then (return (i32.eqz (call $cmpabs (ref.as_non_null (local.get $an)) (ref.as_non_null (local.get $bn)))))))
  ;; Serialized objects can have valid integer components without carrying
  ;; a proof that the fraction is reduced. Unequal denominators can still
  ;; denote the same rational. Compare exactly and stop at the first differing digit.
  #@(local.set $stop (i32.add (call $integer-length (ref.as_non_null (local.get $an)))
    (call $integer-length (ref.as_non_null (local.get $bd)))))
  #@(local.set $i (i32.add (call $integer-length (ref.as_non_null (local.get $bn)))
    (call $integer-length (ref.as_non_null (local.get $ad)))))
  #@(local.set $stop (select (local.get $stop) (local.get $i) (i32.gt_u (local.get $stop) (local.get $i))))
  #@(local.set $i (i32.const 0))
  #@(loop $next
    (local.set $left (call $ratio-product-digit (ref.as_non_null (local.get $an)) (ref.as_non_null (local.get $bd))
      (local.get $i) (local.get $left)))
    (local.set $right (call $ratio-product-digit (ref.as_non_null (local.get $bn)) (ref.as_non_null (local.get $ad))
      (local.get $i) (local.get $right)))
    (if (i64.ne (i64.and (i64.xor (local.get $left) (local.get $right)) (i64.const 32767)) (i64.const 0))
      (then (return (i32.const 0))))
    (local.set $left (i64.shr_u (local.get $left) (i64.const 15)))
    (local.set $right (i64.shr_u (local.get $right) (i64.const 15)))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br_if $next (i32.lt_u (local.get $i) (local.get $stop))))
  #@(i32.const 1))

(define-runtime-function $eql-same-tag
    (($a :nullable-object) ($b :nullable-object) ($kind i32))
    (i32)
  ;; Callers have already checked the shape of both operands.
  #@(if (i32.eq (local.get $kind) (i32.const 1))
    (then (return (i32.and (i32.eq (call $value-n (local.get $a)) (call $value-n (local.get $b)))
      (i32.eqz (call $cmpabs (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b))))))))
  #@(if (i32.le_u (i32.sub (local.get $kind) (i32.const 3)) (i32.const 1))
      (then (return (i64.eq (i64.reinterpret_f64 (struct.get $obj $f (ref.cast (ref $obj) (local.get $a))))
                           (i64.reinterpret_f64 (struct.get $obj $f (ref.cast (ref $obj) (local.get $b))))))))
  #@(if (i32.eq (local.get $kind) (i32.const 2))
    (then (return_call $eql-ratio (ref.cast (ref $obj) (local.get $a)) (ref.cast (ref $obj) (local.get $b)))))
  #@(if (i32.eq (local.get $kind) (i32.const 5))
    (then
      ,@(loop for operand in '($a $b) append
        (loop for component in '($a $b) collect
          (wat-fail-when #@(i32.gt_u (i32.sub (call $tag (struct.get $obj ,component (ref.cast (ref $obj) (local.get ,operand))))
            (i32.const 1)) (i32.const 3)) :malformed-form)))
      (return (i32.and (call $eql (struct.get $obj $a (ref.cast (ref $obj) (local.get $a))) (struct.get $obj $a (ref.cast (ref $obj) (local.get $b))))
                       (call $eql (struct.get $obj $b (ref.cast (ref $obj) (local.get $a))) (struct.get $obj $b (ref.cast (ref $obj) (local.get $b))))))))
  #@(if (i32.eq (local.get $kind) (i32.const 16))
      (then (return (i32.eq (call $value-n (local.get $a)) (call $value-n (local.get $b))))))
  #@(i32.const 0))

(define-runtime-function $eql
    (($a :nullable-object) ($b :nullable-object))
    (i32)
  (:locals ($kind i32))
  #@(if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
  #@(if ,(wat-i31-pair-p '$a '$b) (then (return (i32.const 0))))
  #@(if (i32.ne (local.tee $kind (call $tag (local.get $a))) (call $tag (local.get $b)))
    (then (return (i32.const 0))))
  #@(return_call $eql-same-tag (local.get $a) (local.get $b) (local.get $kind)))

(define-runtime-function $equal-pathnames
    (($a :nullable-object) ($b :nullable-object)) (i32)
  #@(return_call $object-equal (call $pathname-parts (local.get $a)) (call $pathname-parts (local.get $b))))

(define-runtime-function $object-equal
    (($a :nullable-object) ($b :nullable-object))
    (i32)
  (:locals ($tag-a i32) ($tag-b i32))
  #@(loop $tail
    (if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
    (if ,(wat-i31-pair-p '$a '$b) (then (return (i32.const 0))))
    (local.set $tag-a (call $tag (local.get $a)))
    (local.set $tag-b (call $tag (local.get $b)))
    ;; The array path also compares strings and bit vectors of different layouts.
    (if (i32.or (i32.le_u (i32.sub (local.get $tag-a) (i32.const 35)) (i32.const 1))
                 (i32.le_u (i32.sub (local.get $tag-b) (i32.const 35)) (i32.const 1)))
      (then (return (call $array-equal-native (local.get $a) (local.get $b) (i32.const 0)))))
    (if (i32.ne (local.get $tag-a) (local.get $tag-b)) (then (return (i32.const 0))))
    (if (i32.eq (local.get $tag-a) (i32.const 10)) (then (return (call $string-equal (local.get $a) (local.get $b)))))
    (if (i32.eq (local.get $tag-a) (i32.const 28))
      (then (return_call $equal-pathnames (local.get $a) (local.get $b))))
    (if (i32.eq (local.get $tag-a) (i32.const 7))
      (then
        (if (i32.eqz (call $object-equal (call $car (local.get $a)) (call $car (local.get $b))))
          (then (return (i32.const 0))))
        (local.set $a (call $cdr (local.get $a)))
        (local.set $b (call $cdr (local.get $b)))
        (br $tail)))
    (return_call $eql-same-tag (local.get $a) (local.get $b) (local.get $tag-a)))
  #@(unreachable))

(define-runtime-function $hash-equalp
    (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($left (ref $hash-table)) ($right (ref $hash-table))
           ($left-storage :nullable-object) ($right-storage :nullable-object)
           ($left-prior :nullable-object) ($right-prior :nullable-object)
           ($left-epoch :nullable-object) ($right-epoch :nullable-object)
           ($left-version i64) ($right-version i64)
           ($scan :nullable-object) ($key :nullable-object) ($value :nullable-object)
           ($other :nullable-object) ($present i32) ($same i32))
  #@(local.set $left (call $require-hash-table (local.get $a)))
  #@(local.set $right (call $require-hash-table (local.get $b)))
  (let ((recheck
          (wat-fragment #@(br_if $retry (i32.eqz (i32.and
            (call $strong-hash-current-p (local.get $left) (local.get $left-storage)
              (local.get $left-prior) (local.get $left-epoch) (local.get $left-version))
            (call $strong-hash-current-p (local.get $right) (local.get $right-storage)
              (local.get $right-prior) (local.get $right-epoch) (local.get $right-version))))))))
    #@(loop $retry
      (if (i32.eqz (i32.and
          (i32.eq (struct.get $hash-table $hash-test-kind (local.get $left))
                  (struct.get $hash-table $hash-test-kind (local.get $right)))
          (ref.eq (struct.get $hash-table $hash-predicate (local.get $left))
                  (struct.get $hash-table $hash-predicate (local.get $right)))))
        (then (return (i32.const 0))))
      (local.set $left-storage (struct.get $obj $c (local.get $left)))
      (local.set $right-storage (struct.get $obj $c (local.get $right)))
      (local.set $left-prior (struct.get $hash-table $hash-source (local.get $left)))
      (local.set $right-prior (struct.get $hash-table $hash-source (local.get $right)))
      (local.set $left-epoch (struct.get $hash-table $hash-epoch (local.get $left)))
      (local.set $right-epoch (struct.get $hash-table $hash-epoch (local.get $right)))
      (local.set $left-version (struct.get $hash-table $hash-version (local.get $left)))
      (local.set $right-version (struct.get $hash-table $hash-version (local.get $right)))
      (local.set $same (call $eql (call $hash-count (local.get $left)) (call $hash-count (local.get $right))))
      ,recheck
      (if (i32.eqz (local.get $same)) (then (return (i32.const 0))))
      (local.set $scan (call $hash-snapshot (local.get $left)))
      ,recheck
      (block $done (loop $next (br_if $done (ref.is_null (local.get $scan)))
        (call $hash-snapshot-step (ref.as_non_null (local.get $scan)))
        (local.set $present) (local.set $value) (local.set $key) (local.set $scan)
        ,recheck
        (br_if $done (i32.eqz (local.get $present)))
        (call $hash-lookup (local.get $key) (local.get $right) (ref.null eq))
        (local.set $present) (local.set $other)
        ,recheck
        (if (i32.eqz (local.get $present)) (then (return (i32.const 0))))
        (local.set $same (call $object-equalp (local.get $value) (local.get $other)))
        ,recheck
        (if (i32.eqz (local.get $same)) (then (return (i32.const 0))))
        (br $next)))
      (return (i32.const 1))))
  #@(unreachable))

(define-runtime-function $structure-slot-for-equalp
    (($object (ref $obj)) ($name :nullable-object) ($ordinal i32)) (:nullable-object)
  (:locals ($descriptor (ref $objects)) ($values (ref null $objects)) ($plist :nullable-object))
  #@(local.set $values (call $dense-values (local.get $object)))
  #@(if (ref.is_null (local.get $values))
    (then (local.set $plist (struct.get $obj $b (local.get $object)))
      (drop (call $length (local.get $plist)))
      (return_call $property-value (local.get $plist) (local.get $name) ,(clos-library-reference '%slot-unbound-marker))))
  #@(local.set $descriptor (ref.cast (ref $objects) (struct.get $obj $b (local.get $object))))
  #@(if (i32.lt_u (local.get $ordinal) (array.len (local.get $descriptor)))
    (then (if (ref.eq (array.get $objects (local.get $descriptor) (local.get $ordinal)) (local.get $name))
      (then (return (array.get $objects (local.get $values) (local.get $ordinal)))))))
  #@(local.set $ordinal (call $dense-slot-index (local.get $descriptor) (local.get $name)))
  #@(if (i32.eqz (local.get $ordinal)) (then (return ,(clos-library-reference '%slot-unbound-marker))))
  #@(array.get $objects (local.get $values) (local.get $ordinal)))

(define-runtime-function $structure-equalp (($a (ref $obj)) ($b (ref $obj))) (i32)
  (:locals ($class :nullable-object) ($slots :nullable-object) ($remaining i32)
           ($descriptor :nullable-object) ($properties :nullable-object) ($name :nullable-object)
           ($index i32) ($x :nullable-object) ($y :nullable-object))
  #@(local.set $class (struct.get $obj $a (local.get $a)))
  #@(if (i32.eqz (ref.eq (local.get $class) (struct.get $obj $a (local.get $b))))
    (then (return (i32.const 0))))
  ;; Only DEFSTRUCT classes carry :STRUCT-INITARGS, including empty structures.
  #@(if (i32.eqz (ref.test (ref $obj) (local.get $class))) (then (return (i32.const 0))))
  #@(local.set $class (struct.get $obj $b (ref.cast (ref $obj) (local.get $class))))
  (wat-fail-when #@(i32.and (call $length (local.get $class)) (i32.const 1)) :malformed-form)
  #@(if (ref.is_null (call $property-cell (local.get $class) ,(clos-library-reference :struct-initargs)))
    (then (return (i32.const 0))))
  #@(local.set $slots (call $car (call $property-cell (local.get $class) ,(clos-library-reference :slots))))
  #@(local.set $remaining (call $length (local.get $slots)))
  #@(local.set $index (i32.const 1))
  #@(block $done (loop $next
    (br_if $done (i32.eqz (local.get $remaining)))
    (local.set $descriptor (call $car (local.get $slots)))
    ,(wat-fail-when #@(i32.ne (call $tag (local.get $descriptor)) (i32.const 23)) :malformed-form)
    (local.set $properties (struct.get $obj $b (ref.cast (ref $obj) (local.get $descriptor))))
    ,(wat-fail-when #@(i32.and (call $length (local.get $properties)) (i32.const 1)) :malformed-form)
    (local.set $name (call $property-cell (local.get $properties) ,(clos-library-reference :name)))
    ,(wat-fail-when #@(ref.is_null (local.get $name)) :malformed-form)
    (local.set $name (call $car (local.get $name)))
    (call $require-symbol (local.get $name))
    (local.set $x (call $structure-slot-for-equalp (local.get $a) (local.get $name) (local.get $index)))
    (local.set $y (call $structure-slot-for-equalp (local.get $b) (local.get $name) (local.get $index)))
    (local.set $index (i32.add (local.get $index) (i32.const 1)))
    (if (i32.eqz (call $object-equalp (local.get $x) (local.get $y))) (then (return (i32.const 0))))
    (local.set $remaining (i32.sub (local.get $remaining) (i32.const 1)))
    (local.set $slots (call $cdr (local.get $slots))) (br $next)))
  #@(i32.const 1))

(define-runtime-function $object-equalp
    (($a :nullable-object) ($b :nullable-object)) (i32)
  (:locals ($tag-a i32) ($tag-b i32))
  #@(loop $tail
    (if (ref.eq (local.get $a) (local.get $b)) (then (return (i32.const 1))))
    (if ,(wat-i31-pair-p '$a '$b) (then (return (i32.const 0))))
    (local.set $tag-a (call $tag (local.get $a)))
    (local.set $tag-b (call $tag (local.get $b)))
    (if (i32.or (i32.le_u (i32.sub (local.get $tag-a) (i32.const 35)) (i32.const 1))
                 (i32.le_u (i32.sub (local.get $tag-b) (i32.const 35)) (i32.const 1)))
      (then (return (call $array-equal-native (local.get $a) (local.get $b) (i32.const 1)))))
    (if (i32.and (i32.eq (local.get $tag-a) (i32.const 34))
                 (i32.or (i32.eq (local.get $tag-b) (i32.const 34)) (i32.eq (local.get $tag-b) (i32.const 10))))
      (then (return (call $vector-equalp (local.get $a) (local.get $b)))))
    (if (i32.and (i32.eq (local.get $tag-a) (i32.const 10)) (i32.eq (local.get $tag-b) (i32.const 34)))
      (then (return (call $vector-equalp (local.get $b) (local.get $a)))))
    (if (i32.and (i32.le_u (i32.sub (local.get $tag-a) (i32.const 1)) (i32.const 4))
                 (i32.le_u (i32.sub (local.get $tag-b) (i32.const 1)) (i32.const 4)))
      (then (return_call $numeric-equal-tagged
        (ref.as_non_null (local.get $a)) (ref.as_non_null (local.get $b)) (local.get $tag-a) (local.get $tag-b))))
    (if (i32.ne (local.get $tag-a) (local.get $tag-b)) (then (return (i32.const 0))))
    (if (i32.eq (local.get $tag-a) (i32.const 16))
      (then (return (i32.eq
        (call $string-upcase-code (call $value-n (local.get $a)))
        (call $string-upcase-code (call $value-n (local.get $b)))))))
    (if (i32.eq (local.get $tag-a) (i32.const 10))
      (then (return (call $string-fold-equal (local.get $a) (local.get $b)))))
    (if (i32.eq (local.get $tag-a) (i32.const 7))
      (then
        (if (i32.eqz (call $object-equalp (call $car (local.get $a)) (call $car (local.get $b))))
          (then (return (i32.const 0))))
        (local.set $a (call $cdr (local.get $a)))
        (local.set $b (call $cdr (local.get $b))) (br $tail)))
    (if (i32.eq (local.get $tag-a) (i32.const 23))
      (then (return_call $structure-equalp
        (ref.cast (ref $obj) (local.get $a)) (ref.cast (ref $obj) (local.get $b)))))
    (if (i32.eq (local.get $tag-a) (i32.const 29))
      (then (return (call $hash-equalp (local.get $a) (local.get $b)))))
    (if (i32.eq (local.get $tag-a) (i32.const 28))
      (then (return_call $equal-pathnames (local.get $a) (local.get $b))))
    (return (i32.const 0)))
  #@(unreachable))

(define-runtime-section equality-runtime-wat ()
  ($ratio-product-digit) ($eql-ratio) ($eql-same-tag)
  ($eql)
  ($equal-pathnames)
  ($object-equal)
  ($hash-equalp)
  ($structure-slot-for-equalp) ($structure-equalp)
  ($object-equalp))
