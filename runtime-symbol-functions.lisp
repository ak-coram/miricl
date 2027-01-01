;;;; ANSI symbol cells, property lists, and symbol generation.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $require-symbol (($x :nullable-object)) ()
  #@(if (i32.eqz (call $symbolp (local.get $x)))
    (then (call $list-type-error (local.get $x) (i32.const ,(runtime-symbol-id 'symbol))))))

(define-runtime-function $check-variable (($x :nullable-object)) ()
  #@(call $require-symbol (local.get $x))
  (wat-fail-when #@(call $constant-symbol-p (local.get $x)) :malformed-form))

(define-runtime-function $global-binding (($id i32)) (:nullable-object)
  #@(call $symbol-index-get (global.get $value-bindings) (local.get $id)))

(define-runtime-function $register-global-binding (($binding :nullable-object)) ()
  #@(call $symbol-index-set (global.get $value-bindings)
    (call $value-n (local.get $binding)) (local.get $binding)))

(defun symbol-global-constant-wat (constant &optional retain-cell)
  ;; Callers establish SYMBOLP. A checked writer can immediately reuse
  ;; this global location after resolving the nearest dynamic override.
  (runtime-wat-sequence
    #@(if (ref.is_null (local.get $x)) (then ,constant))
    #@(local.set $symbol (ref.cast (ref $obj) (local.get $x)))
    #@(local.set $id (struct.get $obj $n (local.get $symbol)))
    #@(if (i32.or (i32.le_u (local.get $id) (i32.const 1))
                  (ref.eq (struct.get $obj $b (local.get $symbol)) (global.get $keyword-package)))
      (then ,constant))
    #@(local.set $global-binding (call $global-binding (local.get $id)))
    (let* ((cell '(struct.get $obj $a (ref.cast (ref $obj) (local.get $global-binding))))
           (state (if retain-cell
                      `(call $cell-header-state (array.get $vector
                         (local.tee $cell (call $vector-data ,cell)) (i32.const 0)))
                      `(call $cell-state ,cell))))
      #@(if (i32.eqz (ref.is_null (local.get $global-binding)))
        (then (if (i32.eq ,state (i32.const 3)) (then ,constant)))))))

(define-runtime-function $constant-symbol-p (($x :nullable-object)) (i32)
  (:locals ($id i32) ($symbol (ref $obj)) ($global-binding :nullable-object))
  (symbol-global-constant-wat '(return (i32.const 1)))
  #@(i32.const 0))

(define-runtime-function $define-constant (($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($binding :nullable-object))
  #@(call $require-symbol (local.get $name))
  #@(if (call $constant-symbol-p (local.get $name))
    (then
      ,(wat-fail-when #@(i32.eqz (call $eql (call $symbol-value (local.get $name)) (local.get $value))) :malformed-form))
    (else
      (drop (call $set-symbol-value (local.get $name) (local.get $value)))
      (local.set $binding (call $value-binding (call $id (local.get $name))))
      (if (ref.test (ref $bound-context) (local.get $binding))
        (then (struct.set $bound-context $state (ref.cast (ref $bound-context) (local.get $binding)) (i32.const 3)))
        (else (call $set-cell-state (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))) (i32.const 3))))))
  #@(call $clear-values)
  #@(local.get $name))

(define-runtime-function $install-keyword (($x :nullable-object)) ()
  #@(global.set $variables (call $cons (call $node (i32.const 9) (call $id (local.get $x))
    (call $make-cell (i32.const 3) (local.get $x))
    (call $symbol (i32.const 1)) (ref.null eq)) (global.get $variables)))
  #@(call $register-global-binding (call $car (global.get $variables))))

(define-runtime-function $clear-binding-cache () ()
  #@(global.set $binding-cache-environment (ref.null eq))
  #@(global.set $binding-cache-prefix (ref.null eq))
  #@(global.set $binding-cache-valid (i32.const 0))
  #@(global.set $binding-cache-misses (i32.const 0))
  #@(global.set $binding-cache-occupied (i32.const 0))
  #@(array.fill $digits (global.get $binding-cache-ids) (i32.const 0) (i32.const -1) (i32.const 32))
  #@(array.fill $objects (global.get $binding-cache-cells) (i32.const 0) (ref.null eq) (i32.const 32)))

(defun dynamic-binding-step-wat (match &optional link-id)
  ;; Native records share the immutable parent chain with source bindings
  ;; whose cons links refer to existing lexical cells. Only locations are
  ;; cached. Neither resident value nor bound state is stable across calls.
  (flet ((check (id)
           `(if (i32.eq ,(if link-id `(local.tee ,link-id ,id) id) (local.get $id))
              (then ,match))))
    `(if (ref.test (ref $bound-context) (local.get $scan))
      (then
        (local.set $binding (local.get $scan))
        ,(check '(struct.get $bound-context $id (ref.cast (ref $bound-context) (local.get $scan))))
        (local.set $scan (struct.get $native-context $variables (ref.cast (ref $bound-context) (local.get $scan)))))
      (else
        (local.set $binding (struct.get $cons $car (ref.cast (ref $cons) (local.get $scan))))
        ,(check '(struct.get $obj $n (ref.cast (ref $obj) (local.get $binding))))
        (local.set $scan (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $scan))))))))

(define-runtime-function $resolve-dynamic-binding (($scan :nullable-object) ($id i32) ($old i32)) (:nullable-object)
  (:locals ($binding :nullable-object) ($link-id i32) ($occupied i32))
  ;; A complete walk marks every occupied slot in the cached suffix.
  ;; The suffix is nonempty, so zero means we have no summary yet.
  ;; I32.SHL uses the same low five ID bits as the cache index.
  #@(block $found
    (block $absent
      (if (global.get $binding-cache-occupied)
        (then
          (br_if $absent (i32.eqz (i32.and (global.get $binding-cache-occupied)
            (i32.shl (i32.const 1) (local.get $id))))))
        ;; Collect only on a collision. A reset fills the ID table with
        ;; -1, so a walk starting in the middle never qualifies.
        (else
          (if (i32.ne (local.get $old) (i32.const -1))
            (then
              (loop $record
                ,(dynamic-binding-step-wat '(br $found) '$link-id)
                (local.set $occupied (i32.or (local.get $occupied) (i32.shl (i32.const 1) (local.get $link-id))))
                (br_if $record (i32.eqz (ref.is_null (local.get $scan)))))
              (global.set $binding-cache-occupied (local.get $occupied))
              (br $absent)))))
      (loop $seek
        (br_if $absent (ref.is_null (local.get $scan)))
        ,(dynamic-binding-step-wat '(br $found))
        (br $seek)))
    (return (ref.null eq)))
  #@(local.get $binding))

(define-runtime-function $dynamic-binding (($id i32)) (:nullable-object)
  (:locals ($binding :nullable-object) ($slot i32) ($scan :nullable-object) ($old i32)
           ($count i32) ($bit i32))
  ;; Callers establish a nonempty dynamic chain. Its links are immutable,
  ;; so cache locations and misses, never values or globals. An unbound
  ;; location still hides the global.
  #@(local.set $scan (global.get $dynamic-variables))
  #@(local.set $slot (i32.and (local.get $id) (i32.const 31)))
  #@(local.set $bit (i32.shl (i32.const 1) (local.get $slot)))
  ;; Once this exact prefix has been checked for the resident ID,
  ;; repeated reads and writes can reuse its location or absence.
  #@(if (ref.eq (local.get $scan) (global.get $binding-cache-prefix))
    (then
      (if (i32.and (global.get $binding-cache-valid) (local.get $bit))
        (then
          (if (i32.eq (array.get $digits (global.get $binding-cache-ids) (local.get $slot)) (local.get $id))
            (then (return (array.get $objects (global.get $binding-cache-cells) (local.get $slot)))))))))
  ;; Look through short extensions before disturbing the caller's cache.
  ;; Reaching its root after excluding each newer binding permits both
  ;; positive and negative entries. A deeper miss or the end of a
  ;; short unrelated chain resets the cache to the current root.
  ;; Each skipped link excluded exactly this name.
  #@(block $cached
    (block $reset
      (loop $next
        (br_if $cached (ref.eq (local.get $scan) (global.get $binding-cache-environment)))
        ,(dynamic-binding-step-wat '(return (local.get $binding)))
        (br_if $reset (ref.is_null (local.get $scan)))
        (br_if $next (i32.lt_u (local.tee $count (i32.add (local.get $count) (i32.const 1))) (i32.const 4))))
      ;; The fourth link may also have led to the cached root.
      (br_if $cached (ref.eq (local.get $scan) (global.get $binding-cache-environment))))
    (call $clear-binding-cache)
    (global.set $binding-cache-environment (global.get $dynamic-variables)))
  #@(local.set $old (array.get $digits (global.get $binding-cache-ids) (local.get $slot)))
  #@(if (i32.eq (local.get $old) (local.get $id))
    (then (local.set $binding (array.get $objects (global.get $binding-cache-cells) (local.get $slot))))
    (else
      (local.set $binding (call $resolve-dynamic-binding (local.get $scan) (local.get $id) (local.get $old)))
      (array.set $digits (global.get $binding-cache-ids) (local.get $slot) (local.get $id))
      (array.set $objects (global.get $binding-cache-cells) (local.get $slot) (local.get $binding))))
  ;; Changing the prefix invalidates both masks. Replacing an ID
  ;; updates its validity and the miss bit used by $unshadowed-cell.
  #@(if (i32.eqz (ref.eq (global.get $binding-cache-prefix) (global.get $dynamic-variables)))
    (then (global.set $binding-cache-prefix (global.get $dynamic-variables))
          (global.set $binding-cache-valid (i32.const 0))
          (global.set $binding-cache-misses (i32.const 0))))
  #@(global.set $binding-cache-valid (i32.or (global.get $binding-cache-valid) (local.get $bit)))
  #@(global.set $binding-cache-misses
    (select (i32.or (global.get $binding-cache-misses) (local.get $bit))
      (i32.and (global.get $binding-cache-misses) (i32.xor (local.get $bit) (i32.const -1)))
      (ref.is_null (local.get $binding))))
  #@(local.get $binding))

(define-runtime-function $value-binding (($id i32)) (:nullable-object)
  #@(block $found (result (ref null eq))
    (if (i32.eqz (ref.is_null (global.get $dynamic-variables)))
      (then (br_on_non_null $found (call $dynamic-binding (local.get $id)))))
    (call $global-binding (local.get $id))))

;; An empty dynamic environment or a cached miss for this exact chain
;; establishes that the global location is current. Resolve it through
;; the live binding index: neither the index nor its entries are stable.
;; Accept only a bound cell. Restored headers, hash words, typed stores,
;; writes to constants and dynamic overrides use general resolution.
(define-runtime-function $unshadowed-cell (($x :nullable-object) ($write i32)) ((ref null $vector))
  (:locals ($symbol (ref $obj)) ($id i32) ($slot i32) ($binding (ref $obj)) ($cell (ref $vector)))
  #@(drop (block $other (result (ref null eq))
    (block $miss
      (local.set $symbol (br_on_cast_fail $other (ref null eq) (ref $obj) (local.get $x)))
      (br_if $miss (i32.ne ,(wat-header-kind '(local.get $symbol)) (i32.const 6)))
      (local.set $id (struct.get $obj $n (local.get $symbol)))
      (br_if $miss (i32.or (i32.lt_s (local.get $id) (i32.const 2))
        (i32.or (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
                (ref.eq (struct.get $obj $b (local.get $symbol)) (global.get $keyword-package)))))
      (if (i32.eqz (ref.is_null (global.get $dynamic-variables)))
        (then
          (br_if $miss (i32.eqz (ref.eq (global.get $dynamic-variables) (global.get $binding-cache-prefix))))
          (local.set $slot (i32.and (local.get $id) (i32.const 31)))
          (br_if $miss (i32.ne (array.get $digits (global.get $binding-cache-ids) (local.get $slot)) (local.get $id)))
          (br_if $miss (i32.eqz (i32.and (global.get $binding-cache-misses) (i32.shl (i32.const 1) (local.get $slot)))))))
      (local.set $binding (br_on_cast_fail $other (ref null eq) (ref $obj)
        (call $symbol-index-get (global.get $value-bindings) (local.get $id))))
      (if (local.get $write)
        (then (br_if $miss (i32.eqz (ref.eq (struct.get $obj $b (local.get $binding))
          (br_on_null $miss (array.get $objects (global.get $symbols) (i32.const 1))))))))
      (local.set $cell (br_on_cast_fail $other (ref null eq) (ref $vector) (struct.get $obj $a (local.get $binding))))
      (br_if $miss (i32.ne (array.len (local.get $cell)) (i32.const 3)))
      (br_if $miss (i32.eqz (ref.is_null (array.get $vector (local.get $cell) (i32.const 2)))))
      (if (ref.eq (array.get $vector (local.get $cell) (i32.const 0)) (ref.i31 (i32.const ,+cell-header+)))
        (then (return (local.get $cell))))
      (br_if $miss (local.get $write))
      (if (ref.eq (array.get $vector (local.get $cell) (i32.const 0)) (ref.i31 (i32.const ,(+ +cell-header+ 3))))
        (then (return (local.get $cell)))))
    (ref.null eq)))
  #@(ref.null $vector))

(defun symbol-write-binding-wat (package)
  (runtime-wat-sequence
    #@(call $require-symbol (local.get $x))
    (symbol-global-constant-wat (wat-fail :malformed-form) t)
    ;; *PACKAGE* has a separate current binding.
    #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
      ,(wat-fragment package))
    #@(if (i32.eqz (ref.is_null (global.get $dynamic-variables)))
      (then (local.set $binding (call $dynamic-binding (local.get $id)))))
    ;; Only a global hit carries the cell admitted by the constant check.
    #@(if (ref.is_null (local.get $binding))
      (then (local.set $binding (local.get $global-binding)))
      (else (local.set $cell (ref.null $vector))))))

(defun symbol-read-binding-wat (self package)
  ;; Testing NIL first leaves a real symbol header on the ordinary path.
  ;; The symbol ID and home are valid for this single lookup.
  (runtime-wat-sequence
    #@(if (ref.is_null (local.get $x)) (then (return ,self)))
    #@(call $require-symbol (local.get $x))
    #@(local.set $symbol (ref.cast (ref $obj) (local.get $x)))
    #@(local.set $id (struct.get $obj $n (local.get $symbol)))
    #@(if (i32.or (i32.le_u (local.get $id) (i32.const 1))
                  (ref.eq (struct.get $obj $b (local.get $symbol)) (global.get $keyword-package)))
        (then (return ,self)))
    #@(if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id '*package*)))
        (then (return ,package)))
    #@(local.set $binding (call $value-binding (local.get $id)))))

(define-runtime-function $boundp (($x :nullable-object)) (i32)
  (:locals ($symbol (ref $obj)) ($id i32) ($binding :nullable-object))
  (symbol-read-binding-wat '(i32.const 1)
    '(if (result i32) (ref.is_null (global.get $dynamic-package))
        (then (global.get $package-bound))
        (else (i32.eqz (call $cell-state (call $car (global.get $dynamic-package)))))))
  #@(if (ref.is_null (local.get $binding)) (then (return (i32.const 0))))
  #@(if (ref.test (ref $bound-context) (local.get $binding))
    (then (return (i32.ne (struct.get $bound-context $state (ref.cast (ref $bound-context) (local.get $binding)))
      (i32.const 1)))))
  #@(i32.ne (call $cell-state (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))) (i32.const 1)))

(define-runtime-function $symbol-value (($x :nullable-object)) (:nullable-object)
  (:locals ($symbol (ref $obj)) ($id i32) ($binding :nullable-object) ($cell (ref $vector)))
  #@(block $ordinary
    (local.set $cell (br_on_null $ordinary (call $unshadowed-cell (local.get $x) (i32.const 0))))
    (return (array.get $vector (local.get $cell) (i32.const 1))))
  (symbol-read-binding-wat '(local.get $x) '(call $active-package))
  #@(if (ref.is_null (local.get $binding)) (then (return (call $unbound-value (local.get $x)))))
  #@(if (ref.test (ref $bound-context) (local.get $binding))
    (then
      (if (i32.eq (struct.get $bound-context $state (ref.cast (ref $bound-context) (local.get $binding))) (i32.const 1))
        (then (return_call $unbound-value (local.get $x))))
      (return (struct.get $bound-context $value (ref.cast (ref $bound-context) (local.get $binding))))))
  #@(local.set $cell (call $vector-data (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))
  #@(if (i32.eq (call $cell-header-state (array.get $vector (local.get $cell) (i32.const 0))) (i32.const 1))
      (then (return (call $unbound-value (local.get $x)))))
  #@(array.get $vector (local.get $cell) (i32.const 1)))

(define-runtime-function $float-trapped (($id i32)) (i32)
  ;; Resolve the active thread's binding only on an exceptional result.
  #@(i32.eqz (ref.is_null (call $symbol-value (call $symbol (local.get $id))))))

(defun symbol-store-cell-wat (state value)
  `(if (ref.is_null (local.get $cell))
    (then (call $store-cell (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))
      (i32.const ,state) ,value))
    (else ,(store-cell-data-wat '$cell state value))))

(define-runtime-function $set-symbol-value (($x :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($id i32) ($symbol (ref $obj)) ($binding :nullable-object) ($global-binding :nullable-object)
           ($cell (ref null $vector)) ($type :nullable-object))
  #@(block $ordinary
    (local.set $cell (br_on_null $ordinary (call $unshadowed-cell (local.get $x) (i32.const 1))))
    (array.set $vector (local.get $cell) (i32.const 1) (call $checked-vector-value (local.get $value)))
    (return (local.get $value)))
  (symbol-write-binding-wat
    #@(then (call $set-current-package (call $require-package (local.get $value))) (return (local.get $value))))
  ;; Native SPECIAL, new globals and ordinary T bindings accept any Lisp
  ;; value. Check the physical representation before the first mutation.
  #@(drop (call $checked-vector-value (local.get $value)))
  #@(if (ref.test (ref $bound-context) (local.get $binding))
    (then
      (struct.set $bound-context $state (ref.cast (ref $bound-context) (local.get $binding)) (i32.const 0))
      (struct.set $bound-context $value (ref.cast (ref $bound-context) (local.get $binding)) (local.get $value))
      (return (local.get $value))))
  #@(if (ref.is_null (local.get $binding))
    (then (global.set $variables (call $bind (global.get $variables) (local.get $x) (local.get $value)))
          (call $register-global-binding (call $car (global.get $variables))))
    (else
      ;; Other types can run predicates. Reload the destination after the check.
      (local.set $type (struct.get $obj $b (ref.cast (ref $obj) (local.get $binding))))
      (if (i32.eqz (ref.eq (local.get $type) (call $symbol (i32.const 1))))
        (then (call $check-type (local.get $value) (local.get $type))
              (local.set $cell (ref.null $vector))))
      ,(symbol-store-cell-wat 0 '(local.get $value))))
  #@(local.get $value))

(define-runtime-function $makunbound (($x :nullable-object)) (:nullable-object)
  (:locals ($id i32) ($symbol (ref $obj)) ($binding :nullable-object) ($global-binding :nullable-object)
           ($cell (ref null $vector)))
  (symbol-write-binding-wat
    #@(then (if (ref.is_null (global.get $dynamic-package)) (then (global.set $package-bound (i32.const 0)))
              (else (call $set-cell-state (call $car (global.get $dynamic-package)) (i32.const 1))))
            (return (local.get $x))))
  #@(if (ref.test (ref $bound-context) (local.get $binding))
    (then
      (struct.set $bound-context $state (ref.cast (ref $bound-context) (local.get $binding)) (i32.const 1))
      (struct.set $bound-context $value (ref.cast (ref $bound-context) (local.get $binding)) (ref.null eq))
      (return (local.get $x))))
  #@(if (i32.eqz (ref.is_null (local.get $binding)))
    (then ,(symbol-store-cell-wat 1 '(ref.null eq))))
  #@(local.get $x))

(define-runtime-function $symbol-plist (($x :nullable-object)) (:nullable-object)
  #@(call $require-symbol (local.get $x))
  #@(if (ref.is_null (local.get $x)) (then (return (global.get $nil-plist))))
  #@(struct.get $obj $c (ref.cast (ref $obj) (local.get $x))))

(define-runtime-function $set-symbol-plist (($x :nullable-object) ($plist :nullable-object)) (:nullable-object)
  #@(call $require-symbol (local.get $x))
  (wat-fail-when #@(i32.rem_u (call $length (local.get $plist)) (i32.const 2)) :malformed-form)
  #@(if (ref.is_null (local.get $x)) (then (global.set $nil-plist (local.get $plist)))
      (else (struct.set $obj $c (ref.cast (ref $obj) (local.get $x)) (local.get $plist))))
  #@(local.get $plist))

(defun $property-set-location ()
  (runtime-function-definition '$property-set-location
    (wat-fragment (miricl-cross:runtime-kernel-wat '$property-set-location 'miricl-runtime:property-set-location))))

;; Keep the empty/first-property cases at the checked boundary. The remaining
;; traversal runs in CL; its result also identifies malformed storage to check.
(define-runtime-function $get-properties-native (($plist :nullable-object) ($indicators :nullable-object)) (:nullable-object)
  (:locals ($key :nullable-object) ($value :nullable-object))
  #@(if (ref.is_null (local.get $plist))
    (then (return (call $three-values (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(local.set $key (call $car (local.get $plist)))
  #@(local.set $value (call $cdr (local.get $plist)))
  #@(if (i32.ne (call $tag (local.get $value)) (i32.const 7))
    (then (call $list-type-error (local.get $value) (i32.const ,(runtime-symbol-id 'cons)))))
  #@(if (call $member-eq (local.get $key) (local.get $indicators))
    (then (return (call $three-values (local.get $key) (call $car (local.get $value)) (local.get $plist)))))
  #@(local.set $plist (call $cdr (local.get $value)))
  #@(if (ref.is_null (local.get $plist))
    (then (return (call $three-values (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(local.set $plist (call $property-set-location (local.get $plist) (local.get $indicators)))
  #@(if (ref.is_null (local.get $plist))
    (then (return (call $three-values (ref.null eq) (ref.null eq) (ref.null eq)))))
  #@(local.set $key (call $car (local.get $plist)))
  #@(local.set $value (call $cdr (local.get $plist)))
  #@(if (i32.ne (call $tag (local.get $value)) (i32.const 7))
    (then (call $list-type-error (local.get $value) (i32.const ,(runtime-symbol-id 'cons)))))
  #@(call $three-values (local.get $key) (call $car (local.get $value)) (local.get $plist)))

(defun $property-value ()
  (runtime-function-definition '$property-value
    (wat-fragment (miricl-cross:runtime-kernel-wat '$property-value 'miricl-runtime:property-value))))

(define-runtime-function $getf-native
    (($plist :nullable-object) ($indicator :nullable-object) ($default :nullable-object)) (:nullable-object)
  (:locals ($cursor :nullable-object) ($anchor :nullable-object) ($value :nullable-object)
           ($found i32) ($limit i32) ($done i32) ($span i64) ($power i64))
  #@(local.set $cursor (local.get $plist))
  #@(local.set $anchor (local.get $cursor))
  #@(local.set $power (i64.const 1))
  ;; Check the whole spine, retaining the first matching value. A single
  ;; traversal also avoids trusting an earlier properness check after service.
  #@(block $end (loop $strip
    (br_if $end (ref.is_null (local.get $cursor)))
    (local.set $limit (call $unit-strip-limit (i32.const 2048)))
    (local.set $done (i32.const 0))
    (block $finish (loop $pair
      (br_if $finish (ref.is_null (local.get $cursor)))
      (local.set $value (call $cdr (local.get $cursor)))
      (if (ref.is_null (local.get $value))
        (then
          (if (i32.eqz (local.get $found))
            (then (call $list-type-error (local.get $value) (i32.const ,(runtime-symbol-id 'cons)))))
          (local.set $cursor (ref.null eq)) (br $finish)))
      (if (i32.and (i32.eqz (local.get $found)) (ref.eq (call $car (local.get $cursor)) (local.get $indicator)))
        (then (local.set $default (call $car (local.get $value))) (local.set $found (i32.const 1))))
      (local.set $cursor (call $cdr (local.get $value)))
      (local.set $done (i32.add (local.get $done) (i32.const 1)))
      (if (ref.eq (local.get $cursor) (local.get $anchor))
        (then (call $type-fail (local.get $plist) (call $symbol-value ,(clos-library-reference '%proper-list-type))
          (i32.const ,(runtime-error-code :expected-designator)))))
      (local.set $span (i64.add (local.get $span) (i64.const 1)))
      (if (i64.eq (local.get $span) (local.get $power))
        (then (local.set $span (i64.const 0)) (local.set $anchor (local.get $cursor))
          (local.set $power (i64.shl (local.get $power) (i64.const 1)))))
      (br_if $pair (i32.lt_u (local.get $done) (local.get $limit)))))
    (if (local.get $done) (then (call $sequence-strip-complete (local.get $done) (i32.const 1))))
    (br $strip)))
  #@(local.get $default))

(defun $property-link-cell ()
  (runtime-function-definition '$property-link-cell
    (wat-fragment (miricl-cross:runtime-kernel-wat '$property-link-cell 'miricl-runtime:property-link-cell))))

(define-runtime-function $property-list-edit
    (($plist :nullable-object) ($indicator :nullable-object) ($value :nullable-object) ($remove i32)) (:nullable-object i32)
  (:locals ($scan :nullable-object) ($cell :nullable-object) ($previous :nullable-object))
  #@(local.set $scan (local.get $plist))
  #@(block $missing (br_if $missing (ref.is_null (local.get $scan)))
    (local.set $cell (call $cdr (local.get $scan)))
    (if (i32.ne (call $tag (local.get $cell)) (i32.const 7))
      (then (call $list-type-error (local.get $cell) (i32.const ,(runtime-symbol-id 'cons)))))
    (if (i32.eqz (ref.eq (call $car (local.get $scan)) (local.get $indicator)))
      (then
        ;; Avoid entering the scanner for a single-property miss.
        (local.set $scan (call $cdr (local.get $cell)))
        (br_if $missing (ref.is_null (local.get $scan)))
        (local.set $previous (call $property-link-cell (local.get $cell) (local.get $indicator)))
        (local.set $scan (call $cdr (local.get $previous)))
        (br_if $missing (ref.is_null (local.get $scan)))
        (local.set $cell (call $cdr (local.get $scan)))
        (if (i32.ne (call $tag (local.get $cell)) (i32.const 7))
          (then (call $list-type-error (local.get $cell) (i32.const ,(runtime-symbol-id 'cons)))))))
    (if (local.get $remove)
      (then (if (ref.is_null (local.get $previous))
        (then (local.set $plist (call $cdr (local.get $cell))))
        (else (struct.set $cons $cdr (ref.cast (ref $cons) (local.get $previous)) (call $cdr (local.get $cell))))))
      (else (struct.set $cons $car (ref.cast (ref $cons) (local.get $cell)) (local.get $value))))
    (return (local.get $plist) (i32.const 1)))
  #@(if (i32.eqz (local.get $remove)) (then (local.set $plist
    (call $cons (local.get $indicator) (call $cons (local.get $value) (local.get $plist))))))
  #@(local.get $plist) #@(i32.const 0))

(define-runtime-function $property-list-edit-values
    (($plist :nullable-object) ($indicator :nullable-object) ($value :nullable-object) ($remove i32)) (:nullable-object)
  (:locals ($result :nullable-object) ($found i32))
  #@(call $property-list-edit (local.get $plist) (local.get $indicator) (local.get $value) (local.get $remove))
  #@(local.set $found) #@(local.set $result)
  #@(call $two-values (local.get $result) (call $bool (local.get $found))))

(defun $property-cell ()
  (runtime-function-definition '$property-cell
    (wat-fragment (miricl-cross:runtime-kernel-wat '$property-cell 'miricl-runtime:property-cell))))

(defun $put-property-box ()
  (runtime-function-definition '$put-property-box
    (wat-fragment (miricl-cross:runtime-kernel-wat '$put-property-box 'miricl-runtime:put-property-box))))

(defun $remove-property-box ()
  (runtime-function-definition '$remove-property-box
    (wat-fragment (miricl-cross:runtime-kernel-wat '$remove-property-box 'miricl-runtime:remove-property-box :result :truth))))

(define-runtime-function $put-property (($x :nullable-object) ($key :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($plist :nullable-object) ($box :nullable-object) ($result :nullable-object))
  #@(local.set $plist (call $symbol-plist (local.get $x)))
  #@(local.set $box (call $cons (local.get $plist) (ref.null eq)))
  #@(local.set $result (call $put-property-box (local.get $box) (local.get $key) (local.get $value)))
  #@(if (i32.eqz (ref.eq (local.get $plist) (call $car (local.get $box))))
    (then (drop (call $set-symbol-plist (local.get $x) (call $car (local.get $box))))))
  #@(local.get $result))

(define-runtime-function $remprop (($x :nullable-object) ($key :nullable-object)) (i32)
  (:locals ($plist :nullable-object) ($box :nullable-object) ($found i32))
  #@(local.set $plist (call $symbol-plist (local.get $x)))
  #@(local.set $box (call $cons (local.get $plist) (ref.null eq)))
  #@(local.set $found (call $remove-property-box (local.get $box) (local.get $key)))
  #@(if (i32.eqz (ref.eq (local.get $plist) (call $car (local.get $box))))
    (then (drop (call $set-symbol-plist (local.get $x) (call $car (local.get $box))))))
  #@(local.get $found))

(defun $copy-list ()
  (runtime-function-definition '$copy-list
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-list 'miricl-runtime:copy-proper-list))))

(define-runtime-function $wrapper-source-function (($function (ref $obj))) (:nullable-object)
  (:locals ($mode i32))
  #@(if (ref.test (ref $direct-function) (local.get $function))
    (then
      (local.set $mode (struct.get $direct-function $mode (ref.cast (ref $direct-function) (local.get $function))))
      (if (i32.eq (local.get $mode) (i32.const 19))
        (then (return (struct.get $direct-function $slot (ref.cast (ref $direct-function) (local.get $function))))))
      (if (i32.le_u (i32.sub (local.get $mode) (i32.const 17)) (i32.const 1))
        (then (return (struct.get $direct-function $owner (ref.cast (ref $direct-function) (local.get $function))))))))
  #@(struct.get $obj $a (local.get $function)))

;; A private, non-binding entry prefixes a source closure's environment or
;; a compiled function's name. A and B hold documentation and definition
;; data. C may hold (parameters . body) before interpreter normalization.
;; The name itself can be a cons, as in (SETF name). A lexical BLOCK NIL
;; binding has the same numeric id but must stay in the environment.
(define-runtime-function $function-marker (($env :nullable-object)) (:nullable-object)
  (:locals ($marker :nullable-object))
  #@(if (ref.test (ref $cons) (local.get $env))
    (then (local.set $marker (call $car (local.get $env)))
      (if (i32.and (ref.test (ref $obj) (local.get $marker))
                   (i32.eqz (ref.test (ref $environment-binding) (local.get $marker))))
        (then (if (i32.and (i32.eq (call $tag (local.get $marker)) (i32.const 9))
                            (i32.eq (call $value-n (local.get $marker)) (i32.const -1)))
          (then (return (local.get $marker))))))))
  #@(ref.null eq))

(define-runtime-function $function-name-or-env (($function :nullable-object)) (:nullable-object)
  (:locals ($env :nullable-object))
  #@(local.set $env (struct.get $obj $c (ref.cast (ref $obj) (local.get $function))))
  #@(if (result (ref null eq)) (ref.is_null (call $function-marker (local.get $env)))
    (then (local.get $env)) (else (call $cdr (local.get $env)))))

(define-runtime-function $function-attribute
    (($function :nullable-object) ($value :nullable-object) ($op i32)) (:nullable-object)
  (:locals ($env :nullable-object) ($marker :nullable-object) ($code i32) ($write i32))
  #@(local.set $write (i32.and (local.get $op) (i32.const 1)))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8))
    (then (call $type-fail (local.get $function) (call $symbol (i32.const ,(runtime-symbol-id 'function)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (i32.or (ref.test (ref $direct-function) (local.get $function))
               (ref.test (ref $generic-discriminator) (local.get $function)))
    (then
      (return_call $function-attribute
        (call $wrapper-source-function (ref.cast (ref $obj) (local.get $function)))
        (local.get $value) (local.get $op))))
  #@(if (i32.eq (local.get $op) (i32.const 1))
    (then (if (i32.and (i32.eqz (ref.is_null (local.get $value)))
                      (i32.eqz (call $stringp-native (local.get $value))))
      (then (call $type-fail (local.get $value) (call $symbol (i32.const ,(runtime-symbol-id 'string)))
        (i32.const ,(runtime-error-code :expected-designator)))))))
  #@(local.set $code (call $value-n (local.get $function)))
  ;; Ordinary builtins (symbol ID + 1) have the same free metadata slot
  ;; as private primitives. Keep special function representations out.
  #@(if (i32.and (i32.gt_u (local.get $code) (i32.const ,(length *runtime-symbols*)))
          (i32.and (i32.ge_u (i32.sub (local.get $code) (i32.const ,+clos-primitive-base+))
                             (i32.const ,(length *clos-primitives*)))
            (i32.and (i32.ne (local.get $code) (i32.const 2147483641))
                     (i32.ne (local.get $code) (i32.const 2147483644)))))
    (then (return (if (result (ref null eq)) (local.get $write)
      (then (local.get $value)) (else (ref.null eq))))))
  #@(local.set $env (struct.get $obj $c (ref.cast (ref $obj) (local.get $function))))
  #@(local.set $marker (call $function-marker (local.get $env)))
  #@(if (i32.eqz (local.get $write))
    (then
      (if (ref.is_null (local.get $marker)) (then (return (ref.null eq))))
      (return (if (result (ref null eq)) (local.get $op)
        (then (struct.get $obj $b (ref.cast (ref $obj) (local.get $marker))))
        (else (struct.get $obj $a (ref.cast (ref $obj) (local.get $marker))))))))
  #@(if (ref.is_null (local.get $marker))
    (then
      (if (ref.is_null (local.get $value)) (then (return (ref.null eq))))
      (local.set $marker (call $node (i32.const 9) (i32.const -1) (ref.null eq) (ref.null eq) (ref.null eq)))
      (struct.set $obj $c (ref.cast (ref $obj) (local.get $function))
        (call $cons (local.get $marker) (local.get $env)))))
  #@(if (i32.eq (local.get $op) (i32.const 1))
    (then (struct.set $obj $a (ref.cast (ref $obj) (local.get $marker)) (local.get $value)))
    (else (struct.set $obj $b (ref.cast (ref $obj) (local.get $marker)) (local.get $value))))
  #@(local.get $value))

(define-runtime-function $function-documentation
    (($function :nullable-object) ($value :nullable-object) ($write i32)) (:nullable-object)
  #@(call $function-attribute (local.get $function) (local.get $value) (local.get $write)))

;; An occurrence belongs to its supplying cell. Mirror that association in
;; the reader's bounded index for the copied body and parameter specs only.
;; The snapshot already checked these spines. Never descend into forms.
(define-runtime-function $copy-closure-sites
    (($source :nullable-object) ($copy :nullable-object) ($params i32)) ()
  (:locals ($form :nullable-object) ($found :nullable-object)
           ($origin (ref $vector)) ($mark (ref $vector)))
  (wat-list-loop ($source)
    #@(local.set $form (call $car (local.get $source)))
    #@(block $advance
      (if (i32.eqz (ref.eq (local.get $form) (call $car (local.get $copy))))
        (then
          (if (local.get $params)
            (then (call $copy-closure-sites (local.get $form) (call $car (local.get $copy)) (i32.const 0))))
          (br $advance)))
      (local.set $found (call $diagnostic-index (local.get $source) (ref.null eq) (i32.const 1)))
      (br_if $advance (ref.is_null (local.get $found)))
      (local.set $origin (call $vector-data (local.get $found)))
      ,(wat-fail-when #@(i32.ne (call $vector-length (local.get $origin)) (i32.const 9)) :malformed-form)
      (br_if $advance (i32.eqz (ref.eq (local.get $source) (array.get $vector (local.get $origin) (i32.const 5)))))
      (br_if $advance (i32.eqz (ref.eq (local.get $form) (array.get $vector (local.get $origin) (i32.const 1)))))
      (local.set $mark (call $vector-allocate (i32.const 9)))
      (array.copy $vector $vector (local.get $mark) (i32.const 0) (local.get $origin) (i32.const 0) (i32.const 9))
      (array.set $vector (local.get $mark) (i32.const 5) (local.get $copy))
      (drop (call $diagnostic-index (local.get $copy) (local.get $mark) (i32.const 1))))
    #@(local.set $copy (call $cdr (local.get $copy)))))

;; Copy the outer spine and, for lambda lists, parameter specs and explicit
;; keyword pairs. Forms and literal objects retain their identities.
(define-runtime-function $closure-spine (($source :nullable-object) ($params i32)) (:nullable-object)
  (:locals ($copy :nullable-object))
  #@(if (ref.is_null (local.get $source)) (then (return (ref.null eq))))
  #@(local.set $copy (call $clos-list-snapshot (local.get $source) (local.get $params)))
  #@(if (ref.is_null (local.get $copy))
    (then ,(wat-invalid-spine '(call $secondary-value))))
  #@(if (i32.eqz (ref.is_null (global.get $diagnostic-input)))
    (then (call $copy-closure-sites (local.get $source) (local.get $copy) (local.get $params))))
  #@(local.get $copy))

;; Only source closures reach this selector. Both closed and live-environment
;; compilation still validate the returned syntax through the HIR frontend.
(define-runtime-function $source-closure-parts
    (($function :nullable-object)) (:nullable-object :nullable-object)
  (:locals ($source :nullable-object) ($params :nullable-object) ($body :nullable-object))
  #@(local.set $source (call $function-marker
    (struct.get $obj $c (ref.cast (ref $obj) (local.get $function)))))
  #@(if (i32.eqz (ref.is_null (local.get $source)))
    (then (local.set $source (struct.get $obj $c (ref.cast (ref $obj) (local.get $source))))))
  #@(if (ref.is_null (local.get $source))
    (then
      (local.set $params (struct.get $obj $a (ref.cast (ref $obj) (local.get $function))))
      (local.set $body (struct.get $obj $b (ref.cast (ref $obj) (local.get $function)))))
    (else
      (local.set $params (call $car (local.get $source)))
      (local.set $body (call $cdr (local.get $source)))))
  #@(call $closure-spine (local.get $params) (i32.const 1))
  #@(call $closure-spine (local.get $body) (i32.const 0)))

(define-runtime-function $function-lambda-expression-native (($function :nullable-object)) (:nullable-object)
  (:locals ($params :nullable-object) ($body :nullable-object) ($scan :nullable-object) ($doc :nullable-object)
           ($source :nullable-object) ($name :nullable-object) ($closure :nullable-object) ($id i32))
  #@(if (i32.ne (call $tag (local.get $function)) (i32.const 8))
    (then (call $type-fail (local.get $function) (call $symbol (i32.const ,(runtime-symbol-id 'function)))
      (i32.const ,(runtime-error-code :expected-designator)))))
  #@(if (i32.or (ref.test (ref $direct-function) (local.get $function))
               (ref.test (ref $generic-discriminator) (local.get $function)))
    (then
      (return_call $function-lambda-expression-native
        (call $wrapper-source-function (ref.cast (ref $obj) (local.get $function))))))
  #@(if (ref.test (ref $native-function) (local.get $function))
    (then (return (call $three-values (ref.null eq) (call $symbol (i32.const 1))
      (call $function-name-or-env (local.get $function))))))
  #@(local.set $id (call $value-n (local.get $function)))
  #@(if (i32.eq (local.get $id) (i32.const 2147483641))
    (then (return (call $three-values
      (ref.null eq)
      (call $bool (i32.ne (call $vector-length (call $vector-data
        (struct.get $obj $b (ref.cast (ref $obj) (local.get $function))))) (i32.const 0)))
      (call $function-name-or-env (local.get $function))))))
  #@(local.set $closure (call $symbol (i32.const 1)))
  #@(if (i32.eqz (local.get $id))
    (then
      (local.set $closure (call $bool (i32.eqz (ref.is_null (call $function-name-or-env (local.get $function))))))
      (call $source-closure-parts (local.get $function))
      (local.set $body) (local.set $params)
      (local.set $scan (local.get $body))
      (block $declarations-done (loop $declarations
        (br_if $declarations-done (i32.ne (call $operator (call $car (local.get $scan)))
          (i32.const ,(runtime-symbol-id 'declare))))
        (local.set $scan (call $cdr (local.get $scan))) (br $declarations)))
      (if (i32.eq (call $operator (call $car (local.get $scan))) (i32.const ,(runtime-symbol-id 'block)))
        (then (local.set $name (call $car (call $cdr (call $car (local.get $scan)))))))
      (local.set $doc (call $function-documentation (local.get $function) (ref.null eq) (i32.const 0)))
      (if (i32.eqz (ref.is_null (local.get $doc)))
        (then (if (ref.is_null (local.get $body))
          (then (local.set $body (call $cons (ref.null eq) (ref.null eq)))))
          (local.set $body (call $cons (local.get $doc) (local.get $body)))))
      (local.set $source (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'lambda)))
        (call $cons (local.get $params) (local.get $body)))))
    (else (if (i32.lt_u (i32.sub (local.get $id) (i32.const 1)) (i32.const ,(length *runtime-symbols*)))
      (then (local.set $name (call $symbol (i32.sub (local.get $id) (i32.const 1))))))))
  #@(call $three-values (local.get $source) (local.get $closure) (local.get $name)))

(define-runtime-function $function-name-symbol (($name :nullable-object)) (:nullable-object)
  (:locals ($pair (ref $cons)) ($rest :nullable-object) ($head :nullable-object) ($symbol :nullable-object))
  ;; Read only the two cells of (SETF symbol). A raw pool can contain private
  ;; GC objects at any position. An object header alone does not establish a
  ;; symbol, and NIL is a symbol without a header.
  #@(block $invalid
    (if (i32.eqz (ref.test (ref $cons) (local.get $name)))
      (then
        (if (ref.is_null (local.get $name)) (then (return (local.get $name))))
        (br_if $invalid (i32.eqz (ref.test (ref $obj) (local.get $name))))
        (if (i32.eq (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $name)))
                       (i32.const 63)) (i32.const 6))
          (then (return (local.get $name))))
        (br $invalid)))
    (local.set $pair (ref.cast (ref $cons) (local.get $name)))
    (local.set $head (struct.get $cons $car (local.get $pair)))
    (br_if $invalid (i32.eqz (ref.test (ref $obj) (local.get $head))))
    (br_if $invalid (i32.ne (call $id (local.get $head)) (i32.const ,(runtime-symbol-id 'setf))))
    (local.set $rest (struct.get $cons $cdr (local.get $pair)))
    (br_if $invalid (i32.eqz (ref.test (ref $cons) (local.get $rest))))
    (local.set $pair (ref.cast (ref $cons) (local.get $rest)))
    (local.set $symbol (struct.get $cons $car (local.get $pair)))
    (br_if $invalid (i32.eqz (ref.test (ref null $obj) (local.get $symbol))))
    (if (i32.and (ref.is_null (struct.get $cons $cdr (local.get $pair))) (call $symbolp (local.get $symbol)))
      (then (return (local.get $symbol)))))
  #@(call $type-fail (local.get $name) (call $symbol-value ,(clos-library-reference '%function-name-type))
    (i32.const ,(runtime-error-code :expected-designator)))
  #@(unreachable))

(define-runtime-function $native-function-flags (($id i32)) (i32)
  #@(if (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*))) (then (return (i32.const 0))))
  #@(i32.shr_u (array.get $digits (global.get $native-function-flags) (i32.shr_u (local.get $id) (i32.const 3)))
    (i32.shl (i32.and (local.get $id) (i32.const 7)) (i32.const 2))))

(define-runtime-function $fdefinition-accessor (($name :nullable-object)) (:nullable-object)
  (:locals ($macro :nullable-object))
  #@(if (call $symbolp (local.get $name))
    (then (local.set $macro (call $macro-function (local.get $name) (ref.null eq)))
      (if (i32.eqz (ref.is_null (local.get $macro))) (then (return (local.get $macro))))
      (if (i32.and (call $native-function-flags (call $id (local.get $name))) (i32.const 12))
        (then (return (local.get $name))))))
  #@(call $fdefinition (local.get $name)))

;; A literal or global compound function name must still be a proper
;; (SETF symbol) pair now. Read its current binding after validating both
;; cells. Keep NIL a valid symbol and avoid retaining any name or target.
(define-runtime-function $setf-name-binding (($name :nullable-object)) (:nullable-object)
  (:locals ($symbol :nullable-object))
  #@(local.set $symbol (call $function-name-symbol (local.get $name)))
  #@(call $symbol-index-get (global.get $setf-bindings)
    (if (result i32) (ref.is_null (local.get $symbol)) (then (i32.const 0))
      (else (struct.get $obj $n (ref.cast (ref $obj) (local.get $symbol)))))))

(define-runtime-function $function-binding (($name :nullable-object)) (:nullable-object)
  #@(if (ref.test (ref $cons) (local.get $name))
    (then (return_call $setf-name-binding (local.get $name))))
  #@(if (i32.eqz (call $symbolp (local.get $name)))
    (then (drop (call $function-name-symbol (local.get $name)))))
  #@(call $symbol-index-get (global.get $function-bindings)
    (if (result i32) (ref.is_null (local.get $name)) (then (i32.const 0))
      (else (struct.get $obj $n (ref.cast (ref $obj) (local.get $name)))))))

(define-runtime-function $fdefinition (($name :nullable-object)) (:nullable-object)
  (:locals ($symbol (ref $obj)) ($value :nullable-object))
  #@(block $found
    (block $other
      (block $heap (result (ref $obj))
        (br_on_cast $heap (ref null eq) (ref $obj) (local.get $name))
        (drop)
        (if (ref.is_null (local.get $name))
          (then
            (local.set $value (call $symbol-index-get (global.get $function-bindings) (i32.const 0)))
            (br $found)))
        ,(wat-fail-when #@(i32.eqz (call $lisp-value-p (local.get $name))) :malformed-form)
        (br $other))
      (local.set $symbol)
      (if (i32.eq (i32.and (struct.get $obj $tag (local.get $symbol)) (i32.const 63)) (i32.const 6))
        (then
          (local.set $value (call $symbol-index-get (global.get $function-bindings)
            (struct.get $obj $n (local.get $symbol))))
          (br $found))))
    (local.set $value (call $function-binding (local.get $name))))
  #@(if (i32.eqz (ref.is_null (local.get $value))) (then (return (local.get $value))))
  #@(global.set $undefined-name (local.get $name))
  (wat-fail :undefined-function)
  #@(unreachable))

(define-runtime-function $canonical-builtin-function (($id i32) ($setf i32)) (:nullable-object)
  (:locals ($slot i32) ($function :nullable-object))
  ;; Only checked core builtin IDs reach this internal factory. The same
  ;; objects are installed publicly during bootstrap and retained privately
  ;; for sealed runtime workers, including references needed before install.
  #@(local.set $slot (i32.add (i32.shl (local.get $id) (i32.const 1)) (local.get $setf)))
  #@(local.set $function (array.get $objects (global.get $canonical-builtin-functions) (local.get $slot)))
  #@(if (ref.is_null (local.get $function))
    (then (local.set $function (call $node (i32.const 8)
      (if (result i32) (local.get $setf)
        (then (i32.sub (i32.const -1) (local.get $id)))
        (else (i32.add (local.get $id) (i32.const 1))))
      (ref.null eq) (ref.null eq) (ref.null eq)))
      (array.set $objects (global.get $canonical-builtin-functions) (local.get $slot) (local.get $function))))
  #@(local.get $function))

(define-runtime-function $standard-function-flags (($id i32)) (i32)
  ;; Exact target identities from the ANSI inventory, independent of native
  ;; dispatch support. Method-local functions have no fixed global entry.
  #@(if (i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*)))
    (then (return (i32.const 0))))
  #@(i32.and (i32.const 3)
    (i32.shr_u (array.get $digits (global.get $standard-function-flags)
      (i32.shr_u (local.get $id) (i32.const 4)))
      (i32.shl (i32.and (local.get $id) (i32.const 15)) (i32.const 1)))))

(define-runtime-function $register-standard-function
    (($id i32) ($setf i32) ($value :nullable-object)) ()
  #@(if (i32.and (call $standard-function-flags (local.get $id))
      (i32.shl (i32.const 1) (local.get $setf)))
    (then (call $symbol-index-set
      (if (result (ref $symbol-index)) (local.get $setf)
        (then (global.get $standard-setf-bindings))
        (else (global.get $standard-function-bindings)))
      (local.get $id) (local.get $value)))))

(define-runtime-function $standard-function-code (($code i32)) (:nullable-object)
  (:locals ($id i32) ($setf i32) ($table (ref $symbol-index)) ($value :nullable-object))
  ;; The signed code is an identity, never a promise of builtin availability.
  ;; Check it before indexing; -1-CODE is safe even for the least i32 value.
  #@(local.set $setf (i32.lt_s (local.get $code) (i32.const 0)))
  #@(local.set $id (if (result i32) (local.get $setf)
    (then (i32.sub (i32.const -1) (local.get $code)))
    (else (i32.sub (local.get $code) (i32.const 1)))))
  (wat-fail-when #@(i32.eqz (i32.and (call $standard-function-flags (local.get $id))
    (i32.shl (i32.const 1) (local.get $setf)))) :malformed-form)
  ;; Admission bounds the ID to the dense bootstrap symbol inventory.
  #@(local.set $table (if (result (ref $symbol-index)) (local.get $setf)
    (then (global.get $standard-setf-bindings))
    (else (global.get $standard-function-bindings))))
  #@(local.set $value (array.get $objects (struct.get $symbol-index $dense (local.get $table)) (local.get $id)))
  ;; Sealed kernels can execute during bootstrap before public builtin
  ;; installation. Only genuine dispatch-supported builtin identities have
  ;; an early entry; Lisp bodies and generic protocols must be installed.
  #@(if (ref.is_null (local.get $value))
    (then (if (i32.and (call $native-function-flags (local.get $id))
        (i32.shl (i32.const 1) (local.get $setf)))
      (then (return_call $canonical-builtin-function (local.get $id) (local.get $setf))))))
  #@(if (ref.is_null (local.get $value))
    (then (global.set $undefined-name
      (if (result (ref null eq)) (local.get $setf)
        (then (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'setf)))
          (call $cons (call $symbol (local.get $id)) (ref.null eq))))
        (else (call $symbol (local.get $id)))))
      ,(wat-fail :undefined-function)))
  #@(local.get $value))

(define-runtime-function $standard-function-reference (($name :nullable-object)) (:nullable-object)
  (:locals ($symbol (ref $obj)) ($id i32) ($setf i32) ($value :nullable-object))
  ;; Ordinary standard names are heap symbols with dense bootstrap IDs.
  ;; Read their exact installed entry, leaving SETF and bootstrap fallback
  ;; to the same checked path used for other names.
  #@(block $ordinary
    (block $heap (result (ref $obj))
      (br_on_cast $heap (ref null eq) (ref $obj) (local.get $name))
      (drop)
      (br $ordinary))
    (local.set $symbol)
    (br_if $ordinary (i32.ne (i32.and (struct.get $obj $tag (local.get $symbol))
      (i32.const 63)) (i32.const 6)))
    (local.set $id (struct.get $obj $n (local.get $symbol)))
    (if (i32.eqz (i32.and (call $standard-function-flags (local.get $id)) (i32.const 1)))
      (then (return_call $fdefinition (local.get $name))))
    (local.set $value (array.get $objects
      (struct.get $symbol-index $dense (global.get $standard-function-bindings)) (local.get $id)))
    (if (i32.eqz (ref.is_null (local.get $value))) (then (return (local.get $value))))
    (return_call $standard-function-code (i32.add (local.get $id) (i32.const 1))))
  #@(local.set $setf (i32.eqz (call $symbolp (local.get $name))))
  #@(local.set $id (call $id (call $function-name-symbol (local.get $name))))
  #@(if (i32.and (call $standard-function-flags (local.get $id))
      (i32.shl (i32.const 1) (local.get $setf)))
    (then (return_call $standard-function-code
      (if (result i32) (local.get $setf)
        (then (i32.sub (i32.const -1) (local.get $id)))
        (else (i32.add (local.get $id) (i32.const 1)))))))
  #@(call $fdefinition (local.get $name)))

(define-runtime-function $kernel-function-reference (($name :nullable-object)) (:nullable-object)
  (:locals ($symbol :nullable-object) ($setf i32) ($id i32) ($mask i32))
  ;; This resolver is used only by trusted runtime-kernel FUNCTION references.
  ;; Explicit FDEFINITION and user/application compilation remain dynamic.
  ;; Validate before reading IDs or indexing the finite core builtin cache.
  #@(local.set $symbol (call $function-name-symbol (local.get $name)))
  #@(local.set $setf (i32.eqz (call $symbolp (local.get $name))))
  #@(local.set $id (call $id (local.get $symbol)))
  #@(local.set $mask (i32.shl (i32.const 1) (local.get $setf)))
  #@(if (i32.and (call $native-function-flags (local.get $id)) (local.get $mask))
    (then (return (call $canonical-builtin-function (local.get $id) (local.get $setf)))))
  ;; Private library functions and names without a target builtin keep their
  ;; existing binding contract, regardless of host FBOUNDP or package names.
  #@(call $fdefinition (local.get $name)))

(define-runtime-function $kernel-setter-function-reference (($id i32)) (:nullable-object)
  ;; The host linker proves the literal is exactly (SETF core-symbol).
  ;; Preserve that reference without allocating its name conses per call.
  (wat-fail-when #@(i32.ge_u (local.get $id) (i32.const ,(length *runtime-symbols*))) :malformed-form)
  #@(if (i32.and (call $native-function-flags (local.get $id)) (i32.const 2))
    (then (return (call $canonical-builtin-function (local.get $id) (i32.const 1)))))
  #@(call $fdefinition
    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'setf)))
      (call $cons (call $symbol (local.get $id)) (ref.null eq)))))

;; Callers validate the name and function. NIL clears a binding. Only
;; native and HIR functions store a debug name after the optional marker.
;; Keep the first name across aliases and leave source environments alone.
(define-runtime-function $maybe-name-function (($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($marker :nullable-object))
  #@(if (ref.is_null (local.get $value)) (then (return (local.get $value))))
  #@(if (i32.or (ref.test (ref $native-function) (local.get $value))
                (i32.eq (call $value-n (local.get $value)) (i32.const 2147483641)))
    (then (if (ref.is_null (call $function-name-or-env (local.get $value)))
      (then
        (local.set $marker (call $function-marker (struct.get $obj $c (ref.cast (ref $obj) (local.get $value)))))
        (struct.set $obj $c (ref.cast (ref $obj) (local.get $value))
          (if (result (ref null eq)) (ref.is_null (local.get $marker)) (then (local.get $name))
            (else (call $cons (local.get $marker) (local.get $name)))))))))
  #@(local.get $value))

;; Package identity follows the live roots across save/restore. Bootstrap
;; installs definitions before DEBUG-READY. The cold compiler image is the
;; development seed and still has to install its own native entry points.
(define-runtime-function $package-locked-p (($package :nullable-object)) (:nullable-object)
  (:locals ($open :nullable-object))
  #@(if (i32.or (ref.is_null (local.get $package)) (i32.eqz (global.get $debug-ready)))
    (then (return (ref.null eq))))
  #@(if (i32.eqz
          ,(cond (*native-compiler-image*
                  `(i32.or (ref.eq (local.get $package) (global.get $cl-package))
                     (i32.or
                       (ref.eq (local.get $package)
                         (call $symbol-home ,(clos-library-reference 'miricl-compiler:*compile-evaluations*)))
                       (ref.eq (local.get $package)
                         (call $symbol-home ,(clos-library-reference 'miricl-debugger:frames))))))
                 (*include-compiler* '(i32.const 0))
                 (t '(ref.eq (local.get $package) (global.get $cl-package)))))
    (then (return (ref.null eq))))
  #@(local.set $open (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*unlocked-packages*)))))
  ;; The public special can be rebound to a malformed or circular list.
  #@(drop (call $length (local.get $open)))
  #@(call $bool (i32.eqz (call $member-eq (local.get $package) (local.get $open)))))

(define-runtime-function $check-package-write (($package :nullable-object) ($name :nullable-object)) ()
  ;; As in SBCL, each package implements itself. The lock remains set when
  ;; *PACKAGE* designates the owner, but writes from there are permitted.
  #@(if (ref.is_null (call $package-locked-p (local.get $package))) (then (return)))
  (wat-fail-when #@(i32.eqz (ref.eq (local.get $package) (call $active-package)))
                 :invalid-package :locked-package #@(call $cons (local.get $name) (local.get $package))))

(define-runtime-function $check-definition (($name :nullable-object)) (:nullable-object)
  (:locals ($symbol :nullable-object))
  #@(local.set $symbol (call $function-name-symbol (local.get $name)))
  #@(if (global.get $debug-ready)
    (then (call $check-package-write (call $symbol-home (local.get $symbol))
            (call $symbol-name (local.get $symbol)))))
  #@(local.get $symbol))

(define-runtime-function $store-function (($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (:locals ($symbol :nullable-object) ($setf i32) ($id i32))
  #@(local.set $symbol (call $check-definition (local.get $name)))
  #@(local.set $setf (i32.eqz (ref.eq (local.get $name) (local.get $symbol))))
  #@(local.set $id (call $id (local.get $symbol)))
  #@(drop (call $maybe-name-function (local.get $name) (local.get $value)))
  ;; A live slot holds the callable itself. NIL clears the slot and leaves
  ;; any never-used sparse page unallocated.
  #@(call $symbol-index-set
    (if (result (ref $symbol-index)) (local.get $setf)
      (then (global.get $setf-bindings)) (else (global.get $function-bindings)))
    (local.get $id) (local.get $value))
  ;; Track actual installation, including source-to-native replacement and
  ;; ordinary-to-generic promotion. Never freeze a public binding on lookup.
  #@(call $register-standard-function (local.get $id) (local.get $setf) (local.get $value))
  #@(call $clos-protocol-binding-changed (local.get $id) (local.get $setf))
  #@(local.get $value))

(define-runtime-function $set-fdefinition (($name :nullable-object) ($value :nullable-object)) (:nullable-object)
  (wat-fail-when #@(i32.ne (call $tag (local.get $value)) (i32.const 8)) :expected-designator)
  #@(if (call $symbolp (local.get $name))
    (then (drop (call $set-macro (local.get $name) (ref.null eq)))))
  #@(call $store-function (local.get $name) (local.get $value)))

(defun $copy-symbol-cl ()
  (runtime-function-definition '$copy-symbol-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$copy-symbol-cl 'miricl-runtime:copy-symbol-value))))

(define-runtime-function $copy-symbol (($x :nullable-object) ($properties :nullable-object)) (:nullable-object)
  (:locals ($function :nullable-object))
  #@(call $require-symbol (local.get $x))
  #@(if (i32.eqz (ref.is_null (local.get $properties)))
    (then (local.set $function (call $function-binding (local.get $x)))))
  #@(call $copy-symbol-cl (local.get $x) (local.get $properties) (local.get $function)))

(defun $generated-name-cl ()
  (runtime-function-definition '$generated-name-cl
    (wat-fragment (miricl-cross:runtime-kernel-wat '$generated-name-cl 'miricl-runtime:generated-symbol-text))))

(define-runtime-function $generated-name (($prefix :nullable-object) ($suffix :nullable-object)) (:nullable-object)
  #@(if (i32.eqz (call $stringp-native (local.get $prefix)))
    (then (call $list-type-error (local.get $prefix) (i32.const ,(runtime-symbol-id 'string)))))
  #@(drop (call $natural-count (local.get $suffix)))
  #@(call $generated-name-cl (local.get $prefix) (local.get $suffix)))

;; FBOUNDP sees global bindings only. A matching ordinary function suffices
;; without inspecting the macro table. Read both roots live, including NIL.
(define-runtime-function $symbol-fboundp (($id i32)) (:nullable-object)
  #@(if (i32.eqz (ref.is_null (call $symbol-index-get (global.get $function-bindings) (local.get $id))))
    (then (return (call $symbol (i32.const 1)))))
  #@(if (i32.eqz (ref.is_null (call $symbol-index-get (global.get $macro-bindings) (local.get $id))))
    (then (return (call $symbol (i32.const 1)))))
  #@(call $bool (i32.and (call $native-function-flags (local.get $id)) (i32.const 12))))

(define-runtime-function $symbol-apply (($id i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($a :nullable-object) ($b :nullable-object) ($rest :nullable-object)
           ($value :nullable-object) ($prefix :nullable-object) ($suffix :nullable-object) ($p :nullable-object))
  #@(local.set $a (call $car (local.get $args)))
  #@(local.set $rest (call $cdr (local.get $args)))
  #@(local.set $b (call $car (local.get $rest)))
  (wat-symbol-case #@(local.get $id)
    (gensym
      (wat-arity 0 1)
      #@(local.set $prefix ,(wat-text-literal "G"))
      #@(if (i32.and (i32.eqz (ref.is_null (local.get $args))) (i32.eqz (call $stringp-native (local.get $a))))
          (then
            (if (i32.ne (call $tag (local.get $a)) (i32.const 1))
              (then (call $type-fail (local.get $a)
                (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'or)))
                  (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'string)))
                    (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'unsigned-byte))) (ref.null eq))))
                (i32.const ,(runtime-error-code :expected-designator)))))
            (local.set $suffix (local.get $a)))
          (else (if (i32.eqz (ref.is_null (local.get $args))) (then (local.set $prefix (local.get $a))))
                (local.set $suffix (call $symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*gensym-counter*)))))))
      #@(local.set $value (call $new-symbol (call $generated-name (local.get $prefix) (local.get $suffix)) (ref.null eq)))
      #@(if (i32.or (ref.is_null (local.get $args)) (call $stringp-native (local.get $a)))
          (then (drop (call $set-symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*gensym-counter*)))
            (call $op (i32.const 0) (local.get $suffix) (call $int (i32.const 1)))))))
      #@(return (local.get $value)))
    (gentemp
      (wat-arity 0 2)
      #@(local.set $prefix (if (result (ref null eq)) (ref.is_null (local.get $args))
        (then ,(wat-text-literal "T")) (else (local.get $a))))
      #@(local.set $p (if (result (ref null eq)) (ref.is_null (local.get $rest))
        (then (call $active-package)) (else (call $require-package (local.get $b)))))
      #@(loop $next
        (local.set $value (call $generated-name (local.get $prefix) (global.get $gentemp-counter)))
        (global.set $gentemp-counter (call $op (i32.const 0) (global.get $gentemp-counter) (call $int (i32.const 1))))
        (br_if $next (i32.eqz (ref.is_null (call $accessible (local.get $value) (local.get $p))))))
      #@(local.set $value (call $intern (local.get $value) (local.get $p)))
      #@(call $clear-values)
      #@(return (local.get $value)))
    (copy-symbol
      (wat-arity 1 2)
      #@(return (call $copy-symbol (local.get $a) (local.get $b))))
    (set
      (wat-arity 2)
      #@(return (call $set-symbol-value (local.get $a) (local.get $b))))
    (get
      (wat-arity 2 3)
      #@(local.set $value (call $property-cell (call $symbol-plist (local.get $a)) (local.get $b)))
      #@(return (if (result (ref null eq)) (ref.is_null (local.get $value))
        (then (call $car (call $cdr (local.get $rest)))) (else (call $car (local.get $value))))))
    (remprop
      (wat-arity 2)
      #@(return (call $bool (call $remprop (local.get $a) (local.get $b))))))
  (wat-arity 1)
  (wat-symbol-case #@(local.get $id)
    (symbol-value #@(return (call $symbol-value (local.get $a))))
    (boundp #@(return (call $bool (call $boundp (local.get $a)))))
    (makunbound #@(return (call $makunbound (local.get $a))))
    (symbol-plist #@(return (call $symbol-plist (local.get $a))))
    (symbol-function
      #@(call $require-symbol (local.get $a))
      #@(return (call $fdefinition-accessor (local.get $a))))
    (fdefinition #@(return (call $fdefinition-accessor (local.get $a))))
    (functionp #@(return (call $bool (i32.eq (call $tag (local.get $a)) (i32.const 8)))))
    (special-operator-p
      #@(call $require-symbol (local.get $a))
      #@(return (call $bool (i32.and (call $native-function-flags (call $id (local.get $a))) (i32.const 4)))))
    (fmakunbound
      #@(if (call $symbolp (local.get $a))
        (then (drop (call $set-macro (local.get $a) (ref.null eq)))))
      #@(drop (call $store-function (local.get $a) (ref.null eq)))
      #@(return (local.get $a)))
    (fboundp
      #@(if (i32.ne (local.tee $id (call $id (local.get $a))) (i32.const -1))
        (then (return_call $symbol-fboundp (local.get $id))))
      ;; FUNCTION-BINDING validates the complete SETF name before reading.
      #@(return (call $bool (i32.eqz (ref.is_null (call $function-binding (local.get $a))))))))
  (wat-fail :undefined-function)
  #@(ref.null eq))

;; Accessor setter function objects use -(id+1), ordinary builtins use id+1.
(define-runtime-function $symbol-setter (($id i32) ($args :nullable-object)) (:nullable-object)
  (:locals ($value :nullable-object) ($a :nullable-object) ($b :nullable-object) ($code i32))
  #@(local.set $value (call $car (local.get $args)))
  #@(local.set $a (call $car (call $cdr (local.get $args))))
  #@(local.set $b (call $car (call $cdr (call $cdr (local.get $args)))))
  (wat-symbol-case #@(local.get $id)
    (gethash (wat-arity 3 4)
      #@(return (call $puthash-native (local.get $a) (local.get $b) (local.get $value))))
    (compiler-macro-function (wat-arity 2 3)
      #@(return (call $compiler-macro-access (local.get $a) (local.get $b) (local.get $value) (i32.const 1))))
    (readtable-case (wat-arity 2)
      #@(return (call $readtable-case-access (local.get $a) (local.get $value) (i32.const 1))))
    (svref (wat-arity 3)
      #@(return (call $vector-set (local.get $a) (local.get $b) (local.get $value))))
    ((aref bit sbit) (wat-arity 2 2147483647)
      #@(if (i32.ne (local.get $id) (i32.const ,(runtime-symbol-id 'aref)))
        (then (call $array-bit-check (local.get $a) (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'sbit))))))
      #@(return (call $array-raw-element (local.get $a)
        (call $array-subscript-index (local.get $a) (call $cdr (call $cdr (local.get $args))) (i32.const 0))
        (local.get $value) (i32.const 1))))
    (row-major-aref (wat-arity 3)
      #@(return (call $array-element (local.get $a) (local.get $b) (local.get $value) (i32.const 1))))
    (fill-pointer (wat-arity 2)
      #@(return (call $array-fill-pointer (local.get $a) (local.get $value) (i32.const 1))))
    (elt (wat-arity 3)
      #@(return (call $elt-element (local.get $a) (local.get $b) (local.get $value) (i32.const 1))))
    (char (wat-arity 3)
      #@(return (call $character-element (local.get $a) (local.get $b) (local.get $value) (i32.const 1))))
    (schar (wat-arity 3)
      #@(return (call $string-element (local.get $a) (local.get $b) (local.get $value) (i32.const 1))))
    (macro-function
      (wat-arity 2 3)
      #@(call $require-symbol (local.get $a))
      (wat-fail-when #@(i32.and (i32.eqz (ref.is_null (local.get $value)))
        (i32.ne (call $tag (local.get $value)) (i32.const 8))) :expected-designator)
      (wat-fail-when #@(i32.eqz (ref.is_null (local.get $b))) :malformed-form)
      #@(drop (call $store-function (local.get $a) (ref.null eq)))
      #@(return (call $set-macro (local.get $a) (local.get $value))))
    (get
      (wat-arity 3 4)
      #@(return (call $put-property (local.get $a) (local.get $b) (local.get $value)))))
  (wat-arity 2)
  #@(local.set $code (call $list-accessor-code (local.get $id)))
  #@(if (local.get $code)
    (then (return (call $list-accessor (local.get $a) (local.get $code) (i32.const 1) (local.get $value)))))
  (wat-symbol-case #@(local.get $id)
    (symbol-value #@(return (call $set-symbol-value (local.get $a) (local.get $value))))
    (symbol-plist #@(return (call $set-symbol-plist (local.get $a) (local.get $value))))
    (symbol-function
      #@(call $require-symbol (local.get $a))
      #@(return (call $set-fdefinition (local.get $a) (local.get $value))))
    (fdefinition #@(return (call $set-fdefinition (local.get $a) (local.get $value)))))
  (wat-fail :undefined-function)
  #@(ref.null eq))

(define-runtime-function $initialize-symbol-functions () ()
  (:locals ($id i32) ($flags i32))
  #@(global.set $gentemp-counter (call $int (i32.const 0)))
  #@(call $proclaim-special (call $symbol (i32.const ,(runtime-symbol-id '*gensym-counter*))))
  #@(drop (call $set-symbol-value (call $symbol (i32.const ,(runtime-symbol-id '*gensym-counter*))) (call $int (i32.const 0))))
  ;; Packed function, setter, special-operator, and macro flags share one table.
  #@(block $done (loop $next
    (br_if $done (i32.eq (local.get $id) (i32.const ,(length *runtime-symbols*))))
    (local.set $flags (call $native-function-flags (local.get $id)))
    (if (i32.and (local.get $flags) (i32.const 1))
      (then (drop (call $store-function (call $symbol (local.get $id))
        (call $canonical-builtin-function (local.get $id) (i32.const 0))))))
    (if (i32.and (local.get $flags) (i32.const 2))
      (then (drop (call $store-function
        (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'setf)))
          (call $cons (call $symbol (local.get $id)) (ref.null eq)))
        (call $canonical-builtin-function (local.get $id) (i32.const 1))))))
    (local.set $id (i32.add (local.get $id) (i32.const 1))) (br $next)))
  ;; Sealed packet kernels retain FUNCTION's lookup before the intrinsic call.
  ;; Install the runtime symbol identities before any bootstrap kernel runs;
  ;; the later CLOS private symbols have distinct identities and bindings.
  (runtime-wat-forms
    (loop for name in '(miricl-runtime:packet-length miricl-runtime:packet-ref)
      collect `(drop (call $store-function (call $symbol (i32.const ,(runtime-symbol-id name)))
        (call $node (i32.const 8) (i32.const ,(+ +clos-primitive-base+ (clos-primitive-op name)))
          (ref.null eq) (ref.null eq) (ref.null eq)))))))

(define-runtime-section symbol-functions-runtime-wat ()
  (let ((flags (make-array (ceiling (length *runtime-symbols*) 16) :initial-element 0)))
    (loop for name in *runtime-symbols* for id from 0 do
      (let ((bits (logior
                   (if (and (miricl-compiler::standard-function-name-p name)
                            (not (eq (miricl-compiler::standard-function-property name :kind)
                                     :local-function))) 1 0)
                   (if (miricl-compiler::standard-function-name-p `(setf ,name)) 2 0))))
        (setf (aref flags (floor id 16))
          (logior (aref flags (floor id 16)) (ash bits (* 2 (mod id 16)))))))
    (runtime-word-table '$standard-function-flags flags))
  (let ((flags (make-array (ceiling (length *runtime-symbols*) 8) :initial-element 0)))
    (loop for names in (list *runtime-functions*
                            (append '(symbol-value symbol-plist symbol-function fdefinition get macro-function compiler-macro-function gethash svref aref bit sbit row-major-aref elt char schar fill-pointer readtable-case) *list-accessors*) *runtime-special-operators* *runtime-macros*)
          for bit in '(1 2 4 8) do
      (dolist (name names)
        (let ((id (runtime-symbol-id name)))
          (setf (aref flags (floor id 8))
            (logior (aref flags (floor id 8)) (ash bit (* 4 (mod id 8))))))))
    (runtime-word-table '$native-function-flags flags))
  #@(global $value-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  ($global-binding) ($register-global-binding)
  #@(global $function-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  #@(global $setf-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  #@(global $standard-function-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  #@(global $standard-setf-bindings (ref $symbol-index) ,(empty-symbol-index-wat))
  #@(global $canonical-builtin-functions (ref $objects)
    (array.new_default $objects (i32.const ,(* 2 (length *runtime-symbols*)))))
  #@(global $nil-plist (mut (ref null eq)) (ref.null eq))
  #@(global $gentemp-counter (mut (ref null eq)) (ref.null eq))
  #@(global $setf-functions (mut (ref null eq)) (ref.null eq))
  #@(global $specials (ref $symbol-index) ,(empty-symbol-index-wat))
  ($specialp)
  ($proclaim-special)
  #@(global $dynamic-variables (mut (ref null eq)) (ref.null eq))
  #@(global $binding-cache-environment (mut (ref null eq)) (ref.null eq))
  #@(global $binding-cache-prefix (mut (ref null eq)) (ref.null eq))
  #@(global $binding-cache-valid (mut i32) (i32.const 0))
  #@(global $binding-cache-misses (mut i32) (i32.const 0))
  #@(global $binding-cache-occupied (mut i32) (i32.const 0))
  #@(global $binding-cache-ids (ref $digits) (array.new $digits (i32.const -1) (i32.const 32)))
  #@(global $binding-cache-cells (ref $objects) (array.new_default $objects (i32.const 32)))
  #@(global $unbound-symbol (mut i32) (i32.const 0))
  #@(func (export "unbound-symbol") (result i32) (global.get $unbound-symbol))
  ($require-symbol) ($check-variable) ($constant-symbol-p) ($install-keyword) ($clear-binding-cache) ($resolve-dynamic-binding)
  ($dynamic-binding) ($value-binding) ($unshadowed-cell) ($boundp) ($symbol-value)
  ($float-trapped) ($set-symbol-value) ($define-constant) ($makunbound) ($symbol-plist) ($set-symbol-plist) ($property-set-location) ($get-properties-native) ($property-value) ($getf-native) ($property-link-cell) ($property-list-edit) ($property-list-edit-values)
  ($property-cell) ($put-property-box) ($remove-property-box) ($put-property) ($remprop) ($copy-list)
  ($wrapper-source-function) ($function-marker) ($function-name-or-env) ($function-attribute)
  ($function-documentation) ($copy-closure-sites) ($closure-spine) ($source-closure-parts)
  ($function-lambda-expression-native)
  ($function-name-symbol) ($package-locked-p) ($check-package-write) ($check-definition)
  ($native-function-flags) ($fdefinition-accessor)
  ($setf-name-binding) ($function-binding) ($fdefinition) ($canonical-builtin-function)
  ($kernel-function-reference) ($kernel-setter-function-reference) ($maybe-name-function) ($store-function) ($set-fdefinition)
  ($standard-function-flags) ($register-standard-function) ($standard-function-code) ($standard-function-reference)
  ($symbol-fboundp)
  ($copy-symbol-cl) ($copy-symbol) ($generated-name-cl) ($generated-name) ($symbol-apply) ($symbol-setter)
  ($initialize-symbol-functions))
