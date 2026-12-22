;;;; Lexical variables and closures share mutable binding cells.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $specialp (($name :nullable-object)) (i32)
  (:locals ($id i32))
  #@(if (i32.eq (local.tee $id (call $id (local.get $name))) (i32.const ,(runtime-symbol-id '*package*)))
    (then (return (i32.const 1))))
  #@(i32.eqz (ref.is_null (call $symbol-index-get (global.get $specials) (local.get $id)))))

(define-runtime-function $proclaim-special (($name :nullable-object)) ()
  #@(call $symbol-index-set (global.get $specials) (call $id (local.get $name)) (call $symbol (i32.const 1))))

(define-runtime-function $environment-binding
    (($kind i32) ($id i32) ($a :nullable-object) ($b :nullable-object) ($c :nullable-object) ($name :nullable-object)) (:object)
  #@(struct.new $environment-binding (call $allocate-object-tag (local.get $kind)) (local.get $id)
    (f64.const 0) (ref.null $digits) (local.get $a) (local.get $b) (local.get $c) (local.get $name)))

(define-runtime-function $find
    (($env :nullable-object) ($id i32))
    (:nullable-object)
  (:locals ($binding :nullable-object))
  ;; These are private, proper environment spines, so their links need no
  ;; public CAR/CDR argument checks on every lexical lookup.
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $env)))
    (local.set $binding (struct.get $cons $car (ref.cast (ref $cons) (local.get $env))))
    ;; Other names need no namespace test; all private bindings are heap records.
    (if (i32.eq (struct.get $obj $n (ref.cast (ref $obj) (local.get $binding))) (local.get $id))
      (then (if (i32.lt_u
              (i32.and (struct.get $obj $tag (ref.cast (ref $obj) (local.get $binding))) (i32.const 63))
              (i32.const 30))
        (then (return (local.get $binding))))))
    (local.set $env (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $env)))) (br $next)))
  #@(ref.null eq))

;; A two-element simple vector participates in the normal Lisp graph codecs.
;; Its immediate header identifies the record and encodes bound (0), unbound
;; (1), symbol macro (2), or constant (3). No symbol lookup is needed during
;; bootstrap. The second slot holds the value, including NIL.
(defconstant +cell-header+ #x43454c0)

(define-runtime-function $make-cell (($state i32) ($value :nullable-object)) (:object)
  #@(array.new_fixed $vector 3
    (ref.i31 (i32.add (i32.const ,+cell-header+) (local.get $state))) (local.get $value) (ref.null eq)))

(define-runtime-function $cell-header-state (($header :nullable-object)) (i32)
  (:locals ($number i64) ($miss i32))
  #@(if (ref.test (ref i31) (local.get $header))
    (then (return (i32.sub (i31.get_u (ref.cast (ref i31) (local.get $header))) (i32.const ,+cell-header+)))))
  ;; File compilation externalizes integers by value; a restored header can
  ;; have the boxed integer representation. Check all 64 bits before narrowing.
  #@(call $decode-scalar-integer (local.get $header))
  #@(local.set $miss) #@(local.set $number)
  #@(local.set $number (i64.sub (local.get $number) (i64.const ,+cell-header+)))
  #@(if (result i32) (i32.or (local.get $miss) (i64.gt_u (local.get $number) (i64.const 3)))
    (then (i32.const -1)) (else (i32.wrap_i64 (local.get $number)))))

(define-runtime-function $cell-state (($cell :nullable-object)) (i32)
  #@(return_call $cell-header-state (array.get $vector (call $vector-data (local.get $cell)) (i32.const 0))))

;; The raw native ABI can supply any reference. Establish the vector shape,
;; including its identity-hash trailer, before loading either Lisp slot.
;; A valid record has a state in [0,3]; all other results are invalid.
(define-runtime-function $cell-record-state (($cell (ref null any))) (i32)
  (:locals ($data (ref $vector)))
  #@(block $wrong-type (result (ref null any))
    (local.set $data (br_on_cast_fail $wrong-type (ref null any) (ref $vector) (local.get $cell)))
    (if (i32.ne (call $vector-shape-length (local.get $data)) (i32.const 2))
      (then (return (i32.const -1))))
    (if (i32.eqz (call $lisp-value-p (array.get $vector (local.get $data) (i32.const 1))))
      (then (return (i32.const -1))))
    (return_call $cell-header-state (array.get $vector (local.get $data) (i32.const 0))))
  #@(drop)
  #@(i32.const -1))

;; Only a bound, writable location can be imported as a live lexical variable.
(define-runtime-function $cell-p (($cell (ref null any))) (i32)
  #@(i32.eqz (call $cell-record-state (local.get $cell))))

;; Keep the full cell-state validator for restored headers and assigned
;; hash words. Bound cells have a single writable state. Test live slots
;; in one observation, including the previous value before a store.
(define-runtime-function $require-cell (($cell (ref null any))) ((ref $vector))
  (:locals ($data (ref $vector)) ($value :nullable-object))
  #@(block $ordinary (result (ref null any))
    (local.set $data (br_on_cast_fail $ordinary (ref null any) (ref $vector) (local.get $cell)))
    (drop (br_if $ordinary (local.get $cell) (i32.ne (array.len (local.get $data)) (i32.const 3))))
    (if (i32.and (ref.is_null (array.get $vector (local.get $data) (i32.const 2)))
          (ref.eq (array.get $vector (local.get $data) (i32.const 0)) (ref.i31 (i32.const ,+cell-header+))))
      (then
        (local.set $value (array.get $vector (local.get $data) (i32.const 1)))
        (if (i32.eqz (ref.test (ref null i31) (local.get $value)))
          (then (drop (call $checked-vector-value (local.get $value)))))
        (return (local.get $data))))
    (ref.null any))
  #@(drop)
  (wat-fail-when #@(i32.eqz (call $cell-p (local.get $cell))) :malformed-form)
  #@(ref.cast (ref $vector) (local.get $cell)))

;; Admit the value before replacing the old cell contents. Narrowing here
;; avoids a call to the general validator on NIL or immediate integers.
(define-runtime-function $write-bound-cell (($cell (ref $vector)) ($value (ref null any))) (:nullable-object)
  (:locals ($checked :nullable-object))
  #@(local.set $checked (block $admitted (result (ref null eq))
    (br_on_cast $admitted (ref null any) (ref null i31) (local.get $value))
    (call $checked-vector-value)))
  #@(array.set $vector (local.get $cell) (i32.const 1) (local.get $checked))
  #@(local.get $checked))

(define-runtime-function $cell-value (($cell :nullable-object)) (:nullable-object)
  #@(array.get $vector (call $vector-data (local.get $cell)) (i32.const 1)))

(define-runtime-function $set-cell-value (($cell :nullable-object) ($value :nullable-object)) ()
  #@(array.set $vector (call $vector-data (local.get $cell)) (i32.const 1) (local.get $value)))

(define-runtime-function $set-cell-state (($cell :nullable-object) ($state i32)) ()
  #@(array.set $vector (call $vector-data (local.get $cell)) (i32.const 0)
    (ref.i31 (i32.add (i32.const ,+cell-header+) (local.get $state)))))

(defun store-cell-data-wat (data state value)
  (runtime-wat-sequence
    #@(array.set $vector (local.get ,data) (i32.const 0)
      (ref.i31 ,(if (integerp state) `(i32.const ,(+ +cell-header+ state))
                    `(i32.add (i32.const ,+cell-header+) ,state))))
    #@(array.set $vector (local.get ,data) (i32.const 1) ,value)))

(define-runtime-function $store-cell (($cell :nullable-object) ($state i32) ($value :nullable-object)) ()
  (:locals ($data (ref $vector)))
  #@(local.set $data (call $vector-data (local.get $cell)))
  (store-cell-data-wat '$data '(local.get $state) '(local.get $value)))

(define-runtime-function $bind
    (($env :nullable-object) ($name :nullable-object) ($value :nullable-object))
    (:object)
  #@(call $check-variable (local.get $name))
  #@(call $cons (call $environment-binding (i32.const 9) (call $id (local.get $name))
    (call $make-cell (i32.const 0) (local.get $value))
    (call $symbol (i32.const 1))
    (call $bool (call $specialp (local.get $name))) (local.get $name)) (local.get $env)))

(define-runtime-function $binding-value
    (($binding :nullable-object))
    (:nullable-object)
  #@(call $cell-value (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))

(define-runtime-function $lookup
    (($env :nullable-object) ($name :nullable-object) ($id i32))
    (:nullable-object)
  (:locals ($binding :nullable-object) ($value :nullable-object) ($state i32) ($cell (ref $vector)))
  #@(local.set $binding (call $find (local.get $env) (local.get $id)))
  #@(if (i32.eqz (ref.is_null (local.get $binding)))
      (then (if (ref.is_null (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding))))
                ;; Decode each lexical cell once. Symbol macro expansion
                ;; returns directly, so no callback separates the two reads.
                (then (local.set $cell (call $vector-data (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))
                      ,(wat-fail-when #@(i32.ne (call $vector-length (local.get $cell)) (i32.const 2)) :malformed-form)
                      (local.set $state (call $cell-header-state (array.get $vector (local.get $cell) (i32.const 0))))
                      (if (i32.eq (local.get $state) (i32.const 2))
                        (then (return_call $diagnostic-symbol-read (local.get $name) (local.get $env))))
                      ,(wat-fail-when #@(local.get $state) :unbound-variable)
                      (return (array.get $vector (local.get $cell) (i32.const 1)))))
            (local.set $value (call $symbol-value (local.get $name)))
            (call $check-type (local.get $value) (struct.get $obj $b (ref.cast (ref $obj) (local.get $binding))))
            (return (local.get $value))))
  #@(if (i32.eqz (ref.is_null (global.get $symbol-macros)))
    ;; FIND already proved no lexical binding, without running a callback or
    ;; checkpoint. Probe only global symbol macros; expansion still sees ENV.
    (then (if (i32.eqz (ref.is_null (call $symbol-macro-binding (local.get $name) (ref.null eq))))
      (then (return_call $diagnostic-symbol-read (local.get $name) (local.get $env))))))
  #@(call $symbol-value (local.get $name)))

(define-runtime-function $assign
    (($env :nullable-object) ($name :nullable-object) ($value :nullable-object))
    ()
  (:locals ($binding :nullable-object))
  #@(call $check-variable (local.get $name))
  #@(local.set $binding (call $find (local.get $env) (call $id (local.get $name))))
  #@(if (i32.eqz (ref.is_null (local.get $binding)))
      (then (call $check-type (local.get $value) (struct.get $obj $b (ref.cast (ref $obj) (local.get $binding))))
            (if (ref.is_null (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding))))
                (then
                      (call $store-cell (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))) (i32.const 0) (local.get $value)) (return)))))
  #@(drop (call $set-symbol-value (local.get $name) (local.get $value))))

(define-runtime-function $declare-special
    (($names :nullable-object) ($env :nullable-object) ($stop :nullable-object))
    (:nullable-object)
  (:locals ($scan :nullable-object) ($binding :nullable-object) ($name :nullable-object) ($cell :nullable-object))
  #@(block $done (loop $next (br_if $done (ref.is_null (local.get $names)))
    (local.set $name (call $car (local.get $names)))
    (call $check-variable (local.get $name))
    (local.set $scan (local.get $env)) (local.set $cell (ref.null eq))
    (block $found (loop $search (br_if $found (ref.eq (local.get $scan) (local.get $stop)))
      (local.set $binding (call $car (local.get $scan)))
      (if (i32.and (i32.lt_u (call $tag (local.get $binding)) (i32.const 30))
                  (i32.eq (call $value-n (local.get $binding)) (call $id (local.get $name))))
          (then (local.set $cell (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding))))
                (if (i32.and (ref.is_null (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding))))
                            (i32.eqz (ref.is_null (local.get $cell))))
                    (then (global.set $dynamic-variables (call $cons (local.get $binding) (global.get $dynamic-variables)))))
                (br $found)))
      (local.set $scan (call $cdr (local.get $scan))) (br $search)))
    (local.set $env (call $cons (call $environment-binding (i32.const 9) (call $id (local.get $name))
      (local.get $cell) (call $symbol (i32.const 1)) (call $symbol (i32.const 1)) (local.get $name)) (local.get $env)))
    (local.set $names (call $cdr (local.get $names))) (br $next)))
  #@(local.get $env))

;; Do not enter interpreted extension code for standard-only declarations:
;; compiler helpers themselves carry standard declarations during bootstrap.
(define-runtime-function $custom-body-declarations-p (($body :nullable-object)) (i32)
  (:locals ($form :nullable-object) ($specs :nullable-object) ($spec :nullable-object) ($name :nullable-object))
  ;; Startup evaluates package definitions before private library symbols exist.
  ;; No optional processor can be installed in that phase.
  #@(if (i32.eqz (array.len (global.get $clos-library-symbols)))
    (then (return (i32.const 0))))
  #@(if (ref.is_null (call $property-value
        (call $symbol-plist ,(clos-library-reference '%declaration-name))
        ,(clos-library-reference '%declaration-processor) (ref.null eq)))
    (then (return (i32.const 0))))
  #@(call $check-apply-list (local.get $body))
  #@(block $done (loop $next
    (local.set $form (call $car (local.get $body)))
    (br_if $done (i32.ne (call $operator (local.get $form)) (i32.const ,(runtime-symbol-id 'declare))))
    (call $check-apply-list (local.get $form))
    (local.set $specs (call $cdr (local.get $form)))
    (block $specs-done (loop $specifier
      (br_if $specs-done (ref.is_null (local.get $specs)))
      (local.set $spec (call $car (local.get $specs)))
      (call $check-apply-list (local.get $spec))
      (local.set $name (call $car (local.get $spec)))
      (if (call $symbolp (local.get $name))
        (then (if (i32.eqz (ref.is_null (call $property-value (call $symbol-plist (local.get $name))
                    ,(clos-library-reference '%declaration-handler) (ref.null eq))))
          (then (return (i32.const 1))))))
      (local.set $specs (call $cdr (local.get $specs))) (br $specifier)))
    (local.set $body (call $cdr (local.get $body))) (br $next)))
  #@(i32.const 0))

(define-runtime-function $bind-declaration
    (($env :nullable-object) ($name :nullable-object) ($value :nullable-object)) (:object)
  #@(call $cons (call $environment-binding (i32.const 33) (call $id (local.get $name))
    (local.get $value) (ref.null eq) (ref.null eq) (local.get $name)) (local.get $env)))

(define-runtime-function $find-declaration
    (($env :nullable-object) ($name :nullable-object)) (:nullable-object)
  (:locals ($binding :nullable-object))
  ;; As in FIND, this is a private environment or a checked snapshot input.
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $env)))
    (local.set $binding (struct.get $cons $car (ref.cast (ref $cons) (local.get $env))))
    (if (i32.eq (call $tag (local.get $binding)) (i32.const 33))
      (then (if (ref.eq (struct.get $environment-binding $name (ref.cast (ref $environment-binding) (local.get $binding)))
                    (local.get $name))
              (then (return (local.get $binding))))))
    (local.set $env (struct.get $cons $cdr (ref.cast (ref $cons) (local.get $env)))) (br $next)))
  #@(ref.null eq))

(define-runtime-function $declare
    (($specs :nullable-object) ($env :nullable-object) ($stop :nullable-object))
    (:nullable-object)
  (:locals ($spec :nullable-object)
           ($type :nullable-object)
           ($names :nullable-object)
           ($binding :nullable-object)
           ($id i32))
  #@(block $done (loop $next
    (br_if $done (ref.is_null (local.get $specs)))
    (local.set $spec (call $car (local.get $specs)))
    (local.set $id (call $id (call $car (local.get $spec))))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'optimize)))
      (then
        ;; Use a declaration binding so the policy survives closure capture
        ;; without exposing a mutable value cell to user code or the debugger.
        (local.set $names (call $cdr (local.get $spec)))
        (call $check-apply-list (local.get $names))
        (local.set $binding (call $optimization-quality-level-cl (local.get $names) (ref.null eq)
          ,(clos-library-reference 'safety) ,(clos-library-reference '%optimization-quality-error)))
        (if (i32.eqz (ref.is_null (local.get $binding)))
          (then (local.set $env (call $bind-declaration (local.get $env)
            ,(clos-library-reference '%optimize-safety-level) (local.get $binding)))))
        (local.set $specs (call $cdr (local.get $specs))) (br $next)))
    ,(wat-symbol-branch '(local.get $id) '(ftype inline notinline ignore ignorable dynamic-extent)
      (runtime-wat-sequence #@(local.set $specs (call $cdr (local.get $specs))) #@(br $next)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'special)))
        (then (local.set $env (call $declare-special (call $cdr (local.get $spec)) (local.get $env) (local.get $stop)))
              (local.set $specs (call $cdr (local.get $specs))) (br $next)))
    (if (i32.eq (local.get $id) (i32.const ,(runtime-symbol-id 'type)))
        (then (local.set $type (call $car (call $cdr (local.get $spec))))
              (local.set $names (call $cdr (call $cdr (local.get $spec)))))
        (else
              (if (ref.is_null (call $apply ,(clos-library-reference '%declaration-type-p)
                    (call $cons (call $car (local.get $spec)) (ref.null eq))))
                (then (local.set $specs (call $cdr (local.get $specs))) (br $next)))
              (local.set $type (call $car (local.get $spec)))
              (local.set $names (call $cdr (local.get $spec)))))
    (block $names-done (loop $name
      (br_if $names-done (ref.is_null (local.get $names)))
      (local.set $binding (call $find (local.get $env) (call $id (call $car (local.get $names)))))
      (if (ref.is_null (local.get $binding))
        (then (local.set $binding (call $symbol-macro-binding (call $car (local.get $names)) (local.get $env)))
          (if (ref.is_null (local.get $binding))
            (then
              ;; A free type declaration does not read or bind the variable.
              ;; Retain its assertion for references and assignments in scope.
              (local.set $env (call $cons (call $environment-binding (i32.const 9)
                (call $id (call $car (local.get $names))) (ref.null eq)
                (local.get $type) (call $symbol (i32.const 1)) (call $car (local.get $names))) (local.get $env)))
              (local.set $names (call $cdr (local.get $names))) (br $name)))))
      (if (i32.eqz (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))
        (then (if (i32.eq (call $cell-state (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))) (i32.const 2))
          (then
            (local.set $env (call $cons (call $make-symbol-macro-binding (call $car (local.get $names))
              (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'the)))
                (call $cons (local.get $type) (call $cons (call $binding-value (local.get $binding)) (ref.null eq)))))
              (local.get $env)))
            (local.set $names (call $cdr (local.get $names))) (br $name)))))
      ;; An unbound special has no value to constrain. Free SPECIAL
      ;; declarations deliberately carry no lexical value cell.
      (if (i32.eqz (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))
        (then (if (i32.eqz (call $cell-state (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))))
          (then (call $check-type (call $binding-value (local.get $binding)) (local.get $type))))))
      (local.set $env (call $cons
        (call $environment-binding (i32.const 9) (call $value-n (local.get $binding))
          (struct.get $obj $a (ref.cast (ref $obj) (local.get $binding)))
          (call $cons (call $symbol (i32.const ,(runtime-symbol-id 'and)))
            (call $cons (local.get $type) (call $cons (struct.get $obj $b (ref.cast (ref $obj) (local.get $binding))) (ref.null eq))))
          (struct.get $obj $c (ref.cast (ref $obj) (local.get $binding))) (call $car (local.get $names))) (local.get $env)))
      (local.set $names (call $cdr (local.get $names))) (br $name)))
    (local.set $specs (call $cdr (local.get $specs))) (br $next)))
  #@(local.get $env))

(define-runtime-section environment-runtime-wat ()
  #@(global $functions (mut (ref null eq)) (ref.null eq))
  #@(global $variables (mut (ref null eq)) (ref.null eq))
  ($find)
  ($environment-binding)
  ($make-cell) ($cell-header-state) ($cell-state) ($cell-record-state) ($cell-p) ($require-cell) ($write-bound-cell) ($cell-value) ($set-cell-value) ($set-cell-state) ($store-cell)
  ($bind)
  ($binding-value)
  ($lookup)
  ($assign)
  ($declare-special)
  ($bind-declaration) ($find-declaration)
  ($custom-body-declarations-p)
  ($declare))
