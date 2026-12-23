;;;; Bounded Lisp backtraces, independent of native Wasm debugging metadata.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Keep the diagnostic window at 64 frames. The private ring grows up
;; to 512 activations before displacing a caller.
;; Consecutive owner, map and index cells keep slot addresses independent
;; of growth, even across a callback, suspension or exceptional return.
(defun backtrace-slot-wat (&optional (depth '(i32.sub (global.get $backtrace-depth) (i32.const 1))))
  `(i32.mul (i32.and ,depth (i32.const 511)) (i32.const 3)))

;; A non-null map denotes a native site published on an unwrapped owner.
;; Replacement discards the map. A stale i31 index retains no roots.
(define-runtime-function $replace-backtrace-frame (($slot i32) ($replacement :nullable-object)) ()
  #@(array.set $objects (global.get $backtrace-frames) (local.get $slot) (local.get $replacement))
  #@(array.set $objects (global.get $backtrace-frames)
    (i32.add (local.get $slot) (i32.const 1)) (ref.null eq)))

;; Only diagnostics, a displaced caller, and the general marker decoder
;; need a wrapper. A displaced frame can cross the host boundary, so it
;; must never become shared storage for a later activation in this slot.
(define-runtime-function $materialize-backtrace-frame (($slot i32)) (:nullable-object)
  (:locals ($map :nullable-object) ($frame :nullable-object))
  #@(local.set $frame (array.get $objects (global.get $backtrace-frames) (local.get $slot)))
  #@(if (ref.is_null (local.tee $map (array.get $objects (global.get $backtrace-frames)
    (i32.add (local.get $slot) (i32.const 1))))) (then (return (local.get $frame))))
  #@(local.set $frame ,(wat-new-object #@(i32.const 9)
    :n #@(i31.get_u (ref.cast (ref i31) (array.get $objects (global.get $backtrace-frames)
      (i32.add (local.get $slot) (i32.const 2)))))
    :a #@(local.get $frame) :b #@(local.get $map) :c #@(global.get $location-marker)))
  #@(call $replace-backtrace-frame (local.get $slot) (local.get $frame))
  #@(local.get $frame))

(define-runtime-function $grow-backtrace-frames () ()
  (:locals ($size i32) ($grown (ref $objects)))
  ;; Push visits slots in order, even for paired applications. One
  ;; doubling therefore fits the entire next triple, up to 1536 cells.
  #@(local.set $size (array.len (global.get $backtrace-frames)))
  #@(local.set $grown (array.new_default $objects (i32.add (local.get $size) (local.get $size))))
  #@(array.copy $objects $objects (local.get $grown) (i32.const 0)
    (global.get $backtrace-frames) (i32.const 0) (local.get $size))
  ;; The running thread's last saved context may still hold the old
  ;; array until the next switch. Release the copied references now.
  #@(array.fill $objects (global.get $backtrace-frames) (i32.const 0) (ref.null eq) (local.get $size))
  #@(global.set $backtrace-frames (local.get $grown)))

(define-runtime-function $push-backtrace-frame (($slot i32) ($owner :nullable-object)) (:nullable-object)
  #@(if (i32.ge_u (local.get $slot) (array.len (global.get $backtrace-frames)))
    (then (call $grow-backtrace-frames)))
  ;; Keep the previous owner on the stack. Only a displaced marked
  ;; frame needs a wrapper and a map clear before installing the owner.
  #@(if (result (ref null eq)) (ref.is_null (array.get $objects (global.get $backtrace-frames)
    (i32.add (local.get $slot) (i32.const 1))))
    (then (array.get $objects (global.get $backtrace-frames) (local.get $slot)))
    (else (call $materialize-backtrace-frame (local.get $slot))))
  #@(array.set $objects (global.get $backtrace-frames) (local.get $slot) (local.get $owner)))

;; Only resolve names on error. Active slots may hold function objects, but
;; snapshots retain names alone, never a closure's arguments or environment.
(define-runtime-function $backtrace-name (($function :nullable-object)) (:nullable-object)
  (:locals ($id i32) ($body :nullable-object))
  #@(if (call $symbolp (local.get $function)) (then (return (local.get $function))))
  #@(if (i32.eq (call $tag (local.get $function)) (i32.const 8))
    (then
      (if (ref.test (ref $native-function) (local.get $function))
        (then (return (if (result (ref null eq)) (ref.is_null (call $function-name-or-env (local.get $function)))
          (then (call $symbol (i32.const ,(runtime-symbol-id 'lambda))))
          (else (call $function-name-or-env (local.get $function)))))))
      (local.set $id (call $value-n (local.get $function)))
      (if (i32.eq (local.get $id) (i32.const 2147483641))
        (then (return (call $function-name-or-env (local.get $function)))))
      (if (i32.lt_u (i32.sub (local.get $id) (i32.const 1)) (i32.const ,(length *runtime-symbols*)))
        (then (return (call $symbol (i32.sub (local.get $id) (i32.const 1))))))
      (if (i32.eq (local.get $id) (i32.const 2147483645))
        (then
          (local.set $body ,(wat-generic-property '$function :name))
          (if (i32.eqz (ref.is_null (local.get $body))) (then (return (local.get $body))))))
      ;; Direct entries use B for accessor or predicate metadata. Only source
      ;; closures carry the list of forms inspected for a named BLOCK here.
      (if (i32.and (i32.eqz (local.get $id))
                   (i32.eqz (ref.test (ref $direct-function) (local.get $function))))
        (then
          (local.set $body (struct.get $obj $b (ref.cast (ref $obj) (local.get $function))))
          (block $done (loop $declarations
            (br_if $done (i32.ne (call $operator (call $car (local.get $body)))
              (i32.const ,(runtime-symbol-id 'declare))))
            (local.set $body (call $cdr (local.get $body))) (br $declarations)))
          (if (i32.eq (call $operator (call $car (local.get $body))) (i32.const ,(runtime-symbol-id 'block)))
            (then (return (call $car (call $cdr (call $car (local.get $body)))))))))))
  #@(call $symbol (i32.const ,(runtime-symbol-id 'lambda))))

(define-runtime-function $capture-backtrace () ()
  (:export "capture-backtrace")
  (:locals ($i i32) ($count i32) ($frame :nullable-object))
  #@(global.set $backtrace-saved-depth (global.get $backtrace-depth))
  #@(global.set $backtrace-locations (ref.null eq))
  #@(local.set $count (select (global.get $backtrace-depth) (i32.const 64)
    (i32.lt_u (global.get $backtrace-depth) (i32.const 64))))
  #@(if (i32.eqz (array.len (global.get $backtrace-saved)))
    (then
      (global.set $backtrace-saved (array.new_default $objects (i32.const 64)))
      (global.set $backtrace-sites (array.new_default $objects (i32.const 64))))
    (else
      (array.fill $objects (global.get $backtrace-saved) (i32.const 0) (ref.null eq) (i32.const 64))
      (array.fill $objects (global.get $backtrace-sites) (i32.const 0) (ref.null eq) (i32.const 64))))
  #@(block $done (loop $next (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
    (local.set $frame (call $materialize-backtrace-frame
      ,(backtrace-slot-wat '(i32.sub (i32.sub (global.get $backtrace-depth) (i32.const 1)) (local.get $i)))))
    (array.set $objects (global.get $backtrace-sites) (local.get $i) (call $frame-location (local.get $frame)))
    (array.set $objects (global.get $backtrace-saved) (local.get $i)
      (call $backtrace-name (call $frame-owner (local.get $frame))))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next))))

(define-runtime-function $print-backtrace-name (($name :nullable-object)) ()
  (:locals ($home :nullable-object) ($entry :nullable-object))
  ;; Function names may be (SETF symbol). Print only this bounded shape;
  ;; diagnostic printing must never call a user-defined object printer.
  #@(if (i32.eq (call $tag (local.get $name)) (i32.const 7))
    (then
      (if (i32.eq (call $operator (local.get $name)) (i32.const ,(runtime-symbol-id 'setf)))
        (then ,(emit-text "(SETF ")
          (call $print-backtrace-name (call $car (call $cdr (local.get $name))))
          (call $emit-char (i32.const 41)) (return)))
      ,(emit-text "#<ANONYMOUS-FUNCTION>") (return)))
  #@(if (i32.eqz (call $symbolp (local.get $name)))
    (then ,(emit-text "#<ANONYMOUS-FUNCTION>") (return)))
  #@(block
    ;; Always qualify names, including those accessible in *PACKAGE*. Keep
    ;; ordinary symbol printing unchanged and avoid user-defined printers.
    (local.set $home (call $symbol-home (local.get $name)))
    (if (ref.is_null (local.get $home)) (then ,(emit-text "#:"))
      (else
        (if (ref.eq (local.get $home) (global.get $keyword-package))
          (then (call $emit-char (i32.const 58)))
          (else
            (if (ref.is_null (struct.get $obj $a (ref.cast (ref $obj) (local.get $home))))
              (then ,(emit-text "#<DELETED-PACKAGE>"))
              (else (call $print-name (call $car (struct.get $obj $a (ref.cast (ref $obj) (local.get $home)))))))
            (call $emit-char (i32.const 58))
            (local.set $entry (call $present (call $symbol-name (local.get $name)) (local.get $home)))
            (if (ref.is_null (local.get $entry)) (then (call $emit-char (i32.const 58)))
              (else (if (i32.ne (call $value-n (local.get $entry)) (i32.const 2))
                (then (call $emit-char (i32.const 58))))))))))
    (call $print-name (call $symbol-name (local.get $name)))))

(define-runtime-function $print-backtrace () ()
  (:locals ($i i32) ($locations :nullable-object) ($text :nullable-object))
  #@(if (i32.eqz (global.get $backtrace-saved-depth)) (then (return)))
  #@(local.set $locations (global.get $backtrace-locations))
  #@(block ,(emit-text (format nil "Backtrace (most recent call first):~%")))
  #@(block $done (loop $next
    (br_if $done (i32.ge_u (local.get $i) (global.get $backtrace-saved-depth)))
    (br_if $done (i32.ge_u (local.get $i) (i32.const 64)))
    ,(emit-text "  ")
    ;; All 64 possible indices occupy two columns, regardless of print settings.
    (if (i32.lt_u (local.get $i) (i32.const 10)) (then (call $emit-char (i32.const 32))))
    (call $print-small-integer (i64.extend_i32_u (local.get $i)) (i32.const 10))
    ,(emit-text ": ")
    (call $print-backtrace-name (array.get $objects (global.get $backtrace-saved) (local.get $i)))
    (if (ref.test (ref $cons) (local.get $locations))
      (then
        (local.set $text (call $car (local.get $locations)))
        (if (call $stringp-native (local.get $text)) (then (call $print-text (local.get $text))))
        (local.set $locations (call $cdr (local.get $locations)))))
    (call $emit-char (i32.const 10))
    (local.set $i (i32.add (local.get $i) (i32.const 1))) (br $next)))
  #@(if (i32.gt_u (global.get $backtrace-saved-depth) (i32.const 64))
    (then ,(emit-text (format nil "      ... older calls omitted~%")))))

(define-runtime-function $format-backtrace () (i32)
  (:export "format-backtrace")
  #@(global.set $cursor (i32.const 0))
  #@(call $print-backtrace)
  #@(global.get $cursor))

(define-runtime-section backtrace-runtime-wat ()
  #@(global $backtrace-depth (mut i32) (i32.const 0))
  #@(global $backtrace-saved-depth (mut i32) (i32.const 0))
  #@(global $backtrace-locations (mut (ref null eq)) (ref.null eq))
  #@(global $backtrace-frames (mut (ref $objects)) (array.new_default $objects (i32.const 192)))
  #@(global $backtrace-saved (mut (ref $objects)) (array.new_default $objects (i32.const 64)))
  #@(global $backtrace-sites (mut (ref $objects)) (array.new_default $objects (i32.const 64)))
  ($replace-backtrace-frame) ($materialize-backtrace-frame)
  ($grow-backtrace-frames) ($push-backtrace-frame)
  ($backtrace-name) ($capture-backtrace) ($print-backtrace-name) ($print-backtrace) ($format-backtrace))
