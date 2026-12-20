;;;; Optional loopback streams. All host calls are nonblocking. A wait keeps
;;;; the guest vector and generation, never a pointer into scratch memory.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(define-runtime-function $loopback-active () (i32)
  #@(if (ref.is_null (table.get $loopback-services (i32.const 0)))
    (then (return (i32.const 0))))
  #@(call_indirect $loopback-services (type $loopback-service)
    (i32.const 0) (i32.const 0) (i32.const 0) (i32.const 0) (i32.const 0)))

;; Called on a safe scheduler turn. Readiness is a hint, including for threads
;; racing to claim a single connection. Never enter Lisp from a host callback.
(define-runtime-function $loopback-ready (($handle i32) ($events i32)) ()
  (:export-raw "loopback-ready")
  (:locals ($scan :nullable-object) ($thread (ref $green-thread)))
  #@(if (i32.eqz (local.get $handle)) (then (return)))
  #@(local.set $scan (global.get $threads))
  (wat-list-loop ($scan)
    #@(local.set $thread (ref.cast (ref $green-thread) (call $car (local.get $scan))))
    #@(if (i32.and (i32.eq (struct.get $green-thread $state (local.get $thread)) (i32.const 1))
            (i32.eq (struct.get $green-thread $waiting-loopback (local.get $thread)) (local.get $handle)))
      (then (if (i32.and (struct.get $green-thread $waiting-events (local.get $thread)) (local.get $events))
        (then (struct.set $green-thread $state (local.get $thread) (i32.const 0))))))))

;; 1 listen, 2 bound port, 3 accept, 4 read, 5 write, 6 probe, 7 close.
;; 8 is a blocking drain using the writable bit of the nonblocking probe.
;; Only LISTEN takes a port instead of a handle. Zero requests an
;; OS-assigned port on hosts that explicitly authorize it.
(define-runtime-function $loopback
    (($op i32) ($handle i32) ($buffer :nullable-object) ($start i32) ($count i32) ($timeout :nullable-object))
    (:nullable-object)
  (:locals ($capacity i32) ($ptr i32) ($i i32) ($rc i32) ($copy i32) ($events i32)
           ($thread (ref $green-thread)) ($deadline f64) ($delay f64))
  #@(if (ref.is_null (table.get $loopback-services (i32.const 0)))
    (then (return (ref.i31 (i32.const -2)))))
  #@(if (i32.or (i32.and (i32.eqz (local.get $handle)) (i32.ne (local.get $op) (i32.const 1)))
      (i32.gt_u (i32.sub (local.get $op) (i32.const 1)) (i32.const 7)))
    (then (return (ref.i31 (i32.const -3)))))
  #@(local.set $copy (i32.le_u (i32.sub (local.get $op) (i32.const 4)) (i32.const 1)))
  #@(if (local.get $copy)
    (then
      (local.set $capacity (call $array-numeric-capacity (i32.const 6) (local.get $buffer)))
      (if (i32.or (i32.lt_s (local.get $capacity) (i32.const 0))
            (i32.or (i32.gt_u (local.get $start) (local.get $capacity))
              (i32.or (i32.gt_u (i32.sub (local.get $count) (i32.const 1)) (i32.const 16383))
                (i32.gt_u (local.get $count) (i32.sub (local.get $capacity) (local.get $start))))))
        (then (return (ref.i31 (i32.const -3)))))))
  #@(local.set $events (select (i32.const 5) (i32.const 2)
    (i32.le_u (i32.sub (local.get $op) (i32.const 3)) (i32.const 1))))
  #@(if (i32.eq (local.get $op) (i32.const 8)) (then (local.set $count (i32.const 2))))
  #@(local.set $delay (f64.const -1))
  #@(if (i32.eqz (ref.is_null (local.get $timeout)))
    (then (local.set $deadline (f64.add (call $host-service (i32.const 1) (f64.const 0))
      (f64.mul (call $coerce-float (ref.as_non_null (local.get $timeout)) (i32.const 4)) (f64.const 1000))))))
  #@(loop $retry
    ;; DEV can detach the table entry while this thread is parked.
    (if (ref.is_null (table.get $loopback-services (i32.const 0)))
      (then (return (ref.i31 (i32.const -2)))))
    (if (local.get $copy)
      (then (local.set $ptr (call $javascript-buffer (local.get $count)))
        (if (i32.eq (local.get $op) (i32.const 5))
          (then (local.set $i (i32.const 0))
            (loop $out
              (i32.store8 (i32.add (local.get $ptr) (local.get $i))
                (call $packed-octet (ref.cast (ref $packed-vector) (local.get $buffer))
                  (i32.add (local.get $start) (local.get $i))))
              (br_if $out (i32.lt_u (local.tee $i (i32.add (local.get $i) (i32.const 1))) (local.get $count))))))))
    (local.set $rc (call_indirect $loopback-services (type $loopback-service)
      (select (i32.const 6) (local.get $op) (i32.eq (local.get $op) (i32.const 8)))
      (local.get $handle) (local.get $ptr) (local.get $count) (i32.const 0)))
    (if (i32.eq (local.get $op) (i32.const 7))
      (then (call $loopback-ready (local.get $handle) (i32.const 7))))
    (if (i32.and (local.get $copy) (i32.gt_s (local.get $rc) (i32.const 0)))
      (then (if (i32.gt_u (local.get $rc) (local.get $count)) (then (return (ref.i31 (i32.const -5)))))
        (if (i32.eq (local.get $op) (i32.const 4))
          (then
            (loop $in
              (call $array-slot-set (call $packed-blocks (local.get $buffer))
                (i32.add (local.get $start) (local.get $i)) (i32.const 3)
                (i64.load8_u (i32.add (local.get $ptr) (local.get $i))))
              (br_if $in (i32.lt_u (local.tee $i (i32.add (local.get $i) (i32.const 1))) (local.get $rc))))))))
    (if (i32.or (local.get $rc) (i32.or (i32.eq (local.get $op) (i32.const 1))
          (i32.le_u (i32.sub (local.get $op) (i32.const 6)) (i32.const 1))))
      (then (return (ref.i31 (local.get $rc)))))
    (if (i32.eqz (ref.is_null (local.get $timeout)))
      (then
        (local.set $delay (f64.sub (local.get $deadline) (call $host-service (i32.const 1) (f64.const 0))))
        (if (f64.le (local.get $delay) (f64.const 0)) (then (return (ref.i31 (i32.const 0)))))))
    (if (i32.or (i32.eqz (global.get $thread-active)) (global.get $javascript-depth))
      (then (return (ref.i31 (i32.const -2)))))
    (local.set $thread (call $thread-current))
    (struct.set $green-thread $waiting-loopback (local.get $thread) (local.get $handle))
    (struct.set $green-thread $waiting-events (local.get $thread) (local.get $events))
    (call $thread-park (local.get $delay))
    (br $retry))
  #@(unreachable))

(define-runtime-section loopback-runtime-wat ()
  #@(type $loopback-service (func (param i32 i32 i32 i32) (result i32)))
  #@(table $loopback-services (export "loopback-services") 1 1 funcref)
  ($loopback-active) ($loopback-ready) ($loopback))
