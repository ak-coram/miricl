;;;; Reduction traversal over bounds and callable definitions checked by the
;;;; native public entry. The worker never calls the public REDUCE function.
(in-package #:miricl-runtime)
(export '(reduce-sequence-value))

(defun reduce-sequence-value (function sequence key state)
  "Reduce a validated region. STATE is #(first stop initial flags).
Bit 0 selects right-to-left traversal, bit 1 distinguishes a supplied initial
value, including NIL, and bit 2 selects a list. A list arrives at the first
unconsumed cell, or as a private vector of cursors for reverse traversal.
Read the live CAR of each cursor only when its turn arrives."
  (declare (type function function) (type simple-vector state)
           (optimize (safety 0) (debug 0))
           (inline svref checked-path-car checked-path-cdr
                   simple-vector-p = 1+ 1- - logand zerop not)
           (notinline traversal-indexed-value))
  (values
   (block result
     (let* ((first (svref state 0)) (stop (svref state 1))
            (accumulated (svref state 2)) (flags (svref state 3))
            (reverse (not (zerop (logand flags 1))))
            (ready (not (zerop (logand flags 2))))
            (indexed (zerop (logand flags 4))) (simple (if indexed (simple-vector-p sequence)))
            (remaining (- stop first))
            (index first) (cursor sequence))
       (declare (type (integer 0 #x7fffffff) first stop remaining index)
                (type (integer 0 7) flags))
       (if (= remaining 0)
           (return-from result (if ready accumulated (funcall function))))
       (if reverse (setq index (the (integer 0 #x7fffffff) (1- stop))))
       (tagbody next
          (let* ((element (if indexed (traversal-indexed-value sequence index simple)
                              (checked-path-car
                               (if reverse (svref (the simple-vector sequence) index) cursor))))
                 (value (if key (funcall key element) element)))
            (if ready
                (setq accumulated (if reverse (funcall function value accumulated)
                                      (funcall function accumulated value)))
                (setq accumulated value ready t)))
          ;; Callbacks can change either visited cells or vector fill pointers.
          ;; Read physical array slots within the initially validated region,
          ;; and validate each list cursor before its next use.
          (if indexed nil (if reverse nil (setq cursor (checked-path-cdr cursor))))
          (setq remaining (the (integer 0 #x7fffffff) (1- remaining)))
          (if (= remaining 0) (return-from result accumulated))
          (setq index (the (integer 0 #x7fffffff) (if reverse (1- index) (1+ index))))
          (go next))))))
