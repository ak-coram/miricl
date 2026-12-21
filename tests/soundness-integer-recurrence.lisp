(in-package :miricl-compiler)

;; ASH can fold its shift count. A read inside the loop cannot supply
;; the value after the loop when the body never runs.
(let ((worker (compile-native
               '(lambda (n input shift state)
                  (declare (optimize (safety 0) (debug 1))
                           (type (integer 3 3) shift)
                           (type (unsigned-byte 8) state input))
                  (let ((saved (ash input shift)))
                    (dotimes (i n) (setq state (logxor state shift)))
                    (values state saved (logxor saved shift)))))))
  (assert (equal (multiple-value-list (funcall worker 0 7 3 16)) '(16 56 59)))
  (assert (equal (multiple-value-list (funcall worker 1 4 3 32)) '(35 32 35))))

;; An index passed to SVREF as a Lisp object must also remain available
;; for arithmetic and character access after either branch.
(let ((worker (compile-native
               '(lambda (data index take input)
                  (declare (optimize (safety 0) (debug 1))
                           (type simple-vector data) (type (integer 0 3) index)
                           (type (unsigned-byte 8) input))
                  (let ((saved (svref data index)))
                    (values saved (if take (logxor input index) input)
                            (logxor 63 index) (char "abcd" index)))))))
  (assert (equal (multiple-value-list (funcall worker #(:a :b :c :d) 3 nil 41)) '(:d 41 60 #\d)))
  (assert (equal (multiple-value-list (funcall worker #(:a :b :c :d) 1 t 16)) '(:b 17 62 #\b))))

;; Private recurrence state must retain exact values after HIR reconstruction.
(let* ((source '(lambda ()
                  (declare (optimize (space 3) (speed 1) (safety 1) (debug 1)))
                  (let ((clock 0) (total 7) (product 1))
                    (tagbody again
                      (when (< clock 5)
                        (setq total (+ total (* clock 1000000000)))
                        (setq product (logand (* product 31) 17592186044415))
                        (setq clock (1+ clock))
                        (go again)))
                    (values total product clock))))
       (wire (emit-hir-code (lower-source-to-hir source))))
  (dolist (worker (list (compile-native source) (compile-native-hir wire)))
    (assert (equal (multiple-value-list (funcall worker)) '(10000000007 28629151 5)))))

;; The forwarded bound is invariant. The sibling writer still changes
;; the starting total of an already escaped loop.
(let* ((source '(lambda (limit seed)
                  (values (lambda () (lambda ()
                            (do ((i 0 (1+ i)) (total seed (+ total i)))
                                ((>= i limit) (values i total)))))
                          (lambda (new) (setq seed new)))))
       (factory (compile-native-hir (emit-hir-code (lower-source-to-hir source)))))
  (dolist (limit '(10 5/2))
    (multiple-value-bind (make-reader write-seed) (funcall factory limit 0)
      (let ((read-sum (funcall make-reader)))
        (assert (equal (multiple-value-list (funcall read-sum))
                       (if (integerp limit) '(10 45) '(3 3))))
        (funcall write-seed :bad)
        (assert (handler-case (progn (funcall read-sum) nil) (type-error () t)))
        (funcall write-seed 7)
        (assert (equal (multiple-value-list (funcall read-sum))
                       (if (integerp limit) '(10 52) '(3 10))))))))

;; A stored group cannot stand in for the primary value of a binding.
(dolist (op '(:cell-new :cell-write))
  (let* ((unit (lower-source-to-hir '(lambda ()
                 (let ((x (values 17 23))) (setq x (values 19 29)) (lambda () x)))))
         (body (hir-block-instructions (hir-function-entry (first (hir-unit-functions unit)))))
         (use (find op body :key (lambda (i) (hir-instruction-opcode i))))
         (group (find :values body :key (lambda (i) (hir-instruction-opcode i))))
         (wire (emit-hir-code unit)))
    (setf (car (last (hir-instruction-inputs use))) (hir-instruction-output group))
    (assert (handler-case (progn (compile-native-hir (emit-hir-code-checked unit)) nil)
              (hir-code-input-error (c) (search "single value" (hir-code-error-reason c)))))
    (assert (= 19 (funcall (funcall (compile-native-hir wire)))))))

;; A failed integer guard sees the last complete pair and the exact
;; candidate, even when later terms would bring the sum back into range.
(let ((worker (compile-native
               '(lambda (start seed end)
                  (let ((i start) (total seed))
                    (block done
                      (tagbody again
                        (unless (< i end) (go finish))
                        (unless (integerp total) (return-from done (values :other i total)))
                        (let ((next (+ total i)))
                          (if (typep next '(signed-byte 64))
                              (psetq i (1+ i) total next)
                              (return-from done (values :overflow i total next))))
                        (go again)
                       finish)
                      (values i total)))))))
  (assert (equal (multiple-value-list (funcall worker 1 (- most-positive-fixnum 5) 6))
                 (list :overflow 3 (- most-positive-fixnum 2) (1+ most-positive-fixnum))))
  (assert (equal (multiple-value-list (funcall worker -3 (+ most-negative-fixnum 4) 4))
                 (list :overflow -2 (1+ most-negative-fixnum) (1- most-negative-fixnum))))
  (assert (equal (multiple-value-list (funcall worker 0 3/2 4)) '(:other 0 3/2)))
  (assert (equal (multiple-value-list (funcall worker 0 0 65537)) '(65537 2147516416))))

;; The bound and stride also enter the product. A third integer test
;; controls only the exit and must keep its place after both guards.
(let ((worker (compile-native
               '(lambda (limit step witness)
                  (let ((i 0) (total 0))
                    (block done
                      (tagbody again
                        (unless (integerp limit) (return-from done :limit))
                        (unless (< i limit) (go finish))
                        (unless (integerp step) (return-from done :step))
                        (unless (integerp witness) (return-from done :witness))
                        (psetq i (+ i step) total (+ total (* limit step)))
                        (go again)
                       finish)
                      (values i total)))))))
  (assert (equal (multiple-value-list (funcall worker 10 3 1)) '(12 120)))
  (assert (equal (multiple-value-list (funcall worker 0 :bad :bad)) '(0 0)))
  (assert (eq (funcall worker 5/2 :bad :bad) :limit))
  (assert (eq (funcall worker 5 1/2 :bad) :step))
  (assert (eq (funcall worker 5 1 :bad) :witness))
  (assert (equal (multiple-value-list (funcall worker 4 2 (ash 1 80))) '(4 16))))

;; The product can promote before the addition. Retry that iteration
;; exactly once and keep the original argument check on a nonnumeric step.
(let ((worker (compile-native
               '(lambda (seed factor limit)
                  (do ((i 0 (1+ i)) (x seed (+ (* x factor) i)))
                      ((>= i limit) (values i x)))))))
  (assert (equal (multiple-value-list (funcall worker (ash 1 61) 2 2)) '(2 9223372036854775809)))
  (assert (equal (multiple-value-list (funcall worker most-negative-fixnum -1 1)) '(1 9223372036854775808)))
  (assert (equal (multiple-value-list (funcall worker 3 :bad 0)) '(0 3)))
  (assert (handler-case (progn (funcall worker 3 :bad 1) nil) (type-error () t)))
  (assert (equal (multiple-value-list (funcall worker most-negative-fixnum 0 3)) '(3 2))))

;; B enters arithmetic one step later. The independent pair must swap
;; exactly once per step, including the step whose product promotes.
(let ((worker (compile-native
               '(lambda (n a b x y)
                  (do ((i 0 (1+ i)) (a a b) (b b (+ (* a 2) i)) (x x y) (y y x))
                      ((>= i n) (values a b x y))))))
      (left (list :item)) (right (list :item)))
  (assert (eq (funcall worker 1 2 :bad left right) :bad))
  (assert (handler-case (progn (funcall worker 2 2 :bad left right) nil)
            (type-error () t)))
  (destructuring-bind (a b x y)
      (multiple-value-list (funcall worker 3 (ash 1 61) (1+ (ash 1 62)) left right))
    (assert (and (= a (+ 3 (ash 1 63))) (= b (+ 2 (ash 1 63)))
                 (eq x right) (eq y left)))))

;; Check the optimized graph before wire emission can elide the BLOCK.
;; Its landing cannot assume a definition from inside the body dominates
;; it. Only one nested arm changes SAVED before the parallel steps.
(let ((unit (compile-to-hir
             '(lambda (flags)
                (let ((item nil) (saved :seed))
                  (do ((tail flags (cdr tail)) (i 0 (1+ i))
                       (seen nil (cons (list item saved) seen)))
                      ((null tail) (values i (nreverse seen)))
                    (block pick (setq item (if (car tail) i :skip)))
                    (when (car tail)
                      (when (cdr tail) (setq saved item)))))))))
  (infer-hir-types unit)
  (let ((wire (emit-hir-code unit)))
    (dolist (worker (list (load-hir-code wire) (compile-native-hir wire)))
      (assert (equal (multiple-value-list (funcall worker nil)) '(0 nil)))
      (assert (equal (multiple-value-list (funcall worker '(nil t nil t)))
                     '(4 ((:skip :seed) (1 1) (:skip 1) (3 1))))))))

;; A cycle with two entries has no single dominating header. Entering at
;; STEP bypasses RESET's integer assignment, including on the very first use.
(let ((worker (compile-native
                '(lambda (skip initial limit)
                   (let ((value initial) (i 0))
                     (tagbody
                        (when skip (go step))
                      reset
                        (setq value i)
                      step
                        (incf value)
                        (incf i)
                        (when (< i limit) (go reset)))
                     (values value i))))))
  (assert (equal (multiple-value-list (funcall worker nil :unused 3)) '(3 3)))
  (assert (equal (multiple-value-list (funcall worker t most-positive-fixnum 1))
                 (list (1+ most-positive-fixnum) 1)))
  (assert (handler-case (progn (funcall worker t :bad 2) nil) (type-error () t)))
  (assert (equal (multiple-value-list (funcall worker t 40 2)) '(2 2))))

;; A store's mask bounds the next accumulator value. The preceding product
;; still needs exact promotion when it exceeds the target's signed range.
(let ((worker (compile-native
                '(lambda ()
                   (declare (optimize (speed 3) (space 1) (safety 1) (debug 1)))
                   (let ((clock 0) (product 4611686018427387904) (exact 0))
                     (tagbody again
                       (when (< clock 2)
                         (setq exact (* product 3))
                         (setq product (logand exact 9223372036854775807))
                         (setq clock (1+ clock))
                         (go again)))
                     (values exact product clock))))))
  (assert (equal (multiple-value-list (funcall worker))
                 '(13835058055282163712 4611686018427387904 2))))

;; The saved LENGTH bounds the whole loop. Each AREF reads live storage
;; even if a callback changes the array's dimension and fill pointer.
(let* ((worker (compile-native
                '(lambda (left right visit)
                   (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                   (let ((pairs nil))
                     (dotimes (index (length left) (values (nreverse pairs) :done))
                       (funcall visit index)
                       (push (cons (aref left index) (aref right index)) pairs))))))
       (left (make-array 4 :adjustable t :fill-pointer 3
                         :initial-contents '(:a :b :c :d)))
       (right (copy-seq "abcd"))
       (visited nil))
  (assert
   (equal (multiple-value-list
           (funcall worker left right
                    (lambda (index)
                      (push index visited)
                      (when (= index 1)
                        (adjust-array left 5 :fill-pointer 1 :initial-element :new)
                        (setf (aref left index) :changed)))))
          '(((:a . #\a) (:changed . #\b) (:c . #\c)) :done)))
  (assert (and (equal visited '(2 1 0)) (= (fill-pointer left) 1))))

;; A callback can replace the active special between read-only groups.
;; Only the remaining indices use the new array. A zero-trip loop must
;; avoid the read even when the binding is unbound.
(let* ((worker (compile-native
                '(lambda (row n visit)
                   (declare (special *soundness-rows*))
                   (dotimes (i n :done)
                     (when (aref *soundness-rows* row i) (funcall visit i))))))
       (*soundness-rows* (make-array '(1 257) :initial-element nil))
       (next (make-array '(1 257) :initial-element nil))
       (seen nil))
  (declare (special *soundness-rows*))
  (setf (aref *soundness-rows* 0 41) t (aref *soundness-rows* 0 83) t
        (aref next 0 17) t (aref next 0 231) t)
  (assert (eq :done (funcall worker 0 257 (lambda (i)
                                          (push i seen)
                                          (setf (symbol-value '*soundness-rows*) next)))))
  (assert (equal seen '(231 41)))
  (progv '(*soundness-rows*) nil
    (assert (eq :done (funcall worker 0 0 #'identity)))
    (assert (handler-case (progn (funcall worker 0 257 #'identity) nil)
              (unbound-variable (c) (eq (cell-error-name c) '*soundness-rows*)))))
  (assert (= 17 (catch 'hit (funcall worker 0 257 (lambda (i) (throw 'hit i)))))))

;; The same typed reader sees a packed slot change across a block boundary
;; and reads a displaced view through its full dimension.
(let* ((kind '(signed-byte 3))
       (reader (compile-native
                '(lambda (data positions visit)
                   (declare (type (vector (signed-byte 3)) data))
                   (loop for index in positions sum (funcall visit (aref data index))))))
       (flat (make-array 35 :element-type kind :initial-element -4))
       (view (make-array 35 :element-type kind :fill-pointer 34
                         :displaced-to (make-array 36 :element-type kind :initial-element -4)
                         :displaced-index-offset 1)))
  (dolist (data (list flat view))
    (let ((calls 0))
      (assert (= (funcall reader data '(0 31 32 33 34)
                          (lambda (value)
                            (when (= (incf calls) 2) (setf (aref data 32) 3))
                            (when (= calls 3) (assert (= value 3)))
                            value))
                 -13))
      (assert (= calls 5)))))

;; DO evaluates its parallel updates from left to right with the old
;; bindings. AREF still sees the old index after computing its successor.
(let ((worker (compile-native
               '(lambda (data)
                  (declare (optimize (safety 1) (space 2) (speed 1)))
                  (let ((limit (length data)))
                    (do ((i 0 (1+ i)) (items nil (cons (aref data i) items)))
                        ((>= i limit) (nreverse items))))))))
  (assert (equal (funcall worker (vector :first :second :last)) '(:first :second :last))))

;; A strided subtraction crosses several work grants. DO subtracts the old
;; index, DO* its successor. At the midpoint a large seed needs promotion
;; even though the symmetric run finishes back in range.
(dolist (op '(do do*))
  (let* ((start -4095) (step 3)
         (worker (compile-native
                  `(lambda (limit seed)
                     (,op ((i ,start (+ i ,step)) (total seed (- total i)))
                          ((> i limit) (values i total)))))))
    (assert (equal (multiple-value-list (funcall worker (1- start) :empty)) (list start :empty)))
    (dolist (limit (list (+ start 1/2) 0 (- start)))
      (let* ((trips (1+ (floor (- limit start) step)))
             (exit (+ start (* trips step)))
             (first (if (eq op 'do) start (+ start step)))
             (last (if (eq op 'do) (- exit step) exit))
             (sum (/ (* trips (+ first last)) 2)))
        (dolist (seed (list 7 1073741823 most-positive-fixnum))
          (assert (equal (multiple-value-list (funcall worker limit seed))
                         (list exit (- seed sum)))))))))

;; Overlapping assignments must reach the next iteration even across
;; scheduling grants and in inactive slots of a displaced vector.
(let ((worker (compile-native
               '(lambda (a step seed)
                  (do ((i 1 (+ i step)) (n (array-total-size a)))
                      ((>= i n) (values i seed))
                    (let ((x (aref a (1- i))))
                      (setf (aref a i) x)
                      (incf seed (aref a i))))))))
  (dolist (kind '(bit (unsigned-byte 8)))
    (let* ((n 4097) (old (make-array (+ n 6) :element-type kind :initial-element 0))
           (view (make-array n :element-type kind :displaced-to old :displaced-index-offset 3
                             :fill-pointer (floor n 2))))
      (setf (aref view 0) 1)
      (assert (equal (multiple-value-list (funcall worker view 1 11)) (list n (+ n 10))))
      (assert (loop for i below (length old) always
                (= (aref old i) (if (<= 3 i (+ n 2)) 1 0)))))))

;; A body can stop at its second test before updating its private
;; index. The earlier saved value and the final stores remain visible.
(let ((worker (compile-native
               '(lambda (a seed)
                  (let ((i 1) (n (array-total-size a)))
                    (block work
                      (tagbody again
                        (unless (< i n) (return-from work nil))
                        (let ((x (aref a i)) (y (aref a (1- i))))
                          (setf (aref a (1- i)) x)
                          (incf seed x)
                          (let ((next (+ i 2)))
                            (unless (< next n) (return-from work nil))
                            (setf (aref a i) y)
                            (setq i next)))
                        (go again)))
                    (values seed i))))))
  (let ((a (make-array 7 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4 5 6 7))))
    (assert (equal (multiple-value-list (funcall worker a most-positive-fixnum))
                   (list (+ most-positive-fixnum 12) 5)))
    (assert (equalp a #(2 1 4 3 6 6 7)))
    (assert (equal (multiple-value-list (funcall worker a 0)) '(10 5)))
    (assert (equalp a #(1 2 3 4 6 6 7))))
  (assert (equal (multiple-value-list (funcall worker #* :empty)) '(:empty 1))))

;; A checked sum stops before its first rejected slot. Packed AREF can
;; read two wider integers that cancel without satisfying the first guard.
(dolist (reader '(svref aref))
  (let ((worker (compile-native
                 `(lambda (items n sum)
                    (do ((i 0 (1+ i))) ((>= i n) (values sum i nil))
                      (let ((x (,reader items i)))
                        (unless (integerp x) (return (values sum i x)))
                        (when (> x 1073741823) (return (values sum i x)))
                        (incf sum x)))))))
    (assert (equal (multiple-value-list (funcall worker #(2 3 1/2 4) 4 10)) '(15 2 1/2)))
    (when (eq reader 'aref)
      (let* ((kind '(signed-byte 32))
             (data (make-array 5 :element-type kind :initial-contents '(0 2 1073741824 -1073741824 3)))
             (view (make-array 4 :element-type kind :displaced-to data :displaced-index-offset 1 :fill-pointer 0)))
        (assert (equal (multiple-value-list (funcall worker view 4 10)) '(12 1 1073741824)))))))

;; Test the original element before translating a selected term. A wide
;; term must see the accumulated prefix, and a miss leaves the seed alone.
(let ((worker (compile-native
               '(lambda (v pivot a)
                  (do ((i 0 (+ i 3))) ((>= i (length v)) (values a i :done))
                    (let ((x (aref v i))) (when (> x pivot) (setq a (- (1- x) a))))))))
      (v (make-array 4105 :fill-pointer 4103 :element-type '(signed-byte 8) :initial-element -2))
      (wide (ash 1 80)))
  (setf (aref v 0) 3 (aref v 3072) 1 (aref v 4095) 7 (aref v 4104) 9)
  (assert (equal (multiple-value-list (funcall worker v 0 11)) '(-3 4104 :done)))
  (assert (equal (multiple-value-list (funcall worker #(-1 nil nil 0) 0 :seed)) '(:seed 6 :done)))
  (assert (handler-case (progn (funcall worker #(2 nil nil :bad) 0 11) nil) (type-error () t)))
  (assert (equal (multiple-value-list (funcall worker (vector 2 nil nil wide) 0 11))
                 (list (+ wide 9) 6 :done))))

;; The other arm can observe the prefix and extend the active vector.
(let ((worker (compile-native
               '(lambda (v a visit)
                  (do ((i 0 (1+ i))) ((>= i (length v)) (values a i))
                    (let ((x (aref v i))) (if (oddp x) (funcall visit i a) (incf a x)))))))
      (v (make-array 4 :fill-pointer 2 :initial-contents '(2 3 4 6)))
      (seen nil))
  (flet ((extend (i a) (push (list i a) seen) (setf (fill-pointer v) 4 (aref v 3) 8)))
    (assert (equal (multiple-value-list (funcall worker v 10 #'extend)) '(24 4))))
  (assert (equal seen '((1 12)))))

;; A descending column uses a physical stride different from the loop
;; step. A mixed element after an immediate prefix must use the
;; accumulator at that point, including its sign for reversed subtraction.
(let ((worker (compile-native
               '(lambda (a column step total)
                  (do ((i (1- (array-dimension a 0)) (+ i step)))
                      ((< i 0) (values total i))
                    (setq total (- (1+ (aref a i column)) total)))))))
  (dolist (kind '((signed-byte 8) t))
    (let ((a (make-array '(7 2) :element-type kind :initial-element 0)))
      (dolist (middle (if (eq kind t) (list 1/2 (ash 1 80) 1) '(1)))
        (let ((items (list 4 8 -11 1 middle 7 2)))
          (loop for i downfrom 6 for x in items do (setf (aref a i 1) x))
          (dolist (step '(-1 -2 -3))
            (let ((total 13) (i 6))
              (do ((tail items (nthcdr (- step) tail))) ((null tail))
                (setq total (- (1+ (car tail)) total) i (+ i step)))
              (assert (equal (multiple-value-list (funcall worker a 1 step 13))
                             (list total i))))))))))

;; A live runtime stride can be immediate or require ordinary arithmetic.
;; DO subtracts the old counter and DO* its successor.
(dolist (op '(do do*))
  (let ((worker (compile-native
                 `(lambda (limit step seed)
                    (,op ((i 0 (+ i step)) (total seed (- total i)))
                         ((>= i limit) (values i total)))))))
    (dolist (step (list 1/2 3 (ash 1 70)))
      (let* ((n 2049) (trips (ceiling n step)) (exit (* trips step))
             (sum (/ (* exit (if (eq op 'do) (1- trips) (1+ trips))) 2)))
        (assert (equal (multiple-value-list (funcall worker n step 13)) (list exit (- 13 sum))))))))

;; With no array or declared bound, each entry must check its own limit.
;; A fractional limit needs the real comparison. Parallel steps still see
;; the old index when control returns to a small integer limit.
(let ((worker (compile-native
               '(lambda (limits visit)
                  (let ((exits nil))
                    (do ((tail limits (cdr tail)))
                        ((null tail) (values (nreverse exits) :done))
                      (let ((limit (car tail)))
                        (do ((i 0 (1+ i)) (previous nil i))
                            ((>= i limit) (push (list i previous) exits))
                          (funcall visit i))))))))
      (seen nil))
  (assert (equal (multiple-value-list
                  (funcall worker '(2 5/2 0 -1 1) (lambda (i) (push i seen))))
                 '(((2 1) (3 2) (0 nil) (0 nil) (1 0)) :done)))
  (assert (equal (nreverse seen) '(0 1 0 1 2 0))))

;; Descending induction uses the initial value on each entry. A fractional
;; start needs ordinary arithmetic. An early exit observes the full value.
(let ((worker (compile-native
               '(lambda (start)
                  (do ((i start (+ -1 i)) (old nil i))
                      ((>= 0 i) (values i old))
                    (when (> i 2) (return (values :stop i))))))))
  (assert (equal (multiple-value-list (funcall worker 2)) '(0 1)))
  (assert (equal (multiple-value-list (funcall worker 3/2)) '(-1/2 1/2)))
  (assert (equal (multiple-value-list (funcall worker 1073741824)) '(:stop 1073741824)))
  (assert (equal (multiple-value-list (funcall worker -3)) '(-3 nil))))

;; The inner counter restarts for each entry, including an empty middle
;; sequence. A mutation during a visit affects only subsequent length reads.
(let ((worker (compile-native
               '(lambda (inputs visit)
                  (declare (optimize (safety 1) (space 2) (speed 1)))
                  (dotimes (j (length inputs))
                    (let ((s (svref inputs j)))
                      (dotimes (i (length s)) (funcall visit s i)))))))
      (a (make-array 4 :fill-pointer 3)) (b (vector :b)) (seen nil))
  (funcall worker (vector a (vector) b a)
           (lambda (s i)
             (push (list s i) seen)
             (when (eq s a) (setf (fill-pointer a) 1))))
  (assert (equal (reverse seen) (list (list a 0) (list a 1) (list a 2) (list b 0) (list a 0)))))

;; Exercise both loop exits and the continuation at the default optimization
;; levels. The inputs run for several grants when batching is available.
;; The checksum and last body value are computed independently of LOOP.
(dolist (case '((2 :below 24581 3 8193 24578)
                (2 :to 24581 3 8194 24581)
                (0 :upto 8192 1 8193 8192)
                (24581 :downto 2 3 8194 2)
                (24581 :above 2 3 8193 5)
                (2 :below 2 1 0 -1)
                (2 :downto 3 1 0 -1)))
  (destructuring-bind (start end-clause limit stride trips last-index) case
    (let* ((source
             `(lambda ()
                (declare (optimize (speed 1) (space 2) (safety 1) (debug 1)))
                (let ((total 0) (last -1))
                  (declare (type (unsigned-byte 16) total)
                           (type (integer -1 24582) last))
                  (loop :for index :from ,start ,end-clause ,limit :by ,stride
                        :do (setq total (logand (+ total index) 65535) last index)
                        :finally (return (values total last))))))
           (checksum (logand (truncate (* trips (+ start last-index)) 2) 65535)))
      (assert (equal (multiple-value-list (funcall (compile-native source)))
                     (list checksum last-index))))))

;; A checked run-time start can reach the exclusive exit from either setup
;; or the successor check. Preserve the loop variable in both cases.
(let ((worker
        (compile-native
         '(lambda (start)
            (declare (optimize (speed 1) (space 2) (safety 1) (debug 1)))
            (if (typep start '(integer -1 40000))
                (let ((total 0))
                  (loop :for index :from start :above 0 :by 3
                        :do (setq total (logand (+ total index) 65535))
                        :finally (return (values total index))))
                :invalid)))))
  (assert (equal (multiple-value-list (funcall worker 30001))
                 (list (logand (* 10001 15001) 65535) 1)))
  (assert (equal (multiple-value-list (funcall worker 0)) '(0 0)))
  (assert (eq (funcall worker :invalid) :invalid)))

;; The same modular recurrence can leave through a run-time predicate in
;; either structured source or a TAGBODY backedge.
(dolist (body '((do ((position 0 (logand (+ position 3) 65535)))
                    ((>= position 65530) (values position :reached)))
                (let ((position 0))
                  (tagbody next
                    (when (< position 65530)
                      (setq position (logand (+ position 3) 65535))
                      (go next)))
                  (values position :reached))))
  (let ((worker (compile-native
                 `(lambda ()
                    (declare (optimize (speed 1) (space 2) (safety 1) (debug 1)))
                    ,body))))
    (assert (equal (multiple-value-list (funcall worker)) '(65532 :reached)))))

;; A callback can replace the function called by the next trip. Its change
;; must survive ordinary LOOP setup and FINALLY must see the completed body.
(let* ((name 'soundness-integer-loop-step)
       (worker
         (compile-native
          '(lambda (setup)
             (declare (notinline soundness-integer-loop-step)
                      (optimize (speed 3) (space 1) (safety 1) (debug 1)))
             (let ((trace nil) (last nil))
               (loop :for index :by (funcall setup :stride 2)
                     :from (funcall setup :start 1) :to (funcall setup :limit 5)
                     :do (push (soundness-integer-loop-step index) trace)
                         (setq last index)
                     :finally (return (values (nreverse trace) last)))))))
       (setup-events nil))
  (unwind-protect
       (progn
         (setf (fdefinition name)
               (lambda (index)
                 (setf (fdefinition name) (lambda (next) (list :changed next)))
                 (list :initial index)))
         (assert
          (equal (multiple-value-list
                   (funcall worker (lambda (part value) (push part setup-events) value)))
                 '(((:initial 1) (:changed 3) (:changed 5)) 5)))
         (assert (equal (reverse setup-events) '(:stride :start :limit))))
    (fmakunbound name)))

;; A dynamic bound can carry the induction variable through the target's
;; FIXNUM limit. The body and FINALLY must still see exact integers.
(let* ((worker
         (compile-native
          '(lambda (start limit)
             (declare (type integer start limit)
                      (optimize (speed 3) (space 1) (safety 1) (debug 1)))
             (let ((total 0) (last nil))
               (loop :for index :from start :upto limit :by 2
                     :do (incf total index) (setq last index)
                     :finally (return (values total last)))))))
       (edge most-positive-fixnum))
  (assert (equal (multiple-value-list (funcall worker (- edge 1) (+ edge 4)))
                 (list (+ (* 3 edge) 3) (+ edge 3)))))

;; A checked bound applies to the successor and the body observations.
;; Nonpositive bounds still evaluate the result form with the initial index.
(dolist (form '((dotimes (index limit (values index :complete))
                  (declare (type fixnum index))
                  (funcall visit index))
                (do ((index 0 (1+ index)))
                    ((>= index limit) (values index :complete))
                  (declare (type fixnum index))
                  (funcall visit index))
                (let ((index 0))
                  (declare (type fixnum index))
                  (loop :while (< index limit)
                        :do (funcall visit index) (setq index (1+ index)))
                  (values index :complete))))
  (let ((worker (compile-native
                 `(lambda (limit visit)
                    (declare (type fixnum limit)
                             (optimize (speed 1) (space 2) (safety 1) (debug 1)))
                    ,form))))
    (dolist (limit '(-2 0 5))
      (let ((seen nil) (trips (max 0 limit)))
        (assert (equal (multiple-value-list (funcall worker limit (lambda (index) (push index seen))))
                       (list trips :complete)))
        (assert (equal (nreverse seen) (loop :for index :below trips :collect index)))))))

;; The early exit observes the current snapshot and its own result group.
(let ((worker (compile-native
               '(lambda (limit visit)
                  (declare (type fixnum limit))
                  (dotimes (index limit (values index :complete))
                    (declare (type fixnum index))
                    (when (funcall visit index)
                      (return (values index :stopped 3)))))))
      (seen nil))
  (assert (equal (multiple-value-list
                  (funcall worker 10 (lambda (index) (push index seen) (= index 2))))
                 '(2 :stopped 3)))
  (assert (equal (nreverse seen) '(0 1 2))))

;; Failed arithmetic consumes the character but leaves the accumulator
;; unchanged. Another closure can repair it before the next grouped read.
(let ((worker (compile-native
               '(lambda (stream seed)
                  (values (lambda ()
                            (loop for ch = (read-char stream nil)
                                  while ch do (setq seed (- (char-code ch) seed)))
                            seed)
                          (lambda () seed)
                          (lambda (value) (setq seed value)))))))
  (multiple-value-bind (run observe repair)
      (funcall worker (make-string-input-stream "ABC") :bad)
    (assert (handler-case (progn (funcall run) nil) (type-error () t)))
    (assert (eq (funcall observe) :bad))
    (funcall repair 7)
    (assert (= (funcall run) (funcall observe) (- (char-code #\C) (- (char-code #\B) 7))))))

;; A grouped name read can signal on a later element. Check the original
;; datum and retry across the boundary for bignum promotion.
(let ((walk (compile-native
             '(lambda (items total)
                (dolist (item items (values total items))
                  (incf total (length (symbol-name item))))))))
  (let* ((uninterned (make-symbol "END"))
         (items (list :a nil uninterned))
         (seed (- most-positive-fixnum 2)))
    (assert (handler-case (progn (funcall walk (list :a 42) seed) nil)
              (type-error (condition) (eql 42 (type-error-datum condition)))))
    (multiple-value-bind (total original) (funcall walk items seed)
      (assert (and (eq items original)
                   (= total (+ seed (reduce #'+ items :key (lambda (item) (length (symbol-name item)))))))))))

;; A grouped cursor must leave the first overflowing or invalid term to
;; ordinary arithmetic. Equal values make the boundary independent of order.
(let ((table (make-hash-table))
      (explicit (compile-native
                 '(lambda (table total)
                    (with-hash-table-iterator (next table)
                      (loop (multiple-value-bind (found key value) (next)
                              (declare (ignore key))
                              (unless found (return total))
                              (incf total value)))))))
      (mapped (compile-native
               '(lambda (table total)
                  (declare (optimize (safety 3)))
                  (maphash (lambda (key x) (declare (ignore key)) (incf total x)) table)
                  total))))
  (dotimes (i 97) (setf (gethash i table) 1))
  (dolist (worker (list explicit mapped))
    (setf (gethash 0 table) 1)
    (dolist (seed (list 1073741816 (- most-positive-fixnum 7)))
      (assert (equal (multiple-value-list (funcall worker table seed))
                     (list (+ seed (hash-table-count table))))))
    (setf (gethash 0 table) :bad)
    (assert (handler-case (progn (funcall worker table 0) nil) (type-error () t)))
    (setf (gethash 0 table) 1/2)
    (assert (= (funcall worker table 0) (- (hash-table-count table) 1/2)))))

;; Parallel updates keep the old index available on both sides of the
;; immediate integer limit and at the maximum target fixnum.
(dolist (limit (list 1073741826 most-positive-fixnum))
  (let* ((start (- limit 4))
         (worker (compile-native
                  `(lambda (limit visit)
                     (declare (type fixnum limit))
                     (do ((index ,start (1+ index)) (previous nil index))
                         ((>= index limit) (values index previous))
                       (funcall visit index previous)))))
         (seen nil))
    (assert (equal (multiple-value-list
                    (funcall worker limit (lambda (index previous) (push (list index previous) seen))))
                   (list limit (1- limit))))
    (assert (equal (nreverse seen)
                   (loop :for index :from start :below limit
                         :collect (list index (unless (= index start) (1- index))))))))
