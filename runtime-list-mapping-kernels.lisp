;;;; Portable mapping loops. Representation access and callback invocation remain
;;;; supplied by the runtime substrate; list cursors avoid indexed list walks.
(in-package #:miricl-runtime)
(export '(mapping-argument-value map-unary-list-entry map-list-values map-sequence-result-value))

;; SIMPLE describes the sequence itself. Reacquire adjustable and displaced
;; storage on every access. Both paths check the current slot and value.
;; Keeping this helper out of line in REDUCE and the variadic mapper lets
;; the compiler retain the simple-vector proof for SVREF in those loops.
(defun traversal-indexed-value (sequence index simple)
  (declare (type (integer 0 #x7fffffff) index)
           (optimize (safety 0) (debug 0))
           (inline svref row-major-aref))
  (values (if simple
              (svref (the simple-vector sequence) index)
              (row-major-aref sequence index))))

(declaim (inline mapping-argument-value))
(defun mapping-argument-value (sequence index mode)
  (declare (type (integer 0 #x7fffffff) index mode)
           (optimize (safety 0) (debug 0))
           (inline >= <= consp car checked-path-car simple-vector-p)
           (notinline traversal-indexed-value))
  (values (if (>= mode 2)
              (if (<= mode 3) sequence
                  (if (consp sequence) (car (the cons sequence))
                      (traversal-indexed-value sequence index (simple-vector-p sequence))))
              (checked-path-car sequence))))

;; The host has no Wasm representation proof. Its ordinary traversal also
;; supplies the reference implementation for each linker-only scalar probe.
(defun mapping-scalar-kind (function binary mode)
  (declare (ignore function binary mode))
  nil)

(defun mapping-scalar-unary (kind argument miss)
  (declare (ignore kind argument))
  miss)

(defun mapping-scalar-binary (kind left right miss)
  (declare (ignore kind left right))
  miss)

;; Expand the two fixed arities into a scalar prefix and an ordinary loop.
;; Both loops own the same cursor(s) and fresh output spine. Their only
;; cross-edge carries the already-read arguments to the ordinary call.
(defmacro map-fixed-list-body (&optional second-input)
  (let* ((cursors (if second-input '(left right) '(left)))
         (args (if second-input '(a b) '(a)))
         (snapshot
           (loop for cursor in cursors for arg in args collect
             `(setq ,arg (if tails ,cursor (car (the cons ,cursor))))))
         (prepare
           `((if (= remaining 0) (go finish))
             ,@(loop for cursor in cursors collect
                 `(if (consp ,cursor) nil
                      (if ,cursor (error 'type-error :datum ,cursor :expected-type 'list)
                          (go finish))))
             ,@(reverse snapshot)))
         (commit
           `((if collect
                 (let ((cell (cons value nil)))
                   (if last (rplacd (the cons last) cell) (setq result cell))
                   (setq last cell)))
             ;; A callback may change the next link. Read it after collection.
             ,@(loop for cursor in cursors collect
                 `(setq ,cursor (cdr (the cons ,cursor))))
             (setq remaining (the (integer 0 #x1ffffffe) (1- remaining))))))
    `(values
       (let ((left first) ,@(when second-input `((right ,second-input)))
             (remaining limit) (result nil) (last nil) (value nil)
             ,@(loop for arg in args collect `(,arg nil))
             (tails (>= mode 2)) (collect (if (= mode 0) t (= mode 2)))
             (kind (if (= limit 0) nil (mapping-scalar-kind function ,(not (null second-input)) mode))))
         (declare (type (integer 0 #x1ffffffe) remaining))
         (tagbody
           ,@prepare
           (if kind nil (go invoke))
          scalar
           (setq value (,(if second-input 'mapping-scalar-binary 'mapping-scalar-unary)
                         kind ,@args function))
           (if (eq value function) (go invoke))
           ,@commit
           ,@prepare
           (go scalar)
          invoke
           (setq value (funcall function ,@args))
           ,@commit
           ,@prepare
           (go invoke)
          finish)
         (if collect result first)))))

(defun map-unary-list (function first limit mode)
  ;; Modes 0..3 select element/tail arguments and fresh-list/effect results.
  ;; The caller resolves the callback and validates the whole spine first.
  (declare (type (integer 0 #x1ffffffe) limit)
           (type (integer 0 3) mode)
           (optimize (safety 0) (debug 0))
           (inline = >= consp car cdr cons rplacd eq 1-))
  (map-fixed-list-body))

(defun mapped-list-limit (list limit)
  (declare (type (integer 0 #x1ffffffe) limit)
           (optimize (safety 0) (debug 0))
           (inline <))
  (values (let ((count (list-length list)))
            (if count (if (< count limit) count limit)
                (error 'type-error :datum list
                       :expected-type (cons 'satisfies (cons 'list-length nil)))))))

(defun map-unary-list-entry (function first mode)
  (declare (type (integer 0 3) mode)
           (optimize (safety 0) (debug 0))
           (inline mapped-list-limit)
           (notinline map-unary-list))
  (values (map-unary-list function first (mapped-list-limit first #x1ffffffe) mode)))

(defun map-two-list-values (function first second limit mode)
  (declare (type (integer 0 #x1ffffffe) limit)
           (type (integer 0 3) mode)
           (optimize (safety 0) (debug 0))
           (inline = >= consp car cdr cons rplacd eq 1-))
  (map-fixed-list-body second))

(defun map-variable-inputs (function inputs mode output)
  "Map separately owned cursors with the live callback arguments at each index."
  (declare (type (integer 0 #x7fffffff) mode)
           (optimize (safety 0) (debug 0))
           (inline checked-path-car checked-path-cdr consp car cdr cons rplaca rplacd
                   svref (setf svref) (setf row-major-aref) simple-vector-p vectorp
                   length = < <= >= 1+ 1- mapping-argument-value traversal-indexed-value))
  (values (block done
    (let* ((n (let ((count (list-length inputs)))
                (if count count (error 'type-error :datum inputs
                                       :expected-type (cons 'satisfies (cons 'list-length nil))))))
           (unary (= n 1)) (binary (= n 2)) (fixed (if unary t binary))
           (cursors (if fixed nil (make-array n)))
           (first (checked-path-car inputs)) (cursor nil) (other nil)
           (vector-input nil) (other-vector nil)
           (simple-input nil) (other-simple nil) (simple-output (simple-vector-p output))
           (pass-tail (if (>= mode 2) (<= mode 3) nil))
           (result output) (tail output) (index 0) (limit #x1ffffffe)
           (i 0) (scan inputs))
      (declare (type (integer 0 #x7fffffff) n index limit i))
      (if (= n 0) (if (= mode 8) nil (error 'program-error)))
      (if (= mode 8)
          (setq limit (if (vectorp output) (array-total-size output)
                         (let ((count (list-length output)))
                           (if count count (error 'type-error :datum output
                                                  :expected-type (cons 'satisfies (cons 'list-length nil))))))))
      ;; Validate every input before a shorter sequence can terminate mapping.
      ;; Lists must be proper even when an earlier input happens to be empty.
      (tagbody initialize
        (if (= i n) (go initialized))
        (let* ((sequence (checked-path-car scan))
               (count (if (>= mode 4)
                          (if (vectorp sequence) (length sequence) (list-length sequence))
                          (list-length sequence))))
          (if count nil (error 'type-error :datum sequence
                               :expected-type (cons 'satisfies (cons 'list-length nil))))
          ;; Keep traversal finite if a callback destructively changes a list
          ;; spine. Such structural changes have undefined traversal results;
          ;; the boundary must nevertheless not permit an unbounded cycle.
          (if (< count limit) (setq limit count))
          (if fixed
              (if (= i 0)
                  (setq cursor sequence vector-input (if (>= mode 4) (vectorp sequence) nil)
                        simple-input (simple-vector-p sequence))
                  (setq other sequence other-vector (if (>= mode 4) (vectorp sequence) nil)
                        other-simple (simple-vector-p sequence)))
              (setf (svref (the simple-vector cursors) i) sequence)))
        (setq scan (checked-path-cdr scan) i (the (integer 0 #x7fffffff) (1+ i)))
        (go initialize)
       initialized
       next
        (if (>= index limit) (go finish))
        (if fixed
            (progn
              ;; A simple vector has fixed length and no fill pointer.
              ;; Recheck other active lengths before taking any arguments.
              (if vector-input
                  (if simple-input nil
                      (if (>= index (length (the vector cursor))) (go finish)))
                  (if (consp cursor) nil
                      (if cursor (error 'type-error :datum cursor :expected-type 'list)
                          (go finish))))
              (if binary
                  (if other-vector
                      (if other-simple nil
                          (if (>= index (length (the vector other))) (go finish)))
                      (if (consp other) nil
                          (if other (error 'type-error :datum other :expected-type 'list)
                              (go finish)))))
              (go invoke)))
        (setq i 0)
       check
        (if (= i n) (go invoke))
        (let ((sequence (svref (the simple-vector cursors) i)))
          (if (if (>= mode 4) (vectorp sequence) nil)
              (if (simple-vector-p sequence) nil
                  (if (>= index (length (the vector sequence))) (go finish)))
              (if (consp sequence) nil
                  (if sequence (error 'type-error :datum sequence :expected-type 'list)
                      (go finish)))))
        (setq i (the (integer 0 #x7fffffff) (1+ i)))
        (go check)
       invoke
        (let ((value
                (cond
                  (unary
                    (funcall function
                             (if vector-input (traversal-indexed-value cursor index simple-input)
                                 (if pass-tail cursor
                                     (car (the cons cursor))))))
                  (binary
                    ;; Preserve the variadic path's right-to-left reads before
                    ;; passing the two arguments in sequence order.
                    (let ((right (if other-vector (traversal-indexed-value other index other-simple)
                                     (if pass-tail other (car (the cons other))))))
                      (funcall function
                               (if vector-input (traversal-indexed-value cursor index simple-input)
                                   (if pass-tail cursor (car (the cons cursor))))
                               right)))
                  (t
                    (let ((arguments nil))
                      (setq i n)
                      (tagbody arguments
                        (if (= i 0) (go ready))
                        (setq i (the (integer 0 #x7fffffff) (1- i)))
                        (setq arguments
                          (cons (mapping-argument-value
                                  (svref (the simple-vector cursors) i) index mode)
                                arguments))
                        (go arguments)
                       ready)
                      (apply function arguments))))))
          (tagbody
          (if (= mode 4) (if value nil (return-from done nil)))
          (if (= mode 5) (if value (return-from done value)))
          (if (= mode 0) (go collect))
          (if (= mode 2) (go collect))
          (if (= mode 6) (go store))
          (if (= mode 8) (go store))
          (go advance)
         collect
          (let ((cell (cons value nil)))
            (if tail (rplacd (the cons tail) cell) (setq result cell))
            (setq tail cell))
          (go advance)
         store
          (if simple-output
              (progn (setf (svref (the simple-vector output) index) value)
                     (go advance)))
          (if (vectorp output)
              (setf (row-major-aref output index) value)
              (progn
                (if (consp tail) nil (error 'type-error :datum tail :expected-type 'cons))
                (rplaca (the cons tail) value)
                (setq tail (cdr (the cons tail)))))))
       advance
        ;; Read the live link after the callback and any aliased output store.
        (if fixed
            (progn
              (if vector-input nil (setq cursor (cdr (the cons cursor))))
              (if binary (if other-vector nil (setq other (cdr (the cons other)))))
              (go advanced)))
        (setq i 0)
       cursor
        (if (= i n) (go advanced))
        (let ((sequence (svref (the simple-vector cursors) i)))
          (if (consp sequence) (setf (svref (the simple-vector cursors) i) (cdr (the cons sequence)))))
        (setq i (the (integer 0 #x7fffffff) (1+ i)))
        (go cursor)
       advanced
        (setq index (the (integer 0 #x7fffffff) (1+ index)))
        (go next)
       finish)
      (if (if simple-output nil (= mode 8))
          (if (vectorp output)
              (if (array-has-fill-pointer-p output)
                  (setf (fill-pointer output) index))))
      (if (= mode 4) (return-from done t))
      (if (= mode 1) (return-from done first))
      (if (= mode 3) (return-from done first))
      result))))

(defun map-list-values (function inputs mode output)
  (declare (type (integer 0 #x7fffffff) mode)
           (optimize (safety 0) (debug 0))
           (inline callable-value consp car cdr null < checked-path-car mapped-list-limit)
           (notinline map-two-list-values map-variable-inputs))
  (values
   (block done
     (let ((function (callable-value function)))
       (when (and (< mode 4) (consp inputs))
         (let ((rest (cdr (the cons inputs))))
           (when (and (consp rest) (null (cdr (the cons rest))))
             (let* ((first (car (the cons inputs)))
                    (limit (mapped-list-limit first #x1ffffffe))
                    ;; Length validation may service an interrupt. Read
                    ;; the second slot from the current argument spine.
                    (second (checked-path-car (cdr (the cons inputs))))
                    (limit (mapped-list-limit second limit)))
               (return-from done
                 (map-two-list-values function first second limit mode))))))
       (map-variable-inputs function inputs mode output)))))

(defun map-sequence-result-value (type inputs)
  "Validate MAP inputs and allocate its result before invoking callbacks."
  (declare (optimize (safety 0) (debug 0))
           (inline checked-path-car checked-path-cdr vectorp length <))
  (values (let ((scan inputs) (limit #x1ffffffe))
    (if (list-length inputs) nil
        (error 'type-error :datum inputs :expected-type (cons 'satisfies (cons 'list-length nil))))
    (if inputs nil (error 'program-error))
    (tagbody size
      (if scan nil (go sized))
      (let* ((sequence (checked-path-car scan))
             (length (if (vectorp sequence) (length sequence)
                         (let ((count (list-length sequence)))
                           (if count count (error 'type-error :datum sequence
                                                  :expected-type (cons 'satisfies (cons 'list-length nil))))))))
        (if (< length limit) (setq limit length)))
      (setq scan (checked-path-cdr scan))
      (go size)
     sized)
    (if type (make-sequence type limit) nil))))

(export 'search-list-values)
(defun search-list-values (items item key kind mode function negate)
  "Search checked list cursors without copying a matching tail or association."
  (declare (type (integer 0 2) kind mode) (optimize (safety 0) (debug 0))
           (inline car cdr consp eq not = 1+ + ash zerop))
  (values (block done
    (let ((original items) (anchor items) (power 1) (span 0))
      (declare (type (integer 0 #x3fffffffffffffff) span power))
      (tagbody next
        (if items nil (return-from done nil))
        (if (consp items) nil (error 'type-error :datum items :expected-type 'list))
        (let* ((entry (car (the cons items))) (value entry))
          (tagbody
            (if (= kind 0) nil
                (progn
                  ;; NIL alist entries are ignored, including when ITEM is NIL.
                  (if entry nil (go skip))
                  (if (consp entry) nil (error 'type-error :datum entry :expected-type 'list))
                  (setq value (if (= kind 1) (car (the cons entry)) (cdr (the cons entry))))))
            (if key (setq value (funcall key value)))
            (let ((truth (if (= mode 0) (funcall function item value) (funcall function value))))
              (if (if (= mode 0) (if negate (not truth) truth)
                      (if (= mode 2) (not truth) truth))
                  (return-from done (if (= kind 0) items entry))))
           skip))
        ;; Brent's visited-cursor check reads no future spine and introduces
        ;; no callback calls. Early matches retain dotted/circular tail sharing;
        ;; a miss cannot follow a stationary cycle indefinitely.
        (setq items (cdr (the cons items)) span (the (integer 0 #x3fffffffffffffff) (1+ span)))
        (if items
            (progn
              (if (eq items anchor)
                  (error 'type-error :datum original
                         :expected-type (cons 'satisfies (cons 'list-length nil))))
              ;; SPAN begins each iteration below POWER. Guard the doubling
              ;; so both counters stay in range even on a changing spine.
              (if (= span power)
                  (progn
                    (if (zerop (ash power -61)) nil (error 'storage-condition))
                    (setq anchor items span 0
                          power (the (integer 0 #x3fffffffffffffff) (+ power power)))))))
        (go next))))))

(export 'list-exclusive-values)
(defun list-exclusive-values (left right key controls)
  "Visit ordered pairs for SET-EXCLUSIVE-OR with an arbitrary predicate.
CONTROLS is (resolved-test . resolved-test-not). One30-bit immediate bitmap
word records every right element participating in at least one matching pair."
  (declare (optimize (safety 0) (debug 0))
           (inline consp car cdr cons checked-path-car checked-path-cdr integerp
                   callable-value = < > + 1+ ash logior logand zerop
                   svref (setf svref)))
  (values
   (block done
     (if (consp controls) nil (error 'type-error :datum controls :expected-type 'cons))
     (let* ((left-count (let ((n (list-length left)))
                          (if n n (error 'type-error :datum left
                                         :expected-type (cons 'satisfies (cons 'list-length nil))))))
            (right-count (let ((n (list-length right)))
                           (if n n (error 'type-error :datum right
                                          :expected-type (cons 'satisfies (cons 'list-length nil)))))))
       ;; Empty-set sharing needs no bitmap, scalar counter or callback use.
       ;; Both original spines have still passed the proper-list boundary.
       (if left nil (return-from done right))
       (if right nil (return-from done left))
       (if (integerp left-count) nil (error 'type-error :datum left-count :expected-type 'unsigned-byte))
       (if (< left-count 0) (error 'type-error :datum left-count :expected-type 'unsigned-byte))
       (if (integerp right-count) nil (error 'type-error :datum right-count :expected-type 'unsigned-byte))
       (if (< right-count 0) (error 'type-error :datum right-count :expected-type 'unsigned-byte))
       (if (> left-count #x1ffffffe) (error 'storage-condition))
       (if (> right-count #x1ffffffe) (error 'storage-condition))
       (let* ((negate (cdr (the cons controls)))
              (function (callable-value (if negate negate (car (the cons controls)))))
              (key (if key (callable-value key) nil))
              (left-count (the (integer 0 #x1ffffffe) left-count))
              (right-count (the (integer 0 #x1ffffffe) right-count))
              (marks (make-array (ceiling right-count 30) :initial-element 0))
              (scan-left left) (result nil) (left-index 0) (right-index 0)
              (word 0) (mask 1))
         (declare (type (integer 0 #x1ffffffe) left-count right-count left-index right-index word)
                  (type (integer 1 #x20000000) mask) (type simple-vector marks))
         (tagbody next-left
            (if (= left-index left-count) (go left-finished))
            (if (consp scan-left) nil (error 'type-error :datum scan-left :expected-type 'cons))
            (let ((value (car (the cons scan-left))) (scan-right right) (matched nil))
              (if key (setq value (funcall key value)))
              (setq right-index 0 word 0 mask 1)
              (tagbody next-right
                 (if (= right-index right-count) (go right-finished))
                 (if (consp scan-right) nil (error 'type-error :datum scan-right :expected-type 'cons))
                 (let ((other (car (the cons scan-right))))
                   (if key (setq other (funcall key other)))
                   (let ((match (funcall function value other)))
                     (if (if negate (not match) match)
                         (progn
                           (setq matched t)
                           (setf (svref marks word)
                                 (logior (the (integer 0 #x3fffffff) (svref marks word)) mask))))))
                 ;; Callbacks may mutate a spine. Read the next cursor after
                 ;; the call, retain checked loads, and cap work at the initial
                 ;; validated length rather than following a new cycle forever.
                 (setq scan-right (cdr (the cons scan-right))
                       right-index (the (integer 0 #x1ffffffe) (1+ right-index)))
                 (if (= mask #x20000000)
                     (setq mask 1 word (the (integer 0 #x1ffffffe) (1+ word)))
                     (setq mask (the (integer 1 #x20000000) (ash mask 1))))
                 (go next-right)
                right-finished)
              (if scan-right (error 'type-error :datum right
                                    :expected-type (cons 'satisfies (cons 'list-length nil))))
              (if matched nil (setq result (cons (car (the cons scan-left)) result))))
            (setq scan-left (cdr (the cons scan-left))
                  left-index (the (integer 0 #x1ffffffe) (1+ left-index)))
            (go next-left)
           left-finished
            (if scan-left (error 'type-error :datum left
                                  :expected-type (cons 'satisfies (cons 'list-length nil))))
            (setq right-index 0 word 0 mask 1)
           remaining
            (if (= right-index right-count) (go finish))
            (if (consp right) nil (error 'type-error :datum right :expected-type 'cons))
            (if (zerop (logand (the (integer 0 #x3fffffff) (svref marks word)) mask))
                (setq result (cons (car (the cons right)) result)))
            (setq right (cdr (the cons right))
                  right-index (the (integer 0 #x1ffffffe) (1+ right-index)))
            (if (= mask #x20000000)
                (setq mask 1 word (the (integer 0 #x1ffffffe) (1+ word)))
                (setq mask (the (integer 1 #x20000000) (ash mask 1))))
            (go remaining)
           finish)
         (if right (error 'type-error :datum right :expected-type 'null))
         result)))))
