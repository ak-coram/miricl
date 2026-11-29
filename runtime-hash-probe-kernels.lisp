;;;; Strong-table storage and the scalar probe above the checked table boundary.
(in-package #:miricl-runtime)

;; Storage is private: #(controls hashes pairs live occupied).
;; Flat controls are 0 for empty, 1 for deleted, and 2..129 for a full
;; slot with a seven-bit fingerprint. Tiny controls are a live-slot mask.
;; Pairs interleave keys and values. NIL is a valid key or value.
;; The owning table can use NIL storage until the first insertion.

(defun make-strong-hash-storage (capacity tiny)
  "Allocate an empty candidate storage. Flat capacities are powers of two."
  (unless (and (typep capacity '(integer 1 268435455))
               (< (* 2 capacity) array-dimension-limit)
               (< (* 2 capacity) array-total-size-limit)
               (if tiny (<= capacity 16)
                   (zerop (logand capacity (1- capacity)))))
    (error "Invalid strong hash storage capacity ~S." capacity))
  (vector (if tiny 0 (make-array capacity :element-type '(unsigned-byte 8)
                                         :initial-element 0))
          (make-array capacity :element-type '(unsigned-byte 32) :initial-element 0)
          (make-array (* 2 capacity) :initial-element nil)
          0 0))

(defun strong-hash-fingerprint (hash)
  (declare (optimize (safety 0) (debug 0))
           (type (unsigned-byte 32) hash) (inline ash +))
  (+ 2 (ash hash -25)))

(defun strong-hash-flat-event (controls hashes hash start)
  "Return a candidate ordinal or the complement of the next unscanned ordinal.
CONTROLS and HASHES are private parallel arrays of a power-of-two length.
Start at START and stop at the next 32-slot boundary or the end of capacity."
  (declare (optimize (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 8) (*)) controls)
           (type (simple-array * (*)) hashes)
           (type (unsigned-byte 32) hash)
           (type (integer 0 268435455) start)
           (inline length row-major-aref = + - < logand ash))
  (let* ((capacity (the (integer 1 268435455) (length hashes)))
         (mask (1- capacity))
         (home (logand hash mask))
         (fingerprint (+ 2 (ash hash -25)))
         (limit (+ (- start (logand start 31)) 32))
         (stop (if (< capacity limit) capacity limit))
         (step start))
    (declare (type (integer 0 268435487) step stop limit)
             (type (integer 0 268435454) home mask)
             (type (integer 2 129) fingerprint))
    (tagbody next
       (if (not (< step stop)) (go done))
       (let* ((slot (logand (+ home step) mask))
              (control (row-major-aref controls slot)))
         (declare (type (integer 0 268435454) slot) (type (unsigned-byte 8) control))
         (if (or (< control 2)
                 (and (= control fingerprint)
                      (= hash (the (unsigned-byte 32) (row-major-aref hashes slot)))))
             (return-from strong-hash-flat-event step)))
       (setq step (1+ step))
       (go next)
     done)
    (- -1 stop)))

(defun strong-hash-probe (storage key hash compare current-p checkpoint)
  "Return a live slot, the bitwise complement of an insertion slot, or :FULL.
NIL means retry with fresh owner roots and version. HASH is the normalized
unsigned 32-bit placement hash and is unused for a tiny scan. COMPARE
receives the query key then the stored key. A NIL comparator is for a
known-new mapping.
CURRENT-P checks the captured observation after equality. CHECKPOINT polls
and checks the same observation. NIL callbacks skip their respective checks.
The caller must start with a current observation and consume the result
without an intervening boundary, or revalidate first."
  (declare (type simple-vector storage)
           (inline svref row-major-aref = + * 1+ 1- zerop logand lognot logbitp))
  (let* ((controls (svref storage 0))
         (hashes (svref storage 1))
         (pairs (svref storage 2))
         (capacity (length hashes))
         (step 0)
         (reusable nil))
    (if (integerp controls)
        ;; A tiny scan is bounded by sixteen slots. It does not rely on
        ;; the placement hash for equality filtering.
        (tagbody tiny-next
           (if (= step capacity) (go tiny-done))
           (if (logbitp step controls)
               (if compare
                   (let ((match (funcall compare key (svref pairs (* 2 step)))))
                     (if (and current-p (not (funcall current-p)))
                         (return-from strong-hash-probe nil))
                     (if match (return-from strong-hash-probe step))))
               (if (not reusable) (setq reusable step)))
           (setq step (1+ step))
           (go tiny-next)
         tiny-done)
        (let* ((mask (1- capacity))
               (home (logand hash mask)))
          (tagbody flat-next
             (if (= step capacity) (go flat-done))
             (if (and checkpoint (not (zerop step)) (zerop (logand step 31))
                      (not (funcall checkpoint)))
                 (return-from strong-hash-probe nil))
             (let ((event (strong-hash-flat-event controls hashes hash step)))
               (if (< event 0)
                   (progn (setq step (lognot event)) (go flat-next)))
               (setq step event)
               (let* ((slot (logand (+ home step) mask))
                      (control (row-major-aref controls slot)))
                 (if (zerop control)
                     (return-from strong-hash-probe (lognot (or reusable slot))))
                 (if (= control 1)
                     (if (not reusable) (setq reusable slot))
                     (if compare
                         (let ((match (funcall compare key (svref pairs (* 2 slot)))))
                           (if (and current-p (not (funcall current-p)))
                               (return-from strong-hash-probe nil))
                           (if match (return-from strong-hash-probe slot)))))))
             (setq step (1+ step))
             (go flat-next)
           flat-done)))
    (if reusable (lognot reusable) :full)))

(defun strong-hash-slot-live-p (storage slot)
  (declare (type simple-vector storage)
           (type (integer 0 268435454) slot)
           (inline svref row-major-aref > logbitp))
  (let ((controls (svref storage 0)))
    (if (integerp controls) (logbitp slot controls) (> (row-major-aref controls slot) 1))))

;; These helpers receive private arrays and validated slots/hashes. Their
;; callers update the owner's version in the same callback-free interval.
(defun strong-hash-slot-install (storage slot key value hash)
  (declare (optimize (safety 0) (debug 0))
           (type simple-vector storage)
           (type (integer 0 268435454) slot) (type (unsigned-byte 32) hash)
           (inline svref (setf svref) row-major-aref (setf row-major-aref)
                   * + = ash logior))
  (let* ((controls (svref storage 0))
         (hashes (svref storage 1))
         (pairs (svref storage 2))
         (offset (* 2 slot)))
    (declare (type simple-vector pairs) (type (integer 0 536870908) offset))
    (setf (svref pairs offset) key)
    (setf (svref pairs (1+ offset)) value)
    (if hashes (setf (row-major-aref hashes slot) hash))
    (if (integerp controls)
        (progn
          (setf (svref storage 0)
                (logior (the (unsigned-byte 16) controls) (ash 1 (the (integer 0 15) slot))))
          (setf (svref storage 4) (+ 1 (the (integer 0 268435455) (svref storage 4)))))
        (progn
          (if (= 0 (the (unsigned-byte 8) (row-major-aref controls slot)))
              (setf (svref storage 4) (+ 1 (the (integer 0 268435455) (svref storage 4)))))
          (setf (row-major-aref controls slot) (strong-hash-fingerprint hash))))
    (setf (svref storage 3) (+ 1 (the (integer 0 268435455) (svref storage 3)))))
  (values value))

(defun strong-hash-slot-value (storage slot)
  (declare (type simple-vector storage)
           (type (integer 0 268435454) slot) (inline svref 1+ *))
  (svref (the simple-vector (svref storage 2)) (1+ (* 2 slot))))

(defun strong-hash-slot-replace (storage slot value)
  (declare (optimize (safety 0) (debug 0))
           (type simple-vector storage)
           (type (integer 0 268435454) slot) (inline (setf svref) svref 1+ *))
  (setf (svref (the simple-vector (svref storage 2)) (1+ (* 2 slot))) value))

(defun strong-hash-slot-remove (storage slot)
  (declare (optimize (safety 0) (debug 0))
           (type simple-vector storage)
           (type (integer 0 268435454) slot)
           (inline svref (setf svref) (setf row-major-aref) * + - ash logxor))
  (let* ((controls (svref storage 0))
         (pairs (svref storage 2))
         (offset (* 2 slot)))
    (declare (type simple-vector pairs) (type (integer 0 536870908) offset))
    (setf (svref pairs offset) nil)
    (setf (svref pairs (1+ offset)) nil)
    (if (integerp controls)
        (progn
          (setf (svref storage 0)
                (logxor (the (unsigned-byte 16) controls) (ash 1 (the (integer 0 15) slot))))
          (setf (svref storage 4) (- (the (integer 1 268435455) (svref storage 4)) 1)))
        (setf (row-major-aref controls slot) 1))
    (setf (svref storage 3) (- (the (integer 1 268435455) (svref storage 3)) 1)))
  (values t))

(defun strong-hash-rebuild (source capacity checkpoint)
  "Copy SOURCE into a private flat storage using cached hashes.
CHECKPOINT returns false if the live owner no longer has the captured root
and version. NIL result discards the copy. The caller revalidates before
publishing the result. CAPACITY must leave at least one empty slot."
  (unless (and (integerp capacity) (> capacity (svref source 3)))
    (error "Insufficient strong hash rebuild capacity ~S." capacity))
  (let ((destination (make-strong-hash-storage capacity nil))
        (hashes (svref source 1))
        (pairs (svref source 2)))
    (dotimes (slot (length hashes))
      (when (and checkpoint (zerop (logand slot 31)))
        (unless (funcall checkpoint) (return-from strong-hash-rebuild nil)))
      (when (strong-hash-slot-live-p source slot)
        (let* ((hash (row-major-aref hashes slot))
               (offset (* 2 slot))
               (key (svref pairs offset))
               (value (svref pairs (1+ offset)))
               (placement (strong-hash-probe destination key hash nil nil checkpoint)))
          (unless placement (return-from strong-hash-rebuild nil))
          (strong-hash-slot-install destination (lognot placement) key value hash))))
    destination))
