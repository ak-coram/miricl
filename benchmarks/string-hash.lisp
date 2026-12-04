;;;; Matched string hash, EQUAL and strong hash-table drivers.
(in-package #:cl-user)

(defun string-bench-keys (size count pattern)
  ;; Reserve disjoint code points for the two digits and the miss keys. Give
  ;; identical logical inputs to each implementation without relying on RANDOM.
  (assert (and (plusp size) (<= 1 count 4096)))
  (let ((keys (make-array count)))
    (dotimes (i count keys)
      (let* ((key (make-string size :element-type 'character :initial-element #\X))
             (last (max 0 (- size 2)))
             (position (ecase pattern
                         (:first 0) (:last last) (:middle (floor last 2))
                         (:moving (mod (* i 1031) (1+ last))) (:random 0))))
        (when (eq pattern :random)
          (let ((state (1+ i)))
            (dotimes (j size)
              ;; Fits a signed 30-bit integer on both systems.
              (setf state (mod (+ (* 73 state) 19) 65521)
                    (char key j) (code-char (+ 32 (mod state 94)))))))
        (if (= size 1)
            (setf (char key 0) (code-char (+ 256 i)))
            (setf (char key position) (code-char (+ 128 (floor i 64)))
                  (char key (1+ position)) (code-char (+ 192 (mod i 64)))))
        (setf (svref keys i) key)))))

(defun string-bench-comparands (keys kind)
  (let ((result (make-array (length keys))))
    (dotimes (i (length keys) result)
      (let* ((key (svref keys i))
             (copy (copy-seq key))
             (size (length key)))
        (setf (svref result i)
              (ecase kind
                (:identity key)
                (:copy copy)
                (:shorter (subseq key 0 (1- size)))
                (:displaced
                 (let ((backing (make-string (+ size 2) :element-type 'character)))
                   (replace backing key :start1 1)
                   (make-array size :element-type 'character
                               :displaced-to backing :displaced-index-offset 1)))
                ((:first :middle :last)
                 (let ((position (ecase kind (:first 0)
                                        (:middle (floor size 2)) (:last (1- size)))))
                   (setf (char copy position) (code-char #x2603))
                   copy))))))))

(defun string-bench-bounded-hash (key)
  ;; A position-spread comparator. The length and at most 48 character codes
  ;; enter the same recurrence. No per-table adaptation or cached hash.
  (let* ((size (length key)) (samples (min size 48)) (word size))
    (dotimes (i samples word)
      (let ((index (if (= samples size) i (floor (* i (1- size)) (1- samples)))))
        (setf word (logand #x1fffffff
                           (+ (* word 31) (char-code (char key index)))))))))

(defun string-bench-dispersion (keys hash-function)
  (let ((hashes (make-hash-table)))
    (dotimes (i (length keys) (hash-table-count hashes))
      (setf (gethash (funcall hash-function (svref keys i)) hashes) t))))

(defun string-bench-insert (keys tables)
  (let ((count (length keys)))
    (dotimes (pass (length tables) (* count (length tables)))
      (let ((table (svref tables pass)))
        (dotimes (i count)
          (setf (gethash (svref keys i) table) i))))))

(defun string-bench-lookup (keys table passes)
  (let ((sum 0))
    (dotimes (pass passes sum)
      (dotimes (i (length keys))
        (incf sum (gethash (svref keys i) table -1))))))

(defun string-bench-sxhash (keys passes)
  (let ((checksum 0))
    (dotimes (pass passes checksum)
      (dotimes (i (length keys))
        (setf checksum (logxor checksum (sxhash (svref keys i))))))))

(defun string-bench-bounded (keys passes)
  (let ((checksum 0))
    (dotimes (pass passes checksum)
      (dotimes (i (length keys))
        (setf checksum (logxor checksum (string-bench-bounded-hash (svref keys i))))))))

(defun string-bench-equal (left right passes)
  (let ((matches 0))
    (dotimes (pass passes matches)
      (dotimes (i (length left))
        (when (equal (svref left i) (svref right i)) (incf matches))))))

(defun string-bench-eq-floor (left right passes)
  (let ((matches 0))
    (dotimes (pass passes matches)
      (dotimes (i (length left))
        (when (eq (svref left i) (svref right i)) (incf matches))))))

(defun string-bench-empty-tables (count passes)
  (let ((tables (make-array passes)))
    (dotimes (i passes tables)
      (setf (svref tables i) (make-hash-table :test 'equal :size count)))))

(defun string-bench-sample (operation keys peers table passes)
  ;; Each loop has a direct call to its operation. Allocate insertion targets
  ;; before the timer, including for the warmup and calibration calls.
  (let* ((targets (when (eq operation :insert)
                    (string-bench-empty-tables (length keys) passes)))
         (start (get-internal-real-time))
         (result (ecase operation
                   (:insert (string-bench-insert keys targets))
                   (:lookup (string-bench-lookup peers table passes))
                   (:sxhash (string-bench-sxhash keys passes))
                   (:bounded (string-bench-bounded keys passes))
                   (:equal (string-bench-equal keys peers passes))
                   (:eq-floor (string-bench-eq-floor keys peers passes))))
         (elapsed (- (get-internal-real-time) start)))
    (when targets
      (dotimes (i passes)
        (assert (= (hash-table-count (svref targets i)) (length keys)))))
    (values elapsed result)))

(defun string-bench-case (operation keys peers table size pattern kind samples goal-seconds)
  (let* ((count (length keys))
         (expected (ecase operation
                     (:insert count)
                     (:lookup (if (eq kind :miss) (- count) (floor (* count (1- count)) 2)))
                     (:equal (if (member kind '(:identity :copy :displaced)) count 0))
                     (:eq-floor (if (eq kind :identity) count 0))
                     (:sxhash (string-bench-sxhash keys 1))
                     (:bounded (string-bench-bounded keys 1))))
         (target (ceiling (* internal-time-units-per-second goal-seconds)))
         (passes 1))
    (loop
      (multiple-value-bind (ticks result) (string-bench-sample operation keys peers table passes)
        (assert (= result (if (member operation '(:sxhash :bounded))
                              (if (oddp passes) expected 0) (* passes expected))))
        (when (or (>= ticks target)
                  ;; Cap memory retained for one batch of preallocated tables.
                  (and (eq operation :insert) (>= (* passes count) 131072)))
          (return))
        (setf passes (* 2 passes))))
    (dotimes (sample samples)
      (multiple-value-bind (ticks result) (string-bench-sample operation keys peers table passes)
        (assert (= result (if (member operation '(:sxhash :bounded))
                              (if (oddp passes) expected 0) (* passes expected))))
        (format t "~&STRING|~a|~a|~a|~d|~d|~d|~d|~d|~d|~s~%"
                operation pattern kind size count sample passes ticks internal-time-units-per-second result)))))

(defun string-bench-matrix (size count pattern &key (samples 3) (goal-seconds 1/50)
                                                    (mode :all))
  (let* ((keys (string-bench-keys size count pattern))
         (table (make-hash-table :test 'equal :size count)))
    (string-bench-insert keys (vector table))
    (assert (= (hash-table-count table) count))
    (format t "~&HASHES|~a|~d|~d|~d|~d~%" pattern size count
            (string-bench-dispersion keys #'sxhash)
            (string-bench-dispersion keys #'string-bench-bounded-hash))
    (when (member mode '(:all :table))
      (dolist (op '(:insert :sxhash :bounded))
        (string-bench-case op keys nil table size pattern :keys samples goal-seconds))
      (dolist (kind '(:identity :copy :miss))
        (let ((peers (string-bench-comparands keys (if (eq kind :miss) :middle kind))))
          (string-bench-case :lookup keys peers table size pattern kind samples goal-seconds))))
    (when (member mode '(:all :equal))
      (dolist (kind '(:identity :copy :first :middle :last :shorter :displaced))
        (let ((peers (string-bench-comparands keys kind)))
          (string-bench-case :equal keys peers table size pattern kind samples goal-seconds)
          (when (member kind '(:identity :copy))
            (string-bench-case :eq-floor keys peers table size pattern kind samples goal-seconds)))))
    t))
