(in-package :cl-user)

(defun check-sequence-checkpoints (operation)
  (let* ((size 32769)
         (last (1- size))
         (owner (miricl-threads:current-thread))
         (initial (case operation (:nstring-upcase #\f) (:equalp (code-char 233)) (otherwise #\_)))
         (old (make-string size :initial-element initial))
         (next (make-string size :initial-element initial))
         (source (make-string size :initial-element
                              (case operation (:equalp (code-char 201)) ((:mismatch :search-list) initial) (otherwise #\F))))
         (view (make-array size :element-type 'character :adjustable t :displaced-to old))
         (pattern (make-array 2 :element-type 'character :adjustable t :displaced-to "??"))
         (list-pattern (list #\x #\? #\! #\z))
         (bag (make-array 1 :element-type 'character :adjustable t :displaced-to "_"))
         (spine (when (member operation '(:list-length :member :getf))
                  (make-list (1+ size) :initial-element :item)))
         (read-only (member operation '(:search :search-pattern :search-list :equalp :mismatch :string-left-trim
                                        :reverse :list-length :member :getf)))
         (phase :pending) (ready nil) (queued nil) (delivered nil) (untouched nil)
         (peer
           (miricl-threads:make-thread
            (lambda ()
              (setq ready t)
              (loop until (eq phase :done) do
                (when (and (eq phase :running) (not queued)
                           (or read-only (char/= (char old 0) (char old last))))
                  (setq queued t)
                  ;; A read-only scan has no visible partial writes. Let it
                  ;; run through several slices before queuing the interrupt.
                  (when (and read-only (not (eq operation :search)))
                    (dotimes (i 3) (miricl-threads:thread-yield)))
                  (miricl-threads:interrupt-thread owner
                    (lambda ()
                      (when (eq phase :running)
                        (setq delivered t)
                        (case operation
                          (:search nil)
                          (:search-pattern (adjust-array pattern 2 :displaced-to "F!"))
                          (:search-list (setf (second list-pattern) #\F))
                          (:equalp (throw 'interrupted :unicode-scan))
                          (:mismatch (adjust-array view size :displaced-to next))
                          (:string-left-trim (adjust-array bag 1 :displaced-to "!"))
                          (:reverse (adjust-array view size :displaced-to next))
                          ((:list-length :member :getf) (throw 'interrupted :spine))
                          ;; Observe a partial write in either direction. A
                          ;; later store must resolve the new displacement.
                          (otherwise
                           (setq untouched (if (char= (char old 0) initial) 0 last))
                           (assert (char= initial (char old untouched)))
                           (adjust-array view size :displaced-to next)))))))
                (miricl-threads:thread-yield))))))
    (loop until ready do (miricl-threads:thread-yield))
    (when (eq operation :search-pattern) (setf (char source last) #\!))
    ;; Before the mutation neither pair matches. Returning the second
    ;; requires consuming the first while the old anchor was still live.
    (when (eq operation :search-list)
      (setf (char source 0) #\F (char source 1) #\!
            (char source (1- last)) #\F (char source last) #\!))
    (when (eq operation :mismatch) (setf (char next last) #\!))
    (when (eq operation :reverse) (fill next #\R))
    (let ((result (catch 'interrupted
                    (setq phase :running)
                    (ecase operation
                      (:fill (fill view #\F))
                      (:replace (replace view source))
                      (:nstring-upcase (nstring-upcase view))
                      (:mismatch (mismatch view source))
                      (:equalp (equalp old source))
                      (:search (search "xxxd" source))
                      (:search-list (search list-pattern source :start1 1 :end1 3))
                      (:string-left-trim (string-left-trim bag view))
                      (:reverse (reverse view))
                      (:list-length (list-length spine))
                      (:member (member :missing spine :test #'eq))
                      (:getf (getf spine :missing))
                      (:search-pattern (search pattern source))))))
      (setq phase :done)
      (miricl-threads:join-thread peer)
      (and queued delivered
           (case operation
             (:search (null result))
             (:search-pattern (eql result (1- last)))
             (:search-list (and (eql (second list-pattern) #\F) (eql result (1- last))))
             (:equalp (eq result :unicode-scan))
             (:mismatch (eql result last))
             (:string-left-trim (< 0 (length result) size))
             (:reverse (and (= size (length result)) (find initial result) (find #\R result) t))
             ((:list-length :member :getf) (eq result :spine))
             (otherwise (and (eq result view) (char= initial (char old untouched))
                             (char= #\F (char next untouched)))))))))

(defun checkpoint-float-sum (array)
  (declare (type (vector double-float) array))
  (let ((sum 0d0))
    (dotimes (i (length array) sum)
      (incf sum (aref array i)))))

(defun checkpoint-code-sum (array)
  (let ((sum 0))
    (dotimes (i (length array) (values sum i))
      (incf sum (char-code (aref array i))))))

(defun checkpoint-row-copy (source destination n)
  (dotimes (i n n)
    (setf (aref destination 1 i) (1+ (aref source i)))))

(defun checkpoint-reference-loop (n x a b)
  (dotimes (i n)
    (setq x (if (eq x a) b a)))
  (values x n))

(defun check-runtime-kernel-checkpoints (operation)
  (labels ((observe (work peer-step)
             (let* ((phase :starting) (ready nil)
                    (peer (miricl-threads:make-thread
                           (lambda ()
                             (setf ready t)
                             (loop until (eq phase :done) do
                               (when (eq phase :running) (funcall peer-step))
                               (miricl-threads:thread-yield))))))
               (unwind-protect
                    (progn
                      (loop until ready do (miricl-threads:thread-yield))
                      (setf phase :running)
                      (funcall work))
                 (setf phase :done)
                 (miricl-threads:join-thread peer))))
           (interrupt-during (work callback)
             (let ((owner (miricl-threads:current-thread)) (slices 0))
               (observe work (lambda ()
                               (when (= (incf slices) 4)
                                 (miricl-threads:interrupt-thread owner callback))))))
           (interrupted-p (work)
             (let ((active t))
               (eq :interrupted
                   (catch 'kernel-interrupt
                     (interrupt-during (lambda () (funcall work) (setf active nil))
                                       (lambda () (when active (throw 'kernel-interrupt :interrupted))))
                     :returned)))))
    (ecase operation
      (:row-copy
       ;; A resumed store needs both the new stride and the new offset.
       (let* ((n 32769) (width (+ n 3)) (start (+ width 2))
              (type '(unsigned-byte 14))
              (source (make-array n :element-type type :initial-element 2))
              (old (make-array (* 2 n) :element-type type :initial-element 0))
              (next (make-array (+ start width) :element-type type :initial-element 0))
              (view (make-array (list 2 n) :element-type type :adjustable t :displaced-to old))
              (result (interrupt-during
                        (lambda () (checkpoint-row-copy source view n))
                        (lambda ()
                          (adjust-array view (list 2 width) :displaced-to next
                                        :displaced-index-offset 2))))
              (split (position 0 old :start n)))
         (and (= result n) (eq (array-displacement view) next)
              split (< n split (* 2 n))
              (= (- split n) (count 3 old) (count 3 old :start n :end split))
              (= (- (* 2 n) split) (count 3 next)
                 (count 3 next :start (+ start (- split n)) :end (+ start n))))))
      (:reference-loop
       ;; A loop over private references still has to service interruptions.
       (let ((a (list :a)) (b (list :b)))
         (and (interrupted-p (lambda () (checkpoint-reference-loop 65537 a a b)))
              (multiple-value-bind (x n) (checkpoint-reference-loop 2051 a a b)
                (and (eq x b) (= n 2051))))))
      (:reduce-list
       ;; Check both transfer and resumption. An even number of identical
       ;; pairs cancels on each side of the middle element in the right fold.
       (let* ((half 16384) (size (1+ (* 2 half)))
              (items (make-list size :initial-element 1))
              (delivered nil))
         (setf (nth half items) 1/2)
         (and (interrupted-p (lambda () (reduce #'+ items)))
              (equal (multiple-value-list
                       (interrupt-during
                         (lambda () (reduce #'- items :key #'1+ :from-end t :initial-value 3))
                         (lambda () (setf delivered t) (values :ignored :extra))))
                     (list (- (1+ 1/2) 3)))
              delivered
              (= (reduce #'+ items :key #'1+ :initial-value 3) (+ (* 2 size) 5/2)))))
      (:count-predicate
       ;; The new backing needs checked arithmetic at the last element.
       ;; Replaying the prefix would encounter a non-number at the first.
       (let* ((size 32769)
              (old (make-array size :initial-element 7))
              (next (make-array (1+ size) :initial-element 7))
              (view (make-array size :adjustable t :displaced-to old)))
         (setf (aref next 1) :replayed (aref next size) -1/2)
         (let ((answer (multiple-value-list
                         (interrupt-during
                           (lambda () (count-if #'plusp view))
                           (lambda ()
                             (adjust-array view size :displaced-to next :displaced-index-offset 1)
                             (values :ignored :extra))))))
           (and (eq (array-displacement view) next)
                (equal answer (list (1- size)))))))
      ((:float-sum :code-sum)
       ;; Only a switch during the reduction can produce a partial sum.
       (let* ((size 32769)
              (codes (eq operation :code-sum))
              (type (if codes 'character 'double-float))
              (old (make-array size :element-type type :initial-element (if codes (code-char 0) 0d0)))
              (next (make-array (1+ size) :element-type type :initial-element (if codes (code-char 1) 1d0)))
              (view (make-array size :element-type type :adjustable t :displaced-to old)))
         (multiple-value-bind (sum count)
             (interrupt-during
               (lambda () (if codes (checkpoint-code-sum view) (checkpoint-float-sum view)))
               (lambda ()
                 (adjust-array view size :displaced-to next :displaced-index-offset 1)
                 (values :ignored :extra)))
           (and (eq (array-displacement view) next) (< 0 sum size)
                (if codes (= count size) (null count))))))
      (:wide-product
       (let* ((x (1- (ash 1 524289))) (y (- x 2)))
         (interrupted-p (lambda () (when (minusp (* x y)) (error "Negative product."))))))
      (:bit-and
       (let* ((length (ash 1 24)) (a (make-array length :element-type 'bit :initial-element 1))
              (b (make-array length :element-type 'bit :initial-element 0)))
         (interrupted-p (lambda () (bit-and a b t)))))
      (:read-line
       (with-open-file (stream "/kernel-checkpoints.txt" :direction :input)
         (let ((suffix (- (file-length stream) 4)) (seek nil))
           (multiple-value-bind (line missing-newline)
               (observe (lambda () (read-line stream))
                        (lambda ()
                          (when (and (null seek) (< 0 (file-position stream) suffix))
                            (setf seek (file-position stream))
                            (assert (file-position stream suffix)))))
             (and seek (not missing-newline) (= (length line) (+ 3 seek))
                  (string= line "END" :start1 seek)))))))))
