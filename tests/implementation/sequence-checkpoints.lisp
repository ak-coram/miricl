(in-package :cl-user)

(defun check-sequence-checkpoints (operation)
  (let* ((size 32769)
         (last (1- size))
         (owner (miricl-threads:current-thread))
         (initial (case operation (:nstring-upcase #\f) (:equalp (code-char 233)) (otherwise #\_)))
         (old (make-string size :initial-element initial))
         (next (make-string size :initial-element initial))
         (source (make-string size :initial-element
                              (case operation (:equalp (code-char 201)) (:mismatch initial) (otherwise #\F))))
         (view (make-array size :element-type 'character :adjustable t :displaced-to old))
         (pattern (make-array 2 :element-type 'character :adjustable t :displaced-to "??"))
         (bag (make-array 1 :element-type 'character :adjustable t :displaced-to "_"))
         (spine (when (member operation '(:list-length :member :getf))
                  (make-list (1+ size) :initial-element :item)))
         (read-only (member operation '(:search :search-pattern :equalp :mismatch :string-left-trim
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
             (:equalp (eq result :unicode-scan))
             (:mismatch (eql result last))
             (:string-left-trim (< 0 (length result) size))
             (:reverse (and (= size (length result)) (find initial result) (find #\R result) t))
             ((:list-length :member :getf) (eq result :spine))
             (otherwise (and (eq result view) (char= initial (char old untouched))
                             (char= #\F (char next untouched)))))))))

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
           (interrupted-p (work)
             (let ((owner (miricl-threads:current-thread)) (slices 0) (active t))
               (eq :interrupted
                   (catch 'kernel-interrupt
                     (observe (lambda ()
                                (funcall work)
                                (setf active nil))
                              (lambda ()
                                (when (= (incf slices) 4)
                                  (miricl-threads:interrupt-thread
                                   owner (lambda ()
                                           (when active
                                             (throw 'kernel-interrupt :interrupted)))))))
                     :returned)))))
    (ecase operation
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
