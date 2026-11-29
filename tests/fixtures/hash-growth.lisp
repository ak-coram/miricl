(in-package #:cl-user)

(defvar *hash-growth-table* nil)

(defun hash-growth-collision (key)
  (declare (ignore key))
  0)

(defun hash-growth-setup (count &optional (predicate 'eql))
  (setf *hash-growth-table*
        (make-hash-table :test predicate :size 96 :hash-function 'hash-growth-collision))
  (dotimes (key count)
    (setf (gethash key *hash-growth-table*) key))
  (values))

(defun hash-growth-default-setup (count)
  (setf *hash-growth-table* (make-hash-table))
  (hash-growth-resume count))

(defun hash-growth-table-object ()
  *hash-growth-table*)

(defun hash-growth-check (count)
  (assert (= (hash-table-count *hash-growth-table*) count))
  (let ((seen (make-array count :initial-element nil)))
    (maphash (lambda (key value)
               (assert (and (integerp key) (<= 0 key) (< key count)
                            (eql key value) (not (svref seen key))))
               (setf (svref seen key) t))
             *hash-growth-table*)
    (dotimes (key count)
      (assert (svref seen key))
      (assert (equal (multiple-value-list (gethash key *hash-growth-table* :missing))
                     (list key t)))))
  t)

(defun hash-growth-resume (count)
  (loop for key from (hash-table-count *hash-growth-table*) below count
        do (setf (gethash key *hash-growth-table*) key))
  (hash-growth-check count))

(defun hash-growth-iterator-edits ()
  (let* ((count (hash-table-count *hash-growth-table*))
         (seen (make-array count :initial-element nil))
         (kept 0))
    (with-hash-table-iterator (next *hash-growth-table*)
      (loop
        (multiple-value-bind (present key value) (next)
          (unless present (return))
          (assert (and (integerp key) (<= 0 key) (< key count)
                       (eql key value) (not (svref seen key))))
          (setf (svref seen key) t)
          (if (evenp key)
              (assert (remhash key *hash-growth-table*))
              (progn
                (setf (gethash key *hash-growth-table*) :changed)
                (incf kept))))))
    (assert (= kept (hash-table-count *hash-growth-table*)))
    (dotimes (key count)
      (assert (svref seen key))
      (assert (equal (multiple-value-list (gethash key *hash-growth-table* :missing))
                     (if (evenp key) '(:missing nil) '(:changed t))))))
  t)

(defun hash-growth-clear-and-reuse ()
  (clrhash *hash-growth-table*)
  (setf (gethash :reuse *hash-growth-table*) :new)
  (and (= (hash-table-count *hash-growth-table*) 1)
       (eq (gethash :reuse *hash-growth-table*) :new)
       (not (nth-value 1 (gethash 0 *hash-growth-table*)))))

(defvar *hash-growth-interrupt-armed* nil)
(defvar *hash-growth-interrupt-ran* nil)

(defun hash-growth-interrupt-test (left right)
  (when *hash-growth-interrupt-armed*
    (setf *hash-growth-interrupt-armed* nil)
    (miricl-threads:interrupt-thread
     (miricl-threads:current-thread)
     (lambda ()
       (assert (not *hash-growth-interrupt-ran*))
       (setf *hash-growth-interrupt-ran* t)
       (clrhash *hash-growth-table*)
       (setf (gethash left *hash-growth-table*) :replacement)))
    (miricl-threads:thread-yield))
  (eql left right))

(defun hash-growth-interrupt ()
  (setf *hash-growth-interrupt-armed* t
        *hash-growth-interrupt-ran* nil)
  (let ((result (multiple-value-list (gethash 80 *hash-growth-table* :missing))))
    (assert *hash-growth-interrupt-ran*)
    (assert (equal result '(:replacement t)))
    (assert (= (hash-table-count *hash-growth-table*) 1)))
  t)

(defparameter *hash-growth-native-caller*
  '(lambda (table)
     (let ((first (gethash 80 table :missing)))
       (setf (gethash 80 table) nil)
       (let ((updated (multiple-value-list (gethash 80 table :missing))))
         (assert (remhash 80 table))
         (list first updated (multiple-value-list (gethash 80 table :missing)))))))

(values)
