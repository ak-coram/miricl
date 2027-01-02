(progn

(defun hash-custom-audit-test (left right)
  (eql (mod left 10) (mod right 10)))

(defun hash-custom-audit-code (key)
  (values (+ (ash (mod key 10) 35) 1) :ignored))

(let ((one (make-hash-table :test 'hash-custom-audit-test :hash-function 'hash-custom-audit-code))
      (two (make-hash-table :test #'hash-custom-audit-test
                           :hash-function (lambda (key) (declare (ignore key)) 0))))
  (assert (eq (hash-table-test one) 'hash-custom-audit-test))
  (assert (eq (hash-table-test two) #'hash-custom-audit-test))
  (setf (gethash 11 one) nil (gethash 21 two) nil)
  (assert (equal (multiple-value-list (gethash 1 one :missing)) '(nil t)))
  (assert (equal (multiple-value-list (gethash 4 one :missing)) '(:missing nil)))
  (assert (equalp one two))
  (assert (remhash 31 one))
  (assert (not (equalp one two))))

(let* ((calls 0) (key (list :key))
       (test (lambda (left right) (incf calls) (values (eq left right) :discard)))
       (table (make-hash-table :test test :hash-function
                               (lambda (key) (declare (ignore key)) most-positive-fixnum))))
  (setf (gethash key table) :hit)
  (assert (eq (gethash key table) :hit))
  (assert (plusp calls))
  (assert (eq (hash-table-test (make-hash-table :test #'equal :hash-function (constantly 0))) 'equal)))

(dolist (bad (list (lambda (key) (declare (ignore key)) (values))
                   (constantly -1) (constantly (1+ most-positive-fixnum))
                   (constantly "bad")))
  (let ((table (make-hash-table :hash-function bad)))
    (assert (handler-case (progn (gethash :key table) nil) (type-error () t)))
    (assert (= (hash-table-count table) 0))))

(let ((table nil) (mutate nil) (ran nil))
  (setf table (make-hash-table :test
                (lambda (left right)
                  (if mutate
                      (progn
                        (setq mutate nil ran t)
                        (clrhash table)
                        (setf (gethash left table) :inserted)
                        nil)
                      (eq left right)))
                :hash-function (constantly 0)))
  (setf (gethash :old table) :original)
  (setq mutate t)
  (assert (eq (gethash :new table :miss) :inserted))
  (assert ran)
  (assert (= (hash-table-count table) 1)))

(let ((table nil) (mutate nil))
  (setf table (make-hash-table :hash-function
                 (lambda (key)
                   (when mutate
                     (setq mutate nil)
                     (clrhash table)
                     (setf (gethash key table) :inserted))
                   0)))
  (setf (gethash :key table) :old)
  (setq mutate t)
  (assert (eq (gethash :key table) :inserted)))

(let ((table (make-hash-table :hash-function (lambda (key) (throw 'hash-custom-exit key)))))
  (assert (eq (catch 'hash-custom-exit (setf (gethash :exit table) t)) :exit))
  (assert (zerop (hash-table-count table))))

(let* ((left nil) (mutate nil) (ran nil)
       (test (lambda (a b)
               (when mutate
                 (setf mutate nil ran t)
                 (clrhash left))
               (eql a b)))
       (right (make-hash-table :test test :hash-function (constantly 0))))
  (setf left (make-hash-table :test test :hash-function (constantly 1)))
  (setf (gethash :key left) :value (gethash :key right) :value mutate t)
  (assert (not (equalp left right)))
  (assert ran))

(defun custom-named-mod-10 (left right)
  (= (mod left 10) (mod right 10)))

(defun custom-named-mod-5 (left right)
  (= (mod left 5) (mod right 5)))

(defun custom-named-code-10 (value) (mod value 10))
(defun custom-named-code-5 (value) (mod value 5))

(miricl-core:define-hash-table-test 'custom-named 'custom-named-mod-10 'custom-named-code-10)
(let ((old (make-hash-table :test 'custom-named))
      (override (make-hash-table :test 'custom-named :hash-function (constantly 0))))
  (assert (eq (hash-table-test old) 'custom-named))
  (setf (gethash 3 old) :value (gethash 13 override) :value)
  (assert (equalp old override))
  (miricl-core:define-hash-table-test 'custom-named 'custom-named-mod-5 'custom-named-code-5)
  (let ((new (make-hash-table :test 'custom-named)))
    (setf (gethash 3 new) :value)
    (assert (eq (gethash 8 new) :value))
    (assert (null (gethash 8 old)))
    (assert (not (equalp old new)))))

(miricl-core:define-hash-table-test 'custom-named-standard 'eql 'identity)
(let ((named (make-hash-table :test 'custom-named-standard))
      (default (make-hash-table :test 'eql)))
  (assert (eq (hash-table-test named) 'custom-named-standard))
  (setf (gethash 3 named) :value (gethash 3 default) :value)
  (assert (equalp named default)))

(assert (handler-case (progn (make-hash-table :test 'custom-named :hash-function nil) nil)
          (error () t)))
(assert (handler-case (progn (make-hash-table :test 'custom-named-mod-10) nil)
          (error () t)))

(when (miricl-js:available-p)
  (assert (eq (gethash 4 (miricl-js:make-weak-hash-table :weakness nil
                           :hash-function 'hash-custom-audit-code) :absent)
              :absent))
  (assert (handler-case
              (progn (miricl-js:make-weak-hash-table :weakness :key :hash-function 'identity) nil)
            (error () t)))
  (assert (eq (miricl-js:hash-table-weakness (miricl-js:make-weak-hash-table :weakness :key))
              :key))
  ;; A weak EQUALP key comparison reaches an ordinary table's custom predicate.
  (dolist (weakness '(:key :value))
    (let* ((weak (miricl-js:make-weak-hash-table :weakness weakness :test 'equalp))
           (first nil) (second nil) (mutate nil) (ran nil)
           (predicate (lambda (left right)
                        (when mutate
                          (setf mutate nil ran t)
                          (clrhash weak)
                          (setf (gethash first weak) :replacement))
                        (eql left right))))
      (setf first (make-hash-table :test predicate :hash-function 'identity)
            second (make-hash-table :test predicate :hash-function 'identity))
      (setf (gethash 1 first) :value (gethash 1 second) :value)
      (setf (gethash second weak) :stale)
      (setf mutate t)
      (assert (eq (gethash first weak) :replacement))
      (assert ran)
      (assert (eq (gethash second weak) :replacement)))))

(defparameter *hash-custom-native-caller*
  '(lambda (table)
     (setf (gethash 7 table) nil)
     (list (gethash 7 table :missing)
           (multiple-value-list (gethash 7 table :missing))
           (multiple-value-list (gethash 8 table :missing)))))

;; The hash callback adapter discards ordinary extra values, but a transfer
;; must keep its own complete value group and unwind the callback's bindings.
(defvar *hash-custom-scope* :outer)
(defparameter *hash-custom-throwing-callback*
  '(lambda (key)
     (let ((*hash-custom-scope* :inside))
       (throw 'hash-custom-result (values key nil *hash-custom-scope* :fourth)))))
(defun hash-custom-native-exit (callback)
  (let ((table (make-hash-table :hash-function callback)))
    (and (equal (multiple-value-list (catch 'hash-custom-result
                                       (setf (gethash :key table) :value)))
                '(:key nil :inside :fourth))
         (eq *hash-custom-scope* :outer)
         (zerop (hash-table-count table)))))

:hash-custom-ok)
