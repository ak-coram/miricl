;; Owned LIST construction preserves operand order. The predicate sees only
;; elements and stops at its first primary success. Caller-owned and multiple
;; spines require checked traversal even for an inlined callback.
(let ((search
        (compile-native '(lambda (record)
          (some (lambda (x) (funcall record x) (values (and x :found) :extra))
                (list (progn (funcall record :first) nil)
                      (progn (funcall record :second) :match)
                      (progn (funcall record :third) :suffix))))))
      (mapping
        (compile-native '(lambda (function xs) (mapcar function xs))))
      (pairing
        (compile-native '(lambda (xs ys) (mapcar #'list xs ys))))
      (select
        (compile-native '(lambda (xs)
          (let ((item :outer) (seen nil))
            (declare (special item))
            (values (multiple-value-list
                      (some (lambda (item)
                              (declare (optimize (safety 3)))
                              "Observe the dynamic binding."
                              (declare (special item))
                              (push (symbol-value 'item) seen)
                              (values item :ignored))
                            xs))
                    (symbol-value 'item) seen)))))
      (shared
        (compile-native '(lambda (xs observe)
          (let ((seen nil))
            (funcall observe (lambda () seen))
            (mapc (lambda (x) (push x seen) (funcall observe nil)) xs)))))
      (first-external
        (compile-native '(lambda (packages)
          (with-package-iterator (next packages :external) (next)))))
      (pieces
        (compile-native '(lambda (xs)
          (loop repeat 1 append (list* xs) append (cons :fixed xs) collect :done))))
      (join
        (compile-native '(lambda (xs) (loop for x in xs nconc x))))
      (tails
        (compile-native '(lambda (xs)
          (loop for (head) on xs collect head into seen
                finally (return (values seen :finished))))))
      (product
        (compile-native '(lambda (xs accumulator)
          (loop for tail on xs do (setq accumulator (* accumulator (car tail))))
          (values accumulator :finished))))
      (below
        (compile-native '(lambda (xs limit)
          (every (lambda (item) (< item limit)) xs))))
      (hit
        (compile-native '(lambda (xs limit)
          (some (lambda (item) (<= limit item)) xs))))
      (translate
        (compile-native '(lambda (xs offset)
          (maplist (lambda (tail) (- offset (car tail))) xs))))
      (total
        (compile-native '(lambda (xs accumulator)
          (mapl (lambda (tail) (incf accumulator (car tail))) xs)
          accumulator)))
      (mutate
        (compile-native '(lambda (cell)
          (mapcar (lambda (x) (incf (car x))) (list cell cell)))))
      (discard
        (compile-native '(lambda (cell)
          (progn (mapcar (lambda (x) (incf (car x))) (list cell cell))
                 (car cell)))))
      (interrupt
        (compile-native '(lambda (arm)
          (let ((delivered nil))
            (some (lambda (x) (and delivered x))
                  (list (progn (funcall arm (lambda () (setq delivered t))) :ready)))))))
      (seen nil) (armed nil) (xs (list 1 2)) (bad (list :cl)))
  (setf (cdr bad) bad)
  (and (equal (multiple-value-list
                (funcall search (lambda (event) (push event seen))))
              '(:found))
       (equal (reverse seen) '(:first :second :third nil :match))
       (equal (funcall mutate (list 0)) '(1 2))
       (= (funcall discard (list 0)) 2)
       (eq :ready (funcall interrupt
                    (lambda (mark)
                      (setq armed t)
                      (miricl-threads:without-interrupts
                        (miricl-threads:interrupt-thread
                          (miricl-threads:current-thread) mark)))))
       armed
       ;; A documented callback still validates its complete declaration prefix.
       (handler-case
           (progn (compile-native '(lambda (xs)
                    (mapcar (lambda (x) (declare (ignorable x)) "Doc"
                              (declare (optimize (safety 4))) x) xs)))
                  nil)
         (compiler-input-error (c) (plusp (length (compiler-error-reason c)))))
       ;; The literal APPLY expansion converts the callback to LET bindings.
       (eq :bound (funcall (compile-native '(lambda (args)
                             (apply (lambda (item) (declare (ignorable item)) "Doc"
                                      (declare (special item)) (symbol-value 'item))
                                    args)))
                           '(:bound)))
       (equal (multiple-value-list (funcall select #(nil :hit :untouched)))
              '((:hit) :outer (:hit nil)))
       (equal (multiple-value-list (funcall select nil)) '((nil) :outer nil))
       ;; The sibling reads the very location updated by the one-use closure.
       (let ((reader nil) (history nil))
         (and (eq xs (funcall shared xs
                       (lambda (getter)
                         (if getter (setq reader getter) (push (funcall reader) history)))))
              (equal history '((2 1) (1)))
              (equal (funcall reader) '(2 1))))
       ;; A constructor can share the entire input or just its tail.
       (equal (funcall pieces xs) '(1 2 :fixed 1 2 :done))
       (equal xs '(1 2))
       ;; NIL terminates a dotted piece. A final link can close a cycle.
       (equal (funcall join (list (cons 1 :dot) nil)) '(1))
       (let ((cell (list 1)))
         (and (eq cell (funcall join (list cell cell))) (eq cell (cdr cell))))
       (equal (multiple-value-list (funcall tails '(1 2 . 99))) '((1 2) :finished))
       ;; The first two inputs fit i31 but their product is outside i32.
       ;; Subsequent iterations must keep its promoted magnitude and type.
       (equal (multiple-value-list (funcall product '(-1073741824 16 . end) -1073741824))
              (list (ash 1 64) :finished))
       (handler-case (progn (funcall product '(2 :bad) 1) nil) (type-error () t))
       (equal (multiple-value-list (funcall product '(1/2 4) 3)) '(6 :finished))
       ;; The first undecided visit can be a decisive ratio or an error.
       ;; The succeeding element is not observed after an early exit.
       (null (funcall below '(1 2 7/2 :bad) 3))
       (let ((result (multiple-value-list (funcall hit #(1 2 3 :bad) 3))))
         (and (car result) (null (cdr result))))
       (handler-case (progn (funcall hit '(1 2 :bad 4) 3) nil) (type-error () t))
       (equal (multiple-value-list (funcall hit #(1 2) 3)) '(nil))
       ;; A promoted result and a later ratio must keep all earlier
       ;; accumulator and collector updates, including operand order.
       (equal (funcall translate '(1 2 -1073741824 1/2 0) 3)
              '(2 1 1073741827 5/2 3))
       (= (funcall total '(1 2 1073741823 1/2 4) 3) 2147483667/2)
       (handler-case (progn (funcall translate '(1 2 :bad) 3) nil) (type-error () t))
       (equal (funcall translate '(1 2) 3) '(2 1))
       (handler-case (progn (funcall mapping #'identity bad) nil) (type-error () t))
       ;; An empty first list must not hide a malformed second input.
       (handler-case (progn (funcall pairing nil '(a . b)) nil) (type-error () t))
       (null (funcall pairing nil xs))
       ;; Reject malformed package lists, then reuse the same compiled iterator.
       (handler-case (progn (funcall first-external '(:cl . 3)) nil) (type-error () t))
       (handler-case (progn (funcall first-external bad) nil) (type-error () t))
       (multiple-value-bind (found item status owner) (funcall first-external '(:cl))
         (and found (symbolp item) (eq status :external) (eq owner (find-package :cl))))
       ;; Traversal results after a callback rewires a cdr are unspecified.
       ;; The runtime still bounds traversal or rejects the malformed spine.
       (let ((input (list 1 2)) (calls 0))
         (catch 'overrun
           (handler-case
               (funcall mapping (lambda (x)
                                  (incf calls)
                                  (when (> calls 2) (throw 'overrun nil))
                                  (rplacd input input)
                                  x)
                        input)
             (type-error () nil))
           (plusp calls)))
       (let ((copy (funcall mapping #'identity xs)))
         (setf (car copy) 99)
         (and (equal xs '(1 2)) (equal copy '(99 2))))))
