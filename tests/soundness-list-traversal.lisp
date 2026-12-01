;; Owned LIST construction preserves operand order. The predicate sees only
;; elements and stops at its first primary success. Caller-owned and multiple
;; spines continue through the validated runtime mapper.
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
      (seen nil) (armed nil) (xs (list 1 2)) (bad (list :cycle)))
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
       (equal (funcall pairing xs '(a)) '((1 a)))
       (null (funcall pairing nil xs))
       (handler-case (progn (funcall mapping #'identity bad) nil) (type-error () t))
       (handler-case (progn (funcall pairing nil '(a . b)) nil) (type-error () t))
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
