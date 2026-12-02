;; A successful accessor certifies the observed cell on normal return.
;; A callback may mutate a slot or install a different cell in its binding.
(let ((read-pair
        (miricl-compiler:compile-native '(lambda (cell visit)
          (when cell
            (let ((head (car cell)))
              (funcall visit cell)
              (values head nil (cdr cell)))))))
      (rebind
        (miricl-compiler:compile-native '(lambda (cell visit)
          (when cell
            (let ((tail (rest cell)))
              (funcall visit (lambda (replacement) (setq cell replacement)))
              (values tail (first cell)))))))
      (join
        (miricl-compiler:compile-native '(lambda (cell replacement bypass)
          (when cell
            (if bypass (setq cell replacement) (car cell))
            (cdr cell)))))
      (cell (cons :old :tail))
      (visits 0))
  (flet ((bad-read-p (thunk datum)
           (handler-case (progn (funcall thunk) nil)
             (type-error (condition) (eql (type-error-datum condition) datum)))))
    (and (equal (multiple-value-list
                  (funcall read-pair cell
                    (lambda (alias)
                      (incf visits)
                      (rplacd alias :changed)
                      (values :ignored 2 3))))
                '(:old nil :changed))
         (= visits 1)
         (bad-read-p (lambda () (funcall read-pair :atom (lambda (x) (incf visits)))) :atom)
         (= visits 1)
         (equal (multiple-value-list
                  (funcall rebind cell
                    (lambda (replace) (funcall replace (cons :new :other)))))
                '(:changed :new))
         (bad-read-p (lambda () (funcall rebind cell
                                  (lambda (replace) (funcall replace 42)))) 42)
         (bad-read-p (lambda () (funcall join cell :bypass t)) :bypass)
         (bad-read-p (lambda () (funcall join :first nil nil)) :first)
         (null (funcall join cell nil t))
         (eq (funcall join cell nil nil) :changed))))
