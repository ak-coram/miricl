;;; -*- lexical-binding: t; -*-

(define-error 'sold-out "Too few seats left")

(defun reserve (available requested)
  (if (> requested available)
      (signal 'sold-out (list (- requested available)))
    (list 'remaining (- available requested))))

(mapcar (lambda (seats)
          (condition-case problem
              (reserve 6 seats)
            (sold-out (list 'short (cadr problem)))))
        [2 9 6])
