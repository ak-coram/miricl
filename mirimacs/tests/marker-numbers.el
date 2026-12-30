;;; Numeric marker arguments shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-marker-number-check (ok name)
  (unless ok (error "Marker number test failed: %s" name)))

(with-temp-buffer
  (insert "界abc")
  (let ((a (copy-marker 2)) (b (point-marker)) (empty (make-marker)))
    (mirimacs-marker-number-check
     (and (< 1 a b) (> b a 1) (<= 2 a b) (>= b 5 a) (= b 5 5.0) (/= a b)
          (car-less-than-car (list a) (list b))
          (not (eql a 2)) (not (numberp a)) (not (integerp b))
          (number-or-marker-p empty) (integer-or-marker-p empty)
          (eq (min b a) 2) (eq (max b) 5)) 'compare)
    (mirimacs-marker-number-check
     (equal (list (+ a) (- b) (1+ a) (1- b) (+ 1 a b) (- b a 1)
                  (* a 2 b) (/ b a) (/ 25 b a) (/ b a 2.0) (% b a) (mod -3 b)
                  (logand a b) (logior a b) (logxor 1 a b))
            '(2 -5 3 4 8 2 20 2 2 1.25 1 2 0 7 6)) 'arithmetic)
    (let ((args (list a b)))
      (mirimacs-marker-number-check
       (and (with-temp-buffer (= (apply #'+ args) 7))
            (eq (car args) a) (eq (cadr args) b)) 'apply)
      (goto-char 1)
      (insert "x")
      (mirimacs-marker-number-check
       (and (= a 3) (= b 6) (= (apply #'+ args) 9)) 'relocated))
    (mirimacs-marker-number-check
     (and (< empty) (not (< b a empty)) (not (= a b empty))
          (condition-case err (progn (< a empty) nil) (error (eq (car err) 'error)))
          (condition-case err (progn (+ empty 1) nil) (error (eq (car err) 'error)))
          (condition-case err (progn (max empty) nil) (error (eq (car err) 'error)))
          (condition-case err (progn (< a 'bad) nil)
            (wrong-type-argument (eq (cadr err) 'number-or-marker-p)))
          (condition-case err (progn (% b 1.5) nil)
            (wrong-type-argument (eq (cadr err) 'integer-or-marker-p)))
          (condition-case nil (progn (floor b) nil) (wrong-type-argument t))
          (= (set-marker empty 2) 2) (= (+ empty a) 5)) 'errors-and-recovery)))

(let ((marker (make-marker)))
  (with-temp-buffer
    (insert "one")
    (set-marker marker 3)
    (mirimacs-marker-number-check (= (marker-last-position marker) 3) 'live-position)
    (set-marker marker nil)
    (mirimacs-marker-number-check (= (marker-last-position marker) 3) 'detached-position)
    (set-marker marker 4)
    (goto-char 1)
    (insert "界"))
  (mirimacs-marker-number-check
   (and (null (marker-buffer marker)) (null (marker-position marker))
        (= (marker-last-position marker) 5))
   'last-position))

(with-temp-buffer
  (insert "xy")
  (let ((m (copy-marker 2)) (n (point-marker)) (empty (make-marker)))
    (unless (and (value< empty m) (value< m n)
                 (not (value< n m)) (not (value< empty (make-marker)))
                 (equal (sort (list n m empty)) (list empty m n)))
      (error "Marker ordering lost buffer or position information"))))

'marker-numbers-ok
