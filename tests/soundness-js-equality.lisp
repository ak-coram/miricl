;; A false comparison returns one NIL even beside a two-value exit.
(let* ((bridge (miricl-compiler::compiler-primitive 10 1 "%%JAVASCRIPT"))
       (same (miricl-compiler:compile-native
              `(lambda (a b) (,bridge 60 a b nil))))
       (joined (miricl-compiler:compile-native
                `(lambda (a b both)
                   (multiple-value-list
                    (if both (values a b) (,bridge 60 a b nil))))))
       (object (js:global "Math")))
  (flet ((check-pair (a b result)
           (let ((expected (list result)))
             (and (equal (multiple-value-list (funcall same a b)) expected)
                  (equal (funcall joined a b nil) expected)))))
    (and (equal (funcall joined :left :right t) '(:left :right))
         (check-pair nil nil t)
         (check-pair nil :other nil)
         (check-pair object (js:global "Math") t)
         (check-pair object (js:global "JSON") nil)
         (check-pair object :other nil))))
