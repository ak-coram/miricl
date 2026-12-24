(compile-native
  '(lambda (source target n)
     (dotimes (i n target)
       (setf (svref target (- n i 1)) (svref source i)))))
