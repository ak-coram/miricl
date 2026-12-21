(loop for n from 1 to 5
      do (format t "~D squared is ~D~%" n (* n n))
      collect (* n n))
