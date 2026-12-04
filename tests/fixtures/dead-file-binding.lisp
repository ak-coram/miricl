(defun soundness-file-block-entry () t)
(locally
  (declare (optimize (debug 3)))
  (let ()
    (block done
      (return-from done 7)
      (multiple-value-bind (x x) 0 x))))
