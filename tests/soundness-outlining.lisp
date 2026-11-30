;; Compare executable modules with the search enabled and disabled. A
;; repeated callback sequence gives eligible bodies a common outline while
;; their distinct secondary results prevent whole-body sharing.
(dolist (policy '(:default :maximum :mixed :payload) t)
  (let* ((*outlining-compiler-payload* (eq policy :payload))
         (definitions
           (loop for index below 12
                 for space = (case policy (:maximum 3) (:mixed (if (oddp index) 2 3)))
                 collect
                   `(defun ,(intern (format nil "SOUNDNESS-OUTLINE-~D" index)) (x f)
                      (declare (optimize (speed 1) (debug 0) ,@(when space `((space ,space)))))
                      (let* ((a (funcall f x x x x x x))
                             (b (funcall f a a a a a a))
                             (c (funcall f b b b b b b)))
                        (values c ,index)))))
         (plain (let ((*native-outlining-budget* 0))
                  (nth-value 1 (compile-native-module definitions :inline nil)))))
    (multiple-value-bind (entries bytes) (compile-native-module definitions :inline nil)
      (assert (eq (equalp plain bytes) (eq policy :default)))
      (loop for (nil . function) in entries for index from 0 do
        (assert (equal (multiple-value-list (funcall function 1 #'+)) (list 216 index)))))))
