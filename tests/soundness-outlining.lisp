;; Compare executable modules with the search enabled and disabled. A
;; repeated callback sequence gives eligible bodies a common outline while
;; their distinct secondary results prevent whole-body sharing. Include
;; enough copies for the eligible half of the mixed module to pay for a helper.
(let ((maximum-saving nil))
  (dolist (policy '(:default :maximum :mixed :payload :large :fast :cheap :debug) t)
    (let* ((*outlining-compiler-payload* (eq policy :payload))
           (large (member policy '(:large :fast :cheap :debug)))
           (definitions
             (loop for index below (if large 80 24)
                   for space = (case policy (:maximum 3) (:mixed (if (oddp index) 2 3)))
                   collect
                     `(defun ,(intern (format nil "SOUNDNESS-OUTLINE-~D" index)) (x f)
                        (declare (optimize (speed ,(if (eq policy :fast) 3 1))
                                           (debug ,(if (eq policy :debug) 2 0))
                                           (compilation-speed ,(if (eq policy :cheap) 2 1))
                                           ,@(when space `((space ,space)))))
                        (let* ((a (funcall f x x x x x x))
                               (b (funcall f a a a a a a))
                               (c (funcall f b b b b b b)))
                          (values c ,index)))))
           (plain (let ((*native-outlining-budget* 0))
                    (nth-value 1 (compile-native-module definitions :inline nil)))))
      (multiple-value-bind (entries bytes) (compile-native-module definitions :inline nil)
        (let ((saving (- (length plain) (length bytes))))
          (case policy
            ((:default :fast :cheap :debug) (assert (equalp plain bytes)))
            (:maximum (assert (plusp saving)) (setq maximum-saving saving))
            (:mixed (assert (< 0 saving maximum-saving)))
            ((:payload :large) (assert (plusp saving)))))
        (loop for (nil . function) in entries for index from 0 do
          (assert (equal (multiple-value-list (funcall function 1 #'+)) (list 216 index))))))))
