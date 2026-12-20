(in-package :cl-user)

(defvar *join-value* :outside)

(defun check-native-dynamic-joins ()
  ;; GO leaves the inner extent. Both the ordinary exit and the callback's
  ;; captured exit must see the latest value of the outer binding at the join.
  ;; Only an exit through the callback can observe SAVED before the reset.
  (let ((run (miricl-compiler:compile-native
               '(lambda (observe stop)
                  (let ((*join-value* 100) (i 0) (saved nil))
                    (values
                      (block done
                        (tagbody
                         again
                           (funcall observe nil)
                           (incf i)
                           (let ((*join-value* i))
                             (when (oddp i) (funcall observe nil))
                             (when (= i stop)
                               (setq saved i)
                               (funcall observe (lambda () (return-from done *join-value*))))
                             (setq saved nil)
                             (when (< i 3) (go again))))
                        :normal)
                      *join-value* saved)))))
        (events nil))
    (flet ((observe (escape)
             (push *join-value* events)
             (incf *join-value* 10)
             (when escape (funcall escape))))
      (and (equal (multiple-value-list (funcall run #'observe 3)) '(23 130 3))
           (equal (multiple-value-list (funcall run #'observe 0)) '(:normal 130 nil))
           (equal (reverse events) '(100 1 110 120 3 13 100 1 110 120 3))
           (eq *join-value* :outside)))))
