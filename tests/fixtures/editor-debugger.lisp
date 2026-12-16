(in-package #:cl-user)
;; The Emacs test gives each editor its own function and cleanup counter.
(defun editor-probe (mode number)
  "Offer a value restart or stop with a live closure."
  (declare (special *editor-cleanups*))
  (let* ((score number)
         (captured (lambda () score)))
    (unwind-protect
         (restart-case
             (ecase mode
               (:handled (handler-case (error "Handled locally")
                           (error () :handled)))
               (:ask (error "Need a replacement"))
               (:break (break "Continue this break") :continued)
               (:scope (break "Inspect the captured score") (funcall captured))
               (:step (flet ((walk ()
                               (break "Start stepping")
                               (incf score)
                               (incf score 2)
                               score))
                        (+ (walk) 10))))
           (supply-value (value)
             :report "Supply a replacement."
             :interactive
             (lambda ()
               (list (parse-integer
                      (swank::read-from-minibuffer-in-emacs "Replacement? "))))
             value))
      (incf *editor-cleanups*))))
