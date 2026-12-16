;;;; An editor answering an input or minibuffer request may first need
;;;; to evaluate something in the suspended Lisp thread.
(in-package #+miricl-swank-build #:swank
            #+miricl-slynk-build #:slynk)

(defvar *callback-depth* 0)

(defun receive-editor-event (pattern timeout)
  (if (and (consp pattern) (member (first pattern) '(:emacs-return :emacs-return-string)))
      (let ((deadline (miricl-editor:deadline timeout)))
        (loop
          (multiple-value-bind (event expired)
              (receive-if (lambda (e)
                            (or (event-match-p e pattern)
                                (and (consp e) (eq (car e) :emacs-rex))))
                          (miricl-editor:seconds-remaining deadline))
            (cond (expired (return (values nil t)))
                  ((not (eq (car event) :emacs-rex)) (return event))
                  ((>= *callback-depth* 8)
                   (send-to-emacs (list :return (current-thread)
                                        '(:abort "Too many nested editor requests.")
                                        (fourth event))))
                  (t
                   (let ((*callback-depth* (1+ *callback-depth*)))
                     (with-top-level-restart (*emacs-connection* nil)
                       (apply #'eval-for-emacs (cdr event)))))))))
      (receive-if (lambda (e) (event-match-p e pattern)) timeout)))
