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

;; The debugger should follow the written calls past this multibyte text λ 🧾.
(defun editor-probe-calls (number)
  (1+ (abs number)))

(defun editor-probe-return (depth)
  (declare (special *editor-cleanups*))
  (let ((local (+ depth 40)))
    ;; A lexical RETURN-FROM would only leave the inner block.
    (block editor-probe-return
      (unwind-protect
           (if (zerop depth) (break "Choose the caller")
               (editor-probe-return (1- depth)))
        (push depth *editor-cleanups*)))
    (list :fell-through local)))

(defun editor-probe-retry (object &optional (entry (incf (car *editor-cleanups*))))
  (declare (special *editor-cleanups*))
  (let ((events *editor-cleanups*))
    (catch (if (= entry 1) :initial :retried)
      (let ((*editor-cleanups* :inner))
        (unwind-protect
             (if (= entry 1)
                 (progn (setq object :changed) (break "Retry this call") :fell-through)
                 (progn (break "Inspect the retry") (values object entry (second events))))
          (push entry (cdr events)))))))

;; The same function has a different active tag at each recursive call.
(defun editor-probe-tags (depth)
  (if (= depth 4)
      (multiple-value-list (editor-probe-tags 3))
      (catch (ecase depth
               (3 :outside)
               (2 (let ((ring (list :ring))) (setf (cdr ring) ring)))
               (1 nil)
               (0 :inside))
        (if (zerop depth)
            (progn (break "Compare catch tags") (throw :outside (values 42 :caught)))
            (editor-probe-tags (1- depth))))))

(defpackage #:editor-place (:use #:cl))
(in-package #:editor-place)

(defun (setf editor-probe-slot) (new box)
  (let ((setter-total (+ new (car box))))
    (catch :setting
      (break "Edit the setter")
      (setf (car box) setter-total)
      new)))
