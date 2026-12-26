(defpackage #:soundness-keyword-observations (:use #:cl))
(in-package #:soundness-keyword-observations)

;; Exercise both positional selection and keyword binding with an
;; ignored mutable argument. Observe whether a rejected call ran Lisp.
(defvar *entries* 0)
(js:define-import change-argument ("soundness-entry" "service") () :void)
(funcall
 (miricl-compiler:compile-native
  '(lambda ()
     (defmethod positional-entry ((a integer) b c d e)
       (declare (optimize (debug 0)) (ignore b c d e))
       (incf *entries*) a)
     (defmethod keyword-entry ((a integer) b c &key marker)
       (declare (optimize (debug 0)) (ignore b c marker))
       (incf *entries*) a)
     (defmethod before-entry :before ((a integer) b)
       (declare (optimize (debug 0)) (ignore a b))
       (change-argument))
     (defmethod before-entry ((a integer) b)
       (declare (optimize (debug 0)) (ignore b))
       (incf *entries*) a)
     (defmethod after-entry ((a integer) b)
       (declare (optimize (debug 0)) (ignore b))
       (change-argument) a)
     (defmethod after-entry :after ((a integer) b)
       (declare (optimize (debug 0)) (ignore b))
       (incf *entries*) a))))

(defun early-worker ()
  (miricl-compiler::compile-native
   '(lambda (tag &optional (x (throw tag 37)) &key (later nil lp) (third nil tp))
      (declare (optimize (debug 0)))
      (list x later lp third tp))))

(defun catch-early-exit (worker tag)
  (catch tag (funcall worker tag)))

(defun live-worker ()
  (miricl-compiler::compile-native
   '(lambda (hook &key (first (funcall hook)) (later nil lp) &allow-other-keys)
      (declare (optimize (debug 0)))
      (list first later lp))))

(defun test-entry (lambda-form)
  (multiple-value-bind (bytes literals)
      (miricl-compiler:emit-native-module (miricl-compiler:compile-to-hir lambda-form))
    (cons (miricl-compiler::compiler-primitive 17 bytes literals nil) bytes)))

(defun optional-entry ()
  (test-entry '(lambda (x &optional (y x)) y)))

(defun rest-entry ()
  (test-entry '(lambda (fallback &rest xs) (if xs (third xs) fallback))))

(defun discarded-entry ()
  (test-entry '(lambda (context first second &key (step first))
                 (declare (ignore context second)) step)))

(defun captured-entry ()
  (test-entry '(lambda (context first second &key step)
                 (declare (ignore first second step)) (lambda () context))))

(js:define-import change-key ("soundness-live-key" "change") () :void)
(defun change-key-default () (change-key) 11)

(defun check-final-descriptor ()
  (multiple-value-bind (bytes literals)
      (miricl-compiler:emit-native-module
       (miricl-compiler:compile-to-hir
        '(lambda (hook &key (later (funcall hook :default) supplied)
                           &aux (ignored (funcall hook :aux)))
           (declare (ignore ignored))
           (list later supplied))))
    ;; Give this instance a fresh descriptor so the hook can mutate its CAR or
    ;; CDR without modifying a source literal. The separate key slot stays live.
    (let* ((pool (copy-seq literals))
           (names (list :later))
           (index (position '(:later) pool :test #'equal))
           (events nil))
      (assert index)
      (setf (aref pool index) names)
      (let ((fn (miricl-compiler::compiler-primitive 17 bytes pool nil)))
        ;; Installation copies the slots, preserving each referenced object.
        ;; Only the descriptor in the installed copy will see the mutations.
        (setf (aref pool index) (list :later))
        (flet ((run (mutation supplied)
                 (let ((hook (lambda (phase)
                               (push phase events)
                               (when (eq phase :aux) (funcall mutation))
                               37)))
                   (ecase supplied
                     ((nil) (funcall fn hook))
                     (:one (funcall fn hook :later nil))
                     (:two (funcall fn hook :later nil :later t)))))
               (keep () nil))
          (dolist (supplied '(:one :two nil))
            (setq events nil)
            (assert
             (handler-case
                 (progn (run (lambda ()
                               (if supplied (rplaca names :other) (rplacd names names)))
                             supplied)
                        nil)
               (error () t)))
            (assert (equal events (if supplied '(:aux) '(:aux :default))))
            (rplaca names :later)
            (rplacd names nil)
            (setq events nil)
            (assert (equal (run #'keep supplied) (if supplied '(nil t) '(37 nil))))
            (assert (equal events (if supplied '(:aux) '(:aux :default)))))))))
  t)
