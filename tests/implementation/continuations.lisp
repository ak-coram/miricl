;;;; The same forms run from source, compiled code and a restored image.
(defpackage #:prompt-check
  (:use #:cl)
  (:import-from #:miricl #:call-with-continuation-prompt #:suspend-to-prompt
                #:resume-continuation #:prompt-body #:with-prompt-binding))
(in-package #:prompt-check)

(defun prompt-rejected (thunk)
  (handler-case (progn (funcall thunk) nil)
    (control-error () t)))

(defun check-prompt-values ()
  (assert (= 42 (funcall #'call-with-continuation-prompt
                  (prompt-body (p)
                    (let ((x (suspend-to-prompt p :input))) (1+ x)))
                  (lambda (k r)
                    (assert (eq r :input))
                    (* 2 (funcall #'resume-continuation k 20))))))
  (dolist (xs (list nil '(nil) '(1 nil 3) '(4 nil 3 4)
                    '(8 nil 3 4 5 6 7 8) '(9 nil 3 4 5 6 7 8 9)
                    (loop for i below 20 collect i)))
    (assert (equal xs
              (multiple-value-list
                (call-with-continuation-prompt
                  (lambda (p) (declare (ignore p)) (values-list xs))
                  (lambda (k r) (error "Spurious suspension ~S ~S" k r))))))
    (dolist (style '(:apply :multiple))
      (assert (equal xs
                (multiple-value-list
                  (call-with-continuation-prompt
                    (prompt-body (p) (funcall #'suspend-to-prompt p :echo))
                    (lambda (k r)
                      (assert (eq r :echo))
                      (ecase style
                        (:apply (apply #'resume-continuation k xs))
                        (:multiple
                          (multiple-value-call #'resume-continuation k
                            (values-list xs)))))))))))
  (let ((events nil) (first nil))
    (assert (= 42
      (call-with-continuation-prompt
        (prompt-body (p)
          (push :start events)
          (let ((a (suspend-to-prompt p :a)))
            (push :middle events)
            (let ((b (suspend-to-prompt p :b))) (+ a b))))
        (lambda (k request)
          (push request events)
          (ecase request
            (:a (setf first k)
                (prog1 (* 2 (resume-continuation k 10))
                  (push :first-done events)))
            (:b (assert (not (eq first k)))
                (assert (prompt-rejected (lambda () (resume-continuation first 0))))
                (prog1 (1+ (resume-continuation k 10))
                  (push :second-done events))))))))
    (assert (equal (reverse events) '(:start :a :middle :b :second-done :first-done))))
  t)

(defvar *expired* nil)

(defun check-prompt-owner ()
  (let ((prompt nil) (handle nil) (calls 0))
    (assert (= 42
      (call-with-continuation-prompt
        (prompt-body (p)
          (setf prompt p)
          (let ((answer (suspend-to-prompt p :owner)))
            (incf calls)
            (assert (prompt-rejected (lambda () (resume-continuation handle 0))))
            answer))
        (lambda (k request)
          (assert (eq request :owner))
          (setf handle k *expired* k)
          (when (typep k 'structure-object)
            (let ((copy (copy-structure k)))
              (assert (prompt-rejected (lambda () (resume-continuation copy 0))))))
          (assert (prompt-rejected (lambda () (suspend-to-prompt prompt :handler))))
          (assert (miricl-threads:join-thread
                    (miricl-threads:make-thread
                      (lambda ()
                        (prompt-rejected (lambda () (resume-continuation k 0)))))))
          (let ((blocked nil))
            (miricl-threads:interrupt-thread (miricl-threads:current-thread)
              (lambda ()
                (setq blocked (prompt-rejected (lambda () (resume-continuation k 0))))))
            (miricl-threads:thread-yield)
            (assert blocked))
          (assert (zerop calls))
          (prog1 (resume-continuation k 42)
            (assert (prompt-rejected (lambda () (resume-continuation k 0)))))))))
    (assert (= 1 calls))
    (assert (prompt-rejected (lambda () (resume-continuation handle 0))))
    (assert (prompt-rejected (lambda () (suspend-to-prompt prompt :stale))))
    (assert (handler-case (progn (resume-continuation #() 0) nil)
              (type-error () t))))
  t)

(defvar *prompt-x* :root-x)
(defvar *prompt-y* :root-y)

(defun check-prompt-bindings ()
  (let ((*prompt-x* :outer) (cell (list :inner)) (events nil))
    (assert (equal
      (multiple-value-list
        (call-with-continuation-prompt
          (prompt-body (p)
            (with-prompt-binding (*prompt-x* :initial)
              (setq *prompt-x* cell)
              (setf (car *prompt-x*) :changed)
              (unwind-protect
                  (let ((v (suspend-to-prompt p :read)))
                    (assert (eq *prompt-x* cell))
                    (push (list (car *prompt-x*) *prompt-y*) events)
                    (setq *prompt-y* :updated)
                    (values v nil :more))
                (assert (eq *prompt-x* cell))
                (push (list :cleanup (car *prompt-x*) *prompt-y*) events))))
          (lambda (k r)
            (assert (eq r :read))
            (assert (null events))
            (assert (eq *prompt-x* :outer))
            (let ((*prompt-y* :resumer))
              (multiple-value-prog1 (resume-continuation k 42)
                (assert (eq *prompt-x* :outer))
                (assert (eq *prompt-y* :updated)))))))
      '(42 nil :more)))
    (assert (equal (reverse events)
             '((:changed :resumer) (:cleanup :changed :updated))))
    (assert (eq *prompt-x* :outer))
    (assert (eq *prompt-y* :root-y)))
  t)

(defun check-prompt-abandonment ()
  (dolist (mode '(:return :escape :override :resume-escape))
    (let ((handle nil) (events nil))
      (assert
        (equal
          (multiple-value-list
            (catch 'prompt-outer
              (call-with-continuation-prompt
                (prompt-body (p)
                  (unwind-protect
                      (unwind-protect
                          (progn (suspend-to-prompt p :request)
                                 (push :resumed events)
                                 (throw 'prompt-handler (values :caught nil 3 4)))
                        (push :inner events)
                        (assert (prompt-rejected (lambda () (resume-continuation handle 0))))
                        (when (eq mode :override)
                          (throw 'prompt-outer (values :overrode nil 3 4))))
                    (push :outer events)))
                (lambda (k request)
                  (assert (eq request :request))
                  (assert (null events))
                  (setf handle k)
                  (push :handler events)
                  (ecase mode
                    (:return (values :returned nil 3 4))
                    ((:escape :override) (throw 'prompt-outer (values :escaped nil 3 4)))
                    (:resume-escape
                      (multiple-value-prog1
                          (catch 'prompt-handler (resume-continuation k 1))
                        (assert (prompt-rejected (lambda () (resume-continuation k 2))))
                        (push :caught events))))))))
          (ecase mode
            (:return '(:returned nil 3 4)) (:escape '(:escaped nil 3 4))
            (:override '(:overrode nil 3 4)) (:resume-escape '(:caught nil 3 4)))))
      (assert (equal (reverse events)
               (if (eq mode :resume-escape)
                   '(:handler :resumed :inner :outer :caught)
                   '(:handler :inner :outer))))
      (assert (prompt-rejected (lambda () (resume-continuation handle :late))))))
  t)

(defun check-prompt-barriers ()
  (let ((entries 0))
    (assert
      (prompt-rejected
        (lambda ()
          (call-with-continuation-prompt
            (lambda (p)
              (incf entries)
              (funcall #'suspend-to-prompt p :opaque))
            (lambda (k r) (error "Crossed a barrier ~S ~S" k r))))))
    (assert (= 1 entries)))
  ;; A fresh inner prompt hides the outer pending handle. The owner
  ;; can still resume after the inner prompt returns.
  (let ((next #'1-))
    (assert (= 42
      (call-with-continuation-prompt
        (prompt-body (p)
          (let ((v (suspend-to-prompt p :outer))) (funcall next v)))
        (lambda (k r)
          (assert (eq r :outer))
          (assert
            (call-with-continuation-prompt
              (lambda (p)
                (declare (ignore p))
                (prompt-rejected (lambda () (resume-continuation k 0))))
              (lambda (inner request) (error "Unexpected ~S ~S" inner request))))
          (setf next #'1+)
          (resume-continuation k 41))))))
  (let ((seen nil))
    (assert (equal
              (multiple-value-list
                (call-with-continuation-prompt
                  (prompt-body (p)
                    (unwind-protect
                        (let ((x (suspend-to-prompt p 1)))
                          (push x seen)
                          (suspend-to-prompt p 2))
                      (push :cleanup seen)))
                  (lambda (k request)
                    (ecase request
                      (1 (multiple-value-prog1 (resume-continuation k :one)
                           (push :complete seen)))
                      (2 (assert (equal seen '(:one)))
                         (values :abandon nil 3 4))))))
              '(:abandon nil 3 4)))
    (assert (equal seen '(:complete :cleanup :one)))))

(defun check-prompt-saving ()
  (flet ((save-refused ()
           (handler-case
               (progn (miricl-core:save-image "/active.wasm") nil)
             (error (c) (search "prompt" (princ-to-string c) :test #'char-equal)))))
    (assert (= 17
      (call-with-continuation-prompt
        (prompt-body (p)
          (assert (save-refused))
          (let ((x (suspend-to-prompt p :pending)))
            (assert (save-refused))
            (1+ x)))
        (lambda (k r)
          (assert (eq r :pending))
          (assert (save-refused))
          (resume-continuation k 16)))))))

(defun check ()
  (dolist (name '(call-with-continuation-prompt suspend-to-prompt resume-continuation
                  prompt-body with-prompt-binding))
    (assert (eq name (find-symbol (symbol-name name) :cl-user)))
    (assert (eq :external (nth-value 1 (find-symbol (symbol-name name) :miricl)))))
  (when *expired*
    (assert (prompt-rejected (lambda () (resume-continuation *expired* 0)))))
  (check-prompt-values)
  (check-prompt-saving)
  (check-prompt-owner)
  (check-prompt-bindings)
  (check-prompt-abandonment)
  (check-prompt-barriers)
  t)
(in-package #:cl-user)

;;; load
(load "/continuations.lisp")
;;; file
(compile-file "/continuations.lisp" :output-file "/continuations.wasm" :verbose nil)
(load "/continuations.wasm")
;;; check
(prompt-check::check)
