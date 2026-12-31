;;; Generated functions embedded in library constants.  -*- lexical-binding: t; -*-

(eval-when-compile
  (setq mirimacs-test-expansions 0)
  (defmacro mirimacs-test-expand ()
    (setq mirimacs-test-expansions (1+ mirimacs-test-expansions)))
  ;; The macro must be available below, but the unused result can
  ;; contain a function belonging to the detached compiler.
  (list (symbol-function 'car)))

(defconst mirimacs-test-functions
  (eval-when-compile
    (let* ((box (vector nil nil))
           (command
            (eval `(lambda (x)
                     (interactive (list 42))
                     (let ((read-x (lambda () x)))
                       (let ((x 7)) (cons (funcall read-x) ,box))))
                  t))
           (dynamic
            (eval '(lambda (x)
                     (let ((read-x (lambda () x)))
                       (let ((x 7)) (+ (mirimacs-test-expand) (funcall read-x)))))
                  nil)))
      ;; Only one function is called during compilation. The other
      ;; refers back to the same vector that will contain it.
      (funcall dynamic 1)
      (aset box 0 command)
      (aset box 1 dynamic)
      (setq mirimacs-test-saved command)
      box)))

(defconst mirimacs-test-again (eval-when-compile mirimacs-test-saved))

;; Like GNU's prefilled dispatchers, quote a callback from a record
;; created before the detached compiler started.
(defconst mirimacs-test-dispatch
  (eval-when-compile
    (let ((fn (cl--generic-generalizer-specializers-function
               cl--generic-t-generalizer)))
      (vector fn (eval `(lambda (tag) (cons ',fn (funcall ',fn tag))) t)))))
