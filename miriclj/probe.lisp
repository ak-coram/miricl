(in-package :miriclj.hir)

(defun probe-payload ()
  (payload 'clojure-hir-probe '(flag)
    (lambda ()
      (let* ((outer (bind-value 'captured (hir-constant 41) nil))
             (worker (closure 'clojure-hir-probe-child nil
                       (lambda ()
                         (call-named '1+ (list (hir-read-variable 'captured outer)))))))
        (conditional (argument 0) (lambda () (invoke worker nil)) (lambda () (hir-constant 7)))))))

(defun check-probe ()
  (let* ((wire (probe-payload))
         (interpreted (miricl-compiler:load-hir-code wire))
         (native (miricl-compiler::compile-native-hir wire)))
    (loop for f in (list interpreted native)
          collect (list (funcall f t) (funcall f nil)) into results
          finally (assert (equal results '((42 7) (42 7))))
                  (return results))))
