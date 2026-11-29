(in-package :miricl-compiler)

;; A portable site can claim a plausible earlier setter even when the caller
;; came from a separate input file. Give the bundler that claim and change
;; the prevailing definition after installing its generated entries.
(let* ((provider 'file-claim-provider) (caller 'file-claim-caller)
       (installed (make-hash-table)) (targets (make-hash-table :test 'eq))
       (roots nil) (functions nil))
  (flet ((initializer (name body id claim)
           (let* ((references (cons nil (make-hash-table :test 'eq)))
                  (*hir-file-operator-references*
                    (lambda (value called)
                      (when (and claim (eq called provider))
                        (setf (gethash value (cdr references)) claim))))
                  (unit (compile-to-hir
                          `(lambda () (funcall #'(setf fdefinition) (function ,body) ',name))))
                  (wire (emit-hir-code-checked unit nil references))
                  (descriptor (vector :hir wire id (coerce (car references) 'simple-vector)))
                  (decoded (initializer-hir-unit descriptor)))
             (file-reference-targets decoded descriptor installed targets)
             (push (first (hir-unit-functions decoded)) roots)
             (push (hir-unit-functions decoded) functions))))
    (initializer provider '(lambda (x y) (declare (ignore y)) (car x)) 1 nil)
    (initializer caller '(lambda (pair y expected) (eq (file-claim-provider pair y) expected)) 2 1))
  (assert (plusp (hash-table-count targets)))
  (let ((*wasm-file-reference-targets* targets))
    (multiple-value-bind (bytes literals)
        (emit-native-module-checked (make-hir-unit :functions (apply #'append (reverse functions)))
                                    (reverse roots))
      (loop for pool in literals for i from 0 do
        (funcall (compiler-primitive 17 (cons bytes i) pool nil)))))
  (let* ((fn (fdefinition caller)) (old (fdefinition provider))
         (a (list :a)) (b (list :b)) (pair (cons a b)) (observed nil))
    (assert (funcall fn pair b a))
    (unwind-protect
         (progn
           (setf (fdefinition provider) (lambda (x y)
                                         (setq observed (list x y))
                                         (values y :other)))
           (assert (equal (multiple-value-list (funcall fn pair b b)) '(t)))
           (assert (and (eq (first observed) pair) (eq (second observed) b))))
      (setf (fdefinition provider) old))
    (assert (funcall fn pair b a))))
