(in-package :miriclj)

(defun check-packaged-fset-map ()
  (let* ((map (fset2:with (empty-map-storage) 41 42))
         (iterator (fset2:fun-iterator map)))
    (assert (eql 42 (fset2:lookup map 41)))
    (multiple-value-bind (key value) (fset2:at-index map 0)
      (assert (and (eql key 41) (eql value 42))))
    (multiple-value-bind (key value) (funcall iterator :first)
      (assert (and (eql key 41) (eql value 42))))
    ;; The generic entry dispatches through the runtime. Inspect its applicable
    ;; method bodies and the actual closure returned by FSet for iteration.
    (assert (plusp (or (miricl-compiler::compiler-primitive 26 iterator) 0)))
    (dolist (generic (list #'fset2:lookup #'fset2:at-index))
      (let ((methods (compute-applicable-methods generic (list map 0))))
        (assert methods)
        (dolist (method methods)
          (assert (plusp (or (miricl-compiler::compiler-primitive
                              26 (miricl-mop:method-function method)) 0))))))))

(defun check-packaged-core-worker ()
  ;; Check the actual arity workers retained by the closure returned by JUXT.
  (let ((closure (invoke-value (read-var "clojure.core/juxt") (read-var "clojure.core/inc"))))
    (assert (clj-function-p closure))
    (let ((workers (mapcar #'cdr (clj-function-fixed closure))))
      (when (clj-function-variadic closure) (push (clj-function-variadic closure) workers))
      (assert workers)
      (dolist (worker workers)
        (assert (plusp (or (miricl-compiler::compiler-primitive 26 worker) 0)))))
    (assert (equal "[42]" (pr-value (invoke-value closure 41))))))

(defun check-packaged-calls (mode)
  (check-packaged-core-worker)
  (check-packaged-fset-map)
  ;; A new closure from the same source location may reuse the debug
  ;; symbol. Naming it must leave the symbol's current definition intact.
  (let* ((factory (eval-source "(fn [x] (fn nested [] x))" :mode mode))
         (first (invoke-value-1 factory 17))
         (name (clj-function-name first))
         (held (lambda () :held)))
    (assert (and (symbolp name) (not (fboundp name))))
    (unwind-protect
         (progn
           (setf (symbol-function name) held)
           (let ((next (invoke-value-1 factory 25)))
             (assert (eq held (symbol-function name)))
             (assert (eql 17 (invoke-value-0 first)))
             (assert (eql 25 (invoke-value-0 next)))))
      (fmakunbound name)))
  ;; EVAL-SOURCE and READ-FORM come from different files in the implementation
  ;; block. Exercise its installed caller with a different global binding.
  (let ((reader (symbol-function 'read-form))
        (replacement (lambda (stream) (declare (ignore stream)) nil)))
    (unwind-protect
         (progn
           (setf (symbol-function 'read-form) replacement)
           (assert (null (funcall (symbol-function 'read-form) nil)))
           (assert (eql 42 (eval-source "(inc 41)" :mode mode))))
      (setf (symbol-function 'read-form) reader)))
  ;; SECOND was compiled in clojure.core. Compare it with a user call to FIRST.
  (assert (equal "[42 17]"
                 (pr-value (eval-source "(with-redefs [clojure.core/first (constantly 17)]
                                            [(second [0 42]) (first [0 42])])"
                                         :mode mode))))
  ;; A core closure also retains its call to a function in another namespace.
  (assert (equal "[[42] 17]"
                 (pr-value (eval-source "(let [callback (juxt inc)]
                                            (with-redefs [miriclj.internal/invoke-row (constantly 17)]
                                              [(callback 41) (miriclj.internal/invoke-row inc [41])]))"
                                         :mode mode))))
  :packaged-calls-passed)
