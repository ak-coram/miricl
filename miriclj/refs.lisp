(in-package :miriclj)

(defstruct (clj-volatile (:constructor make-volatile (value))) value)
(defstruct (clj-reduced (:constructor make-reduced (value))) value)

(defun new-reference-lock ()
  #+sbcl (sb-thread:make-mutex)
  #-sbcl (miricl-threads:make-recursive-lock))

(defstruct reference-state meta validator watches (lock (new-reference-lock)))
(intern-namespace "user")
(defstruct (clj-atom (:constructor new-atom (value state))) value state)

(defmacro with-reference-lock ((state) &body body)
  #+sbcl `(sb-thread:with-recursive-lock ((reference-state-lock ,state)) ,@body)
  #-sbcl `(miricl-threads:with-recursive-lock-held ((reference-state-lock ,state)) ,@body))

(defun watched-state (ref)
  (cond ((clj-atom-p ref) (clj-atom-state ref))
        ((clj-agent-p ref) (clj-agent-state ref))
        ((clj-ref-p ref) (clj-ref-state ref))
        ((clj-var-p ref) (clj-var-state ref))
        (t (raise-clj :type "Expected a watchable reference"))))

(defun change-meta (ref value fn args)
  (let ((state (if (clj-namespace-p ref) (clj-namespace-state ref) (watched-state ref))))
    (with-reference-lock (state)
      (when fn (setf value (apply #'invoke-value fn (value-meta ref) args)))
      (unless (or (null value) (map-value-p value))
        (raise-clj :type "Reference metadata must be a map or nil"))
      (setf (reference-state-meta state) value))))

(defcore "reset-meta!" (2 2) (ref meta) (change-meta ref meta nil nil))
(defcore "alter-meta!" (2 nil) (ref fn &rest args)
  (unless fn (raise-clj :type "Expected a metadata function"))
  (change-meta ref nil fn args))

(defun reference-value (ref)
  (cond ((clj-atom-p ref) (clj-atom-value ref))
        ((clj-agent-p ref) (clj-agent-value ref))
        ((clj-ref-p ref) (clj-ref-value ref))
        (t (clj-var-root ref))))

(defun require-atom (ref)
  (unless (clj-atom-p ref) (raise-clj :type "Expected an atom"))
  ref)

(defun validate-reference (validator value)
  (when (and validator (not (truthy-p (invoke-value-1 validator value))))
    (raise-clj :validation "Invalid reference state")))

(defun check-reference-callback (function)
  (unless (or (null function) (truthy-p (funcall (core-function "ifn?") function)))
    (raise-clj :type "Expected a reference callback")))

(defun reference-options (options)
  (when options (map-from-pairs (empty-map-storage) options)))

(defun initial-reference-state (value opts)
  (let* ((meta (when opts (value-lookup opts (keyword-value "meta"))))
         (validator (when opts (value-lookup opts (keyword-value "validator")))))
    (unless (or (not (truthy-p meta)) (map-value-p meta))
      (raise-clj :type "Reference metadata must be a map"))
    (unless (truthy-p validator) (setf validator nil))
    (validate-reference validator value)
    (make-reference-state :meta (when (truthy-p meta) meta) :validator validator)))

(defcore "atom" (1 nil) (value &rest options)
  (new-atom value (initial-reference-state value (reference-options options))))

(defun notify-watches (watches ref old new)
  (when watches
    (let ((iterator (unordered-iterator watches)))
      (loop while (funcall iterator :more?) do
        (multiple-value-bind (key watch) (funcall iterator :get)
          (when watch (invoke-value-4 watch key ref old new)))))))

(defun atom-commit (ref old new compare)
  ;; Both the user update function and validator may call back into this atom.
  ;; Hold the lock only while checking and publishing the new state.
  (loop with state = (clj-atom-state ref) do
    (let ((validator (reference-state-validator state)))
      (validate-reference validator new)
      (multiple-value-bind (committed watches previous)
          (with-reference-lock (state)
            (cond ((not (eq validator (reference-state-validator state))) :retry)
                  ((and compare (not (eql old (clj-atom-value ref)))) nil)
                  (t (let ((previous (clj-atom-value ref)))
                       (setf (clj-atom-value ref) new)
                       (values t (reference-state-watches state) previous)))))
        (unless (eq committed :retry)
          (when committed (notify-watches watches ref previous new))
          (return (values committed previous)))))))

(defun reset-atom (ref value pair)
  (require-atom ref)
  (multiple-value-bind (committed previous) (atom-commit ref nil value nil)
    (declare (ignore committed))
    (if pair (vector-value (list previous value)) value)))

(defun swap-atom (ref function args pair)
  (require-atom ref)
  (loop for old = (clj-atom-value ref)
        for new = (if (cddr args)
                      (apply-values function old (car args) (cadr args) (%collection :list (cddr args)))
                      (apply #'invoke-value function old args))
        when (atom-commit ref old new t)
          return (if pair (vector-value (list old new)) new)))

(defcore "reset!" (2 2) (ref value) (reset-atom ref value nil))
(defcore "reset-vals!" (2 2) (ref value) (reset-atom ref value t))
(defcore "swap!" (2 nil) (ref function &rest args) (swap-atom ref function args nil))
(defcore "swap-vals!" (2 nil) (ref function &rest args) (swap-atom ref function args t))
(defcore "compare-and-set!" (3 3) (ref old new)
  (clj-bool (atom-commit (require-atom ref) old new t)))

(defcore "get-validator" (1 1) (ref)
  (reference-state-validator (watched-state ref)))

(defcore "set-validator!" (2 2) (ref validator)
  (let ((state (watched-state ref)))
    (check-reference-callback validator)
    (loop for value = (reference-value ref) do
      (unless (and (clj-var-p ref) (unbound-root-p value))
        (validate-reference validator value))
      (when (with-reference-lock (state)
              (when (eql value (reference-value ref))
                (setf (reference-state-validator state) validator)
                t))
        (return nil)))))

(defun change-watch (ref key callback remove)
  (let ((state (watched-state ref)))
    (loop for old = (reference-state-watches state)
          for new = (if remove
                        (dissoc-key old key)
                        (assoc-pair (or old (%collection :map (empty-map-storage))) key callback))
          when (with-reference-lock (state)
                 (when (eq old (reference-state-watches state))
                   (setf (reference-state-watches state) new)
                   t))
            return ref)))
(defcore "add-watch" (3 3) (ref key callback)
  (check-reference-callback callback)
  (change-watch ref key callback nil))
(defcore "remove-watch" (2 2) (ref key) (change-watch ref key nil t))

(defun install-definition-metadata (var meta)
  (setf (reference-state-meta (clj-var-state var)) meta
        (clj-var-inline-arities var) nil
        (clj-var-dynamic-p var) (and meta (truthy-p (value-get meta (keyword-value "dynamic"))))))

(defun publish-var-root (var value &optional (macro nil supplied) (meta nil defining))
  ;; The caller holds this Var's recursive lock. A validator or watch may
  ;; redefine the same Var synchronously, as with Clojure's Var.bindRoot.
  (let ((state (clj-var-state var)))
    (validate-reference (reference-state-validator state) value)
    (let ((old (clj-var-root var)))
      (setf (clj-var-root var) value)
      (when supplied (setf (clj-var-macro-p var) macro))
      ;; Publish the source and signature with this root before notifying
      ;; watches. A watch can install a newer definition on the same Var.
      (when defining (install-definition-metadata var meta))
      (notify-watches (reference-state-watches state) var old value)
      value)))

(defcore "alter-var-root" (2 nil) (var function &rest args)
  (unless (clj-var-p var) (raise-clj :type "alter-var-root requires a Var"))
  (with-reference-lock ((clj-var-state var))
    (publish-var-root var (apply-values function (clj-var-root var) (%collection :list args)))))

(defun bind-var-root (var value macro)
  (with-reference-lock ((clj-var-state var)) (publish-var-root var value macro))
  var)

(defun define-var (qualified meta &optional (value nil supplied) macro)
  (let* ((var (intern-var qualified)) (state (clj-var-state var)))
    (with-reference-lock (state)
      (if supplied (publish-var-root var value macro meta)
          (install-definition-metadata var meta)))
    var))

(defcore-forward "volatile!" (1 1) make-volatile)
(defcore "volatile?" (1 1) (value) (clj-bool (clj-volatile-p value)))
(defun reset-volatile (ref value)
  (unless (clj-volatile-p ref) (raise-clj :type "vreset! requires a Volatile"))
  (setf (clj-volatile-value ref) value))
(defcore-forward "vreset!" (2 2) reset-volatile)

(defcore-forward "reduced" (1 1) make-reduced)
(defun clj-reduced-test (value) (clj-bool (clj-reduced-p value)))
(defcore-forward "reduced?" (1 1) clj-reduced-test)

(defun deref-one (ref)
  (cond ((clj-volatile-p ref) (clj-volatile-value ref))
        ((clj-var-p ref) (var-value ref))
        ((clj-atom-p ref) (clj-atom-value ref))
        ((clj-agent-p ref) (clj-agent-value ref))
        ((clj-ref-p ref) (read-transactional-ref ref))
        ((clj-delay-p ref) (force-delay ref))
        ((completion-p ref) (read-completion ref nil nil))
        ((clj-reduced-p ref) (clj-reduced-value ref))
        ((implements-owner-p ref "clojure.lang.IDeref")
         (call-interface "clojure.lang.IDeref" "deref" ref))
        (t (raise-clj :type "deref requires a dereferenceable value"))))

(defun deref-timed (ref timeout default)
  (let ((ms (checked-fixed-integer timeout -9223372036854775808 9223372036854775807 t)))
    (cond ((completion-p ref) (read-completion ref ms default))
          ((implements-owner-p ref "clojure.lang.IBlockingDeref")
           (call-interface "clojure.lang.IBlockingDeref" "deref" ref ms default))
          (t (raise-clj :type "Timed deref requires a blocking reference")))))

(defcore "deref" (1 3) (ref &rest more)
  (cond ((null more) (deref-one ref))
        ((cdr more) (deref-timed ref (car more) (cadr more)))
        (t (raise-clj :arity "deref accepts one or three arguments"))))
(register-core-workers "deref" (core-function "deref") nil nil '(nil deref-one nil deref-timed))
