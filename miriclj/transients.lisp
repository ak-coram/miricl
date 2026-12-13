;;;; Editable collections, persistent vector views and keyed reductions.
(in-package :miriclj)

(defun editable-backing (value)
  (unless (clj-transient-p value) (raise-clj :type "Expected a transient collection"))
  (or (clj-transient-backing value)
      (raise-clj :transient-access "Transient used after persistent!")))

(defun make-transient-value (value)
  (unless (and (collection-p value) (member (collection-kind value) '(:vector :set :map))
               (not (or (map-entry-p value) (subvector-p value) (sorted-collection-p value))))
    (raise-clj :type "Collection does not support transient edits"))
  (let ((kind (collection-kind value)) (storage (collection-storage value)))
    (cond ((and (eq kind :map) (simple-vector-p storage))
           (let ((array (make-array (max +array-map-slots+ (length storage)) :initial-element nil)))
             (replace array storage)
             (%transient :map array (length storage))))
          ((eq kind :vector)
           ;; FSet vectors have persistent updates. Own the current root and
           ;; detach vectors that directly alias host arrays.
           (%transient kind (%collection kind (vector-storage-for-update value))))
          (t (%transient kind (fset2:make-transient storage))))))

(defun transient-count (edit)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (cond (used (ash used -1)) ((eq :vector (clj-transient-kind edit)) (value-count backing))
          (t (fset2:size backing)))))

(defun transient-lookup (edit key)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (cond (used (let ((i (array-map-index backing key used t)))
                  (if i (values (aref backing (1+ i)) t) (values nil nil))))
          ((eq :vector (clj-transient-kind edit)) (value-lookup backing key))
          (t (stored-map-lookup backing key)))))

(defun transient-invoke (edit args)
  (let ((vector-p (eq :vector (clj-transient-kind edit))))
    (unless (<= 1 (length args) (if vector-p 1 2))
      (raise-clj :arity "Wrong number of arguments for transient lookup"))
    (multiple-value-bind (val found) (transient-lookup edit (first args))
      (cond (found val) (vector-p (raise-clj :bounds "Invalid vector index"))
            (t (second args))))))

(defun transient-assoc (edit key val)
  (let* ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (when (eq :set (clj-transient-kind edit)) (raise-clj :type "assoc! requires a map or vector"))
    (cond (used
           (let ((i (array-map-index backing key used t)))
             (cond (i (setf (aref backing (1+ i)) val))
                   ((< used (length backing))
                    (setf (aref backing used) key (aref backing (1+ used)) val
                          (clj-transient-used edit) (+ used 2)))
                   (t
                    ;; Promotion returns a new handle. The old array-map
                    ;; handle and any aliases retain their own live contents.
                    (let ((map (fset2:make-transient (empty-map-storage))))
                      (loop for j from 0 below used by 2 do
                        (fset2:include! map (storage-object (aref backing j)) (storage-object (aref backing (1+ j)))))
                      (fset2:include! map (storage-object key) (storage-object val))
                      (return-from transient-assoc (%transient :map map)))))))
          ((eq :vector (clj-transient-kind edit))
           (setf (clj-transient-backing edit) (assoc-pair backing key val)))
          (t (fset2:include! backing (hash-map-key-for-update backing key) (storage-object val))))
    edit))

(defun transient-without (edit key kind)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (unless (eq kind (clj-transient-kind edit)) (raise-clj :type "Expected a transient ~A" kind))
    (if used
        (let ((i (array-map-index backing key used t)) (last (- used 2)))
          (when i
            (setf (aref backing i) (aref backing last)
                  (aref backing (1+ i)) (aref backing (1+ last))
                  (aref backing last) nil (aref backing (1+ last)) nil
                  (clj-transient-used edit) last)))
        (fset2:exclude! backing (storage-object key)))
    edit))

(defun transient-conj (edit item)
  (let ((backing (editable-backing edit)))
    (cond ((eq :map (clj-transient-kind edit))
           (if (kindp item :vector)
               (progn (unless (= 2 (value-count item)) (raise-clj :argument "Map conj! requires a pair"))
                      (transient-assoc edit (value-get item 0) (value-get item 1)))
               (loop for s = (seq-value item) then (seq-next s) while s
                     for entry = (seq-first s)
                     do (setf edit (transient-assoc edit (entry-part entry 0) (entry-part entry 1)))
                     finally (return edit))))
          ((eq :set (clj-transient-kind edit))
           (fset2:include! backing (hash-map-key-for-update backing item) (storage-object item)) edit)
          (t (setf (clj-transient-backing edit) (conj-one backing item))
             edit))))

(defcore-forward "transient" (1 1) make-transient-value)
(defcore "persistent!" (1 1) (edit)
  (let* ((backing (editable-backing edit)) (used (clj-transient-used edit))
         (kind (clj-transient-kind edit))
         (result (cond (used (%collection :map (subseq backing 0 used)))
                       ((eq kind :vector) backing)
                       (t (%collection kind (fset2:make-persistent backing))))))
    (setf (clj-transient-backing edit) nil)
    result))
(defcore "assoc!" (3 nil) (edit key val &rest pairs)
  (setf edit (transient-assoc edit key val))
  (loop for (k v) on pairs by #'cddr do (setf edit (transient-assoc edit k v)))
  edit)
(defcore "conj!" (0 2) (&optional (edit (make-transient-value (vector-value nil))) (item nil supplied))
  (if supplied (transient-conj edit item) edit))
(defcore "dissoc!" (2 nil) (edit &rest keys)
  (dolist (k keys edit) (transient-without edit k :map)))
(defcore "disj!" (1 nil) (edit &rest keys)
  (dolist (k keys edit) (transient-without edit k :set)))
(defcore "pop!" (1 1) (edit)
  (let ((backing (editable-backing edit)))
    (unless (eq (clj-transient-kind edit) :vector) (raise-clj :type "pop! requires a transient vector"))
    (when (zerop (value-count backing)) (raise-clj :bounds "Cannot pop an empty vector"))
    (setf (clj-transient-backing edit) (%collection :vector (fset2:less-last (collection-storage backing))))
    edit))

(defcore "subvec" (2 3) (v start &optional (end nil supplied))
  (unless (kindp v :vector) (raise-clj :type "subvec requires a vector"))
  (let* ((size (value-count v)) (lo (checked-int-argument start))
         (hi (if supplied (checked-int-argument end) size)))
    (unless (<= 0 lo hi size) (raise-clj :bounds "Invalid subvector range [~D,~D) for length ~D" lo hi size))
    (cond ((= lo hi) (vector-value nil))
          ((subvector-p v)
           (%subvector (collection-storage v) (+ (subvector-start v) lo) (+ (subvector-start v) hi)))
          (t (%subvector v lo hi)))))

(defun subvector-sequence (v reverse-p)
  (let ((base (collection-storage v)) (step (if reverse-p -1 1)))
    (labels ((walk (i remaining)
               (when (plusp remaining)
                 (sequence-position remaining
                   (value-lookup base i)
                   (walk (+ i step) (1- remaining))))))
      (walk (if reverse-p (1- (subvector-end v)) (subvector-start v)) (value-count v)))))

(defun subvector-assoc (v index item size)
  (let ((start (subvector-start v)) (end (subvector-end v)))
    (%subvector (assoc-pair (collection-storage v) (+ start index) item)
                start (if (= index size) (1+ end) end) (value-meta v))))

(defun subvector-pop (v)
  (if (= 1 (value-count v)) (vector-value nil)
      (%subvector (collection-storage v) (subvector-start v) (1- (subvector-end v)) (value-meta v))))

(defcore "reversible?" (1 1) (v)
  (clj-bool (or (kindp v :vector) (sorted-collection-p v) (implements-owner-p v "clojure.lang.Reversible"))))

(defun reducible-storage (coll)
  (when (collection-p coll)
    (let ((storage (collection-storage coll)))
      (case (collection-kind coll)
        ((:seq :list) :cursor)
        (:vector
         (when (subvector-p coll) (setf storage (collection-storage storage)))
         (and (typep storage 'fset:wb-seq) storage))
        (:map (and (typep storage '(or fset:wb-map fset:ch-map)) storage))
        (:set (and (typep storage '(or fset:wb-set fset:ch-map)) storage))))))

(defun reduce-vector-storage (step init coll storage)
  ;; Persistent vectors store language values directly, including NaNs.
  ;; A subvector shares its base's storage and has flattened bounds.
  (if (subvector-p coll)
      (fset:reduce step storage :initial-value init
                   :start (subvector-start coll) :end (subvector-end coll))
      (fset:reduce step storage :initial-value init)))

(defun reduce-storage (f init coll storage)
  (let* ((cursor (when (eq storage :cursor) (seq-value coll)))
         (step (binary-callable f)))
    (flet ((advance (acc item)
             (let ((result (funcall step acc item)))
               (if (clj-reduced-p result)
                   (return-from reduce-storage (clj-reduced-value result))
                   result))))
      (cond ((eq storage :cursor)
             ;; FIRST and NEXT each normalize the current value. A lazy seq
             ;; can delegate to an effectful Seqable whose result is deferred.
             (loop while (truthy-p cursor)
                   do (setf init (advance init (clj-first cursor))
                            cursor (clj-next cursor))
                   finally (return init)))
            ((kindp coll :vector)
             (reduce-vector-storage #'advance init coll storage))
            ((typep storage 'fset:map)
             (fset:reduce (if (kindp coll :map)
                              (lambda (acc key val)
                                (advance acc (entry-value (language-object key) (language-object val))))
                              (lambda (acc key val)
                                (declare (ignore val))
                                (advance acc (language-object key))))
                          storage :initial-value init))
            (t (fset:reduce (lambda (acc item) (advance acc (language-object item)))
                            storage :initial-value init))))))

(defcore "reduce-kv" (3 3) (f result coll)
  (if (implements-owner-p coll "clojure.lang.IKVReduce")
      (call-interface "clojure.lang.IKVReduce" "kvreduce" coll f result)
      (reduce-keyed-items f result coll)))

(defun reduce-keyed-items (f result coll)
  (let* ((vector-p (and (kindp coll :vector) (not (map-entry-p coll))))
         (step (ternary-callable f))
         (storage (and vector-p (reducible-storage coll))))
    (when storage
      ;; Keys are relative to the view, even when its base starts elsewhere.
      (let ((index 0))
        (flet ((advance (acc item)
                 (let ((next (funcall step acc index item)))
                   (when (clj-reduced-p next)
                     (return-from reduce-keyed-items (clj-reduced-value next)))
                   (incf index)
                   next)))
          (return-from reduce-keyed-items
            (reduce-vector-storage #'advance result coll storage)))))
    (loop for s = (seq-value coll) then (seq-next s) while s for i from 0
          for item = (seq-first s) do
      (setf result (if vector-p (funcall step result i item)
                       (funcall step result (entry-part item 0) (entry-part item 1))))
      (when (clj-reduced-p result) (return (clj-reduced-value result)))
      finally (return result))))
