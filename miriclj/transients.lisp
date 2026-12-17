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
           ;; A tree can be shared until the first persistent edit. Detach
           ;; any flat array immediately, even if PERSISTENT! is called next.
           (let ((data (vector-storage-for-update value)))
             (%transient kind (%collection kind (if (simple-vector-p data) (copy-seq data) data)))))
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
(defun transient-dissoc (edit key) (transient-without edit key :map))
(defun transient-disj (edit key) (transient-without edit key :set))
(register-core-workers "assoc!" (core-function "assoc!") nil nil '(nil nil nil transient-assoc))
(register-core-workers "conj!" (core-function "conj!") nil nil '(nil nil transient-conj))
(register-core-workers "dissoc!" (core-function "dissoc!") nil nil '(nil nil transient-dissoc))
(register-core-workers "disj!" (core-function "disj!") nil nil '(nil nil transient-disj))
(defcore "pop!" (1 1) (edit)
  (let ((backing (editable-backing edit)))
    (unless (eq (clj-transient-kind edit) :vector) (raise-clj :type "pop! requires a transient vector"))
    (when (zerop (value-count backing)) (raise-clj :bounds "Cannot pop an empty vector"))
    (setf (clj-transient-backing edit) (%collection :vector (vector-storage-pop (collection-storage backing))))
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

(defun vector-base-storage (v)
  (when (subvector-p v)
    (setf v (collection-storage v))
    (unless (kindp v :vector) (raise-clj :bounds "Invalid subvector parent")))
  (if (map-entry-p v) (entry-part v nil) (collection-storage v)))

(defun vector-sequence (v reverse-p)
  (let ((storage (vector-base-storage v)) (step (if reverse-p -1 1))
        (chunked (not (or reverse-p (subvector-p v))))
        (start (if (subvector-p v) (subvector-start v) 0)) (size (value-count v)))
    (when (plusp size)
      (indexed-position (if reverse-p (1- (+ start size)) start)
                        size (sequence-vector step storage chunked) nil))))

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
  (if (collection-p coll)
      (let ((storage (collection-storage coll)))
        (case (collection-kind coll)
          ((:seq :list) :cursor)
          (:vector :vector)
          (:map (if (simple-vector-p storage) :cursor
                    (and (typep storage '(or fset:wb-map fset:ch-map)) storage)))
          (:set (and (typep storage '(or fset:wb-set fset:ch-map)) storage))))
      (when (or (vectorp (array-elements coll)) (unit-string-p coll)) :cursor)))

(defun reduce-interval (block first stop init)
  ;; A completed prefix leaves I = STOP. On a miss return the observed
  ;; slot as well so the callback consumes that exact value, including NIL.
  (macrolet ((scan (test move)
               `(do ((i first (,move i))) ((,test i stop) (values init i nil))
                  (let ((x (svref block i)))
                    (unless (integerp x) (return (values init i x)))
                    (when (< x -1073741824) (return (values init i x)))
                    (when (> x 1073741823) (return (values init i x)))
                    (incf init x)))))
    (if (< first stop) (scan >= 1+) (scan <= 1-))))

(defun reduce-vector-storage (step init coll keyed)
  ;; A direct vector, subvector or checked indexed suffix selects [start,end).
  ;; Keep traversal local, even when a nested callback reuses the cursor.
  (let* ((source (when (consp coll) (position-source coll)))
         (storage (if source (sequence-vector-storage source) (vector-base-storage coll)))
         (flat (simple-vector-p storage))
         (size (cond (flat (length storage)) ((vector-tree-p storage) (vector-tree-size storage))))
         (start 0) (end size) (stride 1))
    (cond (source
           (let ((i (position-index coll)) (n (position-count coll)))
             (setf stride (sequence-vector-step source))
             (unless (or (eql stride 1) (eql stride -1))
               (raise-clj :bounds "Invalid vector reduction stride"))
             (setf start (if (eql stride 1) i (- (1+ i) n))
                   end (+ start n))))
          ((subvector-p coll)
           (setf start (subvector-start coll) end (subvector-end coll))))
    (unless (and (integerp start) (integerp end) (integerp size)
                 (or flat (> size 32)) (<= 0 start end size))
      (raise-clj :bounds "Invalid vector reduction range"))
    (when (= start end) (return-from reduce-vector-storage init))
    ;; Cache the checked tree layout, never a later leaf or element.
    (multiple-value-bind (shift root tail)
        (unless flat (checked-vector-shift storage))
      (let* ((cutoff (and tail (- size (length tail))))
             (backward (eql stride -1)) (origin start)
             (subtract (eq step #'clj-subtract))
             (bounded (and (not keyed) (or subtract (eq step #'clj-add))
                           (typep init '(signed-byte 63)) (<= (- end start) #x7fffffff))))
        ;; Accumulate subtraction as the negated sum while bounded. Even
        ;; the longest admitted prefix has magnitude below 2^62 + 2^31*2^30.
        (when (and bounded subtract) (setf init (- init)))
        (loop while (< start end) do
          (let* ((at (if backward (1- end) start))
                 ;; Each branch checks the leaf on demand. A tail was checked
                 ;; with the header. All individual slots remain live.
                 (block (cond (flat storage) ((>= at cutoff) tail)
                              (t (vector-branch root shift at))))
                 (first (if flat at (logand at 31)))
                 (n (min (- end start) (if backward (1+ first) (- (length block) first))))
                 (stop (if backward (- first n) (+ first n)))
                 (base (when keyed (- at first origin))))
            (unless (plusp n)
              (raise-clj :bounds "No vector elements at index ~D in block of length ~D" at (length block)))
            (when bounded
              (multiple-value-bind (sum i item) (reduce-interval block first stop init)
                (setf first i init sum)
                ;; Consume the exact slot that ended the integer prefix once.
                ;; All later calls use the ordinary worker, even after cancellation.
                (unless (eql first stop)
                  (when subtract (setf init (- init)))
                  (setf bounded nil init (funcall step init item))
                  (incf first stride))))
            ;; Read each live slot after the previous callback. Keys are
            ;; relative to the view even for a partial first block.
            (do ((i first (+ i stride))) ((eql i stop))
              (let ((item (svref block i)))
                (advance-reduction init (if base (funcall step init (+ base i) item) (funcall step init item))
                                   reduce-vector-storage)))
            (if backward (decf end n) (incf start n))))
        (if (and bounded subtract) (- init) init)))))

(defun reduce-indexed-position (step acc state)
  ;; An indexed position has no continuation. Check its coordinates once
  ;; without forcing or following its cached successor.
  (unless (and (consp (cdr state)) (consp (cadr state)))
    (raise-clj :bounds "Invalid indexed reduction position"))
  (let ((source (position-source state)) (start (position-index state)) (n (position-count state)))
    (unless (and (integerp start) (integerp n) (plusp n))
      (raise-clj :bounds "Invalid reduction index or count"))
    (cond ((and (integerp source) (not (zerop source)) (<= n #x7fffffff))
           ;; Compare the captured binary workers shared by +, +' and -, -'.
           ;; A held Var must still look up its binding on each call.
           (let ((subtract (eq step #'clj-subtract)))
             ;; Bound the stride before computing the last term. All terms
             ;; lie between the endpoints, so every prefix has magnitude
             ;; at most 2^62 + n*2^31 < 2^63 and cannot promote to BigInt.
             (when (and (or subtract (eq step #'clj-add))
                        (typep acc '(signed-byte 63)) (typep start '(signed-byte 32))
                        (typep source '(signed-byte 33))
                        (typep (+ start (* (1- n) source)) '(signed-byte 32)))
               (when subtract (setf start (- start) source (- source)))
               (do ((left n (1- left)) (x start (+ x source)))
                   ((<= left 0) (return-from reduce-indexed-position acc))
                 (setf acc (+ acc x)))))
           (do ((left n (1- left)) (i start (+ i source))) (nil)
             (advance-reduction acc (funcall step acc i))
             (when (eql left 1) (return acc))))
          ((sequence-vector-p source) (reduce-vector-storage step acc state nil))
          (t (raise-clj :bounds "Invalid indexed reduction source")))))

(defun reduce-storage (f init coll storage)
  (let* ((cursor (when (eq storage :cursor) (seq-value coll)))
         (step (binary-callable f)))
    (cond ((eq storage :cursor)
           (loop while (truthy-p cursor) do
             (let* ((state (concrete-cursor-state cursor))
                    (reducer (and (functionp state) (funcall state :reducer))))
               (when (consp state) (return (reduce-indexed-position step init state)))
               (if reducer
                   ;; Only a fully consumed block can supply a raw tail.
                   (multiple-value-bind (result more) (funcall reducer step init)
                     (setf init result cursor (and more (seq-value more))))
                   ;; A lazy seq can delegate to an effectful Seqable.
                   ;; FIRST and NEXT each normalize the current value.
                   (let ((item (if state (funcall state :first) (clj-first cursor))))
                     (advance-reduction init (funcall step init item))
                     (setf cursor (if state (funcall state :next) (clj-next cursor))))))
                 finally (return init)))
          ((eq storage :vector) (reduce-vector-storage step init coll nil))
          ;; FSet owns its traversal loop. Only these callbacks need a nonlocal exit.
          (t (block done
               (flet ((advance (acc item)
                        (advance-reduction acc (funcall step acc item) done)
                        acc))
                 (if (typep storage 'fset:map)
                     (fset:reduce (if (kindp coll :map)
                                      (lambda (acc key val)
                                        (advance acc (entry-value (language-object key) (language-object val))))
                                      (lambda (acc key val)
                                        (declare (ignore val))
                                        (advance acc (language-object key))))
                                  storage :initial-value init)
                     (fset:reduce (lambda (acc item) (advance acc (language-object item)))
                                  storage :initial-value init))))))))

(defcore "reduce-kv" (3 3) (f result coll)
  (if (implements-owner-p coll "clojure.lang.IKVReduce")
      (call-interface "clojure.lang.IKVReduce" "kvreduce" coll f result)
      (reduce-keyed-items f result coll)))

(defun reduce-keyed-items (f result coll)
  (let ((step (ternary-callable f)))
    (if (and (kindp coll :vector) (not (map-entry-p coll)))
        (reduce-vector-storage step result coll t)
        (loop for s = (seq-value coll) then (seq-next s) while s do
          (let ((pair (entry-part (seq-first s) nil)))
            (advance-reduction result (funcall step result (svref pair 0) (svref pair 1))))
          finally (return result)))))
