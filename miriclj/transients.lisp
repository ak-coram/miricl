;;;; Editable collections, persistent vector views and keyed reductions.
(in-package :miriclj)

(eval-when (:compile-toplevel :execute)
  (defmacro live-transient-backing (edit)
    `(or (clj-transient-backing ,edit)
         (raise-clj :transient-access "Transient used after persistent!"))))

(defun editable-backing (value)
  (unless (clj-transient-p value) (raise-clj :type "Expected a transient collection"))
  (live-transient-backing value))

;; (logical count . storage) owns the last block. Its storage has a full
;; 32-slot tail even when partly occupied. Older blocks are immutable.
(defun vector-buffer (storage)
  (let ((tail (make-array 32 :initial-element nil)))
    (if (simple-vector-p storage)
        (cons (length storage) (replace tail storage))
        (multiple-value-bind (shift root items) (checked-vector-shift storage)
          (let ((n (vector-tree-size storage)))
            (cons n (%vector-tree (+ (- n (length items)) 32) shift root (replace tail items))))))))

(defun vector-buffer-tail (storage)
  (if (simple-vector-p storage) storage (vector-tree-tail storage)))

(defun vector-buffer-push (buffer item)
  (let* ((n (car buffer)) (storage (cdr buffer)) (i (logand n 31)))
    (if (and (zerop i) (plusp n))
        ;; Publish a new count and block together on rollover.
        (let ((next (make-array 32 :initial-element nil)))
          (setf (svref next 0) item)
          (cons (1+ n)
                (if (simple-vector-p storage)
                    (vector-push-tail n 5 nil storage next)
                    (multiple-value-bind (shift root tail) (checked-vector-shift storage)
                      (vector-push-tail n shift root tail next)))))
        (progn
          (setf (svref (vector-buffer-tail storage) i) item (car buffer) (1+ n))
          buffer))))

(eval-when (:compile-toplevel :execute)
  (defmacro transient-vector-push (edit buffer item)
    ;; Reuse the backing already checked for this edit. Only rollover
    ;; replaces it, and every alias must see the replacement on return.
    (let ((owner (gensym)) (old (gensym)) (next (gensym)))
      `(let* ((,owner ,edit) (,old ,buffer) (,next (vector-buffer-push ,old ,item)))
         (unless (eq ,old ,next) (setf (clj-transient-backing ,owner) ,next))
         ,owner))))

(defun transient-vector-conj (edit item)
  ;; A source pull can edit or freeze the same handle between steps.
  (transient-vector-push edit (live-transient-backing edit) item))

(defun vector-buffer-storage (buffer)
  (let ((n (car buffer)) (storage (cdr buffer)))
    (if (simple-vector-p storage)
        (subseq storage 0 n)
        (multiple-value-bind (shift root tail) (checked-vector-shift storage)
          (%vector-tree n shift root (subseq tail 0 (1+ (logand (1- n) 31))))))))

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
           ;; Detach live object arrays now, even for an unedited handle.
           (%transient kind (vector-buffer (vector-storage-for-update value))))
          (t (%transient kind (fset2:make-transient storage))))))

(defun transient-count (edit)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (cond (used (ash used -1)) ((eq :vector (clj-transient-kind edit)) (car backing))
          (t (fset2:size backing)))))

(defun transient-lookup (edit key)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (cond (used (let ((i (array-map-index backing key used)))
                  (if i (values (aref backing (1+ i)) t) (values nil nil))))
          ((eq :vector (clj-transient-kind edit))
           (let ((i (and (clj-integer-p key) (number-int-value key))))
             (if (and i (<= 0 i) (< i (car backing)))
                 (values (vector-item (cdr backing) i) t) (values nil nil))))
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
           (let ((i (array-map-index backing key used)))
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
           (multiple-value-bind (i n) (vector-assoc-position edit key)
             (cond ((= i n) (transient-vector-push edit backing val))
                   ((>= i (logand (1- n) -32))
                    (setf (svref (vector-buffer-tail (cdr backing)) (logand i 31)) val))
                   (t (setf (cdr backing) (vector-storage-with (cdr backing) i val))))))
          (t (fset2:include! backing (hash-map-key-for-update backing key) (storage-object val))))
    edit))

(defun transient-without (edit key kind)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (unless (eq kind (clj-transient-kind edit)) (raise-clj :type "Expected a transient ~A" kind))
    (if used
        (let ((i (array-map-index backing key used)) (last (- used 2)))
          (when i
            (setf (aref backing i) (aref backing last)
                  (aref backing (1+ i)) (aref backing (1+ last))
                  (aref backing last) nil (aref backing (1+ last)) nil
                  (clj-transient-used edit) last)))
        (fset2:exclude! backing (storage-object key)))
    edit))

(defun transient-conj (edit item)
  (let ((backing (editable-backing edit)))
    (cond ((eq :vector (clj-transient-kind edit)) (transient-vector-push edit backing item))
          ((eq :map (clj-transient-kind edit))
           (if (kindp item :vector)
               (progn (unless (= 2 (value-count item)) (raise-clj :argument "Map conj! requires a pair"))
                      (transient-assoc edit (value-get item 0) (value-get item 1)))
               (loop for s = (seq-value item) then (seq-next s) while s
                     for entry = (seq-first s)
                     do (setf edit (transient-assoc edit (entry-part entry 0) (entry-part entry 1)))
                     finally (return edit))))
          (t (fset2:include! backing (hash-map-key-for-update backing item) (storage-object item)) edit))))

(defcore-forward "transient" (1 1) make-transient-value)
(defcore "persistent!" (1 1) (edit)
  (let* ((backing (editable-backing edit)) (used (clj-transient-used edit))
         (kind (clj-transient-kind edit))
         (result (cond (used (%collection :map (subseq backing 0 used)))
                       ((eq kind :vector) (%collection :vector (vector-buffer-storage backing)))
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
    (let ((i (1- (car backing))))
      (when (minusp i) (raise-clj :bounds "Cannot pop an empty vector"))
      (if (and (plusp i) (zerop (logand i 31)))
          ;; The previous full block might still belong to a persistent
          ;; ancestor. Detach it before another edit can reach the block.
          (setf (clj-transient-backing edit) (vector-buffer (vector-storage-pop (vector-buffer-storage backing))))
          (setf (car backing) i (svref (vector-buffer-tail (cdr backing)) (logand i 31)) nil)))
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
      (when (vectorp (array-elements coll)) :cursor)))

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

(defun collect-vector-item (acc item)
  ;; The initial persistent vector can wrap a live array. Detach only
  ;; once the first item has actually been observed.
  (vector-buffer-push (if (consp acc) acc (vector-buffer (vector-storage-for-update acc))) item))

(defun reduce-storage (f init coll storage)
  (let* ((cursor (when (eq storage :cursor) (seq-value coll)))
         (step (binary-callable f)))
    ;; Only the captured primitive cannot expose an intermediate vector.
    ;; An explicit Var or a user reducer keeps its ordinary callbacks.
    (if (and (eq step #'conj-one) (kindp init :vector)
             (not (or (subvector-p init) (map-entry-p init))))
        (let ((result (reduce-storage-steps #'collect-vector-item init coll storage cursor)))
          (if (eq result init) init
              (%collection :vector (vector-buffer-storage result) (value-meta init))))
        ;; The exact primitive returns the same vector handle. Its kind
        ;; is stable, but even a frozen handle is valid for an empty walk.
        (reduce-storage-steps
         (if (and (eq step #'transient-conj) (clj-transient-p init)
                  (eq :vector (clj-transient-kind init)))
             #'transient-vector-conj step)
         init coll storage cursor))))

(defun reduce-storage-steps (step init coll storage cursor)
  (cond ((eq storage :cursor)
         (loop while (truthy-p cursor) do
           (let ((state (concrete-cursor-state cursor)))
             (cond ((consp state)
                    (unless (sequence-link-p state) (return (reduce-indexed-position step init state)))
                    ;; Do not even ask for a sequence until the step has
                    ;; returned and declined early termination.
                    (let ((pair (sequence-link-data state)))
                      (advance-reduction init (funcall step init (car pair)))
                      (setf cursor (seq-value (cdr pair)))))
                   (state
                    (let ((reducer (funcall state :reducer)))
                      (if reducer
                          ;; Only a fully consumed block can supply a raw tail.
                          (multiple-value-bind (result more) (funcall reducer step init)
                            (setf init result cursor (and more (seq-value more))))
                          (progn
                            (advance-reduction init (funcall step init (funcall state :first)))
                            (setf cursor (funcall state :next))))))
                   (t
                    ;; FIRST and NEXT each normalize a delegated lazy cursor.
                    (advance-reduction init (funcall step init (clj-first cursor)))
                    (setf cursor (clj-next cursor)))))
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
                                storage :initial-value init)))))))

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
