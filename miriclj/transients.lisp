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

(defun hash-buffer (pairs used)
  (replace (make-array +flat-hash-slots+ :initial-element nil) pairs :end2 used))

(defun open-hash-spill (edit backing)
  ;; Publish the spill before a new key can run user code, even on a
  ;; lookup or removal. Every alias must still name this same table.
  (let ((table (fset2:make-transient (empty-map-storage))))
    (unless (and (eq (editable-backing edit) backing) (not (cadr backing)))
      (raise-clj :transient-access "Transient changed during promotion"))
    (if (zerop (car backing)) (setf (clj-transient-backing edit) table)
        (setf (cadr backing) (cons :scalar table)))
    table))

(defun transient-map-storage (edit backing key)
  ;; Return pairs with their occupied length and matching index, or the
  ;; editable table. Array maps continue to support arbitrary keys.
  (cond ((consp backing)
         (let* ((pairs (checked-hash-root backing t)) (used (car backing)))
           (multiple-value-bind (i opaque) (map-key-index pairs key used t)
             (cond (i (values pairs used i))
                   ;; A previous opaque lookup can have opened an empty
                   ;; spill. Keep filling this block until it is full.
                   ((and (not opaque)
                         (or (not (cadr backing))
                             (and (< used +flat-hash-slots+) (zerop (fset2:size (cdadr backing))))))
                    (values pairs used nil))
                   ((cadr backing) (values (cdadr backing) nil nil))
                   (t (values (open-hash-spill edit backing) nil nil))))))
        (t (let ((used (clj-transient-used edit)))
             (values backing used (and used (map-key-index backing key used nil)))))))

(defun make-transient-value (value)
  (unless (and (collection-p value) (member (collection-kind value) '(:vector :set :map))
               (not (or (map-entry-p value) (subvector-p value) (struct-map-p value)
                        (primitive-vector-p (collection-storage value)) (sorted-collection-p value))))
    (raise-clj :type "Collection does not support transient edits"))
  (let ((kind (collection-kind value)) (storage (collection-storage value)))
    (cond ((and (eq kind :map) (simple-vector-p storage))
           (let ((array (make-array (max +array-map-slots+ (length storage)) :initial-element nil)))
             (replace array storage)
             (%transient :map array (length storage))))
          ((eq kind :vector)
           ;; Detach live object arrays now, even for an unedited handle.
           (%transient kind (vector-buffer (vector-storage-for-update value))))
          ;; Trees are already immutable. Share all their branches and
          ;; spill until the handle replaces its private collection.
          ((consp storage)
           (let* ((pairs (checked-hash-root storage nil)) (used (car storage))
                  (spill (cadr storage)))
             (%transient kind
               (if (hash-branch-p pairs) (%collection kind storage)
                   (list* used (and spill (cons (car spill) (fset2:make-transient (cdr spill))))
                          (hash-buffer pairs used))))))
          (t (%transient kind (fset2:make-transient storage))))))

(defun transient-version-storage (edit version)
  ;; Only tree edits hold a private, metadata-free collection. Pruning
  ;; can leave just the persistent spill or restart with a flat block.
  ;; The hash operations below check a cons root as they use it.
  (let ((kind (clj-transient-kind edit)) (storage (collection-storage version)))
    (unless (and (or (eq kind :map) (eq kind :set))
                 (eq (collection-kind version) kind)
                 (not (or (clj-transient-used edit) (clj-transient-pending-table-update edit)
                          (collection-meta version) (ordered-collection-p version)
                          (map-entry-p version) (subvector-p version) (struct-map-p version)))
                 (or (consp storage) (typep storage 'fset:ch-map)))
      (raise-clj :bounds "Invalid transient hash collection version"))
    storage))

(defun checked-transient-version (edit version)
  ;; Freezing and consuming a source of map entries may skip a hash
  ;; operation entirely. Check the root before either can proceed.
  (let ((storage (transient-version-storage edit version)))
    (when (consp storage) (checked-hash-root storage nil)))
  version)

(defun transient-count (edit)
  (let ((backing (editable-backing edit)) (used (clj-transient-used edit)))
    (cond ((eq :vector (clj-transient-kind edit)) (car backing))
          ((consp backing) (hash-storage-size backing t))
          ((collection-p backing)
           (let ((storage (transient-version-storage edit backing)))
             (if (consp storage) (hash-storage-size storage nil) (fset2:size storage))))
          (used (ash used -1))
          (t (fset2:size backing)))))

(defun transient-lookup (edit key)
  (let ((backing (editable-backing edit)))
    (if (eq :vector (clj-transient-kind edit))
        (let ((i (and (clj-integer-p key) (number-int-value key))))
          (if (and i (<= 0 i) (< i (car backing)))
              (values (vector-item (cdr backing) i) t) (values nil nil)))
        (if (collection-p backing)
            (let ((storage (transient-version-storage edit backing)))
              (if (consp storage) (hash-storage-lookup storage key) (stored-map-lookup storage key)))
            (multiple-value-bind (data used i) (transient-map-storage edit backing key)
              (if used
                  (if i (values (svref data (1+ i)) t) (values nil nil))
                  (stored-map-lookup data key)))))))

(defun transient-invoke (edit args)
  (let ((vector-p (eq :vector (clj-transient-kind edit))))
    (unless (<= 1 (length args) (if vector-p 1 2))
      (raise-clj :arity "Wrong number of arguments for transient lookup"))
    (multiple-value-bind (val found) (transient-lookup edit (first args))
      (cond (found val) (vector-p (raise-clj :bounds "Invalid vector index"))
            (t (second args))))))

(defun transient-block-delete (edit backing pairs i used)
  (let ((last (- used 2)))
    (setf (svref pairs i) (svref pairs last)
          (svref pairs (1+ i)) (svref pairs (1+ last))
          (svref pairs last) nil (svref pairs (1+ last)) nil)
    (cond ((not (consp backing)) (setf (clj-transient-used edit) last))
          ((and (zerop last) (cadr backing)) (setf (clj-transient-backing edit) (cdadr backing)))
          (t (setf (car backing) last)))))

(defun update-transient-table (edit key &optional (val nil put))
  ;; A hash or comparison can edit or freeze this same handle, even
  ;; after a successful lookup. Work on a snapshot and publish only
  ;; while the table is still live and no nested edit has written it.
  (loop for attempt below 2
        for backing = (editable-backing edit)
        for spill = (and (consp backing) (cadr backing))
        for table = (if spill (cdr spill) backing)
        for moved = (and (plusp attempt) spill
                         (map-key-index (cddr backing) key (car backing) t)) do
    ;; A nested edit can empty the spill and insert this key in the block.
    (when moved
      (if put (setf (svref (cddr backing) (1+ moved)) val)
          (transient-block-delete edit backing (cddr backing) moved (car backing)))
      (return))
    (unwind-protect
         (progn
           (setf (clj-transient-pending-table-update edit) t)
           (let* ((old (fset2:make-persistent table))
                  (new (cond (put (fset2:with old (hash-map-key-for-update old key)
                                              (storage-object val)))
                             ((zerop (fset2:size old)) (hash-miss key) old)
                             (t (fset2:less old (storage-object key)))))
                  (next (unless (eq old new) (fset2:make-transient new))))
             (when (and (eq backing (editable-backing edit))
                        (clj-transient-pending-table-update edit)
                        (or (not spill) (eq table (cdr spill))))
               (when next
                 (if spill (setf (cdr spill) next)
                     (setf (clj-transient-backing edit) next)))
               (return))))
      (setf (clj-transient-pending-table-update edit) nil))
    finally (raise-clj :transient-access "Transient changed repeatedly during update")))

(defun transient-table-put (edit backing table key val)
  (let ((spill (and (consp backing) (cadr backing))))
    (when (or (eq (car spill) :mixed) (not (flat-hash-key-p key)))
      (when spill (setf (car spill) :mixed))
      (return-from transient-table-put (update-transient-table edit key val)))
    (multiple-value-bind (candidate found) (hash-map-key-for-update table key)
      (setf (clj-transient-pending-table-update edit) nil)
      (fset2:include! table candidate (storage-object val))
      (when (and (eq (car spill) :scalar) (not found))
        (let ((used (car backing)) (pairs (cddr backing)))
          (add-stored-pair table pairs (- used 2) t)
          (transient-block-delete edit backing pairs (- used 2) used))))))

(defun update-transient-tree (edit key &optional (val nil put))
  ;; Follow UPDATE-TRANSIENT-TABLE's retry rule. An immutable backing
  ;; identifies a complete version, including every edit to its spill.
  ;; A callback may replace it or freeze the handle before publication.
  (loop for attempt below 2
        for old = (editable-backing edit)
        for kind = (clj-transient-kind edit)
        for storage = (transient-version-storage edit old)
        ;; A nested no-op must leave the outer version current. Even
        ;; an unchanged result still needs the live check below.
        for next = (if put
                       (let ((new (hash-assoc storage key val :replace)))
                         (if (eq storage new) old (%collection kind new)))
                       (without-key old key kind)) do
    (#+sbcl sb-sys:without-interrupts #-sbcl miricl-threads:without-interrupts
      (when (eq old (live-transient-backing edit))
        (setf (clj-transient-backing edit) next)
        (return edit)))
    finally (raise-clj :transient-access "Transient changed repeatedly during update")))

(defun transient-put (edit backing key val)
  (when (collection-p backing) (return-from transient-put (update-transient-tree edit key val)))
  (multiple-value-bind (data used i) (transient-map-storage edit backing key)
    (cond (i (unless (and (consp backing) (keep-hash-value-p (svref data (1+ i)) val))
               (setf (svref data (1+ i)) val)))
          ((not used) (transient-table-put edit backing data key val))
          ((and (consp backing) (= used +flat-hash-slots+))
           (transient-table-put edit backing (open-hash-spill edit backing) key val))
          (t
           (when (= used (length data))
             ;; An array map promotes into a new handle. Keep aliases of
             ;; the old one independent, including if this hash signals.
             (unless (flat-hash-prefix-p data used key)
               (let ((map (hash-map-from-slots data used t)))
                 (fset2:include! map (storage-object key) (storage-object val))
                 (return-from transient-put (%transient :map map))))
             (setf data (hash-buffer data used) backing (list* used nil data)
                   edit (%transient :map backing)))
           (setf (svref data used) key (svref data (1+ used)) val)
           (if (consp backing) (setf (car backing) (+ used 2))
               (setf (clj-transient-used edit) (+ used 2)))))
    edit))

(defun transient-assoc (edit key val)
  (let ((backing (editable-backing edit)))
    (case (clj-transient-kind edit)
      (:set (raise-clj :type "assoc! requires a map or vector"))
      (:vector
       (multiple-value-bind (i n) (vector-assoc-position edit key)
         (cond ((= i n) (transient-vector-push edit backing val))
               ((>= i (logand (1- n) -32))
                (setf (svref (vector-buffer-tail (cdr backing)) (logand i 31)) val))
               (t (setf (cdr backing) (vector-storage-with (cdr backing) i val)))))
       edit)
      (t (transient-put edit backing key val)))))

(defun transient-without (edit key kind)
  (let ((backing (editable-backing edit)))
    (unless (eq kind (clj-transient-kind edit)) (raise-clj :type "Expected a transient ~A" kind))
    (when (collection-p backing) (return-from transient-without (update-transient-tree edit key)))
    (multiple-value-bind (data used i) (transient-map-storage edit backing key)
      (cond (i (transient-block-delete edit backing data i used))
            ((not used)
             (if (flat-hash-key-p key)
                 (progn (setf (clj-transient-pending-table-update edit) nil)
                        (fset2:exclude! data (storage-object key)))
                 (update-transient-table edit key)))))
    edit))

(defun transient-conj (edit item)
  (let ((backing (editable-backing edit)))
    (cond ((eq :vector (clj-transient-kind edit)) (transient-vector-push edit backing item))
          ((eq :map (clj-transient-kind edit))
           (when (collection-p backing) (checked-transient-version edit backing))
           (if (kindp item :vector)
               (progn (unless (= 2 (value-count item)) (raise-clj :argument "Map conj! requires a pair"))
                      (transient-assoc edit (value-get item 0) (value-get item 1)))
               (loop for s = (seq-value item) then (seq-next s) while s
                     for entry = (seq-first s)
                     do (setf edit (transient-assoc edit (entry-part entry 0) (entry-part entry 1)))
                     finally (return edit))))
          (t (transient-put edit backing item item)))))

(defcore-forward "transient" (1 1) make-transient-value)
(defcore "persistent!" (1 1) (edit)
  (let* ((backing (editable-backing edit)) (used (clj-transient-used edit))
         (kind (clj-transient-kind edit))
         (result (cond ((eq kind :vector) (%collection :vector (vector-buffer-storage backing)))
                       ((collection-p backing) (checked-transient-version edit backing))
                       (used (%collection :map (subseq backing 0 used)))
                       ((consp backing)
                        (let* ((pairs (checked-hash-root backing t)) (n (car backing))
                               (spill (cadr backing)))
                          (%collection kind
                            (hash-storage (subseq pairs 0 n)
                              (and spill (plusp (fset2:size (cdr spill)))
                                   (cons (car spill) (fset2:make-persistent (cdr spill))))))))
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
(register-core-workers "assoc!" (core-function "assoc!") t nil '(nil nil nil transient-assoc))
(register-core-workers "conj!" (core-function "conj!") t nil '(nil nil transient-conj))
(register-core-workers "dissoc!" (core-function "dissoc!") t nil '(nil nil transient-dissoc))
(register-core-workers "disj!" (core-function "disj!") t nil '(nil nil transient-disj))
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

(defun vector-sequence (v reverse-p)
  (multiple-value-bind (storage size offset) (vector-base-storage v)
    (when (plusp size)
      (let ((start (or offset 0)) (step (if reverse-p -1 1)))
        (indexed-position (if reverse-p (1- (+ start size)) start)
                          size (sequence-vector step storage (not (or reverse-p offset))))))))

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
          (:queue :queue)
          (:vector :vector)
          (:map (and (typep storage '(or simple-vector cons fset:wb-map fset:ch-map)) storage))
          (:set (and (typep storage '(or cons fset:wb-set fset:ch-map)) storage))))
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

(defun collect-vector-item (acc item)
  ;; The initial persistent vector can wrap a live array. Detach only
  ;; once the first item has actually been observed.
  (vector-buffer-push (if (consp acc) acc (vector-buffer (vector-storage-for-update acc))) item))

(defun vector-collector-p (step)
  (or (eq step #'collect-vector-item) (eq step #'transient-vector-conj)))

(defun collect-vector-block (acc block at stride n)
  ;; The first append handles both detaching and rolling over. The rest
  ;; of this checked interval can fill the same tail without another push.
  (let* ((buffer (collect-vector-item acc (if block (svref block at) at)))
         (tail (vector-buffer-tail (cdr buffer)))
         (used (1+ (logand (1- (car buffer)) 31)))
         (more (min (1- n) (- 32 used))) (stop (+ used more)))
    (cond ((null block)
           (do ((j used (1+ j))) ((= j stop))
             (setf (svref tail j) (incf at stride))))
          ((eql stride 1)
           (replace tail block :start1 used :end1 stop :start2 (1+ at)))
          (t (do ((j used (1+ j))) ((= j stop))
               (setf (svref tail j) (svref block (decf at))))))
    (incf (car buffer) more)
    (values buffer (1+ more))))

(defun collect-transient-block (edit block at stride n)
  ;; Publish one tail at a time. No user calls or further source pulls
  ;; occur here. Reacquire the live backing after every scheduling point.
  (#+sbcl sb-sys:without-interrupts #-sbcl miricl-threads:without-interrupts
    (multiple-value-bind (next width)
        (collect-vector-block (live-transient-backing edit) block at stride n)
      (setf (clj-transient-backing edit) next)
      width)))

(defun collect-vector-interval (step acc block at stride n)
  (loop
    (multiple-value-bind (next width)
        (if (eq step #'transient-vector-conj)
            (values acc (collect-transient-block acc block at stride n))
            (collect-vector-block acc block at stride n))
      (when (= n width) (return next))
      (setf acc next)
      (decf n width)
      (incf at (* stride width)))))

(defun reduce-vector-storage (step init coll keyed)
  ;; A direct vector, subvector or checked indexed suffix selects [start,end).
  ;; Keep traversal local, even when a nested callback reuses the cursor.
  (let* ((source (when (consp coll) (position-source coll)))
         (storage (if source (sequence-vector-storage source) (vector-base-storage coll)))
         (flat (simple-vector-p storage)) (primitive (primitive-vector-p storage))
         (size (unless source (vector-storage-size storage)))
         (start 0) (end size) (stride 1))
    (cond (source
           (setf stride (sequence-vector-step source))
           (multiple-value-setq (start end size)
             (checked-vector-interval storage (position-index coll) (position-count coll) stride)))
          ((subvector-p coll)
           (setf start (subvector-start coll) end (subvector-end coll))))
    (when (= start end) (return-from reduce-vector-storage init))
    ;; Cache the checked tree layout, never a later leaf or element.
    (multiple-value-bind (shift root tail)
        (unless (or flat primitive) (checked-vector-shift storage))
      (let* ((cutoff (and tail (- size (length tail))))
             (backward (eql stride -1)) (origin start)
             (collect (and (not keyed) (vector-collector-p step)))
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
                 (block (cond (flat storage) (primitive (primitive-vector-items storage at))
                              ((>= at cutoff) tail)
                              (t (vector-branch root shift at))))
                 (first (if flat at (logand at 31)))
                 (n (min (- end start) (if backward (1+ first) (- (length block) first))))
                 (stop (if backward (- first n) (+ first n)))
                 (base (when keyed (- at first origin))))
            (unless (plusp n)
              (raise-clj :bounds "No vector elements at index ~D in block of length ~D" at (length block)))
            (when collect
              (setf init (collect-vector-interval step init block first stride n)
                    first stop))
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
  (multiple-value-bind (source start n) (checked-indexed-position state)
    (unless (integerp source)
      (return-from reduce-indexed-position (reduce-vector-storage step acc state nil)))
    (when (vector-collector-p step)
      (return-from reduce-indexed-position (collect-vector-interval step acc nil start source n)))
    ;; Compare the captured binary workers shared by +, +' and -, -'.
    ;; A held Var must still look up its binding on each call.
    (let ((subtract (eq step #'clj-subtract)))
      (when (and (or subtract (eq step #'clj-add))
                 (typep acc '(signed-byte 63)) (typep start '(signed-byte 32))
                 (typep source '(signed-byte 33)))
        (let ((end (+ start (* (1- n) source))))
          ;; Every prefix has magnitude at most 2^62 + n*2^31 < 2^63.
          ;; The product is even since odd N implies like-parity endpoints.
          (when (typep end '(signed-byte 32))
            (let ((sum (ash (* n (+ start end)) -1)))
              (return-from reduce-indexed-position (if subtract (- acc sum) (+ acc sum))))))))
    (do ((left n (1- left)) (i start (+ i source))) (nil)
      (advance-reduction acc (funcall step acc i))
      (when (eql left 1) (return acc)))))

(defun suffix-reducer (operator owner cursor)
  ;; Only the captured recursive definition can consume REST privately.
  ;; A delegated seq can still be deferred after FIRST. Leave its REST live.
  (when (eq operator owner)
    (let ((state (concrete-cursor-state cursor)))
      (when (functionp state) (funcall state :suffix-reducer)))))

(defun reduce-storage (f init coll storage)
  (let* ((cursor (when (eq storage :cursor) (seq-value coll)))
         (step (binary-callable f)))
    ;; Only the captured primitive cannot expose an intermediate vector.
    ;; An explicit Var or a user reducer keeps its ordinary callbacks.
    (if (and (eq step #'conj-one) (kindp init :vector)
             (not (or (subvector-p init) (map-entry-p init)
                      (primitive-vector-p (collection-storage init)))))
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

(defun reduce-table (step result storage kind)
  ;; Only the callbacks under FSet's traversal need a nonlocal exit.
  (flet ((advance (acc item)
           (advance-reduction acc (funcall step acc item) reduce-table)
           acc))
    (if (typep storage 'fset:map)
        (fset:reduce (case kind
                       (:map (lambda (acc key val)
                               (advance acc (entry-value (language-object key) (language-object val)))))
                       (:set (lambda (acc key val)
                               (declare (ignore val))
                               (advance acc (language-object key))))
                       (t (lambda (acc key val)
                            (advance-reduction acc (funcall step acc (language-object key)
                                                            (language-object val)) reduce-table)
                            acc)))
                     storage :initial-value result)
        (fset:reduce (lambda (acc item) (advance acc (language-object item)))
                     storage :initial-value result))))

(defun reduce-pairs (step result storage kind)
  ;; Sets expose the original key, maps a fresh entry. Keyed reduction
  ;; can pass the two slots directly. Consume no further pair on REDUCED.
  (let* ((pairs (if (consp storage) (checked-hash-root storage nil) storage))
         (path (and (consp storage) (hash-block-path pairs)))
         (spill (and (consp storage) (cadr storage))))
    (when path (multiple-value-setq (pairs path) (next-hash-block path)))
    (loop while pairs do
      (unless (evenp (length pairs)) (raise-clj :bounds "Incomplete map entry"))
      (loop for i from 0 below (length pairs) by 2
            for key = (svref pairs i) do
              (advance-reduction result
                (case kind
                  (:set (funcall step result key))
                  (:map (funcall step result (entry-value key (svref pairs (1+ i)))))
                  (t (funcall step result key (svref pairs (1+ i))))) reduce-pairs))
      (unless path (return))
      (multiple-value-setq (pairs path) (next-hash-block path)))
    (if spill (reduce-table step result (cdr spill) kind) result)))

(defun reduce-queue (step acc state)
  ;; Walk batches directly. A reduced result must stop before forcing
  ;; the next reversal, even at the last element of a batch.
  (flet ((consume (batch)
           (dolist (item batch)
             (advance-reduction acc (funcall step acc item) reduce-queue))))
    (consume (queue-front state))
    (loop for middle = (queue-middle state) then (queue-drop middle)
          while middle do (consume (queue-batch middle)))
    (consume (reverse (queue-rear state)))
    acc))

(defun reduce-storage-steps (step init coll storage cursor)
  (cond ((eq storage :cursor)
         ;; The initial cursor and NEXT results have already gone through
         ;; SEQ. Only link tails and completed blocks need normalization.
         (loop with raw = nil do
           (let* ((packet nil)
                  (state (when raw
                           (with-pull-storage (cursor body packet)
                             (progn (unless body (return-from reduce-storage-steps init)) nil)
                             (progn (setf cursor (seq-from-collection cursor)) nil)))))
             ;; A delegated projection may itself be lazy. Leave it for
             ;; the independent FIRST and NEXT calls below.
             (unless state
               (unless (truthy-p cursor) (return init))
               (setf state (concrete-cursor-state cursor)))
             (cond (packet
                    (advance-reduction init (funcall step init (car state)))
                    (setf cursor (cdr state) raw t))
                   ((consp state)
                    (unless (sequence-link-p state) (return (reduce-indexed-position step init state)))
                    ;; Do not even ask for a sequence until the step has
                    ;; returned and declined early termination.
                    (let ((pair (sequence-link-data state)))
                      (advance-reduction init (funcall step init (car pair)))
                      (setf cursor (ordinary-pull-result (cdr pair)) raw t)))
                   (state
                    (let ((reducer (funcall state :reducer)))
                      (if reducer
                          ;; Only a fully consumed block can supply a raw tail.
                          (multiple-value-bind (result more) (funcall reducer step init)
                            (setf init result cursor (ordinary-pull-result more) raw more))
                          (progn
                            (advance-reduction init (funcall step init (funcall state :first)))
                            (setf cursor (funcall state :next) raw nil)))))
                   (t
                    (advance-reduction init (funcall step init (clj-first cursor)))
                    (setf cursor (clj-next cursor) raw nil))))))
        ((eq storage :queue) (reduce-queue step init (collection-storage coll)))
        ((eq storage :vector) (reduce-vector-storage step init coll nil))
        ((or (simple-vector-p storage) (consp storage))
         (reduce-pairs step init storage (collection-kind coll)))
        ;; A suffix reducer owns the entire interval, with no raw tail.
        ((functionp storage) (funcall storage step init))
        (t (reduce-table step init storage (collection-kind coll)))))

(defcore "reduce-kv" (3 3) (f result coll)
  (if (implements-owner-p coll "clojure.lang.IKVReduce")
      (call-interface "clojure.lang.IKVReduce" "kvreduce" coll f result)
      (reduce-keyed-items f result coll)))

(defun reduce-keyed-items (f result coll)
  (let ((step (ternary-callable f)))
    (when (kindp coll :map)
      (let ((storage (reducible-storage coll)))
        (cond ((or (simple-vector-p storage) (consp storage))
               (return-from reduce-keyed-items (reduce-pairs step result storage :keyed)))
              ((typep storage 'fset:ch-map)
               (return-from reduce-keyed-items (reduce-table step result storage :keyed))))))
    (if (and (kindp coll :vector) (not (map-entry-p coll)))
        (reduce-vector-storage step result coll t)
        (loop for s = (seq-value coll) then (seq-next s) while s do
          (let ((pair (entry-part (seq-first s) nil)))
            (advance-reduction result (funcall step result (svref pair 0) (svref pair 1))))
          finally (return result)))))
