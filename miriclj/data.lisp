(in-package #:miriclj)

(defstruct clj-object)

(define-condition clj-error (error)
  ((category :initarg :category :reader clj-error-category)
   (message :initarg :message :reader clj-error-message)
   (data :initarg :data :initform nil :reader clj-error-data)
   (cause :initarg :cause :initform nil :reader clj-error-cause)
   (proxy :initform nil :accessor clj-error-proxy))
  (:report (lambda (condition stream)
             (let ((message (clj-error-message condition)))
               (if (stringp message) (write-string message stream)
                   (princ (clj-error-category condition) stream))))))

(setf (documentation 'clj-error 'type) "A Clojure error with a category, message and optional data or cause."
      (documentation 'clj-error-category 'function) "Return the keyword identifying the kind of Clojure error."
      (documentation 'clj-error-message 'function) "Return the message associated with a Clojure error."
      (documentation 'clj-error-data 'function) "Return the error's attached data, or NIL if absent."
      (documentation 'clj-error-cause 'function) "Return the cause of the Clojure error, or NIL if absent.")

(defun raise-clj (category control &rest arguments)
  (error 'clj-error :category category :message (apply #'format nil control arguments)))

(defun signal-condition-value (value fatal &optional restarts)
  (unless (typep value 'condition) (raise-clj :type "Expected a condition"))
  (flet ((deliver () (if fatal (error value) (signal value))))
    (if restarts (with-condition-restarts value restarts (deliver)) (deliver))))

(defun throw-value (value &optional restarts)
  (unless (typep value 'clj-error)
    (setf value (or (foreign-throw value) (raise-clj :type "throw requires an exception"))))
  (signal-condition-value value t restarts))

(defun assertion-failed (test &optional (message nil supplied))
  (if supplied (raise-clj :assertion "Assert failed: ~A~%~A" (string-values (list message)) (pr-value test))
      (raise-clj :assertion "Assert failed: ~A" (pr-value test))))

(defun exception-matches-p (condition catch-name)
  (and (typep condition 'clj-error)
       (or (member catch-name '("default" ":default") :test #'string=)
           (let ((class (builtin-class-key catch-name)))
             (and class (nominal-subclass-p (language-class condition) class)))
           (and (not (member (clj-error-category condition) '(:assertion :transient-access)))
                (equal catch-name "miriclj/Exception"))
           (and (eq (clj-error-category condition) :ex-info)
                (member catch-name '("ExceptionInfo" "clojure.lang.ExceptionInfo"
                                     "miriclj/ExceptionInfo") :test #'string=))
           (and (eq (clj-error-category condition) :bounds)
                (string= catch-name "IndexOutOfBoundsException"))
           (and (eq (clj-error-category condition) :arithmetic)
                (string= catch-name "ArithmeticException")))))

(defmacro clj-nil-p (form)
  (let ((value (gensym)))
    `(let ((,value ,form)) (or (null ,value) (eq ,value :js-undefined)))))
(defun truthy-p (value) (and (not (clj-nil-p value)) (not (eq value :false))))
(defmacro clj-bool (predicate) `(if ,predicate t :false))

;; Long, BigInt, Ratio, Double/Float and BigDecimal have distinct Clojure
;; contracts even when the underlying mathematical values coincide.
(defstruct (clj-bigint (:constructor make-bigint (integer))) integer)
(defstruct (clj-decimal (:constructor make-decimal (unscaled scale))) unscaled scale)
(defstruct (clj-uuid (:constructor make-clj-uuid (text))) text)
(defstruct (clj-instant (:constructor make-clj-instant (nanos))) nanos)

(defun instant-nanos-p (n)
  (typep n '(integer -8640000000000000000000 8640000000000000000000)))

(defun clj-instant-millis (instant)
  (values (floor (clj-instant-nanos instant) 1000000)))

(defmethod make-load-form ((value clj-uuid) &optional environment)
  (declare (ignore environment))
  `(make-clj-uuid ,(clj-uuid-text value)))
(defmethod make-load-form ((value clj-instant) &optional environment)
  (declare (ignore environment))
  `(make-clj-instant ,(clj-instant-nanos value)))

(defmethod make-load-form ((value clj-bigint) &optional environment)
  (declare (ignore environment))
  `(make-bigint ,(clj-bigint-integer value)))
(defmethod make-load-form ((value clj-decimal) &optional environment)
  (declare (ignore environment))
  `(make-decimal ,(clj-decimal-unscaled value) ,(clj-decimal-scale value)))

(defun clj-number-p (x) (or (realp x) (clj-bigint-p x) (clj-decimal-p x)))
(defun clj-integer-p (x) (or (integerp x) (clj-bigint-p x)))
(defun integer-magnitude (x) (if (clj-bigint-p x) (clj-bigint-integer x) x))
(defmacro integer-literal (number &optional big)
  (let ((n (gensym)))
    `(let ((,n ,number))
       (if (or ,big (not (typep ,n '(signed-byte 64)))) (make-bigint ,n) ,n))))

(defun ieee-bits (x)
  #+sbcl (if (typep x 'single-float)
             (ldb (byte 32 0) (sb-kernel:single-float-bits x))
             (ldb (byte 64 0) (sb-kernel:double-float-bits x)))
  #-sbcl (miricl:float-bits x))

(defun ieee-float (bits &optional (prototype 0d0))
  #+sbcl (flet ((signed-word (n) (if (logbitp 31 n) (- n #x100000000) n)))
           (if (typep prototype 'single-float)
               (sb-kernel:make-single-float (signed-word bits))
               (sb-kernel:make-double-float (signed-word (ash bits -32)) (ldb (byte 32 0) bits))))
  #-sbcl (miricl:bits-float bits prototype))

(defun float-special (x)
  (when (floatp x)
    (let* ((bits (ieee-bits x)) (single (typep x 'single-float))
           (magnitude (logand bits (if single #x7fffffff #x7fffffffffffffff)))
           (inf (if single #x7f800000 #x7ff0000000000000)))
      (cond ((> magnitude inf) :nan)
            ((= magnitude inf) (if (= magnitude bits) :positive-infinity :negative-infinity))))))

(defun special-float (kind &optional (prototype 0d0))
  (ieee-float (if (typep prototype 'single-float)
                  (ecase kind (:nan #x7fc00000) (:positive-infinity #x7f800000) (:negative-infinity #xff800000))
                  (ecase kind (:nan #x7ff8000000000000) (:positive-infinity #x7ff0000000000000)
                              (:negative-infinity #xfff0000000000000)))
              prototype))

;; FSet accepts EQL before calling the key or value comparator. MIRICL EQL
;; compares float bits, whereas Clojure hash collections distinguish two
;; independently boxed NaNs. Keep the actual float as the identity token.
(defstruct (stored-nan (:constructor make-stored-nan (float))) float)
(defmethod make-load-form ((value stored-nan) &optional environment)
  (declare (ignore environment))
  `(make-stored-nan ,(stored-nan-float value)))

(defun storage-object (value)
  (if (eq (float-special value) :nan) (make-stored-nan value) value))

(defun language-object (value)
  (if (stored-nan-p value) (stored-nan-float value) value))

;; In a two-argument constructor the name itself may contain a slash.
(defun namespace-separator (text)
  (and (> (length text) 1) (position #\/ text)))
(defstruct (named-value (:constructor %name (kind text &optional meta (separator (namespace-separator text)))))
  kind text meta separator)
(defvar *keywords* (make-hash-table :test 'equal))
#+sbcl (defvar *keyword-intern-lock* (sb-thread:make-mutex))
(defun keyword-value (spelling &optional (separator (namespace-separator spelling)))
  (let ((key (if (eql separator (namespace-separator spelling)) spelling (cons separator spelling))))
    (or (gethash key *keywords*)
        (let ((new (%name :keyword spelling nil separator)))
          ;; Another thread can publish while we allocate the candidate.
          (flet ((publish ()
                   (or (gethash key *keywords*) (setf (gethash key *keywords*) new))))
            #+sbcl (sb-sys:without-interrupts (sb-thread:with-mutex (*keyword-intern-lock*) (publish)))
            #-sbcl (miricl-threads:without-interrupts (publish)))))))

(defun construct-name (kind value name two-arguments)
  (cond (two-arguments
         (unless (and (or (null value) (stringp value)) (stringp name))
           (raise-clj :type "Expected a namespace string or nil and a name string"))
         (let ((text (if value (concatenate 'string value "/" name) name))
               (separator (and value (length value))))
           (if (eq kind :keyword) (keyword-value text separator) (%name kind text nil separator))))
        ((named-value-p value)
         (cond ((eq kind (named-value-kind value)) value)
               ((eq kind :keyword) (keyword-value (named-value-text value) (named-value-separator value)))
               (t (%name kind (named-value-text value) nil (named-value-separator value)))))
        ((stringp value) (if (eq kind :keyword) (keyword-value value) (%name kind value)))
        ((eq kind :keyword) nil)
        ((clj-var-p value) (%name :symbol (clj-var-qualified-name value)))
        (t (raise-clj :type "No conversion to symbol"))))

(defstruct (collection (:constructor %collection (kind storage &optional meta)))
  kind storage meta)
(defstruct (reference-array (:constructor make-reference-array (component elements)))
  component elements)

(defun array-elements (value)
  (if (reference-array-p value) (reference-array-elements value) value))
(defstruct (ordered-collection (:include collection)
                               (:constructor %ordered-collection (kind storage meta comparator)))
  comparator)

(defun map-or-set-with-storage (collection kind storage meta)
  (if (ordered-collection-p collection)
      (%ordered-collection kind storage meta (ordered-collection-comparator collection))
      (%collection kind storage meta)))
(defstruct (map-entry (:include collection (kind :vector)) (:constructor %map-entry (storage))))
(defstruct (subvector (:include collection (kind :vector))
                      (:constructor %subvector (storage start end &optional meta)))
  start end)
(defstruct (clj-transient (:constructor %transient (kind backing &optional used)))
  kind backing used pending-table-update)
(defclass clj-meta-object ()
  ((metadata :initform nil :accessor object-meta)))
(defclass clj-record (clj-meta-object)
  ((extensions :initform nil :accessor record-extensions)))
(defclass clj-reified (clj-meta-object)
  ((workers :accessor reified-workers)))

(defun record-value-p (object) (typep object 'clj-record))
(defun map-value-p (object) (or (kindp object :map) (record-value-p object)))
(defun entry-value (key val) (%map-entry (vector key val)))
(defstruct (list-link (:constructor list-link (head tail count))) head tail count)
(defparameter *empty-list* (%collection :list nil))

;; Keep the empty prototypes private, separate even from *EMPTY-LIST*.
;; Only a fresh copy receives storage. Metadata and included structures
;; still go through their own constructors.
(eval-when (:compile-toplevel :execute)
  (defmacro define-collection-wrapper (name prototype kind empty)
    `(progn
       (defparameter ,prototype (%collection ,kind ,empty))
       (defun ,name (storage)
         (let ((result (copy-collection ,prototype)))
           (setf (collection-storage result) storage)
           result)))))

(define-collection-wrapper sequence-wrapper *sequence-prototype* :seq nil)
(define-collection-wrapper list-wrapper *list-prototype* :list nil)
(define-collection-wrapper map-wrapper *map-prototype* :map #())

(defstruct (clj-function (:constructor make-clj-function
                            (name fixed variadic limit &optional meta receiver-arities)))
  name fixed variadic limit meta receiver-arities)
;; Publish the two persistent tables together. Each update installs a new
;; (methods . preferences) pair that readers can validate by identity.
(defstruct clj-multifn name dispatch default hierarchy tables (state (make-reference-state)))

(defun kindp (object kind)
  (and (collection-p object) (eq (collection-kind object) kind)))

(defun seq-value-p (value)
  (and (collection-p value) (member (collection-kind value) '(:list :seq :vector :queue))))

(defun value-meta (value)
  (cond ((collection-p value) (collection-meta value))
        ((named-value-p value) (named-value-meta value))
        ((clj-function-p value) (clj-function-meta value))
        ((typep value 'clj-meta-object) (object-meta value))
        ((and (fboundp 'clj-var-p) (clj-var-p value)) (var-metadata value))
        ((and (fboundp 'clj-namespace-p) (clj-namespace-p value)) (clj-namespace-meta value))
        ((and (fboundp 'watched-state) (or (clj-atom-p value) (clj-agent-p value) (clj-ref-p value)))
         (reference-state-meta (watched-state value)))))

(defun with-value-meta (value meta)
  (unless (or (null meta) (map-value-p meta))
    (raise-clj :type "Metadata must be a map or nil"))
  (cond ((map-entry-p value) (raise-clj :type "Map entries do not support metadata"))
        ((subvector-p value)
         (%subvector (collection-storage value) (subvector-start value) (subvector-end value) meta))
        ((ordered-collection-p value)
         (%ordered-collection (collection-kind value) (collection-storage value) meta
                              (ordered-collection-comparator value)))
        ((collection-p value)
         (%collection (collection-kind value) (collection-storage value) meta))
        ((and (named-value-p value) (eq (named-value-kind value) :symbol))
         (%name :symbol (named-value-text value) meta (named-value-separator value)))
        ((clj-function-p value)
         (make-clj-function (clj-function-name value) (clj-function-fixed value)
                            (clj-function-variadic value) (clj-function-limit value) meta
                            (clj-function-receiver-arities value)))
        ((typep value 'clj-meta-object) (copy-object-with-meta value meta))
        ((and (functionp value) (not (implements-owner-p value "clojure.lang.IFn")))
         (make-clj-function nil nil (lambda (args) (apply-values value args)) 0 meta))
        (t (raise-clj :type "Value does not support metadata"))))

(defun empty-map-storage ()
  ;; Value identity matters when replacing a value with one carrying new metadata.
  (fset2:empty-ch-map :default nil :key-compare-fn-name 'value-compare
                      :val-compare-fn-name 'fset:eql-compare))

(defun empty-set-storage () (fset2:empty-ch-set :compare-fn-name 'value-compare))

;; One block of key/value pairs bounds scans and persistent copies.
;; (USED SPILL . PAIRS) distinguishes these hash collections from array
;; maps. A transient can open a spill for an opaque lookup or removal.
;; Its table holds exactly the keys outside that block. New scalar keys
;; drain a scalar-only block into a scalar-only table one pair at a time.
;; Stop moving pairs once the table can contain keys with observable
;; hashing. The block holds actual entries and needs no cached hashes.
(defconstant +flat-hash-slots+ 32)

(defun empty-hash-storage () (list* 0 nil #()))

(defun flat-hash-pairs (storage edit)
  (let* ((used (car storage))
         (spill (and (consp (cdr storage)) (cadr storage)))
         (pairs (and (consp (cdr storage)) (cddr storage))))
    (unless (and (simple-vector-p pairs) (integerp used)
                 (<= 0 used +flat-hash-slots+) (evenp used)
                 (= (length pairs) (if edit +flat-hash-slots+ used))
                 (or (null spill)
                     (and (plusp used) (consp spill) (member (car spill) '(:scalar :mixed))
                          (if edit (typep (cdr spill) 'fset:transient-ch-map)
                              (typep (cdr spill) 'fset:ch-map)))))
      (raise-clj :bounds "Invalid hash collection storage"))
    pairs))

(defun flat-hash-size (storage edit)
  (flat-hash-pairs storage edit)
  (+ (ash (car storage) -1) (if (cadr storage) (fset2:size (cdadr storage)) 0)))

(defun sorted-collection-p (value)
  (and (collection-p value)
       (typep (collection-storage value) '(or fset:wb-map fset:wb-set))))

;; Short vectors are simple-vectors. Larger ones keep the last 1..32
;; elements in a tail and full blocks in a dense 32-way tree. SHIFT selects
;; the five index bits for the root. Only the rightmost path can be short.
(defstruct (vector-tree (:constructor %vector-tree (size shift root tail)))
  size shift root tail)

(defun vector-tree-from-array (array)
  ;; Build whole blocks directly, detaching even the first one. VEC can
  ;; supply a live object array of any length as the source of an edit.
  (let* ((size (length array)) (end (logand (1- size) -32)) (shift 5))
    (labels ((build (start stop bits)
               (if (zerop bits) (subseq array start stop)
                   (let* ((stride (ash 1 bits))
                          (node (make-array (ceiling (- stop start) stride))))
                     (loop for i below (length node) for offset from start by stride do
                       (setf (svref node i) (build offset (min stop (+ offset stride)) (- bits 5))))
                     node))))
      (loop while (> end (ash 32 shift)) do (incf shift 5))
      (%vector-tree size shift (build 0 end shift) (subseq array end)))))

(defun vector-value (items)
  (let ((array (make-array (length items) :initial-contents items)))
    (%collection :vector (if (> (length array) 32) (vector-tree-from-array array) array))))

(defun vector-storage-for-update (value)
  (let ((storage (collection-storage value)))
    (if (and (simple-vector-p storage) (> (length storage) 32))
        (vector-tree-from-array storage)
        storage)))

(defun checked-vector-shift (tree)
  ;; Restored slots can be malformed. Bound descent before shifting an
  ;; index or recursively subtracting five, and check just the path in use.
  (let ((shift (vector-tree-shift tree)) (size (vector-tree-size tree))
        (tail (vector-tree-tail tree)) (root (vector-tree-root tree)))
    (unless (and (member shift '(5 10 15 20 25 30))
                 (typep size '(integer 33 *))
                 (simple-vector-p tail) (= (length tail) (1+ (logand 31 (1- size))))
                 (simple-vector-p root) (<= (if (= shift 5) 1 2) (length root) 32)
                 (= (length root) (1+ (ash (- size 33) (- shift)))))
      (raise-clj :bounds "Invalid vector tree size, height or block layout"))
    ;; Return the same checked references so a traversal can retain them.
    (values shift root tail)))

(defun vector-branch (node shift index)
  (loop for bits downfrom shift above 0 by 5
        for i = (logand 31 (ash index (- bits))) do
    (unless (and (simple-vector-p node) (< i (length node)) (<= (length node) 32))
      (raise-clj :bounds "Invalid vector branch at index ~D" index))
    (setf node (svref node i)))
  (unless (and (simple-vector-p node) (= 32 (length node)))
    (raise-clj :bounds "Invalid vector block at index ~D" index))
  node)

(defun vector-block (tree index)
  (multiple-value-bind (shift root tail) (checked-vector-shift tree)
    (if (>= index (- (vector-tree-size tree) (length tail))) tail
        (vector-branch root shift index))))

(defun vector-item (storage index)
  (if (simple-vector-p storage) (svref storage index)
      (svref (vector-block storage index) (logand 31 index))))

(defun vector-base-storage (value)
  ;; A view always names the original vector. Return its live backing,
  ;; the visible length and an offset only for views, including offset 0.
  (let* ((view (subvector-p value))
         (base (if view (collection-storage value) value)))
    (when (and view (or (not (kindp base :vector)) (subvector-p base)))
      (raise-clj :bounds "Invalid subvector parent"))
    (let* ((storage (if (map-entry-p base) (entry-part base nil) (collection-storage base)))
           (flat (simple-vector-p storage))
           (size (if flat (length storage) (and (vector-tree-p storage) (vector-tree-size storage)))))
      (unless (or flat (typep size '(integer 33 *)))
        (raise-clj :bounds "Invalid vector storage"))
      (if view
          (let ((start (subvector-start value)) (end (subvector-end value)))
            (unless (and (integerp start) (integerp end) (<= 0 start end size))
              (raise-clj :bounds "Invalid subvector range"))
            (values storage (- end start) start))
          (values storage size nil)))))

(defun vector-index-lookup (value index)
  ;; The caller has classified VALUE and converted the index. Only PEEK
  ;; requests the last position with NIL. VECTOR-ITEM checks tree paths.
  (multiple-value-bind (storage count offset) (vector-base-storage value)
    (unless index (setf index (1- count)))
    (if (and (>= index 0) (< index count))
        (values (vector-item storage (if offset (+ offset index) index)) t)
        (values nil nil))))

(defun vector-node-with (node index item)
  (let ((copy (if (= index (length node))
                  (replace (make-array (1+ index)) node)
                  (copy-seq node))))
    (setf (svref copy index) item)
    copy))

(defun vector-path-with (node shift index block)
  ;; Install, replace or remove one full block. A NIL block removes the
  ;; last child and propagates up through any newly empty parents.
  (if (zerop shift) block
      (let ((i (logand 31 (ash index (- shift)))))
        (unless (and (simple-vector-p node) (<= i (length node) 32))
          (raise-clj :bounds "Invalid vector branch at index ~D" index))
        (let* ((old (if (< i (length node)) (svref node i) #()))
               (child (vector-path-with old (- shift 5) index block)))
          (cond (child (vector-node-with node i child))
                ((plusp i) (subseq node 0 i)))))))

(defun vector-push-tail (size shift root tail next)
  ;; TAIL is a complete, detached block. Only the path to its new
  ;; position changes. NEXT starts a fresh tail or an editable block.
  (let ((start (- size 32)))
    (when (= start (ash 32 shift))
      (when (= shift 30) (raise-clj :bounds "Vector exceeds maximum tree height"))
      (setf root (vector root))
      (incf shift 5))
    (%vector-tree (+ size (length next)) shift
                  (if root (vector-path-with root shift start tail) (vector tail)) next)))

(defun vector-storage-with (storage index item)
  ;; NIL as the index denotes CONJ. ASSOC may also append at the end.
  (if (simple-vector-p storage)
      (let ((i (or index (length storage))))
        (if (= i 32)
            (vector-push-tail 32 5 nil (copy-seq storage) (vector item))
            (vector-node-with storage i item)))
      (let* ((shift (checked-vector-shift storage)) (size (vector-tree-size storage)) (i (or index size))
             (tail (vector-tree-tail storage)) (start (- size (length tail)))
             (root (vector-tree-root storage)))
        (cond ((< i start)
               (let ((block (vector-node-with (vector-block storage i) (logand 31 i) item)))
                 (%vector-tree size shift (vector-path-with root shift i block) tail)))
              ((= i (+ start 32))
               (vector-push-tail size shift root tail (vector item)))
              (t (%vector-tree (if (= i size) (1+ size) size) shift root
                               (vector-node-with tail (- i start) item)))))))

(defun vector-storage-pop (storage)
  (if (simple-vector-p storage) (subseq storage 0 (1- (length storage)))
      (let ((shift (checked-vector-shift storage)) (size (1- (vector-tree-size storage)))
            (tail (vector-tree-tail storage)) (root (vector-tree-root storage)))
        (cond ((> (length tail) 1) (%vector-tree size shift root (subseq tail 0 (1- (length tail)))))
              ((= size 32) (vector-block storage 0))
              (t (let* ((index (1- size)) (last (vector-block storage index))
                        (new (vector-path-with root shift index nil)))
                   (if (and (> shift 5) (= 1 (length new)))
                       (%vector-tree size (- shift 5) (svref new 0) last)
                       (%vector-tree size shift new last))))))))

;; In a :SEQ wrapper a two-slot simple vector is a deferred cell.
;; Metadata aliases retain the same cell after its thunk is released.
(defun deferred-sequence-p (state)
  (and (simple-vector-p state) (eql (length state) 2)))

(defmacro deferred-sequence-thunk (state) `(svref ,state 0))
(defmacro deferred-sequence-value (state) `(svref ,state 1))

(defun lazy-sequence (thunk)
  (sequence-wrapper (vector thunk nil)))

(defun sequence-cons (head tail)
  ;; A link has a supplied head and a raw tail. An indexed position
  ;; has :PENDING, NIL or a successor collection in the tag slot.
  (sequence-wrapper (list* :link head tail)))

(defmacro sequence-link-p (state) `(eq (car ,state) :link))

(defun sequence-link-data (state)
  (let ((pair (cdr state)))
    (unless (consp pair) (raise-clj :bounds "Invalid sequence link"))
    pair))

(defun sequence-node (first-function next-function &optional lazy)
  ;; FIRST may view a live array. Retain the successor once reached, including
  ;; the empty tail, so traversals sharing a seq also share its realization.
  ;; PEEK-REST can walk stored entries but must stop before a generator.
  (let ((next nil))
    (sequence-wrapper
                 (lambda (request)
                   (ecase request
                     ((:reducer :count :chunked :chunk) nil)
                     (:first (funcall first-function))
                     ((:rest :next :peek-rest)
                      ;; Keep the raw tail even if its SEQ-VALUE fails.
                      ;; Retry the conversion on every NEXT.
                      (cond ((and lazy next-function (eq request :peek-rest)) :pending)
                            (t (when next-function
                                 (setf next (funcall next-function) next-function nil))
                               (if (eq request :next) (seq-value next) next)))))))))

;; Range positions carry their actual integer value and a shared stride.
;; Vector positions carry an absolute index and a shared descriptor.
(defstruct (sequence-vector (:constructor sequence-vector (step storage chunked)))
  step storage chunked leaf)

;; A concrete position owns one successor slot and an immutable (index . count).
;; The source is shared across all positions and their metadata aliases.
(defmacro position-tail (state) `(car ,state))
(defmacro position-index (state) `(caadr ,state))
(defmacro position-count (state) `(cdadr ,state))
(defmacro position-source (state) `(cddr ,state))

(defun indexed-position (i n source cursor)
  (let ((storage (cons :pending (cons (cons i n) source))))
    ;; Reuse the current wrapper's shape on scalar steps, but never
    ;; carry its metadata or a link back to its prefix into the tail.
    (if cursor
        (let ((result (copy-collection cursor)))
          (setf (collection-storage result) storage (collection-meta result) nil)
          result)
        (sequence-wrapper storage))))

(defun indexed-stride (source) (if (integerp source) source (sequence-vector-step source)))

(defun indexed-item (i source)
  ;; Only persistent trees permit caching a checked leaf. A flat array
  ;; can change between successive reads of the same position.
  (let ((storage (sequence-vector-storage source)))
    (if (simple-vector-p storage)
        (svref storage i)
        (let ((key (ash i -5)) (leaf (sequence-vector-leaf source)))
          (unless (and leaf (eql key (car leaf)))
            (setf leaf (cons key (vector-block storage i))
                  (sequence-vector-leaf source) leaf))
          (svref (cdr leaf) (logand i 31))))))

(defun indexed-tail (state cursor)
  (let* ((n (position-count state)) (source (position-source state))
         (tail (when (> n 1)
                 (indexed-position (+ (position-index state) (indexed-stride source)) (1- n) source cursor))))
    ;; A nested traversal may have published the successor during allocation.
    (when (eq (position-tail state) :pending)
      (setf (position-tail state) tail))
    (position-tail state)))

;; CURSOR names the current lexical binding. REST and the printer need
;; the original tail. Only NEXT asks if it is nonempty, on every read.
(defmacro cursor-read (request cursor &optional (storage `(collection-storage ,cursor)))
  (let ((state (gensym)) (source (gensym)) (i (gensym)) (tail (gensym)))
    `(let ((,state ,storage))
       (cond ((not (consp ,state))
              (unless (functionp ,state) (raise-clj :type "Expected a concrete sequence cursor"))
              (funcall ,state ,request))
             ((sequence-link-p ,state)
              ,(ecase request
                 (:first `(car (sequence-link-data ,state)))
                 ((:rest :peek-rest) `(cdr (sequence-link-data ,state)))
                 (:next `(seq-value (cdr (sequence-link-data ,state))))))
             (t ,(ecase request
                   (:first
                    `(let ((,source (position-source ,state)) (,i (position-index ,state)))
                       (if (integerp ,source) ,i (indexed-item ,i ,source))))
                   ((:rest :next :peek-rest)
                    `(let ((,tail (position-tail ,state)))
                       (if (eq ,tail :pending) (indexed-tail ,state ,cursor) ,tail)))))))))

(defun cursor-count (state)
  (if (consp state) (unless (sequence-link-p state) (position-count state))
      (and (functionp state) (funcall state :count))))

(defun cursor-chunked (state)
  (if (consp state)
      (unless (sequence-link-p state)
        (let ((source (position-source state))) (or (integerp source) (sequence-vector-chunked source))))
      (funcall state :chunked)))

(defun cursor-chunk (state)
  ;; Only forward full vectors and counted ranges provide indexed chunks.
  ;; A vector suffix ends at its original block boundary.
  (if (consp state)
      (when (cursor-chunked state)
        (let* ((source (position-source state)) (i (position-index state)) (n (position-count state))
               (vectorp (not (integerp source))) (storage (and vectorp (sequence-vector-storage source)))
               (treep (and vectorp (not (simple-vector-p storage))))
               (offset (if vectorp (logand i 31) 0))
               (width (min n (- 32 offset))))
          (values (cond (treep (vector-block storage i)) (vectorp storage) (t source))
                  (if treep offset i) width
                  (when (> n width)
                    (indexed-position (+ i (* width (indexed-stride source))) (- n width) source nil)))))
      (funcall state :chunk)))

(defmacro advance-reduction (acc next &optional block)
  ;; ACC is a local. Only a step result can stop a reduction. Return one
  ;; value so even a block reducer leaves its raw tail unobserved on exit.
  `(progn
     (setf ,acc ,next)
     (when (clj-reduced-p ,acc) (return-from ,block (clj-reduced-value ,acc)))))

(defmacro sequence-position (remaining head successor &optional index stride (iterations remaining))
  ;; The head and successor share a source position. Keep a live head and
  ;; cache the successor only after it returns. SUCCESSOR must produce a
  ;; concrete nonempty cursor or NIL, so REST and NEXT agree. REMAINING is
  ;; the public count or NIL. ITERATIONS can bound indexed reduction even
  ;; for an uncounted cursor. Use SEQUENCE-NODE for raw tails
  ;; or when realizing the tail should release inputs captured by its thunk.
  ;; An indexed source can replay HEAD at each position without
  ;; forcing the shared tail. Read each item only after the previous
  ;; callback returns, since the source may be a live array.
  (let ((request (gensym)) (tail (gensym))
        (step (gensym)) (acc (gensym)) (start (gensym)) (left (gensym)))
    `(sequence-wrapper
                  (let ((,tail :pending))
                    (lambda (,request)
                      (ecase ,request
                        (:first ,head)
                        (:count ,remaining)
                        ((:chunked :chunk) nil)
                        (:reducer
                         ,(when index
                            `(lambda (,step ,acc)
                               (let ((,start ,index))
                                 (loop for ,left downfrom ,iterations above 0
                                       for ,index = ,start then (+ ,index ,stride)
                                       do (advance-reduction ,acc (funcall ,step ,acc ,head))
                                       finally (return ,acc))))))
                        ((:rest :next :peek-rest)
                         (when (eq ,tail :pending)
                           (setf ,tail ,successor))
                         ,tail)))))))

(defun nonempty-cursor (iterator map-p)
  (when (funcall iterator :more?)
    (sequence-position nil
      (multiple-value-bind (key val) (funcall iterator :first)
        (if map-p (entry-value (language-object key) (language-object val)) (language-object key)))
      (nonempty-cursor (funcall iterator :rest) map-p))))

(defun array-map-seq (pairs index)
  (when (< index (length pairs))
    (let ((remaining (ash (- (length pairs) index) -1)))
      (sequence-position remaining
        (entry-value (aref pairs index) (aref pairs (1+ index)))
        (array-map-seq pairs (+ index 2))
        index 2))))

(defun hash-map-item (storage index)
  (when (consp storage)
    (let ((slot (* 2 index)) (pairs (cddr storage)))
      (when (< slot (car storage))
        (return-from hash-map-item (values (svref pairs slot) (svref pairs (1+ slot)))))
      (decf index (ash (car storage) -1))
      (setf storage (cdadr storage))))
  (multiple-value-bind (key val) (fset2:at-index storage index)
    (values (language-object key) (language-object val))))

(defun hash-map-seq (storage map-p index size)
  ;; A persistent CH map can retain spare slots after transient edits. FSet's
  ;; functional iterator assumes tightly packed nodes. AT-INDEX visits the
  ;; occupied entries, and each sequence position can be read independently.
  (when (< index size)
    (multiple-value-bind (key val) (hash-map-item storage index)
      (let ((item (if map-p (entry-value key val) key)))
        (sequence-node (lambda () item)
                       (lambda () (hash-map-seq storage map-p (1+ index) size)))))))

(defun realize-deferred-sequence (state)
  (unless (deferred-sequence-p state) (raise-clj :type "Invalid deferred sequence cell"))
  ;; A failed pull keeps the thunk. Publish its primary result before
  ;; releasing it. Subsequent Seqable conversion can fail or change.
  (let ((thunk (deferred-sequence-thunk state)))
    (when thunk
      (setf (deferred-sequence-value state)
            (if (functionp thunk) (funcall thunk) (invoke-value-0 thunk))
            (deferred-sequence-thunk state) nil)))
  (deferred-sequence-value state))

(defmacro with-seq-storage ((value state) concrete on-list fallback)
  ;; Unwrap lazy seqs in the caller's local VALUE. Project concrete cursors
  ;; and lists directly, even when obtained from a lazy wrapper.
  (let ((kind (gensym)))
    `(loop for ,kind = (and (collection-p ,value) (collection-kind ,value))
           while (eq ,kind :seq) do
           (let ((,state (collection-storage ,value)))
             (when (or (consp ,state) (functionp ,state)) (return ,concrete))
             (setf ,value (realize-deferred-sequence ,state)))
           finally (return (if (eq ,kind :list)
                               (let ((,state (collection-storage ,value))) ,on-list)
                               ,fallback)))))

;; Okasaki's bootstrapped queue (1996 thesis, figure 7.1). The middle
;; is itself a queue of delayed list reversals. NIL is the empty state.
;; Balance counts the front and middle elements minus the rear elements.
;; Both enqueue and dequeue use one unit of balance.
(defmacro queue-count (state) `(or (car ,state) 0))
(defmacro queue-front (state) `(cadr ,state))
(defmacro queue-balance (state) `(caddr ,state))
(defmacro queue-rear (state) `(cadddr ,state))
(defmacro queue-middle (state) `(cddddr ,state))

(defun queue-from-list (items)
  (when items
    (let ((size (length items))) (list size items size nil))))

(defun queue-batch (middle)
  ;; Memoize the reversal in its private cell. The source is immutable,
  ;; so concurrent evaluations can safely compute the same result.
  (let ((batch (car (queue-front middle))))
    (or (car batch) (setf (car batch) (reverse (cdr batch))))))

(defun balance-queue (state count front rear)
  (let ((balance (1- (queue-balance state))) (middle (queue-middle state)))
    (when (minusp balance)
      (setf middle (queue-add middle (cons nil rear)) rear nil balance count))
    (unless front
      (setf front (queue-batch middle) middle (queue-drop middle)))
    (list* count front balance rear middle)))

(defun queue-add (state item)
  (if state
      (balance-queue state (1+ (car state)) (queue-front state) (cons item (queue-rear state)))
      (list 1 (list item) 1 nil)))

(defun queue-drop (state)
  (when (> (car state) 1)
    (balance-queue state (1- (car state)) (cdr (queue-front state)) (queue-rear state))))

(defun queue-with-state (queue state)
  (let ((result (copy-collection queue)))
    (setf (collection-storage result) state)
    result))

(defun queue-seq (front rear middle remaining)
  (when front
    (sequence-position remaining (car front)
      (cond ((cdr front) (queue-seq (cdr front) rear middle (1- remaining)))
            (middle (queue-seq (queue-batch middle) rear (queue-drop middle) (1- remaining)))
            (rear (list-wrapper (reverse rear)))))))

(defun seq-from-collection (value)
  (setf value (array-elements value))
  (cond ((null value) nil)
        ((and (kindp value :map) (simple-vector-p (collection-storage value)))
         (array-map-seq (collection-storage value) 0))
        ((kindp value :vector) (vector-sequence value nil))
        ((kindp value :queue)
         (let ((state (collection-storage value)))
           (queue-seq (queue-front state) (queue-rear state) (queue-middle state) (queue-count state))))
        ((collection-p value)
         (let ((storage (collection-storage value)) (map-p (kindp value :map)))
           (cond ((consp storage)
                  (hash-map-seq storage map-p 0 (flat-hash-size storage nil)))
                 ((typep storage 'fset:ch-map) (hash-map-seq storage map-p 0 (fset2:size storage)))
                 (t (nonempty-cursor (fset2:fun-iterator storage) map-p)))))
        ((stringp value) (text-character-seq value))
        ((vectorp value) (array-language-seq value 0))
        ((record-value-p value) (record-seq value))
        ((implements-owner-p value "clojure.lang.Seqable") (call-interface "clojure.lang.Seqable" "seq" value))
        (t (raise-clj :type "Expected a seqable value"))))

(defun seq-value (value)
  (with-seq-storage (value state) value (and state value) (seq-from-collection value)))

(defun list-storage-first (data)
  (if (listp data) (car data) (list-link-head data)))

(defun list-storage-next (data)
  ;; LIST-LINK retains CONJ's normalized tail, so both representations
  ;; yield NIL or an already nonempty list for REST and NEXT.
  (if (listp data)
      (let ((tail (cdr data))) (when tail (list-wrapper tail)))
      (list-link-tail data)))

(defun seq-first (seq)
  (cond ((null seq) nil)
        ((kindp seq :list) (list-storage-first (collection-storage seq)))
        (t (cursor-read :first seq))))

(defun seq-tail (seq)
  (cond ((null seq) nil)
        ((kindp seq :list) (list-storage-next (collection-storage seq)))
        (t (cursor-read :rest seq))))

(defun seq-next (seq)
  (cond ((null seq) nil)
        ((kindp seq :list) (list-storage-next (collection-storage seq)))
        (t (cursor-read :next seq))))

(defun flat-list-items (value)
  ;; A nonempty list backed by conses can be read directly. CONJ's
  ;; LIST-LINK and lazy or live cursors still need sequence traversal.
  (when (kindp value :list)
    (let ((items (collection-storage value)))
      (when (consp items) items))))

(defun data-items (value)
  (let ((items (flat-list-items value)))
    (if items (copy-list items)
        (loop for cursor = (seq-value value) then (seq-next cursor)
              while cursor collect (seq-first cursor)))))

(defun value-count (value)
  (setf value (array-elements value))
  (cond ((null value) 0)
        ((vectorp value) (length value))
        ((collection-p value)
         (let ((kind (collection-kind value)))
           (case kind
             (:vector (nth-value 1 (vector-base-storage value)))
             (:queue (queue-count (collection-storage value)))
             (:list (let ((data (collection-storage value)))
                      (if (list-link-p data) (list-link-count data) (length data))))
             (:seq (loop for s = (seq-value value) then (seq-next s) while s
                         for remaining = (and (kindp s :seq) (cursor-count (collection-storage s)))
                         for before from 0 when remaining return (+ before remaining) count t))
             (otherwise
              (let ((storage (collection-storage value)))
                (cond ((consp storage) (flat-hash-size storage nil))
                      ((not (simple-vector-p storage)) (fset2:size storage))
                      ((eq kind :map) (ash (length storage) -1))
                      (t (length storage))))))))
        ((clj-transient-p value) (transient-count value))
        ((record-value-p value) (+ (length (record-fields value)) (value-count (record-extensions value))))
        ((implements-owner-p value "clojure.lang.Counted") (call-interface "clojure.lang.Counted" "count" value))
        (t (raise-clj :type "count requires a collection"))))

(defun decimal64-ratio (value)
  ;; Clojure's Ratio.doubleValue rounds to 16 significant decimal digits
  ;; with ties to even before converting to binary64.
  (let* ((magnitude (abs value))
         (bits (- (integer-length (abs (numerator value))) (integer-length (denominator value))))
         ;; Start near the leading decimal digit, then locate it exactly.
         (decade (expt 10 (floor (* bits 30103) 100000))))
    (loop while (< magnitude decade) do (setf decade (/ decade 10)))
    (loop while (>= magnitude (* 10 decade)) do (setf decade (* 10 decade)))
    (let ((unit (/ decade 1000000000000000)))
      (* unit (round value unit)))))

(defun integer-digits (n)
  (write-to-string (abs n) :base 10 :radix nil))

(defstruct (math-context (:constructor math-context (settings))) settings)
(defvar *exact-decimal-operation* nil)

(defun decimal-context-settings ()
  (unless *exact-decimal-operation*
    (let ((context (current-math-context)))
      (when context
        (unless (math-context-p context) (raise-clj :type "Expected a decimal MathContext"))
        (math-context-settings context)))))

(defun with-decimal-context (precision rounding thunk)
  (let* ((n (checked-int-argument precision))
         (mode (and (stringp rounding)
                    (find rounding '(:up :down :ceiling :floor :half_up :half_down :half_even :unnecessary)
                          :key #'symbol-name :test #'string=))))
    (unless (and (>= n 0) mode) (raise-clj :argument "Invalid decimal precision or rounding mode"))
    (call-with-var-bindings (list (cons (var-at-key 'miriclj.user::|clojure.core/*math-context*|)
                                        (math-context (and (plusp n) (cons n mode)))))
                            thunk)))

(defun decimal-rounded-integer (value mode)
  (multiple-value-bind (q remainder) (truncate value)
    (if (zerop remainder) q
        (let ((away (case mode
                      (:unnecessary (raise-clj :arithmetic "Rounding necessary"))
                      (:up t) (:down nil) (:floor (minusp value)) (:ceiling (plusp value))
                      (t (let ((half (abs (* 2 remainder))))
                           (or (> half 1) (and (= half 1)
                                              (or (eq mode :half_up)
                                                  (and (eq mode :half_even) (oddp q))))))))))
          (if away (+ q (signum value)) q)))))

(defun checked-decimal (n scale)
  (unless (typep scale '(signed-byte 32)) (raise-clj :arithmetic "Decimal scale overflow"))
  (make-decimal n scale))

(defun rounded-decimal (n scale &optional (mode (cdr (decimal-context-settings))))
  (let ((p (car (decimal-context-settings))))
    (when p
      (let ((drop (- (length (integer-digits n)) p)))
        (when (plusp drop)
          (setf n (decimal-rounded-integer (/ n (expt 10 drop)) mode))
          (decf scale drop)
          ;; Carry out of the retained digits, as in 9.99 rounded to 2 digits.
          (when (> (length (integer-digits n)) p) (setf n (/ n 10)) (decf scale)))))
    (checked-decimal n scale)))

(defun decimal-from-exact (x)
  (cond ((clj-decimal-p x) x)
        ((clj-integer-p x) (make-decimal (integer-magnitude x) 0))
        (t
         (let* ((d (denominator x)) (twos (1- (integer-length (logand d (- d)))))
                (rest (ash d (- twos))) (fives 0))
           (loop while (zerop (mod rest 5)) do (setf rest (/ rest 5)) (incf fives))
           (if (= rest 1)
               (let ((scale (max twos fives)))
                 (rounded-decimal (* (numerator x) (ash 1 (- scale twos)) (expt 5 (- scale fives))) scale))
               (let ((p (car (decimal-context-settings))))
                 (unless p (raise-clj :arithmetic "Non-terminating decimal expansion"))
                 (let* ((digits (- (length (integer-digits (numerator x))) (length (integer-digits d))))
                        (decade (if (< (abs x) (expt 10 digits)) (1- digits) digits))
                        (scale (- p 1 decade)))
                   (rounded-decimal (decimal-rounded-integer (* x (expt 10 scale)) (cdr (decimal-context-settings)))
                                    scale))))))))

(defun decimal-rational (x)
  (if (zerop (clj-decimal-unscaled x)) 0
      (* (clj-decimal-unscaled x) (expt 10 (- (clj-decimal-scale x))))))

(defun decimal-order (a b)
  ;; Compare significant digits without expanding a potentially huge exponent.
  (let* ((x (clj-decimal-unscaled a)) (y (clj-decimal-unscaled b))
         (sx (signum x)) (sy (signum y)))
    (cond ((/= sx sy) (signum (- sx sy)))
          ((zerop sx) 0)
          ((= (clj-decimal-scale a) (clj-decimal-scale b)) (signum (- x y)))
          (t (let* ((dx (integer-digits x)) (dy (integer-digits y))
                    (length-order (- (- (length dx) (clj-decimal-scale a))
                                     (- (length dy) (clj-decimal-scale b)))))
               (* sx (if (zerop length-order)
                         (loop for i below (max (length dx) (length dy))
                               for ax = (if (< i (length dx)) (char-code (char dx i)) 48)
                               for by = (if (< i (length dy)) (char-code (char dy i)) 48)
                               unless (= ax by) return (signum (- ax by)) finally (return 0))
                         (signum length-order))))))))

(defun number-double-value (value)
  (let ((x (integer-magnitude value)))
    (cond ((typep x 'double-float) x)
          ((float-special x) (special-float (float-special x)))
          ((clj-decimal-p x)
           (let ((n (clj-decimal-unscaled x)))
             (if (zerop n) 0d0
                 (let ((decade (- (length (integer-digits n)) 1 (clj-decimal-scale x))))
                   (cond ((> decade 308) (special-float (if (minusp n) :negative-infinity :positive-infinity)))
                         ((< decade -324) (if (minusp n) -0d0 0d0))
                         (t (exact-double (decimal-rational x))))))))
          ((typep x 'ratio) (exact-double (decimal64-ratio x)))
          ((realp x) (exact-double x))
          (t (raise-clj :type "Expected a number")))))

(defun exact-double (x)
  ;; The midpoint between the maximum finite double and 2^1024 rounds up.
  (if (and (rationalp x) (>= (abs x) (- (ash 1 1024) (ash 1 970))))
      (special-float (if (minusp x) :negative-infinity :positive-infinity))
      (float x 1d0)))

(defun number-order (left right)
  (unless (and (clj-number-p left) (clj-number-p right)) (raise-clj :type "Expected numbers"))
  (cond ((or (floatp left) (floatp right))
         (let* ((x (number-double-value left)) (y (number-double-value right))
                (a (float-special x)) (b (float-special y)))
           (cond ((or (eq a :nan) (eq b :nan)) nil)
                 ((and a (eq a b)) 0)
                 ((or (eq a :negative-infinity) (eq b :positive-infinity)) -1)
                 ((or (eq a :positive-infinity) (eq b :negative-infinity)) 1)
                 ((< x y) -1) ((> x y) 1) (t 0))))
        ((or (clj-decimal-p left) (clj-decimal-p right))
         (decimal-order (decimal-from-exact left) (decimal-from-exact right)))
        (t (let ((x (integer-magnitude left)) (y (integer-magnitude right)))
             (cond ((< x y) -1) ((> x y) 1) (t 0))))))

(defun number-int-value (value)
  ;; JVM Number.intValue narrows integers to their low 32 bits. Floating
  ;; values and ratios use a truncating, saturating floating-point conversion.
  (when (clj-bigint-p value) (setf value (clj-bigint-integer value)))
  (when (clj-decimal-p value)
    (let ((n (clj-decimal-unscaled value)) (scale (clj-decimal-scale value)))
      (setf value (cond ((<= scale -32) 0)
                        ((>= scale (length (integer-digits n))) 0)
                        (t (truncate (decimal-rational value)))))))
  (cond ((integerp value)
         (if (typep value '(signed-byte 32)) value
             (- (mod (+ value #x80000000) #x100000000) #x80000000)))
        ((realp value)
         (cond ((eq (float-special value) :nan) 0)
               ((eq (float-special value) :positive-infinity) #x7fffffff)
               ((eq (float-special value) :negative-infinity) (- #x80000000))
               ((>= value #x7fffffff) #x7fffffff)
               ((<= value (- #x80000000)) (- #x80000000))
               (t (truncate (number-double-value value)))))
        (t (raise-clj :type "Expected a number for int conversion"))))

(defun object-equivalent-p (left right)
  (or (eq left right) (value-equal left right)))

(defun same-name-p (left right)
  (and (eq (named-value-kind left) (named-value-kind right))
       (eql (named-value-separator left) (named-value-separator right))
       (string= (named-value-text left) (named-value-text right))))

(eval-when (:compile-toplevel :execute)
  (defmacro named-map-key-matches-p (key old)
    ;; Both arguments are local variables. Only KEY is known to be a name.
    `(or (eq ,key ,old) (and (named-value-p ,old) (same-name-p ,key ,old)))))

(defun array-map-index (pairs key used)
  ;; NIL searches a persistent map by value. Constructors and transients
  ;; pass the number of occupied slots and also accept identical NaNs,
  ;; even when the array is full.
  ;; Dispatch once per search. Symbols and noncanonical keywords still
  ;; compare by kind, namespace boundary and text. Long and BigInt share
  ;; one numeric domain.
  (let ((end (or used (length pairs))))
    (cond ((clj-nil-p key)
           (loop for i from 0 below end by 2 when (clj-nil-p (svref pairs i)) return i))
          ((or (integerp key) (clj-bigint-p key))
           (let ((n (if (integerp key) key (clj-bigint-integer key))))
             (loop for i from 0 below end by 2 for old = (svref pairs i)
                   when (cond ((integerp old) (eql n old))
                              ((clj-bigint-p old) (eql n (clj-bigint-integer old)))
                              ;; A restored ratio can have unreduced components.
                              ((typep old 'ratio) (value-equal key old)))
                     return i)))
          ((named-value-p key)
           (loop for i from 0 below end by 2 for old = (svref pairs i)
                 when (named-map-key-matches-p key old) return i))
          ((stringp key)
           (loop for i from 0 below end by 2 for old = (svref pairs i)
                 when (or (eq key old) (and (stringp old) (string= key old))) return i))
          ((kindp key :vector)
           ;; Reuse the query's checked storage across probes. Its entries
           ;; can change while comparing an earlier candidate.
           (let ((a (flat-vector-items key)))
             (loop for i from 0 below end by 2 for old = (svref pairs i)
                   when (or (eq key old)
                            (let ((b (and a (flat-vector-items old))))
                              (if b (flat-vector-equal a b) (value-equal key old)))) return i)))
          (t (loop for i from 0 below end by 2 for old = (svref pairs i)
                   when (or (and used (eq key old)) (value-equal key old)) return i)))))

(defun stored-map-lookup (storage key)
  (multiple-value-bind (val found original) (fset2:lookup storage (storage-object key))
    (values (language-object val) found (language-object original))))

(defun flat-hash-key-p (key)
  ;; Only immutable scalar keys whose hash and equivalence neither
  ;; walk nested values nor call user code.
  (or (stringp key) (integerp key) (named-value-p key) (symbolp key)
      (characterp key) (clj-bigint-p key) (clj-uuid-p key) (clj-instant-p key)))

(defun flat-hash-prefix-p (pairs used key)
  (and (< used +flat-hash-slots+) (flat-hash-key-p key)
       (loop for i from 0 below used by 2 always (flat-hash-key-p (svref pairs i)))))

(defun add-stored-pair (table pairs i edit)
  (let ((k (storage-object (svref pairs i))) (v (storage-object (svref pairs (1+ i)))))
    (if edit (fset2:include! table k v) (fset2:with table k v))))

(defun hash-map-from-slots (pairs used edit)
  ;; For an arbitrary array map or an ambiguous restored numeric key.
  (let ((table (empty-map-storage)))
    (when edit (setf table (fset2:make-transient table)))
    (loop for i from 0 below used by 2 do
      (setf table (add-stored-pair table pairs i edit)))
    table))

(defun flat-hash-index (pairs used key)
  (cond ((flat-hash-key-p key) (array-map-index pairs key used))
        ;; A restored ratio might equal a stored integer. Let the usual
        ;; hash lookup decide whether its representative matches.
        ((typep key 'ratio)
         (multiple-value-bind (value found original)
             (stored-map-lookup (hash-map-from-slots pairs used nil) key)
           (declare (ignore value))
           (and found (array-map-index pairs original used))))))

(defun hash-miss (key)
  ;; Even a key outside the flat domain can force input or signal.
  (unless (flat-hash-key-p key) (value-hash key))
  (values nil nil nil))

(defun flat-hash-lookup (storage key)
  (let* ((pairs (flat-hash-pairs storage nil)) (i (flat-hash-index pairs (car storage) key)))
    (cond (i (values (svref pairs (1+ i)) t (svref pairs i)))
          ((cadr storage) (stored-map-lookup (cdadr storage) key))
          (t (hash-miss key)))))

;; FSet accepts an interned comparison name. Bind its Clojure function for the
;; duration of the tree operation, including nested lookups in user callbacks.
(defvar *tree-comparator* nil)
(defmacro with-tree-order (collection &body body)
  `(flet ((operate () ,@body))
     (if (ordered-collection-p ,collection)
         (let ((*tree-comparator* (ordered-collection-comparator ,collection))) (operate))
         (operate))))

(defun map-lookup (value key)
  (let ((storage (collection-storage value)))
    (cond ((not (simple-vector-p storage))
           (if (consp storage) (flat-hash-lookup storage key)
               (with-tree-order value (stored-map-lookup storage key))))
          ;; Only an identical name at the front proves a hit without a
          ;; search. Later matches cannot bypass earlier key comparisons.
          ((and (>= (length storage) 2) (eq key (svref storage 0)) (named-value-p key))
           (values (svref storage 1) t key))
          (t (let ((index (array-map-index storage key nil)))
               (if index (values (svref storage (1+ index)) t (svref storage index))
                   (values nil nil nil)))))))

(defun vector-key-lookup (value key)
  ;; Unlike NTH, associative lookup accepts only integer keys and
  ;; narrows large ones to their low 32 bits.
  (let ((index (cond ((typep key '(signed-byte 32)) key)
                     ((clj-integer-p key) (number-int-value key)))))
    (if index (vector-index-lookup value index) (values nil nil))))

(defun array-index-lookup (value index)
  (cond ((stringp value) (text-lookup value index))
        ((and (>= index 0) (< index (length value)))
         (values (if (simple-vector-p value) (svref value index)
                     (array-language-value value index)) t))
        (t (values nil nil))))

(defun value-lookup (value key)
  (setf value (array-elements value))
  (cond ((clj-transient-p value) (transient-lookup value key))
        ((collection-p value)
         (case (collection-kind value)
           (:map (map-lookup value key))
           (:vector (vector-key-lookup value key))
           (:set
            (let ((storage (collection-storage value)))
              (cond ((consp storage) (flat-hash-lookup storage key))
                    ((typep storage 'fset:ch-map) (stored-map-lookup storage key))
                    (t (multiple-value-bind (present found)
                           (with-tree-order value (fset2:lookup storage (storage-object key)))
                         (values (language-object found) present))))))
           (otherwise (values nil nil))))
        ((and (vectorp value) (clj-number-p key))
         (array-index-lookup value (number-int-value key)))
        ((record-value-p value) (record-lookup value key))
        (t (values nil nil))))

(defun built-in-value-get (value key &optional default)
  (multiple-value-bind (result present) (value-lookup value key)
    (if present result default)))

;; Private collections and NIL have fixed lookup contracts. ILookup
;; belongs to generated classes and cannot be extended to NIL. Keep
;; records, deftype and reify on their respective live overloads.
(defun lookup-two (receiver key)
  (if (collection-p receiver)
      (case (collection-kind receiver)
        (:map (values (map-lookup receiver key)))
        (:vector (values (vector-key-lookup receiver key)))
        (otherwise (built-in-value-get receiver key)))
      (when receiver (protocol-lookup-two receiver key))))

(defun lookup-three (receiver key default)
  (if (collection-p receiver)
      (case (collection-kind receiver)
        (:map (multiple-value-bind (item present) (map-lookup receiver key)
                (if present item default)))
        (:vector (multiple-value-bind (item present) (vector-key-lookup receiver key)
                   (if present item default)))
        (otherwise (built-in-value-get receiver key default)))
      (if receiver (protocol-lookup-three receiver key default) default)))

(defun value-get (value key &optional (default nil supplied))
  (if supplied (lookup-three value key default) (lookup-two value key)))

(defun flat-vector-items (value)
  ;; A subvector exposes a slice. Map entries require a pair shape check.
  ;; Leave trees on the checked cursor path.
  (when (kindp value :vector)
    (let ((storage (collection-storage value)))
      (and (simple-vector-p storage) (not (subvector-p value))
           (if (map-entry-p value) (entry-part value nil) storage)))))

(defun flat-vector-equal (a b)
  ;; VEC may share a live object array. Read each pair immediately before
  ;; comparing it, even when unequal lengths leave only a common prefix.
  (loop for i below (min (length a) (length b))
        for x = (svref a i) for y = (svref b i)
        unless (or (eq x y) (value-equal x y)) return nil
        finally (return (= (length a) (length b)))))

(defun seq-equal (left right)
  (let* ((a (flat-vector-items left)) (b (and a (flat-vector-items right))))
    (when b (return-from seq-equal (flat-vector-equal a b))))
  (loop for a = (seq-value left) then (seq-next a)
        for b = (seq-value right) then (seq-next b)
        while (and a b) unless (object-equivalent-p (seq-first a) (seq-first b)) return nil
        finally (return (and (null a) (null b)))))

(defun unordered-iterator (value)
  (let ((storage (collection-storage value)))
    (when (consp storage)
      (let ((n (flat-hash-size storage nil)) (i 0))
        (when (cadr storage)
          (return-from unordered-iterator
            (lambda (request)
              (ecase request
                (:more? (< i n))
                (:get (hash-map-item storage (prog1 i (incf i))))))))
        (setf storage (cddr storage))))
    (if (simple-vector-p storage)
        (let ((i 0))
          (lambda (request)
            (ecase request
              (:more? (< i (length storage)))
              (:get (let ((key (aref storage i)) (val (aref storage (1+ i))))
                      (incf i 2)
                      (values key val))))))
        (let ((iterator (fset2:iterator storage)))
          (lambda (request)
            (if (eq request :get)
                (multiple-value-bind (k v) (funcall iterator :get)
                  (values (language-object k) (language-object v)))
                (funcall iterator request)))))))

(defun unordered-equal (left right)
  (let* ((map-p (kindp left :map))
         ;; A map looks up its own entries in the other map. A set checks
         ;; membership of the other set's members using its own comparator.
         (target (if map-p right left))
         (iterator (unordered-iterator (if map-p left right))))
    (and (= (value-count left) (value-count right))
         (loop while (funcall iterator :more?) always
           (multiple-value-bind (key val) (funcall iterator :get)
             (multiple-value-bind (other present) (value-lookup target key)
               (and present (or (not map-p) (object-equivalent-p val other)))))))))

(defun value-equal (left right)
  (cond ((and (integerp left) (integerp right)) (eql left right))
        ((and (clj-number-p left) (clj-number-p right))
         (and (eq (floatp left) (floatp right))
              (eq (clj-decimal-p left) (clj-decimal-p right))
              (eql 0 (number-order left right))))
        ((eql left right) t)
        ((and (clj-nil-p left) (clj-nil-p right)) t)
        ((and (stringp left) (stringp right)) (string= left right))
        ((clj-uuid-p left) (and (clj-uuid-p right) (string= (clj-uuid-text left) (clj-uuid-text right))))
        ((clj-instant-p left) (and (clj-instant-p right) (= (clj-instant-nanos left) (clj-instant-nanos right))))
        ((and (named-value-p left) (named-value-p right)) (same-name-p left right))
        ((and (seq-value-p left) (seq-value-p right)) (seq-equal left right))
        ((record-value-p left)
         (and (eq (class-of left) (class-of right))
              (every (lambda (pair) (object-equivalent-p (slot-value left (cdr pair)) (slot-value right (cdr pair))))
                     (record-fields left))
              (value-equal (record-extensions left) (record-extensions right))))
        ((and (collection-p left) (kindp right (collection-kind left)))
         (if (sorted-collection-p left)
             (handler-case (unordered-equal left right)
               (clj-error (e) (unless (eq (clj-error-category e) :comparison) (error e))))
             (unordered-equal left right)))
        (t (foreign-identical-p left right))))

(defmacro mix-hash (hash number)
  ;; Expose the bounded recurrence in hot loops. Finish both operands
  ;; before doing arithmetic, including recursive hashes of lazy values.
  (let ((h (gensym)) (n (gensym)))
    `(let ((,h ,hash) (,n ,number))
       (logand #x1fffffff (+ (* ,h 31) ,n)))))

(defun hash-mix (hash number)
  (mix-hash hash number))

(defun value-hash (value)
  (cond ((integerp value) (logand #x1fffffff value))
        ((stringp value)
         (loop with h = 0 for c across value do (setf h (mix-hash h (char-code c)))
               finally (return h)))
        ((named-value-p value) (mix-hash (if (eq (named-value-kind value) :keyword) 2 3)
                                         (value-hash (named-value-text value))))
        ((stored-nan-p value) (value-hash (stored-nan-float value)))
        ((clj-uuid-p value) (value-hash (clj-uuid-text value)))
        ((clj-instant-p value) (value-hash (clj-instant-nanos value)))
        ((seq-value-p value)
         (let ((items (flat-vector-items value)) (h 1))
           (if items
               (loop for i below (length items) do (setf h (mix-hash h (value-hash (svref items i)))))
               (loop for s = (seq-value value) then (seq-next s) while s
                     do (setf h (mix-hash h (value-hash (seq-first s))))))
           h))
        ((collection-p value)
         (let ((iterator (unordered-iterator value)) (hash 0))
           (loop while (funcall iterator :more?) do
             (multiple-value-bind (k v) (funcall iterator :get)
               (setf hash (logand #x1fffffff
                                  (+ hash (if (kindp value :map)
                                              (logxor (value-hash k) (value-hash v)) (value-hash k)))))))
           hash))
        ((clj-bigint-p value) (logand #x1fffffff (clj-bigint-integer value)))
        ((clj-decimal-p value)
         (let ((n (clj-decimal-unscaled value)) (scale (clj-decimal-scale value)))
           (unless (zerop n)
             (loop while (zerop (mod n 10)) do (setf n (/ n 10)) (decf scale)))
           (if (zerop n) 0 (hash-mix n scale))))
        ((floatp value)
         (let* ((bits (ieee-bits (number-double-value value)))
                (abs-bits (logand #x7fffffffffffffff bits)))
           (if (zerop abs-bits) 0 (hash-mix (ash bits -32) (ldb (byte 32 0) bits)))))
        ((eq value :js-undefined) (value-hash nil))
        ((record-value-p value)
         (logxor (value-hash (symbol-name (class-name (class-of value))))
                 (value-hash (record-map value))))
        ((or (numberp value) (characterp value) (symbolp value)) (logand #x1fffffff (sxhash value)))
        ;; Mutable arrays and opaque objects compare by identity. This constant
        ;; hash remains valid through mutation and image restoration.
        (t 19)))

(defun value-compare (left right)
  (if (object-equivalent-p (language-object left) (language-object right)) :equal :unequal))
(fset:define-hash-function value-compare value-hash)

(defun numeric-order (a b)
  (cond ((< a b) :less) ((> a b) :greater) (t :equal)))

(defun string-order (a b &key (end-a (length a)) (end-b (length b)))
  (loop for i below (min end-a end-b)
        for x = (char a i) for y = (char b i)
        unless (char= x y) return (numeric-order (char-code x) (char-code y))
        finally (return (numeric-order end-a end-b))))

(defun named-order (left right)
  (let ((a (named-value-text left)) (b (named-value-text right))
        (slash-a (named-value-separator left)) (slash-b (named-value-separator right)))
    (cond ((and slash-a slash-b)
           (let ((order (string-order a b :end-a slash-a :end-b slash-b)))
             (if (eq order :equal) (string-order a b) order)))
          (slash-a :greater) (slash-b :less)
          (t (string-order a b)))))

(defun sorted-key-order (a b)
  (setf a (language-object a) b (language-object b))
  (cond ((eq a b) :equal)
        ((clj-nil-p a) (if (clj-nil-p b) :equal :less)) ((clj-nil-p b) :greater)
        ((and (clj-number-p a) (clj-number-p b))
         (case (number-order a b) (-1 :less) (1 :greater) (t :equal)))
        ((and (stringp a) (stringp b)) (string-order a b))
        ((and (clj-instant-p a) (clj-instant-p b)) (numeric-order (clj-instant-nanos a) (clj-instant-nanos b)))
        ((and (clj-uuid-p a) (clj-uuid-p b)) (uuid-order (clj-uuid-text a) (clj-uuid-text b)))
        ((and (characterp a) (characterp b))
         (numeric-order (char-code a) (char-code b)))
        ((and (named-value-p a) (named-value-p b) (eq (named-value-kind a) (named-value-kind b)))
         (named-order a b))
        ((and (eq a :false) (eq b t)) :less)
        ((and (eq a t) (eq b :false)) :greater)
        ((and (kindp a :vector) (kindp b :vector))
         (let ((size-order (numeric-order (value-count a) (value-count b))))
           (if (eq size-order :equal)
               (let* ((x (flat-vector-items a)) (y (and x (flat-vector-items b))))
                 (if y
                     (loop for i below (length x)
                           for order = (sorted-key-order (svref x i) (svref y i))
                           unless (eq order :equal) return order finally (return :equal))
                     (loop for x = (seq-value a) then (seq-next x)
                           for y = (seq-value b) then (seq-next y) while x
                           for order = (sorted-key-order (seq-first x) (seq-first y))
                           unless (eq order :equal) return order finally (return :equal))))
               size-order)))
        ((implements-owner-p a "clojure.lang.Comparable")
         (numeric-order (checked-int-argument (call-interface "clojure.lang.Comparable" "compareTo" a b)) 0))
        (t (raise-clj :comparison "Values cannot be ordered by the default comparator"))))

(defun check-sorted-key (key)
  ;; An empty tree can insert its first key without calling the comparator.
  (unless (or (clj-nil-p key) (clj-number-p key) (stringp key) (characterp key)
              (named-value-p key) (kindp key :vector) (eq key t) (eq key :false)
              (clj-instant-p key) (clj-uuid-p key) (implements-owner-p key "clojure.lang.Comparable"))
    (raise-clj :comparison "Sorted collection requires a comparable key")))

(defun comparator-function-p (value)
  (or (clj-function-p value) (foreign-function-p value)
      (and (functionp value) (not (implements-owner-p value "clojure.lang.IFn")))))

(defun require-comparator (value)
  (unless (or (null value) (comparator-function-p value) (implements-owner-p value "clojure.lang.Comparator"))
    (raise-clj :comparison "Expected a comparator"))
  value)

(defun comparator-result (comparator a b)
  (if (comparator-function-p comparator)
      (let ((result (invoke-value-2 comparator a b)))
        (cond ((eq result t) -1)
              ((eq result :false) (if (truthy-p (invoke-value-2 comparator b a)) 1 0))
              ((clj-number-p result) (number-int-value result))
              (t (raise-clj (if (null result) :type :comparison) "Comparator must return a number or a boolean"))))
      (if (implements-owner-p comparator "clojure.lang.Comparator")
          (checked-int-argument (call-interface "clojure.lang.Comparator" "compare" comparator a b))
          (raise-clj (if (null comparator) :type :comparison) "Expected a comparator"))))

(defun custom-tree-order (a b)
  (numeric-order (comparator-result *tree-comparator* (language-object a) (language-object b)) 0))

(defconstant +array-map-slots+ 16)

(defun append-hash-pair (pairs key value)
  (list* (+ 2 (length pairs)) nil (concatenate 'vector pairs (vector key value))))

(defun keep-hash-value-p (old new)
  ;; The backing map compares values with EQL, boxing NaNs separately.
  (and (eql old new) (not (eq :nan (float-special new)))))

(defun hash-storage (pairs spill)
  (if (and spill (zerop (length pairs))) (cdr spill)
      (list* (length pairs) spill pairs)))

(defun hash-assoc (storage key value mode)
  ;; CONJ retains both set representatives. HASH-SET and map ASSOC
  ;; replace the value, retaining the original key. Set literals reject
  ;; duplicates before any later key is examined.
  (let* ((pairs (and (consp storage) (flat-hash-pairs storage nil)))
         (spill (and pairs (cadr storage))))
    (when pairs
      (let* ((used (length pairs)) (i (flat-hash-index pairs used key)))
        (cond (i (when (eq mode :literal)
                   (raise-clj :argument "Duplicate set element ~A" (pr-value key)))
                 (return-from hash-assoc
                   (if (or (eq mode :keep) (keep-hash-value-p (svref pairs (1+ i)) value))
                       storage
                       (let ((copy (copy-seq pairs)))
                         (setf (svref copy (1+ i)) value)
                         (hash-storage copy spill)))))
              ((and (not spill) (< used +flat-hash-slots+) (flat-hash-key-p key))
               (return-from hash-assoc (append-hash-pair pairs key value))))))
    (let ((candidate (storage-object key))
          (table (cond (spill (cdr spill)) (pairs (empty-map-storage)) (t storage))))
      (multiple-value-bind (old found original) (fset2:lookup table candidate)
        (declare (ignore old))
        (when found
          (when (eq mode :literal)
            (raise-clj :argument "Duplicate set element ~A" (pr-value key)))
          (when (eq mode :keep) (return-from hash-assoc storage)))
        (let ((result (fset2:with table (if found original candidate)
                                  (if (eq mode :replace) (storage-object value) candidate))))
          (when (eq result table) (return-from hash-assoc storage))
          (when (or (null pairs) (zerop (length pairs))) (return-from hash-assoc result))
          (let ((scalar (and (not (eq :mixed (car spill))) (flat-hash-key-p key))))
            ;; Work starts only on genuine growth beyond the block.
            (when (and scalar (not found))
              (let ((last (- (length pairs) 2)))
                (setf result (add-stored-pair result pairs last nil)
                      pairs (subseq pairs 0 last))))
            (hash-storage pairs (cons (if scalar :scalar :mixed) result))))))))

(defun array-map-assoc (pairs key val)
  (let ((i (array-map-index pairs key nil)))
    (cond (i (if (eq val (aref pairs (1+ i))) pairs
                 (let ((copy (copy-seq pairs))) (setf (aref copy (1+ i)) val) copy)))
          ((< (length pairs) +array-map-slots+) (concatenate 'vector pairs (vector key val)))
          ((flat-hash-prefix-p pairs (length pairs) key) (append-hash-pair pairs key val))
          (t (fset2:with (hash-map-from-slots pairs (length pairs) nil)
                         (storage-object key) (storage-object val))))))

(defun array-map-from-even-pairs (items size reject-duplicates)
  ;; The caller checked SIZE against the private spine before any key
  ;; comparison. Keep reading the keys in order, even after callbacks.
  ;; VECTOR has direct constructors through four slots. For two pairs
  ;; there is only one possible duplicate, and only the first two slots
  ;; participate in that search. Keep the first map-entry check below.
  (when (and (<= size 4) (not (map-entry-p (car items))))
    (let ((pairs
            (ecase size
              (0 (vector))
              (2 (vector (car items) (cadr items)))
              (4 (let* ((old (car items)) (key (caddr items)) (val (cadddr items))
                        (both (vector old (cadr items) key val))
                        (duplicate (if (named-value-p key)
                                       (named-map-key-matches-p key old)
                                       (array-map-index both key 2))))
                   (cond ((not duplicate) both)
                         (reject-duplicates (raise-clj :argument "Duplicate map key ~A" (pr-value key)))
                         (t (vector old val))))))))
      (return-from array-map-from-even-pairs (map-wrapper pairs))))
  ;; Explicit array-map keeps its insertion order even for large argument lists.
  ;; Only an assoc which adds a new key promotes the result to a hash map.
  (let ((pairs (make-array size)) (used 0))
    (loop for (key val) on items by #'cddr
          ;; An empty prefix has no duplicates. MAP-ENTRY keys still
          ;; require the shape check in FLAT-VECTOR-ITEMS.
          for i = (when (or (plusp used) (map-entry-p key)) (array-map-index pairs key used)) do
      (cond (i (when reject-duplicates (raise-clj :argument "Duplicate map key ~A" (pr-value key)))
               (setf (svref pairs (1+ i)) val))
            (t (setf (svref pairs used) key (svref pairs (1+ used)) val)
               (incf used 2))))
    (map-wrapper (if (= used size) pairs (subseq pairs 0 used)))))

(defun array-map-from-pairs (items)
  (let ((size (length items)))
    (when (oddp size) (raise-clj :arity "Map constructor expects key/value pairs"))
    (array-map-from-even-pairs items size nil)))

(defun hash-map-key-for-update (storage key)
  (let ((candidate (storage-object key)))
    (multiple-value-bind (val found existing) (fset2:lookup storage candidate)
      (declare (ignore val))
      (values (if found existing candidate) found))))

(defun vector-assoc-position (value key)
  (unless (clj-integer-p key) (raise-clj :type "Vector index must be an integer"))
  (let ((i (number-int-value key)) (size (value-count value)))
    (unless (<= 0 i size) (raise-clj :bounds "Vector index ~D outside [0,~D]" i size))
    (values i size)))

(defun assoc-pair (value key element)
  (cond ((or (null value) (kindp value :map))
         (let* ((old (if value (collection-storage value) #()))
                (new (cond ((simple-vector-p old) (array-map-assoc old key element))
                           ((typep old 'fset:ch-map)
                            (fset2:with old (hash-map-key-for-update old key) (storage-object element)))
                           ((consp old) (hash-assoc old key element :replace))
                           (t (unless (ordered-collection-p value) (check-sorted-key key))
                              (with-tree-order value (fset2:with old (storage-object key) (storage-object element)))))))
           (if (eq old new) value (map-or-set-with-storage value :map new (value-meta value)))))
        ((kindp value :vector)
         (multiple-value-bind (i size) (vector-assoc-position value key)
           (when (subvector-p value)
             (return-from assoc-pair (subvector-assoc value i element size)))
           (%collection :vector (vector-storage-with (vector-storage-for-update value) i element)
                        (value-meta value))))
        ((record-value-p value) (record-assoc value key element))
        (t (raise-clj :type "assoc requires a map, vector or nil"))))

(defun value-assoc (value key item &rest pairs)
  (when (oddp (length pairs)) (raise-clj :arity "assoc expects key/value pairs"))
  (loop with result = (assoc-pair value key item)
        for (k v) on pairs by #'cddr do (setf result (assoc-pair result k v))
        finally (return result)))

(defun make-data (kind items)
  (ecase kind
    (:list (if items (list-wrapper items) *empty-list*))
    (:vector (vector-value items))
    (:queue (%collection :queue (queue-from-list items)))
    (:map
     (let ((size (length items)))
       (when (oddp size) (raise-clj :reader "Map literal requires an even number of forms"))
       (when (<= size +array-map-slots+) (return-from make-data (array-map-from-even-pairs items size t))))
     (loop with map = (map-wrapper (empty-hash-storage))
           for (k v) on items by #'cddr do
             (when (nth-value 1 (value-lookup map k)) (raise-clj :argument "Duplicate map key ~A" (pr-value k)))
             (setf map (assoc-pair map k v))
           finally (return map)))
    (:set
     ;; Hash sets iterate the original member and look up its current value.
     ;; Transient edits may replace the value with an equal, distinct object.
     (let ((set (empty-hash-storage)))
       (dolist (item items) (setf set (hash-assoc set item item :literal)))
       (%collection :set set)))))

(defun conj-one (value item)
  (let ((kind (and (collection-p value) (collection-kind value))))
    (cond ((or (null value) (eq kind :list))
           (%collection :list (list-link item (and value (seq-value value)) (1+ (value-count value)))
                        (value-meta value)))
          ((eq kind :seq) (sequence-cons item value))
          ((eq kind :queue) (queue-with-state value (queue-add (collection-storage value) item)))
          ((eq kind :set)
           (when (and (sorted-collection-p value) (not (ordered-collection-p value))) (check-sorted-key item))
           (let* ((old (collection-storage value))
                  (new (if (or (consp old) (typep old 'fset:ch-map))
                           (hash-assoc old item item :keep)
                           (with-tree-order value (fset2:with old (storage-object item))))))
             (if (eq old new) value (map-or-set-with-storage value :set new (value-meta value)))))
          ((eq kind :vector)
           (if (subvector-p value) (assoc-pair value (value-count value) item)
               (%collection :vector (vector-storage-with (vector-storage-for-update value) nil item)
                            (value-meta value))))
          ((or (eq kind :map) (record-value-p value))
           (if (kindp item :vector)
               (progn (unless (if (record-value-p value) (>= (value-count item) 2) (= 2 (value-count item)))
                        (raise-clj :argument "Invalid map entry vector length"))
                      (assoc-pair value (value-get item 0) (value-get item 1)))
               (loop with result = value for s = (seq-value item) then (seq-next s) while s
                     for entry = (seq-first s) do
                 (unless (map-entry-p entry) (raise-clj :argument "Expected a map entry"))
                 (setf result (conj-one result entry)) finally (return result))))
          (t (raise-clj :type "conj requires a collection")))))

(defvar *expanding-macro* nil)

(defun wrong-function-arity (function count more)
  (let* ((macro (eq *expanding-macro* function))
         (*diagnostic-kind* (if macro :macro-arguments :arity))
         (user-count (if macro (max 0 (- count 2)) count))
         (limit (clj-function-limit function)))
    (declare (special *diagnostic-kind*))
    (if more
        (raise-clj :arity "More than ~D arguments for ~A" (if macro (max 0 (- limit 2)) limit)
                   (clj-function-name function))
        (raise-clj :arity "Wrong number of arguments (~D) for ~A" user-count (clj-function-name function)))))

;; Private generators only run while compiling or loading this source.
(eval-when (:compile-toplevel :execute)
  (defmacro invoke-list-worker (worker limit args more)
    ;; Advance only the local cursor. MORE can preserve the original
    ;; applied suffix, including metadata. The final slot is always rest.
    (let ((tail `(or ,more (and ,args (list-wrapper ,args)))))
      `(values
        (case ,limit
          ,@(loop for n from 0 to 7
                  collect `(,n (funcall ,worker ,@(loop repeat n collect `(pop ,args)) ,tail)))
          (otherwise
           (apply ,worker (loop for i from 0 to ,limit
                                collect (if (< i ,limit) (pop ,args) ,tail)))))))))

(defun invoke-clj-variadic (function count args more)
  (let ((limit (clj-function-limit function)) (variadic (clj-function-variadic function)))
    (if (and variadic (>= count limit))
        (invoke-list-worker variadic limit args more)
        (wrong-function-arity function count more))))

(defun invoke-clj-function (function args)
  ;; No fixed arity exceeds the variadic prefix. Stop there if a suffix
  ;; exists. Otherwise count exactly for fixed ties and arity errors.
  (let* ((limit (clj-function-limit function))
         (extra (and (clj-function-variadic function) (nthcdr limit args))))
    (if extra
        (invoke-clj-variadic function limit args (list-wrapper extra))
        (let* ((count (length args)) (fixed (assoc count (clj-function-fixed function))))
          (if fixed (values (apply (cdr fixed) args))
              (invoke-clj-variadic function count args nil))))))

(defun invoke-vector (callable index)
  (multiple-value-bind (item present) (vector-key-lookup callable index)
    (unless present (raise-clj :bounds "Invalid vector index"))
    item))

(defun invoke-other-value (callable args)
  (cond ((foreign-value-p callable) (foreign-call-list callable :js-undefined args))
        ((clj-promise-p callable)
         (unless (= (length args) 1) (raise-clj :arity "A promise takes one argument"))
         (complete-pending callable :value (car args)))
        ((clj-ref-p callable) (apply #'invoke-value (read-transactional-ref callable) args))
        ((clj-multifn-p callable) (invoke-multimethod callable args))
        ((clj-transient-p callable) (transient-invoke callable args))
        ((and (fboundp 'unbound-root-p) (unbound-root-p callable))
         (raise-clj :unbound-var "Cannot invoke unbound Var ~A" (unbound-root-qualified-name callable)))
        ((and (fboundp 'clj-var-p) (clj-var-p callable))
         (apply #'invoke-value (var-value callable) args))
        ((or (named-value-p callable) (kindp callable :map))
         (unless (<= 1 (length args) 2) (raise-clj :arity "Lookup requires one or two arguments"))
         (let ((target (if (named-value-p callable) (first args) callable))
               (key (if (named-value-p callable) callable (first args))))
           (if (cdr args) (lookup-three target key (second args)) (lookup-two target key))))
        ((kindp callable :set)
         (unless (= 1 (length args)) (raise-clj :arity "Set invocation requires one key"))
         (value-get callable (first args)))
        ((kindp callable :vector)
         (unless (= 1 (length args)) (raise-clj :arity "Vector invocation requires one index"))
         (invoke-vector callable (car args)))
        (t (raise-clj :type "Value of type ~A is not callable"
                      (if (collection-p callable) (collection-kind callable) (type-of callable))))))

(defun invoke-value (callable &rest args)
  (cond ((functionp callable) (values (apply callable args)))
        ((clj-function-p callable) (invoke-clj-function callable args))
        (t (invoke-other-value callable args))))

(eval-when (:compile-toplevel :execute)
  (defmacro positional-rest-call (worker limit &rest args)
    ;; A Clojure variadic entry takes exactly LIMIT operands and a sequence.
    ;; Its caller has already checked the required arity.
    `(values
      (case ,limit
        ,@(loop for n from 0 to (length args) for tail = (nthcdr n args)
                collect `(,n (funcall ,worker ,@(subseq args 0 n)
                                      ,(when tail `(list-wrapper (list ,@tail)))))))))

  (defmacro define-positional-invoker (name &rest args)
    (let ((n (length args)))
      `(defun ,name (callable ,@args)
         (cond ((functionp callable) (values (funcall callable ,@args)))
               ((clj-function-p callable)
                (let ((fixed (assoc ,n (clj-function-fixed callable))))
                  (if fixed (values (funcall (cdr fixed) ,@args))
                      ;; Keep direct calls when every prefix plus rest fits
                      ;; four slots. Wider misses share the list reader.
                      ,(if (<= n 3)
                           `(let ((worker (clj-function-variadic callable))
                                  (limit (clj-function-limit callable)))
                              (if (and worker (<= limit ,n))
                                  (positional-rest-call worker limit ,@args)
                                  (wrong-function-arity callable ,n nil)))
                           `(invoke-clj-variadic callable ,n (list ,@args) nil)))))
               ,@(case n
                   (1 `(((named-value-p callable) (lookup-two ,(car args) callable))
                        ((collection-p callable)
                         (case (collection-kind callable)
                           (:map (values (map-lookup callable ,@args)))
                           (:vector (invoke-vector callable ,@args))
                           (:set (built-in-value-get callable ,@args))
                           (otherwise (invoke-other-value callable (list ,@args)))))))
                   (2 `(((named-value-p callable) (lookup-three ,(car args) callable ,(second args)))
                        ((kindp callable :map) (lookup-three callable ,@args)))))
               ;; Select only after invoking the dispatch function. Both stages
               ;; use the ordinary positional entry, including live Var handling.
               ((clj-multifn-p callable)
                (let ((dispatch (,name (clj-multifn-dispatch callable) ,@args)))
                  (,name (require-multimethod callable dispatch) ,@args)))
               ((clj-ref-p callable) (,name (read-transactional-ref callable) ,@args))
               ((and (fboundp 'clj-var-p) (clj-var-p callable))
                (,name (var-value callable) ,@args))
               (t (invoke-other-value callable (list ,@args))))))))

;; Forward fixed and selected calls through eight operands.
(define-positional-invoker invoke-value-0)
(define-positional-invoker invoke-value-1 x)
(define-positional-invoker invoke-value-2 x y)
(define-positional-invoker invoke-value-3 x y z)
(define-positional-invoker invoke-value-4 a b c d)
(define-positional-invoker invoke-value-5 a b c d e)
(define-positional-invoker invoke-value-6 a b c d e f)
(define-positional-invoker invoke-value-7 a b c d e f g)
(define-positional-invoker invoke-value-8 a b c d e f g h)

(defun checked-number (value)
  (unless (clj-number-p value) (raise-clj :type "Expected a number")) value)

(defun counted-range-sequence (start step remaining)
  (indexed-position start remaining step nil))

(defun range-sequence (start end step)
  (if (and end (let ((direction (number-order step 0)) (order (number-order start end)))
                 (or (null order) (case direction (1 (>= order 0)) (-1 (<= order 0)) (t (zerop order))))))
      nil
      (let ((remaining (when (and (integerp start) (integerp end) (integerp step) (/= step 0))
                         (let ((n (ceiling (- end start) step)))
                           (when (<= n #x7fffffff) n)))))
        (if remaining
            (counted-range-sequence start step remaining)
            (sequence-node (lambda () start)
                           (lambda () (range-sequence (clj-add start step) end step)) t)))))

(defun object-array-from (value)
  (setf value (array-elements value))
  (if (typep value 'simple-vector)
      value
      (let ((items (data-items value)))
        (make-array (length items) :initial-contents items))))

(defun checked-int-argument (value)
  (checked-fixed-integer value -2147483648 2147483647))

(defun checked-fixed-integer (value low high &optional allow-character)
  ;; Test exact inputs before truncating them, including boxed BigInts.
  (unless (realp value)
    (cond ((and allow-character (characterp value)) (setf value (char-code value)))
          ((clj-bigint-p value)
           (setf value (clj-bigint-integer value))
           (unless (integerp value) (raise-clj :type "Expected an integer")))
          (t (checked-number value))))
  (cond ((rationalp value)
         (when (<= low value high)
           (return-from checked-fixed-integer
             (if (integerp value) (values value 0) (truncate value)))))
        ((floatp value)
         ;; NUMBER-ORDER compares floats to the binary64 bounds. Long.MAX_VALUE
         ;; rounds to 2^63, so keep the clamp after truncation.
         (let ((special (float-special value)))
           (when (eq special :nan) (return-from checked-fixed-integer 0))
           (when (and (null special) (<= (float low 1d0) value (float high 1d0)))
             (return-from checked-fixed-integer (min high (max low (truncate value)))))))
        ((and (clj-decimal-p value)
              (not (eql -1 (number-order value low))) (not (eql 1 (number-order value high))))
         (return-from checked-fixed-integer
           (if (>= (clj-decimal-scale value) (length (integer-digits (clj-decimal-unscaled value))))
               0 (truncate (decimal-rational value))))))
  (raise-clj :arithmetic "Integer outside [~D,~D]" low high))

(defun arithmetic-op (op x y)
  (ecase op (:add (+ x y)) (:subtract (- x y)) (:multiply (* x y)) (:divide (/ x y))))

(defun double-operation (op x y)
  (let* ((a (float-special x)) (b (float-special y))
         (neg-x (logbitp 63 (ieee-bits x))) (neg-y (logbitp 63 (ieee-bits y)))
         (negative (not (eq neg-x neg-y)))
         (zero-x (and (null a) (zerop x))) (zero-y (and (null b) (zerop y))))
    (cond ((or (eq a :nan) (eq b :nan)) (special-float :nan))
          ((member op '(:add :subtract))
           (let ((negative-y (if (eq op :subtract) (not neg-y) neg-y)))
             (cond ((and a b (not (eq neg-x negative-y))) (special-float :nan))
                   (a x)
                   (b (special-float (if negative-y :negative-infinity :positive-infinity)))
                   ((and zero-x zero-y) (if (and neg-x negative-y) -0d0 0d0))
                   (t (exact-double (arithmetic-op op (rational x) (rational y)))))))
          ((if (eq op :multiply) (or (and a zero-y) (and b zero-x))
               (or (and a b) (and zero-x zero-y)))
           (special-float :nan))
          ((or a (if (eq op :multiply) b zero-y))
           (special-float (if negative :negative-infinity :positive-infinity)))
          ((or zero-x (if (eq op :multiply) zero-y b)) (if negative -0d0 0d0))
          (t (exact-double (arithmetic-op op (rational x) (rational y)))))))

(defun decimal-sum (x sx y sy)
  (when (> sx sy) (rotatef x y) (rotatef sx sy))
  (let ((scale sy) (p (car (decimal-context-settings))))
    ;; x has the coarser scale. Keep a sticky digit when y is so small
    ;; that all of its significant digits fall below x and the rounding
    ;; position. This avoids expanding billions of insignificant zeroes.
    (when (and p (/= sx sy) (not (zerop x)))
      (let* ((digits (length (integer-digits x))) (guard (+ 2 sx (max 0 (- p digits)))))
        (when (or (zerop y) (> (- sy (length (integer-digits y))) guard))
          (setf scale (min sy guard) y (signum y)))))
    (rounded-decimal (+ (if (zerop x) 0 (* x (expt 10 (- scale sx)))) y) scale)))

(defun decimal-operation (op a b)
  (let ((x (clj-decimal-unscaled a)) (y (clj-decimal-unscaled b))
        (sx (clj-decimal-scale a)) (sy (clj-decimal-scale b)))
    (ecase op
      (:multiply (rounded-decimal (* x y) (+ sx sy)))
      (:divide
       (when (zerop y) (raise-clj :arithmetic "Divide by zero"))
       (let ((quotient (decimal-from-exact (/ x y))))
         (rounded-decimal (clj-decimal-unscaled quotient) (+ (- sx sy) (clj-decimal-scale quotient)))))
      (:add (decimal-sum x sx y sy))
      (:subtract (decimal-sum x sx (- y) sy)))))

(defun exact-arithmetic-result (value op left right)
  ;; BigInt and Ratio inputs yield a BigInt when the result is integral.
  ;; Division involving the minimum Long also uses BigInt arithmetic.
  (if (integerp value)
      (integer-literal value (or (not (and (integerp left) (integerp right)))
                                 (and (eq op :divide)
                                      (or (eql left -9223372036854775808)
                                          (eql right -9223372036854775808)))))
      value))

(defun numeric-operation (op left right)
  (checked-number left)
  (checked-number right)
  ;; Numbers.minus negates a decimal under the active context before
  ;; combining it with the left operand, including a floating operand.
  (when (and (eq op :subtract) (clj-decimal-p right) (decimal-context-settings))
    (setf right (rounded-decimal (- (clj-decimal-unscaled right)) (clj-decimal-scale right)) op :add))
  (cond ((or (floatp left) (floatp right))
         (double-operation op (number-double-value left) (number-double-value right)))
        ((or (clj-decimal-p left) (clj-decimal-p right))
         (decimal-operation op (decimal-from-exact left) (decimal-from-exact right)))
        (t (let ((a (integer-magnitude left)) (b (integer-magnitude right)))
             (when (and (eq op :divide) (zerop b)) (raise-clj :arithmetic "Divide by zero"))
             (exact-arithmetic-result (arithmetic-op op a b) op left right)))))

(defun clj-add (x y)
  (if (and (integerp x) (integerp y)) (integer-literal (+ x y))
      (numeric-operation :add x y)))

(defun clj-subtract (x y)
  (if (and (integerp x) (integerp y)) (integer-literal (- x y))
      (numeric-operation :subtract x y)))

(defun clj-multiply (x y)
  (if (and (integerp x) (integerp y)) (integer-literal (* x y))
      (numeric-operation :multiply x y)))

(defun clj-divide (x y)
  (if (and (integerp x) (integerp y) (not (zerop y)))
      (exact-arithmetic-result (/ x y) :divide x y)
      (numeric-operation :divide x y)))

(defun clj-increment (x)
  (if (integerp x) (integer-literal (1+ x)) (numeric-operation :add x 1)))

(defun clj-decrement (x)
  (if (integerp x) (integer-literal (1- x)) (numeric-operation :subtract x 1)))

(defun clj-negate (x)
  (cond ((integerp x) (integer-literal (- x)))
        ((floatp x) (ieee-float (logxor (ieee-bits (number-double-value x)) #x8000000000000000)))
        (t (numeric-operation :multiply x -1))))

(defun clj-reciprocal (x) (clj-divide 1 x))

(defun clj-numeric-identity (x)
  ;; The single-argument cast to Number also admits nil.
  (and x (checked-number x)))

(defun nth-item (value n default supplied)
  (setf value (array-elements value))
  (unless (typep n '(signed-byte 32)) (setf n (checked-int-argument n)))
  (when (null value) (return-from nth-item default))
  (let ((kind (and (collection-p value) (collection-kind value))))
    (multiple-value-bind (item found)
        (cond ((eq kind :vector) (vector-index-lookup value n))
              ((member kind '(:list :seq :queue))
               (let* ((steps (max 0 n)) (data (and (eq kind :list) (collection-storage value)))
                      (items (and (consp data) data))
                      (s (if items (nthcdr steps items) (seq-value value))))
                 (unless items (loop repeat steps while s do (setf s (seq-next s))))
                 (if (and s (>= n 0)) (values (if items (car s) (seq-first s)) t)
                     (values nil nil))))
              ((vectorp value) (array-index-lookup value n))
              ((clj-matcher-p value) (return-from nth-item (regex-group-at value n default supplied)))
              ((and (clj-transient-p value) (eq :vector (clj-transient-kind value)))
               (transient-lookup value n))
              (t (raise-clj :type "nth requires an indexed or sequential value")))
      (cond (found item) (supplied default) (t (raise-clj :bounds "Invalid index ~D" n))))))

(defun checked-nth (value n) (nth-item value n nil nil))
(defun checked-nth-default (value n default) (nth-item value n default t))

(defun make-ex-info (message data &optional cause)
  (unless (and (or (null message) (stringp message))
               (or (null data) (map-value-p data))
               (or (null cause) (typep cause 'clj-error)))
    (raise-clj :type "ex-info requires a message string, data map and optional exception cause"))
  (make-condition 'clj-error :category :ex-info :message message
                  :data (or data (map-wrapper #())) :cause cause))

(defun sequence-tail (tail)
  (if (or (kindp tail :seq) (kindp tail :list)) tail (seq-value tail)))

(defun cons-value (head tail)
  (if (null tail) (list-wrapper (list head))
      (sequence-cons head (sequence-tail tail))))

(defun apply-prefix (function prefix count seq)
  ;; PREFIX is a fresh, reversed list of COUNT explicit arguments. Splice
  ;; only when all of it is consumed. Never change a shared list spine.
  (let* ((limit (and (clj-function-p function) (clj-function-limit function)))
         (items (and limit (<= count limit) (flat-list-items seq))))
    (when items
      (let* ((extra (nthcdr (- limit count) items))
             (args (if prefix (nreconc prefix items) items)))
        (return-from apply-prefix
          (if extra
              (invoke-clj-variadic function limit args
                (if (= count limit) seq (list-wrapper extra)))
              (invoke-clj-function function args)))))
    ;; Clojure's longer APPLY arity uses SPREAD, which sequences its final
    ;; operand. The one-, two- and three-item prefixes use CONS directly.
    (when (> count 3) (setf seq (seq-value seq)))
    (dolist (item prefix) (setf seq (cons-value item seq)))
    (setf seq (seq-value seq))
    (loop while (or (clj-var-p function) (clj-ref-p function))
          do (setf function (if (clj-var-p function) (var-value function) (read-transactional-ref function))))
    (cond ((clj-function-p function)
           (let* ((required (clj-function-limit function))
                  (args (loop repeat required while seq
                              collect (prog1 (seq-first seq) (setf seq (seq-next seq))))))
             (if seq (invoke-clj-variadic function required args seq)
                 (invoke-clj-function function args))))
          ((implements-owner-p function "clojure.lang.IFn")
           (call-interface "clojure.lang.IFn" "applyTo" function seq))
          (t (apply #'invoke-value function (data-items seq))))))

(defun apply-values (function &rest arguments)
  (let ((prefix nil) (count 0))
    (loop while (cdr arguments) do (push (pop arguments) prefix) (incf count))
    (apply-prefix function prefix count (car arguments))))

(defun apply-values-2 (function seq) (apply-prefix function nil 0 seq))
(defun apply-values-3 (function x seq) (apply-prefix function (list x) 1 seq))
(defun apply-values-4 (function x y seq) (apply-prefix function (list y x) 2 seq))
(defun apply-values-5 (function x y z seq) (apply-prefix function (list z y x) 3 seq))

(defvar *core-functions* (make-hash-table :test 'equal))
(defun core-function (name) (gethash name *core-functions*))
(defun core-arity-error (name args)
  (raise-clj :arity "~A called with ~D arguments" name (length args)))

(defmacro with-fixed-core-arguments ((name args &optional rest min max) parameters &body body)
  ;; &REST supplies a proper list. Check the last required cell before
  ;; binding the fixed prefix, including when its value is NIL. The public
  ;; minimum can exceed the number of named arguments (e.g. BIT-AND).
  (let* ((minimum (or min (length parameters)))
         (maximum (if rest max minimum))
         (tails (loop for tail = args then `(cdr ,tail)
                      repeat (1+ (or maximum minimum)) collect tail))
         (forms (member-if-not (lambda (f) (and (consp f) (eq (car f) 'declare))) body)))
    `(if (and ,@(when (plusp minimum) (list (nth (1- minimum) tails)))
              ,@(when maximum (list `(null ,(nth maximum tails)))))
         (let (,@(mapcar (lambda (p tail) `(,p (car ,tail))) parameters tails)
               ,@(when rest (list `(,rest ,(nth (length parameters) tails)))))
           ,@(if (and (cdr forms) (stringp (car forms)))
                 (remove (car forms) body :test #'eq :count 1) body))
         (core-arity-error ,name ,args))))

(defmacro defcore (name (min max) parameters &body body)
  (let* ((args (gensym "ARGS"))
         (rest (member '&rest parameters))
         (required (if rest (ldiff parameters rest) parameters))
         (vars (if rest (append required (cdr rest)) parameters)))
    `(setf (gethash ,name *core-functions*)
           ,(cond
              ;; With no arity checks, let the lambda handle optional defaults.
              ((and (eql min 0) (null max) rest (member (first parameters) '(&rest &optional)))
               `(lambda ,parameters ,@body))
              ;; Bound unrolled rest checks to the positional invokers' width.
              ;; Longer calls can still pass the entire suffix to the body.
              ((and (integerp min)
                    (if rest
                        (and (= (length rest) 2) (<= (length required) min 8)
                             (or (null max) (and (integerp max) (<= min max 8))))
                        (and (eql min max) (= min (length parameters))))
                    (every (lambda (p) (and (symbolp p) (not (constantp p))
                                            (not (member p lambda-list-keywords))))
                           vars)
                    (= (length vars) (length (remove-duplicates vars))))
               `(lambda (&rest ,args)
                  (with-fixed-core-arguments (,name ,args ,(second rest) ,min ,max) ,required ,@body)))
              (t
               `(lambda (&rest ,args)
                  (unless (and (>= (length ,args) ,min) ,(if max `(<= (length ,args) ,max) t))
                    (core-arity-error ,name ,args))
                  (apply (lambda ,parameters ,@body) ,args)))))))

(defvar *core-call-workers* (make-hash-table :test 'equal))
(defvar *core-callable-plans* (make-hash-table :test 'eq))

(defun positional-plan-worker (workers arity)
  ;; The overflow entry precedes the workers indexed by exact arity.
  (let ((fixed (nthcdr arity (cdr workers))))
    (if fixed (car fixed) (car workers))))

(defun core-call-worker (plan arity)
  (positional-plan-worker (cddr plan) arity))

(defun register-core-workers (name function guarded overflow fixed)
  ;; Keep each public generation paired with its lowering plan and the
  ;; positional callables that already exist in its installation.
  (let* ((key (concatenate 'string "clojure.core/" name))
         (old (gethash key *core-call-workers*))
         (plan (list* function guarded overflow fixed)))
    (when old
      (let* ((previous (car old))
             (others (remove old (gethash previous *core-callable-plans*) :key #'car :test #'eq)))
        (if others (setf (gethash previous *core-callable-plans*) others)
            (remhash previous *core-callable-plans*))))
    (flet ((worker-function (worker)
             (when (and worker (symbolp worker) (not (eq worker t)) (fboundp worker))
               (symbol-function worker))))
      (push (cons plan (mapcar #'worker-function (cddr plan))) (gethash function *core-callable-plans*)))
    (setf (gethash name *core-functions*) function
          (gethash key *core-call-workers*) plan))
  function)

(eval-when (:compile-toplevel :execute)
  (defmacro positional-rest-worker (worker limit arity)
    ;; One closure per selected arity, created at the loop or callback site.
    `(case ,arity
       ,@(loop for n from 0 to 8 for args = (loop repeat n collect (gensym "ARG"))
               collect `(,n (lambda ,args (positional-rest-call ,worker ,limit ,@args)))))))

(defun positional-worker (callable arity)
  (cond ((functionp callable)
         (let ((entries (gethash callable *core-callable-plans*)))
           (or (and entries (null (cdr entries)) (positional-plan-worker (cdar entries) arity))
               callable)))
        ((clj-function-p callable)
         (or (cdr (assoc arity (clj-function-fixed callable)))
             (let ((worker (clj-function-variadic callable))
                   (limit (clj-function-limit callable)))
               (when (and worker (<= limit arity))
                 (positional-rest-worker worker limit arity)))))))

(eval-when (:compile-toplevel :execute)
  (defmacro define-callback-selector (name invoke &rest parameters)
    (let ((arity (length parameters)))
      `(defun ,name (callable)
         ;; Delay errors until invocation. A held Var reads its binding on every callback.
         (or (positional-worker callable ,arity)
             (cond ((clj-var-p callable)
                    (lambda ,parameters (,invoke (var-value callable) ,@parameters)))
                   (t (lambda ,parameters (,invoke callable ,@parameters)))))))))

(define-callback-selector unary-callable invoke-value-1 x)
(define-callback-selector binary-callable invoke-value-2 a b)
(define-callback-selector ternary-callable invoke-value-3 a b c)

(defmacro defcore-forward (name (minimum maximum &optional guarded) first &rest more)
  ;; Each worker receives the original operands in order. A single worker
  ;; can serve an entire interval, including optional and variadic entries.
  ;; For an unbounded interval FIRST handles the public entry and overflow,
  ;; with optional exact workers starting at MINIMUM.
  ;; GUARDED also permits a live call to use the worker after comparing
  ;; the captured operator with this installation's primitive.
  (let* ((args (gensym "ARGS"))
         (fixed (and maximum (= minimum maximum)))
         (parameters (loop repeat minimum collect (gensym "ARG")))
         (workers (cond ((null maximum) more)
                        (more (cons first more))
                        (t (make-list (1+ (- maximum minimum)) :initial-element first)))))
    (when (and more maximum (/= (length workers) (1+ (- maximum minimum))))
      (error "Wrong number of positional workers for ~A" name))
    `(register-core-workers
      ,name
      (lambda (&rest ,args)
        ,(cond (fixed `(with-fixed-core-arguments (,name ,args) ,parameters (,first ,@parameters)))
               ((and maximum more)
                `(case (length ,args)
                   ,@(loop for worker in workers for n from minimum
                           collect `(,n (apply #',worker ,args)))
                   (otherwise (core-arity-error ,name ,args))))
               (t `(if (<= ,minimum (length ,args) ,@(when maximum (list maximum)))
                       (apply #',first ,args)
                       (core-arity-error ,name ,args)))))
      ,guarded ',(unless maximum first) ',(append (make-list minimum) workers))))

(defcore-forward "get" (2 3) lookup-two lookup-three)
(defcore "get-in" (2 3) (v keys &optional (default nil supplied))
  (let ((sentinel (cons nil nil)))
    (loop for s = (seq-value keys) then (seq-next s) while s do
      (setf v (if supplied (lookup-three v (seq-first s) sentinel) (lookup-two v (seq-first s))))
      (when (eq v sentinel) (return default))
      finally (return v))))
(defcore-forward "assoc" (3 nil) value-assoc assoc-pair)
(defcore "contains?" (2 2) (v k)
  (setf v (array-elements v))
  (unless (or (null v) (vectorp v) (map-value-p v) (kindp v :set) (kindp v :vector)
              (clj-transient-p v))
    (raise-clj :type "contains? requires an associative or indexed value"))
  (when (and (vectorp v) (not (clj-number-p k)))
    (raise-clj :type "Array and string membership requires a numeric index"))
  (clj-bool (nth-value 1 (value-lookup v k))))
(defcore "conj" (0 nil) (&optional (v (vector-value nil)) &rest items)
  (reduce #'conj-one items :initial-value v))
(register-core-workers "conj" (core-function "conj") t nil '(nil nil conj-one))
(defcore-forward "count" (1 1) value-count)

(defun clj-seq-test (v)
  (clj-bool (and (collection-p v) (case (collection-kind v) ((:list :seq :queue) t)))))

(defcore-forward "seq" (1 1 t) seq-value)
(defcore-forward "seq?" (1 1 t) clj-seq-test)
(defcore "seqable?" (1 1) (v)
  (clj-bool (or (null v) (collection-p v) (vectorp (array-elements v)) (record-value-p v)
                (implements-owner-p v "clojure.lang.Seqable"))))
(defcore "sequential?" (1 1) (v) (clj-bool (seq-value-p v)))
(defcore "counted?" (1 1) (v)
  (clj-bool (or (record-value-p v) (clj-transient-p v) (and (collection-p v)
                 (or (not (kindp v :seq))
                     (let ((state (collection-storage v)))
                       (cursor-count state))))
                (implements-owner-p v "clojure.lang.Counted"))))
(defcore "coll?" (1 1) (v) (clj-bool (or (collection-p v) (record-value-p v))))
(defcore "associative?" (1 1) (v) (clj-bool (or (map-value-p v) (kindp v :vector))))
(defcore "map?" (1 1) (v) (clj-bool (map-value-p v)))
(defcore "record?" (1 1) (v) (clj-bool (record-value-p v)))
(defcore "map-entry?" (1 1) (v) (clj-bool (map-entry-p v)))
(defcore "set?" (1 1) (v) (clj-bool (kindp v :set)))
(defcore "list?" (1 1) (v) (clj-bool (kindp v :list)))
(defcore-forward "cons" (2 2) cons-value)
(defcore "range" (0 3) (&rest args)
  (mapc #'checked-number args)
  (let ((start (if (cdr args) (first args) 0))
        (end (if (cdr args) (second args) (first args)))
        (step (if (cddr args) (third args) 1)))
    (or (range-sequence start end step) *empty-list*)))
(defcore "to-array" (1 1) (v) (if (reference-array-p v) v (object-array-from v)))
(defcore "object-array" (1 1) (v)
  (setf v (array-elements v))
  (if (clj-number-p v)
      (let ((size (number-int-value v)))
        (unless (<= 0 size (1- array-dimension-limit)) (raise-clj :bounds "Invalid array size ~D" size))
        (make-array size :initial-element nil))
      (if (simple-vector-p v) (copy-seq v) (object-array-from v))))
(defun clj-first (v)
  (with-seq-storage (v state) (cursor-read :first v state) (list-storage-first state)
    (if (stringp v) (values (text-lookup v 0))
        (seq-first (seq-from-collection v)))))

(defun clj-tail (v)
  (with-seq-storage (v state) (cursor-read :rest v state) (list-storage-next state)
    (seq-tail (seq-from-collection v))))

;; REST preserves an unforced tail. NEXT asks whether it is nonempty.
(defun clj-rest (v) (or (clj-tail v) *empty-list*))
(defun clj-next (v)
  (with-seq-storage (v state) (cursor-read :next v state) (list-storage-next state)
    (seq-value (seq-tail (seq-from-collection v)))))
(defcore-forward "first" (1 1 t) clj-first)
(defcore-forward "rest" (1 1 t) clj-rest)
(defcore-forward "next" (1 1 t) clj-next)

(defun sequence-chunk (items index more)
  ;; MORE is the pending tail shared by all suffixes of this block.
  ;; Expose only its unconsumed portion to the next map or reduction.
  (let ((tail nil))
    (sequence-wrapper
                 (lambda (request)
                   (ecase request
                     (:first (svref items index))
                     (:count nil)
                     (:chunked t)
                     (:chunk (values items index (- (length items) index) more))
                     (:reducer
                      (lambda (step acc)
                        (loop for i from index below (length items)
                              do (advance-reduction acc (funcall step acc (svref items i)))
                              finally (return (values acc more)))))
                     ((:rest :next :peek-rest)
                      (if (< (1+ index) (length items))
                          (or tail (setf tail (sequence-chunk items (1+ index) more)))
                          (if (eq request :next) (seq-value more) more))))))))

(defun map-block (step source start count)
  ;; Fetch each element after the previous callback, even for a vector
  ;; backed by a mutable object array. Publish only a complete result.
  (let ((items (make-array count)))
    (if (integerp source)
        (loop for i below count for x = start then (+ x source) do
          (setf (svref items i) (funcall step x)))
        (loop for i below count do
          (setf (svref items i) (funcall step (svref source (+ start i))))))
    items))

(defun concrete-cursor-state (s)
  (let ((state (and (kindp s :seq) (collection-storage s))))
    (when (or (consp state) (functionp state)) state)))

(defun clj-chunked-seq-test (s)
  (let ((state (concrete-cursor-state s)))
    (clj-bool (and state (cursor-chunked state)))))
(defcore-forward "chunked-seq?" (1 1) clj-chunked-seq-test)

(defun filter-block (step source start count)
  ;; Only the selected part is visible to downstream chunk operations.
  (let* ((items (make-array count)) (size 0)
         (range (integerp source)) (stride (if range source 1)))
    (loop repeat count for i = start then (+ i stride)
          for x = (if range i (svref source i)) do
      (when (truthy-p (funcall step x))
        (setf (svref items size) x)
        (incf size)))
    (cond ((= size count) items)
          ((plusp size) (subseq items 0 size)))))

(defun mapped-chunk (f s recur &optional filtering)
  ;; The source body has already read its live SEQ Var. Only concrete
  ;; chunked cursors bypass the scalar FIRST, REST and CONS branch.
  (let ((state (concrete-cursor-state s)))
    (multiple-value-bind (block start count more) (when state (cursor-chunk state))
      (unless block (raise-clj :type "Expected a chunked sequence"))
      (let* ((step (unary-callable f))
             (items (if (truthy-p filtering)
                        (filter-block step block start count)
                        (map-block step block start count)))
             (tail (invoke-value-1 recur more)))
        ;; Skip an empty result without forcing the tail recursively.
        (if items (sequence-chunk items 0 (sequence-tail tail)) tail)))))

(defun mapped-sequence (f input)
  ;; Select a positional entry once, but read held Vars at each invocation.
  ;; A failed block stays pending. Completed upstream blocks remain shared.
  (let ((step (unary-callable f)))
    (labels ((walk (source)
               (lazy-sequence
                (lambda ()
                  (let ((s (seq-value source)))
                    (when (truthy-p s)
                      (let ((state (concrete-cursor-state s)))
                        (multiple-value-bind (block start count more) (when state (cursor-chunk state))
                          (if block
                              (sequence-chunk (map-block step block start count) 0 (walk more))
                              ;; A delegated seq can be deferred. FIRST and
                              ;; REST must then project it independently.
                              (let ((x (if state (cursor-read :first s state) (clj-first s)))
                                    (tail (if state (cursor-read :rest s state) (clj-rest s))))
                                (sequence-cons (funcall step x) (walk tail))))))))))))
      (walk input))))

(defcore-forward "nth" (2 3) checked-nth checked-nth-default)
(defcore-forward "apply" (2 nil) apply-values apply-values-2 apply-values-3 apply-values-4 apply-values-5)
(defcore "list*" (1 nil) (&rest xs)
  (let* ((prefix (butlast xs)) (tail (car (last xs))))
    (when (or (null prefix) (nthcdr 3 prefix)) (setf tail (seq-value tail)))
    (dolist (item (reverse prefix) tail) (setf tail (cons-value item tail)))))
(defcore "vector" (0 nil) (&rest args) (vector-value args))
(defcore "vector?" (1 1) (v) (clj-bool (kindp v :vector)))
(defcore "vec" (1 1) (v)
  (setf v (array-elements v))
  (cond ((map-entry-p v) (%collection :vector (collection-storage v)))
        ((kindp v :vector) (if (value-meta v) (with-value-meta v nil) v))
        ;; Object arrays can back a vector directly. Persistent updates copy
        ;; the backing so future array writes do not affect the new vector.
        ((simple-vector-p v) (%collection :vector v))
        (t (vector-value (data-items v)))))
(defcore "realized?" (1 1) (v)
  (let ((state (and (kindp v :seq) (collection-storage v))))
    (cond ((deferred-sequence-p state) (clj-bool (null (deferred-sequence-thunk state))))
          ((clj-delay-p v) (clj-bool (null (clj-delay-thunk v))))
          ((completion-p v) (clj-bool (completion-status v)))
          ((implements-owner-p v "clojure.lang.IPending")
           (call-interface "clojure.lang.IPending" "isRealized" v))
          (t (raise-clj :type "Expected a pending value")))))
(defcore "list" (0 nil) (&rest args) (make-data :list args))
(defun clj-peek (v)
  (case (and (collection-p v) (collection-kind v))
    (:list (list-storage-first (collection-storage v)))
    (:queue (car (queue-front (collection-storage v))))
    (:vector (vector-index-lookup v nil))
    (otherwise (when v (raise-clj :type "peek requires a stack")))))

(defun clj-pop (v)
  (let ((kind (and (collection-p v) (collection-kind v))))
    (case kind
      (:queue (let ((state (collection-storage v)))
                (if state (queue-with-state v (queue-drop state)) v)))
      ((:list :vector)
       (when (zerop (value-count v)) (raise-clj :bounds "Cannot pop an empty stack"))
       (cond ((eq kind :list) (or (seq-tail v) (with-value-meta *empty-list* (value-meta v))))
             ((subvector-p v) (subvector-pop v))
             (t (%collection :vector (vector-storage-pop (vector-storage-for-update v)) (value-meta v)))))
      (otherwise (when v (raise-clj :type "pop requires a stack"))))))

(defcore-forward "peek" (1 1 t) clj-peek)
(defcore-forward "pop" (1 1 t) clj-pop)
(defcore "empty" (1 1) (v)
  (when (record-value-p v) (raise-clj :type "Cannot create an empty record"))
  (when (and (collection-p v) (not (map-entry-p v)))
    (let ((data (collection-storage v)) (meta (value-meta v)))
      (ecase (collection-kind v)
        ((:map :set)
         (map-or-set-with-storage v (collection-kind v)
           (cond ((simple-vector-p data) #())
                 ((or (consp data) (typep data 'fset:ch-map)) (empty-hash-storage))
                 ((kindp v :map) (fset2:empty-map-like data))
                 (t (fset2:empty-set-like data))) meta))
        (:vector (%collection :vector #() meta))
        (:queue (%collection :queue nil meta))
        (:list (with-value-meta *empty-list* meta))
        (:seq *empty-list*)))))

(defun without-key (v k kind)
  (when v
    (unless (kindp v kind) (raise-clj :type "Expected a ~A" kind))
    (let* ((data (collection-storage v))
           (new (if (or (simple-vector-p data) (consp data))
                    (let* ((hash-p (consp data)) (pairs (if hash-p (flat-hash-pairs data nil) data))
                           (spill (and hash-p (cadr data)))
                           (i (if hash-p (flat-hash-index pairs (length pairs) k)
                                  (array-map-index pairs k nil))))
                      (cond (i (let ((copy (concatenate 'vector (subseq pairs 0 i) (subseq pairs (+ i 2)))))
                                 (if hash-p (hash-storage copy spill) copy)))
                            (spill
                             (let ((table (fset2:less (cdr spill) (storage-object k))))
                               (if (eq table (cdr spill)) data
                                   (hash-storage pairs (unless (zerop (fset2:size table))
                                                         (cons (car spill) table))))))
                            (t (when hash-p (hash-miss k)) data)))
                    (with-tree-order v (fset2:less data (storage-object k))))))
      (if (eq data new) v (map-or-set-with-storage v kind new (value-meta v))))))

(defun without-keys (v keys kind)
  (dolist (k keys v) (setf v (without-key v k kind))))

(defun dissoc-key (value key)
  (if (record-value-p value) (record-dissoc value key) (without-key value key :map)))

(defun disj-key (value key) (without-key value key :set))

(defcore "dissoc" (1 nil) (v &rest keys)
  (if (record-value-p v) (reduce #'dissoc-key keys :initial-value v) (without-keys v keys :map)))
(defcore "disj" (1 nil) (v &rest keys) (without-keys v keys :set))
(register-core-workers "dissoc" (core-function "dissoc") nil nil '(nil nil dissoc-key))
(register-core-workers "disj" (core-function "disj") nil nil '(nil nil disj-key))

(defun entry-part (entry i)
  ;; NIL requests the whole pair for consumers of both slots.
  (unless (map-entry-p entry) (raise-clj :type "Expected a map entry"))
  (let ((pair (collection-storage entry)))
    (unless (and (simple-vector-p pair) (eql 2 (length pair)))
      (raise-clj :bounds "Invalid map entry storage"))
    (if i (svref pair i) pair)))

(defcore "key" (1 1) (v) (entry-part v 0))
(defcore "val" (1 1) (v) (entry-part v 1))

(defun map-projection (seq i lazy)
  (when seq
    (sequence-node (lambda () (entry-part (seq-first seq) i))
                   (lambda () (map-projection (seq-next seq) i lazy))
                   lazy)))

(defun array-map-projection (pairs index)
  ;; Preserve the uncounted, scalar cursor. An even INDEX selects keys
  ;; and an odd INDEX selects values, so round the slot count up.
  (when (< index (length pairs))
    (sequence-position nil (svref pairs index)
      (array-map-projection pairs (+ index 2))
      index 2 (ash (- (1+ (length pairs)) index) -1))))

(defun project-map (value part)
  (let ((storage (and (kindp value :map) (collection-storage value))))
    (cond ((simple-vector-p storage) (array-map-projection storage part))
          ((and (consp storage) (flat-hash-pairs storage nil) (null (cadr storage)))
           (array-map-projection (cddr storage) part))
          ;; KEYS and VALS also accept a lazy sequence of map entries.
          (t (map-projection (seq-value value) part (not (map-value-p value)))))))

(defcore "keys" (1 1) (v) (project-map v 0))
(defcore "vals" (1 1) (v) (project-map v 1))
(defcore "find" (2 2) (v k)
  (when v
    (unless (or (map-value-p v) (kindp v :vector)
                (and (clj-transient-p v) (not (eq :set (clj-transient-kind v)))))
      (raise-clj :type "find requires an associative value"))
    (multiple-value-bind (val present key) (value-lookup v k)
      (when present (entry-value (if (or (kindp v :vector) (clj-transient-p v)) k key) val)))))
(defcore "rseq" (1 1) (v)
  (cond ((kindp v :vector) (vector-sequence v t))
        ((sorted-collection-p v)
         (nonempty-cursor (fset2:fun-iterator (collection-storage v) :from-end? t) (kindp v :map)))
        ((implements-owner-p v "clojure.lang.Reversible") (call-interface "clojure.lang.Reversible" "rseq" v))
        (t (raise-clj :type "Expected a reversible collection"))))
(defun map-from-pairs (storage args &optional (comparator nil supplied))
  (when (oddp (length args)) (raise-clj :arity "Map constructor expects key/value pairs"))
  (loop with result = (if supplied (%ordered-collection :map storage nil comparator) (map-wrapper storage))
        for (k v) on args by #'cddr
        do (setf result (assoc-pair result k v)) finally (return result)))
(defcore "hash-map" (0 nil) (&rest args)
  (if args (map-from-pairs (empty-hash-storage) args) (map-wrapper #())))
(defcore "array-map" (0 nil) (&rest args) (array-map-from-pairs args))
(defcore "hash-set" (0 nil) (&rest args)
  (let ((members (empty-hash-storage)))
    (dolist (item args) (setf members (hash-assoc members item item :replace)))
    (%collection :set members)))
(defcore "sorted-map" (0 nil) (&rest args)
  (map-from-pairs (fset2:empty-wb-map :default nil :key-compare-fn-name 'sorted-key-order
                                      :val-compare-fn-name 'fset:eql-compare)
                  args))
(defcore "sorted-set" (0 nil) (&rest args)
  (reduce #'conj-one args :initial-value
          (%collection :set (fset2:empty-wb-set :compare-fn-name 'sorted-key-order))))
(defcore "sorted-map-by" (1 nil) (comparator &rest args)
  (require-comparator comparator)
  (map-from-pairs (fset2:empty-wb-map :default nil :key-compare-fn-name 'custom-tree-order
                                      :val-compare-fn-name 'fset:eql-compare)
                  args comparator))
(defcore "sorted-set-by" (1 nil) (comparator &rest args)
  (require-comparator comparator)
  (reduce #'conj-one args :initial-value
          (%ordered-collection :set (fset2:empty-wb-set :compare-fn-name 'custom-tree-order) nil comparator)))
(defcore "compare" (2 2) (a b)
  (ecase (sorted-key-order a b) (:less -1) (:equal 0) (:greater 1)))

(defun natural-sort-order (a b)
  ;; Arrays.sort with an explicitly null comparator asks the left element
  ;; for its natural order. The ordinary one-argument Clojure sort uses compare.
  (when (or (clj-nil-p a) (clj-nil-p b) (clj-bigint-p a))
    (raise-clj :comparison "Array elements have no natural ordering"))
  (when (and (clj-number-p a) (not (typep a 'ratio)))
    (unless (and (eq (language-class a) (language-class b))
                 (or (not (floatp a)) (eq (type-of a) (type-of b))))
      (raise-clj :comparison "Different numeric classes have no natural ordering"))
    (when (floatp a)
      (let ((x (float-special a)) (y (float-special b)))
        (when (or (eq x :nan) (eq y :nan))
          (return-from natural-sort-order (cond ((eq x y) :equal) ((eq x :nan) :greater) (t :less))))
        (when (and (null x) (null y) (zerop a) (zerop b))
          (return-from natural-sort-order (numeric-order (float-sign a) (float-sign b)))))))
  (check-sorted-key a)
  (sorted-key-order a b))

(defun sorted-items (collection less)
  (let ((items (object-array-from collection)))
    (if (zerop (length items)) *empty-list*
        (with-value-meta (array-language-seq (stable-sort items less) 0) (value-meta collection)))))

(defcore "sort" (1 2) (first &optional (collection nil supplied))
  (if supplied
      (if (seq-value collection)
          (progn (require-comparator first)
                 (sorted-items collection (if first (lambda (a b) (minusp (comparator-result first a b)))
                                              (lambda (a b) (eq :less (natural-sort-order a b))))))
          *empty-list*)
      (sorted-items first (lambda (a b) (eq :less (sorted-key-order a b))))))

(defcore "sort-by" (2 3) (key first &optional (collection nil supplied))
  (sorted-items (if supplied collection first)
                (lambda (a b)
                  (let ((x (invoke-value-1 key a)) (y (invoke-value-1 key b)))
                    (if supplied (minusp (comparator-result first x y))
                        (eq :less (sorted-key-order x y)))))))
(defcore "sorted?" (1 1) (v) (clj-bool (sorted-collection-p v)))
(defcore-forward "meta" (1 1) value-meta)
(defcore-forward "with-meta" (2 2) with-value-meta)
(defun clj-equal (left right) (clj-bool (value-equal left right)))
(defcore "=" (1 nil) (&rest xs) (clj-bool (every #'value-equal xs (cdr xs))))
(register-core-workers "=" (core-function "=") nil nil '(nil t clj-equal))
(defun identical-value-p (x y)
  (or (eq x y) (foreign-identical-p x y)))
(defun clj-identical (x y) (clj-bool (identical-value-p x y)))
(defcore-forward "identical?" (2 2) clj-identical)
(defcore-forward "hash" (1 1) value-hash)
(defcore "not" (1 1) (x) (clj-bool (not (truthy-p x))))
(defcore "fn?" (1 1) (v)
  (clj-bool (or (clj-function-p v) (and (functionp v) (not (implements-owner-p v "clojure.lang.IFn")))
                (foreign-function-p v))))
(defcore "ifn?" (1 1) (v)
  (clj-bool (or (clj-function-p v) (clj-multifn-p v) (clj-ref-p v) (clj-promise-p v) (functionp v) (named-value-p v) (clj-var-p v)
                (kindp v :map) (kindp v :vector) (kindp v :set) (clj-transient-p v) (foreign-function-p v))))
(defun clj-nil-test (x) (clj-bool (clj-nil-p x)))
(defcore-forward "nil?" (1 1) clj-nil-test)
(defcore "true?" (1 1) (x) (clj-bool (eq x t)))
(defcore "false?" (1 1) (x) (clj-bool (eq x :false)))
(defcore "number?" (1 1) (v) (clj-bool (clj-number-p v)))
(defcore "integer?" (1 1) (v) (clj-bool (clj-integer-p v)))
(defcore "int?" (1 1) (v) (clj-bool (integerp v)))
(defcore "nat-int?" (1 1) (v) (clj-bool (and (integerp v) (not (minusp v)))))
(defcore "pos-int?" (1 1) (v) (clj-bool (and (integerp v) (plusp v))))
(defcore "neg-int?" (1 1) (v) (clj-bool (and (integerp v) (minusp v))))
(defcore "ratio?" (1 1) (v) (clj-bool (typep v 'ratio)))
(defcore "rational?" (1 1) (v) (clj-bool (and (clj-number-p v) (not (floatp v)))))
(defcore "decimal?" (1 1) (v) (clj-bool (clj-decimal-p v)))
(defcore "float?" (1 1) (v) (clj-bool (floatp v)))
(defcore "double?" (1 1) (v) (clj-bool (typep v 'double-float)))
(defcore "NaN?" (1 1) (v) (clj-bool (eq (float-special (number-double-value v)) :nan)))
(defcore "infinite?" (1 1) (v)
  (clj-bool (member (float-special (number-double-value v)) '(:positive-infinity :negative-infinity))))
(defcore-forward "double" (1 1) number-double-value)
(defcore "float" (1 1) (v)
  (if (typep v 'single-float) v
      (let* ((d (number-double-value v)) (special (float-special d)))
        (cond ((eq special :nan) (special-float :nan 0f0))
              ((or special (> (abs d) most-positive-single-float)) (raise-clj :arithmetic "Float out of range"))
              (t (float d 0f0))))))
(defcore "int" (1 1) (v) (if (characterp v) (char-code v) (checked-int-argument v)))
(defcore "long" (1 1) (v) (checked-fixed-integer v -9223372036854775808 9223372036854775807 t))
(defcore "byte" (1 1) (v) (checked-fixed-integer v -128 127 t))
(defcore "short" (1 1) (v) (checked-fixed-integer v -32768 32767 t))
(defcore "char?" (1 1) (v) (clj-bool (characterp v)))
(defun checked-code-char (code)
  ;; Host Lisp characters can include codes missing from the target.
  (or (and (<= 0 code #x10ffff) (not (<= #xd800 code #xdfff)) (code-char code))
      (raise-clj :arithmetic "Invalid Unicode scalar value ~D" code)))

(defcore "char" (1 1) (v)
  (if (characterp v) v (checked-code-char (checked-fixed-integer v 0 #x10ffff))))
(defcore "boolean?" (1 1) (v) (clj-bool (or (eq v t) (eq v :false))))
(defcore "string?" (1 1) (v) (clj-bool (stringp v)))
(defcore "keyword?" (1 1) (v) (clj-bool (and (named-value-p v) (eq (named-value-kind v) :keyword))))
(defcore "symbol?" (1 1) (v) (clj-bool (and (named-value-p v) (eq (named-value-kind v) :symbol))))
(defcore "ident?" (1 1) (v) (clj-bool (named-value-p v)))
(defun clj-boolean (v) (clj-bool (truthy-p v)))
(defcore-forward "boolean" (1 1) clj-boolean)
(defcore "any?" (1 1) (v) (declare (ignore v)) t)
(defcore "symbol" (1 2) (value &optional (name nil supplied))
  (construct-name :symbol value name supplied))
(defcore "gensym" (0 1) (&optional (prefix "G__"))
  (unless (stringp prefix) (raise-clj :type "Expected a symbol prefix string"))
  (binding-temp prefix))
(defcore "keyword" (1 2) (value &optional (name nil supplied))
  (construct-name :keyword value name supplied))
(defcore "name" (1 1) (v)
  (cond ((stringp v) v)
        ((named-value-p v) (subseq (named-value-text v) (1+ (or (named-value-separator v) -1))))
        (t (raise-clj :type "name requires a string, symbol or keyword"))))
(defcore "namespace" (1 1) (v)
  (unless (named-value-p v) (raise-clj :type "namespace requires a symbol or keyword"))
  (when (named-value-separator v) (subseq (named-value-text v) 0 (named-value-separator v))))

(defun checked-bigint-integer (x)
  (if (clj-bigint-p x) (clj-bigint-integer x)
      (raise-clj :type "Expected an integer")))

(defun clj-even (x)
  (clj-bool (evenp (if (integerp x) x (checked-bigint-integer x)))))

(defun clj-odd (x)
  (clj-bool (oddp (if (integerp x) x (checked-bigint-integer x)))))

(defcore-forward "even?" (1 1) clj-even)
(defcore-forward "odd?" (1 1) clj-odd)

(defmacro defcore-sign-test (name worker predicate order)
  `(progn
     (defun ,worker (x)
       (clj-bool (if (integerp x) (,predicate x) (eql (number-order x 0) ,order))))
     (defcore-forward ,name (1 1) ,worker)))

(defcore-sign-test "zero?" clj-zero zerop 0)
(defcore-sign-test "pos?" clj-positive plusp 1)
(defcore-sign-test "neg?" clj-negative minusp -1)

(defmacro defcore-fixed-arithmetic (name entry worker arity)
  (let ((parameters (loop repeat arity collect (gensym "ARG"))))
    `(progn
       (defun ,entry (&rest args)
         (with-fixed-core-arguments (,name args) ,parameters (,worker ,@parameters)))
       (register-core-workers ,name #',entry t nil ',(append (make-list arity) (list worker))))))

(defmacro defcore-arithmetic-fold (name entry unary binary &optional (identity nil supplied))
  `(progn
     (defun ,entry (&rest args)
       (cond ((null args) ,(if supplied identity `(core-arity-error ,name args)))
             ((null (cdr args)) (,unary (car args)))
             (t (let ((value (car args)))
                  (dolist (item (cdr args) value) (setf value (,binary value item)))))))
     (register-core-workers ,name #',entry t ',entry '(,identity ,unary ,binary))))

(defcore-fixed-arithmetic "inc" core-increment clj-increment 1)
(defcore-fixed-arithmetic "inc'" core-increment-prime clj-increment 1)
(defcore-fixed-arithmetic "dec" core-decrement clj-decrement 1)
(defcore-fixed-arithmetic "dec'" core-decrement-prime clj-decrement 1)
(defcore-arithmetic-fold "+" core-add clj-numeric-identity clj-add 0)
(defcore-arithmetic-fold "+'" core-add-prime clj-numeric-identity clj-add 0)
(defcore-arithmetic-fold "*" core-multiply clj-numeric-identity clj-multiply 1)
(defcore-arithmetic-fold "*'" core-multiply-prime clj-numeric-identity clj-multiply 1)
(defcore-arithmetic-fold "-" core-subtract clj-negate clj-subtract)
(defcore-arithmetic-fold "-'" core-subtract-prime clj-negate clj-subtract)
(defcore-arithmetic-fold "/" core-divide clj-reciprocal clj-divide)

(defmacro accepted-order-p (left right accepted &optional integer-relation)
  ;; A statically known relation can test two integers directly. The shared
  ;; variadic loop computes the order once and tests its runtime acceptance set.
  (let ((integers `(and (integerp ,left) (integerp ,right)))
        (order `(number-order ,left ,right)))
    (if integer-relation
        `(if ,integers (,integer-relation ,left ,right) (member ,order ,accepted))
        `(member (if ,integers (cond ((< ,left ,right) -1) ((> ,left ,right) 1) (t 0))
                     ,order)
                 ,accepted))))

(defun ordered-values (args accepted name)
  (unless args (core-arity-error name nil))
  (let ((left (pop args)))
    (dolist (right args t)
      (unless (accepted-order-p left right accepted) (return :false))
      (setq left right))))

(defmacro defcore-order (name worker relation accepted)
  `(progn
     (defun ,worker (left right)
       (clj-bool (accepted-order-p left right ',accepted ,relation)))
     (register-core-workers ,name (lambda (&rest args) (ordered-values args ',accepted ,name))
                            t nil '(nil t ,worker))))

(defcore-order "<" clj-less < (-1))
(defcore-order ">" clj-greater > (1))
(defcore-order "<=" clj-less-equal <= (-1 0))
(defcore-order ">=" clj-greater-equal >= (0 1))
(defcore-order "==" clj-number-equal = (0))

(defun signed-long-bits (bits)
  (let ((low (ldb (byte 64 0) bits)))
    (if (logbitp 63 low) (- low #x10000000000000000) low)))

(defun bit-operand (x)
  (unless (typep x '(signed-byte 64))
    (raise-clj :argument "Bit operations require fixed-width integers"))
  x)

(defun fold-bits (operation x args)
  (reduce (lambda (a b) (funcall operation a (bit-operand b))) args :initial-value (bit-operand x)))

(defcore "bit-and" (2 nil) (x &rest xs) (fold-bits #'logand x xs))
(defcore "bit-or" (2 nil) (x &rest xs) (fold-bits #'logior x xs))
(defcore "bit-xor" (2 nil) (x &rest xs) (fold-bits #'logxor x xs))
(defcore "bit-and-not" (2 nil) (x &rest xs) (fold-bits #'logandc2 x xs))
(defcore "bit-not" (1 1) (x) (lognot (bit-operand x)))
(defun bit-position-64 (n) (logand 63 (bit-operand n)))
(defcore "bit-test" (2 2) (x n) (clj-bool (logbitp (bit-position-64 n) (bit-operand x))))
(defcore "bit-set" (2 2) (x n)
  (signed-long-bits (logior (bit-operand x) (ash 1 (bit-position-64 n)))))
(defcore "bit-clear" (2 2) (x n)
  (signed-long-bits (logandc2 (bit-operand x) (ash 1 (bit-position-64 n)))))
(defcore "bit-flip" (2 2) (x n)
  (signed-long-bits (logxor (bit-operand x) (ash 1 (bit-position-64 n)))))
(defcore "bit-shift-left" (2 2) (x n)
  (signed-long-bits (ash (bit-operand x) (bit-position-64 n))))
(defcore "bit-shift-right" (2 2) (x n) (ash (bit-operand x) (- (bit-position-64 n))))
(defcore "unsigned-bit-shift-right" (2 2) (x n)
  (signed-long-bits (ash (ldb (byte 64 0) (bit-operand x)) (- (bit-position-64 n)))))

(defun decimal-integral-quotient (left right)
  ;; BigDecimal.divideToIntegralValue prefers the difference of the scales,
  ;; retaining negative scale only for trailing zeroes in the quotient.
  (let* ((x (clj-decimal-unscaled left)) (y (clj-decimal-unscaled right))
         (scale (- (clj-decimal-scale left) (clj-decimal-scale right))))
    (cond ((minusp (decimal-order (make-decimal (abs x) scale) (make-decimal (abs y) 0)))
           (make-decimal 0 (min 2147483647 (max -2147483648 scale))))
          ((>= scale 0)
           (let ((unit (expt 10 scale)))
             (rounded-decimal (* unit (truncate x (* y unit))) scale :unnecessary)))
          (t (multiple-value-bind (q r) (truncate x y)
               (let ((s scale) (p (car (decimal-context-settings))))
                 ;; Stop at the last nonzero quotient digit if the division
                 ;; terminates. A quotient like 1E+10000000 / 2 stays compact.
                 (loop while (and (minusp s) (not (zerop r))) do
                   (when (and p (not (zerop q)) (>= (length (integer-digits q)) p))
                     (unless (minusp (decimal-order (make-decimal (abs r) s) (make-decimal (abs y) 0)))
                       (raise-clj :arithmetic "Integral quotient exceeds decimal precision"))
                     (return))
                   (multiple-value-bind (digit rest) (truncate (* 10 r) y)
                     (setf q (+ (* q 10) digit) r rest) (incf s)))
                 (loop while (and (> s scale) (zerop (rem q 10))) do (setf q (/ q 10)) (decf s))
                 (rounded-decimal q s :unnecessary)))))))

(defun quotient-or-remainder (left right remainder-p)
  (checked-number left)
  (when (eql (number-order right 0) 0) (raise-clj :arithmetic "Divide by zero"))
  (cond ((or (floatp left) (floatp right))
         (let* ((x (number-double-value left)) (y (number-double-value right))
                (q (double-operation :divide x y)))
           (when (float-special q) (raise-clj :arithmetic "Nonfinite floating-point quotient"))
           ;; Truncate the rounded binary64 quotient. Multiplication and
           ;; subtraction each round again, as in Numbers.remainder.
           (let ((integral (exact-double (truncate q))))
             (if remainder-p (double-operation :subtract x (double-operation :multiply integral y))
                 integral))))
        ((or (clj-decimal-p left) (clj-decimal-p right))
         (let* ((x (decimal-from-exact left)) (y (decimal-from-exact right))
                (q (decimal-integral-quotient x y)))
           (if remainder-p
               (let ((*exact-decimal-operation* t))
                 (decimal-operation :subtract x (decimal-operation :multiply q y)))
               q)))
        (t (let* ((x (integer-magnitude left)) (y (integer-magnitude right))
                  (result (if remainder-p (rem x y) (truncate x y))))
             (cond ((not (integerp result)) result)
                   ((and (integerp left) (integerp right)) (integer-literal result))
                   (t (make-bigint result)))))))

(defun clj-quotient (x y)
  (if (and (integerp x) (integerp y) (not (zerop y))) (integer-literal (truncate x y))
      (quotient-or-remainder x y nil)))

(defun clj-remainder (x y)
  (if (and (integerp x) (integerp y) (not (zerop y))) (integer-literal (rem x y))
      (quotient-or-remainder x y t)))

(defun clj-modulo (x y)
  (if (and (integerp x) (integerp y) (not (zerop y))) (integer-literal (mod x y))
      (let ((r (quotient-or-remainder x y t)))
        (if (or (eql (number-order r 0) 0) (eq (eql (number-order x 0) 1) (eql (number-order y 0) 1)))
            r (clj-add r y)))))

(defcore-fixed-arithmetic "quot" core-quotient clj-quotient 2)
(defcore-fixed-arithmetic "rem" core-remainder clj-remainder 2)
(defcore-fixed-arithmetic "mod" core-modulo clj-modulo 2)

(defun ratio-component (x accessor)
  (unless (typep x 'ratio) (raise-clj :type "Expected a ratio"))
  (make-bigint (funcall accessor x)))
(defcore "numerator" (1 1) (x) (ratio-component x #'numerator))
(defcore "denominator" (1 1) (x) (ratio-component x #'denominator))
(defcore "rationalize" (1 1) (x)
  (cond ((or (floatp x) (clj-decimal-p x))
         (let ((r (decimal-rational (coerce-decimal x))))
           (if (integerp r) (make-bigint r) r)))
        (x (checked-number x))))
(defcore "num" (1 1) (x) (and x (checked-number x)))
(defun clj-abs (x)
  (cond ((integerp x) (integer-literal (abs x)))
        ((floatp x) (ieee-float (logand #x7fffffffffffffff (ieee-bits (number-double-value x)))))
        ((clj-bigint-p x) (make-bigint (abs (integer-magnitude x))))
        ((clj-decimal-p x) (rounded-decimal (abs (clj-decimal-unscaled x)) (clj-decimal-scale x)))
        (t (abs (checked-number x)))))
(defcore-fixed-arithmetic "abs" core-abs clj-abs 1)

(defun numeric-extremum (order x xs)
  (dolist (y xs x)
    (cond ((eq (float-special x) :nan))
          ((eq (float-special y) :nan) (setf x y))
          ((not (eql order (number-order x y))) (setf x y)))))
(defcore "min" (1 nil) (x &rest xs) (numeric-extremum -1 x xs))
(defcore "max" (1 nil) (x &rest xs) (numeric-extremum 1 x xs))

(defun keyed-extremum (order key winner xs)
  (when xs
    (let ((best (invoke-value-1 key winner)) (second (invoke-value-1 key (first xs))))
      ;; The two-argument comparison chooses its right operand on unordered
      ;; keys. Later comparisons replace the winner only on an ordered match.
      (unless (eql order (number-order best second)) (setf winner (first xs) best second))
      (dolist (x (rest xs))
        (let* ((candidate (invoke-value-1 key x)) (comparison (number-order candidate best)))
          (when (or (eql order comparison) (eql 0 comparison))
            (setf winner x best candidate))))))
  winner)
(defcore "min-key" (2 nil) (k x &rest xs) (keyed-extremum -1 k x xs))
(defcore "max-key" (2 nil) (k x &rest xs) (keyed-extremum 1 k x xs))

(defcore "rand" (0 1) (&optional (limit nil supplied))
  (let ((sample (random 1d0)))
    (if supplied (clj-multiply limit sample) sample)))
(defcore "rand-int" (1 1) (limit)
  (checked-int-argument (invoke-value-1 (core-var "rand") limit)))

(defun parse-string-input (x)
  (unless (stringp x) (raise-clj :argument "Expected a string"))
  x)

(defcore "parse-boolean" (1 1) (x)
  (let ((text (parse-string-input x)))
    (cond ((equal text "true") t) ((equal text "false") :false))))

(defcore "parse-long" (1 1) (x)
  (let ((text (parse-string-input x)))
    (when (plusp (length text))
      (let* ((negative (char= (char text 0) #\-)) (start (if (find (char text 0) "+-") 1 0))
             (limit (if negative #x8000000000000000 #x7fffffffffffffff)))
        (when (< start (length text))
          (loop with n = 0 for i from start below (length text)
                for digit = (digit-char-p (char text i))
                unless digit return nil
                do (setf n (+ (* n 10) digit))
                when (> n limit) return nil
                finally (return (if negative (- n) n))))))))

(defun parse-double-text (text)
  ;; Double.valueOf trims ASCII controls, accepts decimal or hexadecimal
  ;; floats, and permits D/F suffixes on finite-number syntax.
  (let* ((end (length text)) (pos 0) (negative nil) (coefficient 0) (digits 0)
         (fractional 0) (exponent 0) (radix 10))
    (loop while (and (< pos end) (<= (char-code (char text pos)) 32)) do (incf pos))
    (loop while (and (< pos end) (<= (char-code (char text (1- end))) 32)) do (decf end))
    (when (and (< pos end) (find (char text pos) "+-"))
      (setf negative (char= (char text pos) #\-)) (incf pos))
    (when (string= "NaN" text :start2 pos :end2 end)
      (return-from parse-double-text (special-float :nan)))
    (when (string= "Infinity" text :start2 pos :end2 end)
      (return-from parse-double-text (special-float (if negative :negative-infinity :positive-infinity))))
    (when (and (< pos end) (find (char text (1- end)) "fFdD")) (decf end))
    (when (and (< (1+ pos) end) (char= (char text pos) #\0) (find (char text (1+ pos)) "xX"))
      (setf radix 16) (incf pos 2))
    (labels ((read-digits ()
               (loop while (< pos end) for c = (char text pos)
                     for d = (and (< (char-code c) 128) (digit-char-p c radix))
                     while d do (setf coefficient (+ (* coefficient radix) d)) (incf digits) (incf pos))))
      (read-digits)
      (when (and (< pos end) (char= (char text pos) #\.))
        (incf pos) (let ((before digits)) (read-digits) (setf fractional (- digits before)))))
    (when (zerop digits) (return-from parse-double-text nil))
    (cond ((and (< pos end) (find (char text pos) (if (= radix 16) "pP" "eE")))
           (incf pos)
           (let ((minus (and (< pos end) (char= (char text pos) #\-)))
                 ;; Beyond this exponent the mantissa cannot bring the result
                 ;; back into binary64 range, regardless of its decimal point.
                 (bound (+ 1100 (* 4 digits))))
             (when (and (< pos end) (find (char text pos) "+-")) (incf pos))
             (when (= pos end) (return-from parse-double-text nil))
             (loop while (< pos end) for c = (char-code (char text pos))
                   unless (<= 48 c 57) do (return-from parse-double-text nil)
                   do (setf exponent (min bound (+ (* 10 exponent) (- c 48)))) (incf pos))
             (when minus (setf exponent (- exponent)))))
          ((or (/= pos end) (= radix 16)) (return-from parse-double-text nil)))
    (let ((positive
            (cond ((zerop coefficient) 0d0)
                  ((= radix 10) (number-double-value (make-decimal coefficient (- fractional exponent))))
                  (t (let* ((shift (- exponent (* 4 fractional)))
                            (bits (+ shift (integer-length coefficient))))
                       (cond ((> bits 1024) (special-float :positive-infinity))
                             ((< bits -1074) 0d0)
                             (t (exact-double (* coefficient (expt 2 shift))))))))))
      (if negative (ieee-float (logior #x8000000000000000 (ieee-bits positive))) positive))))

(defcore "parse-double" (1 1) (x)
  (parse-double-text (parse-string-input x)))
(defcore-forward "ex-info" (2 3) make-ex-info)
(defcore "signal" (1 1) (condition) (signal-condition-value condition nil))
(defcore "error" (1 1) (condition) (signal-condition-value condition t))
(defcore "ex-data" (1 1) (v) (when (typep v 'clj-error) (clj-error-data v)))
(defcore "ex-message" (1 1) (v) (when (typep v 'clj-error) (clj-error-message v)))
(defcore "ex-cause" (1 1) (v) (when (typep v 'clj-error) (clj-error-cause v)))
(defcore "identity" (1 1) (v) v)
(defcore "str" (0 nil) (&rest xs) (string-values xs))
