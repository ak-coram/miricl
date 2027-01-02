;;;; Submissions used by source-locations.mjs. Each section starts at 1:1.
;;; native
(and (fboundp 'miricl-compiler:compile-native)
     (miricl-compiler::compiler-primitive 21 nil)
     t)

;;; portable
(defparameter *prior-evaluations* miricl-compiler:*compile-evaluations*)
(setq miricl-compiler:*compile-evaluations* :interpreted)

;;; restore-mode
(setq miricl-compiler:*compile-evaluations* *prior-evaluations*)

;;; invoice
(defmacro double-count (x) (list '+ x x))
(defun invoice (qty)
  (declare (optimize (debug 2)))
  (1+ (double-count qty)))

;;; list-invoice
(disassemble #'invoice)

;;; invoice-error
(invoice "five")

;;; invoice-ok
(invoice 4)

;;; retain
(defparameter *old-invoice* #'invoice)
(defun total (n qty)
  (declare (optimize (debug 2)))
  (if (zerop n)
      (1+ (invoice qty))
      (1+ (total (1- n) qty))))

;;; recursive
(total 72 "five")

;;; replace
(defun invoice (qty)
  (declare (optimize (debug 2)))
  #|🧾 é|# (+ 5 qty))

;;; old-error
(funcall *old-invoice* "five")

;;; unrelated
(car 7)

;;; current
(locally (declare (optimize (debug 0)))
  (car #|available-now|# 7))

;;; mixed
(defun marked-price (qty hide)
  (declare (optimize (debug 3)))
  (if hide
      (locally (declare (optimize (debug 0)))
        (+ #|private-Q8b2|# qty 1))
      (locally (declare (optimize (debug 3)))
        (+ #|visible-T2v3|# qty 2))))

;;; list-mixed
(disassemble #'marked-price)

;;; provenance
(defmacro return-child (form) form)
(defmacro wrap-child (form) (list 'progn form))
(defmacro generate-charge (qty) (list 'double-count qty))
(defun charge-branch (branch qty)
  (declare (optimize (debug 2)))
  (case branch
    (:forward (return-child (double-count qty)))
    (:wrapper (wrap-child (double-count qty)))
    (:generated (generate-charge qty))
    (:sibling (double-count qty))
    (:place (symbol-macrolet ((broken (car 42))) (setq broken 1)))))

;;; forward
(charge-branch :forward "five")
;;; wrapper
(charge-branch :wrapper "five")
;;; generated
(charge-branch :generated "five")
;;; sibling
(charge-branch :sibling "five")
;;; place
(charge-branch :place "five")

;;; closure
(defun charge-maker (fee)
  (declare (optimize (debug 2)))
  (labels ((subtotal (x)
             (+ fee (double-count x))))
    #'subtotal))
(defparameter *captured-charge* (charge-maker 4))

;;; closure-error
(funcall *captured-charge* "five")
;;; closure-listing
(disassemble *captured-charge*)
;;; closure-ok
(funcall *captured-charge* 5)

;;; visible
(marked-price "five" nil)

;;; private
(marked-price "five" t)

;;; unretained
(defun no-price (qty)
  (declare (optimize (debug 0)))
  (+ #|zero-N26z|# qty 1))

;;; default
(defun ordinary-price (qty)
  (1- (+ #|ordinary-U88c|# qty 2)))
(defun caught-price (qty)
  (catch 'discount
    (1+ qty)))
(ordinary-price (no-price 4))

;;; caught-error
(caught-price "bad")

;;; inline
(defun inline-tax (qty)
  (flet ((cost (n) (+ n 5)))
    (declare (inline cost))
    (1+ (cost qty))))

;;; inline-error
(inline-tax "bad")

;;; lexical
(defun discount ()
  (declare (optimize (debug 0)))
  ;; The discarded closure can share code with the surviving one.
  ;; Only the surviving closure owns a source map.
  (if nil
      (lambda (unused) (declare (optimize (debug 1))) (1+ (+ unused 5)))
      (lambda (price) (declare (optimize (debug 1))) (1+ (+ price 5)))))
(defparameter *discount* (discount))

;;; lexical-error
(funcall *discount* "bad")

;;; predicates
(defun empty-charge (items)
  (if (endp items) 0 1))
(defun small-charge (price)
  (if (< price 8) 1 2))
(defun nonempty-charge (lines)
  (if (not (endp lines)) 1 0))
(defun sum-charges (items)
  (if (endp items) 0
      (+ (first items) (sum-charges (rest items)))))
(defun charge-option (orders &optional (fee 5))
  (if (endp orders) fee 0))
(defun charge-reader (fee)
  (lambda (rows &optional (amount fee))
    (if (endp rows) amount 0)))
(defparameter *read-charge* (charge-reader 7))
(defun hidden-charge (entries)
  (if (locally (declare (optimize (debug 0))) (endp entries)) 0 1))
(defun shown-charge (queue)
  (declare (optimize (debug 0)))
  (if (locally (declare (optimize (debug 1))) (endp queue)) 0 1))
(defun shown-items (items)
  (declare (optimize (debug 0)))
  (mapc (lambda (price)
          (declare (optimize (debug 1)))
          (1+ price)) items))
(defun hidden-items (items)
  (mapc (lambda (cost)
          (declare (optimize (debug 0)))
          (1+ cost)) items))

;;; empty
(empty-charge 7)
;;; small
(small-charge "bad")
;;; negated
(nonempty-charge 7)
;;; dotted-charges
(sum-charges '(1 2 . invalid))
;;; optional
(charge-option 7)
;;; captured
(funcall *read-charge* 7)
;;; hidden-charge
(hidden-charge 7)
;;; shown-charge
(shown-charge 7)
;;; shown-items
(shown-items '(1 "bad"))
;;; hidden-items
(hidden-items '(1 "bad"))
;;; correct-charges
(list (empty-charge nil) (small-charge 9) (nonempty-charge '(a))
      (charge-option nil) (charge-option nil 6)
      (funcall *read-charge* nil) (funcall *read-charge* nil 8)
      (hidden-charge nil) (shown-charge nil))

;;; refresh
(1+ 7)

;;; mixed-session
;; A transient expression and a retained Clojure site share one map.
;; Only the transient overlay can carry the current request's identity.
(defvar *session-locations*)
(let* ((key (vector))
       (current (vector 0 "tmp.lisp" 1 1 4 1 2 "abc" 1 nil nil nil))
       (retained (vector 5 "tmp.clj" 2 0 1 1 1 nil nil "var" nil nil key))
       (sites (vector current retained)))
  (setq *session-locations*
        (miricl-compiler::copy-location-map
          (miricl-compiler::pack-location-map 0 sites 2 nil nil) 0 t))
  (and (equalp current (miricl-compiler::location-entry *session-locations* 1 t))
       (eq key (svref (miricl-compiler::location-entry *session-locations* 2 t) 12))))

;;; expired-session
(and (null (miricl-compiler::location-entry *session-locations* 1 t))
     (equalp (miricl-compiler::location-entry *session-locations* 2 t)
             (vector 5 "tmp.clj" 2 0 1 1 1 nil nil "var" nil nil)))

;;; coordinates
(defun label-price (qty)
  (declare (optimize (debug 2)))
  (+ #|label-A44v|# qty 1))

;;; failed-price
(ordinary-price #|failed-B77w|# "bad")

;;; initializer
(defparameter *initialized* 0)
(defun located-initializer ()
  (declare (optimize (debug 3)))
  (incf *initialized*)
  (if (minusp *initialized*) (- *initialized*) *initialized*))

;;; packed-locations
(let ((sites (make-array 65)) (limit 1073741823))
  (flet ((point (start width line column)
           (vector 1 "packed.lisp" 7 start (+ start width) line column nil nil nil nil nil))
         (reject (bytes count)
           (handler-case
               (progn
                 (miricl-compiler::copy-location-map
                   (vector 0 (map 'string #'code-char bytes) (vector (vector 1 "packed.lisp" 7)) count) 0)
                 nil)
             (program-error (c) (plusp (length (princ-to-string c)))))))
    ;; Cross two run boundaries, including exact positions, skipped lines,
    ;; backwards jumps and estimates outside the range of source offsets.
    (dotimes (i (length sites))
      (setf (svref sites i)
            (case (mod i 9)
              (0 (point 0 limit 1 1))
              (1 (point 37 0 2 2))
              (2 (point 117 3 4 2))
              (3 (point 123 0 4 8))
              (4 nil)
              (5 (vector 5 nil nil nil nil nil nil nil nil "var" nil nil))
              (6 (point limit 0 limit limit))
              (7 (point 0 0 1 2))
              ;; The estimate is negative. An explicit zero residual
              ;; keeps the previous start when the column moves back.
              (8 (point 0 0 1 1)))))
    (let* ((table (miricl-compiler::pack-location-map 0 sites (length sites) nil nil))
           (bad (copy-seq (svref table 1))))
      (setf (char bad 0) (code-char (logxor 1 (char-code (char bad 0)))))
      (and ;; No implicit line is available after a leading hole.
           (reject '(0 6 0 0 1) 2)
           (reject '(0 7 0 0 1) 2)
           ;; A new run cannot inherit the first run's source position.
           (reject (append '(39 0 0 4 81 2 0 1) (make-list 32 :initial-element 0) '(5 0 1)) 34)
           ;; A zero width cannot use an overlong encoding.
           (reject '(4 81 2 128 0 1) 1)
           ;; A backwards same-line column change cannot produce a negative start.
           (reject '(4 83 2 0 2 5 0 1) 2)
           (handler-case
               (progn (miricl-compiler::copy-location-map
                        (vector 0 bad (svref table 2) (svref table 3)) 0)
                      nil)
             (program-error () t))
           (let ((copy (miricl-compiler::copy-location-map table 0)))
             (and (equalp (miricl-compiler::unpack-location-map copy) sites)
                  (loop for i below (length sites) always
                    (equalp (miricl-compiler::location-entry copy (1+ i)) (svref sites i)))))))))

;;; detached-locations
;; A callback can emit mutable code or request a listing during file load.
(let* ((wire (miricl-compiler::compiler-primitive 43 #'located-initializer))
       (unit (miricl-compiler::hir-code-to-unit wire))
       (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
       (loaded (miricl-compiler:load-hir-code wire)))
  (flet ((table (wire) (svref (svref (svref (svref wire 1) 0) 6) 3))
         (alter (table)
           (let ((pool (svref table 2)))
             (assert (plusp (length pool)))
             (loop for entry across pool do (setf (svref entry 0) -1)))))
    (alter (table (miricl-compiler:emit-hir-code unit)))
    (let* ((root (first (miricl-compiler:hir-unit-functions unit)))
           (debug (nth-value 2 (miricl-compiler:emit-native-module unit :entries (list root)))))
      (alter (svref (svref debug 3) (svref (svref debug 2) 0))))
    (equalp (table wire) (table (miricl-compiler::compiler-primitive 43 loaded)))))

;;; detached-listing
(let ((miricl-compiler::*location-dictionary* (make-hash-table :test 'equal)))
  (flet ((descriptions () (svref (cddr (miricl-compiler::compiler-primitive 32 #'invoice)) 2)))
    (let ((pool (descriptions)))
      (assert (plusp (length pool)))
      (loop for entry across pool do (setf (svref entry 0) -1))
      (loop for entry across (descriptions) always (plusp (svref entry 0))))))

;;; hir-validation
(let* ((wire (miricl-compiler::compiler-primitive 43 #'located-initializer))
       (info (svref (svref (svref wire 1) 0) 6))
       (table (svref info 3))
       (data (svref table 1))
       (records (svref table 2))
       (first (svref records 0))
       (loaded (miricl-compiler:load-hir-code wire)))
  (flet ((reject (container i bad)
           (let ((old (svref container i)))
             (unwind-protect
                 (progn
                   (setf (svref container i) bad)
                   (handler-case (progn (miricl-compiler:load-hir-code wire) nil)
                     (program-error (c) (plusp (length (princ-to-string c))))))
               (setf (svref container i) old)))))
    (and (reject table 0 42)
         (reject table 1 (subseq data 1))
         ;; A hole cannot carry a position mode. Same-line positions
         ;; require a preceding source in the current run.
         (reject table 1 (concatenate 'string (string (code-char 1)) (subseq data 1)))
         (reject table 1 (concatenate 'string (string (code-char 5)) (subseq data 1)))
         (reject table 1 (concatenate 'string (map 'string #'code-char '(255 255 255 255 8)) data))
         (reject table 1 (concatenate 'string data (string (code-char 0))))
         (reject table 2 (vector))
         (reject table 3 65536)
         (reject first 0 -1)
         (reject first 1 (make-string 1025 :initial-element #\x))
         (reject first 2 table)
         (reject records 0 (vector 5 "source" nil nil nil "name" nil nil (vector)))
         (reject records 0 (vector 9 "source" nil "text" 0 nil nil nil nil))
         (reject records 0 records)
         ;; A current request cannot replace retained operation data.
         (let ((other (copy-seq table)))
           (miricl-compiler::compiler-primitive
             57 other (make-array (svref table 3) :initial-element #()))
           (reject info 3 other))
         (zerop *initialized*)
         ;; The exported program and both installations own distinct data.
         (progn (setf (svref first 0) -1) t)
         (= (funcall loaded) 1) (= (located-initializer) 2))))

;;; native-validation
(let* ((wire (miricl-compiler::compiler-primitive 43 #'located-initializer))
       (unit (miricl-compiler::hir-code-to-unit wire))
       (root (first (miricl-compiler:hir-unit-functions unit)))
       (execute (symbol-function
                  (miricl-compiler::compiler-primitive 10 1 "%EXECUTE-FASL-INITIALIZER"))))
  (multiple-value-bind (bytes literals debug)
      (miricl-compiler:emit-native-module unit :entries (list root))
    (let* ((code (map 'string #'code-char bytes))
           (id (svref (svref debug 2) 0))
           (table (svref (svref debug 3) id))
           (first (svref (svref table 2) 0))
           (site (vector 1 "short.lisp" 1 0 1 1 1 nil nil nil nil nil))
           (short (miricl-compiler::pack-location-map (svref table 0) (vector site) 1 nil nil))
           (initializer (vector :native (cons code 0) (first literals) debug id)))
      (setf (svref debug 0) code)
      (flet ((reject (container i bad)
               (let ((old (svref container i)))
                 (unwind-protect
                     (progn
                       (setf (svref container i) bad)
                       (handler-case (progn (funcall execute initializer) nil)
                         (program-error (c) (plusp (length (princ-to-string c))))))
                   (setf (svref container i) old)))))
        (and (reject initializer 4 (1+ id))
             (reject debug 0 (copy-seq code))
             (reject debug 3 (vector))
             ;; This map is valid in isolation. The executable references
             ;; later sites, including a branch after the increment.
             (> (svref table 3) 1)
             (reject (svref debug 3) id short)
             (reject (svref debug 3) id nil)
             (reject debug 3 nil)
             (reject initializer 3 nil)
             (reject (svref debug 1) id (length code))
             (reject table 0 (1+ (svref table 0)))
             (reject table 1 (subseq (svref table 1) 1))
             (reject first 0 -1)
             (= *initialized* 2) (= (funcall execute initializer) 3)
             ;; A second submission of the same, now mutated, descriptor
             ;; must be checked afresh without running its initializer.
             (reject first 0 -1)
             (= *initialized* 3) (= (funcall execute initializer) 4))))))

;;; native-owner
(defparameter *factory-calls* 0)
(defun fresh-factory ()
  (declare (optimize (debug 2)))
  (incf *factory-calls*)
  (lambda (n)
    (declare (optimize (debug 1)))
    (if (minusp n) (1- n) (1+ n))))

;;; native-owner-validation
;; A child is still unopened when its parent is installed. Its optimized
;; worker must have a complete map owned by the child's actual entry.
(let* ((wire (miricl-compiler::compiler-primitive 43 #'fresh-factory))
       (unit (miricl-compiler::hir-code-to-unit wire))
       (root (first (miricl-compiler:hir-unit-functions unit)))
       (execute (symbol-function
                  (miricl-compiler::compiler-primitive 10 1 "%EXECUTE-FASL-INITIALIZER"))))
  (multiple-value-bind (bytes literals debug)
      (miricl-compiler:emit-native-module unit :entries (list root))
    (let* ((code (map 'string #'code-char bytes))
           (id (svref (svref debug 2) 0))
           (maps (svref debug 3))
           (owner (svref (svref maps id) 0))
           (child (position-if (lambda (map) (and map (/= owner (svref map 0)))) maps))
           (table (svref maps child))
           (forged (copy-seq table))
           (parent-descriptions (svref (svref maps id) 2))
           (child-descriptions (svref table 2))
           (initializer (vector :native (cons code 0) (first literals) debug id)))
      (setf (svref debug 0) code (svref forged 0) owner)
      (flet ((reject (map)
               (unwind-protect
                   (progn
                     (setf (svref maps child) map)
                     (handler-case (progn (funcall execute initializer) nil)
                       (program-error (c) (plusp (length (princ-to-string c))))))
                 (setf (svref maps child) table))))
        (and (null (svref (svref debug 1) child))
             (reject forged)
             ;; Only the listed parent may use this DEBUG 2 location.
             ;; A shared description must pass each owner's policy.
             (let ((a (svref parent-descriptions 0)) (b (svref child-descriptions 0))
                   (shared (vector 2 "source.lisp" 7)))
               (unwind-protect
                    (progn (setf (svref parent-descriptions 0) shared
                                 (svref child-descriptions 0) shared)
                           (reject table))
                 (setf (svref parent-descriptions 0) a (svref child-descriptions 0) b)))
             (reject nil)
             (zerop *factory-calls*)
             (= 6 (funcall (funcall execute initializer) 5))
             (= 1 *factory-calls*))))))

;;; loop-closures
;; Loop value-count bookkeeping can run between closure construction,
;; worker attachment and location registration. A child still needs its
;; own map. Compile the saved form outside its original input context.
(defparameter *loop-source*
  '(lambda ()
     (loop for x in '(1 nil 3)
           collect (ignore-errors (if x (1+ x) (error "Missing value"))))))
(multiple-value-bind (bytes literals debug)
    (miricl-compiler:emit-native-module (miricl-compiler:compile-to-hir *loop-source*))
  (declare (ignore bytes literals))
  (let* ((maps (svref debug 3))
         (child (position-if #'identity maps :start 1))
         (table (svref maps child)))
    (unwind-protect
         (progn
           (setf (svref maps child) nil)
           (assert (handler-case (progn (miricl-compiler::copy-native-debug-info debug) nil)
                     (program-error (c) (plusp (length (princ-to-string c)))))))
      (setf (svref maps child) table))
    (miricl-compiler::copy-native-debug-info debug)
    (funcall (miricl-compiler:compile-native *loop-source*))))

;;; capture-factory
(progn (js:callback #'fresh-factory) (values))

;;; factory-ok
(funcall (fresh-factory) 5)

;;; app
(defvar *entry-result* nil)
(defun price-entry ()
  (declare (optimize (debug 2)))
  (setq *entry-result* (invoice 4)))
(miricl-core:save-image "/price.wasm" :toplevel #'price-entry)

;;; result
*entry-result*

;;; histories
0 0 0 0

;;; swap-entries
(defun swap-entries (v limit)
  (declare (type (simple-array (unsigned-byte 8) (*)) v))
  ;; Both exits return NIL, but carry distinct source locations.
  (let ((i 1))
    (block done
      (tagbody
       more
         (unless (< i limit) (return-from done nil))
         (let ((a (aref v (1- i))) (b (aref v i)))
           (setf (aref v (1- i)) b (aref v i) a))
         (let ((next (+ i 2)))
           (unless (< next limit) (return-from done nil))
           (setq i next))
         (go more)))))
(defun swapped-prefix (limit)
  (declare (notinline swap-entries))
  (let ((v (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4 5 6))))
    (list (handler-case (swap-entries v limit)
            (error () :rejected))
          (coerce v 'list))))

;;; capture-swap
(progn (js:callback #'swap-entries) (values))
;;; swap-integer
(swapped-prefix 6)
;;; swap-float
(swapped-prefix 6.0d0)
;;; swap-empty
(swapped-prefix 0)
;;; swap-empty-float
(swapped-prefix 0.0d0)
;;; swap-bad-limit
(locally (declare (notinline swap-entries))
  (swap-entries (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0) :bad))

;;; marked-method
(defgeneric choose-price (a b))
(defmethod choose-price ((a null) b)
  (declare (optimize (debug 2)))
  (if (eq a b) a b))

;;; capture-price-method
(progn
  (js:callback (miricl-mop:method-function
                (first (compute-applicable-methods #'choose-price '(nil t)))))
  (values))

;;; choose-price
(handler-case (choose-price nil t)
  (error () :rejected))

;;; receipts
(defclass receipt () ((amount :accessor receipt-amount)))
(defparameter *paid* (make-instance 'receipt))
(defparameter *pending* (make-instance 'receipt))
(defvar *receipt-events* nil)

;;; receipt-aliases
(setf (fdefinition 'posted-amount) #'receipt-amount
      (fdefinition '(setf posted-amount)) #'(setf receipt-amount))

;;; post-amount
;; Compile once with both aliases bound to the generic functions.
(defun post-amount (target source value)
  (declare (notinline posted-amount (setf posted-amount)))
  (let ((stored (setf (posted-amount target) value))
        (seen (posted-amount source)))
    (values stored nil seen 42)))

;;; checked-post
(defun checked-post (value)
  (declare (notinline post-amount))
  (setf (slot-value *paid* 'amount) :old *receipt-events* nil)
  (list (handler-case (multiple-value-list (post-amount *paid* *paid* value))
          (program-error () :rejected))
        (slot-value *paid* 'amount)))

;;; capture-post
(progn (js:callback #'post-amount) (values))
;;; post
(checked-post 17)
;;; post-nil
(checked-post nil)
;;; missing-receipt
(locally (declare (notinline post-amount))
  (setq *receipt-events* nil)
  (post-amount *paid* *pending* 23))
;;; receipt-effects
(list (slot-value *paid* 'amount) (reverse *receipt-events*))

;;; ordinary-receipts
(setf (fdefinition '(setf posted-amount))
      (lambda (value target)
        (push :write *receipt-events*)
        (setf (slot-value target 'amount) value))
      (fdefinition 'posted-amount)
      (lambda (source)
        (push :read *receipt-events*)
        (values (slot-value source 'amount) :ignored)))

;;; extend-receipts
(defmethod (setf receipt-amount) :before (value (target receipt))
  (declare (ignore value target))
  (push :before *receipt-events*))
(defmethod receipt-amount :around ((source receipt))
  (push :around *receipt-events*)
  (values (list (call-next-method)) :ignored))

;;; item-prices
(defgeneric adjusted-price (part row fee unit))
(defmethod adjusted-price ((part symbol) row fee unit)
  (declare (optimize (debug 2)))
  (values (if (eq part :net)
              (+ (car row) fee)
              (- (cdr row) fee))
          nil unit))
(defgeneric item-price (part row))
(defmethod item-price ((part symbol) row)
  (declare (optimize (debug 2)))
  (adjusted-price part row 1 :usd))

;;; item-prices-ok
(list (multiple-value-list (item-price :net '(11 . 22)))
      (multiple-value-list (item-price :gross '(11 . 22))))
;;; bad-net
(item-price :net '(:bad . 22))
;;; bad-gross
(item-price :gross '(11 . :bad))

;;; visit-charges
(defun visit-charges (limit x callback)
  (dotimes (i limit)
    (setq x (funcall callback x)))
  (values x :after))
(defun stop-at-four (x)
  (js:callback #'identity)
  (if (= x 3) (throw 'finished (values x nil :done :tail)) (values (1+ x) :noise)))
(defun checked-visits (limit)
  (declare (notinline visit-charges))
  (handler-case
      (multiple-value-list (catch 'finished (visit-charges limit 0 #'stop-at-four)))
    (program-error () :rejected)))

;;; capture-visits
(progn (js:callback #'visit-charges) (values))
;;; short-visits
(checked-visits 4)
;;; wide-visits
(checked-visits 2147483648)
;;; failed-visit
(locally
  (declare (notinline visit-charges))
  (visit-charges 4 0 (lambda (x) (if (= x 3) (car x) (1+ x)))))

;;; charge-choice
(defvar *missing-charge*)
(defun request-charge (pair)
  (js:callback #'identity)
  (values pair :ignored))
;; Use one macro origin for the comparisons, callback, unbound read
;; and CAR after the join. Keep the condition handler in the caller.
(defmacro charge-choice (key expected pair)
  (let ((item (gensym)))
    `(let ((,item (if (eql ,key ,expected)
                      ,pair
                      (if (eql ,key #\?) *missing-charge* (request-charge ,pair)))))
       (values (car ,item) nil (cdr ,item) :tail))))
;; Both paths can reach either consumer at this single source location.
(defmacro select-charge (key expected head-p pair fallback)
  (let ((item (gensym)))
    `(let ((,item (if (eql ,key ,expected) ,pair (request-charge ,fallback))))
       (if ,head-p (values (car ,item) :head) (values (cdr ,item) :tail)))))

;;; charge-parts
(defun charge-parts (key expected pair)
  (declare (optimize (debug 1)) (notinline request-charge))
  (charge-choice key expected pair))
(defun charge-side (key expected head-p pair fallback)
  (declare (optimize (debug 1)) (notinline request-charge))
  (select-charge key expected head-p pair fallback))

;;; resolve-charge
(defun resolve-charge (key pair fallback)
  (declare (optimize (debug 2)) (notinline charge-parts))
  (handler-bind
      ((unbound-variable
         (lambda (c)
           (when (eq (cell-error-name c) '*missing-charge*)
             (js:callback #'identity)
             (invoke-restart 'use-value fallback)))))
    (multiple-value-list (charge-parts key 1 pair))))
(defun checked-side (key head-p fallback)
  (declare (notinline charge-side))
  (handler-case (multiple-value-list (charge-side key 1 head-p '(11 . 22) fallback))
    (program-error () :rejected)))

;;; capture-parts
(progn (js:callback #'charge-parts) (values))
;;; local-choice
(resolve-charge 1 '(11 . 22) nil)
;;; bad-local-choice
(resolve-charge 1 7 nil)
;;; callback-choice
(handler-case (resolve-charge 1d0 '(11 . 22) nil) (program-error () :rejected))
;;; bad-callback-choice
(handler-case (resolve-charge 1d0 7 nil) (program-error () :rejected))
;;; restart-choice
(handler-case (resolve-charge #\? nil '(11 . 22)) (program-error () :rejected))
;;; bad-restart-choice
(handler-case (resolve-charge #\? nil 7) (program-error () :rejected))

;;; capture-side
(progn (js:callback #'charge-side) (values))
;;; local-head
(checked-side 1 t nil)
;;; local-tail
(checked-side 1 nil nil)
;;; callback-head
(checked-side 2 t '(33 . 44))
;;; callback-tail
(checked-side 2 nil '(33 . 44))
;;; bad-callback-head
(checked-side 2 t 7)
;;; bad-callback-tail
(checked-side 2 nil 7)

;;; capture
(progn (js:callback #'invoice) (values))

;;; capture-stack
(defun invoice-site-map (expected-index)
  (let ((frame (assoc 'invoice (miricl-debugger::%active-stack))))
    (assert frame)
    (assert (eql (cadr frame) expected-index))
    (cddr frame)))
(progn (js:callback #'invoice-site-map) (values))

;;; file
(defmacro pair-cost (x) (list '+ x x))
(defun file-price (x)
  (declare (optimize (debug 2)))
  (1+ (pair-cost x)))

;;; compile
(let ((miricl-compiler:*compile-fasl-initializers* nil))
  (compile-file "/price.lisp" :output-file "/price-hir.wasm" :verbose nil :block-compile nil))

;;; compact
(let ((miricl-compiler:*compile-fasl-initializers* nil))
  (compile-file "/price.lisp" :output-file "/price-compact.wasm" :verbose nil :compact t))

;;; block
(let ((miricl-compiler:*compile-fasl-initializers* nil))
  (compile-file "/price.lisp" :output-file "/price-block.wasm" :verbose nil :block-compile t))

;;; bundle
(miricl-compiler:compile-native-bundle "/price-hir.wasm" "/price-native.wasm")

;;; load-file
(load "/input.wasm")

;;; list-file
(disassemble #'file-price)

;;; file-error
(file-price "five")

;;; file-ok
(file-price 4)

;;; discard
(delete-file "/price.lisp")
