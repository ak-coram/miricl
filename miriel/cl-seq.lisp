;;;; Native sequence traversals behind the GNU cl-seq definitions.
(in-package #:miriel)

;; cl--parsing-keywords uses MEMQ over the whole rest list.  In particular
;; the first occurrence wins, even when its value is nil.  Keys are Elisp
;; symbols and cannot be passed straight to a CL &KEY lambda list.
(defun el-cl-seq-option (key keys)
  (cadr (member key keys :test #'el-eq)))

(defun el-cl-seq-check-options (keys allowed)
  (unless (el-cl-seq-option (el-intern-literal ":allow-other-keys") keys)
    (loop for (key) on keys by #'cddr
          unless (member key allowed :test #'el-eq)
            do (el-signal "error" (list (el-format "Bad keyword argument %s" key))))))

(defun el-cl-seq-key (value)
  (let ((key (el-value (el-intern-literal "cl-key"))))
    (if key (funcall (el-unary-function key) value) value)))

(defun el-cl-seq-match (item element)
  ;; These five file-local specials are shared with cl-seq.el.  Read the
  ;; function before applying the key, and the inversion flag afterwards.
  ;; A callback may rebind a symbol or change the next comparison.
  (let* ((test (el-value (el-intern-literal "cl-test")))
         (predicate (unless test (el-value (el-intern-literal "cl-if"))))
         (value (el-cl-seq-key element)))
    (cond (test (el-eq (not (funcall (el-binary-function test) item value))
                       (el-value (el-intern-literal "cl-test-not"))))
          (predicate (el-eq (not (funcall (el-unary-function predicate) value))
                            (el-value (el-intern-literal "cl-if-not"))))
          (t (el-eql item value)))))

(defun el-cl-seq-default-test (item)
  ;; Only symbols can match a distinct positioned occurrence.
  (if (or (symbolp item) (el-symbol-with-pos-p item)) #'el-eql #'eql))

(defun el-cl-seq-edit-length (seq)
  (or (list-length seq) (el-signal "circular-list" (list seq))))

(defun el-cl-seq-edit-list (item seq &optional (new nil substitutep))
  ;; Both GNU operations take the length before searching. REMOVE may
  ;; return a shared tail after dropping leading matches. Once a later
  ;; match forces a copy, build only the result cells, without a bitmap.
  (el-cl-seq-edit-length seq)
  (let ((test (el-cl-seq-default-test item)))
    (unless substitutep
      (loop while (and seq (funcall test item (car seq))) do (setq seq (cdr seq))))
    (let ((hit (member item seq :test test)))
      (if hit
          (let ((prefix (ldiff seq hit))
                (suffix (loop for element in hit
                              for match = (funcall test item element)
                              when (or substitutep (not match)) collect (if match new element))))
            (if suffix (nconc prefix suffix) prefix))
          seq))))

(defun el-cl-seq-substitute-entry (operation original)
  (declare (ignore operation))
  (lambda (new old seq &rest keys)
    (cond ((or keys (not (listp seq))) (apply original new old seq keys))
          ((el-eq old new) seq)
          (t (el-cl-seq-edit-list old seq new)))))

(defun el-cl-ldiff (seq stop)
  ;; GNU drops a dotted terminator even when STOP is absent. Find the
  ;; actual endpoint before LDIFF, checking cycles only up to that cell.
  (when (consp seq)
    (let ((tail seq))
      (el-matching-tail seq (lambda (item)
                              (declare (ignore item))
                              (or (eq tail stop) (progn (setq tail (cdr tail)) nil)))
                        t)
      (ldiff seq tail))))

(defun el-cl-seq-filter-copy (item seq hit end count keys)
  ;; A callback can change the suffix, replace a function, or change
  ;; whether positioned keywords match. Let cl-delete parse the keys
  ;; again under fresh bindings, with the original bounds on the copy.
  (el-funcall (el-intern-literal "nconc")
              (el-funcall (el-intern-literal "cl-ldiff") seq hit)
              (when (cdr hit)
                (apply #'el-funcall (el-intern-literal "cl-delete") item
                       (el-funcall (el-intern-literal "copy-sequence") (cdr hit))
                       (el-intern-literal ":start") 0 (el-intern-literal ":end") end
                       (el-intern-literal ":count") count keys))))

(defun el-cl-seq-filter-list (item seq destructive keys)
  ;; Both GNU operations share the tail after leading matches. Read each
  ;; CDR after the callback, bounded by the length before the first call.
  (let ((remaining (el-cl-seq-edit-length seq)))
    (loop while (and seq (plusp remaining) (el-cl-seq-match item (car seq)))
          do (decf remaining) (setq seq (cdr seq)))
    (when (> remaining 1)
      (decf remaining)
      (if destructive
          ;; Each splice must already be visible to the next callback.
          (loop with p = seq repeat remaining while (cdr p)
                do (if (el-cl-seq-match item (cadr p))
                       (setf (cdr p) (cddr p))
                       (setq p (cdr p))))
          (let* ((count remaining)
                 (hit (el-matching-tail
                       (cdr seq) (lambda (x) (decf remaining) (el-cl-seq-match item x))
                       nil nil remaining)))
            (when hit
              (return-from el-cl-seq-filter-list
                (el-cl-seq-filter-copy item seq hit remaining count keys))))))
    seq))

(defmacro el-cl-do-pair ((x y source &key joint bounded) &body body)
  ;; BODY advances the live cursors. Within each doubling window, remember
  ;; a repeat of X by clearing its anchor. Y can then repeat independently,
  ;; avoiding a result as long as the least common multiple of both periods.
  ;; Predicates still need each distinct pair, and bounded writes can revisit
  ;; either cell any number of times.
  (let ((a (gensym)) (b (gensym)) (distance (gensym)) (power (gensym)))
    `(let ((,a ,x) (,b ,y) (,distance 0) (,power 1))
       (loop while (and ,x ,y)
             do (progn ,@body)
                (unless ,bounded
                  (when (or (null ,a) (eq ,x ,a))
                    (cond ((eq ,y ,b)
                           (when (and (el-repeated-tail-p ,x (1+ ,distance))
                                      (or (eq ,x ,y) (el-repeated-tail-p ,y (1+ ,distance))))
                             (el-signal "circular-list" (list ,source)))
                           (setq ,a ,x))
                          ((not ,joint) (setq ,a nil))))
                  (when (= (incf ,distance) ,power)
                    (setq ,a ,x ,b ,y ,distance 0 ,power (* 2 ,power))))))))

(defun el-cl-seq-write-entry (operation original)
  (let* ((replacep (eq operation :replace))
         (allowed (mapcar #'el-intern (if replacep '(":start1" ":end1" ":start2" ":end2")
                                          '(":start" ":end")))))
    (lambda (seq value &rest keys)
      (block write-list
        (when (or (not (listp seq)) (and replacep (not (listp value))))
          (return-from write-list (apply original seq value keys)))
        (let ((to seq) (from (if replacep value seq)) remaining)
          (when keys
            (el-cl-seq-check-options keys allowed)
            (let ((i (or (el-cl-seq-option (first allowed) keys) 0))
                  (end1 (el-cl-seq-option (second allowed) keys))
                  (j (or (and replacep (el-cl-seq-option (third allowed) keys)) 0))
                  (end2 (and replacep (el-cl-seq-option (fourth allowed) keys))))
              ;; Keep GNU's same-start and backwards overlap handling.
              (when (and replacep (eq seq value)
                         (or (not (integerp i)) (not (integerp j)) (<= j i)))
                (return-from write-list (apply original seq value keys)))
              (setq to (el-nthcdr i seq))
              (when end1 (setq remaining (- (el-number-or-marker end1) i)))
              (setq from (if replacep (el-nthcdr j value) to))
              (when end2
                (let ((n (- (el-number-or-marker end2) j)))
                  (setq remaining (if remaining (el-extremum remaining (list n) nil) n))))))
          (unless (or (and replacep (null keys) (eq seq value)) (el-nan-p remaining))
            (el-cl-do-pair (to from seq :bounded remaining)
              (when remaining
                ;; A malformed floating limit can stop decreasing. It then
                ;; behaves like a missing end, including the cycle check.
                (let ((next (1- remaining)))
                  (when (minusp next) (return))
                  (setq remaining (unless (= next remaining) next))))
              (setf (car to) (if replacep (car from) value))
              (setq to (cdr to) from (if replacep (cdr from) to)))))
        seq))))

(defun el-cl-seq-scan (countp item seq start end from-end test)
  ;; For plain searches convert the needle once, allowing miricl to scan
  ;; packed data directly. For callbacks convert each live element instead.
  (let (key)
    (cond ((eq test #'el-cl-seq-match)
           (setf key (cond ((stringp seq) #'char-code) ((bit-vector-p seq) #'plusp))))
          ((stringp seq)
           (setf test #'eql item (and (integerp item) (>= item 0) (not (el-nonscalar-p item))
                                      (code-char item))))
          ((bit-vector-p seq)
           (setf test #'eql item (cond ((el-eq item t) 1) ((el-eq item nil) 0)))))
    (if countp
        (count item seq :test test :key key :start start :end end)
        (position item seq :test test :key key :start start :end end :from-end from-end))))

(defun el-cl-position-entry (operation original)
  (declare (ignore operation))
  (lambda (item seq start &optional end from-end)
    ;; cl-position, cl-search, removal and substitution all bind the test
    ;; around cl--position. Keep those bindings and the public wrappers.
    (setq seq (el-string-data seq))
    (let ((test (if (or (el-cell (el-intern-literal "cl-test"))
                        (el-cell (el-intern-literal "cl-if"))
                        (el-cell (el-intern-literal "cl-key")))
                    #'el-cl-seq-match (el-cl-seq-default-test item))))
      (cond ((listp seq)
             ;; An early hit precedes any error on a dotted tail.  The GNU
             ;; list path searches forward even when retaining the last hit.
             (let ((tail (el-nthcdr start seq)) result)
               (when (and tail (or (null end) (< start (el-number-or-marker end))))
                 (el-matching-tail
                  tail (lambda (value)
                         (when (funcall test item value) (setf result start))
                         (incf start)
                         (or (and result (not from-end))
                             (and end (not (integerp end)) (>= start (el-number-or-marker end)))))
                  nil nil (and (integerp end) (- end start))))
               result))
            ((and (vectorp seq) (integerp start) (or (null end) (integerp end))
                  (<= 0 start (or end (length seq)) (length seq)))
             (el-cl-seq-scan nil item seq start end from-end test))
            ;; Char tables and unusual bounds need Elisp AREF, including
            ;; deferred bounds errors if a hit occurs before an invalid index.
            (t (funcall original item seq start end from-end))))))

(defun el-cl-seq-count (item seq keys test)
  (setq seq (el-string-data seq))
  (let* ((start (or (el-cl-seq-option (el-intern-literal ":start") keys) 0))
         (end (or (el-cl-seq-option (el-intern-literal ":end") keys) (el-public-length seq)))
         (hits 0))
    (cond ((and (vectorp seq) (integerp start) (integerp end) (<= 0 start end (length seq)))
           (el-cl-seq-scan t item seq start end nil test))
          ((and (listp seq) (not keys)) (count item seq :test test))
          (t
           ;; POP advances before a callback can sever the current cell.
           ;; An explicit end may stop early or require AREF on the tail.
           (flet ((visit (value)
                    (when (funcall test item value) (incf hits))
                    (setf start (1+ (el-number-or-marker start)))
                    (>= start (el-number-or-marker end))))
             (when (consp seq)
               (setf seq (el-nthcdr start seq))
               (when (< start (el-number-or-marker end))
                 (setf seq (nth-value 1 (el-matching-tail seq #'visit t t
                                          (and (integerp end) (- end start)))))))
             (loop while (< (el-number-or-marker start) (el-number-or-marker end))
                   do (visit (el-aref seq start))))
           hits))))

(defun el-cl-seq-run (operation item seq keys test)
  (case operation
    (:count (el-cl-seq-count item seq keys test))
    (:member (el-matching-tail seq (lambda (x) (funcall test item x))))
    (:remove (el-cl-seq-edit-list item seq))
    (:delete (el-cl-seq-edit-length seq) (delete item seq :test test))
    (otherwise
     ;; Elisp alists can contain arbitrary non-pairs. The two-argument
     ;; predicate receives ITEM first, unlike Elisp's ordinary assoc.
     (car (el-matching-tail
           seq (lambda (pair)
                 (and (consp pair)
                      (funcall test item (if (eq operation :assoc) (car pair) (cdr pair))))))))))

(defun el-cl-seq-entry (operation &optional original-edit)
  (let ((allowed (mapcar #'el-intern
                         (append '(":test" ":test-not" ":if" ":if-not" ":key")
                                 (when (eq operation :count) '(":start" ":end")))))
        (limits (when original-edit (mapcar #'el-intern '(":start" ":end" ":count" ":from-end"))))
        (names (mapcar #'el-intern '("cl-test" "cl-test-not" "cl-key" "cl-if" "cl-if-not"))))
    (lambda (item seq &rest keys)
      ;; Keep the native GNU entry for non-list edits and bounded or
      ;; backwards walks. Its MEMQ also sees keywords in value positions.
      (cond
        ((and original-edit
              (or (not (listp seq)) (loop for x in keys thereis (member x limits :test #'el-eq))))
         (apply original-edit item seq keys))
        ((not keys) (el-cl-seq-run operation item seq nil (el-cl-seq-default-test item)))
        (t
          (let* ((negative (el-cl-seq-option (el-intern-literal ":test-not") keys))
                 (test (or negative (el-cl-seq-option (el-intern-literal ":test") keys)))
                 (unless-pred (el-cl-seq-option (el-intern-literal ":if-not") keys))
                 (pred (or unless-pred (el-cl-seq-option (el-intern-literal ":if") keys)))
                 (key (el-cl-seq-option (el-intern-literal ":key") keys))
                 (symbols (mapcar #'el-variable-target names))
                 (values (list test (not (null negative)) key pred (not (null unless-pred)))))
            (progv symbols (mapcar #'el-binding-value symbols values)
              (el-cl-seq-check-options keys allowed)
              (if original-edit
                  (el-cl-seq-filter-list item seq (eq operation :delete) keys)
                  (el-cl-seq-run operation item seq keys
                                 (if (or key test pred) #'el-cl-seq-match (el-cl-seq-default-test item)))))))))))

(defun el-cl-reduce (function seq &rest keys)
  (when keys
    (el-cl-seq-check-options
     keys (mapcar #'el-intern '(":start" ":end" ":from-end" ":initial-value" ":key"))))
  (let* ((key (el-variable-target (el-intern-literal "cl-key")))
         (initial (member (el-intern-literal ":initial-value") keys :test #'el-eq))
         (reverse (el-cl-seq-option (el-intern-literal ":from-end") keys)))
    (progv (list key) (list (el-binding-value key (el-cl-seq-option (el-intern-literal ":key") keys)))
      ;; GNU reduces a copy.  Keep the live cl-subseq call, including the
      ;; editor's generic sequence protocol and negative bounds handling.
      (let ((part (el-funcall (el-intern-literal "cl-subseq")
                              (if (listp seq) seq (el-append (list seq nil)))
                              (or (el-cl-seq-option (el-intern-literal ":start") keys) 0)
                              (el-cl-seq-option (el-intern-literal ":end") keys))))
        (el-list-length part)
        (flet ((combine (&optional (a nil supplied) b)
                 (if supplied (funcall (el-binary-function function) a b)
                     (el-funcall function))))
          (if initial
              (reduce #'combine part :key #'el-cl-seq-key :from-end reverse :initial-value (cadr initial))
              (reduce #'combine part :key #'el-cl-seq-key :from-end reverse)))))))

(defun el-install-cl-seq-bodies (install)
  (funcall install "cl--position" nil #'el-cl-position-entry)
  (funcall install "cl-remove" :remove #'el-cl-seq-entry)
  (funcall install "cl-delete" :delete #'el-cl-seq-entry)
  (funcall install "cl-substitute" nil #'el-cl-seq-substitute-entry)
  (funcall install "cl-fill" :fill #'el-cl-seq-write-entry)
  (funcall install "cl-replace" :replace #'el-cl-seq-write-entry)
  (funcall install "cl-count" (el-cl-seq-entry :count))
  (funcall install "cl-member" (el-cl-seq-entry :member))
  (funcall install "cl-assoc" (el-cl-seq-entry :assoc))
  (funcall install "cl-rassoc" (el-cl-seq-entry :rassoc))
  (funcall install "cl-reduce" #'el-cl-reduce))
