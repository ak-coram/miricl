(in-package #:cl-user)

(let* ((entries
         (miricl-compiler:compile-native-module
          '((defun ref-binary-eql (left right)
              (declare (optimize (debug 0)))
              (eql right left))
            (defun ref-binary-less (left right)
              (< right left))
            (defun ref-binary-branch (left right touch)
              (declare (optimize (speed 3) (space 1)))
              (declare (notinline ref-binary-eql ref-binary-less))
              (if (ref-binary-eql (funcall touch left) (funcall touch right))
                  :same
                  (if (ref-binary-less left right) :right-first :left-first))))
          :entry-points '(ref-binary-branch ref-binary-eql ref-binary-less) :inline nil))
       (branch (cdr (assoc 'ref-binary-branch entries)))
       (less (cdr (assoc 'ref-binary-less entries)))
       (log nil))
  (flet ((touch (value) (push value log) (values value :secondary)))
    (assert (equal (multiple-value-list (funcall branch 2 1 #'touch)) '(:right-first)))
    (assert (equal log '(1 2)))
    (assert (eq (funcall branch 1 2 #'touch) :left-first))
    (assert (eq (funcall branch nil nil #'touch) :same))
    (assert (handler-case (progn (funcall branch :bad 1 #'touch) nil) (type-error () t)))
    (assert (equal (multiple-value-list (funcall less 2 1)) '(t)))
    (assert (eq (funcall branch 3 3 #'touch) :same))))

;; Parallel copies retain the old reference across the backedge. A field
;; of the same cell must still be read afresh after the callback.
(let ((walk (miricl-compiler:compile-native
             '(lambda (n left right cell visit)
                (let ((state left) (previous nil))
                  (dotimes (i n (values state previous))
                    (funcall visit state (eq state (car cell)))
                    (psetq state (if (eq state left) right left)
                           previous state))))))
      (left (list :item)) (right (list :item)))
  (let ((cell (list left)) (seen nil))
    (flet ((visit (state match)
             (push (list (if (eq state left) :left :right) (not (null match))) seen)
             (rplaca cell right)))
      (let ((empty (multiple-value-list (funcall walk 0 left right :untaken #'visit))))
        (assert (and (null seen) (= (length empty) 2) (eq (first empty) left) (null (second empty)))))
      (let ((result (multiple-value-list (funcall walk 3 left right cell #'visit))))
        (assert (and (= (length result) 2) (eq (first result) right) (eq (second result) left)))
        (assert (equal (reverse seen) '((:left t) (:right t) (:left nil))))))))

(defparameter *soundness-reference-entries*
  (miricl-compiler:compile-native-module
   '((defun ref-forward (before value after)
       (declare (optimize (debug 0)) (ignore before after))
       value)
     (defun ref-first (pair)
       (declare (optimize (debug 0)))
       (car pair))
     (defun ref-rest (pair)
       (declare (optimize (debug 0)))
       (cdr pair))
     (defun ref-match (pair expected touch)
       (declare (optimize (debug 0)) (notinline ref-forward ref-first ref-rest))
       (and (eq (ref-forward (funcall touch :before) expected (funcall touch :after))
                (ref-first pair))
            (eq (ref-rest pair) expected))))
   :entry-points '(ref-match ref-forward) :inline nil))

(let* ((match (cdr (assoc 'ref-match *soundness-reference-entries*)))
       (forward (cdr (assoc 'ref-forward *soundness-reference-entries*)))
       (item (list :item)) (pair (cons item item)) (effects nil))
  (flet ((touch (x) (push x effects) (values x :extra)))
    (assert (equal (multiple-value-list (funcall match pair item #'touch)) '(t)))
    (assert (equal effects '(:after :before)))
    (assert (equal (multiple-value-list (funcall match nil nil #'touch)) '(t)))
    (assert (null (funcall match pair (copy-list item) #'touch)))
    (assert (handler-case (progn (funcall match 17 item #'touch) nil) (type-error () t)))
    (assert (eq :stop (catch 'effect
                        (funcall match pair item (lambda (x) (throw 'effect :stop))))))
    (assert (equal (multiple-value-list (funcall forward 1 nil 2)) '(nil)))
    (assert (funcall match pair item #'touch))))

;; The host supplies malformed references inside otherwise ordinary sequences.
(defun ref-sequence-converters ()
  (list (miricl-compiler:compile-native '(lambda (xs) (coerce xs 'simple-vector)))
        (miricl-compiler:compile-native '(lambda (xs) (concatenate 'vector #(nil) xs '(t))))
        (miricl-compiler:compile-native '(lambda (v) (coerce v 'list)))))

(let ((make (miricl-compiler:compile-native
             '(lambda (x)
                (declare (optimize (debug 0)))
                (flet ((context (y) (list x y '(:literal))))
                  (declare (notinline context))
                  (lambda (y) (context y)))))))
  (let* ((a (funcall make :a)) (b (funcall make :b))
         (first (funcall a 10)) (second (funcall b 20)))
    (assert (equal first '(:a 10 (:literal))))
    (assert (equal second '(:b 20 (:literal))))
    (assert (eq (third first) (third (funcall a 30))))))
(values)

;; A wide environment spans the initial argument packet and two further
;; fills. Warm the nested closure before saving, then mutate its sibling's
;; shared cell across both old and newly obtained readers after restore.
(defparameter *ref-wide-captures*
  (let ((factory
          (miricl-compiler:compile-native
           '(lambda (a b c d e f g h i j k l counter)
              (declare (optimize (debug 0)))
              (list (lambda () (lambda () (list a b c d e f g h i j k l counter)))
                    (lambda () (incf counter)))))))
    (let* ((pair (funcall factory 1 2 3 4 nil 6 7 8 9 10 11 12 0))
           (reader (funcall (first pair))))
      (assert (equal (funcall reader) '(1 2 3 4 nil 6 7 8 9 10 11 12 0)))
      (cons reader pair))))

(defun check-ref-wide-captures ()
  (destructuring-bind (reader make-reader advance) *ref-wide-captures*
    (and (= (funcall advance) 1)
         (equal (funcall reader) '(1 2 3 4 nil 6 7 8 9 10 11 12 1))
         (equal (funcall (funcall make-reader)) (funcall reader)))))

(defvar *ref-scope* :outside)

(let ((entries
        (miricl-compiler:compile-native-module
         '((defun ref-framed-car (pair) (car pair))
           (defun ref-framed-cdr (pair) (cdr pair))
           (defun ref-framed-forward (before token after)
             (declare (ignore before after))
             token)
           (defun ref-framed-order (token touch)
             (declare (notinline ref-framed-forward))
             (let ((original token))
               (eq (ref-framed-forward (funcall touch :before) token
                                       (progn (setq token nil) (funcall touch :after)))
                   original)))
           (defun ref-framed-match (pair token)
             (declare (notinline ref-framed-car ref-framed-cdr))
             (and (eq (ref-framed-car pair) token)
                  (eq (ref-framed-cdr pair) token))))
         :entry-points '(ref-framed-match ref-framed-car ref-framed-order) :inline nil)))
  (setf (symbol-function 'ref-framed-match) (cdr (assoc 'ref-framed-match entries))
        (symbol-function 'ref-live-provider) (cdr (assoc 'ref-framed-car entries))
        (symbol-function 'ref-framed-order) (cdr (assoc 'ref-framed-order entries))))

(defparameter *ref-live-observer*
  (miricl-compiler:compile-native
   '(lambda (pair)
      (declare (notinline ref-live-provider))
      (multiple-value-list (ref-live-provider pair)))))

(defun check-ref-live-observer ()
  (let* ((token (list :token)) (pair (cons token token))
         (original (symbol-function 'ref-live-provider)) (called nil))
    (unwind-protect
         (progn
           (assert (equal (funcall *ref-live-observer* pair) (list token)))
           (setf (symbol-function 'ref-live-provider) (lambda (x) (declare (ignore x)) (values)))
           (assert (null (apply *ref-live-observer* (list pair))))
           (flet ((replace-provider ()
                    (push :replace called)
                    (setf (symbol-function 'ref-live-provider)
                          (lambda (x) (push :call called) (values (cdr x) nil :third)))))
             (replace-provider)
             (assert (equal (funcall *ref-live-observer* pair) (list token nil :third)))
             (assert (equal called '(:call :replace))))
           (assert (equal (multiple-value-list (funcall original pair)) (list token))))
      (setf (symbol-function 'ref-live-provider) original))
    (assert (equal (funcall *ref-live-observer* pair) (list token)))
    t))

(let* ((token (list :token)) (pair (cons token token)) (handled nil) (cleanups 0))
  (assert (equal (multiple-value-list
                  (catch 'ref-transfer
                    (let ((*ref-scope* :inside))
                      (unwind-protect
                           (handler-bind ((type-error
                                           (lambda (condition)
                                             (assert (eq (type-error-datum condition) :bad))
                                             (assert (ref-framed-match pair token))
                                             (setq handled t)
                                             (throw 'ref-transfer (values token :second)))))
                             (ref-framed-match :bad token))
                        (assert (eq *ref-scope* :inside))
                        (incf cleanups)))))
                 (list token :second)))
  (assert (and handled (= cleanups 1) (eq *ref-scope* :outside)))
  (let ((log nil))
    (assert (ref-framed-order token (lambda (tag) (push tag log))))
    (assert (equal log '(:after :before)))
    (assert (eq (catch 'stop-before-entry
                  (ref-framed-order token
                    (lambda (tag) (when (eq tag :after) (throw 'stop-before-entry tag)))))
                :after)))
  (assert (equal (multiple-value-list (ref-framed-match nil nil)) '(t)))
  (assert (check-ref-live-observer)))
(values)
(in-package #:miricl-compiler)

;; A grouped factory resolves its scaffolding before allocating its lexical
;; bindings. A forward reference can use the later initialization until an
;; actual call to the capturing closure is moved before that write.
(let* ((definitions
         '((defun ref-image-use (x) (declare (optimize (debug 0))) (cons (ref-image-select x) nil))
           (defun ref-image-select (x) (declare (optimize (debug 0))) (if (<= x 4) 4 16))))
       (*hir-grouped-module-definitions* definitions)
       (unit (compile-module-to-hir definitions :inline nil))
       (factory (first (hir-unit-functions unit)))
       (entry (hir-function-entry factory))
       (instructions (hir-block-instructions entry))
       (caller (hir-local-function (hir-binding-local
                 (find 'ref-image-use (hir-function-bindings factory)
                       :key (lambda (binding) (hir-binding-name binding))))))
       (read (find :cell-read (hir-block-instructions (hir-function-entry caller))
                   :key (lambda (ins) (hir-instruction-opcode ins))))
       (value (hir-instruction-output read))
       (target (hir-local-function (hir-binding-local
                 (find 'ref-image-select (hir-function-bindings factory)
                       :key (lambda (binding) (hir-binding-name binding))))))
       (closure (find-if (lambda (ins) (and (eq :closure (hir-instruction-opcode ins))
                                            (eq caller (first (hir-instruction-attributes ins)))))
                         instructions))
       (write (find :cell-write instructions :key (lambda (ins) (hir-instruction-opcode ins))))
       (call (find :call instructions :key (lambda (ins) (hir-instruction-opcode ins))))
       (actual (find :constant instructions :key (lambda (ins) (hir-instruction-opcode ins)))))
  (flet ((resolved ()
           (let ((sources (make-hash-table :test 'eq)))
             (hir-local-callee-flow unit (hir-optimization-barriers unit) sources)
             (let ((source (first (gethash value sources))))
               (and source (hir-result-callee source))))))
    (assert (verify-hir unit))
    (assert (eq target (resolved)))
    (setf (hir-instruction-inputs call)
          (list (first (hir-instruction-inputs call)) (hir-instruction-output closure) (hir-instruction-output actual))
          (hir-block-instructions entry)
          (append (ldiff instructions (member write instructions)) (list call)
                  (remove call (member write instructions))))
    (assert (verify-hir unit))
    (assert (null (resolved)))))

;; The initializer inside the branch supplies both the starting call and
;; the captured recursive read. One unit short of a complete audit must
;; publish neither read, even when the caller ignores the return value.
(let* ((unit (lower-source-to-hir
               '(lambda (enabled)
                  (if enabled
                      (labels ((visit (x) (if x (visit nil) :done)))
                        (declare (notinline visit))
                        (visit enabled))))))
       (owner (first (hir-unit-functions unit)))
       (child (hir-local-function (hir-binding-local
                (find 'visit (hir-function-bindings owner)
                      :key (lambda (binding) (hir-binding-name binding))))))
       (barriers (hir-optimization-barriers unit)))
  (assert (verify-hir unit))
  (labels ((resolved (fuel)
             (let ((sources (make-hash-table :test 'eq)) (readers nil))
               (hir-local-callee-flow unit barriers sources nil fuel)
               (maphash (lambda (value inputs)
                          (when (eq child (hir-result-callee (first inputs)))
                            (push (hir-value-owner value) readers))) sources)
               readers))
           (complete (fuel)
             (let ((readers (resolved fuel)))
               (and (member owner readers) (member child readers)))))
    (let ((low 0) (high 65536))
      (assert (complete high))
      (loop while (> (- high low) 1) do
        (let ((mid (ash (+ low high) -1)))
          (if (complete mid) (setq high mid) (setq low mid))))
      (assert (null (resolved low))))))
(in-package #:cl-user)
(values)
