(in-package :miricl-compiler)

(defvar *soundness-named-scope* :outside)

(let ((*compile-evaluations* t))
  (eval '(defun soundness-named-frame (n input)
           (declare (optimize (debug 1) (safety 1)))
           (if (< n 1) (+ input 0)
               (+ 1 (soundness-named-frame (- n 1) input)))))
  (eval '(defun soundness-named-values (n mode)
           (declare (optimize (debug 1) (safety 1)))
           (cond ((< n 1) (if (eq mode :empty) (values) (values 7 :second)))
                 ((eq mode :primary) (+ 10 (soundness-named-values (- n 1) :two)))
                 (t (multiple-value-call #'values (soundness-named-values (- n 1) mode))))))
  (eval '(defun soundness-named-shadow (n)
           (declare (optimize (debug 1) (safety 1)))
           (cond ((< n 1)
                  (flet ((soundness-named-shadow (x) (+ x 20)))
                    (+ 1 (soundness-named-shadow n))))
                 ((< n 2)
                  (macrolet ((soundness-named-shadow (x) (list '+ x 30)))
                    (+ 1 (soundness-named-shadow n))))
                 (t (+ 1 (soundness-named-shadow (- n 2)))))))
  (eval '(defun soundness-named-notinline (n)
           (declare (notinline soundness-named-notinline)
                    (optimize (debug 1) (safety 1)))
           (if (< n 1) 1 (+ 1 (soundness-named-notinline (- n 1))))))
  (eval '(defun soundness-named-indirect (n direct)
           (declare (optimize (debug 1) (safety 1)))
           (cond ((< n 0) #'soundness-named-indirect)
                 ((< n 1) 1)
                 (direct (+ 1 (soundness-named-indirect (- n 1) direct)))
                 (t (+ 1 (funcall #'soundness-named-indirect (- n 1) direct))))))
  (eval '(defun soundness-named-carrier (n)
           (declare (optimize (debug 1) (safety 1)))
           (if (eql n 0)
               (values 1 nil :base 0 nil 6 7 :base-end)
               (let ((primary (soundness-named-carrier (1- n))))
                 (values (1+ primary) nil :step n nil 6 7 :step-end)))))
  ;; Use a fresh name because PROCLAIM affects subsequent compilations.
  (let ((name (gensym "SOUNDNESS-NAMED-PROCLAIMED-")))
    (proclaim (list 'notinline name))
    (eval `(defun ,name (n)
             (declare (optimize (debug 1) (safety 1)))
             (if (< n 1) 1 (+ 1 (,name (- n 1))))))
    (unwind-protect
        (let ((retained (fdefinition name)))
          (assert (compiled-function-p retained))
          ;; The old object is inactive when the global binding changes.
          (setf (fdefinition name) (lambda (n) (+ n 40)))
          (assert (= (funcall retained 1) 41)))
      (fmakunbound name))))

(let ((retained #'soundness-named-notinline))
  (unwind-protect
      (progn
        (assert (compiled-function-p retained))
        (setf (fdefinition 'soundness-named-notinline) (lambda (n) (+ n 40)))
        (assert (= (funcall retained 1) 41)))
    (fmakunbound 'soundness-named-notinline)))

;; Exercise both call forms under the original binding. An escaping FUNCTION
;; value observes the current definition after the inactive entry is replaced.
(let ((retained #'soundness-named-indirect))
  (unwind-protect
      (progn
        (assert (compiled-function-p retained))
        (assert (= (funcall retained 1 t) 2))
        (assert (= (funcall retained 1 nil) 2))
        (let ((replacement (lambda (n direct) (declare (ignore direct)) (+ n 40))))
          (setf (fdefinition 'soundness-named-indirect) replacement)
          (assert (eq (funcall retained -1 nil) replacement))))
    (fmakunbound 'soundness-named-indirect)))

(let ((entry (compile-native
               '(lambda (n)
                  (declare (optimize (debug 1) (safety 1)))
                  (if (< n 1) 1 (+ 1 (soundness-named-diagnostic (- n 1)))))
               :name 'soundness-named-diagnostic)))
  (unwind-protect
      (progn
        (setf (fdefinition 'soundness-named-diagnostic) (lambda (n) (+ n 40)))
        (assert (= (funcall entry 1) 41)))
    (fmakunbound 'soundness-named-diagnostic)))

(assert (every #'compiled-function-p
               (list #'soundness-named-frame #'soundness-named-values #'soundness-named-shadow)))
(assert (= (soundness-named-shadow 2) 22))
(assert (= (soundness-named-shadow 3) 33))
(assert (equal (multiple-value-list (soundness-named-values 5 :two)) '(7 :second)))
(assert (null (multiple-value-list (soundness-named-values 5 :empty))))
(assert (equal (multiple-value-list (soundness-named-values 5 :primary)) '(17)))

(let ((entry #'soundness-named-carrier))
  (assert (compiled-function-p entry))
  (assert (equal (multiple-value-list (funcall entry 0)) '(1 nil :base 0 nil 6 7 :base-end)))
  (assert (handler-case (progn (funcall entry) nil) (program-error () t)))
  (assert (equal (multiple-value-list (apply entry '(4))) '(5 nil :step 4 nil 6 7 :step-end))))

(let ((entry #'soundness-named-frame) (cleanup nil))
  (assert (handler-case (progn (funcall entry 5) nil) (program-error () t)))
  (assert (equal (catch 'soundness-named-exit
                   (let ((*soundness-named-scope* :inside))
                     (unwind-protect
                         (handler-bind ((type-error
                                          (lambda (condition)
                                            (throw 'soundness-named-exit
                                              (list (type-error-datum condition)
                                                *soundness-named-scope*
                                                (funcall entry 3 8))))))
                           (funcall entry 5 :invalid))
                       (push *soundness-named-scope* cleanup))))
                 '(:invalid :inside 11)))
  (assert (equal cleanup '(:inside)))
  (assert (eq *soundness-named-scope* :outside))
  (assert (= (funcall entry 5 0) 5)))

;; A handler sees the innermost binding, including during reentry.
;; Transferring out restores the caller's binding and all five values.
(let ((*compile-evaluations* t))
  (eval '(defun soundness-named-binding (n seed)
           (if (< n 1)
               (values (+ seed *soundness-named-scope*) nil seed :four :last)
               (let ((*soundness-named-scope* n))
                 (soundness-named-binding (1- n) seed))))))
(unwind-protect
     (let ((fn #'soundness-named-binding) (*soundness-named-scope* :caller))
       (assert (equal (multiple-value-list
                       (catch 'binding-exit
                         (handler-bind
                             ((type-error
                                (lambda (c)
                                  (assert (eq (type-error-datum c) :bad))
                                  (assert (= *soundness-named-scope* 1))
                                  (throw 'binding-exit (funcall fn 4 7)))))
                           (funcall fn 32 :bad))))
                      '(8 nil 7 :four :last)))
       (assert (eq *soundness-named-scope* :caller)))
  (fmakunbound 'soundness-named-binding))

;; One branch reads the new X in LET*, the other inherits Y. Only
;; the rightmost leaf can observe an unbound Y, after N decrements.
(let ((*compile-evaluations* t))
  (eval '(defun soundness-named-tree (n)
           (declare (special tree-x tree-y))
           (if (< n 1) (+ tree-x tree-y)
               (+ (let* ((tree-x (1+ tree-x)) (tree-y (1- tree-x)))
                    (declare (special tree-x tree-y))
                    (soundness-named-tree (1- n)))
                  (let ((tree-x (1- tree-x)))
                    (declare (special tree-x))
                    (soundness-named-tree (1- n)))))))
  (eval '(defun soundness-named-tree-run (n tree-x tree-y)
           (declare (special tree-x tree-y))
           (list (multiple-value-list (soundness-named-tree n)) tree-x tree-y))))
(unwind-protect
     (let ((fn #'soundness-named-tree))
       (assert (compiled-function-p fn))
       (progv '(tree-x tree-y) '(6)
         (assert (equal (catch 'missing-input
                          (handler-bind
                              ((unbound-variable
                                 (lambda (c)
                                   (throw 'missing-input
                                     (list (cell-error-name c) (symbol-value 'tree-x))))))
                            (funcall fn 3)))
                        '(tree-y 3)))
         (assert (and (= (symbol-value 'tree-x) 6) (not (boundp 'tree-y)))))
       ;; At depth N, the X coefficient doubles and gains one per level.
       (dolist (x (list 6 0.5d0 (ash 1 27) (1- (ash 1 30))))
         (dolist (n '(0 3 9))
           (assert (equal (soundness-named-tree-run n x 11)
                          (list (list (+ (* (1- (ash 1 (1+ n))) x) 11)) x 11))))))
  (fmakunbound 'soundness-named-tree-run)
  (fmakunbound 'soundness-named-tree))

;; A single worker can both project a recursive result and preserve the
;; entire group. Reenter from a handler with the older frames still live.
(let ((*compile-evaluations* t))
  (eval '(defun soundness-named-project (n token seed all)
           (declare (optimize (safety 1) (debug 1)))
           (cond ((zerop n) (if seed (values (+ seed 0) token nil :four seed) (values)))
                 (all (multiple-value-prog1 (soundness-named-project (1- n) token seed t)
                        (+ n 0)))
                 (t (multiple-value-bind (sum marker gap fourth original)
                        (soundness-named-project (1- n) token seed nil)
                      (values (+ n sum) marker gap fourth original)))))))
(unwind-protect
     (let ((fn #'soundness-named-project) (token (list :shared)))
       (assert (compiled-function-p fn))
       (assert (null (multiple-value-list (funcall fn 77 token nil t))))
       (assert (equal (multiple-value-list (funcall fn 77 token 3 t))
                      (list 3 token nil :four 3)))
       (dolist (all '(nil t))
         (assert (equal (multiple-value-list
                          (catch 'project-exit
                            (handler-bind
                                ((type-error
                                   (lambda (c)
                                     (throw 'project-exit
                                       (values (type-error-datum c)
                                               (funcall fn 4 token 7 nil) nil token)))))
                              (funcall fn 77 token :bad all))))
                        (list :bad 17 nil token)))
         (let ((group (multiple-value-list (funcall fn 5 token 9 nil))))
           (assert (eq (second group) token))
           (assert (equal group (list 24 token nil :four 9))))))
  (fmakunbound 'soundness-named-project))

;; Two instances of the same recursive worker must retain their own captures.
(let* ((make (compile-native
               '(lambda (token)
                  (labels ((walk (n)
                             (if (zerop n) (values 0 nil token)
                                 (multiple-value-bind (sum gap marker) (walk (1- n))
                                   (values (+ n sum) gap marker)))))
                    #'walk))))
       (left (funcall make :left)) (right (funcall make :right)))
  (assert (equal (multiple-value-list (funcall left 10)) '(55 nil :left)))
  (assert (equal (multiple-value-list (funcall right 9)) '(45 nil :right))))

;; One sibling owns the only write to a shared capture. Reentering the
;; same closure sees that write, while another instance keeps its own cell.
(let* ((make (compile-native
               '(lambda (total)
                  (labels ((visit (n fn)
                             (if (zerop n) (values total :done) (advance n fn)))
                           (advance (n fn)
                             (funcall fn (incf total n))
                             (visit (1- n) fn)))
                    #'visit))))
       (left (funcall make 10)) (right (funcall make 100)) (seen nil))
  (flet ((note (x) (push x seen) (values :discarded nil)))
    (assert (equal (multiple-value-list
                     (funcall left 2
                       (lambda (x)
                         (note x)
                         (when (= x 12)
                           (assert (= (funcall right 1 #'note) 101))
                           (assert (= (funcall left 1 #'note) 13))))))
                   '(14 :done)))
    (assert (equal (reverse seen) '(12 101 13 14)))))

;; A late failure on the second half of a tail cycle must leave the
;; next call usable. Promotion there must never repeat the first update.
(let* ((scan (compile-native
               '(lambda (input seed)
                  (declare (optimize (safety 3)))
                  (labels ((add-next (xs sum)
                             (if (endp xs) (values sum :even nil)
                                 (subtract-next (cdr xs) (+ sum (car xs)))))
                           (subtract-next (xs sum)
                             (if (endp xs) (values sum :odd)
                                 (add-next (cdr xs) (- sum (car xs))))))
                    (block done (return-from done (add-next input seed)))))))
       (suffix (list 7 :invalid))
       (input (nconc (make-list 16000 :initial-element 1) suffix)))
  (assert (handler-case (progn (funcall scan input 13) nil) (type-error () t)))
  (dolist (x (list 1/2 (ash 1 77) 5))
    (setf (second suffix) x)
    (assert (equal (multiple-value-list (funcall scan input 13))
                   (list (- 20 x) :even nil))))
  (setf (cdr suffix) nil)
  (assert (equal (multiple-value-list (funcall scan input 13)) '(20 :odd))))

;; A non-tail call must resume with the right input on each side of the
;; split. Exercise deep returns, checked promotion, and a transfer that
;; reenters the same function while the original frames remain live.
(let ((*compile-evaluations* t))
  (eval '(defun soundness-named-resume (n split seed)
           (declare (optimize (safety 1) (debug 1)))
           (if (zerop n) (+ seed 0)
               (if (< n split)
                   (+ (soundness-named-resume (1- n) split seed) n)
                   (- (soundness-named-resume (1- n) split seed) n))))))
(unwind-protect
     (let ((fn #'soundness-named-resume) (depth 16000) (split 8000)
           (seed (1- (ash 1 63))))
       (assert (compiled-function-p fn))
       (flet ((sum-to (n) (/ (* n (1+ n)) 2)))
         (assert (= (funcall fn depth split 0)
                    (- (* 2 (sum-to (1- split))) (sum-to depth))))
         (assert (equal (multiple-value-list (funcall fn depth (1+ depth) seed))
                        (list (+ seed (sum-to depth)))))
         (assert (equal (multiple-value-list
                          (catch 'resume-exit
                            (handler-bind
                                ((type-error
                                   (lambda (c)
                                     (throw 'resume-exit
                                       (values (type-error-datum c)
                                               (funcall fn 99 100 0) :kept)))))
                              (funcall fn depth 2 :invalid))))
                        (list :invalid (sum-to 99) :kept)))
         (assert (equal (multiple-value-list (funcall fn 200 1 3))
                        (list (- 3 (sum-to 200)))))))
  (fmakunbound 'soundness-named-resume))

;; A direct tail edge can coexist with a live NOTINLINE edge. Later
;; arguments can modify a binding already read by an earlier argument.
(dolist (mode '(t :interpreted))
  (let ((*compile-evaluations* mode) (name (gensym "SOUNDNESS-TAIL-")))
    (unwind-protect
         (progn
           (eval `(defun ,name (n a b)
                    (cond ((zerop n) (values a b :done))
                          ((minusp n) (locally (declare (notinline ,name)) (,name 0 a b)))
                          (t (,name (1- n) b (+ a (incf b)))))))
           (let ((fn (fdefinition name)))
             (assert (equal (multiple-value-list (funcall fn 3 1 3)) '(9 15 :done)))
             (setf (fdefinition name) (lambda (n a b) (values :replacement n a b)))
             (assert (equal (multiple-value-list (funcall fn -1 1 3)) '(:replacement 0 1 3)))))
      (fmakunbound name)))
  ;; The same local code can close over different cells. A computed call
  ;; in tail position must still use the selected closure.
  (let* ((*compile-evaluations* mode)
         (make (eval '(function
                        (lambda (bias)
                          (labels ((walk (n other)
                                     (cond ((zerop n) (values bias :end))
                                           (other (funcall other (1- n) nil))
                                           (t (walk (1- n) nil)))))
                            #'walk)))))
         (left (funcall make 11)) (right (funcall make 42)))
    (assert (equal (multiple-value-list (funcall left 4 right)) '(42 :end)))
    (assert (equal (multiple-value-list (funcall right 4 left)) '(11 :end)))))

;; The file frontend renames lexical functions and declarations together.
;; Keep simultaneous argument snapshots, including at a protected call.
(let ((source "/soundness-prepared-tail.lisp")
      (portable "/soundness-prepared-tail.wasm")
      (native "/soundness-prepared-tail-native.wasm"))
  (unwind-protect
       (progn
         (with-open-file (out source :direction :output :if-exists :supersede)
           (prin1 '(defun soundness-prepared-tail (n a b)
                     (labels ((walk (i x y)
                                (cond ((zerop i) (values x y :done))
                                      ((minusp i)
                                       (locally (declare (notinline walk))
                                         (walk 0 y x)))
                                      (t (walk (1- i) y (+ x (incf y)))))))
                       (walk n a b))) out))
         (let ((*compile-fasl-initializers* nil))
           (compile-file source :output-file portable :verbose nil))
         (compile-native-bundle portable native)
         (dolist (file (list portable native))
           (load file :verbose nil)
           (let ((fn (fdefinition 'soundness-prepared-tail)))
             (assert (equal (multiple-value-list (funcall fn 3 1 3)) '(9 15 :done)))
             (assert (equal (multiple-value-list (funcall fn -1 1 3)) '(3 1 :done))))
           (fmakunbound 'soundness-prepared-tail)))
    (fmakunbound 'soundness-prepared-tail)))
