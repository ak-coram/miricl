;;;; Reads and declarations in the two lexical namespaces.
(let ((convert 42)) ;; unused-variable convert
  (flet ((convert (x) x)) (convert 1)))
(defun project-fn (one two) ;; unused-variable two
  (1+ one))
(lambda (a &optional (b a) &key ((:arg v) b supplied)) ;; unused-variable supplied
  v)
(let ((write-only 1)) ;; unused-variable write-only
  (setq write-only 2))
(let ((outer 1)) ;; unused-variable outer
  (let ((outer 2)) outer))
(multiple-value-bind (a b) (values 1 2) a) ;; unused-variable b
(let ((x 1)) ;; unused-variable x
  'x)
(defun unused-fn (v) (declare (ignore v)) (1+ v)) ;; ignored-variable v
(flet ((helper () t)) nil) ;; unused-local-function helper
(labels ((recur (n) ;; unused-local-function recur
           (when (plusp n) (recur (1- n)))))
  nil)
(flet ((helper () t)) (declare (ignore (function helper))) (helper)) ;; ignored-function helper

;;;; Reads in closures and initializers count. A macro can hide a use.
(let ((x 1)) (lambda () x))
(let ((x 1)) (labels ((read-x () x)) (function read-x)))
(let* ((outer 42) (outer (1+ outer))) outer)
(let ((a 1)) (let ((a 2) (b a)) (+ a b)))
(let ((x 1)) (let* ((y x) (x 2)) (+ x y)))
(let ((x 1)) (locally (declare (ignorable x)) 1))
(let ((x 1)) (declare (special x)) nil)
(let ((a 1) (b 2)) (declare (ignore a) (ignorable b)) (setq a 2))
(defvar dynamic-name)
(let ((dynamic-name t)) 1)
(declaim (special declared-dynamic))
(let ((declared-dynamic nil)) 1)
(let ((x 1)) (symbol-macrolet ((ref x)) ref))
(symbol-macrolet ((ref x)) (let ((x 1)) ref))
(macrolet ((hidden () 'x)) (let ((x 1)) (hidden)))
(let ((x 1)) (unknown-macro))
(let ((x 1)) (setf (car x) 42))
(let ((x 1)) `(,x))
(flet ((f () nil)) (declare (ignorable (function f))) nil)
(flet ((f () nil)) (declare (ignore #'f)) nil)
(flet ((walk () nil)) (mapcar #'walk nil))
(flet ((walk () nil)) (funcall #'walk))
(dotimes (i 3) (print :again))
(with-open-file (stream path) t)
