;;;; Editor input. Each marked line has a direct call with the wrong arity.
(let ((convert 42))
  (flet ((convert (x) x))
    (convert) ; invalid-arity convert
    (convert convert)
    #'convert
    (function convert)
    #'(lambda () (convert)) ; invalid-arity convert
    (let* ((convert (convert convert)) (x (convert))) x) ; invalid-arity convert
    (multiple-value-bind (convert) (values 1) (convert convert))
    (symbol-macrolet ((convert (convert)))
      (let ((convert 1)) (convert convert))
      (convert)) ; invalid-arity convert
    (macrolet ((convert (&body body) (declare (ignore body)) nil))
      (convert (convert))
      (flet ((convert (x) x))
        (convert))) ; invalid-arity convert
    (unknown-project-macro (convert))
    (quote (convert))
    '(convert)
    `(convert ,convert)
    #(convert (convert))
    (case convert ((convert) 1) (otherwise (convert))) ; invalid-arity convert
    (typecase convert ((convert) 1))
    (the (convert) convert)
    (setf (convert) (convert convert))
    (setf (convert) (convert)) ; invalid-arity convert
    (convert . (1))))

(flet ((walk-tree (x) x))
  (flet ((walk-tree () (walk-tree))) ; invalid-arity walk-tree
    (walk-tree))
  (labels ((walk-tree () (walk-tree))
           (leaf (x &optional (y (leaf))) ; invalid-arity leaf
             (walk-tree)
             (leaf x y)))
    (leaf 1)
    (walk-tree 1)) ; invalid-arity walk-tree
  (walk-tree)) ; invalid-arity walk-tree

(cl:flet ((|Mixed:Name| (x cl:&optional (y x supplied-p) &aux temp)
            (declare (ignore supplied-p temp))
            y)
          (zero () nil)
          (many (x &rest rest) (cons x rest))
          (options (x &key ((:flag enabled) t) &allow-other-keys) (list x enabled)))
  (|Mixed:Name|) ; invalid-arity |Mixed:Name|
  (|Mixed:Name| 1)
  (|Mixed:Name| 1 2)
  (|Mixed:Name| 1 2 3) ; invalid-arity |Mixed:Name|
  (|MIXED:NAME|)
  (many) ; invalid-arity many
  (many 1 2 3 4)
  (options 1 computed-key 4)
  (zero)
  (zero #\A) ; invalid-arity zero
  (zero #x10) ; invalid-arity zero
  (zero #+miricl 1 #-miricl 2)) ; invalid-arity zero

;; Stay quiet while the parameter list is malformed or incomplete.
(flet ((missing-rest (arg &rest) arg)
       (bad-order (arg &aux temp &optional optional) arg)
       (dotted (&optional (x . other)) x))
  (missing-rest)
  (bad-order)
  (dotted 1 2))
