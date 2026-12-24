;; A repeated predicate is observed as an argument and then as the full
;; result of a field read. Check truth and the exact number of values.
(let ((probe (miricl-compiler:compile-native
               '(lambda (x y visit)
                  (funcall visit (eq x y))
                  (car (cons (eq x y) nil)))))
      (x (list :item)))
  (dolist (y (list x (copy-list x)))
    (let* ((seen nil)
           (got (multiple-value-list
                 (funcall probe x y (lambda (truth) (push (if truth :same :other) seen))))))
      (assert (equal seen (if (eq x y) '(:same) '(:other))))
      (assert (and (= 1 (length got)) (eq (if (car got) :same :other) (car seen))))))
  (values))

;; A callback can bypass the first EQ. Its result then does not
;; dominate the identical test after the catch, even for immutable inputs.
(let ((probe (miricl-compiler:compile-native
               '(lambda (x y visit)
                  (values (catch 'escape (funcall visit) (eq x y)) (eq x y)))))
      (x (list :item)))
  (dolist (y (list x (copy-list x)) (values))
    (let ((same (eq x y)))
      (assert (equal (multiple-value-list (funcall probe x y #'values)) (list same same)))
      (assert (equal (multiple-value-list (funcall probe x y (lambda () (throw 'escape :left))))
                     (list :left same))))))

;; VECTOR captures the old binding before a later element assigns it.
;; Both the discarded constructor and unselected elements still run their
;; operand effects once. Exercise checked and declared vector reads.
(dolist (safety '(1 0 3) (values))
  (let* ((probe (miricl-compiler:compile-native
                 `(lambda (x visit)
                    (declare (optimize (safety ,safety) (debug 0)))
                    (values
                     (svref (the simple-vector
                                 (vector (funcall visit :left) x
                                         (setq x (funcall visit :right)))) 1)
                     x
                     (progn (make-array 3 :initial-element (funcall visit :init))
                            (aref (vector (values) (funcall visit :last)) 1))))))
         (item (list :original)) (seen nil)
         (got (multiple-value-list
               (funcall probe item
                 (lambda (key) (push key seen) (values key :extra))))))
    (assert (and (eq (first got) item) (equal (cdr got) '(:right :last))))
    (assert (equal seen '(:last :init :right :left)))))

;; The same REST reader handles scalar and packet calls. A supplied NIL
;; is distinct from an absent element, even through a local tail alias.
(let ((probe (miricl-compiler:compile-native
              '(lambda (&rest items)
                 (let ((tail (cdr items)))
                   (values (if tail (car tail) :absent)
                           (length items) (list-length tail))))))
      (item (list :shared)))
  (assert (equal (multiple-value-list (funcall probe :head)) '(:absent 1 0)))
  (assert (equal (multiple-value-list (funcall probe :head nil)) '(nil 2 1)))
  (let ((got (multiple-value-list (funcall probe :head item 1 2 3 4))))
    (assert (and (eq (first got) item) (equal (rest got) '(6 5)))))
  (values))

;; Only the selected child reaches the callback through a secondary value.
;; Both vector slots share that child, even when the vector stays private.
(let ((probe (miricl-compiler:compile-native
               '(lambda (choose other visit)
                  (let* ((child (list :old))
                         (slots (make-array 2 :initial-element child))
                         (row (list* :key slots other)))
                    (multiple-value-bind (tag alias)
                        (if choose (values :child (svref (second row) 0))
                            (values :other (cddr row)))
                      (funcall visit alias)
                      (values tag (car child) (car (svref slots 1)) (car other))))))))
  (dolist (choose '(nil t))
    (let* ((seen nil)
           (got (multiple-value-list
                 (funcall probe choose (list :external)
                   (lambda (alias) (push (car alias) seen) (rplaca alias :new))))))
      (assert (equal seen (if choose '(:old) '(:external))))
      (assert (equal got (if choose '(:child :new :new :external) '(:other :old :old :new))))))
  (values))

;; Successive iterations keep distinct instances of the same constructor.
(let ((walk (miricl-compiler:compile-native
              '(lambda (n visit)
                 (let ((previous nil))
                   (dotimes (i n (values (car previous) (cdr previous)))
                     (let ((current (cons i (car previous))))
                       (when previous
                         (funcall visit (car previous) (car current) (eq previous current)))
                       (setq previous current)))))))
      (seen nil))
  (flet ((visit (old new same) (push (list old new same) seen)))
    (assert (equal (multiple-value-list (funcall walk 4 #'visit)) '(3 2)))
    (assert (equal (reverse seen) '((0 1 nil) (1 2 nil) (2 3 nil)))))
  (values))

;; A grouped walk must undo the first PUSH before retrying an exit
;; or a failed CDDR. The same tail is both an element and the final link.
(let* ((walk (miricl-compiler:compile-native
               '(lambda (rows tail)
                  (dolist (row rows (values))
                    (push row tail)
                    (when (null row) (return (values tail rows :short row)))
                    (push (cddr row) tail)))))
       (row (list :a :b :c)) (tail (cddr row)) (rows (list row row nil 42)))
  (assert (handler-case (progn (funcall walk (list row row '(bad . 42)) tail) nil)
            (type-error (condition) (eql (type-error-datum condition) 42))))
  (let* ((got (multiple-value-list (funcall walk rows tail))) (out (car got)))
    (assert (and (eq (second got) rows) (equal (cddr got) '(:short nil))
                 (null (first out)) (eq (second out) tail) (eq (third out) row)
                 (eq (fourth out) tail) (eq (fifth out) row) (eq (nthcdr 5 out) tail))))
  (assert (null (multiple-value-list (funcall walk (list row row) tail))))
  (values))

;; A private spine can contain references into the shared final tail.
;; The callback updates that graph after the first element is evaluated.
(let ((join (miricl-compiler:compile-native
             '(lambda (element visit tail)
                (append (list element)
                        (nreverse (copy-list (list tail (funcall visit))))
                        tail)))))
  (dolist (more '(nil t) (values))
    (let* ((item (list :before)) (tail (list item)) (calls 0))
      (rplacd tail tail)
      (let* ((results (multiple-value-list
                       (funcall join item
                                (lambda ()
                                  (incf calls)
                                  (rplaca item :after)
                                  (if more (values nil :ignored) (values)))
                                tail)))
             (out (car results)))
        (assert (and (= calls 1) (null (cdr results))
                     (eq (first out) item) (eq (caar out) :after)
                     (null (second out)) (eq (third out) tail)
                     (eq (cdddr out) tail)))
        (rplaca out :changed)
        (assert (and (eq (car tail) item) (eq (cdr tail) tail)))))))

;; Each MAPCON piece has private links. Its elements can still be shared
;; and mutated by a later visit. Evaluate the secondary form exactly once.
(let* ((walk (miricl-compiler:compile-native
               '(lambda (xs visit)
                  (mapcon (lambda (tail)
                            (if (car tail)
                                (values (list* (car tail) (cons tail nil))
                                        (funcall visit (car tail)))
                                (values)))
                          xs))))
       (a (list :before)) (b (list :last)) (xs (list a nil b)) (seen nil)
       (got (multiple-value-list
             (funcall walk xs (lambda (x)
                                (push (car x) seen)
                                (when (eq x b) (rplaca a :after))))))
       (out (car got)))
  (assert (and (null (cdr got)) (equal seen '(:last :before))
               (eq (first out) a) (eq (caar out) :after) (eq (second out) xs)
               (eq (third out) b) (eq (fourth out) (cddr xs)) (null (cddddr out))))
  (values))

;; One arm exposes its piece through a secondary expression. The last
;; visit must see the first piece before NCONC, even for an unused result.
(dolist (discard '(nil t) (values))
  (let* ((walk (miricl-compiler:compile-native
                 `(lambda (xs publish)
                    (mapcan (lambda (x)
                              (if x (let ((piece (list x)))
                                      (values piece (funcall publish piece)))
                                  (list :gap)))
                            xs)
                    ,@(when discard '(:done)))))
         (pieces nil)
         (out (funcall walk '(:first nil :last)
                       (lambda (piece)
                         (when pieces (assert (null (cdar pieces))))
                         (push piece pieces)))))
    (assert (and (= (length pieces) 2)
                 (if discard (eq out :done) (eq out (second pieces)))
                 (equal (second pieces) '(:first :gap :last))
                 (eq (cddr (second pieces)) (first pieces))))))

;; Escaping siblings share the mutable binding, including through a
;; nested child. A fresh call can start with the same object in a new
;; location. Keep both the original object and the current binding live.
(let* ((make (miricl-compiler:compile-native
               '(lambda (item tag)
                  (declare (optimize (debug 2)))
                  (let ((slot item))
                    (values (lambda () (values slot item tag))
                            (lambda (new) (prog1 slot (setq slot new)))
                            (lambda () (lambda () (values tag slot))))))))
       (item (list :before)) (next (list :other))
       (other (funcall make item :second)))
  (multiple-value-bind (read-slot replace-slot make-child) (funcall make item :first)
    (let ((child (funcall make-child)))
      (assert (eq item (funcall replace-slot next)))
      (assert (eq item (funcall other)))
      (rplaca item :after)
      (let ((got (multiple-value-list (funcall read-slot))))
        (assert (and (eq (first got) next) (eq (second got) item)
                     (eq (car (second got)) :after) (equal (cddr got) '(:first)))))
      (dolist (fn (list child (funcall make-child)))
        (let ((got (multiple-value-list (funcall fn))))
          (assert (and (eq (first got) :first) (eq (second got) next) (null (cddr got))))))))
  (values))

;; The private calls use only the head. Exporting either helper also
;; permits outside callers to construct and read unrelated pairs.
(dolist (entries '((soundness-run) (soundness-run soundness-wrap)
                  (soundness-run soundness-head)) t)
  (let* ((module (miricl-compiler:compile-native-module
                  '((defun soundness-wrap (x y) (cons x y))
                    (defun soundness-head (pair) (car pair))
                    (defun soundness-run (x y visit)
                      (declare (notinline soundness-wrap soundness-head))
                      (values (soundness-head (soundness-wrap x (funcall visit :left)))
                              (soundness-head (soundness-wrap y (funcall visit :right))))))
                  :entry-points entries :inline nil))
         (item (list :item)) (seen nil)
         (got (multiple-value-list
               (funcall (cdr (assoc 'soundness-run module)) nil item
                 (lambda (side) (push side seen) (values side :extra))))))
    (assert (and (equal seen '(:right :left)) (= 2 (length got))
                 (null (first got)) (eq item (second got))))
    (case (second entries)
      (soundness-wrap
       (let ((pair (funcall (cdr (assoc 'soundness-wrap module)) :head item)))
         (assert (and (eq (car pair) :head) (eq (cdr pair) item)))))
      (soundness-head
       (let ((read-head (cdr (assoc 'soundness-head module))))
         (assert (equal (multiple-value-list (funcall read-head (cons :external item)))
                        '(:external))))))))
