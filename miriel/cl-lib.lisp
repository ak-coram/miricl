;;;; Common Lisp bodies for GNU cl-lib definitions.
(in-package #:miriel)

(defvar *el-cl-library-files* nil)

(defun el-cl-library-files (directory)
  (loop for name in '("cl-lib" "cl-extra" "cl-seq" "cl-macs")
        collect (cons (el-intern name) (concatenate 'string directory name ".el"))))

;; GNU cl-progv builds a LET at run time and evaluates it around a
;; closure. Compile the closure with its caller and pass the computed
;; bindings through the same dynamic binding path as an ordinary LET.
(defun el-cl-progv-expansion (symbols values &rest body)
  (list (el-intern "miriel--progv") symbols values
        (list (el-intern "function") (list* (el-intern "lambda") nil body))))

(def-el "miriel--progv" (symbols values body)
  ;; A watcher can change either input. Snapshot the pairs before
  ;; entering the first binding. Ignore excess values, including their
  ;; tails, and supply nil when the values run out.
  (el-list-length symbols)
  (let* ((names (mapcar #'el-writable-symbol symbols))
         (inputs (loop repeat (length names) collect
                       (if (listp values) (pop values) (el-wrong-type "listp" values)))))
    (el-bind-variables names inputs (lambda () (el-funcall body)) nil)))

(defun el-cl-integer-entry (op original)
  ;; GNU computes floating remainders separately and can round a quotient
  ;; that has already been rounded to double precision. Keep its native
  ;; entry for mixed arguments, including its noninteger GCD/LCM behavior.
  (let ((fn (symbol-function op)))
    (ecase op
      ((gcd lcm)
       (lambda (&rest args)
         (apply (if (loop for x in args always (integerp x)) fn original) args)))
      ((floor ceiling truncate round)
       (lambda (x &optional y)
         (if (and (integerp x) (or (null y) (integerp y)))
             (multiple-value-list (funcall fn x (or y 1)))
             (funcall original x y))))
      ((mod rem)
       (lambda (x y)
         (if (and (integerp x) (or (null y) (integerp y)))
             (funcall fn x (or y 1))
             (funcall original x y)))))))

(defun el-cl-map-callback (fn inputs)
  ;; A callback may replace a symbol's function cell or mutate a later
  ;; element. Resolve at each invocation and convert only the live values.
  (cond
    ((loop for input in inputs thereis (or (stringp input) (bit-vector-p input)))
     (lambda (&rest args)
       (apply #'el-funcall fn
              (mapcar (lambda (input value)
                        (cond ((stringp input) (char-code value))
                              ((bit-vector-p input) (plusp value))
                              (t value)))
                      inputs args))))
    ((functionp fn) fn)
    ((null (cdr inputs)) (lambda (x) (funcall (el-unary-function fn) x)))
    ((null (cddr inputs)) (lambda (x y) (funcall (el-binary-function fn) x y)))
    (t (lambda (&rest args) (apply #'el-funcall fn args)))))

(defun el-cl-map-pair (op fn left right)
  ;; GNU pops both lists before calling FN and stops at the shorter one.
  ;; A circular list paired with a finite one also has a finite result.
  (let ((x left) (y right) results)
    (el-cl-do-pair (x y left :joint (or (eq op 'some) (eq op 'every)))
      (let* ((first (pop x)) (second (pop y))
             (value (funcall (el-binary-function fn) first second)))
        (case op
          (mapcar (push value results))
          (some (when value (return-from el-cl-map-pair value)))
          (every (unless value (return-from el-cl-map-pair nil))))))
    (case op (mapcar (nreverse results)) (mapc left) (every t))))

(defun el-cl-map-entry (op original)
  (lambda (fn seq &rest more)
    (cond
      ((and (listp seq) (null more))
       (flet ((call (x) (funcall (el-unary-function fn) x)))
         (ecase op
           (some
            (let (result)
              (el-matching-tail seq (lambda (x) (setq result (call x))) nil t)
              result))
           (every (not (el-matching-tail seq (lambda (x) (not (call x))))))
           ((mapcar mapc)
            ;; GNU mapcar1 checks the initial length but stops at any
            ;; non-cons left by a callback, reading its CDR after the call.
            (let (results)
              (el-matching-tail
               seq (lambda (x)
                     (let ((value (call x)))
                       (when (eq op 'mapcar) (push value results)))
                     nil)
               t nil (el-list-length seq))
              (if (eq op 'mapc) seq (nreverse results)))))))
      ((and (listp seq) more (null (cdr more)) (listp (car more)))
       (el-cl-map-pair op fn seq (car more)))
      ((and (vectorp seq) (loop for input in more always (vectorp input)))
       (let* ((inputs (cons seq more))
              (inputs (if *el-cleared-strings* (mapcar #'el-string-data inputs) inputs))
              (callback (el-cl-map-callback fn inputs)))
         (ecase op
           (mapcar (apply #'map 'list callback inputs))
           (mapc (apply #'map nil callback inputs) seq)
           (some (apply #'some callback inputs))
           (every (apply #'every callback inputs)))))
      ;; Mixed inputs use GNU's live list cursors alongside indexed AREF.
      ;; It also supports char-tables in the multiple-sequence case.
      (t (apply original fn seq more)))))

(defun el-cl-list-map-entry (collect)
  ;; GNU passes live tails. A callback can extend them or cut them short,
  ;; so a traversal bounded by the initial minimum length is insufficient.
  (lambda (fn &rest lists)
    (let ((tails lists) (index 0) (anchor (car lists)) (distance 0) (power 1) (span 0) results)
      (loop until (member nil tails)
            do (let ((value (apply #'el-funcall fn tails)))
                 (when collect (push value results)))
               (setq tails (mapcar #'cdr tails))
               ;; Watch one input at a time. Waiting for the entire tuple
               ;; to repeat can allocate exponentially many result cells.
               (let ((cursor (nth index tails)))
                 (cond ((eq anchor cursor)
                        (setq span (max span (1+ distance)))
                        (when (= (incf index) (length lists))
                          (when (loop for tail in tails always (el-repeated-tail-p tail span))
                            (el-signal "circular-list" (list (car lists))))
                          (setq index 0 span 0))
                        (setq anchor (nth index tails) distance 0 power 1))
                       ((= (incf distance) power)
                        (setq anchor cursor distance 0 power (* 2 power))))))
      (if collect (nreverse results) (car lists)))))

(defun el-cl-reverse-entry (op original)
  (lambda (seq tail)
    ;; GNU nreconc can reverse a vector in place before NCONC rejects it.
    (if (listp seq)
        (progn (el-list-length seq) (funcall op seq tail))
        (funcall original seq tail))))

(defun el-cl-check-list (x)
  ;; Both definitions begin with (cl-check-type x list). A later dotted
  ;; tail instead signals the ordinary listp error on that tail.
  (unless (listp x)
    (el-signal "wrong-type-argument" (list (el-intern "list") x (el-intern "x"))))
  x)

(defun el-install-cl-bodies (feature file)
  ;; Update the entry within the existing GNU closure. Keep aliases,
  ;; documentation, declared setters, caller references and load history.
  (flet ((install (name body &optional specialize)
           (let* ((sym (el-intern name))
                  (fn (el-symbol-function sym))
                  (info (and (or (functionp fn) (el-guest-form-p fn "macro"))
                             (el-lambda-info fn))))
             (when (and info (eq (getf info :name) sym) (eq (getf info :mode) :native)
                        (equal (getf info :file) file)
                        (not (getf info :interactive-spec))
                        (not (getf info :positioned-arguments))
                        (not (getf info :expanding)))
               ;; Capture the raw GNU entry before replacing it. Calling the
               ;; wrapper would reenter the replacement. Only the bootstrap
               ;; compiler may still have a deferred source definition here.
               (when specialize
                 (let ((original (or (getf info :entry)
                                     (and *el-compiling-library* *el-deferred-functions*
                                          *el-allow-compilation* (el-force-definition info)))))
                   (unless original (error "Missing installed GNU body for ~A" name))
                   (setq body (funcall specialize body original))))
               (el-install-prepared-definition
                info (el-primitive-entry sym (el-lambda-parameters (getf info :args) nil t) body))))))
    (cond
      ((eq feature (el-intern "cl-macs"))
       (install "cl-progv" #'el-cl-progv-expansion))
      ((eq feature (el-intern "cl-lib"))
       ;; The source aliases and cl-pairlis already delegate to native
       ;; functions. PAIRLIS itself would require lists of equal length.
       (install "cl-values-list"
                (lambda (list)
                  (unless (listp list) (el-signal "wrong-type-argument" (list list)))
                  list))
       (install "cl-multiple-value-list" #'identity)
       (install "cl-multiple-value-apply" #'el-apply)
       (install "cl-ldiff" #'el-cl-ldiff)
       (install "cl-mapcar" 'mapcar #'el-cl-map-entry)
       (loop for name in '("cl-fifth" "cl-sixth" "cl-seventh" "cl-eighth" "cl-ninth" "cl-tenth")
             for index from 4
             do (let ((i index)) (install name (lambda (list) (nth i list)))))
       (install "cl-list*"
                (lambda (first &rest rest)
                  ;; miricl's LIST* recursively applies itself to the rest.
                  (if rest
                      (cons first (reduce (lambda (&optional a b) (cons a b)) rest :from-end t))
                      first)))
       (install "cl-copy-list"
                (lambda (list)
                  (unless (listp list) (el-wrong-type "listp" list))
                  (el-matching-tail list (constantly nil) t)
                  (copy-list list)))
       (install "cl-acons" #'acons))
      ((eq feature (el-intern "cl-extra"))
       ;; Keep cl-notany, cl-notevery and cl-get calling the live guest
       ;; definitions of cl-some, cl-every and cl-getf.
       (install "cl-mapc" 'mapc #'el-cl-map-entry)
       (install "cl-some" 'some #'el-cl-map-entry)
       (install "cl-every" 'every #'el-cl-map-entry)
       (install "cl-maplist" (el-cl-list-map-entry t))
       (install "cl-mapl" (el-cl-list-map-entry nil))
       (dolist (op '(gcd lcm floor ceiling truncate round mod rem))
         (install (concatenate 'string "cl-" (string-downcase (symbol-name op)))
                  op #'el-cl-integer-entry))
       (install "cl-isqrt"
                (lambda (x)
                  (unless (and (integerp x) (>= x 0)) (el-signal "arith-error" nil))
                  (isqrt x)))
       (install "cl-signum"
                (lambda (value)
                  (let ((x (el-number-or-marker value)))
                    (cond ((integerp x) (signum x))
                          ((> x 0) 1) ((< x 0) -1) (t 0)))))
       (install "cl-list-length" (lambda (x) (list-length (el-cl-check-list x))))
       (install "cl-revappend" #'revappend #'el-cl-reverse-entry)
       (install "cl-nreconc" #'nreconc #'el-cl-reverse-entry)
       (install "cl-getf"
                (lambda (plist key &optional default)
                  (let ((tail (cdr (el-plist-member plist key))))
                    (if tail (car tail) default))))
       (install "cl--set-getf"
                (lambda (plist key value)
                  (let ((tail (cdr (el-plist-member plist key))))
                    (if tail (progn (setf (car tail) value) plist)
                        (list* key value plist))))))
      ((eq feature (el-intern "cl-seq"))
       (install "cl-endp" (lambda (x) (endp (el-cl-check-list x))))
       (el-install-cl-seq-bodies #'install)))))
