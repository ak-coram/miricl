;;;; Read each section independently in definition-metadata.mjs.
;;; file
;; λ
(defun bill (price &key ((:units count) 1 supplied-p))
  "Total the order."
  (if supplied-p (* price count) price))
(defun hidden-bill (price)
  (declare (optimize (debug 0)))
  price)

;;; compile
(let ((miricl-compiler:*compile-fasl-initializers* nil))
  (compile-file "/billing.lisp" :output-file "/billing.wasm" :verbose nil))

;;; check
(let ((where (miricl-debugger:definition-source 'bill)))
  (multiple-value-bind (args known) (miricl-debugger:function-signature #'bill)
    (and (equal (getf where :source) "/billing.lisp") (eql (getf where :line) 2)
         (eql (getf where :column) 1) (eql (getf where :start) 5)
         (eq (getf where :kind) :definition) (null (getf where :excerpt))
         known (equal args '(price &key ((:units count) 1 supplied-p)))
         (equal (documentation 'bill 'function) "Total the order.")
         (equal (documentation #'bill 'function) "Total the order.")
         (not (miricl-debugger:definition-source 'hidden-bill))
         (not (nth-value 1 (miricl-debugger:function-signature 'hidden-bill)))
         (= (bill 2 :units 5) 10))))

;;; load
(load "/billing.wasm")

;;; supplemental
(defmacro charge-for ((price units) &optional (currency :usd))
  "Charge in the given currency."
  (list 'list (list '* price units) currency))
(defmacro charge-line ((label . options) &optional ((price count) '(1 4294967296) present)
                       &key ((:unknown (from to)) '(0 18446744073709551616)) &aux (label #\$))
  (list 'quote (list label options price count present from to)))
(defun (setf charge) (amount account)
  "Record an amount."
  (setf (car account) amount))
(defgeneric invoice-for (order)
  (:documentation "Issue an invoice."))
(defmethod invoice-for ((order cons)) (car order))
(defclass invoice-item () ())
(defparameter *rate* 3)
(defun nothing-due () 0)
(let ()
  (declare (optimize (debug 0)))
  (defun nested-hidden (arg) arg)
  (defun nested-shown (arg) (declare (optimize (debug 1))) arg))
(defun charge-factory ()
  (declare (optimize (debug 0)))
  (defun generated-hidden (x) x)
  (defun generated-shown (x) (declare (optimize (debug 1))) x))
(charge-factory)
(defun default-due (&optional (x (error "Never evaluated"))) x)
(defmacro no-info (x)
  (declare (optimize (debug 0)))
  "No display data."
  x)

;;; verify-extra
(let* ((method (find-method #'invoice-for nil (list (find-class 'cons))))
       (where (miricl-debugger:definition-source 'charge-for))
       (args (miricl-debugger:function-signature 'charge-for)))
  (assert (equal args '((price units) &optional (currency :usd))))
  (assert (equal (miricl-debugger:function-signature 'charge-line)
                 '((label . options) &optional ((price count) '(1 4294967296) present)
                   &key ((:unknown (from to)) '(0 18446744073709551616)) &aux (label #\$))))
  (assert (equal (documentation 'charge-for 'function) "Charge in the given currency."))
  (assert (equal (documentation (macro-function 'charge-for) 'function) "Charge in the given currency."))
  (dolist (name '(nested-hidden generated-hidden))
    (assert (not (miricl-debugger:definition-source name)))
    (assert (not (nth-value 1 (miricl-debugger:function-signature name)))))
  (dolist (name '(nested-shown generated-shown))
    (assert (miricl-debugger:definition-source name))
    (assert (nth-value 1 (miricl-debugger:function-signature name))))
  (assert (equal (documentation 'no-info 'function) "No display data."))
  (assert (not (miricl-debugger:definition-source 'no-info)))
  (assert (not (nth-value 1 (miricl-debugger:function-signature 'no-info))))
  (assert (equal (miricl-debugger:function-signature '(setf charge)) '(amount account)))
  (assert (equal (documentation '(setf charge) 'function) "Record an amount."))
  (assert (equal (miricl-debugger:function-signature 'invoice-for) '(order)))
  (assert (equal (documentation 'invoice-for 'function) "Issue an invoice."))
  (assert (equal (miricl-debugger:function-signature method) '(order)))
  (assert (equal (multiple-value-list (miricl-debugger:function-signature 'nothing-due)) '(nil t)))
  (assert (equal (miricl-debugger:function-signature 'default-due)
                 '(&optional (x (error "Never evaluated")))))
  (assert (search "weak hash table" (documentation 'js:make-weak-hash-table 'function)))
  (flet ((check-doc (name type)
           (assert (plusp (length (documentation name type))) ()
                   "Missing ~A documentation for ~S" type name)))
    (dolist (package '(:miricl :miricl-js :miricl-js-ffi :miricl-threads :miricl-mop
                       :miricl-net :miricl-debugger :miricl-compiler :miricl-core :miricl-bundle))
      (do-external-symbols (name package)
        (unless (eq (symbol-package name) (find-package :cl))
          (when (fboundp name) (check-doc name 'function))
          (when (fboundp (list 'setf name)) (check-doc (list 'setf name) 'function))
          (when (boundp name) (check-doc name 'variable))
          (when (or (find-class name nil)
                    (member name '(miricl-threads:recursive-lock miricl-compiler:hir-unit)))
            (check-doc name 'type))))))
  (assert (equal (mapcar #'symbol-name (miricl-debugger:function-signature 'js:make-weak-hash-table))
                 '("&REST" "ARGUMENTS" "&KEY" "WEAKNESS" "&ALLOW-OTHER-KEYS")))
  (assert (equal (mapcar #'symbol-name (miricl-debugger:function-signature 'js:invoke))
                 '("OBJECT" "NAME" "&REST" "ARGUMENTS")))
  (assert (equal (mapcar #'symbol-name (miricl-debugger:function-signature 'js-ffi:call))
                 '("FUNCTION" "RECEIVER" "&REST" "ARGUMENTS")))
  (assert (equal (mapcar #'symbol-name (miricl-debugger:function-signature '(setf js:property)))
                 '("VALUE" "OBJECT" "NAME")))
  (assert (equal (mapcar #'symbol-name (miricl-debugger:function-signature 'miricl-core:save-image))
                 '("FILENAME" "&KEY" "TOPLEVEL")))
  (assert (equal (mapcar #'symbol-name
                   (miricl-debugger:function-signature 'miricl-threads:interrupt-thread))
                 '("THREAD" "FUNCTION" "&REST" "ARGUMENTS")))
  (assert (equal (mapcar #'symbol-name
                   (miricl-debugger:function-signature 'miricl-threads:thread-name))
                 '("OBJECT")))
  (assert (equal (mapcar #'symbol-name
                   (miricl-debugger:function-signature '(setf miricl-threads:thread-name)))
                 '("VALUE" "OBJECT")))
  (assert (equal (mapcar #'symbol-name
                   (miricl-debugger:function-signature 'miricl-debugger:function-signature))
                 '("NAME")))
  (assert (equal (multiple-value-list (miricl-debugger:function-signature 'js:available-p))
                 '(nil t)))
  (assert (equal (getf (miricl-debugger:definition-source 'js:invoke) :source)
                 "javascript-library.lisp"))
  (when (fboundp 'miricl-compiler:compile-native)
    (assert (equal (mapcar #'symbol-name
                     (miricl-debugger:function-signature 'miricl-compiler:compile-native))
                   '("LAMBDA-EXPRESSION" "&KEY" "NAME")))
    (assert (equal (getf (miricl-debugger:definition-source 'miricl-compiler:compile-native) :source)
                   "wasm-compiler.lisp")))
  (assert (getf where :line))
  (setf (char (getf where :source) 0) #\! (caar args) 'bad)
  (assert (eq 'price (caar (miricl-debugger:function-signature 'charge-for))))
  (assert (not (char= (char (getf (miricl-debugger:definition-source 'charge-for) :source) 0) #\!)))
  (dolist (name (list 'charge-for '(setf charge) 'invoice-for method (find-class 'invoice-item)))
    (assert (getf (miricl-debugger:definition-source name) :source)))
  (assert (getf (miricl-debugger:definition-source '*rate* :variable) :source))
  t)

;;; trace-and-keep
(defparameter *prior-bill* #'bill)
(trace bill)
(assert (equal (miricl-debugger:function-signature 'bill)
               (miricl-debugger:function-signature *prior-bill*)))
(assert (equal (miricl-debugger:definition-source 'bill)
               (miricl-debugger:definition-source *prior-bill*)))
(untrace bill)
;; The image's own condition readers use the initial generic dispatcher.
(let ((condition (make-condition 'js:javascript-error :value 43))
      (reader (fdefinition 'js:javascript-error-value)))
  (assert (plusp (length (with-output-to-string (*standard-output*)
                           (assert (null (disassemble reader)))))))
  (assert (eq reader (fdefinition 'js:javascript-error-value)))
  (flet ((read-trace ()
           (with-output-to-string (*trace-output*)
             (assert (= 43 (funcall (fdefinition 'js:javascript-error-value) condition))))))
    (assert (zerop (length (read-trace))))
    (unwind-protect
         (progn
           (trace js:javascript-error-value)
           (assert (plusp (length (read-trace)))))
      (untrace js:javascript-error-value))
    (assert (zerop (length (read-trace))))))
(setf (documentation 'bill 'function) nil)
(assert (null (documentation #'bill 'function)))
(assert (nth-value 1 (miricl-debugger:function-signature 'bill)))
t

;;; replace
(defun bill (order) (length order))

;;; replacement
(assert (equal (miricl-debugger:function-signature 'bill) '(order)))
(assert (eql (getf (miricl-debugger:definition-source 'bill) :revision) 17))
(assert (equal (getf (miricl-debugger:definition-source *prior-bill*) :source) "/billing.lisp"))
(fmakunbound 'bill)
(assert (not (miricl-debugger:definition-source 'bill)))
(assert (not (nth-value 1 (miricl-debugger:function-signature 'bill))))
(assert (eq 'price (car (miricl-debugger:function-signature *prior-bill*))))
t

;;; bundle
(miricl-compiler:compile-native-bundle "/billing.wasm" "/native.wasm")

;;; interpreted
(setq miricl-compiler:*compile-evaluations* :interpreted)

;;; malformed
(let* ((data (miricl-debugger::%copy-definition (cons '(x) nil)))
       (bad (list 'x)))
  (setf (cdr bad) bad)
  (dolist (item (list 42 (cons bad nil) (cons '(x x) nil)
                      (cons '(x) (cons "" #())) (cons '(x) (vector 1 2))))
    (assert (handler-case (progn (miricl-debugger::%copy-definition item) nil)
              (program-error (c) (plusp (length (princ-to-string c)))))))
  (assert (equal (car data) '(x)))
  (assert (= (bill 7) 7))
  t)

;;; signature-fixtures
(let ((bad (list '(x x) '((42)) '(x &optional (y 1 x)) '(&key ((:units :unknown)))
                 '(x . :unknown) (list '&optional (list 'x (ash 1 256))))))
  (dolist (item bad)
    (assert (handler-case (progn (miricl-debugger::%copy-definition (cons item nil)) nil)
              (program-error (c) (plusp (length (princ-to-string c)))))))
  (js:callback (lambda () (list* #'bill :unknown bad)))
  (values))

;;; verify-unknown
(and (equal (multiple-value-list (miricl-debugger:function-signature 'bill)) '(nil nil))
     (miricl-debugger:definition-source 'bill) (= (bill 9) 9))
