;;;; Submissions used by source-locations.mjs. Each section starts at 1:1.
;;; native
(and (fboundp 'miricl-compiler:compile-native)
     (miricl-compiler::compiler-primitive 21 nil)
     t)

;;; portable
(setq miricl-compiler:*compile-evaluations* :interpreted)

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
  (+ 5 qty))

;;; old-error
(funcall *old-invoice* "five")

;;; unrelated
(car 7)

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
(defun ordinary-price (qty)
  (+ #|ordinary-U88c|# qty 1))
(ordinary-price (no-price 4))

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
  (incf *initialized*))

;;; hir-validation
(let* ((wire (miricl-compiler::compiler-primitive 43 #'located-initializer))
       (info (svref (svref (svref wire 1) 0) 6))
       (table (svref info 3))
       (records (svref table 1))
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
         (reject table 1 (subseq records 1))
         (reject first 4 -1)
         (reject first 7 (make-string 241 :initial-element #\x))
         (reject first 11 table)
         (reject records 0 records)
         (zerop *initialized*)
         ;; The exported program and both installations own distinct data.
         (progn (setf (svref first 4) -1) t)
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
           (first (svref (svref table 1) 0))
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
             (reject (svref debug 1) id (length code))
             (reject table 0 (1+ (svref table 0)))
             (reject table 1 (subseq (svref table 1) 1))
             (reject first 3 (1+ (svref first 4)))
             (= *initialized* 2) (= (funcall execute initializer) 3)
             ;; A second submission of the same, now mutated, descriptor
             ;; must be checked afresh without running its initializer.
             (reject first 3 (1+ (svref first 4)))
             (= *initialized* 3) (= (funcall execute initializer) 4))))))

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

;;; capture
(progn (js:callback #'invoice) (values))

;;; file
(defmacro pair-cost (x) (list '+ x x))
(defun file-price (x)
  (declare (optimize (debug 2)))
  (1+ (pair-cost x)))

;;; compile
(compile-file "/price.lisp" :output-file "/price-hir.wasm" :verbose nil :block-compile nil)

;;; compact
(compile-file "/price.lisp" :output-file "/price-compact.wasm" :verbose nil :compact t)

;;; block
(compile-file "/price.lisp" :output-file "/price-block.wasm" :verbose nil :block-compile t)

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
