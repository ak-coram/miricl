;;; Terminal input.  Run each complete line or multiline form interactively.
(list (miriel-build-target) (miriel-host-kind) (miriel-wasi-p) (js-available-p))
(miriel-target-case (:node (js-global "process"))
                    (:wasi 'standalone-wasi))
;; Reject the whole line without evaluating the first form.
(setq should-not-run 1) 2
(list 'bound (boundp 'should-not-run))
20
30
(* 6
   7)
(error "recover here")
;; A comment does not shift history.
(list * ** ***)
(list "árvíz" "\"quoted\"" "a\\b" "🍓")
(seq-map #'1+ [3 4])
(pcase 42 (42 'matched) (_ 'miss))
(let ((h (make-hash-table)))
  (puthash 'x 7 h)
  (list (hash-table-weakness h) (gethash 'x (copy-hash-table h))))
(condition-case nil (make-hash-table :weakness 'key) (error 'unavailable))
;; Documentation must survive without weak tables, including on closures
;; whose computed docstring and body read a binding at different times.
(let ((n 4))
  (let ((add (lambda (x &optional y) "Add to N." (+ n x (or y 0))))
        (get (lambda () (:documentation (format "N=%d" n)) n)))
    (setq n 8)
    (list (documentation add t) (func-arity add) (funcall add 2)
          (documentation get t) (funcall get) (eval 'n (aref get 2)))))
(load "/tests/lowering.el")
(miriel-test-sum 10)
(setq after-load-alist
      (list (list 'eieio (lambda () (setq wasi-hook (eval '(let ((x 41)) (1+ x))))))))
(require 'eieio)
(list 'after-load wasi-hook)
(defclass wasi-demo () ((x :initform 9)))
(list 'slot (oref (wasi-demo) x))
