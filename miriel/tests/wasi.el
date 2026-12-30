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
(load "/tests/lowering.el")
(miriel-test-sum 10)
(require 'eieio)
(defclass wasi-demo () ((x :initform 9)))
(list 'slot (oref (wasi-demo) x))
