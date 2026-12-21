(defmacro double-count (x) (list '+ x x))
(defun invoice (qty)
  (declare (optimize (debug 2)))
  (1+ (double-count qty)))

;; Evaluate the whole input first. Find DOUBLE-COUNT in the listing.
;; DEBUG 2 keeps its location so a later call can point back to line 4.
(disassemble #'invoice)
(invoice 5)

;; Then select just (invoice "five") in this comment and evaluate it.
;; Follow the location in the report. Try (invoice 5) again for 11.
