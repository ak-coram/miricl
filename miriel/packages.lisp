;;;; Keep guest symbols separate from the implementation and COMMON-LISP.
(defpackage #:miriel-symbols (:use))
(defpackage #:miriel
  (:use #:cl)
  (:export #:eval-source #:eval-form #:read-elisp #:print-elisp
           #:el-intern #:el-function #:el-funcall #:elisp-error
           #:source-lexical-p))
(in-package #:miriel)

(defun source-lexical-p (text &optional default)
  "Read only the first line's lexical-binding cookie, after an optional #! line."
  (let* ((size (length text))
         (start (if (and (>= size 2) (string= text "#!" :end1 2))
                    (let ((nl (position #\Newline text))) (if nl (1+ nl) size))
                    0))
         (end (or (position #\Newline text :start start) size))
         (open (and (< start end) (char= (char text start) #\;)
                    (search "-*-" text :start2 start :end2 end))))
    (when open
      (let ((limit (or (search "-*-" text :start2 (+ open 3) :end2 end) end)))
        (flet ((field (a b) (string-trim '(#\Space #\Tab #\Return) (subseq text a b))))
          (loop for a = (+ open 3) then (1+ b) while (< a limit)
                for b = (or (position #\; text :start a :end limit) limit)
                for colon = (position #\: text :start a :end b)
                when (and colon (equal (field a colon) "lexical-binding"))
                  do (return-from source-lexical-p (not (equal (field (1+ colon) b) "nil")))))))
    default))
