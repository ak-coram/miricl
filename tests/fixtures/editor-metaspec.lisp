;;;; Host-only malformed inputs, independent of the authenticated corpus.
(load (merge-pathnames "../../editor/metaspec.lisp" *load-truename*))
(in-package #:miricl-metaspec)

(defvar *read-evaluated* nil)
(let* ((prefix "(:METASPEC (:VERSION \"1.0.17\" :ORIGIN \"https://codeberg.org/dlowe/metaspectre\") ")
       (valid (concatenate 'string prefix "(:CHAPTER NIL \"#.(...) is text\"))")))
  (dolist (bad (list "#.(SETF *READ-EVALUATED* T)" "#1=(:CHAPTER NIL #1#)"
                     (make-string 128 :initial-element #\()
                     "(:METASPEC (:VERSION \"invalid\"))"
                     (concatenate 'string prefix "(:CHAPTER (:ODD)))")
                     (concatenate 'string prefix "(:CHAPTER NIL 1))")
                     (concatenate 'string prefix "(:CHAPTER NIL (:COM NIL)))")
                     (concatenate 'string prefix "(:CHAPTER NIL (:SECREF NIL \"bad\")))")
                     (concatenate 'string valid " NIL")
                     (subseq valid 0 (1- (length valid)))))
    (assert (handler-case (progn (parse-metaspec bad) nil)
              (error (condition) (plusp (length (princ-to-string condition)))))))
  (assert (not *read-evaluated*))
  (assert (eq :metaspec (car (parse-metaspec valid)))))
