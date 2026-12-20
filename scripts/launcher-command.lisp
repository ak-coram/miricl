;; Keep forms and file names as data until their turn. An earlier option
;; can change the package, readtable or macros used by a later one.
(progn
  (js:define-import miricl::cli-count ("miriclCommand" "actionCount") () :i32)
  (js:define-import miricl::cli-kind ("miriclCommand" "kind") (:i32) :string)
  (js:define-import miricl::cli-value ("miriclCommand" "value") (:i32) :string)
  ;; Bare runtime images can evaluate forms without ASDF.
  (let ((uiop (find-package "UIOP/IMAGE")))
    (progv (when uiop
             (list (find-symbol "*COMMAND-ARGV*" uiop)
                   (find-symbol "*COMMAND-LINE-ARGUMENTS*" uiop)))
           (when uiop
             (let ((argv (loop for i below (funcall (find-symbol "COMMAND-ARGC" uiop))
                               collect (funcall (find-symbol "COMMAND-ARG" uiop) i))))
               (list (list* (first argv) "--" (rest argv)) (rest argv))))
      (dotimes (index (miricl::cli-count))
        (let ((kind (miricl::cli-kind index))
              (value (miricl::cli-value index)))
          (cond
            ((string= kind "eval")
             (with-input-from-string (input value)
               (let ((form (read input)) (end (gensym)))
                 (unless (eq end (read input nil end))
                   (error "--eval expects exactly one form."))
                 (eval form))))
            ((string= kind "load") (load value))
            ((member kind '("stdin" "script") :test #'string=)
             (flet ((run (input)
                      (if (and (eql (read-char input nil) #\#)
                               (eql (read-char input nil) #\!))
                          (read-line input nil)
                          (file-position input 0))
                      (load input :verbose nil :print nil)))
               (if (string= kind "stdin")
                   (with-input-from-string (input value) (run input))
                   (with-open-file (input value) (run input)))))
            (t (error "Unknown command action ~S." kind)))))))
  (values))
