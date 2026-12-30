;;;; Generate the input method index before saving the editor.
(in-package #:miriel)

;; Follow quail-update-leim-list-file without visiting the files in
;; buffers.  Read the declarations, including those inside conditionals,
;; with the normal reader.  Do not evaluate the translation rules.
(flet ((scan (path out)
         (let* ((basename (editor-basename path))
                (library (concatenate 'string "quail/" (subseq basename 0 (- (length basename) 3)))))
           (multiple-value-bind (source codes) (el-read-library path)
             (let ((*el-source-codes* (and codes (cons source codes))) (cursor 0))
               (loop for index = (search "(quail-define-package" source :start2 cursor)
                     while index do
                 (setq cursor (1+ index))
                 (when (loop for i downfrom (1- index) to 0 for c = (char source i)
                             when (char= c #\Newline) return t
                             unless (member c '(#\Space #\Tab)) return nil
                             finally (return t))
                   (multiple-value-bind (form next) (read-elisp source index)
                     (setq cursor next)
                     (unless (and (el-guest-form-p form "quail-define-package")
                                  (el-string-p (second form)) (el-string-p (third form))
                                  (el-string-p (sixth form)))
                       (error "Malformed Quail package in ~A" path))
                     (let* ((doc (sixth form))
                            (line (subseq doc 0 (position (if (stringp doc) #\Newline 10) doc))))
                       (write-line (print-elisp (list (el-intern "register-input-method")
                                                      (second form) (third form)
                                                      (el-quote (el-intern "quail-use-package"))
                                                      (fourth form) line library)) out))))))))))
  (let* ((prefix (editor-expand "leim/quail/" *editor-root*))
         (files (loop for path being the hash-keys of *el-library-files*
                      when (and (el-completion-prefix-p prefix path)
                                (string= ".el" path :start2 (- (length path) 3)))
                        collect path)))
    (unless files (error "No Quail libraries"))
    (with-open-file (out "/mirimacs/leim-list.el" :direction :output :if-exists :supersede)
      (write-string (editor-variable "leim-list-header") out)
      (dolist (path (sort files #'string<)) (scan path out))
      ;; The leim/Makefile.in rule appends the remaining registrations
      ;; and restores the local variables marked with an inc comment.
      (with-open-file (in "/mirimacs/leim-ext.el")
        (loop for line = (read-line in nil) while line do
          (when (plusp (length line))
            (if (char/= (char line 0) #\;)
                (write-line line out)
                (let ((i (position-if-not (lambda (c) (char= c #\;)) line)))
                  (when (and i (eql (search "inc " line :start2 i) i))
                    (write-string line out :end i)
                    (write-line line out :start (+ i 3))))))))))
  (delete-file "/mirimacs/leim-ext.el"))

(in-package #:cl-user)
(values)
