;;;; The source tables are shared when both backends are loaded. Only the
;;;; requested buffer name and file identity survive the scratch files.
(in-package #:miricl-editor)

(defvar *buffers* nil)
(defvar *buffer-serial* 0)
(defvar *buffer-lock* (miricl-threads:make-lock :name "Editor buffers"))
(defvar *call-with-references* #'funcall)
(defvar *compilation-installed* nil)

(unless *compilation-installed*
  (defun source-revision (&optional buffer filename)
    ;; *GENSYM-COUNTER* can be rebound or reset by either client.
    (when buffer (check-type buffer string))
    (miricl-threads:with-lock-held (*buffer-lock*)
      (let ((revision (format nil (if buffer "editor-~D" "file-~D") (incf *buffer-serial*))))
        (when buffer
          (push (list revision (copy-seq buffer) (and filename (copy-seq filename))) *buffers*)
          (let ((tail (nthcdr 255 *buffers*))) (when tail (setf (cdr tail) nil))))
        revision)))

  (defun forget-buffer (filename)
    (miricl-threads:with-lock-held (*buffer-lock*)
      (setf *buffers* (delete filename *buffers* :key #'third :test #'equal))))

  (defun source-buffer (site)
    (let ((revision (getf site :revision)) (source (getf site :source)))
      (cond ((and (stringp revision) (eql 0 (search "editor-" revision)))
             (miricl-threads:with-lock-held (*buffer-lock*)
               (let ((entry (assoc revision *buffers* :test #'equal)))
                 (when (and entry (equal source (or (third entry) (second entry))))
                   (list :buffer (copy-seq (second entry)))))))
            ((and source (plusp (length source)) (char/= #\< (char source 0)))
             (list :file source)))))

  (defun call-with-policy (policy thunk)
    ;; Use the same private symbols as PROCLAIM, even after image restore.
    ;; Keep a request's optimization defaults local to its dynamic extent.
    (miricl-compiler::compiler-list-length policy "compilation policy")
    (let ((defaults (mapcar (lambda (name) (miricl-compiler::compiler-primitive 10 1 name))
                            '("%DEBUG-DEFAULT-LEVEL" "%SAFETY-DEFAULT-LEVEL" "%SIZE-DEFAULT-POLICY"))))
      (progv defaults (mapcar #'symbol-value defaults)
        (when policy
          (proclaim
           (cons 'optimize
                 (loop for entry in policy
                       do (unless (and (consp entry)
                                       (member (car entry) '(speed safety debug space compilation-speed))
                                       (typep (cdr entry) '(integer 0 3)))
                            (error "Invalid optimization quality ~S." entry))
                       collect (list (car entry) (cdr entry))))))
        (funcall *call-with-references* thunk))))

  (defun compile-region (string buffer position filename line column)
    (let* ((filename (and filename (namestring filename)))
           (revision (source-revision buffer filename))
           (input (format nil "/tmp/miricl-~A.lisp" revision))
           (output (compile-file-pathname input))
           (paths nil)
           (*default-pathname-defaults*
             (if filename (make-pathname :name nil :type nil :defaults (merge-pathnames filename))
                 *default-pathname-defaults*)))
      (unwind-protect
           (progn
             (ensure-directories-exist input)
             (when (or (probe-file input) (probe-file output))
               (error "Editor scratch file already exists."))
             (with-open-file (stream input :direction :output :if-exists :error)
               (push input paths)
               (write-string string stream))
             (push output paths)
             (multiple-value-bind (file warnings failure)
                 (let ((miricl-debugger:*diagnostic-context*
                         (list :path input :text string :source (or filename buffer "<editor>")
                               :revision revision
                               :start (max 0 (1- (or position 1)))
                               :line (or line 1) :column (or column 1))))
                   (compile-file input :output-file output :verbose nil :print nil))
               (declare (ignore warnings))
               (and file (not failure) (load file :verbose nil :print nil) t)))
        (dolist (path paths) (when (probe-file path) (delete-file path))))))

  (setf *compilation-installed* t))
