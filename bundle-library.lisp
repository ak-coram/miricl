;;;; ASDF builds run inside the same interpreter as application code. No browser
;;;; or JavaScript is involved in creating the portable FASL compilation units.
(in-package :miricl-bundle)

(defun asdf-call (name &rest arguments)
  (apply (fdefinition (or (find-symbol name "ASDF") (error "Unknown ASDF operation: ~A" name))) arguments))

(defun asdf-artifact ()
  ;; A symlink beside the application can be outside a WASI preopen even
  ;; though the same artifact is accessible through the images/ preopen.
  (find-if (lambda (path) (ignore-errors (probe-file path)))
    '("miricl-asdf.wasm" "runtime/miricl-asdf.wasm" "images/miricl-asdf.wasm")))

(defun initialize ()
  "Load ASDF if necessary and load the project’s systems.lisp when present."
  (unless (find-package "ASDF")
    (let ((source (asdf-artifact)))
      (unless source (error "MIRICL-ASDF.WASM not found; place the ASDF artifact beside the application or in runtime/."))
      (load source)))
  (when (probe-file "systems.lisp") (load "systems.lisp"))
  (values))

(defvar *resident-graphs* (list nil))

(defun initialize-graph (path)
  (let ((answer (miricl::%%filesystem 12 path nil)))
    (when (or (null answer) (stringp answer))
      (error "JavaScript bundle ~S failed. ~A" path answer))))

(defun restore-graphs ()
  (dolist (entry (reverse (car *resident-graphs*)))
    ;; A development graph came from a live provider. Mount the saved copy
    ;; only on restart so edits on disk remain visible to ASDF until then.
    (when (cdr entry)
      (miricl::%%filesystem 11 (car entry) (cdr entry))
      (setf (cdr entry) nil))
    (initialize-graph (car entry))))

(defun install-resource (name contents javascript)
  "Mount the relative resource in the VM without writing to a host directory."
  (unless (and (stringp name) (plusp (length name))
               (not (find-if (lambda (c) (find c ":\\*?")) name))
               (loop for start = 0 then (1+ end) for end = (position #\/ name :start start)
                     never (member (subseq name start end) '("" "." "..") :test #'equal)
                     while end)
               (stringp contents) (every (lambda (ch) (< (char-code ch) 256)) contents))
    (error "Invalid bundled resource ~S." name))
  (let ((path (copy-seq name)))
    (miricl::%%filesystem 11 path (copy-seq contents))
    (when javascript
      (initialize-graph path)
      (pushnew (list path) (car *resident-graphs*) :key #'car :test #'equal)))
  (values))

(defun resource-bytes (source)
  (with-open-file (in source :element-type '(unsigned-byte 8))
    (let* ((size (file-length in))
           (bytes (make-array size :element-type '(unsigned-byte 8))))
      (unless (= size (read-sequence bytes in)) (error "Truncated resource ~A." source))
      (map 'string #'code-char bytes))))

(defun load-js-file (name source)
  "Initialize the prepared JavaScript graph in SOURCE and retain its bytes under NAME for bundling."
  (let ((bytes (resource-bytes source)))
    (initialize-graph (miricl::%source-path source))
    (pushnew (cons name bytes) (car *resident-graphs*) :key #'car :test #'equal))
  (values))

(defun resource-initializer (name source &optional javascript)
  (miricl::%fasl-hir-initializer
    (list 'install-resource name (resource-bytes source) javascript)))

(defun package-files (input output files)
  "Prepend ordered resource initializers to an application FASL."
  (ensure-directories-exist output)
  (with-open-file (out output :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dolist (byte '(0 97 115 109 1 0 0 0)) (write-byte byte out))
    (dolist (file files)
      (let* ((miricl::%fasl-records (make-array 32 :adjustable t :fill-pointer 0))
             (miricl::%fasl-seen (make-hash-table :test 'eq))
             (root (miricl::%fasl-dump (apply #'resource-initializer file))))
        (miricl-compiler::write-indexed-unit out (list root) (coerce miricl::%fasl-records 'simple-vector)
          :metadata (list :miricl-ir (first file) (list (list root '(1 :effect nil t nil) nil nil))))))
    (when input
      (with-open-file (in input :element-type '(unsigned-byte 8))
        (miricl::%fasl-read-header in)
        (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
          (loop for count = (read-sequence buffer in) while (plusp count)
                do (write-sequence buffer out :end count))))))
  output)

(defun dump-system (system &key output (save t))
  "Compile SYSTEM and its dependencies into one FASL. SAVE publishes OUTPUT to
 the terminal host; use NIL to retain it only in the interpreter filesystem.
 Load-time forms retain ordinary ASDF behavior; no entry point is called."
  (initialize)
  (let* ((name (asdf-call "COERCE-NAME" system))
         (slash (position #\/ name))
         (definition (concatenate 'string (subseq name 0 slash) ".asd")))
    (when (probe-file definition) (asdf-call "LOAD-ASD" (truename definition)))
    (let* ((component (asdf-call "FIND-SYSTEM" name))
           (operation (asdf-call "MAKE-OPERATION"
                        (if (funcall (find-symbol "BUNDLE-FILES" "MIRICL-ASDF") component)
                            (find-symbol "BUNDLE-OP" "MIRICL-ASDF")
                            (find-symbol "MONOLITHIC-COMPILE-BUNDLE-OP" "ASDF")))))
      (asdf-call "OPERATE" operation component)
      (let* ((bundle (first (asdf-call "OUTPUT-FILES" operation component)))
             (target (or output bundle)))
        (unless (equal (namestring (merge-pathnames target)) (namestring (merge-pathnames bundle)))
          (ensure-directories-exist target)
          (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
            (with-open-file (in bundle :element-type '(unsigned-byte 8))
              (with-open-file (out target :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
                (loop for count = (read-sequence buffer in) while (plusp count)
                      do (write-sequence buffer out :end count))))))
        (when save (miricl::%%filesystem 7 (miricl::%source-path target) nil))
        (pathname target)))))
