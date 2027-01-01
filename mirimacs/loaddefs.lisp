;;;; Run GNU's package autoload parser after saving the application.
;;;; Keep the generator and its read-only source adapter in the build VM.
(in-package #:miriel)

(defun editor-insert-library-source (file)
  (unless (and (stringp file) (gethash file *el-library-files*))
    (el-signal "file-missing" (list "Unknown library" file)))
  (multiple-value-bind (text codes) (el-read-library file)
    (unless (and text (null codes)) (error "Expected a Unicode library ~A" file))
    (el-insert text)
    (list file (length text))))

(el-register "insert-file-contents" '(file) #'editor-insert-library-source)

(let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil))
      (main (editor-expand "loaddefs.el" *editor-root*))
      (tables (make-hash-table :test 'equal)))
  (el-require (el-intern "loaddefs-gen"))
  ;; Supply define-overloadable-function before scanning CEDET. Without
  ;; its macro, the generator tries to load Semantic while generating
  ;; the very autoloads Semantic uses.
  (el-require (el-intern "mode-local"))
  ;; The backends declare autoloads through tramp--with-startup. Load the
  ;; original top-level progn which defines that macro and its declarations
  ;; before the generator scans the backends, without starting TRAMP.
  (el-library-definitions (editor-expand "net/tramp.el" *editor-root*)
                          '("tramp--startup-hook") '("progn"))
  ;; GNU loaddefs-gen tests for subdirs.el to decide which directory
  ;; components to omit. editor-enable-libraries has already added the
  ;; top-level directories to load-path. Expose that fact only in this
  ;; disposable generator so e.g. TRAMP can qualify its own autoloads.
  (setf (gethash (editor-expand "subdirs.el" *editor-root*) *el-library-files*) :data)
  ;; Prefixes belong to the main loaddefs file. Follow the Emacs build's
  ;; package-data path, including any local redirects in each source.
  (progv (mapcar #'el-intern '("autoload-compute-prefixes" "noninteractive")) (list nil t)
    (with-open-file (files "/mirimacs/autoload-inputs")
      (loop for name = (read-line files nil) while name
            for file = (editor-expand name *editor-root*)
            for base = (editor-basename file)
            for stem = (subseq base 0 (- (length base) 3)) do
        (dolist (item (reverse (el-funcall (el-intern "loaddefs-generate--parse-file") file main t)))
          (unless (equal (first item) main)
            (push (cons stem (third item)) (gethash (first item) tables)))))))
  ;; GNU orders sections by basename without extension (tramp before
  ;; tramp-adb) and preserves source order within each section.
  (with-open-file (files "/mirimacs/autoload-outputs")
    (loop for name = (read-line files nil) while name
          for forms = (gethash (editor-expand name *editor-root*) tables)
          for base = (editor-basename name)
          ;; Several CEDET packages use the same basename, loaddefs.el.
          for output = (concatenate 'string "/mirimacs/" name) do
      (unless forms (error "No autoloads generated for ~A" name))
      (ensure-directories-exist output)
      (with-open-file (out output
                           :direction :output :if-exists :supersede)
        (write-line ";;; Generated from GNU Emacs Lisp.  -*- lexical-binding: t; -*-" out)
        ;; Inline cookies are buffer substrings containing source text.
        ;; Only forms read from the following line need the Lisp printer.
        (loop for (nil . form) in (stable-sort (nreverse forms) #'string< :key #'car)
              do (write-line (if (el-string-p form) (el-string form) (print-elisp form)) out))
        (format out "(provide '~A)~%" (subseq base 0 (- (length base) 3)))))))

(in-package #:cl-user)
(values)
