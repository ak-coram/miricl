;;;; Build only. Read the pinned GNU property descriptions and expand the
;;;; sparse table constructors before running loadup.el on either target.
(in-package #:miriel)

(defvar *unicode-files* nil)

(defun unicode-emit (file &rest forms)
  (when (member file *unicode-files* :test #'equal) (error "Duplicate Unicode library ~A" file))
  (with-open-file (out (concatenate 'string "/mirimacs/" file)
                       :direction :output :if-exists :supersede)
    (write-line ";;; Generated from GNU Emacs admin/unidata.  -*- lexical-binding: t; -*-" out)
    (write-line ";; See DEPENDENCY-LICENSES.txt for the Unicode license." out)
    (dolist (form forms)
      (write-line (print-elisp (el-macroexpand-1 form)) out)))
  (push file *unicode-files*))

(defun unicode-rows (file &optional idna)
  (with-open-file (in (concatenate 'string "/mirimacs/admin/unidata/" file ".txt"))
    (loop with space = '(#\Space #\Tab #\Return)
          for line = (read-line in nil)
          for end = (and line (or (position #\# line) (length line)))
          for semi = (and line (position #\; line :end end))
          while line
          ;; unidata-gen-idna-mapping matches a space before and after
          ;; the first semicolon. Preserve that selection in GNU 31.1.
          when (and (position-if-not (lambda (c) (member c space)) line :end end)
                    (or (not idna)
                        (and semi (plusp semi) (< (1+ semi) end)
                             (char= (char line (1- semi)) #\Space)
                             (char= (char line (1+ semi)) #\Space))))
          collect (loop for i = 0 then (1+ j)
                        for j = (position #\; line :start i :end end)
                        collect (string-trim space (subseq line i (or j end)))
                        while j))))

(defun unicode-words (string)
  (loop with space = '(#\Space #\Tab)
        for start = 0 then (1+ end)
        for i = (position-if-not (lambda (c) (member c space)) string :start start)
        for end = (and i (position-if (lambda (c) (member c space)) string :start i))
        while i
        collect (subseq string i end)
        while end))

(defun unicode-code (text)
  (unless (and (plusp (length text)) (every (lambda (c) (digit-char-p c 16)) text))
    (error "Invalid Unicode code point ~S" text))
  (let ((code (parse-integer text :radix 16)))
    (when (> code #x10ffff) (error "Out of range Unicode code point ~S" text))
    code))

(defun unicode-characters (text)
  (map 'string (lambda (word) (code-char (unicode-code word))) (unicode-words text)))

(defun unicode-data ()
  (let ((rows (unicode-rows "UnicodeData")) (previous -1) first prior)
    (dolist (row rows)
      (unless (and (= (length row) 15) (plusp (length (second row))))
        (error "Malformed UnicodeData record ~S" row))
      (let ((code (unicode-code (car row))) (name (second row)))
        (when (<= code previous) (error "Out of order UnicodeData record ~S" row))
        (setf previous code (car row) code)
        (cond (first
               (unless (and (equal name (concatenate 'string first ", Last>"))
                            (equal (cddr row) (cddr prior)))
                 (error "Mismatched UnicodeData range ~S" row))
               (setq first nil))
              ((search ", First>" name)
               (setq first (subseq name 0 (search ", First>" name)) prior row))
              ((search ", Last>" name) (error "Unexpected UnicodeData range end ~S" row)))))
    (when first (error "Unclosed Unicode range ~A" first))
    rows))

(defun unicode-definitions ()
  (let ((source (el-source-text "/mirimacs/admin/unidata/unidata-gen.el"))
        (definitions (make-hash-table)) (offset 0))
    (loop
      (multiple-value-bind (form end eof) (read-elisp source offset)
        (when eof (return definitions))
        (when (or (el-guest-form-p form "defconst") (el-guest-form-p form "defun")
                  (el-guest-form-p form "defsubst"))
          (setf (gethash (second form) definitions) form))
        (setq offset end)))))

(defun unicode-number (text)
  (let ((slash (position #\/ text)))
    (if slash (/ (float (parse-integer text :end slash) 1d0)
                 (parse-integer text :start (1+ slash)))
        (parse-integer text))))

(defun unicode-indexed (records spec)
  ;; Match the GNU value vector, including the reserved nil entry.
  ;; Apply bidi block defaults before explicit character overrides.
  (let* ((field (second spec)) (default (sixth spec))
         (initial (if (consp default) (car default) default))
         (blocks (and (consp default) (cdr default)))
         (symbols (eq (third spec) (el-intern "unidata-gen-table-symbol")))
         (values (list nil)) (indices (make-hash-table))
         (numeric (eq (first spec) (el-intern "numeric-value")))
         ranges)
    (labels ((index (value)
               (or (gethash value indices)
                   (prog1 (setf (gethash value indices) (hash-table-count indices))
                     (push value values)))))
      (setf (gethash nil indices) 0)
      (mapc #'index (seventh spec))
      (let ((base (index initial)))
        (loop for tail on records for row = (car tail)
              for start = (car row) for text = (nth field row)
              for end = (if (search ", First>" (second row)) (first (second tail)) start)
              unless (or (zerop (length text)) (search ", Last>" (second row))) do
          (let ((value (index (if symbols (el-intern text) (unicode-number text)))))
            (when (or (/= value base)
                      (some (lambda (block) (and (<= (first block) end) (<= start (second block))))
                            blocks))
              (if (and ranges (= (second (car ranges)) (1- start)) (= value (third (car ranges))))
                  (setf (second (car ranges)) end)
                  (push (list start end value) ranges)))))
        (list (el-intern "mirimacs--unicode-property") (first spec) base
              (list 0 (if numeric 2 1) (fifth spec) (coerce (nreverse values) 'vector))
              (append (loop for (a b name) in blocks
                            collect (cons (cons a b) (or (gethash name indices)
                                                         (error "Unknown bidi class ~S" name))))
                      (loop for (a b value) in (nreverse ranges)
                            collect (cons (if (= a b) a (cons a b)) value))))))))

(defun unicode-direct (rows spec)
  (let* ((name (first spec)) (field (second spec))
         (decompose (eq name (el-intern "decomposition")))
         (special (eq (third spec) (el-intern "unidata-gen-table-special-casing")))
         (slots (cond (decompose (list (el-intern "unidata-get-decomposition")
                                       (el-intern "unidata-put-decomposition") (fifth spec)))
                      ((not special) (list nil 0 (fifth spec))))))
    (list (el-intern "mirimacs--unicode-property") name nil slots
          (cond
            (special
             ;; The last field is empty for unconditional mappings.
             ;; Single characters are already in the simple case tables.
             (loop for row in rows
                   when (and (= (length row) 5) (equal (fifth row) ""))
                   append (let ((text (unicode-characters (nth (1+ field) row))))
                            (unless (= (length text) 1)
                              (list (cons (unicode-code (first row)) text))))))
            ((not (integerp field))
             (loop for (code other) in rows collect (cons (unicode-code code) (unicode-code other))))
            (t
             (loop for row in rows for text = (nth field row)
                   unless (equal text "")
                   collect (cons (car row)
                                 (if decompose
                                     (loop for part in (unicode-words text)
                                           collect (if (and (char= (char part 0) #\<)
                                                            (char= (char part (1- (length part))) #\>))
                                                       (el-intern (subseq part 1 (1- (length part))))
                                                       (unicode-code part)))
                                     (unicode-code text)))))))))

(defun unicode-library (definitions file records special brackets)
  (let (forms)
    (flet ((include-definition (name)
             (let* ((sym (if (stringp name) (el-intern name) name))
                    (form (gethash sym definitions)))
               (unless form (error "Missing GNU Unicode definition ~A" name))
               (push form forms))))
      (dolist (spec (cdr file))
        (let ((name (first spec)) (generator (third spec)) (describer (fifth spec)))
          (when (and describer (not (eq describer (el-intern "string"))))
            (include-definition describer))
          (cond
            ((eq name (el-intern "name"))
             (mapc #'include-definition '("unidata-decode-word" "unidata-name-jamo-name-table"
                                          "unidata-get-name" "unidata-put-name"))
             (push (list (el-intern "mirimacs--unicode-names")
                         (loop for row in records for old = (nth 10 row) for comment = (nth 11 row)
                               collect (list* (first row) (second row)
                                              (cond ((plusp (length comment))
                                                     (list (unless (equal old "") old) comment))
                                                    ((plusp (length old)) (list old))))))
                   forms))
            ((eq name (el-intern "bracket-type"))
             (let ((pairs (loop for (code other type) in brackets
                                unless (member type '("o" "c") :test #'equal)
                                  do (error "Invalid bracket type ~S" type)
                                collect (list (unicode-code code) type))))
               (push (unicode-indexed pairs (list* name 1 (cddr spec))) forms)))
            ((member generator (mapcar #'el-intern '("unidata-gen-table-symbol"
                                                     "unidata-gen-table-integer"
                                                     "unidata-gen-table-numeric")))
             (push (unicode-indexed records spec) forms))
            (t
             (when (eq name (el-intern "decomposition"))
               (mapc #'include-definition '("unidata-decode-word" "unidata-get-decomposition"
                                            "unidata-put-decomposition")))
             (push (unicode-direct
                    (cond ((eq name (el-intern "paired-bracket")) brackets)
                          ((eq name (el-intern "mirroring")) (unicode-rows "BidiMirroring"))
                          ((eq generator (el-intern "unidata-gen-table-special-casing")) special)
                          (t records))
                    spec) forms))))))
    (apply #'unicode-emit (car file) (nreverse forms))))

(defun unicode-properties ()
  (let* ((definitions (unicode-definitions))
         (catalog (third (gethash (el-intern "unidata-file-alist") definitions)))
         (records (unicode-data)) (special (unicode-rows "SpecialCasing"))
         (brackets (unicode-rows "BidiBrackets")) declarations)
    (unless (and (el-guest-form-p catalog "quote") (second catalog))
      (error "Missing GNU Unicode property catalog"))
    (dolist (file (second catalog))
      (let ((names (member (car file) '("uni-old-name.el" "uni-comment.el") :test #'equal)))
        (unless names (unicode-library definitions file records special brackets))
        (dolist (spec (cdr file))
          (push (list (el-intern "define-char-code-property")
                      (list (el-intern "quote") (first spec))
                      (if names "uni-name.el" (car file)) (fourth spec))
                declarations))))
    (push (list (el-intern "provide") (list (el-intern "quote") (el-intern "charprop"))) declarations)
    (apply #'unicode-emit "charprop.el" (nreverse declarations))))

(defun unicode-range (field)
  (let* ((dots (search ".." field))
         (start (unicode-code (if dots (subseq field 0 dots) field)))
         (end (if dots (unicode-code (subseq field (+ dots 2))) start)))
    (when (> start end) (error "Invalid Unicode range ~A" field))
    (if (= start end) start (cons start end))))

(defun unicode-idna-row (row)
  (destructuring-bind (codes status &optional mapping flag) row
    (unless (and (member status '("valid" "ignored" "disallowed" "mapped" "deviation")
                         :test #'string=)
                 (or (null flag) (member flag '("" "NV8" "XV8") :test #'string=)))
      (error "Invalid IDNA mapping for ~A" codes))
    (list (unicode-range codes)
          (cond ((plusp (length flag)) (el-intern flag))
                ((string= status "mapped")
                 (unless (plusp (length mapping)) (error "Empty IDNA mapping for ~A" codes))
                 (unicode-characters mapping))
                (t (el-intern status))))))

(defun unicode-script-name (name)
  (unless (and (plusp (length name))
               (loop for c across name always
                 (or (char<= #\a c #\z) (char<= #\A c #\Z) (char= c #\_))))
    (error "Invalid Unicode script ~S" name))
  (el-intern (substitute #\- #\_ (string-downcase name))))

(defun unicode-script-tables ()
  (let ((aliases (make-hash-table :test 'equal))
        (scripts (make-hash-table :test 'equal))
        (order nil))
    (loop for (property short name) in (unicode-rows "PropertyValueAliases")
          when (string= property "sc") do (setf (gethash short aliases) (unicode-script-name name)))
    (loop for (codes name) in (unicode-rows "Scripts") do
      (unless (gethash name scripts) (push name order))
      (push (unicode-range codes) (gethash name scripts)))
    (let ((primary
            (loop for name in (nreverse order)
                  collect (list (list (unicode-script-name name)) (nreverse (gethash name scripts)))))
          (extensions
            (loop for (codes names) in (unicode-rows "ScriptExtensions")
                  for range = (unicode-range codes)
                  collect (list* (if (consp range) (car range) range)
                                 (if (consp range) (cdr range) range)
                                 (loop for name in (unicode-words names)
                                       collect (or (gethash name aliases)
                                                   (error "Unknown Unicode script ~A" name)))))))
      (unicode-emit "uni-scripts.el" (list (el-intern "mirimacs--unicode-scripts") primary extensions)))))

(defun unicode-text-tables ()
  (let ((table (make-hash-table :test 'eql)))
    (loop for (from to) in (unicode-rows "confusables") do
      (unless (plusp (length to)) (error "Empty confusable mapping for ~A" from))
      (setf (gethash (unicode-code from) table) (unicode-characters to)))
    (unicode-emit "uni-confusable.el" (list (el-intern "mirimacs--unicode-confusable") table)))
  ;; GNU 31.1 requires a space before the first semicolon in IDNA data.
  (unicode-emit "idna-mapping.el"
                (list (el-intern "mirimacs--unicode-idna")
                      (mapcar #'unicode-idna-row (unicode-rows "IdnaMappingTable" t))))
  (unicode-script-tables))

(let ((*unicode-files* nil) (*el-evaluation-mode* :hir))
  (eval-source (el-source-text "/mirimacs/unicode.el") :file "/mirimacs/unicode.el")
  (unicode-properties)
  (unicode-text-tables)
  (with-open-file (out "/mirimacs/unicode-files" :direction :output :if-exists :supersede)
    (dolist (file (nreverse *unicode-files*)) (write-line file out))))

(in-package #:cl-user)
(values)
