;;;; JSON values and keyword arguments shared by readers and writers.
(in-package #:miriel)

(defun el-json-options (args parsing)
  (when (oddp (el-list-length args)) (el-wrong-type "plistp" args))
  (let ((null (el-intern ":null")) (false (el-intern ":false"))
        (object (el-intern "hash-table")) (array (el-intern "array")))
    ;; Check even shadowed arguments. As with other keyword lists the
    ;; first occurrence wins, including an explicit nil representation.
    (loop for tail on (reverse args) by #'cddr
          for value = (car tail) for key = (el-remove-pos (cadr tail)) do
      (cond ((eq key (el-intern ":null-object")) (setq null value))
            ((eq key (el-intern ":false-object")) (setq false value))
            ((and parsing (eq key (el-intern ":object-type")))
             (let ((choices (mapcar #'el-intern '("hash-table" "alist" "plist"))))
               (unless (member value choices :test #'el-eq) (el-wrong-choice choices value))
               (setq object (el-remove-pos value))))
            ((and parsing (eq key (el-intern ":array-type")))
             (let ((choices (mapcar #'el-intern '("array" "list"))))
               (unless (member value choices :test #'el-eq) (el-wrong-choice choices value))
               (setq array (el-remove-pos value))))
            (t (el-wrong-choice
                (mapcar #'el-intern
                        (if parsing '(":object-type" ":array-type" ":null-object" ":false-object")
                            '(":null-object" ":false-object")))
                value))))
    (values null false object array)))

(defun el-json-write-string (string out)
  (write-char #\" out)
  (loop with data = (el-string-data string)
        for i below (length data) for code = (el-multibyte-code data i) do
    (case code
      (34 (write-string "\\\"" out))
      (92 (write-string "\\\\" out))
      (8 (write-string "\\b" out))
      (9 (write-string "\\t" out))
      (10 (write-string "\\n" out))
      (12 (write-string "\\f" out))
      (13 (write-string "\\r" out))
      (otherwise
       (cond ((< code 32) (format out "\\u~4,'0X" code))
             ((el-nonscalar-p code) (el-wrong-type "json-value-p" string))
             (t (write-char (code-char code) out))))))
  (write-char #\" out))

(defun el-json-fields (object)
  (let (fields)
    (if (hash-table-p object)
        (el-maphash (lambda (k v)
                      (unless (el-string-p k) (el-wrong-type "stringp" k))
                      (push (cons k v) fields))
                    object)
        (let ((alist (consp (car object))) (seen (make-hash-table :test 'eq)))
          (el-list-length object)
          (loop while object do
            (let* ((item (pop object))
                   (pair (if alist item object)))
              (unless (consp pair) (el-wrong-type "consp" pair))
              (let ((key (el-check-symbol (if alist (car pair) item)))
                    (value (if alist (cdr pair) (pop object))))
                ;; ASSQ compares the symbols themselves, even for
                ;; uninterned keys which have the same spelling.
                (unless (gethash key seen)
                  (setf (gethash key seen) t)
                  (let ((name (el-symbol-spelling key)))
                    (when (and (not alist) (> (length name) 1) (= (el-string-code name 0) 58))
                      (setq name (subseq name 1)))
                    (push (cons name value) fields))))))))
    (nreverse fields)))

(defun el-json-write (value out null false)
  ;; A frame holds a container and its next index or remaining fields.
  ;; Track only the active path so sharing a completed subtree is valid.
  (let ((active (make-hash-table :test 'eq)) (stack nil))
    (loop
      (let ((first nil))
        (cond ((el-eq value null) (write-string "null" out))
              ((el-eq value false) (write-string "false" out))
              ((el-eq value t) (write-string "true" out))
              ((el-eq value nil) (write-string "{}" out))
              ((integerp value) (format out "~D" value))
              ((floatp value)
               (when (or (el-infinite-p value) (el-nan-p value))
                 (el-signal "error" (list "JSON does not allow Inf or NaN" value)))
               (el-print-float value out))
              ((el-string-p value) (el-json-write-string value out))
              ((or (el-vector-p value) (consp value) (hash-table-p value))
               (when (gethash value active) (el-wrong-type "json-value-p" value))
               (setf (gethash value active) t)
               (setq first t)
               (let ((array (el-vector-p value)))
                 (write-char (if array #\[ #\{) out)
                 (push (cons value (if array 0 (el-json-fields value))) stack)))
              (t (el-wrong-type "json-value-p" value)))
        (loop
          (unless stack (return-from el-json-write nil))
          (let* ((frame (car stack)) (parent (car frame)) (cursor (cdr frame))
                 (array (integerp cursor)))
            (cond ((if array (= cursor (length parent)) (null cursor))
                   (write-char (if array #\] #\}) out)
                   (remhash parent active)
                   (pop stack)
                   (setq first nil))
                  (t
                   (unless first (write-char #\, out))
                   (if array
                       (progn (setq value (aref parent cursor)) (incf (cdr frame)))
                       (let ((pair (pop (cdr frame))))
                         (el-json-write-string (car pair) out)
                         (write-char #\: out)
                         (setq value (cdr pair))))
                   (return)))))))))

(defun el-json-text (object args)
  (multiple-value-bind (null false) (el-json-options args nil)
    (with-output-to-string (out)
      (el-json-write object out null false))))

(def-el "json-serialize" (object &rest args)
  (el-utf8-encode (el-json-text object args)))
