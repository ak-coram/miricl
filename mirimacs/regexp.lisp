;;;; Regexp search, markers and replacement in editor buffers.
(in-package #:miriel)

(defun el-buffer-syntax-properties (base)
  (when (el-text-properties (el-current-text))
    (lambda (i) (el-get-text-property (+ i 1 base) (el-intern "syntax-table")))))

(defun el-buffer-match (data &optional (base 0))
  (when (and data (not (el-value (el-intern "inhibit-changing-match-data"))))
    (setq *el-match-buffer* *el-buffer*
          *el-match-data* (mapcar (lambda (x) (and x (+ 1 base x))) data))))

(defun el-looking-at (regexp inhibit-modify longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (let ((point (1- (el-point))))
    (multiple-value-bind (s base) (el-search-buffer-string point (1- (el-point-max)))
      (let* ((pos (- point base))
             (data (el-match-string-indices regexp s pos t pos (length s) pos longest (el-buffer-syntax-properties base))))
        (unless inhibit-modify (el-buffer-match data base))
        (not (null data))))))

(def-el "looking-at" (regexp &optional inhibit-modify)
  (el-looking-at regexp inhibit-modify nil))
(def-el "posix-looking-at" (regexp &optional inhibit-modify)
  (el-looking-at regexp inhibit-modify t))

(defun el-regexp-search (regexp bound noerror count direction longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (when (and count (not (integerp count))) (el-wrong-type "fixnump" count))
  (let* ((n (* (or count 1) direction)) (backward (not (plusp n)))
         (limit (cond (bound (el-position bound)) (backward (el-point-min)) (t (el-point-max))))
         (point (1- (el-point))))
    (when (if backward (> limit (el-point)) (< limit (el-point)))
      (el-error "Invalid search bound (wrong side of point)"))
    (setq limit (1- (el-clip-position limit)))
    (when (zerop n)
      (el-buffer-match (list point point))
      (return-from el-regexp-search (1+ point)))
    ;; Point remains at its original position for \= through all COUNT
    ;; iterations. Only the search cursor and the match registers advance.
    (multiple-value-bind (string base) (el-search-buffer-string (min point limit) (max point limit))
      (let* ((origin (- point base)) (pos origin) (edge (- limit base)))
        (loop repeat (abs n) do
          (let ((data (el-match-string-indices regexp string pos backward
                                               (if backward edge pos) (if backward pos edge)
                                               origin longest (el-buffer-syntax-properties base))))
            (unless data
              (cond ((null noerror) (el-signal "search-failed" (list regexp)))
                    ((not (eq noerror t)) (el-goto (1+ limit))))
              (return-from el-regexp-search nil))
            (el-buffer-match data base)
            (let ((next (if backward (first data) (second data))))
              (when (= pos next) (return))
              (setq pos next))))
        (el-goto (+ 1 base pos))))))

(def-el "re-search-forward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count 1 nil))
(def-el "re-search-backward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count -1 nil))
(def-el "posix-search-forward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count 1 t))
(def-el "posix-search-backward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count -1 t))

(defun el-reseat-markers (list)
  (dolist (item list)
    (when (and item (not (integerp item)) (el-marker-p item))
      (el-set-marker item nil))))

(def-el "match-data" (&optional integers reuse reseat)
  (el-list-length reuse)
  (when reseat (el-reseat-markers reuse))
  (let ((data (if (and *el-match-buffer* (not integers))
                  (loop for item in *el-match-data* collect
                    (and item (el-set-marker (make-el-marker) item *el-match-buffer*)))
                  (copy-list *el-match-data*))))
    (when (and integers *el-match-buffer*)
      (setq data (nconc data (list *el-match-buffer*))))
    (el-return-match-data data reuse)))

(defun el-match-marker-position (item)
  (unless (el-marker-p item) (el-wrong-type "integer-or-marker-p" item))
  (values (or (el-marker-position item) 0) (el-marker-buffer item)))

(def-el "set-match-data" (list &optional reseat)
  (el-store-match-data list #'el-buffer-p #'el-match-marker-position)
  (when reseat (el-reseat-markers list))
  nil)

;;; replace-match is also the replacement engine for subr.el's
;;; replace-regexp-in-string. Match offsets are already character offsets.
(defun el-replacement-bounds (index source)
  (let* ((pair (nthcdr (* 2 index) *el-match-data*))
         (start (first pair)) (end (second pair)))
    (when start
      (unless (if source (<= 0 start end (length source)) (<= (el-point-min) start end (el-point-max)))
        (el-signal "args-out-of-range" (list start end)))
      (values start end))))

(defun el-replacement-slice (source start end)
  (if source (subseq source start end) (el-buffer-substring start end)))

(defun el-expand-replacement (text source sub)
  (with-output-to-string (out)
    (flet ((invalid () (el-error "Invalid backslash in replacement text")))
      (loop for i from 0 below (length text) for c = (char text i) do
        (if (char/= c #\\) (write-char c out)
            (progn
              (when (= (incf i) (length text)) (invalid))
              (let ((escape (char text i)))
                (cond ((char= escape #\\) (write-char escape out))
                      ((char= escape #\?) (write-string "\\?" out))
                      ((or (char= escape #\&) (char<= #\1 escape #\9))
                       (multiple-value-bind (a b)
                           (el-replacement-bounds
                            (if (char= escape #\&) sub (digit-char-p escape)) source)
                         (when a (write-string (el-replacement-slice source a b) out))))
                      (t (invalid))))))))))

(defun el-replacement-case (old new)
  ;; Preserve the interior case of capitalized words in the replacement.
  (let ((initial t) (capitals t) upper lower multiple)
    (loop for c across old do
      (when (and initial (not (upper-case-p c))) (setq capitals nil))
      (when (and (not initial) (both-case-p c)) (setq multiple t))
      (when (upper-case-p c) (setq upper t))
      (when (lower-case-p c) (setq lower t))
      (setq initial (not (el-word-class (char-code c)))))
    (cond ((and (not lower) (or multiple (and capitals upper))) (string-upcase new))
          ((and capitals multiple)
           (setq initial t)
           (map 'string (lambda (c)
                          (prog1 (if initial (char-upcase c) c)
                            (setq initial (not (el-word-class (char-code c))))))
                new))
          (t new))))

(defun el-replace-buffer-match (start end text)
  (let ((data *el-match-data*) (buffer *el-match-buffer*) (delta (- (length text) (- end start))))
    (el-check-writable)
    (el-goto start)
    (when (< start end) (el-delete-region start end))
    (when (plusp (length text)) (el-insert text))
    ;; Start positions stay before an insertion, end positions move after it.
    (loop for pair on data by #'cddr for a = (first pair) for b = (second pair)
          when a do
            (when (> a start) (setf (first pair) (if (>= a end) (+ a delta) start)))
            (cond ((>= b end) (setf (second pair) (+ b delta)))
                  ((> b start) (setf (second pair) start))))
    (setq *el-match-data* data *el-match-buffer* buffer))
  nil)

(def-el "replace-match" (replacement &optional fixedcase literal string subexp)
  (unless (el-string-p replacement) (el-wrong-type "stringp" replacement))
  (when (and string (not (el-string-p string))) (el-wrong-type "stringp" string))
  (unless *el-match-data* (el-error "No match to replace"))
  (let ((sub (or subexp 0)))
    (unless (integerp sub) (el-wrong-type "integerp" sub))
    (unless (<= 0 sub (1- (truncate (length *el-match-data*) 2)))
      (el-signal "args-out-of-range" (list sub 0 (1- (truncate (length *el-match-data*) 2)))))
    (multiple-value-bind (start end) (el-replacement-bounds sub string)
      (unless start (el-signal "error" (list "replace-match subexpression does not exist" sub)))
      (if (and string literal fixedcase (or (el-wide-string-p string) (el-wide-string-p replacement)))
          (el-concat (subseq string 0 start) replacement (subseq string end))
          (el-replace-text string replacement sub start end fixedcase literal)))))

(defun el-replace-text (string replacement sub start end fixedcase literal)
  (let ((source (and string (el-string string))) (text (el-string replacement)))
    (unless (or literal (not (find #\\ text)))
      (setq text (el-expand-replacement text source sub)))
    (unless fixedcase
      (setq text (el-replacement-case (el-replacement-slice source start end) text)))
    (if source
        (let ((result (concatenate 'string (subseq source 0 start) text (subseq source end))))
          (if (and (or (el-byte-string-p string) (el-byte-string-p replacement))
                   (or (el-byte-string-p string) (every (lambda (c) (< (char-code c) 128)) source))
                   (or (el-byte-string-p replacement) (every (lambda (c) (< (char-code c) 128)) replacement)))
              (map '(vector (unsigned-byte 8)) #'char-code result)
              result))
        (el-replace-buffer-match start end text))))
