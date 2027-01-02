;;;; Regexp search, markers and replacement in editor buffers.
(in-package #:miriel)

(defun el-buffer-syntax-properties (base)
  ;; Only syntax and word assertions call this accessor. Plain text
  ;; searches must not force syntax-propertize or disturb match data.
  (let ((property (el-parse-property (el-current-text))))
    (when property
      (lambda (i) (el-parse-property-at property (+ i 1 base))))))

(defun el-buffer-match (data &optional (base 0))
  (when (and data (not (el-value (el-intern-literal "inhibit-changing-match-data"))))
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
    ;; search.c uses literal byte conversion for a trivial regexp on
    ;; unibyte text. looking-at and genuine regexp operators instead
    ;; match the eight-bit charset, distinct from Latin-1.
    (unless (or (el-value (el-intern-literal "enable-multibyte-characters"))
                (el-value (el-intern-literal "search-spaces-regexp")))
      (let ((program (el-regexp-parse regexp)))
        (when (every #'integerp program)
          (return-from el-regexp-search
            (el-literal-search (if (= (length program) (length regexp)) regexp
                                   (el-concat-characters (list program) t))
                               bound noerror count direction)))))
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
  (if source (el-subseq source start end) (el-buffer-value start end)))

(defun el-expand-replacement (input source sub)
  ;; Accumulate slices in their original representation. A backreference
  ;; can include an eight-bit character or an Emacs-specific code.
  (let* ((unibyte (and (not source) (not (el-value (el-intern "enable-multibyte-characters")))))
         (text (if unibyte (el-buffer-input input) input))
         (slash (el-array-element text (char-code #\\)))
         (from 0) pieces)
    (flet ((invalid () (el-error "Invalid backslash in replacement text"))
           (emit (start end)
             (when (< start end)
               (let ((part (el-subseq text start end (not source))))
                 ;; In a unibyte buffer, search.c emits each literal via
                 ;; CHAR_STRING but copies matched bytes unchanged.
                 (push (if unibyte (miricl-utf8:encode part) part) pieces)))))
      (loop for index = (position slash text :start from) while index do
        (when (= (1+ index) (length text)) (invalid))
        (let* ((code (el-string-code text (1+ index)))
               (escape (if (< code 128) (code-char code) (invalid))))
          (emit from index)
          (setq from (+ index 2))
          (cond ((char= escape #\\) (emit index (1+ index)))
                ((and source (char= escape #\?)) (emit index from))
                ((or (char= escape #\&) (char<= #\1 escape #\9))
                 (let ((reg (if (char= escape #\&) sub (digit-char-p escape))))
                   ;; Only the string path accepts an out-of-range group.
                   (unless (or source (nthcdr (* 2 reg) *el-match-data*)) (invalid))
                   (multiple-value-bind (a b) (el-replacement-bounds reg source)
                     (when a (push (el-replacement-slice source a b) pieces)))))
                (t (invalid)))))
      (if (zerop from) input
          (progn (emit from (length text)) (el-concat-sequences (nreverse pieces)))))))

(defun el-replacement-case (old)
  ;; Follow search.c's case action with the selected syntax and case
  ;; tables, including case-symbols-as-words for symbol constituents.
  (let ((syntax (el-syntax-table)) (symbols (el-value (el-intern "case-symbols-as-words")))
        (initial t) (capitals t) upper lower multiple)
    (loop for i below (length old) for code = (el-multibyte-code old i)
          for kind = (el-case-class code)
          for class = (el-syntax-class (el-char-ref syntax code)) do
      (when (and initial (not (eq kind :upper))) (setq capitals nil))
      (when (and (not initial) kind) (setq multiple t))
      (case kind (:upper (setq upper t)) (:lower (setq lower t)))
      (setq initial (not (or (= class 2) (and symbols (= class 3))))))
    (cond ((and (not lower) (or multiple (and capitals upper))) :up)
          ((and capitals multiple) :initials))))

(defun el-adjust-search-registers (data start end new-end)
  ;; Start positions stay before an insertion, end positions move after it.
  (let ((delta (- new-end end)))
    (loop for pair on data by #'cddr for a = (first pair) for b = (second pair)
          when a do
            (when (> a start) (setf (first pair) (if (>= a end) (+ a delta) start)))
            (cond ((>= b end) (setf (second pair) (+ b delta)))
                  ((> b start) (setf (second pair) start))))))

(defun el-replace-buffer-match (start end text action)
  (let ((data *el-match-data*) (buffer *el-match-buffer*) newpoint)
    ;; Update registers before after-change-functions observe the
    ;; replacement. As in search.c, case conversion is a separate edit.
    (el-replace-region start end text nil nil nil
      (lambda (a b new)
        (el-adjust-search-registers data a b new)
        (setq *el-match-data* data *el-match-buffer* buffer start a newpoint new)))
    (when action (el-case-span start newpoint action))
    (el-goto newpoint))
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
      (let* ((action (unless fixedcase (el-replacement-case (el-replacement-slice string start end))))
             (text (if literal replacement (el-expand-replacement replacement string sub))))
        (if string
            (el-concat (el-subseq string 0 start)
                       (if action (el-convert-case text action) text)
                       (el-subseq string end))
            (el-replace-buffer-match start end text action))))))
