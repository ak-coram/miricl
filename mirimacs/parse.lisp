;;;; Syntax-driven parsing over the buffer's UTF-8 gap.
(in-package #:miriel)

(el-defvar (el-intern "comment-end-can-be-escaped") nil)
(el-make-variable-buffer-local (el-intern "comment-end-can-be-escaped"))

(defun el-parse-property (text)
  (and (el-text-properties text) (el-value (el-intern "parse-sexp-lookup-properties"))
       (el-intern "syntax-table")))

(defun el-parse-syntax (table property pos code &optional multibyte-symbol)
  ;; Preserve flags as well as the class. A syntax-table property may
  ;; override either a single descriptor or the whole character table.
  (let* ((override (and property (el-get-text-property pos property)))
         (entry (cond ((consp override) override)
                      ((el-syntax-table-p override) (el-char-ref override code))
                      ((and multibyte-symbol (> code 127)) (return-from el-parse-syntax 3))
                      (t (el-char-ref table code)))))
    (el-syntax-class entry)
    (or (car entry) 0)))

(defun el-comment-pair (left right start end)
  ;; Flags 1/2 start a comment, 3/4 end it. The b flag belongs to
  ;; the inner character of a delimiter, c and n to either character.
  (let ((flags (logand #xc00000 (logior left right))))
    (cond ((and end (logbitp 18 left) (logbitp 19 right))
           (logior 12 flags (logand #x200000 left)))
          ((and start (logbitp 16 left) (logbitp 17 right))
           (logior 11 flags (logand #x200000 right))))))

(defun el-comment-style (syntax)
  (let ((style (+ (if (logbitp 21 syntax) 1 0) (if (logbitp 23 syntax) 2 0))))
    (unless (zerop style) style)))

(defun el-comment-matches-p (syntax comment style)
  (and (eql style (el-comment-style syntax))
       (eq (integerp comment) (logbitp 22 syntax))))

(defun el-parse-state (from to &optional target stop-before old stop-comment)
  ;; Return the stopping position separately. Scans can reuse the same
  ;; parser for comments without moving point, even on an error path.
  (when (and target (not (integerp target))) (el-wrong-type "fixnump" target))
  (setq from (el-position from) to (el-position to))
  (when (< to from) (el-error "End position is smaller than start position"))
  (unless (<= (el-point-min) from to (el-point-max))
    (el-signal "args-out-of-range" (list *el-buffer* from to)))
  (el-list-length old)
  (el-list-length (nth 9 old))
  (dolist (open (nth 9 old))
    (unless (integerp open) (el-wrong-type "integerp" open)))
  (let* ((text (el-current-text)) (table (el-syntax-table)) (property (el-parse-property text))
         (boundary (eq stop-comment (el-intern "syntax-table")))
         (escape-end (el-value (el-intern "comment-end-can-be-escaped")))
         (pos from) (byte (el-byte-offset text (1- from)))
         (depth (if (integerp (car old)) (car old) 0)) (minimum depth)
         (string (nth 3 old)) (comment (nth 4 old)) (quoted (not (null (nth 5 old))))
         (style (nth 7 old)) (start (nth 8 old)) (opens (reverse (nth 9 old)))
         (pending (nth 10 old)) word last)
    (when (and pending (not (integerp pending))) (el-wrong-type "integerp" pending))
    (when (and string (not (integerp string))) (setq string t))
    (when (and comment (not (integerp comment))) (setq comment t))
    (loop while (< pos to) do
      (multiple-value-bind (code next) (el-scan-code text byte nil)
        (let* ((raw (el-parse-syntax table property pos code))
               (width 1) (here pos) (syntax raw)
               (can-start (or (null comment) (integerp comment))))
          ;; Resolve two-character delimiters before classifying a paren
          ;; or symbol. OLD may have stopped between the two characters.
          (unless (or string (and quoted comment escape-end))
            (let ((pair (and (= pos from) pending (> pos (el-point-min))
                             (el-comment-pair pending raw can-start comment))))
              (cond ((and pair (or (not comment) (el-comment-matches-p pair comment style)))
                     (setq syntax pair here (1- pos)))
                    ((and (< (1+ pos) to) (logtest #x50000 raw))
                     (multiple-value-bind (other after) (el-scan-code text next nil)
                       (let ((match (el-comment-pair
                                     raw (el-parse-syntax table property (1+ pos) other)
                                     can-start comment)))
                         ;; Don't consume an overlapping delimiter of a
                         ;; different style inside a nested comment.
                         (when (and match (or (not comment) (el-comment-matches-p match comment style)))
                           (when (and quoted (not comment)) (setq word nil quoted nil))
                           (setq syntax match next after width 2))))))))
          (let* ((class (logand syntax 255)) (escape (member class '(9 10)))
                 (atom-char (or escape (= class 2) (= class 3) (and word (= class 6)))))
            (when (and word (not quoted) (not atom-char))
              (setq last (when (integerp word) word) word nil))
            (when (and stop-before (not (or quoted comment string word (logbitp 20 syntax)))
                       (or atom-char (member class '(4 7 15))))
              (return))
            (incf pos width)
            (setq byte next pending (and (logtest (if (eq comment t) #x40000 #x50000) syntax)
                                         syntax))
            (cond
              ((and quoted (or (not comment) escape-end))
               (unless (or word comment string) (setq word t))
               (when comment (setq pending nil))
               (setq quoted nil))
              (comment
               (setq quoted (not (null escape)))
               (cond ((eq style (el-intern "syntax-table"))
                      (when (= class 14) (setq comment nil)))
                     ((and (member class '(11 12)) (el-comment-matches-p syntax comment style))
                      (cond ((= class 12)
                             (when (or (eq comment t) (zerop (decf comment)))
                               (setq comment nil)))
                            ((integerp comment) (incf comment)))))
               (unless comment
                 (setq style nil start nil pending nil)
                 (when boundary (return))))
              (string
               (cond ((or (and (= class 7) (eql code string))
                          (and (= class 15) (eq string t)))
                      ;; Resuming inside a string does not restore the
                      ;; previous complete expression for this level.
                      (setq last (when (and (integerp start) (>= start from)) start)
                            string nil start nil)
                      (when boundary (return)))
                     (escape (setq quoted t))))
              ((and (not word) (logbitp 20 syntax)))
              (atom-char (unless word (setq word here))
                         (when escape (setq quoted t)))
              ((= class 4)
               (push here opens)
               (setq last nil)
               (incf depth)
               (when (eql target depth) (return)))
              ((= class 5)
               (when opens (setq last (pop opens)))
               (setq minimum (min minimum (decf depth)))
               (when (eql target depth) (return)))
              ((or (= class 7) (= class 15))
               (setq start here string (if (= class 7) code t))
               (when boundary (return)))
              ((or (= class 11) (= class 14))
               (setq start here comment (if (logbitp 22 syntax) 1 t)
                     style (if (= class 14) (el-intern "syntax-table") (el-comment-style syntax)))
               (when stop-comment (return))))
            (when quoted (setq pending syntax))))))
    (when (and word (not quoted)) (setq last (when (integerp word) word)))
    (values (list depth (car opens) last string comment quoted minimum style
                  (and (or string comment) start) (nreverse opens) pending)
            pos)))

(defun el-parse-partial-sexp (from to &optional target stop-before old stop-comment)
  (multiple-value-bind (state pos) (el-parse-state from to target stop-before old stop-comment)
    (el-goto pos)
    state))

(el-primitives
 ("parse-partial-sexp" (from to &optional targetdepth stopbefore oldstate commentstop)
                       el-parse-partial-sexp))
