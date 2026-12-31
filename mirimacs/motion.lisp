;;;; Indentation, word motion and literal search share a character scan of the gap.
(in-package #:miriel)

(defun el-scan-code (text byte backward)
  ;; BYTE is a logical offset at a character boundary. Callers test the
  ;; direction's limit before reading. No character straddles the gap.
  (let* ((gap (el-text-byte-gap text))
         (skip (if (if backward (> byte gap) (>= byte gap)) (el-space-at-gap text) 0))
         (data (el-text-data text)) (index (+ byte skip)))
    (when backward
      (decf index)
      (loop while (<= #x80 (aref data index) #xbf) do (decf index)))
    (let ((lead (aref data index)))
      (if (< lead #x80)
          (values lead (if backward (1- byte) (1+ byte)))
          (let* ((n (el-multibyte-width lead))
                 (code (logand lead (ash #x7f (- n)))))
            (loop for i from 1 below n
                  do (setf code (+ (ash code 6) (logand #x3f (aref data (+ index i))))))
            (values (if (< lead #xc2) (+ code #x3fff80) code)
                    (if backward (- byte n) (+ byte n))))))))

(def-el "current-indentation" ()
  (let* ((text (el-current-text)) (line (el-current-line))
         (start (el-line-bound line nil))
         (byte (if (el-buffer-restriction *el-buffer*) (el-byte-offset text (1- start))
               (el-line-offset text line t)))
         (width (editor-tab-width)) (column 0) (boundary start) hidden)
    (loop for pos from start below (el-point-max) do
      (when (= pos boundary)
        ;; Invisible runs can include newlines.  As in indent.c, scan
        ;; the underlying characters when an ellipsis is specified.
        (setq hidden (eq (el-invisible-p pos) t)
              boundary (el-char-property-change pos nil nil)))
      (multiple-value-bind (code next) (el-scan-code text byte nil)
        (setq byte next)
        (unless hidden
          (cond ((= code 32) (incf column))
                ((= code 9) (incf column (- width (mod column width))))
                ((and (> code 127)
                      (if (editor-variable "enable-multibyte-characters")
                          (el-regexp-category-p (el-char-ref (el-check-category-table nil) code) 32)
                          (= code 160)))
                 (incf column))
                (t (return))))))
    column))

(el-defvar (el-intern "ctl-arrow") t)
(el-make-variable-buffer-local (el-intern "ctl-arrow"))

(defun editor-character-width (code table tab control)
  ;; CHARACTER_WIDTH in GNU Emacs's buffer.h.
  (cond ((<= 32 code 126) 1)
        ((= code 9) tab)
        ((= code 10) 0)
        ((< code 128) control)
        (t (let ((width (el-char-ref table code)))
             ;; sanitize_char_width maps invalid widths to 1000.
             (if (typep width '(integer 0 1000)) width 1000)))))

(defun editor-composition-width (components relative)
  ;; Static compositions stack glyphs. Rules encode one reference
  ;; point on the composite and another on the next glyph (composite.c).
  (let ((table (editor-variable "char-width-table"))
        (control (if (editor-variable "ctl-arrow") 2 4)))
    (flet ((width (code) (editor-character-width (el-check-char-code code) table 1 control)))
      (if relative
          (loop for code across components maximize (width code) into w finally (return (or w 0)))
          (let ((left 0) (right (width (aref components 0))))
            (loop for i from 1 below (ceiling (length components) 2) by 2
                  for rule = (logand (aref components i) #xff)
                  for w = (width (aref components (1+ i)))
                  for x = (+ left (/ (- (* (mod (floor rule 12) 3) (- right left)) (* (mod rule 3) w)) 2.0d0))
                  do (setq left (min left x) right (max right (+ x w))))
            (ceiling (- right left)))))))

(defun editor-display-table ()
  (loop for name in '("buffer-display-table" "standard-display-table")
        for table = (editor-variable name)
        when (and (el-char-table-p table) (eq (el-char-table-purpose table) (el-intern "display-table"))
                  (= (length (el-char-table-extras table)) 18))
          return table))

(defun editor-display-width (code display table tab control)
  (let ((replacement (and display (el-char-ref display code))))
    (if (el-character-vector-p replacement)
        ;; A display glyph packs its face above the 22 character bits
        ;; or uses (CHAR . FACE-ID). FACE_ID_BITS is 20 in dispextern.h.
        (loop for glyph across replacement
              for c = (cond ((typep glyph '(unsigned-byte 42)) (logand glyph #x3fffff))
                            ((and (consp glyph) (typep (car glyph) '(unsigned-byte 22))
                                  (typep (cdr glyph) '(unsigned-byte 20))) (car glyph)))
              when c sum (editor-character-width c table tab control))
        (editor-character-width code table tab control))))

(defun editor-char-width (char)
  (editor-display-width (el-check-char-code char) (editor-display-table)
                        (editor-variable "char-width-table") (editor-tab-width)
                        (if (editor-variable "ctl-arrow") 2 4)))

(el-primitives ("char-width" (char) editor-char-width))

(def-el "string-width" (string &optional from to)
  (multiple-value-bind (start end) (el-string-bounds string from to)
    (let ((display (editor-display-table)) (table (editor-variable "char-width-table"))
          (tab (editor-tab-width)) (control (if (editor-variable "ctl-arrow") 2 4))
          (runs (el-string-runs string)) (width 0))
      (loop while (< start end) do
        (let* ((composition (and runs (el-static-composition start end string t)))
               (stop (if composition (min end (second composition)) end))
               (columns (and composition (<= start (first composition)) (sixth composition))))
          (loop for i from start below (if columns (first composition) stop)
                do (incf width (editor-display-width (el-string-code string i) display table tab control)))
          (when columns (incf width columns))
          (setq start stop)))
      width)))

(defun el-column-alignment (pos column end)
  ;; A specified space replaces the whole display run. As in indent.c
  ;; check_display_width, only :relative-width and :align-to accept floats.
  (flet ((width-from (value start)
           (when (and (realp value) (<= start value (+ start #x7fffffff)))
             (- (if (integerp value) value (floor (+ value 0.5d0))) start)))
         (first-width ()
           ;; MULTIBYTE_BYTES_WIDTH counts glyphs in a display vector.
           (let* ((code (el-char-at pos)) (table (editor-display-table))
                  (glyphs (and table (el-char-ref table code))))
             (if (el-character-vector-p glyphs)
                 (min 1000 (length glyphs))
                 (editor-character-width code (editor-variable "char-width-table")
                                         (editor-tab-width) (if (editor-variable "ctl-arrow") 2 4))))))
    (let* ((display (el-intern "display"))
           (pair (el-get-char-property pos display nil nil t))
           (spec (car pair)) (overlay (cdr pair)))
      (when (and (consp spec) (el-eq (car spec) (el-intern "space")))
        (let* ((props (cdr spec))
               (absolute (el-plist-get props (el-intern ":width")))
               (relative (el-plist-get props (el-intern ":relative-width")))
               (width (or (and (integerp absolute) (width-from absolute 0))
                          (width-from relative 0)
                          (width-from (el-plist-get props (el-intern ":align-to")) column))))
          (when width
            ;; GNU scales the selected width after rounding.
            (when (and relative (editor-variable "enable-multibyte-characters"))
              (setq width (* width (first-width))))
            (values (+ column width)
                    (if overlay (min end (el-marker-position (el-overlay-rear overlay)))
                        (el-property-change pos nil end nil display)))))))))

(defun el-scan-column (end &optional goal (line (el-current-line)))
  ;; Return the column and position reached, the tab containing GOAL
  ;; if any, and the last glyph's starting column. Hidden text is
  ;; skipped even after reaching GOAL, before placing the cursor.
  ;; A display query can measure another row without changing point.
  (let* ((text (el-current-text))
         (pos (el-line-bound line nil))
         (byte (if (el-buffer-restriction *el-buffer*) (el-byte-offset text (1- pos))
                   (el-line-offset text line t)))
         (width (editor-tab-width)) (arrow (editor-variable "ctl-arrow"))
         (selective (eq t (editor-variable "selective-display")))
         (properties (or (el-text-properties text) (some #'el-marker-owner (el-text-markers text))))
         (boundary (if properties pos end)) (column 0) hidden alignment tab before)
    ;; Ordinary column queries can measure the whole prefix in one call.
    (when (and (null goal) (not properties) arrow (not selective))
      (return-from el-scan-column
        (values (truncate (editor-cells (el-buffer-substring pos end) width)) end)))
    (loop while (< pos end) do
      (when (= pos boundary)
        (setq hidden (eq (el-invisible-p pos) t))
        (multiple-value-setq (alignment boundary)
          (unless hidden (el-column-alignment pos column end)))
        (unless alignment (setq boundary (el-char-property-change pos end nil))))
      (when (and (not hidden) goal (>= column goal)) (return))
      (multiple-value-bind (code next) (el-scan-code text byte nil)
        (unless hidden
          (setq before column)
          (cond (alignment (setq column alignment))
                ((or (= code 10) (and selective (= code 13))) (return))
                ((= code 9) (incf column (- width (mod column width))))
                ((<= 32 code 126) (incf column))
                ((< code 128) (incf column (if arrow 2 4)))
                (t (incf column (truncate (editor-cells (string (code-char (el-display-code code))) width)))))
          (when (and (= code 9) goal (> column goal)) (setq tab pos)))
        (if alignment
            (setq pos boundary byte (el-byte-offset text (1- pos)))
            (setq pos (1+ pos) byte next))))
    (values column pos tab before)))

(def-el "move-to-column" (column &optional force)
  (unless (and (typep column 'fixnum) (>= column 0)) (el-wrong-type "wholenump" column))
  (multiple-value-bind (reached pos tab before) (el-scan-column (el-point-max) column)
    (el-goto pos)
    (cond ((and force tab)
           (el-goto tab)
           ;; Re-indent to the original end column. A tab with a display
           ;; property need not have ended at an ordinary tab stop.
           (el-insert-char 32 (- column before))
           (let ((target (el-point)))
             (el-delete-char 1)
             (editor-indent-from column reached)
             (el-goto target))
           column)
          ((and (eq force t) (< reached column)) (editor-indent-from reached column))
          (t reached))))

(el-defvar (el-intern "find-word-boundary-function-table") (el-make-char-table nil))

(defun el-custom-word-boundary (code pos backward)
  ;; POS has crossed one word character.  Like scan_words in syntax.c,
  ;; pass its position to the handler and keep that one-character step
  ;; if the handler doesn't return a usable boundary.
  (let ((fn (el-char-ref (editor-variable "find-word-boundary-function-table") code)))
    (when (and fn (el-fboundp fn))
      (let* ((buffer *el-buffer*) (text (el-current-text)) (tick (el-text-chars-tick text))
             (start (el-point-min)) (end (el-point-max))
             (other (el-funcall fn (if backward pos (1- pos)) (if backward start end))))
        (unless (and (eq buffer *el-buffer*) (eq text (el-current-text))
                     (= tick (el-text-chars-tick text))
                     (= start (el-point-min)) (= end (el-point-max)))
          (el-error "Buffer changed during word boundary search"))
        (if (and (typep other 'fixnum) (if backward (<= start other pos) (<= pos other end)))
            other pos)))))

(defun el-scan-words (count)
  (unless (typep count 'fixnum) (el-wrong-type "fixnump" count))
  (let* ((text (el-current-text)) (pos (el-point)) (byte (el-byte-offset text (1- pos)))
         (backward (minusp count)) (step (if backward -1 1))
         (limit (if backward (el-point-min) (el-point-max)))
         (left (abs count)) (table (el-syntax-table)) (property (el-parse-property text))
         (escapes (el-value (el-intern "words-include-escapes"))) previous)
    (loop while (and (plusp left) (/= pos limit)) do
      (multiple-value-bind (code next) (el-scan-code text byte backward)
        (let* ((syntax (el-parse-syntax table property (if backward (1- pos) pos) code))
               (class (logand 255 syntax))
               (word (or (= class 2) (and escapes (or (= class 9) (= class 10))))))
          ;; Use the same script and category boundaries as regexp
          ;; searches. The category pairs are ordered even going back.
          (when (and previous
                     (or (not word)
                         (if backward (el-regexp-word-break code previous table)
                             (el-regexp-word-break previous code table))))
            (when (zerop (decf left)) (return))
            (setq previous nil))
          (incf pos step)
          (let ((boundary (and word (not previous) (el-custom-word-boundary code pos backward))))
            (if boundary
                (progn
                  (setq pos boundary)
                  (when (or (zerop (decf left)) (= pos limit)) (return))
                  ;; A callback may also have changed the syntax for later words.
                  (setq byte (el-byte-offset text (1- pos))
                        table (el-syntax-table) property (el-parse-property text)
                        escapes (editor-variable "words-include-escapes")))
                (setq previous (and word code) byte next))))))
    (values pos (or (zerop left) (and (= left 1) previous t)))))

(def-el "forward-word" (&optional count)
  (multiple-value-bind (pos complete) (el-scan-words (or count 1))
    (let ((target (el-constrain-to-field pos (el-point))))
      (el-goto target)
      (and complete (= target pos)))))

(defun el-case-word (count action)
  ;; The higher bound follows any expansions, also for negative counts.
  (let ((end (el-scan-words count)))
    (el-goto (el-case-span (el-point) end action)))
  nil)

(def-el "upcase-word" (arg) (el-case-word arg :up))
(def-el "downcase-word" (arg) (el-case-word arg :down))
(def-el "capitalize-word" (arg) (el-case-word arg :capitalize))

(defun el-search-pattern (string backward fold)
  ;; Knuth-Morris-Pratt prefixes keep repeated partial matches linear,
  ;; including when the candidate spans the gap or multiple lines.
  (let* ((n (length string)) (codes (make-array n))
         (prefix (make-array n :initial-element 0)) (matched 0))
    (dotimes (i n)
      (let ((code (el-string-code string (if backward (- n i 1) i))))
        (setf (aref codes i) (el-search-code code fold))))
    (loop for i from 1 below n for code = (aref codes i) do
      (loop while (and (plusp matched) (/= code (aref codes matched)))
            do (setf matched (aref prefix (1- matched))))
      (when (= code (aref codes matched)) (incf matched))
      (setf (aref prefix i) matched))
    (values codes prefix)))

(defun el-record-match (pos size backward)
  (unless (el-value (el-intern "inhibit-changing-match-data"))
    (setf *el-match-buffer* *el-buffer*
          *el-match-data* (if backward (list pos (+ pos size)) (list (- pos size) pos)))))

(defun el-literal-search (string bound noerror count direction)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (when (and count (not (integerp count))) (el-wrong-type "fixnump" count))
  (let* ((pos (el-point)) (n (* direction (or count 1))) (left (abs n))
         (backward (not (plusp n))) (step (if backward -1 1))
         (limit (cond (bound (el-position bound)) (backward (el-point-min)) (t (el-point-max))))
         (size (length string)) (fold (el-value (el-intern "case-fold-search"))))
    (when (if backward (> limit pos) (< limit pos))
      (el-error "Invalid search bound (wrong side of point)"))
    (setf limit (el-clip-position limit))
    (when (or (zerop size) (zerop left))
      (el-record-match pos 0 backward)
      (return-from el-literal-search pos))
    (when (<= size (abs (- limit pos)))
      (multiple-value-bind (codes prefix) (el-search-pattern (el-buffer-input string) backward fold)
        (let* ((text (el-current-text)) (byte (el-byte-offset text (1- pos))) (matched 0))
          (loop until (= pos limit) do
            (multiple-value-bind (value next) (el-scan-code text byte backward)
              (let ((code (el-search-code value fold)))
                (setf byte next)
                (incf pos step)
                (loop while (and (plusp matched) (/= code (aref codes matched)))
                      do (setf matched (aref prefix (1- matched))))
                (when (= code (aref codes matched))
                  (when (= size (incf matched))
                    (el-record-match pos size backward)
                    (when (zerop (decf left))
                      (return-from el-literal-search (el-goto pos)))
                    ;; Subsequent occurrences may not overlap the previous one.
                    (setf matched 0)))))))))
    (cond ((null noerror) (el-signal "search-failed" (list string)))
          ((not (eq noerror t)) (el-goto limit)))
    nil))

(el-put (el-intern "search-failed") (el-intern "error-conditions")
        (list (el-intern "search-failed") (el-intern "error")))
(def-el "search-forward" (string &optional bound noerror count)
  (el-literal-search string bound noerror count 1))
(def-el "search-backward" (string &optional bound noerror count)
  (el-literal-search string bound noerror count -1))
