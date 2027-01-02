;;;; Character tables and the primitive side of the upstream Mule declarations.
(in-package #:miriel)

(setq *el-buffer-cases*
      (lambda (new)
        (if new (setf (el-buffer-cases *el-buffer*) new) (el-buffer-cases *el-buffer*))))

;; Initial tables for international/characters.el. The Lisp fills these
;; from the available character sets and generated Unicode property files.
(let ((auto (el-make-char-table (el-intern "auto-fill-chars")))
      (width (el-make-char-table nil 1))
      (printable (el-make-char-table nil)))
  (el-char-set auto 32 t)
  (el-char-set auto 10 t)
  (el-set-char-range width '(128 . 159) 4)
  (el-set-char-range width '(#x3fff80 . #x3fffff) 4)
  (el-set-char-range printable '(32 . 126) t)
  (el-set-char-range printable '(160 . #x3fff7f) t)
  (el-defvar (el-intern "char-width-table") width)
  (el-defvar (el-intern "auto-fill-chars") auto)
  (el-defvar (el-intern "printable-chars") printable)
  (el-defvar (el-intern "ambiguous-width-chars") (el-make-char-table nil)))
;; Lisp populates the composition and display metadata. Shaping and
;; fallback font selection remain the responsibility of each display.
(let ((purpose (el-intern "glyphless-char-display")))
  (el-put purpose (el-intern "char-table-extra-slots") 1)
  (let ((table (el-make-char-table purpose)))
    (setf (aref (el-char-table-extras table) 0) (el-intern "empty-box"))
    (el-defvar purpose table)))
(dolist (name '("special-mirror-table" "composition-function-table"))
  (el-defvar (el-intern name) (el-make-char-table nil)))
(el-defvar (el-intern "auto-composition-mode") t)
(el-defvar (el-intern "auto-composition-function") nil)
;; The display keeps no separate shaped glyph cache. Discard its
;; viewport so the next update delivers the complete visible text.
(def-el "clear-composition-cache" () (el-reset-viewport))

(defun el-character-vector-p (value)
  (and (vectorp value) (not (el-string-p value)) (not (bit-vector-p value))))

(defun el-string-bounds (string start end)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (when (and start (not (integerp start))) (el-wrong-type "integerp" start))
  (when (and end (not (integerp end))) (el-wrong-type "integerp" end))
  (let* ((size (length string))
         (from (cond ((null start) 0) ((minusp start) (+ size start)) (t start)))
         (to (cond ((null end) size) ((minusp end) (+ size end)) (t end))))
    (unless (<= 0 from to size)
      (el-signal "args-out-of-range" (list string start end)))
    (values from to)))

(defun el-compose-text (start end components function string)
  ;; A fresh identity distinguishes adjacent compositions.  Keep the
  ;; original length so edits to part of a run invalidate its composition.
  (el-change-properties start end
                        (list (el-intern "composition") (cons (cons (- end start) components) function))
                        string :add))

(def-el "compose-string-internal" (string start end &optional components function)
  (multiple-value-bind (from to) (el-string-bounds string start end)
    (el-compose-text from to components function string))
  string)

(def-el "compose-region-internal" (start end &optional components function)
  (multiple-value-bind (from to) (el-region-bounds start end)
    (unless (or (listp components) (typep components 'fixnum)
                (el-string-p components) (el-character-vector-p components))
      (el-wrong-type "vectorp" components))
    (el-compose-text from to components function nil))
  nil)

(defun el-composition-components (from to string components)
  ;; composite.el decodes rules in place in the returned vector.
  (cond ((null components)
         (values (map 'vector #'identity
                      (el-sequence (if string (subseq string from to) (el-buffer-value from to)))) t))
        ((typep components 'fixnum) (values (vector components) t))
        ((el-string-p components) (values (map 'vector #'identity (el-sequence components)) t))
        (t (let ((vec (map 'vector #'identity (el-sequence components))))
             (when (and (oddp (length vec)) (every #'integerp vec))
               (values vec nil))))))

(defun el-static-composition (pos limit string detail)
  (let* ((low (if string 0 (el-point-min))) (high (if string (length string) (el-point-max)))
         (key (el-intern "composition")))
    (unless (<= low pos high) (el-signal "args-out-of-range" (list (or string *el-buffer*) pos)))
    (unless (and (< pos high) (el-get-text-property pos key string))
      (unless (and limit (>= limit 0) (/= pos limit)) (return-from el-static-composition nil))
      (setq limit (min high (max low limit)))
      (cond ((< pos limit)
             (setq pos (el-property-change pos string limit nil key))
             (when (>= pos limit) (return-from el-static-composition nil)))
            ((> pos limit)
             (unless (el-get-text-property (1- pos) key string)
               (setq pos (el-property-change pos string limit t key)))
             (when (<= pos limit) (return-from el-static-composition nil))
             (decf pos))
            (t (return-from el-static-composition nil))))
    (let* ((prop (el-get-text-property pos key string))
           (from (el-property-change (1+ pos) string low t key))
           (to (el-property-change pos string high nil key))
           (entry (and (consp prop) (car prop)))
           (components (and (consp entry) (cdr entry)))
           (valid (and (consp entry) (eql (car entry) (- to from))
                       (or (listp components) (typep components 'fixnum)
                           (el-string-p components) (el-character-vector-p components)))))
      (if (and detail valid)
          (multiple-value-bind (vec relative) (el-composition-components from to string components)
            (if vec (list from to vec relative (cdr prop) (editor-composition-width vec relative))
                (list from to)))
          (list from to valid)))))

;; composite.el shapes these terminal glyphs and assigns cluster boundaries.
;; As with clear-composition-cache, there is no display-side glyph cache.
(def-el "composition-get-gstring" (from to font-object string)
  (let ((coding (el-funcall (el-intern "terminal-coding-system") font-object))
        (widths (editor-variable "char-width-table")))
    (when string (setq string (el-check-string string)))
    (multiple-value-bind (start end)
        (if string (el-string-bounds string from to) (el-region-bounds from to))
      (when (if string
                (and (el-byte-string-p string) (some (lambda (c) (> c 127)) string))
                (not (editor-variable "enable-multibyte-characters")))
        (el-error "Attempt to shape unibyte text"))
      (when (= start end) (el-error "Attempt to shape zero-length text"))
      (let* ((size (- end start))
             (header (make-array (1+ size)))
             (glyphs (make-array (+ size 2) :initial-element nil)))
        (setf (aref header 0) coding (aref glyphs 0) header)
        (loop for i from 0 for pos from start below end
              for c = (if string (el-string-code string pos) (el-char-at pos))
              for width = (el-char-ref widths c) do
                (setf (aref header (1+ i)) c
                      (aref glyphs (+ i 2)) (vector i i c c width 0 width 1 0 nil)))
        glyphs))))

(defun el-composition-match-end (pattern from string)
  ;; fast_looking_at anchors the regexp and disables case folding.
  (cond ((null pattern) (1+ from))
        ((el-string-p pattern)
         ;; A buffer slice begins at BASE+1.  String indices start at zero.
         (multiple-value-bind (text base)
             (if string (values string -1) (el-search-buffer-string (1- from) (1- (el-point-max))))
           (let ((fold (el-intern "case-fold-search")) (i (- from base 1)))
             (progv (list fold) (list (el-binding-value fold nil))
               (let ((match (el-match-string-indices
                             pattern text i t i (length text)
                             (unless string (- (el-point) base 1)) nil
                             (unless string (el-buffer-syntax-properties base)))))
                 (when match (+ base 1 (second match))))))))))

(defun el-compose-automatically (rule from to string)
  (let ((*el-match-data* *el-match-data*) (*el-match-buffer* *el-match-buffer*)
        (saved (unless string (el-copy-marker (el-point)))))
    (declare (special *el-match-data* *el-match-buffer*))
    (unwind-protect
         (let ((glyphs (handler-case
                           (el-funcall (editor-variable "auto-composition-function")
                                       (aref rule 2) from to (editor-frame-for nil) string nil)
                         (elisp-error () nil))))
           ;; A rule must preserve the header for the matched characters.
           (when (and (el-character-vector-p glyphs) (>= (length glyphs) 2)
                      (el-character-vector-p (aref glyphs 0))
                      (= (length (aref glyphs 0)) (1+ (- to from))))
             (list from to glyphs)))
      (when saved (el-restore-excursion saved)))))

(defun el-composition-rule (rule trigger low stop string)
  ;; PREV-CHARS in composition-function-table ranges from 0 to 3.
  ;; LIMIT bounds the start of the match. The trigger can be later.
  (when (and (el-character-vector-p rule) (= (length rule) 3)
             (typep (aref rule 1) '(integer 0 3)))
    (let ((start (- trigger (aref rule 1))))
      (when (and (<= low start) (< start stop))
        (let ((end (el-composition-match-end (aref rule 0) start string)))
          (when (and end (> end trigger))
            (el-compose-automatically rule start end string)))))))

(defun el-composable-p (c categories)
  ;; composite.c permits Zs, joiners and emoji tag characters in addition
  ;; to the ordinary letters, marks, numbers, punctuation and symbols.
  (and c (>= c 32)
       (or (<= #x200c c #x200d) (<= #xe0020 c #xe007f)
           (and (el-char-table-p categories)
                (let* ((category (el-unicode-value (el-unicode-slots categories)
                                                   (el-char-ref categories c)))
                       (name (and (symbolp category) (el-symbol-name category))))
                  (and name (plusp (length name))
                       (or (string= name "Zs") (find (char name 0) "LMNPS"))))))))

(defun el-automatic-composition (pos limit string)
  (let ((mode (editor-variable "auto-composition-mode"))
        (tty (editor-variable "mirimacs--tty-type")))
    (unless (and mode (editor-variable "auto-composition-function")
                 (if string (el-multibyte-string-p string) (editor-variable "enable-multibyte-characters"))
                 (not (and (el-string-p mode) (el-string-p tty) (el-string-equal mode tty)))
                 (el-funcall (el-intern "get-buffer-window")))
      (return-from el-automatic-composition nil)))
  (let* ((text (unless string (el-current-text)))
         (tick (and text (el-text-chars-tick text)))
         (low (if string 0 (el-line-bound (el-line-index text (1- pos)) nil)))
         (high (if string (length string) (el-point-max)))
         (target (if (and limit (>= limit 0)) (max low (min limit high)) pos))
         (stop (max (1+ pos) target))
         (table (editor-variable "composition-function-table"))
         (categories (editor-variable "unicode-category-table"))
         (cursor (min pos target)) previous)
    (flet ((code (i) (if string (and (< i high) (el-string-code string i)) (el-char-at i))))
      ;; Rewind to a safe start, then consume whole matches from left to
      ;; right. A rule for a later character may also cover POS.
      (when (and (= target pos) (not (el-composable-p (code pos) categories)))
        (return-from el-automatic-composition nil))
      (when (el-composable-p (code cursor) categories)
        (loop while (and (> cursor low) (el-composable-p (code (1- cursor)) categories))
              do (decf cursor)))
      (loop while (< cursor (min high (+ stop 3)))
            for rules = (el-char-ref table (code cursor))
            for found = nil do
              (when rules
                (el-matching-tail
                 rules
                 (lambda (rule)
                   (setq found (el-composition-rule rule cursor low stop string))
                   ;; A callback may have edited the buffer or narrowed it.
                   (when (and text (not (and (eq text (el-current-text))
                                             (= tick (el-text-chars-tick text))
                                             (<= (el-point-min) low high (el-point-max)))))
                     (return-from el-automatic-composition nil))
                   found)
                 t))
              (cond (found
                     (when (< pos (second found)) (return-from el-automatic-composition found))
                     (setq previous found cursor (second found) low (second found)))
                    (t (incf cursor))))
      (and (<= target pos) previous))))

(def-el "find-composition-internal" (pos limit string detail)
  (when string (setq string (el-check-string string)))
  (setq pos (el-position pos) limit (when limit (el-position limit)))
  (let* ((static (el-static-composition pos limit string detail))
         (auto (unless (and static (<= (first static) pos) (< pos (second static)))
                 (el-automatic-composition pos limit string))))
    (if (and auto (or (null static)
                      (if (<= (second auto) pos) (> (second auto) (second static))
                          (< (first auto) (first static)))))
        auto static)))

;; mule.el grows this registry and constructs the forward and reverse
;; tables. Slot 1 is the longest sequence translated by a table.
(el-put (el-intern "translation-table") (el-intern "char-table-extra-slots") 2)
(el-defvar (el-intern "translation-table-vector") (make-array 16 :initial-element nil))

(defun el-translated-char (code table)
  (let ((value (el-char-ref table code)))
    (if (typep value '(integer 0 #x3fffff)) value code)))

(defun el-input-translation (code table)
  ;; character.c (translate_char) applies nested lists left to right.
  ;; Stacks retain only the current path so a table can be used again.
  (unless table (return-from el-input-translation code))
  (let (pending path)
    (loop
      (cond ((el-char-table-p table) (setq code (el-translated-char code table)))
            ((consp table)
             (when (member table path :test #'eq) (el-signal "circular-list" (list table)))
             (el-list-length table)
             (push table path)
             (push table pending)))
      (loop while (and pending (null (car pending))) do (pop pending) (pop path))
      (unless pending (return code))
      (setq table (pop (car pending))))))

(defun el-translation (mapping start end)
  ;; make-translation-table-from-alist preserves input order. Use the
  ;; first whole match within the region, including for a reverse table.
  (cond ((el-character-vector-p mapping) (values (el-concat mapping) 1))
        ((consp mapping)
         (let ((pair
                 (car (el-matching-tail
                       mapping
                       (lambda (item)
                         (let ((from (and (consp item) (car item))))
                           (when (el-character-vector-p from)
                             (when (zerop (length from)) (el-error "Empty translation source"))
                             (and (<= (length from) (- end start))
                                  (loop for code across from for pos from start
                                        always (eql (el-check-char-code code) (el-char-at pos)))))))))))
           (when pair
             (let ((to (cdr pair)))
               (values (if (el-character-vector-p to) (el-concat to) (el-character-string to))
                       (length (car pair)))))))))

(def-el "translate-region-internal" (start end table)
  (multiple-value-bind (a b) (el-region-bounds start end)
    (let ((chars (el-string-p table)) (changed 0) hooks)
      (unless (or chars (and (el-char-table-p table)
                             (eq (el-char-table-purpose table) (el-intern "translation-table"))))
        (el-error "Not a translation table"))
      ;; GNU modify_text announces the entire region and marks it as
      ;; modified even if no character ultimately needs translating.
      (setq hooks (el-before-change a b))
      (miricl-threads:without-interrupts
        (el-region-bounds a b)
        (el-check-text-change a b)
        (let ((text (el-current-text)) (undo (el-undo-list)))
          (unless (or (el-text-modified text) (eq undo t))
            (push (setf (el-text-clean-entry text) (el-first-change-record)) undo)
            (el-set (el-intern "buffer-undo-list") undo nil))
          (setf (el-text-chars-tick text) (incf (el-text-tick text))
                (el-text-modified text) t)))
      (loop while (< a b) do
        (let* ((old (or (el-char-at a) (el-signal "args-out-of-range" (list *el-buffer* a b))))
               (multi (el-value (el-intern "enable-multibyte-characters")))
               (value (if chars (and (< old (length table)) (el-string-code table old))
                          (el-char-ref table old))))
          (cond ((typep value '(integer 0 #x3fffff))
                 ;; GNU converts string tables to bytes before lookup in
                 ;; unibyte buffers. In multibyte buffers it compares the
                 ;; original byte before promoting a changed raw byte.
                 (when (and chars (not multi)) (setq value (logand value 255)))
                 (unless (= value old)
                   (when (and chars multi) (setq value (el-multibyte-element table value)))
                   ;; Same-width substitutions keep existing properties,
                   ;; point and marker positions. Others replace the text.
                   (if (if multi (= (el-char-bytes value) (el-char-bytes old))
                           (or chars (< value 128)))
                       (progn
                         (miricl-threads:without-interrupts
                           (el-commit-char-substitution a (1+ a) old value nil))
                         (el-after-change hooks a (1+ a) 1))
                       (el-replace-region a (1+ a) (el-character-string value) nil))
                   (incf changed))
                 (incf a))
                (t
                 (multiple-value-bind (new consumed) (el-translation value a b)
                   (if (not new) (incf a)
                       (progn
                         (el-replace-region a (+ a consumed) new nil)
                         (incf changed (length new))
                         (incf b (- (length new) consumed))
                         (incf a (length new)))))))))
      changed)))

(dolist (name '("char-code-property-alist" "unicode-category-table" "script-representative-chars"
                "auto-composition-emoji-eligible-codepoints" "current-iso639-language"))
  (el-defvar (el-intern name) nil))

(defun el-unicode-entry (property)
  ;; As in assq, stop at the first match, even before an improper tail.
  (el-search-list property (el-value (el-intern-literal "char-code-property-alist")) :eq :car))

(def-el "unicode-property-table-internal" (property)
  (let* ((pair (el-unicode-entry property)) (table (cdr pair)))
    (if (el-string-p table)
        ;; chartab.c accepts a native table installed in this cell.
        ;; Otherwise loading may have replaced the alist itself.
        (let* ((loaded (let ((*el-match-data* nil) (*el-match-buffer* nil))
                         (declare (special *el-match-data* *el-match-buffer*))
                         (el-load (el-concat "international/" table) t t t t)))
               (new (cdr pair))
               (slots (and loaded (el-char-table-p new) (el-char-property-slots new))))
          (if (and slots (member (aref slots 1) '(nil 0))) new (cdr (el-unicode-entry property))))
        table)))

;; mule-cmds.el handles Lisp callbacks. Native property tables contain
;; direct values or indices into the generator's property value vector.
(defun el-unicode-slots (table)
  (or (el-char-property-slots (el-check-char-table table))
      (el-error "Invalid Unicode property table")))
(def-el-direct "get-unicode-property-internal" (table char)
  (el-unicode-value (el-unicode-slots table) (el-char-ref table char)))
(def-el "put-unicode-property-internal" (table char value)
  (let ((slots (el-unicode-slots table)))
    (el-check-char-code char)
    (case (aref slots 2)
      (0 (unless (or (null value) (typep value '(integer 0 #x3fffff)))
           (el-wrong-type "integerp" value)))
      (1 (setq value (or (position value (el-property-values slots) :test #'el-eq)
                         (el-signal "wrong-type-argument" (list "Unicode property value" value)))))
      (2 (unless (typep value 'fixnum) (el-wrong-type "fixnump" value))
         (let* ((values (el-property-values slots))
                (index (position value values :test #'el-eq)))
           (unless index
             ;; chartab.c's numeric encoder extends the value vector
             ;; with the newly assigned index for a missing fixnum.
             (setq index (length values))
             (setf (aref slots 4) (concatenate 'vector values (vector index))))
           (setq value index))))
    (el-char-set table char value)
    nil))

;;; Keep the property lists constructed by international/mule.el. Aliases
;;; share the descriptor. Copy numeric bounds out of the public plist.
(defstruct el-charset plist space dimension final lo hi start end offset ascii map unify-map unified supplementary
  parents mapping)
;; CCL stores charset numbers in its registers. The numbers follow
;; definition order, independent of later changes to charset priority.
(defvar *el-charset-ids* (make-hash-table :test 'eq))
(defvar *el-charsets-by-id* (make-array 0 :adjustable t :fill-pointer 0))
;; ISO designations belong to the last definition or equivalence, independent
;; of priority. Keep IDs so an equivalence follows a redefined charset.
(defvar *el-iso-charsets* (make-hash-table :test 'equal))
(defvar *el-charset-order* nil)
(defvar *el-preferred-charsets* nil)
(defvar *el-temporary-charset-maps* (make-hash-table :test 'eq))
(el-defvar (el-intern "charset-list") nil)
(el-defvar (el-intern "char-unify-table") nil)
(el-defvar (el-intern "inhibit-load-charset-map") nil)

(defun el-charset-id (name)
  (or (gethash name *el-charset-ids*) (el-wrong-type "charsetp" name)))

(defun el-charset (name)
  (aref *el-charsets-by-id* (el-charset-id name)))

(defun editor-iso-96-p (cs)
  ;; ISO designations distinguish 94 and 96 positions by the width of
  ;; the first code-space interval. ASCII uses the 94-character form.
  (let ((space (el-charset-space cs)))
    (= 96 (1+ (- (aref space 1) (aref space 0))))))

(defun el-iso-charset-id (dimension chars final)
  (gethash (list dimension chars final) *el-iso-charsets*))

(defun el-set-iso-charset (dimension chars final id)
  (setf (gethash (list dimension chars final) *el-iso-charsets*) id)
  nil)

(defun el-register-charset (name charset &optional alias-id)
  (el-check-symbol name)
  (let ((old (gethash name *el-charset-ids*)))
    (unless old
      (let ((key (el-intern "charset-list")))
        (el-set key (cons name (el-value key))))
      (unless alias-id
        (let ((tail (unless (el-charset-supplementary charset)
                      (member-if #'el-charset-supplementary *el-charset-order* :key #'el-charset))))
          (setq *el-charset-order* (nconc (ldiff *el-charset-order* tail) (cons name tail))))))
    ;; Aliases keep referring to the redefined charset at the same ID.
    (cond (alias-id (setf (gethash name *el-charset-ids*) alias-id))
          (old (setf (aref *el-charsets-by-id* old) charset))
          (t (setf (gethash name *el-charset-ids*) (vector-push-extend charset *el-charsets-by-id*))))
    (when (and charset (el-charset-final charset))
      (el-set-iso-charset (el-charset-dimension charset) (if (editor-iso-96-p charset) 96 94)
                          (el-charset-final charset) (el-charset-id name))))
  nil)

(defun el-check-iso-charset (dimension chars final)
  (unless (typep dimension 'fixnum) (el-wrong-type "fixnump" dimension))
  (unless (typep chars 'fixnum) (el-wrong-type "fixnump" chars))
  (el-check-char-code final)
  (unless (<= 1 dimension 3)
    (el-error "Invalid DIMENSION ~D, it should be 1, 2, or 3" dimension))
  (unless (member chars '(94 96))
    (el-error "Invalid CHARS ~D, it should be 94 or 96" chars))
  (unless (<= #x30 final #x7e)
    (el-signal "error" (list (el-format-message "Invalid FINAL-CHAR `%c', it should be `0'..`~'" final)))))

(def-el "iso-charset" (dimension chars final-char)
  (el-check-iso-charset dimension chars final-char)
  (let ((id (el-iso-charset-id dimension chars final-char)))
    (and id (find id *el-charset-order* :key #'el-charset-id))))

(def-el "get-unused-iso-final-char" (dimension chars)
  (el-check-iso-charset dimension chars #x30)
  (loop for final from #x30 to #x3f
        unless (el-iso-charset-id dimension chars final) return final))

(def-el "declare-equiv-charset" (dimension chars final-char charset)
  (let ((id (el-charset-id charset)))
    (el-check-iso-charset dimension chars final-char)
    (el-set-iso-charset dimension chars final-char id)))

(def-el "charset-priority-list" (&optional highestp)
  (if highestp (car *el-charset-order*) (copy-list *el-charset-order*)))

(def-el "set-charset-priority" (charset &rest charsets)
  ;; Move each descriptor once, preserving the order of the rest and
  ;; leaving the old order intact if any name is invalid.
  (let ((order *el-charset-order*) first)
    (dolist (name (cons charset charsets))
      (let ((canonical (find (el-charset name) order :key #'el-charset)))
        (when canonical
          (push canonical first)
          (setq order (remove canonical order)))))
    (setq *el-preferred-charsets* (nreverse first)
          *el-charset-order* (append *el-preferred-charsets* order)))
  nil)

(def-el "sort-charsets" (charsets)
  ;; Validate the entire input before rewriting any cars. Group aliases by
  ;; ID while keeping the supplied symbols and the original cons cells.
  (el-list-length charsets)
  (when charsets
    (let ((groups (make-array (length *el-charsets-by-id*) :initial-element nil))
          (tail charsets))
      (dolist (name charsets)
        (push name (aref groups (el-charset-id name))))
      (dolist (name *el-charset-order*)
        (let ((id (el-charset-id name)))
          (dolist (item (nreverse (aref groups id)))
            (setf (car tail) item tail (cdr tail)))
          (setf (aref groups id) nil)))))
  charsets)

(defun el-code-point (value)
  ;; Older Emacs sources use (HIGH . LOW) for four-byte code points.
  (cond ((typep value '(unsigned-byte 32)) value)
        ((and (consp value) (typep (car value) '(unsigned-byte 16))
              (typep (cdr value) '(unsigned-byte 16)))
         (+ (ash (car value) 16) (cdr value)))
        (t (el-wrong-type "natnump" value))))

(defun el-code-index (space code)
  ;; Each byte has its own inclusive interval, least significant first.
  (let ((index 0))
    (loop for i from 6 downto 0 by 2
          for a = (aref space i) for b = (aref space (1+ i))
          for part = (ldb (byte 8 (* 4 i)) code)
          unless (<= a part b) do (return-from el-code-index nil)
          do (setf index (+ (* index (1+ (- b a))) (- part a))))
    index))

(defun el-index-code (space index)
  (let ((code 0))
    (loop for i from 0 to 6 by 2 for a = (aref space i) do
      (multiple-value-bind (next part) (floor index (1+ (- (aref space (1+ i)) a)))
        (incf code (ash (+ a part) (* 4 i)))
        (setf index next)))
    code))

(defun el-define-charset (name dimension space minimum maximum final revision id ascii
                          supplementary invalid offset map subset superset unify-map plist &rest extra)
  ;; GNU advertises a variadic subr but checks the exact count in its body.
  (when extra
    (el-signal "wrong-number-of-arguments"
               (cons (el-intern "define-charset-internal") (+ 17 (length extra)))))
  (unless (and (vectorp space) (= (length space) 8)
               (or (null dimension) (typep dimension '(integer 1 4))))
    (el-error "Invalid charset code space"))
  (loop for i from 0 to 6 by 2 for a = (aref space i) for b = (aref space (1+ i))
        unless (and (integerp a) (integerp b) (<= 0 a b 255))
          do (el-error "Invalid charset byte range"))
  (when (or (and final (not (typep final '(integer 48 127))))
            (and revision (not (typep revision '(integer -1 63))))
            (and id (not (eql id 0)) (not (typep id '(integer 129 255)))))
    (el-error "Invalid ISO or Mule charset designation"))
  (when invalid (el-code-point invalid))
  (el-list-length plist)
  (let* ((lo (if minimum (el-code-point minimum)
                 (loop for i from 0 to 6 by 2 sum (ash (aref space i) (* 4 i)))))
         (hi (if maximum (el-code-point maximum)
                 (loop for i from 0 to 6 by 2 sum (ash (aref space (1+ i)) (* 4 i)))))
         (start (el-code-index space lo)) (end (el-code-index space hi))
         parents)
    (unless (and start end (<= lo hi)) (el-error "Invalid charset bounds"))
    ;; Choose one mapping in charset.c priority order. Resolve only its
    ;; parents before registration so later redefinitions cannot create
    ;; cycles and unused parent lists are never traversed.
    (cond (offset
           (el-check-char-code offset)
           (el-check-char-code (+ offset (- end start)))
           (setq map nil))
          (map (unless (and (vectorp map) (not (bit-vector-p map))) (el-error "Invalid charset map")))
          (subset
           (unless (and (= 4 (el-list-length subset))
                        (every #'integerp (cdr subset)) (<= 0 (second subset) (third subset)))
             (el-error "Invalid charset subset"))
           (setq parents (list (cons (el-charset (car subset)) (copy-list (cdr subset))))))
          (superset
           (el-list-length superset)
           (setq parents
                 (loop for part in superset
                       for parent = (el-charset (if (consp part) (car part) part))
                       for delta = (if (consp part) (cdr part) 0)
                       unless (integerp delta) do (el-wrong-type "integerp" delta)
                       collect (list parent (el-charset-lo parent) (el-charset-hi parent) delta))))
          (t (el-error "Missing charset mapping")))
    (el-register-charset name
      (make-el-charset :plist plist :space (copy-seq space) :lo lo :hi hi
                       :dimension (or dimension (loop for i from 7 downto 1 by 2
                                                      when (plusp (aref space i)) return (ceiling i 2)
                                                      finally (return 1)))
                       :final final
                       :start start :end end :offset offset :ascii ascii
                       :map map :unify-map unify-map :supplementary supplementary
                       :parents parents))))

(el-primitives
 ("define-charset-internal" (name dimension space minimum maximum final revision id ascii
                             supplementary invalid offset map subset superset unify-map plist &rest extra)
  el-define-charset))
(def-el "define-charset-alias" (alias charset) (el-register-charset alias nil (el-charset-id charset)))
(def-el "charset-id-internal" (&optional charset) (el-charset-id charset))
(def-el "charsetp" (name) (not (null (gethash name *el-charset-ids*))))
(def-el "charset-plist" (name) (el-charset-plist (el-charset name)))
(def-el "set-charset-plist" (name plist) (setf (el-charset-plist (el-charset name)) plist))

;; Mule registers a symbol over the private range. Resolve the map lazily
;; when this charset is first used for decoding.
(def-el "unify-charset" (name &optional map deunify)
  (let* ((cs (el-charset name)) (offset (el-charset-offset cs))
         (key (el-intern "char-unify-table")) (table (el-value key)))
    (when (or (not deunify) (el-charset-unified cs))
      (unless (and offset (>= offset #x110000)) (el-error "Cannot unify charset"))
      (when map
        (unless (vectorp map) (el-error "Invalid character unification map"))
        (setf (el-charset-unify-map cs) map))
      (unless table (setf table (el-set key (el-make-char-table nil))))
      (el-set-char-range table (cons offset (+ offset (- (el-charset-end cs)
                                                         (el-charset-start cs))))
                         (unless deunify name))
      (remhash cs *el-temporary-charset-maps*)
      (setf (el-charset-unified cs) (not deunify)
            (el-charset-mapping cs) nil)))
  nil)

;; The only charsets needed before the first define-charset in mule-conf.el.
(loop for (label dimension space maximum offset final id)
        in '(("ascii" 1 #(0 127 0 0 0 0 0 0) 127 0 66 0)
             ("iso-8859-1" 1 #(0 255 0 0 0 0 0 0) 255 0)
             ("unicode" 3 #(0 255 0 255 0 16 0 0) #x10ffff 0)
             ("emacs" 3 #(0 255 0 255 0 63 0 0) #x3fff7f 0)
             ("eight-bit" 1 #(128 255 0 0 0 0 0 0) 255 #x3fff80))
      for name = (el-intern label) for ascii = (zerop offset)
      do (el-define-charset name dimension space nil maximum final nil id ascii nil nil
                            offset nil nil nil nil
                            (list (el-intern ":name") name (el-intern ":dimension") dimension
                                  (el-intern ":code-space") (copy-seq space)
                                  (el-intern ":iso-final-char") final
                                  (el-intern ":emacs-mule-id") id
                                  (el-intern ":ascii-compatible-p") ascii
                                  (el-intern ":code-offset") offset)))

(defvar *el-safe-terminal-coding* (el-intern "no-conversion"))
(el-defvar (el-intern "latin-extra-code-table") (make-array 256 :initial-element nil))
(defun el-coding-class (type charsets ascii extra)
  ;; The type-specific parameters come from define-coding-system in mule.el.
  (let ((key (el-symbol-name type)) (bom (first extra)))
    (cond
      ((equal key "utf-8")
       (values (cond ((consp bom) "utf-8-auto") (bom "utf-8-sig") (t key)) (null bom)))
      ((equal key "utf-16")
       (values (cond ((consp bom) "utf-16-auto")
                     ((eq (second extra) (el-intern "little"))
                      (if bom "utf-16-le" "utf-16-le-nosig"))
                     (t (if bom "utf-16-be" "utf-16-be-nosig"))) nil))
      ((equal key "iso-2022")
       (let ((flags (fourth extra)) (initial (first extra)))
         (unless (and (integerp flags) (vectorp initial) (= 4 (length initial)))
           (el-error "Invalid ISO 2022 parameters"))
         ;; Bit positions follow coding-system-iso-2022-flags.
         (cond ((logbitp 3 flags)
                (values (cond ((logtest #x30 flags) "iso-7-else")
                              ((eq charsets type) "iso-7") (t "iso-7-tight")) nil))
               ((or (logbitp 4 flags) (eq charsets type) (null (aref initial 1)))
                (values "iso-8-else" nil))
               (t (let* ((cs (el-charset (aref initial 1)))
                         (dim (el-plist-get (el-charset-plist cs) (el-intern ":dimension"))))
                    (values (if (eql dim 1) "iso-8-1" "iso-8-2")
                            (eq (aref initial 0) (el-intern "ascii"))))))))
      ((equal key "charset")
       (values key (or ascii (some (lambda (s) (el-charset-ascii (el-charset s))) charsets))))
      ((member key '("raw-text" "emacs-mule" "big5") :test #'equal) (values key t))
      ((equal key "shift-jis") (values "sjis" t))
      ((member key '("undecided" "ccl") :test #'equal) (values key ascii))
      (t (el-error "Invalid coding type ~A" key)))))

(defun el-define-coding (name mnemonic type charsets ascii decode encode post pre default
                         unibyte plist eol &rest extra)
  (declare (ignore unibyte))
  (el-check-symbol name)
  (el-check-symbol type)
  (unless (el-string-p mnemonic) (el-check-char-code mnemonic))
  (el-list-length plist)
  (if (listp charsets)
      (progn (el-list-length charsets) (mapc #'el-charset charsets))
      (unless (and (eq charsets type) (member type (list (el-intern "iso-2022")
                                                       (el-intern "emacs-mule"))))
        (el-error "Invalid charset-list")))
  (dolist (table (list decode encode))
    (unless (or (el-char-table-p table) (consp table)) (el-check-symbol table)))
  (el-check-symbol post)
  (el-check-symbol pre)
  (when default (el-check-char-code default))
  (when (and eol (not (member eol *el-eol-types*))) (el-error "Invalid eol-type"))
  (multiple-value-bind (suffix compatible) (el-coding-class type charsets ascii extra)
    (let* ((category (el-intern (concatenate 'string "coding-category-" suffix)))
           (attrs (list* (el-intern ":ascii-compatible-p") compatible
                         (el-intern ":category") category plist)))
      (el-install-coding name category attrs eol)))
  nil)

(el-primitives
 ("define-coding-system-internal"
  (name mnemonic type charsets ascii decode encode post pre default unibyte plist eol &rest extra)
  el-define-coding))

(def-el "set-safe-terminal-coding-system-internal" (name)
  (el-coding name)
  (setf *el-safe-terminal-coding* name)
  nil)

;; The two initial coding systems that mule-conf.el aliases.
(dolist (raw '(t nil))
  (let* ((name (el-intern (if raw "no-conversion" "undecided")))
         (type (if raw (el-intern "raw-text") name))
         (charsets (unless raw (list (el-intern "ascii"))))
         (mnemonic (if raw 61 45)) (eol (when raw (el-intern "unix")))
         (plist (list (el-intern ":name") name (el-intern ":mnemonic") mnemonic
                      (el-intern ":coding-type") type (el-intern ":ascii-compatible-p") t
                      (el-intern (if raw ":default-char" ":charset-list")) (if raw 0 charsets)
                      (el-intern ":for-unibyte") raw (el-intern ":docstring")
                      (if raw "Preserve raw bytes." "Detect encoding on input.")
                      (el-intern ":eol-type") eol)))
    (el-define-coding name mnemonic type charsets t nil nil nil nil nil raw plist eol)))
