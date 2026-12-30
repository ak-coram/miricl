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
;; The display keeps no separate shaped glyph cache. Discard its
;; viewport so the next update delivers the complete visible text.
(def-el "clear-composition-cache" () (el-reset-viewport))
;; mule.el grows this registry and constructs the forward and reverse
;; tables. Slot 1 is the longest sequence translated by a table.
(el-put (el-intern "translation-table") (el-intern "char-table-extra-slots") 2)
(el-defvar (el-intern "translation-table-vector") (make-array 16 :initial-element nil))
(dolist (name '("char-code-property-alist" "unicode-category-table" "script-representative-chars"
                "auto-composition-emoji-eligible-codepoints" "current-iso639-language"))
  (el-defvar (el-intern name) nil))

(def-el "unicode-property-table-internal" (property)
  (let ((properties (el-value (el-intern "char-code-property-alist"))))
    (el-list-length properties)
    (let ((pair (assoc property properties)))
      (when (stringp (cdr pair))
        (let ((*el-match-data* nil) (*el-match-buffer* nil))
          (declare (special *el-match-data* *el-match-buffer*))
          (el-load (concatenate 'string "international/" (cdr pair)) t t t t)))
      (cdr pair))))

;; mule-cmds.el handles Lisp callbacks. Native property tables contain
;; direct values or indices into the generator's property value vector.
(defun el-unicode-slots (table)
  (let ((slots (el-char-table-extras (el-check-char-table table))))
    (unless (and (eq (el-char-table-purpose table) (el-intern "char-code-property-table"))
                 (= (length slots) 5))
      (el-error "Invalid Unicode property table"))
    slots))
(defun el-property-values (slots)
  (let ((values (aref slots 4)))
    (unless (and (vectorp values) (not (el-string-p values)) (not (bit-vector-p values)))
      (el-wrong-type "vectorp" values))
    values))
(def-el "get-unicode-property-internal" (table char)
  (let* ((slots (el-unicode-slots table)) (value (el-char-ref table char)))
    (if (and (eql 0 (aref slots 1)) (typep value '(integer 0 *)))
        (let ((values (el-property-values slots)))
          (if (< value (length values)) (aref values value) value))
        value)))
(def-el "put-unicode-property-internal" (table char value)
  (let ((slots (el-unicode-slots table)))
    (el-check-char-code char)
    (case (aref slots 2)
      (0 (unless (or (null value) (typep value '(integer 0 #x3fffff)))
           (el-wrong-type "integerp" value)))
      (1 (setq value (or (position value (el-property-values slots) :test #'el-eq)
                         (el-signal "wrong-type-argument" (list "Unicode property value" value))))))
    (el-char-set table char value)
    nil))

(def-el "capitalize" (object)
  ;; During bootstrap, use alphanumerics for word boundaries.
  (cond ((integerp object) (char-code (char-upcase (el-character object))))
        ((el-string-p object) (string-capitalize (el-string object)))
        (t (el-wrong-type "stringp" object))))

;;; Keep the property lists constructed by international/mule.el. Aliases
;;; share the descriptor. Copy numeric bounds out of the public plist.
(defstruct el-charset plist space dimension final lo hi start end offset ascii map unify-map unified supplementary
  parents mapping)
(defvar *el-charsets* (make-hash-table :test 'eq))
(defvar *el-charset-order* nil)
(defvar *el-preferred-charsets* nil)
(el-defvar (el-intern "charset-list") nil)
(el-defvar (el-intern "char-unify-table") nil)

(defun el-charset (name)
  (or (gethash name *el-charsets*) (el-wrong-type "charsetp" name)))

(defun el-register-charset (name charset &optional alias)
  (el-check-symbol name)
  (unless (gethash name *el-charsets*)
    (let ((key (el-intern "charset-list")))
      (el-set key (cons name (el-value key))))
    (unless alias
      (let ((tail (unless (el-charset-supplementary charset)
                    (member-if #'el-charset-supplementary *el-charset-order* :key #'el-charset))))
        (setq *el-charset-order* (nconc (ldiff *el-charset-order* tail) (cons name tail))))))
  (setf (gethash name *el-charsets*) charset)
  nil)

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
                          supplementary invalid offset map subset superset unify-map plist)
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
                             supplementary invalid offset map subset superset unify-map plist)
  el-define-charset))
(def-el "define-charset-alias" (alias charset) (el-register-charset alias (el-charset charset) t))
(def-el "charsetp" (name) (not (null (gethash name *el-charsets*))))
(def-el "charset-plist" (name) (el-charset-plist (el-charset name)))
(def-el "set-charset-plist" (name plist) (setf (el-charset-plist (el-charset name)) plist))

;; Mule registers a symbol over the private range. Resolve the map lazily
;; when this charset is first used for conversion.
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

(defvar *el-category-codings* (make-hash-table :test 'eq))
(defvar *el-safe-terminal-coding* (el-intern "no-conversion"))
(defvar *el-category-order*
  (mapcar (lambda (s) (el-intern (concatenate 'string "coding-category-" s)))
          '("iso-7" "iso-7-tight" "iso-8-1" "iso-8-2" "iso-7-else" "iso-8-else"
            "utf-8-auto" "utf-8" "utf-8-sig" "utf-16-auto" "utf-16-be" "utf-16-le"
            "utf-16-be-nosig" "utf-16-le-nosig" "charset" "sjis" "big5" "ccl"
            "emacs-mule" "raw-text" "undecided")))
(el-defvar (el-intern "coding-category-list") (copy-list *el-category-order*))
(dolist (category *el-category-order*) (el-defvar category (el-intern "no-conversion")))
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
      (el-install-coding name category attrs eol)
      (unless (gethash category *el-category-codings*)
        (setf (gethash category *el-category-codings*) name))))
  nil)

(el-primitives
 ("define-coding-system-internal"
  (name mnemonic type charsets ascii decode encode post pre default unibyte plist eol &rest extra)
  el-define-coding))

(def-el "set-safe-terminal-coding-system-internal" (name)
  (el-coding name)
  (setf *el-safe-terminal-coding* name)
  nil)

(def-el "set-coding-system-priority" (&rest names)
  (let ((specs (mapcar #'el-coding names)) chosen)
    (loop for name in names for spec in specs for category = (el-coding-category spec)
          unless (member category chosen)
            do (push category chosen)
               (setf (gethash category *el-category-codings*) (el-coding-base spec))
               (el-set category name))
    (let ((tail (remove-if (lambda (c) (member c chosen)) *el-category-order*)))
      (setf *el-category-order* (nconc (nreverse chosen) tail)))
    (el-set (el-intern "coding-category-list") (copy-list *el-category-order*)))
  nil)
(def-el "coding-system-priority-list" (&optional highest)
  (let ((names (loop for c in *el-category-order*
                     for name = (gethash c *el-category-codings*) when name collect name)))
    (if highest (first names) names)))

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
