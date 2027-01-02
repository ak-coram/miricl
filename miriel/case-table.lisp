;;;; Case selection and equivalence classes for Emacs Lisp.
(in-package #:miriel)

;;; The bootstrap case table is ASCII. mule.el copies it before language
;;; environments can install their own character mappings.
(defun el-ascii-case-table ()
  (let* ((purpose (el-intern "case-table"))
         (down (el-make-char-table purpose))
         (up (el-make-char-table purpose))
         (equiv (el-make-char-table purpose)))
    (dotimes (c 128)
      (let ((lower (if (<= 65 c 90) (+ c 32) c))
            (upper (if (<= 97 c 122) (- c 32) c)))
        (el-char-set down c lower)
        (el-char-set up c upper)
        (el-char-set equiv c (if (= c upper) lower upper))))
    (let ((canon (el-copy-char-table down)))
      (setf (aref (el-char-table-extras canon) 2) equiv
            (el-char-table-extras down) (vector up canon equiv)))
    down))

(defun el-case-table-p (object)
  (and (el-char-table-p object) (eq (el-char-table-purpose object) (el-intern "case-table"))
       (let ((slots (el-char-table-extras object)))
         (and (>= (length slots) 3)
              (or (null (aref slots 0)) (el-char-table-p (aref slots 0)))
              (or (and (null (aref slots 1)) (null (aref slots 2)))
                  (and (el-char-table-p (aref slots 1))
                       (or (null (aref slots 2)) (el-char-table-p (aref slots 2)))))))))

;; Mirror casetab.c. First build an identity map over the source domain,
;; then splice each code into its representative's cycle in increasing
;; order. This also supplies the inverse for one-to-one case pairs.
(defun el-case-permutation (spans)
  (let ((table (el-make-char-table (el-intern "case-table"))))
    (loop for (start end value) in spans when (typep value '(integer 0 *)) do
      (el-check-char-code value)
      (loop for code from start below end do (el-char-set table code code)))
    (loop for (start end value) in spans when (typep value '(integer 0 *)) do
      (loop for code from start below end for old = (el-char-ref table value) do
        (el-char-set table value code)
        (el-char-set table code old)))
    table))

;; Buffer selection snapshots all four tables. case-table.el clears the
;; derived slots while editing a table to force derivation on reselection.
(defstruct el-cases down up canon eqv)

(defun el-prepare-cases (down)
  (unless (el-case-table-p down) (el-wrong-type "case-table-p" down))
  (let* ((extras (el-char-table-extras down))
         (spans (and (not (and (aref extras 0) (aref extras 1)))
                     (el-char-spans down 0 #x3fffff)))
         (up (or (aref extras 0) (el-case-permutation spans)))
         (canon (or (aref extras 1)
                    (let ((table (el-make-char-table (el-intern "case-table"))))
                      (loop for (a b v) in spans when (typep v '(integer 0 *)) do
                        (let ((upper (el-char-ref up v)))
                          (el-set-char-range table (cons a (1- b))
                                             (el-char-ref down upper))))
                      table)))
         (eqv (or (aref extras 2)
                  (el-case-permutation (el-char-spans canon 0 #x3fffff)))))
    (when (> (length (el-char-table-extras canon)) 2)
      (setf (aref (el-char-table-extras canon) 2) eqv))
    (setf (aref extras 0) up (aref extras 1) canon (aref extras 2) eqv)
    (make-el-cases :down down :up up :canon canon :eqv eqv)))

(defvar *el-bootstrap-case-table* (el-ascii-case-table))
(defvar *el-standard-cases* (el-prepare-cases *el-bootstrap-case-table*))

(defun el-default-cases ()
  ;; case-table.el invalidates derived slots when it changes the default
  ;; table. Rebuild them on buffer initialization without disturbing
  ;; the case mappings already selected in other buffers.
  (let* ((cases *el-standard-cases*)
         (down (el-cases-down cases))
         (slots (el-char-table-extras down)))
    (if (and (eq (aref slots 0) (el-cases-up cases))
             (eq (aref slots 1) (el-cases-canon cases))
             (eq (aref slots 2) (el-cases-eqv cases)))
        cases
        (setq *el-standard-cases* (el-prepare-cases down)))))

;; A standalone VM has a single current table. An editor selects a
;; snapshot on each buffer and supplies its own accessor.
(defvar *el-selected-cases* *el-standard-cases*)
(defvar *el-buffer-cases* nil)
(defun el-current-cases ()
  (if *el-buffer-cases* (funcall *el-buffer-cases* nil) *el-selected-cases*))

(el-primitives ("case-table-p" (object) el-case-table-p))
(def-el "standard-case-table" () (el-cases-down *el-standard-cases*))
(def-el "current-case-table" () (el-cases-down (el-current-cases)))
(defun el-select-cases (table)
  (let ((cases (el-prepare-cases table)))
    (if *el-buffer-cases* (funcall *el-buffer-cases* cases) (setq *el-selected-cases* cases)))
  table)
(el-primitives ("set-case-table" (table) el-select-cases))
(def-el "set-standard-case-table" (table)
  (setf *el-standard-cases* (el-prepare-cases table))
  table)

(defun el-case-code (table code)
  (let ((value (el-char-ref table code)))
    (if value (el-check-char-code value) code)))

(defun el-case-fold-code (code cases)
  ;; The bootstrap table can already contain Unicode mappings. Consult
  ;; the host only when the live canonical table has no mapping.
  (if cases
      (let ((value (el-char-ref (el-cases-canon cases) code)))
        (cond (value (el-check-char-code value))
              ((and (>= code 128) (eq (el-cases-down cases) *el-bootstrap-case-table*))
               (el-search-code code t))
              (t code)))
      code))

;; The host case functions accept Unicode scalars only. Other Emacs
;; codes still participate in explicit case mappings and regexp ranges.
(defun el-bootstrap-case-char-p (code)
  (and (>= code 128) (not (el-nonscalar-p code))))

(defun el-case-class (code)
  (let* ((cases (el-current-cases)) (down (el-cases-down cases)))
    (cond ((and (eq down *el-bootstrap-case-table*) (el-bootstrap-case-char-p code)
                (not (el-char-ref down code)))
           (let ((ch (code-char code)))
             (cond ((upper-case-p ch) :upper) ((lower-case-p ch) :lower))))
          ((/= code (el-case-code down code)) :upper)
          ((/= code (el-case-code (el-cases-up cases) code)) :lower))))

(defun el-case-range-member (code spans)
  (loop with low = 0 with high = (length spans)
        while (< low high)
        for mid = (ash (+ low high) -1)
        for span = (aref spans mid)
        do (cond ((< code (car span)) (setq high mid))
                 ((> code (cdr span)) (setq low (1+ mid)))
                 (t (return t)))))

(defun el-case-in-range (code ranges cases)
  ;; Walk the live case table once per character. Only a hit in the
  ;; first range can stop validation early. A later hit must wait until
  ;; the first test finishes, since a malformed permutation can signal.
  (let* ((lo (caar ranges)) (hi (cdar ranges)) (more (cdr ranges))
         (span (and more (= (length more) 1) (aref more 0))) found)
    (macrolet ((test (c)
                 `(cond ((<= lo ,c hi) (return-from el-case-in-range t))
                        ((and more (not found))
                         (setq found (if span (<= (car span) ,c (cdr span))
                                         (el-case-range-member ,c more)))))))
      (test code)
      (when cases
        ;; Skip only repeated range comparisons. EL-CASE-FOLD-CODE checks
        ;; the canonical entry and the loop checks each equivalence.
        (let ((canon (el-case-fold-code code cases)) (eqv (el-cases-eqv cases)))
          (unless (= canon code) (test canon))
          (if (and (eq (el-cases-down cases) *el-bootstrap-case-table*)
                   (el-bootstrap-case-char-p code) (not (el-char-ref eqv code)))
              (let ((upper (char-code (char-upcase (code-char code)))))
                (test upper))
              ;; Detect cycles that never return to CODE without a size limit.
              (let ((slow code) (step nil))
                (loop for c = (el-char-ref eqv code) then (el-char-ref eqv c)
                      while (and c (/= (el-check-char-code c) code))
                      do (unless (= c canon) (test c))
                         (when step (setq slow (el-char-ref eqv slow)))
                         (setq step (not step))
                         (when (eql c slow)
                           (el-error "Malformed case equivalences for ~S" code)))))))
      found)))

;;; Case conversion, including the word boundaries used by capitalize.
(el-defvar (el-intern "case-symbols-as-words") nil)

;; The editor supplies Unicode properties. Its table loader can itself
;; request casing while reading a definition.
(defvar *el-reading-case-property* nil)
(defun el-case-property (name)
  (let ((lookup (el-intern "unicode-property-table-internal"))
        (dump (el-intern "dump-mode")))
    (when (and (not *el-reading-case-property*) (el-symbol-function lookup)
               (not (and (el-default-boundp dump) (el-value dump))))
      (let* ((*el-reading-case-property* t)
             (table (el-funcall lookup (el-intern name))))
        (when (el-char-table-p table) table)))))

(defun el-simple-case (code down cases &optional title)
  ;; A titlecase mapping takes precedence over the selected upcase
  ;; table. The ASCII titlecase entries need no Unicode data file.
  (let* ((table (if down (el-cases-down cases) (el-cases-up cases)))
         (mapped (or (when title
                       (cond ((<= 97 code 122) (- code 32))
                             ((el-char-table-p title) (el-char-ref title code))))
                     (el-char-ref table code))))
    (cond (mapped (el-check-char-code mapped))
          ;; Standalone Miriel and early loadup have only ASCII entries.
          ;; Preserve an explicitly selected custom table's unmapped codes.
          ((and (eq (el-cases-down cases) *el-bootstrap-case-table*)
                (el-bootstrap-case-char-p code))
           ;; international/characters.el excludes non-ASCII mappings
           ;; into ASCII and supplies a simple uppercase for sharp S.
           (let ((other (cond ((and (not down) (= code #xdf)) #x1e9e)
                              (down (char-code (char-downcase (code-char code))))
                              (t (char-code (char-upcase (code-char code)))))))
             (if (< other 128) code other)))
          (t code))))

(defun el-casify-character (event action cases)
  ;; Six modifier bits can accompany a 22-bit Emacs character.
  (when (> event #xfc00000) (return-from el-casify-character event))
  (let* ((code (logand event #x3fffff))
         (multi (el-intern "enable-multibyte-characters"))
         (byte (and (< code 256) (el-default-boundp multi) (not (el-value multi))))
         (unicode (and (not byte) (>= code 128)))
         (down (eq action :down))
         (title (and (member action '(:capitalize :initials))
                     (or (and unicode (el-case-property "titlecase")) t)))
         (result (el-simple-case (if (and byte (>= code 128)) (+ code #x3fff00) code)
                                 down cases title)))
    (logior (logand event #xfc00000) (if byte (logand 255 result) result))))

(defun el-casify-string (text action cases &optional buffer)
  (setq text (el-string-data text))
  (let* ((size (length text))
         (bytes (if buffer (not (el-value (el-intern "enable-multibyte-characters")))
                    (el-byte-string-p text)))
         (multi (and (not bytes)
                     (or buffer (el-wide-string-p text)
                         (some (lambda (c) (> (char-code c) 127)) text))))
         (title (and (member action '(:capitalize :initials))
                     (or (and multi (el-case-property "titlecase")) t)))
         (special-up (and multi (eq action :up) (el-case-property "special-uppercase")))
         (special-down (and multi (member action '(:down :capitalize))
                            (el-case-property "special-lowercase")))
         (special-title (and multi title (el-case-property "special-titlecase")))
         (syntax (and (or title (and multi (eq action :down))) (el-syntax-table)))
         (symbols (and syntax (el-value (el-intern "case-symbols-as-words"))))
         (in-word nil) shifts
         ;; A multibyte character can expand into several characters.
         (result (if multi (make-array size :element-type '(unsigned-byte 32)
                                            :adjustable t :fill-pointer 0)
                     (copy-seq text))))
    (flet ((wordp (code &optional initial)
             (let* ((entry (el-char-ref syntax code)) (class (el-syntax-class entry)))
               (and (or (= class 2) (and symbols (= class 3)))
                    ;; In buffers the syntax prefix flag keeps an initial
                    ;; character from starting the word.
                    (not (and initial (logbitp 20 (car entry))))))))
      (dotimes (i size)
        (let* ((c (el-string-code text i))
               (code (if (and bytes (>= c 128)) (+ c #x3fff00) c))
               (op (case action
                     (:capitalize (if in-word :down :title))
                     (:initials (unless in-word :title))
                     (t action)))
               (special (case op (:up special-up) (:down special-down) (:title special-title)))
               (expansion (and special (el-char-ref special code)))
               (lower (eq op :down)))
          (if (el-string-p expansion)
              (progn
                (dotimes (j (length expansion))
                  (vector-push-extend (el-string-code expansion j) result))
                ;; A buffer edit needs to map old positions across expansions.
                (when (and buffer (/= 1 (length expansion)))
                  (push (cons i (- (length result) (1+ i))) shifts)))
              (let ((other (if op (el-simple-case code lower cases (and (eq op :title) title))
                               code)))
                (cond (multi
                       ;; Greek final sigma depends on both neighbours.
                       (when (and lower (= code #x3a3) (/= other code) in-word
                                  (or (= (1+ i) size) (not (wordp (el-string-code text (1+ i))))))
                         (setq other #x3c2))
                       (vector-push-extend other result))
                      ((/= code other)
                       ;; Unibyte text cannot grow under locale-specific casing.
                       (when (and (< code 128) (> other 255))
                         (setq other (char-code (if lower (char-downcase (code-char code))
                                                    (char-upcase (code-char code))))))
                       (setf (aref result i) (el-array-element result (logand 255 other)))))))
          (when syntax (setq in-word (wordp code (and buffer (not in-word))))))))
    (values
     (cond ((not multi) (el-store-string-runs result (el-string-runs text)))
           ((and buffer (el-wide-string-p text)) (copy-seq result))
           (buffer (map 'string #'el-character result))
           ((or (some #'el-nonscalar-p result)
                (every (lambda (c) (< c 128)) result))
            (copy-seq result))
           (t (map 'string #'code-char result)))
     shifts)))

(defun el-convert-case (value action &optional buffer)
  (let ((table (el-cases-down (el-current-cases))))
    (unless (aref (el-char-table-extras table) 1) (el-select-cases table)))
  (cond ((and (typep value 'fixnum) (>= value 0))
         (el-casify-character value action (el-current-cases)))
        ((el-string-p value)
         (if (zerop (length value)) value (el-casify-string value action (el-current-cases) buffer)))
        (t (el-wrong-type "char-or-string-p" value))))

(def-el "upcase" (string-or-char) (el-convert-case string-or-char :up))
(def-el "downcase" (string-or-char) (el-convert-case string-or-char :down))
(def-el "capitalize" (string-or-char) (el-convert-case string-or-char :capitalize))
(def-el "upcase-initials" (string-or-char) (el-convert-case string-or-char :initials))
