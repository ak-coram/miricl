;;; Character table and Mule contracts shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-character-check (ok name)
  (if (not ok) (error "Character test failed: %s" name)))

(mirimacs-character-check
 (and (= (read "?\\N{left-to-right override}") #x202D)
      (= (read "?\\N{FIRST  STRONG\n\tISOLATE}") #x2068)
      (equal (read "\"\\N{LATIN SMALL LETTER A WITH GRAVE}\\N{GRINNING FACE}\"") "à😀")
      (equal (char-to-name #x202D) "LEFT-TO-RIGHT OVERRIDE")
      (= (char-from-name "GREEK SMALL LETTER LAMBDA") ?λ)
      (= (char-from-name "CJK IDEOGRAPH-4E00") #x4E00)
      (= (char-from-name "VARIATION SELECTOR-17") #xe0100)
      (= (char-from-name "TANGUT IDEOGRAPH-17000") #x17000)
      (equal (char-to-name #xd800) "HIGH SURROGATE-D800")
      (equal (char-to-name #xdfff) "LOW SURROGATE-DFFF")
      (condition-case nil (progn (read "?\\N{HIGH SURROGATE-D800}") nil)
        (invalid-read-syntax t))
      (null (char-to-name #xe000))
      (equal (get-char-code-property 10 'old-name) "LINE FEED (LF)")
      (char-table-p (unicode-property-table-internal 'iso-10646-comment))
      (null (get-char-code-property ?A 'iso-10646-comment))
      (= (char-from-name "HANGUL SYLLABLE GA") #xAC00))
 'unicode-names)

(let* ((key (make-symbol "property"))
       (table (make-char-table 'char-code-property-table))
       (entry (cons key table))
       (char-code-property-alist (cons 'ignore (cons entry 'bad-tail))))
  (aset table ?a 'first)
  (set-char-table-extra-slot table 1
                             (lambda (char value owner)
                               (set-char-table-extra-slot owner 1 nil)
                               (cons char value)))
  (mirimacs-character-check
   (and (equal (get-char-code-property ?a key) '(?a . first))
        (condition-case nil (progn (get-char-code-property -1 key) nil)
          (wrong-type-argument t))
        (eq (get-char-code-property ?a key) 'first)
        (condition-case nil (progn (unicode-property-table-internal 'missing) nil)
          (wrong-type-argument t))
        (progn (setcdr entry (copy-sequence table))
               (aset (cdr entry) ?a 'second)
               (eq (get-char-code-property ?a key) 'second))
        (eq (aref table ?a) 'first))
   'unicode-property-alist))

(with-temp-buffer
  (mirimacs-character-check
   (and (eq (lookup-key (current-global-map) (kbd "C-x 8 RET")) 'insert-char)
        (commandp 'insert-char)
        (let ((completing-read-function (lambda (&rest _) "invalid name")))
          (condition-case err (progn (call-interactively 'insert-char) nil)
            (error (equal err '(error "Invalid character"))))))
   'insert-char-command)
  (dolist (entry '(("03bb" 2) ("greek small letter lamda" 1) ("#o101" 3) ("#10r9731" 1) ("BED" 1)))
    (let ((current-prefix-arg (cadr entry))
          (completing-read-function (lambda (&rest _) (car entry))))
      (call-interactively 'insert-char)))
  (mirimacs-character-check (equal (buffer-string) "λλλAAA☃🛏") 'insert-char))

(let* ((table (unicode-property-table-internal 'general-category))
       (upper (catch 'found
                (map-char-table (lambda (key value) (when (eq value 'Lu) (throw 'found key))) table))))
  (mirimacs-character-check
   (and (eq unicode-category-table table)
        (= (aref table ?A) 1) (= (char-table-range table ?A) 1)
        (equal upper '(65 . 90))
        (equal (mapcar (lambda (c) (get-char-code-property c 'general-category))
                       '(?a ?Æ ?ǅ ?ק ?③ ?٣ ?Ⅻ ?👉 ?漢 #xd800 #xe000 #x378 #x10fffe #x110000 #x3fff80))
               '(Ll Lu Lt Lo No Nd Nl So Lo Cs Co Cn Cn Cn Cn))
        (eq (char-syntax ?𐐀) ?w) (eq (char-syntax ?Ⅰ) ?w)
        (not (aref printable-chars #x378)))
   'general-category))

(mirimacs-character-check
 (and (equal (mapcar (lambda (c) (get-char-code-property c 'bidi-class))
                     '(?א ?ع ?٢ ?A ?1 ?\( #x0590 #x07b2 #x20cf #x110000))
             '(R AL AN L EN ON R AL ET L))
      (eq (get-char-code-property ?\( 'mirrored) 'Y)
      (= (get-char-code-property ?< 'mirroring) ?>)
      (null (get-char-code-property ?< 'paired-bracket))
      (= (get-char-code-property ?\( 'paired-bracket) ?\))
      (eq (get-char-code-property ?\) 'bracket-type) 'c)
      (aref (char-category-set ?א) ?R) (aref (char-category-set ?ع) ?R)
      (aref (char-category-set ?Λ) ?L) (not (aref (char-category-set ?٢) ?R))
      (equal (string-match "\\cR+" "À1אع") 2))
 'bidi)

(let ((f #'bidi-find-overridden-directionality))
  (mirimacs-character-check
   (and (eq (funcall f nil nil "X\u202eabc") 2)
        (eq (funcall f 3 -1 "X\u202eabc") 3)
        (null (funcall f 0 nil "\u2068!א\u2069A"))
        (eq (funcall f 0 2 "\u2068!A\u2069") 1)
        (eq (funcall f 0 nil "\u2067\u202c\u202bא\u2069A") 3)
        (eq (funcall f 0 nil "\u202e\u2066\u202c\u2069A") 4)
        (null (funcall f 0 nil "\u202e\u2029A"))
        (null (funcall f 'x 'y (unibyte-string 255)))
        (condition-case nil (progn (funcall f 'x 1 "é") nil) (wrong-type-argument t))
        (condition-case nil (progn (funcall f 0 1 1) nil) (wrong-type-argument t)))
   'bidi-overrides)
  (dolist (pair '((#x202b . #x202c) (#x2067 . #x2069)))
    (let ((s (concat (make-string 128 (car pair)) (make-string 127 (cdr pair))
                     "A" (string (cdr pair)) "B")))
      (mirimacs-character-check (and (eq (funcall f nil nil s) 255) (null (funcall f 256 nil s)))
                                'bidi-overflow)))
  (with-temp-buffer
    (insert "א\n\u202eab\n\u202da\n")
    (goto-char 4)
    (mirimacs-character-check
     (and (eq (funcall f (point-max) (point-min) nil) 4)
          (save-restriction (narrow-to-region 4 6) (null (funcall f 4 6 nil))))
     'bidi-region)
    (overlay-put (make-overlay 3 4) 'display "x")
    (mirimacs-character-check (eq (funcall f 1 (point-max) nil) 8) 'bidi-overlay)))

(with-temp-buffer
  (insert "\u2066A\u2069א\nB\n\n1\n\nC")
  (goto-char 6)
  (mirimacs-character-check
   (and (eq (current-bidi-paragraph-direction) 'right-to-left)
        (let ((bidi-paragraph-start-re "^") (bidi-paragraph-separate-re "^"))
          (eq (current-bidi-paragraph-direction) 'left-to-right))
        (eq (point) 6)
        (progn (goto-char 9) (eq (current-bidi-paragraph-direction) 'right-to-left))
        (progn (goto-char (point-max)) (eq (current-bidi-paragraph-direction) 'left-to-right))
        (let ((bidi-paragraph-direction 'right-to-left))
          (and (eq (current-bidi-paragraph-direction (current-buffer)) 'right-to-left)
               (let ((bidi-display-reordering nil))
                 (eq (current-bidi-paragraph-direction) 'left-to-right))))
        (condition-case nil (progn (current-bidi-paragraph-direction "name") nil)
          (wrong-type-argument t)))
   'bidi-paragraph))

(with-temp-buffer
  (insert "ordinary \u202eabc\u202c done")
  (goto-char 1)
  (let ((inhibit-message t)) (highlight-confusing-reorderings (point-min) (point-max)))
  (mirimacs-character-check
   (and (eq (point) 1) (null (get-char-property 9 'face))
        (eq (get-char-property 10 'face) 'confusingly-reordered)
        (eq (get-char-property 11 'face) 'confusingly-reordered)
        (null (get-char-property 14 'face)))
   'highlight-confusing-reorderings))

(mirimacs-character-check
 (and (equal (get-char-code-property ?a 'decomposition) '(97))
      (equal (get-char-code-property ?ﬁ 'decomposition) '(compat ?f ?i))
      (= (get-char-code-property #x301 'canonical-combining-class) 230)
      (= (get-char-code-property ?٣ 'decimal-digit-value) 3)
      (= (get-char-code-property ?₄ 'digit-value) 4)
      (= (get-char-code-property ?⅕ 'numeric-value) 0.2)
      (= (get-char-code-property ?Ⅳ 'numeric-value) 4)
      (= (get-char-code-property ?Σ 'lowercase) ?σ)
      (= (get-char-code-property ?ǆ 'titlecase) ?ǅ)
      (= (get-char-code-property ?σ 'uppercase) ?Σ)
      (equal (get-char-code-property ?ß 'special-uppercase) "SS")
      (equal (get-char-code-property ?İ 'special-lowercase) "i\u0307")
      (equal (get-char-code-property ?ﬁ 'special-titlecase) "Fi"))
 'unicode-values)

;; Exercise both the main table and the nested multi-character table
;; restored from a compiled library literal.
(require 'char-fold)
(mirimacs-character-check
 (and (string-match-p (char-fold-to-regexp "a") "ä")
      (string-match-p (char-fold-to-regexp "ffl") "ﬄ"))
 'char-fold-literal)

(unless (and (equal (find-coding-systems-string "ascii") '(undecided))
             (equal (find-coding-systems-string (unibyte-string 224)) '(undecided))
             (let ((standard-translation-table-for-encode (make-translation-table-from-alist '((?å . ?A)))))
               (and (null (check-coding-systems-region "å" nil '(us-ascii)))
                    (let ((enable-character-translation nil))
                      (equal (check-coding-systems-region "å" nil '(us-ascii)) '((us-ascii 0)))))))
  (error "Character encodability mismatch"))
(with-temp-buffer
  (insert "aåγc")
  (goto-char 3) (insert "b")
  (let ((end (point-max-marker)))
    (narrow-to-region 2 4)
    (unless (and (condition-case nil (progn (check-coding-systems-region 4 2 '(utf-8)) nil)
                   (args-out-of-range t))
                 (equal (check-coding-systems-region 1 end '(utf-8 iso-latin-1 us-ascii))
                        '((iso-latin-1 4) (us-ascii 2 4))))
      (error "Buffer encoding positions"))))
(let ((choices (find-coding-systems-string "åaΛ")))
  (unless (and (memq 'utf-8 choices) (memq 'utf-16 choices)
               (not (memq 'us-ascii choices)) (not (memq 'iso-latin-1 choices))
               (not (memq 'utf-8 (find-coding-systems-region-internal "å" nil '(utf-8))))
               (eq (car (find-coding-systems-string "א")) 'utf-8)
               (equal (find-coding-systems-string (string #x3fff80)) '(raw-text no-conversion)))
    (error "Invalid encoding selection")))
(with-temp-buffer
  (insert "א")
  (goto-char 1)
  (let ((buffer-file-coding-system 'utf-8-unix)
        (what-cursor-show-names nil))
    (unless (string-match-p "א\u200e (1488, #o2720, #x5d0, file " (what-cursor-position))
      (error "C-x = output missing direction or encoding"))))
(with-temp-buffer
  (insert "aåγc")
  (goto-char 3) (insert "b")
  (narrow-to-region 2 5)
  (unless (and (condition-case nil (progn (unencodable-char-position 1 5 'utf-8) nil)
                 (args-out-of-range t))
               (= 2 (unencodable-char-position (point-max-marker) 2 'us-ascii))
               (equal '(2 4) (unencodable-char-position 2 5 'us-ascii 10))
               (null (unencodable-char-position 2 5 'utf-8)))
    (error "Unencodable buffer positions")))

(with-temp-buffer
  (insert (propertize "qabαc" 'face 'underline))
  (goto-char 2)
  (let ((table (make-translation-table-from-alist
                '(([?a ?b] . [65 66]) (?q . ?A) (?α . [?b ?c]) (?c . []))))
        (here (point-marker)))
    (mirimacs-character-check
     (and (= (translate-region (point-max-marker) 1 table) 5)
          (equal (buffer-string) "AABbc")
          (= (marker-position here) 2)
          (eq (get-text-property 1 'face) 'underline)
          (not (get-text-property 2 'face)))
     'translation)))

(with-temp-buffer
  (insert "xabα")
  (let ((table (make-translation-table-from-alist
                '((?x . #x110000) ([?a ?b] . #x120000) (?α . #x3fff88)))))
    (mirimacs-character-check
     (and (= (translate-region (point-min) (point-max) table) 3)
          (equal (buffer-string) (string #x110000 #x120000 #x3fff88)))
     'wide-translation)))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string #xe9 #xe9))
  (put-text-property 1 3 'face 'underline)
  (mirimacs-character-check
   (and (= (translate-region 1 2 (make-translation-table-from-alist '((#xe9 . ?α)))) 1)
        (= (translate-region 2 3 (make-string (1+ #xe9) ?α)) 1)
        (equal (buffer-string) (unibyte-string #xb1 #xb1))
        (not (get-text-property 1 'face))
        (eq (get-text-property 2 'face) 'underline))
   'unibyte-translation))

(with-temp-buffer
  (insert "éèa")
  (let ((table (apply #'unibyte-string (make-list (1+ ?é) #xe9))))
    (mirimacs-character-check
     (and (= (translate-region 1 4 table) 2)
          (equal (buffer-string) (string ?é #x3fffe9 #x3fffe9)))
     'raw-byte-translation)))

(let ((text (copy-sequence "xabcX")))
  (mirimacs-character-check
   (and (eq text (compose-string text -4 -1 [?a (Br . Bl) ?b] 'adjust))
        (equal (find-composition 1 nil text t) '(1 4 [97 (Br . Bl) 98] nil adjust 2))
        (= (string-width text) 4)
        (eq text (decompose-string text))
        (not (find-composition 1 nil text)) (= (string-width text) 5))
   'compose-string))

(let ((text (compose-string (copy-sequence "ab"))))
  ;; A change of face inside a single argument must not split its composition.
  (put-text-property 0 1 'face 'bold text)
  (mirimacs-character-check
   (and (equal (find-composition 1 nil (format "-%s" text)) '(1 3 t))
        (equal (find-composition 1 nil (format-message "-%s" text)) '(1 3 t)))
   'format-composition))

(with-temp-buffer
  (insert "xabYZ")
  (set-buffer-modified-p nil)
  (compose-region 4 2)
  (mirimacs-character-check
   (and (not (buffer-modified-p))
        (equal (find-composition 1 4 nil t) '(2 4 [97 98] t nil 1))
        (equal (find-composition 5 1) '(2 4 t)))
   'compose-region)
  (goto-char 3)
  (insert "X")
  (mirimacs-character-check
   (and (equal (find-composition 2) '(2 3 nil))
        (equal (find-composition 4) '(4 5 nil)))
   'composition-edit))

(save-window-excursion
  (with-temp-buffer
    (insert "xABC!yz")
    (goto-char 1)
    (let ((composition-function-table (make-char-table nil))
          (case-fold-search t) called)
      ;; The rule for B matches at A, even when B is at the search
      ;; limit or there is a later static composition.
      (aset composition-function-table ?B '(["aBC" 1 folded] ["ABC" 1 exact]))
      (mirimacs-character-check (null (find-composition 2)) 'undisplayed-composition)
      (set-window-buffer (selected-window) (current-buffer))
      (compose-region 6 8)
      (string-match "b" "abc")
      (let* ((data (match-data))
             (auto-composition-function
              (lambda (func from to font string _direction)
                (setq called func)
                (goto-char (point-max))
                (string-match "." "x")
                (composition-get-gstring from to font string)))
             (info (find-composition 1 8 nil t)))
        (mirimacs-character-check
         (and (eq called 'exact) (= (point) 1) (equal (match-data) data)
              (equal (list (car info) (cadr info)) '(2 5))
              (equal (aref (nth 2 info) 0) (vector (terminal-coding-system) ?A ?B ?C))
              (null (find-composition 1 2)) (= (cadr (find-composition 1 3)) 5)
              (equal (find-composition 6) '(6 8 t))
              (let ((auto-composition-mode nil)) (null (find-composition 2))))
         'automatic-composition)))))

(mirimacs-character-check
 (and (condition-case nil (progn (composition-get-gstring 0 0 nil "") nil) (error t))
      (condition-case nil (progn (composition-get-gstring 0 1 nil (unibyte-string 255)) nil) (error t))
      (condition-case nil (progn (composition-get-gstring -5 -1 nil "abc") nil) (args-out-of-range t))
      (let ((glyphs (composition-get-gstring -2 nil nil "xa\u0301")))
        (and (equal (aref glyphs 0) (vector (terminal-coding-system) ?a #x301))
             (= (aref (aref glyphs 3) 4) 0))))
 'terminal-glyphs)

(mirimacs-character-check
 (and (equal (mapcar #'unibyte-char-to-multibyte '(0 127 128 255)) '(0 127 #x3fff80 #x3fffff))
      (equal (mapcar #'multibyte-char-to-unibyte '(127 128 255 256 #x3fff7f #x3fff80 #x3fffff))
             '(127 128 255 -1 -1 128 255))
      (condition-case nil (progn (unibyte-char-to-multibyte 256) nil) (error t))
      (condition-case nil (progn (multibyte-char-to-unibyte -1) nil) (wrong-type-argument t)))
 'raw-bytes)

(let ((raw (unibyte-string 128 255)))
  (mirimacs-character-check
   (and (= (get-byte nil raw) 128)
        (= (get-byte 1 (string-to-multibyte raw)) 255)
        (= (get-byte 1 "éx") ?x)
        (condition-case nil (progn (get-byte 0 "éx") nil) (error t))
        (condition-case nil (progn (get-byte -1 raw) nil) (wrong-type-argument t))
        (condition-case nil (progn (get-byte 2 raw) nil) (args-out-of-range t))
        (= (get-byte nil "") 0))
   'get-byte-string)
  (dolist (multi '(t nil))
    (with-temp-buffer
      (set-buffer-multibyte multi)
      (insert "é" raw "x")
      (mirimacs-character-check
       (if multi (condition-case nil (progn (get-byte 1) nil) (error t))
         (= (get-byte 1) 233))
       'get-byte-latin-1)
      (narrow-to-region 2 4)
      (goto-char 3)
      (mirimacs-character-check
       (and (= (get-byte (point-min-marker)) 128)
            (condition-case nil (progn (get-byte 1) nil) (args-out-of-range t))
            (condition-case nil (progn (get-byte (point-max)) nil) (args-out-of-range t))
            (= (get-byte) 255) (= (point) 3)
            (progn (goto-char (point-max)) (= (get-byte) ?x)))
       'get-byte-buffer))))

(let ((raw (string-to-multibyte (propertize "a\200\377" 'example t))))
  (mirimacs-character-check
   (and (multibyte-string-p (string-to-multibyte ""))
        (multibyte-string-p (string-to-multibyte "a"))
        (multibyte-string-p raw) (eq raw (string-to-multibyte raw))
        (not (get-text-property 0 'example raw))
        (equal (string-to-list raw) '(97 #x3fff80 #x3fffff)))
   'string-to-multibyte))

(mirimacs-character-check
 (and (case-table-p (standard-case-table)) (case-table-p ascii-case-table)
      (= (aref ascii-case-table ?A) ?a)
      (= (aref (char-table-extra-slot ascii-case-table 0) ?a) ?A)
      (not (char-table-extra-slot ascii-case-table 2))
      (= (aref (char-table-extra-slot (standard-case-table) 2) ?A) ?a)) 'ascii)

(mirimacs-character-check
 (and (charsetp 'ascii) (charsetp 'iso-8859-1) (charsetp 'unicode)
      (charsetp 'chinese-gb2312) (charsetp 'cp850)
      (eq (charset-plist 'cp850) (charset-plist 'ibm850))
      (= (charset-dimension 'unicode) 3)
      (= (decode-char 'eight-bit 255) (max-char))
      (= (decode-char 'gb18030-4-byte-smp '(#x9030 . #x8130)) #x10000)
      (= (encode-char #x10000 'gb18030-4-byte-smp) #x90308130)
      (not (decode-char 'ascii 128)) (not (encode-char ?界 'ascii))
      (condition-case nil (progn (decode-char 'ascii 0.5) nil) (error t))) 'charsets)

(mirimacs-character-check
 (and (equal (func-arity 'define-charset-internal) '(17 . many))
      (condition-case nil
          (progn (apply #'define-charset-internal (make-list 18 nil)) nil)
        (wrong-number-of-arguments t))
      (eq (iso-charset 1 94 ?B) 'ascii)
      (eq (iso-charset 1 96 ?A) 'latin-iso8859-1)
      (eq (iso-charset 2 94 ?B) 'japanese-jisx0208)
      (condition-case nil (progn (iso-charset 1 94 -1) nil) (wrong-type-argument t))
      (condition-case nil (progn (iso-charset 1 94 127) nil) (error t))
      (condition-case nil (progn (get-unused-iso-final-char 1 95) nil) (error t))
      (condition-case nil (progn (get-unused-iso-final-char 4 94) nil) (error t)))
 'iso-parameters)

(let* ((unused (get-unused-iso-final-char 2 96))
       ;; Reuse the same designation when another dialect runs in this image.
       (final (if (charsetp 'mirimacs-iso)
                  (get-charset-property 'mirimacs-iso :iso-final-char) unused)))
  (mirimacs-character-check
   (and (<= ?0 unused ??) (null (iso-charset 2 96 unused))
        (condition-case nil
            (progn (declare-equiv-charset 2 96 unused 'mirimacs-absent) nil)
          (wrong-type-argument t))
        (= unused (get-unused-iso-final-char 2 96)))
   'iso-private-final)
  (declare-equiv-charset 2 96 final 'ascii)
  (define-charset 'mirimacs-iso "Private ISO charset."
    :code-space [32 127 32 127] :iso-final-char final :code-offset #x290000)
  (mirimacs-character-check
   (and (eq (iso-charset 2 96 final) 'mirimacs-iso)
        (not (eq (get-unused-iso-final-char 2 96) final)))
   'iso-registration))

(let ((original (iso-charset 1 94 ?I)) (bytes "\e(I!"))
  (unwind-protect
      (mirimacs-character-check
       (and (null (declare-equiv-charset 1 94 ?I 'ascii))
            (eq (iso-charset 1 94 ?I) 'ascii)
            (equal (decode-coding-string bytes 'iso-2022-7bit) "!")
            ;; An equivalence to a non-ISO charset is visible to lookup
            ;; but cannot authorize that charset in this coding system.
            (null (declare-equiv-charset 1 94 ?I 'ucs))
            (eq (iso-charset 1 94 ?I) 'unicode)
            (equal (decode-coding-string bytes 'iso-2022-7bit) bytes))
       'iso-equivalence)
    (declare-equiv-charset 1 94 ?I original))
  (mirimacs-character-check
   (equal (decode-coding-string bytes 'iso-2022-7bit) (string (decode-char original ?!)))
   'iso-restore))

(let ((priority (charset-priority-list)))
  (unwind-protect
      (progn
        (set-charset-priority 'unicode)
        (let* ((names (list 'ascii 'ucs 'ascii)) (tail (cdr names))
               (bad (list 'ascii 'unicode 'mirimacs-absent))
               (cycle (list 'ascii)))
          (setcdr cycle cycle)
          (mirimacs-character-check
           (and (null (sort-charsets nil))
                (eq names (sort-charsets names)) (eq tail (cdr names))
                (equal names '(ucs ascii ascii))
                (condition-case nil (progn (sort-charsets bad) nil) (wrong-type-argument t))
                (equal bad '(ascii unicode mirimacs-absent))
                (condition-case nil (progn (sort-charsets cycle) nil) (circular-list t))
                (condition-case nil (progn (sort-charsets (cons 'ascii 1)) nil)
                  (wrong-type-argument t)))
           'sort-charsets))
        (with-temp-buffer
          (insert "aé😀")
          (goto-char 2)
          (mirimacs-character-check
           (and (equal (mapcar #'charset-after '(0 1 nil 3 4 5)) '(nil ascii unicode unicode nil nil))
                (equal (split-char ?a) '(ascii 97))
                (equal (split-char ?😀) '(unicode 1 246 0))
                (equal (split-char #x3fff87) '(eight-bit 135))
                (condition-case nil (progn (split-char -1) nil) (wrong-type-argument t))
                (= (apply #'make-char (split-char ?界)) ?界)
                (eq (char-charset #x3fffff) 'eight-bit)
                (eq (char-charset ?a 'utf-8) 'unicode)
                (eq (char-charset ?é '(iso-8859-1 unicode)) 'iso-8859-1)
                (equal (find-charset-region 1 4) '(ascii unicode))
                (null (char-charset ?λ '(iso-8859-1))))
           'charset-after))
        (set-charset-priority 'iso-8859-1 'unicode 'iso-8859-1)
        (let ((table (make-char-table 'translation-table)))
          (aset table ?é ?A)
          (aset table ?a ?λ)
          (mirimacs-character-check
           (and (equal (find-charset-string "λéaλ") '(ascii iso-8859-1 unicode))
                (equal (find-charset-string "éa" table) '(ascii unicode))
                (equal (find-charset-string (unibyte-string ?a ?é) table) '(ascii eight-bit))
                (equal (find-charset-string (string-to-multibyte "a") table) '(ascii))
                (condition-case nil (progn (find-charset-string 42) nil) (wrong-type-argument t))
                (null (find-charset-string (unibyte-string))))
           'find-charset-string)
          (with-temp-buffer
            (insert "xéλ")
            (goto-char 2)
            (insert "a")
            (narrow-to-region 2 4)
            (mirimacs-character-check
             (and (equal (find-charset-region (point-max-marker) (point-min)) '(ascii iso-8859-1))
                  (equal (find-charset-region 2 4 table) '(ascii))
                  (condition-case nil (progn (find-charset-region 1 5) nil) (args-out-of-range t))
                  (equal (find-charset-region 3 3) '(ascii))
                  (= (point) 3))
             'find-charset-region))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert (unibyte-string ?é ?a))
            (mirimacs-character-check
             (and (equal (find-charset-region 1 2) '(eight-bit))
                  (equal (find-charset-region 1 2 table) '(ascii))
                  (null (find-charset-region 2 2)))
             'find-charset-unibyte)))
        (mirimacs-character-check
         (and (eq (charset-priority-list t) 'iso-8859-1)
              (eq (char-charset ?é) 'iso-8859-1)
              (equal (split-char ?é) '(iso-8859-1 233))
              (eq (nth 1 (charset-priority-list)) 'unicode)
              (= (length priority) (length (charset-priority-list)))
              (condition-case nil
                  (progn (set-charset-priority 'ascii 'mirimacs-absent) nil)
                (error t))
              (eq (charset-priority-list t) 'iso-8859-1)) 'priority))
    (apply #'set-charset-priority priority)))

(let ((parents (list 'ascii)))
  (setcdr parents parents)
  ;; A higher-priority mapping leaves the unused parents untouched.
  (define-charset 'mirimacs-grid "Offset mapping."
    :code-space [0 1] :code-offset ?A :map [0 ?Z] :superset parents)
  (mirimacs-character-check
   (and (= (decode-char 'mirimacs-grid 0) ?A)
        (condition-case nil
            (progn (define-charset 'mirimacs-grid "Circular parents."
                     :code-space [0 1] :superset parents)
                   nil)
          (circular-list t))
        (= (decode-char 'mirimacs-grid 1) ?B))
   'charset-parent-cycle))

(define-charset 'mirimacs-grid "Sparse two-byte grid."
  :code-space [33 36 33 126] :code-offset #x28083a)
(mirimacs-character-check
 (and (= (decode-char 'mirimacs-grid #x2221) #x28083e)
      (= (encode-char #x28083e 'mirimacs-grid) #x2221)
      (not (decode-char 'mirimacs-grid #x2125))) 'offset)

(mirimacs-character-check
 (and (coding-system-p nil) (coding-system-p 'utf-8) (coding-system-p 'latin-1-mac)
      (not (coding-system-p 'mirimacs-absent))
      (condition-case nil (check-coding-system 'mirimacs-absent) (coding-system-error t))
      (eq (coding-system-base nil) 'no-conversion)
      (eq (coding-system-base 'latin-1-dos) 'iso-latin-1)
      (eq (coding-system-category 'utf-8) 'coding-category-utf-8)
      (not (coding-system-get 'utf-7 :ascii-compatible-p))
      (coding-system-equal 'binary 'no-conversion)
      (equal (coding-system-eol-type 'cp65001) [utf-8-unix utf-8-dos utf-8-mac])
      (equal (mapcar #'coding-system-eol-type '(utf-8-unix utf-8-dos utf-8-mac)) '(0 1 2))
      (memq 'latin-1-unix (coding-system-aliases 'iso-latin-1-unix))
      (eq (coding-system-priority-list t) (car (coding-system-priority-list))))
 'coding-systems)

(define-charset 'mirimacs-mapped "Disjoint ranges and duplicate mappings."
  :code-space [1 10] :map [1 90 2 65 3 66 5 66 6 68])
(define-charset 'mirimacs-part "Subset." :code-space [22 26]
  :subset '(mirimacs-mapped 2 6 20))
(define-charset 'mirimacs-combined "Superset." :code-space [1 36]
  :superset '(mirimacs-mapped (mirimacs-part . 10)))
(let (all partial)
  (map-charset-chars (lambda (key arg) (push (list (car key) (cdr key) arg) all))
                     'mirimacs-mapped 'extra)
  (map-charset-chars (lambda (key arg) (push (list (car key) (cdr key) arg) partial))
                     'mirimacs-part nil 22 25)
  (mirimacs-character-check
   (and (equal all '((90 90 extra) (68 68 extra) (65 66 extra)))
        (equal partial '((65 66 nil)))
        (not (decode-char 'mirimacs-mapped 4))
        (= (encode-char 66 'mirimacs-mapped) 3)
        (= (encode-char 66 'mirimacs-part) 23)
        (= (decode-char 'mirimacs-combined 35) 66)
        (condition-case nil (progn (map-charset-chars #'ignore 'ascii nil -2) nil)
          (wrong-type-argument t))
        (= (decode-char 'mirimacs-mapped 6) 68)) 'map))

'characters-ok
