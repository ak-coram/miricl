;;; Explicit coding with markers, text properties and buffer destinations.
(let* ((bytes (string-as-unibyte "one\r\ntwo\r\n"))
       (text (decode-coding-string bytes 'iso-2022-7bit)))
  (unless (and (eq last-coding-system-used 'iso-2022-7bit-dos)
               (equal text "one\ntwo\n") (multibyte-string-p text)
               (let ((encoded (encode-coding-string text 'iso-2022-7bit-dos)))
                 (and (equal bytes encoded) (not (multibyte-string-p encoded)))))
    (error "ASCII text in the initial ISO 2022 designation lost its line endings")))

;; One character has two representations. The charset selected on input
;; must survive both string and region conversions. The final Latin-1
;; designation uses a 96-character set, including positions 32 and 127.
(let ((bytes (string-as-unibyte "x\e$A%F%9\e$B%F\e(By\r\n\e,A \177\e(B")))
  (dolist (input (list bytes (string-to-multibyte bytes)))
    (let ((text (decode-coding-string input 'iso-2022-7bit)))
      (unless (and (eq last-coding-system-used 'iso-2022-7bit-dos)
                   (equal text "xテステy\n\u00a0ÿ")
                   (eq (get-text-property 1 'charset text) 'chinese-gb2312)
                   (eq (get-text-property 3 'charset text) 'japanese-jisx0208)
                   (eq (get-text-property 6 'charset text) 'latin-iso8859-1)
                   (equal bytes (encode-coding-string text 'iso-2022-7bit-dos))
                   (with-temp-buffer
                     (insert text)
                     (equal bytes (encode-coding-region (point-min) (point-max)
                                                       'iso-2022-7bit-dos t))))
        (error "ISO 2022 lost a designation or line ending: %S" text)))))

;; A broken sequence restores ASCII. Keep an incomplete tail verbatim.
(let ((bytes (string-as-unibyte "\e$(A%F%\n%H\e$XAB\e,Ai\e(B\e$")))
  (unless (and (equal (decode-coding-string bytes 'iso-2022-7bit) "テ%\n%H\e$XABé\e$")
               (equal (decode-coding-string "\e$A%" 'iso-2022-7bit) "%"))
    (error "Malformed ISO 2022 discarded data or changed later characters")))

;; The pre-write function in utf-7.el switches to another work buffer.
;; Region conversion must consume that buffer and preserve the source.
(with-temp-buffer
  (insert "<A+πあ>")
  (goto-char 2)
  (let ((source (current-buffer))
        (bytes (encode-coding-region 2 6 'utf-7 t)))
    (unless (and (eq (current-buffer) source) (equal (buffer-string) "<A+πあ>")
                 (= (point) 2) (eq last-coding-system-used 'utf-7)
                 (equal bytes "A+-+A8AwQg") (not (multibyte-string-p bytes))
                 (= (encode-coding-region 2 6 'utf-7) (length bytes))
                 (equal (buffer-string) (concat "<" bytes ">"))
                 (= (decode-coding-region 2 (+ 2 (length bytes)) 'utf-7) 4)
                 (equal (buffer-string) "<A+πあ>") (= (point) 2))
      (error "UTF-7 conversion lost the source, encoded bytes or point"))))

;; A post-read conversion runs at the insertion point in the destination.
;; Its nested UTF-16BE conversion inserts individual bytes in this buffer.
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert "<>")
  (goto-char 2)
  (let ((bytes (encode-coding-string "a&bあ\n" 'utf-8)))
    (unless (and (condition-case nil (progn (decode-coding-string "&x" 'utf-7-imap) nil)
                   (wrong-type-argument t))
                 (= (decode-coding-string "a&-b&MEI-\r\n" 'utf-7-imap nil (current-buffer))
                    (length bytes))
                 (eq last-coding-system-used 'utf-7-imap-dos)
                 (equal (buffer-string) (concat "<" bytes ">")) (= (point) 2))
      (error "UTF-7 IMAP post-read conversion lost bytes, count or point"))))

(with-temp-buffer
  (insert "x" (propertize "é𝄞A" 'face 'bold) "y")
  (let ((m (copy-marker 3)) (n (copy-marker 3 t))
        (bytes (unibyte-string 195 169 240 157 132 158 65))
        (changes nil))
    (goto-char 4)
    (unless (and (equal bytes (encode-coding-region (copy-marker 5) 2 'utf-8 t))
                 (= (point) 4) (eq (get-text-property 2 'face) 'bold))
      (error "Conversion to a string modified the source"))
    (let ((after-change-functions (list (lambda (&rest args) (push args changes)))))
      (unless (and (= 7 (encode-coding-region 2 5 'utf-8))
                   (= (point) 2) (= m 2) (= n 9)
                   (not (text-properties-at 2))
                   (equal (buffer-substring 2 9) (string-to-multibyte bytes))
                   (equal "é𝄞A" (decode-coding-region 2 9 'utf-8 t))
                   (= 3 (decode-coding-region 2 9 'utf-8 (current-buffer)))
                   (equal (buffer-string) "xé𝄞Ay") (= m 2) (= n 5)
                   (equal changes '((2 5 7) (2 9 3))))
        (error "In-place coding lost marker positions, raw bytes or hook arguments")))))

(with-temp-buffer
  (insert (unibyte-string 164 13 10))
  (unless (and (eq (detect-coding-region 4 1 t) 'iso-latin-1-dos)
               (memq 'iso-latin-1-dos (detect-coding-region 1 4)))
    (error "Coding detection missed raw bytes or line endings"))
  (let ((source (current-buffer)))
    (with-temp-buffer
      (let ((target (current-buffer)))
        (insert "<>") (goto-char 2)
        (with-current-buffer source
          (unless (and (= 2 (decode-coding-region 1 4 'iso-8859-15 target))
                       (eq last-coding-system-used 'iso-latin-9-dos)
                       (= (point) 4) (= (buffer-size) 3))
            (error "Decoding to another buffer changed the source")))
        (unless (and (= (point) 2) (equal (buffer-string) "<€\n>")
                     (eq (get-text-property 2 'charset) 'iso-8859-15)
                     (= 4 (encode-coding-region 2 4 'utf-8))
                     (= (point) 2))
          (error "Decoded destination lost charset, text or point"))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let* ((target (current-buffer)) changes
             (after-change-functions
              (list (lambda (&rest args) (push (cons (point) args) changes)))))
        (with-current-buffer source
          (unless (= 2 (decode-coding-region 1 4 'latin-9 target))
            (error "Wrong number of decoded characters")))
        (unless (and (= 1 (point)) (equal (buffer-string) (unibyte-string 226 130 172 10))
                     (eq (get-text-property 3 'charset) 'iso-8859-15)
                     (null (get-text-property 4 'charset))
                     (= 1 (decode-coding-string (unibyte-string 195 169) 'utf-8 nil target))
                     (equal (buffer-string) (unibyte-string 195 169 226 130 172 10))
                     (equal changes '((1 1 2 0) (1 1 3 0))))
          (error "Wrong bytes or change notification in unibyte destination"))))))

(with-temp-buffer
  (insert "<>")
  (goto-char 2)
  (let* (changes
         (before-change-functions (list (lambda (&rest _) (goto-char (point-max)))))
         (after-change-functions
          (list (lambda (&rest args) (push (cons (point) args) changes) (goto-char 1)))))
    (unless (and (= 0 (decode-coding-string "" 'utf-8 nil (current-buffer)))
                 (= 1 (point))
                 (= 2 (encode-coding-string "é" 'utf-8 nil (current-buffer)))
                 (= 1 (point))
                 (equal changes '((3 3 5 0) (3 3 3 0))))
      (error "Coding conversion ignored point changes made by hooks"))))

;; Charset ranges count decoded characters even when a unibyte buffer
;; receives more bytes.  Switching representation relocates those ranges.
(dolist (in-place '(nil t))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "<>")
    (goto-char 2)
    (let* ((input (unibyte-string ?A #xfa #xc4 ?!))
           (text "AЗд!")
           (start (point))
           (end (+ start (length text)))
           (count (if in-place
                      (progn (insert input) (decode-coding-region start (point) 'koi8-r))
                    (decode-coding-string input 'koi8-r nil (current-buffer)))))
      (unless (and (= count (length text))
                   (= (point) (if in-place (+ start (string-bytes text)) start))
                   (eq (get-text-property (1- end) 'charset) 'koi8-r)
                   (not (get-text-property end 'charset)))
        (error "Decoding misplaced the unibyte charset boundary")))
    (set-buffer-multibyte t)
    (unless (and (equal (buffer-string) "<AЗд!>")
                 (eq (get-text-property 4 'charset) 'koi8-r)
                 (not (get-text-property 5 'charset)))
      (error "Changing representation lost the decoded charset"))))

;; Both XML detectors temporarily prefer UTF-8 when no encoding is given.
(with-temp-buffer
  (insert "<?xml version=\"1.0\"?><doc/>")
  (goto-char (point-min))
  (let ((priorities (coding-system-priority-list)))
    (unless (and (eq (sgml-xml-auto-coding-function (buffer-size)) 'utf-8)
                 (eq (xml-find-file-coding-system '(insert-file-contents)) 'utf-8)
                 (equal priorities (coding-system-priority-list)))
      (error "XML coding detection failed or changed the coding priorities"))))

(with-temp-buffer
  (insert "abc")
  (narrow-to-region 2 4)
  (let ((buffer-read-only t))
    (unless (and (condition-case nil (encode-coding-region 2 4 'utf-8) (buffer-read-only t))
                 (condition-case nil (encode-coding-region 1 4 'utf-8 t) (args-out-of-range t))
                 (condition-case nil (decode-coding-region 2 4 'bogus t) (coding-system-error t))
                 (condition-case nil (decode-coding-region 2 4 'utf-8 'bad) (wrong-type-argument t))
                 (condition-case nil (decode-coding-string "a" 'utf-8 nil 'bad) (wrong-type-argument t))
                 (equal (decode-coding-region 2 4 'utf-8 t) "bc"))
      (error "Region validation, error recovery or read-only access failed"))))
;; Use the editor's Mule maps for a single-byte coding with unmapped bytes.
(let* ((bytes (unibyte-string #x81 #x80 #x93 #x94 #xe9 13 10 #x8d))
       (text (decode-coding-string bytes 'cp1252)))
  (unless (and (eq last-coding-system-used 'windows-1252-dos)
               (equal text (string #x3fff81 ?€ ?“ ?” ?é 10 #x3fff8d))
               (null (get-text-property 0 'charset text))
               (eq (get-text-property 1 'charset text) 'windows-1252)
               (equal bytes (encode-coding-string text 'cp1252-dos))
               (equal (encode-coding-string "€λ" 'windows-1252) (unibyte-string #x80 32))
               (equal (decode-coding-string (unibyte-string #xc6 #xe4) 'windows-1251) "Жд"))
    (error "Single-byte charset conversion failed for %S" text)))

;; A lead byte can start either a two-byte code or a four-byte code.
;; The latter can map outside Unicode. Runs start at decoded positions.
(let* ((bytes (unibyte-string 65 13 10 #xd6 #xd0 66 #x81 #x30 #x81 #x30
                              #x90 #x30 #x81 #x30 #x84 #x31 #xa6 #x30 #xe3 #x32 #x9a #x36))
       (text (decode-coding-string bytes 'gb18030)))
  (unless (and (eq last-coding-system-used 'chinese-gb18030-dos)
               (equal text (string ?A 10 ?中 ?B #x80 #x10000 #x20000a #x22484c))
               (null (get-text-property 1 'charset text))
               (eq (get-text-property 2 'charset text) 'gb18030-2-byte)
               (eq (get-text-property 4 'charset text) 'gb18030-4-byte-bmp)
               (eq (get-text-property 5 'charset text) 'gb18030-4-byte-smp)
               (eq (get-text-property 6 'charset text) 'gb18030-4-byte-ext-1)
               (eq (get-text-property 7 'charset text) 'gb18030-4-byte-ext-2)
               (equal (encode-coding-string text 'gb18030-dos) bytes))
    (error "Mixed-width charset conversion or annotation failed")))
(let ((bytes (unibyte-string #x81 48 #xd6 #xd0 65 #x81 48 #x81)))
  (dolist (input (list bytes (string-to-multibyte bytes)))
    (let ((text (decode-coding-string input 'chinese-gb18030)))
      (unless (and (equal text (string #x3fff81 48 ?中 ?A #x3fff81 48 #x3fff81))
                   (eq (get-text-property 3 'charset text) 'gb18030-2-byte)
                   (null (get-text-property 4 'charset text))
                   (equal bytes (encode-coding-string text 'gb18030)))
        (error "Invalid or incomplete charset code lost input")))))

;; EUC-JP uses the primary two-byte charset, single-shift kana and
;; single-shift supplementary characters. Check the actual bytes and maps.
(let ((bytes (unibyte-string 65 13 10 #xa4 #xa2 #x8e #xb1 #x8f #xb0 #xa1)))
  (dolist (input (list bytes (string-to-multibyte bytes)))
    (let ((text (decode-coding-string input 'euc-jp)))
      (unless (and (equal text "A\nあｱ丂")
                   (eq last-coding-system-used 'japanese-iso-8bit-dos)
                   (eq (get-text-property 2 'charset text) 'japanese-jisx0208)
                   (eq (get-text-property 3 'charset text) 'katakana-jisx0201)
                   (eq (get-text-property 4 'charset text) 'japanese-jisx0212)
                   (equal bytes (encode-coding-string text 'euc-jp-dos)))
        (error "EUC-JP lost a character, shift or charset")))))
(let* ((bytes (unibyte-string #x8e #xe0 #xa4 #xa2 #x8f #xb0))
       (text (decode-coding-string bytes 'euc-jp)))
  (unless (and (equal text (string #x3fff8e #x3fffe0 ?あ #x3fff8f #x3fffb0))
               (equal bytes (encode-coding-string text 'euc-jp))
               (equal (encode-coding-string "¥" 'euc-jp) (unibyte-string 27 40 74 92 27 40 66))
               (equal (decode-coding-string (unibyte-string #xd6 #xd0) 'euc-cn) "中"))
    (error "EUC decoding lost raw bytes or reused the wrong charset")))

;; The Emacs 21 format has single- and double-byte position codes, with
;; an extra leading byte for private charset IDs.  Pin the priority for
;; characters representable in several charsets.
(let ((order (charset-priority-list))
      (bytes (unibyte-string 65 #x81 #xe9 #x86 #xeb 88 #x91 #xd7 #xd6
                             13 10 #x9a #xa1 #xa1 #x9d #xf6 #xa1 #xa4 32)))
  (unwind-protect
      (progn
        (set-charset-priority 'latin-iso8859-1 'greek-iso8859-7 'chinese-gb2312
                              'ipa 'chinese-cns11643-3)
        (dolist (input (list bytes (string-to-multibyte bytes)))
          (let ((text (decode-coding-string input 'emacs-mule)))
            (unless (and (equal text "AéλX字\nɪ亅 ")
                         (eq last-coding-system-used 'emacs-mule-dos)
                         (eq (get-text-property 1 'charset text) 'latin-iso8859-1)
                         (not (get-text-property 3 'charset text))
                         (eq (get-text-property 4 'charset text) 'chinese-gb2312)
                         (eq (get-text-property 6 'charset text) 'ipa)
                         (eq (get-text-property 7 'charset text) 'chinese-cns11643-3)
                         (equal bytes (encode-coding-string "AéλX字\nɪ亅😀" 'emacs-mule-dos)))
              (error "Emacs Mule lost a character, charset or EOL: %S" text)))))
    (apply #'set-charset-priority order)))
(let* ((bytes (unibyte-string #x91 #x81 #xe9 65 #x9a #xa1))
       (text (decode-coding-string bytes 'emacs-mule-unix)))
  (unless (and (equal text (string #x3fff91 ?é ?A #x3fff9a #x3fffa1))
               (equal bytes (encode-coding-string text 'emacs-mule)))
    (error "Malformed Emacs Mule bytes damaged adjacent text: %S" text)))

;; File lookups preserve match data and pass the original target to a
;; coding function, even when it carries the undecoded buffer.
(with-temp-buffer
  (setq-local case-fold-search t)
  (let* ((target (cons "sample.txt" (current-buffer)))
         (call (list 'insert-file-contents target nil 1 4 t))
         (choose (make-symbol "choose-coding"))
         (pair (cons 'utf-8 'raw-text))
         (file-coding-system-alist
          (list '("TXT" . binary) (cons "txt" choose) (cons "" pair))))
    (fset choose (lambda (args)
                   (unless (and case-fold-search (eq (cadr args) target) (equal args call))
                     (error "Wrong coding callback context"))
                   (setcar (cdr args) nil)
                   'utf-8))
    (unless (and (equal (apply #'find-operation-coding-system call) '(utf-8 . utf-8))
                 (eq (cadr call) target))
      (error "File coding callback failed"))
    (string-match "x" "ax")
    (let ((data (match-data)))
      (unless (and (eq (find-operation-coding-system 'write-region 1 4 "other") pair)
                   (equal data (match-data)))
        (error "File coding lookup lost the selected pair or match data")))))

(let ((process-coding-system-alist '(("tool" . binary)))
      (network-coding-system-alist '((80 . raw-text) ("http" . utf-8))))
  (unless (and (equal (find-operation-coding-system 'call-process "tool") '(binary . binary))
               (equal (find-operation-coding-system 'call-process-region 1 2 "tool")
                      '(binary . binary))
               (equal (find-operation-coding-system 'start-process "other" nil "tool")
                      '(binary . binary))
               (not (find-operation-coding-system 'start-process "tool" nil "other"))
               (equal (find-operation-coding-system 'open-network-stream "name" nil "host" 80)
                      '(raw-text . raw-text))
               (equal (find-operation-coding-system 'open-network-stream "name" nil "host" "http")
                      '(utf-8 . utf-8)))
    (error "Process or network coding lookup used the wrong target")))

(let ((file-coding-system-alist '(("unknown" . unregistered-coding) ("" . undecided))))
  (unless (and (condition-case nil (progn (find-operation-coding-system 'bad-operation "x") nil)
                 (error t))
               (condition-case nil (progn (find-operation-coding-system 'write-region 1 2) nil)
                 (error t))
               (condition-case nil
                   (progn (find-operation-coding-system 'insert-file-contents '("x" . 1)) nil)
                 (error t))
               (null (find-operation-coding-system 'insert-file-contents "unknown"))
               (equal (find-operation-coding-system 'insert-file-contents "x")
                      '(undecided . undecided)))
    (error "Invalid operation, coding selection or recovery")))

'coding-region-ok
