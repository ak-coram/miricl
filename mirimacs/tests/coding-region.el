;;; Explicit coding with markers, text properties and buffer destinations.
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
      (let ((target (current-buffer)))
        (with-current-buffer source
          (unless (= 2 (decode-coding-region 1 4 'latin-9 target))
            (error "Wrong number of decoded characters")))
        (unless (and (= 1 (point)) (equal (buffer-string) (unibyte-string 226 130 172 10))
                     (= 1 (decode-coding-string (unibyte-string 195 169) 'utf-8 nil target))
                     (equal (buffer-string) (unibyte-string 195 169 226 130 172 10)))
          (error "Wrong bytes in unibyte destination"))))))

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

'coding-region-ok
