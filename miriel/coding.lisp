;;;; Character representation and byte conversion shared by all Miriel hosts.
(in-package #:miriel)

(defun el-check-char-code (index)
  ;; Emacs table indices include raw bytes and non-Unicode character sets.
  (unless (typep index '(integer 0 #x3fffff)) (el-wrong-type "characterp" index))
  index)

(def-el "max-char" (&optional unicode) (if unicode #x10ffff #x3fffff))

;; The top 128 character codes belong to the eight-bit charset. They
;; identify raw bytes in Lisp and are outside the host Unicode range.
(def-el "unibyte-char-to-multibyte" (ch)
  (el-check-char-code ch)
  (cond ((< ch 128) ch) ((< ch 256) (+ #x3fff00 ch))
        (t (el-error "Not a unibyte character: ~D" ch))))
(def-el "multibyte-char-to-unibyte" (ch)
  (el-check-char-code ch)
  (cond ((< ch 256) ch) ((>= ch #x3fff80) (- ch #x3fff00)) (t -1)))

(defun el-to-multibyte (string)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  ;; A high byte belongs to the eight-bit charset.  Even an ASCII-only
  ;; result needs the multibyte representation, including an empty one.
  (cond ((el-byte-string-p string)
         (map '(vector (unsigned-byte 32))
              (lambda (c) (if (< c 128) c (+ c #x3fff00))) string))
        ((or (el-wide-string-p string) (some (lambda (ch) (> (char-code ch) 127)) string))
         string)
        (t (map '(vector (unsigned-byte 32)) #'char-code string))))

(el-primitives ("string-to-multibyte" (string) el-to-multibyte))

;;; Each line-ending variant has its own aliases and shares the base's
;;; attribute list. The Elisp coding-system-get and coding-system-list
;;; functions use those identities directly.
(defstruct el-coding base category plist aliases eol)
(defvar *el-codings* (make-hash-table :test 'eq))
(el-defvar (el-intern "default-process-coding-system") nil)
(defvar *el-eol-types* (mapcar #'el-intern '("unix" "dos" "mac")))
(el-defvar (el-intern "coding-system-list") nil)
(el-defvar (el-intern "coding-system-alist") nil)
(el-put (el-intern "coding-system-error") (el-intern "error-conditions")
        (list (el-intern "coding-system-error") (el-intern "error")))

(defun el-coding (name)
  (or (gethash (or name (el-intern "no-conversion")) *el-codings*)
      (el-signal "coding-system-error" (list name))))

(defun el-eol-names (name)
  (map 'vector (lambda (type)
                 (el-intern (concatenate 'string (el-symbol-name name) "-" (el-symbol-name type))))
       *el-eol-types*))

(defun el-register-coding (name spec)
  (unless (gethash name *el-codings*)
    (let ((key (el-intern "coding-system-list")) (alist (el-intern "coding-system-alist")))
      (el-set key (cons name (el-value key)))
      (el-set alist (cons (list (copy-seq (el-symbol-name name))) (el-value alist)))))
  (setf (gethash name *el-codings*) spec)
  nil)

(def-el "define-coding-system-alias" (alias name)
  (el-check-symbol alias)
  (let* ((spec (el-coding name)) (eol (el-coding-eol spec)))
    (flet ((install (key target)
             (let ((aliases (el-coding-aliases target)))
               (el-list-length aliases)
               (unless (member key aliases) (nconc aliases (list key))))
             (el-register-coding key target)))
      (when (vectorp eol)
        (let ((subs (el-eol-names alias)))
          (dotimes (i 3) (install (aref subs i) (el-coding (aref eol i))))))
      (install alias spec))))

(def-el "coding-system-p" (name) (or (null name) (not (null (gethash name *el-codings*)))))
(def-el "check-coding-system" (name) (el-coding name) name)
(def-el "coding-system-base" (name) (el-coding-base (el-coding name)))
(def-el "coding-system-plist" (name) (el-coding-plist (el-coding name)))
(def-el "coding-system-aliases" (name) (el-coding-aliases (el-coding name)))
(def-el "coding-system-put" (name prop value)
  ;; The plist has a nonempty prefix so el-plist-put updates the shared list.
  (el-plist-put (el-coding-plist (el-coding name)) prop value)
  value)
(def-el "coding-system-eol-type" (name)
  (when (or (null name) (gethash name *el-codings*))
    (let ((eol (el-coding-eol (el-coding name))))
      (if (vectorp eol) (copy-seq eol) eol))))

(el-defvar (el-intern "locale-coding-system") (el-intern "utf-8-unix"))
(el-defvar (el-intern "last-coding-system-used") nil)
(defvar *el-coding-receiver* nil)

(defun el-install-coding (name category attrs eol)
  (let ((subs (unless eol (el-eol-names name))))
    (flet ((install (symbol ending)
             (el-register-coding symbol
               (make-el-coding :base name :category category :plist attrs
                               :aliases (list symbol) :eol ending))))
      (when subs (dotimes (i 3) (install (aref subs i) i)))
      (install name (or subs (position eol *el-eol-types*))))))

(defun install-standalone-codings ()
  ;; The editor instead registers these through Mule with its charset
  ;; descriptors. No editor tables are required for plain string conversion.
  (dolist (label '("utf-8" "utf-8-with-signature" "no-conversion" "iso-latin-1" "iso-latin-5" "iso-latin-9"))
    (let ((name (el-intern label)))
      (el-install-coding name nil (list (el-intern ":name") name)
                         (when (equal label "no-conversion") (el-intern "unix")))))
  (dolist (group '(("iso-latin-1" "iso-8859-1" "latin-1")
                   ("iso-latin-5" "iso-8859-9" "latin-5")
                   ("iso-latin-9" "iso-8859-15" "latin-9" "latin-0")))
    (dolist (alias (cdr group))
      (el-funcall (el-intern "define-coding-system-alias") (el-intern alias) (el-intern (car group))))))

;; Latin-5 and Latin-9 replace six and eight positions in Latin-1.
;; All three retain C1 controls and the distinction between raw bytes
;; and multibyte input that has already been decoded.
(defun el-latin-units (string encode changes)
  (if (and (el-byte-string-p string) (or encode (null changes)))
      (copy-seq string)
      (let ((bytes (first changes)) (chars (second changes))
            (units (make-array (length string) :element-type
                               (if encode '(unsigned-byte 8) '(unsigned-byte 32)))))
        (dotimes (i (length string) units)
          (let* ((code (el-string-code string i))
                 (raw (>= code #x3fff80))
                 (byte (if raw (- code #x3fff00) code)))
            (setf (aref units i)
                  (cond ((< code 160) code)
                        ((and encode raw) byte)
                        (encode
                         (let ((index (position code chars)))
                           (cond (index (aref bytes index))
                                 ((or (> code 255) (find code bytes)) 32)
                                 (t code))))
                        ((or raw (el-byte-string-p string))
                         (let ((index (position byte bytes))) (if index (aref chars index) byte)))
                        (t code))))))))

(defun el-utf8-encode (string &optional emacs)
  (cond ((el-byte-string-p string) (copy-seq string))
        ((and (el-wide-string-p string) (some (lambda (c) (> c #x10ffff)) string))
         ;; Preserve raw bytes. Only utf-8-emacs permits four- and
         ;; five-byte encodings of characters beyond Unicode.
         (let* ((size (loop for c across string
                            sum (cond ((>= c #x3fff80) 1)
                                      ((and emacs (> c #x10ffff)) (el-char-bytes c))
                                      (t (miricl-utf8:width (el-character c))))))
                (bytes (make-array size :element-type '(unsigned-byte 8))) (out 0))
           (loop for start = 0 then (1+ end)
                 for end = (position-if (lambda (c) (> c #x10ffff)) string :start start)
                 for part = (miricl-utf8:encode (el-string (subseq string start end)))
                 do (replace bytes part :start1 out) (incf out (length part))
                 while end do
                   (let ((c (aref string end)))
                     (if (>= c #x3fff80)
                         (progn (setf (aref bytes out) (- c #x3fff00)) (incf out))
                         (let ((width (el-char-bytes c)))
                           (loop for i downfrom (1- width) to 1 do
                             (setf (aref bytes (+ out i)) (logior #x80 (logand c #x3f)))
                             (setq c (ash c -6)))
                           (setf (aref bytes out) (logior (if (= width 4) #xf0 #xf8) c))
                           (incf out width)))))
           bytes))
        (t (miricl-utf8:encode (el-string string)))))

(defun el-utf8-decode (string)
  (cond ((el-byte-string-p string)
         (el-to-multibyte (miricl-utf8:decode string :invalid-byte-offset #x3fff00)))
        ((and (el-wide-string-p string) (some (lambda (c) (>= c #x3fff80)) string))
         (el-utf8-decode (el-utf8-encode string)))
        (t (el-to-multibyte (copy-seq string)))))

(defun el-utf16-encode (string little signature eol)
  ;; End-of-line conversion acts on characters, before byte ordering.
  (let* ((size (+ (if signature 1 0) (length string)
                  (loop for i below (length string) for c = (el-string-code string i)
                        count (or (<= #x10000 c #x10ffff) (and (= c 10) (eql eol 1))))))
         (bytes (make-array (* 2 size) :element-type '(unsigned-byte 8)))
         (pos 0))
    (flet ((emit (word)
             (setf (aref bytes (if little pos (1+ pos))) (logand word #xff)
                   (aref bytes (if little (1+ pos) pos)) (ash word -8))
             (incf pos 2)))
      (when signature (emit #xfeff))
      (dotimes (i (length string) bytes)
        (let ((c (el-string-code string i)))
          (cond ((or (> c #x10ffff) (and (>= c 128) (el-byte-string-p string))) (emit 32))
                ((>= c #x10000)
                 (decf c #x10000)
                 (emit (+ #xd800 (ash c -10)))
                 (emit (+ #xdc00 (logand c #x3ff))))
                ((= c 10) (when (eql eol 1) (emit 13)) (emit (if (eql eol 2) 13 10)))
                (t (emit c))))))))

(defun el-crlf (text encode)
  (with-output-to-string (out)
    (loop for start = 0 then (1+ end)
          for end = (position #\Newline text :start start)
          for cr = (and (not encode) end (> end start) (char= (char text (1- end)) #\Return))
          do (write-string text out :start start :end (if cr (1- end) end))
          while end do (when encode (write-char #\Return out)) (write-char #\Newline out))))

(defun el-detect-eol (text)
  ;; For a mix of LF and CRLF, leave the original text intact.
  (when (find #\Return text)
    (cond ((not (find #\Newline text)) 2)
          ((loop for i = (position #\Newline text) then (position #\Newline text :start (1+ i))
                 while i always (and (plusp i) (char= #\Return (char text (1- i))))) 1))))

(defun el-convert-eol (text eol encode)
  (case eol
    (1 (el-crlf text encode))
    (2 (if encode (substitute #\Return #\Newline text) (substitute #\Newline #\Return text)))
    (otherwise text)))

(defun el-code-string (string coding encode buffer)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (let* ((spec (el-coding coding))
         (base (el-coding-base spec))
         (signature (eq base (el-intern "utf-8-with-signature")))
         (changes (cond ((eq base (el-intern "iso-latin-5"))
                         '(#(208 221 222 240 253 254) #(286 304 350 287 305 351)))
                        ((eq base (el-intern "iso-latin-9"))
                         '(#(164 166 168 180 184 188 189 190) #(8364 352 353 381 382 338 339 376)))))
         (latin (or changes (eq base (el-intern "iso-latin-1"))))
         (eol (el-coding-eol spec))
         (used (or coding base))
         (result
           (cond ((not coding) (copy-seq string))
                 ((and encode (eq (el-plist-get (el-coding-plist spec) (el-intern ":coding-type"))
                                  (el-intern "utf-16")))
                  (let ((attrs (el-coding-plist spec)))
                    (el-utf16-encode string (eq (el-plist-get attrs (el-intern ":endian")) (el-intern "little"))
                                     (el-plist-get attrs (el-intern ":bom")) eol)))
                 ((and (eq base (el-intern "no-conversion")) (not encode))
                  (if (el-byte-string-p string) (copy-seq string) (el-to-multibyte (copy-seq string))))
                 ((or latin signature (eq base (el-intern "utf-8")) (eq base (el-intern "no-conversion"))
                      (and encode (eq base (el-intern "utf-8-emacs"))))
                  ;; CR and LF are ASCII, so transform their bytes even for
                  ;; strings containing non-Unicode Emacs raw characters.
                  (let ((bytes (cond (latin (el-latin-units string encode changes))
                                     ((and (not encode) (el-byte-string-p string)) string)
                                     (t (el-utf8-encode string (eq base (el-intern "utf-8-emacs")))))))
                    (when (and (not encode) signature (>= (length bytes) 3)
                               (= (aref bytes 0) #xef) (= (aref bytes 1) #xbb) (= (aref bytes 2) #xbf))
                      (setq bytes (subseq bytes 3)))
                    (when (or (eql eol 1) (eql eol 2)
                              (and (not encode) (vectorp eol) (find 13 bytes)))
                      (let ((text (el-string bytes)))
                        (when (vectorp eol)
                          (let ((detected (el-detect-eol text)))
                            (when detected (setq used (aref eol detected)))
                            (setq eol detected)))
                        (setq bytes (map (if (el-wide-string-p bytes)
                                            '(vector (unsigned-byte 32)) '(vector (unsigned-byte 8)))
                                         #'char-code
                                         (el-convert-eol text eol encode)))))
                    (cond ((and latin (not encode))
                           (if (el-wide-string-p bytes) bytes (el-to-multibyte (el-string bytes))))
                          ((not encode) (el-utf8-decode bytes))
                          (signature (concatenate '(vector (unsigned-byte 8)) #(#xef #xbb #xbf) bytes))
                          (t bytes))))
                 (t (el-error "Unsupported string coding system: ~A" (el-symbol-name coding))))))
    (el-set (el-intern "last-coding-system-used") used)
    (cond ((or (null buffer) (eq buffer t)) result)
          (*el-coding-receiver* (funcall *el-coding-receiver* buffer result))
          (t (el-wrong-type "bufferp" buffer)))))

(def-el "decode-coding-string" (string coding &optional nocopy buffer)
  (declare (ignore nocopy))
  (el-code-string string coding nil buffer))
(def-el "encode-coding-string" (string coding &optional nocopy buffer)
  (declare (ignore nocopy))
  (el-code-string string coding t buffer))

;; RFC 1321 compatibility for Elisp md5. Web Crypto doesn't supply this
;; digest. Consume a block at a time, synthesizing padding and bit length.
(defvar *el-md5-constants*
  ;; floor(2^32 * abs(sin(i+1))), independent of host math functions.
  #(#xd76aa478 #xe8c7b756 #x242070db #xc1bdceee #xf57c0faf #x4787c62a #xa8304613 #xfd469501
      #x698098d8 #x8b44f7af #xffff5bb1 #x895cd7be #x6b901122 #xfd987193 #xa679438e #x49b40821
      #xf61e2562 #xc040b340 #x265e5a51 #xe9b6c7aa #xd62f105d #x02441453 #xd8a1e681 #xe7d3fbc8
      #x21e1cde6 #xc33707d6 #xf4d50d87 #x455a14ed #xa9e3e905 #xfcefa3f8 #x676f02d9 #x8d2a4c8a
      #xfffa3942 #x8771f681 #x6d9d6122 #xfde5380c #xa4beea44 #x4bdecfa9 #xf6bb4b60 #xbebfbc70
      #x289b7ec6 #xeaa127fa #xd4ef3085 #x04881d05 #xd9d4d039 #xe6db99e5 #x1fa27cf8 #xc4ac5665
      #xf4292244 #x432aff97 #xab9423a7 #xfc93a039 #x655b59c3 #x8f0ccc92 #xffeff47d #x85845dd1
      #x6fa87e4f #xfe2ce6e0 #xa3014314 #x4e0811a1 #xf7537e82 #xbd3af235 #x2ad7d2bb #xeb86d391))

(defun el-md5-bytes (bytes)
  (let* ((size (length bytes)) (tail (- (* 64 (ceiling (+ size 9) 64)) 8))
         (words (make-array 16)) (result (make-array 16 :element-type '(unsigned-byte 8)))
         (a #x67452301) (b #xefcdab89) (c #x98badcfe) (d #x10325476))
    (flet ((octet (i)
             (cond ((< i size) (aref bytes i)) ((= i size) 128) ((< i tail) 0)
                   (t (ldb (byte 8 (* 8 (- i tail))) (* 8 size)))))
           (u32 (word) (logand #xffffffff word)))
      (loop for offset from 0 below tail by 64 do
        (dotimes (j 16)
          (let ((p (+ offset (* 4 j))))
            (setf (aref words j) (logior (octet p) (ash (octet (+ p 1)) 8)
                                         (ash (octet (+ p 2)) 16) (ash (octet (+ p 3)) 24)))))
        (let ((w a) (x b) (y c) (z d))
          (dotimes (i 64)
            (let* ((round (ash i -4))
                   (shift (aref #(7 12 17 22 5 9 14 20 4 11 16 23 6 10 15 21)
                                (+ (* 4 round) (logand i 3))))
                   (index (logand 15 (case round (0 i) (1 (+ 1 (* 5 i))) (2 (+ 5 (* 3 i))) (t (* 7 i)))))
                   (value (case round
                            (0 (logior (logand x y) (logandc2 z x)))
                            (1 (logior (logand z x) (logandc2 y z)))
                            (2 (logxor x y z))
                            (t (logxor y (logior x (lognot z))))))
                   (sum (u32 (+ w value (aref words index) (aref *el-md5-constants* i))))
                   (next (u32 (+ x (logior (ash sum shift) (ash sum (- shift 32)))))))
              (setq w z z y y x x next)))
          (setq a (u32 (+ a w)) b (u32 (+ b x)) c (u32 (+ c y)) d (u32 (+ d z))))))
    (loop for word in (list a b c d) for i from 0 by 4 do
      (dotimes (j 4) (setf (aref result (+ i j)) (ldb (byte 8 (* 8 j)) word))))
    result))

(defun el-hash-hex (bytes)
  (string-downcase (with-output-to-string (out)
                     (loop for byte across bytes do (format out "~2,'0X" byte)))))

(defvar *el-digest-buffer* nil)

(defun el-digest-input (object start end &optional coding noerror)
  ;; For strings GNU Emacs validates the range after encoding. For
  ;; buffers it takes the accessible characters first, then encodes.
  (let ((string (el-string-p object)))
    (multiple-value-bind (text default)
        (cond (string (values object nil))
              (*el-digest-buffer* (funcall *el-digest-buffer* object start end))
              (t (el-wrong-type "string-or-buffer-p" object)))
      (setq coding (or coding default))
      (when (and coding (not (gethash coding *el-codings*)))
        (if noerror (setq coding nil) (el-signal "coding-system-error" (list coding))))
      (let ((bytes
              (cond ((el-byte-string-p text) text)
                    ((or (not coding) (eq coding (el-intern "raw-text"))
                         (and string (stringp text) (every (lambda (ch) (< (char-code ch) 128)) text)))
                     (el-utf8-encode text))
                    (t (progv (list (el-intern "last-coding-system-used")) (list nil)
                         (el-code-string text coding t nil))))))
        (if (and string (or start end))
            (progn
              (dolist (index (list start end))
                (when (and index (not (integerp index))) (el-wrong-type "integerp" index)))
              (el-subseq bytes start end))
            bytes)))))

(def-el "md5" (object &optional start end coding-system noerror)
  (el-hash-hex (el-md5-bytes (el-digest-input object start end coding-system noerror))))
