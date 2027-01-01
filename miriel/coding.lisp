;;;; Character representation and byte conversion shared by all Miriel hosts.
(in-package #:miriel)

(defun el-check-char-code (index)
  ;; Emacs table indices include raw bytes and non-Unicode character sets.
  (unless (typep index '(integer 0 #x3fffff)) (el-wrong-type "characterp" index))
  index)

(def-el "max-char" (&optional unicode) (if unicode #x10ffff #x3fffff))

;; WebAssembly stores multi-byte numbers in little-endian order.
(def-el "byteorder" () (char-code #\l))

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
  (setq string (el-check-string string))
  ;; A high byte belongs to the eight-bit charset.  Even an ASCII-only
  ;; result needs the multibyte representation, including an empty one.
  (cond ((el-byte-string-p string)
         (map '(vector (unsigned-byte 32))
              (lambda (c) (if (< c 128) c (+ c #x3fff00))) string))
        ((or (el-wide-string-p string) (some (lambda (ch) (> (char-code ch) 127)) string))
         string)
        (t (map '(vector (unsigned-byte 32)) #'char-code string))))

(el-primitives ("string-to-multibyte" (string) el-to-multibyte))

;; The older string-make functions preserve the object and its properties
;; when no conversion is needed, including a unibyte ASCII string.
(def-el "string-make-multibyte" (string)
  (let ((data (el-check-string string)))
    (if (and (el-byte-string-p data) (some (lambda (c) (>= c 128)) data))
        (el-to-multibyte data)
        string)))

(def-el "string-make-unibyte" (string)
  (let ((data (el-check-string string)))
    (if (el-multibyte-string-p data)
        (let ((out (make-array (length data) :element-type '(unsigned-byte 8))))
          (dotimes (i (length data) out)
            (setf (aref out i) (logand #xff (el-string-code data i)))))
        string)))

(def-el "byte-to-string" (byte)
  (unless (typep byte 'fixnum) (el-wrong-type "fixnump" byte))
  (unless (<= 0 byte 255) (el-error "Invalid byte"))
  (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte))

(defun el-character-octet (code unibyte)
  (cond ((or (< code 128) unibyte) code)
        ((>= code #x3fff80) (- code #x3fff00))))

(defun el-data-octet (string index)
  (el-character-octet (el-string-code string index) (el-byte-string-p string)))

(def-el "string-to-unibyte" (string)
  ;; ASCII-only CL strings already have unibyte semantics. Only the
  ;; eight-bit charset, not ordinary Latin-1 text, represents high bytes.
  (flet ((invalid (i) (el-error "Cannot convert character at index ~D to unibyte" i)))
    (cond ((el-byte-string-p (el-string-data string)) string)
          ((stringp string)
           (let ((i (position-if (lambda (c) (> (char-code c) 127)) string)))
             (if i (invalid i) string)))
          ((el-wide-string-p string)
           (let ((out (make-array (length string) :element-type '(unsigned-byte 8))))
             (dotimes (i (length string))
               (setf (aref out i) (or (el-data-octet string i) (invalid i))))
             out))
          (t (el-wrong-type "stringp" string)))))

(defun el-base64-encode (string url option)
  (setq string (el-check-string string))
  (let* ((alphabet (if url "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
                           "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
         (size (length string))
         (digits (if (and url option) (ceiling (* 4 size) 3) (* 4 (ceiling size 3))))
         (wrap (not (or url option)))
         (breaks (if (and wrap (plusp digits)) (floor (1- digits) 76) 0))
         (result (make-string (+ digits breaks) :initial-element #\=))
         (out 0))
    ;; 57 input bytes make one 76-character MIME line. Break before
    ;; the next group so no trailing newline is added.
    (loop for i from 0 below size by 3
          for n = (min 3 (- size i)) do
      (when (and wrap (plusp i) (zerop (mod i 57)))
        (setf (char result out) #\Newline)
        (incf out))
      (let ((bits 0))
        (dotimes (j n)
          (let ((byte (or (el-data-octet string (+ i j))
                          (el-error "Multibyte character in data for base64 encoding"))))
            (setq bits (logior bits (ash byte (- 16 (* 8 j)))))))
        (dotimes (j (1+ n))
          (setf (char result out) (char alphabet (ldb (byte 6 (- 18 (* 6 j))) bits)))
          (incf out))))
    result))

(defun el-base64-decode (string &optional url ignore-invalid)
  (setq string (el-check-string string))
  (let* ((size (length string))
         (bytes (make-array (floor (* 3 size) 4) :element-type '(unsigned-byte 8)))
         (out 0) (bits 0) (count 0) pad)
    (flet ((invalid () (el-error "Invalid base64 data")))
      (dotimes (i size)
        (let* ((c (el-string-code string i))
               (digit (cond ((<= 65 c 90) (- c 65))
                            ((<= 97 c 122) (- c 71))
                            ((<= 48 c 57) (+ c 4))
                            ((= c (if url 45 43)) 62)
                            ((= c (if url 95 47)) 63))))
          (cond ((member c '(9 10 12 13 32)))
                (pad (unless (= c 61) (invalid)) (setq pad nil))
                (digit
                 (setq bits (logior (ash bits 6) digit))
                 (incf count 6)
                 (when (>= count 8)
                   (decf count 8)
                   (setf (aref bytes out) (ash bits (- count))
                         bits (ldb (byte count 0) bits))
                   (incf out)))
                ;; GNU fns.c skips '=' with other non-alphabet characters
                ;; in permissive mode. Strict padding ends one group.
                (ignore-invalid)
                ((and (= c 61) (or (= count 4) (= count 2)))
                 (setq pad (= count 4) bits 0 count 0))
                (t (invalid)))))
      (when (or pad (= count 6) (and (plusp count) (not (or url ignore-invalid))))
        (invalid)))
    (if (= out (length bytes)) bytes (subseq bytes 0 out))))

(def-el "base64-encode-string" (string &optional no-line-break)
  (el-base64-encode string nil no-line-break))
(def-el "base64url-encode-string" (string &optional no-pad)
  (el-base64-encode string t no-pad))
(el-primitives ("base64-decode-string" (string &optional base64url ignore-invalid) el-base64-decode))

;;; CCL embeds program, conversion map and translation table indices in
;;; its code vectors.  GNU ccl.el also permits references to later names.
(defvar *el-ccl-programs* (make-array 32 :initial-element nil))
(el-defvar (el-intern "code-conversion-map-vector") (make-array 16 :initial-element nil))
(el-defvar (el-intern "translation-hash-table-vector") nil)

(defun el-ccl-index (symbol property)
  (let ((id (el-get symbol property)))
    (and (typep id '(unsigned-byte 31)) id)))

(defun el-resolve-ccl-program (code)
  ;; Return a private copy, :UNRESOLVED for forward references, or NIL
  ;; for malformed input.  Check every word even after a forward reference.
  (when (and (el-vector-p code) (> (length code) 2))
    (let ((copy (copy-seq code)) unresolved)
      (dotimes (i (length copy))
        (let* ((word (aref copy i))
               (id (cond ((typep word '(signed-byte 32)) word)
                         ((and (consp word) (el-symbol-p (car word)) (el-symbol-p (cdr word)))
                          (el-ccl-index (car word) (cdr word)))
                         ((el-symbol-p word)
                          (or (el-ccl-index word (el-intern "translation-table-id"))
                              (el-ccl-index word (el-intern "code-conversion-map-id"))
                              (el-ccl-index word (el-intern "ccl-program-idx"))))
                         (t (return-from el-resolve-ccl-program nil)))))
          (if id (setf (aref copy i) id) (setq unresolved t))))
      (when (and (typep (aref copy 0) '(unsigned-byte 31))
                 (integerp (aref copy 1)) (<= 0 (aref copy 1) (length code)))
        (if unresolved :unresolved copy)))))

(defun el-register-ccl-entry (name value &optional maps)
  (let ((table (if maps (el-value maps) *el-ccl-programs*)))
    (unless (el-vector-p table) (el-error "Invalid code-conversion-map-vector"))
    (loop for i from 0
          do (when (= i (length table))
               (let ((size (+ i (max 1 (ash i -1)))))
                 (setq table (replace (make-array size :initial-element nil) table)))
               (if maps (el-set maps table nil) (setq *el-ccl-programs* table)))
             (let ((entry (aref table i)))
               (cond ((not (consp entry))
                      (setf (aref table i) (cons name value))
                      (unless maps (el-put name (el-intern "ccl-program-idx") i))
                      (return i))
                     ((el-eq name (car entry))
                      (setf (cdr entry) value)
                      (return i)))))))

(def-el "register-ccl-program" (name ccl-prog)
  (el-check-symbol name)
  (when ccl-prog
    (unless (el-vector-p ccl-prog) (el-wrong-type "vectorp" ccl-prog))
    (let ((code (el-resolve-ccl-program ccl-prog)))
      (unless code (el-error "Error in CCL program"))
      (unless (eq code :unresolved) (setq ccl-prog code))))
  (el-register-ccl-entry name ccl-prog))

(def-el "ccl-program-p" (object)
  (if (el-symbol-p object)
      (let ((id (el-ccl-index object (el-intern "ccl-program-idx"))))
        (and id (< id (length *el-ccl-programs*))))
      (vectorp (el-resolve-ccl-program object))))

(def-el "register-code-conversion-map" (symbol map)
  (el-check-symbol symbol)
  (unless (el-vector-p map) (el-wrong-type "vectorp" map))
  (let ((index (el-register-ccl-entry symbol map (el-intern "code-conversion-map-vector"))))
    (el-put symbol (el-intern "code-conversion-map") map)
    (el-put symbol (el-intern "code-conversion-map-id") index)))

;;; Each line-ending variant has its own aliases and shares the base's
;;; attribute list. The Elisp coding-system-get and coding-system-list
;;; functions use those identities directly.
(defstruct el-coding base category plist aliases eol)
(defvar *el-codings* (make-hash-table :test 'eq))
(el-defvar (el-intern "default-process-coding-system")
           (cons (el-intern "utf-8-unix") (el-intern "utf-8-unix")))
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
(def-el-direct "coding-system-base" (name) (el-coding-base (el-coding name)))
(def-el-direct "coding-system-plist" (name) (el-coding-plist (el-coding name)))
(def-el-direct "coding-system-aliases" (name) (el-coding-aliases (el-coding name)))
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
(defvar *el-coding-filter* nil)
(el-defvar (el-intern "inhibit-null-byte-detection") nil)
(el-defvar (el-intern "inhibit-eol-conversion") nil)

;; The editor populates these categories through Mule. String decoding
;; in a standalone Miriel instance uses the same priority order.
(defvar *el-category-codings* (make-hash-table :test 'eq))
(defvar *el-category-order*
  (mapcar (lambda (s) (el-intern (concatenate 'string "coding-category-" s)))
          '("iso-7" "iso-7-tight" "iso-8-1" "iso-8-2" "iso-7-else" "iso-8-else"
            "utf-8-auto" "utf-8" "utf-8-sig" "utf-16-auto" "utf-16-be" "utf-16-le"
            "utf-16-be-nosig" "utf-16-le-nosig" "charset" "sjis" "big5" "ccl"
            "emacs-mule" "raw-text" "undecided")))
(el-defvar (el-intern "coding-category-list") (copy-list *el-category-order*))
(dolist (category *el-category-order*) (el-defvar category (el-intern "no-conversion")))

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

(defun el-install-coding (name category attrs eol)
  (unless (gethash category *el-category-codings*)
    (setf (gethash category *el-category-codings*) name))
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
  (loop for (label group) in '(("utf-8" "utf-8") ("utf-8-emacs" "utf-8")
                               ("utf-8-with-signature" "utf-8-sig") ("utf-8-auto" "utf-8-auto")
                               ("undecided" "undecided") ("prefer-utf-8" "undecided")
                               ("raw-text" "raw-text") ("no-conversion" "raw-text")
                               ("no-conversion-multibyte" "raw-text")
                               ("iso-latin-1" "charset") ("iso-latin-5" "charset")
                               ("iso-latin-9" "charset")
                               ("utf-16le" "utf-16-le-nosig") ("utf-16be" "utf-16-be-nosig")
                               ("utf-16le-with-signature" "utf-16-le")
                               ("utf-16be-with-signature" "utf-16-be") ("utf-16" "utf-16-auto"))
        for name = (el-intern label)
        for category = (el-intern (concatenate 'string "coding-category-" group))
        for attrs = (list (el-intern ":name") name (el-intern ":category") category)
        do (cond ((equal label "prefer-utf-8")
                  (setq attrs (list* (el-intern ":coding-type") (el-intern "undecided")
                                     (el-intern ":prefer-utf-8") t attrs)))
                 ((member group '("utf-8" "charset" "raw-text" "undecided") :test #'equal)
                  (setq attrs (list* (el-intern ":ascii-compatible-p") t attrs))))
           (when (search "utf-16" label)
             (setq attrs
                   (list* (el-intern ":coding-type") (el-intern "utf-16")
                          (el-intern ":endian") (el-intern (if (search "16le" label) "little" "big"))
                          (el-intern ":bom") (if (equal label "utf-16")
                                                 (cons (el-intern "utf-16le-with-signature")
                                                       (el-intern "utf-16be-with-signature"))
                                                 (not (null (search "-with-signature" label))))
                          attrs)))
           (when (equal group "raw-text")
             (setq attrs (list* (el-intern ":coding-type") (el-intern "raw-text")
                                (el-intern ":for-unibyte") (not (equal label "no-conversion-multibyte"))
                                attrs)))
           (el-install-coding name category attrs
                              (when (search "no-conversion" label) (el-intern "unix"))))
  (el-funcall (el-intern "set-coding-system-priority")
              (el-intern "utf-8") (el-intern "iso-latin-1") (el-intern "raw-text"))
  (dolist (group '(("utf-8-emacs-unix" "emacs-internal")
                   ("no-conversion" "binary")
                   ("utf-16le-with-signature" "utf-16-le")
                   ("utf-16be-with-signature" "utf-16-be")
                   ("iso-latin-1" "iso-8859-1" "latin-1")
                   ("iso-latin-5" "iso-8859-9" "latin-5")
                   ("iso-latin-9" "iso-8859-15" "latin-9" "latin-0")))
    (dolist (alias (cdr group))
      (el-funcall (el-intern "define-coding-system-alias") (el-intern alias) (el-intern (car group))))))

;; Standalone Latin-5 and Latin-9 replace six and eight positions in
;; Latin-1. The editor supplies the actual Mule charset maps instead.
(defun el-latin-codec (spec encode)
  (let ((base (el-coding-base spec)))
    (multiple-value-bind (name bytes chars)
        (cond ((eq base (el-intern "iso-latin-1")) "iso-8859-1")
              ((eq base (el-intern "iso-latin-5"))
               (values "iso-8859-9" #(208 221 222 240 253 254) #(286 304 350 287 305 351)))
              ((eq base (el-intern "iso-latin-9"))
               (values "iso-8859-15" #(164 166 168 180 184 188 189 190) #(8364 352 353 381 382 338 339 376)))
              (t (el-error "Unsupported string coding system: ~A" (el-symbol-name base))))
      (if encode
          (lambda (c)
            (let ((i (position c chars)))
              (cond (i (aref bytes i))
                    ((and (< c 256) (not (find c bytes))) c))))
          (let ((charset (el-intern name)))
            (lambda (byte source index)
              (declare (ignore source index))
              (let ((i (position byte bytes)))
                (values (if i (aref chars i) byte) 1 charset))))))))

(defvar *el-charset-codec* #'el-latin-codec)

(defun el-utf8-encode (string &optional emacs)
  (setq string (el-string-data string))
  (cond ((and (el-byte-string-p string) (not (eq emacs :internal))) (copy-seq string))
        ((or (el-wide-string-p string) (el-byte-string-p string))
         ;; Encode the character codes directly. Scalar runs use the
         ;; same lead and continuation bytes as extended characters.
         ;; A unibyte buffer uses one character per octet, 0 through 255.
         ;; A raw byte is emitted directly to a file. Inside an Emacs
         ;; multibyte string it uses a two-byte C0/C1 escape instead.
         (let* ((internal (eq emacs :internal))
                (size (loop for c across string
                            sum (if (or (< c 128) (and (not internal) (>= c #x3fff80)))
                                    1 (el-char-bytes c))))
                (bytes (make-array size :element-type '(unsigned-byte 8))) (out 0))
           (loop for c across string do
             ;; Only Emacs encodings accept extended character codes.
             ;; Check the actual value being written, even after sizing.
             (when (> c #x10ffff)
               (if (or emacs (>= c #x3fff80)) (el-check-char-code c) (el-character c)))
             (cond ((< c 128) (setf (aref bytes out) c) (incf out))
                   ((and (>= c #x3fff80) (not internal))
                    (setf (aref bytes out) (- c #x3fff00)) (incf out))
                   (t (let ((width (el-char-bytes c)))
                        (when (>= c #x3fff80) (setq c (logand c #x7f)))
                        (loop for i downfrom (1- width) to 1 do
                          (setf (aref bytes (+ out i)) (logior #x80 (logand c #x3f)))
                          (setq c (ash c -6)))
                        (setf (aref bytes out) (logior (ecase width (2 #xc0) (3 #xe0) (4 #xf0) (5 #xf8)) c))
                        (incf out width)))))
           (unless (= size out) (error "Text changed during UTF-8 encoding."))
           bytes))
        (t (miricl-utf8:encode (el-string string)))))

(defun el-multibyte-width (lead)
  (cond ((< lead #x80) 1) ((< lead #xe0) 2) ((< lead #xf0) 3)
        ((< lead #xf8) 4) (t 5)))

(defun el-extended-code (part i mode)
  ;; Internal text uses C0/C1 for raw bytes (character.h:BYTE8_STRING).
  ;; External UTF-8 data treats them as two individual invalid octets.
  ;; Reinterpreting bytes accepts Emacs extensions, except for
  ;; five-byte encodings of eight-bit characters (character.h).
  (let* ((lead (- (aref part i) #x3fff00))
         (width (el-multibyte-width lead))
         (code (logand lead (ash #x7f (- width)))))
    (when (and (or (and (member mode '(t :encode)) (<= #xc0 lead #xc1))
                   (and mode (= lead #xed)) (<= #xf4 lead #xf8))
               (<= (+ i width) (length part)))
      (loop for j from (1+ i) below (+ i width) for tail = (aref part j) do
        (unless (<= #x3fff80 tail #x3fffbf) (return-from el-extended-code nil))
        (setq code (+ (ash code 6) (logand tail #x3f))))
      (cond ((= width 2) (values (+ code #x3fff80) 2))
            ;; Surrogate code units survive in Emacs text. When reading
            ;; external UTF-8 they remain three separate invalid bytes.
            ((= width 3) (when (<= #xd800 code #xdfff) (values code width)))
            ((<= (if (= width 4) #x110000 #x200000) code (if mode #x3fff7f #x3fffff))
             (values code width))))))

(defun el-decode-emacs-utf8 (data start end &optional mode)
  ;; MODE is T for the internal text store, :reinterpret for a change
  ;; of representation, :encode for a unibyte source of consume_chars,
  ;; and NIL for an external coding system.
  ;; Ordinary UTF-8 takes the fast path. For other input, only the
  ;; non-UTF-8 octets still need decoding. A malformed external lead
  ;; consumes just that byte, leaving the following text intact.
  (let ((part (miricl-utf8:decode data :start start :end end :invalid-byte-offset #x3fff00)))
    (if (stringp part) part
        (loop with i = 0 and out = 0
              while (< i (length part)) for code = (aref part i) do
                (when (> code #x10ffff)
                  (multiple-value-bind (decoded width) (el-extended-code part i mode)
                    (cond (decoded (setq code decoded) (incf i (1- width)))
                          ((eq mode t) (el-error "Invalid internal multibyte sequence at ~D" i)))))
                (setf (aref part out) code)
                (incf i) (incf out)
              finally (return (if (= out (length part)) part (subseq part 0 out)))))))

(defun el-as-multibyte (string)
  (setq string (el-string-data string))
  (el-to-multibyte
   (if (el-byte-string-p string)
       (el-decode-emacs-utf8 string 0 (length string) :reinterpret)
       string)))

(defun el-as-unibyte (string)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (if (el-multibyte-string-p string) (el-utf8-encode string t) string))

(el-primitives
 ("string-as-multibyte" (string) el-as-multibyte)
 ("string-as-unibyte" (string) el-as-unibyte))

(defun el-widen-ascii (bytes)
  ;; Even empty ASCII text needs multibyte storage after decoding.
  (replace (make-array (length bytes) :element-type '(unsigned-byte 32)) bytes))

(defun el-utf8-decode (string)
  (cond ((el-byte-string-p string)
         ;; A high byte produces either a non-ASCII character or a
         ;; raw byte in a wide vector. Both are already multibyte.
         (if (loop for byte across string always (< byte 128))
             (el-widen-ascii string)
             (el-decode-emacs-utf8 string 0 (length string))))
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

(defun el-utf16-decode (string coding little bom eol)
  ;; A multibyte source can mix already-decoded characters and raw bytes.
  ;; Follow decode_coding_utf_16, including an odd trailing byte and
  ;; unpaired surrogates, without asking the host to decode invalid text.
  (let* ((n (length string)) (i 0) high
         (text (make-array n :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0)))
    (flet ((octet (index) (when (< index n) (el-data-octet string index)))
           (emit (code) (vector-push-extend code text)))
      (when bom
        (let ((a (octet 0)) (b (octet 1)))
          (when (or (and (eql a #xfe) (eql b #xff)) (and (eql a #xff) (eql b #xfe)))
            (when (consp bom)
              (setq little (= a 255) coding (if little (car bom) (cdr bom))))
            (when (= a (if little 255 254)) (setq i 2)))))
      (loop while (< i n)
            for a = (octet i) for b = (octet (1+ i))
            do (cond ((null a) (emit (el-string-code string i)) (incf i))
                     ((null b) (emit (if (< a 128) a (+ a #x3fff00))) (incf i))
                     (t
                      (incf i 2)
                      (let ((word (if little (+ a (ash b 8)) (+ (ash a 8) b))))
                        (cond ((and high (<= #xdc00 word #xdfff))
                               (emit (+ #x10000 (ash (- high #xd800) 10) (- word #xdc00)))
                               (setq high nil))
                              (t
                               (when high
                                 (emit (if little (logand high #xff) (ash high -8)))
                                 (emit (if little (ash high -8) (logand high #xff))))
                               (if (<= #xd800 word #xdbff) (setq high word) (emit word)))))))))
    ;; Detect and translate line endings on code units, not on bytes.
    (when (vectorp eol)
      (let ((cr (position 13 text)) (lf (position 10 text)))
        (setq eol (cond ((not cr) (and lf 0))
                        ((not lf) 2)
                        ((and (= (count 13 text) (count 10 text))
                              (loop for index from 0 below (length text)
                                    always (or (/= (aref text index) 10)
                                               (and (plusp index) (= (aref text (1- index)) 13)))))
                         1)
                        (t 0)))
        (when eol (setq coding (aref (el-coding-eol (el-coding coding)) eol)))))
    (let ((end 0))
      (dotimes (j (length text))
        (let ((c (aref text j)))
          (unless (and (eql eol 1) (= c 13) (< (1+ j) (length text)) (= 10 (aref text (1+ j))))
            (setf (aref text end) (if (and (eql eol 2) (= c 13)) 10 c))
            (incf end))))
      (values (subseq text 0 end) coding))))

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

(defun el-byte-eol (bytes)
  ;; A stray CR in DOS text is data. A bare LF mixed with CRLF
  ;; instead makes decode_eol preserve the original endings.
  (let ((cr (position 13 bytes)) (lf (position 10 bytes)))
    (cond ((null cr) (and lf 0))
          ((null lf) 2)
          ((loop for i = lf then (position 10 bytes :start (1+ i))
                 while i always (and (plusp i) (= (aref bytes (1- i)) 13)))
           1)
          (t 0))))

(defun el-convert-unit-eol (units eol encode &optional charset-runs)
  ;; A decoded charset can contain raw bytes outside the host character
  ;; range. Keep both bytes and decoded characters in their own vectors.
  (case eol
    (1
     (let* ((size (length units))
            (out (make-array (if encode (+ size (count 10 units)) size)
                             :element-type (array-element-type units)))
            (pending (reverse charset-runs)) (end 0))
       (dotimes (i size)
         ;; Relocate freshly decoded charset boundaries as CRLF shrinks.
         (when (and pending (= i (caar pending)))
           (setf (caar pending) end)
           (pop pending))
         (let ((c (aref units i)))
           (when (and encode (= c 10))
             (setf (aref out end) 13)
             (incf end))
           (unless (and (not encode) (= c 13) (< (1+ i) size) (= (aref units (1+ i)) 10))
             (setf (aref out end) c)
             (incf end))))
       (if (= end (length out)) out (subseq out 0 end))))
    (2 (if encode (substitute 13 10 units) (substitute 10 13 units)))
    (otherwise units)))

(defun el-coding-ending (name ending)
  (let ((variants (el-coding-eol (el-coding name))))
    (if (and (integerp ending) (vectorp variants)) (aref variants ending) name)))

(defun el-encode-charset-string (string spec convert eol finish prefer)
  ;; consume_chars recognizes valid internal sequences even in a
  ;; unibyte source. Other high bytes pass through verbatim.
  (when (el-byte-string-p string)
    (setq string (el-decode-emacs-utf8 string 0 (length string) :encode)))
  (let* ((default (or (el-plist-get (el-coding-plist spec) (el-intern ":default-char")) 32))
         (fallback (logand 255 (el-check-char-code default)))
         (runs (and prefer (reverse (el-string-runs string))))
         (bytes (make-array (length string) :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (flet ((emit (c)
             (multiple-value-bind (code width)
                 (cond ((null c) (funcall finish))
                       ((>= c #x3fff80) (- c #x3fff00))
                       (t (funcall convert c)))
               (loop for i downfrom (1- (or width 1)) to 0
                     do (vector-push-extend (ldb (byte 8 (* i 8)) (or code fallback)) bytes)))))
      (dotimes (i (length string))
        ;; A decoded character can belong to several encodable charsets.
        ;; Pass the original charset to encoders that honor this preference.
        (when (and runs (= (caar runs) i))
          (funcall prefer (el-plist-get (cdr (pop runs)) (el-intern "charset"))))
        (let ((c (el-string-code string i)))
          ;; Only a newline character is subject to EOL conversion.
          (when (= c 10) (case eol (1 (emit 13)) (2 (setq c 13))))
          (emit c)))
      ;; Stateful encoders may need to restore the initial designation.
      (when finish (emit nil)))
    (subseq bytes 0)))

(defun el-decode-charset-string (string coding convert eol unibyte)
  (let* ((size (length string)) (units (make-array size :element-type '(unsigned-byte 32)))
         (i 0) (out 0) (extra 0) last runs)
    (loop while (< i size) for byte = (el-data-octet string i) do
      (multiple-value-bind (c width charset)
          ;; The DOS decoder needs one byte of lookahead after CR.
          (cond ((and (eql eol 1) (eql byte 13) (= (1+ i) size)) :incomplete)
                (byte (funcall convert byte string i)))
        ;; A truncated final code stays raw and outside the last annotation.
        (when (eq c :incomplete)
          (when runs (push (list out) runs))
          (setq c nil width (- size i)))
        (unless width (setq width 1))
        ;; An explicit ASCII designation ends the previous charset run.
        ;; A decoder may also identify the charset of an unmapped code.
        (when (eq charset :ascii)
          (when last (push (list out) runs))
          (setq last nil charset nil))
        (when (and charset (not (eq charset last)))
          (when (and (null runs) (plusp out)) (push (list 0) runs))
          (push (list out (el-intern "charset") charset) runs)
          (setq last charset))
        (cond ((eq c :designation)) ; changes decoder state without producing text
              (c (setf (aref units out) c) (incf out))
              ;; Preserve every byte of a complete but unmapped sequence.
              ;; Its trailing bytes cannot begin another character.
              (t (loop for j from i below (+ i width) do
                   (setf (aref units out) (el-multibyte-code string j))
                   (incf out))))
        (incf i width)))
    (when (< out size) (setq units (subseq units 0 out)))
    (when (vectorp eol)
      (setq eol (el-byte-eol units) coding (el-coding-ending coding eol)))
    ;; coding.c:produce_annotation counts decoded characters even when
    ;; the destination stores their individual bytes.  End the final run
    ;; at that count before decode_eol deletes CRs at buffer positions.
    (when unibyte
      (setq units (el-utf8-encode units t)
            extra (- (length units) out))
      (when (and (plusp extra) (cdar runs)) (push (list out) runs)))
    (setq units (el-convert-unit-eol units eol nil runs))
    (when runs (el-store-string-runs units runs))
    (values units coding (- (length units) extra))))

(defun el-convert-charset-string (string coding spec encode eol unibyte)
  (multiple-value-bind (convert finish prefer) (funcall *el-charset-codec* spec encode)
    (if encode (values (el-encode-charset-string string spec convert eol finish prefer) coding)
        (el-decode-charset-string string coding convert eol unibyte))))

(defun el-detect-byte-codings (bytes &optional prefer-utf-8)
  ;; Only nominate decoders available in this runtime. In particular,
  ;; high bytes in the C1 range are not evidence of Latin-1 text.
  (cond ((and (not (el-value (el-intern "inhibit-null-byte-detection"))) (find 0 bytes))
         (list (el-intern "no-conversion")))
        ((loop for byte across bytes always (< byte 128)) (list (el-intern "undecided")))
        (t
         (let* ((text (el-decode-emacs-utf8 bytes 0 (length bytes)))
                (utf8 (or (stringp text) (not (some (lambda (c) (>= c #x3fff80)) text))))
                ;; A preference keeps the user's order among UTF-8
                ;; variants, including how to interpret a signature.
                (latin (and (not (and utf8 prefer-utf-8))
                            (not (some (lambda (c) (<= 128 c 159)) bytes))))
                (candidates
                  (loop for category in *el-category-order*
                        for base = (gethash category *el-category-codings*)
                        when (or (and utf8 (member base (list (el-intern "utf-8") (el-intern "utf-8-emacs")
                                                             (el-intern "utf-8-auto"))))
                                 (and latin (member base (list (el-intern "iso-latin-1")
                                                              (el-intern "iso-latin-5")
                                                              (el-intern "iso-latin-9")))))
                          collect (let ((alias (el-value category)))
                                    (if (and (gethash alias *el-codings*)
                                             (eq base (el-coding-base (el-coding alias))))
                                        alias base)))))
           (if (and latin candidates) candidates
               (nconc candidates (list (el-intern "raw-text"))))))))

(defun el-detect-coding-string (string &optional highest)
  (setq string (el-check-string string))
  (let* ((bytes (if (el-byte-string-p string) string (el-utf8-encode string t)))
         (choices (el-detect-byte-codings bytes))
         (ending (el-byte-eol bytes)))
    (if highest (el-coding-ending (first choices) ending)
        (mapcar (lambda (name) (el-coding-ending name ending)) choices))))

(el-primitives ("detect-coding-string" (string &optional highest) el-detect-coding-string))

(defun el-auto-decoder (bytes base ending prefer-utf-8)
  ;; Unlike detect-coding-string, explicit decoding recognizes a UTF-16
  ;; signature before treating embedded zero bytes as binary data.
  (el-coding-ending
   (cond ((eq base (el-intern "utf-8-auto"))
          (el-intern (if (and (>= (length bytes) 3)
                              (= (aref bytes 0) #xef) (= (aref bytes 1) #xbb) (= (aref bytes 2) #xbf))
                         "utf-8-with-signature" "utf-8")))
         ((and (>= (length bytes) 2) (= 255 (aref bytes 0)) (= 254 (aref bytes 1)))
          (el-intern "utf-16le-with-signature"))
         ((and (>= (length bytes) 2) (= 254 (aref bytes 0)) (= 255 (aref bytes 1)))
          (el-intern "utf-16be-with-signature"))
         (t (let ((choice (first (el-detect-byte-codings bytes prefer-utf-8))))
              ;; With only ASCII, retain the original undecided system.
              (if (eq choice (el-intern "undecided")) base choice))))
   ending))

(defun el-iso-2022-ascii-p (string attrs encode)
  ;; ISO 2022 is stateful even with seven-bit input. Plain text in the
  ;; initial ASCII designation needs only EOL conversion. Never consume
  ;; a shift, escape sequence or non-ASCII byte as ordinary text.
  (let* ((registers (el-plist-get attrs (el-intern ":designation")))
         (g0 (and (vectorp registers) (plusp (length registers)) (aref registers 0))))
    (and (eq (if (consp g0) (car g0) g0) (el-intern "ascii"))
         (not (el-plist-get attrs (el-intern (if encode ":pre-write-conversion" ":post-read-conversion"))))
         (not (el-plist-get attrs (el-intern (if encode ":encode-translation-table" ":decode-translation-table"))))
         (loop for i below (length string) for c = (el-string-code string i)
               always (or (<= 32 c 126) (member c '(9 10 13)))))))

(defun el-convert-octets (string coding spec encode eol region)
  (let* ((attrs (el-coding-plist spec))
         (type (el-plist-get attrs (el-intern ":coding-type")))
         (base (el-coding-base spec))
         (auto (eq base (el-intern "utf-8-auto")))
         (undecided (eq (el-coding-category spec) (el-intern "coding-category-undecided")))
         (prefer-utf-8 (and undecided (el-plist-get attrs (el-intern ":prefer-utf-8"))))
         (raw (eq base (el-intern "raw-text")))
         (signature (or auto (eq base (el-intern "utf-8-with-signature"))))
         (used coding)
         (result
           (cond ((or (eq (el-coding-category spec) (el-intern "coding-category-charset"))
                      (eq (el-coding-category spec) (el-intern "coding-category-emacs-mule"))
                      (eq (el-coding-category spec) (el-intern "coding-category-iso-7"))
                      (eq (el-coding-category spec) (el-intern "coding-category-iso-8-2")))
                  (return-from el-convert-octets
                    (el-convert-charset-string string coding spec encode eol (eq region :unibyte))))
                 ((and (not encode) (or undecided auto))
                  (let* ((bytes (if (el-byte-string-p string) string (el-utf8-encode string t)))
                         (choice (el-auto-decoder bytes base eol prefer-utf-8)))
                    (unless (eq (el-coding-base (el-coding choice)) base)
                      (return-from el-convert-octets (el-convert-string bytes choice nil region)))
                    ;; Pure ASCII can leave the coding system undecided.
                    (when (vectorp eol)
                      (setq eol (and (or region prefer-utf-8 (find 13 bytes)) (el-byte-eol bytes))
                            used (el-coding-ending base eol)))
                    (el-widen-ascii (el-convert-unit-eol bytes eol nil))))
                 ((eq type (el-intern "utf-16"))
                  (let* ((little (eq (el-plist-get attrs (el-intern ":endian")) (el-intern "little")))
                         (bom (el-plist-get attrs (el-intern ":bom"))))
                    (if encode
                        (el-utf16-encode string little bom eol)
                        (multiple-value-bind (text detected) (el-utf16-decode string coding little bom eol)
                          (setq used detected)
                          text))))
                 ((eq base (el-intern "no-conversion-multibyte"))
                  (if encode (el-utf8-encode string t) (el-to-multibyte (copy-seq string))))
                 ((and (eq base (el-intern "no-conversion")) (not encode))
                  (if (el-byte-string-p string) (copy-seq string) (el-to-multibyte (copy-seq string))))
                 ((or raw undecided signature (eq base (el-intern "no-conversion"))
                      (eq (el-coding-category spec) (el-intern "coding-category-utf-8"))
                      (and (eq type (el-intern "iso-2022")) (el-iso-2022-ascii-p string attrs encode)))
                  ;; CR and LF are ASCII, so transform their bytes even for
                  ;; strings containing non-Unicode Emacs raw characters.
                  (let ((bytes (if (and (not encode) (el-byte-string-p string)) string
                                   (el-utf8-encode string t))))
                    (when (and (not encode) signature (>= (length bytes) 3)
                               (= (aref bytes 0) #xef) (= (aref bytes 1) #xbb) (= (aref bytes 2) #xbf))
                      (setq bytes (subseq bytes 3)))
                    (when (and (not encode) (vectorp eol))
                      (setq eol (el-byte-eol bytes) used (el-coding-ending coding eol)))
                    (setq bytes (el-convert-unit-eol bytes eol encode))
                    (cond ((and raw (not encode))
                           (if (loop for byte across bytes always (< byte 128))
                               (el-widen-ascii bytes) (copy-seq bytes)))
                          ((not encode) (el-utf8-decode bytes))
                          (signature (concatenate '(vector (unsigned-byte 8)) #(#xef #xbb #xbf) bytes))
                          (t bytes))))
                 (t (el-error "Unsupported string coding system: ~A" (el-symbol-name coding))))))
    (values result used)))

(defun el-convert-string (string coding encode &optional region nocopy)
  ;; REGION requests full conversion even for ASCII. A :BUFFER or
  ;; :UNIBYTE destination also receives any pending post-read hook.
  (let* ((original string)
         (string (el-check-string string))
         (spec (el-coding coding))
         (attrs (el-coding-plist spec))
         (eol (unless (el-value (el-intern "inhibit-eol-conversion")) (el-coding-eol spec))))
    (unless coding
      (return-from el-convert-string (values (if nocopy original (el-subseq string)) (el-coding-base spec))))
    ;; code_convert_string allows the ASCII shortcut only for a string
    ;; result. Mule clears :ascii-compatible-p for both UTF-7 variants.
    (when (and (not region) (el-plist-get attrs (el-intern ":ascii-compatible-p"))
               (loop with eol-char = (unless (or (null eol) (eql eol 0)) (if encode 10 13))
                     for i below (length string) for c = (el-string-code string i)
                     always (and (< c 128) (not (eql c eol-char)))))
      (return-from el-convert-string
        (values (cond (nocopy original)
                      (encode (el-utf8-encode string))
                      (t (el-to-multibyte (copy-seq string))))
                coding)))
    (let ((hook (el-plist-get attrs (el-intern (if encode ":pre-write-conversion"
                                                   ":post-read-conversion")))))
      (when (and hook (not *el-coding-filter*))
        (el-error "Unsupported string coding system: ~A" (el-symbol-name coding)))
      (when (and hook encode)
        (setq string (funcall *el-coding-filter* hook string t)))
      (if (or encode (null hook))
          (el-convert-octets string coding spec encode eol region)
          (multiple-value-bind (text used count) (el-convert-octets string coding spec nil eol region)
            ;; Run the post-read function at the insertion point in the
            ;; actual destination. Only string results use a work buffer.
            (if (member region '(:buffer :unibyte))
                (values text used count hook)
                (values (funcall *el-coding-filter* hook text nil) used)))))))

(defun el-code-string (string coding encode buffer &optional nocopy)
  (setq coding (or coding (and buffer (el-intern "no-conversion"))))
  (multiple-value-bind (result used)
      (cond ((or (null buffer) (eq buffer t))
             (el-convert-string string coding encode nil nocopy))
            (*el-coding-receiver* (funcall *el-coding-receiver* buffer string coding encode))
            (t (el-check-string string) (el-coding coding) (el-wrong-type "bufferp" buffer)))
    (el-set (el-intern "last-coding-system-used") used)
    result))

(def-el "decode-coding-string" (string coding &optional nocopy buffer)
  (el-code-string string coding nil buffer nocopy))
(def-el "encode-coding-string" (string coding &optional nocopy buffer)
  (el-code-string string coding t buffer nocopy))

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
        (cond (string (values (el-string-data object) nil))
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
