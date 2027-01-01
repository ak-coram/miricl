;;;; Mule's mapping files and in-memory character sets.
(in-package #:miriel)

;; Decode maps on demand. A charset descriptor may only name a map
;; registered in the image, never an arbitrary file on the user's disk.
(defun editor-read-charset (name)
  (let ((path (concatenate 'string (el-value (el-intern "data-directory")) "charsets/" name ".map")))
    (unless (eq (gethash path *el-library-files*) :data)
      (el-signal "file-error" (list "Unknown charset map" name)))
    (editor-read-file path)))

(defstruct el-mapping
  (decode (make-hash-table :test 'eql))
  (encode (make-hash-table :test 'eql))
  characters)

(defun el-charset-index (cs code)
  (when (<= (el-charset-lo cs) code (el-charset-hi cs))
    (el-code-index (el-charset-space cs) code)))

(defun el-add-mapping (cs mapping first last ch)
  (let ((lo (el-charset-index cs first)) (hi (el-charset-index cs last)))
    ;; A data file can cover a larger code space than the descriptor.
    (when (and lo hi (<= lo hi))
      (el-check-char-code (+ ch (- hi lo)))
      (loop for index from lo to hi for c from ch do
        ;; Preserve the specified preference order for duplicates.
        (setf (gethash index (el-mapping-decode mapping)) c)
        (unless (gethash c (el-mapping-encode mapping))
          (push c (el-mapping-characters mapping))
          (setf (gethash c (el-mapping-encode mapping)) index))))))

(defun el-load-map-file (cs mapping name)
  (with-input-from-string (input (editor-read-charset name))
    (loop for line = (read-line input nil) while line do
      ;; 0xCODE[-0xLAST] 0xCHAR, with optional comments.
      (let ((p 0) (end (or (position #\# line) (length line))))
        (labels ((space ()
                   (loop while (and (< p end) (member (char line p) '(#\Space #\Tab #\Return)))
                         do (incf p)))
                 (bad () (el-error "Invalid charset mapping in ~A: ~A" name line))
                 (hex ()
                   (unless (and (< (+ p 2) end) (char= (char line p) #\0)
                                (char-equal (char line (1+ p)) #\x)
                                (digit-char-p (char line (+ p 2)) 16))
                     (bad))
                   (multiple-value-bind (n next)
                       (parse-integer line :start (+ p 2) :end end :radix 16 :junk-allowed t)
                     (setq p next)
                     (el-code-point n))))
          (space)
          (when (< p end)
            (let* ((a (hex))
                   (b (if (and (< p end) (char= (char line p) #\-))
                          (progn (incf p) (hex)) a)))
              (space)
              (let ((c (el-check-char-code (hex))))
                (space)
                (unless (and (= p end) (<= a b)) (bad))
                (el-add-mapping cs mapping a b c)))))))))

(defun el-load-mapping (cs)
  (let ((source (if (el-charset-unified cs) (el-charset-unify-map cs) (el-charset-map cs)))
        (mapping (make-el-mapping)))
    (cond ((el-string-p source) (el-load-map-file cs mapping (el-string source)))
          ((and (vectorp source) (not (bit-vector-p source)) (evenp (length source)))
           (loop for i from 0 below (length source) by 2
                 for key = (aref source i)
                 for a = (el-code-point (if (consp key) (car key) key))
                 for b = (if (consp key) (el-code-point (cdr key)) a)
                 do (el-add-mapping cs mapping a b (el-check-char-code (aref source (1+ i))))))
          (t (el-signal "error" (list "Invalid charset mapping" source))))
    (setf (el-mapping-characters mapping) (sort (el-mapping-characters mapping) #'<))
    mapping))

;; During loadup the language libraries use the maps, but the image
;; only needs the original files and Mule's unexpanded range markers.
(defun el-get-mapping (cs)
  (when (or (el-charset-map cs) (el-charset-unified cs))
    (or (el-charset-mapping cs)
        (if (el-value (el-intern "inhibit-load-charset-map"))
            (or (gethash cs *el-temporary-charset-maps*)
                (setf (gethash cs *el-temporary-charset-maps*) (el-load-mapping cs)))
            (setf (el-charset-mapping cs) (el-load-mapping cs))))))

(def-el "clear-charset-maps" ()
  (clrhash *el-temporary-charset-maps*)
  (let ((table (el-value (el-intern "char-unify-table"))))
    (when (el-char-table-p table) (el-funcall (el-intern "optimize-char-table") table)))
  nil)

;; Only a decoder expands a range. If private ranges overlap, the
;; marker identifies which charset owns the conversion at this point.
(defun el-unify-character (char)
  (let* ((table (el-value (el-intern "char-unify-table")))
         (entry (el-char-ref table char)))
    (cond ((null entry) char)
          ((integerp entry) (el-check-char-code entry))
          (t
           (let* ((cs (el-charset entry)) (start (el-charset-offset cs))
                  (base (el-charset-start cs))
                  (end (and start (+ start (- (el-charset-end cs) base)))))
             (unless (and (el-charset-unified cs) end (<= start char end))
               (el-error "Unexpected charset ~S for character ~D" entry char))
             (let ((decode (el-mapping-decode (el-get-mapping cs))))
               (unless (el-value (el-intern "inhibit-load-charset-map"))
                 (el-clear-char-range table start end)
                 (maphash (lambda (i c) (el-char-set table (+ start (- i base)) c)) decode))
               (values (gethash (+ base (- char start)) decode char))))))))

(defun el-decode-charset (cs code)
  (when (and (el-charset-ascii cs) (<= 0 code 127)) (return-from el-decode-charset code))
  (let ((index (el-charset-index cs code)))
    (when index
      (cond ((el-charset-offset cs)
             (let ((char (+ (el-charset-offset cs) (- index (el-charset-start cs)))))
               (if (and (el-charset-unified cs) (< char #x3fff80))
                   (el-unify-character char) char)))
            ((el-charset-map cs) (values (gethash index (el-mapping-decode (el-get-mapping cs)))))
            (t (loop for (parent low high delta) in (el-charset-parents cs)
                     for n = (- code delta)
                     thereis (and (<= low n high) (el-decode-charset parent n))))))))

(defun editor-ccl-decode-charset (id code)
  (when (<= 0 id (1- (length *el-charsets-by-id*)))
    ;; CCL can translate the DECODE_CHAR failure value as a table key.
    (or (el-decode-charset (aref *el-charsets-by-id* id) code) -1)))

(setq *el-ccl-charset-decoder* #'editor-ccl-decode-charset)

(defun el-encode-charset (cs char)
  (when (and (el-charset-ascii cs) (< char 128)) (return-from el-encode-charset char))
  (let* ((offset (el-charset-offset cs))
         (raw (and offset (+ (el-charset-start cs) (- char offset))))
         (index (if (and raw (<= (el-charset-start cs) raw (el-charset-end cs))) raw
                    (let ((map (el-get-mapping cs)))
                      (and map (gethash char (el-mapping-encode map)))))))
    (if index (el-index-code (el-charset-space cs) index)
        (loop for (parent low high delta) in (el-charset-parents cs)
              for n = (el-encode-charset parent char)
              thereis (and n (<= low n high) (el-charset-index cs (+ n delta)) (+ n delta))))))

(def-el "decode-char" (charset code-point)
  (el-decode-charset (el-charset charset) (el-code-point code-point)))
(def-el "make-char" (charset &optional code1 code2 code3 code4)
  ;; Position codes run from most to least significant, opposite to
  ;; the byte intervals in the charset's code space.
  (let* ((cs (el-charset charset))
         (code (if code1
                   (loop with result = 0
                         for i downfrom (1- (el-charset-dimension cs)) to 0
                         for arg in (list code1 code2 code3 code4)
                         for byte = (or arg (aref (el-charset-space cs) (* i 2)))
                         do (unless (and (typep byte 'fixnum) (>= byte 0))
                              (el-wrong-type "wholenump" byte))
                            (when (> byte 255) (el-signal "args-out-of-range" (list 255 byte)))
                            (setq result (+ (ash result 8) byte))
                         finally (return result))
                   (if (el-charset-ascii cs) 0 (el-charset-lo cs)))))
    (or (el-decode-charset cs (if (el-charset-final cs) (logand code #x7f7f7f7f) code))
        (el-error "Invalid code(s)"))))
(def-el "encode-char" (ch charset)
  (el-encode-charset (el-charset charset) (el-check-char-code ch)))

(defun el-char-charset (ch &optional restriction)
  (el-check-char-code ch)
  (let ((names (cond ((null restriction)
                      (when (< ch 128) (return-from el-char-charset (el-intern "ascii")))
                      *el-preferred-charsets*)
                     ((consp restriction) restriction)
                     (t (el-plist-get (el-coding-plist (el-coding restriction))
                                      (el-intern ":charset-list"))))))
    (when (consp names)
      (el-list-length names)
      (dolist (name names)
        (when (el-encode-charset (el-charset name) ch)
          (return-from el-char-charset name))))
    ;; After the explicitly preferred sets, Unicode characters take
    ;; precedence over the remaining legacy encodings.
    (unless (and restriction (consp names))
      (cond ((<= ch #x10ffff) (el-intern "unicode"))
            ((>= ch #x3fff80) (el-intern "eight-bit"))
            (t (loop for name in *el-charset-order*
                     when (el-encode-charset (el-charset name) ch) return name))))))

(el-primitives ("char-charset" (character &optional restriction) el-char-charset))
(def-el "split-char" (ch)
  (let* ((name (el-char-charset ch))
         (cs (el-charset name))
         (code (el-encode-charset cs ch)))
    (cons name (loop for i downfrom (1- (el-charset-dimension cs)) to 0
                     collect (ldb (byte 8 (* i 8)) code)))))

(def-el "charset-after" (&optional pos)
  (let ((ch (el-char-at (el-position (or pos (el-point))))))
    (and ch (el-char-charset ch))))

(defun el-charset-bound (cs code lower)
  ;; A requested code can fall in the gap between two rows of a
  ;; multi-byte charset. Round inwards in its dense index space.
  (or (el-charset-index cs code)
      (loop with lo = (el-charset-start cs) with hi = (1+ (el-charset-end cs))
            while (< lo hi)
            for mid = (ash (+ lo hi) -1)
            do (if (< (el-index-code (el-charset-space cs) mid) code)
                   (setq lo (1+ mid)) (setq hi mid))
            finally (return (if lower lo (1- lo))))))

(defun el-map-charset (fn cs arg from to)
  (let ((a (max from (el-charset-lo cs))) (b (min to (el-charset-hi cs))))
    (when (<= a b)
      (loop for (parent low high delta) in (el-charset-parents cs)
            do (el-map-charset fn parent arg (max low (- a delta)) (min high (- b delta))))
      (let ((lo (el-charset-bound cs a t)) (hi (el-charset-bound cs b nil))
            (map (el-get-mapping cs)) (offset (el-charset-offset cs)))
        (when (<= lo hi)
          (when map
            ;; Test the selected codes, but group runs in *character*
            ;; order. A set of adjacent codes often maps to scattered
            ;; characters. The callback may itself load other tables.
            (let (start last)
              (dolist (ch (el-mapping-characters map))
                (when (<= lo (gethash ch (el-mapping-encode map)) hi)
                  (unless (and last (= ch (1+ last)))
                    (when start (el-funcall fn (cons start last) arg))
                    (setq start ch))
                  (setq last ch)))
              (when start (el-funcall fn (cons start last) arg))))
          ;; Unified charsets also cover their Emacs-private range.
          (when offset
            (let ((base (- offset (el-charset-start cs))))
              (el-funcall fn (cons (+ base lo) (+ base hi)) arg))))))))

(def-el "map-charset-chars" (function charset &optional arg from-code to-code)
  (let ((cs (el-charset charset)))
    (dolist (n (list from-code to-code))
      (when (and n (not (typep n '(integer 0 *)))) (el-wrong-type "natnump" n)))
    (el-map-charset function cs arg
                    (or from-code (el-charset-lo cs)) (or to-code (el-charset-hi cs))))
  nil)

(el-defvar (el-intern "enable-character-translation") t)
(el-defvar (el-intern "standard-translation-table-for-encode") nil)
(el-defvar (el-intern "standard-translation-table-for-decode") nil)

(defun el-encoding-tables (attrs &optional decode)
  (when (el-value (el-intern "enable-character-translation"))
    (let ((local (el-plist-get attrs (el-intern (if decode ":decode-translation-table"
                                                   ":encode-translation-table"))))
          (standard (el-value (el-intern (if decode "standard-translation-table-for-decode"
                                            "standard-translation-table-for-encode"))))
          tables)
      (when (consp local) (el-list-length local))
      (dolist (item (if (listp local) local (list local)))
        (let ((table (if (symbolp item) (el-get item (el-intern "translation-table")) item)))
          (when (el-char-table-p table) (push table tables))))
      (when (el-char-table-p standard) (push standard tables))
      (nreverse tables))))

(defun el-encoding-charsets (attrs)
  (let ((names (el-plist-get attrs (el-intern ":charset-list"))))
    (cond ((eq names (el-intern "iso-2022"))
           (loop for name in *el-charset-order* for cs = (el-charset name)
                 when (el-charset-final cs) collect cs))
          ((eq names (el-intern "emacs-mule"))
           (loop for name in *el-charset-order* for cs = (el-charset name)
                 when (el-plist-get (el-charset-plist cs) (el-intern ":emacs-mule-id")) collect cs))
          (t (el-list-length names)
             (mapcar #'el-charset names)))))

(defun el-encodable-code-p (code tables charsets &optional ascii)
  (dolist (table tables) (setq code (el-translated-char code table)))
  ;; An ASCII-compatible coding can list only its non-ASCII charsets.
  (if (and ascii (< code 128)) (values code 1)
      (loop for cs in charsets for value = (el-encode-charset cs code)
            when value return (values value (el-charset-dimension cs) cs))))

(defun editor-decoded-character (cs c width tables)
  (when c (dolist (table tables) (setq c (el-translated-char c table))))
  (let ((name (el-plist-get (el-charset-plist cs) (el-intern ":name"))))
    (values c width (unless (eq name (el-intern "ascii")) name))))

(defun editor-decode-charset-code (byte source index sets tables)
  ;; Try the shortest code first. Charsets of equal width retain the
  ;; order given by the coding system and share the same lookahead.
  (let ((code byte) (width 1))
    (dolist (cs sets)
      (let* ((dim (el-charset-dimension cs)) (lead (* 2 (1- dim)))
             (space (el-charset-space cs)))
        (when (<= (aref space lead) byte (aref space (1+ lead)))
          (loop while (< width dim) do
            (when (>= (+ index width) (length source))
              (return-from editor-decode-charset-code :incomplete))
            (let ((next (el-data-octet source (+ index width))))
              (unless next (return-from editor-decode-charset-code nil))
              (setq code (+ (ash code 8) next))
              (incf width)))
          (let ((c (el-decode-charset cs code)))
            (when c (return (editor-decoded-character cs c width tables)))))))))

;; EUC invokes ASCII in the low half and G1 in the high half. SS2 and
;; SS3 select G2 or G3 for one character. Mule supplies the actual
;; charsets, their dimensions and the priority order for encoding.
(defun editor-decode-euc (byte source index registers tables)
  (let* ((escape (= byte #x1b))
         (reg (cond (escape
                     ;; The equivalent ESC N and ESC O forms also work.
                     (when (= (1+ index) (length source)) (return-from editor-decode-euc :incomplete))
                     (case (el-data-octet source (1+ index)) (#x4e 2) (#x4f 3) (t 0)))
                    ((< byte 128) 0) ((<= #xa1 byte #xfe) 1)
                    ((= byte #x8e) 2) ((= byte #x8f) 3)))
         (cs (and reg (aref registers reg))))
    (when cs
      (when (zerop reg) (return-from editor-decode-euc (editor-decoded-character cs byte 1 tables)))
      (let ((pos (if (= reg 1) index (+ index (if escape 2 1)))) (code 0))
        (dotimes (i (el-charset-dimension cs))
          (when (= pos (length source)) (return-from editor-decode-euc :incomplete))
          (let ((next (el-data-octet source pos)))
            ;; On an invalid continuation retain the lead byte as raw
            ;; data and retry from the following byte.
            (unless (and next (>= next #xa0))
              (return-from editor-decode-euc
                (when (plusp i) (editor-decoded-character cs nil 1 tables))))
            (setq code (+ (ash code 8) (logand next #x7f)))
            (incf pos)))
        (editor-decoded-character cs (el-decode-charset cs code) (- pos index) tables)))))

(defun editor-iso-96-p (cs)
  ;; ISO designations distinguish 94 and 96 positions by the width of
  ;; the first code-space interval. ASCII uses the 94-character form.
  (let ((space (el-charset-space cs)))
    (= 96 (1+ (- (aref space 1) (aref space 0))))))

(defun editor-iso-7-designation (source index)
  ;; G0: ESC ( F or ESC , F, preceded by $ for two-byte charsets.
  ;; Finals @, A and B also have the short form ESC $ F.
  (let ((pos (1+ index)))
    (flet ((next ()
             (when (= pos (length source)) (return-from editor-iso-7-designation :incomplete))
             (prog1 (or (el-data-octet source pos) (return-from editor-iso-7-designation nil))
               (incf pos))))
      (let ((prefix (next)))
        ;; A revision identifies the following designation.
        (loop while (= prefix #x26) do
          (unless (and (<= #x40 (next) #x7e) (= (next) #x1b))
            (return-from editor-iso-7-designation nil))
          (setq prefix (next)))
        (when (member prefix '(#x30 #x32 #x33 #x34))
          (el-error "Unsupported ISO 2022 composition sequence"))
        (let* ((dim (if (= prefix #x24) 2 1))
               (kind (if (= dim 2) (next) prefix))
               (final (cond ((member kind '(#x28 #x2c)) (next))
                            ((and (= dim 2) (<= #x40 kind #x42)) kind))))
          (when final
            ;; As in charset.c, the last definition owns a designation
            ;; even when the user changes the priority for encoding.
            (values (find-if (lambda (cs)
                               (and (eql (el-charset-final cs) final)
                                    (= (el-charset-dimension cs) dim)
                                    (eq (editor-iso-96-p cs) (= kind #x2c))))
                             *el-charsets-by-id* :from-end t)
                    (- pos index))))))))

(defun editor-iso-7-decoder (ascii tables)
  (let ((g0 ascii))
    (lambda (byte source index)
      ;; An invalid byte resets G0 and is copied literally. Retry from
      ;; the next byte so a broken sequence cannot consume a new escape.
      (flet ((invalid () (setq g0 ascii) nil))
        (cond ((= byte #x1b)
               (multiple-value-bind (cs width) (editor-iso-7-designation source index)
                 (cond ((eq cs :incomplete) cs)
                       (cs (setq g0 cs) (values :designation width))
                       (t (invalid)))))
              ((or (>= byte 128) (member byte '(14 15 25))) (invalid))
              ((or (< byte 32) (and (member byte '(32 127)) (not (editor-iso-96-p g0))))
               (editor-decoded-character ascii byte 1 tables))
              ((= (el-charset-dimension g0) 1)
               (editor-decoded-character g0 (el-decode-charset g0 byte) 1 tables))
              ((= (1+ index) (length source)) :incomplete)
              (t (let ((next (el-data-octet source (1+ index))))
                   (if (and next (<= 32 next 127))
                       (editor-decoded-character g0 (el-decode-charset g0 (+ (ash byte 8) next)) 2 tables)
                       (invalid)))))))))

(defun editor-iso-encoder (registers sets tables flags default)
  (let ((ascii (aref registers 0)) (g0 (aref registers 0))
        (seven (member (el-intern "7-bit") flags))
        (long-form (member (el-intern "long-form") flags))
        (preferred sets)
        (reset-eol (member (el-intern "ascii-at-eol") flags))
        (reset-control (member (el-intern "ascii-at-cntl") flags)))
    ;; An extra charset in :charset-list without a register assignment
    ;; (e.g. JIS Roman) is designated to G0 until the next reset.
    (flet ((designate (cs code width)
             (unless (eq cs g0)
               (setq g0 cs)
               ;; Designate G0 before the position code, using the
               ;; intermediate byte for the charset's graphic range.
               (let* ((final (el-charset-final cs))
                      (wide (editor-iso-96-p cs))
                      (start (cond ((= (el-charset-dimension cs) 1) (if wide #x1b2c #x1b28))
                                   (wide #x1b242c)
                                   ((and (not long-form) (<= #x40 final #x42)) #x1b24)
                                   (t #x1b2428))))
                 (incf code (ash (+ (ash start 8) final) (* width 8)))
                 (incf width (if (> start #xffff) 4 3))))
             (values code width)))
      (values
       (lambda (c)
         (multiple-value-bind (code width cs) (el-encodable-code-p c tables preferred t)
           (unless code
             (unless default (el-error "Cannot encode character ~D in ISO 2022" c))
             (multiple-value-setq (code width cs) (el-encodable-code-p default nil sets)))
           (let ((reg (and cs (position cs registers))))
             (cond ((null code) nil)
                   ((null cs)
                    (if (cond ((= code 10) reset-eol)
                              ((or (< code 32) (= code 127)) reset-control)
                              (t seven))
                        (designate ascii code 1) code))
                   ((or (null reg) (zerop reg)) (designate cs code width))
                   (t
                    (let ((high (logior code (if (= width 1) #x80 #x8080))))
                      (if (= reg 1) (values high width)
                          (values (+ high (ash (if (= reg 2) #x8e #x8f) (* width 8))) (1+ width)))))))))
       (when reset-eol (lambda () (designate ascii 0 0)))
       (when seven
         (lambda (name)
           (let ((cs (and (gethash name *el-charset-ids*) (el-charset name))))
             (setq preferred (if (member cs sets) (cons cs sets) sets)))))))))

(defun editor-iso-7-codec (attrs sets tables encode)
  (let* ((names (el-plist-get attrs (el-intern ":designation")))
         (flags (el-plist-get attrs (el-intern ":flags")))
         (ascii (el-charset (el-intern "ascii"))))
    (el-list-length flags)
    ;; Variable G0, initially ASCII, with no shifts or other registers.
    (unless (and (eq (el-plist-get attrs (el-intern ":charset-list")) (el-intern "iso-2022"))
                 (vectorp names) (= (length names) 4)
                 (not (or (aref names 1) (aref names 2) (aref names 3)))
                 (let ((g0 (aref names 0)))
                   (and (consp g0) (= (el-list-length g0) 2)
                        (eq (car g0) (el-intern "ascii")) (eq (second g0) t)))
                 (member (el-intern "7-bit") flags) (member (el-intern "designation") flags)
                 (subsetp flags (mapcar #'el-intern '("short" "long-form" "ascii-at-eol" "ascii-at-cntl"
                                                      "7-bit" "designation" "composition")))
                 (every (lambda (cs) (<= (el-charset-dimension cs) 2)) sets))
      (el-error "Unsupported ISO 2022 coding parameters"))
    (if encode
        (editor-iso-encoder (vector ascii) sets tables flags
                            (unless (eq encode :file) (or (el-plist-get attrs (el-intern ":default-char")) 32)))
        (editor-iso-7-decoder ascii tables))))

(defun editor-euc-codec (attrs sets tables encode)
  (let ((names (el-plist-get attrs (el-intern ":designation")))
        (flags (el-plist-get attrs (el-intern ":flags"))))
    (el-list-length flags)
    ;; Exclude variable designations and other stateful ISO-2022 modes.
    (unless (and (vectorp names) (= (length names) 4) (eq (aref names 0) (el-intern "ascii"))
                 (aref names 1) (notany #'consp names)
                 (or (member (el-intern "single-shift") flags)
                     (not (or (aref names 2) (aref names 3))))
                 (subsetp flags (mapcar #'el-intern '("short" "ascii-at-eol" "ascii-at-cntl" "single-shift")))
                 (every (lambda (cs) (and (el-charset-final cs) (<= (el-charset-dimension cs) 2))) sets))
      (el-error "Unsupported EUC coding parameters"))
    (let ((registers (map 'vector (lambda (name) (and name (el-charset name))) names)))
      (unless (every (lambda (cs) (or (null cs) (member cs sets))) registers)
        (el-error "Unlisted EUC charset in :designation"))
      (if encode (editor-iso-encoder registers sets tables flags
                                     (or (el-plist-get attrs (el-intern ":default-char")) 32))
          (lambda (byte source index)
            (editor-decode-euc byte source index registers tables))))))

(defun editor-encode-mule (char sets tables default)
  ;; Emacs 21 prepends a charset ID to one or two high-bit position
  ;; bytes.  Private IDs need an extra lead byte indicating the width.
  (multiple-value-bind (code width cs) (el-encodable-code-p char tables sets t)
    (unless code
      (multiple-value-setq (code width cs) (el-encodable-code-p default nil sets t)))
    (when code
      (if (null cs) code
          (let ((id (el-plist-get (el-charset-plist cs) (el-intern ":emacs-mule-id"))))
            (unless (and (typep id '(integer 129 255)) (<= 1 width 2))
              (el-error "Invalid Emacs Mule charset ID or dimension: ~S, ~S" id width))
            (let* ((prefix (cond ((< id #xa0) 0) ((< id #xe0) #x9a) ((< id #xf0) #x9b)
                                 ((< id #xf5) #x9c) (t #x9d)))
                   (lead (logior (ash prefix 8) id)))
              (values (logior (ash lead (* width 8)) (if (= width 1) #x80 #x8080) code)
                      (+ width (if (zerop prefix) 1 2)))))))))

(defun editor-decode-mule (byte source index ids tables)
  ;; Unlike ISO-2022 the designation applies to only one character.
  ;; On an invalid code, keep the lead byte and retry at the next byte.
  (when (< byte 128) (return-from editor-decode-mule (values byte 1 :ascii)))
  (when (<= #x81 byte #x9d)
    (let ((pos (1+ index)) (code 0))
      (flet ((next ()
               (when (= pos (length source)) (return-from editor-decode-mule :incomplete))
               (let ((n (el-data-octet source pos)))
                 (unless (and n (>= n #xa0)) (return-from editor-decode-mule nil))
                 (incf pos)
                 n)))
        (let* ((id (if (< byte #x9a) byte (next)))
               (name (el-aref ids id))
               (cs (and name (el-charset name))))
          (when cs
            (let ((dim (el-charset-dimension cs)))
              (when (if (< byte #x9a) (<= 1 dim 2) (= dim (if (< byte #x9c) 1 2)))
                (dotimes (i dim)
                  (setq code (logior (ash code 8) (logand (next) #x7f))))
                (let ((char (el-decode-charset cs code)))
                  (when char (editor-decoded-character cs char (- pos index) tables)))))))))))

(defun editor-charset-codec (spec encode)
  (let* ((attrs (el-coding-plist spec))
         (sets (el-encoding-charsets attrs))
         (tables (el-encoding-tables attrs (not encode))))
    (unless sets
      (el-error "Unsupported string coding system: ~A" (el-symbol-name (el-coding-base spec))))
    (cond ((eq (el-coding-category spec) (el-intern "coding-category-iso-7"))
           (editor-iso-7-codec attrs sets tables encode))
          ((eq (el-coding-category spec) (el-intern "coding-category-iso-8-2"))
           (editor-euc-codec attrs sets tables encode))
          ((eq (el-coding-category spec) (el-intern "coding-category-emacs-mule"))
           (if encode
               (let ((default (el-check-char-code (or (el-plist-get attrs (el-intern ":default-char")) 32))))
                 (lambda (c) (editor-encode-mule c sets tables default)))
               (let ((ids (el-value (el-intern "emacs-mule-charset-table"))))
                 (lambda (byte source index)
                   (editor-decode-mule byte source index ids tables)))))
          (encode
           (let ((ascii (el-plist-get attrs (el-intern ":ascii-compatible-p"))))
             (lambda (c) (el-encodable-code-p c tables sets ascii))))
          (t (let ((ordered (stable-sort sets #'< :key #'el-charset-dimension)))
               (lambda (byte source index)
                 (editor-decode-charset-code byte source index ordered tables)))))))

(setq *el-charset-codec* #'editor-charset-codec)

(defun el-coding-candidates (names exclude all)
  (el-list-length exclude)
  (let (entries)
    (el-matching-tail
     names
     (lambda (name)
       (unless (member name exclude)
         (let ((spec (or (gethash name *el-codings*) (el-signal "coding-system-error" (list name)))))
           (when (or (not all) (eq name (el-coding-base spec)))
             (let ((attrs (el-coding-plist spec)))
               (push (list name (el-encoding-tables attrs) (el-encoding-charsets attrs) nil)
                     entries)))))
       nil)
     t)
    (nreverse entries)))

(defun el-walk-coding-text (string from to skip-ascii visit &optional include-unibyte)
  ;; Scan buffer bytes on either side of the gap without copying text.
  ;; The callers disagree on whether narrowing limits the region.
  (let* ((text (unless string (el-current-text)))
         (byte (when text (el-byte-offset text (1- from)))))
    (unless (or (and (not include-unibyte)
                     (if string (el-byte-string-p string)
                         (not (el-value (el-intern "enable-multibyte-characters")))))
                (and text skip-ascii (= (- to from) (- (el-byte-offset text (1- to)) byte))))
      (loop with code for pos from from below to do
        (if text (multiple-value-setq (code byte) (el-scan-code text byte nil))
            (setq code (el-string-code string pos)))
        (when (or (not skip-ascii) (>= code 128)) (funcall visit pos code))))))

(defun el-find-charsets (string from to table)
  (let* ((text (unless string (el-current-text)))
         (gap (when text (1+ (el-text-gap text))))
         (multi (if string (el-multibyte-string-p string)
                    (el-value (el-intern "enable-multibyte-characters"))))
         (ascii (el-intern "ascii")) (raw (el-intern "eight-bit")) names)
    (labels ((visit (pos code)
               (declare (ignore pos))
               (when table (setq code (el-input-translation code table)))
               (pushnew (cond ((< code 128) ascii)
                              (multi (el-char-charset code))
                              (t raw)) names))
             (scan (a b)
               ;; GNU charset.c treats each all-ASCII multibyte span,
               ;; even an empty one, as ASCII without translating it.
               (if (and multi (= (- b a) (if string (el-string-bytes string)
                                             (- (el-byte-offset text (1- b))
                                                (el-byte-offset text (1- a))))))
                   (pushnew ascii names)
                   (el-walk-coding-text string a b nil #'visit t))))
      (if (and gap (< from gap to))
          (progn (scan from gap) (scan gap to))
          (scan from to)))
    ;; Priority selects each character's charset.  Results follow the
    ;; order of charset definitions, independent of that priority.
    (sort names #'< :key #'el-charset-id)))

(def-el "find-charset-region" (beg end &optional table)
  (multiple-value-bind (from to) (el-region-bounds beg end)
    (el-find-charsets nil from to table)))

(def-el "find-charset-string" (str &optional table)
  (setq str (el-check-string str))
  (el-find-charsets str 0 (length str) table))

(defun el-coding-check-text (start end names &optional all exclude)
  ;; find-coding-systems-region-internal and check-coding-systems-region
  ;; use absolute positions, even outside narrowing. Unibyte input and
  ;; ASCII are accepted without resolving coding names or charset maps.
  (let* ((string (and (el-string-p start) start))
         (from (if string 0 (el-position start)))
         (to (if string (length start) (el-position end)))
         entries seen checked)
    (unless (or string (<= 1 from to (1+ (el-text-size (el-current-text)))))
      (el-signal "args-out-of-range" (list start end)))
    (el-walk-coding-text
     string from to t
     (lambda (pos code)
       (unless checked
         (setq entries (el-coding-candidates names exclude all) checked t)
         (when all (setq seen (make-hash-table :test 'eql))))
       (unless (and seen (gethash code seen))
         (when seen (setf (gethash code seen) t))
         (loop for entry in entries
               unless (or (and all (fourth entry))
                          (el-encodable-code-p code (second entry) (third entry)))
                 do (push pos (fourth entry))))))
    (cond ((not all)
           (loop for (name nil nil positions) in entries
                 when positions collect (cons name (nreverse positions))))
          ((not checked) t)
          (t (nconc (loop for entry in entries unless (fourth entry) collect (first entry))
                    (list (el-intern "raw-text") (el-intern "no-conversion")))))))

(def-el "find-coding-systems-region-internal" (start end &optional exclude)
  (el-coding-check-text start end (el-value (el-intern "coding-system-list")) t exclude))

(def-el "check-coding-systems-region" (start end coding-system-list)
  (el-coding-check-text start end coding-system-list))

(def-el "unencodable-char-position" (start end coding-system &optional count string)
  (let ((attrs (el-coding-plist (el-coding (or coding-system (el-intern "undecided"))))))
    (unless (eq (el-plist-get attrs (el-intern ":coding-type")) (el-intern "raw-text"))
      (multiple-value-bind (from to)
          (if string
              (progn
                (unless (el-string-p string) (el-wrong-type "stringp" string))
                (let* ((size (length string)) (a (or start 0)) (b (or end size)))
                  (unless (integerp a) (el-wrong-type "integerp" a))
                  (unless (integerp b) (el-wrong-type "integerp" b))
                  (when (minusp a) (incf a size))
                  (when (minusp b) (incf b size))
                  (unless (<= 0 a b size) (el-signal "args-out-of-range" (list string start end)))
                  (values a b)))
              (el-region-bounds start end))
        (let ((tables (el-encoding-tables attrs)) (charsets (el-encoding-charsets attrs))
              (ascii (el-plist-get attrs (el-intern ":ascii-compatible-p")))
              (left (or count 1)) positions)
          (block done
            (el-walk-coding-text
             string from to ascii
             (lambda (pos code)
               (unless (and (typep left 'fixnum) (>= left 0)) (el-wrong-type "wholenump" left))
               (unless (el-encodable-code-p code tables charsets)
                 (push pos positions)
                 (when (and (plusp left) (zerop (decf left))) (return-from done))))))
          (if count (nreverse positions) (first positions)))))))
