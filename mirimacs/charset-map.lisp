;;;; Mule's mapping files and in-memory character sets.
(in-package #:miriel)

;; The application hosts read a named data file, on demand, from their
;; own distribution. Neither evaluates its contents or consults a locale.
(js:define-import editor-charset-source ("mirimacs" "charset") (:string) :promise)

(defun editor-read-charset (name)
  (handler-case (js:from-js (js:await (editor-charset-source name)))
    (js:javascript-error (c)
      (el-signal "file-error" (list (js:from-js (js:property (js:javascript-error-value c) "message"))
                                    name)))))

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
    (when (el-charset-unified cs)
      (let ((table (el-check-char-table (el-value (el-intern "char-unify-table"))))
            (start (el-charset-offset cs)) (base (el-charset-start cs)))
        (el-clear-char-range table start (+ start (- (el-charset-end cs) base)))
        (maphash (lambda (index char) (el-char-set table (+ start (- index base)) char))
                 (el-mapping-decode mapping))))
    (setf (el-charset-mapping cs) mapping)))

(defun el-get-mapping (cs)
  (when (or (el-charset-map cs) (el-charset-unified cs))
    (or (el-charset-mapping cs) (el-load-mapping cs))))

(defun el-decode-charset (cs code)
  (when (and (el-charset-ascii cs) (<= 0 code 127)) (return-from el-decode-charset code))
  (let ((index (el-charset-index cs code)))
    (when index
      (let ((map (el-get-mapping cs)))
        (or (and map (gethash index (el-mapping-decode map)))
            (and (el-charset-offset cs) (+ (el-charset-offset cs) (- index (el-charset-start cs))))
            (loop for (parent low high delta) in (el-charset-parents cs)
                  for n = (- code delta)
                  thereis (and (<= low n high) (el-decode-charset parent n))))))))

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
