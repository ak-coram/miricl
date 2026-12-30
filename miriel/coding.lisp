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
  (dolist (label '("utf-8" "utf-8-with-signature" "no-conversion" "iso-latin-1"))
    (let ((name (el-intern label)))
      (el-install-coding name nil (list (el-intern ":name") name)
                         (when (equal label "no-conversion") (el-intern "unix")))))
  (dolist (alias '("iso-8859-1" "latin-1"))
    (el-funcall (el-intern "define-coding-system-alias") (el-intern alias) (el-intern "iso-latin-1"))))

(defun el-latin-1-units (string encode)
  ;; TextDecoder treats ISO-8859-1 as Windows-1252. GNU maps all 256
  ;; bytes directly, including C1 controls, and preserves raw bytes.
  (if (el-byte-string-p string)
      (copy-seq string)
      (let ((units (make-array (length string) :element-type
                               (if encode '(unsigned-byte 8) '(unsigned-byte 32)))))
        (dotimes (i (length string) units)
          (let ((code (el-string-code string i)))
            (setf (aref units i)
                  (cond ((>= code #x3fff80) (- code #x3fff00))
                        ((and encode (> code 255)) 32)
                        (t code))))))))

(defun el-utf8-encode (string)
  (cond ((el-byte-string-p string) (copy-seq string))
        ((and (el-wide-string-p string) (some (lambda (c) (>= c #x3fff80)) string))
         ;; Raw bytes embedded in a multibyte string must survive a round trip.
         (let* ((size (loop for c across string
                            sum (if (>= c #x3fff80) 1 (miricl-utf8:width (el-character c)))))
                (bytes (make-array size :element-type '(unsigned-byte 8))) (out 0))
           (loop for start = 0 then (1+ end)
                 for end = (position-if (lambda (c) (>= c #x3fff80)) string :start start)
                 for part = (miricl-utf8:encode (el-string (subseq string start end)))
                 do (replace bytes part :start1 out) (incf out (length part))
                 while end do (setf (aref bytes out) (- (aref string end) #x3fff00))
                              (incf out))
           bytes))
        (t (miricl-utf8:encode (el-string string)))))

(defun el-utf8-decode (string)
  (cond ((el-byte-string-p string)
         (el-to-multibyte (miricl-utf8:decode string :invalid-byte-offset #x3fff00)))
        ((and (el-wide-string-p string) (some (lambda (c) (>= c #x3fff80)) string))
         (el-utf8-decode (el-utf8-encode string)))
        (t (el-to-multibyte (copy-seq string)))))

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
         (latin-1 (eq base (el-intern "iso-latin-1")))
         (eol (el-coding-eol spec))
         (used (or coding base))
         (result
           (cond ((not coding) (copy-seq string))
                 ((and (eq base (el-intern "no-conversion")) (not encode))
                  (if (el-byte-string-p string) (copy-seq string) (el-to-multibyte (copy-seq string))))
                 ((or latin-1 signature (eq base (el-intern "utf-8")) (eq base (el-intern "no-conversion")))
                  ;; CR and LF are ASCII, so transform their bytes even for
                  ;; strings containing non-Unicode Emacs raw characters.
                  (let ((bytes (cond (latin-1 (el-latin-1-units string encode))
                                     ((and (not encode) (el-byte-string-p string)) string)
                                     (t (el-utf8-encode string)))))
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
                    (cond ((and latin-1 (not encode))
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
