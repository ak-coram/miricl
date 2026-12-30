;;;; Textual Elisp syntax.  Symbols in source are case-sensitive and belong
;;;; to the guest obarray, independently of the current Common Lisp package.
(in-package #:miriel)

(defvar *el-standard-obarray* (find-package :miriel-symbols))

(defun el-intern (name)
  (cond ((equal name "nil") nil)
        ((equal name "t") t)
        (t (values (intern name *el-standard-obarray*)))))

;; Only the guest read functions honor rebinding of obarray.  Internal
;; compiler names and reader operators always use the standard obarray.
(defvar *el-reading-obarray* nil)

(defun el-read-name (name)
  (if *el-reading-obarray* (el-intern-in name *el-reading-obarray*) (el-intern name)))

(defun el-longhand (name shorthands)
  ;; File-local lists are sorted by the loader. A dynamic binding is
  ;; already in lookup order. Apply just the first matching substitution.
  ;; Like lread.c, ignore malformed entries and stop on a circular tail.
  (loop repeat (el-list-length shorthands t)
        for tail = shorthands then (cdr tail) while (consp tail)
        for pair = (car tail)
        when (and (consp pair) (el-string-p (car pair)) (el-string-p (cdr pair))
                  (<= (length (car pair)) (length name))
                  (string= (el-string (car pair)) name :end2 (length (car pair))))
          return (concatenate 'string (el-string (cdr pair)) (subseq name (length (car pair))))
        finally (return name)))

(defun el-symbol-name (sym)
  (cond ((null sym) "nil") ((eq sym t) "t") (t (symbol-name sym))))

(defun el-keyword-p (x)
  (and (symbolp x) (eq (symbol-package x) *el-standard-obarray*)
       (plusp (length (symbol-name x))) (char= (char (symbol-name x) 0) #\:)))

(define-condition elisp-error (error)
  ((descriptor :initarg :descriptor :reader el-error-descriptor))
  (:report (lambda (c stream)
             (format stream "~A~@[ ~A~]" (el-symbol-name (el-error-symbol c))
                     (when (el-error-data c) (print-elisp (el-error-data c)))))))

(define-condition incomplete-input (elisp-error) ())

(defun el-error-symbol (c) (car (el-error-descriptor c)))
(defun el-error-data (c) (cdr (el-error-descriptor c)))

(defun el-signal (name &optional data)
  (error 'elisp-error :descriptor
         (if (consp name) name
             (cons (if (stringp name) (el-intern name) name) data))))

(defun el-error (fmt &rest args)
  (el-signal "error" (list (apply #'format nil fmt args))))

(defun el-invalid-read (position message)
  (el-signal "invalid-read-syntax" (list message position)))

(defun el-end-of-input (position)
  (error 'incomplete-input :descriptor (list (el-intern "end-of-file") position)))

;; utf-8-emacs permits character codes above Unicode. The decoder records
;; these at their exact character offsets, leaving genuine U+FFFD intact.
;; A nested read on a different string must never see the outer codes.
(defvar *el-source-codes* nil)

(defun el-source-code (source index)
  (let ((code (char-code (char source index))))
    (if (and (= code #xfffd) (eq source (car *el-source-codes*)))
        (let ((extra (gethash index (cdr *el-source-codes*))))
          (when (and extra (not (typep extra '(integer #x110000 #x3fffff))))
            (el-invalid-read index "Invalid utf-8-emacs character code"))
          (or extra code))
        code)))

(defun el-space-p (ch)
  (or (<= (char-code ch) 32) (= (char-code ch) 160)))

(defun el-terminator-p (ch)
  (or (el-space-p ch) (find ch "()[];\"'`,#")))

(defun el-dot-tail-p (s i end)
  ;; A dot before a character literal introduces a tail, but a dot
  ;; immediately before a closing delimiter names the symbol ".".
  (or (= i end) (el-space-p (char s i)) (find (char s i) "([;\"'`,#?")))

(defun el-skip-space (source index end)
  (loop while (< index end) for ch = (char source index)
        do (cond ((el-space-p ch) (incf index))
                 ((or (char= ch #\;)
                      (and (zerop index) (> end 1) (char= ch #\#)
                           (char= (char source 1) #\!)))
                  (setf index (or (position #\Newline source :start index :end end) end)))
                 (t (return))))
  index)

(defun el-nonfinite-literal (word end mantissa-end)
  ;; GNU Emacs encodes a NaN's sign and payload using the sign and
  ;; integer part of the significand.  The quiet bit is implicit.
  (let ((sign (if (char= (char word 0) #\-) #x8000000000000000 0)))
    (cond
      ((string= word "+INF" :start1 end)
       (miricl:bits-float (logior sign #x7ff0000000000000) 0d0))
      ((string= word "+NaN" :start1 end)
       (let* ((start (if (find (char word 0) "+-") 1 0))
              (n (if (= start mantissa-end) 0 (parse-integer word :start start :end mantissa-end))))
         (miricl:bits-float (logior sign #x7ff8000000000000 (ldb (byte 51 0) n)) 0d0))))))

(defun el-decimal (word)
  ;; First admit only the grammar of an Elisp decimal.  In particular, text
  ;; such as 1/2, 1d0 and 1+ denotes symbols. No host reader syntax is active.
  (let* ((n (length word)) (i (if (and (plusp n) (find (char word 0) "+-")) 1 0))
         (start i))
    (loop while (and (< i n) (digit-char-p (char word i))) do (incf i))
    (when (and (> i start)
               (or (= i n) (and (= i (1- n)) (char= (char word i) #\.))))
      (return-from el-decimal (values (parse-integer word :end i))))
    (let ((digits (- i start)) (mantissa-end i))
      (when (and (< i n) (char= (char word i) #\.))
        (let ((frac (incf i)))
          (loop while (and (< i n) (digit-char-p (char word i))) do (incf i))
          (incf digits (- i frac))))
      (when (zerop digits) (return-from el-decimal nil))
      (when (and (< i n) (find (char word i) "eE"))
        (incf i)
        (when (and (= (- n i) 4) (char= (char word i) #\+)
                   (not (digit-char-p (char word (1+ i)))))
          (return-from el-decimal (el-nonfinite-literal word i mantissa-end)))
        (when (and (< i n) (find (char word i) "+-")) (incf i))
        (when (= i n) (return-from el-decimal nil))
        (loop while (and (< i n) (digit-char-p (char word i))) do (incf i))))
    (when (= i n)
      ;; The decimal reader already rounds subnormals and preserves signed
      ;; zero. Emacs also accepts overflow as signed infinity.
      (let ((*read-eval* nil) (*read-default-float-format* 'double-float)
            (miricl:*trap-floating-point-overflow* nil))
        (handler-case
            (let ((value (read-from-string word))) (and (floatp value) value))
          (error () (el-signal "range-error" (list word))))))))

(defun el-read-word (s start end shorthands &optional prefix)
  (let ((i start) (escaped nil))
    (loop while (and (< i end) (not (el-terminator-p (char s i))))
          do (when (char= (char s i) #\\)
               (setf escaped t)
               (when (= (incf i) end) (el-end-of-input i)))
             (when (and *el-source-codes* (> (el-source-code s i) #x10ffff))
               (el-invalid-read i "Non-Unicode character in symbol name"))
             (incf i))
    (let ((name (if escaped
                    (with-output-to-string (out)
                      (loop for j from start below i
                            do (when (char= (char s j) #\\) (incf j))
                               (write-char (char s j) out)))
                    (subseq s start i))))
      (values (cond ((eql prefix #\:) (make-symbol name))
                    ((eql prefix #\_) (el-read-name name))
                    ((and (not escaped) (el-decimal name)))
                    ((and shorthands (find-if-not (lambda (c) (find c "^*+-/<=>_|")) name))
                     (el-read-name (el-longhand name shorthands)))
                    (t (el-read-name name))) i))))

(defun el-read-radix (s start end base)
  (unless (<= 2 base 36) (el-invalid-read start "Invalid integer base"))
  (let* ((i (if (and (< start end) (find (char s start) "+-")) (1+ start) start))
         (digits i))
    (loop while (and (< i end) (digit-char-p (char s i) base)) do (incf i))
    (when (or (= i digits) (and (< i end) (not (el-terminator-p (char s i)))))
      (el-invalid-read start "Invalid digits for integer base"))
    (values (parse-integer s :start start :end i :radix base) i)))

(defun el-unicode-escape (s i end)
  (unless (and (< i end) (char= (char s i) #\{))
    (el-invalid-read i "Expected opening brace after \\N"))
  (let ((close (position #\} s :start (1+ i) :end end)))
    (unless close (el-end-of-input end))
    (let* ((space nil)
           (name (with-output-to-string (out)
                   (loop for j from (1+ i) below close for ch = (char s j)
                         for n = (char-code ch) do
                           (cond ((>= n 128) (el-invalid-read j "Non-ASCII character in Unicode name"))
                                 ((or (= n 32) (<= 9 n 13))
                                  (unless space (write-char #\Space out))
                                  (setq space t))
                                 (t (setq space nil) (write-char ch out))))))
           (code (cond ((and (>= (length name) 2) (string= name "U+" :end1 2))
                        (when (and (> (length name) 2)
                                   (loop for j from 2 below (length name) always (digit-char-p (char name j) 16)))
                          (parse-integer name :start 2 :radix 16)))
                       ((and (plusp (length name)) (el-symbol-function (el-intern "char-from-name")))
                        (el-funcall (el-intern "char-from-name") name t)))))
      (unless (and (typep code '(integer 0 #x10ffff)) (not (<= #xd800 code #xdfff)))
        (el-invalid-read i (format nil "\\N{~A}" name)))
      (values code (1+ close)))))

(defun el-escape (s i end stringp)
  ;; Collect event modifiers before reducing ASCII controls. Meta is
  ;; packed into a byte only when the complete string escape is known.
  (let ((modifiers 0) (controls 0) code)
    (loop
      (when (>= i end) (el-end-of-input i))
      (let* ((ch (char s i)) (simple (position ch "abtnvfreds")))
        (incf i)
        (cond
          ((and stringp (char= ch #\s) (zerop modifiers) (zerop controls)) (setq code 32))
          ((or (char= ch #\^) (and (find ch "CMSAHs") (< i end) (char= (char s i) #\-)))
           (if (find ch "C^") (incf controls)
               (setq modifiers (logior modifiers (ash 1 (+ 22 (position ch "AsHSCM"))))))
           (unless (char= ch #\^) (incf i))
           (when (= i end) (el-end-of-input i))
           (let ((next (char s i)))
             (incf i)
             (unless (char= next #\\) (setf code (el-source-code s (1- i))))))
          ((and stringp (member ch '(#\Space #\Newline))) (return-from el-escape (values nil i)))
          ((char= ch #\Newline) (el-invalid-read i "Escaped newline in character"))
          (simple (setf code (aref #(7 8 9 10 11 12 13 27 127 32) simple)))
          ((or (find ch "uxU") (digit-char-p ch 8))
           (let* ((octal (digit-char-p ch 8))
                  (base (if octal 8 16))
                  (width (case ch (#\u 4) (#\U 8)))
                  (start (if octal (decf i) i))
                  (stop (if width (+ i width) (if octal (+ i 3) end))))
             (loop while (and (< i end) (< i stop) (digit-char-p (char s i) base)) do (incf i))
             (when (or (= i start) (and width (/= i stop)))
               (el-invalid-read start "Malformed character escape"))
             (setf code (parse-integer s :start start :end i :radix base))
             (when (or (> code #x3fffff) (and width (> code #x10ffff))
                       (<= #xd800 code #xdfff))
               (el-invalid-read start "Invalid character code"))))
          ((char= ch #\N) (multiple-value-setq (code i) (el-unicode-escape s i end)))
          ((find ch "CMSAH") (el-invalid-read (1- i) "Missing hyphen after modifier"))
          (t (setf code (el-source-code s (1- i)))))
        (when code (return))))
    (loop repeat controls do
      (cond ((or (<= 64 code 95) (<= 97 code 122)) (setq code (logand code 31)))
            ((= code 63) (setq code 127))
            (t (setq modifiers (logior modifiers (ash 1 26))))))
    (when (and stringp (< code 128))
      (when (and (= modifiers (ash 1 26)) (= code 32)) (setq modifiers 0 code 0))
      (when (and (logbitp 25 modifiers) (or (<= 65 code 90) (<= 97 code 122)))
        (setq code (logandc2 code 32) modifiers (logandc2 modifiers (ash 1 25))))
      (when (logbitp 27 modifiers)
        (incf code #x3fff80)
        (setq modifiers (logandc2 modifiers (ash 1 27)))))
    (values (logior code modifiers) i)))

(defun el-read-character (s i end)
  (when (= i end) (el-end-of-input i))
  (let ((from (1- i)) (ch (char s i)) code)
    (incf i)
    ;; A literal space or tab can also separate the next token, as in
    ;; (? x). Escaped whitespace still requires a delimiter.
    (when (member ch '(#\Space #\Tab))
      (return-from el-read-character (values (char-code ch) i)))
    (if (char= ch #\\)
        (multiple-value-setq (code i) (el-escape s i end nil))
        (setf code (el-source-code s (1- i))))
    ;; Unlike symbols, characters can be adjacent, including in vectors
    ;; like [?=?c]. The following dot may also start another token.
    (when (< i end)
      (let ((next (char s i)))
        (unless (or (<= (char-code next) 32) (find next "()[];\"'`,#?."))
          (el-invalid-read from "Invalid character literal"))))
    (values code i)))

(defun el-byte-string-p (object)
  (and (vectorp object) (not (stringp object)) (typep object '(vector (unsigned-byte 8)))))

;; Only strings containing Emacs-specific codes need integer storage.
;; Keep ordinary CL characters within Unicode even during printing.
(defun el-wide-string-p (object)
  (and (vectorp object) (not (stringp object)) (typep object '(vector (unsigned-byte 32)))))

(defun el-string-p (object)
  (or (stringp object) (el-byte-string-p object) (el-wide-string-p object)))

(defun el-read-string (s i end)
  ;; A byte escape with bit 7 set gives a byte in a unibyte string
  ;; and an eight-bit character in a multibyte string. Keep the sparse
  ;; positions in output coordinates, accounting for escape lengths.
  (let* ((extra nil) (multibyte nil) (offset 0)
         (value (with-output-to-string (out)
                 (loop
                   (when (>= i end) (el-end-of-input i))
                   (let ((ch (char s i)) code)
                     (incf i)
                     (case ch
                       (#\" (return))
                       (#\\ (when (>= i end) (el-end-of-input i))
                            (let ((escape (char s i)))
                              (multiple-value-setq (code i) (el-escape s i end t))
                              (when (and code (<= 128 code 255) (find escape "MC^x01234567"))
                                (incf code #x3fff00))
                              (when (find escape "uUN") (setq multibyte t))))
                       (otherwise (setq code (el-source-code s (1- i)))))
                     (when code
                       (when (> code #x3fffff) (el-invalid-read i "Invalid modifier in string"))
                       (when (<= 128 code #x3fff7f) (setq multibyte t))
                       (if (> code #x10ffff)
                           (progn (push (cons offset code) extra)
                                  (write-char (code-char #xfffd) out))
                           (write-char (code-char code) out))
                       (incf offset)))))))
    (values (if extra
                (let ((codes (map '(vector (unsigned-byte 32)) #'char-code value)))
                  (dolist (entry extra) (setf (aref codes (car entry)) (cdr entry)))
                  (if multibyte codes
                      (map '(vector (unsigned-byte 8)) (lambda (c) (logand c 255)) codes)))
                value)
            i)))

(defun el-read-bool-vector (s i end)
  (let ((from (- i 2)) (size 0))
    (loop while (and (< i end) (char<= #\0 (char s i) #\9))
          do (setq size (+ (* 10 size) (digit-char-p (char s i))))
             (when (>= size array-dimension-limit)
               (el-invalid-read from "Bool-vector length exceeds array dimensions"))
             (incf i))
    (unless (and (< i end) (char= (char s i) #\"))
      (el-invalid-read from "Expected a byte string after #& length"))
    (multiple-value-bind (bytes after) (el-read-string s (1+ i) end)
      ;; Emacs also accepts one extra byte at an exact byte boundary.
      (unless (and (or (= (length bytes) (ceiling size 8))
                       (= size (* 8 (1- (length bytes)))))
                   (or (el-byte-string-p bytes)
                       (and (stringp bytes) (every (lambda (c) (< (char-code c) 128)) bytes))))
        (el-invalid-read from "Invalid bool-vector byte string"))
      (let ((bits (make-array size :element-type 'bit)))
        (loop for start from 0 below size by 8
              for byte = (aref bytes (ash start -3))
              for code = (if (characterp byte) (char-code byte) byte)
              do (loop for j from start below (min size (+ start 8))
                       do (setf (aref bits j) (if (logbitp (- j start) code) 1 0))))
        (values bits after)))))

;; Preserve string identity and keep property values alive only while the
;; string lives. Runs are (start . plist), highest start first, down to 0.
;; This keeps reading successive ranges and printing them both linear.
(defvar *el-string-properties* nil)

(defun el-string-runs (string)
  (when *el-string-properties* (values (gethash string *el-string-properties*))))

(defun el-store-string-runs (string runs)
  (cond ((some #'cdr runs)
         (unless *el-string-properties*
           (setq *el-string-properties* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
         (setf (gethash string *el-string-properties*) runs))
        (*el-string-properties* (remhash string *el-string-properties*)))
  string)

(defun el-string-literal (items position)
  (unless (el-string-p (car items)) (el-invalid-read position "Expected a string in #(...)"))
  (let* ((string (pop items)) (runs (or (el-string-runs string) '((0)))))
    (loop while items do
      (unless (cddr items) (el-invalid-read position "Invalid string property list"))
      (let ((start (pop items)) (end (pop items)) (plist (pop items)) higher)
        (cond ((not (listp plist)) (setq plist (list plist nil)))
              ((oddp (el-list-length plist)) (el-error "Odd length text property list")))
        (unless (integerp start) (el-wrong-type "integer-or-marker-p" start))
        (unless (integerp end) (el-wrong-type "integer-or-marker-p" end))
        (unless (= start end)
          (unless (and (<= 0 start (length string)) (<= 0 end (length string)))
            (el-signal "args-out-of-range" (list start end)))
          (when (> start end) (rotatef start end))
          ;; Later triples replace all properties of the covered characters.
          (loop while (> (caar runs) end) do (push (pop runs) higher))
          ;; If both ends of a run survive, only the property values are shared.
          (when (< end (length string))
            (push (cons end (if (< (caar runs) start) (copy-list (cdar runs)) (cdar runs)))
                  higher))
          (loop while (and runs (>= (caar runs) start)) do (pop runs))
          (setq runs (nreconc higher (acons start plist runs))))))
    (el-store-string-runs string runs)))

(defvar *el-source-ranges* nil)

(defun read-elisp (source &optional (start 0) (end (length source)))
  "Return the next form, offset immediately after it, and an EOF flag.
An unfinished form signals INCOMPLETE-INPUT for the interactive reader."
  (unless (and (stringp source) (integerp start) (integerp end)
               (<= 0 start end (length source)))
    (el-signal "args-out-of-range" (list source start end)))
  ;; An explicit stack keeps reading deeply nested data independent of the
  ;; host stack. Frames contain kind, opener, reversed elements and dot state.
  (let ((i start) (shorthands (el-cell (el-intern "read-symbol-shorthands"))) frames)
    (loop
      (setf i (el-skip-space source i end))
      (when (= i end)
        (if frames (el-end-of-input i) (return (values nil i t))))
      (let* ((from i) (ch (char source i)) (ready t) item)
        (incf i)
        (case ch
          ((#\( #\[)
           (push (list ch from nil nil nil) frames) (setf ready nil))
          ((#\) #\])
           (let ((f (pop frames)))
             (unless (if (char= ch #\)) (member (first f) '(#\( #\#)) (eql (first f) #\[))
               (el-invalid-read from "Unmatched delimiter"))
             (when (eq (fourth f) :pending) (el-invalid-read from "Missing dotted tail"))
             (setf item (case (first f)
                          (#\[ (coerce (nreverse (third f)) 'vector))
                          (#\# (el-string-literal (nreverse (third f)) (second f)))
                          (otherwise (nreconc (third f) (fifth f))))
                   from (second f))))
          ((#\' #\` #\,)
           (let ((name (cond ((char= ch #\') "quote")
                             ((char= ch #\`) "`")
                             ((and (< i end) (char= (char source i) #\@)) (incf i) ",@")
                             (t ","))))
             (push (list (el-intern name) from) frames) (setf ready nil)))
          (#\#
           (when (= i end) (el-invalid-read from "Incomplete # syntax"))
           (let* ((prefix (char source i)) (base (position prefix "box" :test #'char-equal)))
             (incf i)
             (cond
               ((char= prefix #\') (push (list (el-intern "function") from) frames) (setf ready nil))
               ((char= prefix #\#) (setf item (el-read-name "")))
               ((char= prefix #\() (push (list #\# from nil nil nil) frames) (setf ready nil))
               ((char= prefix #\&) (multiple-value-setq (item i) (el-read-bool-vector source i end)))
               ((member prefix '(#\: #\_))
                (multiple-value-setq (item i) (el-read-word source i end nil prefix)))
               ((char= prefix #\s)
                (unless (and (< i end) (char= (char source i) #\())
                  (el-invalid-read from "Expected #s(...)"))
                (push (list :record from) frames) (setf ready nil))
               (base (multiple-value-setq (item i)
                       (el-read-radix source i end (aref #(2 8 16) base))))
               ((digit-char-p prefix)
                (loop while (and (< i end) (digit-char-p (char source i))) do (incf i))
                (unless (and (< i end) (char-equal (char source i) #\r))
                  (el-invalid-read from "Unsupported # syntax"))
                (let ((radix (parse-integer source :start (1+ from) :end i)))
                  (multiple-value-setq (item i) (el-read-radix source (1+ i) end radix))))
               (t (el-invalid-read from "Unsupported # syntax")))))
          (#\" (multiple-value-setq (item i) (el-read-string source i end)))
          (#\? (multiple-value-setq (item i) (el-read-character source i end)))
          (otherwise
           (if (and (char= ch #\.) (el-dot-tail-p source i end))
               (let ((f (car frames)))
                 (unless (and (eql (first f) #\() (third f) (null (fourth f)))
                   (el-invalid-read from "Misplaced dot"))
                 (setf (fourth f) :pending ready nil))
               (multiple-value-setq (item i) (el-read-word source from end shorthands)))))
        (when ready
          (loop
            (when (and *el-source-ranges* (consp item))
              (setf (gethash item *el-source-ranges*) (cons from i)))
            (unless (and frames (symbolp (caar frames))) (return))
            (let ((prefix (pop frames)))
              (setf from (second prefix)
                    item (if (eq (first prefix) :record) (el-structure-literal item from)
                             (list (first prefix) item)))))
          (let ((f (car frames)))
            (unless f (return (values item i nil)))
            (case (fourth f)
              (:pending (setf (fourth f) :done (fifth f) item))
              (:done (el-invalid-read from "More than one dotted tail"))
              (otherwise (push item (third f))))))))))

(defun el-print-symbol (x out noescape)
  (let ((name (el-symbol-name x)))
    (cond (noescape (write-string name out))
          ((zerop (length name)) (write-string "##" out))
          (t (when (or (and (char= (char name 0) #\.) (el-dot-tail-p name 1 (length name)))
                       (char= (char name 0) #\?) (el-decimal name))
               (write-char #\\ out))
             (loop for ch across name
                   do (when (or (el-terminator-p ch) (char= ch #\\)) (write-char #\\ out))
                      (write-char ch out))))))

(defun el-print-float (number out)
  (let ((bits (miricl:float-bits (float number 1d0))))
    (if (= (ldb (byte 11 52) bits) #x7ff)
        (progn
          (when (logbitp 63 bits) (write-char #\- out))
          (if (zerop (ldb (byte 52 0) bits))
              (write-string "1.0e+INF" out)
              (format out "~D.0e+NaN" (ldb (byte 51 0) bits))))
        (let ((*read-default-float-format* 'double-float))
          (write-string (substitute #\e #\d (string-downcase (princ-to-string number))) out)))))

(defun el-record-object-p (object)
  (and (fboundp 'el-record-p) (el-record-p object)))

(defun el-print-bool-vector (bits out)
  (format out "#&~D\"" (length bits))
  (loop for start from 0 below (length bits) by 8
        for code = (loop for j from start below (min (length bits) (+ start 8))
                         sum (ash (aref bits j) (- j start)))
        do (if (> code 127)
               (format out "\\~3,'0O" code)
               (let ((ch (code-char code)))
                 (when (member ch '(#\" #\\)) (write-char #\\ out))
                 (write-char ch out))))
  (write-char #\" out))

(defun el-print-string (string out noescape)
  (unless noescape (write-char #\" out))
  (let ((escape-lines (and (not noescape) (el-value (el-intern "print-escape-newlines")))))
    (cond ((el-byte-string-p string)
         (loop for code across string
               do (cond (noescape (write-char (code-char code) out))
                        ((and escape-lines (= code 10)) (write-string "\\n" out))
                        ((and escape-lines (= code 12)) (write-string "\\f" out))
                        (t (format out "\\~3,'0O" code)))))
        (noescape (write-string (el-string string) out))
        (t
         (loop with hex = nil for item across string
               for code = (if (characterp item) (char-code item) item)
               do (cond ((and escape-lines (or (= code 10) (= code 12)))
                         (write-string (if (= code 10) "\\n" "\\f") out)
                         (setq hex nil))
                        ((> code #x10ffff)
                         (format out "\\x~X" code)
                         (setq hex t))
                        (t
                         (let ((ch (code-char code)))
                           (when (and hex (digit-char-p ch 16)) (write-string "\\ " out))
                           (when (member ch '(#\" #\\)) (write-char #\\ out))
                           (write-char ch out))
                         (setq hex nil)))))))
  (unless noescape (write-char #\" out)))

(defun el-quote-prefix (form depth)
  (when (and (consp (cdr form)) (null (cddr form)))
    (let ((op (car form)))
      (cond ((eq op (el-intern "quote")) "'")
            ((eq op (el-intern "function")) "#'")
            ((eq op (el-intern "`")) (values "`" (1+ depth)))
            ((and (plusp depth) (eq op (el-intern ","))) (values "," (1- depth)))
            ((and (plusp depth) (eq op (el-intern ",@"))) (values ",@" (1- depth)))))))

(defun print-elisp (value &optional noescape)
  "Render an Elisp value without passing guest symbols to the host printer."
  (with-output-to-string (out)
    (let ((stack (list (cons :object value))) (active (make-hash-table :test 'eq))
          (quoted (el-cell (el-intern "print-quoted"))) (depth 0))
      (loop while stack for task = (pop stack) for x = (cdr task)
            do
               (case (car task)
                 (:exit (remhash x active))
                 (:depth (setq depth x))
                 (:delimiter (write-char x out))
                 (:tail
                  (cond ((null x))
                        ((and (consp x) (not (gethash x active)))
                         (write-char #\Space out)
                         (setf (gethash x active) t)
                         (push (cons :exit x) stack)
                         (push (cons :tail (cdr x)) stack)
                         (push (cons :object (car x)) stack))
                        (t (write-string " . " out) (push (cons :object x) stack))))
                 (:object
                  (cond
                    ((symbolp x) (el-print-symbol x out noescape))
                    ((integerp x) (format out "~D" x))
                    ((floatp x) (el-print-float x out))
                    ((bit-vector-p x) (el-print-bool-vector x out))
                    ((gethash x active) (write-string "#0" out))
                    ((el-string-p x)
                     (let ((runs (unless noescape (el-string-runs x))))
                       (when runs
                         (write-string "#(" out)
                         (setf (gethash x active) t)
                         (push (cons :exit x) stack)
                         (push (cons :delimiter #\)) stack)
                         (loop with end = (length x) and data
                               for (start . plist) in runs
                               when plist do (setq data (list* start end plist data))
                               do (setq end start)
                               finally (push (cons :tail data) stack))))
                     (el-print-string x out noescape))
                    ((consp x)
                     (setf (gethash x active) t)
                     (push (cons :exit x) stack)
                     (multiple-value-bind (prefix nested) (and quoted (el-quote-prefix x depth))
                       (if prefix
                           (progn
                             (write-string prefix out)
                             (when nested
                               (push (cons :depth depth) stack)
                               (setq depth nested))
                             (push (cons :object (cadr x)) stack))
                           (progn
                             (write-char #\( out)
                             (push (cons :delimiter #\)) stack)
                             (push (cons :tail (cdr x)) stack)
                             (push (cons :object (car x)) stack)))))
                    ((vectorp x)
                     (write-char #\[ out)
                     (setf (gethash x active) t)
                     (push (cons :exit x) stack)
                     (push (cons :delimiter #\]) stack)
                     (loop for j downfrom (1- (length x)) to 0
                           do (push (cons :object (aref x j)) stack)
                              (when (plusp j) (push (cons :delimiter #\Space) stack))))
                    ((functionp x) (write-string "#<function>" out))
                    ((el-finalizer-p x) (write-string "#<finalizer>" out))
                    ((or (el-record-object-p x) (hash-table-p x))
                     (write-string "#s" out)
                     (setf (gethash x active) t)
                     (push (cons :exit x) stack)
                     (push (cons :object (if (hash-table-p x) (el-hash-description x)
                                             (coerce (el-record-components x) 'list))) stack))
                    (t (write-string "#<object>" out)))))))))

(defun el-condition-message (symbol)
  (let ((message (el-get symbol (el-intern "error-message")))
        (substitute (el-intern "substitute-command-keys")))
    ;; In a standalone session only text quoting is available.
    (cond ((el-symbol-function substitute)
           (or (handler-case (el-funcall substitute message) (elisp-error () nil))
               message))
          ((and (stringp message) (or (find #\' message) (find #\` message)))
           (let ((style (el-funcall (el-intern "text-quoting-style"))))
             (cond ((eq style (el-intern "straight")) (substitute #\' #\` message))
                   ((eq style (el-intern "curve"))
                    (substitute #\’ #\' (substitute #\‘ #\` message)))
                   (t message))))
          (t message))))

(defun el-error-message-string (descriptor)
  (unless (listp descriptor) (el-wrong-type "listp" descriptor))
  (let* ((name (car descriptor)) (data (cdr descriptor))
         (plain (eq name (el-intern "error")))
         (file (and (not plain) (el-condition-p name (el-intern "file-error"))))
         (noescape (or file (eq name (el-intern "user-error")) (eq name (el-intern "end-of-file"))))
         (message (if (or plain (and file (consp data)))
                      (when (consp data) (pop data))
                      (el-condition-message name))))
    (unless (el-string-p message) (setq message "peculiar error"))
    ;; A plain (error STRING) returns that very string, including properties.
    (when (and plain (null data)) (return-from el-error-message-string message))
    (let ((parts (list message)) (separator (if (zerop (length message)) "" ": ")))
      (el-matching-tail
       data (lambda (item)
              (push separator parts)
              (push (if (and noescape (el-string-p item)) item (print-elisp item noescape)) parts)
              (setq separator ", ")
              nil)
       t)
      (apply #'el-concat (nreverse parts)))))
