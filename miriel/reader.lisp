;;;; Textual Elisp syntax.  Symbols in source are case-sensitive and belong
;;;; to the guest obarray, independently of the current Common Lisp package.
(in-package #:miriel)

(defvar *el-standard-obarray* (find-package :miriel-symbols))

(defun el-intern (name)
  (cond ((equal name "nil") nil)
        ((equal name "t") t)
        (t (values (intern name *el-standard-obarray*)))))

(defun el-cached-symbol (name slot)
  ;; Intern on first use and refresh after UNINTERN or package replacement.
  ;; Function cells and dynamic and buffer-local bindings stay live.
  (let ((symbol (car slot)))
    (if (and symbol (eq (symbol-package symbol) *el-standard-obarray*))
        symbol
        (setf (car slot) (el-intern name)))))

(defmacro el-intern-literal (name)
  ;; Give each lookup its own mutable slot, even across saved images.
  (unless (stringp name) (error "Expected a literal symbol name, got ~S" name))
  (list 'el-cached-symbol name (list 'load-time-value '(list nil))))

;; Only the guest read functions honor rebinding of obarray.  Internal
;; compiler names and reader operators always use the standard obarray.
(defvar *el-reading-obarray* nil)

(defun el-read-name (name)
  (if *el-reading-obarray* (el-intern-in name *el-reading-obarray*) (el-intern name)))

;; Source occurrences are distinct objects. The obarray and all symbol
;; cells belong to the bare name, including for uninterned symbols.
(defstruct el-symbol-with-pos symbol pos)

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

(defun el-symbol-spelling (sym)
  (or (get sym 'el-symbol-spelling) (el-symbol-name sym)))

;; Runtime operators keep their identities in the bootstrap package.
;; Clearing the initial guest obarray gives future guest lookups an
;; empty table, just as replacing its buckets does in lread.c.
(defvar *el-cleared-obarray* nil)

(defun el-initial-symbol-p (symbol)
  (or (null symbol) (eq symbol t)
      (eq (symbol-package symbol) *el-standard-obarray*)
      (and *el-cleared-obarray*
           (eq symbol (gethash (symbol-name symbol) *el-cleared-obarray*)))))

(defun el-keyword-p (x)
  (and (symbolp x)
       (let ((name (symbol-name x)))
         (and (plusp (length name)) (eql (char name 0) #\:)
              (el-initial-symbol-p x)))))

(define-condition elisp-error (error)
  ((descriptor :initarg :descriptor :reader el-error-descriptor))
  (:report (lambda (c stream)
             (format stream "~A~@[ ~A~]" (el-symbol-name (el-remove-pos (el-error-symbol c)))
                     (when (el-error-data c) (print-elisp (el-error-data c)))))))

(define-condition incomplete-input (elisp-error) ())

(defun el-error-symbol (c) (car (el-error-descriptor c)))
(defun el-error-data (c) (cdr (el-error-descriptor c)))

(defun el-signal (name &optional data)
  (el-signal-descriptor (if (consp name) name
                            (cons (if (stringp name) (el-intern name) name) data))))

(defun el-signal-descriptor (descriptor &optional check-symbol)
  (let ((name (car descriptor)) (hook (el-signal-hook)))
    (when hook (funcall hook name (cdr descriptor)))
    ;; Like GNU signal_or_quit, consult the condition list after the hook.
    (when (and check-symbol
               (not (and (el-symbol-p name) (el-get name (el-intern "error-conditions")))))
      (el-signal "error" (list "Invalid error symbol" name)))
    (error 'elisp-error :descriptor descriptor)))

(defun el-error (fmt &rest args)
  (el-signal "error" (list (apply #'format nil fmt args))))

(defun el-invalid-read (position message)
  (el-signal "invalid-read-syntax" (list message position)))

(defun el-end-of-input (position)
  (error 'incomplete-input :descriptor (list (el-intern "end-of-file") position)))

;; Elisp strings can hold surrogates and codes above Unicode. Keep these
;; at their exact character offsets, leaving genuine U+FFFD intact.
;; A nested read on a different string must never see the outer codes.
(defvar *el-source-codes* nil)

(defun el-nonscalar-p (code)
  (or (> code #x10ffff) (<= #xd800 code #xdfff)))

(defun el-source-code (source index)
  (let ((code (char-code (char source index))))
    (if (and (= code #xfffd) (eq source (car *el-source-codes*)))
        (let ((extra (gethash index (cdr *el-source-codes*))))
          (when (and extra (not (and (typep extra '(integer 0 #x3fffff)) (el-nonscalar-p extra))))
            (el-invalid-read index "Invalid utf-8-emacs character code"))
          (or extra code))
        code)))

(defun el-space-p (ch)
  (or (<= (char-code ch) 32) (= (char-code ch) 160)))

(defun el-terminator-p (ch)
  (or (el-space-p ch) (find ch "()[];\"'`,#")))

;; A string has a fixed END. For a function stream the same scanner
;; requests just enough input to inspect the next character.
(defun el-input-available-p (index end)
  (if (integerp end) (< index end) (funcall end index)))

(defun el-input-position (ch source start end)
  (if (integerp end)
      (position ch source :start start :end end)
      (loop for i from start while (el-input-available-p i end)
            when (char= (char source i) ch) return i)))

(defun el-dot-tail-p (s i end)
  ;; A dot before a character literal introduces a tail, but a dot
  ;; immediately before a closing delimiter names the symbol ".".
  (or (not (el-input-available-p i end)) (el-space-p (char s i)) (find (char s i) "([;\"'`,#?")))

(defun el-skip-space (source index end)
  (loop while (el-input-available-p index end) for ch = (char source index)
        do (cond ((el-space-p ch) (incf index))
                 ((or (char= ch #\;)
                      (and (char= ch #\#) (el-input-available-p (1+ index) end)
                           (char= (char source (1+ index)) #\!)))
                  (setf index (or (el-input-position #\Newline source index end)
                                  (if (integerp end) end (length source)))))
                 (t (return))))
  index)

(defun el-nonfinite-literal (word end mantissa-end)
  ;; GNU Emacs encodes a NaN's sign and payload using the sign and
  ;; integer part of the significand.  The quiet bit is implicit.
  (let ((sign (if (char= (char word 0) #\-) #x8000000000000000 0)))
    (cond
      ((string= word "+INF" :start1 end :end1 (+ end 4))
       (miricl:bits-float (logior sign #x7ff0000000000000) 0d0))
      ((string= word "+NaN" :start1 end :end1 (+ end 4))
       (let* ((start (if (find (char word 0) "+-") 1 0))
              ;; With no leading integer, lread.c uses the initial
              ;; non-digit result of digit_to_number as the payload.
              (n (if (= start mantissa-end) -2 (parse-integer word :start start :end mantissa-end))))
         (miricl:bits-float (logior sign #x7ff8000000000000 (ldb (byte 51 0) n)) 0d0))))))

(defun el-decimal-end (word start)
  ;; Elisp only admits ASCII digits here. DIGIT-CHAR-P accepts other
  ;; Unicode decimal digits as well.
  (loop for i from start below (length word)
        unless (char<= #\0 (char word i) #\9) return i
        finally (return (length word))))

(defun el-decimal-float (word start dot mantissa-end end)
  ;; Convert the exact decimal once. The exponent in an Elisp token can
  ;; be much larger than the one the CL reader accepts in a float literal.
  (let* ((digits (remove #\. (subseq word start mantissa-end)))
         (fraction (max 0 (- mantissa-end dot 1)))
         (negative (char= (char word 0) #\-))
         (first (position-if-not (lambda (c) (char= c #\0)) digits))
         (power 0))
    (unless first (return-from el-decimal-float (if negative -0d0 0d0)))
    (when (< mantissa-end end)
      (let* ((i (1+ mantissa-end)) (sign (char word i)))
        ;; Once the exponent exceeds the entire significand plus the
        ;; binary64 decimal range, further digits cannot change rounding.
        (loop for j from (if (find sign "+-") (1+ i) i) below end
              while (<= power (+ (length digits) 324))
              do (setq power (+ (* power 10) (digit-char-p (char word j)))))
        (when (char= sign #\-) (setq power (- power)))))
    (let* ((scale (- power fraction))
           (order (+ scale (- (length digits) first 1)))
           (miricl:*trap-floating-point-overflow* nil)
           (magnitude
             (cond ((< order -324) 0d0)
                   ((> order 308) (miricl:bits-float #x7ff0000000000000 0d0))
                   (t (float (* (parse-integer digits :start first) (expt 10 scale)) 0d0)))))
      (if negative (- magnitude) magnitude))))

(defun el-decimal (word &optional prefix)
  ;; READ needs a complete token. STRING-TO-NUMBER consumes the longest
  ;; numeric prefix, so an incomplete exponent leaves the mantissa intact.
  (let* ((n (length word)) (start (if (and (plusp n) (find (char word 0) "+-")) 1 0))
         (integer-end (el-decimal-end word start)))
    (let ((i integer-end) (floating nil) mantissa-end)
      (when (and (< i n) (char= (char word i) #\.))
        (let ((frac (incf i)))
          (setq i (el-decimal-end word frac))
          (setq floating (> i frac))))
      (unless (or floating (> integer-end start)) (return-from el-decimal nil))
      (setq mantissa-end i)
      (when (and (< i n) (find (char word i) "eE"))
        (let ((j (1+ i)))
          (when (and (>= (- n j) 4) (or prefix (= (- n j) 4))
                     (char= (char word j) #\+) (find (char word (1+ j)) "IN"))
            (let ((value (el-nonfinite-literal word j integer-end)))
              (when value (return-from el-decimal value))))
          (when (and (< j n) (find (char word j) "+-")) (incf j))
          (let ((end (el-decimal-end word j)))
            (when (> end j) (setq floating t i end)))))
      (when (or prefix (= i n))
        (unless floating
          (return-from el-decimal (values (parse-integer word :end integer-end))))
        (el-decimal-float word start integer-end mantissa-end i)))))

(defun el-read-word (s start end shorthands origin &optional prefix)
  (let ((i start) (escaped nil))
    (loop while (and (el-input-available-p i end) (not (el-terminator-p (char s i))))
          do (when (char= (char s i) #\\)
               (setf escaped t)
               (unless (el-input-available-p (incf i) end) (el-end-of-input i)))
             (when (and *el-source-codes* (el-nonscalar-p (el-source-code s i)))
               (el-invalid-read i "Non-Unicode character in symbol name"))
             (incf i))
    (let* ((name (if escaped
                     (with-output-to-string (out)
                       (loop for j from start below i
                             do (when (char= (char s j) #\\) (incf j))
                                (write-char (char s j) out)))
                     (subseq s start i)))
           (word (cond ((eql prefix #\:) (make-symbol name))
                       ((eql prefix #\_) (el-read-name name))
                       ((and (not escaped) (el-decimal name)))
                       ((and shorthands (find-if-not (lambda (c) (find c "^*+-/<=>_|")) name))
                        (el-read-name (el-longhand name shorthands)))
                       (t (el-read-name name)))))
      (values (if (and origin word (symbolp word) (< start i))
                  (make-el-symbol-with-pos :symbol word :pos (+ origin start))
                  word)
              i))))

(defun el-read-radix (s start end base)
  (unless (<= 2 base 36) (el-invalid-read start "Invalid integer base"))
  (let* ((i (if (and (el-input-available-p start end) (find (char s start) "+-")) (1+ start) start))
         (digits i))
    (loop while (and (el-input-available-p i end) (digit-char-p (char s i) base)) do (incf i))
    (when (or (= i digits) (and (el-input-available-p i end) (not (el-terminator-p (char s i)))))
      (el-invalid-read start "Invalid digits for integer base"))
    (values (parse-integer s :start start :end i :radix base) i)))

(defun el-read-skip (source start end)
  ;; GNU lread.c uses #@00 as an actual nil datum, even under a quote.
  ;; For an ordinary #@ count the file byte offset is unusable on a
  ;; decoded string or buffer. Skip to the terminating unit separator.
  (let ((i start) (count 0))
    (loop while (and (el-input-available-p i end) (char<= #\0 (char source i) #\9)) do
      (setq count (+ (* count 10) (digit-char-p (char source i))))
      ;; Match the signed file offset checked by GNU skip_lazy_string.
      (unless (typep count '(signed-byte 64)) (el-invalid-read i "#@"))
      (incf i)
      (when (and (= i (+ start 2)) (zerop count))
        (unless (integerp end)
          (loop while (el-input-available-p i end) do (incf i)))
        (return-from el-read-skip (values (if (integerp end) end i) t))))
    ;; A positive count includes the separator after the digits.
    (when (and (plusp count) (el-input-available-p i end)) (incf i))
    (let ((stop (el-input-position (code-char 31) source i end)))
      (values (if stop (1+ stop) (if (integerp end) end (length source))) nil))))

(defun el-unicode-escape (s i end)
  (unless (and (el-input-available-p i end) (char= (char s i) #\{))
    (el-invalid-read i "Expected opening brace after \\N"))
  (let ((close (el-input-position #\} s (1+ i) end)))
    (unless close (el-end-of-input (if (integerp end) end (length s))))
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
      (unless (and (integerp code) (>= code 0) (not (el-nonscalar-p code)))
        (el-invalid-read i (format nil "\\N{~A}" name)))
      (values code (1+ close)))))

(defun el-escape (s i end stringp)
  ;; Collect event modifiers before reducing ASCII controls. Meta is
  ;; packed into a byte only when the complete string escape is known.
  (let ((modifiers 0) (controls 0) code)
    (loop
      (unless (el-input-available-p i end) (el-end-of-input i))
      (let* ((ch (char s i)) (simple (position ch "abtnvfreds")))
        (incf i)
        (cond
          ;; These string-only rules apply just after the first backslash.
          ;; A modifier followed by \SPC instead modifies a literal space.
          ((and stringp (zerop modifiers) (zerop controls)
                (member ch '(#\s #\Space #\Newline)))
           (if (char= ch #\s) (setq code 32) (return-from el-escape (values nil i))))
          ((or (char= ch #\^) (and (find ch "CMSAHs") (el-input-available-p i end) (char= (char s i) #\-)))
           (if (find ch "C^") (incf controls)
               (setq modifiers (logior modifiers (ash 1 (+ 22 (position ch "AsHSCM"))))))
           (unless (char= ch #\^) (incf i))
           (unless (el-input-available-p i end) (el-end-of-input i))
           (let ((next (char s i)))
             (incf i)
             (unless (char= next #\\) (setf code (el-source-code s (1- i))))))
          ((char= ch #\Newline) (el-error "Invalid escape char syntax: \\<newline>"))
          (simple (setf code (aref #(7 8 9 10 11 12 13 27 127 32) simple)))
          ((or (find ch "uxU") (char<= #\0 ch #\7))
           (let* ((octal (digit-char-p ch 8))
                  (base (if octal 8 16))
                  (width (case ch (#\u 4) (#\U 8)))
                  (start (if octal (decf i) i))
                  (stop (if width (+ i width) (when octal (+ i 3)))))
             ;; Numeric escapes may name surrogate code units. Only \N
             ;; requires a Unicode scalar. A hex event can carry all six
             ;; modifier bits, which must be split off before Control.
             (setq code 0)
             (loop while (and (or (null stop) (< i stop)) (el-input-available-p i end))
                   for digit = (and (< (char-code (char s i)) 128) (digit-char-p (char s i) base))
                   while digit do
                     (setq code (+ (* code base) digit))
                     (when (> code #xfffffff) (el-error "Character escape out of range at ~D" start))
                     (incf i))
             (when (or (= i start) (and width (/= i stop)))
               (el-error "Malformed character escape at ~D" start))
             (cond (width
                    (when (> code #x10ffff) (el-error "Non-Unicode character: 0x~X" code)))
                   ((and (<= 128 code 255) (or octal (= (- i start) 2)))
                    (incf code #x3fff00))
                   ((> code #x3fffff)
                    (setq modifiers (logior modifiers (logand code #xfc00000))
                          code (logand code #x3fffff))))))
          ((char= ch #\N) (multiple-value-setq (code i) (el-unicode-escape s i end)))
          ((find ch "CMSAH") (el-error "Invalid escape char syntax: \\~C not followed by -" ch))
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
  (unless (el-input-available-p i end) (el-end-of-input i))
  (let ((ch (char s i)) code)
    (incf i)
    ;; A literal space or tab can also separate the next token, as in
    ;; (? x). Escaped whitespace still requires a delimiter.
    (when (member ch '(#\Space #\Tab))
      (return-from el-read-character (values (char-code ch) i)))
    (if (char= ch #\\)
        (multiple-value-setq (code i) (el-escape s i end nil))
        (setf code (el-source-code s (1- i))))
    (when (find ch "()[];\"")
      (let* ((key (el-intern "lread--unescaped-character-literals"))
             (seen (el-value key)))
        (el-list-length seen)
        (unless (member code seen) (el-set key (cons code seen) nil))))
    ;; The character literal for a raw byte denotes its unibyte code.
    (when (>= (logand code #x3fffff) #x3fff80) (setq code (logandc2 code #x3fff00)))
    ;; Unlike symbols, characters can be adjacent, including in vectors
    ;; like [?=?c]. The following dot may also start another token.
    (when (el-input-available-p i end)
      (let ((next (char s i)))
        (unless (or (<= (char-code next) 32) (find next "()[];\"'`,#?."))
          (el-invalid-read (1- i) "?"))))
    (values code i)))

;; Callers exclude simple vectors and CL strings first. For byte and wide
;; strings miricl reports (UNSIGNED-BYTE 8) and (UNSIGNED-BYTE 32) even on
;; adjustable and displaced views. Read the element type once to avoid
;; upgrading those type specifiers on every TYPEP.
(defun el-unsigned-vector-width (object)
  (let ((type (array-element-type object)))
    (and (consp type) (eq (car type) 'unsigned-byte) (second type))))

(defun el-byte-string-p (object)
  (and (vectorp object) (not (stringp object)) (not (simple-vector-p object))
       (eql (el-unsigned-vector-width object) 8)))

;; Wide storage preserves Emacs-specific codes and distinguishes multibyte
;; strings even when they are empty or contain only ASCII.
(defun el-wide-string-p (object)
  (and (vectorp object) (not (stringp object)) (not (simple-vector-p object))
       (eql (el-unsigned-vector-width object) 32)))

(defun el-string-p (object)
  (or (stringp object)
      (and (vectorp object) (not (simple-vector-p object))
           (case (el-unsigned-vector-width object) ((8 32) t)))))

;; CLEAR-STRING can change both element type and length. Keep the
;; original vector as the guest object, including in EQ tables, and
;; follow its new storage only when accessing the contents.
(defvar *el-cleared-strings* nil)

(defun el-string-data (object)
  (if (and *el-cleared-strings* (vectorp object))
      (values (gethash object *el-cleared-strings* object))
      object))

(defun el-check-string (object)
  (unless (el-string-p object) (el-wrong-type "stringp" object))
  (el-string-data object))

(defun el-restore-string-codes (text extra)
  ;; A CL string stream holds Unicode scalars. Keep the exceptional
  ;; Emacs codes at their output offsets across escapes and delimiters.
  (if extra
      (let ((codes (map '(vector (unsigned-byte 32)) #'char-code text)))
        (dolist (entry extra codes) (setf (aref codes (car entry)) (cdr entry))))
      text))

(defun el-read-string (s i end)
  ;; A byte escape with bit 7 set gives a byte in a unibyte string
  ;; and an eight-bit character in a multibyte string. Keep the sparse
  ;; positions in output coordinates, accounting for escape lengths.
  (let* ((extra nil) (multibyte nil) (offset 0)
         (value (with-output-to-string (out)
                 (loop
                   (unless (el-input-available-p i end) (el-end-of-input i))
                   (let ((ch (char s i)) code)
                     (incf i)
                     (case ch
                       (#\" (return))
                       (#\\ (multiple-value-setq (code i) (el-escape s i end t)))
                       (otherwise (setq code (el-source-code s (1- i)))))
                     (when code
                       (when (> code #x3fffff) (el-invalid-read (1- i) "Invalid modifier in string"))
                       (when (<= 128 code #x3fff7f) (setq multibyte t))
                       (if (el-nonscalar-p code)
                           (progn (push (cons offset code) extra)
                                  (write-char (code-char #xfffd) out))
                           (write-char (code-char code) out))
                       (incf offset)))))))
    (let ((codes (el-restore-string-codes value extra)))
      (values (if (and extra (not multibyte))
                  (map '(vector (unsigned-byte 8)) (lambda (c) (logand c 255)) codes)
                  codes)
              i))))

(defun el-read-bool-vector (s i end)
  (let ((from (- i 2)) (size 0))
    (loop while (and (el-input-available-p i end) (char<= #\0 (char s i) #\9))
          do (setq size (+ (* 10 size) (digit-char-p (char s i))))
             (when (>= size array-dimension-limit)
               (el-invalid-read from "Bool-vector length exceeds array dimensions"))
             (incf i))
    (unless (and (el-input-available-p i end) (char= (char s i) #\"))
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
  (when *el-string-properties* (values (gethash (el-string-data string) *el-string-properties*))))

(defun el-store-string-runs (string runs &optional keep-empty)
  (cond ((if keep-empty runs (some #'cdr runs))
         (unless *el-string-properties*
           (setq *el-string-properties* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
         (setf (gethash (el-string-data string) *el-string-properties*) runs))
        (*el-string-properties* (remhash (el-string-data string) *el-string-properties*)))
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

(defun el-finish-circular-read (replacements)
  ;; Most backreferences already point to their final cons cell. A
  ;; vector, record or text property can instead contain a temporary
  ;; cell standing for a non-cons object. Resolve all such links in one
  ;; pass after reading the complete datum, including nested cycles.
  (let ((seen (make-hash-table :test 'eq)) (todo (loop for x being the hash-values of replacements collect x)))
    (flet ((link (child)
             (let ((result (gethash child replacements child)))
               (when (or (consp result) (vectorp result) (el-record-object-p result))
                 (push result todo))
               result)))
      (loop while todo for x = (pop todo) unless (gethash x seen) do
        (setf (gethash x seen) t)
        (cond ((consp x)
               (setf (car x) (link (car x)) (cdr x) (link (cdr x))))
              ((el-string-p x)
               (loop for run in (el-string-runs x) do (link (cdr run))))
              ((bit-vector-p x))
              (t (let ((slots (if (vectorp x) x (el-record-components x))))
                   (dotimes (i (length slots))
                     (setf (aref slots i) (link (aref slots i)))))))))
    nil))

(defun el-substitute-object-in-subtree (object placeholder completed)
  ;; COMPLETED hints at possible cycle roots. The reader already keeps
  ;; a visited set for all containers, including user-constructed cycles.
  (unless (or (eq completed t) (hash-table-p completed))
    (el-wrong-type "hash-table-p" completed))
  (when (or (consp object) (vectorp object) (el-record-object-p object))
    (let ((replacements (make-hash-table :test 'eq)))
      (setf (gethash placeholder replacements) object)
      (el-finish-circular-read replacements))))

(defun read-elisp (source &optional (start 0) (end (length source)) origin)
  "Return the next form, offset immediately after it, and an EOF flag.
With ORIGIN, position symbols by adding it to their source indices.
An unfinished form signals INCOMPLETE-INPUT for the interactive reader."
  (unless (and (stringp source) (integerp start) (integerp end)
               (<= 0 start end (length source)))
    (el-signal "args-out-of-range" (list source start end)))
  (when (and origin (not (and (integerp origin) (<= 0 (+ origin start))
                              (<= (+ origin (1- end)) most-positive-fixnum))))
    (el-signal "args-out-of-range" (list origin start end)))
  (el-read-input source start end origin))

(defun el-read-input (source start end origin &optional literal-strings)
  ;; An explicit stack keeps reading deeply nested data independent of the
  ;; host stack. Frames contain kind, opener, reversed elements and dot state.
  (let ((i start) (shorthands (el-cell (el-intern "read-symbol-shorthands"))) frames numbers replacements)
    (loop
      (setf i (el-skip-space source i end))
      (unless (el-input-available-p i end)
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
                          (#\# (setq origin (fifth f))
                               (el-string-literal (nreverse (third f)) (second f)))
                          (otherwise (nreconc (third f) (fifth f))))
                   from (second f))))
          ((#\' #\` #\,)
           (let ((name (cond ((char= ch #\') "quote")
                             ((char= ch #\`) "`")
                             ((and (el-input-available-p i end) (char= (char source i) #\@)) (incf i) ",@")
                             (t ","))))
             (push (list (el-intern name) from) frames) (setf ready nil)))
          (#\#
           (unless (el-input-available-p i end) (el-invalid-read from "Incomplete # syntax"))
           (let* ((prefix (char source i)) (base (position prefix "box" :test #'char-equal)))
             (incf i)
             (cond
               ((char= prefix #\') (push (list (el-intern "function") from) frames) (setf ready nil))
               ((char= prefix #\#) (setf item (el-read-name "")))
               ;; As in lread.c, record and text-property contents keep
               ;; their actual symbols. Resume positioning after the close.
               ((char= prefix #\() (push (list #\# from nil nil origin) frames)
                (setq origin nil ready nil))
               ((char= prefix #\&) (multiple-value-setq (item i) (el-read-bool-vector source i end)))
               ((char= prefix #\@) (multiple-value-setq (i ready) (el-read-skip source i end)))
               ((member prefix '(#\: #\_))
                (multiple-value-setq (item i) (el-read-word source i end nil origin prefix)))
               ((char= prefix #\s)
                (unless (and (el-input-available-p i end) (char= (char source i) #\())
                  (el-invalid-read from "Expected #s(...)"))
                (push (list :record from origin) frames)
                (push (list #\( i nil nil nil) frames)
                (incf i)
                (setq origin nil ready nil))
               (base (multiple-value-setq (item i)
                       (el-read-radix source i end (aref #(2 8 16) base))))
               ((digit-char-p prefix)
                (let ((number (digit-char-p prefix)))
                  (loop while (and (el-input-available-p i end) (digit-char-p (char source i))) do
                    (setq number (+ (* number 10) (digit-char-p (char source i))))
                    (unless (typep number 'fixnum) (el-invalid-read from "Invalid # number"))
                    (incf i))
                  (unless (el-input-available-p i end) (el-invalid-read from "Incomplete # syntax"))
                  (let ((op (char source i)))
                    (incf i)
                    (cond ((char-equal op #\r)
                           (multiple-value-setq (item i) (el-read-radix source i end number)))
                          ((not (el-cell (el-intern "read-circle")))
                           (el-invalid-read from "Circular read syntax disabled"))
                          ((char= op #\=)
                           (unless numbers (setq numbers (make-hash-table :test 'eql)))
                           (let ((cell (cons nil nil)))
                             (setf (gethash number numbers) cell)
                             (push (list :numbered from number cell) frames))
                           (setq ready nil))
                          ((char= op #\#)
                           (multiple-value-bind (object present) (when numbers (gethash number numbers))
                             (unless present (el-invalid-read from "Undefined # reference"))
                             (setq item object)))
                          (t (el-invalid-read (1- i) (subseq source from i)))))))
               (t (el-invalid-read (1- i) (subseq source from i))))))
          (#\" (multiple-value-setq (item i) (el-read-string source i end))
               ;; Record provenance only. In particular, do not merge EQ
               ;; hash keys at read time or split a numbered reference.
               (when (and literal-strings (not numbers) (stringp item))
                 (setf (gethash item literal-strings) t)))
          (#\? (multiple-value-setq (item i) (el-read-character source i end)))
          (otherwise
           (if (and (char= ch #\.) (el-dot-tail-p source i end))
               (let ((f (car frames)))
                 (unless (and (eql (first f) #\() (third f) (null (fourth f)))
                   (el-invalid-read from "Misplaced dot"))
                 (setf (fourth f) :pending ready nil))
               (multiple-value-setq (item i) (el-read-word source from end shorthands origin)))))
        ;; A function stream owns its one character of lookahead. Return
        ;; the delimiter even between elements of the same list.
        (when (and (functionp end) (< i (length source))) (funcall end i t))
        (when ready
          (loop
            (when (and *el-source-ranges* (consp item))
              (setf (gethash item *el-source-ranges*) (cons from i)))
            (unless (and frames (symbolp (caar frames))) (return))
            (let ((prefix (pop frames)))
              (setf from (second prefix))
              (case (first prefix)
                (:record (setq origin (third prefix) item (el-structure-literal item from)))
                (:numbered
                 (let ((cell (fourth prefix)))
                   (cond ((eq item cell) (el-invalid-read from "nonsensical self-reference"))
                         ;; Like GNU lread.c, turn the pending reference
                         ;; itself into the result when reading a cons.
                         ((consp item) (setf (car cell) (car item) (cdr cell) (cdr item) item cell))
                         (t (setf (gethash (third prefix) numbers) item)
                            (when (or (vectorp item) (el-record-object-p item))
                              (unless replacements (setq replacements (make-hash-table :test 'eq)))
                              (setf (gethash cell replacements) item))))))
                (otherwise (setq item (list (first prefix) item))))))
          (let ((f (car frames)))
            (unless f
              (when replacements (el-finish-circular-read replacements))
              (return (values item i nil)))
            (case (fourth f)
              (:pending (setf (fourth f) :done (fifth f) item))
              (:done (el-invalid-read from "More than one dotted tail"))
              (otherwise (push item (third f))))))))))

(defun el-print-symbol (x out noescape gensyms extra)
  (let ((name (el-symbol-name x)) (spelling (get x 'el-symbol-spelling)))
    (when (and gensyms (not (el-initial-symbol-p x)))
      (write-string "#:" out)
      (when (zerop (length name)) (return-from el-print-symbol extra)))
    (cond ((and noescape (not spelling)) (write-string name out))
          ((zerop (length name)) (write-string "##" out))
          (t (unless noescape
               (when (or (and (char= (char name 0) #\.)
                              (not (and (> (length name) 1) (< (char-code (char name 1)) 128)
                                        (alpha-char-p (char name 1)))))
                         (char= (char name 0) #\?) (el-decimal name))
                 (write-char #\\ out)))
             (loop for ch across name for i from 0
                   for code = (and spelling (el-multibyte-code spelling i))
                   do (cond ((and code (el-nonscalar-p code))
                             (push (cons (file-position out) code) extra))
                            ((and (not noescape) (or (el-terminator-p ch) (char= ch #\\)))
                             (write-char #\\ out)))
                      (write-char ch out))))
    extra))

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

;; A unibyte output buffer cannot hold an arbitrary character as text.
(defvar *el-print-to-unibyte* nil)

(defun el-print-string (string out noescape &optional bits truncated)
  (setq string (el-string-data string))
  (when noescape (write-string (el-string string) out) (return-from el-print-string nil))
  (write-char #\" out)
  (let ((lines (el-cell (el-intern "print-escape-newlines")))
        (control (el-cell (el-intern "print-escape-control-characters")))
        (octal (and (el-byte-string-p string)
                    (or bits (not *el-print-to-unibyte*) (el-cell (el-intern "print-escape-nonascii")))))
        (escaped (and (not (el-byte-string-p string))
                      (or *el-print-to-unibyte* (el-cell (el-intern "print-escape-multibyte"))))))
    (loop with hex = nil for i below (length string) for c = (el-string-code string i)
          do (cond ((and lines (or (= c 10) (= c 12)))
                    (write-string (if (= c 10) "\\n" "\\f") out))
                   ((or (>= c #x3fff80) (and octal (> c 127))
                        (and control (or (< c 32) (= c 127))))
                    ;; Pad short escapes before a following octal digit.
                    (format out (if (and (< (1+ i) (length string))
                                         (<= 48 (el-string-code string (1+ i)) 55))
                                    "\\~3,'0O" "\\~O")
                            (logand c 255)))
                   ((or (el-nonscalar-p c) (and escaped (> c 127)))
                    (write-string (string-downcase (format nil "\\x~4,'0X" c)) out))
                   (t (let ((ch (code-char c)))
                        (when (and hex (digit-char-p ch 16)) (write-string "\\ " out))
                        (when (member ch '(#\" #\\)) (write-char #\\ out))
                        (write-char ch out))))
             (setq hex (and (< c #x3fff80) (or (el-nonscalar-p c) (and escaped (> c 127)))))))
  (when truncated (write-string " ..." out))
  (write-char #\" out))

(defun el-print-bool-vector (bits out limit)
  ;; For a bool-vector print-length counts bytes of its string literal.
  (let* ((size (ceiling (length bits) 8)) (n (if limit (min limit size) size))
         (bytes (make-array n :element-type '(unsigned-byte 8))))
    (loop for i below n for start = (* i 8) do
      (setf (aref bytes i)
            (loop for j from start below (min (length bits) (+ start 8))
                  sum (ash (aref bits j) (- j start)))))
    (format out "#&~D" (length bits))
    (el-print-string bytes out nil t (< n size))))

(defun el-quote-prefix (form depth)
  (when (and (consp (cdr form)) (null (cddr form)))
    (let ((op (car form)))
      (when (and (not (symbolp op)) (el-enabled-position-p op))
        (setq op (el-symbol-with-pos-symbol op)))
      (cond ((eq op (el-intern "quote")) "'")
            ((eq op (el-intern "function")) "#'")
            ((eq op (el-intern "`")) (values "`" (1+ depth)))
            ((and (plusp depth) (eq op (el-intern ","))) (values "," (1- depth)))
            ((and (plusp depth) (eq op (el-intern ",@"))) (values ",@" (1- depth)))))))

(defun el-printable-closure-p (x)
  ;; Only source closures expose all the public slots. Native functions
  ;; without retained source still use the unreadable-object printer.
  (and (functionp x) (fboundp 'el-lambda-info)
       (getf (el-lambda-info x) :source-body)))

(defun el-print-elements (x)
  (cond ((vectorp x) x)
        ((functionp x)
         (let ((slots (make-array (el-closure-length (el-lambda-info x)))))
           (dotimes (i (length slots) slots)
             (setf (aref slots i) (el-closure-ref x i)))))
        (t (el-record-components x))))

(defun el-print-candidate-p (x gensyms)
  (or (consp x)
      (and (vectorp x) (plusp (length x)) (not (bit-vector-p x)))
      (and gensyms (symbolp x) (not (el-initial-symbol-p x)))
      (hash-table-p x) (el-record-object-p x) (el-printable-closure-p x)))

(defun el-print-numbers (object gensyms &optional preprocess)
  ;; Allocate labels on the second visit, in traversal order. Negative
  ;; labels have not yet been printed. cl-print.el supplies its own EQ
  ;; table and uses the singleton entries to detect subsequent sharing.
  (let* ((continuous (el-cell (el-intern "print-continuous-numbering")))
         (slot (el-intern "print-number-table"))
         (old (when (or continuous preprocess) (el-cell slot)))
         (table (and (hash-table-p old)
                     (or (member (hash-table-test old) '(eq eql))
                         (eq (hash-table-test old) (el-intern "eq")))
                     (not (el-weak-options old))
                     old))
         (count 0) (todo (list object)))
    (when (and table (not preprocess))
      (el-maphash (lambda (x mark)
                    (when (and (typep mark 'fixnum) (el-print-candidate-p x t))
                      (setq count (max count (abs mark)))))
                  table))
    (loop while todo for x = (pop todo) when (el-print-candidate-p x gensyms) do
      (unless table (setq table (make-hash-table :test 'eq)))
      (let ((mark (el-gethash x table)))
        (cond ((or (eq mark t) (and continuous (symbolp x) (not mark)))
               (el-puthash x (- (incf count)) table))
              ((not mark)
               (el-puthash x t table)
               (cond ((consp x) (when (cdr x) (push (cdr x) todo)) (push (car x) todo))
                     ((el-string-p x) (dolist (run (el-string-runs x)) (push (cdr run) todo)))
                     ((hash-table-p x)
                      (el-maphash (lambda (k v) (push v todo) (push k todo)) x))
                     ((not (symbolp x))
                      (let ((slots (el-print-elements x)))
                        (loop for i downfrom (1- (length slots)) to 0
                              do (push (aref slots i) todo)))))))))
    (when (and table (not preprocess))
      (el-maphash (lambda (key mark) (when (eq mark t) (el-remhash key table))) table))
    (when (or table (not preprocess)) (el-set slot table nil))
    table))

(defvar *el-object-printers* (make-hash-table :test 'eq))

(defun el-print-unreadable (x out noescape)
  (let* ((key (el-intern "print-unreadable-function")) (fn (el-cell key))
         (text (and fn (el-function-p fn)
                    ;; print.c passes the escape flag (t for prin1) and
                    ;; suppresses the callback during a recursive print.
                    (progv (list key) (list (el-binding-value key nil))
                      (el-funcall fn x (not noescape))))))
    (cond (text (when (el-string-p text) (write-string (el-string text) out)))
          ((or (functionp x) (el-special-form-p x))
           (let ((name (el-subr-name x)))
             (if name (format out "#<subr ~A>" name) (write-string "#<function>" out))))
          ((el-finalizer-p x) (write-string "#<finalizer>" out))
          (t (let ((printer (gethash (type-of x) *el-object-printers*)))
               (if printer (funcall printer x out noescape)
                   (write-string "#<object>" out)))))))

(defun el-print-fields (string)
  ;; Charset properties survive the default setting if any non-ASCII
  ;; character has an unexpected charset. Never alter the source plist.
  (setq string (el-string-data string))
  (let ((runs (el-string-runs string)))
    (when runs
      (let* ((charset (el-intern "charset"))
             (setting (el-cell (el-intern "print-charset-text-property")))
             (keep (or (eq setting t)
                       (and setting
                            (loop with end = (length string) for (a . plist) in runs
                                  for tail = (el-plist-member plist charset)
                                  thereis (and tail
                                               (loop for i from a below end for c = (el-string-code string i)
                                                     thereis (and (> c 127)
                                                                  (or (not (fboundp 'el-char-charset))
                                                                      (not (eq (cadr tail) (el-char-charset c)))))))
                                  do (setq end a))))))
        (loop with end = (length string) and fields
              for (start . plist) in runs
              do (when (and (not keep) (el-plist-member plist charset))
                   (el-check-property-list plist)
                   (setq plist (loop for (k v) on plist by #'cddr unless (eq k charset) append (list k v))))
                 ;; As in print.c:print_interval, emit each nonempty
                 ;; interval even when adjacent plists compare equal.
                 (when plist (setq fields (list* start end plist fields)))
                 (setq end start)
              finally (return fields))))))

(defun el-print-reference (x numbers out)
  (let ((n (and numbers (el-gethash x numbers))))
    (cond ((integerp n)
           (if (minusp n)
               (progn (format out "#~D=" (- n)) (el-puthash x (- n) numbers) nil)
               (progn (format out "#~D#" n) t)))
          ((el-string-p n) (write-string (el-string n) out) t))))

(defun el-graphic-base-p (n)
  (cond ((< n 128) (< 32 n 127))
        ((el-nonscalar-p n) nil)
        (t
         (let ((table (el-cell (el-intern "unicode-category-table"))))
           (if (and (el-char-table-p table) (= 5 (length (el-char-table-extras table))))
               (let ((category (el-unicode-value (el-char-table-extras table) (el-char-ref table n))))
                 (and (symbolp category)
                      (or (eq category (el-intern "Co"))
                          (let ((name (el-symbol-name category)))
                            (and (plusp (length name)) (find (char name 0) "LNPS"))))))
               ;; Standalone Miriel has no editor Unicode database.
               (graphic-char-p (code-char n)))))))

(defun el-print-integer (number out noescape)
  (let ((escape (case number (8 #\b) (9 #\t) (10 #\n) (12 #\f) (13 #\r) (32 #\s))))
    (if (or escape (el-graphic-base-p number))
        (progn
          (write-char #\? out)
          (when (or escape (and (not noescape) (find (code-char number) ";\"'\\(){}[]")))
            (write-char #\\ out))
          (write-char (or escape (code-char number)) out))
        (format out "~D" number))))

(defun el-printed-string (value &optional noescape)
  (let* ((gensyms (el-cell (el-intern-literal "print-gensym")))
         (characters (el-cell (el-intern-literal "print-integers-as-characters")))
         (circle (el-cell (el-intern-literal "print-circle")))
         (numbers (when circle (el-print-numbers value gensyms)))
         (quoted (el-cell (el-intern-literal "print-quoted")))
         (limit (el-cell (el-intern-literal "print-length")))
         (max-level (el-cell (el-intern-literal "print-level"))))
    ;; Without numbering, an unquoted string needs no traversal. Keep a
    ;; fresh, property-free snapshot for mutable results and function streams.
    ;; EL-STRING already copies when converting byte or wide storage.
    (when (and noescape (not circle) (el-string-p value))
      (let ((data (el-string-data value)))
        (return-from el-printed-string (if (stringp data) (copy-seq data) (el-string data)))))
    (let ((out (make-string-output-stream)) extra (depth 0) (level 0)
          (stack (list (cons :object value))) (active (make-hash-table :test 'eq)))
      (unless (and (typep limit 'fixnum) (>= limit 0)) (setq limit nil))
      (unless (typep max-level 'fixnum) (setq max-level nil))
      (flet ((queue (op x) (push (cons op x) stack))
             (enter (x close)
               (setf (gethash x active) level)
               (incf level)
               (push (cons :close (cons x close)) stack)))
        (loop while stack for task = (pop stack) for x = (cdr task) do
          (case (car task)
            (:exit (remhash x active))
            (:close (remhash (car x) active) (decf level) (write-string (cdr x) out))
            (:depth (setq depth x))
            (:text (write-string x out))
            (:fields
             ;; Property positions and hash metadata aren't list elements.
             (when (cdr x) (queue :fields (cdr x)) (queue :text " "))
             (queue :object (car x)))
            (:tail
             (let ((n (car x)) (tail (cdr x)))
               (cond ((null tail))
                     ((or (not (consp tail)) (and numbers (el-gethash tail numbers)))
                      (write-string " . " out) (queue :object tail))
                     ((and limit (>= n limit)) (write-string " ..." out))
                     ((gethash tail active) (format out " . #~D" (gethash tail active)))
                     (t (write-char #\Space out)
                        (setf (gethash tail active) n)
                        (queue :exit tail)
                        (queue :tail (cons (1+ n) (cdr tail)))
                        (queue :object (car tail))))))
            (:elements
             (let ((i (car x)) (data (cdr x)))
               (when (< i (length data))
                 (when (plusp i) (write-char #\Space out))
                 (if (and limit (>= i limit))
                     (write-string "..." out)
                     (progn (incf (car x)) (queue :elements x)
                            (queue :object (aref data i)))))))
            (:object
             (cond
               ((and numbers (el-print-candidate-p x gensyms) (el-print-reference x numbers out)))
               ((symbolp x) (setq extra (el-print-symbol x out noescape gensyms extra)))
               ((integerp x) (if characters (el-print-integer x out noescape) (format out "~D" x)))
               ((floatp x) (el-print-float x out))
               ((el-symbol-with-pos-p x)
                (unless (el-cell (el-intern-literal "print-symbols-bare"))
                  (write-string "#<symbol " out)
                  (queue :text ">")
                  (queue :object (el-symbol-with-pos-pos x))
                  (queue :text " at "))
                (queue :object (el-symbol-with-pos-symbol x)))
               ((bit-vector-p x) (el-print-bool-vector x out limit))
               ((gethash x active) (format out "#~D" (gethash x active)))
               ((el-string-p x)
                (let ((fields (unless noescape (el-print-fields x))))
                  (when fields
                    (write-string "#(" out)
                    (enter x ")") (queue :fields fields) (queue :text " ")))
                (el-print-string x out noescape))
               ;; As in print.c, bracketed elements add to depth but the
               ;; level check applies when entering a parenthesized list.
               ((and (consp x) max-level (>= level max-level)) (write-string "..." out))
               ((consp x)
                (multiple-value-bind (prefix nested) (and quoted (el-quote-prefix x depth))
                  (cond (prefix
                         (write-string prefix out)
                         (if nested
                             (progn (enter x "") (queue :depth depth) (setq depth nested))
                             (progn (setf (gethash x active) level) (queue :exit x)))
                         (queue :object (cadr x)))
                        (t
                         (write-char #\( out)
                         (enter x ")")
                         (setf (gethash x active) 0)
                         (if (eql limit 0)
                             (write-string "..." out)
                             (progn (queue :tail (cons 1 (cdr x))) (queue :object (car x))))))))
               ((or (vectorp x) (el-record-object-p x) (el-printable-closure-p x))
                (write-string (cond ((vectorp x) "[") ((functionp x) "#[") (t "#s(")) out)
                (enter x (if (or (vectorp x) (functionp x)) "]" ")"))
                (queue :elements (cons 0 (el-print-elements x))))
               ((hash-table-p x)
                (multiple-value-bind (header items truncated) (el-hash-description x limit)
                  (write-string "#s(" out)
                  (enter x ")")
                  (when (or items truncated)
                    (queue :text ")")
                    (when truncated (queue :text (if items " ..." "...")))
                    (when items (queue :fields items))
                    (queue :text " data ("))
                  (queue :fields header)))
               (t (el-print-unreadable x out noescape)))))))
      (el-restore-string-codes (get-output-stream-string out) extra))))

(defun print-elisp (value &optional noescape)
  "Render an Elisp value for a host that accepts Unicode text."
  (el-display-string (el-printed-string value noescape)))

(defun el-condition-message (symbol)
  (let ((message (el-get symbol (el-intern "error-message")))
        (substitute (el-intern "substitute-command-keys")))
    ;; In a standalone session only text quoting is available.
    (cond ((el-symbol-function substitute)
           (or (handler-case (el-funcall substitute message) (elisp-error () nil))
               message))
          ((el-string-p message) (el-quote-literal message (el-text-quoting-style)))
          (t message))))

(defun el-error-message-string (descriptor)
  (unless (listp descriptor) (el-wrong-type "listp" descriptor))
  (let* ((name (car descriptor)) (data (cdr descriptor))
         (plain (el-eq name (el-intern "error")))
         (file (and (not plain) (el-condition-p name (el-intern "file-error"))))
         (noescape (or file (el-eq name (el-intern "user-error")) (el-eq name (el-intern "end-of-file"))))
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
              (push (if (and noescape (el-string-p item)) item (el-printed-string item noescape)) parts)
              (setq separator ", ")
              nil)
       t)
      (el-concat-sequences (nreverse parts)))))
