;;;; Syntax table primitives for subr.el and derived modes.
(in-package #:miriel)

;; The index is the syntax class in a raw descriptor. Plain descriptors
;; can be shared across table entries, including ranges mapped by Lisp.
(defvar *el-syntax-classes* " .w_()'\"$\\/<>@!|")
(defvar *el-plain-syntax*
  (let ((entries (make-array (length *el-syntax-classes*))))
    (dotimes (i (length entries) entries) (setf (aref entries i) (list i)))))

(defun el-syntax-class-code (letter)
  (case letter
    (#\- 0) (#\W 2)
    (otherwise (position letter *el-syntax-classes*))))

(defun el-string-to-syntax (string)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (let* ((s (el-string string)) (n (length s))
         (code (and (plusp n) (el-syntax-class-code (char s 0))))
         (match (when (> n 1) (char-code (char s 1)))))
    (unless code (el-error "Invalid syntax descriptor ~S" s))
    ;; Inheritance uses the ordinary nil entry of a character table.
    (unless (= code 13)
      (when (eql match 0) (setq match nil n 1))
      (when (eql match 32) (setq match nil))
      (loop for i from 2 below n for c = (char s i)
            for flag = (position c "1234pbnc")
            until (zerop (char-code c))
            when flag do (setq code (logior code (ash 1 (+ 16 flag)))))
      (if (or match (> code 15)) (cons code match) (aref *el-plain-syntax* code)))))

(el-put (el-intern "syntax-table") (el-intern "char-table-extra-slots") 0)

(defun el-initial-syntax-table ()
  ;; Bootstrap defaults before international/characters.el refines them.
  (let ((table (el-make-char-table (el-intern "syntax-table") (aref *el-plain-syntax* 0))))
    (el-set-char-range table '(0 . 127) (aref *el-plain-syntax* 1))
    (dolist (c '(9 10 12 13 32)) (el-char-set table c (aref *el-plain-syntax* 0)))
    (dolist (range '(36 37 (48 . 57) (65 . 90) (97 . 122) (128 . #x3fffff)))
      (el-set-char-range table range (aref *el-plain-syntax* 2)))
    (loop for c across "_-+*/&|<>=" do (el-char-set table (char-code c) (aref *el-plain-syntax* 3)))
    (loop for open across "([{" for close across ")]}" do
      (el-char-set table (char-code open) (cons 4 (char-code close)))
      (el-char-set table (char-code close) (cons 5 (char-code open))))
    (el-char-set table (char-code #\") (aref *el-plain-syntax* 7))
    (el-char-set table (char-code #\\) (aref *el-plain-syntax* 9))
    table))

(defvar *el-standard-syntax-table* (el-initial-syntax-table))
(el-defvar (el-intern "mirimacs--syntax-table") *el-standard-syntax-table*)
(el-make-variable-buffer-local (el-intern "mirimacs--syntax-table"))
(el-defvar (el-intern "parse-sexp-lookup-properties") nil)
;; syntax.el advances this position and invalidates it on edits.
(el-defvar (el-intern "syntax-propertize--done") -1)
(el-make-variable-buffer-local (el-intern "syntax-propertize--done"))

(defun el-syntax-table-p (table)
  (and (el-char-table-p table) (eq (el-char-table-purpose table) (el-intern "syntax-table"))))

(defun el-check-syntax-table (table)
  (if (el-syntax-table-p table) table (el-wrong-type "syntax-table-p" table)))

(defun el-syntax-table ()
  (el-check-syntax-table (el-value (el-intern "mirimacs--syntax-table"))))

(el-primitives
 ("syntax-table-p" (object) el-syntax-table-p)
 ("syntax-table" () el-syntax-table)
 ("string-to-syntax" (string) el-string-to-syntax))
(def-el "standard-syntax-table" () *el-standard-syntax-table*)
(def-el "set-syntax-table" (table)
  (el-set (el-intern "mirimacs--syntax-table") (el-check-syntax-table table)))
(def-el "copy-syntax-table" (&optional table)
  (let ((copy (el-copy-char-table (el-check-syntax-table (or table *el-standard-syntax-table*)))))
    (setf (el-char-table-default copy) nil)
    (unless (el-char-table-parent copy)
      (setf (el-char-table-parent copy) *el-standard-syntax-table*))
    copy))

(def-el "modify-syntax-entry" (char newentry &optional syntax-table)
  ;; The char-table range setter also accepts nil and t for bulk updates.
  (unless (consp char) (el-check-char-code char))
  (el-set-char-range (if syntax-table (el-check-syntax-table syntax-table) (el-syntax-table))
                     char (el-string-to-syntax newentry))
  nil)

(defun el-syntax-class-to-char (class)
  (unless (integerp class) (el-wrong-type "fixnump" class))
  (unless (<= 0 class 15) (el-signal "args-out-of-range" (list 15 class)))
  (char-code (char *el-syntax-classes* class)))

(defun el-syntax-class (entry)
  ;; Raw entries can also come from aset on a public character table.
  (cond ((null entry) 0)
        ((and (consp entry) (integerp (car entry)) (<= (logand #xffff (car entry)) 15))
         (logand #xffff (car entry)))
        (t (el-signal "error" (list "Invalid syntax table entry" entry)))))

(el-primitives ("syntax-class-to-char" (syntax) el-syntax-class-to-char))
(def-el "char-syntax" (character)
  (el-syntax-class-to-char (el-syntax-class (el-char-ref (el-syntax-table) character))))
(def-el "matching-paren" (character)
  (let ((entry (el-char-ref (el-syntax-table) character)))
    (when (and (member (el-syntax-class entry) '(4 5)) (cdr entry))
      (el-check-char-code (cdr entry)))))

(defun el-skip-class (name &optional invalid)
  (or (cdr (assoc name
                  '(("ascii" . :ascii) ("nonascii" . :nonascii) ("unibyte" . :unibyte)
                    ("multibyte" . :multibyte) ("alpha" . :alpha) ("alnum" . :alnum)
                    ("digit" . :digit) ("xdigit" . :xdigit) ("cntrl" . :cntrl)
                    ("lower" . :lower) ("upper" . :upper) ("blank" . :blank)
                    ("graph" . :graph) ("print" . :print) ("punct" . :punct)
                    ("space" . :space) ("word" . :word)) :test #'equal))
      (if invalid (funcall invalid "Invalid character class name")
          (el-error "Invalid ISO C character class"))))

(defun el-skip-blank-p (c)
  ;; Tab and Unicode spacing separators (Zs).
  (or (<= #x2000 c #x200a) (member c '(9 32 #xa0 #x1680 #x202f #x205f #x3000))))

(defun el-skip-class-p (class c table)
  ;; Word and space follow the buffer's syntax table. Unicode categories
  ;; and case use miricl's character data. Custom case tables are unsupported.
  (case class
    (:ascii (< c 128)) (:nonascii (>= c 128))
    (:unibyte (< c 256)) (:multibyte (>= c 256))
    (:alpha (alpha-char-p (code-char c))) (:alnum (alphanumericp (code-char c)))
    (:digit (<= 48 c 57)) (:xdigit (and (< c 128) (digit-char-p (code-char c) 16)))
    (:cntrl (< c 32)) (:blank (el-skip-blank-p c))
    ((:lower :upper) (eq class (el-case-class c)))
    (:graph (and (not (el-skip-blank-p c)) (graphic-char-p (code-char c))))
    (:print (graphic-char-p (code-char c)))
    (:punct (if (< c 128) (and (< 32 c 127) (not (alphanumericp (code-char c))))
                (/= 2 (el-syntax-class (el-char-ref table c)))))
    (:space (= 0 (el-syntax-class (el-char-ref table c))))
    (:word (= 2 (el-syntax-class (el-char-ref table c))))))

(defun el-skip-char-set (s i)
  ;; Unlike a regexp bracket expression, ] is literal and \ quotes the
  ;; next character. Keep ASCII membership constant-time even for ranges.
  (let ((ascii (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
        (n (length s)) (check-classes t) ranges classes)
    (flet ((code ()
             (when (and (char= (char s i) #\\) (< (1+ i) n)) (incf i))
             (prog1 (char-code (char s i)) (incf i))))
      (loop while (< i n) for c = (char s i)
            ;; An unmatched [: is literal. No later [: can close either.
            for end = (and check-classes (char= c #\[) (< (1+ i) n)
                           (char= (char s (1+ i)) #\:)
                           (or (search ":]" s :start2 (+ i 2)) (setq check-classes nil)))
            do (cond (end (pushnew (el-skip-class (subseq s (+ i 2) end)) classes)
                          (setq i (+ end 2)))
                     ((and (char= c #\\) (= (1+ i) n)) (return))
                     (t (let* ((lo (code))
                               (hi (if (and (< (1+ i) n) (char= (char s i) #\-))
                                       (progn (incf i) (code)) lo)))
                          (when (<= lo hi)
                            (when (< lo 128) (fill ascii 1 :start lo :end (min 128 (1+ hi))))
                            (when (>= hi 128) (push (cons lo hi) ranges))))))))
    (values ascii ranges classes)))

(defun el-skip (set limit backward syntax)
  (unless (el-string-p set) (el-wrong-type "stringp" set))
  (let* ((s (el-string set)) (negate (and (plusp (length s)) (char= (char s 0) #\^)))
         (offset (if negate 1 0)) (text (el-current-text))
         (start (el-point)) (pos start) (byte (el-byte-offset text (1- start)))
         (bound (cond (limit (el-clip-position (el-position limit)))
                      (backward (el-point-min)) (t (el-point-max))))
         (mask 0) ascii ranges classes table)
    (if syntax
        (loop for i from offset below (length s)
              for class = (el-syntax-class-code (char s i))
              when class do (setq mask (logior mask (ash 1 class))))
        (multiple-value-setq (ascii ranges classes) (el-skip-char-set s offset)))
    (when (or syntax classes) (setq table (el-syntax-table)))
    (loop while (if backward (> pos bound) (< pos bound)) do
      (multiple-value-bind (c next) (el-scan-code text byte backward)
        (let ((match
                (if syntax (logbitp (el-syntax-class (el-char-ref table c)) mask)
                    (or (if (< c 128) (= 1 (aref ascii c))
                            (loop for (lo . hi) in ranges thereis (<= lo c hi)))
                        (loop for class in classes thereis (el-skip-class-p class c table))))))
          (unless (if negate (not match) match) (return)))
        (setq byte next)
        (incf pos (if backward -1 1))))
    (el-goto pos)
    (- pos start)))

(def-el "skip-syntax-forward" (syntax &optional lim) (el-skip syntax lim nil t))
(def-el "skip-syntax-backward" (syntax &optional lim) (el-skip syntax lim t t))
(def-el "skip-chars-forward" (string &optional lim) (el-skip string lim nil nil))
(def-el "skip-chars-backward" (string &optional lim) (el-skip string lim t nil))

(defun el-prefix-quoted-p (text byte table)
  ;; An odd run of escapes or character quotes protects the prefix.
  (let ((limit (el-byte-offset text (1- (el-point-min)))) quoted)
    (loop while (> byte limit) do
      (multiple-value-bind (c next) (el-scan-code text byte t)
        (unless (member (el-syntax-class (el-char-ref table c)) '(9 10)) (return))
        (setq byte next quoted (not quoted))))
    quoted))

(def-el "backward-prefix-chars" ()
  ;; Like skip-syntax, this currently ignores syntax-table text properties.
  (let* ((table (el-syntax-table)) (text (el-current-text))
         (pos (el-point)) (byte (el-byte-offset text (1- pos))))
    (loop while (> pos (el-point-min)) do
      (multiple-value-bind (c next) (el-scan-code text byte t)
        (let ((entry (el-char-ref table c)))
          (unless (and (or (= (el-syntax-class entry) 6)
                           (and entry (logbitp 20 (car entry)))) ; p flag
                       (not (el-prefix-quoted-p text next table)))
            (return)))
        (setq byte next)
        (decf pos)))
    (el-goto pos)
    nil))
