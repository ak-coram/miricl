;;;; Emacs regexp syntax, search and match registers.
(in-package #:miriel)

(el-make-variable-buffer-local (el-intern "case-fold-search"))
(el-defvar (el-intern "inhibit-changing-match-data") nil)
(el-defvar (el-intern "search-spaces-regexp") nil)
(let ((symbol (el-intern "invalid-regexp")))
  (el-put symbol (el-intern "error-conditions") (list symbol (el-intern "error"))))

(defun el-invalid-regexp (reason)
  (el-signal "invalid-regexp" (list reason)))

(def-el "regexp-quote" (string)
  (flet ((special (code)
           (and (< code 128) (find (code-char code) "\\[+*?.^$"))))
    (let* ((original string) (string (el-check-string string)) (n (length string)) (extra 0))
      (dotimes (i n) (when (special (el-string-code string i)) (incf extra)))
      (if (zerop extra) original
          (let ((out (make-array (+ n extra) :element-type (array-element-type string))) (j 0))
            (dotimes (i n out)
              (when (special (el-string-code string i))
                (setf (aref out j) (if (stringp string) #\\ 92))
                (incf j))
              (setf (aref out j) (aref string i))
              (incf j)))))))

(defun el-regexp-ranges (ranges)
  ;; Keep the first test separate for case table validation. Only the
  ;; remaining intervals can be reordered and merged for binary search.
  (when (cdr ranges)
    (let (merged)
      (dolist (span (sort (cdr ranges) #'< :key #'car))
        (if (and merged (<= (car span) (1+ (cdar merged))))
            (setf (cdar merged) (max (cdr span) (cdar merged)))
            (push span merged)))
      (setf (cdr ranges) (coerce (nreverse merged) 'vector))))
  ranges)

(defun el-regexp-bracket (source s i)
  ;; Inside an Emacs set, backslash is literal and a leading ] (also
  ;; after negation) is part of the set. Reversed ranges contribute nothing.
  (let* ((n (length s)) (negate (and (< i n) (char= (char s i) #\^)))
         (check-classes t) ranges classes)
    (when negate (incf i))
    (loop with first = i while (< i n) for ch = (char s i)
          for end = (and check-classes (char= ch #\[) (< (1+ i) n)
                         (char= (char s (1+ i)) #\:)
                         (or (search ":]" s :start2 (+ i 2)) (setq check-classes nil)))
          do (cond ((and (> i first) (char= ch #\]))
                    (return-from el-regexp-bracket
                      (values (list :set negate (el-regexp-ranges ranges) classes) (1+ i))))
                   (end (pushnew (el-skip-class (subseq s (+ i 2) end) #'el-invalid-regexp) classes)
                        (setq i (+ end 2)))
                   (t
                    (let* ((lo (el-multibyte-code source i))
                           (hi (if (and (< (+ i 2) n) (char= (char s (1+ i)) #\-)
                                        (char/= (char s (+ i 2)) #\]))
                                   (el-multibyte-code source (incf i 2)) lo)))
                      (cond ((and (< lo 128) (>= hi #x3fff80))
                             (push (cons lo 127) ranges)
                             (push (cons #x3fff80 hi) ranges))
                            ((and (<= lo hi) (or (< hi #x3fff80) (>= lo #x3fff80)))
                             (push (cons lo hi) ranges)))
                      (incf i)))))
    (el-invalid-regexp "Unmatched [ or [^")))

(defun el-regexp-bound (s i)
  (let ((n (length s)))
    (flet ((bad () (el-invalid-regexp "Invalid content of \\{\\}"))
           (count-value ()
             (let ((value nil))
               (loop while (< i n) for c = (char s i) while (char<= #\0 c #\9) do
                 (setq value (+ (* (or value 0) 10) (digit-char-p c)))
                 ;; The Emacs grammar uses unsigned 16-bit counts.
                 (unless (< value #x10000) (el-invalid-regexp "Invalid content of \\{\\}"))
                 (incf i))
               (when (= i n) (el-invalid-regexp "Unmatched \\{"))
               value)))
      (let* ((min (or (count-value) 0))
             (max (if (char= (char s i) #\,) (progn (incf i) (count-value)) min)))
        (when (or (and max (< max min)) (char/= (char s i) #\\)) (bad))
        (when (= (incf i) n) (el-invalid-regexp "Trailing backslash"))
        (unless (char= (char s i) #\}) (bad))
        (values min max (1+ i))))))

(defun el-regexp-group-number (s i highest)
  (let ((n (length s)) (number 0))
    (unless (and (< (1+ i) n) (char= (char s i) #\?))
      (return-from el-regexp-group-number (values (1+ highest) i)))
    (incf i)
    (when (char= (char s i) #\0) (el-invalid-regexp "Invalid regular expression"))
    (loop while (< i n) for c = (char s i) while (char<= #\0 c #\9) do
      (setq number (+ (* 10 number) (digit-char-p c)))
      (unless (typep number '(signed-byte 32)) (el-invalid-regexp "Regular expression too big"))
      (incf i))
    (when (= i n) (el-invalid-regexp "Premature end of regular expression"))
    (unless (char= (char s i) #\:) (el-invalid-regexp "Invalid regular expression"))
    (values number (1+ i))))

(defun el-regexp-repeat (s i item)
  ;; GNU collapses adjacent operators, including combinations such as
  ;; ++ and ?+. Counted repetitions can in turn be repeated as a unit.
  (let (zero many lazy)
    (loop while (< i (length s)) for c = (char s i) while (find c "*+?") do
      (if (and (char= c #\?) (or zero many)) (setq lazy t)
          (progn (unless (char= c #\+) (setq zero t))
                 (unless (char= c #\?) (setq many t))))
      (incf i))
    (values (list :repeat item (if zero 0 1) (unless many 1) lazy) i)))

;; A native load shares the parser's five results by EQUAL on a private
;; pattern copy. The editor also keeps (copy . results) under a weak EQ
;; key, so a pattern can outlive a load without retaining discarded keys.
(defvar *el-regexp-programs* nil)

(defun el-regexp-parse (regexp)
  (setq regexp (el-string-data regexp))
  (let* ((spaces (el-string-data (el-value (el-intern-literal "search-spaces-regexp"))))
         (cache *el-load-regexp-programs*) (weak *el-regexp-programs*))
    (when (or spaces (not (stringp regexp)) (not (or cache weak)))
      (return-from el-regexp-parse (el-regexp-parse-uncached regexp spaces)))
    (let ((entry (and cache (gethash regexp cache))))
      (unless entry
        ;; ASET can change the pattern between searches. Parse the exact
        ;; spelling we save and publish it only after successful validation.
        (let ((saved (and weak (gethash regexp weak))))
          (unless (and saved (equal regexp (car saved)))
            (let ((key (copy-seq regexp)))
              (setq saved (cons key (multiple-value-list (el-regexp-parse-uncached key nil))))
              (when weak (setf (gethash regexp weak) saved))))
          (setq entry (cdr saved))
          (when cache (setf (gethash (car saved) cache) entry))))
      (values (first entry) (second entry) (third entry) (fourth entry) (fifth entry)))))

(defun el-regexp-minimum (sequence)
  ;; Count mandatory characters only. Groups already carry the minimum
  ;; of their branches. Assertions and backreferences may consume nothing.
  ;; Saturate nested products once no string can be that long.
  (let ((size 0))
    (dolist (item sequence size)
      (let ((count 1))
        (loop while (and (consp item) (eq (car item) :repeat))
              do (setq count (min array-dimension-limit (* count (third item)))
                       item (second item)))
        (cond ((el-regexp-single-p item) (incf size count))
              ((and (consp item) (eq (car item) :group))
               (incf size (* count (fourth item)))))
        (when (>= size array-dimension-limit) (return array-dimension-limit))))))

(defun el-regexp-group (id branches)
  (list :group id branches (loop for branch in branches minimize (el-regexp-minimum branch))))

(defun el-regexp-parse-uncached (regexp spaces)
  ;; OPEN holds the enclosing alternatives, so the parser's call depth
  ;; is independent of group nesting. Alternatives stay in reverse order
  ;; ready to push onto the backtracking stack.
  (let* ((source regexp) (s (el-string-punctuation source)) (i 0) (n (length s))
         (highest 0) open seq branches resume syntax context backref)
    (flet ((next ()
             (when (= i n) (el-invalid-regexp "Premature end of regular expression"))
             (prog1 (char s i) (incf i)))
           (peek (c) (and (< i n) (char= (char s i) c)))
           (repeatable () (and seq (not (member (car seq) '(:bol :start))))))
      (loop
        ;; A substituted run of spaces can be the end of the pattern.
        (when (and resume (= i n))
          (setq i resume resume nil source regexp s (el-string-punctuation regexp) n (length s)))
        (when (= i n) (return))
        (let ((c (next)))
          (cond
            ((char= c #\[)
             (multiple-value-bind (set after) (el-regexp-bracket source s i)
               (when (fourth set)
                 ;; Without folding these classes depend only on the
                 ;; character code. In particular, :blank is fixed
                 ;; while :space follows the buffer's syntax table.
                 (unless (subsetp (fourth set)
                                  '(:ascii :nonascii :unibyte :multibyte :alpha :alnum
                                    :digit :xdigit :cntrl :blank :graph :print))
                   (setq context t))
                 (when (and (not syntax) (intersection (fourth set) '(:word :space :punct)))
                   (setq syntax :table)))
               (push set seq) (setq i after)))
            ((char= c #\.) (push :any seq))
            ((and (char= c #\^) (or (= i 1) (null seq))) (push :bol seq))
            ((and (char= c #\$) (or (= i n) (and (peek #\\) (< (1+ i) n)
                                                  (find (char s (1+ i)) ")|"))))
             (push :eol seq))
            ((and (find c "*+?") (repeatable))
             (multiple-value-bind (item after) (el-regexp-repeat s (1- i) (pop seq))
               (push item seq) (setq i after)))
            ((and (char= c #\Space) (not resume) (el-string-p spaces))
             (let ((from (1- i)))
               (loop while (peek #\Space) do (incf i))
               ;; A run before a repetition operator remains literal.
               (if (and (< i n) (or (find (char s i) "+*?")
                                    (and (peek #\\) (< (1+ i) n) (char= (char s (1+ i)) #\{))))
                   (loop repeat (- i from) do (push 32 seq))
                   (setq resume i source spaces s (el-string-punctuation source) i 0 n (length s)))))
            ((char= c #\\)
             (when (= i n) (el-invalid-regexp "Trailing backslash"))
             (let ((op (next)))
               (case op
                 ((#\w #\W #\s #\S #\b #\B #\< #\> #\_) (setq syntax :properties))
                 ((#\c #\C) (setq context t)))
               (case op
                 (#\` (push :start seq))
                 (#\' (push :end seq))
                 (#\= (push :point seq))
                 (#\| (push (nreverse seq) branches) (setq seq nil))
                 (#\(
                  (multiple-value-bind (number after) (el-regexp-group-number s i highest)
                    (when (and (plusp number) (<= number highest)
                               (assoc number open))
                      (el-invalid-regexp "Invalid regular expression"))
                    (push (list number seq branches) open)
                    (setq highest (max highest number) i after seq nil branches nil)))
                 (#\)
                  (unless open (el-invalid-regexp "Unmatched ) or \\)"))
                  (let* ((outer (pop open)) (number (car outer))
                         ;; GNU accepts larger group numbers, but only
                         ;; one-byte register numbers get recorded.
                         (id (when (<= 1 number 255) number)))
                    (push (nreverse seq) branches)
                    (setq seq (cons (el-regexp-group id branches) (second outer))
                          branches (third outer))))
                 (#\{
                  (multiple-value-bind (min max after) (el-regexp-bound s i)
                    (if (repeatable)
                        (progn (setf (car seq) (list :repeat (car seq) min max nil))
                               (setq i after))
                        (push 123 seq))))
                 ((#\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
                  (let ((number (digit-char-p op)))
                    (when (or (> number highest) (assoc number open))
                      (el-invalid-regexp "Invalid back reference"))
                    (setq backref t)
                    (push (list :ref number) seq)))
                 ((#\w #\W) (push (list :syntax (char= op #\W) 2) seq))
                 ((#\s #\S) (push (list :syntax (char= op #\S) (el-syntax-class-code (next))) seq))
                 ((#\c #\C) (push (list :category (char= op #\C) (char-code (next))) seq))
                 (#\b (push :boundary seq)) (#\B (push :inside seq))
                 (#\< (push :word-start seq)) (#\> (push :word-end seq))
                 (#\_ (push (case (next)
                              (#\< :symbol-start) (#\> :symbol-end)
                              (otherwise (el-invalid-regexp "Invalid regular expression"))) seq))
                 (otherwise (push (el-multibyte-code source (1- i)) seq)))))
            (t (push (el-multibyte-code source (1- i)) seq))))))
    (when open (el-invalid-regexp "Unmatched ( or \\("))
    (let ((program (if branches (list (el-regexp-group nil (cons (nreverse seq) branches)))
                       (nreverse seq))))
      (values program (min highest 255) syntax
              (if (or syntax context) 0 (el-regexp-minimum program))
              (or (el-regexp-leading-test program)
                  (el-regexp-required-literal (car program))
                  (unless (or syntax context backref)
                    (el-regexp-line-start (car program))))))))

(defun el-regexp-syntax (i code table properties)
  (let ((entry (and properties (funcall properties i))))
    (el-syntax-class
     (if (consp entry) entry
         (el-char-ref (if (and entry (el-syntax-table-p entry)) entry table) code)))))

(defun el-regexp-category-p (set category)
  (and (typep category '(integer 32 126)) set
       (= 1 (aref (el-check-category-set set) category))))

(defun el-regexp-word-break (a b table)
  ;; category.c tests script changes between word constituents and
  ;; consults the buffer's combining/separating category pairs.
  (unless (and (< a 256) (< b 256))
    (let* ((scripts (el-value (el-intern "char-script-table")))
           (first (el-char-ref scripts a)) (second (el-char-ref scripts b))
           ;; Until charscript.el has populated the table, use the same
           ;; fallback as word motion for common script changes.
           (different (if (or first second) (not (eq first second))
                          (let ((x (el-word-class a table)) (y (el-word-class b table)))
                            (not (or (eq x y) (eq x :mark) (eq y :mark))))))
           (pairs (el-value (el-intern (if different "word-combining-categories"
                                           "word-separating-categories")))))
      (when pairs
        (el-list-length pairs)
        (let* ((categories (el-check-category-table nil))
               (left (el-char-ref categories a)) (right (el-char-ref categories b)))
          (when (and left right)
            (dolist (pair pairs)
              (when (and (consp pair)
                         (or (null (car pair))
                             (and (el-regexp-category-p left (car pair))
                                  (not (el-regexp-category-p right (car pair)))))
                         (or (null (cdr pair))
                             (and (el-regexp-category-p right (cdr pair))
                                  (not (el-regexp-category-p left (cdr pair))))))
                (return-from el-regexp-word-break (not different)))))))
      different)))

(defun el-regexp-assert (op s i table properties point)
  (declare (inline el-multibyte-code) (type vector s) (type (integer 0 *) i))
  (case op
    (:start (zerop i)) (:end (= i (length s))) (:point (eql i point))
    (:bol (or (zerop i) (= 10 (el-string-code s (1- i)))))
    (:eol (or (= i (length s)) (= 10 (el-string-code s i))))
    (otherwise
     (let* ((a (and (plusp i) (el-multibyte-code s (1- i))))
            (b (and (< i (length s)) (el-multibyte-code s i)))
            (l (and a (el-regexp-syntax (1- i) a table properties)))
            (r (and b (el-regexp-syntax i b table properties))))
       (case op
         (:symbol-start (and (member r '(2 3)) (not (member l '(2 3)))))
         (:symbol-end (and (member l '(2 3)) (not (member r '(2 3)))))
         (otherwise
          (let ((boundary (or (not a) (not b)
                              (if (eql l 2)
                                  (or (not (eql r 2)) (el-regexp-word-break a b table))
                                  (eql r 2)))))
            (case op
              (:boundary boundary) (:inside (not boundary))
              (:word-start (and boundary (eql r 2)))
              (:word-end (and boundary (eql l 2)))))))))))

(defun el-regexp-in-set (code ranges classes fold table)
  (or (and ranges (el-case-in-range code ranges fold))
      ;; Named classes use the syntax table without overriding text
      ;; properties. Raw bytes don't participate in any named class.
      (and (< code #x3fff80)
           (loop for class in classes thereis
             (case class
               (:unibyte (< code 128)) (:multibyte (>= code 128))
               ((:upper :lower) (let ((kind (el-case-class code)))
                                  (if fold kind (eq kind class))))
               ((:word :space :punct :nonascii :ascii) (el-skip-class-p class code table))
               (otherwise (and (< code #x110000) (el-skip-class-p class code table))))))))

(defun el-regexp-literal-p (item s i fold)
  (declare (inline el-multibyte-code) (type vector s) (type (integer 0 *) i)
           (type (unsigned-byte 32) item))
  ;; A malformed mapping can signal. Only a mismatch consults the live
  ;; table, first for the input character and then for the pattern.
  (let ((code (el-multibyte-code s i)))
    (or (= code item)
        (and fold (= (el-case-fold-code code fold) (el-case-fold-code item fold))))))

(defun el-regexp-class-p (item s i fold table properties)
  (let ((c (el-multibyte-code s i)))
    (cond ((eq item :any) (/= c 10))
          (t
           (let ((match
                   (case (car item)
                     (:set (el-regexp-in-set c (third item) (fourth item) fold table))
                     (:syntax (eql (el-regexp-syntax i c table properties) (third item)))
                     (:category (el-regexp-category-p
                                 (el-char-ref (el-check-category-table nil) c) (third item))))))
             (if (second item) (not match) match))))))

(defun el-regexp-single-p (item)
  (or (integerp item) (eq item :any)
      (and (consp item) (member (car item) '(:set :syntax :category)))))

(defun el-regexp-registers (start end captures)
  (let (data)
    (loop for i downfrom (1- (length captures)) above 0 for pair = (aref captures i)
          when (or pair data) do (push (cdr pair) data) (push (car pair) data))
    (list* start end data)))

(defun el-regexp-retry-position (pc cont s i low fold)
  (declare (type vector s) (type (integer 0 *) i low))
  ;; Only a greedy single-character repeat saves a range of positions.
  ;; Closing captures cannot affect a following literal. Skip mismatches
  ;; in retry order and let the matcher close the groups at the chosen
  ;; position, including LOW when the range is exhausted.
  (let ((literal (loop for item = (car pc)
                       do (cond ((and (null pc) cont) (setq pc (pop cont)))
                                ((and (consp item) (eq (car item) :capture)) (pop pc))
                                (t (return item))))))
    (when (integerp literal)
      (loop while (and (> i low) (not (el-regexp-literal-p literal s i fold)))
            do (decf i)))
    i))

(defun el-regexp-at (pc captures s start i high point fold table properties longest)
  ;; PC is the current sequence. CONT holds the tails to resume after
  ;; nested groups. Each choice saves a cursor into the register undo log,
  ;; so a successful repetition retains earlier captures that it skipped.
  (let (cont choices log best)
    (flet ((save (rest pos &optional (minimum pos))
             (push (list rest cont log pos minimum) choices)))
      (loop
        (let* ((item (pop pc)) (op (if (consp item) (car item) item)) failed)
          (cond
            ((integerp item)
             (if (and (< i high) (el-regexp-literal-p item s i fold))
                 (incf i) (setq failed t)))
            ((null item)
             (cond (cont (setq pc (pop cont)))
                   (t
                    (when (or (null best) (> i (second best)))
                      (setq best (if captures (el-regexp-registers start i captures) (list start i))))
                    (when (or (not longest) (= i high)) (return best))
                    (setq failed t))))
            ((eq op :group)
             (let ((id (second item)) (branches (third item)))
               (push (if id (cons (list :capture id i) pc) pc) cont)
               (loop while (cdr branches) do (save (pop branches) i))
               (setq pc (car branches))))
            ((eq op :capture)
             ;; With no choice left, only the first write to each slot
             ;; needs undoing before the next candidate start.
             (let* ((id (second item)) (old (aref captures id)))
               (when (or choices (null old)) (push (cons id old) log))
               (setf (aref captures id) (cons (third item) i))))
            ((eq op :ref)
             (let* ((pair (aref captures (second item))) (size (and pair (- (cdr pair) (car pair)))))
               (if (and size (<= (+ i size) high)
                        (loop for x from (car pair) below (cdr pair) for y from i
                              always (= (el-case-fold-code (el-multibyte-code s x) fold)
                                        (el-case-fold-code (el-multibyte-code s y) fold))))
                   (incf i size) (setq failed t))))
            ((or (eq op :repeat) (eq op :again))
             (let* ((initial (eq op :repeat)) (rep (if initial item (second item)))
                    (count (if initial 0 (third item)))
                    (body (second rep)) (min (third rep)) (max (fourth rep)) (lazy (fifth rep)))
               (cond
                 ;; One saved interval suffices for an entire greedy
                 ;; single-character run, even across a large buffer.
                 ((and initial (not lazy) (el-regexp-single-p body))
                  (let ((minimum (+ i min)) (limit (if max (min high (+ i max)) high)))
                    (cond ((integerp body)
                           (loop while (and (< i limit) (el-regexp-literal-p body s i fold)) do (incf i)))
                          ((eq body :any)
                           ;; An optional dot often has no tail to scan.
                           (let ((newline (if (stringp s) #\Newline 10)))
                             (when (and (< i limit) (not (eql (aref s i) newline)))
                               (incf i)
                               (when (< i limit)
                                 (setq i (or (position newline s :start i :end limit) limit))))))
                          (t
                           (loop while (and (< i limit) (el-regexp-class-p body s i fold table properties))
                                 do (incf i))))
                    (cond ((< i minimum) (setq failed t))
                          ((> i minimum) (save pc (1- i) minimum)))))
                 ;; A successful empty iteration may set captures. Stop
                 ;; at the first empty *optional* iteration. A mandatory
                 ;; empty match can still be followed by a nonempty one.
                 ((or (and max (>= count max))
                      (and (not initial) (> count min) (= (fourth item) i))))
                 (t
                  (let ((more (list* body (list :again rep (1+ count) i) pc)))
                    (cond ((< count min) (setq pc more))
                          (lazy (save more i))
                          (t (save pc i) (setq pc more))))))))
            ((el-regexp-single-p item)
             (if (and (< i high) (el-regexp-class-p item s i fold table properties))
                 (incf i) (setq failed t)))
            (t (setq failed (not (el-regexp-assert item s i table properties point)))))
          (when failed
            (let ((choice (car choices)))
              ;; Exhausting the choices restores the original empty log.
              (loop until (eq log (third choice)) for entry = (pop log)
                    do (setf (aref captures (car entry)) (cdr entry)))
              (unless choice (return best))
              ;; Scan only after a literal failed at the end of the run.
              ;; If it matched and the suffix failed, looking ahead on
              ;; every retry could double the work of case folding.
              (let ((next (fourth choice)) (low (fifth choice)))
                (setq pc (first choice) cont (second choice)
                      i (if (and (> next low) (integerp item) (= i (1+ next)))
                            (el-regexp-retry-position pc cont s next low fold)
                            next))
                (if (> i low) (setf (fourth choice) (1- i)) (pop choices))))))))))

(defun el-regexp-branch-literal (branch)
  ;; Only direct literals are mandatory. Walk nested groups and repeats
  ;; to stop before any access to a live table or text property, even
  ;; on an optional path. Missing text must never hide an error there.
  (let (pending best run (width 0) (size 0))
    (loop while (or branch pending)
          for nested = pending
          for item = (if nested (pop pending) (pop branch))
          do (cond ((integerp item)
                    (unless nested
                      (push item run)
                      (when (> (incf width) size)
                        (setq best run size width))))
                   (t
                    (setq run nil width 0)
                    (cond ((member item '(:any :bol :eol :start :end :point)))
                          ((not (consp item)) (return))
                          ((and (eq (car item) :set) (null (fourth item))))
                          ((eq (car item) :repeat) (push (second item) pending))
                          ((eq (car item) :group)
                           (dolist (part (third item))
                             (dolist (op part) (push op pending))))
                          (t (return))))))
    (and best (coerce (nreverse best) 'vector))))

(defun el-regexp-required-literal (item)
  ;; Alternatives with different starts may still require the same
  ;; substring. Look for a common part of their longest literal runs.
  ;; Do not expand groups or counted repetitions.
  (when (and (consp item) (eq (car item) :group))
    (let (shortest runs)
      (dolist (branch (third item))
        (let ((run (el-regexp-branch-literal branch)))
          (unless run (return-from el-regexp-required-literal nil))
          (when (or (not shortest) (< (length run) (length shortest)))
            (setq shortest run))
          (push run runs)))
      ;; SEARCH on vectors compares one candidate at a time. A prefix
      ;; whose first character never recurs cannot have overlapping
      ;; partial matches, even on highly repetitive text.
      (let ((repeat (and shortest (position (aref shortest 0) shortest :start 1))))
        (when repeat (setq shortest (subseq shortest 0 repeat))))
      (when (every (lambda (run) (or (eq run shortest) (search shortest run))) runs)
        shortest))))

(defun el-regexp-leading-test (program)
  ;; Visit mandatory prefixes in match order. A boundary and its next
  ;; literal form one test. Keep it after any plain literal, since
  ;; syntax and folded comparisons can both signal.
  (let (literal anchor pending boundary guarded)
    (loop for branch = program then (pop pending)
          for item = (first branch)
          do (cond ((integerp item)
                    (when (or boundary (and literal (/= item literal))) (return nil))
                    (setq literal item))
                   ((eq item :bol) (setq anchor :bol))
                   ((eq item :start) (unless anchor (setq anchor :start)))
                   ((member item '(:word-start :word-end :symbol-start :symbol-end :boundary :inside))
                    (let ((next (second branch)))
                      (unless (and (integerp next)
                                   (or (not boundary) (and (eq item boundary) (= next guarded))))
                        (return nil))
                      (setq boundary item guarded next)))
                   ((and (consp item) (eq (car item) :group))
                    (dolist (part (third item)) (push part pending)))
                   ((and (consp item) (eq (car item) :repeat) (plusp (third item)))
                    (push (list (second item)) pending))
                   (t (return nil)))
             (unless pending
               (return (cond (boundary (and (not anchor) (list boundary literal guarded)))
                             ((and literal anchor) (cons literal anchor))
                             (t (or literal anchor))))))))

(defun el-regexp-line-start (item)
  ;; A leading unbounded dot can absorb any extra prefix on its line.
  ;; Failure already tried every possible end of the run, including
  ;; every folded comparison. A backreference could observe the start.
  (loop while (and (consp item) (eq (car item) :group) (null (cdr (third item))))
        do (setq item (caar (third item))))
  (and (consp item) (eq (car item) :repeat) (eq (second item) :any)
       (null (fourth item)) :line))

(defun el-match-string-indices (regexp string start backward low high point longest properties)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (multiple-value-bind (program groups syntax minimum leading) (el-regexp-parse regexp)
    (el-match-regexp-program program groups syntax minimum leading
                             (and (el-value (el-intern-literal "case-fold-search")) (el-current-cases))
                             string start backward low high point longest properties)))

(defun el-regexp-hit-end (required string start high)
  ;; Try starts through the last character of this occurrence. This
  ;; includes overlapping hits without searching the same text again.
  (let ((at (search required string :start2 start :end2 high)))
    (and at (+ at (length required) -1))))

(defun el-regexp-start-cursors (group string)
  ;; A cursor records the next possible start for one literal or ^.
  ;; Keep it local to this search, never in the cached regexp.
  (let (cursors)
    (dolist (branch (third group) cursors)
      (let ((head (car branch)))
        (cond ((eq head :bol) (push (cons nil -1) cursors))
              ((integerp head)
               (unless (and (stringp string) (el-nonscalar-p head))
                 (push (cons (if (stringp string) (code-char head) head) -1) cursors)))
              (t (return nil)))))))

(defun el-regexp-next-start (cursors string pos end)
  ;; Scan only up to the earliest candidate seen so far. The matcher
  ;; tries every branch there, even those whose cursors stopped short.
  (let ((best end))
    (dolist (cursor cursors best)
      (when (= best pos) (return pos))
      (when (< (cdr cursor) pos)
        (setf (cdr cursor)
              (cond ((car cursor) (or (position (car cursor) string :start pos :end best) best))
                    ((zerop pos) 0)
                    (t (1+ (or (position (if (stringp string) #\Newline 10) string
                                         :start (1- pos) :end (1- best))
                                (1- best)))))))
      (setq best (min best (cdr cursor))))))

(defun el-match-regexp-program (program groups syntax minimum leading fold
                                string start backward low high point longest properties)
  (declare (type vector string) (type list program) (type (integer 0 255) groups)
           (type (integer 0 *) start low high))
  ;; Limit candidate starts only. HIGH still bounds consumption.
  ;; Folded and context-dependent matches may inspect live tables,
  ;; signal or call a property accessor even on a short tail.
  (let* ((last (if fold high (- high minimum)))
         (start (if backward (min start last) start))
         (limit (if backward low last)) (step (if backward -1 1))
         (in-bounds (if backward (<= limit start) (<= start limit)))
         (table (and syntax (el-syntax-table)))
         (properties (and (eq syntax :properties)
                          (el-value (el-intern-literal "parse-sexp-lookup-properties"))
                          (if point properties
                              (when (el-string-runs string)
                                (lambda (i)
                                  (el-lookup-char-property (el-string-properties-at i string)
                                                           (el-intern-literal "syntax-table")))))))
         (captures (and in-bounds (plusp groups) (make-array (1+ groups) :initial-element nil)))
         (code (and (/= start limit) leading))
         (literal (and (not fold) (integerp code) (stringp string)
                       (< code char-code-limit) (not (<= #xd800 code #xdfff))
                       (code-char code)))
         (boundary (and (not properties) (consp code) (symbolp (car code)) (car code)))
         (anchor (and (consp code) (integerp (car code)) (cdr code)))
         (check (if anchor (car code) (and (not literal) (integerp code) code)))
         ;; A direct literal can be consumed here. Groups and repetitions
         ;; still need to record captures and alternatives at the start.
         (advance (and code (integerp (car program))))
         (program (if advance (cdr program) program))
         (line (and (not backward) (eq code :line)))
         (newline (and (or line (eq code :bol)) (if (stringp string) #\Newline 10)))
         required hit cursors)
    (unless in-bounds (return-from el-match-regexp-program nil))
    ;; Never scan from LOW for a reverse search. Repeated matches
    ;; near point would keep revisiting the entire prefix.
    ;; Folded and unibyte comparisons need the matcher's conversion.
    (when (and (not backward) (not fold) (vectorp code) (not (el-byte-string-p string)))
      (setq required (if (stringp string)
                         (and (notany #'el-nonscalar-p code) (map 'string #'code-char code))
                         code)
            hit (and required (el-regexp-hit-end required string low high)))
      (unless hit (return-from el-match-regexp-program nil))
      (setq cursors (el-regexp-start-cursors (car program) string)))
    (when (eq code :start)
      (return-from el-match-regexp-program
        (and (zerop (if backward low start))
             (el-regexp-at program captures string 0 0 high point fold table properties longest))))
    ;; A reverse search tries the rightmost possible *start* first.
    ;; HIGH limits consumption, but assertions can inspect either side.
    (loop for pos = start then (+ pos step)
          do (cond
               (cursors
                ;; Search only as far as the next required substring.
                ;; A match may span several hits. Leave HIGH and
                ;; alternative selection to the normal matcher.
                (when (> pos hit)
                  (setq hit (el-regexp-hit-end required string pos high))
                  (unless hit (return nil)))
                (when (< pos hit)
                  (setq pos (el-regexp-next-start cursors string pos (min hit last)))))
               (literal
                (setq pos (if backward
                              (position literal string :start low :end (min high (1+ pos)) :from-end t)
                              (position literal string :start pos :end (min high (1+ last)))))
                (unless pos (return nil)))
               ((and newline (plusp pos) (or (not line) (> pos start)))
                ;; A leading dot run first tries START itself, even mid-line.
                ;; The newline immediately before LOW can start a match
                ;; at LOW, and a zero-width match can start at HIGH.
                (let ((at (if backward
                              (position newline string :start (max 0 (1- low)) :end pos :from-end t)
                              (position newline string :start (1- pos) :end last))))
                  (cond (at (setq pos (1+ at)))
                        ((and backward (zerop low)) (setq pos 0))
                        (t (return nil))))))
             ;; Check a boundary even at HIGH, but never speculate past
             ;; a possible match or replay a property accessor.
             (let ((data (when (if boundary
                                   (or (and (second code) (< pos high)
                                            (el-regexp-literal-p (second code) string pos fold))
                                       (and (el-regexp-assert boundary string pos table nil point)
                                            (< pos high)
                                            (el-regexp-literal-p (third code) string pos fold)))
                                   (or (not check)
                                       (and anchor (el-regexp-assert anchor string pos table properties point))
                                       (and (< pos high) (el-regexp-literal-p check string pos fold))))
                           (el-regexp-at program captures string pos (if advance (1+ pos) pos)
                                         high point fold table properties longest))))
               (when (or data (= pos limit)) (return data))))))

(defvar *el-match-data* nil)
(defvar *el-match-buffer* nil)

(defun el-string-match (regexp string start inhibit-modify longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (setq string (el-check-string string))
  (when (and start (not (integerp start))) (el-wrong-type "fixnump" start))
  (let ((pos (cond ((null start) 0) ((minusp start) (+ (length string) start)) (t start))))
    (unless (<= 0 pos (length string)) (el-signal "args-out-of-range" (list string start)))
    (let ((data (el-match-string-indices regexp string pos nil pos (length string) nil longest nil)))
      (when (and data (not inhibit-modify)
                 (not (el-value (el-intern-literal "inhibit-changing-match-data"))))
        (setq *el-match-data* data *el-match-buffer* nil))
      (car data))))

(def-el "string-match" (regexp string &optional start inhibit-modify)
  (el-string-match regexp string start inhibit-modify nil))
(def-el "posix-string-match" (regexp string &optional start inhibit-modify)
  (el-string-match regexp string start inhibit-modify t))

(defun el-match-position (index end)
  (unless (integerp index) (el-wrong-type "fixnump" index))
  (when (minusp index) (el-signal "args-out-of-range" (list index 0)))
  (nth (+ (* 2 index) end) *el-match-data*))

(def-el "match-beginning" (subexp) (el-match-position subexp 0))
(def-el "match-end" (subexp) (el-match-position subexp 1))

(defun el-return-match-data (data reuse)
   (if reuse
       (progn
         (loop for cell on reuse do (setf (car cell) (pop data)))
         (nconc reuse data))
       data))

(def-el "match-data" (&optional integers reuse reseat)
  (declare (ignore integers reseat))
  (el-list-length reuse)
  (el-return-match-data (copy-list *el-match-data*) reuse))

(defun el-store-match-data (list &optional bufferp marker-position)
  (el-list-length list)
  (let ((data nil) (buffer nil))
    (flet ((position-of (item)
             (cond ((integerp item) item)
                   (marker-position
                    (multiple-value-bind (pos owner) (funcall marker-position item)
                      (when owner (setq buffer owner))
                      pos))
                   (t (el-wrong-type "integer-or-marker-p" item)))))
      (loop for (from . rest) on list by #'cddr do
        (cond ((and bufferp from (not (integerp from)) (funcall bufferp from))
               (setq buffer from) (return))
              ((not rest) (return))
              ((not from) (push nil data) (push nil data))
              (t (let ((start (position-of from)) (end (position-of (car rest))))
                   (push (and (not (minusp start)) start) data)
                   (push (and (not (minusp start)) end) data))))))
    (loop while (and data (not (car data))) do (setq data (cddr data)))
    (setq *el-match-data* (nreverse data) *el-match-buffer* buffer))
  nil)

(def-el "set-match-data" (list &optional reseat)
  (declare (ignore reseat))
  (el-store-match-data list))

(def-el "match-data--translate" (delta)
  (unless (integerp delta) (el-wrong-type "fixnump" delta))
  (loop for cell on *el-match-data* when (car cell) do
    (setf (car cell) (max 0 (+ (car cell) delta))))
  nil)
