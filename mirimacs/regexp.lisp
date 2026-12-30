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
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (flet ((special (code)
           (and (< code 128) (find (code-char code) "\\[+*?.^$"))))
    (let ((n (length string)) (extra 0))
      (dotimes (i n) (when (special (el-string-code string i)) (incf extra)))
      (if (zerop extra) string
          (let ((out (make-array (+ n extra) :element-type (array-element-type string))) (j 0))
            (dotimes (i n out)
              (when (special (el-string-code string i))
                (setf (aref out j) (if (stringp string) #\\ 92))
                (incf j))
              (setf (aref out j) (aref string i))
              (incf j)))))))

;; Operate in character offsets, including Emacs codes outside Unicode.
;; The punctuation scanner needs ASCII only. Never confuse raw bytes
;; in a unibyte pattern or subject with Latin-1 in a multibyte string.
(defun el-regexp-code (s i)
  (let ((c (el-string-code s i)))
    (if (and (>= c 128) (el-byte-string-p s)) (+ c #x3fff00) c)))

(defun el-regexp-punctuation (s)
  (if (stringp s) s
      (map 'string (lambda (x) (code-char (if (< x 128) x 0))) s)))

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
                      (values (list :set negate ranges classes) (1+ i))))
                   (end (pushnew (el-skip-class (subseq s (+ i 2) end) #'el-invalid-regexp) classes)
                        (setq i (+ end 2)))
                   (t
                    (let* ((lo (el-regexp-code source i))
                           (hi (if (and (< (+ i 2) n) (char= (char s (1+ i)) #\-)
                                        (char/= (char s (+ i 2)) #\]))
                                   (el-regexp-code source (incf i 2)) lo)))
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

(defvar *editor-regexp-programs* nil)

(defun el-regexp-parse (regexp)
  ;; OPEN holds the enclosing alternatives, so the parser's call depth
  ;; is independent of group nesting. Alternatives stay in reverse order
  ;; ready to push onto the backtracking stack.
  (let* ((source regexp) (s (el-regexp-punctuation source)) (i 0) (n (length s))
         (spaces (el-value (el-intern "search-spaces-regexp")))
         (highest 0) open seq branches resume)
    ;; Only syntax is precomputed. Syntax tables, case and captures still
    ;; come from the current search. Guest strings can be mutated in place.
    (when (and *editor-regexp-programs* (null spaces) (stringp regexp))
      (let ((entry (gethash regexp *editor-regexp-programs*)))
        (when entry (return-from el-regexp-parse (values (car entry) (cdr entry))))))
    (flet ((next ()
             (when (= i n) (el-invalid-regexp "Premature end of regular expression"))
             (prog1 (char s i) (incf i)))
           (peek (c) (and (< i n) (char= (char s i) c)))
           (repeatable () (and seq (not (member (car seq) '(:bol :start))))))
      (loop while (or resume (< i n)) do
        (when (= i n)
          (setq i resume resume nil source regexp s (el-regexp-punctuation regexp) n (length s)))
        (let ((c (next)))
          (cond
            ((char= c #\[)
             (multiple-value-bind (set after) (el-regexp-bracket source s i)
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
                   (setq resume i source spaces s (el-regexp-punctuation source) i 0 n (length s)))))
            ((char= c #\\)
             (when (= i n) (el-invalid-regexp "Trailing backslash"))
             (let ((op (next)))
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
                    (setq seq (cons (list :group id branches) (second outer))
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
                    (push (list :ref number) seq)))
                 ((#\w #\W) (push (list :syntax (char= op #\W) 2) seq))
                 ((#\s #\S) (push (list :syntax (char= op #\S) (el-syntax-class-code (next))) seq))
                 ((#\c #\C) (push (list :category (char= op #\C) (char-code (next))) seq))
                 (#\b (push :boundary seq)) (#\B (push :inside seq))
                 (#\< (push :word-start seq)) (#\> (push :word-end seq))
                 (#\_ (push (case (next)
                              (#\< :symbol-start) (#\> :symbol-end)
                              (otherwise (el-invalid-regexp "Invalid regular expression"))) seq))
                 (otherwise (push (el-regexp-code source (1- i)) seq)))))
            (t (push (el-regexp-code source (1- i)) seq))))))
    (when open (el-invalid-regexp "Unmatched ( or \\("))
    (values (if branches (list (list :group nil (cons (nreverse seq) branches))) (nreverse seq))
            (min highest 255))))

(defun el-regexp-syntax (i code table properties)
  (let ((entry (and properties
                    (el-get-text-property (+ i (third properties))
                                          (first properties) (second properties)))))
    (el-syntax-class (if (consp entry) entry
                         (el-char-ref (if (el-syntax-table-p entry) entry table) code)))))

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
  (case op
    (:start (zerop i)) (:end (= i (length s))) (:point (eql i point))
    (:bol (or (zerop i) (= 10 (el-string-code s (1- i)))))
    (:eol (or (= i (length s)) (= 10 (el-string-code s i))))
    (otherwise
     (let* ((a (and (plusp i) (el-regexp-code s (1- i))))
            (b (and (< i (length s)) (el-regexp-code s i)))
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
  (or (loop for (lo . hi) in ranges
            thereis (el-case-in-range code lo hi fold))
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

(defun el-regexp-one (item s i fold table properties)
  (let ((c (el-regexp-code s i)))
    (cond ((integerp item) (or (= c item)
                               (and fold (= (el-case-fold-code c fold) (el-case-fold-code item fold)))))
          ((eq item :any) (/= c 10))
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

(defun el-regexp-at (program captures s start high point fold table properties longest)
  ;; PC is the current sequence. CONT holds the tails to resume after
  ;; nested groups. Each choice saves a cursor into the register undo log,
  ;; so a successful repetition retains earlier captures that it skipped.
  (let ((pc program) (i start) cont choices log best)
    (flet ((save (rest pos &optional (minimum pos))
             (push (list rest cont log pos minimum) choices)))
      (loop
        (let* ((item (pop pc)) (op (if (consp item) (car item) item)) failed)
          (cond
            ((null item)
             (cond (cont (setq pc (pop cont)))
                   (t
                    (when (or (null best) (> i (second best)))
                      (setq best (el-regexp-registers start i captures)))
                    (when (or (not longest) (= i high)) (return best))
                    (setq failed t))))
            ((eq op :group)
             (let ((id (second item)) (branches (third item)))
               (push (if id (cons (list :capture id i) pc) pc) cont)
               (loop while (cdr branches) do (save (pop branches) i))
               (setq pc (car branches))))
            ((eq op :capture)
             (let ((id (second item)))
               (when choices (push (cons id (aref captures id)) log))
               (setf (aref captures id) (cons (third item) i))))
            ((eq op :ref)
             (let* ((pair (aref captures (second item))) (size (and pair (- (cdr pair) (car pair)))))
               (if (and size (<= (+ i size) high)
                        (loop for x from (car pair) below (cdr pair) for y from i
                              always (= (el-case-fold-code (el-regexp-code s x) fold)
                                        (el-case-fold-code (el-regexp-code s y) fold))))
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
                    (loop while (and (< i limit) (el-regexp-one body s i fold table properties))
                          do (incf i))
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
             (if (and (< i high) (el-regexp-one item s i fold table properties))
                 (incf i) (setq failed t)))
            (t (setq failed (not (el-regexp-assert item s i table properties point)))))
          (when failed
            (unless choices (return best))
            (let ((choice (car choices)))
              (setq pc (first choice) cont (second choice) i (fourth choice))
              (loop until (eq log (third choice)) for entry = (pop log)
                    do (setf (aref captures (car entry)) (cdr entry)))
              (if (> i (fifth choice)) (decf (fourth choice)) (pop choices)))))))))

(defun el-match-string-indices (regexp string start &optional backward (low start)
                                (high (length string)) point longest (base 0))
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (multiple-value-bind (program groups) (el-regexp-parse regexp)
    (let* ((fold (and (el-value (el-intern "case-fold-search")) (el-current-cases)))
           (table (el-syntax-table))
           (properties (and (el-value (el-intern "parse-sexp-lookup-properties"))
                            (if point (el-text-properties (el-current-text)) (el-string-runs string))
                            (list (el-intern "syntax-table") (unless point string)
                                  (if point (1+ base) 0))))
           (captures (make-array (1+ groups) :initial-element nil))
           (limit (if backward low high)) (step (if backward -1 1))
           ;; Only a literal in the first instruction is unconditional.
           ;; In particular, never skip syntax or category assertions.
           (code (car program))
           (literal (and (not fold) (/= start limit) (integerp code) (stringp string)
                         (< code char-code-limit) (not (<= #xd800 code #xdfff))
                         (code-char code))))
      ;; A reverse search tries the rightmost possible *start* first.
      ;; HIGH limits consumption, but assertions can inspect either side.
      (loop for pos = start then (+ pos step)
            do (when literal
                 (setq pos (if backward
                               (position literal string :start low :end (min high (1+ pos)) :from-end t)
                               (position literal string :start pos :end high)))
                 (unless pos (return nil)))
               (let ((data (el-regexp-at program captures string pos high point fold table properties longest)))
                 (when (or data (= pos limit)) (return data)))
               (when (plusp groups) (fill captures nil))))))

(defvar *el-match-data* nil)
(defvar *el-match-buffer* nil)

(defun el-buffer-match (data &optional (base 0))
  (when (and data (not (el-value (el-intern "inhibit-changing-match-data"))))
    (setq *el-match-buffer* *el-buffer*
          *el-match-data* (mapcar (lambda (x) (and x (+ 1 base x))) data))))

(defun el-looking-at (regexp inhibit-modify longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (let ((point (1- (el-point))))
    (multiple-value-bind (s base) (el-search-buffer-string point (1- (el-point-max)))
      (let* ((pos (- point base))
             (data (el-match-string-indices regexp s pos t pos (length s) pos longest base)))
        (unless inhibit-modify (el-buffer-match data base))
        (not (null data))))))

(def-el "looking-at" (regexp &optional inhibit-modify)
  (el-looking-at regexp inhibit-modify nil))
(def-el "posix-looking-at" (regexp &optional inhibit-modify)
  (el-looking-at regexp inhibit-modify t))

(defun el-regexp-search (regexp bound noerror count direction longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (when (and count (not (integerp count))) (el-wrong-type "fixnump" count))
  (let* ((n (* (or count 1) direction)) (backward (not (plusp n)))
         (limit (cond (bound (el-position bound)) (backward (el-point-min)) (t (el-point-max))))
         (point (1- (el-point))))
    (when (if backward (> limit (el-point)) (< limit (el-point)))
      (el-error "Invalid search bound (wrong side of point)"))
    (setq limit (1- (el-clip-position limit)))
    (when (zerop n)
      (el-buffer-match (list point point))
      (return-from el-regexp-search (1+ point)))
    ;; Point remains at its original position for \= through all COUNT
    ;; iterations. Only the search cursor and the match registers advance.
    (multiple-value-bind (string base) (el-search-buffer-string (min point limit) (max point limit))
      (let* ((origin (- point base)) (pos origin) (edge (- limit base)))
        (loop repeat (abs n) do
          (let ((data (el-match-string-indices regexp string pos backward
                                               (if backward edge pos) (if backward pos edge)
                                               origin longest base)))
            (unless data
              (cond ((null noerror) (el-signal "search-failed" (list regexp)))
                    ((not (eq noerror t)) (el-goto (1+ limit))))
              (return-from el-regexp-search nil))
            (el-buffer-match data base)
            (let ((next (if backward (first data) (second data))))
              (when (= pos next) (return))
              (setq pos next))))
        (el-goto (+ 1 base pos))))))

(def-el "re-search-forward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count 1 nil))
(def-el "re-search-backward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count -1 nil))
(def-el "posix-search-forward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count 1 t))
(def-el "posix-search-backward" (regexp &optional bound noerror count)
  (el-regexp-search regexp bound noerror count -1 t))

(defun el-string-match (regexp string start inhibit-modify longest)
  (unless (el-string-p regexp) (el-wrong-type "stringp" regexp))
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (when (and start (not (integerp start))) (el-wrong-type "fixnump" start))
  (let ((pos (cond ((null start) 0) ((minusp start) (+ (length string) start)) (t start))))
    (unless (<= 0 pos (length string)) (el-signal "args-out-of-range" (list string start)))
    (let ((data (el-match-string-indices regexp string pos nil pos (length string) nil longest)))
      (when (and data (not inhibit-modify)
                 (not (el-value (el-intern "inhibit-changing-match-data"))))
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

(defun el-reseat-markers (list)
  (dolist (item list)
    (when (and item (not (integerp item)) (el-marker-p item))
      (el-set-marker item nil))))

(def-el "match-data" (&optional integers reuse reseat)
  (el-list-length reuse)
  (when reseat (el-reseat-markers reuse))
  (let ((data (if (and *el-match-buffer* (not integers))
                  (loop for item in *el-match-data* collect
                    (and item (el-set-marker (make-el-marker) item *el-match-buffer*)))
                  (copy-list *el-match-data*))))
    (when (and integers *el-match-buffer*)
      (setq data (nconc data (list *el-match-buffer*))))
    (if reuse
        (progn
          (loop for cell on reuse do (setf (car cell) (pop data)))
          (nconc reuse data))
        data)))

(def-el "set-match-data" (list &optional reseat)
  (el-list-length list)
  (let ((data nil) (buffer nil))
    (flet ((position-of (item)
             (cond ((integerp item) item)
                   ((el-marker-p item)
                    (when (el-marker-buffer item) (setq buffer (el-marker-buffer item)))
                    (or (el-marker-position item) 0))
                   (t (el-wrong-type "integer-or-marker-p" item)))))
      (loop for (from . rest) on list by #'cddr do
        (cond ((and from (not (integerp from)) (el-buffer-p from))
               (setq buffer from) (return))
              ((not rest) (return))
              ((not from) (push nil data) (push nil data))
              (t (let ((start (position-of from)) (end (position-of (car rest))))
                   (push (and (not (minusp start)) start) data)
                   (push (and (not (minusp start)) end) data))))))
    (loop while (and data (not (car data))) do (setq data (cddr data)))
    (when reseat (el-reseat-markers list))
    (setq *el-match-data* (nreverse data) *el-match-buffer* buffer))
  nil)

(def-el "match-data--translate" (delta)
  (unless (integerp delta) (el-wrong-type "fixnump" delta))
  (loop for cell on *el-match-data* when (car cell) do
    (setf (car cell) (max 0 (+ (car cell) delta))))
  nil)

;;; replace-match is also the replacement engine for subr.el's
;;; replace-regexp-in-string. Match offsets are already character offsets.
(defun el-replacement-bounds (index source)
  (let* ((pair (nthcdr (* 2 index) *el-match-data*))
         (start (first pair)) (end (second pair)))
    (when start
      (unless (if source (<= 0 start end (length source)) (<= (el-point-min) start end (el-point-max)))
        (el-signal "args-out-of-range" (list start end)))
      (values start end))))

(defun el-replacement-slice (source start end)
  (if source (subseq source start end) (el-buffer-substring start end)))

(defun el-expand-replacement (text source sub)
  (with-output-to-string (out)
    (flet ((invalid () (el-error "Invalid backslash in replacement text")))
      (loop for i from 0 below (length text) for c = (char text i) do
        (if (char/= c #\\) (write-char c out)
            (progn
              (when (= (incf i) (length text)) (invalid))
              (let ((escape (char text i)))
                (cond ((char= escape #\\) (write-char escape out))
                      ((char= escape #\?) (write-string "\\?" out))
                      ((or (char= escape #\&) (char<= #\1 escape #\9))
                       (multiple-value-bind (a b)
                           (el-replacement-bounds
                            (if (char= escape #\&) sub (digit-char-p escape)) source)
                         (when a (write-string (el-replacement-slice source a b) out))))
                      (t (invalid))))))))))

(defun el-replacement-case (old new)
  ;; Preserve the interior case of capitalized words in the replacement.
  (let ((initial t) (capitals t) upper lower multiple)
    (loop for c across old do
      (when (and initial (not (upper-case-p c))) (setq capitals nil))
      (when (and (not initial) (both-case-p c)) (setq multiple t))
      (when (upper-case-p c) (setq upper t))
      (when (lower-case-p c) (setq lower t))
      (setq initial (not (el-word-class (char-code c)))))
    (cond ((and (not lower) (or multiple (and capitals upper))) (string-upcase new))
          ((and capitals multiple)
           (setq initial t)
           (map 'string (lambda (c)
                          (prog1 (if initial (char-upcase c) c)
                            (setq initial (not (el-word-class (char-code c))))))
                new))
          (t new))))

(defun el-replace-buffer-match (start end text)
  (let ((data *el-match-data*) (buffer *el-match-buffer*) (delta (- (length text) (- end start))))
    (el-check-writable)
    (el-goto start)
    (when (< start end) (el-delete-region start end))
    (when (plusp (length text)) (el-insert text))
    ;; Start positions stay before an insertion, end positions move after it.
    (loop for pair on data by #'cddr for a = (first pair) for b = (second pair)
          when a do
            (when (> a start) (setf (first pair) (if (>= a end) (+ a delta) start)))
            (cond ((>= b end) (setf (second pair) (+ b delta)))
                  ((> b start) (setf (second pair) start))))
    (setq *el-match-data* data *el-match-buffer* buffer))
  nil)

(def-el "replace-match" (replacement &optional fixedcase literal string subexp)
  (unless (el-string-p replacement) (el-wrong-type "stringp" replacement))
  (when (and string (not (el-string-p string))) (el-wrong-type "stringp" string))
  (unless *el-match-data* (el-error "No match to replace"))
  (let ((sub (or subexp 0)))
    (unless (integerp sub) (el-wrong-type "integerp" sub))
    (unless (<= 0 sub (1- (truncate (length *el-match-data*) 2)))
      (el-signal "args-out-of-range" (list sub 0 (1- (truncate (length *el-match-data*) 2)))))
    (multiple-value-bind (start end) (el-replacement-bounds sub string)
      (unless start (el-signal "error" (list "replace-match subexpression does not exist" sub)))
      (if (and string literal fixedcase (or (el-wide-string-p string) (el-wide-string-p replacement)))
          (el-concat (subseq string 0 start) replacement (subseq string end))
          (el-replace-text string replacement sub start end fixedcase literal)))))

(defun el-replace-text (string replacement sub start end fixedcase literal)
  (let ((source (and string (el-string string))) (text (el-string replacement)))
    (unless (or literal (not (find #\\ text)))
      (setq text (el-expand-replacement text source sub)))
    (unless fixedcase
      (setq text (el-replacement-case (el-replacement-slice source start end) text)))
    (if source
        (let ((result (concatenate 'string (subseq source 0 start) text (subseq source end))))
          (if (and (or (el-byte-string-p string) (el-byte-string-p replacement))
                   (or (el-byte-string-p string) (every (lambda (c) (< (char-code c) 128)) source))
                   (or (el-byte-string-p replacement) (every (lambda (c) (< (char-code c) 128)) replacement)))
              (map '(vector (unsigned-byte 8)) #'char-code result)
              result))
        (el-replace-buffer-match start end text))))
