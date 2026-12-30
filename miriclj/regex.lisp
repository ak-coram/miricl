;;;; Portable Pattern and Matcher operations. Positions are character indices.
(in-package #:miriclj)

(defstruct (clj-pattern (:constructor %pattern (source body groups names)))
  source body groups names (scanners (vector :uncompiled :uncompiled)))
(defstruct (clj-matcher (:constructor %matcher (pattern text)))
  pattern text (next 0) spans)
(defstruct (pattern-parser (:constructor pattern-parser (text))) text (pos 0) (flags 0) (groups 0) names)

(defun pattern-issue (p control &rest args)
  (raise-clj :argument "Invalid regular expression at offset ~D: ~A"
             (pattern-parser-pos p) (apply #'format nil control args)))

(defun pattern-peek (p)
  (let ((text (pattern-parser-text p)) (i (pattern-parser-pos p)))
    (when (< i (length text)) (char text i))))

(defun pattern-take (p)
  (let ((c (pattern-peek p)))
    (unless c (pattern-issue p "Unexpected end of pattern"))
    (incf (pattern-parser-pos p))
    (char-code c)))

(defun pattern-eat (p c)
  (when (eql c (pattern-peek p)) (incf (pattern-parser-pos p)) t))

(defun pattern-hex (p count)
  (loop with n = 0 repeat count for c = (pattern-peek p)
        for d = (and c (< (char-code c) 128) (digit-char-p c 16)) do
          (unless d (pattern-issue p "Expected hexadecimal digit"))
          (incf (pattern-parser-pos p))
          (setf n (+ (* n 16) d))
        finally (return n)))

(defun pattern-unicode (p)
  (let ((code (pattern-hex p 4)))
    (cond ((<= #xd800 code #xdbff)
           (unless (and (pattern-eat p #\\) (pattern-eat p #\u))
             (pattern-issue p "Missing low surrogate after U+~4,'0X" code))
           (or (combine-surrogate-pair code (pattern-hex p 4))
               (pattern-issue p "Expected low surrogate after U+~4,'0X" code)))
          ((<= #xdc00 code #xdfff)
           (pattern-issue p "Isolated low surrogate U+~4,'0X" code))
          (t code))))

(defun pattern-group-name (p)
  (let ((start (pattern-parser-pos p)))
    (loop for ch = (pattern-peek p) do
      (cond ((and ch (or (char<= #\a ch #\z) (char<= #\A ch #\Z))) (pattern-take p))
            ((= start (pattern-parser-pos p)) (pattern-issue p "Expected a letter in a group name"))
            ((and ch (char<= #\0 ch #\9)) (pattern-take p))
            ((pattern-eat p #\>)
             (return (subseq (pattern-parser-text p) start (1- (pattern-parser-pos p)))))
            (t (pattern-issue p "Expected a letter, digit or '>' in a group name"))))))

(defun pattern-reference (p c)
  (if (char= c #\k)
      (progn
        (unless (pattern-eat p #\<) (pattern-issue p "Expected '<' before a group name"))
        (let ((name (pattern-group-name p)) (names (pattern-parser-names p)))
          (or (and names (gethash name names)) (pattern-issue p "Unknown group ~A" name))))
      ;; The first digit always names a group. Consume subsequent digits
      ;; only while they still identify a preceding capture.
      (let ((group (digit-char-p c)))
        (loop for next = (pattern-peek p) while (and next (char<= #\0 next #\9)) do
          (let ((number (+ (* group 10) (digit-char-p next))))
            (when (> number (pattern-parser-groups p)) (return))
            (pattern-take p)
            (setf group number)))
        group)))

(defun pattern-property (p negate)
  (let* ((braces (pattern-eat p #\{))
         (start (pattern-parser-pos p))
         (name (if braces
                   (progn
                     (loop until (pattern-eat p #\}) do (pattern-take p))
                     (subseq (pattern-parser-text p) start (1- (pattern-parser-pos p))))
                   (string (code-char (pattern-take p))))))
    ;; Reuse the target's letter and decimal digit tables. Ordinary \d
    ;; and \w retain their ASCII semantics.
    (cond ((member name '("L" "IsL" "IsLetter" "gc=L" "general_category=L") :test #'equal)
           (if negate :non-letter :letter))
          ((member name '("Nd" "IsNd" "IsDigit" "gc=Nd" "general_category=Nd") :test #'equal)
           (if negate :non-digit :digit))
          (t (pattern-issue p "Unsupported Unicode property ~A" name)))))

(defun pattern-escape (p in-class)
  (let* ((n (pattern-take p)) (c (and (< n 128) (code-char n))))
    (case c
      ((#\d #\D #\w #\W #\s #\S) c)
      ((#\p #\P) (pattern-property p (char= c #\P)))
      (#\t 9) (#\n 10) (#\r 13) (#\f 12) (#\a 7) (#\e 27)
      (#\x (pattern-hex p 2)) (#\u (pattern-unicode p))
      ((#\b #\B #\A #\Z #\z)
       (if in-class (pattern-issue p "Unexpected class escape ~C" c) (list :anchor c)))
      ((#\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\k)
       (when in-class (pattern-issue p "Backreference inside a class"))
       (list :reference (pattern-reference p c)))
      (t (when (and c (alphanumericp c)) (pattern-issue p "Unsupported escape ~C" c))
         n))))

(defun pattern-class-item (p)
  (cond ((pattern-eat p #\\) (pattern-escape p t))
        ((eql (pattern-peek p) #\[) (pattern-issue p "Nested classes are unsupported"))
        (t (pattern-take p))))

(defun pattern-class (p)
  (let ((invert (pattern-eat p #\^)) (items nil))
    (loop until (and items (pattern-eat p #\])) do
      (let ((start (pattern-class-item p)))
        (when (and (eql start 38) (eql (pattern-peek p) #\&))
          (pattern-issue p "Class intersection is unsupported"))
        (if (and (integerp start) (pattern-eat p #\-))
            (if (eql (pattern-peek p) #\])
                (progn (push start items) (push 45 items))
                (let ((end (pattern-class-item p)))
                  (unless (and (integerp end) (<= start end)) (pattern-issue p "Invalid class range"))
                  (push (cons start end) items)))
            (push start items))))
    (list :class items invert (pattern-parser-flags p))))

(defun pattern-width (body)
  ;; Lookbehind searches the feasible starting positions, shortest first.
  ;; A nil upper bound allows all earlier offsets under the usual work budget.
  (labels ((width (node)
             (case (car node)
               ((:class :any) (values 1 1))
               (:reference (values 0 nil))
               (:group (pattern-width (second node)))
               (:choice
                (let ((lo nil) (hi 0))
                  (dolist (branch (second node))
                    (multiple-value-bind (a b) (pattern-width branch)
                      (setf lo (if lo (min lo a) a) hi (and hi b (max hi b)))))
                  (values lo hi)))
               (:repeat
                (multiple-value-bind (a b) (width (second node))
                  (let ((n (fourth node)))
                    (values (* a (third node))
                            (cond ((or (eql b 0) (eql n 0)) 0)
                                  ((and b n) (* b n)))))))
               (t (values 0 0)))))
    (let ((lo 0) (hi 0))
      (dolist (node body)
        (multiple-value-bind (a b) (width node)
          (incf lo a)
          (setf hi (and hi b (+ hi b)))))
      (values lo hi))))

(defun pattern-group (p depth)
  (when (> depth 32) (pattern-issue p "Group nesting exceeds 32"))
  (let ((outer (pattern-parser-flags p)) (kind :group) (number nil))
    (cond ((not (pattern-eat p #\()) (pattern-issue p "Expected group"))
          ((not (pattern-eat p #\?)) (setf number (incf (pattern-parser-groups p))))
          ((pattern-eat p #\:) nil)
          ((pattern-eat p #\=) (setf kind :ahead))
          ((pattern-eat p #\!) (setf kind :negative-ahead))
          ((pattern-eat p #\<)
           (cond ((pattern-eat p #\=) (setf kind :behind))
                 ((pattern-eat p #\!) (setf kind :negative-behind))
                 (t (let* ((name (pattern-group-name p))
                           (names (or (pattern-parser-names p)
                                      (setf (pattern-parser-names p) (make-hash-table :test 'equal)))))
                      (when (gethash name names) (pattern-issue p "Duplicate group name ~A" name))
                      (setf number (incf (pattern-parser-groups p))
                            (gethash name names) number)))))
          (t (let ((flags outer) (enable t) (seen nil))
               (loop for ch = (pattern-peek p)
                     for bit = (case ch (#\i 1) (#\m 2) (#\s 4)) do
                 (cond (bit (setf seen t flags (if enable (logior flags bit) (logandc2 flags bit)))
                            (pattern-take p))
                       ((and enable (pattern-eat p #\-)) (setf enable nil))
                       (t (return))))
               (unless seen (pattern-issue p "Unsupported group or flag"))
               (setf (pattern-parser-flags p) flags)
               (when (pattern-eat p #\)) (return-from pattern-group '(:empty)))
               (unless (pattern-eat p #\:) (pattern-issue p "Expected ':' or ')' after flags")))))
    (let ((body (pattern-alternatives p (1+ depth))))
      (unless (pattern-eat p #\)) (pattern-issue p "Unclosed group"))
      (setf (pattern-parser-flags p) outer)
      (if (member kind '(:behind :negative-behind))
          (multiple-value-bind (lo hi) (pattern-width body) (list kind body lo hi))
          (list kind body number)))))

(defun pattern-atom (p depth)
  (let ((flags (pattern-parser-flags p)))
    (case (pattern-peek p)
      (#\( (pattern-group p depth))
      (#\[ (pattern-take p) (pattern-class p))
      (#\. (pattern-take p) (list :any flags))
      ((#\^ #\$) (list :anchor (code-char (pattern-take p)) flags))
      ((#\* #\? #\+ #\{) (pattern-issue p "Quantifier without operand"))
      (#\\ (pattern-take p)
       (let ((item (pattern-escape p nil)))
         (if (consp item) (append item (list flags)) (list :class (list item) nil flags))))
      (t (list :class (list (pattern-take p)) nil flags)))))

(defun pattern-count (p)
  (let ((n nil))
    (loop for c = (pattern-peek p) for d = (and c (< (char-code c) 128) (digit-char-p c))
          while d do (pattern-take p) (setf n (+ (* 10 (or n 0)) d))
          (when (> n 2147483647) (pattern-issue p "Repetition count is too large")))
    n))

(defun pattern-piece (p depth)
  (let ((atom (pattern-atom p depth)) (min 0) (max nil))
    (cond ((pattern-eat p #\*) nil)
          ((pattern-eat p #\+) (setf min 1))
          ((pattern-eat p #\?) (setf max 1))
          ((pattern-eat p #\{)
           (setf min (pattern-count p))
           (unless min (pattern-issue p "Expected repetition count"))
           (setf max (if (pattern-eat p #\,) (pattern-count p) min))
           (unless (and (pattern-eat p #\}) (or (null max) (<= min max)))
             (pattern-issue p "Invalid repetition range")))
          (t (return-from pattern-piece atom)))
    (list :repeat atom min max (pattern-eat p #\?))))

(defun pattern-alternatives (p depth)
  (let ((branches nil))
    (loop do
      (push (loop for c = (pattern-peek p) until (member c '(nil #\) #\|))
                  collect (pattern-piece p depth)) branches)
      (unless (pattern-eat p #\|) (return)))
    (if (cdr branches) (list (list :choice (nreverse branches))) (car branches))))

(defun compile-pattern (source)
  (when (clj-pattern-p source) (return-from compile-pattern source))
  (require-text source)
  (when (> (length source) 8192) (raise-clj :argument "Regular expression exceeds 8192 characters"))
  (let* ((p (pattern-parser source)) (body (pattern-alternatives p 0)))
    (when (pattern-peek p) (pattern-issue p "Unexpected closing parenthesis"))
    (%pattern source body (pattern-parser-groups p) (pattern-parser-names p))))

(defmethod make-load-form ((value clj-pattern) &optional environment)
  (declare (ignore environment))
  `(compile-pattern ',(clj-pattern-source value)))

(defun regex-word-p (n)
  (and n (or (<= 48 n 57) (<= 65 n 90) (<= 97 n 122) (= 95 n))))

(defun regex-class-test (item n)
  (cond ((integerp item) (= item n))
        ((consp item) (<= (car item) n (cdr item)))
        ((keywordp item)
         (let ((c (code-char n)))
           (ecase item
             (:letter (alpha-char-p c)) (:non-letter (not (alpha-char-p c)))
             (:digit (digit-char-p c)) (:non-digit (not (digit-char-p c))))))
        (t (let ((member (case item
                          ((#\d #\D) (<= 48 n 57))
                          ((#\s #\S) (or (= n 32) (<= 9 n 13)))
                          ((#\w #\W) (regex-word-p n)))))
             (if (upper-case-p item) (not member) member)))))

(defun regex-fold (n flags)
  (and (logtest 1 flags) (cond ((<= 65 n 90) (+ n 32)) ((<= 97 n 122) (- n 32)))))

(defun regex-in-class-p (n items invert flags)
  (and n
       (let* ((fold (regex-fold n flags))
              (found (some (lambda (item) (or (regex-class-test item n)
                                             (and fold (regex-class-test item fold)))) items)))
         (if invert (not found) found))))

(defun regex-line-p (n) (member n '(10 13 #x85 #x2028 #x2029)))

(defun regex-anchor-p (op flags text i)
  (let* ((size (length text)) (prev (and (plusp i) (char-code (char text (1- i)))))
         (next (and (< i size) (char-code (char text i))))
         (multiline (logtest 2 flags))
         (crlf (and (eql prev 13) (eql next 10))))
    (case op
      (#\A (zerop i)) (#\z (= i size))
      (#\^ (or (and (zerop i) (or (not multiline) (< i size)))
               (and multiline (< i size) (not crlf) (regex-line-p prev))))
      ((#\$ #\Z) (or (= i size)
                     (and (not crlf) (regex-line-p next)
                          (or (and (eql op #\$) multiline) (= (1+ i) size)
                              (and (eql next 13) (= (+ i 2) size) (= (char-code (char text (1+ i))) 10))))))
      ((#\b #\B) (let ((boundary (not (eql (not (regex-word-p prev)) (not (regex-word-p next))))))
                    (if (eql op #\b) boundary (not boundary)))))))

(defvar *regex-work-left* nil)

(defun regex-charge (position)
  (when (minusp (decf *regex-work-left*))
    (raise-clj :argument "Regular expression search exceeded its work limit"))
  position)

(defvar *regex-scan-text* nil)

(defun make-pattern-scanner (pattern full)
  ;; Short trees bound compiler and continuation depth. A repeated atom
  ;; consumes exactly one character. CL-PPCRE implements
  ;; greedy and constant repetition of such register-free leaves
  ;; with loops. A repeated group could recurse with the length of the input.
  (when (<= (length (clj-pattern-source pattern)) 64)
    (labels ((checkpoint () (list :filter #'regex-charge 0))
             (sequence-tree (nodes)
               ;; Charge each candidate start and alternative, even empty ones.
               (list* :sequence (checkpoint) (mapcar #'node-tree nodes)))
             (node-tree (node)
               (case (car node)
                 (:empty :void)
                 ((:class :any :anchor)
                  (let ((anchor (eq (car node) :anchor)))
                    (list :filter
                          (lambda (pos)
                            (regex-charge pos)
                            (if anchor
                                (when (regex-anchor-p (second node) (third node)
                                                      *regex-scan-text* pos)
                                  pos)
                                (when (< pos (length *regex-scan-text*))
                                  (let ((n (char-code (char *regex-scan-text* pos))))
                                    (when (if (eq (car node) :class)
                                              (regex-in-class-p n (second node) (third node) (fourth node))
                                              (or (logtest 4 (second node)) (not (regex-line-p n))))
                                      (1+ pos))))))
                          (if anchor 0 1))))
                 (:group
                  (let ((body (sequence-tree (second node))))
                    (if (third node) (list :register body) body)))
                 (:choice (cons :alternation (mapcar #'sequence-tree (second node))))
                 (:repeat
                  (destructuring-bind (tag atom min max reluctant) node
                    (declare (ignore tag))
                    ;; The guest PPCRE reluctant leaf loop misses the last
                    ;; possible suffix (e.g. full match of a{2,3}? on aaa).
                    (unless (and (not reluctant) (member (first atom) '(:class :any))
                                 (<= min 8192) (or (null max) (<= max 8192)))
                      (return-from make-pattern-scanner nil))
                    ;; Backtracking can retry a suffix without visiting its
                    ;; repeated leaf, including on an empty subject.
                    (list :sequence
                          (list :greedy-repetition min max (node-tree atom))
                          (checkpoint))))
                 (t (return-from make-pattern-scanner nil)))))
      (let ((tree (sequence-tree (clj-pattern-body pattern))))
        (cl-ppcre:create-scanner
         (if full (list :sequence :modeless-start-anchor tree :modeless-end-anchor-no-newline)
             tree)
         :destructive t)))))

(defun pattern-scanner (pattern full)
  (let* ((cache (clj-pattern-scanners pattern)) (index (if full 1 0))
         (entry (aref cache index)))
    (if (eq entry :uncompiled) (setf (aref cache index) (make-pattern-scanner pattern full))
        entry)))

(defun regex-reference-end (text start limit saved number flags)
  ;; A backtracking branch sees its own most recent successful capture.
  ;; Charge both the search through history and the text comparisons.
  (dolist (capture saved)
    (regex-charge start)
    (when (= number (car capture))
      (let* ((span (cdr capture)) (end (+ start (- (cdr span) (car span)))))
        (return
          (and (<= end limit)
               (loop for i from start below end for j from (car span)
                     for a = (char-code (char text (regex-charge i)))
                     for b = (char-code (char text j))
                     always (or (= a b) (eql (regex-fold a flags) b)))
               end))))))

(defun regex-behind (text i op saved)
  (let ((lo (third op)) (hi (fourth op)))
    (loop for start from (- i lo) downto (if hi (max 0 (- i hi)) 0) do
      (multiple-value-bind (end captured) (regex-run text start (second op) saved i)
        (when end (return (values end captured)))))))

(defun regex-run (text start body captures required-end)
  ;; Only bounded assertion nesting uses the Lisp control stack. Branches
  ;; share immutable work lists and capture histories until they diverge.
  ;; Assertions inspect the original subject, even when their enclosing
  ;; match must finish at an interior position for lookbehind.
  (let ((pending (list (list body start captures))) (saved-branches 1)
        (limit (or required-end (length text))))
    (loop while pending do
      (decf saved-branches)
      (destructuring-bind (todo i saved) (pop pending)
        (loop do
          (regex-charge i)
          (unless todo
            (when (or (not required-end) (= i required-end)) (return-from regex-run (values i saved)))
            (return))
          (let ((op (pop todo)))
            (case (first op)
              (:empty nil)
              (:sequence
               (when (cdr op)
                 (when (cddr op) (push (cons :sequence (cddr op)) todo))
                 (push (second op) todo)))
              ((:class :any)
               (let ((n (and (< i limit) (char-code (char text i)))))
                 (unless (if (eq (first op) :class)
                             (regex-in-class-p n (second op) (third op) (fourth op))
                             (and n (or (logtest 4 (second op)) (not (regex-line-p n)))))
                   (return))
                 (incf i)))
              (:anchor (unless (regex-anchor-p (second op) (third op) text i) (return)))
              (:choice
               (let ((branches (second op)))
                 (when (cdr branches)
                   (push (list (cons (list :choice (cdr branches)) todo) i saved) pending)
                   (incf saved-branches))
                 (push (cons :sequence (car branches)) todo)))
              (:group
               (let ((number (third op)))
                 (when number (push (list :end-group number i) todo))
                 (push (cons :sequence (second op)) todo)))
              (:end-group (push (list* (second op) (third op) i) saved))
              (:reference
               (let ((end (regex-reference-end text i limit saved (second op) (third op))))
                 (if end (setf i end) (return))))
              ((:ahead :negative-ahead :behind :negative-behind)
               (multiple-value-bind (end new-saved)
                   (if (member (first op) '(:ahead :negative-ahead))
                       (regex-run text i (second op) saved nil)
                       (regex-behind text i op saved))
                 (if (member (first op) '(:ahead :behind))
                     (if end (setf saved new-saved) (return))
                     (when end (return)))))
              (:repeat
               (destructuring-bind (tag atom min max reluctant &optional previous) op
                 (declare (ignore tag))
                 (unless (or (eql max 0) (and (zerop min) (eql previous i)))
                   (let ((again (list* atom
                                       (list :repeat atom (max 0 (1- min)) (and max (1- max)) reluctant i)
                                       todo)))
                     (cond ((plusp min) (setf todo again))
                           (reluctant (push (list again i saved) pending) (incf saved-branches))
                           (t (push (list todo i saved) pending) (incf saved-branches)
                              (setf todo again)))))))))
          (when (> saved-branches 32768)
            (raise-clj :argument "Regular expression exceeded its backtracking limit")))))))

(defun regex-matcher (pattern text)
  (unless (clj-pattern-p pattern) (raise-clj :type "Expected a regular expression pattern"))
  ;; Keep the input stable across lazy matches and replacement callbacks.
  (%matcher pattern (copy-seq (require-text text))))

(defun regex-save-match (matcher start end spans)
  (setf (aref spans 0) (cons start end)
        (clj-matcher-spans matcher) spans
        (clj-matcher-next matcher) (if (= start end) (1+ end) end))
  t)

(defun regex-advance (matcher &optional full)
  (unless (clj-matcher-p matcher) (raise-clj :type "Expected a regular expression matcher"))
  (let* ((text (clj-matcher-text matcher)) (size (length text))
         (pattern (clj-matcher-pattern matcher))
         (*regex-work-left* (min 4000000 (+ 65536 (* 128 size)))))
    (setf (clj-matcher-spans matcher) nil)
    (when (> (clj-matcher-next matcher) size) (return-from regex-advance nil))
    (when (<= size 4000000)
      ;; RE-MATCHES uses a fresh matcher and anchors the whole tree so that
      ;; PPCRE can backtrack from a short alternative to a full match.
      (let ((scanner (pattern-scanner pattern full))
            (*regex-scan-text* text))
        (when scanner
          (multiple-value-bind (start end starts ends)
              (cl-ppcre:scan scanner text
                             :start (clj-matcher-next matcher) :real-start-pos 0)
            (cond (start
                   (let ((spans (make-array (1+ (clj-pattern-groups pattern)) :initial-element nil)))
                     (loop for i below (clj-pattern-groups pattern) when (aref starts i) do
                       (setf (aref spans (1+ i)) (cons (aref starts i) (aref ends i))))
                     (return-from regex-advance (regex-save-match matcher start end spans))))
                  (t (setf (clj-matcher-next matcher) (1+ size)) (return-from regex-advance nil)))))))
    (loop for start from (clj-matcher-next matcher) to size do
      (multiple-value-bind (end captures) (regex-run text start (clj-pattern-body pattern) nil (and full size))
        (when end
          (let ((spans (make-array (1+ (clj-pattern-groups pattern)) :initial-element nil)))
            (dolist (capture captures)
              (unless (aref spans (car capture)) (setf (aref spans (car capture)) (cdr capture))))
            (return-from regex-advance (regex-save-match matcher start end spans)))))
      (when (or full (= start size)) (return)))
    (setf (clj-matcher-next matcher) (1+ size))
    nil))

(defun regex-group-at (matcher n &optional default supplied)
  (let ((count (clj-pattern-groups (clj-matcher-pattern matcher))))
    (when (and supplied (or (zerop count) (> n count))) (return-from regex-group-at default))
    (unless (clj-matcher-spans matcher) (raise-clj :argument "Matcher has no current match"))
    (unless (<= 0 n count) (raise-clj :bounds "Invalid capture group ~D" n))
    (let ((span (aref (clj-matcher-spans matcher) n)))
      (when span (subseq (clj-matcher-text matcher) (car span) (cdr span))))))

(defun regex-groups (matcher)
  (unless (clj-matcher-p matcher) (raise-clj :type "Expected a regular expression matcher"))
  (let ((count (clj-pattern-groups (clj-matcher-pattern matcher))))
    (if (zerop count) (regex-group-at matcher 0)
        (vector-value (loop for n from 0 to count collect (regex-group-at matcher n))))))

(defun regex-seq-step (matcher)
  (when (regex-advance matcher)
    (pull-link (regex-groups matcher) #'regex-seq-step matcher)))

(defcore-forward "re-pattern" (1 1) compile-pattern)
(defcore-forward "re-matcher" (2 2) regex-matcher)
(defcore-forward "re-groups" (1 1) regex-groups)
(defcore "re-matches" (2 2) (p s)
  (let ((m (regex-matcher p s))) (when (regex-advance m t) (regex-groups m))))
(defcore "re-find" (1 2) (pattern &optional (s nil supplied))
  (let ((m (if supplied (regex-matcher pattern s) pattern)))
    (when (regex-advance m) (regex-groups m))))
(defcore "re-seq" (2 2) (p s) (public-pull-result (regex-seq-step (regex-matcher p s))))

(defun regex-split (text pattern limit)
  (let* ((m (regex-matcher pattern text)) (subject (clj-matcher-text m))
         (limit (checked-int-argument limit)) (parts nil) (count 0) (end 0))
    (loop while (and (or (<= limit 0) (< (1+ count) limit)) (regex-advance m)) do
      (let ((span (aref (clj-matcher-spans m) 0)))
        ;; Java Pattern.split suppresses an initial zero-width delimiter.
        (unless (and (zerop (car span)) (zerop (cdr span)))
          (push (subseq subject end (car span)) parts)
          (incf count)
          (setf end (cdr span)))))
    (push (subseq subject end) parts)
    (when (and (plusp count) (zerop limit))
      (loop while (and parts (equal (first parts) "")) do (pop parts)))
    (vector-value (nreverse parts))))

(defun replace-literal-text (text match replacement first-only)
  (with-output-to-string (out)
    (let ((n (length match)) (end 0))
      (loop for i = (if (zerop n) end (search match text :start2 end)) while i do
        (write-string text out :start end :end i)
        (write-string replacement out)
        (setf end (+ i n))
        (when first-only (return))
        (when (zerop n)
          (when (= end (length text)) (return))
          (write-char (char text end) out)
          (incf end)))
      (write-string text out :start end))))

(defun replacement-group (pattern rep i)
  ;; Return the numbered capture and the final character consumed.
  (let ((limit (length rep)) (count (clj-pattern-groups pattern)))
    (when (and (< i limit) (char= (char rep i) #\{))
      (let ((end (position #\} rep :start (1+ i))) (names (clj-pattern-names pattern)))
        (unless end (raise-clj :argument "Unterminated group name in replacement"))
        (let* ((name (subseq rep (1+ i) end)) (group (and names (gethash name names))))
          (unless group (raise-clj :argument "No capture group named ~A" name))
          (return-from replacement-group (values group end)))))
    (unless (and (< i limit) (char<= #\0 (char rep i) #\9))
      (raise-clj :argument "Expected a capture group number or name after '$'"))
    (let ((group (digit-char-p (char rep i))))
      (when (> group count) (raise-clj :argument "No capture group ~D" group))
      (loop while (and (< (1+ i) limit) (char<= #\0 (char rep (1+ i)) #\9)) do
        (let ((new (+ (* group 10) (digit-char-p (char rep (1+ i))))))
          (when (> new count) (return))
          (incf i)
          (setf group new)))
      (values group i))))

(defun regex-expand-replacement (out m rep)
  (let ((limit (length rep)))
    (loop for i from 0 below limit for c = (char rep i) do
      (case c
        (#\\ (incf i)
             (when (>= i limit) (raise-clj :argument "Unterminated replacement escape"))
             (write-char (char rep i) out))
        (#\$ (multiple-value-bind (g end) (replacement-group (clj-matcher-pattern m) rep (1+ i))
               (setf i end)
               (let ((span (aref (clj-matcher-spans m) g)))
                 (when span (write-string (clj-matcher-text m) out :start (car span) :end (cdr span))))))
        (t (write-char c out))))))

(defun regex-replace (receiver match replacement &optional first-only)
  (let ((text (receiver-text receiver)))
    (cond ((and first-only (or (characterp match) (stringp match)))
           (replace-literal-text text (string match) (scalar-text-value replacement) t))
          ((characterp match)
           (unless (characterp replacement) (raise-clj :type "Expected a replacement character"))
           (substitute replacement match text))
          ((stringp match) (replace-literal-text text match (require-text replacement) nil))
          ((clj-pattern-p match)
           (let* ((m (regex-matcher match text)) (subject (clj-matcher-text m)) (end 0))
             (with-output-to-string (out)
               (loop while (regex-advance m) do
                 (let ((span (aref (clj-matcher-spans m) 0)))
                   (write-string subject out :start end :end (car span))
                   (if (stringp replacement) (regex-expand-replacement out m replacement)
                       (write-string (require-text (invoke-value-1 replacement (regex-groups m))) out))
                   (setf end (cdr span))
                   (when first-only (return))))
               (write-string subject out :start end))))
          (t (raise-clj :type "Expected a string, character or regular expression pattern")))))

(define-string-var "split" ((s re) (s re limit))
  "Split s at matches of re. A positive limit bounds the number of pieces."
  (text pattern &optional (limit 0)) (regex-split text pattern limit))
(define-string-var "replace" ((s match replacement))
  "Replace every occurrence of a character, string or regex. A regex can take a replacement function."
  (text match replacement) (regex-replace text match replacement))
(define-string-var "replace-first" ((s match replacement))
  "Replace only the first character, string or regex match. A replacement function receives the regex match."
  (text match replacement) (regex-replace text match replacement t))
(define-string-var "re-quote-replacement" ((replacement))
  "Escape dollar signs and backslashes for literal use in regex replacements." (s)
  (with-output-to-string (out)
    (loop for c across (require-text s) do
      (when (member c '(#\$ #\\)) (write-char #\\ out))
      (write-char c out))))

(defun print-regex (pattern stream)
  (write-string "#\"" stream)
  (loop with escaped = nil for c across (clj-pattern-source pattern) do
    (when (and (char= c #\") (not escaped)) (write-char #\\ stream))
    (write-char c stream)
    (setf escaped (and (not escaped) (char= c #\\))))
  (write-char #\" stream))
