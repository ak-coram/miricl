;;;; Portable Pattern and Matcher operations. Positions are UTF-16 offsets.
(in-package #:miriclj)

(defstruct (clj-pattern (:constructor %pattern (source body groups)))
  source body groups (scanners (vector :uncompiled :uncompiled)))
(defstruct (clj-matcher (:constructor %matcher (pattern units scanner-text)))
  pattern units scanner-text (next 0) spans)
(defstruct (pattern-parser (:constructor pattern-parser (units))) units (pos 0) (flags 0) (groups 0))

(defun regex-scalar (units i)
  (when (< i (length units))
    (let ((c (aref units i)))
      (if (and (<= #xd800 c #xdbff) (< (1+ i) (length units))
               (<= #xdc00 (aref units (1+ i)) #xdfff))
          (values (+ #x10000 (ash (- c #xd800) 10) (- (aref units (1+ i)) #xdc00)) 2)
          (values c 1)))))

(defun pattern-issue (p control &rest args)
  (raise-clj :argument "Invalid regular expression at offset ~D: ~A"
             (pattern-parser-pos p) (apply #'format nil control args)))

(defun pattern-peek (p)
  ;; :SCALAR distinguishes non-ASCII input from end of pattern.
  (let ((n (regex-scalar (pattern-parser-units p) (pattern-parser-pos p))))
    (when n (if (< n 128) (code-char n) :scalar))))

(defun pattern-take (p)
  (multiple-value-bind (n width) (regex-scalar (pattern-parser-units p) (pattern-parser-pos p))
    (unless n (pattern-issue p "Unexpected end of pattern"))
    (incf (pattern-parser-pos p) width)
    n))

(defun pattern-eat (p c)
  (when (eql c (pattern-peek p)) (incf (pattern-parser-pos p)) t))

(defun pattern-hex (p count)
  (loop with n = 0 repeat count for c = (pattern-peek p)
        for d = (and (characterp c) (digit-char-p c 16)) do
          (unless d (pattern-issue p "Expected hexadecimal digit"))
          (incf (pattern-parser-pos p))
          (setf n (+ (* n 16) d))
        finally (return n)))

(defun pattern-escape (p in-class)
  (let* ((n (pattern-take p)) (c (and (< n 128) (code-char n))))
    (case c
      ((#\d #\D #\w #\W #\s #\S) c)
      (#\t 9) (#\n 10) (#\r 13) (#\f 12) (#\a 7) (#\e 27)
      (#\x (pattern-hex p 2)) (#\u (pattern-hex p 4))
      ((#\b #\B #\A #\Z #\z)
       (if in-class (pattern-issue p "Unexpected class escape ~C" c) (list :anchor c)))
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

(defun pattern-group (p depth)
  (when (> depth 32) (pattern-issue p "Group nesting exceeds 32"))
  (let ((outer (pattern-parser-flags p)) (kind :group) (number nil))
    (cond ((not (pattern-eat p #\()) (pattern-issue p "Expected group"))
          ((not (pattern-eat p #\?)) (setf number (incf (pattern-parser-groups p))))
          ((pattern-eat p #\:) nil)
          ((pattern-eat p #\=) (setf kind :ahead))
          ((pattern-eat p #\!) (setf kind :negative-ahead))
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
      (list kind body number))))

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
    (loop for c = (pattern-peek p) for d = (and (characterp c) (digit-char-p c))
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
  (when (> (text-length source) 8192) (raise-clj :argument "Regular expression exceeds 8192 code units"))
  (let* ((p (pattern-parser (text-units source))) (body (pattern-alternatives p 0)))
    (when (pattern-peek p) (pattern-issue p "Unexpected closing parenthesis"))
    (%pattern source body (pattern-parser-groups p))))

(defmethod make-load-form ((value clj-pattern) &optional environment)
  (declare (ignore environment))
  `(compile-pattern ',(clj-pattern-source value)))

(defun regex-word-p (n)
  (and n (or (<= 48 n 57) (<= 65 n 90) (<= 97 n 122) (= 95 n))))

(defun regex-class-test (item n)
  (cond ((integerp item) (= item n))
        ((consp item) (<= (car item) n (cdr item)))
        (t (let ((member (case item
                          ((#\d #\D) (<= 48 n 57))
                          ((#\s #\S) (or (= n 32) (<= 9 n 13)))
                          ((#\w #\W) (regex-word-p n)))))
             (if (upper-case-p item) (not member) member)))))

(defun regex-in-class-p (n items invert flags)
  (and n
       (let* ((fold (and (logtest 1 flags) (cond ((<= 65 n 90) (+ n 32))
                                                 ((<= 97 n 122) (- n 32)))))
              (found (some (lambda (item) (or (regex-class-test item n)
                                             (and fold (regex-class-test item fold)))) items)))
         (if invert (not found) found))))

(defun regex-line-p (n) (member n '(10 13 #x85 #x2028 #x2029)))

(defun regex-anchor-p (op flags units i)
  (let* ((size (length units)) (prev (and (plusp i) (aref units (1- i))))
         (next (and (< i size) (aref units i)))
         (multiline (logtest 2 flags))
         (crlf (and (eql prev 13) (eql next 10))))
    (case op
      (#\A (zerop i)) (#\z (= i size))
      (#\^ (or (and (zerop i) (or (not multiline) (< i size)))
               (and multiline (< i size) (not crlf) (regex-line-p prev))))
      ((#\$ #\Z) (or (= i size)
                     (and (not crlf) (regex-line-p next)
                          (or (and (eql op #\$) multiline) (= (1+ i) size)
                              (and (eql next 13) (= (+ i 2) size) (= (aref units (1+ i)) 10))))))
      ((#\b #\B) (let ((boundary (not (eql (not (regex-word-p prev)) (not (regex-word-p next))))))
                    (if (eql op #\b) boundary (not boundary)))))))

(defvar *regex-work-left* nil)

(defun regex-charge (position)
  (when (minusp (decf *regex-work-left*))
    (raise-clj :argument "Regular expression search exceeded its work limit"))
  position)

(defvar *regex-scan-units* nil)

(defun make-pattern-scanner (pattern full)
  ;; Short trees bound compiler and continuation depth. A repeated atom
  ;; consumes exactly one unit on admitted subjects. CL-PPCRE implements
  ;; greedy and constant repetition of such register-free leaves
  ;; with loops. A repeated group could recurse with the length of the input.
  (when (<= (text-length (clj-pattern-source pattern)) 64)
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
                                                      *regex-scan-units* pos)
                                  pos)
                                (when (< pos (length *regex-scan-units*))
                                  (let ((n (aref *regex-scan-units* pos)))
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

(defun regex-run (units start body captures full)
  ;; Only bounded lookahead nesting uses the Lisp control stack. Branches
  ;; share immutable work lists and capture histories until they diverge.
  (let ((pending (list (list body start captures))) (saved-branches 1))
    (loop while pending do
      (decf saved-branches)
      (destructuring-bind (todo i saved) (pop pending)
        (loop do
          (regex-charge i)
          (unless todo
            (when (or (not full) (= i (length units))) (return-from regex-run (values i saved)))
            (return))
          (let ((op (pop todo)))
            (case (first op)
              (:empty nil)
              (:sequence
               (when (cdr op)
                 (when (cddr op) (push (cons :sequence (cddr op)) todo))
                 (push (second op) todo)))
              ((:class :any)
               (multiple-value-bind (n width) (regex-scalar units i)
                 (unless (if (eq (first op) :class)
                             (regex-in-class-p n (second op) (third op) (fourth op))
                             (and n (or (logtest 4 (second op)) (not (regex-line-p n)))))
                   (return))
                 (incf i width)))
              (:anchor (unless (regex-anchor-p (second op) (third op) units i) (return)))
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
              ((:ahead :negative-ahead)
               (multiple-value-bind (end new-saved) (regex-run units i (second op) saved nil)
                 (if (eq :ahead (first op))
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
  (let ((units (text-units (require-text text))))
    ;; PPCRE positions are Lisp string indices. The unit matcher handles
    ;; supplementary characters and continuations inside surrogate pairs.
    (%matcher pattern units
              (and (stringp text) (notany (lambda (n) (<= #xd800 n #xdfff)) units) text))))

(defun regex-save-match (matcher start end spans)
  (setf (aref spans 0) (cons start end)
        (clj-matcher-spans matcher) spans
        (clj-matcher-next matcher) (if (= start end) (1+ end) end))
  t)

(defun regex-advance (matcher &optional full)
  (unless (clj-matcher-p matcher) (raise-clj :type "Expected a regular expression matcher"))
  (let* ((units (clj-matcher-units matcher)) (size (length units))
         (pattern (clj-matcher-pattern matcher))
         (*regex-work-left* (min 4000000 (+ 65536 (* 128 size)))))
    (setf (clj-matcher-spans matcher) nil)
    (when (> (clj-matcher-next matcher) size) (return-from regex-advance nil))
    (when (and (clj-matcher-scanner-text matcher) (<= size 4000000))
      ;; RE-MATCHES uses a fresh matcher and anchors the whole tree so that
      ;; PPCRE can backtrack from a short alternative to a full match.
      (let ((scanner (pattern-scanner pattern full))
            (*regex-scan-units* units))
        (when scanner
          (multiple-value-bind (start end starts ends)
              (cl-ppcre:scan scanner (clj-matcher-scanner-text matcher)
                             :start (clj-matcher-next matcher) :real-start-pos 0)
            (cond (start
                   (let ((spans (make-array (1+ (clj-pattern-groups pattern)) :initial-element nil)))
                     (loop for i below (clj-pattern-groups pattern) when (aref starts i) do
                       (setf (aref spans (1+ i)) (cons (aref starts i) (aref ends i))))
                     (return-from regex-advance (regex-save-match matcher start end spans))))
                  (t (setf (clj-matcher-next matcher) (1+ size)) (return-from regex-advance nil)))))))
    (loop for start = (clj-matcher-next matcher) then (+ start (nth-value 1 (regex-scalar units start)))
          while (<= start size) do
      (multiple-value-bind (end captures) (regex-run units start (clj-pattern-body pattern) nil full)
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
      (when span (text-from-units (subseq (clj-matcher-units matcher) (car span) (cdr span)))))))

(defun regex-groups (matcher)
  (unless (clj-matcher-p matcher) (raise-clj :type "Expected a regular expression matcher"))
  (let ((count (clj-pattern-groups (clj-matcher-pattern matcher))))
    (if (zerop count) (regex-group-at matcher 0)
        (vector-value (loop for n from 0 to count collect (regex-group-at matcher n))))))

(defun regex-seq-step (matcher)
  (when (regex-advance matcher)
    (let ((match (regex-groups matcher)))
      (sequence-node (lambda () match) (lambda () (regex-seq-step matcher))))))

(defcore "re-pattern" (1 1) (s) (compile-pattern s))
(defcore "re-matcher" (2 2) (p s) (regex-matcher p s))
(defcore "re-groups" (1 1) (m) (regex-groups m))
(defcore "re-matches" (2 2) (p s)
  (let ((m (regex-matcher p s))) (when (regex-advance m t) (regex-groups m))))
(defcore "re-find" (1 2) (pattern &optional (s nil supplied))
  (let ((m (if supplied (regex-matcher pattern s) pattern)))
    (when (regex-advance m) (regex-groups m))))
(defcore "re-seq" (2 2) (p s) (regex-seq-step (regex-matcher p s)))

(defun regex-split (text pattern limit)
  (let* ((m (regex-matcher pattern text)) (units (clj-matcher-units m))
         (limit (checked-int-argument limit)) (parts nil) (count 0) (end 0))
    (loop while (and (or (<= limit 0) (< (1+ count) limit)) (regex-advance m)) do
      (let ((span (aref (clj-matcher-spans m) 0)))
        ;; Java Pattern.split suppresses an initial zero-width delimiter.
        (unless (and (zerop (car span)) (zerop (cdr span)))
          (push (text-from-units (subseq units end (car span))) parts)
          (incf count)
          (setf end (cdr span)))))
    (push (text-from-units (subseq units end)) parts)
    (when (and (plusp count) (zerop limit))
      (loop while (and parts (equal (first parts) "")) do (pop parts)))
    (vector-value (nreverse parts))))

(defun regex-copy-units (buffer units start end)
  (loop for i from start below end do (vector-push-extend (aref units i) buffer)))

(defun replace-literal-text (text match replacement)
  (let* ((units (text-units text)) (needle (text-units match)) (n (length needle))
         (rep (text-units replacement)) (buf (make-array 16 :adjustable t :fill-pointer 0))
         (end 0))
    (loop for i = (if (zerop n) end (search needle units :start2 end)) while i do
      (regex-copy-units buf units end i)
      (regex-copy-units buf rep 0 (length rep))
      (setf end (+ i n))
      (when (zerop n)
        (when (= end (length units)) (return))
        (vector-push-extend (aref units end) buf)
        (incf end)))
    (regex-copy-units buf units end (length units))
    (text-from-units buf)))

(defun regex-expand-replacement (buf m rep)
  (let ((limit (length rep)) (count (clj-pattern-groups (clj-matcher-pattern m))))
    (loop for i from 0 below limit for n = (aref rep i) do
      (case n
        (92 (incf i)
            (when (>= i limit) (raise-clj :argument "Unterminated replacement escape"))
            (vector-push-extend (aref rep i) buf))
        (36 (incf i)
            (unless (and (< i limit) (<= 48 (aref rep i) 57))
              (raise-clj :argument "Expected a capture group number after '$'"))
            (let ((g (- (aref rep i) 48)))
              (when (> g count) (raise-clj :argument "No capture group ~D" g))
              (loop while (< (1+ i) limit) do
                (let* ((digit (- (aref rep (1+ i)) 48)) (new (+ (* g 10) digit)))
                  (unless (and (<= 0 digit 9) (<= new count)) (return))
                  (incf i)
                  (setf g new)))
              (let ((span (aref (clj-matcher-spans m) g)))
                (when span (regex-copy-units buf (clj-matcher-units m) (car span) (cdr span))))))
        (t (vector-push-extend n buf))))))

(defun regex-replace (receiver match replacement)
  (let ((text (receiver-text receiver)))
    (cond ((clj-character-p match)
           (unless (clj-character-p replacement) (raise-clj :type "Expected a replacement character"))
           (replace-literal-text text (scalar-text-value match) (scalar-text-value replacement)))
          ((clj-string-p match) (replace-literal-text text match (require-text replacement)))
          ((clj-pattern-p match)
           (let* ((m (regex-matcher match text)) (units (clj-matcher-units m))
                  (rep (and (clj-string-p replacement) (text-units replacement)))
                  (buf (make-array 16 :adjustable t :fill-pointer 0)) (end 0))
             (loop while (regex-advance m) do
               (let ((span (aref (clj-matcher-spans m) 0)))
                 (regex-copy-units buf units end (car span))
                 (if rep (regex-expand-replacement buf m rep)
                     (append-text-units (require-text (invoke-value-1 replacement (regex-groups m))) buf))
                 (setf end (cdr span))))
             (regex-copy-units buf units end (length units))
             (text-from-units buf)))
          (t (raise-clj :type "Expected a string, character or regular expression pattern")))))

(define-string-var "split" (2 3) (text pattern &optional (limit 0)) (regex-split text pattern limit))
(define-string-var "replace" (3 3) (text match replacement) (regex-replace text match replacement))
(define-string-var "re-quote-replacement" (1 1) (s)
  (let ((buf (make-array 16 :adjustable t :fill-pointer 0)))
    (loop for n across (text-units (require-text s)) do
      (when (member n '(36 92)) (vector-push-extend 92 buf))
      (vector-push-extend n buf))
    (text-from-units buf)))

(defun print-regex (pattern stream)
  (write-string "#\"" stream)
  (let ((units (text-units (clj-pattern-source pattern))) (i 0) (escaped nil))
    (loop while (< i (length units)) do
      (multiple-value-bind (n width) (regex-scalar units i)
        (cond ((<= #xd800 n #xdfff) (format stream "\\u~4,'0X" n))
              (t (when (and (= n 34) (not escaped)) (write-char #\\ stream))
                 (write-char (code-char n) stream)))
        (setf escaped (and (not escaped) (= n 92)))
        (incf i width))))
  (write-char #\" stream))
