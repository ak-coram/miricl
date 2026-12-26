;;;; A cursor can be inside an incomplete form. Keep source spelling and
;;;; spans without invoking readers, interning symbols or constructing data.
(in-package #:miricl-lsp)

(defparameter *clojure* #+miricl-clj-lsp-build t #-miricl-clj-lsp-build nil)

;; The serialized dispatcher transfers ownership of unchanged syntax
;; regions to the new snapshot after committing all edits. Their nodes
;; share a displacement cell so moving a region takes constant time.
#+miricl-clj-lsp-build
(defstruct region start end count forms comments displacement ignores invalid lint)

(defstruct node begin finish kind text children metadata incomplete
  #+miricl-clj-lsp-build displacement
  #+miricl-clj-lsp-build lint-ignore)

(defun node-start (node)
  #+miricl-clj-lsp-build (+ (node-begin node) (or (car (node-displacement node)) 0))
  #-miricl-clj-lsp-build (node-begin node))

(defun node-end (node)
  #+miricl-clj-lsp-build (+ (node-finish node) (or (car (node-displacement node)) 0))
  #-miricl-clj-lsp-build (node-finish node))

(defun atom-text (node)
  (when (and node (eq (node-kind node) :atom)) (node-text node)))

(defun parts (node)
  (when node (node-children node)))

#+miricl-clj-lsp-build
(defun ignored-linters (discard)
  (cond ((equal (atom-text discard) ":clj-kondo/ignore") t)
        ((and discard (eq (node-kind discard) :map))
         (loop for (key value) on (parts discard) by #'cddr
               when (and value (equal (atom-text key) ":clj-kondo/ignore"))
                 return (cond ((equal (atom-text value) "true") t)
                              ((eq (node-kind value) :vector)
                               (loop for item in (parts value) for name = (atom-text item)
                                     when (and name (eql (char name 0) #\:))
                                       collect (subseq name 1))))))))

(defun operator-name (node)
  (let ((op (and node (eq (node-kind node) :list) (atom-text (first (parts node))))))
    (when (and op (< (length op) 1024))
      (if *clojure*
          (if (eql 0 (search "clojure.core/" op)) (subseq op 13) op)
          (let ((name (string-downcase op)))
            (cond ((eql 0 (search "cl:" name)) (subseq name 3))
                  ((eql 0 (search "common-lisp:" name)) (subseq name 12))
                  (t name)))))))

(defun feature-selected-p (form)
  ;; Feature expressions are a tiny grammar. Even feature names are
  ;; compared as strings, without constructing keyword symbols.
  (let ((name (atom-text form)) (args (rest (parts form))))
    (if name
        (let ((key (string-left-trim ":" name)))
          (loop for tail = *features* then (cdr tail)
                repeat 1024 while (consp tail)
                thereis (and (symbolp (car tail)) (string-equal key (symbol-name (car tail))))))
        (let ((op (string-left-trim ":" (or (operator-name form) ""))))
          (cond ((equal op "or") (some #'feature-selected-p args))
                ((equal op "and") (every #'feature-selected-p args))
                ((equal op "not") (and args (not (cdr args)) (not (feature-selected-p (car args))))))))))

;; One classifier for the two grammars. Non-ASCII characters can
;; occur in tokens. The syntax punctuation is entirely ASCII.
(defparameter *scan-classes*
  (let ((table (make-array 128 :initial-element nil)))
    (loop for c across (if *clojure* "()[]{}\";@~^`\\" "();\"',`")
          do (setf (aref table (char-code c)) :delimiter))
    (dolist (c '(#\Space #\Tab #\Newline #\Return #\Page))
      (setf (aref table (char-code c)) :space))
    (when *clojure* (setf (aref table (char-code #\,)) :space))
    table))

(defun scan-document (doc)
  (declare (optimize (speed 3) (space 1)))
  (let* ((text (document-text doc)) (size (length text)) (pos 0)
         (openers (if *clojure* "([{" "(")) (closers (if *clojure* ")]}" ")"))
         (classes *scan-classes*)
         (forms nil) (remaining 262144) (issues 64)
         #+miricl-clj-lsp-build (base (shiftf (document-reuse doc) nil))
         #+miricl-clj-lsp-build (reuse (fourth base))
         #+miricl-clj-lsp-build (origin (list 0))
         #+miricl-clj-lsp-build (ignores nil)
         #+miricl-clj-lsp-build (invalid nil)
         #+miricl-clj-lsp-build (saved 0)
         #+miricl-clj-lsp-build (budget remaining)
         #+miricl-clj-lsp-build (regions nil))
    (labels
        (#+miricl-clj-lsp-build
         (finish-region ()
           (when (> pos saved)
             (push (make-region :start saved :end pos :count (- budget remaining)
                                :forms (nreverse forms) :displacement origin
                                :ignores ignores :invalid invalid
                                :comments (shiftf (document-comments doc) nil))
                   regions)
             (setf saved pos budget remaining forms nil origin (list 0) ignores nil invalid nil)))
         #+miricl-clj-lsp-build
         (reuse-region ()
           ;; Start only at a real scanner boundary in both versions.
           ;; A token at an edit boundary may absorb the inserted text,
           ;; so the prefix must include its following delimiter too.
           (loop while reuse for region = (first reuse)
                 for delta = (cond ((< (region-end region) (first base)) 0)
                                   ((>= (region-start region) (- (third base) (second base)))
                                    (- size (third base))))
                 for start = (when delta (+ delta (region-start region))) do
             (when (and start (> start pos)) (return))
             (pop reuse)
             (when (and (eql start pos) (<= (region-count region) remaining))
               (finish-region)
               (incf (car (region-displacement region)) delta)
               (incf (region-start region) delta)
               (incf (region-end region) delta)
               (decf remaining (region-count region))
               (push region regions)
               (setf pos (region-end region) saved pos budget remaining))))
         (peek () (when (< pos size) (char text pos)))
         (take () (when (< pos size) (prog1 (char text pos) (incf pos))))
         (next-p (c) (and (< (1+ pos) size) (char= (char text (1+ pos)) c)))
         (issue (start message)
           #+miricl-clj-lsp-build (setf invalid t)
           (when (plusp issues)
             (decf issues)
             (push (list start (min size (1+ start)) message) (document-problems doc))))
         (classify (c)
           (let ((code (char-code c)))
             (and (< code 128) (aref classes code))))
         (delimiter-p (c) (classify c))
         (make (start kind &key children incomplete)
           (when (minusp (decf remaining))
             (issue start "Too many forms to analyze")
             (throw 'limit nil))
           ;; Keep long literals in the document once. Their boundaries
           ;; still participate in navigation and delimiter recovery.
           (when (or (and (eq kind :atom) (> (- pos start) 1024))
                     (and (eq kind :string) (> (- pos start) 8192)))
             (setf kind :opaque))
           (make-node :kind kind :begin start :finish pos :children children
                      #+miricl-clj-lsp-build :displacement #+miricl-clj-lsp-build origin
                      :text (when (member kind '(:atom :string)) (subseq text start pos))
                      :incomplete incomplete))
         (skip (start &optional incomplete)
           (push (make start :comment :incomplete incomplete) (document-comments doc))
           nil)
         (block-comment (start)
           (incf pos 2)
           (loop with level = 1 while (and (plusp level) (< pos size)) do
             (cond ((and (eql (peek) #\#) (next-p #\|)) (incf level) (incf pos 2))
                   ((and (eql (peek) #\|) (next-p #\#)) (decf level) (incf pos 2))
                   (t (incf pos)))
             finally (when (plusp level) (issue start "Unterminated block comment"))
                     (skip start (plusp level))))
         (trivia ()
           (loop for c = (peek) while c do
             (cond ((eq (classify c) :space)
                    (setf pos (loop for i from (1+ pos) below size
                                    unless (eq (classify (char text i)) :space) return i
                                    finally (return size))))
                   ((or (char= c #\;) (and (char= c #\#) (next-p #\!) (or *clojure* (zerop pos))))
                    (let ((start pos))
                      (loop while (and (< pos size) (not (member (peek) '(#\Return #\Newline))))
                            do (incf pos))
                      (skip start t)))
                   ((and (not *clojure*) (char= c #\#) (next-p #\|)) (block-comment pos))
                   (t (return)))))
         (token (start &optional (kind :atom))
           ;; Backslash and vertical bars in CL symbols quote delimiters too.
           (if *clojure*
               (let ((end (loop for i from pos below size
                                when (classify (char text i)) return i
                                finally (return size))))
                 (setf pos end)
                 (make start kind))
               (let ((bars nil))
                 (loop for c = (peek) while c do
                   (cond ((char= c #\\)
                          (incf pos)
                          (unless (take) (issue start "Missing escaped character")))
                         ((char= c #\|)
                          (setf bars (not bars)) (incf pos))
                         ((and (not bars) (delimiter-p c)) (return))
                         (t (incf pos))))
                 (when bars (issue start "Unterminated escaped symbol"))
                 (make start kind :incomplete bars))))
         (literal (start kind)
           (loop for c = (take) do
             (cond ((not c) (issue start "Unterminated string")
                            (return (make start kind :incomplete t)))
                   ((char= c #\\)
                    (let ((escape (take)))
                      (when (and *clojure* escape (eq kind :string))
                        (cond ((char= escape #\u)
                               (unless (and (<= (+ pos 4) size)
                                            (loop for i from pos below (+ pos 4)
                                                  always (digit-char-p (char text i) 16)))
                                 (issue (1- pos) "Expected four hexadecimal digits")))
                              ((not (find escape "ntrbf\"\\"))
                               (issue (1- pos) "Unsupported string escape"))))))
                   ((char= c #\") (return (make start kind))))))
         (character-token (start)
           (let ((c (take)))
             (cond ((not c) (issue start "Missing character literal"))
                   ((not (delimiter-p c))
                    (loop while (and (< pos size) (not (delimiter-p (peek)))) do (incf pos)))))
           (make start :opaque))
         (collection (start kind close depth)
           (let ((children nil) (closed nil))
             (loop do
               (trivia)
               (cond ((not (peek)) (issue start (format nil "Missing closing ~C" close)) (return))
                     ((find (peek) closers)
                      (unless (char= (peek) close) (issue pos (format nil "Expected closing ~C" close)))
                      (setf closed (char= (take) close)) (return))
                     (t (let ((node (one depth)))
                          (when node
                            (if (eq (node-kind node) :splice)
                                (dolist (item (parts node)) (push item children))
                                (push node children)))))))
             (when (and closed (eq kind :map) (oddp (length children)))
               (issue (node-start (first children)) "Map key has no value"))
             (make start kind :children (nreverse children) :incomplete (not closed))))
         (required (start depth)
           (loop do
             (trivia)
             (when (or (not (peek)) (find (peek) closers))
               (issue start "Expected a form")
               (return nil))
             (let ((form (one depth))) (when form (return form)))))
         (prefix (start depth kind)
           (let ((body (required start depth)))
             (make start kind :children (when body (list body)) :incomplete (not body))))
         (metadata (start depth)
           (let ((meta (required start depth)) (target (required start depth)))
             (when (and target meta) (push meta (node-metadata target)))
             target))
         (conditional (start depth)
           (let* ((splice (and (eql (peek) #\@) (take)))
                  (branches (required start depth)) (selected nil))
             (unless (and branches (eq (node-kind branches) :list) (evenp (length (parts branches))))
               (issue start "Expected feature and form pairs"))
             (loop for (key form) on (parts branches) by #'cddr while form do
               (if (and (not selected) (member (atom-text key) '(":miriclj" ":default") :test #'equal))
                   (setf selected form)
                   (push (make-node :kind :comment :begin (node-start form) :finish (node-end form)
                                    #+miricl-clj-lsp-build :displacement #+miricl-clj-lsp-build origin)
                         (document-comments doc))))
             (if splice (make start :splice :children (parts selected)) selected)))
         (dispatch (start depth)
           (unless *clojure*
             (loop while (and (peek) (digit-char-p (peek))) do (incf pos)))
           (let ((c (take)))
             (cond ((not c) (issue start "Missing dispatch character") nil)
                   ((char= c #\') (prefix start depth :function))
                   ((char= c #\() (collection start (if *clojure* :list :vector) #\) depth))
                   (*clojure*
                    (case c
                      (#\{ (collection start :set #\} depth))
                      (#\_
                       (let* ((discard (required start depth))
                              #+miricl-clj-lsp-build (rules (ignored-linters discard)))
                         (skip start)
                         #+miricl-clj-lsp-build
                         (when rules
                           (trivia)
                           (when (and (peek) (not (find (peek) closers)))
                             (let ((target (required start depth)))
                               (when target
                                 (push (cons target rules) ignores)
                                 (when (eq rules t) (setf (node-lint-ignore target) t)))
                               target)))))
                      (#\? (conditional start depth))
                      (#\^ (metadata start depth))
                      (#\" (literal start :opaque))
                      (#\# (token start :opaque))
                      (t (token start :opaque) (prefix start depth :opaque))))
                   ((char= c #\\) (character-token start))
                   ((find c "+-")
                    (let* ((test (required start depth)) (body (required start depth))
                           (selected (feature-selected-p test)))
                      (if (if (char= c #\+) selected (not selected)) body (skip start))))
                   ((char= c #\:) (token start))
                   ((find c "#*bBoOxXrR") (token start :opaque))
                   (t (prefix start depth :opaque)))))
         (one (level)
           (when (>= level 96)
             (issue pos "Form is nested too deeply")
             (throw 'limit nil))
           (let* ((depth (1+ level)) (start pos) (c (take)) (opener (position c openers)))
             (cond (opener (collection start (nth opener '(:list :vector :map)) (char closers opener) depth))
                   ((char= c #\") (literal start :string))
                   ((char= c #\#) (dispatch start depth))
                   ((or (char= c #\') (char= c (code-char 96))) (prefix start depth :quoted))
                   ((and *clojure* (char= c #\^)) (metadata start depth))
                   ((and *clojure* (char= c #\\)) (character-token start))
                   ((if *clojure* (find c "@~") (char= c #\,))
                    (when (eql (peek) #\@) (take))
                    (prefix start depth :prefix))
                   (t (decf pos) (token start))))))
      (catch 'limit
        (loop do
          #+miricl-clj-lsp-build
          (progn
            (when (>= (- pos saved) 1024) (finish-region))
            (when reuse (reuse-region)))
          (trivia)
          (unless (peek) (return))
          (if (find (peek) closers)
              (progn (issue pos "Unexpected closing delimiter") (incf pos))
              (let ((form (one 0))) (when form (push form forms))))))
      #+miricl-clj-lsp-build (finish-region))
    #+miricl-clj-lsp-build
    (progn
      (setf regions (nreverse regions)
            (document-forms doc) (loop for r in regions append (region-forms r))
            (document-comments doc) (loop for r in (reverse regions) append (region-comments r)))
      ;; A malformed form need not evict other complete regions while
      ;; the user is in the middle of typing.
      (setf (document-regions doc) (delete-if #'region-invalid regions)))
    #-miricl-clj-lsp-build (setf (document-forms doc) (nreverse forms))
    (setf (document-problems doc) (nreverse (document-problems doc)))))

(defun at-point-p (node point)
  (and (<= (node-start node) point)
       (or (< point (node-end node))
           (and (= point (node-end node))
                (or (node-incomplete node) (member (node-kind node) '(:atom :function :prefix)))))))

(defun path-at (doc point)
  ;; Quoted data and discarded forms must never become enclosing calls.
  (let ((comment (find-if (lambda (item) (at-point-p item point)) (document-comments doc)))
        (path nil))
    (when comment (return-from path-at (list comment)))
    (loop with items = (document-forms doc)
          for node = (find-if (lambda (item) (at-point-p item point)) items)
          while node do
            (push node path)
            (when (member (node-kind node) '(:quoted :opaque)) (return))
            (setf items (parts node))
            (when (and items (> point (node-end (first items)))
                       (or (equal (operator-name node) "quote")
                           (and *clojure* (equal (operator-name node) "comment"))))
              (push (make-node :kind :quoted :begin (node-end (first items)) :finish (node-end node)) path)
              (return)))
    path))

(defun reference-at (path)
  ;; In CL, a place operator and a SETF function designator refer to the
  ;; writer. An ordinary call with the same spelling names the reader.
  (let* ((site (first path)) (parent (second path)) (outer (third path))
         (name (atom-text site)) (op (operator-name parent)) (enclosing (operator-name outer))
         (head (and parent (eq :list (node-kind parent)) (eq site (first (parts parent)))))
         (second (and parent (eq site (second (parts parent))))))
    (cond ((or (not name) *clojure* (> (length name) 1024)) (values name head))
          ((or (and head (member enclosing '("setf" "psetf") :test #'equal)
                    (loop for pairs on (rest (parts outer)) by #'cddr thereis (eq parent (first pairs))))
               (and second (equal op "setf") outer
                    (or (eq :function (node-kind outer))
                        (and (eq parent (second (parts outer)))
                             (member enclosing '("function" "defun" "defgeneric" "defmethod"
                                                 "define-compiler-macro") :test #'equal)))))
           (values (concatenate 'string "(setf " name ")") t))
          (t (values name (or head (and parent (eq :function (node-kind parent)))
                              (and second (or (equal op "function")
                                              (member (definition-kind op) '(:function :method :macro))))))))))

(defun context-at (doc point)
  (loop for (start . context) in (document-contexts doc) when (<= start point) return context))

(defun unquote-node (node)
  (if (and node (eq (node-kind node) :quoted)) (first (parts node)) node))

(defun source-string (node)
  (when (and node (eq (node-kind node) :string) (not (node-incomplete node)))
    (let ((text (node-text node)))
      (with-output-to-string (out)
        (loop for i from 1 below (min (1- (length text)) 8192) for c = (char text i) do
          (when (char= c #\\)
            (setf c (char text (incf i)))
            (when *clojure*
              (setf c (case c (#\n #\Newline) (#\r #\Return) (#\t #\Tab) (t c)))))
          (write-char c out))))))

(defun package-designator (node context)
  (let* ((site (unquote-node node)) (text (atom-text site)))
    (or (source-string site)
        (when text
          (nth-value 1 (resolve-name context (if (eql 0 (search "#:" text)) (subseq text 2) text)))))))

(defun canonical-package (name)
  (let* ((*package* (symbol-package 'resolve-name))
         (package (find-package name)))
    (if package (package-name package) name)))

(defun source-external-p (doc owner canonical-name)
  ;; SETF functions use the visibility of the underlying symbol.
  (let* ((exports (document-exports doc)) (names (and exports (gethash owner exports))))
    #-miricl-clj-lsp-build
    (when (and names (setter-spelling-p canonical-name))
      (setf canonical-name (subseq canonical-name 6 (1- (length canonical-name)))))
    (and names (gethash canonical-name names))))

#-miricl-clj-lsp-build
(defun quoted-literal (doc node)
  (cond ((and node (eq (node-kind node) :quoted)
              (char= (char (document-text doc) (node-start node)) #\'))
         (first (parts node)))
        ((and (equal (operator-name node) "quote") (not (cddr (parts node)))) (second (parts node)))))

(defun import-names (specs context budget)
  (let ((aliases (context-aliases context)) (refers (context-refers context)))
    (dolist (spec specs)
      (unless (plusp budget) (return))
      (let* ((items (parts (unquote-node spec))) (head (first items)))
        (if *clojure*
            (let ((owner (or (atom-text head)
                             #+miricl-clj-lsp-build
                             (let ((module (source-string head)))
                               (when (and module (< 0 (length module) 1024))
                                 ;; Compute a key only. No module is loaded.
                                 (miriclj::module-owner module))))))
              (when (and owner (< (length owner) 1024))
                (loop for (key value) on (cdr items) by #'cddr while (and value (plusp budget)) do
                  (cond ((and (member (atom-text key) '(":as" ":as-alias") :test #'equal) (atom-text value))
                         (decf budget 64)
                         (push (cons (atom-text value) owner) aliases))
                        ((and (equal (atom-text key) ":default") (atom-text value))
                         (decf budget (+ 64 (length owner)))
                         (push (cons (atom-text value) (concatenate 'string owner "/default")) refers))
                        ((equal (atom-text key) ":refer")
                         (loop for site in (parts value) for name = (atom-text site)
                               while (plusp budget) when name do
                                 (decf budget (+ 64 (length owner) (length name)))
                                 (push (cons name (concatenate 'string owner "/" name)) refers)))))))
            (let ((alias (package-designator head context))
                  (owner (package-designator (second items) context)))
              (when (and owner alias)
                (decf budget 64)
                (push (cons alias (canonical-package owner)) aliases))))))
    (values (make-context :namespace (context-namespace context) :aliases aliases :refers refers)
            budget)))

(defun private-option-p (meta)
  (or (equal (atom-text meta) ":private")
      (and (eq (node-kind meta) :map)
           (loop for (key value) on (parts meta) by #'cddr while value
                 thereis (and (equal (atom-text key) ":private")
                              (not (member (atom-text value) '("false" "nil") :test #'equal)))))))

(defun definition-kind (op)
  (if *clojure*
      (cond ((member op '("defn" "defn-" "defmulti") :test #'equal) :function)
            ((equal op "defmacro") :macro)
            ((equal op "defmethod") :method)
            ((member op '("def" "defonce") :test #'equal) :variable)
            ((member op '("deftype" "defrecord" "defprotocol") :test #'equal) :class)
            ((equal op "ns") :namespace))
      (cond ((member op '("defun" "defgeneric") :test #'equal) :function)
            ((member op '("defmacro" "define-compiler-macro" "define-modify-macro") :test #'equal) :macro)
            ((equal op "defmethod") :method)
            ((member op '("defvar" "defparameter" "define-symbol-macro") :test #'equal) :variable)
            ((equal op "defconstant") :constant)
            ((member op '("defclass" "deftype" "defstruct" "define-condition") :test #'equal) :class)
            ((equal op "defpackage") :namespace))))

(defun parameter-forms (tail)
  ;; A Clojure function can have one vector or one list per arity. CL
  ;; methods have zero or more qualifiers before the lambda list.
  (if *clojure*
      (cond ((and tail (eq (node-kind (car tail)) :vector)) (list (car tail)))
            (t (loop for arm in tail for params = (first (parts arm))
                     when (and (eq :list (node-kind arm)) params (eq :vector (node-kind params)))
                       collect params)))
      (let ((params (find :list tail :key #'node-kind)))
        (when params (list params)))))

(defun signature-strings (doc params)
  (loop for node in params repeat 32
        when (<= (- (node-end node) (node-start node)) 2048)
          collect (subseq (document-text doc) (node-start node) (node-end node))))

(defun definition (doc context form op kind)
  (let* ((args (rest (parts form))) (target (first args)) (tail (rest args))
         (setter (and (not *clojure*) (equal (operator-name target) "setf")))
         (site (cond (setter (second (parts target)))
                     ((and (equal op "defstruct") (parts target)) (first (parts target)))
                     (t target)))
         (name (if (and (not *clojure*) (eq kind :namespace))
                   (package-designator site context)
                   (atom-text site))))
    (when (and name (< 0 (length name) 1024))
      (let ((private nil) (docstring nil) (params nil))
        (cond (*clojure*
               (when (and (rest tail) (eq :string (node-kind (first tail))))
                 (setf docstring (source-string (pop tail))))
               (setf private (or (equal op "defn-") (some #'private-option-p (node-metadata site))))
               (when (and (rest tail) (eq (node-kind (first tail)) :map))
                 (setf private (or (private-option-p (pop tail)) private)))
               (when (eq kind :method) (pop tail)))
              ((member kind '(:variable :constant)) (setf docstring (source-string (second tail))))
              ((or (member kind '(:class :namespace)) (equal op "defgeneric"))
               (let ((option (find ":documentation" tail :key #'operator-name :test #'equal)))
                 (setf docstring (source-string (second (parts option)))))))
        (when (member kind '(:function :method :macro))
          (setf params (parameter-forms tail))
          (unless (or *clojure* docstring)
            (let ((body (rest (member (first params) tail))))
              (when (rest body) (setf docstring (source-string (first body)))))))
        (multiple-value-bind (owner canonical prefix)
            (unless (eq kind :namespace) (resolve-name context name))
          (declare (ignore canonical))
          (when owner (setf name (subseq name (length prefix))))
          (unless (find-if-not (lambda (c) (member c '(#\Space #\Tab #\Page #\Return #\Linefeed))) name)
            (return-from definition nil))
          (when setter (setf name (concatenate 'string "(setf " name ")")))
          (make-binding :document doc :site site :form form :owner (or owner (context-namespace context))
                        :name name :kind kind :params (signature-strings doc params) :doc docstring
                        :private private))))))

(defun analyze-document (doc)
  (scan-document doc)
  (let ((context (make-context :namespace (if *clojure* "user" (canonical-package "CL-USER"))))
        (namespaces (make-hash-table :test 'equal))
        ;; A single long namespace can expand to many qualified names.
        ;; Charge their retained lengths across all contexts of this file.
        (budget 65536)
        #-miricl-clj-lsp-build (exports-left 4096)
        (definitions nil) (remaining 4096))
    (push (cons 0 context) (document-contexts doc))
    (labels ((imports (items base)
               (multiple-value-bind (next left) (import-names items base budget)
                 (setf budget left)
                 next))
             #-miricl-clj-lsp-build
             (record-exports (owner sites &optional symbols-only)
               (when (and owner sites (< 0 (length owner) 1024) (plusp exports-left))
                 (let* ((table (or (document-exports doc)
                                   (setf (document-exports doc) (make-hash-table :test 'equal))))
                        (key (canonical-package owner))
                        (names (or (gethash key table)
                                   (setf (gethash key table) (make-hash-table :test 'equal)))))
                   (dolist (site sites)
                     (unless (plusp exports-left) (return))
                     (decf exports-left)
                     (let ((name (and (or (atom-text site) (and (not symbols-only) (eq :string (node-kind site))))
                                      (package-designator site context))))
                       (when (and name (< 0 (length name) 1024)) (setf (gethash name names) t)))))))
             (switch (start next)
               (setf context next
                     (gethash (context-namespace next) namespaces) next)
               (push (cons start context) (document-contexts doc)))
             (walk (form)
               (let* ((op (operator-name form)) (kind (definition-kind op))
                      (args (rest (parts form))) (site (first args)))
                 (cond
                   ((equal op (if *clojure* "do" "progn")) (mapc #'walk args))
                   ((and (not *clojure*) (equal op "eval-when")) (mapc #'walk (rest args)))
                   ((equal op (if *clojure* "in-ns" "in-package"))
                    (let ((name (if *clojure* (atom-text (unquote-node site)) (package-designator site context))))
                      (when (and name (< 0 (length name) 1024))
                        (unless *clojure* (setf name (canonical-package name)))
                        (switch (node-end form) (or (gethash name namespaces) (make-context :namespace name))))))
                   ((and *clojure* (equal op "require"))
                    (switch (node-end form) (imports args context)))
                   #-miricl-clj-lsp-build
                   ((and (equal op "export") (not (cddr args)))
                    ;; EXPORT evaluates both arguments. Only accept literal
                    ;; names, never variable references or computed forms.
                    (let* ((symbols (quoted-literal doc site)) (package (second args))
                           (owner (cond ((not package) (context-namespace context))
                                        ((or (eq (node-kind package) :string)
                                             (eql 0 (position #\: (atom-text package))))
                                         (package-designator package context))
                                        (t (package-designator (quoted-literal doc package) context)))))
                      (when symbols
                        (record-exports owner (if (eq (node-kind symbols) :list)
                                                  (parts symbols) (list symbols)) t))))
                   ((and kind (plusp remaining))
                    (let ((binding (definition doc context form op kind)))
                      (when binding
                        (decf remaining)
                        (when (eq kind :namespace)
                          (let* ((name (binding-name binding))
                                 (next (make-context :namespace name)))
                            (dolist (clause (rest args))
                              #-miricl-clj-lsp-build
                              (when (equal (operator-name clause) ":export")
                                (record-exports name (rest (parts clause))))
                              (when (equal (operator-name clause) (if *clojure* ":require" ":local-nicknames"))
                                (setf next (imports (rest (parts clause)) next))))
                            (setf (gethash name namespaces) next (binding-owner binding) name)
                            ;; NS changes the current namespace. DEFPACKAGE
                            ;; only declares a package for a later IN-PACKAGE.
                            (when *clojure* (switch (node-start form) next))))
                        (push binding definitions))))))))
      (mapc #'walk (document-forms doc)))
    (setf (document-definitions doc) (nreverse definitions))
    #+miricl-clj-lsp-build
    (setf (document-provides doc)
          (loop for item in (document-definitions doc) when (eq :namespace (binding-kind item))
                  collect (binding-name item))))
  doc)

#+miricl-clj-lsp-build
(defun ensure-analyzed (doc)
  ;; Changes only have to synchronize text and positions. The first
  ;; query for a version (including a push) builds its syntax and index.
  (when (and (document-text doc) (null (document-contexts doc)))
    (analyze-document doc)))

#+miricl-clj-lsp-build
(defun destructuring-names (pattern add)
  (labels ((walk (node)
             (when node
               (case (node-kind node)
                 (:atom (funcall add node))
                 (:vector (mapc #'walk (parts node)))
                 (:map
                  (loop for (key value) on (parts node) by #'cddr
                        for name = (atom-text key)
                        for option = (and name (eql (char name 0) #\:)
                                          (subseq name (1+ (or (position #\/ name) 0))))
                        while value
                        do (cond ((member option '("keys" "syms" "strs") :test #'equal)
                                  (dolist (item (parts value))
                                    (let ((text (atom-text item)))
                                      (when text
                                        (funcall add item (subseq text (1+ (or (position #\/ text)
                                                                               (position #\: text) -1))))))))
                                 ((equal option "as") (walk value))
                                 ((not option) (walk key)))))))))
    (walk pattern)))

#+miricl-clj-lsp-build
(defun collect-locals (op args point path add)
  (labels ((bind (node) (destructuring-names node add))
           (function-body (tail)
             (let* ((branch (find-if (lambda (item) (and (eq (node-kind item) :list) (member item path))) tail))
                    (args (or (find :vector tail :key #'node-kind) (first (parts branch)))))
               (when (and args (< (node-end args) point)) (bind args))))
           (pairs (list)
             (loop for (pattern init) on list by #'cddr while init do
               (cond ((equal (atom-text pattern) ":let") (pairs (parts init)))
                     ((or (equal op "letfn*") (< (node-end init) point)) (bind pattern))))))
    (let ((first (first args)) (second (second args)))
      (cond ((member op '("let" "let*" "loop" "loop*" "when-let" "when-some" "if-let" "if-some"
                          "when-first" "with-open" "dotimes" "for" "doseq" "letfn*") :test #'equal)
             (unless (and (member op '("if-let" "if-some") :test #'equal)
                          second (> point (node-end second)))
               (pairs (parts first))))
            ((member op '("fn" "fn*" "bound-fn" "defn" "defn-" "defmacro" "defmethod") :test #'equal)
             (when (and (atom-text first) (member op '("fn" "fn*") :test #'equal)) (bind first))
             (function-body (if (equal op "defmethod") (cddr args) args)))
            ((equal op "letfn")
             (dolist (spec (parts first))
               (let ((tail (rest (parts spec))))
                 (funcall add (first (parts spec)) nil :function (parameter-forms tail))
                 (when (member spec path) (function-body tail)))))
            ((and second (> point (node-end second)) (member op '("as->" "catch" "handle" "restart") :test #'equal))
             (bind second))
            ((and first (> point (node-end first)) (equal op "this-as")) (bind first))))))

#-miricl-clj-lsp-build
(defun collect-locals (op args point path add)
  (labels ((parameters (list)
             (let ((mode nil))
               (dolist (item (parts list))
                 (let ((name (atom-text item)) (parts (parts item)))
                   (cond ((and name (eql (char name 0) #\&)) (setf mode (string-downcase name)))
                         (name (funcall add item))
                         ((or mode (equal op "defmethod"))
                          (let ((target (first parts)))
                            (cond ((and (equal mode "&key") (parts target))
                                   (funcall add (second (parts target))))
                                  ((parts target) (parameters target))
                                  (t (funcall add target))))
                          (when (member mode '("&optional" "&key") :test #'equal)
                            (funcall add (third parts))))
                         (t (parameters item)))))))
           (body (list) (when (and list (>= point (node-end list))) (parameters list))))
    (let ((first (first args)) (second (second args)))
      (cond ((member op '("let" "let*" "symbol-macrolet" "do" "do*") :test #'equal)
             (dolist (entry (parts first))
               (when (or (>= point (node-end first))
                         (and (member op '("let*" "do*") :test #'equal) (> point (node-end entry))))
                 (funcall add (or (first (parts entry)) entry)))))
            ((member op '("flet" "labels" "macrolet") :test #'equal)
             (dolist (spec (parts first))
               (let ((name (first (parts spec))) (params (second (parts spec))))
                 (when (or (equal op "labels") (>= point (node-end first)))
                   (funcall add name nil (if (equal op "macrolet") :macro :function) (when params (list params))))
                 (when (member spec path) (body params)))))
            ((member op '("defun" "defmacro" "defmethod" "deftype" "define-compiler-macro") :test #'equal)
             (body (first (parameter-forms (rest args)))))
            ((equal op "lambda") (body first))
            ((and second (member op '("multiple-value-bind" "destructuring-bind") :test #'equal)
                  (> point (node-end second)))
             (body first))
            ((and first (member op '("dolist" "dotimes" "with-open-file" "with-open-stream"
                                    "with-input-from-string" "with-output-to-string") :test #'equal)
                  (>= point (node-end first)))
             (funcall add (first (parts first))))))))

(defun local-bindings (doc point path)
  ;; Walking towards the cursor leaves the innermost and most recently
  ;; introduced names first. Bindings never outlive this query.
  (let ((owner (context-namespace (context-at doc point))) (result nil) (remaining 1024))
    (dolist (form (reverse path) result)
      (let ((op (operator-name form)) (args (rest (parts form))))
        (flet ((add (site &optional spelling (kind :variable) params)
                 (let ((name (or spelling (atom-text site))))
                   (when (and name (< 0 (length name) 1024) (not (find (char name 0) ":&"))
                              (not (digit-char-p (char name 0)))
                              (not (and *clojure* (find #\/ name))) (plusp remaining))
                     (decf remaining)
                     (push (make-binding :document doc :name name :owner owner :kind kind :local t
                                         :site site :form form :params (signature-strings doc params))
                           result)))))
          (when op (collect-locals op args point path #'add)))))))
