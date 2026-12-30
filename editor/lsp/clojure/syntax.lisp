;;;; A cursor can be inside an incomplete form. Keep source spelling and
;;;; spans without invoking readers, interning symbols or constructing data.
(in-package #:miricl-lsp)

;; The serialized dispatcher transfers ownership of unchanged syntax
;; regions to the new snapshot after committing all edits. Their nodes
;; share a displacement cell so moving a region takes constant time.
(defstruct region start end count forms source-forms comments inactive displacement ignores invalid lint)

(defstruct node begin finish kind text children metadata incomplete displacement lint-ignore)

(defun node-start (node)
  (+ (node-begin node) (or (car (node-displacement node)) 0)))

(defun node-end (node)
  (+ (node-finish node) (or (car (node-displacement node)) 0)))

(defun atom-text (node)
  (when (and node (eq (node-kind node) :atom)) (node-text node)))

(defun parts (node)
  (when node (node-children node)))

(defun syntax-view (doc)
  (or (document-syntax-view doc) doc))

(defun map-range-roots (visitor doc)
  (dolist (node (document-forms doc)) (funcall visitor node))
  (dolist (node (reverse (document-comments doc))) (funcall visitor node)))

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
      (if (eql 0 (search "clojure.core/" op)) (subseq op 13) op))))

;; Non-ASCII characters can occur in tokens. Syntax punctuation is entirely ASCII.
(defparameter *scan-classes*
  (let ((table (make-array 128 :initial-element nil)))
    (loop for c across "()[]{}\";@~^`\\"
          do (setf (aref table (char-code c)) :delimiter))
    (dolist (c '(#\Space #\Tab #\Newline #\Return #\Page #\,))
      (setf (aref table (char-code c)) :space))
    table))

(defun scan-document (doc)
  (declare (optimize (speed 3) (space 1)))
  (let* ((text (document-text doc)) (size (length text)) (pos 0)
         (openers "([{") (closers ")]}")
         (classes *scan-classes*)
         (forms nil) (source-forms nil) (comments nil) (inactive nil)
         (remaining (1+ size)) (issues 64) (problems nil) (form-start 0) (barrier nil)
         ;; A cancelled scan may already have moved a reused region.
         ;; Detach the old tree now so a retry scans from the current text.
         (base (shiftf (document-reuse doc) nil)) (reuse (fourth base))
         (origin (list 0)) (ignores nil) (invalid nil)
         (saved 0) (budget remaining) (regions nil))
    (labels
        (;; ONE returns the semantic node and, only where syntax differs,
         ;; a second node for editing. Copy just the affected ancestor paths.
         (source-push (children source-children node source)
           (when (or source source-children)
             (if (or source node)
                 (cons (or source node) (or source-children (copy-list children)))
                 source-children)))
         (with-source-children (node children)
           (values node (when children
                          (let ((view (copy-node node)))
                            (setf (node-children view) children)
                            view))))
         (finish-region ()
           (when (> pos saved)
             (checkpoint)
             (push (make-region :start saved :end pos :count (- budget remaining)
                                :forms (nreverse forms) :displacement origin
                                :ignores ignores :invalid invalid
                                :source-forms (nreverse source-forms)
                                :comments comments :inactive inactive)
                   regions)
             (setf saved pos budget remaining forms nil source-forms nil comments nil inactive nil
                   origin (list 0) ignores nil invalid nil)))
         (reuse-region ()
           ;; Start only at a real scanner boundary in both versions.
           ;; A token at an edit boundary may absorb the inserted text,
           ;; so the prefix must include its following delimiter too.
           (loop while reuse for region = (first reuse)
                 for delta = (cond ((< (region-end region) (first base)) 0)
                                   ((>= (region-start region) (- (third base) (second base)))
                                    (- size (third base))))
                 for start = (when delta (+ delta (region-start region))) do
             (checkpoint)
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
           (setf invalid t)
           (when (plusp issues)
             (decf issues)
             (push (list start (min size (1+ start)) message) problems)))
         (classify (c)
           (let ((code (char-code c)))
             (and (< code 128) (aref classes code))))
         (delimiter-p (c) (classify c))
         (make (start kind &key children incomplete)
           (when (minusp (decf remaining))
             (issue start "Too many forms to analyze")
             (throw 'limit nil))
           (when (zerop (logand remaining 1023)) (checkpoint))
           ;; Keep long literals in the document once. Their boundaries
           ;; still participate in navigation and delimiter recovery.
           (when (or (and (eq kind :atom) (> (- pos start) 1024))
                     (and (eq kind :string) (> (- pos start) 8192)))
             (setf kind :opaque))
           (make-node :kind kind :begin start :finish pos :children children
                      :displacement origin
                      :text (when (member kind '(:atom :string)) (subseq text start pos))
                      :incomplete incomplete))
         (skip (start &optional incomplete)
           (push (make start :comment :incomplete incomplete) comments)
           nil)
         (trivia ()
           (loop for c = (peek) while c do
             (cond ((eq (classify c) :space)
                    (setf pos (loop for i from (1+ pos) below size
                                    unless (eq (classify (char text i)) :space) return i
                                    finally (return size))))
                   ((or (char= c #\;) (and (char= c #\#) (next-p #\!)))
                    (let ((start pos))
                      (loop while (and (< pos size) (not (member (peek) '(#\Return #\Newline))))
                            do (incf pos))
                      (skip start t)))
                   (t (return)))))
         (token (start &optional (kind :atom))
           (setf pos (loop for i from pos below size
                           when (classify (char text i)) return i
                           finally (return size)))
           (make start kind))
         (literal (start kind)
           (loop for c = (take) do
             (cond ((not c) (issue start "Unterminated string")
                            (return (make start kind :incomplete t)))
                   ((char= c #\\)
                    (let ((escape (take)))
                      (when (and escape (eq kind :string))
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
           (let ((children nil) (source-children nil) (closed nil))
             (loop do
               (trivia)
               (cond ((not (peek)) (issue start (format nil "Missing closing ~C" close)) (return))
                     ((find (peek) closers)
                      (unless (char= (peek) close) (issue pos (format nil "Expected closing ~C" close)))
                      (setf closed (char= (take) close)) (return))
                     (t (multiple-value-bind (node source) (one depth)
                          (setf source-children (source-push children source-children node source))
                          (when node
                            (if (eq (node-kind node) :splice)
                                (dolist (item (parts node)) (push item children))
                                (push node children)))))))
             (when (and closed (eq kind :map) (oddp (length children)))
               (issue (node-start (first children)) "Map key has no value"))
             (with-source-children (make start kind :children (nreverse children) :incomplete (not closed))
                                   (nreverse source-children))))
         (required (start depth)
           ;; A conditional without a matching branch contributes syntax
           ;; but does not supply the required form after a prefix.
           (loop with nodes = nil do
             (trivia)
             (when (or (not (peek)) (find (peek) closers))
               (issue start "Expected a form")
               (return (values nil (nreverse nodes))))
             (multiple-value-bind (form source) (one depth)
               (when (or form source) (push (or source form) nodes))
               (when form (return (values form (nreverse nodes)))))))
         (prefix (start depth kind)
           (multiple-value-bind (body nodes) (required start depth)
             (let ((same (eq body (first nodes))))
               (with-source-children
                   (make start kind :children (if same nodes (when body (list body))) :incomplete (not body))
                 (unless same nodes)))))
         (metadata (start depth)
           (multiple-value-bind (meta annotation) (required start depth)
             (multiple-value-bind (target body) (required start depth)
               (when (and target meta) (push meta (node-metadata target)))
               (values target (make start :metadata :children (nconc annotation body)
                                    :incomplete (not target))))))
         (conditional (start depth)
           (let ((splice (and (eql (peek) #\@) (take))) (selected nil))
             (multiple-value-bind (branches nodes) (required start depth)
               (unless (and branches (eq (node-kind branches) :list) (evenp (length (parts branches))))
                 (issue start "Expected feature and form pairs"))
               (loop for (key form) on (parts branches) by #'cddr while form do
                 (if (and (not selected) (member (atom-text key) '(":miriclj" ":default") :test #'equal))
                     (setf selected form)
                     (push (make-node :kind :comment :begin (node-start form) :finish (node-end form)
                                      :displacement origin)
                           inactive)))
               (values (if splice (make start :splice :children (parts selected)) selected)
                       (make start :conditional :children nodes :incomplete (not branches))))))
         (dispatch (start depth)
           (case (take)
             ((nil) (issue start "Missing dispatch character") nil)
             (#\' (prefix start depth :function))
             (#\( (collection start :list #\) depth))
             (#\{ (collection start :set #\} depth))
             (#\_
              (let* ((before comments) (hidden inactive) (discard (required start depth))
                     (rules (ignored-linters discard)))
                ;; The discard already spans each nested comment.
                (setf comments before inactive hidden)
                (skip start (and discard (node-incomplete discard)))
                (when rules
                  (trivia)
                  (when (and (peek) (not (find (peek) closers)))
                    (multiple-value-bind (target nodes) (required start depth)
                      (when target
                        (push (cons target rules) ignores)
                        (when (eq rules t) (setf (node-lint-ignore target) t)))
                      (values target
                              (cond ((rest nodes)
                                     (make-node :kind :prefix :begin (node-start (first nodes))
                                                :finish pos :children nodes :displacement origin))
                                    ((not (eq target (first nodes))) (first nodes)))))))))
             (#\? (conditional start depth))
             (#\^ (metadata start depth))
             (#\" (literal start :opaque))
             (#\# (token start :opaque))
             (t
              ;; Built-in collection tags evaluate their elements.
              ;; The payload of a user data reader stays opaque.
              (token start :opaque)
              (prefix start depth
                      (if (or (string= "#js" text :start2 start :end2 pos)
                              (string= "#queue" text :start2 start :end2 pos))
                          :prefix :opaque)))))
         (one (level)
           (when (>= level 96)
             (issue pos "Form is nested too deeply")
             (throw 'limit nil))
           (let* ((depth (1+ level)) (start pos) (c (take)) (opener (position c openers)))
             (cond (opener (collection start (nth opener '(:list :vector :map)) (char closers opener) depth))
                   ((char= c #\") (literal start :string))
                   ((char= c #\#) (dispatch start depth))
                   ((or (char= c #\') (char= c (code-char 96))) (prefix start depth :quoted))
                   ((char= c #\^) (metadata start depth))
                   ((char= c #\\) (character-token start))
                   ((find c "@~")
                    (when (eql (peek) #\@) (take))
                    (prefix start depth :prefix))
                   (t (decf pos) (token start))))))
      (unless (catch 'limit
                (loop do
                  (when (>= (- pos saved) 1024) (finish-region))
                  (when reuse (reuse-region))
                  (trivia)
                  (unless (peek) (return t))
                  (setf form-start pos)
                  (if (find (peek) closers)
                      (progn (issue pos "Unexpected closing delimiter") (incf pos))
                      (multiple-value-bind (form source) (one 0)
                        (setf source-forms (source-push forms source-forms form source))
                        (when form (push form forms))))))
        (setf barrier form-start))
      (finish-region))
    (setf regions (nreverse regions)
          (document-barrier doc) barrier
          (document-forms doc) (loop for r in regions append (region-forms r))
          (document-comments doc) (loop for r in (reverse regions)
                                        append (region-inactive r) append (region-comments r)))
    ;; Preserve source wrappers for structural operations in open buffers.
    ;; Name resolution and linting use the selected reader branches above.
    (when (and (document-version doc) (some #'region-source-forms regions))
      (setf (document-syntax-view doc)
            (make-document :uri (document-uri doc) :version (document-version doc)
                           :text text :lines (document-lines doc) :barrier (document-barrier doc)
                           :forms (loop for r in regions append (or (region-source-forms r) (region-forms r)))
                           :comments (loop for r in (reverse regions) append (region-comments r)))))
    ;; A malformed form need not evict other complete regions while
    ;; the user is in the middle of typing.
    (setf (document-regions doc) (delete-if #'region-invalid regions))
    (setf (document-problems doc) (nreverse problems))))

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
            ;; Top-level require and use quote their literal libspecs.
            ;; The import slots still denote bindings.
            (unless (and (eq (node-kind node) :quoted)
                         (char= (char (document-text doc) (node-start node)) #\')
                         (null (rest path))
                         (member (operator-name (first path)) '("require" "use") :test #'equal)
                         (let ((spec (first (parts node))))
                           (and spec (member (node-kind spec) '(:atom :string :vector)))))
              (push node path)
              (when (member (node-kind node) '(:quoted :opaque)) (return)))
            (setf items (parts node))
            (when (and items (> point (node-end (first items)))
                       (member (operator-name node) '("quote" "comment") :test #'equal))
              (push (make-node :kind :quoted :begin (node-end (first items)) :finish (node-end node)) path)
              (return)))
    path))

(defun context-at (doc point)
  (loop for (start . context) in (document-contexts doc) when (<= start point) return context))

(defun unquote-node (node)
  (if (and node (eq (node-kind node) :quoted)) (first (parts node)) node))

(defun source-string (node)
  (when (and node (eq (node-kind node) :string) (not (node-incomplete node)))
    (let ((text (node-text node)))
      ;; Decode only the bounded string body. In particular a Unicode
      ;; escape in a module specifier must select the same registry key.
      (if (find #\\ text)
          (ignore-errors
            (let ((reader (miriclj::make-source-reader text)))
              (miriclj::take-source reader)
              (miriclj::read-string-body reader)))
          (subseq text 1 (1- (length text)))))))

(defun library-spec (doc spec op)
  ;; USE only accepts Clojure libraries. Never interpret a computed
  ;; argument as a path or turn an unknown filter into a wildcard.
  (unless (member op '("use" ":use") :test #'equal)
    (return-from library-spec (unquote-node spec)))
  (let ((lib (if (equal op ":use") spec
                 (when (and (eq (node-kind spec) :quoted)
                            (char= (char (document-text doc) (node-start spec)) #\'))
                   (unquote-node spec))))
        (seen nil) (exclude nil) (names nil))
    (flet ((symbol-site-p (node)
             (let ((s (atom-text node)))
               (and s (miriclj::valid-name-p s) (not (numeric-token-p s))
                    (not (miriclj::namespace-separator s))
                    (not (member s '("true" "false" "nil") :test #'equal))))))
      (unless (and lib (member (node-kind lib) '(:atom :vector))
                   (symbol-site-p (or (first (parts lib)) lib)))
        (return-from library-spec nil))
      (loop for (key value) on (cdr (parts lib)) by #'cddr for option = (atom-text key) do
        (unless (and value (not (member option seen :test #'equal))
                     (cond ((equal option ":as") (and (symbol-site-p value) (not (find #\/ (atom-text value)))))
                           ((equal option ":rename")
                            (and (eq (node-kind value) :map) (evenp (length (parts value)))
                                 (every #'symbol-site-p (parts value))))
                           ((member option '(":only" ":exclude") :test #'equal)
                            (and (or (member (node-kind value) '(:list :vector))
                                     (and (equal option ":exclude") (eq (node-kind value) :set)))
                                 (every #'symbol-site-p (parts value))))))
          (return-from library-spec nil))
        (push option seen)
        (cond ((equal option ":exclude") (setf exclude (parts value)))
              ((equal option ":rename")
               (setf names (make-hash-table :test 'equal))
               (loop for (from to) on (parts value) by #'cddr
                     do (when (gethash (atom-text from) names) (return-from library-spec nil))
                        (setf (gethash (atom-text from) names) (atom-text to))))))
      ;; Each provider name gets one lookup, even for large wildcard
      ;; imports. Exclusions take precedence regardless of option order.
      (when exclude
        (unless names (setf names (make-hash-table :test 'equal)))
        (dolist (node exclude) (setf (gethash (atom-text node) names) nil)))
      (values lib (cons (if (member ":only" seen :test #'equal) :only :all) names)))))

(defun import-local-name (source filters)
  (if (cdr filters) (gethash source (cdr filters) source) source))

(defun import-names (doc op specs context budget)
  (let ((aliases (context-aliases context)) (refers (context-refers context))
        (refer-all (context-refer-all context))
        (requires (context-requires context)) (modules (context-modules context)))
    (dolist (spec specs)
      (unless (plusp budget) (return))
      (multiple-value-bind (lib filters) (library-spec doc spec op)
        (let* ((items (parts lib)) (head (or (first items) lib))
               (module (source-string head))
               ;; Compute a key only. No module is loaded.
               (owner (or (atom-text head) (when (and module (< 0 (length module) 1024))
                                             (miriclj::module-owner module)))))
          (when (and owner (< 0 (length owner) 1024))
            ;; The runtime installs *MODULE-SPECIFIERS* only after a
            ;; successful require. Keep unsaved imports in this snapshot.
            (if module
                (progn (push (cons owner module) modules)
                       (decf budget (+ 64 (length owner) (length module))))
                (progn (push owner requires) (decf budget 64)))
            (when (eq (first filters) :all)
              (pushnew (cons owner filters) refer-all :test #'equal))
            (loop for (key value) on (cdr items) by #'cddr while (and value (plusp budget)) do
              (cond ((and (member (atom-text key) '(":as" ":as-alias") :test #'equal) (atom-text value))
                     (decf budget 64)
                     (push (cons (atom-text value) owner) aliases))
                    ((and (equal (atom-text key) ":default") (atom-text value))
                     (decf budget (+ 64 (length owner)))
                     (push (cons (atom-text value) (concatenate 'string owner "/default")) refers))
                    ((and (not module) (equal (atom-text key) ":refer") (equal (atom-text value) ":all"))
                     (decf budget 64)
                     (pushnew (list owner) refer-all :test #'equal))
                    ((equal (atom-text key) (if filters ":only" ":refer"))
                     (loop for site in (parts value) for name = (atom-text site)
                           for local = (and name (import-local-name name filters))
                           while (plusp budget) when local do
                             (decf budget (+ 64 (length owner) (length name)))
                             (push (cons local (concatenate 'string owner "/" name)) refers)))))))))
    (values (make-context :namespace (context-namespace context) :aliases aliases :refers refers :refer-all refer-all
                          :requires requires :modules modules :excluded (context-excluded context))
            budget)))

(defun excluded-core-sites (specs)
  (when (and (equal (atom-text (first specs)) ":exclude")
             (second specs) (eq :vector (node-kind (second specs)))
             (null (cddr specs)) (every #'atom-text (parts (second specs))))
    (values (parts (second specs)) t)))

(defun metadata-flag-p (meta option)
  (or (equal (atom-text meta) option)
      (and (eq (node-kind meta) :map)
           (loop for (key value) on (parts meta) by #'cddr while value
                 thereis (and (equal (atom-text key) option)
                              (not (member (atom-text value) '("false" "nil") :test #'equal)))))))

(defun definition-kind (op)
  (cond ((member op '("defn" "defn-" "defmulti") :test #'equal) :function)
        ((equal op "defmacro") :macro)
        ((equal op "defmethod") :method)
        ((member op '("def" "defonce") :test #'equal) :variable)
        ((member op '("deftype" "defrecord" "defprotocol") :test #'equal) :class)
        ((equal op "ns") :namespace)))

(defun parameter-forms (tail)
  ;; A Clojure function can have one vector or one list per arity.
  (cond ((and tail (eq (node-kind (car tail)) :vector)) (list (car tail)))
        (t (loop for arm in tail for params = (first (parts arm))
                 when (and (eq :list (node-kind arm)) params (eq :vector (node-kind params)))
                   collect params))))

(defun signature-strings (doc params)
  (loop for node in params repeat 32
        when (<= (- (node-end node) (node-start node)) 2048)
          collect (subseq (document-text doc) (node-start node) (node-end node))))

(defun definition (doc context form op kind)
  (let* ((site (second (parts form))) (tail (cddr (parts form))) (name (atom-text site)))
    (when (and name (< 0 (length name) 1024))
      (let ((private (equal op "defn-")) (hidden nil) (docstring nil) (params nil))
        (when (and (rest tail) (eq :string (node-kind (first tail))))
          (setf docstring (source-string (pop tail))))
        (flet ((flags (meta)
                 (when (metadata-flag-p meta ":private") (setf private t))
                 (when (metadata-flag-p meta ":completion/hidden") (setf hidden t))))
          (mapc #'flags (node-metadata site))
          (when (and (rest tail) (eq (node-kind (first tail)) :map))
            (flags (pop tail)))
          (when (and tail (member op '("defn" "defn-" "defmacro") :test #'equal)
                     (eq (node-kind (first tail)) :list))
            (let ((attr (car (last tail))))
              (when (eq (node-kind attr) :map) (flags attr)))))
        (when (eq kind :method) (pop tail))
        (when (member kind '(:function :method :macro))
          (setf params (parameter-forms tail)))
        (multiple-value-bind (owner canonical)
            (unless (eq kind :namespace) (resolve-name context name))
          (when owner (setf name canonical))
          (unless (find-if-not (lambda (c) (member c '(#\Space #\Tab #\Page #\Return #\Linefeed))) name)
            (return-from definition nil))
          (make-binding :document doc :site site :form form :owner (or owner (context-namespace context))
                        :name name :kind kind :params (signature-strings doc params) :doc docstring
                        :private private :hidden hidden))))))

(defun analyze-document (doc)
  (scan-document doc)
  (let ((context (make-context :namespace "user"))
        (namespaces (make-hash-table :test 'equal))
        ;; A single long namespace can expand to many qualified names.
        ;; Charge their retained lengths across all contexts of this file.
        (budget (* 64 (length (document-text doc))))
        (definitions nil))
    (push (cons 0 context) (document-contexts doc))
    (labels ((imports (op items base)
               (multiple-value-bind (next left) (import-names doc op items base budget)
                 ;; Contexts share the previous clause's tail. Keep only the
                 ;; new namespace names when detaching a saved document.
                 (loop for tail on (context-requires next)
                       until (eq tail (context-requires base))
                       do (push (car tail) (document-requires doc)))
                 (setf budget left)
                 (unless (plusp left) (setf (document-incomplete-index doc) t))
                 next))
             (switch (start next)
               (setf context next
                     (gethash (context-namespace next) namespaces) next)
               (push (cons start context) (document-contexts doc)))
             (record-declaration (name site)
               ;; The lowerer also makes these Vars available without
               ;; a written defn. Retain the earliest introduction site.
               (when name
                 (let* ((tables (or (document-declarations doc)
                                    (setf (document-declarations doc) (make-hash-table :test 'equal))))
                        (ns (context-namespace context))
                        (table (or (gethash ns tables) (setf (gethash ns tables) (make-hash-table :test 'equal)))))
                   (unless (gethash name table)
                     (setf (gethash name table) site)))))
             (walk (form)
               (let* ((op (operator-name form)) (kind (definition-kind op))
                      (args (rest (parts form))) (site (first args)))
                 (when (and (atom-text site) (member op '("defrecord" "deftype" "defprotocol" "definterface")
                                                      :test #'equal))
                   (let ((name (atom-text site)))
                     (record-declaration name site)
                     (cond ((equal op "defprotocol")
                            (dolist (method (rest args))
                              (record-declaration (operator-name method) (first (parts method)))))
                           ((not (equal op "definterface"))
                            (record-declaration (concatenate 'string "->" name) site)
                            (when (equal op "defrecord")
                              (record-declaration (concatenate 'string "map->" name) site))))))
                 (cond
                   ((equal op "do") (mapc #'walk args))
                   ((equal op "declare")
                    (dolist (item args) (record-declaration (atom-text item) item)))
                   ((equal op "in-ns")
                    (let ((name (atom-text (unquote-node site))))
                      (when (and name (< 0 (length name) 1024))
                        (switch (node-end form) (or (gethash name namespaces) (make-context :namespace name))))))
                   ((member op '("require" "use") :test #'equal)
                    (switch (node-end form) (imports op args context)))
                   (kind
                    (let ((binding (definition doc context form op kind)))
                      (when binding
                        (when (eq kind :namespace)
                          (let* ((name (binding-name binding))
                                 (next (make-context :namespace name)))
                            (dolist (clause (rest args))
                              (cond ((member (operator-name clause) '(":require" ":use") :test #'equal)
                                     (setf next (imports (operator-name clause) (rest (parts clause)) next)))
                                    ((equal (operator-name clause) ":refer-clojure")
                                     (dolist (site (excluded-core-sites (rest (parts clause))))
                                       (unless (context-excluded next)
                                         (setf (context-excluded next) (make-hash-table :test 'equal)))
                                       (setf (gethash (atom-text site) (context-excluded next)) t)))))
                            (setf (binding-owner binding) name)
                            (switch (node-start form) next)))
                        (push binding definitions))))))))
      (mapc #'walk (document-forms doc)))
    (setf (document-definitions doc) (nreverse definitions))
    (setf (document-provides doc)
          (loop for item in (document-definitions doc) when (eq :namespace (binding-kind item))
                  collect (binding-name item))))
  doc)

(defun namespace-declarations (doc ns)
  (when (document-declarations doc) (gethash ns (document-declarations doc))))

(defun ensure-analyzed (doc)
  ;; Changes only have to synchronize text and positions. The first
  ;; query for a version (including a push) builds its syntax and index.
  (when (and (document-version doc) (document-text doc) (null (document-contexts doc)))
    (analyze-document doc)))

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

;; Resolve only the operators which can establish a known context. In
;; particular a local named map does not impose clojure.core/map's
;; callback contract, while a qualified call bypasses lexical names.
(defun scoped-operator (doc context form locals)
  (let ((op (operator-name form)))
    (when op
      (multiple-value-bind (owner name) (resolve-name context (atom-text (first (parts form))))
        (cond (owner (when (equal owner "clojure.core") name))
              ((or (find name locals :key #'binding-name :test #'equal)
                   (and (context-excluded context) (gethash name (context-excluded context)))
                   (some (lambda (item) (and (equal (binding-name item) name)
                                             (equal (binding-owner item) (context-namespace context))))
                         (document-definitions doc))) nil)
              ((equal (name-target context nil name) (miriclj::qualified-name "clojure.core" name))
               name))))))

(defun binding-vector-op-p (op)
  (member op '("let" "let*" "loop" "loop*" "when-let" "when-some" "if-let" "if-some"
               "when-first" "with-open" "dotimes" "for" "doseq" "letfn") :test #'equal))

(defun binding-keeps-signature-p (op)
  (not (member op '("for" "doseq" "loop" "loop*" "when-first" "dotimes") :test #'equal)))

(defun collect-locals (doc op args point path add)
  (labels ((bind (node) (destructuring-names node add))
           (bind-fn (site tail)
             (funcall add site nil :function (parameter-forms tail) (lint-signature nil tail)))
           (function-body (tail)
             (let* ((branch (find-if (lambda (item) (and (eq (node-kind item) :list) (member item path))) tail))
                    (args (if (and tail (eq (node-kind (first tail)) :vector))
                              (first tail) (first (parts branch)))))
               (when (and args (eq (node-kind args) :vector) (<= (node-end args) point)
                          (not (member args path)))
                 (bind args))))
           (pairs (op list)
             (loop for (pattern init) on list by #'cddr while init do
               (cond ((and (member op '("for" "doseq") :test #'equal)
                           (equal (atom-text pattern) ":let"))
                      (pairs "let" (parts init)))
                     ((or (equal op "letfn*") (and (<= (node-end init) point) (not (member init path))))
                      (multiple-value-bind (signature params)
                          (when (and (atom-text pattern) (binding-keeps-signature-p op))
                            (function-value-signature doc init))
                        (if signature (funcall add pattern nil :function params signature)
                            (bind pattern))))))))
    (let ((first (first args)) (second (second args)))
      (cond ((member op '("fn" "fn*" "bound-fn") :test #'equal)
             (when (atom-text first) (pop args) (bind-fn first args))
             (function-body args))
            ((member op '("defn" "defn-" "defmacro" "defmethod") :test #'equal)
             (function-body (if (equal op "defmethod") (cddr args) (lint-function-tail (rest args)))))
            ((equal op "letfn")
             (dolist (spec (parts first))
               (let ((tail (rest (parts spec))))
                 (bind-fn (first (parts spec)) tail)
                 (when (member spec path) (function-body tail)))))
            ((or (binding-vector-op-p op) (equal op "letfn*"))
             (unless (and (member op '("if-let" "if-some") :test #'equal)
                          second (>= point (node-end second)) (not (member second path)))
               (pairs op (parts first))))
            ((and second (> point (node-end second)) (member op '("as->" "catch" "handle" "restart") :test #'equal))
             (bind second))
            ((and first (> point (node-end first)) (equal op "this-as")) (bind first))))))

(defun local-bindings (doc point path)
  ;; Walking towards the cursor leaves the innermost and most recently
  ;; introduced names first. Bindings never outlive this query.
  (let* ((context (context-at doc point)) (owner (context-namespace context))
         (result nil) (remaining 1024))
    (dolist (form (reverse path) result)
      (let ((op (scoped-operator doc context form result)) (args (rest (parts form))))
        (flet ((add (site &optional spelling (kind :variable) params arities)
                 (let ((name (or spelling (atom-text site))))
                   (when (and name (< 0 (length name) 1024) (not (find (char name 0) ":&"))
                              (not (digit-char-p (char name 0)))
                              (not (find #\/ name)) (plusp remaining))
                     (decf remaining)
                     (push (make-binding :document doc :name name :owner owner :kind kind :local t
                                         :site site :form form :params (signature-strings doc params)
                                         :arities arities)
                           result)))))
          (when op (collect-locals doc op args point path #'add)))))))
