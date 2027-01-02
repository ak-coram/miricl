;;;; Basic completion for Lisp callers and the editor's prompt.
(in-package #:miriel)

(el-defvar (el-intern "completion-ignore-case") nil)
(el-defvar (el-intern "completion-regexp-list") nil)

;; An anonymous predicate can reject an unbound name before running
;; the rest of its body. The closure and the obarray walker share this
;; decision. A non-boolean answer or any uncertainty runs the original.
(setq *el-predicate-operators*
      (loop for role in '(:get :null :not :equal :symbol-name :funcall)
            for name = (el-intern (string-downcase (symbol-name role)))
            for fn = (gethash name *el-functions*)
            collect (list role name fn (gethash fn *el-unary-entries*) (gethash fn *el-binary-entries*))))
(el-register-symbol-test (el-intern "fboundp") #'el-fboundp)

(defun el-predicate-operator-p (role)
  (destructuring-bind (key symbol wrapper unary binary) (assoc role *el-predicate-operators*)
    (let ((fn (gethash symbol *el-functions*)))
      (and (eq (symbol-package symbol) *el-standard-obarray*)
           (or (and (eq fn wrapper) (functionp fn)
                    (eq (gethash fn *el-unary-entries*) unary)
                    (eq (gethash fn *el-binary-entries*) binary))
               (and (eq key :not) (eq fn (el-predicate-operator :null))
                    (el-predicate-operator-p :null)))))))

(defun el-predicate-state (guard)
  ;; A positioned property key can consult this variable. Do not intern
  ;; it speculatively after UNINTERN or follow a variable alias.
  (let ((positions (find-symbol "symbols-with-pos-enabled" *el-standard-obarray*)))
    (unless (or (not positions) (gethash positions *el-aliases*)
                *el-allocation-observer* *el-plist-overrides*
                (and *el-frames* (not (eq (caar *el-frames*) t))))
      (let ((accept t) (property nil))
        (loop
          (destructuring-bind (original test delegate key free compared) guard
            (declare (ignore original))
            (cond
              (delegate
               (unless (and (eq test (el-predicate-operator :funcall))
                            (el-predicate-operator-p :funcall)
                            (or (not key) (el-predicate-operator-p :get)))
                 (return nil))
               ;; One missing property can settle the true arm, even if
               ;; the preceding comparison with SYMBOL-NAME fails.
               (unless (and key (not property) (el-string-p compared)
                            (el-predicate-operator-p :equal) (el-predicate-operator-p :symbol-name)
                            (el-predicate-operator-p :not))
                 (setq accept nil))
               (setq property key guard delegate))
              (t
               (let ((probe (el-symbol-test-p test)))
                 (return
                   (and probe
                        (list probe
                              (and accept free (eq (symbol-package free) *el-standard-obarray*)
                                   (el-predicate-operator-p :null) (not (gethash free *el-aliases*))
                                   (null (el-cell free)))
                              property))))))))))))

(defun el-symbol-test-result (state sym)
  (let ((ok (funcall (first state) sym)))
    (cond ((null ok) nil)
          ((and (eq ok t) (second state)
                (not (and (third state) (el-get sym (third state))))) t)
          (t :unknown))))

(defun el-symbol-predicate (guard)
  (lambda (&rest args)
    (let* ((sym (first args))
           (epoch (and sym (symbolp sym) (not (cdr args)) (miricl-threads::%thread 18)))
           (state (and epoch (eq (symbol-package sym) *el-standard-obarray*) (el-predicate-state guard)))
           (value (if state (el-symbol-test-result state sym) :unknown)))
      (if (and (not (eq value :unknown)) (eql epoch (miricl-threads::%thread 18)))
          value
          (apply (car guard) args)))))

(defun el-note-unary-predicate (fn parameters test delegate property free-var compared)
  ;; Only the freshly constructed callable implements these decisions.
  ;; Never attach a claim about an arbitrary function to that function.
  (let ((child (and *el-unary-predicates* delegate (gethash delegate *el-unary-predicates*))))
    (when (and (functionp fn) test (symbolp test) (symbolp property) (symbolp free-var)
               (if (eq test (el-predicate-operator :funcall))
                   (and child (not free-var))
                   (and (not delegate) (not property) (not compared) (el-symbol-test-p test))))
      (let ((guard (list fn test child property free-var compared)))
        (setq fn (el-symbol-predicate guard))
        (unless *el-unary-predicates*
          (setq *el-unary-predicates* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
        (setf (gethash fn *el-unary-predicates*) guard))))
  (el-note-native-parameters fn parameters))

;; The REPL and LSP must be able to enumerate live names without invoking
;; guest completion tables, resolving aliases or interning the query.
(defun el-completion-prefix-p (prefix name &optional fold)
  (declare (type vector prefix name))
  (setq prefix (el-string-data prefix) name (el-string-data name))
  (let ((n (length prefix)))
    (or (zerop n)
        (and (<= n (length name))
             (if (and (not fold) (stringp prefix) (stringp name))
                 (string= prefix name :end2 n)
                 (eq t (el-compare-ranges prefix 0 n name 0 n fold)))))))

(defun el-map-completion-symbols (prefix visit &optional (table *el-standard-obarray*) fold)
  (el-map-obarray
   (lambda (symbol)
     (let ((name (el-symbol-name symbol)))
       (when (el-completion-prefix-p prefix name fold)
         (funcall visit name symbol))))
   table))

(defun el-completion-settings ()
  (let ((patterns (el-value (el-intern "completion-regexp-list"))))
    (el-list-length patterns)
    (values (el-value (el-intern "completion-ignore-case")) (copy-list patterns))))

(defun el-completion-regexp-p (name patterns fold)
  ;; Like match_regexps in minibuf.c, only check each expression if all
  ;; previous ones matched. Pass the live case table directly.
  (dolist (pattern patterns t)
    (unless (el-string-p pattern) (el-wrong-type "stringp" pattern))
    (let* ((text (el-string-data name)) (end (length text)))
      (multiple-value-bind (program groups syntax minimum leading) (el-regexp-parse pattern)
        (unless (el-match-regexp-program program groups syntax minimum leading
                                         (and fold (el-current-cases))
                                         text 0 nil 0 end nil nil nil)
          (return nil))))))

;; Boolean-only alternatives. Without references, capture groups have no
;; effect. Flatten single-path groups iteratively and keep alternatives at
;; the root. Either a contiguous literal or single characters separated by
;; arbitrarily many non-newlines can be checked without backtracking.
(defun el-completion-branch (branch)
  (let ((work nil) (pending nil) (first t) (gap nil)
        (anchor nil) (boundary nil) (letters nil))
    (loop
      (unless branch
        (unless work (return))
        (setq branch (pop work)))
      (when branch
        (let ((op (pop branch)))
          (cond ((and (consp op) (eq (car op) :group) (null (cdr (third op))))
                 (when branch (push branch work))
                 (setq branch (car (third op))))
                ((and (consp op) (eq (car op) :repeat) (eq (second op) :any)
                      (eql (third op) 0) (null (fourth op)) (not pending) (not anchor) letters)
                 (setq pending t))
                ((and (eq op :word-start) (not anchor))
                 (setq anchor op))
                ((typep op '(integer 0 127))
                 (when letters
                   (when (or (not (eq anchor boundary))
                             (and (not first) (not (eq gap pending)))
                             (and anchor (not pending)))
                     (return-from el-completion-branch nil))
                   (setq first nil))
                 (push op letters)
                 (setq boundary anchor anchor nil gap pending pending nil))
                (t (return-from el-completion-branch nil))))))
    (and letters (not pending) (not anchor)
         (cons (or boundary (and gap :spaced)) (coerce (nreverse letters) 'simple-vector)))))

(defun el-completion-alternatives (program)
  (let ((branches (if (and (not (cdr program)) (consp (car program))
                           (eq (caar program) :group))
                      (third (car program)) (list program))) (result nil))
    (dolist (branch branches result)
      (let ((part (el-completion-branch branch)))
        (unless part (return nil))
        (push part result)))))

;; Each non-nil point shadows ranges, parent and default. Only specialize
;; when every ASCII character has a valid mapping. Otherwise the ordinary
;; matcher must decide which entries to visit, and which errors to signal.
(defun el-completion-compiled-pattern (pattern fold)
  (unless (el-string-p pattern) (el-wrong-type "stringp" pattern))
  (multiple-value-bind (program groups syntax) (el-regexp-parse pattern)
    (declare (ignore groups))
    (let ((parts (el-completion-alternatives program)))
      (unless parts (return-from el-completion-compiled-pattern nil))
      (let* ((cases (and fold (el-current-cases)))
             (canon (and cases (el-cases-canon cases)))
             (table (and syntax (el-syntax-table)))
             (props (and (eq syntax :properties)
                         (el-value (el-intern-literal "parse-sexp-lookup-properties"))))
             (codes (make-string 128))
             (word (and syntax (make-array 128)))
             (normal (not (null canon))))
        (when (and cases (not (el-char-table-p canon)))
          (return-from el-completion-compiled-pattern nil))
        (let ((mappings (and canon (el-char-table-entries canon)))
              (entries (and table (el-char-table-entries table))))
          (dotimes (c 128)
            (let ((mapped (if mappings (gethash c mappings) c)))
              (unless (typep mapped '(integer 0 127))
                (return-from el-completion-compiled-pattern nil))
              (setf (schar codes c) (code-char mapped))
              (unless (char= (schar codes c) (char-downcase (code-char c)))
                (setq normal nil)))
            (when entries
              (let* ((entry (gethash c entries))
                     (class (and (consp entry) (typep (car entry) 'fixnum) (logand (car entry) #xffff))))
                (unless (and class (<= class 15)) (return-from el-completion-compiled-pattern nil))
                (setf (svref word c) (= class 2))))))
        (dolist (part parts)
          (setf (cdr part) (map 'string (lambda (k) (schar codes k)) (cdr part))))
        (list codes word props parts (cond ((not canon) :exact) (normal :fold)))))))

;; Resolve the private string operation when compiling the frontend.
;; Its table and answers belong to one walk, never to the symbols.
(defmacro el-completion-flags (text labels)
  (list (miricl-compiler::compiler-primitive 10 1 "%%SIMPLE-STRING-FLAGS") text labels))

;; Use the same fresh list as DO-SYMBOLS so the walk can rewind.
(defmacro el-completion-symbols (table)
  (list (miricl-compiler::compiler-primitive 10 1 "%%PACKAGE-SYMBOL-LIST") table 0))

(defun el-completion-letters ()
  (let ((labels (make-array 128 :initial-element 0)))
    (dotimes (c 26)
      (setf (svref labels (+ 65 c)) (ash 1 c)
            (svref labels (+ 97 c)) (ash 1 c)))
    ;; Newline affects dot matching. As with non-ASCII, use the full engine.
    (setf (svref labels 10) nil)
    labels))

;; Every alternative must require a letter before its absence can rule
;; out the pattern. Presence proves a match only when a folded literal
;; consisting of that letter is itself an unanchored alternative.
(defun el-completion-required (plan labels)
  (when (fifth plan)
    (let ((bits (1- (ash 1 26))) single)
      (dolist (part (fourth plan))
        (let ((mask (el-completion-flags (cdr part) labels)))
          (unless mask (return-from el-completion-required nil))
          (setq bits (logand bits mask))
          (when (and (not (car part)) (= 1 (length (cdr part)))) (setq single t))))
      (values bits (and single (eq (fifth plan) :fold) (plusp bits))))))

;; With no newline or backreferences, taking the earliest eligible
;; character always leaves at least as much room for the rest.
(defun el-completion-in-order-p (name needle codes word)
  (declare (type simple-string name needle codes))
  (let ((n (length name)) (m (length needle)) (i 0) prev)
    (declare (type fixnum n m i))
    (when (<= m n)
      (dotimes (j n)
        (let* ((c (char-code (schar name j))) (class (and word (svref word c))))
          (when (and (or (not word) (and class (not prev)))
                     (= (char-code (char codes c)) (char-code (char needle i))))
            (when (= (incf i) m) (return t)))
          (setq prev class))))))

(defun el-completion-pattern-match-p (name plan)
  (declare (type simple-string name))
  (let ((codes (first plan)) (word (second plan)) (fold (fifth plan)) flat)
    (dolist (part (fourth plan))
      (let ((needle (cdr part)))
        (when (cond ((car part)
                     (el-completion-in-order-p name needle codes (and (eq (car part) :word-start) word)))
                    ((eq fold :exact) (search needle name))
                    ((eq fold :fold) (search needle name :test #'char-equal))
                    (t
                     (unless flat (setq flat (map 'string (lambda (c) (schar codes (char-code c))) name)))
                     (search needle flat)))
          (return t))))))

(defun el-completion-filter-name (name patterns plans fold epoch labels)
  ;; Slot zero summarizes the reached prefix of the conjunction. No
  ;; later expression, even a malformed one, matters until it is reached.
  (loop for pattern in patterns for i from 1
        for plan = (svref plans i) do
    (unless plan
      ;; An invalid later pattern may be unreachable after a thread
      ;; switch. Check before parsing it, as well as before accepting.
      (unless (eql epoch (miricl-threads::%thread 18)) (return :unknown))
      (setq plan (el-completion-compiled-pattern pattern fold))
      (unless plan (return :unknown))
      (let ((summary (svref plans 0)))
        (multiple-value-bind (bits enough) (el-completion-required plan labels)
          (when bits (setf (first summary) (logior (first summary) bits)))
          (unless enough (setf (second summary) nil)))
        (when (third plan) (setf (third summary) t)))
      (setf (svref plans i) plan))
    (when (and (third plan) (el-string-runs name)) (return :unknown))
    (unless (el-completion-pattern-match-p name plan) (return nil))
    finally (return t)))

(defun el-completion-match-plans (name plans)
  (loop for i from 1 below (length plans) always
    (el-completion-pattern-match-p name (svref plans i))))

;; Only compiler-created unary predicate wrappers can supply a tested
;; necessary condition. Never run guest predicates ahead of the regexps.
;; Drop the shared state at each call into Lisp or scheduler handoff.
(defun el-completion-filter-symbols (table predicate guard)
  (let (labels state plans epoch fold patterns out complete enough props (required 0))
    (declare (type (unsigned-byte 26) required))
    (dolist (sym '(nil t))
      (let ((name (el-symbol-name sym)))
        (multiple-value-bind (ignore-case regexps) (el-completion-settings)
          (when (and (or (not regexps) (el-completion-regexp-p name regexps ignore-case))
                     (el-funcall predicate sym))
            (push (copy-seq name) out)))))
    (loop with tail = (el-completion-symbols table) and resume-at
          for flags = nil while tail do
      (when (eq tail resume-at) (setq resume-at nil))
      (unless epoch
        (setq epoch (miricl-threads::%thread 18)
              state (and epoch (el-predicate-state guard))
              complete nil enough nil props nil required 0)
        (when state
          (multiple-value-setq (fold patterns) (el-completion-settings))
          (when patterns
            (unless labels (setq labels (el-completion-letters)))
            (setq plans (make-array (1+ (length patterns)) :initial-element nil))
            (setf (svref plans 0) (list 0 t nil)))))
      ;; Missing required letters can reject a run without any callbacks.
      ;; If control changed hands, check the whole run individually before
      ;; trying again. This keeps retries linear even with repeated switches.
      (when (and (plusp required) (not props) (not resume-at) (not *el-cleared-strings*))
        (let ((start tail))
          (loop while tail do
            (let ((bits (el-completion-flags (symbol-name (car tail)) labels)))
              (when (or (not bits) (eql required (logand bits required)))
                (setq flags bits)
                (return))
              (setq tail (cdr tail))))
          (unless (or (eq tail start) (eql epoch (miricl-threads::%thread 18)))
            (setq resume-at (or tail :end) tail start state nil epoch nil flags nil))))
      (unless tail (return))
      (let* ((sym (pop tail))
             (name (symbol-name sym))
             (known (and state (eq (symbol-package sym) table)))
             (mask (or flags (and known patterns (simple-string-p name)
                                  (or (not *el-cleared-strings*) (eq name (el-string-data name)))
                                  (not (and props (el-string-runs name)))
                                  (el-completion-flags name labels))))
             (miss (and mask (not (eql required (logand mask required)))))
             (answer (unless miss (if known (funcall (first state) sym) :unknown)))
             (match (cond ((not known) :unknown)
                          ((not patterns) t)
                          ((not mask) :unknown)
                          (miss nil)
                          (complete (and answer (or enough (el-completion-match-plans name plans))))
                          (t
                           (prog1 (el-completion-filter-name name patterns plans fold epoch labels)
                             (let ((summary (svref plans 0)))
                               (setq required (first summary) enough (second summary) props (third summary)
                                     complete (svref plans (1- (length plans)))))))))
             ;; Only matching commands need the optional property check.
             (accept (and (eq match t) (eq answer t) (second state)
                          (not (and (third state) (gethash sym *el-plists*) (el-get sym (third state)))))))
        (cond ((or (eq match :unknown) (not (eql epoch (miricl-threads::%thread 18))))
               (setq epoch nil)
               (multiple-value-setq (fold patterns) (el-completion-settings))
               (when (and (or (not patterns) (el-completion-regexp-p name patterns fold))
                          (el-funcall predicate sym))
                 (push (copy-seq name) out)))
              ((and match answer (or accept (progn (setq epoch nil) (el-funcall predicate sym))))
               (push (copy-seq name) out)))))
    (nreverse out)))

;; Editor strings can use wide storage even for ASCII. Only copy names
;; that have an exact CL spelling. High unibyte codes denote raw bytes,
;; distinct from the corresponding Latin-1 characters.
(defun el-completion-lookup-name (text)
  (let ((bytes (el-byte-string-p text)) (key (make-string (length text))))
    (dotimes (i (length key) key)
      (let ((code (aref text i)))
        (when (if bytes (>= code 128) (el-nonscalar-p code)) (return nil))
        (setf (schar key i) (code-char code))))))

(defun el-complete (input table predicate action)
  (unless (el-string-p input) (el-wrong-type "stringp" input))
  (let ((test (eq action (el-intern "lambda")))
        (symbols (el-obarray-p table)) (unique t) best size matches fold patterns refresh)
    (when (and table (not symbols) (not (hash-table-p table)) (el-function-p table))
      (return-from el-complete (el-funcall table input predicate action)))
    (when (and symbols (eq action t) (eq table *el-standard-obarray*) (not *el-cleared-obarray*)
               (zerop (el-length input)) predicate *el-unary-predicates*)
      (let ((guard (gethash predicate *el-unary-predicates*)))
        (when guard (return-from el-complete (el-completion-filter-symbols table predicate guard)))))
    (multiple-value-setq (fold patterns) (el-completion-settings))
    ;; Keep guest strings for callbacks and results. A predicate can
    ;; clear a string, changing its storage and length between matches.
    (labels ((merge-match (name)
               (if (null best)
                   (setq best name size (el-length name))
                   (let* ((text (el-string-data name)) (old (el-string-data best))
                          (end (min size (length text)))
                          (match (el-compare-ranges old 0 end text 0 end fold)))
                     (setq size (if (eq match t) end (1- (abs match))))
                     (when (and unique
                                (or (/= size (length old)) (/= size (length text))
                                    (and fold (not (el-completion-prefix-p text old)))))
                       (setq unique nil))
                     ;; Prefer a complete candidate. Break ties in favor
                     ;; of one preserving the case of the typed prefix.
                     (when (and fold
                                (if (eq (= size (length text)) (= size (length old)))
                                    (and (el-completion-prefix-p input text)
                                         (not (el-completion-prefix-p input old)))
                                    (= size (length text))))
                       (setq best name)))))
             (test-symbol (symbol)
               ;; GNU tests the input spelling and returns the predicate's
               ;; value, even when the lookup found a case variant.
               (return-from el-complete
                 (and (or (not patterns) (el-completion-regexp-p input patterns fold))
                      (if predicate (el-funcall predicate symbol) t))))
             (candidate (key object &optional value)
               (when refresh
                 (multiple-value-setq (fold patterns) (el-completion-settings))
                 (setq refresh nil))
               (when (or (symbolp key) (el-string-p key))
                 (let ((text (if (symbolp key) (el-symbol-name key) key)))
                   (when (and (or (not test) (= (el-length input) (el-length text)))
                              (el-completion-prefix-p input text fold)
                              (or (not patterns) (el-completion-regexp-p text patterns fold))
                              (or (null predicate)
                                  (progn
                                    (setq refresh (eq action t))
                                    (if (hash-table-p table) (el-funcall predicate key value)
                                        (el-funcall predicate object)))))
                     (cond (test (return-from el-complete t))
                           ;; As in symbol-name, don't expose a package or
                           ;; obarray key to destructive string operations.
                           (action (push (if (or symbols (symbolp key)) (copy-seq text) text) matches))
                           (t (merge-match text))))))))
      (cond ((and symbols test)
             ;; Look up the exact spelling first. Intern-soft would expand
             ;; shorthands and cannot distinguish a hit on nil from a miss.
             (let* ((plain (and (stringp input) (eq input (el-string-data input))))
                    (epoch (unless plain (miricl-threads::%thread 18)))
                    (key (if plain input (and epoch (el-completion-lookup-name (el-string-data input))))))
               (flet ((scan (ignore-case)
                        (el-map-completion-symbols
                         input (lambda (name symbol)
                                 (when (= (length name) (el-length input)) (test-symbol symbol)))
                         table ignore-case)))
                 (multiple-value-bind (symbol present) (when key (el-find-symbol key (el-obarray table)))
                   (cond ((or plain (and epoch (eql epoch (miricl-threads::%thread 18))))
                          (when present (test-symbol symbol))
                          (when (and key (not fold)) (return-from el-complete nil)))
                         (t
                          ;; A peer can replace the input storage or obarray
                          ;; during conversion, even if conversion failed.
                          (multiple-value-setq (fold patterns) (el-completion-settings))
                          (when fold (scan nil)))))
                 (scan fold))))
            (symbols (el-map-obarray (lambda (s) (candidate s s)) table))
            ((hash-table-p table)
             (el-maphash (lambda (key value) (candidate key key value)) table))
            (t
             (el-list-length table)
             ;; Callbacks can modify the collection while it is being traversed.
             (dolist (item (if predicate (copy-list table) table))
               (candidate (if (consp item) (car item) item) item)))))
    (cond (action (nreverse matches))
          ((null best) nil)
          ((and unique (el-string-equal best input)) t)
          (t (el-subseq best 0 size)))))

(def-el "try-completion" (string collection &optional predicate)
  (el-complete string collection predicate nil))
(def-el "test-completion" (string collection &optional predicate)
  (el-complete string collection predicate (el-intern "lambda")))
(def-el "all-completions" (string collection &optional predicate)
  (el-complete string collection predicate t))

;; Before scoring a case-sensitive candidate, Emacs 31.1 checks for
;; a subsequence in the first SCHARS bytes of each string. Those byte
;; bounds affect which multibyte candidates reach the character matcher.
(defun el-flex-byte-subsequence-p (pat str)
  (let ((p (el-internal-bytes pat)) (s (el-internal-bytes str))
        (m (length pat)) (i 0))
    (loop for j below (length str)
          when (= (el-string-code p i) (el-string-code s j))
            do (when (= (incf i) m) (return t)))))

;; The flex style in minibuffer.el uses the modified Gotoh cost from
;; minibuf.c. It also needs the character positions for highlighting.
(def-el "completion--flex-cost-gotoh" (pat str)
  (setq pat (el-check-string pat) str (el-check-string str))
  (let ((m (length pat)) (n (length str))
        (cases (and (el-value (el-intern "completion-ignore-case")) (el-current-cases))))
    (when (and (<= 1 m n) (or cases (el-flex-byte-subsequence-p pat str)))
      (let ((pattern (make-array m))
            (costs (make-array (1+ m) :initial-element nil))
            (gaps (make-array (1+ m) :initial-element nil))
            (paths (make-array (1+ m) :initial-element nil))
            (matched 0) best matches)
        (flet ((code (text i)
                 (let ((c (el-string-code text i)))
                   (if cases (el-simple-case c t cases) c))))
          (dotimes (i m) (setf (aref pattern i) (code pat i)))
          (setf (aref costs 0) 0)
          ;; Each slot is a prefix length. Advance one column at a time,
          ;; longest prefix first so that the diagonal cost is still live.
          ;; Skip prefixes that cannot fit in the remaining characters.
          (loop for j below n
                for c = (code str j)
                for first = (max 1 (- (1+ j) (- n m)))
                while (<= first (1+ matched)) do
            (loop for i downfrom (min m (1+ matched)) to first
                  for gap = (aref gaps i)
                  for match = (and (= c (aref pattern (1- i))) (aref costs (1- i)))
                  do (cond
                       ((and match (or (not gap) (< match gap)))
                        ;; Backtracking picks the latest match strictly
                        ;; cheaper than a gap. Share its reversed prefix.
                        (setf (aref paths i) (cons j (aref paths (1- i)))
                              (aref costs i) match
                              (aref gaps i) (if gap (min (+ match 10) (1+ gap)) (+ match 10))
                              matched (max matched i))
                        (when (and (= i m) (or (null best) (< match best)))
                          (setq best match matches (aref paths i))))
                       (gap
                        (setf (aref costs i) gap (aref gaps i) (1+ gap)))))
            ;; A leading gap costs half as much as an internal gap,
            ;; regardless of its length.
            (setf (aref costs 0) 5)))
        (and matches (cons best (nreverse matches)))))))
