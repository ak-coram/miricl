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
               (unless (and key (not property) (stringp compared)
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

(defun el-complete (input table predicate action)
  (unless (el-string-p input) (el-wrong-type "stringp" input))
  (let ((fold (el-value (el-intern "completion-ignore-case")))
        (patterns (el-value (el-intern "completion-regexp-list")))
        (test (eq action (el-intern "lambda")))
        (symbols (el-obarray-p table)) (unique t) best size matches)
    (el-list-length patterns)
    (setq patterns (copy-list patterns))
    (dolist (pattern patterns)
      (unless (el-string-p pattern) (el-wrong-type "stringp" pattern)))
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
             (matches-patterns-p (name)
               ;; Pass the case table directly as in GNU match_regexps.
               ;; A predicate can change the table or a pattern between candidates.
               (dolist (pattern patterns t)
                 (let* ((text (el-string-data name)) (end (length text)))
                   (multiple-value-bind (program groups syntax minimum leading) (el-regexp-parse pattern)
                     (unless (el-match-regexp-program program groups syntax minimum leading
                                                      (and fold (el-current-cases))
                                                      text 0 nil 0 end nil nil nil)
                       (return nil))))))
             (test-symbol (symbol)
               ;; GNU tests the input spelling and returns the predicate's
               ;; value, even when the lookup found a case variant.
               (return-from el-complete
                 (and (or (not patterns) (matches-patterns-p input))
                      (if predicate (el-funcall predicate symbol) t))))
             (candidate (key object &optional value)
               (when (or (el-string-p key) (symbolp key))
                 (let ((text (if (symbolp key) (el-symbol-name key) key)))
                   (when (and (or (not test) (= (el-length input) (el-length text)))
                              (or symbols (el-completion-prefix-p input text fold))
                              (or (not patterns) (matches-patterns-p text))
                              (or (null predicate)
                                  (if (hash-table-p table) (el-funcall predicate key value)
                                      (el-funcall predicate object))))
                     (cond (test (return-from el-complete t))
                           ;; As in symbol-name, don't expose a package or
                           ;; obarray key to destructive string operations.
                           (action (push (if (or symbols (symbolp key)) (copy-seq text) text) matches))
                           (t (merge-match text))))))))
      (cond ((and symbols test)
             ;; Look up the exact spelling first. Intern-soft would expand
             ;; shorthands and cannot distinguish a hit on nil from a miss.
             (let ((text (el-string-data input)))
               (when (stringp text)
                 (multiple-value-bind (symbol present) (el-find-symbol text (el-obarray table))
                   (when present (test-symbol symbol)))
                 (unless fold (return-from el-complete nil)))
               ;; Folded misses, raw bytes and wide strings still need the
               ;; live Emacs character comparison.
               (el-map-completion-symbols
                input (lambda (name symbol)
                        (when (= (length name) (length text)) (test-symbol symbol)))
                table fold)))
            (symbols (el-map-completion-symbols input #'candidate table fold))
            ((hash-table-p table)
             (el-maphash (lambda (key value) (candidate key key value)) table))
            ((and table (el-function-p table))
             (return-from el-complete (el-funcall table input predicate action)))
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
