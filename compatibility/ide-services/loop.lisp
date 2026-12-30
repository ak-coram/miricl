;;;; LOOP syntax for interactive editors. Each frontend supplies its own
;;;; token accessors. The grammar neither reads the source nor expands it.
(defpackage #:miricl-editor-loop
  (:use #:cl)
  (:export #:parse-clauses #:completion #:keyword-help))
(in-package #:miricl-editor-loop)

;; LOOP keywords are recognized by symbol name, independently of package.
;; Classify only in keyword positions. In (loop for collect in xs collect
;; collect), for example, the variable and its use are ordinary operands.
(defvar *loop-words*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (key '(:named :for :as :with :and :of-type :fixnum :float :t :nil
                   :integer :number :single-float :double-float :short-float :long-float
                   :from :upfrom :downfrom :to :upto :downto :above :below :by
                   :in :on :across := :then :being :each :the :of :using
                   :hash-key :hash-keys :hash-value :hash-values
                   :symbol :symbols :present-symbol :present-symbols
                   :external-symbol :external-symbols
                   :when :unless :if :else :end :do :doing :initially :finally
                   :repeat :while :until :always :never :thereis :return
                   :collect :collecting :append :appending :nconc :nconcing :into
                   :count :counting :sum :summing :maximize :maximizing :minimize :minimizing))
      (setf (gethash (symbol-name key) table) key))
    table))

(defun parse-clauses (args text-of kind-of &key cursor report checkpoint bindings)
  ;; A lint pass returns expression positions only after recognizing the
  ;; whole syntax. For cursor queries stop before the current operand and
  ;; return the possible next keywords, spelling and preceding bindings.
  ;; BINDINGS asks for groups of binding sites between expressions.
  ;; Each group is visible to the following expressions, including THEN.
  (let ((forms nil) (previous nil) (lookahead nil) (steps 0) (updates nil)
        (implicit nil) (destinations nil) (prologue t)
        (choices nil) (style nil) (variables nil) (group nil))
    (labels
        ((atom-text (node) (when node (funcall text-of node)))
         (kind (node) (funcall kind-of node))
         (compound-p (node) (member (kind node) '(:list :empty-list :quoted :function)))
         (at-cursor ()
           (when (and args (funcall cursor (first args))) (setf args nil)))
         (offer (keywords)
           (dolist (key keywords) (pushnew key choices)))
         (selectable ()
           (offer '(:do :doing :return :when :unless :if
                    :collect :collecting :append :appending :nconc :nconcing
                    :count :counting :sum :summing :maximize :maximizing :minimize :minimizing)))
         (binding (node)
           (let ((text (atom-text node)))
             (when (and text (plusp (length text))
                        (not (find-if (lambda (c) (find c "#:|\\")) text))
                        (not (string-equal text "nil")) (not (string-equal text "t"))
                        (not (digit-char-p (char text 0))))
               (push node group))))
         (issue (node message &optional (code "loop-clause"))
           (if cursor
               (return-from parse-clauses (values choices style variables))
               (funcall report node code message))
           (return-from parse-clauses nil))
         (word ()
           ;; A reader label reference can stand for a clause keyword.
           (when (and args (eq (kind (first args)) :opaque)) (return-from parse-clauses nil))
           (or lookahead
               (setf lookahead
                     (let ((text (atom-text (first args))))
                       (when text
                         (when (or (find #\| text) (find #\\ text)) (return-from parse-clauses nil))
                         (let* ((colon (position #\: text :from-end t))
                                (name (if colon (subseq text (1+ colon)) text)))
                           (gethash (string-upcase name) *loop-words* :unknown)))))))
         (take ()
           (unless args (issue previous "Expected another operand in this LOOP clause."))
           (when (and (zerop (logand (incf steps) 255)) checkpoint) (funcall checkpoint))
           (setf previous (pop args))
           (when cursor
             (when (or (equal (atom-text previous) ".")
                       (eq (kind previous) :opaque))
               (return-from parse-clauses nil))
             (when lookahead (setf style (atom-text previous)))
             (at-cursor))
           (setf lookahead nil)
           previous)
         (accept (key)
           ;; Each optional transition at the cursor is a valid completion.
           (cond ((and cursor (not args)) (pushnew key choices) nil)
                 ((eq key (word)) (take))))
         (expression ()
           (let ((node (take))) (unless cursor (push node forms))))
         (optional-type ()
           (cond ((accept :of-type) (take))
                 ((and args (eq :empty-list (kind (first args))))
                  (take)) ; () is also NIL
                 ((member (word) '(:fixnum :float :t :nil :integer :number :single-float
                                    :double-float :short-float :long-float))
                  (take))))
         (arithmetic ()
           ;; Any order is legal. FROM and TO are neutral about direction.
           (let ((seen nil) (up nil) (down nil))
             (loop for key = (word)
                   for role = (case key
                                ((:from :upfrom :downfrom) :start)
                                ((:to :upto :below :downto :above) :limit)
                                (:by :step))
                   while role do
               (let ((site (take)))
                 (when (member role seen)
                   (issue site "Specify the LOOP start, limit and step at most once each." "loop-range"))
                 (push role seen)
                 (case key
                   ((:upfrom :upto :below) (setf up site))
                   ((:downfrom :downto :above) (setf down site)))
                 (when (and up down)
                   (issue site "LOOP cannot step both up and down." "loop-range"))
                 (expression)))
             (when (and cursor (not args))
               (unless (member :start seen)
                 (offer '(:from))
                 (unless up (offer '(:downfrom)))
                 (unless down (offer '(:upfrom))))
               (unless (member :limit seen)
                 (offer '(:to))
                 (unless up (offer '(:downto :above)))
                 (unless down (offer '(:upto :below))))
               (unless (member :step seen) (offer '(:by))))
             (when (and down (not (member :start seen)))
               (issue down "Descending LOOP ranges need a FROM or DOWNFROM value." "loop-range"))))
         (iterator ()
           (unless (or (accept :each) (accept :the))
             (if args (return-from parse-clauses nil)
                 (issue previous "Expected EACH or THE after LOOP BEING.")))
           (when (and cursor (not args))
             (offer '(:hash-key :hash-keys :hash-value :hash-values
                      :symbol :symbols :present-symbol :present-symbols
                      :external-symbol :external-symbols)))
           (let ((kind (word)) (site (take)))
             (cond ((member kind '(:hash-key :hash-keys :hash-value :hash-values))
                    (unless (or (accept :in) (accept :of))
                      (issue site "Expected IN or OF and a hash table."))
                    (expression)
                    (when (accept :using)
                      (let ((spec (take))) (when bindings (push (cons :using spec) group)))))
                   ((member kind '(:symbol :symbols :present-symbol :present-symbols
                                   :external-symbol :external-symbols))
                    (when (or (accept :in) (accept :of)) (expression)))
                   (t (return-from parse-clauses nil)))))
         (driver (with)
           (let ((site (take)))
             (cond (cursor (binding site)) (bindings (push site group))))
           (optional-type)
           (when (and cursor (not with) (not args))
             (offer '(:from :upfrom :downfrom :to :upto :below :downto :above :by)))
           (cond (with (when (accept :=) (expression)))
                 ((or (accept :in) (accept :on)) (expression) (when (accept :by) (expression)))
                 ((accept :across) (expression))
                 ((accept :=) (expression)
                  (when (accept :then) (if bindings (push (take) updates) (expression))))
                 ((accept :being) (iterator))
                 ((member (word) '(:from :upfrom :downfrom :to :upto :below :downto :above :by))
                  (arithmetic))
                 ((eq (word) :unknown) (return-from parse-clauses nil))
                 (t (issue previous "Expected a LOOP iteration clause such as IN, FROM or ACROSS."))))
         (result-kind (site kind)
           (let* ((dest (when (and (not (eq kind :test)) (accept :into)) (take)))
                  (name (atom-text dest))
                  ;; Only compare unambiguous spellings of interned variables.
                  (key (and name (not (find-if (lambda (c) (find c "#:|\\")) name))
                            (string-upcase name)))
                  (old (if dest (and key destinations (gethash key destinations)) implicit)))
             (when (and cursor dest) (binding dest))
             (when (and bindings dest (not old)) (push dest group))
             (when (and old (not (eq old kind)))
               (issue site "Use separate INTO variables for incompatible LOOP results." "loop-result"))
             (cond ((not dest) (setf implicit kind))
                   (key (unless destinations (setf destinations (make-hash-table :test 'equal)))
                        (setf (gethash key destinations) kind)))))
         (action (depth)
           ;; Clause nesting is independent of the scanner's parenthesis depth.
           (when (> depth 32) (return-from parse-clauses nil))
           (when (and cursor (not args)) (selectable))
           (unless args (issue previous "Expected an action in this LOOP conditional."))
           (let ((key (word)) (site (take)))
             (case key
               ((:initially :finally :do :doing)
                (unless (and args (compound-p (first args)))
                  (when (and args (eq (kind (first args)) :opaque)) (return-from parse-clauses nil))
                  (issue site "Expected a compound form after this LOOP keyword."))
                (loop while (and args (compound-p (first args))) do (expression)))
               ((:repeat :while :until :return) (expression))
               ((:always :never :thereis) (expression) (result-kind site :test))
               ((:collect :collecting :append :appending :nconc :nconcing)
                (expression) (result-kind site :list))
               ((:sum :summing :count :counting :maximize :maximizing :minimize :minimizing)
                (expression) (result-kind site :number) (optional-type))
               ((:if :when :unless)
                (expression)
                (action (1+ depth))
                (loop while (accept :and) do (action (1+ depth)))
                (when (accept :else)
                  (action (1+ depth))
                  (loop while (accept :and) do (action (1+ depth))))
                (accept :end))
               ((:and :else :end) (issue site "Unexpected LOOP conditional keyword."))
               (otherwise
                (when (compound-p site)
                  (issue site "Expected a LOOP clause keyword. Use DO to evaluate this form."))
                (return-from parse-clauses nil))))))
      (when cursor (at-cursor))
      (when (and args (compound-p (first args)))
        (return-from parse-clauses (when (and (not cursor) (every #'compound-p args)) args)))
      (when (accept :named) (take))
      (loop for key = (word) while args do
        (if (member key '(:for :as :with))
            (progn (take) (driver (eq key :with))
                   (loop while (accept :and) do (driver (eq key :with))))
            (progn (unless (eq key :initially) (setf prologue nil))
                   (action 0)))
        ;; Parallel drivers become visible together. Do not offer their
        ;; names in their own initializer expressions.
        (when group
          (if bindings
              (progn
                (push (cons :bindings (nreverse group)) forms)
                (setf forms (nconc updates forms) updates nil))
              (setf variables (nconc group variables)))
          (setf group nil)))
      (when cursor
        (when prologue (offer '(:for :as :with :repeat)))
        (offer '(:initially :finally :while :until))
        (when (or (not implicit) (eq implicit :test)) (offer '(:always :never :thereis)))
        (selectable)
        (return-from parse-clauses (values choices style variables)))
      (nreverse forms))))

(defun keyword-help (word)
  (case word
    (:named "Give the loop a block name for RETURN-FROM.")
    ((:for :as) "Bind and step an iteration variable or destructuring pattern.")
    (:with "Bind a variable before iteration, optionally with = form.")
    (:of-type "Supply a type specifier for the variable.")
    (:and "Join parallel bindings or actions of the same conditional branch.")
    (:in "Iterate over list elements or specify the table or package to traverse.")
    (:on "Iterate over successive tails of a list.")
    (:across "Iterate over the elements of a vector.")
    (:from "Supply the starting value of a numeric range.")
    (:upfrom "Count up from this starting value.")
    (:downfrom "Count down from this starting value.")
    (:to "Set an inclusive bound.")
    (:upto "Count up to this bound, inclusive.")
    (:downto "Count down to this bound, inclusive.")
    (:above "Count down, excluding this lower bound.")
    (:below "Count up, excluding this upper bound.")
    (:by "Supply a positive step size or a list stepping function.")
    (:= "Supply the initial value.")
    (:then "Compute the next value after the initial iteration.")
    (:being "Traverse a hash table or package with EACH or THE.")
    ((:each :the) "Choose a hash table or package iteration path.")
    ((:hash-key :hash-keys) "Visit each hash key.")
    ((:hash-value :hash-values) "Visit each hash value.")
    ((:symbol :symbols) "Visit all symbols accessible in a package.")
    ((:external-symbol :external-symbols) "Visit external symbols of a package.")
    ((:present-symbol :present-symbols) "Visit symbols present in a package.")
    (:of "Supply the hash table or package to traverse.")
    (:using "Bind the other half of a hash entry with (hash-key var) or (hash-value var).")
    (:initially "Run one or more compound forms before iteration.")
    (:finally "Run one or more compound forms on normal termination.")
    ((:do :doing) "Evaluate one or more compound forms on each iteration.")
    ((:if :when) "Perform an action when the test succeeds.")
    (:unless "Perform an action when the test fails.")
    (:else "Start the alternative branch of a conditional.")
    (:end "Close the innermost conditional.")
    (:while "Continue while the test succeeds.")
    (:until "Stop when the test succeeds.")
    (:repeat "Limit the number of iterations.")
    (:always "Return NIL on the first failure, otherwise T.")
    (:never "Return NIL on the first success, otherwise T.")
    (:thereis "Return the first true result, otherwise NIL.")
    (:return "Exit immediately with the values of a form.")
    ((:collect :collecting) "Gather successive values in a list.")
    ((:append :appending) "Concatenate successive lists without modifying them.")
    ((:nconc :nconcing) "Destructively concatenate successive lists.")
    ((:sum :summing) "Add successive values.")
    ((:count :counting) "Count true results.")
    ((:maximize :maximizing) "Keep the greatest value.")
    ((:minimize :minimizing) "Keep the least value.")
    (:into "Accumulate in a named variable.")))

(defun completion (preceding)
  "Return the next LOOP keywords, example spelling and visible variables.
PRECEDING is the raw argument prefix from an editor, excluding the token
at the cursor. Only inspect the outer spine, leaving nested forms intact."
  (when (and (ignore-errors (list-length preceding))
             (every (lambda (item) (or (listp item) (stringp item))) preceding))
    (parse-clauses preceding
                   (lambda (item) (when (stringp item) item))
                   (lambda (item) (cond ((null item) :empty-list)
                                        ((consp item) :list) (t :atom)))
                   :cursor (constantly nil))))
