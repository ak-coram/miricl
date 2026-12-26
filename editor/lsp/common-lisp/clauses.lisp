;;;; Syntax inside verified CL:LOOP and CL:FORMAT calls. Never expand a
;;;; macro, invoke a reader or run a formatter to check an editor buffer.
(in-package #:miricl-lsp)

(defun loop-item-kind (node)
  (when node
    (if (and (eq (node-kind node) :list) (null (parts node))) :empty-list (node-kind node))))

(defun lint-loop (doc args)
  (declare (ignore doc))
  (miricl-editor-loop:parse-clauses args #'atom-text #'loop-item-kind
                                     :report #'lint-finding :checkpoint #'checkpoint))

(defun loop-prefix (form point)
  (miricl-editor-loop:parse-clauses
   (rest (parts form)) #'atom-text #'loop-item-kind :checkpoint #'checkpoint
   :cursor (lambda (node) (or (>= (node-start node) point) (at-point-p node point)))))

(defun loop-variables (form point)
  (nth-value 2 (loop-prefix form point)))

(defun loop-completions (session doc point path)
  (let* ((site (first path)) (atom (atom-text site))
         (form (if atom (second path) site))
         (outer (if atom (third path) (second path)))
         (head (first (parts form))) (op (atom-text head))
         (start (if atom (node-start site) point)))
    ;; The common path is an ordinary symbol query. Check the spelling
    ;; before consulting package visibility and lexical bindings.
    (unless (and op (eq (node-kind form) :list) (not (eq head site))
                 (>= point (node-end head))
                 (string-equal op "LOOP" :start1 (1+ (or (position #\: op :from-end t) -1)))
                 (not (find #\| op)) (not (find #\\ op))
                 (not (find #\| atom)) (not (find #\\ atom))
                 (not (position #\: atom :start (if atom 1 0)))
                 (not (and outer (eq :function (node-kind outer))))
                 (standard-loop-p session doc path form))
      (return-from loop-completions nil))
    (multiple-value-bind (choices style) (loop-prefix form point)
      (when choices
        (let* ((prefix (subseq (document-text doc) start point))
               (colon (eql 0 (position #\: prefix)))
               (offset (if colon 1 0)) (size (- (length prefix) offset))
               (sample (if (zerop size) (or style op) prefix))
               (keyword (or colon (and (zerop size) (eql 0 (position #\: sample)))))
               (range (span session doc start (if atom (node-end site) point)))
               (items (js:array)) (found nil))
          (dolist (key (nreverse choices))
            (let ((name (symbol-name key)))
              (when (and (<= size (length name)) (string-equal prefix name :start1 offset :end2 size))
                (let* ((text (display-name name sample))
                       (label (if keyword (concatenate 'string ":" text) text)))
                  (setf found t)
                  (js:invoke items "push"
                             (js:object "label" label "kind" 14
                                        "documentation" (miricl-editor-loop:keyword-help key)
                                        "textEdit" (js:object "range" range "newText" label)))))))
          (when found (js:object "isIncomplete" nil "items" items)))))))

(defun format-control (site supplied &optional point)
  ;; A cursor query succeeds only at a directive introducer reached by
  ;; parsing the prefix. This excludes ~~ and literal tildes in parameters
  ;; and user directive names. A FORMATTER has no known argument count.
  (let* ((text (and site (eq (node-kind site) :string)
                    (or point (not (node-incomplete site))) (node-text site)))
         (mark (and text (position #\~ text))))
    (unless mark (return-from format-control nil))
    ;; Walk raw string offsets so escapes and non-BMP characters still select
    ;; the directive in the editor. NIL means the outer argument cursor has
    ;; become data-dependent. Continue checking delimiter structure in that case.
    (let ((limit (if point (- point (node-start site)) (1- (length text)))) (i 0) (stack nil)
          (used (when supplied 0)) (short nil))
      (labels
          ((issue (message &optional (start mark) (end i) (code "format-control"))
             (unless point
               (lint-finding site code message :start (+ (node-start site) start)
                             :end (+ (node-start site) end)))
             (return-from format-control nil))
           (next ()
             (when (and (< i limit) (char= (char text i) #\\)) (incf i))
             (when (>= i limit) (issue "Incomplete FORMAT directive."))
             (prog1 (char text i) (incf i)))
           (consume (count)
             (when (and used (> (incf used count) supplied))
               ;; Prefer a structural problem to a shortage caused by it.
               (unless short (setf short (list mark i used)))
               (setf used nil)))
           (directive ()
             (let ((c (next)) (parameters nil) (variables 0) (colon nil) (at nil))
               ;; Only V consumes data. Never materialize numeric parameters.
               (loop
                 (cond ((find c "vV") (incf variables) (setf c (next)))
                       ((char= c #\#) (setf c (next)))
                       ((char= c #\') (next) (setf c (next)))
                       ((or (find c "+-") (digit-char-p c))
                        (when (find c "+-")
                          (setf c (next))
                          (unless (digit-char-p c)
                            (issue "Expected digits after a FORMAT parameter sign.")))
                        (loop while (digit-char-p c) do (setf c (next))))
                       ((char/= c #\,) (return)))
                 (setf parameters t)
                 (unless (char= c #\,) (return))
                 (setf c (next)))
               (loop while (find c ":@") do
                 (cond ((char= c #\:) (when colon (issue "Repeated FORMAT modifier.")) (setf colon t))
                       (t (when at (issue "Repeated FORMAT modifier.")) (setf at t)))
                 (setf c (next)))
               (setf c (char-upcase c))
               (consume variables)
               (cond
                 ((find c "ASWCDBOXRFEG$") (consume 1))
                 ((find c "%&|~TI_"))
                 ((member c '(#\Return #\Newline)))
                 ((or (char= c #\P) (char= c #\*))
                  (when used
                    (cond ((and (char= c #\*) parameters) (setf used nil))
                          (colon
                           (when (zerop used)
                             (issue "This FORMAT directive needs a previous argument."
                                    mark i "format-arguments"))
                           (when (char= c #\*) (decf used)))
                          ((and at (char= c #\*)) (setf used 0))
                          (t (consume 1)))))
                 ((char= c #\/)
                  ;; A callback name can contain arbitrary literal tildes.
                  (loop until (char= (next) #\/))
                  (consume 1))
                 ((char= c #\?) (consume (if at 1 2)) (when at (setf used nil)))
                 ((find c "{[<(")
                  (let ((close (char "}]>)" (position c "{[<("))))
                    (when (and (char= c #\{) (not at)) (consume 1))
                    (when (and (char= c #\[) (not parameters)) (consume 1))
                    (push (list close mark i (and (char= c #\{) (not at) used)) stack)
                    (unless (char= c #\() (setf used nil))))
                 ((find c "}]>)")
                  (let ((frame (pop stack)))
                    (unless (eql c (first frame)) (issue "Mismatched closing FORMAT directive."))
                    ;; Ordinary iteration has its own argument list. An empty
                    ;; body takes its control as a separate outer argument.
                    (when (char= c #\})
                      (setf used (fourth frame))
                      (when (= mark (third frame)) (consume 1)))))
                 ((char= c #\;)
                  (unless (member (caar stack) '(#\] #\>))
                    (issue "FORMAT clause separator outside a conditional or justification.")))
                 ((char= c #\^) (setf used nil))
                 (t (return-from format-control nil))))))
        (loop while mark do
          (setf i (1+ mark))
          (when (and point (>= i limit)) (return-from format-control (= i limit)))
          (directive)
          (setf mark (position #\~ text :start i)))
        (when stack
          (let ((frame (first stack)))
            (issue (format nil "Expected ~~~C to close this FORMAT directive." (first frame))
                   (second frame) (third frame))))
        (when short
          (issue (format nil "FORMAT needs at least ~D data argument~:P but received ~D."
                         (third short) supplied)
                 (first short) (second short) "format-arguments"))))))

(defun format-completions (session doc point path)
  (let* ((site (first path)) (form (second path)) (items (parts form)))
    (when (and (> point (node-start site))
               (char= (char (document-text doc) (1- point)) #\~)
               (or (and (eq site (third items)) (standard-call-p session doc path form "FORMAT"))
                   (and (eq site (second items)) (standard-call-p session doc path form "FORMATTER")))
               (format-control site nil point))
      (let ((items (js:array)) (range (span session doc (1- point) point)))
        (loop for (name help) in '(("~A" "Print for human readers, as with PRINC.")
                                   ("~S" "Print with escapes, as with PRIN1.")
                                   ("~W" "Print with the current printer controls.")
                                   ("~D" "Print a decimal integer.")
                                   ("~X" "Print a hexadecimal integer.")
                                   ("~B" "Print a binary integer.")
                                   ("~F" "Print a number in fixed-point notation.")
                                   ("~C" "Print a character.")
                                   ("~%" "Start a new line.")
                                   ("~&" "Start a fresh line if necessary.")
                                   ("~~" "Write a literal tilde.")) do
          (js:invoke items "push" (js:object "label" name "kind" 14 "documentation" help
                                             "textEdit" (js:object "range" range "newText" name))))
        (js:object "isIncomplete" nil "items" items)))))
