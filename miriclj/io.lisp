;;;; Clojure character streams and guest filesystem I/O.
(in-package #:miriclj)

(defun clj-output-stream (&optional (out (read-var-key 'miriclj.user::|clojure.core/*out*|)))
  (cond ((eq out :standard-output) *standard-output*)
        ((eq out :error-output) *error-output*)
        ((and (streamp out) (open-stream-p out) (output-stream-p out)) out)
        (t (raise-clj :io "Expected an open character output stream"))))

(defun clj-read-line (stream)
  ;; Stop at CR, LF or CRLF without consuming the next line. Distinguish
  ;; an empty line from EOF and keep a final unterminated line.
  (let ((first (read-char stream nil nil)))
    (when first
      (with-output-to-string (out)
        (loop for ch = first then (read-char stream nil nil) while ch do
          (case ch
            (#\Newline (return))
            (#\Return
             (when (eql #\Newline (peek-char nil stream nil nil)) (read-char stream))
             (return))
            (t (write-char ch out))))))))

(defun clj-input-stream (&optional (in (read-var-key 'miriclj.user::|clojure.core/*in*|)))
  (let ((stream (if (eq in :standard-input) *standard-input* in)))
    (unless (and (streamp stream) (open-stream-p stream) (input-stream-p stream))
      (raise-clj :io "Expected an open character input stream"))
    stream))

(defcore "read-line" (0 0) ()
  (handler-case (clj-read-line (clj-input-stream))
    (clj-error (condition) (error condition))
    (error (condition) (raise-clj :io "Cannot read line: ~A" condition))))

(defun read-stream-value (args spelling)
  (let* ((arity (length args))
         (options (cond ((= arity 2) (first args))
                        ((and (>= arity 3) (not (truthy-p (second args))))
                         (assoc-pair nil (keyword-value "eof") (third args)))))
         (stream (cond ((zerop arity) (clj-input-stream))
                       ((= arity 2) (clj-input-stream (second args)))
                       (t (clj-input-stream (first args)))))
         (text (make-array 64 :element-type 'character :fill-pointer 0 :adjustable t))
         (reader (make-source-reader text "<stream>")))
    (setf (source-reader-stream reader) stream)
    (handler-case
        (let ((value (read-code-value reader options)))
          (if spelling (make-data :vector (list value (trim-text text t t))) value))
      (clj-error (condition) (error condition))
      (error (condition) (raise-clj :io "Cannot read input: ~A" condition)))))

(defcore "read" (0 4) (&rest args) (read-stream-value args nil))
(defcore "read+string" (0 4) (&rest args) (read-stream-value args t))

(defcore "disassemble" (1 2) (value &optional (argument-count nil supplied))
  (when (and supplied (not (and (clj-integer-p argument-count)
                                (>= (integer-magnitude argument-count) 0))))
    (raise-clj :argument "disassemble requires a nonnegative integer argument count"))
  (let ((function (if (clj-var-p value) (var-value value) value))
        (*standard-output* (clj-output-stream)))
    (cond
      ((clj-function-p function)
       (let ((fixed (clj-function-fixed function))
             (variadic (clj-function-variadic function))
             (limit (clj-function-limit function)))
         (flet ((show (worker arity suffix)
                  (format t "~&; Arity ~D~A~%" arity suffix)
                  (cl:disassemble worker)))
           (if supplied
               (let* ((count (integer-magnitude argument-count)) (entry (assoc count fixed)))
                 (cond (entry (show (cdr entry) count ""))
                       ((and variadic (>= count limit)) (show variadic limit "+"))
                       (t (raise-clj :arity "~A has no arity accepting ~D arguments"
                                     (or (clj-function-name function) "Function") count))))
               (progn
                 (dolist (entry (reverse fixed)) (show (cdr entry) (car entry) ""))
                 (when variadic (show variadic limit "+")))))))
      ((and (functionp function) (not (implements-owner-p function "clojure.lang.IFn")))
       (when supplied (raise-clj :argument "This function has no Clojure arity information"))
       (cl:disassemble function))
      ((unbound-root-p function)
       (raise-clj :unbound-var "Cannot disassemble unbound Var ~A" (unbound-root-qualified-name function)))
      (t (raise-clj :type "disassemble expects a function or a Var containing a function"))))
  nil)

(defun captured-output (thunk)
  (with-output-to-string (sink)
    (call-with-var-bindings (list (cons (var-at-key 'miriclj.user::|clojure.core/*out*|) sink)) thunk)))

(defun string-input (text thunk)
  (with-input-from-string (stream (require-text text))
    (call-with-var-bindings (list (cons (var-at-key 'miriclj.user::|clojure.core/*in*|) stream)) thunk)))

(defun print-limit (key)
  (let ((value (read-var-key key)))
    (when value
      (unless (and (clj-integer-p value) (not (minusp (integer-magnitude value))))
        (raise-clj :argument "~A expects a nonnegative integer or nil" (symbol-name key)))
      (integer-magnitude value))))

(defun print-readably-p () (truthy-p (read-var-key 'miriclj.user::|clojure.core/*print-readably*|)))
(defun print-dup-p () (truthy-p (read-var-key 'miriclj.user::|clojure.core/*print-dup*|)))

(defun print-layout (readably dup)
  (list nil :plain t
        :level (unless dup (print-limit 'miriclj.user::|clojure.core/*print-level*|))
        :length (unless dup (print-limit 'miriclj.user::|clojure.core/*print-length*|))
        :meta (or dup (and readably (truthy-p (read-var-key 'miriclj.user::|clojure.core/*print-meta*|))))
        :namespace-maps (truthy-p (read-var-key 'miriclj.user::|clojure.core/*print-namespace-maps*|))
        :dup dup :printer (if dup (read-var-key 'miriclj.user::|clojure.core/print-dup|)
                              (read-var-key 'miriclj.user::|clojure.core/print-method|))))

(defun default-print (value writer dup)
  ;; A direct call to a default method skips dispatch for this value
  ;; only. Elements still select their own methods.
  (let ((readably (or dup (print-readably-p))))
    (write-clj-value value (clj-output-stream writer) readably nil 0 (print-layout readably dup) t))
  nil)

(defvar *default-print-method* (lambda (value writer) (default-print value writer (print-dup-p))))
(defvar *default-print-dup* (lambda (value writer) (default-print value writer t)))
(install-var "miriclj.internal" "default-print-method" *default-print-method*)
(install-var "miriclj.internal" "default-print-dup" *default-print-dup*)
(install-var "miriclj.internal" "print-simple"
  (lambda (value writer)
    (let* ((stream (clj-output-stream writer)) (dup (print-dup-p)) (readably (or dup (print-readably-p))))
      (write-clj-metadata value stream readably 0 (print-layout readably dup))
      (write-string (scalar-text-value value) stream))
    nil))

(defun custom-print-method (value stream options)
  ;; Leave default traversal in the writer, including its current depth.
  ;; Check the live method table on each element, including after a lazy
  ;; sequence or a custom method has run arbitrary code.
  (let ((multi (getf options :printer))
        (default (if (getf options :dup) *default-print-dup* *default-print-method*)))
    (unless (clj-multifn-p multi) (return-from custom-print-method multi))
    (let ((methods (car (clj-multifn-tables multi))))
      (unless (and (= 1 (value-count methods)) (eq default (map-get methods (clj-multifn-default multi) nil)))
        (let ((method (require-multimethod multi (invoke-value-2 (clj-multifn-dispatch multi) value stream))))
          (unless (eq method default) method))))))

(defun print-arguments (xs readably newline)
  (let* ((stream (clj-output-stream)) (dup (print-dup-p)) (layout (print-layout readably dup)))
    (flet ((emit ()
             (loop for (x . more) on xs do
               (write-clj-value x stream (or readably dup) nil 0 layout)
               (when more (write-char #\Space stream)))))
      ;; A custom method can call print-method directly on a child.
      (if (and (not readably) (print-readably-p))
          (call-with-var-bindings (list (cons (var-at-key 'miriclj.user::|clojure.core/*print-readably*|) :false))
                                  #'emit)
          (emit)))
    (when newline
      (terpri stream)
      (when (truthy-p (read-var-key 'miriclj.user::|clojure.core/*flush-on-newline*|)) (finish-output stream))))
  nil)

(defcore "pr" (0 nil) (&rest xs) (print-arguments xs (print-readably-p) nil))
(define-var "clojure.core/pr" (assoc-pair nil (keyword-value "dynamic") t) (core-function "pr"))
(defcore "print" (0 nil) (&rest xs) (print-arguments xs nil nil))
(defcore "prn" (0 nil) (&rest xs) (print-arguments xs (print-readably-p) t))
(defcore "println" (0 nil) (&rest xs) (print-arguments xs nil t))
(defcore "newline" (0 0) () (terpri (clj-output-stream)) nil)
(defcore "flush" (0 0) () (finish-output (clj-output-stream)) nil)
(defcore "pr-str" (0 nil) (&rest xs)
  (captured-output (lambda () (print-arguments xs (print-readably-p) nil))))
(defcore "print-str" (0 nil) (&rest xs)
  (captured-output (lambda () (print-arguments xs nil nil))))
(defcore "prn-str" (0 nil) (&rest xs)
  (captured-output (lambda () (print-arguments xs (print-readably-p) t))))
(defcore "println-str" (0 nil) (&rest xs)
  (captured-output (lambda () (print-arguments xs nil t))))

(defun pprint-options (options js)
  ;; Normalize both calling conventions before converting even the root.
  ;; Never intern an arbitrary argument as a Common Lisp keyword.
  (let ((plist nil))
    (flet ((add (key value)
             (unless (and (named-value-p key) (eq :keyword (named-value-kind key)))
               (raise-clj :argument "pprint expects keyword/value pairs or a single map"))
             (let* ((name (named-value-text key))
                    (option (cdr (assoc name '(("level" . :level) ("length" . :length)
                                               ("start" . :start) ("string-length" . :string-length)
                                               ("right-margin" . :width) ("width" . :width)
                                               ("hidden" . :hidden) ("stream" . :stream)
                                               ("realize" . :realize) ("js" . :js)
                                               ("prototype" . :prototype) ("full" . :full))
                                        :test #'equal))))
               (unless (and option (if js (not (member option '(:stream :realize :js)))
                                       (member option '(:width :length :level :stream :realize :js :full))))
                 (raise-clj :argument "Unknown pprint option :~A" name))
               (push option plist)
               (push (case option
                       (:stream value)
                       ((:hidden :prototype :full :realize :js)
                        (unless (member value '(t :false))
                          (raise-clj :argument "pprint :~A requires true or false" name))
                        (eq value t))
                       (t
                        (let ((minimum (if (eq option :width) 1 0))
                              (maximum (if (and (not js) (eq option :level)) 64 9007199254740991)))
                          (unless (and (clj-integer-p value)
                                       (<= minimum (integer-magnitude value) maximum))
                            (raise-clj :argument "pprint :~A requires an integer from ~D to ~D"
                                       name minimum maximum))
                          (integer-magnitude value))))
                     plist))))
      (if (and (null (cdr options)) (map-value-p (car options)))
          (loop for cursor = (seq-value (car options)) then (seq-next cursor)
                while cursor for entry = (seq-first cursor)
                do (add (value-get entry 0) (value-get entry 1)))
          (loop for tail on options by #'cddr do
            (unless (cdr tail) (raise-clj :argument "Missing pprint option value"))
            (add (car tail) (cadr tail)))))
    (nreverse plist)))

(defun pprint-foreign-value (value stream settings depth events)
  ;; Only explicit limits cross into JS. The surrounding logical block
  ;; owns the stream and the trailing newline.
  (let ((level (getf settings :level)) (limit (getf settings :length))
        (options (list :full (getf settings :full) :width *print-right-margin*)))
    (when level (setf options (list* :level (max 0 (- level depth)) options)))
    (when limit (setf options (list* :length limit options)))
    (with-foreign-errors (js::%pretty-print value stream options t (or events t)))))

(defun write-pprint (value stream settings &optional events)
  ;; The same traversal feeds logical blocks and nREPL's incremental layout.
  ;; Only explicit limits cross into JS, even when SETTINGS is empty.
  (let* ((full (getf settings :full))
         (layout (list (unless full 4096)
                       :length (getf settings :length (unless full 50))
                       :level (getf settings :level (unless full 8))
                       :realize (getf settings :realize t)
                       :js (getf settings :js t) :settings settings :events events))
         (*print-pretty* t) (*print-circle* nil) (*print-level* nil)
         (*print-right-margin* (getf settings :width 80)))
    (write-clj-value value stream (print-readably-p) nil 0 layout)))

(defun pprint-value (value options mode)
  (let* ((js (eq mode :js))
         (writer (and (not (eq mode :write))
                      (or (streamp (car options)) (member (car options) '(:standard-output :error-output)))
                      (pop options)))
         (settings (pprint-options options js))
         (target (getf settings :stream (or writer t)))
         (out (cond ((null target) (make-string-output-stream))
                    ((eq target t) (clj-output-stream))
                    (t (clj-output-stream target)))))
    (if js
        (with-foreign-errors
          (js::%pretty-print (js:to-js (to-foreign value)) out settings t))
        (progn
          (write-pprint value out settings)
          (when (and target (not (eq mode :write))) (terpri out))))
    (unless target (get-output-stream-string out))))

(defcore "pprint" (1 nil) (value &rest options) (pprint-value value options :data))
(defcore "js-pprint" (1 nil) (value &rest options) (pprint-value value options :js))

(flet ((extension (name args doc)
         (install-extension (qualified-name "clojure.core" name) args doc (core-function name))))
  (extension "signal" '((condition)) "Offer a condition to active handlers. Return nil if none transfers control.")
  (extension "error" '((condition)) "Signal a condition as an error if no handler transfers control.")
  (extension "find-restart" '((name) (name condition))
             "Return the innermost matching active restart, or nil. Optionally restrict it to a condition.")
  (extension "compute-restarts" '(() (condition))
             "Return a vector of active restarts, optionally restricted to a condition.")
  (extension "restart-name" '((restart)) "Return the keyword naming a restart, or nil for an anonymous restart.")
  (extension "invoke-restart" '((name & args)) "Invoke an active restart by keyword or restart object with args.")
  (extension "js-available?" '(()) "Return true if this session has a JavaScript host.")
  (extension "js-await" '((value)) "Await a JavaScript value. Return the resolved value or signal a rejection.")
  (extension "undefined?" '((value)) "Return true only for JavaScript undefined.")
  (extension "js-pprint" '((value & options))
             "Pretty-print a JavaScript value. Pass keyword/value pairs or one map with :level, :length,
:start, :string-length, :width, :hidden, :prototype or :full.")
  (let ((doc "Pretty-print a value to *out* or a writer with a trailing newline.
Use :width to set the margin, :length and :level to limit collections, or :stream nil to return text."))
    (extension "pprint" '((value & options)) doc)
    (install-extension "clojure.pprint/pprint" '((value & options)) doc (core-function "pprint"))))
(install-extension "clojure.pprint/write" '((value & options))
  "Pretty-print a value without a trailing newline. Pass :stream nil to return the text."
  (lambda (&rest args)
    (unless args (core-arity-error "write" args))
    (pprint-value (car args) (cdr args) :write)))

;; FORMAT already implements the control language, including nested
;; iteration, numeric directives, conditionals and cursor movement.
;; Keep Clojure object printing local to arguments of CL-FORMAT.
(defstruct (format-object (:constructor format-object (value))) value)

(defmethod print-object ((object format-object) stream)
  (write-clj-value (format-object-value object) stream *print-escape*)
  object)

(defun cl-format-conversions (control)
  ;; Only realize collections when FORMAT takes list arguments. Skip literal
  ;; tildes and quoted character parameters, including a literal brace.
  (let ((i 0) (end (length control)) lists boolean)
    (loop for start = (position #\~ control :start i)
          while start do
      (setf i (1+ start))
      (loop for c = (and (< i end) (char control i))
            while c do
        (incf i)
        (cond ((char= c #\') (when (< i end) (incf i)))
              ((find c "0123456789,+-#vV:@"))
              (t (case c
                   ((#\{ #\?) (setf lists t))
                   (#\> (when (char= (char control (- i 2)) #\:) (setf lists t)))
                   (#\[ (when (find (char control (- i 2)) ":@") (setf boolean t))))
                 (return)))))
    (values lists boolean)))

(defun cl-format-value (value lists boolean)
  (cond ((or (numberp value) (stringp value) (characterp value)) value)
        ((clj-bigint-p value) (integer-magnitude value))
        ((clj-decimal-p value) (decimal-rational value))
        ((or (and boolean (not (truthy-p value))) (and lists (clj-nil-p value))) nil)
        ((and lists (or (collection-p value) (record-value-p value)))
         (loop for cursor = (seq-value value) then (seq-next cursor)
               while cursor collect (cl-format-value (seq-first cursor) lists boolean)))
        (t (format-object value))))

(defun pprint-cl-format (&rest args)
  (unless (cdr args) (raise-clj :arity "cl-format expects a writer and a format string"))
  (let* ((writer (first args))
         (destination (cond ((clj-nil-p writer) nil)
                            ((eq writer t) (clj-output-stream))
                            (t (clj-output-stream writer))))
         (control (require-text (second args)))
         (*print-case* :downcase)
         (*read-default-float-format* 'double-float))
    (handler-case
        (multiple-value-bind (lists boolean) (cl-format-conversions control)
          (apply #'format destination control
                 (loop for value in (cddr args) collect (cl-format-value value lists boolean))))
      (clj-error (condition) (error condition))
      (error (condition) (raise-clj :argument "Cannot apply cl-format ~S: ~A" control condition)))))

(install-extension "clojure.pprint/cl-format" '((writer format-in & args))
  "Format arguments with Common Lisp FORMAT. Pass nil for a string, true for *out*, or a writer."
  #'pprint-cl-format)

(defun format-decimal-field (code value precision flags)
  ;; Round the displayed decimal digits half up. Rounding the binary
  ;; fraction with ~F or ~E gives different answers for e.g. 2.675.
  ;; Keeping the scale separate also lets %e format very large exponents.
  (let* ((d (coerce-decimal value)) (n (clj-decimal-unscaled d))
         (digits (integer-digits n))
         (point (if (and (zerop n) (or (floatp value) (char= code #\f)))
                    1 (- (length digits) (clj-decimal-scale d))))
         (p (or precision 6))
         (keep (case code (#\f (+ point p)) (#\e (1+ p)) (#\g (max 1 p)))))
    (cond ((minusp keep) (setf digits "0" point 1))
          ((< keep (length digits))
           (let ((factor (expt 10 (- (length digits) keep))))
             (setf digits (integer-digits (decimal-rounded-integer (/ (abs n) factor) :half_up)))
             (when (> (length digits) keep) (incf point)))))
    ;; General format selects fixed or scientific notation after rounding.
    (let* ((exponential (or (char= code #\e)
                            (and (char= code #\g)
                                 (or (not (<= -3 point keep))
                                     (and (zerop n) (/= point 1))))))
           (place (if exponential 1 point))
           (fraction (if (char= code #\g) (- keep place) p))
           (group (member #\, flags)))
      (when (>= (+ (max place 1) fraction) array-dimension-limit)
        (raise-clj :bounds "Formatted number exceeds the maximum string length"))
      (with-output-to-string (out)
        (flet ((emit (i)
                 (write-char (if (and (<= 0 i) (< i (length digits))) (char digits i) #\0) out)))
          (if (plusp place)
              (dotimes (i place)
                (when (and group (plusp i) (zerop (mod (- place i) 3))) (write-char #\, out))
                (emit i))
              (write-char #\0 out))
          (when (or (plusp fraction) (member #\# flags)) (write-char #\. out))
          (dotimes (i fraction) (emit (+ place i))))
        (when exponential
          (format out "e~C~2,'0D" (if (plusp point) #\+ #\-) (abs (1- point))))))))

(defun format-number-field (code value precision flags)
  ;; The second value is the insertion point for zero padding. Special
  ;; floats and nulls always receive spaces, even with the zero flag.
  (let ((negative nil) (special (float-special value)) (prefix "") text)
    (cond ((find code "dox")
           (unless (clj-integer-p value) (raise-clj :argument "Integer format requires an integer"))
           (let* ((n (integer-magnitude value))
                  (bits (if (and (minusp n) (integerp value) (char/= code #\d)) (ldb (byte 64 0) n) n)))
             (setf negative (minusp bits)
                   text (case code
                          (#\d (if (member #\, flags) (format nil "~:D" (abs bits)) (integer-digits bits)))
                          (#\o (format nil "~O" (abs bits)))
                          (#\x (string-downcase (format nil "~X" (abs bits))))))
             (when (member #\# flags)
               (setf prefix (if (char= code #\x) "0x" "0")))))
          (t
           (unless (or (floatp value) (clj-decimal-p value))
             (raise-clj :argument "Floating-point format requires a float or decimal"))
           (when (eq special :nan) (return-from format-number-field "NaN"))
           (setf negative (if (floatp value) (minusp (float-sign value)) (minusp (clj-decimal-unscaled value)))
                 text (if special "Infinity" (format-decimal-field code value precision flags)))))
    (let* ((parens (and negative (member #\( flags)))
           (sign (cond (parens "(") (negative "-") ((member #\+ flags) "+")
                       ((member #\Space flags) " ") (t ""))))
      (values (concatenate 'string sign prefix text (if parens ")" ""))
              (unless special (+ (length sign) (length prefix)))))))

(defun format-conversion (code value precision flags)
  (let ((text
          (cond ((char= code #\s) (if (clj-nil-p value) "null" (scalar-text-value value)))
                ((char= code #\b) (if (truthy-p value) "true" "false"))
                ((clj-nil-p value) "null")
                ((char= code #\c)
                 (cond ((characterp value) (string value))
                       ((and (integerp value) (<= 0 value #x10ffff) (not (<= #xd800 value #xdfff)))
                        (string (code-char value)))
                       (t (raise-clj :argument "Character conversion requires a Unicode character or code point"))))
                (t (return-from format-conversion (format-number-field code value precision flags))))))
    (if (and precision (> (length text) precision)) (subseq text 0 precision) text)))

(defun format-arguments (template arguments)
  (let* ((input (require-text template)) (end (length input)) (at 0)
         (args (coerce arguments 'vector)) (next 0) (last nil))
    (with-output-to-string (out)
      (labels ((peek () (when (< at end) (char input at)))
               (consume (c) (when (eql (peek) c) (incf at)))
               (digits ()
                 (loop with n = nil while (and (peek) (char<= #\0 (peek) #\9)) do
                   (setf n (+ (* (or n 0) 10) (digit-char-p (peek)))) (incf at)
                   (when (> n 1000000) (raise-clj :argument "Format field exceeds the supported size"))
                   finally (return n)))
               (padding (n char) (dotimes (i n) (write-char char out))))
        (loop while (< at end) do
          (if (not (consume #\%)) (progn (write-char (char input at) out) (incf at))
              (let* ((start at) (index (digits)) (explicit (and index (consume #\$))) (flags nil))
                (unless explicit (setf at start))
                (loop for f = (peek) while (and f (find f "-#+ 0,(<")) do
                  (when (member f flags) (raise-clj :argument "Duplicate format flag ~C" f))
                  (push f flags) (incf at))
                (let* ((previous (member #\< flags)) (left (member #\- flags)) (zero (member #\0 flags))
                       (width (digits)) (precision (when (consume #\.)
                                                     (or (digits) (raise-clj :argument "Missing precision"))))
                       (code (peek)))
                  (unless (and code (find code "sSbBcCdoxXfeEgG%n")) (raise-clj :argument "Unsupported format conversion"))
                  (incf at)
                  (when (or (and explicit (zerop index)) (and previous (find code "%n"))
                            (and (or zero left) (null width)) (and zero (or left (not (find code "doxXfeEgG"))))
                            (and (member #\+ flags) (member #\Space flags))
                            (and (some (lambda (c) (find c "+ (")) flags) (not (find code "dfeEgG")))
                            (and (member #\, flags) (not (find code "dfgG")))
                            (and (member #\# flags) (not (find code "oxXfeE")))
                            (and precision (not (find code "sSbBfeEgG")))
                            (and (char= code #\n) width))
                    (raise-clj :argument "Invalid modifiers for %~A" code))
                  (multiple-value-bind (text zero-at)
                      (case code
                        (#\% "%") (#\n (string #\Newline))
                        (t (let ((i (cond (previous last) (explicit (1- index)) (t (prog1 next (incf next))))))
                             (unless (and i (<= 0 i) (< i (length args))) (raise-clj :argument "Missing format argument"))
                             (setf last i)
                             (format-conversion (char-downcase code) (aref args i) precision flags))))
                    (when (upper-case-p code) (setf text (change-case text t)))
                    (let ((pad (max 0 (- (or width 0) (length text)))))
                      (cond ((and zero zero-at (plusp pad))
                             (write-string text out :end zero-at) (padding pad #\0)
                             (write-string text out :start zero-at))
                            (t (unless left (padding pad #\Space))
                               (write-string text out) (when left (padding pad #\Space))))))))))))))

(defcore "format" (1 nil) (template &rest arguments) (format-arguments template arguments))
(defcore "printf" (1 nil) (template &rest arguments)
  (write-string (format-arguments template arguments) (clj-output-stream))
  nil)

(defun file-append-option (options)
  (let ((append-p nil))
    (loop for tail on options by #'cddr for (key value) = tail do
      (unless (cdr tail) (raise-clj :argument "Missing file option value"))
      (cond ((eq key (keyword-value "encoding"))
             (unless (and (stringp value) (member value '("UTF-8" "UTF8") :test #'string-equal))
               (raise-clj :argument "Unsupported file encoding ~A" (pr-value value))))
            ((eq key (keyword-value "append")) (setf append-p (truthy-p value)))
            (t (raise-clj :argument "Unknown file option ~A" (pr-value key)))))
    append-p))

(defun input-contents (stream)
  (with-output-to-string (sink)
    (let ((buffer (make-string 2048)))
      (loop for count = (read-sequence buffer stream) while (plusp count)
            do (write-string buffer sink :end count)))))

(defun file-name-value (source)
  (unless (and (stringp source) (plusp (length source)))
    (raise-clj :argument "Expected a nonempty filename or a character stream"))
  source)

(defun clojure-source-text (file)
  (handler-case
      (with-open-file (stream file :if-does-not-exist nil)
        (when stream (input-contents stream)))
    (error (condition) (raise-clj :io "Cannot read ~A: ~A" file condition))))

(defvar *compile-required-source* nil)
(defvar *bundled-sources* nil)
(defstruct source-batch building pending)

(defun source-file-bindings (file)
  ;; An editor's filename can use native separators even in a browser.
  (let ((base (when (stringp file)
                (let ((slash (position-if (lambda (c) (find c "/\\")) file :from-end t)))
                  (if slash (subseq file (1+ slash)) file)))))
    (list (cons (var-at "clojure.core/*file*") file)
          (cons (var-at "clojure.core/*source-path*") (or base "NO_SOURCE_FILE")))))

(defun call-with-source-bindings (file namespace thunk)
  (let ((pairs (source-file-bindings file)))
    (when *compile-required-source*
      (push (cons (var-at "clojure.core/*compile-files*") t) pairs))
    (when namespace
      (push (cons (var-at "clojure.core/*ns*") (intern-namespace namespace)) pairs))
    (call-with-var-bindings pairs thunk)))

(defun execute-source-initializer (batch file required thunk)
  ;; During compilation the reader owns the bindings. On a fresh load
  ;; the file compiler delivers nested initializers before the containing
  ;; form. Save the closures until REQUIRE reaches them, so effects,
  ;; exception handlers and dynamic bindings take effect in source order.
  (cond ((source-batch-building batch) (funcall thunk))
        (required (push (list required file thunk) (source-batch-pending batch)))
        (t
         (let ((*compile-required-source* nil)
               (*bundled-sources* (when (source-batch-pending batch) (make-hash-table :test 'equal))))
           (loop for (name path init) in (source-batch-pending batch)
                 do (push (cons path init) (gethash name *bundled-sources*)))
           (setf (source-batch-pending batch) nil)
           (call-with-source-bindings file nil thunk)))))

(defun load-source-text (source file)
  ;; Reading and evaluation alternate, so the next form sees new macros,
  ;; aliases and reader bindings. Keep the enclosing submission's cells.
  (with-evaluation-depth
    (call-with-source-bindings file *current-namespace*
      (lambda ()
        (eval-source source :file (or file "<string>")
                     :mode (or *evaluation-mode* (default-evaluation-mode)))))))

(defcore "load-string" (1 1) (source) (load-source-text (require-text source) nil))
(defcore "load-reader" (1 1) (stream)
  (load-source-text (handler-case (input-contents (clj-input-stream stream))
                      (clj-error (condition) (error condition))
                      (error (condition) (raise-clj :io "Cannot read source: ~A" condition)))
                    nil))
(defun load-source-file (file)
  (let ((source (clojure-source-text (file-name-value file))))
    (unless source (raise-clj :io "Cannot find source file ~A" file))
    (load-source-text source file)))

(defcore-forward "load-file" (1 1) load-source-file)

(defun project-dependencies (text)
  ;; Project discovery is data-only. In particular it must never use
  ;; *data-readers*, eval, or namespace resolution on the project's contents.
  (when text
    (let* ((reader (make-source-reader text "deps.edn" :edn))
           (form (read-form reader))
           (deps (and form (quoted-value form))))
      (unless (and (map-value-p deps) (null (read-form reader)))
        (raise-clj :argument "deps.edn must contain a single EDN map"))
      deps)))

(defun project-source-paths (deps &optional (default '("")))
  (multiple-value-bind (paths supplied) (value-lookup deps (keyword-value "paths"))
    (unless supplied (return-from project-source-paths default))
    (unless (kindp paths :vector) (raise-clj :argument "deps.edn :paths must be a vector"))
    (loop for path in (data-items paths) collect
      (progn
        (unless (and (stringp path) (plusp (length path))
                     (char/= #\/ (char path 0))
                     (not (find-if (lambda (c) (or (< (char-code c) 32) (find c "\\:*?[]"))) path))
                     (not (search "/../" (concatenate 'string "/" path "/"))))
          (raise-clj :argument "Invalid project-relative path in deps.edn: ~A" (pr-value path)))
        (if (equal path ".") "" (concatenate 'string (string-right-trim "/" path) "/"))))))

(defun project-libraries (project)
  (multiple-value-bind (deps supplied) (value-lookup project (keyword-value "deps"))
    (when (and supplied (not (map-value-p deps))) (raise-clj :argument "deps.edn :deps must be a map"))
    deps))

(defun git-coordinate-p (spec)
  (loop for key in '("git/sha" "git/url" "git/tag" "sha")
        thereis (nth-value 1 (value-lookup spec (keyword-value key)))))

(defun project-module-settings (text)
  ;; Node owns installation. Read the same data-only manifest in every
  ;; host and hand the launcher only the supported fields.
  (let* ((project (project-dependencies text))
         (deps (project-libraries project))
         (packages (js:array)) (git (js:array)) (unsupported (js:array)))
    (loop for cursor = (seq-value deps) then (seq-next cursor) while cursor
          for pair = (seq-first cursor) for lib = (entry-part pair 0) for spec = (entry-part pair 1)
          for name = (if (stringp lib) lib (require-symbol-text lib)) do
      (unless (map-value-p spec) (raise-clj :argument "Expected a coordinate map for ~A" name))
      (flet ((option (key)
               (multiple-value-bind (value present) (value-lookup spec (keyword-value key))
                 (when present
                   (unless (and (stringp value) (plusp (length value)))
                     (raise-clj :argument "Invalid :~A in deps.edn for ~A" key name))
                   value))))
        (let ((version (option "npm/version")))
          (cond ((git-coordinate-p spec)
                 (when version (raise-clj :argument "Conflicting Git and npm coordinates for ~A" name))
                 (js:invoke git "push"
                   (js:object "name" name "url" (or (option "git/url") js:+null+)
                              "sha" (or (option "git/sha") (option "sha") js:+null+)
                              "tag" (or (option "git/tag") (option "tag") js:+null+)
                              "root" (or (option "deps/root") js:+null+))))
                (version (js:invoke packages "push" (js:array name version)))
                (t (js:invoke unsupported "push" name))))))
    (js:object "paths" (apply #'js:array (project-source-paths project '("src/")))
               "packages" packages "git" git "unsupported" unsupported)))

(install-var "miriclj.internal" "project-module-settings" #'project-module-settings)

(defun project-classpath (text read-index &optional allow-unprepared)
  (let* ((project (project-dependencies text))
         (paths (project-source-paths project (if project '("src/") '(""))))
         (deps (project-libraries project)))
    ;; A changed manifest must never pick up yesterday's dependency tree.
    ;; Only explicit Node preparation may fetch anything.
    (when (loop for cursor = (seq-value deps) then (seq-next cursor) while cursor
                thereis (git-coordinate-p (entry-part (seq-first cursor) 1)))
      (let ((index (project-dependencies (funcall read-index))))
        (unless (equal (value-get index (keyword-value "manifest")) text)
          (when allow-unprepared (return-from project-classpath (values paths t)))
          (raise-clj :io "Git dependencies need preparation. Run miriclj --prepare-deps"))
        (let ((extra (project-source-paths index nil)))
          (unless (every (lambda (path) (eql 0 (search "deps/git/" path))) extra)
            (raise-clj :argument "Invalid Git source path in deps/@classpath.edn"))
          (setf paths (append paths extra)))))
    paths))

(defun namespace-source-stem (namespace)
  (when (or (zerop (length namespace))
            (find-if (lambda (c) (or (< (char-code c) 32) (find c "/\\:*?[]"))) namespace)
            (char= (char namespace 0) #\.) (char= (char namespace (1- (length namespace))) #\.)
            (search ".." namespace))
    (raise-clj :argument "Invalid source namespace ~S" namespace))
  (substitute #\/ #\. namespace))

(defun find-source-resource (stem paths probe &optional (suffix ""))
  ;; Preserve literal spelling ahead of munging. LOAD supplies the
  ;; resource name verbatim after the namespace's directory prefix.
  (dolist (base (if (find #\- stem) (list stem (substitute #\_ #\- stem)) (list stem)))
    (dolist (extension '(".clj" ".cljc" ".cljs"))
      (dolist (path paths)
        (let ((file (concatenate 'string path base suffix extension)))
          (when (funcall probe file) (return-from find-source-resource file)))))))

(defun find-namespace-source (namespace paths probe)
  ;; The runtime and editor probe different filesystems. Keep validation,
  ;; namespace spelling and classpath precedence identical in both.
  (find-source-resource (namespace-source-stem namespace) paths probe))

(defun source-classpath ()
  (project-classpath (clojure-source-text "deps.edn")
                     (lambda () (clojure-source-text "deps/@classpath.edn"))))

(defun namespace-source-file (namespace)
  (find-namespace-source namespace (source-classpath) #'probe-file))

(defvar *loading-resources* nil)

(defcore "load" (0 nil) (&rest paths)
  ;; Like LOAD-FILE, explicit loads read the guest source on every call,
  ;; including when replaying a library. Only REQUIRE caches a namespace.
  (dolist (path paths)
    (let* ((absolute (char= (char (file-name-value path) 0) #\/))
           (name (if absolute (subseq path 1) path))
           (components (concatenate 'string "/" name "/"))
           (stem (unless absolute (namespace-source-stem *current-namespace*)))
           (slash (and stem (position #\/ stem :from-end t)))
           (directory (if slash (subseq stem 0 (1+ slash)) "")))
      (when (or (find-if (lambda (c) (or (< (char-code c) 32) (find c "\\:*?[]"))) name)
                (search "//" components) (search "/../" components) (search "/./" components))
        (raise-clj :argument "Invalid load path ~S" path))
      (let ((file (find-source-resource directory (source-classpath) #'probe-file name)))
        (unless file (raise-clj :io "Cannot find resource ~A on the source path" path))
        (when (member file *loading-resources* :test #'equal)
          (raise-clj :resolution "Circular load of ~A" file))
        (let ((*loading-resources* (cons file *loading-resources*)))
          (load-source-file file))))))

(defun require-namespace (name)
  (let* ((owner (gethash name *namespaces*)) (state (and owner (clj-namespace-load-state owner))))
    (when (eq state :loaded) (return-from require-namespace owner))
    (when (or (member state '(:loading :declared)) (member name *loading-namespaces* :test #'equal))
      (raise-clj :resolution "Circular or concurrent require of ~A" name))
    (let* ((bundled (and *bundled-sources* (gethash name *bundled-sources*)))
           (file (if bundled (caar bundled) (namespace-source-file name)))
           (text (and file (not bundled) (clojure-source-text file))))
      (unless (or bundled text) (raise-clj :resolution "Cannot find namespace ~A on the source path" name))
      (let* ((*loading-namespaces* (cons name *loading-namespaces*))
             (entry (intern-namespace name)) (claimed nil) (finished nil))
        (unwind-protect
             (progn
               ;; Reading may have yielded to another loader. Claim only
               ;; after rechecking, and never hold the lock over user code.
               (case (with-registry-lock
                       (let ((state (clj-namespace-load-state entry)))
                         (when (member state '(nil :failed))
                           (setf claimed t (clj-namespace-load-state entry) :loading))
                         state))
                 (:loaded (return-from require-namespace entry))
                 ((:loading :declared)
                  (raise-clj :resolution "Circular or concurrent require of ~A" name)))
               (cond (bundled
                      (call-with-source-bindings file *current-namespace*
                        (lambda ()
                          (loop while (gethash name *bundled-sources*)
                                do (funcall (cdr (pop (gethash name *bundled-sources*))))))))
                     (*compile-required-source* (funcall *compile-required-source* text file))
                     (t (load-source-text text file)))
               (unless (eq (clj-namespace-load-state entry) :declared)
                 (raise-clj :resolution "~A did not declare namespace ~A" file name))
               (setf finished t)
               entry)
          ;; Failed initializers must be retried, even when they interned
          ;; Vars before failing. Keep already published Var identities.
          (when claimed
            (with-registry-lock
              (setf (clj-namespace-load-state entry) (if finished :loaded :failed)))))))))

(defcore "slurp" (1 nil) (source &rest options)
  (file-append-option options)
  (handler-case
      (if (streamp source)
          (unwind-protect (input-contents source) (close source))
          (with-open-file (stream (file-name-value source)) (input-contents stream)))
    (error (condition) (raise-clj :io "Cannot read input: ~A" condition))))

(defcore "spit" (2 nil) (destination content &rest options)
  (let ((append-p (file-append-option options)) (text (scalar-text-value content)))
    (handler-case
        (if (streamp destination)
            (unwind-protect (write-string text destination) (close destination))
            (with-open-file (stream (file-name-value destination) :direction :output
                                    :if-exists (if append-p :append :supersede)
                                    :if-does-not-exist :create)
              (write-string text stream)))
      (error (condition) (raise-clj :io "Cannot write output: ~A" condition))))
  nil)

(defun close-resource (resource)
  (cond ((streamp resource) (close resource) nil)
        ((implements-owner-p resource "clojure.lang.Closeable")
         (call-interface "clojure.lang.Closeable" "close" resource)
         nil)
        ((receiver-type resource) (invoke-member "close" resource nil))
        ((foreign-value-p resource) (foreign-call (foreign-get resource "close") resource))
        (t (raise-clj :type "Resource has no close method"))))

(install-var "miriclj.internal" "capture-output" #'captured-output)
(install-var "miriclj.internal" "string-input" #'string-input)
(install-var "miriclj.internal" "clock-millis"
             (lambda () (* (get-internal-real-time) (/ 1000d0 internal-time-units-per-second))))
(install-var "miriclj.internal" "build-revision" #+miricl (lisp-implementation-version) #-miricl nil)
(install-var "miriclj.internal" "standard-input" :standard-input)
(install-var "miriclj.internal" "standard-output" :standard-output)
(install-var "miriclj.internal" "error-output" :error-output)
(install-var "miriclj.internal" "close-resource" #'close-resource)

#+miricl
(let ((finish (lambda (&optional (status 0) &rest extra)
                (when extra (raise-clj :arity "Expected at most one exit status"))
                (let ((code (integer-magnitude status)))
                  (unless (and (integerp code) (<= 0 code 255))
                    (raise-clj :argument "Expected an integer status from 0 to 255"))
                  (miricl:quit code)))))
  (dolist (name '("miriclj/quit" "miriclj/exit"))
    (install-extension name '(() (status))
      "End this session with an optional integer exit status from 0 to 255. The default is zero." finish)))

;; LOAD uses the same guest filesystem, portable FASL validation and
;; initialization order as Common Lisp. Resolve new Vars on subsequent forms.
(install-extension "miriclj/load-library" '((path))
  "Load a compiled library from the guest filesystem. Its Vars are available to subsequent forms."
  (lambda (&rest args)
    (unless (= (length args) 1) (raise-clj :arity "load-library takes one filename"))
    (let ((path (first args)))
      (unless (and (stringp path) (plusp (length path)) (not (find (code-char 0) path)))
        (raise-clj :argument "load-library expects a nonempty guest filename"))
      (handler-case
          (progn (load path) t)
        (clj-error (condition) (error condition))
        (error (condition) (raise-clj :io "Cannot load ~A: ~A" path condition))))))
