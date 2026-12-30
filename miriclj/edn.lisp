;;;; EDN reads data directly. Options belong to the individual source reader
;;;; so a tag function can recursively read EDN or submit ordinary Clojure.
(in-package #:miriclj)

(defun parse-uuid-value (text)
  (require-text text)
  (when (and (= 36 (length text))
             (loop for i below 36 for c = (char text i) always
               (if (member i '(8 13 18 23)) (char= c #\-)
                   (and (< (char-code c) 128) (digit-char-p c 16)))))
    (make-clj-uuid (string-downcase text))))

(defun uuid-order (a b)
  ;; UUID.compareTo orders the two halves as signed 64-bit integers.
  (loop for start in '(0 19) for end in '(18 36)
        for negative-a = (>= (digit-char-p (char a start) 16) 8)
        for negative-b = (>= (digit-char-p (char b start) 16) 8) do
    (unless (eq negative-a negative-b) (return (if negative-a :less :greater)))
    (loop for i from start below end
          unless (char= (char a i) (char b i)) do
            (return-from uuid-order (if (char< (char a i) (char b i)) :less :greater)))
    finally (return :equal)))

(defcore-forward "parse-uuid" (1 1) parse-uuid-value)
(defcore "uuid?" (1 1) (x) (clj-bool (clj-uuid-p x)))
(defun portable-random-uuid ()
  (let ((text (make-string 36)))
    (dotimes (i 36)
      (setf (char text i)
            (cond ((member i '(8 13 18 23)) #\-)
                  ((= i 14) #\4)
                  ((= i 19) (char "89ab" (random 4)))
                  (t (char "0123456789abcdef" (random 16))))))
    (make-clj-uuid text)))

(defcore "random-uuid" (0 0) ()
  (or (foreign-random-uuid) (portable-random-uuid)))

(defun month-length (year month)
  (case month
    (2 (if (and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))) 29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun instant-day (year month day)
  ;; Number the days from March so February ends each leap-year cycle.
  ;; Temporal uses the proleptic Gregorian calendar throughout its range.
  (let ((y (if (< month 3) (1- year) year))
        (m (mod (- month 3) 12)))
    (+ (* 365 y) (floor y 4) (floor (+ (* 153 m) 2) 5) (1- day) -719468
       (- (floor y 400) (floor y 100)))))

(defun parse-instant-value (r text)
  (unless (stringp text) (reader-issue r :reader "#inst requires a timestamp string"))
  (let ((pos 0) (end (length text)) (month 1) (day 1) (hour 0) (minute 0) (second 0)
        (fraction 0) (offset 0))
    (labels ((invalid () (reader-issue r :reader "Invalid #inst timestamp ~S" text))
             (digit-at () (and (< pos end) (<= 48 (char-code (char text pos)) 57)
                               (- (char-code (char text pos)) 48)))
             (digits (count)
               (loop with n = 0 repeat count for digit = (digit-at) do
                 (unless digit (invalid)) (incf pos) (setf n (+ (* n 10) digit))
                 finally (return n)))
             (take (c) (when (and (< pos end) (char= (char text pos) c)) (incf pos))))
      (let ((year (cond ((take #\+) (digits 6))
                        ((take #\-) (let ((n (digits 6))) (when (zerop n) (invalid)) (- n)))
                        (t (digits 4)))))
        (when (take #\-)
          (setf month (digits 2))
          (when (take #\-)
            (setf day (digits 2))
            (when (take #\T)
              (setf hour (digits 2))
              (when (take #\:)
                (setf minute (digits 2))
                (when (take #\:)
                  (setf second (digits 2))
                  (when (take #\.)
                    (unless (digit-at) (invalid))
                    (loop for factor = 100000000 then (floor factor 10) for d = (digit-at) while d
                          do (when (zerop factor) (invalid))
                             (incf fraction (* factor d)) (incf pos))))))))
        (unless (take #\Z)
          (let ((sign (cond ((take #\+) 1) ((take #\-) -1))))
            (when sign
              (let ((hours (digits 2)))
                (unless (take #\:) (invalid))
                (let ((minutes (digits 2)))
                  (unless (and (< hours 24) (< minutes 60)) (invalid))
                  (setf offset (* sign (+ (* hours 60) minutes))))))))
        (unless (and (= pos end) (<= 1 month 12) (<= 1 day (month-length year month))
                     (< hour 24) (< minute 60) (<= second (if (= minute 59) 60 59)))
          (invalid))
        (let* ((seconds (+ (* (instant-day year month day) 86400)
                           (* (+ (* hour 60) minute (- offset)) 60) second))
               (nanos (+ (* seconds 1000000000) fraction)))
          (unless (instant-nanos-p nanos) (invalid))
          (make-clj-instant nanos))))))

(defun write-instant (value stream tagged)
  (multiple-value-bind (days time) (floor (clj-instant-millis value) 86400000)
    ;; Offsets can carry a four-digit input year across either end of its range.
    (let ((year (floor (* days 400) 146097)) (month 1))
      (incf year 1970)
      (loop while (> (instant-day year 1 1) days) do (decf year))
      (loop while (<= (instant-day (1+ year) 1 1) days) do (incf year))
      (loop while (and (< month 12) (<= (instant-day year (1+ month) 1) days)) do (incf month))
      (let ((day (1+ (- days (instant-day year month 1))))
            (hour (floor time 3600000)) (minute (mod (floor time 60000) 60))
            (second (mod (floor time 1000) 60)))
        (if tagged
            (let ((fraction (mod (clj-instant-nanos value) 1000000000)))
              (write-string "#inst \"" stream)
              (if (<= 0 year 9999)
                  (format stream "~4,'0D" year)
                  (format stream "~C~6,'0D" (if (minusp year) #\- #\+) (abs year)))
              (format stream "-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D."
                      month day hour minute second)
              (if (zerop (mod fraction 1000000))
                  (format stream "~3,'0D" (mod time 1000))
                  (format stream "~9,'0D" fraction))
              (write-string "-00:00\"" stream))
            (format stream "~A ~A ~2,'0D ~2,'0D:~2,'0D:~2,'0D UTC ~D"
                    (nth (mod (+ days 4) 7) '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
                    (nth (1- month) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
                    day hour minute second year))))))

(install-var "miriclj.internal" "instant-millis"
  (lambda (x)
    (unless (clj-instant-p x) (raise-clj :type "Expected a built-in instant"))
    (clj-instant-millis x)))

(defun read-uuid-tag (r body)
  (or (and (stringp body) (parse-uuid-value body)) (reader-issue r :reader "Expected a UUID string")))

;; The public map contains callable Vars. Use the same parsers directly
;; for EDN so project manifests are independent of live Var bindings.
(flet ((reader-var (name parser)
         (install-var "miriclj.internal" name
           (lambda (&rest args)
             (unless (= (length args) 1) (core-arity-error name args))
             (funcall parser (or *diagnostic-reader* (make-source-reader "")) (first args))))))
  (define-var "clojure.core/default-data-readers"
    (assoc-pair nil (keyword-value "doc") "Built-in reader Vars for UUIDs and instants, keyed by tag symbol.")
    (make-data :map (list (%name :symbol "uuid") (reader-var "read-uuid" #'read-uuid-tag)
                          (%name :symbol "inst") (reader-var "read-instant" #'parse-instant-value)))))

(defun read-tagged-value (r name body)
  (let* ((opts (source-reader-options r))
         (tag (%name :symbol name))
         (code (eq (source-reader-mode r) :code))
         (readers (if code (find-var "clojure.core/*data-readers*")))
         (default (if code (find-var "clojure.core/*default-data-reader-fn*")))
         (handler (or (value-get (if readers (var-value readers) (value-get opts (keyword-value "readers"))) tag)
                      (and code (value-get (read-var "clojure.core/default-data-readers") tag)))))
    (cond (handler (invoke-value-1 handler body))
          ((string= name "queue")
           (unless (kindp body :vector) (reader-issue r :reader "#queue expects a vector"))
           (make-data :queue (data-items body)))
          ((and (not code) (string= name "uuid")) (read-uuid-tag r body))
          ((and (not code) (string= name "inst")) (parse-instant-value r body))
          ((if default (var-value default) (value-get opts (keyword-value "default")))
           (invoke-value-2 (if default (var-value default) (value-get opts (keyword-value "default"))) tag body))
          (t (reader-issue r :reader "No reader for tag ~A" name)))))

(defun read-edn-meta (r)
  (let* ((spec (quoted-value (required-form r)))
         (meta (cond ((map-value-p spec) spec)
                     ((and (named-value-p spec) (eq :keyword (named-value-kind spec))) (make-data :map (list spec t)))
                     ((or (stringp spec) (named-value-p spec)) (make-data :map (list (keyword-value "tag") spec)))
                     (t (reader-issue r :reader "Expected metadata map, symbol, string or keyword"))))
         (target (required-form r))
         (value (quoted-value target))
         (previous (value-meta value)))
    (derived-form target :literal (with-value-meta value (if previous (conj-one previous meta) meta)))))

(defun read-namespaced-map (r origin)
  (let ((auto (eql (peek-source r) #\:)))
    (when auto
      (when (eq (source-reader-mode r) :edn) (reader-issue r :reader "Auto-resolved map namespace in EDN"))
      (take-source r))
    (skip-space r)
    (let* ((name (token-text r (source-reader-index r)))
           (owner (if auto
                      (if (zerop (length name)) *current-namespace*
                          (gethash (qualified-name *current-namespace* name) *namespace-aliases*))
                      name)))
      (unless (and owner (or (and auto (zerop (length name)))
                             (and (valid-name-p name) (not (find #\/ name))
                                  (eq (form-kind (parse-atom r origin name)) :symbol))))
        (reader-issue r :reader "Invalid map namespace ~S" name))
      (skip-space r)
      (unless (eql (take-source r) #\{) (reader-issue r :reader "Namespaced map requires a map"))
      (let ((items (read-delimited r #\})))
        (check-map-entries r items)
        (loop for pair on items by #'cddr for k = (car pair)
              when (member (form-kind k) '(:symbol :keyword :literal)) do
          (let ((id (quoted-value k)))
            (when (named-value-p id)
              (let* ((slash (named-value-separator id)) (text (named-value-text id))
                     (new (cond ((null slash) (qualified-name owner text))
                                ((and (= slash 1) (char= (char text 0) #\_)) (subseq text 2)))))
                (when new (setf (car pair) (derived-form k (named-value-kind id) new (value-meta id))))))))
        (derived-form origin :map items)))))

(defun read-edn-string (text options explicit)
  (when (clj-nil-p text) (return-from read-edn-string nil))
  (unless (stringp text) (raise-clj :type "EDN input must be a string"))
  (unless (or (null options) (map-value-p options)) (raise-clj :type "EDN options must be a map"))
  (let* ((r (make-source-reader text "<edn>" :edn options)) (form (read-form r)))
    (if form (quoted-value form)
        (multiple-value-bind (eof present) (value-lookup options (keyword-value "eof"))
          (when (and explicit (not present)) (reader-issue r :incomplete "End of EDN input"))
          eof))))

(install-var "clojure.edn" "read-string"
  (lambda (&rest args)
    (case (length args)
      (1 (read-edn-string (first args) nil nil))
      (2 (read-edn-string (second args) (first args) t))
      (t (raise-clj :arity "read-string takes a string and an optional options map")))))

(defun read-code-value (reader options)
  (unless (or (null options) (map-value-p options))
    (raise-clj :type "Reader options must be a map"))
  (let* ((cond (value-get options (keyword-value "read-cond")))
         (features (value-get options (keyword-value "features")))
         (*reader-feature-predicate*
           (when features
             (unless (kindp features :set) (raise-clj :type "Expected a set of reader features"))
             (lambda (origin name ordinary)
               (declare (ignore origin))
               (or ordinary (value-get features (keyword-value name))))))
         (form (read-form reader (cond ((null cond) :reject)
                                       ((eq cond (keyword-value "allow")) :allow)
                                       ((eq cond (keyword-value "preserve")) :preserve)
                                       (t (raise-clj :argument "Invalid :read-cond option"))))))
    (if form (quoted-value form)
        (multiple-value-bind (eof present) (value-lookup options (keyword-value "eof"))
          (unless present (reader-issue reader :incomplete "End of input"))
          eof))))

(defcore "read-string" (1 2) (arg &optional (input nil supplied))
  (read-code-value (make-source-reader (require-text (if supplied input arg)) "<string>")
                   (when supplied arg)))

(defcore "reader-conditional?" (1 1) (value)
  (clj-bool (and (clj-reader-value-p value) (not (named-value-p (clj-reader-value-marker value))))))
(defcore "reader-conditional" (2 2) (form splicing)
  (unless (member splicing '(t :false)) (raise-clj :type "Expected a boolean splicing flag"))
  (make-reader-value splicing form))
(defcore "tagged-literal?" (1 1) (value)
  (clj-bool (and (clj-reader-value-p value) (named-value-p (clj-reader-value-marker value)))))
(defcore "tagged-literal" (2 2) (tag form)
  (require-symbol-text tag)
  (make-reader-value tag form))

(flet ((describe-reader (name args doc)
         (install-extension (qualified-name "clojure.core" name) args doc (core-function name))))
  (describe-reader "reader-conditional?" '((value)) "True for a preserved or constructed reader conditional.")
  (describe-reader "reader-conditional" '((form splicing?))
                   "Keep the branch forms as data. A true splicing flag selects the #?@ spelling.")
  (describe-reader "tagged-literal?" '((value)) "True for a tagged literal held as data.")
  (describe-reader "tagged-literal" '((tag form)) "Pair a tag symbol with its form without invoking a reader."))

(define-var "clojure.core/char-name-string"
  (assoc-pair nil (keyword-value "doc") "Map characters to their names in Clojure character literals.")
  (make-data :map (loop for (name . character) in *character-names* append (list character name))))
(define-var "clojure.core/char-escape-string"
  (assoc-pair nil (keyword-value "doc") "Map characters to their escape sequences in Clojure strings.")
  (make-data :map
    (loop for c in '(#\" #\\ #\Newline #\Tab #\Return #\Page #\Backspace)
          append (list c (with-output-to-string (s) (write-escaped-character c s))))))
