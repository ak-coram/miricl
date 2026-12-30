;;;; String positions are native miricl character indices.
(in-package #:miriclj)

(defun require-text (value)
  (unless (stringp value) (raise-clj :type "Expected a string"))
  value)

(defun text-lookup (text index)
  (if (< -1 index (length text))
      (values (char text index) t)
      (values nil nil)))

(defcore "subs" (2 3) (text start &optional (end nil supplied))
  (let* ((size (length (require-text text)))
         (from (checked-int-argument start)) (to (if supplied (checked-int-argument end) size)))
    (unless (<= 0 from to size) (raise-clj :bounds "Invalid substring bounds ~A ~A" from to))
    (subseq text from to)))

(defun text-character-seq (text)
  ;; A lazy tail must see the same characters even if Lisp mutates the input.
  (let ((snapshot (copy-seq text)))
    (labels ((step-at (index)
               (when (< index (length snapshot))
                 (sequence-position (- (length snapshot) index)
                   (char snapshot index)
                   (step-at (1+ index))
                   :index index :stride 1 :fixed-extent t))))
      (step-at 0))))

(defun scalar-text-value (value)
  (cond ((null value) "")
        ((stringp value) value)
        ((characterp value) (string value))
        ;; ~D prints ratios as decimal-base ~A. Keep custom pprint dispatch
        ;; through PR-VALUE when pretty printing is enabled.
        ((and (rationalp value) (not *print-pretty*)) (format nil "~D" value))
        ((clj-pattern-p value) (clj-pattern-source value))
        ((clj-uuid-p value) (clj-uuid-text value))
        ((clj-instant-p value) (with-output-to-string (s) (write-instant value s nil)))
        ((clj-bigint-p value) (format nil "~D" (clj-bigint-integer value)))
        ((clj-decimal-p value) (with-output-to-string (s) (write-clj-decimal value s)))
        ((and (implements-owner-p value "clojure.lang.Object")
              (object-string-method-p value))
         (require-text (call-interface "clojure.lang.Object" "toString" value)))
        (t (case (float-special value)
             (:positive-infinity "Infinity") (:negative-infinity "-Infinity")
             (:nan "NaN") (t (pr-value value))))))

(defun string-values (values)
  ;; Convert once in order before copying. A later toString method can
  ;; mutate an earlier string. The result type also counts against the
  ;; argument limit for CONCATENATE.
  (let ((texts (mapcar #'scalar-text-value values)))
    (if (< (1+ (length texts)) call-arguments-limit)
        (apply #'concatenate 'string texts)
        (with-output-to-string (s) (dolist (text texts) (write-string text s))))))

(defun receiver-text (value)
  (unless value (raise-clj :type "Cannot convert nil to a string receiver"))
  (scalar-text-value value))

(defun string-predicate (receiver pattern operation)
  (let* ((text (receiver-text receiver)) (needle (require-text pattern))
         (n (length text)) (size (length needle)))
    (clj-bool
     (and (<= size n)
          (ecase operation
            (:prefix (null (mismatch needle text :end2 size)))
            (:suffix (null (mismatch needle text :start2 (- n size))))
            (:contains (search needle text)))))))

(defun java-whitespace-p (character)
  ;; Character.isWhitespace excludes non-breaking space, figure space and
  ;; narrow non-breaking space from the Unicode space separators.
  (let ((code (char-code character)))
    (or (<= 9 code 13) (<= 28 code 32) (= code #x1680)
        (<= #x2000 code #x2006) (<= #x2008 code #x200a)
        (<= #x2028 code #x2029) (= code #x205f) (= code #x3000))))

(defun split-text-lines (input)
  (let ((text (require-text input)) (start 0) (parts nil))
    (loop for end from 0 below (length text) when (char= #\Newline (char text end)) do
      (push (subseq text start (if (and (> end start) (char= #\Return (char text (1- end))))
                                   (1- end) end))
            parts)
      (setf start (1+ end)))
    (push (subseq text start) parts)
    (when (plusp start)
      (loop while (and parts (equal "" (car parts))) do (pop parts)))
    (vector-value (nreverse parts))))

(defun escape-text (input cmap)
  (with-output-to-string (out)
    (loop for c across (copy-seq (require-text input))
          for replacement = (invoke-value-1 cmap c) do
      (if (truthy-p replacement) (write-string (scalar-text-value replacement) out)
          (write-char c out)))))

(defun join-text (first &optional (second nil supplied))
  (let ((separator (if supplied (scalar-text-value first) "")))
    (with-output-to-string (out)
      (loop for cursor = (seq-value (if supplied second first)) then (seq-next cursor)
            while cursor for index from 0 do
        (unless (zerop index) (write-string separator out))
        (write-string (scalar-text-value (seq-first cursor)) out)))))

(defmacro define-string-var (name arglists doc parameters &body body)
  `(install-extension ,(concatenate 'string "clojure.string/" name) ',arglists ,doc
     (lambda (&rest args)
       (unless (<= ,(length (first arglists)) (length args) ,(length (car (last arglists))))
         (raise-clj :arity "~A called with ~D arguments" ,name (length args)))
       (apply (lambda ,parameters ,@body) args))))

(defun text-index (s value from reverse)
  ;; FROM constrains the start of the match, including for overlapping
  ;; matches. An empty string also has a position after the last scalar.
  (let* ((text (receiver-text s)) (n (length text))
         (needle (if (characterp value) (string value) (require-text value)))
         (size (length needle)) (i (checked-int-argument from)))
    (if reverse
        (when (>= i 0)
          (if (zerop size) (min i n)
              (search needle text :from-end t :end2 (min n (+ i size)))))
        (if (zerop size) (min n (max i 0))
            (when (< i n) (search needle text :start2 (max 0 i)))))))

(define-string-var "index-of" ((s value) (s value from-index))
  "Find the first occurrence of a character or string starting at or after from-index. Return a scalar index or nil."
  (s value &optional (from 0)) (text-index s value from nil))
(define-string-var "last-index-of" ((s value) (s value from-index))
  "Find the last occurrence starting at or before from-index. Return a scalar index or nil."
  (s value &optional (from nil supplied))
  (let ((text (receiver-text s)))
    (text-index text value (if supplied from (length text)) t)))

(defun trim-text (s left right)
  (require-text s)
  (let ((start (if left (position-if-not #'java-whitespace-p s) 0)))
    (if start
        (subseq s start (if right (1+ (or (position-if-not #'java-whitespace-p s :from-end t) -1))
                            (length s)))
        "")))

(define-string-var "reverse" ((s)) "Reverse the Unicode scalars in s."
  (s) (reverse (require-text s)))
(define-string-var "trim" ((s)) "Remove whitespace from both ends of s."
  (s) (trim-text s t t))
(define-string-var "triml" ((s)) "Remove leading whitespace."
  (s) (trim-text s t nil))
(define-string-var "trimr" ((s)) "Remove trailing whitespace."
  (s) (trim-text s nil t))
(define-string-var "trim-newline" ((s)) "Remove trailing carriage returns and line feeds."
  (s) (string-right-trim '(#\Return #\Linefeed) (require-text s)))
(define-string-var "split-lines" ((s)) "Split on LF or CRLF and discard trailing empty lines."
  (s) (split-text-lines s))
(define-string-var "escape" ((s cmap)) "Replace characters using cmap. Keep characters that map to nil or false."
  (s cmap) (escape-text s cmap))
(define-string-var "join" ((coll) (separator coll)) "Join the string values in coll with an optional separator."
  (&rest args) (apply #'join-text args))
(define-string-var "blank?" ((s)) "Test whether s is nil, empty or entirely whitespace." (s)
  (clj-bool (or (not (truthy-p s)) (every #'java-whitespace-p (require-text s)))))
(define-string-var "starts-with?" ((s substr)) "Test whether s starts with substr."
  (s needle) (string-predicate s needle :prefix))
(define-string-var "ends-with?" ((s substr)) "Test whether s ends with substr."
  (s needle) (string-predicate s needle :suffix))
(define-string-var "includes?" ((s substr)) "Test whether s contains substr."
  (s needle) (string-predicate s needle :contains))

;; Unicode SpecialCasing.txt unconditional multi-character uppercase mappings.
(defparameter *upper-expansions*
  '(
    (#xdf . "SS") (#x149 . "ʼN") (#x1f0 . "J̌") (#x390 . "Ϊ́") (#x3b0 . "Ϋ́") (#x587 . "ԵՒ") (#x1e96 . "H̱") (#x1e97 . "T̈")
    (#x1e98 . "W̊") (#x1e99 . "Y̊") (#x1e9a . "Aʾ") (#x1f50 . "Υ̓") (#x1f52 . "Υ̓̀") (#x1f54 . "Υ̓́") (#x1f56 . "Υ̓͂") (#x1f80 . "ἈΙ")
    (#x1f81 . "ἉΙ") (#x1f82 . "ἊΙ") (#x1f83 . "ἋΙ") (#x1f84 . "ἌΙ") (#x1f85 . "ἍΙ") (#x1f86 . "ἎΙ") (#x1f87 . "ἏΙ") (#x1f88 . "ἈΙ")
    (#x1f89 . "ἉΙ") (#x1f8a . "ἊΙ") (#x1f8b . "ἋΙ") (#x1f8c . "ἌΙ") (#x1f8d . "ἍΙ") (#x1f8e . "ἎΙ") (#x1f8f . "ἏΙ") (#x1f90 . "ἨΙ")
    (#x1f91 . "ἩΙ") (#x1f92 . "ἪΙ") (#x1f93 . "ἫΙ") (#x1f94 . "ἬΙ") (#x1f95 . "ἭΙ") (#x1f96 . "ἮΙ") (#x1f97 . "ἯΙ") (#x1f98 . "ἨΙ")
    (#x1f99 . "ἩΙ") (#x1f9a . "ἪΙ") (#x1f9b . "ἫΙ") (#x1f9c . "ἬΙ") (#x1f9d . "ἭΙ") (#x1f9e . "ἮΙ") (#x1f9f . "ἯΙ") (#x1fa0 . "ὨΙ")
    (#x1fa1 . "ὩΙ") (#x1fa2 . "ὪΙ") (#x1fa3 . "ὫΙ") (#x1fa4 . "ὬΙ") (#x1fa5 . "ὭΙ") (#x1fa6 . "ὮΙ") (#x1fa7 . "ὯΙ") (#x1fa8 . "ὨΙ")
    (#x1fa9 . "ὩΙ") (#x1faa . "ὪΙ") (#x1fab . "ὫΙ") (#x1fac . "ὬΙ") (#x1fad . "ὭΙ") (#x1fae . "ὮΙ") (#x1faf . "ὯΙ") (#x1fb2 . "ᾺΙ")
    (#x1fb3 . "ΑΙ") (#x1fb4 . "ΆΙ") (#x1fb6 . "Α͂") (#x1fb7 . "Α͂Ι") (#x1fbc . "ΑΙ") (#x1fc2 . "ῊΙ") (#x1fc3 . "ΗΙ") (#x1fc4 . "ΉΙ")
    (#x1fc6 . "Η͂") (#x1fc7 . "Η͂Ι") (#x1fcc . "ΗΙ") (#x1fd2 . "Ϊ̀") (#x1fd3 . "Ϊ́") (#x1fd6 . "Ι͂") (#x1fd7 . "Ϊ͂") (#x1fe2 . "Ϋ̀")
    (#x1fe3 . "Ϋ́") (#x1fe4 . "Ρ̓") (#x1fe6 . "Υ͂") (#x1fe7 . "Ϋ͂") (#x1ff2 . "ῺΙ") (#x1ff3 . "ΩΙ") (#x1ff4 . "ΏΙ") (#x1ff6 . "Ω͂")
    (#x1ff7 . "Ω͂Ι") (#x1ffc . "ΩΙ") (#xfb00 . "FF") (#xfb01 . "FI") (#xfb02 . "FL") (#xfb03 . "FFI") (#xfb04 . "FFL") (#xfb05 . "ST")
    (#xfb06 . "ST") (#xfb13 . "ՄՆ") (#xfb14 . "ՄԵ") (#xfb15 . "ՄԻ") (#xfb16 . "ՎՆ") (#xfb17 . "ՄԽ")))

(defun simple-case-character (ch upper)
  #+sbcl (if upper (char-upcase ch) (char-downcase ch))
  #-sbcl (if upper (miricl:unicode-char-upcase ch) (miricl:unicode-char-downcase ch)))

(defun cased-neighbor (text index step)
  (loop for i = (+ index step) then (+ i step) while (< -1 i (length text))
        for c = (char text i) for code = (char-code c) do
    (cond ((char/= (simple-case-character c t) (simple-case-character c nil)) (return t))
          ((or (alphanumericp c) (<= #x300 code #x36f) (find c "'-.") (= code #x2019)))
          (t (return nil)))))

(defun change-case (text upper)
  ;; The default locale for the portable runtime has language-neutral casing.
  (with-output-to-string (s)
    (loop for c across text for i from 0 for code = (char-code c) do
      (cond ((and upper (>= code #xdf) (assoc code *upper-expansions*))
             (write-string (cdr (assoc code *upper-expansions*)) s))
            ((and (not upper) (= code #x130)) (write-char #\i s) (write-char (code-char #x307) s))
            ((and (not upper) (= code #x3a3) (cased-neighbor text i -1)
                  (not (cased-neighbor text i 1))) (write-char (code-char #x3c2) s))
            (t (write-char (simple-case-character c upper) s))))))

(define-string-var "upper-case" ((s)) "Convert s to uppercase."
  (s) (change-case (receiver-text s) t))
(define-string-var "lower-case" ((s)) "Convert s to lowercase."
  (s) (change-case (receiver-text s) nil))
(define-string-var "capitalize" ((s)) "Uppercase the first scalar and lowercase the rest." (s)
  (let ((text (receiver-text s)))
    (if (< (length text) 2) (change-case text t)
        (concatenate 'string (change-case (subseq text 0 1) t)
                             (change-case (subseq text 1) nil)))))
