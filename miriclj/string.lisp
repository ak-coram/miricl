;;;; Clojure strings expose UTF-16 code units. Keep ordinary text in guest
;;;; strings and retain raw units only when the text has an unpaired surrogate.
(in-package #:miriclj)

(defstruct (surrogate (:constructor make-surrogate (code))) code)
(defstruct (unit-string (:constructor make-unit-string (units))) units)

(defmethod make-load-form ((value unit-string) &optional environment)
  (declare (ignore environment))
  `(make-unit-string ',(unit-string-units value)))

(defun clj-character-p (value) (or (characterp value) (surrogate-p value)))
(defun clj-character-code (value)
  (if (characterp value) (char-code value) (surrogate-code value)))
(defun code-unit-character (code)
  (if (<= #xd800 code #xdfff) (make-surrogate code) (code-char code)))

(defun clj-string-p (value) (or (stringp value) (unit-string-p value)))
(defun require-text (value)
  (unless (clj-string-p value) (raise-clj :type "Expected a string"))
  value)

(defmacro supplementary-unit (code lowp)
  `(if ,lowp (+ #xdc00 (logand ,code #x3ff))
       (+ #xd800 (ash (- ,code #x10000) -10))))

(defun push-code-units (code buffer)
  (if (< code #x10000) (vector-push-extend code buffer)
      (progn
        (vector-push-extend (supplementary-unit code nil) buffer)
        (vector-push-extend (supplementary-unit code t) buffer))))

(defun append-text-units (text buffer)
  (if (unit-string-p text)
      (loop for unit across (unit-string-units text) do (vector-push-extend unit buffer))
      (loop for c across text do (push-code-units (char-code c) buffer)))
  buffer)

(defun text-units (text)
  (if (unit-string-p text) (unit-string-units text)
      (append-text-units text (make-array (length text) :adjustable t :fill-pointer 0))))

(defun text-from-units (units)
  (with-output-to-string (stream)
    (loop with size = (length units) for i from 0 below size
          for unit = (aref units i) do
      (cond ((<= #xd800 unit #xdbff)
             (let ((low (and (< (1+ i) size) (aref units (1+ i)))))
               (unless (and low (<= #xdc00 low #xdfff))
                 (return-from text-from-units (make-unit-string units)))
               (incf i)
               (write-char (code-char (+ #x10000 (ash (- unit #xd800) 10) (- low #xdc00))) stream)))
            ((<= #xdc00 unit #xdfff) (return-from text-from-units (make-unit-string units)))
            (t (write-char (code-char unit) stream))))))

(defun text-length (text)
  (if (unit-string-p text) (length (unit-string-units text))
      (+ (length text) (loop for c across text count (> (char-code c) #xffff)))))

(defun text-lookup (text index)
  ;; Guest strings store scalar characters. Advance by one or two UTF-16
  ;; units until reaching the requested unit, which may split a pair.
  (when (>= index 0)
    (if (unit-string-p text)
        (let ((units (unit-string-units text)))
          (when (< index (length units))
            (return-from text-lookup (values (code-unit-character (aref units index)) t))))
        (loop for c across text for code = (char-code c) do
          (cond ((> code #xffff)
                 (when (< index 2)
                   (return-from text-lookup
                     (values (make-surrogate (supplementary-unit code (plusp index))) t)))
                 (decf index 2))
                ((zerop index) (return-from text-lookup (values (code-unit-character code) t)))
                (t (decf index))))))
  (values nil nil))

(defcore "subs" (2 3) (text start &optional (end nil supplied))
  (let* ((units (text-units (require-text text))) (length (length units))
         (from (checked-int-argument start)) (to (if supplied (checked-int-argument end) length)))
    (unless (<= 0 from to length) (raise-clj :bounds "Invalid substring bounds ~A ~A" from to))
    (text-from-units (subseq units from to))))

(defun text-character-seq (text)
  (let ((units (text-units text)))
    (labels ((step-at (index)
               (when (< index (length units))
                 (let ((remaining (- (length units) index)))
                   (sequence-position remaining
                     (code-unit-character (aref units index))
                     (step-at (1+ index))
                     index 1)))))
      (step-at 0))))

(defun scalar-text-value (value)
  (cond ((null value) "")
        ((stringp value) value)
        ((characterp value) (string value))
        ;; ~D prints ratios as decimal-base ~A. Keep custom pprint dispatch
        ;; through PR-VALUE when pretty printing is enabled.
        ((and (rationalp value) (not *print-pretty*)) (format nil "~D" value))
        ((unit-string-p value) value)
        ((clj-pattern-p value) (clj-pattern-source value))
        ((clj-uuid-p value) (clj-uuid-text value))
        ((clj-instant-p value) (with-output-to-string (s) (write-instant value s nil)))
        ((surrogate-p value) (make-unit-string (vector (surrogate-code value))))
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
  ;; mutate an earlier string or return an unpaired UTF-16 unit.
  (let* ((ordinary t)
         (texts (loop for value in values for text = (scalar-text-value value)
                      unless (stringp text) do (setf ordinary nil)
                      collect text)))
    (cond ((not ordinary)
           (let ((units (make-array 16 :adjustable t :fill-pointer 0)))
             (dolist (text texts) (append-text-units text units))
             (text-from-units units)))
          ;; The result type also counts against the argument limit.
          ((< (1+ (length texts)) call-arguments-limit)
           (apply #'concatenate 'string texts))
          (t (with-output-to-string (s) (dolist (text texts) (write-string text s)))))))

(defun receiver-text (value)
  (unless value (raise-clj :type "Cannot convert nil to a string receiver"))
  (scalar-text-value value))

(defun string-predicate (receiver pattern operation)
  (let* ((text (text-units (receiver-text receiver))) (needle (text-units (require-text pattern)))
         (n (length text)) (size (length needle)))
    (clj-bool
     (and (<= size n)
          (ecase operation
            (:prefix (null (mismatch needle text :end2 size)))
            (:suffix (null (mismatch needle text :start2 (- n size))))
            (:contains (search needle text)))))))

(defun java-whitespace-p (unit)
  ;; Character.isWhitespace excludes non-breaking space, figure space and
  ;; narrow non-breaking space from the Unicode space separators.
  (or (<= 9 unit 13) (<= 28 unit 32) (= unit #x1680)
      (<= #x2000 unit #x2006) (<= #x2008 unit #x200a)
      (<= #x2028 unit #x2029) (= unit #x205f) (= unit #x3000)))

(defun reverse-text (input)
  (let* ((units (reverse (text-units (require-text input)))) (size (length units)))
    ;; StringBuilder reverses individual units then restores valid pairs.
    (loop for i from 1 below size
          when (and (<= #xdc00 (aref units (1- i)) #xdfff)
                    (<= #xd800 (aref units i) #xdbff))
            do (rotatef (aref units i) (aref units (1- i))) (incf i))
    (text-from-units units)))

(defun split-text-lines (input)
  (let* ((units (text-units (require-text input))) (start 0) (parts nil))
    (loop for end from 0 below (length units) when (= 10 (aref units end)) do
      (push (text-from-units (subseq units start
                              (if (and (> end start) (= 13 (aref units (1- end)))) (1- end) end)))
            parts)
      (setf start (1+ end)))
    (push (text-from-units (subseq units start)) parts)
    (when (plusp start)
      (loop while (and parts (equal "" (car parts))) do (pop parts)))
    (vector-value (nreverse parts))))

(defun escape-text (input cmap)
  (let ((buffer (make-array 16 :adjustable t :fill-pointer 0)))
    (loop for unit across (text-units (require-text input))
          for replacement = (invoke-value-1 cmap (code-unit-character unit)) do
      (if (truthy-p replacement) (append-text-units (scalar-text-value replacement) buffer)
          (vector-push-extend unit buffer)))
    (text-from-units buffer)))

(defun join-text (first &optional (second nil supplied))
  (let ((buffer (make-array 16 :adjustable t :fill-pointer 0))
        (separator (if supplied (scalar-text-value first) "")))
    (loop for cursor = (seq-value (if supplied second first)) then (seq-next cursor)
          while cursor for index from 0 do
      (unless (zerop index) (append-text-units separator buffer))
      (append-text-units (scalar-text-value (seq-first cursor)) buffer))
    (text-from-units buffer)))

(defmacro define-string-var (name (min max) parameters &body body)
  `(install-var "clojure.string" ,name
     (lambda (&rest args)
       (unless (<= ,min (length args) ,max)
         (raise-clj :arity "~A called with ~D arguments" ,name (length args)))
       (apply (lambda ,parameters ,@body) args))))

(define-string-var "reverse" (1 1) (s) (reverse-text s))
(define-string-var "trim" (1 1) (s)
  (let* ((units (text-units (require-text s)))
         (start (position-if-not #'java-whitespace-p units)))
    (if start
        (text-from-units (subseq units start
                           (1+ (position-if-not #'java-whitespace-p units :from-end t))))
        "")))
(define-string-var "split-lines" (1 1) (s) (split-text-lines s))
(define-string-var "escape" (2 2) (s cmap) (escape-text s cmap))
(define-string-var "join" (1 2) (&rest args) (apply #'join-text args))
(define-string-var "blank?" (1 1) (s)
  (clj-bool (or (not (truthy-p s)) (every #'java-whitespace-p (text-units (require-text s))))))
(define-string-var "starts-with?" (2 2) (s needle) (string-predicate s needle :prefix))
(define-string-var "ends-with?" (2 2) (s needle) (string-predicate s needle :suffix))
(define-string-var "includes?" (2 2) (s needle) (string-predicate s needle :contains))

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

(defun case-scalar-text (text upper)
  ;; The default locale for the portable runtime has language-neutral casing.
  (with-output-to-string (s)
    (loop for c across text for i from 0 for code = (char-code c) do
      (cond ((and upper (>= code #xdf) (assoc code *upper-expansions*))
             (write-string (cdr (assoc code *upper-expansions*)) s))
            ((and (not upper) (= code #x130)) (write-char #\i s) (write-char (code-char #x307) s))
            ((and (not upper) (= code #x3a3) (cased-neighbor text i -1)
                  (not (cased-neighbor text i 1))) (write-char (code-char #x3c2) s))
            (t (write-char (simple-case-character c upper) s))))))

(defun change-case (text upper)
  (if (stringp text) (case-scalar-text text upper)
      ;; Case changes operate on scalar runs on each side of an unpaired unit.
      (let ((units (text-units text)) (out (make-array 16 :adjustable t :fill-pointer 0)) (start 0))
        (flet ((flush-run (end)
                 (append-text-units (case-scalar-text (text-from-units (subseq units start end)) upper) out)))
          (loop for i from 0 below (length units) for unit = (aref units i) do
            (when (<= #xd800 unit #xdfff)
              (if (and (< unit #xdc00) (< (1+ i) (length units))
                       (<= #xdc00 (aref units (1+ i)) #xdfff)) (incf i)
                  (progn (flush-run i) (vector-push-extend unit out) (setf start (1+ i))))))
          (flush-run (length units)))
        (text-from-units out))))

(define-string-var "upper-case" (1 1) (s) (change-case (receiver-text s) t))
(define-string-var "lower-case" (1 1) (s) (change-case (receiver-text s) nil))
(define-string-var "capitalize" (1 1) (s)
  ;; Clojure splits at JVM char index 1 even if that divides a surrogate pair.
  (let ((units (text-units (receiver-text s))))
    (if (< (length units) 2) (change-case (text-from-units units) t)
        (string-values (list (change-case (text-from-units (subseq units 0 1)) t)
                             (change-case (text-from-units (subseq units 1)) nil))))))
