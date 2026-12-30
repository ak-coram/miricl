;;;; Evaluate editor text with the same reader and compiler as file loads.
(in-package #:miriel)

(dolist (name '("eval-buffer-list" "load-read-function"))
  (el-defvar (el-intern name) nil))
(defun editor-read-stream (input)
  ;; A marker has its own cursor, independent of point and of narrowing
  ;; at the start of the buffer. Both readers stop at the accessible end.
  (let* ((marker (el-marker-p input))
         (buffer (if marker (or (el-marker-buffer input)
                                (el-error "Marker does not point anywhere"))
                     (el-check-buffer input))))
    (unless (el-buffer-name buffer) (el-signal "end-of-file" (list buffer)))
    (let ((start (if marker (el-marker-position input) (el-buffer-point buffer)))
          (end (el-point-max buffer))
          (text (el-buffer-text buffer)) (skip 0))
      (flet ((advance (position)
               (if marker (setf (el-marker-position input) position)
                   (setf (el-buffer-point buffer) position))))
        (handler-case
            (let* ((source
                     (cond
                       ((>= start end) "")
                       ((eq input *el-buffer*)
                        ;; Search/read loops can share the private decoded
                        ;; text. Tokens copy their spelling. Check bounds
                        ;; here so a reader error can never expose the slice.
                        (multiple-value-bind (slice base)
                            (el-search-buffer-string (1- start) (1- end))
                          (let ((at (- start 1 base)))
                            (unless (<= 0 at (length slice))
                              (el-error "Invalid buffer read position ~D" start))
                            (if (stringp slice)
                                (progn (setq skip at) slice)
                                ;; Extended character conversion has its
                                ;; own source-offset map. Limit it to input.
                                (subseq slice at)))))
                       (t
                        (el-buffer-output (el-text-slice text (el-byte-offset text (1- start))
                                                         (el-byte-offset text (1- end)) t) buffer))))
                   (pair (el-read-from-string source skip)))
              (advance (+ start (- (cdr pair) skip)))
              (car pair))
          (incomplete-input ()
            (when (< start end) (advance end))
            (el-signal "end-of-file" (unless marker (list buffer))))
          (elisp-error (condition)
            (when (eq (el-error-symbol condition) (el-intern "invalid-read-syntax"))
              (let ((offset (second (el-error-data condition))))
                (when (and (integerp offset) (<= skip offset) (< start end))
                  (advance (min end (+ start (- offset skip) 1)))
                  ;; GNU reports the reader's current buffer location
                  ;; after consuming the offending token. A marker only
                  ;; advances its independent cursor.
                  (setf (cdr (el-error-data condition))
                        (unless marker
                          (el-with-thread-buffer (buffer)
                            (list (1+ (- (el-current-line) (el-first-accessible-line)))
                                  (editor-current-column))))))))
            (error condition)))))))

(setq *el-read-stream* #'editor-read-stream)

(defun editor-read-shorthands (source)
  ;; Follow load-with-code-conversion. Parse in a temporary buffer and
  ;; return to the caller's buffer before evaluating the first form.
  (let ((reader (el-cell (el-intern "hack-read-symbol-shorthands-function"))))
    (when (and reader (not (eq reader *el-void*)))
      (let ((buffer (el-create-buffer (el-unique-buffer-name " *load*") t))
            (*el-match-data* nil) (*el-match-buffer* nil))
        (unwind-protect
             (el-with-thread-buffer (buffer)
               (el-insert source)
               (el-funcall reader))
          (el-kill-buffer buffer))))))

(setq *el-shorthands-reader* #'editor-read-shorthands)

;; In Emacs 31.1 the evaluation history variable is deliberately non-special.
(let ((key (el-intern "values")))
  (unless (el-toplevel-boundp key) (setf (gethash key *el-globals*) nil)))

(defun el-buffer-dialect (buffer)
  ;; A selection can start below the cookie. Inspect only the header, even
  ;; when evaluating a small region of a large buffer.
  (let* ((key (el-intern "lexical-binding")) (*el-locals* (el-buffer-locals buffer))
         (text (el-buffer-text buffer)))
    (if (el-local-p key)
        (not (null (el-value key)))
        (source-lexical-p (el-text-slice text 0 (el-line-offset text 2 t))
                          (not (null (gethash key *el-globals*)))))))

(defun el-evaluate-text (source buffer position file &optional include)
  (let* ((text (el-buffer-text buffer)) (start (1- position))
         (line (el-line-index text start)))
    (multiple-value-bind (input *el-source-codes*) (el-reader-source source)
      (eval-source input :mode *el-evaluation-mode* :file (el-display-string (or file (el-buffer-name buffer)))
                   :lexical (el-buffer-dialect buffer)
                   :start start :line (1+ line) :column (- position (el-line-offset text line))
                   :include include))))

(defun el-evaluation-history (file replace)
  (let* ((key (el-intern "load-history")) (history (el-value key))
         (items (el-value (el-intern "current-load-list"))))
    (el-list-length history)
    (el-list-length items)
    (let* ((definitions (reverse items))
           (old (assoc file history :test #'el-equal)))
      (when (and old (not replace))
        (el-list-length old)
        (setf definitions
              (append definitions (remove-if (lambda (item) (member item definitions :test #'el-equal))
                                             (cdr old)))))
      (el-set key (cons definitions (remove old history))))))

(defun editor-output (stream text ensure)
  (let* ((marker (when (el-marker-p stream) stream))
         (buffer (cond (marker (or (el-marker-buffer marker)
                                   (el-error "Marker does not point anywhere")))
                       ((el-buffer-p stream) stream)
                       (t (el-signal "invalid-function" (list stream))))))
    (el-with-thread-buffer (buffer)
      ;; Printing to a marker advances the marker even if its insertion
      ;; type is nil. Point follows text inserted at or before it.
      (let ((saved (when marker (el-copy-marker (el-point) t))))
        (unwind-protect
             (progn
               (when marker (el-goto marker))
               (unless (and ensure (= (el-point) (el-line-beginning)))
                 (el-insert text)
                 (when marker (el-set-marker marker (el-point)))
                 t))
          (when (and saved (el-marker-buffer saved))
            (el-goto saved)
            (el-set-marker saved nil)))))))

(setf (gethash 'el-buffer *el-object-printers*)
      (lambda (b out noescape)
        (let ((name (and (el-buffer-name b) (el-display-string (el-buffer-name b)))))
          (cond ((not name) (write-string "#<killed buffer>" out))
                (noescape (write-string name out))
                (t (format out "#<buffer ~A>" name)))))
      (gethash 'el-marker *el-object-printers*)
      (lambda (m out noescape)
        (declare (ignore noescape))
        (write-string "#<marker " out)
        (when (el-marker-advance m) (write-string "(moves after insertion) " out))
        (if (el-marker-buffer m)
            (format out "at ~D in ~A>" (el-marker-position m)
                    (el-display-string (el-buffer-name (el-marker-buffer m))))
            (write-string "in no buffer>" out))))

(setq *el-unibyte-output*
      (lambda (stream)
        (let ((buffer (cond ((el-buffer-p stream) stream)
                            ((el-marker-p stream) (el-marker-buffer stream)))))
          (and buffer
               (not (gethash (el-intern "enable-multibyte-characters") (el-buffer-locals buffer)))))))

(setq *el-output-receiver* #'editor-output)

(defun el-evaluate-buffer-forms (buffer from to file stream print whole)
  (when (and file (not (el-string-p file))) (el-wrong-type "stringp" file))
  (when (el-value (el-intern "load-read-function"))
    (el-error "Custom load-read-function is unsupported"))
  ;; Read a snapshot, so editing during evaluation cannot invalidate source
  ;; ranges. Each top-level form takes effect before reading the next.
  (let ((source (el-buffer-value from to buffer))
        (*el-loading* (cons file *el-loading*)))
    (progv (mapcar #'el-intern '("current-load-list" "eval-buffer-list"
                                 "standard-input" "standard-output"))
        (list (list file) (cons buffer (el-value (el-intern "eval-buffer-list")))
              buffer (or stream (if print t (el-intern "symbolp"))))
      (el-evaluate-text
       source buffer from file
       (lambda (form)
         (unless (el-buffer-name buffer) (el-error "Reading from killed buffer"))
         ;; eval-buffer advances the input buffer to just after the form.
         ;; eval-region reads without moving the caller's point.
         (let ((range (and whole (el-form-range form))))
           (when range
             (setf (el-buffer-point buffer)
                   (min (+ from (cdr range)) (1+ (el-text-size (el-buffer-text buffer)))))))
         (if stream
             ;; Use the reader's source bindings to capture *each* result.
             ;; Returning nil tells eval-source the form is already handled.
             (let ((value (el-run-form form nil nil)) (key (el-intern "values")))
               (el-set key (cons value (el-value key)))
               (el-funcall (el-intern (if (eq stream t) "prin1" "print")) value)
               nil)
             t)))
      (el-evaluation-history file whole)))
  nil)

(def-el "eval-buffer" (&optional buffer stream filename unibyte print)
  ;; UNIBYTE is obsolete and ignored in GNU Emacs 31.1.
  (declare (ignore unibyte))
  (let ((input (el-live-buffer (or buffer *el-buffer*)))
        (saved (el-copy-marker (el-point))))
    (unwind-protect
         (el-evaluate-buffer-forms input 1 (1+ (el-text-size (el-buffer-text input)))
                                   (or filename (el-buffer-file input)) stream print t)
      (when (el-marker-buffer saved)
        (el-set-buffer (el-marker-buffer saved))
        (el-goto saved)
        (el-set-marker saved nil)))))

(def-el "eval-region" (start end &optional stream read-function)
  (when (and read-function (not (eq read-function (el-intern "read"))))
    (el-error "Custom eval-region readers are unsupported"))
  (let ((a (max 1 (el-position start))) (b (el-position end)))
    (unless (<= 1 b (el-point-max)) (el-signal "args-out-of-range" (list 1 b)))
    (when (< a b)
      (el-evaluate-buffer-forms *el-buffer* a b (el-buffer-file *el-buffer*) stream nil nil))))

(defun el-preceding-form-start (source)
  ;; The basic command accepts complete top-level forms. Let the reader
  ;; handle quotation, comments, escaped delimiters and character syntax.
  (let ((*el-source-ranges* nil) (end (length source)) (pos 0) last)
    (loop while (< (setq pos (el-skip-space source pos end)) end)
          do (setf last pos pos (nth-value 1 (read-elisp source pos end))))
    (or last (el-error "No preceding expression"))))

(def-el "eval-last-sexp" (prefix)
  (let* ((buffer *el-buffer*) (text (el-buffer-value 1 (el-point)))
         (start (multiple-value-bind (input *el-source-codes*) (el-reader-source text)
                  (el-preceding-form-start input)))
         (value (el-evaluate-text (subseq text start) buffer (1+ start) (el-buffer-file buffer)))
         (printed (print-elisp value)))
    (if (or (null prefix) (eq prefix (el-intern "-")))
        (el-funcall (el-intern "message") "%s" printed)
        (let ((previous *el-buffer*))
          (unwind-protect
               (progn (el-set-buffer buffer) (el-insert printed))
            (when (el-buffer-name previous) (el-set-buffer previous)))))
    value))
