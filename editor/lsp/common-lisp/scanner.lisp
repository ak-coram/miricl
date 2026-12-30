;;;; Standard Common Lisp reader syntax, without constructing Lisp objects
;;;; from the source or invoking reader functions in the server's image.
(in-package #:miricl-lsp)

(defparameter *feature-context* (make-context :namespace "KEYWORD"))

(defun feature-selected-p (form)
  ;; Return the result and whether the feature expression was understood.
  ;; Names in a feature test default to KEYWORD. Resolve escapes and explicit
  ;; qualification, but never intern a symbol just to test its membership.
  (labels ((unknown () (return-from feature-selected-p (values nil nil)))
           (identifier (node)
             (let ((text (atom-text node)))
               (unless text (unknown))
               (unless (eql 0 (search "#:" text))
                 (multiple-value-bind (owner name) (resolve-name *feature-context* text)
                   (let ((package (if owner (source-package owner) (symbol-package :and))))
                     (unless package (unknown))
                     (find-symbol name package))))))
           (present (symbol)
             (loop for tail = *features* then (cdr tail) repeat 1024
                   while (consp tail) when (eq symbol (car tail)) return t
                   finally (when tail (unknown))))
           (test (node)
             (cond ((atom-text node)
                    (multiple-value-bind (symbol found) (identifier node)
                      (and found (present symbol))))
                   ((and node (eq (node-kind node) :list))
                    (let ((items (parts node)))
                      (if items
                          (case (identifier (first items))
                            (:and (every #'test (rest items)))
                            (:or (some #'test (rest items)))
                            (:not (unless (and (cdr items) (null (cddr items))) (unknown))
                                  (not (test (second items))))
                            (otherwise (unknown)))
                          (present nil))))
                   (t (unknown)))))
    (values (test form) t)))

;; Only ASCII characters have special syntax. In particular # is a
;; non-terminating macro character and can occur inside an ordinary token.
(defparameter *token-classes*
  (let ((table (make-array 128 :initial-element nil)))
    (dolist (c '(#\Space #\Page #\Tab #\Newline #\Return))
      (setf (aref table (char-code c)) :space))
    (dolist (c '(#\( #\) #\" #\; #\' #\, #\`))
      (setf (aref table (char-code c)) :delimiter))
    (setf (aref table (char-code #\\)) :escape
          (aref table (char-code #\|)) :bars)
    table))

(defun scan-region (doc region stop remaining)
  ;; STOP is a desired boundary only. Finish the current top-level object
  ;; before returning, including any operands a prefix still needs.
  (declare (optimize (speed 3) (space 1)))
  (let* ((text (document-text doc)) (size (length text)) (classes *token-classes*)
         (base (region-start region)) (pos base) (top base) (budget remaining)
         (suppressed nil) (forms nil))
    (labels
        ((issue (start reason) (scan-problem doc region start reason))
         (barrier ()
           (unless (region-opaque region)
             (setf (region-opaque region) (- top base))))
         (emit (start kind &optional children incomplete)
           (when (zerop remaining)
             (scan-problem doc region start "Analysis stopped at the form limit." 3)
             (throw 'limit t))
           (decf remaining)
           (when (zerop (logand remaining 1023)) (checkpoint))
           ;; In discarded input just distinguish an object from a comment.
           ;; Charge the same budget even when skipping the allocation.
           (when suppressed (return-from emit t))
           (when (or (and (eq kind :atom) (> (- pos start) 1024))
                     (and (eq kind :string) (> (- pos start) 8192)))
             (setf kind :opaque))
           (make-node :region region :begin (- start base) :finish (- pos base)
                      :kind kind :children children :incomplete incomplete
                      :text (when (or (eq kind :atom) (eq kind :string))
                              (subseq text start pos))))
         (comment (start &optional incomplete)
           (let ((node (emit start :comment nil incomplete)))
             (unless suppressed (push node (region-comments region))))
           nil)
         (line-comment (start)
           (setf pos (loop for i from pos below size for c = (char text i)
                           when (or (char= c #\Newline) (char= c #\Return)) return i
                           finally (return size)))
           (comment start t))
         (block-comment (start)
           (let ((level 1) (i pos))
             (loop while (and (plusp level) (< (1+ i) size)) do
               (let ((c (char text i)))
                 (cond ((and (char= c #\#) (char= (char text (1+ i)) #\|))
                        (incf i 2) (incf level))
                       ((and (char= c #\|) (char= (char text (1+ i)) #\#))
                        (incf i 2) (decf level))
                       (t (incf i)))))
             (setf pos (if (zerop level) i size))
             (when (plusp level) (issue start "Unterminated block comment"))
             (comment start (plusp level))))
         (next-char ()
           (loop for i from pos below size for c = (char text i) for code = (char-code c)
                 unless (and (< code 128) (eq (aref classes code) :space))
                   do (setf pos i) (return c)
                 finally (setf pos size)))
         (token (start kind i)
           ;; A single escape also quotes a vertical bar inside |...|.
           (let ((bars nil) (missing nil))
             (loop while (< i size) do
               (let ((code (char-code (char text i))))
                 (case (and (< code 128) (aref classes code))
                   (:escape (incf i)
                            (if (< i size) (incf i) (setf missing t)))
                   (:bars (setf bars (not bars)) (incf i))
                   ((:space :delimiter) (if bars (incf i) (return)))
                   (otherwise (incf i)))))
             (setf pos i)
             (cond (missing (issue start "Missing escaped character"))
                   (bars (issue start "Unterminated escaped symbol")))
             (emit start kind nil (or missing bars))))
         (literal (start)
           (let ((i pos))
             (loop while (< i size) do
               (let ((c (char text i)))
                 (incf i)
                 (cond ((char= c #\") (setf pos i) (return-from literal (emit start :string)))
                       ((and (char= c #\\) (< i size)) (incf i)))))
             (setf pos size)
             (issue start "Unterminated string")
             (emit start :string nil t)))
         (group (start kind depth)
           (let ((children nil) (closed nil))
             (loop for c = (next-char) do
               (cond ((not c) (issue start "Missing closing )") (return))
                     ((char= c #\)) (incf pos) (setf closed t) (return))
                     (t (let ((item (one c depth)))
                          (when (and item (not suppressed)) (push item children))))))
             (emit start kind (nreverse children) (not closed))))
         (required (start depth)
           (loop for c = (next-char) do
             (when (or (not c) (char= c #\)))
               (issue start "Expected a form")
               (return nil))
             (let ((item (one c depth))) (when item (return item)))))
         (prefix (start depth kind)
           (let ((item (required start depth)))
             (emit start kind (when (and item (not suppressed)) (list item)) (not item))))
         (conditional (start depth positive)
           ;; Even inside a skipped object, nested conditionals can consume
           ;; input and return zero objects. Always parse their feature tests.
           (let* ((outer (shiftf suppressed nil)) (feature (required start depth)))
             (multiple-value-bind (selected known) (feature-selected-p feature)
               (unless known (barrier))
               (let ((include (and known (eq selected positive))))
                 (setf suppressed (or outer (not include)))
                 (let ((body (required start depth)))
                   (setf suppressed outer)
                   ;; Keep the dispatch and its feature expression for
                   ;; structural selection. The body already belongs to
                   ;; the ordinary syntax tree when selected.
                   (when (and include (not outer))
                     (push (make-node :kind :prefix :region region
                                      :begin (- start base) :finish (- pos base)
                                      :children (when feature (list feature)))
                           (region-conditionals region)))
                   (if include body (comment start)))))))
         (dispatch (start depth)
           ;; A numeric prefix need never be converted to an integer.
           (loop while (and (< pos size) (digit-char-p (char text pos))) do (incf pos))
           (when (= pos size)
             (issue start "Missing dispatch character")
             (return-from dispatch (emit start :opaque nil t)))
           (let ((c (char-upcase (char text pos))))
             (incf pos)
             (case c
               (#\| (block-comment start))
               (#\' (prefix start depth :function))
               (#\( (group start :vector depth))
               (#\\
                ;; The first character is always escaped, even a delimiter.
                (if (< pos size) (token start :opaque (1+ pos))
                    (progn (issue start "Missing character literal") (emit start :opaque nil t))))
               ((#\+ #\-) (conditional start depth (char= c #\+)))
               (#\: (token start :atom pos))
               ((#\* #\B #\O #\X #\R) (token start :opaque pos))
               (#\# (emit start :opaque))
               (#\= (if suppressed (comment start) (prefix start depth :opaque)))
               ((#\. #\A #\C #\P #\S) (prefix start depth :opaque))
               (otherwise
                (cond ((and (char= c #\!) (zerop start)) (line-comment start))
                      (t
                       ;; A user reader can consume arbitrary text and return
                       ;; no object. Recover for navigation only from here.
                       (barrier)
                       (if (and (< pos size) (find (char text pos) "(\"'"))
                           (prefix start depth :opaque)
                           (token start :opaque pos))))))))
         (one (c level)
           (when (>= level 96)
             (scan-problem doc region pos "Analysis stopped at the nesting limit." 3)
             (throw 'limit t))
           (let ((start pos) (depth (1+ level)))
             (incf pos)
             (case c
               (#\( (group start :list depth))
               (#\; (line-comment start))
               (#\" (literal start))
               (#\# (dispatch start depth))
               ((#\' #\`) (prefix start depth :quoted))
               (#\, (when (and (< pos size) (find (char text pos) "@.")) (incf pos))
                    (prefix start depth :prefix))
               (otherwise (token start :atom start))))))
      (let ((limit
              (catch 'limit
                (loop while (< pos stop) do
                  (let ((c (next-char)))
                    (unless c (return))
                    (setf top pos)
                    (if (char= c #\))
                        (progn (issue pos "Unexpected closing delimiter") (incf pos))
                        (let ((form (one c 0))) (when form (push form forms)))))))))
        (setf (region-width region) (- pos base)
              (region-count region) (- budget remaining)
              (region-forms region) (nreverse forms))
        limit))))

(defun operator-name (node)
  ;; For navigation on incomplete input. Diagnostics additionally verify
  ;; the actual operator's identity in its package and lexical context.
  (when (and node (eq (node-kind node) :list))
    (let ((text (atom-text (first (parts node)))))
      (when text
        (let ((name (string-downcase text)))
          (cond ((eql 0 (search "cl:" name)) (subseq name 3))
                ((eql 0 (search "common-lisp:" name)) (subseq name 12))
                (t name)))))))
