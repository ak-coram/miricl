;;;; LSP formatting changes leading whitespace only. Walk each line once,
;;;; even for overlapping selections. All positions are in the original
;;;; snapshot, but alignment reflects earlier edits in the same response.
(in-package #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp)

(defun formatting-method-p (method)
  (member method '("textDocument/formatting" "textDocument/rangeFormatting"
                   "textDocument/rangesFormatting" "textDocument/onTypeFormatting")
          :test #'equal))

(defun indentation-lines (session doc method params)
  ;; Inclusive line intervals. The end of a selection at the next line's
  ;; first column excludes that line. A caret selects just its own line.
  (let ((starts (document-lines doc)))
    (flet ((line (object key) (index-before starts (offset session doc (field object key))))
           (interval (range)
             (let* ((a (offset session doc (field range "start")))
                    (b (offset session doc (field range "end")))
                    (last (index-before starts b)))
               (when (> a b) (invalid))
               (cons (index-before starts a)
                     (if (and (< a b) (= b (aref starts last))) (1- last) last)))))
      (cond ((equal method "textDocument/formatting") (list (cons 0 (1- (length starts)))))
            ((equal method "textDocument/onTypeFormatting")
             (let ((n (line params "position")))
               (when (equal (text-field params "ch") (string #\Newline))
                 (values (list (cons n n)) t))))
            ((equal method "textDocument/rangeFormatting") (list (interval (field params "range"))))
            (t (sort (mapcar #'interval (elements (field params "ranges"))) #'< :key #'car))))))

(defstruct indentation session document tabs intervals typing
  point comments (line -1) (edits (js:array)) column-line column-position column)

(defun next-indentation-line (state)
  (let* ((doc (indentation-document state)) (lines (document-lines doc))
         (text (document-text doc)) (next (1+ (indentation-line state))))
    (setf (indentation-point state) nil)
    (loop while (indentation-intervals state) for interval = (first (indentation-intervals state)) do
      (checkpoint)
      (cond ((> next (cdr interval)) (pop (indentation-intervals state)))
            (t
             (setf next (max next (car interval)))
             (when (and (document-barrier doc) (>= (aref lines next) (document-barrier doc)))
               (return))
             (let* ((start (aref lines next)) (end (line-end doc next))
                    (pos (position-if-not (lambda (c) (or (char= c #\Space) (char= c #\Tab)))
                                          text :start start :end end)))
               (when (or pos (indentation-typing state))
                 (setf (indentation-line state) next (indentation-point state) (or pos end))
                 (return))
               (incf next)))))))

(defun indent-column (state pos)
  ;; During a left-to-right walk a long line of lists needs just one scan.
  (let* ((doc (indentation-document state)) (lines (document-lines doc))
         (row (index-before lines pos)) (text (document-text doc)) (tabs (indentation-tabs state))
         (resume (and (eql row (indentation-column-line state))
                      (<= (indentation-column-position state) pos)))
         (column (if resume (indentation-column state) 0)))
    (loop for i from (if resume (indentation-column-position state) (aref lines row)) below pos do
      (incf column (if (char= (char text i) #\Tab) (- tabs (mod column tabs)) 1)))
    (setf (indentation-column-line state) row (indentation-column-position state) pos
          (indentation-column state) column)))

(defun indent-through (state limit width)
  ;; A NIL width skips opaque text, including multiline literals.
  (let* ((doc (indentation-document state)) (text (document-text doc)))
    (loop for point = (indentation-point state) while (and point (<= point limit)) do
      (loop while (and (indentation-comments state)
                       (< (node-end (first (indentation-comments state))) point))
            do (pop (indentation-comments state)))
      (let ((comment (first (indentation-comments state))))
        (when (and width (not (and comment (< (node-start comment) point) (at-point-p comment point))))
          (let* ((line (indentation-line state)) (start (aref (document-lines doc) line)))
            (unless (and (= width (- point start)) (not (find #\Tab text :start start :end point)))
              ;; Existing tabs affect alignment, but edits always use spaces.
              (when (>= width array-dimension-limit)
                (fail -32602 "The requested indentation exceeds the maximum string length"))
              (js:invoke (indentation-edits state) "push"
                (js:object "range" (span (indentation-session state) doc start point)
                           "newText" (make-string width :initial-element #\Space))))
            (setf (indentation-column-line state) line (indentation-column-position state) point
                  (indentation-column state) width))))
      (next-indentation-line state))))

(defun indent-document (session doc method params)
  (let* ((options (field params "options"))
         (tabs (or (integer-value (field options "tabSize") 1) (invalid)))
         (spaces (field options "insertSpaces")))
    (unless (or (eq spaces t) (null spaces)) (invalid))
    (multiple-value-bind (intervals typing) (indentation-lines session doc method params)
      (let ((state (make-indentation :session session :document doc :tabs tabs
                                     :intervals intervals :typing typing)))
        (next-indentation-line state)
        (when (indentation-point state) (walk-indentation session doc state))
        (indentation-edits state)))))
