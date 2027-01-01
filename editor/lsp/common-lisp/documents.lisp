;;;; Per-connection snapshots. Only the wire boundary uses JS values and
;;;; encoded positions. All source spans are half-open CL character offsets.
(defpackage #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp
  (:use #:cl)
  (:export #:start-server #:stop-server #:serve-stdio #:connect))
(in-package #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp)

(defstruct session provider open-buffers-only socket stdio send (state :new) (encoding "utf-16") pull publish-version hierarchy
  folding-lines folding-limit
  deadline features indexed changed (index (make-hash-table :test 'equal))
  (sources (make-hash-table :test 'equal))
  (source-size 0)
  (documents (make-hash-table :test 'equal)))

(defstruct document uri version text lines columns regions edit due problems barrier
  definitions contexts packages exports proclamations project contributions dependencies lint references)
(defstruct context namespace aliases nicknames uses imports uncertain)
(defstruct binding name owner kind params doc site form document context installed)
(defstruct job message method id size cancelled)
(defvar *job* nil)
(defvar *diagnostic-inbox* nil)

(defun fail (code message)
  (throw 'failure (js:object "code" code "message" message)))

(defun invalid ()
  (fail -32602 "Invalid parameters"))

(defun checkpoint ()
  (when (and *job* (job-cancelled *job*)) (fail -32800 "Request cancelled"))
  (when (and *diagnostic-inbox* (foreground-waiting-p *diagnostic-inbox*))
    (throw 'yield-diagnostics t)))

(defun json-array-p (value)
  (and (js:valuep value) (js:from-js (js:invoke (js:global "Array") "isArray" value))))

(defun json-object-p (value)
  (and (js:valuep value) (equal (js:typeof value) "object") (not (json-array-p value))))

(defun field (object name)
  (if (and (js:valuep object)
           (js:from-js (js:invoke (js:global "Object") "hasOwn" object name)))
      (js:from-js (js:property object name))
      js:+undefined+))

(defun elements (array)
  (unless (json-array-p array) (invalid))
  (let ((size (truncate (field array "length"))))
    (loop for i below size collect (field array i))))

;; Evict derived closed-file metadata only. Open buffers are owned by the client.
(defconstant +source-cache-limit+ 16777216)

(defun text-field (object name &optional limit)
  (let ((value (field object name)))
    (unless (and (stringp value) (or (not limit) (<= (length value) limit))) (invalid))
    value))

(defun integer-value (value &optional (low -2147483648))
  (when (and (realp value) (<= low value 2147483647) (= value (truncate value)))
    (truncate value)))

(defun document-uri-of (params)
  (let ((uri (text-field (field params "textDocument") "uri" 8192)))
    (unless (plusp (length uri)) (invalid))
    uri))

(defun index-before (offsets point)
  ;; Both line starts and the sparse column offsets begin at zero.
  (let ((lo 0) (hi (length offsets)))
    (loop while (> (- hi lo) 1) do
      (let ((mid (ash (+ lo hi) -1)))
        (if (> (aref offsets mid) point) (setf hi mid) (setf lo mid))))
    lo))

(defun line-starts (text &optional previous from)
  ;; Revisit the preceding line too. Inserting a newline immediately
  ;; after a carriage return can turn two breaks into a single CRLF.
  (let* ((old (and previous (document-lines previous)))
         (line (if old (max 0 (1- (index-before old from))) 0))
         (start (if old (aref old line) 0))
         (starts (make-array (+ line 64) :adjustable t :fill-pointer line)))
    (when old (replace starts old :end2 line))
    (vector-push-extend start starts)
    ;; POSITION scans the packed string directly. Keep each search
    ;; monotone, including on files with mixed LF, CR and CRLF endings.
    (loop with cr = (position #\Return text :start start)
          with lf = (position #\Linefeed text :start start)
          while (or cr lf) do
      (if (and cr (or (not lf) (< cr lf)))
          (let* ((pair (eql (1+ cr) lf)) (next (+ cr (if pair 2 1))))
            (vector-push-extend next starts)
            (setf cr (position #\Return text :start next))
            (when pair (setf lf (position #\Linefeed text :start next))))
          (progn
            (vector-push-extend (1+ lf) starts)
            (setf lf (position #\Linefeed text :start (1+ lf))))))
    starts))

(defun line-end (doc line)
  ;; CRLF is one line break. Neither of its characters belongs to the line.
  (let ((starts (document-lines doc)) (text (document-text doc)))
    (if (= (1+ line) (length starts)) (length text)
        (let ((end (1- (aref starts (1+ line)))))
          (if (and (> end (aref starts line))
                   (char= (char text end) #\Linefeed)
                   (char= (char text (1- end)) #\Return))
              (1- end) end)))))

(defconstant +column-stride+ 256)

(defun units (utf8 c)
  (if utf8 (miricl-utf8:width c) (if (> (char-code c) #xffff) 2 1)))

(defun column-index (doc line start end utf8)
  ;; The encoding is fixed for the session. Index long lines on demand,
  ;; once per snapshot, without allocating anything for short lines.
  (let ((table (or (document-columns doc)
                   (setf (document-columns doc) (make-hash-table)))))
    (or (gethash line table)
        (let* ((text (document-text doc))
               (marks (make-array (1+ (floor (- end start) +column-stride+)) :initial-element 0)))
          (loop for i from 1 below (length marks) for pos from start by +column-stride+ do
            (checkpoint)
            (setf (aref marks i)
                  (+ (aref marks (1- i))
                     (loop for j from pos below (+ pos +column-stride+) sum (units utf8 (char text j))))))
          (setf (gethash line table) marks)))))

(defun offset (session doc position)
  (let* ((line (or (integer-value (field position "line") 0) (invalid)))
         (column (or (integer-value (field position "character") 0) (invalid)))
         (starts (document-lines doc)) (text (document-text doc)))
    (when (>= line (length starts)) (return-from offset (length text)))
    (let* ((start (aref starts line)) (end (line-end doc line))
           (encoding (session-encoding session)) (utf8 (equal encoding "utf-8")))
      (when (equal encoding "utf-32") (return-from offset (min end (+ start column))))
      (when (>= column (* 4 (- end start))) (return-from offset end))
      (when (and (>= column +column-stride+) (> (- end start) +column-stride+))
        (let* ((marks (column-index doc line start end utf8))
               (block (index-before marks column)))
          (incf start (* block +column-stride+))
          (decf column (aref marks block))))
      (loop for i from start below end
            when (zerop column) return i
            do (decf column (units utf8 (char text i)))
               ;; An edit cannot split a scalar into partial code units.
               (when (minusp column) (invalid))
            finally (return end)))))

(defun position-at (session doc point)
  (let* ((starts (document-lines doc)) (text (document-text doc))
         (line (index-before starts point)) (start (aref starts line)) (end (line-end doc line))
         (stop (min point end)) (column (- stop start)) (encoding (session-encoding session)))
    (unless (equal encoding "utf-32")
      (let ((utf8 (equal encoding "utf-8")) (base 0))
        (when (and (>= column +column-stride+) (> (- end start) +column-stride+))
          (let ((block (floor column +column-stride+)))
            (setf base (aref (column-index doc line start end utf8) block))
            (incf start (* block +column-stride+))))
        (setf column (+ base (loop for i from start below stop sum (units utf8 (char text i)))))))
    (js:object "line" line "character" column)))

(defun span (session doc start end)
  (js:object "start" (position-at session doc start) "end" (position-at session doc end)))

(defun snapshot (uri version text &optional previous from)
  (make-document :uri uri :version version :text text :lines (line-starts text previous from)))

;; The interval [from,until) is in the latest text. Past UNTIL, subtract
;; SHIFT to get an offset in the last parsed version. Retain the tree once,
;; even if the client sends hundreds of changes before the next request.
(defstruct edit regions from until (shift 0))

(defun compose-edit (edit from to width)
  (let ((delta (- width (- to from))))
    (setf (edit-from edit) (min from (edit-from edit))
          (edit-until edit) (+ delta (max to (edit-until edit))))
    (incf (edit-shift edit) delta)))

(defun apply-edits (session old uri version changes)
  ;; Do not expose an intermediate version, even to another query on this socket.
  (let ((doc old) (items (elements changes))
        (edit (cond ((and old (document-edit old)) (copy-edit (document-edit old)))
                    ((and old (document-regions old))
                     (make-edit :regions (document-regions old)
                                :from (length (document-text old)) :until 0)))))
    (unless items
      ;; An empty change list advances the version of a synchronized buffer.
      (unless (and old (document-text old)) (invalid))
      (setf doc (make-document :uri uri :version version :text (document-text old)
                               :lines (document-lines old))))
    (dolist (change items)
      (checkpoint)
      (let ((range (field change "range")) (width (field change "rangeLength"))
            (insert (text-field change "text")) (start nil))
        ;; rangeLength is deprecated. Use range for both endpoints and
        ;; never interpret a malformed partial edit as a full replacement.
        (unless (or (eq width js:+undefined+)
                    (and (not (eq range js:+undefined+)) (integer-value width 0)))
          (invalid))
        (if (eq range js:+undefined+)
            (setf edit nil)
            (let* ((text (or (and doc (document-text doc)) (invalid)))
                   (from (offset session doc (field range "start")))
                   (to (offset session doc (field range "end")))
                   (size (+ (- (length text) (- to from)) (length insert))))
              (when (> from to) (invalid))
              (setf start from)
              (when edit (compose-edit edit from to (length insert)))
              (let ((next (make-string size)))
                (replace next text :end2 from)
                (replace next insert :start1 from)
                (replace next text :start1 (+ from (length insert)) :start2 to)
                (setf insert next))))
        (setf doc (snapshot uri version insert (and start doc) start))))
    (setf (document-edit doc) edit)
    doc))

(defun set-document (session uri doc)
  (let* ((table (session-documents session)) (old (gethash uri table)))
    (when old (withdraw-document session old))
    (setf (session-indexed session) nil (session-changed session) t)
    (if doc (setf (gethash uri table) doc) (remhash uri table))))
