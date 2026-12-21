;;;; Per-connection snapshots. Only the wire boundary uses JS values and
;;;; encoded positions. All source spans are half-open CL character offsets.
(defpackage #:miricl-lsp
  (:use #:cl)
  (:export #:start-server #:stop-server #:serve-stdio #:connect))
(in-package #:miricl-lsp)

(defstruct session socket stdio send (state :new) (encoding "utf-16") pull publish-version hierarchy
  (documents (make-hash-table :test 'equal)) (size 0))

(defstruct document uri version text lines columns forms comments definitions problems contexts exports)
(defstruct context namespace aliases refers)
(defstruct binding name owner kind params doc site form document local private)
(defstruct job message method id size cancelled)
(defvar *job* nil)

(defun fail (code message)
  (throw 'failure (js:object "code" code "message" message)))

(defun invalid ()
  (fail -32602 "Invalid parameters"))

(defun checkpoint ()
  (when (and *job* (job-cancelled *job*)) (fail -32800 "Request cancelled")))

(defun json-array-p (value)
  (and (js:valuep value) (js:from-js (js:invoke (js:global "Array") "isArray" value))))

(defun json-object-p (value)
  (and (js:valuep value) (equal (js:typeof value) "object") (not (json-array-p value))))

(defun field (object name)
  (if (and (js:valuep object)
           (js:from-js (js:invoke (js:global "Object") "hasOwn" object name)))
      (js:from-js (js:property object name))
      js:+undefined+))

(defun elements (array limit)
  (unless (json-array-p array) (invalid))
  (let ((size (truncate (field array "length"))))
    (unless (<= size limit) (invalid))
    (loop for i below size collect (field array i))))

(defconstant +document-limit+ 4194304)

(defun text-field (object name &optional (limit +document-limit+))
  (let ((value (field object name)))
    (unless (and (stringp value) (<= (length value) limit)) (invalid))
    value))

(defun integer-value (value &optional (low -2147483648))
  (when (and (realp value) (<= low value 2147483647) (= value (truncate value)))
    (truncate value)))

(defun document-uri-of (params)
  (let ((uri (text-field (field params "textDocument") "uri" 8192)))
    (unless (plusp (length uri)) (invalid))
    uri))

(defun line-starts (text)
  (let ((starts (make-array 64 :adjustable t :fill-pointer 0)))
    (vector-push-extend 0 starts)
    (loop for i from 0 below (length text) for c = (char text i) do
      (when (char= c #\Return)
        (when (and (< (1+ i) (length text)) (char= (char text (1+ i)) #\Linefeed))
          (incf i)))
      (when (or (char= c #\Return) (char= c #\Linefeed))
        (vector-push-extend (1+ i) starts)))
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

(defun index-before (offsets point)
  ;; Both line starts and the sparse column offsets begin at zero.
  (let ((lo 0) (hi (length offsets)))
    (loop while (> (- hi lo) 1) do
      (let ((mid (ash (+ lo hi) -1)))
        (if (> (aref offsets mid) point) (setf hi mid) (setf lo mid))))
    lo))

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

(defun snapshot (uri version text)
  (when (> (length text) +document-limit+) (invalid))
  (make-document :uri uri :version version :text text :lines (line-starts text)))

(defun apply-edits (session old uri version changes)
  ;; Do not expose an intermediate version, even to another query on this socket.
  (let ((doc old) (work 0) (items (elements changes 1024)))
    (unless items
      ;; An empty change list advances the version of a synchronized buffer.
      (unless (and old (document-text old)) (invalid))
      (return-from apply-edits (snapshot uri version (document-text old))))
    (flet ((charge (size)
             (when (or (> size +document-limit+) (> (incf work size) 33554432)) (invalid))))
      (dolist (change items doc)
        (let ((range (field change "range")) (width (field change "rangeLength"))
              (insert (text-field change "text")))
          ;; rangeLength is deprecated. Use range for both endpoints and
          ;; never interpret a malformed partial edit as a full replacement.
          (unless (or (eq width js:+undefined+)
                      (and (not (eq range js:+undefined+)) (integer-value width 0)))
            (invalid))
          (if (eq range js:+undefined+)
              (charge (length insert))
              (let* ((text (or (and doc (document-text doc)) (invalid)))
                     (from (offset session doc (field range "start")))
                     (to (offset session doc (field range "end")))
                     (size (+ (- (length text) (- to from)) (length insert))))
                (when (> from to) (invalid))
                (charge size)
                (let ((next (make-string size)))
                  (replace next text :end2 from)
                  (replace next insert :start1 from)
                  (replace next text :start1 (+ from (length insert)) :start2 to)
                  (setf insert next))))
          (setf doc (snapshot uri version insert)))))))

(defun set-document (session uri doc)
  (let* ((table (session-documents session)) (old (gethash uri table))
         (size (+ (- (session-size session) (if old (length (document-text old)) 0))
                  (if doc (length (document-text doc)) 0))))
    (when (or (> size 16777216) (and doc (not old) (>= (hash-table-count table) 256)))
      (invalid))
    (setf (session-size session) size)
    (if doc (setf (gethash uri table) doc) (remhash uri table))))
