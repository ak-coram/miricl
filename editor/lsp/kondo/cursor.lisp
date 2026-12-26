;;;; The parser owns one cursor per input. Keep per-character state here
;;;; to avoid a protocol call and allocation for every character read.
(in-package #:miricl-lsp)

;; The following Clojure unit enters its own namespaces. Restore the
;; caller's namespace in diagnostics.lisp after the unit loads.
(defparameter *lsp-load-namespace* miriclj::*current-namespace*)

(defstruct (lint-reader (:constructor make-lint-reader (text)))
  text (index 0) (row 1) (col 1) (previous-row 1) (previous-col 1) pushed)

(defun require-lint-reader (r)
  (unless (lint-reader-p r)
    (miriclj::raise-clj :argument "Expected a clj-kondo reader"))
  r)

(defun lint-peek (r)
  (require-lint-reader r)
  (or (lint-reader-pushed r)
      (when (< (lint-reader-index r) (length (lint-reader-text r)))
        (char (lint-reader-text r) (lint-reader-index r)))))

(defun lint-read (r)
  (let ((c (lint-peek r)))
    (when c
      (setf (lint-reader-previous-row r) (lint-reader-row r)
            (lint-reader-previous-col r) (lint-reader-col r))
      (if (lint-reader-pushed r)
          (setf (lint-reader-pushed r) nil)
          (incf (lint-reader-index r)))
      (if (char= c #\Newline)
          (progn (incf (lint-reader-row r)) (setf (lint-reader-col r) 1))
          (incf (lint-reader-col r))))
    c))

(defun lint-unread (r c)
  ;; During recovery the parser can supply a synthetic closing delimiter.
  (require-lint-reader r)
  (unless (characterp c) (miriclj::raise-clj :argument "Expected a character"))
  (setf (lint-reader-row r) (lint-reader-previous-row r)
        (lint-reader-col r) (lint-reader-previous-col r)
        (lint-reader-pushed r) c)
  nil)

(defun lint-token-tail (r extended)
  ;; Symbols and keywords admit apostrophes and colons inside the name.
  ;; The caller consumes the first character before requesting the tail.
  (require-lint-reader r)
  (let ((text (lint-reader-text r)) (start (lint-reader-index r))
        (delimiters (if (miriclj::truthy-p extended) "\",;@^`~()[]{}\\" "\",:;'@^`~()[]{}\\")))
    (when (lint-reader-pushed r)
      (miriclj::raise-clj :argument "Expected the start of a token tail"))
    (let ((end (loop for i from start below (length text) for c = (char text i)
                     when (or (miriclj::java-whitespace-p c) (find c delimiters)) return i
                     finally (return (length text)))))
      (when (> end start)
        (incf (lint-reader-col r) (- end start))
        (setf (lint-reader-previous-row r) (lint-reader-row r)
              (lint-reader-previous-col r) (1- (lint-reader-col r))
              (lint-reader-index r) end))
      (subseq text start end))))

(defun lint-string-lines (r)
  ;; The parser has consumed the opening quote. Retain the original
  ;; escapes, taking each line as one slice instead of repeatedly
  ;; copying a growing prefix. NIL tells the parser to report EOF.
  (require-lint-reader r)
  (let ((text (lint-reader-text r)) (start (lint-reader-index r))
        (escaped nil) (lines nil))
    (loop for index = (lint-reader-index r) for c = (lint-read r) while c do
      (cond ((and (not escaped) (eql c #\"))
             (push (subseq text start index) lines)
             (return (miriclj::vector-value (nreverse lines))))
            ((eql c #\Newline)
             (push (subseq text start index) lines)
             (setf start (1+ index)))
            (t (setf escaped (and (not escaped) (eql c #\\))))))))

(flet ((install (name fn)
         (miriclj::install-var
          "clj-kondo.impl.toolsreader.v1v2v2.clojure.tools.reader.reader-types" name fn)))
  (install "string-cursor" (lambda (text) (make-lint-reader (miriclj::require-text text))))
  (install "read-char" #'lint-read)
  (install "peek-char" #'lint-peek)
  (install "unread" #'lint-unread)
  (install "token-tail" #'lint-token-tail)
  (install "string-lines" #'lint-string-lines)
  (install "get-line-number" (lambda (r) (lint-reader-row (require-lint-reader r))))
  (install "get-column-number" (lambda (r) (lint-reader-col (require-lint-reader r)))))
