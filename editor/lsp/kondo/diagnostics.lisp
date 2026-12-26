;;;; This unit is present only in the Clojure LSP.
(in-package #:miricl-lsp)

(miriclj::enter-namespace *lsp-load-namespace* nil nil nil nil)
(setf *lsp-load-namespace* nil)

(defparameter *kondo-lint* (miriclj::read-var "miriclj.kondo/lint-candidates"))

(defun copy-keywords (table)
  (let ((copy (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k copy) v)) table)
    copy))

;; Intern literals from each edit in a temporary table. Keep the identity
;; of the library's own keywords without retaining document text in the REPL.
(defparameter *kondo-keywords* (copy-keywords miriclj::*keywords*))

(defun kondo-index (doc row col)
  ;; The port reads CL characters, including one character per non-BMP
  ;; scalar. Rows and exclusive columns are both one-based.
  (let ((lines (document-lines doc)))
    (when (and (integerp row) (integerp col)
               (<= 1 row (length lines)) (plusp col))
      (let ((index (+ (aref lines (1- row)) (1- col))))
        (when (<= index (line-end doc (1- row))) index)))))

(defun kondo-diagnostic (session doc entry)
  (destructuring-bind (start end level code message) entry
    (let ((severity (cond ((equal level "error") 1) ((equal level "warning") 2)
                          ((equal level "info") 3))))
      (when (and (<= 0 start end (length (document-text doc))) severity
                 (stringp code) (stringp message))
        (js:object "range" (span session doc start end)
                   "source" "clj-kondo" "severity" severity
                   "code" code "message" message)))))

;; Cheap negative checks keep ordinary calls and distinct keys out of
;; the secondary parser. The Clojure rules decide all reported findings.
(defparameter *kondo-arities*
  (let ((table (make-hash-table :test 'equal))
        (it (miriclj::unordered-iterator (miriclj::read-var "miriclj.kondo/core-arities"))))
    (loop while (funcall it :more?) do
      (multiple-value-bind (sym arities) (funcall it :get)
        (let ((fixed (miriclj::built-in-value-get arities 0))
              (minimum (miriclj::built-in-value-get arities 1)))
          (setf (gethash (miriclj::named-value-text sym) table)
                (cons minimum (miriclj::data-items fixed))))))
    table))

(defun lint-location (doc node &optional text)
  (let* ((lines (document-lines doc)) (start (node-start node)) (end (node-end node))
         (a (index-before lines start)) (b (index-before lines end)))
    (miriclj::make-data :vector
      (list (1+ a) (1+ (- start (aref lines a))) (1+ b) (1+ (- end (aref lines b)))
            (when text (or (node-text node) (subseq (document-text doc) start end)))))))

(defun lint-key-group (doc key)
  ;; Coarsen compound keys because clj-kondo can equate lists and
  ;; vectors, and maps and sets can compare equal across orderings.
  (case (node-kind key)
    ((:list :vector) :sequential)
    (:quoted (lint-key-group doc (first (parts key))))
    ((:set :map) (node-kind key))
    (otherwise (or (node-text key)
                   (subseq (document-text doc) (node-start key) (node-end key))))))

(defun lint-key-candidates (doc children map-p)
  ;; Select the entire group, including the first key. Empty slots stand
  ;; for values, which the key linter skips and the editor walks separately.
  (let ((seen (make-hash-table :test 'equal)) (out nil))
    (loop for tail = children then (if map-p (cddr tail) (cdr tail)) while tail
          for key = (car tail) for group = (lint-key-group doc key)
          for previous = (gethash group seen) do
            (when (or previous (and map-p (null (cdr tail))))
              (when (and previous (not (eq previous t)))
                (push (lint-location doc previous t) out)
                (when map-p (push nil out)))
              (push (lint-location doc key t) out)
              (when (and map-p (cdr tail)) (push nil out)))
            (setf (gethash group seen) (if previous t key)))
    (when out (miriclj::make-data :vector (nreverse out)))))

(defun numeric-token-p (s)
  (and s (plusp (length s))
       (or (digit-char-p (char s 0))
           (and (> (length s) 1) (find (char s 0) "+-")
                (digit-char-p (char s 1))))))

(defun lint-work (doc &optional (forms (document-forms doc)))
  (let ((work nil))
    (labels ((visit (node)
               (unless (node-lint-ignore node)
                 (let ((kind (node-kind node)) (children (parts node)))
                   (case kind
                     ((:map :set)
                      (let* ((map-p (eq kind :map))
                             (keys (when (if map-p children (cdr children))
                                     (lint-key-candidates doc children map-p))))
                        (when keys
                          (push (miriclj::vector-value (list (if map-p ":map" ":set") nil keys))
                                work))))
                     (:atom
                      ;; Detect malformed numbers without evaluating or
                      ;; resolving arbitrary tagged data from the editor.
                      (let ((s (node-text node)))
                        (when (numeric-token-p s)
                          (handler-case (miriclj::parse-clj-number (miriclj::make-source-reader s) s)
                            (error () (return-from lint-work :invalid)))))))
                   (dolist (child children) (visit child))))))
      (dolist (form forms) (checkpoint) (visit form)))
    (nreverse work)))

(defun lint-reports (doc &optional (work (lint-work doc)))
  (when work
    (let ((miriclj::*keywords* (copy-keywords *kondo-keywords*)))
      (miriclj::invoke-value-2 *kondo-lint* (document-uri doc) (miriclj::vector-value work)))))

(defun collect-lint-reports (doc results reports)
  (checkpoint)
  (when (miriclj::kindp reports :vector)
    (loop for i below (miriclj::value-count reports)
          for entry = (miriclj::built-in-value-get reports i) do
      (when (and (miriclj::kindp entry :vector) (= (miriclj::value-count entry) 7))
        (destructuring-bind (row col end-row end-col . message) (miriclj::data-items entry)
          (let ((start (kondo-index doc row col)) (end (kondo-index doc end-row end-col)))
            (when (and start end) (push (list* start end message) results)))))))
  results)

(defun lint-cond (doc results node args)
  ;; Only send cond forms with a dangling test or a possible truthy
  ;; literal. A final :else alone cannot elicit a finding.
  (when (or (oddp (length args))
            (loop for tail on args by #'cddr for test = (first tail) for s = (atom-text test)
                  thereis (or (member (node-kind test) '(:string :opaque))
                              (equal s "true") (numeric-token-p s)
                              (and s (eql 0 (position #\: s))
                                   (or (cddr tail) (not (equal s ":else")))))))
    (let* ((items (loop for arg in args for condition = t then (not condition)
                        collect (when condition
                                  (lint-location doc arg (member (node-kind arg) '(:atom :string :opaque))))))
           (work (miriclj::vector-value (list ":cond" (lint-location doc node) (miriclj::vector-value items)))))
      (setf results (collect-lint-reports doc results
                      (handler-case (lint-reports doc (list work)) (error () nil))))))
  results)
