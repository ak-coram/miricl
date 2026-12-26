;;;; Indentation of the editor tree. Each list has a rule for its header,
;;;; body and nested lists, as in cl-indentify. Preserve Emacs Common Lisp
;;;; conventions for ordinary calls, including IF, and never read source
;;;; with the Lisp reader or expand a macro to discover its syntax.
(in-package #:miricl-lsp)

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

(defun body-argument-index (parameters source)
  ;; Count macro arguments before &BODY. &WHOLE and &ENVIRONMENT
  ;; introduce bindings without consuming arguments. Do not guess past
  ;; an unfamiliar lambda list.
  (when (if source (and parameters (eq (node-kind parameters) :list))
            (and (listp parameters) (ignore-errors (list-length parameters))))
    (loop with rest = (if source (parts parameters) parameters)
          with count = 0 while rest
          for item = (pop rest)
          for key = (if source (standard-token item) item) do
      (case key
        (&body (return count))
        ((&whole &environment) (pop rest))
        (&optional)
        ((&rest &key &aux &allow-other-keys) (return nil))
        (otherwise (incf count))))))

(defun indentation-operator (id)
  ;; A unique source macro or a live macro can supply a body count.
  ;; The client needs no copy of the running image's macro table.
  (let* ((owner (car id)) (name (cdr id))
         (definitions (gethash id *lint-index*))
         (symbol (installed-operator owner name)))
    (cond ((equal owner "COMMON-LISP") symbol)
          ((and definitions (not (rest definitions)) (first definitions)
                (current-binding-p (first definitions) name symbol))
           (let* ((item (first definitions)) (form (binding-form item))
                  (*lint-package* (context-namespace (binding-context item))))
             (when (eq (standard-token (first (parts form))) 'defmacro)
               (body-argument-index (third (parts form)) t))))
          ((and (not definitions) symbol (macro-function symbol))
           (body-argument-index (miricl-editor-docs:signature symbol) nil)))))

(defun indentation-frame (op definitions outer)
  ;; Local functions can also shadow a global macro. Keep a negative
  ;; entry for them, and for macros with no &BODY.
  (let ((frame (make-hash-table :test 'equal)))
    (dolist (definition (parts definitions))
      (let* ((items (parts definition)) (text (atom-text (first items))))
        (when text
          (setf (gethash (resolve-token *lint-package* text) frame)
                (or (and (eq op 'macrolet) (body-argument-index (second items) t)) :ordinary)))))
    (cons frame outer)))

(defun indentation-head (node env cache)
  (let* ((text (atom-text node)) (id (and text (resolve-token *lint-package* text))))
    (when id
      (or (loop for frame in env thereis (gethash id frame))
          (gethash id cache)
          (setf (gethash id cache) (or (indentation-operator id) :ordinary))))))

(defun indentation-header (op items)
  ;; The count excludes the operator. NIL uses ordinary argument alignment.
  (case op
    ((progn locally cond tagbody with-standard-io-syntax ignore-errors) 0)
    ((let let* flet labels macrolet symbol-macrolet lambda when unless
      block catch eval-when dolist dotimes prog prog* case ecase ccase
      typecase etypecase ctypecase handler-bind handler-case restart-bind
      restart-case unwind-protect with-open-file with-open-stream
      with-input-from-string with-output-to-string
      with-package-iterator with-hash-table-iterator with-compilation-unit
      print-unreadable-object defpackage defstruct defvar defconstant defparameter
      :local-definition :handler) 1)
    ((defun defmacro define-compiler-macro deftype defgeneric defclass
      define-condition define-setf-expander defsetf destructuring-bind
      multiple-value-bind with-slots with-accessors do do* progv) 2)
    ((defmethod)
     ;; The function name may itself be a (SETF name) list. Qualifiers
     ;; precede the specialized lambda list and need no fixed inventory.
     (let ((tail (method-lambda-tail (cddr items))))
       (if tail (position (first tail) items) 2)))
    (otherwise (when (integerp op) op))))

(defun indentation-subform (op i)
  ;; I includes the head. An explicit subrule keeps a variable name,
  ;; quoted symbol or local definition from being treated as an operator.
  (case op
    (:data :data)
    (:bindings :ordinary)
    (:definitions :local-definition)
    (:slots :ordinary)
    ((quote) :data)
    ((let let* symbol-macrolet do do* prog prog* handler-bind restart-bind)
     (when (= i 1) :bindings))
    ((labels flet macrolet) (when (= i 1) :definitions))
    ((defun defmacro define-compiler-macro defgeneric deftype define-setf-expander)
     (when (= i 2) :bindings))
    ((lambda :local-definition :handler destructuring-bind multiple-value-bind
      with-slots with-accessors) (when (= i 1) :bindings))
    ((defclass define-condition)
     (case i (2 :list) (3 :slots)))
    ((handler-case restart-case) (when (> i 1) :handler))
    ((cond) (when (> i 0) :list))
    ((case ecase ccase typecase etypecase ctypecase) (when (> i 1) :ordinary))))

(defun indentation-string (width tabs spaces)
  (if spaces (make-string width :initial-element #\Space)
      (multiple-value-bind (n extra) (floor width tabs)
        (let ((text (make-string (+ n extra) :initial-element #\Space)))
          (fill text #\Tab :end n)))))

(defun indent-document (session doc method params)
  ;; Walk the selected regions once, in source order. The scanner preserves
  ;; incomplete lists, including trailing whitespace after the last child.
  ;; Compute columns using earlier planned edits, but address all TextEdits
  ;; in the original snapshot. In particular a multi-line edit can move a
  ;; whole binding list and change the alignment of the next binding.
  (let* ((options (field params "options"))
         (tabs (or (integer-value (field options "tabSize") 1) (invalid)))
         (spaces (field options "insertSpaces"))
         (lines (document-lines doc)) (text (document-text doc))
         (edits (js:array)) (cache (make-hash-table :test 'equal))
         (*lint-index* (ensure-index session)))
    (unless (or (eq spaces t) (null spaces)) (invalid))
    (multiple-value-bind (intervals typing) (indentation-lines session doc method params)
      (let ((line -1) (start 0) (point nil) (comments nil)
            (column-line nil) (column-position 0) (column 0))
        (labels
            ((next-line ()
               (setf point nil)
               (loop while intervals do
                 (checkpoint)
                 (setf line (max (1+ line) (caar intervals)))
                 (loop while (and intervals (> line (cdar intervals))) do (pop intervals))
                 (when intervals
                   (setf line (max line (caar intervals)) start (aref lines line))
                   (when (and (document-barrier doc) (>= start (document-barrier doc))) (return))
                   (let* ((end (line-end doc line))
                          (pos (position-if-not (lambda (c) (or (char= c #\Space) (char= c #\Tab)))
                                                text :start start :end end)))
                     (when (or pos typing)
                       (setf point (or pos end))
                       (return))))))
             (at-column (pos)
               ;; Source positions arrive in increasing order even across
               ;; recursion. A long line of lists needs just one scan.
               (let ((row (index-before lines pos)))
                 (unless (and (eql row column-line) (<= column-position pos))
                   (setf column-line row column-position (aref lines row) column 0))
                 (loop for i from column-position below pos do
                   (incf column (if (char= (char text i) #\Tab) (- tabs (mod column tabs)) 1)))
                 (setf column-position pos)
                 column))
             (through (limit width)
               (loop while (and point (<= point limit)) do
                 (loop while (and comments (< (node-end (car comments)) point)) do (pop comments))
                 (when (and width
                            (not (and comments (< (node-start (car comments)) point)
                                      (at-point-p (car comments) point))))
                   (let ((new (indentation-string width tabs spaces)))
                     (unless (string= new text :start2 start :end2 point)
                       (js:invoke edits "push"
                         (js:object "range" (span session doc start point) "newText" new)))
                     (setf column-line line column-position point column width)))
                 (next-line)))
             (walk (node style env)
               (when (and point (<= point (node-end node)))
                 (case (node-kind node)
                   ((:list :vector)
                    (let* ((items (parts node)) (head (first items))
                           (open (if (eq (node-kind node) :vector)
                                     (position #\( text :start (node-start node) :end (node-end node))
                                     (node-start node)))
                           (op (or style (and (eq (node-kind node) :vector) :data)
                                   (indentation-head head env cache)))
                           (header (indentation-header op items))
                           (base (at-column open))
                           (align (if (and (eq op 'loop) (atom-text (second items)))
                                      (+ base 2 (length (atom-text head))) (1+ base)))
                           (body (+ 2 base))
                           (local (member op '(flet labels macrolet)))
                           (inner (if local (indentation-frame op (second items) env) env))
                           (i 0) (first-arg nil))
                      (flet ((target (item)
                               (cond ((zerop i) (1+ base))
                                     ((and (eq op 'tagbody) (> i header))
                                      (+ base (if (atom-text item) 1 3)))
                                     ((not header) align)
                                     ((<= i header) (+ base 4))
                                     (t body))))
                        (dolist (item items)
                          (when (or (not point) (> point (node-end node))) (return))
                          (let* ((pos (node-start item))
                                 (inline (= (index-before lines open) (index-before lines pos))))
                            (through pos (target item))
                            (when (and (= i 1) inline)
                              (setf first-arg (at-column pos))
                              (unless (member op '(:list :data :definitions :bindings :slots))
                                (setf align first-arg)))
                            ;; Emacs aligns later forms with the first
                            ;; argument when a body already starts inline.
                            (when (and inline first-arg header (= i (1+ header))
                                       (member op '(let let* when unless cond progn defun defmacro)))
                              (setf body first-arg))
                            (walk item (indentation-subform op i)
                                  (if (and local (or (> i 1) (eq op 'labels))) inner env)))
                          (incf i))
                        (through (node-end node) (target nil)))))
                   ((:quoted :function :prefix)
                    (let ((item (first (parts node))))
                      (when item
                        (through (node-start item) nil)
                        (walk item (if (eq (node-kind node) :quoted) :data style) env))))
                   ;; Leave strings, escaped symbols and opaque reader
                   ;; payloads byte for byte intact across line breaks.
                   (otherwise (through (node-end node) nil))))))
          (next-line)
          (loop for region across (document-regions doc) while point
                for end = (+ (region-start region) (region-width region))
                when (>= end point) do
            (setf comments (reverse (region-comments region)))
            (dolist (form (region-forms region))
              (through (node-start form) 0)
              (when (and point (<= point (node-end form)))
                (let ((*lint-package* (context-namespace (context-at doc (node-start form)))))
                  (walk form nil nil))))
            (through end 0))
          edits)))))
