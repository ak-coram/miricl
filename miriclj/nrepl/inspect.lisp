;;;; Keep guest values in the session. CIDER reads the view as an Emacs
;;;; Lisp list containing strings, (:newline) and (:value TEXT INDEX).
(in-package #:miriclj.nrepl)

(defvar *inspection-installed* nil)
(unless *inspection-installed*
  (defstruct inspection value parent index children (offset 0) more
    (size 32) (width 150) (items 5) (depth 5) object analytics sorted pretty)
  (setf *inspection-installed* t))

(defun inspect-limit (request key default maximum)
  (let ((n (field request key default)))
    (unless (and (integerp n) (<= 1 n maximum))
      (error "~A must be between 1 and ~D." key maximum))
    n))

(defun inspect-options (request view)
  (let ((size (inspect-limit request "page-size" (inspection-size view) 256)))
    (unless (= size (inspection-size view)) (setf (inspection-offset view) 0))
    (setf (inspection-size view) size
          (inspection-width view) (inspect-limit request "max-atom-length" (inspection-width view) 4096)
          (inspection-items view) (inspect-limit request "max-coll-size" (inspection-items view) 128)
          (inspection-depth view) (inspect-limit request "max-nested-depth" (inspection-depth view) 32)))
  (when (field request "sort-maps")
    (setf (inspection-sorted view) (query-flag (field request "sort-maps"))))
  (when (field request "pretty-print")
    (setf (inspection-pretty view) (query-flag (field request "pretty-print"))))
  view)

(defun inspection-type (value)
  (or (miriclj::language-class-name (miriclj::language-class value))
      (if value "Object" "nil")))

(defun inspection-preview (view value)
  ;; Never realize an unrelated lazy sequence inside a collection preview.
  (let* ((budget (cons (inspection-items view) nil))
         (text (with-output-to-string (stream)
                 (miriclj::write-clj-value value stream t budget
                                           (max 0 (- 4 (inspection-depth view))))))
         (limit (min (inspection-width view) (floor 262144 (inspection-size view)))))
    (if (> (length text) limit) (concatenate 'string (subseq text 0 limit) "…") text)))

(defun inspection-seq (view value)
  (cond ((and (inspection-sorted view) (miriclj::map-value-p value)
              (<= 1 (miriclj::value-count value) 4096))
         (miriclj::%collection :list
           (stable-sort (miriclj::data-items value) #'string<
                        :key (lambda (item) (inspection-preview view (miriclj::value-get item 0))))))
        ((or (miriclj::collection-p value) (miriclj::record-value-p value)
             (and (vectorp value) (not (stringp value))) (miriclj::reference-array-p value))
         (miriclj::seq-value value))))

(defun inspection-page (view &optional start)
  (let* ((value (inspection-value view)) (children nil) (index 0)
         (offset (inspection-offset view)) (size (inspection-size view))
         ;; A Clojure sequence retains a cursor. JS pages advance by offset
         ;; and keep just the wrapped children that were actually displayed.
         (page (when (miriclj::foreign-value-p value) (js::%page value offset size)))
         (cursor (if page (third page) (or start (inspection-seq view value))))
         (text
           (with-output-to-string (out)
             (labels ((line () (write-string " (:newline)" out))
                      (label (text) (format out " ~S" text))
                      (child (item &optional preview)
                        (push item children)
                        (format out " (:value ~S ~D)" (or preview (inspection-preview view item)) index)
                        (incf index))
                      (contents ()
                        (label (format nil "--- Contents (page ~D)" (1+ (floor offset size)))) (line))
                      (row (name item) (label name) (child item) (line)))
               (write-char #\( out)
               (label (or (first page) (format nil "Class: ~A" (inspection-type value)))) (line)
               (when (inspection-object view)
                 (label "--- Object") (line)
                 (row "Metadata: " (miriclj::value-meta value))
                 (row "Class: " (miriclj::language-class value)))
               (cond
                 (page
                  (when (or (second page) (plusp offset)) (contents))
                  (loop for (key name preview item) in (second page) do
                    ;; Symbol and Map keys are themselves selectable values.
                    ;; A missing wrapper marks a hole or an accessor. Even
                    ;; undefined and null have real wrappers here.
                    (if (miriclj::foreign-value-p key) (child key name) (label name))
                    (label " ")
                    (if item (child item preview) (label preview))
                    (line))
                  (when cursor (label "…") (line)))
                 (cursor
                  (unless start
                    (loop repeat offset while cursor do (setf cursor (miriclj::seq-next cursor))))
                  (contents)
                  (loop repeat size while cursor for i from offset
                        for item = (miriclj::seq-first cursor) do
                    (cond ((miriclj::map-value-p value)
                           (child (miriclj::value-get item 0))
                           (label (if (inspection-pretty view) "  →  " " "))
                           (child (miriclj::value-get item 1)))
                          (t (label (format nil "~D. " i)) (child item)))
                    (line)
                    (setf cursor (miriclj::seq-next cursor)))
                  (when cursor (label "…") (line)))
                 ((typep value 'miriclj:clj-error)
                  (row "Message: " (miriclj:clj-error-message value))
                  (row "Data: " (miriclj:clj-error-data value))
                  (row "Cause: " (miriclj:clj-error-cause value)))
                 ((miriclj::clj-var-p value) (row "Root: " (miriclj::clj-var-root value)))
                 ((miriclj::clj-atom-p value) (row "Value: " (miriclj::clj-atom-value value)))
                 (t (label "Value: ") (label (inspection-preview view value)) (line)))
               (when (inspection-analytics view)
                 (label "--- Types on this page") (line)
                 (let ((counts (dict)))
                   (dolist (item children) (incf (gethash (inspection-type item) counts 0)))
                   (maphash (lambda (name n) (label (format nil "~A: ~D" name n)) (line)) counts)))
               (write-char #\) out)))))
    (setf (inspection-children view) (nreverse children)
          (inspection-more view) cursor)
    text))

(defun render-inspection (request view &optional start)
  (let ((text (inspection-page view start)))
    (setf (session-inspector (request-session request)) view)
    (dict "value" text)))

(defun inspect-result (request value)
  (render-inspection request (inspect-options request (make-inspection :value value))))

(defun inspection-exception (request)
  (let ((index (field request "index" 0)) (condition (miriclj::var-value (dynamic-var "*e"))))
    (unless (typep index '(integer 0 31)) (error "Invalid exception index."))
    (dotimes (i index)
      (setf condition (and (typep condition 'miriclj:clj-error) (miriclj:clj-error-cause condition))))
    (unless condition (error "No exception at index ~D." index))
    (if (query-flag (field request "ex-data"))
        (and (typep condition 'miriclj:clj-error) (miriclj:clj-error-data condition))
        condition)))

(defun inspection-child (view index)
  (unless (and (integerp index) (<= 0 index) (< index (length (inspection-children view))))
    (error "Invalid inspection index ~S." index))
  (nth index (inspection-children view)))

(defun inspection-export (value)
  ;; Only an explicit export should convert a primitive or probe for a
  ;; Temporal.Instant. Navigation and refresh use the original JS identity.
  (if (miriclj::foreign-value-p value) (miriclj::from-foreign value) value))

(defun inspection-push (view index)
  (loop for node = view then (inspection-parent node) while node for depth from 1
        when (>= depth 64) do (error "Inspection depth limit reached."))
  (let ((child (copy-inspection view)))
    (setf (inspection-parent child) view (inspection-index child) index
          (inspection-value child) (inspection-child view index)
          (inspection-offset child) 0 (inspection-object child) nil (inspection-analytics child) nil)
    child))

(defun inspection-operation (request)
  (let* ((op (subseq (field request "op") (length "cider/inspect-")))
         (previous (session-inspector (request-session request))))
    (when (equal op "clear")
      (setf (session-inspector (request-session request)) nil)
      (return-from inspection-operation nil))
    (when (equal op "last-exception")
      (return-from inspection-operation (inspect-result request (inspection-exception request))))
    (unless previous (error "No inspected value in this session."))
    (let* ((view (copy-inspection previous)) (parent (inspection-parent view))
           (value (inspection-value view)) (size (inspection-size view)))
      (cond
        ((equal op "push") (setf view (inspection-push previous (field request "idx"))))
        ((equal op "pop") (when parent (setf view (copy-inspection parent))))
        ((or (equal op "next-sibling") (equal op "previous-sibling"))
         (when parent
           (let ((index (+ (inspection-index view) (if (equal op "next-sibling") 1 -1))))
             (cond ((and (<= 0 index) (< index (length (inspection-children parent))))
                    (setf view (inspection-push parent index)))
                   ((and (minusp index) (plusp (inspection-offset parent)))
                    (setf parent (copy-inspection parent))
                    (decf (inspection-offset parent) (inspection-size parent))
                    (inspection-page parent)
                    (when (inspection-children parent)
                      (setf view (inspection-push parent (1- (length (inspection-children parent)))))))
                   ((and (plusp index) (inspection-more parent))
                    (setf parent (copy-inspection parent))
                    (incf (inspection-offset parent) (inspection-size parent))
                    (inspection-page parent (inspection-more parent))
                    (when (inspection-children parent) (setf view (inspection-push parent 0))))))))
        ((equal op "next-page")
         (when (inspection-more view)
           (incf (inspection-offset view) size)
           (return-from inspection-operation (render-inspection request view (inspection-more view)))))
        ((equal op "prev-page")
         (when (plusp (inspection-offset view)) (decf (inspection-offset view) size)))
        ((equal op "refresh") (inspect-options request view))
        ((equal op "toggle-view-mode") (setf (inspection-object view) (not (inspection-object view))))
        ((equal op "display-analytics") (setf (inspection-analytics view) (not (inspection-analytics view))))
        ((equal op "print-current-value")
         (let ((*print-function* (request-printer request)))
           (print-response request (dict "value" value) "value"))
         (return-from inspection-operation nil))
        ((or (equal op "tap-current-value") (equal op "tap-indexed"))
         (return-from inspection-operation
           (if (miriclj::truthy-p
                (funcall (miriclj::core-function "tap>")
                         (inspection-export
                          (if (equal op "tap-indexed") (inspection-child view (field request "idx")) value))))
               (dict "value" "true") (dict "err" "Tap queue full."))))
        ((equal op "def-current-value")
         (let ((ns (field request "ns")) (name (field request "var-name")))
           (unless (and (stringp ns) (gethash ns miriclj::*namespaces*) (stringp name)
                        (miriclj::valid-name-p name) (not (find #\/ name))
                        (not (find (char name 0) "#'"))
                        (not (member name '("nil" "true" "false") :test #'equal))
                        (not (digit-char-p (char name 0)))
                        (not (and (> (length name) 1) (find (char name 0) "+-")
                                  (digit-char-p (char name 1))))
                        (notany #'miriclj::delimiter-p name))
             (error "Expected an existing namespace and unqualified Var name."))
           (miriclj::define-var (miriclj::qualified-name ns name) nil (inspection-export value))
           (notify-cider-state request))))
      (render-inspection request view))))

(defun queue-inspection (request)
  (queue-job request (lambda (job) (with-session job (lambda () (inspection-operation job)))) t))

(dolist (action '("push" "pop" "next-sibling" "previous-sibling" "refresh" "next-page" "prev-page"
                  "toggle-view-mode" "display-analytics" "print-current-value" "tap-current-value"
                  "tap-indexed" "def-current-value" "last-exception" "clear"))
  (register (concatenate 'string "cider/inspect-" action) 'queue-inspection
            (concatenate 'string "Session inspector: " action ".")
            (dict "session" "Retained inspector session.") (dict)
            (dict "value" "Inspector view or action result.")))
