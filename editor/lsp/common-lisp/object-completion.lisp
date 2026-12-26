;;;; Object queries are advisory. A class can have initialization methods
;;;; that accept keys beyond its slots, and a declaration can name a base
;;;; class. An absent suggestion is never proof of a bad reference.
(in-package #:miricl-lsp)

(defun class-name-at (node)
  (when (atom-text node) (resolve-token *lint-package* (atom-text node))))

(defun quoted-class (doc node)
  (let ((items (parts node)))
    (cond ((and items (eq (standard-token (first items)) 'find-class))
           (class-name-at (quoted-literal doc (second items))))
          (t (class-name-at (quoted-literal doc node))))))

(defun constructor-result (doc expr)
  (let* ((items (parts expr)) (head (first items)))
    (when (and head (eq (node-kind expr) :list))
      (case (standard-token head)
        ((make-instance make-condition allocate-instance) (lookup-shape (quoted-class doc (second items))))
        ((change-class) (lookup-shape (quoted-class doc (third items))))
        ((the) (lookup-shape (class-name-at (second items))))
        (otherwise (lookup-shape (class-name-at head) t))))))

(defun declared-class (id body)
  (when (and body (eq (node-kind (first body)) :string)) (pop body))
  (loop for form in body while (eq (standard-token (first (parts form))) 'declare) do
    (loop for spec in (rest (parts form))
          for parts = (parts spec) for head = (first parts)
          for explicit = (eq (standard-token head) 'type)
          when (loop for name in (if explicit (cddr parts) (cdr parts))
                     thereis (equal id (class-name-at name)))
            do (let ((shape (lookup-shape (class-name-at (if explicit (second parts) head)))))
                 (when shape (return-from declared-class shape))))))

(defun variable-shape (id)
  ;; A live binding, even one whose value is NIL, outranks any old
  ;; initializer. An unevaluated buffer supplies a hint only when unique.
  (let* ((package (source-package (car id)))
         (symbol (and package (find-symbol (cdr id) package)))
         (entries (gethash (cons :initializer id) *lint-index*))
         (item (and (not (rest entries)) (first entries))))
    (cond ((and symbol (boundp symbol)) (lookup-shape (live-value-class-id symbol)))
          (item
           (let* ((form (binding-form item)) (doc (binding-document item))
                  (*lint-package* (context-namespace (binding-context item))))
             (when (and (not (node-incomplete form))
                        (or (not (document-barrier doc)) (< (node-end form) (document-barrier doc)))
                        (member (standard-token (first (parts form))) '(defparameter defvar)))
               (constructor-result doc (third (parts form)))))))))

(defun receiver-shape (doc expr parents)
  ;; Follow the closest binding only. Do not recover the value of an
  ;; outer binding after an inner binding of unknown type shadows it.
  (let ((id (class-name-at expr)))
    (unless id (return-from receiver-shape (constructor-result doc expr)))
    (dolist (parent parents (variable-shape id))
      (let* ((items (parts parent)) (op (standard-token (first items)))
             (args (cdr items))
             (tail (case op
                     ((let let* lambda) args)
                     ((defun) (cdr args))
                     ((defmethod) (method-lambda-tail (cdr args)))
                     ((locally) (cons nil args))
                     ((if when unless progn and or return) nil)
                     (otherwise (return-from receiver-shape nil))))
             (claim (declared-class id (cdr tail))))
        (when claim (return-from receiver-shape claim))
        (let ((target nil))
          (loop for spec in (parts (first tail))
                when (and (member op '(defun defmethod lambda))
                          (eql (position #\& (atom-text spec)) 0)) do (return-from receiver-shape nil)
                when (equal id (class-name-at (or (first (parts spec)) spec))) do
                  (setf target spec))
          (when target
            (let ((value (second (parts target))))
              (return-from receiver-shape
                (case op
                  ((let let*) (constructor-result doc value))
                  ((defmethod) (lookup-shape (class-name-at value))))))))))))

(defun slot-choices (session doc point shape site readers)
  (let* ((text (atom-text site)) (start (if text (node-start site) point))
         (end (if text (node-end site) point)))
    (unless (and (<= start point end) (<= (- end start) 1024)) (return-from slot-choices))
    (let ((fragment (subseq (document-text doc) start point))
          (context (query-context session doc point)) (seen (make-hash-table :test 'equal))
          (range (span session doc start end)) (out (js:array)))
      (multiple-value-bind (owner prefix qualifier visibility) (resolve-name context fragment)
        (loop for (home . name) in (if readers (shape-readers shape) (shape-slots shape))
              while (< (hash-table-count seen) 256)
              when (and (or (null owner) (equal owner home))
                        (or (not (eq visibility :external)) (exported-p home name))
                        (<= (length prefix) (length name) 1024)
                        (string-equal prefix name :end2 (length prefix))) do
          (let* ((sample (if (zerop (length fragment)) "a" fragment))
                 (label (concatenate 'string
                          (cond (owner qualifier)
                                ((equal home "KEYWORD") ":")
                                ((or (equal home *lint-package*) (equal home (symbol-home *lint-package* name))) "")
                                (t (concatenate 'string (display-name home sample)
                                                (if (exported-p home name) ":" "::"))))
                          (display-name name sample))))
            (unless (gethash label seen)
              (setf (gethash label seen) t)
              (js:invoke out "push"
                (js:object "label" label "kind" (if readers 2 5)
                           "detail" (format nil "~A of ~A" (if readers "Reader" "Slot") (cdr (shape-id shape)))
                           "textEdit" (js:object "range" range "newText" label))))))
        (js:object "isIncomplete" (>= (hash-table-count seen) 256) "items" out)))))

(defun structure-literal-completions (session doc point node)
  ;; The syntax scanner keeps dispatch forms opaque. Only use the token
  ;; list after a literal #S, never call a reader or a constructor.
  (let* ((start (node-start node)) (end (+ start 2)) (body (first (parts node))))
    (when (and body (eq (node-kind body) :list) (<= end point)
               (string-equal "#S" (document-text doc) :start2 start :end2 end)
               (or (not (document-barrier doc)) (< point (document-barrier doc))))
      (let* ((*lint-index* (ensure-index session))
             (*lint-package* (context-namespace (context-at doc point)))
             (head (first (parts body))) (args (cdr (parts body)))
             (shape (lookup-shape (class-name-at head))))
        (when (and shape (shape-constructors shape) (< (node-end head) point))
          (let* ((site (find-if (lambda (item) (at-point-p item point)) args))
                 (position (loop for item in args while (and (not (eq item site)) (<= (node-end item) point))
                                 count t)))
            (when (or (not site) (atom-text site))
              (call-keyword-choices session doc point site head args position
                (list* 0 :keys 0 (mapcar #'cdr (shape-initargs shape))) nil))))))))

(defun object-completions (session doc point path)
  (when (and (document-barrier doc) (>= point (document-barrier doc))) (return-from object-completions))
  (let* ((site (first path)) (atom (atom-text site))
         (quoted (and site (eq (node-kind site) :quoted)))
         (steps (if (or atom quoted) (cdr path) path))
         (form (first steps)) (head (first (parts form))) (args (cdr (parts form))))
    (unless (and form (eq (node-kind form) :list)) (return-from object-completions))
    (let* ((*lint-index* (ensure-index session))
           (*lint-package* (context-namespace (context-at doc point)))
           (op (standard-token head)))
      ;; SLOT-VALUE and related operators take a symbol, usually quoted.
      ;; The scanner intentionally stops the ordinary cursor path at QUOTE.
      (when (and (member op '(slot-value slot-boundp slot-makunbound slot-exists-p))
                 (second args) (<= (node-start (second args)) point (node-end (second args))))
        (let ((target (quoted-literal doc (second args)))
              (shape (receiver-shape doc (first args) (cdr steps))))
          (when (and shape (or (atom-text target) (and quoted (node-incomplete site))))
            (return-from object-completions (slot-choices session doc point shape target nil)))))
      (loop for (inner outer . parents) on steps repeat 2
            for operation = (standard-token (first (parts outer)))
            when (and (member operation '(with-slots with-accessors))
                      (eq inner (second (parts outer)))) do
        (when (if (eq inner form) (eq operation 'with-slots)
                  (and (first (parts form)) (> point (node-end (first (parts form))))))
          (let ((shape (receiver-shape doc (third (parts outer)) parents)))
            (when shape
              (return-from object-completions
                (slot-choices session doc point shape site (eq operation 'with-accessors)))))))
      ;; Restrict construction hints to key positions. This prevents
      ;; introspection during normal symbol completion and in value slots.
      (when (and head (not quoted) (not (eq site head)) (>= point (node-end head))
                 (or (not atom) (eql (position #\: atom) 0)))
        (let* ((fixed (case op
                        ((make-instance allocate-instance make-condition error warn signal reinitialize-instance) 1)
                        ((change-class shared-initialize) 2)
                        (otherwise 0)))
               (position (loop for arg in args while (and (not (eq site arg)) (<= (node-end arg) point))
                               count t)))
          (when (and (>= position fixed) (evenp (- position fixed)))
            (let ((shape
                    (case op
                      ((make-instance allocate-instance make-condition error warn signal change-class)
                       (lookup-shape (quoted-class doc (nth (1- fixed) args))))
                      ((reinitialize-instance shared-initialize)
                       (receiver-shape doc (first args) (cdr steps)))
                      (otherwise
                       (let* ((id (class-name-at head)) (type (lookup-shape id t)))
                         (and type (member id (shape-constructors type) :test #'equal)
                              (not (gethash id *lint-index*))
                              (multiple-value-bind (known frames) (call-contours steps)
                                (and known (not (some (lambda (frame) (gethash id frame)) frames))))
                              type))))))
              (when shape
                (return-from object-completions
                  (call-keyword-choices session doc point site head args position
                    (list* 0 :keys fixed
                      (loop for (owner . name) in (shape-initargs shape) when (equal owner "KEYWORD") collect name))
                    nil))))))))))

(defun map-class-functions (item callback)
  ;; Accessor definitions live at the class definition, including the
  ;; functions DEFSTRUCT creates before the source has been evaluated.
  (let* ((id (class-source-id (binding-context item) (binding-site item)))
         (shape (lookup-shape id nil t)))
    (when (and shape (eq item (shape-source shape)))
      (flet ((emit (names role parameters)
               (dolist (name names)
                 (funcall callback
                   (make-binding :document (binding-document item) :context (binding-context item)
                     :name (display-name (cdr name) "A") :owner (car name) :kind :method
                     :doc (format nil "~A for ~A." role (cdr id)) :params parameters
                     :form (binding-form item) :site (binding-site item))))))
        (emit (shape-readers shape) "Reader" '("(object)"))
        (emit (shape-writers shape) "Writer" '("(value object)"))
        (emit (shape-factories shape) "Constructor" nil)
        (emit (shape-helpers shape) "Structure function" '("(object)"))))))
