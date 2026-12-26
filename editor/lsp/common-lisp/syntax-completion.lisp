;;;; Contextual names within standard syntax. An empty result falls through
;;;; to ordinary completion, including for user-defined option names.
(in-package #:miricl-lsp)

(defun slot-option-choices (items index site structure)
  ;; A DEFSTRUCT initializer is positional. In CLOS a slot starts with
  ;; its name and the rest of the list alternates options and values.
  (let ((offset (if structure 2 1)))
    (cond
      ((< index offset) nil)
      ((oddp (- index offset))
       (when (and (not structure) (eq :allocation (class-option-key (nth (1- index) items))))
         '(:instance :class)))
      (t
       (let ((choices (if structure '(:type :read-only)
                          '(:initarg :initform :reader :writer :accessor :allocation :type :documentation))))
         (loop for tail on (nthcdr offset items) by #'cddr
               for key = (unless (eq site (car tail)) (class-option-key (car tail)))
               when (member key '(:type :read-only :allocation :initform :documentation))
                 do (setf choices (remove key choices)))
         choices)))))

(defun definition-option-choices (op options current)
  (let ((choices
          (case op
            (defclass '(:metaclass :default-initargs :documentation))
            (define-condition '(:report :default-initargs :documentation))
            (defstruct '(:constructor :copier :predicate :conc-name :include :initial-offset :type :named
                         :print-function :print-object)))))
    (loop for option in options unless (eq option current) do
      (let* ((spec (parts option)) (key (class-option-key (or (first spec) option))))
        (case key
          (:constructor
           (when (lint-empty-list-p (second spec)) (setf choices (remove key choices))))
          ((:type :print-function :print-object)
           (setf choices (remove-if (lambda (k) (member k '(:type :print-function :print-object))) choices)))
          (otherwise (when key (setf choices (remove key choices)))))))
    choices))

(defun ordinary-keyword-choices (items index generic)
  (let ((mode :required))
    (loop for item in items repeat index do
      (case (lint-parameter-kind item t)
        ((:variable :group) (when (eq mode :rest) (setf mode :after-rest)))
        (&optional (setf mode :optional))
        (&rest (setf mode :rest))
        (&key (setf mode :key))
        (&allow-other-keys (setf mode :allow))
        (otherwise (return-from ordinary-keyword-choices nil))))
    (let ((choices
            (case mode
              (:required '(&optional &rest &key &aux))
              (:optional '(&rest &key &aux))
              (:after-rest '(&key &aux))
              (:key '(&allow-other-keys &aux))
              (:allow '(&aux)))))
      (when generic (setf choices (remove '&aux choices)))
      ;; Replacing an existing token can leave later sections intact.
      (loop for item in (nthcdr (1+ index) items)
            for kind = (lint-parameter-kind item t)
            when (member kind '(&optional &rest &key &allow-other-keys &aux)) do
        (setf choices (subseq choices 0 (position kind choices)))
        (return))
      choices)))

(defun syntax-choices (steps site index)
  ;; Return the candidates, the enclosing standard form for confirming
  ;; lexical visibility, and a short description for the completion menu.
  (let* ((form (first steps)) (items (parts form)) (parent (second steps))
         (outer (third steps)) (wrapper (fourth steps))
         (op (standard-token (first (parts parent))))
         (outer-op (standard-token (first (parts outer))))
         (text (atom-text site)))
    (cond
      ((and text (char= (char text 0) #\&))
       (let ((scope
               (cond ((case op
                        (lambda (eq form (second (parts parent))))
                        ((defun defgeneric) (eq form (third (parts parent))))
                        (defmethod (eq form (first (method-lambda-tail (cddr (parts parent)))))))
                      parent)
                     ((and (eq form (second (parts parent))) (eq outer (second (parts wrapper)))
                           (member (standard-token (first (parts wrapper))) '(flet labels))) wrapper))))
         (when scope
           (values (ordinary-keyword-choices items index (eq op 'defgeneric)) scope "Lambda list keyword"))))
      ((and (member op '(declare declaim)) (zerop index))
       (values (if (eq op 'declaim) '(declaration ftype inline notinline optimize special type)
                   '(dynamic-extent ftype ignorable ignore inline notinline optimize special type))
               parent "Declaration specifier"))
      ((or (and (member op '(declare declaim)) (plusp index) (eq (standard-token (first items)) 'optimize))
           (and (eq op 'optimize) (member outer-op '(declare declaim)) (zerop index)))
       (let ((qualities '(speed space safety debug compilation-speed))
             (inside (eq op 'optimize)))
         (loop for item in (cdr (if inside (parts parent) items))
               unless (eq item (if inside form site)) do
           (setf qualities (remove (standard-token (or (first (parts item)) item)) qualities)))
         (values qualities (if inside outer parent) "Optimization quality")))
      ((and text (not (char= (char text 0) #\:))) nil)
      ((and (>= index 4) (member (standard-token (first items)) '(defclass define-condition)))
       (values (definition-option-choices (standard-token (first items)) (nthcdr 4 items) site)
               form "Definition option" :clause))
      ((and (member outer-op '(defclass define-condition)) (eq parent (fourth (parts outer))))
       (values (slot-option-choices items index site nil) outer "Slot option"))
      ((and (member op '(defclass define-condition)) (zerop index) (fourth (parts parent))
            (> (node-start form) (node-start (fourth (parts parent)))))
       (values (definition-option-choices op (nthcdr 4 (parts parent)) form) parent "Definition option"))
      ((eq op 'defstruct)
       (if (eq form (second (parts parent)))
           (when (plusp index)
             (values (definition-option-choices op (cdr items) site) parent "Structure option" :structure))
           (values (slot-option-choices items index site t) parent "Structure slot option")))
      ((and (eq outer-op 'defstruct) (eq parent (second (parts outer))) (zerop index))
       (values (definition-option-choices outer-op (rest (parts parent)) form) outer "Structure option"))
      ((and (eq :include (class-option-key (first (parts parent))))
            (eq (standard-token (first (parts wrapper))) 'defstruct)
            (eq outer (second (parts wrapper))) (not (eq form (second (parts parent)))))
       (values (slot-option-choices items index site t) wrapper "Included slot option")))))

(defun syntax-insertion (syntax choice label)
  ;; Supply the surrounding list only when the user has not started it.
  (if (or (eq syntax :clause)
          (and (eq syntax :structure) (member choice '(:include :initial-offset :type))))
      (concatenate 'string "(" label " )")
      label))

(defun syntax-completions (session doc point path)
  (let* ((text (atom-text (first path))) (site (and text (first path)))
         (steps (if site (cdr path) path)) (form (first steps)) (items (parts form)))
    (unless (and (or (second steps) (fourth items))
                 (eq (node-kind form) :list) (> point (node-start form))
                 (or (not (document-barrier doc)) (< point (document-barrier doc)))
                 (or (not text)
                     (and (or (find (char text 0) ":&") (eq site (first items))
                              (equal (operator-name form) "optimize"))
                          (not (find #\| text)) (not (find #\\ text))
                          (not (position #\: text :start 1))))
                 (not (lint-uncertain-p items)))
      (return-from syntax-completions nil))
    (let ((*lint-index* (ensure-index session))
          (*lint-package* (context-namespace (context-at doc point)))
          (index (loop for item in items while (and (not (eq item site)) (<= (node-end item) point)) count t)))
      (multiple-value-bind (choices scope detail syntax) (syntax-choices steps site index)
        (unless (and choices (eq (node-kind scope) :list)) (return-from syntax-completions nil))
        ;; The common top-level definition needs no lexical lookup.
        (let ((scope-path (member scope steps)))
          (when (cdr scope-path)
            (let ((*lint-session* session) (*facts* (make-hash-table :test 'equal))
                  (*source-probes* nil))
              (multiple-value-bind (known frames) (call-contours scope-path)
                (unless (and known (lint-operator (first (parts scope)) frames))
                  (return-from syntax-completions nil))))))
        (let* ((start (if site (node-start site) point))
               (range (span session doc start (if site (node-end site) point)))
               (prefix (subseq (document-text doc) start point))
               (sample (if (member prefix '("" ":" "&") :test #'equal) (atom-text (first (parts scope))) prefix))
               (out (js:array)) (found nil))
          (dolist (choice choices)
            (let* ((name (symbol-name choice)) (keyword (keywordp choice))
                   (label (if keyword (concatenate 'string ":" (display-name name sample))
                              (display-name name sample))))
              (when (and (<= (length prefix) (length label)) (string-equal prefix label :end2 (length prefix))
                         (or keyword (equal (symbol-home *lint-package* name) "COMMON-LISP")))
                (setf found t)
                (js:invoke out "push"
                           (js:object "label" label "kind" 14 "detail" detail
                                      "textEdit" (js:object "range" range "newText"
                                                            (syntax-insertion syntax choice label)))))))
          (when found (js:object "isIncomplete" nil "items" out)))))))
