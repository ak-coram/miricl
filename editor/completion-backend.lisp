;;;; Both arglist protocols provide the path through the buffer up to
;;;; point. Ordinary symbol completion provides only a prefix and package.
(in-package #+miricl-swank-build #:swank
            #+miricl-slynk-build #:slynk)

(defun miricl-loop-context (raw)
  ;; The client places its marker immediately after the current token on
  ;; the rightmost branch. Never read arbitrary operands or expand a macro.
  ;; Restrict descent to known body positions. In particular a MACROLET
  ;; or FLET can hide LOOP and an unknown macro may treat it as data.
  (when (eq (readtable-case *readtable*) :upcase)
    (loop with visited = (make-hash-table) while (consp raw) do
      (let ((head (car raw)) (size 0) (last nil) (before nil))
        (unless (and (stringp head) (plusp (length head))
                     (not (find-if (lambda (c) (find c "#|\\")) head)))
          (return nil))
        (loop for rest = raw then (cdr rest) while rest do
          (unless (and (consp rest) (not (gethash rest visited)))
            (return-from miricl-loop-context nil))
          (setf (gethash rest visited) t)
          (incf size)
          (setf before last last (first rest)))
        (let ((op (parse-symbol head)))
          (when (eq last '%cursor-marker%)
            (unless (and (eq op 'cl:loop) (>= size 3) (stringp before))
              (return nil))
            (let ((preceding (butlast (cdr raw) 2)))
              (when (loop for token in preceding
                          thereis (and (stringp token)
                                       (or (zerop (length token)) (char= (char token 0) #\#))))
                (return nil))
              (multiple-value-bind (keywords style variables)
                  (miricl-editor-loop:completion preceding)
                (return (values keywords before (or style head) variables preceding)))))
          (unless (case op
                    ((cl:progn cl:if cl:when cl:unless cl:or cl:and cl:locally) (>= size 2))
                    ((cl:let cl:let* cl:lambda cl:block) (>= size 3))
                    ((cl:defun cl:multiple-value-bind) (>= size 4)))
            (return nil)))
        (setf raw last)))))

(defun miricl-loop-word (key style)
  (let ((name (symbol-name key)))
    (concatenate 'string (if (eql (char style 0) #\:) ":" "")
                 (if (some #'lower-case-p style) (string-downcase name) name))))

(defun miricl-loop-autodoc (raw)
  (multiple-value-bind (keys token style) (miricl-loop-context raw)
    (when keys
      (let* ((prefix (if (eql 0 (position #\: token)) (subseq token 1) token))
             (matches (loop for key in keys for name = (symbol-name key)
                            when (and (<= (length prefix) (length name))
                                      (string-equal prefix name :end2 (length prefix)))
                              collect key))
             (target (or (find prefix matches :key #'symbol-name :test #'string-equal)
                         (when (null (cdr matches)) (car matches)))))
        (unless (zerop (length token)) (setf style token))
        (when matches
          ;; Honor both clients' argument highlight delimiters. Keep the
          ;; list short enough for the echo area, even on an empty prefix.
          (list
           (if target
               (format nil "(loop ... ===> ~A <===)  ~A"
                       (miricl-loop-word target style) (miricl-editor-loop:keyword-help target))
               (let ((ordered (append
                               (loop for key in '(:in :on :across :from :below :by :then :into
                                                  :else :end :for :with :collect :sum :when :do)
                                     when (member key matches) collect key)
                               matches)))
                 (format nil "(loop ... ===> ~{~A~^  ~}~A <===)"
                         (loop for key in (remove-duplicates ordered :from-end t)
                               repeat 6 collect (miricl-loop-word key style))
                         (if (nthcdr 6 matches) " ..." ""))))
           t))))))

(defun miricl-loop-template (raw)
  ;; COMPLETE-FORM appends a template after a space. Never append to a
  ;; partial token, and copy only simple variable names into the template.
  (multiple-value-bind (keys token style variables preceding) (miricl-loop-context raw)
    (when (and keys (equal token ""))
      (flet ((word (key) (miricl-loop-word key style))
             (name (text)
               (and (stringp text) (<= 1 (length text) 128) (alpha-char-p (char text 0))
                    (every (lambda (c) (or (alphanumericp c) (find c "-_"))) text)
                    (not (member text '("t" "nil") :test #'string-equal)) text)))
        (cond ((null preceding)
               (format nil "~A item ~A items ~A item" (word :for) (word :in) (word :collect)))
              ((and (member :in keys) (member :across keys) (name (second preceding))
                    (null (cddr preceding)))
               (format nil "~A items ~A ~A" (word :in) (word :collect) (second preceding)))
              ((and (member :for keys) (member :collect keys) (name (first variables)))
               (format nil "~A ~A" (word :collect) (first variables))))))))
