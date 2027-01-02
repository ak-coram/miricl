;;;; One-based editor positions. Only the text store uses zero-based offsets.
(in-package #:miriel)

;; A line starts just after each LF. Split the line index at the gap too.
;; The left stack holds (character . byte) offsets from the beginning and
;; the right stack offsets from the end, nearest LF on top in both cases.
;; Thus typing a character needs no adjustment to any following lines.
(defstruct el-text
  (data (make-array 0 :element-type '(unsigned-byte 8)))
  (size 0) (bytes 0) (gap 0) (byte-gap 0)
  (left (make-array 0 :adjustable t :fill-pointer 0))
  (right (make-array 0 :adjustable t :fill-pointer 0))
  (tick 1) (chars-tick 1) properties modified clean-entry buffers
  ;; Disjoint chains shared by the base and its indirect buffers. Only
  ;; overlay endpoints participate in character property queries.
  markers overlay-markers)

(defmacro el-do-text-markers ((marker text) &body body)
  ;; Visit both chains for text changes without copying or joining them.
  (let ((source (gensym)) (overlay (gensym)))
    `(let ((,source ,text))
       (dolist (,overlay '(nil t))
         (dolist (,marker (if ,overlay (el-text-overlay-markers ,source)
                              (el-text-markers ,source)))
           ,@body)))))

(defun el-space-at-gap (text)
  (- (length (el-text-data text)) (el-text-bytes text)))

(defun el-last-line (text)
  (+ (length (el-text-left text)) (length (el-text-right text))))

(defun el-line-offset (text line &optional bytes)
  (let* ((left (el-text-left text)) (n (length left))
         (right (el-text-right text))
         (end (if bytes (el-text-bytes text) (el-text-size text))))
    (cond ((<= line 0) 0)
          ((<= line n)
           (let ((pair (aref left (1- line)))) (if bytes (cdr pair) (car pair))))
          ((<= line (+ n (length right)))
           (let ((pair (aref right (- (+ n (length right)) line))))
             (- end (if bytes (cdr pair) (car pair)))))
          (t end))))

(defun el-line-index (text offset &optional bytes)
  (if (= offset (if bytes (el-text-byte-gap text) (el-text-gap text)))
      (length (el-text-left text))
      (let ((low 0) (high (1+ (el-last-line text))))
        (loop while (> (- high low) 1) do
          (let ((mid (ash (+ low high) -1)))
            (if (<= (el-line-offset text mid bytes) offset)
                (setf low mid) (setf high mid))))
        low)))

(defun el-byte-offset (text offset)
  ;; A short horizontal slice near point may be far from the beginning
  ;; of a multibyte line. Count from the nearer endpoint, including the
  ;; gap itself as an endpoint. Pure ASCII spans need no scan.
  (cond ((or (zerop offset) (= (el-text-size text) (el-text-bytes text))) offset)
        ((= offset (el-text-gap text)) (el-text-byte-gap text))
        ((= offset (el-text-size text)) (el-text-bytes text))
        (t
         (let* ((line (el-line-index text offset))
                (start (el-line-offset text line)) (low (el-line-offset text line t))
                (end (el-line-offset text (1+ line))) (high (el-line-offset text (1+ line) t))
                (data (el-text-data text))
                (skip (if (> offset (el-text-gap text)) (el-space-at-gap text) 0)))
           (when (< start (el-text-gap text) offset)
             (setf start (el-text-gap text) low (el-text-byte-gap text)))
           (when (< offset (el-text-gap text) end)
             (setf end (el-text-gap text) high (el-text-byte-gap text)))
           (cond ((= (- high low) (- end start)) (+ low (- offset start)))
                 ((< (- offset start) (- end offset))
                  (loop repeat (- offset start)
                        for lead = (aref data (+ low skip))
                        do (incf low (el-multibyte-width lead)))
                  low)
                 (t
                  (loop repeat (- end offset)
                        do (decf high)
                           (loop while (<= #x80 (aref data (+ high skip)) #xbf)
                                 do (decf high)))
                  high))))))

(defun el-char-offset (text byte)
  (cond ((= (el-text-size text) (el-text-bytes text)) byte)
        ((= byte (el-text-byte-gap text)) (el-text-gap text))
        (t
         (let* ((line (el-line-index text byte t))
                (offset (el-line-offset text line))
                (start (el-line-offset text line t))
                (skip (if (> byte (el-text-byte-gap text)) (el-space-at-gap text) 0)))
           (when (< start (el-text-byte-gap text) byte)
             (setf start (el-text-byte-gap text) offset (el-text-gap text)))
           (loop for i from (1+ start) to byte
                 when (or (= i (el-text-bytes text))
                          (not (<= #x80 (aref (el-text-data text) (+ i skip)) #xbf)))
                   do (incf offset))
           offset))))

(defun el-decode-gap-part (data start end guest)
  (let ((part (el-decode-emacs-utf8 data start end t)))
    (if (or guest (stringp part)) part (el-display-string part))))

(defun el-text-slice (text start end &optional guest)
  (let ((data (el-text-data text)) (gap (el-text-byte-gap text))
        (skip (el-space-at-gap text)))
    (cond ((<= end gap) (el-decode-gap-part data start end guest))
          ((>= start gap) (el-decode-gap-part data (+ start skip) (+ end skip) guest))
          (t (let ((left (el-decode-gap-part data start gap guest))
                   (right (el-decode-gap-part data (+ gap skip) (+ end skip) guest)))
               (if (and (stringp left) (stringp right)) (concatenate 'string left right)
                   (el-concat left right)))))))

(defun el-flip-line (text entry)
  (setf (car entry) (- (el-text-size text) (car entry))
        (cdr entry) (- (el-text-bytes text) (cdr entry)))
  entry)

(defun el-move-gap (text offset byte needed)
  (let* ((data (el-text-data text)) (old (el-text-byte-gap text))
         (space (el-space-at-gap text))
         (left (el-text-left text)) (right (el-text-right text)))
    (when (< space needed)
      ;; Grow geometrically, keeping room for typing after a large paste.
      (let* ((extra (max 64 (ash (el-text-bytes text) -1)))
             (new-space (+ needed extra))
             (fresh (el-sampled-sequence nil
                      (make-array (+ (el-text-bytes text) new-space) :element-type '(unsigned-byte 8)))))
        (replace fresh data :end1 old :end2 old)
        (replace fresh data :start1 (+ old new-space) :start2 (+ old space))
        (setf (el-text-data text) fresh data fresh space new-space)))
    (cond
      ((< byte old)
       (replace data data :start1 (+ byte space) :start2 byte :end2 old)
       (loop while (and (plusp (length left)) (> (car (aref left (1- (length left)))) offset))
             do (vector-push-extend (el-flip-line text (vector-pop left)) right)))
      ((> byte old)
       (replace data data :start1 old :start2 (+ old space) :end2 (+ byte space))
       (loop while (and (plusp (length right))
                        (>= (car (aref right (1- (length right)))) (- (el-text-size text) offset)))
             do (vector-push-extend (el-flip-line text (vector-pop right)) left))))
    (setf (el-text-gap text) offset (el-text-byte-gap text) byte)))

(defun el-insert-bytes (text offset byte string)
  ;; For adjacent edits the gap is already at point. Encode directly
  ;; into unused space and publish only a complete result. If it does
  ;; not fit, prepare all the bytes before growing or moving the gap.
  (or (and (stringp string) (= offset (el-text-gap text))
           (let ((space (el-space-at-gap text)) (size (length string)))
             (and (<= size space)
                  (miricl-utf8::encode-into string 0 size (el-text-data text) byte (+ byte space)))))
      (let ((bytes (cond ((stringp string) (miricl-utf8:encode string))
                         ((and (el-byte-string-p string) (loop for c across string always (< c 128))) string)
                         (t (el-utf8-encode string :internal)))))
        (el-move-gap text offset byte (length bytes))
        (replace (el-text-data text) bytes :start1 byte)
        (+ byte (length bytes)))))

(defun el-text-insert (text offset string)
  (let* ((size (length string)) (byte (el-byte-offset text offset))
         (limit (el-insert-bytes text offset byte string))
         (ascii (= size (- limit byte))))
    (loop with b = byte and c = 0
          for nl = (position (if (stringp string) #\Newline 10) string :start c)
          while nl do
            (setf c (1+ nl)
                  b (if ascii (+ byte c) (1+ (position 10 (el-text-data text) :start b :end limit))))
            (vector-push-extend (cons (+ offset c) b) (el-text-left text)))
    (incf (el-text-size text) size)
    (incf (el-text-bytes text) (- limit byte))
    (setf (el-text-gap text) (+ offset size) (el-text-byte-gap text) limit)))

(defun el-text-delete (text start end &optional buffer)
  (let* ((from (el-byte-offset text start)) (to (el-byte-offset text end))
         (old (when buffer (el-output-slice buffer text from to (- end start))))
         (gap (el-text-gap text)))
    ;; Move only the surviving text between the gap and the nearer edge.
    (cond ((< gap start) (el-move-gap text start from 0))
          ((> gap end) (el-move-gap text end to 0)))
    ;; Grow the gap over the deletion. Line starts in (START, END]
    ;; disappear, with right-hand offsets measured from the old end.
    (when (> gap start)
      (let ((left (el-text-left text)))
        (loop while (and (plusp (length left)) (> (car (aref left (1- (length left)))) start))
              do (vector-pop left)))
      (setf (el-text-gap text) start (el-text-byte-gap text) from))
    (when (< gap end)
      (let ((right (el-text-right text)) (tail (- (el-text-size text) end)))
        (loop while (and (plusp (length right)) (>= (car (aref right (1- (length right)))) tail))
              do (vector-pop right))))
    (decf (el-text-size text) (- end start))
    (decf (el-text-bytes text) (- to from))
    old))

;;; Buffers and buffer-local state
(defstruct el-marker buffer position advance owner (detached 0))
(defstruct el-buffer
  name last-name inhibit-hooks base (text (make-el-text)) (point 1) restriction labeled-restrictions
  (last-window-start 1) goal visited-text visited-date auto-save-tick
  (cases (el-default-cases))
  (locals (make-hash-table :test 'eq)) (mark (make-el-marker)) pending-undo)

(defvar *el-buffers* nil)
(defvar *el-undo-buffer* nil)
(defvar *el-undo-point* nil)

;; GNU Emacs's DEFVAR_KBOARD bindings belong to the terminal even when
;; a temporary buffer is current. This editor has one terminal per VM.
(setq *el-terminal-locals*
      (mapcar #'el-intern '("defining-kbd-macro" "last-kbd-macro" "prefix-arg" "last-prefix-arg"
                            "default-minibuffer-frame" "last-command" "real-last-command"
                            "last-repeatable-command" "keyboard-translate-table" "system-key-alist"
                            "overriding-terminal-local-map" "local-function-key-map"
                            "input-decode-map" "window-system")))

;; GNU Emacs's per-buffer fields are either present in every new buffer
;; or inherited until SET. SET-DEFAULT changes the shared value, even
;; for always-local fields whose initial values are fixed at creation.
(defvar *el-buffer-initial-values* nil)
(flet ((fields (scope kind names &optional (initial nil supplied))
         (dolist (name names)
           (let ((sym (el-intern name)))
             (when supplied (el-defvar sym initial))
             (setf (gethash sym *el-automatic-locals*) kind)
             (when (eq scope :always) (push (cons sym initial) *el-buffer-initial-values*))))))
  (fields :always :symbol '("major-mode") (el-intern "fundamental-mode"))
  (fields :always :integer '("buffer-display-count" "buffer-saved-size") 0)
  (fields :always :string '("default-directory" "buffer-file-name" "buffer-file-truename"
                            "buffer-auto-save-file-name") nil)
  (fields :always :any '("enable-multibyte-characters" "buffer-invisibility-spec"
                         "buffer-auto-save-file-format") t)
  (fields :always :any '("buffer-undo-list" "buffer-read-only" "mark-active" "buffer-file-format"
                         "buffer-backed-up" "point-before-scroll" "buffer-display-time"
                         "mode-name" "local-minor-modes") nil)
  (fields :automatic :integer '("fill-column") 70)
  (fields :automatic :integer '("left-margin") 0)
  (fields :automatic :integer '("tab-width") 8)
  (fields :automatic :integer '("left-fringe-width" "right-fringe-width"
                                "scroll-bar-width" "scroll-bar-height") nil)
  (fields :automatic :choice '("vertical-scroll-bar") t)
  (fields :automatic :choice '("overwrite-mode") nil)
  (fields :automatic :any '("mode-line-format") "%-")
  (fields :automatic :any '("horizontal-scroll-bar" "cache-long-scans") t)
  (fields :automatic :any '("abbrev-mode" "local-abbrev-table" "auto-fill-function"
                            "truncate-lines" "selective-display" "buffer-display-table"
                            "header-line-format" "tab-line-format" "fringes-outside-margins"
                            "text-conversion-style") nil)
  ;; window.lisp, platform.lisp, motion.lisp, bidi.lisp and files.lisp
  ;; supply these initial values before loading the Lisp libraries.
  (fields :automatic :integer '("left-margin-width" "right-margin-width"))
  (fields :automatic :fraction '("scroll-up-aggressively" "scroll-down-aggressively"))
  (fields :automatic :any '("word-wrap" "indicate-empty-lines" "indicate-buffer-boundaries"
                            "fringe-indicator-alist" "fringe-cursor-alist" "line-spacing"
                            "cursor-type" "cursor-in-non-selected-windows" "selective-display-ellipses"
                            "ctl-arrow" "bidi-display-reordering" "bidi-paragraph-direction"
                            "bidi-paragraph-start-re" "bidi-paragraph-separate-re"
                            "buffer-file-coding-system")))
(el-put (el-intern "fraction") (el-intern "range") (cons 0d0 1d0))
(el-put (el-intern "vertical-scroll-bar") (el-intern "choice")
        (list nil t (el-intern "left") (el-intern "right")))
(el-put (el-intern "overwrite-mode") (el-intern "choice")
        (list nil (el-intern "overwrite-mode-textual") (el-intern "overwrite-mode-binary")))

(el-defvar (el-intern "indent-tabs-mode") t)
(el-make-variable-buffer-local (el-intern "lexical-binding"))
(el-defvar (el-intern "display-line-numbers") nil)
(el-make-variable-buffer-local (el-intern "display-line-numbers"))
(el-defvar (el-intern "change-major-mode-hook") nil)
(el-defvar (el-intern "clone-indirect-buffer-hook") nil)
(el-defvar (el-intern "kill-buffer-query-functions") nil)
(el-defvar (el-intern "kill-buffer-hook") nil)
(el-put (el-intern "kill-buffer-hook") (el-intern "permanent-local") t)
(el-defvar (el-intern "transient-mark-mode") t)
(el-defvar (el-intern "mark-even-if-inactive") t)
(el-defvar (el-intern "region-extract-function") nil)
(el-defvar (el-intern "deactivate-mark") nil)
(el-make-variable-buffer-local (el-intern "deactivate-mark"))
(el-defvar (el-intern "deactivate-mark-hook") nil)
(pushnew (el-intern "enable-multibyte-characters") *el-constants*)
(dolist (name '("last-command-event" "last-command" "inhibit-read-only" "inhibit-field-text-motion"
                "inhibit-modification-hooks" "before-change-functions" "after-change-functions"
                "combine-after-change-calls"
                "post-self-insert-hook" "kill-ring" "undo-in-progress" "undo-inhibit-record-point"))
  (el-defvar (el-intern name) nil))
(dolist (name '("beginning-of-buffer" "end-of-buffer" "buffer-read-only"))
  (let ((sym (el-intern name)))
    (el-put sym (el-intern "error-conditions") (list sym (el-intern "error")))))

(defun el-current-text () (el-buffer-text *el-buffer*))
(defun el-point () (el-buffer-point *el-buffer*))
(defun el-point-min (&optional (buffer *el-buffer*))
  (or (car (el-buffer-restriction buffer)) 1))
(defun el-point-max (&optional (buffer *el-buffer*))
  (or (cdr (el-buffer-restriction buffer)) (1+ (el-text-size (el-buffer-text buffer)))))
(defun el-clip-position (pos) (max (el-point-min) (min (el-point-max) pos)))
;; Both buffer-file-name and a visiting write-region use the active
;; binding in this buffer, even while LET hides its saved file name.
(defun el-buffer-file (buffer)
  (let ((*el-locals* (el-buffer-locals buffer)))
    (el-value (el-intern-literal "buffer-file-name"))))
(defun (setf el-buffer-file) (file buffer)
  (let ((*el-locals* (el-buffer-locals buffer)))
    (el-set (el-intern-literal "buffer-file-name") file nil)))
(defun el-buffer-modified (buffer) (el-text-modified (el-buffer-text buffer)))
(defun el-buffer-auto-saved-p (buffer)
  (eql (el-buffer-auto-save-tick buffer) (el-text-tick (el-buffer-text buffer))))

(defun el-change-file (buffer)
  ;; Indirect buffers edit their base's file. Honor dynamic bindings,
  ;; especially the nil file name during a full-buffer revisit.
  (let ((*el-locals* (el-buffer-locals (or (el-buffer-base buffer) buffer))))
    (and (el-value (el-intern-literal "buffer-file-name"))
         (el-value (el-intern-literal "buffer-file-truename")))))

(defun el-restore-buffer-modified (buffer flag)
  (when (and (if flag (not (el-buffer-modified buffer)) (el-buffer-modified buffer))
             (not (el-value (el-intern "inhibit-modification-hooks"))))
    (let ((file (el-change-file buffer)))
      (when file
        (if flag (editor-lock-file file) (editor-unlock-file file))
        (unless (el-buffer-name buffer) (el-error "File check killed its buffer")))))
  ;; Indirect buffers share a modification flag. Each buffer keeps its
  ;; own last auto-save tick, even across subsequent edits, until clean.
  (let ((text (el-buffer-text buffer)))
    (cond (flag
           (unless (el-text-modified text) (incf (el-text-tick text)))
           (when (el-eq flag (el-intern "autosaved"))
             (setf (el-buffer-auto-save-tick (or (el-buffer-base buffer) buffer))
                   (el-text-tick text))))
          ((el-text-modified text)
           (dolist (item (el-text-buffers text))
             (setf (el-buffer-auto-save-tick item) nil))))
    (setf (el-text-modified text) (not (null flag))))
  flag)

(defun (setf el-buffer-modified) (value buffer)
  (prog1 (el-restore-buffer-modified buffer value)
    (setf (el-text-clean-entry (el-buffer-text buffer)) nil)))

(defun el-update-saved-size (size)
  ;; GNU updates this field directly. A watcher must not redirect
  ;; the bookkeeping for a completed write to a different buffer.
  (el-set (el-intern-literal "buffer-saved-size") size nil))

(defun el-check-buffer (buffer)
  (unless (el-buffer-p buffer) (el-wrong-type "bufferp" buffer))
  buffer)

(defun el-local-table (buffer)
  (el-buffer-locals (el-check-buffer (or buffer *el-buffer*))))

(el-primitives ("make-variable-buffer-local" (variable) el-make-variable-buffer-local))
(defun el-ensure-local (variable)
  (let ((sym (el-localizable-variable variable)))
    (unless (el-local-p sym)
      ;; Explicit localization survives removal of the last local binding.
      ;; A private CL property keeps this fact with the symbol without
      ;; retaining uninterned names or exposing it in the Elisp plist.
      (unless (el-localized-variable-p sym) (setf (get sym 'el-explicit-local) t))
      (setf (gethash sym *el-locals*) (el-cell sym)))
    sym))
(def-el "make-local-variable" (variable)
  (el-ensure-local variable)
  variable)
(def-el "local-variable-p" (variable &optional buffer)
  (let ((*el-locals* (el-local-table buffer))) (el-local-p (el-variable-target variable))))
(def-el "local-variable-if-set-p" (variable &optional buffer)
  (let ((*el-locals* (el-local-table buffer)) (sym (el-variable-target variable)))
    (or (el-local-p sym) (not (null (gethash sym *el-automatic-locals*))))))
(def-el "buffer-local-value" (variable buffer)
  (let ((*el-locals* (el-buffer-locals (el-check-buffer buffer)))) (el-value variable)))
(def-el "buffer-local-boundp" (variable buffer)
  (let ((*el-locals* (el-buffer-locals (el-check-buffer buffer)))) (el-default-boundp variable)))
(def-el "buffer-local-variables" (&optional buffer)
  (let ((*el-locals* (el-local-table buffer)) result)
    (maphash (lambda (sym raw)
               (declare (ignore raw))
               (let ((value (el-cell sym)))
                 (push (if (eq value *el-void*) sym (cons sym value)) result)))
             *el-locals*)
    result))

(defun el-removed-local-binding (sym)
  ;; Only the oldest LET on this table owns its top-level value.
  (when (boundp sym)
    (let (saved)
      (loop for cell = (symbol-value sym) then (el-local-binding-outer cell)
            while (el-local-binding-p cell)
            for slot = (el-local-binding-table cell)
            when (and (consp slot) (eq (car slot) *el-locals*)) do (setq saved slot))
      saved)))

(def-el "buffer-local-toplevel-value" (symbol &optional buffer)
  (let* ((*el-locals* (el-local-table buffer))
         (sym (el-variable-target symbol)))
    (unless (el-local-p sym) (el-signal "void-variable" (list symbol)))
    ;; A LET records the base symbol. A query through an alias has no
    ;; saved value of its own and reads the active buffer-local value.
    (if (el-eq symbol sym)
        (let* ((saved (el-removed-local-binding sym))
               (value (if saved (cdr saved) (gethash sym *el-locals*))))
          (if (eq value *el-void*) (el-signal "void-variable" (list symbol)) value))
        (el-value symbol))))

(defun el-get-buffer (name)
  (cond ((el-buffer-p name) name)
        ((el-string-p name) (find name *el-buffers* :key #'el-buffer-name :test #'el-string-equal))
        (t (el-wrong-type "stringp" name))))

(defun el-live-buffer (name)
  (let ((buffer (el-get-buffer name)))
    (unless (and buffer (el-buffer-name buffer)) (el-error "No such buffer ~A" (print-elisp name)))
    buffer))

(defun el-unique-buffer-name (name &optional ignore)
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  (when (or (and ignore (el-string-equal name ignore)) (not (el-get-buffer name)))
    (return-from el-unique-buffer-name name))
  ;; GNU Emacs randomizes a colliding hidden name before trying <2>, <3>, ...
  (when (= (el-string-code name 0) 32)
    (let ((number (random 1000000 (or *el-random-state* *random-state*))))
      (setq name (el-concat name (format nil "-~D" number))))
    (unless (el-get-buffer name) (return-from el-unique-buffer-name name)))
  (loop for n from 2
        for candidate = (el-concat name (format nil "<~D>" n))
        when (or (and ignore (el-string-equal candidate ignore)) (not (el-get-buffer candidate))) return candidate))

(defun el-notify-buffer-list (buffer)
  (unless (el-buffer-inhibit-hooks buffer)
    (el-run-hook (el-intern "buffer-list-update-hook") nil))
  buffer)

(defun el-new-buffer (name inhibit-buffer-hooks)
  ;; The caller runs the list hook once the buffer is fully initialized,
  ;; including any shared text, cloned locals and clone hooks.
  (when (zerop (length name)) (el-error "Empty buffer name"))
  (let* ((buffer (make-el-buffer :name (copy-seq name) :inhibit-hooks inhibit-buffer-hooks))
         (table (el-buffer-locals buffer)))
    (dolist (entry *el-buffer-initial-values*)
      (setf (gethash (car entry) table) (cdr entry)))
    (setf (gethash (el-intern "buffer-undo-list") table) (= (el-string-code name 0) 32)
          (gethash (el-intern "mode-name") table) "Fundamental"
          (gethash (el-intern "default-directory") table)
          (or (el-value (el-intern "default-directory")) "/"))
    (push buffer (el-text-buffers (el-buffer-text buffer)))
    (setf *el-buffers* (nconc *el-buffers* (list buffer)))
    buffer))

(defun el-create-buffer (name &optional inhibit-buffer-hooks)
  (or (el-get-buffer name)
      (el-notify-buffer-list (el-new-buffer name inhibit-buffer-hooks))))

(defun el-set-buffer (name)
  (let ((buffer (el-live-buffer name)))
    (miricl-threads:without-interrupts
      (setf (el-thread-context *el-thread*) buffer
            *el-locals* (el-buffer-locals buffer) *el-buffer* buffer))))

(defmacro el-with-thread-buffer ((buffer) &body body)
  (let ((saved (gensym)))
    `(let ((,saved *el-buffer*))
       (unwind-protect (progn (el-set-buffer ,buffer) ,@body)
         (when (el-buffer-name ,saved) (el-set-buffer ,saved))))))

(def-el "set-buffer-local-toplevel-value" (symbol value &optional buffer)
  (flet ((store ()
           (let* ((sym (el-localizable-variable symbol))
                  (direct (and (el-eq symbol sym) (or (null buffer) (eq buffer *el-buffer*))))
                  (saved (and direct (el-removed-local-binding sym))))
             ;; Only a LET for this symbol and buffer hides the saved
             ;; table entry. A write through an alias goes through SET.
             (cond (saved (setf (cdr saved) value))
                   ((and direct (el-local-p sym) (boundp sym)
                         (el-local-binding-p
                          (el-dynamic-cell sym (when (el-local-p sym) *el-locals*))))
                    (setf (gethash sym *el-locals*) value))
                   (t (el-ensure-local symbol) (el-set symbol value))))))
    (if buffer (el-with-thread-buffer (buffer) (store)) (store)))
  nil)

(defun el-reset-local-variable (sym kill-permanent)
  (when (and (el-local-p sym) (not (assoc sym *el-buffer-initial-values*)))
    (let ((table *el-locals*)
          (keep (unless kill-permanent (el-get sym (el-intern "permanent-local")))))
      (flet ((notify (value)
               ;; Clearing a forwarded field resets its local flag
               ;; without removing a Lisp binding or notifying a watcher.
               (when (and (el-active-watchers sym) (not (el-buffer-field-p sym)))
                 (el-with-thread-buffer (*el-buffer*)
                   (el-notify-variable sym value "makunbound" *el-buffer*)))))
        (notify nil)
        (cond
          ((null keep)
           ;; Once the local is gone, these LETs no longer shadow it.
           ;; Preserve the live saved values for a later recreation.
           (when (boundp sym)
             (let (inner)
               (loop for cell = (symbol-value sym) then (el-local-binding-outer cell)
                     while (el-local-binding-p cell)
                     when (eq table (el-local-binding-table cell)) do
                       (when inner (setf (cdr inner) (el-local-binding-value cell)))
                       (setf inner (cons table nil) (el-local-binding-table cell) inner))
               (when inner (setf (cdr inner) (gethash sym table)))))
           (remhash sym table))
          ((eq keep (el-intern "permanent-local-hook"))
           ;; add-hook marks partially permanent lists.  Preserve their
           ;; order and the marker for running the default hook.
           (let ((value (gethash sym table)))
             (when (consp value)
               (el-list-length value)
               (let ((kept (loop for fn in value
                                 when (or (eq fn t) (and (symbolp fn) (el-get fn keep)))
                                   collect fn)))
                 (notify kept)
                 (setf (gethash sym table) kept))))))))))

(def-el "kill-local-variable" (variable)
  (el-reset-local-variable (el-variable-target variable) t)
  variable)

(def-el "kill-all-local-variables" (&optional kill-permanent)
  (el-run-hook (el-intern "change-major-mode-hook") nil)
  ;; Always-local slots retain the file, undo and mark state even with
  ;; KILL-PERMANENT.  Only these three slots describe the old mode.
  (el-set (el-intern "major-mode") (el-intern "fundamental-mode") nil)
  (el-set (el-intern "mode-name") "Fundamental" nil)
  (el-set (el-intern "buffer-invisibility-spec") t nil)
  (setf (el-buffer-cases *el-buffer*) (el-default-cases))
  ;; The keymap, syntax, category and abbrev tables all use ordinary
  ;; local bindings.  A watcher may change the table or kill its buffer.
  (let ((table *el-locals*))
    (dolist (sym (loop for key being the hash-keys of table collect key))
      (unless (eq table *el-locals*) (return))
      (el-reset-local-variable sym kill-permanent))))

(defun el-select-buffer (name &optional norecord)
  (let ((buffer (el-set-buffer (el-create-buffer name))))
    (unless norecord
      (setf *el-buffers* (cons buffer (delete buffer *el-buffers*)))
      (el-notify-buffer-list buffer))
    buffer))

(unless *el-buffer* (el-select-buffer "*scratch*"))

(defun el-other-buffer (&optional buffer visible-ok frame)
  (declare (ignore visible-ok frame))
  (or (find-if (lambda (item)
                 (and (not (eq item (or buffer *el-buffer*)))
                      (/= 32 (el-string-code (el-buffer-name item) 0))))
               *el-buffers*)
      (el-create-buffer "*scratch*")))

(defun el-indirect-buffer (base name &optional clone inhibit-buffer-hooks)
  (let* ((source (el-live-buffer base))
         (base (or (el-buffer-base source) source))
         (text (el-buffer-text base)))
    (when (el-get-buffer name) (el-error "Buffer name already in use"))
    (let ((buffer (el-new-buffer name inhibit-buffer-hooks)))
      ;; Point and narrowing start at the base's positions even without
      ;; CLONE. Subsequent motion and narrowing are independent.
      (setf (el-buffer-base buffer) base (el-buffer-text buffer) text
            (el-buffer-point buffer) (el-buffer-point base)
            (el-buffer-restriction buffer) (copy-list (el-buffer-restriction base)))
      (let ((key (el-intern "enable-multibyte-characters")))
        (setf (gethash key (el-buffer-locals buffer)) (gethash key (el-buffer-locals base))))
      (push buffer (el-text-buffers text))
      (when clone
        (setf (el-buffer-cases buffer) (el-buffer-cases base))
        (maphash (lambda (key value) (setf (gethash key (el-buffer-locals buffer)) value))
                 (el-buffer-locals base))
        (setf (el-buffer-file buffer) nil
              (gethash (el-intern "buffer-auto-save-file-name") (el-buffer-locals buffer)) nil)
        ;; Built-in markers and overlays belong to the clone. Mode
        ;; hooks handle any deeper copies of Lisp-level local values.
        (let ((mark (el-buffer-mark base)))
          (when (eq (el-marker-buffer mark) base)
            (el-set-marker (el-buffer-mark buffer) mark buffer)
            (setf (el-marker-advance (el-buffer-mark buffer)) (el-marker-advance mark))))
        (el-clone-overlays base buffer)
        (el-with-thread-buffer (buffer)
          (el-run-hook (el-intern "clone-indirect-buffer-hook") nil)))
      (el-notify-buffer-list buffer))))

(defun el-kill-buffer (&optional name)
  (let ((buffer (if name (el-get-buffer name) *el-buffer*)))
    (when (and buffer (el-buffer-name buffer)
               (or (not *el-children*) (el-threads-before-kill buffer t)))
      (when (or (not (el-buffer-inhibit-hooks buffer)) (el-buffer-auto-save-tick buffer))
        ;; Like save-excursion, restore point even if a query vetoes the
        ;; kill or a hook signals an error.
        (let ((point (el-copy-marker (el-point))))
          (unwind-protect
               (progn
                 (el-set-buffer buffer)
                 (unless (or (el-buffer-inhibit-hooks buffer)
                             (el-run-hook (el-intern "kill-buffer-query-functions") nil :failure))
                   (return-from el-kill-buffer nil))
                 (when (and (el-buffer-name buffer) (el-buffer-auto-save-tick buffer))
                   (el-set-buffer buffer)
                   (editor-query-delete-auto-save))
                 (when (and (el-buffer-name buffer) (not (el-buffer-inhibit-hooks buffer)))
                   (unless (eq buffer *el-buffer*) (el-set-buffer buffer))
                   (el-run-hook (el-intern "kill-buffer-hook") nil)))
            (el-funcall (el-intern "mirimacs--restore-excursion") point)))
        (unless (el-buffer-name buffer) (return-from el-kill-buffer t)))
      (let ((text (el-buffer-text buffer)))
        (unless (el-buffer-base buffer)
          (dolist (item (copy-list (el-text-buffers text)))
            (unless (eq item buffer)
              (el-kill-buffer item)
              (when (el-buffer-name item)
                (el-error "Cannot kill an indirect buffer: ~A" (el-display-string (el-buffer-name item))))))
          (unless (el-buffer-name buffer) (return-from el-kill-buffer t)))
        ;; A hook can veto a kill or change the set of affected threads.
        (when (and *el-children* (not (el-threads-before-kill buffer)))
          (return-from el-kill-buffer nil))
        (editor-unlock-buffer buffer)
        (unless (el-buffer-name buffer) (return-from el-kill-buffer t))
        (editor-delete-buffer-processes buffer)
        (unless (el-buffer-name buffer) (return-from el-kill-buffer t))
        ;; A process sentinel may have swapped the dying buffer's text.
        (setq text (el-buffer-text buffer))
        (dolist (m (append (el-text-markers text) (copy-list (el-text-overlay-markers text))))
          (when (eq buffer (el-marker-buffer m)) (el-set-marker m nil)))
        (when (eq *el-undo-buffer* buffer) (setq *el-undo-buffer* nil))
        (setf *el-buffers* (delete buffer *el-buffers*)
              (el-text-buffers text) (delete buffer (el-text-buffers text))
              (el-buffer-last-name buffer) (el-buffer-name buffer)
              (el-buffer-name buffer) nil
              (el-buffer-file buffer) nil)
        (when (eq *el-buffer* buffer) (el-set-buffer (el-other-buffer)))
        (editor-forget-buffer buffer)
        (el-notify-buffer-list buffer)
        t))))

(el-primitives
 ("bufferp" (object) el-buffer-p)
 ("get-buffer" (buffer-or-name) el-get-buffer)
 ("get-buffer-create" (buffer-or-name &optional inhibit-buffer-hooks) el-create-buffer)
 ("set-buffer" (buffer-or-name) el-set-buffer)
 ("kill-buffer" (&optional buffer-or-name) el-kill-buffer)
 ("other-buffer" (&optional buffer visible-ok frame) el-other-buffer)
 ("generate-new-buffer-name" (name &optional ignore) el-unique-buffer-name)
 ("make-indirect-buffer" (base-buffer name &optional clone inhibit-buffer-hooks) el-indirect-buffer)
 ("point" () el-point)
 ("point-min" () el-point-min)
 ("point-max" () el-point-max))
(def-el "current-buffer" () *el-buffer*)
(def-el "buffer-live-p" (object) (and (el-buffer-p object) (not (null (el-buffer-name object)))))
(def-el "buffer-name" (&optional buffer) (el-buffer-name (el-check-buffer (or buffer *el-buffer*))))
(def-el "buffer-last-name" (&optional buffer)
  (let ((buf (el-check-buffer (or buffer *el-buffer*))))
    (or (el-buffer-last-name buf) (el-buffer-name buf))))
(def-el "rename-buffer" (newname &optional unique)
  "Rename the current buffer, choosing an unused name if UNIQUE is non-nil."
  (unless (el-string-p newname) (el-wrong-type "stringp" newname))
  (when (zerop (length newname)) (el-error "Empty string is invalid as a buffer name"))
  (let ((old (el-buffer-name *el-buffer*)) (name newname))
    (unless (and (not unique) (el-string-equal name old))
      (when (el-get-buffer name)
        (if unique (setq name (el-unique-buffer-name name old))
            (el-error "~A" (el-format-message "Buffer name `%s' is in use" name))))
      (setf (el-buffer-last-name *el-buffer*) old
            (el-buffer-name *el-buffer*) name)
      (when (and (not (el-buffer-file *el-buffer*)) (el-value (el-intern "buffer-auto-save-file-name")))
        (el-funcall (el-intern "rename-auto-save-file")))
      (el-notify-buffer-list *el-buffer*)
      (let ((advice (el-intern "uniquify--rename-buffer-advice")))
        (when (el-symbol-function advice) (el-funcall advice newname unique))))
    (el-buffer-name *el-buffer*)))
(def-el "find-buffer" (variable value)
  (loop for buf in *el-buffers*
        when (let ((*el-locals* (el-buffer-locals buf))) (el-equal value (el-value variable)))
          return buf))
(def-el "buffer-list" (&optional frame) (declare (ignore frame)) (copy-list *el-buffers*))
(def-el "bury-buffer-internal" (buffer)
  (el-live-buffer (el-check-buffer buffer))
  (setq *el-buffers* (nconc (delete buffer *el-buffers*) (list buffer)))
  (el-notify-buffer-list buffer)
  nil)
(def-el "buffer-base-buffer" (&optional buffer) (el-buffer-base (el-check-buffer (or buffer *el-buffer*))))
(def-el "buffer-file-name" (&optional buffer) (el-buffer-file (el-check-buffer (or buffer *el-buffer*))))
(def-el "buffer-size" (&optional buffer) (el-text-size (el-buffer-text (el-check-buffer (or buffer *el-buffer*)))))
(def-el "buffer-modified-p" (&optional buffer)
  (let ((buf (el-check-buffer (or buffer *el-buffer*))))
    (when (el-buffer-modified buf)
      (if (el-buffer-auto-saved-p buf) (el-intern "autosaved") t))))
(def-el "set-buffer-modified-p" (flag) (setf (el-buffer-modified *el-buffer*) flag) nil)
(def-el "restore-buffer-modified-p" (flag) (el-restore-buffer-modified *el-buffer* flag))
(def-el "buffer-modified-tick" (&optional buffer)
  (el-text-tick (el-buffer-text (el-check-buffer (or buffer *el-buffer*)))))
(def-el "buffer-chars-modified-tick" (&optional buffer)
  (el-text-chars-tick (el-buffer-text (el-check-buffer (or buffer *el-buffer*)))))
(def-el "gap-position" () (1+ (el-text-gap (el-current-text))))
(def-el "gap-size" () (el-space-at-gap (el-current-text)))

;;; Markers and movement
(setf (gethash 'el-buffer *el-struct-types*) (el-intern "buffer")
      (gethash 'el-marker *el-struct-types*) (el-intern "marker"))
(setf (gethash 'el-marker *el-equal-components*)
      (lambda (m) (cons (el-marker-buffer m) (el-marker-position m))))


(defun el-check-marker (object)
  (if (el-marker-p object) object (el-wrong-type "markerp" object)))

;; A missing name or buffer sorts before a present one. nil is the
;; empty list, so an unattached marker precedes any (NAME . POSITION).
(setf (gethash 'el-buffer *el-order-keys*)
      (lambda (b) (when (el-buffer-name b) (list (el-buffer-name b))))
      (gethash 'el-marker *el-order-keys*)
      (lambda (m) (when (el-marker-buffer m)
                    (cons (el-buffer-name (el-marker-buffer m)) (el-marker-position m)))))

(defun el-position (value)
  (cond ((integerp value) value)
        ((el-marker-p value) (or (el-marker-position value) (el-error "Marker does not point anywhere")))
        (t (el-wrong-type "integer-or-marker-p" value))))

(setq *el-marker-number* (lambda (x) (and (el-marker-p x) (el-position x))))

(defun el-unlink-marker (marker markers)
  ;; Each marker occurs once. Saving point usually removes the head,
  ;; and restoring match data often removes a marker just behind it.
  (if (eq marker (car markers)) (cdr markers)
      (progn
        (loop for tail on markers
              when (eq marker (cadr tail))
                do (setf (cdr tail) (cddr tail)) (return))
        markers)))

(defun el-set-marker (marker position &optional buffer)
  (el-check-marker marker)
  (let* ((old (el-marker-buffer marker))
         (pos (if (el-marker-p position) (el-marker-position position) position))
         (target (when pos (el-check-buffer (or buffer *el-buffer*))))
         (next (when (and target (el-buffer-name target)) target))
         (value (when next (max 1 (min (el-position pos) (1+ (el-text-size (el-buffer-text next))))))))
    (unless (eq old next)
      ;; An endpoint has its owner before it is first attached, and
      ;; keeps it even when the overlay is deleted and later moved.
      (let ((overlay (el-marker-owner marker)))
        (when old
          (unless next (setf (el-marker-detached marker) (el-marker-position marker)))
          (let ((text (el-buffer-text old)))
            (if overlay
                (setf (el-text-overlay-markers text) (el-unlink-marker marker (el-text-overlay-markers text)))
                (setf (el-text-markers text) (el-unlink-marker marker (el-text-markers text))))))
        (when next
          (let ((text (el-buffer-text next)))
            (if overlay (push marker (el-text-overlay-markers text))
                (push marker (el-text-markers text)))))))
    (setf (el-marker-buffer marker) next (el-marker-position marker) value)
    marker))

(defun el-marker-last-position (marker)
  (el-check-marker marker)
  (or (el-marker-position marker) (el-marker-detached marker)))

(defun el-copy-marker (&optional position insertion-type)
  (el-set-marker (make-el-marker :advance (not (null insertion-type))) position
                 (and (el-marker-p position) (el-marker-buffer position))))

(defun el-mark (&optional force)
  (when (and (not force) (el-value (el-intern "transient-mark-mode"))
             (not (el-value (el-intern "mark-active")))
             (not (el-value (el-intern "mark-even-if-inactive"))))
    (el-signal "mark-inactive"))
  (el-marker-position (el-buffer-mark *el-buffer*)))

(defun el-mark-position ()
  (or (el-mark) (el-error "The mark is not set now")))

(defun el-region-mark ()
  (el-clip-position (or (el-mark) (el-error "The mark is not set now, so there is no region"))))

(defun el-set-mark (position)
  (el-set-marker (el-buffer-mark *el-buffer*) position)
  (el-set (el-intern "mark-active") (not (null position)))
  nil)

(def-el "deactivate-mark" (&optional force)
  (when (or force (and (el-value (el-intern "transient-mark-mode"))
                       (el-value (el-intern "mark-active"))))
    (el-set (el-intern "mark-active") nil)
    (el-run-hook (el-intern "deactivate-mark-hook") nil))
  nil)

;; As in set_point_both and modify_region, explicit point motion and
;; in-place changes end a scroll series. Ordinary insertion and deletion
;; can shift point without ending it.
(defun el-end-scroll ()
  (el-set (el-intern-literal "point-before-scroll") nil nil))

(defun el-goto (position)
  (setf (el-buffer-point *el-buffer*) (el-clip-position (el-position position))
        (el-buffer-goal *el-buffer*) nil)
  (el-end-scroll)
  position)

(defun el-move-char (count)
  (let ((next (+ (el-point) count)))
    (el-goto next)
    (cond ((< next (el-point-min)) (el-signal "beginning-of-buffer"))
          ((> next (el-point-max)) (el-signal "end-of-buffer")))))

(defun el-text-code (text offset)
  (values (el-scan-code text (el-byte-offset text offset) nil)))

(defun el-char-at (position)
  (when (and (<= (el-point-min) position) (< position (el-point-max)))
    (el-text-code (el-current-text) (1- position))))

(defun el-current-line ()
  (el-line-index (el-current-text) (1- (el-point))))

(defun el-first-accessible-line ()
  (if (el-buffer-restriction *el-buffer*) (el-line-index (el-current-text) (1- (el-point-min))) 0))

(defun el-last-accessible-line ()
  (if (el-buffer-restriction *el-buffer*) (el-line-index (el-current-text) (1- (el-point-max)))
      (el-last-line (el-current-text))))

(defun el-line-bound (line end)
  (let ((text (el-current-text)))
    (cond ((minusp line) (el-point-min))
          ((if end (>= line (el-last-line text)) (> line (el-last-line text))) (el-point-max))
          (t (let ((pos (if end (el-line-offset text (1+ line)) (1+ (el-line-offset text line)))))
               (if (el-buffer-restriction *el-buffer*) (el-clip-position pos) pos))))))

(defun el-line-beginning (&optional count)
  (el-line-bound (+ (el-current-line) (1- (or count 1))) nil))
(defun el-line-end (&optional count)
  (el-line-bound (+ (el-current-line) (1- (or count 1))) t))

(defun el-line-beginning-position (&optional count)
  (el-constrain-to-field (el-line-beginning count) (el-point) (/= (or count 1) 1) t))
(defun el-line-end-position (&optional count)
  (el-constrain-to-field (el-line-end count) (el-point) nil t))

(defun el-forward-line (&optional count)
  (let* ((line (+ (or count 1) (el-current-line)))
         (first (el-first-accessible-line)) (last (el-last-accessible-line))
         (old (el-point)))
    (el-goto (el-line-bound line nil))
    (cond ((< line first) (- line first))
          ((> line last)
           (- line last (if (and (< old (el-point)) (< (el-line-bound last nil) (el-point))) 1 0)))
          (t 0))))

(defun el-vertical-motion (count)
  (let* ((current (el-current-line))
         (goal (or (el-buffer-goal *el-buffer*) (- (el-point) (el-line-bound current nil))))
         (line (max (el-first-accessible-line) (min (+ current count) (el-last-accessible-line)))))
    (el-end-scroll)
    (setf (el-buffer-point *el-buffer*) (min (+ goal (el-line-bound line nil)) (el-line-bound line t))
          (el-buffer-goal *el-buffer*) goal))
  nil)

;; The host retains the selected window's displayed strings. Keep just
;; the geometry and damage in the VM. Text is shared by indirect buffers.
(defstruct el-view text buffer top left columns count clips remapping filters first-dirty last-dirty)
(defvar *el-view* nil)
(defun el-reset-viewport () (setq *el-view* nil))
(def-el "set-buffer-redisplay" (symbol newval op where)
  (declare (ignore symbol newval op where))
  (el-reset-viewport))

(defun el-damage (text line previous-last)
  (when (and *el-view* (eq text (el-view-text *el-view*)))
    ;; Inserting or removing a newline changes the indices of every
    ;; following line. Ordinary typing invalidates just one slice.
    (let ((last (if (= previous-last (el-last-line text)) line
                    (max previous-last (el-last-line text)))))
      (setf (el-view-first-dirty *el-view*) (min line (or (el-view-first-dirty *el-view*) line))
            (el-view-last-dirty *el-view*) (max last (or (el-view-last-dirty *el-view*) last))))))

(defun el-visible-line (text n left columns)
  (when (el-buffer-restriction *el-buffer*)
    (let ((start (+ left (el-line-bound n nil))) (end (el-line-bound n t)))
      (return-from el-visible-line
        (el-buffer-substring (min start end) (if columns (min end (+ start columns)) end)))))
  (let* ((start (el-line-offset text n))
         (last (= n (el-last-line text)))
         (end (if last (el-text-size text) (1- (el-line-offset text (1+ n)))))
         (from (+ start left)))
    (if (>= from end) ""
        (el-text-slice text
                       (if (zerop left) (el-line-offset text n t) (el-byte-offset text from))
                       (cond ((and columns (< (+ from columns) end))
                              (el-byte-offset text (+ from columns)))
                             (last (el-text-bytes text))
                             (t (1- (el-line-offset text (1+ n) t))))))))

(defun el-repaint-interval (old top bottom)
  ;; Half-open logical line numbers. Coalesce newly revealed lines and
  ;; edits into one interval. No viewport scan for point-only changes.
  (if (null old) (values top bottom)
      (let* ((start (el-view-top old)) (end (+ start (el-view-count old)))
             (first bottom) (last top))
        (when (< top start)
          (setq first top last (min bottom start)))
        (when (> bottom end)
          (setq first (min first (max top end)) last bottom))
        (when (and (el-view-first-dirty old) (< (el-view-first-dirty old) bottom)
                   (<= top (el-view-last-dirty old)))
          (setq first (min first (max top (el-view-first-dirty old)))
                last (max last (min bottom (1+ (el-view-last-dirty old))))))
        (values (min first last) last))))

(defun el-scroll-margin (height)
  (let ((margin (el-value (el-intern "scroll-margin"))))
    (if (and (integerp margin) (plusp margin))
        (let ((ratio (el-value (el-intern "maximum-scroll-margin"))))
          (min margin (floor (1- height) 2)
               (floor (* height (if (and (floatp ratio) (<= 0 ratio 0.5d0)) ratio 0.25d0)))))
        0)))

(defun el-viewport-top (line height last previous)
  (let* ((first (el-first-accessible-line)) (margin (el-scroll-margin height))
         (top (max first previous))
         (upper (- line margin)) (lower (- (+ line margin 1) height)))
    ;; An explicit scroll may place the final line at the top of the window.
    (if (<= lower top upper) top
        (let* ((step (el-value (el-intern "scroll-step")))
               (limit (el-value (el-intern "scroll-conservatively")))
               (nearest (max lower (min top upper)))
               (center (- line (floor height 2)))
               (next (cond ((and (integerp limit) (plusp limit))
                            (if (or (> limit 100) (<= (abs (- top nearest)) limit)) nearest center))
                           ((and (zerop margin) (integerp step) (plusp step))
                            (let ((moved (+ top (if (< line top) (- step) step))))
                              (if (<= lower moved upper) moved center)))
                           (t nearest))))
          (max first (- (1+ line) height) (min next (- (1+ last) height)))))))

(defun el-line-clip (line left)
  ;; The host needs the original column of the first supplied character
  ;; to expand tabs and clip partial glyphs. Lisp offsets count characters.
  (when (plusp left)
    (let ((start (el-line-bound line nil)))
      (multiple-value-bind (column pos tab before) (el-scan-column (el-line-bound line t) left line)
        (declare (ignore tab))
        (if (> column left)
            (list (- pos start 1) before left)
            (list (- pos start) column left))))))

(defun el-clip-offset (clips row)
  (or (and clips (<= 0 row) (< row (length clips)) (first (aref clips row))) 0))

(defun el-viewport (height &optional columns prepare horizontal other start)
  ;; With COLUMNS, return a contiguous patch, its screen offset and
  ;; the new visible count. Without it return complete logical lines.
  (unless (and (integerp height) (plusp height)) (el-error "Invalid viewport height ~A" height))
  (unless (or (null columns) (and (integerp columns) (plusp columns)))
    (el-error "Invalid viewport width ~A" columns))
  (let* ((text (el-current-text)) (line (el-current-line)) (last (el-last-accessible-line))
         (column (- (el-point) (el-line-bound line nil)))
         (remapping (el-value (el-intern "face-remapping-alist")))
         (filters (el-value (el-intern "face-filters-always-match")))
         (view (and *el-view* (eq *el-buffer* (el-view-buffer *el-view*))
                    (eq text (el-view-text *el-view*)) *el-view*))
         (old (and columns view (eql columns (el-view-columns view))
                   (eq remapping (el-view-remapping view))
                   (eq filters (el-view-filters view)) view))
         ;; A window's marker follows edits independently of other windows
         ;; on the same buffer. A bare viewport uses its last displayed row.
         (position (and start (el-marker-position start)))
         (previous (cond (start (el-line-index text (1- position)))
                         (view (el-view-top view)) (t 0)))
         (top (el-viewport-top line height last previous))
         (origin (if old (el-view-left old) 0))
         (left (or horizontal (if (and columns (not (<= origin column (1- (+ origin columns)))))
                                  (max 0 (- column (floor columns 2))) origin)))
         (count (min height (- (1+ last) top)))
         (clips (and horizontal (or (plusp left) other) (make-array count :initial-element nil))))
    ;; Fontification can inspect window-start. Preserve an explicit offset
    ;; within the first row while it remains visible.
    (when (and start (or (/= top previous) (not (<= (el-point-min) position (el-point-max)))))
      (el-set-marker start (el-line-bound top nil)))
    ;; Fontification can change properties beyond the edited line. Include
    ;; all of that damage in this patch, even when the characters match.
    (when (and prepare (or (null old) (el-view-first-dirty old)
                           (/= top (el-view-top old)) (/= count (el-view-count old))))
      (funcall prepare (el-line-bound top nil) (el-line-bound (+ top count) nil))
      (unless (eq old *el-view*) (setq old nil)))
    (when clips
      (dotimes (i count)
        (let ((n (+ top i)))
          (setf (aref clips i) (el-line-clip n (if (and other (/= line n)) other left))))))
    (multiple-value-bind (first end)
        (el-repaint-interval (and old (= left (el-view-left old))
                                  (or (not (or clips (el-view-clips old)))
                                      (and (= top (el-view-top old)) (equalp clips (el-view-clips old))))
                                  old) top (+ top count))
      (let ((patch (make-array (- end first))))
        (loop for n from first below end
              for start = (if clips (el-clip-offset clips (- n top)) left)
              do (setf (aref patch (- n first)) (el-visible-line text n start columns)))
        (setq *el-view* (make-el-view :text text :buffer *el-buffer* :top top :left left
                                     :remapping remapping :filters filters
                                     :columns columns :count count :clips clips))
        (let* ((row (- line top)) (start (if clips (el-clip-offset clips row) left)))
          (values patch row (- column start) (1+ line) start top (- first top) count clips))))))

(el-primitives
 ("markerp" (object) el-marker-p)
 ("marker-last-position" (marker) el-marker-last-position)
 ("make-marker" () make-el-marker)
 ("copy-marker" (&optional marker-or-integer insertion-type) el-copy-marker)
 ("set-marker" (marker position &optional buffer) el-set-marker)
 ("move-marker" (marker position &optional buffer) el-set-marker)
 ("set-mark" (position) el-set-mark)
 ("goto-char" (position) el-goto)
 ("forward-line" (&optional count) el-forward-line)
 ("line-beginning-position" (&optional count) el-line-beginning-position)
 ("line-end-position" (&optional count) el-line-end-position)
 ("pos-bol" (&optional count) el-line-beginning)
 ("pos-eol" (&optional count) el-line-end))
(def-el "point-marker" () (el-copy-marker (el-point)))
(def-el "point-min-marker" () (el-copy-marker (el-point-min)))
(def-el "point-max-marker" () (el-copy-marker (el-point-max)))
(def-el "integer-or-marker-p" (value) (or (integerp value) (el-marker-p value)))
(def-el "number-or-marker-p" (value) (or (numberp value) (el-marker-p value)))
(def-el "car-less-than-car" (a b)
  (< (el-number-or-marker (car a)) (el-number-or-marker (car b))))

(def-el "marker-position" (marker) (el-marker-position (el-check-marker marker)))
(def-el "marker-buffer" (marker) (el-marker-buffer (el-check-marker marker)))
(def-el "marker-insertion-type" (marker) (el-marker-advance (el-check-marker marker)))
(def-el "set-marker-insertion-type" (marker type)
  (setf (el-marker-advance (el-check-marker marker)) (not (null type))) type)
(def-el "mark-marker" () (el-buffer-mark *el-buffer*))
(def-el "mark" (&optional force) (el-mark force))
(def-el "set-mark-command" (arg) (declare (ignore arg)) (el-set-mark (el-point)))
(def-el "region-beginning" () (min (el-region-mark) (el-point)))
(def-el "region-end" () (max (el-region-mark) (el-point)))
(def-el "position-bytes" (position)
  (let ((pos (el-position position)))
    (when (<= 1 pos (1+ (el-text-size (el-current-text))))
      (if (el-value (el-intern "enable-multibyte-characters"))
          (1+ (el-byte-offset (el-current-text) (1- pos))) pos))))
(def-el "byte-to-position" (byte-position)
  (let* ((text (el-current-text))
         (multi (el-value (el-intern "enable-multibyte-characters"))))
    (when (<= 1 byte-position (1+ (if multi (el-text-bytes text) (el-text-size text))))
      (if multi (1+ (el-char-offset text (1- byte-position))) byte-position))))
(def-el "char-after" (&optional position) (el-char-at (el-position (or position (el-point)))))
(def-el "char-before" (&optional position) (el-char-at (1- (el-position (or position (el-point))))))
(def-el "get-byte" (&optional position string)
  ;; GNU character.c checks explicit positions against the accessible
  ;; bounds. With no position it reads at point (even at a narrowed end)
  ;; or at the start of STRING, with a zero byte at the physical end.
  (multiple-value-bind (code unibyte)
      (if string
          (let ((data (el-check-string string)))
            (when position
              (unless (and (typep position 'fixnum) (>= position 0))
                (el-wrong-type "wholenump" position))
              (when (>= position (length data))
                (el-signal "args-out-of-range" (list string position))))
            (values (if (zerop (length data)) 0 (el-string-code data (or position 0)))
                    (el-byte-string-p data)))
          (let ((pos (el-position (or position (el-point)))) (text (el-current-text)))
            (when (and position (or (< pos (el-point-min)) (>= pos (el-point-max))))
              (el-signal "args-out-of-range" (list position (el-point-min) (el-point-max))))
            (values (if (> pos (el-text-size text)) 0 (el-text-code text (1- pos)))
                    (not (el-value (el-intern "enable-multibyte-characters"))))))
    (or (el-character-octet code unibyte)
        (el-error "Not an ASCII nor an 8-bit character: ~D" code))))
(def-el "following-char" () (or (el-char-at (el-point)) 0))
(def-el "preceding-char" () (or (el-char-at (1- (el-point))) 0))
(def-el "bobp" () (= (el-point-min) (el-point)))
(def-el "eobp" () (= (el-point) (el-point-max)))
(def-el "bolp" () (= (el-point) (el-line-beginning)))
(def-el "eolp" () (= (el-point) (el-line-end)))
(def-el "forward-char" (&optional count) (el-move-char (or count 1)))
(def-el "backward-char" (&optional count) (el-move-char (- (or count 1))))
(def-el "beginning-of-line" (&optional count) (el-goto (el-line-beginning-position count)) nil)
(def-el "end-of-line" (&optional count) (el-goto (el-line-end-position count)) nil)
(def-el "move-beginning-of-line" (arg) (el-goto (el-line-beginning-position arg)) nil)
(def-el "move-end-of-line" (arg) (el-goto (el-line-end-position arg)) nil)
(def-el "next-line" (&optional arg try-vscroll)
  (declare (ignore try-vscroll)) (el-vertical-motion (or arg 1)))
(def-el "previous-line" (&optional arg try-vscroll)
  (declare (ignore try-vscroll)) (el-vertical-motion (- (or arg 1))))
(def-el "beginning-of-buffer" (&optional n)
  (el-set-mark (el-point))
  (el-goto (+ (el-point-min) (floor (* (or n 0) (- (el-point-max) (el-point-min))) 10))) nil)
(def-el "end-of-buffer" (&optional n)
  (el-set-mark (el-point))
  (el-goto (- (el-point-max) (floor (* (or n 0) (- (el-point-max) (el-point-min))) 10))) nil)
(def-el "buffer-line-statistics" (&optional buffer)
  ;; fns.c counts bytes of whole lines irrespective of narrowing. Walk
  ;; the line index across the gap, excluding the terminating LF. A
  ;; unibyte buffer has one logical byte per character.
  (let* ((b (cond ((null buffer) *el-buffer*)
                  ((el-buffer-p buffer) (el-live-buffer buffer))
                  ((el-string-p buffer) (or (el-get-buffer buffer)
                                            (el-error "No buffer named ~A" (el-string buffer))))
                  (t (el-wrong-type "stringp" buffer))))
         (text (el-buffer-text b))
         (multi (gethash (el-intern "enable-multibyte-characters") (el-buffer-locals b)))
         (size (if multi (el-text-bytes text) (el-text-size text)))
         (last (el-last-line text)) (previous 0) (longest 0))
    (loop for i from 1 to last for next = (el-line-offset text i multi) do
      (setq longest (max longest (1- (- next previous))) previous next))
    (let ((lines (if (< previous size) (1+ last) last)))
      (list lines (max longest (- size previous))
            (if (zerop lines) 0d0 (/ (float (- size last) 1d0) lines))))))

(def-el "line-number-at-pos" (&optional pos absolute)
  (unless (or (null pos) (el-marker-p pos) (typep pos 'fixnum)) (el-wrong-type "fixnump" pos))
  (let* ((pos (el-position (or pos (el-point)))) (end (1+ (el-text-size (el-current-text)))))
    (unless (<= 1 pos end) (el-signal "args-out-of-range" (list pos 1 end)))
    (if absolute (1+ (el-line-index (el-current-text) (1- pos)))
        (- (1+ (el-line-index (el-current-text) (1- (el-clip-position pos))))
           (el-first-accessible-line)))))

;; The current restriction belongs to the buffer, including when several
;; buffers share the same text. NIL covers the whole text as it changes.
(defun el-set-restriction (buffer start end)
  (unless (and (= start (el-point-min buffer)) (= end (el-point-max buffer)))
    (setf (el-buffer-restriction buffer)
          (unless (and (= start 1) (= end (1+ (el-text-size (el-buffer-text buffer)))))
            (cons start end))
          (el-buffer-point buffer) (max start (min end (el-buffer-point buffer)))
          (el-buffer-goal buffer) nil)
    (el-reset-viewport))
  nil)

;; Labeled limits belong to this buffer, independently of indirect
;; buffers sharing its text.  The bottom entry holds the user narrowing.
;; Both markers stay before text inserted at their position (editfns.c).
(defun el-label-bounds (label start end)
  (list label (el-copy-marker start) (el-copy-marker end)))

(defun el-label-limits (entry)
  ;; A transposition can reverse the order of two markers.
  (let ((a (el-position (second entry))) (b (el-position (third entry))))
    (values (min a b) (max a b))))

(defun el-pop-label (buffer)
  (let ((entry (pop (el-buffer-labeled-restrictions buffer))))
    (el-set-marker (second entry) nil)
    (el-set-marker (third entry) nil)))

(defun el-clear-labels (&optional (buffer *el-buffer*))
  (loop while (el-buffer-labeled-restrictions buffer) do (el-pop-label buffer)))

(defun el-anchor-labels (buffer stack)
  ;; Labels are scoped to a buffer, even if its text was swapped. Reattach
  ;; their private markers, clipping to the bounds of the new text.
  (dolist (entry stack)
    (dolist (marker (cdr entry))
      (unless (eq buffer (el-marker-buffer marker))
        (el-set-marker marker (el-marker-last-position marker) buffer)))))

(defun el-widen (&optional (buffer *el-buffer*))
  (let ((entry (car (el-buffer-labeled-restrictions buffer))))
    (if entry
        (multiple-value-bind (low high) (el-label-limits entry)
          (el-set-restriction buffer low high)
          (unless (first entry) (el-pop-label buffer)))
        (el-set-restriction buffer 1 (1+ (el-text-size (el-buffer-text buffer))))))
  nil)

(defun el-narrow-to-region (start end)
  ;; Check absolute bounds before clipping to the innermost label.
  (let ((a (el-position start)) (b (el-position end)))
    (when (> a b) (rotatef a b))
    (unless (<= 1 a b (1+ (el-text-size (el-current-text))))
      (el-signal "args-out-of-range" (list start end)))
    (let ((entry (car (el-buffer-labeled-restrictions *el-buffer*))))
      (when entry
        (multiple-value-bind (low high) (el-label-limits entry)
          (setq a (max low (min high a)) b (max low (min high b))))))
    (el-set-restriction *el-buffer* a b)))

(el-primitives ("widen" () el-widen)
               ("narrow-to-region" (start end) el-narrow-to-region))

(def-el "internal--labeled-narrow-to-region" (start end label)
  (let ((low (el-point-min)) (high (el-point-max)))
    (el-narrow-to-region start end)
    (when label
      (unless (el-buffer-labeled-restrictions *el-buffer*)
        (push (el-label-bounds nil low high) (el-buffer-labeled-restrictions *el-buffer*)))
      (push (el-label-bounds label (el-point-min) (el-point-max))
            (el-buffer-labeled-restrictions *el-buffer*))))
  nil)

(def-el "internal--labeled-widen" (label)
  (when (and label (el-eq label (caar (el-buffer-labeled-restrictions *el-buffer*))))
    (el-pop-label *el-buffer*))
  (el-widen))

(def-el "buffer-narrowed-p" () (not (null (el-buffer-restriction *el-buffer*))))

;; Save independent markers so that popping a label can detach its
;; markers while the saved bounds still track edits.  Only the ordinary
;; narrowing advances over insertions at its end.
(defstruct el-saved-restriction buffer bounds labels)
(def-el "mirimacs--save-restriction" ()
  (let ((stack (el-buffer-labeled-restrictions *el-buffer*))
        (bounds (el-buffer-restriction *el-buffer*)))
    (if (or stack bounds)
        (make-el-saved-restriction
         :buffer *el-buffer*
         :bounds (when bounds (cons (el-copy-marker (car bounds)) (el-copy-marker (cdr bounds) t)))
         :labels (loop for (label start end) in stack collect (el-label-bounds label start end)))
        *el-buffer*)))

(def-el "mirimacs--restore-restriction" (saved)
  (let* ((snapshot (and (el-saved-restriction-p saved) saved))
         (buffer (if snapshot (el-saved-restriction-buffer snapshot) (el-check-buffer saved)))
         (bounds (when snapshot (el-saved-restriction-bounds snapshot)))
         (stack (when snapshot (el-saved-restriction-labels snapshot))))
    ;; An existing narrowing follows its markers across buffer-swap-text.
    ;; An originally wide buffer was saved by identity instead.
    (when (el-buffer-name buffer) (el-clear-labels buffer))
    (if bounds
        (let ((owner (el-marker-buffer (car bounds))))
          (when owner
            (let ((a (el-position (car bounds))) (b (el-position (cdr bounds))))
              (el-set-restriction owner (min a b) (max a b)))
            (el-set-marker (car bounds) nil)
            (el-set-marker (cdr bounds) nil)))
        (when (el-buffer-name buffer) (el-widen buffer)))
    (el-anchor-labels buffer stack)
    (when (el-buffer-name buffer) (setf (el-buffer-labeled-restrictions buffer) stack)))
  nil)

(defun el-restore-excursion (saved)
  (let ((buffer (if (el-marker-p saved) (el-marker-buffer saved) (el-check-buffer saved))))
    (when (and buffer (el-buffer-name buffer))
      (el-set-buffer buffer)
      (when (el-marker-p saved) (el-goto saved) (el-set-marker saved nil)))))

(def-el "mirimacs--restore-excursion" (saved)
  (el-restore-excursion saved))

(defun el-swap-excursion (saved)
  ;; A debugger can move point while the body is suspended. Keep a live
  ;; marker for the suspended position until we resume, even on an error.
  (prog1 (if (el-marker-p saved) (el-copy-marker (el-point)) *el-buffer*)
    (el-restore-excursion saved)))

(defun el-call-with-excursion (operator thunk)
  (if (eq operator :save-restriction)
      (let ((saved (el-funcall (el-intern-literal "mirimacs--save-restriction"))))
        (unwind-protect (funcall thunk)
          (el-funcall (el-intern-literal "mirimacs--restore-restriction") saved)))
      (let ((saved (cons #'el-swap-excursion
                         (if (eq operator :save-excursion) (el-copy-marker (el-point)) *el-buffer*)))
            (owner (el-frame-state *el-frames*)))
        (when owner (push saved (el-live-frame-saves owner)))
        (unwind-protect (funcall thunk)
          (when owner (pop (el-live-frame-saves owner)))
          (el-restore-excursion (cdr saved))))))

;; Keep the save state out of guest locals and escaping closures.
(defun el-lower-excursion (operator body environment)
  (el-hir-call 'el-call-with-excursion (el-hir-constant operator)
               (el-hir-closure nil nil (lambda () (el-body body environment)))))

(dolist (op '(:save-current-buffer :save-excursion :save-restriction))
  (el-register-special op 0 #'el-lower-excursion))

;;; Text modification
(defvar *el-search-cache* (js:make-weak-hash-table :test 'eq :weakness :key :size 1))

(defun el-buffer-reset (string &optional file)
  ;; For a fresh visit, start with a clean buffer and no undo records.
  ;; Visiting an empty file in a new buffer changes no characters.
  (let* ((old (el-current-text))
         (changed (or (plusp (el-text-size old)) (plusp (length string))))
         (tick (+ (el-text-tick old) (if changed 1 0)))
         (text (make-el-text :tick tick :chars-tick (if changed tick (el-text-chars-tick old)))))
    (el-text-insert text 0 string)
    ;; A byte vector here is the private unibyte input for Mule's
    ;; coding probe. Seed its search slice before publishing the gap.
    (when (el-byte-string-p string)
      (setf (gethash text *el-search-cache*) (list (el-text-chars-tick text) 0 string)))
    (when (and *el-view* (eq old (el-view-text *el-view*))) (el-reset-viewport))
    (setf (el-text-buffers text) (el-text-buffers old)
          (el-text-markers text) (el-text-markers old)
          (el-text-overlay-markers text) (el-text-overlay-markers old))
    (el-do-text-markers (m text) (setf (el-marker-position m) 1))
    (dolist (buffer (el-text-buffers text))
      (setf (el-buffer-text buffer) text (el-buffer-point buffer) 1
            (el-buffer-restriction buffer) nil
            (el-buffer-last-window-start buffer) 1 (el-buffer-goal buffer) nil
            (el-buffer-auto-save-tick buffer) nil
            (el-buffer-pending-undo buffer) nil
            (gethash (el-intern "buffer-undo-list") (el-buffer-locals buffer)) nil))
    ;; An indirect buffer's mark can point into its base. Switch all
    ;; owners before unlinking marks from their shared text.
    (dolist (buffer (el-text-buffers text))
      (el-set-marker (el-buffer-mark buffer) nil))
    (setf (el-buffer-file *el-buffer*) file))
  nil)

;; Keep one decoded slice per text so a line-by-line search can visit
;; another buffer without copying the remaining text on every return.
;; Indirect buffers share the weak key and character tick, but have
;; independent narrowing. The entire slice must still be accessible.
;; LOW and HIGH bound consumption in zero-based characters. Assertions
;; can inspect one neighbor on either side, even at a zero-width match.
(defun el-search-buffer-string (low high)
  (let* ((text (el-current-text)) (tick (el-text-chars-tick text))
         (first (1- (el-point-min))) (last (1- (el-point-max)))
         (base (max first (1- low))) (end (min last (1+ high)))
         (slice (gethash text *el-search-cache*)))
    (if (and slice (eql tick (first slice))
             (<= first (second slice) base) (<= end (+ (second slice) (length (third slice))) last))
        (values (third slice) (second slice))
        (let* ((body (el-text-slice text (el-byte-offset text base) (el-byte-offset text end) t))
               (string (el-buffer-output body *el-buffer* t)))
          (setf (gethash text *el-search-cache*) (list tick base string))
          (values string base)))))

(defun el-region-bounds (start end &optional (buffer *el-buffer*))
  (let ((a (el-position start)) (b (el-position end)))
    (when (> a b) (rotatef a b))
    (unless (<= (el-point-min buffer) a b (el-point-max buffer))
      (el-signal "args-out-of-range" (list buffer start end)))
    (values a b)))

(defun el-buffer-substring (start end &optional (buffer *el-buffer*) guest)
  (multiple-value-bind (a b) (el-region-bounds start end buffer)
    (let ((text (el-buffer-text buffer)))
      (el-text-slice text (el-byte-offset text (1- a)) (el-byte-offset text (1- b)) guest))))

(defun el-buffer-input (string)
  (setq string (el-check-string string))
  (cond ((not (el-value (el-intern-literal "enable-multibyte-characters")))
         ;; insdel.c:copy_text keeps the low byte of each character.
         (map 'string (lambda (c) (code-char (logand (if (characterp c) (char-code c) c) 255)))
              string))
        ((el-byte-string-p string) (el-to-multibyte string))
        (t string)))

(defun el-buffer-output (string buffer &optional private)
  (if (gethash (el-intern-literal "enable-multibyte-characters") (el-buffer-locals buffer))
      ;; Even an empty or ASCII-only slice retains the buffer's
      ;; representation when concatenated with raw bytes. Only the
      ;; private search and reader cache can keep ASCII as a CL string.
      (if private string (el-to-multibyte string))
      (map '(vector (unsigned-byte 8))
           (lambda (c) (logand (if (characterp c) (char-code c) c) 255))
           string)))

(defun el-output-slice (buffer text start end count &optional tick)
  ;; Even raw high bytes occupy two bytes in the gap store. Equal byte
  ;; and character counts prove the entire span is ASCII in either mode.
  (let* ((size (- end start)) (ascii (= count size))
         (data (el-text-data text)) (gap (el-text-byte-gap text)) (skip (el-space-at-gap text)))
    ;; Deletion excludes interrupts and can decode directly from the gap.
    (when (and (not tick) (not ascii))
      (return-from el-output-slice (el-buffer-output (el-text-slice text start end t) buffer)))
    (when (and tick (or (not (eq text (el-buffer-text buffer))) (/= tick (el-text-tick text))))
      (return-from el-output-slice nil))
    (let* ((wide (and ascii (gethash (el-intern-literal "enable-multibyte-characters")
                                     (el-buffer-locals buffer))))
           (out (make-array size :element-type (if wide '(unsigned-byte 32) '(unsigned-byte 8)))))
      (when (< start gap)
        (replace out data :start2 start :end2 (min end gap)))
      (when (> end gap)
        (let ((right (max start gap)))
          (replace out data :start1 (- right start) :start2 (+ right skip) :end2 (+ end skip))))
      ;; An interleaved edit could split a multibyte character. Decode
      ;; only after verifying the private copy belongs to one revision.
      (cond (ascii out)
            ((= tick (el-text-tick text))
             (el-buffer-output (el-decode-gap-part out 0 size t) buffer))))))

(defun el-buffer-slice (buffer properties &optional (start nil region) end)
  ;; Keep large reads interruptible. An edit through any indirect buffer
  ;; invalidates both byte offsets. Retry from the original positions.
  ;; Switching an ASCII buffer's representation need not change its tick.
  (loop
    (let* ((text (el-buffer-text buffer)) (tick (el-text-tick text)))
      (multiple-value-bind (a b)
          (if region (el-region-bounds start end buffer) (values 1 (1+ (el-text-size text))))
        (let ((out (el-output-slice buffer text (el-byte-offset text (1- a))
                                    (el-byte-offset text (1- b)) (- b a) tick)))
          (when (and out (= tick (el-text-tick text)))
            (when (and properties (el-text-properties text))
              (el-copy-buffer-properties text a b out))
            (when (and (eq text (el-buffer-text buffer))
                       (eq (el-byte-string-p out)
                           (not (gethash (el-intern-literal "enable-multibyte-characters")
                                         (el-buffer-locals buffer))))
                       (or (not region) (<= (el-point-min buffer) a b (el-point-max buffer)))
                       (= tick (el-text-tick text)))
              (return out))))))))

(defun el-buffer-string ()
  ;; File export always uses the complete text, even when narrowed.
  (el-buffer-slice *el-buffer* nil))

(defun el-buffer-value (start end &optional (buffer *el-buffer*))
  (el-buffer-slice buffer nil start end))

(defun el-copy-buffer-substring (start end &optional (buffer *el-buffer*))
  (el-buffer-slice buffer t start end))

(defun el-comparison-span (name start end)
  (let ((buffer (cond ((null name) *el-buffer*)
                      ((el-buffer-p name) name)
                      ((el-string-p name)
                       (or (el-get-buffer name) (el-error "No buffer named ~A" (el-display-string name))))
                      (t (el-wrong-type "stringp" name)))))
    (unless (el-buffer-name buffer) (el-error "Selecting deleted buffer"))
    ;; A nil position means the accessible limit. A bounds error carries
    ;; just the two original position arguments.
    (let ((a (if start (el-position start) (el-point-min buffer)))
          (b (if end (el-position end) (el-point-max buffer)))
          (text (el-buffer-text buffer)))
      (when (> a b) (rotatef a b))
      (unless (<= (el-point-min buffer) a b (el-point-max buffer))
        (el-signal "args-out-of-range" (list start end)))
      (values text (el-byte-offset text (1- a)) (- b a)
              (not (gethash (el-intern "enable-multibyte-characters") (el-buffer-locals buffer)))))))

(def-el "compare-buffer-substrings" (buffer1 start1 end1 buffer2 start2 end2)
  ;; Sort keys can span the gap. Walk both stores directly, reporting
  ;; the mismatch in characters and folding with the caller's table.
  (multiple-value-bind (left i m raw1) (el-comparison-span buffer1 start1 end1)
    (multiple-value-bind (right j n raw2) (el-comparison-span buffer2 start2 end2)
      (let ((cases (and (el-value (el-intern "case-fold-search")) (el-current-cases))))
        (flet ((canonical (code raw)
                 (when raw (setq code (logand code 255)))
                 (el-case-fold-code (if (and raw (>= code 128)) (+ code #x3fff00) code) cases)))
          (loop for index from 1 to (min m n) do
            (multiple-value-bind (c next-i) (el-scan-code left i nil)
              (multiple-value-bind (d next-j) (el-scan-code right j nil)
                (let ((a (canonical c raw1)) (b (canonical d raw2)))
                  (unless (= a b) (return (if (< a b) (- index) index))))
                (setq i next-i j next-j)))
            finally (return (cond ((= m n) 0) ((< m n) (- (1+ m))) (t (1+ n))))))))))

(defun el-check-writable (&optional position)
  (when (and (el-value (el-intern-literal "buffer-read-only"))
             (not (el-value (el-intern-literal "inhibit-read-only")))
             (not (el-get-text-property (or position (el-point)) (el-intern-literal "inhibit-read-only"))))
    (el-signal "buffer-read-only" (list *el-buffer*))))

(el-put (el-intern "text-read-only") (el-intern "error-conditions")
        (mapcar #'el-intern '("text-read-only" "buffer-read-only" "error")))

(defun el-read-only-sticky-p (plist sticky key)
  ;; A category can supply both the protection and its stickiness.
  (or (el-sticky-p plist sticky key)
      (and (not (el-plist-member plist key))
           (el-sticky-p plist sticky (el-intern-literal "category")))))

(defun el-check-text-change (start end)
  (el-check-writable start)
  (let ((runs (el-text-properties (el-current-text)))
        (inhibit (el-value (el-intern-literal "inhibit-read-only")))
        (key (el-intern-literal "read-only")))
    (when (and runs (listp inhibit))
      (el-list-length inhibit)
      (flet ((check (plist &optional edge)
               (el-check-property-list plist)
               (let ((value (el-lookup-char-property plist key)))
                 (when (and value (not (member value inhibit :test #'el-eq))
                            (case edge
                              (:front (el-read-only-sticky-p plist (el-intern-literal "front-sticky") key))
                              (:rear (not (el-read-only-sticky-p plist (el-intern-literal "rear-nonsticky") key)))
                              (otherwise (not (el-lookup-char-property plist (el-intern-literal "inhibit-read-only"))))))
                   (el-signal "text-read-only" (when (el-string-p value) (list value)))))))
        (if (= start end)
            ;; Both sides can independently forbid even plain insertion.
            (progn
              (when (< start (el-point-max)) (check (el-text-properties-at start) :front))
              (when (> start (el-point-min)) (check (el-text-properties-at (1- start)) :rear)))
            (el-map-property-runs
             runs start end
             (lambda (a b plist)
               (declare (ignore b))
               (check plist)
               (unless (= a start) (el-check-writable a)))))))))

(defun el-undo-list () (el-value (el-intern-literal "buffer-undo-list")))

(defun el-first-change-file ()
  (unless (el-buffer-modified *el-buffer*)
    (el-change-file *el-buffer*)))

;; GNU's combine-after-change-calls binds a special variable around
;; the edits and calls combine-after-change-execute on unwind.  Keep
;; the enclosing span in current coordinates, plus its net growth.
(defstruct el-change buffer start end delta)
(defvar *el-pending-change* nil)

(defun el-need-change-probe-p ()
  ;; Substitutions and property edits can be no-ops. In that case
  ;; avoid notifying hooks or scheduling a new undo boundary.
  (or (not (eq (el-undo-list) t))
      (and (not (el-value (el-intern-literal "inhibit-modification-hooks")))
           (or *el-pending-change* (el-first-change-file)
               (el-value (el-intern-literal "before-change-functions"))
               (el-text-overlay-markers (el-current-text))))))

(defun el-run-change-hook (sym &rest bounds)
  ;; As in insdel.c, disarm a hook that exits nonlocally. A later
  ;; edit must still be possible after a signal or a throw.
  (let ((completed nil))
    (unwind-protect
         (progn (apply #'el-funcall (el-intern-literal "run-hook-with-args") sym bounds)
                (setq completed t))
      (unless completed (el-set sym nil nil)))))

(defun el-before-change (start end &optional preserve)
  ;; simple.el tracks changed buffers and schedules the boundary timer
  ;; even when modification hooks are inhibited. Don't start a timer
  ;; during loadup, which installs simple.el before timer.el.
  (unless (or (eq (el-undo-list) t) (el-value (el-intern-literal "dump-mode")))
    (let ((changed (el-intern-literal "undo-auto--undoable-change")))
      (when (el-fboundp changed)
        (el-check-writable start)
        (el-funcall changed))))
  (let ((file (el-first-change-file)))
    (when (and file (not (el-value (el-intern-literal "inhibit-modification-hooks"))))
      (el-check-text-change start end)
      (editor-lock-file file)))
  (let* ((inhibit (el-intern-literal "inhibit-modification-hooks"))
         (sym (el-intern-literal "before-change-functions")) (normal (el-value sym))
         (size (- end start)) hooks flush)
    (when (and (not (el-value inhibit))
               (or (setq flush (and *el-pending-change*
                                    (or (not (eq *el-buffer* (el-change-buffer *el-pending-change*)))
                                        (not (el-combine-after-change-p)))))
                   normal (setq hooks (el-overlay-change-hooks start end))))
      ;; Check before calling user code, then check the live text at commit.
      (el-check-text-change start end)
      ;; Like signal_before_change in insdel.c, keep the caller's
      ;; deletion anchor separate from the bounds reported to hooks.
      ;; A nested deletion can put all three markers in the undo list.
      (let ((buffer *el-buffer*) anchor left right)
        (unwind-protect
             (progn
               (when preserve (setq anchor (el-copy-marker start)))
               (when (or flush normal)
                 (setq left (el-copy-marker start) right (el-copy-marker end)))
               ;; An overlay can make a later edit non-deferrable. Deliver
               ;; the previous span while its coordinates are still valid.
               (when flush
                 (el-flush-after-change)
                 (unless (el-buffer-name buffer) (el-error "Change hook killed its buffer"))
                 (setq start (el-position left) end (el-position right) normal (el-value sym)))
               (progv (list inhibit) (list (el-binding-value inhibit t))
                 (when normal
                   (el-run-change-hook sym start end)
                   (unless (el-buffer-name buffer) (el-error "Change hook killed its buffer"))
                   (unless (eq buffer *el-buffer*) (el-set-buffer buffer)))
                 ;; Either callback can change the region or its overlays.
                 (when left
                   (setq start (el-position left) end (el-position right)
                         hooks (el-overlay-change-hooks start end)))
                 (when hooks (el-run-overlay-change-hooks hooks start end)))
               (unless (el-buffer-name buffer) (el-error "Change hook killed its buffer"))
               (when anchor (setq start (el-position anchor))))
          (when right (el-set-marker right nil))
          (when left (el-set-marker left nil))
          (when anchor (el-set-marker anchor nil))
          (when (el-buffer-name buffer) (el-set-buffer buffer)))))
    ;; Pass the snapshot with this edit, so recursive edits and changes
    ;; in other buffers cannot replace its after-change callbacks.
    (values hooks start (min (el-point-max) (+ start size)))))

(defun el-notify-after-change (hooks start end old)
  (let ((inhibit (el-intern-literal "inhibit-modification-hooks"))
        (sym (el-intern-literal "after-change-functions")) (buffer *el-buffer*))
    (when (and (or hooks (el-value sym)) (not (el-value inhibit)))
      (unwind-protect
           (progv (list inhibit) (list (el-binding-value inhibit t))
             (when (el-value sym)
               (el-run-change-hook sym start end old))
             (when hooks
               (unless (eq buffer *el-buffer*) (el-set-buffer buffer))
               (el-run-overlay-change-hooks hooks start end old))
             (unless (el-buffer-name buffer) (el-error "Change hook killed its buffer")))
        (when (el-buffer-name buffer) (el-set-buffer buffer))))))

(defun el-defer-after-change (start end old)
  (let ((change *el-pending-change*) (delta (- end start old)))
    (if change
        ;; The old right edge shifts by DELTA for edits to its left.
        ;; An edit touching or beyond it supplies the new right edge.
        (miricl-threads:without-interrupts
          (setf (el-change-start change) (min start (el-change-start change))
                (el-change-end change) (max end (+ (el-change-end change) delta)))
          (incf (el-change-delta change) delta))
        (setq *el-pending-change*
              (make-el-change :buffer *el-buffer* :start start :end end :delta delta)))))

(defun el-flush-after-change ()
  (let* ((change *el-pending-change*) (buffer (el-change-buffer change)))
    ;; Detach the batch before calling Lisp, even if a hook throws.
    (setq *el-pending-change* nil)
    (when (el-buffer-name buffer)
      (el-with-thread-buffer (buffer)
        (let ((start (el-change-start change)) (end (el-change-end change)))
          (el-notify-after-change nil start end (- end start (el-change-delta change))))))))

(def-el "combine-after-change-execute" ()
  ;; In a nested call, the outer dynamic binding is still in effect.
  (when (and *el-pending-change* (not (el-value (el-intern-literal "combine-after-change-calls"))))
    (el-flush-after-change))
  nil)

(defun el-combine-after-change-p ()
  (and (el-value (el-intern-literal "combine-after-change-calls"))
       (not (find *el-buffer* (el-text-overlay-markers (el-current-text)) :key #'el-marker-buffer))
       ;; Like insdel.c, allow the local syntax cache invalidator when
       ;; it is the only before-change hook.
       (let* ((sym (el-intern-literal "before-change-functions")) (before (el-value sym)))
         (or (null before)
             (and (consp before) (eq t (car before)) (consp (cdr before))
                  (eq (cadr before) (el-intern-literal "syntax-ppss-flush-cache"))
                  (null (cddr before)) (null (let ((*el-locals* nil)) (el-value sym))))))))

(defun el-after-change (hooks start end old)
  (when (and (or hooks (el-value (el-intern-literal "after-change-functions")))
             (not (el-value (el-intern-literal "inhibit-modification-hooks"))))
    (cond ((and (not hooks) (el-combine-after-change-p))
           (el-defer-after-change start end old))
          (t (when *el-pending-change* (el-flush-after-change))
             (el-notify-after-change hooks start end old)))))

(defun el-relocated-position (pos start end added advance)
  (cond ((< pos start) pos)
        ((> pos end) (+ (- pos (- end start)) added))
        (advance (+ start added))
        (t start)))

(defun el-representation-offsets (text characters decode)
  ;; Record only positions that must survive this conversion. Advance
  ;; past a split byte sequence as in buffer.c:advance_to_char_boundary.
  (let ((positions (make-hash-table :test 'eql))
        (runs (el-text-properties text)))
    (el-do-text-markers (m text)
      (setf (gethash (el-marker-position m) positions) t))
    (dolist (b (el-text-buffers text))
      (setf (gethash (el-buffer-point b) positions) t)
      (let ((bounds (el-buffer-restriction b)))
        (when bounds (setf (gethash (car bounds) positions) t
                           (gethash (cdr bounds) positions) t))))
    (dotimes (i (el-run-count runs))
      (setf (gethash (el-run-info runs i) positions) t))
    ;; EL-MAP-PROPERTY-RUNS visits the unmarked prefix even when the
    ;; first stored property boundary comes later.
    (setf (gethash 1 positions) t
          (gethash (1+ (el-text-size text)) positions) t)
    (loop with pos = 1 and byte = 1
          for p in (sort (loop for k being the hash-keys of positions collect k) #'<) do
            (loop while (< (if decode byte pos) p) do
              (let ((code (el-string-code characters (1- pos))))
                ;; Each eight-bit character becomes a single byte.
                (incf byte (if (>= code #x3fff80) 1 (el-char-bytes code))))
              (incf pos))
            (setf (gethash p positions) (if decode pos byte)))
    positions))

(defun el-reinterpret-buffer (old flag)
  (let* ((input (el-buffer-string))
         (output (cond ((null flag) (el-as-unibyte input))
                       ((eq flag t) (el-as-multibyte input))
                       (t (el-to-multibyte input))))
         (offsets (el-representation-offsets old (if flag output input) flag))
         (new (make-el-text :markers (el-text-markers old) :overlay-markers (el-text-overlay-markers old)
                            :buffers (el-text-buffers old)
                            :modified (el-text-modified old) :clean-entry (el-text-clean-entry old))))
    ;; Prepare a new gap and property index before publishing any changes.
    (el-text-insert new 0 (if flag output (el-string output)))
    (flet ((relocate (pos) (gethash pos offsets)))
      (when (el-text-properties old)
        (let ((runs (make-el-runs)))
          (el-map-property-runs
           (el-text-properties old) 1 (1+ (el-text-size old))
           (lambda (a b plist)
             (el-check-property-list plist)
             (when (< (relocate a) (relocate b))
               (el-append-run (el-runs-left runs) (cons (relocate a) plist)))))
          (when (plusp (el-run-count runs)) (setf (el-text-properties new) runs))))
      ;; Only insertion/removal of the escapes for raw bytes changes the
      ;; underlying bytes, and hence the modification counters.
      (let* ((raw (if flag (- (el-text-bytes new) (el-text-size old))
                      (- (el-text-bytes old) (el-text-size new))))
             (tick (+ (el-text-tick old) raw)))
        (setf (el-text-tick new) tick
              (el-text-chars-tick new) (if (zerop raw) (el-text-chars-tick old) tick)))
      (el-do-text-markers (m old)
        (setf (el-marker-position m) (relocate (el-marker-position m))))
      (dolist (b (el-text-buffers old))
        (let ((bounds (el-buffer-restriction b)))
          (when bounds
            (setf (car bounds) (relocate (car bounds))
                  (cdr bounds) (relocate (cdr bounds)))))
        (setf (el-buffer-text b) new
              (el-buffer-point b) (relocate (el-buffer-point b))
              (el-buffer-goal b) nil)))))

(def-el "set-buffer-multibyte" (flag)
  (when (el-buffer-base *el-buffer*)
    (el-error "Cannot do ‘set-buffer-multibyte’ on an indirect buffer"))
  (miricl-threads:without-interrupts
    (let ((key (el-intern "enable-multibyte-characters")) (old (el-current-text)))
      (unless (eq (not flag) (not (el-value key)))
        (when (el-buffer-restriction *el-buffer*)
          (el-error "Changing multibyteness in a narrowed buffer"))
        (unless (= (el-text-size old) (el-text-bytes old))
          (el-reinterpret-buffer old flag))
        (dolist (b (el-text-buffers old))
          (setf (gethash key (el-buffer-locals b)) (not (null flag))))
        (remhash old *el-search-cache*)
        (el-reset-viewport)
        (let ((undo (el-undo-list)))
          (unless (eq undo t)
            (el-set (el-intern "buffer-undo-list")
                    (cons (list (el-intern "apply") (el-intern "set-buffer-multibyte") (not flag)) undo)
                    nil))))))
  flag)

(defun el-adopt-text (buffer)
  (let ((text (el-buffer-text buffer)) (*el-locals* (el-buffer-locals buffer)))
    ;; No indirect buffers remain. Adopt saved excursions, narrowing
    ;; bounds and both endpoints of each overlay.
    (setf (car (el-text-buffers text)) buffer
          (el-text-modified text) t
          (el-buffer-goal buffer) nil)
    (incf (el-text-tick text))
    (incf (el-text-chars-tick text))
    ;; A swapped-in text can have the same tick as our last auto-save.
    (when (el-buffer-auto-save-tick buffer)
      (setf (el-buffer-auto-save-tick buffer) (1- (el-text-tick text))))
    (el-do-text-markers (marker text) (setf (el-marker-buffer marker) buffer))
    (el-end-scroll)))

(def-el "buffer-swap-text" (buffer)
  (el-check-buffer buffer)
  (miricl-threads:without-interrupts
    (unless (el-buffer-name buffer) (el-error "Cannot swap a dead buffer’s text"))
    (when (or (el-buffer-base buffer) (el-buffer-base *el-buffer*))
      (el-error "Cannot swap indirect buffers’s text"))
    (when (or (cdr (el-text-buffers (el-buffer-text buffer)))
              (cdr (el-text-buffers (el-current-text))))
      (el-error "One of the buffers to swap has indirect buffers"))
    ;; Exchange the active values, including local LET bindings. Internal
    ;; changes bypass variable watchers and modification hooks.
    (let ((other (el-buffer-locals buffer)) (multi (el-intern "enable-multibyte-characters")))
      (dolist (name '("buffer-undo-list" "mark-active" "bidi-display-reordering"
                      "bidi-paragraph-direction" "bidi-paragraph-start-re" "bidi-paragraph-separate-re"))
        (let* ((sym (el-intern name)) (a (el-cell sym)) (b (let ((*el-locals* other)) (el-cell sym))))
          (unless (eq a b)
            (el-set sym b nil)
            (let ((*el-locals* other)) (el-set sym a nil)))))
      (rotatef (gethash multi *el-locals*) (gethash multi other)))
    (rotatef (el-buffer-text *el-buffer*) (el-buffer-text buffer))
    (rotatef (el-buffer-point *el-buffer*) (el-buffer-point buffer))
    (rotatef (el-buffer-mark *el-buffer*) (el-buffer-mark buffer))
    (rotatef (el-buffer-restriction *el-buffer*) (el-buffer-restriction buffer))
    (rotatef (el-buffer-pending-undo *el-buffer*) (el-buffer-pending-undo buffer))
    (el-adopt-text *el-buffer*)
    (el-adopt-text buffer)
    ;; Reattach buffer-specific markers after both chains are consistent.
    (el-anchor-labels *el-buffer* (el-buffer-labeled-restrictions *el-buffer*))
    (el-anchor-labels buffer (el-buffer-labeled-restrictions buffer))
    (dolist (win (editor-windows nil t))
      (let ((target (editor-window-buffer win)))
        (when (or (eq target *el-buffer*) (eq target buffer))
          (el-set-marker (el-window-point win) (el-point-min target) target)
          (el-set-marker (el-window-start win) (el-buffer-last-window-start target) target))))
    (el-reset-viewport))
  nil)

(defun el-first-change-record ()
  ;; An indirect buffer edits its base's text without visiting the file itself.
  (cons t (el-visited-file-modtime (or (el-buffer-base *el-buffer*) *el-buffer*))))

(defun el-remember-undo-point ()
  (setq *el-undo-buffer* *el-buffer* *el-undo-point* (el-point)))

(defun el-undo-boundary ()
  (let ((list (el-undo-list)))
    (unless (eq list t)
      (when (and (consp list) (car list))
        (el-set (el-intern-literal "buffer-undo-list") (cons nil list)))
      (el-remember-undo-point)))
  nil)

(defun el-edit (from to string before-markers inherit &optional extract)
  ;; A primitive operation inserts or deletes, never both. Before a
  ;; potentially reentrant hook remember the requested span, then use
  ;; the live text and the relocated start to commit.
  (when (and (= from to) (zerop (length string))) (return-from el-edit ""))
  ;; A thread signal may unwind this operation. Commit all text, index,
  ;; marker and undo changes together, keeping user callbacks outside.
  (multiple-value-bind (hooks start end) (el-before-change from to (not string))
    ;; An insertion follows point if a hook moved it.
    (when string (setq start (el-point) end start))
    (let ((deleted (miricl-threads:without-interrupts
                     (unless (<= (el-point-min) start end (el-point-max))
                       (el-signal "args-out-of-range" (list *el-buffer* from to)))
                     (el-check-text-change start end)
                     (el-commit-edit start end string before-markers inherit start extract))))
      (el-after-change hooks start (+ start (length string)) (- end start))
      deleted)))

(defun el-commit-edit (start end string before-markers inherit &optional (left start) extract)
  (let* ((added (length string))
         (text (el-current-text))
         (line (el-line-index text (1- start)))
         (last (el-last-line text))
         (point (el-point))
         (undo (el-undo-list))
         (record-point (and (not (eq undo t)) (not (el-value (el-intern-literal "undo-inhibit-record-point")))))
         affected-overlays
         (properties (or (el-text-properties text) (and string (el-string-runs string))))
         ;; A before-change hook can replace either neighbor. Compute
         ;; stickiness after validation and before mutating the text.
         (inherited (when properties
                      (el-check-property-edit text start end string)
                      (when inherit (el-inherited-properties left start))))
         deleted)
    ;; Before-change hooks can enable undo. Only extraction and the
    ;; live undo list need a copy of the deleted text and its properties.
    (if string
        (el-text-insert text (1- start) string)
        (setq deleted (el-text-delete text (1- start) (1- end)
                                      (when (or extract (not (eq undo t))) *el-buffer*))))
    (el-damage text line last)
    (when properties
      (when deleted (el-copy-buffer-properties text start end deleted))
      (el-relocate-properties text start end added string inherited))
    ;; Internal changes must not call Lisp watchers while point, markers
    ;; and the undo list still describe different versions of the text.
    (el-set (el-intern-literal "deactivate-mark") t nil)
    ;; undo.c:record_point uses the command's original point, once per
    ;; change group. Test for a boundary before adding the timestamp.
    (when record-point
      (let ((boundary (or (not (consp undo)) (null (car undo)))))
        (unless (el-text-modified text)
          (push (setf (el-text-clean-entry text) (el-first-change-record)) undo))
        (when (and boundary (eq *el-buffer* *el-undo-buffer*) (/= start *el-undo-point*))
          (push *el-undo-point* undo))))
    ;; Only markers in the closed interval need insertion types, overlay
    ;; handling or undo adjustments. Later markers shift by the same amount.
    (let* ((new-end (+ start added)) (delta (- new-end end)))
      (el-do-text-markers (m text)
        (let ((p (el-marker-position m)))
          (cond ((> p end) (setf (el-marker-position m) (+ p delta)))
                ((>= p start)
                 (let ((advance (el-marker-advance m)) (owner (el-marker-owner m)))
                   (cond (owner (push owner affected-overlays))
                         ((not (or (eq undo t) string))
                          (let ((adjustment (- (if advance end start) p)))
                            (unless (zerop adjustment) (push (cons m adjustment) undo)))))
                   (setf (el-marker-position m)
                         (if (or advance before-markers) new-end start))))))))
    ;; An evaporating overlay may detach both markers. Finish walking
    ;; the marker list and updating both endpoints first.
    (dolist (overlay affected-overlays) (el-overlay-relocated overlay string))
    (dolist (buffer (el-text-buffers text))
      (let ((bounds (el-buffer-restriction buffer))
            (advance (and before-markers (not (eq buffer *el-buffer*)))))
        (when bounds
          ;; Insertions at either edge extend the accessible text,
          ;; including insert-before-markers in the current buffer.
          (setf (car bounds) (el-relocated-position (car bounds) start end added advance)
                (cdr bounds) (el-relocated-position (cdr bounds) start end added t))
          (when (and (= 1 (car bounds)) (= (cdr bounds) (1+ (el-text-size text))))
            (setf (el-buffer-restriction buffer) nil))))
      (setf (el-buffer-point buffer)
            (el-relocated-position (el-buffer-point buffer) start end added
                                   (or before-markers (eq buffer *el-buffer*)))
            (el-buffer-goal buffer) nil))
    (unless (eq undo t)
      ;; Only an immediately preceding insertion can be extended.
      ;; An intervening boundary, point or first-change entry stops it.
      (let ((last (and (consp undo) (car undo))))
        (cond ((not string) (push (cons deleted (if (= point end) (- start) start)) undo))
              ((and (consp last) (typep (car last) 'fixnum) (eql (cdr last) start))
               (setf (cdr last) (+ start added)))
              (t (push (cons start (+ start added)) undo))))
      (el-set (el-intern-literal "buffer-undo-list") undo nil))
    (setf (el-text-chars-tick text) (incf (el-text-tick text))
          (el-text-modified text) t)
    deleted))

(defun el-insertion-text (string)
  (let ((text (el-buffer-input string)))
    (unless (eq string text) (el-store-string-runs text (el-string-runs string)))
    text))

(defun el-insert (string &optional before-markers inherit)
  (el-edit (el-point) (el-point) (el-insertion-text string) before-markers inherit)
  nil)

(defun el-insert-args (args before-markers &optional inherit)
  (dolist (item args)
    (el-insert (if (el-string-p item) item (el-character-string item)) before-markers inherit)))

(defun el-insert-char (character &optional count inherit)
  (let ((code (el-check-char-code character)) (n (or count 1)))
    (unless (typep n 'fixnum) (el-wrong-type "fixnump" n))
    (when (plusp n) (el-insert (el-repeated-character n code) nil inherit))))

(def-el "insert-byte" (byte count &optional inherit)
  (unless (typep byte 'fixnum) (el-wrong-type "fixnump" byte))
  (unless (<= 0 byte 255) (el-signal "args-out-of-range" (list byte 0 255)))
  ;; In multibyte buffers high bytes belong to the eight-bit charset.
  (el-insert-char (if (and (>= byte 128) (el-value (el-intern-literal "enable-multibyte-characters")))
                      (+ #x3fff00 byte) byte)
                  count inherit))

(defun el-overwrite-span (code count mode)
  ;; Return how many characters to replace and how many columns of
  ;; padding to leave. Textual overwrite preserves the next tab when
  ;; the new text ends inside it, and never overwrites a newline.
  (when (and mode (plusp count) (< (el-point) (el-point-max)))
    (when (eq mode (el-intern "overwrite-mode-binary"))
      (return-from el-overwrite-span (values count 0)))
    (unless (or (= code 10) (eql (el-char-at (el-point)) 10))
      (let ((width (editor-char-width code)))
        (when (plusp width)
          (let ((target (+ (editor-current-column) (* count width))))
            (multiple-value-bind (column end tab) (el-scan-column (el-point-max) target)
              (let ((removed (- (or tab end) (el-point))))
                (when (plusp removed)
                  (values removed (if tab 0 (max 0 (- column target)))))))))))))

(defun el-expand-before-insert (code)
  (when (and (el-value (el-intern-literal "abbrev-mode"))
             (> (el-point) (el-point-min)) (not (el-value (el-intern-literal "buffer-read-only"))))
    (let ((table (el-syntax-table)))
      (when (and (not (el-word-class code table))
                 (el-word-class (el-char-at (1- (el-point))) table))
        (let* ((sym (el-funcall (el-intern "expand-abbrev")))
               (hook (and sym (symbolp sym) (el-symbol-function sym))))
          (and hook (symbolp hook) (el-get hook (el-intern "no-self-insert"))))))))

(defun el-auto-fill (code)
  (when (el-value (el-intern-literal "auto-fill-function"))
    (let ((chars (el-value (el-intern-literal "auto-fill-chars"))))
      (when (if (el-char-table-p chars) (el-char-ref chars code) (member code '(10 32)))
        ;; The newline is already in the buffer when we fill the
        ;; previous line. The user's callback can also move point.
        (when (= code 10) (el-goto (1- (el-point))))
        (el-funcall (el-intern "internal-auto-fill"))
        (when (and (= code 10) (< (el-point) (el-point-max))) (el-goto (1+ (el-point))))))))

(defun el-self-insert (count &optional character)
  (unless (typep count 'fixnum) (el-wrong-type "fixnump" count))
  (if character (el-set (el-intern-literal "last-command-event") character)
      (setq character (el-value (el-intern-literal "last-command-event"))))
  (when (minusp count) (el-error "Negative repetition argument ~D" count))
  (unless (typep character '(integer 0 #x3fffff))
    (el-funcall (el-intern "ding"))
    (return-from el-self-insert nil))
  (let ((code (el-input-translation character
                                    (el-value (el-intern-literal "translation-table-for-input")))))
    (multiple-value-bind (removed padding)
        (el-overwrite-span code count (el-value (el-intern-literal "overwrite-mode")))
      (when (>= (+ count (or padding 0)) array-total-size-limit) (el-error "String overflow"))
      (when (el-expand-before-insert code) (return-from el-self-insert nil))
      (if removed
          (let ((text (el-repeated-character (+ count padding) code)))
            (when (plusp padding) (fill text (el-array-element text 32) :start count))
            (el-replace-region (el-point) (min (+ (el-point) removed) (el-point-max)) text t)
            (el-move-char count))
          (el-insert-char code count t)))
    (el-auto-fill code))
  (when (el-value (el-intern-literal "post-self-insert-hook"))
    (el-funcall (el-intern-literal "run-hooks") (el-intern-literal "post-self-insert-hook")))
  nil)

(defun el-delete-region (start end &optional extract)
  (multiple-value-bind (a b) (el-region-bounds start end)
    (el-edit a b nil nil nil extract)))

(defun el-base64-region (beg end decode url option)
  (multiple-value-bind (a b) (el-region-bounds beg end)
    (let* ((old-point (el-point))
           (input (el-buffer-value a b))
           ;; Conversion must succeed before the first buffer change.
           (result (if decode (el-base64-decode input url option)
                       (el-base64-encode input url option)))
           (size (length result)))
      (unless (= a b)
        ;; Like fns.c, insert first. Markers in the original text
        ;; collapse at the end of the new text when the old text goes.
        (el-check-text-change a b)
        (el-goto a)
        (el-insert result)
        (el-delete-region (+ a size) (+ b size))
        (el-goto (cond ((>= old-point b) (+ old-point size (- a b)))
                       ((> old-point a) a)
                       (t old-point))))
      size)))

(def-el "base64-encode-region" (beg end &optional no-line-break)
  (el-base64-region beg end nil nil no-line-break))
(def-el "base64url-encode-region" (beg end &optional no-pad)
  (el-base64-region beg end nil t no-pad))
(def-el "base64-decode-region" (beg end &optional base64url ignore-invalid)
  (el-base64-region beg end t base64url ignore-invalid))

;;; replace-region-contents
(defun el-replacement-source (source start end)
  ;; GNU Emacs still accepts a function of no arguments. Like
  ;; save-excursion and save-restriction, restore both on nonlocal exit.
  (when (el-function-p source)
    (let ((buffer *el-buffer*) (point (el-copy-marker (el-point)))
          (saved (el-funcall (el-intern "mirimacs--save-restriction"))))
      (unwind-protect
           (progn (el-set-restriction *el-buffer* start end)
                  (setq source (el-funcall source)))
        (el-funcall (el-intern "mirimacs--restore-restriction") saved)
        (el-funcall (el-intern "mirimacs--restore-excursion") point))
      (unless (eq buffer *el-buffer*) (el-error "Replacement function killed its buffer"))))
  (cond ((el-string-p source) (values source nil))
        ((el-buffer-p source)
         (el-live-buffer source)
         (values (el-copy-buffer-substring (el-point-min source) (el-point-max source) source) source))
        ((and (vectorp source) (not (bit-vector-p source)))
         (el-array-check source 2)
         (let ((buffer (el-live-buffer (el-check-buffer (aref source 0)))))
           (values (el-copy-buffer-substring (aref source 1) (aref source 2) buffer) buffer)))
        (t (el-signal "wrong-type-argument"
                      (list (mapcar #'el-intern '("or" "string" "buffer" "vector")) source)))))

;; Myers's bidirectional search, as in GNU Emacs lib/diffseq.h. Each
;; diagonal d = x - y + bias holds the furthest x reached from either
;; end. Both frontiers share their workspace across all subdivisions.
(defun el-replacement-split (old new x0 x1 y0 y1 forward backward limit deadline)
  (let* ((bias (- (1+ y1) x0))
         (high (+ 1 (- x1 x0) (- y1 y0)))
         (fl (+ 1 (- y1 y0))) (fh fl)
         (bl (+ 1 (- x1 x0))) (bh bl)
         (odd (oddp (- fl bl))))
    (setf (aref forward fl) x0 (aref backward bl) x1)
    (loop for cost from 1 do
      (when (and deadline (el-compare-time #'<= deadline nil)) (return nil))
      (if (> fl 1) (progn (decf fl) (setf (aref forward (1- fl)) -1)) (incf fl))
      (if (< fh high) (progn (incf fh) (setf (aref forward (1+ fh)) -1)) (decf fh))
      (loop for d from fh downto fl by 2
            for x = (max (1+ (aref forward (1- d))) (aref forward (1+ d)))
            for y = (- (+ x bias) d)
            do (loop while (and (< x x1) (< y y1) (= (el-string-code old x) (el-string-code new y)))
                     do (incf x) (incf y))
               (setf (aref forward d) x)
               (when (and odd (<= bl d bh) (<= (aref backward d) x))
                 (return-from el-replacement-split (values x y))))
      (if (> bl 1) (progn (decf bl) (setf (aref backward (1- bl)) (1+ x1))) (incf bl))
      (if (< bh high) (progn (incf bh) (setf (aref backward (1+ bh)) (1+ x1))) (decf bh))
      (loop for d from bh downto bl by 2
            for x = (min (aref backward (1- d)) (1- (aref backward (1+ d))))
            for y = (- (+ x bias) d)
            do (loop while (and (> x x0) (> y y0) (= (el-string-code old (1- x)) (el-string-code new (1- y))))
                     do (decf x) (decf y))
               (setf (aref backward d) x)
               (when (and (not odd) (<= fl d fh) (<= x (aref forward d)))
                 (return-from el-replacement-split (values x y))))
      ;; At MAX-COSTS use the furthest forward diagonal as a heuristic.
      (when (>= cost limit)
        (let ((best-x x0) (best-y y0))
          (loop for d from fh downto fl by 2
                for x = (min x1 (aref forward d) (- (+ y1 d) bias))
                for y = (- (+ x bias) d)
                when (> (+ x y) (+ best-x best-y)) do (setq best-x x best-y y))
          (return (values best-x best-y)))))))

(defun el-trim-replacement (old new a b c d)
  (loop while (and (< a b) (< c d) (= (el-string-code old a) (el-string-code new c)))
        do (incf a) (incf c))
  (loop while (and (< a b) (< c d) (= (el-string-code old (1- b)) (el-string-code new (1- d))))
        do (decf b) (decf d))
  (values a b c d))

(defun el-replacement-edits (old new limit deadline)
  ;; Trim equal ends before allocating the diagonal vectors. Completion
  ;; usually inserts just a suffix. Visit subranges in order, coalesce
  ;; adjacent edits and return them in descending buffer order.
  (let ((todo (list (list 0 (length old) 0 (length new)))) forward backward edits)
    (loop while todo for (a b c d) = (pop todo) do
      (multiple-value-setq (a b c d) (el-trim-replacement old new a b c d))
      (cond ((and (< a b) (< c d))
             (unless forward
               (let ((size (+ 3 (- b a) (- d c))))
                 (setq forward (make-array size) backward (make-array size))))
             (multiple-value-bind (x y)
                 (el-replacement-split old new a b c d forward backward limit deadline)
               (unless x (return-from el-replacement-edits (values nil nil)))
               (push (list x b y d) todo)
               (push (list a x c y) todo)))
            ((or (< a b) (< c d))
             (when (and deadline (el-compare-time #'<= deadline nil))
               (return-from el-replacement-edits (values nil nil)))
             (if (and edits (= (second (car edits)) a) (= (fourth (car edits)) c))
                 (setf (second (car edits)) b (fourth (car edits)) d)
                 (push (list a b c d) edits)))))
    (values edits t)))

(defun el-commit-replacement (start end string inherit)
  ;; Insert at END before deleting so markers at END follow the new
  ;; text, even when they do not normally advance. Markers at START
  ;; stay there. For pure insertion respect each marker's insertion type.
  (let ((point (el-point)))
    (when (plusp (length string))
      (el-commit-edit end end string (< start end) inherit start))
    (when (< start end)
      (el-commit-edit start end nil nil nil)
      (when (< start point end)
        (setf (el-buffer-point *el-buffer*) (+ start (length string)))))))

(defun el-replace-region (from to input inherit &optional limit deadline on-commit)
  ;; Announce one change. Compare the live text after the before-change
  ;; hook and commit only if it is still the version that was compared.
  (when limit (el-undo-boundary))
  (multiple-value-bind (hooks start end) (el-before-change from to t)
    (let* ((text (el-current-text)) (tick (el-text-tick text))
           (new (el-buffer-input input)) (runs (el-object-runs input)))
      (multiple-value-bind (edits success)
          (if limit (el-replacement-edits (el-buffer-value start end) new limit deadline)
              (values nil t))
        (when (or (null limit) (not success))
          (setq edits (list (list 0 (- end start) 0 (length new)))))
        (miricl-threads:without-interrupts
          (unless (and (eq text (el-current-text)) (= tick (el-text-tick text)))
            (el-error "Buffer modified during comparison"))
          (el-region-bounds start end)
          (el-check-text-change start end)
          (el-check-property-edit text start end input)
          (loop for (a b c d) in edits
                for string = (subseq new c d)
                do (when runs (el-properties-to-string runs c d string))
                   (el-commit-replacement (+ start a) (+ start b) string inherit)))
        (when on-commit (funcall on-commit start end (+ start (length new))))
        (el-after-change hooks start (+ start (length new)) (- end start))
        success))))

(def-el "replace-region-contents" (beg end source &optional max-secs max-costs inherit)
  "Replace BEG through END from SOURCE, preserving unchanged text and markers."
  (multiple-value-bind (from to) (el-region-bounds beg end)
    (multiple-value-bind (input buffer) (el-replacement-source source from to)
      (cond ((and (= from to) (zerop (length input))) t)
            ((or (= from to) (zerop (length input)) (eql max-secs 0) (eql max-costs 0))
             (el-replace-region from to input inherit))
            ((eq buffer *el-buffer*) (el-error "Cannot replace a buffer with itself"))
            ((and max-costs (not (integerp max-costs))) (el-wrong-type "integerp" max-costs))
            (t (el-replace-region from to input inherit (or max-costs 1000000)
                                  (and max-secs (el-time-arithmetic #'+ nil max-secs))))))))

(defun el-substitute-text (text start end replacement)
  ;; Change just the gap and its line index. Substitution and case
  ;; conversion preserve marker and overlay character positions.
  (let ((line (el-line-index text (1- start))) (last (el-last-line text))
        (replacement (el-buffer-input replacement)))
    (el-text-delete text (1- start) (1- end))
    (el-text-insert text (1- start) replacement)
    (el-damage text line last)
    (when (= last (el-last-line text))
      (el-damage text (el-line-index text (+ (1- start) (length replacement))) last))))

(defun el-undo-for-replacement (undo start end old &optional (limit end))
  ;; record_change in undo.c records a deletion followed by an insertion.
  (list* (cons start limit) (cons old (if (= (el-point) end) (- start) start)) undo))

(defun el-commit-transposition (start first-end second-start end leave-markers)
  (el-region-bounds start end)
  (el-check-text-change start end)
  (el-check-property-edit (el-current-text) start end nil)
  (let* ((text (el-current-text))
         (first (el-copy-buffer-substring start first-end))
         (second (el-copy-buffer-substring second-start end))
         (delta (- (length second) (length first)))
         (undo (el-undo-list)))
    (unless (or (eq undo t) (el-text-modified text))
      (push (setf (el-text-clean-entry text) (el-first-change-record)) undo))
    (flet ((exchange (a b old new)
             (unless (eq undo t) (setq undo (el-undo-for-replacement undo a b old)))
             (el-substitute-text text a b new)
             (when (or (el-text-properties text) (el-string-runs new))
               (el-relocate-properties text a b (length new) new))))
      ;; Equal-length regions separated by other text can be moved
      ;; independently, without copying or recording the middle span.
      (if (and (zerop delta) (< first-end second-start))
          (progn (exchange start first-end first second)
                 (exchange second-start end second first))
          (let ((middle (el-copy-buffer-substring first-end second-start)))
            (exchange start end (unless (eq undo t) (el-copy-buffer-substring start end))
                      (el-concat second middle first)))))
    (unless leave-markers
      ;; GNU's intervals for overlays stay at the same positions. Our
      ;; implementation uses a pair of owned markers for those endpoints.
      (flet ((move (pos)
               (cond ((or (< pos start) (>= pos end)) pos)
                     ((< pos first-end) (+ pos (- end first-end)))
                     ((< pos second-start) (+ pos delta))
                     (t (- pos (- second-start start))))))
        (setf (el-buffer-point *el-buffer*) (move (el-point)))
        (dolist (m (el-text-markers text))
          (setf (el-marker-position m) (move (el-marker-position m))))))
    (unless (eq undo t) (el-set (el-intern "buffer-undo-list") undo nil))
    (setf (el-text-chars-tick text) (incf (el-text-tick text))
          (el-text-modified text) t)
    (el-end-scroll)
    (el-set (el-intern "deactivate-mark") t nil)))

(def-el "transpose-regions" (startr1 endr1 startr2 endr2 &optional leave-markers)
  (multiple-value-bind (a b) (el-region-bounds startr1 endr1)
    (multiple-value-bind (c d) (el-region-bounds startr2 endr2)
      (when (< c b) (rotatef a c) (rotatef b d))
      (when (< c b) (el-error "Transposed regions overlap"))
      (unless (and (= b c) (or (= a b) (= c d)))
        ;; A hook can move the gap, or relocate the start of the edit.
        (multiple-value-bind (hooks start) (el-before-change a d t)
          (let* ((shift (- start a)) (end (+ d shift)))
            (miricl-threads:without-interrupts
              (el-commit-transposition start (+ b shift) (+ c shift) end leave-markers))
            (el-after-change hooks start end (- d a)))))))
  nil)

(defun el-case-offset (offset shifts)
  ;; SHIFTS records cumulative growth in descending source order, just
  ;; like string property runs. Return the tail for the next earlier run.
  (loop while (and shifts (>= (caar shifts) offset)) do (pop shifts))
  (values (+ offset (or (cdar shifts) 0)) shifts))

(defun el-commit-case (text start end old new shifts changed)
  (let* ((undo (el-undo-list)) (limit (+ start (length new))))
    (el-check-text-change start end)
    (when shifts
      (let ((tail shifts))
        (el-store-string-runs
         new
         (loop for (offset . props) in (el-string-runs old)
               collect (multiple-value-bind (pos next) (el-case-offset offset tail)
                         (setq tail next)
                         (cons pos props)))))
      (el-check-property-edit text start end new))
    (unless (eq undo t)
      (unless (el-text-modified text)
        (push (setf (el-text-clean-entry text) (el-first-change-record)) undo))
      (setq undo (el-undo-for-replacement undo start end old limit)))
    (when changed (el-substitute-text text start end new))
    (when shifts
      (when (el-text-properties text)
        (el-relocate-properties text start end (length new) new))
      (flet ((shift (pos) (+ start (el-case-offset (- pos start) shifts))))
        (dolist (buffer (el-text-buffers text))
          (let ((bounds (el-buffer-restriction buffer)))
            (when bounds
              (setf (car bounds) (shift (car bounds)) (cdr bounds) (shift (cdr bounds)))))
          (setf (el-buffer-point buffer) (shift (el-buffer-point buffer)))))
      ;; A user-supplied empty mapping can shorten the text.
      (when (< limit end)
        (el-do-text-markers (m text)
          (setf (el-marker-position m) (min (el-marker-position m) (1+ (el-text-size text)))))))
    (unless (eq undo t) (el-set (el-intern "buffer-undo-list") undo nil))
    (setf (el-text-chars-tick text) (incf (el-text-tick text))
          (el-text-modified text) t)
    (el-end-scroll)
    (el-set (el-intern "deactivate-mark") t nil)))

(defun el-case-span (from to action)
  (multiple-value-bind (a b) (el-region-bounds from to)
    (when (= a b) (return-from el-case-span b))
    (multiple-value-bind (hooks start end) (el-before-change a b t)
      (let* ((text (el-current-text)) (tick (el-text-tick text))
             (old (el-copy-buffer-substring start end)))
        (multiple-value-bind (new shifts) (el-convert-case old action t)
          (let ((first (mismatch old new)) (limit (+ start (length new))))
            (miricl-threads:without-interrupts
              (unless (and (eq text (el-current-text)) (= tick (el-text-tick text)))
                (el-error "Buffer modified during case conversion"))
              (el-region-bounds start end)
              (el-commit-case text start end old new shifts first))
            ;; Like casefiddle.c, record the whole operation for undo but
            ;; signal only the changed span to after-change-functions.
            (when first
              (let ((last (mismatch old new :from-end t)))
                (when shifts
                  (setq first (min first (caar (last shifts))) last (max last (1+ (caar shifts)))))
                (el-after-change hooks (+ start first) (+ start last (- limit end)) (- last first))))
            limit))))))

(defun el-case-region (beg end noncontiguous action)
  (if noncontiguous
      (let ((bounds (el-funcall (el-value (el-intern "region-extract-function")) (el-intern "bounds"))))
        (el-list-length bounds)
        (dolist (span (copy-list bounds))
          (unless (consp span) (el-wrong-type "consp" span))
          (el-case-span (car span) (cdr span) action)))
      (el-case-span beg end action))
  nil)

(def-el "upcase-region" (beg end &optional region-noncontiguous-p)
  (el-case-region beg end region-noncontiguous-p :up))
(def-el "downcase-region" (beg end &optional region-noncontiguous-p)
  (el-case-region beg end region-noncontiguous-p :down))
(def-el "capitalize-region" (beg end &optional region-noncontiguous-p)
  (el-case-region beg end region-noncontiguous-p :capitalize))
(def-el "upcase-initials-region" (beg end &optional region-noncontiguous-p)
  (el-case-region beg end region-noncontiguous-p :initials))

(defun el-substitution-input (start end from to)
  (let ((text (el-buffer-value start end)))
    (if (and (stringp text) (or (> from #x10ffff) (> to #x10ffff)))
        (map '(vector (unsigned-byte 32)) #'char-code text) text)))

(defun el-commit-char-substitution (start end from to noundo)
  ;; A before-change hook can edit the region. Read the live text again
  ;; at the original numeric bounds and record only the matching sites.
  (let* ((text (el-current-text)) (region (el-substitution-input start end from to))
         (match (if (stringp region) (el-character from) from))
         (first (position match region))
         (undo (if noundo t (el-undo-list))) clean)
    (when first
      (el-check-text-change (+ start first) end)
      (let* ((a (+ start first)) (b (+ start 1 (position match region :from-end t)))
             (replacement (subseq region first (- b start))))
        (unless (or (eq undo t) (el-text-modified text))
          (push (setq clean (el-first-change-record)) undo))
        (loop for i below (length replacement) for pos from a
              when (eql match (aref replacement i)) do
                (unless (eq undo t)
                  (let ((old (el-copy-buffer-properties text pos (1+ pos)
                                                        (el-buffer-output (el-character-string from) *el-buffer*))))
                    (setq undo (el-undo-for-replacement undo pos (1+ pos) old))))
                (setf (aref replacement i) (if (stringp region) (el-character to) to)))
        (el-substitute-text text a b replacement)
        (when clean (setf (el-text-clean-entry text) clean))
        (unless (eq undo t) (el-set (el-intern "buffer-undo-list") undo nil))
        (unless noundo (setf (el-text-modified text) t))
        (setf (el-text-chars-tick text) (incf (el-text-tick text)))
        (el-end-scroll)
        (el-set (el-intern "deactivate-mark") t nil)
        (values a b)))))

(def-el "subst-char-in-region" (start end fromchar tochar &optional noundo)
  (multiple-value-bind (a b) (el-region-bounds start end)
    (el-check-char-code fromchar)
    (el-check-char-code tochar)
    (if (el-value (el-intern "enable-multibyte-characters"))
        (unless (= (el-char-bytes fromchar) (el-char-bytes tochar))
          (el-error "Characters in 'subst-char-in-region' have different byte-lengths"))
        (setq fromchar (logand fromchar 255) tochar (logand tochar 255)))
    (let ((from fromchar) (to tochar) hooks)
      (when (el-need-change-probe-p)
        (let* ((region (el-substitution-input a b from to))
               (first (position (if (stringp region) (el-character from) from) region)))
          (when first
            (setq hooks (el-before-change (+ a first) b)))))
      (multiple-value-bind (low high)
          (miricl-threads:without-interrupts
            (el-commit-char-substitution a b from to noundo))
        (when low (el-after-change hooks low high (- high low))))))
  nil)

(defun el-delete-char (count &optional killp)
  (let ((next (+ (el-point) count)))
    (cond ((< next (el-point-min)) (el-signal "beginning-of-buffer"))
          ((> next (el-point-max)) (el-signal "end-of-buffer"))
          (killp (el-kill-region (el-point) next))
          (t (el-delete-region (el-point) next))))
  nil)

(el-primitives
 ("buffer-substring" (start end) el-copy-buffer-substring)
 ("buffer-substring-no-properties" (start end) el-buffer-value)
 ("barf-if-buffer-read-only" (&optional position) el-check-writable)
 ("insert-char" (character &optional count inherit) el-insert-char)
 ("self-insert-command" (count &optional char) el-self-insert)
 ("delete-char" (count &optional killp) el-delete-char)
 ("undo-boundary" () el-undo-boundary))
(def-el "insert" (&rest args) (el-insert-args args nil))
(def-el "json-parse-buffer" (&rest args)
  (let ((point (el-point)))
    (multiple-value-bind (value consumed) (el-json-read (el-buffer-value point (el-point-max)) args t)
      (el-goto (+ point consumed))
      value)))
(def-el "json-insert" (object &rest args)
  ;; Finish validation before running any change hooks.
  (let ((text (el-json-text object args)))
    (el-insert (if (el-value (el-intern "enable-multibyte-characters"))
                   text (el-utf8-encode text)))))
(def-el "insert-before-markers" (&rest args) (el-insert-args args t))
(def-el "insert-and-inherit" (&rest args) (el-insert-args args nil t))
(def-el "insert-before-markers-and-inherit" (&rest args) (el-insert-args args t t))
(def-el "buffer-string" () (el-copy-buffer-substring (el-point-min) (el-point-max)))
(def-el "insert-buffer-substring" (from-buffer &optional start end)
  (let ((buffer (el-live-buffer from-buffer)))
    (el-insert (el-copy-buffer-substring (or start (el-point-min buffer))
                                         (or end (el-point-max buffer)) buffer))))
(def-el "delete-region" (start end) (el-delete-region start end) nil)
(def-el "delete-and-extract-region" (start end) (el-delete-region start end t))
(def-el "erase-buffer" ()
  (el-check-writable)
  (el-clear-labels)
  (el-widen)
  (el-delete-region 1 (el-point-max))
  (setf (el-buffer-last-window-start *el-buffer*) 1)
  (el-update-saved-size 0)
  nil)
(def-el "delete-backward-char" (count &optional killp) (el-delete-char (- count) killp))
(def-el "backward-delete-char-untabify" (arg &optional killp) (el-delete-char (- arg) killp))
(def-el "newline" (&optional number-of-newlines interactive)
  (declare (ignore interactive)) (el-self-insert (or number-of-newlines 1) 10))
(def-el "buffer-enable-undo" (&optional buffer)
  (let ((*el-locals* (el-buffer-locals (el-live-buffer (or buffer *el-buffer*)))))
    (when (eq (el-undo-list) t) (el-set (el-intern "buffer-undo-list") nil))) nil)
(def-el "buffer-disable-undo" (&optional buffer)
  (let ((*el-locals* (el-buffer-locals (el-live-buffer (or buffer *el-buffer*)))))
    (el-set (el-intern "buffer-undo-list") t)) nil)

;;; Simple editing commands until simple.el takes over. Keep the public
;;; change records compatible with its primitive-undo.
(defun el-undo-records (count records)
  (unless (integerp count) (el-wrong-type "integerp" count))
  (el-list-length records)
  (loop while (and records (plusp count))
        for item = (pop records)
        do (cond
             ((null item) (decf count))
             ((integerp item) (el-goto item))
             ((not (consp item)) (el-error "Invalid undo record"))
             ((eq (car item) t)
              (when (eq item (el-text-clean-entry (el-current-text)))
                (el-restore-buffer-modified *el-buffer* nil)))
             ((null (car item)) (el-undo-property-change item))
             ((and (integerp (car item)) (integerp (cdr item)))
              (el-goto (car item))
              (el-delete-region (car item) (cdr item)))
             ((and (el-string-p (car item)) (integerp (cdr item)))
              (let ((pos (abs (cdr item))) (adjustments nil))
                (unless (<= (el-point-min) pos (el-point-max)) (el-error "Invalid undo position"))
                (loop while (and (consp (car records)) (el-marker-p (caar records))
                                 (integerp (cdar records)))
                      for adj = (pop records)
                      for m = (car adj)
                      when (and (eq (el-marker-buffer m) *el-buffer*) (eql (el-marker-position m) pos))
                        do (push adj adjustments))
                (el-goto pos)
                (el-insert (car item))
                (when (plusp (cdr item)) (el-goto pos))
                (dolist (adj adjustments)
                  (let ((m (car adj)))
                    (when (eq (el-marker-buffer m) *el-buffer*)
                      (el-set-marker m (- (el-marker-position m) (cdr adj))))))))
             (t (el-error "Unsupported undo record"))))
  records)

(defun el-undo (&optional count)
  (el-check-writable)
  (let* ((list (el-undo-list))
         (pending (if (eq (el-value (el-intern "last-command")) (el-intern "undo"))
                      (el-buffer-pending-undo *el-buffer*) list)))
    (when (eq list t) (el-error "Undo information is disabled"))
    (when (and (consp pending) (null (car pending))) (pop pending))
    (unless pending (el-error "No further undo information"))
    (progv (list (el-intern "undo-in-progress")) (list t)
      (setf (el-buffer-pending-undo *el-buffer*) (el-undo-records (or count 1) pending))))
  nil)

(defun el-copy-region (start end &optional region)
  (when region (setq start (el-point) end (el-mark-position)))
  (let* ((string (el-copy-buffer-substring start end))
         (ring (el-value (el-intern "kill-ring")))
         (previous (el-value (el-intern "last-command"))))
    (if (and (consp ring) (eq previous (el-intern "kill-region")))
        (let ((old (car ring)))
          (unless (el-string-p old) (el-wrong-type "stringp" old))
          (setf (car ring) (if (< (el-position end) (el-position start))
                               (el-concat string old) (el-concat old string))))
        (el-set (el-intern "kill-ring") (cons string ring))))
  (el-set (el-intern "deactivate-mark") t)
  nil)

(defun el-kill-region (start end &optional region)
  (when region (setq start (el-point) end (el-mark-position)))
  (el-copy-region start end)
  (el-delete-region start end)
  (el-set (el-intern "mark-active") nil)
  nil)

(defun el-yank (&optional arg)
  (let* ((ring (el-value (el-intern "kill-ring")))
         (length (el-list-length ring))
         (start (el-point)))
    (when (zerop length) (el-error "Kill ring is empty"))
    (el-insert (nth (if (integerp arg) (mod (1- arg) length) 0) ring))
    (if (consp arg) (progn (el-set-mark (el-point)) (el-goto start)) (el-set-mark start))
    (el-set (el-intern "mark-active") nil))
  nil)

(el-primitives
 ("primitive-undo" (count list) el-undo-records)
 ("undo" (&optional arg) el-undo)
 ("kill-region" (start end &optional region) el-kill-region)
 ("kill-ring-save" (start end &optional region) el-copy-region)
 ("copy-region-as-kill" (start end &optional region) el-copy-region)
 ("yank" (&optional arg) el-yank))
