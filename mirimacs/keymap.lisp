;;;; Emacs maps are Lisp lists. Sparse entries and parent tails remain
;;;; directly visible to Lisp. Full maps index character keys separately.
(in-package #:miriel)

(defvar *el-global-map* nil)
(el-defvar (el-intern "help-char") 8)
(el-defvar (el-intern "help-event-list") nil)
(el-defvar (el-intern "help-form") nil)

(defun el-keymap (object &optional required)
  (let ((map (el-indirect object)))
    (cond ((el-guest-form-p map "keymap") (el-list-length map) map)
          (required (el-wrong-type "keymapp" object)))))

(defun el-make-map (&optional prompt full)
  (when (and prompt (not (stringp prompt))) (el-wrong-type "stringp" prompt))
  (append (list (el-intern "keymap")) (when full (list (el-make-char-table (el-intern "keymap"))))
          (when prompt (list prompt))))

(el-defvar (el-intern "key-translation-map") (el-make-map))

(defun el-map-parent-cell (map)
  (loop for tail on map
        when (or (null (cdr tail)) (eq (cadr tail) (el-intern "keymap")))
          return tail))

(defun el-map-parent (map)
  (cdr (el-map-parent-cell (el-keymap map t))))

(defun el-set-map-parent (map parent)
  (setq map (el-keymap map t))
  (let ((cell (el-map-parent-cell map)) (new (and parent (el-keymap parent t))))
    (when (loop for rest on new thereis (eq rest cell))
      (el-error "Cyclic keymap inheritance"))
    (setf (cdr cell) new)))

(def-el "copy-keymap" (keymap)
  ;; Copy each occurrence of a direct prefix independently. Keep the
  ;; current path on a work list so deep maps need no recursion limit.
  (let ((marker (el-intern "keymap")) pending path)
    (labels ((prefix (value)
               (if (el-guest-form-p value "keymap")
                   (let ((copy (list marker)))
                     (when (member value path :test #'eq)
                       (el-error "Cyclic prefix in copy-keymap"))
                     (push (cons copy (cons value path)) pending)
                     copy)
                   value))
             (binding (value)
               ;; Copy just the menu wrapper through the definition.
               ;; Properties stay shared and filters must not run.
               (cond
                 ((el-guest-form-p value "menu-item")
                  (let ((rest (cdr value)))
                    (cons (car value)
                          (if (consp rest)
                              (cons (car rest)
                                    (if (consp (cdr rest))
                                        (cons (prefix (cadr rest)) (cddr rest))
                                        (cdr rest)))
                              rest))))
                 ((and (consp value) (el-string-p (car value)))
                  (let ((rest (cdr value)))
                    (cons (car value)
                          (if (and (consp rest) (el-string-p (car rest)))
                              (cons (car rest) (prefix (cdr rest)))
                              (prefix rest)))))
                 (t (prefix value))))
             (entry (item)
               (cond
                 ((el-char-table-p item)
                  (let ((copy (el-copy-char-table item)))
                    (el-map-char-table
                     (lambda (range value)
                       (el-set-char-range copy range (binding value)))
                     item)
                    copy))
                 ((and (vectorp item) (not (el-string-p item)) (not (bit-vector-p item)))
                  (map 'vector #'binding item))
                 ((el-guest-form-p item "keymap") (prefix item))
                 ((consp item) (cons (car item) (binding (cdr item))))
                 (t item))))
      (let ((result (prefix (el-keymap keymap t))))
        (loop while pending for frame = (pop pending) for copy = (car frame) do
          (setq path (cdr frame))
          (let ((tail (cdr (el-keymap (car path) t))) entries)
            (loop while (and tail (not (eq (car tail) marker)))
                  do (push (entry (pop tail)) entries))
            ;; The inherited keymap is the original tail.
            (setf (cdr copy) (nreconc entries tail))))
        result))))

(defun el-character-key-p (event) (typep event '(integer 0 #x3fffff)))

(defun el-key-element (value autoload)
  ;; Preserve the raw entry for map-keymap. Strip menu labels only
  ;; during lookup, using subr.el to compute filtered bindings.
  (let (seen)
    (loop while (consp value) do
      (when (member value seen :test #'eq) (el-signal "circular-list" (list value)))
      (push value seen)
      (cond ((el-string-p (car value)) (setq value (cdr value)))
            ((and (eq (car value) (el-intern "menu-item")) (consp (cdr value)))
             (let ((definition (cddr value)))
               (setq value
                     (cond ((atom definition) definition)
                           ((not autoload) (car definition))
                           (t (handler-case
                                  (el-funcall (el-intern "keymap--menu-item-binding") value)
                                (elisp-error () nil)))))))
            (t (return)))))
  value)

(el-primitives ("keymap--get-keyelt" (object autoload) el-key-element))

(defun el-map-entry (map event &optional local)
  (loop for entry in (cdr map) do
    (cond ((eq entry (el-intern "keymap")) (when local (return)))
          ((and (el-char-table-p entry) (el-character-key-p event))
           (multiple-value-bind (value found) (el-char-ref entry event)
             (when found (return (values (unless (eq value t) (el-key-element value t)) t)))))
          ((and (consp entry) (el-eq (car entry) event))
           (return (values (el-key-element (cdr entry) t) t))))))

(defun el-map-bind-range (map range value remove)
  ;; Adjacent equal bindings arrive at substitute-key-definition as a
  ;; single inclusive character range. A sparse map can acquire a table.
  (let ((tail map) (lo (car range)) (hi (cdr range)) table)
    (when (> lo hi) (return-from el-map-bind-range value))
    (loop for entry = (cadr tail)
          while (and (cdr tail) (not (eq entry (el-intern "keymap")))) do
      (if (and (consp entry) (integerp (car entry)) (<= lo (car entry) hi))
          (setf (cdr tail) (cddr tail))
          (progn
            (when (el-char-table-p entry) (setq table entry))
            (setq tail (cdr tail)))))
    (cond (remove (when table (el-clear-char-range table lo hi)))
          (t (unless table
               (setq table (el-make-char-table (el-intern "keymap")))
               (push table (cdr map)))
             (el-set-char-range table range (or value t)))))
  value)

(defun el-map-bind (map event value remove)
  (when (consp event) (return-from el-map-bind (el-map-bind-range map event value remove)))
  (loop with insert = map for tail on map for entry = (cadr tail) do
    (cond ((or (null (cdr tail)) (eq entry (el-intern "keymap")))
           (unless remove (push (cons event value) (cdr insert)))
           (return))
          ((el-char-table-p entry)
           (when (el-character-key-p event)
             ;; A non-nil sentinel keeps an explicit nil binding visible to
             ;; map-char-table and distinct from an absent binding.
             (if remove (el-char-remove entry event) (el-char-set entry event (or value t)))
             (return))
           (setq insert (cdr tail)))
          ((and (consp entry) (el-eq (car entry) event))
           (if remove (setf (cdr tail) (cddr tail)) (setf (cdr entry) value))
           (return))))
  value)

(defun el-walk-keymap (map local visit)
  ;; Visit elements of composed and inherited maps in lookup order.
  ;; A binding whose value is a prefix map is still just one element.
  (let ((tail (cdr map)) (marker (el-intern "keymap")) pending)
    (loop while (or tail pending) for item = (car tail)
          for child = (and item (not (eq item marker))
                           (or (symbolp item) (el-guest-form-p item "keymap"))
                           (el-keymap item)) do
      (cond ((null tail)
             (let ((frame (pop pending)))
               (setq map (car frame) tail (cdr frame))))
            ((and local (or child (eq item marker))) (return))
            (child
             (when (or (eq child map) (assoc child pending :test #'eq))
               (el-signal "circular-list" (list child)))
             (push (cons map (cdr tail)) pending)
             (setq map child tail (cdr map)))
            (t (funcall visit item) (setq tail (cdr tail)))))
    tail))

(def-el "keymap-prompt" (keymap)
  (block prompt
    (el-walk-keymap (el-keymap keymap) nil
                    (lambda (item) (when (el-string-p item) (return-from prompt item))))
    nil))

(defun el-map-keymap-entries (function keymap &optional local)
  ;; Save entries before invoking user callbacks. substitute-key-definition
  ;; can modify the very map it is visiting.
  (let (entries tail)
    (flet ((record (key value)
             (push (cons key (unless (eq value t) value)) entries)))
      (setq tail
            (el-walk-keymap
             (el-keymap keymap t) local
             (lambda (item)
               (cond ((consp item) (record (car item) (cdr item)))
                     ((el-char-table-p item) (el-map-char-table #'record item))
                     ((and (vectorp item) (not (el-string-p item)))
                      (loop for v across item for i from 0 do (record i v))))))))
    (dolist (pair (nreverse entries))
      (el-funcall function (car pair) (cdr pair)))
    tail))

(def-el "map-keymap" (function keymap &optional sort-first)
  (if sort-first
      (el-funcall (el-intern "map-keymap-sorted") function keymap)
      (el-map-keymap-entries function keymap)))
(def-el "map-keymap-internal" (function keymap)
  (el-map-keymap-entries function keymap t))

(el-defvar (el-intern "meta-prefix-char") 27)

;; The order here is also the canonical prefix order for symbolic events.
(defvar *el-event-modifiers*
  '(("alt" 22 "A") ("control" 26 "C" "ctrl") ("hyper" 24 "H")
    ("meta" 27 "M") ("shift" 25 "S") ("super" 23 "s")
    ("double" 4 "double") ("triple" 5 "triple") ("up" 0 "up")
    ("down" 1 "down") ("drag" 2 "drag") ("click" 3 nil)))

(defun el-event-modifier (name)
  (when name
    (loop for (long bit . aliases) in *el-event-modifiers*
          when (or (equal name long) (member name aliases :test #'equal))
            return (ash 1 bit))))

(defun el-control-event (code)
  ;; A shifted ASCII letter retains Shift in its control representation.
  (cond ((< code 32) code)
        ((<= 65 code 90) (logior (ash 1 25) (logand code 31)))
        ((or (<= 64 code 95) (<= 97 code 122)) (logand code 31))
        (t (logior (ash 1 26) code))))

(defun el-event-convert-list (description)
  (el-list-length description)
  (let ((bits 0) (base nil))
    (loop for (item . more) on description do
      (if more
          (let ((modifier (and (symbolp item) (el-event-modifier (el-symbol-name item)))))
            (unless modifier (el-error "Invalid event modifier ~A" (print-elisp item)))
            (setq bits (logior bits modifier)))
          (setq base item)))
    (when (and (symbolp base) (= (length (el-symbol-name base)) 1))
      (setq base (char-code (char (el-symbol-name base) 0))))
    (cond
      ((typep base '(integer 0 #x0fffffff))
       (when (and (logbitp 25 bits) (<= 97 base 122))
         (decf base 32)
         (setq bits (logandc2 bits (ash 1 25))))
       (if (logbitp 26 bits)
           (logior (logandc2 bits (ash 1 26)) (el-control-event base))
           (logior bits base)))
      ((symbolp base)
       (if (zerop bits) base
           (el-intern
            (with-output-to-string (out)
              (loop for (name bit prefix) in *el-event-modifiers*
                    when (and prefix (logbitp bit bits))
                      do (write-string prefix out) (write-char #\- out))
              (write-string (el-symbol-name base) out)))))
      (t (el-error "Invalid base event ~A" (print-elisp base))))))

(defun el-meta-prefix ()
  (let ((prefix (el-value (el-intern "meta-prefix-char"))))
    (if (typep prefix '(integer 0 #x07ffffff)) prefix 27)))

(defun el-describe-character (event)
  (let* ((base (logand event #x3fffff))
         (label (case base
                  (9 (unless (logbitp 27 event) "TAB"))
                  (13 "RET") (27 "ESC") (32 "SPC") (127 "DEL")))
         (control (and (< base 32) (not label))))
    (with-output-to-string (out)
      (loop for (name bit prefix) in *el-event-modifiers*
            when (and (>= bit 22) (or (logbitp bit event) (and (= bit 26) control)))
              do (write-string prefix out) (write-char #\- out))
      (cond (label (write-string label out))
            (control (write-char (char-downcase (code-char (+ base 64))) out))
            ((and (< base char-code-limit) (not (<= #xd800 base #xdfff)))
             (write-char (code-char base) out))
            (t (format out "[~D]" base))))))

(defun el-single-key-description (event &optional no-angles)
  (when (consp event)
    (when (and (integerp (car event)) (integerp (cdr event)))
      (return-from el-single-key-description
        (concatenate 'string (el-describe-character (car event)) ".." (el-describe-character (cdr event)))))
    (el-list-length event)
    (setq event (if (some #'consp event) (car event) (el-event-convert-list event))))
  (cond ((integerp event) (el-describe-character event))
        ((symbolp event)
         (let* ((name (el-symbol-name event))
                (end (loop for i from 0 by 2
                           while (and (< (+ i 3) (length name)) (find (char name i) "CMSsHA")
                                      (char= (char name (1+ i)) #\-))
                           finally (return i))))
           (if no-angles name
               (concatenate 'string (subseq name 0 end) "<" (subseq name end) ">"))))
        ((el-string-p event) (copy-seq event))
        (t (el-error "Invalid key event ~A" (print-elisp event)))))

(defun el-key-events (key &optional expand-meta)
  (unless (vectorp key) (el-wrong-type "arrayp" key))
  ;; ["C-x C-f"] is shorthand for the sequence parsed by keymap.el.
  (when (and (= 1 (length key)) (el-string-p (aref key 0))
             (el-funcall (el-intern "key-valid-p") (aref key 0)))
    (setq key (el-funcall (el-intern "key-parse") (aref key 0)))
    (unless (vectorp key) (el-wrong-type "arrayp" key)))
  (let ((events nil) (bytes (el-byte-string-p key)))
    (loop for element across key for index from 1
          for range = (and expand-meta (= index (length key)) (consp element)
                           (el-character-key-p (car element)) (el-character-key-p (cdr element)))
          for event = (cond ((characterp element) (char-code element))
                            (range element)
                            ((consp element) (el-event-convert-list element))
                            (t element))
          do (unless (or range (symbolp event) (typep event '(integer 0 #x0fffffff)))
               (el-error "Invalid key event ~A" (print-elisp event)))
             ;; A high bit in a unibyte string is Meta. In a multibyte
             ;; string that same character code is a printing character.
             (when (and bytes (logbitp 7 event))
               (setq event (logior (ash 1 27) (- event 128))))
             (when (and expand-meta (integerp event) (logbitp 27 event))
               (push (el-meta-prefix) events)
               (setq event (logandc2 event (ash 1 27))))
             (push event events))
    (nreverse events)))

(def-el "single-key-description" (event &optional no-angles)
  (el-single-key-description event no-angles))
(def-el "key-description" (sequence &optional prefix)
  (let ((meta (el-meta-prefix)) pending printed)
    (with-output-to-string (out)
      (flet ((emit (event)
               (when printed (write-char #\Space out))
               (write-string (el-string (el-single-key-description event)) out)
               (setq printed t)))
        (dolist (part (list prefix sequence))
          (dolist (key (cond ((el-string-p part) (el-key-events part))
                             ((vectorp part) (coerce part 'list))
                             (t (el-list-length part) part)))
            (cond ((and pending (integerp key) (/= key meta) (not (logbitp 27 key)))
                   (emit (logior key (ash 1 27))) (setq pending nil))
                  (t (when pending (emit meta))
                     (setq pending (eql key meta))
                     (unless pending (emit key))))))
        (when pending (emit meta))))))

(defun el-define-key (map key binding &optional remove)
  (setq map (el-keymap map t))
  (loop for (event . rest) on (el-key-events key t) do
    (unless rest (return (el-map-bind map event binding remove)))
    (let ((prefix (el-map-entry map event t)))
      (unless prefix
        (when remove (return))
        (let ((parent (el-keymap (el-map-entry map event))))
          (setq prefix (el-make-map))
          (when parent (el-set-map-parent prefix parent))
          (el-map-bind map event prefix nil)))
      (unless (el-keymap prefix) (el-error "Key sequence starts with a non-prefix key"))
      (setq map (el-keymap prefix)))))

(defun el-lookup-maps (object)
  (cond ((or (null object) (and (consp object) (not (el-guest-form-p object "keymap"))))
         (el-list-length object)
         (loop for map in object when map collect (el-keymap map t)))
        (t (list (el-keymap object t)))))

(defun el-lookup-event (maps event defaults)
  ;; A complete key shadows everything below it. A prefix can have
  ;; continuations in several maps. Keep their precedence for the next key.
  (let (prefixes expanded)
    (loop while maps for map = (pop maps) do
      (cond
        ((el-guest-form-p (cadr map) "keymap")
         ;; A composed prefix is itself a usable keymap. Expand nested
         ;; compositions iteratively, visiting each at most once.
         (unless (member map expanded :test #'eq)
           (push map expanded)
           (let ((tail (cdr map)) children)
             (loop while (el-guest-form-p (car tail) "keymap")
                   do (push (el-keymap (pop tail) t) children))
             (when tail
               (push (if (el-guest-form-p tail "keymap") tail (cons (el-intern "keymap") tail)) maps))
             (setq maps (nreconc children maps)))))
        (t
         (multiple-value-bind (value found) (el-map-entry map event)
           (unless (or found (not defaults)) (setq value (el-map-entry map t)))
           (when (and value (not (eq value t)))
             (cond ((el-keymap value) (push value prefixes))
                   (prefixes (return))
                   (t (return-from el-lookup-event value))))))))
    (if (cdr prefixes)
        (cons (el-intern "keymap") (mapcar #'el-keymap (nreverse prefixes)))
        (car prefixes))))

(defun el-lookup-events (map events &optional defaults)
  (let ((maps (el-lookup-maps map)))
    (unless events (return-from el-lookup-events (if (symbolp map) (car maps) map)))
    (loop for (event . rest) on events for index from 1
          ;; Meta expands to two map accesses but still counts as one
          ;; input event in the "key too long" return value.
          for meta = (and (integerp event) (logbitp 27 event))
          for binding = (if meta
                            (let ((prefix (el-keymap (el-lookup-event maps (el-meta-prefix) defaults))))
                              (cond (prefix (el-lookup-event (list prefix) (logandc2 event (ash 1 27)) defaults))
                                    (defaults (el-lookup-event maps t nil))))
                            (el-lookup-event maps event defaults))
          do (unless rest (return binding))
             (let ((prefix (el-keymap binding)))
               (unless prefix (return index))
               (setq maps (list prefix))))))

(defun el-lookup-key (map key &optional defaults)
  (el-lookup-events map (el-key-events key) defaults))

(el-primitives
 ("event-convert-list" (event-desc) el-event-convert-list)
 ("make-sparse-keymap" (&optional prompt) el-make-map)
 ("define-key" (keymap key binding &optional remove) el-define-key)
 ("lookup-key" (keymap key &optional accept-defaults) el-lookup-key)
 ("keymap-parent" (keymap) el-map-parent)
 ("set-keymap-parent" (keymap parent) el-set-map-parent))

(def-el "make-keymap" (&optional prompt) (el-make-map prompt t))
(def-el "keymapp" (object) (not (null (el-keymap object))))
(def-el "use-global-map" (keymap) (setq *el-global-map* (el-keymap keymap t)) nil)
(def-el "current-global-map" () *el-global-map*)
(el-defvar (el-intern "mirimacs--local-map") nil)
(el-make-variable-buffer-local (el-intern "mirimacs--local-map"))
(def-el "use-local-map" (keymap)
  (el-set (el-intern "mirimacs--local-map") (and keymap (el-keymap keymap t)))
  nil)
(def-el "current-local-map" () (el-value (el-intern "mirimacs--local-map")))
(el-defvar (el-intern "overriding-local-map") nil)
(el-defvar (el-intern "overriding-terminal-local-map") nil)
(el-defvar (el-intern "emulation-mode-map-alists") nil)
(el-defvar (el-intern "minor-mode-map-alist") nil)
(el-defvar (el-intern "minor-mode-overriding-map-alist") nil)
(el-make-variable-buffer-local (el-intern "minor-mode-overriding-map-alist"))

(defun el-minor-mode-maps ()
  (let ((emulation (el-value (el-intern "emulation-mode-map-alists")))
        (overrides (el-value (el-intern "minor-mode-overriding-map-alist")))
        maps)
    (flet ((collect-maps (alist &optional shadowed)
             (el-list-length alist)
             (loop for pair in alist when (and (consp pair) (symbolp (car pair))) do
               (let ((enabled (el-cell (car pair))))
                 (when (and enabled (not (eq enabled *el-void*))
                            (not (assoc (car pair) shadowed)))
                   (let ((map (el-indirect (cdr pair))))
                     (when map (push map maps))))))))
      (el-list-length emulation)
      (dolist (entry emulation)
        (if (symbolp entry)
            (when (el-default-boundp entry) (collect-maps (el-value entry)))
            (collect-maps entry)))
      (collect-maps overrides)
      (collect-maps (el-value (el-intern "minor-mode-map-alist")) overrides))
    (nreverse maps)))

(defun el-current-active-maps (&optional overrides position)
  ;; Buffer-wide keyboard maps. Display and overlay properties can supply
  ;; additional maps at POSITION when that part of the editor is available.
  (declare (ignore position))
  (let* ((terminal (and overrides (el-value (el-intern "overriding-terminal-local-map"))))
         (override (and overrides (not terminal) (el-value (el-intern "overriding-local-map"))))
         (local (or override (el-value (el-intern "mirimacs--local-map"))))
         (maps (when *el-global-map* (list *el-global-map*))))
    (when local (push local maps))
    (unless override (setq maps (nconc (el-minor-mode-maps) maps)))
    (when terminal (push terminal maps))
    maps))

(defun el-command-remapping (command &optional position keymaps)
  (when (symbolp command)
    (let* ((maps (if (and keymaps (not position)) keymaps (el-current-active-maps t position)))
           (value (el-lookup-events maps (list (el-intern "remap") command))))
      (unless (integerp value) value))))

(defun el-key-binding (key &optional defaults no-remap position)
  (let ((events (el-key-events key)) (maps (el-current-active-maps t position)))
    (when events
      (let ((binding (el-lookup-events maps events defaults)))
        (unless (integerp binding)
          (values (or (and binding (not no-remap) (el-command-remapping binding nil maps))
                      binding)
                  binding))))))

(el-defvar (el-intern "where-is-preferred-modifier") nil)

(defun el-mouse-prefix-p (key)
  (when (symbolp key)
    (let ((name (el-symbol-name key)))
      (loop for dash = (position #\- name)
            while (and dash (el-event-modifier (subseq name 0 dash)))
            do (setq name (subseq name (1+ dash))))
      (member name '("menu-bar" "tab-bar" "tool-bar" "tab-line" "header-line" "mode-line"
                     "mouse-1" "mouse-2" "mouse-3" "mouse-4" "mouse-5")
              :test #'equal))))

(defun el-where-is-candidates (definition maps noindirect no-menus)
  ;; Visit prefixes in increasing length within each map. A shared
  ;; submap can have several prefixes, so detect cycles per path.
  (let ((meta (el-meta-prefix)) found)
    (dolist (root maps)
      (let ((level (list (list nil root))) next)
        (loop while (or level next) do
          (unless level (setq level (nreverse next) next nil))
          (let* ((frame (pop level)) (prefix (car frame)) (path (cdr frame)))
            (el-map-keymap-entries
             (lambda (key raw)
               (let* ((binding (el-key-element raw nil))
                      (child (el-keymap binding))
                      (value (if noindirect raw binding))
                      (match (or (el-eq value definition)
                                 (and (consp definition) (el-equal value definition)))))
                 (when (or child match)
                   (let* ((fold (and (integerp key) (eql (car prefix) meta)))
                          (keys (if fold (cons (logior key (ash 1 27)) (cdr prefix))
                                    (cons key prefix))))
                     (when match (push (reverse keys) found))
                     (when (and child (not (member child path :test #'eq))
                                (not (and no-menus (null prefix) (el-mouse-prefix-p key))))
                       (let ((entry (cons keys (cons child path))))
                         (if fold (push entry level) (push entry next))))))))
             (car path))))))
    (nreverse found)))

(defun el-where-is-preference (keys preferred)
  ;; Meta is allowed in both an ordinary and a preferred character key.
  (let ((score 1))
    (dolist (key keys score)
      (unless (integerp key) (return 0))
      (let ((bits (logand key #x7c00000)))
        (cond ((= bits preferred) (setq score 2))
              ((plusp bits) (return 0)))))))

(defun el-where-is (definition &optional keymap firstonly noindirect no-remap)
  (let* ((maps (cond ((null keymap) (el-lookup-maps (el-current-active-maps)))
                     ((and (consp keymap) (el-keymap (car keymap)))
                      ;; Every element of an explicit list must be a keymap.
                      (el-list-length keymap)
                      (loop for map in keymap collect (el-keymap map t)))
                     (t (el-lookup-maps (list keymap *el-global-map*)))))
         (target (or (and (not no-remap) (el-command-remapping definition nil maps)) definition))
         (advertised (and firstonly (symbolp target) (el-get target (el-intern ":advertised-binding"))))
         (modifier (el-value (el-intern "where-is-preferred-modifier")))
         (preferred (or (and (symbolp modifier) (el-event-modifier (el-symbol-name modifier))) 0))
         (any (eq firstonly (el-intern "non-ascii")))
         (no-menus (and firstonly (not any)))
         (remap (el-intern "remap"))
         found indirect best (score -1))
    (when advertised
      (when (consp advertised) (el-list-length advertised))
      (dolist (key (if (consp advertised) advertised (list advertised)))
        (when (el-eq target (el-lookup-key maps key)) (return-from el-where-is key))))
    ;; Recheck candidates with normal lookup to discard shadowed bindings.
    ;; Direct bindings come first. Remapping is only one level deep.
    (dolist (via-remap '(nil t))
      (dolist (keys (if via-remap indirect
                        (el-where-is-candidates target maps noindirect no-menus)))
        ;; Check a character range at its first event, keeping the whole
        ;; range in the reported key. A numeric lookup result is a length.
        (let* ((events (loop for key in keys collect (if (consp key) (car key) key)))
               (value (el-lookup-events maps events))
               (actual (unless (integerp value)
                         (or (and via-remap value (el-command-remapping value nil maps)) value))))
          (when (and (el-equal actual target)
                     (not (and (null (cdr keys)) (symbolp (car keys))
                               (el-get (car keys) (el-intern "non-key-event")))))
            (cond ((and (not no-remap) (not via-remap) (eq (car keys) remap)
                        (cdr keys) (null (cddr keys)) (symbolp (cadr keys)))
                   (setq indirect (nconc (el-where-is-candidates (cadr keys) maps noindirect no-menus)
                                         indirect)))
                  (firstonly
                   (let ((rank (el-where-is-preference keys preferred)))
                     (when (or any (= rank 2)) (return-from el-where-is (coerce keys 'vector)))
                     (when (> rank score) (setq best keys score rank))))
                  ((not (member keys found :test #'el-equal)) (push keys found)))))))
    (if firstonly (and best (coerce best 'vector))
        (loop for keys in (nreverse found) collect (coerce keys 'vector)))))

(el-primitives
 ("where-is-internal" (definition &optional keymap firstonly noindirect no-remap) el-where-is)
 ("current-minor-mode-maps" () el-minor-mode-maps)
 ("current-active-maps" (&optional olp position) el-current-active-maps)
 ("command-remapping" (command &optional position keymaps) el-command-remapping)
 ("key-binding" (key &optional accept-defaults no-remap position) el-key-binding))
(el-defvar (el-intern "minibuffer-local-map") (el-make-map))
(el-defvar (el-intern "function-key-map") (el-make-map))
(el-defvar (el-intern "special-event-map") (el-make-map))
