;;;; Emacs maps are Lisp lists. Sparse entries and parent tails remain
;;;; directly visible to Lisp. Full maps index character keys separately.
(in-package #:miriel)

(defvar *el-global-map* nil)
(el-defvar (el-intern "help-char") 8)
(el-defvar (el-intern "help-event-list") nil)
(el-defvar (el-intern "help-form") nil)

(defun el-keymap-marker ()
  (el-intern-literal "keymap"))

(defun el-keymap-list-p (object)
  (and (consp object) (eq (car object) (el-keymap-marker))))

(defun el-keymap (object &optional required access)
  ;; A keymap autoload is a prefix for keymapp and command reading.
  ;; Do not fetch it for display or scanning. Resolve it only when a
  ;; subsequent event or mutation actually needs its bindings.
  (let ((map (el-indirect object)))
    (when (and access (symbolp object) (el-autoload-p map))
      (el-list-length map)
      (when (eq (fifth map) (el-keymap-marker))
        (when (eq access :test) (return-from el-keymap object))
        (el-load-autoload object map)
        (setq map (el-indirect object))))
    (cond ((el-keymap-list-p map) (el-list-length map) map)
          (required (el-wrong-type "keymapp" object)))))

(defun el-keymapp (object)
  (not (null (el-keymap object nil :test))))

(defun el-map-child-p (object)
  (or (el-keymap-list-p object) (and object (symbolp object) (el-keymapp object))))

(defun el-make-map (&optional prompt full)
  ;; GNU retains any non-nil argument.  Only strings act as menu prompts.
  (append (list (el-keymap-marker)) (when full (list (el-make-char-table (el-keymap-marker))))
          (when prompt (list prompt))))

(el-defvar (el-intern "input-decode-map") (el-make-map))
(el-defvar (el-intern "current-key-remap-sequence") nil)
(el-defvar (el-intern "translate-upper-case-key-bindings") t)
(el-defvar (el-intern "this-command-keys-shift-translated") nil)
(el-defvar (el-intern "double-click-time") 500)
(el-defvar (el-intern "double-click-fuzz") 3)
(el-defvar (el-intern "last-nonmenu-event") nil)
(dolist (name '("touchscreen-begin" "touchscreen-end"))
  (el-put (el-intern name) (el-intern "event-kind") (el-intern "touchscreen")))
(dolist (name '("switch-frame" "select-window"))
  (el-put (el-intern name) (el-intern "event-kind") (el-intern "switch-frame")))

(el-defvar (el-intern "key-translation-map") (el-make-map))
(el-defvar (el-intern "keyboard-translate-table") nil)

(defun el-map-parent-cell (map)
  (loop for tail on map
        when (or (null (cdr tail)) (eq (cadr tail) (el-keymap-marker)))
          return tail))

(defun el-map-parent (map)
  (cdr (el-map-parent-cell (el-keymap map t :load))))

(defun el-set-map-parent (map parent)
  (setq map (el-keymap map t :load))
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
            ((and (eq (car value) (el-intern-literal "menu-item")) (consp (cdr value)))
             (let ((definition (cddr value)))
               (setq value
                     (cond ((atom definition) definition)
                           ((not autoload) (car definition))
                           (t (handler-case
                                  (el-funcall (el-intern-literal "keymap--menu-item-binding") value)
                                (elisp-error () nil)))))))
            (t (return)))))
  value)

(el-primitives ("keymap--get-keyelt" (object autoload) el-key-element))

(defun el-map-entry (map event &optional local)
  (loop for entry in (cdr map) do
    (cond ((eq entry (el-keymap-marker)) (when local (return)))
          ((and (el-char-table-p entry) (el-character-key-p event))
           (multiple-value-bind (value found) (el-char-ref entry event)
             (when found (return (values (unless (eq value t) (el-key-element value t)) t)))))
          ((and (vectorp entry) (not (el-string-p entry)) (not (bit-vector-p entry))
                (el-character-key-p event) (< event (length entry)))
           (return (values (el-key-element (aref entry event) t) t)))
          ((and (consp entry) (el-eq (car entry) event))
           (return (values (el-key-element (cdr entry) t) t))))))

(defun el-map-bind-range (map range value remove)
  ;; Adjacent equal bindings arrive at substitute-key-definition as a
  ;; single inclusive character range. A sparse map can acquire a table.
  (let ((tail map) (lo (car range)) (hi (cdr range)) table)
    (when (> lo hi) (return-from el-map-bind-range value))
    (loop for entry = (cadr tail)
          while (and (cdr tail) (not (eq entry (el-keymap-marker)))) do
      (if (and (consp entry) (integerp (car entry)) (<= lo (car entry) hi))
          (setf (cdr tail) (cddr tail))
          (progn
            (when (el-char-table-p entry) (setq table entry))
            (setq tail (cdr tail)))))
    (cond (remove (when table (el-clear-char-range table lo hi)))
          (t (unless table
               (setq table (el-make-char-table (el-keymap-marker)))
               (push table (cdr map)))
             (el-set-char-range table range (or value t)))))
  value)

(defun el-map-bind (map event value remove)
  (when (consp event) (return-from el-map-bind (el-map-bind-range map event value remove)))
  (loop with insert = map for tail on map for entry = (cadr tail) do
    (cond ((or (null (cdr tail)) (eq entry (el-keymap-marker)))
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
  (let ((tail (cdr map)) (marker (el-keymap-marker)) pending)
    (loop while (or tail pending) for item = (car tail)
          for child = (and item (not (eq item marker))
                           (or (symbolp item) (el-keymap-list-p item))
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

(defun el-keymap-entries (keymap &optional local)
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
    (values (nreverse entries) tail)))

(defun el-map-keymap-entries (function keymap &optional local)
  (multiple-value-bind (entries tail) (el-keymap-entries keymap local)
    (dolist (pair entries)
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

(defun el-key-character-event (text start)
  ;; Return one complete stroke and, after a single space, the start of
  ;; the next. The six keyboard modifiers occur at most once, in order.
  (let ((i start) (bits 0) (n (length text)))
    (loop for (name bit prefix) in *el-event-modifiers*
          while (and (>= bit 22) (< (1+ i) n) (= (el-string-code text (1+ i)) 45))
          when (= (el-string-code text i) (char-code (char prefix 0)))
            do (incf i 2) (setq bits (logior bits (ash 1 bit))))
    (let* ((single (or (= (1+ i) n) (and (< (1+ i) n) (= (el-string-code text (1+ i)) 32))))
           (end (+ i (if single 1 3)))
           (code (cond (single (let ((c (el-string-code text i))) (and (<= 33 c 126) c)))
                       ((or (= end n) (and (< end n) (= (el-string-code text end) 32)))
                        (cdr (assoc (subseq text i end)
                                    '(("NUL" . 0) ("RET" . 13) ("LFD" . 10) ("TAB" . 9)
                                      ("ESC" . 27) ("SPC" . 32) ("DEL" . 127))
                                    :test #'el-string-equal))))))
      (when code
        ;; Unlike event-convert-list, key-parse absorbs both cases of an
        ;; ASCII control letter and preserves precisely the written Shift.
        (when (and (logbitp 26 bits) (or (<= 64 code 95) (<= 97 code 122)))
          (decf bits (ash 1 26))
          (setq code (logand code 31)))
        (let ((event (logior bits code)))
          (if (= end n) event (values event (1+ end))))))))

(defun el-key-parser-state-p (helpers fold spaces inhibit)
  ;; Inspected calls, buffer markers and watched LETs need the GNU body.
  ;; Leave arbitrary chains of local bindings to it too.
  (flet ((ordinary (sym)
           (and (eq (symbol-package sym) *el-standard-obarray*)
                (not (gethash sym *el-aliases*))
                (not (and (boundp sym) (el-local-binding-p (symbol-value sym)))))))
    (and (eq (caar *el-frames*) t) (not *el-match-buffer*) (not *el-allocation-observer*)
         (ordinary fold) (ordinary spaces) (ordinary inhibit)
         (not (and *el-watchers* (gethash fold *el-watchers*)))
         (not (el-cell spaces)) (not (el-cell inhibit))
         (loop for (sym fn info entry) in helpers
               always (and (eq (symbol-package sym) *el-standard-obarray*)
                           (eq (gethash sym *el-functions*) fn)
                           (or (not info) (eq (getf info :entry) entry)))))))

(defun el-key-character-sequence (text parse helpers fold spaces inhibit)
  ;; Start over with the caller's interrupt mask. A switch could
  ;; splice strokes from different mutations of the same string. Read the
  ;; scheduler epoch before resolving storage and recheck it at publication.
  (let* ((epoch (miricl-threads::%thread 18))
         (data (and epoch (el-string-data text))))
    (when (typep data 'simple-array)
      (let ((result
              (loop with start = 0 and events do
                (multiple-value-bind (event next) (el-key-character-event data start)
                  (unless (and event (eql epoch (miricl-threads::%thread 18))) (return nil))
                  (when parse (push event events))
                  (unless next (return (if parse (coerce (nreverse events) 'vector) t)))
                  (setq start next)))))
        (and result
             (miricl-threads:without-interrupts
               (and (eq data (el-string-data text)) (not (el-string-runs data))
                    (el-key-parser-state-p helpers fold spaces inhibit)
                    (eql epoch (miricl-threads::%thread 18))
                    result)))))))

(defun el-key-parser-entry (original parse helpers sequence-only)
  (let ((fold (el-intern "case-fold-search")) (spaces (el-intern "search-spaces-regexp"))
        (inhibit (el-intern "inhibit-changing-match-data"))
        (sequence-helpers (append sequence-only helpers)))
    (lambda (&rest args)
      ;; The common single stroke needs only one bounded observation.
      ;; Keep the sequence loop and all GNU calls outside this mask.
      (let* ((text (car args))
             (first
               (and (not (cdr args)) (el-string-p text)
                    (miricl-threads:without-interrupts
                      (let ((data (el-string-data text)))
                        (when (typep data 'simple-array)
                          (multiple-value-bind (event next) (el-key-character-event data 0)
                            (cond (next :sequence)
                                  ((and event (not (el-string-runs data))
                                        (el-key-parser-state-p helpers fold spaces inhibit))
                                   (if parse (vector event) t))))))))))
        (or (if (eq first :sequence)
                (el-key-character-sequence text parse sequence-helpers fold spaces inhibit)
                first)
            (apply original args))))))

(defun el-event-modifier (name)
  (when name
    (loop for (long bit . aliases) in *el-event-modifiers*
          when (or (equal name long) (member name aliases :test #'equal))
            return (ash 1 bit))))

(defun el-event-parts (event)
  ;; subr.el reads both properties. Function key aliases and read-char
  ;; use the numeric mask, event-basic-type uses the symbolic list.
  (let* ((key (el-intern-literal "event-symbol-element-mask")) (parts (el-get event key)))
    (if (and (consp parts) (symbolp (car parts)) (consp (cdr parts))
             (typep (second parts) '(integer 0 #x0fffffff)))
        parts
        (let ((name (el-symbol-name event)) (start 0) (bits 0))
          (loop for end = (position #\- name :start start)
                for entry = (and end (find (subseq name start end) *el-event-modifiers*
                                         :key #'third :test #'equal))
                while entry do
                  (setq bits (logior bits (ash 1 (second entry))) start (1+ end)))
          (let* ((tail (subseq name start)) (base (el-intern tail)))
            ;; A click has no written prefix. Double and triple events
            ;; have their own modifier instead.
            (when (or (and (= (length tail) 7) (string= "mouse-" tail :end2 6)
                           (char<= #\0 (char tail 6) #\9) (not (logtest bits (logior 2 4 16 32))))
                      (and (> (length tail) 6) (string= "wheel-" tail :end2 6)
                           (not (logtest bits (logior 16 32)))))
              (setq bits (logior bits 8)))
            (el-put event (el-intern-literal "event-symbol-elements")
                    (cons base
                          (loop for bit downfrom 27 to 0
                                when (logbitp bit bits)
                                collect (el-intern (first (find bit *el-event-modifiers* :key #'second))))))
            (el-put event key (list base bits)))))))

(def-el "internal-event-symbol-parse-modifiers" (symbol)
  (el-event-parts symbol)
  (el-get symbol (el-intern "event-symbol-elements")))

(defun el-modified-event (base bits)
  (if (zerop (logandc2 bits 8)) base
      (el-intern
       (with-output-to-string (out)
         (loop for (name bit prefix) in *el-event-modifiers*
               when (and prefix (logbitp bit bits))
                 do (write-string prefix out) (write-char #\- out))
         (write-string (el-symbol-name base) out)))))

(defun el-control-event (code)
  ;; A shifted ASCII letter retains Shift in its control representation.
  (cond ((< code 32) code)
        ((<= 65 code 90) (logior (ash 1 25) (logand code 31)))
        ((or (<= 64 code 95) (<= 97 code 122)) (logand code 31))
        (t (logior (ash 1 26) code))))

(defun el-event-convert-list (description)
  (el-list-length description)
  (let ((bits 0) (base nil))
    (loop for (item . more) on description
          for modifier = (and more (symbolp item) (el-event-modifier (el-symbol-name item)))
          do (cond (modifier (setq bits (logior bits modifier)))
                   (base (el-error "Two bases given in one event"))
                   (t (setq base item))))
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
      ((symbolp base) (el-modified-event base bits))
      (t (el-error "Invalid base event")))))

(defun el-meta-prefix ()
  (let ((prefix (el-value (el-intern-literal "meta-prefix-char"))))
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

;; An event with parameters supplies its head for keymap lookup.  A
;; list of modifiers and a base key is a Lucid-style description.
(defun el-key-event-head (event)
  (if (or (and (symbolp (car event))
               (member (el-symbol-name (car event))
                       '("help-echo" "vertical-line" "mode-line" "tab-line" "header-line") :test #'equal))
          (el-matching-tail event (lambda (item) (not (or (symbolp item) (typep item 'fixnum)))) t)
          (cdr (last event)))
      (car event)
      (el-event-convert-list event)))

(defun el-single-key-description (event &optional no-angles)
  (when (consp event)
    (when (and (integerp (car event)) (integerp (cdr event)))
      (return-from el-single-key-description
        (concatenate 'string (el-describe-character (car event)) ".." (el-describe-character (cdr event)))))
    (setq event (el-key-event-head event)))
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
                            ((consp element) (el-key-event-head element))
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
             (when (symbolp event)
               (let ((parts (el-event-parts event)))
                 (setq event (el-modified-event (first parts) (second parts)))))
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
  (setq map (el-keymap map t :load))
  (loop for (event . rest) on (el-key-events key t) do
    (unless rest (return (el-map-bind map event binding remove)))
    (let ((prefix (el-map-entry map event t)))
      (unless prefix
        (when remove (return))
        (let ((parent (el-keymap (el-map-entry map event) nil :load)))
          (setq prefix (el-make-map))
          (when parent (el-set-map-parent prefix parent))
          (el-map-bind map event prefix nil)))
      (setq map (or (el-keymap prefix nil :load) (el-error "Key sequence starts with a non-prefix key"))))))

(defun el-lookup-maps (object &optional access)
  (cond ((or (null object) (and (consp object) (not (el-keymap-list-p object))))
         (el-list-length object)
         ;; A list of maps can also contain ordinary keymap entries.
         ;; In particular, help.el probes the cdr of a sparse keymap.
         (let (maps entries)
           (flet ((flush ()
                    (when entries
                      (push (cons (el-keymap-marker) (nreverse entries)) maps)
                      (setq entries nil))))
             (dolist (item object)
               (let ((map (el-keymap item nil access)))
                 (cond (map (flush) (push map maps))
                       (item (push item entries)))))
             (flush))
           (nreverse maps)))
        (t (list (el-keymap object t access)))))

(defun el-lookup-event (maps event defaults)
  ;; A complete key shadows everything below it. A prefix can have
  ;; continuations in several maps. Keep their precedence for the next key.
  (let (prefixes expanded)
    (loop while maps for map = (pop maps) do
      (cond
        ((el-map-child-p (cadr map))
         ;; A composed prefix is itself a usable keymap. Expand nested
         ;; compositions iteratively, visiting each at most once.
         (unless (member map expanded :test #'eq)
           (push map expanded)
           (let ((tail (cdr map)) children)
             (loop while (el-map-child-p (car tail))
                   do (push (el-keymap (pop tail) t :load) children))
             (when tail
               (push (if (el-keymap-list-p tail) tail (cons (el-keymap-marker) tail)) maps))
             (setq maps (nreconc children maps)))))
        (t
         (multiple-value-bind (value found) (el-map-entry map event)
           (unless (or found (not defaults)) (setq value (el-map-entry map t)))
           (when (and value (not (eq value t)))
             (cond ((el-keymapp value) (push value prefixes))
                   (prefixes (return))
                   (t (return-from el-lookup-event value))))))))
    (if (cdr prefixes)
        (cons (el-keymap-marker) (nreverse prefixes))
        (car prefixes))))

(defun el-lookup-events (map events &optional defaults)
  (let ((maps (el-lookup-maps map :load)))
    (unless events (return-from el-lookup-events (if (symbolp map) (car maps) map)))
    (loop for (event . rest) on events for index from 1
          ;; Meta expands to two map accesses but still counts as one
          ;; input event in the "key too long" return value.
          for meta = (and (integerp event) (logbitp 27 event))
          for binding = (if meta
                            (let* ((escape (el-lookup-event maps (el-meta-prefix) defaults))
                                   (prefix (el-keymap escape nil :load)))
                              (cond (prefix (el-lookup-event (list prefix) (logandc2 event (ash 1 27)) defaults))
                                    (defaults (el-lookup-event maps t nil))))
                            (el-lookup-event maps event defaults))
          do (unless rest (return binding))
             (let ((prefix (el-keymap binding nil :load)))
               (unless prefix (return index))
               (setq maps (list prefix))))))

(defun el-menu-key (key down dashes)
  (labels ((lower (char)
             (let ((code (el-case-code down (char-code char))))
               (if (and dashes (= code 32)) #\- (el-character code))))
           (event (key)
             (if (symbolp key) (el-intern (map 'string #'lower (el-symbol-name key))) key)))
    (map 'vector #'event key)))

(defun el-lookup-key (map key &optional defaults)
  (let* ((found (el-lookup-events map (el-key-events key) defaults))
         ;; keymap.c retries lowercase symbol names for menu entries,
         ;; then replaces spaces with dashes. Unicode precedes the
         ;; buffer case table so language settings cannot hide a binding.
         (unicode (and (or (null found) (numberp found)) (el-character-vector-p key)
                       (plusp (length key)) (eq (aref key 0) (el-intern "menu-bar"))
                       (el-case-property "lowercase"))))
    (when unicode
      (dolist (down (list unicode (el-cases-down (el-current-cases))))
        (dolist (dashes '(nil t))
          (let ((events (el-key-events (el-menu-key key down dashes))))
            (setq found (el-lookup-events map events defaults))
            (when (and found (not (numberp found)))
              (return-from el-lookup-key found))))))
    found))

(el-primitives
 ("event-convert-list" (event-desc) el-event-convert-list)
 ("make-sparse-keymap" (&optional prompt) el-make-map)
 ("define-key" (keymap key binding &optional remove) el-define-key)
 ("lookup-key" (keymap key &optional accept-defaults) el-lookup-key)
 ("keymap-parent" (keymap) el-map-parent)
 ("set-keymap-parent" (keymap parent) el-set-map-parent))

(def-el "make-keymap" (&optional prompt) (el-make-map prompt t))
(def-el "keymapp" (object) (el-keymapp object))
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

(defun el-minor-mode-maps (&optional names)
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
                     (when map (push (if names (cons (car pair) map) map) maps))))))))
      (el-list-length emulation)
      (dolist (entry emulation)
        (if (symbolp entry)
            (when (el-default-boundp entry) (collect-maps (el-value entry)))
            (collect-maps entry)))
      (collect-maps overrides)
      (collect-maps (el-value (el-intern "minor-mode-map-alist")) overrides))
    (nreverse maps)))

(def-el "minor-mode-key-binding" (key &optional accept-default)
  "Return the visible minor mode bindings of KEY as (MODE . BINDING) pairs."
  ;; A leading command shadows every later map. Once a prefix has
  ;; matched, collect all prefix maps, even across intervening commands.
  (let (prefixes)
    (dolist (entry (el-minor-mode-maps t) (nreverse prefixes))
      (let ((binding (el-lookup-key (cdr entry) key accept-default)))
        (when (and binding (not (typep binding 'fixnum)))
          (cond ((el-keymapp binding) (push (cons (car entry) binding) prefixes))
                ((null prefixes) (return (list (cons (car entry) binding))))))))))

;; Like intervals.c (get_local_map), try the character under the
;; cursor before testing what would be inherited on insertion.
(defun el-property-map (pos prop)
  (el-keymap (or (el-get-char-property pos prop) (el-get-pos-property pos prop))))

(defun el-buffer-active-maps (overrides position)
  (let* ((terminal (and overrides (el-value (el-intern "overriding-terminal-local-map"))))
         (override (and overrides (not terminal) (el-value (el-intern "overriding-local-map"))))
         (maps (when *el-global-map* (list *el-global-map*))))
    (when override (return-from el-buffer-active-maps (cons override maps)))
    (let (text pos)
      (cond ((consp position)
             (el-list-length position)
             (let ((string (fifth position)) (offset (sixth position)))
               (when (and (consp string) (el-string-p (car string))
                          (typep (cdr string) '(integer 0 *)) (< (cdr string) (length (car string))))
                 (setq text string))
               (when (and (integerp offset) (<= 1 offset (1+ (el-text-size (el-current-text)))))
                 (setq pos (el-clip-position offset)))))
            ((or (integerp position) (el-marker-p position))
             (setq pos (el-position position))
             (unless (<= (el-point-min) pos (el-point-max))
               (el-signal "args-out-of-range" (list *el-buffer* position))))
            (t (setq pos (el-point))))
      ;; A displayed string has priority over the underlying buffer.
      (flet ((property (name)
               (let ((prop (el-intern name)))
                 (or (and text (el-get-text-property (cdr text) prop (car text)))
                     (and pos (el-property-map pos prop))))))
        (let ((local (or (property "local-map") (el-value (el-intern "mirimacs--local-map"))))
              (keymap (property "keymap")))
          (when local (push local maps))
          (setq maps (nconc (el-minor-mode-maps) maps))
          (when keymap (push keymap maps)))))
    (when terminal (push terminal maps))
    maps))

(defun el-current-active-maps (&optional overrides position)
  (let* ((window (if (consp position) (car position) position))
         (buffer (and (editor-live-window-p window) (editor-window-buffer window))))
    (if (and buffer (not (eq buffer *el-buffer*)))
        (el-with-thread-buffer (buffer) (el-buffer-active-maps overrides position))
        (el-buffer-active-maps overrides position))))

(defun el-command-remapping (command &optional position keymaps)
  (when (symbolp command)
    (let* ((maps (if (and keymaps (not position)) keymaps (el-current-active-maps t position)))
           (value (el-lookup-events maps (list (el-intern "remap") command))))
      (unless (integerp value) value))))

(defun el-key-event-start (event)
  ;; keyboard.h's EVENT_START skips the touch-point ID.  An update
  ;; contains all current contacts and has no single start position.
  (when (consp (cdr event))
    (let ((point (second event)))
      (if (or (eq (car event) (el-intern "touchscreen-begin"))
              (eq (car event) (el-intern "touchscreen-end")))
          (and (consp point) (cdr point))
          point))))

(defun el-key-position (key &optional input)
  ;; A click on a mode line can have a leading symbol in the vector.
  (when (and (el-character-vector-p key) (plusp (length key)))
    (let ((event (aref key (if (and (symbolp (aref key 0)) (> (length key) 1)) 1 0))))
      (when (and (consp event) (symbolp (car event)))
        (let ((kind (el-get (car event) (el-intern "event-kind"))))
          (when (or (eq kind (el-intern "mouse-click"))
                    (and input (eq kind (el-intern "touchscreen"))))
            (el-key-event-start event)))))))

(defun el-key-binding (key &optional defaults no-remap position)
  (let ((events (el-key-events key)))
    (when events
      (let* ((maps (el-current-active-maps t (or position (el-key-position key))))
             (binding (el-lookup-events maps events defaults)))
        (unless (integerp binding)
          (values (or (and binding (not no-remap) (el-command-remapping binding nil maps))
                      binding)
                  binding))))))

(el-defvar (el-intern "where-is-preferred-modifier") nil)

(defun el-mouse-prefix-p (key)
  (when (symbolp key)
    (let ((name (el-symbol-name (first (el-event-parts key)))))
      (member name '("menu-bar" "tab-bar" "tool-bar" "tab-line" "header-line" "mode-line"
                     "mouse-1" "mouse-2" "mouse-3" "mouse-4" "mouse-5")
              :test #'equal))))

(defun el-keymap-search-child (binding)
  ;; Most command symbols name functions. Read the live first cell as
  ;; EL-INDIRECT would, then let EL-KEYMAP resolve aliases without loading.
  (let ((value (if (and binding (symbolp binding)) (el-symbol-function binding) binding)))
    (unless (or (null value) (functionp value))
      (el-keymap value))))

(defun el-keymap-search (maps initial &optional (definition nil matchp) noindirect no-menus)
  ;; Visit prefixes in increasing length within each map. A shared
  ;; submap can have several prefixes, so detect cycles per path.
  (let ((meta (el-meta-prefix)) found)
    (dolist (root maps)
      (let ((level (list (list initial root))) next)
        (loop while (or level next) do
          (unless level (setq level (nreverse next) next nil))
          (let* ((frame (pop level)) (prefix (car frame)) (path (cdr frame)))
            (unless matchp (push (cons (coerce (reverse prefix) 'vector) (car path)) found))
            (dolist (pair (el-keymap-entries (car path)))
              (let* ((key (car pair)) (raw (cdr pair))
                     (binding (if (consp raw) (el-key-element raw nil) raw))
                     (child (el-keymap-search-child binding))
                     (value (if noindirect raw binding))
                     (match (and matchp
                                 (or (if (and (symbolp value) (symbolp definition))
                                         (eq value definition)
                                         (el-eq value definition))
                                     (and (consp definition) (el-equal value definition))))))
                (when (or child match)
                  (let* ((fold (and (not (eq initial prefix)) (integerp key) (eql (car prefix) meta)))
                         (keys (if fold (cons (logior key (ash 1 27)) (cdr prefix))
                                   (cons key prefix))))
                    (when match (push (reverse keys) found))
                    (when (and child (not (member child path :test #'eq))
                               (not (and no-menus (null prefix) (el-mouse-prefix-p key))))
                      ;; After combining ESC and an event, ESC itself
                      ;; is no longer a prefix of the resulting sequence.
                      (let ((entry (cons keys (cons child (if (and fold (not matchp)) (cdr path) path)))))
                        (if fold (push entry level) (push entry next))))))))))))
    (nreverse found)))

(defun el-where-is-candidates (definition maps noindirect no-menus)
  (el-keymap-search maps nil definition noindirect no-menus))

(def-el "accessible-keymaps" (keymap &optional prefix)
  (when prefix (el-length prefix))
  (let* ((events (and prefix (el-key-events prefix)))
         (map (if prefix (el-keymap (el-lookup-events keymap events t)) (el-keymap keymap t))))
    (and map (el-keymap-search (list map) (nreverse events)))))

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
                     ((and (consp keymap) (el-keymapp (car keymap)))
                      ;; Unlike lookup-key, where-is-internal takes only
                      ;; whole maps, never a list of sparse entries.
                      (el-list-length keymap)
                      (loop for map in keymap collect (el-keymap map t :load)))
                     (t (list (el-keymap keymap t :load) *el-global-map*))))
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
(let ((local (el-make-map)))
  (el-set-map-parent local (el-value (el-intern "function-key-map")))
  (el-defvar (el-intern "local-function-key-map") local))
(el-defvar (el-intern "special-event-map") (el-make-map))
(dolist (entry '(("thread-event" "thread-handle-event")
                 ("file-notify" "file-notify-handle-event")
                 ("sleep-event" "ignore")
                 ("config-changed-event" "ignore")))
  (el-define-key (el-value (el-intern "special-event-map"))
                 (vector (el-intern (first entry))) (el-intern (second entry))))

(el-defvar (el-intern "describe-bindings-check-shadowing-in-ranges") nil)

;; help.el sorts, groups and aligns the sparse entries. Character tables
;; can cover all of Unicode in a single entry, so retain the native spans.
(defun el-describe-vector (array prefix describer partial shadow entire-map mention-shadow keymap)
  (let* ((table (el-char-table-p array))
         (check (el-value (el-intern "describe-bindings-check-shadowing-in-ranges")))
         (ignore (eq check (el-intern "ignore-self-insert")))
         (key (vector nil)) (first t))
    (unless (or table (el-vector-p array))
      (el-wrong-type "vector-or-char-table-p" array))
    (progv (list (el-intern "standard-output")) (list *el-buffer*)
      (labels ((binding (maps code)
                 (when maps
                   (setf (aref key 0) code)
                   (let ((val (el-lookup-key maps key t)))
                     (unless (integerp val) val))))
               (show-key (code)
                 (setf (aref key 0) code)
                 (el-insert (el-funcall (el-intern (if keymap "help--key-description-fontified"
                                                        "key-description")) key prefix)))
               (describe (def)
                 (unless keymap (el-funcall (el-intern "indent-to") 16 1))
                 (el-funcall (or describer (el-intern "princ")) def)
                 (unless keymap (el-insert (string #\Newline))))
               (row (start stop def)
                 (when (or (null def)
                           (and partial (symbolp def) (el-get def (el-intern "suppress-keymap"))))
                   (return-from row stop))
                 (let ((other (binding shadow start)) (end stop))
                   (unless (and (or (null other) (el-eq other def) mention-shadow)
                                (or (not entire-map) (el-eq def (binding entire-map start))))
                     (return-from row stop))
                   (when (and table shadow check
                              (not (and ignore (eq def (el-intern "self-insert-command")))))
                     (loop for i from (1+ start) below end
                           unless (el-equal other (binding shadow i)) do (setq end i) (return)))
                   (when first (el-insert (string #\Newline)) (setq first nil))
                   (show-key start)
                   (when (< (1+ start) end) (el-insert " .. ") (show-key (1- end)))
                   (describe def)
                   (when (and other (not (el-eq def other)))
                     (el-funcall (el-intern "goto-char") (1- (el-point)))
                     (el-insert (if (symbolp other)
                                    (el-format "  (currently shadowed by `%s')" other)
                                    "  (currently shadowed)"))
                     (el-funcall (el-intern "goto-char") (1+ (el-point))))
                   end)))
        (if table
            (progn
              ;; Raw bytes use a separate range after Emacs characters.
              (dolist (span (append (el-char-spans array 0 #x3fff7f)
                                    (el-char-spans array #x3fff80 #x3fffff)))
                (destructuring-bind (start end raw) span
                  (loop while (< start end) do (setq start (row start end (el-key-element raw nil))))))
              (let ((default (el-char-table-default array)))
                (when default (el-insert "default") (describe default))))
            (loop with n = (length array) with start = 0
                  while (< start n)
                  for def = (el-key-element (aref array start) nil)
                  for end = (1+ start) do
                    (loop while (and (< end n) (el-equal def (el-key-element (aref array end) nil)))
                          do (incf end))
                    (setq start (row start end def)))))))
  nil)
(def-el "help--describe-vector" (vector prefix describer partial shadow entire-map mention-shadow)
  (el-describe-vector vector prefix describer partial shadow entire-map mention-shadow t))
(def-el "describe-vector" (vector &optional describer)
  (el-describe-vector vector nil describer nil nil nil nil nil))

(def-el "describe-buffer-bindings" (buffer &optional prefix menus)
  "Insert the bindings active in BUFFER, optionally restricted to PREFIX."
  (el-live-buffer (el-check-buffer buffer))
  (let (maps shadow)
    (el-with-thread-buffer (buffer)
      (let ((terminal (editor-variable "overriding-terminal-local-map"))
            (override (editor-variable "overriding-local-map"))
            (local (editor-variable "mirimacs--local-map"))
            (keymap (el-property-map (el-point) (el-intern "keymap")))
            (property (el-property-map (el-point) (el-intern "local-map"))))
        (flet ((record (map title) (when map (push (cons map title) maps))))
          (when terminal (record terminal "Overriding Bindings"))
          (if (and (not terminal) override)
              (record override "Overriding Bindings")
              (progn
                (record keymap "`keymap' Property Bindings")
                (dolist (pair (el-minor-mode-maps t))
                  (record (cdr pair) (el-format "`%s' Minor Mode Bindings" (car pair))))
                (if (and property (not (eq property local)))
                    (record property "`local-map' Property Bindings")
                    (record local (el-format "`%s' Major Mode Bindings" (editor-variable "major-mode"))))))
          (record *el-global-map* "Global Bindings"))))
    (flet ((section (map title &optional transl)
             (when map
               (let ((head (if (and transl (not shadow)) title
                               (concatenate 'string (string (code-char 12)) (string #\Newline) title))))
                 (el-funcall (el-intern "help--describe-map-tree")
                             map (not transl) (unless transl shadow) prefix head (not menus)
                             transl (eq map *el-global-map*) nil buffer))
               (unless transl (push map shadow)))))
      (section (editor-variable "key-translation-map") "Key translations" t)
      (dolist (entry (nreverse maps)) (section (car entry) (cdr entry)))
      (section (editor-variable "local-function-key-map") "Function key map translations" t)
      (when (el-default-boundp (el-intern "input-decode-map"))
        (section (editor-variable "input-decode-map") "Input decoding map translations" t))))
  nil)
