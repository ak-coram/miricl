;;;; Character properties shared by indirect buffers and by miriel's strings.
(in-package #:miriel)

(let ((symbol (el-intern "text-property-default-nonsticky")))
  (el-defvar symbol (mapcar (lambda (name) (cons (el-intern name) t))
                           '("composition" "syntax-table" "display")))
  (el-make-variable-buffer-local symbol))

;; Sparse (start . plist) boundaries. Like the line index, two stacks
;; let sequential writes and edits move just the boundaries they cross.
;; The split follows the last property write, independently of point and
;; the byte gap. Right-hand positions share a bias for insertion/deletion.
;; Before the first boundary, and in an empty index, properties are nil.
(defstruct el-runs
  (left (make-array 0 :adjustable t :fill-pointer 0))
  (right (make-array 0 :adjustable t :fill-pointer 0))
  (bias 0))

(defun el-run-count (runs)
  (if runs (+ (length (el-runs-left runs)) (length (el-runs-right runs))) 0))

(defun el-run-info (runs index)
  (when (>= index 0)
    (let ((left (el-runs-left runs)) (right (el-runs-right runs)))
      (if (< index (length left))
          (let ((run (aref left index))) (values (car run) (cdr run)))
          (let ((run (aref right (- (+ (length left) (length right)) index 1))))
            (values (+ (car run) (el-runs-bias runs)) (cdr run)))))))

(defun el-run-index (runs position)
  (let ((lo -1) (hi (el-run-count runs)))
    (loop while (> (- hi lo) 1)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (<= (el-run-info runs mid) position) (setq lo mid) (setq hi mid))))
    lo))

(defun el-map-property-runs (runs start end function)
  (loop with count = (el-run-count runs)
        for i from (el-run-index runs start) while (< start end)
        do (let ((limit (if (< (1+ i) count) (min end (el-run-info runs (1+ i))) end)))
             (funcall function start limit (nth-value 1 (el-run-info runs i)))
             (setq start limit))))

(defun el-object-runs (object)
  (if (el-buffer-p object)
      (el-text-properties (el-buffer-text object))
      ;; Keep the reader's highest-start-first layout for strings. Use
      ;; a temporary index for range operations only.
      (let ((entries (el-string-runs object)))
        (when entries
          (let ((runs (make-el-runs)))
            (dolist (entry entries runs)
              (vector-push-extend (cons (car entry) (cdr entry)) (el-runs-right runs))))))))

(def-el "object-intervals" (object)
  (let* ((buffer (el-buffer-p object))
         (base (if buffer 1 0))
         (size (cond (buffer (when (el-buffer-name object)
                               (el-text-size (el-buffer-text object))))
                     ((el-string-p object) (el-length object))
                     (t (el-wrong-type "buffer-or-string-p" object))))
         (runs (and size (el-object-runs object)))
         intervals)
    ;; fns.c:collect_interval uses zero-based offsets for the complete
    ;; text and shares the property list, as text-properties-at does.
    (when runs
      (el-map-property-runs runs base (+ base size)
                            (lambda (a b plist)
                              (push (list (- a base) (- b base) plist) intervals))))
    (nreverse intervals)))

(defun el-property-bounds (object from to &optional pointp)
  (let* ((buffer (el-buffer-p object))
         (limit (cond (buffer (1+ (el-text-size (el-buffer-text (el-live-buffer object)))))
                      ((el-string-p object) (el-length object))
                      (t (el-wrong-type "buffer-or-string-p" object))))
         (a (el-position from)) (b (el-position to)))
    (when (> a b) (rotatef a b))
    (when (and (or pointp (/= a b)) (not (<= (if buffer 1 0) a b limit)))
      (el-signal "args-out-of-range" (list from to)))
    (values a b limit)))

(defun el-text-properties-at (position &optional object)
  (unless object (setq object *el-buffer*))
  (multiple-value-bind (index ignore limit) (el-property-bounds object position position t)
    (declare (ignore ignore))
    (when (< index limit)
      (if (el-buffer-p object)
          (let ((runs (el-object-runs object)))
            (nth-value 1 (el-run-info runs (el-run-index runs index))))
          (el-string-properties-at index object)))))

(defun el-get-text-property (position prop &optional object)
  (el-lookup-char-property (el-text-properties-at position object) prop))

(def-el "get-display-property" (position spec &optional object properties)
  (if properties
      (unless (listp properties) (el-wrong-type "listp" properties))
      (setq properties (el-get-text-property position (el-intern "display") object)))
  (flet ((match (item)
           (and (consp item) (consp (cdr item)) (el-eq (car item) spec))))
    (let ((item (cond ((el-character-vector-p properties) (find-if #'match properties))
                      ((and (consp properties) (consp (car properties)))
                       (car (el-matching-tail properties #'match t)))
                      ((match properties) properties))))
      (if (cddr item) (cdr item) (second item)))))

(defun el-overlay-priorities (overlay)
  (let* ((priority (el-lookup-char-property (el-overlay-plist overlay) (el-intern-literal "priority") nil))
         (primary (if (consp priority) (car priority) priority))
         (secondary (and (consp priority) (cdr priority))))
    (values (if (integerp primary) primary 0) (if (integerp secondary) secondary 0))))

(defun el-overlay-precedes-p (a b)
  ;; Compare primary priority, then prefer an inner overlay. Secondary
  ;; priority resolves equal spans and overlaps without containment.
  (multiple-value-bind (pa sa) (el-overlay-priorities a)
    (multiple-value-bind (pb sb) (el-overlay-priorities b)
      (let ((a1 (el-marker-position (el-overlay-front a)))
            (a2 (el-marker-position (el-overlay-rear a)))
            (b1 (el-marker-position (el-overlay-front b)))
            (b2 (el-marker-position (el-overlay-rear b))))
        (cond ((/= pa pb) (> pa pb))
              ((and (>= a1 b1) (<= a2 b2) (or (> a1 b1) (< a2 b2))) t)
              ((and (<= a1 b1) (>= a2 b2) (or (< a1 b1) (> a2 b2))) nil)
              (t (> sa sb)))))))

(defun el-sticky-p (plist key prop)
  (let ((spec (el-lookup-char-property plist key)))
    (or (eq spec t) (and (consp spec) (el-matching-tail spec (lambda (item) (el-eq prop item)))))))

(defun el-sticky-source (prop left right)
  ;; A non-nil sticky value on the left wins a tie. Return the source
  ;; plist so inserted text can inherit the property's stickiness too.
  (let* ((rule (el-assoc prop (el-value (el-intern-literal "text-property-default-nonsticky")) #'el-eq nil))
         (rear (and left (not (cdr rule))
                    (not (el-sticky-p left (el-intern-literal "rear-nonsticky") prop)))))
    (cond ((and rear (el-lookup-char-property left prop)) left)
          ((el-sticky-p right (el-intern-literal "front-sticky") prop) right)
          (rear left))))

(defun el-sticky-property (pos prop buffer)
  (let* ((*el-locals* (el-buffer-locals buffer))
         (left (when (> pos 1) (el-text-properties-at (1- pos) buffer)))
         (right (el-text-properties-at pos buffer)))
    (el-lookup-char-property (el-sticky-source prop left right) prop)))

(defun el-inherited-properties (pos &optional (end pos))
  ;; Only text properties are copied. The overlay marker updates already
  ;; determine which overlays cover the inserted characters. When replacing
  ;; text, take both neighbors outside the old region.
  (let ((left (when (> pos 1) (el-text-properties-at (1- pos))))
        (right (el-text-properties-at end))
        (front (el-intern-literal "front-sticky")) (rear (el-intern-literal "rear-nonsticky"))
        inherited fronts rears)
    (dolist (plist (list left right))
      (loop for (prop) on plist by #'cddr
            unless (or (eq prop front) (eq prop rear) (el-plist-member inherited prop))
              do (let* ((source (el-sticky-source prop left right))
                        (entry (el-plist-member source prop)))
                   (when entry
                     (setq inherited (list* prop (cadr entry) inherited))
                     (when (el-sticky-p source front prop) (push prop fronts))
                     (when (el-sticky-p source rear prop) (push prop rears))))))
    (when fronts (setq inherited (list* front fronts inherited)))
    (when rears (setq inherited (list* rear rears inherited)))
    inherited))

(defun el-get-char-property (position prop &optional object insertion with-overlay)
  (let* ((window (and object (el-window-p object) object))
         (buffer (if window (editor-window-buffer window) (or object *el-buffer*)))
         (pos (el-position position))
         best value)
    (when (el-buffer-p buffer)
      (unless (<= 1 pos (1+ (el-text-size (el-buffer-text (el-live-buffer buffer)))))
        (el-signal "args-out-of-range" (list position)))
      ;; Indirect buffers share the endpoint list. Visit each overlay only
      ;; at its front marker and only in its own buffer.
      (dolist (marker (el-text-overlay-markers (el-buffer-text buffer)))
        (let ((overlay (el-marker-owner marker)))
          (when (and (eq buffer (el-marker-buffer marker))
                     (eq marker (el-overlay-front overlay))
                     (if (and insertion (el-marker-advance marker))
                         (< (el-marker-position marker) pos)
                         (<= (el-marker-position marker) pos))
                     (let ((rear (el-overlay-rear overlay)))
                       (if (and insertion (el-marker-advance rear))
                           (<= pos (el-marker-position rear))
                           (< pos (el-marker-position rear)))))
            (let* ((plist (el-overlay-plist overlay))
                   (item (el-lookup-char-property plist prop nil))
                   (target (and window (el-lookup-char-property plist (el-intern "window") nil))))
              (when (and item (or (not (el-window-p target)) (eq target window))
                         (or (null best) (el-overlay-precedes-p overlay best)))
                (setq best overlay value item)))))))
    (unless best
      (setq value (if (and insertion (el-buffer-p buffer))
                      (el-sticky-property pos prop buffer)
                      (el-get-text-property pos prop buffer))))
    (if with-overlay (cons value best) value)))

(def-el "get-char-property-and-overlay" (position prop &optional object)
  (el-get-char-property position prop object nil t))

(defun el-get-pos-property (position prop &optional object)
  (el-get-char-property position prop object t))

(el-primitives
 ("text-properties-at" (position &optional object) el-text-properties-at)
 ("get-text-property" (position prop &optional object) el-get-text-property)
 ("get-char-property" (position prop &optional object) el-get-char-property)
 ("get-pos-property" (position prop &optional object) el-get-pos-property))

(defun el-invisibility-match (value spec)
  (let ((tail (el-matching-tail spec (lambda (item)
                                       (or (el-eq value item)
                                           (and (consp item) (el-eq value (car item)))))
                                t)))
    (when tail
      (let ((item (car tail)))
        (if (and (consp item) (not (el-eq value item)) (cdr item)) 2 t)))))

(defun el-invisible-p (pos-or-prop)
  (let ((prop (if (or (el-marker-p pos-or-prop)
                      (and (typep pos-or-prop 'fixnum) (>= pos-or-prop 0)))
                  (el-get-char-property pos-or-prop (el-intern-literal "invisible"))
                  pos-or-prop))
        (spec (el-value (el-intern-literal "buffer-invisibility-spec"))))
    (cond ((eq spec t) (not (null prop)))
          ((consp spec)
           ;; Try the whole property first, then its elements in order.
           (or (el-invisibility-match prop spec)
               (and (consp prop)
                    (let (match)
                      (el-matching-tail prop (lambda (item)
                                               (setq match (el-invisibility-match item spec))) t)
                      match)))))))

(el-primitives ("invisible-p" (pos-or-prop) el-invisible-p))

(defun el-display-properties (plist textp hover)
  (values (el-lookup-char-property plist (el-intern-literal "face") textp)
          (and hover (el-lookup-char-property plist (el-intern-literal "mouse-face") textp))
          (and hover (el-lookup-char-property plist (el-intern-literal "pointer") textp))
          (and hover (el-lookup-char-property plist (el-intern-literal "help-echo") textp))))

(defun el-overlay-display-runs (start end window hover)
  ;; Sweep the endpoints once for this patch. Faces merge by attribute.
  ;; For each mouse property the highest priority non-nil value wins.
  (let (events active result (from start))
    (dolist (overlay (el-overlapping-overlays start end nil window))
      (multiple-value-bind (face mouse pointer help)
          (el-display-properties (el-overlay-plist overlay) nil hover)
        (when (or face mouse pointer help)
          (let ((item (list overlay face (and mouse overlay) pointer help)))
            (push (cons (el-marker-position (el-overlay-front overlay)) item) events)
            (push (cons (el-marker-position (el-overlay-rear overlay)) item) events)))))
    (loop for (at . item) in (stable-sort events #'< :key #'car)
          when (and active (< from at)) do
            (push (list from at (loop for entry in active when (second entry) collect (second entry))
                        (some #'third active) (some #'fourth active) (some #'fifth active))
                  result)
          do (setq from at
                   active (if (= at (el-marker-position (el-overlay-rear (car item))))
                              (delete item active :test #'eq)
                              (merge 'list active (list item) #'el-overlay-precedes-p :key #'car))))
    (nreverse result)))

(defun el-map-display-runs (text start end layers hover function)
  ;; Rows are visited in order. Discard finished overlay runs, keeping
  ;; those that extend across a newline for the next row.
  (el-map-property-runs
   (el-text-properties text) start end
   (lambda (a b plist)
     (multiple-value-bind (base mouse pointer help) (el-display-properties plist t hover)
       (loop while (< a b) do
         (loop while (and layers (<= (second (car layers)) a)) do (pop layers))
         (let* ((run (car layers))
                (active (and run (<= (first run) a) run))
                (next (if run (min b (if active (second run) (first run))) b))
                (face (if (third active) (append (third active) (and base (list base))) base)))
           (funcall function a next face (or (fourth active) mouse)
                    (or (fifth active) pointer) (or (sixth active) help))
           (setq a next))))))
  layers)

(defun el-find-text-property (start end prop value object match)
  (unless object (setq object *el-buffer*))
  (multiple-value-bind (a b) (el-property-bounds object start end)
    (el-map-property-runs
     (el-object-runs object) a b
     (lambda (from to plist)
       (declare (ignore to))
       (when (eq match (el-eq (el-lookup-char-property plist prop) value))
         (return-from el-find-text-property from))))))

(def-el "text-property-any" (start end prop value &optional object)
  (el-find-text-property start end prop value object t))
(def-el "text-property-not-all" (start end prop value &optional object)
  (el-find-text-property start end prop value object nil))

(defun el-property-change (position object limit backward &optional (prop nil single))
  (unless object (setq object *el-buffer*))
  (multiple-value-bind (pos ignore full-end) (el-property-bounds object position position t)
    (declare (ignore ignore))
    ;; With no LIMIT, stop at the accessible boundary and return nil.
    ;; An explicit LIMIT takes its place (textprop.c).
    (let* ((buffer (el-buffer-p object))
           (start (if buffer (el-point-min object) 0))
           (end (if buffer (el-point-max object) full-end))
           (raw (and (not backward) (not single) (eq limit t)))
           (limit (cond (raw end) (limit (el-position limit))))
           (bound (or limit (if backward start end))))
      (unless (<= start pos end)
        (el-signal "args-out-of-range" (list position position)))
      (when (= start end) (return-from el-property-change limit))
      (let* ((runs (el-object-runs object)) (count (el-run-count runs))
             (index (el-run-index runs (if backward (1- pos) pos)))
             (plist (nth-value 1 (el-run-info runs index)))
             (value (and single (el-lookup-char-property plist prop))))
        (loop for i = (if backward index (1+ index)) while (<= 0 i (1- count))
              do (let ((boundary (el-run-info runs i)))
                   (when raw (return boundary))
                   (when (or (= boundary (if buffer 1 0))
                             (if backward (<= boundary bound) (>= boundary bound)))
                     (return limit))
                   (incf index (if backward -1 1))
                   (let ((other (nth-value 1 (el-run-info runs index))))
                     (unless (if single (el-eq value (el-lookup-char-property other prop))
                                 (el-same-properties-p plist other))
                       (return boundary))))
              finally (return limit))))))

(def-el "next-single-property-change" (position prop &optional object limit)
  (el-property-change position object limit nil prop))
(def-el "previous-single-property-change" (position prop &optional object limit)
  (el-property-change position object limit t prop))
(def-el "next-property-change" (position &optional object limit)
  (el-property-change position object limit nil))
(def-el "previous-property-change" (position &optional object limit)
  (el-property-change position object limit t))

(defun el-overlay-change (pos backward &optional limit)
  ;; Both markers count, including coincident endpoints on an empty
  ;; overlay. Indirect buffers share their text but not their overlays.
  (let ((bound (if backward (el-point-min) (el-point-max))))
    (when limit
      (setq limit (el-position limit)
            bound (if backward (max bound limit) (min bound limit))))
    (dolist (marker (el-text-overlay-markers (el-current-text)))
      (when (eq *el-buffer* (el-marker-buffer marker))
        (let ((edge (el-marker-position marker)))
          (when (if backward (< bound edge pos) (< pos edge bound))
            (setq bound edge)))))
    bound))

(defun el-char-property-change (position limit backward &optional (prop nil single))
  (let* ((pos (el-position position)) (bound (el-overlay-change pos backward limit)))
    (if single (el-property-change pos nil bound backward prop)
        (el-property-change pos nil bound backward))))

(def-el "next-char-property-change" (position &optional limit)
  (el-char-property-change position limit nil))
(def-el "previous-char-property-change" (position &optional limit)
  (el-char-property-change position limit t))

(defun el-single-char-change (position prop object limit backward)
  (cond ((el-string-p object)
         (el-property-change position object (or limit (if backward 0 (el-length object))) backward prop))
        ((and object (not (eq object *el-buffer*)))
         (el-with-thread-buffer ((el-check-buffer object))
           (el-single-char-change position prop nil limit backward)))
        (t
         (let* ((pos (el-position position))
                (bound (if backward (max (el-point-min) (if limit (el-position limit) (el-point-min)))
                           (min (el-point-max) (if limit (el-position limit) (el-point-max))))))
           (el-region-bounds pos pos)
           (when (if backward (<= pos bound) (>= pos bound)) (return-from el-single-char-change bound))
           ;; A text change can be hidden under an overlay. Likewise a
           ;; marker edge need not change the effective property.
           (flet ((at (p) (el-get-char-property (if backward (1- p) p) prop)))
             (loop with value = (at pos)
                   do (setq pos (el-char-property-change pos bound backward prop))
                   until (or (= pos bound) (not (el-eq value (at pos))))
                   finally (return pos)))))))

(def-el "next-single-char-property-change" (position prop &optional object limit)
  (el-single-char-change position prop object limit nil))
(def-el "previous-single-char-property-change" (position prop &optional object limit)
  (el-single-char-change position prop object limit t))

;;; Fields are runs of the effective property, including overlays. At
;;; an edge the inherited property decides which side owns the position.
(defun el-field-edge (position backward &optional escape limit)
  (let* ((pos (if position (el-position position) (el-point)))
         (field (el-intern-literal "field"))
         (after (el-get-char-property pos field))
         (before (if (> pos 1) (el-get-char-property (1- pos) field) after))
         (side (if backward before after)))
    (if escape
        (when (eq side (el-intern-literal "boundary"))
          (setq pos (el-single-char-change pos field nil limit backward)))
        (let ((inherited (el-get-pos-property pos field)))
          ;; GNU Emacs treats nonsticky prompts as fields even when a
          ;; new character there would inherit neither non-nil value.
          (when (and (not (el-eq inherited side)) (or inherited (not (and before after))))
            (return-from el-field-edge pos))))
    (el-single-char-change pos field nil limit backward)))

(def-el "field-beginning" (&optional pos escape-from-edge limit)
  (el-field-edge pos t escape-from-edge limit))
(def-el "field-end" (&optional pos escape-from-edge limit)
  (el-field-edge pos nil escape-from-edge limit))
(def-el "field-string" (&optional pos)
  (el-copy-buffer-substring (el-field-edge pos t) (el-field-edge pos nil)))
(def-el "field-string-no-properties" (&optional pos)
  (el-buffer-value (el-field-edge pos t) (el-field-edge pos nil)))
(def-el "delete-field" (&optional pos)
  (let ((start (el-field-edge pos t)) (end (el-field-edge pos nil)))
    (unless (= start end) (el-delete-region start end)))
  nil)

(defun el-constrain-to-field (new-pos old-pos &optional escape-from-edge only-in-line inhibit-capture-property)
  (let ((new (if new-pos (el-position new-pos) (el-point))) (old (el-position old-pos))
        (field (el-intern-literal "field")))
    (unless (or (= old new) (el-value (el-intern-literal "inhibit-field-text-motion")))
      (when (and (or (el-get-char-property new field) (el-get-char-property old field)
                     (and (> new 1) (el-get-char-property (1- new) field))
                     (and (> old 1) (el-get-char-property (1- old) field)))
                 (not (and inhibit-capture-property
                           (or (el-get-pos-property old inhibit-capture-property)
                               (and (> old 1) (el-get-char-property old inhibit-capture-property)
                                    (el-get-char-property (1- old) inhibit-capture-property))))))
        (let ((bound (el-field-edge old (< new old) escape-from-edge new)))
          (when (and (/= bound new)
                     (or (not only-in-line)
                         (= (el-line-index (el-current-text) (1- new))
                            (el-line-index (el-current-text) (1- bound)))))
            (setq new bound)
            (unless new-pos (el-goto new))))))
    new))

(el-primitives
 ("constrain-to-field" (new-pos old-pos &optional escape-from-edge only-in-line inhibit-capture-property)
  el-constrain-to-field))

(defun el-check-run-lists (runs start end)
  (when runs
    (el-map-property-runs runs (1- start) (1+ end)
                          (lambda (a b plist)
                            (declare (ignore a b))
                            (el-check-property-list plist)))))

(defun el-check-property-edit (text start end string)
  (el-check-run-lists (el-text-properties text) start end)
  (when string
    (dolist (entry (el-string-runs string)) (el-check-property-list (cdr entry)))))

(defun el-run-top (stack)
  (when (plusp (length stack)) (aref stack (1- (length stack)))))

(defun el-pop-run (stack)
  ;; A removed run can retain arbitrary Lisp objects through its values.
  (prog1 (vector-pop stack) (setf (aref stack (length stack)) nil)))

(defun el-append-run (left run)
  (unless (el-same-properties-p (cdr run) (cdr (el-run-top left)))
    (vector-push-extend run left)))

(defun el-splice-properties (runs start end limit delta replacements &optional keep-boundaries)
  ;; Replace [start,end), anchoring the remaining suffix at end + delta.
  ;; All positions in the index still refer to the text before this edit.
  (unless runs (setq runs (make-el-runs)))
  (let ((left (el-runs-left runs)) (right (el-runs-right runs)) (bias (el-runs-bias runs)))
    (loop while (and (el-run-top left) (>= (car (el-run-top left)) start))
          do (let ((entry (el-pop-run left)))
               (decf (car entry) bias)
               (vector-push-extend entry right)))
    (loop while (and (el-run-top right) (< (+ (car (el-run-top right)) bias) start))
          do (let ((entry (el-pop-run right)))
               (incf (car entry) bias)
               (vector-push-extend entry left)))
    (let ((suffix (cdr (el-run-top left))))
      (loop while (and (el-run-top right) (<= (+ (car (el-run-top right)) bias) end))
            do (setq suffix (cdr (el-pop-run right))))
      (incf (el-runs-bias runs) delta)
      (flet ((add (entry)
               (if keep-boundaries (vector-push-extend entry left) (el-append-run left entry))))
        (dolist (entry replacements) (add entry))
        (when (< end limit) (add (cons (+ end delta) (copy-list suffix))))))
    (unless (zerop (el-run-count runs)) runs)))

(defun el-relocate-properties (text start end added string &optional inherited)
  (let ((delta (- added (- end start))) replacements)
    ;; Inherited properties take precedence on each source run. Ordinary
    ;; insert brings only the string's own properties.
    (when (plusp added)
      (dolist (entry (or (el-string-runs string) '((0))))
        (push (cons (+ start (car entry))
                    (if inherited (el-new-properties (cdr entry) inherited :add)
                        (copy-list (cdr entry))))
              replacements)))
    (setf (el-text-properties text)
          (el-splice-properties (el-text-properties text) start end
                                (- (1+ (el-text-size text)) delta) delta replacements))))

(defun el-properties-to-string (runs start end string &optional keep-empty)
  (let (entries)
    (when runs
      (el-map-property-runs
       runs start end
       (lambda (a b plist)
         (declare (ignore b))
         (el-check-property-list plist)
         (push (cons (- a start) (copy-list plist)) entries))))
    (el-store-string-runs string entries keep-empty)))

(defun el-copy-buffer-properties (text start end string)
  (if (el-text-properties text)
      (el-properties-to-string (el-text-properties text) start end string)
      string))

(defun el-add-face (old value appendp)
  (let ((faces (if (and (consp old) (not (el-keyword-p (car old))))
                   (progn (el-list-length old) old)
                   (list old))))
    (if appendp (append faces (list value)) (cons value faces))))

(defun el-new-properties (old properties operation)
  (case operation
    (:set (copy-list properties))
    (:remove
     (loop for (key value) on old by #'cddr
           unless (member key properties :test #'el-eq) append (list key value)))
    (otherwise
     (let ((new (copy-list old)))
       (loop for (key value) on properties by #'cddr
             for entry = (el-plist-member new key)
             do (cond ((null entry) (setq new (list* key value new)))
                      ((eq operation :add) (setf (cadr entry) value))
                      ((not (el-eq value (cadr entry)))
                       (setf (cadr entry) (el-add-face (cadr entry) value (eq operation :append))))))
       new))))

(defun el-property-undo-records (undo old new start end)
  (loop for (key value) on old by #'cddr
        for entry = (el-plist-member new key)
        unless (and entry (el-eq value (cadr entry)))
          do (push (list* nil key value start end) undo))
  (loop for (key) on new by #'cddr
        unless (el-plist-member old key)
          do (push (list* nil key nil start end) undo))
  undo)

(defun el-commit-properties (object start end properties operation &optional probe)
  (let* ((text (and (el-buffer-p object) (el-buffer-text object)))
         (limit (if text (1+ (el-text-size text)) (el-length object)))
         (runs (el-object-runs object))
         (undo (if (and text (not probe)) (el-undo-list) t))
         (replacep (eq operation :set))
         (suffix end) clean replacements)
    (when (and (null runs) (or (eq operation :remove) (and replacep (null properties))))
      (return-from el-commit-properties nil))
    (el-check-run-lists runs start end)
    (el-map-property-runs
     runs start end
     (lambda (a b old)
       ;; Adding or removing keys preserves the original intervals. Skip
       ;; unchanged ends so a partial edit splits only intervals it changes.
       ;; Setting the entire plist creates one interval over the given range.
       (let ((new (if (and replacep replacements) (cdar replacements)
                      (el-new-properties old properties operation))))
         (cond ((and (not replacep) (el-same-properties-p new old))
                (when replacements
                  (if (= b end) (setq suffix a) (push (cons a old) replacements))))
               (t
                (when probe (return-from el-commit-properties t))
                (unless replacements
                  (when text (el-check-text-change start end))
                  (when (and (not (eq undo t)) (not (el-text-modified text)))
                    (push (setq clean (el-first-change-record)) undo)))
                (unless (eq undo t) (setq undo (el-property-undo-records undo old new a b)))
                (unless (and replacep replacements) (push (cons a new) replacements)))))))
    (when replacements
      (setq replacements (nreverse replacements)
            runs (el-splice-properties runs (caar replacements) suffix limit 0 replacements t))
      (if text
          (progn
            (setf (el-text-properties text) runs (el-text-modified text) t)
            (incf (el-text-tick text))
            (el-end-scroll)
            (when clean (setf (el-text-clean-entry text) clean))
            (unless (eq undo t) (el-set (el-intern "buffer-undo-list") undo nil))
            (when (and *el-view* (eq text (el-view-text *el-view*)))
              (let ((first (el-line-index text (1- start))) (last (el-line-index text (- end 2))))
                (el-damage text first (el-last-line text))
                (unless (= first last) (el-damage text last (el-last-line text))))))
          ;; Only setting a whole string to nil discards its interval tree.
          (el-properties-to-string runs 0 limit object (not (and replacep (= start 0) (= end limit)))))
      t)))

(defun el-change-properties (start end properties object operation)
  (unless object (setq object *el-buffer*))
  (let ((buffer (el-buffer-p object)))
    (when (and buffer (not (eq object *el-buffer*)))
      (return-from el-change-properties
        (el-with-thread-buffer (object)
          (el-change-properties start end properties object operation))))
    (if (eq operation :remove)
        (el-list-length properties)
        (progn
          (unless (listp properties) (setq properties (list properties nil)))
          (el-check-property-list properties)))
    (multiple-value-bind (a b) (el-property-bounds object start end)
      (when (= a b) (return-from el-change-properties nil))
      ;; Defer the real update until after a possible callback. It can
      ;; replace the text, edit the range or change the property list.
      (let (hooks)
        (when (and buffer (el-need-change-probe-p))
          (unless (el-commit-properties object a b properties operation t)
            (return-from el-change-properties nil))
          (setq hooks (el-before-change a b)))
        (when (miricl-threads:without-interrupts
                (el-property-bounds object a b)
                (if (eq operation :remove) (el-list-length properties) (el-check-property-list properties))
                (el-commit-properties object a b properties operation))
          (when buffer (el-after-change hooks a b (- b a)))
          t)))))

(defun el-undo-property-change (record)
  (unless (and (consp (cdr record)) (consp (cddr record)) (consp (cdddr record))
               (integerp (fourth record)) (integerp (cddddr record)))
    (el-error "Invalid text property undo record"))
  (el-change-properties (fourth record) (cddddr record)
                        (list (second record) (third record)) nil :add))

(def-el "put-text-property" (start end prop value &optional object)
  (el-change-properties start end (list prop value) object :add)
  nil)
(def-el "add-text-properties" (start end properties &optional object)
  (el-change-properties start end properties object :add))
(def-el "set-text-properties" (start end properties &optional object)
  (el-change-properties start end properties object :set))
(def-el "remove-list-of-text-properties" (start end properties &optional object)
  (el-change-properties start end properties object :remove))
(def-el "remove-text-properties" (start end properties &optional object)
  (when (consp properties)
    (el-list-length properties)
    (setq properties (loop for key on properties by #'cddr collect (car key))))
  (el-change-properties start end (and (listp properties) properties) object :remove))
(def-el "add-face-text-property" (start end face &optional appendp object)
  (el-change-properties start end (list (el-intern "face") face) object
                        (if appendp :append :prepend))
  nil)
