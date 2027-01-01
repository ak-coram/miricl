;;;; Overlay objects and their marker endpoints.  subr.el supplies copy-overlay.
(in-package #:miriel)

(defstruct el-overlay front rear plist)
(setf (gethash 'el-overlay *el-struct-types*) (el-intern "overlay"))
(setf (gethash 'el-overlay *el-equal-components*)
      (lambda (ov) (list* (el-overlay-front ov) (el-overlay-rear ov) (el-overlay-plist ov))))


(setf (gethash 'el-overlay *el-object-printers*)
      (lambda (overlay out noescape)
        (declare (ignore noescape))
        (let* ((start (el-overlay-front overlay)) (buffer (el-marker-buffer start)))
          (if buffer
              (format out "#<overlay from ~D to ~D in ~A>" (el-marker-position start)
                      (el-marker-position (el-overlay-rear overlay)) (el-display-string (el-buffer-name buffer)))
              (write-string "#<overlay in no buffer>" out)))))

(defun el-check-overlay (object)
  (if (el-overlay-p object) object (el-wrong-type "overlayp" object)))

(defun el-damage-overlay (overlay)
  ;; A move can change two buffers. Invalidate the affected rows in
  ;; the cached view without editing text or changing its modification tick.
  (let* ((front (el-overlay-front overlay)) (buffer (el-marker-buffer front)))
    (when (and *el-view* buffer (eq buffer (el-view-buffer *el-view*)))
      (let* ((text (el-buffer-text buffer)) (last (el-last-line text))
             (start (el-marker-position front))
             (end (el-marker-position (el-overlay-rear overlay))))
        (when (and end (< start end))
          (el-damage text (el-line-index text (1- start)) last)
          (el-damage text (el-line-index text (- end 2)) last))))))

(defun el-delete-overlay (overlay)
  (el-check-overlay overlay)
  (el-damage-overlay overlay)
  (el-set-marker (el-overlay-front overlay) nil)
  (el-set-marker (el-overlay-rear overlay) nil)
  nil)

(defun el-overlay-relocated (overlay &optional insertion)
  ;; Both markers have moved.  For an empty overlay with only the front
  ;; advancing, insertion leaves both endpoints before the inserted text.
  (let* ((front (el-overlay-front overlay))
         (end (el-marker-position (el-overlay-rear overlay))))
    (when (and end (>= (el-marker-position front) end))
      (setf (el-marker-position front) end)
      (when (and (not insertion)
                 (el-lookup-char-property (el-overlay-plist overlay) (el-intern "evaporate") nil))
        (el-delete-overlay overlay))))
  overlay)

(defun el-overlay-position (value buffer)
  (when (and (el-marker-p value) (not (eq buffer (el-marker-buffer value))))
    (el-signal "error" (list "Marker points into wrong buffer" value)))
  (el-position value))

(defun el-move-overlay (overlay beg end &optional buffer)
  (el-check-overlay overlay)
  ;; Validate both positions before moving either endpoint.  el-set-marker
  ;; clips to the destination buffer and handles a change of buffer.
  (let* ((front (el-overlay-front overlay))
         (target (el-live-buffer (el-check-buffer (or buffer (el-marker-buffer front) *el-buffer*))))
         (a (el-overlay-position beg target))
         (b (el-overlay-position end target)))
    (el-damage-overlay overlay)
    (el-set-marker front (min a b) target)
    (el-set-marker (el-overlay-rear overlay) (max a b) target)
    (el-damage-overlay overlay)
    (el-overlay-relocated overlay)))

(el-primitives
 ("overlayp" (object) el-overlay-p)
 ("move-overlay" (overlay beg end &optional buffer) el-move-overlay)
 ("delete-overlay" (overlay) el-delete-overlay))

;; Since Emacs 29.1 this only validates its argument (buffer.c).
(def-el "overlay-recenter" (position)
  (el-position position)
  nil)

(def-el "next-overlay-change" (pos)
  (el-overlay-change (el-position pos) nil))
(def-el "previous-overlay-change" (pos)
  (el-overlay-change (el-position pos) t))

(defun el-overlapping-overlays (beg end empty &optional window strict-end)
  ;; Indirect buffers share marker storage. Count only the front marker
  ;; in the current buffer, even for an empty overlay with two markers.
  (loop for marker in (el-text-overlay-markers (el-current-text))
        for overlay = (el-marker-owner marker)
        when (and (eq marker (el-overlay-front overlay)) (eq *el-buffer* (el-marker-buffer marker))
                  (let ((a (el-marker-position marker)) (b (el-marker-position (el-overlay-rear overlay))))
                    (if (= a b)
                        (and empty (<= beg a end)
                             (or (< a end) (= beg end)
                                 (and (not strict-end) (= end (1+ (el-text-size (el-current-text)))))))
                        (and (< a end) (> b beg))))
                  (or (not window)
                      (let ((target (el-lookup-char-property (el-overlay-plist overlay) (el-intern "window") nil)))
                        (or (not (el-window-p target)) (eq target window)))))
          collect overlay))

(defun el-overlay-change-hooks (start end)
  ;; As in buffer.c:report_overlay_modification, collect callbacks
  ;; before invoking any of them. At an insertion both endpoints of
  ;; an empty overlay match, regardless of their insertion types.
  (let* ((insert (= start end))
         (overlays (el-overlapping-overlays (if insert (1- start) start)
                                            (if insert (1+ end) end) t))
         hooks)
    (dolist (overlay (stable-sort overlays #'< :key (lambda (ov) (el-marker-position (el-overlay-front ov)))))
      (let ((a (el-marker-position (el-overlay-front overlay)))
            (b (el-marker-position (el-overlay-rear overlay))))
        (flet ((record (key)
                 (let ((fns (el-lookup-char-property (el-overlay-plist overlay) (el-intern key) nil)))
                   (when fns
                     (el-list-length fns)
                     (push (cons overlay (copy-list fns)) hooks)))))
          (when (and insert (= start a)) (record "insert-in-front-hooks"))
          (when (and insert (= start b)) (record "insert-behind-hooks"))
          (when (and (< a end) (< start b)) (record "modification-hooks")))))
    (nreverse hooks)))

(defun el-run-overlay-change-hooks (hooks start end &optional old)
  (dolist (entry hooks)
    (let ((overlay (car entry)))
      ;; Earlier callbacks may have deleted or moved this overlay.
      (when (eq *el-buffer* (el-marker-buffer (el-overlay-front overlay)))
        (dolist (fn (cdr entry))
          (if old (el-funcall fn overlay t start end old)
              (el-funcall fn overlay nil start end)))))))

(def-el "overlay-lists" ()
  ;; GNU 31.1 buffer.c traverses [BEG, Z), independent of narrowing.
  ;; Unlike overlays-in, only a point query includes an empty overlay at Z.
  (list (el-overlapping-overlays 1 (1+ (el-text-size (el-current-text))) t nil t)))

(def-el "delete-all-overlays" (&optional buffer)
  (let ((target (el-check-buffer (or buffer *el-buffer*))))
    (when (el-buffer-name target)
      (el-with-thread-buffer (target)
        ;; Include narrowing's hidden text and empty overlays at Z.
        (dolist (overlay (el-overlapping-overlays 1 (1+ (el-text-size (el-current-text))) t))
          (el-delete-overlay overlay)))))
  nil)

(def-el "overlays-in" (beg end)
  (el-overlapping-overlays (el-position beg) (el-position end) t))

(def-el "overlays-at" (position &optional sorted)
  (let* ((pos (el-position position))
         (overlays (el-overlapping-overlays pos (1+ pos) nil (and (el-window-p sorted) sorted))))
    (if sorted (sort overlays #'el-overlay-precedes-p) overlays)))

(defun el-make-overlay (beg end &optional buffer front-advance rear-advance)
  (let* ((front (make-el-marker :advance (not (null front-advance))))
         (rear (make-el-marker :advance (not (null rear-advance))))
         (overlay (make-el-overlay :front front :rear rear)))
    (setf (el-marker-owner front) overlay (el-marker-owner rear) overlay)
    (el-move-overlay overlay beg end buffer)))

(el-primitives ("make-overlay" (beg end &optional buffer front-advance rear-advance) el-make-overlay))

(defun el-clone-overlays (source target)
  ;; The two buffers share their text. Walk the original marker list
  ;; while the clone's new endpoints are pushed on the front.
  (dolist (front (el-text-overlay-markers (el-buffer-text source)))
    (let ((overlay (el-marker-owner front)))
      (when (and (eq (el-marker-buffer front) source) (eq front (el-overlay-front overlay)))
        (let* ((rear (el-overlay-rear overlay))
               (copy (el-make-overlay (el-marker-position front) (el-marker-position rear) target
                                      (el-marker-advance front) (el-marker-advance rear))))
          (setf (el-overlay-plist copy) (copy-list (el-overlay-plist overlay))))))))

(def-el "overlay-start" (overlay)
  (el-marker-position (el-overlay-front (el-check-overlay overlay))))
(def-el "overlay-end" (overlay)
  (el-marker-position (el-overlay-rear (el-check-overlay overlay))))
(def-el "overlay-buffer" (overlay)
  (el-marker-buffer (el-overlay-front (el-check-overlay overlay))))
(def-el "overlay-properties" (overlay)
  (copy-list (el-overlay-plist (el-check-overlay overlay))))
(def-el "overlay-get" (overlay prop)
  (el-lookup-char-property (el-overlay-plist (el-check-overlay overlay)) prop nil))
(def-el "overlay-put" (overlay prop value)
  (let* ((plist (el-overlay-plist (el-check-overlay overlay)))
         (entry (el-plist-member plist prop)))
    (if entry (setf (cadr entry) value)
        (setf (el-overlay-plist overlay) (list* prop value plist))))
  (el-damage-overlay overlay)
  (when (and value (eq prop (el-intern "evaporate"))) (el-overlay-relocated overlay))
  value)
