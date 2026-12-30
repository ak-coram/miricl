;;;; Overlay objects and their marker endpoints.  subr.el supplies copy-overlay.
(in-package #:miriel)

(defstruct el-overlay front rear plist)
(setf (gethash 'el-overlay *el-struct-types*) (el-intern "overlay"))

(defun el-check-overlay (object)
  (if (el-overlay-p object) object (el-wrong-type "overlayp" object)))

(defun el-delete-overlay (overlay)
  (el-check-overlay overlay)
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
    (el-set-marker front (min a b) target)
    (el-set-marker (el-overlay-rear overlay) (max a b) target)
    (el-overlay-relocated overlay)))

(el-primitives
 ("overlayp" (object) el-overlay-p)
 ("move-overlay" (overlay beg end &optional buffer) el-move-overlay)
 ("delete-overlay" (overlay) el-delete-overlay))

;; Since Emacs 29.1 this only validates its argument (buffer.c).
(def-el "overlay-recenter" (position)
  (el-position position)
  nil)

(defun el-overlapping-overlays (beg end empty &optional window)
  ;; Indirect buffers share marker storage. Count only the front marker
  ;; in the current buffer, even for an empty overlay with two markers.
  (loop for marker in (el-text-markers (el-current-text))
        for overlay = (el-marker-owner marker)
        when (and overlay (eq marker (el-overlay-front overlay)) (eq *el-buffer* (el-marker-buffer marker))
                  (let ((a (el-marker-position marker)) (b (el-marker-position (el-overlay-rear overlay))))
                    (if (= a b)
                        (and empty (<= beg a end)
                             (or (< a end) (= beg end) (= end (1+ (el-text-size (el-current-text))))))
                        (and (< a end) (> b beg))))
                  (or (not window)
                      (let ((target (el-lookup-char-property (el-overlay-plist overlay) (el-intern "window") nil)))
                        (or (not (el-window-p target)) (eq target window)))))
          collect overlay))

(def-el "overlays-in" (beg end)
  (el-overlapping-overlays (el-position beg) (el-position end) t))

(def-el "overlays-at" (position &optional sorted)
  (let* ((pos (el-position position))
         (overlays (el-overlapping-overlays pos (1+ pos) nil (and (el-window-p sorted) sorted))))
    (if sorted (sort overlays #'el-overlay-precedes-p) overlays)))

(def-el "make-overlay" (beg end &optional buffer front-advance rear-advance)
  (let* ((front (make-el-marker :advance (not (null front-advance))))
         (rear (make-el-marker :advance (not (null rear-advance))))
         (overlay (make-el-overlay :front front :rear rear)))
    (setf (el-marker-owner front) overlay (el-marker-owner rear) overlay)
    (el-move-overlay overlay beg end buffer)))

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
  (when (and value (eq prop (el-intern "evaporate"))) (el-overlay-relocated overlay))
  value)
