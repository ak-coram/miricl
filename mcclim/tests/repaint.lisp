(in-package :cl-user)

(defvar *test-sheet* (clim:frame-top-level-sheet *browser-smoke-frame*))
(defvar *test-port* (clim:port *test-sheet*))
(defvar *partial-damage* nil)
(defvar *partial-dispatched* nil)

(defvar *drag-width* nil)
(defvar *drag-height* nil)

(defun prepare-window-drag-test ()
  ;; A title-bar move must preserve the logical extent even when its
  ;; backing canvas has to round both dimensions up to whole pixels.
  (clim:with-bounding-rectangle* (:width width :height height) *test-sheet*
    (setf *drag-width* (+ (floor width) 1/2)
          *drag-height* (+ (floor height) 1/2)
          (clim:sheet-region *test-sheet*)
          (clim:make-bounding-rectangle 0 0 *drag-width* *drag-height*))))

(defun window-size-matches-drag-p (dx dy)
  (clim:with-bounding-rectangle* (:width width :height height) *test-sheet*
    (and (= width (+ *drag-width* dx)) (= height (+ *drag-height* dy)))))

(defun mark-window-for-drag ()
  (let ((pane (clim:find-pane-named *browser-smoke-frame* 'drawing)))
    (clim:with-output-recording-options (pane :record nil :draw t)
      (clim:draw-rectangle* pane 25 25 35 35 :ink clim:+green+))))

(defun queue-window-drag-mark ()
  ;; A resize can paint synchronously and still have a browser exposure
  ;; awaiting delivery. Put the mark behind that exposure in the frame queue.
  (climi::with-port-locked (*test-port*)
    (loop while (clim:process-next-event *test-port* :timeout 0))
    (clim:dispatch-event *test-sheet*
      (make-instance 'climi::lambda-event :sheet *test-sheet* :thunk #'mark-window-for-drag))))

(defun resize-test-mirror (sheet)
  (let* ((m (clim:sheet-direct-mirror sheet))
         (x (mcclim-browser::mirror-x m))
         (y (mcclim-browser::mirror-y m))
         (right (+ x (1+ (mcclim-browser::mirror-width m))))
         (bottom (+ y (mcclim-browser::mirror-height m))))
    (clim-backend:set-mirror-geometry *test-port* sheet
      (clim:make-rectangle* x y right bottom))))

(defmethod clim:dispatch-repaint :around ((sheet (eql *test-sheet*)) region)
  (if *partial-damage*
      (progn (setf *partial-dispatched* t)
             (call-next-method sheet (clim:make-rectangle* 0 0 3 3)))
      (call-next-method)))

(defvar *nested-show* nil)
(defvar *nested-show-issued* nil)

(defmethod clim:repaint-sheet ((sheet (eql *test-sheet*)) region)
  (declare (ignore region))
  (multiple-value-prog1 (call-next-method)
    (when *nested-show*
      (setf *nested-show* nil *nested-show-issued* t)
      (clim-backend:disable-mirror *test-port* sheet)
      (resize-test-mirror sheet)
      (clim-backend:enable-mirror *test-port* sheet))))

(defvar *clip-button* (clim:find-pane-named *browser-smoke-frame* 'action))
(defvar *clip-parent* (clim:sheet-parent *clip-button*))
(defvar *parent-clip* nil)
(defvar *parent-clip-read* nil)

(defmethod clim:sheet-region :around ((sheet (eql *clip-parent*)))
  (let ((region (call-next-method)))
    (if *parent-clip*
        (progn (setf *parent-clip-read* t)
               (clim:region-intersection region *parent-clip*))
        region)))

(defvar *clip-visits* nil)
(defvar *clip-dispatch* nil)

(defmethod clim:repaint-sheet :around ((sheet (eql *clip-button*)) region)
  (if *clip-dispatch*
      (progn (push :entry *clip-visits*)
             (multiple-value-prog1 (call-next-method)
               (push :exit *clip-visits*)))
      (call-next-method)))

(defmethod clim:repaint-sheet :after ((sheet (eql *clip-button*)) region)
  (declare (ignore region))
  (when *clip-dispatch* (push :after *clip-visits*)))

(defmethod clim:handle-repaint :around ((sheet (eql *clip-button*)) region)
  (if *clip-dispatch*
      (push region *clip-visits*)
      (call-next-method)))

(let* ((visible (climi::sheet-visible-region *clip-button*))
       (extent (clim:sheet-region *clip-button*)))
  (multiple-value-bind (x1 y1 x2 y2) (clim:bounding-rectangle* extent)
    (let* ((*clip-dispatch* t) (*clip-visits* nil)
           (dx (- x2 x1)) (dy (- y2 y1))
           (miss (clim:make-rectangle* (+ x2 dx) y1 (+ x2 dx dx) y2))
           (hit (clim:make-rectangle* (+ x1 (/ dx 4)) (+ y1 (/ dy 4))
                                      (+ x1 (/ dx 2)) (+ y1 (/ dy 2))))
           (polygon (clim:make-polygon* (list x1 y1 x2 y1 x1 y2))))
      (clim:repaint-sheet *clip-button* miss)
      (assert (equal (reverse *clip-visits*) '(:entry :after :exit)))
      (let ((*parent-clip* (clim:transform-region (clim:sheet-transformation *clip-button*) hit))
            (clipped (clim:region-intersection visible hit)))
        (assert (not (clim:region-equal clipped visible)))
        (dolist (damage (list extent polygon))
          (let ((*parent-clip-read* nil)
                (*clip-visits* nil)
                (expected (clim:region-intersection clipped damage)))
            (assert (not (clim:region-equal expected clim:+nowhere+)))
            (clim:invalidate-cached-regions *clip-parent*)
            (clim:repaint-sheet *clip-button* damage)
            (destructuring-bind (enter handled after exit) (reverse *clip-visits*)
              (assert (and *parent-clip-read* (eq enter :entry) (eq after :after)
                           (eq exit :exit) (clim:region-equal expected handled))))))))))

(clim:invalidate-cached-regions *clip-parent*)

;; Read both device values before changing the underlying medium, then check
;; the new values through the same sheet.
(let* ((sheet *clip-button*)
       (medium (clim:sheet-medium sheet))
       (original (clim:medium-transformation medium))
       (clip (clim:medium-clipping-region medium))
       (transform (clim:sheet-device-transformation sheet)))
  (unwind-protect
       (progn
         (clim:sheet-device-region sheet)
         (setf (clim:medium-clipping-region medium) clim:+nowhere+)
         (assert (clim:region-equal (clim:sheet-device-region sheet) clim:+nowhere+))
         (setf (clim:medium-transformation medium)
               (clim:compose-transformations original (clim:make-translation-transformation 4 9)))
         (multiple-value-bind (x y) (clim:transform-position transform 4 9)
           (multiple-value-bind (actual-x actual-y)
               (clim:transform-position (clim:sheet-device-transformation sheet) 0 0)
             (assert (and (= x actual-x) (= y actual-y))))))
    (setf (clim:medium-transformation medium) original
          (clim:medium-clipping-region medium) clip)))

(defvar *other-frame* nil)
(defvar *other-sheet* nil)
(defvar *show-other* nil)
(defvar *other-issued* nil)

(defmethod clim:dispatch-repaint :before ((sheet (eql *test-sheet*)) region)
  (declare (ignore region))
  (when *show-other*
    (setq *show-other* nil *other-issued* t)
    (clim-backend:enable-mirror *test-port* *other-sheet*)))

(defun open-other-window ()
  ;; The top level adopts a disowned frame and disowns it on exit.
  (setq *other-frame* (clim:make-application-frame 'browser-smoke))
  (clim-sys:make-process (lambda () (clim:run-frame-top-level *other-frame* :port *test-port*))
                         :name "Second repaint test window"))

(defun clear-other-window ()
  (setq *other-sheet* (clim:frame-top-level-sheet *other-frame*))
  (clim-backend:disable-mirror *test-port* *other-sheet*)
  (resize-test-mirror *other-sheet*))
