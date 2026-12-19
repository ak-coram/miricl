;;;; Install in the running browser after a move. Keep all existing peers.
(in-package #:gocl)

(defmethod react:render :around ((view board-grid))
  (el "g" ("data-edited" "yes") (call-next-method)))

(defun record-intersection (view event)
  (js:invoke (js:global "intersectionEvents") "push"
             (js:array event (react:prop view "point"))))

(defmethod react:render :before ((view board-intersection))
  (record-intersection view "render"))

(defmethod react:component-did-mount :after ((view board-intersection))
  (record-intersection view "mount"))

(defmethod react:component-did-update :after ((view board-intersection) props state snapshot)
  (declare (ignore state snapshot))
  (assert (js:strict-equal (js:property props "point") (react:prop view "point")))
  (record-intersection view "update"))

(defmethod react:component-will-unmount :before ((view board-intersection))
  (record-intersection view "unmount"))

(redraw)
