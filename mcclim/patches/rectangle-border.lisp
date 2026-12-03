(defun draw-bordered-rectangle* (medium x1 y1 x2 y2 &rest options
                                 &key (border-width 2) (style :inset))
  ;; Clean-polygon treats very small edges as coincident. Keep the polygon
  ;; path for degenerate, reversed and self-crossing inset contours.
  (unless (and (>= border-width 0)
               (> (- x2 x1) (max 1 (* 2 border-width)))
               (> (- y2 y1) (max 1 (* 2 border-width))))
    (return-from draw-bordered-rectangle*
      (apply #'draw-bordered-polygon medium
             (polygon-points (make-rectangle* x1 y1 x2 y2)) options)))
  (flet ((band (outer inner leading trailing)
           (let ((l (+ x1 outer)) (r (- x2 outer))
                 (u (+ y1 outer)) (b (- y2 outer))
                 (il (+ x1 inner)) (ir (- x2 inner))
                 (iu (+ y1 inner)) (ib (- y2 inner)))
             ;; Same winding, paint order, and CLIM output recording as the
             ;; polygon bevel. Each inner corner is an axis-aligned offset.
             (draw-polygon* medium (list l u il iu il ib l b) :ink leading)
             (draw-polygon* medium (list l b il ib ir ib r b) :ink trailing)
             (draw-polygon* medium (list r b ir ib ir iu r u) :ink trailing)
             (draw-polygon* medium (list r u ir iu il iu l u) :ink leading))))
    (let ((dark *3d-dark-color*) (light *3d-light-color*) (w border-width))
      (ecase style
        (:solid (band 0 w +black+ +black+))
        (:inset (band 0 w dark light))
        (:outset (band 0 w light dark))
        (:mickey-mouse-outset
         (band 0 (/ w 2) +white+ +black+) (band (/ w 2) w light dark))
        (:mickey-mouse-inset
         (band 0 (/ w 2) dark light) (band (/ w 2) w +black+ +white+))
        (:ridge (band 0 (/ w 2) light dark) (band (/ w 2) w dark light))
        (:groove (band 0 (/ w 2) dark light) (band (/ w 2) w light dark))
        (:double (band 0 (/ w 3) +black+ +black+)
                 (band (* 2/3 w) w +black+ +black+))))))
