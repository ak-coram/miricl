  ;; Child damage is already in sheet coordinates. Only overlapping damage
  ;; can survive the more expensive native ancestor clipping.
  (when (and (typep region 'rectangle) (not (sheet-direct-mirror sheet)))
    (let ((extent (sheet-region sheet)))
      (when (and (typep extent 'rectangle)
                 (not (region-intersects-region-p extent region)))
        (return-from repaint-sheet nil))))
