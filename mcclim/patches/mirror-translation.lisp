;; A window system with a retained surface can move a top-level window
;; without damaging that surface. Other mirrors keep the ordinary repaint.
(defgeneric mirror-retains-contents-p (mirror parent old-transformation old-region
                                      new-transformation new-region)
  (:method (mirror parent old-transformation old-region new-transformation new-region)
    (declare (ignore mirror parent old-transformation old-region new-transformation new-region))
    nil))

