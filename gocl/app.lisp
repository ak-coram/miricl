(in-package #:gocl)

(defclass study-view (react:component)
  ((problem :initform nil :accessor problem)
   (revision :initform 0 :accessor revision)))

(defclass toolbar (react:component) ())
(defclass status-line (react:component) ())
(defclass history-view (react:component)
  ((focus-requested :initform nil :accessor focus-requested)))

(defclass board-view (react:component)
  ((tab-stop :initform nil :accessor tab-stop)))

(defclass board-grid (react:pure-component) ())
(defclass board-coordinates (react:pure-component) ())
(defclass star-points (react:pure-component) ())
(defclass board-intersection (react:pure-component) ())

;; The notebook survives remount and image save. React owns the views.
(defvar *book* (make-instance 'notebook))
(defvar *container* nil)
(defvar *root* nil)
(defvar *view* nil)

(defun size-prop (view) (truncate (react:prop view "size")))

(defun color-name (stone)
  (case stone (#\B "Black") (#\W "White") (otherwise "empty")))

;;; Board

(defun grid-path (size)
  (with-output-to-string (out)
    (loop for index from 2 below size
          for xy = (* 100 index)
          do (format out "M~D 100V~DM100 ~DH~D" xy (* 100 size) xy (* 100 size)))))

(defmethod react:render ((view board-grid))
  (let* ((size (size-prop view))
         (side (* 100 (1- size))))
    (el "g" ()
      (el "path" ("className" "grid" "d" (grid-path size)))
      (el "rect" ("className" "edge" "x" 100 "y" 100 "width" side "height" side)))))

(defmethod react:render ((view board-coordinates))
  (let* ((size (size-prop view))
         (far (+ 65 (* 100 size))))
    (elements (i size)
      (let ((column (string (char *columns* i)))
            (x (* 100 (1+ i)))
            (y (* 100 (- size i))))
        (el "g" ("key" i)
          (el "text" ("x" x "y" 35) column)
          (el "text" ("x" x "y" far) column)
          (el "text" ("x" 35 "y" y) (1+ i))
          (el "text" ("x" far "y" y) (1+ i)))))))

(defmethod react:render ((view star-points))
  (let* ((size (size-prop view))
         (outer (if (= size 9) 3 4))
         (middle (ceiling size 2))
         (locations (list outer middle (- (1+ size) outer)))
         (stars (js:array)))
    (dolist (x locations)
      (dolist (y locations)
        (when (or (/= size 9) (= x y middle) (and (/= x middle) (/= y middle)))
          (js:invoke stars "push"
            (el "circle" ("className" "star" "key" (+ x (* size y))
                          "cx" (* 100 x) "cy" (* 100 y) "r" 7))))))
    stars))

(defmethod react:render ((view board-intersection))
  (let ((size (size-prop view))
        (point (truncate (react:prop view "point")))
        (stone (char (react:prop view "stone") 0)))
    (multiple-value-bind (row column) (floor point size)
      (let ((label (coordinate size point)))
        (el "g" ("className" "point"
                 "transform" (format nil "translate(~D ~D)" (* 100 (1+ column)) (* 100 (- size row)))
                 "data-point" label "data-stone" (string stone)
                 "tabIndex" (react:prop view "tabIndex"))
          (el "title" () (format nil "~A ~A" label (color-name stone)))
          (el "rect" ("x" -50 "y" -50 "width" 100 "height" 100 "fill" "transparent"))
          (el "circle" ("className" "stone" "r" 46))
          (when (react:prop view "lastMove")
            (el "circle" ("className" "last" "r" 17))))))))

(defgeneric handle-event (view type event))

(defun listener (view type)
  (js:callback (lambda (event) (handle-event view type event) js:+undefined+)))

(defmethod react:render ((view board-view))
  (let* ((size (size-prop view))
         (board (react:prop view "board"))
         (last-move (react:prop view "lastMove"))
         (revision (react:prop view "revision"))
         (extent (* 100 (1+ size)))
         (stop (or (tab-stop view) (floor (* size size) 2))))
    (el "div" ("className" "board" "onClick" (listener view :click)
               "onKeyDown" (listener view :key) "onFocus" (listener view :focus))
      (el "svg" ("viewBox" (format nil "0 0 ~D ~D" extent extent)
                 "data-turn" (react:prop view "turn"))
        (el 'board-grid ("size" size "revision" revision))
        (el 'star-points ("size" size "revision" revision))
        (el 'board-coordinates ("size" size "revision" revision))
        (elements (point (* size size))
          (el 'board-intersection
              ("key" point "size" size "point" point "revision" revision
               "stone" (string (char board point))
               "lastMove" (= point last-move)
               "tabIndex" (if (= point stop) 0 -1))))))))

;;; History

(defun history-button (study node)
  ;; A live definition from the editor changes tooltips on the next redraw.
  (declare (notinline move-label))
  (let* ((label (move-label study node))
         (selected (eq node (cursor study)))
         (stone (when (parent node) (turn (parent node)))))
    (el "button" ("data-id" (node-id node)
                  "data-color" (if stone (string stone) "")
                  "data-pass" (if (eq :pass (move node)) "true" js:+undefined+)
                  "tabIndex" (if selected 0 -1)
                  "data-current" (if selected "true" js:+undefined+)
                  "title" (if stone
                              (format nil "Move ~D, ~A ~A" (depth node) (color-name stone) label)
                              label)))))

(defun history-tree (study)
  ;; Parents precede children in the ID vector. Build the nested list from
  ;; the leaves back to the root without recursing down a long game.
  (let* ((nodes (positions study))
         (path (make-array (length nodes) :initial-element nil))
         (rows (make-array (length nodes))))
    (loop for node = (cursor study) then (parent node)
          while node do (setf (aref path (node-id node)) t))
    (loop for i downfrom (1- (length nodes)) to 0
          for node = (aref nodes i) do
      (setf (aref rows i)
            (el "li" ("key" i "className" (if (aref path i) "path" js:+undefined+))
              (history-button study node)
              (when (children node)
                (el "ul" ()
                  (let ((items (js:array)))
                    (dolist (child (children node) items)
                      (js:invoke items "push" (aref rows (node-id child))))))))))
    (el "ul" () (aref rows 0))))

(defmethod react:render ((view history-view))
  (el "aside" ("onClick" (listener view :click) "onKeyDown" (listener view :key))
    (el "h2" () "History")
    (el "div" ("className" "tree") (history-tree (current-study *book*)))
    (el "div" ("className" "keys") "↑ ↓ moves · ← → variations")))

(defun reveal-cursor (view)
  (let* ((tree (query *container* ".tree"))
         (button (query tree "[data-current='true']"))
         (box (js:invoke tree "getBoundingClientRect"))
         (row (js:invoke button "getBoundingClientRect")))
    (when (focus-requested view)
      (setf (focus-requested view) nil)
      (js:invoke button "focus" (js:object "preventScroll" t)))
    (when (or (< (property row "top") (property box "top"))
              (< (property row "left") (property box "left"))
              (> (property row "bottom") (property box "bottom"))
              (> (property row "right") (property box "right")))
      (js:invoke button "scrollIntoView"
        (js:object "block" "nearest" "inline" "nearest" "container" "nearest")))))

(defmethod react:component-did-mount ((view history-view))
  (reveal-cursor view))

(defmethod react:component-did-update ((view history-view) props state snapshot)
  (declare (ignore props state snapshot))
  (reveal-cursor view))

(defmethod react:component-will-unmount ((view history-view))
  (setf (focus-requested view) nil))

;;; Commands and focus

(defun redraw ()
  ;; Explicit editor redraws also invalidate unchanged pure children.
  (when *view*
    (incf (revision *view*))
    (react:force-update *view*))
  (values))

(defun dispatch (action &optional value)
  (let ((study (current-study *book*)))
    (multiple-value-bind (result problem)
        (ecase action
          (:size (switch-size *book* value))
          (:play (play study value))
          (:pass (play study :pass))
          (:undo (undo study))
          (:redo (redo study))
          (:select (select-node study value))
          (:previous (sibling study -1))
          (:next (sibling study 1)))
      (when (or result problem (problem *view*))
        (setf (problem *view*) problem)
        (react:force-update *view*)
        t))))

(defmethod handle-event ((view toolbar) (type (eql :click)) event)
  (let ((button (closest event "button")))
    (when button
      (let ((size (attribute button "data-size"))
            (id (attribute button "id")))
        (cond
          ((stringp size) (dispatch :size (parse-integer size)))
          ((equal id "pass") (dispatch :pass))
          ((equal id "undo") (dispatch :undo))
          ((equal id "redo") (dispatch :redo)))))))

(defmethod handle-event ((view board-view) (type (eql :click)) event)
  (let ((point (closest event "[data-point]")))
    (when point
      (js:invoke point "focus")
      (dispatch :play (attribute point "data-point")))))

(defmethod handle-event ((view board-view) (type (eql :focus)) event)
  ;; Roving focus is independent of play. Change just the two tab stops
  ;; without scheduling another render for every arrow key.
  (let ((point (closest event "[data-point]")))
    (when point
      (let ((prior (query (js:property event "currentTarget") ".point[tabindex='0']")))
        (unless (js:strict-equal prior js:+null+)
          (js:invoke prior "setAttribute" "tabindex" "-1")))
      (js:invoke point "setAttribute" "tabindex" "0")
      (setf (tab-stop view)
            (point-at (size-prop view) (attribute point "data-point"))))))

(defun arrow-direction (key)
  (cond ((equal key "ArrowLeft") :left) ((equal key "ArrowRight") :right)
        ((equal key "ArrowUp") :up) ((equal key "ArrowDown") :down)))

(defmethod handle-event ((view board-view) (type (eql :key)) event)
  (let* ((key (property event "key"))
         (point (closest event "[data-point]"))
         (arrow (arrow-direction key)))
    (cond
      ((and point (member key '("Enter" " ") :test #'equal))
       (js:invoke event "preventDefault")
       (dispatch :play (attribute point "data-point")))
      ((and point arrow)
       (js:invoke event "preventDefault")
       (let* ((size (size-prop view))
              (index (point-at size (attribute point "data-point")))
              (next (+ index (ecase arrow (:left -1) (:right 1) (:up size) (:down (- size))))))
         (when (member next (neighbors size index))
           (let ((selector (format nil "[data-point='~A']" (coordinate size next))))
             (js:invoke (query (js:property event "currentTarget") selector) "focus"))))))))

(defmethod handle-event ((view history-view) (type (eql :click)) event)
  (let ((button (closest event "[data-id]")))
    (when button
      (setf (focus-requested view) (dispatch :select (parse-integer (attribute button "data-id")))))))

(defmethod handle-event ((view history-view) (type (eql :key)) event)
  (let ((arrow (arrow-direction (property event "key"))))
    (when (and arrow (closest event "[data-id]"))
      (js:invoke event "preventDefault")
      (setf (focus-requested view)
            (dispatch (ecase arrow (:up :undo) (:down :redo) (:left :previous) (:right :next)))))))

;;; Application

(defmethod react:render ((view toolbar))
  (let ((selected (size-prop view))
        (turn (react:prop view "turn")))
    (el "header" ("onClick" (listener view :click))
      (el "h1" () "gocl")
      (el "div" ("className" "sizes")
        (elements (i (length *sizes*))
          (let ((size (nth i *sizes*)))
            (el "button" ("key" size "data-size" size
                          "data-selected" (if (= size selected) "true" js:+undefined+))
              (format nil "~D×~D" size size)))))
      (el "div" ("className" "commands")
        (el "button" ("id" "pass") "Pass")
        (el "button" ("id" "undo" "disabled" (react:prop view "disableUndo")) "Undo")
        (el "button" ("id" "redo" "disabled" (react:prop view "disableRedo")) "Redo"))
      (el "span" ("id" "turn" "data-color" turn)
        (format nil "~A to move" (color-name (char turn 0)))))))

(defmethod react:render ((view status-line))
  (el "footer" ()
    (el "span" () "Move " (el "b" ("id" "move") (react:prop view "move")))
    (el "span" ("className" "captures") "Captures "
      (el "span" ("data-color" "B") "Black " (el "b" ("id" "black") (react:prop view "black")))
      (el "span" ("data-color" "W") "White " (el "b" ("id" "white") (react:prop view "white"))))
    (el "span" ("id" "notice") (react:prop view "notice"))))

(defun notice (problem node)
  (case problem
    (:occupied "Point occupied")
    (:suicide "Suicide is illegal")
    (:ko "Ko · play elsewhere first")
    (:outside "Outside the board")
    (otherwise (if (review-p node) "Review · Two passes" ""))))

(defmethod react:render ((view study-view))
  (let* ((study (current-study *book*))
         (size (board-size study))
         (node (cursor study))
         (turn (string (turn node))))
    (el "div" ("className" "study")
      (el 'toolbar ("size" size "turn" turn
                    "disableUndo" (null (parent node)) "disableRedo" (null (preferred node))))
      (el "div" ("className" "workspace")
        ;; Changing size resets the board's roving tab stop.
        (el 'board-view ("key" size "size" size "turn" turn "board" (board node)
                         "lastMove" (if (integerp (move node)) (move node) -1)
                         "revision" (revision view)))
        (el 'history-view ()))
      (el 'status-line ("move" (depth node) "notice" (notice (problem view) node)
                        "black" (black-captures node) "white" (white-captures node))))))

(defmethod react:component-did-mount ((view study-view))
  (setf *view* view))

(defmethod react:component-will-unmount ((view study-view))
  (setf *view* nil))

(defun unmount ()
  (unwind-protect
       (when *root* (js:invoke *root* "unmount"))
    (setf *root* nil *view* nil *container* nil)
    (react:clear-constructors))
  (values))

(defun mount (&optional (container (js:invoke (js:global "document") "getElementById" "app")))
  (unmount)
  (setf *container* container
        *root* (react-dom:create-root container))
  (js:invoke *root* "render" (el 'study-view ()))
  (values))
