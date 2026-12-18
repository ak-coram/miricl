(in-package #:gocl)

(defclass board-view ()
  ((tab-stop :initform nil :accessor tab-stop)))

(defclass history-view ()
  ((focus-requested :initform nil :accessor focus-requested)))

(defclass study-view ()
  ((book :initform (make-instance 'notebook) :reader book)
   (grid :initform (make-instance 'board-view) :reader grid)
   (history :initform (make-instance 'history-view) :reader history)
   (problem :initform nil :accessor problem)))

(defvar *view* (make-instance 'study-view))

;; Only these bindings refer to browser objects. Unmount clears them before
;; saving an image. Mounting again keeps the view and all three studies.
(defvar *container* nil)
(defvar *root* nil)
(defvar *component* nil)

(defgeneric render (view study))
(defgeneric handle-event (view type event))
(defgeneric did-mount (view component))
(defgeneric did-update (view))
(defgeneric will-unmount (view))

(defun color-name (stone)
  (case stone (#\B "Black") (#\W "White") (otherwise "empty")))

;;; Board

(defun grid-path (size)
  (with-output-to-string (out)
    (loop for index from 2 below size
          for xy = (* 100 index)
          do (format out "M~D 100V~DM100 ~DH~D" xy (* 100 size) xy (* 100 size)))))

(defun coordinates (size)
  (let ((far (+ 65 (* 100 size))))
    (elements (i size)
      (let ((column (string (char *columns* i)))
            (x (* 100 (1+ i)))
            (y (* 100 (- size i))))
        (el "g" ("key" i)
          (el "text" ("x" x "y" 35) column)
          (el "text" ("x" x "y" far) column)
          (el "text" ("x" 35 "y" y) (1+ i))
          (el "text" ("x" far "y" y) (1+ i)))))))

(defun stars (size)
  (let* ((outer (if (= size 9) 3 4))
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

(defun intersection-element (size node point tab-stop)
  (multiple-value-bind (row column) (floor point size)
    (let ((label (coordinate size point))
          (stone (char (board node) point)))
      (el "g" ("key" label "className" "point"
               "transform" (format nil "translate(~D ~D)" (* 100 (1+ column)) (* 100 (- size row)))
               "data-point" label "data-stone" (string stone)
               "tabIndex" (if (= tab-stop point) 0 -1))
        (el "title" () (format nil "~A ~A" label (color-name stone)))
        (el "rect" ("x" -50 "y" -50 "width" 100 "height" 100 "fill" "transparent"))
        (el "circle" ("className" "stone" "r" 46))
        (when (eql point (move node)) (el "circle" ("className" "last" "r" 17)))))))

(defmethod render ((view board-view) study)
  (let* ((size (board-size study))
         (node (cursor study))
         (extent (* 100 (1+ size)))
         (side (* 100 (1- size)))
         (stop (or (tab-stop view) (floor (* size size) 2))))
    (el "div" ("className" "board")
      ;; A new board size needs fresh tab stops, including after an arrow
      ;; key moved focus without requesting a React render.
      (el "svg" ("key" size "viewBox" (format nil "0 0 ~D ~D" extent extent)
                 "data-turn" (string (turn node)))
        (el "g" ()
          (el "path" ("className" "grid" "d" (grid-path size)))
          (el "rect" ("className" "edge" "x" 100 "y" 100 "width" side "height" side))
          (stars size)
          (coordinates size))
        (elements (point (* size size))
          (intersection-element size node point stop))))))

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

(defmethod render ((view history-view) study)
  (el "aside" ()
    (el "h2" () "History")
    (el "div" ("className" "tree") (history-tree study))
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

;;; Commands and focus

(defun redraw ()
  (when *component* (js:invoke *component* "forceUpdate"))
  (values))

(defun dispatch (view action &optional value history-focus)
  (let ((study (current-study (book view))))
    (multiple-value-bind (result problem)
        (ecase action
          (:size (unless (= value (board-size study)) (setf (tab-stop (grid view)) nil))
                 (switch-size (book view) value))
          (:play (play study value))
          (:pass (play study :pass))
          (:undo (undo study))
          (:redo (redo study))
          (:select (select-node study value))
          (:previous (sibling study -1))
          (:next (sibling study 1)))
      (when (or result problem (problem view))
        (setf (problem view) problem
              (focus-requested (history view)) history-focus)
        (redraw)))))

(defmethod handle-event ((view study-view) (type (eql :click)) event)
  (let ((point (closest event "[data-point]"))
        (button (closest event "button")))
    (cond
      (point
       (js:invoke point "focus")
       (dispatch view :play (attribute point "data-point")))
      (button
       (let ((size (attribute button "data-size"))
             (node (attribute button "data-id"))
             (id (attribute button "id")))
         (cond
           ((stringp size) (dispatch view :size (parse-integer size)))
           ((stringp node) (dispatch view :select (parse-integer node) t))
           ((equal id "pass") (dispatch view :pass))
           ((equal id "undo") (dispatch view :undo))
           ((equal id "redo") (dispatch view :redo))))))))

(defmethod handle-event ((view study-view) (type (eql :focus)) event)
  ;; Roving focus is independent of play. Change just the two tab stops
  ;; without scheduling another render for every arrow key.
  (let ((point (closest event "[data-point]")))
    (when point
      (let ((prior (query *container* ".point[tabindex='0']")))
        (unless (js:strict-equal prior js:+null+)
          (js:invoke prior "setAttribute" "tabindex" "-1")))
      (js:invoke point "setAttribute" "tabindex" "0")
      (setf (tab-stop (grid view))
            (point-at (board-size (current-study (book view))) (attribute point "data-point"))))))

(defmethod handle-event ((view study-view) (type (eql :key)) event)
  (let* ((key (property event "key"))
         (point (closest event "[data-point]"))
         (arrow (cond ((equal key "ArrowLeft") :left) ((equal key "ArrowRight") :right)
                      ((equal key "ArrowUp") :up) ((equal key "ArrowDown") :down))))
    (cond
      ((and point (member key '("Enter" " ") :test #'equal))
       (js:invoke event "preventDefault")
       (dispatch view :play (attribute point "data-point")))
      ((and point arrow)
       (js:invoke event "preventDefault")
       (let* ((size (board-size (current-study (book view))))
              (index (point-at size (attribute point "data-point")))
              (next (+ index (ecase arrow (:left -1) (:right 1) (:up size) (:down (- size))))))
         (when (member next (neighbors size index))
           (js:invoke (query *container* (format nil "[data-point='~A']" (coordinate size next))) "focus"))))
      ((and arrow (closest event "[data-id]"))
       (js:invoke event "preventDefault")
       (dispatch view (ecase arrow (:up :undo) (:down :redo) (:left :previous) (:right :next)) nil t)))))

;;; Application class and React lifecycle

(defun toolbar (study)
  (let ((node (cursor study)))
    (el "header" ()
      (el "h1" () "gocl")
      (el "div" ("className" "sizes")
        (elements (i (length *sizes*))
          (let ((size (nth i *sizes*)))
            (el "button" ("key" size "data-size" size
                          "data-selected" (if (= size (board-size study)) "true" js:+undefined+))
              (format nil "~D×~D" size size)))))
      (el "div" ("className" "commands")
        (el "button" ("id" "pass") "Pass")
        (el "button" ("id" "undo" "disabled" (null (parent node))) "Undo")
        (el "button" ("id" "redo" "disabled" (null (preferred node))) "Redo"))
      (el "span" ("id" "turn" "data-color" (string (turn node)))
        (format nil "~A to move" (color-name (turn node)))))))

(defun status-line (node problem)
  (el "footer" ()
    (el "span" () "Move " (el "b" ("id" "move") (depth node)))
    (el "span" ("className" "captures") "Captures "
      (el "span" ("data-color" "B") "Black " (el "b" ("id" "black") (black-captures node)))
      (el "span" ("data-color" "W") "White " (el "b" ("id" "white") (white-captures node))))
    (el "span" ("id" "notice")
      (case problem
        (:occupied "Point occupied")
        (:suicide "Suicide is illegal")
        (:ko "Ko · play elsewhere first")
        (:outside "Outside the board")
        (otherwise (if (review-p node) "Review · Two passes" ""))))))

(defun click (event) (handle-event *view* :click event) js:+undefined+)
(defun key-down (event) (handle-event *view* :key event) js:+undefined+)
(defun focus (event) (handle-event *view* :focus event) js:+undefined+)

(defmethod render ((view study-view) study)
  (el "div" ("className" "study" "onClick" (js:callback #'click)
             "onKeyDown" (js:callback #'key-down) "onFocus" (js:callback #'focus))
    (toolbar study)
    (el "div" ("className" "workspace")
      (render (grid view) study)
      (render (history view) study))
    (status-line (cursor study) (problem view))))

(defmethod did-mount ((view study-view) component)
  (setf *component* component)
  (reveal-cursor (history view)))

(defmethod did-update ((view study-view))
  (reveal-cursor (history view)))

(defmethod will-unmount ((view study-view))
  (setf (focus-requested (history view)) nil
        *component* nil))

;; React passes the receiver and, on update, its previous props and state.
;; Only the mounted instance is needed to request another render.
(defun render-view (component)
  (declare (ignore component))
  (render *view* (current-study (book *view*))))

(defun mounted (component)
  (did-mount *view* component)
  js:+undefined+)

(defun updated (component &rest previous)
  (declare (ignore component previous))
  (did-update *view*)
  js:+undefined+)

(defun unmounting (component)
  (declare (ignore component))
  (will-unmount *view*)
  js:+undefined+)

(defun unmount ()
  (unwind-protect
       (when *root* (js:invoke *root* "unmount"))
    (setf *root* nil *component* nil *container* nil))
  (values))

(defun mount (&optional (container (js:invoke (js:global "document") "getElementById" "app")))
  (unmount)
  (let ((class (js:subclass react:component
                 "render" #'render-view
                 "componentDidMount" #'mounted
                 "componentDidUpdate" #'updated
                 "componentWillUnmount" #'unmounting)))
    (setf *container* container
          *root* (react-dom:create-root container))
    (js:invoke *root* "render" (el class ())))
  (values))
