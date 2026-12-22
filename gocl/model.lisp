;;;; One tree per board size. Only a position's children and preferred
;;;; continuation change after it is added to the study.
(defpackage #:gocl
  (:use #:cl)
  (:export #:study #:board-position #:notebook #:current-study #:switch-size
           #:board-size #:black-name #:white-name #:komi
           #:positions #:cursor #:node-id #:parent #:children
           #:move #:depth #:board #:turn #:black-captures #:white-captures
           #:review-p #:coordinate #:move-label
           #:play #:select-node #:undo #:redo #:sibling
           #:import-sgf #:export-sgf
           #:mount #:unmount #:redraw))
(in-package #:gocl)

(defparameter *sizes* '(9 13 19))
(defparameter *columns* "ABCDEFGHJKLMNOPQRST")

(defclass board-position ()
  ((id :initarg :id :reader node-id)
   (parent :initarg :parent :initform nil :reader parent)
   (children :initform nil :accessor children)
   (preferred :initform nil :accessor preferred)
   (move :initarg :move :initform nil :reader move)
   (depth :initarg :depth :initform 0 :reader depth)
   (board :initarg :board :reader board)
   (turn :initarg :turn :initform #\B :reader turn)
   (black :initarg :black :initform 0 :reader black-captures)
   (white :initarg :white :initform 0 :reader white-captures)
   (passes :initarg :passes :initform 0 :reader passes)))

(defclass study ()
  ((size :initarg :size :reader board-size)
   (black-name :initarg :black-name :initform nil :reader black-name)
   (white-name :initarg :white-name :initform nil :reader white-name)
   (komi :initarg :komi :initform nil :reader komi)
   (positions :initform (make-array 16 :adjustable t :fill-pointer 0)
              :reader positions)
   (cursor :accessor cursor)))

(defmethod initialize-instance :after ((study study) &key initial-board (first-turn #\B))
  (let* ((size (board-size study))
         (board (or initial-board (make-string (* size size) :initial-element #\.)))
         (start (make-instance 'board-position :id 0 :board board :turn first-turn)))
    (vector-push-extend start (positions study))
    (setf (cursor study) start)))

(defclass notebook ()
  ((studies :initform (loop for size in *sizes* collect (make-instance 'study :size size))
            :reader studies)
   (current :accessor current-study)))

(defmethod initialize-instance :after ((book notebook) &key)
  (setf (current-study book) (first (studies book))))

(defun switch-size (book size)
  (let ((study (find size (studies book) :key #'board-size)))
    (when study (setf (current-study book) study))))

(defun review-p (node)
  (>= (passes node) 2))

;; The bottom left corner is point zero. A move is a point, :PASS, or
;; NIL at the root. Coordinates are for display and interactive play.
(defun coordinate (size point)
  (multiple-value-bind (row column) (floor point size)
    (format nil "~C~D" (char *columns* column) (1+ row))))

(defun point-at (size label)
  (when (<= 2 (length label) 3)
    (let ((column (position (char label 0) *columns*))
          (row (parse-integer label :start 1 :junk-allowed t)))
      (when (and column (< column size) row (<= 1 row size))
        (let ((point (+ column (* size (1- row)))))
          (when (string= label (coordinate size point)) point))))))

(defun move-label (study node)
  (case (move node)
    ((nil) "Start")
    (:pass "Pass")
    (otherwise (coordinate (board-size study) (move node)))))

(defun neighbors (size point)
  (let ((column (mod point size)) (points nil))
    (when (plusp column) (push (1- point) points))
    (when (< (1+ column) size) (push (1+ point) points))
    (when (>= point size) (push (- point size) points))
    (when (< (+ point size) (* size size)) (push (+ point size) points))
    points))

(defun surrounded-group (size board start)
  "Return the stones of a group without liberties, or NIL on the first liberty."
  (let ((color (char board start))
        (seen (make-array (length board) :element-type 'bit :initial-element 0))
        (pending (list start))
        (stones nil))
    (setf (sbit seen start) 1)
    (loop while pending do
      (let ((point (pop pending)))
        (push point stones)
        (dolist (neighbor (neighbors size point))
          (let ((cell (char board neighbor)))
            (when (char= cell #\.) (return-from surrounded-group nil))
            (when (and (char= cell color) (zerop (sbit seen neighbor)))
              (setf (sbit seen neighbor) 1)
              (push neighbor pending))))))
    stones))

(defun remove-captures (size board point enemy)
  (let ((total 0))
    (dolist (neighbor (neighbors size point))
      (when (char= (char board neighbor) enemy)
        (dolist (stone (surrounded-group size board neighbor))
          (setf (char board stone) #\.)
          (incf total))))
    total))

(defgeneric select-node (study destination))

(defmethod select-node ((study study) (id integer))
  (when (< -1 id (length (positions study)))
    (select-node study (aref (positions study) id))))

(defmethod select-node ((study study) (node board-position))
  ;; A selection deep in a different branch changes redo at every fork
  ;; on its path. Keep the continuation below the selected node intact.
  (when (and (< -1 (node-id node) (length (positions study)))
             (eq node (aref (positions study) (node-id node))))
    (loop for child = node then (parent child)
          while (parent child)
          do (setf (preferred (parent child)) child))
    (setf (cursor study) node)))

(defun undo (study)
  (let ((parent (parent (cursor study))))
    (when parent (setf (cursor study) parent))))

(defun redo (study)
  (let ((child (preferred (cursor study))))
    (when child (setf (cursor study) child))))

(defun sibling (study delta)
  (let* ((node (cursor study))
         (parent (parent node)))
    (when parent
      (let* ((children (children parent))
             (index (+ (position node children) delta)))
        (when (< -1 index (length children))
          (select-node study (nth index children)))))))

(defun opponent (stone)
  (if (char= stone #\B) #\W #\B))

(defun add-position (study move board captures)
  (let* ((node (cursor study))
         (black (char= (turn node) #\B))
         (child (make-instance 'board-position
                  :id (length (positions study)) :parent node :move move
                  :board board :turn (opponent (turn node)) :depth (1+ (depth node))
                  :black (+ (black-captures node) (if black captures 0))
                  :white (+ (white-captures node) (if black 0 captures))
                  :passes (if (eq move :pass) (1+ (passes node)) 0))))
    (vector-push-extend child (positions study))
    (setf (children node) (nconc (children node) (list child))
          (preferred node) child
          (cursor study) child)))

(defgeneric play (study move)
  (:documentation "Return the selected position, or NIL and the reason play was illegal."))

(defmethod play ((study study) move)
  (declare (ignore move))
  (values nil :outside))

(defmethod play ((study study) (label string))
  (let ((point (point-at (board-size study) label)))
    (if point (play study point) (values nil :outside))))

(defmethod play ((study study) (move (eql :pass)))
  (let* ((node (cursor study))
         (child (find move (children node) :key #'move)))
    (if child (select-node study child)
        (add-position study move (board node) 0))))

(defmethod play ((study study) (point integer))
  (let* ((node (cursor study))
         (size (board-size study))
         (child (find point (children node) :key #'move)))
    (cond
      (child (select-node study child))
      ((not (< -1 point (length (board node)))) (values nil :outside))
      ((char/= (char (board node) point) #\.) (values nil :occupied))
      (t
       ;; Only a private candidate board is mutable. Remove enemy groups
       ;; before testing suicide. Simple ko uses this branch's parent.
       (let ((candidate (copy-seq (board node))))
         (setf (char candidate point) (turn node))
         (let ((taken (remove-captures size candidate point (opponent (turn node)))))
           (cond
             ((surrounded-group size candidate point) (values nil :suicide))
             ((and (parent node) (string= candidate (board (parent node))))
              (values nil :ko))
             (t (add-position study point candidate taken)))))))))
