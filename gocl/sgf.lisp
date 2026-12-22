;;;; A playable Go tree from one SGF file. Keep input separate from the
;;;; notebook until every variation has been parsed and replayed.
(in-package #:gocl)

(defparameter *sgf-file-limit* 1048576)
(defparameter *sgf-axis* "abcdefghijklmnopqrs")

(defun sgf-space (text i)
  (loop while (< i (length text))
        for code = (char-code (char text i))
        while (or (= code 32) (<= 9 code 13)) do (incf i))
  i)

(defun sgf-node (text i)
  ;; Read one node, leaving the next delimiter for the tree parser. Even
  ;; ignored values can contain escaped brackets, semicolons and parens.
  (let ((props nil) (end (length text)))
    (flet ((at (c) (and (< i end) (char= (char text i) c))))
      (unless (at #\;) (error "Expected an SGF node at offset ~D." i))
      (setf i (sgf-space text (1+ i)))
      (loop while (and (< i end) (char<= #\A (char text i) #\Z)) do
        (let ((start i) (items nil))
          (loop while (and (< i end) (char<= #\A (char text i) #\Z)) do (incf i))
          (let ((key (subseq text start i)))
            (when (assoc key props :test #'equal) (error "Duplicate SGF property at ~D." start))
            (when (>= (length props) 256) (error "Too many properties in one SGF node."))
            (setf i (sgf-space text i))
            (loop for count from 0 while (at #\[) do
              (when (>= count 4096) (error "Too many SGF values."))
              (let ((begin (incf i)))
                (loop until (at #\]) do
                  (when (>= i end) (error "Unclosed SGF value at offset ~D." begin))
                  (incf i (if (at #\\) 2 1)))
                (push (subseq text begin i) items)
                (setf i (sgf-space text (1+ i)))))
            (unless items (error "Missing SGF value at offset ~D." start))
            (push (cons key (nreverse items)) props)))))
    (values props i)))

(defun sgf-values (props key)
  (cdr (assoc key props :test #'equal)))

(defun sgf-value (props key)
  (let ((items (sgf-values props key)))
    (when (cdr items) (error "Expected a single ~A value." key))
    (first items)))

(defun sgf-name (raw)
  ;; SGF SimpleText drops escaped line breaks and turns hard ones into
  ;; spaces. The scanner already checked for a dangling escape.
  (when raw
    (when (> (length raw) 8192) (error "SGF player name too long."))
    (let ((name
            (with-output-to-string (out)
              (loop for i from 0 below (length raw)
                    for escaped = (char= (char raw i) #\\)
                    for c = (char raw (if escaped (incf i) i)) do
                (cond
                  ((or (char= c #\Return) (char= c #\Newline))
                   (when (and (< (1+ i) (length raw))
                              (char= (char raw (1+ i)) (if (char= c #\Return) #\Newline #\Return)))
                     (incf i))
                   (unless escaped (write-char #\Space out)))
                  ((<= 9 (char-code c) 13) (write-char #\Space out))
                  (t (write-char c out)))))))
      (unless (every (lambda (c) (char= c #\Space)) name) name))))

(defun sgf-komi (raw)
  ;; Keep the decimal spelling exactly. In particular zero is a value.
  (when (and raw (plusp (length raw)))
    (let ((start (if (find (char raw 0) "+-") 1 0))
          (dot (position #\. raw)))
      (unless (and (< start (length raw)) (<= (length raw) 32)
                   (or (not dot) (< start dot (1- (length raw))))
                   (loop for i from start below (length raw)
                         always (or (eql i dot) (char<= #\0 (char raw i) #\9))))
        (error "Expected a decimal number for komi."))
      raw)))

(defun sgf-point (size value)
  ;; SGF starts at the top left and uses every letter, including i.
  (when (= 2 (length value))
    (let ((x (position (char value 0) *sgf-axis*))
          (y (position (char value 1) *sgf-axis*)))
      (when (and x y (< x size) (< y size))
        (return-from sgf-point (+ x (* size (- size 1 y)))))))
  (error "Invalid SGF point on the ~D×~D board." size size))

(defun sgf-setup (props size)
  (let ((board (make-string (* size size) :initial-element #\.)))
    (dolist (key '("AB" "AW" "AE"))
      (dolist (value (sgf-values props key))
        (let* ((area (and (= 5 (length value)) (char= #\: (char value 2))))
               (a (sgf-point size (if area (subseq value 0 2) value)))
               (b (if area (sgf-point size (subseq value 3)) a)))
          (when (or (> (mod a size) (mod b size)) (< (floor a size) (floor b size)))
            (error "Invalid SGF setup rectangle."))
          (loop for y from (floor b size) to (floor a size) do
            (loop for x from (mod a size) to (mod b size) for p = (+ x (* y size)) do
              (unless (char= #\. (char board p)) (error "Overlapping SGF setup stones."))
              (setf (char board p) (char key 1)))))))
    (substitute #\. #\E board)))

(defun sgf-study (props)
  (let* ((sz (or (sgf-value props "SZ") "19"))
         (size (find sz *sizes* :key #'write-to-string :test #'equal))
         (player (sgf-value props "PL"))
         (handicap (sgf-value props "HA")))
    (unless (equal (or (sgf-value props "GM") "1") "1") (error "Expected a Go game."))
    (unless size (error "Choose a 9×9, 13×13 or 19×19 SGF file."))
    (when (and player (not (member player '("B" "W") :test #'equal)))
      (error "Expected PL[B] or PL[W]."))
    (when (and handicap (not (and (<= 1 (length handicap) 3)
                                  (every #'digit-char-p handicap))))
      (error "Invalid handicap."))
    (make-instance 'study :size size :initial-board (sgf-setup props size)
                   :black-name (sgf-name (sgf-value props "PB"))
                   :white-name (sgf-name (sgf-value props "PW"))
                   :komi (sgf-komi (sgf-value props "KM"))
                   :first-turn (cond (player (char player 0))
                                     ((and handicap (>= (parse-integer handicap) 2)) #\W)
                                     (t #\B)))))

(defun sgf-move (study props)
  (let* ((black (sgf-value props "B"))
         (white (sgf-value props "W"))
         (value (or black white))
         (parent (cursor study)))
    (when value
      (when (and black white) (error "Two moves in one SGF node."))
      (when (some (lambda (key) (sgf-values props key)) '("AB" "AW" "AE" "PL"))
        (error "Setup and moves must be in separate SGF nodes."))
      (unless (char= (if black #\B #\W) (turn parent))
        (error "Wrong player at move ~D." (1+ (depth parent))))
      (when (>= (depth parent) 512) (error "SGF line exceeds 512 moves."))
      (let ((move (if (or (equal value "") (equal value "tt")) :pass
                      (sgf-point (board-size study) value)))
            (previous (preferred parent)))
        (when (find move (children parent) :key #'move)
          (error "Duplicate SGF variation at move ~D." (1+ (depth parent))))
        (multiple-value-bind (node reason) (play study move)
          (unless node (error "Illegal move ~D (~(~A~))." (1+ (depth parent)) reason)))
        ;; Ordinary SGF uses the first child as the main continuation.
        (when (and previous (not (sgf-value props "XP")))
          (setf (preferred parent) previous))))))

(defun parse-sgf (text)
  (unless (and (stringp text) (<= (length text) *sgf-file-limit*))
    (error "Expected at most 1 MiB of SGF text."))
  (let ((i (sgf-space text (if (and (plusp (length text)) (= #xfeff (char-code (char text 0))))
                               1 0)))
        (study nil) (stack nil) (selection nil) (omitted nil))
    (flet ((at (c) (and (< i (length text)) (char= (char text i) c)))
           (advance () (setf i (sgf-space text (1+ i)))))
      (unless (at #\() (error "Expected an SGF game starting with '('."))
      (advance)
      (loop for n from 1 do
        (when (> n 4096) (error "SGF exceeds 4096 nodes."))
        (multiple-value-bind (props next) (sgf-node text i)
          (setf i next)
          (if study
              (when (some (lambda (key) (sgf-values props key))
                          '("SZ" "GM" "FF" "CA" "AB" "AW" "AE" "PL" "HA" "PB" "PW" "KM"))
                (error "Game settings and setup are supported only in the first node."))
              (setf study (sgf-study props)))
          (dolist (prop props)
            (unless (member (car prop) '("SZ" "GM" "FF" "CA" "AP" "AB" "AW" "AE" "PL" "HA"
                                         "PB" "PW" "KM" "B" "W" "XC" "XP") :test #'equal)
              (setf omitted t)))
          (sgf-move study props)
          (when (sgf-value props "XC")
            (when selection (error "Multiple SGF cursor markers."))
            (setf selection (cursor study))))
        ;; A closed child can only be followed by a sibling or another
        ;; close. Return directly to its parent without changing redo.
        (let ((closed (at #\))))
          (loop while (at #\)) do
            (advance)
            (unless stack
              (unless (= i (length text)) (error "Expected one SGF game per file."))
              (unless selection
                (setf selection (aref (positions study) 0))
                (loop while (preferred selection) do (setf selection (preferred selection))))
              (select-node study selection)
              (return-from parse-sgf (values study omitted)))
            (setf (cursor study) (pop stack)))
          (cond ((at #\() (push (cursor study) stack) (advance))
                ((or closed (not (at #\;))) (error "Invalid SGF tree at offset ~D." i))))))))

(defun import-sgf (book text)
  "Replace the matching board on success. Return its study and a flag for omitted annotations."
  (multiple-value-bind (study omitted) (parse-sgf text)
    (let ((entry (member (board-size study) (studies book) :key #'board-size)))
      (setf (car entry) study (current-study book) study))
    (values study omitted)))

(defun write-sgf-point (out size point)
  (write-char #\[ out)
  (when (integerp point)
    (write-char (char *sgf-axis* (mod point size)) out)
    (write-char (char *sgf-axis* (- size 1 (floor point size))) out))
  (write-char #\] out))

(defun write-sgf-property (out key value)
  (when value
    (write-string key out)
    (write-char #\[ out)
    (loop for c across value do
      (when (or (char= c #\]) (char= c #\\)) (write-char #\\ out))
      (write-char c out))
    (write-char #\] out)))

(defun export-sgf (study)
  "Write the whole tree in SGF order. Private properties remember the cursor and redo choices."
  (when (> (length (positions study)) 4096) (error "SGF exceeds 4096 nodes."))
  (let* ((size (board-size study))
         (root (aref (positions study) 0))
         (pending (list root)))
    (with-output-to-string (out)
      (format out "(;FF[4]GM[1]CA[UTF-8]SZ[~D]" size)
      (write-sgf-property out "PB" (black-name study))
      (write-sgf-property out "PW" (white-name study))
      (write-sgf-property out "KM" (komi study))
      (dolist (color '(#\B #\W))
        (when (find color (board root))
          (format out "A~C" color)
          (loop for stone across (board root) for p from 0
                when (char= color stone) do (write-sgf-point out size p))))
      (when (char= #\W (turn root)) (write-string "PL[W]" out))
      (loop while pending for item = (pop pending) do
        (if (characterp item)
            (write-char item out)
            (let ((parent (parent item)) (children (children item)))
              (when (> (depth item) 512) (error "SGF line exceeds 512 moves."))
              (when parent
                (format out ";~C" (turn parent))
                (write-sgf-point out size (move item))
                (when (and (eq item (preferred parent)) (not (eq item (first (children parent)))))
                  (write-string "XP[]" out)))
              (when (eq item (cursor study)) (write-string "XC[]" out))
              (cond ((cdr children)
                     (dolist (child (reverse children))
                       (push #\) pending) (push child pending) (push #\( pending)))
                    (children (push (first children) pending))))))
      (write-char #\) out))))
