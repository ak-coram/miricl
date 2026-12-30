;;;; The dispatcher owns one version per URI. A region starts and ends
;;;; between complete reader objects. All offsets inside it are relative,
;;;; including comments and lint findings, so an edit moves a suffix
;;;; without walking its trees.
(in-package #:miricl-lsp)

(defstruct region start width count forms comments conditionals invalid lint opaque)
(defstruct node begin finish region kind text children incomplete)

(defun node-start (node)
  (+ (region-start (node-region node)) (node-begin node)))

(defun node-end (node)
  (+ (region-start (node-region node)) (node-finish node)))

(defun parts (node)
  (when node (node-children node)))

(defun atom-text (node)
  (when (and node (eq (node-kind node) :atom)) (node-text node)))

(defun operator-name (node)
  ;; For navigation on incomplete input. Diagnostics additionally verify
  ;; the actual operator's identity in its package and lexical context.
  (when (and node (eq (node-kind node) :list))
    (let ((text (atom-text (first (parts node)))))
      (when text
        (let ((name (string-downcase text)))
          (cond ((eql 0 (search "cl:" name)) (subseq name 3))
                ((eql 0 (search "common-lisp:" name)) (subseq name 12))
                (t name)))))))

(defun document-forms (doc)
  (loop for r across (document-regions doc) append (region-forms r)))

(defun map-range-roots (visitor doc)
  (loop for region across (document-regions doc) do
    (mapc visitor (region-forms region))
    (mapc visitor (region-conditionals region))
    (mapc visitor (reverse (region-comments region)))))

(defun scan-problem (doc region start message &optional (severity 1))
  (setf (region-invalid region) t)
  (when (and (not (document-barrier doc)) (not (region-opaque region))
             (< (length (document-problems doc)) 64))
    (push (list start (min (length (document-text doc)) (1+ start)) message severity)
          (document-problems doc))))

(defun reusable-start (edit region text)
  ;; Edits touching the delimiter just after a token can extend it.
  ;; The shebang at offset zero also depends on its absolute position.
  (let ((start (region-start region)) (delta (edit-shift edit)))
    (unless (region-invalid region)
      (cond ((< (+ start (region-width region)) (edit-from edit)) start)
            ((>= (+ start delta) (edit-until edit))
             (unless (and (not (zerop delta))
                          (zerop (min start (+ start delta)))
                          (<= (+ start delta 2) (length text))
                          (string= "#!" text :start2 (+ start delta) :end2 (+ start delta 2)))
               (+ start delta)))))))

(defun scan-document (doc)
  (let* ((text (document-text doc)) (size (length text)) (point 0)
         (edit (shiftf (document-edit doc) nil)) (old (and edit (edit-regions edit)))
         (next 0) (remaining (1+ size)) (regions (make-array 16 :adjustable t :fill-pointer 0)))
    (loop while (< point size) do
      (checkpoint)
      ;; A changed string, comment or prefix may now swallow old forms.
      ;; Only splice at a boundary reached by both scans.
      (let* ((match (loop while (< next (length old))
                          for start = (reusable-start edit (aref old next) text)
                          when (and start (>= start point)) return start
                          do (incf next)))
             (reuse (and (eql match point) (aref old next)))
             (r (if (and reuse (<= (region-count reuse) remaining)) reuse
                    (make-region :start point)))
             (exhausted (if (eq r reuse)
                            (progn (incf next) (setf (region-start r) point) nil)
                            (scan-region doc r (min size (+ point 2048)
                                                    (if (and match (> match point)) match size))
                                         remaining))))
        (vector-push-extend r regions)
        (when (and (region-opaque r) (not (document-barrier doc)))
          (setf (document-barrier doc) (+ point (region-opaque r))))
        (when exhausted (return))
        (incf point (region-width r))
        (decf remaining (region-count r))))
    (setf (document-regions doc) regions
          (document-problems doc) (nreverse (document-problems doc)))))

(defun at-point-p (node point)
  (and (<= (node-start node) point)
       (or (< point (node-end node))
           (and (= point (node-end node))
                (or (node-incomplete node) (member (node-kind node) '(:atom :function :prefix)))))))

(defun path-at (doc point)
  (let* ((regions (document-regions doc)) (lo 0) (hi (length regions)))
    (when (zerop hi) (return-from path-at nil))
    (loop while (> (- hi lo) 1) for mid = (ash (+ lo hi) -1) do
      (if (< (region-start (aref regions mid)) point) (setf lo mid) (setf hi mid)))
    (loop for i from lo below (min (+ lo 2) (length regions))
          for r = (aref regions i) while (<= (region-start r) point) do
      (let ((comment (find-if (lambda (item) (at-point-p item point)) (region-comments r)))
            (path nil))
        (when comment (return-from path-at (list comment)))
        (loop with items = (region-forms r)
              for node = (find-if (lambda (item) (at-point-p item point)) items)
              while node do
          (push node path)
          (when (member (node-kind node) '(:quoted :opaque)) (return))
          (setf items (parts node))
          (when (and items (> point (node-end (first items))) (equal (operator-name node) "quote"))
            (push (make-node :kind :quoted :region r :begin (node-finish (first items))
                             :finish (node-finish node)) path)
            (return)))
        (when path (return path))))))
