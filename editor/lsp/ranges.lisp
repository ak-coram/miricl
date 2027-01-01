;;;; Structural selections and folds share the synchronized scanner tree.
;;;; Each language supplies the roots, including comments and reader
;;;; syntax that does not participate in binding resolution.
(in-package #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp)

(defun initialize-folding (session text)
  (let ((options (field text "foldingRange")))
    (setf (session-folding-lines session) (eq t (field options "lineFoldingOnly"))
          (session-folding-limit session) (integer-value (field options "rangeLimit") 0))))

(defun selection-chain (session doc nodes)
  ;; A comment or reader prefix can surround a form without being its
  ;; parent in the semantic tree. Reconstruct strict source containment.
  (let* ((start 0) (end (length (document-text doc)))
         (chain (js:object "range" (span session doc start end))))
    (dolist (node (sort nodes #'> :key (lambda (item) (- (node-end item) (node-start item)))) chain)
      (let ((a (node-start node)) (b (node-end node)))
        (when (and (<= start a) (<= b end) (or (< start a) (< b end)))
          (setf chain (js:object "range" (span session doc a b) "parent" chain)
                start a end b))))))

(defun selection-ranges (session doc params)
  (let ((positions (field params "positions")) (result (js:array))
        (paths (make-hash-table)) (text (document-text doc)))
    (unless (json-array-p positions) (invalid))
    ;; Validate all positions before walking the source. Search once for
    ;; each distinct point, then return the chains in the client's order.
    (let* ((requests (loop for i below (truncate (field positions "length")) do (checkpoint)
                           collect (let ((point (offset session doc (field positions i))))
                                     (setf (gethash point paths) nil)
                                     point)))
           (points (coerce (sort (loop for p being the hash-keys of paths collect p) #'<) 'vector)))
      (unless requests (return-from selection-ranges result))
      (labels ((visit (node)
                 (checkpoint)
                 (let ((start (node-start node)) (end (node-end node)) (found nil))
                   (loop for i from (index-before points start) below (length points)
                         for point = (aref points i) while (<= point end) do
                     (when (and (<= start point)
                                (or (< point end) (= point (length text))
                                    (and (at-point-p node point)
                                         (member (char text point) '(#\Space #\Tab #\Newline #\Return)))))
                       (checkpoint)
                       (push node (gethash point paths))
                       (setf found t)))
                   (when found (mapc #'visit (parts node))))))
        (map-range-roots #'visit doc))
      (loop for point across points do
        (checkpoint)
        (setf (gethash point paths) (selection-chain session doc (gethash point paths))))
      (dolist (point requests result)
        (checkpoint)
        (js:invoke result "push" (gethash point paths))))))

(defun folding-range (session doc first last end comment)
  ;; Keep the opening line visible and stop before any sibling text on
  ;; the closing line. Both character positions use the negotiated units.
  (let ((item (js:object "startLine" first "endLine" last)))
    (unless (session-folding-lines session)
      (js:define-data-property item "startCharacter"
        (field (position-at session doc (line-end doc first)) "character"))
      (js:define-data-property item "endCharacter"
        (field (position-at session doc (min end (line-end doc last))) "character")))
    (when comment (js:define-data-property item "kind" "comment"))
    item))

(defun folding-ranges (session doc)
  (when (eql (session-folding-limit session) 0) (return-from folding-ranges (js:array)))
  (let* ((result (js:array)) (limit (session-folding-limit session))
         (lines (document-lines doc)) (text (document-text doc))
         (folds (make-array (length lines) :initial-element nil))
         (rightmost (when (session-folding-lines session)
                      (make-array (length lines) :initial-element 0)))
         (comment-start nil) (previous nil))
    (labels ((record (line end comment)
               ;; One fold per opening line. Prefer the outermost one.
               (let ((prior (aref folds line)))
                 (when (or (not prior) (> end (car prior)))
                   (setf (aref folds line) (cons end comment)))))
             (visit (node)
               (checkpoint)
               (let* ((kind (node-kind node)) (comment (eq kind :comment))
                      (foldable (member kind '(:list :map :vector :set :string :opaque :comment))))
                 (when (or rightmost foldable)
                   (let* ((start (node-start node)) (end (node-end node)) (first (index-before lines start)))
                     (when (and rightmost (not comment))
                       (setf (aref rightmost first) (max start (aref rightmost first))))
                     (cond
                       ((and foldable (< (1+ first) (length lines)) (> end (aref lines (1+ first))))
                        (record first end comment))
                       ((and comment (< start end) (char= (char text start) #\;)
                             (loop for i from (aref lines first) below start
                                   always (member (char text i) '(#\Space #\Tab #\Page))))
                        (if (eql previous (1- first))
                            (record comment-start end t)
                            (setf comment-start first))
                        (setf previous first)))))
                 (mapc #'visit (parts node)))))
      (map-range-roots #'visit doc))
    (loop for entry across folds for first from 0 do
      (checkpoint)
      (when entry
        ;; A final newline in unfinished input leaves an empty line
        ;; outside the fold. A line-only fold must leave a sibling
        ;; form or a new fold on the closing line visible.
        (let* ((end (car entry)) (last (index-before lines (1- end))))
          (when (and rightmost (or (aref folds last) (>= (aref rightmost last) end)))
            (decf last))
          (when (< first last)
            (js:invoke result "push" (folding-range session doc first last end (cdr entry)))
            (when (and limit (zerop (decf limit))) (return))))))
    result))
