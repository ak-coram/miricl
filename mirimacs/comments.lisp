;;;; Comment motion and syntax tokens shared by the expression scanners.
(in-package #:miriel)

(el-defvar (el-intern "forward-comment-function") nil)
(el-defvar (el-intern "parse-sexp-ignore-comments") nil)

(defun el-parse-quoted-p (text table property pos byte)
  ;; Return the run's beginning too, for callers scanning backwards.
  (let (quoted)
    (loop while (> pos (el-point-min)) do
      (multiple-value-bind (code prev) (el-scan-code text byte t)
        (unless (member (logand 255 (el-parse-syntax table property (1- pos) code)) '(9 10))
          (return))
        (decf pos)
        (setq byte prev quoted (not quoted))))
    (values quoted pos byte)))

(defun el-motion-token (text table property pos byte back comments &optional multi)
  ;; Return the code and syntax at point, then the position and byte
  ;; offset across the token. An entire two-character comment marker
  ;; counts as one token when scanning in the appropriate direction.
  (multiple-value-bind (code next) (el-scan-code text byte back)
    (let* ((here (if back (1- pos) pos))
           (syntax (el-parse-syntax table property here code multi))
           (step (if back -1 1)) (end (+ pos step)) overlap)
      (when (and comments (if (eq comments :inside) (logtest #xa0000 syntax)
                              (logbitp (if back 19 16) syntax))
                 (if back (> end (el-point-min)) (< end (el-point-max))))
        (multiple-value-bind (other after) (el-scan-code text next back)
          (let* ((raw (el-parse-syntax table property (+ here step) other multi))
                 (pair (if back (el-comment-pair raw syntax (eq comments :inside) t)
                           (el-comment-pair syntax raw t nil))))
            (when (and pair (not (and back (eq comments :motion)
                                      (el-parse-quoted-p text table property (1- end) after))))
              (when (and (eq comments :inside) (> (1- end) (el-point-min)) (logtest #xa0000 raw))
                (setq overlap (el-comment-pair (el-parse-syntax table property (- end 2)
                                                                (el-scan-code text after t))
                                               raw t t)))
              (setq syntax pair next after end (+ end step))))))
      (values code syntax end next overlap))))

(defun el-comment-from-prefix (end nest style)
  ;; A closer inside another comment can still have a matching starter.
  ;; Advance beyond the outer delimiter on each retry.
  (loop with pos = (el-point-min) while (< pos end)
        for state = (el-parse-state pos end)
        for start = (nth 8 state)
        while (nth 4 state)
        when (and (eql nest (nth 4 state)) (eql style (nth 7 state))) return start
        do (setq pos (+ start 2))))

(defun el-comment-begin (end nest style)
  ;; Newlines often have end-comment syntax even outside comments.
  ;; Stop at the previous ender, keeping the earliest matching starter.
  ;; Nested comments balance instead. When quotes make the distinction
  ;; ambiguous, consult the forward parser.
  (let* ((text (el-current-text)) (table (el-syntax-table)) (property (el-parse-property text))
         (escapes (el-value (el-intern "comment-end-can-be-escaped")))
         (fence (eq style (el-intern "syntax-table")))
         (pos end) (byte (el-byte-offset text (1- pos))) (depth 1) first string-kind)
    (loop while (> pos (el-point-min)) do
      (multiple-value-bind (code syntax prev before overlap)
          (el-motion-token text table property pos byte t (unless fence :inside))
        (when overlap (return-from el-comment-begin (el-comment-from-prefix end nest style)))
        (setq pos prev byte before)
        (let ((class (logand syntax 255)))
          (when (and (member class '(7 11 12 14 15))
                     (or (and (= class 12) (not escapes))
                         (not (el-parse-quoted-p text table property prev before))))
            (cond
              (fence (when (= class 14) (return-from el-comment-begin pos)))
              ((member class '(7 14 15))
               (let ((kind (if (= class 7) code (- class))))
                 (setq string-kind (cond ((null string-kind) kind) ((not (eql string-kind kind)) :mixed)))))
              ((el-comment-matches-p syntax nest style)
               (cond ((= class 12)
                      (if (eq nest t) (return) (incf depth)))
                     (string-kind (return-from el-comment-begin (el-comment-from-prefix end nest style)))
                     ((eq nest t) (setq first pos))
                     ((zerop (decf depth)) (return-from el-comment-begin pos)))))))))
    first))

(defun el-comment-limit (syntax pos back)
  ;; Resume the same parser used for incremental syntax state. A newline
  ;; need not end a comment, e.g. after ordinary Lisp code.
  (let ((style (if (= (logand syntax 255) 14) (el-intern "syntax-table")
                   (el-comment-style syntax)))
        (nest (if (logbitp 22 syntax) 1 t)))
    (if back (el-comment-begin pos nest style)
        (multiple-value-bind (state end)
            (el-parse-state pos (el-point-max) nil nil
                            (list 0 nil nil nil nest nil nil style (1- pos))
                            (el-intern "syntax-table"))
          (unless (nth 4 state) end)))))

(defun el-forward-comment (count)
  (let ((fn (el-value (el-intern "forward-comment-function"))))
    (when fn (return-from el-forward-comment (el-funcall fn count))))
  (unless (integerp count) (el-wrong-type "fixnump" count))
  (let* ((back (minusp count)) (left (abs count))
         (text (el-current-text)) (table (el-syntax-table)) (property (el-parse-property text))
         (pos (el-point)) (byte (el-byte-offset text (1- pos)))
         (limit (if back (el-point-min) (el-point-max))))
    (loop while (and (plusp left) (/= pos limit)) do
      (multiple-value-bind (code syntax end next)
          (el-motion-token text table property pos byte back :motion)
        (let* ((class (logand syntax 255))
               (quoted (and back (el-parse-quoted-p text table property end next)))
               (comment (or (= class 14) (= class (if back 12 11))))
               (stop (when (and comment
                                (not (and quoted (el-value (el-intern "comment-end-can-be-escaped")))))
                       (el-comment-limit syntax end back))))
          (cond (stop (setq pos stop byte (el-byte-offset text (1- pos))) (decf left))
                ((and comment (not back)) (setq pos limit) (return))
                ((or (and (= class 0) (not quoted)) (and (= class 12) (= code 10)))
                 (setq pos end byte next))
                (t (return))))))
    (el-goto pos)
    (zerop left)))

(el-primitives ("forward-comment" (count) el-forward-comment))
