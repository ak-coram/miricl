;;;; Syntax scanning in editor buffers.
(in-package #:miriel)

;; syntax.el advances this position and invalidates it on edits.
(el-defvar (el-intern "syntax-propertize--done") -1)
(el-make-variable-buffer-local (el-intern "syntax-propertize--done"))

(def-el "internal-describe-syntax-value" (syntax)
  "Insert a description of the raw syntax descriptor SYNTAX at point."
  ;; Help must be able to describe even malformed entries.  Read both
  ;; fields before inserting anything, since insertions run change hooks.
  (let* ((code (and (consp syntax) (car syntax)))
         (class (and (typep code 'fixnum) (logand code 255)))
         (match (and class (cdr syntax)))
         (names #("whitespace" "punctuation" "word" "symbol" "open" "close" "prefix" "string"
                  "math" "escape" "charquote" "comment" "endcomment" "inherit"
                  "comment fence" "string fence")))
    (cond
      ((null syntax) (el-insert "default"))
      ((el-char-table-p syntax) (el-insert "deeper char-table ..."))
      ((or (null class) (>= class (length names)) (and match (not (el-character-p match))))
       (el-insert "invalid"))
      (t
       (el-insert-char (el-syntax-class-to-char class))
       (el-insert-char (or match 32))
       ;; Display c before n even though its bit comes after n.
       (loop for bit in '(16 17 18 19 20 21 23 22) for flag across "1234pbcn"
             when (logbitp bit code) do (el-insert-char (char-code flag)))
       (el-insert (format nil "~Cwhich means: " #\Tab))
       (el-insert (aref names class))
       (when match (el-insert ", matches ") (el-insert-char match))
       (loop for bit from 16 to 19 when (logbitp bit code) do
         (el-insert (format nil ",~%~C  is the ~A character of a comment-~A sequence"
                            #\Tab (if (evenp bit) "first" "second") (if (< bit 18) "start" "end"))))
       (when (logbitp 21 code) (el-insert " (comment style b)"))
       (when (logbitp 23 code) (el-insert " (comment style c)"))
       (when (logbitp 22 code) (el-insert " (nestable)"))
       (when (logbitp 20 code)
         (el-insert (el-funcall (el-intern "substitute-command-keys")
                                (format nil ",~%~C  is a prefix character for `backward-prefix-chars'"
                                        #\Tab)))))))
  syntax)

(defun el-skip-char-set (s i)
  ;; Unlike a regexp bracket expression, ] is literal and \ quotes the
  ;; next character. Keep ASCII membership constant-time even for ranges.
  (let ((ascii (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
        (n (length s)) (check-classes t) ranges classes)
    (flet ((code ()
             (when (and (char= (char s i) #\\) (< (1+ i) n)) (incf i))
             (prog1 (char-code (char s i)) (incf i))))
      (loop while (< i n) for c = (char s i)
            ;; An unmatched [: is literal. No later [: can close either.
            for end = (and check-classes (char= c #\[) (< (1+ i) n)
                           (char= (char s (1+ i)) #\:)
                           (or (search ":]" s :start2 (+ i 2)) (setq check-classes nil)))
            do (cond (end (pushnew (el-skip-class (subseq s (+ i 2) end)) classes)
                          (setq i (+ end 2)))
                     ((and (char= c #\\) (= (1+ i) n)) (return))
                     (t (let* ((lo (code))
                               (hi (if (and (< (1+ i) n) (char= (char s i) #\-))
                                       (progn (incf i) (code)) lo)))
                          (when (<= lo hi)
                            (when (< lo 128) (fill ascii 1 :start lo :end (min 128 (1+ hi))))
                            (when (>= hi 128) (push (cons lo hi) ranges))))))))
    (values ascii ranges classes)))

(defun el-skip (set limit backward syntax)
  (unless (el-string-p set) (el-wrong-type "stringp" set))
  (let* ((s (el-string set)) (negate (and (plusp (length s)) (char= (char s 0) #\^)))
         (offset (if negate 1 0)) (text (el-current-text))
         (start (el-point)) (pos start) (byte (el-byte-offset text (1- start)))
         (bound (cond (limit (el-clip-position (el-position limit)))
                      (backward (el-point-min)) (t (el-point-max))))
         (property (and syntax (el-parse-property text)))
         (mask 0) ascii ranges classes table)
    (if syntax
        (loop for i from offset below (length s)
              for class = (el-syntax-class-code (char s i))
              when class do (setq mask (logior mask (ash 1 class))))
        (multiple-value-setq (ascii ranges classes) (el-skip-char-set s offset)))
    (when (or syntax classes) (setq table (el-syntax-table)))
    (loop while (if backward (> pos bound) (< pos bound)) do
      (multiple-value-bind (c next) (el-scan-code text byte backward)
        (let ((match
                (if syntax
                    (logbitp (logand 255 (el-parse-syntax table property (if backward (1- pos) pos) c))
                             mask)
                    (or (if (< c 128) (= 1 (aref ascii c))
                            (loop for (lo . hi) in ranges thereis (<= lo c hi)))
                        (loop for class in classes thereis (el-skip-class-p class c table))))))
          (unless (if negate (not match) match) (return)))
        (setq byte next)
        (incf pos (if backward -1 1))))
    (el-goto pos)
    (- pos start)))

(def-el "skip-syntax-forward" (syntax &optional lim) (el-skip syntax lim nil t))
(def-el "skip-syntax-backward" (syntax &optional lim) (el-skip syntax lim t t))
(def-el "skip-chars-forward" (string &optional lim) (el-skip string lim nil nil))
(def-el "skip-chars-backward" (string &optional lim) (el-skip string lim t nil))

(def-el "backward-prefix-chars" ()
  (let* ((table (el-syntax-table)) (text (el-current-text))
         (property (el-parse-property text))
         (pos (el-point)) (byte (el-byte-offset text (1- pos))))
    (loop while (> pos (el-point-min)) do
      (multiple-value-bind (c next) (el-scan-code text byte t)
        (let ((syntax (el-parse-syntax table property (1- pos) c)))
          (unless (and (or (= (logand 255 syntax) 6) (logbitp 20 syntax)) ; p flag
                       (not (el-parse-quoted-p text table property (1- pos) next)))
            (return)))
        (setq byte next)
        (decf pos)))
    (el-goto pos)
    nil))
