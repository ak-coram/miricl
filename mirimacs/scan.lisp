;;;; Balanced motion without moving point.
(in-package #:miriel)

(el-defvar (el-intern "multibyte-syntax-as-symbol") nil)
(let ((sym (el-intern "scan-error")))
  (el-put sym (el-intern "error-conditions") (list sym (el-intern "error")))
  (el-put sym (el-intern "error-message") "Scan error"))

(defun el-expression-token (text table property pos byte back comments multi inside)
  ;; A quoted character loses its delimiter syntax and joins a word.
  ;; Going backwards, consume the whole escape run once its parity is known.
  (multiple-value-bind (code syntax end next)
      (el-motion-token text table property pos byte back (and comments (not inside)) multi)
    (let ((class (logand syntax 255)))
      (when (and back (/= class 12))
        (multiple-value-bind (quoted first offset) (el-parse-quoted-p text table property end next)
          (when (or quoted (member class '(9 10)))
            (setq syntax 2 end first next offset))))
      (cond ((and (not inside) (logbitp 20 syntax)) (setq syntax 0))
            ((and (not back) (member class '(9 10)) (< end (el-point-max)))
             (setq syntax 2 end (1+ end) next (nth-value 1 (el-scan-code text next nil)))))
      (values code syntax end next))))

(defun el-scan-expressions (from count depth sexps)
  (dolist (arg (list from count depth))
    (unless (typep arg 'fixnum) (el-wrong-type "fixnump" arg)))
  (let* ((back (minusp count)) (left (abs count))
         (text (el-current-text)) (table (el-syntax-table)) (property (el-parse-property text))
         (comments (el-value (el-intern "parse-sexp-ignore-comments")))
         (multi (and sexps (el-value (el-intern "multibyte-syntax-as-symbol"))))
         (limit (if back (el-point-min) (el-point-max)))
         (pos (el-clip-position from)) (byte (el-byte-offset text (1- pos)))
         (open (if back 5 4)) (close (if back 4 5))
         (minimum (min depth 0)) (good from) word delimiter quote-code math)
    (loop while (and (plusp left) (/= pos limit)) do
      (multiple-value-bind (code syntax end next)
          (el-expression-token text table property pos byte back comments multi (or word delimiter))
        (let ((class (logand syntax 255)))
          (when (and (not word) (not delimiter) (= depth minimum))
            (setq good (if back (1- pos) pos)))
          (cond
            ;; An escape left over at the accessible end has no operand.
            ((member class '(9 10))
             (el-signal "scan-error" (list "Unbalanced parentheses" good end)))
            (word
             ;; Leave the first non-word character for the next expression.
             (if (member class '(2 3 6))
                 (setq pos end byte next)
                 (progn (setq word nil) (decf left))))
            (delimiter
             (setq pos end byte next)
             (when (and (= class delimiter) (or (/= class 7) (= code quote-code)))
               (when (and sexps (zerop depth) (/= class 14)) (decf left))
               (setq delimiter nil)))
            (t
             (setq pos end byte next)
             (cond
               ((member class '(2 3)) (setq word (and sexps (zerop depth))))
               ((or (member class '(7 15)) (and back (= class 14)))
                (setq delimiter class quote-code code))
               ((and comments (or (= class 14) (= class (if back 12 11))))
                (let ((stop (el-comment-limit syntax pos back)))
                  (cond (stop (setq pos stop byte (el-byte-offset text (1- stop))))
                        ;; An unterminated top-level comment reaches the end.
                        ((not back) (setq pos limit) (when (zerop depth) (decf left))))))
               ((or (member class '(4 5)) (and sexps (= class 8)))
                ;; Paired math delimiters can be doubled. Their contents
                ;; still have ordinary parenthesis and string syntax.
                (when (= class 8)
                  (when (/= pos limit)
                    (multiple-value-bind (other after) (el-scan-code text byte back)
                      (when (= other code) (incf pos (if back -1 1)) (setq byte after))))
                  (setq math (not math) class (if math open close)))
                (incf depth (if (= class open) 1 -1))
                (cond ((zerop depth) (decf left))
                      ((< depth minimum)
                       (el-signal "scan-error"
                                  (list "Containing expression ends prematurely" good pos)))))))))))
    (when word (decf left))
    (cond ((zerop left) pos)
          ((or delimiter (/= depth 0))
           (el-signal "scan-error" (list "Unbalanced parentheses" good pos))))))

(def-el "scan-sexps" (from count) (el-scan-expressions from count 0 t))
(def-el "scan-lists" (from count depth) (el-scan-expressions from count depth nil))
