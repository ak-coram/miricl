;;; Editor source evaluation in GNU Emacs 31.1 and Mirimacs. -*- lexical-binding: t; -*-

(defun mirimacs-evaluation-check (ok name)
  (if (not ok) (error "Evaluation test failed: %s" name)))

(defvar mirimacs-eval-result nil)

;; GNU's eval-and-compile expands via eval in the current lexical scope.
;; A declaration without an initializer must survive that round trip.
(defvar mirimacs-eval-local)
(defun mirimacs-read-local () mirimacs-eval-local)
(eval-and-compile
  (defun mirimacs-bind-local ()
    (let ((mirimacs-eval-local 8)) (mirimacs-read-local))))
(mirimacs-evaluation-check
 (and (= (mirimacs-bind-local) 8)
      (not (boundp 'mirimacs-eval-local))
      (not (special-variable-p 'mirimacs-eval-local))
      (not (eval '(let ((mirimacs-eval-local 9)) (boundp 'mirimacs-eval-local)) t)))
 'local-special)

(let ((standard-input "42"))
  (mirimacs-evaluation-check (= (read) (read nil) 42) 'string-input))

(with-temp-buffer
  (insert " (λ 2) 3 ) 4 (5)")
  (goto-char 1)
  (let ((standard-input (current-buffer))
        (cursor (point-marker)))
    (mirimacs-evaluation-check
     (and (equal (read) '(λ 2)) (= (point) 7)
          (= (read (current-buffer)) 3) (= (point) 9)
          (condition-case nil (read) (invalid-read-syntax t))
          (= (point) 11) (= (read) 4))
     'buffer-input)
    (narrow-to-region (point) (1- (point-max)))
    (mirimacs-evaluation-check
     (and (equal (read cursor) '(λ 2)) (= (marker-position cursor) 7)
          (= (point) (point-min))
          (condition-case err (read) (end-of-file (eq (cadr err) (current-buffer))))
          (= (point) (point-max)))
     'marker-and-restriction)
    (widen)
    (mirimacs-evaluation-check
     (and (= (read cursor) 3) (= (marker-position cursor) 9))
     'resume-reading)))

(with-temp-buffer
  ;; An unmarked file is dynamic even if its caller is lexical.
  (setq buffer-file-name "/mirimacs-unmarked.el")
  (insert "(let ((mirimacs-inner 17))"
          " (setq mirimacs-eval-result (list lexical-binding (boundp 'mirimacs-inner))))")
  (goto-char 4)
  (let ((warning-inhibit-types '((files missing-lexbind-cookie))))
    (mirimacs-evaluation-check
     (and (not (eval-buffer)) (= (point) 4)
          (equal mirimacs-eval-result '(nil t))) 'unmarked)))

(with-temp-buffer
  (insert ";; -*- lexical-binding: t; -*-\n"
          "(defun mirimacs-eval-function (x) (lambda () (+ x 2)))\n"
          "(setq mirimacs-eval-result"
          " (list lexical-binding (funcall (mirimacs-eval-function 40))"
          " (point) (car (last current-load-list)) (eq standard-input (current-buffer))))")
  (goto-char 2)
  (let ((path "/mirimacs-lexical.el"))
    (mirimacs-evaluation-check
     (and (not (eval-buffer (buffer-name) nil path)) (= (point) 2)
          (equal mirimacs-eval-result (list t 42 (point-max) path t))
          (member '(defun . mirimacs-eval-function) (cdr (assoc path load-history))))
     'cookie)))

(with-temp-buffer
  (setq-local lexical-binding t)
  (insert "λ🙂\nnot code: ")
  (let ((start (point)))
    (insert "(setq mirimacs-eval-result (let ((x 12)) (lambda () x)))")
    (let ((end (point-marker)))
      (insert " )")
      (goto-char 3)
      (mirimacs-evaluation-check
       (and (not (eval-region start end)) (= (point) 3)
            (= (funcall mirimacs-eval-result) 12)) 'region)
      (mirimacs-evaluation-check
       (condition-case nil (eval-region 1 (1+ (point-max))) (args-out-of-range t))
       'invalid-end))))

(with-temp-buffer
  (insert "(+ 1 1) (* 2 3)")
  (let ((out nil))
    (eval-region 1 (point-max) (lambda (code) (setq out (cons code out))))
    (mirimacs-evaluation-check
     (and (equal (reverse out) '(10 50 10 10 54 10))
          (equal (list (car values) (cadr values)) '(6 2))) 'stream)))

(with-temp-buffer
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result (current-buffer))")
  (let ((source (current-buffer)))
    (with-temp-buffer
      (insert "caller")
      (eval-buffer source)
      (mirimacs-evaluation-check
       (and (eq mirimacs-eval-result (current-buffer)) (= (point) 7)) 'source-buffer))))

(with-temp-buffer
  (insert ";; -*- lexical-binding: t; -*-\n(+ 1 4)\n(")
  (goto-char 2)
  (mirimacs-evaluation-check
   (and (condition-case nil (eval-buffer) (end-of-file t)) (= (point) 2)) 'incomplete)
  (erase-buffer)
  (insert ";; -*- lexical-binding: t; -*-\n(princ \"abc\")")
  (let ((source (current-buffer)))
    (with-temp-buffer
      (eval-buffer source (current-buffer))
      (mirimacs-evaluation-check
       (equal (buffer-string) "abc\n\"abc\"\n") 'stream-buffer))))

(with-temp-buffer
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result 'before-error) (error \"stop\")"
          "(setq mirimacs-eval-result 'after-error)")
  (goto-char 2)
  (mirimacs-evaluation-check
   (and (condition-case nil (eval-buffer) (error t))
        (= (point) 2) (eq mirimacs-eval-result 'before-error)) 'failure)
  (erase-buffer)
  (insert ";; -*- lexical-binding: nil; -*-\n"
          "(setq mirimacs-eval-result 'recovered)")
  (eval-buffer)
  (mirimacs-evaluation-check (eq mirimacs-eval-result 'recovered) 'recovery))

(with-temp-buffer
  (insert "(error \"earlier form\")\n;; comment\n(+ 41 (length \")\"))")
  (let ((end (point)))
    (mirimacs-evaluation-check
     (and (= (eval-last-sexp '(4)) 42)
          (equal (buffer-substring end (point)) "42")) 'last-form)))

'evaluation-ok
