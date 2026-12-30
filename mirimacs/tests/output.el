;;; Output streams, compared with GNU Emacs 31.1.
(with-temp-buffer
  (insert "[]")
  (goto-char 2)
  (let ((dest (current-buffer)) (object (list 'a "b")))
    (with-temp-buffer
      (let ((caller (current-buffer)) (standard-output dest))
        (unless (and (eq (prin1 object) object)
                     (= (write-char ?λ dest) ?λ)
                     (eq (print 'ok nil) 'ok)
                     (not (terpri dest t))
                     (eq caller (current-buffer)) (zerop (buffer-size)))
          (error "Output failed to restore the current buffer"))))
    (unless (and (equal (buffer-string) "[(a \"b\")λ\nok\n]")
                 (= (point) (1- (point-max))))
      (error "Buffer output did not advance point"))))

;; The stream marker always advances. Point may precede, equal or
;; follow it, and unrelated markers retain their own insertion type.
(dolist (pos '(1 2 3))
  (with-temp-buffer
    (insert "ab")
    (goto-char pos)
    (let ((standard-output (copy-marker 2)) (other (copy-marker 2)))
      (unless (and (equal (princ "λ🙂") "λ🙂") (terpri nil t) (not (terpri nil t))
                   (equal (buffer-string) "aλ🙂\nb")
                   (= standard-output 5) (= other 2)
                   (= (point) (if (< pos 2) pos (+ pos 3))))
        (error "Marker stream misplaced output or point at %s" pos)))))

(with-temp-buffer
  (let ((dest (current-buffer)) (stream (point-marker)))
    (with-temp-buffer
      (insert ";; -*- lexical-binding: t; -*-\n(markerp standard-output)")
      (eval-region (point-min) (point-max) stream)
      (erase-buffer)
      (insert ";; -*- lexical-binding: t; -*-\n(bufferp standard-output)")
      (eval-buffer nil dest))
    (unless (equal (buffer-string) "\nt\n\nt\n")
      (error "Evaluation failed to preserve the output stream"))))

(let ((dead (with-temp-buffer (current-buffer))) (origin (current-buffer)) chars)
  (let ((standard-output (lambda (c) (push c chars))))
    (unless (and (condition-case nil (progn (princ "x" dead) nil) (error t))
                 (condition-case nil (progn (write-char ?a (make-marker)) nil) (error t))
                 (condition-case nil (progn (terpri nil t) nil) (error t))
                 (eq (current-buffer) origin)
                 (equal (princ "abc") "abc") (equal chars '(99 98 97)))
      (error "Output stream error handling or recovery failed"))))
(with-temp-buffer
  (let ((marker (copy-marker 1 t)) (ov (make-overlay 1 1)) (calls nil))
    (unless (and (equal (prin1-to-string marker)
                        (format "#<marker (moves after insertion) at 1 in %s>" (buffer-name)))
                 (equal (prin1-to-string ov) (format "#<overlay from 1 to 1 in %s>" (buffer-name)))
                 (equal (prin1-to-string (current-buffer) t) (buffer-name))
                 (let ((print-unreadable-function
                        (lambda (_obj escape)
                          (push (list escape print-unreadable-function) calls)
                          "custom")))
                   (equal (prin1-to-string (make-marker)) "custom")
                   (equal (prin1-to-string (make-marker) t) "custom"))
                 (equal calls '((nil nil) (t nil))))
      (error "Unreadable object callback ignored escaping or recursed"))))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (prin1 "áf" (point-marker))
  (unless (equal (buffer-string) "\"\\x00e1\\ f\"")
    (error "Non-ASCII character in output to a unibyte marker")))
(let ((proc (make-pipe-process :name " mirimacs-print-test" :buffer nil :noquery t)))
  (unwind-protect
      (unless (and (equal (prin1-to-string proc) (format "#<process %s>" (process-name proc)))
                   (equal (prin1-to-string proc t) (process-name proc)))
        (error "Process name not printed"))
    (delete-process proc)))

'output-ok
