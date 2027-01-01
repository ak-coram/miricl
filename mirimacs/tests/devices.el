;;; Device reads with the native Node mount.  -*- lexical-binding: t; -*-
(with-temp-buffer
  (set-buffer-multibyte nil)
  (dolist (args '((t) (nil 0 1) (nil 5 10) (nil nil 1 t)))
    (unless (condition-case nil
                (progn (apply #'insert-file-contents "/dev/null" args) nil)
              (file-error t))
      (error "Invalid device insertion accepted with %S" args)))
  (unless (and (not buffer-file-name)
               (equal (insert-file-contents "/dev/null") '("/dev/null" 0))
               (zerop (buffer-size)))
    (error "Expected EOF without visiting the null device"))
  (insert "abc")
  (save-restriction
    (narrow-to-region 2 3)
    (insert-file-contents "/dev/null" nil nil nil 'if-regular))
  (unless (equal (buffer-string) "ac")
    (error "Device replacement did not respect narrowing"))
  (when (file-exists-p "/dev/urandom")
    (erase-buffer)
    ;; A random CRLF pair must not make the byte count flaky.
    (let ((coding-system-for-read 'no-conversion))
      (unless (and (equal (insert-file-contents "/dev/urandom" nil nil 10)
                          '("/dev/urandom" 10))
                   (= (buffer-size) 10))
        (error "Expected ten bytes from the random device")))))
