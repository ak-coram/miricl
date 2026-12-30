;;; Each thread has its own current buffer and match data.
(defvar mirimacs-thread-var 'global)
(defvar mirimacs-thread-shared nil)
(defun mirimacs-thread-child ()
  (let ((original (current-buffer)))
    (unless (and (eq mirimacs-thread-var 'global) (not (eq (current-thread) main-thread)))
      (error "Child inherited a dynamic binding"))
    (insert "child")
    (string-match "x" "xxxx")
    (let ((mirimacs-thread-var 'child))
      (thread-yield)
      (unless (and (eq mirimacs-thread-var 'child) (= (match-beginning 0) 0))
        (error "Child lost its bindings")))
    (setq mirimacs-thread-shared 'done)
    (set-buffer (get-buffer-create " *mirimacs-other*"))
    original))

(with-temp-buffer
  (let ((mirimacs-thread-var 'parent) (original (current-buffer)))
    (string-match "x" "abx")
    (setq mirimacs-thread-shared nil)
    (let* ((name "editor worker") (child (make-thread #'mirimacs-thread-child name)))
      (unless (and (eq (thread-name child) name)
                   (eq (thread-join child) original) (eq (thread-join child) original)
                   (eq (current-buffer) original) (eq mirimacs-thread-var 'parent)
                   (= (match-beginning 0) 2) (eq mirimacs-thread-shared 'done)
                   (equal (buffer-string) "child") (not (thread-live-p child))
                   (not (memq child (all-threads))))
        (error "Thread state, join, shared buffer or match data failed")))))
(kill-buffer " *mirimacs-other*")

(defvar mirimacs-thread-mut nil)
(setq mirimacs-thread-mut (make-mutex "gate"))

;; Hold a child on a mutex while its current buffer is killed.
(defun mirimacs-thread-held ()
  (with-mutex mirimacs-thread-mut (current-buffer)))
(let ((buf (get-buffer-create " *mirimacs-held*")) child)
  (with-mutex mirimacs-thread-mut
    (with-current-buffer buf
      (setq child (make-thread #'mirimacs-thread-held nil t)))
    (unless (and (eq (thread-buffer-disposition child) t)
                 (not (kill-buffer buf)) (buffer-live-p buf))
      (error "Protected buffer was killed"))
    (thread-set-buffer-disposition child 'silently)
    (kill-buffer buf))
  (unless (and (not (buffer-live-p buf)) (buffer-live-p (thread-join child)))
    (error "Killed buffer remained current in child")))
'editor-threads-ok
