;;; Loaded only by the packaged browser test. The editing commands run
;;; on the live editor thread, the selected Lisp forms on the service worker.
(in-package :cl-user)

(defparameter *browser-note-buffer* nil)
(defparameter *browser-note-observation* nil)
(defparameter *browser-note-started* nil)
(defparameter *browser-note-release* nil)

(defmacro browser-note-failure ()
  (warn "Editor expansion warning")
  (error "Editor expansion failed"))

(defun browser-note-overlays ()
  (lem-lisp-mode/internal::buffer-compilation-notes-overlays *browser-note-buffer*))

(defun browser-compile-bad-region ()
  (setf *browser-note-buffer* (lem:make-buffer "*browser-region.lisp*"))
  (lem:switch-to-buffer *browser-note-buffer*)
  (lem:change-buffer-mode *browser-note-buffer* 'lem-lisp-mode/internal::lisp-mode)
  (let ((prefix (format nil ";; λ🙂~%~C" #\Tab)))
    (lem:insert-string (lem:current-point) prefix)
    (lem:insert-string (lem:current-point) "(defun bad-note () (cl-user::browser-note-failure))")
    (lem:with-point ((start (lem:current-point)))
      (lem:move-to-position start (1+ (length prefix)))
      (lem-lisp-mode/internal::lisp-compile-region start (lem:current-point)))))

(defun browser-check-note ()
  (lem:buffer-start (lem:current-point))
  (lem-lisp-mode/internal::lisp-next-compilation-notes)
  (let* ((note (first (browser-note-overlays)))
         (message (and note (lem:overlay-get note 'lem-lisp-mode/internal::message))))
    (setf *browser-note-observation*
          (and note (null (rest (browser-note-overlays)))
               (lem:point= (lem:current-point) (lem:overlay-start note))
               (equal "(cl-user::browser-note-failure)"
                      (lem:points-to-string (lem:overlay-start note) (lem:overlay-end note)))
               (search "*browser-region.lisp*:2:" message)
               (let ((warning (search "Editor expansion warning" message))
                     (failure (search "Editor expansion failed" message)))
                 (and warning failure (< warning failure)))
               t)))
  ;; Even a change outside the marked form invalidates its revision.
  (lem:buffer-end (lem:current-point))
  (lem:insert-character (lem:current-point) #\Newline))

(defun browser-start-late-region ()
  (let ((position (lem:position-at-point (lem:current-point))))
    (lem:insert-string (lem:current-point)
                       "(progn (setf cl-user::*browser-note-started* t)
                               (loop until cl-user::*browser-note-release* do (sleep 0.01))
                               (error \"Late editor result\"))")
    (lem:buffer-unmark *browser-note-buffer*)
    (lem:with-point ((start (lem:current-point)))
      (lem:move-to-position start position)
      (lem-lisp-mode/eval::lisp-eval-region start (lem:current-point)))))

(defun browser-edit-late-region ()
  ;; A save can reset LEM's tick while the request is still in flight.
  ;; Recreate that transition without writing a file.
  (lem:insert-string (lem:current-point) " ")
  (lem:buffer-unmark *browser-note-buffer*))

(defun browser-late-note-delivered-p ()
  (let ((transcript (lem:buffer-text (lem-lisp-mode/internal::repl-buffer))))
    (and (search "*browser-region.lisp* (tick " transcript)
         (search "Editor expansion failed" transcript)
         (search "Late editor result" transcript)
         (zerop (lem:buffer-modified-tick *browser-note-buffer*))
         (null (browser-note-overlays))
         t)))

(defmacro browser-double-count (x) (list '+ x x))
(defun browser-eval-invoice-part (definition-p)
  ;; Select the definition and the call separately, with no edit between.
  (let ((definition "(defun cl-user::browser-invoice (qty)
                       (declare (optimize (debug 2)))
                       (1+ (cl-user::browser-double-count qty)))")
        (call "(cl-user::browser-invoice \"five\")"))
    (when definition-p
      (lem:buffer-end (lem:current-point))
      (lem:insert-string (lem:current-point) (format nil "~%~A~%~A~%" definition call)))
    (let* ((part (if definition-p definition call))
           (index (1+ (search part (lem:buffer-text *browser-note-buffer*)))))
      (lem:with-point ((start (lem:current-point)) (end (lem:current-point)))
        (lem:move-to-position start index)
        (lem:move-to-position end (+ index (length part)))
        (lem-lisp-mode/eval::lisp-eval-region start end)))))

(defun browser-invoice-note-p ()
  (let ((note (first (browser-note-overlays))))
    (and note (equal "(cl-user::browser-double-count qty)"
                     (lem:points-to-string (lem:overlay-start note) (lem:overlay-end note))))))
(values)
