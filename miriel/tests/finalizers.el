;;; Garbage collection callbacks  -*- lexical-binding: t; -*-

(unless (equal (condition-case err (make-finalizer 42)
                 (wrong-type-argument err))
               '(wrong-type-argument functionp 42))
  (error "Expected a function argument"))
(let ((first (make-finalizer #'ignore)) (second (make-finalizer #'ignore)))
  (unless (and (eq (type-of first) 'finalizer)
               (not (or (equal first second) (recordp first)
                        (functionp first) (vectorp first))))
    (error "Expected distinct opaque finalizers")))

;; The image writer traces weak targets deterministically. Keep one of
;; three objects with the same callback live across a save and restore.
(defvar miriel-held-finalizer nil)
(defvar miriel-finalizer-calls 0)
(defvar miriel-finalizer-failures 0)
(defun miriel-count-finalizer ()
  (when inhibit-quit
    (setq miriel-finalizer-calls (1+ miriel-finalizer-calls))))

(defun miriel-prepare-finalizers ()
  (setq miriel-held-finalizer (make-finalizer #'miriel-count-finalizer))
  (make-finalizer #'miriel-count-finalizer)
  (make-finalizer
   (lambda ()
     (setq miriel-finalizer-failures (1+ miriel-finalizer-failures))
     (error "Expected finalizer failure")))
  (make-finalizer #'miriel-count-finalizer)
  nil)

(defun miriel-finalizers-state ()
  (list (type-of miriel-held-finalizer)
        miriel-finalizer-calls miriel-finalizer-failures))

'finalizers-ok
