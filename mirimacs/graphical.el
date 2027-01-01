;;; Canvas display for the browser and the desktop.  -*- lexical-binding: t; -*-

;; The display supplies already decoded text only for the current
;; middle click. Install the methods when select has loaded.
(defvar mirimacs--primary-selection nil)
(with-eval-after-load 'select
  (cl-defmethod gui-backend-get-selection
      ((_selection (eql 'PRIMARY)) (_type (eql 'STRING)))
    mirimacs--primary-selection))

(defun mirimacs--attach-canvas ()
  ;; The Node image starts with terminal colors. Recompute the face
  ;; definitions before applying any graphical startup actions.
  (unless mirimacs--canvas
    (setq mirimacs--canvas t)
    (let ((frame-background-mode 'light))
      (frame-set-background-mode (selected-frame))))
  t)

;; Use Emacs's own color names, including X11 names which CSS either
;; doesn't recognize or assigns different RGB values (e.g. Purple).
(defun mirimacs--rgb (color)
  (when color
    (let ((rgb (tty-color-standard-values (tty-color-canonicalize color))))
      (when rgb (format "#%06x" (tty-color-24bit rgb))))))

(defun mirimacs--display-colors ()
  (let ((colors (js-object
                 "region" (mirimacs--rgb (face-background 'region))
                 "mode-line" (mirimacs--rgb (face-background 'mode-line-active nil t))
                 "mode-line-inactive" (mirimacs--rgb (face-background 'mode-line-inactive nil t)))))
    (dolist (face (face-list))
      (when (mirimacs--palette-face-p face)
        (let ((color (mirimacs--rgb (face-foreground face nil t))))
          (when color (js-set colors (symbol-name face) color)))))
    colors))
