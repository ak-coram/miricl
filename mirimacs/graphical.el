;;; Canvas display for the browser and the desktop.  -*- lexical-binding: t; -*-

;; The display supplies already decoded text only for the current
;; middle click. Install the methods when select has loaded.
(defvar mirimacs--primary-selection nil)
(defvar mirimacs--clipboard nil)
(with-eval-after-load 'select
  (cl-defmethod gui-backend-get-selection
      ((_selection (eql 'PRIMARY)) (_type (eql 'STRING)))
    mirimacs--primary-selection)
  (cl-defmethod gui-backend-get-selection
      ((_selection (eql 'CLIPBOARD)) (_type (eql 'STRING)))
    (when mirimacs--clipboard
      (js-invoke mirimacs--clipboard "get" "text")))
  (cl-defmethod gui-backend-set-selection
      ((_selection (eql 'CLIPBOARD)) value)
    (when (and mirimacs--clipboard (stringp value))
      (js-invoke mirimacs--clipboard "set" value "text"))))

(defun mirimacs--attach-canvas (&optional clipboard)
  ;; Only the trusted desktop window supplies a synchronous clipboard.
  ;; Let select.el handle user options and recognize our own last kill.
  (when clipboard
    (setq mirimacs--clipboard clipboard
          interprogram-cut-function #'gui-select-text
          interprogram-paste-function #'gui-selection-value))
  ;; The Node image starts on an eight-color terminal. Reinitialize
  ;; all faces now that the frame supports true color. An ordinary
  ;; background change would preserve the old eight-color choices
  ;; as local overrides because they no longer match their face specs.
  (unless mirimacs--canvas
    (setq mirimacs--canvas t)
    (let ((frame (selected-frame)))
      (let ((inhibit-frame-set-background-mode t))
        (modify-frame-parameters frame '((foreground-color . "black") (background-color . "white"))))
      (frame-set-background-mode frame t)
      (face-set-after-frame-default frame)))
  t)

;; Use Emacs's own color names, including X11 names which CSS either
;; doesn't recognize or assigns different RGB values (e.g. Purple).
(defun mirimacs--rgb (color)
  (when color
    (let ((rgb (tty-color-standard-values (tty-color-canonicalize color))))
      (when rgb (format "#%06x" (tty-color-24bit rgb))))))

(defun mirimacs--display-colors ()
  (let ((colors (js-object)))
    ;; Resolve both colors together. A theme can specify just one
    ;; color or rely entirely on inverse video for the mode line.
    (dolist (entry '((default "text" "background")
                     (region "selected" "region")
                     (mode-line-active "mode-line-text" "mode-line")
                     (mode-line-inactive "mode-line-inactive-text" "mode-line-inactive")))
      (let* ((face (car entry))
             (inherit (unless (eq face 'default) 'default))
             (inverse (face-inverse-video-p face nil inherit))
             (fg (mirimacs--rgb (face-foreground face nil inherit)))
             (bg (mirimacs--rgb (face-background face nil inherit))))
        (js-set colors (nth 1 entry) (if inverse bg fg))
        (js-set colors (nth 2 entry) (if inverse fg bg))))
    (dolist (face (face-list))
      (when (mirimacs--palette-face-p face)
        (js-set colors (symbol-name face) (mirimacs--rgb (face-foreground face nil t)))))
    colors))
