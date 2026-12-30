;;;; Named faces for the single text frame.  faces.el chooses the matching
;;;; specs, applies customizations and merges attributes in inheritance order.
(in-package #:miriel)

(el-defvar (el-intern "inhibit-x-resources") t)
(el-defvar (el-intern "minibuffer-prompt-properties") (list (el-intern "read-only") t))

(el-defvar (el-intern "face-font-rescale-alist") nil)

(def-el "window-system" (&optional frame) (editor-frame-for frame) nil)
;; Both hosts use a text grid. Canvas can display all RGB colors, so
;; let faces.el select the full-color definitions there.
(def-el "display-graphic-p" (&optional display) (editor-frame-for display) nil)
;; frame.el takes over display-color-cells during startup.
(el-defvar (el-intern "tty-defined-color-alist") nil)
(defun editor-tty-colors (&optional terminal)
  (editor-terminal terminal)
  (miricl:target-case (:node 8) (:browser 16777216)))
(el-primitives
 ("display-color-cells" (&optional display) editor-tty-colors)
 ("tty-display-color-cells" (&optional terminal) editor-tty-colors))
(def-el "tty-display-color-p" (&optional terminal) (plusp (editor-tty-colors terminal)))
(def-el "clear-face-cache" (&optional thoroughly)
  ;; The host owns the fonts. Drop the rendered view on our single frame.
  (declare (ignore thoroughly))
  (el-reset-viewport))
(def-el "display-supports-face-attributes-p" (attributes &optional display)
  (declare (ignore attributes))
  (editor-frame-for display)
  nil)

;; The three Custom setters install normalized preferences.  Neither text
;; display selects a device font for individual faces.
(defvar *editor-font-order* nil)
(defvar *editor-font-families* nil)
(defvar *editor-font-registries* nil)

(def-el "internal-set-font-selection-order" (order)
  (unless (and (= 4 (el-list-length order))
               (every (lambda (key) (member (el-intern key) order))
                      '(":width" ":height" ":weight" ":slant")))
    (el-signal "error" (list "Invalid font sort order" order)))
  (setq *editor-font-order* (copy-list order))
  nil)

(defun editor-font-alternatives (entries families)
  (el-list-length entries)
  (loop for entry in entries
        do (el-list-length entry)
        collect (loop for item in entry
                      do (unless (el-string-p item) (el-wrong-type "stringp" item))
                      collect (if families (el-intern (copy-seq (el-string item)))
                                  (string-downcase (el-string item))))))

(def-el "internal-set-alternative-font-family-alist" (alist)
  (setq *editor-font-families* (editor-font-alternatives alist t)))
(def-el "internal-set-alternative-font-registry-alist" (alist)
  (setq *editor-font-registries* (editor-font-alternatives alist nil)))

;; face-list and frame-face-alist read these tables directly.  Only the
;; new-frame defaults have a (face-id . vector) entry.  The selected
;; frame has its own attribute vector even before any customizations.
(el-defvar (el-intern "face--new-frame-defaults") (make-hash-table :test 'eq))
(defvar *editor-frame-faces* (make-hash-table :test 'eq))
(defvar *editor-next-face-id* 0)
(defvar *editor-face-attributes*
  (map 'vector #'el-intern
       '("face" ":family" ":foundry" ":width" ":height" ":weight" ":slant" ":underline"
         ":inverse-video" ":foreground" ":background" ":stipple" ":overline"
         ":strike-through" ":box" ":font" ":inherit" ":fontset" ":distant-foreground" ":extend")))

(def-el "frame--face-hash-table" (&optional frame)
  (editor-frame-for frame)
  *editor-frame-faces*)

(defun editor-face-index (attr)
  (or (position (el-check-symbol attr) *editor-face-attributes* :start 1)
      (el-signal "error" (list "Invalid face attribute name" attr))))

(defun editor-face-name (face)
  (when (el-string-p face) (setq face (el-intern (copy-seq (el-string face)))))
  (loop with name = face with seen = nil
        for alias = (and name (symbolp name) (el-get name (el-intern "face-alias")))
        unless (and alias (symbolp alias)) return name
        do (when (member name seen) (el-signal "circular-list" (list face)))
           (push name seen)
           (setq name alias)))

(defun editor-face (name frame &optional missing-ok)
  (let ((attrs (if (eq frame t)
                   (cdr (gethash name (editor-variable "face--new-frame-defaults")))
                   (progn (editor-frame-for frame) (gethash name *editor-frame-faces*)))))
    ;; Both hash tables and their contents are visible to Lisp.
    (unless (or (and missing-ok (null attrs))
                (and (vectorp attrs) (= (length attrs) (length *editor-face-attributes*))
                     (eq (aref attrs 0) (el-intern "face"))))
      (el-signal "error" (list "Invalid face" name)))
    attrs))

(defun editor-empty-face ()
  (let ((attrs (make-array (length *editor-face-attributes*) :initial-element (el-intern "unspecified"))))
    (setf (aref attrs 0) (el-intern "face"))
    attrs))

(def-el "internal-make-lisp-face" (face &optional frame)
  (when frame (editor-frame-for frame))
  (let* ((name (editor-face-name (el-check-symbol face)))
         (global (editor-face name t t)))
    (unless global
      (setq global (editor-empty-face))
      (el-put name (el-intern "face") *editor-next-face-id*)
      (setf (gethash name (editor-variable "face--new-frame-defaults"))
            (cons *editor-next-face-id* global))
      (incf *editor-next-face-id*))
    (if frame
        (setf (gethash name *editor-frame-faces*) (editor-empty-face))
        (fill global (el-intern "unspecified") :start 1))))

(def-el "internal-lisp-face-p" (face &optional frame)
  (when frame (editor-frame-for frame))
  (editor-face (editor-face-name face) (or frame t) t))

(def-el "internal-get-lisp-face-attribute" (face attr &optional frame)
  (let ((value (aref (editor-face (editor-face-name face) frame) (editor-face-index attr))))
    (if (eq value (el-intern ":ignore-defface")) (el-intern "unspecified") value)))

(def-el "internal-lisp-face-attribute-values" (attr)
  ;; faces.el adds colors on graphical frames and handles font tables
  ;; separately. Only the boolean choices come from this primitive.
  (when (member (el-check-symbol attr)
                (mapcar #'el-intern '(":underline" ":overline" ":strike-through" ":inverse-video" ":extend")))
    (list t nil)))

;; Text frames have no per-character device fonts. For a future frame,
;; face-font reports the requested non-normal styles instead.
(def-el "face-font" (face &optional frame character)
  (declare (ignore character))
  (let ((attrs (editor-face (editor-face-name face) frame)))
    (when (eq frame t)
      (loop for key in '(":slant" ":weight") for style in '("italic" "bold")
            for value = (aref attrs (editor-face-index (el-intern key)))
            unless (or (eq value (el-intern "normal")) (eq value (el-intern "unspecified"))
                       (eq value (el-intern ":ignore-defface")))
              collect (el-intern style)))))

(def-el "internal-char-font" (position &optional character)
  (if position
      (let ((pos (el-position position)))
        (unless (and (<= (el-point-min) pos) (< pos (el-point-max)))
          (el-signal "args-out-of-range" (list position (el-point-min) (el-point-max))))
        (when (and character (not (typep character '(integer 0 *))))
          (el-wrong-type "natnump" character)))
      (el-check-char-code character))
  nil)

(def-el "face-attribute-relative-p" (attr value)
  (or (eq value (el-intern "unspecified")) (eq value (el-intern ":ignore-defface"))
      (and (eq attr (el-intern ":height")) (not (integerp value)))))

(defun editor-merge-height (value base)
  (cond ((and (floatp value) (integerp base)) (values (truncate (* value base))))
        ((and (floatp value) (floatp base)) (* value base))
        ((el-function-p value)
         (let ((result (el-funcall value base)))
           (if (and (integerp base) (not (integerp result))) value result)))
        (t value)))

(def-el "merge-face-attribute" (attr value1 value2)
  (cond ((or (eq value1 (el-intern "unspecified")) (eq value1 (el-intern ":ignore-defface"))) value2)
        ((eq attr (el-intern ":height")) (editor-merge-height value1 value2))
        (t value1)))

;; Parents can be forward references.  Walk known links without recursing
;; through the guest, accounting for shared ancestors and editable lists.
(defun editor-check-inheritance (name frame value)
  (let ((pending (list value)) (seen (make-hash-table :test 'eq))
        (index (editor-face-index (el-intern ":inherit"))))
    (loop while pending for parents = (pop pending)
          do (when (consp parents) (el-list-length parents))
             (dolist (parent (if (consp parents) parents (list parents)))
               (let ((key (editor-face-name (el-check-symbol parent))))
                 (when (eq key name)
                   (el-signal "error" (list "Face inheritance results in inheritance cycle" value)))
                 (unless (or (null key) (eq key (el-intern "unspecified")) (gethash key seen))
                   (setf (gethash key seen) t)
                   (let ((attrs (editor-face key frame t)))
                     (when attrs (push (aref attrs index) pending)))))))))

(defvar *editor-font-styles*
  (mapcar (lambda (entry) (mapcar #'el-intern entry))
          '((":weight" "thin" "ultra-light" "ultralight" "extra-light" "extralight" "light"
             "semi-light" "semilight" "demilight" "regular" "normal" "book" "medium"
             "semi-bold" "semibold" "demibold" "demi-bold" "demi" "bold" "extra-bold"
             "extrabold" "ultra-bold" "ultrabold" "black" "heavy" "ultra-heavy" "ultraheavy")
            (":slant" "reverse-oblique" "ro" "reverse-italic" "ri" "normal" "r" "italic"
             "i" "ot" "oblique" "o")
            (":width" "ultra-condensed" "ultracondensed" "extra-condensed" "extracondensed"
             "condensed" "compressed" "narrow" "semi-condensed" "semicondensed" "demicondensed"
             "normal" "medium" "regular" "semi-expanded" "semiexpanded" "demiexpanded"
             "expanded" "extra-expanded" "extraexpanded" "ultra-expanded" "ultraexpanded" "wide"))))

(defun editor-face-value (name attr value)
  (let ((key (el-symbol-name attr)))
    (cond ((eq value (el-intern "unspecified")) value)
          ((eq value (el-intern "reset"))
           (when (eq name (el-intern "default")) (el-error "Cannot reset an attribute of default"))
           value)
          ((and (null value) (member key '(":foreground" ":background" ":distant-foreground") :test #'equal))
           (el-intern "unspecified"))
          ((member key '(":family" ":foundry" ":foreground" ":background" ":distant-foreground") :test #'equal)
           (unless (el-string-p value) (el-wrong-type "stringp" value))
           (when (zerop (length value)) (el-error "Empty face attribute ~A" key))
           value)
          ((equal key ":height")
           (let ((height (if (eq name (el-intern "default")) value (editor-merge-height value 10))))
             (unless (and (integerp height) (plusp height))
               (el-signal "error" (list "Invalid face height" value))))
           value)
          ((and (equal key ":box") (eq value t)) 1)
          ((or (and (member key '(":extend" ":inverse-video") :test #'equal)
                    (not (or (null value) (eq value t))))
               (let ((styles (assoc attr *editor-font-styles*)))
                 (and styles (not (member value (cdr styles)))))
               (and (member key '(":underline" ":overline" ":strike-through" ":box") :test #'equal)
                    (not (or (null value) (eq value t)
                             (and (el-string-p value) (plusp (length value)))
                             (and (equal key ":box") (integerp value) (not (zerop value)))
                             (and (member key '(":underline" ":box") :test #'equal)
                                  (consp value) (evenp (el-list-length value)))))))
           (el-signal "error" (list "Invalid face attribute" attr value)))
          (t value))))

(def-el "internal-set-lisp-face-attribute" (face attr value &optional frame)
  ;; set-face-attribute translates an omitted frame to 0, updating both
  ;; existing frames and the defaults.  An explicit frame only changes it.
  (when (or (eq attr (el-intern ":bold")) (eq attr (el-intern ":italic")))
    (let ((bold (eq attr (el-intern ":bold"))))
      (setq attr (el-intern (if bold ":weight" ":slant")))
      (unless (eq value (el-intern "reset"))
        (setq value (el-intern (cond ((null value) "normal") (bold "bold") (t "italic")))))))
  (let* ((name (editor-face-name (el-check-symbol face)))
         (index (editor-face-index attr))
         (new (editor-face-value name attr value))
         (all (eql frame 0))
         (global (and (or all (eq frame t)) (editor-face name t)))
         (local (unless (eq frame t) (editor-face name (unless all frame)))))
    (when (and (eq attr (el-intern ":inherit")) new (not (eq new (el-intern "unspecified"))))
      (when global (editor-check-inheritance name t new))
      (when local (editor-check-inheritance name nil new)))
    (when global
      (setf (aref global index)
            (if (eq new (el-intern "unspecified")) (el-intern ":ignore-defface") new)))
    (when local (setf (aref local index) new))
    name))

(def-el "internal-copy-lisp-face" (from to frame new-frame)
  (let ((source (editor-face (editor-face-name from) frame))
        (target (editor-face (editor-face-name to) (or new-frame frame))))
    (replace target source)
    to))

(def-el "internal-lisp-face-equal-p" (left right &optional frame)
  (el-equal (editor-face (editor-face-name left) frame)
            (editor-face (editor-face-name right) frame)))

(def-el "internal-lisp-face-empty-p" (face &optional frame)
  (let ((attrs (editor-face (editor-face-name face) frame)))
    (loop for i from 1 below (length attrs) always (eq (aref attrs i) (el-intern "unspecified")))))
