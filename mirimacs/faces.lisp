;;;; Named faces for the single text frame.  faces.el chooses the matching
;;;; specs, applies customizations and merges attributes in inheritance order.
(in-package #:miriel)

(el-defvar (el-intern "inhibit-x-resources") t)
(el-defvar (el-intern "minibuffer-prompt-properties") (list (el-intern "read-only") t))

(el-defvar (el-intern "face-font-rescale-alist") nil)
(el-defvar (el-intern "face-remapping-alist") nil)
(el-defvar (el-intern "face-filters-always-match") nil)

(def-el "window-system" (&optional frame) (editor-frame-for frame) nil)
;; Both hosts use a text grid. Canvas can display all RGB colors, so
;; let faces.el select the full-color definitions there.
(def-el "display-graphic-p" (&optional display) (editor-frame-for display) nil)
;; frame.el takes over display-color-cells during startup.
(el-defvar (el-intern "tty-defined-color-alist") nil)
(el-defvar (el-intern "mirimacs--canvas") (miricl:target-case (:node nil) (:browser t)))
(defun editor-tty-colors (&optional terminal)
  (editor-terminal terminal)
  (if (editor-variable "mirimacs--canvas") 16777216 8))
(el-primitives
 ("display-color-cells" (&optional display) editor-tty-colors)
 ("tty-display-color-cells" (&optional terminal) editor-tty-colors))
(def-el "tty-display-color-p" (&optional terminal) (plusp (editor-tty-colors terminal)))

;; tty-color-standard-values looks up named colors after trying the
;; numeric forms in xfaces.c. Hex values are scaled down with truncation,
;; whereas the decimal intensities are rounded to the nearest integer.
(defun editor-color-component (text start end intensity)
  (if intensity
      (let* ((word (subseq text start end))
             (value (cond ((= start end) 0)
                          ((every (lambda (c) (find c "0123456789.+-eE")) word)
                           (el-decimal word)))))
        (when (and value (<= 0 value 1)) (round (* #xffff value))))
      (when (<= 1 (- end start) 4)
        (let ((value 0))
          (loop for i from start below end for digit = (digit-char-p (char text i) 16)
                unless digit do (return-from editor-color-component nil)
                do (setq value (+ (* value 16) digit)))
          (floor (* value #xffff) (1- (ash 1 (* 4 (- end start)))))))))

(def-el "color-values-from-color-spec" (spec)
  "Return the 16-bit RGB components of a #RGB, rgb: or rgbi: color specification."
  (unless (el-string-p spec) (el-wrong-type "stringp" spec))
  (let* ((text (el-string-punctuation spec))
         (end (or (position (code-char 0) text) (length text)))
         (width (and (member end '(4 7 10 13)) (char= (char text 0) #\#)
                     (truncate (1- end) 3)))
         (intensity (and (>= end 5) (string= "rgbi:" text :end2 5)))
         (start (cond (width 1) (intensity 5)
                      ((and (>= end 4) (string= "rgb:" text :end2 4)) 4))))
    ;; The punctuation scanner masks non-ASCII bytes. Only an actual
    ;; NUL terminates a specification in xfaces.c.
    (when (and start (or (= end (length text)) (zerop (el-string-code spec end))))
      (loop for index below 3
            for stop = (cond (width (+ start width)) ((= index 2) end)
                             (t (position #\/ text :start start :end end)))
            for value = (and stop (editor-color-component text start stop intensity))
            unless value return nil
            collect value
            do (setq start (if width stop (1+ stop)))))))

(defun editor-rgb-components (rgb)
  (loop repeat 3
        unless (and (consp rgb) (typep (car rgb) 'fixnum)) return nil
        collect (logand #xffff (pop rgb))))

(defun editor-tty-color (color frame)
  ;; Both text displays use tty-color-desc for palette approximation.
  ;; An indexed color without RGB data uses the terminal's default RGB.
  (let* ((text (el-check-string color))
         (end (position (if (stringp text) (code-char 0) 0) text))
         (name (if end (el-subseq text 0 end t) text))
         (lookup (el-intern "tty-color-desc")))
    (editor-check-frame frame)
    (or (when (zerop (length name)) '(0 0 0))
        (when (el-fboundp lookup)
          (let ((desc (el-funcall lookup name (or frame *editor-frame*))))
            (cond ((and (consp desc) (consp (cdr desc)))
                   (when (typep (second desc) 'fixnum)
                     (or (editor-rgb-components (cddr desc))
                         (unless (= (second desc) -1) '(0 0 0)))))
                  ;; Before the palette is initialized, xfaces.c accepts
                  ;; color requests using the terminal defaults.
                  ((null (editor-variable "tty-defined-color-alist")) '(0 0 0)))))
        (when (member name '("unspecified-fg" "unspecified-bg") :test #'el-string-equal)
          '(0 0 0)))))

(def-el "color-supported-p" (color &optional frame background-p)
  "Return non-nil if FRAME can display COLOR, optionally as a background."
  ;; Foreground and background share the same palette on both hosts.
  (declare (ignore background-p))
  (not (null (editor-tty-color color frame))))

(def-el "color-gray-p" (color &optional frame)
  "Return non-nil if COLOR is a shade of gray on FRAME."
  (let ((rgb (editor-tty-color color frame)))
    ;; xfaces.c accepts near-black or less than 5% pairwise variation.
    ;; The largest and smallest components give the strictest comparison.
    (when rgb
      (let ((high (reduce #'max rgb)))
        (or (< high 5000) (< (- high (reduce #'min rgb)) (floor high 20)))))))

(defun editor-color-rgb (color frame)
  ;; tty-color-values uses this frame's palette, including true color
  ;; on the browser canvas. A metric receives fresh component lists.
  (let ((rgb (cond ((not (el-string-p color)) color)
                   ((zerop (length color)) '(0 0 0))
                   (t (el-funcall (el-intern "tty-color-values") color frame)))))
    (or (editor-rgb-components rgb)
        (el-signal "error" (cons "Invalid color" (if (listp color) color (list color)))))))

(def-el "color-distance" (color1 color2 &optional frame metric)
  (let* ((display (editor-frame-for frame))
         (x (editor-color-rgb color1 display))
         (y (editor-color-rgb color2 display)))
    (if metric (el-funcall metric x y)
        ;; Riemersma's red-mean weighting, with the same fixed-point
        ;; rounding as color_distance in xfaces.c.
        (let ((r (- (first x) (first y))) (g (- (second x) (second y)))
              (b (- (third x) (third y))) (mean (ash (+ (first x) (first y)) -1)))
          (ash (+ (ash (* (+ #x20000 mean) r r) -16)
                  (* 4 g g)
                  (ash (* (- #x2ffff mean) b b) -16))
               -16)))))

(defvar *editor-faces-changed* t)

(def-el "clear-face-cache" (&optional thoroughly)
  ;; The host owns the fonts. Drop the rendered view on our single frame.
  (declare (ignore thoroughly))
  (setq *editor-faces-changed* t)
  nil)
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

(defun editor-frame-color (key value)
  (let ((face (gethash (el-intern "default") *editor-frame-faces*))
        (background (eq key (el-intern "background-color"))))
    (when face
      ;; faces.el resets text frames to the terminal's own colors. On
      ;; the canvas we know those colors, including after disable-theme.
      (when (editor-variable "mirimacs--canvas")
        (cond ((equal value "unspecified-bg") (setq value "white"))
              ((equal value "unspecified-fg") (setq value "black"))))
      (setf (cdr (assoc key *editor-frame-parameters*)) value)
      (setf (aref face (editor-face-index (el-intern (if background ":background" ":foreground"))))
            (if (el-string-p value) value (el-intern "unspecified")))
      (setq *editor-faces-changed* t)
      (when (and background (el-fboundp (el-intern "frame-set-background-mode")))
        (el-funcall (el-intern "frame-set-background-mode") *editor-frame*)))))

(defun editor-face-name (face)
  (when (el-string-p face) (setq face (el-intern (copy-seq (el-string face)))))
  (loop with name = face with seen = nil
        for alias = (and name (symbolp name) (el-get name (el-intern-literal "face-alias")))
        unless (and alias (symbolp alias)) return name
        do (when (member name seen) (el-signal "circular-list" (list face)))
           (push name seen)
           (setq name alias)))

(defun editor-face (name frame &optional missing-ok)
  (let ((attrs (if (eq frame t)
                   (cdr (el-gethash name (el-value (el-intern-literal "face--new-frame-defaults"))))
                   (progn (editor-frame-for frame) (gethash name *editor-frame-faces*)))))
    ;; Both hash tables and their contents are visible to Lisp.
    (unless (or (and missing-ok (null attrs))
                (and (vectorp attrs) (= (length attrs) (length *editor-face-attributes*))
                     (eq (aref attrs 0) (el-intern-literal "face"))))
      (el-signal "error" (list "Invalid face" name)))
    attrs))

(defun editor-empty-face ()
  (let ((attrs (make-array (length *editor-face-attributes*)
                           :initial-element (el-intern-literal "unspecified"))))
    (setf (aref attrs 0) (el-intern-literal "face"))
    attrs))

(def-el "internal-make-lisp-face" (face &optional frame)
  (when frame (editor-frame-for frame))
  (let* ((name (editor-face-name (el-check-symbol face)))
         (global (editor-face name t t)))
    (unless global
      (setq global (editor-empty-face))
      (el-put name (el-intern-literal "face") *editor-next-face-id*)
      (el-puthash name (cons *editor-next-face-id* global)
                  (el-value (el-intern-literal "face--new-frame-defaults")))
      (incf *editor-next-face-id*))
    (if frame
        (setf *editor-faces-changed* t
              (gethash name *editor-frame-faces*) (editor-empty-face))
        (fill global (el-intern-literal "unspecified") :start 1))))

(def-el "internal-lisp-face-p" (face &optional frame)
  (when frame (editor-frame-for frame))
  (editor-face (editor-face-name face) (or frame t) t))

(def-el "internal-get-lisp-face-attribute" (face attr &optional frame)
  (let ((value (aref (editor-face (editor-face-name face) frame) (editor-face-index attr))))
    (if (eq value (el-intern-literal ":ignore-defface")) (el-intern-literal "unspecified") value)))

(def-el "internal-lisp-face-attribute-values" (attr)
  ;; faces.el adds colors on graphical frames and handles font tables
  ;; separately. Only the boolean choices come from this primitive.
  (when (member (el-check-symbol attr)
                (mapcar #'el-intern '(":underline" ":overline" ":strike-through" ":inverse-video" ":extend")))
    (list t nil)))

;; Both text hosts can describe a font without opening it. Check only
;; registered built-in types, since a record can report any type name.
(defstruct el-font-spec properties)
(setf (gethash 'el-font-spec *el-struct-types*) (el-intern "font-spec")
      (gethash 'el-font-spec *el-equal-components*) #'el-font-spec-properties)

(def-el "fontp" (object &optional extra-type)
  (flet ((font-type-p (type)
           (or (el-eq type (el-intern "font-spec"))
               (el-eq type (el-intern "font-entity"))
               (el-eq type (el-intern "font-object")))))
    (let ((type (gethash (type-of object) *el-struct-types*)))
      (cond ((el-eq extra-type nil) (font-type-p type))
            ((font-type-p extra-type) (el-eq type extra-type))
            (t (el-wrong-type "font-extra-type" extra-type))))))

;; Keep aliases together with their numeric values, as in font.c.
(defvar *editor-font-style-table*
  (loop for (key . groups) in
        '((":weight" (0 "thin") (40 "ultra-light" "ultralight" "extra-light" "extralight")
           (50 "light") (55 "semi-light" "semilight" "demilight")
           (80 "regular" "normal" "unspecified" "book") (100 "medium")
           (180 "semi-bold" "semibold" "demibold" "demi-bold" "demi") (200 "bold")
           (205 "extra-bold" "extrabold" "ultra-bold" "ultrabold")
           (210 "black" "heavy") (250 "ultra-heavy" "ultraheavy"))
          (":slant" (0 "reverse-oblique" "ro") (10 "reverse-italic" "ri")
           (100 "normal" "r" "unspecified") (200 "italic" "i" "ot") (210 "oblique" "o"))
          (":width" (50 "ultra-condensed" "ultracondensed")
           (63 "extra-condensed" "extracondensed") (75 "condensed" "compressed" "narrow")
           (87 "semi-condensed" "semicondensed" "demicondensed")
           (100 "normal" "medium" "regular" "unspecified")
           (113 "semi-expanded" "semiexpanded" "demiexpanded") (125 "expanded")
           (150 "extra-expanded" "extraexpanded") (200 "ultra-expanded" "ultraexpanded" "wide")))
        collect (cons (el-intern key)
                      (loop for (number . names) in groups collect (cons number (mapcar #'el-intern names))))))

(defun editor-font-style (table value &optional register)
  ;; A numeric style encodes the value, row and alias index. Return
  ;; the alias matching the caller's spelling, including for XLFD names.
  (let ((name (and (el-symbol-p value) (el-symbol-name (el-check-symbol value)))))
    (or (loop for (number . aliases) in (cdr table) for row from 0
              thereis (cond (name (find name aliases :test #'string-equal :key #'el-symbol-name))
                            ((integerp value)
                             (let ((index (- value (ash number 8) (ash row 4))))
                               (and (<= 0 index) (< index (length aliases)) (nth index aliases))))))
        ;; A recognized Fontconfig shorthand (e.g. roman) can introduce
        ;; a new spelling for subsequent explicit properties.
        (when register
          (nconc table (list (list 100 value)))
          value))))

(defun editor-font-spacing (value)
  (cond ((typep value '(integer 0 110)) value)
        ((el-symbol-p value)
         (let ((name (el-symbol-name (el-check-symbol value))))
           (when (= (length name) 1)
             (case (char-upcase (char name 0)) (#\P 0) (#\D 90) (#\M 100) (#\C 110)))))))

(defun editor-font-intern (word)
  (el-intern-in word (el-obarray nil)))

(defun editor-font-value (key value &optional shorthand)
  (flet ((invalid () (el-signal "error" (list "invalid font property" (cons key value)))))
    (cond ((null value) nil)
          ((assoc key *editor-font-style-table*)
           (or (editor-font-style (assoc key *editor-font-style-table*) value shorthand) (invalid)))
          ((eq key (el-intern ":spacing")) (or (editor-font-spacing value) (invalid)))
          ((member key (mapcar #'el-intern '(":size" ":dpi" ":avgwidth")))
           (if (and (or (typep value 'fixnum) (floatp value)) (>= value 0)) value (invalid)))
          ((member key (mapcar #'el-intern '(":type" ":foundry" ":family" ":adstyle"
                                            ":registry" ":script" ":lang")))
           (let ((sym (cond ((el-string-p value) (editor-font-intern (copy-seq (el-string value))))
                            ((el-symbol-p value) (el-check-symbol value))
                            (t (invalid)))))
             (if (eq key (el-intern ":registry"))
                 (editor-font-intern (string-downcase (el-symbol-name sym))) sym)))
          ((eq key (el-intern ":otf"))
           (if (and (consp value) (<= (el-list-length value) 4)
                    (el-symbol-p (first value)) (el-symbol-p (second value))
                    (loop for tags in (cddr value)
                          always (and (el-list-length tags) (every #'el-symbol-p tags))))
               value (invalid)))
          (t value))))

(defun editor-font-store (spec key value)
  (when (stringp key) (setq key (el-intern key)))
  (let ((entry (assoc key (el-font-spec-properties spec))))
    (if entry (setf (cdr entry) value)
        (push (cons key value) (el-font-spec-properties spec)))))

(defun editor-font-number (word)
  (when (and (plusp (length word)) (= (el-decimal-end word 0) (length word)))
    (loop with n = 0 for c across word
          do (setq n (+ (* n 10) (digit-char-p c)))
             (unless (typep n 'fixnum) (el-signal "overflow-error" (list word)))
          finally (return n))))

(defun editor-font-gtk (spec name)
  ;; Look for a trailing size, then scan styles from the right. Once
  ;; the first unknown word is reached, the entire prefix is the family.
  (loop with end = (length name) with seen
        initially
          (let ((start (1+ (or (position #\Space name :from-end t) -1))))
            (when (and (< start end) (= (el-decimal-end name start) end))
              (editor-font-store spec ":size" (el-decimal-float name start end end end))
              (setq end (1- start))))
        while (plusp end)
        do (let* ((space (loop for i downfrom (1- end) to 0
                                when (and (char= (char name i) #\Space)
                                          (or (zerop i) (char/= (char name (1- i)) #\\)))
                                  return i))
                  (word (subseq name (if space (1+ space) 0) end))
                  (key (cond ((member word '("Ultra-Light" "Light" "Book" "Medium" "Semi-Bold" "Bold")
                                      :test #'equal) ":weight")
                             ((member word '("Italic" "Oblique") :test #'equal) ":slant")
                             ((member word '("Semi-Condensed" "Condensed") :test #'equal) ":width"))))
             (unless key
               (editor-font-store spec ":family" (editor-font-intern (subseq name 0 end)))
               (return))
             (unless (member key seen :test #'equal)
               (editor-font-store spec key (el-intern (string-downcase word)))
               (push key seen))
             (setq end (or space 0)))))

(defun editor-font-fc-property (spec item)
  (let ((equals (position #\= item)))
    (cond (equals
           (let ((key (subseq item 0 equals)) (word (subseq item (1+ equals))))
             (when (equal key "pixelsize") (setq key "size"))
             (when (member key '("foundry" "family" "adstyle" "registry" "weight" "slant"
                                 "width" "size" "dpi" "spacing" "avgwidth" "lang") :test #'equal)
               (let ((property (el-intern (concatenate 'string ":" key))))
                 (editor-font-store spec property
                                    (editor-font-value property (or (editor-font-number word)
                                                                    (editor-font-intern word))))))))
          ((member item '("proportional" "mono" "charcell") :test #'equal)
           (editor-font-store spec ":spacing" (editor-font-spacing (el-intern (subseq item 0 1)))))
          (t (let ((key (cond ((member item '("thin" "ultra-light" "light" "semi-light" "book"
                                             "medium" "normal" "semibold" "demibold" "bold"
                                             "ultra-bold" "black" "heavy" "ultra-heavy") :test #'equal)
                               (el-intern ":weight"))
                              ((member item '("roman" "italic" "oblique") :test #'equal)
                               (el-intern ":slant")))))
               (when key (editor-font-store spec key (editor-font-value key (el-intern item) t))))))))

(defun editor-font-fcname (spec name)
  ;; An unescaped colon or a dash followed by a point size selects
  ;; Fontconfig syntax. Spaces before either belong to the family.
  (let* ((dash nil)
         (colon (loop for i below (length name)
                      do (case (char name i) (#\\ (incf i)) (#\- (setq dash i)) (#\: (return i)))))
         (word (when dash (subseq name (1+ dash) colon)))
         (size (when (and word (every (lambda (c) (find c "0123456789.")) word)
                          (<= (count #\. word) 1))
                 (let ((n (length word)))
                   (if (zerop n) 0d0 (el-decimal-float word 0 (or (position #\. word) n) n n)))))
         (end (if size dash colon)))
    (if (null end) (editor-font-gtk spec name)
        (progn
          (when (plusp end)
            (editor-font-store spec ":family" (editor-font-intern (subseq name 0 end))))
          (when size (editor-font-store spec ":size" size))
          (loop while colon
                do (let ((start (1+ colon)))
                     (setq colon (position #\: name :start start))
                     (editor-font-fc-property spec (subseq name start colon))))))))

(defun editor-font-xlfd-fields (name)
  ;; In a full XLFD the last twelve fields follow the family, which
  ;; can itself contain dashes. A leading * can stand for the foundry.
  (let* ((dash (position #\- name))
         (start (cond ((or (equal name "*") (and (eql dash 1) (char= (char name 0) #\*))) 0)
                      (dash (1+ dash))
                      (t (return-from editor-font-xlfd-fields nil))))
         (count (1+ (count #\- name :start start))))
    (loop for index below count
          for stop = (position #\- name :start start)
          when (and (= index 1) (> count 14))
            do (loop repeat (- count 14)
                     do (setq stop (position #\- name :start (1+ stop))))
          collect (subseq name start stop)
          while stop do (setq start (1+ stop)))))

(defun editor-font-xlfd-slots (word start end final)
  ;; In shortened names font.c distinguishes a pixel size (up to 48)
  ;; from decipoints, resolution and average width by magnitude.
  (let ((number (editor-font-number word)))
    (cond (final '(13))
          (number (cond ((zerop number) '(6 7 8 9 11)) ((<= number 48) '(6)) (t '(7 8 9 11))))
          ((zerop (length word)) '(0 5))
          ((zerop start) '(0))
          (t (let ((value (editor-font-intern word)))
               (or (loop for table in *editor-font-style-table* for i from 2
                         when (and (<= start i end) (editor-font-style table value))
                           return (list i))
                   (if (editor-font-spacing value) '(10) '(1 5 12))))))))

(defun editor-font-expand-xlfd (fields)
  ;; Each * in an abbreviated XLFD can span one or more fields. Try the
  ;; earliest compatible slot that also leaves room for the rest. The
  ;; grammar bounds the search and recursion to the fourteen XLFD fields.
  (let ((result (make-array 14 :initial-element "*")))
    (labels ((place (words start wildcard)
               (let ((word (car words)) (end (- 14 (length words))))
                 (cond ((null words) (or wildcard (= start 14)))
                       ((equal word "*") (place (cdr words) (1+ start) t))
                       (t (loop for i in (editor-font-xlfd-slots word start end (null (cdr words)))
                                when (and (<= start i end) (or wildcard (= start i))
                                          (place (cdr words) (1+ i) nil))
                                  return (setf (aref result i) word)))))))
      (when (place fields 0 nil) (coerce result 'list)))))

(defun editor-font-matrix-size (word)
  ;; In an XLFD size matrix [A B C D], D is the scalar height.
  (let ((end (1- (length word))))
    (when (and (plusp end) (char= (char word 0) #\[) (char= (char word end) #\]))
      (loop with pos = 1 repeat 4
            for start = (position-if-not (lambda (c) (char= c #\Space)) word :start pos :end end)
            for stop = (and start (or (position #\Space word :start start :end end) end))
            for value = (and start (el-decimal (substitute #\- #\~ (subseq word start stop))))
            unless value return nil
            do (setq pos stop)
            finally (return (when (and (= pos end) (<= 0 value most-positive-fixnum))
                              (truncate value)))))))

(defun editor-font-xlfd (spec name)
  (let ((fields (editor-font-xlfd-fields name)))
    (when (< (length fields) 14) (setq fields (and fields (editor-font-expand-xlfd fields))))
    (unless fields (el-error "Invalid font name: ~A" name))
    (labels ((field (i) (let ((s (nth i fields))) (unless (equal s "*") s)))
             (number (i)
               (let ((s (field i)))
                 (when s
                   (when (and (= i 11) (plusp (length s)) (char= (char s 0) #\~))
                     (setq s (subseq s 1)))
                   (or (editor-font-number s) (el-error "Invalid font name: ~A" name))))))
      (loop for key in '(":foundry" ":family" ":weight" ":slant" ":width" ":adstyle")
            for i from 0 for word = (field i)
            for value = (and word (editor-font-intern word))
            if (<= 2 i 4)
              do (when value
                   (let ((table (assoc (el-intern key) *editor-font-style-table*)))
                     (editor-font-store spec key (or (editor-font-style table value)
                                                     (el-error "Invalid font name: ~A" name)))))
            else do (editor-font-store spec key value))
      (let ((size (or (and (field 6) (or (editor-font-matrix-size (field 6)) (number 6)))
                      (and (field 7) (let ((matrix (editor-font-matrix-size (field 7))))
                                       (if matrix (float matrix 0d0) (/ (number 7) 10d0)))))))
        (when size (editor-font-store spec ":size" size)))
      (editor-font-store spec ":dpi" (number 9))
      (when (field 10)
        (editor-font-store spec ":spacing"
                           (or (editor-font-spacing (or (editor-font-number (field 10))
                                                        (editor-font-intern (field 10))))
                               (el-error "Invalid font name: ~A" name))))
      (editor-font-store spec ":avgwidth" (number 11))
      (when (or (field 12) (field 13))
        (editor-font-store spec ":registry"
                           (editor-font-intern (concatenate 'string (nth 12 fields) "-" (nth 13 fields))))))))

(defun editor-font-name (spec value)
  (unless (el-string-p value) (el-wrong-type "stringp" value))
  (let ((name (el-string value)))
    (cond ((zerop (length name)) (el-error "Invalid font name: ~A" name))
          ((or (char= (char name 0) #\-) (find #\* name) (find #\? name))
           (editor-font-xlfd spec name))
          (t (editor-font-fcname spec name))))
  value)

(def-el "font-spec" (&rest args)
  "Create a font specification from property and value pairs."
  (let ((spec (make-el-font-spec)))
    (loop for tail on args by #'cddr for key = (el-check-symbol (car tail)) for value = (cadr tail)
          unless (cdr tail) do (el-error "No value for key ‘~A’" (el-symbol-name key))
          do (editor-font-store spec key (if (eq key (el-intern ":name"))
                                             (editor-font-name spec value)
                                             (editor-font-value key value))))
    ;; Equal specs compare independently of the order of the arguments.
    (setf (el-font-spec-properties spec)
          (sort (delete-if-not #'cdr (el-font-spec-properties spec)) #'string<
                :key (lambda (item) (el-symbol-name (car item)))))
    spec))

(def-el "font-get" (font property)
  "Return the value of PROPERTY in FONT, or nil if it is unspecified."
  (unless (el-font-spec-p font) (el-wrong-type "font" font))
  (cdr (assoc (el-check-symbol property) (el-font-spec-properties font))))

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

(defun editor-merge-height (value base &optional (invalid value))
  (cond ((typep value 'fixnum) value)
        ((and (floatp value) (integerp base)) (values (truncate (* value base))))
        ((and (floatp value) (floatp base)) (* value base))
        ((and (floatp value) (eq base (el-intern "unspecified"))) value)
        ((el-function-p value)
         (let ((result (el-funcall value base)))
           (if (and (integerp base) (not (integerp result))) invalid result)))
        (t invalid)))

(def-el "merge-face-attribute" (attr value1 value2)
  (cond ((or (eq value1 (el-intern "unspecified")) (eq value1 (el-intern ":ignore-defface"))) value2)
        ((eq attr (el-intern ":height")) (editor-merge-height value1 value2))
        (t value1)))

;; Anonymous face specifications are merged for display. Unlike setting
;; a named face, a bad attribute does not discard the other properties.
(defun editor-face-property-p (attr value)
  (let ((key (el-symbol-name attr))
        (styles (assoc attr *editor-font-style-table*)))
    (cond (styles (and (el-symbol-p value) (editor-font-style styles value)))
          ((member key '(":family" ":foundry" ":foreground" ":background" ":distant-foreground")
                   :test #'equal) (el-string-p value))
          ((member key '(":extend" ":inverse-video") :test #'equal) (or (null value) (eq value t)))
          ((member key '(":underline" ":overline" ":strike-through" ":box") :test #'equal)
           (or (null value) (eq value t) (el-string-p value)
               (and (consp value) (or (equal key ":underline") (equal key ":box")))
               (and (equal key ":box") (typep value 'fixnum) (not (zerop value)))))
          ((equal key ":font") (el-font-spec-p value))
          ((equal key ":stipple")
           (or (null value) (el-string-p value)
               (and (consp value) (consp (cdr value)) (consp (cddr value))
                    (typep (first value) '(integer 1 *)) (typep (second value) '(integer 1 *))
                    (el-string-p (third value))
                    (<= (* (ceiling (first value) 8) (second value)) (el-string-bytes (third value)))))))))

(defun editor-face-clear-font (attrs attr)
  ;; A later style choice supersedes the corresponding constraints of
  ;; an earlier :font. Never change the caller's font specification.
  (let* ((slot (editor-face-index (el-intern ":font")))
         (font (aref attrs slot)))
    (when (el-font-spec-p font)
      (let* ((key (el-symbol-name attr))
             (clear (cond ((equal key ":family")
                           '(":family" ":foundry" ":width" ":adstyle" ":registry" ":size" ":dpi" ":spacing" ":avgwidth"))
                          ((equal key ":foundry")
                           '(":foundry" ":adstyle" ":registry" ":size" ":dpi" ":spacing" ":avgwidth"))
                          ((equal key ":height") '(":size" ":dpi" ":spacing" ":avgwidth"))
                          ((equal key ":width") '(":width" ":avgwidth"))
                          (t (list key)))))
        (setf (aref attrs slot)
              (make-el-font-spec
               :properties (loop for (name . value) in (el-font-spec-properties font)
                                 unless (or (eq name (el-intern ":name"))
                                            (member (el-symbol-name name) clear :test #'equal))
                                   collect (cons name value))))))))

(defun editor-face-overlay (attrs attr value &optional named)
  (let ((slot (position attr *editor-face-attributes* :start 1)))
    (cond ((eq value (el-intern "unspecified")) t)
          ((null slot) nil)
          ((eq attr (el-intern ":height"))
           (let ((height (handler-case (editor-merge-height value (aref attrs slot) nil)
                           (elisp-error () nil))))
             (when height
               (setf (aref attrs slot) height)
               (editor-face-clear-font attrs attr)
               t)))
          ((or named (editor-face-property-p attr value))
           (when (and (eq attr (el-intern ":box")) (eq value t)) (setq value 1))
           (setf (aref attrs slot) value)
           (when (<= slot (editor-face-index (el-intern ":slant")))
             (editor-face-clear-font attrs attr))
           t))))

(defun editor-overlay-named-face (attrs from)
  (let* ((slot (editor-face-index (el-intern ":font")))
         (font (aref from slot))
         (props (and (el-font-spec-p font) (el-font-spec-properties font)))
         (inherit (editor-face-index (el-intern ":inherit"))))
    ;; In a named remapping a font spec supplies face styles as well.
    ;; Its size is separate from the face height.
    (when (el-font-spec-p font)
      (setf (aref attrs slot)
            (make-el-font-spec :properties (remove (el-intern ":size") props :key #'car))))
    (loop for i from 1 below (length from)
          unless (or (= i slot) (= i inherit))
            do (editor-face-overlay attrs (aref *editor-face-attributes* i) (aref from i) t))
    (when props
      (loop for name in '(":family" ":foundry" ":width" ":weight" ":slant")
            for key = (el-intern name) for value = (cdr (assoc key props))
            when value
              do (setf (aref attrs (editor-face-index key))
                       (if (or (equal name ":family") (equal name ":foundry"))
                           (el-symbol-name value) value))))
    (setf (aref attrs inherit) nil)))

(def-el "face-attributes-as-vector" (plist)
  "Return a fresh vector of the face attributes specified by PLIST."
  ;; Walk face references on an explicit stack. Earlier faces in a list
  ;; win, but properties in an anonymous face take effect left to right.
  ;; Track only the active path so shared subtrees are applied each time.
  (let* ((unspecified (el-intern "unspecified"))
         (inherit (el-intern ":inherit"))
         (parent (editor-face-index inherit))
         (attrs (make-array (length *editor-face-attributes*) :initial-element unspecified))
         (active (make-hash-table :test 'eq))
         (pending (list (cons :face plist)))
         (valid t))
    (labels ((visit (ref) (when ref (push (cons :face ref) pending)))
             (enter (key state)
               (push (list* :leave key (gethash key active)) pending)
               (setf (gethash key active) state))
             (named (ref)
               (let* ((name (handler-case (editor-face-name ref)
                              (elisp-error (c)
                                (if (eq (el-error-symbol c) (el-intern "circular-list"))
                                    (el-intern "default") (error c)))))
                      (state (gethash name active))
                      (remap (unless state
                               (el-search-list name (editor-variable "face-remapping-alist") :eq :car))))
                 (cond (remap
                        ;; Resolve a replacement separately. A reference
                        ;; back to NAME then uses its original definition.
                        (enter name :remap)
                        (push (list* :remap attrs valid) pending)
                        (setq attrs (editor-empty-face) valid t)
                        (visit (cdr remap)))
                       ((eq state :named) (setq valid nil))
                       (t
                        (let ((from (copy-seq (editor-face name nil t))))
                          (cond ((null from) (setq valid nil))
                                (t
                                 (enter name :named)
                                 (loop for i from 1 below (length from)
                                       when (eq (aref from i) (el-intern "reset"))
                                         do (setf (aref from i) (aref (editor-face (el-intern "default") nil) i)))
                                 (push (list* :overlay from valid) pending)
                                 (unless (eq (aref from parent) unspecified) (visit (aref from parent))))))))))
             (properties (ref)
               (when (and (consp ref) (consp (cdr ref)))
                 (let ((attr (car ref)) (value (cadr ref)))
                   (push (cons :properties (cddr ref)) pending)
                   (if (eq attr inherit)
                       (unless (eq value unspecified) (visit value))
                       (unless (editor-face-overlay attrs attr value) (setq valid nil))))))
             (filtered (ref)
               ;; No window matches here. Mark a valid parameter so
               ;; changes to it can invalidate window-dependent faces.
               (let ((filter (and (consp (cdr ref)) (second ref))))
                 (cond ((not (and (consp (cdr ref)) (consp (cddr ref)) (null (cdddr ref))))
                        (setq valid nil))
                       ((or (null filter) (editor-variable "face-filters-always-match")) (visit (third ref)))
                       ((and (consp filter) (eq (car filter) (el-intern ":window"))
                             (consp (cdr filter)) (consp (cddr filter)) (null (cdddr filter)))
                        (unless (el-get (second filter) (el-intern ":filtered"))
                          (el-put (second filter) (el-intern ":filtered") t)))
                       (t (setq valid nil)))))
             (reference (ref)
               (let ((first (car ref)))
                 (cond ((eq first (el-intern ":filtered")) (filtered ref))
                       ((or (eq first (el-intern "foreground-color")) (eq first (el-intern "background-color")))
                        (let ((attr (if (eq first (el-intern "foreground-color")) ":foreground" ":background")))
                          (unless (editor-face-overlay attrs (el-intern attr) (cdr ref)) (setq valid nil))))
                       ((el-keyword-p first) (properties ref))
                       (t (visit first) (visit (cdr ref)))))))
      (loop while pending for task = (pop pending) for ref = (cdr task)
            do (case (car task)
                 (:leave (setf (gethash (car ref) active) (cdr ref)))
                 (:remap
                  (when valid (editor-overlay-named-face (car ref) attrs))
                  (setq attrs (car ref) valid (and valid (cdr ref))))
                 (:overlay
                  ;; A missing parent does not invalidate its child.
                  (editor-overlay-named-face attrs (car ref))
                  (setq valid (cdr ref)))
                 (t
                  (cond ((null ref))
                        ((consp ref)
                         (when (gethash ref active) (el-signal "circular-list" (list ref)))
                         (enter ref t)
                         (if (eq (car task) :properties) (properties ref) (reference ref)))
                        ((eq (car task) :face) (named ref))))))
      attrs)))

;; Parents can be forward references.  Walk known links without recursing
;; through the guest, accounting for shared ancestors and editable lists.
(defun editor-check-inheritance (name frame value)
  (let ((pending (list value)) (seen (make-hash-table :test 'eq))
        (index (editor-face-index (el-intern-literal ":inherit"))))
    (loop while pending for parents = (pop pending)
          do (when (consp parents) (el-list-length parents))
             (dolist (parent (if (consp parents) parents (list parents)))
               (let ((key (editor-face-name (el-check-symbol parent))))
                 (when (eq key name)
                   (el-signal "error" (list "Face inheritance results in inheritance cycle" value)))
                 (unless (or (null key) (eq key (el-intern-literal "unspecified")) (gethash key seen))
                   (setf (gethash key seen) t)
                   (let ((attrs (editor-face key frame t)))
                     (when attrs (push (aref attrs index) pending)))))))))

(defun editor-face-value (name attr value)
  (let ((key (el-symbol-name attr)))
    (cond ((eq value (el-intern-literal "unspecified")) value)
          ((eq value (el-intern-literal "reset"))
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
               (let ((styles (assoc attr *editor-font-style-table*)))
                 (and styles (not (loop for row in (cdr styles) thereis (member value (cdr row))))))
               (and (member key '(":underline" ":overline" ":strike-through" ":box") :test #'equal)
                    (not (or (null value) (eq value t)
                             (and (el-string-p value) (plusp (length value)))
                             (and (equal key ":box") (integerp value) (not (zerop value)))
                             (and (member key '(":underline" ":box") :test #'equal)
                                  (consp value) (evenp (el-list-length value)))))))
           (el-signal "error" (list "Invalid face attribute" attr value)))
          (t value))))

(defun editor-set-local-attribute (name local index new)
  (let ((old (aref local index)))
    (setf (aref local index) new)
    (unless (el-equal old new)
      (setq *editor-faces-changed* t)
      ;; Reflect a theme's default face in the frame before choosing
      ;; the light/dark variants of the remaining faces.
      (when (and (eq name (el-intern "default")) (el-string-p new))
        (let ((attr (aref *editor-face-attributes* index)))
          (cond ((eq attr (el-intern ":background"))
                 (editor-frame-color (el-intern "background-color") new))
                ((eq attr (el-intern ":foreground"))
                 (editor-frame-color (el-intern "foreground-color") new))))))))

(def-el "internal-set-lisp-face-attribute" (face attr value &optional frame)
  ;; set-face-attribute translates an omitted frame to 0, updating both
  ;; existing frames and the defaults.  An explicit frame only changes it.
  (when (or (eq attr (el-intern-literal ":bold")) (eq attr (el-intern-literal ":italic")))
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
    (when (and (eq attr (el-intern-literal ":inherit")) new (not (eq new (el-intern-literal "unspecified"))))
      (when global (editor-check-inheritance name t new))
      (when local (editor-check-inheritance name nil new)))
    (when global
      (setf (aref global index)
            (if (eq new (el-intern-literal "unspecified")) (el-intern-literal ":ignore-defface") new)))
    (when local (editor-set-local-attribute name local index new))
    name))

(def-el "internal-merge-in-global-face" (face frame)
  ;; face-set-after-frame-default reapplies explicit new-frame settings
  ;; after choosing the face spec for the display.
  (unless (eq frame *editor-frame*) (el-wrong-type "frame-live-p" frame))
  (let* ((name (editor-face-name face))
         (global (editor-face name t))
         (local (or (editor-face name frame t)
                    (setf (gethash name *editor-frame-faces*) (editor-empty-face))))
         (unspecified (el-intern "unspecified")))
    (loop for i from 1 below (length global) for value = (aref global i)
          unless (eq value unspecified)
            do (editor-set-local-attribute
                name local i (if (eq value (el-intern ":ignore-defface")) unspecified value))))
  nil)

(def-el "internal-copy-lisp-face" (from to frame new-frame)
  (let ((source (editor-face (editor-face-name from) frame))
        (target (editor-face (editor-face-name to) (or new-frame frame))))
    (replace target source)
    (unless (eq (or new-frame frame) t) (setq *editor-faces-changed* t))
    to))

(def-el "internal-lisp-face-equal-p" (left right &optional frame)
  (el-equal (editor-face (editor-face-name left) frame)
            (editor-face (editor-face-name right) frame)))

(def-el "internal-lisp-face-empty-p" (face &optional frame)
  (let ((attrs (editor-face (editor-face-name face) frame)))
    (loop for i from 1 below (length attrs) always (eq (aref attrs i) (el-intern "unspecified")))))
