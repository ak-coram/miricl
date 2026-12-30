;;;; One logical window and a resumable single-line prompt. Both hosts
;;;; deliver the same event stream. No terminal reads in the command loop.
(in-package #:miriel)

(defvar *editor-commands* (make-hash-table :test 'eq))
(defvar *editor-display-commands* nil)
(defvar *editor-dispatching* nil)
(defvar *editor-keys* #())
(defvar *editor-key-names* (make-hash-table :test 'equal))
(defvar *editor-prefix* "")
(defvar *editor-echo* "")
(defvar *editor-prompt* nil)
(defvar *editor-rows* 1)
(defvar *editor-columns* 1)
(defvar *editor-quit* nil)

(def-el "minibuffer-depth" () (if *editor-prompt* 1 0))

(def-el "mirimacs--invalidate" () (el-reset-viewport))
(def-el "mirimacs--load-highlighting" ()
  ;; Use complete keyword compiler and matcher definitions from the pin.
  ;; Loading every major mode is independent of highlighting our viewport.
  (unless (el-feature-p (el-intern "font-lock"))
    (el-library-definitions
     (editor-expand "font-lock.el" *editor-root*)
     '("font-lock-keywords" "font-lock-keywords-case-fold-search"
       "font-lock-multiline" "font-lock-set-defaults" "font-lock-compile-keyword"
       "font-lock-compile-keywords" "font-lock--filter-keywords"
       "font-lock-apply-highlight" "font-lock-fontify-anchored-keywords"
       "font-lock-fontify-keywords-region")
     '("defvar-local"))))

;; The interactive image only preloads selected simple.el commands.
;; Load the rest of the selection support if a mode actually needs it.
(def-el "mirimacs--load-selection" ()
  (unless (el-feature-p (el-intern "simple"))
    (el-library-definitions
     (editor-expand "simple.el" *editor-root*)
     '("use-region-p" "region-active-p" "activate-mark" "activate-mark-hook"
       "use-empty-active-region" "self-insert-uses-region-functions"
       "push-mark-command" "push-mark" "mark-ring" "mark-ring-max"
       "global-mark-ring" "global-mark-ring-max" "region-extract-function"
       "filter-buffer-substring-functions" "filter-buffer-substring-function"
       "filter-buffer-substring" "buffer-substring--filter")
     '("defcustom" "defvar-local" "setq")))
  (unless (el-symbol-function (el-intern "timerp"))
    (el-library-definitions (editor-expand "emacs-lisp/timer.el" *editor-root*) '("timerp"))))

(el-defvar (el-intern "command-error-function") (el-intern "command-error-default-function"))
(def-el "command-error-default-function" (data context caller)
  (declare (ignore caller))
  (el-list-length data)
  (let ((label (el-symbol-name (el-check-symbol (car data)))))
    (setq *editor-echo*
          (concatenate 'string (or context "")
                       (if (and (member label '("error" "user-error") :test #'equal)
                                (stringp (second data)))
                           (second data)
                           (format nil "~A~@[ ~A~]" label (when (cdr data) (print-elisp (cdr data))))))))
  nil)

(defstruct editor-prompt label callback complete (input "") (cursor 0)
  search-start search-origin forward failed)

(defun editor-prompt (label callback)
  (unless (stringp label) (el-wrong-type "stringp" label))
  (setq *editor-prompt* (make-editor-prompt :label label :callback callback))
  nil)

(defun editor-cancel ()
  (when (and *editor-prompt* (editor-prompt-search-start *editor-prompt*))
    (el-goto (editor-prompt-search-start *editor-prompt*)))
  (setq *editor-prompt* nil *editor-keys* #() *editor-prefix* "")
  (editor-set "prefix-arg" nil))

(defun editor-confirm (message callback)
  (editor-prompt message
    (lambda (answer)
      (if (member answer '("y" "yes") :test #'string-equal)
          (funcall callback)
          (setq *editor-echo* "Canceled")))))

(def-el "mirimacs--quit" ()
  (if (some #'el-buffer-modified *el-buffers*)
      (editor-confirm "Discard unsaved changes and quit? (yes or no) "
                      (lambda () (setq *editor-quit* t)))
      (setq *editor-quit* t)))

(def-el "mirimacs--prompt" (label callback &optional complete)
  (editor-prompt label (el-function callback))
  (setf (editor-prompt-complete *editor-prompt*) complete)
  nil)

(def-el "mirimacs--search" (forward)
  (editor-prompt "" nil)
  (setf (editor-prompt-search-start *editor-prompt*) (el-point)
        (editor-prompt-search-origin *editor-prompt*) (el-point)
        (editor-prompt-forward *editor-prompt*) forward)
  nil)

(defun editor-search (prompt)
  (let ((text (editor-prompt-input prompt))
        (fn (if (editor-prompt-forward prompt) "search-forward" "search-backward"))
        (old (el-point)))
    (el-goto (editor-prompt-search-origin prompt))
    (setf (editor-prompt-failed prompt)
          (unless (or (equal text "") (el-funcall (el-intern fn) text nil t))
            (el-goto old)
            t))))

(defun editor-prompt-key (prompt key &optional paste)
  (let* ((input (editor-prompt-input prompt)) (cursor (editor-prompt-cursor prompt))
         (searching (editor-prompt-search-start prompt)))
    (flet ((replace-text (a b text)
             (setf (editor-prompt-input prompt)
                   (concatenate 'string (subseq input 0 a) text (subseq input b))
                   (editor-prompt-cursor prompt) (+ a (length text)))
             (when searching (editor-search prompt))))
      (cond ((or paste (= 1 (length key))) (replace-text cursor cursor key))
            ((and (equal key "TAB") (editor-prompt-complete prompt))
             (let ((result (el-funcall (editor-prompt-complete prompt) input)))
               (when (stringp result) (replace-text 0 (length input) result))))
            ((equal key "RET")
             (setq *editor-prompt* nil)
             (when (editor-prompt-callback prompt)
               (funcall (editor-prompt-callback prompt) input)))
            ((and searching (member key '("C-s" "C-r") :test #'equal))
             (setf (editor-prompt-forward prompt) (equal key "C-s")
                   (editor-prompt-search-origin prompt) (el-point))
             (editor-search prompt))
            ((equal key "DEL") (when (plusp cursor) (replace-text (1- cursor) cursor "")))
            ((equal key "delete") (when (< cursor (length input)) (replace-text cursor (1+ cursor) "")))
            ((equal key "C-k") (replace-text cursor (length input) ""))
            ((member key '("C-f" "right") :test #'equal)
             (setf (editor-prompt-cursor prompt) (min (length input) (1+ cursor))))
            ((member key '("C-b" "left") :test #'equal)
             (setf (editor-prompt-cursor prompt) (max 0 (1- cursor))))
            ((member key '("C-a" "home") :test #'equal) (setf (editor-prompt-cursor prompt) 0))
            ((member key '("C-e" "end") :test #'equal) (setf (editor-prompt-cursor prompt) (length input)))
            ((equal key "escape") (editor-cancel))))))

;; Use the resolved function as the key. Redefining a primitive in Elisp
;; must replace its interactive spec, including through aliases.
(defun editor-register-commands ()
  (dolist (group '(("p" "self-insert-command" "delete-char" "delete-backward-char"
                    "backward-delete-char-untabify" "forward-char" "backward-char" "forward-word"
                    "next-line" "previous-line" "move-beginning-of-line" "move-end-of-line"
                    "beginning-of-line" "end-of-line" "forward-line" "insert-tab")
                   ("P" "set-mark-command" "recenter" "scroll-up-command" "scroll-down-command" "eval-last-sexp")
                   ("" "undo" "newline" "kill-line" "yank" "beginning-of-buffer" "end-of-buffer" "eval-buffer")
                   ("r" "kill-region" "kill-ring-save" "copy-region-as-kill" "delete-region" "eval-region")
                   ("FFind file: " "find-file") ("FWrite file: " "write-file")
                   ("BSwitch to buffer: " "switch-to-buffer") ("bKill buffer: " "kill-buffer")
                   ("P" "save-buffer")))
    (dolist (name (cdr group))
      (let ((fn (el-function (el-intern name))))
        (setf (gethash fn *editor-commands*) (list (el-intern "interactive") (car group)))))))

(defun editor-interactive-form (command)
  (let ((fn (el-indirect command)))
    (or (and (symbolp command) (el-get command (el-intern "interactive-form")))
        (and (functionp fn) (getf (el-lambda-info fn) :interactive))
        (gethash fn *editor-commands*)
        (when (el-guest-form-p fn "lambda")
          (el-list-length fn)
          (find-if (lambda (form) (el-guest-form-p form "interactive")) (cddr fn))))))

(defun editor-command-p (command &optional interactive)
  (let ((fn (el-indirect command)))
    (or (and (not interactive) (vectorp fn))
        (when (el-autoload-p fn) (el-list-length fn) (not (null (fourth fn))))
        (not (null (editor-interactive-form command))))))

(defun editor-prefix-number (arg)
  (cond ((integerp arg) arg) ((eq arg (el-intern "-")) -1)
        ((and (consp arg) (integerp (car arg))) (car arg)) (t 1)))

(defun editor-call (command &optional record keys)
  (when (and keys (not (vectorp keys))) (el-wrong-type "vectorp" keys))
  (let* ((original (el-function command))
         ;; A fully preloaded library may use recursive terminal reads or
         ;; platform services absent on this display. Only redirect the
         ;; installed command invoked from UI input. Elisp sees the real
         ;; upstream function and any subsequent redefinition takes effect.
         (adapter (and *editor-dispatching* *editor-display-commands*
                       (gethash original *editor-display-commands*)))
         (fn (or adapter original))
         (form (or (editor-interactive-form (or adapter command)) (el-wrong-type "commandp" command)))
         (primitive (gethash fn *editor-commands*))
         ;; A resumable file prompt supplies the argument to the upstream
         ;; find-file command. Its usual reader waits in a recursive edit.
         (spec (second (or primitive form))) (arg (editor-variable "current-prefix-arg")))
    (labels ((invoke (args)
               (el-list-length args)
               (when record
                 (editor-set "command-history"
                             (cons (cons command (mapcar #'el-quote args))
                                   (editor-variable "command-history"))))
               (let ((*editor-keys* (or keys *editor-keys*)))
                 (prog1 (apply #'el-funcall (el-intern "funcall-interactively") fn args)
                   (when (and primitive (member command (mapcar #'el-intern '("save-buffer" "write-file"))))
                     (el-funcall (el-intern "mirimacs--save-message"))))))
             (accept (type text)
               (setq record t)
               (cond ((char= type #\x)
                      (multiple-value-bind (datum pos eof) (read-elisp text)
                        (when (or eof (/= (el-skip-space text pos (length text)) (length text)))
                          (el-error "Expected one expression"))
                        (invoke (list datum))))
                     ((char= type #\b)
                      (let ((buffer (el-live-buffer (if (equal text "") *el-buffer* text))))
                        (if (and (eq command (el-intern "kill-buffer")) (el-buffer-modified buffer))
                            (editor-confirm "Discard unsaved changes? (yes or no) "
                                            (lambda () (invoke (list buffer))))
                            (invoke (list (el-buffer-name buffer))))))
                     ((and (char= type #\B) (equal text "")) (invoke (list (el-buffer-name (el-other-buffer)))))
                     ((and (char= type #\F) (equal text "")) (el-error "File name required"))
                     (t (invoke (list text))))))
      (cond ((and primitive (eq command (el-intern "save-buffer")) (not (el-buffer-file *el-buffer*)))
             (editor-prompt "File to save in: "
                            (lambda (path)
                              (editor-save path)
                              (el-funcall (el-intern "mirimacs--save-message")))))
            ((not (stringp spec)) (invoke (and spec (eval-form spec t))))
            (t
             (when (find #\* spec :end (or (position-if-not (lambda (x) (find x "*^@")) spec)
                                            (length spec)))
               (el-check-writable))
             (let* ((string (string-left-trim "*^@" spec))
                    (kind (when (plusp (length string)) (char string 0))))
               (case kind
                 ((nil) (invoke nil))
                 (#\p (invoke (list (editor-prefix-number arg))))
                 (#\P (invoke (list arg)))
                 (#\d (invoke (list (el-point))))
                 (#\m (invoke (list (el-mark-position))))
                 (#\r (invoke (list (min (el-mark-position) (el-point))
                                    (max (el-mark-position) (el-point)))))
                 ((#\F #\B #\b #\s #\x)
                  (editor-prompt (subseq string 1) (lambda (text) (accept kind text))))
                 (otherwise (el-error "Unsupported interactive spec ~A" spec)))))))))

(el-primitives
 ("interactive-form" (command) editor-interactive-form)
 ("commandp" (object &optional for-call-interactively) editor-command-p)
 ("call-interactively" (command &optional record-flag keys) editor-call)
 ("prefix-numeric-value" (arg) editor-prefix-number))
(def-el "funcall-interactively" (fn &rest args)
  (let ((*el-frames* (cons (list* t (el-intern "funcall-interactively") fn args) *el-frames*)))
    (apply #'el-funcall fn args)))
(def-el "backtrace-frame--internal" (function number base)
  (unless (typep number '(integer 0 *)) (el-wrong-type "natnump" number))
  (when (and (consp base) (typep (car base) '(integer 0 *)))
    (incf number (car base))
    (setq base (cdr base)))
  (let* ((frames (if base (member base *el-frames* :key #'second) *el-frames*))
         (frame (nth number frames)))
    (when frame
      (el-funcall function (first frame) (second frame) (copy-list (cddr frame)) nil))))
(def-el "this-command-keys-vector" () (copy-seq *editor-keys*))
(def-el "current-bidi-paragraph-direction" () (el-intern "left-to-right"))
(el-defvar (el-intern "inhibit-message") nil)
(def-el "current-message" ()
  (when (plusp (length *editor-echo*)) *editor-echo*))
(def-el "message" (string &rest args)
  (let ((message (when string (apply #'el-format string args))))
    (unless (editor-variable "inhibit-message")
      (setq *editor-echo* (or message ""))
      (miricl:target-case
        (:node (when (and message (editor-variable "noninteractive")
                          (editor-variable "mirimacs--batch-output"))
                 (js:invoke (js:global "console") "error" (js:to-js "%s") (js:to-js message))))
        (:browser nil)))
    message))

(defun editor-scroll (arg direction)
  (let* ((amount (if arg (editor-prefix-number arg) (max 1 (- *editor-rows* 2))))
         (n (* direction amount)))
    (setf (el-buffer-top *el-buffer*) (max 0 (+ (el-buffer-top *el-buffer*) n)))
    (el-vertical-motion n)))
(def-el "scroll-up-command" (&optional arg) (editor-scroll arg 1))
(def-el "scroll-down-command" (&optional arg) (editor-scroll arg -1))

(defun editor-wheel (amount)
  ;; Preserve point until it would leave the window.
  (let* ((last (el-last-line (el-current-text)))
         (top (max 0 (min (+ (el-buffer-top *el-buffer*) amount) (- (1+ last) *editor-rows*))))
         (line (el-current-line))
         (target (max top (min line (+ top *editor-rows* -1)))))
    (setf (el-buffer-top *el-buffer*) top)
    (unless (= target line) (el-vertical-motion (- target line)))))

(defun editor-event (key)
  (cond ((= (length key) 1) (char-code (char key 0)))
        ((equal key "escape") 27)
        ((equal key "RET") 13)
        ((equal key "TAB") 9)
        ((equal key "DEL") 127)
        ((member key '("left" "right" "up" "down" "home" "end" "prior" "next"
                       "delete" "C-left" "C-right" "C-home" "C-end") :test #'equal)
         (el-intern key))
        (t (or (gethash key *editor-key-names*)
               (let ((events (el-funcall (el-intern "key-parse") key)))
                 (unless (and (vectorp events) (= 1 (length events)))
                   (el-error "Expected one key event"))
                 (setf (gethash key *editor-key-names*) (el-aref events 0)))))))

(defun editor-post-command ()
  (el-run-hook (el-intern "post-command-hook") nil)
  (when (editor-variable "delayed-warnings-list")
    (el-run-hook (el-intern "delayed-warnings-hook") nil nil (el-intern "mirimacs--warning-hook"))))

(defun editor-command (command original event)
  (editor-set "this-original-command" original)
  (editor-set "this-command" command)
  (editor-set "last-command-event" event)
  (unless (and (eq command (el-intern "self-insert-command"))
               (eq command (editor-variable "last-command")))
    (el-undo-boundary))
  (el-run-hook (el-intern "pre-command-hook") nil)
  (when (editor-variable "this-command")
    (el-funcall (el-intern "command-execute") (editor-variable "this-command") nil *editor-keys*))
  (editor-post-command)
  (editor-set "last-command" (editor-variable "this-command"))
  (setq *editor-keys* #() *editor-prefix* ""))

(defun editor-command-key (event key)
  (setq *editor-keys* (concatenate 'vector *editor-keys* (vector event)))
  (multiple-value-bind (command original) (el-key-binding *editor-keys*)
    (cond ((or (not command) (numberp command))
           (el-error "~A~A is undefined" *editor-prefix* key))
          ((el-keymap command)
           (setq *editor-prefix* (concatenate 'string *editor-prefix* key " ")
                 *editor-echo* (concatenate 'string *editor-prefix* "-")))
          (t (editor-command command original event)))))

(defun editor-key (key)
  (setq *editor-echo* "")
  (when (equal key "C-g") (editor-cancel))
  (if *editor-prompt*
      (editor-prompt-key *editor-prompt* key)
      (let* ((event (editor-event key))
             (map (editor-variable "key-translation-map"))
             (translation (and map (not (and (consp map) (null (cdr map))))
                               (el-lookup-events map (list event)))))
        ;; Translate a single input event once. A replacement can itself
        ;; contain a complete sequence, including ordinary prefix keys.
        (editor-set "last-input-event" event)
        (when (and translation (el-function-p translation))
          (setq translation (el-funcall translation nil)))
        (if (vectorp translation)
            (dolist (item (el-key-events translation))
              (let ((name (el-single-key-description item)))
                (if *editor-prompt* (editor-prompt-key *editor-prompt* name)
                    (editor-command-key item name))))
            (editor-command-key event key)))))

(defun editor-place-point (coordinates)
  (let* ((separator (or (position #\, coordinates) (el-error "Missing column")))
         (row (parse-integer coordinates :end separator))
         (column (parse-integer coordinates :start (1+ separator)))
         (line (+ (el-buffer-top *el-buffer*) row)))
    (unless (and *el-view* (<= 0 row) (< row (el-view-count *el-view*)) (<= 0 column))
      (el-error "Outside the viewport"))
    (editor-cancel)
    (el-goto (min (el-line-bound line t)
                  (+ (el-line-bound line nil) (el-view-left *el-view*) column)))
    (editor-set "last-command" nil)))

(defun editor-accept (kind value name home)
  (cond ((equal kind "key") (editor-key value))
        ((equal kind "text")
         (if *editor-prompt* (editor-prompt-key *editor-prompt* value t)
             (when (plusp (length value))
               (editor-cancel)
               (setq *editor-echo* "")
               (el-undo-boundary)
               (editor-set "this-command" (el-intern "yank"))
               (when (and (editor-variable "delete-selection-mode")
                          (el-funcall (el-intern "use-region-p")))
                 (el-funcall (el-intern "delete-active-region")))
               (el-insert value)
               (editor-post-command)
               (editor-set "last-command" (el-intern "yank")))))
        ((equal kind "point") (editor-place-point value))
        ((equal kind "wheel") (unless *editor-prompt* (editor-wheel (parse-integer value))))
        ((equal kind "import")
         (editor-cancel)
         (editor-import value name)
         (setq *editor-echo* "")
         (editor-set "last-command" nil))
        ((equal kind "start")
         (editor-set "before-init-time" (el-time-convert nil nil))
         (el-reset-viewport)
         (editor-cancel)
         (setq *editor-echo* "" *editor-home* home *editor-quit* nil)
         (el-set-process-home *editor-home*)
         (editor-set "default-directory" (editor-as-directory value))
         (editor-set "user-emacs-directory" (editor-expand "~/.emacs.d/"))
         (el-funcall (el-intern "mirimacs--initialize-paths"))
         (editor-set "after-init-time" (el-time-convert nil nil))
         (when (plusp (length name)) (editor-visit name)))
        ((not (member kind '("export" "resize") :test #'equal))
         (el-error "Unknown editor event ~A" kind))))

(defun editor-region (row col left)
  ;; Send two endpoints, even when the mark is outside the viewport.
  ;; The host can highlight a range without changing the saved text.
  (let ((mark (and (editor-variable "mark-active") (editor-variable "transient-mark-mode")
                   (el-marker-position (el-buffer-mark *el-buffer*)))))
    (when (and mark (/= mark (el-point)))
      (let* ((line (el-line-index (el-current-text) (1- mark)))
             (y (- line (el-buffer-top *el-buffer*)))
             (x (- mark (el-line-bound line nil) left)))
        (if (< mark (el-point))
            (el-js-object "fromRow" y "from" x "toRow" row "to" col)
            (el-js-object "fromRow" row "from" col "toRow" y "to" x))))))

;; The single visible mode line is always recomputed by editor-frame
;; on the next redisplay, so no additional invalidation is necessary.
(def-el "force-mode-line-update" (&optional all) all)

(defun editor-tab-width ()
  ;; GNU Emacs buffer.h sanitize_tab_width.
  (let ((width (editor-variable "tab-width")))
    (if (typep width '(integer 1 1000)) width 8)))

;; The two displays already share tab, control and wide glyph widths.
;; Only explicit Lisp queries need to measure the full line prefix.
(js:define-import editor-cells ("mirimacs" "cells") (:string :i32) :number)
(defun editor-current-column ()
  (values (el-scan-column (el-point))))
(el-primitives ("current-column" () editor-current-column))

(defun editor-indent-from (from target)
  (let* ((width (editor-tab-width))
         (tabs (if (editor-variable "indent-tabs-mode") (- (floor target width) (floor from width)) 0))
         (spaces (if (plusp tabs) (mod target width) (- target from))))
    (when (plusp tabs) (el-insert-char 9 tabs))
    (when (plusp spaces) (el-insert-char 32 spaces))
    target))

(def-el "indent-to" (column &optional minimum)
  (unless (typep column 'fixnum) (el-wrong-type "fixnump" column))
  (when (and minimum (not (typep minimum 'fixnum))) (el-wrong-type "fixnump" minimum))
  (let ((from (editor-current-column)))
    (editor-indent-from from (max column from (+ from (or minimum 0))))))

(defun editor-face-patch (lines first left)
  (let ((text (el-current-text)))
    (when (plusp (length lines))
      (when (gethash (el-intern "mirimacs-highlight-mode") (el-buffer-locals *el-buffer*))
        ;; The keyword pass changes the properties of precisely the lines
        ;; being sent. Avoid queuing the same patch for a second paint.
        (let ((*el-view* nil) (*el-search-cache* (list nil nil nil)))
          (el-funcall (el-intern "mirimacs--highlight-range")
                      (el-line-bound first nil)
                      (el-line-bound (+ first (length lines)) nil))))
      (when (el-text-properties text)
        (let (styles present)
          (loop for line across lines for n from first
                for start = (+ left (el-line-bound n nil))
                do (let (runs)
                     (el-map-face-runs
                      text start (+ start (length line))
                      (lambda (a b face)
                        (when (consp face) (setq face (car face)))
                        (when (and face (symbolp face))
                          (push (el-to-js (- a start)) runs)
                          (push (el-to-js (- b start)) runs)
                          (push (el-to-js (el-symbol-name face)) runs))))
                     (when runs (setq present t))
                     (push (apply #'js:array (nreverse runs)) styles)))
          (when present (apply #'js:array (nreverse styles))))))))

(defun editor-frame (columns rows export)
  (el-set-buffer (editor-window-buffer))
  (multiple-value-bind (lines row col line left top offset count) (el-viewport rows columns)
    (let* ((prompt *editor-prompt*)
           (label (when prompt
                    (if (editor-prompt-search-start prompt)
                        (concatenate 'string (if (editor-prompt-failed prompt) "Failing " "")
                                     (if (editor-prompt-forward prompt) "I-search: " "I-search backward: "))
                        (editor-prompt-label prompt))))
           (name (el-buffer-name *el-buffer*))
           (frame
             (el-js-object
              "lines" (apply #'js:array (map 'list #'el-to-js lines))
              "top" top "offset" offset "count" count
              "tabWidth" (editor-tab-width)
              "row" (if prompt (1+ rows) row)
              "column" (if prompt (+ (length label) (editor-prompt-cursor prompt)) col)
              "region" (editor-region row col left)
              "mode" (format nil "~A  ~A    L~D C~D    (~A)"
                             (if (el-buffer-modified *el-buffer*) "**" "--")
                             name line (+ left col) (editor-variable "mode-name"))
              "echo" (if prompt (concatenate 'string label (editor-prompt-input prompt)) *editor-echo*)
              "quit" *editor-quit*)))
      (when *editor-bell*
        (js:define-data-property frame "bell" (el-to-js t))
        (setq *editor-bell* nil))
      (let ((faces (editor-face-patch lines (+ top offset) left)))
        (when faces (js:define-data-property frame "faces" faces)))
      (when export
        (js:define-data-property frame "name" (el-to-js name))
        (js:define-data-property frame "text" (el-to-js (editor-export-text))))
      frame)))

(defun editor-dispatch (kind value columns rows name home)
  (let ((kind (el-from-js kind)) (value (el-from-js value))
        (columns (el-from-js columns)) (rows (el-from-js rows))
        (name (el-from-js name)) (home (el-from-js home))
        (*el-evaluation-mode* :native) (*editor-dispatching* t))
    (unless (and (every #'stringp (list kind value name home))
                 (integerp columns) (plusp columns) (integerp rows) (plusp rows))
      (el-error "Invalid editor input"))
    (setq *editor-rows* rows *editor-columns* columns)
    (handler-case
        (progn (el-run-finalizers)
               (editor-accept kind value name home)
               (when (editor-variable "deactivate-mark")
                 (editor-set "deactivate-mark" nil)
                 (el-funcall (el-intern "deactivate-mark")))
               ;; One visible text window. The Lisp hook can update its
               ;; buffer just before we take the viewport snapshot.
               (el-set-buffer (editor-window-buffer))
               (let ((hook (editor-variable "pre-redisplay-function")))
                 (when hook (el-funcall hook nil)))
               (editor-frame columns rows (equal kind "export")))
      (error (c)
        (editor-cancel)
        (editor-set "last-command" nil)
        ;; A broken user handler must leave the editor usable. Preserve
        ;; the original condition if a second error occurs while reporting.
        (handler-case
            (let ((handler (editor-variable "command-error-function")))
              (if (and handler (typep c 'elisp-error))
                  (el-funcall handler (el-error-descriptor c) nil (editor-variable "this-command"))
                  (setq *editor-echo* (princ-to-string c))))
          (error () (setq *editor-echo* (princ-to-string c))))
        (editor-frame columns rows nil)))))

(def-el "mirimacs--connect" (target)
  (unless (equal target *editor-target*) (el-error "Expected ~A display" *editor-target*))
  (js:callback #'editor-dispatch :async t))
