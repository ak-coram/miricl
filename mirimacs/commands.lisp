;;;; One text frame and a resumable single-line prompt. Both hosts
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

;; The host waits for input outside Lisp. Lisp commands run with the
;; idle clock stopped. We don't dispatch idle timers yet.
(def-el "current-idle-time" () nil)

;; keyboard.c records real input and the command each sequence invoked
;; in a single history. Grow with input even if the limit was raised.
(defvar *editor-recent-keys* nil)
(defvar *editor-recent-tail* nil)
(defvar *editor-recent-count* 0)
(defvar *editor-lossage-size* 300)
(el-defvar (el-intern "inhibit--record-char") nil)
(el-defvar (el-intern "record-all-keys") nil)

(defun editor-trim-keys ()
  (loop while (> *editor-recent-count* *editor-lossage-size*)
        do (pop *editor-recent-keys*) (decf *editor-recent-count*)))

(defun editor-record-key (event)
  (unless (or (editor-variable "executing-kbd-macro")
              (and (editor-variable "inhibit--record-char")
                   (not (editor-variable "record-all-keys"))))
    (let ((cell (list event)))
      (if *editor-recent-tail*
          (setf (cdr *editor-recent-tail*) cell)
          (setq *editor-recent-keys* cell))
      (setq *editor-recent-tail* cell)
      (incf *editor-recent-count*)
      (editor-trim-keys))))

(def-el "recent-keys" (&optional include-cmds)
  (coerce (if include-cmds *editor-recent-keys*
              (loop for key in *editor-recent-keys*
                    unless (and (consp key) (null (car key))) collect key))
          'vector))

(def-el "clear-this-command-keys" (&optional keep-record)
  (setq *editor-keys* #())
  (unless keep-record
    (setq *editor-recent-keys* nil *editor-recent-tail* nil *editor-recent-count* 0))
  nil)

(def-el "lossage-size" (&optional arg)
  (when arg
    ;; MIN_NUM_RECENT_KEYS and MAX_NUM_RECENT_KEYS in GNU Emacs 31.1.
    (unless (typep arg '(integer 0 *)) (el-signal "user-error" (list "Value must be a positive integer")))
    (when (< arg 100) (el-signal "user-error" (list "Value must be >= 100")))
    (when (> arg (floor #x7fffffff 64))
      (el-signal "user-error" (list "Value must be <= 33554431")))
    (setq *editor-lossage-size* arg)
    (editor-trim-keys))
  *editor-lossage-size*)

;; The bindings in minibuffer.el must be dynamic even when completing
;; directly in a buffer, outside a minibuffer prompt.
(dolist (name '("minibuffer-completion-table" "minibuffer-completion-predicate"
                "minibuffer-completing-file-name" "minibuffer-allow-text-properties"))
  (el-defvar (el-intern name) nil))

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
    (el-funcall
     (el-intern "message") "%s"
     (concatenate 'string (or context "")
                  (if (and (member label '("error" "user-error") :test #'equal)
                           (stringp (second data)))
                      (second data)
                      (format nil "~A~@[ ~A~]" label (when (cdr data) (print-elisp (cdr data))))))))
  nil)

(defstruct editor-prompt label callback complete (input "") (cursor 0)
  search-start search-origin forward failed)

(defun editor-prompt (label callback &optional complete)
  (unless (stringp label) (el-wrong-type "stringp" label))
  (setq *editor-prompt* (make-editor-prompt :label label :callback callback :complete complete))
  nil)

(defun editor-hide-completions ()
  (when (and *editor-prompt* (editor-variable "mirimacs--completion-window"))
    (el-funcall (el-intern "mirimacs--hide-completions"))))

(defun editor-cancel ()
  (editor-hide-completions)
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

(defun editor-unsaved-p (buffer)
  ;; Appending to the read-only message log marks it modified.
  (and (el-buffer-modified buffer)
       (or (el-buffer-file buffer)
           (not (eq (gethash (el-intern "major-mode") (el-buffer-locals buffer))
                    (el-intern "messages-buffer-mode"))))))

(def-el "mirimacs--quit" ()
  (if (some #'editor-unsaved-p *el-buffers*)
      (editor-confirm "Discard unsaved changes and quit? (yes or no) "
                      (lambda () (setq *editor-quit* t)))
      (setq *editor-quit* t)))

(def-el "mirimacs--prompt" (label callback &optional complete)
  (editor-prompt label (el-function callback) complete))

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
  (editor-hide-completions)
  (let* ((input (editor-prompt-input prompt)) (cursor (editor-prompt-cursor prompt))
         (searching (editor-prompt-search-start prompt)))
    (flet ((replace-text (a b text)
             (setf (editor-prompt-input prompt)
                   (concatenate 'string (subseq input 0 a) text (subseq input b))
                   (editor-prompt-cursor prompt) (+ a (length text)))
             (when searching (editor-search prompt))))
      (cond ((or paste (= 1 (length key))) (replace-text cursor cursor key))
            ((and (editor-prompt-complete prompt)
                  (member key '("TAB" "M-TAB" "C-M-i") :test #'equal))
             (let ((result (el-funcall (editor-prompt-complete prompt) (subseq input 0 cursor))))
               (when (stringp result) (replace-text 0 cursor result))))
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
         (spec (second (or primitive form))) (arg (editor-variable "current-prefix-arg"))
         (event-index 0))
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
             (accept (type text next)
               (setq record t)
               (cond ((char= type #\x)
                      (multiple-value-bind (datum pos eof) (read-elisp text)
                        (when (or eof (/= (el-skip-space text pos (length text)) (length text)))
                          (el-error "Expected one expression"))
                        (funcall next datum)))
                     ((char= type #\b)
                      (let ((buffer (el-live-buffer (if (equal text "") *el-buffer* text))))
                        (if (and (eq command (el-intern "kill-buffer")) (editor-unsaved-p buffer))
                            (editor-confirm "Discard unsaved changes? (yes or no) "
                                            (lambda () (funcall next buffer)))
                            (funcall next (el-buffer-name buffer)))))
                     ((and (char= type #\B) (equal text "")) (funcall next (el-buffer-name (el-other-buffer))))
                     ((and (char= type #\F) (equal text "")) (el-error "File name required"))
                     (t (funcall next text))))
             (arguments (start args)
               (if (>= start (length spec)) (invoke (nreverse args))
                   (let ((kind (char spec start))
                         (end (or (position #\Newline spec :start start) (length spec))))
                     (flet ((more (value) (arguments (1+ end) (cons value args))))
                       (case kind
                         (#\i (more nil))
                         (#\e
                          (let* ((events (or keys *editor-keys*))
                                 (index (position-if #'consp events :start event-index)))
                            (unless index (el-error "Command requires a non-keyboard event"))
                            (setq event-index (1+ index))
                            (more (aref events index))))
                         (#\p (more (editor-prefix-number arg)))
                         (#\P (more arg))
                         (#\d (more (el-point)))
                         (#\m (more (el-mark-position)))
                         (#\r (arguments (1+ end)
                                         (list* (max (el-mark-position) (el-point))
                                                (min (el-mark-position) (el-point)) args)))
                         ((#\F #\B #\b #\s #\x)
                          (editor-prompt (subseq spec (1+ start) end)
                                         (lambda (text) (accept kind text #'more))
                                         (case kind
                                           (#\F (el-intern "mirimacs--complete-file"))
                                           ((#\B #\b) (el-intern "mirimacs--complete-buffer"))
                                           (#\x (el-intern "mirimacs--complete-expression")))))
                         (otherwise (el-error "Unsupported interactive spec ~A" spec))))))))
      (cond ((and primitive (eq command (el-intern "save-buffer")) (not (el-buffer-file *el-buffer*)))
             (editor-prompt "File to save in: "
                            (lambda (path)
                              (editor-save path)
                              (el-funcall (el-intern "mirimacs--save-message")))
                            (el-intern "mirimacs--complete-file")))
            ((not (stringp spec)) (invoke (and spec (eval-form spec t))))
            (t (let ((start (or (position-if-not (lambda (x) (find x "*^@")) spec) (length spec))))
                 (when (find #\* spec :end start) (el-check-writable))
                 (arguments start nil)))))))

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
(el-defvar (el-intern "message-log-max") 1000)
(el-defvar (el-intern "messages-buffer-name") "*Messages*")
(def-el "current-message" ()
  (when (plusp (length *editor-echo*)) *editor-echo*))
(def-el "message" (string &rest args)
  (let ((message (when string (apply #'el-format string args))))
    ;; Start the log with the editor session, after building the image.
    (when (and (plusp (length message)) (editor-variable "message-log-max")
               (editor-variable "before-init-time"))
      (el-funcall (el-intern "mirimacs--log-message") message))
    (unless (editor-variable "inhibit-message")
      (setq *editor-echo* (or message ""))
      (miricl:target-case
        (:node (when (and message (editor-variable "noninteractive")
                          (editor-variable "mirimacs--batch-output"))
                 (js:invoke (js:global "console") "error" (js:to-js "%s") (js:to-js message))))
        (:browser nil)))
    message))

(defun editor-scroll (arg direction)
  (let* ((amount (if arg (editor-prefix-number arg) (max 1 (- (editor-body-height (editor-window)) 2))))
         (n (* direction amount)))
    (setf (el-buffer-top *el-buffer*) (max 0 (+ (el-buffer-top *el-buffer*) n)))
    (el-vertical-motion n)))
(def-el "scroll-up-command" (&optional arg) (editor-scroll arg 1))
(def-el "scroll-down-command" (&optional arg) (editor-scroll arg -1))

(defun editor-wheel (amount)
  ;; Preserve point until it would leave the window.
  (let* ((last (el-last-line (el-current-text)))
         (height (editor-body-height (editor-window)))
         (top (max 0 (min (+ (el-buffer-top *el-buffer*) amount) (- (1+ last) height))))
         (line (el-current-line))
         (target (max top (min line (+ top height -1)))))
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
  (when (consp event) (editor-record-key event))
  (editor-record-key (cons nil command))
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
  (let ((event (editor-event key)))
    (editor-record-key event)
    (editor-handle-key event key)))

(defun editor-handle-key (event key)
  (when (equal key "C-g") (editor-cancel))
  (if *editor-prompt*
      (editor-prompt-key *editor-prompt* key)
      (let* ((map (editor-variable "key-translation-map"))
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

(defun editor-mouse-position (coordinates)
  (let* ((separator (or (position #\, coordinates) (el-error "Missing column")))
         (edge (position #\, coordinates :start (1+ separator)))
         (row (parse-integer coordinates :end separator))
         (column (parse-integer coordinates :start (1+ separator) :end edge))
         (x (if edge (parse-integer coordinates :start (1+ edge)) 0))
         (win (find-if (lambda (w) (and (= x (el-window-x w))
                                         (<= 0 (- row (el-window-y w)) (1- (editor-body-height w)))))
                       (editor-leaves))))
    (unless (and win (<= 0 column))
      (el-error "Outside the viewport"))
    (el-with-thread-buffer ((editor-window-buffer win))
      (let* ((y (- row (el-window-y win)))
             (top (el-line-index (el-current-text) (1- (editor-window-start win))))
             (line (+ top y))
             (pos (min (el-line-bound line t)
                       (+ (el-line-bound line nil) (el-window-left win) column)))
             (xy (cons column y)))
        (list win pos xy (get-internal-real-time) nil pos xy nil '(0 . 0) '(1 . 1))))))

(defun editor-mouse (kind coordinates)
  ;; The browser supplies character offsets in the displayed logical
  ;; lines. Resolve buffer positions here, including an inactive window's
  ;; own start. Only the completed gesture runs a mouse command.
  (let* ((split (position #\; coordinates))
         (start (editor-mouse-position (subseq coordinates 0 split)))
         (end (when split (editor-mouse-position (subseq coordinates (1+ split)))))
         (win (car start)))
    (unless (if (equal kind "point") (null end) (eq win (car end)))
      (el-error "Invalid mouse gesture"))
    (editor-cancel)
    ;; Dismissing a prompt may also have removed its completions window.
    (unless (editor-live-window-p win) (return-from editor-mouse nil))
    (setq *editor-echo* "")
    (if (equal kind "mouse-movement")
        (progn
          (unless (eq win (editor-window)) (editor-select-window win))
          (el-set-mark (second start))
          (el-goto (second end)))
        (let* ((type (el-intern (if end "drag-mouse-1" "mouse-1")))
               (event (list type start (or end 1))))
          (multiple-value-bind (command original)
              (el-with-thread-buffer ((editor-window-buffer win))
                (el-key-binding (vector type)))
            (unless command (el-error "Unbound mouse event ~A" (el-symbol-name type)))
            (el-funcall (el-intern "deactivate-mark"))
            (editor-set "last-input-event" event)
            (setq *editor-keys* (vector event))
            (editor-command command original event))))))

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
        ((member kind '("point" "mouse-movement" "drag-mouse-1") :test #'equal)
         (editor-mouse kind value))
        ((equal kind "echo-area")
         (unless *editor-prompt*
           (let* ((type (el-intern "mouse-1"))
                  (binding (el-lookup-events (editor-variable "minibuffer-inactive-mode-map")
                                             (list type)))
                  (event (list type (list (el-frame-minibuffer *editor-frame*) 1
                                          '(0 . 0) (get-internal-real-time)) 1)))
             (when binding
               (editor-cancel)
               (setq *editor-keys* (vector event) *editor-echo* "")
               (editor-set "last-input-event" event)
               (editor-command binding binding event)))))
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
         (el-funcall (el-intern "global-font-lock-mode") 1)
         (when (equal (el-buffer-name *el-buffer*) "*scratch*")
           (el-funcall (editor-variable "initial-major-mode")))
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

;; Each visible mode line is always recomputed by editor-frame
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

(defun editor-foreground (face cache)
  ;; Resolve each distinct face at most once per patch, in priority order.
  (when (consp face) (el-list-length face))
  (loop for name in (if (consp face) face (list face))
        thereis (and name (symbolp name)
                     (multiple-value-bind (color known) (gethash name cache)
                       (if known color
                           (setf (gethash name cache)
                                 (el-funcall (el-intern "mirimacs--display-foreground") name)))))))

(defun editor-face-patch (lines first left)
  (let ((text (el-current-text)))
    (when (plusp (length lines))
      (when (el-text-properties text)
        (let ((cache (make-hash-table :test 'eq)) styles present)
          (loop for line across lines for n from first
                for start = (+ left (el-line-bound n nil))
                do (let (runs)
                     (el-map-face-runs
                      text start (+ start (length line))
                      (lambda (a b face)
                        (let ((color (editor-foreground face cache)))
                          (when color
                            (push (el-to-js (- a start)) runs)
                            (push (el-to-js (- b start)) runs)
                            (push (el-to-js color) runs)))))
                     (when runs (setq present t))
                     (push (apply #'js:array (nreverse runs)) styles)))
          (when present (apply #'js:array (nreverse styles))))))))

(defun editor-fontify (start end)
  (when (and (< start end) (editor-variable "font-lock-mode"))
    (let ((*el-search-cache* (list nil nil nil)))
      (el-funcall (el-intern "mirimacs--fontify") start end))))

(defun editor-window-frame (win active export prepare)
  (multiple-value-bind (lines row col line left top offset count)
      (el-viewport (editor-body-height win) (editor-body-width win) prepare)
    (setf (el-window-left win) left)
    (editor-window-start win t)
    (let* ((prompt (and active *editor-prompt*))
           (label (when prompt
                    (if (editor-prompt-search-start prompt)
                        (concatenate 'string (if (editor-prompt-failed prompt) "Failing " "")
                                     (if (editor-prompt-forward prompt) "I-search: " "I-search backward: "))
                        (editor-prompt-label prompt))))
           (name (el-buffer-name *el-buffer*))
           (mode (editor-variable "mode-name"))
           (frame
             (el-js-object
              "lines" (apply #'js:array (map 'list #'el-to-js lines))
              "top" top "offset" offset "count" count
              "tabWidth" (editor-tab-width)
              "row" (if prompt (el-window-height win) row)
              "column" (if prompt (+ (length label) (editor-prompt-cursor prompt)) col)
              "region" (and active (editor-region row col left))
              "mode" (format nil "~A  ~A    L~D C~D    (~A)"
                             (if (el-buffer-modified *el-buffer*) "**" "--")
                             name line (+ left col) (if (consp mode) (car mode) mode))
              "echo" (if prompt (concatenate 'string label (editor-prompt-input prompt)) *editor-echo*)
              "quit" *editor-quit*)))
      (when (el-window-parent win)
        (js:define-data-property frame "x" (el-to-js (el-window-x win)))
        (js:define-data-property frame "y" (el-to-js (el-window-y win)))
        (js:define-data-property frame "width" (el-to-js (el-window-width win)))
        (js:define-data-property frame "height" (el-to-js (el-window-height win))))
      (when (and active *editor-bell*)
        (js:define-data-property frame "bell" (el-to-js t))
        (setq *editor-bell* nil))
      (let ((faces (editor-face-patch lines (+ top offset) left)))
        (when faces (js:define-data-property frame "faces" faces)))
      (when export
        (js:define-data-property frame "name" (el-to-js name))
        (js:define-data-property frame "text" (el-to-js (editor-export-text))))
      frame)))

(defun editor-inactive-frame (win prepare)
  ;; A buffer can appear more than once. Temporarily use this window's
  ;; point and start without selecting it or changing buffer history.
  (let* ((buffer (editor-window-buffer win)) (point (el-buffer-point buffer))
         (top (el-buffer-top buffer)) (goal (el-buffer-goal buffer))
         (*el-view* nil))
    (el-with-thread-buffer (buffer)
      (unwind-protect
           (progn (el-goto (editor-window-point win))
                  (editor-restore-top win)
                  (editor-window-frame win nil nil prepare))
        (setf (el-buffer-point buffer) point (el-buffer-top buffer) top
              (el-buffer-goal buffer) goal)))))

(defun editor-frame (export &optional prepare)
  (el-set-buffer (editor-window-buffer))
  (let* ((selected (editor-window))
         (frame (editor-window-frame selected t export prepare)))
    (when (el-window-parent selected)
      (js:define-data-property
       frame "windows" (apply #'js:array
                              (loop for win in (editor-leaves) unless (eq win selected)
                                    collect (editor-inactive-frame win prepare)))))
    frame))

(defun editor-dispatch (kind value columns rows name home)
  (let ((kind (el-from-js kind)) (value (el-from-js value))
        (columns (el-from-js columns)) (rows (el-from-js rows))
        (name (el-from-js name)) (home (el-from-js home))
        (*el-evaluation-mode* :native) (*editor-dispatching* t))
    (unless (and (every #'stringp (list kind value name home))
                 (integerp columns) (plusp columns) (integerp rows) (plusp rows))
      (el-error "Invalid editor input"))
    (editor-resize-frame columns rows)
    (handler-case
        (progn (el-run-finalizers)
               (editor-accept kind value name home)
               (when (editor-variable "deactivate-mark")
                 (editor-set "deactivate-mark" nil)
                 (el-funcall (el-intern "deactivate-mark")))
               ;; Run the frame hook before taking any window snapshots.
               (el-set-buffer (editor-window-buffer))
               (let ((hook (editor-variable "pre-redisplay-function")))
                 (when hook (el-funcall hook nil)))
               (editor-frame (equal kind "export") #'editor-fontify))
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
        (editor-frame nil)))))

(def-el "mirimacs--connect" (target &optional root)
  (unless (equal target *editor-target*) (el-error "Expected ~A display" *editor-target*))
  (setq *editor-windows-root*
        (when root
          (unless (and (stringp root) (plusp (length root))
                       (find (char root (1- (length root))) "/\\"))
            (el-error "Invalid Windows root"))
          (substitute #\/ #\\ root)))
  (js:callback #'editor-dispatch :async t))
