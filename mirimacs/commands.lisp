;;;; One text frame and a resumable minibuffer. Both hosts
;;;; deliver the same event stream. No terminal reads in the command loop.
(in-package #:miriel)

(defvar *editor-commands* (make-hash-table :test 'eq))
(defvar *editor-display-commands* nil)
(defvar *editor-dispatching* nil)
(defvar *editor-keys* #())
(defvar *editor-special-keys* nil)
(defvar *editor-single-start* 0)
(defvar *editor-raw-keys* #())
(defvar *editor-key-names* (make-hash-table :test 'equal))
(defvar *editor-prefix* "")
(defvar *editor-echoing-keys* nil)
(defvar *editor-echo* "")
(defvar *editor-prompt* nil)
(defvar *editor-quit* nil)

(def-el "minibuffer-depth" () *editor-minibuffer-depth*)

(el-defvar (el-intern "use-short-answers") nil)
(el-defvar (el-intern "yes-or-no-prompt") "(yes or no) ")
(def-el "yes-or-no-p" (prompt)
  "Ask for yes or no, or a single key when use-short-answers is non-nil."
  (unless (el-string-p prompt) (el-wrong-type "stringp" prompt))
  (if (editor-variable "use-short-answers")
      (el-funcall (el-intern "y-or-n-p") prompt)
      (let* ((last (and (plusp (length prompt)) (el-string-code prompt (1- (length prompt)))))
             ;; fns.c tests Unicode space separators, which exclude TAB.
             (pad (if (and last (or (= last 9) (not (el-skip-blank-p last)))) " " ""))
             (question (el-concat prompt pad (editor-variable "yes-or-no-prompt"))))
        (progv (list (el-intern "enable-recursive-minibuffers") (el-intern "real-this-command"))
               (list t (editor-variable "real-this-command"))
          (loop for input = (el-funcall (el-intern "read-from-minibuffer")
                                       question nil nil nil (el-intern "yes-or-no-p-history"))
                for answer = (el-funcall (el-intern "downcase") input) do
                  (cond ((el-string-equal answer "yes") (return t))
                        ((el-string-equal answer "no") (return nil)))
                  (el-funcall (el-intern "ding"))
                  (el-funcall (el-intern "discard-input"))
                  (el-funcall (el-intern "message") "Please answer yes or no.")
                  (el-funcall (el-intern "sleep-for") 2))))))

;; minibuf.c saves the invoking command's keys across the recursive edit.
(def-el "read-from-minibuffer" (prompt &optional initial keymap read hist default inherit)
  (let ((*editor-keys* #()) (*editor-raw-keys* #()) (*editor-single-start* 0))
    (el-funcall (el-intern "mirimacs--read-from-minibuffer")
                prompt initial keymap read hist default inherit)))

(def-el "completing-read" (prompt collection &optional predicate require-match initial hist default inherit)
  (el-funcall (el-value (el-intern "completing-read-function"))
              prompt collection predicate require-match initial hist default inherit))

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

;; Like the two cursors in macros.c, keep tentative events separate
;; from the completed commands. A prefix belongs to the next command,
;; and the keystrokes that end the definition never enter the macro.
(defvar *editor-macro-events* nil)
(defvar *editor-macro-committed* nil)
(defvar *editor-special-events* nil)
(defvar *editor-special-tail* nil)

(defun editor-store-macro-event (event)
  (when (editor-variable "defining-kbd-macro")
    (push event *editor-macro-events*))
  nil)

(defun editor-end-recording ()
  (editor-set "defining-kbd-macro" nil)
  (editor-set "last-kbd-macro" (coerce (nreverse *editor-macro-committed*) 'vector))
  (setq *editor-macro-events* nil *editor-macro-committed* nil))

(defun editor-discard-input ()
  (when (editor-variable "defining-kbd-macro") (editor-end-recording))
  (miricl-threads:without-interrupts
    (setq *editor-special-events* nil *editor-special-tail* nil))
  (editor-set "unread-command-events" nil))

(el-defvar (el-intern "num-input-keys") 0)
(el-defvar (el-intern "num-nonmacro-input-events") 0)

(defun editor-count-input (name)
  (let* ((symbol (el-intern name)) (count (el-value symbol)))
    (unless (integerp count) (el-wrong-type "integerp" count))
    (el-set symbol (1+ count) nil)))

(defun editor-record-key (event)
  (unless (or (editor-variable "executing-kbd-macro")
              (and (editor-variable "inhibit--record-char")
                   (not (editor-variable "record-all-keys"))))
    ;; Command markers are recorded separately from input events.
    (unless (and (consp event) (null (car event)))
      (editor-count-input "num-nonmacro-input-events")
      (unless (and (consp event) (or (eq (car event) (el-intern "mouse-movement"))
                                     (eq (car event) (el-intern "help-echo"))))
        (editor-store-macro-event event)))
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
  (setq *editor-keys* #() *editor-raw-keys* #() *editor-single-start* 0)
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
     '("use-region-p" "use-region-beginning" "use-region-end" "region-active-p" "activate-mark" "activate-mark-hook"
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
  (unless (el-funcall (el-intern "error-has-type-p") data (el-intern "minibuffer-quit"))
    (editor-discard-input))
  (let ((label (el-symbol-name (el-check-symbol (car data)))))
    (el-funcall
     (el-intern "message") "%s"
     (el-concat (or context "")
                (cond ((and (member label '("error" "user-error") :test #'equal)
                            (el-string-p (second data)))
                       (second data))
                      ((el-condition-p (car data) (el-intern "quit")) (el-error-message-string data))
                      (t (format nil "~A~@[ ~A~]" label (when (cdr data) (print-elisp (cdr data)))))))))
  nil)

(defstruct editor-prompt label (input "") (cursor 0))

(defun editor-set-prompt (prompt depth)
  ;; Keep the minibuffer window and depth in sync while awaiting input.
  (let ((window (el-frame-minibuffer *editor-frame*))
        (buffer (editor-minibuffer depth)))
    (setf *editor-prompt* prompt *editor-minibuffer-depth* depth
          (el-window-contents window) buffer)
    (editor-remember-point window)))

(def-el "mirimacs--read-in-minibuffer" (prompt text pos map default inherit)
  ;; The host takes its display snapshot on another thread. Publish the
  ;; innermost prompt there too, and restore it even after a throw or quit.
  ;; Save the window layout before switching the shared minibuffer window
  ;; so a nested read restores the outer buffer and its exact dimensions.
  (let ((saved *editor-prompt*) (depth *editor-minibuffer-depth*)
        (windows (when (editor-variable "read-minibuffer-restore-windows")
                   (el-funcall (el-intern "current-window-configuration")))))
    (unwind-protect
         (progn
           (editor-set-prompt (make-editor-prompt :label (el-display-string prompt)) (1+ depth))
           (el-funcall (el-intern "mirimacs--edit-minibuffer") prompt text pos map default inherit))
      (editor-set-prompt saved depth)
      (cond (windows (el-funcall (el-intern "set-window-configuration") windows))
            ;; Even without a saved configuration an empty minibuffer
            ;; shrinks on leaving the last read, unless manually sized.
            ((and (zerop depth) (> (el-window-height (el-frame-minibuffer *editor-frame*)) 1)
                  (editor-variable "resize-mini-windows"))
             (editor-arrange-frame nil 1))))))

;; Only the display snapshot lives here. The minibuffer holds the actual
;; text, properties and point while the command awaits another event.
(def-el "mirimacs--minibuffer-view" (label text position)
  (unless *editor-prompt* (editor-set-prompt (make-editor-prompt) 1))
  (setf (editor-prompt-label *editor-prompt*) (el-check-string label)
        (editor-prompt-input *editor-prompt*) (el-check-string text)
        (editor-prompt-cursor *editor-prompt*) position)
  nil)

(defun editor-cancel ()
  (when *editor-prompt* (editor-set-prompt nil 0))
  (setq *editor-keys* #() *editor-raw-keys* #() *editor-single-start* 0 *editor-prefix* "")
  (editor-set "prefix-arg" nil))

(defun editor-confirm (message)
  ;; Display confirmations also accept a single y followed by RET.
  (let ((answer (el-funcall (el-intern "read-string") message nil (el-intern "yes-or-no-p-history"))))
    (cond ((member (el-string answer) '("y" "yes") :test #'string-equal) t)
          (t (setq *editor-echo* "Canceled") nil))))

(defun editor-unsaved-p (buffer)
  ;; The log and the read-only completion list change as the editor
  ;; generates output. Clearing reusable buffers also marks them modified.
  (cond ((not (el-buffer-modified buffer)) nil)
        ((el-buffer-file buffer) t)
        ((let* ((locals (el-buffer-locals buffer))
                (mode (gethash (el-intern "major-mode") locals)))
           (or (eq mode (el-intern "messages-buffer-mode"))
               (and (eq mode (el-intern "completion-list-mode"))
                    (gethash (el-intern "buffer-read-only") locals)))) nil)
        ((plusp (el-text-size (el-buffer-text buffer))) t)
        ((member buffer *editor-minibuffers*) nil)
        (t (let ((pool (el-intern "work-buffer--list")))
             (not (and (el-default-boundp pool)
                       (el-search-list buffer (el-value pool) :eq nil)))))))

(def-el "mirimacs--quit" ()
  (when (or (not (some #'editor-unsaved-p *el-buffers*))
            (editor-confirm "Discard unsaved changes and quit? (yes or no) "))
    (setq *editor-quit* t)))

;; Use the resolved function as the key. Redefining a primitive in Elisp
;; must replace its interactive spec, including through aliases.
(defun editor-register-commands ()
  (dolist (group `(("p" "self-insert-command" "delete-char" "delete-backward-char"
                    "backward-delete-char-untabify"
                    "capitalize-word" "upcase-word" "downcase-word"
                    "insert-tab" "end-kbd-macro" "call-last-kbd-macro")
                   ("^p" "forward-char" "backward-char" "forward-word" "forward-line"
                    "move-beginning-of-line" "move-end-of-line" "beginning-of-line" "end-of-line")
                   (,(format nil "^p~%p") "next-line" "previous-line")
                   ("P" "set-mark-command" "recenter" "move-to-window-line" "eval-last-sexp" "start-kbd-macro")
                   ("^P" "scroll-up" "scroll-down")
                   (,(format nil "^P~%p") "scroll-left" "scroll-right")
                   (,(read-elisp "(set-frame-property--interactive \"Frame width: \" (frame-width))")
                    "set-frame-width")
                   (,(read-elisp "(set-frame-property--interactive \"Frame height: \" (frame-height))")
                    "set-frame-height")
                   ("" "undo" "newline" "yank" "beginning-of-buffer" "end-of-buffer" "eval-buffer"
                    "widen" "do-auto-save" "redraw-display")
                   ("r" "kill-region" "kill-ring-save" "copy-region-as-kill" "delete-region" "eval-region"
                    "narrow-to-region" "base64-encode-region" "base64url-encode-region" "base64-decode-region")
                   ("MSearch: " "search-forward")
                   ("MSearch backward: " "search-backward")
                   ("sRE search: " "re-search-forward")
                   ("sRE search backward: " "re-search-backward")
                   ("sPosix search: " "posix-search-forward")
                   ("sPosix search backward: " "posix-search-backward")
                   (,(read-elisp "(if (< (length mark-ring) 2)
                                       (error \"Other region must be marked before transposing two regions\")
                                     (let* ((n (if current-prefix-arg
                                                   (prefix-numeric-value current-prefix-arg) 0))
                                            (len (length mark-ring)))
                                       (list (point) (mark) (elt mark-ring (mod n len))
                                             (elt mark-ring (mod (1+ n) len)))))")
                    "transpose-regions")
                   (,(read-elisp "(list (region-beginning) (region-end) (region-noncontiguous-p))")
                    "upcase-region" "downcase-region" "capitalize-region" "upcase-initials-region")
                   (,(read-elisp "(list (read-char-by-name \"Insert character (Unicode name or hex): \")
                                        (prefix-numeric-value current-prefix-arg) t)")
                    "insert-char")
                   (,(read-elisp "(list (read-string \"Rename buffer (to new name): \"
                                                     nil 'buffer-name-history (buffer-name))
                                        current-prefix-arg)")
                    "rename-buffer")
                   ("FFind file: " "find-file") ("FWrite file: " "write-file")
                   (,(format nil "r~%zCoding system: ") "encode-coding-region" "decode-coding-region")
                   (,(format nil "r~%FWrite region to file: ~%i~%i~%i~%p") "write-region")
                   (,(format nil "fRename file: ~%GRename %s to file: ~%p") "rename-file")
                   (,(format nil "fCopy file: ~%GCopy %s to file: ~%p~%P") "copy-file")
                   (,(format nil "fAdd name to file: ~%GName to add to %s: ~%p") "add-name-to-file")
                   (,(format nil "FMake symbolic link to file: ~%GMake symbolic link to file %s: ~%p") "make-symbolic-link")
                   (,(read-elisp "(let ((file (read-file-name \"File: \")))
                                   (list file (read-file-modes nil file)))")
                    "set-file-modes")
                   ("BSwitch to buffer: " "switch-to-buffer") ("bKill buffer: " "kill-buffer")
                   ("P" "save-buffer")))
    ;; These readers have no lexical environment. Compile once per group
    ;; while building the image, without reading any command arguments yet.
    (let* ((spec (car group))
           (entry (unless (el-string-p spec)
                    (let ((*el-lexical* nil) (*el-local-specials* nil) (*el-eval-bindings* nil))
                      (el-load-code (el-hir-payload nil (lambda () (el-lower spec nil)) nil))))))
      (dolist (name (cdr group))
        (let ((fn (el-function (el-intern name))))
          (setf (gethash fn *editor-commands*)
                (list :interactive (list (el-intern "interactive") spec)
                      :interactive-spec (and entry spec) :interactive-entry entry)))))))

(defun editor-interactive-form (command &optional modes primitive (fn (el-indirect command)))
  (when fn
    (let ((property (if modes (el-intern-literal "command-modes")
                        (el-intern-literal "interactive-form"))))
      (or (loop for sym = command then (el-symbol-function sym)
                while (and sym (symbolp sym)) thereis (el-get sym property))
          ;; A resumable prompt can supply arguments to an upstream command.
          ;; An explicit interactive-form property still takes precedence.
          (getf primitive :interactive)
          (if (el-autoload-p fn)
              ;; Completion can inspect mode restrictions without loading
              ;; the library that supplies the interactive arguments.
              (progn
                (el-list-length fn)
                (if modes (and (consp (fourth fn)) (fourth fn))
                    (when (symbolp command)
                      (el-load-autoload command fn)
                      (editor-interactive-form command))))
              (let* ((info (and (functionp fn) (el-callable-info fn)))
                     (declared (getf info :interactive))
                     (tag (getf info :doc))
                     (reader (if declared info (gethash fn *editor-commands*)))
                     (form (or declared (getf reader :interactive)
                               (when (el-guest-form-p fn "lambda")
                                 (el-list-length fn)
                                 (find-if (lambda (x) (el-guest-form-p x "interactive")) (cddr fn))))))
                (when (and *el-interactive-readers* (not modes) (getf reader :interactive-entry)
                           (eq (second form) (getf reader :interactive-spec)))
                  (push reader (car *el-interactive-readers*)))
                (cond (modes (cddr form))
                      ((or declared (cddr form)) (list (car form) (second form)))
                      (form)
                      ;; OClosure types store their tag in the documentation slot.
                      ;; Advice computes its spec from the current wrapped command.
                      ((and tag (symbolp tag) (el-symbol-function (el-intern "oclosure-interactive-form")))
                       (let ((*el-interactive-readers* (or *el-interactive-readers* (list nil))))
                         (el-funcall (el-intern "oclosure-interactive-form") fn))))))))))

(def-el "command-modes" (command) (editor-interactive-form command t))

;; Like EL-CACHED-SYMBOL, refresh after UNINTERN or obarray replacement.
;; Speculative tests must leave missing names for ordinary dispatch to intern.
(defun editor-command-symbol (name slot)
  (let ((symbol (car slot)))
    (if (and symbol (eq (symbol-package symbol) *el-standard-obarray*))
        symbol
        (setf (car slot) (find-symbol name *el-standard-obarray*)))))

(defun editor-interactive-form-key ()
  (editor-command-symbol "interactive-form" (load-time-value (list nil))))

(defun editor-command-property (symbol)
  (when (and (symbolp symbol) (or *el-plist-overrides* (gethash symbol *el-plists*)))
    (let ((key (editor-interactive-form-key)))
      (if key (not (null (el-get symbol key))) :unknown))))

(defun editor-direct-command-p (command fn speculative)
  (when *el-interactive-readers* (return-from editor-direct-command-p :unknown))
  ;; Read the first occurrence of each key in the runtime's private
  ;; metadata in one pass. An OClosure may compute its spec by calling Lisp.
  (let (declared tag seen-doc)
    (loop for tail on (el-callable-info fn) by #'cddr do
      (case (car tail)
        (:doc (unless seen-doc (setq tag (cadr tail) seen-doc t)))
        (:interactive
         (setq declared (cadr tail))
         (unless (or declared seen-doc) (setq tag (getf (cddr tail) :doc)))
         (return))))
    (cond ((and (consp declared) (listp (cdr declared))) t)
          ((or declared (and tag (symbolp tag))) :unknown)
          (t
           (let ((primitive (gethash fn *editor-commands*)))
             (cond ((not primitive) (editor-command-property command))
                   ;; A primitive's form can be exposed and modified.
                   ;; Only a guarded probe can skip the property lookup.
                   ((and speculative (editor-interactive-form-key)
                         (let ((form (getf primitive :interactive)))
                           (and (consp form) (listp (cdr form))))) t)
                   (t :unknown)))))))

(defun editor-indirect-command-test (symbol fn)
  (let (inherited)
    ;; Resolve bare aliases only. Properties along the chain never make
    ;; a void target or a noninteractive autoload into a command.
    (when (symbolp fn)
      (unless (and (not *el-interactive-readers*) (editor-interactive-form-key))
        (return-from editor-indirect-command-test :unknown))
      (let ((slow symbol) (advance nil))
        (loop while (and fn (symbolp fn)) do
          (let ((home (symbol-package fn)))
            (unless (or (eq fn t) (null home) (eq home *el-standard-obarray*))
              (return-from editor-indirect-command-test :unknown)))
          (unless inherited (setq inherited (editor-command-property symbol)))
          (setq symbol fn fn (gethash fn *el-functions*))
          (when advance
            (setq slow (gethash slow *el-functions*))
            (when (eq slow symbol) (return-from editor-indirect-command-test :unknown)))
          (setq advance (not advance)))))
    (cond
      ((not fn) nil)
      ((vectorp fn) t)
      ((functionp fn) (or inherited (editor-direct-command-p symbol fn t)))
      ((consp fn)
       (let ((head (car fn))
             (autoload (editor-command-symbol "autoload" (load-time-value (list nil)))))
         (cond
           ((not autoload) :unknown)
           ((eq head autoload)
            ;; Validate each link before reading the live fourth field.
            (let* ((file (cdr fn)) (doc (and (consp file) (cdr file)))
                   (spec (and (consp doc) (cdr doc))) (type (and (consp spec) (cdr spec))))
              (if (and (consp type) (null (cdr type))) (not (null (car spec))) :unknown)))
           ;; A macro's expander and a keymap's bindings do not confer
           ;; command status. Positioned heads and raw lambdas need Lisp.
           ((and (symbolp head)
                 (let ((key (editor-command-symbol "lambda" (load-time-value (list nil)))))
                   (and key (not (eq head key))))
                 (editor-interactive-form-key))
            (or inherited (editor-command-property symbol)))
           (t :unknown))))
      ((and (el-special-form-p fn) (editor-interactive-form-key))
       (or inherited (editor-command-property symbol)))
      (t :unknown))))

(defun editor-command-test (symbol)
  (let ((fn (gethash symbol *el-functions*)))
    (cond ((not fn) nil)
          ((functionp fn) (editor-direct-command-p symbol fn t))
          (t (editor-indirect-command-test symbol fn)))))

(defun editor-command-p (command &optional interactive)
  ;; M-x tests every symbol. Inspect the first cell before chasing aliases
  ;; so that an unbound name needs only the live function lookup.
  (let* ((cell (if (and command (symbolp command))
                   (gethash (el-check-symbol-package command) *el-functions*)
                   command))
         (fn (if (or (null cell) (functionp cell)) cell (el-indirect cell))))
    (cond ((null fn) nil)
          ;; Check the live declaration without loading its library.
          ((and (consp fn) (el-eq (car fn) (el-intern-literal "autoload")))
           (el-list-length fn) (not (null (fourth fn))))
          ((vectorp fn) (not interactive))
          ;; A direct definition needs no copy of its interactive form.
          ;; Keep the full lookup for computed specs and reader collection.
          ((functionp cell)
           (let ((answer (editor-direct-command-p command fn nil)))
             (if (eq answer :unknown) (not (null (editor-interactive-form command nil nil fn))) answer)))
          (t (not (null (editor-interactive-form command nil nil fn)))))))

(defun editor-prefix-number (arg)
  (cond ((integerp arg) arg) ((eq arg (el-intern "-")) -1)
        ((and (consp arg) (integerp (car arg))) (car arg)) (t 1)))

(el-defvar (el-intern "mouse-leave-buffer-hook") nil)

(defun editor-eval-interactive (fn spec &optional readers)
  (let* ((info (el-lambda-info fn))
         (reader (or (and (eq spec (getf info :interactive-spec)) info)
                     (find spec (car readers) :key (lambda (item) (getf item :interactive-spec)))
                     (gethash fn *editor-commands*))))
    (if (and spec (eq spec (getf reader :interactive-spec)))
        (progn
          (when (and *el-compiling-library* (not (getf reader :interactive-entry)))
            (el-force-definition reader))
          (funcall (or (getf reader :interactive-entry)
                       (error "Missing interactive argument reader for ~A" (getf reader :name)))))
        ;; New forms, including user overrides, retain the command's
        ;; original environment and file-local defvar declarations.
        (let ((*el-interactive-readers* readers))
          (eval-form spec (and (getf info :lexical)
                               (or (append (getf info :specials) (getf info :env)) t)))))))

;; Prefixes of an interactive string take effect before reading arguments.
;; The first parameterized event still supplies the first "e" argument.
(defun editor-interactive-start (spec keys)
  (loop for index below (length spec) do
    (case (char spec index)
      (#\* (el-check-writable))
      (#\^ (el-funcall (el-intern "handle-shift-selection")))
      (#\@
       (let* ((event (find-if #'consp keys))
              (posn (and event (consp (cdr event)) (second event)))
              (window (and (consp posn) (first posn))))
         (when (el-window-p window)
           (when (and (editor-mini-p window) (not *editor-prompt*))
             (el-error "Attempt to select inactive minibuffer window"))
           (el-run-hook (el-intern "mouse-leave-buffer-hook") nil)
           (editor-select-window window))))
      (#\- nil) ; compatibility prefix accepted by callint.c
      (otherwise (return index)))
    finally (return (length spec))))

(el-defvar (el-intern "cursor-in-echo-area") nil)
(el-defvar (el-intern "current-minibuffer-command") nil)

;; Count all reads, including replay. An interactive form that gets
;; input must record its arguments even when no record flag was given.
(defvar *editor-input-count* 0)

(defun editor-history-argument (value code)
  ;; Replay a region command against the next region.
  (let ((variable (case code
                    (#\d "point") (#\m "mark")
                    (#\r "region-beginning") (:end "region-end")
                    (#\R "use-region-beginning") (:active-end "use-region-end"))))
    (cond (variable (list (el-intern variable)))
          ((or (consp value) (and value (symbolp value) (not (eq value t))))
           (el-quote value))
          (t value))))

(defun editor-record-command (command args kinds)
  (let* ((computed (and args (null kinds) (symbolp command)))
         (replacements (when computed (el-get command (el-intern "interactive-args"))))
         (values (loop for arg in args for index from 0
                       for entry = (and (consp replacements)
                                        (el-assoc index replacements (el-intern "eq") nil))
                       collect (if entry (cdr entry) (editor-history-argument arg (pop kinds))))))
    (when computed
      (let ((arity (el-function-arity command)) last)
        (when (integerp (cdr arity))
          (loop for tail on values for i from 0 when (and (car tail) (plusp i) (>= (1+ i) (car arity)))
                do (setq last tail))
          (when last (setf (cdr last) nil)))))
    (el-funcall (el-intern "add-to-history") (el-intern "command-history") (cons command values) nil t)))

(defun editor-prompt-argument (value code)
  ;; callint.c formats subsequent prompts with descriptions of input.
  (case code
    ((#\k #\K #\U) (when value (el-funcall (el-intern "key-description") value)))
    (#\c (el-character-string value))
    ((#\P #\p #\e #\d #\m #\r #\R :end :active-end) nil)
    (otherwise value)))

(defun editor-read-key-argument (code prompt release)
  (when (plusp (length prompt))
    (el-funcall (el-intern "put-text-property") 0 (length prompt)
                (el-intern "face") (el-intern "minibuffer-prompt") prompt))
  (if (char= code #\c)
      (let ((char (editor-read-single prompt nil nil :require)))
        (setq *editor-echo* "")
        (unless (typep char '(integer 0 #x3fffff)) (el-error "Non-character input-event"))
        (values char release))
      (let* ((define (char= code #\K))
             (seq (progv (list (el-intern "cursor-in-echo-area")) (list t)
                    (editor-read-key-sequence define prompt nil define nil nil)))
             (last (el-aref seq (1- (length seq))))
             (head (if (consp last) (car last) last)))
        ;; Consume the paired up-event even without a following U.
        (when (and (symbolp head) (logbitp 1 (second (el-event-parts head))))
          (setq release (editor-read-single nil nil nil)))
        (values seq release))))

(defun editor-call (command &optional record keys)
  (progv (list (el-intern "current-minibuffer-command")) (list (editor-variable "this-command"))
    (editor-call-command command record keys)))

(defun editor-install-dired-commands ()
  ;; A user library can also provide Dired. Only adapt the installed commands.
  (dolist (name '("dired" "dired-other-window"))
    (let ((fn (el-symbol-function (el-intern name))))
      (when (equal (getf (el-lambda-info fn) :file) (editor-expand "dired.el" *editor-root*))
        (setf (gethash fn *editor-display-commands*)
              (el-function (el-intern (concatenate 'string "mirimacs--" name))))))))

(defun editor-call-command (command record keys)
  (when (and keys (not (vectorp keys))) (el-wrong-type "vectorp" keys))
  (let* ((original (el-function command))
         ;; A fully preloaded library may use recursive terminal reads or
         ;; platform services absent on this display. Only redirect the
         ;; installed command invoked from UI input. Elisp sees the real
         ;; upstream function and any subsequent redefinition takes effect.
         (adapter (and *editor-dispatching* *editor-display-commands*
                       (gethash original *editor-display-commands*)))
         (fn (or adapter original))
         (primitive (gethash fn *editor-commands*))
         ;; A computed OClosure spec may delegate to a component command.
         ;; Retain just the readers consulted during this lookup.
         (readers (list nil))
         (form (let ((*el-interactive-readers* readers))
                 (or (editor-interactive-form (or adapter command) nil primitive)
                     (el-wrong-type "commandp" command))))
         (raw (second form)) (spec (if (el-string-p raw) (el-string raw) raw))
         (arg (editor-variable "current-prefix-arg"))
         (event-index 0) kinds release)
    (labels ((invoke (args)
               (el-list-length args)
               (when record (editor-record-command command args (nreverse kinds)))
               ;; Special events supply interactive `e' without becoming command keys.
               (let ((*editor-keys* (if (and keys (not (eq keys *editor-special-keys*))) keys *editor-keys*)))
                 ;; callint.c passes the designator through argument
                 ;; reading. Keep the alias in the backtrace and honor a
                 ;; definition installed by the interactive form.
                 (prog1 (apply #'el-funcall (el-intern "funcall-interactively")
                               (if (and adapter (eq original (el-indirect command))) adapter command)
                               args)
                   (when (and primitive (member command (mapcar #'el-intern '("save-buffer" "write-file"))))
                     (el-funcall (el-intern "mirimacs--save-message"))))))
             (finish (args)
               (let* ((target (and primitive
                                   (member command (mapcar #'el-intern '("rename-file" "copy-file"
                                                                        "add-name-to-file" "make-symbolic-link")))))
                      (path (cond (target (editor-rename-target (first args) (second args)
                                                                (eq command (el-intern "rename-file"))))
                                  ((and primitive (eq command (el-intern "write-region"))) (third args)))))
                 (cond ((and path (editor-entry-exists-p path))
                        (when (editor-confirm (format nil "File ~A already exists, overwrite anyway? (yes or no) " path))
                          (if target (setf (third args) t) (setf (car (last args)) nil))
                          (invoke args)))
                       ((and primitive *editor-dispatching* (eq command (el-intern "kill-buffer")))
                        ;; A minibuffer hook can reassign the name during confirmation.
                        (let ((buffer (el-live-buffer (first args))))
                          (if (editor-unsaved-p buffer)
                              (when (editor-confirm "Discard unsaved changes? (yes or no) ")
                                (invoke (list buffer)))
                              (invoke args))))
                       (t (invoke args)))))
             (arguments (start args)
               (if (>= start (length spec)) (finish (nreverse args))
                   (let ((kind (char spec start))
                         (end (or (position #\Newline spec :start start) (length spec))))
                     (flet ((more (value) (arguments (1+ end) (cons value args))))
                       (push kind kinds)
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
                         ((#\r #\R)
                          (let* ((optional (char= kind #\R))
                                 (mark (when (or (not optional) (el-funcall (el-intern "use-region-p")))
                                         (el-mark-position))))
                            (push (if optional :active-end :end) kinds)
                            (arguments (1+ end) (list* (and mark (max mark (el-point)))
                                                       (and mark (min mark (el-point))) args))))
                         (#\U
                          (setq record t)
                          (more (when release (vector (prog1 release (setq release nil))))))
                         ((#\a #\b #\B #\c #\C #\D #\f #\F #\G #\k #\K #\M #\n #\N #\s #\S #\v #\x #\X #\z #\Z)
                          (let* ((text (subseq spec (1+ start) end))
                                 (label (if (find #\% text)
                                            (apply #'el-format-message text
                                                   (nreverse (mapcar #'editor-prompt-argument args (cdr kinds))))
                                            text)))
                            (cond ((find kind "ckK")
                                   (setq record t)
                                   (multiple-value-bind (key up) (editor-read-key-argument kind label release)
                                     (setq release up)
                                     (more key)))
                                  ((and arg (char= kind #\N)) (more (editor-prefix-number arg)))
                                  ((and (not arg) (char= kind #\Z)) (more nil))
                                  (t
                                   (setq record t)
                                   (more (el-funcall (el-intern "mirimacs--read-argument")
                                                     (char-code kind) label (and primitive *editor-dispatching*)))))))
                         (otherwise
                          (let ((code (char-code kind)))
                            (el-signal
                             "error" (list (el-format-message
                                            "Invalid control letter `%c' (#o%03o, #x%04x) in interactive calling string"
                                            code code code)))))))))))
      (cond ((and primitive (eq command (el-intern "save-buffer")) (not (el-buffer-file *el-buffer*)))
             (editor-save (el-string (el-funcall (el-intern "mirimacs--read-file-name") "File to save in: ")))
             (el-funcall (el-intern "mirimacs--save-message")))
            ((not (stringp spec))
             (let* ((before *editor-input-count*) (args (and spec (editor-eval-interactive fn spec readers))))
               (when (/= before *editor-input-count*) (setq record t))
               (invoke args)))
            (t (arguments (editor-interactive-start spec (or keys *editor-keys*)) nil))))))

(el-primitives ("interactive-form" (command) editor-interactive-form))
;; A void symbol cannot run a callback. Keep the condition-translating
;; wrapper for user-supplied forms and OClosure methods.
(el-guarded-entries
 (el-register "commandp" '(object &optional for-call-interactively) #'editor-command-p)
 ((object) (and (symbolp object) (null (gethash (el-check-symbol-package object) *el-functions*))) nil))
(el-register-symbol-test (el-intern "commandp") #'editor-command-test)
(el-primitives
 ("call-interactively" (command &optional record-flag keys) editor-call)
 ("prefix-numeric-value" (arg) editor-prefix-number))
(def-el "funcall-interactively" (fn &rest args)
  (let* ((marker (list* t (el-intern "funcall-interactively") fn args))
         (frames (el-primitive-frames marker))
         (*el-frames* (cons (list* t fn args) frames)))
    (el-apply-frame-body (el-function fn) args)))
(def-el "this-command-keys-vector" () (copy-seq *editor-keys*))
(defun editor-event-array (keys)
  ;; Reserve the high bit for Meta in the compact string form.
  (if (every (lambda (k) (and (integerp k) (zerop (logandc2 k #x800007f)))) keys)
      (map '(vector (unsigned-byte 8)) (lambda (k) (if (< k 128) k (+ (logand k 127) 128))) keys)
      (copy-seq keys)))

(def-el "this-command-keys" () (editor-event-array *editor-keys*))
(def-el "this-single-command-keys" ()
  (subseq *editor-keys* (min *editor-single-start* (length *editor-keys*))))

(def-el "set--this-command-keys" (keys)
  (unless (el-string-p keys) (el-wrong-type "stringp" keys))
  (setq *editor-keys* (map 'vector (lambda (code)
                                    (if (<= #x3fff80 code #x3fffff) (- code #x3fff00) code))
                           (el-sequence keys))
        *editor-single-start* 0)
  ;; Preserve the Meta-x spelling used in simple.el.
  (when (and (plusp (length keys)) (eql (aref *editor-keys* 0) 248))
    (setf (aref *editor-keys* 0) (logior #x8000000 120)))
  nil)

(def-el "this-single-command-raw-keys" () (copy-seq *editor-raw-keys*))
(el-defvar (el-intern "inhibit-message") nil)
(el-defvar (el-intern "message-log-max") 1000)
(el-defvar (el-intern "messages-buffer-name") "*Messages*")
(def-el "current-message" ()
  (unless (editor-variable "mirimacs--batch-output")
    (when (plusp (length *editor-echo*)) *editor-echo*)))

(defun editor-message (string &rest args)
  (let ((message (when string (apply #'el-format-message string args))))
    ;; Start the log with the editor session, after building the image.
    (when (and (plusp (length message)) (editor-variable "message-log-max")
               (editor-variable "before-init-time"))
      (el-funcall (el-intern "mirimacs--log-message") message))
    (unless (editor-variable "inhibit-message")
      ;; Like DING, use the session's output destination. Interactive
      ;; commands can temporarily bind noninteractive to display warnings.
      (if (editor-variable "mirimacs--batch-output")
          (miricl:target-case
            (:node (js:invoke (js:global "console") "error" (js:to-js "%s")
                              (js:to-js (if message (el-display-string message) ""))))
            (:browser nil))
          (setq *editor-echo* (or message ""))))
    message))

;; Neither host supports popup dialogs, so even mouse commands use the echo area.
(el-primitives
 ("message" (string &rest args) editor-message)
 ("message-box" (string &rest args) editor-message)
 ("message-or-box" (string &rest args) editor-message))

(defun editor-scroll (arg direction)
  ;; window.el owns scroll-up-command, scroll-down-command and the
  ;; scroll-error-top-bottom policy. Move the selected text window here.
  (let* ((win (editor-window)) (height (editor-body-height win))
         (page (or (null arg) (eq arg (el-intern "-"))))
         (context (editor-variable "next-screen-context-lines"))
         (amount (if page (max 1 (- height (max 0 (if (integerp context) context 2))))
                     (editor-prefix-number arg)))
         (n (* (if (eq arg (el-intern "-")) (- direction) direction) amount)))
    (el-with-thread-buffer ((editor-window-buffer win))
      (let* ((first (el-first-accessible-line)) (line (el-current-line))
             (old (max first (editor-window-top win)))
             (start (if (<= old line (1- (+ old height))) old (max first (- line (floor height 2)))))
             (top (max first (+ start n))) (pos (el-line-bound top nil))
             (margin (el-scroll-margin height))
             (preserve (editor-variable "scroll-preserve-screen-position"))
             (row (- line start)) (last (- height margin 1)))
        (when (and (minusp n) (= start first)) (el-signal "beginning-of-buffer"))
        (when (>= pos (el-point-max)) (el-signal "end-of-buffer"))
        (el-set-marker (el-window-start win) pos *el-buffer*)
        (cond ((and preserve (or page (not (eq preserve t)) (not (<= (+ top margin) line (+ top last)))))
               (el-vertical-motion (- (+ top (max margin (min row last))) line)))
              ((and (plusp n) (< line (+ top margin))) (el-goto (el-line-bound (+ top margin) nil)))
              ((and (minusp n) (> line (+ top last))) (el-goto (el-line-bound (+ top last) nil))))
        nil))))
(def-el "scroll-up" (&optional arg) (editor-scroll arg 1))
(def-el "scroll-down" (&optional arg) (editor-scroll arg -1))

(defun editor-wheel (amount)
  ;; Preserve point until it would leave the window.
  (let* ((win (editor-window)) (height (editor-body-height win)))
    (el-with-thread-buffer ((editor-window-buffer win))
      (let* ((first (el-first-accessible-line)) (last (el-last-accessible-line))
             (old (editor-window-top win))
             (base (max first (min old last)))
             ;; An explicit start can leave blank rows below the last line.
             ;; Scrolling forward there must not move the display backward.
             (top (max first (min (+ base amount) (max base (- (1+ last) height)))))
             (line (el-current-line))
             (target (max top (min line (+ top height -1)))))
        (unless (= top old)
          (el-set-marker (el-window-start win) (el-line-bound top nil)))
        (unless (= target line) (el-vertical-motion (- target line)))))))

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
  (editor-record-key event)
  (editor-count-input "num-input-keys")
  (editor-set "this-command-keys-shift-translated" nil)
  (editor-set "last-nonmenu-event" event)
  (editor-call-with-input (lambda () (editor-perform-command command original event))))

(defun editor-finish-command ()
  (editor-post-command)
  (editor-set "last-command" (editor-variable "this-command"))
  (let ((real (editor-variable "real-this-command")))
    (editor-set "real-last-command" real)
    (unless (consp (editor-variable "last-command-event"))
      (editor-set "last-repeatable-command" real))))

(defun editor-prefix-description (&optional keys)
  ;; Ask simple.el for the active prefix argument's spelling, including
  ;; any contributions from prefix-command-echo-keystrokes-functions.
  (let* ((arg (when (editor-variable "prefix-arg")
                (el-funcall (el-intern "internal-echo-keystrokes-prefix"))))
         (start (if arg (concatenate 'string (el-string arg) " ") "")))
    (if keys (concatenate 'string start (el-funcall (el-intern "key-description") keys) " ")
        start)))

(defun editor-deactivate-mark ()
  (when (editor-variable "deactivate-mark")
    ;; The value (including 'dont-save) remains visible to deactivate-mark.
    (when (editor-variable "mark-active")
      (el-funcall (el-intern "deactivate-mark")))
    (editor-set "deactivate-mark" nil)))

(defun editor-perform-command (command original event)
  (editor-set "deactivate-mark" nil)
  (editor-record-key (cons nil command))
  (editor-set "this-original-command" original)
  (editor-set "this-command" command)
  (editor-set "real-this-command" command)
  (editor-set "last-command-event" event)
  (unless (and (eq command (el-intern "self-insert-command"))
               (eq command (editor-variable "last-command")))
    (el-undo-boundary))
  (el-run-hook (el-intern "pre-command-hook") nil)
  ;; A pre-command hook can supply the command for an unbound event.
  (let ((command (editor-variable "this-command")))
    (if command
        (progn
          ;; The hook can move point or select a different buffer.
          (el-remember-undo-point)
          (el-funcall (el-intern "command-execute") command nil *editor-keys*))
        (el-funcall (el-intern "undefined"))))
  (editor-set "last-prefix-arg" (editor-variable "current-prefix-arg"))
  (editor-finish-command)
  (cond ((and (not (editor-variable "defining-kbd-macro")) (not (editor-variable "executing-kbd-macro")))
         (setq *editor-macro-events* nil *editor-macro-committed* nil))
        ((not (editor-variable "prefix-arg"))
         (setq *editor-macro-committed* *editor-macro-events*)))
  (setq *editor-keys* #() *editor-prefix* (editor-prefix-description))
  (editor-deactivate-mark))

(el-defvar (el-intern "echo-keystrokes") 1)
(el-defvar (el-intern "echo-keystrokes-help") t)

(defun editor-echo-prefix ()
  (let ((text (concatenate 'string (string-right-trim " " *editor-prefix*) "-")))
    (setq *editor-echoing-keys* t
          *editor-echo* (if (editor-variable "echo-keystrokes-help")
                            (el-funcall (el-intern "help--append-keystrokes-help") text)
                            text))))

(el-defvar (el-intern "executing-kbd-macro-index") 0)
(dolist (name '("kbd-macro-termination-hook" "defining-kbd-macro" "last-kbd-macro"
                "last-prefix-arg" "last-repeatable-command" "prefix-help-command"))
  (el-defvar (el-intern name) nil))

;; keyboard.c consumes events produced by the input method first. They
;; bypass the input method even when several characters were returned.
(defvar *editor-queues*
  (mapcar #'el-intern '("unread-post-input-method-events" "unread-command-events"
                        "unread-input-method-events")))
(dolist (symbol *editor-queues*) (el-defvar symbol nil))
(dolist (name '("input-method-previous-message" "translation-table-for-input" "inhibit-interaction"))
  (el-defvar (el-intern name) nil))
(el-defvar (el-intern "input-method-function") (el-intern "list"))

(defun editor-pending-queue ()
  (find-if #'el-value *editor-queues*))

(el-defvar (el-intern "input-pending-p-filter-events") t)
(el-defvar (el-intern "while-no-input-ignore-events")
           (mapcar #'el-intern '("sleep-event" "thread-event" "file-notify" "select-window"
                                 "help-echo" "move-frame" "iconify-frame" "make-frame-visible"
                                 "focus-in" "focus-out" "config-changed-event" "selection-request"
                                 "monitors-changed" "toolkit-theme-changed")))

(defun editor-ignore-event-p (kind)
  ;; keyboard.c only maps some event kinds to an ignore-list symbol.
  (el-search-list (and (member kind (mapcar #'el-intern '("file-notify" "sleep-event" "focus-in" "focus-out"
                                                          "iconify-frame" "make-frame-visible")))
                       kind)
                  (editor-variable "while-no-input-ignore-events") :eq nil))

(defun editor-pending-input ()
  (or (editor-pending-queue)
      (and (eq *el-thread* *el-main-thread*)
           (loop for (kind) in *editor-special-events*
                 thereis (not (if (editor-variable "input-pending-p-filter-events")
                                  (editor-ignore-event-p kind)
                                  (or (eq kind (el-intern "focus-in")) (eq kind (el-intern "focus-out")))))))))

(def-el "input-pending-p" (&optional check-timers)
  (not (null (or (editor-pending-input)
                 (and check-timers (el-wait-with-timers 0 #'editor-pending-input))))))

;; Only input reads dispatch these events. A timer or a process filter
;; can post one during sleep-for without reentering the user's callback.
(defun editor-queue-special-event (event)
  (let ((cell (list event)))
    (when (miricl-threads:without-interrupts
            (prog1 (null *editor-special-events*)
              (if *editor-special-tail* (setf (cdr *editor-special-tail*) cell)
                  (setq *editor-special-events* cell))
              (setq *editor-special-tail* cell)))
      (el-process-wake)
      (el-host-process-ready)))
  (let ((tag (editor-variable "throw-on-input")))
    (when (and tag (not (editor-ignore-event-p (car event))))
      (editor-set "quit-flag" tag)))
  nil)
(setq *el-thread-event-handler* #'editor-queue-special-event)

(defun editor-special-handler (kind)
  (el-lookup-key (editor-variable "special-event-map") (vector kind)))

(def-el "insert-special-event" (event)
  (unless (consp event) (el-wrong-type "consp" event))
  ;; As in make_lispy_event, preserve the payload but capture the kind
  ;; now. Inserted events have no originating frame.
  (let ((kind (car event)))
    (flet ((invalid () (el-signal "error" (list "Invalid special event kind" kind))))
      (unless (and (symbolp kind) (editor-special-handler kind)) (invalid))
      (editor-queue-special-event
       (cond ((member kind (mapcar #'el-intern '("file-notify" "thread-event" "sleep-event")))
              (cons kind (cdr event)))
             ((eq kind (el-intern "config-changed-event")) (list kind (cdr event) nil))
             ((eq kind (el-intern "save-session")) (list kind (cdr event)))
             ((or (eq kind (el-intern "focus-in")) (eq kind (el-intern "focus-out"))) (list kind nil))
             ((member kind (mapcar #'el-intern '("iconify-frame" "make-frame-visible" "delete-frame" "move-frame")))
              (list kind (list nil)))
             (t (invalid)))))))

(defun editor-read-ready ()
  ;; An earlier command may rebind the map or add unread input. Pop
  ;; only the current event in case its handler exits nonlocally.
  (loop for queue = (editor-pending-queue)
        for event = (when (and (not queue) (eq *el-thread* *el-main-thread*))
                      (miricl-threads:without-interrupts
                        (prog1 (pop *editor-special-events*)
                          (unless *editor-special-events* (setq *editor-special-tail* nil)))))
        when queue return queue
        while event
        do (let ((handler (editor-special-handler (car event))))
             (if handler
                 (let ((*editor-special-keys* (vector event)))
                   (editor-set "last-input-event" event)
                   (el-funcall (el-intern "command-execute") handler nil *editor-special-keys* t))
                 (editor-set "unread-command-events" (list (cons t event)))))))

(el-primitives ("store-kbd-macro-event" (event) editor-store-macro-event))

(def-el "cancel-kbd-macro-events" ()
  (setq *editor-macro-events* *editor-macro-committed*)
  nil)

(el-primitives ("discard-input" () editor-discard-input))

(defun editor-input-method (event)
  (when (and (typep event '(integer 32 255)) (/= event 127))
    (let ((method (editor-variable "input-method-function")))
      (unless (eq method (el-intern "list")) method))))

(defun editor-input-events (function event single)
  (let ((*editor-keys* #()) (*editor-raw-keys* #()) (*editor-single-start* 0))
    (progv (when single (list (el-intern "input-method-use-echo-area"))) '(t)
      (let ((events (el-funcall function event)))
        (el-list-length events)
        events))))

(defun editor-post-input (events)
  (when events
    (let ((queue (first *editor-queues*)))
      (el-set queue (append events (el-value queue))))))

;; A command or input method can read a key while the display is waiting for
;; this frame. Keep the Lisp stack and bindings live on a green thread.
;; The same thread resumes on the next key. Only the logical main thread
;; interacts with Elisp, and only one side owns the editor at a time.
(defstruct editor-input
  (ready (miricl-threads:make-semaphore))
  (resume (miricl-threads:make-semaphore))
  key done waiting result failure record)
(defvar *editor-composing* nil)
(defvar *editor-reading-input* nil)
(defvar *editor-display-event* (make-symbol "display-event"))
(defvar *editor-timer-event* (make-symbol "timer-event"))
(defvar *editor-idle-start* nil)
(defvar *editor-switch-frame* nil)

;; External callbacks run with fresh dynamic bindings. Share the actual
;; scheduler handles only while each thread's error handler is installed.
;; The dispatcher waits for a command on READY. Interrupting that wait
;; would leave the command running without anyone collecting its result.
(defvar *editor-dispatch-thread* nil)
(defvar *editor-input-thread* nil)
(defvar *editor-pending-quit* nil)

(defmacro editor-with-command-thread (slot &body body)
  `(miricl-threads:without-interrupts
     (setq ,slot (miricl-threads:current-thread))
     (unwind-protect
          (miricl-threads:with-interrupts ,@body)
       (when (eq *editor-pending-quit* ,slot) (setq *editor-pending-quit* nil))
       (setq ,slot nil))))

(defun editor-running-thread ()
  (if *editor-composing*
      (unless (editor-input-waiting *editor-composing*) *editor-input-thread*)
      *editor-dispatch-thread*))

(defun editor-request-quit ()
  (let ((thread (miricl-threads:current-thread)))
    (when (eq thread (editor-running-thread))
      (let ((flag (el-intern "quit-flag")) (inhibit (el-intern "inhibit-quit")))
        ;; Check the dynamic bindings on the target stack. While inhibited,
        ;; keep just one check pending for the next unmasked poll. Lisp may
        ;; clear the flag before leaving the binding, as in read-quoted-char.
        (labels ((check-quit ()
                   (when (eq thread *editor-pending-quit*)
                     (cond ((null (el-value flag)) (setq *editor-pending-quit* nil))
                           ((el-value inhibit)
                            (miricl-threads:interrupt-thread thread #'check-quit))
                           (t (setq *editor-pending-quit* nil)
                              (el-set flag nil nil)
                              (el-signal "quit"))))))
          (setq *editor-pending-quit* thread)
          (el-set flag t nil)
          (check-quit))))))

(def-el "mirimacs--interrupt" (&optional character)
  (let ((thread (editor-running-thread)))
    (when (and thread (or (null character) (eql character *editor-quit-char*)))
      (unless (eq thread *editor-pending-quit*)
        (miricl-threads:interrupt-thread thread #'editor-request-quit)
        (setq *editor-pending-quit* thread))
      t)))

(el-defvar (el-intern "kill-emacs-on-sigint") t)
(miricl:target-case
  (:node
   (def-el "mirimacs--sigint-handler" ()
     ;; The host callback has fresh bindings. Choose the action on the
     ;; batch thread, where inhibit-quit can defer either request.
     (let ((owner (miricl-threads:current-thread)))
       (flet ((handle-sigint ()
                (el-set (el-intern "quit-flag")
                        (if (or (editor-variable "kill-emacs-on-sigint")
                                (not (editor-variable "noninteractive")))
                            (el-intern "kill-emacs") t)
                        nil)
                (el-check-quit)))
         (js:callback
          (lambda (&rest args)
            (declare (ignore args))
            (miricl-threads:interrupt-thread owner #'handle-sigint)))))))
  (:browser nil))

(defun editor-read-deadline ()
  (let ((wait (and *editor-composing* (editor-input-waiting *editor-composing*))))
    (typecase wait
      (integer wait)
      (cons (cdr wait)))))

(defun editor-more-input (seconds sequence)
  (let ((state *editor-reading-input*)
        (deadline (and seconds (+ (get-internal-real-time)
                                  (ceiling (* seconds internal-time-units-per-second))))))
    (loop
      ;; A deferred quit must not unwind between publishing WAITING
      ;; and notifying the dispatcher, or while the display owns input.
      (miricl-threads:without-interrupts
        ;; The display thread cannot see the caller's dynamic bindings.
        ;; Publish tracking along with the deadline on each input wait.
        (setf (editor-input-waiting state)
              (if (editor-variable "track-mouse")
                  (cons :tracking deadline)
                  (or deadline (if sequence :sequence t))))
        (miricl-threads:signal-semaphore (editor-input-ready state))
        (el-thread-wait (lambda () (miricl-threads:wait-on-semaphore (editor-input-resume state)))))
      (let ((key (editor-input-key state)))
        (cond ((null key) (el-signal "quit"))
              ;; Check the physical quit character before keyboard
              ;; translation.  A key sequence still uses ordinary bindings.
              ((integerp key)
               (when (and (eql key *editor-quit-char*) (not sequence)) (editor-request-quit))
               (return (editor-keyboard-event key)))
              ;; A timer, filter or sentinel may throw to a catch around
              ;; read-event. Run it on the suspended command's stack.
              ((eq key *editor-timer-event*)
               (let ((*el-idle-start* *editor-idle-start*)) (el-wait-with-timers 0))
               (when (editor-read-ready) (return key))
               (when (and deadline (>= (get-internal-real-time) deadline)) (return nil)))
              ;; Pasted newlines are literal text, never commands.
              ((and *editor-prompt* (stringp key))
               (el-insert key)
               (return *editor-display-event*))
              (t (return key)))))))

(defun editor-begin-command-read ()
  ;; keyboard.c clears these after post-command-hook and before waiting
  ;; for input.  Timers must already see an idle command loop even when
  ;; the display supplies the next key in a later dispatch.  Like the
  ;; direct C assignments, avoid reentering Lisp watchers during recovery.
  (dolist (name '("this-command" "this-original-command" "real-this-command"
                  "this-command-keys-shift-translated"))
    (el-set (el-intern name) nil nil)))

(defun editor-run-input (state function event mode)
  (let ((*editor-reading-input* state) (*el-evaluation-mode* mode) (*editor-dispatching* t)
        (*el-buffer* *el-buffer*) (*el-locals* *el-locals*))
    (unwind-protect
         (handler-case
             (editor-with-command-thread *editor-input-thread*
               (if event
                   (setf (editor-input-result state) (editor-input-events function event nil))
                   (progn
                     (funcall function)
                     (editor-begin-command-read)
                     ;; Run due timers at the next input wait, while a timer's
                     ;; sit-for can still suspend on this command thread. Waiting
                     ;; until the next input method reads would hide its prompt.
                     (unless (or *editor-quit* (editor-pending-queue) *editor-switch-frame*
                                 (editor-variable "executing-kbd-macro"))
                       (el-check-timers)))))
           (error (c) (setf (editor-input-failure state) c)))
      (setf (editor-input-done state) t)
      (unless (editor-input-waiting state)
        (miricl-threads:signal-semaphore (editor-input-ready state))))))

(defun editor-finish-input (state interrupted)
  (when (editor-input-done state)
    (setq *editor-composing* nil)
    (unless interrupted
      (when (editor-input-failure state) (error (editor-input-failure state)))
      (when (and (editor-input-record state) (editor-input-result state))
        (editor-record-key (first (editor-input-result state))))
      (editor-post-input (editor-input-result state)))))

(defun editor-send-input (event &optional function record)
  (let ((state (or *editor-composing* (make-editor-input :record record))) (mode *el-evaluation-mode*))
    (miricl-threads:without-interrupts
      (cond (function
             (miricl-threads:make-thread (lambda () (editor-run-input state function event mode))
                                         :name (if event "editor input method" "editor command")
                                         :initial-bindings nil)
             (setq *editor-composing* state))
            (t (setf (editor-input-key state) event (editor-input-waiting state) nil)
               (miricl-threads:signal-semaphore (editor-input-resume state))))
      (miricl-threads:wait-on-semaphore (editor-input-ready state)))
    (editor-finish-input state (not (or event function)))))

(defun editor-call-with-input (function)
  (if (or *editor-reading-input* (not *editor-dispatching*))
      (funcall function)
      (editor-send-input nil function)))

(defun editor-input-prompt (prompt)
  (when prompt
    (unless (el-string-p prompt) (el-wrong-type "stringp" prompt))
    (setq *editor-echo* (el-string prompt))))

(defun editor-macro-event ()
  ;; Read one event at a time. A command in the macro, such as
  ;; quoted-insert, can read its own subsequent input.
  (let ((macro (editor-variable "executing-kbd-macro")))
    (when (and macro (not (eq macro t)))
      (unless (or (el-string-p macro) (el-character-vector-p macro))
        (el-error "Keyboard macros must be strings or vectors"))
      (let ((i (editor-variable "executing-kbd-macro-index")))
        (unless (typep i '(integer 0 *)) (el-wrong-type "natnump" i))
        (when (< i (length macro))
          (let ((key (el-aref macro i)))
            (editor-set "last-event-frame" (el-intern "macro"))
            (editor-set "executing-kbd-macro-index" (1+ i))
            (if (and (el-string-p macro) (<= 128 key 255)) (logior #x8000000 (- key 128))
                key)))))))

(defun editor-read-event (inherit &optional single wait seconds sequence)
  (loop
    (let* ((queue (or (editor-pending-queue)
                      (unless (or *editor-switch-frame* (editor-variable "executing-kbd-macro"))
                        (if wait
                            (el-wait-with-timers (if (and seconds (not *editor-reading-input*)) seconds 0)
                                                 (if (eql seconds 0) #'editor-pending-queue #'editor-read-ready))
                            (editor-read-ready)))))
           (post (eq queue (first *editor-queues*))) (record (not post))
           (event (cond (queue
                         (let ((events (el-value queue)))
                           (handler-case (el-list-length events)
                             (elisp-error (c) (el-set queue nil) (error c)))
                           (el-set queue (cdr events))
                           (car events)))
                        ((editor-macro-event))
                        ((and sequence (editor-variable "executing-kbd-macro")) (return nil))
                        (*editor-switch-frame*
                         (setq record nil)
                         (prog1 *editor-switch-frame* (setq *editor-switch-frame* nil)))
                        ((or (not wait) (eql seconds 0)) (return nil))
                        (*editor-reading-input* (or (editor-more-input seconds sequence) (return nil)))
                        (seconds (return nil))
                        (t (el-signal "end-of-file"))))
           (fresh (not queue)))
      (when (eq event *editor-timer-event*) (setq event nil))
      (when (consp event)
        (if (eq queue (second *editor-queues*))
            (cond ((eq (car event) t) (setq fresh t event (cdr event)))
                  ((eq (car event) (el-intern "no-record")) (setq record nil event (cdr event))))
            (when (null (cdr event)) (setq event (car event)))))
      (let ((method (and inherit (not post) (editor-input-method event))))
        (when method
          (cond (wait
                 (let ((events (editor-input-events method event single)))
                   (editor-post-input (cdr events))
                   (setq event (car events))))
                (t
                 (editor-send-input event method record)
                 (when *editor-composing* (return nil))
                 (setq event nil)))))
      (when event
        (unless (eq event *editor-display-event*)
          (incf *editor-input-count*)
          (when record (editor-record-key event))
          (editor-set "last-input-event" event))
        (return (values event fresh))))))

(defun editor-event-character (event)
  (cond ((typep event 'fixnum) event)
        ((symbolp event)
         (let ((parts (el-get event (el-intern "event-symbol-element-mask"))))
           (when (and (consp parts) (symbolp (car parts)) (consp (cdr parts))
                      (typep (second parts) 'fixnum))
             (let ((code (el-get (first parts) (el-intern "ascii-character"))))
               (when (typep code 'fixnum) (logior code (second parts)))))))))

(defun editor-read-single (prompt inherit seconds &optional characters)
  (when (editor-variable "inhibit-interaction") (el-signal "inhibited-interaction"))
  (editor-input-prompt prompt)
  (let ((deadline (and (realp seconds)
                       (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
        delayed)
    ;; Skipping non-character events must not restart the timeout. A
    ;; switch-frame event waits behind the remaining queued input.
    (prog1
      (loop for ticks = (and deadline (- deadline (get-internal-real-time)))
            for timeout = (and ticks (if (plusp ticks) (/ ticks internal-time-units-per-second) 0))
            do
        (multiple-value-bind (event fresh) (editor-read-event inherit t t timeout)
          (when (and event (not deadline) (or fresh (zerop (length *editor-keys*))))
            (setq *editor-keys* (concatenate 'vector *editor-keys* (vector event))))
          (cond ((el-buffer-p event))
                ((or (not characters) (null event)) (return event))
                ((and (consp event) (eq (car event) (el-intern "switch-frame")))
                 (setq delayed event))
                (t (let ((code (editor-event-character event)))
                     (when code (return (el-resolve-modifiers code)))
                     (when (eq characters :require)
                       (editor-set "unread-command-events" (list event))
                       (el-error "Non-character input-event")))))))
      (when delayed (setq *editor-switch-frame* delayed)))))

(def-el "read-event" (&optional prompt inherit-input-method seconds)
  (editor-read-single prompt inherit-input-method seconds))
(def-el "read-char" (&optional prompt inherit-input-method seconds)
  (editor-read-single prompt inherit-input-method seconds :require))
(def-el "read-char-exclusive" (&optional prompt inherit-input-method seconds)
  (editor-read-single prompt inherit-input-method seconds :skip))

;; The three translation maps consume successively shorter stable
;; prefixes.  START is the first key still open for translation, END
;; the next key to try within the pending prefix.
(defstruct editor-remap root map (start 0) (end 0))

(defun editor-remaps ()
  (map 'vector (lambda (name)
                 (let ((map (el-keymap (editor-variable name))))
                   (make-editor-remap :root map :map map)))
       '("input-decode-map" "local-function-key-map" "key-translation-map")))

(defun editor-reset-remap (remap at)
  (setf (editor-remap-start remap) at (editor-remap-end remap) at
        (editor-remap-map remap) (editor-remap-root remap)))

(defun editor-remap-translation (binding keys start end prompt)
  (let ((value (el-indirect binding)))
    (when (el-function-p binding)
      (progv (list (el-intern "current-key-remap-sequence")) (list (subseq keys start end))
        (setq value (el-funcall binding prompt)))
      (when (and value (not (el-string-p value)) (not (el-character-vector-p value)))
        (el-signal "error" (list "Function returns invalid key sequence" binding))))
    (cond ((el-string-p value)
           (el-sequence value))
          ((el-character-vector-p value) value))))

(defun editor-remap-stage (keys remap limit prompt &optional function-end)
  (when (and (null (editor-remap-root remap)) (< (editor-remap-end remap) limit))
    (editor-reset-remap remap limit))
  (loop while (< (editor-remap-end remap) limit)
        for start = (editor-remap-start remap)
        for end = (incf (editor-remap-end remap))
        for event = (aref keys (1- end))
        for head = (if (consp event) (car event) event)
        for next = (el-lookup-events (editor-remap-map remap) (list head) t)
        for prefix = (el-keymap next nil :test)
        do (cond (prefix (setf (editor-remap-map remap) prefix))
                 (t
                  (let ((translation (when (and next (or (not function-end) (= function-end end)))
                                       (editor-remap-translation next keys start end prompt))))
                    (when translation
                      (editor-reset-remap remap (+ start (length translation)))
                      (return (concatenate 'vector (subseq keys 0 start) translation (subseq keys end)))))
                  (editor-reset-remap remap (1+ start))))))

(defun editor-input-binding (keys)
  ;; read-key-sequence receives input events, including parameterized
  ;; events whose position may be nil.  Look up their heads, keeping
  ;; the original position for property maps.  Only public keymap
  ;; arguments use (modifier ... base) list syntax.
  (if (find-if #'consp keys)
      (el-key-binding (map 'vector (lambda (ev) (if (consp ev) (car ev) ev)) keys)
                      t nil (el-key-position keys t))
      (el-key-binding keys t)))

(defun editor-event-binding (keys count preview)
  ;; A translation can produce a mouse event, just like the terminal.
  ;; Try the same simpler bindings whenever we replay a sequence.
  (let* ((index (1- count)) (event (aref keys index))
         (head (and (consp event) (symbolp (car event)) (car event)))
         (prefix (if (= count (length keys)) keys (subseq keys 0 count))))
    (multiple-value-bind (binding original) (editor-input-binding prefix)
      (when (and head (not binding) (not preview))
        (let* ((parts (el-event-parts head)) (bits (second parts)))
          (loop while (logtest bits #x37) do
            (cond ((logbitp 5 bits) (setq bits (logxor bits #x30)))
                  ((logbitp 4 bits) (setq bits (logandc2 bits #x10)))
                  ((logbitp 2 bits) (setq bits (logandc2 bits #x04)))
                  (t (return-from editor-event-binding (values nil nil t))))
            (setf (aref prefix index) (list (el-modified-event (first parts) bits)
                                           (el-key-event-start event)))
            (multiple-value-setq (binding original) (editor-input-binding prefix))
            (when binding
              (setf (aref keys index) (aref prefix index))
              (return))
            (setf (aref prefix index) event))))
      (values binding original))))

(defun editor-remap-keys (keys remaps prompt &optional preview)
  (let ((decode (aref remaps 0)) (function-key (aref remaps 1)) (translation (aref remaps 2))
        (count (length keys)) changed)
    (flet ((adjust (state delta)
             (incf (editor-remap-start state) delta)
             (incf (editor-remap-end state) delta)))
      (loop while (plusp (length keys)) do
        (multiple-value-bind (binding original discard) (editor-event-binding keys count preview)
          (when discard
            (unless changed (return (values nil nil t)))
            ;; Drop the consumed escape sequence with the unbound press.
            ;; The next event must go through input decoding again.
            (let ((at (1- count)))
              (loop for state across remaps when (> (editor-remap-end state) at) do
                (editor-reset-remap state (min at (editor-remap-start state))))
              (return (values (subseq keys 0 at) nil t t))))
          (editor-set "last-nonmenu-event" (aref keys (1- count)))
          (let ((new (editor-remap-stage keys decode count prompt))
                (undefined (or (not binding) (eq binding (el-intern "undefined")))))
            (unless new
              ;; A complete ordinary binding beats function-key translation.
              (cond ((and (not undefined) (not (el-keymapp binding))
                          (>= (editor-remap-start decode) count))
                     (when (< (editor-remap-start function-key) count)
                       (editor-reset-remap function-key count)))
                    (t
                     (setq new (editor-remap-stage keys function-key (editor-remap-start decode)
                                                   prompt (if undefined count 0)))
                     (when new (adjust decode (- (length new) (length keys)))))))
            (unless new
              (setq new (editor-remap-stage keys translation (editor-remap-start function-key) prompt))
              (when new
                (let ((delta (- (length new) (length keys))))
                  (adjust decode delta)
                  (adjust function-key delta))))
            ;; Replay from the first key after a rewrite. A binding can
            ;; complete before the end of a synthetic sequence, but the
            ;; whole replacement still belongs to this command.
            (cond (new (setq keys new count 1 changed t))
                  ((or (el-keymapp binding)
                       (and (not binding) (< (editor-remap-start translation) count)))
                   (if (< count (length keys)) (incf count)
                       (return (values keys binding t changed original))))
                  (t (return (values keys binding nil changed original))))))
        finally (return (values keys nil t t))))))

(defun editor-unshift-key (event)
  (cond ((typep event '(integer 0 #x0fffffff))
         (if (logbitp 25 event) (logandc2 event #x02000000)
             (let* ((base (logand event #x3fffff)) (down (el-simple-case base t (el-current-cases))))
               (unless (= base down) (logior down (logand event #xfc00000))))))
        ((symbolp event)
         (let ((parts (el-event-parts event)))
           (when (logbitp 25 (second parts))
             (el-modified-event (first parts) (logandc2 (second parts) #x02000000)))))))

(defun editor-input-sequence (keys event remaps prompt)
  (let* ((head (and (consp event) (symbolp (car event)) (car event)))
         (kind (and head (el-get head (el-intern "event-kind"))))
         (posn (and head (el-key-event-start event)))
         (area (and (consp posn) (consp (cdr posn)) (second posn)))
         (prefix (and (symbolp area)
                      (or (and (consp posn) (eq kind (el-intern "touchscreen")))
                          (and area (or (eq kind (el-intern "mouse-click"))
                                        (member (el-symbol-name area) '("menu-bar" "tab-bar" "tool-bar")
                                                :test #'equal))))))
         (next (concatenate 'vector keys (if prefix (vector area event) (vector event)))))
    (multiple-value-bind (mapped binding pending replay original) (editor-remap-keys next remaps prompt)
      (let* ((index (1- (length mapped))) (last (when (>= index 0) (aref mapped index)))
             (lower (and (not pending) (null binding)
                         (editor-variable "translate-upper-case-key-bindings")
                         (editor-unshift-key last))))
        (when lower
          (setf (aref mapped index) lower)
          ;; S-backspace can be translated via backspace to DEL.
          (when (symbolp last)
            (editor-reset-remap (aref remaps 1) 0)
            (editor-reset-remap (aref remaps 2) 0))
          (multiple-value-setq (mapped binding pending replay original)
            (editor-remap-keys mapped remaps prompt)))
        (values mapped pending (or replay lower prefix) (and lower last) binding original)))))

(defun editor-read-key-sequence (vector prompt continue-echo dont-downcase-last switch-frame-ok
                                 command-loop &optional first)
  (editor-input-prompt prompt)
  (unless continue-echo (setq *editor-keys* #()))
  (setq *editor-raw-keys* #() *editor-single-start* (length *editor-keys*))
  (editor-set "last-nonmenu-event" nil)
  (let ((keys #()) (before *editor-keys*) (remaps (editor-remaps)) (display first)
        delayed shifted command source)
    (progv (mapcar #'el-intern '("input-method-exit-on-first-char" "input-method-use-echo-area"))
           (if command-loop '(nil nil) '(t t))
      (loop
        (multiple-value-bind (event fresh)
            (if first (values (prog1 first (setq first nil)) t)
                (editor-read-event (zerop (length keys)) nil t nil t))
          (cond ((null event) (setq keys #()) (return))
                ((and display (eq event *editor-display-event*))
                 (editor-cancel) (setq keys #()) (return))
                ((and (consp event) (symbolp (car event))
                      (eq (el-get (car event) (el-intern "event-kind")) (el-intern "switch-frame"))
                      (or (not switch-frame-ok) (plusp (length keys))))
                 (setq delayed event))
                (t
                 (when (and display (eql event 7) (plusp (length keys)))
                   (editor-cancel)
                   (setq keys #() remaps (editor-remaps) shifted nil))
                 (setq *editor-raw-keys* (concatenate 'vector *editor-raw-keys* (vector event)))
                 (multiple-value-bind (next pending replay lower binding original)
                     (editor-input-sequence keys event remaps prompt)
                   (when next
                     (setq keys next)
                     (cond (replay (setq *editor-keys* (concatenate 'vector before keys)))
                           ((or fresh (zerop (length *editor-keys*)))
                            (setq *editor-keys* (concatenate 'vector *editor-keys* (vector event)))))
                     (setq *editor-single-start* (max 0 (- (length *editor-keys*) (length keys))))
                     (when lower
                       (if (or pending (and binding (not dont-downcase-last)))
                           (setq shifted t)
                           (when (plusp (length keys)) (setf (aref keys (1- (length keys))) lower))))
                     (unless pending
                       (setq command binding source original)
                       (return))
                     (when display
                       (setq *editor-prefix* (editor-prefix-description (when (plusp (length keys)) keys)))
                       (when *editor-echoing-keys* (editor-echo-prefix))))))))))
    (when delayed (setq *editor-switch-frame* delayed))
    (when shifted (editor-set "this-command-keys-shift-translated" t))
    (values (if vector keys (editor-event-array keys)) command source)))

(def-el "read-key-sequence" (prompt &optional continue-echo dont-downcase-last switch-frame-ok
                                     command-loop disable-text-conversion)
  (declare (ignore disable-text-conversion))
  (editor-read-key-sequence nil prompt continue-echo dont-downcase-last switch-frame-ok command-loop))
(def-el "read-key-sequence-vector" (prompt &optional continue-echo dont-downcase-last switch-frame-ok
                                            command-loop disable-text-conversion)
  (declare (ignore disable-text-conversion))
  (editor-read-key-sequence t prompt continue-echo dont-downcase-last switch-frame-ok command-loop))

(defun editor-report-command-error (condition caller &optional context)
  (let ((handler (editor-variable "command-error-function")))
    (if (and handler (typep condition 'elisp-error))
        (el-funcall handler (el-error-descriptor condition) context caller)
        (setq *editor-echo* (princ-to-string condition)))))

;; A fresh command loop runs the previous command's post-command-hook
;; before reading its first key, including after a command error.
(defun editor-enter-command-loop ()
  (editor-set "last-prefix-arg" nil)
  (setq *editor-keys* #() *editor-single-start* 0)
  (editor-finish-command))

(defun editor-recursive-command-error (condition)
  (let ((symbol (el-error-symbol condition)))
    (unless (el-condition-p symbol (el-intern "minibuffer-quit"))
      (editor-set "executing-kbd-macro" nil))
    (editor-set "prefix-arg" nil)
    (editor-set "last-prefix-arg" nil)
    (editor-report-command-error condition (unless (el-condition-p symbol (el-intern "quit"))
                                             (editor-variable "this-command")) "")
    (editor-enter-command-loop)))

(defun editor-execute-sequence (&optional first recursive)
  ;; Only recursive edits and keyboard macros start their read here.
  ;; The display has already waited for FIRST.
  (unless first (editor-begin-command-read))
  (setq *editor-echoing-keys* nil)
  (multiple-value-bind (keys command original) (editor-read-key-sequence t nil nil nil t t first)
    ;; keyboard.c counts each completed read, including the read
    ;; that discovers the end of a macro iteration.
    (when (or (plusp (length keys)) (editor-variable "executing-kbd-macro"))
      (editor-count-input "num-input-keys"))
    (when (plusp (length keys))
      (let ((last (aref keys (1- (length keys)))))
        (when (and (null command) (> (length keys) 1)
                   (or (el-eq last (editor-variable "help-char"))
                       (el-matching-tail (editor-variable "help-event-list")
                                         (lambda (key) (el-eq key last)))))
          (setq command (editor-variable "prefix-help-command") original command))
        ;; Only the nested command handles its own errors. End of input
        ;; and interruptions of the display's reader must still unwind.
        (if recursive
            (handler-case (editor-perform-command command original last)
              (elisp-error (c) (editor-recursive-command-error c)))
            (editor-perform-command command original last))
        t))))

;; Recursive edits share the caller's input stream, including the
;; current position in a keyboard macro.
(defun editor-command-loop (&optional recursive)
  (editor-enter-command-loop)
  (loop do (el-set-buffer (editor-window-buffer))
        while (editor-execute-sequence nil recursive)))

(def-el "mirimacs--command-loop" ()
  ;; Nested command loops use the ordinary Elisp command definitions.
  (let ((*editor-dispatching* nil) (*editor-redisplaying* nil))
    (editor-set "prefix-arg" nil)
    (editor-command-loop t)))

(def-el "execute-kbd-macro" (macro &optional count loopfunc)
  (let ((keys (el-indirect macro)) (repeat (editor-prefix-number count)))
    (unless (or (el-string-p keys) (el-character-vector-p keys))
      (el-error "Keyboard macros must be strings or vectors"))
    (unwind-protect
         (progv (mapcar #'el-intern '("executing-kbd-macro" "executing-kbd-macro-index" "real-this-command"))
                (list keys 0 (editor-variable "real-this-command"))
           (loop
             (editor-set "executing-kbd-macro" keys)
             (editor-set "executing-kbd-macro-index" 0)
             (editor-set "prefix-arg" nil)
             (when (and loopfunc (not (el-funcall loopfunc))) (return))
             (editor-command-loop)
             (when (or (zerop (decf repeat)) (eq (editor-variable "executing-kbd-macro") t))
               (return))))
      (el-run-hook (el-intern "kbd-macro-termination-hook") nil))))

(def-el "start-kbd-macro" (append &optional no-exec)
  (when (editor-variable "defining-kbd-macro") (el-error "Already defining kbd macro"))
  (let ((keys (and append (editor-variable "last-kbd-macro"))))
    (when (and append (not (or (el-string-p keys) (el-character-vector-p keys))))
      (el-wrong-type "arrayp" keys))
    ;; Old string macros use the high bit for Meta.
    (setq *editor-macro-events*
          (when append
            (loop for index downfrom (1- (length keys)) to 0
                  for event = (el-aref keys index)
                  collect (if (and (el-string-p keys) (logbitp 7 event))
                              (logior #x8000000 (logandc2 event #x80)) event)))
          *editor-macro-committed* *editor-macro-events*)
    (when (and append (not no-exec))
      (el-funcall (el-intern "execute-kbd-macro") keys 1)))
  (el-funcall (el-intern "message") (if append "Appending to kbd macro..." "Defining kbd macro..."))
  (editor-set "defining-kbd-macro" t)
  nil)

(def-el "end-kbd-macro" (&optional repeat loopfunc)
  (unless (editor-variable "defining-kbd-macro") (el-error "Not defining kbd macro"))
  (unless (or (null repeat) (typep repeat 'fixnum)) (el-wrong-type "fixnump" repeat))
  (editor-end-recording)
  (el-funcall (el-intern "message") "Keyboard macro defined")
  (when (and repeat (or (zerop repeat) (> repeat 1)))
    (el-funcall (el-intern "execute-kbd-macro") (editor-variable "last-kbd-macro")
                (if (zerop repeat) repeat (1- repeat)) loopfunc))
  nil)

(def-el "call-last-kbd-macro" (&optional prefix loopfunc)
  (let ((keys (editor-variable "last-kbd-macro")))
    (editor-set "this-command" (editor-variable "last-command"))
    (editor-set "real-this-command" keys)
    (when (editor-variable "defining-kbd-macro")
      (el-error "Can't execute anonymous macro while defining one"))
    (unless keys (el-error "No kbd macro has been defined"))
    (el-funcall (el-intern "execute-kbd-macro") keys prefix loopfunc)
    (editor-set "this-command" (editor-variable "last-command")))
  nil)

;; Apply the terminal table before recording a real keystroke or
;; passing it to an input method. Requeued events bypass this table.
(defun editor-keyboard-event (event)
  (let ((table (editor-variable "keyboard-translate-table")))
    (if (and (typep event '(integer 0 *))
             (or (and (el-char-table-p table) (el-character-key-p event))
                 (and (or (el-string-p table) (el-character-vector-p table))
                      (< event (length table)))))
        (or (el-aref table event) event)
        event)))

(defun editor-key (key)
  (editor-set "input-method-previous-message" (when (plusp (length *editor-echo*)) *editor-echo*))
  (setq *editor-echo* "")
  (let ((raw (editor-event key)))
    (when *editor-composing* (return-from editor-key (editor-send-input raw)))
    (let* ((event (editor-keyboard-event raw))
           (method (and (not *editor-prompt*) (zerop (length *editor-keys*)) (editor-input-method event))))
      (editor-record-key event)
      (if method (editor-send-input event method)
          (editor-handle-key event (if (el-eq raw event) key (el-single-key-description event)))))))

(defun editor-handle-key (event key)
  (when (equal key "C-g") (editor-cancel))
  (editor-set "last-input-event" event)
  (editor-call-with-input (lambda () (editor-execute-sequence event))))

(defvar *editor-touch-events*
  '("touchscreen-begin" "touchscreen-update" "touchscreen-end" "touchscreen-cancel"))

(defvar *editor-mouse-events* '("down-mouse-1" "point" "mouse-2" "mouse-3" "mouse-movement" "drag-mouse-1"))

(def-el "internal--track-mouse" (bodyfun)
  "Call BODYFUN with mouse movement events enabled."
  (let ((track (el-intern "track-mouse")))
    (progv (list track) (list (el-binding-value track t))
      (el-funcall bodyfun))))

;; Neither text display can query the pointer between events. Supply
;; the selected frame and unknown coordinates, as on a GNU terminal.
;; A terminal package can provide a position through the normal hook.
(el-defvar (el-intern "mouse-position-function") nil)
(defun editor-query-mouse ()
  (let ((hook (editor-variable "mouse-position-function"))
        (position (list *editor-frame* nil)))
    (if hook (el-funcall hook position) position)))

(def-el "mouse-position" () (editor-query-mouse))
(def-el "mouse-pixel-position" () (editor-query-mouse))
(def-el "mouse-position-in-root-frame" ()
  ;; The text frame is its own root. GNU reports the origin when the
  ;; terminal has a frame but no pointer coordinates.
  (let ((pos (editor-query-mouse)))
    (when (and (consp pos) (eq (car pos) *editor-frame*) (consp (cdr pos)))
      (cons (or (cadr pos) 0) (or (cddr pos) 0)))))

(defun editor-mouse-reader ()
  (when (and *editor-composing* (not *editor-prompt*))
    (let ((wait (editor-input-waiting *editor-composing*)))
      (cond ((consp wait) (car wait))
            ((eq wait :sequence) :sequence)))))

(defun editor-drain-events (&optional kind)
  (when *editor-composing*
    (editor-finish-input *editor-composing* nil)
    (let ((deadline (editor-read-deadline)))
      (when (and deadline kind (not (equal kind "timer")) (>= (get-internal-real-time) deadline))
        (editor-send-input *editor-timer-event*)))
    (when (and *editor-composing* kind
               (not (member kind *editor-touch-events* :test #'equal))
               (not (and *editor-prompt*
                         (member kind '("text" "point" "mouse-2" "mouse-3" "mouse-movement" "drag-mouse-1" "echo-area")
                                 :test #'equal)))
               (not (and (editor-mouse-reader)
                         (member kind *editor-mouse-events* :test #'equal)))
               (not (member kind '("key" "resize" "down-mouse-1" "echo-keys" "timer" "export" "wheel"
                                   "window-width" "window-height" "window-click") :test #'equal)))
      ;; Paste and mouse actions terminate the current sequence as an
      ;; unbound key would. A method can return the key through the
      ;; normal unread queue. Its display action runs in editor-accept.
      (editor-send-input *editor-display-event*)
      (when *editor-composing* (editor-send-input nil))))
  (loop for event = (unless *editor-composing*
                      (editor-read-event (and (not *editor-prompt*) (zerop (length *editor-keys*)))))
        while event unless (eq event *editor-display-event*)
        do (editor-handle-key event (el-single-key-description event))))

(defun editor-mouse-position (coordinates &optional help)
  (let* ((separator (or (position #\, coordinates) (el-error "Missing column")))
         (edge (position #\, coordinates :start (1+ separator)))
         (row (parse-integer coordinates :end separator))
         (column (parse-integer coordinates :start (1+ separator) :end edge))
         (x (if edge (parse-integer coordinates :start (1+ edge)) 0))
         (win (find-if (lambda (w) (and (= x (el-window-x w))
                                         (<= 0 (- row (el-window-y w))
                                             (1- (if help (el-window-height w) (editor-body-height w))))))
                       (editor-leaves))))
    (unless (and win (<= 0 column))
      (el-error "Outside the viewport"))
    (when (= (- row (el-window-y win)) (editor-body-height win))
      (return-from editor-mouse-position
        (editor-position-list win nil column (- row (el-window-y win)) 0 (el-intern "mode-line"))))
    (el-with-thread-buffer ((editor-window-buffer win))
      (let* ((y (- row (el-window-y win)))
             (top (editor-window-top win))
             (line (+ top y))
             (clip (el-line-clip line (editor-line-hscroll win line)))
             (pos (min (el-line-bound line t)
                       (+ (el-line-bound line nil) (or (first clip) 0) column))))
        (editor-position-list win pos column y (get-internal-real-time))))))

(defun editor-mode-fields (name)
  ;; Fixed display ranges, with the corresponding GNU mode-line construct
  ;; and character offset within its expansion. Format only on demand.
  (list '(0 1 "mode-line-modified" 0)
        '(1 2 "mode-line-modified" 1)
        (list 4 (+ 4 (length name)) "mode-line-buffer-identification" 0)))

(defun editor-mode-hit (win index)
  (el-with-thread-buffer ((editor-window-buffer win))
    (loop for (start end field base) in (editor-mode-fields (el-buffer-name *el-buffer*))
          when (and (<= start index) (< index end)) do
            (let ((text (editor-format-mode-line (el-intern field) nil win))
                  (at (+ base (- index start))))
              (when (< at (length text)) (return (cons text at)))))))

(defun editor-position-help (position)
  (let* ((win (first position)) (pos (second position))
         (mode (eq pos (el-intern "mode-line")))
         (hit (when mode (editor-mode-hit win (car (third position)))))
         (index (if mode (cdr hit) pos))
         (entry (when index
                  (el-get-char-property index (el-intern "help-echo") (or (car hit) win) nil t)))
         (help (car entry)))
    (cond ((el-string-p help) help)
          ((el-function-p help)
           (el-funcall help win (or (car hit) (cdr entry) *el-buffer*) index))
          (help (eval-form help t))
          (mode
           (let ((default (editor-variable "mode-line-default-help-echo")))
             (if (el-function-p default) (el-funcall default win) default))))))

(defun editor-help-echo (coordinates)
  ;; Query only the hovered character. Like keyboard.c:show_help_echo,
  ;; pass the actual string, overlay or buffer and evaluate forms lexically.
  (let* ((position (editor-mouse-position coordinates t))
         (win (first position))
         (*editor-dispatching* nil) (*editor-redisplaying* t) (*editor-echo* *editor-echo*)
         (*el-match-data* *el-match-data*) (*el-match-buffer* *el-match-buffer*))
    (el-with-thread-buffer ((editor-window-buffer win))
      (let* ((buffer *el-buffer*) (goal (el-buffer-goal buffer))
             (scroll (el-intern "point-before-scroll")))
        ;; Both the callback and restoring point can end a scroll series
        ;; or reset the preferred column for vertical motion.
        (progv (list scroll) (list (el-binding-value scroll (el-value scroll)))
          (let ((saved (el-copy-marker (el-point))))
            (unwind-protect
                 (let ((text (editor-position-help position)))
                   (when (and (el-string-p text) (plusp (el-length text)))
                     (el-display-string
                      (if (el-get-text-property 0 (el-intern "help-echo-inhibit-substitution") text)
                          text (el-funcall (el-intern "substitute-command-keys") text)))))
              (el-restore-excursion saved)
              (setf (el-buffer-goal buffer) goal))))))))

(defun editor-touch-event (event)
  ;; touch-screen.el sets up function-key-map.  Its translation
  ;; function reads subsequent contacts through read-event and emits
  ;; mouse and gesture commands through the regular key reader.
  (el-require (el-intern "touch-screen"))
  (if *editor-composing*
      (editor-send-input event)
      (progn
        (when *editor-prompt* (editor-cancel))
        (setq *editor-echo* "")
        (editor-record-key event)
        (editor-handle-key event nil))))

(defun editor-mouse-event (name start &optional end)
  (let ((type (el-intern name)))
    (el-put type (el-intern "event-kind") (el-intern "mouse-click"))
    (list type start (or end 1))))

(defun editor-drag-edge (win horizontal edge)
  ;; The host follows the pointer across windows. Use the actual edge
  ;; on each report, since window.el can clamp a move or resize siblings.
  (let* ((position (if horizontal (+ (el-window-x win) (el-window-width win))
                       (+ (el-window-y win) (el-window-height win))))
         (limit (if horizontal *editor-columns* (el-window-y (el-frame-minibuffer *editor-frame*))))
         (delta (- edge position)))
    (when (and (< position limit) (<= 0 edge limit) (not (zerop delta)))
      (handler-case
          (el-funcall (el-intern "adjust-window-trailing-edge") win delta horizontal t)
        ;; A further move against an already reached minimum is normal.
        (elisp-error (c)
          (unless (eq (el-error-symbol c) (el-intern "user-error")) (error c)))))))

(defun editor-window-click (win x y index button)
  (let* ((col (- x (el-window-x win))) (row (- y (el-window-y win)))
         ;; A painted vertical divider continues across the mode line.
         (area (if (and (= col (1- (el-window-width win))) (< (1+ x) *editor-columns*))
                   (el-intern "vertical-line") (editor-cell-area win col row))))
    (when (and (<= 0 index)
               (or (eq area (el-intern "mode-line")) (eq area (el-intern "vertical-line"))))
      (let ((pos (editor-position-list win nil col row (get-internal-real-time) area)))
        (when (eq area (el-intern "mode-line"))
          (setf (fifth pos) (editor-mode-hit win index)))
        (let ((event (editor-mouse-event button pos)))
          (cond ((editor-mouse-reader) (editor-send-input event))
                ((not *editor-composing*)
                 (editor-cancel)
                 (setq *editor-echo* "")
                 (editor-record-key event)
                 (editor-handle-key event nil))))))))

(defun editor-window-event (kind value)
  (let* ((a (position #\, value))
         (b (and a (position #\, value :start (1+ a))))
         (click (equal kind "window-click"))
         (c (and click b (position #\, value :start (1+ b))))
         (button (when c (subseq value (1+ c)))))
    (unless (and b (or (not click) (member button '("mouse-1" "mouse-2" "mouse-3" "C-mouse-2")
                                            :test #'equal)))
      (el-error "Invalid window event: ~A" value))
    (let* ((x (parse-integer value :end a)) (y (parse-integer value :start (1+ a) :end b))
           (n (parse-integer value :start (1+ b) :end c))
           (win (editor-window-at x y)))
      ;; Ignore reports from geometry superseded by a command or resize.
      (when (and win (not (editor-mini-p win)) (not *editor-prompt*))
        (cond (click (editor-window-click win x y n button))
              ((and (= x (el-window-x win)) (= y (el-window-y win)))
               (editor-drag-edge win (equal kind "window-width") n)))))))

(defun editor-mouse (kind coordinates)
  ;; Both displays supply character offsets in the displayed logical
  ;; lines. Resolve buffer positions here, including an inactive window's
  ;; own start. Only the completed gesture runs a mouse command.
  (let* ((split (position #\; coordinates))
         (start (editor-mouse-position (subseq coordinates 0 split)))
         (end (when split (editor-mouse-position (subseq coordinates (1+ split)))))
         (win (car start))
         (reader (editor-mouse-reader))
         (press (equal kind "down-mouse-1"))
         (button (if (equal kind "point") "mouse-1" kind)))
    (unless (if (member kind '("mouse-movement" "drag-mouse-1") :test #'equal)
                (eq win (car end)) (null end))
      (el-error "Invalid mouse gesture"))
    ;; A pending key sequence owns its button events. An unbound
    ;; press is dropped by the reader, preserving the prefix until
    ;; the release. Only a tracking reader receives motion reports,
    ;; which carry the current position, not the drag's anchor.
    (when reader
      (cond ((not (equal kind "mouse-movement"))
             (editor-send-input (editor-mouse-event button start end)))
            ((eq reader :tracking)
             (editor-send-input (list (el-intern kind) end))))
      (return-from editor-mouse nil))
    (when press
      ;; The displays track drags. Let mouse.el see the button press
      ;; through key-translation-map to time link clicks itself.
      (let ((event (editor-mouse-event kind start)))
        (editor-set "last-input-event" event)
        (editor-remap-keys (vector event) (editor-remaps) nil t))
      (return-from editor-mouse nil))
    (editor-cancel)
    ;; Dismissing a prompt may also have removed its completions window.
    (unless (editor-live-window-p win) (return-from editor-mouse nil))
    (setq *editor-echo* "")
    (if (equal kind "mouse-movement")
        (progn
          (unless (eq win (editor-window)) (editor-select-window win))
          (el-set-mark (second start))
          (el-goto (second end)))
        (let ((event (editor-mouse-event button start end)))
          ;; Only button 1 replaces the drag preview.  Other bindings
          ;; (notably mouse-save-then-kill) need the existing region.
          (when (member kind '("point" "drag-mouse-1") :test #'equal)
            (el-funcall (el-intern "deactivate-mark")))
          (editor-record-key event)
          (editor-handle-key event nil)))))

(defun editor-touch-point (value start end time)
  (let* ((a (position #\, value :start start :end end))
         (b (and a (position #\, value :start (1+ a) :end end))))
    (unless b (el-error "Invalid touch point: ~A" (subseq value start end)))
    (let ((id (parse-integer value :start start :end a))
          (x (parse-integer value :start (1+ a) :end b))
          (y (parse-integer value :start (1+ b) :end end)))
      (cons id (editor-frame-position x y time)))))

(defun editor-touch (kind value)
  ;; Each motion includes the current positions of all contacts. Resolve
  ;; them against the same window layout, even after a scroll or split.
  (let ((time (get-internal-real-time)))
    (editor-touch-event
     (if (equal kind "touchscreen-update")
         (list (el-intern kind)
               (loop for start = 0 then (1+ end)
                     for end = (position #\; value :start start)
                     collect (editor-touch-point value start end time)
                     while end))
         (let ((point (editor-touch-point value 0 nil time)))
           (if (equal kind "touchscreen-begin")
               (list (el-intern kind) point)
               (list (el-intern "touchscreen-end") point (equal kind "touchscreen-cancel"))))))))

(defun editor-accept (kind value name home)
  (cond ((equal kind "timer")
         (if *editor-composing* (editor-send-input *editor-timer-event*) (el-wait-with-timers 0)))
        ((equal kind "close")
         ;; A native window close must reach the same unsaved-buffer
         ;; check even during a prefix or after rebinding C-x C-c.
         (editor-cancel)
         (editor-call-with-input (lambda () (el-funcall (el-intern "mirimacs--quit")))))
        ((equal kind "key") (editor-key value))
        ((member kind *editor-touch-events* :test #'equal) (editor-touch kind value))
        ((equal kind "echo-keys")
         (when (and (plusp (length value)) (equal value *editor-prefix*) (equal *editor-echo* ""))
           (editor-echo-prefix)))
        ((and (equal kind "text") *editor-prompt* *editor-composing*)
         (editor-send-input value))
        ((and (equal kind "text") (not *editor-prompt*) (editor-variable "isearch-mode"))
         ;; Route bracketed paste and committed browser text through the
         ;; Isearch keymap, just as GNU Emacs does for terminal paste.
         (when (plusp (length value))
           (editor-handle-key (list (el-intern "xterm-paste") value) nil)))
        ((equal kind "text")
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
           (editor-set "last-command" (el-intern "yank"))
           (editor-begin-command-read)))
        ((member kind *editor-mouse-events* :test #'equal)
         (when (or (not *editor-composing*) (editor-mouse-reader))
           ;; The resumable key reader runs on another thread. Share the
           ;; selection only during this dispatch, outside recorded events.
           (if (and (equal kind "mouse-2") (plusp (length name)))
               (unwind-protect
                    (progn (editor-set "mirimacs--primary-selection" name)
                           (editor-mouse kind value))
                 (editor-set "mirimacs--primary-selection" nil))
               (editor-mouse kind value))))
        ((member kind '("window-width" "window-height" "window-click") :test #'equal)
         (editor-window-event kind value))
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
         (editor-post-command)
         (editor-set "last-command" nil))
        ((equal kind "start")
         (editor-set "before-init-time" (el-time-convert nil nil))
         (el-reset-viewport)
         (editor-cancel)
         (setq *editor-echo* "" *editor-home* home *editor-quit* nil)
         (el-set-process-home *editor-home*)
         (editor-set "default-directory" (editor-as-directory value))
         ;; A relative HOME is anchored at startup, even when a buffer
         ;; subsequently changes default-directory.
         (editor-set "command-line-default-directory" (editor-variable "default-directory"))
         (editor-set "user-emacs-directory"
                     (editor-expand (miricl:target-case
                                      (:node "~/.mirimacs.d/")
                                      (:browser "~/.emacs.d/"))))
         (el-funcall (el-intern "mirimacs--initialize-paths"))
         (when (el-string-equal (el-buffer-name *el-buffer*) "*scratch*")
           (el-funcall (el-intern "mirimacs--initialize-scratch")))
         (editor-note-display *el-buffer*)
         (editor-set "after-init-time" (el-time-convert nil nil))
         (when (plusp (length name))
           (editor-visit name)
           (editor-post-command)))
        ((not (member kind '("export" "resize") :test #'equal))
         (el-error "Unknown editor event ~A" kind))))

(defun editor-region (row col clips top)
  ;; Send two endpoints, even when the mark is outside the viewport.
  ;; The host can highlight a range without changing the saved text.
  (let ((mark (and (editor-variable "mark-active") (editor-variable "transient-mark-mode")
                   (el-marker-position (el-buffer-mark *el-buffer*)))))
    (when (and mark (/= mark (el-point)))
      (let* ((line (el-line-index (el-current-text) (1- mark)))
             (y (- line top))
             (x (- mark (el-line-bound line nil) (el-clip-offset clips y))))
        (if (< mark (el-point))
            (el-js-object "fromRow" y "from" x "toRow" row "to" col)
            (el-js-object "fromRow" row "from" col "toRow" y "to" x))))))

;; The mode lines are always redrawn. face-remap.el also calls this
;; after modifying an existing mapping in place.
(def-el "force-mode-line-update" (&optional all)
  (when (and *el-view* (el-view-remapping *el-view*)) (el-reset-viewport))
  all)

(defun editor-tab-width ()
  ;; GNU Emacs buffer.h sanitize_tab_width.
  (let ((width (editor-variable "tab-width")))
    (if (typep width '(integer 1 1000)) width 8)))

;; The two displays already share tab, control and wide glyph widths.
;; Redisplay uses the same measurement for horizontal scrolling.
(js:define-import editor-cells ("mirimacs" "cells") (:string :i32) :number)
(defun editor-current-column ()
  (values (el-scan-column (el-point))))
(el-primitives ("current-column" () editor-current-column))

(defun editor-indent-from (from target)
  (let* ((width (editor-tab-width))
         (tabs (if (editor-variable "indent-tabs-mode") (- (floor target width) (floor from width)) 0))
         (spaces (if (plusp tabs) (mod target width) (- target from))))
    (when (plusp tabs) (el-insert-char 9 tabs t))
    (when (plusp spaces) (el-insert-char 32 spaces t))
    target))

(def-el "indent-to" (column &optional minimum)
  (unless (typep column 'fixnum) (el-wrong-type "fixnump" column))
  (when (and minimum (not (typep minimum 'fixnum))) (el-wrong-type "fixnump" minimum))
  (let ((from (editor-current-column)))
    (editor-indent-from from (max column from (+ from (or minimum 0))))))

(defun editor-colors (face cache win)
  ;; Relative remappings and window filters apply only in this patch.
  (multiple-value-bind (color known) (gethash face cache)
    (if known color
        (setf (gethash face cache)
              (el-funcall (el-intern "mirimacs--display-face") face win)))))

(defun editor-display-patch (frame lines first top clips win)
  (when (plusp (length lines))
    (let* ((text (el-current-text))
           (hover (editor-variable "mirimacs--canvas"))
           (layers (el-overlay-display-runs (el-line-bound first nil)
                                            (el-line-bound (+ first (length lines) -1) t) win hover)))
      (when (or layers (el-text-properties text))
        (let ((cache (make-hash-table :test 'eq)) styles present hits)
          (loop for line across lines for n from first
                for start = (+ (el-clip-offset clips (- n top)) (el-line-bound n nil))
                do (let (runs targets last group)
                     (setq layers
                           (el-map-display-runs
                            text start (+ start (length line)) layers hover
                            (lambda (a b face mouse pointer help)
                              (let ((color (and face (editor-colors face cache win))))
                                (when color
                                  (push (el-to-js (- a start)) runs)
                                  (push (el-to-js (- b start)) runs)
                                  (push (el-to-js color) runs)))
                              ;; A face or help boundary need not break mouse highlighting.
                              ;; Ship only the presence of help. Evaluating it can run Lisp.
                              (unless (eq mouse last)
                                (setq last mouse group (and mouse (- a start))))
                              (when (or mouse pointer help)
                                (let ((shape (and pointer (el-symbol-p pointer)
                                                  (el-symbol-name (el-check-symbol pointer)))))
                                  (push (el-to-js (- a start)) targets)
                                  (push (el-to-js (- b start)) targets)
                                  (push (el-to-js group) targets)
                                  (push (el-to-js shape) targets)
                                  (push (el-to-js (not (null help))) targets))))))
                     (when targets
                       (unless hits (setq hits (make-array (length lines) :initial-element nil)))
                       (setf (aref hits (- n first)) (apply #'js:array (nreverse targets))))
                     (when runs (setq present t))
                     (push (apply #'js:array (nreverse runs)) styles)))
          (when hits
            (js:define-data-property frame "hover" (apply #'js:array (map 'list #'el-to-js hits))))
          (when present (js:define-data-property frame "faces" (apply #'js:array (nreverse styles)))))))))

(defun editor-fontify (start end)
  (when (and (< start end) (editor-variable "font-lock-mode"))
    (el-funcall (el-intern "mirimacs--fontify") start end)))

(defun editor-window-indicators (frame win top count offset lines clips)
  (multiple-value-bind (left right sides width) (editor-display-margins win)
    (when (plusp left) (js:define-data-property frame "leftMargin" (el-to-js left)))
    (when (plusp right) (js:define-data-property frame "rightMargin" (el-to-js right)))
    (when sides
      (let ((begin (= top (el-first-accessible-line)))
            (end (> (+ top count) (el-last-accessible-line))))
        (js:define-data-property
         frame "fringe" (el-js-object "first" (if begin (first sides) (third sides))
                                      "last" (if end (second sides) (fourth sides))
                                      "begin" begin "end" end))))
    (when (editor-variable "indicate-empty-lines")
      (js:define-data-property frame "emptyLines" (el-to-js t)))
    ;; Only a full-width scalar slice needs a suffix check. Do this on
    ;; the damage interval, never by fetching the rest of a long line.
    (let ((overflow nil))
      (loop for line across lines for row from offset for n = (+ top row)
            when (and (= width (length line))
                      (< (+ (el-line-bound n nil) (el-clip-offset clips row) width)
                         (el-line-bound n t)))
              do (unless overflow (setq overflow (make-array (length lines) :initial-element nil)))
                 (setf (aref overflow (- row offset)) t))
      (when overflow
        (js:define-data-property frame "overflow" (apply #'js:array (map 'list #'el-to-js overflow)))))))

(defun editor-display-prompt (frame prompt)
  ;; Property positions in the combined echo string count Emacs
  ;; characters. The display clips and maps them to its own grid.
  (let ((mini (el-frame-minibuffer *editor-frame*))
        (cache (make-hash-table :test 'eq)) (base 0) runs)
    (el-with-thread-buffer ((editor-window-buffer mini))
      (dolist (text (list (editor-prompt-label prompt) (editor-prompt-input prompt)))
        (el-map-property-runs
         (el-object-runs text) 0 (length text)
         (lambda (start end plist)
           (let* ((face (el-lookup-char-property plist (el-intern-literal "face")))
                  (color (and face (editor-colors face cache mini))))
             (when color
               (push (el-to-js (+ base start)) runs)
               (push (el-to-js (+ base end)) runs)
               (push (el-to-js color) runs)))))
        (incf base (length text))))
    (when runs
      (js:define-data-property frame "echoFaces" (apply #'js:array (nreverse runs))))))

(defun editor-window-frame (win active export prepare)
  (editor-auto-hscroll win)
  (multiple-value-bind (lines row col line left top offset count clips)
      (el-viewport (editor-body-height win) (editor-body-width win) prepare (el-window-left win)
                   (or (editor-hscroll-other-lines win)
                       (and (or (not (editor-variable "auto-hscroll-mode"))
                                (el-window-hscroll-point win))
                            (el-window-left win)))
                   (editor-start-marker win))
    ;; Keep the previous window-end until the viewport has been prepared.
    (setf (el-window-end-offset win)
          (- (1+ (el-text-size (el-current-text))) (el-line-bound (+ top count) nil)))
    (let* ((prompt (and active *editor-prompt*))
           (label (when prompt (editor-prompt-label prompt)))
           (name (el-display-string (el-buffer-name *el-buffer*)))
           (mode (editor-variable "mode-name"))
           (frame
             (el-js-object
              "lines" (apply #'js:array (map 'list #'el-to-js lines))
              "top" top "offset" offset "count" count
              "tabWidth" (editor-tab-width)
              "row" (if prompt (el-window-height win) row)
              "column" (if prompt (+ (length label) (editor-prompt-cursor prompt)) col)
              "region" (and active (editor-region row col clips top))
              "mode" (format nil "~A~A  ~A    L~D C~D    (~A)"
                             (editor-mode-field #\* win) (editor-mode-field #\+ win)
                             name line (+ left col) (if (consp mode) (car mode) mode))
              "echo" (if prompt
                         (concatenate 'string (el-display-string label)
                                      (el-display-string (editor-prompt-input prompt)))
                         (el-display-string *editor-echo*))
              "quit" *editor-quit*)))
      (when prompt (editor-display-prompt frame prompt))
      (editor-window-indicators frame win top count offset lines clips)
      (when (el-window-parent win)
        (js:define-data-property frame "x" (el-to-js (el-window-x win)))
        (js:define-data-property frame "y" (el-to-js (el-window-y win)))
        (js:define-data-property frame "width" (el-to-js (el-window-width win)))
        (js:define-data-property frame "height" (el-to-js (el-window-height win))))
      (when (and active (el-window-cursor-hidden (if prompt (el-frame-minibuffer *editor-frame*) win)))
        (js:define-data-property frame "cursorHidden" (el-to-js t)))
      ;; The display owns the wait for the next event. Once the first
      ;; pause expires, echo further keys in this sequence immediately.
      (when (and active (not prompt) (plusp (length *editor-prefix*)) (equal *editor-echo* ""))
        (let ((delay (editor-variable "echo-keystrokes")))
          (when (and (realp delay) (plusp delay))
            (js:define-data-property frame "keyEcho" (el-to-js *editor-prefix*))
            (js:define-data-property frame "echoDelay" (el-to-js (* 1000 delay))))))
      (when (and active *editor-bell*)
        (js:define-data-property frame "bell" (el-to-js t))
        (setq *editor-bell* nil))
      (when clips
        (js:define-data-property
         frame "clips" (apply #'js:array
                              (loop for clip across clips
                                    collect (js:array (el-to-js (or (second clip) 0))
                                                      (el-to-js (or (third clip) 0)))))))
      (editor-display-patch frame lines (+ top offset) top clips win)
      (when (editor-variable "mirimacs--canvas")
        ;; The desktop matches this opaque handle to the exact guest.
        ;; Two buffers can visit the same address independently.
        (let ((view (editor-variable "mirimacs-web--view")))
          (when view
            (js:define-data-property frame "webView" (el-to-js view))
            (when (and active (not prompt) (not *editor-composing*)
                       (zerop (length *editor-prefix*))
                       (not (editor-variable "prefix-arg"))
                       (not (editor-variable "isearch-mode")))
              (js:define-data-property frame "webInput" (el-to-js t)))))
        (js:define-data-property
         frame "modeFields" (apply #'js:array
                                   (loop for (start end) in (editor-mode-fields name)
                                         collect (js:array (el-to-js start) (el-to-js end)))))
        (unless (editor-variable "mouse-highlight")
          (js:define-data-property frame "noHighlight" (el-to-js t))))
      (when export
        (js:define-data-property frame "name" (el-to-js name))
        (js:define-data-property frame "text" (el-to-js (editor-export-text))))
      frame)))

(defun editor-inactive-frame (win prepare)
  ;; A buffer can appear more than once. Temporarily use this window's
  ;; point without selecting it or changing buffer history.
  (let* ((buffer (editor-window-buffer win)) (point (el-buffer-point buffer))
         (goal (el-buffer-goal buffer)) (*el-view* nil))
    (el-with-thread-buffer (buffer)
      (unwind-protect
           (progn (el-goto (editor-window-point win))
                  (editor-window-frame win nil nil prepare))
        (setf (el-buffer-point buffer) point (el-buffer-goal buffer) goal)))))

;; There is one live frame. Discard its retained rows and tell the
;; display to repaint even rows whose text and faces haven't changed.
(defvar *editor-redraw* nil)

(defun editor-request-redraw ()
  (el-reset-viewport)
  (setq *editor-redraw* t)
  nil)

(def-el "redraw-frame" (&optional frame)
  (editor-frame-for frame)
  (editor-request-redraw))

(def-el "redraw-display" () (editor-request-redraw))

(defun editor-frame (export &optional prepare)
  ;; Named faces can also be inherited by arbitrary inline face runs.
  ;; Recompute those runs even when the text itself has not changed.
  (when *editor-faces-changed* (el-reset-viewport))
  (let* ((*editor-redisplaying* t)
         ;; A post-command hook can request redisplay while the minibuffer
         ;; is still selected. Its raw text (including masked input) must
         ;; never become the body of the frame.
         (selected (if (and *editor-prompt* (editor-mini-p))
                       (let ((origin (editor-variable "mirimacs--prompt-window")))
                         (if (editor-live-window-p origin) origin (first (editor-leaves))))
                       (editor-window)))
         (frame (progn (el-set-buffer (editor-window-buffer selected))
                       (editor-window-frame selected t export prepare))))
    (let ((height (el-window-height (el-frame-minibuffer *editor-frame*))))
      (when (> height 1)
        (js:define-data-property frame "echoHeight" (el-to-js height))))
    (when (editor-variable "mirimacs--canvas")
      (let ((font (editor-frame-parameter nil (el-intern "font"))))
        (when (el-string-p font)
          (js:define-data-property frame "font" (el-to-js (el-display-string font))))))
    (when (el-window-parent selected)
      (js:define-data-property
       frame "windows" (apply #'js:array
                              (loop for win in (editor-leaves) unless (eq win selected)
                                    collect (editor-inactive-frame win prepare)))))
    (when *editor-faces-changed*
      (when (editor-variable "mirimacs--canvas")
        (js:define-data-property frame "colors" (el-funcall (el-intern "mirimacs--display-colors"))))
      (setq *editor-faces-changed* nil))
    (when *editor-redraw*
      (js:define-data-property frame "redraw" (el-to-js t))
      (setq *editor-redraw* nil))
    frame))

(el-defvar (el-intern "inhibit-redisplay") nil)
(js:define-import editor-paint ("mirimacs" "redisplay") (:value) :void)

(defun editor-refresh (export)
  ;; Guard the hook as well as fontification against recursive redisplay.
  (let ((*editor-redisplaying* t)
        (hook (editor-variable "pre-redisplay-function")))
    (when hook (el-funcall hook nil))
    (editor-window-changes)
    (editor-frame export #'editor-fontify)))

(def-el "redisplay" (&optional force)
  ;; Like dispnew.c, accept the historical FORCE argument.
  (declare (ignore force))
  (unless (editor-variable "executing-kbd-macro")
    (unless (or *editor-redisplaying* (editor-variable "inhibit-redisplay")
                (editor-variable "noninteractive"))
      (el-with-thread-buffer ((editor-window-buffer))
        (when (and *editor-prompt* (editor-mini-p) (not (editor-variable "read-hide-char")))
          (let ((*editor-redisplaying* t))
            (el-funcall (el-intern "mirimacs--display-minibuffer"))))
        (editor-paint (editor-refresh nil))))
    t))

(defun editor-wait-frame (frame)
  (unless *editor-quit*
    ;; An untimed read starts an idle period. A timed read retains the
    ;; current one and also needs a wakeup at its own absolute deadline.
    (let ((deadline (editor-read-deadline)))
      (unless deadline (el-start-idle))
      (setq *editor-idle-start* *el-idle-start*)
      (let ((delay (el-timer-delay)))
        (when deadline
          (let ((left (/ (max 0 (- deadline (get-internal-real-time))) internal-time-units-per-second)))
            (setq delay (if delay (min left delay) left))))
        (when delay
          (js:define-data-property frame "timerDelay" (el-to-js (ceiling (* 1000 delay))))))))
  frame)

(defun editor-dispatch (kind value columns rows name home)
  (let* ((kind (el-from-js kind)) (value (el-from-js value))
         (columns (el-from-js columns)) (rows (el-from-js rows))
         (name (el-from-js name)) (home (el-from-js home))
         (*el-idle-start* (and (member kind '("timer" "echo-keys" "resize" "export") :test #'equal)
                               *editor-idle-start*))
         (*el-evaluation-mode* :native) (*editor-dispatching* t))
    (unless (and (every #'stringp (list kind value name home))
                 (integerp columns) (plusp columns) (integerp rows) (plusp rows))
      (el-error "Invalid editor input"))
    ;; Help is a display query. Leave the input queue, pending prefix,
    ;; idle timer and damage interval alone, even if a callback signals.
    (when (equal kind "help-echo")
      (return-from editor-dispatch
        (el-to-js
         (handler-case
             (editor-with-command-thread *editor-dispatch-thread*
               (editor-help-echo value))
           (elisp-error () nil)))))
    (editor-resize-frame columns rows)
    (handler-case
        (editor-with-command-thread *editor-dispatch-thread*
          (el-run-finalizers)
          (editor-drain-events kind)
          (editor-accept kind value name home)
          (editor-drain-events)
          (editor-deactivate-mark)
          ;; Run the frame hook before taking any window snapshots.
          (el-set-buffer (editor-window-buffer))
          (editor-wait-frame (editor-refresh (equal kind "export"))))
      (error (c)
        ;; A quit can interrupt redisplay after it recorded a patch
        ;; but before the display received it.
        (el-reset-viewport)
        (editor-cancel)
        (editor-set "last-prefix-arg" nil)
        (editor-set "last-command" nil)
        ;; A broken user handler must leave the editor usable. Preserve
        ;; the original condition if a second error occurs while reporting.
        (handler-case
            (editor-report-command-error c (editor-variable "this-command"))
          (error () (setq *editor-echo* (princ-to-string c))))
        (unless *editor-composing* (editor-begin-command-read))
        (let ((frame (editor-frame nil)))
          (handler-case (editor-wait-frame frame)
            (error () frame)))))))

(def-el "mirimacs--connect" (target &optional root project-mount)
  (unless (equal target *editor-target*) (el-error "Expected ~A display" *editor-target*))
  ;; A project mount can supply its own home, including executable files.
  (setq *el-library-compiler* (unless project-mount #'editor-load-user-library))
  (setq *editor-windows-root*
        (when root
          (unless (and (stringp root) (plusp (length root))
                       (find (char root (1- (length root))) "/\\"))
            (el-error "Invalid Windows root"))
          (substitute #\/ #\\ root)))
  ;; Only an unrestricted POSIX mount uses native account paths.
  (setq *editor-account* (unless (or root project-mount) (editor-host-account)))
  (js:callback #'editor-dispatch :async t))
