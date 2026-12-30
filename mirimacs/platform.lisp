;;;; Platform state normally supplied by emacs.c and the operating system.
(in-package #:miriel)

(defvar *editor-target* (miricl:target-case (:node "node") (:browser "browser")))
(defvar *editor-home* "/")
(defvar *editor-root* "/.mirimacs/31.1/lisp")
(defvar *editor-directories*
  '("emacs-lisp" "progmodes" "language" "international" "textmodes" "vc"))

(defun editor-variable (name) (el-value (el-intern name)))
(defun editor-set (name value) (el-set (el-intern name) value))

(defun editor-initialize ()
  (install-host-queries)
  (install-interop)
  (dolist (name '("load-prefer-newer" "after-load-functions"
                  "disabled-command-function" "prefix-arg" "current-prefix-arg"
                  "this-command" "this-original-command" "last-input-event" "overwrite-mode"
                  "history-delete-duplicates" "pre-command-hook" "post-command-hook" "command-history"
                  "delayed-warnings-list"
                  "system-configuration-options" "system-configuration-features"
                  "window-system" "initial-window-system" "standard-display-table"
                  "source-directory" "before-init-time" "after-init-time"
                  "after-load-alist" "executing-kbd-macro" "timer-list" "timer-idle-list"
                  ;; A single text window with integral rows and explicit paste.
                  "auto-window-vscroll" "highlight-nonselected-windows"
                  "select-active-regions" "interprogram-cut-function" "interprogram-paste-function"))
    (el-defvar (el-intern name) nil))
  (el-defvar (el-intern "inhibit-point-motion-hooks") t)
  (el-defvar (el-intern "command-line-args") (list "mirimacs" "-Q" "--batch"))
  (el-defvar (el-intern "invocation-name") "mirimacs")
  (el-defvar (el-intern "invocation-directory") nil)
  (el-defvar (el-intern "user-emacs-directory") "/.emacs.d/")
  (el-defvar (el-intern "temporary-file-directory") "/tmp/")
  (el-defvar (el-intern "small-temporary-file-directory") nil)
  (el-defvar (el-intern "data-directory") "/.mirimacs/31.1/etc/")
  ;; GNU's 32-bit interactive defaults. Libraries can bind and restore
  ;; these hints, but the host controls collection of WasmGC objects.
  (el-defvar (el-intern "gc-cons-threshold") 400000)
  (el-defvar (el-intern "gc-cons-percentage") 0.1d0)
  (editor-set "exec-directory" "/.mirimacs/31.1/libexec/")
  ;; In-memory pipes do not provide asynchronous child processes.
  (el-defvar (el-intern "eshell-supports-asynchronous-processes") nil)
  ;; The browser has an in-memory home at /. Only its private filesystem
  ;; belongs to the snapshot. Node resolves the user's home at connection.
  (miricl:target-case
    (:browser
     (ensure-directories-exist (editor-variable "temporary-file-directory"))
     (ensure-directories-exist (editor-variable "user-emacs-directory")))
    (:node nil))
  (el-defvar (el-intern "dump-mode") "pbootstrap")
  (el-defvar (el-intern "max-lisp-eval-depth") 1600)
  (el-defvar (el-intern "noninteractive") t)
  (el-defvar (el-intern "system-type") (el-intern "mirimacs"))
  (el-defvar (el-intern "system-configuration") (concatenate 'string "wasm-miricl-" *editor-target*))
  (el-defvar (el-intern "emacs-version") "31.1")
  (el-defvar (el-intern "current-time-list") t)
  (editor-set "default-directory" "/")
  (editor-set "load-path" (list *editor-root*))
  (setq *el-library-root* "/.mirimacs/"
        *el-library-files* (make-hash-table :test 'equal))
  (dolist (pair '(("string-equal" . "string=") ("string-lessp" . "string<")
                  ("string-greaterp" . "string>") ("format-message" . "format")))
    (el-fset (el-intern (car pair)) (el-indirect (el-intern (cdr pair)))))
  (values))

(defun editor-directory (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (let ((slash (position #\/ name :from-end t)))
    (when slash (subseq name 0 (1+ slash)))))

(defun editor-basename (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (subseq name (1+ (or (position #\/ name :from-end t) -1))))

(defun editor-as-directory (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (cond ((equal name "") "./")
        ((char= (char name (1- (length name))) #\/) name)
        (t (concatenate 'string name "/"))))

(defun editor-absolute-p (name)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (and (plusp (length name)) (char= (char name 0) #\/)))

(defun editor-expand (name &optional directory)
  (unless (stringp name) (el-wrong-type "stringp" name))
  (when (find (code-char 0) name) (el-error "File name contains NUL"))
  (let* ((dir (or directory (editor-variable "default-directory") "/"))
         (path (cond ((editor-absolute-p name) name)
                     ((equal name "~") *editor-home*)
                     ((and (>= (length name) 2) (string= name "~/" :end1 2))
                      (concatenate 'string (editor-as-directory *editor-home*) (subseq name 2)))
                     (t (concatenate 'string (editor-as-directory dir) name))))
         (parts nil))
    (loop for a = 0 then (1+ b)
          for b = (position #\/ path :start a) for part = (subseq path a b)
          do (cond ((equal part "..") (pop parts))
                   ((not (member part '("" ".") :test #'equal)) (push part parts)))
          while b)
    (with-output-to-string (out)
      (dolist (part (reverse parts)) (write-char #\/ out) (write-string part out))
      (when (or (not parts) (and (plusp (length path)) (char= (char path (1- (length path))) #\/)))
        (write-char #\/ out)))))

(defun editor-private-path-p (path)
  ;; The catalog owns its top-level directory even without a trailing slash.
  (el-private-library-p (editor-as-directory path)))

(defun editor-directory-p (path)
  (if (editor-private-path-p path)
      (let ((dir (string-right-trim "/" path)) (n (length *editor-root*)))
        (or (equal dir *editor-root*)
            (and (< (length dir) n) (char= (char *editor-root* (length dir)) #\/)
                 (string= dir *editor-root* :end2 (length dir)))
            (and (> (length dir) n) (char= (char dir n) #\/)
                 (string= dir *editor-root* :end1 n)
                 (not (null (member (subseq dir (1+ n)) *editor-directories* :test #'equal))))))
      (handler-case
          (let ((found (probe-file path))) (and found (null (pathname-name found))))
        (file-error () nil))))

(def-el "internal--define-uninitialized-variable" (symbol &optional doc)
  (el-mark-special symbol)
  (when doc (el-put symbol (el-intern "variable-documentation") doc))
  symbol)

(el-primitives
 ("file-name-as-directory" (name) editor-as-directory)
 ("file-name-directory" (name) editor-directory)
 ("file-name-nondirectory" (name) editor-basename))

(def-el "file-exists-p" (name)
  (let ((path (editor-expand name)))
    (if (editor-private-path-p path)
        (or (editor-directory-p path) (not (null (gethash path *el-library-files*))))
        (not (null (probe-file path))))))
(def-el "file-readable-p" (name)
  (let ((path (editor-expand name)))
    (if (editor-private-path-p path)
        (or (not (null (gethash path *el-library-files*))) (editor-directory-p path))
        (handler-case
            (or (editor-directory-p path)
                (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                  (not (null in))))
          (file-error () nil)))))

(def-el "locate-file-internal" (filename path &optional suffixes predicate)
  (unless (stringp filename) (el-wrong-type "stringp" filename))
  (el-list-length path)
  (el-list-length suffixes)
  (let ((dirs (if (editor-absolute-p filename) (list nil) (copy-list path)))
        (tails (or (copy-list suffixes) (list "")))
        (check (or predicate (el-intern "file-readable-p"))))
    (block found
      (dolist (dir dirs)
        (let ((base (editor-expand filename (and dir (editor-expand dir)))))
          (dolist (suffix tails)
            (unless (stringp suffix) (el-wrong-type "stringp" suffix))
            (let* ((file (concatenate 'string base suffix))
                   ;; Access masks bypass file name handlers, unlike a
                   ;; caller-supplied predicate, which may accept a directory.
                   (result (if (and (integerp check) (not (minusp check)))
                               (editor-file-access-p file check)
                               (el-funcall check file))))
              (when (and result (or (eq result (el-intern "dir-ok")) (not (editor-directory-p file))))
                (return-from found file)))))))))
(def-el "file-name-absolute-p" (name) (or (editor-absolute-p name) (eql (position #\~ name) 0)))
(def-el "directory-file-name" (name)
  (if (equal name "/") name (string-right-trim "/" name)))
(def-el "system-name" () *editor-target*)
(def-el "daemonp" () nil)
(def-el "invocation-name" () (editor-variable "invocation-name"))
(def-el "invocation-directory" () (editor-variable "invocation-directory"))
(def-el "natnump" (object) (and (integerp object) (>= object 0)))
(def-el "symbol-with-pos-p" (object) (declare (ignore object)) nil)

(defun editor-now ()
  (truncate (js:from-js (js:call (js:property (js:global "Date") "now")))))

(defun editor-time-pair (time)
  ;; Only the host clock is millisecond based. Keep the resolution and
  ;; integer ticks of supplied timestamps until the requested conversion.
  (cond ((null time) (values (editor-now) 1000))
        ((integerp time) (values time 1))
        ((and (floatp time) (not (or (el-infinite-p time) (el-nan-p time))))
         (multiple-value-bind (mantissa exponent sign) (integer-decode-float time)
           (values (ash (* sign mantissa) (max 0 exponent)) (ash 1 (max 0 (- exponent))))))
        ((and (consp time) (integerp (car time)) (integerp (cdr time)) (plusp (cdr time)))
         (values (car time) (cdr time)))
        ((and (consp time) (<= 2 (el-list-length time) 4) (every #'integerp time))
         (let ((ticks (+ (ash (first time) 16) (second time))) (hz 1))
           (dolist (part (cddr time))
             (setq ticks (+ (* ticks 1000000) part) hz (* hz 1000000)))
           (values ticks hz)))
        (t (el-error "Invalid time specification"))))

(defun editor-time-convert (time form)
  (multiple-value-bind (ticks hz) (editor-time-pair time)
    (cond ((or (eq form t) (and (null form) (not (editor-variable "current-time-list"))))
           (cons ticks hz))
          ((eq form (el-intern "integer")) (floor ticks hz))
          ((or (null form) (eq form (el-intern "list")))
           (multiple-value-bind (seconds part) (floor ticks hz)
             (multiple-value-bind (micro pico) (floor (floor (* part 1000000000000) hz) 1000000)
               (list (ash seconds -16) (logand seconds 65535) micro pico))))
          ((and (integerp form) (plusp form)) (cons (floor (* ticks form) hz) form))
          (t (el-signal "error" (list "Invalid time frequency" form))))))

(el-primitives ("time-convert" (time form) editor-time-convert))
(def-el "current-time" () (editor-time-convert nil nil))
(def-el "float-time" (&optional time)
  (multiple-value-bind (ticks hz) (editor-time-pair time)
    (float (/ ticks hz) 0d0)))
(defun editor-compare-time (predicate a b)
  ;; Preserve subsecond precision even when the two clocks have
  ;; different resolutions or their ticks no longer fit in a double.
  (multiple-value-bind (ticks-a hz-a) (editor-time-pair a)
    (multiple-value-bind (ticks-b hz-b) (editor-time-pair b)
      (funcall predicate (* ticks-a hz-b) (* ticks-b hz-a)))))
(def-el "time-less-p" (a b)
  ;; Two nils denote the same instant, even across a clock tick.
  (and (or a b) (editor-compare-time #'< a b)))
(def-el "time-equal-p" (a b)
  ;; A nil argument only equals another nil.
  (cond ((or (null a) (null b)) (eq a b))
        ((or (el-nan-p a) (el-nan-p b)) nil)
        (t (editor-compare-time #'= a b))))

(defun editor-time-arithmetic (function a b)
  (multiple-value-bind (at ah) (editor-time-pair a)
    (multiple-value-bind (bt bh) (editor-time-pair b)
      (let* ((hz (lcm ah bh))
             (ticks (funcall function (* at (truncate hz ah)) (* bt (truncate hz bh)))))
        (cond ((= hz 1) ticks)
              ((or (not (editor-variable "current-time-list"))
                   (and (consp a) (integerp (cdr a))) (and (consp b) (integerp (cdr b)))
                   (not (zerop (mod 1000000000000 hz))))
               (cons ticks hz))
              (t (editor-time-convert (cons ticks hz) (el-intern "list"))))))))
(def-el "time-add" (a b) (editor-time-arithmetic #'+ a b))
(def-el "time-subtract" (a b) (editor-time-arithmetic #'- a b))

(def-el "subrp" (object) (not (null (gethash object *el-primitives*))))
(def-el "subr-name" (object)
  (el-symbol-name (car (or (gethash object *el-primitives*) (el-wrong-type "subrp" object)))))
(def-el "subr-arity" (object)
  (let* ((spec (or (gethash object *el-primitives*) (el-wrong-type "subrp" object)))
         (args (cdr spec))
         (optional (position (el-intern "&optional") args))
         (rest (position (el-intern "&rest") args)))
    (cons (or optional rest (length args))
          (if rest (el-intern "many") (- (length args) (if optional 1 0))))))
;; Emacs uses this predicate for .eln functions. Wasm code is independent
;; of the native-comp facility and never loads native dynamic libraries.
(def-el "native-comp-function-p" (object) (declare (ignore object)) nil)
(def-el "byte-code-function-p" (object) (declare (ignore object)) nil)
(def-el "module-function-p" (object) (declare (ignore object)) nil)
;; Select GNU's Lisp parsers on both hosts.
(def-el "libxml-available-p" () nil)
(def-el "treesit-available-p" () nil)

;; The host owns the WasmGC heap. It exposes neither a portable explicit
;; collection request nor per-Emacs-object free lists to report.
(def-el "garbage-collect" () nil)

(js:define-import editor-host-zone ("mirimacs" "timeZone") (:number :value) :value)

(defun editor-zone-digits (seconds &optional minutes-required)
  (multiple-value-bind (hours remainder) (floor (abs seconds) 3600)
    (multiple-value-bind (minutes rest) (floor remainder 60)
      (with-output-to-string (out)
        (format out "~A~2,'0D" (if (minusp seconds) "-" "+") hours)
        (when (or minutes-required (plusp remainder)) (format out "~2,'0D" minutes))
        (when (and (not minutes-required) (plusp rest)) (format out "~2,'0D" rest))))))

(defun editor-time-zone (ms zone)
  (flet ((invalid () (el-signal "error" (list "Invalid time zone specification" zone))))
    (cond ((or (eq zone t) (eql zone 0)) (list 0 "GMT"))
          ((integerp zone) (list zone (editor-zone-digits zone)))
          ((and (consp zone) (integerp (car zone)) (= 2 (el-list-length zone)))
           (unless (el-string-p (second zone)) (el-wrong-type "stringp" (second zone)))
           (list (car zone) (second zone)))
          ((equal zone "UTC0") (list 0 "UTC"))
          ((or (null zone) (eq zone (el-intern "wall")) (stringp zone))
           (handler-case
               (let ((data (editor-host-zone ms (if (stringp zone) (el-to-js zone) js:+undefined+))))
                 (values (list (el-from-js (js:property data "offset"))
                               (el-from-js (js:property data "name")))
                         (js:from-js (js:property data "daylight"))))
             (js:javascript-error () (invalid))))
          (t (invalid)))))

(def-el "current-time-zone" (&optional time zone)
  (values (editor-time-zone (car (editor-time-convert time 1000)) zone)))

(defun editor-date-ms (date)
  (let ((ms (js:invoke date "getTime")))
    (unless (js:from-js (js:invoke (js:global "Number") "isFinite" ms))
      (el-error "Date out of range"))
    (truncate (js:from-js ms))))

(defun editor-date (ms rule)
  (let* ((stamp (if rule (+ ms (* 1000 (first rule))) ms))
         (date (js:new (js:global "Date") (js:to-js (float stamp 0d0)))))
    (editor-date-ms date)
    date))

(def-el "decode-time" (&optional time zone form)
  (multiple-value-bind (ticks hz) (editor-time-pair time)
    (multiple-value-bind (seconds fraction) (floor ticks hz)
      ;; Date supplies only the Gregorian fields. Retain the original
      ;; subsecond ticks, including times just before the epoch.
      (let ((ms (* 1000 seconds)))
        (multiple-value-bind (rule daylight) (editor-time-zone ms zone)
          (let ((date (editor-date ms rule)))
            (flet ((part (field) (truncate (js:from-js (js:invoke date field)))))
              (let ((sec (part "getUTCSeconds")))
                (list (if (and (eq form t) (/= hz 1)) (cons (+ (* sec hz) fraction) hz) sec)
                      (part "getUTCMinutes") (part "getUTCHours") (part "getUTCDate")
                      (1+ (part "getUTCMonth")) (part "getUTCFullYear") (part "getUTCDay")
                      (if (numberp daylight) (truncate daylight) daylight) (first rule))))))))))

(def-el "encode-time" (time &rest rest)
  (let* ((fields (if rest (cons time rest) time))
         (n (el-list-length fields)))
    (cond (rest
           (when (< n 6) (el-signal "wrong-number-of-arguments" (list (el-intern "encode-time") n))))
          ((and (/= n 6) (< n 9)) (el-wrong-type "consp" nil)))
    (loop for i from 1 to 5 for field = (nth i fields)
          unless (integerp field) do (el-wrong-type "integerp" field))
    (multiple-value-bind (ticks hz) (editor-time-pair (first fields))
      (multiple-value-bind (sec fraction) (floor ticks hz)
        (let* ((zone (when (> n 6) (if rest (car (last rest)) (ninth fields))))
               (local (or (null zone) (eq zone (el-intern "wall"))))
               (date (editor-date 0 nil)))
          ;; setFullYear avoids Date's mapping of years 0..99 to 1900..1999.
          (js:invoke date (if local "setFullYear" "setUTCFullYear")
                     (js:to-js (float (sixth fields) 0d0))
                     (js:to-js (float (1- (fifth fields)) 0d0))
                     (js:to-js (float (fourth fields) 0d0)))
          (js:invoke date (if local "setHours" "setUTCHours")
                     (js:to-js (float (third fields) 0d0)) (js:to-js (float (second fields) 0d0))
                     (js:to-js (float sec 0d0)) (js:to-js 0))
          (let* ((ms (editor-date-ms date))
                 (offset (if local 0 (car (editor-time-zone ms zone))))
                 (epoch (- (truncate ms 1000) offset)))
            (when (and (stringp zone) (/= offset (car (editor-time-zone (* 1000 epoch) zone))))
              (el-error "Ambiguous or nonexistent local time"))
            (cond ((/= hz 1) (cons (+ (* epoch hz) fraction) hz))
                  ((editor-variable "current-time-list") (list (ash epoch -16) (logand epoch 65535)))
                  (t epoch))))))))

(def-el "format-time-string" (pattern &optional time zone)
  (unless (stringp pattern) (el-wrong-type "stringp" pattern))
  (let* ((instant (editor-time-convert time t))
         (ms (car (editor-time-convert instant 1000)))
         ;; Plain local dates need only Date, without creating an Intl formatter.
         (rule (when (or zone (search "%z" pattern) (search "%Z" pattern))
                 (editor-time-zone ms zone)))
         (date (editor-date ms rule))
         (prefix (if rule "getUTC" "get")))
    (flet ((part (field) (truncate (js:from-js (js:invoke date (concatenate 'string prefix field))))))
      (with-output-to-string (out)
        (loop for i from 0 below (length pattern) for ch = (char pattern i)
              do (if (or (char/= ch #\%) (= (1+ i) (length pattern))) (write-char ch out)
                     (case (char pattern (incf i))
                       (#\% (write-char #\% out))
                       (#\Y (format out "~4,'0D" (part "FullYear")))
                       (#\m (format out "~2,'0D" (1+ (part "Month"))))
                       (#\d (format out "~2,'0D" (part "Date")))
                       (#\H (format out "~2,'0D" (part "Hours")))
                       (#\M (format out "~2,'0D" (part "Minutes")))
                       (#\S (format out "~2,'0D" (part "Seconds")))
                       (#\s (princ (floor ms 1000) out))
                       ((#\N #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
                        (let ((width 0) (hz (cdr instant)))
                          (loop while (and (< i (length pattern)) (digit-char-p (char pattern i)))
                                do (setq width (+ (* 10 width) (digit-char-p (char pattern i))))
                                   (when (>= width array-total-size-limit) (el-error "Time field too wide"))
                                   (incf i))
                          (unless (and (< i (length pattern)) (char= (char pattern i) #\N))
                            (el-error "Unsupported time field width"))
                          (loop with fraction = (mod (car instant) hz)
                                repeat (if (zerop width) 9 width)
                                do (multiple-value-bind (digit rest) (floor (* fraction 10) hz)
                                     (write-char (digit-char digit) out)
                                     (setq fraction rest)))))
                       (#\z (write-string (editor-zone-digits (first rule) t) out))
                       (#\Z (write-string (el-string (second rule)) out))
                       (otherwise (el-error "Unsupported time directive %~A" (char pattern i))))))))))

;; Only registered library names can cross this boundary. A private path
;; missing from the image never falls back to a file in the user's tree.
(js:define-import editor-library-source ("mirimacs" "source") (:string) :promise)
(defun editor-read-library (path)
  (handler-case
      (let ((data (js:from-js (js:await (editor-library-source (subseq path (1+ (length *editor-root*))))))))
        (if (stringp data) data
            (let* ((source (el-from-js (js:property data "text")))
                   (codes (js:property data "codes"))
                   (size (el-from-js (js:property codes "length")))
                   (table (make-hash-table :test 'eql)))
              (unless (and (stringp source) (typep size '(integer 0 *)) (evenp size))
                (el-signal "file-error" (list "Invalid utf-8-emacs source" path)))
              (loop with previous = -1 for i from 0 below size by 2
                    for offset = (el-from-js (js:property codes i))
                    for code = (el-from-js (js:property codes (1+ i)))
                    do (unless (and (integerp offset) (< previous offset (length source))
                                    (= (char-code (char source offset)) #xfffd)
                                    (typep code '(integer #x110000 #x3fffff)))
                         (el-signal "file-error" (list "Invalid utf-8-emacs code" offset code path)))
                       (setf (gethash offset table) code previous offset))
              (values source table))))
    (js:javascript-error (c)
      (el-signal "file-error" (list (js:from-js (js:property (js:javascript-error-value c) "message"))
                                    path)))))

(defun editor-enable-libraries ()
  (with-open-file (in "/mirimacs/libraries")
    (loop for name = (read-line in nil) while name
          for directory = (editor-directory name)
          for path = (editor-expand name *editor-root*)
          do (setf (gethash path *el-library-files*) :external)
             (when directory
               (pushnew (string-right-trim "/" directory) *editor-directories* :test #'equal))))
  (delete-file "/mirimacs/libraries")
  (let ((paths (editor-variable "load-path")))
    (dolist (dir (sort (copy-list *editor-directories*) #'string<))
      (let ((path (editor-expand dir *editor-root*)))
        (unless (member path paths :test #'equal)
          (setq paths (append paths (list path))))))
    (editor-set "load-path" paths))
  (setq *el-library-reader* #'editor-read-library))

;; files.el asks which digests it can use for file-name transforms. Use
;; the same Web Crypto operation on both targets and only advertise the
;; algorithms the host API implements.
(defvar *editor-digests*
  (mapcar (lambda (entry) (cons (el-intern (first entry)) (second entry)))
          '(("sha1" "SHA-1") ("sha256" "SHA-256") ("sha384" "SHA-384") ("sha512" "SHA-512"))))

(defun editor-subtle ()
  (miricl:target-case
    (:wasi nil)
    (otherwise
     (let ((crypto (js:global "crypto")))
       (unless (js:strict-equal crypto js:+undefined+)
         (let ((api (js:property crypto "subtle")))
           (unless (js:strict-equal api js:+undefined+) api)))))))

(def-el "secure-hash-algorithms" ()
  (when (editor-subtle) (mapcar #'car *editor-digests*)))

(def-el "secure-hash" (algorithm object &optional start end binary)
  (let* ((api (editor-subtle)) (name (cdr (assoc algorithm *editor-digests*)))
         (content
           (cond ((el-buffer-p object)
                  (el-buffer-substring (or start 1) (or end (1+ (el-text-size (el-buffer-text object))))
                                       (el-check-buffer object)))
                 ((el-string-p object) (if (or start end) (el-subseq object start end) object))
                 (t (el-wrong-type "string-or-buffer-p" object)))))
    (unless (and api name) (el-error "Unavailable hash algorithm ~A" (print-elisp algorithm)))
    (let* ((bytes (if (stringp content)
                      (js:invoke (js:new (js:global "TextEncoder")) "encode" content)
                      (let ((array (js:new (js:global "Uint8Array") (length content))))
                        (dotimes (i (length content) array)
                          (setf (js:property array i) (aref content i))))))
           (digest (js:new (js:global "Uint8Array") (js:await-invoke api "digest" name bytes)))
           (count (el-from-js (js:property digest "length")))
           (data (make-array count :element-type '(unsigned-byte 8))))
      (dotimes (i count) (setf (aref data i) (el-from-js (js:property digest i))))
      (if binary data
          (string-downcase (with-output-to-string (out)
                             (loop for byte across data do (format out "~2,'0X" byte))))))))
