;;;; Program lookup, launch and synchronous output. The editor supplies
;;;; buffer destinations. Asynchronous connections live in pipe.lisp.
(in-package #:miriel)

(el-defvar (el-intern "default-directory") "/")
;; Use callproc.c's partitioning default on systems without _SC_ARG_MAX.
;; The host still decides whether it can execute a particular command.
(el-defvar (el-intern "command-line-max-length") 4096)
(defvar *el-process-receiver* nil)
(defvar *el-process-region* nil)
(defvar *el-process-file* nil)
(defvar *el-process-available* nil)
(defvar *el-process-clock-rate* nil)

;; Lisp runs on a virtual filesystem, including in an image saved on
;; another machine. The editor identifies its additional services at startup.
(el-defvar (el-intern "system-type") (el-intern "miriel"))
(el-defvar (el-intern "system-configuration")
           (concatenate 'string "wasm-miricl-"
                        (miricl:target-case (:portable "portable") (:node "node")
                                            (:browser "browser") (:wasi "wasi"))))
(defun el-system-label ()
  (miricl:target-case (:browser "browser") (:node "node")
                      (t (string-downcase (symbol-name (miricl:host-kind))))))
(el-defvar (el-intern "system-name") (el-system-label))
(def-el "system-name" () (el-value (el-intern "system-name")))
;; No launcher starts in daemon mode or inherits an Emacs server socket.
(def-el "daemonp" () nil)
(el-defvar (el-intern "internal--daemon-sockname") nil)

;; No target links GnuTLS. As in a GNU Emacs build without it, the
;; capability query is always defined and its list of features is empty.
(def-el "gnutls-available-p" () nil)

;; The build VM and hosts without a process service have a virtual home.
;; Keep these lists distinct: env.el changes cons cells in place.
(el-defvar (el-intern "process-environment") (list "HOME=/"))
(el-defvar (el-intern "initial-environment") (list "HOME=/"))
(el-defvar (el-intern "exec-directory") nil)
(el-defvar (el-intern "exec-path") nil)
(el-defvar (el-intern "exec-suffixes") (list ""))
(el-defvar (el-intern "path-separator") ":")
(el-defvar (el-intern "shell-file-name") "/bin/sh")
;; Lisp libraries consult these names when defining their defaults, even
;; on hosts without a subprocess service. Resolve executables at call time.
(dolist (name '("ctags" "etags" "hexl" "emacsclient" "movemail" "ebrowse" "rcs2log"))
  (el-defvar (el-intern (concatenate 'string name "-program-name")) name))
(el-defvar (el-intern "user-login-name") "unknown")
(el-defvar (el-intern "user-real-login-name") "unknown")
(el-defvar (el-intern "user-full-name") "unknown")
(defvar *el-user-uid* -1)
(defvar *el-real-uid* -1)
(defvar *el-group-gid* -1)
(defvar *el-real-gid* -1)

(defun el-host-processors (all)
  (miricl:target-case
    (:wasi 1)
    (t
     (let ((count
             (if (miricl:node-p)
                 (let ((os (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:os"))))
                   (el-from-js (if all (js:property (js:invoke os "cpus") "length")
                                   (js:invoke os "availableParallelism"))))
                 ;; A browser exposes only the parallelism of this worker's host.
                 (el-from-js (js:property (js:global "navigator") "hardwareConcurrency")))))
       (if (and (integerp count) (plusp count)) count 1)))))

;; Like gnulib's num_processors, use the initial OS environment rather
;; than the environment Lisp has prepared for future subprocesses.
(defvar *el-omp-threads* nil)
(defvar *el-omp-limit* nil)

(defun el-omp-count (value)
  (when (stringp value)
    (let* ((space (list #\Space #\Tab #\Newline #\Return #\Page (code-char 11)))
           (first (string-trim space (subseq value 0 (position #\, value)))))
      (when (and (plusp (length first)) (every (lambda (c) (char<= #\0 c #\9)) first))
        (let ((n (parse-integer first))) (when (plusp n) n))))))

(def-el "num-processors" (&optional query)
  "Return the available processor count, ignoring OpenMP for `current' or `all'."
  (cond ((eq query (el-intern "all")) (el-host-processors t))
        ((eq query (el-intern "current")) (el-host-processors nil))
        (t (let ((count (or *el-omp-threads* (el-host-processors nil))))
             (if *el-omp-limit* (min count *el-omp-limit*) count)))))

(def-el "load-average" (&optional use-floats)
  "Return the available 1, 5 and 15 minute system load averages.
Use integers in hundredths unless USE-FLOATS is non-nil.
Signal an error if the system does not provide load averages."
  (declare (ignorable use-floats))
  (or (miricl:target-case
        (:browser)
        (:wasi)
        (t
         ;; Node always reports three placeholder zeros on Windows.
         (when (and (miricl:node-p)
                    (not (equal (js:from-js (js:property (js:global "process") "platform")) "win32")))
           (handler-case
               (let* ((os (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:os")))
                      (loads (js:invoke os "loadavg")))
                 (loop for i below (el-from-js (js:property loads "length"))
                       for load = (js:from-js (js:property loads i))
                       collect (if use-floats load (truncate (* load 100)))))
             (js:javascript-error () nil)))))
      (el-error "load-average not implemented for this operating system")))

(def-el "emacs-pid" ()
  ;; A browser worker and a standalone WASI image each have one process
  ;; in their own virtual filesystem. Node uses the running host's PID.
  (miricl:target-case
    (:browser 1)
    (:wasi 1)
    (t (if (miricl:node-p) (el-from-js (js:property (js:global "process") "pid")) 1))))

(def-el "user-uid" () *el-user-uid*)
(def-el "user-real-uid" () *el-real-uid*)
(def-el "group-gid" () *el-group-gid*)
(def-el "group-real-gid" () *el-real-gid*)

(defun el-group-id (gid)
  ;; GNU cons_to_unsigned still accepts old (HIGH . LOW), (HIGH LOW ...)
  ;; and (TOP MIDDLE . LOW) encodings. For a 32-bit gid_t the top part
  ;; of the last form must be zero and both remaining parts fit 16 bits.
  (or (cond ((integerp gid) (and (typep gid '(unsigned-byte 32)) gid))
            ((floatp gid)
             (when (and (not (el-nan-p gid)) (<= 0 gid #xffffffff))
               (multiple-value-bind (id fraction) (truncate gid)
                 (when (zerop fraction) id))))
            ((consp gid)
             (let* ((high (car gid)) (tail (cdr gid))
                    (low (if (consp tail) (car tail) tail)))
               (when (and (typep high '(unsigned-byte 16)) (typep low '(unsigned-byte 16)))
                 (if (and (consp tail) (typep (cdr tail) '(unsigned-byte 16)))
                     (and (zerop high) (+ (ash low 16) (cdr tail)))
                     (+ (ash high 16) low)))))
            (t (el-error "Invalid GID specification")))
      (el-error "Not an in-range integer, integral float, or cons of integers")))

(def-el "group-name" (gid)
  "Return the name for group ID GID, or nil if unknown."
  ;; A session without a host GID reports -1 from group-gid.
  (unless (and (eql gid -1) (eql *el-group-gid* -1))
    (let ((id (el-group-id gid)))
      (declare (ignorable id))
      (miricl:target-case
        (:browser)
        (:wasi)
        (t
         (when (and *el-process-available*
                    (equal (js:typeof (js:property (js:global "process") "getgid")) "function"))
           ;; Node has no getgrgid.
           (let* ((output (el-system-command "getent" (js:array "group" (format nil "~D" id))))
                  (end (and output (position #\: output))))
             (when (and end (plusp end)) (subseq output 0 end)))))))))

(def-el "user-real-login-name" () (el-value (el-intern "user-real-login-name")))
;; The host supplies the current login, without an account enumeration
;; service. Use the fallback specified for system-users in this case.
(def-el "system-users" () (list (el-value (el-intern "user-real-login-name"))))
(def-el "user-login-name" (&optional uid)
  (cond ((null uid) (el-value (el-intern "user-login-name")))
        ((not (numberp uid)) (el-wrong-type "numberp" uid))
        ((and (>= *el-user-uid* 0) (= uid *el-user-uid*))
         (el-value (el-intern "user-real-login-name")))))
(def-el "user-full-name" (&optional uid)
  (when (or (null uid)
            (cond ((el-string-p uid) (el-string-equal uid (el-value (el-intern "user-login-name"))))
                  ((numberp uid) (and (>= *el-user-uid* 0) (= uid *el-user-uid*)))
                  (t (el-wrong-type "numberp" uid))))
    (el-value (el-intern "user-full-name"))))

(defun el-process-entry (text)
  ;; Compare byte sequences as in callproc.c, including env.el's encoded
  ;; names. Plain ASCII already has the guest's unibyte representation.
  (if (or (el-byte-string-p text)
          (and (stringp text) (every (lambda (c) (< (char-code c) 128)) text)))
      text (el-utf8-encode text)))

(defun el-environment-key-p (name entry)
  (let ((size (length name)))
    (and (el-string-p entry) (>= (length entry) size)
         (or (= (length entry) size) (= (el-string-code entry size) (char-code #\=)))
         (loop for i below size always (= (el-string-code name i) (el-string-code entry i))))))

(defun el-environment-entry (variable env)
  ;; Return T for a bare name, so it also masks a fallback value.
  ;; A frame's environment alist cell starts with a non-string key.
  (el-list-length env)
  (let ((name (el-process-entry variable)))
    (dolist (raw env)
      (let ((entry (and (el-string-p raw) (el-process-entry raw))))
        (when (el-environment-key-p name entry)
          (when (= (length entry) (length name)) (return t))
          ;; As with Emacs make_string, keep malformed octets unibyte.
          (let* ((value (subseq entry (1+ (length name))))
                 (decoded (and (el-byte-string-p value) (el-utf8-decode value))))
            (return (if (stringp decoded) decoded value))))))))

(defun el-locale-name (category &optional explicit)
  ;; POSIX precedence, including empty environment variables. Keep the
  ;; C locale distinct from C.UTF-8 for case-insensitive collation.
  (let* ((environment (el-value (el-intern "initial-environment")))
         (raw (or explicit
                  (loop for key in (list "LC_ALL" category "LANG")
                        for value = (el-environment-entry key environment)
                        when (and (el-string-p value) (plusp (length value))) return value)
                  "C"))
         (value (el-string raw))
         (end (position-if (lambda (c) (find c ".@")) value))
         (name (subseq value 0 end)))
    (if (or (string-equal name "C") (string-equal name "POSIX") (zerop (length name)))
        (values nil (if (and end (or (search "UTF-8" value :test #'char-equal)
                                     (search "UTF8" value :test #'char-equal)))
                        :unicode :ascii))
        (values (substitute #\- #\_ name) :unicode))))

(def-el "getenv-internal" (variable &optional env)
  "Look up VARIABLE in ENV or process-environment.
In an explicit nonempty ENV, return t for a name with no value."
  (unless (el-string-p variable) (el-wrong-type "stringp" variable))
  (if (consp env)
      (el-environment-entry variable env)
      (let ((value (el-environment-entry variable (el-value (el-intern "process-environment")))))
        ;; The editor's single frame has no display parameter.
        (when (and (not value) (el-string-equal variable "DISPLAY"))
          (setq value (el-environment-entry variable (el-value (el-intern "initial-environment")))))
        (unless (eq value t) value))))

(defun el-set-process-home (home)
  ;; Called on editor connection, after the mount has mapped HOME.
  (let ((*el-locals* nil)
        (entry (el-process-entry (concatenate 'string "HOME=" home))))
    (dolist (name '("process-environment" "initial-environment"))
      (let* ((symbol (el-intern name)) (entries (el-value symbol)))
        (el-list-length entries)
        (el-set symbol (cons entry (remove-if (lambda (s) (el-environment-key-p "HOME" s))
                                             entries)))))))

(defun el-process-string (value)
  (unless (el-string-p value) (el-wrong-type "stringp" value))
  (let ((text (el-string (if (el-byte-string-p value) (el-utf8-decode value) value))))
    (when (find (code-char 0) text) (el-error "Process argument contains NUL"))
    text))

(miricl:target-case
  (:browser)
  (:wasi)
  (t
   (js:define-import el-host-environment ("miriel" "processEnvironment") () :value)
   (js:define-import el-host-process ("miriel" "runProcess")
     (:string :string :value :boolean :boolean :value :value :value :string :boolean :value) :value)
   (js:define-import el-host-start-process ("miriel" "startProcess")
     (:string :string :value :value :value :value :value :boolean) :value)

   (defun el-process-bytes (result)
     ;; As with pipes the host carries each byte in one Latin-1 character.
     (map '(vector (unsigned-byte 8)) #'char-code (js:from-js (js:property result "output"))))

   (defun el-system-command (program arguments)
     ;; Use the system search path, an empty environment and strict UTF-8
     ;; independently of the caller's Elisp subprocess settings.
     (handler-case
         (let ((result (el-host-process "/" program arguments t nil (js:array)
                                        js:+null+ js:+null+ "" nil js:+null+)))
           (when (eql (el-from-js (js:property result "status")) 0)
             (let ((text (miricl-utf8:decode (el-process-bytes result) :invalid-byte-offset #x3fff00)))
               (when (stringp text) text))))
       (js:javascript-error () nil)))

   (defun el-process-array (name)
     ;; Standalone miriel still inherits the Node process defaults.
     (unless *el-process-receiver* (return-from el-process-array js:+null+))
     (let ((entries (el-value (el-intern name)))
           (path (equal name "exec-path"))
           (array (js:array)) (index 0))
       (el-list-length entries)
       (dolist (entry entries array)
         (let ((value (if (and path (not entry)) "" (el-process-string entry))))
           ;; The private library tree contains no host executables.
           (unless (and path (el-private-library-p value))
             (setf (js:property array index) value)
             (incf index))))))))

(defun el-initialize-process-environment ()
  ;; Host input is available only on session restore. Do not retain any
  ;; JS objects or put paths from the machine building the image in it.
  (let ((*el-locals* nil) (entries (list "HOME=/")) (separator ":")
        (login "unknown") (full-name "unknown") (system-name (el-system-label)))
    (setq *el-user-uid* -1 *el-real-uid* -1 *el-group-gid* -1 *el-real-gid* -1)
    (setq *el-process-available* nil *el-process-clock-rate* nil
          *el-omp-threads* nil *el-omp-limit* nil)
    (miricl:target-case
      (:browser)
      (:wasi)
      (t
       (when (miricl:node-p)
         (let* ((host (el-host-environment)) (value (js:from-js host))
                (env (js:property (js:global "process") "env")))
           ;; Read just the counts. Keep the environment inherited by
           ;; child programs independent of the host's OpenMP settings.
           (setq *el-omp-threads* (el-omp-count (js:from-js (js:property env "OMP_NUM_THREADS")))
                 *el-omp-limit* (el-omp-count (js:from-js (js:property env "OMP_THREAD_LIMIT"))))
           (setq *el-process-available* (not (eq value js:+undefined+)))
           (when (and *el-process-available* (not (eq value js:+null+)))
             ;; Only a mounted Node host supplies machine identity. Keep
             ;; the VM's name during image creation and in private sessions.
             (handler-case
                 (let ((os (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:os"))))
                   (setq system-name (js:from-js (js:invoke os "hostname"))))
               (js:javascript-error () nil))
             (setq separator (js:from-js (js:property host "separator"))
                   login (js:from-js (js:property host "login"))
                   full-name (js:from-js (js:property host "fullName"))
                   *el-user-uid* (el-from-js (js:property host "uid"))
                   *el-real-uid* (el-from-js (js:property host "realUid"))
                   *el-group-gid* (el-from-js (js:property host "gid"))
                   *el-real-gid* (el-from-js (js:property host "realGid")))
             (let ((vars (js:property host "entries")))
               (dotimes (i (el-from-js (js:property vars "length")))
                 (push (el-process-entry (js:from-js (js:property vars i))) entries))))))))
    (el-set (el-intern "initial-environment") (copy-list entries))
    (el-set (el-intern "process-environment") entries)
    (el-set (el-intern "system-name") system-name)
    (el-set (el-intern "user-login-name")
            (el-process-string (or (el-environment-entry "LOGNAME" entries)
                                   (el-environment-entry "USER" entries) login)))
    (el-set (el-intern "user-real-login-name") login)
    (el-set (el-intern "user-full-name") full-name)
    (el-set (el-intern "path-separator") separator)
    (let ((path (el-environment-entry "PATH" entries))
          (shell (el-environment-entry "SHELL" entries))
          (directory (el-value (el-intern "exec-directory")))
          (windows (equal separator ";")))
      (el-set (el-intern "shell-file-name")
              (if shell (el-process-string shell) (if windows "cmd.exe" "/bin/sh")))
      (el-set (el-intern "exec-suffixes") (if windows (list ".exe" ".com" "") (list "")))
      (el-set (el-intern "exec-path")
              (when path
                (let ((text (el-process-string path)))
                  (append (loop for start = 0 then (1+ end)
                                for end = (position (char separator 0) text :start start)
                                collect (unless (= start (or end (length text))) (subseq text start end))
                                while end)
                          (when directory (list directory))))))))
  (values))

;; System processes are independent of the editor's child process registry.
(defun el-system-process-handler (operation)
  (let ((find (el-intern "find-file-name-handler")))
    (when (el-fboundp find)
      (el-funcall find (el-value (el-intern "default-directory")) operation))))

(miricl:target-case
  (:browser)
  (:wasi)
  (t
   (defun el-linux-procfs ()
     (when (and *el-process-available* (miricl:node-p)
                (equal (js:from-js (js:property (js:global "process") "platform")) "linux"))
       (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:fs"))))

   (def-el "list-system-processes" ()
     "Return the numerical IDs of running processes, or nil if unavailable."
     (let* ((op (el-intern "list-system-processes")) (handler (el-system-process-handler op)))
       (if handler (el-funcall handler op)
           (let ((fs (el-linux-procfs)))
             (when fs
               (handler-case
                   (let ((files (js:invoke fs "readdirSync" (js:to-js "/proc"))))
                     (loop for i below (el-from-js (js:property files "length"))
                           for name = (js:from-js (js:property files i))
                           when (every #'digit-char-p name) collect (parse-integer name)))
                 (js:javascript-error () nil)))))))

   (defun el-proc-read (fs path)
     ;; A process can exit between reads or deny access to individual files.
     (handler-case
         (js:from-js (js:invoke fs "readFileSync" (js:to-js path) (js:to-js "utf8")))
       (js:javascript-error () nil)))

   (defun el-linux-memory-info ()
     ;; MemFree matches GNU's sysinfo.freeram. MemAvailable includes
     ;; memory the kernel could reclaim.
     (let* ((fs (el-linux-procfs))
            (text (and fs (el-proc-read fs "/proc/meminfo"))))
       (when text
         (loop for field in '("MemTotal:" "MemFree:" "SwapTotal:" "SwapFree:")
               for pos = (search field text)
               for value = (and pos (parse-integer text :start (+ pos (length field)) :junk-allowed t))
               unless (and value (not (minusp value))) return nil
               collect value))))

   (defun el-proc-clock-rate ()
     ;; Node has no sysconf. Query the kernel's clock tick frequency once
     ;; per session, independently of the guest's exec-path and environment.
     (or *el-process-clock-rate*
         (setq *el-process-clock-rate*
               (let ((output (el-system-command "getconf" (js:array "CLK_TCK"))))
                 (or (and output (parse-integer output :junk-allowed t)) 0)))))

   (defun el-proc-command-line (text command)
     ;; As in GNU sysdep.c, discard trailing NULs, separate arguments by
     ;; spaces and escape embedded ASCII whitespace and backslashes.
     (let ((end (position-if-not (lambda (c) (zerop (char-code c))) text :from-end t)))
       (if end
           (with-output-to-string (out)
             (loop for i from 0 to end for c = (char text i) do
               (case (char-code c)
                 (0 (write-char #\Space out))
                 ((9 10 11 12 13 32 92) (write-char #\\ out) (write-char c out))
                 (t (write-char c out)))))
           (concatenate 'string "[" command "]"))))

   (defun el-proc-status-number (status field &optional effective)
     ;; Skip Name, which can itself contain a field name. Uid and Gid
     ;; give the real ID first, followed by the effective ID.
     (let* ((start (and status (position #\Newline status)))
            (pos (and start (search field status :start2 start))))
       (when pos
         (multiple-value-bind (n next)
             (parse-integer status :start (+ pos (length field)) :junk-allowed t)
           (if effective (parse-integer status :start next :junk-allowed t) n)))))

   (defun el-linux-process-attributes (fs pid)
     ;; Linux pid_t is signed. Check the original value before conversion
     ;; so neither a fractional float nor an overflowing PID can alias a process.
     (unless (numberp pid) (el-wrong-type "numberp" pid))
     (unless (and (not (el-nan-p pid)) (<= (- #x80000000) pid #x7fffffff) (= pid (truncate pid)))
       (el-error "Process ID must be an in-range integer or integral float"))
     (let* ((path (format nil "/proc/~D/" (truncate pid)))
            (stat (el-proc-read fs (concatenate 'string path "stat")))
            ;; Field 2 is parenthesized and can contain spaces and ')'.
            (left (and stat (position #\( stat)))
            (right (and left (position #\) stat :from-end t))))
       (when (and right (< left right) (< (+ right 2) (length stat)))
         (let* ((command (subseq stat (1+ left) right))
                (pos (+ right 3)) (fields (make-array 24)) attrs)
           ;; Fields 4 through 23 in /proc/PID/stat are decimal numbers.
           (loop for i from 4 to 23 do
             (multiple-value-bind (value next) (parse-integer stat :start pos :junk-allowed t)
               (unless value (return-from el-linux-process-attributes nil))
               (setf (aref fields i) value pos next)))
           (flet ((put (key value) (when value (push (cons (el-intern key) value) attrs))))
             (put "comm" command)
             (put "state" (string (char stat (+ right 2))))
             (loop for i from 4 for key in '("ppid" "pgrp" "sess" nil "tpgid" nil
                                              "minflt" "cminflt" "majflt" "cmajflt")
                   when key do (put key (aref fields i)))
             (put "pri" (aref fields 18))
             (put "nice" (aref fields 19))
             (put "thcount" (aref fields 20))
             (put "vsize" (truncate (aref fields 23) 1024))
             (let* ((os (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:os")))
                    (status (el-proc-read fs (concatenate 'string path "status")))
                    (uid (el-proc-status-number status "Uid:" t))
                    (rss (el-proc-status-number status "VmRSS:")))
               (put "euid" uid)
               (put "egid" (el-proc-status-number status "Gid:" t))
               (when uid
                 (handler-case
                     (let ((user (js:invoke os "userInfo")))
                       (when (eql uid (el-from-js (js:property user "uid")))
                         (put "user" (js:from-js (js:property user "username")))))
                   (js:javascript-error () nil)))
               (when rss
                 (put "rss" rss)
                 (let ((total (js:from-js (js:invoke os "totalmem"))))
                   (when (plusp total) (put "pmem" (min 100d0 (/ (* 102400d0 rss) total)))))))
             (let ((hz (el-proc-clock-rate)))
               (when (plusp hz)
                 (flet ((stamp (key ticks) (put key (el-time-convert (cons ticks hz) nil))))
                   (loop for i from 14 for key in '("utime" "stime" "cutime" "cstime")
                         do (stamp key (aref fields i)))
                   (stamp "ctime" (+ (aref fields 16) (aref fields 17)))
                   (let* ((cpu (+ (aref fields 14) (aref fields 15)))
                          (uptime (el-proc-read fs "/proc/uptime")))
                     (stamp "time" cpu)
                     (when uptime
                       (let* ((seconds (js:from-js (js:call (js:global "parseFloat") (js:to-js uptime))))
                              (elapsed (unless (or (el-nan-p seconds) (el-infinite-p seconds))
                                         (- (round (* seconds hz)) (aref fields 22)))))
                         (when (and elapsed (>= elapsed 0))
                           (stamp "etime" elapsed)
                           (stamp "start" (- (car (el-time-convert nil hz)) elapsed))
                           (when (plusp elapsed) (put "pcpu" (/ (* 100d0 cpu) elapsed))))))))))
             (let ((text (el-proc-read fs (concatenate 'string path "cmdline"))))
               (when text (put "args" (el-proc-command-line text command))))
             attrs)))))

   (def-el "process-attributes" (pid)
     "Return an alist of available attributes for PID, or nil if unavailable."
     (let* ((op (el-intern "process-attributes")) (handler (el-system-process-handler op)))
       (if handler (el-funcall handler op pid)
           (let ((fs (el-linux-procfs)))
             (when fs (el-linux-process-attributes fs pid))))))))

(def-el "memory-info" ()
  "Return total and free RAM followed by total and free swap, in KiB.
Use the host of `default-directory'. Return nil when unavailable."
  (let* ((op (el-intern "memory-info")) (handler (el-system-process-handler op)))
    (if handler (el-funcall handler op)
        (miricl:target-case (:browser) (:wasi) (t (el-linux-memory-info))))))

(defun el-require-process-host (program args)
  ;; A detached JS session has no executables. Let libraries probing
  ;; optional programs handle the same condition as a failed lookup.
  (let ((message (miricl:target-case
                   (:browser "Subprocesses are unavailable in the browser")
                   (:wasi (el-signal "file-error" (list "Subprocesses are unavailable on WASI")))
                   (t (unless *el-process-available* "Subprocesses are unavailable in this session")))))
    (when message
      ;; Do not hide malformed calls behind a missing-program handler.
      (let ((command (el-process-string program)))
        (dolist (arg args) (el-process-string arg))
        (el-signal (if (zerop (length command)) "file-error" "file-missing")
                   (list "Searching for program" message program))))))

(defun el-run-process (program args &key capture (merge t) (input "") background wake separate files)
  (declare (ignorable program args capture merge input background wake separate files))
  (el-require-process-host program args)
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let* ((cwd (el-value (el-intern "default-directory")))
            (directory (el-process-string (if *el-process-file*
                                              (funcall *el-process-file* cwd :directory)
                                              cwd)))
            (name (el-process-string program))
            (command (if (and (>= (length name) 2) (string= name "/:" :end1 2))
                         (subseq name 2) name))
            (argv (mapcar #'el-process-string args)))
       (handler-case
           (let* ((arguments (apply #'js:array argv))
                  (environment (el-process-array "process-environment"))
                  (paths (el-process-array "exec-path"))
                  ;; Local processes use the buffer's exec-path, but
                  ;; connection-local suffixes describe remote executables.
                  (suffixes (let ((*el-locals* nil)) (el-process-array "exec-suffixes")))
                  (coding (and capture (or (el-value (el-intern "coding-system-for-read"))
                                           (el-intern "utf-8-unix"))))
                  (spec (and coding (el-coding coding)))
                  (result (if wake
                              (let ((request (el-host-start-process directory command arguments environment paths
                                                                    suffixes (js:callback wake) separate)))
                                ;; Finish connecting a shared output stream before
                                ;; spawning. A quit while waiting cannot strand a child.
                                (if (equal (js:typeof (js:property request "launch")) "function")
                                    (unwind-protect
                                         (progn
                                           (when (js:can-await-p) (js:await-invoke request "connect"))
                                           (js:invoke request "launch"))
                                      (js:invoke request "dispose"))
                                    request))
                              (el-host-process directory command arguments capture merge
                                               environment paths suffixes input background
                                               (if files
                                                   (apply #'js:array
                                                          (mapcar (lambda (path) (or path js:+null+)) files))
                                                   js:+null+))))
                  (file-error (js:from-js (js:property result "fileError")))
                  (dir-error (js:from-js (js:property result "directoryError")))
                  (program-error (js:from-js (js:property result "programError"))))
             (when (or (stringp file-error) (stringp dir-error) (stringp program-error))
               (el-signal (if (equal (js:from-js (js:property result "code")) "ENOENT")
                              "file-missing" "file-error")
                          (cond ((stringp file-error)
                                 (list (js:from-js (js:property result "operation")) file-error
                                       (js:from-js (js:property result "filename"))))
                                ((stringp dir-error) (list "Setting current directory" dir-error cwd))
                                (t (list "Searching for program" program-error program)))))
             (cond (wake (values result (el-from-js (js:property result "pid"))))
                   (background nil)
                   (t (values (el-from-js (js:property result "status"))
                              (when capture
                                (multiple-value-bind (text used)
                                    (el-convert-string (el-process-bytes result) coding nil t)
                                  ;; UTF-8 captures are strict. The string decoder
                                  ;; preserves bad bytes as non-Unicode characters.
                                  (when (and (eq (el-coding-base spec) (el-intern "utf-8"))
                                             (el-wide-string-p text) (some #'el-nonscalar-p text))
                                    (el-signal "file-error" (list "Invalid UTF-8 process output" program)))
                                  (el-set (el-intern "last-coding-system-used") used)
                                  text))))))
         (js:javascript-error (c)
           (el-signal "file-error"
                      (list (js:from-js (js:property (js:javascript-error-value c) "message"))
                            program))))))))

(defun el-process-filename (name &optional role)
  (if *el-process-file* (funcall *el-process-file* name role) (el-process-string name)))

(defun el-call-process (program input destination args &optional infile)
  (let ((merge t) (marker (el-intern ":file")) outfile errfile files)
    (when (and (consp destination) (not (eq (car destination) marker)))
      ;; Like callproc.c, only a second element selects stderr.  A dotted
      ;; pair such as (BUFFER . t) keeps the default merged output.
      (when (consp (cdr destination))
        (el-list-length destination)
        (setq merge (second destination)))
      (setq destination (first destination))
      (unless (or (null merge) (eq merge t))
        (setq errfile (el-process-filename merge) merge nil)))
    (when (and (consp destination) (eq (car destination) marker))
      (let ((file (cdr destination)))
        (when (consp file) (el-list-length file))
        (setq outfile (el-process-filename (if (consp file) (car file) file)) destination nil)))
    (when (or infile outfile errfile)
      (setq files (list infile outfile errfile)))
    (when (eql destination 0)
      (return-from el-call-process (el-run-process program args :input input :files files :background t)))
    (let ((receive (when destination
                     (unless *el-process-receiver* (el-error "Use process-lines without editor buffers"))
                     (funcall *el-process-receiver* destination))))
      (multiple-value-bind (status text)
          (el-run-process program args :capture (not (null receive)) :merge merge :input input :files files)
        (when (and receive (plusp (length text))) (funcall receive text))
        status))))

(def-el "call-process" (program &optional infile destination display &rest args)
  "Run PROGRAM with ARGS and wait for its exit status. INFILE defaults to the null device.
Discard output with nil, redirect to (:file NAME), or insert output in a buffer.
Output defaults to UTF-8. Bind coding-system-for-read to no-conversion for raw bytes.
With DESTINATION 0, discard output and return nil immediately."
  (declare (ignore display))
  (el-call-process program "" destination args (and infile (el-process-filename infile :input))))

(def-el "call-process-region" (start end program &optional delete destination display &rest args)
  "Send the region, the entire buffer for nil START, or string START to PROGRAM.
If DELETE is non-nil, delete the region before running PROGRAM."
  (declare (ignore display))
  (el-require-process-host program args)
  (unless (el-string-p program) (el-wrong-type "stringp" program))
  (let ((input (cond ((el-string-p start)
                      (when delete (el-wrong-type "integer-or-marker-p" start))
                      (el-string (if (el-byte-string-p start) (el-utf8-decode start) start)))
                     (*el-process-region* (funcall *el-process-region* start end delete))
                     (t (el-error "Buffer process input requires an editor")))))
    (el-call-process program input destination args)))

(defun el-address-number (text start end radix bits)
  ;; Require digits only and reject overflow before accumulating a bignum
  ;; proportional to the input length.
  (when (< start end)
    (loop with n = 0 with limit = (ash 1 bits)
          for i from start below end for c = (char text i)
          for digit = (and (< (char-code c) 128) (digit-char-p c radix))
          unless digit return nil
          do (setq n (+ (* n radix) digit))
          when (>= n limit) return nil
          finally (return n))))

(defun el-ipv4-number (text start end extended)
  ;; In a numeric lookup, each component before the last supplies one byte.
  ;; The final component holds all remaining bits. An IPv6 dotted tail and
  ;; Node interface addresses always require four decimal octets.
  (loop with address = 0
        for bits downfrom 32 to 8 by 8
        for i = start then (1+ dot)
        for dot = (position #\. text :start i :end end)
        for stop = (or dot end)
        for zero = (and (< (1+ i) stop) (char= (char text i) #\0))
        for hex = (and extended zero (find (char text (1+ i)) "xX"))
        for part = (el-address-number text (if hex (+ i 2) i) stop
                                      (cond (hex 16) ((and extended zero) 8) (t 10))
                                      (if dot 8 bits))
        unless (and part (or extended (not zero))) return nil
        unless dot return (when (or extended (= bits 8)) (+ address part))
        do (incf address (ash part (- bits 8)))))

(defun el-ipv4-vector (number)
  (vector (ldb (byte 8 24) number) (ldb (byte 8 16) number)
          (ldb (byte 8 8) number) (ldb (byte 8 0) number) 0))

(defun el-interface-address (text ipv6 &optional extended)
  ;; Emacs reserves a final zero for the port. Numeric scope IDs do not
  ;; appear in the resulting vector.
  (when (stringp text)
    (unless ipv6
      (let ((n (el-ipv4-number text 0 (length text) extended)))
        (return-from el-interface-address (when n (el-ipv4-vector n)))))
    (let* ((scope (position #\% text)) (size (or scope (length text))))
      (when (and scope (not (el-address-number text (1+ scope) (length text) 10 32)))
        (return-from el-interface-address nil))
      (labels ((parts (start end)
                 (when (< start end)
                   (loop for i = start then (1+ next)
                         for next = (position #\: text :start i :end end)
                         for stop = (or next end)
                         for count from 1
                         when (> count 8) do (return-from el-interface-address nil)
                         if (and (= stop size) (find #\. text :start i :end end))
                           append (let ((n (el-ipv4-number text i end nil)))
                                    (unless n (return-from el-interface-address nil))
                                    (list (ash n -16) (logand n #xffff)))
                         else collect
                           (or (and (<= (- stop i) 4) (el-address-number text i stop 16 16))
                               (return-from el-interface-address nil))
                         while next))))
        (let* ((gap (search "::" text :end2 size))
               (left (parts 0 (or gap size)))
               (right (and gap (parts (+ gap 2) size)))
               (zeros (- 8 (length left) (length right))))
          (when (if gap (plusp zeros) (zerop zeros))
            (concatenate 'vector left (make-list zeros :initial-element 0) right '(0))))))))

(defun el-numeric-address (text family)
  (if (find #\: text)
      (let ((addr (el-interface-address text t)))
        (cond ((not (eq family (el-intern "ipv4"))) addr)
              ;; An IPv4-mapped IPv6 address has a 0:0:0:0:0:ffff prefix.
              ((and addr (= (aref addr 5) #xffff)
                    (loop for i below 5 always (zerop (aref addr i))))
               (el-ipv4-vector (+ (ash (aref addr 6) 16) (aref addr 7))))))
      (unless (eq family (el-intern "ipv6")) (el-interface-address text nil t))))

(def-el "network-lookup-address-info" (name &optional family hints)
  "Return a list of numeric addresses for ASCII NAME, or nil on failure.
FAMILY may restrict results to ipv4 or ipv6. Accept numeric addresses
and, unless HINTS is numeric, localhost. No DNS queries are sent."
  (setq name (el-check-string name))
  (unless (or (null family) (eq family (el-intern "ipv4")) (eq family (el-intern "ipv6")))
    (el-error "Unsupported family"))
  (unless (or (null hints) (eq hints (el-intern "numeric")))
    (el-error "Unsupported hints value"))
  ;; process.c checks the whole string before passing a NUL-terminated
  ;; name to getaddrinfo. A unibyte name has one byte per character.
  (let* ((raw (el-display-string name)) (nul (position (code-char 0) raw))
         (text (if nul (subseq raw 0 nul) raw)))
    (unless (= (el-string-bytes name) (length name))
      (el-error "Non-ASCII hostname ~A detected, please use ‘puny-encode-domain’" text))
    (let ((addr (el-numeric-address text family)))
      (cond (addr (list addr))
            ((and (null hints) (or (string-equal text "localhost")
                                   (string-equal text "localhost.")))
             (loop for ip in '("127.0.0.1" "::1")
                   for loopback = (el-numeric-address ip family)
                   when loopback collect loopback))
            (t (el-funcall (el-intern "message") "%s/0 No matching address" text)
               nil)))))

(miricl:target-case
  (:browser)
  (:wasi)
  (t
   (defun el-interface-entry (name entry full ipv6)
     (let ((addr (el-interface-address (js:from-js (js:property entry "address")) ipv6))
           (mask (when full (el-interface-address (js:from-js (js:property entry "netmask")) ipv6))))
       (when addr
         (cond ((not full) (cons name addr))
               (mask
                ;; Like GNU getifaddrs, set every host bit, also for IPv6.
                (let ((broadcast (copy-seq addr)))
                  (dotimes (i (1- (length addr)))
                    (setf (aref broadcast i)
                          (logior (aref addr i) (logxor (aref mask i) (if ipv6 65535 255)))))
                  (list name addr broadcast mask)))))))

   (defun el-network-interfaces (interfaces full family)
     (let ((names (js:invoke (js:global "Object") "keys" interfaces)) (result nil))
       (dotimes (i (el-from-js (js:property names "length")) result)
         (let* ((name (js:from-js (js:property names i)))
                (entries (js:property interfaces name)))
           (dotimes (j (el-from-js (js:property entries "length")))
             (let* ((entry (js:property entries j))
                    (type (js:from-js (js:property entry "family"))))
               (when (and (or (null family) (equal type family))
                          (or (equal type "IPv4") (equal type "IPv6")))
                 (let ((row (el-interface-entry name entry full (equal type "IPv6"))))
                   (when row (push row result))))))))))))

(def-el "network-interface-list" (&optional full family)
  "List (NAME . ADDRESS) pairs, or (NAME ADDRESS BROADCAST MASK) when FULL.
FAMILY may restrict the list to ipv4 or ipv6. Return nil if unavailable."
  (declare (ignorable full family))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (when *el-process-available*
       (let ((type (cond ((null family) nil)
                         ((eq family (el-intern "ipv4")) "IPv4")
                         ((eq family (el-intern "ipv6")) "IPv6")
                         (t (el-error "Unsupported address family")))))
         (handler-case
             (let ((os (js:invoke (js:global "process") "getBuiltinModule" (js:to-js "node:os"))))
               (el-network-interfaces (js:invoke os "networkInterfaces") full type))
           (js:javascript-error () nil)))))))

;; Address formatting is also used on hosts without network processes.
(defun el-format-network-address (address &optional omit-port)
  (cond ((el-string-p address) address)
        ((consp address) (el-format "<Family %d>" (car address)))
        ((el-vector-p address)
         (let* ((size (length address))
                (n (if (and omit-port (member size '(5 9))) (1- size) size))
                (pattern (case n
                           (4 "%d.%d.%d.%d")
                           (5 "%d.%d.%d.%d:%d")
                           (8 "%x:%x:%x:%x:%x:%x:%x:%x")
                           (9 "[%x:%x:%x:%x:%x:%x:%x:%x]:%d"))))
           (when pattern
             ;; Only validate components that appear in the output.
             (loop for i below n for part = (aref address i)
                   unless (and (integerp part) (<= 0 part (if (and (<= n 5) (< i 4)) 255 65535)))
                     return nil
                   collect part into args
                   finally (return (el-format-string pattern args nil))))))))

(el-primitives ("format-network-address" (address &optional omit-port) el-format-network-address))

(defun install-standalone-processes ()
  ;; No file name handlers or temporary buffers in the language image.
  ;; Use the same entry points as simple.el and subr.el. The public
  ;; process-lines and process-lines-ignore-status wrappers are upstream.
  (el-defvar (el-intern "process-file-side-effects") t)
  (def-el "process-file" (program &optional infile buffer display &rest args)
    (apply #'el-funcall (el-intern "call-process") program infile buffer display args))
  (def-el "process-lines-handling-status" (program status-handler &rest args)
    (multiple-value-bind (status text) (el-run-process program args :capture t)
      (cond (status-handler (el-funcall status-handler status))
            ((not (eql status 0)) (el-error "~A exited with status ~A" program status)))
      ;; Match the multibyte temporary buffer that subr.el reads from.
      (loop with newline = (if (stringp text) #\Newline 10)
            for start = 0 then (1+ end)
            for end = (position newline text :start start)
            while (< start (length text))
            collect (el-to-multibyte (subseq text start end))
            while end))))
