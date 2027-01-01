;;;; Exact Emacs timestamps and host civil time.
(in-package #:miriel)

(el-defvar (el-intern "current-time-list") t)
(el-defvar (el-intern "system-time-locale") nil)

(defun el-clock ()
  (miricl:target-case
    (:wasi (values (- (get-universal-time) 2208988800) 1))
    (t (values (truncate (js:from-js (js:call (js:property (js:global "Date") "now")))) 1000))))

(defun el-time-pair (time)
  ;; Keep integer ticks and their frequency until the requested conversion.
  (cond ((null time) (el-clock))
        ((integerp time) (values time 1))
        ((and (floatp time) (not (or (el-infinite-p time) (el-nan-p time))))
         (multiple-value-bind (mantissa exponent sign) (integer-decode-float time)
           (values (ash (* sign mantissa) (max 0 exponent)) (ash 1 (max 0 (- exponent))))))
        ((and (consp time) (integerp (car time)) (integerp (cdr time)) (plusp (cdr time)))
         (values (car time) (cdr time)))
        ((and (consp time) (integerp (car time)) (consp (cdr time)) (integerp (second time)))
         ;; Like decode_lisp_time, read only the timestamp prefix.  Older
         ;; timestamps can also put microseconds in the cdr after LOW.
         (let ((ticks (+ (ash (first time) 16) (second time))) (hz 1) (tail (cddr time)))
           (flet ((add-part (part)
                    (unless (typep part 'fixnum) (el-error "Invalid time specification"))
                    (setq ticks (+ (* ticks 1000000) part) hz (* hz 1000000))))
             (cond ((consp tail)
                    (add-part (car tail))
                    (when (consp (cdr tail)) (add-part (cadr tail))))
                   (tail (add-part tail))))
           (values ticks hz)))
        (t (el-error "Invalid time specification"))))

(defun el-time-convert (time form)
  (multiple-value-bind (ticks hz) (el-time-pair time)
    (cond ((or (eq form t) (and (null form) (not (el-value (el-intern "current-time-list")))))
           (cons ticks hz))
          ((eq form (el-intern "integer")) (floor ticks hz))
          ((or (null form) (eq form (el-intern "list")))
           (multiple-value-bind (seconds part) (floor ticks hz)
             (multiple-value-bind (micro pico) (floor (floor (* part 1000000000000) hz) 1000000)
               (list (ash seconds -16) (logand seconds 65535) micro pico))))
          ((and (integerp form) (plusp form)) (cons (floor (* ticks form) hz) form))
          (t (el-signal "error" (list "Invalid time frequency" form))))))

(el-primitives ("time-convert" (time form) el-time-convert))
(def-el "current-time" () (el-time-convert nil nil))
(def-el "float-time" (&optional time)
  (multiple-value-bind (ticks hz) (el-time-pair time)
    (float (/ ticks hz) 0d0)))
(defun el-compare-time (predicate a b)
  ;; Preserve subsecond precision even when the two clocks have
  ;; different resolutions or their ticks no longer fit in a double.
  (multiple-value-bind (ticks-a hz-a) (el-time-pair a)
    (multiple-value-bind (ticks-b hz-b) (el-time-pair b)
      (funcall predicate (* ticks-a hz-b) (* ticks-b hz-a)))))
(def-el "time-less-p" (a b)
  ;; Two nils denote the same instant, even across a clock tick.
  (and (or a b) (el-compare-time #'< a b)))
(def-el "time-equal-p" (a b)
  ;; A nil argument only equals another nil.
  (cond ((or (null a) (null b)) (eq a b))
        ((or (el-nan-p a) (el-nan-p b)) nil)
        (t (el-compare-time #'= a b))))

(defun el-time-arithmetic (function a b)
  (multiple-value-bind (at ah) (el-time-pair a)
    (multiple-value-bind (bt bh) (el-time-pair b)
      (let* ((hz (lcm ah bh))
             (ticks (funcall function (* at (truncate hz ah)) (* bt (truncate hz bh)))))
        (cond ((= hz 1) ticks)
              ((or (not (el-value (el-intern "current-time-list")))
                   (and (consp a) (integerp (cdr a))) (and (consp b) (integerp (cdr b)))
                   (not (zerop (mod 1000000000000 hz))))
               (cons ticks hz))
              (t (el-time-convert (cons ticks hz) (el-intern "list"))))))))
(def-el "time-add" (a b) (el-time-arithmetic #'+ a b))
(def-el "time-subtract" (a b) (el-time-arithmetic #'- a b))

;; timer.el owns activation, cancellation and repeating timers. As in
;; keyboard.c, only the wait loop needs to interpret the timer vector.
(dolist (name '("timer-list" "timer-idle-list"))
  (el-defvar (el-intern name) nil))
(defvar *el-idle-start* nil)

(defun el-timer-now ()
  (car (el-time-convert nil 1000000000000)))

(def-el "current-idle-time" ()
  (when *el-idle-start*
    (el-time-convert (cons (- (el-timer-now) *el-idle-start*) 1000000000000) nil)))

(defun el-start-idle ()
  (unless *el-idle-start*
    (let ((timers (el-value (el-intern "timer-idle-list"))))
      (when timers
        (el-list-length timers)
        (el-funcall (el-intern "internal-timer-start-idle"))))
    (setq *el-idle-start* (el-timer-now))))

(defun el-first-timer (entries base)
  ;; Ignore invalid entries and timers that have already run or are
  ;; still inside their callback. The two queues are sorted by timer.el.
  (loop for timer in entries
        when (and (el-vector-p timer) (= (length timer) 10) (not (aref timer 0))
                  (integerp (aref timer 1)) (typep (aref timer 2) 'fixnum)
                  (integerp (aref timer 3)) (integerp (aref timer 8)))
        return (values timer
                       (+ base (car (el-time-convert
                                     (list (aref timer 1) (aref timer 2)
                                           (aref timer 3) (aref timer 8))
                                     1000000000000))))))

(defun el-next-timer (regular idle)
  (multiple-value-bind (one time) (el-first-timer regular 0)
    (multiple-value-bind (two at) (el-first-timer idle *el-idle-start*)
      (if (and time (or (not at) (< time at))) (values one time) (values two at)))))

(defun el-timer-queues ()
  (let ((regular (el-value (el-intern "timer-list")))
        (idle (and *el-idle-start* (el-value (el-intern "timer-idle-list")))))
    (when regular (el-list-length regular))
    (when idle (el-list-length idle))
    (values regular idle)))

(defun el-timer-delay ()
  ;; Return the exact number of seconds until the next deadline.
  (when (el-thread-events-p) (return-from el-timer-delay 0))
  (multiple-value-bind (regular idle) (el-timer-queues)
    (multiple-value-bind (timer at) (el-next-timer regular idle)
      (when timer (max 0 (/ (- at (el-timer-now)) 1000000000000))))))

(defun el-check-timers ()
  ;; A new timer scheduled by a callback runs at the next wait. Copy
  ;; the spines before the first call, since handlers reuse list cells.
  (multiple-value-bind (regular idle) (el-timer-queues)
    (when (or regular idle)
      (let ((entries (copy-list regular)) (others (copy-list idle))
            (mark (el-intern "deactivate-mark")))
        (loop
          (multiple-value-bind (timer at) (el-next-timer entries others)
            (when (or (not timer) (> at (el-timer-now))) (return))
            (setf (aref timer 0) t)
            (el-with-inhibited-quit
              (progv (list mark) (list (el-binding-value mark (el-cell mark)))
                (el-funcall (el-intern "timer-event-handler") timer)))))))))

(defun el-wait-for-events (duration ready &optional inhibit-timers)
  ;; Use one deadline for the entire wait, including filters and timers.
  ;; Nil means no deadline. Zero polls once, without parking the thread.
  (let ((end (when duration
               (+ (get-internal-real-time) (ceiling (* duration internal-time-units-per-second)))))
        (gate (when (and (or (not duration) (plusp duration))
                         (or *el-process-available* (some #'el-local-process-p *el-processes*)))
                (miricl-threads:make-semaphore))))
    (unwind-protect
         (loop
           (el-dispatch-thread-events)
           (unless inhibit-timers (el-check-timers))
           (when gate
             (miricl-threads:without-interrupts (pushnew gate *el-process-waiters*)))
           (let ((input (funcall ready)))
             (when input (return input)))
           (let* ((next (unless inhibit-timers (el-timer-delay)))
                  (left (when end (/ (- end (get-internal-real-time)) internal-time-units-per-second)))
                  (delay (if (and left next) (min left next) (or left next))))
             (when (and left (not (plusp left))) (return))
             (unless (or gate delay) (return))
             (el-thread-wait
              (lambda ()
                (if gate (miricl-threads:wait-on-semaphore gate :timeout delay)
                    (sleep delay))))))
      (when gate
        (miricl-threads:without-interrupts
          (setq *el-process-waiters* (delete gate *el-process-waiters*)))))))

(defun el-wait-with-timers (duration &optional ready)
  (el-wait-for-events duration
    (lambda ()
      (el-dispatch-process-output)
      (and ready (funcall ready)))))

(defun el-sleep-for (seconds &optional (milliseconds nil supplied))
  (unless (realp seconds) (el-wrong-type "numberp" seconds))
  (when (and milliseconds (not (typep milliseconds 'fixnum))) (el-wrong-type "fixnump" milliseconds))
  (let ((duration (+ seconds (/ (or milliseconds 0) 1000))))
    (when (plusp duration)
      (let ((*el-frames* (el-primitive-frames
                          (list* t (el-intern "sleep-for") seconds (when supplied (list milliseconds))))))
        (el-wait-with-timers duration))))
  nil)
(el-primitives ("sleep-for" (seconds &optional milliseconds) el-sleep-for))

(def-el "funcall-with-delayed-message" (timeout message function)
  (unless (realp timeout) (el-wrong-type "numberp" timeout))
  (unless (el-string-p message) (el-wrong-type "stringp" message))
  ;; A regular Elisp timer only runs while waiting for input. This
  ;; message must also be delivered during a computation, in the
  ;; caller's bindings. Cancel even when FUNCTION exits nonlocally.
  (if (and (el-infinite-p timeout) (plusp timeout))
      (el-funcall function)
      (let* ((owner (miricl-threads:current-thread))
             (cancel (miricl-threads:make-semaphore))
             (active t)
             (end (+ (get-internal-real-time)
                     (if (and (not (el-nan-p timeout)) (plusp timeout))
                         (ceiling (* (rational timeout) internal-time-units-per-second)) 0))))
        (flet ((display ()
                 (when active (el-funcall (el-intern "message") "%s" message))))
          (unwind-protect
               (progn
                 (miricl-threads:make-thread
                  (lambda ()
                    (let ((delay (max 0 (/ (- end (get-internal-real-time))
                                           internal-time-units-per-second))))
                      (unless (miricl-threads:wait-on-semaphore cancel :timeout delay)
                        (miricl-threads:without-interrupts
                          (when active (miricl-threads:interrupt-thread owner #'display))))))
                  :name "Delayed message")
                 (el-funcall function))
            (setq active nil)
            (miricl-threads:signal-semaphore cancel))))))

;; Calendar fields use Date and the host time zone database.
(miricl:target-case
  (:wasi)
  (t
   ;; Local to this Lisp image. In particular a browser page can host
   ;; several independent editors, all sharing the same wall clock.
   (defvar *el-local-time-zone* nil)

   (defun el-date-ms (date)
     (let ((ms (js:invoke date "getTime")))
       (unless (js:from-js (js:invoke (js:global "Number") "isFinite" ms))
         (el-error "Date out of range"))
       (truncate (js:from-js ms))))

   (defun el-date (ms rule)
     (let* ((stamp (if rule (+ ms (* 1000 (first rule))) ms))
            (date (js:new (js:global "Date") (js:to-js (float stamp 0d0)))))
       (el-date-ms date)
       date))

   (defun el-year-days (year)
     (if (and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))) 366 365))

   (defun el-month-base (year month)
     (+ (aref #(0 31 59 90 120 151 181 212 243 273 304 334 365) month)
        (if (and (> month 1) (= 366 (el-year-days year))) 1 0)))

   ;; A TZ name with no explicit rules belongs to the host database.
   ;; POSIX offsets count west of Greenwich, Emacs offsets count east.
   (defun el-posix-zone (text)
     (let ((i 0) (n (length text)))
       (labels ((fail () (return-from el-posix-zone nil))
                (take (c)
                  (when (and (< i n) (char= (char text i) c)) (incf i)))
                (zone-name ()
                  (let* ((quoted (take #\<)) (begin i))
                    (loop for k from i below n for c = (char text k)
                          while (or (char<= #\a c #\z) (char<= #\A c #\Z)
                                    (and quoted (or (digit-char-p c) (find c "+-"))))
                          do (incf i))
                    (when (< (- i begin) 3) (fail))
                    (prog1 (subseq text begin i) (when (and quoted (not (take #\>))) (fail)))))
                (digits (min max)
                  (let ((begin i) (value 0))
                    (loop for k from i below n for digit = (digit-char-p (char text k))
                          while digit do (incf i) (setf value (+ (* 10 value) digit))
                          when (> value max) do (fail))
                    (when (or (= i begin) (< value min)) (fail))
                    value))
                (clock (max)
                  (let* ((sign (cond ((take #\-) -1) (t (take #\+) 1)))
                         (seconds (* 3600 (digits 0 max))))
                    (when (take #\:)
                      (incf seconds (* 60 (digits 0 59)))
                      (when (take #\:) (incf seconds (digits 0 59))))
                    (* sign seconds)))
                (transition ()
                  (let ((date (cond ((take #\M)
                                     (list (1- (digits 1 12)) (progn (or (take #\.) (fail)) (digits 1 5))
                                           (progn (or (take #\.) (fail)) (digits 0 6))))
                                    ((take #\J) (list (digits 1 365)))
                                    (t (digits 0 365)))))
                    (cons (if (take #\/) (clock 167) 7200) date))))
         (let* ((std (zone-name)) (base (- (clock 24))) (standard (list base std)))
           (if (= i n) standard
               (let* ((dst (zone-name))
                      (offset (if (take #\,) (+ base 3600)
                                  (prog1 (- (clock 24)) (or (take #\,) (fail)))))
                      (start (transition)))
                 (or (take #\,) (fail))
                 (let ((end (transition)))
                   (unless (= i n) (fail))
                   (values standard (list offset dst) start end))))))))

   (defun el-transition-day (year date)
     (flet ((leaps (y)
              (- (+ (floor (1- y) 4) (floor (1- y) 400)) (floor (1- y) 100))))
       (let ((jan (+ (* 365 (- year 1970)) (- (leaps year) (leaps 1970)))))
         (+ jan
            (cond ((integerp date) date)
                  ;; Julian day one starts on January 1 and skips February 29.
                  ((null (cdr date)) (if (and (>= (car date) 60) (= 366 (el-year-days year)))
                                         (car date) (1- (car date))))
                  ;; The epoch was a Thursday. Week five means the last
                  ;; occurrence of the given weekday in this month.
                  (t (destructuring-bind (month week weekday) date
                       (let* ((first (el-month-base year month))
                              (day (+ first (mod (- weekday 4 jan first) 7) (* 7 (1- week)))))
                         (if (>= day (el-month-base year (1+ month))) (- day 7) day)))))))))

   (defun el-last-transition (ms rule offset)
     ;; The transition time is local to the zone in effect *before*
     ;; the change. Compare dates in that frame even at the year boundary.
     (let* ((shift (* 1000 (- (car rule) offset)))
            (local (- ms shift))
            (year (truncate (js:from-js (js:invoke (el-date local nil) "getUTCFullYear"))))
            (day (el-transition-day year (cdr rule))))
       (when (> (* day 86400000) local)
         (setf day (el-transition-day (1- year) (cdr rule))))
       (+ shift (* day 86400000))))

   (defun el-daylight-p (ms standard daylight start end)
     (> (el-last-transition ms start (car standard))
        (el-last-transition ms end (car daylight))))

   (defun el-date-part (date locale options field)
     (let* ((constructor (js:property (js:global "Intl") "DateTimeFormat"))
            (formatter (js:new constructor (js:to-js locale) options)))
       (unless field (return-from el-date-part (js:from-js (js:invoke formatter "format" date))))
       (let ((parts (js:invoke formatter "formatToParts" date)))
         (dotimes (i (el-from-js (js:property parts "length")))
           (let ((part (js:property parts i)))
             (when (equal (js:from-js (js:property part "type")) field)
               (return-from el-date-part (js:from-js (js:property part "value")))))))))

   (defun el-zone-part (ms zone style)
     (let ((options (js:object "timeZoneName" style)))
       (when (stringp zone) (js:define-data-property options "timeZone" zone))
       (or (el-date-part (js:to-js (float ms 0d0)) "en-GB" options "timeZoneName")
           (el-error "Missing time zone name"))))

   (defun el-host-zone (ms zone)
     (when (stringp zone)
       (multiple-value-bind (standard daylight start end) (el-posix-zone zone)
         (when standard
           (if (and daylight (el-daylight-p ms standard daylight start end))
               (return-from el-host-zone (values daylight t))
               (return-from el-host-zone (values standard nil))))))
     (let* ((text (el-zone-part ms zone "longOffset"))
            ;; Intl signs are the reverse of POSIX signs.
            (offset (if (equal text "GMT") 0
                        (let ((rule (el-posix-zone text))) (when rule (- (car rule))))))
            (label (el-zone-part ms zone "long")))
       (unless offset (el-error "Unsupported time zone offset ~A" text))
       ;; Intl has no DST flag. Only use an explicit indication, leaving
       ;; it unknown otherwise, as specified by decode-time.
       (values (list offset (el-zone-part ms zone "short"))
               (cond ((or (search " Daylight Time" label) (search " Summer Time" label)) t)
                     ((or (search " Standard Time" label) (equal label "Greenwich Mean Time")
                          (equal label "Coordinated Universal Time")) nil)
                     (t -1)))))

   (defun el-zone-digits (seconds &optional colons)
     ;; An unnamed fixed zone uses the shortest compact offset. For %z
     ;; the colon count determines which components must be printed.
     (multiple-value-bind (hours remainder) (floor (abs seconds) 3600)
       (multiple-value-bind (minutes rest) (floor remainder 60)
         (with-output-to-string (out)
           (format out "~A~2,'0D" (if (minusp seconds) "-" "+") hours)
           (let ((separator (if (and colons (plusp colons)) ":" "")))
             (when (or (and colons (< colons 3)) (plusp remainder))
               (format out "~A~2,'0D" separator minutes))
             (when (or (eql colons 2) (and (or (null colons) (eql colons 3)) (plusp rest)))
               (format out "~A~2,'0D" separator rest)))))))

   (defun el-time-zone (ms zone)
     (setq zone (or zone *el-local-time-zone*))
     (flet ((invalid () (el-signal "error" (list "Invalid time zone specification" zone))))
       (cond ((or (eq zone t) (eql zone 0)) (list 0 "GMT"))
             ((integerp zone) (list zone (el-zone-digits zone)))
             ((and (consp zone) (integerp (car zone)) (= 2 (el-list-length zone)))
              (unless (el-string-p (second zone)) (el-wrong-type "stringp" (second zone)))
              (list (car zone) (second zone)))
             ((or (null zone) (eq zone (el-intern "wall")) (el-string-p zone))
              (handler-case (el-host-zone ms (when (el-string-p zone) (el-string zone)))
                (js:javascript-error () (invalid))))
             (t (invalid)))))

   (def-el "set-time-zone-rule" (tz)
     ;; setenv in env.el also updates process-environment. Direct calls
     ;; change the clock rule alone. Validate before replacing it.
     (let ((zone (unless (eq tz (el-intern "wall")) tz)))
       (when zone (el-time-zone 0 zone))
       (setq *el-local-time-zone*
             (cond ((el-string-p zone) (copy-seq (el-string zone)))
                   ((consp zone) (list (car zone) (copy-seq (second zone))))
                   (t zone))))
     nil)

   (def-el "current-time-zone" (&optional time zone)
     (values (el-time-zone (car (el-time-convert time 1000)) zone)))

   (def-el "decode-time" (&optional time zone form)
     (multiple-value-bind (ticks hz) (el-time-pair time)
       (multiple-value-bind (seconds fraction) (floor ticks hz)
         ;; Date supplies only the Gregorian fields. Retain the original
         ;; subsecond ticks, including times just before the epoch.
         (let ((ms (* 1000 seconds)))
           (multiple-value-bind (rule daylight) (el-time-zone ms zone)
             (let ((date (el-date ms rule)))
               (flet ((part (field) (truncate (js:from-js (js:invoke date field)))))
                 (let ((sec (part "getUTCSeconds")))
                   (list (if (and (eq form t) (/= hz 1)) (cons (+ (* sec hz) fraction) hz) sec)
                         (part "getUTCMinutes") (part "getUTCHours") (part "getUTCDate")
                         (1+ (part "getUTCMonth")) (part "getUTCFullYear") (part "getUTCDay")
                         (if (numberp daylight) (truncate daylight) daylight) (first rule))))))))))

   (defun el-wall-offset (ms zone dst)
     (when (el-string-p zone) (setq zone (el-string zone)))
     (when (stringp zone)
       (multiple-value-bind (standard daylight start end) (el-posix-zone zone)
         (when daylight
           ;; Try both instants in a repeated hour. With unknown DST
           ;; prefer standard time when both map back to this clock.
           (dolist (candidate (list standard daylight))
             (let ((summer (eq candidate daylight)) (instant (- ms (* 1000 (car candidate)))))
               (when (and (or (eql dst -1) (eq dst summer))
                          (eq summer (el-daylight-p instant standard daylight start end)))
                 (return-from el-wall-offset (car candidate)))))
           ;; In a spring gap a guessed time advances by the size of the gap.
           (unless (eql dst -1) (el-error "Nonexistent local time"))
           (return-from el-wall-offset (min (car standard) (car daylight))))
         (when standard (return-from el-wall-offset (car standard)))))
     (let ((offset (car (el-time-zone ms zone))))
       (when (and (stringp zone) (/= offset (car (el-time-zone (- ms (* 1000 offset)) zone))))
         (el-error "Ambiguous or nonexistent local time"))
       offset))

   (def-el "encode-time" (time &rest rest)
     (let* ((fields (if rest (cons time rest) time))
            (n (el-list-length fields)))
       (cond (rest
              (when (< n 6) (el-signal "wrong-number-of-arguments" (list (el-intern "encode-time") n))))
             ((and (/= n 6) (< n 9)) (el-wrong-type "consp" nil)))
       (loop for i from 1 to 5 for field = (nth i fields)
             unless (integerp field) do (el-wrong-type "integerp" field))
       (multiple-value-bind (ticks hz) (el-time-pair (first fields))
         (multiple-value-bind (sec fraction) (floor ticks hz)
           (let* ((zone (or (when (> n 6) (if rest (car (last rest)) (ninth fields)))
                            *el-local-time-zone*))
                  (local (or (null zone) (eq zone (el-intern "wall"))))
                  (date (el-date 0 nil)))
             ;; setFullYear avoids Date's mapping of years 0..99 to 1900..1999.
             (js:invoke date (if local "setFullYear" "setUTCFullYear")
                        (js:to-js (float (sixth fields) 0d0))
                        (js:to-js (float (1- (fifth fields)) 0d0))
                        (js:to-js (float (fourth fields) 0d0)))
             (js:invoke date (if local "setHours" "setUTCHours")
                        (js:to-js (float (third fields) 0d0)) (js:to-js (float (second fields) 0d0))
                        (js:to-js (float sec 0d0)) (js:to-js 0))
             (let* ((ms (el-date-ms date))
                    (dst (if (or rest (= n 6)) -1 (eighth fields)))
                    (offset (if local 0 (el-wall-offset ms zone dst)))
                    (epoch (- (truncate ms 1000) offset)))
               (cond ((/= hz 1) (cons (+ (* epoch hz) fraction) hz))
                     ((el-value (el-intern "current-time-list")) (list (ash epoch -16) (logand epoch 65535)))
                     (t epoch))))))))

   (defun el-calendar-week (code year month day weekday)
     (let* ((ordinal (+ day (el-month-base year month)))
            (monday (mod (1- weekday) 7)))
       (case code
         (#\j ordinal)
         ((#\U #\W) (floor (- (+ ordinal 6) (if (char= code #\U) weekday monday)) 7))
         (otherwise
          ;; An ISO week belongs to the year containing its Thursday.
          (let ((thursday (- (+ ordinal 3) monday)))
            (cond ((< thursday 1) (decf year) (incf thursday (el-year-days year)))
                  ((> thursday (el-year-days year)) (decf thursday (el-year-days year)) (incf year)))
            (case code
              (#\G year)
              (#\g (abs (rem year 100)))
              (#\V (ceiling thursday 7))))))))

   (defun el-local-date-text (code date utc)
     (let ((locale (el-locale-name "LC_TIME" (el-value (el-intern "system-time-locale")))))
       (when locale
         (let* ((field (case code ((#\a #\A) "weekday") ((#\b #\B #\h) "month")
                             ((#\p #\P) "dayPeriod")))
                (options (case code
                           (#\x (js:object "dateStyle" "short"))
                           (#\X (js:object "timeStyle" "medium"))
                           (#\c (js:object "dateStyle" "medium" "timeStyle" "medium"))
                           ((#\p #\P) (js:object "hour" "numeric" "hour12" t))
                           (otherwise (js:object field (if (upper-case-p code) "long" "short"))))))
           ;; A fixed offset has already been applied to the Date.
           (when utc (js:define-data-property options "timeZone" "UTC"))
           (handler-case (el-date-part date locale options field)
             (js:javascript-error () nil))))))

   (defun el-english-time-name (code index)
     (let ((name (if (find code "aA")
                     (aref #("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday") index)
                     (aref #("January" "February" "March" "April" "May" "June" "July" "August"
                             "September" "October" "November" "December") index))))
       (if (upper-case-p code) name (subseq name 0 3))))

   (defun el-write-time-fraction (out instant width pad)
     ;; Unlike integer fields, %N discards excess places on the right.
     (let ((hz (cdr instant)) (pending 0))
       (loop with fraction = (mod (car instant) hz) repeat (or width 9) do
         (multiple-value-bind (digit rest) (floor (* fraction 10) hz)
           (if (zerop digit) (incf pending)
               (progn
                 (dotimes (j pending) (write-char #\0 out))
                 (write-char (digit-char digit) out)
                 (setq pending 0)))
           (setq fraction rest)))
       (unless (eql pad #\-)
         (dotimes (j pending) (write-char (if (eql pad #\_) #\Space #\0) out)))))

   (defun el-write-time-field (out text width pad)
     ;; Blank padding precedes the sign. Zero padding follows it.
     (let ((zeros (member pad '(#\0 #\+))) (start 0))
       (when (and zeros (plusp (length text)) (find (char text 0) "+-"))
         (write-char (char text 0) out)
         (incf start))
       (unless (eql pad #\-)
         (dotimes (i (- width (length text))) (write-char (if zeros #\0 #\Space) out)))
       (write-string text out :start start)))

   (defun el-write-time-value (out code value pad width upper invert)
     (let* ((default (cond ((find code "YGF") 4) ((char= code #\j) 3)
                           ((find code "CdegHIklmMSUVWy") 2) (t 0)))
            (digits (or width default)))
       (if (integerp value)
           (let ((plus (and (eql pad #\+) (find code "YGF") (>= value 0)
                            (or (> digits 4) (> value 9999)))))
             (el-write-time-field out (if plus (format nil "+~D" value) (princ-to-string value))
                                  digits (or pad (if (find code "ekl") #\_ #\0))))
           (progn
             (when (or (char= code #\P) (and invert (find code "pZ")))
               (setq value (string-downcase value)))
             (when (or upper (and invert (find code "aAbBh")))
               (setq value (string-upcase value)))
             (el-write-time-field out value digits pad)))))

   (defun el-time-directive (out pattern start instant render)
     ;; START points at the percent sign. Return the next unread position.
     (let ((size (length pattern)) (i (1+ start))
           (pad nil) (upper nil) (invert nil) (width nil) (colons 0))
       (loop while (and (< i size) (find (char pattern i) "0+_-^#")) do
         (case (char pattern i)
           (#\^ (setq upper t)) (#\# (setq invert t)) (otherwise (setq pad (char pattern i))))
         (incf i))
       (loop while (and (< i size) (digit-char-p (char pattern i))) do
         (setq width (+ (* 10 (or width 0)) (digit-char-p (char pattern i))))
         (when (>= width array-total-size-limit) (el-error "Time field too wide"))
         (incf i))
       (loop while (and (< i size) (char= (char pattern i) #\:)) do (incf colons) (incf i))
       (let ((code (when (< i size) (char pattern i))))
         (when code (incf i))
         (cond
           ((or (not code) (and (plusp colons) (or (> colons 3) (char/= code #\z))))
            (write-string pattern out :start start :end i))
           ((char= code #\N) (el-write-time-fraction out instant width pad))
           ((char= code #\z)
            ;; Only the first digit of the hour is padding.
            (let* ((text (el-zone-digits (funcall render code) colons))
                   (raw (if (eql #\0 (char text 1)) (concatenate 'string (subseq text 0 1) (subseq text 2)) text)))
              (el-write-time-field out raw (or width (length text)) (or pad #\0))))
           ((char= code #\F)
            ;; The six columns for -MM-DD count toward the total width.
            (el-write-time-value out code (funcall render #\Y) (or pad (if width #\0 #\+))
                                 (if width (max 0 (- width 6)) 4) nil nil)
            (format out "-~2,'0D-~2,'0D" (funcall render #\m) (funcall render #\d)))
           (t (let ((value (funcall render code)))
                (if value (el-write-time-value out code value pad width upper invert)
                    (write-string pattern out :start start :end i))))))
       i))

   (defun el-format-time (pattern time zone &optional english)
     (unless (el-string-p pattern) (el-wrong-type "stringp" pattern))
     (setq pattern (el-string pattern) zone (or zone *el-local-time-zone*))
     (let* ((instant (el-time-convert time t))
            (ms (car (el-time-convert instant 1000)))
            (rule (when zone (el-time-zone ms zone)))
            (date (el-date ms rule))
            (prefix (if rule "getUTC" "get"))
            (size (length pattern)) (i 0))
       (with-output-to-string (out)
         (labels
             ((part (field)
                (truncate (js:from-js (js:invoke date (concatenate 'string prefix field)))))
              (zone-info () (or rule (setq rule (el-time-zone ms zone))))
              (calendar (code)
                (el-calendar-week code (part "FullYear") (part "Month") (part "Date") (part "Day")))
              (render (code)
                (or (when (and (not english) (find code "aAbBhpPcxX"))
                      (el-local-date-text code date zone))
                    (case code
                      (#\% "%") (#\t (string #\Tab)) (#\n (string #\Newline))
                      ((#\a #\A #\b #\B #\h)
                       (el-english-time-name code (part (if (find code "aA") "Day" "Month"))))
                      ((#\p #\P) (if (< (part "Hours") 12) "AM" "PM"))
                      (#\z (first (zone-info)))
                      (#\Z (el-string (second (zone-info))))
                      ((#\D #\x) (format nil "~2,'0D/~2,'0D/~2,'0D" (1+ (part "Month")) (part "Date")
                                          (abs (rem (part "FullYear") 100))))
                      (#\R (format nil "~2,'0D:~2,'0D" (part "Hours") (part "Minutes")))
                      ((#\T #\X) (format nil "~2,'0D:~2,'0D:~2,'0D" (part "Hours") (part "Minutes") (part "Seconds")))
                      (#\r (el-format-time "%I:%M:%S %p" instant zone english))
                      (#\c (el-format-time "%a %b %e %T %Y" instant zone t))
                      (#\y (abs (rem (part "FullYear") 100)))
                      (#\Y (part "FullYear"))
                      (#\C (let ((year (part "FullYear"))) (if (< -100 year 0) "-0" (truncate year 100))))
                      (#\m (1+ (part "Month")))
                      ((#\d #\e) (part "Date"))
                      (#\q (1+ (floor (part "Month") 3)))
                      (#\u (1+ (mod (1- (part "Day")) 7)))
                      (#\w (part "Day"))
                      ((#\j #\g #\G #\U #\V #\W) (calendar code))
                      ((#\H #\k) (part "Hours"))
                      ((#\I #\l) (1+ (mod (1- (part "Hours")) 12)))
                      (#\M (part "Minutes"))
                      (#\S (part "Seconds"))
                      (#\s (floor ms 1000))))))
           (loop while (< i size) for c = (char pattern i) do
             (if (char= c #\%)
                 (setq i (el-time-directive out pattern i instant #'render))
                 (progn (write-char c out) (incf i))))))))

   (def-el "format-time-string" (pattern &optional time zone)
     (el-format-time pattern time zone))

   (def-el "current-time-string" (&optional time zone)
     ;; ctime uses English names and an unpadded year even in a different locale.
     (el-utf8-encode (el-format-time "%a %b %e %T %-Y" time zone t)))))
