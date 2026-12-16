;;; base
(assert (notany #'find-package '(:swank :slynk :swank/backend :slynk-backend
                                :miricl-gray :miricl-editor-docs :asdf)))
(defparameter *initial-debugger-hook* *debugger-hook*)
(defparameter *initial-output* *standard-output*)
(defvar *nickname-reader* nil)
:ok
;;; load-asdf
(assert (load "/miricl-asdf.wasm"))
(assert (find-package :uiop))
(when *nickname-reader*
  (assert (eq *nickname-reader* #'miricl-packages:package-local-nicknames)))
(setf *nickname-reader* #'miricl-packages:package-local-nicknames)
:ok
;;; load-swank
(assert (load "/miricl-swank.wasm"))
(assert (find-package :swank))
:ok
;;; load-slynk
(assert (load "/miricl-slynk.wasm"))
(assert (find-package :slynk))
:ok
;;; first-swank
(assert (not (find-package :slynk)))
(assert (eq swank:*communication-style* :spawn))
(assert (string= swank::*swank-wire-protocol-version* "2.32.git"))
:ok
;;; first-slynk
(assert (not (find-package :swank)))
(assert (eq slynk:*communication-style* :spawn))
(assert (string= slynk::*slynk-wire-protocol-version* "1.0.43"))
:ok
;;; retain
(when *nickname-reader*
  (assert (eq *nickname-reader* #'miricl-packages:package-local-nicknames)))
(setf *nickname-reader* #'miricl-packages:package-local-nicknames)
(defun shared-methods ()
  (list (find-method #'miricl-gray:stream-listen nil
                     (list (find-class 'miricl-gray:fundamental-input-stream)))
        (find-method #'miricl-ide-mop:slot-definition-documentation nil
                     (list (find-class 'miricl-mop:slot-definition)))))
(defparameter *shared-methods* (shared-methods))
(defparameter *encoder* #'miricl-utf8:encode)
(defparameter *after-init* (find-symbol "*AFTER-INIT-HOOK*" (or (find-package :swank)
                                                               (find-package :slynk))))
(defparameter *extra-hook* (lambda () (error "An editor init hook ran twice.")))
(push *extra-hook* (symbol-value *after-init*))
(defclass editor-input (miricl-gray:fundamental-character-input-stream)
  ((chars :initform (list #\A #\B #\C) :accessor pending-letters)))
(defmethod miricl-gray:stream-read-char ((s editor-input))
  (or (pop (pending-letters s)) :eof))
(defparameter *input* (make-instance 'editor-input))
(defparameter *expected-chars* (list #\B #\C))
(defparameter *input-class* (find-class 'miricl-gray:fundamental-character-input-stream))
(defparameter *input-reader* #'miricl-gray:stream-read-char)
(defparameter *input-method* (find-method *input-reader* nil (list (find-class 'editor-input))))
(assert (char= (read-char *input*) #\A))
(miricl-packages:add-package-local-nickname "EDITOR-TEST" :miricl-gray :cl-user)
:ok
;;; retained
(assert (eq *nickname-reader* #'miricl-packages:package-local-nicknames))
(assert (eq *encoder* #'miricl-utf8:encode))
(assert (every #'eq *shared-methods* (shared-methods)))
(assert (member *extra-hook* (symbol-value *after-init*)))
(assert (eq *input-class* (find-class 'miricl-gray:fundamental-character-input-stream)))
(assert (eq *input-reader* #'miricl-gray:stream-read-char))
(assert (eq *input-method* (find-method *input-reader* nil (list (find-class 'editor-input)))))
(assert (eq (find-package :editor-test) (find-package :miricl-gray)))
(assert (char= (read-char *input*) (pop *expected-chars*)))
:ok
;;; swank
(let* ((swank::*emacs-connection*
         (swank::make-multithreaded-connection :communication-style :spawn
                                               :socket nil :socket-io *input*))
       (info (swank:connection-info))
       (modules (getf info :modules)))
  (assert (and (null (getf info :pid)) (eq (getf info :style) :spawn)))
  (assert (member "utf-8-unix" (getf (getf info :encoding) :coding-systems) :test #'equal))
  (assert (member :swank (getf info :features)))
  (assert (member "SWANK-REPL" modules :test #'equal))
  (assert (not (member "SLYNK/MREPL" modules :test #'equal)))
  (assert (equal modules (swank:swank-require '(:swank-repl :swank-arglists))))
  (assert (funcall swank::*find-module* :swank-repl))
  (assert (not (funcall swank::*find-module* :slynk/mrepl)))
  (assert (handler-case (progn (swank:swank-require :missing "/missing.lisp") nil)
            (error () t))))
(assert (and (null swank::*servers*) (null swank::*connections*)))
:ok
;;; slynk
(let* ((slynk::*emacs-connection*
         (slynk::make-multithreaded-connection :communication-style :spawn
                                               :socket nil :socket-io *input*))
       (info (slynk:connection-info))
       (modules (getf info :modules))
       (called nil)
       (slynk::*slynk-require-hook* (list (lambda (loaded) (setq called loaded)))))
  (assert (and (null (getf info :pid)) (eq (getf info :style) :spawn)))
  (assert (member "utf-8-unix" (getf (getf info :encoding) :coding-systems) :test #'equal))
  (assert (member :slynk (getf info :features)))
  (assert (not slynk-rpc:*translating-swank-to-slynk*))
  (assert (member "SLYNK/MREPL" modules :test #'equal))
  (assert (not (member "SWANK-REPL" modules :test #'equal)))
  (slynk:slynk-add-load-paths '("/nonexistent/client/contrib/"))
  (dotimes (i 2)
    (setq called nil)
    (destructuring-bind (available loaded) (slynk:slynk-require '("slynk/mrepl"))
      (assert (equal modules available))
      (assert (and (equal called loaded) (member "slynk/mrepl" loaded :test #'equal)))))
  (assert (handler-case (progn (slynk:slynk-require :missing) nil) (error () t))))
(assert (and (null slynk::*servers*) (null slynk::*connections*)))
:ok
;;; pair
(assert (not (eq (find-package :swank) (find-package :slynk))))
(assert (eq (find-class 'swank-mop:standard-class) (find-class 'slynk-mop:standard-class)))
(assert (eq #'swank-mop:class-slots #'miricl-mop:class-slots))
(assert (eq #'slynk-mop:class-slots #'miricl-mop:class-slots))
(assert (eq *debugger-hook* *initial-debugger-hook*))
(assert (eq *standard-output* *initial-output*))
;; Identical indicators from the two backends are independent. Retain the
;; original callable and exercise callbacks on both return and unwind.
(defun (setf observed-place) (value object)
  (unless object (throw 'no-place :escaped))
  (values (setf (car object) value) :stored))
(let* ((name '(setf observed-place)) (original (fdefinition name))
       (object (list nil)) (before nil) (after nil))
  (flet ((store (where) (funcall (fdefinition name) 41 where)))
    (assert (handler-case (progn (swank/backend:wrap name :test :after 42) nil)
              (error () t)))
    (assert (eq original (fdefinition name)))
    (swank/backend:wrap name :test :before (lambda (args) (setf before args)))
    (slynk-backend:wrap name :test :after (lambda (values) (setf after values)))
    (assert (equal (multiple-value-list (store object)) '(41 :stored)))
    (assert (equal before (list 41 object)))
    (assert (equal after '(41 :stored)))
    (swank/backend:unwrap name :test)
    (setf before nil)
    (assert (eq :escaped (catch 'no-place (store nil))))
    (assert (and (null before) (eq after :exited-non-locally)))
    (swank/backend:wrap name :test :replace (lambda (x place) (values place x)))
    (assert (equal (multiple-value-list (store nil)) '(nil 41)))
    (slynk-backend:unwrap name :test)
    (swank/backend:unwrap name :test)
    (assert (eq original (fdefinition name)))))
:ok
;;; utf
(let* ((bytes #(0 127 194 128 223 191 224 160 128 239 187 191 240 144 128 128 244 143 191 191))
       (text (map 'string #'code-char '(0 127 #x80 #x7ff #x800 #xfeff #x10000 #x10ffff))))
  (assert (equalp bytes (miricl-utf8:encode text)))
  (assert (string= text (miricl-utf8:decode bytes)))
  (assert (string= (subseq text 1 4) (miricl-utf8:decode bytes :start 1 :end 6)))
  (assert (equalp (subseq bytes 1 6) (miricl-utf8:encode text :start 1 :end 4)))
  (dolist (bad '(#(192 128) #(237 160 128) #(244 144 128 128) #(245 128 128 128)
                 #(194) #(223 127) #(224 159 128) #(240 143 191 191) #(128) #(256)))
    (assert (handler-case (progn (miricl-utf8:decode bad) nil) (error () t))))
  (assert (string= "héλ世界" (miricl-utf8:decode (miricl-utf8:encode "héλ世界")))))
:ok

;;; mailbox
(in-package :cl-user)
(defun check-editor-threads (package)
  (flet ((call (name &rest args) (apply (find-symbol name package) args)))
    (let* ((special (find-symbol "*THREAD-GROUP*" package))
           (native (find-symbol "EDITOR-THREAD-NATIVE" package))
           (initial (find-symbol "*INITIAL-BINDINGS*" package)))
      (progv (list special initial) (list (call "MAKE-THREAD-GROUP") nil)
        (call "SET-DEFAULT-INITIAL-BINDING" '*print-base* 16)
        (let* ((worker
                 (call "SPAWN"
                       (lambda ()
                         (let ((me (call "CURRENT-THREAD")) (reentered nil))
                           (list (call "RECEIVE-IF"
                                       (lambda (item)
                                         (unless reentered
                                           (setf reentered t)
                                           (call "SEND" me :callback))
                                         (eql item :match))
                                       3)
                                 (call "RECEIVE" 3) (call "RECEIVE" 3)
                                 (multiple-value-list (call "RECEIVE" t))
                                 (multiple-value-list (call "RECEIVE" 1/100))
                                 *print-base*)))
                       :name "client-test"))
               (id (call "THREAD-ID" worker)))
          (assert (eq worker (call "FIND-THREAD" id)))
          (progv (list special) (list (call "MAKE-THREAD-GROUP"))
            (assert (null (call "FIND-THREAD" id))))
          (call "REGISTER-THREAD" 'test worker)
          (assert (eq worker (call "FIND-REGISTERED" 'test)))
          (call "SEND" worker :first)
          (call "SEND" worker :match)
          (assert (equal (miricl-threads:join-thread (funcall native worker))
                         '(:match :first :callback (nil t) (nil t) 16)))
          (assert (null (call "FIND-THREAD" id)))
          (assert (null (call "FIND-REGISTERED" 'test)))
          (let* ((entered (miricl-threads:make-semaphore)) (finished nil)
                 (waiting (call "SPAWN"
                                (lambda ()
                                  (unwind-protect
                                       (progn (miricl-threads:signal-semaphore entered)
                                              (call "RECEIVE" 3))
                                    (setf finished t))))))
            (assert (miricl-threads:wait-on-semaphore entered :timeout 2))
            (assert (/= id (call "THREAD-ID" waiting)))
            (call "STOP-THREAD-GROUP" (symbol-value special))
            (assert (handler-case (progn (miricl-threads:join-thread (funcall native waiting)) nil)
                      (miricl-threads:abnormal-exit () t)))
            (assert finished)
            (assert (null (call "ALL-THREADS")))))))))
(check-editor-threads (or (find-package :swank/backend) (find-package :slynk-backend)))
:ok
;;; protocol
(defun rejected-result-p (value)
  (handler-case (progn (miricl-editor:wire-form value) nil) (error () t)))
(let ((cycle (cons nil nil)) (nested nil))
  (setf (cdr cycle) cycle)
  (assert (rejected-result-p cycle))
  (setf (cdr cycle) nil (car cycle) cycle)
  (assert (rejected-result-p cycle))
  (dotimes (i 80) (setf nested (list nested)))
  (assert (rejected-result-p nested))
  (let ((vector (make-array 1)) (leaf (make-string 32768 :initial-element #\x)))
    (setf (svref vector 0) vector)
    (assert (rejected-result-p vector))
    (assert (rejected-result-p (make-list 33 :initial-element leaf))))
  (let* ((value (cons 'name 1.5))
         (copy (miricl-editor:wire-form (list value value))))
    (assert (and (equal (first copy) (second copy))
                 (eq (caar copy) 'name)
                 (typep (cdar copy) 'double-float)
                 (= (cdar copy) 1.5)))))
:ok
