;;;; This file is compiled in the selected backend's package. A debugger
;;;; command runs in the stopped thread, inside its original restart extent.
(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defimplementation call-with-debugger-hook (hook fun)
  (let ((miricl-debugger:*invoke-debugger-hook* hook))
    (funcall fun)))

(defvar *miricl-frames* nil)
(defvar *miricl-frame-command* (miricl-compiler::compiler-primitive 10 1 "%%DEBUGGER"))

;; The bounded backtrace includes optimized frames. Resolve the saved row
;; against the runtime's private call depths once, then retain that exact
;; activation even if another debugger stop intervenes.
(defun miricl-frame-list ()
  (let* ((stop miricl-debugger::*stopped-stack*)
         (depth (car stop))
         (stack (or (cdr stop) (miricl-debugger::%active-stack))))
    (loop for (name . entry) in stack
          for index from 0
          for activation = (and depth (< index depth) (- depth index))
          collect (list name entry
                        (and activation (funcall *miricl-frame-command* 32 activation))
                        (and activation (funcall *miricl-frame-command* 36 activation))))))

(defimplementation call-with-debugging-environment (debugger-loop-fn)
  (let ((*miricl-frames* (miricl-frame-list))
        (miricl-debugger::*stopped-stack* nil))
    (funcall debugger-loop-fn)))

(defun miricl-frame (index)
  (unless (and (typep index '(integer 0 *)) (< index (length *miricl-frames*)))
    (error 'control-error))
  (nth index *miricl-frames*))

(defun miricl-live-frame (index)
  (or (third (miricl-frame index)) (error "Frame ~D has no live lexical environment." index)))

(defimplementation compute-backtrace (start end)
  (let* ((size (length *miricl-frames*)) (first (min start size)))
    (subseq *miricl-frames* first (max first (min (or end size) size)))))

(defimplementation print-frame (frame stream)
  (let ((*print-level* 3) (*print-length* 8) (*print-readably* nil) (*print-circle* t)
        (live (third frame)))
    (if (and live (> (length live) 7))
        (prin1 (cons (first frame) (svref live 7)) stream)
        (format stream "(~S ...)" (first frame)))))

(defimplementation frame-locals (frame-number)
  (let ((live (third (miricl-frame frame-number))))
    (when live
      (loop for (name . value) in (miricl-debugger:frame-locals live) for id from 0
            collect (list :name name :id id :value value)))))

;; Both servers call TO-STRING on these display objects. Keep the actual
;; tags in the stopped row and scope bounded printing to their previews.
(defstruct (catch-display (:constructor catch-display (tag))) tag)

(defimplementation frame-catch-tags (frame-number)
  (mapcar #'catch-display (fourth (miricl-frame frame-number))))

(defimplementation frame-var-value (frame-number var-id)
  (let ((binding (find var-id (frame-locals frame-number) :key (lambda (row) (getf row :id)))))
    (unless binding (error 'control-error))
    (getf binding :value)))

(defimplementation eval-in-frame (form frame-number)
  (miricl-debugger:eval-in-frame form (miricl-live-frame frame-number)))

(defun miricl-frame-function (frame-number)
  (let ((frame (miricl-frame frame-number)))
    (cond ((and (third frame) (> (length (third frame)) 8)) (svref (third frame) 8))
          ((and (first frame) (fboundp (first frame))) (fdefinition (first frame)))
          (t (error "No function available for this frame.")))))

#+miricl-swank-build
(defimplementation frame-function (frame-number) (miricl-frame-function frame-number))

#+miricl-swank-build
(defimplementation frame-call (frame-number)
  (with-output-to-string (stream) (print-frame (miricl-frame frame-number) stream)))

#+miricl-slynk-build
(defimplementation frame-arguments (frame-number)
  (let ((frame (miricl-live-frame frame-number)))
    (unless (> (length frame) 7) (error "No arguments available for this frame."))
    ;; MREPL records one value per argument when copying a call.
    (values-list (svref frame 7))))

(defimplementation frame-restartable-p (frame)
  (and (third frame) (funcall *miricl-frame-command* 33 (third frame))))

;; The server has already read FORM. Evaluate it exactly once in the
;; selected lexical environment before unwinding. The runtime checks the
;; same handle again after evaluation, including any nested debugger stop.
(defimplementation return-from-frame (frame-number form)
  (let ((frame (miricl-frame frame-number)))
    (if (frame-restartable-p frame)
        (let ((live (third frame)))
          (funcall *miricl-frame-command* 35 live (multiple-value-list (miricl-debugger:eval-in-frame form live))))
        "Cannot return from this frame. Choose an active restart or a live DEBUG 3 call.")))

(defimplementation restart-frame (frame-number)
  (let ((frame (miricl-frame frame-number)))
    (if (frame-restartable-p frame)
        (funcall *miricl-frame-command* 34 (third frame))
        "Cannot restart this frame. Choose an active restart or a live DEBUG 3 call.")))

#+miricl-slynk-build
(defimplementation disassemble-frame (frame-number)
  (disassemble (miricl-frame-function frame-number)))

(defimplementation frame-package (frame-number)
  (let ((symbol (miricl-editor::watched-symbol (first (miricl-frame frame-number)))))
    (and symbol (symbol-package symbol))))

(defimplementation frame-source-location (frame-number)
  (let ((entry (second (miricl-frame frame-number))))
    (miricl-location (and entry (miricl-compiler::frame-location-plist entry)))))

(defimplementation activate-stepping (frame-number)
  (miricl-debugger::%step :into (miricl-live-frame frame-number)))

(defimplementation #+miricl-swank-build sldb-break-at-start
                   #+miricl-slynk-build sly-db-break-at-start (symbol)
  (miricl-debugger:set-breakpoint symbol))

(defimplementation #+miricl-swank-build sldb-break-on-return
                   #+miricl-slynk-build sly-db-break-on-return (frame-number)
  (miricl-debugger::%step :out (miricl-live-frame frame-number)))

(defimplementation #+miricl-swank-build sldb-stepper-condition-p
                   #+miricl-slynk-build sly-db-stepper-condition-p (condition)
  (typep condition 'miricl-debugger::step-condition))

(defun miricl-step-frame-number ()
  ;; The debugger's own calls can precede the stopped interpreter frame.
  (position-if #'third *miricl-frames*))

(defimplementation condition-extras (condition)
  (when (typep condition 'miricl-debugger::step-condition)
    ;; Both clients ask again for the location when displaying it. Only
    ;; navigate editor buffers automatically. Guest files require a mapping
    ;; to host paths, and an expired revision must not select a caller.
    (let* ((index (miricl-step-frame-number))
           (location (and index (ignore-errors (frame-source-location index)))))
      (when (and (eq (first location) :location) (eq (first (location-buffer location)) :buffer))
        (list (list :show-frame-source index))))))

(defun miricl-step (operation)
  (let ((index (miricl-step-frame-number)))
    (unless index (error "No active stepping frame."))
    (miricl-debugger::%step operation (miricl-live-frame index))
    (invoke-restart 'continue)))

(defimplementation #+miricl-swank-build sldb-step-into
                   #+miricl-slynk-build sly-db-step-into ()
  (miricl-step :into))

(defimplementation #+miricl-swank-build sldb-step-next
                   #+miricl-slynk-build sly-db-step-next ()
  (miricl-step :over))

(defimplementation #+miricl-swank-build sldb-step-out
                   #+miricl-slynk-build sly-db-step-out ()
  (miricl-step :out))
