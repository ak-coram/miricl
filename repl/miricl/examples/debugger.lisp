;; Debug 3 keeps these definitions in the interpreter.
;; Press Evaluate. Each pause opens the debugger dialog.
;; 1. Pause a worker thread with BREAK. The main thread keeps running.
;;    Click the MESSAGE local to inspect it. Quit to return to this frame.
;;    Try evaluating (string-upcase message).
;;    Click CONTINUE to let the worker finish.
(defun debug-worker ()
  (declare (optimize (debug 3)))
  (let ((message "Hello from the worker"))
    (break "The worker is paused. Inspect MESSAGE, then continue.")
    (format t "~A~%" message)))

(miricl-threads:make-thread #'debug-worker :name "Greeting worker")

(defun debug-price (unit-price quantity discount)
  (declare (optimize (debug 3)))
  (let ((subtotal (* unit-price quantity)))
    (restart-case
        (unless (<= 0 discount 100)
          (error "Discount ~A must be between 0 and 100." discount))
      (use-discount (replacement)
        :report "Supply a replacement discount, then finish the calculation."
        (setf discount replacement)))
    (* subtotal (- 1 (/ discount 100)))))

(defun debug-order (quantity)
  (declare (optimize (debug 3)))
  (let ((unit-price 12))
    (debug-price unit-price quantity 150)))

;; 2. This error pauses the main thread too: the dialog now has two tabs.
;;    Switch between the main thread and Greeting worker.
;;    Inspect DEBUG-PRICE's locals and its current expression.
;;    Evaluate (list subtotal discount), or (incf subtotal 5).
;;    Select DEBUG-ORDER to inspect its separate lexical environment.
;;    Enter (list 10) as restart arguments, then click USE-DISCOUNT.
(format t "Recovered total: ~A~%" (debug-order 3))
