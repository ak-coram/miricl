// Examples embedded in the standalone browser REPL.
export const config = {name: 'Common Lisp', storageKey: 'miricl.lisp.sessions.v1',
  draftKey: 'miricl.lisp.draft.v1', allowSelection: true, inputHistory: true, backgroundOutput: true,
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://www.lispworks.com/documentation/HyperSpec/'};

const exampleSources = {
  debugger: `;; Debug 3 keeps these definitions in the interpreter.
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
(format t "Recovered total: ~A~%" (debug-order 3))`,
  arithmetic: '(+ 1/3 2/3)\n(expt 2 100)\n(values "hello λ 🙂" #c(1 2))',
  function: '(defun factorial (n)\n  (if (zerop n)\n      1\n      (* n (factorial (1- n)))))\n\n(factorial 30)',
  loop: '(loop for n from 1 to 5\n      do (format t "~D squared is ~D~%" n (* n n))\n      collect (* n n))',
  environment: `;; Open your browser's developer console to inspect the logged object.
(let* ((navigator (js:global "navigator"))
       (formatter (js:new (js:property (js:global "Intl") "DateTimeFormat")))
       (options (js:invoke formatter "resolvedOptions"))
       (info (js:new (js:global "Object"))))
  (dolist (key '("timeZone" "locale" "calendar" "numberingSystem"))
    (setf (js:property info key) (js:property options key)))
  (setf (js:property info "preferredLocales") (js:property navigator "languages"))
  (dolist (key '("language" "userAgent" "hardwareConcurrency" "onLine"))
    (setf (js:property info key) (js:property navigator key)))
  (setf (js:property info "origin") (js:property (js:global "location") "origin"))
  (setf (js:property info "isSecureContext") (js:global "isSecureContext"))
  (setf (js:property info "crossOriginIsolated") (js:global "crossOriginIsolated"))
  (js:invoke (js:global "console") "log" "Browser environment" info)
  (format t "Browser environment (also logged to the browser console):~%~A~%"
    (js:from-js (js:invoke (js:global "JSON") "stringify" info js:+null+ 2)))
  (values))`,
  timeout: `;; The timer returns immediately; the Lisp closure runs one second later.
(let ((message "Hello from a Lisp callback!"))
  (js:call (js:global "setTimeout")
    (js:callback (lambda ()
      (format t "~A~%" message)
      (js:invoke (js:global "console") "log" message)
      js:+undefined+))
    1000)
  (format t "Timer scheduled. You can keep using the REPL while it waits.~%")
  (values))`
};

const exampleGroups = {
  "Getting started": [
    ["arithmetic", "NUMBERS", "Exact arithmetic and multiple values"],
    ["function", "FUNCTIONS", "Factorial, defined here"],
    ["loop", "ITERATION", "A loop that prints and collects"],
  ],
  "Diagnostics": [
    ["receipt", "ARGUMENTS", "Weigh a parcel without changing its label",
      "Follow the error link to the third weight. Remove just those quotes and rerun for 42. Check that the parcel label still prints.",
      "Body/f_pl.htm"],
    ["bindings", "BINDINGS", "Compare two definitions of WIDTH",
      "Follow both locations in the report. Change the second width to height and rerun for an area of 40.",
      "Body/s_let_l.htm"],
    ["seats", "ARRAY BOUNDS", "Locate a seat outside the map",
      "The report names axis 1, the column. Change the last index from 3 to 2 and rerun to find seat :B3.",
      "Body/f_aref.htm"],
    ["timetable", "DESTRUCTURING", "Find the missing part of a delay",
      "Follow the macro call. Its second argument needs two numbers. Change (15) to (0 15) and rerun for 95 minutes.",
      "Body/03_dd.htm"],
    ["diagnostics", "DIAGNOSTICS", "Fix a type error during macroexpansion",
      "Inspect FORM and QUANTITY. Enter (list 7) for STORE-VALUE, then fix the call and rerun for 42.",
      "Body/m_check_.htm"],
  ],
  "Compiler and warnings": [
    ["compiler-notes", "COMPILER NOTES", "Find a typo before running the function",
      "Compare the name hint and unused parameter. Correct wieght to weight. Both runs return (T NIL NIL) because notes leave the compiler’s warning and failure flags clear.",
      "Body/f_cmp.htm"],
    ["stock", "WARNINGS", "Trace a warning without stopping the order",
      "Evaluate and open Warning details. Follow the call, lower the request from 8 to 6, then rerun for 4 units left and no warning.",
      "Body/f_warn.htm"],
    ["compilation", "COMPILER", "Compile and disassemble"],
  ],
  "Debugger and traces": [
    ["debugger", "DEBUGGING", "A price, a restart and two threads"],
    ["cost", "DEBUG 2", "Trace an invoice from a call to its listing",
      "Evaluate the whole input, then select just (invoice \"five\") in the comment and evaluate the selection.",
      "Body/f_disass.htm"],
  ],
  "Browser": [
    ["inspection", "JAVASCRIPT VALUES", "Explore a live departure board",
      "Open departures and select a train. Quit to compare pprint on the Lisp report with js:pprint on the board. Try changing *print-right-margin*.",
      "Body/f_inspec.htm"],
    ["chess", "JAVASCRIPT MODULES", "Play the Orangutan Opening with chess.js",
      "Follow the bishops to b4 and e5. Change Black’s last move from Nf6 to Nc6 and compare the boards.",
      "https://github.com/jhlywa/chess.js#readme"],
    ["environment", "BROWSER", "Inspect the browser environment"],
    ["timeout", "CALLBACKS", "A Lisp closure on a timer"],
  ],
};

export const examples = Object.entries(exampleGroups).flatMap(([group, entries]) =>
  entries.map(([id, category, title, note, manual]) => ({
    group, id, category, title, note: note ?? 'Edit the example and evaluate it in your session.',
    manual: manual ?? 'Front/index.htm', source: 'Common Lisp HyperSpec',
    ...(id in exampleSources ? {code: exampleSources[id]} : {
      file: `examples/${id}.lisp`, code: globalThis.document?.getElementById(`miricl-example-${id}`).textContent,
    }),
  })));
