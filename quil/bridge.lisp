;;;; Browser entry point. The text passed to EXECUTE is Quil source.

(defpackage #:quil
  (:use #:cl)
  (:export #:execute))

(in-package #:quil)

(defvar *expansion-work-left* nil)

;; The frontend limits recursion depth. A shallow tree can still be very
;; wide. Charge the bodies visited by its own expander and sequence checker
;; before they copy or descend into them, without reimplementing either.
(defun charge-body (body)
  (when (and *expansion-work-left*
             (minusp (decf *expansion-work-left* (length body))))
    (error "Circuit or gate expansion exceeds the browser work limit.")))

(defmethod cl-quil.frontend:instantiate-instruction :before
    ((definition cl-quil:circuit-definition) params args)
  (declare (ignore params args))
  (charge-body (cl-quil:circuit-definition-body definition)))

(defmethod cl-quil.frontend::sequence-gate-definition-sequence :around
    ((definition cl-quil.frontend::sequence-gate-definition))
  (let ((body (call-next-method)))
    (charge-body body)
    body))

(defmethod cl-quil.frontend:resolve-objects :before ((program cl-quil:parsed-program))
  (when *expansion-work-left*
    (let ((sequences 0))
      (dolist (gate (cl-quil:parsed-program-gate-definitions program))
        (when (> (cl-quil.frontend::gate-definition-qubits-needed gate) 8)
          (error "Gate ~A requires more than eight qubits." (cl-quil:gate-definition-name gate)))
        ;; Sequence verification recursively follows dependencies between
        ;; definitions, independently of the DEFCIRCUIT depth limit.
        (when (and (typep gate 'cl-quil.frontend::sequence-gate-definition)
                   (> (incf sequences) 16))
          (error "The browser accepts up to 16 sequence gate definitions."))))))

(defun check-instructions (code qubits mode)
  (let ((positions nil))
    (loop for instruction across code do
      (typecase instruction
        (cl-quil:gate-application
         ;; Distinct formals can alias the same qubit after substitution.
         (let ((args (cl-quil:application-arguments instruction)))
           (unless (and (<= (length args) qubits)
                        (every #'cl-quil:qubit-p args)
                        (= (length args)
                           (length (remove-duplicates args :key #'cl-quil:qubit-index))))
             (error "Gate ~A requires distinct qubits after circuit expansion."
                    (cl-quil.frontend:application-operator-root-name instruction)))))
        (cl-quil:jump
         ;; An unresolved target would become NIL, the QVM's halt position.
         (unless positions
           (setf positions (cl-quil.frontend::jump-target-positions code)))
         (let ((name (cl-quil:label-name (cl-quil:jump-label instruction))))
           (unless (gethash name positions)
             (error "Undefined jump target @~A." name))))
        ((or cl-quil.frontend:pragma-add-kraus cl-quil.frontend:pragma-readout-povm)
         ;; RUN-PROGRAM uses the noiseless QVM, which ignores pragmas.
         (unless (string= mode "compile")
           (error "The browser runs the noiseless QVM. Remove ADD-KRAUS and READOUT-POVM pragmas.")))))))

(defun parse-program (source)
  (check-type source string)
  (when (> (length source) 16384)
    (error "The browser accepts up to 16,384 characters of Quil."))
  (let ((*read-eval* nil)
        (cl-quil.frontend:*expansion-limit* 16)
        (cl-quil:*resolve-include-pathname*
          (lambda (path) (error "INCLUDE is unavailable in the browser (~A)." path))))
    (cl-quil:parse-quil source)))

(defun state-rows (machine qubits)
  ;; Basis labels have qubit 0 on the right, matching QVM amplitude indexes.
  (let ((rows (js:array)))
    (dotimes (index (ash 1 qubits) rows)
      (let ((amplitude (qvm:nth-amplitude machine index)))
        (js:invoke rows "push"
                   (js:array (format nil "~V,'0B" qubits index)
                             (realpart amplitude) (imagpart amplitude)
                             (qvm:probability amplitude)))))))

(defun sample-rows (machine qubits code shots)
  ;; As in qvm-app's multishot API, let QVM sample the final state directly.
  ;; An earlier measurement or single-qubit reset can change that distribution
  ;; from one execution to the next, so repeat those programs from zero.
  (let ((counts (make-array (ash 1 qubits) :initial-element 0))
        (rows (js:array)))
    (flet ((record (index)
             (qvm:check-deadline)
             (incf (aref counts index))))
      (if (some (lambda (instruction)
                  (typep instruction '(or cl-quil:measurement cl-quil:reset-qubit)))
                code)
          (dotimes (shot shots)
            (when (plusp shot)
              (qvm::reset-classical-memory machine)
              (qvm::reset-quantum-state machine)
              (qvm:run machine))
            (qvm::map-sampled-basis-states #'record (qvm::state machine) 1))
          (qvm::map-sampled-basis-states #'record (qvm::state machine) shots)))
    (dotimes (index (length counts) rows)
      (when (plusp (aref counts index))
        (js:invoke rows "push"
                   (js:array (format nil "~V,'0B" qubits index)
                             (aref counts index)))))))

(defun compilation-chip (target qubits)
  ;; Use quilc's own examples. The linear chip spans the input addresses.
  (cond ((equal target "linear") (cl-quil::build-nq-linear-chip qubits))
        ((equal target "8q") (cl-quil:build-8q-chip))
        (t (error "Choose the linear or 8q compilation target."))))

(defun compile-program (program target qubits)
  ;; Multi-qubit compression needs LAPACK's eigensolver. Flush at those
  ;; gates, retaining quilc's single-qubit compression and native routing.
  (let ((cl-quil::*default-addresser-state-class* 'cl-quil::temporal-addresser-state)
        (cl-quil::*global-queue-tolerance-threshold* 1))
    (multiple-value-bind (native swaps)
        (cl-quil:compiler-hook program (compilation-chip target qubits) :destructive t)
      (js:object "qubits" (cl-quil:qubits-needed native)
                 "instructions" (length (cl-quil:parsed-program-executable-code native))
                 "swaps" swaps
                 "source" (with-output-to-string (stream)
                            (cl-quil:print-parsed-program native stream))))))

(defun execute (mode source shots &optional (target "linear"))
  "Run, inspect, or compile SOURCE and return a structured browser response."
  (handler-case
      (let ((*expansion-work-left* 16384))
        (unless (member mode '("run" "state" "compile") :test #'equal)
          (error "Choose run, state or compile."))
        ;; JS Numbers arrive as double floats, even for an integral shot count.
        (when (and (string= mode "run")
                   (not (and (realp shots) (<= 1 shots 4096) (= shots (floor shots)))))
          (error "Shots must be an integer from 1 to 4096."))
        (let* ((program (parse-program source))
               (qubits (cl-quil:qubits-needed program))
               (code (cl-quil:parsed-program-executable-code program))
               (instructions (length code)))
          (when (zerop qubits)
            (error "Enter a program that uses at least one qubit."))
          (when (> qubits 8)
            (error "This program needs ~D qubits. Use qubits 0 through 7 in the browser." qubits))
          (when (> instructions 4096)
            (error "The expanded program exceeds 4096 instructions."))
          (check-instructions code qubits mode)
          (if (string= mode "compile")
              (compile-program program target qubits)
              (let* ((qvm:*deadline* (+ (get-internal-real-time)
                                        (* 15 internal-time-units-per-second)))
                     (machine (qvm:run-program qubits program)))
                (if (string= mode "state")
                    (js:object "qubits" qubits "instructions" instructions
                               "amplitudes" (state-rows machine qubits))
                    (js:object "qubits" qubits "instructions" instructions
                               "counts" (sample-rows machine qubits code (floor shots))))))))
    (magicl:no-applicable-implementation (condition)
      (js:object "error"
                 (format nil "MAGICL's Lisp backend cannot perform ~A for this program."
                         (magicl.backends::no-applicable-implementation-function-name condition))))
    (serious-condition (condition)
      (let ((*print-length* 24) (*print-level* 8) (*print-circle* t))
        (js:object "error" (princ-to-string condition))))))

;; Publish the entry point once, after restoring the image. Source text crosses
;; the JS boundary as a string and is only ever parsed by the Quil frontend.
(js:define-import publish ("quil" "publish") (:value) :void)

(defun handle-request (mode source shots &optional (target nil suppliedp))
  (execute (js:from-js mode) (js:from-js source) (js:from-js shots)
           (if suppliedp (js:from-js target) "linear")))

(defun start ()
  (qvm::initialize-random-state)
  (publish (js:callback #'handle-request)))
