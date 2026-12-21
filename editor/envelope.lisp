;;;; Wire format shared by the two editor servers.
(defpackage #:miricl-editor
  (:use #:cl)
  (:export #:packet-length #:read-envelope #:write-packet #:wire-form
           #:make-listener #:accept-client #:set-timeout #:ready-p
           #:deadline #:seconds-remaining))
(in-package #:miricl-editor)

(defconstant +packet-limit+ 1048576)

(defvar *envelope-installed* nil)
(unless *envelope-installed*
  (defun packet-length (octets)
    "Decode the six hexadecimal header octets and validate the incoming packet length."
    ;; Header whitespace and signs are never valid. Check the bound before
    ;; READ-CHUNK allocates a body, even during the optional secret exchange.
    (let ((length 0))
      (unless (= (length octets) 6) (error "Truncated editor packet header."))
      (loop for byte across octets
            for digit = (and (< byte 128) (digit-char-p (code-char byte) 16))
            do (unless digit (error "Invalid editor packet header octet ~D." byte))
               (setf length (+ (* length 16) digit)))
      (unless (<= 1 length +packet-limit+)
        (error "Editor packet length ~D is outside the permitted range." length))
      length))

  (defun whitespace-p (c)
    (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

  (defun check-envelope (text)
    ;; Bound stack use before entering the Lisp reader. An explicit source
    ;; string is opaque here. It can contain arbitrary reader syntax.
    (let ((depth 0) (quoted nil) (escape nil) (atom 0) (forms 0) (prefix nil))
      (loop for c across text do
        (cond
          (escape (setf escape nil))
          ((and quoted (char= c #\\)) (setf escape t))
          ((char= c #\")
           (unless quoted (incf forms))
           (setf quoted (not quoted) atom 0 prefix nil))
          (quoted)
          ((whitespace-p c) (setf atom 0))
          ((char= c #\()
           (when (> (incf depth) 64) (error "Excessive editor envelope nesting."))
           (incf forms)
           (setf atom 0 prefix nil))
          ((char= c #\))
           (when (minusp (decf depth)) (error "Unmatched editor close parenthesis."))
           (setf atom 0 prefix nil))
          ((char= c #\')
           (when prefix (error "Nested editor reader prefixes."))
           (setf prefix t atom 0))
          ((member c '(#\# #\; #\| #\\ #\, #\`))
           (error "Unexpected editor reader syntax ~S." c))
          (t (when (zerop atom) (incf forms))
             (when (> (incf atom) 256) (error "Editor envelope token too long."))
             (setf prefix nil)))
        (when (> forms 65536) (error "Too many editor envelope objects.")))
      (when (or quoted escape (plusp depth)) (error "Incomplete editor envelope."))))

  (defun rpc-target-p (id slynk)
    (or (eq id t) (typep id '(integer 1 *))
        (and (not slynk) (member id '(:repl-thread :inactive-repl-thread)))))

  (defun valid-event-p (message slynk)
    ;; The controller also accepts internal messages from its workers. Peers
    ;; may only address the public Emacs event families.
    (and (consp message)
         (let ((count (list-length message))
               (thread (typep (second message) '(integer 1 *)))
               (tag (typep (third message) '(integer 0 *))))
           (case (car message)
             (:emacs-rex
              (and (if slynk (and (>= count 5) (oddp count)) (= count 5))
                   (typep (third message) '(or string null))
                   (rpc-target-p (fourth message) slynk)
                   (typep (fifth message) '(integer 0 *))
                   (or (not slynk)
                       (loop for option in (nthcdr 5 message) by #'cddr always (keywordp option)))))
             (:emacs-interrupt (and (= count 2) (rpc-target-p (second message) slynk)))
             (:emacs-return-string (and (= count 4) thread tag (stringp (fourth message))))
             (:emacs-return (and (= count 4) thread tag))
             (:emacs-pong (and (= count 3) thread tag))
             (:emacs-channel-send
              (and (= count 3) (typep (second message) '(integer 1 *))
                   (consp (third message)) (list-length (third message))
                   (keywordp (first (third message)))))
             (:write-done (and (not slynk) (= count 2) thread))))))

  (defun read-envelope (text package slynk)
    "Read and validate one editor event in PACKAGE using the Slynk or Swank protocol."
    (check-envelope text)
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*package* package))
        (multiple-value-bind (message end) (read-from-string text)
          (unless (loop for i from end below (length text) always (whitespace-p (char text i)))
            (error "Trailing data in editor packet."))
          (unless (valid-event-p message slynk) (error "Invalid editor event."))
          message))))

  (defun wire-form (object)
    "Convert OBJECT to a bounded editor response, preserving the request ID if conversion fails."
    ;; Preserve dotted pairs and Emacs's double-float convention. Bound
    ;; traversal of user results, including cycles through CAR and shared
    ;; trees that could otherwise expand exponentially while printing.
    (let ((remaining 65536) (characters +packet-limit+))
      (labels ((reject (message)
                 ;; Arbitrary Lisp objects belong in the inspector. Preserve
                 ;; the continuation and the connection on a bad RPC result.
                 (if (and (consp object) (eq (car object) :return)
                          (consp (cdr object)) (consp (cddr object))
                          (integerp (third object)))
                     (return-from wire-form (list :return (list :abort message) (third object)))
                     (error "~A" message)))
               (charge (count)
                 ;; Bound repeated references to a large leaf before PRINT.
                 ;; WRITE-PACKET also checks the actual encoded byte length.
                 (when (minusp (decf characters count))
                   (reject "Oversized editor result.")))
               (convert (value depth)
                 (cond
                   ((null value) nil)
                   ((stringp value) (charge (length value)) value)
                   ((symbolp value)
                    (charge (length (symbol-name value)))
                    (let ((package (symbol-package value)))
                      (unless package (reject "Uninterned symbol in editor result."))
                      (unless (or (eq package *package*) (keywordp value))
                        (charge (length (package-name package)))))
                    value)
                   ((integerp value) (charge (ash (integer-length value) -2)) value)
                   ((floatp value) (coerce value 'double-float))
                   ((atom value) (reject "Cannot represent this Lisp object. Use the inspector."))
                   ((>= depth 64) (reject "Excessive nesting in editor result."))
                   (t
                    (loop with parts = nil with slow = value
                          for rest = value then (cdr rest)
                          for i from 0
                          while (consp rest)
                          do (when (or (and (plusp i) (eq slow rest))
                                       (minusp (decf remaining)))
                               (reject "Circular or oversized editor result."))
                             (push (convert (car rest) (1+ depth)) parts)
                             (when (oddp i) (setf slow (cdr slow)))
                          finally (return (nreconc parts (convert rest depth))))))))
        (convert object 0))))
  (setf *envelope-installed* t))
