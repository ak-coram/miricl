;;;; Each miricl.fasl custom section holds one compilation unit.
;;;; Bundles retain the units in load order inside a single WASM module.
;;;; Symbol names, rather than bootstrap IDs, keep files independent of images.
(defvar %fasl-records nil)
(defvar %fasl-seen nil)
(defvar %fasl-roots nil)
(defvar %fasl-values nil)
(defvar %fasl-states nil)
(defvar %fasl-pending nil)
(defvar %fasl-debug nil)
(defvar %fasl-readtable nil)
(defvar %file-top-declarations nil)
(defvar %fasl-work nil)
(defvar %file-definition nil)
(defvar %file-definition-id 0)
(defvar %file-earlier-defuns nil)
(defvar %file-defun nil)
(defvar %file-native nil)
(defvar %file-load-roots nil)
(defvar %file-ir nil)
(defvar %file-object-references nil)
(defvar %file-object-barriers nil)
(defvar %file-object-effects nil)
(defvar %file-collect-object-references t)
(defvar miricl-compiler:*block-compile-default* nil
  "Default value of the :BLOCK-COMPILE option to COMPILE-FILE.")
(defvar miricl-compiler:*compile-fasl-initializers* t
  "COMPILE-FILE emits native Wasm when available. Bind NIL for portable output.")
(defvar %file-block-mode nil)
(defvar %file-block-active nil)
(defvar %file-block-entries nil)
(defvar %file-block-definitions nil)
(defvar %file-block-forms nil)
(defvar %file-block-complete t)
(defvar %file-block-source-p nil)
(define-condition %fasl-not-created (error) ())

(defun %fasl-reference (object)
  (declare (type hash-table %fasl-seen) (type vector %fasl-records)
           (type list %fasl-work))
  (multiple-value-bind (index found) (gethash object %fasl-seen)
    (when found (return-from %fasl-reference index)))
  (let ((index (vector-push-extend object %fasl-records)))
    (setf (gethash object %fasl-seen) index)
    (push index %fasl-work)
    index))
(defun %fasl-hash-table-forms (object)
  ;; Hash tables are externalizable literals. Reserve their identity before
  ;; installing entries, so keys/values can share or refer back to the table.
  (let ((entries nil) (entry (gensym "HASH-ENTRY-"))
        (weakness (and (miricl-js:available-p) (miricl-js:hash-table-weakness object)))
        (test (hash-table-test object))
        (size (hash-table-size object))
        (rehash (hash-table-rehash-size object))
        (threshold (hash-table-rehash-threshold object)))
    (maphash (lambda (key value) (push (cons key value) entries)) object)
    (let ((populate (list 'dolist (list entry (list 'quote entries))
                      (list 'setf (list 'gethash (list 'car entry) (list 'quote object)) (list 'cdr entry)))))
      (multiple-value-bind (standard predicate hash) (%%hash-table-descriptor object)
        (if hash
            (values (list '%%hash-table-load-shell size rehash threshold)
                    (list 'progn
                          (cons '%%hash-table-load-descriptor
                                (mapcar (lambda (value) (list 'quote value))
                                        (list object test standard predicate hash)))
                          populate))
            (values
             (append (list (if weakness 'miricl-js:make-weak-hash-table 'make-hash-table)
                           :test (list 'quote test) :size size :rehash-size rehash :rehash-threshold threshold)
                     (when weakness (list :weakness weakness)))
             populate))))))

(defun %fasl-saved-slots (object creation initialization)
  ;; Recognize only the exact standard helper result. A user's MLF method may
  ;; wrap or replace either form; those methods retain the general path.
  (when (and (consp creation) (= (length creation) 2) (eq (first creation) 'allocate-instance)
             (consp (second creation)) (equal (first (second creation)) 'quote)
             (= (length (second creation)) 2)
             (consp initialization) (= (length initialization) 5)
             (eq (first initialization) '%restore-saved-slots)
             (every (lambda (form) (and (consp form) (= (length form) 2) (eq (first form) 'quote)))
                    (subseq initialization 1 4))
             (eq object (second (second initialization)))
             (integerp (fifth initialization)) (not (minusp (fifth initialization))))
    (let ((names (second (third initialization))) (values (second (fourth initialization)))
          (bound (fifth initialization)))
      (when (and (listp names) (listp values) (= (length names) (length values)))
        (list 11 (%fasl-reference (second (second creation))) (%fasl-reference names)
          (loop for value in values for i from 0
                collect (if (logbitp i bound) (%fasl-reference value) -1)))))))

(defun %fasl-function-record (object)
  ;; Debug metadata can retain lexical macro functions. Preserve their shared
  ;; captures and identity with ordinary graph edges, including recursive cells.
  (let ((builtin (%%fasl-builtin-function-code object)))
    (when builtin
      (return-from %fasl-function-record
        (list 10 (%fasl-reference (%fasl-hir-initializer (list '%%fasl-builtin-function builtin)))))))
  (let ((recipe (%%compile 49 object)))
    (unless recipe
      (when (and (not (compiled-function-p object))
                 (fboundp 'miricl-compiler::compile-minimal-function))
        (setq recipe (%%compile 49 (miricl-compiler::compile-minimal-function object nil)))))
    (unless recipe (error "Cannot preserve function identity in a compiled file: ~S." object))
    (let* ((kind (svref recipe 0)) (doc (svref recipe (- 4 kind)))
           (data (%%debugger 28 object)))
      (list 12 kind (svref recipe 2) (%fasl-reference (svref recipe 1))
            (if (zerop kind) (%fasl-reference (svref recipe 3)) -1)
            (%fasl-reference (when (or doc data) (cons doc data)))))))

(defun %fasl-load-function (index record)
  (unless (and (= (miricl-compiler::compiler-list-length record "function record") 6)
               (member (second record) '(0 1))
               (or (zerop (second record)) (= (fifth record) -1)))
    (error "Invalid compiled function record."))
  (let ((function (%%compile 50 0 (vector (second record) (third record)) nil)))
    ;; Reserve the function before descending into captures. The shell rejects
    ;; calls until validated code, captures and documentation have been installed.
    (setf (aref %fasl-values index) function (aref %fasl-states index) 3)
    (let* ((code (%fasl-object (fourth record)))
           (captures (when (zerop (second record)) (%fasl-object (fifth record))))
           (attributes (%fasl-object (sixth record))))
      (unless (listp attributes) (error "Invalid compiled function attributes."))
      (let ((data (miricl-debugger::%copy-definition (cdr attributes))))
        (%%compile 50 1 function
          (if (zerop (second record))
              (vector 0 code (third record) captures (car attributes))
              (vector 1 code (third record) (car attributes))))
        (when data (%%debugger 29 function data))))
    function))

(defun %fasl-hir-initializer (form &optional environment source-p)
  ;; A callback may run a different dumper in the same dynamic scope.
  ;; Only the current file's graph owns its markers and definition IDs.
  (let* ((%file-load-roots (and (eq (car %file-load-roots) %fasl-records) %file-load-roots))
         (%file-defun (and %file-load-roots %file-defun))
         (references (when %file-defun (list nil)))
         (miricl-compiler::*hir-file-operator-references*
           (when references
             (lambda (value name)
               (let ((target (gethash name %file-earlier-defuns)))
                 (when target
                   (unless (cdr references) (setf (cdr references) (make-hash-table :test 'eq)))
                   (setf (gethash value (cdr references)) target))))))
         (miricl-compiler::*compiling-evaluation* t)
         (miricl-compiler::*hir-omit-entry-locations* t)
         (miricl-compiler::*hir-debug-info-enabled* t)
         (miricl-compiler::*hir-debug-write-types* t)
         (miricl-compiler::*hir-file-values* (and %file-load-roots %file-load-values))
         (miricl-compiler::*hir-load-time-evaluator*
           (when miricl-compiler::*hir-file-values*
             (lambda (form)
               (let ((marker (gensym)))
                 (setf (gethash marker %file-load-values) (list (%compile-form form nil)))
                 (push marker (cdr %file-load-roots))
                 marker)))))
    (declare (special miricl-compiler::*hir-file-operator-references* miricl-compiler::*hir-file-values*))
    ;; Include nested recipes and markers introduced during debug lowering.
    (when miricl-compiler::*hir-file-values*
      (setf (cdr %file-load-roots) (nconc (%file-load-value-markers form) (cdr %file-load-roots))))
    (let* ((unit (if source-p
                     (miricl-compiler::lower-source-to-hir (list 'lambda nil form) nil nil environment nil t)
                     (miricl-compiler::compile-source-hir (list 'lambda nil form) nil nil nil t)))
           (native (when (and %file-native %file-load-roots)
                     (miricl-compiler::queue-native-file-entry %file-native unit (cdr %file-defun) (cdr references))))
           (wire (unless native
                   (miricl-compiler::emit-hir-code-checked unit nil (and (cdr references) references)))))
      ;; Both emitters independently check the executable installer.
      (if (and references (= (length (miricl-compiler::hir-unit-functions unit)) 2))
          (progn
            (setf (gethash (car %file-defun) %file-earlier-defuns) (cdr %file-defun))
            (or native (vector :hir wire (cdr %file-defun) (coerce (car references) 'simple-vector))))
          (or native (vector :hir wire))))))

(defun %check-file-hir-initializer (initializer)
  (declare (optimize (safety 3)))
  (unless (= (length initializer) 2)
    (unless (and (= (length initializer) 4) (typep (svref initializer 2) '(unsigned-byte 31))
                 (simple-vector-p (svref initializer 3)))
      (miricl-compiler::hir-code-error initializer "invalid file initializer descriptor"))
    (let* ((wire (svref initializer 1))
           (functions (and (simple-vector-p wire) (= (length wire) 2) (svref wire 1)))
           (child (and (simple-vector-p functions) (= (length functions) 2) (svref functions 1)))
           (count (and (simple-vector-p child) (> (length child) 1) (svref child 1))))
      (unless (typep count '(unsigned-byte 31))
        (miricl-compiler::hir-code-error wire "missing file initializer child"))
      (loop for site across (svref initializer 3) do
        (unless (and (simple-vector-p site) (= (length site) 2)
                     (typep (svref site 0) '(unsigned-byte 31)) (< (svref site 0) count)
                     (typep (svref site 1) '(unsigned-byte 31)))
          (miricl-compiler::hir-code-error site "invalid file call register or definition index"))))))

(defun %check-native-initializer (initializer)
  (declare (optimize (safety 3)))
  (unless (and (simple-vector-p initializer) (= (length initializer) 5)
               (eq (svref initializer 0) :native) (consp (svref initializer 1))
               (typep (car (svref initializer 1)) 'simple-string)
               (typep (cdr (svref initializer 1)) '(unsigned-byte 30))
               (simple-vector-p (svref initializer 2)))
    (miricl-compiler::hir-code-error initializer "invalid native initializer"))
  (let* ((pair (svref initializer 1)) (index (cdr pair))
         (debug (svref initializer 3)) (id (svref initializer 4)))
    (cond (debug
           (unless (and (simple-vector-p debug) (= (length debug) 4)
                        (eq (svref debug 0) (car pair))
                        (simple-vector-p (svref debug 2)) (< index (length (svref debug 2)))
                        (typep id '(unsigned-byte 30)) (eql id (svref (svref debug 2) index)))
             (miricl-compiler::hir-code-error initializer "native debug descriptor does not own this entry"))
           ;; A unit can have many roots sharing the same module. Only
           ;; share a checked snapshot within this load. Pin its entry
           ;; ordinals privately before any initializer can change them.
           (if %fasl-debug
               (let ((private (and (consp %fasl-debug) (eq (car %fasl-debug) debug)
                                   (cdr %fasl-debug))))
                 (unless private
                   (when (> (length (svref debug 2)) 1048576)
                     (miricl-compiler::hir-code-error debug "too many native debug entries"))
                   (setq private (copy-seq debug))
                   (setf (svref private 2) (copy-seq (svref debug 2)))
                   (setq %fasl-debug (cons debug private)))
                 (unless (and (eq (svref private 0) (car pair)) (< index (length (svref private 2)))
                              (eql id (svref (svref private 2) index)))
                   (miricl-compiler::hir-code-error initializer "native debug entry changed during load"))
                 (%%compile 34 nil private id)
                 private)
               (progn (miricl-compiler::copy-native-debug-info debug) debug)))
          ((not (eql id 0))
           (miricl-compiler::hir-code-error initializer "native debug entry lacks a descriptor"))
          (t (miricl-compiler::check-native-locations (car pair) nil nil)))))

(defun %execute-fasl-initializer (initializer)
  (let ((miricl-debugger::*phase* :validate))
    (unless (and (simple-vector-p initializer) (plusp (length initializer)))
      (error "Invalid compiled initializer."))
    (case (svref initializer 0)
      (:hir
       (%check-file-hir-initializer initializer)
       (let ((function (miricl-compiler:load-hir-code (svref initializer 1))))
         (setq miricl-debugger::*phase* :initialize)
         (funcall function)))
      (:native
       (let ((debug (%check-native-initializer initializer)))
         (setq miricl-debugger::*phase* :link)
         (let ((function (%%compile 17 (svref initializer 1) (svref initializer 2) nil)))
           (when debug (setq function (%%compile 34 function debug (svref initializer 4))))
           (setq miricl-debugger::*phase* :initialize)
           (funcall function))))
      (otherwise (error "Unknown compiled initializer kind.")))))

(defun %fasl-dump (object &optional slot)
  ;; Reserve graph references before encoding their contents. A worklist keeps
  ;; large constants independent of the host's control-stack depth.
  (let* ((%fasl-work nil)
         ;; A queued native entry first dumps its literal operands. Replace
         ;; only its private vector, keeping all graph and metadata indices.
         (root (if slot
                   (let ((index (or (gethash slot %fasl-seen) (error "Missing file initializer."))))
                     (remhash slot %fasl-seen)
                     (setf (aref %fasl-records index) object (gethash object %fasl-seen) index)
                     (push index %fasl-work)
                     index)
                   (%fasl-reference object)))
         ;; Ordinary files and compiler manifests seed NIL at zero and
         ;; retain discovery order. Compact files lay out their own runs.
         (group-conses (eql (gethash nil %fasl-seen) 0)))
    (loop while %fasl-work do
      (let* ((index (pop %fasl-work)) (object (aref %fasl-records index))
             (function-record (and (functionp object)
               (not (and %file-load-values (gethash object %file-load-values)))
               (%fasl-function-record object))))
        (setf (aref %fasl-records index)
          (cond
            ((and %file-load-values (gethash object %file-load-values))
             (setq %file-object-effects t)
             ;; These forms run while reconstructing constants even when the
             ;; surrounding local function is never called. Their dependencies
             ;; belong to object creation, independently of code reachability.
             (when (and %file-collect-object-references (fboundp 'miricl-compiler::form-references)
                        (not (simple-vector-p (car (gethash object %file-load-values)))))
               (multiple-value-bind (references barriers)
                   (miricl-compiler::form-references (car (gethash object %file-load-values)) %file-load-values)
                 (setq %file-object-references (union references %file-object-references :test #'equal)
                       %file-object-barriers (union barriers %file-object-barriers :test #'equal))))
             (list 10 (%fasl-reference (let ((recipe (car (gethash object %file-load-values))))
               (if (and (simple-vector-p recipe) (plusp (length recipe))
                        (member (svref recipe 0) '(:hir :native)))
                   recipe (%fasl-hir-initializer recipe))))))
            (function-record function-record)
            ((null object) '(0))
            ;; Most compiler objects are conses. Handle them before the
            ;; less common numeric, character and string type checks.
            ((consp object)
             (let ((item (car object)) (tail (cdr object)))
               (if (or (not group-conses) (atom tail))
                   (list 5 (%fasl-reference item) (%fasl-reference tail) (%%compile 8 object))
                   ;; Fresh ordinary CDRs would pop immediately, ahead of
                   ;; the CARs. Reserve them together up to the largest
                   ;; short run, stopping at any CAR already due on the stack.
                   (let* ((head (list 5 item nil (%%compile 8 object)))
                          (last head) (pending nil))
                     (loop repeat (1- 16)
                           while (and (consp tail) (not (gethash tail %fasl-seen))
                                      (not (and %file-load-values (gethash tail %file-load-values))))
                           do (when (consp item) (push item pending))
                              (when (and pending (member tail pending :test #'eq)) (return))
                              (setq item (car tail))
                              (let* ((next (list 5 item nil (%%compile 8 tail)))
                                     (id (vector-push-extend next %fasl-records)))
                                (setf (gethash tail %fasl-seen) id)
                                (rplaca (cddr last) id)
                                (setq last next tail (cdr tail))))
                     ;; Schedule captured CARs in order, then the final CDR.
                     ;; Only follow private links, never the possibly cyclic tail.
                     (loop for record = head then (aref %fasl-records (third record))
                           do (rplaca (cdr record) (%fasl-reference (second record)))
                           until (eq record last))
                     (rplaca (cddr last) (%fasl-reference tail))
                     head))))
            ((and (floatp object)
                  (= (logand (float-bits object)
                       (if (typep object 'single-float) #x7f800000 #x7ff0000000000000))
                     (if (typep object 'single-float) #x7f800000 #x7ff0000000000000)))
             ;; Nonfinite IEEE values have no ANSI reader syntax. Reconstruct
             ;; their bits through the existing load-time-value record, keeping
             ;; ordinary numeric records and the portable FASL format intact.
             (list 10 (%fasl-reference (%fasl-hir-initializer
               (list 'bits-float (float-bits object) (if (typep object 'single-float) 0f0 0d0))))))
            ((numberp object) (let ((*read-default-float-format* 'single-float))
                               (list 1 (write-to-string object :readably t :base 10 :radix nil))))
            ((characterp object) (list 2 (char-code object)))
            ;; CLHS 3.2.4.2.2 compares only active elements of vectors. We
            ;; reconstruct them without fill pointers, so encode their length
            ;; instead of their storage capacity, including for strings.
            ((stringp object) (list 3 (copy-seq object)))
            ((symbolp object) (list 4 (symbol-name object)
                              (and (symbol-package object) (package-name (symbol-package object)))
                              (if (symbol-package object) 0 (%%compile 9 object))))
            ((arrayp object)
             (let* ((length (and (vectorp object) (length object)))
                    (dimensions (if length (list length) (array-dimensions object)))
                    (type (%fasl-reference (array-element-type object))) (elements nil))
               (dotimes (i (or length (array-total-size object)))
                 (push (%fasl-reference (row-major-aref object i)) elements))
               (list 6 dimensions type (nreverse elements))))
            ((pathnamep object)
             (list 7 (%fasl-reference (list :host (pathname-host object) :device (pathname-device object)
               :directory (pathname-directory object) :name (pathname-name object) :type (pathname-type object)
               :version (pathname-version object))) (if (typep object 'logical-pathname) 1 0)))
            ((packagep object) (list 8 (package-name object)))
            (t
             (setq %file-object-effects t)
             (multiple-value-bind (creation initialization)
                 (if (hash-table-p object) (%fasl-hash-table-forms object) (make-load-form object))
               (let ((saved (%fasl-saved-slots object creation initialization))
                     (%compilation-complete t))
                 (when (and saved %file-collect-object-references (fboundp 'miricl-compiler::form-references))
                   (multiple-value-bind (references barriers)
                       (miricl-compiler::form-references (list 'progn creation initialization) %file-load-values)
                     (setq %file-object-references (union references %file-object-references :test #'equal)
                           %file-object-barriers (union barriers %file-object-barriers :test #'equal))))
                 (if saved saved
                 (let ((creation (%compile-form creation nil))
                       (initialization (%compile-form initialization nil)))
                   (when (and %file-collect-object-references (fboundp 'miricl-compiler::form-references))
                     (multiple-value-bind (references barriers)
                         (miricl-compiler::form-references (list 'progn creation initialization) %file-load-values)
                       (setq %file-object-references (union references %file-object-references :test #'equal)
                             %file-object-barriers (union barriers %file-object-barriers :test #'equal))))
                   (list 9 (%fasl-reference (%fasl-hir-initializer creation))
                           (%fasl-reference (%fasl-hir-initializer initialization))))))))))))
    root))

;; Collect instance references before constructing an initialization form.
;; This lets initialization wait for a creation dependency without leaving a
;; partially reconstructed form in the ordinary cons/vector graph.
(defun %fasl-dependencies (index &optional complete-graphs)
  (let ((dependencies (%%compile 35 index complete-graphs)))
    (if (eq dependencies t) (error '%fasl-not-created) dependencies)))
(defun %fasl-initialize (root)
  ;; A frame holds a recipe index and the remaining references in evaluation
  ;; order. Finish each dependency before resuming the referencing form.
  ;; A back edge can use an allocated instance (3), never a creation in flight (1).
  (let ((work (when (< (aref %fasl-states root) 3) (list (list root)))))
    (loop while work do
      (handler-case
        (loop while work do
          (let* ((frame (car work)) (index (car frame))
                 (record (aref %fasl-records index)) (kind (first record))
                 (state (aref %fasl-states index)))
            (cond
              ((zerop state)
               (setf (aref %fasl-states index) 1)
               (unless (= kind 11)
                 (setf (cdr frame) (%fasl-dependencies (second record)))))
              ((= state 2)
               (setf (aref %fasl-states index) 3
                     (cdr frame) (%fasl-dependencies
                       (if (= kind 11) (cons (third record) (remove -1 (fourth record)))
                           (third record)) t)))
              ((cdr frame)
               (let ((dependency (cadr frame)))
                 (setf (cdr frame) (cddr frame))
                 (case (aref %fasl-states dependency)
                   (1 (error '%fasl-not-created))
                   ((0 2)
                    (if (= (first (aref %fasl-records dependency)) 12)
                        (%fasl-object dependency)
                        (push (list dependency) work))))))
              ((= state 1)
               (setf (aref %fasl-values index)
                 (if (= kind 11)
                     (progn
                       (unless (and (listp (fourth record))
                                    (every (lambda (ref) (and (integerp ref) (<= -1 ref) (< ref (length %fasl-records))))
                                           (fourth record)))
                         (error "Invalid saved slot reference."))
                       (allocate-instance (%fasl-object (second record))))
                     (%execute-fasl-initializer (%fasl-object (second record)))))
               (if (= kind 10)
                   (progn (setf (aref %fasl-states index) 4) (pop work))
                   (setf (aref %fasl-states index) 2)))
              (t
               (if (= kind 11)
                   (let* ((bound 0) (i 0) (names (%fasl-object (third record)))
                          (values (mapcar (lambda (reference)
                            (prog1 (unless (= reference -1)
                                     (setq bound (logior bound (ash 1 i))) (%fasl-object reference))
                              (incf i))) (fourth record))))
                     (unless (= (length names) (length values)) (error "Invalid saved slot layout."))
                     (%restore-saved-slots (aref %fasl-values index) names values bound))
                   (%execute-fasl-initializer (%fasl-object (third record))))
               (setf (aref %fasl-states index) 4)
               (pop work)))))
        (%fasl-not-created (condition)
          ;; Only an initialization may wait. Undo unfinished creation
          ;; visits up to that frame, preserving any completed dependencies.
          (loop while (and work (= (aref %fasl-states (caar work)) 1))
                do (setf (aref %fasl-states (car (pop work))) 0))
          (unless work (error condition))
          (let ((index (car (pop work))))
            (setf (aref %fasl-states index) 2)
            (pushnew index %fasl-pending)))))))
(defun %fasl-object (index) (%%compile 27 index))
(defun %fasl-object-slow (index)
  (unless (and (integerp index) (<= 0 index) (< index (length %fasl-records)))
    (error "Invalid compiled object reference."))
  (let ((state (aref %fasl-states index)) (record (aref %fasl-records index)))
    (when (= state 1) (error '%fasl-not-created))
    (when (or (>= state 2) (member (first record) '(9 10 11)))
      (when (< state 3) (%fasl-initialize index))
      (return-from %fasl-object-slow (aref %fasl-values index)))
    (setf (aref %fasl-states index) 1)
    (setf (aref %fasl-values index)
      (case (car record)
        (0 nil)
        (1 (let ((*readtable* %fasl-readtable) (*read-eval* nil) (*read-base* 10)
                 (*read-default-float-format* 'single-float)) (read-from-string (cadr record))))
        (2 (or (code-char (cadr record)) (error "Invalid compiled character.")))
        (3 (copy-seq (cadr record)))
        (4 (if (plusp (cadddr record)) (%%compile 10 (cadddr record) (cadr record))
               (if (caddr record) (intern (cadr record) (or (find-package (caddr record))
                               (error 'package-error :package (caddr record))))
                   (make-symbol (cadr record)))))
        (5 (%%compile 13 index))
        (6
         (let ((array (make-array (cadr record) :element-type (%fasl-object (caddr record)))))
           (setf (aref %fasl-values index) array (aref %fasl-states index) 3)
           (loop for element in (cadddr record) for i from 0 do (setf (row-major-aref array i) (%fasl-object element)))
           array))
        (7
         (let ((parts (%fasl-object (cadr record))))
           (when (and (= (caddr record) 1) (not (ignore-errors (logical-pathname-translations (getf parts :host)))))
             (setf (logical-pathname-translations (getf parts :host)) nil))
           (apply 'make-pathname parts)))
        (8 (or (find-package (cadr record)) (error 'package-error :package (cadr record))))
        (12 (%fasl-load-function index record))
        (otherwise (error "Invalid compiled object kind."))))
    (setf (aref %fasl-states index) 4)
    (aref %fasl-values index)))
(defun %fasl-finish-initializations ()
  (loop while %fasl-pending do
    (let ((pending %fasl-pending) (progress nil))
      (setq %fasl-pending nil)
      (dolist (index pending)
        (%fasl-initialize index)
        (when (= (aref %fasl-states index) 4) (setq progress t)))
      (when (and %fasl-pending (not progress)) (error "Circular compiled creation dependencies.")))))

(defun %file-load-value-markers (body)
  ;; Find recipes before HIR removes unreachable local functions. Their
  ;; load-time evaluations remain observable even when their values are unused.
  (when (plusp (hash-table-count %file-load-values))
    (let ((work (list body)) (seen (make-hash-table :test 'eq)) (markers nil))
      (loop while work do
        (let ((object (pop work)))
          (unless (gethash object seen)
            (setf (gethash object seen) t)
            (cond ((gethash object %file-load-values) (push object markers))
                  ((consp object) (push (cdr object) work) (push (car object) work))))))
      (nreverse markers))))

(defun %file-emit-body (body complete &optional environment source-p block-p)
  (let* ((%file-object-references nil) (%file-object-barriers nil) (%file-object-effects nil)
         (%file-load-roots (list %fasl-records))
         (body (if complete (%file-lexical-form body nil nil nil nil) body))
         (initializer (let ((miricl-compiler::*hir-inline-file-block* (when block-p body)))
                        (%fasl-hir-initializer body environment source-p)))
         (%file-defun nil)
         (root (%fasl-dump initializer)))
    (dolist (marker (cdr %file-load-roots))
      (unless (nth-value 1 (gethash marker %fasl-seen))
        ;; A separate initializer returns the value so both portable and native
        ;; output retain its creation recipe. Emit it before the owning form.
        (let ((%file-definition nil)) (%file-emit-body (list 'quote marker) t))))
    (push root %fasl-roots)
    (when (eq %file-ir :compact)
      ;; Raw and partially prepared syntax can contain forms skipped by HIR
      ;; after a terminator. Keep the ordinary source checks in that case.
      (when (or source-p (not complete))
        (miricl-compiler::form-references body %file-load-values))
      ;; Anonymous roots still consume an ID. Later DEFUN initializers use
      ;; that same sequence to identify earlier definitions in this file.
      (unless %file-definition (incf %file-definition-id))
      (return-from %file-emit-body nil))
    (when (fboundp 'miricl-compiler::form-references)
      (multiple-value-bind (references barriers)
          (miricl-compiler::form-references body %file-load-values)
        (let ((descriptor (copy-list (or %file-definition
                              (list (incf %file-definition-id) :effect nil t nil)))))
          (when %file-object-effects (setf (fourth descriptor) t))
          (push (list root descriptor
                  (union references %file-object-references :test #'equal)
                  (union barriers %file-object-barriers :test #'equal)) %file-ir))))))

(defun %file-block-names (names)
  (miricl-compiler::compiler-list-length names "block entry points")
  (dolist (name names) (miricl-compiler::compiler-function-name name "block entry point"))
  (copy-list names))

(defun %file-block-flush ()
  (let ((definitions (nreverse %file-block-definitions))
        (forms (nreverse %file-block-forms))
        (entries %file-block-entries) (complete %file-block-complete)
        (source-p %file-block-source-p)
        (withdrawn (and %file-block-mode (first %file-block-withdrawn)))
        (protected nil))
    ;; Resolve proclamations before alpha conversion renames the synthetic
    ;; LABELS bindings. A withdrawn NOTINLINE may still govern earlier sites
    ;; in this block. Inner source declarations keep their lexical precedence.
    (dolist (definition definitions)
      (let ((name (first definition)))
        (when (or (and %global-inline-policy (eq (gethash name %global-inline-policy) 'notinline))
                  (and withdrawn (gethash name withdrawn)))
          (push name protected))))
    (when withdrawn (clrhash withdrawn))
    (when protected (push (list 'declare (cons 'notinline protected)) forms))
    (setq %file-block-definitions nil %file-block-forms nil %file-block-complete t
          %file-block-source-p nil)
    (dolist (entry entries)
      (unless (assoc entry definitions :test #'equal)
        (miricl-compiler::compiler-input-fail "block entry point" entry "no definition in this block")))
    (when definitions
      ;; The block is one indivisible initializer in the file IR. The existing
      ;; LABELS lowering owns escape analysis, calls, argument checks and types.
      (let ((%file-definition nil)
            (miricl-debugger::*phase* :compile)
            (miricl-debugger::*origin* (miricl-debugger::%computed-origin :compile-file nil)))
        (%file-emit-body (list* 'labels definitions forms) (and complete (not source-p)) nil source-p t)
        (when miricl-debugger::*block-origins* (clrhash miricl-debugger::*block-origins*))))))

(defun %file-block-declaration (spec)
  (when (and %file-compiling %file-block-mode)
    (miricl-compiler::compiler-list-length spec "block declaration")
    (case (car spec)
      (miricl-compiler:start-block
       (let ((entries (%file-block-names (cdr spec))))
         (%file-block-flush)
         (setq %file-block-active t %file-block-entries entries)))
      (miricl-compiler:end-block
       (%file-block-names (cdr spec))
       (%file-block-flush)
       (setq %file-block-active nil %file-block-entries nil)))))

(defun %file-policy-parameters (parameters)
  ;; Delayed blocks retain the definition-time global policy for defaults.
  ;; Body OPTIMIZE declarations start after these initializer expressions.
  (miricl-compiler::compiler-lambda-list parameters)
  (if (and (intersection parameters '(&optional &key &aux))
           (not (%file-literal-parameters-p parameters)))
      (let ((mode nil)
            (declaration (list 'declare (list 'optimize
              (list 'compilation-speed (ash %size-default-policy -4))
              (list 'space (logand 3 (ash %size-default-policy -2)))
              (list 'speed (logand %size-default-policy 3))))))
        (mapcar (lambda (spec)
          (cond ((member spec '(&optional &key &aux)) (setq mode t) spec)
                ((eq spec '&rest) (setq mode nil) spec)
                ((and mode (consp spec) (cdr spec))
                 (list* (car spec) (list 'locally declaration (second spec)) (cddr spec)))
                (t spec))) parameters))
      parameters))

(defun %file-block-defun (form environment compile-time-too)
  (when (and %file-block-active (null environment) (eq (car form) 'defun))
    (let* ((name (second form)) (body (cdddr form))
           (parameters (%file-policy-parameters (third form)))
           (declarations nil))
      (setq body (miricl-compiler::compiler-declaration-body body))
      (when (assoc name %file-block-definitions :test #'equal)
        (miricl-compiler::compiler-input-fail "block definition" form "duplicate function name"))
      (when (and (symbolp name) (macro-function name))
        (miricl-compiler::compiler-input-fail "block definition" name "function name conflicts with a macro"))
      (when compile-time-too (%%compile 7 environment form))
      (loop while (and (consp (car body)) (eq (caar body) 'declare)) do
        (push (pop body) declarations))
      (let* ((%compilation-complete t)
             (body (append (list (list 'declare (list 'optimize
                                       (list 'debug %debug-default-level) (list 'safety %safety-default-level)
                                       (list 'compilation-speed (ash %size-default-policy -4))
                                       (list 'space (logand 3 (ash %size-default-policy -2)))
                                       (list 'speed (logand %size-default-policy 3)))))
                        %file-top-declarations (nreverse declarations)
                        (list (list* 'block (if (consp name) (second name) name) body))))
             (source-p (%debug-form-p (list* 'lambda (third form) body)))
             ;; Debug lowering needs the original lexical names and macro
             ;; bindings. Prepared siblings keep their resolved call markers.
             (parts (if source-p (cons parameters body)
                        (let ((parts (%compile-lambda-parts parameters body environment)))
                          ;; Normalization moves body declarations into LET*.
                          ;; Its binder scaffolding keeps the definition policy.
                          (if (and (intersection parameters '(&optional &key &aux))
                                   (not (intersection (car parts) '(&optional &key &aux))))
                              (cons (car parts) (cons (copy-tree (first body)) (cdr parts)))
                              parts)))))
        (when source-p
          (setq %file-block-source-p t)
          (miricl-debugger::%defer-source form))
        (push (miricl-debugger::%remember
                (if (and %compilation-complete (not source-p)) (%%compile 2 name parts) (cons name parts))
                miricl-debugger::*origin*) %file-block-definitions)
        (setq %file-block-complete (and %file-block-complete %compilation-complete)))
      (when (or (null %file-block-entries) (member name %file-block-entries :test #'equal))
        (push (%compile-form
                (%definition-form '%install-defun (list 'function name) name (third form) (cdddr form))
                environment) %file-block-forms))
      t)))

(defun %compile-top-body (body environment compile-time-too)
  (let ((declarations nil))
    (multiple-value-setq (environment body) (%body-declaration-environment body environment))
    (loop while (and (consp (car body)) (eq (caar body) 'declare)) do
      (let ((declaration (pop body)))
        (push (cons 'declare (remove-if (lambda (spec)
          (and (symbolp (car spec)) (get (car spec) '%declaration-handler))) (cdr declaration))) declarations)
        (dolist (spec (cdr declaration))
          (when (member (car spec) '(miricl-compiler:start-block miricl-compiler:end-block))
            (miricl-compiler::compiler-input-fail "block declaration" spec "only valid as a global proclamation"))
          (when (eq (car spec) 'special)
            (dolist (name (cdr spec)) (setq environment (%%compile 11 environment name)))))))
    (let ((%file-top-declarations (append %file-top-declarations (nreverse declarations))))
      (dolist (form body) (%compile-top-level form environment compile-time-too)))))
(defun %compile-top-level (form environment compile-time-too)
  (let* ((miricl-debugger::*origin*
           (miricl-debugger::%origin form (or miricl-debugger::*origin* (%%debugger 16))))
         (miricl-debugger::*definition*
           (if (and (consp form) (member (car form) '(defun defmacro)) (consp (cdr form)))
               (second form) miricl-debugger::*definition*))
         (miricl-debugger::*phase* :compile))
  (when (fboundp 'miricl-compiler::compiler-source-form)
    (miricl-compiler::compiler-source-form form))
  ;; Defining forms establish the compilation environment before later forms
  ;; are read, without making ordinary DEFUN definitions available for use.
  (let* ((operator (and (consp form) (car form)))
         (%file-defun (if (and %file-earlier-defuns (eq operator 'defun) (null %file-defun))
                          (cons (second form) (incf %file-definition-id)) %file-defun))
         (%file-definition
           (or %file-definition
               (and (fboundp 'miricl-compiler::definition-info)
                    (miricl-compiler::definition-info form (incf %file-definition-id))))))
    (when (and (member operator '(defun defmacro defgeneric defvar defconstant defparameter))
               (consp (cdr form)) (symbolp (second form)))
      (miricl-debugger::%note-definition (second form) operator))
    (when (and (eq operator 'defun) (%file-block-defun form environment compile-time-too))
      (return-from %compile-top-level nil))
    ;; A literal global PROCLAIM can delimit blocks without EVAL-WHEN. DECLAIM
    ;; reaches the same path after its normal top-level macro expansion.
    (when (and (eq operator 'proclaim) (consp (second form)) (eq (car (second form)) 'quote)
               (consp (second (second form)))
               (member (car (second (second form))) '(miricl-compiler:start-block miricl-compiler:end-block)))
      (%file-block-declaration (second (second form)))
      (setq compile-time-too nil))
    ;; Top-level DEFVAR/DEFPARAMETER proclaim their names at compile time,
    ;; without evaluating the initializer or assigning the variable (CLHS).
    ;; Lexical canonicalization must see that proclamation in subsequent code.
    (when (member operator '(defvar defparameter))
      (proclaim (list 'special (second form))))
    (when (member operator '(in-package defpackage defmacro define-symbol-macro
                            defsetf define-setf-expander define-modify-macro
                            deftype defclass defstruct define-condition))
      (unless compile-time-too
        ;; DEFINE-CONDITION must establish the type during compilation. Its
        ;; report function can be an ordinary DEFUN in this same file, which
        ;; is available only after loading. Install the report at load time.
        (%%compile 7 environment
          (if (eq operator 'define-condition)
            (append (subseq form 0 4)
              (remove :report (nthcdr 4 form) :key #'car))
            form))))
    (multiple-value-bind (expansion expanded) (macroexpand-1 form environment)
      (when expanded (return-from %compile-top-level (%compile-top-level expansion environment compile-time-too))))
    (case operator
      (eval-when
        (let* ((situations (cadr form))
               (compile (or (intersection situations '(:compile-toplevel compile))
                            (and compile-time-too (intersection situations '(:execute eval)))))
               (load (intersection situations '(:load-toplevel load))))
          (if load (dolist (child (cddr form)) (%compile-top-level child environment compile))
              (when compile
                (let ((miricl-debugger::*phase* :compile-time))
                  (%%compile 7 environment (cons 'progn (cddr form))))))))
      (progn (dolist (child (cdr form)) (%compile-top-level child environment compile-time-too)))
      (locally (%compile-top-body (cdr form) environment compile-time-too))
      ((macrolet symbol-macrolet)
        (let ((new-environment environment))
          (dolist (definition (cadr form))
            (setq new-environment
              (if (eq operator 'symbol-macrolet)
                  (%%compile 6 new-environment (car definition) (cadr definition))
                  (%%compile 5 new-environment (car definition)
                    (%%compile 7 environment
                      (apply '%macro-lambda (car definition) (cadr definition) (cddr definition)))))))
          (%compile-top-body (cddr form) new-environment compile-time-too)))
      (otherwise
        (when compile-time-too
          (let ((miricl-debugger::*phase* :compile-time)) (%%compile 7 environment form)))
        (let ((%compilation-complete t))
          (let* ((source-p (or (eql %debug-default-level 3)
                              (%debug-form-p (cons 'locally (append %file-top-declarations (list form))))))
                 (compiled (if source-p form (%compile-form form environment))))
            (let ((body (if %file-top-declarations
                         (cons 'locally (append %file-top-declarations (list compiled))) compiled)))
              (if (and %file-block-active %file-block-definitions)
                  (progn (when source-p (miricl-debugger::%defer-source form))
                         (push (miricl-debugger::%remember body miricl-debugger::*origin*) %file-block-forms)
                         (when (and source-p environment)
                           (unless miricl-compiler::*hir-source-environments*
                             (setq miricl-compiler::*hir-source-environments* (make-hash-table :test 'eq)))
                           (setf (gethash body miricl-compiler::*hir-source-environments*) environment))
                         (when source-p (setq %file-block-source-p t))
                         (setq %file-block-complete (and %file-block-complete %compilation-complete)))
                  (%file-emit-body body (and %compilation-complete (not source-p)) environment source-p))))))))))

(defun %fasl-write (path roots records &optional metadata)
  (with-open-file (stream path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (dolist (byte '(0 97 115 109 1 0 0 0)) (write-byte byte stream))
    (miricl-compiler::write-indexed-unit stream roots records :metadata metadata)))
(defun %fasl-read-uleb (stream)
  (let ((value 0) (shift 0))
    (declare (type (integer 0 28) shift))
    (loop for byte = (read-byte stream) do
      (when (or (> shift 28) (and (= shift 28) (> byte 15)))
        (error "Invalid compiled section length."))
      (setq value (logior value (ash (logand byte 127) shift)))
      (unless (logbitp 7 byte) (return value)) (incf shift 7))))
(defun %fasl-read-header (stream)
  (dolist (byte '(0 97 115 109 1 0 0 0))
    (unless (= byte (read-byte stream)) (error "Invalid compiled file header."))))
(defun %fasl-section-end (stream)
  (unless (zerop (read-byte stream)) (error "Invalid compiled section kind."))
  (let* ((size (%fasl-read-uleb stream)) (end (+ (file-position stream) size)))
    (unless (and (> size 12) (<= end (file-length stream)))
      (error "Invalid compiled section size."))
    (let ((length (%fasl-read-uleb stream)))
      (unless (and (= length 11) (< (+ (file-position stream) length) end))
        (error "Invalid compiled section name."))
      (let ((name (make-string length)))
        (dotimes (i length) (setf (char name i) (code-char (read-byte stream))))
        (unless (equal name "miricl.fasl")
          (error "Invalid compiled section name."))
        end))))
(defun %load-compiled-unit (stream end print)
  ;; Bind these afresh for each unit, as if loading its original FASL separately.
  (let* ((*package* *package*) (*readtable* *readtable*)
         (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
         (%fasl-readtable (copy-readtable nil))
         (payload (miricl-compiler::read-unit-payload stream end))
         (%fasl-records (coerce (second payload) 'vector))
         (%fasl-values (make-array (length %fasl-records)))
         (%fasl-states (make-array (length %fasl-records) :initial-element 0))
         (%fasl-pending nil) (%fasl-debug t))
    ;; Reconstruct and execute each root before touching the next one. The
    ;; native loop preserves load-time dependencies without Lisp dispatch for
    ;; every root and every empty pending-initialization check.
    (let ((miricl-debugger::*phase* :initialize))
      (unwind-protect (%%compile 31 (first payload) print)
        (when (consp %fasl-debug) (%%compile 34 nil nil 0))))))
(defun %load-compiled-file (pathname truename options)
  (let ((*load-pathname* pathname) (*load-truename* truename)
        (miricl-debugger::*artifact* (namestring truename)) (miricl-debugger::*section-start* nil)
        (miricl-debugger::*operation* :load) (miricl-debugger::*phase* :decode)
        (miricl-debugger::*definition* nil))
    (%load-message truename (car options))
    (with-open-file (binary truename :element-type '(unsigned-byte 8))
      (%fasl-read-header binary)
      (loop for start = (file-position binary) while (< start (file-length binary)) do
        (setq miricl-debugger::*section-start* start)
        (let ((end (%fasl-section-end binary)))
          (%load-compiled-unit binary end (cadr options))
          (file-position binary end))))
    t))

(defun compile-file-pathname (input-file &key (output-file nil output-file-p) &allow-other-keys)
  (let* ((input (merge-pathnames input-file))
         (default (make-pathname :defaults input :type "wasm"
                    :name (or (pathname-name input) (pathname-name *default-pathname-defaults*)))))
    (if output-file-p
        (let ((output (merge-pathnames output-file default)))
          (make-pathname :defaults output
            :name (or (pathname-name output) (pathname-name default))
            :type (or (pathname-type output) (pathname-type default))))
        default)))

(defun compile-file (input-file &key (output-file nil outputp) (verbose *compile-verbose*) (print *compile-print*) (external-format :default)
                                   (block-compile miricl-compiler:*block-compile-default*) entry-points compact)
  (with-compilation-unit ()
  (let ((miricl-compiler::*compiling-evaluation* t)
        (miricl-debugger::*analysis* (when miricl-debugger:*compiler-notes* (make-hash-table :test 'eq))))
  (when (fboundp 'miricl-compiler::ensure-compiler) (miricl-compiler::ensure-compiler))
  (when (and compact (not (fboundp 'miricl-compiler::write-compact-file)))
    (error "Compact file output requires the whole-program compiler."))
  (unless (member block-compile '(nil :specified t))
    (miricl-compiler::compiler-input-fail "block compilation mode" block-compile "expected NIL, :SPECIFIED or T"))
  (%file-block-names entry-points)
  ;; The interpreter-only image performs minimal compilation. Block directives
  ;; retain their no-op meaning there, without hiding or sealing definitions.
  (unless (fboundp 'miricl-compiler::ensure-compiler)
    (setq block-compile nil entry-points nil))
  (let* ((inputs (if (consp input-file) input-file (list input-file)))
         (count (miricl-compiler::compiler-list-length inputs "compiler input files"))
         (first (or (and (plusp count) (first inputs)) (error "Missing compiler input file.")))
         (*package* *package*) (*readtable* *readtable*)
         (*compile-file-pathname* (merge-pathnames first)) (*compile-file-truename* (truename first))
         (target (if outputp (compile-file-pathname first :output-file output-file) (compile-file-pathname first)))
         (%file-compiling t) (%file-hir-parameters t) (%file-load-values (make-hash-table :test 'eq))
         (%file-lexical-names (make-array 16 :adjustable t :fill-pointer 0))
         (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal))
         (%fasl-records (make-array 32 :adjustable t :fill-pointer 0))
         (%fasl-seen (make-hash-table :test 'eq)) (%fasl-roots nil) (%file-top-declarations nil)
         (%file-native
           (when (and miricl-compiler:*compile-fasl-initializers*
                      (fboundp 'miricl-compiler::queue-native-file-entry) (%%compile 21 nil))
             (list nil (make-hash-table) (make-hash-table :test 'eq))))
         (%file-definition nil) (%file-definition-id 0) (%file-ir (when compact :compact))
         ;; Object recipes from MAKE-LOAD-FORM and LOAD-TIME-VALUE can
         ;; supply their own syntax independently of the enclosing body.
         (%file-collect-object-references t)
         (%file-block-mode block-compile) (%file-block-active (eq block-compile t))
         (%file-block-withdrawn (if block-compile (cons (make-hash-table :test 'equal) %file-block-withdrawn)
                                    %file-block-withdrawn))
         (%file-block-entries (and (eq block-compile t) (copy-list entry-points))) (%file-block-definitions nil)
         (%file-block-forms nil) (%file-block-complete t) (%file-block-source-p nil)
         (miricl-compiler::*hir-source-environments* nil)
         (miricl-debugger::*block-origins* (and block-compile (make-hash-table :test 'eq)))
         (miricl-debugger::*operation* :compile-file)
         (warnings nil) (failure nil))
    ;; List runs can omit a final CDR of zero. Compact output already
    ;; places NIL first when it assigns the live records their ordinals.
    (unless compact (%fasl-dump nil))
    (when verbose (format t "~&; Compiling ~A~%" *compile-file-truename*))
    (handler-bind ((warning (lambda (condition) (setq warnings t) (unless (typep condition 'style-warning) (setq failure t))))
                   (error (lambda (condition) (declare (ignore condition)) (setq warnings t failure t))))
      (dolist (input inputs)
        (let ((*compile-file-pathname* (merge-pathnames input)) (*compile-file-truename* (truename input))
              (%file-defun nil)
              (%file-earlier-defuns
                (when (and (null block-compile) (fboundp 'miricl-compiler::ensure-compiler))
                  (make-hash-table :test 'equal))))
          (with-open-file (stream *compile-file-truename* :external-format external-format)
            (miricl-debugger:with-diagnostic-input
                (stream :source (namestring *compile-file-truename*) :operation :compile-file)
              (let ((eof (list nil)))
                (loop for form = (read stream nil eof) until (eq form eof) do
                  (when print (format t "~&; ~S~%" (if (consp form) (car form) form)))
                  (%compile-top-level form nil nil)))))))
      (%file-block-flush)
      (let ((miricl-debugger::*artifact* (namestring target)) (miricl-debugger::*section-start* nil)
            (miricl-debugger::*phase* :encode)
            (roots (nreverse %fasl-roots)))
        (when (car %file-native)
          (let ((batch %file-native) (%file-native nil) (%file-defun nil))
            (miricl-compiler::emit-native-file-entries batch roots)))
        (if compact
            (let ((records (coerce %fasl-records 'simple-vector)))
              (setq %fasl-records nil %fasl-seen nil %file-load-values nil
                    %file-lexical-names nil miricl-compiler::*hir-source-environments* nil)
              (miricl-compiler::write-compact-file target roots records))
            (%fasl-write target roots (if roots %fasl-records (vector))
              (when (fboundp 'miricl-compiler::definition-info)
                (list :miricl-ir (namestring *compile-file-truename*) (nreverse %file-ir)))))))
    (values (truename target) warnings failure)))))
