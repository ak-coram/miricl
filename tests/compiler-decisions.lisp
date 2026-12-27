(in-package #:cl-user)

;; Use small programs that exercise both sides of the compiler decisions and
;; check their results before the host reads the collected counters.
(let ((scalar '(lambda ()
                 (declare (optimize (space 2) (speed 1) (debug 1)))
                 (do ((position 0 (logand (+ position 3) 65535)))
                     ((>= position 65530) position))))
      (callback '(lambda (visit)
                   (declare (optimize (space 2) (speed 1) (debug 1)))
                   (do ((position 0 (logand (+ position 3) 65535)))
                       ((>= position 65530) position)
                     (funcall visit position))))
      (stopped-at (* 3 (ceiling 65530 3)))
      (visits 0))
  (assert (= (funcall (miricl-compiler:compile-native scalar)) stopped-at))
  (assert (= (funcall (miricl-compiler:compile-native callback)
               (lambda (position)
                 (assert (= position (* 3 visits)))
                 (incf visits)))
             stopped-at))
  (assert (= visits (ceiling stopped-at 3)))
  (assert (= (funcall (miricl-compiler:compile-native
                       `(lambda () (declare (optimize (space 3) (speed 1) (debug 1)))
                          ,@(cdddr scalar))))
             stopped-at)))

;; The callback can leave the loop nonlocally or return to its latch.
(progn
  (let* ((limit 65530)
         (stop (* 3 (ceiling limit 3)))
         (last-trip (- stop 3))
         (visits nil)
         (worker (miricl-compiler:compile-native
                  `(lambda (visit)
                     (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                     (do ((position 0 (logand (+ position 3) 65535)))
                         ((>= position ,limit) position)
                       (when (= position ,last-trip) (funcall visit)))))))
    (assert (equal (multiple-value-list
                     (catch 'exit-loop
                       (funcall worker (lambda ()
                                         (push :escape visits)
                                         (throw 'exit-loop (values :escaped nil))))))
                   '(:escaped nil)))
    (assert (equal (multiple-value-list
                     (funcall worker (lambda ()
                                       (push :return visits)
                                       (values nil :unused))))
                   (list stop)))
    (assert (equal visits '(:return :escape)))))

;; Keep the saved object and result count across loop iterations.
(dolist (value '(nil 9))
  (progn
    (let ((function (miricl-compiler:compile-native
                     `(lambda (initial)
                        (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                        (let ((saved initial))
                          (do ((position 0 (logand (+ position 3) 65535)))
                              ((>= position 65530) (values position saved))
                            (setq saved ,value)))))))
      (assert (equal (multiple-value-list (funcall function :initial))
                     (list (* 3 (ceiling 65530 3)) value))))))

(let ((branch (miricl-compiler:compile-native
                '(lambda (choice)
                   (declare (optimize (debug 1)))
                   (if (if choice nil nil) 0 42)))))
  (assert (= (funcall branch t) (funcall branch nil) 42)))

;; Keep distinct values live across a backward edge, including locals beyond
;; the first bitmap word. Only three of the bindings change on each trip.
(let* ((names (loop repeat 131 collect (gensym)))
       (input (loop for i below (length names) collect i))
       (middle (floor (length names) 2))
       (worker (miricl-compiler:compile-native
                `(lambda (input trips)
                   (let ,(loop for name in names collect `(,name (pop input)))
                     (dotimes (trip trips)
                       (rotatef ,(first names) ,(nth middle names) ,(car (last names))))
                     (list ,@names))))))
  (dotimes (trips 4)
    (let ((expected (copy-list input)))
      (dotimes (i trips)
        (rotatef (first expected) (nth middle expected) (car (last expected))))
      (assert (equal expected (funcall worker input trips))))))

;; The executable bounds on the loop state justify keeping a signed right
;; shift raw through the bitwise operations and the next iteration.
(progn
  (let ((worker (miricl-compiler:compile-native
                  '(lambda ()
                     (declare (optimize (space 2) (speed 1) (safety 1)))
                     (let ((state 1))
                       (dotimes (index 10000 state)
                         (setq state (logand (logior (ash state -1) index) 65535))))))))
    (assert (equal (multiple-value-list (funcall worker)) '(16383)))))

(let ((inline (miricl-compiler:compile-native
                '(lambda (value)
                   (flet ((increment (x) (1+ x)))
                     (declare (inline increment))
                     (increment value)))))
      (retained (miricl-compiler:compile-native
                  '(lambda (value)
                     (flet ((increment (x) (1+ x)))
                       (declare (notinline increment))
                       (increment value))))))
  (assert (= (funcall inline 41) (funcall retained 41) 42)))

;; The compiler can group iterations even with a callback on an integer.
;; A fresh pair escapes to the callback. NOTINLINE keeps the addition
;; out of line, so the recurrence cannot replace it with integer operations.
(dolist (policy '(inline notinline))
  (dolist (callback '(nil :value :pair))
    (miricl-compiler:with-compilation-statistics (statistics)
      (let* ((worker (miricl-compiler:compile-native
                       `(lambda (n seed ,@(when callback '(visit)))
                          (declare (,policy +))
                          (do ((i 0 (1+ i)) (a seed b) (b 1 (logand #xffff (+ a b))))
                              ((= i n) a)
                            ,@(case callback
                                (:value '((funcall visit a)))
                                (:pair '((funcall visit (cons a b)))))))))
             (rows (miricl-compiler:compilation-statistics-report statistics))
             (outcome (second (assoc :decision/integer-recurrences rows)))
             (visits nil))
        (assert (= (if callback
                       (funcall worker 5 7 (lambda (item) (push item visits)))
                       (funcall worker 5 7))
                   26))
        (case callback
          (:value (assert (equal (reverse visits) '(7 1 8 9 17))))
          (:pair (assert (equal (reverse visits) '((7 . 1) (1 . 8) (8 . 9) (9 . 17) (17 . 26))))))
        ;; A single loop has only one outcome, even if several paths
        ;; or layouts were tried. A failed trial contributes no features.
        (when (eq policy 'inline)
          (assert (= 1 (loop for (rule detail count) in rows
                             when (eq rule :decision/integer-recurrences) sum count)))
          (unless callback (assert (eq outcome :applied/i31))))
        (when (or (eq policy 'notinline) (eq callback :pair))
          (assert (not (member outcome '(:applied/i31 :applied/i64))))
          (assert (null (assoc :optimization/integer-recurrences rows))))))))

;; The same group can retain several optional paths, independent of
;; which path the live callback takes. Exercise held and indirect calls.
(let ((increment (miricl-compiler:compile-native '(lambda (x) (1+ x))))
      (toggle (miricl-compiler:compile-native '(lambda (x) (if x nil :on)))))
  (dolist (callee '(source (car source)))
    (let ((worker (miricl-compiler:compile-native
                    `(lambda (n seed source)
                       (do ((i 0 (1+ i)) (x seed (funcall ,callee x)))
                           ((>= i n) (values x i)))))))
      (flet ((run (seed function)
               (multiple-value-list
                (funcall worker 17 seed (if (consp callee) (list function) function)))))
        (assert (equal (run 2 increment) '(19 17)))
        (assert (equal (run nil toggle) '(:on 17)))))))

(let ((worker (miricl-compiler:compile-native
                '(lambda (n seed factor)
                   (do ((i 0 (1+ i)) (x seed (+ (* x factor) i)))
                       ((>= i n) (values x i)))))))
  (assert (equal (multiple-value-list (funcall worker 2 (ash 1 30) 2))
                 (list (1+ (ash 1 32)) 2))))

;; An argument that exits the caller's contour prevents the call from reaching
;; its continuation, independently of whether expansion would be allowed.
(dolist (policy '(inline notinline))
  (miricl-compiler:with-compilation-statistics (statistics)
    (let ((function (miricl-compiler:compile-native
                      `(lambda ()
                         (flet ((increment (x) (1+ x)))
                           (declare (,policy increment))
                           (block exit (increment (return-from exit 42))))))))
      (assert (= (funcall function) 42))
      (assert (not (assoc :decision/lexical-inline
                          (miricl-compiler:compilation-statistics-report statistics)))))))

;; Automatic inlining exposes a literal step. Explicit INLINE exposes an
;; arithmetic result that crosses the helper's implicit block exit.
(let ((entry 'diagnostic-block-loop)
      (helper 'diagnostic-block-step)
      (source "/compiler-decisions-block.lisp")
      (portable "/compiler-decisions-block.wasm")
      (native "/compiler-decisions-block-native.wasm")
      (policy '(optimize (space 2) (speed 1) (safety 1) (debug 1)))
      (expected (list (* 3 (ceiling 65530 3)))))
  (flet ((check-decision (statistics rule decision phase)
           (assert (find-if (lambda (row)
                              (and (eq (first row) rule)
                                   (eq (second row) decision)
                                   (plusp (third row))))
                            (miricl-compiler:compilation-statistics-report statistics))
                   () "Expected ~S decision ~S in ~S." rule decision phase))
         (check-entry (function &optional nativep)
           (when nativep (assert (compiled-function-p function)))
           (assert (equal (multiple-value-list (funcall function)) expected))))
    ;; Compile the same marked source through all three application routes.
    ;; A native input exercises reuse, so only convert fresh portable code.
    (with-open-file (stream source :direction :output :if-exists :supersede)
      (dolist (form '((defun diagnostic-sum-list (input seed)
                       (do ((tail input (cdr tail))
                            (total seed (+ total (car tail))))
                           ((endp tail) total)))
                      (defun diagnostic-sum-table (input seed)
                       (with-hash-table-iterator (next input)
                         (loop
                           (multiple-value-bind (present key value) (next)
                             (declare (ignore key))
                             (unless present (return seed))
                             (incf seed value)))))
                      (defun diagnostic-escape (visit items)
                        (block done
                          (funcall visit (lambda () (return-from done (values-list items))))
                          (values :normal items)))
                      (defun diagnostic-receive (visit)
                        (handler-case (values 1 nil 3)
                          (:no-error (a b c) (funcall visit a b c)))
                        (values (restart-case (signal "normal") (recover () :other)) :end))))
        (write form :stream stream :readably t)
        (terpri stream)))
    (let ((miricl-compiler:*compile-fasl-initializers* nil))
      (assert (compile-file source :output-file portable :verbose nil)))
    (dolist (phase '(:direct :file :bundle :reuse))
      (miricl-compiler:with-compilation-statistics (statistics)
        (ecase phase
          (:direct (let ((miricl-compiler:*compile-evaluations* t)) (load source :verbose nil)))
          (:file (let ((miricl-compiler:*compile-fasl-initializers* t))
                   (assert (compile-file source :output-file native :verbose nil))))
          (:bundle (miricl-compiler:compile-native-bundle portable native))
          (:reuse (miricl-compiler:compile-native-bundle native portable)))
        (unless (eq phase :direct) (check-decision statistics :planning/native-unit phase phase))
        (dolist (item '((:decision/private-iteration :applied)
                        (:decision/cursor-prefix :applied)
                        (:decision/loop-arithmetic :applied)
                        (:decision/terminal-landing :applied/forward)
                        (:decision/control-result :applied/discard)
                        (:decision/control-result :applied/primary)
                        (:decision/restart-signal-result :full-result)))
          (if (eq phase :reuse)
              (assert (not (assoc (first item) (miricl-compiler:compilation-statistics-report statistics))))
              (check-decision statistics (first item) (second item) phase))))
      (unless (eq phase :direct) (load (if (eq phase :reuse) portable native) :verbose nil))
      (let ((seen nil) (items '(1 nil 3)))
        (assert (equal (multiple-value-list (funcall 'diagnostic-escape #'funcall items)) items))
        (assert (equal (multiple-value-list
                         (funcall 'diagnostic-receive (lambda (&rest args) (setq seen args))))
                       '(nil :end)))
        (assert (equal seen items))
        (fmakunbound 'diagnostic-escape)
        (fmakunbound 'diagnostic-receive))
      (let ((table (make-hash-table)) (items '(1 2 3/2 4)))
        (loop for item in items for key from 0 do (setf (gethash key table) item))
        (loop for name in '(diagnostic-sum-list diagnostic-sum-table) for input in (list items table)
              do (assert (equal (multiple-value-list (funcall (fdefinition name) input 5))
                                (list (reduce #'+ items :initial-value 5))))
                 (fmakunbound name))))
    (dolist (directive '(nil inline notinline))
      (let* ((decision (if (eq directive 'notinline) :notinline :applied))
             (definitions
              `((defun ,helper ,(when directive '(position))
                  (declare ,policy)
                  ,(if directive '(logand (+ position 3) 65535) 3))
                (defun ,entry ()
                  (declare ,policy ,@(when directive (list (list directive helper))))
                  (do ((position 0 ,(if directive `(,helper position)
                                       `(logand (+ position (,helper)) 65535))))
                      ((>= position 65530) position))))))
        (miricl-compiler:with-compilation-statistics (statistics)
          (let ((entries (miricl-compiler:compile-native-module definitions :entry-points (list entry))))
            (check-decision statistics :decision/lexical-inline decision :sealed-module)
            (check-entry (cdr (assoc entry entries)) t)))
        (with-open-file (stream source :direction :output :if-exists :supersede)
          (dolist (definition definitions)
            (write definition :stream stream :readably t)
            (terpri stream)))
        (miricl-compiler:with-compilation-statistics (statistics)
          (let ((miricl-compiler:*compile-fasl-initializers* nil))
            (assert (compile-file source :output-file portable :verbose nil
                                  :block-compile t :entry-points (list entry))))
          (check-decision statistics :decision/lexical-inline decision :file-block))
        (load portable :verbose nil)
        (check-entry (fdefinition entry))
        (miricl-compiler:compile-native-bundle portable native)
        (fmakunbound entry)
        (load native :verbose nil)
        (check-entry (fdefinition entry) t)
        (assert (not (fboundp helper)))
        (fmakunbound entry)))
    ;; A block is lowered after its last form. A later proclamation must
    ;; not retroactively inline a call made under NOTINLINE.
    (with-open-file (stream source :direction :output :if-exists :supersede)
      (dolist (form '((eval-when (:compile-toplevel)
                        (proclaim '(notinline diagnostic-delayed-step)))
                      (defun diagnostic-delayed-step (x) (1+ x))
                      (defun diagnostic-delayed-call (x) (diagnostic-delayed-step x))
                      (eval-when (:compile-toplevel)
                        (proclaim '(inline diagnostic-delayed-step)))))
        (write form :stream stream :readably t)
        (terpri stream)))
    (miricl-compiler:with-compilation-statistics (statistics)
      (assert (compile-file source :output-file portable :verbose nil :block-compile t
                            :entry-points '(diagnostic-delayed-call)))
      (check-decision statistics :decision/lexical-inline :notinline :delayed-block))
    (load portable :verbose nil)
    (unwind-protect (assert (= (funcall (fdefinition 'diagnostic-delayed-call) 41) 42))
      (fmakunbound 'diagnostic-delayed-call))))

(let ((typed (miricl-compiler:compile-native
               '(lambda (value)
                  (declare (optimize (safety 1) (debug 0)))
                  (1+ (logand value 1023)))))
      (generic (miricl-compiler:compile-native
                 '(lambda (value)
                    (declare (optimize (safety 1) (debug 0)))
                    (1+ value)))))
  (assert (= (funcall typed 7) 8))
  (assert (= (funcall generic 3/2) 5/2))
  (let ((wide (ash 1 80)))
    (assert (= (funcall generic wide) (+ wide 1)))))

(let ((cached (miricl-compiler:compile-native
                '(lambda (value)
                   (declare (optimize (safety 1) (debug 0)))
                   (1+ (1+ (logand value 1023))))))
      (extract (miricl-compiler:compile-native
                 '(lambda (value)
                    (declare (type (signed-byte 32) value) (optimize (safety 0) (debug 0)))
                    (1+ value))))
      (worker (miricl-compiler:compile-native
                '(lambda (array index)
                   (declare (optimize (speed 1) (space 2) (safety 1) (debug 1)))
                   (logand (aref array index) 36028797018963967))))
      (packet (miricl-compiler:compile-native '(lambda (value) (values value value)))))
  (assert (= (funcall cached 7) (funcall extract 8) 9))
  (assert (= (funcall worker (vector 777) 0) 777))
  (assert (equal (multiple-value-list (funcall packet 42)) '(42 42))))

;; The same recurrence can use a raw AREF index unless a proclamation
;; requires an out-of-line call. Observe the lowering without redefining AREF.
(let ((policy (miricl-compiler::compiler-primitive 10 1 "%GLOBAL-INLINE-POLICY")))
  (progv (list policy) (list nil)
    (dolist (directive '(nil notinline))
      (when directive (proclaim (list directive 'aref)))
      (miricl-compiler:with-compilation-statistics (statistics)
        (let ((worker (miricl-compiler:compile-native
                        '(lambda (array)
                           (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                           (let ((last nil))
                             (dotimes (index 4 last)
                               (setq last (aref array index))))))))
          (assert (equal (multiple-value-list (funcall worker #(:a :b :c :d))) '(:d)))
          (assert (eq (null directive)
                      (not (null (assoc :optimization/raw-aref-index
                                       (miricl-compiler:compilation-statistics-report statistics)))))))))))

;; Stored HIR with no lexical policy must honor NOTINLINE when native
;; compilation starts. Exercise both an identity test and a constructor.
(let ((policy (miricl-compiler::compiler-primitive 10 1 "%GLOBAL-INLINE-POLICY")))
  (dolist (predicate '(eq eql))
    (progv (list policy) (list nil)
      (let ((wire (miricl-compiler:emit-hir-code
                   (miricl-compiler:compile-to-hir
                    `(lambda (x) (if (,predicate x :tag) (cons x nil) nil))))))
        (dolist (directive '(nil notinline))
          (when directive (proclaim (list directive predicate 'cons)))
          (miricl-compiler:with-compilation-statistics (statistics)
            (let* ((worker (miricl-compiler::compile-native-hir wire))
                   (plans (loop for (rule kind) in (miricl-compiler:compilation-statistics-report statistics)
                                when (eq rule :planning/inline-primitive) collect kind)))
              (assert (equal (funcall worker :tag) '(:tag)))
              (assert (null (funcall worker :other)))
              (dolist (kind '(:eq :cons))
                (assert (eq (null directive) (not (null (member kind plans)))))))))))))

;; Check equality and bounds on specialized and general arrays.
(loop for (predicate bound) in '((= 6) (= (length input)) (eql 6) (eql (length input))) do
  (miricl-compiler:with-compilation-statistics (statistics)
    (let* ((worker (miricl-compiler:compile-native
                    `(lambda (input)
                       (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                       (let ((matches (make-array 0 :adjustable t :fill-pointer 0)))
                         (dotimes (index ,bound matches)
                           (when ,(if (integerp bound)
                                      `(,predicate 23 (aref input index))
                                      `(,predicate (aref input index) 23))
                             (vector-push-extend index matches)))))))
           (octets (make-array 6 :element-type '(unsigned-byte 8)
                                 :initial-contents '(7 23 8 23 23 9))))
      (assert (equalp (multiple-value-list (funcall worker octets)) '(#(1 3 4))))
      (assert (equalp (miricl-threads:without-interrupts (funcall worker octets)) #(1 3 4)))
      (assert (equalp (multiple-value-list (funcall worker #(7 23.0d0 8 23 23.0 9)))
                      (if (eq predicate '=) '(#(1 3 4)) '(#(3)))))
      (when (integerp bound)
        (let ((short (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(7 23))))
          (assert (handler-case (progn (funcall worker short) nil)
                    (type-error (error)
                      (and (eql (type-error-datum error) 2)
                           (not (typep 2 (type-error-expected-type error)))))))))
      (assert (equalp (funcall worker octets) #(1 3 4))))))

(miricl-compiler:with-compilation-statistics (statistics)
  (let ((worker (miricl-compiler:compile-native
                 '(lambda (input)
                    (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)) (notinline eql))
                    (let ((matches (make-array 0 :adjustable t :fill-pointer 0)))
                      (dotimes (index (length input) matches)
                        (when (eql (aref input index) 23)
                          (vector-push-extend index matches))))))))
    (assert (equalp (funcall worker #(23.0 23 4)) #(1)))))

;; Resuming the matching arm preserves callback order and the next live read.
(dolist (test '((zerop (aref input index)) (eql (aref input index) 0)))
 (miricl-compiler:with-compilation-statistics (statistics)
  (let ((worker (miricl-compiler:compile-native
                 `(lambda (input count visit)
                    (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                    (dotimes (index count)
                      (when ,test
                        (funcall visit index)))
                    (values input count))))
        (input (make-array 5 :element-type '(unsigned-byte 8)
                             :initial-contents '(9 0 8 0 7)))
        (visited nil))
    (assert
     (equal (multiple-value-list
             (funcall worker input 5
                      (lambda (index)
                        (push index visited)
                        (when (= index 1)
                          (setf (aref input 3) 6 (aref input 4) 0))
                        (values :ignored nil))))
            (list input 5)))
    (assert (equal (reverse visited) '(1 4)))
    ;; Multiple hits in a block, matching padding, and matches just outside
    ;; the captured bound must not change the first reported index.
    (dolist (size '(0 15 16 17 31 32 33 49))
      (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 255))
            (hits nil))
        (miricl-threads:without-interrupts
          (funcall worker bytes size (lambda (index) (error "Unexpected match at ~D" index))))
        (dolist (index '(0 3 15 16 31 32 48))
          (when (< index size) (setf (aref bytes index) 0)))
        (let ((limit (max 0 (1- size))))
          (miricl-threads:without-interrupts
            (funcall worker bytes limit (lambda (index) (push index hits))))
          (assert (equal (reverse hits)
                         (loop for i below limit when (zerop (aref bytes i)) collect i))))
        (when (plusp size)
          (assert (eql 0 (catch 'first-match
                           (miricl-threads:without-interrupts
                             (funcall worker bytes size
                                      (lambda (index) (throw 'first-match index))))
                           nil))))))
    (let ((bytes (make-array 49 :element-type '(unsigned-byte 8) :initial-element 255))
          (hits nil))
      (setf (aref bytes 2) 0 (aref bytes 7) 0 (aref bytes 48) 0)
      (miricl-threads:without-interrupts
        (funcall worker bytes 49
                 (lambda (index)
                   (push index hits)
                   (when (= index 2) (setf (aref bytes 7) 255 (aref bytes 9) 0)))))
      (assert (equal (reverse hits) '(2 9 48))))
    (let* ((a (make-array 53 :element-type '(unsigned-byte 8) :initial-element 255))
           (b (make-array 53 :element-type '(unsigned-byte 8) :initial-element 255))
           (view (make-array 49 :element-type '(unsigned-byte 8) :adjustable t
                             :displaced-to a :displaced-index-offset 1))
           (hits nil))
      (setf (aref a 3) 0 (aref a 7) 0 (aref b 7) 0 (aref b 34) 0 (aref b 52) 0)
      (miricl-threads:without-interrupts
        (funcall worker view 49
                 (lambda (index)
                   (push index hits)
                   (when (= index 2)
                     (adjust-array view 49 :displaced-to b :displaced-index-offset 3)))))
      (assert (equal (reverse hits) '(2 4 31))))
    ;; A valid prefix stays observable even if the displacement target
    ;; shrinks during the first callback and the whole next window is denied.
    (let* ((owner (make-array 50 :element-type '(unsigned-byte 8) :adjustable t
                              :initial-element 255))
           (view (make-array 49 :element-type '(unsigned-byte 8)
                             :displaced-to owner :displaced-index-offset 1))
           (hits nil))
      (setf (aref view 2) 0 (aref view 6) 0 (aref view 17) 0)
      (assert (handler-case
                  (progn
                    (miricl-threads:without-interrupts
                      (funcall worker view 49
                               (lambda (index)
                                 (push index hits)
                                 (when (= index 2) (adjust-array owner 12)))))
                    nil)
                (error () t)))
      (assert (equal (reverse hits) '(2 6)))
      (setf hits nil)
      (funcall worker view 10 (lambda (index) (push index hits)))
      (assert (equal (reverse hits) '(2 6)))))))

(loop for (test expected false-arm) in
      '(((= 255 (aref input index)) :high)
        ((= (aref input index) 255) :low t)
        ((/= (aref input index) 255) :low)
        ((not (/= (aref input index) 255)) :high)
        ((eql 255 (aref input index)) :high)
        ((not (eql (aref input index) 255)) :low)
        ((eql (aref input index) 255) :low t)
        ((eql (aref input index) -1) :none)
        ((not (eql (aref input index) 256)) :all)
        ((zerop (aref input index)) :high t)
        ((= (aref input index) 256) :none)
        ((/= (aref input index) -1) :all)) do
  (miricl-compiler:with-compilation-statistics (statistics)
    (let* ((keep '(vector-push-extend index matches))
           (worker (miricl-compiler:compile-native
                    `(lambda (input)
                       (declare (optimize (space 2) (speed 1) (safety 1) (debug 1)))
                       (let ((matches (make-array 0 :adjustable t :fill-pointer 0)))
                         (dotimes (index 35 matches)
                           (if ,test ,(unless false-arm keep) ,(when false-arm keep)))))))
           (bytes (make-array 37 :element-type '(unsigned-byte 8) :initial-element 0)))
      (dolist (index '(1 15 16 31 34 35 36)) (setf (aref bytes index) 255))
      (assert (equalp (miricl-threads:without-interrupts (funcall worker bytes))
                      (coerce (loop for index below 35
                                    when (case expected
                                           (:all t)
                                           (:high (= 255 (aref bytes index)))
                                           (:low (zerop (aref bytes index))))
                                      collect index)
                              'vector))))))

(let ((single (miricl-compiler:compile-native
                '(lambda (value factor)
                   (declare (optimize (debug 1) (space 2) (speed 1)))
                   (* value (the single-float factor)))))
      (double (miricl-compiler:compile-native
                '(lambda (value offset)
                   (declare (type single-float value) (type double-float offset)
                            (optimize (debug 1) (space 2) (speed 1)))
                   (+ value offset))))
      (character (miricl-compiler:compile-native
                   '(lambda (text index)
                      (declare (optimize (debug 1) (space 2) (speed 1)))
                      (char text index)))))
  (assert (eql (funcall single 3 2.0f0) 6.0f0))
  (assert (eql (funcall double 2.0f0 0.5d0) 2.5d0))
  (assert (eql (funcall character "A" 0) #\A)))

(let* ((entries (miricl-compiler:compile-native-module
                  '((defun diagnostic-character (text index)
                      (declare (optimize (speed 1) (space 2) (debug 1)))
                      (char text index))
                    (defun diagnostic-character-code (text index)
                      (declare (optimize (speed 1) (space 2) (debug 1)))
                      (char-code (diagnostic-character text index))))
                  :entry-points '(diagnostic-character-code) :inline nil))
       (function (cdr (assoc 'diagnostic-character-code entries))))
  (assert (= (funcall function "A" 0) 65)))

(let* ((entries (miricl-compiler:compile-native-module
                 '((defun diagnostic-truth (left right)
                     (eql left right))
                   (defun diagnostic-truth-branch (left right visit)
                     (declare (notinline diagnostic-truth))
                     (if (diagnostic-truth (funcall visit left) (funcall visit right))
                         (values :same :second)
                         (values :different))))
                 :entry-points '(diagnostic-truth-branch) :inline nil))
       (worker (cdr (assoc 'diagnostic-truth-branch entries)))
       (log nil))
  (flet ((visit (value) (push value log) (values value :ignored)))
    (assert (equal (multiple-value-list (funcall worker 1 2 #'visit)) '(:different)))
    (assert (equal log '(2 1)))
    (assert (equal (multiple-value-list (funcall worker nil nil #'visit)) '(:same :second)))
    (let ((large (ash 1 100)))
      (assert (equal (multiple-value-list (funcall worker large (+ large 0) #'visit))
                     '(:same :second))))))

(let* ((entries (miricl-compiler:compile-native-module
                  '((defun diagnostic-raw-entry ()
                      (declare (optimize (debug 0) (safety 1) (speed 3) (space 1)))
                      (locally (declare (notinline diagnostic-raw-leaf))
                        (+ (diagnostic-raw-leaf 1073741824) 3)))
                    (defun diagnostic-raw-leaf (argument)
                      (declare (optimize (debug 0) (safety 1)))
                      (+ argument 2)))
                  :entry-points '(diagnostic-raw-entry) :inline nil))
       (function (cdr (assoc 'diagnostic-raw-entry entries))))
  (assert (= (funcall function) (+ 1073741824 5))))

(dolist (debug '(1 2))
  (let ((tail (miricl-compiler:compile-native
                `(lambda (callee value)
                   (declare (optimize (debug ,debug)))
                   (funcall callee value)))))
    (assert (equal (multiple-value-list
                    (funcall tail (lambda (value) (values value :retained)) 42))
                   '(42 :retained)))))

;; The ordinary path can contain a loop. The exceptional path can still
;; return immediately unless debug policy requires the dispatcher.
(dolist (debug '(0 1 2))
  (let ((worker (miricl-compiler:compile-native
                  `(lambda (visit items)
                     (declare (optimize (debug ,debug)))
                     (block done
                       (let ((n 3))
                         (tagbody again
                           (when (plusp (decf n)) (go again))))
                       (funcall visit (lambda () (return-from done (values-list items))))
                       (values :normal items))))))
    (assert (equal (multiple-value-list (funcall worker #'funcall '(1 nil 3))) '(1 nil 3)))
    (assert (equal (multiple-value-list (funcall worker #'identity nil)) '(:normal nil)))))

;; The first worker forwards the whole result. The second has work to
;; do on both the ordinary edge and the matched transfer.
(dolist (wrap '(nil t))
  (let* ((body '(block done
                  (restart-case (signal "normal") (recover () :other))
                  (funcall visit (lambda () (return-from done (values-list items))))
                  (values (handler-case (values :normal 42)
                            (:no-error (value count) (values value count))))))
         (worker (miricl-compiler:compile-native
                   `(lambda (visit items) ,(if wrap (list 'list body) body)))))
    (assert (equal (multiple-value-list (funcall worker #'funcall '(1 nil 3)))
                   (if wrap '((1)) '(1 nil 3))))
    (assert (equal (funcall worker #'identity nil) (if wrap '(:normal) :normal)))))

;; The clause receives every argument and returns multiple values. The
;; signaling instruction itself never returns through the normal path.
(let ((worker (miricl-compiler:compile-native
                '(lambda (condition)
                   (handler-bind ((error (lambda (c) (invoke-restart (find-restart 'recover c) 40 nil 2))))
                     (restart-case (error condition)
                       (recover (a b c) (values (+ a c) b))))))))
  (assert (equal (multiple-value-list (funcall worker (make-condition 'simple-error))) '(42 nil))))

;; Ordinary RESTART-CASE signaling thunks forward their entire result.
;; Exercise both reduced demands with the frontend's own private form.
(let* ((form (miricl-compiler::hir-restart-expression '(signal condition) nil nil nil))
       (worker (miricl-compiler:compile-native
                 `(lambda (condition) ,(copy-tree form) (values ,form :end))))
       (condition (make-condition 'simple-condition))
       (seen nil))
  (handler-bind ((simple-condition (lambda (actual) (push actual seen))))
    (assert (equal (multiple-value-list (funcall worker condition)) '(nil :end))))
  (assert (equal seen (list condition condition))))

(values)
