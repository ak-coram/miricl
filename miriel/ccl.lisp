;;;; Lower GNU Code Conversion Language vectors to ordinary miricl HIR.
(in-package #:miriel)

;; Only library initializers install permanent entries. Code is a private
;; snapshot. A guest vector and even the binding of a name can change.
(defvar *el-native-ccl-programs* nil)

(defun el-install-ccl (name code worker)
  (push (list* name (copy-seq code) worker) *el-native-ccl-programs*))

(defun el-native-ccl-worker (code)
  (loop for entry in *el-native-ccl-programs* for words = (second entry)
        when (and (= (length code) (length words)) (every #'eql code words))
          return (cddr entry)))

(defun el-ccl-code (program)
  (let* ((id (and (el-symbol-p program) (el-ccl-index program (el-intern "ccl-program-idx"))))
         (slot (and id (< id (length *el-ccl-programs*)) (aref *el-ccl-programs* id)))
         (code (el-resolve-ccl-program (if (consp slot) (cdr slot) program))))
    (unless (vectorp code) (el-error "Invalid CCL program"))
    ;; Resolve a forward reference once for a registered program, just as
    ;; register-ccl-program takes a copy for an already resolvable one.
    (when slot (setf (cdr slot) code))
    code))

(defun el-ccl-invalid (pc reason)
  (el-error "Error in CCL program at ~Dth code: ~A" pc reason))

;; The editor supplies its charset registry. Standalone miriel has just
;; the fixed builtin IDs, in GNU's order of definition. ID 0 is an
;; identity conversion in CCL, even outside the ASCII range. A valid
;; charset with an unmapped code yields the lookup key -1.
(defvar *el-ccl-charset-decoder* nil)

(defun el-ccl-character (id code)
  (cond ((zerop id) code)
        (*el-ccl-charset-decoder* (funcall *el-ccl-charset-decoder* id code))
        ((= id 1) (if (<= 0 code 255) code -1))
        ((= id 2) (if (<= 0 code #x10ffff) code -1))
        ((= id 3) (if (<= 0 code #x3fff7f) code -1))
        ((= id 4) (if (<= 128 code 255) (+ #x3fff00 code) -1))))

(defun el-ccl-lookup (regs first second index reverse pc)
  ;; The index is part of the program. The table and its contents are
  ;; live, including a replacement installed under the same name.
  (let* ((tables (el-value (el-intern "translation-hash-table-vector")))
         (slot (and (el-vector-p tables) (<= 0 index) (< index (length tables))
                    (aref tables index)))
         (key (if reverse (el-ccl-character (svref regs first) (svref regs second))
                  (svref regs first))))
    (unless (and (consp slot) (hash-table-p (cdr slot)) key)
      (el-ccl-invalid pc "Invalid translation table or character"))
    (multiple-value-bind (value found) (el-gethash key (cdr slot))
      (when found
        (unless (if reverse (typep value '(signed-byte 32)) (el-character-p value))
          (el-ccl-invalid pc "Invalid translation table value"))
        (setf (svref regs first) (if reverse value 2)) ; charset_unicode
        (unless reverse (setf (svref regs second) value)))
      (setf (svref regs 7) (if found 1 0)))))

(defun el-ccl-store (regs index value)
  ;; CCL operations produce signed C ints, including on overflow.
  (setf (svref regs index) (- (logand #xffffffff (+ value #x80000000)) #x80000000)))

(defun el-ccl-shift (value count right pc)
  (when (minusp count) (el-ccl-invalid pc "Negative shift"))
  (cond (right (ash value (- (min 31 count))))
        ((< count 32) (ash value count))
        (t 0)))

(defun el-ccl-divisor (value pc)
  (when (zerop value) (el-ccl-invalid pc "Division by zero"))
  value)

(defun el-ccl-truth (value) (if value 1 0))

(defstruct el-ccl-stream source (index 0) more output)

(defun el-ccl-read (stream regs index pc)
  ;; A short non-final block leaves the register untouched. Final
  ;; exhaustion stores -1 before entering the program's EOF handler.
  (unless stream (el-ccl-invalid pc "Read without input"))
  (let ((source (el-ccl-stream-source stream)) (i (el-ccl-stream-index stream)))
    (cond ((< i (length source))
           (incf (el-ccl-stream-index stream))
           (setf (svref regs index) (el-string-code source i)))
          ((not (el-ccl-stream-more stream)) (setf (svref regs index) -1)))))

(defun el-ccl-write (stream value pc)
  (unless stream (el-ccl-invalid pc "Write without output"))
  (let ((output (el-ccl-stream-output stream)))
    (vector-push-extend (cond ((el-byte-string-p output) (logand value 255))
                              ((el-character-p value) value)
                              (t (el-ccl-invalid pc "Invalid output character")))
                        output)))

;; Mark all instruction starts before resolving control transfers. GNU
;; stores conditional displacements relative to the word after the opcode,
;; even when two operands follow it.
(defun el-ccl-instructions (code)
  (let* ((size (length code)) (pc 2) (starts (make-array size :initial-element nil))
         (incoming (make-array size :initial-element nil)) instructions ends)
    (loop while (< pc size)
          for word = (aref code pc) for op = (logand word 31)
          for count = (ash word -8)
          for width = (case op
                        ((0 1 4 5 6 12 14 17 18 22 24 26) 1)
                        ((2 8 15 23 25) 2)
                        ((27 28 29 30) 3)
                        (20 (when (zerop (logand word #xe0)) 1))
                        (31 (when (member (ash word -14) '(19 20)) 2)))
          do (unless (and (typep word '(signed-byte 28)) width)
               (el-ccl-invalid pc "Invalid or unsupported instruction"))
             (when (> (+ pc width) size) (el-ccl-invalid pc "Missing operand"))
             (when (and (member op '(28 30)) (not (<= 0 (aref code (+ pc 2)) 7)))
               (el-ccl-invalid pc "Invalid register"))
             (when (and (member op '(14 17)) (not (zerop count)))
               (unless (and (plusp count) (< (1+ pc) size)
                            (= op (logand (aref code (1+ pc)) 31))
                            (= (1- count) (ash (aref code (1+ pc)) -8)))
                 (el-ccl-invalid pc "Invalid register group")))
             (setf (aref starts pc) t)
             (push pc instructions)
             (incf pc width))
    ;; Every possible entry needs an exit. At exhaustion a read takes
    ;; only the EOF edge. This rejects cycles of unconditional jumps
    ;; and recursive EOF reads without limiting valid loops over input.
    (setq instructions (nreverse instructions))
    (loop for tail on instructions for i = (car tail)
          for word = (aref code i) for op = (logand word 31)
          for readp = (member op '(12 14 29 30))
          do (flet ((edge (target &optional consumes)
                      (unless (and target (<= 2 target) (< target size) (aref starts target))
                        (el-ccl-invalid i "Invalid instruction target"))
                      (unless consumes (push i (aref incoming target)))))
               (when readp (edge (aref code 1)))
               (when (member op '(4 5 6 8 12 27 28 29 30))
                 (edge (+ i 1 (ash word -8)) readp))
               (cond ((= op 22) (push i ends))
                     ((not (member op '(4 6 8 12))) (edge (second tail) readp)))))
    (loop while ends for i = (pop ends)
          when (aref starts i)
            do (setf (aref starts i) nil)
               (dolist (from (aref incoming i)) (push from ends)))
    (let ((stuck (position t starts)))
      (when stuck (el-ccl-invalid stuck "No path to end")))
    instructions))

(defun el-hir-ccl-set (regs index value)
  (el-hir-call 'el-ccl-store regs (el-hir-constant index) value))

(defun el-hir-ccl-expression (regs dest op left right self pc)
  ;; Select the operation at emission. Only the data-dependent checks
  ;; and the arithmetic itself remain in the generated worker.
  (when (member op '(3 4 12))
    (setq right (el-hir-call 'el-ccl-divisor right (el-hir-constant pc))))
  (let* ((value
           (case op
             ((0 1 2 3 4 5 6 7)
              (el-hir-call (nth op '(+ - * truncate rem logand logior logxor)) left right))
             ((8 9) (el-hir-call 'el-ccl-shift left right (el-hir-constant (= op 9))
                                 (el-hir-constant pc)))
             (10 (el-hir-call 'logior (el-hir-call 'ash left (el-hir-constant 8)) right))
             (11 (el-hir-call 'ash left (el-hir-constant -8)))
             (12 (el-hir-call 'truncate left right))
             ((16 17 18 19 20 21)
              (el-hir-call 'el-ccl-truth
                           (el-hir-call (nth (- op 16) '(< > = <= >= /=)) left right)))
             (t (el-ccl-invalid pc "Invalid or unsupported arithmetic operation"))))
         (extra (case op
                  (11 (el-hir-call 'logand left (el-hir-constant 255)))
                  (12 (el-hir-call 'rem left right)))))
    ;; For >8= and //= the low part is assigned before updating the
    ;; destination in place. This matters when that destination is r7.
    (cond ((and extra self (= dest 7)) (el-hir-ccl-set regs 7 (el-hir-constant 0)))
          (t (let ((result (el-hir-ccl-set regs dest value)))
               (if extra (el-hir-ccl-set regs 7 extra) result))))))

(defun el-hir-ccl-branch (test yes no)
  (miricl-compiler::hir-terminate :branch (list test) (list yes no)))

(defun el-hir-ccl-exit (pc done)
  (miricl-compiler::hir-terminate :jump (list (miricl-compiler::hir-multiple (el-hir-constant pc)))
                                 (list done)))

(defun el-hir-ccl-instruction (code pc next blocks done regs stream)
  (let* ((word (aref code pc)) (op (logand word 31)) (arg (ash word -8))
         (dest (logand (ash word -5) 7)) (src (logand arg 7))
         (other (logand (ash arg -3) 7)) (operation (ash arg -6))
         (target (+ pc 1 arg)) (position (el-hir-constant (1+ pc)))
         (readp (member op '(12 14 29 30))))
    (flet ((reg (index) (el-hir-call 'svref regs (el-hir-constant index)))
           (put (value) (el-hir-ccl-set regs dest value))
           (output (value)
             (el-hir-call 'el-ccl-write (if (zerop (aref code 0)) (el-hir-constant nil) stream)
                          value position))
           (operand () (aref code (1+ pc))))
      (when (or (and (<= target pc) (member op '(4 5 6 8 12 27 28 29 30)))
                (and readp (<= (aref code 1) pc)))
        (miricl-compiler::hir-emit :poll nil nil nil :control)
        (el-hir-call 'el-check-quit))
      (when readp
        (let ((value (el-hir-call 'el-ccl-read stream regs (el-hir-constant dest) position))
              (resume (miricl-compiler::hir-new-block)) (pause (miricl-compiler::hir-new-block))
              (normal (miricl-compiler::hir-new-block)))
          (el-hir-ccl-branch value resume pause)
          (setq miricl-compiler::*hir-block* pause)
          (el-hir-ccl-exit pc done)
          (setq miricl-compiler::*hir-block* resume)
          (el-hir-ccl-branch (el-hir-call 'minusp value) (aref blocks (aref code 1)) normal)
          (setq miricl-compiler::*hir-block* normal)))
      (case op
        (0 (put (reg src)))
        (1 (put (el-hir-constant arg)))
        (2 (put (el-hir-constant (operand))))
        ((6 17) (output (reg dest)))
        (8 (output (el-hir-constant (operand))))
        (20 (output (el-hir-constant arg)))
        ((15 18 23 24 25 26)
         (let* ((self (member op '(23 24))) (writep (member op '(15 18)))
                (value (el-hir-ccl-expression
                        regs (if writep 7 dest) operation (reg (if self dest src))
                        (if (oddp op) (el-hir-constant (operand)) (reg (if self src other)))
                        self next)))
           (when writep (output value))))
        ((27 28 29 30)
         (let ((right (aref code (+ pc 2))))
           (el-hir-ccl-expression regs 7 (operand) (reg dest)
                                  (if (oddp op) (el-hir-constant right) (reg right))
                                  nil next)))
        (31 (el-hir-call 'el-ccl-lookup regs (el-hir-constant src) (el-hir-constant dest)
                         (el-hir-constant (operand)) (el-hir-constant (= operation 20))
                         (el-hir-constant next))))
      (case op
        (22 (el-hir-ccl-exit pc done))
        ((4 6 8 12) (miricl-compiler::hir-terminate :jump nil (list (aref blocks target))))
        ((5 27 28 29 30)
         (el-hir-ccl-branch (el-hir-call 'zerop (reg (if (= op 5) dest 7)))
                            (aref blocks target) (aref blocks next)))
        (t (miricl-compiler::hir-terminate :jump nil (list (aref blocks next))))))))

(defun el-hir-ccl (code)
  (let* ((instructions (el-ccl-instructions code))
         (blocks (make-array (length code) :initial-element nil))
         (done (miricl-compiler::hir-new-block :multiple))
         (regs (el-hir-argument 0)) (stream (el-hir-argument 1)) (start (el-hir-argument 2)))
    ;; Select the initial or resumed instruction once. All subsequent
    ;; transfers are direct edges in the generated control-flow graph.
    (dolist (pc instructions)
      (let ((next (miricl-compiler::hir-new-block)))
        (setf (aref blocks pc) (miricl-compiler::hir-new-block))
        (el-hir-ccl-branch (el-hir-call 'eql start (el-hir-constant pc)) (aref blocks pc) next)
        (setq miricl-compiler::*hir-block* next)))
    (el-hir-call 'el-ccl-invalid start (el-hir-constant "Invalid instruction counter"))
    (el-hir-ccl-exit 2 done)
    (loop for tail on instructions for pc = (car tail)
          do (setq miricl-compiler::*hir-block* (aref blocks pc))
             (el-hir-ccl-instruction code pc (second tail) blocks done regs stream))
    (setq miricl-compiler::*hir-block* done)
    (miricl-compiler::hir-single (car (miricl-compiler::hir-block-parameters done)))))

(defun el-hir-install-ccl (name code)
  ;; A library must not bake the build VM's symbol indices into the image.
  (unless (and (el-vector-p code) (every #'integerp code))
    (el-error "Expected a resolved CCL vector for ~A in ~A" name *el-source-file*))
  (let ((words (el-ccl-code code)))
    (el-hir-call 'el-install-ccl (el-hir-constant name) (el-hir-constant words)
                 (el-hir-closure nil '(regs stream start) (lambda () (el-hir-ccl words))))))

(defun el-run-ccl (program status &optional (source nil inputp) more unibyte)
  (let ((code (el-ccl-code program)) (regs (make-array 8)) stream (pc 2))
    (unless (el-vector-p status) (el-wrong-type "vectorp" status))
    (unless (= (length status) (if inputp 9 8))
      (el-error (if inputp "Length of vector STATUS is not 9"
                    "Length of vector REGISTERS is not 8")))
    (when inputp
      (setq stream (make-el-ccl-stream
                    :source (el-check-string source) :more more
                    :output (make-array 0 :adjustable t :fill-pointer 0
                                       :element-type (if unibyte '(unsigned-byte 8)
                                                         '(unsigned-byte 32)))))
      (let ((start (aref status 8)))
        (when (and (integerp start) (< 2 start (length code))) (setq pc start))))
    (dotimes (i 8)
      (let ((value (aref status i)))
        (when (and inputp (null value)) (setf (aref status i) 0))
        (setf (svref regs i) (if (typep value '(signed-byte 32)) value 0))))
    (el-check-quit)
    (let ((worker (or (el-native-ccl-worker code)
                      (el-load-code (el-hir-payload '(regs stream start)
                                                    (lambda () (el-hir-ccl code)) nil)))))
      (setq pc (funcall worker regs stream pc)))
    (replace status regs)
    (when inputp
      (setf (aref status 8) pc)
      (el-ccl-stream-output stream))))

(def-el "ccl-execute" (ccl-program registers)
  (el-run-ccl ccl-program registers))

(def-el "ccl-execute-on-string" (ccl-program status string &optional continue unibyte-p)
  (el-run-ccl ccl-program status string continue unibyte-p))
