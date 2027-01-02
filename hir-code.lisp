;;;; Compact executable HIR shared by the interpreter and portable FASLs.
;;;; This is an internal representation, rebuilt with the runtime.
(in-package :miricl-compiler)

;; Opcode, input count bounds, integer attribute count, result present,
;; optional terminator flag. Fixed-arity variants share their operation name.
;; All operands are register numbers; variable input counts occur only on
;; calls, value groups, lists and closures. Integers use unsigned LEB128.
(defparameter *hir-code-operations*
  (coerce '((:constant 0 0 1 t) (:argument 0 0 1 t) (:rest-argument 0 0 1 t)
    (:check-arguments 0 0 2 nil) (:truth 1 1 0 t)
    (:function-reference 0 0 1 t) (:global-read 1 1 1 t)
    (:global-write 2 2 1 t) (:dynamic-bind 2 2 1 t)
    (:environment-restore 1 1 0 nil) (:values 0 nil 0 t)
    (:values-list 1 1 0 t) (:list 0 nil 0 t) (:value-ref 1 1 1 t)
    (:cell-new 1 1 0 t) (:cell-read 1 1 0 t) (:cell-write 2 2 0 t)
    (:primary 1 1 0 t) (:call 2 nil 0 t) (:capture 0 0 1 t)
    (:closure 0 nil 1 t) (:check-apply-list 1 1 0 nil)
    (:check-apply-arguments 1 1 1 nil) (:checked-argument 1 1 1 t)
    (:block-enter 1 1 1 t) (:block-environment 1 1 0 t)
    (:control-call 4 nil 1 t) (:restart-signal 2 nil 1 t)
    (:multiple-value-call 2 nil 0 t)
    (:branch 1 1 2 nil t) (:jump 0 1 1 nil t) (:return 1 1 0 nil t)
    (:block-return 2 3 1 nil t) (:throw 3 3 0 nil t) (:unreachable 0 0 0 nil t)
    (:function-reference-inline 0 0 1 t) (:function-reference-notinline 0 0 1 t)
    (:call-primary 2 nil 0 t) (:checked-jump 0 1 1 nil t)
    (:call-primary 2 2 0 t) (:call-primary 3 3 0 t)
    (:call-primary 4 4 0 t) (:call-primary 5 5 0 t)
    (:call-primary 6 6 0 t) (:copy 1 1 0 t) (:debug-step 0 0 1 nil) (:debug-resume 0 0 1 nil)
    (:call 2 nil 0 t nil :speed) (:call-primary 2 nil 0 t nil :speed)
    (:argument-present 0 0 1 t) (:keyword-present 0 0 2 t)
    (:keyword-argument 0 0 2 t) (:check-keywords 0 0 2 nil)
    (:dynamic-rest-argument 0 0 1 t) (:poll 0 0 0 nil)
    (:location 0 0 1 nil)) 'simple-vector))

(defparameter *hir-code-opcodes*
  ;; Invert the shared wire grammar once. NIL indexes ordinary operations.
  ;; Policy calls have their own variable-width encodings, even when the
  ;; default CALL-PRIMARY would use a fixed number of inputs.
  (let ((tables (make-hash-table :test 'eq)))
    (loop for shape across *hir-code-operations* for number from 0
          for fixed = (and (eq (first shape) :call-primary) (eql (second shape) (third shape)))
          for policy = (if fixed :fixed (seventh shape))
          for table = (or (gethash policy tables)
                          (setf (gethash policy tables) (make-hash-table :test (if fixed 'eql 'eq))))
          for key = (if fixed (second shape) (first shape))
          unless (gethash key table) do (setf (gethash key table) number))
    tables))

(defun hir-code-error (object reason)
  (error 'hir-code-input-error :datum object :reason reason))

(defun hir-control-shape-p (opcode mode count)
  ;; Semantic HIR always contains an operation alone. Control operands are
  ;; environment, body, normal receiver, payload, then binding records.
  (and (typep mode '(unsigned-byte 3))
       (if (eq opcode :restart-signal)
           (and (< mode 4) (>= count (if (= mode 3) 4 3)))
           (and (>= count 4)
                (case mode
                  ((0 3) (= count 4))
                  ((1 2) (evenp count))
                  ((4 5) (zerop (mod (- count 4) 3)))
                  ((6 7) (= count 6)))))))

(defun hir-control-selector (mode demand)
  ;; Bit 3 asks for a scalar at the final receiver. A discarded scalar
  ;; uses the same transport and needs no projection or value packet.
  (if demand (+ mode 8) mode))

(defun read-hir-code-instruction (code pc scratch)
  (multiple-value-bind (next native) (compiler-primitive 45 code pc scratch)
    (if native next (read-hir-code-instruction-lisp code pc scratch))))

(defun read-hir-code-instruction-lisp (code pc scratch)
  ;; Host bootstrap fallback for the shared Wasm reader. Target consumers use
  ;; the same runtime decoder, including the interpreter's execution loop.
  (declare (optimize (safety 3)))
  (unless (and (typep code 'simple-string) (typep pc '(unsigned-byte 31))
               (simple-vector-p scratch) (>= (length scratch) 6))
    (hir-code-error code "invalid HIR decoder arguments"))
  (let ((end (length code)))
    (labels ((octet ()
               (when (>= pc end) (hir-code-error pc "truncated HIR operand"))
               (let ((byte (char-code (char code pc))))
                 (incf pc) (when (> byte 255) (hir-code-error byte "HIR operand exceeds one byte")) byte))
             (word ()
               (let ((value 0))
                 (loop for shift from 0 below 35 by 7 for byte = (octet) do
                   (when (and (= shift 28) (>= byte 8)) (hir-code-error byte "HIR operand exceeds 31 bits"))
                   (setq value (logior value (ash (logand byte 127) shift)))
                   (when (< byte 128) (return-from word value)))
                 (hir-code-error pc "unterminated HIR operand"))))
      (let* ((header (octet)) (opcode (logand header 63)))
        (unless (< opcode (length *hir-code-operations*)) (hir-code-error opcode "unknown HIR opcode"))
        (let* ((spec (svref *hir-code-operations* opcode))
               (output (if (fifth spec) (1+ (word)) 0))
               (count (if (eql (second spec) (third spec)) (second spec) (word))))
          (unless (and (<= count (- end pc)) (<= count (- (length scratch) 6)))
            (hir-code-error count "truncated HIR inputs or insufficient decoder storage"))
          (unless (and (<= (second spec) count) (or (null (third spec)) (<= count (third spec))))
            (hir-code-error count "invalid HIR operand count"))
          (setf (svref scratch 0) opcode (svref scratch 1) (ash header -6)
                (svref scratch 2) output (svref scratch 3) count (svref scratch 4) 0 (svref scratch 5) 0)
          (dotimes (i count) (setf (svref scratch (+ 6 i)) (word)))
          (when (plusp (fourth spec)) (setf (svref scratch 4) (word)))
          (when (> (fourth spec) 1) (setf (svref scratch 5) (word)))
          pc)))))

(defun pack-hir-blocks (blocks)
  ;; One raw byte string avoids a FASL object record, array descriptor and
  ;; element-reference list for every tiny basic block.
  (let ((bytes (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (labels ((word (n)
               (loop (vector-push-extend (code-char (logior (logand n 127) (if (> n 127) 128 0))) bytes)
                 (setq n (ash n -7)) (when (zerop n) (return)))))
      (word (length blocks))
      (loop for block across blocks do
        (word (svref block 0)) (word (svref block 1)) (word (length (svref block 2)))
        (loop for byte across (svref block 2) do (vector-push-extend byte bytes))))
    (coerce bytes 'simple-string)))

(defun unpack-hir-blocks (bytes)
  (multiple-value-bind (blocks native) (compiler-primitive 46 bytes)
    (if native blocks (unpack-hir-blocks-lisp bytes))))

(defun unpack-hir-blocks-lisp (bytes)
  (declare (optimize (safety 3)))
  (let ((pc 0) (end (length bytes)))
    (labels ((word ()
               (let ((value 0))
                 (loop for shift from 0 below 35 by 7 do
                   (when (>= pc end) (hir-code-error bytes "truncated block table"))
                   (let ((byte (char-code (char bytes pc))))
                     (incf pc)
                     (unless (and (< byte 256) (or (< shift 28) (< byte 8)))
                       (hir-code-error byte "block table operand exceeds 31 bits"))
                     (setq value (logior value (ash (logand byte 127) shift)))
                     (when (< byte 128) (return-from word value))))
                 (hir-code-error bytes "unterminated block table operand"))))
      (let ((count (word)))
        (when (> count (floor (- end pc) 3)) (hir-code-error count "block count exceeds encoded table"))
        (let ((blocks (make-array count)))
          (dotimes (i count)
            (let ((parameter (word)) (environment (word)) (length (word)))
              (when (> length (- end pc)) (hir-code-error length "truncated block code"))
              (setf (svref blocks i) (vector parameter environment (subseq bytes pc (+ pc length))))
              (incf pc length)))
          (unless (= pc end) (hir-code-error bytes "trailing block table data"))
          blocks)))))

(defvar *hir-request-key* nil)
(defvar *location-dictionary* nil)

;; A site is data, never a form to print or evaluate. A flat, bounded vector
;; can be saved on a trace without keeping the owner, code or lexical scope.
;; The low bits are the retained DEBUG quality (zero is transient), followed by
;; guest flag, definition and role. Bit 7 distinguishes guest languages.
;; Ancestry is a short outer-to-inner sequence
;; of names. No parent pointers, symbol lookups or printer calls are needed.
(defun copy-location-entry (entry &optional transient dictionary)
  (declare (optimize (safety 3)))
  (unless (and (simple-vector-p entry) (<= 12 (length entry) 13))
    (hir-code-error entry "invalid source location record"))
  (let* ((copy (copy-seq entry)) (flags (svref copy 0))
         (start (svref copy 3)) (end (svref copy 4)) (line (svref copy 5))
         (column (svref copy 6)) (excerpt (svref copy 7)) (base (svref copy 8))
         (expansion (svref copy 11)))
    (labels ((position-p (n) (typep n '(unsigned-byte 30)))
             (text (value limit)
               (when value
                 (unless (and (typep value 'simple-string) (<= (length value) limit))
                   (hir-code-error value "invalid or oversized source location text"))
                 (if dictionary
                     (or (gethash value dictionary)
                         (let ((owned (copy-seq value))) (setf (gethash owned dictionary) owned)))
                     (copy-seq value))))
             (operators (names)
               (unless (and (simple-vector-p names) (<= 1 (length names) 12))
                 (hir-code-error names "invalid source ancestry"))
               (map 'vector (lambda (name)
                              (or (text name 128) (hir-code-error name "missing source operator")))
                    names)))
      (unless (and (or (typep flags '(integer 0 95))
                       (and (typep flags '(integer 128 223)) (logbitp 2 flags)))
                   (if transient (zerop (logand flags 3)) (plusp (logand flags 3)))
                   (or (= (length copy) 12) (not (logbitp 2 flags))
                       (and (simple-vector-p (svref copy 12))
                            (zerop (length (svref copy 12)))))
                   (or (svref copy 1) (svref copy 9))
                   (if (svref copy 1)
                       (and (position-p start) (position-p end) (<= start end)
                            (position-p line) (plusp line) (position-p column) (plusp column))
                       (not (or start end line column excerpt (svref copy 2))))
                   (if excerpt
                       (and (or (= (logand flags 3) 3)
                                (and transient (not (logbitp 2 flags))))
                            (position-p base) (<= base start)
                            (typep excerpt 'simple-string) (<= start (+ base (length excerpt))))
                       (null base)))
        (hir-code-error entry "invalid source location kind, range, excerpt or expansion"))
      (setf (svref copy 1) (text (svref copy 1) 1024)
            (svref copy 2) (if (position-p (svref copy 2)) (svref copy 2) (text (svref copy 2) 128))
            (svref copy 7) (text excerpt 240)
            (svref copy 9) (text (svref copy 9) 256)
            (svref copy 10) (text (svref copy 10) 32)
            (svref copy 11) (when expansion (operators expansion)))
      (when (and (= (length copy) 13) (not (logbitp 2 flags)))
        (setf (svref copy 12) (operators (svref copy 12))))
      copy)))

;; One immutable dictionary of source descriptions per unit. A function
;; indexes just its own subset. The low two bits of each unsigned LEB tag
;; select explicit zigzag deltas (0), an exact same-line position (1), or
;; a start residual with a line increment of one or two (2, 3). Width
;; and column are absolute. Only sites with source update the predictor.
;; Every run of 32 sites starts with an explicit position at its first source.
;; A three-byte offset to each additional run bounds random lookup without
;; charging short functions a directory. Zero denotes an unmarked site.
(defun location-description (site dictionary)
  (let* ((expansion (svref site 11))
         (inline (and (= (length site) 13) (not (logbitp 2 (svref site 0))) (svref site 12)))
         (full (or expansion inline (svref site 7) (svref site 9) (svref site 10)))
         (key (list* (svref site 0) (svref site 1) (svref site 2)
                (when full (list (svref site 7) (svref site 8) (svref site 9) (svref site 10)
                                 (coerce expansion 'list) (coerce inline 'list))))))
    (or (gethash key dictionary)
        (setf (gethash key dictionary)
              (if full
                  (vector (svref site 0) (svref site 1) (svref site 2)
                          (svref site 7) (svref site 8) (svref site 9) (svref site 10)
                          expansion inline)
                  (vector (svref site 0) (svref site 1) (svref site 2)))))))

(defun expand-location (description start end line column &optional request)
  (let* ((full (= (length description) 9))
         (last (or request (and full (svref description 8))))
         (site (make-array (if last 13 12) :initial-element nil)))
    (replace site description :end2 3)
    (when (svref description 1)
      (setf (svref site 3) start (svref site 4) end (svref site 5) line (svref site 6) column))
    (when full (replace site description :start1 7 :start2 3 :end2 8))
    (when last (setf (svref site 12) last))
    site))

(defun predict-location-start (start lines columns)
  ;; Estimate the number of characters skipped across lines. Both endpoints
  ;; must fit 30 bits for the signed residual to fit a 31-bit zigzag word.
  (let ((estimate (+ start (* 40 lines) columns)))
    (if (typep estimate '(unsigned-byte 30)) estimate start)))

(defun pack-location-map (owner entries count live dictionary)
  (declare (optimize (safety 3)))
  (let* ((dictionary (or dictionary *location-dictionary* (make-hash-table :test 'equal)))
         (ids (make-hash-table :test 'eq))
         (descriptions (make-array 4 :adjustable t :fill-pointer 0))
         (header (* 3 (ash (1- count) -5)))
         (bytes (make-array (+ header (* count 5)) :element-type 'character
                            :adjustable t :fill-pointer header))
         (start 0) (line 0) (column 0) (temporary nil))
    (labels ((word (number)
               (loop
                 (vector-push-extend (code-char (logior (logand number 127) (if (> number 127) 128 0))) bytes)
                 (setq number (ash number -7)) (when (zerop number) (return))))
             (delta (value) (word (if (minusp value) (1- (* -2 value)) (* 2 value)))))
      (dotimes (i count)
        (when (and (plusp i) (zerop (logand i 31)))
          (let ((at (* 3 (1- (ash i -5)))))
            (dotimes (b 3)
              (setf (char bytes (+ at b)) (code-char (ldb (byte 8 (* 8 b)) (length bytes))))))
          (setq start 0 line 0 column 0))
        (let* ((site (and (or (not live) (svref live i)) (aref entries i)))
               (transient (and site (zerop (logand 3 (svref site 0)))))
               (entry (and site (copy-location-entry site transient dictionary)))
               (request (and entry (= (length entry) 13) (logbitp 2 (svref entry 0)) (svref entry 12))))
          ;; Neither the source of a one-shot expression nor a guest's
          ;; current-request identity is reachable from the code or image.
          (when (or transient request)
            (unless temporary (setq temporary (make-array count :initial-element nil)))
            (setf (svref temporary i) (if transient entry request)))
          (if (or (null entry) transient)
              (word 0)
              (let* ((description (location-description entry dictionary))
                     (id (or (gethash description ids)
                             (setf (gethash description ids)
                                   (1+ (vector-push-extend description descriptions)))))
                     (source (svref entry 1))
                     (lines (and source (- (svref entry 5) line)))
                     (columns (and source (- (svref entry 6) column)))
                     (mode (cond ((or (not source) (zerop line)) 0)
                                 ((and (zerop lines) (= (- (svref entry 3) start) columns)) 1)
                                 ((<= 1 lines 2) (1+ lines))
                                 (t 0))))
                (word (+ (* 4 id) mode))
                (when source
                  (unless (= mode 1)
                    (delta (- (svref entry 3) (predict-location-start start lines columns)))
                    (when (zerop mode) (delta lines)))
                  (word (- (svref entry 4) (svref entry 3)))
                  (word (svref entry 6))
                  (setq start (svref entry 3) line (svref entry 5) column (svref entry 6)))))))
      (let ((map (vector owner (coerce bytes 'simple-string) (coerce descriptions 'simple-vector) count)))
        (when temporary (compiler-primitive 57 map temporary))
        map))))

(defun decode-location-map (map destination temporary)
  ;; NIL validates a whole stream, a vector requests all sites for HIR
  ;; reconstruction, and a one-based index decodes at most a single run.
  (declare (optimize (safety 3)))
  (let* ((bytes (svref map 1)) (descriptions (svref map 2)) (count (svref map 3))
         (single (integerp destination))
         (first (if single (logandc2 (1- destination) 31) 0))
         (header (* 3 (ash (1- count) -5)))
         (size (length bytes)) (pc header) (start 0) (line 0) (column 0))
    (block malformed
      (loop for i from first below (if single destination count) do
        (when (and (plusp i) (zerop (logand i 31)))
          (let ((at (* 3 (1- (ash i -5)))))
            (unless (< (+ at 2) size) (return-from malformed))
            (let ((a (char-code (char bytes at)))
                  (b (char-code (char bytes (1+ at))))
                  (c (char-code (char bytes (+ at 2)))))
              (when (> (logior a b c) 255) (return-from malformed))
              (let ((offset (+ a (ash b 8) (ash c 16))))
                (unless (or single (= pc offset)) (return-from malformed))
                (setq pc offset start 0 line 0 column 0)))))
        ;; The tag (field 0) selects which fields follow. Read the signed
        ;; residual (1) and signed line delta (2) when present, then the
        ;; width (3) and column (4) for every site with source.
        (let ((field 0) description source end residual lines width next)
          ;; Read one canonical unsigned 31-bit word per field. Keeping the
          ;; cursor local avoids a closure and a shared cell on every read.
          (loop
            (unless (< pc size) (return-from malformed))
            (let ((n (char-code (char bytes pc))))
              (incf pc)
              (when (>= n 128)
                (when (> n 255) (return-from malformed))
                (setq n
                      (loop with value = (- n 128) for shift from 7 to 28 by 7 do
                        (unless (< pc size) (return-from malformed))
                        (let ((b (char-code (char bytes pc))))
                          (incf pc)
                          (when (or (zerop b) (> b 255) (and (= shift 28) (>= b 8)))
                            (return-from malformed))
                          (when (< b 128) (return (logior value (ash b shift))))
                          (setq value (logior value (ash (- b 128) shift))))
                        finally (return-from malformed))))
              (cond
                ((zerop field)
                 (let ((id (ash n -2)) (mode (logand n 3)))
                   (when (> id (length descriptions)) (return-from malformed))
                   (setq description (and (plusp id) (svref descriptions (1- id)))
                         source (and description (svref description 1)))
                   (when (and (plusp mode) (or (not source) (zerop line))) (return-from malformed))
                   (unless source (return))
                   ;; Mode 1 only needs width and column. Modes 2 and 3
                   ;; imply one or two new lines, but still need a residual.
                   (setq lines (and (plusp mode) (1- mode))
                         field (if (= mode 1) 3 1))))
                ((< field 3)
                 (let ((signed (if (oddp n) (lognot (ash n -1)) (ash n -1))))
                   (if (= field 1)
                       (setq residual signed field (if lines 3 2))
                       (setq lines signed field 3))))
                ((= field 3) (setq width n field 4))
                (t (setq next n) (return)))))
          (when source
            ;; Only an omitted residual (NIL) requires an exact position.
            ;; An explicit zero still allows the predictor to fall back.
            (let ((columns (- next column)))
              (setq start (if residual (+ (predict-location-start start lines columns) residual)
                              (+ start columns)))
              (incf line lines)
              (setq end (+ start width) column next))
            (unless (and (<= 0 start end 1073741823) (<= 1 line 1073741823) (<= 1 column 1073741823)
                         (or (= (length description) 3) (not (svref description 3))
                             (<= (svref description 4) start
                                 (+ (svref description 4) (length (svref description 3))))))
              (return-from malformed)))
          (when (and (or destination temporary) (or (not single) (= i (1- destination))))
            (let ((extra (and temporary (svref temporary i))))
              ;; Only a retained guest site can carry a request token.
              ;; A complete temporary location needs an empty stream slot.
              (when (and extra
                         (not (and (simple-vector-p extra)
                                   (if description
                                       (and (logbitp 2 (svref description 0)) (zerop (length extra)))
                                       (<= 12 (length extra) 13)))))
                (return-from malformed))
              (when destination
                (let ((site (if description (expand-location description start end line column extra) extra)))
                  (if single (return-from decode-location-map site)
                      (setf (svref destination i) site))))))))
      (unless (= pc size) (return-from malformed))
      (return-from decode-location-map destination))
    (hir-code-error map "invalid packed source location")))

(defun copy-location-map (map owner &optional session pool (level 3))
  ;; Slot zero binds the local marker namespace to its owning function.
  ;; The runtime only associates temporary data with this map's identity.
  (declare (optimize (safety 3)))
  (when map
    (unless (and (simple-vector-p map) (= (length map) 4) (eql (svref map 0) owner)
                 (typep (svref map 3) '(integer 1 4096))
                 (typep (svref map 1) 'simple-string)
                 (<= (svref map 3) (length (svref map 1)) (* 23 (svref map 3)))
                 (simple-vector-p (svref map 2)) (<= (length (svref map 2)) (svref map 3)))
      (hir-code-error map "invalid source location map or owner"))
    (when (and pool (minusp (decf (car pool) (svref map 3))))
      (hir-code-error map "too many source locations in one unit"))
    ;; A pool belongs to one validation or export. The packing dictionary
    ;; may contain the input vectors themselves, so coalesce only within
    ;; this copy. Keep references to caller data in the EQ table alone.
    (let* ((dictionary (or (cadr pool) (make-hash-table :test 'equal)))
           (snapshots (and pool (or (cddr pool) (make-hash-table :test 'eq))))
           (descriptions (copy-seq (svref map 2))) (count (svref map 3))
           (copy (vector owner (copy-seq (svref map 1)) descriptions count))
           (temporary (and session (compiler-primitive 57 map nil))))
      (when (and pool (null (cdr pool))) (setf (cdr pool) (cons dictionary snapshots)))
      (dotimes (i (length descriptions))
        (let* ((description (svref descriptions i))
               (full (and (simple-vector-p description) (= (length description) 9))))
          (unless (or full (and (simple-vector-p description) (= (length description) 3)))
            (hir-code-error description "invalid source location description"))
          (let ((owned (and snapshots (gethash description snapshots))))
            ;; Reuse only the private snapshot. Each owner must still
            ;; permit the description's DEBUG level.
            (if owned
                (when (> (logand (svref owned 0) 3) level)
                  (hir-code-error description "invalid retention policy or request token"))
                (let* ((base (or (and full (svref description 4)) 0))
                       (site (copy-location-entry (expand-location description base base 1 1) nil dictionary))
                       (flags (svref site 0)))
                  (when (or (> (logand flags 3) level) (and (logbitp 2 flags) (= (length site) 13)))
                    (hir-code-error description "invalid retention policy or request token"))
                  (setq owned (location-description site dictionary))
                  (when snapshots (setf (gethash description snapshots) owned))))
            (setf (svref descriptions i) owned))))
      (when temporary
        (unless (and (simple-vector-p temporary) (= count (length temporary)))
          (hir-code-error map "source location session size mismatch"))
        (let ((next (make-array count :initial-element nil)))
          (dotimes (i count)
            (let ((extra (svref temporary i)))
              (when extra
                (setf (svref next i)
                      (if (and (simple-vector-p extra) (zerop (length extra))) extra
                          (copy-location-entry extra t dictionary))))))
          (setq temporary next)))
      (decode-location-map copy nil temporary)
      (when temporary (compiler-primitive 57 copy temporary))
      copy)))

(defun export-location-map (map owner)
  ;; DISASSEMBLE can be called reentrantly while a unit is being loaded.
  (let ((*location-dictionary* nil))
    (copy-location-map map owner)))

(defun location-entry (map index &optional session)
  (when (and map (plusp index))
    (unless (<= index (svref map 3)) (hir-code-error index "source location outside its map"))
    (decode-location-map map index (and session (compiler-primitive 57 map nil)))))

(defun unpack-location-map (map &optional session)
  (decode-location-map map (make-array (svref map 3)) (and session (compiler-primitive 57 map nil))))

;; A definition owns one location independently of its first operation.
;; Reuse the codec and interned descriptor, dropping the unused function
;; owner, cardinality and single-element descriptor vector on storage.
(defun location-anchor (entry)
  (when entry
    (let ((map (pack-location-map 0 (vector entry) 1 nil nil)))
      (cons (svref map 1) (svref (svref map 2) 0)))))

(defun copy-location-anchor (anchor)
  (declare (optimize (safety 3)))
  (when anchor
    (unless (consp anchor) (hir-code-error anchor "invalid definition source anchor"))
    (let* ((map (copy-location-map (vector 0 (car anchor) (vector (cdr anchor)) 1) 0 nil nil 1))
           (description (svref (svref map 2) 0)))
      (unless (and (logbitp 3 (svref description 0))
                   (= (char-code (char (svref map 1) 0)) 4))
        (hir-code-error anchor "expected a definition source anchor"))
      (cons (svref map 1) description))))

(defun frame-location-plist (entry)
  ;; Expose copies, including the strings. A debugger client may edit its
  ;; report without changing a suspended frame or a later listing.
  (declare (optimize (safety 3)))
  (when (consp entry)
    (setq entry (location-entry (cdr entry) (car entry) t)))
  (when entry
    (let* ((site (copy-location-entry entry (and (simple-vector-p entry) (plusp (length entry))
                                                (integerp (svref entry 0)) (zerop (logand (svref entry 0) 3)))))
           (flags (svref site 0)))
      (append
        (list :language (cond ((logbitp 7 flags) :elisp) ((logbitp 2 flags) :clojure) (t :common-lisp))
              :kind (if (logbitp 3 flags) :definition :operation)
              :role (nth (ldb (byte 3 4) flags) '(:expression :invocation :user :toplevel :helper :definition)))
        (when (svref site 1)
          (list :source (svref site 1) :start (svref site 3) :end (svref site 4)
                :line (svref site 5) :column (svref site 6)))
        (when (svref site 2) (list :revision (svref site 2)))
        (when (svref site 7) (list :excerpt (svref site 7) :excerpt-start (svref site 8)))
        (when (svref site 9) (list :name (svref site 9)))
        (when (svref site 10) (list :arity (svref site 10)))
        (when (= (length site) 13)
          (cond ((not (logbitp 2 flags))
                 (list :inline (loop for name across (svref site 12) collect (list :operator name))))
                ((and *hir-request-key* (eq *hir-request-key* (svref site 12)))
                 (list :current-source t))))
        (when (svref site 11)
          (list :expansion (loop for name across (svref site 11)
                                 collect (list :operator name :status :expanded))))))))

(defun location-anchor-plist (anchor)
  (when anchor
    (let ((copy (copy-location-anchor anchor)))
      (frame-location-plist (location-entry (vector 0 (car copy) (vector (cdr copy)) 1) 1)))))

(defun print-location-comment (site)
  (flet ((safe (text)
           (map 'string (lambda (ch)
                          (if (or (< (char-code ch) 32) (<= 127 (char-code ch) 159)) #\Space ch))
                text)))
    (when (and site (svref site 1))
      (format t "  ;; ~A:~D:~D" (safe (svref site 1)) (svref site 5) (svref site 6))
      (when (logbitp 3 (svref site 0)) (write-string "  (definition)"))
      (when (svref site 7) (format t "  ~A" (safe (svref site 7))))
      (when (svref site 11)
        (format t "  (expansion of ~{~A~^ -> ~})" (map 'list #'safe (svref site 11))))
      (when (and (= (length site) 13) (not (logbitp 2 (svref site 0))))
        (format t "  (inlined ~{~A~^ -> ~})" (map 'list #'safe (svref site 12))))
      (terpri))))

(defun native-debug-bounds (code indices entries maps)
  ;; Check the current module directory even on hosts without a native
  ;; loader. Hosts that execute modules also check the actual instructions
  ;; and closure attachments against the private copy below.
  (declare (optimize (safety 3)))
  (unless (vectorp code) (hir-code-error code "expected native listing bytes"))
  (let ((pc 0) (end (length code)) (imports 0)
        (roots (max 1 (length entries))) (exports nil))
    (labels ((invalid () (hir-code-error pc "invalid native listing section or index"))
             (byte-at ()
               (when (>= pc end) (invalid))
               (let ((b (aref code pc)))
                 (incf pc)
                 (when (characterp b) (setq b (char-code b)))
                 (unless (typep b '(unsigned-byte 8)) (invalid))
                 b))
             (word ()
               (loop with n = 0 for shift from 0 to 28 by 7 for b = (byte-at) do
                 (when (and (= shift 28) (> b 15)) (invalid))
                 (setq n (logior n (ash (logand b 127) shift)))
                 (when (< b 128) (return n))
                 finally (invalid)))
             (skip (n) (incf pc n) (when (> pc end) (invalid)))
             (entry (ordinal index)
               (let* ((id (if (zerop (length entries)) 0 (svref entries ordinal)))
                      (map (and maps (svref maps id)))
                      (owner (or (svref indices id)
                                 (and (simple-vector-p map) (= (length map) 4) (svref map 0)))))
                 (when (and owner (not (eql owner index)))
                   (hir-code-error owner "native source metadata belongs to a different exported function")))))
      (dolist (byte '(0 97 115 109 1 0 0 0)) (unless (= byte (byte-at)) (invalid)))
      (loop while (< pc (length code)) do
        (let* ((kind (byte-at)) (size (word)))
          (setq end (+ pc size))
          (when (> end (length code)) (invalid))
          (case kind
            (2 (loop repeat (word) do
                 (skip (word)) (skip (word))
                 (case (byte-at)
                   (0 (word) (incf imports))
                   (3 (skip 2))
                   (4 (skip 1) (word))
                   (otherwise (invalid)))))
            ;; NATIVE-ENTRY-SECTIONS emits either the ordinary entry
            ;; functions in order or one table populated by segment zero.
            ;; Check the actual entry, even if a forged index and map agree.
            (7 (when (or exports (zerop (word))) (invalid))
               (skip (word))
               (case (byte-at)
                 (0 (entry 0 (word))
                    (loop for i from 1 below roots do
                      (skip (word)) (unless (zerop (byte-at)) (invalid))
                      (entry i (word)))
                    (setq exports t))
                 (1 (unless (zerop (word)) (invalid)) (setq exports :table))
                 (otherwise (invalid))))
            (8 (invalid))
            (9 (when (eq exports :table)
                 (when (zerop (word)) (invalid))
                 (dolist (byte '(0 65 0 11)) (unless (= byte (byte-at)) (invalid)))
                 (when (< (word) roots) (invalid))
                 (dotimes (i roots) (entry i (word)))
                 (setq exports t)))
            (10 (let ((count (word)))
                  (unless (eq exports t) (invalid))
                  (loop repeat count do (skip (word)))
                  (unless (= end pc) (invalid))
                  (return-from native-debug-bounds (values imports (+ imports count))))))
          (setq pc end end (length code))))
      (invalid))))

(defun check-native-locations (code entries info)
  ;; The same host service checks executable markers during image restore.
  ;; No native module can execute on a host without this service.
  (let ((reason (compiler-primitive 58 code entries info)))
    (when reason (hir-code-error code reason))))

(defun copy-native-debug-info (descriptor)
  (declare (optimize (safety 3)))
  (unless (and (simple-vector-p descriptor) (= (length descriptor) 4))
    (hir-code-error descriptor "invalid native debug descriptor"))
  (let ((code (svref descriptor 0)) (indices (svref descriptor 1))
        (entries (svref descriptor 2)) (maps (svref descriptor 3)))
    (unless (and (vectorp code) (simple-vector-p indices) (<= 1 (length indices) 1048576)
                 (simple-vector-p entries) (<= (length entries) (length indices))
                 (or (null maps) (and (simple-vector-p maps) (= (length maps) (length indices)))))
      (hir-code-error descriptor "invalid native debug table sizes"))
    ;; Do not reread caller-owned code or indices after validating them.
    (setq code (copy-seq code) indices (copy-seq indices) entries (copy-seq entries))
    (loop for id across entries do
      (unless (and (typep id '(unsigned-byte 30)) (< id (length indices)))
        (hir-code-error id "native debug entry outside function table")))
    (multiple-value-bind (first end) (native-debug-bounds code indices entries maps)
      (let ((copies (and maps (make-array (length maps))))
            (pool (and maps (cons 65536 nil))) (roots nil))
        (dotimes (i (length indices))
          (let ((index (svref indices i)) (map (and maps (svref maps i))))
            (when (and index (not (and (typep index '(unsigned-byte 30)) (<= first index) (< index end))))
              (hir-code-error index "native listing index does not name a body"))
            (when map
              (unless (and (simple-vector-p map) (= (length map) 4)
                           (typep (svref map 0) '(unsigned-byte 30))
                           (<= first (svref map 0)) (< (svref map 0) end))
                (hir-code-error map "invalid native location owner or retention"))
              (setf (svref copies i)
                    (copy-location-map map (or index (svref map 0)) (not (stringp code))
                                       pool (if index 3 1))))
            (when (and copies (null map)) (setf (svref copies i) nil))))
        ;; The common factory has implicit ordinal zero. Of a bundle's
        ;; many explicit roots only keep (entry ordinal) pairs with data.
        ;; Nested ordinals are already encoded by DEBUG-CLOSE.
        (loop for id across entries for i from 0
              when (or (svref indices id) (and copies (svref copies id)))
                do (push i roots) (push id roots))
        (let ((info (vector indices copies (and roots (coerce (nreverse roots) 'simple-vector)) code)))
          (check-native-locations code entries info)
          info)))))

(defun hir-code-location-map (debug)
  (when (= (length debug) 4) (svref debug 3)))

(defun copy-hir-debug-info (info registers captures owner session pool level)
  (declare (optimize (safety 3)))
  (when (null info) (return-from copy-hir-debug-info (vector (vector) (vector) (vector))))
  (unless (and (simple-vector-p info) (<= 3 (length info) 4)
               (simple-vector-p (svref info 2))
               (simple-vector-p (svref info 0)) (zerop (mod (length (svref info 0)) 3))
               (simple-vector-p (svref info 1)) (= (length (svref info 1)) (* captures 2)))
    (hir-code-error info "invalid binding debug table"))
  (labels ((name (object kind)
             (unless (or (symbolp object) (and (= kind 2) (integerp object))
                         (and (= kind 1) (consp object) (eq (car object) 'setf)
                              (consp (cdr object)) (symbolp (second object)) (null (cddr object))))
               (hir-code-error object "invalid debug binding name"))
             (if (consp object) (list 'setf (second object)) object)))
    (let ((bindings (copy-seq (svref info 0))) (closed (copy-seq (svref info 1))))
      (loop for i from 0 below (length bindings) by 3 do
        (unless (and (typep (svref bindings i) '(unsigned-byte 31)) (< (svref bindings i) registers)
                     (member (svref bindings (+ i 2)) '(0 1 2 3)))
          (hir-code-error bindings "invalid debug cell register or namespace"))
        (setf (svref bindings (1+ i)) (name (svref bindings (1+ i)) (mod (svref bindings (+ i 2)) 2))))
      (loop for i from 0 below (length closed) by 2 do
        (unless (member (svref closed (1+ i)) '(0 1 2)) (hir-code-error closed "invalid capture debug namespace"))
        (setf (svref closed i) (name (svref closed i) (svref closed (1+ i)))))
      (let ((sites (copy-hir-debug-sites (svref info 2) registers captures))
            (map (copy-location-map (hir-code-location-map info) owner session pool level)))
        (if map (vector bindings closed sites map) (vector bindings closed sites))))))

(defun copy-hir-debug-type (type)
  ;; Copy executable type syntax; MEMBER/EQL and opaque DEFTYPE arguments
  ;; remain literal data. Their object identities are part of type semantics.
  ;; Atomic specifiers are already accepted unchanged by the structural
  ;; validator; most debug bindings carry T and need no graph worklist.
  (unless (or (consp type) (eq type 'satisfies)) (return-from copy-hir-debug-type type))
  (compiler-type-specifier type)
  (copy-hir-debug-type-checked type))

(defun copy-hir-debug-type-checked (type)
  ;; Source validation or the public wrapper has already accepted this type.
  ;; Snapshot executable syntax without copying EQL/MEMBER literal objects.
  (unless (consp type) (return-from copy-hir-debug-type-checked type))
  (let ((root (list type)) (work nil) (copies (make-hash-table :test 'eq)))
    (push root work)
    (loop while work do
      (let* ((place (pop work)) (source (car place)))
        (when (consp source)
          (multiple-value-bind (previous found) (gethash source copies)
            (if found (setf (car place) previous)
              (let ((copy (copy-list source)))
                (setf (car place) copy (gethash source copies) copy)
                (case (car source)
              ((and or values not cons complex)
               (loop for tail on (cdr copy) do (push tail work)))
              (function (when (cddr copy) (push (cddr copy) work)))
              ((array simple-array vector)
               (when (cdr copy) (push (cdr copy) work))
               (when (and (cddr copy) (consp (third copy)))
                 (setf (third copy) (copy-list (third copy)))))
              (integer
               (loop for tail on (cdr copy) do
                 (when (consp (car tail)) (setf (car tail) (copy-list (car tail)))))))))))))
    (car root)))

(defun copy-hir-debug-sites (sites registers captures)
  (declare (optimize (safety 3)))
  ;; Preserve shared scopes inside one function's private copy. A repeated
  ;; reference uses the checked snapshot. No caller-owned vector or register
  ;; bound carries over to another function, export or load.
  (let* ((previous nil) (scope nil)
         (copy (map 'vector (lambda (site)
    (unless (and (simple-vector-p site) (= (length site) 7)
                 (typep (svref site 0) '(integer 0 2)) (symbolp (svref site 1))
                 (typep (svref site 2) '(unsigned-byte 31)) (<= (svref site 2) registers)
                 (typep (svref site 3) '(unsigned-byte 31)) (<= (svref site 3) (length sites))
                 (typep (svref site 5) '(unsigned-byte 31)) (< (svref site 5) (length sites))
                 (simple-vector-p (svref site 4)) (zerop (mod (length (svref site 4)) 4)))
      (hir-code-error site "invalid debug site"))
    (unless (eq previous (svref site 4))
      (setq previous (svref site 4) scope (copy-seq previous))
      (loop for i from 0 below (length scope) by 4 do
        (let ((kind (svref scope i)) (index (svref scope (1+ i))) (name (svref scope (+ i 2))))
          (unless (and (typep kind '(integer 0 10)) (typep index '(unsigned-byte 31))
                       (or (>= kind 9) (if (member kind '(1 3 6 8)) (< index captures) (< index registers)))
                       (case kind
                         ((0 1 4 5 6 9 10) (symbolp name))
                         ((2 3) (or (symbolp name) (and (consp name) (eq (car name) 'setf)
                                    (consp (cdr name)) (symbolp (second name)) (null (cddr name)))))
                         ((7 8) (or (symbolp name) (integerp name)))))
            (hir-code-error scope "invalid debug scope"))
          (when (member kind '(0 1 4 9)) (compiler-variable-name name "HIR debug variable"))
          (when (and (member kind '(2 3)) (consp name))
            (setf (svref scope (+ i 2)) (list 'setf (second name))))
          (cond ((= kind 10)
                 (unless (functionp (svref scope (+ i 3))) (hir-code-error scope "invalid lexical macro expander")))
                ((< kind 9) (setf (svref scope (+ i 3)) (copy-hir-debug-type (svref scope (+ i 3)))))))))
    (vector (svref site 0) (svref site 1) (svref site 2) (svref site 3) scope (svref site 5) (svref site 6))) sites)))
    (loop for site across copy do
      (let ((parent (svref site 3)) (depth (svref site 5)))
        (unless (if (zerop parent) (zerop depth)
                    (= depth (1+ (svref (svref copy (1- parent)) 5))))
          (hir-code-error site "invalid or circular debug ancestry"))))
    copy))

(defun copy-hir-parameters (parameters)
  (declare (optimize (safety 3)))
  (let ((seen (make-hash-table :test 'eq)) (result nil))
    (loop while parameters do
      (unless (consp parameters) (hir-code-error parameters "dotted parameter metadata"))
      (when (gethash parameters seen) (hir-code-error parameters "circular parameter metadata"))
      (setf (gethash parameters seen) t)
      (let ((parameter (pop parameters)))
        (cond ((symbolp parameter) (push parameter result))
              ((and (consp parameter) (null (cdr parameter))
                    (consp (first parameter)) (symbolp (first (first parameter)))
                    (consp (cdr (first parameter))) (symbolp (second (first parameter)))
                    (null (cddr (first parameter))))
               (push (list (list (first (first parameter)) (second (first parameter)))) result))
              (t (hir-code-error parameter "expected a parameter name or explicit keyword parameter")))))
    (nreverse result)))

(defun copy-hir-keyword-check (descriptor)
  ;; This literal is executable metadata, unlike ordinary quoted literals.
  ;; Validate its entire spine before retaining a private copy.
  (declare (optimize (safety 3)))
  (unless (and (consp descriptor) (consp (cdr descriptor)) (null (cddr descriptor))
               (member (second descriptor) '(nil t)))
    (hir-code-error descriptor "invalid keyword check descriptor"))
  (let ((seen (make-hash-table :test 'eq)) (keys (first descriptor)) (copy nil))
    (loop while keys do
      (unless (consp keys) (hir-code-error keys "dotted allowed keyword list"))
      (when (gethash keys seen) (hir-code-error keys "circular allowed keyword list"))
      (setf (gethash keys seen) t)
      (unless (symbolp (car keys)) (hir-code-error (car keys) "expected keyword name symbol"))
      (push (pop keys) copy))
    (list (nreverse copy) (second descriptor))))

(define-condition hir-code-input-error (program-error)
  ((datum :initarg :datum :reader hir-code-error-datum)
   (reason :initarg :reason :reader hir-code-error-reason))
  (:report (lambda (condition stream)
    ;; Do not invoke user printers or dump an entire corrupt code string.
    (format stream "Invalid executable HIR: ~A." (hir-code-error-reason condition))
    (when miricl-debugger:*diagnostic-values*
      (let ((datum (hir-code-error-datum condition)))
        (format stream " Input: ~A"
          (cond ((integerp datum) (if (< (integer-length datum) 64) datum "<large integer>"))
                ((stringp datum) (subseq datum 0 (min 80 (length datum))))
                ((simple-vector-p datum) "<vector>")
                ((null datum) "NIL") (t "<object>"))))))))

(defun validate-hir-code (payload)
  ;; Never retain caller-owned executable containers. Literal objects are
  ;; intentionally shared, just as quoted objects in ordinary compiled code.
  ;; Register values remain checked at representation-sensitive VM operations;
  ;; a forged instruction cannot turn an arbitrary Lisp value into a context.
  (declare (optimize (safety 3)))
  (unless (and (simple-vector-p payload) (= (length payload) 2)
               (simple-vector-p (svref payload 0)) (simple-vector-p (svref payload 1))
               (plusp (length (svref payload 1))))
    (hir-code-error payload "expected literal and function vectors"))
  (let* ((literals (copy-seq (svref payload 0))) (functions (svref payload 1))
         (copy (make-array (length functions))) (pool (cons 65536 nil)))
    (unless (and (simple-vector-p (svref functions 0)) (= (length (svref functions 0)) 10)
                 (eql (svref (svref functions 0) 4) 0))
      (hir-code-error payload "root function must have no captures"))
    (dotimes (fi (length functions))
      (let ((function (svref functions fi)))
        ;; name, register count, entry environment, entry block, capture count,
        ;; blocks, source lambda, declared types. Blocks contain a parameter+1,
        ;; environment+1 and byte string. Types never authorize unchecked VM use.
        (unless (and (simple-vector-p function) (= (length function) 10)
                     (every (lambda (n) (typep n '(unsigned-byte 31))) (subseq function 1 5))
                     (plusp (svref function 1))
                     (< (svref function 2) (svref function 1))
                     (typep (svref function 5) 'simple-string)
                     (simple-vector-p (svref function 7)) (evenp (length (svref function 7)))
                     (typep (svref function 9) '(unsigned-byte 8)))
          (hir-code-error function "invalid function descriptor"))
        (let* ((registers (svref function 1)) (blocks (unpack-hir-blocks (svref function 5)))
               (debug (copy-hir-debug-info (svref function 6) registers (svref function 4) fi t
                                           pool (logand 3 (svref function 9))))
               (locations (hir-code-location-map debug))
               (exposed nil) (bytes 0) (max-inputs 0) (targets nil) (single-calls 0))
          (unless (< (svref function 3) (length blocks)) (hir-code-error function "entry block out of range"))
          (loop for i from 0 below (length (svref function 7)) by 2 do
            (let ((register (svref (svref function 7) i)))
              (unless (and (integerp register)
                           (< (if (minusp register) (lognot register) register) registers))
                (hir-code-error register "type annotation register out of range"))
              (when (and (minusp register) (not (eq (svref (svref function 7) (1+ i)) 'fixnum)))
                (hir-code-error register "invalid declared snapshot hint"))))
          (dotimes (bi (length blocks))
            (let ((block (svref blocks bi)))
              (unless (and (simple-vector-p block) (= (length block) 3)
                           (typep (svref block 0) '(unsigned-byte 31)) (<= (svref block 0) registers)
                           (typep (svref block 1) '(unsigned-byte 31)) (<= (svref block 1) registers)
                           (typep (svref block 2) 'simple-string))
                (hir-code-error block "invalid block descriptor"))
              (when (zerop (svref block 1)) (setq exposed t))
              (incf bytes (length (svref block 2)))))
          (when (> registers (+ bytes (length blocks) 1))
            (hir-code-error registers "register count exceeds encoded program"))
          ;; The wire has no capture flags. A retained local token (e.g.
          ;; DEBUG 2) needs no landing restore. Only track exposure when
          ;; some block omits its environment, including debugger exits.
          (when exposed
            (setq exposed (make-array registers :initial-element nil))
            (loop with previous for site across (svref debug 2) for scope = (svref site 4)
                  unless (eq previous scope) do
              (setq previous scope)
              (loop for i from 0 below (length scope) by 4 do
                (when (member (svref scope i) '(5 7))
                  (setf (svref exposed (svref scope (1+ i))) t)))))
          (dotimes (bi (length blocks))
            (let* ((code (svref (svref blocks bi) 2)) (pc 0) (end (length code)) (terminated nil)
                   (scratch (make-array (+ 6 (length code)) :initial-element 0)))
              (labels ((bounded (n limit reason)
                         (unless (< n limit) (hir-code-error n reason)) n))
                (loop while (< pc end) do
                  (when terminated (hir-code-error code "instructions after terminator"))
                  (setq pc (read-hir-code-instruction code pc scratch))
                  (let* ((opcode (svref scratch 0)) (spec (svref *hir-code-operations* opcode))
                         (output (svref scratch 2)) (count (svref scratch 3)))
                    (unless (and (<= (second spec) count)
                                 (or (null (third spec)) (<= count (third spec)))
                                 (<= output registers) (eq (not (zerop output)) (not (null (fifth spec)))))
                      (hir-code-error code "invalid operand count or destination"))
                    (setq max-inputs (max max-inputs count))
                    (when (eq (first spec) :call-primary) (incf single-calls))
                    ;; A count is bounded by bytes remaining before looping.
                    (dotimes (i count)
                      (let ((input (bounded (svref scratch (+ i 6)) registers "register out of range")))
                        ;; A closure or any other escape can return through
                        ;; the token. Only direct local uses are exempt.
                        (when (and exposed (not (eq (first spec) :block-environment))
                                   (not (and (eq (first spec) :block-return)
                                             (= i 1) (plusp (svref scratch 4)))))
                          (setf (svref exposed input) t))))
                    (let ((a (when (plusp (fourth spec)) (svref scratch 4)))
                          (b (when (> (fourth spec) 1) (svref scratch 5))))
                      (case (first spec)
                        ((:constant :function-reference :function-reference-inline :function-reference-notinline
                          :global-read :global-write :dynamic-bind)
                         (bounded a (length literals) "literal out of range")
                         (when (member (first spec) '(:global-read :global-write :dynamic-bind))
                           (unless (symbolp (svref literals a)) (hir-code-error a "expected symbol literal"))))
                        (:location
                         (unless (and locations (<= a (svref locations 3)))
                           (hir-code-error a "source location outside its map")))
                        ((:debug-step :debug-resume)
                         (unless (<= a (length (svref debug 2)))
                           (hir-code-error a "debug site out of range")))
                        (:capture (bounded a (svref function 4) "capture out of range"))
                        (:closure
                         (bounded a (length functions) "function out of range")
                         (let ((child (svref functions a)))
                           (unless (and (simple-vector-p child) (= (length child) 10)
                                        (eql count (svref child 4)))
                             (hir-code-error child "closure capture count mismatch"))))
                        ((:branch :jump :checked-jump :block-enter)
                         (bounded a (length blocks) "block out of range")
                         (when b (bounded b (length blocks) "block out of range"))
                         (when (= opcode 24) (push (1- output) targets) (push a targets)))
                        (:block-return
                         (when (plusp a)
                           (bounded (1- a) (length blocks) "block out of range")
                           (unless (= count 3)
                             (hir-code-error :block-return "local block return requires a multiple-value group"))))
                        (:check-arguments
                         (unless (or (zerop b) (> b a)) (hir-code-error a "invalid argument limits")))
                        ((:keyword-present :keyword-argument)
                         (bounded b (length literals) "keyword literal out of range")
                         (unless (symbolp (svref literals b)) (hir-code-error b "expected keyword name symbol")))
                        (:check-keywords
                         (bounded b (length literals) "keyword descriptor out of range")
                         (setf (svref literals b) (copy-hir-keyword-check (svref literals b))))
                        ((:control-call :restart-signal)
                         (unless (and (< a 16) (hir-control-shape-p (first spec) (logand a 7) count))
                           (hir-code-error a "invalid control operation or operands"))
                         (when (>= a 8) (incf single-calls))))
                      (when (sixth spec) (setq terminated t)))))
                (unless terminated (hir-code-error code "block has no terminator")))))
          ;; A use may precede the entry in packed block order.
          (when exposed
            (loop for (landing token) on targets by #'cddr do
              (when (and (svref exposed token) (zerop (svref (svref blocks landing) 1)))
                (hir-code-error :block-enter "captured landing requires a dynamic environment"))))
          (setf (svref copy fi) (vector (svref function 0) registers (svref function 2)
            (svref function 3) (svref function 4) blocks
            debug
            max-inputs (coerce (nreverse targets) 'simple-vector) (copy-seq (svref function 7))
            (copy-hir-parameters (svref function 8)) single-calls
            (logand 3 (svref function 9)) (ash (svref function 9) -2))))))
    (vector literals copy)))

(defun validate-hir-function-recipe (recipe &optional header-p)
  (declare (optimize (safety 3)))
  (unless (and (simple-vector-p recipe) (plusp (length recipe))
               (member (svref recipe 0) '(0 1)))
    (hir-code-error recipe "invalid function recipe"))
  (let ((kind (svref recipe 0)))
    (if header-p
        (progn
          (unless (and (= (length recipe) 2)
                       (if (zerop kind) (typep (svref recipe 1) '(unsigned-byte 31))
                           (typep (svref recipe 1) '(integer 0 2))))
            (hir-code-error recipe "invalid function recipe header"))
          (copy-seq recipe))
        (if (zerop kind)
            (progn
              (unless (and (= (length recipe) 5)
                           (typep (svref recipe 2) '(unsigned-byte 31))
                           (simple-vector-p (svref recipe 3))
                           (or (null (svref recipe 4)) (stringp (svref recipe 4))))
                (hir-code-error recipe "invalid HIR function recipe"))
              (let* ((payload (validate-hir-code (svref recipe 1)))
                     (functions (svref payload 1)) (index (svref recipe 2))
                     (captures (svref recipe 3)))
                (unless (and (< index (length functions))
                             (= (length captures) (svref (svref functions index) 4)))
                  (hir-code-error recipe "invalid function index or capture count"))
                (vector 0 payload index (copy-seq captures) (svref recipe 4))))
            (progn
              (unless (and (= (length recipe) 4)
                           (typep (svref recipe 2) '(integer 0 2))
                           (or (null (svref recipe 3)) (stringp (svref recipe 3))))
                (hir-code-error recipe "invalid constant function recipe"))
              (copy-seq recipe))))))

(defun load-hir-code (payload)
  "Validate a payload produced by EMIT-HIR-CODE and return a callable function."
  ;; The primitive also validates direct calls, before creating a callable.
  (miricl::%%hir-function payload))

(defun copy-hir-code (payload)
  ;; Export a fresh wire representation, never the VM's executable containers.
  (declare (optimize (safety 3)))
  (let* ((literals (copy-seq (svref payload 0))) (functions (svref payload 1))
         (copy (make-array (length functions))) (pool (cons 65536 nil)))
    (dotimes (owner (length functions))
      (let* ((function (svref functions owner))
             (scratch (make-array (+ 6 (svref function 7)) :initial-element 0))
             (debug (copy-hir-debug-info (svref function 6) (svref function 1) (svref function 4) owner nil
                                         pool (svref function 12)))
             (map (hir-code-location-map debug))
             (strip (and map (zerop (length (svref map 2)))))
             (blocks (if strip (copy-seq (svref function 5)) (svref function 5))))
        ;; A session-only function needs neither a map nor its markers in a
        ;; library. Branch targets name blocks, so byte deletion is local.
        ;; In a mixed map the empty entries still delimit unmarked regions.
        (dotimes (bi (length blocks))
          (let* ((block (svref blocks bi)) (code (svref block 2)) (pc 0)
                 (plain (when strip (make-string (length code)))) (used 0))
            (loop while (< pc (length code)) do
              (let ((start pc))
                (setq pc (read-hir-code-instruction code pc scratch))
                (let ((op (first (svref *hir-code-operations* (svref scratch 0)))))
                  ;; Ordinary literals keep identity, executable keyword
                  ;; metadata is copied before it leaves the VM.
                  (when (eq op :check-keywords)
                    (setf (svref literals (svref scratch 5))
                          (copy-hir-keyword-check (svref literals (svref scratch 5)))))
                  (when (and strip (not (eq op :location)))
                    (replace plain code :start1 used :start2 start :end2 pc)
                    (incf used (- pc start))))))
            (when strip
              (setf (svref blocks bi)
                    (vector (svref block 0) (svref block 1) (subseq plain 0 used))))))
        (setf (svref copy owner)
              (vector (svref function 0) (svref function 1) (svref function 2) (svref function 3)
                (svref function 4) (pack-hir-blocks blocks) (if strip (subseq debug 0 3) debug)
                (copy-seq (svref function 9)) (copy-hir-parameters (svref function 10))
                (+ (svref function 12) (* 4 (svref function 13)))))))
    (vector literals copy)))

(defun export-hir-code (payload)
  ;; A callback while compiling or loading a file can request a mutable
  ;; copy. Keep its descriptors separate from the private unit dictionary.
  (let ((*location-dictionary* nil))
    (copy-hir-code payload)))

(defun strip-transient-locations (wire)
  (copy-hir-code (validate-hir-code wire)))

(defun disassemble-hir-code (payload &optional (index 0))
  "Print executable HIR without requiring the compiler or retained source."
  (declare (optimize (safety 3)))
  (let* ((payload (validate-hir-code payload)) (functions (svref payload 1)))
    (unless (and (typep index '(unsigned-byte 31)) (< index (length functions)))
      (hir-code-error index "disassembly function out of range"))
    (let* ((function (svref functions index)) (literals (svref payload 0)) (blocks (svref function 5))
           (locations (hir-code-location-map (svref function 6)))
           (names (make-array (svref function 1) :initial-element nil))
           (types (make-array (svref function 1) :initial-element t))
           (bindings (svref (svref function 6) 0)) (captures (svref (svref function 6) 1))
           (scratch (make-array (+ 6 (svref function 7)) :initial-element 0))
           (*print-readably* nil) (*print-circle* t) (*print-level* 4) (*print-length* 8))
      (loop for i from 0 below (length bindings) by 3 do
        (setf (svref names (svref bindings i)) (svref bindings (1+ i))))
      (loop for i from 0 below (length (svref function 9)) by 2
            for register = (svref (svref function 9) i)
            unless (minusp register)
              do (setf (svref types register) (svref (svref function 9) (1+ i))))
      (labels ((register (id)
                 (if (svref names id) (format nil "%~D[~S]" id (svref names id)) (format nil "%~D" id)))
               (literal (id) (svref literals id)))
        (format t "~&; HIR function ~S (#~D), ~D registers, entry B~D~%"
          (or (svref function 0) 'lambda) index (length names) (svref function 3))
        (format t "; Packed HIR code: ~D bytes (literals and lexical environment excluded).~%"
          (loop for block across blocks sum (length (svref block 2))))
        (loop for i from 0 below (length captures) by 2 do
          (format t "; Capture ~D: ~S~%" (floor i 2) (svref captures i)))
        (dotimes (bi (length blocks))
          (let* ((block (svref blocks bi)) (code (svref block 2)) (pc 0))
            (format t "~&B~D" bi)
            (when (plusp (svref block 0)) (format t " (~A)" (register (1- (svref block 0)))))
            (format t ":~%")
            (loop while (< pc (length code)) do
              (setq pc (read-hir-code-instruction code pc scratch))
              (let* ((opcode (svref scratch 0)) (spec (svref *hir-code-operations* opcode))
                     (operation (first spec)) (output (svref scratch 2)) (count (svref scratch 3))
                     (a (svref scratch 4)) (b (svref scratch 5))
                     (inputs (loop for i below count collect (svref scratch (+ i 6)))))
                (when (and (eq operation :cell-read) (svref names (first inputs)))
                  (setf (svref names (1- output)) (svref names (first inputs))))
                (when (and (eq operation :capture) (< (* a 2) (length captures)))
                  (setf (svref names (1- output)) (svref captures (* a 2))))
                (if (eq operation :location)
                    (print-location-comment (location-entry locations a))
                    (progn
                      (write-string "  ")
                      (when (plusp output) (format t "~A <- " (register (1- output))))
                      (case operation
                        (:branch (format t "if ~A then B~D else B~D" (register (first inputs)) a b))
                        ((:jump :checked-jump) (format t "jump B~D~{ ~A~}" a (mapcar #'register inputs)))
                        (:constant (format t "constant ~S" (literal a)))
                        ((:function-reference :function-reference-inline :function-reference-notinline)
                         (format t "function ~S" (literal a)))
                        ((:global-read :global-write :dynamic-bind)
                         (format t "~A ~S~{ ~A~}" (string-downcase (symbol-name operation)) (literal a)
                           (mapcar #'register inputs)))
                        ((:keyword-present :keyword-argument)
                         (format t "~A from ~D key ~S" (string-downcase (symbol-name operation)) a (literal b)))
                        (:check-keywords
                         (format t "check-keywords from ~D ~S" a (literal b)))
                        (:closure (format t "closure F~D~{ ~A~}" a (mapcar #'register inputs)))
                        (:capture (format t "capture ~D~@[ [~S]~]" a
                          (and (< (* a 2) (length captures)) (svref captures (* a 2)))))
                        (otherwise
                         (format t "~A~{ ~A~}" (string-downcase (symbol-name operation)) (mapcar #'register inputs))
                         (when (plusp (fourth spec)) (format t " (~D~@[, ~D~])" a (when (> (fourth spec) 1) b)))))
                      (when (and (plusp output) (not (eq (svref types (1- output)) t)))
                        (format t " : ~S" (svref types (1- output))))
                      (terpri)))))))
        nil))))
