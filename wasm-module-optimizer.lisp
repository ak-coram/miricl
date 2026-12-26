;;;; Host-only core-module adapter for the native bytecode optimization passes.
;;;; Preserve public function identities when rewriting code and names.
(in-package :miricl-compiler)

(define-condition unsupported-wasm-optimization (error) ())
(defun unsupported-wasm-optimization () (error 'unsupported-wasm-optimization))

(defstruct (wasm-input (:constructor wasm-input (bytes &optional (position 0)))) bytes position)
(defun module-byte (input)
  (prog1 (aref (wasm-input-bytes input) (wasm-input-position input))
    (incf (wasm-input-position input))))
(defun module-uleb (input)
  (multiple-value-bind (value position)
      (native-read-uleb (wasm-input-bytes input) (wasm-input-position input))
    (setf (wasm-input-position input) position) value))
(defun module-sleb (input)
  (multiple-value-bind (value position)
      (native-read-sleb (wasm-input-bytes input) (wasm-input-position input))
    (setf (wasm-input-position input) position) value))
(defun module-span (input count)
  (let ((start (wasm-input-position input)))
    (incf (wasm-input-position input) count)
    (subseq (wasm-input-bytes input) start (wasm-input-position input))))
(defun module-name (input) (module-span input (module-uleb input)))
(defun module-value-type (input)
  ;; Preserve the exact signed heap-type encoding, including typed GC refs.
  (let ((start (wasm-input-position input)) (code (module-byte input)))
    (cond ((member code '(#x63 #x64)) (module-uleb input))
          ((not (member code '(#x7f #x7e #x7d #x7c #x7b #x70 #x6f #x6e #x6d #x6c #x6b #x6a #x69 #x68 #x67 #x66 #x78 #x77)))
           (unsupported-wasm-optimization)))
    (coerce (subseq (wasm-input-bytes input) start (wasm-input-position input)) 'list)))
(defun module-type-vector (input)
  (loop repeat (module-uleb input) collect (module-value-type input)))

(defun module-function-type (parameters results)
  ;; Preserve the encoded types for linking and cache their arities for each
  ;; call and indexed block. A short body can reference a long signature often.
  (vector #x60 parameters results 0 (length parameters) (length results)))

(defun module-types (bytes &key struct-fields)
  ;; Records: composite kind, parameter types, result types, struct field
  ;; count, then struct storage types or the two cached function arities.
  ;; Recursive groups are flattened only in this metadata, never in the module.
  (let ((input (wasm-input bytes)) (types nil))
    (labels ((field ()
               (prog1 (module-value-type input)
                 (module-byte input)))
             (subtype ()
               (let ((kind (module-byte input)))
                 (when (member kind '(#x4f #x50))
                   (dotimes (i (module-uleb input)) (module-uleb input))
                   (setq kind (module-byte input)))
                 (push (case kind
                         (#x60 (module-function-type (module-type-vector input) (module-type-vector input)))
                         (#x5f (let* ((count (module-uleb input))
                                      (fields (when struct-fields (make-array count))))
                                  (dotimes (i count)
                                    (let ((type (field)))
                                      (when fields (setf (aref fields i) type))))
                                  (vector kind nil nil count fields)))
                         (#x5e (field) (vector kind nil nil 0))
                         (#x5d (module-uleb input) (vector kind nil nil 0))
                         (otherwise (unsupported-wasm-optimization))) types))))
      (dotimes (i (module-uleb input))
        (if (= (aref bytes (wasm-input-position input)) #x4e)
            (progn (module-byte input) (dotimes (j (module-uleb input)) (subtype)))
            (subtype))))
    (coerce (nreverse types) 'vector)))

(defun module-import-functions (bytes)
  (let ((input (wasm-input bytes)) (functions nil) (markers nil) (index 0))
    (labels ((limits ()
               (let ((flags (module-uleb input)))
                 (module-uleb input) (when (logbitp 0 flags) (module-uleb input)))))
      (dotimes (i (module-uleb input))
        (let ((module (module-name input)) (field (module-name input)))
          (case (module-byte input)
            (0 (when (and (equalp module #(109))
                          (member (map 'string #'code-char field) '("site" "debug-close") :test #'equal))
                 ;; The emitter uses one import per name. Keep the inner
                 ;; search bounded on arbitrary host modules with aliases.
                 (when (cdr markers) (unsupported-wasm-optimization))
                 (push index markers))
               (incf index)
               (push (module-uleb input) functions))
            (1 (module-value-type input) (limits))
            (2 (limits))
            (3 (module-value-type input) (module-byte input))
            (4 (module-byte input) (module-uleb input))
            (otherwise (unsupported-wasm-optimization))))))
    (values (nreverse functions) markers)))

(defun module-small-f64-integer (bytes)
  ;; Inspect IEEE bits without host float arithmetic (notably signaling NaNs).
  ;; Signed i32 integers convert exactly to f64 and have a shorter encoding.
  (let* ((bits (loop for byte across bytes for shift from 0 by 8 sum (ash byte shift)))
         (exponent (- (ldb (byte 11 52) bits) 1023)))
    (cond ((zerop bits) 0)
          ((and (<= 0 exponent 31)
                (zerop (ldb (byte (- 52 exponent) 0) bits)))
           (let ((value (ash (logior (ldb (byte 52 0) bits) (ash 1 52)) (- exponent 52))))
             (when (logbitp 63 bits) (setq value (- value)))
             (and (typep value '(signed-byte 32)) value))))))

(defun module-numeric-arity (code)
  (if (or (= code #x45) (= code #x50)
          (<= #x67 code #x69) (<= #x79 code #x7b)
          (<= #x8b code #x91) (<= #x99 code #x9f)
          (>= code #xa7)) 1 2))

(defun module-numeric-input (code)
  ;; Both inputs of a binary scalar instruction have the same type.
  ;; Conversions and reinterpretations are classified by source type.
  (cond ((or (<= #x45 code #x4f) (<= #x67 code #x78)
             (member code '(#xac #xad #xb2 #xb3 #xb7 #xb8 #xbe #xc0 #xc1))) '(#x7f))
        ((or (<= #x50 code #x5a) (<= #x79 code #x8a)
             (member code '(#xa7 #xb4 #xb5 #xb9 #xba #xbf #xc2 #xc3 #xc4))) '(#x7e))
        ((or (<= #x5b code #x60) (<= #x8b code #x98)
             (member code '(#xa8 #xa9 #xae #xaf #xbb #xbc))) '(#x7d))
        ((or (<= #x61 code #x66) (<= #x99 code #xa6)
             (member code '(#xaa #xab #xb0 #xb1 #xb6 #xbd))) '(#x7c))
        (t (unsupported-wasm-optimization))))

(defun module-read-body (bytes signature types functions effects
                        &optional observe-function observe-instruction observe-label (collect-locals-p t))
  (let* ((input (wasm-input bytes)) (parameters (aref signature 1))
         (locals nil) (local-count 0) (ops nil))
    (dotimes (i (module-uleb input))
      (let* ((count (module-uleb input)) (type (module-value-type input)))
        (incf local-count count)
        (when (and effects collect-locals-p) (dotimes (j count) (push type locals)))))
    (labels ((u () (module-uleb input))
             (memarg ()
               (let ((alignment (u)))
                 (when (logbitp 6 alignment) (u))
                 (unless (< alignment 128) (unsupported-wasm-optimization))
                 (u)))
             (label-depth ()
               (let* ((start (wasm-input-position input)) (depth (u)))
                 (when observe-label
                   (funcall observe-label depth start (wasm-input-position input)))
                 depth))
             (skip (count) (dotimes (i count) (u)))
             (block-type ()
               (let ((start (wasm-input-position input)))
                 (if (member (aref bytes start) '(#x63 #x64)) (module-value-type input) (u))
                 (if (and (= (wasm-input-position input) (1+ start)) (= (aref bytes start) #x40)) #x40 t)))
             (call-effect (index indirect)
               (let ((type (aref types index)))
                 (unless (= (aref type 0) #x60) (unsupported-wasm-optimization))
                 (cons (+ indirect (aref type 4)) (aref type 5)))))
      (loop while (< (wasm-input-position input) (length bytes)) do
        (let* ((start (wasm-input-position input)) (code (module-byte input))
               (normalized code) (argument nil) (effect (cons 0 0)))
          (cond
            ((member code '(#x00 #x01 #x05 #x0b #x0f)))
            ((member code '(#x02 #x03 #x04)) (setq argument (block-type)))
            ((= code #x1f)
             (block-type)
             (dotimes (i (u))
               (let ((kind (module-byte input)))
                 (unless (<= 0 kind 3) (unsupported-wasm-optimization))
                 ;; The instruction observer pushes TRY_TABLE after its
                 ;; catches have read labels in the surrounding scope.
                 (when (< kind 2) (u))
                 (let ((depth (label-depth)))
                   (when effects (push depth argument)))))
             (setf argument (nreverse argument)))
            ((= code #x08) (u))
            ((= code #x0a) (setq normalized #x08))
            ((member code '(#x0c #x0d)) (setq argument (label-depth)))
            ((= code #x0e) (setq argument (loop repeat (1+ (u)) collect (label-depth))))
            ((member code '(#x10 #x12))
             (setq argument (u) effect (call-effect (aref functions argument) 0)
                   normalized (if (= code #x12) #x08 #x10))
             (when observe-function
               (funcall observe-function code argument start (wasm-input-position input))))
            ((member code '(#x11 #x13 #x14 #x15))
             (setq effect (call-effect (u) 1))
             (when (member code '(#x11 #x13)) (u))
             (setq normalized (if (member code '(#x13 #x15)) #x08 #x10)))
            ((= code #x1a) (setq effect (cons 1 0)))
            ((member code '(#x1b #x1c))
             (when (= code #x1c) (module-type-vector input))
             (setq effect (cons 3 1)))
            ((member code '(#x20 #x21 #x22)) (setq argument (u)))
            ((member code '(#x23 #x24 #x25 #x26))
             (setq argument (u)) (setq effect (case code (#x23 (cons 0 1)) (#x24 (cons 1 0))
                                      (#x25 (cons 1 1)) (#x26 (cons 2 0)))))
            ((<= #x28 code #x3e)
             (memarg)
             (setq effect (if (<= code #x35) (cons 1 1) (cons 2 0))))
            ((member code '(#x3f #x40)) (u) (setq effect (cons (if (= code #x40) 1 0) 1)))
            ((member code '(#x41 #x42)) (setq argument (module-sleb input) effect (cons 0 1)))
            ((member code '(#x43 #x44))
             (let ((bits (module-span input (if (= code #x43) 4 8))))
               (when (= code #x44) (setq argument (module-small-f64-integer bits))))
             (setq effect (cons 0 1)))
            ((<= #x45 code #xc4) (setq effect (cons (module-numeric-arity code) 1)))
            ((= code #xd0) (u) (setq effect (cons 0 1)))
            ((= code #xd2)
             (let ((index (u)))
               (when observe-function
                 (funcall observe-function code index start (wasm-input-position input))))
             (setq effect (cons 0 1)))
            ((member code '(#xd1 #xd4)) (setq effect (cons 1 1)))
            ((= code #xd3) (setq effect (cons 2 1)))
            ((member code '(#xd5 #xd6)) (setq argument (label-depth) normalized #x0d))
            ((= code #xfc)
             (let ((sub (u)))
               (cond ((<= 0 sub 7) (setq effect (cons 1 1)))
                     ((member sub '(8 10 12 14)) (skip 2) (setq effect (cons 3 0)))
                     ((member sub '(9 13)) (u))
                     ((member sub '(11 17)) (u) (setq effect (cons 3 0)))
                     ((= sub 15) (u) (setq effect (cons 2 1)))
                     ((= sub 16) (u) (setq effect (cons 0 1)))
                     (t (unsupported-wasm-optimization)))))
            ((= code #xfb)
             (let ((sub (u)))
               (case sub
                 (0 (setq effect (cons (aref (aref types (u)) 3) 1)))
                 (1 (u) (setq effect (cons 0 1)))
                 ((2 3 4) (skip 2) (setq effect (cons 1 1)))
                 (5 (skip 2) (setq effect (cons 2 0)))
                 (6 (u) (setq effect (cons 2 1)))
                 (7 (u) (setq effect (cons 1 1)))
                 (8 (u) (setq effect (cons (u) 1)))
                 ((9 10) (skip 2) (setq effect (cons 2 1)))
                 ((11 12 13) (u) (setq effect (cons 2 1)))
                 (14 (u) (setq effect (cons 3 0)))
                 (15 (setq effect (cons 1 1)))
                 (16 (u) (setq effect (cons 4 0)))
                 (17 (skip 2) (setq effect (cons 5 0)))
                 ((18 19) (skip 2) (setq effect (cons 4 0)))
                 ((20 21 22 23) (u) (setq effect (cons 1 1)))
                 ((24 25) (module-byte input) (setq argument (label-depth) normalized #x0d) (skip 2))
                 ((26 27 28 29 30) (setq effect (cons 1 1)))
                 (otherwise (unsupported-wasm-optimization)))))
            ((and (= code #xfd) (null effects))
             ;; Report one instruction spanning its immediates to adjacency observers.
             ;; Effect-dependent passes still decline the entire body.
             (typecase (u)
               ((or (integer 0 #x0b) (integer #x5c #x5d)) (memarg))
               ((integer #x0c #x0d) (module-span input 16)) ; const, shuffle
               ((integer #x15 #x22) (module-byte input))   ; extract/replace lane
               ((or (integer #x0e #x14) (integer #x23 #x53) (integer #x5e #x99)
                    (integer #x9b #xa1) (integer #xa3 #xa4) (integer #xa7 #xae)
                    (eql #xb1) (integer #xb5 #xba) (integer #xbc #xc1)
                    (integer #xc3 #xc4) (integer #xc7 #xce) (eql #xd1)
                    (integer #xd5 #xe1) (integer #xe3 #xed) (integer #xef #x113)))
               (otherwise (unsupported-wasm-optimization))))
            ;; Unknown instructions must never be modeled as NOPs.
            (t (unsupported-wasm-optimization)))
          (when observe-instruction
            (funcall observe-instruction code argument start (wasm-input-position input)))
          (when effects
            (let ((op (make-native-op normalized argument start (wasm-input-position input))))
              (setf (gethash op effects) effect) (push op ops))))))
    (when effects
      (values (coerce (nreverse ops) 'simple-vector) (aref signature 4) local-count
              (when collect-locals-p (coerce (append parameters (nreverse locals)) 'vector))))))

(defun module-write-bytes (bytes) (loop for byte across bytes do (wasm-byte byte)))
(defun module-write-section (id bytes)
  (wasm-byte id) (wasm-u32 (length bytes)) (module-write-bytes bytes))

(defun module-integer-zero-comparisons (bytes ops)
  ;; Use decoded instruction boundaries: opcode-looking bytes in an operand
  ;; are not instructions. Integer EQ against zero has the unary EQZ result.
  (let ((replacements nil))
    (loop for i below (1- (length ops))
          for constant = (aref ops i) for comparison = (aref ops (1+ i))
          for code = (aref bytes (native-op-start constant))
          when (and (eql (native-op-argument constant) 0)
                    (= (native-op-end constant) (native-op-start comparison))
                    (or (and (= code #x41)
                             (= (aref bytes (native-op-start comparison)) #x46))
                        (and (= code #x42)
                             (= (aref bytes (native-op-start comparison)) #x51))))
            do (push (list (native-op-start constant) (native-op-end comparison)
                           (if (= code #x41) #x45 #x50)) replacements))
    (if (null replacements) bytes
        (with-wasm-bytes
          (let ((position 0))
            (dolist (replacement (nreverse replacements))
              (wasm-append bytes position (first replacement))
              (wasm-byte (third replacement))
              (setq position (second replacement)))
            (wasm-append bytes position))))))

(defun module-label-mapping (ops bytes)
  (let ((next 0))
    (coerce (loop for op across ops
                  when (member (aref bytes (native-op-start op)) '(#x02 #x03 #x04 #x1f))
                  collect (when (member (native-op-code op) '(#x02 #x03 #x04 #x1f))
                            (prog1 next (incf next)))) 'vector)))

(defun module-local-names (bytes mappings label-mappings)
  (let ((input (wasm-input bytes)))
    (with-wasm-bytes
      (wasm-u32 (module-uleb input))
      ;; The custom-section name is always "name" here.
      (module-write-bytes (module-span input 4))
      (loop while (< (wasm-input-position input) (length bytes)) do
        (let* ((id (module-byte input)) (payload (module-span input (module-uleb input))))
          (if (not (member id '(2 3))) (module-write-section id payload)
              (let ((names (wasm-input payload)))
                (module-write-section id
                  (with-wasm-bytes
                    (let ((count (module-uleb names)))
                      (wasm-u32 count)
                      (dotimes (i count)
                        (let* ((function (module-uleb names))
                               (mapping (gethash function (if (= id 2) mappings label-mappings)))
                               (entries nil) (seen (make-hash-table :test 'eql)))
                          (dotimes (j (module-uleb names))
                            (let* ((old (module-uleb names)) (name (module-name names))
                                   (new (if mapping (and (< old (length mapping)) (aref mapping old)) old)))
                              (when (and new (not (gethash new seen)))
                                (setf (gethash new seen) t) (push (cons new name) entries))))
                          (setq entries (sort entries #'< :key #'car))
                          (wasm-u32 function) (wasm-u32 (length entries))
                          (dolist (entry entries)
                            (wasm-u32 (car entry)) (wasm-u32 (length (cdr entry)))
                            (module-write-bytes (cdr entry)))))))))))))))

(defun optimize-wasm-module (bytes &key (default-outline-policy 25) runtime-call-pairs)
  "Apply the existing local/stack passes to a core module, without changing ABI.
Unsupported instruction sets retain their original function bodies. Returns
the module, the number of smaller bodies, the number of unsupported bodies,
and the first appended helper index when outlining adds helpers."
  (unless (and (>= (length bytes) 8) (equalp (subseq bytes 0 8) #(0 97 115 109 1 0 0 0)))
    (error "Expected a core Wasm module, before component packaging."))
  (let ((input (wasm-input bytes 8)) (sections nil) (types #()) (imported nil) (defined nil)
        (mappings (make-hash-table :test 'eql)) (label-mappings (make-hash-table :test 'eql))
        (changed 0) (unsupported 0))
    (handler-case
        (progn
          (loop while (< (wasm-input-position input) (length bytes)) do
            (let* ((id (module-byte input)) (payload (module-span input (module-uleb input))))
              (push (cons id payload) sections)
              (case id
                (1 (setq types (module-types payload)))
                (2 (setq imported (module-import-functions payload)))
                (3 (let ((functions (wasm-input payload)))
                     (setq defined (loop repeat (module-uleb functions) collect (module-uleb functions)))))))))
      (unsupported-wasm-optimization () (return-from optimize-wasm-module (values bytes 0 0))))
    (setq sections (nreverse sections))
    (let ((functions (coerce (append imported defined) 'vector))
          (*native-module-stack-effects* nil) (*wasm-function-relocations* nil)
          (*wasm-current-function* nil))
      (dolist (section sections)
        (when (= (car section) 10)
          (let ((code (wasm-input (cdr section))))
            (setf (cdr section)
              (with-wasm-bytes
                (let ((count (module-uleb code)))
                  (unless (= count (length defined)) (error "Mismatched Wasm function/code sections."))
                  (wasm-u32 count)
                  (dotimes (i count)
                    (let* ((body (module-span code (module-uleb code)))
                           (function (+ (length imported) i))
                           (*native-module-stack-effects* (make-hash-table :test 'eq))
                           (decoded (handler-case
                                      (multiple-value-list (module-read-body body
                                        (aref types (aref functions function)) types functions
                                        *native-module-stack-effects*))
                                      (unsupported-wasm-optimization () (incf unsupported) nil))))
                      (when decoded
                        (multiple-value-bind (optimized mapping)
                            (apply #'native-optimize-body body decoded)
                          (setq optimized
                            (handler-case
                                (module-integer-zero-comparisons optimized
                                  (module-read-body optimized
                                    (aref types (aref functions function)) types functions
                                    (make-hash-table :test 'eq) nil nil nil nil))
                              (unsupported-wasm-optimization () optimized)))
                          (when (< (length optimized) (length body))
                            (setf (gethash function label-mappings)
                              (module-label-mapping (first decoded) body))
                            (setq body optimized) (incf changed)
                            (setf (gethash function mappings) mapping))))
                      (wasm-u32 (length body)) (module-write-bytes body)))))))))
      (multiple-value-bind (module first-helper)
          (outline-wasm-module
          (if (zerop changed) bytes
              (coerce (with-wasm-bytes
                (module-write-bytes (subseq bytes 0 8))
                (dolist (section sections)
                  (let ((payload (cdr section)))
                    (when (and (zerop (car section)) (>= (length payload) 5)
                               (equalp (subseq payload 0 5) #(4 110 97 109 101)))
                      (setq payload (module-local-names payload mappings label-mappings)))
                    (module-write-section (car section) payload))))
                '(simple-array (unsigned-byte 8) (*))))
            *native-outlining-budget* default-outline-policy runtime-call-pairs)
        (values module changed unsupported first-helper)))))
;; Host-only WAT identities survive GC type adaptation and whole-image linking.
(defvar *wasm-outline-policies* (make-hash-table :test 'equal))
(defun record-wasm-outline-policy (name policy)
  (when (and (plusp (length name)) (char= (char name 0) #\$)) (setq name (subseq name 1)))
  (let ((previous (gethash name *wasm-outline-policies*)))
    (setf (gethash name *wasm-outline-policies*)
      (if previous
          (+ (max (logand previous 3) (logand policy 3))
             (* 4 (min (logand 3 (ash previous -2)) (logand 3 (ash policy -2))))
             (* 16 (max (ash previous -4) (ash policy -4))))
          policy))))

(defun module-outline-policies (sections)
  (dolist (section sections)
    (when (zerop (car section))
      (let ((input (wasm-input (cdr section))))
        (when (equalp (module-name input) #(109 105 114 105 99 108 46 112 111 108 105 99 121))
          (let* ((count (module-uleb input)) (end (length (cdr section))))
            (unless (= (+ (wasm-input-position input) count) end)
              (error "Malformed Wasm compilation policies."))
            (let ((policies (module-span input count)))
              (unless (every (lambda (policy) (< policy 64)) policies)
                (error "Invalid Wasm compilation policy."))
              (return-from module-outline-policies policies))))))))

(defun module-outline-names (sections policies)
  ;; Keep metadata out of the runtime's exports and literal graph. WAT name
  ;; sections are still present here, before distribution stripping.
  (dolist (section sections)
    (when (zerop (car section))
      (let ((input (wasm-input (cdr section))))
        (when (equalp (module-name input) #(110 97 109 101))
          (loop while (< (wasm-input-position input) (length (cdr section))) do
            (let* ((id (module-byte input)) (payload (module-span input (module-uleb input))))
              (when (= id 1)
                (let ((names (wasm-input payload)))
                  (dotimes (i (module-uleb names))
                    (let* ((index (module-uleb names)) (name (map 'string #'code-char (module-name names)))
                           (policy (gethash name *wasm-outline-policies*)))
                      (when (and policy (< index (length policies))) (setf (aref policies index) policy)))))))))))))

(defun linked-module-function-policies (bytes)
  ;; Query the named module before stripping metadata or moving functions.
  (let ((input (wasm-input bytes 8)) (names nil) (count nil))
    (loop while (< (wasm-input-position input) (length bytes))
          for id = (module-byte input)
          for payload = (module-span input (module-uleb input))
          do (case id
               (0 (push (cons id payload) names))
               (2 (return-from linked-module-function-policies nil))
               (3 (setf count (module-uleb (wasm-input payload))))))
    (when count
      (let ((policies (make-array count :initial-element nil)))
        (module-outline-names names policies)
        policies))))

(defun native-module-outline-policies (bytes module)
  ;; Recover the named linker identities of a compiler-produced module.
  (let ((input (wasm-input bytes 8)) (sections nil))
    (loop while (< (wasm-input-position input) (length bytes)) do
      (let ((id (module-byte input))) (push (cons id (module-span input (module-uleb input))) sections)))
    (let ((policies (module-outline-policies sections)))
      (unless policies (error "Native compiler module has no compilation policies."))
      (loop for policy across policies for i from 0 collect
        (cons (format nil "compiler-~D-~D" module i) policy)))))

(defstruct module-outline-candidate
  helper sites (gross-saving 0))

(defun module-map-function-exports (exports visit)
  (let ((input (wasm-input exports)))
    (dotimes (i (module-uleb input))
      (let ((name (map 'string #'code-char (module-name input)))
            (kind (module-byte input))
            (index (module-uleb input)))
        (when (zerop kind) (funcall visit name index))))))

(defun module-runtime-export-indices (exports count)
  (let ((indices (make-array count :element-type 'bit :initial-element 0)))
    (module-map-function-exports exports
      (lambda (name index)
        (when (assoc name *native-imports* :test #'string=)
          (setf (sbit indices index) 1))))
    indices))

(defun module-public-edge-p (policies target)
  ;; Private workers and their checked ingress bodies carry zero.
  ;; Appended helpers have no original policy or ingress authority.
  (and (< target (length policies)) (not (eql (aref policies target) 0))))

(defun module-copyable-call-op-p (body op policies)
  (let ((start (native-op-start op)))
    ;; In a validated body with no other control constructs, ELSE and
    ;; interior END can only delimit IF arms. Exclude every early exit.
    (case (aref body start)
      (#x04 (eql (native-op-argument op) #x40))
      ((#x05 #x0b #x20 #x21 #x22) t)
      ;; The original call stays in place, including its effects and
      ;; exceptions. Avoid protected entries and appended helpers.
      (#x10 (module-public-edge-p policies (native-op-argument op)))
      (#xfb
       ;; GC reads, tests, casts and representation conversions. No writes,
       ;; object allocations, function references, or control transfers.
       (member (native-read-uleb body (1+ start))
               '(2 3 4 11 12 13 15 20 21 22 23 26 27 29 30)))
      (otherwise
       (let ((code (aref body start)))
         (or (member code '(#x1a #x41 #x42 #x43 #x44 #xd0 #xd1 #xd3 #xd4))
             (<= #x45 code #xc4)))))))

(defun module-copy-call-body (record threshold shift)
  ;; Omit the final END and shift only the locals outside the shared prefix.
  (let ((body (first record)) (ops (second record)))
    (loop for i below (1- (length ops))
          for op = (aref ops i) for start = (native-op-start op)
          for code = (aref body start) do
      (if (and (<= #x20 code #x22) (>= (native-op-argument op) threshold))
          (progn (wasm-byte code) (wasm-u32 (+ shift (native-op-argument op))))
          (wasm-append body start (native-op-end op))))))

(defun module-call-pair-body (records first second prefix-count consumer)
  (let ((a (aref records first)) (b (aref records second)))
    (with-wasm-bytes
      (if consumer
          ;; The first body's private slots may be dirty. Insert a fresh
          ;; result slot between the two original local declaration lists.
          (let ((x (wasm-input (first a))) (y (wasm-input (first b))))
            (wasm-u32 (+ (module-uleb x) 1 (module-uleb y)))
            (wasm-append (first a) (wasm-input-position x) (native-op-start (aref (second a) 0)))
            (wasm-u32 1)
            (mapc #'wasm-byte (aref (third b) prefix-count))
            (wasm-append (first b) (wasm-input-position y) (native-op-start (aref (second b) 0))))
          (progn
            (wasm-append (first a) 0 (native-op-start (aref (second a) 0)))
            (dotimes (i prefix-count)
              (wasm-byte #x20) (wasm-u32 i))))
      (module-copy-call-body a 0 prefix-count)
      (if consumer
          ;; The second body's leading parameters already occupy the right
          ;; slots. Move its final parameter and locals past all of A.
          (let ((shift (length (third a))))
            (wasm-byte #x21) (wasm-u32 (+ prefix-count shift))
            (module-copy-call-body b prefix-count shift)
            (wasm-byte consumer))
          ;; Keep the original continuation when the second body stays out of line.
          (progn (wasm-byte #x12) (wasm-u32 second)))
      (wasm-byte #x0b))))

(defun module-call-consumer-results (code)
  ;; Only immediate-free unary instructions qualify. The validated module
  ;; supplies the operand type. DROP is the sole supported void consumer.
  (cond ((= code #x1a) nil)
        ((or (member code '(#x45 #x50 #xd1 #xbc #xc0 #xc1))
             (<= #x67 code #x69) (<= #xa7 code #xab)) '((#x7f)))
        ((or (= code #xbd) (<= #x79 code #x7b) (<= #xac code #xb1) (<= #xc2 code #xc4)) '((#x7e)))
        ((or (= code #xbe) (<= #x8b code #x91) (<= #xb2 code #xb6)) '((#x7d)))
        ((or (= code #xbf) (<= #x99 code #x9f) (<= #xb7 code #xbb)) '((#x7c)))))

(defun module-write-control-edits (body edits)
  (if (null edits) body
      (with-wasm-bytes
        (let ((position 0))
          (loop for (from to opcodes depth) in edits do
            (wasm-append body position from)
            (dolist (opcode opcodes) (wasm-byte opcode))
            (when depth (wasm-u32 depth))
            (setf position to))
          (wasm-append body position)))))

(defun module-outline-signature-map (existing-types)
  ;; Private direct-call helpers only need matching parameter and result
  ;; encodings. Visit low indices last to prefer the shortest ULEB.
  (let ((known (make-hash-table :test 'equal)))
    (loop for i downfrom (1- (length existing-types)) to 0
          for type = (aref existing-types i)
          when (= (aref type 0) #x60) do
            (setf (gethash (list (aref type 1) (aref type 2)) known) i))
    known))

(defun module-select-outline-sites (records candidates function-index type-index
                                    &optional (helper-limit 64) existing-types)
  (let* ((count (length records))
         (occupied (make-array count :initial-element nil))
         (replacements (make-array count :initial-element nil))
         (known (and existing-types (module-outline-signature-map existing-types)))
         (helpers nil))
    (labels ((helper-cost (helper index)
               (destructuring-bind (body parameters results) helper
                 (+ (length body) (wasm-u32-width (length body))
                    (wasm-u32-width (or index type-index))
                    (if index 0
                        (+ 1 (wasm-u32-width (length parameters)) (wasm-u32-width (length results))
                           (loop for type in parameters sum (length type))
                           (loop for type in results sum (length type))))
                    ;; Linked passes check section growth on the complete
                    ;; rewritten module. Earlier outlining reserves space.
                    (if known 0 16))))
             (available-p (function start end)
               (let ((bits (aref occupied function)))
                 (or (null bits)
                     (loop for pos from start below end always (zerop (sbit bits pos))))))
             (occupy (function start end &optional (opcode #x10) reads)
               (let ((bits (or (aref occupied function)
                               (setf (aref occupied function)
                                 (make-array (length (first (aref records function)))
                                             :element-type 'bit :initial-element 0)))))
                 (loop for pos from start below end do (setf (sbit bits pos) 1))
                 (push (list start end (append reads (list opcode)) function-index)
                       (aref replacements function)))))
      (loop for candidate in (stable-sort candidates #'> :key #'module-outline-candidate-gross-saving)
            for call-width = (1+ (wasm-u32-width function-index))
            for helper = (module-outline-candidate-helper candidate)
            for index = (and known (gethash (cdr helper) known))
            for sites = nil for gain = 0
            for previous-function = -1 for previous-end = 0
            while (< (length helpers) helper-limit) do
        ;; Sites were discovered in increasing function and instruction order.
        (dolist (site (nreverse (module-outline-candidate-sites candidate)))
          (destructuring-bind (function start end &optional opcode reads) site
            (declare (ignore opcode))
            (let ((saving (- end start call-width (length reads))))
              (when (and (plusp saving)
                         (or (/= function previous-function) (>= start previous-end))
                         (available-p function start end))
                (push site sites)
                (incf gain saving)
                (setf previous-function function previous-end end)))))
        (when (and (cdr sites) (>= (- gain (helper-cost helper index)) *native-outlining-minimum-saving*))
          (dolist (site sites) (apply #'occupy site))
          (push helper helpers)
          (incf function-index)
          (unless index
            (when known (setf (gethash (cdr helper) known) type-index))
            (incf type-index)))))
    (values
      (loop for record across records for sites across replacements
            collect (module-write-control-edits (first record) (sort sites #'< :key #'first)))
      (nreverse helpers))))

(defun module-policy-work-limit (policy)
  (case (ash policy -4) (0 200000) (1 100000) (2 25000) (otherwise 4000)))

(defun module-packaging-policy (policies index)
  (when (and policies (< index (length policies)))
    ;; Unannotated runtime code uses the packager's SPACE 3 default. An
    ;; explicit zero protects a private entry. Appended helpers have no slot.
    (let ((policy (or (aref policies index) 29)))
      (and (= 3 (ldb (byte 2 2) policy)) (< (ldb (byte 2 0) policy) 3) policy))))

(defun module-outline-call-pairs (records signatures policies runtime-entries function-index type-index work)
  ;; Function indices coincide with record indices in this import-free module.
  ;; The export identities are supplied only by the host's private runtime build.
  (let ((groups (make-hash-table :test 'equal))
        (candidates nil) (site-count 0))
    (labels ((copyable-p (function)
               (destructuring-bind (body ops local-types effects) (aref records function)
                 (declare (ignore effects))
                 (and (module-packaging-policy policies function)
                      ops (<= (length body) 64) (<= 2 (length ops) 17)
                      (<= (length local-types) 16)
                      (= (native-op-code (aref ops (1- (length ops)))) #x0b)
                      (loop for i below (1- (length ops))
                            always (module-copyable-call-op-p body (aref ops i) policies)))))
             (helper (first second consumer)
               (destructuring-bind (first-parameters first-results) (aref signatures first)
                 (destructuring-bind (second-parameters second-results) (aref signatures second)
                   (when (and (= (length first-results) 1)
                              (<= (length second-results) 1)
                              second-parameters
                              (equal (car first-results) (car (last second-parameters)))
                              (<= (+ (length first-parameters) (length second-parameters)) 9)
                              (copyable-p first)
                              ;; Even DROP must consume a result of the second
                              ;; call, never a value below the pair.
                              (or (null consumer) (and second-results (copyable-p second))))
                     (let ((prefix (butlast second-parameters)))
                       (list (module-call-pair-body records first second (length prefix) consumer)
                             (append prefix first-parameters)
                             (if consumer (module-call-consumer-results consumer) second-results)))))))
             (offer (function start end first second &optional consumer)
               (let ((key (list first second consumer))
                     (saving (- end start 1 (wasm-u32-width function-index))))
                 (when (and (plusp saving) (< site-count 32768))
                   (multiple-value-bind (group present) (gethash key groups)
                     (unless (or present (>= (hash-table-count groups) 4096))
                       (let ((helper (helper first second consumer)))
                         (when helper
                           (setq group (make-module-outline-candidate :helper helper))
                           (push group candidates))
                         (setf (gethash key groups) group)))
                     (when group
                       (push (list function start end) (module-outline-candidate-sites group))
                       (incf (module-outline-candidate-gross-saving group) saving)
                       (incf site-count)))))))
      (loop for record across records for policy across policies for function from 0
            while (and (plusp work) (< site-count 32768)) do
        (destructuring-bind (body ops local-types effects) record
          (declare (ignore local-types effects))
          (when (and ops policy
                     (= 3 (ldb (byte 2 2) policy))
                     (<= (logand policy 3) (ldb (byte 2 2) policy))
                     (<= (length body) work)
                     ;; Large bodies also obey the caller's compilation policy.
                     (<= (length body) (module-policy-work-limit policy)))
            (decf work (length body))
            (unless (find #x1f ops :key (lambda (op) (native-op-code op)))
              (loop for i below (1- (length ops))
                    for first-op = (aref ops i) for second-op = (aref ops (1+ i))
                    for start = (native-op-start first-op) for end = (native-op-end second-op)
                    while (< site-count 32768)
                    ;; The decoder normalizes indirect and ref calls to #x10.
                    when (and (= (aref body start) #x10)
                              (= (aref body (native-op-start second-op)) #x10)) do
                (let ((first (native-op-argument first-op)) (second (native-op-argument second-op)))
                  (when (and (< first (length records)) (< second (length records))
                             (= 1 (sbit runtime-entries first)) (= 1 (sbit runtime-entries second)))
                    (offer function start end first second)
                    (when (< end (length body))
                      (let ((code (aref body end)))
                        (when (or (= code #x1a) (module-call-consumer-results code))
                          (offer function start (1+ end) first second code)))))))))))
      (module-select-outline-sites records (nreverse candidates) function-index type-index))))

(defun module-outline-record (body signature types functions)
  (let ((effects (make-hash-table :test 'eq)))
    (handler-case
        (multiple-value-bind (ops parameters locals local-types)
            (module-read-body body signature types functions effects)
          (declare (ignore parameters locals))
          (list body ops local-types effects))
      (unsupported-wasm-optimization () (list body nil nil nil)))))

(defun module-outline-helper-types (helpers type-count existing-types)
  (let ((next-type type-count) (new-types nil) (indices nil)
        (known (module-outline-signature-map existing-types)))
    (dolist (helper helpers)
      (let* ((signature (cdr helper)) (index (and existing-types (gethash signature known))))
        (unless index
          (setf index next-type)
          (when existing-types (setf (gethash signature known) index))
          (incf next-type)
          (push signature new-types))
        (push index indices)))
    (values (nreverse indices) (nreverse new-types))))

(defun module-write-helper-signature (signature)
  (wasm-byte #x60)
  (dolist (value-types signature)
    (wasm-u32 (length value-types))
    (dolist (type value-types) (dolist (byte type) (wasm-byte byte)))))

(defun module-write-outlined-wasm (bytes sections replacements helpers type-count &optional policies existing-types)
  (multiple-value-bind (indices new-types) (module-outline-helper-types helpers type-count existing-types)
    (with-wasm-bytes
      (wasm-append bytes 0 8)
      (dolist (section sections)
        (module-write-section (car section)
          (case (car section)
            ((1 3)
             (let ((payload (wasm-input (cdr section))))
               (with-wasm-bytes
                 (wasm-u32 (+ (module-uleb payload) (length (if (= (car section) 3) indices new-types))))
                 (wasm-append (wasm-input-bytes payload) (wasm-input-position payload))
                 (if (= (car section) 3)
                     (dolist (index indices) (wasm-u32 index))
                     (mapc #'module-write-helper-signature new-types)))))
            (10 (with-wasm-bytes
                  (wasm-u32 (+ (length replacements) (length helpers)))
                  (dolist (body (append replacements (mapcar #'first helpers)))
                    (wasm-u32 (length body)) (wasm-append body))))
            (0 (let ((input (wasm-input (cdr section))))
                 (if (equalp (module-name input) #(109 105 114 105 99 108 46 112 111 108 105 99 121))
                     (with-wasm-bytes
                       (wasm-name "miricl.policy") (wasm-u32 (+ (length policies) (length helpers)))
                       (loop for policy across policies do (wasm-byte policy))
                       (dotimes (i (length helpers)) (wasm-byte 0)))
                     (cdr section))))
            (otherwise (cdr section))))))))

(defun outline-wasm-module (bytes &optional (budget *native-outlining-budget*) (default-policy 25)
                                           runtime-call-pairs)
  ;; Host build adapter. Keep the shared matching/rewriting core independent of
  ;; recursive GC type parsing and the rest of the full-image binary format.
  (unless (plusp budget) (return-from outline-wasm-module bytes))
  (let ((input (wasm-input bytes 8)) (sections nil) (types nil)
        (imported nil) (defined nil) (records nil) (helpers nil) (replacements nil) (policies nil) (markers nil))
    (handler-case
        (loop while (< (wasm-input-position input) (length bytes)) do
          (let* ((id (module-byte input)) (payload (module-span input (module-uleb input))))
            (push (cons id payload) sections)
            (case id
              (1 (setq types (module-types payload)))
              (2 (multiple-value-setq (imported markers) (module-import-functions payload)))
              (3 (let ((functions (wasm-input payload)))
                   (setq defined (loop repeat (module-uleb functions) collect (module-uleb functions))))))))
      (unsupported-wasm-optimization () (return-from outline-wasm-module bytes)))
    (setq sections (nreverse sections))
    (let* ((functions (coerce (append imported defined) 'vector))
           (signatures (map 'vector (lambda (index) (let ((type (aref types index)))
                              (list (aref type 1) (aref type 2)))) functions)))
      (let* ((explicit (module-outline-policies sections))
             (named (make-array (length functions) :initial-element nil))
             (imports (cdr (assoc 2 sections)))
             (exports (cdr (assoc 7 sections))))
        (when (and explicit (/= (length explicit) (length defined)))
          (error "Mismatched Wasm compilation policy count."))
        (module-outline-names sections named)
        (let ((recorded (loop for i below (length defined)
                              collect (or (and explicit (aref explicit i))
                                          (aref named (+ i (length imported)))) into result
                              finally (return (coerce result 'vector)))))
          (setq policies (map 'vector (lambda (policy) (or policy default-policy)) recorded))
          (unless (some (lambda (policy) (= 3 (ldb (byte 2 2) policy))) policies)
            (return-from outline-wasm-module bytes))
          (let ((code (wasm-input (cdr (assoc 10 sections)))))
            (unless (= (module-uleb code) (length defined)) (error "Mismatched Wasm code section."))
            (dotimes (i (length defined))
              (push (module-outline-record (module-span code (module-uleb code))
                       (aref types (aref functions (+ i (length imported)))) types functions)
                    records)))
          (setq records (coerce (nreverse records) 'vector))
          (multiple-value-setq (replacements helpers)
            (native-outline-code records signatures
              (map 'vector (lambda (record policy) (and (second record) policy)) records policies) budget markers))
          (when (and runtime-call-pairs exports (or (null imports) (zerop (module-uleb (wasm-input imports)))))
            (let* ((type-count (length types))
                   (function-count (length functions))
                   (extended-types (concatenate 'vector types
                                     (loop for (body parameters results) in helpers
                                           collect (module-function-type parameters results))))
                   (extended-functions (concatenate 'vector functions
                                         (loop repeat (length helpers) for i from type-count collect i))))
              ;; Decode only replacements changed by ordinary outlining. Its
              ;; helpers may be called from these bodies and need signatures.
              (loop for body in replacements for i from 0
                    unless (eq body (first (aref records i))) do
                (setf (aref records i)
                  (module-outline-record body (aref types (aref functions i))
                                         extended-types extended-functions)))
              (multiple-value-bind (bodies pair-helpers)
                  (module-outline-call-pairs records signatures recorded
                    (module-runtime-export-indices exports function-count)
                    (length extended-functions) (length extended-types) budget)
                (when pair-helpers
                  (setq replacements bodies helpers (append helpers pair-helpers)))))))))
    (unless helpers (return-from outline-wasm-module bytes))
    (values (module-write-outlined-wasm bytes sections replacements helpers (length types) policies
              (and runtime-call-pairs types))
      (+ (length imported) (length defined)))))

(defun module-layout-constant-expression (input pin)
  ;; Initializers in the linked core are ordinary Wasm constant expressions,
  ;; including GC allocation. Engine validation precedes this operand scan.
  (loop
    (case (module-byte input)
      (#x0b (return))
      ((#x41 #x42 #xd0) (module-sleb input))
      (#x43 (module-span input 4))
      (#x44 (module-span input 8))
      (#xd2 (funcall pin (module-uleb input)))
      (#xfb (case (module-uleb input)
              ((0 1 6 7) (module-uleb input))
              (8 (module-uleb input) (module-uleb input))
              ((27 28) nil) ; extern.convert_any, ref.i31
              (otherwise (unsupported-wasm-optimization))))
      (otherwise (unsupported-wasm-optimization)))))

(defun module-layout-check-end (input)
  (unless (= (wasm-input-position input) (length (wasm-input-bytes input)))
    (unsupported-wasm-optimization)))

(defun module-linked-code-sections (bytes)
  (let ((input (wasm-input bytes 8)))
    (loop while (< (wasm-input-position input) (length bytes))
          for id = (module-byte input)
          ;; Custom metadata could contain offsets. Imports and start
          ;; functions require additional index handling for helper placement.
          do (unless (member id '(1 3 4 5 6 7 9 10 11 12 13))
               (unsupported-wasm-optimization))
          collect (cons id (module-span input (module-uleb input))))))

(defun module-branch-arities (body ops signature types)
  ;; A branch to a loop supplies its inputs. Other targets receive their
  ;; scope's results, including the outer function label.
  (let ((labels (make-array (1+ (length ops)) :fill-pointer 0))
        (arity (make-array (length ops) :initial-element nil)))
    (vector-push (aref signature 5) labels)
    (loop for op across ops for i from 0 for code = (native-op-code op) do
      (case code
        ((#x02 #x03 #x04 #x1f)
         (multiple-value-bind (in out) (module-if-signature body (native-op-start op) types)
           (vector-push (if (= code #x03) in out) labels)))
        (#x0b (vector-pop labels))
        ((#x0c #x0d)
         (setf (aref arity i) (aref labels (- (length labels) 1 (native-op-argument op)))))))
    arity))

(defun module-retain-local-values (body signature types functions &optional across-branches)
  (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
         (ops (module-read-body body signature types functions *native-module-stack-effects* nil nil nil nil))
         (arities (and across-branches (module-branch-arities body ops signature types)))
         (count (length ops)) (ends (make-array count :initial-element 0)) (edits nil))
    ;; Match inner stores first. A complete pair has its original net stack
    ;; effect, but crossing pairs could silently exchange same-typed values.
    ;; Bound both search work per store and the number of pending operands.
    (loop for i downfrom (1- count) to 0 for store = (aref ops i)
          when (= (native-op-code store) #x21) do
      (let ((local (native-op-argument store)) (height 0) (depth 0) (inner-end 0))
        (loop for j from (1+ i) below (min count (+ i 101))
              for op = (aref ops j) for code = (native-op-code op) do
          ;; Check all arms, including exceptional paths and loop bodies.
          (when (and (member code '(#x21 #x22)) (= (native-op-argument op) local))
            (return))
          (cond
            ((member code '(#x02 #x03 #x04 #x1f))
             ;; Validated frames cannot reach below their parameters. An
             ;; escaping transfer also discards the extra operand.
             (when (zerop depth)
               (multiple-value-bind (inputs outputs) (module-if-signature body (native-op-start op) types)
                 (when (minusp (decf height (+ inputs (if (= code #x04) 1 0)))) (return))
                 (incf height outputs)))
             (incf depth))
            ((= code #x0b) (when (zerop depth) (return)) (decf depth))
            ((plusp depth))
            ((member code '(#x00 #x05 #x08 #x0c #x0e #x0f)) (return))
            ((= code #x0d)
             ;; The taken branch must find every argument above the retained
             ;; value. BR_ON_NON_NULL and cast branches include the tested
             ;; reference in the payload. On fallthrough BR_IF and
             ;; BR_ON_NON_NULL pop their test, the others refine it.
             (let ((opcode (aref body (native-op-start op))))
               (unless (and arities
                            (>= height (+ (aref arities j) (if (member opcode '(#x0d #xd5)) 1 0))))
                 (return))
               (when (member opcode '(#x0d #xd6)) (decf height))))
            ((and (= code #x20) (= (native-op-argument op) local)
                  (zerop height) (> j inner-end))
             ;; Keep the assignment at its original point even if a call throws.
             (let ((start (native-op-start store)))
               (push (list start (1+ start) '(#x22)) edits))
             (push (list (native-op-start op) (native-op-end op)) edits)
             (setf (aref ends i) j)
             (return))
            (t
             (when (= code #x21) (setf inner-end (max inner-end (aref ends j))))
             (multiple-value-bind (consumed produced) (native-op-stack op)
               (when (minusp (decf height consumed)) (return))
               (incf height produced)))))))
    (module-write-control-edits body (sort edits #'< :key #'first))))

(defstruct module-control-frame
  parent opcode start open-end close-start close-end void-p targeted-p replacement level suffix separator predicate)

(defun module-shared-exit-p (body inner outer)
  (and (eql (module-control-frame-opcode inner) #x02)
       (member (module-control-frame-opcode outer) '(#x02 #x04))
       (= (module-control-frame-close-end inner) (module-control-frame-close-start outer))
       ;; Only the exits coincide. Any prefix before the inner block has
       ;; already executed, and both exits carry the same result tuple.
       (not (mismatch body body
                      :start1 (1+ (module-control-frame-start inner))
                      :end1 (module-control-frame-open-end inner)
                      :start2 (1+ (module-control-frame-start outer))
                      :end2 (module-control-frame-open-end outer)))))

(defun module-control-frames (body signature types functions &optional stores observe)
  (let* ((root (make-module-control-frame :level 0))
         (stack (make-array 8 :fill-pointer 0 :adjustable t))
         (frames (list root)) (references nil) (boundary 0) (previous nil))
    (vector-push-extend root stack)
    (module-read-body body signature types functions nil nil
      (lambda (opcode argument start end)
        (when observe (funcall observe opcode start (aref stack (1- (length stack)))))
        (case opcode
          ((#x02 #x03 #x04 #x1f)
           (let ((frame (make-module-control-frame
                          :parent (aref stack (1- (length stack))) :opcode opcode
                          :start start :open-end end :void-p (eql argument #x40)
                          :predicate (and (= opcode #x04) previous))))
             (push frame frames)
             (vector-push-extend frame stack)))
          (#x05 (setf (module-control-frame-separator (aref stack (1- (length stack)))) start))
          (#x21 (when stores (setf (gethash end stores) (cons argument start))))
          (#x0b
           (let ((frame (vector-pop stack)))
             (setf (module-control-frame-close-start frame) start
                   (module-control-frame-close-end frame) end
                   (module-control-frame-suffix frame) boundary))))
        (setf previous opcode)
        ;; Only the tail after the last delimiter or label operand can
        ;; be compared bytewise across different control depths.
        (when (member opcode '(#x02 #x03 #x04 #x05 #x0b #x1f)) (setf boundary end)))
      (lambda (depth start end)
        (let* ((top (1- (length stack)))
               (source (aref stack top)) (target (aref stack (- top depth))))
          (setf (module-control-frame-targeted-p target) t boundary end)
          (push (list start end depth source target) references))))
    (values frames references)))

(defun module-control-levels (frames &optional expanded)
  ;; Outer frames first, so even chains of folded blocks take one pass.
  (loop for frame in frames for parent = (module-control-frame-parent frame)
        for replacement = (module-control-frame-replacement frame)
        when parent do
          (setf (module-control-frame-level frame)
                (if replacement (module-control-frame-level replacement)
                    (+ (module-control-frame-level parent)
                       (if (and expanded (gethash frame expanded)) 3 1))))))

(defun module-write-retargeted-edits (body references edits)
  (loop for (start end old-depth source target opcodes) in references
        for depth = (- (module-control-frame-level source) (module-control-frame-level target))
        unless (eql depth old-depth) do (push (list start end opcodes depth) edits))
  (module-write-control-edits body (sort edits #'< :key #'car)))

(defun module-retarget-scopes (body frames references edits &optional expanded)
  (unless edits (return-from module-retarget-scopes body))
  (module-control-levels (nreverse frames) expanded)
  (module-write-retargeted-edits body references edits))

(defun module-untargeted-scopes (body signature types functions)
  (multiple-value-bind (frames references) (module-control-frames body signature types functions)
    (let ((edits nil))
      (dolist (frame frames)
        (let ((parent (module-control-frame-parent frame)))
          (when parent
            (cond ((module-shared-exit-p body frame parent)
                   ;; Branches to either frame return to the same continuation.
                   ;; Transfer uses before the parent's removal decision.
                   (when (module-control-frame-targeted-p frame)
                     (setf (module-control-frame-targeted-p parent) t))
                   (setf (module-control-frame-replacement frame) parent))
                  ;; A fallthrough-only frame leaves parameters and results
                  ;; on the operand stack, including multi-value tuples.
                  ((and (member (module-control-frame-opcode frame) '(#x02 #x03))
                        (not (module-control-frame-targeted-p frame)))
                   (setf (module-control-frame-replacement frame) parent)))
            (when (module-control-frame-replacement frame)
              (push (list (module-control-frame-start frame) (module-control-frame-open-end frame)) edits)
              (push (list (module-control-frame-close-start frame) (module-control-frame-close-end frame)) edits)))))
      (module-retarget-scopes body frames references edits))))

(defstruct module-if-frame
  opcode open close inputs outputs height (uses 0) first-use level)

(defun module-if-signature (body start types)
  (let* ((position (1+ start)) (first (aref body position)))
    (cond ((= first #x40) (values 0 0))
          ((<= #x40 first #x7f)
           ;; A validated blocktype starting with a negative one-byte form is
           ;; a value type, including the two explicit reference constructors.
           (values 0 1 nil (list (module-value-type (wasm-input body position)))))
          (t
           (let* ((index (module-sleb (wasm-input body position)))
                  (signature (and (<= 0 index) (< index (length types)) (aref types index))))
             (unless (and signature (= (aref signature 0) #x60)) (unsupported-wasm-optimization))
             (values (aref signature 4) (aref signature 5)
                     (aref signature 1) (aref signature 2)))))))

(defun module-if-inverse (code)
  ;; For floating-point comparisons only EQ and NE are complements for NaNs.
  (case code
    (#x46 #x47) (#x47 #x46) (#x48 #x4e) (#x4e #x48) (#x49 #x4f) (#x4f #x49)
    (#x4a #x4c) (#x4c #x4a) (#x4b #x4d) (#x4d #x4b)
    (#x51 #x52) (#x52 #x51) (#x53 #x59) (#x59 #x53) (#x54 #x5a) (#x5a #x54)
    (#x55 #x57) (#x57 #x55) (#x56 #x58) (#x58 #x56)
    (#x5b #x5c) (#x5c #x5b) (#x61 #x62) (#x62 #x61)))

(defun module-non-null-branches (body signature types functions)
  ;; A one-arm IF often reloads the very reference it just tested. Pass it
  ;; on the taken edge of BR_ON_NON_NULL, or through BR_ON_NULL's fallthrough.
  (let* ((ops (module-read-body body signature types functions (make-hash-table :test 'eq)
                                nil nil nil nil))
         (arities (module-branch-arities body ops signature types))
         (edits nil))
    (flet ((start (i) (native-op-start (aref ops i)))
           (code (i) (aref body (native-op-start (aref ops i))))
           (arg (i) (native-op-argument (aref ops i))))
      (multiple-value-bind (ends elses) (native-control-matches ops)
        (loop for i below (length ops) for op = (code i) do
          (when (and (= op #x04) (eql (arg i) #x40) (not (aref elses i))
                     (>= i 3) (= (code (1- i)) #x45) (= (code (- i 2)) #xd1)
                     (member (code (- i 3)) '(#x20 #x22))
                     (= (code (1+ i)) #x20) (= (arg (- i 3)) (arg (1+ i)))
                     (or (not edits) (<= (second (car edits)) (start (- i 3)))))
            (let ((next (+ i 2)))
              (cond
                ;; A branch to a void label can discard the reloaded value.
                ;; Only a label taking one argument receives the tested ref.
                ((and (= (aref ends i) (1+ next)) (= (code next) #x0c) (plusp (arg next))
                      (= (aref arities next) 1))
                 (push (list (start (- i 2)) (native-op-end (aref ops (1+ next)))
                             '(#xd6) (1- (arg next))) edits))
                ;; Keep the original label and END. Only a GET can move
                ;; inside the new block without consuming an outside operand.
                ((= (code (- i 3)) #x20)
                 (push (list (start (- i 3)) (start next)
                             (append '(#x02 #x40) (coerce (subseq body (start (1+ i)) (start next)) 'list)
                                     '(#xd5 0))) edits))))))))
    (module-write-control-edits body (nreverse edits))))

(defun module-null-branches (body signature types functions)
  ;; IF (result ref) REF.NULL h ELSE X END REF.IS_NULL BR_IF d
  ;; becomes BR_IF d X REF.IS_NULL BR_IF d. Without IF parameters
  ;; the original branch payload lies immediately under the predicate.
  ;; Validation already proves the null is assignable to the result.
  (multiple-value-bind (frames references) (module-control-frames body signature types functions)
    (let ((copies (make-hash-table)) (edits nil))
      (flet ((null-arm-p (start end)
               (and (< start end) (= (aref body start) #xd0)
                    (let ((input (wasm-input body (1+ start))))
                      (module-sleb input)
                      (= (wasm-input-position input) end)))))
        (dolist (frame frames)
          (let ((start (module-control-frame-start frame))
                (open (module-control-frame-open-end frame))
                (separator (module-control-frame-separator frame))
                (end (module-control-frame-close-end frame)))
            (when (and separator (not (module-control-frame-targeted-p frame))
                       (< (+ end 2) (length body))
                       (= (aref body end) #xd1) (= (aref body (1+ end)) #x0d)
                       (multiple-value-bind (inputs outputs) (module-if-signature body start types)
                         (and (zerop inputs) (= outputs 1))))
              (let ((direct (null-arm-p open separator)))
                (when (or direct (null-arm-p (1+ separator) (1- end)))
                  ;; For a null ELSE, branch on false. Only a decoded
                  ;; one-byte predicate can be complemented in place.
                  (let* ((predicate (module-control-frame-predicate frame))
                         (inverse (and (not direct) (module-if-inverse predicate)))
                         (cancel (and (not direct) (eql predicate #x45))))
                    (setf (module-control-frame-replacement frame) (module-control-frame-parent frame)
                          (gethash (+ end 2) copies)
                          (list (if (or inverse cancel) (1- start) start)
                                (if direct (1+ separator) open)
                                (cond (inverse (list inverse #x0d))
                                      ((or direct cancel) '(#x0d))
                                      (t '(#x45 #x0d)))))
                    (push (list (if direct (1- end) separator) end) edits))))))))
      ;; The new branch has the original branch's source and target,
      ;; even when enclosing IFs also disappear. NIL forces emission.
      (when edits
        (loop for (position nil nil source target) in references
              for span = (gethash position copies)
              when span do
                (push (list (first span) (second span) nil source target (third span)) references)))
      (module-retarget-scopes body frames references edits))))

(defun module-fold-result-blocks (body signature types functions)
  ;; A(result) B(void) C(result) D(void) ... END x END BR 1 END x END
  ;; becomes A(result) B(void) ... END x END. D and B have the same
  ;; operand base. Exits to C now go directly to A, discarding any
  ;; surplus operands just as BR 1 did. The deleted BR always has depth
  ;; one (even after nested folds), so it receives no overlapping edit.
  (multiple-value-bind (frames references) (module-control-frames body signature types functions)
    (let ((edits nil))
      (flet ((blockp (frame) (and frame (eql (module-control-frame-opcode frame) #x02)))
             (start (frame) (module-control-frame-start frame))
             (opened (frame) (module-control-frame-open-end frame))
             (closing (frame) (module-control-frame-close-start frame))
             (closed (frame) (module-control-frame-close-end frame)))
        (dolist (d frames)
          (when (and (blockp d) (module-control-frame-void-p d))
            (let* ((c (module-control-frame-parent d))
                   (b (module-control-frame-parent c))
                   (a (and b (module-control-frame-parent b))))
              (when (and (blockp a) (blockp b) (blockp c)
                         (module-control-frame-void-p b)
                         (= (opened b) (start c)) (= (opened c) (start d))
                         (= (+ (closed c) 2) (closing b))
                         (= #x0c (aref body (closed c))) (= 1 (aref body (1+ (closed c))))
                         (= (closed d) (module-control-frame-suffix c))
                         (= (closed b) (module-control-frame-suffix a))
                         (<= (- (closing c) (closed d)) 256)
                         (not (mismatch body body :start1 (start a) :end1 (opened a)
                                                  :start2 (start c) :end2 (opened c)))
                         (multiple-value-bind (inputs outputs) (module-if-signature body (start c) types)
                           (and (zerop inputs) (plusp outputs)))
                         (not (mismatch body body :start1 (closed d) :end1 (closing c)
                                                  :start2 (closed b) :end2 (closing a))))
                (setf (module-control-frame-replacement c) a
                      (module-control-frame-replacement d) b)
                (push (list (start c) (opened d)) edits)
                (push (list (closing d) (closing b)) edits))))))
      (module-retarget-scopes body frames references edits))))

(defun module-remove-loop-traps (body signature types functions)
  ;; A loop label transfers to its header. If the last instruction
  ;; cannot fall through, the trap after END is dead. Revalidate the
  ;; enclosing void block separately since its stack may have a surplus.
  (let ((frames (list nil)) (edits nil) previous no-fallthrough)
    (module-read-body body signature types functions nil nil
      (lambda (opcode argument start end)
        (when (and no-fallthrough (eql (car frames) #x02)
                   (= opcode #x00) (= (aref body end) #x0b))
          (push (list start end) edits))
        (setf no-fallthrough nil)
        (case opcode
          ((#x02 #x03 #x04 #x1f) (push (and (eql argument #x40) opcode) frames))
          (#x0b (setf no-fallthrough
                      (and (eql (pop frames) #x03)
                           (member previous '(#x00 #x08 #x0a #x0c #x0e #x0f #x12 #x13 #x15))))))
        (setf previous opcode)))
    (module-write-control-edits body (nreverse edits))))

(defun module-if-step (frame consumed produced)
  (let ((height (module-if-frame-height frame)))
    (setf (module-if-frame-height frame)
          (when (and height (<= consumed height)) (+ (- height consumed) produced)))))

(defun module-invert-ifs (body signature types functions)
  ;; I32.EQZ reverses the IF test for every i32. Keep the signature and
  ;; label nesting intact and exchange the arms, including any branches.
  ;; Splice spans instead of copying nested arms once per enclosing IF.
  (let* ((head (list nil)) (tail head) (cursor 0)
         (frames nil) (previous nil) (changed nil))
    (labels ((emit (piece)
               (setf (cdr tail) (list piece) tail (cdr tail)))
             (through (end)
               (emit (cons cursor end))
               (setf cursor end)))
      (module-read-body body signature types functions nil nil
        (lambda (opcode argument start end)
          (case opcode
            ((#x02 #x03 #x1f) (push nil frames))
            (#x04
             (let ((inverse (module-if-inverse previous)))
               (cond
                 ;; Empty THEN with a void signature needs no ELSE after
                 ;; inversion. END still closes the original IF.
                 ((and (or inverse (eql previous #x45))
                       (eql argument #x40) (= (aref body end) #x05))
                  (through (1- start))
                  (when inverse (emit inverse))
                  (setf cursor start)
                  (through end)
                  (setf cursor (1+ end) changed t)
                  (push nil frames))
                 ((eql previous #x45)
                  (through start)
                  (let ((predicate-span (car tail)))
                    (through end)
                    (push (list predicate-span tail) frames)))
                 (t (push nil frames)))))
            (#x05
             (when (car frames)
               ;; Only now do we know that both arms exist.
               (decf (cdr (first (car frames))))
               (through start)
               (let ((then-end tail))
                 (through end)
                 (setf (car frames) (list (second (car frames)) then-end tail)
                       changed t))))
            (#x0b
             (let ((frame (pop frames)))
               (when (third frame)
                 (through start)
                 ;; IF -> then -> ELSE -> else becomes IF -> else -> ELSE -> then.
                 (destructuring-bind (open then-end separator) frame
                   (rotatef (cdr open) (cdr separator))
                   (rotatef (cdr then-end) (cdr tail))
                   (setf tail then-end))))))
          (setf previous opcode)))
      (if changed
          (progn
            (through (length body))
            (with-wasm-bytes
              (dolist (piece (cdr head))
                (if (consp piece)
                    (wasm-append body (car piece) (cdr piece))
                    (wasm-byte piece)))))
          body))))

(defun module-map-if-frames (body signature types ops visit &optional opening)
  ;; VISIT sees the height relative to the innermost frame, before the
  ;; instruction consumes any operands. Use the original opcode throughout:
  ;; the flow decoder normalizes distinct branches and tail calls.
  (let ((stack (make-array 16 :adjustable t :fill-pointer 0)))
    (vector-push (make-module-if-frame :height 0 :outputs (aref signature 5) :level 0) stack)
    (loop for inst across ops for i from 0 for code = (aref body (native-op-start inst))
          for frame = (aref stack (1- (length stack))) do
      (funcall visit i code frame stack)
      (case code
        ((#x02 #x03 #x04 #x1f)
         (multiple-value-bind (inputs outputs) (module-if-signature body (native-op-start inst) types)
           ;; On any path reaching its continuation, a validated nested frame
           ;; consumes exactly its signature inputs and produces its results.
           (module-if-step frame (+ inputs (if (= code #x04) 1 0)) outputs)
           (let ((child (make-module-if-frame :opcode code :open i :inputs inputs
                                               :outputs outputs :height inputs)))
             (when opening (setf (aref opening i) child))
             (vector-push-extend child stack))))
        (#x05 (setf (module-if-frame-height frame) (module-if-frame-inputs frame)))
        (#x0b (setf (module-if-frame-close (vector-pop stack)) i))
        ((#x00 #x08 #x0a #x0c #x0e #x0f #x12 #x13 #x15)
         ;; No direct fallthrough. Do not use a polymorphic operand stack.
         (setf (module-if-frame-height frame) nil))
        ((#x0d #xd6) (module-if-step frame 1 0))
        (#xd5 (module-if-step frame 1 1))
        (otherwise
         (if (and (= code #xfb) (= (native-op-code inst) #x0d))
             (module-if-step frame 1 1) ; br_on_cast / br_on_cast_fail
             (multiple-value-bind (consumed produced) (native-op-stack inst)
               (module-if-step frame consumed produced))))))
    (unless (zerop (length stack)) (unsupported-wasm-optimization))))

(defun module-if-label-arity (target)
  (if (eql (module-if-frame-opcode target) #x03)
      (module-if-frame-inputs target) (module-if-frame-outputs target)))

(defun module-terminal-branches (body signature types functions)
  (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
         (ops (module-read-body body signature types functions *native-module-stack-effects* nil nil nil nil))
         (edits nil))
    (labels ((start (i) (native-op-start (aref ops i)))
             (code (i) (aref body (start i)))
             (arg (i) (native-op-argument (aref ops i)))
             (payload (frame)
               (if (module-if-frame-open frame)
                   (multiple-value-bind (in out params results)
                       (module-if-signature body (start (module-if-frame-open frame)) types)
                     (declare (ignore in out))
                     (if (eql (module-if-frame-opcode frame) #x03) params results))
                   (aref signature 2)))
             (invertible (frame target)
               ;; BR_IF re-pushes its target's declared payload types. On
               ;; fallthrough they must not widen a reference in the result.
               (let ((n (module-if-label-arity target)))
                 (or (zerop n)
                     (and (<= n (module-if-frame-outputs frame) 64)
                          (equal (payload target) (last (payload frame) n)))))))
      (module-map-if-frames body signature types ops
        (lambda (i opcode frame stack)
          ;; An explicit transfer can discard extra operands. Fallthrough
          ;; must leave exactly this frame's results, after consuming the
          ;; condition. A loop's label leads to its header, never its exit.
          (when (and (case opcode
                       (#x0f (null (module-if-frame-opcode frame)))
                       ((#x0c #x0d) (and (zerop (arg i)) (not (eql (module-if-frame-opcode frame) #x03)))))
                     (eql (module-if-frame-height frame)
                          (+ (module-if-frame-outputs frame) (if (= opcode #x0d) 1 0))))
            (let ((next (1+ i)))
              (cond
                ((member (code next) '(#x05 #x0b))
                 (push (list (start i) (start next) (when (= opcode #x0d) '(#x1a))) edits))
                ;; BR_IF 0, BR n becomes a conditional transfer on false.
                ((and (= opcode #x0d) (= (code next) #x0c) (plusp (arg next))
                      (member (code (+ i 2)) '(#x05 #x0b))
                      (invertible frame (aref stack (- (length stack) 1 (arg next)))))
                 (let* ((test (code (1- i))) (inverse (module-if-inverse test)))
                   (push (list (start (if (or inverse (= test #x45)) (1- i) i)) (start (+ i 2))
                               (cond (inverse (list inverse #x0d))
                                     ((= test #x45) '(#x0d))
                                     (t '(#x45 #x0d)))
                               (arg next)) edits)))))))))
    (module-write-control-edits body (nreverse edits))))

(defun module-reconstruct-ifs (body signature types functions mode)
  (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
         (pending nil) (labels (make-hash-table))
         (ops (module-read-body body signature types functions *native-module-stack-effects* nil
                (lambda (code arg start end)
                  (declare (ignore code arg end))
                  (when pending (setf (gethash start labels) (nreverse pending) pending nil)))
                (lambda (depth from to) (push (list depth from to) pending)) nil))
         (count (length ops))
         (opening (make-array count :initial-element nil))
         (owners (make-array count))
         (before (make-array count))
         (alternates (when (eq mode :joins) (make-hash-table :test 'eq)))
         (extensions 0)
         (actions (make-hash-table)) (edits nil)
         (stack (make-array 16 :adjustable t :fill-pointer 0)))
    (labels ((op (i) (aref ops i))
             (code (i) (aref body (native-op-start (op i))))
             (join-exit-p (jump inner join)
               (and (eql (module-if-frame-opcode join) #x02)
                    (zerop (module-if-frame-inputs join))
                    (= (code jump) #x0c) (eql (native-op-argument (op jump)) 1)
                    (eq (aref owners jump) inner)
                    (eql (aref before jump) (module-if-frame-outputs join))))
             (edit (i &optional bytes)
               (push (list (native-op-start (op i)) (native-op-end (op i)) bytes) edits))
             (enter (frame)
               (setf (module-if-frame-level frame) (length stack))
               (vector-push-extend frame stack)))
      (module-map-if-frames body signature types ops
        (lambda (i code frame stack)
          (setf (aref owners i) frame (aref before i) (module-if-frame-height frame))
          (when (and alternates (= code #x05)) (setf (gethash frame alternates) t))
          ;; TRY_TABLE catches are read in the enclosing label scope; ordinary
          ;; branches use the same scope as their instruction. Record identities.
          (dolist (ref (gethash (native-op-start (op i)) labels))
            (let ((target (aref stack (- (1- (length stack)) (first ref)))))
              (unless (module-if-frame-first-use target) (setf (module-if-frame-first-use target) i))
              (incf (module-if-frame-uses target))
              (setf (first ref) target))))
        opening)
      ;; Even deeply overlapping prefixes cost one candidate check per frame.
      ;; A taken branch can discard surplus operands at either original label.
      ;; Require the exact test and result heights before making it fall through.
      (loop for inner across opening when (and inner (zerop (module-if-frame-inputs inner))
                                              (zerop (module-if-frame-outputs inner))) do
        (let* ((open (module-if-frame-open inner)) (join (aref owners open))
               (test (module-if-frame-first-use inner)) (close (module-if-frame-close inner))
               (jump (1- close)))
          (when (and (= (module-if-frame-opcode inner) #x02)
                     test (< test jump)
                     (eq (aref owners test) inner) (= (code test) #x0d)
                     (eql (aref before test) 1))
            (cond
              ((eq mode :single-arm)
               ;; BLOCK P BR_IF 0 X END becomes P EQZ IF X END. The test
               ;; is the first use. Later exits keep the same label and END.
               (setf (gethash open actions) :drop (gethash test actions) inner))
              ((and (= (module-if-frame-uses inner) 1)
                    (join-exit-p jump inner join)
                    (= open (1+ (module-if-frame-open join)))
                    ;; Until the new IF opens, the join label does not exist.
                    (> (module-if-frame-first-use join) test))
               (setf (gethash (module-if-frame-open join) actions) :drop
                     (gethash open actions) :drop (gethash jump actions) :drop
                     (gethash close actions) :else (gethash test actions) join))))
          ;; BLOCK P IF X BR 1 END Y END becomes P IF X ELSE Y END with
          ;; the block's exact result tuple. A transfer to the old IF would
          ;; have to enter Y. The new label instead exits the whole join.
          (when (and (eq mode :joins) (= (module-if-frame-opcode inner) #x04)
                     (not (gethash inner alternates)) (not test)
                     (eql (aref before open) 1)
                     (join-exit-p jump inner join))
            (let* ((start (module-if-frame-open join)) (end (module-if-frame-close join))
                   (extra (gethash end actions))
                   (replace (> (module-if-frame-first-use join) open)))
              ;; Earlier targets retain the parent. Additional siblings nest
              ;; inside ELSE, costing an END and a copy of the signature.
              ;; Cap added nesting across the entire body. An integer at END
              ;; counts extra closures and distinguishes this rewrite from
              ;; an overlapping two-block reconstruction.
              (when (and (or (not (gethash start actions)) (integerp extra))
                         (or replace (and (< extensions 64)
                                          (= (- (native-op-end (op start)) (native-op-start (op start))) 2))))
                (if replace (setf (gethash start actions) :drop) (incf extensions))
                (setf (gethash end actions) (if replace 0 (1+ (or extra 0)))
                      (gethash open actions) join (gethash jump actions) :drop
                      (gethash close actions) :else))))))
      (when (zerop (hash-table-count actions)) (return-from module-reconstruct-ifs body))
      (enter (aref owners 0))
      (loop for i below count for action = (gethash i actions) do
        (cond
          ((eq action :drop) (edit i))
          ((eq action :else) (edit i '(#x05)))
          ((integerp action)
           (when (plusp action) (edit i (make-list (1+ action) :initial-element #x0b)))
           (dotimes (j (1+ action)) (vector-pop stack)))
          (action
           (let* ((open (op (module-if-frame-open action)))
                  (signature (subseq body (1+ (native-op-start open)) (native-op-end open)))
                  (header (cons #x04 (coerce signature 'list))))
             (cond
               ((= (code i) #x04)
                (edit i header)
                (enter (if (> (module-if-frame-first-use action) i) action (aref opening i))))
               (t
                (let* ((previous (1- i)) (last (code previous)) (inverse (module-if-inverse last)))
                  (cond ((= last #x45) (edit previous))
                        (inverse (edit previous (list inverse)))
                        (t (push #x45 header)))
                  (edit i header))
                (enter action)))))
          (t
           (dolist (ref (gethash (native-op-start (op i)) labels))
             (destructuring-bind (target from to) ref
               (let ((level (module-if-frame-level target)))
                 (unless (and (< level (length stack)) (eq (aref stack level) target))
                   (unsupported-wasm-optimization))
                 (let ((depth (- (1- (length stack)) level)))
                   (unless (= depth (native-read-uleb body from))
                     (push (list from to nil depth) edits))))))
           (cond ((aref opening i) (enter (aref opening i)))
                 ((= (code i) #x0b) (vector-pop stack))))))
      (unless (zerop (length stack)) (unsupported-wasm-optimization))
      ;; Events follow instruction order, including multi-target immediates.
      (module-write-control-edits body (nreverse edits)))))

(defun module-local-types (body signature)
  (let* ((input (wasm-input body)) (count (aref signature 4)) (locals nil))
    (when (> count 1024) (return-from module-local-types nil))
    (dotimes (i (module-uleb input))
      (let ((size (module-uleb input)) (type (module-value-type input)))
        ;; Bound declaration expansion and the search for equal type groups.
        (when (> (incf count size) 1024) (return-from module-local-types nil))
        (dotimes (j size) (push type locals))))
    (values (coerce (append (aref signature 1) (nreverse locals)) 'vector)
            (wasm-input-position input))))

(defun module-merge-local-sets (body signature types functions)
  ;; A branch to the IF itself could skip the assignment. All other
  ;; transfers still bypass it. Both fallthroughs write the same slot,
  ;; with only the END between computing its value and storing it.
  (let ((locals (module-local-types body signature)) (stores (make-hash-table)) (edits nil))
    (unless (plusp (length locals)) (return-from module-merge-local-sets body))
    ;; Visit children first. A synthetic store after END has no original
    ;; span and need only be emitted if its parent does not absorb it.
    (dolist (frame (module-control-frames body signature types functions stores))
      (let ((separator (module-control-frame-separator frame))
            (close (module-control-frame-close-start frame)))
        (when (and separator (module-control-frame-void-p frame)
                   (not (module-control-frame-targeted-p frame)))
          (let* ((left (gethash separator stores)) (right (gethash close stores))
                 (index (car left)))
            (when (and index (eql index (car right))
                       ;; The new result replaces a void type byte and one SET.
                       (< (length (aref locals index)) (+ 2 (wasm-u32-width index))))
              (push (list (1+ (module-control-frame-start frame))
                          (module-control-frame-open-end frame) (aref locals index)) edits)
              (when (cdr left) (push (list (cdr left) separator) edits))
              (when (cdr right) (push (list (cdr right) close) edits))
              (remhash separator stores)
              (remhash close stores)
              (setf (gethash (module-control-frame-close-end frame) stores) (list index)))))))
    (maphash (lambda (end store)
               (unless (cdr store)
                 (push (list (1- end) end '(#x0b #x21) (car store)) edits)))
             stores)
    (module-write-control-edits body (sort edits #'< :key #'first))))

(defun module-terminal-op-p (opcode)
  (member opcode '(#x00 #x08 #x0a #x0c #x0e #x0f #x12 #x13 #x15)))

(defun module-straight-op-p (body p)
  ;; No interior control or label operands, including null branches and casts.
  (let ((opcode (aref body p)))
    (not (or (module-terminal-op-p opcode)
             (member opcode '(#x02 #x03 #x04 #x05 #x0b #x0d #x1f #xd5 #xd6))
             (and (= opcode #xfb) (member (native-read-uleb body (1+ p)) '(24 25)))))))

(defun module-common-if-prefixes (body signature types functions)
  ;; Both arms execute the same instructions after computing the predicate.
  ;; Run them once with that predicate still on the stack. The prefix must
  ;; supply all its own operands and leave no results, even for an IF with
  ;; parameters. No label, handler or control transfer crosses the move.
  (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
         (ops (module-read-body body signature types functions *native-module-stack-effects*
                                nil nil nil nil))
         (edits nil))
    (multiple-value-bind (ends elses) (native-control-matches ops)
      (loop for op across ops for i from 0 for separator = (aref elses i)
            when separator do
        (let ((open (native-op-start op)) (left (native-op-end op))
              (right (native-op-end (aref ops separator))) (height 0) (size 0))
          (loop for j from (1+ i) below separator
                for k from (1+ separator) below (aref ends i)
                for x = (aref ops j) for y = (aref ops k)
                while (and (module-straight-op-p body (native-op-start x))
                           (not (mismatch body body
                                          :start1 (native-op-start x) :end1 (native-op-end x)
                                          :start2 (native-op-start y) :end2 (native-op-end y))))
                do (multiple-value-bind (consumed produced) (native-op-stack x)
                     (when (> consumed height) (return))
                     (incf height (- produced consumed))
                     (when (zerop height) (setf size (- (native-op-end x) left)))))
          ;; Straight prefixes cannot contain a nested IF, so these spans
          ;; are disjoint even when several enclosing arms also match.
          (when (plusp size)
            (push (list open (+ left size)
                        (nconc (coerce (subseq body left (+ left size)) 'list)
                               (coerce (subseq body open left) 'list))) edits)
            (push (list right (+ right size)) edits)))))
    (module-write-control-edits body (sort edits #'< :key #'first))))

(defun module-move-terminal-tails (body signature types functions)
  ;; BLOCK P, BLOCK F, ... BR[_IF] F ... terminal, END F, tail, END P.
  ;; Move a terminal tail to its sole entry. Adjacent void openings prove
  ;; that the tail supplies all its own operands. Its final transfer discards
  ;; any surplus that the original branch would have dropped at END F.
  (unless (and (find #x02 body) (or (find #x0c body) (find #x0d body)))
    (return-from module-move-terminal-tails body))
  (let ((prior (make-array (length body))) (previous nil)
        (sites (make-hash-table)) (handlers nil)
        (incoming (make-hash-table)) (links (make-hash-table))
        (moves nil) (edits nil))
    (labels ((observe (opcode start scope)
               (setf (aref prior start) previous previous start)
               (case opcode
                 (#x1f (push start handlers))
                 (#x0b (when (eql (module-control-frame-opcode scope) #x1f) (pop handlers)))
                 ((#x02 #x0c #x0d) (setf (gethash start sites) handlers))))
             (void-block-p (frame)
               (and (eql (module-control-frame-opcode frame) #x02)
                    (module-control-frame-void-p frame)))
             (terminal-before-p (end)
               (module-terminal-op-p (aref body (aref prior end)))))
      (multiple-value-bind (frames references)
          (module-control-frames body signature types functions nil #'observe)
        ;; Count every label use, including catches and table entries. Only
        ;; an actual BR or BR_IF with the same handler stack can be the entry.
        (loop for ref in references for target = (fifth ref) do
          (setf (gethash (first ref) links) ref
                (gethash target incoming) (if (gethash target incoming) :many ref)))
        (setf frames (nreverse frames))
        (loop for frame in frames for parent = (module-control-frame-parent frame)
              for ref = (gethash frame incoming)
              for jump = (and (consp ref) (1- (first ref)))
              for open = (module-control-frame-start frame)
              when (and jump (void-block-p frame) (void-block-p parent)
                        (= open (module-control-frame-open-end parent))
                        (member (aref body jump) '(#x0c #x0d))
                        (eq (gethash jump sites :missing) (gethash open sites))
                        (terminal-before-p (module-control-frame-close-start frame))) do
          (let* ((start (module-control-frame-close-end frame))
                 (stop (module-control-frame-close-start parent))
                 (tail (aref prior stop))
                 (branch (and (= (aref body tail) #x0c) (gethash (1+ tail) links))))
            ;; Parent-first selection excludes chains. If a final BR was
            ;; already selected as an entry its label is absent from LINKS.
            (when (and (< start stop) (terminal-before-p stop)
                       (/= (aref body tail) #x0e)
                       (or (/= (aref body tail) #x0c) branch)
                       (loop for p = (aref prior tail) then (aref prior p) while (>= p start)
                             always (module-straight-op-p body p)))
              (setf (module-control-frame-replacement frame) parent)
              (remhash (first ref) links)
              (when branch (remhash (first branch) links))
              (push (list open (module-control-frame-open-end frame)) edits)
              (push (list (module-control-frame-close-start frame) stop) edits)
              (push (list ref start stop branch) moves))))
        (unless moves (return-from module-move-terminal-tails body))
        (module-control-levels frames)
        (loop for (ref start stop branch) in moves
              for jump = (1- (first ref)) for conditional = (= (aref body jump) #x0d) do
          ;; The copied BR still targets the same enclosing frame. Only
          ;; this reference sees the extra level of a synthetic void IF.
          (let ((replacement
                  (with-wasm-bytes
                    (when conditional (wasm-byte #x04) (wasm-byte #x40))
                    (wasm-append body start (if branch (first branch) stop))
                    (when branch
                      (wasm-u32 (+ (if conditional 1 0)
                                   (- (module-control-frame-level (fourth ref))
                                      (module-control-frame-level (fifth branch))))))
                    (when conditional (wasm-byte #x0b)))))
            (push (list jump (second ref) (coerce replacement 'list)) edits)))
        (let* ((retained (loop for ref in references when (gethash (first ref) links) collect ref))
               (out (module-write-retargeted-edits body retained edits)))
          (if (< (length out) (length body)) out body))))))

(defun module-place-terminal-tails (body header last guard groups roots edits)
  ;; A shared tail follows a new void BLOCK enclosing the original code.
  ;; Select disjoint groups, innermost first. Only the first can also take
  ;; natural fallthrough, and only the last RETURN can become implicit.
  (let ((taken (make-array (1+ last) :element-type 'bit :initial-element 0))
        (tails nil) (implicit nil))
    (loop for level below 16
          for best = 0 for winner = nil for natural = nil
          ;; All label operands targeting the function cross each new block.
          for growth = (loop for (nil nil nil depth) in roots
                             for old = (+ depth level)
                             sum (- (wasm-u32-width (1+ old)) (wasm-u32-width old))) do
      (loop for (bytes returns . sites) in groups do
        (let ((gain (- (if returns 1 0) (if implicit 1 0) growth 3 (length bytes)))
              (available nil) (fallthrough nil))
          (loop for site in sites for (i from end opcode depth) = site
                when (and (zerop (sbit taken i)) (or opcode (zerop level))) do
            (let ((saving (- end from (if opcode (1+ (wasm-u32-width (+ depth level))) 0))))
              (when (plusp saving)
                (unless opcode (setf fallthrough t))
                (incf gain saving)
                (push site available))))
          (when (and (zerop level) guard (not fallthrough)) (decf gain))
          ;; Give the one fallthrough slot to a profitable match if possible.
          (when (and (cdr available) (plusp gain)
                     (if (eq natural fallthrough) (> gain best) fallthrough))
            (setf natural fallthrough best gain winner (list bytes returns available)))))
      (unless winner (return))
      (destructuring-bind (bytes returns sites) winner
        (setf implicit returns)
        (push bytes tails)
        ;; Straight runs ending in distinct transfers cannot overlap.
        (loop for (i from end opcode depth) in sites do
          (setf (sbit taken i) 1)
          (unless opcode (setf guard nil))
          (push (list from end opcode (when opcode (+ depth level))) edits))))
    (dolist (ref roots)
      (when (or tails (third ref))
        (incf (fourth ref) (length tails))
        (push ref edits)))
    (let ((inner (module-write-control-edits body (sort edits #'< :key #'first))))
      (unless tails
        (return-from module-place-terminal-tails (if (< (length inner) (length body)) inner body)))
      (let ((out (with-wasm-bytes
                   (wasm-append inner 0 header)
                   (loop repeat (length tails) do (wasm-byte #x02) (wasm-byte #x40))
                   (wasm-append inner header (1- (length inner)))
                   (when guard (wasm-byte #x0f))
                   (loop for (tail . more) on (nreverse tails) do
                     (wasm-byte #x0b)
                     (wasm-append tail 0 (- (length tail) (if (and implicit (null more)) 1 0))))
                   (wasm-byte #x0b))))
        (if (< (length out) (length body)) out body)))))

(defun module-share-terminal-tails (body signature types functions)
  (multiple-value-bind (locals header) (module-local-types body signature)
    (unless locals (return-from module-share-terminal-tails body))
    (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
           (references nil)
           (ops (module-read-body body signature types functions *native-module-stack-effects* nil nil
                  (lambda (depth from to) (push (list from to nil depth) references)) nil))
           (last (1- (length ops))) (results (aref signature 5)) (handlers 0)
           (index (make-hash-table :test 'equalp)) (groups nil) (roots nil) (edits nil))
      (labels ((start (i) (native-op-start (aref ops i)))
               (end (i) (native-op-end (aref ops i)))
               (code (i) (aref body (start i)))
               (whole-if (frame j i)
                 ;; The entire arm is straight through the transfer, so
                 ;; neither ELSE nor a reference to this label can intervene.
                 (and (eql (module-if-frame-opcode frame) #x04)
                      (zerop (module-if-frame-inputs frame)) (zerop (module-if-frame-outputs frame))
                      (= j (1+ (module-if-frame-open frame))) (= (code (1+ i)) #x0b)))
               (direct (i frame stack)
                 (when (and (member (code i) '(#x0c #x0f)) (whole-if frame i i))
                   (let ((depth (if (= (code i) #x0f) (1- (length stack))
                                    (native-op-argument (aref ops i)))))
                     (when (and (plusp depth)
                                (zerop (module-if-label-arity (aref stack (- (length stack) 1 depth)))))
                       (1- depth)))))
               (offer (i j frame depth fall)
                 (let ((key (subseq body (start j) (end i))))
                   ;; Key natural fallthrough as an explicit RETURN.
                   (when (= i last) (setf (aref key (1- (length key))) #x0f))
                   (let ((group (gethash key index)))
                     (unless group
                       (when (>= (hash-table-count index) 4096) (return-from offer))
                       (setf group (list key (or (= i last) (= (code i) #x0f))) (gethash key index) group))
                     (when (and (cddr group) (null (cdddr group))) (push group groups))
                     (push (cond (fall (list i (start j) (start last) nil nil))
                                 ((whole-if frame j i)
                                  (list i (start (1- j)) (end (1+ i)) '(#x0d) (1- depth)))
                                 (t (list i (start j) (end i) '(#x0c) depth)))
                           (cddr group)))))
               (scan (i frame depth needed)
                 ;; Walk back to every self-contained suffix. An excess
                 ;; result here would survive below the terminal operands.
                 ;; A final transfer can enter the shared tail without BR
                 ;; only if removing the suffix leaves an empty stack.
                 (loop with fall = (and (>= i (1- last)) (eql (module-if-frame-height frame) needed))
                       for j downfrom i to 0 repeat 41 while (<= (- (end i) (start j)) 128) do
                   (when (< j i)
                     (unless (module-straight-op-p body (start j)) (return))
                     ;; A nondefaultable local initialized inside the new
                     ;; block need not be definitely initialized after END.
                     (when (= (code j) #x20)
                       (let ((slot (native-op-argument (aref ops j))))
                         (when (and (>= slot (aref signature 4)) (= (car (aref locals slot)) #x64))
                           (return))))
                     (multiple-value-bind (in out) (native-op-stack (aref ops j))
                       (when (> out needed) (return))
                       (incf needed (- in out))))
                   (when (and (zerop needed) (or (< j i) (not (member (code i) '(#x0b #x0f)))))
                     (offer i j frame depth fall)))))
        (setf references (nreverse references))
        (module-map-if-frames body signature types ops
          (lambda (i opcode frame stack)
            (let ((depth (1- (length stack))) (jump (direct i frame stack)))
              ;; Catches use the enclosing depth before TRY_TABLE opens.
              ;; A whole IF replacement owns its BR immediate as well.
              (loop while (and references (< (caar references) (end i))) do
                (let ((ref (pop references)))
                  (when (and (not jump) (= (fourth ref) depth)) (push ref roots))))
              (cond (jump
                     (let ((edit (list (start (1- i)) (end (1+ i)) '(#x0d) jump)))
                       (if (= jump (1- depth)) (push edit roots) (push edit edits))))
                    ((= opcode #x1f) (incf handlers))
                    ((and (= opcode #x0b) (eql (module-if-frame-opcode frame) #x1f)) (decf handlers))
                    ((zerop handlers)
                     (case opcode
                       (#x00 (scan i frame depth 0))
                       (#x0a (scan i frame depth 1))
                       (#x0f (scan i frame depth results))
                       ;; Tail transfers consume the arguments and any
                       ;; selector, with no results in the current frame.
                       ((#x12 #x13 #x15) (scan i frame depth (native-op-stack (aref ops i))))
                       (#x0b (when (and (= i last) (eql (module-if-frame-height frame) results))
                               (scan i frame depth results)))))))))
        (if (or groups roots edits)
            (module-place-terminal-tails body header last
              (and (plusp last) (not (module-terminal-op-p (code (1- last))))) groups roots edits)
            body)))))

(defun module-dispatch-header (scope get)
  ;; Restarting the loop must do nothing except read the selector and
  ;; dispatch. Every arm begins at the same empty operand stack boundary.
  (loop for frame = scope then (module-control-frame-parent frame)
        while (and (module-control-frame-void-p frame)
                   (= get (module-control-frame-open-end frame)))
        do (case (module-control-frame-opcode frame)
             (#x03 (return frame))
             (#x02 (setf get (module-control-frame-start frame)))
             (otherwise (return nil)))))

(defun module-thread-states-once (body signature types functions)
  (let ((table nil) (selector nil) (scope nil) (previous nil)
        (prior (make-hash-table)) (accesses nil) (handlers nil))
    (labels ((decline () (return-from module-thread-states-once body))
             (op (p) (when p (aref body p)))
             (before (p) (gethash p prior))
             (operand (p) (native-read-uleb body (1+ p)))
             (observe (code p frame)
               (case code
                 (#x0e
                  (unless (and (null table) (eql (op previous) #x20)) (decline))
                  (setf table p selector previous scope frame))
                 (#x1f (push p handlers))
                 ((#x20 #x21 #x22) (push p accesses)))
               (setf (gethash p prior) previous previous p))
             (terminal (p) (module-terminal-op-p (op p))))
      (multiple-value-bind (frames references)
          (module-control-frames body signature types functions nil #'observe)
        (let* ((header (and table (module-dispatch-header scope selector)))
               (end (and header (module-control-frame-close-start scope)))
               (pc (and header (operand selector))))
          (unless (and header (eql (before end) table) (>= pc (aref signature 4))
                       (notany (lambda (p) (< table p (module-control-frame-close-start header)))
                               handlers))
            (decline))
          (let* ((size (operand table))
                 (unique (make-array size :initial-element nil))
                 (index (make-array size :initial-element nil))
                 (stores (make-hash-table)) (targets (make-hash-table))
                 (branches (make-hash-table)) (links (make-hash-table))
                 (used (make-hash-table)) (arms nil) (moves nil) (edits nil))
            ;; The selector starts at zero. No aliases, reads outside the
            ;; table, or computed writes can observe the renumbering.
            (dolist (p accesses)
              (when (and (/= p selector) (= pc (operand p)))
                (unless (and (= (op p) #x21) (eql (op (before p)) #x41)) (decline))
                (let ((id (native-read-sleb body (1+ (before p)))))
                  (unless (< -1 id size) (decline))
                  (setf (gethash p stores) id
                        (aref unique id) (if (aref unique id) :many p)))))
            (module-control-levels (nreverse frames))
            ;; References arrive in reverse order, including the default.
            (loop for ref in references for (p nil nil nil dest) = ref do
              (incf (gethash dest targets 0))
              (setf (gethash p links) ref)
              (cond ((< table p end)
                     (unless (and (eql (module-control-frame-opcode dest) #x02)
                                  (> (module-control-frame-start dest) (module-control-frame-start header)))
                       (decline))
                     (push ref arms))
                    ((and (eql (module-control-frame-opcode dest) #x03)
                          (< (module-control-frame-start dest) table (module-control-frame-close-start dest)))
                     ;; Reentry via an outer loop must reset the selector
                     ;; too, even after an exception bypasses a moved write.
                     (let ((store (before (1- p))))
                       (unless (and (gethash store stores) (= (op (1- p)) #x0c)) (decline))
                       (when (eq dest header) (setf (gethash store branches) ref))))))
            (unless (= (length arms) (1+ size)) (decline))
            (flet ((straight-p (start stop)
                     (loop for p = (before stop) then (before p) while (>= p start)
                           always (and (not (gethash p stores)) (module-straight-op-p body p)))))
              ;; Move only toward later offsets and reserve both endpoints
              ;; of a redispatch, so a round has disjoint edits. The terminal
              ;; discards any surplus operands at the new site.
              (loop for ref in arms for id below size
                    for arm = (fifth ref) for parent = (module-control-frame-parent arm)
                    for start = (module-control-frame-close-end arm)
                    for stop = (module-control-frame-close-start parent)
                    for store = (aref unique id) for edge = (gethash store branches)
                    for tail = (before stop)
                    when (and (plusp id) edge (< start stop store) (not (gethash store used))
                              (= 1 (gethash arm targets)) (terminal (before (1- start))) (terminal tail))
                      do
                        (let* ((branch (and (= (op tail) #x0c) (gethash (1+ tail) links)))
                               (dest (fifth branch))
                               (next (and (eq dest header) (before tail)))
                               ;; A forward exit must still enclose the new site.
                               (depth (and dest (eql (module-control-frame-opcode dest) #x02)
                                           (> (module-control-frame-close-start dest) store)
                                           (- (module-control-frame-level (fourth edge))
                                              (module-control-frame-level dest)))))
                          (when (and (or (null branch) depth (and next (not (gethash next used))))
                                     (straight-p start (if next (before next) tail)))
                            (setf (aref index id) :removed (gethash store used) t)
                            (when next (setf (gethash next used) t))
                            (push (list start stop) edits)
                            (push (list (first ref) (second ref)) edits)
                            (push (list store edge start stop tail next depth) moves)))))
            (unless moves (decline))
            (let ((count 0))
              (dotimes (id size)
                (unless (aref index id) (setf (aref index id) count) (incf count)))
              (push (list (1+ table) (first (car arms)) nil count) edits))
            (flet ((constant (id)
                     (let ((new (aref index id)))
                       (unless (integerp new) (decline))
                       (coerce (with-wasm-bytes (wasm-integer new)) 'list))))
              (loop for (store edge start stop tail next depth) in moves do
                ;; Redispatch can reuse the incoming SET and BR. Otherwise
                ;; replace both, adjusting the final BR depth when present.
                (if next
                    (push (list (before store) store
                                (append (coerce (subseq body start (before next)) 'list)
                                        (constant (gethash next stores)))) edits)
                    (push (list (before store) (second edge)
                                (coerce (subseq body start (if depth (1+ tail) stop)) 'list)
                                depth) edits)))
              (maphash (lambda (p id)
                         (unless (or (gethash p used) (eql id (aref index id)))
                           (push (list (before p) p (constant id)) edits))) stores))
            (module-write-control-edits body (sort edits #'< :key #'first))))))))

(defun module-thread-states (body signature types functions)
  (when (and (find #x0e body) (find #x03 body))
    ;; Recompute label counts and entry proofs after each shrinking round.
    (loop repeat 4 for out = (module-thread-states-once body signature types functions)
          while (< (length out) (length body))
          do (setf body (module-untargeted-scopes out signature types functions))))
  body)

(defstruct module-backedge slot store branch call from to handler)

(defun module-loop-stores (body signature types functions)
  (unless (find #x03 body) (return-from module-loop-stores body))
  (let ((locals (module-local-types body signature))
        (branches (make-hash-table)) (groups (make-hash-table)) (expanded (make-hash-table))
        (previous nil) (older nil) (oldest nil) (handlers nil) (edits nil))
    (unless (plusp (length locals)) (return-from module-loop-stores body))
    (labels ((observe (opcode start scope)
               (cond ((= opcode #x1f) (push start handlers))
                     ((and (= opcode #x0b) (eql (module-control-frame-opcode scope) #x1f))
                      (pop handlers))
                     ((and (= opcode #x0c) previous (= (aref body previous) #x21))
                      ;; A void call can cross only a constant or the empty
                      ;; sequence before SET. No reads, traps or other effects.
                      (let* ((constant (and older (member (aref body older)
                                                          '(#x41 #x42 #x43 #x44 #xd0 #xd2))))
                             (from (if constant oldest older))
                             (call (and from (= (aref body from) #x10)
                                        (native-read-uleb body (1+ from))))
                             (type (and call (aref types (aref functions call)))))
                        (setf (gethash (1+ start) branches)
                              (make-module-backedge
                                :slot (native-read-uleb body (1+ previous))
                                :store previous :branch start :handler (car handlers)
                                :from from :to (if constant older previous)
                                :call (and type (zerop (aref type 4)) (zerop (aref type 5)) call))))))
               (psetf oldest older older previous previous start))
             (share (frame group slot)
               (let* ((start (module-control-frame-start frame))
                      (close (module-control-frame-close-start frame))
                      (first (car group)) (call (module-backedge-call first))
                      (move (and call (every (lambda (edge)
                                              (and (eql call (module-backedge-call edge))
                                                   (< (or (module-backedge-handler edge) -1) start)))
                                            group)))
                      (type (aref locals slot))
                      (tail (append (when move
                                      (coerce (subseq body (module-backedge-from first)
                                                          (module-backedge-to first)) 'list))
                                    (coerce (subseq body (module-backedge-store first)
                                                        (module-backedge-branch first)) 'list))))
                 ;; Price the wrappers first, then check actual retargeted
                 ;; label widths across the whole body after nesting changes.
                 (when (> (* (1- (length group)) (length tail)) (+ 9 (length type)))
                   ;; The typed inner block takes the old loop label's place.
                   ;; BR carries the top value and discards any surplus below
                   ;; it. Normal fallthrough skips the shared tail via BR 2.
                   (setf (gethash frame expanded) t)
                   (push (list start (module-control-frame-open-end frame)
                               (append '(#x02 #x40 #x03 #x40 #x02) type)) edits)
                   (push (list close (1+ close)
                               (append '(#x0c 2 #x0b) tail '(#x0c 0 #x0b #x0b))) edits)
                   (dolist (edge group)
                     (push (list (module-backedge-store edge) (module-backedge-branch edge)) edits)
                     (when move
                       (push (list (module-backedge-from edge) (module-backedge-to edge)) edits)))))))
      (multiple-value-bind (frames references)
          (module-control-frames body signature types functions nil #'observe)
        ;; Any other incoming transfer, including a catch or table entry,
        ;; contributes NIL and vetoes the entire group.
        (loop for (at nil nil nil target) in references
              when (and (eql (module-control-frame-opcode target) #x03)
                        (module-control-frame-void-p target))
                do (push (gethash at branches) (gethash target groups)))
        (dolist (frame frames)
          (let* ((group (gethash frame groups))
                 (slot (and (car group) (module-backedge-slot (car group)))))
            (when (and slot (cdr group)
                       (every (lambda (edge) (and edge (= slot (module-backedge-slot edge)))) group))
              (share frame group slot))))
        (let ((out (module-retarget-scopes body frames references edits expanded)))
          (if (< (length out) (length body)) out body))))))

(defun module-write-local-layout (body header-end parameters local-types edits)
  ;; Only local operands have a fourth field in these edits. Include
  ;; surviving reference clears even if the slot has no remaining reads.
  (let* ((count (length local-types)) (frequency (make-array count :initial-element 0))
         (indices (make-array count)) (next parameters) (order nil) (groups nil))
    (dotimes (i parameters) (setf (aref indices i) i))
    (loop for edit in edits for index = (fourth edit) when (and index (>= index parameters)) do
      (when (zerop (aref frequency index)) (push index order))
      (incf (aref frequency index)))
    ;; Favor short indices, breaking ties by first use. Put each exact
    ;; encoded type in one declaration run, ranked by its busiest slot.
    (dolist (index (stable-sort (nreverse order) #'> :key (lambda (i) (aref frequency i))))
      (let* ((type (aref local-types index)) (group (assoc type groups :test #'equal)))
        (if group (push index (cdr group)) (push (list type index) groups))))
    (let ((header
            (with-wasm-bytes
              (wasm-u32 (length groups))
              (dolist (group (nreverse groups))
                (wasm-u32 (length (cdr group)))
                (mapc #'wasm-byte (car group))
                (dolist (index (nreverse (cdr group)))
                  (setf (aref indices index) next)
                  (incf next))))))
      (dolist (edit edits)
        (when (fourth edit) (setf (fourth edit) (aref indices (fourth edit)))))
      (let* ((declarations (list 0 header-end (coerce header 'list)))
             (result (module-write-control-edits body (cons declarations edits))))
        (if (<= (length result) (length body)) result body)))))

(defun module-compact-locals (body signature types functions)
  (multiple-value-bind (local-types header-end) (module-local-types body signature)
    (let ((parameters (aref signature 4)) (edits nil))
      (when (<= (length local-types) parameters) (return-from module-compact-locals body))
      (module-read-body body signature types functions nil nil
        (lambda (opcode index start end)
          (when (and (<= #x20 opcode #x22) (>= index parameters))
            (push (list (1+ start) end nil index) edits))))
      (module-write-local-layout body header-end parameters local-types (nreverse edits)))))

(defun rewrite-linked-wasm-control (bytes rewrite-body &optional eligible-p prepare)
  "Propose a body rewrite of validated, stripped and fully linked core code."
  (handler-case
      (let* ((sections (module-linked-code-sections bytes))
             (function-section (assoc 3 sections)) (code-section (assoc 10 sections)))
        (unless (and function-section code-section (assoc 1 sections))
          (return-from rewrite-linked-wasm-control bytes))
        (let* ((function-input (wasm-input (cdr function-section)))
               (count (module-uleb function-input))
               (functions (make-array count))
               (types (module-types (cdr (assoc 1 sections))))
               (code (wasm-input (cdr code-section)))
               (changed nil))
          (dotimes (i count)
            (setf (aref functions i) (module-uleb function-input)))
          (module-layout-check-end function-input)
          (unless (= (module-uleb code) count) (unsupported-wasm-optimization))
          ;; Derive any whole-module facts from this exact input, before edits.
          (when prepare (funcall prepare sections types functions))
          (setf (cdr code-section)
            (with-wasm-bytes
              (wasm-u32 count)
              (dotimes (i count)
                (let* ((body (module-span code (module-uleb code)))
                       (rewritten
                         (if (and eligible-p (not (funcall eligible-p i (length body))))
                             body
                             (handler-case
                                 (funcall rewrite-body body (aref types (aref functions i)) types functions)
                               (unsupported-wasm-optimization () body)))))
                  (unless (eq body rewritten) (setf changed t))
                  (wasm-u32 (length rewritten))
                  (wasm-append rewritten)))))
          (module-layout-check-end code)
          (if changed
              (let ((result (with-wasm-bytes
                              (wasm-append bytes 0 8)
                              (loop for (id . payload) in sections do
                                (module-write-section id payload)))))
                (if (< (length result) (length bytes))
                    (coerce result '(simple-array (unsigned-byte 8) (*)))
                    bytes))
              bytes)))
    (unsupported-wasm-optimization () bytes)))

(defun module-policy-body-test (policies budget)
  (lambda (index size)
    (let ((policy (module-packaging-policy policies index)))
      (when (and policy (<= size (min budget (module-policy-work-limit policy))))
        (decf budget size)
        t))))

(defun module-rewrite-policy-bodies (bytes policies pass &optional (budget 2000000) prepare)
  "Bound analysis of validated, stripped bodies before function index layout."
  (if (and policies (plusp budget))
      (rewrite-linked-wasm-control bytes pass (module-policy-body-test policies budget) prepare)
      bytes))

(defun module-reconstruct-linked-ifs (bytes policies &key (budget 2000000) (mode :joins))
  ;; :TWO-ARM joins paired blocks, :SINGLE-ARM turns a conditional exit
  ;; into an IF, and :JOINS accepts both paired blocks and existing IF arms
  ;; as sources of typed joins.
  (module-rewrite-policy-bodies bytes policies
    (lambda (body signature types functions)
      (module-reconstruct-ifs body signature types functions mode))
    budget))

(defun module-global-writers (code types functions budget)
  ;; In an import-free core, only a global write or a call out of the known
  ;; graph can change a global. Propagate both through *all* callers, including
  ;; cycles and tail calls. Unknown bodies count as writers even if protected.
  (when (<= (length code) budget)
    (let* ((input (wasm-input code)) (count (length functions))
           (callers (make-array count :initial-element nil))
           (writes (make-array count :element-type 'bit :initial-element 0))
           (pending nil))
      (flet ((mark (i)
               (when (zerop (sbit writes i))
                 (setf (sbit writes i) 1)
                 (push i pending))))
        (unless (= (module-uleb input) count) (unsupported-wasm-optimization))
        (dotimes (i count)
          (let ((body (module-span input (module-uleb input))))
            (handler-case
                (module-read-body body (aref types (aref functions i)) types functions nil nil
                  (lambda (opcode argument start end)
                    (declare (ignore start end))
                    (case opcode
                      ((#x10 #x12) (push i (aref callers argument)))
                      ((#x11 #x13 #x14 #x15 #x24) (mark i)))))
              (unsupported-wasm-optimization () (mark i)))))
        (module-layout-check-end input)
        (loop while pending do
          (dolist (caller (aref callers (pop pending))) (mark caller))))
      writes)))

(defun module-check-flow-depth (depth start end)
  (declare (ignore start end))
  ;; Bound label lookup and distinct BR_TABLE targets before building the CFG.
  (when (> depth 1024) (unsupported-wasm-optimization)))

(defun module-handler-targets (ops)
  ;; MODULE-READ-BODY retains catch depths in the enclosing label scope.
  ;; A loop resumes at its header, other frames after END, and a transfer
  ;; to the implicit function label has no local continuation.
  (let ((ends (native-control-matches ops)) (scopes nil) (targets nil)
        (seen (make-array (length ops) :element-type 'bit :initial-element 0)))
    (loop for op across ops for i from 0 for code = (native-op-code op) do
      (case code
        ((#x02 #x03 #x04 #x1f)
         (when (= code #x1f)
           (dolist (depth (native-op-argument op))
             (let ((target (native-op-target depth scopes ends ops)))
               (when (and target (zerop (sbit seen target)))
                 (setf (sbit seen target) 1)
                 (push target targets)))))
         (push i scopes))
        (#x0b (pop scopes))))
    targets))

(defun module-add-handler-edges (ops)
  ;; Overapproximate every normalized call or throw by every landing in
  ;; this body, even outside the enclosing TRY_TABLE. Check the entire
  ;; edge budget before changing the ordinary graph.
  (let* ((targets (module-handler-targets ops)) (count (length targets)))
    (flet ((site-p (op) (member (native-op-code op) '(#x08 #x10 #x12))))
      (when (and (<= count 16) (<= (* count (count-if #'site-p ops)) 8192))
        (loop for op across ops when (site-p op) do
          (setf (native-op-successors op) (append (native-op-successors op) targets)))
        t))))

(defun module-reorder-local-operands (body signature types functions)
  ;; E SET X A GET X becomes A E TEE X. Only move literals and reads
  ;; of other locals across E. A call in E still sees the same state and
  ;; its exceptional exit discards A before the assignment can execute.
  (let ((locals (and (find #x21 body) (find #x20 body) (module-local-types body signature))))
    (unless (plusp (length locals)) (return-from module-reorder-local-operands body))
    (let* ((*native-module-stack-effects* (make-hash-table :test 'eq))
           (ops (module-read-body body signature types functions *native-module-stack-effects*
                  nil nil #'module-check-flow-depth nil))
           (first-free 0) (edits nil))
      (flet ((reload (i slot)
               ;; One to three operands before the first read of SLOT.
               (loop for j from (1+ i) below (min (length ops) (+ i 5))
                     for op = (aref ops j) for code = (native-op-code op) do
                 (cond ((= code #x20)
                        (when (= (native-op-argument op) slot)
                          (return (and (> j (1+ i)) j))))
                       ((not (member code '(#x41 #x42 #x43 #x44 #xd0 #xd2))) (return)))))
             (producer-start (i end)
               ;; Recover one complete expression without taking any older
               ;; stack operand or crossing a label or earlier edit. A TEE
               ;; may write another slot, but no read moved across it.
               (loop with need = 1
                     for j downfrom (1- i) to (max first-free (- i 16))
                     for op = (aref ops j) for start = (native-op-start op) do
                 (unless (and (module-straight-op-p body start)
                              (or (/= (native-op-code op) #x22)
                                  (loop for k from (1+ i) below end for read = (aref ops k)
                                        never (and (= (native-op-code read) #x20)
                                                   (= (native-op-argument read) (native-op-argument op))))))
                   (return))
                 (multiple-value-bind (inputs outputs) (native-op-stack op)
                   (unless (= outputs 1) (return))
                   (incf need (1- inputs)))
                 ;; Leave explicit REF.NULL clears and their TEE chains intact.
                 (when (zerop need) (return (unless (= (native-op-code op) #xd0) start))))))
        (loop for store across ops for i from 0
              when (and (> i first-free) (= (native-op-code store) #x21)) do
          (let* ((slot (native-op-argument store))
                 (j (and (/= (car (aref locals slot)) #x64) (reload i slot)))
                 (start (and j (producer-start i j))))
            (when start
              (let* ((get (aref ops j))
                     (operands (subseq body (native-op-end store) (native-op-start get))))
                (push (list start start (coerce operands 'list)) edits)
                (push (list (native-op-start store) (native-op-end get) '(#x22) slot) edits)
                (setf first-free (1+ j)))))))
      (module-write-control-edits body (nreverse edits)))))

(defun module-forward-local-copies (body signature types functions)
  ;; A copy can outlive a branch or loop even when the two slots cannot
  ;; share a color for the whole function. Only redirect reads of this
  ;; definition, leaving all heap observations and the source write intact.
  (let ((locals (and (find #x20 body) (module-local-types body signature))))
    (when (< (length locals) 2) (return-from module-forward-local-copies body))
    (let* ((ops (module-read-body body signature types functions (make-hash-table :test 'eq)
                  nil nil #'module-check-flow-depth nil))
           (size (length ops)) (budget (* 16 size))
           (incoming (make-array size :initial-element 0))
           (seen (make-array size :initial-element nil))
           (edits (make-array size :initial-element nil)))
      ;; All-live call sites alone would miss side entrances to the region.
      (when (and (native-op-flow ops) (not (module-add-handler-edges ops)))
        (return-from module-forward-local-copies body))
      (native-op-liveness ops (length locals) nil)
      ;; A lexical predecessor such as END after an unconditional transfer
      ;; need not be reachable. Finish counting all reachable edges first.
      ;; Each instruction enters the worklist once, at its first incoming edge.
      (incf (aref incoming 0)) ; function entry
      (loop with pending = (list 0) while pending do
        (dolist (j (native-op-successors (aref ops (pop pending))))
          (when (= 1 (incf (aref incoming j))) (push j pending))))
      (flet ((forward (i producer store)
               (let* ((src (native-op-argument producer)) (dst (native-op-argument store))
                      (pending (list i)) (missing 0) (limit 512) (reads nil))
                 (unless (and (/= src dst) (equal (aref locals src) (aref locals dst))
                              (/= (car (aref locals dst)) #x64)
                              (logbitp dst (native-op-live-out store)))
                   (return-from forward))
                 ;; Count incoming edges on first visit. Cancel every edge
                 ;; from this store or a visited instruction, including
                 ;; backedges. Anything left enters without this copy.
                 (loop while pending do
                   (dolist (j (native-op-successors (aref ops (pop pending))))
                     (when (or (minusp (decf limit)) (minusp (decf budget)))
                       (return-from forward))
                     (let ((op (aref ops j)))
                       (when (logbitp dst (native-op-live-in op))
                         (decf missing)
                         (unless (eql i (aref seen j))
                           (setf (aref seen j) i)
                           (incf missing (aref incoming j))
                           (when (logbitp src (native-op-definitions op)) (return-from forward))
                           (when (logbitp dst (native-op-uses op))
                             (when (aref edits j) (return-from forward))
                             (push j reads))
                           (push j pending))))))
                 ;; Reserve both instructions even if the producer survives.
                 ;; Overlapping copies need a fresh flow and liveness pass.
                 (let ((code (cond ((= (native-op-code store) #x22) (native-op-code producer))
                                   ((= (native-op-code producer) #x22) #x21))))
                   (when (and (zerop missing)
                              (< (* (length reads) (- (wasm-u32-width src) (wasm-u32-width dst)))
                                 (+ 1 (wasm-u32-width dst) (if code 0 (1+ (wasm-u32-width src))))))
                     (setf (aref edits (1- i))
                             (list (native-op-start producer) (native-op-end producer)
                                   (when code (list code)) (when code src))
                           (aref edits i) (list (native-op-start store) (native-op-end store)))
                     (dolist (j reads)
                       (let ((op (aref ops j)))
                         (setf (aref edits j) (list (1+ (native-op-start op)) (native-op-end op) nil src)))))))))
        (loop with clear = nil for op across ops for i from 0
              for code = (native-op-code op) for prior = (and (plusp i) (aref ops (1- i)))
              while (plusp budget) do
          (when (and prior (not clear) (member code '(#x21 #x22))
                     (member (native-op-code prior) '(#x20 #x22))
                     (plusp (aref incoming (1- i))) (plusp (aref incoming i))
                     (not (aref edits (1- i))) (not (aref edits i)))
            (forward i prior op))
          ;; Preserve every destination in a REF.NULL TEE* SET chain.
          (unless (= code #x22) (setf clear (= code #xd0)))))
      (module-write-control-edits body (loop for edit across edits when edit collect edit)))))

(defun module-remove-dead-tees (body signature types functions)
  ;; Bound declaration expansion and liveness together. Parameter-only
  ;; bodies can also have dead writes or exception-visible assignments.
  (multiple-value-bind (locals header-end) (module-local-types body signature)
    (unless locals (return-from module-remove-dead-tees body))
    (let* ((parameters (aref signature 4)) (total (length locals))
           (ops (module-read-body body signature types functions (make-hash-table :test 'eq)
                  nil nil #'module-check-flow-depth nil))
           (color nil) (previous nil) (clear nil) (edits nil))
      (when (some (lambda (op) (member (native-op-code op) '(#x21 #x22))) ops)
        ;; Ordinary bodies already use the native allocator. For handlers,
        ;; retain all-live call sites and distinct slots on budget failure.
        (let* ((handlers (native-op-flow ops))
               (fallback (and handlers (not (module-add-handler-edges ops)))))
          (native-op-liveness ops total fallback)
          (setf color (and handlers (not fallback) (> total parameters)))))
      (loop for op across ops for code = (native-op-code op)
            for index = (native-op-argument op) do
        ;; Keep every destination of a REF.NULL TEE* SET chain and definite
        ;; initialization of non-defaultable locals, even in unreachable code.
        (when (and (member code '(#x21 #x22)) (not clear)
                   (/= (car (aref locals index)) #x64)
                   (not (logbitp index (native-op-live-out op))))
          ;; A TEE leaves its input on the stack. A SET still consumes it.
          (setf (native-op-code op) (when (= code #x21) #x1a)))
        (unless (= code #x22) (setf clear (= code #xd0)))
        (cond
          ((null (native-op-code op)))
          ((and (= (native-op-code op) #x1a) previous
                (member (native-op-code previous) '(#x20 #x23 #x41 #x42 #x43 #x44 #xd0 #xd2)))
           ;; Only discard adjacent non-trapping reads and literals.
           (setf (native-op-code previous) nil (native-op-code op) nil previous nil))
          (t (setf previous op))))
      ;; Removing a dead definition or a read can only reduce the live sets.
      ;; Retain their conservative bounds for interference and entry defaults.
      (when color
        (setf locals (nth-value 1 (native-coalesce-ops ops parameters (- total parameters) nil locals))))
      ;; Compare physical slots after coloring. An adjacent DROP or repeat
      ;; store needs just one assignment, even for clears and initializers.
      (loop with prior = nil for op across ops for code = (native-op-code op)
            when code do
        (if (and prior (= (native-op-code prior) #x22)
                 (or (= code #x1a)
                     (and (member code '(#x21 #x22))
                          (= (native-op-argument prior) (native-op-argument op)))))
            (setf (native-op-code prior) (if (= code #x22) #x22 #x21)
                  (native-op-code op) nil)
            (setf prior op)))
      (native-fold-locals ops)
      (loop for op across ops for code = (native-op-code op)
            for start = (native-op-start op) for end = (native-op-end op) do
        (cond ((null code) (push (list start end) edits))
              ((and (= code #x1a) (= (aref body start) #x21))
               (push (list start end '(#x1a)) edits))
              ((and (member code '(#x21 #x22)) (/= code (aref body start)))
               (push (list start end (list code) (native-op-argument op)) edits))
              ((and color (<= #x20 code #x22))
               (push (list (1+ start) end nil (native-op-argument op)) edits))))
      (if color
          (module-write-local-layout body header-end parameters locals (nreverse edits))
          (module-write-control-edits body (nreverse edits))))))

(defun module-remove-body-restores (body signature types functions restore capture writers)
  ;; A successful restore or capture leaves all three roots and the cache
  ;; equal to the immutable context in one physical local. No branch can
  ;; enter between either pair of adjacent instructions below.
  (let* ((ops (module-read-body body signature types functions (make-hash-table :test 'eq)
                nil nil #'module-check-flow-depth nil))
         (incoming (make-array (length ops) :initial-element :unseen))
         (edits nil))
    ;; Seed every exception continuation before the forward sweep. A handler
    ;; with no ordinary predecessor can itself branch to an ordinary join.
    (when (native-op-flow ops)
      (dolist (target (module-handler-targets ops))
        (setf (aref incoming target) nil)))
    (setf (aref incoming 0) nil)
    (loop for op across ops for i from 0
          for state = (aref incoming i)
          for previous = (and (plusp i) (aref ops (1- i)))
          for argument = (native-op-argument op)
          unless (eq state :unseen) do
      (case (native-op-code op)
        ;; Every backedge targets the instruction following LOOP. Start
        ;; there with an unknown context, so one forward sweep suffices.
        ((#x03 #x24) (setf state nil))
        ((#x21 #x22)
         (cond ((and capture previous (= (native-op-code previous) #x10)
                     (eql (native-op-argument previous) capture))
                (setf state argument))
               ((eql argument state) (setf state nil))))
        (#x10
         (cond ((and (eql argument restore) previous (member (native-op-code previous) '(#x20 #x22)))
                (let ((slot (native-op-argument previous)))
                  ;; A tee supplied a new value. Keep it and the checked call.
                  (when (and (= (native-op-code previous) #x20) (eql slot state))
                    (push (list (native-op-start previous) (native-op-end op)) edits))
                  (setf state slot)))
               ;; Indirect and reference calls have no direct target.
               ((or (null argument) (null writers) (plusp (sbit writers argument)))
                (setf state nil)))))
      (dolist (next (native-op-successors op))
        (when (> next i)
          (let ((old (aref incoming next)))
            (setf (aref incoming next) (and (or (eq old :unseen) (eql old state)) state))))))
    (module-write-control-edits body (nreverse edits))))

(defun module-remove-redundant-restores (bytes policies &optional (budget 2000000))
  "Simplify a validated host-built runtime. Export names locate its known
helpers but cannot establish their semantics for arbitrary linked modules."
  (let ((restore nil) (capture nil) (writers nil))
    (flet ((prepare (sections types functions)
             (let ((exports (cdr (assoc 7 sections))))
               (when exports
                 (module-map-function-exports exports
                   (lambda (name index)
                     (when (and (< index (length policies)) (not (eql (aref policies index) 0)))
                       (cond ((string= name "native-restore-environment") (setf restore index))
                             ((string= name "native-environment") (setf capture index))))))))
             (unless restore (return-from module-remove-redundant-restores bytes))
             (setf writers (module-global-writers (cdr (assoc 10 sections)) types functions budget)))
           (rewrite (body signature types functions)
             (module-remove-body-restores body signature types functions restore capture writers)))
      (module-rewrite-policy-bodies bytes policies #'rewrite budget #'prepare))))

(defstruct module-pooled-constant
  bytes key type (uses 0) index)

(defun module-record-constant (pool body start end type)
  ;; Include the opcode and all immediate bytes, including float NaN payloads.
  (let* ((bytes (subseq body start end))
         (key (map 'string #'code-char bytes))
         (entry (or (gethash key pool)
                    (setf (gethash key pool)
                          (make-module-pooled-constant :bytes bytes :key key :type type)))))
    (incf (module-pooled-constant-uses entry))
    entry))

(defun module-constant-sites (body signature types functions pool extensions)
  (let ((pending nil) (i31 nil) (sites nil))
    (labels ((record-constant (start end type)
               (when (> (- end start) 3)
                 (let ((entry (module-record-constant pool body start end type)))
                   (push (list start entry) sites)
                   entry))))
      (module-read-body body signature types functions nil nil
        (lambda (opcode operand start end)
          (declare (ignore operand))
          (let ((gc-op (and (= opcode #xfb) (aref body (1+ start)))))
            ;; Match the canonical conversion only at the next instruction.
            ;; Both choices start at the same i32.const and consume no inputs.
            (when (and i31 (eql gc-op 27))
              (let ((extended
                      (or (gethash i31 extensions)
                          (let ((bytes (subseq body (caar sites) end)))
                            (setf (gethash i31 extensions)
                                  (make-module-pooled-constant
                                   :bytes bytes :key (map 'string #'code-char bytes)
                                   :type '(#x64 #x6f)))))))
                (incf (module-pooled-constant-uses extended))
                (push extended (cddr (first sites)))))
            (setf i31 nil)
            (when pending
              (if (eql gc-op 28)
                  (setf i31 (record-constant pending end '(#x64 #x6c)))
                  (record-constant pending start '(#x7f)))
              (setf pending nil))
            (case opcode
              (#x41 (setf pending start))
              (#x42 (record-constant start end '(#x7e)))
              (#x43 (record-constant start end '(#x7d)))
              (#x44 (record-constant start end '(#x7c))))))))
    (nreverse sites)))

(defun module-constant-pool-saving (entry uses &optional (load-size 3))
  ;; Charge the maximum GLOBAL.GET width until layout can assign a short slot.
  (let ((size (length (module-pooled-constant-bytes entry))))
    (- (* uses (- size load-size)) (+ size (length (module-pooled-constant-type entry)) 2))))

(defun module-order-constants (entries)
  ;; Give small indices to frequent values. The byte key breaks ties
  ;; independently of hash traversal order.
  (sort entries
    (lambda (a b)
      (let ((a-uses (module-pooled-constant-uses a))
            (b-uses (module-pooled-constant-uses b)))
        (if (= a-uses b-uses)
            (string< (module-pooled-constant-key a) (module-pooled-constant-key b))
            (> a-uses b-uses))))))

(defun module-write-constant-global (entry index)
  (setf (module-pooled-constant-index entry) index)
  (dolist (byte (module-pooled-constant-type entry)) (wasm-byte byte))
  (wasm-byte 0) ; immutable
  (wasm-append (module-pooled-constant-bytes entry))
  (wasm-byte #x0b))

(defun module-ensure-global-section (sections)
  (or (assoc 6 sections)
      (loop for tail on sections
            when (member (caadr tail) '(7 9 12 10 11)) do
              (return (car (push (cons 6 nil) (cdr tail)))))))

(defun module-pool-constants (bytes eligible-p)
  "Pool repeated immediate values in a validated, stripped and import-free core."
  (handler-case
      (let* ((sections (module-linked-code-sections bytes))
             (declarations (cdr (assoc 3 sections)))
             (code-section (assoc 10 sections))
             (type-section (cdr (assoc 1 sections))))
        (unless (and declarations code-section type-section)
          (return-from module-pool-constants bytes))
        (let* ((function-input (wasm-input declarations))
               (code-input (wasm-input (cdr code-section)))
               (types (module-types type-section))
               (functions (make-array (module-uleb function-input)))
               (bodies (make-array (length functions)))
               (sites (make-array (length functions) :initial-element nil))
               (pool (make-hash-table :test 'equal))
               (extensions (make-hash-table :test 'eq))
               (global-section (assoc 6 sections))
               (global-input (wasm-input (cdr global-section)))
               (global-count (if global-section (module-uleb global-input) 0))
               (selected nil))
          (dotimes (i (length functions))
            (setf (aref functions i) (module-uleb function-input)))
          (module-layout-check-end function-input)
          (unless (= (module-uleb code-input) (length bodies))
            (unsupported-wasm-optimization))
          (dotimes (i (length bodies))
            (let ((body (module-span code-input (module-uleb code-input))))
              (setf (aref bodies i) body)
              (when (or (null eligible-p) (funcall eligible-p i))
                (setf (aref sites i)
                  (module-constant-sites body (aref types (aref functions i)) types functions
                                         pool extensions)))))
          (module-layout-check-end code-input)
          (maphash
           (lambda (key entry)
             (declare (ignore key))
             (let* ((uses (module-pooled-constant-uses entry))
                    (saving (module-constant-pool-saving entry uses))
                    (extended (gethash entry extensions)))
               (when extended
                 ;; Compare the shared prefix against pooling the full form
                 ;; and, independently, the remaining internal uses.
                 (let* ((external-uses (module-pooled-constant-uses extended))
                        (internal-uses (- uses external-uses))
                        (internal-saving (module-constant-pool-saving entry internal-uses)))
                   (when (> (+ (module-constant-pool-saving extended external-uses)
                               (max 0 internal-saving))
                            (max 0 saving))
                     (push extended selected)
                     (setf (module-pooled-constant-uses entry) internal-uses
                           saving internal-saving))))
               (when (plusp saving) (push entry selected))))
           pool)
          (unless (and selected (<= (+ global-count (length selected)) 16384))
            (return-from module-pool-constants bytes))
          (setf selected (module-order-constants selected))
          (let ((globals
                  (with-wasm-bytes
                    (wasm-u32 (+ global-count (length selected)))
                    (when global-section
                      (wasm-append (cdr global-section) (wasm-input-position global-input)))
                    (loop for entry in selected for index from global-count do
                      (module-write-constant-global entry index)))))
            (setf (cdr (module-ensure-global-section sections)) globals)
            (setf (cdr code-section)
              (with-wasm-bytes
                (wasm-u32 (length bodies))
                (loop for body across bodies for edits across sites
                      for rewritten = (module-write-control-edits body
                        (loop for (start prefix extended) in edits
                              for entry = (if (and extended (module-pooled-constant-index extended))
                                              extended prefix)
                              for index = (module-pooled-constant-index entry)
                              when index collect
                                (list start (+ start (length (module-pooled-constant-bytes entry)))
                                      '(#x23) index)))
                      do (wasm-u32 (length rewritten)) (wasm-append rewritten))))
            (let ((result (with-wasm-bytes
                            (wasm-append bytes 0 8)
                            (loop for (id . payload) in sections do
                              (module-write-section id payload)))))
              (if (< (length result) (length bytes))
                  (coerce result '(simple-array (unsigned-byte 8) (*)))
                  bytes)))))
    (unsupported-wasm-optimization () bytes)))

(defun module-gc-site-result (body start end opcode types)
  (case opcode
    (2
     (let ((input (wasm-input body (1+ start))))
       (module-uleb input)
       (let ((type (aref types (module-uleb input))))
         (aref (aref type 4) (module-uleb input)))))
    ((22 23)
     ;; Preserve the signed heap type, including concrete indices, and
     ;; return a nullable reference only for ref.cast_null.
     (let ((input (wasm-input body (1+ start))))
       (module-uleb input)
       (cons (if (= opcode 22) #x64 #x63)
             (coerce (subseq body (wasm-input-position input) end) 'list))))
    ((3 4 15 20 21 29 30) '(#x7f))))

(defun module-reuse-local-casts (body signature types functions)
  ;; Save the first result in place, including its possible trap. Only the
  ;; dynamic type of a reference is invariant across calls, never its fields.
  (unless (find #xfb body) (return-from module-reuse-local-casts body))
  (multiple-value-bind (locals header-end) (module-local-types body signature)
    (unless locals (return-from module-reuse-local-casts body))
    (let* ((next (length locals)) (writes (make-array next :initial-element 0))
           (slot nil) (from nil) (after nil) (active nil) (scopes nil) (loop-start nil)
           (groups nil) (count 0) (added nil) (edits nil))
      (module-read-body body signature types functions nil nil
        (lambda (opcode index start end)
          ;; Each group is visible only in its own arm and descendants.
          (case opcode
            ((#x02 #x03 #x04 #x1f)
             (push (cons active loop-start) scopes)
             (when (= opcode #x03) (setf loop-start (or loop-start start))))
            (#x05 (setf active (caar scopes)))
            (#x0b (setf active (caar scopes) loop-start (cdar scopes)) (pop scopes))
            ((#x21 #x22) (setf (aref writes index) start)))
          (let ((sub (and slot (= opcode #xfb) (native-read-uleb body (1+ start)))))
            (cond
              ((member opcode '(#x20 #x22)) (setf slot index from start after end))
              ((and (eql sub 26) (= after start))) ; optional ANY.CONVERT_EXTERN
              (t
               ;; A backedge can revisit an earlier write. Keep no extra
               ;; reference live across such an assignment or clear.
               (when (and (member sub '(20 21 22 23))
                          (or (not loop-start) (< (aref writes slot) loop-start)))
                 ;; Compare exact conversions, including heap type and nullability.
                 (let* ((key (list slot (aref writes slot) (coerce (subseq body after end) 'list)))
                        (group (assoc key active :test #'equal)))
                   (cond (group (push (cons from end) (cdddr group)))
                         ((< count 64)
                          (incf count)
                          (setf group (list key (module-gc-site-result body start end sub types) end))
                          (push group groups)
                          (push group active)))))
               (setf slot nil))))))
      (loop for ((slot write) type first-end . uses) in (nreverse groups)
            for access = (1+ (wasm-u32-width next))
            ;; Reject every later assignment, including clears in nested
            ;; scopes. A TEE may start a group but is never replaced.
            when (and uses (< next 1024) (eql write (aref writes slot))
                      (> (loop for (start . end) in uses sum (- end start access))
                         (+ access 1 (length type)))) do
        (push type added)
        (push (list first-end first-end '(#x22) next) edits)
        (loop for (start . end) in uses do (push (list start end '(#x20) next) edits))
        (incf next))
      (unless added (return-from module-reuse-local-casts body))
      (multiple-value-bind (runs start) (native-read-uleb body 0)
        (let* ((header (with-wasm-bytes
                         (wasm-u32 (+ runs (length added)))
                         (wasm-append body start header-end)
                         (dolist (type (nreverse added))
                           (wasm-byte 1) (mapc #'wasm-byte type))))
               ;; The next GET can start exactly where a TEE is inserted.
               (out (module-write-control-edits body
                      (cons (list 0 header-end (coerce header 'list)) (sort edits #'< :key #'second)))))
          (if (< (length out) (length body)) out body))))))

(defun module-collect-gc-sites (body index signature types functions groups)
  (let ((prior nil) (prior-start nil) (earlier nil) (earlier-start nil)
        (field-start nil) (field-parameter nil) (field-type nil)
        (call-width (1+ (wasm-u32-width (length functions)))))
    (flet ((offer (from end parameter result)
             ;; Rank overlapping prefixes by bytes saved after paying for
             ;; calls. Selection rechecks the actual index and helper cost.
             (let* ((key (map 'string #'code-char (subseq body from end)))
                    (group (gethash key groups)))
               (when (or group (< (hash-table-count groups) 4096))
                 (unless group
                   (setf group
                     (make-module-outline-candidate
                       :helper (list (with-wasm-bytes
                                       (wasm-byte 0) ; no local declarations
                                       (wasm-byte #x20) (wasm-byte 0)
                                       (wasm-append body from end)
                                       (wasm-byte #x0b))
                                     (list parameter) (list result)))
                     (gethash key groups) group))
                 (push (list index from end) (module-outline-candidate-sites group))
                 (incf (module-outline-candidate-gross-saving group) (- end from call-width))))))
      (module-read-body body signature types functions nil nil
        (lambda (opcode argument start end)
          (declare (ignore argument))
          (let ((sub (when (= opcode #xfb) (native-read-uleb body (1+ start)))))
            (cond
              ;; Both reference conversions preserve the field's nullability.
              ;; Adjacency in validated code establishes the input hierarchy.
              ((and field-start (member sub '(26 27)))
               (let ((heap (if (= sub 27) #x6f #x6e)))
                 (offer field-start end field-parameter
                        (if (= (first field-type) #x64) (list #x64 heap) (list heap)))))
              ((and (eql prior 28) (eql sub 27))
               ;; REF.I31 always produces a non-null reference.
               (offer prior-start end '(#x7f) '(#x64 #x6f))))
            (setf field-start nil)
            ;; Offer the cast, the read and its optional conversion separately.
            ;; Selection charges each instruction at most once.
            (cond
              ((and (eql prior 26) (member sub '(20 21 22 23)))
               (offer prior-start end '(#x6f) (module-gc-site-result body start end sub types)))
              ((and (member prior '(22 23)) (member sub '(2 3 4 15 29 30)))
               (let ((from (if (eql earlier 26) earlier-start prior-start))
                     (parameter (if (eql earlier 26) '(#x6f) '(#x6e)))
                     (result (module-gc-site-result body start end sub types)))
                 (when (= sub 2)
                   (setf field-start from field-parameter parameter field-type result))
                 (offer from end parameter result))))
            (psetf earlier prior earlier-start prior-start prior sub prior-start start)))))))

(defun module-call-suffix (body from call target prefix locals)
  ;; Each bare LOCAL.GET becomes the next parameter after the arguments
  ;; already on the stack. The original slot and its ULEB width are private
  ;; to the site. Keep all other instructions byte-for-byte, in order.
  (with-wasm-bytes
    (loop for (start . end) in locals for slot from prefix do
      (wasm-append body from start)
      (wasm-byte #x20) (wasm-u32 slot)
      (setf from end))
    (wasm-append body from call)
    (wasm-byte #x12) (wasm-u32 target)))

(defun module-call-suffix-helper (suffix callee stack inputs)
  (list (with-wasm-bytes
          (wasm-byte 0)
          (dotimes (i (length stack)) (wasm-byte #x20) (wasm-u32 i))
          (wasm-append suffix) (wasm-byte #x0b))
        (revappend stack inputs) (aref callee 2)))

(defun module-collect-call-suffixes (body index signature types functions groups policies remaining-sites)
  (let ((starts nil) (call-width (1+ (wasm-u32-width (length functions))))
        (handlers (find #x1f body)))
    (labels ((callee (function) (aref types (aref functions function)))
             (offer (target opcode start end)
               ;; Walk the expression backwards from a validated call. STACK
               ;; holds the remaining operand types, top first. NIL can be
               ;; supplied inside a helper but never crosses its boundary.
               (let* ((final (callee target)) (calls 0) (inputs nil) (locals nil) (reads nil) (to start)
                      (stack (and (<= (aref final 4) 32) (reverse (aref final 1)))))
                 (loop for from in starts repeat 12 for op = (aref body from)
                       while (and stack (<= (+ (length stack) (length inputs)) 32)) do
                   (cond
                     ((= op #x20)
                      ;; No instruction in the suffix can write a caller local.
                      ;; Moving its read leaves all mutable observations in order.
                      (unless (car stack) (return))
                      (push (pop stack) inputs)
                      (push (cons from to) locals)
                      (setf reads (append (coerce (subseq body from to) 'list) reads)))
                     ((= op #x10)
                      ;; RETURN_CALL discards the caller's handlers. Do not lift
                      ;; a possibly throwing call past that transfer. An apparent
                      ;; TRY_TABLE in an immediate only rules out this match.
                      (when (or (and (= opcode #x12) handlers) (> (incf calls) 4)) (return))
                      (let* ((inner (callee (native-read-uleb body (1+ from)))) (n (aref inner 5)))
                        (unless (and (<= 1 n (length stack)) (<= (aref inner 4) 32)) (return))
                        (setf stack (revappend (aref inner 1) (nthcdr n stack)))))
                     ((member op '(#x41 #x42 #x43 #x44 #xd0 #xd2 #x23)) (pop stack))
                     ((<= #x45 op #xc4)
                      (setf (car stack) (module-numeric-input op))
                      (when (= (module-numeric-arity op) 2) (push (car stack) stack)))
                     ((= op #xfc)
                      (let ((sub (native-read-uleb body (1+ from))))
                        (unless (<= sub 7) (return))
                        (setf (car stack) (if (logbitp 1 sub) '(#x7c) '(#x7d)))))
                     ((= op #xd3) (setf (car stack) '(#x6d)) (push '(#x6d) stack))
                     ((member op '(#xd1 #xd4)) (setf (car stack) nil))
                     ((= op #xfb)
                      ;; A conversion with a non-null result requirement cannot
                      ;; take a widened, nullable input in the helper signature.
                      (setf (car stack)
                        (case (native-read-uleb body (1+ from))
                          (26 (when (equal (car stack) '(#x6e)) '(#x6f)))
                          (27 (when (equal (car stack) '(#x6f)) '(#x6e)))
                          (28 '(#x7f))
                          ((2 3 4 15 20 21 22 23 29 30) nil)
                          (otherwise (return)))))
                     (t (return)))
                   (let ((saving (- end from call-width (length reads))))
                     (when (and (plusp saving) (/= op #x20) (not (member nil stack))
                                (<= (+ (length stack) (length inputs)) 32))
                       ;; The final target and full normalized expression
                       ;; determine the input types. Keep the original CALL
                       ;; or RETURN_CALL at each site and tail-call the target.
                       (let* ((suffix (module-call-suffix body from start target (length stack) locals))
                              (key (map 'string #'code-char suffix))
                              (group (gethash key groups)))
                         (when (or group (< (hash-table-count groups) 32768))
                           (unless group
                             (setf group (make-module-outline-candidate
                                           :helper (module-call-suffix-helper suffix final stack inputs))
                                   (gethash key groups) group))
                           (push (list index from end opcode reads) (module-outline-candidate-sites group))
                           (incf (module-outline-candidate-gross-saving group) saving)
                           (when (zerop (decf remaining-sites))
                             (return-from module-collect-call-suffixes 0))))))
                   (setf to from)))))
      (module-read-body body signature types functions nil nil
        (lambda (opcode target start end)
          (cond
            ((and (member opcode '(#x10 #x12)) (module-public-edge-p policies target))
             (offer target opcode start end)
             (if (= opcode #x10) (push start starts) (setf starts nil)))
            ((or (member opcode '(#x20 #x23 #x41 #x42 #x43 #x44 #xd0 #xd1 #xd3 #xd4 #xfb #xfc))
                 (<= #x45 opcode #xc4)
                 (and (= opcode #xd2) (module-public-edge-p policies (native-read-uleb body (1+ start)))))
             (push start starts))
            (t (setf starts nil)))))))
  remaining-sites)

(defun module-acyclic-callee-test (records types functions policies)
  ;; Only a fully known acyclic call tree can keep a helper frame across
  ;; a call. A pending entry is already false, so cycles fail closed.
  (let ((known (make-array (length functions) :initial-element :unknown))
        (budget *native-outlining-budget*))
    (labels ((visit (index &optional (depth 0))
               (unless (eq (aref known index) :unknown)
                 (return-from visit (aref known index)))
               (let ((body (first (aref records index)))
                     (policy (module-packaging-policy policies index)))
                 (unless (and policy (< depth 12)
                              (<= (length body) (min budget (module-policy-work-limit policy))))
                   (return-from visit nil))
                 (decf budget (length body))
                 (setf (aref known index) nil)
                 (handler-case
                     (module-read-body body (aref types (aref functions index)) types functions nil nil
                       (lambda (opcode target start end)
                         (declare (ignore start end))
                         (case opcode
                           ((#x10 #x12) (unless (visit target (1+ depth)) (return-from visit nil)))
                           ((#x11 #x13 #x14 #x15) (return-from visit nil)))))
                   (unsupported-wasm-optimization () (return-from visit nil)))
                 (setf (aref known index) t))))
      #'visit)))

(defun module-collect-structured-sites (body index signature types functions groups policies remaining-sites acyclic-p)
  (let* ((locals (module-local-types body signature))
         (*native-module-stack-effects* (make-hash-table :test 'eq))
         (ops (when locals
                (handler-case
                    (module-read-body body signature types functions *native-module-stack-effects*
                                      nil nil nil nil)
                  (unsupported-wasm-optimization () nil))))
         (ends (if ops (native-control-matches ops) #()))
         (call-width (1+ (wasm-u32-width (length functions)))))
    (labels ((start (i) (native-op-start (aref ops i)))
             (code (i) (aref body (start i)))
             (arg (i) (native-op-argument (aref ops i)))
             (ordinary-p (i)
               ;; No local writes or control effects. The decoder normalizes
               ;; cast branches, null branches and BR_IF to the same opcode.
               (let ((op (code i)))
                 (or (member op '(#x01 #x1a #x1b #x1c #x20 #xd0 #xd1 #xd3 #xd4 #xfc))
                     (<= #x23 op #xc4)
                     (and (= op #xfb) (/= (native-op-code (aref ops i)) #x0d))
                     (and (= op #x10) (module-public-edge-p policies (arg i))
                          (funcall acyclic-p (arg i))))))
             (predicate (open)
               ;; Walk backwards to a self-contained expression. A leading
               ;; TEE stays in its caller and supplies the same value as GET.
               (loop with needed = 1 for i downfrom (1- open) to 0 repeat 12
                     while (<= (- (start open) (start i)) 64) do
                 (when (= (code i) #x22) (return (and (= needed 1) i)))
                 (unless (ordinary-p i) (return))
                 (multiple-value-bind (in out) (native-op-stack (aref ops i))
                   (unless (= out 1) (return))
                   (incf needed (1- in))
                   (when (zerop needed) (return i)))))
             (offer (open close params results tails &optional predicate)
               ;; Indexed blocks can consume a tuple already on the stack.
               ;; Restore it first, followed by any precomputed IF condition.
               (let* ((raw (and (not predicate) (= (code open) #x04)))
                      (stack (if raw (append params '((#x7f))) params))
                      (from (or predicate open))
                      (tee (and predicate (= (code from) #x22)))
                      (begin (start (if tee (1+ from) from)))
                      (end (native-op-end (aref ops close)))
                      (slots nil)
                      (bytes
                        (with-wasm-bytes
                          (wasm-byte 0)
                          (dotimes (i (length stack)) (wasm-byte #x20) (wasm-u32 i))
                          (loop for i from from to close do
                            (cond ((member (code i) '(#x20 #x22))
                                   (let ((slot (or (position (arg i) slots)
                                                   (prog1 (length slots)
                                                     (setf slots (nconc slots (list (arg i))))))))
                                     (when (>= (+ slot (length stack)) 8) (return-from offer))
                                     (wasm-byte #x20) (wasm-u32 (+ slot (length stack)))))
                                  ((member i tails) (wasm-byte #x12) (wasm-u32 (arg i)))
                                  (t (wasm-append body (start i) (native-op-end (aref ops i))))))
                          (wasm-byte #x0b)))
                      (reads (with-wasm-bytes
                               (dolist (slot (if tee (cdr slots) slots))
                                 (wasm-byte #x20) (wasm-u32 slot))))
                      (saving (- end begin call-width (length reads))))
                 (when (plusp saving)
                   (let* ((inputs (append stack (loop for slot in slots collect (aref locals slot))))
                          (helper (list bytes inputs results))
                          (key (map 'string #'code-char
                                    (with-wasm-bytes
                                      (module-write-helper-signature (cdr helper))
                                      (wasm-append bytes))))
                          (group (gethash key groups)))
                     (when (or group (< (hash-table-count groups) 32768))
                       (unless group
                         (setf group (make-module-outline-candidate :helper helper)
                               (gethash key groups) group))
                       (push (list index begin end #x10 (coerce reads 'list))
                             (module-outline-candidate-sites group))
                       (incf (module-outline-candidate-gross-saving group) saving)
                       (when (zerop (decf remaining-sites))
                         (return-from module-collect-structured-sites 0)))))))
             (region (open close)
               (multiple-value-bind (in out params results) (module-if-signature body (start open) types)
                 (unless (and (< in 8) (<= out 8)) (return-from region))
                 (let ((depth 1) (tails nil))
                   (loop for i from (1+ open) below close do
                     (case (native-op-code (aref ops i))
                       ((#x02 #x04) (incf depth))
                       (#x0b (decf depth))
                       ((#x00 #x05))
                       ((#x0c #x0d) (unless (< (arg i) depth) (return-from region)))
                       (#x0e (when (some (lambda (d) (>= d depth)) (arg i)) (return-from region)))
                       (otherwise
                        ;; An outer arm's final CALL can drop just the new
                        ;; helper frame, retaining all caller handlers.
                        (cond ((and (= (code i) #x10) (= depth 1)
                                    (member (code (1+ i)) '(#x05 #x0b))
                                    (module-public-edge-p policies (arg i))
                                    (equal results (aref (aref types (aref functions (arg i))) 2)))
                               (push i tails))
                              ((not (ordinary-p i)) (return-from region))))))
                   (when (= (code open) #x04)
                     (let ((test (predicate open)))
                       (when test (offer open close params results tails test))))
                   (offer open close params results tails)))))
      (loop for close across ends for open from 0
            when (and close (member (code open) '(#x02 #x04))
                      (<= 2 (- close open) 32) (<= (- (start close) (start open)) 128))
              do (region open close))))
  remaining-sites)

(defun module-outline-linked-sites (bytes eligible-p &optional call-policies structured-p)
  "Outline GC reads, call suffixes or closed structured expressions in a validated linked core."
  (when (and structured-p (null call-policies)) (return-from module-outline-linked-sites bytes))
  (when (and call-policies (or (not (plusp *native-outlining-helper-limit*))
                               (not (plusp *native-outlining-budget*))))
    (return-from module-outline-linked-sites bytes))
  (handler-case
      (let* ((sections (module-linked-code-sections bytes))
             (type-section (assoc 1 sections))
             (function-section (assoc 3 sections))
             (code-section (assoc 10 sections))
             (count (and function-section (module-uleb (wasm-input (cdr function-section))))))
        (unless (and type-section function-section code-section
                     (or (null eligible-p) (loop for index below count thereis (funcall eligible-p index))))
          (return-from module-outline-linked-sites bytes))
        (let* ((input (wasm-input (cdr function-section)))
               (code (wasm-input (cdr code-section)))
               (types (module-types (cdr type-section) :struct-fields t))
               (functions (make-array (module-uleb input)))
               (records (make-array (length functions)))
               (groups (make-hash-table :test 'equal))
               (acyclic-p (when structured-p (module-acyclic-callee-test records types functions call-policies)))
               (work *native-outlining-budget*)
               (remaining-sites 131072)
               (*native-outlining-minimum-saving*
                 (cond (structured-p 48) (call-policies 12) (t 16))))
          (dotimes (i (length functions))
            (setf (aref functions i) (module-uleb input)))
          (module-layout-check-end input)
          (unless (= (module-uleb code) (length functions))
            (unsupported-wasm-optimization))
          (dotimes (i (length functions))
            (setf (aref records i) (list (module-span code (module-uleb code)))))
          (module-layout-check-end code)
          (loop for (body) across records for i from 0
                for signature = (aref types (aref functions i))
                when (or (null eligible-p) (funcall eligible-p i)) do
            (if call-policies
                (let ((policy (module-packaging-policy call-policies i)))
                  ;; Adding calls for whole regions in unannotated runtime
                  ;; code slows cold startup. Restrict only the caller.
                  (when (and policy (or (not structured-p) (aref call-policies i))
                             (plusp remaining-sites)
                             (<= (length body) (min work (module-policy-work-limit policy))))
                    (decf work (length body))
                    (setf remaining-sites
                      (if structured-p
                          (module-collect-structured-sites body i signature types functions
                            groups call-policies remaining-sites acyclic-p)
                          (module-collect-call-suffixes body i signature types functions
                            groups call-policies remaining-sites)))))
                (module-collect-gc-sites body i signature types functions groups)))
          (let ((candidates (loop for key being the hash-keys of groups collect key)))
            (multiple-value-bind (replacements helpers)
                (module-select-outline-sites records
                  (mapcar (lambda (key) (gethash key groups)) (sort candidates #'string<))
                  (length functions) (length types)
                  (if call-policies *native-outlining-helper-limit* 64) types)
              (when helpers
                (let ((candidate (module-write-outlined-wasm bytes sections replacements helpers
                                   (length types) nil types)))
                  (when (< (length candidate) (length bytes))
                    (return-from module-outline-linked-sites
                      (values (coerce candidate '(simple-array (unsigned-byte 8) (*))) (length functions))))))))))
    (unsupported-wasm-optimization () nil))
  bytes)

(defun module-layout-pins (sections count)
  (let ((pinned (make-array count :element-type 'bit :initial-element 0))
        (global-definitions nil) (exports nil) (elements nil))
    ;; This is the initial placement of the stripped core. A later snapshot
    ;; records the final indices, using these same tables when it restores.
    ;; Keep table slots in order and relocate their contents like REF.FUNC
    ;; and exports. Global initializers are copied verbatim, so pin their refs.
    (flet ((pin (index) (setf (sbit pinned index) 1)))
      (loop for (id . payload) in sections
            when (member id '(4 6 7 9 11)) do
              (let* ((input (wasm-input payload)) (entries (module-uleb input)))
                (when (= id 6)
                  (setf global-definitions (make-array entries)))
                (dotimes (i entries)
                  (case id
                    (4 ; Plain funcref table with minimum and optional maximum.
                     (unless (= (module-byte input) #x70) (unsupported-wasm-optimization))
                     (case (module-uleb input)
                       (0 (module-uleb input))
                       (1 (module-uleb input) (module-uleb input))
                       (otherwise (unsupported-wasm-optimization))))
                    (6 (let ((start (wasm-input-position input)))
                         ;; Global initializers must be independent of all
                         ;; globals, so moving them cannot change evaluation.
                         (module-value-type input) (module-byte input)
                         (module-layout-constant-expression input #'pin)
                         (setf (aref global-definitions i)
                               (cons start (wasm-input-position input)))))
                    (7 (module-name input)
                       (let* ((kind (module-byte input)) (start (wasm-input-position input))
                              (index (module-uleb input)))
                         (when (member kind '(0 3))
                           (push (list start (wasm-input-position input)
                                       (if (zerop kind) :call :global) index)
                                 exports))))
                    (9 ; Active function index vectors. Form 0 omits both
                       ; the table index (zero) and the element kind (funcref).
                     (let ((flags (module-uleb input)))
                       (case flags
                         (0 nil)
                         (2 (module-uleb input))
                         (otherwise (unsupported-wasm-optimization)))
                       (unless (= (module-byte input) #x41) (unsupported-wasm-optimization))
                       (module-sleb input)
                       (unless (and (= (module-byte input) #x0b)
                                    (or (zerop flags) (zerop (module-byte input))))
                         (unsupported-wasm-optimization))
                       (dotimes (entry (module-uleb input))
                         (let* ((start (wasm-input-position input)) (index (module-uleb input)))
                           (push (list start (wasm-input-position input) :call index) elements)))))
                    (11 ; Passive data at this point contains no core indices.
                     (unless (= (module-uleb input) 1) (unsupported-wasm-optimization))
                     (let ((size (module-uleb input)))
                       (incf (wasm-input-position input) size)))))
                (module-layout-check-end input))))
    (values pinned global-definitions (nreverse exports) (nreverse elements))))

(defun module-short-index-swaps (counts pinned)
  (let* ((count (length counts))
         (indices (make-array count :initial-element nil)))
    ;; The linked image uses up to two ULEB bytes for these indices.
    (when (< 128 count 16384)
      (let ((short (loop for i below 128
                         when (or (null pinned) (zerop (sbit pinned i))) collect i))
            (long (loop for i from 128 below count
                        when (or (null pinned) (zerop (sbit pinned i))) collect i)))
        (flet ((uses (index) (aref counts index)))
          (loop for low in (stable-sort short #'< :key #'uses)
                for high in (stable-sort long #'> :key #'uses)
                while (< (uses low) (uses high))
                do (setf (aref indices low) high (aref indices high) low)))))
    indices))

(defun module-helper-forwarders (bodies functions types first-helper policies)
  ;; A later round of outlining can leave an earlier helper doing nothing
  ;; but forwarding its own parameters. Only bypass generated helpers, never
  ;; a source entry, its argument checks, or an out-of-line user call.
  (let ((targets (make-array (length bodies) :initial-element nil)))
    (flet ((helper-p (index)
             (and (>= index first-helper)
                  ;; Later helpers were appended after recording policies.
                  (or (>= index (length policies)) (module-packaging-policy policies index)))))
      (loop for i from first-helper below (length bodies) when (helper-p i) do
        (let* ((body (aref bodies i)) (input (wasm-input body))
               (type (aref functions i)) (arity (aref (aref types type) 4)))
          (when (and (zerop (module-byte input))
                     (loop for j below arity
                           always (and (= (module-byte input) #x20) (= (module-uleb input) j))))
            (let ((opcode (module-byte input)))
              (when (member opcode '(#x10 #x12))
                (let ((target (module-uleb input)))
                  (when (and (= (1+ (wasm-input-position input)) (length body))
                             (= (module-byte input) #x0b)
                             (helper-p target) (= type (aref functions target)))
                    (setf (aref targets i) (cons opcode target)))))))))
      targets)))

(defun module-short-constants (pool counts globals)
  ;; In the ordinary layout each incumbent would pay one byte per
  ;; reference to leave the first 128 slots. Fill unused slots for free,
  ;; then displace the cheapest incumbents. All candidates cost the same
  ;; to define, so a failed marginal comparison ends the search.
  (let ((costs (make-array 128 :initial-element 0)))
    (dotimes (i (min 128 (length counts)))
      (setf (aref costs i) (aref counts (or (aref globals i) i))))
    (loop for cost across (sort costs #'<)
          for entry in (module-order-constants (loop for e being the hash-values of pool collect e))
          repeat (- 16383 (length counts)) ; stay within MODULE-SHORT-INDEX-SWAPS
          while (> (module-constant-pool-saving entry (module-pooled-constant-uses entry) 2) cost)
          collect entry)))

(defun module-layout-neighbors (bodies pinned indices)
  ;; INDICES initially contains disjoint swaps for short call operands.
  ;; Keep those assignments and all identity-sensitive indices. Order the
  ;; remaining two-byte slots by overlap with recent bodies, so an ordinary
  ;; gzip stream finds more matches within its 32 KiB history window.
  (let* ((count (length bodies)) (total (reduce #'+ bodies :key #'length)))
    ;; Bound the candidate scan and the storage for distinct sequences.
    (unless (and (< 128 count 8192) (< total 2097152))
      (return-from module-layout-neighbors indices))
    (let ((order (copy-seq indices)) (used (copy-seq pinned))
          (groups (make-hash-table :test 'eql :size (ash total -2)))
          (matches (make-array count :initial-element nil))
          (scores (make-array count :element-type 'fixnum :initial-element 0))
          (sizes (map 'vector #'length bodies))
          (left 0) (window 0) (near-left 0) (near-window 0))
      ;; Count each five-byte sequence once per body. Ignore ubiquitous
      ;; matches to bound update work and the influence of boilerplate.
      (loop for body across bodies for i from 0 do
        (loop with key = 0 for byte across body for j from 1 do
          (setf key (logand #xffffffffff (+ (ash key 8) byte)))
          (when (>= j 5)
            (let ((group (gethash key groups)))
              (cond ((null group) (setf (gethash key groups) (list 1 i)))
                    ((and (<= (car group) 16) (/= i (cadr group)))
                     (incf (car group)) (push i (cdr group))))))))
      ;; Keep one count per window for each useful sequence.
      (maphash (lambda (key group)
                 (declare (ignore key))
                 (when (<= 2 (car group) 16)
                   (setf (car group) 0)
                   (push 0 (cdr group))
                   (dolist (i (cddr group)) (push group (aref matches i)))))
               groups)
      (labels ((update (i delta near)
                 (dolist (group (aref matches i))
                   (let ((counter (if near (cdr group) group)))
                     (incf (car counter) delta)
                     (when (= (car counter) (if (plusp delta) 1 0))
                       (dolist (other (cddr group)) (incf (aref scores other) delta))))))
               (slide (left window index limit near)
                 (incf window (aref sizes index))
                 (update index 1 near)
                 (loop while (> window limit) do
                   (let ((old (aref order left)))
                     (decf window (aref sizes old))
                     (update old -1 near)
                     (incf left)))
                 (values left window))
               (best ()
                 ;; A few matches on a small wrapper can otherwise outrank
                 ;; much larger shared runs. Break ties in source order.
                 (let ((index nil) (score -1) (size 1))
                   (dotimes (i count index)
                     (let ((cost (+ 64 (aref sizes i))))
                       (when (and (zerop (sbit used i))
                                  (> (* (aref scores i) size) (* score cost)))
                         (setf index i score (aref scores i) size cost)))))))
        (dotimes (i 128) (setf (sbit used (or (aref order i) i)) 1))
        (dotimes (i count)
          (let ((index (cond ((< i 128) (or (aref order i) i))
                             ((plusp (sbit pinned i)) i)
                             (t (best)))))
            (setf (sbit used index) 1 (aref order i) index (aref indices index) i)
            ;; Reserve space for the next body and section framing. Nearby
            ;; matches receive extra credit for their shorter distance codes.
            (multiple-value-setq (left window) (slide left window index 28672 nil))
            (multiple-value-setq (near-left near-window) (slide near-left near-window index 2048 t)))))
      order)))

(defun module-write-compact-body (body edits indices globals)
  (let ((start 0))
    (loop for (from end kind argument operand-end) in edits do
      (ecase kind
        ((:call :forward :global :constant)
         (let ((index (case kind
                        (:call (and indices (aref indices argument)))
                        (:forward (or (aref indices argument) argument))
                        (:global (and globals (aref globals argument)))
                        (:constant (module-pooled-constant-index argument)))))
           (when index
             (wasm-append body start from)
             (when (eq kind :constant) (wasm-byte #x23))
             (wasm-u32 index)
             (setf start end))))
        (:null-branch
         (wasm-append body start from)
         (wasm-byte #xd5) ; br_on_null with the original br_if depth
         (wasm-append body argument operand-end)
         (setf start end))))
    (wasm-append body start)))

(defun compact-linked-wasm-code (bytes first-helper &key layout-globals policies (budget 2000000))
  "Shorten indices and null branches in a validated, stripped and fully linked core.
If short indices enable constant pooling, return the ordinary layout as a fallback."
  (handler-case
      (let ((sections (module-linked-code-sections bytes)))
        (unless (and (assoc 1 sections) (assoc 3 sections) (assoc 10 sections))
          (return-from compact-linked-wasm-code bytes))
        (let* ((function-input (wasm-input (cdr (assoc 3 sections))))
               (count (module-uleb function-input))
               (types (module-types (cdr (assoc 1 sections))))
               (functions (make-array count))
               (bodies (make-array count))
               (forwarders nil)
               (edits (make-array count :initial-element nil))
               (counts (make-array count :initial-element 0))
               (changed nil)
               (code (wasm-input (cdr (assoc 10 sections)))))
          (multiple-value-bind (pinned global-definitions exports elements)
              (when (or first-helper layout-globals)
                (handler-case (module-layout-pins sections count)
                  (unsupported-wasm-optimization (condition)
                    (when first-helper (error condition)))))
            (let* ((global-counts (when (and layout-globals pinned)
                                    (make-array (length global-definitions) :initial-element 0)))
                   (pool (when (and policies global-counts (< (length global-counts) 16383))
                           (make-hash-table :test 'equal)))
                   (eligible-p (when pool (module-policy-body-test policies budget))))
              (loop for (nil nil kind index) in (append exports elements)
                    for uses = (if (eq kind :call) counts global-counts)
                    when uses do (incf (aref uses index)))
              (dotimes (i count)
                (setf (aref functions i) (module-uleb function-input)))
              (module-layout-check-end function-input)
              (unless (= (module-uleb code) count) (unsupported-wasm-optimization))
              (dotimes (i count)
                (setf (aref bodies i) (module-span code (module-uleb code))))
              (module-layout-check-end code)
              (when (and first-helper policies (<= first-helper (length policies)))
                (setf forwarders (module-helper-forwarders bodies functions types first-helper policies)))
              (dotimes (i count)
                (let* ((body (aref bodies i))
                       (pool-p (and pool (funcall eligible-p i (length body))))
                       (forward-p (and forwarders (or (>= i (length policies))
                                                      (module-packaging-policy policies i))))
                       (local nil) (test-start nil) (branch-operand nil) (branch-end nil))
                  (module-read-body body (aref types (aref functions i)) types functions nil
                    (when first-helper
                      (lambda (opcode index start end)
                        ;; REF.FUNC (#xd2) always names the original wrapper.
                        ;; Skip chains and cycles. An ordinary call keeps the
                        ;; caller's handlers. A tail site must not lose a
                        ;; non-tail edge of a potentially recursive path.
                        (let* ((edge (and forward-p (member opcode '(#x10 #x12))
                                          (aref forwarders index)))
                               (target (and edge (or (= opcode #x10) (= (car edge) #x12))
                                            (not (aref forwarders (cdr edge))) (cdr edge))))
                          (when target (setf changed t))
                          (incf (aref counts (or target index)))
                          (push (list (1+ start) end (if target :forward :call) (or target index))
                                (aref edits i)))))
                    (lambda (opcode argument start end)
                      (when (and global-counts (member opcode '(#x23 #x24)))
                        (incf (aref global-counts argument))
                        (push (list (1+ start) end :global argument) (aref edits i)))
                      ;; Keep binary comparisons' right operands immediate.
                      ;; Saving one byte here can add a global load to a hot
                      ;; test. Other uses, including REF.I31, can still pool.
                      (when (and pool-p (member opcode '(#x41 #x42)) (= (- end start) 3)
                                 (not (and (< end (length body))
                                           (if (= opcode #x41)
                                               (<= #x46 (aref body end) #x4f)
                                               (<= #x51 (aref body end) #x5a)))))
                        (let ((entry (module-record-constant pool body start end
                                       (if (= opcode #x41) '(#x7f) '(#x7e)))))
                          (push (list start end :constant entry) (aref edits i))))
                      (cond
                        ((and branch-end (= opcode #x20) (= argument local))
                         ;; The taken edge discards the null reference. The
                         ;; fallthrough keeps the same reference that the second
                         ;; local.get would read. Retain the initial get or tee.
                         (push (list test-start end :null-branch branch-operand branch-end)
                               (aref edits i))
                         (setf changed t local nil test-start nil branch-end nil))
                        ((and test-start (not branch-end) (= opcode #x0d))
                         (setf branch-operand (1+ start) branch-end end))
                        ((and local (not test-start) (= opcode #xd1))
                         (setf test-start start))
                        (t
                         (setf local (when (member opcode '(#x20 #x22)) argument)
                               test-start nil branch-end nil)))))
                  (setf (aref edits i) (nreverse (aref edits i)))))
              (let* ((indices (when first-helper (module-short-index-swaps counts pinned)))
                     (order (if (and indices layout-globals)
                                (module-layout-neighbors bodies pinned indices)
                                indices))
                     (globals (when global-counts (module-short-index-swaps global-counts nil))))
                ;; ORDER selects each definition with its signature. INDICES
                ;; maps old operands and every export alias to the new slot.
                (flet ((encode (globals global-definitions)
                        (with-wasm-bytes
                          (wasm-append bytes 0 8)
                          (loop for (id . payload) in sections do
                            (module-write-section id
                              (case id
                                (3 (with-wasm-bytes
                                     (wasm-u32 count)
                                     (dotimes (i count)
                                       (wasm-u32 (aref functions (or (and order (aref order i)) i))))))
                                (6 (if globals
                                       (with-wasm-bytes
                                         (wasm-u32 (length globals))
                                         (dotimes (i (length globals))
                                           (let ((def (aref global-definitions (or (aref globals i) i))))
                                             (if (consp def)
                                                 (wasm-append payload (car def) (cdr def))
                                                 (module-write-constant-global def i)))))
                                       payload))
                                (9 (if (and indices elements)
                                       (with-wasm-bytes
                                         (module-write-compact-body payload elements indices globals))
                                       payload))
                                (7 (if exports
                                       (with-wasm-bytes
                                         (module-write-compact-body payload exports indices globals))
                                       payload))
                                (10 (with-wasm-bytes
                                      (wasm-u32 count)
                                      (dotimes (i count)
                                        (let* ((index (or (and order (aref order i)) i))
                                               (body (aref bodies index))
                                               (body-edits (aref edits index))
                                               (rewritten
                                                 (if body-edits
                                                     (with-wasm-bytes
                                                       (module-write-compact-body body body-edits indices globals))
                                                     body)))
                                          (wasm-u32 (length rewritten))
                                          (wasm-append rewritten)))))
                                (otherwise payload)))))))
                  ;; Compare complete layouts, including every body and
                  ;; section length. Reuse the same function permutation.
                  (let* ((ordinary (when (or changed (some #'identity indices) (some #'identity globals))
                                     (encode globals global-definitions)))
                         (best (if (and ordinary (<= (length ordinary) (length bytes)))
                                   (coerce ordinary '(simple-array (unsigned-byte 8) (*)))
                                   bytes))
                         (extra (when pool (module-short-constants pool global-counts globals))))
                    (when extra
                      (module-ensure-global-section sections)
                      (let* ((uses (concatenate 'vector global-counts
                                     (mapcar #'module-pooled-constant-uses extra)))
                             (pooled (encode (module-short-index-swaps uses nil)
                                             (concatenate 'vector global-definitions extra))))
                        (when (< (length pooled) (length best))
                          (return-from compact-linked-wasm-code
                            (values (coerce pooled '(simple-array (unsigned-byte 8) (*))) best)))))
                    best)))))))
    (unsupported-wasm-optimization () bytes)))
