;;;; Bootstrap packing round trips through the production reader. Test exports
;;;; exist only in this temporary artifact, never in a distributed image.
(let ((getter 'miricl-compiler::packing-fixture-value)
      (runtime 'cl-user::packing-fixture-value))
  (dolist (name (list getter (list 'setf getter)))
    (assert (miricl::compiler-library-definition-p (list 'defun name nil) nil)))
  (let ((form (list 'defun (list 'setf runtime) nil)))
    (assert (not (miricl::compiler-library-definition-p form nil)))
    (assert (miricl::compiler-library-definition-p form t))))

(labels ((unpack-bytes (packed expected-size)
           ;; Independent reference reader for the LZ parse, before the
           ;; production Wasm reader reconstructs any Lisp source objects.
           (let ((bytes (make-array expected-size :element-type '(unsigned-byte 8)))
                 (cursor 0) (used 0))
             (loop while (< cursor (length packed)) do
               (let ((token (aref packed cursor)))
                 (incf cursor)
                 (if (< token 64)
                     (dotimes (index (1+ token))
                       (assert (< cursor (length packed)))
                       (assert (< used expected-size))
                       (setf (aref bytes used) (aref packed cursor))
                       (incf cursor) (incf used))
                     (let* ((short (< token 128))
                            (distance-width (if short 1 2))
                            (count (+ 4 (mod token (if short 64 128)))))
                       (assert (<= (+ cursor distance-width) (length packed)))
                       (let ((distance (+ (aref packed cursor)
                                          (if short 0 (* 256 (aref packed (1+ cursor)))))))
                         (incf cursor distance-width)
                         (assert (<= 1 distance used))
                         (dotimes (index count)
                           (assert (< used expected-size))
                           (setf (aref bytes used) (aref bytes (- used distance)))
                           (incf used)))))))
             (assert (= used expected-size))
             bytes))
         (check (bytes)
           (let ((packed (miricl::runtime-library-tokens bytes)))
             (assert (equalp bytes (unpack-bytes packed (length bytes))))))
         (check-refinement (bytes)
           ;; Check the estimated-cost parse independently, even if the
           ;; adaptive coder ultimately prefers the original.
           (multiple-value-bind (tokens links) (miricl::runtime-library-tokens bytes)
             (assert links)
             (let* ((prices (miricl::library-symbol-prices tokens bytes))
                    (candidate (miricl::refine-library-tokens bytes links prices))
                    (packed (miricl::compress-runtime-library-bytes bytes)))
               (assert (equalp bytes (unpack-bytes candidate (length bytes))))
               (dolist (parse (list tokens candidate))
                 (assert (<= (length packed)
                             (length (miricl::range-encode-library-tokens parse bytes)))))))))
  ;; Cross literal and match token boundaries, exercise overlapping matches,
  ;; and move older matches outside the 16-bit distance window.
  (dolist (size '(0 1 3 4 63 64 65 68 69 70 127 128 129 131 132 256 512 65535 65536 65700))
    (check (make-array size :element-type '(unsigned-byte 8) :initial-element 42))
    (check (map '(vector (unsigned-byte 8)) (lambda (index) (mod index 256))
                (loop for index below size collect index))))
  (let* ((size (+ 65536 1024))
         (bytes (make-array size :element-type '(unsigned-byte 8)))
         (state 17))
    (dotimes (index size)
      (setf state (mod (+ (* state 1664525) 1013904223) (ash 1 32))
            (aref bytes index) (ldb (byte 8 24) state)))
    (replace bytes bytes :start1 65536 :start2 0 :end2 512)
    (check bytes))
  ;; Exercise greedy recovery after both work and input size exhaustion.
  (dolist (size '(110000 1048577))
    (check (make-array size :element-type '(unsigned-byte 8) :initial-element 42)))
  (let ((repeated (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 17)))
    (assert (< (length (miricl::compress-runtime-library-bytes repeated)) (length repeated))))
  ;; Many distances cover the same prefixes. Interrupt overlapping copies
  ;; to exercise reuse of a suffix only at the immediately preceding byte.
  (let ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 17)))
    (loop for index from 0 below (length bytes) by 257 do (setf (aref bytes index) 42))
    (check-refinement bytes))
  ;; Include both near and far copies.
  (let ((bytes (make-array 2048 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0)))
    (dotimes (index 512)
      (vector-push (mod (+ index (ash index -4)) 256) bytes))
    (dotimes (index 256)
      (vector-push (mod index 7) bytes))
    (dotimes (index 512)
      (vector-push (aref bytes index) bytes))
    (check-refinement bytes))
  ;; Six literals and a four-byte match take nine bytes. Taking the first
  ;; available match leaves two separate literal runs and costs more.
  (let* ((bytes (make-array 10 :element-type '(unsigned-byte 8)
                             :initial-contents '(1 0 1 1 0 1 1 1 0 1)))
         (packed (miricl::runtime-library-tokens bytes)))
    (assert (<= (length packed) (+ 1 6 2)))
    (assert (equalp bytes (unpack-bytes packed (length bytes)))))
  ;; A single literal and the longest distance-one short match fit in four bytes.
  (let ((repeated (make-array 68 :element-type '(unsigned-byte 8) :initial-element 17)))
    (assert (= (length (miricl::runtime-library-tokens repeated)) 4))))

(let* ((first-name (symbol-name (gensym "MIRICL-BOOTSTRAP-PACKAGE-")))
       (second-name (symbol-name (gensym "MIRICL-BOOTSTRAP-PACKAGE-")))
       (shared (make-symbol "SHARED"))
       (earlier (make-symbol "EARLIER"))
       (later (make-symbol "LATER")))
  (labels ((preamble (name imported exported)
             `(let ((package (or (find-package ,name)
                                 (make-package ,name :use '("CL")))))
                (shadowing-import ',imported package)
                (export ',exported package))))
    (let* ((initial (preamble first-name (list shared earlier) (list shared)))
           (subsequent (preamble first-name (list earlier later shared) (list shared earlier later)))
           (other-package (preamble second-name (list shared) (list shared)))
           ;; Ordinary source package operations must stay at their original
           ;; evaluation points, even when they mention an already seen symbol.
           (ordinary `(shadowing-import ',(list shared) (find-package ,first-name)))
           (forms (list initial ordinary subsequent other-package))
           (source (copy-tree forms))
           (imports (make-hash-table :test 'equal))
           (compacted (miricl::compact-bootstrap-package-forms forms imports)))
      (assert (equal forms source))
      (assert (equal (first compacted) (preamble first-name (list earlier shared) (list shared))))
      (assert (eq (second compacted) ordinary))
      (assert (equal (third compacted)
                     (preamble first-name (list later) (list earlier later))))
      (assert (equal (fourth compacted) other-package))
      ;; The compiler can reuse earlier and later imports in the same graph.
      ;; Equal names in a different package or private namespace are separate.
      (let* ((records `((4 "EARLIER" ,first-name 0) (4 "LATER" ,first-name 0)
                        (4 "SHARED" ,second-name 0) (4 "T" "COMMON-LISP" 0) (4 "NAME" "KEYWORD" 0)
                        (4 "LATER" ,second-name 0) (4 "SHARED" nil 0)
                        (4 "SHARED" nil 1) (4 "SHARED" nil 2) (4 "SHARED" ,first-name 1)
                        (3 "SHARED") (5 0 1 0)))
             (original (copy-tree records))
             (seeds (miricl::compiler-image-symbol-seeds records imports)))
        (assert (equal seeds (list earlier later shared t :name nil nil nil nil nil nil nil)))
        (miricl::compiler-image-records-string records seeds)
        (assert (equal records original))
        (assert (null (miricl::compiler-image-symbol-seeds (cons '(10 1) records) imports))))
      ;; Compare EQ symbol objects as well as package contents: replacing a
      ;; private symbol with a freshly interned namesake breaks native linkage.
      (unwind-protect
          (progn
            (mapc #'eval compacted)
            (dolist (symbol (list shared earlier later))
              (multiple-value-bind (found status) (find-symbol (symbol-name symbol) first-name)
                (assert (eq found symbol))
                (assert (eq status :external))))
            (assert (eq shared (find-symbol (symbol-name shared) second-name))))
        (dolist (name (list first-name second-name))
          (let ((package (find-package name)))
            (when package (delete-package package))))))))

(let* ((local 'miricl::%fasl-object) (shared 'miricl::%%while) (imported 'miricl::%map)
       (ambiguous 'miricl::%finish) (duplicate 'miricl::%%arithmetic-step)
       ;; Both names occur in both banks. A quoted reference in CLOS
       ;; reaches only the LOOP slot for the deliberately shared operator.
       (miricl::*clos-library-symbols*
         (list local shared imported ambiguous (make-symbol (symbol-name ambiguous))
               'miricl-js::%module-string :name))
       (miricl::*loop-library-symbols* (list local shared duplicate duplicate))
       (miricl::*shared-loop-symbols* (list shared duplicate))
       (imports (make-hash-table :test 'equal))
       (records '((4 "%FASL-OBJECT" nil 1) (4 "%%WHILE" nil 2) (4 "%MAP" "TEST" 0))))
  (setf (gethash "TEST" imports) (list imported))
  (assert (equal (miricl::compiler-image-symbol-seeds records imports) (list local shared imported)))
  (assert (null (miricl::compiler-image-symbol-seeds (cons '(10 1) records) imports)))
  ;; Leave wrong routes, fresh symbols, imports and duplicate bank slots
  ;; (including a repeated host identity) for the ordinary FASL reader.
  (assert (null (miricl::compiler-image-symbol-seeds
                  '((4 "%FASL-OBJECT" nil 2) (4 "%%WHILE" nil 1) (4 "%FASL-OBJECT" nil 0)
                    (4 "%fasl-object" nil 1) (4 "%FASL-OBJECT" "TEST" 1) (4 "%MAP" nil 1)
                    (4 "%MODULE-STRING" nil 1) (4 "NAME" nil 1)
                    (4 "%FINISH" nil 1) (4 "%%ARITHMETIC-STEP" nil 2))
                  imports))))

(let* ((miricl::*runtime-library-optimize-prefixes* nil)
       (directory (merge-pathnames
                   (format nil "miricl-library-codec-~D-~D/" (get-universal-time) (random most-positive-fixnum))
                   (uiop:temporary-directory)))
       (image (merge-pathnames "reader.wasm" directory))
       (fixture (merge-pathnames "forms.bin" directory))
       (strings-fixture (merge-pathnames "strings.bin" directory))
       (strings-expected (merge-pathnames "strings.json" directory))
       (compression-fixture (merge-pathnames "compression.json" directory))
       (compression-bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
       (strings
         (append
          (loop for length in '(0 1 4 5 63 64 127 128 8191 8192)
                collect (make-string length :initial-element (code-char 255)))
          (list (map 'string #'code-char (loop for code below 256 collect code))
                "ordinary ASCII text"
                (map 'string #'code-char '(0 127 128 255 256 1114111))
                (make-array 8 :element-type 'character :fill-pointer 5
                              :initial-element (code-char 255))
                (make-array 5 :element-type 'character
                              :displaced-to (make-string 8 :initial-element (code-char 255))
                              :displaced-index-offset 2))))
       (forms (list '(1 2 3) '(1 2 3) '(4 5 6) '(4 5 6)
                    '("marker" "marker") '("marker" "marker") '("marker" "marker")
                    '(7 . 8) '(7 . 8) (make-list 32 :initial-element 9)
                    (make-list 40 :initial-element 10)
                    '((1 2 3) (4 5 6)) '((1 2 3) (4 5 6))
                    (make-list 8 :initial-element 11) (make-list 9 :initial-element 11))))
  ;; Exercise the last two-byte CLOS reference and the first ULEB fallback
  ;; even when the interpreter's actual symbol bank fits entirely below it.
  (let* ((last (make-symbol "PRIVATE")) (next (make-symbol "PRIVATE"))
         (bank (append (make-list (1- (* 23 256))) (list last next))))
    (assert (equalp (miricl::runtime-library-bytes (list last next) bank 24)
                    #(62 255 24 128 46))))
  ;; Cross the first ULEB ID-width boundary and then replay every input.
  (let ((boundary (loop for index below (+ 128 16)
                        collect (list (+ 1000 index) (+ 2000 index) (+ 3000 index)))))
    (setf forms (append forms boundary boundary)))
  (ensure-directories-exist image)
  (with-open-file (out fixture :direction :output :element-type '(unsigned-byte 8))
    (write-sequence (miricl::runtime-library-bytes forms nil 24) out))
  (let* ((noise (make-array (+ 65536 1024) :element-type '(unsigned-byte 8)))
         (state 17)
         (cases (append
                  (list (miricl::runtime-library-bytes forms nil 24))
                  (loop for size in '(0 1 3 4 63 64 65 68 69 70 127 128 129 131 132 1024)
                        collect (make-array size :element-type '(unsigned-byte 8) :initial-element 255))
                  (list noise)))
         ;; Hand-encoded streams cover the distance cutoff independently of
         ;; the packer's match selection. The overlap case also checks recovery.
         (boundary-cases
           (append
            ;; Force the literal trees to their probability limits and then
            ;; reverse the bias. The LZ parser would collapse these runs.
            ;; Cross the individual/grouped context boundary, then reverse
            ;; the low bit within a single grouped context.
            (let* ((split miricl::+library-literal-split+)
                   (runs (loop for byte in (list 0 255 (1- split) split (1+ split) split)
                               append (loop repeat 4 collect (make-list 64 :initial-element byte)))))
              (list (list (apply #'append runs)
                          (coerce (loop for run in runs append (cons 63 run)) 'vector))))
            (loop for distance in '(255 256)
                  for match in '((64 255) (128 0 1))
                  for prefix = (loop for byte below distance collect byte)
                  for literals = (loop for start from 0 below distance by 64
                                       for end = (min (+ start 64) distance)
                                       append (cons (- end start 1) (subseq prefix start end)))
                  collect (list (append prefix (subseq prefix 0 4))
                                (coerce (append literals match) 'vector)))
            ;; Refinement can choose a two-byte distance even for a near copy.
            (list (list (make-list 5 :initial-element 42) #(0 42 128 1 0))
                  (list (make-list 68 :initial-element 42) #(0 42 127 1)))))
         ;; Bypass the LZ parser to send invalid instructions to the production
         ;; entropy decoder. Supply the intended length independently of tokens.
         (malformed
           (append
            (loop for (tokens length) in
              '(((128 0 0) 4) ((64 0) 4) ; Zero backward distances.
                ((128 1 0) 4) ((64 1) 4) ; No earlier output.
                ((0 42 128 2 0) 5) ((0 42 64 2) 5) ; Distance exceeds prefix.
                ((0 42) 0) ; Literal overrun.
                ((0 42 128 1 0) 4) ((0 42 64 1) 4) ; Match overrun.
                ((0 42) 2) ((0 42 64 1) 6) ; Output underrun.
                ((0 42 0 43) 1)) ; Trailing token.
              collect (list (miricl::range-encode-library-tokens
                              (coerce tokens 'vector) (make-array length :initial-element 42))
                            length))
            (let* ((bytes #(3 255 0 1 5 250 0 0 42))
                   (packed (miricl::compress-runtime-library-bytes bytes))
                   (length (length bytes))
                   (corrupt (copy-seq packed)))
              (setf (aref corrupt (1- (length corrupt)))
                    (logxor 1 (aref corrupt (1- (length corrupt)))))
              (append (loop for end below (length packed) collect (list (subseq packed 0 end) length))
                      (list (list corrupt length)
                            (list (concatenate 'vector packed #(0)) length)
                            (list packed (1+ length)) (list packed (1- length)))))
            '((#(0 0 1 255 255 255 255) 1) ; Initial code outside the range.
              (#() 16777216) (#() 4294967295))))) ; Huge lengths.
    (dotimes (index (length noise))
      (setf state (mod (+ (* state 1664525) 1013904223) (ash 1 32))
            (aref noise index) (ldb (byte 8 24) state)))
    (replace noise noise :start1 65536 :start2 0 :end2 512)
    (with-open-file (out compression-fixture :direction :output)
      (write-string "{\"valid\":[" out)
      (loop for (bytes packed) in
              (append (loop for bytes in cases
                            collect (list bytes (miricl::compress-runtime-library-bytes bytes)))
                      (loop for (raw tokens) in boundary-cases
                            collect (list raw (miricl::range-encode-library-tokens
                                               tokens (coerce raw 'vector)))))
            for first = t then nil do
        (unless first (write-char #\, out))
        (format out "[[~{~D~^,~}],~D,~D]" (coerce bytes 'list)
                (length compression-bytes) (length packed))
        (loop for byte across packed do (vector-push-extend byte compression-bytes)))
      (write-string "],\"invalid\":[" out)
      (loop for (bytes length) in malformed for first = t then nil do
        (unless first (write-char #\, out))
        (format out "[~D,~D,~D]" (length compression-bytes) (length bytes) length)
        (loop for byte across bytes do (vector-push-extend byte compression-bytes)))
      ;; The first table has duplicate spellings in different namespaces.
      ;; The others have valid entropy coding but malformed symbol records.
      (write-string "],\"symbolTables\":[" out)
      (let ((symbols (list (make-symbol "AB") :ab (make-symbol "AC") (make-symbol "")))
            (loop-kind (+ 2 (miricl::clos-primitive-op (first miricl::*loop-primitives*)))))
        (loop for (bytes count bank) in
                `((,(miricl::bootstrap-private-symbol-bytes symbols) ,(length symbols) 2)
                  (#(0 0) 1 0) (#(0 0 0) #xffffffff 0) ; Incomplete headers.
                  (#(0 1 0) 1 0) ; Prefix without a previous name.
                  (#(0 0 1) 1 0) (#(0 0 0 65) 1 0) ; Missing or trailing text.
                  (#(0 0 1 128) 1 0) ; Non-ASCII suffix.
                  (,(concatenate 'vector #(0 0 0 1 1 255)
                      (make-array 256 :initial-element 65)) 2 0) ; Name exceeds 255.
                  (#(8 0 0) 1 0) ; Invalid public flags.
                  (#(,loop-kind 0 0) 1 2)) ; LOOP primitive in the CLOS bank.
              for packed = (miricl::compress-runtime-library-bytes bytes)
              for first = t then nil do
          (unless first (write-char #\, out))
          (format out "[~D,~D,~D,~D,~D]" (length compression-bytes) (length packed)
                  (length bytes) count bank)
          (loop for byte across packed do (vector-push-extend byte compression-bytes))))
      (format out "],\"messages\":[~{[~{~D~^,~}]~^,~}]}"
              (map 'list (lambda (message) (map 'list #'char-code message)) miricl::*guest-errors*))))
  ;; A separate first-string encoding makes the writer's size decision visible
  ;; without relying on the dictionary IDs of the larger fixture.
  (dolist (string strings)
    (let* ((bytes (miricl::runtime-library-bytes (list string) nil 24))
           (length (length string))
           (header-width (max 1 (ceiling (integer-length length) 7)))
           (ordinary-size (+ 1 header-width
                             (loop for char across string
                                   sum (max 1 (ceiling (integer-length (char-code char)) 7)))))
           (byte-string-p (every (lambda (char) (<= (char-code char) 255)) string))
           (raw-size (+ 1 5 length)))
      (assert (= (length bytes) (if byte-string-p (min ordinary-size raw-size) ordinary-size)))
      (let ((header 0) (shift 0))
        (loop for index from 1 for byte = (aref bytes index) do
          (setf header (logior header (ash (logand byte 127) shift)))
          (unless (logbitp 7 byte) (return))
          (incf shift 7))
        (assert (= (logand header #x7fffffff) length))
        (assert (eq (logbitp 31 header) (and byte-string-p (< raw-size ordinary-size)))))))
  ;; First occurrence introduces a string ID; the later source spines may
  ;; replay completed forms containing references, retaining fresh strings.
  (with-open-file (out strings-fixture :direction :output :element-type '(unsigned-byte 8))
    (write-sequence
     (miricl::runtime-library-bytes
      (loop for string in strings append (loop repeat 3 collect (list 'list string string))) nil 24) out))
  (with-open-file (out strings-expected :direction :output)
    (format out "[~{[~{~D~^,~}]~^,~}]~%"
            (mapcar (lambda (string) (map 'list #'char-code string)) strings)))
  (let* ((text (miricl::interpreter-wat :compiler nil))
         (hooks (format nil "
(func (export ~S) (param $length i32)
 (global.set $text-output-length (i32.const 0))
 (global.set $cursor (i32.const 0)) (global.set $limit (local.get $length))
 (call $prepare-library-reader))
(func (export ~S) (result externref) (extern.convert_any (call $read-library-literal)))
(func (export ~S) (result i32) (array.len (global.get $clos-library-symbols)))
(func (export ~S) (param $index i32) (result externref)
 (extern.convert_any (array.get $objects (global.get $clos-library-symbols) (local.get $index))))
(func (export ~S) (param $value externref)
 (drop (call $set-symbol-value (call $symbol (i32.const ~D))
   (ref.cast (ref null eq) (any.convert_extern (local.get $value))))))
(func (export ~S) (param externref externref) (result i32)
 (ref.eq (ref.cast (ref null eq) (any.convert_extern (local.get 0)))
         (ref.cast (ref null eq) (any.convert_extern (local.get 1)))))
(func (export ~S) (param externref) (result externref)
 (extern.convert_any (call $car (ref.cast (ref null eq) (any.convert_extern (local.get 0))))))
(func (export ~S) (param externref) (result externref)
 (extern.convert_any (call $cdr (ref.cast (ref null eq) (any.convert_extern (local.get 0))))))
(func (export ~S) (global.set $library-read-budget (i32.const 0)))
(func (export ~S) (param $start i32) (param $size i32) (param $length i32)
  ;; The decoder reuses the preceding evaluation's text output as binary scratch.
  (global.set $text-output-length (i32.const 0))
  (call $unpack-library-bytes
    (array.new_data $bootstrap-bytes $test-library-packed-data (local.get $start) (local.get $size))
    (local.get $length)))
(func (export ~S) (param $start i32) (param $size i32) (param $length i32) (result externref)
  (global.set $text-output-length (i32.const 0))
  (global.set $cursor (i32.const 37)) (global.set $limit (i32.const 91))
  (extern.convert_any (call $unpack-bytes
    (array.new_data $bootstrap-bytes $test-library-packed-data (local.get $start) (local.get $size))
    (local.get $length))))
(func (export ~S) (param $names externref) (param $index i32) (result i32)
  (array.get_u $bootstrap-names
    (ref.cast (ref $bootstrap-names) (any.convert_extern (local.get $names))) (local.get $index)))
(func (export ~S) (param $names externref) (result i32)
  (array.len (ref.cast (ref $bootstrap-names) (any.convert_extern (local.get $names)))))
(func (export ~S) (result i32 i32) (global.get $cursor) (global.get $limit))
(func (export ~S) (param $data externref) (param $count i32) (param $bank i32) (result externref)
  (extern.convert_any (call $decode-symbol-names
    (ref.cast (ref $bootstrap-names) (any.convert_extern (local.get $data)))
    (local.get $count) (local.get $bank))))
(func (export ~S) (param $code i32) (result i32 i32)
  (global.set $cursor (i32.const 1))
  (call $emit-guest-error (local.get $code))
  (global.get $cursor))
~A
" "test-library-prepare" "test-library-read" "test-library-clos-count" "test-library-clos-symbol"
                    "test-library-bind"
                    (miricl::runtime-symbol-id '*) "test-library-same" "test-library-car"
                    "test-library-cdr" "test-library-exhaust" "test-library-unpack"
                    "test-bootstrap-names-unpack" "test-bootstrap-names-byte"
                    "test-bootstrap-names-length" "test-bootstrap-names-state"
                    "test-bootstrap-symbol-table" "test-guest-error"
                    (format nil "(data $test-library-packed-data \"~{\\~2,'0X~}\")"
                            (coerce compression-bytes 'list)))))
    (with-open-file (out image :direction :output :element-type '(unsigned-byte 8))
      (write-sequence
       (wasmtime:wat-to-wasm
        (miricl::runtime-prune-wat (concatenate 'string (subseq text 0 (position #\) text :from-end t)) hooks ")"))) out)))
  (uiop:run-program (list "node" (namestring (asdf:system-relative-pathname :miricl "tests/runtime-library-codec.mjs"))
                         (namestring image) (namestring fixture)
                         (namestring strings-fixture) (namestring strings-expected)
                         (namestring compression-fixture))
                    :output *standard-output* :error-output *error-output*))
