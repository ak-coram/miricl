;;;; Host distribution packaging; compiler and internal bootstrap images stay bare.
(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

;; Only the embedded adapter instantiates this module. The main runtime
;; stays import-free and its Wasmtime host needs no JS string built-ins.
(defun javascript-string-reader-wat (bulk)
  (labels ((unit (&optional (index '(local.get $i)))
             (if bulk
                 `(array.get_u $units (local.get $data) ,index)
                 `(call $unit (local.get $s) ,index)))
           (lane (k)
             ;; A surrogate can straddle two blocks. Keep I at the first
             ;; unit until we have validated both halves. On failure return
             ;; that JS index as an immediate, never a partial string.
             `(,@(when (plusp k) '((br_if $emit (i32.eq (local.get $i) (local.get $n)))))
               (local.set $c ,(unit))
               (if (i32.lt_u (i32.sub (local.get $c) (i32.const ,#xd800)) (i32.const 2048))
                 (then
                   (if (i32.or (i32.ge_u (local.get $c) (i32.const ,#xdc00))
                         (i32.eq (i32.add (local.get $i) (i32.const 1)) (local.get $n)))
                     (then (return (ref.i31 (local.get $i)))))
                   (local.set $low (i32.sub ,(unit '(i32.add (local.get $i) (i32.const 1)))
                                            (i32.const ,#xdc00)))
                   (if (i32.ge_u (local.get $low) (i32.const 1024))
                     (then (return (ref.i31 (local.get $i)))))
                   (local.set $c (i32.add (i32.const 65536)
                     (i32.add (i32.shl (i32.sub (local.get $c) (i32.const ,#xd800)) (i32.const 10))
                              (local.get $low))))
                   (local.set $i (i32.add (local.get $i) (i32.const 1)))))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (local.set $chunk (i32x4.replace_lane ,k (local.get $chunk) (local.get $c)))
               (local.set $count (i32.add (local.get $count) (i32.const 1))))))
    (wat-fragment
      #@(func (export ,(if bulk "bulk" "direct")) (param $s externref) (result eqref)
        (local $n i32) (local $i i32) (local $j i32) (local $count i32)
        (local $c i32) (local $low i32) (local $chunk v128)
        (local $data (ref $units)) (local $blocks (ref $array-blocks)) (local $trim (ref $array-blocks))
        (if (i32.eqz (call $test (local.get $s))) (then (return (ref.null eq))))
        (local.set $n (call $length (local.get $s)))
        (if (i32.gt_u (local.get $n) (i32.const 536870910)) (then (return (ref.null eq))))
        ,@(when bulk
            '((local.set $data (if (result (ref $units)) (i32.le_u (local.get $n) (array.len (global.get $buffer)))
                (then (global.get $buffer)) (else (array.new_default $units (local.get $n)))))
              (drop (call $copy (local.get $s) (local.get $data) (i32.const 0)))))
        (local.set $blocks (array.new_default $array-blocks
          (i32.shr_u (i32.add (local.get $n) (i32.const 3)) (i32.const 2))))
        ;; Widen four units at once until a block needs pair decoding.
        (block $mixed (loop $bmp
          (br_if $mixed (i32.gt_u (i32.add (local.get $i) (i32.const 4)) (local.get $n)))
          (local.set $chunk (i32x4.splat ,(unit)))
          ,@(loop for k from 1 to 3 collect
              `(local.set $chunk (i32x4.replace_lane ,k (local.get $chunk)
                ,(unit `(i32.add (local.get $i) (i32.const ,k))))))
          (br_if $mixed (v128.any_true (i32x4.lt_u
            (i32x4.sub (local.get $chunk) (i32x4.splat (i32.const 55296)))
            (i32x4.splat (i32.const 2048)))))
          (array.set $array-blocks (local.get $blocks) (local.get $j) (local.get $chunk))
          (local.set $j (i32.add (local.get $j) (i32.const 1)))
          (local.set $i (i32.add (local.get $i) (i32.const 4)))
          (br $bmp)))
        (local.set $count (local.get $i))
        (block $done (loop $step
          (br_if $done (i32.eq (local.get $i) (local.get $n)))
          (local.set $chunk (v128.const i32x4 0 0 0 0))
          (block $emit ,@(loop for k below 4 append (lane k)))
          (array.set $array-blocks (local.get $blocks) (local.get $j) (local.get $chunk))
          (local.set $j (i32.add (local.get $j) (i32.const 1)))
          (br $step)))
        ;; Simple strings own exactly CEILING(count / 4) blocks. Only
        ;; combining enough pairs to save a whole block requires a copy.
        (if (i32.ne (local.get $j) (array.len (local.get $blocks)))
          (then
            (local.set $trim (array.new_default $array-blocks (local.get $j)))
            (array.copy $array-blocks $array-blocks (local.get $trim) (i32.const 0)
              (local.get $blocks) (i32.const 0) (local.get $j))
            (local.set $blocks (local.get $trim))))
        (struct.new $packed-vector (i32.const 0) (local.get $count) (i32.const 1) (local.get $blocks))))))

(defun javascript-string-module-wat ()
  #@(module
    ,(packed-vector-types-wat)
    (type $units (array (mut i16)))
    (import "wasm:js-string" "test" (func $test (param externref) (result i32)))
    (import "wasm:js-string" "length" (func $length (param externref) (result i32)))
    (import "wasm:js-string" "charCodeAt" (func $unit (param externref i32) (result i32)))
    (import "wasm:js-string" "intoCharCodeArray" (func $copy (param externref (ref null $units) i32) (result i32)))
    ;; One private buffer per VM for short inputs. The built-ins cannot
    ;; call user JS. Only the prefix written by this call is read.
    (global $buffer (ref $units) (array.new_default $units (i32.const 256)))
    ,(javascript-string-reader-wat nil)
    ,(javascript-string-reader-wat t)))

(defvar *image-javascript-adapter-cache* nil)

(defun image-javascript-adapter-bytes ()
  ;; Content identity, rather than timestamps, also catches rapid edits and
  ;; replacement of source files while a persistent host compiler remains live.
  (let* ((names '("package.json" "package-lock.json"
                  "scripts/build-adapter.mjs" "scripts/miricl.mjs" "scripts/javascript-inspection.mjs"
                  "scripts/dev-repl.mjs" "scripts/dev-filesystem.mjs"
                  "scripts/dev-status.mjs" "scripts/loopback.mjs"))
         (reader (javascript-string-module-wat))
         (sources (cons reader
                        (loop for name in names collect
                          (uiop:read-file-string (asdf:system-relative-pathname :miricl name)
                                                 :external-format :utf-8)))))
    (unless (equal sources (first *image-javascript-adapter-cache*))
      (uiop:with-temporary-file (:stream stream :pathname file :type "gz"
                                        :element-type '(unsigned-byte 8))
        (close stream)
        ;; Node's built-in gzip is packaging tooling, not a compiler pass or a
        ;; shipped dependency. Compression keeps the complete adapter compact.
        (uiop:with-temporary-file (:stream out :pathname helper :type "wasm"
                                          :element-type '(unsigned-byte 8))
          (write-sequence (wasm-without-debug-names (wt:wat-to-wasm reader)) out)
          (close out)
          (uiop:run-program
            (list (or (uiop:getenv "NODE") "node")
                  (namestring (asdf:system-relative-pathname :miricl "scripts/build-adapter.mjs"))
                  "--embedded" (namestring file) (namestring helper))
            :output *standard-output* :error-output *error-output*))
        (with-open-file (input file :element-type '(unsigned-byte 8))
          (let ((bytes (make-array (file-length input) :element-type '(unsigned-byte 8))))
            (read-sequence bytes input)
            (unless (and (> (length bytes) 2) (= (aref bytes 0) #x1f) (= (aref bytes 1) #x8b))
              (error "Adapter packager did not produce gzip bytes: ~A" file))
            (setf *image-javascript-adapter-cache* (list sources bytes))))))
    (second *image-javascript-adapter-cache*)))

(defun image-with-javascript-adapter (bytes)
  "Append the matching gzip adapter to a freshly built core runtime image."
  (unless (and (typep bytes '(vector (unsigned-byte 8))) (>= (length bytes) 8)
               (equalp (subseq bytes 0 8) #(0 97 115 109 1 0 0 0)))
    (error "Expected core Wasm bytes before embedding the JavaScript adapter."))
  (let ((position 8) (limit (length bytes)))
    (labels ((word (end)
               (let ((value 0))
                 (loop for shift from 0 below 35 by 7 do
                   (when (>= position end) (error "Truncated image section length at ~D." position))
                   (let ((byte (aref bytes position)))
                     (incf position)
                     (when (and (= shift 28) (> byte 15)) (error "Image section length exceeds u32."))
                     (incf value (ash (logand byte 127) shift))
                     (when (< byte 128) (return-from word value))))
                 (error "Invalid image section length."))))
      (loop while (< position limit) do
        (let* ((kind (aref bytes position))
               (length (progn (incf position) (word limit)))
               (end (+ position length)))
          (when (> end limit) (error "Image section exceeds its container at ~D." position))
          (when (zerop kind)
            (let ((length (word end)) (name "miricl.adapter.gz"))
              (when (> length (- end position)) (error "Truncated image custom section name."))
              (when (and (= length (length name))
                         (loop for char across name for index from position
                               always (= (char-code char) (aref bytes index))))
                (error "Image already has an embedded JavaScript adapter."))))
          (setf position end)))))
  (wasm-with-custom-section bytes "miricl.adapter.gz" (image-javascript-adapter-bytes)))
