;;;; sbcl --load ~/quicklisp/setup.lisp --script miriclj/build-wasi.lisp [miricl-repl.wasm]
(require :asdf)
(asdf:load-asd (merge-pathnames "../miricl.asd" *load-truename*))
(if (find-package :ql) (uiop:symbol-call :ql :quickload :miricl/wasmtime-native)
    (asdf:load-system :miricl/wasmtime-native))
(load (merge-pathnames "../scripts/repl-linked.lisp" *load-truename*))

(in-package #:miricl)
(named-readtables:in-readtable :miricl-wat)

(defun miriclj-wasi-program (bundle units)
  (let* ((bundle-path "/miriclj.wasm")
         (load-form (format nil "(progn (load ~S) (values))" bundle-path))
         (start-form "(miriclj::wasi-repl-start)")
         (line-prefix "(miriclj::wasi-repl-line \"")
         ;; This private CL driver has no user-facing CL history. Advance
         ;; CL:- and clear the transport in CL:+ before it shifts to CL:++.
         ;; Only an incomplete Clojure form should keep the submitted text.
         (clear-form "(progn (setq + nil) (values))")
         (eof-form "(miriclj::wasi-repl-eof)")
         (segments nil))
    (labels ((segment (bytes)
               (push (coerce bytes 'vector) segments)
               (1- (length segments)))
             (copy-data (bytes address)
               (wat-fragment #@(memory.init ,(segment bytes) ,address (i32.const 0) (i32.const ,(length bytes)))))
             (guest-string (text)
               (let ((name (loop for ch across text append (list (char-code ch) 0 0 0))))
                 (wat-fragment #@(block (result externref)
                   ,(copy-data name (wat-fragment #@(call $buffer (i32.const ,(length name)))))
                   (extern.convert_any
                     (call $make (i32.const 2) (i32.const 0) (i32.const ,(length text)) (f64.const 0)))))))
             (mount-file (path bytes)
               (wat-fragment #@(block
                 (local.set $path ,(guest-string path))
                 ,(copy-data bytes (wat-fragment #@(call $buffer (i32.const ,(length bytes)))))
                 (call $mount (local.get $path) (i32.const ,(length bytes))))))
             (call-guest (form)
               (wat-fragment #@(block
                 ,(copy-data (map 'vector #'char-code form) (wat-fragment #@(i32.const 0)))
                 (if (call $submit (i32.const ,(length form))) (then return))))))
      (let* ((wat #@(module
               (import "runtime" "memory" (memory 2))
               (import "runtime" "javascript-buffer" (func $buffer (param i32) (result i32)))
               (import "runtime" "javascript-make" (func $make (param i32 i32 i32 f64) (result eqref)))
               (import "runtime" "host-services" (table $services 1 funcref))
               (import "runtime" "thread-services" (table $threads 1 funcref))
               (import "runtime" "thread-active" (global $active (mut i32)))
               (import "runtime" "filesystem-mount" (func $mount (param externref i32)))
               (import "runtime" "evaluate-source" (func $evaluate (param i32) (result i32)))
               (import "runtime" "text-status" (global $status (mut i32)))
               (import "runtime" "format-error" (func $error (result i32)))
               (import "runtime" "unwind" (func $unwind))
               (import "runtime" "terminal-bundle-failed" (global $failed (mut i32)))
               (import "terminal" "fd_read" (func $read (param i32 i32 i32 i32) (result i32)))
               (import "terminal" "fd_write" (func $write (param i32 i32 i32 i32) (result i32)))
               (type $start-type (func))
               (import "runtime" "run-terminal" (func $terminal (param (ref $start-type))))
               (import "runtime" "linked-entries" (table $linked 1 funcref))
               (import "runtime" "finish-linked" (func $finish (param externref)))
               ,@(repl-link-entries units)
               (func $print (param $size i32)
                 (local $i i32) (local $iov i32) (local $count i32)
                 (local.set $iov (call $buffer (i32.const 12)))
                 (block $done (loop $more
                   (br_if $done (i32.eq (local.get $i) (local.get $size)))
                   (i32.store (local.get $iov) (local.get $i))
                   (i32.store offset=4 (local.get $iov) (i32.sub (local.get $size) (local.get $i)))
                   (if (call $write (i32.const 1) (local.get $iov) (i32.const 1) (i32.add (local.get $iov) (i32.const 8)))
                     (then unreachable))
                   (local.set $count (i32.load offset=8 (local.get $iov)))
                   (if (i32.eqz (local.get $count)) (then unreachable))
                   (local.set $i (i32.add (local.get $i) (local.get $count))) (br $more))))
               (func $submit (param $size i32) (result i32)
                 (call $print (call $evaluate (local.get $size)))
                 ;; The WASI command can report only success or failure.
                 (global.set $failed (i32.gt_u (global.get $status) (i32.const 2)))
                 (i32.ge_u (global.get $status) (i32.const 2)))
               (func $run
                 (local $path externref) (local $clock funcref) (local $end i32) (local $ch i32) (local $eof i32)
                 (local $stop i32)
                 ;; Embedded files have no host modification date. Mount before
                 ;; attaching the WASI clock, which uses the same scratch buffer.
                 (local.set $clock (table.get $services (i32.const 0)))
                 (table.set $services (i32.const 0) (ref.null func))
                 ,(mount-file bundle-path bundle)
                 (table.set $services (i32.const 0) (local.get $clock))
                 ;; The static resolver exists only during this load. It
                 ;; never advertises a dynamic native compiler service.
                 (table.set $linked (i32.const 0) (ref.func $lookup))
                 ,(copy-data (map 'vector #'char-code load-form) (wat-fragment #@(i32.const 0)))
                 (local.set $stop (call $submit (i32.const ,(length load-form))))
                 (call $finish (local.get $path))
                 (if (local.get $stop) (then return))
                 (global.set $active (i32.eqz (ref.is_null (table.get $threads (i32.const 0)))))
                 ,(call-guest start-form)
                 ;; The terminal facade reads one byte per call. Leave space below the
                 ;; source for its iovec, then hand the complete UTF-8 string to Lisp.
                 (loop $lines
                   ,(copy-data (map 'vector #'char-code line-prefix) (wat-fragment #@(i32.const 16)))
                   (local.set $end (i32.const ,(+ 16 (length line-prefix))))
                   (block $line (loop $bytes
                     (drop (call $buffer (i32.add (local.get $end) (i32.const 4))))
                     (i32.store (i32.const 0) (i32.const 12))
                     (i32.store (i32.const 4) (i32.const 1))
                     (if (call $read (i32.const 0) (i32.const 0) (i32.const 1) (i32.const 8)) (then unreachable))
                     (local.set $eof (i32.eqz (i32.load (i32.const 8))))
                     (br_if $line (local.get $eof))
                     (local.set $ch (i32.load8_u (i32.const 12)))
                     (br_if $line (i32.eq (local.get $ch) (i32.const 10)))
                     ;; Escape the two Common Lisp string delimiter/escape bytes.
                     (if (i32.or (i32.eq (local.get $ch) (i32.const 34)) (i32.eq (local.get $ch) (i32.const 92)))
                       (then (i32.store8 (local.get $end) (i32.const 92))
                             (local.set $end (i32.add (local.get $end) (i32.const 1)))))
                     (i32.store8 (local.get $end) (local.get $ch))
                     (local.set $end (i32.add (local.get $end) (i32.const 1))) (br $bytes)))
                   (if (i32.or (i32.eqz (local.get $eof))
                               (i32.gt_u (local.get $end) (i32.const ,(+ 16 (length line-prefix)))))
                     (then
                       ;; Keep the CR of CRLF for decoded source offsets.
                       ;; The guest appends LF and counts the pair as one line.
                       ;; Append the closing quote and parenthesis. The source now
                       ;; runs from byte 16 through END + 1, inclusive.
                       (i32.store16 (local.get $end) (i32.const 0x2922))
                       (local.set $end (i32.sub (local.get $end) (i32.const 14)))
                       (memory.copy (i32.const 0) (i32.const 16) (local.get $end))
                       (if (call $submit (local.get $end)) (then return))
                       ,(call-guest clear-form)))
                   (br_if $lines (i32.eqz (local.get $eof))))
                 ,(call-guest eof-form))
               (elem declare func $application-start)
               (func (export "start") (call $terminal (ref.func $application-start)))
               (func $application-start
                 (block $error (try_table (catch_all $error) (call $run) (return)))
                 (call $finish (ref.null extern))
                 (call $unwind)
                 (call $print (call $error))
                 (global.set $failed (i32.const 1)))
               ,@(loop repeat (length segments) collect (wat-fragment #@(data "")))))
             ;; Add large passive data segments as bytes, avoiding a multi-megabyte
             ;; escaped WAT string. MEMORY.INIT uses the same indices as the template.
             (data (miricl-compiler::with-wasm-bytes
                     (miricl-compiler::wasm-u32 (length segments))
                     (dolist (bytes (nreverse segments))
                       (miricl-compiler::wasm-byte 1)
                       (miricl-compiler::wasm-u32 (length bytes))
                       (miricl-compiler::wasm-append bytes)))))
        (wasm-with-section (wt:wat-to-wasm wat) 11 0 data)))))

(defun miriclj-wasi-image (command overlay snapshot)
  (multiple-value-bind (bundle units) (repl-link-bundle overlay)
    (let* ((prompt "user=> ")
           (wasi (repl-application-component (alexandria:read-file-into-byte-vector command)
                   (miriclj-wasi-program bundle units) :modules (mapcar #'linked-unit-bytes units) :prompt prompt))
           (image (alexandria:read-file-into-byte-vector snapshot)))
      (wasm-with-custom-section
        (wasm-with-custom-section wasi "miricl.node-compiler" image)
        "miricl.repl-bridge" (repl-bridge-core-wasm :prompt prompt)))))

(let* ((root (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
       (command (or (first (uiop:command-line-arguments)) (merge-pathnames "miricl-repl.wasm" root)))
       (bytes (miriclj-wasi-image command
                (merge-pathnames "build/miriclj/miriclj.wasm" root)
                (merge-pathnames "build/miriclj/miriclj-image.wasm" root)))
       (output (merge-pathnames "build/miriclj/miriclj-repl.wasm" root))
       (download (merge-pathnames "build/miriclj/site/miriclj-repl.wasm" root)))
  (with-open-file (stream output :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence bytes stream))
  (ensure-directories-exist download)
  (uiop:copy-file output download)
  (format t "Wrote ~A and ~A (~D bytes each)~%" output download (length bytes)))
