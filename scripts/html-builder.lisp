;;;; Shared builder for standalone, offline browser pages.
(require :asdf)

(defun html-repl-base64 (bytes)
  "Encode image payload octets without adding a build dependency."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for start from 0 below (length bytes) by 3
            for remaining = (- (length bytes) start)
            for bits = (logior (ash (aref bytes start) 16)
                               (if (> remaining 1) (ash (aref bytes (1+ start)) 8) 0)
                               (if (> remaining 2) (aref bytes (+ start 2)) 0))
            do (write-char (char alphabet (ldb (byte 6 18) bits)) out)
               (write-char (char alphabet (ldb (byte 6 12) bits)) out)
               (write-char (if (> remaining 1) (char alphabet (ldb (byte 6 6) bits)) #\=) out)
               (write-char (if (> remaining 2) (char alphabet (ldb (byte 6 0) bits)) #\=) out)))))

(defparameter *browser-page-root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))

(defun browser-compressed-image (bytes)
  "Embed a level-9 gzip image; MIRICL.INSTANTIATE decompresses it in the browser."
  (uiop:with-temporary-file (:stream out :pathname image :type "wasm"
                                    :element-type '(unsigned-byte 8))
    (write-sequence bytes out)
    (finish-output out)
    (let ((compressed (pathname (concatenate 'string (namestring image) ".gz"))))
      (unwind-protect
          (progn
            (uiop:run-program
              (list (or (uiop:getenv "NODE") "node")
                    (namestring (merge-pathnames "scripts/compress-images.mjs" *browser-page-root*))
                    (namestring image)))
            (with-open-file (in compressed :element-type '(unsigned-byte 8))
              (let ((payload (make-array (file-length in) :element-type '(unsigned-byte 8))))
                (read-sequence payload in)
                (html-repl-base64 payload))))
        (uiop:delete-file-if-exists compressed)))))

(defun browser-inline-module (pathname)
  "Embed these project modules together, resolving their static imports locally."
  (let ((source
          (with-output-to-string (out)
            (dolist (line (uiop:read-file-lines pathname :external-format :utf-8))
              (unless (uiop:string-prefix-p "import " line)
                (write-line (if (uiop:string-prefix-p "export " line)
                                (subseq line (length "export ")) line)
                            out))))))
    (when (search "</script" source :test #'char-equal)
      (error "Embedded module ~A contains an HTML script terminator." pathname))
    source))

(defun browser-example-sources (root)
  ;; Keep the editable sources outside both the runtime and JS strings.
  (with-output-to-string (out)
    (dolist (name '("compilation" "diagnostics" "cost" "bindings" "timetable"
                    "seats" "receipt" "compiler-notes" "stock" "chess" "inspection"))
      (let* ((file (merge-pathnames (format nil "scripts/examples/~A.lisp" name) root))
             (source (uiop:read-file-string file :external-format :utf-8)))
        (when (search "</script" source :test #'char-equal)
          (error "~A contains an HTML script terminator." file))
        (format out "<script id=\"miricl-example-~A\" type=\"text/plain\">~A</script>~%"
                name source)))))

(defun build-browser-page (template-name output-name output-directory &key (compiler t) image)
  (let* ((root *browser-page-root*)
         (output (uiop:ensure-directory-pathname output-directory))
         (path (merge-pathnames output-name output))
         (template (uiop:read-file-string (merge-pathnames template-name root)
                                          :external-format :utf-8))
         ;; The image owns its adapter. Inline only the generic loader as a
         ;; classic script, so workers and pages also run directly from file://.
         (loader (uiop:run-program
                   (list (or (uiop:getenv "NODE") "node")
                         (namestring (merge-pathnames "scripts/build-adapter.mjs" root))
                         "--inline-loader")
                   :output :string :error-output *error-output* :external-format :utf-8)))
    ;; Explicit distribution input avoids rebuilding the compiler when CI reuses
    ;; matching runtime artifacts. Ordinary callers still build current sources.
    (unless image
      (asdf:load-asd (merge-pathnames "miricl.asd" root))
      (if (find-package :ql) (uiop:symbol-call :ql :quickload :miricl) (asdf:load-system :miricl)))
    (let ((replacements
            (list (cons "@@MIRICL_LOADER@@" loader)
                  (cons "@@MIRICL_WASM@@"
                        (browser-compressed-image
                         (if image
                             (with-open-file (in image :element-type '(unsigned-byte 8))
                               (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                 (read-sequence bytes in) bytes))
                             (uiop:symbol-call :miricl :image-with-javascript-adapter
                               (uiop:symbol-call :miricl :interpreter-wasm
                                                 :compiler compiler :native-compiler compiler))))))))
      (dolist (replacement replacements)
        (let ((start (search (car replacement) template)))
          (unless (and start (not (search (car replacement) template :start2 (1+ start))))
            (error "Expected exactly one ~A marker in the HTML template." (car replacement)))))
      (when (search "@@MIRICL_WORKSHEET_CSS@@" template)
        (push (cons "@@MIRICL_WORKSHEET_CSS@@"
                    (uiop:read-file-string (merge-pathnames "app-common/worksheet.css" root)
                                           :external-format :utf-8))
              replacements))
      (when (search "@@MIRICL_EXAMPLE_SOURCES@@" template)
        (push (cons "@@MIRICL_EXAMPLE_SOURCES@@" (browser-example-sources root)) replacements)
        (push (cons "@@MIRICL_CHESS@@"
                    (uiop:run-program
                     (list (or (uiop:getenv "NODE") "node")
                           (namestring (merge-pathnames "scripts/build-repl-modules.mjs" root)))
                     :output :string :error-output *error-output*)) replacements))
      (dolist (entry '(("@@MIRICL_SESSION_STORE@@" . "app-common/session-store.mjs")
                       ("@@MIRICL_REPL_MODULES@@" . "app-common/repl-modules.mjs")
                       ("@@MIRICL_REPL_EXAMPLES@@" . "scripts/repl-examples.mjs")
                       ("@@MIRICL_REPL_DIAGNOSTICS@@" . "scripts/repl-diagnostics.mjs")
                       ("@@MIRICL_REPL_DEBUGGER@@" . "scripts/repl-debugger.mjs")
                       ("@@MIRICL_REPL_INSPECTOR@@" . "scripts/repl-inspector.mjs")
                       ("@@MIRICL_DEV_STATUS@@" . "scripts/dev-status.mjs")
                       ("@@MIRICL_REPL_DEVELOPMENT@@" . "scripts/repl-development.mjs")
                       ("@@MIRICL_REPL_CLIENT@@" . "scripts/repl-client.mjs")
                       ("@@MIRICL_SESSION_APP@@" . "app-common/app.mjs")))
        (when (search (car entry) template)
          (push (cons (car entry) (browser-inline-module (merge-pathnames (cdr entry) root)))
                replacements)))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede
                               :external-format :utf-8)
        (loop with position = 0
              for start = (search "@@MIRICL_" template :start2 position)
              do (write-string template out :start position :end start)
              while start
              do (let ((replacement (find-if (lambda (entry)
                                               (let ((end (+ start (length (car entry)))))
                                                 (and (<= end (length template))
                                                      (string= (car entry) template
                                                               :start2 start :end2 end))))
                                             replacements)))
                   (unless replacement (error "Unknown HTML template marker at ~D." start))
                   (write-string (cdr replacement) out)
                   (setf position (+ start (length (car replacement))))))))
    (format t "Wrote ~A (~:D bytes). Open it directly in a browser.~%"
            path (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))))
