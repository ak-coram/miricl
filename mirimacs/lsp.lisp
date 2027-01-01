;;;; GNU jsonrpc.el uses binary process coding and Content-Length frames.
;;;; Both language servers use the same framing at the pipe boundary.
(in-package #:miriel)

(defun editor-lsp-writer (deliver &optional (decode #'miricl-lsp::parse-message))
  ;; A write can stop anywhere, including inside a UTF-8 scalar, or
  ;; contain several messages. Allocate only as payload bytes arrive.
  (let ((line (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (cr nil) (size nil) (body nil) (index 0))
    (labels ((reset ()
               (setf (fill-pointer line) 0 cr nil size nil body nil index 0))
             (finish ()
               (let ((message (funcall decode body)) (length size))
                 (reset)
                 (funcall deliver message length)))
             (header (byte)
               (cond (cr
                      (unless (= byte 10) (error "Expected CRLF."))
                      (setf cr nil)
                      (cond ((plusp (length line))
                             (setf size (miricl-lsp::frame-header-field line size)
                                   (fill-pointer line) 0))
                            ((not size) (error "Missing LSP Content-Length."))
                            (t (setf body (make-array 0 :element-type '(unsigned-byte 8)))
                               (when (zerop size) (finish)))))
                     ((= byte 13) (setf cr t))
                     ((or (= byte 9) (<= 32 byte 126)) (vector-push-extend (code-char byte) line))
                     (t (error "Invalid LSP header.")))))
      (lambda (bytes)
        (if (null bytes)
            (funcall deliver :close 0)
            (handler-case
                (loop with pos = 0 while (< pos (length bytes)) do
                  (if body
                      (let* ((count (min (- size index) (- (length bytes) pos)))
                             (end (+ index count)))
                        (when (> end (length body))
                          (setf body (adjust-array body (min size (max end (* 2 index))))))
                        (replace body bytes :start1 index :start2 pos :end2 (+ pos count))
                        (incf pos count)
                        (setf index end)
                        (when (= index size) (finish)))
                      (progn (header (aref bytes pos)) (incf pos))))
              (error (condition)
                (reset)
                (el-error "Cannot send LSP message: ~A" (princ-to-string condition)))))))))

(defun editor-lsp-frame (body)
  (concatenate '(vector (unsigned-byte 8)) (miricl-lsp::frame-header body) body))

(defun editor-connect-lsp (dispatcher receive)
  ;; Only synchronized buffers and live definitions are visible here.
  ;; An editor's workspace URI never grants the server filesystem access.
  (editor-lsp-writer
   (funcall dispatcher
    (lambda (text) (funcall receive (editor-lsp-frame (miricl-utf8:encode (js:from-js text)))))
    :close (lambda () (funcall receive nil))
    :open-buffers-only t)))

(def-el "mirimacs--elisp-lsp-process" ()
  "Open an in-memory pipe to a new Emacs Lisp language server."
  (el-local-pipe "miriel" (lambda (receive)
                            (editor-connect-lsp #'miriel-lsp::connect-dispatcher receive))))

(def-el "mirimacs--common-lisp-lsp-process" ()
  "Open an in-memory pipe to a new Common Lisp language server."
  (el-local-pipe "miricl" (lambda (receive)
                            (editor-connect-lsp #'miricl-lsp::connect-dispatcher receive))))

(def-el "mirimacs--page-process" (endpoint lsp)
  "Open an inferior or language server pipe to one page document."
  (el-local-pipe
   (if lsp "page-lsp" "page-repl")
   (lambda (receive)
     ;; The private port transports complete JSON messages or REPL text.
     ;; In either direction false means end of stream.
     (let* ((callback
              (js:callback
               (lambda (value)
                 (let* ((text (js:from-js value))
                        (bytes (and text (miricl-utf8:encode text))))
                   (funcall receive (if (and bytes lsp) (editor-lsp-frame bytes) bytes)))
                 js:+undefined+)))
            (send (js:invoke endpoint "connect" (and lsp t) callback)))
       (if lsp
           (editor-lsp-writer
            (lambda (message size)
              (declare (ignore size))
              (js:call send (unless (eq message :close) message)))
            #'miricl-utf8:decode)
           (lambda (bytes) (js:call send (and bytes (miricl-utf8:decode bytes)))))))))
