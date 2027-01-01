;;;; Resolve a recorded source file in the host filesystem or browser
;;;; mount. An embedding without a filesystem still serves open buffers.
(in-package #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp)

(js:define-import get-project-provider ("miriclLsp" "project") () :value)

(defun initialize-provider (session)
  (let ((provider (ignore-errors (get-project-provider))))
    (when (json-object-p provider)
      (setf (session-provider session) provider))))

(defun project-key (session uri)
  (when (stringp uri)
    (let ((key (js:from-js (js:invoke (session-provider session) "key" uri))))
      (when (stringp key) key))))

(defun recorded-source-path (session file &optional editor-file)
  ;; Absolute guest names already identify the mounted file. Relative
  ;; names start in the project, even when the editor opened a caller
  ;; elsewhere. Never reinterpret an unmapped client path as a guest path.
  (when (and (stringp file) (plusp (length file)))
    (let ((provider (and session (session-provider session))))
      (cond ((and (not editor-file) (char= (char file 0) #\/)) file)
            (provider
             (let ((path (ignore-errors (js:from-js (js:invoke provider "sourcePath" file)))))
               (when (stringp path) path)))
            ((and (not editor-file) (guest-source-path-p file))
             (ignore-errors (namestring (merge-pathnames file))))))))

(defun project-file-uri (session file)
  (when (and (session-provider session) (stringp file))
    (let* ((uri (js:from-js (js:invoke (session-provider session) "uri" file)))
           (key (project-key session uri))
           (docs (session-documents session)))
      ;; Escape spelling and Windows case can differ from the editor's.
      (when key
        (or (and (gethash uri docs) uri)
            (loop for spelling being the hash-keys of docs using (hash-value doc)
                  when (and (document-version doc) (equal (project-key session spelling) key))
                    return spelling)
            uri)))))

(defun verified-source-document (session file)
  ;; A live definition can come from an explicitly loaded file outside
  ;; the source list. Only use its recorded guest pathname. A client URI
  ;; is never a filename to open. Verify the declaration against the current source.
  (when (and (session-provider session) (stringp file))
    (checkpoint)
    (ignore-errors
      (let* ((path (recorded-source-path session file))
             (uri (and (guest-source-path-p path) (project-file-uri session path))))
        (when (and uri (not (gethash uri (session-documents session))))
          (with-open-file (input path :if-does-not-exist nil)
            (when input
              (let ((size (file-length input)))
                (when (and size (<= 0 size) (< size array-dimension-limit))
                  (let* ((text (make-string size)) (end (read-sequence text input))
                         (doc (snapshot uri nil (if (= size end) text (subseq text 0 end)))))
                    (analyze-document doc)
                    (unless (document-problems doc) doc)))))))))))

(defun module-definition (session module system member)
  ;; Prepared paths are never executed. A missing or ambiguous source
  ;; index simply leaves the definition unavailable.
  (let ((provider (session-provider session)))
    (or (when (and provider (stringp module))
          (let ((location
                  (ignore-errors
                    (js:from-js
                     (js:await-invoke provider "module"
                       module (or system js:+null+) (or member js:+null+)
                       (session-encoding session))))))
            (when (and (json-object-p location) (stringp (field location "uri"))) (js:array location))))
        js:+null+)))
