(miriclj::enter-namespace "kondo.loader-test" nil nil nil nil)
(load "/lsp.wasm")
(unless (and (equal miriclj::*current-namespace* "kondo.loader-test")
             (eq (miriclj::read-var "clojure.core/*ns*")
                 (miriclj::intern-namespace "kondo.loader-test")))
  (error "Loading the LSP changed the REPL namespace."))

;; Adapt the real server's diagnostics to the upstream harness. The
;; harness expects one-based code point positions and textual levels.
(in-package #:miricl-lsp)
(defun test-report (item)
  (let* ((range (field item "range"))
         (start (field range "start")) (end (field range "end")))
    (miriclj::vector-value
      (list (1+ (truncate (field start "line"))) (1+ (truncate (field start "character")))
            (1+ (truncate (field end "line"))) (1+ (truncate (field end "character")))
            (ecase (truncate (field item "severity")) (1 "error") (2 "warning") (3 "info"))
            (field item "code") (field item "message")))))

(miriclj::install-var
 "miriclj.kondo" "lint"
 (lambda (filename text)
   (let ((doc (snapshot (miriclj::require-text filename) 1 (miriclj::require-text text))))
     (analyze-document doc)
     ;; An odd map normally stops at the structural diagnostics pass.
     ;; Exercise the upstream missing-value rule on that same tree.
     (if (document-problems doc) (lint-reports doc)
         (let ((reports (diagnostics (make-session :encoding "utf-32") doc)))
           (miriclj::vector-value
            (loop for i below (truncate (field reports "length"))
                  collect (test-report (js:property reports i)))))))))
(in-package #:cl-user)
