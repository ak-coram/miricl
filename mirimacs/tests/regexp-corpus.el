;;; Export match-register checks from the GNU Emacs regexp resources. -*- lexical-binding: t; -*-

;; Run with emacs -Q --batch -l mirimacs/tests/regexp-corpus.el and
;; redirect stdout to a temporary .el file. The editor can then run
;; the cases without the external files or a working ERT installation.
(require 'cl-lib)
(load (expand-file-name "../../miriel/upstream/test/src/regex-emacs-tests.el"
                        (file-name-directory load-file-name)) nil t)

(let ((match (symbol-function 'string-match))
      (check (symbol-function 'regex-tests-match))
      cases)
  (cl-labels
      ((record-case
        (pattern string)
        (let ((result (condition-case nil
                          (and (funcall match pattern string) (match-data))
                        (invalid-regexp 'invalid-regexp))))
          (push (list (substring-no-properties pattern)
                      (substring-no-properties string) (and case-fold-search t) result)
                cases)))
       (run
        (suite)
        (let ((previous cases) (failures (funcall suite)))
          (when failures (error "%s failed on the reference Emacs with %S" suite failures))
          (when (eq previous cases) (error "No inputs captured for %s" suite)))))
    ;; Use the upstream parsers, flags and whitelists. Three of the
    ;; parsers call the common comparator. PCRE calls string-match
    ;; directly while narrowed to an input line.
    (cl-letf (((symbol-function 'regex-tests-match)
               (lambda (pattern string &rest args)
                 (save-match-data (record-case pattern string))
                 (apply check pattern string args))))
      (run 'regex-tests-BOOST)
      (cl-letf (((symbol-function 'string-match)
                 (lambda (pattern string &rest args)
                   (when (buffer-narrowed-p)
                     (save-match-data (record-case pattern string)))
                   (apply match pattern string args))))
        (run 'regex-tests-PCRE))
      (run 'regex-tests-PTESTS)
      (run 'regex-tests-TESTS)))
  (let ((print-escape-newlines t) (print-escape-control-characters t)
        (print-level nil) (print-length nil))
    (prin1
     `(with-temp-buffer
        (set-syntax-table (copy-syntax-table))
        (modify-syntax-entry ?_ "w")
        (let ((i 0) failures)
          (dolist (test ',(reverse cases))
            (setq i (1+ i))
            (let* ((case-fold-search (nth 2 test))
                   (got (condition-case err
                            (and (string-match (car test) (cadr test)) (match-data))
                          (error (car err)))))
              (unless (equal got (nth 3 test)) (push (list i test got) failures))))
          (unless (= i ,(length cases)) (error "Not every exported case ran"))
          (list i (length failures) (nreverse failures)))))
    (terpri)))
