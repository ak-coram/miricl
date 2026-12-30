;;; Minimal ERT assertions for selected upstream tests.  -*- lexical-binding: t; -*-

(define-error 'ert-test-failed "Test failed")

(defvar ert--infos nil)
(defmacro ert-info (spec &rest body)
  (unless (or (= (length spec) 1) (and (= (length spec) 3) (eq (cadr spec) :prefix)))
    (error "Unsupported ert-info specification %S" spec))
  `(let ((ert--infos (cons (cons ,(if (cdr spec) (caddr spec) "Info: ") ,(car spec))
                          ert--infos)))
     ,@body))

(defmacro ert-deftest (name args &rest body)
  ;; Run tests immediately in a fresh lexical scope. An upstream change
  ;; requiring tags, expected failures or a fixture needs explicit review.
  (when (stringp (car body)) (setq body (cdr body)))
  (when (or args (null body) (keywordp (car body)))
    (error "Unsupported test declaration for %s" name))
  `(let () ,@body ',name))

(defmacro should (form)
  `(or ,form (signal 'ert-test-failed (cons ',form ert--infos))))

;; The selected suites require their declared capabilities. A missing
;; prerequisite must fail this run instead of being counted as a pass.
(defmacro skip-unless (form) `(should ,form))

(defmacro should-not (form)
  `(if ,form (signal 'ert-test-failed (cons '(not ,form) ert--infos)) nil))

(defmacro should-error (form &rest keys)
  ;; In this subset all type arguments are quoted names. Use real Elisp
  ;; handler matching, so subtypes count and unrelated errors escape.
  (when (and keys
             (not (and (eq (car keys) :type) (null (cddr keys))
                       (eq (car (cadr keys)) 'quote) (symbolp (cadr (cadr keys))))))
    (error "Unsupported should-error options %S" keys))
  (let ((type (if keys (cadr (cadr keys)) 'error))
        (condition (make-symbol "condition")))
    `(or (condition-case ,condition (progn ,form nil)
           (,type ,condition))
         (signal 'ert-test-failed (append '(expected-error ,type ,form) ert--infos)))))
