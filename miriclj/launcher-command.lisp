;;;; Local terminal actions. Keep arguments and source text out of the Lisp reader.
(progn (in-package :miriclj) (values))
(progn
  ;; External Clojure images can run commands without the terminal prelude.
  (defvar *launcher-argument-binding* nil)
  (js:define-import command-argc ("miriclCommand" "argc") () :i32)
  (js:define-import command-arg ("miriclCommand" "arg") (:i32) :string)
  (js:define-import command-count ("miriclCommand" "actionCount") () :i32)
  (js:define-import command-kind ("miriclCommand" "kind") (:i32) :string)
  (js:define-import command-value ("miriclCommand" "value") (:i32) :string)
  (values))

(progn
  (defun command-source (file &optional input)
    ;; File-local namespace changes don't move the caller into that namespace.
    (let ((*current-namespace* *current-namespace*)
          (source (or input (with-open-file (stream file) (input-contents stream)))))
      ;; Treat an executable script's shebang as a comment, keeping line numbers.
      (when (and (>= (length source) 2) (string= "#!" source :end2 2))
        (setf (char source 0) #\;))
      (call-with-var-bindings
       (list (cons (var-at "clojure.core/*file*") file))
       (lambda () (eval-source source :file file)))))

  (defun command-main (namespace arguments)
    (let ((name (qualified-name namespace "-main")))
      (unless (find-var name)
        ;; Search the project root using Clojure namespace-to-path conventions.
        (when (or (zerop (length namespace))
                  (find-if (lambda (c) (find c "/\\:*?[]")) namespace)
                  (char= (char namespace 0) #\.) (search ".." namespace))
          (raise-clj :argument "Invalid main namespace ~S" namespace))
        (let ((base (substitute #\/ #\. (substitute #\_ #\- namespace))))
          (dolist (extension '(".clj" ".cljc"))
            (let ((file (concatenate 'string base extension)))
              (when (probe-file file) (command-source file) (return))))))
      (let ((var (find-var name)))
        (unless var (raise-clj :resolution "Cannot find ~A" name))
        (apply #'invoke-value (var-value var) arguments))))
  (values))

(let* ((args (loop for i from 1 below (command-argc) collect (command-arg i)))
       (var (var-at "clojure.core/*command-line-args*")))
  ;; Keep the binding available to a subsequent -r in the same terminal.
  (unless *launcher-argument-binding*
    (setf *launcher-argument-binding* (list (mark-var-bound var)))
    (push *launcher-argument-binding* *var-bindings*))
  (setf (cdr *launcher-argument-binding*) (when args (make-data :list args)))
  (dotimes (i (command-count))
    (let ((kind (command-kind i)) (text (command-value i)))
      (cond ((equal kind "eval")
             (eval-source text :file "<command-line>"
               :consume (lambda (form evaluate)
                          (declare (ignore form))
                          (let ((value (funcall evaluate)))
                            (unless (clj-nil-p value) (write-line (pr-value value)))))))
            ((equal kind "stdin") (command-source "<stdin>" text))
            ((equal kind "main") (command-main text args))
            ((member kind '("script" "init") :test #'equal) (command-source text))
            (t (error "Unknown Clojure command ~S" kind)))))
  (values))
