;;;; Read-only views of Clojure names. RESOLVE-QUALIFIED can install a
;;;; clojure.core Var on demand, so look up the existing entries directly.
(in-package #:miricl-lsp)

(defun resolve-name (context spelling)
  ;; MAP-KEYWORDS resolves ::alias/key and returns the full source spelling.
  ;; Keep its slash out of the namespace and Var lookup paths.
  (when (and (plusp (length spelling)) (char= (char spelling 0) #\:))
    (return-from resolve-name (values nil spelling "" :keyword)))
  (let ((slash (miriclj::namespace-separator spelling)))
    (if slash
        (let ((qualifier (subseq spelling 0 slash)))
          (values (or (miriclj.editor:alias-target (context-namespace context) qualifier
                                                    (context-aliases context))
                      qualifier)
                  (subseq spelling (1+ slash)) (subseq spelling 0 (1+ slash)) nil))
        (values nil spelling "" nil))))

(defun display-name (name spelling)
  (declare (ignore spelling))
  name)

(defun signature-vectors (args)
  ;; Never ask a :seq to realize its next item, even if it is the tail
  ;; of a malformed list. Cap the spine before walking any nested data.
  (cond ((miriclj::kindp args :list)
         (loop with cursor = args
               for storage = (and (miriclj::kindp cursor :list) (miriclj::collection-storage cursor))
               for count from 0 while storage do
               (when (>= count 64) (return nil))
               (setf cursor (miriclj::list-storage-next storage))
               collect (miriclj::list-storage-first storage)))
        ((miriclj::kindp args :vector)
         (let ((count (miriclj::value-count args)))
           (when (<= count 64)
             (loop for i below count collect (miriclj::built-in-value-get args i)))))))

(defun argument-lists (args)
  ;; Metadata can contain lazy sequences, custom printers and even cycles
  ;; through mutable arrays. Render just the syntax of stored bindings.
  (let ((budget 8192))
    (labels ((spend (amount)
               (when (minusp (decf budget amount)) (return-from argument-lists nil)))
             (emit (item out depth)
               (spend 1)
               (cond ((miriclj::named-value-p item)
                      (let ((text (miriclj::named-value-text item)))
                        (spend (length text))
                        (when (eq (miriclj::named-value-kind item) :keyword)
                          (write-char #\: out))
                        (write-string text out)))
                     ((and (< depth 12) (miriclj::kindp item :vector))
                      (write-char #\[ out)
                      (loop for i below (miriclj::value-count item) do
                        (unless (zerop i) (write-char #\Space out))
                        (emit (miriclj::built-in-value-get item i) out (1+ depth)))
                      (write-char #\] out))
                     ((and (< depth 12) (miriclj::kindp item :map))
                      (let ((iterator (miriclj::unordered-iterator item)))
                        (write-char #\{ out)
                        (loop for first = t then nil while (funcall iterator :more?) do
                          (unless first (write-char #\Space out))
                          (multiple-value-bind (key value) (funcall iterator :get)
                            (emit key out (1+ depth))
                            (write-char #\Space out)
                            (emit value out (1+ depth))))
                        (write-char #\} out)))
                     (t (write-string "..." out)))))
      (loop for params in (signature-vectors args) when (miriclj::kindp params :vector)
            collect (with-output-to-string (out) (emit params out 0))))))

(defun arity-label (count &optional variadic worker)
  ;; Native positional workers take the source arguments in order. Prefer
  ;; their parameter names when retained, otherwise show just the arity.
  (let ((parameters (and worker (miricl-debugger:function-signature worker))))
    (with-output-to-string (out)
      (write-char #\[ out)
      (loop for n below count do
        (when (plusp n) (write-char #\Space out))
        (when (eq (car parameters) '&optional) (pop parameters))
        (when (member (car parameters) lambda-list-keywords) (setf parameters nil))
        (let* ((item (pop parameters)) (name (if (consp item) (car item) item)))
          (if (and name (symbolp name) (symbol-package name) (< (length (symbol-name name)) 128))
              (write-string (string-downcase (symbol-name name)) out)
              (format out "arg~D" (1+ n)))))
      (when variadic (write-string (if (zerop count) "& more" " & more") out))
      (write-char #\] out))))

(defun callable-parameters (root target macro-p)
  ;; Anonymous fns and native primitives may have no :arglists. Only
  ;; describe arities known to this generation of the callable. In
  ;; particular, the &rest wrapper of a primitive says nothing about it.
  (cond ((miriclj::clj-function-p root)
         (let ((start (if macro-p 2 0)) (limit (miriclj::clj-function-limit root)))
           (append (loop for entry in (miriclj::clj-function-fixed root) repeat 21
                         when (<= start (car entry) 20) collect (arity-label (- (car entry) start)))
                   (when (and (miriclj::clj-function-variadic root) (<= start limit 20))
                     (list (arity-label (- limit start) t))))))
        ((and (functionp root) (not macro-p))
         (let ((plan (gethash target miriclj::*core-call-workers*)))
           (when (eq root (car plan))
             (let* ((workers (cdr (assoc plan (gethash root miriclj::*core-callable-plans*))))
                    (fixed (cdddr plan))
                    (minimum (if (car (last fixed)) (1- (length fixed)) (length fixed))))
               (append (loop for worker in fixed for n from 0
                             when worker collect (arity-label n nil (nth (1+ n) workers)))
                       (when (third plan)
                         (list (arity-label minimum t (miriclj::positional-plan-worker workers minimum)))))))))))

(defun var-information (var ns &optional completing)
  ;; Do not dereference the Var or call the public metadata protocol.
  (let* ((fields (miriclj.editor:stored-var-meta var 1024))
         (qualified (miriclj::clj-var-qualified-name var))
         (owner (subseq qualified 0 (position #\/ qualified))))
    (when (miriclj.editor:var-visible-p fields owner ns :completion completing)
      (let ((kind (miriclj.editor:var-kind var fields)))
        (values (cond ((equal kind "macro") :macro)
                      ((equal kind "function") :function)
                      (t :variable))
                fields)))))

(defun name-target (context owner name)
  (if owner (miriclj::qualified-name owner name)
      (let ((local (miriclj::qualified-name (context-namespace context) name)))
        (or (and (miriclj::find-var local) local)
            (cdr (assoc name (context-refers context) :test #'equal))
            (gethash local miriclj::*namespace-refers*)
            (miriclj::qualified-name "clojure.core" name)))))

(defun module-exports (module)
  ;; EXPORTS reads the host's registered names. Even DESCRIBE-EXPORT can
  ;; trigger a browser Proxy trap when it checks a property descriptor.
  ;; The current host may lack a module recorded in a saved image.
  (ignore-errors (js:exports module :system nil)))

(defun operator-parameters (entry)
  (when entry (list (format nil "[~{~A~^ ~}]" (cddr entry)))))

(defun live-binding (context spelling function-position)
  (declare (ignore function-position))
  (multiple-value-bind (owner name prefix visibility) (resolve-name context spelling)
    (declare (ignore prefix))
    (when (eq visibility :keyword)
      (return-from live-binding (make-binding :name name :kind :constant)))
    (let* ((special (assoc spelling miriclj.editor:*special-forms* :test #'equal))
           (target (name-target context owner name))
           (slash (position #\/ target))
           (ns (subseq target 0 slash)) (key (subseq target (1+ slash)))
           (module (gethash ns miriclj::*module-specifiers*))
           (var (miriclj::find-var target)))
      (cond (special
             (make-binding :name name :owner "clojure.core" :kind :macro :doc (second special)
                           :params (operator-parameters special)))
            ((member spelling '("nil" "true" "false") :test #'equal)
             (make-binding :name name :kind :constant))
            (module (when (member key (module-exports module) :test #'equal)
                      (make-binding :name key :owner module :kind :variable)))
            ((equal ns "js") nil)
            (var
             (multiple-value-bind (kind fields) (var-information var (context-namespace context))
               (when kind
                 (let* ((doc (gethash "doc" fields))
                        (macro-p (miriclj::clj-var-macro-p var))
                        (operator (and (stringp macro-p)
                                       (assoc macro-p miriclj.editor:*special-forms* :test #'equal))))
                   (make-binding :name key :owner ns :kind kind
                                 :doc (if (stringp doc) doc (second operator))
                                 :params (or (argument-lists (gethash "arglists" fields))
                                             (operator-parameters operator)
                                             (callable-parameters (miriclj::clj-var-root var) target macro-p)))))))
            ((and (equal ns "clojure.core") (miriclj::core-function key))
             (make-binding :name key :owner ns :kind :function
                           :params (callable-parameters (miriclj::core-function key) target nil)))))))

(defun map-live-names (context spelling callback)
  (multiple-value-bind (owner tail qualifier visibility) (resolve-name context spelling)
    (declare (ignore qualifier))
    (let ((ns (context-namespace context))
          (module (and owner (gethash owner miriclj::*module-specifiers*))))
      (labels ((matches (name)
                 (checkpoint)
                 (and (<= (length tail) (length name))
                      (string= tail name :end2 (length tail))))
               (offer (name kind)
                 (when (matches name) (funcall callback name kind))))
        (cond ((eq visibility :keyword)
               (miriclj.editor:map-keywords
                spelling ns (lambda (text) (offer text :constant))
                (context-aliases context)))
              (module (dolist (key (module-exports module)) (offer key :variable)))
              ((equal owner "js") nil)
              (t
               (dolist (var (miriclj.editor:registry-vars owner))
                 (let* ((target (miriclj::clj-var-qualified-name var))
                        (name (subseq target (1+ (position #\/ target)))))
                   (when (and (matches name) (or owner (equal target (name-target context nil name))))
                     (let ((kind (var-information var ns t)))
                       (when kind (funcall callback name kind))))))
               (when (or (not owner) (equal owner "clojure.core"))
                 (loop for name being the hash-keys of miriclj::*core-functions* when (matches name) do
                   (let ((target (miriclj::qualified-name "clojure.core" name)))
                     (when (and (not (miriclj::find-var target))
                                (or owner (equal target (name-target context nil name))))
                       (funcall callback name :function)))))
               (unless owner
                 (dolist (entry miriclj.editor:*special-forms*) (offer (first entry) :macro))
                 (dolist (value '("nil" "true" "false")) (offer value :constant))
                 (dolist (alias (append (mapcar #'car (context-aliases context))
                                        (miriclj.editor:local-aliases ns)))
                   (offer (concatenate 'string alias "/") :namespace))
                 (dolist (local (append (mapcar #'car (context-refers context))
                                        (miriclj.editor:local-refers ns)))
                   (when (and (matches local)
                              (not (miriclj::find-var (name-target context nil local))))
                     (let ((item (live-binding context local nil)))
                       (when item (funcall callback local (binding-kind item)))))))))))))
