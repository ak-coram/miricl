;;;; Literal transport for the detached library compiler.
(in-package #:miriel)

(defmethod make-load-form ((table el-char-table) &optional environment)
  (make-load-form-saving-slots table :environment environment))

(defun editor-dump-library-entry (entry batch records seen dump)
  ;; Preserve the file compiler's identity graph, including references
  ;; across top-level forms. Only visit data it has not already frozen.
  (let ((work (list entry)) (visited (make-hash-table :test 'eq))
        (recipes (make-hash-table :test 'eq)) (initialize nil))
    (loop while work for object = (pop work)
          unless (or (symbolp object) (numberp object) (gethash object seen)
                     (gethash object visited)) do
      (setf (gethash object visited) t)
      (cond
        ((consp object) (push (car object) work) (push (cdr object) work))
        ((el-string-p object)
         ;; Text properties are held outside the string, in a weak table.
         (let ((runs (el-string-runs object)))
           (when runs
             (push runs work)
             (push `(el-store-string-runs ',object ',runs) initialize))))
        ((vectorp object)
         (unless (bit-vector-p object)
           (loop for element across object do (push element work))))
        ((hash-table-p object)
         ;; The reader uses the destination VM's registered equality
         ;; functions and weak table metadata. A function from the build
         ;; VM cannot serve as a portable hash table test.
         (multiple-value-bind (description data) (el-hash-description object nil)
           (setf (gethash object recipes) (list `(el-structure-literal ',description 0)))
           (when data
             (push data work)
             (push `(loop for (key value) on ',data by #'cddr
                          do (el-puthash key value ',object)) initialize))))
        ((el-char-table-p object)
         (dolist (slot (miricl-mop:class-slots (class-of object)))
           (push (slot-value object (miricl-mop:slot-definition-name slot)) work)))))
    ;; Native file entries retain their seeded literals even after dead
    ;; code elimination. Populate the table shells and attach properties
    ;; in a separate load-time value so either can refer back to itself.
    (when initialize
      (let ((marker (gensym)))
        (setf (gethash marker recipes) (list `(progn ,@initialize nil)))
        (vector-push-extend marker entry)))
    (progv (mapcar (lambda (name) (miricl-compiler::compiler-primitive 10 1 name))
                   '("%FILE-NATIVE" "%FILE-LOAD-ROOTS" "%FILE-LOAD-VALUES"))
        (list batch (list records) recipes)
      (funcall dump entry))))

(in-package #:cl-user)
(values)
