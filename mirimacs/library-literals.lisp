;;;; Literal transport for the detached library compiler.
(in-package #:miriel)

(defmethod make-load-form ((table el-char-table) &optional environment)
  (make-load-form-saving-slots table :environment environment))

(defmethod make-load-form ((object el-symbol-with-pos) &optional environment)
  (make-load-form-saving-slots object :environment environment))

(defvar *editor-library-callbacks* nil)

(defun editor-library-callback (object reference)
  ;; The detached compiler can also load its output directly, before
  ;; the editor has captured the preloaded functions for the image.
  (let ((info (el-lambda-info object)))
    `(let ((fn (if *editor-loading-callbacks*
                   (gethash ',reference *editor-loading-callbacks*)
                   (let ((value (gethash ',(car reference) *el-globals*)))
                     (dolist (step ',(cdr reference) value)
                       (setq value (case step (:car (car value)) (:cdr (cdr value))
                                         (t (el-aref value step)))))))))
       (let ((metadata (el-lambda-info fn)))
         (unless (and (functionp fn)
                      (equal (getf metadata :file) ,(getf info :file))
                      (eq (getf metadata :name) ',(getf info :name))
                      (equal (getf metadata :args) ',(getf info :args))
                      (el-native-entry-p fn) (el-native-entry-p (el-compiled-body fn)))
           (error "Missing native library callback at ~S" ',reference)))
       fn)))

(defun editor-library-factory-source (info)
  ;; Testing a compiler macro's result must not force a deferred
  ;; definition or replay expansion of its body.
  (cond ((getf info :entry) (gethash info *el-file-factories*))
        ((not (eq (getf info :body *el-void*) *el-void*)) :deferred)))

(defun editor-expansion-captures-function-p (form)
  ;; GNU list-of, for example, can put a closure over its element type
  ;; inside a quoted SATISFIES. Keep the original native call in that case.
  (let ((work (list form)) (seen (make-hash-table :test 'eq)))
    (loop while work for node = (pop work)
          unless (or (symbolp node) (numberp node) (gethash node seen)) do
      (setf (gethash node seen) t)
      (cond ((consp node) (push (cdr node) work) (push (car node) work))
            ((functionp node)
             (unless (or (gethash node *editor-library-callbacks*)
                         (editor-library-factory-source (el-lambda-info node)))
               (return t)))
            ((el-vector-p node) (loop for element across node do (push element work)))
            ((el-string-p node) (push (el-string-runs node) work))
            ((el-record-object-p node) (push (el-record-components node) work))
            ((hash-table-p node)
             (el-maphash (lambda (k v) (push k work) (push v work)) node))
            ((el-char-table-p node)
             (dolist (slot (miricl-mop:class-slots (class-of node)))
               (push (slot-value node (miricl-mop:slot-definition-name slot)) work)))))))

(defun editor-library-function (object batch)
  ;; A closed lambda returned by eval-when-compile can still be waiting
  ;; for its first call. Compile its factory into this file's module, even
  ;; when expansion already forced the function in the build VM.
  (let* ((info (el-lambda-info object))
         (*el-file-expander* #'editor-expand-library-form)
         (source (editor-library-factory-source info))
         (wire (if (eq source :deferred) (el-prepare-definition info) source))
         (factory (and wire (miricl-compiler::queue-native-file-entry
                             batch (miricl-compiler::hir-code-to-unit wire) nil nil))))
    (unless factory
      (error "Cannot export a native factory for library function ~S in ~A"
             (or (el-subr-name object) (getf info :name) object) *el-source-file*))
    (let ((metadata (copy-list info)))
      (setf (getf metadata :entry) nil
            (getf metadata :body) nil
            (getf metadata :expanding) nil)
      (when (getf metadata :interactive-entry) (setf (getf metadata :interactive-entry) nil))
      ;; The installed wrapper belongs to the loading image.
      (when (getf metadata :positioned-arguments) (setf (getf metadata :positioned-arguments) t))
      (values metadata factory))))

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
             ;; FASL compaction merges CL strings by characters alone.
             ;; Give each property-bearing string its own creation record,
             ;; shared by all references, before attaching its runs below.
             ;; Byte and wide vectors already have distinct array records.
             (when (stringp object)
               (setf (gethash object recipes) (list `(copy-seq ',(copy-seq object)))))
             (push runs work)
             (push `(el-store-string-runs ',object ',runs) initialize))))
        ((vectorp object)
         (unless (bit-vector-p object)
           (loop for element across object do (push element work))))
        ((and *editor-library-callbacks* (gethash object *editor-library-callbacks*))
         (setf (gethash object recipes)
               (list (editor-library-callback object (gethash object *editor-library-callbacks*)))))
        ((functionp object)
         ;; Allocate the wrapper before linking its body. The factory's
         ;; own literals can share data or refer back to this function.
         (multiple-value-bind (metadata factory) (editor-library-function object batch)
           (push metadata work)
           (push factory work)
           ;; The FASL compactor can share equal constant list tails.
           ;; Each wrapper needs its own mutable slots for linking.
           (setf (gethash object recipes) (list `(el-install-lambda (copy-list ',metadata))))
           ;; Link through the installed wrapper. Final emission replaces
           ;; the factory's record with a native descriptor at the same index.
           (push `(let ((link ',(cons object factory)))
                    (el-install-prepared-definition
                     (el-lambda-info (car link))
                     (,(miricl-compiler::compiler-primitive 10 1 "%EXECUTE-FASL-INITIALIZER")
                      (cdr link))))
                 initialize)))
        ((hash-table-p object)
         ;; A char-table's private entries are read with CL:GETHASH.
         ;; Recreating them as an ordered Elisp table would return slot
         ;; indices instead of values. Keep native tables native and let
         ;; the Elisp reader reconstruct ordered and weak table layouts.
         (multiple-value-bind (description data) (el-hash-description object nil)
           (let ((native (and (not (el-hash-layout object))
                              (member (hash-table-test object) '(eq eql equal equalp)))))
             (setf (gethash object recipes)
                   (list (if native
                             `(make-hash-table :test ',(hash-table-test object))
                             `(el-structure-literal ',description 0))))
             (when data
               (push data work)
               (push `(loop for (key value) on ',data by #'cddr
                            do ,(if native
                                    `(setf (gethash key ',object) value)
                                    `(el-puthash key value ',object))) initialize)))))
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
