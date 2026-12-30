;;;; Run GNU's parser generators in the discarded browser verification VM.
(in-package #:miriel)

(defun editor-load-generator (library)
  ;; The grammar generators rely on compiler macros such as add-to-list
  ;; in lexical code. Follow lread.c's readevalloop_eager_expand_eval.
  ;; Top-level definitions take effect before expanding their siblings.
  (let ((file (editor-expand library *editor-root*))
        (expander (el-intern "internal-macroexpand-for-load")))
    (labels ((expand (form)
               (let ((form (el-funcall expander form nil)))
                 (if (el-guest-form-p form "progn")
                     (progn
                       (el-list-length form)
                       (when (member form *el-lowering-path*) (el-signal "circular-list" (list form)))
                       (let ((*el-lowering-path* (cons form *el-lowering-path*)))
                         (mapc #'expand (copy-list (cdr form)))))
                     (el-run-form (el-funcall expander form t) nil nil)))
               nil))
      (progv (mapcar #'el-intern '("load-file-name" "load-in-progress" "macroexp--dynvars"))
          (list file t nil)
        (eval-source (el-read-library file) :mode :hir :file file :include #'expand)))))

(defun editor-generate-parser (file output)
  (let ((generator (el-intern (if (string= file ".by" :start1 (- (length file) 3))
                                 "bovine-batch-make-parser" "wisent-batch-make-parser"))))
    ;; GNU saves each parser and then rewrites its header. The browser
    ;; target performs both writes in the private VM filesystem.
    (ensure-directories-exist output)
    (unwind-protect
         ;; The grammar files and parser source use ASCII. The editor
         ;; writes the same Unix text through its UTF-8 file service.
         (progv (mapcar #'el-intern '("user-mail-address" "user-full-name" "save-buffer-coding-system"
                                      "noninteractive" "semantic-new-buffer-setup-functions"
                                      "semantic-default-submodes"))
             (list "" "" (el-intern "utf-8-unix") t nil nil)
           (el-funcall generator file (editor-directory output))
           (unless (probe-file output)
             (error "Failed to generate ~A from ~A: ~A" output file
                    (el-funcall (el-intern "current-message")))))
      (let ((buffer (editor-visiting file)))
        (when buffer (el-kill-buffer buffer))))))

(let ((*el-evaluation-mode* :hir))
  ;; Save the generated buffer through the editor's existing VM command.
  (let* ((save (el-intern "save-buffer"))
         (adapter (gethash (el-function save) *editor-display-commands*)))
    (when adapter (el-store-function save adapter)))
  ;; Bootstrap the parser for the grammar language from GNU's checked-in
  ;; source, before the generated grammar-wy library exists.
  (el-load "semantic/grm-wy-boot")
  (editor-load-generator "cedet/semantic/bovine/grammar.el")
  (editor-load-generator "cedet/semantic/wisent/grammar.el")
  (with-open-file (files "/mirimacs/grammars")
    (loop for name = (read-line files nil) while name
          for target = (read-line files)
          for file = (editor-expand name "/mirimacs/admin/grammars/")
          for output = (editor-expand target "/mirimacs/cedet/") do
      (format t "Generating ~A~%" target)
      (editor-generate-parser file output)
      (let ((text (editor-read-file output)))
        (dolist (notice (cons (editor-variable "wisent-make-parsers--emacs-license")
                              (cdr (assoc target (editor-variable "wisent-make-parsers--parser-file-name")
                                          :test #'equal))))
          (unless (search notice text) (error "Incomplete license in ~A" target)))))))

(in-package #:cl-user)
(values)
