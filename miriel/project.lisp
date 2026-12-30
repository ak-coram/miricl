;;;; Loaded only by the dependency commands, in a fresh miriel VM.
(in-package #:miriel)

(defun project-js-modules (source)
  ;; Walk reader output without loading the file or expanding user macros.
  ;; The built-in target selector and backquote expose their live subforms.
  (let ((offset 0) (modules nil))
    (loop
      (multiple-value-bind (form next eof) (read-elisp source offset)
        (when eof (return (apply #'js:array (nreverse modules))))
        (setq offset next)
        (let ((todo (list form)))
          (loop while todo for item = (pop todo) when (consp item) do
            (cond
              ((el-guest-form-p item "quote"))
              ((or (el-guest-form-p item "miriel-target-case")
                   (el-guest-form-p item "`"))
               (push (el-macroexpand-1 item) todo))
              ((and (el-guest-form-p item "js-module") (consp (cdr item))
                    (null (cddr item)) (stringp (second item)))
               (push (second item) modules))
              ((or (el-guest-form-p item "let") (el-guest-form-p item "let*"))
               ;; A binding named js-module is data. Walk its initializer.
               (when (consp (cdr item))
                 (loop for tail = (second item) then (cdr tail) while (consp tail)
                       for binding = (car tail)
                       when (and (consp binding) (consp (cdr binding)))
                         do (push (second binding) todo))
                 (push (cons (el-intern "progn") (cddr item)) todo)))
              (t
               (loop for tail = item then (cdr tail) while (consp tail)
                     when (consp (car tail)) do (push (car tail) todo))))))))))

(el-register "miriel--project-js-modules" '(source)
  (lambda (source)
    (el-call-with-file-shorthands source (lambda () (project-js-modules source)))))
