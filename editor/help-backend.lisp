(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defimplementation arglist (name)
  (miricl-editor-docs:signature name))

(defimplementation function-name (function)
  (miricl-editor-docs:name-of function))

;; The target's declaration query checks DEFTYPE bindings without running
;; the user's expander. The portable table also knows compound-only types.
(defvar *type-name-query*
  (miricl-compiler::compiler-primitive 10 1 "%DECLARATION-TYPE-NAME-P"))

(defimplementation type-specifier-p (symbol)
  (and (symbolp symbol)
       (or (not (eq (type-specifier-arglist symbol) :not-available))
           (not (null (funcall *type-name-query* symbol))))))

(defimplementation describe-symbol-for-emacs (symbol)
  ;; SLIME's apropos printer accepts a fixed list of labels, which
  ;; excludes :COMPILER-MACRO. SLY derives the label from the key.
  (miricl-editor-docs:describe-symbol-for-editor
    symbol (type-specifier-p symbol) #+miricl-slynk-build t #+miricl-swank-build nil))

(defimplementation describe-definition (name type)
  (miricl-editor-docs:describe-kind name type))
