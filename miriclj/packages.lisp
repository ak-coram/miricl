(defpackage #:miriclj
  (:use #:cl)
  (:export #:pr-value #:make-source-reader #:read-form #:form-range #:clj-error
           #:clj-error-message #:clj-error-category #:clj-error-data #:clj-error-cause))

(defpackage :miriclj.hir
  (:use :cl)
  (:import-from :miricl-compiler
    #:*hir-unit* #:*hir-function* #:*hir-block* #:*hir-origin* #:*hir-specials*
    #:*hir-dynamic* #:*hir-debug-info-enabled* #:*hir-debug-level* #:*hir-debug-sites*
    #:hir-function-entry #:hir-function-environment #:hir-block-environment
    #:hir-function-values #:hir-function-blocks #:hir-block-instructions
    #:hir-unit-functions #:hir-function-captures #:hir-cell-for-binding
    #:hir-new-value #:hir-new-block #:hir-emit #:hir-terminate #:hir-single #:hir-multiple
    #:hir-constant #:hir-block-parameters #:hir-function-reference #:hir-bind-value
    #:hir-read-variable #:hir-block-terminator #:hir-debug-origin #:hir-debug-site-value
    #:hir-debug-site-parent #:hir-refresh-predecessors))

(defpackage :miriclj.user (:use))
