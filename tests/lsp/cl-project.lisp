;;; diagnostics
(asdf:defsystem #:app
  :depends-on ("app" "app/test" (:feature :maybe "app")) ; asdf-self-dependency "app"
  :components ((:file "reader")
               (:file #:Reader) ; asdf-duplicate-component #:Reader
               (:module "nested"
                :components ((:file "reader")
                             (:file :reader) ; asdf-duplicate-component :reader
                             (:file "writer"
                              :depends-on ((:version #:writer "1.0"))))) ; asdf-self-dependency #:writer
               (:module "other" :components ((:file "reader")))
               (:file "reader" :if-feature :maybe)
               (:custom "reader")
               (:file #.(error "never read"))
               (:file) ; asdf-component (:file)
               (:file "entry" :pathname))) ; asdf-component :pathname
(asdf:defsystem "app/test" :depends-on (#:app))
(asdf:defsystem "custom" :class :custom
  :depends-on ("custom") :components ((:file "a") (:file "a")))
(asdf:defsystem "invalid" :components "entry") ; asdf-component "entry"
(asdf:defsystem) ; asdf-system (asdf:defsystem)
(asdf:defsystem "modules" :class "miricl-asdf:system"
  :npm-depends-on (("one" :private :maybe) ; asdf-js-dependency ("one" :private :maybe)
                   ("two" :prvate t) ; asdf-js-dependency ("two" :prvate t)
                   ("three" :private cl:nil)))
(unrelated:defsystem "other" :depends-on ("other"))
(js:module-export "worksheet" "Listen") ; js-missing-export "Listen"
(js:module-export "worksheet" "listen")
(js:module-export "worksheet" "mi\"ssing" :system nil) ; js-missing-export "mi\"ssing"
(js:module-export "worksheet" "missing" :system nil :system "unknown") ; js-missing-export "missing"
(js:module-export "worksheet" "missing" :system "unknown" :system nil)
(js:module-export "worksheet" "missing" :system computed)
(js:module-export "worksheet" "missing" key nil)
(js:module-export "worksheet" #.(error "never read"))
(js:module-export "other-api" "trigger")
(js:module-export "other-api" "missing") ; js-missing-export "missing"
(js:module-export "not-loaded" "missing")
(js:describe-export "worksheet" "missing")
(js:define-import bad ("worksheet" "missing") () :void :module t) ; js-missing-export "missing"
(js:define-import public ("worksheet" "missing") () :void :module nil :system nil) ; js-missing-export "missing"
(js:define-import service ("worksheet" "missing") () :void)
(js:define-import host ("worksheet" "missing") () :void :module nil :module t)
(js:define-import scoped ("worksheet" "missing") () :void :system :unavailable)
(let ((js:*default-system* "other")) (js:module-export "worksheet" "missing"))
(defun read-value () (js:module-export "worksheet" "missing" :system ())) ; js-missing-export "missing"
'(js:module-export "worksheet" "missing")
(custom:module-export "worksheet" "missing")
(flet ((js:module-export (x y) (list x y))) (js:module-export "worksheet" "missing"))
(macrolet ((js:define-import (&rest args) (declare (ignore args)) nil))
  (js:define-import local ("worksheet" "missing") () :void :module t))
(defpackage :project-client (:use :cl) (:local-nicknames (:api :js)))
(in-package :project-client)
(api:module-export "worksheet" "missing") ; js-missing-export "missing"
;;; live
(js:module-export "lsp-live" "x") ; default
(js:module-export "lsp-live" "x" :system nil) ; public
(js:module-export "lsp-live" "x" :system :app) ; app
(js:module-export "lsp-live" "x" :system 'app) ; app
(js:module-export "lsp-live" "x" :system "app") ; app
(js:module-export "lsp-live" "x" :system "APP")
(js:define-import get-x ("lsp-live" "x") () :value :system :app) ; app
(js:define-import other-x ("lsp-live" "x") () :value :system :other)
;;; select
(setf js:*default-system* :app)
;;; reset
(setf js:*default-system* nil)
