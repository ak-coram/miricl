;;;; Options are literal lists. Only :SIZE and :DOCUMENTATION are singletons.
(defpackage) ;; invalid-package-name defpackage
(defpackage 42) ;; invalid-package-name 42
(cl:defpackage #:opts :use) ;; invalid-package-option :use
(defpackage #:empty ()) ;; invalid-package-option ()
(defpackage #:sizes (:size 2) (:SIZE 3)) ;; duplicate-package-option :SIZE
(defpackage #:docs (:documentation "🎵") (:documentation "text")) ;; duplicate-package-option :documentation
(defpackage #:size1 (:size -1)) ;; invalid-package-option -1
(defpackage #:size2 (:size :auto)) ;; invalid-package-option :auto
(defpackage #:doc1 (:documentation 1)) ;; invalid-package-option 1
(defpackage #:doc2 (:documentation "a" "b")) ;; invalid-package-option :documentation
(defpackage #:bad-use (:use (foo))) ;; invalid-package-name (foo)
(defpackage #:bad-import (:import-from)) ;; invalid-package-option :import-from
(defpackage #:bad-shadow (:shadowing-import-from)) ;; invalid-package-option :shadowing-import-from
(defpackage #:bad-nick (:local-nicknames (:xx))) ;; invalid-local-nickname (:xx)
(defpackage #:long-nick (:local-nicknames (:xx :cl :cl-user))) ;; invalid-local-nickname (:xx :cl :cl-user)
(defpackage #:collision (:local-nicknames (:x :cl) ("X" :cl-user))) ;; conflicting-local-nickname "X"

;;;; Compare string designators, including uninterned and escaped symbols.
(defpackage #:overlap-a (:shadow #:name) (:intern "NAME")) ;; conflicting-package-symbol "NAME"
(defpackage #:overlap-b (:shadowing-import-from :cl #:map) (:shadow :MAP)) ;; conflicting-package-symbol :MAP
(defpackage #:overlap-c (:import-from :cl car) (:shadowing-import-from :cl |CAR|)) ;; conflicting-package-symbol |CAR|
(defpackage #:overlap-d (:import-from :cl :cons) (:intern #:cons)) ;; conflicting-package-symbol #:cons
(defpackage #:overlap-e (:export "foo") (:intern #:|foo|)) ;; conflicting-package-symbol #:|foo|
(defpackage #:overlap-f (:intern #\X) (:export :x)) ;; conflicting-package-symbol :x
(defpackage #:overlap-g (:intern ()) (:export :nil)) ;; conflicting-package-symbol :nil

;;;; Repeated groups, re-exports, unknown targets and reader data stay quiet.
(defpackage #:valid-a (:use) (:use :cl) (:size #x100) (:documentation "text")
  (:nicknames :va) (:nicknames #:|va|) (:local-nicknames (:a :cl) ("A" "COMMON-LISP"))
  (:import-from :cl :car) (:import-from :common-lisp #:car) (:import-from :cl)
  (:shadowing-import-from :cl :cons) (:shadow :name) (:shadow :another)
  (:export "CAR" :cons :name) (:export :another) (:intern |name| "another"))
(defpackage #:valid-b (:local-nicknames (:q :unknown) (:q :maybe-alias)))
(defpackage #:opaque (:intern #.(error "never run")) (:export "error"))
'(defpackage #:data (:size 1) (:size 2))
(defpackage #:custom (:use :cl) (:shadow :defpackage))
(in-package #:custom)
(defpackage #:own (:size 1) (:size 2))
(cl:defpackage #:real (:intern :ok) (:export #:ok)) ;; conflicting-package-symbol #:ok
