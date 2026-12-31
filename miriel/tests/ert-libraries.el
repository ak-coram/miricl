;;; Libraries used by miriel's selected portable tests.  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'cl-seq)
(require 'cl-generic)
(require 'eieio)
(require 'pcase)
(require 'seq)
(require 'map)

;; The editor declares this special variable for the context methods.
(defvar overwrite-mode nil)
