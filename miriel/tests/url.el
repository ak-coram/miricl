;;; Compile-time library selection without network I/O  -*- lexical-binding: t; -*-
(miriel-target-case
  (:browser (require 'url-browser))
  (:node (require 'url-node))
  (:wasi (require 'url-wasi)))

(defun test-url (path)
  (miriel-target-case
    (:browser (url-browser-get path))
    (:node (url-node-get path))
    (:wasi (url-wasi-get path))))
