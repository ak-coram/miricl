;;; -*- lexical-binding: t; -*-
(defun url-wasi-get (path) (list 'wasi-response path))
(provide 'url-wasi)
