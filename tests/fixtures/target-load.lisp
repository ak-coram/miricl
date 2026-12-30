;;;; Also used in README.org. Choose while loading the library.
(in-package #:cl-user)

(eval-when (:load-toplevel :execute)
  (miricl:target-case
    (:browser (defun url-backend () :browser-fetch))
    (:node    (defun url-backend () :node-http))
    (:wasi    (defun url-backend () :wasi-http))
    (otherwise (defun url-backend () :unavailable))))
