;;; No request should run when a function is defined.  -*- lexical-binding: t; -*-
(defvar target-requests 0)
(defun dispatch-request (url)
  (miriel-target-case
    (:browser (setq target-requests (1+ target-requests)) (list 'web url))
    (:node (setq target-requests (1+ target-requests)) (list 'server url))
    (:wasi (setq target-requests (1+ target-requests)) (list 'native url))
    (t (list 'fallback url))))

(miriel-target-case
  (:node (defun on-load () 'server))
  (:browser (defun on-load () 'web))
  (t (defun on-load () 'fallback)))
