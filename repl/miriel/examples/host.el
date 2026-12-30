;;; -*- lexical-binding: t; -*-
;; The same image can move from a Node.js process to a browser worker.
;; Check the specific API before using it. Workers have no document.
(list (miriel-host-kind)
      (cl-case (miriel-host-kind)
        (:browser (if (eq (js-global "document") js-undefined)
                      'worker 'window))
        (:node 'command-line)
        (:wasi 'standalone)
        (t 'portable))
      (miriel-browser-p))
