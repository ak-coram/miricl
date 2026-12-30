(in-package #:cl-user)

(defun report-target ()
  (let ((*print-pretty* nil))
    (format t "CACHE ~S~%"
            (list (cached-provider)
                  (and (fboundp 'node-component) (node-component))
                  (and (fboundp 'browser-component) (browser-component))
                  (miricl:target-case
                    (:node :node)
                    (:browser :browser)
                    (:wasi :wasi)
                    (otherwise :portable))
                  (miricl:host-kind)
                  (js:modules :system "target-cache/app")))))
