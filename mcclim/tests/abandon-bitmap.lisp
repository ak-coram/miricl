;; Interrupt the decoder after createImageBitmap has accepted the data.
(let ((worker (miricl-threads:make-thread
                (lambda ()
                  (catch 'abandon
                    (mcclim-browser::decode-browser-bitmap #(1 2 3))
                    :unexpected)))))
  (js:await (js:global "bitmapStarted"))
  (miricl-threads:interrupt-thread worker (lambda () (throw 'abandon :detached)))
  (assert (eq :detached (miricl-threads:join-thread worker))))
(values)
