(assert (= 42 (js:from-js (js:call (js:module-export "./local module.mjs" "answer")))))
(pushnew :launcher-answer *features*)
(write-line "Live JavaScript module loaded.")

(defun check-settings ()
  (with-open-file (in "/assets/settings.bin" :element-type '(unsigned-byte 8))
    (assert (equal (loop for byte = (read-byte in nil) while byte collect byte)
                   '(0 17 127 128 255)))))

(defun js-entry ()
  (check-settings)
  (assert (= 42 (js:from-js (js:call (js:module-export "./local module.mjs" "answer" :system :launcher-js)))))
  (write-line "Restored JavaScript entry.")
  t)
