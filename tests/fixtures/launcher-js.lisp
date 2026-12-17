(assert (= 42 (js:from-js (js:call (js:module-export "./local module.mjs" "answer")))))
(pushnew :launcher-answer *features*)
(write-line "Live JavaScript module loaded.")
