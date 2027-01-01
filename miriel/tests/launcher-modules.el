(js-invoke (js-module "./local.mjs") "answer")
(error "Preparation must not evaluate user files")
(js-module "./ignored.mjs")
(project-answer)
