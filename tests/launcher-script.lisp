#!/usr/bin/env miricl
(assert *load-truename*)
(assert (equal (uiop:command-line-arguments) '("two words" "--help")))
(assert (equal uiop:*command-line-arguments* (uiop:command-line-arguments)))
(uiop:quit 23)
