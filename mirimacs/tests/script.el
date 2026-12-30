#!/usr/bin/env mirimacs
(unless (and noninteractive lexical-binding)
  (error "Expected a lexical batch script"))
(princ (pop argv))
17
