;;; Exercise the tables through their upstream consumer.  -*- lexical-binding: t; -*-
(require 'textsec)
(unless (and (equal (textsec-scripts "〆切") '((common han) (han)))
             (equal (textsec-covering-scripts "〆切") '(han))
             (textsec-mixed-numbers-p "8foo৪")
             (equal (textsec-unconfuse-string "ǉeto") "ljeto")
             (equal (aref idna-mapping-table ?A) "a")
             (eq (aref idna-mapping-table ?/) t)
             (eq (aref idna-mapping-table #xad) 'ignored)
             (null (aref idna-mapping-table ?ß)))
  (error "Unexpected script, numeric, confusable or IDNA mapping"))
'text-tables-ok
