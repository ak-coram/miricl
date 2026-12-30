;;; -*- lexical-binding: t; -*-

(require 'cl-lib)

(concat
 (cl-loop for letter from ?a to ?z
          unless (memq letter '(?a ?e ?i ?o ?u))
          collect (upcase letter)))
