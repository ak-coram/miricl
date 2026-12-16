;;;; Host script called with the authenticated input and output filenames.
(load (merge-pathnames "metaspec.lisp" *load-truename*))
(apply #'miricl-metaspec:render-dictionary (cdr sb-ext:*posix-argv*))
