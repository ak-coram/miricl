;; The public launcher and browser call MIRICL-BUNDLE:INITIALIZE before ASDF
;; resolves the application. Prefer our private ports over the stock releases.
(dolist (name '("deps/ports/fset/" "deps/ports/named-readtables/"))
  (pushnew (merge-pathnames name (truename *default-pathname-defaults*))
           asdf:*central-registry* :test #'equal))
