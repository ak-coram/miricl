;;; The saved editor retains editable systems and the corresponding ASDF
;;; outputs. The installer and the host Unicode generator's inputs stay out.
(assert (not (probe-file "/miricl-asdf.wasm")))
(assert (not (probe-file "/deps/cl-unicode/build/data/UnicodeData.txt")))
(assert (probe-file "/deps/quri/data/effective_tld_names.dat"))
(assert (probe-file "/lem/resources/lem.png"))
(with-open-file (input "/lem/revision.txt")
  (assert (string= (lem-core:lem-git-revision) (read-line input))))
(dolist (name '("lists" "hash-tables" "methods"))
  (let ((file (asdf:find-component "cl-unicode" name)))
    (assert (asdf:component-loaded-p file))
    (assert (probe-file (asdf:component-pathname file)))
    (assert (probe-file (first (asdf:output-files 'asdf:compile-op file))))))
