;;; Use only the pristine dependency copies prepared by unicode.mjs.
(require :asdf)

(destructuring-bind (temporary &rest dependencies) (uiop:command-line-arguments)
  (let* ((root (uiop:ensure-directory-pathname temporary))
         (unicode (merge-pathnames "cl-unicode/" root)))
    (asdf:initialize-source-registry
     `(:source-registry
       ,@(loop for name in dependencies
               collect (list :directory
                             (merge-pathnames (uiop:ensure-directory-pathname name) root)))
       :ignore-inherited-configuration))
    (asdf:initialize-output-translations
     `(:output-translations (t ,(merge-pathnames "cache/" root))
       :ignore-inherited-configuration))
    (asdf:load-asd (merge-pathnames "cl-unicode.asd" unicode))
    (assert (equal (asdf:system-source-directory "cl-unicode/build") unicode))
    (asdf:load-system "cl-unicode/build")))
