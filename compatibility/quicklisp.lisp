;;;; Load installed systems without opening the distribution indexes. This
;;;; also works with a read-only development server and no Internet access.
(in-package #:quicklisp)
(defun installed-system-file (name)
  (unless (or (find #\/ name) (find #\\ name) (find #\: name))
    (dolist (dist (enabled-dists))
      (let ((tracking (merge-pathnames
                       (make-pathname :directory '(:relative "installed" "systems")
                                      :name name :type "txt")
                       (base-directory dist))))
        (when (probe-file tracking)
          (let ((file (qmerge (first-line tracking))))
            (when (and (equal (pathname-name file) name) (probe-file file))
              (return file))))))))

;; ASDF checks a project's own definitions before consulting the distribution.
(pushnew (truename *default-pathname-defaults*) asdf:*central-registry* :test #'equal)
(unless (member 'installed-system-file asdf:*system-definition-search-functions*)
  (setf asdf:*system-definition-search-functions*
        (append asdf:*system-definition-search-functions*
                '(local-projects-searcher installed-system-file))))
(pushnew :quicklisp *features*)
