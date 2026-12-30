;;;; Host interfaces for the portable Quicklisp client.
(in-package #:ql-setup)
;; Keep both notices in the compact FASL. The escaped newline preserves
;; the trailing space before the Deflate revision.
(defparameter *client-notices*
  "Copyright (c) 2014 Zachary Beane <zach@quicklisp.org>

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the \"Software\"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.

;;;; Deflate --- RFC 1951 Deflate Decompression
;;;;
;;;; Copyright (C) 2000-2009 PMSF IT Consulting Pierre R. Mai.
;;;;
;;;; Permission is hereby granted, free of charge, to any person obtaining
;;;; a copy of this software and associated documentation files (the
;;;; \"Software\"), to deal in the Software without restriction, including
;;;; without limitation the rights to use, copy, modify, merge, publish,
;;;; distribute, sublicense, and/or sell copies of the Software, and to
;;;; permit persons to whom the Software is furnished to do so, subject to
;;;; the following conditions:
;;;;
;;;; The above copyright notice and this permission notice shall be
;;;; included in all copies or substantial portions of the Software.
;;;;
;;;; THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND,
;;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
;;;; IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY CLAIM, DAMAGES OR
;;;; OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE,
;;;; ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
;;;; OTHER DEALINGS IN THE SOFTWARE.
;;;;
;;;; Except as contained in this notice, the name of the author shall
;;;; not be used in advertising or otherwise to promote the sale, use or
;;;; other dealings in this Software without prior written authorization
;;;; from the author.
;;;; \
;;;; $Id: 377d3a33e9db5a3b54c850619183ee555a41b894 $

")

(defvar *quicklisp-home* (merge-pathnames "deps/quicklisp/" (truename *default-pathname-defaults*)))
(defun qmerge (pathname) (merge-pathnames pathname *quicklisp-home*))
(defun qenough (pathname) (enough-namestring pathname *quicklisp-home*))

(in-package #:ql-impl-util)
(defun call-with-quiet-compilation (fun)
  (let ((*load-verbose* nil) (*compile-verbose* nil))
    (funcall fun)))
(defun probe-directory (path) (uiop:directory-exists-p path))
(defun directory-entries (path) (append (uiop:directory-files path) (uiop:subdirectories path)))
(defun directory-write-date (path) (file-write-date path))
(defun native-namestring (path) (namestring path))

(in-package #:ql-http)
(defvar *proxy-url* nil)
(defun url (string) string)
(defun path (url)
  (let ((start (search "://" url)))
    (unless start (error "Invalid Quicklisp URL ~S" url))
    (subseq url (position #\/ url :start (+ start 3)))))
(defun fetch (url file &key quietly &allow-other-keys)
  (let ((secure (if (eql 0 (search "http://" url))
                    (concatenate 'string "https://" (subseq url 7))
                    url)))
    (unless (eql 0 (search "https://" secure))
      (error "Expected an HTTPS URL, got ~S" url))
    (unless quietly (format *trace-output* "~&Fetching ~A~%" secure))
    (ensure-directories-exist file)
    (handler-case (miricl-net:https-get secure file)
      (file-error () (error "Quicklisp HTTPS download failed for ~A" secure)))
    (values nil (probe-file file))))

(in-package #:ql-impl-util)
(defun map-directory-tree (directory fun)
  (dolist (file (uiop:directory-files directory)) (funcall fun file))
  (dolist (child (uiop:subdirectories directory)) (map-directory-tree child fun)))
(defun delete-directory-tree (directory)
  (uiop:delete-directory-tree directory :validate t))
