;;;; Decode the GB2312 and Big5 source dictionaries in the build VM.
(in-package #:miriel)

(defun editor-quail-source (name bytes)
  (let* ((key (miricl-utf8:encode "ENCODE:"))
         (from (search key bytes))
         (to (and from (position 10 bytes :start from)))
         (encoding (if (equal name "pinyin.map") "GB"
                       (and to (string-trim '(#\Space #\Tab #\Return)
                                            (miricl-utf8:decode (subseq bytes (+ from (length key)) to))))))
         (big5 (equal encoding "BIG5"))
         (charset (el-charset (el-intern (cond (big5 "big5") ((equal encoding "GB") "chinese-gb2312")
                                              (t (error "Unknown dictionary encoding in ~A" name))))))
         (n (length bytes)) (i 0) (extensions (make-hash-table)))
    ;; Edit in Unicode buffers.  Big5 and GB2312 have no supplementary
    ;; private-use characters, so reserve that space for Emacs extensions
    ;; while titdic-cnv edits the text. Restore the original codes on output.
    (labels ((character-for (code)
               (cond ((< code #xf0000) (code-char code))
                     ((<= code #x10ffff) (error "Private character collision in ~A" name))
                     (t (let ((placeholder (+ #xf0000 (logand code #xffff))))
                          (unless (= code (gethash placeholder extensions code))
                            (error "Dictionary code collision in ~A" name))
                          (setf (gethash placeholder extensions) code)
                          (code-char placeholder)))))
             (decode ()
               (with-output-to-string (out)
                 (loop while (< i n) for a = (aref bytes i) do
                   (incf i)
                   (if (< a 128) (write-char (code-char a) out)
                       (let* ((b (and (< i n) (aref bytes i)))
                              (pair (and b (or big5 (and (<= #xa1 a #xfe) (<= #xa1 b #xfe)))
                                         (+ (* 256 a) b)))
                              (code (and pair (el-decode-charset charset (if big5 pair (logand #x7f7f pair))))))
                         (when code (incf i))
                         (write-char (character-for (or code (+ #x3fff00 a))) out)))))))
      (let ((source (el-funcall (el-intern "mirimacs--quail-source") name encoding
                                (el-convert-eol (decode) 1 nil))))
        (if (zerop (hash-table-count extensions)) (miricl-utf8:encode source)
            (let* ((header ";;; -*- coding: utf-8-emacs; lexical-binding: t -*-")
                   (text (concatenate 'string header (string #\Newline) source))
                   (codes (map '(vector (unsigned-byte 32))
                               (lambda (c) (gethash (char-code c) extensions (char-code c))) text)))
              (el-utf8-encode codes :internal)))))))

(let ((*el-evaluation-mode* :hir))
  (el-load "/mirimacs/dictionaries.el")
  (with-open-file (files "/mirimacs/dictionaries")
    (loop for file = (read-line files nil) while file
          for output = (read-line files) do
      (with-open-file (in (concatenate 'string "/mirimacs/" file) :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (unless (= (read-sequence bytes in) (length bytes)) (error "Incomplete dictionary ~A" file))
          (with-open-file (out (concatenate 'string "/mirimacs/" output)
                               :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
            (write-sequence (editor-quail-source (editor-basename file) bytes) out)))))))

(in-package #:cl-user)
(values)
