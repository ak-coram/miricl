;;;; Build-time lowering of private Lisp libraries into guest object literals.
(in-package #:miricl)

(defvar *shared-loop-symbols* nil) ; computed with the LOOP symbol bank

(defvar *runtime-library-compiler-statistics* t)

;; Interpreted closures retain the entire lexical environment. Install
;; private factories as plain lambdas so their closures need not retain
;; an implicit BLOCK. Use DEFUN when the body needs a named exit.
(defmacro define-closure-factory (name parameters &body body)
  `(setf (fdefinition ',name) (lambda ,parameters ,@body)))

(setf (get 'define-closure-factory 'runtime-inline-macro) t)

;; Libraries execute in the guest evaluator. No host macroexpansion or reader
;; is needed at runtime, and their uninterned symbols cannot capture user names.
(defun lower-runtime-library (form)
  (if (atom form) form
      (let ((expanded
              ;; Resolve private record/index macros before packing sources.
              ;; Interpreted bootstrap functions then execute direct accesses
              ;; without expanding an accessor macro on every field read.
              (if (and (symbolp (car form)) (get (car form) 'runtime-inline-macro)
                       (macro-function (car form)))
                  (macroexpand-1 form)
                  (case (car form)
                (quote (return-from lower-runtime-library form))
                (miricl-compiler::compiler-statistic
                 (case *runtime-library-compiler-statistics*
                   ((nil) (return-from lower-runtime-library nil))
                   ;; Early CLOS code can run before the guest loads the
                   ;; statistics macro, recorder and special variable.
                   (:bootstrap `(when (fboundp 'miricl-compiler::record-compilation-statistic)
                                  ,(macroexpand-1 form)))
                   (t form)))
                ((case ecase ccase typecase etypecase ctypecase)
                 ;; Clause keys and type specifiers are data. Recursing into
                 ;; them as calls would turn (NULL NOT) into (NOT NOT), or
                 ;; rewrite a NULL type clause and discard its body.
                 (return-from lower-runtime-library
                   (list* (car form) (lower-runtime-library (second form))
                     (mapcar (lambda (clause)
                               (cons (car clause) (mapcar #'lower-runtime-library (cdr clause))))
                             (cddr form)))))
                (cond (if (cdr form)
                          `(if ,(caadr form) (progn ,@(cdadr form))
                               (cond ,@(cddr form))) nil))
                (when `(if ,(second form) (progn ,@(cddr form))))
                (unless `(if ,(second form) nil (progn ,@(cddr form))))
                (null `(not ,(second form)))
                (push (if (symbolp (third form))
                          `(setq ,(third form) (cons ,(second form) ,(third form)))
                          form))
                (pop `(let ((%popped (car ,(second form))))
                        (setq ,(second form) (cdr ,(second form))) %popped))
                (incf (if (symbolp (second form))
                          `(setq ,(second form) (+ ,(second form) ,(or (third form) 1))) form))
                (decf (if (symbolp (second form))
                          `(setq ,(second form) (- ,(second form) ,(or (third form) 1))) form))
                (cadr `(car (cdr ,(second form))))
                (cddr `(cdr (cdr ,(second form))))
                (caddr `(car (cdr (cdr ,(second form)))))
                (otherwise form)))))
        (if (eq expanded form) (mapcar #'lower-runtime-library form)
            (lower-runtime-library expanded)))))

(defun runtime-library-symbols (forms)
  (let ((symbols nil))
    (labels ((walk (x)
               (cond ((consp x)
                      (loop while (consp x) do (walk (car x)) (setf x (cdr x)))
                      (walk x))
                     ((and (symbolp x) (not (member x *runtime-symbols*)))
                      (pushnew x symbols)))))
      (mapc #'walk forms))
    (nreverse symbols)))

(defun runtime-library-structure-symbols (forms)
  ;; Accessors first referenced by another tooling source still need their
  ;; bootstrap identities installed before DEFSTRUCT interns their names.
  (loop for form in forms when (and (consp form)
                                  (member (car form) '(defstruct miricl-compiler::define-hir-record))
                                  (symbolp (second form))) append
    (let* ((name (second form)) (package (symbol-package name)) (text (symbol-name name)))
      (append (loop for suffix in '("-P" "") for prefix in '("" "COPY-")
                collect (intern (concatenate 'string prefix text suffix) package))
        (list (intern (concatenate 'string "MAKE-" text) package))
        (when (eq (car form) 'miricl-compiler::define-hir-record)
          (list (intern (concatenate 'string "%" text "-P") package)))
        (loop for slot in (cddr form) for slot-name = (if (consp slot) (car slot) slot)
              collect (intern (concatenate 'string text "-" (symbol-name slot-name)) package))))))

(defparameter *runtime-library-prefixes*
  ;; Spare tags stand for a proper list's length and first symbol.
  ;; These common syntax shapes save a tag plus a symbol payload, without
  ;; sharing any reconstructed conses or changing public symbol identities.
  '((2 quote 2) (5 if 4) (8 car 2) (9 progn 2) (11 setq 3)
    (12 cdr 2) (13 cons 3) (14 list 3) (15 defun 4) (17 eq 3)
    (18 if 3) (19 list 4) (20 let 4) (21 and 3) (22 let 3)
    (23 error 2) (26 not 2) (27 or 3) (28 list 2) (29 gensym 1)
    (30 defparameter 3) (31 progn 3)
    ;; Tags 32..63 are reserved for short lists, CLOS symbols and replay.
    (64 name 2 :clos) (65 dolist 3) (66 declare 2) (67 nreverse 2)
    (68 or 4) (69 %accept 2 :loop) (70 write-string 3) (71 aref 3)
    (72 get-setf-expansion 3) (73 pathname 2) (74 caar 2) (75 %peek 2 :loop)
    (76 %take 1 :loop) (77 slot-definition-name 2) (78 fourth 2)
    (79 %pathname-case 3 :clos) (80 first 2) (81 and 4) (82 typep 3)
    (83 defvar 3) (84 list* 4) (85 %bind 3 :loop) (86 get 3)
    (87 = 3) (88 %classp 2 :clos) (89 lambda 3) (90 values 3)
    (91 %nth 3 :clos) (92 %compile-form 3 :clos) (93 %%while 4 :loop)
    (94 1+ 2) (95 class-name 2)
    ;; Long proper lists use a counted spine, freeing another prefix bank.
    (96 append 3) (97 setf 3) (98 consp 2) (99 reverse 2)
    (100 find-class 2) (101 defconstant 3) (102 length 2) (103 error 6)
    (104 member 3) (105 macro-function 2) (106 return-from 3) (107 char 3)
    (108 stringp 2) (109 defmacro 4) (110 function 2) (111 fdefinition 2)
    (112 symbolp 2) (113 class-of 2) (114 third 2) (115 ignore 2)
    (116 second 2) (117 %map 3 :clos) (118 %cell 3 :clos) (119 list 5)
    (120 defun 5) (121 %word 3 :loop) (122 %quote 2 :clos) (123 %member 3 :clos)
    (124 %%while 3 :loop) (125 %get 3 :clos) (126 %popped 2 :clos)))

(defvar *runtime-library-optimize-prefixes* t)

;; The high byte of a CLOS index occupies a tag between the last short
;; list and the replay tag. Keep the same ordinal in every representation.
(defconstant +library-clos-first-tag+ 40)
(defconstant +library-clos-tag-count+ (- 63 +library-clos-first-tag+))
(defconstant +library-clos-index-limit+ (ash +library-clos-tag-count+ 8))

(defun library-symbol-payload-size (namespace index)
  (if (and (eq namespace :clos) (< index +library-clos-index-limit+))
      1
      (max 1 (ceiling (integer-length index) 7))))

(defun runtime-library-prefixes (libraries)
  "Choose profitable list prefixes and integer constants, retaining existing tags."
  (let ((counts (make-hash-table :test 'equal)) (costs (make-hash-table :test 'equal)) (order nil))
    (labels ((key (entry) (list (second entry) (third entry) (fourth entry)))
             (table-cost (entry)
               ;; Use signed LEB width above zero as a cheap proxy for the
               ;; incremental cost in the compressed prefix table.
               (let ((value (runtime-library-prefix-value (cons 0 entry))) (size 0))
                 (when (logbitp 31 value) (decf value #x100000000))
                 (loop for byte = (logand value 127) do
                   (incf size) (setq value (ash value -7))
                   (when (or (and (zerop value) (< byte 64)) (and (= value -1) (>= byte 64)))
                     (return (1- size))))))
             (score (entry) (- (* (gethash entry counts) (gethash entry costs)) (table-cost entry)))
             (record (entry cost)
               (unless (gethash entry counts)
                 (push entry order) (setf (gethash entry costs) cost))
               (incf (gethash entry counts 0))))
      (dolist (library libraries)
        (destructuring-bind (forms symbols private-tag &optional loop-symbols) library
          (labels ((walk (form)
                     (cond
                      ((and (integerp form) (<= -134217727 form 134217727))
                       ;; A zero list length distinguishes an integer in the
                       ;; same table. Include the ZigZag payload's full cost.
                       (let ((bits (logxor (ash form 1) (ash form -63))) (size 1))
                         (loop while (>= bits 128) do (incf size) (setq bits (ash bits -7)))
                         (record (list form 0 :integer) size)))
                      ((consp form)
                       (let ((tail form) (size 0))
                         (loop while (consp tail) do (incf size) (setq tail (cdr tail)))
                         (when (and (null tail) (<= size 7) (symbolp (car form)))
                           (let* ((symbol (car form)) (id (position symbol *runtime-symbols*))
                                  (namespace (unless id (if (or (= private-tag 25) (member symbol *shared-loop-symbols*)) :loop :clos)))
                                  (entry (list symbol size namespace))
                                  (compact (find-if (lambda (item) (and (eq symbol (first item)) (eq namespace (third item)))) *runtime-library-symbol-codes*))
                                  (index (or id (position symbol (if (eq namespace :loop) loop-symbols symbols)))))
                             (record entry (if (or (null symbol) compact) 1
                                               (1+ (library-symbol-payload-size namespace index)))))))
                       (loop while (consp form) do (walk (car form)) (setq form (cdr form)))
                       (walk form)))))
            (mapc #'walk forms))))
      (let* ((tags (loop for tag from 2 below 127
                        unless (or (member tag '(3 4 6 7 10 16 24 25)) (<= 32 tag 63)) collect tag))
             (selected (stable-sort (remove-if-not (lambda (entry) (plusp (score entry))) (nreverse order)) #'> :key #'score))
             (selected (subseq selected 0 (min (length tags) (length selected))))
             (kept (remove-if-not (lambda (entry) (member (key entry) selected :test #'equal)) *runtime-library-prefixes*))
             (remaining (remove-if (lambda (entry) (find entry kept :key #'key :test #'equal)) selected))
             (free (remove-if (lambda (tag) (assoc tag kept)) tags)))
        (sort (append (copy-list kept) (loop for tag in free for entry in remaining collect (cons tag entry))) #'< :key #'first)))))

(defun runtime-library-prefix-value (entry)
  (if (null entry) 0
    (destructuring-bind (tag symbol length &optional namespace) entry
      (declare (ignore tag))
      (when (eq namespace :integer)
        (return-from runtime-library-prefix-value
          (ash (1+ (logxor (ash symbol 1) (ash symbol -63))) 3)))
      (let* ((table (case namespace
                      (:clos (symbol-value '*clos-library-symbols*))
                      (:loop (symbol-value '*loop-library-symbols*))
                      (otherwise *runtime-symbols*)))
             (index (or (position symbol table) (error "Unknown prefix symbol ~S" symbol))))
        (logior (case namespace (:clos #x40000000) (:loop #x80000000) (otherwise 0))
          (ash index 3) length)))))

(defun runtime-library-prefix-namespace-p (entry symbols private-tag loop-symbols)
  (case (fourth entry)
    (:integer nil)
    (:clos (and (= private-tag 24) (boundp '*clos-library-symbols*)
                (eq symbols (symbol-value '*clos-library-symbols*))))
    (:loop (and (boundp '*loop-library-symbols*)
                (or (and (= private-tag 25) (eq symbols (symbol-value '*loop-library-symbols*)))
                    (and (= private-tag 24) (member (second entry) *shared-loop-symbols*)
                         (eq loop-symbols (symbol-value '*loop-library-symbols*))))))
    (otherwise t)))

(defvar *runtime-library-symbol-codes* nil)

(defun runtime-library-symbol-codes (libraries)
  "Choose one-byte symbol references by the number of payload bytes saved.
Entries retain symbol and namespace identities, rather than table offsets."
  (let ((counts (make-hash-table :test 'equal)) (order nil))
    (dolist (library libraries)
      (destructuring-bind (forms symbols private-tag &optional loop-symbols) library
        (labels ((walk (form)
                   (cond
                     ((consp form)
                      (let ((length 0) (tail form))
                        (loop while (consp tail) do (incf length) (setf tail (cdr tail)))
                        (when (and (null tail)
                                   (find-if (lambda (entry)
                                     (and (eq (car form) (second entry)) (= length (third entry))
                                          (runtime-library-prefix-namespace-p entry symbols private-tag loop-symbols)))
                                     *runtime-library-prefixes*))
                          (setf form (cdr form))))
                      (loop while (consp form) do (walk (car form)) (setf form (cdr form)))
                      (walk form))
                     ((and form (symbolp form))
                      (let* ((id (position form *runtime-symbols*))
                             (namespace (unless id (if (or (= private-tag 25)
                                       (member form *shared-loop-symbols*)) :loop :clos)))
                             (entry (list form namespace))
                             (index (or id (position form (if (eq namespace :loop)
                                                            (symbol-value '*loop-library-symbols*) symbols)))))
                        (unless (gethash entry counts) (push entry order))
                        (incf (gethash entry counts 0) (library-symbol-payload-size namespace index)))))))
          (mapc #'walk forms))))
    ;; Retain the existing namespace/index order inside the selected bank.
    (let ((selected (subseq (stable-sort (nreverse order) #'> :key (lambda (entry) (gethash entry counts)))
                           0 (min 128 (hash-table-count counts)))))
      (stable-sort (mapcar (lambda (entry) (list (first entry) 0 (second entry))) selected)
        #'< :key (lambda (entry) (runtime-library-prefix-value (cons 0 entry)))))))

(defun runtime-library-bytes (forms symbols private-tag &optional loop-symbols)
  "Pack library literals using byte tags, LEB128 payloads, and ZigZag integers.
Tags 32..39 encode proper lists of 1..8 elements. Tag 7 carries a counted
spine and a dotted-tail flag. Tags 40..62 carry the high byte of a CLOS
index followed by its low byte. Larger indices use tag 24 and ULEB128.
Tags 128..255 encode common symbols from the public and private tables.
Tag 63 replays an earlier complete subform into fresh objects.
Tag 127 references earlier string contents; decoding still creates a fresh string.
String headers use bit 31 for a raw-byte body; other bodies contain ULEB character codes.
Other tags abbreviate proper list prefixes or frequent integer constants
from *RUNTIME-LIBRARY-PREFIXES*."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (strings (make-hash-table :test 'equal))
        (subforms (make-hash-table :test 'equal)) (references 0) (next-subform 0))
    (labels ((emit-byte (n) (vector-push-extend n bytes))
             (u32 (n) (dotimes (i 4) (emit-byte (ldb (byte 8 (* 8 i)) n))))
             (uleb (n)
               (assert (typep n '(unsigned-byte 64)))
               (loop do (emit-byte (logior (logand n 127) (if (>= n 128) 128 0)))
                        (setf n (ash n -7)) while (plusp n)))
             (emit (form)
               (let ((previous (and (consp form) (gethash form subforms))))
                 (if previous
                     (progn (incf references) (emit-byte 63) (uleb previous))
                     (let ((start (length bytes)) (string-count (hash-table-count strings))
                           (reference-count references))
                       (emit-original form)
                       ;; Replaying a raw subtree must neither introduce string
                       ;; IDs nor follow another subform reference. These same
                       ;; completion conditions are checked by the decoder.
                       (when (and (consp form) (= string-count (hash-table-count strings))
                                  (= reference-count references)
                                  (<= (- (length bytes) start) 128)
                                  (> (- (length bytes) start)
                                     (1+ (max 1 (ceiling (integer-length next-subform) 7)))))
                         (setf (gethash form subforms) next-subform)
                         (incf next-subform))))))
             (emit-original (form)
               (cond ((null form) (emit-byte 0))
                     ((consp form)
                      (let ((length 0) (tail form))
                        (loop while (consp tail) do (incf length) (setf tail (cdr tail)))
                        (let ((prefix (and (null tail)
                                       (find-if (lambda (entry)
                                                  (and (eq (car form) (second entry))
                                                       (= length (third entry))
                                                       (runtime-library-prefix-namespace-p entry symbols private-tag loop-symbols)))
                                                *runtime-library-prefixes*))))
                          (cond (prefix (emit-byte (first prefix)) (setf form (cdr form)))
                                ((and (null tail) (< (+ 31 length) +library-clos-first-tag+))
                                 (emit-byte (+ 31 length)))
                                (t (emit-byte 7) (uleb (+ (* 2 length) (if tail 1 0))))))
                        (loop while (consp form) do (emit (car form)) (setf form (cdr form)))
                        (when tail (emit tail))))
                     ((symbolp form)
                      (let* ((id (position form *runtime-symbols*))
                             (compact (position-if (lambda (entry)
                               (and (eq form (first entry))
                                 (runtime-library-prefix-namespace-p (cons 0 entry) symbols private-tag loop-symbols)))
                               *runtime-library-symbol-codes*)))
                        (if compact (emit-byte (+ 128 compact))
                            (let* ((cross (and (= private-tag 24) (member form *shared-loop-symbols*)))
                                   (tag (if id 6 (if cross 25 private-tag)))
                                   (index (or id (position form (if cross loop-symbols symbols))
                                              (error "Unknown library symbol ~S" form))))
                              (if (and (= tag 24) (< index +library-clos-index-limit+))
                                  (progn (emit-byte (+ +library-clos-first-tag+ (ash index -8)))
                                         (emit-byte (logand index 255)))
                                  (progn (emit-byte tag) (uleb index)))))))
                     ((integerp form)
                      (assert (typep form '(signed-byte 64)))
                      (let ((constant (find-if (lambda (entry)
                                        (and (eq (fourth entry) :integer) (= form (second entry))))
                                      *runtime-library-prefixes*)))
                        (if constant (emit-byte (first constant))
                            (progn (emit-byte 1) (uleb (logxor (ash form 1) (ash form -63)))))))
                     ((floatp form)
                      (emit-byte (if (typep form 'double-float) 4 3))
                      (cffi:with-foreign-object (value :double)
                        (setf (cffi:mem-ref value :double) (float form 1.0d0))
                        (let ((bits (cffi:mem-ref value :uint64)))
                          (u32 (ldb (byte 32 0) bits)) (u32 (ldb (byte 32 32) bits)))))
                     ((characterp form) (emit-byte 16) (uleb (char-code form)))
                     ((stringp form)
                      (multiple-value-bind (index present) (gethash form strings)
                         (if present
                            (progn (emit-byte 127) (uleb index))
                            (let ((length (length form)) (high-bytes 0) (byte-string-p nil))
                              (unless (<= length #x7fffffff)
                                (error "Library string length ~D exceeds the 31-bit format limit." length))
                              (setf byte-string-p
                                    (loop for char across form for code = (char-code char)
                                          always (and (<= code 255)
                                                      (progn (when (>= code 128) (incf high-bytes)) t))))
                              (setf (gethash form strings) (hash-table-count strings))
                              ;; A flagged header occupies five ULEB bytes. Use
                              ;; raw bytes only when their savings exceed that
                              ;; header cost, keeping ordinary text unchanged.
                              (let ((raw (and byte-string-p
                                             (> high-bytes (- 5 (max 1 (ceiling (integer-length length) 7)))))))
                                (emit-byte 10) (uleb (if raw (logior #x80000000 length) length))
                                (loop for char across form do
                                  (if raw (emit-byte (char-code char)) (uleb (char-code char)))))))))
                     (t (error "Unsupported library literal ~S" form)))))
      (mapc #'emit forms)) bytes))

(defun map-library-matches (bytes position previous mask visit &optional suffixes)
  ;; Chains are newest first. An out-of-window link excludes every older
  ;; candidate. Count comparisons even when a hash collision yields no match.
  (declare (type fixnum position mask) (type simple-vector previous)
           (type (or null (simple-array (unsigned-byte 32) (*))) suffixes))
  (let ((limit (min 131 (- (length bytes) position))) (work 0))
    (loop repeat 32
          for candidate of-type fixnum = (aref previous (logand position mask))
            then (aref previous (logand candidate mask))
          for distance = (- position candidate)
          while (and (>= candidate 0) (<= distance 65535)) do
      ;; During the backward pass a match at the same distance one byte
      ;; later supplies the entire suffix. Still compare the leading byte.
      ;; Only the 256 KiB refinement pass packs a position and 8-bit length.
      (let ((cached (and suffixes (aref suffixes distance))) (count 0))
        (incf work)
        (if (and cached (= (ash cached -8) (1+ position)))
            (when (= (aref bytes position) (aref bytes candidate))
              (setf count (min limit (1+ (logand cached 255)))))
            (loop while (and (< count limit)
                             (= (aref bytes (+ position count)) (aref bytes (+ candidate count))))
                  do (incf count) (incf work)))
        (when (>= count 4)
          (when suffixes (setf (aref suffixes distance) (+ (* position 256) count)))
          (when (funcall visit count distance) (return)))))
    work))

(defun runtime-library-tokens (bytes)
  "Pack bootstrap bytes into bounded literals and overlapping back references.
Tokens 0..63 introduce 1..64 literal bytes. Tokens 64..127 copy 4..67
bytes with a one-byte backward distance. Tokens 128..255 copy 4..131
bytes with a little-endian two-byte backward distance. Distances are nonzero.
Return reusable match chains for small inputs when the bounded parse succeeds."
  (let* ((size (length bytes))
         (heads (make-array 65536 :initial-element -1))
         ;; Keep all links only when refining. Otherwise the overwritten
         ;; link in the ring is already outside the distance window.
         (refine (<= size #x40000))
         (mask (if refine -1 #xffff))
         (previous (make-array (if refine size 65536) :initial-element -1)))
    (labels ((hash-at (index)
               (logxor (ash (aref bytes index) 8)
                       (ash (aref bytes (+ index 1)) 5)
                       (ash (aref bytes (+ index 2)) 2)
                       (aref bytes (+ index 3))))
             (remember (index)
               (let ((slot (logand index mask)))
                 (if (<= (+ index 4) size)
                     (let ((hash (hash-at index)))
                       (setf (aref previous slot) (aref heads hash)
                             (aref heads hash) index))
                     (setf (aref previous slot) -1))))
             (matches (position)
               (remember position)
               (let ((wide-length 0) (wide-distance 0)
                     (short-length 0) (short-distance 0))
                 (flet ((consider (count distance)
                          (when (> count wide-length)
                            (setf wide-length count wide-distance distance))
                          (when (and (<= distance 255) (> (min count 67) short-length))
                            (setf short-length (min count 67) short-distance distance))
                          ;; At the maximum length no older match can
                          ;; improve either width at uniform byte prices.
                          (= count (min 131 (- size position)))))
                   (let ((work (map-library-matches bytes position previous mask #'consider)))
                     (values wide-length wide-distance short-length short-distance work)))))
             (greedy ()
               (fill heads -1)
               (let ((output (make-array 0 :element-type '(unsigned-byte 8)
                                           :adjustable t :fill-pointer 0))
                     (position 0) (literal-start 0))
                 (flet ((flush-literals (end)
                          (loop while (< literal-start end) do
                            (let ((count (min 64 (- end literal-start))))
                              (vector-push-extend (1- count) output)
                              (loop for index from literal-start below (+ literal-start count)
                                    do (vector-push-extend (aref bytes index) output))
                              (incf literal-start count)))))
                   (loop while (< position size) do
                     (multiple-value-bind (wide-length wide-distance short-length short-distance)
                         (matches position)
                       (let* ((short-p (and (plusp short-length)
                                            (>= (- short-length 2) (- wide-length 3))))
                              (length (if short-p short-length wide-length))
                              (distance (if short-p short-distance wide-distance)))
                         (if (plusp length)
                             (progn
                               (flush-literals position)
                               (vector-push-extend (+ (if short-p 60 124) length) output)
                               (vector-push-extend (logand distance 255) output)
                               (unless short-p (vector-push-extend (ash distance -8) output))
                               ;; Matches may start inside earlier copies.
                               (loop for index from (1+ position) below (+ position length)
                                     do (remember index))
                               (incf position length)
                               (setf literal-start position))
                             (incf position)))))
                   (flush-literals size))
                 output))
             (emit-parse (tokens distances cost)
               (let ((output (make-array cost :element-type '(unsigned-byte 8)))
                     (write-position cost)
                     (end size))
                 (loop while (plusp end) do
                   (let* ((token (aref tokens end))
                          (count (cond ((< token 64) (1+ token))
                                       ((< token 128) (- token 60))
                                       (t (- token 124))))
                          (start (- end count)))
                     (decf write-position (cond ((< token 64) (1+ count))
                                                ((< token 128) 2)
                                                (t 3)))
                     (setf (aref output write-position) token)
                     (if (< token 64)
                         (replace output bytes :start1 (1+ write-position)
                                               :start2 start :end2 end)
                         (let ((distance (aref distances end)))
                           (setf (aref output (1+ write-position)) (logand distance 255))
                           (when (>= token 128)
                             (setf (aref output (+ write-position 2)) (ash distance -8)))))
                     (setf end start)))
                 output))
             (minimum-size ()
               (let* ((infinity (1+ (* 2 size)))
                      (costs (make-array 256 :element-type '(unsigned-byte 32)
                                             :initial-element infinity))
                      (tokens (make-array (1+ size) :element-type '(unsigned-byte 8)))
                      (distances (make-array (1+ size) :element-type '(unsigned-byte 16)))
                      (literal-starts (make-array 64 :element-type '(unsigned-byte 32)))
                      (head 0) (tail 0) (work-left #x2000000))
                 (flet ((literal-cost (start)
                          (- (aref costs (logand start 255)) start))
                        (offer-matches (position length distance token-base cost)
                          ;; The longest match of each width supplies every
                          ;; legal prefix at the same encoded cost.
                          (loop for count from 4 to length
                                for end = (+ position count)
                                for slot = (logand end 255)
                                when (< cost (aref costs slot)) do
                                  (setf (aref costs slot) cost
                                        (aref tokens end) (+ token-base count)
                                        (aref distances end) distance))))
                   (setf (aref costs 0) 0)
                   (loop for position from 0 to size
                         for slot = (logand position 255) do
                     ;; A literal from START costs its prefix cost plus
                     ;; POSITION - START + 1. The deque keeps possible starts
                     ;; in increasing order of prefix cost minus START.
                     (when (plusp position)
                       (let* ((start (aref literal-starts (logand head 63)))
                              (cost (+ (literal-cost start) position 1)))
                         ;; On ties prefer literals. Their context model can
                         ;; encode them more cheaply than a match distance.
                         (when (<= cost (aref costs slot))
                           (setf (aref costs slot) cost
                                 (aref tokens position) (1- (- position start))))
                         (when (= (- position start) 64)
                           (incf head))))
                     (when (= position size)
                       (return (emit-parse tokens distances (aref costs slot))))
                     (let ((cost (literal-cost position)))
                       (loop while (and (< head tail)
                                        (>= (literal-cost (aref literal-starts (logand (1- tail) 63)))
                                            cost))
                             do (decf tail)))
                     (setf (aref literal-starts (logand tail 63)) position)
                     (incf tail)
                     ;; Only the last 64 prefix costs and next 131 match
                     ;; endpoints are live. This endpoint first enters reach
                     ;; here, so discard the stale cost before offering matches.
                     (setf (aref costs (logand (+ position 131) 255)) infinity)
                     (multiple-value-bind (wide-length wide-distance short-length short-distance work)
                         (matches position)
                       (decf work-left (+ work wide-length short-length))
                       (when (minusp work-left) (return nil))
                       (offer-matches position wide-length wide-distance 124 (+ (aref costs slot) 3))
                       (offer-matches position short-length short-distance 60 (+ (aref costs slot) 2))))))))
      ;; The parse uses three bytes of choice storage per input byte.
      ;; Bound both that storage and the work spent relaxing match lengths.
      (let ((tokens (and (<= size #x100000) (minimum-size))))
        (if tokens (values tokens (and refine previous)) (greedy))))))

;; The low distance bytes adapt more slowly than the other symbols.
(defconstant +library-token-context+ 2)
(defconstant +library-high-distance-context+ 4)
(defconstant +library-shared-literal-context+ 5)
(defconstant +library-literal-context+ 6)
;; Give each preceding ASCII byte its own tree to retain letter pairs
;; in names and text. Higher bytes share trees in aligned groups of eight.
(defconstant +library-literal-split+ 128)
(defconstant +library-group-offset+ (- +library-literal-split+ (ash +library-literal-split+ -3)))

(defun library-model-size ()
  (* 256 (+ +library-literal-context+ +library-group-offset+ 32)))

;; Two 12-bit lanes decay independently by 1/8, approaching a combined
;; weight of 1536. Mask off bits shifted from the high lane into the low.
(defconstant +library-count-mask+ #x1ff1ff)
(defconstant +library-count-step+ 192)

(defun library-literal-context (bytes position)
  (let ((previous (if (zerop position) 0 (aref bytes (1- position)))))
    (+ +library-literal-context+
       (if (< previous +library-literal-split+) previous
           (+ +library-group-offset+ (ash previous -3))))))

(defun map-library-symbols (tokens bytes visit &optional predict)
  (let ((input 0) (position 0) (previous-token 0))
    (flet ((next () (prog1 (aref tokens input) (incf input))))
      (loop while (< input (length tokens)) for token = (next) do
        (funcall visit (+ +library-token-context+ (if (< previous-token 64) 0 1)) token)
        (setf previous-token token)
        (if (< token 64)
            (loop repeat (1+ token) do
              (funcall visit (library-literal-context bytes position) (next))
              (incf position))
            (let ((wide (>= token 128)))
              (funcall visit (if wide 1 0) (next))
              (when wide (funcall visit +library-high-distance-context+ (next)))
              (let ((count (- token (if wide 124 60))))
                (when predict
                  (loop for i from position below (+ position count) do
                    (funcall predict (library-literal-context bytes i) (aref bytes i))))
                (incf position count))))))))

(defun make-library-model ()
  (let ((model (make-array (library-model-size) :element-type '(unsigned-byte 32) :initial-element 0)))
    (fill model 1024 :end (* 256 +library-literal-context+))))

(declaim (inline library-literal-probability))
(defun library-literal-probability (model index node one update)
  (declare (type (simple-array (unsigned-byte 32) (*)) model) (type fixnum index node))
  (let* ((shared (+ (* +library-shared-literal-context+ 256) node))
         (prior (aref model shared))
         (counts (aref model index))
         (zeros (logand counts #xfff))
         (ones (ash counts -12)))
    (when update
      (setf (aref model shared) (+ (- prior (ash prior -2)) (if one 10 500))
            (aref model index)
            (+ (- counts (logand (ash counts -3) +library-count-mask+))
               (if one (ash +library-count-step+ 12) +library-count-step+))))
    (+ zeros (ash (* (- 2048 zeros ones) prior) -11))))

(defun range-encode-library-tokens (tokens bytes)
  "Encode the LZ parse using adaptive binary range coding. Each context has
a byte-prefix tree of 11-bit probabilities. Tokens follow either a literal
run or a match. Literal counts selected by the preceding output byte
supplement a prior shared by all literals. Short distance,
wide distance low and wide distance high are distinct."
  (let ((model (make-library-model))
        (output (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
        (low 0) (range #xffffffff) (cache 0) (pending 1))
    (declare (type (unsigned-byte 33) low) (type (unsigned-byte 32) range))
    (labels ((shift-low ()
               ;; Cache a leading byte until a carry into it can be ruled out.
               ;; Intervening FF bytes become zero if the carry arrives.
               (let ((word (ldb (byte 32 0) low))
                     (carry (ash low -32)))
                 (when (or (< word #xff000000) (plusp carry))
                   (loop repeat pending do
                     (vector-push-extend (logand #xff (+ cache carry)) output)
                     (setf cache #xff))
                   (setf pending 0 cache (ash word -24)))
                 (incf pending)
                 (setf low (ash (ldb (byte 24 0) word) 8))))
             (adapt (index shift one)
               (let ((p (aref model index)))
                 (if one
                     (decf (aref model index) (ash p shift))
                     (incf (aref model index) (ash (- 2048 p) shift)))
                 p))
             (encode (context value)
               (declare (type fixnum context value))
               (loop with node = 1
                     with shift = (if (< context +library-token-context+) -6 -4)
                     for bit downfrom 7 to 0
                     for one = (logbitp bit value)
                     for index = (+ (* context 256) node)
                     for probability = (if (>= context +library-literal-context+)
                                           (library-literal-probability model index node one t)
                                           (adapt index shift one))
                     for bound = (* (ash range -11) probability) do
                 (setf node (* node 2))
                 (if one
                     (progn (incf node) (incf low bound) (decf range bound))
                     (setf range bound))
                 (when (< range #x1000000)
                   (setf range (ash range 8))
                   (shift-low)))))
      ;; Record the exact output length independently of the range interval.
      ;; Several highly probable zero bits can leave the lower endpoint and
      ;; byte input position unchanged. They cannot authenticate a length.
      (unless (< (length bytes) #x1000000) (error "Bootstrap byte stream exceeds 24-bit length."))
      (vector-push-extend (ldb (byte 8 16) (length bytes)) output)
      (vector-push-extend (ldb (byte 8 8) (length bytes)) output)
      (map-library-symbols tokens bytes #'encode)
      ;; Select the lower endpoint. The reader finishes with zero residual
      ;; code and exactly consumed input. The leading carry byte is always
      ;; zero, so its slot stores the low byte of the length.
      (loop repeat 5 do (shift-low))
      (setf (aref output 2) (ldb (byte 8 0) (length bytes)))
      output)))

(defun library-symbol-price (probability)
  ;; Round -log2(P) to 1/64 bit deterministically. Normalize 1/P to
  ;; [1,2) in fixed point, then square to extract each fractional bit.
  (let* ((d (denominator probability)) (n (numerator probability))
         (bits (- (integer-length d) (integer-length n))))
    (when (> (ash n bits) d) (decf bits))
    (let ((x (floor (ash d 24) (ash n bits))))
      (loop repeat 7 do
        (setf x (ash (* x x) -24) bits (* bits 2))
        (when (>= x (ash 1 25))
          (incf bits)
          (setf x (ash x -1))))
      (ash (1+ bits) -1))))

(defparameter *library-bit-prices*
  (let ((table (make-array 2049 :element-type '(unsigned-byte 16))))
    (loop for p from 1 to 2048 do (setf (aref table p) (library-symbol-price (/ p 2048))))
    table))

;; Prices for token and distance contexts precede one price per input byte.
(defconstant +library-literal-price-offset+ (* +library-shared-literal-context+ 256))

(defun library-symbol-prices (tokens bytes)
  ;; Estimate the literal price at each byte using the preceding parse's
  ;; adaptive model. Price bytes in matches without training on them.
  ;; Token and distance frequencies include a half observation per symbol.
  (let* ((base +library-literal-price-offset+)
         (counts (make-array base :initial-element 1))
         (totals (make-array +library-shared-literal-context+ :initial-element 256))
         (model (make-library-model))
         (bits *library-bit-prices*)
         (prices (make-array (+ base (length bytes)) :element-type '(unsigned-byte 16)))
         (position base))
    (declare (type (simple-array (unsigned-byte 16) (*)) bits))
    (labels ((literal (context value &optional update)
               (declare (type fixnum context value))
               ;; Charge half a bit per literal for its extra decoder work.
               ;; Final selection still compares actual packed lengths.
               (loop with node = 1 with price of-type fixnum = 32
                     for bit downfrom 7 to 0
                     for one = (logbitp bit value)
                     for index = (+ (* context 256) node)
                     for p = (library-literal-probability model index node one update) do
                 (incf price (aref bits (if one (- 2048 p) p)))
                 (setf node (+ (* node 2) (if one 1 0)))
                 finally (setf (aref prices position) price))
               (incf position))
             (observe (context value)
               (if (>= context +library-literal-context+)
                   (literal context value t)
                   (progn
                     (incf (aref counts (+ (* context 256) value)) 2)
                     (incf (aref totals context) 2)))))
      (map-library-symbols tokens bytes #'observe #'literal)
      (dotimes (index base)
        (setf (aref prices index)
              (library-symbol-price (/ (aref counts index) (aref totals (ash index -8)))))))
    prices))

(defun refine-library-tokens (bytes previous prices)
  ;; Minimize estimated suffix cost for both preceding token kinds.
  ;; The 256 KiB cap and bounded literal prices (at most eight bits per
  ;; binary decision plus half a bit per byte) keep the suffix cost in 32 bits.
  (declare (type (simple-array (unsigned-byte 16) (*)) prices))
  (let* ((size (length bytes))
         (costs (make-array (* 2 (1+ size)) :element-type '(unsigned-byte 32)
                                             :initial-element #xffffffff))
         (choices (make-array (* 2 size) :element-type '(unsigned-byte 32)))
         (suffixes (make-array (min size 65536) :element-type '(unsigned-byte 32) :initial-element 0))
         (distances (make-array 256 :element-type '(unsigned-byte 32) :initial-element #xffffffff))
         (work-left #x2000000))
    (setf (aref costs (* 2 size)) 0 (aref costs (1+ (* 2 size))) 0)
    (loop for position downfrom (1- size) to 0 for at = (* 2 position) do
      (let ((short 3) (wide 3))
        (declare (type fixnum short wide))
        (labels ((offer (token distance rest)
                   (declare (type fixnum token distance) (type (unsigned-byte 32) rest))
                   (dotimes (state 2)
                     (let ((cost (+ rest (aref prices (+ (* 256 (+ +library-token-context+ state)) token))))
                           (index (+ at state)))
                       (when (< cost (aref costs index))
                         (setf (aref costs index) cost
                               (aref choices index) (+ token (* 256 distance)))))))
                 (record (token price distance)
                   ;; Order by price, breaking ties in favor of nearer copies.
                   (decf work-left)
                   (setf (aref distances token)
                         (min (aref distances token) (+ (* price 65536) distance))))
                 (consider (count distance)
                   (declare (type fixnum count distance))
                   ;; A near copy is legal at either width, with distinct prices.
                   (when (< distance 256)
                     (let ((length (min count 67)))
                       (record (+ 60 length) (aref prices distance) distance)
                       (setf short (max short length))))
                   (record (+ 124 count)
                           (+ (aref prices (+ 256 (logand distance 255)))
                              (aref prices (+ (* 256 +library-high-distance-context+) (ash distance -8))))
                           distance)
                   (setf wide (max wide count))
                   nil)
                 (matches (maximum base)
                   ;; Every match covers all shorter prefixes of this width.
                   ;; Sweep from longest to shortest to offer the cheapest
                   ;; distance for each token once in each preceding state.
                   (decf work-left (* 2 (- maximum 3)))
                   (loop with best = #xffffffff for length downfrom maximum to 4
                         for token = (+ base length) do
                     (setf best (min best (aref distances token))
                           (aref distances token) #xffffffff)
                     (offer token (logand best #xffff)
                            (+ (ash best -16) (aref costs (1+ (* 2 (+ position length)))))))))
          (declare (inline offer record) (dynamic-extent #'consider))
          (loop with sum of-type fixnum = 0 for end from (1+ position) to (min size (+ position 64)) do
            (incf sum (aref prices (+ +library-literal-price-offset+ (1- end))))
            (offer (- end position 1) 0 (+ sum (aref costs (* 2 end)))))
          (let ((search-work (map-library-matches bytes position previous -1 #'consider suffixes)))
            (decf work-left (+ search-work (min 64 (- size position)))))
          (matches short 60)
          (matches wide 124)
          (when (minusp work-left) (return-from refine-library-tokens nil)))))
    (let ((output (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
          (position 0) (state 0))
      (loop while (< position size)
            for choice = (aref choices (+ (* 2 position) state))
            for token = (logand choice 255) do
        (vector-push-extend token output)
        (setf state (if (< token 64) 0 1))
        (if (< token 64)
            (loop repeat (1+ token) do
              (vector-push-extend (aref bytes position) output)
              (incf position))
            (progn
              (vector-push-extend (ldb (byte 8 8) choice) output)
              (when (>= token 128) (vector-push-extend (ash choice -16) output))
              (incf position (- token (if (< token 128) 60 124))))))
      output)))

(defun compress-runtime-library-bytes (bytes)
  (multiple-value-bind (tokens previous) (runtime-library-tokens bytes)
    (let ((best (range-encode-library-tokens tokens bytes)))
      (when previous
        (loop repeat 2 do
          (setf tokens (refine-library-tokens bytes previous (library-symbol-prices tokens bytes)))
          (unless tokens (return))
          (let ((packed (range-encode-library-tokens tokens bytes)))
            (when (< (length packed) (length best)) (setf best packed)))))
      best)))

(defun runtime-library-data (bytes)
  (wat-fragment (with-output-to-string (out)
    (write-char #\" out)
    (loop for byte across bytes do (format out "\\~2,'0X" byte))
    (write-char #\" out))))
