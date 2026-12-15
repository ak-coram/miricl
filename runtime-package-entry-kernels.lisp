;;;; Indexed package entry algorithms. Native callbacks expose checked fields.
;;;; The resumable cursor advances in runtime-packages.lisp.
(in-package #:miricl-runtime)
(export '(package-name-hash find-present-package-entry find-inherited-package-entry
          find-accessible-package-entry package-symbol-shadowed-p package-entry-conflict-p))

(defun package-name-hash (name mask)
  (declare (type string name) (type (integer 0 #x7fffffff) mask)
           (optimize (safety 0) (debug 0))
           (inline length char char-code logxor logand * = 1+))
  (values
   (let ((hash #x811c9dc5) (index 0) (size (length name)))
     (declare (type (unsigned-byte 32) hash)
              (type (integer 0 #x7fffffff) index size))
     (tagbody next
        (if (= index size) (go done))
        (setq hash (logand #xffffffff (* (logxor hash (char-code (char name index))) #x1000193)))
        (setq index (the (integer 0 #x7fffffff) (1+ index)))
        (go next)
       done)
     (logand hash mask))))

(defun find-present-package-entry (name entry fields symbol-name)
  "Search a checked hash bucket without replacing the package's index."
  (declare (type string name) (type function fields symbol-name)
           (optimize (safety 0) (debug 0))
           (inline eq length char char-code = 1+))
  (values
   (block found
     (let ((scan entry) (slow entry) (phase nil))
       (tagbody next
          (if scan nil (return-from found nil))
          (let* ((candidate (funcall symbol-name (funcall fields scan 4 nil)))
                 (size (length name)) (other-size (length (the string candidate))) (index 0))
            (declare (type (integer 0 #x7fffffff) size other-size index))
            (if (= size other-size)
                (tagbody character
                   (if (= index size) (return-from found scan))
                   (if (= (char-code (char name index)) (char-code (char (the string candidate) index)))
                       nil (go different))
                   (setq index (the (integer 0 #x7fffffff) (1+ index)))
                   (go character)
                  different)))
          (setq scan (funcall fields scan 5 nil))
          ;; A malformed private chain must terminate even if reached through
          ;; a future serialization or representation boundary.
          (if phase
              (progn (setq slow (funcall fields slow 5 nil))
                     (if scan (if (eq scan slow) (funcall fields nil -1 nil)))))
          (setq phase (if phase nil scan))
          (go next))))))

(defun find-inherited-package-entry (name uses fields present)
  "Return the last matching external entry, or a conflict marker."
  (declare (type string name) (type function fields present)
           (optimize (safety 0) (debug 0))
           (inline car cdr eq = list-length))
  (values
   (progn
     ;; Publicly reachable malformed lists must fail before the unchecked scan.
     (if uses (if (list-length uses) nil
                   (error 'type-error :datum uses :expected-type 'list)))
     (let ((scan uses) (found nil))
       (tagbody next
          (if scan nil (go done))
          (let ((entry (funcall present name (car scan))))
            (if entry
                (if (= (the fixnum (funcall fields entry 6 nil)) 2)
                    (progn
                      (if found
                          (if (eq (funcall fields found 4 nil) (funcall fields entry 4 nil)) nil
                              (return-from find-inherited-package-entry 0)))
                      (setq found entry)))))
          (setq scan (cdr scan)) (go next)
         done)
       found))))

(defun find-accessible-package-entry (name package present inherited)
  (declare (type function present inherited) (optimize (safety 0) (debug 0)))
  (values (let ((entry (funcall present name package)))
            (if entry entry (funcall inherited name package)))))

(defun package-symbol-shadowed-p (symbol shadows)
  (declare (optimize (safety 0) (debug 0)) (inline member-eq list-length))
  (values
   (progn
     (if shadows (if (list-length shadows) nil
                      (error 'type-error :datum shadows :expected-type 'list)))
     (if (member-eq symbol shadows) t nil))))

(defun package-entry-conflict-p (symbol existing shadows)
  (declare (optimize (safety 0) (debug 0)) (inline eq member-eq list-length))
  (values
   (progn
     (if shadows (if (list-length shadows) nil
                      (error 'type-error :datum shadows :expected-type 'list)))
     (if (eq symbol existing) nil (if (member-eq existing shadows) nil t)))))

(export '(package-names-available-p collect-package-symbols collect-all-package-symbols
          make-package-iteration-state))

(defun package-names-available-p (names package fields)
  "Check normalized names against the global registry, ignoring local aliases."
  (declare (type function fields) (optimize (safety 0) (debug 0))
           (inline car cdr eq list-length))
  (values
   (progn
     (if (funcall fields names 10 nil) nil (error 'type-error :datum names :expected-type 'list))
     (let ((scan names))
       (tagbody next
          (if scan nil (return-from package-names-available-p (values t)))
          (let ((found (funcall fields (car scan) 8 nil)))
            (if found (if (eq found package) nil
                          (return-from package-names-available-p (values nil)))))
          (setq scan (cdr scan)) (go next))))))

(defun package-spine-size (items fields)
  "Observe a finite list before traversal. Service can still change its links."
  (declare (type function fields) (optimize (safety 0) (debug 0)) (inline >))
  (values
   (let ((size (funcall fields items 10 nil)))
     (if size nil (error 'type-error :datum items :expected-type 'list))
     (if (> size #x1ffffffe) (error 'program-error))
     size)))

(defun package-spine-next (items left)
  "Bound a scan by the initial length and validate the cell after service."
  (declare (type (integer 0 #x1ffffffe) left)
           (optimize (safety 0) (debug 0)) (inline = 1- consp))
  (values
   (progn
     (if (= left 0) (error 'program-error))
     (if (consp items) nil (error 'type-error :datum items :expected-type 'cons))
     (1- left))))

(defun collect-package-symbols (package external fields present)
  "Collect a fresh symbol spine. Present names exclude inherited entries."
  (declare (type function fields present) (optimize (safety 0) (debug 0))
           (inline car cdr cons = symbol-name package-spine-next))
  (values
   (let* ((entries (funcall fields package 7 nil))
          (uses (if external nil (funcall fields package 2 nil)))
          (uses-left (package-spine-size uses fields)) (left 0)
          (result nil) (phase nil))
     (declare (type (integer 0 #x1ffffffe) left uses-left))
     (tagbody source
        (setq left (package-spine-size entries fields))
       next
        (if entries nil (go advance))
        (setq left (package-spine-next entries left))
        (let ((entry (car (the cons entries))))
          ;; Selector 4 validates both the symbol (including NIL) and the
          ;; status. Only a filtered enumeration also needs the status.
          (if (if phase t external)
              (if (= (the fixnum (funcall fields entry 6 nil)) 2) nil (go skip)))
          (let ((symbol (funcall fields entry 4 nil)))
            ;; The same inherited identity may occur via several packages.
            (if phase (if (funcall present (symbol-name symbol) package) (go skip)))
            (setq result (cons symbol result))))
       skip
        (setq entries (cdr (the cons entries))) (go next)
       advance
        (if uses nil (go done))
        (setq uses-left (package-spine-next uses uses-left)
              phase t entries (funcall fields (car (the cons uses)) 7 nil)
              uses (cdr (the cons uses)))
        (go source)
       done)
     result)))

(defun collect-all-package-symbols (packages fields)
  "Collect the present symbols of every registered package."
  (declare (type function fields) (optimize (safety 0) (debug 0))
           (inline car cdr cons package-spine-next))
  (values
   (let ((scan packages) (packages-left (package-spine-size packages fields))
         (result nil) (entries nil) (left 0))
     (declare (type (integer 0 #x1ffffffe) left packages-left))
     (tagbody package
        (if scan nil (go done))
        (setq packages-left (package-spine-next scan packages-left)
              entries (funcall fields (car (the cons scan)) 7 nil)
              left (package-spine-size entries fields))
       entry
        (if entries nil (go advance))
        (setq left (package-spine-next entries left)
              result (cons (funcall fields (car (the cons entries)) 4 nil) result)
              entries (cdr (the cons entries))) (go entry)
       advance
        (setq scan (cdr (the cons scan))) (go package)
       done)
     result)))

(defun make-package-iteration-state (packages mask fields)
  "Own a finite vector of (receiver . optional inherited source) pairs."
  (declare (type function fields) (optimize (safety 0) (debug 0))
           (inline (setf svref) consp car cdr cons integerp < > zerop logand
                   make-array package-spine-next))
  (if (integerp mask) (if (if (< mask 1) t (> mask 7)) (error 'program-error))
      (error 'type-error :datum mask :expected-type 'integer))
  (values
   (let* ((scan (if packages (if (consp packages) packages (cons packages nil))))
          (left (package-spine-size scan fields))
          (sources nil) (state (make-array 5)))
     (declare (type simple-vector state) (type (integer 0 #x1ffffffe) left))
     (tagbody next
        (if scan nil (go done))
        (setq left (package-spine-next scan left))
        (let ((package (funcall fields (car (the cons scan)) 9 nil)))
          ;; SOURCES is built in reverse. Visit exports of used packages
          ;; first so UNINTERN of a present import cannot expose a second
          ;; occurrence of that symbol along the same inheritance path.
          (if (zerop (logand (the (integer 1 7) mask) 3)) nil
              (setq sources (cons (cons package nil) sources)))
          (if (zerop (logand (the (integer 1 7) mask) 4)) nil
              (let* ((uses (funcall fields package 2 nil))
                     (count (package-spine-size uses fields)))
                (declare (type (integer 0 #x1ffffffe) count))
                (tagbody source
                   (if uses nil (go end))
                   (setq count (package-spine-next uses count)
                         sources (cons (cons package (funcall fields (car (the cons uses)) 9 nil)) sources)
                         uses (cdr (the cons uses))) (go source)
                  end))))
        (setq scan (cdr (the cons scan)))
        (go next)
       done)
     (if (zerop left) nil (error 'type-error :datum packages :expected-type 'list))
     (setf (svref state 0) mask)
     ;; This private list stays unaliased across allocation and filling.
     (setf (svref state 1)
           (fill-vector-from-list (make-array (package-spine-size sources fields)) sources))
     (setf (svref state 2) 0)
     (setf (svref state 3) nil)
     (setf (svref state 4) 0)
     state)))
