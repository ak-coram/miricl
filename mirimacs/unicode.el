;;; Build sparse Mule tables in the disposable Miriel image.  -*- lexical-binding: t; -*-

;; Keep each table local to its generated library.  The caller passes
;; the raw entries as one literal, including ranges and block defaults.
(defmacro mirimacs--unicode-property (property default slots entries)
  (let ((index 0) setters)
    (while slots
      (setq index (1+ index))
      (if (car slots)
          (setq setters (cons `(set-char-table-extra-slot table ,index ',(car slots))
                              setters)))
      (setq slots (cdr slots)))
    `(let ((table (make-char-table 'char-code-property-table)))
       (set-char-table-extra-slot table 0 ',property)
       ,@(nreverse setters)
       ,@(if default `((set-char-table-range table nil ,default)))
       (dolist (entry ',entries)
         ;; A compiled literal can share equal decomposition lists.  Give
         ;; each character its own list, as GNU's decoder does, so that
         ;; map-char-table gives char-fold individual characters.
         (set-char-table-range table (car entry)
                               ,(if (eq property 'decomposition)
                                    '(copy-sequence (cdr entry))
                                  '(cdr entry))))
       (define-char-code-property ',property table
         (get ',property 'char-code-property-documentation)))))

;; GNU's accessor computes the algorithmic names and accepts ordinary
;; strings for the remaining characters.  Keep the three name tables
;; together so the archive only has to carry the accessor once.
(defmacro mirimacs--unicode-names (entries)
  `(let ((names (make-char-table 'char-code-property-table))
         (old (make-char-table 'char-code-property-table))
         (comments (make-char-table 'char-code-property-table))
         first)
     (set-char-table-extra-slot names 0 'name)
     (set-char-table-extra-slot old 0 'old-name)
     (set-char-table-extra-slot comments 0 'iso-10646-comment)
     (dolist (table (list names old comments))
       (set-char-table-extra-slot table 1 #'unidata-get-name)
       (set-char-table-extra-slot table 2 #'unidata-put-name)
       (set-char-table-extra-slot table 4 [nil]))
     (set-char-table-extra-slot names 4
                                (vector nil [CJK\ IDEOGRAPH TANGUT\ IDEOGRAPH HANGUL\ SYLLABLE
                                             HIGH\ SURROGATE LOW\ SURROGATE]
                                        unidata-name-jamo-name-table))
     (dolist (entry ',entries)
       (let ((code (car entry)) (name (cadr entry)))
         (cond ((/= (aref name 0) ?<) (aset names code name))
               ((string-match-p ", First>$" name) (setq first code))
               ((string-match-p ", Last>$" name)
                (let ((kind (cond ((string-match-p "^<CJK Ideograph" name) 1)
                                  ((string-match-p "^<Tangut Ideograph" name) 2)
                                  ((string-match-p "^<Hangul Syllable" name) 3)
                                  ((string-match-p "^<.*High Surrogate" name) 4)
                                  ((string-match-p "^<.*Low Surrogate" name) 5))))
                  (when kind (set-char-table-range names (cons first code) kind)))))
         (when (nth 2 entry) (aset old code (nth 2 entry)))
         (when (nth 3 entry) (aset comments code (nth 3 entry)))))
     (define-char-code-property 'name names)
     (define-char-code-property 'old-name old)
     (define-char-code-property 'iso-10646-comment comments)))

(defmacro mirimacs--unicode-confusable (table)
  `(progn
     (defconst uni-confusable-table ,table)
     (provide 'uni-confusable)))

(defmacro mirimacs--unicode-idna (rows)
  `(progn
     (defconst idna-mapping-table
       (let ((table (make-char-table nil)))
         ;; unidata-gen-idna-mapping leaves valid and deviation entries nil.
         ;; IDNA2008 excludes NV8 and XV8 even where UTS #46 says valid.
         (dolist (row ',rows)
           (let ((status (cadr row)))
             (cond ((memq status '(disallowed NV8 XV8))
                    (set-char-table-range table (car row) t))
                   ((not (memq status '(valid deviation)))
                    (set-char-table-range table (car row) status)))))
         table))
     (provide 'idna-mapping)))

(defmacro mirimacs--unicode-scripts (primary extensions)
  `(progn
     (textsec--create-script-table ',primary)
     ;; unidata-gen-scripts keeps each character's primary script first,
     ;; even when a ScriptExtensions range spans multiple primary scripts.
     (dolist (row ',extensions)
       (let ((scripts (sort (copy-sequence (cddr row)) #'string<)))
         (dolist (code (number-sequence (car row) (cadr row)))
           (let ((base (car (aref textsec--char-scripts code))))
             (aset textsec--char-scripts code (cons base (remq base scripts)))))))
     (provide 'uni-scripts)))
