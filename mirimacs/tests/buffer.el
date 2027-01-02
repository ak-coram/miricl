;;; Buffer contracts shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-check (value name)
  (if (not value) (error "Buffer test failed: %s" name)))

(with-temp-buffer
  (visual-line-mode 1)
  (mirimacs-check (and word-wrap (local-variable-p 'fringe-indicator-alist))
                  'visual-line-mode)
  (visual-line-mode -1)
  (mirimacs-check (not (local-variable-p 'fringe-indicator-alist))
                  'visual-line-restore))

(dolist (text (list "αβγ🌙" (unibyte-string 0 128 240 255)))
  (with-temp-buffer
    (set-buffer-multibyte (multibyte-string-p text))
    (insert text)
    (let ((hash (buffer-hash)))
      (goto-char 2)
      (insert "a")
      (mirimacs-check (not (equal hash (buffer-hash))) 'changed-hash)
      (delete-char -1)
      (narrow-to-region 1 2)
      (mirimacs-check (equal hash (buffer-hash (buffer-name))) 'whole-buffer-hash))))

(let* ((bytes (make-string 11 ?k))
       (wide (make-string 11 ?k t))
       (new (make-string 11 ?z t))
       (bn (get-buffer-create bytes)))
  (unwind-protect
      (with-current-buffer bn
        (unless (and (eq (get-buffer "kkkkkkkkkkk") bn) (eq (get-buffer wide) bn)
                     (not (eq bytes (buffer-name)))
                     (equal (prin1-to-string bn) "#<buffer kkkkkkkkkkk>")
                     (eq wide (generate-new-buffer-name wide bytes))
                     (eq (rename-buffer new) new) (multibyte-string-p (buffer-name))
                     (not (get-buffer bytes)))
          (error "Generated buffer names changed identity or contents")))
    (kill-buffer bn)))
(let* ((bytes (unibyte-string ?n 255)) (other "nÿ")
       (a (get-buffer-create bytes)) (b (get-buffer-create other)))
  (unwind-protect
      (unless (and (not (eq a b)) (equal (buffer-name a) bytes)
                   (eq a (get-buffer bytes)) (eq b (get-buffer other)))
        (error "Raw byte and Unicode buffer names collided"))
    (kill-buffer a) (kill-buffer b)))

(with-temp-buffer
  (let* ((name (buffer-name))
         (next (generate-new-buffer-name name)))
    (mirimacs-check
     (and (eq name (generate-new-buffer-name name name))
          (not (get-buffer next))
          (string-prefix-p (concat name "-") next)
          (string-match-p "\\`[0-9]+\\'" (substring next (1+ (length name)))))
     'hidden-buffer-name)))

(let* ((a (generate-new-buffer "rename-a"))
       (b (generate-new-buffer "rename-b"))
       (old (buffer-name a)) (taken (buffer-name b))
       (new (generate-new-buffer-name taken)) (changes 0))
  (unwind-protect
      (with-current-buffer a
        (let ((buffer-list-update-hook (list (lambda () (setq changes (1+ changes))))))
          (mirimacs-check
           (and (equal (buffer-last-name) old)
                (equal (rename-buffer old) old) (= changes 0)
                (condition-case nil (rename-buffer taken) (error t))
                (equal (rename-buffer taken t) new) (= changes 1)
                (equal (buffer-last-name) old) (eq a (get-buffer new))
                (not (get-buffer old))) 'rename))
        (setq buffer-file-truename "~/rename-a" buffer-file-number (list 42 13))
        (let ((create-lockfiles nil))
          (mirimacs-check
           (and (eq a (get-truename-buffer "~/rename-a"))
                (eq a (find-buffer 'buffer-file-number '(42 13)))
                (not (lock-buffer "~/rename-a"))) 'find-file-buffer)))
    (kill-buffer a) (kill-buffer b))
  (mirimacs-check (equal (buffer-last-name a) new) 'killed-name))

(let ((home (current-buffer)))
  (with-temp-buffer
    (mirimacs-check (eq t buffer-undo-list) 'temporary)
    (insert "äZ\n\n東京\nlast")
    (let ((gap (gap-position)))
      (goto-char 2)
      (mirimacs-check (eq (gap-position) gap) 'motion-does-not-edit))
    (let ((left (point-marker))
          (right (copy-marker (point) t)))
      (insert ?界)
      (mirimacs-check
       (equal (list (point) (position-bytes (point)) (marker-position left)
                    (marker-position right) (char-before) (char-after))
              '(3 6 2 3 ?界 ?Z)) 'unicode-insert)
      (mirimacs-check (equal (mapcar #'byte-to-position '(1 2 3 4 5 6 7 8 9 10 11 12))
                              '(1 1 2 2 2 3 4 5 6 6 6 7)) 'byte-offsets)
      (mirimacs-check (string= "ä界Z\n\n東京\nlast" (buffer-string)) 'gap-spanning-string)
      (mirimacs-check (string= "界Z\n\n東" (buffer-substring 7 2)) 'reverse-bounds)
      (mirimacs-check (= (forward-line 2) 0) 'forward)
      (mirimacs-check (equal (list (point) (line-number-at-pos) (line-end-position)) '(6 3 8))
                       'line-start)
      (mirimacs-check (= (forward-line 5) 3) 'last-line-without-newline)
      (mirimacs-check (= (forward-line -5) -2) 'negative-shortage)
      (mirimacs-check (equal "ä界Z\n\n" (delete-and-extract-region 1 6)) 'extract)
      (mirimacs-check (equal (list (marker-position left) (marker-position right) (point)
                                    (point-max) (line-end-position))
                              '(1 1 1 8 3)) 'relocated)
      (insert-before-markers "xy\n")
      (mirimacs-check (= 4 (marker-position left) (marker-position right) (point)) 'markers)
      (let ((indirect (make-indirect-buffer (current-buffer)
                                            (generate-new-buffer-name " *indirect*"))))
        (mirimacs-check (eq (buffer-base-buffer indirect) (current-buffer)) 'base)
        (with-current-buffer indirect (goto-char 4))
        (insert "!")
        (mirimacs-check (equal (with-current-buffer indirect (list (point) (buffer-string)))
                                '(4 "xy\n!東京\nlast")) 'indirect)
        (kill-buffer indirect))
      (save-excursion (goto-char 1) (insert "A"))
      (mirimacs-check (= 6 (point)) 'excursion)
      (let ((buffer-read-only t))
        (mirimacs-check (condition-case nil (progn (insert "bad") nil)
                           (buffer-read-only t)) 'read-only)
        (let ((inhibit-read-only t)) (insert "B")))
      (mirimacs-check (condition-case nil (progn (delete-region 0 1) nil)
                         (args-out-of-range t)) 'bad-region)
      (mirimacs-check (condition-case nil (progn (forward-char 100) nil)
                         (end-of-buffer (eobp))) 'boundary)
      (mirimacs-check (equal (buffer-string) "Axy\n!B東京\nlast") 'recovery)))
  (mirimacs-check (eq home (current-buffer)) 'current-restored))

(with-temp-buffer
  ;; Delete complete lines on both sides of the gap, then type there.
  (insert "α\nβ\nδ\n界\nz")
  (goto-char 5)
  (insert "😀\n")
  (delete-region 3 9)
  (insert "x\n")
  (mirimacs-check
   (and (equal (buffer-string) "α\nx\n界\nz")
        (= 3 (line-number-at-pos)) (= 6 (line-end-position))
        (= 10 (position-bytes 7)) (= 7 (byte-to-position 10)))
   'delete-across-lines))

(with-temp-buffer
  ;; The characters fit at point, but their bytes require more space.
  ;; Keep a suffix after the gap and check another insertion after growth.
  (insert "αω")
  (goto-char 2)
  (insert "x")
  (let* ((piece (make-string (gap-size) ?界))
         (prefix (concat "αx" piece "λ\n"))
         (end (copy-marker (point) t)))
    (insert piece "λ\n💻")
    (mirimacs-check
     (and (equal (buffer-string) (concat prefix "💻ω"))
          (= end (point)) (= (line-number-at-pos) 2)
          (= (line-beginning-position) (1+ (length prefix)))
          (= (position-bytes (line-beginning-position)) (1+ (string-bytes prefix))))
     'multibyte-insertion-before-suffix)))

(with-temp-buffer
  (insert "0123456789")
  (buffer-enable-undo)
  (set-buffer-modified-p nil)
  (goto-char 3)
  (let ((left (copy-marker 4)) (right (copy-marker 6 t)))
    (delete-region 3 8)
    (undo-boundary)
    (insert "♥")
    (let ((rest (primitive-undo 1 buffer-undo-list)))
      (mirimacs-check (equal (buffer-string) "01789") 'undo-insertion)
      (primitive-undo 1 rest)
      (mirimacs-check (equal (list (buffer-string) (marker-position left)
                                    (marker-position right) (buffer-modified-p))
                              '("0123456789" 4 6 nil)) 'undo-deletion))))

(with-temp-buffer
  (insert "abcd")
  (buffer-enable-undo)
  (undo-boundary)
  (goto-char 2)
  (let* (changes
         (after-change-functions (list (lambda (a b old) (push (list a b old) changes)))))
    (insert "λ")
    (insert "😀")
    (mirimacs-check (and (equal changes '((3 4 0) (2 3 0)))
                         (equal (car buffer-undo-list) '(2 . 4))) 'adjacent-insertions))
  (undo-boundary)
  (insert ".")
  (let ((rest (primitive-undo 1 buffer-undo-list)))
    (mirimacs-check (equal (buffer-string) "aλ😀bcd") 'separate-insertion)
    (primitive-undo 1 rest)
    (mirimacs-check (and (equal (buffer-string) "abcd") (eobp)) 'undo-boundary-point)))

(with-temp-buffer
  (let ((seen nil))
    (let ((before-change-functions (list (lambda (a b) (setq seen (list a b)))))
          (after-change-functions (list (lambda (a b old) (setq seen (list seen a b old))))))
      (insert "hello")
      (mirimacs-check (equal seen '((1 1) 1 6 0)) 'insert-hooks)
      (delete-backward-char 2)
      (mirimacs-check (equal seen '((4 6) 4 4 2)) 'delete-hooks))))

(with-temp-buffer
  (insert "abcd")
  (let* ((owner (current-buffer)) changes
         (before-change-functions nil)
         (after-change-functions
          (list (lambda (beg end old)
                  (push (list (eq owner (current-buffer)) beg end old) changes)))))
    (mirimacs-check (eq (combine-after-change-calls 'done) 'done) 'combine-no-change)
    (with-temp-buffer
      (let ((here (current-buffer)))
        (catch 'done
          (combine-after-change-calls
            (with-current-buffer owner
              (goto-char 4)
              (combine-after-change-calls (insert "λ"))
              (delete-region 2 3)
              (mirimacs-check (null changes) 'deferred-hooks)
              (throw 'done nil))))
        (mirimacs-check (eq here (current-buffer)) 'restored-current-buffer)))
    (mirimacs-check (and (equal (buffer-string) "acλd") (equal changes '((t 2 4 2))))
                    'combined-change-on-unwind)
    (setq changes nil)
    (let ((before-change-functions '(ignore)))
      (combine-after-change-calls
        (goto-char 1)
        (insert "a")
        (insert "b")
        (mirimacs-check (equal changes '((t 2 3 0) (t 1 2 0))) 'immediate-hooks)))))

;; Adding an overlay ends the batch.  The pending insertion must not
;; report the old end of the buffer after the deletion has shortened it.
(with-temp-buffer
  (let* (bounds
         (before-change-functions nil)
         (after-change-functions
          (list (lambda (beg end _old)
                  (push (<= (point-min) beg end (point-max)) bounds)))))
    (combine-after-change-calls
      (insert "abcd")
      (make-overlay 1 4)
      (delete-region 1 4))
    (mirimacs-check (and (equal bounds '(t t)) (equal (buffer-string) "d"))
                    'combined-change-bounds)))

(with-temp-buffer
  (insert "x\n")
  (mirimacs-check (= (forward-line (1- most-negative-fixnum)) most-negative-fixnum)
                   'backward-bignum)
  (mirimacs-check (= (forward-line (+ 2 most-positive-fixnum)) (1+ most-positive-fixnum))
                   'forward-bignum))

;; Two separated changes leave the common text, its properties, and
;; the point and markers in it intact. Only new text takes source runs.
(with-temp-buffer
  (insert "[" (propertize "QQλ😀zz" 'copied t) "]")
  (narrow-to-region 2 8)
  (let ((source (current-buffer)))
    (with-temp-buffer
      (insert "a" (propertize "λ😀" 'keep t) "b")
      (goto-char 3)
      (buffer-enable-undo)
      (let ((inside (point-marker)) (span (make-overlay 2 4)) seen)
        (let ((before-change-functions (list (lambda (a b) (setq seen (list a b)))))
              (after-change-functions (list (lambda (a b n) (setq seen (list seen a b n))))))
          (mirimacs-check (replace-region-contents (point-max-marker) 1 source) 'replace-buffer))
        (mirimacs-check (and (equal (buffer-string) "QQλ😀zz")
                             (equal seen '((1 5) 1 7 4))
                             (= 4 (point) (marker-position inside))
                             (= 3 (overlay-start span)) (= 5 (overlay-end span))
                             (get-text-property 1 'copied) (get-text-property 6 'copied)
                             (get-text-property 3 'keep) (not (get-text-property 3 'copied)))
                         'replace-preserves-interior)
        (primitive-undo 1 buffer-undo-list)
        (mirimacs-check (and (equal (buffer-string) "aλ😀b") (get-text-property 2 'keep))
                         'undo-replacement)))
    (with-temp-buffer
      (insert "ab")
      (goto-char 2)
      (let ((before (point-marker)) (after (copy-marker 2 t)))
        (replace-region-contents 2 2 (vector source 4 6))
        (mirimacs-check (and (equal (buffer-string) "aλ😀b") (get-text-property 2 'copied)
                             (= (marker-position before) 2) (= (marker-position after) (point) 4))
                         'replace-insert)))))

(with-temp-buffer
  (insert "here is text")
  (let ((left (copy-marker 6 t)) (right (copy-marker 8)))
    (goto-char 6)
    (mirimacs-check (and (replace-region-contents 6 8 "was" 0)
                         (equal (buffer-string) "here was text")
                         (= 6 (marker-position left) (point)) (= 9 (marker-position right)))
                     'direct-replacement)
    (goto-char right)
    (mirimacs-check (and (replace-region-contents 6 9 "be" nil 0)
                         (= 8 (point) (marker-position right))
                         (not (replace-region-contents 6 8 "was" -1))
                         (equal (buffer-string) "here was text")
                         (replace-region-contents 1 (point-max) "there are words" nil 1)
                         (equal (buffer-string) "there are words"))
                     'replacement-deadline)))

(with-temp-buffer
  (insert "abc")
  (let ((tick (buffer-chars-modified-tick)))
    (mirimacs-check
     (and (replace-region-contents 1 4 (propertize "abc" 'ignore t))
          (not (get-text-property 1 'ignore))
          (condition-case nil (replace-region-contents 0 2 "") (args-out-of-range t))
          (condition-case nil (replace-region-contents 1 2 []) (args-out-of-range t))
          (condition-case nil (replace-region-contents 1 2 [bad 1 2]) (wrong-type-argument t))
          (condition-case nil (replace-region-contents 1 2 nil) (wrong-type-argument t))
          (condition-case nil (replace-region-contents 1 2 (current-buffer)) (error t))
          (condition-case nil (replace-region-contents 1 2 "x" nil t) (wrong-type-argument t))
          (condition-case nil (replace-region-contents 1 2 "x" 'bad-time) (error t))
          (condition-case nil (replace-region-contents 1 2 (lambda () (error "stop"))) (error t))
          (not (buffer-narrowed-p)) (eobp)
          (let ((buffer-read-only t))
            (condition-case nil (replace-region-contents 1 2 "x") (buffer-read-only t)))
          (= tick (buffer-chars-modified-tick))
          (replace-region-contents 2 3 (lambda () (upcase (buffer-string))))
          (equal (buffer-string) "aBc") (not (buffer-narrowed-p)))
     'replacement-recovery)))

(with-temp-buffer
  (insert "[" (propertize "A🙂b" 'face 'underline) "]")
  (goto-char 3)
  (insert "λ")
  (narrow-to-region 2 6)
  (let ((left (current-buffer))
        (start (point-min-marker))
        (end (point-max-marker)))
    (with-temp-buffer
      (insert "aΛ🙂c")
      (let ((case-fold-search t))
        (mirimacs-check
         (and (= -4 (compare-buffer-substrings left nil nil nil nil nil))
              (= 4 (compare-buffer-substrings nil nil nil (buffer-name left) end start))
              (condition-case err (compare-buffer-substrings left 1 nil nil nil nil)
                (args-out-of-range (equal err '(args-out-of-range 1 nil))))
              (= (point) 5))
         'compare-substrings))
      (let ((case-fold-search nil))
        (mirimacs-check (= -1 (compare-buffer-substrings left nil nil nil nil nil))
                         'compare-case-sensitive)))))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 228))
  (let ((raw (current-buffer)))
    (with-temp-buffer
      (insert "ä")
      (mirimacs-check (= 1 (compare-buffer-substrings raw nil nil nil nil nil))
                       'compare-raw-byte))))

(defvar mirimacs-local 'global)
(with-temp-buffer
  (let ((a (current-buffer))
        (fresh (make-symbol "mirimacs-automatic")))
    (mirimacs-check (assq 'buffer-undo-list (buffer-local-variables)) 'undo-local)
    (setq default-directory "/example/")
    (make-local-variable 'mirimacs-local)
    (setq mirimacs-local 'local)
    (let ((mirimacs-local 'temporary))
      (mirimacs-check (eq (buffer-local-toplevel-value 'mirimacs-local) 'local)
                       'local-toplevel)
      (with-temp-buffer
        (mirimacs-check (equal (list mirimacs-local default-directory
                                     (buffer-local-value 'mirimacs-local a))
                               '(global "/example/" temporary)) 'other-buffer)))
    (mirimacs-check (eq mirimacs-local 'local) 'local-unwind)
    (kill-local-variable 'mirimacs-local)
    (mirimacs-check (eq mirimacs-local 'global) 'local-killed)
    (make-variable-buffer-local fresh)
    (mirimacs-check (and (not (special-variable-p fresh))
                          (not (local-variable-p fresh))
                          (local-variable-if-set-p fresh)
                          (default-boundp fresh)
                          (not (default-value fresh))) 'automatic)
    (makunbound fresh)
    (mirimacs-check (and (local-variable-p fresh)
                          (not (buffer-local-boundp fresh (current-buffer)))
                          (default-boundp fresh)) 'automatic-void)))

;; The innermost default is visible in all three buffers, but only
;; buffers which established a LET can write it without localizing.
(with-temp-buffer
  (let ((origin (current-buffer))
        (initial (default-value 'left-margin)))
    (let ((left-margin 20))
      (with-temp-buffer
        (let ((left-margin 30))
          (with-current-buffer origin
            (setq left-margin 40)
            (mirimacs-check (not (local-variable-p 'left-margin)) 'outer-owner))
          (with-temp-buffer
            (mirimacs-check
             (and (condition-case nil (progn (setq left-margin 'bad) nil)
                    (wrong-type-argument t))
                  (local-variable-p 'left-margin) (= left-margin 40))
             'rejected-local-write)
            (setq left-margin 50)
            (mirimacs-check (= (default-value 'left-margin) 40) 'shared-default))
          (mirimacs-check (= left-margin 40) 'inner-owner))
        (mirimacs-check (= left-margin 20) 'outer-default)))
    (mirimacs-check (equal left-margin initial) 'top-level-default)))

(with-temp-buffer
  (let ((alias (make-symbol "margin-alias"))
        (initial left-margin))
    (defvaralias alias (make-variable-buffer-local 'left-margin))
    (unwind-protect
        (progn
          (mirimacs-check
           (and (not (local-variable-p alias))
                (condition-case err (progn (set alias 2.5) nil)
                  (wrong-type-argument (equal (cdr err) '(integerp 2.5))))
                (local-variable-p alias) (equal left-margin initial))
           'failed-first-assignment)
          (set alias -1)
          (mirimacs-check
           (and (condition-case nil (let ((left-margin 'bad)) nil) (wrong-type-argument t))
                (condition-case nil (progn (makunbound 'left-margin) nil) (error t))
                (= left-margin -1))
           'local-value-retained))
      (makunbound alias))))

(with-temp-buffer
  (let ((bar 'vertical-scroll-bar) (left (make-symbol "left"))
        (choices (get 'vertical-scroll-bar 'choice)) (range (get 'fraction 'range))
        (target (current-buffer)))
    (unwind-protect
        (progn
          ;; GNU assumes its built-in properties are well formed.
          (when (eq system-type 'mirimacs)
            (let ((cycle (list 'left)))
              (setcdr cycle cycle)
              (put bar 'choice cycle)
              (put 'fraction 'range '(0 1))
              (mirimacs-check
               (and (condition-case nil (progn (set bar 'right) nil) (circular-list t))
                    (condition-case nil (progn (setq scroll-up-aggressively 0) nil) (error t)))
               'malformed-buffer-properties)))
          (put bar 'choice (list left 'other))
          (put 'fraction 'range '(-1 . 2))
          (with-temp-buffer
            (mirimacs-check
             (and (condition-case nil (progn (set-buffer-local-toplevel-value bar 'left target) nil)
                    (error t))
                  (not (local-variable-p bar)) (local-variable-p bar target)
                  (null (set-buffer-local-toplevel-value bar left target))
                  (eq (buffer-local-value bar target) left))
             'buffer-choice-identity))
          (mirimacs-check
           (and (= (setq scroll-up-aggressively -1) -1) (= (setq scroll-down-aggressively 2) 2)
                (condition-case nil (progn (setq scroll-up-aggressively 0.0e+NaN) nil) (error t))
                (= scroll-up-aggressively -1))
           'live-buffer-range))
      (put bar 'choice choices)
      (put 'fraction 'range range))))

;; SET must follow the requested name again after a watcher has run.
(dolist (setter '(set set-buffer-local-toplevel-value))
  (with-temp-buffer
    (let* ((alias (make-symbol "margin-alias"))
           (old left-margin)
           (watch (lambda (_name _new op _where)
                    (when (eq op 'set) (makunbound alias)))))
      (unwind-protect
          (progn
            (add-variable-watcher 'left-margin watch)
            (defvaralias alias 'left-margin)
            (funcall setter alias 'detached)
            (mirimacs-check
             (and (eq (symbol-value alias) 'detached) (equal left-margin old)
                  (eq (local-variable-p 'left-margin) (eq setter 'set-buffer-local-toplevel-value)))
             'detached-before-store))
        (remove-variable-watcher 'left-margin watch)
        (makunbound alias)))))

(with-temp-buffer
  (let* ((margin (default-value 'left-margin))
         (scroll (default-value 'scroll-down-aggressively))
         (events nil)
         (watch (lambda (name new op where)
                  (push (list op where new (symbol-value name)
                              (condition-case nil (setq scroll-down-aggressively 'bad)
                                (wrong-type-argument 'rejected))) events))))
    (unwind-protect
        (progn
          (setq left-margin 5)
          (add-variable-watcher 'left-margin watch)
          (set-default 'left-margin 'unchecked)
          (mirimacs-check
           (and (equal events '((set nil unchecked 5 rejected))) (= left-margin 5)
                (eq (default-value 'left-margin) 'unchecked)
                (local-variable-p 'scroll-down-aggressively)
                (equal scroll (default-value 'scroll-down-aggressively)))
           'default-watcher-context)
          (kill-local-variable 'left-margin)
          (setq left-margin 8)
          (kill-all-local-variables)
          (mirimacs-check (and (eq left-margin 'unchecked) (equal (mapcar #'car events) '(set set)))
                          'forwarded-reset))
      (remove-variable-watcher 'left-margin watch)
      (set-default 'left-margin margin)
      (set-default 'scroll-down-aggressively scroll))))

;; A watcher can redirect an aliased default write to another watched
;; variable. Its own SET notification depends on its localization history.
(with-temp-buffer
  (let* ((alias (make-symbol "alias")) (var (make-symbol "plain"))
         (margin (default-value 'left-margin))
         (events nil)
         (watch (lambda (name new op where)
                  (push (list op where new (symbol-value name)) events)
                  (when (eq name 'left-margin)
                    (makunbound alias)
                    (defvaralias alias var)))))
    (unwind-protect
        (progn
          (setq left-margin 5)
          (set var 7)
          (add-variable-watcher var watch)
          (add-variable-watcher 'left-margin watch)
          (defvaralias alias 'left-margin)
          (set-default alias 11)
          (mirimacs-check
           (and (equal events '((set nil 11 7) (set nil 11 5)))
                (= left-margin 5) (= (symbol-value var) 11))
           'redirected-default-watcher)
          (make-local-variable var)
          (kill-local-variable var)
          (setq events nil)
          (set-default alias 12)
          (mirimacs-check
           (and (equal events '((set nil 12 11))) (= (symbol-value var) 12)
                (not (local-variable-if-set-p var)))
           'formerly-local-default-watcher))
      (remove-variable-watcher 'left-margin watch)
      (remove-variable-watcher var watch)
      (makunbound alias)
      (set-default 'left-margin margin))))

(let ((format (default-value 'buffer-auto-save-file-format))
      (table (default-value 'buffer-display-table)))
  (unwind-protect
      (progn
        (setq-default buffer-auto-save-file-format nil buffer-display-table 'inherited)
        (with-temp-buffer
          (mirimacs-check
           (and (null (default-value 'buffer-auto-save-file-format))
                (eq buffer-auto-save-file-format t) (local-variable-p 'buffer-auto-save-file-format)
                (eq buffer-display-table 'inherited) (not (local-variable-p 'buffer-display-table)))
           'new-buffer-defaults)))
    (setq-default buffer-auto-save-file-format format buffer-display-table table)))

(with-temp-buffer
  (let ((alias (make-symbol "margin-alias")) (initial left-margin))
    (defvaralias alias 'left-margin)
    (unwind-protect
        (progn
          (let ((left-margin 3))
            (mirimacs-check
             (and (null (set-default-toplevel-value alias 4)) (= left-margin 4)
                  (= (default-toplevel-value alias) 4)
                  (equal (default-toplevel-value 'left-margin) initial))
             'alias-default-binding))
          (setq left-margin 5)
          (let ((left-margin 7))
            (mirimacs-check
             (and (null (set-buffer-local-toplevel-value alias 9)) (= left-margin 9)
                  (= (buffer-local-toplevel-value alias) 9)
                  (= (buffer-local-toplevel-value 'left-margin) 5))
             'alias-buffer-binding)))
      (makunbound alias)
      (set-default 'left-margin initial))))

;; Changing a shadowed default from a second buffer must reach the
;; enclosing LET and leave the top-level default intact on unwind.
(with-temp-buffer
  (let ((initial (default-value 'left-margin)))
    (unwind-protect
        (progn
          (set-default 'left-margin 1)
          (let ((left-margin 2))
            (with-temp-buffer
              (setq-local left-margin 3)
              (let ((left-margin 4))
                (set-default 'left-margin 5)
                (mirimacs-check
                 (and (= left-margin 4) (= (default-value 'left-margin) 5)
                      (= (default-toplevel-value 'left-margin) 1))
                 'shadowed-default))
              (mirimacs-check (= left-margin 3) 'restored-local))
            (mirimacs-check (= left-margin 5) 'updated-default))
          (mirimacs-check (= left-margin 1) 'restored-default))
      (set-default 'left-margin initial))))

(dolist (multi '(t nil))
  (with-temp-buffer
    (set-buffer-multibyte multi)
    ;; A one-byte span can cross the gap after a non-ASCII prefix.
    (insert (unibyte-string 255) "ac" (unibyte-string 128))
    (goto-char 3)
    (insert "b")
    (put-text-property 2 5 'face 'bold)
    (narrow-to-region 2 5)
    (buffer-enable-undo)
    (let ((all (buffer-string))
          (empty (buffer-substring 2 2))
          (plain (buffer-substring-no-properties 5 2))
          (deleted (delete-and-extract-region 2 5)))
      (dolist (s (list all empty plain deleted))
        (unless (eq multi (multibyte-string-p s))
          (error "ASCII extraction changed the buffer's string representation")))
      (unless (and (string= plain "abc") (string= all plain)
                   (equal-including-properties deleted all)
                   (eq (get-text-property 0 'face all) 'bold)
                   (not (text-properties-at 0 plain))
                   (eq (get-text-property 0 'face deleted) 'bold)
                   (= (aref (concat empty (unibyte-string 255)) 0)
                      (if multi #x3fffff 255)))
        (error "Buffer extraction lost properties or changed a raw byte"))
      (aset plain 1 ?x)
      (primitive-undo 1 buffer-undo-list)
      (unless (and (string= all "abc") (equal-including-properties all (buffer-string)))
        (error "Undo lost the text or properties of a copied region"))
      (buffer-disable-undo)
      (let ((again (delete-and-extract-region 2 5)))
        (unless (and (eq multi (multibyte-string-p again)) (equal-including-properties again all))
          (error "Extraction depended on recording undo"))))))

(with-temp-buffer
  (insert "ä" (propertize (unibyte-string 228) 'face 'bold) "λ" (unibyte-string 255))
  (goto-char 3)
  (insert "\n")
  (delete-char -1)
  (upcase-region 1 5)
  (unless (equal (string-to-list (buffer-string)) '(196 #x3fffe4 923 #x3fffff))
    (error "Uppercasing changed a raw byte"))
  (subst-char-in-region 1 5 #x3fffe4 #x3fffe5)
  (unless (= (char-after 2) #x3fffe5) (error "Raw byte substitution failed"))
  (replace-region-contents 1 5 (string 196 #x3fffe6 ?z #x3fffff))
  (unless (equal (string-to-list (buffer-string)) '(196 #x3fffe6 122 #x3fffff))
    (error "Raw byte replacement failed")))
(with-temp-buffer
  ;; The first property starts after the beginning of the buffer.
  (insert "ä" (propertize "λ" 'face 'a) (unibyte-string 255) "😀\nz")
  (goto-char 2)
  (set-buffer-modified-p nil)
  (let* ((position (copy-marker 4))
         (changes nil)
         (after-change-functions (list (lambda (&rest args) (push args changes))))
         (buffer-undo-list nil)
         (initial (buffer-string)))
    (unless (and (not (set-buffer-multibyte nil))
                 (equal (buffer-string) (unibyte-string 195 164 206 187 255 240 159 152 128 10 ?z))
                 (not (get-text-property 2 'face))
                 (eq (get-text-property 3 'face) 'a)
                 (eq (get-text-property 4 'face) 'a)
                 (= (point) 3) (= position 6)
                 (not changes) (not (buffer-modified-p)))
      (error "Switching to unibyte lost the text properties, point, marker or undo record"))
    (goto-char 4)
    (let ((split (copy-marker 7 t)))
      (primitive-undo 1 buffer-undo-list)
      (unless (and enable-multibyte-characters (not (buffer-modified-p))
                   (= (point) 3) (= position 4) (= split 5)
                   (equal-including-properties initial (buffer-string)))
        (error "Undoing a unibyte conversion lost point, markers or multibyte text")))))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 195 164 ?a))
  (let ((other (make-indirect-buffer (current-buffer) " mirimacs-byte-indirect")))
    (unwind-protect
        (progn
          (with-current-buffer other
            (goto-char 2)
            (unless (and (not enable-multibyte-characters)
                         (condition-case nil (progn (set-buffer-multibyte nil) nil) (error t)))
              (error "Indirect buffer accepted or failed to inherit representation")))
          (narrow-to-region 1 3)
          (unless (and (null (set-buffer-multibyte nil))
                       (condition-case nil (progn (set-buffer-multibyte t) nil) (error t)))
            (error "Conversion did not respect narrowing"))
          (widen)
          (set-buffer-multibyte t)
          (with-current-buffer other
            (unless (and enable-multibyte-characters (= (point) 2) (equal (buffer-string) "äa"))
              (error "Changing byte representation did not update indirect buffer"))))
      (kill-buffer other))))
(with-temp-buffer
  (unless (condition-case nil (progn (set 'enable-multibyte-characters nil) nil)
            (setting-constant t))
    (error "Direct variable write changed byte representation"))
  (set-buffer-multibyte nil)
  (insert (unibyte-string 195 164 255))
  (unless (and (eq 'to (set-buffer-multibyte 'to))
               (equal (buffer-string) (string #x3fffc3 #x3fffa4 #x3fffff)))
    (error "Flag to should preserve every original byte")))
(dolist (multi '(t nil))
  (with-temp-buffer
    (unless multi (set-buffer-multibyte nil))
    (insert (propertize (unibyte-string 255 155) 'face 'bold))
    (buffer-enable-undo)
    (let ((m (copy-marker 2)) (n (copy-marker 2 t)))
      (base64-encode-region 1 3)
      (unless (and (= 5 (marker-position m)) (= 5 (marker-position n)))
        (error "Encoding misplaced a marker"))
      (primitive-undo 1 buffer-undo-list)
      (unless (and (= 2 (marker-position m)) (= 2 (marker-position n))
                   (equal (string-to-list (buffer-string))
                          (if multi '(#x3fffff #x3fff9b) '(255 155)))
                   (eq 'bold (get-text-property 2 'face)))
        (error "Undo lost raw bytes, properties or markers")))
    (erase-buffer)
    (insert "ä" "\344" "λ" "\377")
    (let ((case-fold-search nil))
      (goto-char 1)
      (unless (and (= (search-forward (string #x3fffe4)) (if multi 3 2))
                   (= (re-search-forward (string #x3fffff)) 5))
        (error "Explicit raw character search failed")))))
(with-temp-buffer
  (insert "A" #x110000 #x1fffff #x200000 #x3fff7f #x3fff80 #x3fffff)
  (goto-char 4)
  (insert "?")
  (delete-char -1)
  (unless (and (equal (string-to-list (buffer-string))
                      '(65 #x110000 #x1fffff #x200000 #x3fff7f #x3fff80 #x3fffff))
               (equal (mapcar #'position-bytes '(1 2 3 4 5 6 7 8)) '(1 2 6 10 15 20 22 24))
               (equal (mapcar #'byte-to-position '(1 5 6 9 10 14 15 19 20 21 22 23 24 25))
                      '(1 2 3 3 4 4 5 5 6 6 7 7 8 nil))
               (= (char-before) #x1fffff) (= (char-after) #x200000))
    (error "Character positions through the gap are not byte-exact"))
  (let ((s (buffer-string)))
    (unless (and (condition-case nil (progn (insert-char #x400000) nil) (error t))
                 (equal s (buffer-string)))
      (error "Invalid character changed the buffer"))))
(with-temp-buffer
  (insert "A💻B")
  (goto-char 2)
  (dolist (fn '(base64-encode-region base64url-encode-region base64-decode-region))
    (unless (and (condition-case nil (progn (funcall fn 1 4) nil) (error t))
                 (equal (buffer-string) "A💻B") (= (point) 2))
      (error "Invalid data changed the buffer"))))
(with-temp-buffer
  (insert "XQ!Q==Y")
  (narrow-to-region 2 (1- (point-max)))
  (unless (and (= (base64-decode-region 2 7 nil t) 1) (equal (buffer-string) "A"))
    (error "Permissive base64 decoding failed in a narrowed buffer")))

(with-temp-buffer
  (insert "pre\nfirst\nsecond\nend")
  (narrow-to-region 6 13)
  (unless (and (equal (buffer-line-statistics) '(4 6 4.25))
               (= 2 (line-number-at-pos (copy-marker 11)))
               (= 3 (line-number-at-pos 11 t))
               (condition-case err (buffer-line-statistics t) (wrong-type-argument (eq (cadr err) 'stringp))))
    (error "Line counts, byte lengths or absolute bounds ignored narrowing")))
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 155 255 10 227))
  (unless (equal (buffer-line-statistics) '(2 2 1.5))
    (error "Counted storage instead of the original unibyte line lengths")))

(with-temp-buffer
  (insert "a" (unibyte-string 255) "λ\n" (string #x19008e) "z")
  (narrow-to-region 2 6)
  (goto-char 3)
  (let ((marker (copy-marker 5)))
    (unless (and (condition-case nil (transpose-regions 2 4 3 6) (error t))
                 (condition-case nil (transpose-regions 1 2 3 6) (args-out-of-range t))
                 (not (transpose-regions 2 2 2 6))
                 (equal (buffer-string) (string #x3fffff ?λ ?\n #x19008e))
                 (null (transpose-regions 2 3 4 6 t))
                 (= marker 5) (= (point) 3)
                 (equal (buffer-string) (string ?\n #x19008e ?λ #x3fffff)))
      (error "Transposition ignored narrowing, leave-markers or raw characters"))))
(with-temp-buffer
  (insert "ab--cdef")
  (goto-char 1)
  (set-mark 3)
  (let ((mark-ring (list (copy-marker 5) (copy-marker 7) (copy-marker 9)))
        (current-prefix-arg -2))
    (call-interactively 'transpose-regions)
    (unless (equal (buffer-string) "ef--cdab")
      (error "Interactive transposition ignored the prefix or mark ring"))))

;; The text store and its markers move, including a saved excursion.
;; Ordinary buffer locals and the selected buffer's identity stay put.
(with-temp-buffer
  (insert (propertize "αβγ!" 'face 'bold))
  (set-mark 2)
  (goto-char 3)
  (narrow-to-region 2 5)
  (setq bidi-paragraph-direction 'right-to-left)
  (let ((source (current-buffer)) (mark (mark-marker)) (pos (copy-marker 3 t))
        (tick (buffer-modified-tick)) (chars (buffer-chars-modified-tick)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (unibyte-string 255))
      (set-buffer-modified-p nil)
      (let ((target (current-buffer)) (undo (list nil 2)))
        (with-current-buffer source
          (let ((buffer-read-only t) (buffer-undo-list undo)
                (before-change-functions '(error)) (after-change-functions '(error)))
            (save-restriction
              (widen)
              (save-excursion
                (goto-char 1)
                (mirimacs-check
                 (and (null (buffer-swap-text target))
                      (eq source (current-buffer)) buffer-read-only (eq buffer-undo-list t)
                      (not enable-multibyte-characters) (equal (buffer-string) (unibyte-string 255))
                      (buffer-modified-p) (not mark-active) (not (mark t)))
                 'swap-unibyte)))
            (mirimacs-check
             (and (eq target (current-buffer)) (not buffer-read-only)
                  enable-multibyte-characters (eq buffer-undo-list undo)
                  (equal (buffer-string) "βγ!") (eq (get-text-property 2 'face) 'bold)
                  (eq bidi-paragraph-direction 'right-to-left)
                  (= (point-min) 2) (= (point) 3) mark-active (eq (mark-marker) mark)
                  (eq (marker-buffer mark) target) (= (mark t) 2) (eq (marker-buffer pos) target)
                  (= (buffer-modified-tick) (1+ tick))
                  (= (buffer-chars-modified-tick) (1+ chars)))
             'swap-saved-positions)))
        (insert "!")
        (mirimacs-check (and (= pos 4) (= (point) 4) (equal (buffer-string) "β!γ!"))
                        'swap-edit)))))

(with-temp-buffer
  (insert "a")
  (let* ((base (current-buffer))
         (view (make-indirect-buffer base (generate-new-buffer-name " *swap-indirect*"))))
    (unwind-protect
        (with-temp-buffer
          (insert "b")
          (let ((other (current-buffer)) (tick (buffer-modified-tick)))
            (mirimacs-check
             (and (condition-case err (buffer-swap-text (buffer-name base))
                    (wrong-type-argument (eq (cadr err) 'bufferp)))
                  (condition-case nil (buffer-swap-text view) (error t))
                  (condition-case nil (buffer-swap-text base) (error t))
                  (with-current-buffer base (condition-case nil (buffer-swap-text other) (error t)))
                  (with-current-buffer view (condition-case nil (buffer-swap-text other) (error t)))
                  (kill-buffer view)
                  (condition-case nil (buffer-swap-text view) (error t))
                  (= tick (buffer-modified-tick)) (equal (buffer-string) "b")
                  (null (buffer-swap-text base)) (equal (buffer-string) "a")
                  (with-current-buffer base (equal (buffer-string) "b")))
             'swap-recovery)))
      (when (buffer-live-p view) (kill-buffer view)))))

(with-temp-buffer
  (insert "original")
  (let ((survivor (current-buffer)) (m (point-marker)) seen)
    (with-temp-buffer
      (insert "replacement")
      (let ((dying (current-buffer)))
        (make-pipe-process :name "swap-event" :noquery t :buffer dying
                           :sentinel (lambda (_process _event)
                                       (with-current-buffer survivor
                                         (buffer-swap-text dying)
                                         (setq seen t))))
        (kill-buffer dying)))
    (mirimacs-check (and seen (equal (buffer-string) "replacement") (not (marker-buffer m)))
                    'swap-in-sentinel)))

t
