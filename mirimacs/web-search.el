;;; GNU Isearch over the active Chromium document.  -*- lexical-binding: t; -*-

(defvar-local mirimacs-web--match nil)

(defun mirimacs-web--find (text backward exact)
  ;; Wait for this request's final count.  Intermediate findupdate events
  ;; can describe a different query or only some of the document's frames.
  (when mirimacs-web--view
    (let* ((result (js-await (js-invoke mirimacs-web--view "find" text backward exact)))
           (count (js-get result "numberOfMatches"))
           (index (js-get result "activeMatchOrdinal")))
      (unless (js-get result "canceled")
        (setq isearch-message-suffix-add (format " [%d/%d]" index count))
        (when (> count 0)
          (setq mirimacs-web--match (list text backward exact index count)))))))

(defun mirimacs-web--search (text _bound _noerror)
  (cond
   ((or isearch-regexp isearch-regexp-function)
    (signal 'search-failed (list text "Chromium supports literal search only")))
   ((string-empty-p text) nil)
   (t
    (let* ((previous mirimacs-web--match)
           (found (mirimacs-web--find text (not isearch-forward) (not case-fold-search))))
      (when found
        (when (and (equal (car previous) text)
                   (eq (nth 2 previous) (nth 2 found))
                   (if isearch-forward (<= (nth 3 found) (nth 3 previous))
                     (>= (nth 3 found) (nth 3 previous))))
          (setq isearch-wrapped t))
        ;; A live document has no Emacs character offsets.  Use the two
        ;; edges of the backing buffer as the endpoints of a nonempty
        ;; match so GNU Isearch can reverse and repeat normally.
        (set-match-data (list (point-min) (point-max)))
        (if isearch-forward (point-max) (point-min)))))))

(defun mirimacs-web--save-search ()
  ;; GNU Isearch pops these states on DEL and when C-g removes failed
  ;; input.  Repeating a query advances Chromium, so restore its ordinal
  ;; as well.  Stop following old offsets if the document has changed.
  (let ((saved mirimacs-web--match))
    (lambda (_state)
      (cond
       ((null saved)
        (when mirimacs-web--view (js-invoke mirimacs-web--view "stopFinding" "clear"))
        (setq mirimacs-web--match nil isearch-message-suffix-add nil))
       (isearch-success
        (let* ((text (car saved)) (exact (nth 2 saved))
               (current (mirimacs-web--find text (nth 1 saved) exact))
               (steps (and current (- (nth 3 saved) (nth 3 current)))))
          (while (and current (= (nth 4 current) (nth 4 saved)) (/= steps 0))
            (setq current (mirimacs-web--find text (< steps 0) exact)
                  steps (if (< steps 0) (1+ steps) (1- steps))))))))))

(defun mirimacs-web--begin-search ()
  (setq mirimacs-web--match nil)
  (when mirimacs-web--view (js-invoke mirimacs-web--view "beginFind")))

(defun mirimacs-web--end-search ()
  (when mirimacs-web--view
    (js-invoke mirimacs-web--view "stopFinding"
               (if (or isearch-mode-end-hook-quit (not mirimacs-web--match)) "clear" "keep")))
  (setq mirimacs-web--match nil isearch-message-suffix-add nil))

(defun mirimacs-web--isearch-setup ()
  ;; Chromium draws the active and secondary matches.  Leave the command
  ;; map, history, case folding, input methods and state stack to Emacs.
  (setq-local isearch-search-fun-function (lambda () #'mirimacs-web--search)
              isearch-push-state-function #'mirimacs-web--save-search
              search-highlight nil
              isearch-lazy-highlight nil
              isearch-message-suffix-add nil
              isearch-filter-predicate #'always)
  (add-hook 'isearch-mode-hook #'mirimacs-web--begin-search nil t)
  (add-hook 'isearch-mode-end-hook #'mirimacs-web--end-search nil t))
