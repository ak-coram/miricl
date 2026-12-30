;;; Build selection shared by miriel and mirimacs  -*- lexical-binding: t; -*-

(defmacro miriel-target-case (&rest clauses)
  "Select (TARGET FORMS...) at expansion, or dispatch on the cached host.
An optional final t clause is the fallback for an unmatched target or host."
  (let* ((target (miriel-build-target))
         (multi (or (eq target :all) (consp target)))
         (hosts (cond ((eq target :all) '(:browser :node :wasi))
                      (multi target) (t (list target))))
         seen selected fallback)
    (dolist (clause clauses)
      (unless (and (consp clause) (proper-list-p clause)
                   (memq (car clause) '(:browser :node :wasi :portable t))
                   (not (memq (car clause) seen)) (not fallback))
        (error "Invalid target clause"))
      (setq seen (cons (car clause) seen))
      (cond ((eq (car clause) t) (setq fallback clause))
            ((memq (car clause) hosts) (setq selected (cons clause selected)))))
    (cond (multi
           (cons 'cl-case (cons '(miriel-host-kind)
                                (nreverse (cons (or fallback '(t (error "Unsupported host")))
                                                selected)))))
          ((or selected fallback) (cons 'progn (cdr (or (car selected) fallback))))
          (t (error "No clause for --target %s" target)))))
