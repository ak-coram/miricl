;;; editor-inspector.el --- Drive the stock inspectors -*- lexical-binding: t; -*-

(defun miricl-inspector-buffer ()
  (get-buffer (if miricl-slime (slime-buffer-name :inspector)
                (sly-buffer-name :inspector :connection t))))

(defvar miricl-inspector-owner nil)

(defun miricl-inspector-render (command &rest snippets)
  (let* ((old (miricl-inspector-buffer))
         (tick (and old (buffer-chars-modified-tick old))))
    (funcall command)
    (miricl-wait
     (lambda ()
       (when-let* ((debugger (miricl-debugger))
                   ((not (eq debugger miricl-inspector-owner))))
         (error "Inspector raised %s" (with-current-buffer debugger
                                        (buffer-substring-no-properties 1 (min 900 (point-max))))))
       (when-let* ((buffer (miricl-inspector-buffer)))
         (and (or (not (eq buffer old)) (/= tick (buffer-chars-modified-tick buffer)))
              (> (buffer-size buffer) 0))))
     (format "inspector output containing %s" snippets))
    (switch-to-buffer (miricl-inspector-buffer))
    (let ((case-fold-search t))
      (dolist (part snippets)
        (unless (string-match-p (regexp-quote part) (buffer-string))
          (error "Missing %s from %s" part (buffer-substring-no-properties
                                           1 (min 1600 (point-max)))))))))

(defun miricl-sample (key)
  (format "(editor-inspection:sample :%s :%s)" (if miricl-slime "swank" "slynk") key))

(defun miricl-inspect-sample (key &rest snippets)
  (switch-to-buffer miricl-repl)
  (apply #'miricl-inspector-render
         (lambda () (if miricl-slime (slime-inspect (miricl-sample key))
                      (sly-inspect (miricl-sample key))))
         snippets))

(defun miricl-inspector-select (text)
  (goto-char (point-min))
  (let ((case-fold-search t))
    (unless (search-forward text nil t)
      (error "No inspector field %s in %s" text (buffer-string))))
  (backward-char))

(defun miricl-inspector-follow (text &rest snippets)
  (miricl-inspector-select text)
  (apply #'miricl-inspector-render
         (lambda () (if miricl-slime (slime-inspector-operate-on-point)
                      (push-button (point))))
         snippets))

(defun miricl-inspector-pretty-print (text)
  (miricl-inspector-select text)
  (let* ((name (if miricl-slime (slime-buffer-name :description)
                 (sly-buffer-name :description)))
         (old (get-buffer name))
         (tick (and old (buffer-chars-modified-tick old))))
    (save-window-excursion
      (if miricl-slime (call-interactively #'slime-inspector-pprint)
        (sly-button-pretty-print (button-at (point))))
      (miricl-wait
       (lambda ()
         (when-let* ((buffer (get-buffer name)))
           (and (or (not (eq buffer old)) (/= tick (buffer-chars-modified-tick buffer)))
                (with-current-buffer buffer (string-match-p text (buffer-string))))))
       "pretty-printed inspector part"))))

(defun miricl-inspector-title-id ()
  (let ((id (if miricl-slime (get-text-property 1 'slime-part-number)
              (car (button-get (button-at 1) 'part-args)))))
    (unless (integerp id) (error "No inspector title handle"))
    id))

(defun miricl-inspector-close ()
  (let ((old (current-buffer))
        (id (miricl-inspector-title-id)))
    (if miricl-slime (slime-inspector-quit) (sly-inspector-quit t))
    (miricl-wait (lambda () (not (buffer-live-p old))) "closed inspector buffer")
    (switch-to-buffer miricl-repl)
    ;; QUIT is asynchronous. Ask only for the presence flag while the
    ;; inspector can still hold an unreadable Lisp object.
    (miricl-wait
     (lambda ()
       (null (if miricl-slime
                 (slime-eval `(cl:nth-value 1 (swank:inspector-nth-part ,id)))
               (sly-eval `(cl:nth-value 1 (slynk:inspector-nth-part ,id))))))
     "released inspector title handle")))

(defun miricl-inspector-presentations ()
  ;; Reuse an unreadable object via the stock presentation or #v reader.
  ;; A textual copy of the value could never establish EQ identity.
  (let* ((form (miricl-sample "root"))
         (start (miricl-submit form)))
    (miricl-check-output start "FIXTURE")
    (with-current-buffer miricl-repl
      (goto-char start)
      (search-forward "FIXTURE")
      (let ((at (1- (point))))
        (goto-char (point-max))
        (insert "(when (eq " form " ")
        (if miricl-slime
            (slime-copy-presentation-at-point-to-repl at)
          (cl-destructuring-bind (entry value) (button-get (button-at at) 'part-args)
            (insert (format "#v%d:%d" entry value))))
        (miricl-check-output (miricl-submit ") :same-object)") ":SAME-OBJECT")))))

(defun miricl-inspector-javascript ()
  (miricl-inspect-sample "javascript" "JS Object" "\"cheeses\"" "Array(2)" "getter")
  ;; Replace the property and mutate the old child. Following the displayed
  ;; button must inspect the original live child, even if a copy looked alike.
  (let ((id (miricl-inspector-title-id)))
    (cl-assert
     (if miricl-slime
         (slime-eval `(editor-inspection:replace-cheeses (swank:inspector-nth-part ,id)))
       (sly-eval `(editor-inspection:replace-cheeses (slynk:inspector-nth-part ,id))))))
  (miricl-inspector-follow "Array(2)" "JS Array(2)" "changed-original"
                           (if miricl-slime "SWANK" "SLYNK"))
  (miricl-inspector-render (if miricl-slime #'slime-inspector-pop #'sly-inspector-pop)
                           "JS Object" "\"cheeses\"")
  (miricl-inspector-render (if miricl-slime #'slime-inspector-reinspect #'sly-inspector-reinspect)
                           "Array(1)")
  (miricl-inspector-follow "Array(1)" "Çuç di Mont")
  (miricl-inspector-follow "Çuç di Mont" "JS String" "Çuç di Mont")
  (miricl-inspect-sample "javascript-array" "JS Array(610)" "[--more--]")
  (miricl-inspector-render (if miricl-slime #'slime-inspector-fetch-all #'sly-inspector-fetch-all)
                           "[609]" "last-page")
  (miricl-inspector-follow "last-page" "JS String" "last-page")
  (miricl-inspector-close))

(defun miricl-check-inspector ()
  (miricl-check-output
   (miricl-submit (format "(editor-inspection:reset :%s)" (if miricl-slime "swank" "slynk")))
   ":SAMPLES-READY")
  (miricl-inspector-presentations)
  (save-window-excursion
    (when (if miricl-slime (slime-eval '(js:available-p)) (sly-eval '(js:available-p)))
      (miricl-inspector-javascript))
    (miricl-inspect-sample "root" "Class:" "MISSING" "#<unbound>" ":BEFORE-REFRESH")
    (miricl-inspector-follow "STANDARD-CLASS" "Direct Slots" "Effective Slots" "ITEM FIXTURE")
    (miricl-inspector-follow "ITEM FIXTURE" "generic function" "Specializers:" "Method function:")
    (miricl-inspector-follow "ITEM" "Method class:" "Methods:" "[remove method]")
    (miricl-inspector-render (if miricl-slime #'slime-inspector-pop #'sly-inspector-pop)
                             "Specializers:")
    (miricl-inspector-render (if miricl-slime #'slime-inspector-next #'sly-inspector-next)
                             "Methods:")
    (miricl-inspect-sample "root" "MISSING" "PAYLOAD")
    (miricl-check-output
     (miricl-submit (format "(setf (editor-inspection:marker %s) :after-refresh)"
                            (miricl-sample "root")))
     ":AFTER-REFRESH")
    (miricl-inspector-render (if miricl-slime #'slime-inspector-reinspect #'sly-inspector-reinspect)
                             ":AFTER-REFRESH")
    (miricl-inspector-follow "HASH-TABLE" ":VISIBLE-SEED" "[remove entry]")
    (miricl-inspector-pretty-print ":VISIBLE-SEED")
    (miricl-inspector-follow "[remove entry]" "Count: 0")
    (miricl-check-output
     (miricl-submit (format "(when (null (editor-inspection:item %s)) :removed)"
                            (miricl-sample "root")))
     ":REMOVED")
    (miricl-inspect-sample "array" "Total size: 610" "[--more--]")
    (miricl-inspector-render (if miricl-slime #'slime-inspector-fetch-all #'sly-inspector-fetch-all)
                             "609: :AFTER-PAGE")
    (miricl-inspect-sample "cycle" ":PREFIX" ":LOOP-START" ":TAIL")
    (miricl-inspect-sample "bad" "error printing object" ":STILL-VISIBLE")
    (miricl-inspect-sample "custom" "Specialized client inspector 1")
    (miricl-inspector-close))
  (switch-to-buffer miricl-repl)
  (miricl-check-output
   (miricl-submit (format "(when (= 1 (editor-inspection:touch %s)) :target-ok)"
                          (miricl-sample "custom")))
   ":TARGET-OK")
  (message "Inspector navigation, mutation, paging and presentations passed."))
