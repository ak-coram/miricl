;;; Web pages as editor buffers.  -*- lexical-binding: t; -*-

(defvar mirimacs-web--host nil)
(defvar browse-url-browser-function)
(defvar browse-url-secondary-browser-function)

(defun mirimacs--web-connect (host)
  "Install HOST and the graphical defaults before running user actions."
  (setq mirimacs-web--host host)
  ;; Only the desktop can open real webviews.  In a browser tab, hand
  ;; normal links to the browser and keep the reader as the alternative.
  (let ((live (not (js-nullish-p (js-get host "open")))))
    (dolist (variable '(browse-url-browser-function browse-url-secondary-browser-function))
      (when (or (not (default-boundp variable))
                (eq (default-value variable) 'browse-url-default-browser))
        (set-default variable
                     (if (eq live (eq variable 'browse-url-browser-function))
                         'mirimacs-web-browse-url
                       'mirimacs-web-open-external)))))
  t)

(defvar-local mirimacs-web-url nil "URL of the last successfully loaded page.")
(defvar-local mirimacs-web-title nil "Title of the current page.")
(defvar-local mirimacs-web-load-state nil
  "Current navigation state, one of loading, ready, stopped, error or nil.")
(defvar-local mirimacs-web-capabilities nil "Web operations available in this buffer.")
(defvar-local mirimacs-web--view nil "This buffer's live desktop guest handle.")
(defvar mirimacs-web-after-navigation-hook nil
  "Hook run in a web buffer after committing a successful navigation.")

(defvar-local mirimacs-web--back nil)
(defvar-local mirimacs-web--forward nil)
(defvar-local mirimacs-web--request nil
  "URL and action of the in-progress request, retained for retries.")
(defvar-local mirimacs-web--cancel nil)

(defun mirimacs-web--check-url (url)
  ;; The host also parses and checks URLs before fetching or handing off.
  (let ((case-fold-search t))
    (unless (and (stringp url)
                 (string-match-p "\\`https?://[^/?#@]+\\(?:[/?#]\\|\\'\\)" url)
                 (not (string-match-p "[[:cntrl:] \\\\]" url)))
      (user-error "Expected an absolute HTTP or HTTPS URL")))
  (substring-no-properties url))

(defun mirimacs-web--location ()
  (or mirimacs-web-url (car mirimacs-web--request) (user-error "No web page here")))

(defun mirimacs-web-open-external (&optional url _new-window)
  "Open URL, defaulting to the current page, in the external browser."
  (interactive)
  (unless mirimacs-web--host (user-error "No graphical browser available"))
  (js-invoke mirimacs-web--host "external"
             (mirimacs-web--check-url (or url (car mirimacs-web--request)
                                          (mirimacs-web--location)))))

(put 'mirimacs-web-open-external 'browse-url-browser-kind 'external)

(defconst mirimacs-web--tags
  (mapcar (lambda (tag) (cons (symbol-name tag) tag))
          '(body p h1 h2 h3 h4 h5 h6 blockquote pre br ul ol li strong b em i code a)))

(defun mirimacs-web--document (tree)
  "Validate TREE and return a DOM for SHR.
The host sends [\"body\", false, ...children].  Children are text or
[tag, href, ...children], with an absolute HTTP(S) URL for an anchor
and false for every other tag.  Never intern strings from a page."
  (let ((array (js-global "Array"))
        (seen (js-new (js-global "Set")))
        (pending (list tree))
        ancestors children)
    (unless (and (js-invoke array "isArray" tree) (equal (js-get tree 0) "body"))
      (error "Missing web document body"))
    ;; Walk without recursive Lisp calls.  A cons marks the end of an
    ;; element.  Flatten repeated wrappers on each branch to bound SHR's
    ;; recursive descent by the tag vocabulary while retaining all text.
    (while pending
      (let ((node (pop pending)))
        (cond
         ((stringp node) (push (substring-no-properties node) children))
         ((consp node)
          (setq children (cons (cons (pop ancestors) (cons (car node) (nreverse children)))
                               (cdr node))))
         ((or (not (js-invoke array "isArray" node))
              (js-invoke seen "has" node))
          (error "Invalid or repeated web document node"))
         (t
          (js-invoke seen "add" node)
          (let* ((tag (cdr (assoc (js-get node 0) mirimacs-web--tags)))
                 (href (js-get node 1))
                 (attributes (and (eq tag 'a)
                                  (list (cons 'href (mirimacs-web--check-url href)))))
                 (index (js-get node "length")))
            (unless (and tag (or (eq tag 'a) (null href))
                         (or (not (eq tag 'body)) (null ancestors))
                         (or (not (eq tag 'br)) (= index 2)))
              (error "Unsupported web document tag or attributes"))
            (unless (memq tag ancestors)
              (push (cons attributes children) pending)
              (push tag ancestors)
              (setq children nil))
            (while (> index 2)
              (let ((child (js-get node (setq index (1- index)))))
                (when (js-nullish-p child) (error "Missing web document child"))
                (push child pending))))))))
    (car children)))

(defvar shr-use-fonts)
(defvar shr-use-colors)
(defvar shr-inhibit-images)
(defvar shr-external-rendering-functions)
(defvar shr-url-transformer)

(defun mirimacs-web--render (tree)
  ;; Finish rendering before replacing the previous page.  A failed or
  ;; cancelled load must leave its links, history and position usable.
  (with-temp-buffer
    (let ((shr-inhibit-images t)
          (shr-external-rendering-functions nil)
          (shr-url-transformer #'identity)
          (shr-use-fonts nil)
          (shr-use-colors nil))
      (shr-insert-document (mirimacs-web--document tree)))
    (goto-char (point-min))
    (unless (re-search-forward "[^ \t\r\n]" nil t)
      (error "No readable page content"))
    (buffer-string)))

(defun mirimacs-web--replace (text &optional position start)
  ;; Navigation history stores locations.  Don't also retain every
  ;; rendered document in the read-only buffer's undo list.
  (let ((inhibit-read-only t) (buffer-undo-list t))
    (widen)
    (erase-buffer)
    (insert text)
    (goto-char (min (or position 1) (point-max)))
    (let ((window (get-buffer-window (current-buffer))))
      (when window
        (set-window-point window (point))
        (when start (set-window-start window (min start (point-max)) t))))
    (set-buffer-modified-p nil)))

(defun mirimacs-web--fail (reason)
  (setq mirimacs-web-load-state 'error)
  (let ((text (format "Could not load %s\n%s\n\nUse M-x mirimacs-web-open-external or C-c C-r to retry."
                      (or (car mirimacs-web--request) mirimacs-web-url) reason)))
    (unless (or (and mirimacs-web-url (not (memq 'live mirimacs-web-capabilities)))
                buffer-file-name (buffer-modified-p))
      (mirimacs-web--replace text))
    (message "%s" text)))

(defun mirimacs-web--identify (address title)
  (setq mirimacs-web-url address
        mirimacs-web-title (if (and (stringp title) (> (length title) 0))
                               (replace-regexp-in-string "[[:cntrl:]]" " " title)
                             address))
  (rename-buffer
   (if (equal address mirimacs-web-title)
       (format "*web: %s*" address)
     (string-match "\\`[^:]+://[^/?#]+" address)
     (format "*web: %s — %s*" (match-string 0 address) mirimacs-web-title))
   t))

(defun mirimacs-web--ready ()
  (setq mirimacs-web--request nil mirimacs-web-load-state 'ready)
  (condition-case err
      (run-hooks 'mirimacs-web-after-navigation-hook)
    (error (message "%s" (error-message-string err)))))

(defun mirimacs-web--commit (url title tree action)
  (let* ((address (mirimacs-web--check-url url))
         (text (mirimacs-web--render tree))
         (window (get-buffer-window (current-buffer)))
         (previous (and mirimacs-web-url
                        (list mirimacs-web-url (point) (and window (window-start window)))))
         (destination
          (pcase action
            ('back (car mirimacs-web--back))
            ('forward (car mirimacs-web--forward))
            ('reload previous)
            ;; A bookmark supplies the desired point on the new page.
            ((pred integerp) (list address action)))))
    (mirimacs-web--replace text (cadr destination) (caddr destination))
    (pcase action
      ('back (push previous mirimacs-web--forward)
             (pop mirimacs-web--back))
      ('forward (push previous mirimacs-web--back)
                (pop mirimacs-web--forward))
      ('reload nil)
      (_ (when previous (push previous mirimacs-web--back))
         (setq mirimacs-web--forward nil)))
    (mirimacs-web--identify address title)
    (mirimacs-web--ready)))

(defun mirimacs-web--update-view (buffer view state url detail)
  "Apply one top-level navigation update from VIEW if BUFFER still owns it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq view mirimacs-web--view)
        (pcase state
          ("background" (mirimacs-web--open url 'background))
          ("loading"
           (setq mirimacs-web--request (list (mirimacs-web--check-url url))
                 mirimacs-web-load-state 'loading))
          ((or "commit" "ready")
           (let ((address (mirimacs-web--check-url url)))
             ;; Stop targeting the old document as soon as Chromium
             ;; replaces it, before the new page has finished loading.
             (when (equal state "commit") (mirimacs--end-page-sessions))
             ;; Chromium owns the back/forward stack. Keep visited addresses
             ;; for completion, including links followed inside the guest.
             (when (and mirimacs-web-url (not (equal address mirimacs-web-url)))
               (push (list mirimacs-web-url) mirimacs-web--back))
             (unless (or buffer-file-name (buffer-modified-p)
                         (equal address (buffer-string)))
               (mirimacs-web--replace address))
             (mirimacs-web--identify address detail)
             (when (equal state "ready") (mirimacs-web--ready))))
          ("error" (mirimacs-web--fail detail))
          ("exit"
           (setq mirimacs-web--view nil)
           (mirimacs--end-page-sessions)
           (mirimacs-web--fail detail))))))
  nil)

(defun mirimacs-web--create-view ()
  (let ((buffer (current-buffer)) view)
    (setq view
          (js-invoke mirimacs-web--host "open"
                     (js-callback (lambda (state url detail)
                                    (mirimacs-web--update-view buffer view state url detail))
                                  t))
          mirimacs-web--view view)
    (condition-case err
        (progn
          (mirimacs-web--input-setup)
          (mirimacs-web--isearch-setup)
          view)
      (error
       (setq mirimacs-web--view nil)
       (js-invoke view "close")
       (signal (car err) (cdr err))))))

(defun mirimacs-web-devtools ()
  "Open Chromium DevTools for the live page in this web buffer."
  (interactive)
  (unless (and mirimacs-web--view (js-invoke mirimacs-web--view "openDevTools"))
    (user-error "DevTools requires a loaded desktop web page")))

(defun mirimacs-web-start-server (server &optional port)
  "Start SERVER for this document and report its loopback port.
Choose nrepl for CIDER, slynk for SLY or swank for SLIME.  A local
client can evaluate code in the page.  With a numeric prefix use
that PORT.  With \\[universal-argument] prompt for it.  Otherwise choose
a free port or report the port of the running server."
  (interactive
   (list (completing-read "Page server: " '("nrepl" "slynk" "swank") nil t)
         (cond ((consp current-prefix-arg) (read-number "Loopback port: "))
               (current-prefix-arg (prefix-numeric-value current-prefix-arg)))))
  (unless (or (null port) (and (integerp port) (<= 1 port 65535)))
    (user-error "Expected a port from 1 to 65535, got %S" port))
  (unless (and mirimacs-web--view (eq mirimacs-web-load-state 'ready))
    (user-error "Open a live desktop web page and wait for it to load"))
  (let ((port (js-await (js-invoke mirimacs-web--view "startServer" server port))))
    (message "Page %s listening on 127.0.0.1:%d" server port)
    port))

(defun mirimacs-web-stop ()
  "Stop loading the requested page, keeping the previous page."
  (interactive)
  (when (eq mirimacs-web-load-state 'loading)
    (let ((cancel mirimacs-web--cancel))
      (setq mirimacs-web--cancel nil
            mirimacs-web-load-state 'stopped)
      (when cancel (js-call cancel))
      (when mirimacs-web--view (js-invoke mirimacs-web--view "stop"))
      (if mirimacs-web-url
          (setq mirimacs-web--request nil)
        (unless (or buffer-file-name (buffer-modified-p))
          (mirimacs-web--replace "Load stopped.  Press C-c C-r to retry."))))))

(defun mirimacs-web--dispose ()
  (if mirimacs-web--view
      (let ((view mirimacs-web--view))
        (setq mirimacs-web--view nil)
        (js-invoke view "close"))
    (mirimacs-web-stop)))

(defun mirimacs-web--finish (buffer request url title tree failure)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (eq request mirimacs-web--request)
                 (eq mirimacs-web-load-state 'loading))
        (setq mirimacs-web--cancel nil)
        (condition-case err
            (cond
             ((or buffer-file-name (buffer-modified-p))
              (setq mirimacs-web-load-state 'stopped)
              (message "Page load stopped to keep local edits"))
             ((and failure (not (js-nullish-p failure)))
              (mirimacs-web--fail failure))
             (t (mirimacs-web--commit url title tree (cdr request))))
          (error (mirimacs-web--fail (error-message-string err)))))))
  nil)

(defun mirimacs-web--visit (url &optional action)
  "Request URL for ACTION and keep cancellation private to this buffer."
  (mirimacs-web-stop)
  (when (or buffer-file-name (buffer-modified-p))
    (user-error "This buffer has local edits or visits a file"))
  (let ((buffer (current-buffer))
        (request (cons url action)))
    (setq mirimacs-web--request request
          mirimacs-web-load-state 'loading)
    (unless mirimacs-web-url
      (mirimacs-web--replace (format "Loading %s…" url)))
    (condition-case err
        (progn
          (if (memq 'live mirimacs-web-capabilities)
              (if (and (eq action 'reload) mirimacs-web--view)
                  (js-invoke mirimacs-web--view "reload")
                (js-invoke (or mirimacs-web--view (mirimacs-web--create-view))
                           "navigate" url))
            (setq mirimacs-web--cancel
                  (js-invoke
                   mirimacs-web--host "load" url
                   (js-callback
                    (lambda (final title tree failure)
                      (mirimacs-web--finish buffer request final title tree failure))
                    t))))
          t)
      (error (mirimacs-web--fail (error-message-string err)) nil))))

(defun mirimacs-web-back ()
  "Visit the previous page."
  (interactive)
  (if (memq 'live mirimacs-web-capabilities)
      (unless (and mirimacs-web--view (js-invoke mirimacs-web--view "back"))
        (user-error "No previous page"))
    (unless mirimacs-web--back (user-error "No previous page"))
    (mirimacs-web--visit (caar mirimacs-web--back) 'back)))

(defun mirimacs-web-forward ()
  "Visit the next page."
  (interactive)
  (if (memq 'live mirimacs-web-capabilities)
      (unless (and mirimacs-web--view (js-invoke mirimacs-web--view "forward"))
        (user-error "No next page"))
    (unless mirimacs-web--forward (user-error "No next page"))
    (mirimacs-web--visit (caar mirimacs-web--forward) 'forward)))

(defun mirimacs-web-reload (&optional _ignore-auto _noconfirm)
  "Reload the current page or retry a failed request."
  (interactive)
  (if mirimacs-web--request
      (mirimacs-web--visit (car mirimacs-web--request) (cdr mirimacs-web--request))
    (mirimacs-web--visit (mirimacs-web--location) 'reload)))

(defun mirimacs-web-history ()
  "Visit a URL from this buffer's history."
  (interactive)
  (let ((urls (mapcar #'car (append mirimacs-web--back mirimacs-web--forward))))
    (unless urls (user-error "No browsing history"))
    (mirimacs-web--visit (completing-read "Visit: " urls nil t nil nil (car urls)))))

(defun mirimacs-web-copy-url ()
  "Copy the current URL to the kill ring."
  (interactive)
  (kill-new (mirimacs-web--location)))

(defun mirimacs-web-clone ()
  "Display another copy of this page alongside this buffer."
  (interactive)
  (let ((display-buffer-overriding-action
         '(display-buffer-pop-up-window (inhibit-same-window . t))))
    (mirimacs-web-browse-url (mirimacs-web--location) t)))

(defun mirimacs-web-follow-new ()
  "Open the link at point in a fresh buffer."
  (interactive)
  (browse-url (or (get-text-property (point) 'shr-url)
                  (user-error "No link here")) t))

(defun mirimacs-web--bookmark-record ()
  "Record the committed address and point without storing page content."
  (unless mirimacs-web-url (user-error "No web page loaded"))
  (cons mirimacs-web-title
        (append (bookmark-make-record-default t t)
                (list (cons 'location mirimacs-web-url)
                      '(handler . mirimacs-web-bookmark-jump)))))

(defun mirimacs-web-bookmark-jump (bookmark)
  "Open BOOKMARK and restore point after successful navigation."
  (let ((position (bookmark-get-position bookmark)))
    (mirimacs-web--open (bookmark-prop-get bookmark 'location) nil
                        (and (integerp position) (> position 0) position))))

(put 'mirimacs-web-bookmark-jump 'bookmark-handler-type "Web")

(defvar-keymap mirimacs-web--navigation-map
  "C-b" #'mirimacs-web-back
  "C-f" #'mirimacs-web-forward
  "C-l" #'browse-url
  "C-r" #'mirimacs-web-reload
  "C-w" #'mirimacs-web-copy-url)

(defvar-keymap mirimacs-web-live-map
  :doc "Keys for a live desktop web page."
  "C-c" mirimacs-web--navigation-map)

(defvar-keymap mirimacs-web-mode-map
  :doc "Keys for the read-only web reader."
  "C-c" mirimacs-web--navigation-map
  "g" #'mirimacs-web-reload
  "&" #'mirimacs-web-open-external
  "TAB" #'shr-next-link
  "<backtab>" #'shr-previous-link
  "RET" #'shr-browse-url
  "M-RET" #'mirimacs-web-follow-new)

(define-derived-mode mirimacs-web-mode special-mode "Web"
  "Visit a web page using the desktop browser or the hosted text reader."
  (if (and mirimacs-web--host (not (js-nullish-p (js-get mirimacs-web--host "open"))))
      (progn
        (setq-local mirimacs-web-capabilities '(live external devtools find))
        (use-local-map mirimacs-web-live-map))
    (require 'shr)
    (setq-local mirimacs-web-capabilities '(reader external)))
  (setq-local bookmark-make-record-function #'mirimacs-web--bookmark-record
              revert-buffer-function #'mirimacs-web-reload)
  (add-hook 'kill-buffer-hook #'mirimacs-web--dispose nil t)
  (add-hook 'change-major-mode-hook #'mirimacs-web--dispose nil t))

(defun mirimacs-web--open (url new-window &optional position)
  (unless mirimacs-web--host (user-error "No graphical browser available"))
  (setq url (mirimacs-web--check-url url))
  (let ((buffer (if (and (not new-window) (derived-mode-p 'mirimacs-web-mode))
                    (current-buffer)
                  (generate-new-buffer "*web*"))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'mirimacs-web-mode) (mirimacs-web-mode)))
    (unless (eq new-window 'background) (pop-to-buffer buffer))
    (with-current-buffer buffer (mirimacs-web--visit url position))
    buffer))

(defun mirimacs-web-browse-url (url &optional new-window)
  "Visit URL in a web buffer and return that buffer.
With NEW-WINDOW always create a fresh buffer.  Otherwise reuse the
current web buffer if possible.  Obey `display-buffer-alist'."
  (interactive (progn (require 'browse-url) (browse-url-interactive-arg "URL: ")))
  (mirimacs-web--open url new-window))

(put 'mirimacs-web-browse-url 'browse-url-browser-kind 'internal)

(provide 'mirimacs-web)
