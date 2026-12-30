;;; Optional CUA bindings for the one-window editor.  -*- lexical-binding: t; -*-
(require 'cus-face)
(require 'faces)
(require 'delsel)
(require 'cua-base)
(mirimacs--load-selection)

;; The host delivers completed keys. Kill or copy the region immediately with
;; explicit shifted prefixes until the command loop supports timed replay.
(setq cua-prefix-override-inhibit-delay 0
      cua-delete-copy-to-register-0 nil)
(defun mirimacs--cua-prefixes ()
  (when cua-mode
    (define-key cua--region-keymap [(shift control x)] (lookup-key (current-global-map) [24]))
    (define-key cua--region-keymap [(shift control c)] (lookup-key (current-global-map) [3]))))
(add-hook 'cua-mode-hook #'mirimacs--cua-prefixes)
