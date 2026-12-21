(in-package #:slynk)

;; Slynk reinitializes this parameter whenever the module is loaded.
(setq *slynk-pprint-bindings*
      (substitute '(*print-circle* . t) '*print-circle* *slynk-pprint-bindings* :key #'car))

(defvar *bundle-initialized* nil)
(unless *bundle-initialized*
  (setq *global-debugger* nil
        *globally-redirect-io* nil
        *enable-event-history* nil
        *macroexpand-printer-bindings*
        (substitute '(*print-circle* . t) '*print-circle* *macroexpand-printer-bindings* :key #'car)
        *use-dedicated-output-stream* nil
        *module-loading-method* :miricl
        *bundled-modules*
        '("SLYNK/COMPLETION" "SLYNK/MREPL" "SLYNK/ARGLISTS" "SLYNK/FANCY-INSPECTOR"
          "SLYNK/PACKAGE-FU" "SLYNK/TRACE-DIALOG" "SLYNK/STICKERS" "SLYNK/INDENTATION"))
  (unless (subsetp *bundled-modules* *modules* :test #'string=)
    (error "Missing Slynk modules ~S." (set-difference *bundled-modules* *modules* :test #'string=)))
  (defmethod require-module ((method (eql :miricl)) module)
    (or (find module *bundled-modules* :test #'string-equal)
        (error "No bundled Slynk module ~S." module)))
  (defmethod add-to-load-path ((method (eql :miricl)) path)
    ;; A client describes its own load path. The guest has no use for it.
    (declare (ignore path))
    nil)
  (init)
  (setf *bundle-initialized* t))
