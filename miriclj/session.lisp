(in-package :miriclj)

(js:define-import publish-repl-value ("miriclj" "value") (:string) :void)
(js:define-import publish-repl-namespace ("miriclj" "namespace") (:string) :void)

(defun submit-repl-source (source mode file step)
  (declare (optimize (debug 3)))
  (unwind-protect
       (progn
         (when step (miricl-debugger:set-breakpoint 'submission))
         (restart-case
             (publish-repl-value (pr-value (eval-source source :mode mode :file file)))
           (abort () :report "Return to the Clojure REPL." nil)))
    (when step (miricl-debugger:remove-breakpoint 'submission))
    (publish-repl-namespace *current-namespace*))
  (values))
