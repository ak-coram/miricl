;;;; Exercise the editor's frame commands without a transport or an editor.
(let ((command (miricl-compiler::compiler-primitive 10 1 "%%DEBUGGER")))
  (flet ((denied (frame)
           (and (not (funcall command 33 frame))
                (handler-case (funcall command 34 frame) (control-error () t))
                (handler-case (funcall command 35 frame nil) (control-error () t)))))
    (let ((worker (miricl-compiler:compile-hir
                   '(lambda () (declare (optimize (debug 3))) :ordinary))))
      (dolist (results '(nil (nil) (1 nil 3 4 5)))
        (let* ((saved nil)
               (miricl-debugger:*step-hook*
                 (lambda (frame)
                   (setq saved frame)
                   (assert (funcall command 33 frame))
                   (assert (denied (copy-seq frame)))
                   (when (miricl-threads::%thread 14)
                     (assert (miricl-threads:join-thread
                              (miricl-threads:make-thread (lambda () (denied frame))))))
                   ;; Neither an edited display depth nor a copied snapshot
                   ;; may give another call the right to receive a transfer.
                   (let ((depth (svref frame 5)) (scope (svref frame 6)))
                     (setf (svref frame 5) 0 (svref frame 6) (copy-seq scope))
                     (assert (eq frame (funcall command 32 depth)))
                     (assert (denied frame))
                     (setf (svref frame 6) scope))
                   (let ((cycle (list :cycle)))
                     (setf (cdr cycle) cycle)
                     (dolist (bad (list cycle '(1 . 2)))
                       (assert (handler-case (funcall command 35 frame bad)
                                 (type-error () t)))))
                   (assert (handler-case (funcall command 35 frame) (program-error () t)))
                   (assert (handler-case (funcall command 34 frame nil) (program-error () t)))
                   (assert (eql 42 (miricl-debugger:eval-in-frame '(+ 40 2) frame)))
                   (funcall command 35 frame results))))
          (assert (equal (multiple-value-list (funcall worker)) results))
          (assert (and saved (denied saved))))))
    ;; Leaving the DEBUG 3 region must invalidate its lexical snapshot.
    (let* ((sampled nil)
           (worker (miricl-compiler:compile-hir
                    '(lambda (observe)
                       (declare (optimize (debug 1)))
                       (locally (declare (optimize (debug 3))) (identity observe))
                       (funcall observe))))
           (miricl-debugger:*step-hook* (lambda (frame) (setq sampled frame))))
      (assert (funcall worker (lambda () (and sampled (denied sampled))))))
    ;; CATCH tags are ordinary objects. Only the list spine is copied,
    ;; and a depth is meaningful only in the thread that owns the catch.
    (let* ((tag (list :tag)) (depth nil)
           (worker (miricl-compiler:compile-hir
                    '(lambda (tag observe)
                       (declare (optimize (debug 3)))
                       (catch tag (funcall observe) (throw tag (values tag :second))))
                    :name 'catch-frame)))
      (assert (handler-case (funcall command 36) (program-error () t)))
      (assert (handler-case (funcall command 36 0 nil) (program-error () t)))
      (dolist (bad '(-1 :bad))
        (assert (handler-case (funcall command 36 bad) (type-error () t))))
      (flet ((inspect-tags ()
               (let ((frame (find 'catch-frame (miricl-debugger:frames)
                                  :key #'miricl-debugger:frame-name)))
                 (setq depth (svref frame 5)))
               (let ((cell (member tag (funcall command 36 depth))))
                 (assert cell)
                 (setf (car cell) :edited))
               (when (miricl-threads::%thread 14)
                 (assert (miricl-threads:join-thread
                          (miricl-threads:make-thread
                           (lambda () (not (member tag (funcall command 36 depth))))))))
               (assert (member tag (funcall command 36 depth)))))
        (multiple-value-bind (first second) (funcall worker tag #'inspect-tags)
          (assert (and (eq tag first) (eq second :second)))))
      (assert (and depth (not (member tag (funcall command 36 depth))))))
    ;; Retry the same closure with every supplied slot, including repeated
    ;; keywords. Each retry retires the previous activation and reuses its row.
    (let* ((name (gensym "RETRY-"))
           (worker (miricl-compiler:compile-hir
                    '(lambda (&rest args &key key)
                       (declare (optimize (debug 3)))
                       (values key args))
                    :name name))
           (object (list :object)) (old nil) (count 0)
           (miricl-debugger:*step-hook*
             (lambda (frame)
               (when (and (eq name (miricl-debugger:frame-name frame)) (not (eq frame old)))
                 (when old
                   (assert (denied old))
                   (assert (= (svref frame 5) (svref old 5))))
                 (setq old frame)
                 (when (< (incf count) 3)
                   (setf (svref frame 7) nil (svref frame 8) #'identity)
                   (funcall command 34 frame))))))
      (unwind-protect
           (progn
             (setf (fdefinition name) (lambda (&rest args) (declare (ignore args)) :wrong))
             (multiple-value-bind (key args) (funcall worker :key object :key :last)
               (assert (and (= count 3) (eq key object) (equal args (list :key object :key :last))))))
        (fmakunbound name)))
    ;; A cleanup can mutate the supplied list or supersede the entire exit.
    (let* ((results (list :saved :tail)) (transfers 0)
           (worker (miricl-compiler:compile-hir
                    '(lambda (cleanup)
                       (declare (optimize (debug 3)))
                       (unwind-protect (identity :body) (funcall cleanup)))
                    :name 'protect-frame))
           (miricl-debugger:*step-hook*
             (lambda (frame)
               (when (equal (miricl-debugger:frame-form frame) '(identity :body))
                 (incf transfers)
                 (funcall command 35 (find 'protect-frame (miricl-debugger:frames)
                                           :key #'miricl-debugger:frame-name)
                          results)))))
      (assert (equal (multiple-value-list (funcall worker (lambda () (setf (second results) :changed))))
                     '(:saved :tail)))
      (assert (eq (second results) :changed))
      (assert (eq (catch 'outer (funcall worker (lambda () (throw 'outer :override)))) :override))
      (assert (= transfers 2)))
    (assert (null (miricl-debugger:frames)))
    :frames-ok))
