(defpackage #:soundness-keyword-observations (:use #:cl))
(in-package #:soundness-keyword-observations)

(defun early-worker ()
  (miricl-compiler::compile-native
   '(lambda (tag &optional (x (throw tag 37)) &key (later nil lp) (third nil tp))
      (declare (optimize (debug 0)))
      (list x later lp third tp))))

(defun catch-early-exit (worker tag)
  (catch tag (funcall worker tag)))

(defun live-worker ()
  (miricl-compiler::compile-native
   '(lambda (hook &key (first (funcall hook)) (later nil lp) &allow-other-keys)
      (declare (optimize (debug 0)))
      (list first later lp))))

(defun later-index (pool) (position :later pool))

(js:define-import change-key ("soundness-live-key" "change") () :void)
(defun change-key-default () (change-key) 11)
