(load "/miricl-asdf.wasm")

(defvar *js-compiles* 0)
(defvar *js-loads* 0)

(js:define-import preparing ("miriclCommand" "started") () :promise)

(defun interrupt-install ()
  (let ((worker (miricl-threads:make-thread
                  (lambda ()
                    (catch 'stop (miricl-asdf:prepare-deps "js-study") :unexpected)))))
    (js:await (preparing))
    (miricl-threads:interrupt-thread worker (lambda () (throw 'stop :detached)))
    (assert (eq :detached (miricl-threads:join-thread worker))))
  (values))

(defun discover-study ()
  (miricl-asdf:prepare-deps "js-study")
  (assert (member :js-fixture-enabled *features*))
  (values))

(defun check-no-app-load ()
  (assert (null (js:modules :system "js-study")))
  (assert (zerop *js-compiles*))
  (assert (zerop *js-loads*)))

(defun load-study ()
  (asdf:load-system "js-study")
  (assert (null js:*default-system*))
  (assert (= 1 (js:from-js (js:module-export "./widget.mjs" "revision" :system "js-study"))))
  (assert (plusp *js-compiles*))
  (assert (plusp *js-loads*))
  (values))

(defun check-up-to-date ()
  (asdf:operate 'asdf:load-source-op "js-study")
  (let ((loads *js-loads*) (compiles *js-compiles*))
    (load-study)
    (asdf:operate 'asdf:load-source-op "js-study")
    (assert (= loads *js-loads*))
    (assert (= compiles *js-compiles*))))

(defun check-dependency-change ()
  (let ((loads *js-loads*))
    (asdf:operate 'asdf:load-source-op "js-study")
    (assert (< loads *js-loads*)))
  (let ((compiles *js-compiles*))
    (load-study)
    (assert (< compiles *js-compiles*))))
