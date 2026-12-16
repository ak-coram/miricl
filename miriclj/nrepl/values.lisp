;;;; Only guest hook arguments and results cross this boundary. Never ask
;;;; the Clojure reader to evaluate text supplied as an option or Var name.
(in-package #:miriclj.nrepl)

(defun option-value (value)
  (cond ((hash-table-p value)
         (let ((map (miriclj::make-data :map nil)))
           (maphash (lambda (k v)
                      (setf map (miriclj::assoc-pair map (miriclj::keyword-value k) (option-value v))))
                    value)
           map))
        ((listp value) (miriclj::make-data :vector (mapcar #'option-value value)))
        ((or (integerp value) (stringp value)) value)
        (t (error "Expected a decoded nREPL option."))))

(defun wire-name (value)
  (cond ((stringp value) value)
        ((miriclj::named-value-p value) (miriclj::named-value-text value))
        (t (error "Expected a text, keyword or symbol key."))))

(defun wire-value (value)
  ;; A Clojure hook can return an infinite seq or a collection with two
  ;; different keys that collapse to the same bencode string.
  (let ((items *item-limit*))
    (labels ((walk (v depth)
               (when (or (> depth *depth-limit*) (minusp (decf items)))
                 (error "nREPL hook result exceeds nesting or item limit."))
               (cond
                 ((or (null v) (integerp v) (stringp v)) v)
                 ((miriclj::named-value-p v) (wire-name v))
                 ((miriclj::map-value-p v)
                  (let ((map (dict)))
                    (loop for cursor = (miriclj::seq-value v) then (miriclj::seq-next cursor)
                          while cursor do
                      (let* ((entry (miriclj::seq-first cursor))
                             (key (wire-name (miriclj::entry-part entry 0))))
                        (when (nth-value 1 (gethash key map)) (error "Duplicate nREPL result key."))
                        (setf (gethash key map) (walk (miriclj::entry-part entry 1) (1+ depth)))))
                    map))
                 ((miriclj::collection-p v)
                  (loop for cursor = (miriclj::seq-value v) then (miriclj::seq-next cursor)
                        while cursor collect (walk (miriclj::seq-first cursor) (1+ depth))))
                 (t (error "Unsupported value in nREPL hook result.")))))
      (walk value 0))))
