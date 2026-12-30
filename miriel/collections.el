;;; Adapt GNU map.el to the underlying CLOS dispatch.  -*- lexical-binding: t; -*-

;; CLOS has no (head hash-table) specializer.  Dispatch on cons and
;; check the tag here, leaving all option processing in map.el.
(cl-defmethod map-into (map (type cons))
  (if (eq (car type) 'hash-table)
      (map--into-hash map (cdr type))
    (cl-call-next-method)))
