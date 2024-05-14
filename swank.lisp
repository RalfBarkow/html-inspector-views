;;;; Interface to swank or slynk
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Function name
;;

(defun function-name (fn)
  (swank-backend:function-name fn))

;;
;; Source code location for functions (including generic)
;;

(defun find-source-location (object)
  (swank-backend:find-source-location object))

;;
;; Callers
;;

(defun find-callers (fn)
  (->> fn
       function-name
       swank-backend:who-calls
       (mapcar #'car)
       (mapcar #'find-callable)))

(defun find-callable (dspec)
  (cond
    ((symbolp dspec)
     (symbol-function dspec))
    ((and (consp dspec)
          (equal 'cl:defmethod (car dspec)))
     (let* ((generic (symbol-function (cadr dspec)))
            (methods (c2mop:generic-function-methods generic))
            (specializers (caddr dspec)))
       (find-if #'(lambda (m)
                    (equal (mapcar #'swank-designator (c2mop:method-specializers m))
                           specializers))
                methods)))))

(defgeneric swank-designator (specializer)
  (:method ((specializer class))
    (class-name specializer))
  (:method ((specializer c2mop:eql-specializer))
    (list 'cl:eql (c2mop:eql-specializer-object specializer))))
