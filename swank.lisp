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

(defun source-code-location (object)
  (let ((location
          (-> object
              swank-backend:find-source-location)))
    (cond ((equal (car location) :location)
           (values (->> location cdr (assoc :file) cadr)
                   (->> location cdr (assoc :position) cadr)))
          (t (values nil nil)))))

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
          (equal 'cl:defmethod (car dspec))
          (consp (cadr dspec))
          (equal 'cl:setf (caadr dspec)))
     (find-setf-method dspec))
    ((and (consp dspec)
          (equal 'cl:defmethod (car dspec)))
     (find-plain-method dspec))))

(defun find-setf-method (dspec)
  nil)

(defun find-plain-method (dspec)
  (let* ((generic (symbol-function (cadr dspec)))
         (methods (c2mop:generic-function-methods generic))
         (specializers (car (last dspec)))
         (qualifiers (when (= 4  (length dspec)) (list (caddr dspec)))))
    (find-if #'(lambda (m)
                 (and (equal (mapcar #'swank-designator (c2mop:method-specializers m))
                             specializers)
                      (equal (method-qualifiers m) qualifiers)))
             methods)))

(defgeneric swank-designator (specializer)
  (:method ((specializer class))
    (class-name specializer))
  (:method ((specializer c2mop:eql-specializer))
    (list 'cl:eql (c2mop:eql-specializer-object specializer))))

;;
;; Specializers of classes
;;

(defun find-specializers (class)
  (->> class
       class-name
       swank-backend:who-specializes
       (mapcar #'(lambda (d) (find-specializer (car d) class)))))

(defun find-specializer (dspec class)
  (cond
    ((not (and (consp dspec)
               (equal 'cl:defmethod (car dspec))))
     nil)
    ((and (consp (cadr dspec))
          (equal 'cl:setf (caadr dspec)))
     (find-setf-specializer dspec class))
    (t
     (find-plain-specializer dspec class))))

(defun find-setf-specializer (dspec class)
  nil)

(defun find-plain-specializer (dspec class)
  (let* ((generic (symbol-function (cadr dspec)))
         (methods (c2mop:generic-function-methods generic)))
    (find-if #'(lambda (m)
                 (member (class-name class)
                         (mapcar #'swank-designator (c2mop:method-specializers m))
                         :test #'equal))
             methods)))
