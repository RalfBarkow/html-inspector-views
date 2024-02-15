;;;; Inspector view classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

;;
;; HTML View class
;;

(defclass html-view ()
  ((html :reader html :initarg :html)
   (references :reader references :initarg :references)
   (title :reader title :initarg :title)
   (priority :reader priority :initarg :priority)))

;;
;; Retrieve all views for an object
;;
(defun all-views (object)
  (remove-if-not (lambda (x) x)
                 (mapcar (lambda (f) (funcall f object)) *view-functions*)))

;;
;; List of known view functions
;;

(defvar *view-functions* '())

;;
;; View function "print"
;;
(defgeneric print-string (object)
  (:documentation "The object's printed representation"))

(push #'print-string *view-functions*)

(defmethod print-string ((object t))
  (make-instance 'html-view
                 :title "Print"
                 :priority 90
                 :references nil
                 :html (prin1-to-string object)))

;;
;; View function "components"
;;
(defgeneric components (object)
  (:documentation "Show the components of an aggregate object,
such as a URL or a pathname"))

(push #'components *view-functions*)

(defmethod components ((object t))
  nil)

;;
;; Method for pathnames
;;
(defun key-value-table (kv-pairs)
  (let ((spinneret:*html-style* :tree))
    (spinneret:with-html-string
      (:table (dolist (kv kv-pairs)
                (:tr (:td (first kv)) (:td (second kv))))))))

(defun pathname-components (p)
  (list (list "Host" (princ-to-string (pathname-host p)))
        (list "Device" (princ-to-string (pathname-device p)))
        (list "Directory" (princ-to-string (pathname-directory p)))
        (list "Name" (pathname-name p))
        (list "Type" (princ-to-string (pathname-type p)))
        (list "Version" (princ-to-string (pathname-version p)))))

(defmethod components ((object pathname))
  (let ((html (-> object pathname-components key-value-table)))
    (make-instance 'html-view
                   :title "Components"
                   :priority 1
                   :references nil
                   :html html)))
