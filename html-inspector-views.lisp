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
                 :html (spinneret:with-html-string
                         (:p (princ-to-string object)))))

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
  (let ((html-tree '())
        (references '()))
    (dolist (kv kv-pairs)
      (let ((html-id (symbol-name (gensym "obj"))))
        (push `(:tr (:td ,(car kv))
                    (:td (:button :id ,html-id :class "view-button"
                                  ,(princ-to-string (cdr kv)))))
              html-tree)
        (push (cons html-id (cdr kv))
              references)))
    (values (nreverse html-tree) references)))

(defun pathname-components (p)
  (list (cons "Host" (pathname-host p))
        (cons "Device" (pathname-device p))
        (cons "Directory" (pathname-directory p))
        (cons "Name" (pathname-name p))
        (cons "Type" (pathname-type p))
        (cons "Version" (pathname-version p))))

(defmethod components ((object pathname))
  (multiple-value-bind (html-tree references)
      (-> object pathname-components key-value-table)
    (let* ((spinneret:*html-style* :tree)
           (*print-pretty* nil)
           (html (with-output-to-string (spinneret:*html*)
                   (spinneret:interpret-html-tree `(:table ,@html-tree)))))
      (make-instance 'html-view
                     :title "Components"
                     :priority 1
                     :references references
                     :html html))))
