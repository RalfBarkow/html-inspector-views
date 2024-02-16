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
;; List of view functions
;;

(defvar *view-functions* '())

;;
;; Macro for defining (generic) view functions
;;
;; It defines a default method for class T that returns nil,
;; ensuring that a view function never fails due to a missing
;; method implementation.
;;

(defmacro defview (symbol &key (documentation nil))
  `(progn (defgeneric ,symbol (object)
                      ,@(when documentation
                          (list (list :documentation documentation)))
                      (:method ((object t)) nil))
          (pushnew (quote ,symbol) *view-functions*)))

;;
;; Utility functions for creating tables in views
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

(defun index-value-table (items)
  (declaim (type (vector) items))
  (let ((html-tree '())
        (references '()))
    (loop for i from 0 and item across items do
      (let ((html-id (symbol-name (gensym "obj"))))
        (push `(:tr (:td (:small ,(princ-to-string i)))
                    (:td (:button :id ,html-id :class "view-button"
                                  ,(princ-to-string item))))
              html-tree)
        (push (cons html-id item)
              references)))
    (values (nreverse html-tree) references)))

;;
;; View "print"
;;

(defview print-string
  :documentation "The object's printed representation")

(defmethod print-string ((object t))
  (make-instance 'html-view
                 :title "Print"
                 :priority 90
                 :references nil
                 :html (spinneret:with-html-string
                         (:p (princ-to-string object)))))

;;
;; View "items"
;;

(defview items
  :documentation "Show the items of a collection, such as a list or a vector")

;;
;; View "components"
;;

(defview components
  :documentation "Show the components of an aggregate, such as a URL or a pathname")
