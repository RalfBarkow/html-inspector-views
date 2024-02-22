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
   (title :accessor title :initarg :title)
   (priority :accessor priority :initarg :priority)))

(defun html-view (html references &key (title "View") (priority 99))
  (make-instance 'html-view
                 :html html
                 :references references
                 :title title
                 :priority priority))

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
;; Text and HTML representations for objects in views and title bars
;;

(defgeneric text-representation (object)
  (:method ((object t))
    (write-to-string object :length 100 :escape nil :readably nil)))

(defgeneric html-representation (object)
  (:method ((object t))
    (markup:markup (:span (text-representation object)))))

;;
;; Let's apply our own infrastructure to our central class!
;;

(defmethod text-representation ((object html-view))
  (title object))

;;
;; Title bar for an object's inspector pane
;;

(defgeneric title-bar (object)
  (:documentation "Return an HTML inline element for an object's title bar,
plus an alist mapping the HTML ids of elements to the objects they refer to.")
  (:method ((object t))
    (let* ((object-id (symbol-name (gensym "inspect")))
           (class-id (symbol-name (gensym "inspect")))
           (references (list (cons object-id object)
                             (cons class-id (class-of object)))))
      (values
       (markup:markup
        (:span
         (:span :id class-id :class "inspector-title-bar-class"
                (:i (str:downcase (class-name (class-of object)))))
         (:span :id object-id :class "inspector-title-bar-object"
                (markup:raw (html-representation object)))))
       references))))

;;
;; Utility functions for creating tables in views
;;

(defun key-value-table (kv-pairs)
  (let ((html-trs '())
        (references '()))
    (dolist (kv kv-pairs)
      (let ((html-id (symbol-name (gensym "inspect"))))
        (push (markup:markup
               (:tr (:td (car kv))
                    (:td (:span :id html-id :class "view-button"
                                (markup:raw (html-representation (cdr kv)))))))
              html-trs)
        (push (cons html-id (cdr kv))
              references)))
    (values (apply #'str:concat (nreverse html-trs)) references)))

(defun index-value-table (items)
  (declaim (type (vector) items))
  (let ((html-trs '())
        (references '()))
    (loop for i from 0 and item across items do
      (let ((html-id (symbol-name (gensym "inspect"))))
        (push (markup:markup
               (:tr (:td (:small :class "light" (princ-to-string i)))
                    (:td (:span :id html-id :class "view-button"
                                (markup:raw (html-representation item))))))
              html-trs)
        (push (cons html-id item)
              references)))
    (values (apply #'str:concat (nreverse html-trs)) references)))

;;
;; View "print"
;;

(defview print-string
  :documentation "The object's printed representation")

(defmethod print-string ((object t))
  (html-view (markup:markup
                     (:p (princ-to-string object)))
             nil
             :title "Print"
             :priority 90))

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
