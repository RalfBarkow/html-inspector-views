;;;; Inspector view classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

;;
;; Generic and HTML view classes
;;

(defclass view ()
  ((object :accessor object :initarg :object)
   (title :accessor title :initarg :title)
   (priority :accessor priority :initarg :priority)))

(defclass html-view (view)
  ((html :accessor html :initarg :html)
   (references :accessor references :initarg :references)))

(defun make-html-view (html references &key (title "View") (priority 99))
  (make-instance 'html-view
                 :html html
                 :references references
                 :title title
                 :priority priority))

(defclass lazy-html-view (html-view)
  ((create-html :reader create-html :initarg :create-html)))

(defun make-lazy-html-view (fn &key (title "View") (priority 99))
  (make-instance 'lazy-html-view
                 :html nil
                 :references nil
                 :create-html fn
                 :title title
                 :priority priority))

(defun evaluate-lazy-view (view)
  (multiple-value-bind (html references)
      (eval-thunk (create-html view))
    (setf (html view) html)
    (setf (references view) references)))

(defmethod html :before ((view lazy-html-view))
  (unless (slot-value view 'html)
    (evaluate-lazy-view view)))

(defmethod references :before ((view lazy-html-view))
  (unless (slot-value view 'html)
    (evaluate-lazy-view view)))

;;
;; Change the name and priority of a view
;;

(defun rename-view (view &key title priority)
  (when view
    (when title (setf (title view) title))
    (when priority (setf (priority view) priority))
    view))

;;
;; Retrieve all views for an object
;;

(defun all-views (object)
  (let* ((views (mapcar (lambda (f) (funcall f object)) *view-functions*))
         (non-nil-views (remove-if-not (lambda (x) x) views)))
    (dolist (view non-nil-views)
      (setf (object view) object))
    (sort non-nil-views #'< :key #'priority)))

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

(defmacro defview (symbol arg &rest body)
  `(progn (unless (member (quote ,symbol) *view-functions*)
            (defgeneric ,symbol (object)
              (:method ((object t)) nil))
            (push (quote ,symbol) *view-functions*))
          (defmethod ,symbol (,arg)
            ,@body)))

;;
;; Views for basic data types from html-inspector-views/standard
;; Defined here for class T so that they can be called from
;; custom views.
;;

;; Items of a list, vector, or hash table
(defview items (object t)
  nil)

;; Description of a hash table
(defview description (object t)
  nil)

;; Representations of a number
(defview representations (object t)
  nil)

;; Content of a pathname
(defview content (object t)
  nil)

;;
;; Text and HTML representations for objects in views and title bars
;;

(defgeneric text-representation (object)
  (:documentation "Return a text representation of object for use in views and
title bars. Defaults to write-to-string with :escape nil :readably nil.")
  (:method ((object t))
    (write-to-string object :length 100 :escape nil :readably nil)))

(defgeneric html-representation (object &optional id)
  (:documentation "Return an HTML string representing the object. The default
is a <span> containing the object's text-representation. If id is given, it
becomes the HTML element's id."))

;;
;; Let's apply our own infrastructure to our central class!
;;

(defmethod text-representation ((object view))
  (title object))

;;
;; Title bar for an object's inspector pane
;;

(defgeneric title-bar (object)
  (:documentation "Return an HTML inline element for an object's title bar,
plus an alist mapping the HTML ids of elements to the objects they refer to.
Defaults to the class name in italics followed by the object's
html-representation."))

(defgeneric title-bar-representation (object)
  (:documentation "Return an HTML string representing the object in the title.
bar of an inspector pane. The default is the object's html-representation.")
  (:method ((object t))
    (html-representation object)))

;;
;; Base class for GUI classes
;; GUI classes are classes created mainly to serve as a support
;; for views. By adding this base class, standard object views
;; such as print-string and slots are suppressed, reducing visual
;; clutter. Moreover, the title bar of the inspector pane shows
;; nothing but the pane title defined for the class.
;;

(defclass gui-class ()
  ((pane-title :accessor pane-title :initarg :pane-title)))
