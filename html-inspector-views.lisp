;;;; Inspector view classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

;;
;; Generic and HTML view classes
;;

(defclass view ()
  ((title :accessor title :initarg :title)
   (priority :accessor priority :initarg :priority)))

(defclass html-view (view)
  ((html :reader html :initarg :html)
   (references :reader references :initarg :references)))

(defun make-html-view (html references &key (title "View") (priority 99))
  (make-instance 'html-view
                 :html html
                 :references references
                 :title title
                 :priority priority))

(defclass lazy-html-view (view)
  ((create-html :reader create-html :initarg :create-html)))

(defun make-lazy-html-view (fn &key (title "View") (priority 99))
  (make-instance 'lazy-html-view
                 :create-html fn
                 :title title
                 :priority priority))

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
;; Support code for writing views
;;
;; A view consists of two parts: HTML code and a map from HTML ids to
;; Lisp objects. Both need to be constructed in parallel. The following
;; support code hides the generation of the object map. The HTML-generating
;; code can use '(object-ref object)' and not worry about the details of
;; generating an HTML element id and mapping it to the object itself.
;;

(defclass accumulator ()
  ((items :accessor accumulator-items :initarg :items)))

(defun make-accumulator ()
  (make-instance 'accumulator :items '()))

(defvar *object-references*)

;; (defun clickable-element (object references &key (display nil display?))
;;   (let ((html-id (symbol-name (gensym "inspect"))))
;;     (push (cons html-id object) (accumulator-items references))
;;     (markup:markup (:span :class "inspector-clickable"
;;                           (markup:raw (html-representation (if display?
;;                                                                display
;;                                                                object)
;;                                                            html-id))))))

(defun object-ref (object &key (display nil display?))
  (let* ((html-id (symbol-name (gensym "inspect")))
        (html-for-object (html-representation
                          (if display? display object)
                          html-id)))
    (push (cons html-id object) (accumulator-items *object-references*))
    (markup:markup (:span :class "inspector-clickable"
                          (markup:raw html-for-object)))))

(defmacro html-and-references (&rest body)
  `(let ((*object-references* (make-accumulator)))
     (values ,@body
             (accumulator-items *object-references*))))

(defun kwargs-then-body (body)
  (let ((kwargs))
    (loop while (and (member (car body) '(:title :priority)) (cadr body))
          do (let* ((keyword (pop body))
                    (value (pop body)))
               (push value kwargs)
               (push keyword kwargs)))
    (values kwargs body)))

(defmacro html-view (&rest args-and-body)
  (multiple-value-bind (kwargs body)
      (kwargs-then-body args-and-body)
    `(multiple-value-bind (html refs)
         (html-and-references ,@body)
       (make-html-view html refs ,@kwargs))))

(defmacro lazy-html-view (&rest args-and-body)
  (multiple-value-bind (kwargs body)
      (kwargs-then-body args-and-body)
    `(make-lazy-html-view #'(lambda ()
                              (html-and-references ,@body))
                          ,@kwargs)))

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
