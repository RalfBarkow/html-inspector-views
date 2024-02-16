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
          (push (function ,symbol) *view-functions*)))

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
;; View "components"
;;

(defview components
  :documentation "Show the components of an aggregate object,
such as a URL or a pathname")
