;;;; Title bars for inspector panes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/test)

(defgeneric title-bar (object)
  (:documentation "Generate an HTML inline element for an object's title bar,
plus an alist mapping the HTML ids of elements to the objects they refer to.
Defaults to the class name in italics followed by the object's
html-representation."))

(defgeneric title-bar-action-buttons (object)
  (:documentation "Generate HTML inline elements for action buttons in
an object's title bar. Defaults to no action buttons.")
  (:method ((object t))))

(defmethod title-bar ((object t))
  (html-and-references
    (:span :id (inspect-id (class-of object))
           :class "inspector-title-bar-class"
           (:i (esc (-> object class-of class-name str:downcase))))
    (:span :id (inspect-id object)
           :class "inspector-title-bar-object"
           (html-representation object))
    (:span :class "inspector-title-bar-separator")
    (title-bar-action-buttons object)))
