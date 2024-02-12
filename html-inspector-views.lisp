;;;; Inspector view classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defclass html-view ()
  ((html :reader html :initarg :html)
   (references :reader references :initarg :references)
   (title :reader title :initarg :title)
   (priority :reader priority :initarg :priority)))

(defun all-views (object)
  (list (make-instance 'html-view
                       :html "<p>View with priority 2</p>"
                       :references nil
                       :title "View 2"
                       :priority 2)
        (make-instance 'html-view
                       :html "<p>View with priority 1</p>"
                       :references nil
                       :title "View 1"
                       :priority 1)))
