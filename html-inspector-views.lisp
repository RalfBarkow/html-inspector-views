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
                       :html "<p>A test paragraph</p>"
                       :references nil
                       :title "Test"
                       :priority 1)))
