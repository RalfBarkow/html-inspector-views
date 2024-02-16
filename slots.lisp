;;;; View showing the slots of an object
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defview slots
  :documentation "Show slots and their values")

(defun slot-values (object)
  (when-let ((names (->> (class-of object)
                         c2mop:class-direct-slots
                         (mapcar #'c2mop:slot-definition-name))))
    (mapcar #'(lambda (name)
                (cons (-> name symbol-name str:downcase)
                      (slot-value object name)))
            names)))

(defmethod slots ((object t))
  (multiple-value-bind (html-tree references)
      (-> object slot-values key-value-table)
    (when html-tree
      (let* ((spinneret:*html-style* :tree)
             (*print-pretty* nil)
             (html (with-output-to-string (spinneret:*html*)
                     (spinneret:interpret-html-tree `(:table ,@html-tree)))))
        (make-instance 'html-view
                       :title "Slots"
                       :priority 10
                       :references references
                       :html html))))  )
