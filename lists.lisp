;;;; View showing the elements of a list
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defmethod items ((object cons))
  (multiple-value-bind (html-tree references)
      (-> object index-value-table)
    (when html-tree
      (let* ((spinneret:*html-style* :tree)
             (*print-pretty* nil)
             (html (with-output-to-string (spinneret:*html*)
                     (spinneret:interpret-html-tree `(:table ,@html-tree)))))
        (make-instance 'html-view
                       :title "Items"
                       :priority 5
                       :references references
                       :html html))))  )
