;;;; View showing the elements of a list or vector
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod items ((object vector))
  (multiple-value-bind (html-trs references)
      (-> object index-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Items"
                 :priority 5))))

(defmethod items ((object cons))
  (items (coerce object 'vector)))
