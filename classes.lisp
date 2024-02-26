;;;; Views for classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod text-representation ((object class))
  (if-let ((symbol (class-name object)))
    (-> symbol symbol-package-qualified-name str:downcase)
    (call-next-method)))

(defmethod slots ((object class))
  (multiple-value-bind (html-trs references)
      (->> object
           c2mop:class-direct-slots
           (map 'vector #'c2mop:slot-definition-name)
           index-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Slots"
                 :priority 1))))
