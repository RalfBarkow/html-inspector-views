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

;;
;; Superclasses and subclasses
;;

(defview superclasses
  :documentation "Show the superclasses of a class")

(defmethod superclasses ((class class))
  (when-let ((view (items (c2mop:class-direct-superclasses class))))
    (setf (title view) "Superclasses")
    (setf (priority view) 5)
    view))

(defview subclasses
  :documentation "Show the subclasses of a class")

(defmethod subclasses ((class class))
  (when-let ((view (items (c2mop:class-direct-subclasses class))))
    (setf (title view) "Subclasses")
    (setf (priority view) 6)
    view))
