;;;; View showing the elements of a list or vector
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod items ((object vector))
  (unless (zerop (length object) )
    (lazy-html-view #'(lambda ()
                        (-> object index-value-table))
                    :title "Items"
                    :priority 5)))

(defmethod items ((object cons))
  (items (coerce object 'vector)))
