;;;; Generic views applicable to many classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; The printed representation of an object
;;

(defmethod print-string ((object t))
  (html-view (markup:markup
                     (:p (princ-to-string object)))
             nil
             :title "Print"
             :priority 90))

;;
;; The slots of any object
;;

(defview slots
  :documentation "Show slots and their values")

(defun slot-values (object)
  (when-let ((names (->> object
                         class-of
                         c2mop:class-slots
                         (mapcar #'c2mop:slot-definition-name))))
    (mapcar #'(lambda (name)
                (cons (-> name symbol-name str:downcase)
                      (handler-case (slot-value object name)
                        (unbound-slot (c) c))))
            names)))

(defmethod slots ((object t))
  (multiple-value-bind (html-trs references)
      (-> object slot-values key-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Slots"
                 :priority 10))))
