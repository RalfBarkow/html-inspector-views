;;;; Generic views applicable to many classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; The slots of any object
;;

(defview slots (object t)
  (when-let (values (slot-values object))
    (-> (key-value-table-view (thunk values)
                              :title "Slots"
                              :priority 10))))

(defun slot-values (object)
  (when-let ((names (slot-names object)))
    (mapcar #'(lambda (name)
                (cons (-> name symbol-name str:downcase)
                      (handler-case (slot-value object name) (unbound-slot (c) c))))
            names)))

(defun slot-names (object)
  (->> object
       class-of
       c2mop:class-slots
       (mapcar #'c2mop:slot-definition-name)))

;; Suppress the view for GUI classes
(defview slots (object gui-class)
  nil)

;;
;; The printed representation of an object
;;

(defview print-string (object t)
  (lazy-html-view :title "Print" :priority 90
    (html
     (:div :class "inspector-text"
           (esc (princ-to-string object))))))

;; Suppress the view for GUI classes
(defmethod print-string ((object gui-class))
  nil)

;;
;; Methods directly runnable on an object
;;

(defview operations (object t)
  (when-let (specializers (find-applicable-methods object))
    (lazy-html-view :title "Operations" :priority 95
      (let ((items (-<> specializers
                        (remove-if-not #'(lambda (m)
                                           (= 1 (length (c2mop:method-specializers m))))
                                       <>)
                        (sort #'string< :key #'text-representation))))
        (html
          (:table :class "inspector-table"
                  (dolist (item items)
                    (html
                      (:tr (:td (eval-button
                                 *icon-eval*
                                 (thunk
                                  (funcall
                                   (c2mop:method-generic-function item)
                                   object))))
                           (:td (object-ref item)))))))))))

;; Suppress the view for GUI classes
(defmethod operations ((object gui-class))
  nil)
