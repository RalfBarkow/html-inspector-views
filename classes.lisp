;;;; Views for classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod text-representation ((object class))
  (if-let ((symbol (class-name object)))
    (-> symbol symbol-package-qualified-name str:downcase)
    (call-next-method)))

(defview slots (class class)
  (when (and (c2mop:class-finalized-p class)
             (c2mop:class-slots class))
    (lazy-html-view #'(lambda ()
                        (-> class
                            c2mop:class-slots
                            (coerce 'vector)
                            index-value-table))
                    :title "Slots"
                    :priority 1)))

;;
;; Superclasses and subclasses
;;

(defview superclasses (class class)
  (when (c2mop:class-direct-superclasses class)
    (lazy-html-view #'(lambda ()
                        (->> class superclass-tree cdr (cons nil) tree))
                    :title "Superclasses"
                    :priority 5)))

(defun superclass-tree (class)
  (cons class
        (mapcar #'superclass-tree (c2mop:class-direct-superclasses class))))

(defview subclasses (class class)
  (when (c2mop:class-direct-subclasses class)
    (lazy-html-view #'(lambda ()
                        (->> class subclass-tree cdr (cons nil) tree))
                    :title "Subclasses"
                    :priority 6)))

(defun subclass-tree (class)
  (cons class
        (mapcar #'subclass-tree (c2mop:class-direct-subclasses class))))

;;
;; Slot definitions
;;

(defmethod text-representation ((object c2mop:slot-definition))
  (-> object c2mop:slot-definition-name str:downcase))
