;;;; Generic views applicable to many classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; The HTML representation of an object defaults to its text representation
;;

(defmethod html-representation ((object t) &optional id)
  (let ((text (text-representation object)))
    (if id 
        (markup:markup (:span :id id text))
        (markup:markup (:span text)))))

;;
;; The title bar of an inspector pane defaults to the class name
;; in italics followed by the object's html-representation.
;;

(defmethod title-bar ((object t))
  (let* ((object-id (symbol-name (gensym "inspect")))
         (class-id (symbol-name (gensym "inspect")))
         (references (list (cons object-id object)
                           (cons class-id (class-of object)))))
    (values
     (markup:markup
      (:span
       (:span :id class-id :class "inspector-title-bar-class"
              (:i (str:downcase (class-name (class-of object)))))
       (:span :id object-id :class "inspector-title-bar-object"
              (markup:raw (html-representation object)))))
     references)))

(defmethod title-bar ((object gui-class))
  (let* ((object-id (symbol-name (gensym "inspect")))
         (references (list (cons object-id object))))
    (values
     (markup:markup
      (:span :id object-id :class "inspector-title-bar-object"
             (pane-title object)))
     references)))

;;
;; The printed representation of an object
;;

(defview print-string
  :documentation "The object's printed representation")

(defmethod print-string ((object t))
  (html-view (markup:markup
              (:div :class "inspector-text" 
                    (princ-to-string object)))
             nil
             :title "Print"
             :priority 90))

;; Suppress the view for GUI classes
(defmethod print-string ((object gui-class))
  nil)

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
                      (slot-value object name)))
            names)))

(defmethod slots ((object t))
  (multiple-value-bind (html-trs references)
      (-> object slot-values key-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Slots"
                 :priority 10))))

;; Suppress the view for GUI classes
(defmethod slots ((object gui-class))
  nil)
