;;;; Views for the image
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Common Lisp has no object representing the image, so let's make one.
;; A gensym would do, but would inherit the symbol views, creating
;; visual clutter. Better make a special class for this object.
;;

(defclass image () ())

(defvar *image* (make-instance 'image))

(defmethod text-representation ((object (eql *image*)))
  "image")

;; The print-string view is not useful here
(defmethod print-string ((object (eql *image*)))
  nil)

;;
;; A view for all packages
;;

(defview packages
  :documentation "Show all packages in the image")

(defmethod packages ((object (eql *image*)))
  (multiple-value-bind (html-trs references)
      (-> (list-all-packages)
          (sort #'string< :key #'package-name)
          (coerce 'vector)
          index-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Packages"
                 :priority 2))))

;;
;; A view for all loaded ASDF systems
;;

(defview systems
  :documentation "Show all ASDF systems loaded into the image")

(defmethod systems ((object (eql *image*)))
  (multiple-value-bind (html-trs references)
      (-<> (asdf:already-loaded-systems)
           (mapcar #'asdf:find-system <>)
           (sort #'string< :key #'asdf:component-name)
           (coerce 'vector)
           index-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Systems"
                 :priority 1))))

;;
;; A view for *features*
;;

(defview features
  :documentation "Show all features in the image")

(defmethod features ((object (eql *image*)))
  (let ((view (items (-<> *features* copy-list (sort #'string<) (mapcar #'str:downcase <>)))))
    (setf (title view) "Features")
    (setf (priority view) 3)
    view))
