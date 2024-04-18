;;;; Views for the image
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Common Lisp has no object representing the image, so let's make one.
;; A gensym would do, but would inherit the symbol views, creating
;; visual clutter. Better make a special class for this object.
;;

(defclass image (gui-class) ())

(defvar *image* (make-instance 'image :pane-title "Image"))

;;
;; A view for all packages
;;

(defview packages (object (eql *image*))
  (-> (list-all-packages)
      (sort #'string< :key #'package-name)
      thunk
      (list-view :title "Packages"
                 :priority 2)))

;;
;; A view for all loaded ASDF systems
;;

(defview systems (object (eql *image*))
  (-> (loaded-systems)
      (sort #'string< :key #'asdf:component-name)
      thunk
      (list-view :title "Systems"
                 :priority 1)))

(defun loaded-systems ()
  (->> (asdf:already-loaded-systems)
       (mapcar #'asdf:find-system)))

;;
;; A view for *features*
;;

(defview features (object (eql *image*))
  (-<> *features*
       copy-list
       (sort #'string<)
       (mapcar #'str:downcase <>)
       thunk
       (list-view :title "Features"
                  :priority 3)))
