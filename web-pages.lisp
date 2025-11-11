;;;; Views for Web pages
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Generic Web pages
;;

(defclass web-page (gui-class)
  ((url :initarg :url)))

(defmethod text-representation ((page web-page))
  (slot-value page 'url))

(defview 👀content (page web-page)
  (html-view :title "Content" :priority 1
    (html
      (:iframe :src (slot-value page 'url)
               :title (text-representation page)
               :style "border:none;width:100%;height:100%" ))))

(defun make-web-page (url &optional pane-title)
  (make-instance 'web-page
                 :url url
                 :pane-title (or pane-title url)))

;;
;; Graphviz documentation
;;

(defun make-graphviz-page ()
  (make-web-page "https://graphviz.org/documentation/"
                 "Graphviz documentation"))
