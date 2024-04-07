;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views
  (:use :cl)
  (:export #:view
           #:html-view #:lazy-html-view #:object-ref
           #:make-html-view #:make-lazy-html-view
           #:html #:references #:title #:priority #:create-html
           #:all-views
           #:rename-view
           #:defview
           #:items
           #:description
           #:representations
           #:content
           #:text-representation
           #:html-representation
           #:title-bar
           #:gui-class
           #:pane-title))
