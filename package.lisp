;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views
  (:use :cl)
  (:export #:view #:html-view #:lazy-html-view
           #:rename-view
           #:html #:references #:title #:priority #:create-html
           #:all-views
           #:defview
           #:items
           #:components
           #:content
           #:description
           #:source
           #:text-representation
           #:html-representation
           #:title-bar
           #:gui-class
           #:pane-title))
