;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views
  (:use :cl)
  (:export #:view #:html-view
           #:html #:references #:title #:priority
           #:all-views
           #:defview
           #:items
           #:components
           #:text-representation
           #:html-representation
           #:title-bar
           #:gui-class
           #:pane-title))
