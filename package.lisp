;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views
  (:use :cl)
  (:import-from :cl-markup :markup :raw)
  (:import-from :cl-who :esc :fmt :htm :str)
  (:export #:view
           #:html-view #:lazy-html-view
           #:make-html-view #:make-lazy-html-view
           #:html-and-references #:insert-html-and-references
           #:object #:title #:priority #:html #:references #:create-html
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
           #:pane-title
           #:thunk #:eval-thunk
           #:object-ref #:object-id
           #:action-button #:action-id
           #:html-table
           #:list-view
           #:enumerated-list-view
           #:multi-column-list-view
           #:key-value-table-view
           #+quicklisp #:*quicklisp*))
