;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views
  (:use :cl)
  (:import-from :alexandria
   :if-let :when-let)
  (:import-from :arrows
   :-> :-<> :->> :-<>> :some-> :some->>)
  (:export :defview
           :html :references :title :priority
           :html-view
           :all-views
           :title-bar
           ;; Views
           :components
           :external-symbols
           :items
           :print-string
           :representations
           :slots
           :source
           :symbols
           :use-list))
