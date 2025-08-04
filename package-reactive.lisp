;;;; Package definition
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views/reactive
  (:use :cl :html-inspector-views)
  (:shadow :select :checkboxes)
  (:import-from :alexandria
   :if-let :when-let :compose)
  (:import-from :arrow-macros
   :-> :-<> :->> :-<>> :<> :some-> :some->>)
  (:import-from :cl-who :esc :fmt :htm :str)
  (:export :subview :subview-thunk :subview-dependencies
           :text-input :checkboxes :select))
