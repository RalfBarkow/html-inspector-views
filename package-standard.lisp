;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views/standard
  (:use :cl :html-inspector-views)
  (:import-from :alexandria
   :if-let :when-let :compose)
  (:import-from :arrows
   :-> :-<> :->> :-<>> :some-> :some->>)
  (:import-from :cl-markup :markup :raw)
  (:export #:print-string
           #:representations
           #:slots #:slot-names
           #:source
           #:symbols
           #:use-list
           #:content
           #:file-content
           #:mime-type
           #:*image*))
